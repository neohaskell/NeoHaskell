import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
from unittest.mock import patch
import zipfile

import assemble_candidate as assembly
import candidate
import finish_macos as finish
from fixtures.handoff import generate, NAR_HASH
import rehearsal


class RehearsalTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        temporary = tempfile.TemporaryDirectory()
        cls.addClassCleanup(temporary.cleanup)
        cls.root = Path(temporary.name).resolve()
        cls.source, cls.inputs, cls.platforms, cls.plan = generate(cls.root)
        cls.workflow = {"id": 71, "status": "completed", "conclusion": "success",
                   "path": ".github/workflows/release.yml", "head_repository": {"full_name": finish.REPOSITORY},
                   "head_sha": cls.plan["build_revision"], "event": "push", "head_branch": "release-rehearsal/test",
                   "created_at": "2026-01-01T10:00:00Z", "updated_at": "2026-01-01T10:07:00Z"}
        cls.jobs = {"jobs": [{"name": "Prepare the Mac command", "run_id": cls.workflow["id"],
                              "status": "completed", "conclusion": "success",
                              "head_sha": cls.workflow["head_sha"], "completed_at": cls.workflow["updated_at"]}]}
        cls.artifacts = []
        for number, directory in enumerate([cls.inputs, *sorted(cls.platforms.glob("*-linux"))], 1):
            archive = cls.root / f"{number}.zip"
            with zipfile.ZipFile(archive, "w") as bundle:
                for path in directory.iterdir():
                    bundle.write(path, path.name)
            cls.artifacts.append({"id": number, "name": directory.name, "workflow_run": cls.workflow,
                                  "expired": False, "expires_at": "2099-01-01T00:00:00Z",
                                  "digest": "sha256:" + hashlib.sha256(archive.read_bytes()).hexdigest()})
        publish = cls.root / "4.zip"
        with zipfile.ZipFile(publish, "w") as bundle:
            for path in cls.inputs.iterdir():
                if path.name != "publish":
                    bundle.write(path, path.name)
            bundle.writestr("publish", "true\n")
        cls.publish_artifacts = [
            {**cls.artifacts[0], "id": 4,
             "digest": "sha256:" + hashlib.sha256(publish.read_bytes()).hexdigest()},
            *cls.artifacts[1:],
        ]
        gh = cls.root / "gh"
        gh.write_text('#!/bin/sh\ncase "$*" in\n'
                      '  "api repos/neohaskell/NeoHaskell/actions/artifacts/"[1234]"/zip") '
                      'cat "$(dirname "$0")/$(basename "$(dirname "$2")").zip";;\n  *) exit 1;;\nesac\n')
        gh.chmod(0o755)
        (cls.root / "bin").mkdir()
        (cls.root / "bin/openssl").symlink_to(shutil.which("openssl"))
        nix = cls.root / "nix"
        nix.write_text('#!/bin/sh\ncase "$*" in\n'
                       '  "build --accept-flake-config --no-link --print-out-paths .#legacyPackages.aarch64-darwin.openssl.bin") dirname "$0";;\n'
                       f'  "hash convert --hash-algo sha256 --to nix32 {NAR_HASH}") echo {"0"*52};;\n'
                       '  "flake prefetch git+https://github.com/neohaskell/neohaskell.git?ref=refs/heads/'
                       f'release-rehearsal/test&rev={cls.workflow["head_sha"]}") exit 0;;\n  *) exit 1;;\nesac\n')
        nix.chmod(0o755)

    def setUp(self):
        env = patch.dict(os.environ, {"PATH": str(self.root) + os.pathsep + os.environ["PATH"]})
        env.start()
        self.addCleanup(env.stop)

    def test_default_command_after_main_advances_and_retry(self):
        main = subprocess.check_output(["git", "rev-parse", "main"], cwd=self.source, text=True).strip()
        self.assertNotEqual(main, self.plan["build_revision"])

        def native(checkout, inputs, out, work, plan, env):
            self.assertFalse((checkout / "advanced-main").exists())
            shutil.copytree(self.platforms / ("release-platform-" + finish.SYSTEM), out)
            return self.root / "pair", env

        with patch.object(finish, "CACHE", self.root), patch.object(finish, "REMOTE", str(self.source)), \
             patch.object(finish.platform, "system", return_value="Darwin"), \
             patch.object(finish.platform, "machine", return_value="arm64"), \
             patch.object(finish, "api", side_effect=[self.workflow, {"artifacts": self.artifacts}, [self.jobs]] * 2), \
             patch.object(finish, "native_build", side_effect=native), \
             patch.object(finish, "verify_mac") as verify, patch.object(finish, "stage_archive") as stage:
            for attempt in range(2):
                finish.main(["71"])
                self.assertFalse(verify.call_args.args[-1])
                stage.assert_not_called()
                receipt = finish.read_json(self.root / "71/rehearsal.json")
                self.assertEqual(self.plan, receipt["plan"])
                self.assertEqual(420000, receipt["milliseconds"]["start_to_handoff"])
                self.assertEqual(set(assembly.TARGETS), set(receipt["platform_checksums"]))
                for target in assembly.TARGETS.values():
                    self.assertIn("neo-installer-" + target, receipt["assets"])
                if attempt:
                    self.assertEqual(first, receipt["assets"])
                first = receipt["assets"]
            verify.assert_called_once()

    def test_local_and_hosted_mac_finish_the_same_frozen_main_run(self):
        main = subprocess.check_output(["git", "rev-parse", "main"], cwd=self.source, text=True).strip()
        self.assertNotEqual(main, self.plan["build_revision"])
        workflow = {**self.workflow, "head_branch": "main", "status": "in_progress", "conclusion": None}
        jobs = {"jobs": [*self.jobs["jobs"], {"name": "Build and verify macOS", "status": "queued"}]}
        assets, dispatches = [], []
        is_public = False
        environment = self.root / "github-output"
        frozen = {row["name"]: {"id": row["id"], "digest": row["digest"]} for row in self.publish_artifacts}
        execute = finish.execute

        def native(checkout, inputs, out, work, plan, env):
            self.assertEqual(self.plan, plan)
            self.assertEqual(self.plan["build_revision"], execute("git", "rev-parse", "HEAD", cwd=checkout, capture=True))
            self.assertFalse((checkout / "advanced-main").exists())
            shutil.copytree(self.platforms / ("release-platform-" + finish.SYSTEM), out)
            return self.root / "pair", env

        def remote(endpoint, *, paginate=False):
            responses = {
                "actions/runs/71": workflow,
                "actions/runs/71/artifacts?per_page=100": {"artifacts": self.publish_artifacts},
                "actions/runs/71/jobs?filter=all&per_page=100": [jobs],
                "releases/11/assets?per_page=100": [assets],
            }
            return responses[endpoint]

        def gh(*args, **kwargs):
            if args[:3] == ("gh", "release", "view"):
                metadata = {"isPrerelease": False, "targetCommitish": self.plan["build_revision"]}
                if args[3] == f"neo-v{self.plan['version']}":
                    return json.dumps({**metadata, "isDraft": not is_public})
                self.assertEqual("neo-mac-handoff-71", args[3])
                self.assertFalse(is_public, "A late hosted run must not require the staging draft")
                return json.dumps({**metadata, "isDraft": True, "databaseId": 11, "body": json.dumps(frozen)})
            if args[:3] == ("gh", "release", "upload"):
                self.assertEqual("neo-mac-handoff-71", args[3])
                self.assertFalse(assets, "Verified bytes must be staged once")
                digest = hashlib.sha256(args[4].read_bytes()).hexdigest()
                assets.append({"name": f"mac-{digest}.zip", "digest": f"sha256:{digest}", "state": "uploaded"})
                return None
            if args[:4] == ("gh", "workflow", "run", "release.yml"):
                dispatches.append(args)
                return None
            return execute(*args, **kwargs)

        with patch.dict(os.environ, {"CACHIX_AUTH_TOKEN": "fixture", "GITHUB_OUTPUT": str(environment)}), \
             patch.object(finish, "CACHE", self.root / "publishing"), patch.object(finish, "REMOTE", str(self.source)), \
             patch.object(finish.platform, "system", return_value="Darwin"), \
             patch.object(finish.platform, "machine", return_value="arm64"), \
             patch.object(finish, "api", side_effect=remote), patch.object(finish, "execute", side_effect=gh), \
             patch.object(finish, "native_build", side_effect=native) as build, patch.object(finish, "verify_mac") as verify:
            finish.main(["71", "--publish"])
            digest = assets[0]["digest"].split(":")[1]
            self.assertIn("finish_run=71", dispatches[0])
            self.assertIn(f"mac_sha256={digest}", dispatches[0])
            self.assertFalse(environment.exists())
            workflow.update(status="completed", conclusion="failure")
            finish.main(["71", "--publish"])
            self.assertEqual(dispatches[0], dispatches[1])
            self.assertEqual(frozen, finish.read_json(self.root / "publishing/71/frozen-artifacts.json"))
            finish.main(["71", "--publish", "--hosted"])
            self.assertEqual(f"mac_sha256={digest}\n", environment.read_text())
            self.assertEqual(2, len(dispatches))
            self.assertEqual(1, len(assets))
            verify.assert_called_once()
            is_public = True
            build.reset_mock()
            environment.unlink()
            finish.main(["71", "--publish", "--hosted"])
            self.assertFalse(environment.exists())
            self.assertEqual(2, len(dispatches))
            build.assert_not_called()

    def test_incomplete_or_wrong_revision_handoff_stops_before_native_work(self):
        job = self.jobs["jobs"][0]
        for change in ({"conclusion": "failure"}, {"status": "in_progress"}, {"run_id": 72}, {"head_sha": "1" * 40}):
            jobs = [{"jobs": [{**job, **change}]}]
            with self.subTest(change=change), patch.object(finish, "CACHE", self.root), \
                 patch.object(finish.platform, "system", return_value="Darwin"), \
                 patch.object(finish.platform, "machine", return_value="arm64"), \
                 patch.object(finish, "api", side_effect=[self.workflow, {"artifacts": self.artifacts}, jobs]), \
                 patch.object(finish, "native_build") as build, self.assertRaisesRegex(ValueError, "Linux handoff"):
                finish.main(["71"])
            build.assert_not_called()

    def test_artifact_digest_precedes_extraction(self):
        with self.assertRaisesRegex(ValueError, "digest differs"):
            finish.download_artifact({"id": 1, "digest": "sha256:" + "0"*64}, self.root / "tampered")
        self.assertFalse((self.root / "tampered").exists())

    def test_reject_modified_linux_data_even_with_fresh_checksums(self):
        directory = self.platforms / "release-platform-aarch64-linux"
        report = directory / "platform-aarch64-unknown-linux-gnu.json"
        sums = directory / "PLATFORM-SHA256SUMS"
        original, checksums = report.read_bytes(), sums.read_bytes()
        for field, value in (("revision", "c"*40), ("version", "0.99.0"), ("signature", None)):
            with self.subTest(field=field):
                try:
                    data = json.loads(original)
                    if field == "signature":
                        data["paths"][0]["nar_size"] += 1
                    else:
                        data[field] = value
                    report.write_bytes(candidate.canonical_json(data))
                    with self.assertRaisesRegex(ValueError, "checksums differ"):
                        rehearsal.rehearse(self.source, self.inputs, self.platforms, "openssl")
                    sums.write_bytes(checksums.replace(hashlib.sha256(original).hexdigest().encode(),
                                                       hashlib.sha256(report.read_bytes()).hexdigest().encode()))
                    if field == "signature":
                        with self.assertRaises(subprocess.CalledProcessError):
                            rehearsal.rehearse(self.source, self.inputs, self.platforms, "openssl")
                    else:
                        with self.assertRaisesRegex(ValueError, "Native build identity"):
                            rehearsal.rehearse(self.source, self.inputs, self.platforms, "openssl")
                finally:
                    report.write_bytes(original)
                    sums.write_bytes(checksums)

    def test_rehearsal_cannot_be_a_publication(self):
        assets = self.root / "merged"
        assets.mkdir()
        for system in assembly.TARGETS:
            rehearsal.collect(self.platforms / ("release-platform-" + system), system, assets)
        consumer = assets / "consumer.json"
        original = consumer.read_bytes()
        consumer.write_bytes(candidate.canonical_json({**finish.read_json(consumer), "revision": "c" * 40}))
        try:
            with self.assertRaisesRegex(ValueError, "Consumer verification receipt"):
                assembly.assemble(self.source, self.plan, self.inputs, self.root / "wrong", assets, rehearsal=True)
        finally:
            consumer.write_bytes(original)
        with self.assertRaisesRegex(ValueError, "Wrong cache evidence"):
            assembly.assemble(self.source, self.plan, self.inputs, self.root / "publish", assets)
        dist = self.root / "rehearsed"
        assembly.assemble(self.source, self.plan, self.inputs, dist, assets, rehearsal=True)
        for name in ("release-manifest.json", "release-bundle.zip", "candidate.locator"):
            (dist / name).unlink()
        with self.assertRaisesRegex(ValueError, "untrusted"):
            candidate.parse_candidate((dist / "candidate.json").read_bytes(), dist)
