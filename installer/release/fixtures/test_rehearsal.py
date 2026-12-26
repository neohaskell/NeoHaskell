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
        cls.jobs = {"jobs": [{"name": "Prepare the Mac command", "conclusion": "success",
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
        gh = cls.root / "gh"
        gh.write_text('#!/bin/sh\ncase "$*" in\n'
                      '  "api repos/neohaskell/NeoHaskell/actions/artifacts/"[123]"/zip") '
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
             patch.object(finish, "api", side_effect=[self.workflow, {"artifacts": self.artifacts}, self.jobs] * 2), \
             patch.object(finish, "native_build", side_effect=native), \
             patch.object(finish, "verify_mac") as verify, patch.object(finish, "upload") as upload:
            for attempt in range(2):
                finish.main(["71"])
                self.assertFalse(verify.call_args.args[-1])
                upload.assert_not_called()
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
