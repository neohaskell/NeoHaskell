import contextlib
import io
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
import finalize
import finish_macos as mac
from fixtures.handoff import generate, NAR_HASH


class FinalizeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        scratch = tempfile.TemporaryDirectory()
        cls.addClassCleanup(scratch.cleanup)
        cls.scratch = Path(scratch.name).resolve()
        cls.source, cls.inputs, cls.platforms, cls.plan = generate(cls.scratch / "fixture")
        cls.version = cls.plan["version"]
        cls.revision = cls.plan["build_revision"]
        cls.workflow_run = {"id": 71, "status": "in_progress", "conclusion": None, "event": "push",
                            "path": ".github/workflows/release.yml", "head_repository": {"full_name": mac.REPOSITORY},
                            "head_sha": cls.revision, "head_branch": "main"}
        cls.job = {"name": "Prepare the Mac command", "run_id": 71, "head_sha": cls.revision,
                   "status": "completed", "conclusion": "success", "completed_at": "2026-01-01T10:00:00Z"}
        cls.release = {"id": 1, "tag_name": f"neo-v{cls.version}", "name": f"neo-v{cls.version} (run 71)",
                       "target_commitish": cls.revision, "draft": True, "prerelease": False,
                       "body": (cls.inputs / "release-notes.md").read_text()}
        cls.make_publication_fixture()

    @classmethod
    def make_publication_fixture(cls):
        (cls.inputs / "publish").write_text("true\n")
        cls.narinfo = {}
        cls.key_name = "neohaskell.cachix.org-1"
        for system, target in assembly.TARGETS.items():
            path = cls.platforms / f"release-platform-{system}" / f"platform-{target}.json"
            report = finalize.read_json(path)
            cls.public_key = report.pop("rehearsal_key").replace("rehearsal-1", cls.key_name)
            for row in report["paths"]:
                location, = row["locations"]
                location["cache"] = finalize.native.PRIMARY_CACHE
                location["signatures"] = [sig.replace("rehearsal-1", cls.key_name) for sig in location["signatures"]]
                cls.narinfo[row["store_path"]] = {"narHash": row["nar_hash"], "narSize": row["nar_size"],
                                                 "references": row["references"], "signatures": location["signatures"]}
            assembly.write_metadata(path.parent, path.name, report)
            checksums = path.parent / "PLATFORM-SHA256SUMS"
            prefix = "" if system == "aarch64-darwin" else "./"
            checksums.write_text("".join(f"{digest}  {prefix}{name}\n" for name, digest in mac.files(path.parent).items()
                                         if name != checksums.name))
        cls.artifacts = []
        directories = [cls.inputs, *sorted(cls.platforms.glob("*-linux"))]
        for identifier, directory in enumerate(directories, 1):
            archive = cls.scratch / f"{identifier}.zip"
            with zipfile.ZipFile(archive, "w") as bundle:
                for path in directory.iterdir():
                    bundle.write(path, path.name)
            cls.artifacts.append({"id": identifier, "name": directory.name, "workflow_run": cls.workflow_run,
                                  "expired": False, "expires_at": "2099-01-01T00:00:00Z",
                                  "digest": "sha256:" + assembly.file_identity(archive)["sha256"]})
        frozen = {row["name"]: {"id": row["id"], "digest": row["digest"]} for row in cls.artifacts}
        cls.stage = {"id": 2, "tag_name": "neo-mac-handoff-71", "name": "neo-mac-handoff-71", "target_commitish": cls.revision,
                     "draft": True, "prerelease": False, "body": json.dumps(frozen)}
        cls.archive, cls.digest = mac.mac_archive(cls.platforms / "release-platform-aarch64-darwin",
                                                 cls.scratch / "archive.zip")

    def setUp(self):
        temporary = tempfile.TemporaryDirectory(dir=self.scratch)
        self.addCleanup(temporary.cleanup)
        self.work = Path(temporary.name)
        self.stage = dict(self.stage)
        self.releases = [self.release, self.stage]
        self.linux_downloads = []
        self.assets = {}
        api = patch.object(mac, "api", side_effect=self.api)
        execute = patch.object(finalize, "gh", side_effect=self.gh)
        mac_subprocess = mac.download_artifact

        def artifact_download(artifact, destination):
            self.linux_downloads.append(artifact["id"])
            fake_gh = self.work / "gh"
            fake_gh.write_text('#!/bin/sh\ncat "' + str(self.scratch) + '/$(basename "$(dirname "$2")").zip"\n')
            fake_gh.chmod(0o755)
            with patch.dict(os.environ, {"PATH": str(self.work) + os.pathsep + os.environ["PATH"]}):
                mac_subprocess(artifact, destination)

        download = patch.object(mac, "download_artifact", side_effect=artifact_download)
        for patcher in (api, execute, download):
            patcher.start()
            self.addCleanup(patcher.stop)
        self.job_status = self.job
        self.artifact_listing = self.artifacts

    def api(self, endpoint, **_):
        return {"actions/runs/71": self.workflow_run,
                "actions/runs/71/jobs?filter=all&per_page=100": [{"jobs": [self.job_status]}],
                "actions/runs/71/artifacts?per_page=100": {"artifacts": self.artifact_listing},
                "releases?per_page=100": [self.releases],
                "releases/1": self.releases[0],
                "releases/2": self.stage,
                "releases/1/assets?per_page=100": [list(self.assets.values())],
                "releases/2/assets?per_page=100": [[{"name": self.archive.name, "state": "uploaded",
                                                     "digest": "sha256:" + self.digest}]]}[endpoint]

    def gh(self, *args, **_):
        if args[:2] == ("release", "download"):
            destination = args[-1]
            if args[2] == self.stage["tag_name"]:
                shutil.copyfile(self.archive, destination / self.archive.name)
            else:
                shutil.copytree(self.work / "release-assets", destination)
        elif args[:2] == ("release", "upload"):
            for path in args[3:-2]:
                self.assertNotIn(path.name, self.assets)
                self.assets[path.name] = {"name": path.name, "state": "uploaded",
                                          "digest": "sha256:" + assembly.file_identity(path)["sha256"]}
        elif args == ("api", "--method", "DELETE", f"repos/{mac.REPOSITORY}/releases/2"):
            self.releases.remove(self.stage)
        elif args[:4] == ("api", "--method", "PATCH", f"repos/{mac.REPOSITORY}/releases/2"):
            self.stage["name"] = args[-1].removeprefix("name=")
        else:
            self.fail(f"Unexpected GitHub CLI operation {args}")

    def recover(self, *, digest=None, directory=None):
        output = io.StringIO()
        with contextlib.redirect_stdout(output):
            finalize.main(["recover", "71", digest or self.digest, str(directory or self.work)])
        return json.loads(output.getvalue())

    def test_finish_while_hosted_waits_then_reconcile_a_late_retry(self):
        self.assertNotEqual(self.revision, subprocess.check_output(["git", "rev-parse", "main"],
                                                                 cwd=self.source, text=True).strip())
        info = self.recover()
        self.assertEqual("draft", info["disposition"])
        self.assertCountEqual([1, 2, 3], self.linux_downloads)
        self.assertEqual(self.plan, finalize.read_json(self.work / "release-inputs" / "plan.json"))
        finalize.main(["assemble", str(self.work), str(self.source)])
        distribution = self.work / "release-assets"
        finalize.upload_distribution(info, distribution)
        uploaded = dict(self.assets)
        finalize.upload_distribution(info, distribution)
        self.assertEqual(uploaded, self.assets)

        self.releases[0] = {**self.release, "draft": False}
        finalize.cleanup(info, 71)
        self.assertEqual("published", self.recover()["disposition"])
        self.assertCountEqual([1, 2, 3], self.linux_downloads)
        published = self.work / "published"
        finalize.recover_published(info, published)
        self.assertEqual(mac.files(distribution), mac.files(published))
        self.assets["candidate.json"]["digest"] = "sha256:" + "0" * 64
        with self.assertRaisesRegex(ValueError, "asset digests differ"):
            finalize.recover_published(info, self.work / "bad-published")

    def test_rejects_unsuccessful_expired_replaced_or_unowned_handoff(self):
        self.job_status = {**self.job, "conclusion": "failure"}
        with self.assertRaisesRegex(ValueError, "Missing successful Linux handoff"):
            self.recover()
        self.job_status = self.job
        original, *others = self.artifacts
        self.artifact_listing = [{**original, "expires_at": "2000-01-01T00:00:00Z"}, *others]
        with self.assertRaisesRegex(ValueError, "Expired artifact"):
            self.recover()
        self.artifact_listing = [{**original, "id": 90}, *others]
        with self.assertRaisesRegex(ValueError, "Linux artifacts changed after the handoff"):
            self.recover()
        self.artifact_listing = self.artifacts
        self.releases[0] = {**self.release, "name": f"neo-v{self.version} (run 72)"}
        with self.assertRaisesRegex(ValueError, "reserved for a different Linux run"):
            self.recover()
        self.assertEqual([], self.linux_downloads)

    def test_stale_candidate_cannot_download_or_publish(self):
        self.releases += [{**self.release, "id": 3, "tag_name": "neo-v999.0.0", "draft": False, "target_commitish": "9" * 40}]
        self.assertEqual("superseded", self.recover()["disposition"])
        self.assertEqual([], self.linux_downloads)
        self.assertEqual({}, self.assets)

    def test_conflicting_mac_payload_cannot_overwrite_partial_draft(self):
        distribution = self.work / "release-assets"
        distribution.mkdir()
        (distribution / "native").write_text("second attempt")
        self.assets["native"] = {"name": "native", "state": "uploaded", "digest": "sha256:" + "f" * 64}
        with self.assertRaisesRegex(ValueError, "conflicting bytes"):
            finalize.upload_distribution({"release": 1, "tag": self.release["tag_name"],
                                          "revision": self.revision}, distribution)
        self.assertEqual("sha256:" + "f" * 64, self.assets["native"]["digest"])

    def test_partial_hosted_upload_recovers_its_archive_on_local_retry(self):
        first = self.recover()
        finalize.assemble(self.work, self.source)
        distribution = self.work / "release-assets"
        finalize.select_mac_archive(first)
        binary = distribution / "neo-aarch64-apple-darwin"
        self.gh("release", "upload", first["tag"], binary, "--repo", mac.REPOSITORY)
        binary_asset = dict(self.assets[binary.name])

        retry = self.work / "retry"
        retry.mkdir()
        info = self.recover(digest="f" * 64, directory=retry)
        self.assertEqual(self.digest, info["mac_digest"])
        finalize.assemble(retry, self.source)
        finalize.upload_distribution(info, retry / "release-assets")
        self.assertEqual(binary_asset, self.assets[binary.name])
        self.assertEqual(mac.files(distribution).keys(), self.assets.keys())

    def test_retry_selected_untagged_handoff_verifies_existing_assets_only(self):
        self.stage.update(tag_name="untagged-3e2c3dfe5d4f771c7486", name=f"neo-mac-handoff-71 sha256:{self.digest}")
        with self.assertRaisesRegex(ValueError, "digest"):
            self.recover(digest="f" * 64)
        self.assertEqual([], self.linux_downloads)
        info = self.recover()
        self.assertEqual(self.stage["id"], info["staging"])
        finalize.assemble(self.work, self.source)
        distribution = self.work / "release-assets"
        with self.assertRaisesRegex(ValueError, "asset digests differ"):
            finalize.upload_distribution(info, distribution)
        self.assertEqual({}, self.assets)
        self.gh("release", "upload", info["tag"], *distribution.iterdir(), "--repo", mac.REPOSITORY)
        with patch.object(finalize, "gh", side_effect=AssertionError("unexpected mutation")):
            finalize.upload_distribution(info, distribution)
        self.stage["name"] = "neo-mac-handoff-72 sha256:" + self.digest
        with self.assertRaisesRegex(ValueError, "draft changed"):
            finalize.upload_distribution(info, distribution)

    def test_untagged_handoff_cannot_shadow_the_original(self):
        self.releases.append({**self.stage, "id": 3, "tag_name": "untagged-3e2c3dfe5d4f771c7486",
                              "name": f"neo-mac-handoff-71 sha256:{self.digest}"})
        with self.assertRaisesRegex(ValueError, "Duplicate Mac staging drafts"):
            self.recover()
        self.assertEqual([], self.linux_downloads)

    def test_rejects_archive_digest_and_unexpected_archive_entries(self):
        with patch.object(finalize.assembly, "file_identity", return_value={"sha256": "0" * 64}):
            with self.assertRaisesRegex(ValueError, "Downloaded Mac archive differs"):
                self.recover()
        archive = self.work / "unsafe.zip"
        with zipfile.ZipFile(archive, "w") as bundle:
            bundle.writestr("../neo", "unsafe")
        with self.assertRaisesRegex(ValueError, "Unexpected files"):
            finalize.unpack_mac(archive, self.work / "mac")
        self.assertFalse((self.work / "mac").exists())

    def test_signed_root_readback_rejects_bad_signatures_and_different_nars(self):
        self.recover()
        finalize.assemble(self.work, self.source)
        distribution = self.work / "release-assets"
        nix = self.work / "nix"
        nix.write_text('#!/bin/sh\ncase "$*" in\n'
                       f'  "hash convert --hash-algo sha256 --to nix32 {NAR_HASH}") echo {"0" * 52};;\n'
                       '  *) exit 1;;\nesac\n')
        nix.chmod(0o755)
        narinfo = dict(self.narinfo)
        caches = [{"cache": finalize.native.PRIMARY_CACHE, "key": self.public_key}]
        with patch.dict(os.environ, {"PATH": str(self.work) + os.pathsep + os.environ["PATH"]}), \
             patch.object(finalize.candidate, "active_build_caches", return_value=caches), \
             patch.object(finalize.native, "remote_info", side_effect=lambda _cache, path, _verification: narinfo[path]):
            finalize.verify_signed_roots(distribution, self.source, shutil.which("openssl"))
            path = next(iter(narinfo))
            original = narinfo[path]
            sig, = original["signatures"]
            tail = sig[len(self.key_name) + 1:]
            narinfo[path] = {**original, "signatures": [self.key_name + ":" + ("A" if tail[0] != "A" else "B") + tail[1:]]}
            with self.assertRaises(subprocess.CalledProcessError):
                finalize.verify_signed_roots(distribution, self.source, shutil.which("openssl"))
            narinfo[path] = {**original, "narSize": original["narSize"] + 1}
            with self.assertRaisesRegex(ValueError, "Remote NAR identity differs"):
                finalize.verify_signed_roots(distribution, self.source, shutil.which("openssl"))
