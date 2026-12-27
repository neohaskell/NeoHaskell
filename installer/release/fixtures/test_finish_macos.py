import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch
import zipfile

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import finish_macos as finish


class FinalizerTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.inputs = self.root / "inputs"
        self.inputs.mkdir()
        self.plan = {"build_revision": "a" * 40, "change_source": "b" * 40, "version": "9.8.7", "id": "plan"}
        (self.inputs / "plan.json").write_text(json.dumps(self.plan))
        (self.inputs / "publish").write_text("true\n")
        self.run = {"id": 71, "status": "completed", "conclusion": "success",
                    "path": ".github/workflows/release.yml", "head_repository": {"full_name": finish.REPOSITORY},
                    "head_sha": self.plan["build_revision"], "head_branch": "main", "event": "workflow_dispatch"}
        self.artifacts = {
            "release-inputs": {"id": 1, "digest": "sha256:" + "1" * 64},
            "release-platform-aarch64-linux": {"id": 2, "digest": "sha256:" + "2" * 64},
            "release-platform-x86_64-linux": {"id": 3, "digest": "sha256:" + "3" * 64},
        }
        self.release = {"databaseId": 10, "isDraft": True, "isPrerelease": False,
                        "targetCommitish": self.plan["build_revision"]}
        self.staging = {**self.release, "databaseId": 11, "body": json.dumps(self.artifacts)}

    def test_delayed_invocation_uses_frozen_revision(self):
        finish.validate_run({**self.run, "event": "push", "status": "in_progress", "conclusion": None}, 71, True)
        self.assertEqual(self.plan, finish.validate_inputs(self.inputs, self.run, True))

    def test_wrong_workflow_repository_sha_and_event_are_rejected(self):
        for change in ({"path": "evil.yml"}, {"id": 72}, {"event": "workflow_run"}, {"head_sha": "bad"},
                       {"head_branch": "topic"}, {"head_repository": {"full_name": "other/repo"}}):
            with self.subTest(change=change), self.assertRaises(ValueError):
                finish.validate_run({**self.run, **change}, 71, True)

    def test_mixed_revision_inputs_are_rejected(self):
        with self.assertRaisesRegex(ValueError, "revision differs"):
            finish.validate_inputs(self.inputs, {**self.run, "head_sha": "c" * 40}, False)

    def test_missing_and_invalid_publication_intent_are_rejected(self):
        (self.inputs / "publish").unlink()
        with self.assertRaises(FileNotFoundError):
            finish.validate_inputs(self.inputs, self.run, False)
        (self.inputs / "publish").write_text("invalid")
        with self.assertRaises(ValueError):
            finish.validate_inputs(self.inputs, self.run, True)
        (self.inputs / "publish").write_text("false")
        finish.validate_inputs(self.inputs, self.run, False)
        with self.assertRaisesRegex(ValueError, "did not authorize"):
            finish.validate_inputs(self.inputs, self.run, True)

    def test_push_cannot_publish(self):
        run = {**self.run, "event": "push", "head_branch": "release-rehearsal/test"}
        finish.validate_run(run, 71, False)
        with self.assertRaises(ValueError):
            finish.validate_run(run, 71, True)

    def test_rehearsal_ref_cannot_override_the_frozen_revision(self):
        run = {**self.run, "event": "push", "head_branch": "release-rehearsal/test&rev=other"}
        with self.assertRaises(ValueError):
            finish.validate_run(run, 71, False)

    def test_build_environment_drops_write_credentials_and_injection_options(self):
        with patch.dict(os.environ, {"GH_TOKEN": "secret", "GITHUB_TOKEN": "secret", "CACHIX_AUTH_TOKEN": "secret",
                                    "NIX_CONFIG": "extra-substituters = evil", "PYTHONPATH": "/tmp/evil"}):
            env = finish.clean_environment()
        self.assertTrue({"GH_TOKEN", "GITHUB_TOKEN", "CACHIX_AUTH_TOKEN", "NIX_CONFIG", "PYTHONPATH"}.isdisjoint(env))

    def starter_tools(self):
        tools = self.root / "toolchain/bin"
        tools.mkdir(parents=True)
        for name, version in (("ghc", "9.10.3"), ("cabal", "3.16.1.0")):
            command = tools / name
            command.write_text(f'#!/bin/sh\ntest "$1" = --numeric-version && echo {version}\n')
            command.chmod(0o755)
        return tools

    def test_starter_requires_compiler_and_cabal_without_editor_tools(self):
        tools = self.starter_tools()
        finish.verify_toolchain(tools.parent, finish.clean_environment())
        for name in ("ghc", "cabal"):
            with self.subTest(name=name):
                (tools / name).chmod(0o644)
                with self.assertRaises(PermissionError):
                    finish.verify_toolchain(tools.parent, finish.clean_environment())
                (tools / name).chmod(0o755)

    def test_starter_rejects_an_invalid_compiler_version(self):
        tools = self.starter_tools()
        (tools / "ghc").write_text("#!/bin/sh\necho unavailable\n")
        with self.assertRaisesRegex(ValueError, "Invalid ghc version"):
            finish.verify_toolchain(tools.parent, finish.clean_environment())

    def test_invalid_or_dangling_language_server_fails_verification(self):
        tools = self.starter_tools()
        hls = tools / "haskell-language-server"
        hls.write_text("unsigned")
        hls.chmod(0o755)
        codesign = self.root / "codesign"
        codesign.write_text('#!/bin/sh\n'
                            'test "$1" = --verify && test "$2" = --strict && test "$3" = "$HLS" || exit 2\n'
                            'exit 1\n')
        codesign.chmod(0o755)
        env = {"PATH": str(self.root), "HLS": str(hls)}
        for case in ("unsigned", "dangling", "wrapper-only"):
            if case == "dangling":
                hls.unlink()
                hls.symlink_to("missing")
            elif case == "wrapper-only":
                hls.unlink()
                (tools / "haskell-language-server-wrapper").touch()
            with self.subTest(case=case), self.assertRaises(subprocess.CalledProcessError) as error:
                finish.verify_toolchain(tools.parent, env)
            self.assertEqual(error.exception.returncode, 1)

    def test_retry_reuses_verified_native_binaries(self):
        work = self.root / "work"
        cache = work / "native"
        binaries = cache / "binaries"
        binaries.mkdir(parents=True)
        (binaries / "neo").write_text("verified binary")
        pair = work / "neo-pair"
        pair.mkdir()
        receipt = {"identity": {"plan": self.plan, "inputs": finish.files(self.inputs), "rust": finish.RUST},
                   "files": finish.files(binaries), "pair": pair.resolve().as_posix()}
        (cache / "receipt.json").write_text(json.dumps(receipt))
        out = self.root / "out"
        with patch.object(finish, "execute") as execute:
            actual, env = finish.native_build(self.root, self.inputs, out, work, self.plan, {})
        self.assertEqual(pair, actual)
        self.assertEqual("verified binary", (out / "neo").read_text())
        self.assertEqual(1, execute.call_count)
        self.assertEqual("stage", execute.call_args.args[3])
        self.assertEqual(finish.RUST, env["RUSTUP_TOOLCHAIN"])
        (binaries / "neo").write_text("tampered")
        with patch.object(finish, "execute"), self.assertRaisesRegex(ValueError, "were changed"):
            finish.native_build(self.root, self.inputs, self.root / "other", work, self.plan, {})

    def test_missing_or_expired_inputs_stop_before_build(self):
        row = {"name": "release-inputs", "expired": True}
        for rows, reason in (([], "Missing"), ([row], "Expired"), ([row, row], "duplicate")):
            with patch.object(finish, "CACHE", self.root), patch.object(finish.platform, "system", return_value="Darwin"), \
                 patch.object(finish.platform, "machine", return_value="arm64"), \
                 patch.object(finish, "api", side_effect=[self.run, {"artifacts": rows}]), \
                 patch.object(finish, "native_build") as native:
                with self.assertRaisesRegex(ValueError, reason):
                    finish.finish(71, False)
                native.assert_not_called()

    def test_tampered_source_object_stops_before_build(self):
        def execute(*args, **kwargs):
            if args[:3] == ("git", "rev-parse", "HEAD"):
                return self.plan["build_revision"]
            if args[:3] == ("git", "hash-object", "-t"):
                return "c" * 40

        def download(artifact, destination):
            self.assertEqual(self.artifacts["release-inputs"], artifact)
            destination.mkdir()
            for path in self.inputs.iterdir():
                (destination / path.name).write_bytes(path.read_bytes())

        with patch.dict(os.environ, {"CACHIX_AUTH_TOKEN": "unused"}), patch.object(finish, "CACHE", self.root), \
             patch.object(finish.platform, "system", return_value="Darwin"), patch.object(finish.platform, "machine", return_value="arm64"), patch.object(finish, "api", return_value=self.run), \
             patch.object(finish, "handoff_job", return_value={"completed_at": "2026-01-01T10:07:00Z"}), \
             patch.object(finish, "frozen_artifacts", return_value=self.artifacts), \
             patch.object(finish, "download_artifact", side_effect=download), \
             patch.object(finish, "release_metadata", side_effect=[self.release, self.staging]), \
             patch.object(finish, "execute", side_effect=execute), patch.object(finish, "native_build") as native:
            with self.assertRaisesRegex(ValueError, "object digest differs"):
                finish.finish(71, True)
            native.assert_not_called()

    def test_stages_immutable_single_archive_and_accepts_identical_concurrent_upload(self):
        out = self.root / "out"
        out.mkdir()
        (out / "mac").write_text("verified")
        sums = hashlib.sha256(b"verified").hexdigest() + "  mac\n"
        (out / "PLATFORM-SHA256SUMS").write_text(sums)
        assets = []

        def upload(*args, **kwargs):
            self.assertEqual(("gh", "release", "upload", "neo-mac-handoff-71"), args[:4])
            self.assertNotIn("--clobber", args)
            archive = args[4]
            with zipfile.ZipFile(archive) as bundle:
                self.assertEqual({"mac", "PLATFORM-SHA256SUMS"}, set(bundle.namelist()))
                self.assertEqual(b"verified", bundle.read("mac"))
                self.assertEqual(sums.encode(), bundle.read("PLATFORM-SHA256SUMS"))
            digest = hashlib.sha256(archive.read_bytes()).hexdigest()
            self.assertEqual(f"mac-{digest}.zip", archive.name)
            assets.append({"name": archive.name, "digest": "sha256:" + digest, "state": "uploaded"})
            raise subprocess.CalledProcessError(1, args[:4])

        def remote(endpoint, *, paginate):
            self.assertEqual("releases/11/assets?per_page=100", endpoint)
            self.assertTrue(paginate)
            return [assets]

        with patch.object(finish, "api", side_effect=remote), \
             patch.object(finish, "release_metadata", side_effect=[self.release, self.staging] * 2), \
             patch.object(finish, "execute", side_effect=upload) as command:
            first = finish.stage_archive(self.plan, 71, out, self.root, self.artifacts)
            (out / "mac").touch()
            retry = self.root / "retry"
            retry.mkdir()
            self.assertEqual(first, finish.stage_archive(self.plan, 71, out, retry, self.artifacts))
            command.assert_called_once()

    def test_rejects_replaced_linux_artifacts_or_nonmatching_staged_bytes(self):
        out = self.root / "out"
        out.mkdir()
        (out / "mac").write_text("verified")
        for changes in ({"isDraft": False}, {"targetCommitish": "c" * 40}, {"body": "{}"}):
            with self.subTest(changes=changes), \
                 patch.object(finish, "release_metadata", side_effect=[self.release, {**self.staging, **changes}]), \
                 patch.object(finish, "execute") as command, self.assertRaises(ValueError):
                finish.stage_archive(self.plan, 71, out, self.root, self.artifacts)
            command.assert_not_called()
        with self.assertRaisesRegex(ValueError, "archive differs"):
            finish.archive_asset([{"name": "mac-" + "0"*64 + ".zip", "digest": "sha256:" + "9"*64,
                                   "state": "uploaded"}], "0"*64)

    def test_interrupted_upload_does_not_replace_a_concurrent_writer(self):
        digest = "a" * 64
        assets = [{"id": 301, "name": f"mac-{digest}.zip", "state": "starter"}]
        retry, uploaded = finish.archive_asset(assets, digest)
        self.assertFalse(uploaded)
        self.assertEqual(f"mac-{digest}-301.zip", retry)
        assets.append({"name": retry, "state": "uploaded", "digest": "sha256:" + digest})
        self.assertEqual((retry, True), finish.archive_asset(assets, digest))

    def test_deleted_staging_after_publication_is_a_no_op(self):
        out = self.root / "out"
        out.mkdir()
        (out / "mac").write_text("verified")
        gone = subprocess.CalledProcessError(1, ["gh", "release", "view"])
        public = {**self.release, "isDraft": False}
        with patch.object(finish, "release_metadata", side_effect=[self.release, gone, public]), \
             patch.object(finish, "execute") as command:
            self.assertIsNone(finish.stage_archive(self.plan, 71, out, self.root, self.artifacts))
        command.assert_not_called()


if __name__ == "__main__":
    unittest.main()
