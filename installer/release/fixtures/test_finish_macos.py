import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import finish_macos as finish


class FinalizerTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.inputs = self.root / "inputs"
        self.inputs.mkdir()
        self.plan = {"build_revision": "a" * 40, "change_source": "b" * 40, "version": "0.19.1", "id": "plan"}
        (self.inputs / "plan.json").write_text(json.dumps(self.plan))
        (self.inputs / "publish").write_text("true\n")
        self.run = {"id": 71, "status": "completed", "conclusion": "success",
                    "path": ".github/workflows/release.yml", "head_repository": {"full_name": finish.REPOSITORY},
                    "head_sha": self.plan["build_revision"], "head_branch": "main", "event": "workflow_dispatch"}

    def test_delayed_invocation_uses_frozen_revision(self):
        finish.validate_run(self.run, 71, True)
        self.assertEqual(self.plan, finish.validate_inputs(self.inputs, self.run, True))

    def test_wrong_workflow_repository_sha_and_failure_are_rejected(self):
        for change in ({"path": "evil.yml"}, {"id": 72}, {"conclusion": "failure"}, {"head_sha": "bad"},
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

    def test_default_command_never_uploads_or_dispatches(self):
        self.run.update(event="push", head_branch="release-rehearsal/test")
        def execute(*args, **kwargs):
            if args[:3] == ("gh", "run", "download"):
                destination = args[-1]
                destination.mkdir()
                for path in self.inputs.iterdir():
                    (destination / path.name).write_bytes(path.read_bytes())
            if args[:3] == ("git", "rev-parse", "HEAD"):
                return self.plan["build_revision"]
            if args[:3] == ("git", "hash-object", "-t"):
                return self.plan["change_source"]
            if args[:2] == ("git", "rev-parse"):
                return "c" * 40
        def native(checkout, inputs, out, work, plan, env):
            out.mkdir()
            return self.root / "pair", {}
        with patch.object(finish, "CACHE", self.root), patch.object(finish.platform, "system", return_value="Darwin"), \
             patch.object(finish.platform, "machine", return_value="arm64"), patch.object(finish, "api", return_value=self.run), \
             patch.object(finish, "execute", side_effect=execute) as command, \
             patch.object(finish, "native_build", side_effect=native), patch.object(finish, "verify_mac") as verify, \
             patch.object(finish, "upload") as upload:
            finish.finish(71, False)
            self.assertFalse(verify.call_args.args[-1])
            upload.assert_not_called()
            self.assertIn("git+https://github.com/neohaskell/neohaskell.git?ref=refs/heads/release-rehearsal/test&rev="
                          + self.plan["build_revision"],
                          [call.args[3] for call in command.call_args_list if call.args[:3] == ("nix", "flake", "prefetch")])
            self.assertTrue(any(call.args[:4] == ("git", "checkout", "--detach", self.plan["build_revision"])
                                for call in command.call_args_list))

    def test_missing_or_expired_inputs_stop_before_build(self):
        with patch.object(finish, "CACHE", self.root), patch.object(finish.platform, "system", return_value="Darwin"), \
             patch.object(finish.platform, "machine", return_value="arm64"), patch.object(finish, "api", return_value=self.run), \
             patch.object(finish, "execute", side_effect=subprocess.CalledProcessError(1, "gh run download")), \
             patch.object(finish, "native_build") as native:
            with self.assertRaises(subprocess.CalledProcessError):
                finish.finish(71, False)
            native.assert_not_called()

    def test_tampered_source_object_stops_before_build(self):
        def execute(*args, **kwargs):
            if args[:3] == ("gh", "run", "download"):
                destination = args[-1]
                destination.mkdir()
                for path in self.inputs.iterdir():
                    (destination / path.name).write_bytes(path.read_bytes())
            if args[:3] == ("git", "rev-parse", "HEAD"):
                return self.plan["build_revision"]
            if args[:3] == ("git", "hash-object", "-t"):
                return "c" * 40
        with patch.object(finish, "CACHE", self.root), patch.object(finish.platform, "system", return_value="Darwin"), \
             patch.object(finish.platform, "machine", return_value="arm64"), patch.object(finish, "api", return_value=self.run), \
             patch.object(finish, "execute", side_effect=execute), patch.object(finish, "native_build") as native:
            with self.assertRaisesRegex(ValueError, "object digest differs"):
                finish.finish(71, False)
            native.assert_not_called()

    def test_upload_verifies_draft_revision_and_assets_before_dispatch(self):
        out = self.root / "out"
        out.mkdir()
        (out / "mac").write_text("verified")
        release = {"databaseId": 9, "isDraft": True, "isPrerelease": False, "targetCommitish": self.plan["build_revision"]}
        (out / "PLATFORM-SHA256SUMS").write_text(finish.files(out)["mac"] + "  mac\n")
        assets = [{"name": name, "digest": "sha256:" + digest, "state": "uploaded"}
                  for name, digest in finish.files(out).items()]
        with patch.object(finish, "api", return_value=assets), \
             patch.object(finish, "execute", side_effect=[json.dumps(release), None, None]) as command:
            finish.upload(self.plan, out, 71)
        self.assertEqual(3, command.call_count)
        self.assertEqual(("gh", "release", "upload"), command.call_args_list[1].args[:3])
        self.assertIn("finish_run=71", command.call_args_list[2].args)
        self.assertIn("mac_sha256=" + finish.files(out)["PLATFORM-SHA256SUMS"], command.call_args_list[2].args)
        for bad in ({**release, "isDraft": False}, {**release, "targetCommitish": "c" * 40}):
            with patch.object(finish, "execute", return_value=json.dumps(bad)) as command:
                with self.assertRaises(ValueError):
                    finish.upload(self.plan, out, 71)
                self.assertEqual(1, command.call_count)
        with patch.object(finish, "api", return_value=[]), \
             patch.object(finish, "execute", side_effect=[json.dumps(release), None]) as command:
            with self.assertRaisesRegex(ValueError, "asset differs"):
                finish.upload(self.plan, out, 71)
            self.assertEqual(2, command.call_count)


if __name__ == "__main__":
    unittest.main()
