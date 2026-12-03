import json
import os
import subprocess
import shutil
from pathlib import Path
import stat
import tempfile
import unittest
from types import SimpleNamespace
from unittest.mock import patch

import installer_platform as platform


class InstallerPlatform(unittest.TestCase):
    def setUp(self):
        self.metadata_signature = platform.verify_metadata_signature
        verifier = patch.object(platform, "verify_metadata_signature")
        self.verify_signature = verifier.start()
        self.addCleanup(verifier.stop)
        self.path = "/nix/store/00000000000000000000000000000000-neo"
        self.openssl = Path("/nix/store/openssl/bin/openssl")
        self.metadata = {
            "narHash": "sha256-hash", "narSize": 512, "references": [], "signatures": ["upstream:signature"],
        }
        self.caches = [
            {"cache": platform.PRIMARY_CACHE, "key": "project:public"},
            {"cache": "https://upstream.test", "key": "upstream:public"},
        ]

    def test_dependency_uses_upstream_that_can_verify_its_signature_and_bytes(self):
        with patch.object(platform, "remote_info", return_value=self.metadata):
            rows = platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
        self.assertEqual(rows[0]["locations"], [
            {"cache": "https://upstream.test", "signatures": ["upstream:signature"]}
        ])
        self.verify_signature.assert_called_once_with(
            self.openssl, self.path, self.metadata, "upstream:public", ["upstream:signature"]
        )

    def test_project_root_must_be_signed_by_the_project_cache(self):
        with patch.object(platform, "remote_info", return_value=self.metadata), self.assertRaisesRegex(
            ValueError, "No approved signed cache"
        ):
            platform.closure_rows({self.path: self.metadata}, {"neo": self.path}, self.caches, self.openssl)

    def test_cache_metadata_must_match_the_built_package(self):
        for field, changed in (("narHash", "sha256-wrong"), ("narSize", 1), ("references", ["extra"])):
            with self.subTest(field=field), patch.object(
                platform, "remote_info", return_value={**self.metadata, field: changed}
            ), self.assertRaisesRegex(ValueError, "Remote NAR identity"):
                platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)

    def test_missing_signature_stops_publication_before_pinning(self):
        toolchain = "/nix/store/11111111111111111111111111111111-neo-toolchain"
        signed = {**self.metadata, "signatures": ["project:signature"]}
        closure = {self.path: {**signed, "references": [toolchain]}, toolchain: signed}
        with (patch.object(platform, "output", return_value=json.dumps(closure)),
              patch.object(platform, "remote_info", side_effect=lambda cache, path: closure[path]),
              patch.object(platform, "verify_metadata_signature", side_effect=ValueError("invalid signature")),
              patch.object(subprocess, "run") as command,
              self.assertRaisesRegex(ValueError, "invalid signature")):
            platform.publish_closure({"pair": self.path}, toolchain, "aarch64-linux", "0.18.0",
                                     self.caches, {}, self.openssl)
        command.assert_called_once_with(
            ["cachix", "push", "neohaskell", self.path], check=True, env={},
        )

    def test_release_smoke_uses_reported_pair_and_detects_changed_bytes_or_version(self):
        version = "1.2.3"
        system = "aarch64-linux"
        target = platform.TARGETS[system]
        plan = {"id": "attempt", "version": version,
                "contract_registry_sha256": platform.candidate.contract_registry_sha256()}
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary).resolve()
            repo = SimpleNamespace(root=directory)
            pair = directory / "neo-pair"
            toolchain = directory / "neo-toolchain"
            toolchain.mkdir()
            (pair / "bin").mkdir(parents=True)
            link = pair / platform.TOOLCHAIN_LINK
            link.parent.mkdir(parents=True)
            link.symlink_to(toolchain)
            roots = {"pair": str(pair)}
            for name in ("neo", "neoctl"):
                root = directory / name
                roots[name] = str(root)
                (root / "bin").mkdir(parents=True)
                program = root / "bin" / name
                program.write_text(f"#!/bin/sh\necho '{name} {version}'\n")
                program.chmod(0o755)
                (pair / "bin" / name).symlink_to(program)
            log = directory / "commands"
            nix = directory / "nix"
            nix.write_text("""#!/bin/sh
case "$*" in
  *builtins.currentSystem) echo aarch64-linux ;;
  *neoToolchains.aarch64-linux.storePath) echo "$EXPECTED_TOOLCHAIN" ;;
  *) exit 95 ;;
esac
""")
            nix.chmod(0o755)
            (pair / "bin/neo").write_text("""#!/bin/sh
if [ "$1" = "--version" ]; then echo "neo 1.2.3"; exit; fi
echo "$*" >> "$COMMAND_LOG"
case "$*" in
  "--ci new release-smoke") mkdir "$3" ;;
  "--ci build"|"--ci test") test "${PWD##*/}" = release-smoke ;;
  *) exit 96 ;;
esac
""")
            report = {"roots": roots, "toolchain": str(toolchain)}
            references = [roots["neo"], roots["neoctl"], str(toolchain)]
            local = {path: {**self.metadata, "references": references if path == str(pair) else []}
                     for path in [str(pair), *references]}
            paths = {path: {"nar_hash": info["narHash"], "nar_size": info["narSize"],
                            "references": info["references"]} for path, info in local.items()}
            run = subprocess.run

            def acquire_or_run(command, **kwargs):
                if command[:2] != ["nix", "build"]:
                    return run(command, **kwargs)
                self.assertEqual(command[-1], str(pair))
                options = {command[i + 1]: command[i + 2] for i, arg in enumerate(command) if arg == "--option"}
                self.assertEqual(options["max-jobs"], "0")
                self.assertEqual(options["builders"], "")
                self.assertEqual(options["require-sigs"], "true")
                self.assertNotIn("--store", command)
                command[command.index("--out-link") + 1].symlink_to(command[-1])

            with (patch.object(platform, "check_platform_inputs", return_value={}),
                  patch.object(platform, "read_platform_report", return_value=(report, paths)),
                  patch.object(platform, "output", side_effect=lambda *args: json.dumps(local)),
                  patch.object(platform, "smoke_neoctl") as smoke_neoctl,
                  patch.object(subprocess, "run", side_effect=acquire_or_run),
                  patch.dict(os.environ, PATH=str(directory) + os.pathsep + os.environ["PATH"],
                             EXPECTED_TOOLCHAIN=str(toolchain), COMMAND_LOG=str(log))):
                args = (repo, plan, "revision", target, directory, directory)
                platform.smoke_built_platform(*args)
                self.assertEqual(smoke_neoctl.call_args.args[0], pair / "bin/neoctl")
                expected_commands = ["--ci new release-smoke", "--ci build", "--ci test"]
                self.assertEqual(log.read_text().splitlines(), expected_commands)
                local[str(pair)]["narSize"] += 1
                with self.assertRaisesRegex(ValueError, "Acquired closure differs"):
                    platform.smoke_built_platform(*args)
                local[str(pair)]["narSize"] -= 1
                (pair / "bin" / "neo").write_text("#!/bin/sh\necho 'neo 1.2.2'\n")
                with self.assertRaisesRegex(ValueError, "exact release identity"):
                    platform.smoke_built_platform(*args)
                self.assertEqual(log.read_text().splitlines(), expected_commands)

    def test_pair_requires_the_exact_starter_toolchain_as_a_direct_reference(self):
        toolchain = "/nix/store/11111111111111111111111111111111-neo-toolchain"
        different = "/nix/store/22222222222222222222222222222222-neo-toolchain"
        for references in ([], [different], [toolchain, different]):
            with self.subTest(references=references), self.assertRaisesRegex(ValueError, toolchain):
                platform.pair_closure(self.path, toolchain, {self.path: {"references": references}}, "aarch64-linux")

    def test_rejects_an_oversized_closure_before_upload(self):
        toolchain = "/nix/store/11111111111111111111111111111111-neo-toolchain"
        references = [f"/nix/store/{index:032d}-package" for index in range(513)]
        closure = {
            self.path: {"references": [toolchain]},
            toolchain: {"references": references[:512]},
        }
        self.assertEqual(platform.pair_closure(self.path, toolchain, closure, "aarch64-darwin"), closure)

        closure[toolchain]["references"] = references
        with (patch.object(platform, "output", return_value=json.dumps(closure)),
              patch.object(subprocess, "run") as command,
              self.assertRaisesRegex(ValueError, f"{toolchain} has 513 direct references.*512")):
            platform.publish_closure({"pair": self.path}, toolchain, "aarch64-darwin", "1.2.3",
                                     self.caches, {}, self.openssl)
        command.assert_not_called()

    def test_read_only_store_cleanup_preserves_external_symlink_target(self):
        with tempfile.TemporaryDirectory() as temporary:
            workspace = Path(temporary)
            outside = workspace / "outside"
            outside.write_text("keep")
            outside.chmod(0o444)
            with platform.isolated_store_directory(workspace) as store:
                contents = store / "contents"
                contents.mkdir()
                (contents / "external").symlink_to(outside)
                contents.chmod(0o555)
            self.assertFalse(store.exists())
            self.assertEqual(stat.S_IMODE(outside.stat().st_mode), 0o444)

    def test_isolated_store_directory_resolves_symlinked_workspace(self):
        with tempfile.TemporaryDirectory() as temporary:
            parent = Path(temporary).resolve()
            workspace = parent / "workspace"
            workspace.mkdir()
            alias = parent / "alias"
            alias.symlink_to(workspace, target_is_directory=True)
            with platform.isolated_store_directory(alias) as store:
                self.assertEqual(store.parent, workspace)
            self.assertFalse(store.exists())

    @unittest.skipUnless(shutil.which("openssl"), "OpenSSL is required for Ed25519 validation")
    def test_pinned_openssl_checks_signed_cache_fingerprint_despite_path_shadowing(self):
        openssl = Path(shutil.which("openssl")).resolve()
        path = "/nix/store/3161xhazkr55b1vi5h0a43zk377kf4sq-gcc-14.3.0-libgcc"
        metadata = {
            "narHash": "sha256-OGq2IyLKpiivGddIhF1huPNJ8a9NlnajirII8YxqWOU=", "narSize": 153928,
            "references": [],
        }
        key = "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
        signature = (
            "hydra.iohk.io:JRiQoYMZMdtysbhZuXS9EVpwEZ1tWYMxN4l/f1L8LgKMjRnnsF9IeZHnLpG1Zi0aelYGBD9+azuntTg2fBWwCQ=="
        )
        with tempfile.TemporaryDirectory() as temporary:
            shadow = Path(temporary) / "openssl"
            shadow.write_text("#!/bin/sh\nexit 77\n")
            shadow.chmod(0o755)
            with (patch.dict(os.environ, PATH=temporary),
                  patch.object(platform, "output", return_value="1raqda6g225jiaipd5jdmzqlkwxqc5fq8j6p36pji9na48ivcsiq")):
                self.metadata_signature(openssl, path, metadata, key, [signature])
                with self.assertRaises(subprocess.CalledProcessError):
                    self.metadata_signature(openssl, path, {**metadata, "narSize": 153929}, key, [signature])

    def test_installer_version_reports_the_release_revision_and_target(self):
        revision = "abcdef" * 6 + "0123"
        target = "aarch64-apple-darwin"
        version = "0.18.0"
        for output in ("neo-installer 0.18.0", f"neo-installer {version} (development, {target})"):
            with self.subTest(output=output), patch.object(subprocess, "run", return_value=subprocess.CompletedProcess(
                [], 0, stdout=(output + "\n").encode(), stderr=b""
            )), self.assertRaisesRegex(ValueError, "exact release identity"):
                platform.observe_versions({"neo-installer": "/binary"}, version, revision, target, {})


if __name__ == "__main__":
    unittest.main()
