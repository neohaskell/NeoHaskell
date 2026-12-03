import json
import os
import signal
import subprocess
import shutil
import sys
from pathlib import Path
import stat
import tempfile
from contextlib import nullcontext
from threading import Barrier, Event, Lock
import time
import unittest
from types import SimpleNamespace
from unittest.mock import ANY, patch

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
            self.openssl, self.path, self.metadata, "upstream:public", ["upstream:signature"], ANY
        )

    def test_project_root_must_be_signed_by_the_project_cache(self):
        for primary in (self.metadata, None):
            with (self.subTest(primary=primary), patch.object(platform, "remote_info", return_value=primary) as lookup,
                  self.assertRaisesRegex(ValueError, "No approved signed cache")):
                platform.closure_rows({self.path: self.metadata}, {"neo": self.path}, self.caches, self.openssl)
            lookup.assert_called_once_with(platform.PRIMARY_CACHE, self.path, ANY)

    def test_cache_metadata_must_match_the_built_package(self):
        for field, changed in (("narHash", "sha256-wrong"), ("narSize", 1), ("references", ["extra"])):
            with (self.subTest(field=field), patch.object(platform, "remote_info", return_value={
                **self.metadata, field: changed,
            }) as lookup, self.assertRaisesRegex(ValueError, "Remote NAR identity")):
                platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
            lookup.assert_called_once_with(platform.PRIMARY_CACHE, self.path, ANY)

    def test_invalid_signature_stops_publication_before_pinning(self):
        toolchain = "/nix/store/11111111111111111111111111111111-neo-toolchain"
        signed = {**self.metadata, "signatures": ["project:signature"]}
        closure = {self.path: {**signed, "references": [toolchain]}, toolchain: signed}
        with (patch.object(platform, "output", return_value=json.dumps(closure)),
              patch.object(platform, "remote_info", side_effect=lambda cache, path, verification: closure[path]),
              patch.object(platform, "verify_metadata_signature", side_effect=ValueError("invalid signature")),
              patch.object(subprocess, "run") as command,
              self.assertRaisesRegex(ValueError, "invalid signature")):
            platform.publish_closure({"pair": self.path}, toolchain, "aarch64-linux", "0.18.0",
                                     self.caches, {}, self.openssl)
        command.assert_called_once_with(
            ["cachix", "push", "neohaskell", self.path], check=True, env={},
        )

    def test_production_keeps_permanent_pin_and_attempt_report_after_shared_build(self):
        system = "aarch64-linux"
        target = "aarch64-unknown-linux-gnu"
        revision = "1" * 40
        plan = {"id": "2" * 64, "version": "0.18.0", "target_policy": "native-v2"}
        toolchain = "/nix/store/11111111111111111111111111111111-neo-toolchain"
        starter = {"flake.nix": "3" * 64}
        cache = platform.candidate._registry()[1]["trusted_cache_keys"][0]
        signing_name = cache["key"].split(":", 1)[0]
        signed = {**self.metadata, "signatures": [signing_name + ":signature"]}
        closure = {self.path: {**signed, "references": [toolchain]}, toolchain: signed}
        observations = {"native-installer": {"reported_versions": {"neo-installer": "0.18.0"}}}
        native = {"native-installer": {"name": "neo-installer-" + target, "size": 42, "sha256": "4" * 64}}
        with tempfile.TemporaryDirectory() as temporary:
            out = Path(temporary)
            built = platform.BuiltPlatform({"pair": self.path}, toolchain, self.openssl, out, native, observations)
            with (patch.object(platform, "check_platform_inputs", return_value=starter),
                  patch.object(platform, "build_platform", return_value=nullcontext(built)),
                  patch.object(platform, "output", return_value=json.dumps(closure)),
                  patch.object(platform, "remote_info", side_effect=lambda _, path, __: closure[path]),
                  patch.object(subprocess, "run") as commands, patch.dict(os.environ, CACHIX_AUTH_TOKEN="test-token")):
                platform.build(SimpleNamespace(root=out), plan, revision, target, out / "inputs", out)
            self.assertEqual([call.args[0] for call in commands.call_args_list], [
                ["cachix", "push", "neohaskell", self.path],
                ["cachix", "pin", "neohaskell", "neo-0.18.0-aarch64-linux", self.path, "--keep-forever"],
            ])
            report = json.loads((out / f"platform-{target}.json").read_bytes())
            self.assertEqual(report, {
                "attempt": plan["id"], "revision": revision, "version": "0.18.0", "target": target, "system": system,
                "roots": {"pair": self.path}, "toolchain": toolchain, "native": native, "observations": observations,
                "starter_hashes": starter, "paths": [
                    {"store_path": path, "nar_hash": item["narHash"], "nar_size": item["narSize"],
                     "references": item["references"], "locations": [{"cache": cache["cache"], "signatures": item["signatures"]}]}
                    for path, item in sorted(closure.items())],
            })

    def test_failed_metadata_verification_cannot_pin_or_write_a_platform_report(self):
        failure = ValueError("unclassified failure")
        self.assert_metadata_failure_cannot_publish(failure, lookup_failure=failure)

    def test_sigterm_during_metadata_cleanup_cannot_pin_or_write_a_platform_report(self):
        class SignalOnCleanup(tempfile.TemporaryDirectory):
            def __exit__(self, *args):
                super().__exit__(*args)
                if Path(self.name).name.startswith("release-narinfo-"):
                    os.kill(os.getpid(), signal.SIGTERM)

        def previous_handler(*_):
            self.fail("SIGTERM escaped metadata cleanup")

        previous = signal.signal(signal.SIGTERM, previous_handler)
        self.addCleanup(signal.signal, signal.SIGTERM, previous)
        with patch.object(tempfile, "TemporaryDirectory", SignalOnCleanup):
            self.assert_metadata_failure_cannot_publish(InterruptedError("verification was interrupted"))
        self.assertIs(signal.getsignal(signal.SIGTERM), previous_handler)

    def assert_metadata_failure_cannot_publish(self, failure, *, lookup_failure=None):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            repo = SimpleNamespace(root=root)
            (root / "flake.lock").write_text("{}")
            paths = {name: f"/nix/store/{index:032d}-{name}" for index, name in enumerate(
                ("pair", "neo", "neoctl", "neo-toolchain"))}
            key = platform.candidate._registry()[1]["trusted_cache_keys"][0]["key"].split(":", 1)[0]
            local = {path: {**self.metadata, "signatures": [key + ":signature"],
                            "references": list(paths.values())[1:] if name == "pair" else []}
                     for name, path in paths.items()}

            def installer(repo, revision, target, out):
                binary = out / "neo-installer"
                binary.write_bytes(b"fixture installer")
                return binary

            with (patch.object(platform, "output", return_value=json.dumps(local)),
                  patch.object(platform, "build_installer", side_effect=installer),
                  patch.object(platform, "check_platform_inputs", return_value={}),
                  patch.object(platform, "pinned_openssl", return_value=self.openssl),
                  patch.object(platform, "observe_versions", return_value={}),
                  patch.object(platform, "toolchain_output", return_value=paths["neo-toolchain"]),
                  patch.object(platform, "build_output", side_effect=lambda repo, reference, link: paths[link.name]),
                  patch.object(platform, "verify_pair_members"), patch.object(platform, "verify_toolchain_link"),
                  patch.object(platform, "remote_info", side_effect=lookup_failure or (lambda _, path, __: local[path])),
                  patch.object(subprocess, "run") as command, patch.dict(os.environ, CACHIX_AUTH_TOKEN="test-token")):
                try:
                    with self.assertRaisesRegex(type(failure), str(failure)):
                        platform.build(repo, {"id": "fixture", "version": "0.18.0", "target_policy": "native-v2"},
                                       "revision", "aarch64-unknown-linux-gnu", root / "input", root / "output")
                finally:
                    self.assertEqual(list((root / "output").glob("platform-*.json")), [])
                    command.assert_called_once_with(["cachix", "push", "neohaskell", paths["pair"]], check=True, env=ANY)

    def test_only_confirmed_http_404_permits_fallback_for_an_ambiguous_nix_miss(self):
        missing = (f"don't know how to build these paths:\n  {self.path}\n"
                   f"error: path '{self.path}' is not valid\n").encode()
        upstream = subprocess.CompletedProcess([], 0, json.dumps({self.path: self.metadata}).encode(), b"")
        for status in (b"404", b"403", b"200", b"301"):
            with self.subTest(status=status), patch.object(platform.MetadataVerification, "run", side_effect=[
                subprocess.CompletedProcess([], 1, b"", missing), subprocess.CompletedProcess([], 0, status, b""), upstream,
            ]) as commands:
                if status == b"404":
                    rows = platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
                    self.assertEqual(rows[0]["locations"][0]["cache"], self.caches[1]["cache"])
                    self.assertEqual(commands.call_count, 3)
                else:
                    with self.assertRaisesRegex(ValueError, "Could not confirm absent Nix metadata"):
                        platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
                    self.assertEqual(commands.call_count, 2)
                self.assertEqual(commands.call_args_list[1].args[-1],
                                 f"{platform.PRIMARY_CACHE}/00000000000000000000000000000000.narinfo")

    def test_only_characterized_transient_status_retries_the_same_cache(self):
        temporary = (f"error: unable to download '{platform.PRIMARY_CACHE}/"
                     "00000000000000000000000000000000.narinfo': HTTP error 503\n").encode()
        failure = subprocess.CompletedProcess([], 1, b"", temporary)
        signed = {**self.metadata, "signatures": ["project:signature"]}
        found = subprocess.CompletedProcess([], 0, json.dumps({self.path: signed}).encode(), b"")
        for second in (found, failure):
            with self.subTest(second=second.returncode), patch.object(platform.MetadataVerification, "run",
                                                                      side_effect=[failure, second]) as commands:
                if second is found:
                    rows = platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
                    self.assertEqual(rows[0]["locations"][0]["cache"], platform.PRIMARY_CACHE)
                else:
                    with self.assertRaisesRegex(ValueError, "transport returned HTTP 503 twice"):
                        platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
                self.assertEqual(commands.call_count, 2)
                self.assertEqual(commands.call_args_list[0], commands.call_args_list[1])

    def test_unclassified_or_corrupt_responses_never_query_a_lower_cache(self):
        for response in (subprocess.CompletedProcess([], 1, b"", b"network failed\ncredential=private"),
                         subprocess.CompletedProcess([], 0, b"broken-json", b""),
                         subprocess.CompletedProcess([], 0, json.dumps({"wrong-path": self.metadata}).encode(), b""),
                         subprocess.CompletedProcess([], 0, json.dumps({self.path: None}).encode(), b""),
                         subprocess.CompletedProcess([], 0, f'{{"{self.path}":null,"{self.path}":'.encode()
                                                     + json.dumps(self.metadata).encode() + b"}", b"")):
            with self.subTest(response=response), patch.object(platform.MetadataVerification, "run",
                                                                return_value=response) as commands:
                with self.assertRaisesRegex(ValueError, "Nix metadata") as error:
                    platform.closure_rows({self.path: self.metadata}, {}, self.caches, self.openssl)
                self.assertNotIn("credential=private", str(error.exception))
                self.assertEqual(commands.call_count, 1)

    def test_workers_verify_concurrently_and_keep_sorted_complete_rows(self):
        paths = [f"/nix/store/{index:032d}-package" for index in range(6)]
        cache = {**self.metadata, "signatures": ["project:signature"]}
        release_first = Event()
        pair_started = Barrier(2)
        lock = Lock()
        active, peak = 0, 0
        completed = []

        def fetch(cache_url, path, verification):
            nonlocal active, peak
            with lock:
                active += 1
                peak = max(peak, active)
            if path in paths[:2]:
                pair_started.wait(timeout=5)
            if path == paths[0]:
                self.assertTrue(release_first.wait(timeout=5))
            with lock:
                active -= 1
                completed.append(path)
            if path == paths[1]:
                release_first.set()
            return cache

        with (patch.object(platform, "METADATA_WORKERS", 2), patch.object(platform, "remote_info", side_effect=fetch)):
            rows = platform.closure_rows(dict.fromkeys(reversed(paths), self.metadata), {}, self.caches, self.openssl)
        self.assertEqual(peak, 2)
        self.assertLess(completed.index(paths[1]), completed.index(paths[0]))
        self.assertEqual([row["store_path"] for row in rows], paths)

    def test_a_failed_path_stops_admission_and_reaps_the_other_worker(self):
        with tempfile.TemporaryDirectory() as temporary:
            pid = Path(temporary) / "pid"
            paths = [f"/nix/store/{index:032d}-package" for index in range(5)]

            def fetch(cache, path, verification):
                if path == paths[0]:
                    deadline = time.monotonic() + 5
                    while not (pid.exists() and pid.stat().st_size) and time.monotonic() < deadline:
                        time.sleep(0.01)
                    self.assertTrue(pid.exists() and pid.stat().st_size)
                    raise ValueError("untrusted metadata")
                verification.run(sys.executable, "-c", "import os, signal, sys, time; "
                                 "signal.signal(signal.SIGTERM, signal.SIG_IGN); "
                                 "open(sys.argv[1], 'w').write(str(os.getpid())); time.sleep(30)", pid)

            with (patch.object(platform, "METADATA_WORKERS", 2),
                  patch.object(platform, "remote_info", side_effect=fetch) as query,
                  self.assertRaisesRegex(ValueError, "untrusted metadata")):
                platform.closure_rows(dict.fromkeys(paths, self.metadata), {}, self.caches, self.openssl)
            self.assertEqual({call.args[1] for call in query.call_args_list}, set(paths[:2]))
            with self.assertRaises(ProcessLookupError):
                os.kill(int(pid.read_text()), 0)

    def test_deadline_and_output_limit_do_not_leave_metadata_commands_running(self):
        with tempfile.TemporaryDirectory() as temporary:
            pid = Path(temporary) / "pid"
            verifier = platform.MetadataVerification(temporary, time.monotonic() + 10, Event())
            for limit, code, expected in ((1, "time.sleep(30)", TimeoutError),
                                          (5, "print('x' * 400000, flush=True); time.sleep(30)", ValueError)):
                with self.subTest(expected=expected.__name__):
                    with patch.object(platform, "METADATA_COMMAND_TIMEOUT", limit), self.assertRaises(expected):
                        verifier.run(sys.executable, "-c", "import os, sys, time; "
                                     "open(sys.argv[1], 'w').write(str(os.getpid())); " + code, pid)
                    with self.assertRaises(ProcessLookupError):
                        os.kill(int(pid.read_text()), 0)

    def test_sigterm_cancels_verification_and_reaps_its_child(self):
        with tempfile.TemporaryDirectory() as temporary:
            pid = Path(temporary) / "pid"
            source = """
import installer_platform as platform
import sys

platform.remote_info = lambda cache, path, verification: verification.run(
    sys.executable, '-c', 'import os, sys, time; open(sys.argv[1], "w").write(str(os.getpid())); time.sleep(30)', sys.argv[1])
try:
    platform.closure_rows({'/nix/store/00000000000000000000000000000000-neo': {}}, {}, [{'cache': 'fixture'}], 'openssl')
except InterruptedError:
    sys.exit(37)
"""
            with subprocess.Popen([sys.executable, "-c", source, pid], cwd=Path(platform.__file__).parent) as verifier:
                try:
                    deadline = time.monotonic() + 5
                    while (not (pid.exists() and pid.stat().st_size) and time.monotonic() < deadline
                           and verifier.poll() is None):
                        time.sleep(0.01)
                    self.assertTrue(pid.exists() and pid.stat().st_size)
                    verifier.send_signal(signal.SIGTERM)
                    self.assertEqual(verifier.wait(timeout=5), 37)
                    with self.assertRaises(ProcessLookupError):
                        os.kill(int(pid.read_text()), 0)
                finally:
                    if verifier.poll() is None:
                        verifier.kill()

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
  "--ci new "*) mkdir "$3" && echo "$PWD/$3" > "$COMMAND_LOG.project" ;;
  "--ci build"|"--ci test") test "$PWD" = "$(cat "$COMMAND_LOG.project")" ;;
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
                expected_commands = ["--ci new neo-consumer-probe", "--ci build", "--ci test"]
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
            nix = Path(temporary) / "nix"
            nix.write_text("#!/bin/sh\necho 1raqda6g225jiaipd5jdmzqlkwxqc5fq8j6p36pji9na48ivcsiq\n")
            nix.chmod(0o755)
            verification = platform.MetadataVerification(temporary, time.monotonic() + 10, Event())
            bad_signature = "hydra.iohk.io:" + "A" * 86 + "=="
            with patch.dict(os.environ, PATH=temporary):
                self.metadata_signature(openssl, path, {**metadata, "ca": "fixed:r:sha256:fixture"},
                                        key, [signature], verification)
                with self.assertRaises(subprocess.CalledProcessError):
                    self.metadata_signature(openssl, path, metadata, key, [signature, bad_signature], verification)
                with self.assertRaises(subprocess.CalledProcessError):
                    self.metadata_signature(openssl, path, {**metadata, "narSize": 153929}, key, [signature], verification)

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
