from contextlib import contextmanager, redirect_stdout
import io
import importlib.machinery
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory
from types import SimpleNamespace
import unittest
from unittest.mock import patch

sys.dont_write_bytecode = True
SKILL = Path(__file__).resolve().parents[1]
ROOT = SKILL.parents[2]
sys.path.insert(0, str(SKILL / "scripts/releases"))
import candidate
import engine
import installer_platform
import rehearsal


CLOSURE_SIZE_CASES = (
    ("aarch64-darwin", 15_017_535_064, True),
    ("aarch64-darwin", 16 * 1024**3, True),
    ("aarch64-darwin", 16 * 1024**3 + 1, False),
    ("aarch64-linux", 12 * 1024**3, True),
    ("aarch64-linux", 12 * 1024**3 + 1, False),
    ("x86_64-linux", 12 * 1024**3, True),
    ("x86_64-linux", 12 * 1024**3 + 1, False),
)


def load_script(name):
    loader = importlib.machinery.SourceFileLoader(name, str(SKILL / "scripts" / name))
    spec = importlib.util.spec_from_loader(name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class SourceFixture:
    def __init__(self, directory):
        self.repo = engine.Repo(directory / "source")
        self.repo.root.mkdir()
        self.repo.git("init", "-q")
        files = set(candidate._registry()[1]["source_inputs"]["recipe"] + rehearsal.RECIPE) | set(rehearsal.STARTER_FILES.values())
        for path in files:
            target = self.repo.root / path
            target.parent.mkdir(exist_ok=True, parents=True)
            shutil.copyfile(ROOT / path, target)
        self.repo.git("add", ".")
        self.repo.git("-c", "user.name=Fixture", "-c", "user.email=fixture@example.test", "commit", "-qm", "Source")
        self.revision = self.repo.revision("HEAD")
        self.environ = {
            "GITHUB_ACTIONS": "true", "GITHUB_REPOSITORY": "neohaskell/NeoHaskell", "GITHUB_REF": "refs/heads/main",
            "GITHUB_REF_PROTECTED": "true", "RUNNER_ENVIRONMENT": "github-hosted", "GITHUB_EVENT_NAME": "workflow_dispatch",
            "GITHUB_SHA": self.revision, "GITHUB_WORKFLOW_SHA": self.revision, "GITHUB_RUN_ID": "42", "GITHUB_RUN_ATTEMPT": "2",
            "GITHUB_WORKFLOW_REF": "neohaskell/NeoHaskell/.github/workflows/release-rehearsal.yml@refs/heads/main",
        }
        self.run = rehearsal.authorized_run(self.repo, self.environ)

    def seed_files(self):
        files = {name: (self.repo.root / path).read_bytes() for name, path in rehearsal.STARTER_FILES.items()}
        rev = self.revision.encode()
        files["neo-starter-flake.nix"] = re.sub(rb'(?<=\?rev=)[0-9a-f]{40}|(?<=neohaskellCommit = ")[0-9a-f]{40}', rev,
                                                 files["neo-starter-flake.nix"])
        files["neo-starter-cabal.project"] = re.sub(rb'(?m)^(\s*tag:\s*)[0-9a-f]{40}', rb'\g<1>' + rev,
                                                     files["neo-starter-cabal.project"])
        lock = json.loads(files["neo-starter-flake.lock"])
        node = lock["nodes"]["neohaskell"]
        for key in ("original", "locked"):
            node[key]["rev"] = self.revision
        files["neo-starter-flake.lock"] = candidate.canonical_json(lock)
        files["neo-compatibility.json"] = candidate.canonical_json({
            "schema": "neo-compat/v1", "neo_version": self.run.version,
            "neohaskell": {"repo": node["locked"]["url"], "ref": node["locked"].get("ref", "main"), "source_revision": self.revision},
        })
        return files

    def write_seed(self, out):
        out.mkdir()
        files = self.seed_files()
        payload = rehearsal.seed_payload(self.repo, self.run, files)
        for name, data in {**files, "seed.json": candidate.canonical_json(payload)}.items():
            (out / name).write_bytes(data)
        return payload


class RehearsalAuthority(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        self.source = SourceFixture(self.directory)

    def test_reject_wrong_authority_before_any_build_or_cache_access(self):
        for field, wrong in (
            ("GITHUB_REPOSITORY", "fork/NeoHaskell"), ("GITHUB_REF", "refs/heads/feature"),
            ("GITHUB_EVENT_NAME", "pull_request_target"), ("GITHUB_REF_PROTECTED", "false"),
            ("GITHUB_WORKFLOW_REF", "neohaskell/NeoHaskell/.github/workflows/semantic-release.yml@refs/heads/main"),
            ("GITHUB_WORKFLOW_SHA", "0" * 40), ("GITHUB_SHA", "0" * 40), ("RUNNER_ENVIRONMENT", "self-hosted"),
        ):
            with self.subTest(field=field), patch.dict(os.environ, {**self.source.environ, field: wrong, "CACHIX_AUTH_TOKEN": "fixture-token",
                                                     "CACHIX_SIGNING_KEY": "fixture-key"}), \
                    patch.object(sys, "argv", ["rehearsal.py", "platform", "aarch64-unknown-linux-gnu", "inputs", "out"]), \
                    patch.object(engine, "Repo", return_value=self.source.repo), patch.object(rehearsal, "build") as build:
                with self.assertRaises(ValueError):
                    rehearsal.main()
                build.assert_not_called()
                self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
                self.assertNotIn("CACHIX_SIGNING_KEY", os.environ)

    def test_modified_tooling_is_rejected_even_with_matching_github_shas(self):
        path = self.source.repo.root / rehearsal.WORKER
        path.write_text(path.read_text() + "\n")
        with self.assertRaisesRegex(ValueError, "clean checkout"):
            rehearsal.authorized_run(self.source.repo, self.source.environ)
        with self.assertRaisesRegex(ValueError, "Working source differs"):
            rehearsal.source_run(self.source.repo, self.source.revision, 42, 2)

    def test_seed_validation_rejects_mixed_retry_and_mutated_starter_before_build(self):
        directory = self.directory / "inputs"
        seed = self.source.write_seed(directory)
        args = [self.source.repo, self.source.run, "aarch64-unknown-linux-gnu", directory, self.directory / "out", "token"]
        for wrong_seed in (True, False):
            with self.subTest(wrong_seed=wrong_seed), patch.dict(os.environ, {"ImageOS": "ubuntu24", "ImageVersion": "1"}), \
                    patch.object(installer_platform, "output", return_value="aarch64-linux"), \
                    patch.object(installer_platform, "build_platform") as build, patch.object(rehearsal, "publish") as publish:
                if wrong_seed:
                    changed = {**seed, "run": {**seed["run"], "run_attempt": 1}}
                    (directory / "seed.json").write_bytes(candidate.canonical_json(changed))
                else:
                    (directory / "seed.json").write_bytes(candidate.canonical_json(seed))
                    with (directory / "neo-starter-cabal.project").open("ab") as stream:
                        stream.write(b"\n")
                with self.assertRaises(ValueError):
                    rehearsal.build(*args)
                build.assert_not_called()
                publish.assert_not_called()
        self.assertFalse(args[4].exists())

    def test_current_seed_applies_exact_bytes(self):
        directory = self.directory / "inputs"
        self.source.write_seed(directory)
        rehearsal.apply_seed(self.source.repo, self.source.run, directory)
        for name, path in rehearsal.STARTER_FILES.items():
            self.assertEqual((self.source.repo.root / path).read_bytes(), (directory / name).read_bytes())


class PinReadback(unittest.TestCase):
    def test_anonymous_readback_rejects_an_incomplete_or_ambiguous_pin_list(self):
        pin = {"name": "fixture-pin"}
        with patch.object(rehearsal.http.client, "HTTPSConnection") as connect:
            connection = connect.return_value
            response = connection.getresponse.return_value.__enter__.return_value
            response.status = 200
            response.read.return_value = json.dumps([{"name": "other"}, pin]).encode()
            self.assertEqual(rehearsal.pin_snapshot(pin["name"]), pin)
            connect.assert_called_with("app.cachix.org", timeout=15)
            connection.request.assert_called_with("GET", "/api/v1/cache/neohaskell/pin", headers={"Accept": "application/json"})
            response.read.assert_called_with(rehearsal.PIN_LIST_LIMIT + 1)
            connection.close.assert_called_once()
            for payload in ({"pins": [pin]}, [pin, pin], [pin, {}]):
                response.read.return_value = json.dumps(payload).encode()
                with self.subTest(payload=payload), self.assertRaises(ValueError):
                    rehearsal.pin_snapshot(pin["name"])
            response.status = 403
            with self.assertRaisesRegex(ValueError, "HTTP 403"):
                rehearsal.pin_snapshot(pin["name"])


class CacheEffects(unittest.TestCase):
    def setUp(self):
        self.pair = "/nix/store/00000000000000000000000000000000-neo-pair"
        self.local = {self.pair: {"narHash": "sha256-test", "narSize": 512, "references": []}}
        self.built = SimpleNamespace(roots={"pair": self.pair}, toolchain=self.pair, openssl=Path("/pinned/openssl"))
        self.run = rehearsal.RehearsalRun("neohaskell/NeoHaskell", 42, 2, *("a" * 40,) * 4, "0.20.2", "b" * 64, "c" * 64)
        self.system = "aarch64-darwin"
        self.name = "ci-rehearsal-neohaskell-42-2-aarch64-darwin"
        self.pin = {"name": self.name, "keep": {"tag": "Days", "contents": 1},
                    "lastRevision": {"storePath": self.pair, "revision": 1, "orphaned": False}}
        self.operations = []
        self.failure = None
        self.snapshots = iter([None, None, self.pin])
        for replacement in (
            patch.object(rehearsal, "pin_snapshot", side_effect=self.snapshot),
            patch.object(installer_platform, "output", side_effect=self.help),
            patch.object(installer_platform, "closure_rows", side_effect=self.metadata),
            patch.object(subprocess, "run", side_effect=self.cachix),
        ):
            replacement.start()
            self.addCleanup(replacement.stop)

    def snapshot(self, name):
        self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
        self.assertEqual(name, self.name)
        return next(self.snapshots)

    def help(self, *command):
        self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
        return {"pin": "--keep-days", "push": "--jobs --num-concurrent-chunks"}[command[1]]

    def metadata(self, local, roots, caches, openssl):
        self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
        self.assertEqual(openssl, Path("/pinned/openssl"))
        if self.failure == "metadata":
            raise ValueError("Unapproved signature or NAR identity")
        return [{"store_path": self.pair, "nar_hash": "sha256-test",
                 "nar_size": local[self.pair]["narSize"], "references": []}]

    def cachix(self, command, *, env, **kwargs):
        self.assertEqual(env["CACHIX_AUTH_TOKEN"], "sentinel")
        self.assertNotIn("CACHIX_SIGNING_KEY", env)
        self.assertEqual(command[:3], ["cachix", "--hostname", "https://cachix.org"])
        self.operations.append(command[3:])
        if self.failure == command[3]:
            raise subprocess.CalledProcessError(1, command)
        return subprocess.CompletedProcess(command, 0)

    def publish(self):
        with patch.dict(os.environ, {}, clear=True), redirect_stdout(io.StringIO()):
            rehearsal.publish(self.run, self.system, self.built, self.local, [], "sentinel")

    def test_pushes_and_confirms_a_one_day_pin(self):
        self.publish()
        self.assertEqual(self.operations, [
            ["push", "--jobs", "4", "--num-concurrent-chunks", "2", "neohaskell", self.pair],
            ["pin", "neohaskell", self.name, self.pair, "--keep-days", "1"],
        ])

    def test_upload_failure_never_pins(self):
        self.failure = "push"
        with self.assertRaises(subprocess.CalledProcessError):
            self.publish()
        self.assertEqual([op[0] for op in self.operations], ["push"])

    def test_metadata_failure_never_pins(self):
        self.failure = "metadata"
        with self.assertRaisesRegex(ValueError, "Unapproved signature"):
            self.publish()
        self.assertEqual([op[0] for op in self.operations], ["push"])

    def test_pin_command_failure_is_not_success(self):
        self.failure = "pin"
        with self.assertRaises(subprocess.CalledProcessError):
            self.publish()

    def test_pin_readback_rejects_absence_wrong_root_permanence_and_append(self):
        for readback in (None, {**self.pin, "keep": {"tag": "Forever"}},
                         {**self.pin, "keep": {"tag": "Days", "contents": True}},
                         {**self.pin, "lastRevision": {**self.pin["lastRevision"], "storePath": "/wrong"}},
                         {**self.pin, "lastRevision": {**self.pin["lastRevision"], "revision": 2}}):
            with self.subTest(readback=readback), self.assertRaises(ValueError):
                self.snapshots = iter([None, None, readback])
                self.publish()

    def test_pin_collision_rejects_before_push(self):
        self.snapshots = iter([self.pin])
        with self.assertRaisesRegex(ValueError, "already exists"):
            self.publish()
        self.assertFalse(self.operations)

    def test_platform_closure_size_controls_cache_admission(self):
        for system, size, admitted in CLOSURE_SIZE_CASES:
            with self.subTest(system=system, size=size):
                self.system = system
                self.name = self.run.pin(system)
                self.local[self.pair]["narSize"] = size
                self.operations.clear()
                if admitted:
                    self.snapshots = iter([None, None, {**self.pin, "name": self.name}])
                    self.publish()
                    self.assertEqual([operation[0] for operation in self.operations], ["push", "pin"])
                else:
                    self.snapshots = iter([])
                    with self.assertRaisesRegex(ValueError, "admission limit"):
                        self.publish()
                    self.assertFalse(self.operations)


class RehearsalOutputs(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        self.source = SourceFixture(self.directory)
        self.repo, self.run = self.source.repo, self.source.run
        self.inputs = self.directory / "inputs"
        self.source.write_seed(self.inputs)
        self.pair = "/nix/store/00000000000000000000000000000000-neo-pair"
        self.outputs = {}
        for system, target in rehearsal.TARGETS.items():
            self.record_platform(system, target)
            self.repo.git("restore", "neo/starter")

    def record_platform(self, system, target):
        env = {**self.source.environ, "CACHIX_AUTH_TOKEN": "fixture-token"}
        out = self.directory / system
        roots = {"pair": self.pair, "neo": self.pair, "neoctl": self.pair}
        workspace = self.directory / "package-work"
        checks = []

        def observe(check):
            def record(*_):
                self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
                checks.append(check)
            return record

        def native(repo, version, target, inputs, out, name):
            self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
            out.mkdir()
            (out / name).write_bytes(b"standalone payload")
            for name_ in rehearsal.SEED_FILES:
                shutil.copyfile(inputs / name_, out / name_)
            return out / name

        @contextmanager
        def package(repo, revision, version, target, out, binary):
            self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
            out.mkdir()
            (out / f"neo-installer-{target}").write_bytes(b"installer payload")
            yield installer_platform.BuiltPlatform(roots, self.pair, Path("/openssl"), workspace, {}, {})

        with patch.dict(os.environ, env), patch.object(engine, "Repo", return_value=self.repo), \
                patch.object(sys, "argv", ["rehearsal.py", "platform", target, str(self.inputs), str(out)]), \
                patch.object(installer_platform, "output", return_value=system), \
                patch.object(installer_platform, "build_native_neo", side_effect=native), \
                patch.object(installer_platform, "build_platform", side_effect=package), \
                patch.object(installer_platform, "package_closure", return_value={}), \
                patch.object(rehearsal, "publish", side_effect=observe("signed publication")) as write_cache, \
                patch.object(installer_platform, "verify_clean_store", side_effect=observe("empty-store acquisition")), \
                patch.object(installer_platform, "smoke_package", side_effect=observe("package smoke")), \
                patch.object(installer_platform, "run_consumer_contract", side_effect=observe("standalone consumer")), \
                redirect_stdout(io.StringIO()):
            rehearsal.main()
            self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
            self.assertEqual(write_cache.call_args.args[-1], "fixture-token")
        required = ["signed publication", "empty-store acquisition", "package smoke"]
        if system == "x86_64-linux":
            required.append("standalone consumer")
        self.assertEqual(checks, required)
        self.outputs[system] = out

    def test_actual_production_importer_rejects_renamed_and_repacked_rehearsal_outputs(self):
        driver = load_script("semantic-release")
        plan = engine.identify({"kind": "release", "group": "platform", "source_sha": self.run.source_sha,
                                "target_policy": "native-v2", "distribution_policy": "installer-v1", "version": self.run.version})
        for repack in (False, True):
            with self.subTest(repack=repack), patch.object(engine.Repo, "ledger", return_value={"attempts": [plan]}), \
                    patch.object(engine, "verify_generated", return_value=True):
                downloads = self.directory / ("repacked" if repack else "renamed")
                downloads.mkdir()
                for system, target in rehearsal.TARGETS.items():
                    artifact = downloads / f"ci-release-{plan['id']}-{target}"
                    shutil.copytree(self.outputs[system], artifact)
                    if repack:
                        original = artifact / rehearsal.LAYOUT
                        shutil.copytree(original / "installer", artifact / "platforms")
                        if (original / "standalone").is_dir():
                            shutil.copytree(original / "standalone", artifact / "native")
                out = self.directory / ("repacked-output" if repack else "renamed-output")
                with self.assertRaisesRegex(FileNotFoundError, "consumer.json"):
                    driver.assemble_ci_outputs(self.repo, plan, self.run.source_sha, downloads, out)
                self.assertFalse((out / "candidate.json").exists())


if __name__ == "__main__":
    unittest.main()
