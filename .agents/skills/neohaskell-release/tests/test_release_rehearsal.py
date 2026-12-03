from contextlib import contextmanager, redirect_stdout
from dataclasses import asdict, replace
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
from zipfile import ZipFile

sys.dont_write_bytecode = True
SKILL = Path(__file__).resolve().parents[1]
ROOT = SKILL.parents[2]
sys.path.insert(0, str(SKILL / "scripts/releases"))
import candidate
import engine
import installer_platform
import rehearsal
import test_release_timing as timing_fixture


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
        payload = self.source.write_seed(directory)
        hashes = rehearsal.apply_seed(self.source.repo, self.source.run, directory)
        self.assertEqual(hashes, payload["files"])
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
        self.log = f"Pushing 1 paths (0 are already present) using zstd to cache neohaskell ⏳\nPushing {self.pair} (512 B)\n\nAll done.\n"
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
        return {"--version": "cachix 1.12.1", "pin": "--keep-days", "push": "--jobs --num-concurrent-chunks"}[command[1]]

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
        return subprocess.CompletedProcess(command, 0, self.log)

    def publish(self):
        with patch.dict(os.environ, {}, clear=True):
            return rehearsal.publish(self.run, self.system, self.built, self.local, [], "sentinel")

    def test_exact_finite_pin_and_successful_upload_observation(self):
        report = self.publish()
        self.assertEqual(self.operations, [
            ["push", "--jobs", "4", "--num-concurrent-chunks", "2", "neohaskell", self.pair],
            ["pin", "neohaskell", self.name, self.pair, "--keep-days", "1"],
        ])
        self.assertEqual(report["upload"], {"condition": "uploaded", "paths": 1, "logical_nar_bytes": 512})
        self.assertEqual(report["pin"]["revision"], 1)
        self.assertNotEqual(self.run.pin(self.system), replace(self.run, run_attempt=3).pin(self.system))

    def test_deduplication_is_not_upload_evidence(self):
        self.log = "Nothing to push - all store paths are already on Cachix.\n"
        self.assertEqual(self.publish()["upload"], {"condition": "deduplicated", "paths": 0, "logical_nar_bytes": 0})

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
                    self.assertEqual(self.publish()["closure_nar_bytes"], size)
                    self.assertEqual([operation[0] for operation in self.operations], ["push", "pin"])
                else:
                    self.snapshots = iter([])
                    with self.assertRaisesRegex(ValueError, "admission limit"):
                        self.publish()
                    self.assertFalse(self.operations)

    def test_unknown_cli_output_is_not_evidence(self):
        self.log = "All done.\n"
        with self.assertRaisesRegex(ValueError, "Unsupported Cachix push evidence"):
            self.publish()
        self.assertEqual([op[0] for op in self.operations], ["push"])


class RehearsalArchives(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        self.source = SourceFixture(self.directory)
        self.repo, self.run = self.source.repo, self.source.run
        self.inputs = self.directory / "inputs"
        self.seed = self.source.write_seed(self.inputs)
        self.pair = "/nix/store/00000000000000000000000000000000-neo-pair"
        self.raw = self.directory / "raw"
        self.raw.mkdir()
        self.platforms = {}
        self.save_archive("seed", self.inputs)
        self.outputs = {}
        try:
            for system, target in rehearsal.TARGETS.items():
                self.record_platform(system, target)
        finally:
            self.repo.git("restore", "neo/starter")

    def save_archive(self, role, source):
        directory = self.raw / self.run.artifact(role)
        directory.mkdir()
        path = directory / "archive"
        with ZipFile(path, "w") as archive:
            for member in source.rglob("*"):
                if member.is_file():
                    archive.write(member, member.relative_to(source))
        return path

    def record_platform(self, system, target):
        env = {**self.source.environ, "ImageOS": "runner-image", "ImageVersion": "20261203.1", "CACHIX_AUTH_TOKEN": "fixture-token"}
        out = self.directory / system
        roots = {"pair": self.pair, "neo": self.pair, "neoctl": self.pair}
        workspace = self.directory / "package-work"
        network = {
            "pin": {"name": self.run.pin(system), "root": self.pair, "keep_days": 1, "revision": 1},
            "verified_paths": 1, "closure_nar_bytes": 512, "closure_sha256": "0" * 64,
            "upload": {"condition": "uploaded", "paths": 1, "logical_nar_bytes": 512},
        }
        acquire = {"closure_paths": 1, "installed_nar_bytes": 512, "build_recipes": 0, "post_gc_download_paths": 0}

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

        def cabal(cabal_evidence, prefix):
            self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
            if cabal_evidence is not None:
                for phase in ("build", "test"):
                    directory = cabal_evidence / f"{prefix}-{phase}"
                    directory.mkdir(parents=True)
                    (directory / "plan.json").write_bytes(b"{}")
                    (directory / "identity.json").write_text(json.dumps({
                        "plan_sha256": timing_fixture.sha(b"{}"), "registrations": {"fixture": "abi"},
                    }))

        with patch.dict(os.environ, env), patch.object(engine, "Repo", return_value=self.repo), \
                patch.object(sys, "argv", ["rehearsal.py", "platform", target, str(self.inputs), str(out)]), \
                patch.object(installer_platform, "output", return_value=system), \
                patch.object(installer_platform, "build_native_neo", side_effect=native), \
                patch.object(installer_platform, "build_platform", side_effect=package), \
                patch.object(installer_platform, "package_closure", return_value={}), \
                patch.object(rehearsal, "publish", return_value=network) as write_cache, \
                patch.object(installer_platform, "verify_clean_store", return_value=acquire), \
                patch.object(installer_platform, "smoke_package", side_effect=lambda *_, cabal_evidence: cabal(cabal_evidence, "package")), \
                patch.object(installer_platform, "run_consumer_contract", side_effect=lambda *_, cabal_evidence: cabal(cabal_evidence, "standalone")), \
                redirect_stdout(io.StringIO()):
            self.repo.git("restore", "neo/starter")
            rehearsal.main()
            self.assertNotIn("CACHIX_AUTH_TOKEN", os.environ)
            self.assertEqual(write_cache.call_args.args[-1], "fixture-token")
        self.platforms[system] = self.save_archive(system, out)
        self.outputs[system] = out / rehearsal.LAYOUT

    def test_platform_closure_size_controls_transfer(self):
        bundle = f"{rehearsal.LAYOUT}/bundle.json"
        native = rehearsal.native_targets(self.repo, self.run)
        for system, size, admitted in CLOSURE_SIZE_CASES:
            with self.subTest(system=system, size=size):
                payload = io.BytesIO()
                with ZipFile(self.platforms[system]) as original, ZipFile(payload, "w") as archive:
                    report = json.loads(original.read(bundle))
                    report["network"]["closure_nar_bytes"] = size
                    report["acquisition"]["installed_nar_bytes"] = size
                    for name in original.namelist():
                        archive.writestr(name, candidate.canonical_json(report) if name == bundle else original.read(name))
                with ZipFile(payload) as archive:
                    args = (archive, self.run, system, rehearsal.TARGETS[system] in native, self.seed["files"])
                    if admitted:
                        self.assertEqual(rehearsal.archive_platform(*args)["network"]["closure_nar_bytes"], size)
                    else:
                        with self.assertRaisesRegex(ValueError, "Invalid rehearsal retention or acquisition evidence"):
                            rehearsal.archive_platform(*args)

    def test_whole_transfer_binds_raw_archives_and_refuses_another_retry(self):
        receipt = self.directory / "transfer.json"
        rehearsal.verify_transfer(self.repo, self.run, self.raw, receipt)
        observed = json.loads(receipt.read_bytes())
        self.assertEqual(observed["archives"], {self.run.artifact(role): "sha256:" + timing_fixture.sha(path.read_bytes())
                                               for role, path in {"seed": self.raw / self.run.artifact("seed") / "archive",
                                                                  **self.platforms}.items()})
        with self.assertRaisesRegex(ValueError, "current run"):
            rehearsal.verify_transfer(self.repo, replace(self.run, run_attempt=3), self.raw, receipt)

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
                    artifact.mkdir()
                    with ZipFile(self.platforms[system]) as archive:
                        archive.extractall(artifact)
                    if repack:
                        original = artifact / rehearsal.LAYOUT
                        (artifact / "platforms").mkdir()
                        shutil.copyfile(original / f"installer/neo-installer-{target}", artifact / f"platforms/neo-installer-{target}")
                        shutil.copyfile(original / "bundle.json", artifact / f"platforms/platform-{target}.json")
                        if (original / "standalone").is_dir():
                            shutil.copytree(original / "standalone", artifact / "native")
                            shutil.copyfile(original / "bundle.json", artifact / f"native/receipt-{target}.json")
                            if system == "x86_64-linux":
                                shutil.copyfile(original / "bundle.json", artifact / "native/consumer.json")
                out = self.directory / ("repacked-output" if repack else "renamed-output")
                with self.assertRaisesRegex(ValueError if repack else FileNotFoundError,
                                            "Native build identity" if repack else "consumer.json"):
                    driver.assemble_ci_outputs(self.repo, plan, self.run.source_sha, downloads, out)
                self.assertFalse((out / "candidate.json").exists())

    def timing(self):
        fixture = timing_fixture.ReleaseTiming()
        fixture.directory = self.directory
        fixture.jobs, fixture.artifacts = [], []
        at = timing_fixture.step
        runner = timing_fixture
        (self.directory / "run.json").write_text(json.dumps({
            "id": 42, "run_attempt": 2, "head_sha": self.run.event_sha, "head_branch": "main", "path": rehearsal.CALLER,
            "status": "completed", "conclusion": "success", "event": "workflow_dispatch", "run_started_at": runner.instant(0),
            "repository": {"id": 456, "full_name": self.run.repository}, "head_repository": {"id": 456},
            "referenced_workflows": [{"path": f"{self.run.repository}/{rehearsal.WORKER}@{self.run.event_sha}", "sha": self.run.event_sha}],
        }))
        seed = fixture.job("rehearse / seed", 10, 31, [at(runner.CHECKOUT, 10, 11), at(runner.RELEASE_SELF_TEST, 11, 12), at(runner.NIX, 12, 13),
            at("Freeze the starter at the merged release revision", 13, 13, "skipped"), at(runner.REHEARSAL_SEED, 13, 25),
            at(runner.UPLOAD, 25, 28), at("Post " + runner.NIX, 28, 29), at("Post " + runner.CHECKOUT, 29, 31)])
        seed["labels"] = ["ubuntu-latest"]
        for system in self.platforms:
            consumer = system == "x86_64-linux"
            job = fixture.job(f"rehearse / Verify {system} release tools", 40, 560, [
                *(at(name, 40, 42) for name in (runner.CHECKOUT, runner.RUST, runner.RUST_CACHE, runner.NIX, runner.CACHIX)),
                *(at(name, 42, 43, "success" if consumer else "skipped") for name in ("Select the starter Cabal cache", "Restore installed starter libraries")),
                at(runner.DOWNLOAD, 43, 50), *(at(name, 50, 50, "skipped") for name in (runner.CLI, runner.INSTALLER, runner.SMOKE, runner.CONSUMER)),
                at(runner.REHEARSAL_PLATFORM, 50, 535), at(runner.UPLOAD, 535, 540),
                at("Post " + runner.CACHIX, 540, 541), at("Post " + runner.NIX, 541, 543),
                at("Post " + runner.RUST_CACHE, 543, 546), at("Post " + runner.CHECKOUT, 546, 560),
            ])
            label, image = runner.RUNNER_FAMILIES[system]
            job["labels"] = [label]
            key = f"ci-rehearsal-neohaskell-rust-v1-{system}-12345678"
            names = () if system == "aarch64-linux" else ("standalone",)
            names += ("openssl", "native-installer", "starter-toolchain", "nix-pair", "nix-neo", "nix-neoctl", "cache-push",
                      "cache-metadata", "cache-pin", "empty-store-acquisition", "package-smoke")
            if consumer:
                names += ("generated-consumer",)
            (self.directory / f"job-{job['id']}.log").write_text("\n".join([
                f"{runner.instant(40)} ##[group]Runner Image", f"{runner.instant(40)} Image: {image}",
                f"{runner.instant(40)} Version: 20261203.1", f"{runner.instant(41)} ##[group]{runner.RUST_CACHE}",
                f"{runner.instant(41)} Restore Key:", f"{runner.instant(41)}     {key}",
                f"{runner.instant(41)} Cache Key:", f"{runner.instant(41)}     {key}-23456789",
                f"{runner.instant(41)} No cache found.", f"{runner.instant(42)} ##[group]{runner.NIX}",
                *(f"{runner.instant(52)} release-stage {name} success 1000" for name in names),
                f"{runner.instant(540)} Post job cleanup.", f"{runner.instant(541)} Post job cleanup.",
                f"{runner.instant(542)} ##[start-action display=Run nix-installer;id=__nix-installer]",
                f"{runner.instant(542)} Post job cleanup.",
                f"{runner.instant(543).replace('Z', '.1000000Z')} ##[end-action id=__nix-installer;outcome=success;conclusion=success;duration_ms=1000]",
                f"{runner.instant(543).replace('Z', '.2000000Z')} Post job cleanup.",
                f"{runner.instant(544)} Restore Key:", f"{runner.instant(544)}     {key}",
                f"{runner.instant(544)} Cache Key:", f"{runner.instant(544)}     {key}-23456789",
                f"{runner.instant(544)} ... Cleaning cargo registry (cache-all-crates: false) ...",
                f"{runner.instant(545)} ... Saving cache ...",
                f"{runner.instant(546).replace('Z', '.1000000Z')} Sent 123 of 123 (100.0%), 1.0 MBs/sec",
                f"{runner.instant(546).replace('Z', '.2000000Z')} Post job cleanup.",
            ]))
        transfer = fixture.job("transfer", 570, 629, [at(runner.CHECKOUT, 570, 575), at(runner.DOWNLOAD, 575, 605),
            at("Verify the transferred rehearsal archives", 605, 610), at(runner.UPLOAD, 610, 615),
            at("Remove the rehearsal transfer files", 615, 625), at("Post " + runner.CHECKOUT, 625, 629)])
        transfer["labels"] = ["ubuntu-latest"]
        for job in fixture.jobs:
            job.update(run_id=42, run_attempt=2, head_sha=self.run.event_sha)
            for number, step in enumerate(job["steps"], 1):
                step["number"] = number
        evidence = self.directory / "transfer.json"
        rehearsal.verify_transfer(self.repo, self.run, self.raw, evidence)
        fixture.archive(20, "rehearsal-transfer-42-2", 611, {"rehearsal-transfer.json": evidence.read_bytes()})
        for i, (role, source) in enumerate({"seed": self.raw / self.run.artifact("seed") / "archive", **self.platforms}.items(), 21):
            name = self.run.artifact(role)
            fixture.archive(i, name, 26 if role == "seed" else 536, {})
            shutil.copyfile(source, self.directory / f"artifact-{i}.zip")
            fixture.artifacts[-1]["digest"] = "sha256:" + runner.sha(source.read_bytes())
        for artifact in fixture.artifacts:
            artifact["workflow_run"].update(id=42, head_sha=self.run.event_sha)
        (self.directory / "artifacts.json").write_text(json.dumps({"artifacts": fixture.artifacts, "total_count": len(fixture.artifacts)}))
        return fixture.jobs

    def run_timing(self, jobs):
        (self.directory / "jobs.json").write_text(json.dumps({"jobs": jobs, "total_count": len(jobs)}))
        result = subprocess.run([sys.executable, SKILL / "scripts/release-timing", "--offline", "--rehearsal", "--evidence", self.directory,
                                 "--run-id", "42", "--run-attempt", "2", "--workflow-revision", self.run.event_sha],
                                capture_output=True, text=True, env={**os.environ, "NEOHASKELL_ROOT": str(self.repo.root)})
        self.assertTrue(result.stdout, result.stderr)
        return result.returncode, json.loads(result.stdout)

    def test_timing_charges_seed_and_transfer_including_cleanup_and_does_not_certify_fixtures(self):
        jobs = self.timing()
        status, report = self.run_timing(jobs)
        self.assertEqual(status, 0, report)
        self.assertFalse(report["hosted_execution_sample_passed"])
        self.assertEqual(report["platforms"]["x86_64-linux"]["critical_execution_seconds"], 600)
        self.assertEqual(report["platforms"]["x86_64-linux"]["critical_path_seconds"], 619)
        self.assertEqual(report["platforms"]["x86_64-linux"]["rust_cache"], {"restore": "miss", "post": "uploaded"})
        jobs[-1]["completed_at"] = timing_fixture.instant(630)
        status, report = self.run_timing(jobs)
        self.assertEqual(status, 1, report)
        self.assertTrue(any("exceeds 600 seconds" in error for error in report["errors"]))

    def test_timing_requires_rust_cache_post_work_unless_restore_matched_exactly(self):
        jobs = self.timing()
        job = next(job for job in jobs if job["name"] == "rehearse / Verify x86_64-linux release tools")
        path = self.directory / f"job-{job['id']}.log"
        original = path.read_text()
        key = "ci-rehearsal-neohaskell-rust-v1-x86_64-linux-12345678"
        upload = "Sent 123 of 123 (100.0%), 1.0 MBs/sec"
        for result, matched, exact, report in (("fallback", f"{key}-3456789a", "false", "uploaded"),
                                               ("exact", f"{key}-23456789", "true", "up-to-date")):
            with self.subTest(result=result):
                log = original.replace("No cache found.", f'Restored from cache key "{matched}" full match: {exact}.')
                if result == "exact":
                    log = re.sub(r"(?ms)(Post job cleanup\.\n)\S+ Restore Key:.*?Sent 123 of 123[^\n]*",
                                 rf"\g<1>{timing_fixture.instant(544)} Cache up-to-date.", log)
                path.write_text(log)
                status, evidence = self.run_timing(jobs)
                self.assertEqual(status, 0, evidence)
                self.assertEqual(evidence["platforms"]["x86_64-linux"]["rust_cache"], {"restore": result, "post": report})

        for message, replacement, error in (
            ("... Saving cache ...", "", "Missing Rust cache post-job cleanup and save"),
            (upload, "Cache up-to-date.", "Missing successful Rust cache post-job upload"),
            (upload, "Sent 122 of 123 (100.0%), 1.0 MBs/sec", "Missing successful Rust cache post-job upload"),
            (upload, f"{upload}\n{timing_fixture.instant(546).replace('Z', '.1500000Z')} ##[warning]unable to finalize", "Rust cache post-job failed"),
            ("No cache found.", f"##[warning]Failed to restore: denied\n{timing_fixture.instant(41)} No cache found.", "Rust cache restore failed"),
            (key, "v0-rust-consumer-contract-Linux-x64-12345678", "Missing isolated Rust cache restore configuration"),
        ):
            with self.subTest(replacement=replacement):
                path.write_text(original.replace(message, replacement))
                status, evidence = self.run_timing(jobs)
                self.assertEqual(status, 1, evidence)
                self.assertIn(error, evidence["errors"][0])

    def test_timing_binds_rust_cache_evidence_to_the_named_steps(self):
        jobs = self.timing()
        job = next(job for job in jobs if job["name"] == "rehearse / Verify x86_64-linux release tools")
        path = self.directory / f"job-{job['id']}.log"
        original = path.read_text()
        at = timing_fixture.instant
        rust = f"{at(543).replace('Z', '.2000000Z')} Post job cleanup.\n"
        checkout = f"{at(546).replace('Z', '.2000000Z')} Post job cleanup."
        before, post = original.split(rust)
        upload, after = post.split(checkout)
        key = "ci-rehearsal-neohaskell-rust-v1-x86_64-linux-12345678"
        exact = before.replace("No cache found.", f'Restored from cache key "{key}-23456789" full match: true.')
        rust_warning = f"{at(544)} ##[warning]Failed to save: unable to reserve\n"
        early_upload = re.sub(r"(?m)^\S+ ", at(543).replace("Z", ".1500000Z") + " ", upload)
        for label, log in (
            ("upload in Nix post in Rust's start second", before + early_upload + rust + rust_warning + checkout + after),
            ("exact hit in checkout post in Rust's end second",
             exact + rust + checkout + f"\n{at(546).replace('Z', '.3000000Z')} Cache up-to-date."),
            ("upload after Rust's end second", before + rust + upload.replace(at(546).replace("Z", ".1000000Z"), at(547)) + checkout),
            ("production keys in Rust post", before + rust + upload.replace("ci-rehearsal-neohaskell-rust-v1-", "v0-rust-") + checkout + after),
            ("different full key in Rust post", before + rust + upload.replace(key + "-23456789", key + "-3456789a") + checkout + after),
            ("restore after Rust's end second", original.replace(f"{at(41)} No cache found.", f"{at(43)} No cache found.")),
        ):
            with self.subTest(case=label):
                path.write_text(log)
                status, report = self.run_timing(jobs)
                self.assertEqual(status, 1, report)
                self.assertFalse(report["execution_sample_passed"], report)

    def test_timing_requires_the_offline_release_gate_on_the_measured_path(self):
        jobs = self.timing()
        steps = jobs[0]["steps"]
        gate = next(step for step in steps if step["name"] == timing_fixture.RELEASE_SELF_TEST)
        for conclusion in ("skipped", "failure"):
            with self.subTest(conclusion=conclusion):
                gate["conclusion"] = conclusion
                status, report = self.run_timing(jobs)
                self.assertEqual(status, 1, report)
                self.assertIn(timing_fixture.RELEASE_SELF_TEST, report["errors"][0])
        steps.remove(gate)
        status, report = self.run_timing(jobs)
        self.assertEqual(status, 1, report)
        self.assertIn(timing_fixture.RELEASE_SELF_TEST, report["errors"][0])

    def test_timing_refuses_missing_cleanup_and_corrupted_archive(self):
        jobs = self.timing()
        original = jobs[-1]["steps"]
        jobs[-1]["steps"] = [step for step in original if step["name"] != "Remove the rehearsal transfer files"]
        status, report = self.run_timing(jobs)
        self.assertEqual(status, 1, report)
        self.assertIn("Remove the rehearsal transfer files", report["errors"][0])
        jobs[-1]["steps"] = original
        with (self.directory / "artifact-21.zip").open("ab") as stream:
            stream.write(b"not the downloaded bytes")
        status, report = self.run_timing(jobs)
        self.assertEqual(status, 1, report)
        self.assertIn("Archive digest differs", report["errors"][0])


if __name__ == "__main__":
    unittest.main()
