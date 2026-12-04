from datetime import datetime, timedelta, timezone
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory
import unittest
from zipfile import ZipFile

sys.dont_write_bytecode = True
SKILL = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(SKILL / "scripts/releases"))
from assemble_candidate import TARGETS
import candidate
import engine


REVISION = "1" * 40
WORKFLOW_REVISION = "2" * 40
INSTALLER = "Build the native installer and publish its signed packages"
CLI = "Build and inspect the standalone CLI"
SMOKE = "Exercise the developer tools in the built package"
CONSUMER = "Run the generated-project contract with the standalone CLI"
RELEASE_SELF_TEST = "Release engine self-tests (offline)"
REHEARSAL_SEED = "Freeze the starter at the reviewed main revision"
REHEARSAL_PLATFORM = "Verify the reviewed main release build path"
UPLOAD = "Run actions/upload-artifact@v7"
CHECKOUT = "Run actions/checkout@v7.0.1"
NIX = "Run DeterminateSystems/determinate-nix-action@v3.24.3"
RUST = "Run dtolnay/rust-toolchain@1.94.0"
RUST_CACHE = "Run Swatinem/rust-cache@v2"
CACHIX = "Run cachix/cachix-action@v17"
DOWNLOAD = "Run actions/download-artifact@v8"
RUNNER_FAMILIES = {
    "x86_64-linux": ("ubuntu-24.04", "ubuntu-24.04"),
    "aarch64-linux": ("ubuntu-24.04-arm", "ubuntu-24.04-arm"),
    "aarch64-darwin": ("macos-15", "macos-15-arm64"),
}


def instant(seconds):
    return (datetime(2026, 12, 3, tzinfo=timezone.utc) + timedelta(seconds=seconds)).strftime("%Y-%m-%dT%H:%M:%SZ")


def step(name, start, end, conclusion="success"):
    return {"name": name, "started_at": instant(start), "completed_at": instant(end),
            "status": "completed", "conclusion": conclusion}


def sha(data):
    return hashlib.sha256(data).hexdigest()


class ReleaseTiming(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        self.plan = engine.identify({
            "source_sha": "3" * 40, "group": "platform", "kind": "release", "version": "0.18.0",
            "distribution_policy": "installer-v1", "target_policy": "native-v2",
            "contract_registry_sha256": candidate.contract_registry_sha256(),
        })
        self.run_record = {
            "id": 123, "run_attempt": 1, "head_sha": WORKFLOW_REVISION, "head_branch": "main",
            "path": ".github/workflows/semantic-release.yml", "status": "completed", "run_started_at": instant(0),
            "repository": {"id": 456, "full_name": engine.REPOSITORY}, "head_repository": {"id": 456},
            "referenced_workflows": [{"path": f"{engine.REPOSITORY}/.github/workflows/release-build.yml@{WORKFLOW_REVISION}",
                                      "sha": WORKFLOW_REVISION}],
        }
        self.jobs, self.artifacts, self.platforms, self.files = [], [], {}, {}
        self.prepare = self.job("prepare", 2, 7, [
            step(CHECKOUT, 2, 3), step('Run echo "revision=$(git rev-parse HEAD)" >> "$GITHUB_OUTPUT"', 3, 3),
            step("Release engine self-tests (offline)", 3, 6),
            step('Run ./.agents/skills/neohaskell-release/scripts/semantic-release orchestrate --operation "$OPERATION" '
                 '--attempt "$ATTEMPT" --reason "$REASON"', 6, 7), step("Post " + CHECKOUT, 7, 7),
        ])
        self.seed = self.job("build_release / seed", 10, 13, [
            step(CHECKOUT, 10, 10), step(RELEASE_SELF_TEST, 10, 10, "skipped"), step(NIX, 10, 11),
            step("Freeze the starter at the merged release revision", 11, 12), step(REHEARSAL_SEED, 12, 12, "skipped"),
            step(UPLOAD, 12, 13), step("Post " + NIX, 13, 13), step("Post " + CHECKOUT, 13, 13),
        ])
        starter = {
            "neo-starter-flake.nix": b"frozen flake", "neo-starter-cabal.project": b"frozen project",
            "neo-starter-flake.lock": json.dumps({"nodes": {"neohaskell": {"locked": {"rev": REVISION}}}}).encode(),
            "neo-compatibility.json": b"{}",
        }
        self.archive(10, "inputs-" + self.plan["id"], 12, {
            **starter, "plan.json": json.dumps({"revision": REVISION, "plan": self.plan}).encode(),
        })
        for artifact_id, (system, target) in enumerate(TARGETS.items(), start=11):
            native = system != "aarch64-linux"
            consumer = system == "x86_64-linux"
            steps = [
                step(CHECKOUT, 17, 18), step(RUST, 18, 19), step(RUST_CACHE, 19, 20), step(NIX, 20, 25), step(CACHIX, 25, 28),
                step("Select the starter Cabal cache", 28, 29, "success" if consumer else "skipped"),
                step("Restore installed starter libraries", 29, 30, "success" if consumer else "skipped"),
                step(DOWNLOAD, 30, 31), step(CLI, 31, 42, "success" if native else "skipped"), step(INSTALLER, 42, 65),
                step(SMOKE, 65, 75), step(CONSUMER, 75, 84, "success" if consumer else "skipped"),
                step(REHEARSAL_PLATFORM, 84, 84, "skipped"), step(UPLOAD, 84, 90), step("Post " + CACHIX, 90, 91), step("Post " + NIX, 91, 94),
                step("Post " + RUST_CACHE, 94, 99), step("Post " + CHECKOUT, 99, 609),
            ]
            runner, image = RUNNER_FAMILIES[system]
            job = self.job(f"build_release / Verify {system} release tools", 17, 609, steps)
            job["labels"] = [runner]
            self.platforms[system] = job
            stage_names = ("openssl", "native-installer", "starter-toolchain", "nix-pair", "nix-neo", "nix-neoctl",
                           "cache-push", "cache-metadata", "cache-pin")
            (self.directory / f"job-{job['id']}.log").write_text("\n".join([
                f"{instant(17)} ##[group]Runner Image", f"{instant(17)} Image: {image}",
                f"{instant(17)} Version: 20261203.1", f"{instant(17)} ##[endgroup]",
                *(f"{instant(45 + number)} release-stage {name} success 1000" for number, name in enumerate(stage_names)),
            ]))
            starter_hashes = {name: sha(starter["neo-starter-" + name]) for name in ("flake.nix", "flake.lock", "cabal.project")}
            roots = {name: f"/nix/store/{index:032d}-{name}" for index, name in enumerate(("pair", "neo", "neoctl"))}
            toolchain = "/nix/store/33333333333333333333333333333333-neo-toolchain"
            installer_name = f"neo-installer-{target}"
            binary_name = f"neo-{target}"
            installer = b"native installer"
            binary = b"standalone binary"
            location = {"cache": "https://neohaskell.cachix.org", "signatures": []}
            paths = [{"store_path": path, "references": [roots["neo"], roots["neoctl"], toolchain]
                      if path == roots["pair"] else [], "locations": [location]} for path in (*roots.values(), toolchain)]
            identities = {"native-installer": {"name": installer_name, "sha256": sha(installer), "size": len(installer)}}
            if native:
                identities["native-neo"] = {"name": binary_name, "sha256": sha(binary), "size": len(binary)}
            report = {"system": system, "target": target, "attempt": self.plan["id"], "revision": REVISION,
                      "version": self.plan["version"], "starter_hashes": starter_hashes, "roots": roots,
                      "toolchain": toolchain, "paths": paths, "native": identities}
            files = {f"platforms/{installer_name}": installer,
                     f"platforms/platform-{target}.json": json.dumps(report).encode()}
            if native:
                files[f"native/{binary_name}"] = binary
                files.update({"native/" + name: data for name, data in starter.items()})
                files[f"native/receipt-{target}.json"] = json.dumps({
                    "attempt": self.plan["id"], "revision": REVISION, "target": target, "group": "platform",
                    "binary_hash": sha(binary), "native_verified": True, "starter_hashes": starter_hashes,
                }).encode()
            if consumer:
                files["native/consumer.json"] = json.dumps({
                    "attempt": self.plan["id"], "revision": REVISION, "binary_hash": sha(binary), "verified": True,
                }).encode()
            self.archive(artifact_id, f"ci-release-{self.plan['id']}-{target}", 86, files)
            self.files[system] = (artifact_id, files)

    def job(self, name, start, end, steps):
        row = {**step(name, start, end), "id": len(self.jobs) + 1, "run_id": 123, "run_attempt": 1,
               "head_sha": WORKFLOW_REVISION, "created_at": instant(start - 1), "runner_group_name": "GitHub Actions",
               "html_url": "https://example.test/job", "steps": [step("Set up job", start, start),
                 *steps, step("Complete job", end, end)]}
        self.jobs.append(row)
        return row

    def archive(self, artifact_id, name, created, files):
        with ZipFile(self.directory / f"artifact-{artifact_id}.zip", "w") as archive:
            for path, bytes_ in files.items():
                archive.writestr(path, bytes_)
        path = self.directory / f"artifact-{artifact_id}.zip"
        record = {"id": artifact_id, "name": name, "expired": False, "created_at": instant(created),
                  "digest": "sha256:" + sha(path.read_bytes()),
                  "workflow_run": {"id": 123, "head_sha": WORKFLOW_REVISION, "repository_id": 456}}
        self.artifacts = [old for old in self.artifacts if old["id"] != artifact_id] + [record]

    def check(self, expected=0, *, reason=None):
        for name, content in {"run": self.run_record, "jobs": {"jobs": self.jobs, "total_count": len(self.jobs)},
                              "artifacts": {"artifacts": self.artifacts, "total_count": len(self.artifacts)}}.items():
            (self.directory / f"{name}.json").write_text(json.dumps(content))
        result = subprocess.run([sys.executable, SKILL / "scripts/release-timing", "--offline", "--evidence", self.directory,
                                 "--run-id", "123", "--run-attempt", "1", "--release-attempt", self.plan["id"],
                                 "--workflow-revision", WORKFLOW_REVISION, "--source-revision", REVISION],
                                text=True, capture_output=True, check=False)
        self.assertEqual(result.returncode, expected, result.stdout + result.stderr)
        report = json.loads(result.stdout)
        if reason:
            self.assertIn(reason, "\n".join(report["errors"]))
        return report

    def test_all_platforms_complete_at_limit_including_cleanup(self):
        report = self.check()
        self.assertTrue(report["execution_sample_passed"])
        self.assertEqual(set(report["platforms"]), {"aarch64-darwin", "aarch64-linux", "x86_64-linux"})
        for platform in report["platforms"].values():
            self.assertEqual(platform["seconds"], 592)
            self.assertEqual(platform["queue_seconds"], 1)
            self.assertEqual(platform["critical_path_seconds"], 607)
            self.assertEqual(platform["critical_execution_seconds"], 600)
            self.assertEqual(platform["installer_stage_ms"]["cache-metadata"], 1000)
            self.assertEqual(platform["cache_observations"]["condition"], "unclassified")

    def test_601_combined_seconds_fails_even_when_platform_is_under_limit(self):
        self.platforms["aarch64-darwin"]["completed_at"] = instant(610)
        report = self.check(1, reason="aarch64-darwin: Critical execution exceeds 600 seconds")
        self.assertEqual(report["platforms"]["aarch64-darwin"]["critical_execution_seconds"], 601)

    def test_long_preparation_or_seed_fails_even_with_a_short_platform(self):
        self.run_record["run_started_at"] = instant(-800)
        for platform in self.platforms.values():
            platform["steps"][-2]["completed_at"] = instant(104)
            platform["steps"][-1] = step("Complete job", 105, 105)
            platform["completed_at"] = instant(105)
        for job in (self.prepare, self.seed):
            with self.subTest(job=job["name"]):
                original_prepare, original_job = self.prepare.copy(), job.copy()
                if job is self.seed:
                    self.prepare.update(created_at=instant(-702), started_at=instant(-701), completed_at=instant(-700),
                                        steps=[{**item, "started_at": instant(-701), "completed_at": instant(-700)}
                                               for item in self.prepare["steps"]])
                job.update(created_at=instant(-601), started_at=instant(-600))
                report = self.check(1, reason="aarch64-darwin: Critical execution exceeds 600 seconds")
                self.assertEqual(report["platforms"]["aarch64-darwin"]["seconds"], 88)
                self.prepare.update(original_prepare)
                job.update(original_job)

    def test_fixture_covers_the_release_workflow_runner_matrix_and_steps(self):
        workflow = (SKILL.parents[2] / ".github/workflows/release-build.yml").read_text()
        rows = re.findall(r"(?m)^          - system: (\S+)\n            target: (\S+)\n            runner: (\S+)\n            native_neo: (true|false)$", workflow)
        self.assertEqual(sorted(rows), sorted((system, TARGETS[system], runner,
                                              str(TARGETS[system] in engine.targets_for({"target_policy": engine.TARGET_POLICY})).lower())
                                             for system, (runner, _) in RUNNER_FAMILIES.items()))
        seed, platform = workflow.split("\n  platform:\n")
        for job, source in ((self.seed, seed), *((job, platform) for job in self.platforms.values())):
            with self.subTest(job=job["name"]):
                workflow_steps = [name or "Run " + action for name, action in re.findall(
                    r"(?m)^      - (?:name: (.+)|uses: (\S+))$", source
                )]
                self.assertEqual(workflow_steps, [item["name"] for item in job["steps"][1:-1]
                                                 if not item["name"].startswith("Post ")])

    def test_historical_production_run_has_no_rehearsal_steps(self):
        for job in self.jobs:
            job["steps"] = [step for step in job["steps"]
                            if job is self.prepare or step["name"] not in (RELEASE_SELF_TEST, REHEARSAL_SEED, REHEARSAL_PLATFORM)]
        self.check(0)

    def test_active_rehearsal_step_in_production_cannot_pass(self):
        row = next(step for step in self.seed["steps"] if step["name"] == REHEARSAL_SEED)
        row["conclusion"] = "success"
        self.check(1, reason=f"{REHEARSAL_SEED} ended with success")

    def test_missing_platform_cannot_pass(self):
        self.jobs.remove(self.platforms["aarch64-linux"])
        self.check(1, reason="Expected one name build_release / Verify aarch64-linux release tools")

    def test_failed_post_step_cannot_pass(self):
        self.platforms["aarch64-darwin"]["steps"][-2]["conclusion"] = "failure"
        self.check(1, reason="Post Run actions/checkout@v7.0.1 ended with failure")

    def test_skipped_required_consumer_cannot_pass(self):
        linux = self.platforms["x86_64-linux"]
        next(step for step in linux["steps"] if step["name"] == CONSUMER)["conclusion"] = "skipped"
        self.check(1, reason="contract with the standalone CLI ended with skipped")

    def test_jobs_from_another_attempt_cannot_pass(self):
        self.platforms["aarch64-linux"]["run_attempt"] = 2
        self.check(1, reason="Mixed run provenance")

    def test_artifact_from_another_upload_cannot_pass(self):
        self.artifacts[-1]["created_at"] = instant(83)
        self.check(1, reason="not from this upload interval")

    def test_wrong_artifact_digest_cannot_pass(self):
        self.artifacts[-1]["digest"] = "sha256:" + "0" * 64
        self.check(1, reason="Archive digest differs")

    def test_upload_with_missing_or_wrong_consumer_receipt_cannot_pass(self):
        artifact_id, files = self.files["x86_64-linux"]
        name = self.artifacts[-1]["name"]
        for receipt in (None, b'{"verified": true}'):
            with self.subTest(receipt=receipt):
                if receipt is None:
                    files.pop("native/consumer.json")
                else:
                    files["native/consumer.json"] = receipt
                self.archive(artifact_id, name, 86, files)
                self.check(1, reason="archive files" if receipt is None else "mismatched standalone consumer")

    def test_uncounted_producer_cannot_pass(self):
        self.job("prepare-new-cache", 7, 9, [])
        self.check(1, reason="critical-path cost is unaccounted for")

    def test_active_legacy_producer_cannot_pass(self):
        legacy = self.job("platform_seed", 7, 9, [])
        self.check(1, reason="Legacy release job was not skipped: platform_seed")
        legacy.update(conclusion="skipped", steps=[])
        self.check()

    def test_missing_required_setup_transfer_or_cleanup_cannot_pass(self):
        for job, names in ((self.prepare, (CHECKOUT, "Post " + CHECKOUT)),
                           (self.seed, (NIX, "Post " + NIX)),
                           (self.platforms["aarch64-darwin"], (CHECKOUT, RUST, RUST_CACHE, NIX, CACHIX, DOWNLOAD,
                                                              "Post " + RUST_CACHE, "Post " + NIX, "Post " + CACHIX,
                                                              "Post " + CHECKOUT))):
            for name in names:
                with self.subTest(job=job["name"], step=name):
                    original = job["steps"]
                    job["steps"] = [item for item in original if item["name"] != name]
                    self.check(1, reason=f"Expected one name {name}; found 0")
                    job["steps"] = original

    def test_wrong_hosted_runner_image_or_label_cannot_pass(self):
        job = self.platforms["aarch64-darwin"]
        log = self.directory / f"job-{job['id']}.log"
        original = log.read_text()
        log.write_text(original.replace("Image: macos-15-arm64", "Image: macos-15-intel"))
        self.check(1, reason="Expected macos-15-arm64 runner image for aarch64-darwin")
        log.write_text(original)
        job["labels"] = ["macos-15-intel"]
        self.check(1, reason="Expected macos-15 runner label for aarch64-darwin")

    def test_missing_stage_cannot_pass(self):
        job_id = self.platforms["aarch64-linux"]["id"]
        log = self.directory / f"job-{job_id}.log"
        log.write_text(log.read_text().rsplit("\n", 1)[0])
        self.check(1, reason="Incomplete installer stage observations")


if __name__ == "__main__":
    unittest.main()
