import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

import yaml


def workflow(name):
    return yaml.load(Path(f".github/workflows/{name}.yml").read_text(), Loader=yaml.BaseLoader)


def script(job, name):
    return next(s["run"] for s in job["steps"] if s.get("name", "").startswith(name))


CI = workflow("ci")["jobs"]
RECOVERY = workflow("cache-recovery")
PACKAGE = RECOVERY["jobs"]["package"]
PUBLISH = RECOVERY["jobs"]["publish-cache"]
PAIR = "/nix/store/" + "a" * 32 + "-neo-pair"
LIMIT = 140 * 1024 * 1024
WARNING = 100 * 1024 * 1024
PUSH = """
ip() { echo "default via address dev test"; }
cat() { echo 0; }
cachix() { test "$*" == "push neohaskell" && command cat > "$RUNNER_TEMP/sent" && test "$UPLOAD" == success; }
""" + script(PUBLISH, "Publish the tested")


class Recovery(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.stage = self.root / "verified-stores/verified-store-package"
        self.stage.mkdir(parents=True)
        self.sha = subprocess.check_output(["git", "rev-parse", "HEAD"], text=True).strip()
        tree = subprocess.check_output(["git", "rev-parse", "HEAD^{tree}"], text=True).strip()
        self.row = dict(attr="neo-pair", outPath=PAIR, drvPath="pair.drv",
                        narSize=LIMIT, cached=False, narHash="hash", references=[])
        self.receipt = dict(commit=self.sha, tree=tree, system="x86_64-linux", outputs=[self.row])

    def shell(self, body, ok=True, **env):
        result = subprocess.run(
            ["bash", "-eo", "pipefail", "-c", body], capture_output=True, text=True,
            env={"PATH": str(self.root) + os.pathsep + os.environ["PATH"],
                 "RUNNER_TEMP": str(self.root), "GITHUB_STEP_SUMMARY": str(self.root / "summary"),
                 "GITHUB_SHA": self.sha, "RECEIPT": json.dumps(self.receipt), **env})
        self.assertEqual(result.returncode == 0, ok, result.stdout + result.stderr)
        return result.stdout

    def test_share_only_when_both_jobs_run_on_the_trusted_queue(self):
        for trusted, framework, package, expected in (
            ("true", "true", "true", "true"),
            ("false", "true", "true", "false"),
            ("true", "false", "true", "false"),
            ("true", "true", "false", "false"),
            ("true", "false", "false", "false"),
        ):
            with self.subTest(trusted=trusted, framework=framework, package=package):
                output = self.root / "job-output"
                output.write_text("")
                self.shell(script(CI["changes"], "Select shared"), TRUSTED_QUEUE=trusted,
                           FRAMEWORK=framework, PACKAGE=package, GITHUB_OUTPUT=str(output))
                self.assertEqual(output.read_text().strip(), f"shared={expected}")
                jobs = {"changes": {"result": "success", "outputs": {"shared": expected}}}
                for result in ("skipped", "success", "failure", "cancelled"):
                    jobs["shared"] = {"result": result}
                    required = "success" if expected == "true" else "skipped"
                    self.shell(script(CI["verify"], "Require each"), result == required,
                               JOBS=json.dumps(jobs))

    def test_both_consumers_require_the_same_artifact_before_building(self):
        self.assertIn("shared", CI["verify"]["needs"])
        self.assertNotIn("secrets.", str(CI["shared"]))
        for job, first_build in (("framework", "Build and test"), ("package", "Build and verify")):
            self.assertCountEqual(CI[job]["needs"], ["changes", "shared"])
            steps = CI[job]["steps"]
            download, = (s for s in steps if "download-artifact" in s.get("uses", ""))
            self.assertEqual(download["with"]["artifact-ids"], "${{ needs.shared.outputs.artifact }}")
            self.assertEqual(download["with"]["digest-mismatch"], "error")
            restore = next(s for s in steps if s.get("name", "").startswith("Restore shared"))
            self.assertEqual(download["if"], CI["shared"]["if"])
            self.assertEqual(restore["if"], CI["shared"]["if"])
            self.assertLess(steps.index(download), steps.index(restore))
            self.assertLess(steps.index(restore), next(i for i, step in enumerate(steps)
                                                     if step.get("name", "").startswith(first_build)))

    def test_missing_or_changed_shared_artifact_stops_before_import(self):
        stage = self.root / "shared"
        stage.mkdir()
        (stage / "outputs.json").write_text(json.dumps(self.receipt))
        archive = stage / "outputs.zst"
        archive.write_bytes(b"original")
        digest = subprocess.check_output(["bash", "-ec", "sha256sum outputs.* | sha256sum"],
                                         cwd=stage, text=True).split()[0]
        body = 'python3() { touch "$RUNNER_TEMP/accepted"; }\n' + script(CI["package"], "Restore shared")
        self.shell(body, SHARED_DIGEST=digest)
        (self.root / "accepted").unlink()
        archive.write_bytes(b"changed")
        self.shell(body, False, SHARED_DIGEST=digest)
        archive.unlink()
        self.shell(body, False, SHARED_DIGEST=digest)
        self.assertFalse((self.root / "accepted").exists())

    def test_only_explicit_verified_publish_can_use_the_environment(self):
        inputs = RECOVERY["on"]["workflow_dispatch"]["inputs"]
        self.assertEqual(list(inputs), ["mode"])
        self.assertEqual(inputs["mode"]["default"], "plan")
        self.assertNotIn("environment", PACKAGE)
        self.assertNotIn("secrets.", str(PACKAGE))
        self.assertEqual(PACKAGE["steps"][-1]["if"], "inputs.mode == 'publish'")
        self.assertEqual(PUBLISH["environment"], "ci-cache")
        index = next(i for i, step in enumerate(PUBLISH["steps"]) if "secrets." in str(step))
        guard, push = PUBLISH["steps"][index-1:index+1]
        self.assertEqual(guard, PACKAGE["steps"][0])
        self.assertNotIn("continue-on-error", guard)
        self.assertNotIn("continue-on-error", push)
        self.assertNotIn("if", push)
        self.assertIn("needs.package.result == 'success' && inputs.mode == 'publish'", PUBLISH["if"])
        self.assertEqual([s["name"] for s in PUBLISH["steps"] if "secrets." in str(s)],
                         ["Publish the tested store paths"])
        for name in ("Build and verify", "Verify the packaged pair"):
            self.assertEqual(script(PACKAGE, name), script(CI["package"], name))

    def test_each_selected_producer_downloads_into_its_own_directory_in_this_run(self):
        downloads = [step for step in PUBLISH["steps"]
                     if step.get("uses", "").startswith("actions/download-artifact@")]
        selectors = {
            "verified-store-package": "github.event_name == 'workflow_dispatch' || inputs.package",
            "verified-store-framework": "github.event_name == 'merge_group' && inputs.framework",
        }
        self.assertCountEqual([step["with"].get("name") for step in downloads], selectors.keys())
        for step in downloads:
            name = step["with"]["name"]
            self.assertEqual(step["if"], selectors[name])
            self.assertEqual(step["with"], {"name": name, "path": "${{ runner.temp }}/verified-stores/" + name})
            self.assertNotIn("continue-on-error", step)

    def test_both_guards_reject_foreign_unprotected_and_stale_sources(self):
        current = dict(GITHUB_REPOSITORY="neohaskell/NeoHaskell", GITHUB_REF="refs/heads/main",
                       GITHUB_REF_PROTECTED="true", MODE="publish", TIP=self.sha)
        for job in (PACKAGE, PUBLISH):
            guard = 'gh() { echo "$TIP"; }\n' + script(job, "Require the protected main tip")
            self.shell(guard, **current)
            for key, value in (("GITHUB_REF", "refs/tags/main"), ("GITHUB_REPOSITORY", "fork/repo"),
                               ("GITHUB_REF_PROTECTED", "false"), ("TIP", "moved"), ("MODE", "other")):
                self.shell(guard, False, **{**current, key: value})

    def test_stale_tip_prevents_the_push(self):
        (self.root / "cache-misses").write_text(PAIR + "\n")
        body = """
gh() { echo "$TIP"; }
""" + script(PUBLISH, "Require the protected main tip") + PUSH
        for tip in ("changed", self.sha):
            self.shell(body, tip == self.sha, TIP=tip, MODE="publish", CACHIX_AUTH_TOKEN="fixture",
                       GITHUB_REPOSITORY="neohaskell/NeoHaskell", GITHUB_REF="refs/heads/main",
                       GITHUB_REF_PROTECTED="true", UPLOAD="success")
            self.assertEqual((self.root / "sent").exists(), tip == self.sha)
        self.assertEqual((self.root / "sent").read_text(), PAIR + "\n")

    def test_plan_counts_get_misses_even_when_batch_omits_them(self):
        plan = """
python3() { echo "$RECEIPT"; }
curl() { echo '[]'; }
zstd() { cat; }
nix-store() { touch "$RUNNER_TEMP/export"; }
""" + script(PACKAGE, "Measure missing")
        self.shell(plan, MODE="plan")
        self.assertIn(f"{LIMIT}  false  {PAIR}", (self.root / "summary").read_text())
        self.row["narSize"] += 1
        self.shell(plan, False, MODE="publish")
        self.row["cached"] = True
        self.shell(plan, MODE="plan")
        self.assertIn("Missing NAR bytes: 0 /", (self.root / "summary").read_text())
        self.assertFalse((self.root / "export").exists())
        self.row.update(narSize=LIMIT, cached=False)
        self.shell(plan, MODE="publish")
        self.assertTrue((self.root / "export").exists())

    def test_ci_stages_large_misses_and_warns_only_above_100_mib(self):
        body = r"""
python3() { echo "$RECEIPT"; }
nix-store() { test "$1" == --export && printf '%s\n' "${@:2}"; }
zstd() { cat; }
""" + script(CI["package"], "Stage tested outputs")
        self.receipt["outputs"].append(dict(self.row, cached=True, outPath=PAIR + "-cached"))
        for size in (WARNING - 1, WARNING, WARNING + 1, LIMIT + 1):
            with self.subTest(size=size):
                self.row["narSize"] = size
                temp = self.root / str(size)
                log = self.shell(body, GITHUB_EVENT_NAME="merge_group", RUNNER_TEMP=str(temp))
                self.assertEqual("::warning::" in log, size > WARNING)
                self.assertEqual((temp / "verified-store/outputs.zst").read_text(), PAIR + "\n")
        self.row["narSize"] = "invalid"
        self.shell(body, False, GITHUB_EVENT_NAME="merge_group")

    def import_script(self, framework=False):
        body = script(PUBLISH, "Import only verified")
        body = body.replace("${{ github.event_name == 'merge_group' && inputs.framework }}", str(framework).lower())
        body = body.replace("${{ github.event_name == 'workflow_dispatch' || inputs.package }}", "true")
        for key in ("outputs", Path(PAIR).name):
            (self.stage / f"{key}.zst").write_text(PAIR + "\n")
        body = """
nix() {
  case "$*" in
    eval*) echo "$INVENTORY" ;;
    "path-info -r"*) echo "$CLOSURE" ;;
    "path-info --stdin"*) echo "$METADATA" ;;
    *) return 1 ;;
  esac
}
zstd() { cat "$2"; }
nix-store() { if [[ "$1" == --import ]]; then cat; fi; }
curl() { echo "$MISSING"; }
""" + body
        return body

    def test_import_only_current_owned_and_reachable_bytes(self):
        body = self.import_script()
        for change, event, closure, missing, ok in (
            ({}, "workflow_dispatch", PAIR, [], True),
            ({"narSize": WARNING}, "merge_group", PAIR, [], True),
            ({"narSize": LIMIT + 1}, "merge_group", PAIR, [], True),
            ({"narSize": "invalid"}, "merge_group", PAIR, [], False),
            ({"narHash": "tampered"}, "merge_group", PAIR, [], False),
            ({}, "merge_group", PAIR, ["outside"], False),
            ({"narSize": LIMIT + 1}, "workflow_dispatch", PAIR, [], False),
            ({"drvPath": "foreign"}, "workflow_dispatch", PAIR, [], False),
            ({"narHash": "tampered"}, "workflow_dispatch", PAIR, [], False),
            ({}, "workflow_dispatch", "unrelated", [], False),
            ({}, "workflow_dispatch", PAIR, ["outside"], False),
        ):
            with self.subTest(change=change, event=event, closure=closure, missing=missing):
                receipt = dict(self.receipt, outputs=[{**self.row, **change}])
                (self.stage / "outputs.json").write_text(json.dumps(receipt))
                actual = dict(self.row, narSize=change.get("narSize", LIMIT))
                self.shell(body, ok, GITHUB_EVENT_NAME=event, CLOSURE=closure,
                           INVENTORY=json.dumps({"neo-pair": ["pair.drv", PAIR]}),
                           MISSING=json.dumps(missing), METADATA=json.dumps({PAIR: actual}))

    def test_queue_warns_on_combined_misses_and_pushes_each_path_once(self):
        body = self.import_script(framework=True)
        framework = self.stage.parent / "verified-store-framework"
        framework.mkdir()
        self.row["narSize"] = WARNING // 2
        core = dict(self.row, attr="core", outPath="/nix/store/" + "b" * 32 + "-core", narSize=WARNING // 2 + 1)
        rows = [self.row, core]
        (self.stage / "outputs.json").write_text(json.dumps(self.receipt))
        (framework / "outputs.json").write_text(json.dumps(dict(self.receipt, outputs=rows)))
        paths = PAIR + "\n" + core["outPath"] + "\n"
        (framework / "outputs.zst").write_text(paths)
        log = self.shell(body, GITHUB_EVENT_NAME="merge_group", CLOSURE=paths.strip(), MISSING="[]",
                         INVENTORY=json.dumps({r["attr"]: [r["drvPath"], r["outPath"]] for r in rows}),
                         METADATA=json.dumps({r["outPath"]: r for r in rows}))
        self.assertRegex(log, rf"::warning::.*{WARNING + 1}")
        for status in ("failure", "success"):
            self.shell(PUSH, status == "success", UPLOAD=status, CACHIX_AUTH_TOKEN="fixture")
            self.assertEqual((self.root / "sent").read_text(), paths)

    def test_cached_parent_is_restored_after_its_missing_dependency(self):
        body = self.import_script()
        child = "/nix/store/" + "b" * 32 + "-child"
        parent = "/nix/store/" + "c" * 32 + "-parent"
        rows = [dict(self.row, narSize=100, references=[parent]),
                dict(self.row, attr="parent", narSize=100, outPath=parent, cached=True, references=[child]),
                dict(self.row, attr="child", narSize=100, outPath=child)]
        (self.stage / "outputs.json").write_text(json.dumps(dict(self.receipt, outputs=rows)))
        (self.stage / f"{Path(child).name}.zst").write_text(child + "\n")
        store = self.root / "nix-store"
        store.write_text('#!/bin/sh\ngrep -Fxq "$CHILD" "$RUNNER_TEMP/imported" || exit 1\ntouch "$RUNNER_TEMP/restored"\n')
        store.chmod(0o755)
        self.shell(body, GITHUB_EVENT_NAME="workflow_dispatch", CHILD=child, MISSING="[]",
                   CLOSURE="\n".join([PAIR, child]),
                   INVENTORY=json.dumps({r["attr"]: [r["drvPath"], r["outPath"]] for r in rows}),
                   METADATA=json.dumps({r["outPath"]: r for r in rows}))
        self.assertTrue((self.root / "restored").exists())

    def test_readback_requires_signed_matching_contents_and_a_receipt(self):
        (self.root / "outputs.json").write_text(json.dumps(self.receipt))
        (self.root / "cache-misses").write_text("")
        store = self.root / "nix-store"
        store.write_text("""#!/bin/sh
case "$*" in
  *"max-jobs 0"*"require-sigs true"*) test "$SIGNED" != untrusted ;;
  *) exit 1 ;;
esac
""")
        store.chmod(0o755)
        body = """
nix() {
  if [[ "$1" == store ]]; then test "$SIGNED" == yes; else echo "$RESULT"; fi
}
""" + script(PUBLISH, "Verify the signed outputs")
        for event in ("merge_group", "workflow_dispatch"):
            for signed, size, ok in (("yes", LIMIT, True), ("untrusted", LIMIT, False),
                                     ("yes", 1, False), ("yes", None, False)):
                with self.subTest(event=event, signed=signed, size=size):
                    result = {} if size is None else {PAIR: dict(self.row, narSize=size)}
                    self.shell(body, ok, GITHUB_EVENT_NAME=event, SIGNED=signed, RESULT=json.dumps(result))
        self.shell(body, False, GITHUB_EVENT_NAME="workflow_dispatch", SIGNED="no",
                   RESULT=json.dumps({PAIR: self.row}))
        for receipt in ("", "123"):
            self.shell(script(CI["ci-gate"], "Require verification"), bool(receipt),
                       VERIFICATION="success", CACHE_SELECTED="true",
                       CACHE_PUBLICATION="success", CACHE_RECEIPT=receipt)


if __name__ == "__main__":
    unittest.main()
