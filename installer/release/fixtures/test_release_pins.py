import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest

import assemble_candidate as assembly
from fixtures.handoff import generate
import rehearsal


ROOT = Path(__file__).resolve().parents[3]
WORKFLOW = ROOT / ".github/workflows/release.yml"
PIN_STEP = "      - name: Pin and verify the release tool pairs\n"
SYSTEMS = ("x86_64-linux", "aarch64-linux", "aarch64-darwin")
TOKEN = "local-fixture-token"

CACHIX_API = '''
import json
import os
from pathlib import Path
import sys

args = sys.argv[1:]
assert "https://app.cachix.org/api/v1/cache/neohaskell/pin" in args, args
state_path = Path(os.environ["PIN_TEST_STATE"])
state = json.loads(state_path.read_text())
if "--data-binary" in args:
    headers = [args[i + 1] for i, arg in enumerate(args) if arg == "--header"]
    if "@-" in headers:
        headers.append(sys.stdin.read().strip())
    assert "Authorization: Bearer local-fixture-token" in headers, headers
    payload = json.loads(args[args.index("--data-binary") + 1])
    state["writes"].append(payload)
    status = state.get("fail", {}).get(payload["name"], 200)
    if status == 200 and not state.get("omit_from_readback"):
        state["pins"] = [pin for pin in state["pins"] if pin["name"] != payload["name"]]
        state["pins"].append({"name": payload["name"], "keep": payload["keep"],
                              "lastRevision": {"storePath": payload["storePath"], "orphaned": False}})
else:
    state["reads"] += 1
    status = 200
    body = json.dumps(state["pins"])
    if "--output" in args:
        Path(args[args.index("--output") + 1]).write_text(body)
    else:
        print(body)
if "--write-out" in args:
    print(status, end="")
state_path.write_text(json.dumps(state))
'''


class ReleasePinTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        temporary = tempfile.TemporaryDirectory()
        cls.addClassCleanup(temporary.cleanup)
        cls.finalization = Path(temporary.name)
        source, inputs, platforms, plan = generate(cls.finalization)
        assets = cls.finalization / "platform-assets"
        assets.mkdir()
        for system in SYSTEMS:
            rehearsal.collect(platforms / f"release-platform-{system}", system, assets)
        distribution = cls.finalization / "release-assets"
        assembly.assemble(source, plan, inputs, distribution, assets, rehearsal=True)
        candidate = json.loads((distribution / "candidate.json").read_text())
        cls.version = plan["version"]
        (cls.finalization / "state.json").write_text(json.dumps({"previous": "neo-v0.0.0"}))
        cls.requests = [{"name": f"neo-pending-{system}",
                         "storePath": candidate["packages"][system]["pair"]["store_path"],
                         "artifacts": [], "keep": {"tag": "Revisions", "contents": 1}} for system in SYSTEMS]

        cls.stable = [{**pin, "name": f"neo-{system}"} for pin, system in zip(cls.requests, SYSTEMS)]
        cls.previous = [cls.pin({**pin, "storePath": pin["storePath"].split("-", 1)[0] + "-neo-pair-0.0.0"})
                        for pin in cls.stable]

    def setUp(self):
        runner = tempfile.TemporaryDirectory()
        self.addCleanup(runner.cleanup)
        self.runner = Path(runner.name)
        self.state = self.runner / "cache.json"
        self.set_state(self.previous)
        (self.runner / "jq").symlink_to(shutil.which("jq"))
        self.command("curl", f"#!{sys.executable}\n" + textwrap.dedent(CACHIX_API))
        self.command("cachix", '#!/bin/bash\nprintf "%s is not valid\\n" "$4" >&2\nexit 1\n')

    def command(self, name, contents):
        path = self.runner / name
        path.write_text(contents)
        path.chmod(0o755)

    @staticmethod
    def pin(request):
        return {"name": request["name"], "keep": request["keep"],
                "lastRevision": {"storePath": request["storePath"], "orphaned": False}}

    def set_state(self, pins, **options):
        self.state.write_text(json.dumps({"pins": pins, "writes": [], "reads": 0, **options}))

    def run_step(self, promote=False):
        step = WORKFLOW.read_text().split(PIN_STEP, 1)[1].split("\n      - ", 1)[0]
        block = step.split("\n        run: &pin_pairs |\n", 1)[1]
        if promote:
            step = WORKFLOW.read_text().split("      - name: Promote the published release tool pairs\n", 1)[1]
            self.assertIn("run: *pin_pairs", step.split("\n      - ", 1)[0])
        pin_set = step.split("PIN_SET: ", 1)[1].splitlines()[0]
        env = {"PATH": str(self.runner), "RUNNER_TEMP": str(self.runner),
               "FINALIZATION": str(self.finalization), "VERSION": self.version,
               "PIN_SET": pin_set, "CACHIX_AUTH_TOKEN": TOKEN, "PIN_TEST_STATE": str(self.state)}
        result = subprocess.run(["/bin/bash", "--noprofile", "--norc", "-eo", "pipefail", "-c", textwrap.dedent(block)],
                                cwd=ROOT, env=env, text=True, capture_output=True, timeout=15)
        return result, json.loads(self.state.read_text())

    def test_pins_all_three_pairs_without_local_store_and_retries_safely(self):
        result, state = self.run_step()
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertCountEqual(self.requests, state["writes"])
        self.assertCountEqual(self.previous + list(map(self.pin, self.requests)), state["pins"])
        self.assertGreaterEqual(state["reads"], 2)
        self.set_state(state["pins"])
        retry, state = self.run_step()
        self.assertEqual(0, retry.returncode, retry.stderr)
        self.assertEqual([], state["writes"])
        self.assertCountEqual(self.previous + list(map(self.pin, self.requests)), state["pins"])

    def test_conflicting_pin_on_last_platform_prevents_all_writes(self):
        pin = self.pin(self.requests[-1])
        conflict = self.pin({**self.requests[-1], "storePath": self.requests[0]["storePath"]})
        orphan = {**pin, "lastRevision": {**pin["lastRevision"], "orphaned": True}}
        expiring = {**pin, "keep": {"tag": "Days", "contents": 7}}
        for extra in ([conflict], [orphan], [expiring], [pin, pin]):
            pins = self.previous + extra
            with self.subTest(pins=pins):
                self.set_state(pins)
                result, state = self.run_step()
                self.assertNotEqual(0, result.returncode)
                self.assertIn(pin["name"], result.stderr)
                self.assertEqual([], state["writes"])
                self.assertEqual(pins, state["pins"])

    def test_partial_writes_keep_the_published_pairs_and_retry_only_missing_changes(self):
        old_pending = [{**pin, "name": req["name"]} for pin, req in zip(self.previous, self.requests)]
        pending = list(map(self.pin, self.requests))
        self.set_state(self.previous + old_pending)
        for promote, targets, protected in [(False, self.requests, self.previous), (True, self.stable, pending)]:
            self.set_state(json.loads(self.state.read_text())["pins"], fail={targets[1]["name"]: 402})
            result, state = self.run_step(promote)
            self.assertNotEqual(0, result.returncode)
            self.assertIn("402", result.stdout + result.stderr)
            self.assertEqual(targets[:2], state["writes"])
            for pin in protected:
                self.assertIn(pin, state["pins"])
            self.set_state(state["pins"])
            retry, state = self.run_step(promote)
            self.assertEqual(0, retry.returncode, retry.stderr)
            self.assertEqual(targets[1:], state["writes"])
        self.assertCountEqual(pending + list(map(self.pin, self.stable)), state["pins"])
        self.set_state(state["pins"])
        retry, state = self.run_step(promote=True)
        self.assertEqual(0, retry.returncode, retry.stderr)
        self.assertEqual([], state["writes"])

    def test_incomplete_promotion_or_migration_blocks_a_new_draft(self):
        legacy = {**self.previous[0], "name": "neo-0.0.0-x86_64-linux"}
        for pins in (self.previous + [legacy], self.previous[:-1], [self.pin(self.stable[0])] + self.previous[1:]):
            self.set_state(pins)
            result, state = self.run_step()
            self.assertNotEqual(0, result.returncode)
            self.assertEqual([], state["writes"])

    def test_successful_post_without_readback_fails_the_workflow(self):
        self.set_state(self.previous, omit_from_readback=True)
        result, state = self.run_step()
        self.assertNotEqual(0, result.returncode)
        self.assertCountEqual(self.requests, state["writes"])
        self.assertGreaterEqual(state["reads"], 2)
