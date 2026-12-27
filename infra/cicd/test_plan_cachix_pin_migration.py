import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


HERE = Path(__file__).parent
MANIFEST = json.loads((HERE / "cachix-pin-migration.json").read_text())
ROOTS = {
    "neo-aarch64-darwin": "/nix/store/q2m04326ga3jqa6lzm3gicmaf2inx6sa-neo-pair-0.21.0",
    "neo-aarch64-linux": "/nix/store/8gpck94mqvkkbz8c3n9589bq6bir19ga-neo-pair-0.21.0",
    "neo-x86_64-linux": "/nix/store/bcv0x9drfzliy661jzq1c7c7sznxd8li-neo-pair-0.21.0",
}
KEEP_ONE = {"tag": "Revisions", "contents": 1}
GATED_RETIREMENT = "retire_current_only_after_signed_root_verification"


def stable_pin(name):
    created = "2026-12-27T12:00:00Z"
    return {
        "name": name,
        "createdOn": created,
        "keep": KEEP_ONE,
        "lastRevision": {
            "artifacts": [],
            "createdOn": created,
            "orphaned": False,
            "revision": 1,
            "storePath": ROOTS[name],
        },
    }


class PinMigrationTests(unittest.TestCase):
    def setUp(self):
        self.older = MANIFEST["older"]
        self.current = MANIFEST["current"]
        self.stable = [stable_pin(name) for name in ROOTS]

    def run_planner(self, pins, *args):
        saved = pins if isinstance(pins, str) else json.dumps(pins)
        with tempfile.TemporaryDirectory() as directory:
            snapshot = Path(directory) / "pins.json"
            snapshot.write_text(saved)
            result = subprocess.run(
                [sys.executable, "-B", str(HERE / "plan_cachix_pin_migration.py"), *args, str(snapshot)],
                cwd=directory,
                capture_output=True,
                text=True,
            )
            self.assertEqual(snapshot.read_text(), saved)
            self.assertEqual(list(Path(directory).iterdir()), [snapshot])
            return result

    def assert_phase(self, pins, phase):
        result = self.run_planner(pins)
        self.assertEqual(result.returncode, 0, result.stderr)
        plan = json.loads(result.stdout)
        self.assertEqual(plan["cache"], "neohaskell")
        self.assertEqual(plan["release"], "0.21.0")
        self.assertEqual(plan["phase"], phase)
        return plan

    def assert_rejected(self, pins, message):
        result = self.run_planner(pins)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "")
        self.assertIn(message, result.stderr)

    def test_initial_inventory_lists_exact_older_pins_and_preserves_current(self):
        plan = self.assert_phase(list(reversed(self.older + self.current)), "retire-older")
        self.assertEqual(len(plan["older_pins"]), 31)
        self.assertEqual(plan["older_pins"], self.older)
        self.assertEqual(plan["protect_current_pins"], self.current)
        self.assertEqual(len(plan["protect_current_pins"]), 3)
        self.assertEqual(plan["older_pins"][0]["name"], "neo-0.19.0-x86_64-linux")
        self.assertNotIn(GATED_RETIREMENT, plan)
        self.assertNotIn("missing_stable_pins", plan)

    def test_partial_older_retirement_never_offers_a_stable_write(self):
        plan = self.assert_phase(self.older[20:] + self.current, "retire-older")
        self.assertEqual(plan["older_pins"], self.older[20:])
        self.assertEqual(plan["protect_current_pins"], self.current)
        self.assertNotIn("missing_stable_pins", plan)

    def test_creates_only_missing_stable_pins_after_older_pins_are_gone(self):
        for observed_stable in (self.stable[:0], self.stable[:1], self.stable[:2]):
            with self.subTest(observed_stable=observed_stable):
                plan = self.assert_phase(self.current + observed_stable, "create-stable")
                observed = {pin["name"] for pin in observed_stable}
                expected = [
                    {"name": name, "storePath": root, "artifacts": [], "keep": KEEP_ONE}
                    for name, root in ROOTS.items()
                    if name not in observed
                ]
                self.assertEqual(plan["missing_stable_pins"], expected)
                self.assertEqual(plan["protect_current_pins"], self.current)
                self.assertNotIn(GATED_RETIREMENT, plan)

    def test_matching_stable_pins_keep_the_latest_retirement_under_the_signed_root_gate(self):
        for remaining in (self.current, self.current[1:], self.current[2:]):
            with self.subTest(remaining=remaining):
                plan = self.assert_phase(remaining + self.stable, "verify-signed-roots")
                self.assertEqual(plan["matching_stable_pins"], self.stable)
                self.assertEqual(plan[GATED_RETIREMENT], remaining)

    def test_complete_inventory_reports_exact_matching_stable_pins(self):
        plan = self.assert_phase(self.stable, "target-inventory")
        self.assertEqual(plan["matching_stable_pins"], self.stable)
        self.assertNotIn(GATED_RETIREMENT, plan)

    def test_unknown_duplicate_and_changed_legacy_records_stop_the_plan(self):
        changed_legacy = self.older[0] | {"keep": KEEP_ONE}
        changed_current = self.current[0] | {"createdOn": "2026-12-27T12:00:00Z"}
        unexpected = self.older[0] | {"name": "unreviewed"}
        for pins, message in (
            ([unexpected] + self.current, "absent from the reviewed manifest"),
            ([self.older[0]] * 2 + self.current, "Duplicate pin"),
            ([changed_legacy] + self.current, "Legacy pin changed since review"),
            ([changed_current] + self.current[1:], "Legacy pin changed since review"),
            (self.current + self.stable[:1] + self.stable[:1], "Duplicate pin"),
            ('[{"name":"one","name":"two"}]', "Duplicate JSON field"),
        ):
            with self.subTest(message=message):
                self.assert_rejected(pins, message)

    def test_rejects_stable_revision_and_policy_drift(self):
        target = self.stable[0]
        for field in (
            {"revision": 2},
            {"revision": True},
            {"orphaned": True},
            {"storePath": ROOTS["neo-x86_64-linux"]},
            {"artifacts": ["unexpected"]},
        ):
            with self.subTest(field=field):
                changed = target | {"lastRevision": target["lastRevision"] | field}
                self.assert_rejected(self.current + [changed], "Stable pin conflicts")
        changed = target | {"keep": {"tag": "Revisions", "contents": 2}}
        self.assert_rejected(self.current + [changed], "Stable pin conflicts")

    def test_rejects_early_stable_creation_and_early_current_retirement(self):
        self.assert_rejected(self.older[-1:] + self.current + self.stable[:1], "before all older pins")
        self.assert_rejected(self.current[1:] + self.stable[:2], "before all stable pins")
        self.assert_rejected([], "before all stable pins")

    def test_live_apply_mode_is_unavailable(self):
        result = self.run_planner(self.older + self.current, "--apply")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "")


if __name__ == "__main__":
    unittest.main()
