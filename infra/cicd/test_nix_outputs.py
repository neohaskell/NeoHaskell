import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

from nix_outputs import cached, outputs, include_cached_donor, prepare, restore


class OwnedOutputs(unittest.TestCase):
    def setUp(self):
        self.owned = {name: {"attr": name, "outPath": path} for name, path in
                      (("neo-pair", "pair"), ("neo", "cli"), ("neo.rustDeps", "donor"))}
        self.closure = {path: {"narHash": path, "narSize": 10, "references": []}
                        for path in ("cli", "pair", "third-party")}

    def test_selects_only_reachable_owned_outputs(self):
        rows = outputs(self.owned, {"pair"}, self.closure)
        self.assertEqual({row["attr"] for row in rows}, {"neo-pair", "neo"})
        self.assertEqual(sum(row["narSize"] for row in rows), 20)

    @patch("nix_outputs.cached", return_value=False)
    @patch("nix_outputs.command")
    def test_changed_rust_donor_is_not_a_publication_root(self, command, cached):
        rows = outputs(self.owned, {"pair"}, self.closure)
        include_cached_donor(self.owned, {"pair"}, rows)
        self.assertEqual({row["attr"] for row in rows}, {"neo-pair", "neo"})
        command.assert_not_called()

    @patch("nix_outputs.cached", return_value=True)
    @patch("nix_outputs.command", return_value='{"donor":{"narSize":217646648,"narHash":"abc","references":[]}}')
    def test_signed_donor_can_be_included_in_queue_readback(self, command, cached):
        rows = outputs(self.owned, {"pair"}, self.closure)
        include_cached_donor(self.owned, {"pair"}, rows)
        self.assertEqual(rows[-1]["narSize"], 217646648)
        self.assertTrue(rows[-1]["cached"])

    def test_rejects_empty_or_third_party_roots(self):
        for roots in (set(), {"third-party"}, {"pair", "third-party"}):
            with self.assertRaises(ValueError):
                outputs(self.owned, roots, self.closure)

    def test_requires_metadata_for_every_selected_root(self):
        with self.assertRaises(ValueError):
            outputs(self.owned, {"pair", "donor"}, self.closure)

    @patch("nix_outputs.command", side_effect=["200", "404", "503"])
    def test_only_a_confirmed_miss_is_eligible_for_publication(self, command):
        self.assertTrue(cached("cli"))
        self.assertFalse(cached("cli"))
        with self.assertRaises(ValueError):
            cached("cli")


class SharedOutputs(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.stage = Path(directory.name)
        self.root = "/nix/store/" + "a" * 32 + "-nhcore"
        self.child = "/nix/store/" + "b" * 32 + "-nh-th"
        self.owned = {name: dict(attr=name, outPath=path, drvPath=path + ".drv")
                      for name, path in (("nhcore", self.root), ("nh-th", self.child))}
        self.identity = dict(commit="head", tree="tree", system="x86_64-linux")
        self.metadata = {self.root: dict(narHash="root", narSize=4, references=[self.child]),
                         self.child: dict(narHash="dependency", narSize=9, references=[])}
        self.rows = [{**row, **self.metadata[row["outPath"]], "cached": False}
                     for row in self.owned.values()]
        self.archive = self.stage / "outputs.zst"
        self.archive.write_bytes(subprocess.check_output(["zstd", "-q", "-c"], input=b"export"))

    def write(self, **changes):
        receipt = {**self.identity, "outputs": self.rows, **changes}
        (self.stage / "outputs.json").write_text(json.dumps(receipt))

    @patch("nix_outputs.cached", return_value=False)
    @patch("nix_outputs.command")
    def test_one_build_supplies_the_uncached_owned_closure(self, command, cached):
        self.owned["neo-pair"] = {"outPath": "pair"}
        command.side_effect = [self.root, json.dumps(self.metadata)]
        self.assertEqual(prepare(self.owned), self.rows)
        builds = [call.args[2] for call in command.call_args_list if call.args[:2] == ("nix", "build")]
        self.assertEqual(builds, [".#nhcore"])

    @patch("nix_outputs.command")
    def test_warm_root_needs_only_signed_substitution(self, command):
        self.archive.unlink()
        self.write(outputs=[dict(self.rows[0], cached=True)])
        command.side_effect = ["200", json.dumps(self.metadata), "", "", json.dumps(self.metadata)]
        self.assertEqual(prepare(self.owned), [dict(self.rows[0], cached=True)])
        restore(self.owned, self.identity, self.stage)
        realise, verify = [call.args for call in command.call_args_list[2:4]]
        self.assertIn("require-sigs", realise)
        self.assertEqual(realise[realise.index("max-jobs") + 1], "0")
        self.assertEqual(verify[:3], ("nix", "store", "verify"))
        self.assertIn("--recursive", verify)
        self.assertEqual(verify[verify.index("--sigs-needed") + 1], "1")

    @patch("nix_outputs.command")
    def test_rejects_wrong_source_derivation_or_missing_archive_before_import(self, command):
        for change in (dict(commit="other"), dict(tree="other"), dict(system="other"),
                       dict(outputs=[]), dict(outputs=self.rows * 2),
                       dict(outputs=[dict(self.rows[0], references=[]), self.rows[1]]),
                       *(dict(outputs=[dict(self.rows[0], **edit)]) for edit in (
                           dict(drvPath="foreign"), dict(outPath=self.child),
                           dict(references=["--help"]), dict(cached="false")))):
            self.write(**change)
            with self.assertRaises(ValueError):
                restore(self.owned, self.identity, self.stage)
        self.write()
        self.archive.unlink()
        with self.assertRaisesRegex(ValueError, "archive"):
            restore(self.owned, self.identity, self.stage)
        command.assert_not_called()

    @patch("nix_outputs.subprocess.check_output")
    @patch("nix_outputs.command")
    def test_unsigned_reference_stops_import(self, command, imported):
        self.rows[1]["cached"] = True
        self.write()
        command.side_effect = ["", subprocess.CalledProcessError(1, "verify")]
        with self.assertRaises(subprocess.CalledProcessError):
            restore(self.owned, self.identity, self.stage)
        imported.assert_not_called()

    @patch("nix_outputs.subprocess.check_output")
    @patch("nix_outputs.command")
    def test_exact_imported_paths_and_nar_metadata_are_required(self, command, imported):
        self.write()

        def read_archive(args, stdin, text):
            self.assertEqual(args, ["nix-store", "--import"])
            self.assertEqual(stdin.read(), b"export")
            return paths

        imported.side_effect = read_archive
        command.return_value = json.dumps(self.metadata)
        for paths in (self.root, self.root + "\n" + self.child + "\nextra"):
            with self.assertRaisesRegex(ValueError, "Imported paths"):
                restore(self.owned, self.identity, self.stage)
        paths = self.child + "\n" + self.root
        restore(self.owned, self.identity, self.stage)
        for change in (dict(narHash="other"), dict(narSize=123), dict(references=[])):
            actual = {**self.metadata, self.root: {**self.metadata[self.root], **change}}
            command.return_value = json.dumps(actual)
            with self.assertRaisesRegex(ValueError, "NAR mismatch"):
                restore(self.owned, self.identity, self.stage)


if __name__ == "__main__":
    unittest.main()
