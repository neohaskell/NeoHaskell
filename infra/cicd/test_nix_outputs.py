import unittest
from unittest.mock import patch

from nix_outputs import cached, outputs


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


if __name__ == "__main__":
    unittest.main()
