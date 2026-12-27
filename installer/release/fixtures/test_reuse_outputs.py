import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import reuse_outputs as reuse


class ReuseTests(unittest.TestCase):
    def test_receipt_requires_verified_source_and_same_system(self):
        commit, tree = "a" * 40, "b" * 40
        plan = {"change_source": commit}
        row = {"attr": "neo.rustDeps"}
        saved = {"commit": commit, "tree": tree, "runId": "123", "system": "x86_64-linux", "outputs": [row]}
        with tempfile.TemporaryDirectory() as temporary:
            inputs = Path(temporary)
            receipt = inputs / "queue-outputs.json"
            self.assertEqual(({"status": "unavailable"}, {}), reuse.queue_outputs(inputs, plan, tree, "x86_64-linux"))
            receipt.write_text(json.dumps(saved))
            self.assertEqual({"neo.rustDeps": row}, reuse.queue_outputs(inputs, plan, tree, "x86_64-linux")[1])
            source, rows = reuse.queue_outputs(inputs, plan, tree, "aarch64-darwin")
            self.assertEqual(("other-system", {}), (source["status"], rows))
            with self.assertRaisesRegex(ValueError, "verified release source"):
                reuse.queue_outputs(inputs, plan, "c" * 40, "x86_64-linux")
            receipt.write_text(json.dumps({**saved, "outputs": [row, row]}))
            with self.assertRaisesRegex(ValueError, "duplicate attributes"):
                reuse.queue_outputs(inputs, plan, tree, "x86_64-linux")

    def test_same_derivation_and_output_path_are_required_before_comparing_nars(self):
        release = {attr: {"drvPath": f"{attr}.drv", "outPath": attr} for attr in reuse.ATTRS}
        queue = {"neo": {**release["neo"], "narHash": "hash", "narSize": 123},
                 "neoctl": {**release["neoctl"], "drvPath": "previous.drv"},
                 "neo-pair": {**release["neo-pair"], "outPath": "previous"}}
        rows = {row["attr"]: row for row in reuse.compare_outputs(release, queue)}
        self.assertEqual("match", rows["neo"]["match"])
        self.assertEqual(["drvPath"], rows["neoctl"]["differentFields"])
        self.assertEqual(["outPath"], rows["neo-pair"]["differentFields"])
        self.assertEqual("unavailable", rows["neo-toolchain"]["match"])
        reader = {"neo": {"narHash": "hash", "narSize": 123}}
        reuse.verify_matches([rows["neo"]], ["neo"], reader)
        for field in ("narHash", "narSize"):
            with self.subTest(field=field), self.assertRaisesRegex(ValueError, "NAR identity differs"):
                reuse.verify_matches([rows["neo"]], ["neo"], {"neo": {**reader["neo"], field: "tampered"}})

    def test_matching_pair_can_only_be_reused_with_builders_disabled(self):
        with patch.object(reuse.subprocess, "Popen") as launch:
            process = launch.return_value.__enter__.return_value
            process.stderr = []
            process.wait.return_value = 0
            built, substituted = reuse.realize_pair(Path("pair"), "x86_64-linux", "verified-output", reused=True)
        self.assertEqual(([], []), (built, substituted))
        launch.assert_called_once_with(["nix", "build", "--log-format", "raw", "--out-link", "pair",
                                        *reuse.ACQUIRE_FLAGS, "verified-output"],
                                       text=True, stderr=reuse.subprocess.PIPE)

    def test_distinct_mac_pair_build_reads_flake_cache_configuration(self):
        derivation = "/nix/store/distinct-neo-pair.drv"
        ghc = "/nix/store/pinned-ghc"
        rust = "/nix/store/pinned-rust-deps"
        with patch.object(reuse.subprocess, "Popen") as launch:
            process = launch.return_value.__enter__.return_value
            process.stderr = [
                "this path will be fetched (10.00 MiB download, 20.00 MiB unpacked):\n",
                "  /nix/store/planned-only\n",
                f"copying path '{rust}' from 'https://neohaskell.cachix.org'...\n",
                "copying path '/nix/store/remote-input' to 'ssh://mac-builder'...\n",
                f"building '{derivation}'...\n",
                f"copying path '{ghc}' from 'https://cache.nixos.org'...\n",
                f"copying path '{ghc}' from 'https://cache.nixos.org'...\n",
            ]
            process.wait.return_value = 0
            built, substituted = reuse.realize_pair(Path("pair"), "aarch64-darwin", "distinct-output", reused=False)
        self.assertEqual(([derivation], [ghc, rust]), (built, substituted))
        launch.assert_called_once_with(["nix", "build", "--log-format", "raw", "--out-link", "pair",
                                        *reuse.EVAL_FLAGS, ".#packages.aarch64-darwin.neo-pair"],
                                       text=True, stderr=reuse.subprocess.PIPE)

    def test_failed_realization_does_not_return_work_counts(self):
        with patch.object(reuse.subprocess, "Popen") as launch:
            process = launch.return_value.__enter__.return_value
            process.stderr = ["copying path '/nix/store/pinned-ghc' from 'https://cache.nixos.org'...\n"]
            process.returncode = process.wait.return_value = 1
            with self.assertRaises(subprocess.CalledProcessError):
                reuse.realize_pair(Path("pair"), "aarch64-darwin", "distinct-output", reused=False)

    def test_frozen_inputs_can_be_written_to_a_release_receipt(self):
        with tempfile.TemporaryDirectory() as temporary, \
             patch.object(reuse.subprocess, "check_output", return_value=b""), \
             patch.object(reuse, "file_identity", return_value={"sha256": "a" * 64}):
            directory = Path(temporary)
            frozen = reuse.frozen_inputs(directory, {"id": "plan"})
            reuse.write_metadata(directory, "reuse-x86_64-linux.json", {"inputs": frozen})
            receipt = json.loads((directory / "reuse-x86_64-linux.json").read_bytes())
        self.assertEqual(list(reuse.EVAL_FLAGS), receipt["inputs"]["nixEvalFlags"])


if __name__ == "__main__":
    unittest.main()
