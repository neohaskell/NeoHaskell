"""Check changed derivation selection and the scope workflow entrypoint."""

from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

from affected_suites import changed_targets, classify, manifests


class SuiteSelection(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.files = manifests()

    def source(self, package, relative):
        directory, = (file.parent for file in self.files if file.stem == package)
        return directory / relative

    def test_derivation_changes_select_only_changed_packages_and_consumers(self):
        base = {
            "packages": {"nh-event-store-postgres": "event-before", "nh-runtime": "runtime"},
            "checks": {"nh-event-store-postgres": "event-check-before", "nhtestbed": "testbed-before",
                       "nh-integration-video": "video"},
            "live": {"nhcore-live-tests": "core-before"},
        }
        head = {
            "packages": {"nh-event-store-postgres": "event-after", "nh-runtime": "runtime"},
            "checks": {"nh-event-store-postgres": "event-check-after", "nhtestbed": "testbed-after",
                       "nh-integration-video": "video"},
            "live": {"nhcore-live-tests": "core-after"},
        }
        targets, live = changed_targets(base, head, "x86_64-linux")
        self.assertEqual(targets, [
            ".#checks.x86_64-linux.nh-event-store-postgres",
            ".#checks.x86_64-linux.nhtestbed",
            ".#packages.x86_64-linux.nh-event-store-postgres",
            ".#packages.x86_64-linux.nhcore-live-tests",
        ])
        self.assertTrue(live)

    def test_selection_rejects_missing_or_unchanged_derivations(self):
        base = {"checks": {"test": "test"}, "packages": {}, "live": {}}
        with self.assertRaisesRegex(ValueError, "no named derivations"):
            changed_targets(base, base, "x86_64-linux")
        with self.assertRaisesRegex(ValueError, "added, removed or renamed"):
            changed_targets(base, dict(base, checks={}), "x86_64-linux")
        with self.assertRaisesRegex(ValueError, "unrecognized framework derivation groups"):
            changed_targets({}, base, "x86_64-linux")

    def test_markdown_is_not_code(self):
        docs = [self.source("nh-runtime", "README.md"), Path("docs/index.mdx")]
        self.assertEqual(classify(docs, self.files)[0], "none")

    def test_standalone_fixtures_require_their_workflow_steps(self):
        for path in ["nix/tests/video-runtime/app/Main.hs", "testbed/tests/files/fixtures/binary.bin",
                     "testbed/scripts/run-tests.sh", "neo/starter/src/App.hs",
                     self.source("nhcore-tests", "test/Http/transport_fixture.py"),
                     self.source("nhcore-tests", "test/Service/Event/Compile/ValidPayload.hs")]:
            with self.subTest(path=path):
                self.assertEqual(classify([Path(path)], self.files)[0], "full")
        regular = self.source("nhcore-tests", "test/Http/ClientRawSpec.hs")
        self.assertEqual(classify([regular], self.files)[0], "affected")

    def test_unknown_owner_and_shared_build_inputs_fall_back_to_full(self):
        for path in [".github/unknown", "infra/cicd/unknown", "nix/shells.nix", "cabal.project", "unknown/build.py"]:
            with self.subTest(path=path):
                self.assertEqual(classify([Path(path)], self.files)[0], "full")

    def test_shared_changes_win_over_local_edits_regardless_of_order(self):
        local = self.source("nh-runtime", "src/Application.hs")
        shared = Path("cabal.project")
        for paths in [[local, shared], [shared, local]]:
            self.assertEqual(classify(paths, self.files)[:2], ("full", "package"))
        self.assertEqual(classify([Path("testbed/src/App.hs")], self.files)[:2], ("affected", "framework"))


class ProjectSelection(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.script = Path(__file__).with_name("affected_suites.py").resolve()
        self.output = self.root / "output"
        self.command("git", "init", "-q")
        self.write(".gitignore", "output\n")
        self.commit("workspace")

    def command(self, *args):
        result = subprocess.run(args, cwd=self.root, text=True, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return result

    def write(self, name, content):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content)

    def commit(self, message):
        self.command("git", "add", ".")
        self.command("git", "-c", "user.name=CI", "-c", "user.email=ci@example.invalid",
                     "-c", "commit.gpgsign=false", "commit", "-qm", message)

    def scope(self, mode, kind):
        self.output.write_text("")
        result = self.command(sys.executable, self.script, "HEAD^", "--scope-only", "--output", self.output)
        self.assertEqual(result.stdout.strip(), mode)
        self.assertEqual(self.output.read_text(), f"mode={mode}\ncabal-input={kind}\n")
        if mode == "full":
            self.assertIn("full framework checks", result.stderr)

    def test_workflow_edits_leave_framework_selection_to_the_other_inputs(self):
        self.write("library/example.cabal", "name: example\n")
        self.commit("workspace package")
        self.write(".github/workflows/ci.yml", "name: CI\n")
        self.write(".github/workflows/cache-recovery.yml", "name: Recovery\n")
        self.write("infra/cicd/test_cache_recovery.py", "pass\n")
        self.write(".github/workflows/dependabot-auto-merge.yml", "name: Dependabot\n")
        self.write(".github/workflows/ops.yml", "name: Operations\n")
        self.write(".github/workflows/release.yml", "name: Release\n")
        self.write("infra/cicd/release-notes.sh", "true\n")
        self.write("infra/cicd/release_trigger.py", "pass\n")
        self.write("infra/cicd/reserve_release.py", "pass\n")
        self.write("infra/cicd/test_release_trigger.py", "pass\n")
        self.write("infra/cicd/test_reserve_release.py", "pass\n")
        self.write(".github/ci-paths.yml", "framework: []\n")
        self.write("infra/cicd/tests.sh", "true\n")
        self.write("infra/cicd/affected_suites.py", "pass\n")
        self.write("infra/cicd/test_affected_suites.py", "pass\n")
        self.commit("CI only")
        self.scope("none", "none")
        self.write(".github/workflows/ci.yml", "name: Checks\n")
        self.write("infra/cicd/release_trigger.py", "print('release')\n")
        self.write("library/Example.hs", "module Example where\n")
        self.commit("CI and library")
        self.scope("affected", "package")

    def test_new_and_moved_package_is_routed(self):
        self.write("docs/writer/writer.cabal", "name: writer\n")
        self.write("docs/writer/Main.hs", "main = pure ()\n")
        self.commit("add build tool")
        self.scope("full", "package")
        self.write("docs/writer/Main.hs", 'main = putStrLn "written"\n')
        self.commit("edit tool under docs")
        self.scope("affected", "package")
        (self.root / "labs").mkdir()
        self.command("git", "mv", "docs/writer", "labs/writer")
        self.commit("relocate tool")
        self.scope("full", "package")
        self.write("labs/writer/README.md", "Usage\n")
        self.commit("tool docs")
        self.scope("none", "none")
        self.command("git", "rm", "-q", "labs/writer/writer.cabal")
        self.commit("delete manifest")
        self.scope("full", "package")


if __name__ == "__main__":
    unittest.main()
