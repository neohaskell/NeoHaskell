"""Check suite selection against the actual configured workspace, not a second dependency map."""

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

from affected_suites import classify, manifests, select


class SuiteSelection(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.files = manifests()
        cls.plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())

    def source(self, package, relative):
        directory, = (file.parent for file in self.files if file.stem == package)
        return directory / relative

    def affected(self, *files):
        paths = list(map(Path, files))
        mode, _, candidates = classify(paths, self.files)
        self.assertEqual(mode, "affected")
        result = select(self.plan, Path.cwd(), candidates, self.files)
        return set(result[1])

    def test_postgres_excludes_media_and_independent_suites(self):
        suites = self.affected(self.source("nh-event-store-postgres", "src/Service/EventStore/Postgres.hs"))
        self.assertIn("nh-event-store-postgres:test:nh-event-store-postgres-test", suites)
        self.assertIn("nhtestbed:test:nhtestbed-spec-demo", suites)
        self.assertIn("nhcore-tests:test:nhcore-test-service", suites)
        self.assertNotIn("nh-integration-video:test:nh-integration-video-test", suites)
        self.assertNotIn("nhcore-tests:test:nhcore-test-worker-queue", suites)
        self.assertNotIn("nhtestbed:test:nhtestbed-datetime-schema", suites)

    def test_provider_changes_follow_only_actual_consumers(self):
        brevo = self.affected(self.source("nh-integration-brevo", "Integration/Brevo.hs"))
        self.assertEqual(brevo, {"nh-integration-brevo:test:nh-integration-brevo-test"})
        backend = self.affected(self.source("nh-integration-openrouter", "Integration/OpenRouter.hs"))
        self.assertIn("nh-integration-command-router:test:nh-integration-command-router-test", backend)
        self.assertIn("nh-integration-ocr-ai:test:nh-integration-ocr-ai-test", backend)
        self.assertNotIn("nh-integration-oura:test:nh-integration-oura-test", backend)
        self.assertNotIn("nh-integration-video:test:nh-integration-video-test", backend)

    def test_shared_library_reaches_indirect_consumers(self):
        suites = self.affected(self.source("nh-runtime", "src/Application.hs"))
        self.assertIn("nh-runtime-tests:test:nh-runtime-test", suites)
        self.assertIn("nh-transport-web:test:nh-transport-web-test", suites)
        self.assertIn("nhtestbed:test:nhtestbed-spec-demo", suites)
        self.assertNotIn("nh-foundations:test:nh-foundations-test", suites)

    def test_recipe_and_nested_test_package(self):
        self.assertEqual(self.affected(self.source("nh-integration-video", "package.nix"),
                                       "packages/nh-foundations/README.md"),
                         {"nh-integration-video:test:nh-integration-video-test"})
        self.assertEqual(self.affected(self.source("nh-th-tests", "Main.hs")),
                         {"nh-th-tests:test:nh-th-test"})

    def test_kit_changes_reach_conformance_consumers(self):
        suites = self.affected(self.source("nh-file-upload-test-kit", "src/Test/Service/FileUpload/BlobStore.hs"))
        self.assertIn("nh-file-upload-test-kit:test:nh-file-upload-test-kit-test", suites)
        self.assertIn("nh-file-upload-s3:test:nh-file-upload-s3-test", suites)
        self.assertIn("nh-file-upload-postgres:test:nh-file-upload-postgres-test", suites)
        self.assertNotIn("nh-transport-cli:test:nh-transport-cli-test", suites)

    def test_markdown_is_not_code(self):
        docs = [self.source("nh-runtime", "README.md"), Path("docs/index.mdx")]
        self.assertEqual(classify(docs, self.files)[0], "none")

    def test_standalone_fixtures_require_their_workflow_steps(self):
        for path in ["nix/tests/video-runtime/app/Main.hs", "testbed/tests/files/fixtures/binary.bin", "testbed/scripts/run-tests.sh",
                     "neo/starter/src/App.hs", self.source("nhcore-tests", "test/Http/transport_fixture.py"),
                     self.source("nhcore-tests", "test/Service/Event/Compile/ValidPayload.hs")]:
            with self.subTest(path=path):
                self.assertEqual(classify([Path(path)], self.files)[0], "full")
        regular = self.source("nhcore-tests", "test/Http/ClientRawSpec.hs")
        self.assertEqual(classify([regular], self.files)[0], "affected")

    def test_unknown_owner_and_infrastructure_fall_back_to_full(self):
        for path in [".github/workflows/ci.yml", "nix/shells.nix", "cabal.project", "unknown/build.py"]:
            with self.subTest(path=path):
                self.assertEqual(classify([Path(path)], self.files)[0], "full")
        with self.assertRaisesRegex(ValueError, "no current Cabal owner"):
            select(self.plan, Path.cwd(), [Path("packages/removed/src/File.hs")], self.files)

    def test_shared_changes_win_over_local_edits_regardless_of_order(self):
        local = self.source("nh-runtime", "src/Application.hs")
        shared = Path("cabal.project")
        for paths in [[local, shared], [shared, local]]:
            self.assertEqual(classify(paths, self.files)[:2], ("full", "package"))
        self.assertEqual(classify([Path("testbed/src/App.hs")], self.files)[:2], ("affected", "framework"))


class ProjectSelection(unittest.TestCase):
    """Drive the workflow entry point against a real Git diff and Cabal plan."""

    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.script = Path(__file__).with_name("affected_suites.py").resolve()
        self.output = self.root / "output"
        self.plan = self.root / "dist-newstyle/cache/plan.json"
        self.command("git", "init", "-q")
        self.write(".gitignore", "dist-newstyle/\noutput\n")
        self.write("cabal.project", "packages: labs/*/*.cabal\noptional-packages: docs/*/*.cabal\nactive-repositories: :none\n")
        self.package("labs/middle", "library\n  exposed-modules: Middle\n  build-tool-depends: writer:writer\n",
                     "Middle.hs", "module Middle where\nanswer :: Int\nanswer = 42\n")
        self.package("labs/client", "test-suite verify\n  type: exitcode-stdio-1.0\n  main-is: Main.hs\n",
                     "Main.hs", "import Middle\nmain = if answer == 42 then pure () else fail \"answer\"\n",
                     dependencies="base, middle")
        self.commit("workspace")
        self.package("docs/writer", "executable writer\n  main-is: Main.hs\n", "Main.hs", "main = pure ()\n")
        self.commit("add build tool")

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

    def package(self, directory, component, name, source, dependencies="base"):
        package = Path(directory).name
        self.write(f"{directory}/{package}.cabal",
                   f"cabal-version: 3.0\nname: {package}\nversion: 1\n{component}"
                   f"  build-depends: {dependencies}\n  default-language: Haskell2010\n")
        self.write(f"{directory}/{name}", source)

    def scope(self, mode, kind):
        self.output.write_text("")
        result = self.command(sys.executable, self.script, "HEAD^", "--scope-only", "--output", self.output)
        self.assertEqual(result.stdout.strip(), mode)
        self.assertEqual(self.output.read_text(), f"mode={mode}\ncabal-input={kind}\n")
        if mode == "full":
            self.assertIn("full framework checks", result.stderr)

    def resolve(self):
        self.command("cabal", "build", "all", "--enable-tests", "--offline", "--dry-run")

    def test_new_and_moved_tool_reaches_transitive_suite(self):
        self.scope("full", "package")
        self.write("docs/writer/Main.hs", 'main = putStrLn "written"\n')
        self.commit("edit tool under docs")
        self.scope("affected", "package")
        self.assertFalse(self.plan.exists())
        self.resolve()
        self.command("git", "mv", "docs/writer", "labs/writer")
        self.commit("relocate tool")
        self.scope("full", "package")
        self.write("labs/writer/Main.hs", 'main = putStrLn "updated"\n')
        self.commit("edit moved tool")
        self.scope("affected", "package")
        self.resolve()
        result = self.command(sys.executable, self.script, "HEAD^", "--output", self.output)
        self.assertIn("Selected suites: client:test:verify\n", result.stdout)
        self.assertIn("Test suite verify: PASS", result.stdout)
        self.write("labs/writer/README.md", "Usage\n")
        self.commit("tool docs")
        self.scope("none", "none")
        self.command("git", "rm", "-q", "labs/writer/writer.cabal")
        self.commit("delete manifest")
        self.scope("full", "package")

    def test_unreliable_plan_requests_full_workflow(self):
        self.write("docs/writer/Main.hs", 'main = putStrLn "updated"\n')
        self.commit("edit tool")
        self.resolve()
        entries = json.loads(self.plan.read_text())["install-plan"]
        for reason, content in [
            ("missing", None),
            ("unreadable", "{"),
            ("unknown dependency", json.dumps({"install-plan": [u for u in entries if u["pkg-name"] != "writer"]})),
            ("no runnable suite", json.dumps({"install-plan": [dict(u, **{"exe-depends": []}) for u in entries]})),
        ]:
            with self.subTest(reason=reason):
                if content is None:
                    self.plan.unlink()
                else:
                    self.plan.write_text(content)
                self.output.write_text("")
                result = self.command(sys.executable, self.script, "HEAD^", "--output", self.output)
                self.assertEqual(self.output.read_text(), "full=true\n")
                self.assertIn("full framework checks", result.stderr)


if __name__ == "__main__":
    unittest.main()
