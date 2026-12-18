"""Check suite selection against the actual configured workspace, not a second dependency map."""

import json
from pathlib import Path
import unittest

from affected_suites import scope, select


class SuiteSelection(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.plan = json.loads(Path("dist-newstyle/cache/plan.json").read_text())

    def affected(self, *files):
        paths = list(map(Path, files))
        self.assertEqual(scope(paths), "affected")
        result = select(self.plan, Path.cwd(), paths)
        self.assertIsNotNone(result)
        return set(result[1])

    def test_postgres_excludes_media_and_independent_suites(self):
        suites = self.affected("packages/nh-event-store-postgres/src/Service/EventStore/Postgres.hs")
        self.assertIn("nh-event-store-postgres:test:nh-event-store-postgres-test", suites)
        self.assertIn("nhtestbed:test:nhtestbed-spec-demo", suites)
        self.assertIn("nhcore-tests:test:nhcore-test-service", suites)
        self.assertNotIn("nh-integration-video:test:nh-integration-video-test", suites)
        self.assertNotIn("nhcore-tests:test:nhcore-test-worker-queue", suites)
        self.assertNotIn("nhtestbed:test:nhtestbed-datetime-schema", suites)

    def test_shared_library_reaches_indirect_consumers(self):
        suites = self.affected("packages/nh-runtime/src/Application.hs")
        self.assertIn("nh-runtime-tests:test:nh-runtime-test", suites)
        self.assertIn("nh-transport-web:test:nh-transport-web-test", suites)
        self.assertIn("nhtestbed:test:nhtestbed-spec-demo", suites)
        self.assertNotIn("nh-foundations:test:nh-foundations-test", suites)

    def test_recipe_and_nested_test_package(self):
        self.assertEqual(self.affected("packages/nh-integration-video/package.nix",
                                       "packages/nh-foundations/README.md"),
                         {"nh-integration-video:test:nh-integration-video-test"})
        self.assertEqual(self.affected("packages/nh-th/test/Main.hs"),
                         {"nh-th-tests:test:nh-th-test"})

    def test_kit_changes_reach_conformance_consumers(self):
        suites = self.affected("packages/nh-file-upload-test-kit/src/Test/Service/FileUpload/BlobStore.hs")
        self.assertIn("nh-file-upload-test-kit:test:nh-file-upload-test-kit-test", suites)
        self.assertIn("nh-file-upload-s3:test:nh-file-upload-s3-test", suites)
        self.assertIn("nh-file-upload-postgres:test:nh-file-upload-postgres-test", suites)
        self.assertNotIn("nh-transport-cli:test:nh-transport-cli-test", suites)

    def test_markdown_is_not_code(self):
        self.assertEqual(scope([Path("packages/nh-runtime/README.md"), Path("docs/index.mdx")]), "none")

    def test_standalone_fixtures_require_their_workflow_steps(self):
        for path in ["core/tests/test/Http/transport_fixture.py",
                     "core/tests/test/Service/Event/Compile/ValidPayload.hs"]:
            with self.subTest(path=path):
                self.assertEqual(scope([Path(path)]), "full")
        self.assertEqual(scope([Path("core/tests/test/Http/ClientRawSpec.hs")]), "affected")

    def test_unknown_owner_and_infrastructure_fall_back_to_full(self):
        for path in [".github/workflows/ci.yml", "nix/shells.nix", "cabal.project", "unknown/build.py"]:
            with self.subTest(path=path):
                self.assertEqual(scope([Path(path)]), "full")
        self.assertIsNone(select(self.plan, Path.cwd(), [Path("packages/removed/src/File.hs")]))


if __name__ == "__main__":
    unittest.main()
