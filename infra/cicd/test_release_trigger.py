import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


HERE = Path(__file__).resolve().parent
REPOSITORY = "neohaskell/NeoHaskell"
REPO = {"id": 692515327, "full_name": REPOSITORY}


class ReleaseTriggerTest(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.scratch = Path(scratch.name)
        self.repo = self.scratch / "repo"
        self.repo.mkdir()
        self.git("init", "-q", "-b", "main")
        self.git("config", "user.name", "Release Fixture")
        self.git("config", "user.email", "fixture@example.invalid")
        self.git("config", "commit.gpgSign", "false")
        self.git("config", "core.hooksPath", "/dev/null")
        self.git("commit", "-q", "--allow-empty", "-m", "base")
        self.git("tag", "neo-v0.900.3")
        self.base = self.git("rev-parse", "HEAD")
        (self.repo / ".changes").mkdir()
        self.event_path = self.scratch / "event.json"
        self.output_path = self.scratch / "output"
        self.routes_path = self.scratch / "routes.json"
        self.requests_path = self.scratch / "requests"
        gh = self.scratch / "gh"
        gh.write_text(f"#!{sys.executable}\n" + '''
import json, os, sys
from pathlib import Path

api, method, verb, endpoint, *options = sys.argv[1:]
assert (api, method, verb) == ("api", "--method", "GET")
assert endpoint.startswith("repos/neohaskell/NeoHaskell/")
endpoint = endpoint.removeprefix("repos/neohaskell/NeoHaskell/")
fields = dict(options[i + 1].split("=", 1) for i in range(len(options) - 1) if options[i] == "-f")
if endpoint == "actions/workflows/ci.yml/runs":
    assert fields["event"] == "merge_group"
    assert "--paginate" in options and "--slurp" in options
    endpoint += "?" + ("head_sha=" + fields["head_sha"] if "head_sha" in fields else "branch=" + fields["branch"])
with Path(os.environ["FIXTURE_REQUESTS"]).open("a") as requests:
    requests.write(endpoint + "\\n")
print(json.dumps(json.loads(Path(os.environ["FIXTURE_ROUTES"]).read_text())[endpoint]))
''')
        gh.chmod(0o755)

    def git(self, *args):
        return subprocess.check_output(["git", *args], cwd=self.repo, text=True).strip()

    def fragment(self, name, impact):
        (self.repo / ".changes" / f"{name}.md").write_text(f"""---
group: platform
component: CLI
impact: {impact}
category: Improved
---

## Summary

Applications can read the stored revision.
""")
        self.git("add", ".changes")
        self.git("commit", "-qm", name)
        return self.git("rev-parse", "HEAD")

    def run_trigger(self, before, after, routes=None, **env):
        self.event_path.write_text(json.dumps({
            "before": before, "after": after, "ref": "refs/heads/main", "repository": REPO,
            "created": False, "deleted": False, "forced": False,
        }))
        self.routes_path.write_text(json.dumps(routes or {}))
        self.output_path.write_text("")
        self.requests_path.write_text("")
        return subprocess.run(
            [sys.executable, "-B", str(HERE / "release_trigger.py")], cwd=self.repo,
            env={**os.environ, "PATH": f"{self.scratch}{os.pathsep}{os.environ['PATH']}",
                 "GITHUB_EVENT_NAME": "push", "GITHUB_EVENT_PATH": str(self.event_path),
                 "GITHUB_REF": "refs/heads/main", "GITHUB_REPOSITORY": REPOSITORY,
                 "GITHUB_SHA": after, "GITHUB_OUTPUT": str(self.output_path),
                 "FIXTURE_ROUTES": str(self.routes_path), "FIXTURE_REQUESTS": str(self.requests_path), **env},
            text=True, capture_output=True, timeout=10,
        )

    def queue_metadata(self, commit, *, run_id=123, branch=None, **changes):
        return {
            "id": run_id, "path": ".github/workflows/ci.yml", "event": "merge_group",
            "status": "completed", "conclusion": "success", "repository": REPO,
            "head_repository": REPO, "head_sha": commit,
            "head_branch": branch or f"gh-readonly-queue/main/pr-44-{self.base}", **changes,
        }

    def artifact_metadata(self, run, *, expired=False):
        return {"total_count": 1, "artifacts": [
            {"name": "verified-source", "expired": expired,
             "workflow_run": {"id": run["id"], "head_branch": run["head_branch"],
                              "head_sha": run["head_sha"], "repository_id": REPO["id"],
                              "head_repository_id": REPO["id"]}},
        ]}

    def test_docs_push_without_a_fragment_skips_without_requesting_ci(self):
        (self.repo / "README.md").write_text("Fixture documentation.\n")
        self.git("add", "README.md")
        self.git("commit", "-qm", "docs only")
        result = self.run_trigger(self.base, self.git("rev-parse", "HEAD"))
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.output_path.read_text(), "")
        self.assertEqual(self.requests_path.read_text(), "")

    def test_internal_push_does_not_consult_ci_or_create_candidate(self):
        before = self.base
        for label in ("internal-at-base", "internal-with-backlog"):
            with self.subTest(label=label):
                after = self.fragment(label, "none")
                result = self.run_trigger(before, after)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(self.output_path.read_text(), "")
                self.assertEqual(self.requests_path.read_text(), "")
                if label == "internal-at-base":
                    before = self.fragment("older-product-change", "compatible")
        cumulative = subprocess.check_output(
            ["sh", str(HERE / "release-notes.sh"), "render"], cwd=self.repo, text=True,
        )
        self.assertIn("Applications can read the stored revision.", cumulative)

    def test_multi_commit_push_matches_its_exact_sha_after_main_has_advanced(self):
        self.fragment("product-a", "compatible")
        after = self.fragment("internal-a", "none")
        newer = self.fragment("product-b", "compatible")
        expected = self.queue_metadata(after)
        competing = self.queue_metadata(newer, run_id=124)
        routes = {
            f"actions/workflows/ci.yml/runs?head_sha={after}": [
                {"workflow_runs": [competing]}, {"workflow_runs": [expected]},
            ],
            "actions/runs/123/artifacts": self.artifact_metadata(expected),
        }
        result = self.run_trigger(self.base, after, routes)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(self.requests_path.read_text(), "")
        self.git("checkout", "-q", "--detach", after)
        self.assertEqual(self.git("rev-parse", "main"), newer)
        for _ in range(2):
            result = self.run_trigger(self.base, after, routes)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(self.output_path.read_text(), f"id=123\nqueue_commit={after}\n")

    def test_rejects_recovery_wrong_repository_failed_expired_and_unbound_source(self):
        after = self.fragment("product-a", "compatible")
        exact = self.queue_metadata(after)
        failed = self.queue_metadata(after, conclusion="failure")
        invalid = [
            self.queue_metadata(after, run_id=51945451590, event="workflow_dispatch",
                                path=".github/workflows/cache-recovery.yml"),
            self.queue_metadata(after, run_id=126, head_repository={"id": 2, "full_name": "other/repo"}),
        ]
        unbound = self.artifact_metadata(exact)
        unbound["artifacts"][0]["workflow_run"]["head_sha"] = self.base
        duplicate = self.artifact_metadata(exact)
        duplicate["artifacts"] *= 2
        duplicate["total_count"] = 2
        for label, run, artifacts in (
            ("unsuccessful", failed, None),
            ("absent source", exact, {"total_count": 0, "artifacts": []}),
            ("expired source", exact, self.artifact_metadata(exact, expired=True)),
            ("unbound source", exact, unbound),
            ("duplicate source", exact, duplicate),
        ):
            with self.subTest(label=label):
                result = self.run_trigger(self.base, after, {
                    f"actions/workflows/ci.yml/runs?head_sha={after}": [{"workflow_runs": [run, *invalid]}],
                    "actions/runs/123/artifacts": artifacts,
                })
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("CI run 123 failed or lacks a unique live verified-source", result.stderr)
                self.assertEqual(self.output_path.read_text(), "")
                self.assertNotIn(f"commits/{after}/pulls", self.requests_path.read_text())

    def test_intentional_release_uses_current_evidence_even_with_an_internal_delta(self):
        before = self.fragment("older-product-change", "compatible")
        after = self.fragment("internal", "none")
        run = self.queue_metadata(after)
        routes = {
            f"actions/workflows/ci.yml/runs?head_sha={after}": [{"workflow_runs": [run]}],
            "actions/runs/123/artifacts": self.artifact_metadata(run),
        }
        for requested in ("123", "51945451590", ""):
            with self.subTest(requested=requested):
                result = self.run_trigger(before, after, routes, GITHUB_EVENT_NAME="workflow_dispatch", RUN_ID=requested)
                self.assertEqual(result.returncode == 0, requested == "123", result.stderr)
                self.assertEqual(bool(self.output_path.read_text()), requested == "123")

    def test_same_tree_squash_uses_the_associated_main_merge_group(self):
        after = self.fragment("product-a", "compatible")
        tree = self.git("rev-parse", "HEAD^{tree}")
        tested = self.git("commit-tree", tree, "-p", self.base, "-m", "verified queue commit")
        expected = self.queue_metadata(tested)
        wrong = self.queue_metadata(self.base, run_id=124, branch=expected["head_branch"])
        routes = {
            f"actions/workflows/ci.yml/runs?head_sha={after}": [{"workflow_runs": []}],
            f"commits/{after}/pulls": [[
                {"merge_commit_sha": after, "merged_at": "2026-12-26T12:00:00Z", "number": 44,
                 "base": {"ref": "main"}},
            ]],
            f"actions/workflows/ci.yml/runs?branch={expected['head_branch']}": [
                {"workflow_runs": [wrong, expected]},
            ],
            "actions/runs/123/artifacts": self.artifact_metadata(expected),
            "actions/runs/124/artifacts": self.artifact_metadata(wrong),
            f"git/commits/{tested}": {"sha": tested, "tree": {"sha": tree}},
            f"git/commits/{self.base}": {"sha": self.base, "tree": {"sha": self.git("rev-parse", "HEAD~1^{tree}")}},
        }
        result = self.run_trigger(self.base, after, routes)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.output_path.read_text(), f"id=123\nqueue_commit={tested}\n")


if __name__ == "__main__":
    unittest.main()
