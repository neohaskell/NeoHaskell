import json
import os
import re
import subprocess
import sys
import time
from dataclasses import dataclass
from pathlib import Path


REPOSITORY = "neohaskell/NeoHaskell"
MAIN = "refs/heads/main"
CI_PATH = ".github/workflows/ci.yml"
QUEUE_PREFIX = "gh-readonly-queue/main/"
SHA = re.compile(r"[0-9a-f]{40}")
REPOS = f"repos/{REPOSITORY}"


def command(*args):
    return subprocess.check_output(args, text=True, timeout=30).strip()


def api(endpoint, *, paginate=False, **query):
    args = ["--paginate", "--slurp"] if paginate else []
    for key, value in query.items():
        args.extend(["-f", f"{key}={value}"])
    return json.loads(command("gh", "api", "--method", "GET", f"{REPOS}/{endpoint}", *args))


def eligible_revision():
    revision = os.environ["GITHUB_SHA"]
    if (os.environ["GITHUB_REF"] != MAIN or os.environ["GITHUB_REPOSITORY"].casefold() != REPOSITORY.casefold()
            or not SHA.fullmatch(revision) or revision != command("git", "rev-parse", "HEAD")):
        raise ValueError("Expected the exact main revision for neohaskell/NeoHaskell")
    if os.environ["GITHUB_EVENT_NAME"] == "workflow_dispatch":
        if not re.fullmatch(r"[1-9][0-9]*", os.environ.get("RUN_ID", "")):
            raise ValueError("Supply the successful main merge group run ID")
        return revision
    event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())
    if (os.environ["GITHUB_EVENT_NAME"] != "push" or event["ref"] != MAIN or event["after"] != revision
            or event["repository"]["full_name"].casefold() != REPOSITORY.casefold()
            or any(event[key] is not False for key in ("created", "deleted", "forced"))):
        raise ValueError("Expected an ordinary push to neohaskell/NeoHaskell main")
    before = event["before"]
    if not SHA.fullmatch(before) or before == "0" * 40:
        raise ValueError("Expected a complete before commit ID")
    command("git", "merge-base", "--is-ancestor", before, revision)
    if command("sh", str(Path(__file__).with_name("release-notes.sh")), "eligible", before):
        return revision
    print(f"No release-impact fragments in push {before}..{revision}.")
    return None


@dataclass(frozen=True)
class QueueRun:
    id: int
    commit: str
    branch: str
    repository_id: int
    completed: bool
    succeeded: bool

    @classmethod
    def from_metadata(cls, run):
        repository = run.get("repository") or {}
        head_repository = run.get("head_repository") or {}
        if (
            run.get("path") == CI_PATH
            and run.get("event") == "merge_group"
            and repository.get("full_name", "").casefold() == REPOSITORY.casefold()
            and head_repository.get("id") == repository.get("id")
            and head_repository.get("full_name", "").casefold() == REPOSITORY.casefold()
            and type(repository.get("id")) is int
            and type(run.get("id")) is int
            and run["id"] > 0
            and SHA.fullmatch(run.get("head_sha") or "")
            and (run.get("head_branch") or "").startswith(QUEUE_PREFIX)
        ):
            return cls(
                run["id"], run["head_sha"], run["head_branch"], repository["id"],
                run.get("status") == "completed", run.get("conclusion") == "success",
            )
        return None

    def has_verified_source(self):
        result = api(f"actions/runs/{self.id}/artifacts", name="verified-source")
        if result["total_count"] != 1 or len(result["artifacts"]) != 1:
            return False
        artifact = result["artifacts"][0]
        source = artifact.get("workflow_run") or {}
        return (
            artifact.get("name") == "verified-source"
            and artifact.get("expired") is False
            and source.get("id") == self.id
            and source.get("head_sha") == self.commit
            and source.get("head_branch") == self.branch
            and source.get("repository_id") == source.get("head_repository_id") == self.repository_id
        )


def queue_runs(**query):
    pages = api("actions/workflows/ci.yml/runs", paginate=True, event="merge_group", per_page=100, **query)
    runs = []
    for page in pages:
        for item in page["workflow_runs"]:
            run = QueueRun.from_metadata(item)
            if run is not None:
                runs.append(run)
    return sorted(runs, key=lambda run: run.id, reverse=True)


def same_tree_run(revision):
    pulls = api(f"commits/{revision}/pulls", paginate=True, per_page=100)
    for page in pulls:
        for pull in page:
            if (
                pull.get("merge_commit_sha") != revision
                or not pull.get("merged_at")
                or (pull.get("base") or {}).get("ref") != "main"
                or type(pull.get("number")) is not int
            ):
                continue
            parent = command("git", "rev-parse", f"{revision}^1")
            tree = command("git", "rev-parse", f"{revision}^{{tree}}")
            branch = f"{QUEUE_PREFIX}pr-{pull['number']}-{parent}"
            for run in queue_runs(branch=branch):
                if run.branch != branch or not (run.completed and run.succeeded and run.has_verified_source()):
                    continue
                source = api(f"git/commits/{run.commit}")
                if source["sha"] == run.commit and source["tree"]["sha"] == tree:
                    return run
    return None


def select_run(revision):
    for delay in (1, 2, 4, 8, 16, 0):
        exact = [run for run in queue_runs(head_sha=revision) if run.commit == revision]
        if exact:
            latest = exact[0]
            if latest.completed:
                if latest.succeeded and latest.has_verified_source():
                    return latest
                raise ValueError(f"CI run {latest.id} failed or lacks a unique live verified-source for {revision}")
        else:
            same_tree = same_tree_run(revision)
            if same_tree is not None:
                return same_tree
        if delay:
            print(f"Waiting {delay}s for CI evidence for {revision}.", flush=True)
            time.sleep(delay)
    raise ValueError(f"No successful main merge-group CI with live verified-source matches push {revision}")


def main():
    revision = eligible_revision()
    if not revision:
        return
    run = select_run(revision)
    if os.environ["GITHUB_EVENT_NAME"] == "workflow_dispatch" and str(run.id) != os.environ["RUN_ID"]:
        raise ValueError("The supplied CI run does not verify this main revision")
    with Path(os.environ["GITHUB_OUTPUT"]).open("a") as output:
        output.write(f"id={run.id}\nqueue_commit={run.commit}\n")
    print(f"Revision {revision} matches verified queue commit {run.commit} from CI run {run.id}.")


if __name__ == "__main__":
    try:
        main()
    except (KeyError, OSError, TypeError, ValueError, subprocess.SubprocessError) as error:
        print(f"Release trigger failed: {error}", file=sys.stderr)
        sys.exit(1)
