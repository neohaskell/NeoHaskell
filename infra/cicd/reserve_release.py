"""Reserve one frozen main revision under the publication lock."""
import json
import os
from pathlib import Path
import re
import subprocess

from release_trigger import command, MAIN, REPOSITORY, SHA


STABLE = re.compile(r"neo-v([0-9]+)\.([0-9]+)\.([0-9]+)")


def disposition(releases, tag, revision, owner):
    version = tuple(map(int, STABLE.fullmatch(tag).groups()))
    latest = None
    for release in releases:
        match = STABLE.fullmatch(release["tag_name"])
        if not match or release["prerelease"]:
            continue
        if release["draft"]:
            source = release["target_commitish"]
            if source == revision and release["tag_name"] == tag:
                if release["name"] != owner:
                    return f"Duplicate of {release['name']}. Resume its original run."
                continue
            if SHA.fullmatch(source) and subprocess.run(
                    ["git", "merge-base", "--is-ancestor", revision, source]).returncode == 0:
                return f"Superseded by the selected draft for {source}."
            raise ValueError(f"Finish {release['name']}, then use Re-run all jobs to plan this unreserved push again")
        published = tuple(map(int, match.groups()))
        if latest is None or published > latest[0]:
            latest = published, match.group()
    if latest:
        previous = "refs/tags/" + latest[1]
        if subprocess.run(["git", "merge-base", "--is-ancestor", revision, previous]).returncode == 0:
            return f"Already covered by {latest[1]}."
        command("git", "merge-base", "--is-ancestor", previous, revision)
        if latest[0] >= version:
            raise ValueError(f"{latest[1]} shipped first. Use Re-run all jobs to re-plan this unreserved push")
    return None


def main():
    inputs = Path("release-inputs")
    plan = json.loads((inputs / "plan.json").read_bytes())
    revision = plan["build_revision"]
    tag = "neo-v" + plan["version"]
    if (os.environ["GITHUB_REF"] != MAIN or os.environ["GITHUB_REPOSITORY"] != REPOSITORY
            or revision != os.environ["GITHUB_SHA"] or revision != command("git", "rev-parse", "HEAD")
            or not STABLE.fullmatch(tag) or (inputs / "publish").read_text().strip() != "true"):
        raise ValueError("Expected a verified main release for the checked-out revision")
    owner = f"{tag} (run {os.environ['GITHUB_RUN_ID']})"
    pages = json.loads(command("gh", "api", "--paginate", "--slurp", f"repos/{REPOSITORY}/releases?per_page=100"))
    releases = [row for page in pages for row in page]
    reason = disposition(releases, tag, revision, owner)
    if reason:
        print(reason)
        with Path(os.environ["GITHUB_STEP_SUMMARY"]).open("a") as summary:
            print(reason, file=summary)
        return
    notes = inputs / "release-notes.md"
    rendered = command("sh", "infra/cicd/release-notes.sh", "render")
    if rendered != notes.read_text().strip():
        raise ValueError("The release base changed. Use Re-run all jobs to re-plan this unreserved push")
    if not any(row["tag_name"] == tag for row in releases):
        command("gh", "release", "create", tag, "--draft", "--target", revision, "--title", owner,
                "--notes-file", str(notes))
    draft = json.loads(command("gh", "release", "view", tag, "--json", "isDraft,isPrerelease,targetCommitish,name,body"))
    if (not draft["isDraft"] or draft["isPrerelease"] or draft["targetCommitish"] != revision
            or draft["name"] != owner or draft["body"].strip() != notes.read_text().strip()):
        raise ValueError("Release draft differs from the frozen candidate")
    with Path(os.environ["GITHUB_OUTPUT"]).open("a") as output:
        print("selected=true", file=output)


if __name__ == "__main__":
    main()
