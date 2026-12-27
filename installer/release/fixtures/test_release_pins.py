import base64
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest

import assemble_candidate as assembly
from fixtures.generate_fixtures import _store_path
from fixtures.handoff import generate
import rehearsal


ROOT = Path(__file__).resolve().parents[3]
WORKFLOW = ROOT / ".github/workflows/release.yml"
SIGNED = "Read back the signed release roots"
PREPARE = "Pin and verify the release tool pairs"
PUBLISH = "Publish the verified and pinned draft"
PROMOTE = "Promote the published release tool pairs"
SYSTEMS = ("x86_64-linux", "aarch64-linux", "aarch64-darwin")
TOKEN = "local-pin-test-secret"
RETAIN_ONE = {"tag": "Revisions", "contents": 1}

MOCK_CLI = '''
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

runner = Path(__file__).absolute().parent
command = Path(sys.argv[0]).name
args = sys.argv[1:]
state_path = runner / "provider.json"

def load_state():
    return json.loads(state_path.read_text())

def save_state(state):
    state_path.write_text(json.dumps(state))

def argument(flag):
    return args[args.index(flag) + 1]

def protected(pins):
    return {pin["lastRevision"]["storePath"] for pin in pins
            if not pin["lastRevision"]["orphaned"]}

def record(state, event):
    state["events"].append({**event, "protected": sorted(protected(state["pins"]))})

if command == "curl":
    assert args[-1] == "https://app.cachix.org/api/v1/cache/neohaskell/pin", args
    assert args[0] in ("-q", "--disable"), args
    state = load_state()
    assert "CACHIX_AUTH_TOKEN" not in os.environ, "Cachix token propagated to curl subprocess"
    token = expected_token
    assert all(token not in arg for arg in args), "Authorization token passed through argv"
    method = argument("--request") if "--request" in args else (
        argument("-X") if "-X" in args else "POST" if "--data-binary" in args else "GET")
    if method == "POST":
        assert "@-" in args, "Expected the Authorization header via stdin"
        assert sys.stdin.read().strip() == f"Authorization: Bearer {token}", "Missing Authorization header"
        payload = json.loads(argument("--data-binary"))
        name, path = payload["name"], payload["storePath"]
        assert set(payload) == {"name", "storePath", "artifacts", "keep"}, payload
        assert payload["artifacts"] == [] and payload["keep"] == {"tag": "Revisions", "contents": 1}, payload
        row = {"name": name, "keep": payload["keep"],
               "lastRevision": {"storePath": path, "orphaned": False}}
        if "write_created_on" in state:
            row["lastRevision"]["createdOn"] = state["write_created_on"]
        after = [pin for pin in state["pins"] if pin["name"] != name] + [row]
        quota_paths = protected(after)
        if state.get("charge_before_credit"):
            quota_paths |= protected(state["pins"])
        status = state.get("fail_writes", {}).get(name, 200)
        if status == 200 and len(quota_paths) > state.get("quota", 1_000):
            status = 402
        if status == 200 and name != state.get("omit"):
            state["pins"] = after
        record(state, {"operation": "post", "payload": payload, "status": status})
        body = f"Provider error body with {token}" if status != 200 else "null"
    elif method == "GET":
        status, body = 200, json.dumps(state["pins"])
        if "@-" in args:
            assert sys.stdin.read().strip() == f"Authorization: Bearer {token}", "Missing Authorization header"
        record(state, {"operation": "inventory"})
    else:
        raise AssertionError(f"Unexpected Cachix method {method}")
    if "--output" in args:
        destination = argument("--output")
        if destination == "-":
            print(body)
        elif destination != "/dev/null":
            Path(destination).write_text(body)
    if "--write-out" in args:
        print(status, end="")
    elif "--output" not in args:
        print(body)
    save_state(state)
    if status >= 400 and ("--fail" in args or "-fsS" in args):
        sys.exit(22)
elif command == "gh":
    assert "CACHIX_AUTH_TOKEN" not in os.environ, "Cachix token propagated to GitHub subprocess"
    state = load_state()
    if args[0] == "api":
        assert "--method" not in args and "-f" not in args, args
        endpoint = args[-1].removeprefix("repos/neohaskell/NeoHaskell/")
        if endpoint in ("releases", "releases?per_page=100"):
            print(json.dumps([state["releases"]]))
        elif "/assets" in endpoint:
            release_id = endpoint.split("/")[1]
            print(json.dumps([[state["assets"][release_id]]]))
        else:
            release_id = int(endpoint.split("/")[1])
            print(json.dumps(next(row for row in state["releases"] if row["id"] == release_id)))
    elif args[:2] == ["release", "download"]:
        assert argument("--pattern") == "candidate.json", args
        release = next(row for row in state["releases"] if row["tag_name"] == args[2])
        assert not release["draft"], args
        shutil.copyfile(runner / f"candidate-{release['id']}.json", Path(argument("--dir")) / "candidate.json")
    elif args[:2] == ["release", "edit"]:
        assert "--draft=false" in args and "--latest" in args, args
        release = next(row for row in state["releases"] if row["tag_name"] == args[2])
        assert release["draft"], release
        release.update(draft=False, name=args[2])
        record(state, {"operation": "publish", "tag": args[2]})
        save_state(state)
    else:
        raise AssertionError(f"Unexpected GitHub command {args}")
elif command == "nix":
    if args[0] == "build":
        assert args[-1] == ".#legacyPackages.x86_64-linux.openssl.bin", args
        print(runner)
    elif args[0] == "path-info":
        assert argument("--store") == "https://neohaskell.cachix.org", args
        metadata = json.loads((runner / "narinfo.json").read_text())
        print(json.dumps({args[-1]: metadata[args[-1]]}))
    else:
        assert args[:6] == ["hash", "convert", "--hash-algo", "sha256", "--to", "nix32"], args
        print("0" * 52)
elif command == "openssl":
    runner = runner.parent
    fingerprint = Path(argument("-in")).read_text()
    path = fingerprint.split(";")[1]
    args[args.index("-inkey") + 1] = str(runner / "fixture-key.der")
    result = subprocess.run([os.environ["FIXTURE_OPENSSL"], *args], check=False)
    if result.returncode == 0:
        (runner / "signed" / Path(path).name).touch()
    sys.exit(result.returncode)
elif command == "git":
    assert args[:3] == ["show-ref", "--verify", "--quiet"] and args[-1].startswith("refs/tags/v"), args
else:
    raise AssertionError(f"Unexpected command {command}")
'''


class ReleasePinTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        temporary = tempfile.TemporaryDirectory()
        cls.addClassCleanup(temporary.cleanup)
        fixture = Path(temporary.name)
        source, inputs, platforms, plan = generate(fixture)
        assets = fixture / "platform-assets"
        assets.mkdir()
        cls.narinfo = {}
        for system in SYSTEMS:
            platform = platforms / f"release-platform-{system}"
            rehearsal.collect(platform, system, assets)
            report = json.loads((platform / f"platform-{assembly.TARGETS[system]}.json").read_bytes())
            cls.public_key = base64.b64decode(report["rehearsal_key"].split(":", 1)[1])
            for row in report["paths"]:
                cls.narinfo[row["store_path"]] = {
                    "narHash": row["nar_hash"], "narSize": row["nar_size"], "references": row["references"],
                    "signatures": [item.replace("rehearsal-1:", "neohaskell.cachix.org-1:")
                                   for item in row["locations"][0]["signatures"]],
                }
        cls.distribution = fixture / "release-assets"
        assembly.assemble(source, plan, inputs, cls.distribution, assets, rehearsal=True)
        cls.candidate = json.loads((cls.distribution / "candidate.json").read_bytes())
        major, minor, patch = (int(part) for part in plan["version"].split("."))
        cls.versions = ("0.0.0", plan["version"], f"{major}.{minor}.{patch + 1}", "0.0.1", plan["version"])

    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.runner = Path(temporary.name)
        self.provider = self.runner / "provider.json"
        self.finalization = self.runner / "finalization"
        self.finalization.mkdir()
        self.candidate_file = self.finalization / "release-assets" / "candidate.json"
        shutil.copytree(self.distribution, self.candidate_file.parent)
        (self.runner / "workflow-source").symlink_to(ROOT, target_is_directory=True)
        (self.runner / "source").symlink_to(ROOT, target_is_directory=True)
        (self.runner / "bin").mkdir()
        (self.runner / "signed").mkdir()
        (self.runner / "jq").symlink_to(shutil.which("jq"))
        (self.runner / "python3").symlink_to(sys.executable)
        for command in ("curl", "gh", "git", "nix", "bin/openssl"):
            program = self.runner / command
            program.write_text(f"#!{sys.executable}\nexpected_token = {TOKEN!r}\n" + textwrap.dedent(MOCK_CLI))
            program.chmod(0o755)
        (self.runner / "narinfo.json").write_text(json.dumps(self.narinfo))
        (self.runner / "fixture-key.der").write_bytes(bytes.fromhex("302a300506032b6570032100") + self.public_key)
        self.releases = []
        self.release_assets = {}
        self.roots = []
        for index, version in enumerate(self.versions):
            core = json.loads(json.dumps(self.candidate))
            if index != 1:
                core["version"] = version
                core["context"]["build_revision"] = str(index) * 40
                for position, system in enumerate(SYSTEMS):
                    core["packages"][system]["pair"]["store_path"] = _store_path(
                        20 + index * 3 + position, f"neo-pair-{version}")
            tag = f"neo-v{version}"
            release_id, run_id = index + 10, index + 70
            self.releases.append({"id": release_id, "tag_name": tag, "name": f"{tag} (run {run_id})",
                                  "target_commitish": core["context"]["build_revision"],
                                  "draft": True, "prerelease": False,
                                  "created_at": f"2026-01-0{1 if index == 4 else index + 1}T00:00:00Z"})
            candidate_path = self.runner / f"candidate-{release_id}.json"
            raw = (self.distribution / "candidate.json").read_bytes() if index == 1 else json.dumps(core).encode()
            candidate_path.write_bytes(raw)
            self.release_assets[str(release_id)] = {"name": "candidate.json", "state": "uploaded", "size": len(raw),
                                                    "digest": "sha256:" + hashlib.sha256(raw).hexdigest(),
                                                    "created_at": f"2026-01-0{index + 1}T00:00:00Z"}
            self.roots.append([core["packages"][system]["pair"]["store_path"] for system in SYSTEMS])

    def use_candidate(self, index, *, previous=None, disposition="draft"):
        release = self.releases[index]
        self.info = {"release": release["id"], "tag": release["tag_name"], "version": self.versions[index],
                     "revision": release["target_commitish"], "run_id": index + 70, "disposition": disposition,
                     "previous": self.releases[previous]["tag_name"] if previous is not None else None}
        (self.finalization / "state.json").write_text(json.dumps(self.info))
        shutil.copyfile(self.runner / f"candidate-{release['id']}.json", self.candidate_file)

    def set_provider(self, pins, *, published=(), visible=(0, 1), **options):
        releases = [{**self.releases[index], "draft": index not in published} for index in visible]
        self.provider.write_text(json.dumps({"pins": pins, "releases": releases, "assets": self.release_assets,
                                             "events": [], **options}))

    def provider_state(self):
        return json.loads(self.provider.read_text())

    def update_provider(self, **options):
        self.provider.write_text(json.dumps({**self.provider_state(), **options}))

    def pins(self, index, *, pending=False):
        prefix = "neo-pending" if pending else "neo"
        return [{"name": f"{prefix}-{system}", "keep": RETAIN_ONE,
                 "lastRevision": {"storePath": path, "orphaned": False}}
                for system, path in zip(SYSTEMS, self.roots[index])]

    def posts(self):
        return [event for event in self.provider_state()["events"] if event["operation"] == "post"]

    def run_step(self, name):
        step = WORKFLOW.read_text().split(f"      - name: {name}\n", 1)[1].split("\n      - ", 1)[0]
        header, block = step.split("\n        run: ", 1)
        if block.startswith("|\n"):
            block = textwrap.dedent(block[2:])
        cwd = "source" if "working-directory: source" in header else "workflow-source" if (
            "working-directory: workflow-source" in header) else "."
        env = {"PATH": str(self.runner), "RUNNER_TEMP": str(self.runner), "HOME": str(self.runner),
               "FINALIZATION": str(self.finalization), "VERSION": self.info["version"],
               "REVISION": self.info["revision"], "RUN_ID": str(self.info["run_id"]),
               "GITHUB_REPOSITORY": "neohaskell/NeoHaskell", "GH_TOKEN": "local-github-fixture-token",
               "FIXTURE_OPENSSL": shutil.which("openssl")}
        if name in (PREPARE, PROMOTE):
            env["CACHIX_AUTH_TOKEN"] = TOKEN
        result = subprocess.run(["/bin/bash", "--noprofile", "--norc", "-eo", "pipefail", "-c", block],
                                cwd=self.runner / cwd, env=env, text=True, capture_output=True, timeout=15)
        self.assertNotIn(TOKEN, result.stdout + result.stderr)
        return result

    def success(self, step):
        result = self.run_step(step)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)

    def failure(self, step, message=None):
        result = self.run_step(step)
        self.assertNotEqual(0, result.returncode)
        if message:
            self.assertIn(message, result.stderr + result.stdout)

    def assert_protected(self, index):
        for event in self.provider_state()["events"]:
            self.assertLessEqual(set(self.roots[index]), set(event["protected"]), event)

    def test_signed_readback_then_prepare_publish_and_promote(self):
        workflow = WORKFLOW.read_text()
        positions = [workflow.index(f"      - name: {step}\n") for step in (SIGNED, PREPARE, PUBLISH, PROMOTE)]
        self.assertEqual(sorted(positions), positions)
        self.assertIn("concurrency: *publication", workflow.split("\n  finalize:\n", 1)[1])
        self.use_candidate(1, previous=0)
        self.set_provider(self.pins(0) + self.pins(0, pending=True), published=[0])
        self.success(SIGNED)
        signed = {file.name for file in (self.runner / "signed").iterdir()}
        self.assertEqual(12, len(self.narinfo))
        self.assertEqual({Path(path).name for path in self.narinfo}, signed)
        self.success(PREPARE)
        self.assertCountEqual(self.pins(0) + self.pins(1, pending=True), self.provider_state()["pins"])
        self.success(PREPARE)
        self.assertEqual(3, len(self.posts()))
        self.failure(PROMOTE)
        self.assertEqual(3, len(self.posts()))
        self.success(PUBLISH)
        self.assert_protected(0)
        self.success(PROMOTE)
        self.assertCountEqual(self.pins(1) + self.pins(1, pending=True), self.provider_state()["pins"])
        events = self.provider_state()["events"]
        published = next(index for index, event in enumerate(events) if event["operation"] == "publish")
        for event in events[published:]:
            self.assertLessEqual(set(self.roots[1]), set(event["protected"]), event)
        self.use_candidate(1, previous=0, disposition="published")
        self.success(PROMOTE)
        self.assertEqual(6, len(self.posts()))

    def test_malformed_final_platform_or_unprotected_previous_prevents_writes(self):
        self.use_candidate(1, previous=0)
        baseline = self.pins(0)
        pin = self.pins(0, pending=True)[-1]
        orphan = {**pin, "lastRevision": {**pin["lastRevision"], "orphaned": True}}
        forever = {**pin, "keep": {"tag": "Forever"}}
        for existing in (baseline + [pin, pin], baseline + [orphan], baseline + [forever], baseline[:-1]):
            with self.subTest(pins=existing):
                self.set_provider(existing, published=[0])
                self.failure(PREPARE)
                self.assertEqual([], self.posts())
                self.assertEqual(existing, self.provider_state()["pins"])

    def test_frozen_candidate_previous_digest_and_stale_release_fail_closed(self):
        self.use_candidate(1, previous=0)
        self.set_provider(self.pins(0), published=[0])
        core = json.loads(self.candidate_file.read_bytes())
        core["context"]["build_revision"] = "9" * 40
        self.candidate_file.write_text(json.dumps(core))
        self.failure(PREPARE)
        self.assertEqual([], self.posts())

        self.use_candidate(1, previous=0)
        core = json.loads(self.candidate_file.read_bytes())
        core["packages"][SYSTEMS[-1]]["pair"]["store_path"] = _store_path(80, f"neo-pair-{self.versions[1]}")
        self.candidate_file.write_text(json.dumps(core))
        self.failure(PREPARE)
        self.assertEqual([], self.posts())

        self.use_candidate(1, previous=0)
        assets = self.provider_state()["assets"]
        assets["10"]["digest"] = "sha256:" + "f" * 64
        self.update_provider(assets=assets)
        self.failure(PREPARE)
        self.assertEqual([], self.posts())

        self.set_provider(self.pins(2) + self.pins(2, pending=True), published=[0, 2], visible=[0, 1, 2])
        self.failure(PREPARE)
        self.set_provider(self.pins(2) + self.pins(2, pending=True), published=[0, 1, 2], visible=[0, 1, 2])
        self.use_candidate(1, previous=0, disposition="published")
        self.failure(PROMOTE)
        self.assertEqual([], self.posts())
        self.assertCountEqual(self.pins(2) + self.pins(2, pending=True), self.provider_state()["pins"])

    def test_conflicting_same_version_or_newer_managed_roots_block_all_replacements(self):
        self.use_candidate(1, previous=0)
        exact = self.pins(1, pending=True)[-1]
        conflict = {**exact, "lastRevision": {**exact["lastRevision"],
                    "storePath": _store_path(80, f"neo-pair-{self.versions[1]}")}}
        stable = self.pins(0)[-1]
        stable_conflict = {**stable, "lastRevision": {**stable["lastRevision"],
                           "storePath": _store_path(80, f"neo-pair-{self.versions[0]}"),
                           "createdOn": "2026-01-01T00:00:00Z"}}
        for existing in (self.pins(0) + [conflict],
                         self.pins(0) + self.pins(2, pending=True)[-1:],
                         self.pins(0)[:-1] + [stable_conflict] + self.pins(0, pending=True)[-1:],
                         self.pins(0)[:-1] + self.pins(2)[-1:] + self.pins(0, pending=True)[-1:]):
            with self.subTest(pins=existing):
                self.set_provider(existing, published=[0])
                self.failure(PREPARE)
                self.assertEqual([], self.posts())
                self.assertEqual(existing, self.provider_state()["pins"])

    def test_new_canonical_draft_replaces_partial_pending_at_the_same_version(self):
        self.use_candidate(1, previous=0)
        stable = self.pins(0)
        self.set_provider(stable, published=[0], fail_writes={self.pins(1, pending=True)[1]["name"]: 402},
                          write_created_on="2026-01-03T00:00:00.123456Z")
        self.failure(PREPARE, "402")
        self.assertEqual([200, 402], [event["status"] for event in self.posts()])
        self.assert_protected(0)
        partial = self.provider_state()["pins"]
        self.update_provider(releases=[self.provider_state()["releases"][0], self.releases[4]],
                             fail_writes={}, events=[], write_created_on="2026-01-06T00:00:00Z")

        self.failure(PREPARE, "Expected one canonical release")
        self.assertEqual([], self.posts())
        self.assertEqual(partial, self.provider_state()["pins"])

        self.use_candidate(4, previous=0)
        self.success(PREPARE)
        self.assertEqual(self.roots[4], [event["payload"]["storePath"] for event in self.posts()])
        self.assert_protected(0)
        self.success(PREPARE)
        self.use_candidate(1, previous=0)
        self.failure(PREPARE, "Expected one canonical release")
        self.assertEqual(3, len(self.posts()))

    def test_same_version_cannot_replace_pending_without_a_strict_timestamp_order(self):
        self.use_candidate(4, previous=0)
        pending = self.pins(1, pending=True)[-1]
        asset_id = str(self.releases[4]["id"])
        created_at = self.release_assets[asset_id]["created_at"]
        for pin_time, asset_time in (("invalid", created_at), ("2026-01-03T00:00:00", created_at),
                                     (created_at, created_at), ("2026-01-06T00:00:00Z", created_at),
                                     ("2026-01-03T00:00:00Z", None), ("2026-01-03T00:00:00Z", "invalid"),
                                     ("2026-01-03T00:00:00Z", "2026-01-05T00:00:00")):
            with self.subTest(pin_time=pin_time, asset_time=asset_time):
                pin = {**pending, "lastRevision": {**pending["lastRevision"], "createdOn": pin_time}}
                existing = self.pins(0) + [pin]
                self.set_provider(existing, published=[0], visible=[0, 4])
                assets = self.provider_state()["assets"]
                if asset_time is None:
                    del assets[asset_id]["created_at"]
                else:
                    assets[asset_id]["created_at"] = asset_time
                self.update_provider(assets=assets)
                self.failure(PREPARE, "Conflicting Cachix pin")
                self.assertEqual([], self.posts())
                self.assertEqual(existing, self.provider_state()["pins"])

    def test_retries_after_partial_prepare_and_readback_failure_without_duplicate_posts(self):
        self.use_candidate(1, previous=0)
        desired = self.pins(1, pending=True)
        failure = desired[1]["name"]
        self.set_provider(self.pins(0), published=[0], fail_writes={failure: 402})
        self.failure(PREPARE, "402")
        self.assertEqual([200, 402], [event["status"] for event in self.posts()])
        self.assert_protected(0)

        self.update_provider(fail_writes={}, omit=desired[-1]["name"], events=[])
        self.failure(PREPARE)
        self.assertCountEqual([row["name"] for row in desired[1:]], [event["payload"]["name"] for event in self.posts()])
        self.assert_protected(0)
        self.update_provider(omit=None, events=[])
        self.success(PREPARE)
        self.assertEqual([desired[-1]["name"]], [event["payload"]["name"] for event in self.posts()])
        self.assertCountEqual(self.pins(0) + desired, self.provider_state()["pins"])

    def test_prepare_repairs_previous_partial_promotion_before_replacing_pending(self):
        self.use_candidate(1, previous=0)
        self.set_provider(self.pins(0), published=[0])
        self.success(PREPARE)
        self.success(PUBLISH)
        stable = self.pins(1)
        self.update_provider(fail_writes={stable[1]["name"]: 402}, events=[])
        self.failure(PROMOTE, "402")
        self.assert_protected(1)
        self.assertCountEqual(stable[:1] + self.pins(0)[1:] + self.pins(1, pending=True),
                              self.provider_state()["pins"])

        self.use_candidate(2, previous=1)
        self.update_provider(fail_writes={}, events=[], releases=self.provider_state()["releases"] + [self.releases[2]])
        self.success(PREPARE)
        self.assert_protected(1)
        self.assertEqual([row["name"] for row in stable[1:]], [
            event["payload"]["name"] for event in self.posts()[:2]])
        self.assertCountEqual(stable + self.pins(2, pending=True), self.provider_state()["pins"])
        self.success(PUBLISH)
        self.success(PROMOTE)
        self.assertCountEqual(self.pins(2) + self.pins(2, pending=True), self.provider_state()["pins"])

    def test_published_retry_completes_partial_stable_promotion(self):
        self.use_candidate(1, previous=0)
        stable = self.pins(1)
        pins = stable[:1] + self.pins(0)[1:] + self.pins(1, pending=True)
        self.set_provider(pins, published=[0, 1])
        self.use_candidate(1, previous=0, disposition="published")
        self.success(PROMOTE)
        self.assertEqual([row["name"] for row in stable[1:]], [event["payload"]["name"] for event in self.posts()])
        self.assert_protected(1)
        self.assertCountEqual(stable + self.pins(1, pending=True), self.provider_state()["pins"])

    def test_published_retry_cannot_replace_different_stable_root_at_the_same_version(self):
        self.use_candidate(4, previous=0, disposition="published")
        stable = self.pins(1)[-1]
        stable["lastRevision"]["createdOn"] = "2026-01-03T00:00:00Z"
        existing = self.pins(0)[:-1] + [stable] + self.pins(4, pending=True)
        self.set_provider(existing, published=[0, 4], visible=[0, 4])
        self.failure(PROMOTE, "Conflicting Cachix pin")
        self.assertEqual([], self.posts())
        self.assertEqual(existing, self.provider_state()["pins"])

    def test_near_cap_quota_with_provider_credit_before_or_after_replacement(self):
        self.use_candidate(1, previous=0)
        unrelated = {"name": f"neo-{self.versions[0]}-unmanaged-platform", "keep": {"tag": "Forever"},
                     "lastRevision": {"storePath": _store_path(40, "unrelated"), "orphaned": False}}
        existing = self.pins(0) + self.pins(3, pending=True) + [unrelated]
        self.set_provider(existing, published=[0], quota=7, charge_before_credit=True)
        self.failure(PREPARE, "402")
        self.assertEqual([402], [event["status"] for event in self.posts()])
        self.assertEqual(existing, self.provider_state()["pins"])
        self.assert_protected(0)

        self.update_provider(charge_before_credit=False, events=[])
        self.success(PREPARE)
        self.assert_protected(0)
        self.assertCountEqual(self.pins(0) + self.pins(1, pending=True) + [unrelated], self.provider_state()["pins"])

    def test_legacy_only_inventory_requires_migration_before_preparing_candidate(self):
        self.use_candidate(1, previous=0)
        legacy = [{**row, "name": f"neo-{self.versions[0]}-{system}", "keep": {"tag": "Forever"}}
                  for row, system in zip(self.pins(0), SYSTEMS)]
        self.set_provider(legacy, published=[0])
        self.failure(PREPARE)
        self.assertEqual([], self.posts())
        self.assert_protected(0)

    def test_partial_legacy_migration_blocks_prepare_with_all_stable_pins_present(self):
        self.use_candidate(1, previous=0)
        stable = self.pins(0)
        legacy = {**stable[-1], "name": f"neo-{self.versions[0]}-{SYSTEMS[-1]}", "keep": {"tag": "Forever"}}
        self.set_provider(stable + [legacy], published=[0])
        self.failure(PREPARE, "Finish the Cachix pin migration")
        self.assertEqual([], self.posts())
        self.assertEqual(stable + [legacy], self.provider_state()["pins"])

        self.use_candidate(0, disposition="published")
        self.set_provider(stable[:-1] + self.pins(0, pending=True)[-1:] + [legacy], published=[0], visible=[0])
        self.success(PROMOTE)
        self.assertEqual([stable[-1]["name"]], [event["payload"]["name"] for event in self.posts()])
        self.assert_protected(0)
