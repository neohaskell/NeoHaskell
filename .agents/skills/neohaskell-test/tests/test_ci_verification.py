from __future__ import annotations

import fnmatch
import os
import re
import subprocess
import sys
import tempfile
import unittest
from dataclasses import dataclass
from pathlib import Path

sys.dont_write_bytecode = True
REPOSITORY = Path(__file__).resolve().parents[4]
WORKFLOWS = REPOSITORY / ".github/workflows"

FRAMEWORK_RUNNER_INPUTS = (
    ".agents/skills/neohaskell-test/scripts/run-doctest",
    ".agents/skills/neohaskell-test/scripts/run-testbed",
    ".agents/skills/neohaskell-test/scripts/test_runtime.py",
    ".agents/skills/neohaskell-best-practices/scripts/bounded_process.py",
    ".agents/skills/neohaskell-best-practices/scripts/repo-root",
    ".agents/skills/neohaskell-best-practices/scripts/toolchain-fp",
    ".agents/skills/neohaskell-best-practices/scripts/with-toolchain",
)
CI_GATES = {
    "test.yml": ("ci-gate", ("build", "test-core", "test-transport", "test-auth", "test-integration", "test-integrations", "test-service", "test-hurl")),
    "neo-ci.yml": ("neo-ci-gate", ("rust", "ide", "nix-package", "consumer-contract", "toolchain")),
}
EXPENSIVE_JOB_SELECTORS = {
    "test.yml": {"build": "compiled"},
    "neo-ci.yml": {"rust": "touched", "ide": "touched", "nix-package": "touched"},
}


@dataclass(frozen=True)
class AdmissionCase:
    name: str
    action: str
    draft: bool
    label_event: bool
    label_present: bool
    changed_paths: tuple[str, ...]
    runs_expensive: bool
    selects_component: bool


ADMISSION_CASES = (
    AdmissionCase("ready PR", "opened", False, False, False, ("core/core/Task.hs",), True, True),
    AdmissionCase("unlabelled draft", "opened", True, False, False, ("core/core/Task.hs",), False, True),
    AdmissionCase("labelled draft", "labeled", True, True, True, ("core/core/Task.hs",), True, True),
    AdmissionCase("held label on draft update", "synchronize", True, False, True, ("core/core/Task.hs",), True, True),
    AdmissionCase("unrelated label on ready PR", "labeled", False, False, False, ("core/core/Task.hs",), True, True),
    AdmissionCase("unrelated label while request label remains", "labeled", True, False, True, ("core/core/Task.hs",), True, True),
    AdmissionCase("unrelated label on ordinary draft", "labeled", True, False, False, ("core/core/Task.hs",), False, True),
    AdmissionCase("unrelated source on ready PR", "opened", False, False, False, ("docs/guide.md",), True, False),
    AdmissionCase("labelled draft with unrelated source", "labeled", True, True, True, ("docs/guide.md",), True, False),
)


def workflow(name: str) -> str:
    return (WORKFLOWS / name).read_text(encoding="utf-8")


def job_block(text: str, name: str) -> str:
    lines = text.splitlines()
    start = lines.index(f"  {name}:") + 1
    selected = []
    for line in lines[start:]:
        if line.startswith("  ") and not line.startswith("    "):
            break
        selected.append(line)
    return "\n".join(selected)


def shell_script(text: str, job: str, step: str | None = None) -> str:
    lines = job_block(text, job).splitlines()
    if step is not None:
        start = lines.index(f"      - name: {step}") + 1
        lines = lines[start:]
    run_index = next(index for index, line in enumerate(lines) if line.strip() == "run: |" and len(line) - len(line.lstrip()) == 8)
    script = []
    for line in lines[run_index + 1 :]:
        if line.strip() and len(line) - len(line.lstrip()) < 10:
            break
        script.append(line[10:] if line.strip() else "")
    return "\n".join(script)


def temp_root() -> Path:
    path = REPOSITORY / ".agents-state/neohaskell-test-ci"
    path.mkdir(parents=True, exist_ok=True)
    return path


def run_change_detection(
    name: str,
    *,
    event: str = "pull_request",
    action: str,
    draft: bool,
    label_event: bool,
    label_present: bool,
    changed_paths: tuple[str, ...],
    push_before: str = "1" * 40,
    before_commit_exists: bool = True,
    release_attempt: str = "",
) -> tuple[subprocess.CompletedProcess[str], dict[str, str]]:
    script = shell_script(workflow(name), "changes")
    with tempfile.TemporaryDirectory(dir=temp_root()) as directory:
        temporary = Path(directory)
        bin_dir = temporary / "bin"
        bin_dir.mkdir()
        fake_git = bin_dir / "git"
        fake_git.write_text(
            "#!/bin/sh\nprintf '%s\\n' \"$*\" >> \"$TEST_GIT_LOG\"\n"
            "if [ \"$1\" = cat-file ]; then\n"
            "  [ \"$TEST_GIT_BEFORE_EXISTS\" = true ] || exit 1\n"
            "  exit 0\n"
            "fi\n"
            "[ \"$1\" = diff ] || exit 2\n"
            "case \" $* \" in\n"
            "  *' -z '*) printf '%s\\n' \"$TEST_CHANGED_PATHS\" | tr '\\n' '\\000' ;;\n"
            "  *) printf '%s\\n' \"$TEST_CHANGED_PATHS\" ;;\n"
            "esac\n",
            encoding="utf-8",
        )
        fake_git.chmod(0o755)
        output = temporary / "github-output"
        git_log = temporary / "git-log"
        environment = os.environ.copy()
        environment.update(
            {
                "ACTION": action,
                "BASE_SHA": "3" * 40,
                "RUNNER_TEMP": str(temporary),
                "EVENT": event,
                "RUN_EXPENSIVE": str(event != "pull_request" or not draft or label_present).lower(),
                "GITHUB_OUTPUT": str(output),
                "PATH": f"{bin_dir}:{environment.get('PATH', '')}",
                "PUSH_BEFORE": push_before,
                "RELEASE_ATTEMPT": release_attempt,
                "TEST_GIT_BEFORE_EXISTS": str(before_commit_exists).lower(),
                "TEST_GIT_LOG": str(git_log),
                "TEST_CHANGED_PATHS": "\n".join(changed_paths),
            }
        )
        result = subprocess.run(["bash", "-c", script], cwd=REPOSITORY, env=environment, capture_output=True, text=True, timeout=10)
        values = {}
        if output.exists():
            for line in output.read_text(encoding="utf-8").splitlines():
                key, value = line.split("=", 1)
                values[key] = value
        values["_git_calls"] = git_log.read_text(encoding="utf-8").splitlines() if git_log.exists() else []
        return result, values


def job_runs(name: str, job: str, outputs: dict[str, str]) -> bool:
    lines = job_block(workflow(name), job).splitlines()
    start = next((index for index, line in enumerate(lines) if line.strip() == "if: >-"), None)
    if start is None:
        return True
    guard_lines = []
    for line in lines[start + 1 :]:
        if line.strip() and len(line) - len(line.lstrip()) < 6:
            break
        if line.strip():
            guard_lines.append(line.strip())
    guard = " ".join(guard_lines)
    predicate = re.compile(r"needs\.changes\.outputs\.([A-Za-z0-9_-]+)\s*==\s*'true'")
    evaluated = predicate.sub(lambda match: str(outputs.get(match.group(1)) == "true").lower(), guard)
    alternative = re.fullmatch(r"(true|false) && \((true|false) \|\| (true|false)\)", evaluated)
    if alternative:
        required, first_choice, second_choice = alternative.groups()
        return required == "true" and "true" in (first_choice, second_choice)
    if not re.fullmatch(r"(?:true|false)(?:\s*&&\s*(?:true|false))*", evaluated):
        raise AssertionError(f"unsupported {name} job condition for {job}: {guard}")
    return all(value.strip() == "true" for value in evaluated.split("&&"))


def run_gate(name: str, *, run_expensive: bool, selected: dict[str, str], changes_result: str, job_results: dict[str, str]) -> subprocess.CompletedProcess[str]:
    gate, _ = CI_GATES[name]
    script = shell_script(workflow(name), gate)
    result_pattern = re.compile(r"\$\{\{\s*needs\.([A-Za-z0-9_-]+)\.result\s*\}\}")
    script = result_pattern.sub(lambda match: job_results.get(match.group(1), "success"), script)
    if "${{" in script:
        raise AssertionError(f"unresolved workflow expression in {name} gate")
    environment = os.environ.copy()
    environment.update(selected)
    environment["CHANGES_RESULT"] = changes_result
    environment["RUN_EXPENSIVE"] = str(run_expensive).lower()
    return subprocess.run(["bash", "-c", script], cwd=REPOSITORY, env=environment, capture_output=True, text=True, timeout=10)


def selected_values(name: str, selected: bool) -> dict[str, str]:
    if name == "test.yml":
        return {"COMPILED": str(selected).lower()}
    if name == "neo-ci.yml":
        value = str(selected).lower()
        return {"TOUCHED": value, "CONSUMER": value, "TOOLCHAIN": value, "PACKAGE": value}
    return {"TOUCHED": str(selected).lower()}


class CiVerificationTests(unittest.TestCase):
    def assert_linux_integrations_required(self, text):
        suite = job_block(text, "test-integrations")
        self.assertRegex(suite, r"(?m)^    needs: \[build\]$")
        self.assertNotIn("continue-on-error:", suite)
        self.assertNotIn("--match", suite)
        self.assertNotIn("--test-options", suite)
        self.assertEqual(
            shell_script(text, "test-integrations", "Run nhintegrations-test").replace("\\\n", "").split(),
            ["set", "-o", "pipefail", "LOG_LEVEL=Warn", "nix", "develop", ".#ci", "--command",
             "cabal", "test", "nhintegrations-test", "--test-show-details=direct", "|", "tee",
             ".nhintegrations-test.report"],
        )
        self.assertIn("uses: actions/upload-artifact@", suite)
        self.assertIn("if: always()", suite)
        self.assertIn("path: .nhintegrations-test.report", suite)
        self.assertIn("include-hidden-files: true", suite)
        self.assertIn("if-no-files-found: error", suite)
        gate = job_block(text, "ci-gate")
        self.assertIn("if: always()", gate)
        needs = re.search(r"(?m)^    needs: \[(.*?)\]$", gate)[1]
        self.assertIn("test-integrations", [name.strip() for name in needs.split(",")])
        self.assertIn("needs.test-integrations.result", gate)

    def test_linux_suite_is_required(self):
        self.assert_linux_integrations_required(workflow("test.yml"))
        for status in ("failure", "cancelled", "skipped"):
            with self.subTest(status=status):
                result = run_gate("test.yml", run_expensive=True, selected={"COMPILED": "true"},
                                  changes_result="success", job_results={"test-integrations": status})
                self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertIn("test-integrations did not pass", result.stdout)

    def test_linux_suite_preserves_failure_and_detailed_output(self):
        script = shell_script(workflow("test.yml"), "test-integrations", "Run nhintegrations-test")
        for exit_code in (0, 37):
            with self.subTest(exit_code=exit_code), tempfile.TemporaryDirectory(dir=temp_root()) as directory:
                temporary = Path(directory)
                command = temporary / "nix"
                command.write_text(
                    '#!/bin/sh\nprintf "owned integration example\\n"\nexit "$SUITE_EXIT"\n'
                )
                command.chmod(0o755)
                env = dict(os.environ, PATH=str(temporary) + os.pathsep + os.defpath,
                           SUITE_EXIT=str(exit_code))
                result = subprocess.run(["bash", "-c", script], cwd=temporary, env=env,
                                        text=True, capture_output=True, timeout=10)
                self.assertEqual(result.returncode, exit_code, result.stdout + result.stderr)
                self.assertEqual(result.stdout, "owned integration example\n")
                self.assertEqual((temporary / ".nhintegrations-test.report").read_text(), result.stdout)

    def test_linux_integrations_negative_controls(self):
        source = workflow("test.yml")
        changes = {
            "missing job": ("  test-integrations:", "  removed-integrations:"),
            "missing needs": ("test-integration, test-integrations, test-service", "test-integration, test-service"),
            "missing result": ("needs.test-integrations.result", "needs.test-integration.result"),
            "wrong suite": ("cabal test nhintegrations-test", "cabal test nhcore-test-integration"),
            "narrowed suite": ("cabal test nhintegrations-test", "cabal test nhintegrations-test --test-options=--match=Video"),
            "missing details": ("--test-show-details=direct | tee .nhintegrations-test.report", "| tee .nhintegrations-test.report"),
            "missing pipefail": ("set -o pipefail", "set +o pipefail"),
            "missing upload": ("uses: actions/upload-artifact@", "uses: actions/download-artifact@"),
            "missing report": ("path: .nhintegrations-test.report", "path: other.report"),
            "empty hidden report": ("include-hidden-files: true", "include-hidden-files: false"),
            "missing report allowed": ("if-no-files-found: error", "if-no-files-found: warn"),
        }
        self.assert_linux_integrations_required(source)
        for name, (old, new) in changes.items():
            with self.subTest(name=name):
                self.assertIn(old, source)
                with self.assertRaises((AssertionError, ValueError)):
                    self.assert_linux_integrations_required(source.replace(old, new))

    def assert_macos_integrations_required(self, text):
        job = job_block(text, "tests-macos")
        command = re.search(r"(?m)^          nix develop .#ci --command cabal test --keep-going --test-show-details=direct(\n(?:          [^\n]+\n?)+)", job)
        self.assertIsNotNone(command)
        self.assertCountEqual(command[1].split(), (
            "nhcore-test-auth", "nhcore-test-auth-dns", "nhcore-test-core",
            "nhcore-test-integration", "nhintegrations-test", "nhcore-test-service",
        ))
        self.assertEqual(job.count("cabal build all"), 1)
        self.assertNotIn("matrix:", job)
        self.assertIn("brew install bash ffmpeg poppler postgresql@16", job)
        self.assertNotIn("continue-on-error:", job)
        self.assertNotIn("--match", job)
        triggers = text.split("\njobs:", 1)[0]
        self.assertIn("  workflow_dispatch:", triggers)
        self.assertNotRegex(triggers, r"(?m)^  (push|pull_request|schedule):")

    def test_macos_runs_all_suites_after_one_build(self):
        self.assert_macos_integrations_required(workflow("test-macos.yml"))

    def test_macos_integrations_negative_controls(self):
        source = workflow("test-macos.yml")
        for old, new in (
            ("nhintegrations-test nhcore-test-service", "nhcore-test-service"),
            ("cabal test --keep-going --test-show-details=direct", "cabal test nhcore-test-integration --test-show-details=direct"),
            ("--test-show-details=direct", "--test-show-details=direct --test-options=--match=Video"),
            ("  workflow_dispatch:", "  push:"),
        ):
            with self.subTest(old=old):
                self.assertIn(old, source)
                with self.assertRaises(AssertionError):
                    self.assert_macos_integrations_required(source.replace(old, new))

    def test_checks_executes_owned_gate_tests_and_propagates_failure(self):
        script = shell_script(workflow("checks.yml"), "tooling")
        owned = ".agents/skills/neohaskell-test/tests/"
        for failing_test in ("", owned + "test_test_runtime.py", owned + "test_ci_verification.py"):
            with self.subTest(failing_test=failing_test), tempfile.TemporaryDirectory(dir=temp_root()) as directory:
                temporary = Path(directory)
                command = temporary / "python3"
                command.write_text(
                    '#!/bin/sh\nprintf "%s\\n" "$1" >> "$FIXTURE_LOG"\n'
                    '[ "$1" != "$FAILING_TEST" ]\n'
                )
                command.chmod(0o755)
                log = temporary / "calls"
                env = dict(os.environ, PATH=str(temporary) + os.pathsep + os.defpath,
                           FIXTURE_LOG=str(log), FAILING_TEST=failing_test)
                result = subprocess.run(["bash", "-c", script], cwd=REPOSITORY, env=env,
                                        text=True, capture_output=True, timeout=10)
                calls = log.read_text().splitlines()
                if failing_test:
                    self.assertIn(failing_test, calls)
                    self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
                else:
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    self.assertIn(owned + "test_test_runtime.py", calls)
                    self.assertIn(owned + "test_ci_verification.py", calls)

    def test_core_inherits_the_build_shell_and_cache(self) -> None:
        core = job_block(workflow("test.yml"), "test-core")
        build = job_block(workflow("test.yml"), "build")
        self.assertIn("&nix-setup", build)
        self.assertIn("http2 = false", build)
        self.assertIn("https://neohaskell.cachix.org?priority=30 https://cache.iog.io", build)
        self.assertIn("*nix-setup", core)
        self.assertIn("nix develop .#ci --command cabal test nhcore-test-core", core)

    def test_ci_shell_omits_editor_tools_before_shell_construction(self) -> None:
        flake = (REPOSITORY / "flake.nix").read_text(encoding="utf-8")
        self.assertIn("ciProject = pkgs.hixProject.appendModule", flake)
        tools = re.search(r"shell\.tools = lib\.mkForce \{([^}]*)\};", flake)
        self.assertIsNotNone(tools)
        self.assertEqual(
            set(re.findall(r"([\w-]+)\s*=\s*\"latest\";", tools[1])),
            {"cabal", "doctest", "hspec-discover"},
        )
        self.assertIn("ci = ciProject.shell", flake)

    def test_service_passes_both_private_databases_to_the_full_suite(self) -> None:
        service = job_block(workflow("test.yml"), "test-service")
        self.assertIn("nix develop .#ci --command cabal test nhcore-test-service", service)
        setup = shell_script(workflow("test.yml"), "test-service")
        with tempfile.TemporaryDirectory(dir=temp_root()) as directory:
            temporary = Path(directory)
            calls = temporary / "docker-calls"
            command = temporary / "docker"
            command.write_text('#!/bin/sh\nprintf "%s\\n" "$*" >> "$DOCKER_CALLS"\n')
            command.chmod(0o755)
            github_env = temporary / "github-env"
            env = dict(os.environ, PATH=str(temporary) + os.pathsep + os.defpath,
                       GITHUB_ENV=str(github_env), GITHUB_RUN_ID="10", GITHUB_RUN_ATTEMPT="2",
                       POSTGRES_CONTAINER="postgres-fixture", DOCKER_CALLS=str(calls))
            subprocess.run(["bash", "-e", "-c", setup], env=env, check=True, timeout=10)
            self.assertEqual(calls.read_text().splitlines(), [
                "exec postgres-fixture createdb -U neohaskell nh_file_upload_ci_10_2",
                "exec postgres-fixture createdb -U neohaskell nh_cryptoerasure_ci_10_2",
            ])
            self.assertEqual(github_env.read_text().splitlines(), [
                "FILE_UPLOAD_TEST_DB=nh_file_upload_ci_10_2",
                "CRYPTOERASURE_TEST_DB=nh_cryptoerasure_ci_10_2",
            ])

    def test_linux_build_handoff_preserves_runnable_files(self) -> None:
        text = workflow("test.yml")
        build = job_block(text, "build")
        core = job_block(text, "test-core")
        self.assertRegex(build, r"(?m)^          path: \$\{\{ runner.temp \}\}/dist-newstyle\.tar\.zst$")
        self.assertIn("archive: false", build)
        self.assertRegex(core, r"(?m)^          name: dist-newstyle\.tar\.zst$")
        self.assertRegex(core, r"(?m)^          path: \$\{\{ runner.temp \}\}$")
        archive = re.search(r"(?m)^        run: (tar --zstd -cf .+)$", build)[1]
        extract = re.search(r"(?m)^        run: (tar -xf .+)$", core)[1]
        with tempfile.TemporaryDirectory(dir=temp_root()) as directory:
            temporary = Path(directory)
            build_dir = temporary / "producer"
            test_dir = temporary / "consumer"
            binary = Path("dist-newstyle/build/nhtestbed")
            (build_dir / binary.parent).mkdir(parents=True)
            test_dir.mkdir()
            (build_dir / binary).write_text("#!/bin/sh\nprintf 'running fixture\\n'\n")
            (build_dir / binary).chmod(0o755)
            env = dict(os.environ, RUNNER_TEMP=str(temporary))
            subprocess.run(["bash", "-e", "-c", archive], cwd=build_dir, env=env, check=True, timeout=10)
            subprocess.run(["bash", "-e", "-c", extract], cwd=test_dir, env=env, check=True, timeout=10)
            output = subprocess.check_output([str(test_dir / binary)], text=True, timeout=10)
            self.assertEqual(output, "running fixture\n")

    def test_framework_diff_failure_does_not_skip_required_jobs(self) -> None:
        script = shell_script(workflow("test.yml"), "changes")
        with tempfile.TemporaryDirectory(dir=temp_root()) as directory:
            temporary = Path(directory)
            output = temporary / "github-output"
            env = dict(os.environ, EVENT="pull_request", RUN_EXPENSIVE="true", BASE_SHA="f" * 40,
                       RUNNER_TEMP=str(temporary), GITHUB_OUTPUT=str(output))
            result = subprocess.run(["bash", "-c", script], cwd=REPOSITORY, env=env, capture_output=True, timeout=10)
            self.assertNotEqual(result.returncode, 0)
            self.assertNotIn("compiled=false", output.read_text())

    def test_linux_build_requires_strict_doctest_before_artifact_upload(self) -> None:
        build = job_block(workflow("test.yml"), "build")
        self.assertRegex(build, r"nix (?:--debug )?develop .#ci --command cabal build all --disable-documentation")
        self.assertIn("nix develop .#ci --command ./.agents/skills/neohaskell-test/scripts/run-doctest --strict", build)
        self.assertLess(build.index("- name: Run doctest suite"), build.index("- uses: actions/upload-artifact@v7"))

    def test_pr_selector_matches_framework_runner_inputs_and_rejects_controls(self) -> None:
        text = workflow("test.yml")
        pattern = re.search(r"PATTERN='([^']+)'", job_block(text, "changes"))[1]
        for path in (*FRAMEWORK_RUNNER_INPUTS, "core/core/Task.hs", "cabal.project", "cabal.project.dev", "flake.nix", "flake.lock"):
            with self.subTest(path=path):
                self.assertIsNotNone(re.search(pattern, path))
        for path in (
            ".agents/skills/unrelated/scripts/helper.py",
            "docs/guide.md",
        ):
            with self.subTest(path=path):
                self.assertIsNone(re.search(pattern, path))

    def test_push_path_filter_selects_framework_runner_inputs_and_rejects_controls(self) -> None:
        text = workflow("test.yml")
        section = re.search(r"(?m)^    paths:\n((?:      - [^\n]*\n?)+)", text)
        self.assertIsNotNone(section)
        patterns = [line.strip()[2:].strip("\"'") for line in section[1].splitlines()]
        for path in (*FRAMEWORK_RUNNER_INPUTS, "core/core/Task.hs", "cabal.project", "cabal.project.dev", "flake.nix", "flake.lock"):
            with self.subTest(path=path):
                self.assertTrue(any(fnmatch.fnmatchcase(path, pattern) for pattern in patterns))
        for path in (".agents/skills/unrelated/scripts/helper.py", "docs/guide.md"):
            with self.subTest(path=path):
                self.assertFalse(any(fnmatch.fnmatchcase(path, pattern) for pattern in patterns))

    def test_pull_request_events_include_the_optional_label_request(self) -> None:
        for name in CI_GATES:
            text = workflow(name)
            event = re.search(r"(?ms)^  pull_request:\n(.*?)(?=^  push:|^permissions:)", text)[1]
            types = re.search(r"(?m)^\s+types:\s*\[(.*?)\]", event)[1]
            with self.subTest(workflow=name):
                self.assertIn("labeled", {part.strip() for part in types.split(",")})

    def test_actual_change_scripts_resolve_admission_matrix(self) -> None:
        for name in CI_GATES:
            self.assertIn(
                "RUN_EXPENSIVE: ${{ github.event_name != 'pull_request' || !github.event.pull_request.draft "
                "|| contains(github.event.pull_request.labels.*.name, 'run-full-ci') }}",
                job_block(workflow(name), "changes"),
            )
        selected_paths = {
            "test.yml": ("core/core/Task.hs", "compiled"),
            "neo-ci.yml": ("neo/src/main.rs", "touched"),
        }
        for name, (selected_path, selector) in selected_paths.items():
            for case in ADMISSION_CASES:
                paths = (selected_path,) if case.selects_component else case.changed_paths
                with self.subTest(workflow=name, case=case.name):
                    result, outputs = run_change_detection(
                        name,
                        action=case.action,
                        draft=case.draft,
                        label_event=case.label_event,
                        label_present=case.label_present,
                        changed_paths=paths,
                    )
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    self.assertEqual(outputs.get("run_expensive"), str(case.runs_expensive).lower())
                    self.assertEqual(outputs.get(selector), str(case.selects_component).lower())
                    for job, component_selector in EXPENSIVE_JOB_SELECTORS[name].items():
                        selected = outputs.get(component_selector, "false") == "true"
                        self.assertEqual(job_runs(name, job, outputs), case.runs_expensive and selected, job)

    def test_neo_contract_only_change_runs_consumer_without_component_jobs(self) -> None:
        result, outputs = run_change_detection(
            "neo-ci.yml",
            action="synchronize",
            draft=False,
            label_event=False,
            label_present=False,
            changed_paths=("core/core/Task.hs",),
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(outputs.get("run_expensive"), "true")
        self.assertEqual(outputs.get("touched"), "false")
        self.assertTrue(job_runs("neo-ci.yml", "consumer-contract", outputs))
        for job in ("rust", "ide", "nix-package"):
            self.assertFalse(job_runs("neo-ci.yml", job, outputs))

    def test_neo_consumer_selects_relevant_changes_even_on_drafts(self) -> None:
        for case in ADMISSION_CASES:
            result, outputs = run_change_detection(
                "neo-ci.yml",
                action=case.action,
                draft=case.draft,
                label_event=case.label_event,
                label_present=case.label_present,
                changed_paths=case.changed_paths,
            )
            with self.subTest(case=case.name):
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(job_runs("neo-ci.yml", "consumer-contract", outputs), case.selects_component)

    def test_consumer_paths_include_shipped_markdown_and_combined_job_inputs(self):
        cases = {
            ("AGENTS.md", ".agents/skills/principle-reuse-ci-build-outputs/SKILL.md"): False,
            ("docs/guide.md", "neo/README.md"): False,
            (".agents/skills/neohaskell-consumer-verification/SKILL.md",): False,
            ("docs/agent/index.md",): True,
            ("neo/starter/AGENTS.md",): True,
            ("neoctl/tests/Spec.hs",): True,
            ("integrations/Integration/Ocr.hs",): True,
            ("neo/assets/templates/flake.nix.j2",): True,
            ("neo/assets/ide/dist/index.html",): True,
            ("neo/assets/ide/src/model/event-model.schema.json",): True,
            ("neo/lifecycle/contract/registry.json",): True,
            ("flake.lock",): True,
            (".github/workflows/neo-ci.yml",): True,
            (".agents/skills/neohaskell-consumer-verification/scripts/neo-consumer-contract",): True,
            (".agents/skills/neohaskell-release/scripts/cache-prime",): True,
            (".agents/skills/neohaskell-release/scripts/neo-release",): True,
        }
        for paths, expected in cases.items():
            with self.subTest(paths=paths):
                result, outputs = run_change_detection(
                    "neo-ci.yml", action="synchronize", draft=False, label_event=False,
                    label_present=False, changed_paths=paths,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(job_runs("neo-ci.yml", "consumer-contract", outputs), expected)

    def test_consumer_diff_uses_pr_base_and_includes_removed_paths(self):
        with tempfile.TemporaryDirectory(dir=temp_root()) as directory:
            root = Path(directory) / "repo"
            root.mkdir()

            def git(*args):
                return subprocess.check_output(
                    ["git", "-c", "user.name=CI", "-c", "user.email=ci@example.invalid",
                     "-c", "commit.gpgSign=false", *args], cwd=root, text=True,
                ).strip()

            def commit(message):
                git("add", "-A")
                git("commit", "-qm", message)

            git("init", "-q")
            guide = root / "docs/agent/old\\nguide.md"
            guide.parent.mkdir(parents=True)
            guide.write_text("shipped guidance")
            commit("Parent branch adds a shipped page")
            base = git("rev-parse", "HEAD")
            output = Path(directory) / "github-output"
            env = dict(os.environ, EVENT="pull_request", RUN_EXPENSIVE="true",
                       BASE_SHA=base, GITHUB_OUTPUT=str(output),
                       RUNNER_TEMP=str(root.parent))
            script = shell_script(workflow("neo-ci.yml"), "changes")

            def assert_selected(expected):
                output.write_text("")
                subprocess.run(["bash", "-c", script], cwd=root, env=env, check=True)
                self.assertIn(f"consumer={expected}", output.read_text().splitlines())

            (root / "README.md").write_text("contributor notes")
            commit("Edit only contributor notes on the child branch")
            assert_selected("false")
            for unavailable in ("", "f" * 40):
                output.write_text("")
                result = subprocess.run(
                    ["bash", "-c", script], cwd=root, env={**env, "BASE_SHA": unavailable},
                    capture_output=True, text=True,
                )
                self.assertNotEqual(result.returncode, 0, result.stderr)
                self.assertNotIn("consumer=false", output.read_text().splitlines())
            guide.rename(root / "archived.md")
            commit("Move the shipped page outside the guidance directory")
            assert_selected("true")

    def test_push_event_keeps_existing_test_workflow_full_run_behavior(self) -> None:
        result, outputs = run_change_detection(
            "test.yml",
            event="push",
            action="",
            draft=False,
            label_event=False,
            label_present=False,
            changed_paths=(),
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(outputs.get("run_expensive"), "true")
        self.assertEqual(outputs.get("compiled"), "true")

    def test_neo_push_selects_components_from_the_full_before_to_head_range(self) -> None:
        before = "1" * 40
        cases = (
            ("documentation-only push", ("docs/guide.md",), "false", "false"),
            ("framework-only push", ("core/core/Task.hs",), "false", "true"),
            ("neo source push", ("neo/src/main.rs",), "true", "true"),
            ("IDE-only test push", ("neo/assets/ide/src/App.test.tsx",), "true", "false"),
        )
        for name, changed_paths, touched, contract in cases:
            result, outputs = run_change_detection(
                "neo-ci.yml",
                event="push",
                action="",
                draft=False,
                label_event=False,
                label_present=False,
                changed_paths=changed_paths,
                push_before=before,
            )
            with self.subTest(case=name):
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(outputs.get("run_expensive"), "true")
                self.assertEqual(outputs.get("touched"), touched)
                self.assertEqual(job_runs("neo-ci.yml", "consumer-contract", outputs), contract == "true")
                for job in ("rust", "ide", "nix-package"):
                    self.assertEqual(job_runs("neo-ci.yml", job, outputs), touched == "true", job)
                self.assertEqual(
                    outputs["_git_calls"],
                    [f"cat-file -e {before}^{{commit}}", f"diff --no-renames --name-only -z {before}..HEAD"],
                )

    def test_preparation_push_delegates_only_package_and_consumer_to_release_build(self):
        for before in ("1" * 40, ""):
            with self.subTest(before=before):
                result, outputs = run_change_detection(
                    "neo-ci.yml", event="push", action="", draft=False, label_event=False,
                    label_present=False, changed_paths=("neo/Cargo.toml",), push_before=before,
                    release_attempt="a" * 64,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                results = {}
                for job, expected in (("rust", True), ("ide", True), ("nix-package", False),
                                      ("consumer-contract", False), ("toolchain", False)):
                    self.assertEqual(job_runs("neo-ci.yml", job, outputs), expected, job)
                    results[job] = "success" if expected else "skipped"
                selected = {key.upper(): outputs[key] for key in ("touched", "toolchain", "package", "consumer")}
                gate = run_gate("neo-ci.yml", run_expensive=True, selected=selected,
                                changes_result="success", job_results=results)
                self.assertEqual(gate.returncode, 0, gate.stdout + gate.stderr)

    def test_neo_push_with_missing_or_invalid_before_selects_all_components(self) -> None:
        for name, before, before_exists in (
            ("missing before", "", True),
            ("all-zero before", "0" * 40, True),
            ("unavailable before commit", "2" * 40, False),
        ):
            result, outputs = run_change_detection(
                "neo-ci.yml",
                event="push",
                action="",
                draft=False,
                label_event=False,
                label_present=False,
                changed_paths=("docs/guide.md",),
                push_before=before,
                before_commit_exists=before_exists,
            )
            with self.subTest(case=name):
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(outputs.get("touched"), "true")
                self.assertTrue(job_runs("neo-ci.yml", "consumer-contract", outputs))
                for job in ("rust", "ide", "nix-package"):
                    self.assertTrue(job_runs("neo-ci.yml", job, outputs), job)
                expected_git_calls = [] if not before or set(before) == {"0"} else [f"cat-file -e {before}^{{commit}}"]
                self.assertEqual(outputs["_git_calls"], expected_git_calls)
        neo_push = re.search(r"(?ms)^  push:\n(.*?)(?=^permissions:)", workflow("neo-ci.yml"))[1]
        self.assertNotRegex(neo_push, r"(?m)^\s+paths:")

    def test_aggregates_enforce_selected_jobs_for_ready_and_labelled_prs(self) -> None:
        for name, (gate, jobs) in CI_GATES.items():
            with self.subTest(workflow=name, state="ready PR success"):
                success = run_gate(name, run_expensive=True, selected=selected_values(name, True), changes_result="success", job_results={})
                self.assertEqual(success.returncode, 0, success.stdout + success.stderr)
            with self.subTest(workflow=name, state="ready PR skipped jobs"):
                skipped = run_gate(name, run_expensive=True, selected=selected_values(name, True), changes_result="success", job_results={job: "skipped" for job in jobs})
                self.assertNotEqual(skipped.returncode, 0)
            with self.subTest(workflow=name, state="unlabelled draft"):
                draft_results = {job: "skipped" for job in jobs}
                if name == "neo-ci.yml":
                    draft_results["consumer-contract"] = "success"
                draft = run_gate(name, run_expensive=False, selected=selected_values(name, True), changes_result="success", job_results=draft_results)
                self.assertEqual(draft.returncode, 0, draft.stdout + draft.stderr)
            with self.subTest(workflow=name, state="labelled draft skipped jobs"):
                labelled = run_gate(name, run_expensive=True, selected=selected_values(name, True), changes_result="success", job_results={job: "skipped" for job in jobs})
                self.assertNotEqual(labelled.returncode, 0)
            with self.subTest(workflow=name, state="source unrelated"):
                unrelated_results = {job: "skipped" for job in jobs}
                unrelated = run_gate(name, run_expensive=True, selected=selected_values(name, False), changes_result="success", job_results=unrelated_results)
                self.assertEqual(unrelated.returncode, 0, unrelated.stdout + unrelated.stderr)
            for job in jobs:
                with self.subTest(workflow=name, state="selected job failure", job=job):
                    failed = run_gate(name, run_expensive=True, selected=selected_values(name, True), changes_result="success", job_results={job: "failure"})
                    self.assertNotEqual(failed.returncode, 0)
                    self.assertIn(f"{job} did not pass", failed.stdout + failed.stderr)
            for changes_result in ("failure", "cancelled", "skipped"):
                with self.subTest(workflow=name, changes_result=changes_result):
                    blocked = run_gate(name, run_expensive=False, selected=selected_values(name, False), changes_result=changes_result, job_results={job: "skipped" for job in jobs})
                    self.assertNotEqual(blocked.returncode, 0)
                    self.assertIn("changes-detection job did not succeed", blocked.stdout + blocked.stderr)

    def test_neo_contract_gate_requires_a_selected_consumer_run(self) -> None:
        all_skipped = {job: "skipped" for job in CI_GATES["neo-ci.yml"][1]}
        contract_only = {"TOUCHED": "false", "CONSUMER": "true", "TOOLCHAIN": "false", "PACKAGE": "false"}
        skipped = run_gate("neo-ci.yml", run_expensive=True, selected=contract_only, changes_result="success", job_results=all_skipped)
        self.assertNotEqual(skipped.returncode, 0)
        completed = run_gate(
            "neo-ci.yml",
            run_expensive=True,
            selected=contract_only,
            changes_result="success",
            job_results={**all_skipped, "consumer-contract": "success"},
        )
        self.assertEqual(completed.returncode, 0, completed.stdout + completed.stderr)

    def test_neo_gate_accepts_only_an_unselected_consumer_skip(self) -> None:
        gate = job_block(workflow("neo-ci.yml"), "neo-ci-gate")
        needs = re.search(r"(?m)^    needs: \[(.*?)\]$", gate)[1]
        self.assertIn("consumer-contract", needs)
        self.assertNotIn("cache-populate", needs)

        for run_expensive in (False, True):
            for contract in ("false", "true", ""):
                for consumer_result in ("skipped", "failure", "cancelled"):
                    with self.subTest(
                        run_expensive=run_expensive,
                        contract=contract,
                        consumer_result=consumer_result,
                    ):
                        result = run_gate(
                            "neo-ci.yml",
                            run_expensive=run_expensive,
                            selected={"TOUCHED": "false", "CONSUMER": contract, "TOOLCHAIN": "false", "PACKAGE": "false"},
                            changes_result="success",
                            job_results={
                                "rust": "skipped",
                                "ide": "skipped",
                                "nix-package": "skipped",
                                "consumer-contract": consumer_result,
                                "cache-populate": "success",
                            },
                        )
                        if contract == "false" and consumer_result == "skipped":
                            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                        else:
                            self.assertNotEqual(result.returncode, 0)
                            self.assertIn("consumer-contract did not pass", result.stdout + result.stderr)

    def test_toolchain_proof_runs_for_relevant_ready_prs_only(self) -> None:
        for event, draft, path, runs in (
            ("pull_request", False, "neo/starter/nix/toolchain.nix", True),
            ("pull_request", False, ".agents/skills/neohaskell-release/scripts/releases/installer_platform.py", True),
            ("pull_request", True, "neo/starter/nix/toolchain.nix", False),
            ("pull_request", False, "docs/guide.md", False),
            ("push", False, "neo/starter/nix/toolchain.nix", False),
        ):
            with self.subTest(event=event, draft=draft, path=path):
                result, outputs = run_change_detection(
                    "neo-ci.yml", event=event, draft=draft, action="opened",
                    label_event=False, label_present=False, changed_paths=(path,),
                    push_before="1" * 40,
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(job_runs("neo-ci.yml", "toolchain", outputs), runs)
                if runs:
                    self.assertTrue(job_runs("neo-ci.yml", "nix-package", outputs))


if __name__ == "__main__":
    unittest.main(verbosity=2)
