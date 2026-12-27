#!/usr/bin/env python3
"""Verify the starter model through Web with PostgreSQL and CLI with in-memory storage."""

import argparse
import contextlib
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import tempfile
import time
from urllib.error import URLError
from urllib.request import ProxyHandler, build_opener
import uuid


ROOT = Path(__file__).resolve().parents[2]
STARTER = ROOT / "neo/starter"
PROJECT = ROOT / "cabal.project.counter-runtime"
TARGET = "exe:counter-runtime"
POSTGRES = ["-h", "127.0.0.1", "-p", "5432", "-U", "neohaskell"]
HTTP = build_opener(ProxyHandler({}))


def build_fixture(options):
    cabal_options = ["--offline", f"--project-file={ROOT / options.project_file}",
                     f"--builddir={ROOT / options.builddir}", TARGET]
    subprocess.run(["cabal", "build", *cabal_options], cwd=ROOT, check=True)
    binary = subprocess.check_output(["cabal", "list-bin", *cabal_options], cwd=ROOT, text=True)
    return Path(binary.strip())


def expect(condition, message):
    if not condition:
        raise AssertionError(message)


def wait_until(description, predicate):
    deadline = time.monotonic() + 30
    delay = 0.1
    while True:
        value = predicate()
        if value is not None:
            return value
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise TimeoutError(description)
        time.sleep(min(delay, remaining))
        delay *= 2


def get_json(url):
    try:
        with HTTP.open(url, timeout=1) as response:
            return json.load(response)
    except (TimeoutError, URLError):
        return None


@contextlib.contextmanager
def web_process(binary, work, database):
    with socket.socket() as socket_check:
        socket_check.bind(("127.0.0.1", 0))
        port = socket_check.getsockname()[1]
    url = f"http://127.0.0.1:{port}"
    env = dict(os.environ, NEO_COUNTER_RUNTIME="web", NEO_COUNTER_DATABASE=database,
               NEO_COUNTER_WEB_PORT=str(port))
    log = work / "counter-web.log"
    with log.open("w") as output, subprocess.Popen(
        [binary], cwd=work, env=env, stdout=output, stderr=subprocess.STDOUT,
    ) as process:
        def healthy():
            expect(process.poll() is None, f"Web exited with status {process.returncode}")
            listeners = subprocess.run(
                ["lsof", "-nP", "-a", "-p", str(process.pid), f"-iTCP:{port}", "-sTCP:LISTEN", "-t"],
                capture_output=True, text=True, timeout=5,
            )
            if str(process.pid) in listeners.stdout.split() and get_json(f"{url}/health") == {"status": "ok"}:
                return True
            return None

        try:
            wait_until("Expected the owned Counter process to serve GET /health", healthy)
            yield url
        except BaseException:
            print(log.read_text(), flush=True)
            raise
        finally:
            if process.poll() is None:
                process.terminate()
                try:
                    process.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.wait()


def verify_web(binary, work, postgres_env):
    database = f"nh_counter_runtime_{uuid.uuid4().hex[:12]}"
    subprocess.run(["createdb", *POSTGRES, database], env=postgres_env, check=True, timeout=15)
    try:
        with web_process(binary, work, database) as url:
            scenario = (STARTER / "tests/scenarios/counter-flow.hurl").read_text()
            hurl_file = work / "counter-flow.hurl"
            hurl_file.write_text(scenario.replace("http://localhost:8080", url))
            hurl_env = dict(os.environ, NO_PROXY="127.0.0.1", no_proxy="127.0.0.1")
            subprocess.run(
                ["hurl", "--test", hurl_file], env=hurl_env, check=True, timeout=30,
            )
            view = get_json(f"{url}/queries/counter-view")
            matches = [item for item in view["items"] if item["label"] == "downloads"]
            expect(len(matches) == 1, f"Expected exactly one accepted counter, got {matches!r}")
            counter = matches[0]
            expect(counter["value"] == 1, f"Expected counter value 1, got {counter!r}")
        with web_process(binary, work, database) as url:
            recovered = wait_until(
                "Expected the counter to be rebuilt after restarting Web with PostgreSQL",
                lambda: get_json(f"{url}/queries/counter-view/{counter['counterId']}"),
            )
            expect(recovered == counter, f"Expected {counter!r} after restart, got {recovered!r}")
        print("Web accepted valid commands, rejected an empty label, and replayed the same counter after restart.")
    finally:
        subprocess.run(["dropdb", *POSTGRES, database], env=postgres_env, check=True, timeout=15)


def verify_cli(binary, work):
    def command(*args):
        env = dict(os.environ, NEO_COUNTER_RUNTIME="cli", LOG_LEVEL="Error")
        result = subprocess.run([binary, "counter", *args], cwd=work, env=env,
                                capture_output=True, text=True, timeout=15)
        expect(result.returncode == 0,
               f"CLI {args!r} exited {result.returncode}. stdout: {result.stdout!r}. stderr: {result.stderr!r}")
        try:
            return json.loads(result.stdout)
        except ValueError as problem:
            raise AssertionError(f"Expected CLI JSON, got {result.stdout!r}. stderr: {result.stderr!r}") from problem

    created = command("create-counter", "--label", "downloads")
    expect(created.get("tag") == "Accepted", f"CLI rejected a counter with a label: {created!r}")
    counter_id = str(uuid.UUID(created["entityId"]))
    rejected = command("create-counter", "--label", "")
    expect(rejected == {"tag": "Rejected", "reason": "Label cannot be empty"}, f"Unexpected response: {rejected!r}")
    fresh = command("increment-counter", "--entity-id", counter_id, "--amount", "1")
    expect(fresh == {"tag": "Rejected", "reason": "Counter not found"}, f"Unexpected response: {fresh!r}")
    print("CLI emitted Accepted and Rejected JSON, and the next invocation started with fresh in-memory state.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--project-file", default=PROJECT)
    parser.add_argument("--builddir", default=os.environ.get("TESTBED_CABAL_BUILDDIR", "dist-newstyle"))
    options = parser.parse_args()
    commands = ["createdb", "dropdb", "hurl", "lsof"]
    binary = None
    if "COUNTER_RUNTIME_BIN" in os.environ:
        binary_path = os.environ["COUNTER_RUNTIME_BIN"]
        binary = Path(binary_path).absolute()
        if not binary.is_file() or not os.access(binary, os.X_OK):
            parser.error(f"COUNTER_RUNTIME_BIN must point to an executable file. Current value is {binary_path!r}.")
    else:
        commands.insert(0, "cabal")
    missing = [command for command in commands if not shutil.which(command)]
    expect(not missing, f"Missing required tools: {', '.join(missing)}")
    postgres_env = dict(os.environ, PGPASSWORD="neohaskell", PGCONNECT_TIMEOUT="5")
    postgres_env.pop("PGOPTIONS", None)
    with tempfile.TemporaryDirectory(prefix="counter-runtime-") as directory:
        work = Path(directory)
        if binary is None:
            binary = build_fixture(options)
        subprocess.run([binary], cwd=work, env=dict(os.environ, NEO_COUNTER_RUNTIME="model"),
                       check=True, timeout=15)
        verify_web(binary, work, postgres_env)
        verify_cli(binary, work)


if __name__ == "__main__":
    main()
