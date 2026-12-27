"""Verify and describe an installer platform and its signed Nix package closure."""
import argparse
import base64
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
from contextlib import closing, contextmanager, suppress
from dataclasses import dataclass
import http.client
import json
import os
from pathlib import Path
import selectors
import shutil
import signal
import socket
import subprocess
import tempfile
from threading import Event, current_thread, main_thread
import time
from urllib.parse import quote

import candidate
import product
from assemble_candidate import STARTER, TARGETS, file_identity, write_metadata


SYSTEMS = {target: system for system, target in TARGETS.items()}
CACHE_NAME = "neohaskell"
PRIMARY_CACHE = "https://neohaskell.cachix.org"
TOOLCHAIN_LINK = Path("share/neohaskell/toolchain")
METADATA_WORKERS = 16
METADATA_STAGE_TIMEOUT = 180
METADATA_COMMAND_TIMEOUT = 10
METADATA_OUTPUT_LIMIT = 256 * 1024
TRANSIENT_HTTP = {b"429", b"502", b"503", b"504"}


@dataclass(frozen=True)
class MetadataVerification:
    cache_home: str
    deadline: float
    cancelled: Event

    def remaining(self):
        if self.cancelled.is_set():
            raise InterruptedError("Signed cache verification was interrupted")
        remaining = self.deadline - time.monotonic()
        if remaining <= 0:
            raise TimeoutError("Signed cache verification exceeded its deadline")
        return remaining

    def run(self, *args):
        deadline = time.monotonic() + min(self.remaining(), METADATA_COMMAND_TIMEOUT)
        env = {**os.environ, "XDG_CACHE_HOME": self.cache_home, "LC_ALL": "C", "NO_COLOR": "1"}
        with subprocess.Popen(args, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                              env=env, start_new_session=True) as child, selectors.DefaultSelector() as streams:
            finished = False
            try:
                for name in ("stdout", "stderr"):
                    streams.register(getattr(child, name), selectors.EVENT_READ, bytearray())
                stdout, stderr = (streams.get_key(getattr(child, name)).data for name in ("stdout", "stderr"))
                while streams.get_map() or child.poll() is None:
                    remaining = min(self.remaining(), deadline - time.monotonic())
                    if remaining <= 0:
                        raise TimeoutError("Signed cache verification command timed out")
                    for stream, _ in streams.select(min(remaining, 0.1)):
                        chunk = os.read(stream.fd, 16384)
                        if len(stream.data) + len(chunk) > METADATA_OUTPUT_LIMIT:
                            raise ValueError("Signed cache verification command exceeded its output limit")
                        if chunk:
                            stream.data.extend(chunk)
                        else:
                            streams.unregister(stream.fd)
                completed = subprocess.CompletedProcess(args, child.wait(), bytes(stdout), bytes(stderr))
                finished = True
                return completed
            finally:
                if not finished:
                    with suppress(ProcessLookupError):
                        os.killpg(child.pid, signal.SIGTERM)
                    with suppress(subprocess.TimeoutExpired):
                        child.wait(timeout=0.2)
                    with suppress(ProcessLookupError):
                        os.killpg(child.pid, signal.SIGKILL)
                    child.wait()


def output(*command, **kwargs):
    return subprocess.check_output(command, text=True, **kwargs).strip()


@contextmanager
def timed_stage(name):
    started = time.monotonic()
    status = "failure"
    try:
        yield
        status = "success"
    finally:
        elapsed_ms = round((time.monotonic() - started) * 1000)
        print(f"release-stage {name} {status} {elapsed_ms}", flush=True)


def observe_versions(commands, version, revision, target, toolchain):
    arguments = []
    results = []
    versions = {}
    for name, executable in commands.items():
        argv = [name, "--version"]
        expected = name + " " + version
        if name == "neo-installer":
            expected += f" ({revision}, {target})"
        result = subprocess.run([executable, "--version"], capture_output=True, check=True)
        if result.stdout != (expected + "\n").encode() or result.stderr:
            raise ValueError(f"{name} did not report the exact release identity {expected}")
        arguments.append(argv)
        results.append({"stdout": result.stdout.decode(), "stderr": "", "status": result.returncode})
        versions[name] = version
    return {
        "argv_sha256": product.digest(candidate.canonical_json(arguments)),
        "result_sha256": product.digest(candidate.canonical_json(results)),
        "toolchain_sha256": product.digest(candidate.canonical_json(toolchain)),
        "reported_versions": versions,
    }


def path_info_args(*options):
    return ["nix", "path-info", "--json", "--json-format", "1", "--sigs", *options]


def remote_info(cache, path, verification):
    args = path_info_args("--option", "narinfo-cache-negative-ttl", "0", "--option", "substituters", "",
                          "--option", "filetransfer-retry-attempts", "1", "--store", cache, path)
    store_hash = Path(path).name.split("-", 1)[0]
    narinfo_url = f"{cache}/{store_hash}.narinfo"
    status_prefix = f"error: unable to download '{narinfo_url}': HTTP error ".encode()
    missing = f"don't know how to build these paths:\n  {path}\nerror: path '{path}' is not valid".encode()
    for attempt in (1, 2):
        try:
            result = verification.run(*args)
            if not result.returncode:
                return parsed_metadata(result.stdout, cache, path)
            error = result.stderr.strip()
            if result.returncode == 1 and not result.stdout and cache.startswith("https://"):
                if error == missing:
                    if confirm_narinfo_absence(narinfo_url, verification):
                        return None
                    raise ValueError(f"Could not confirm absent Nix metadata at {cache}: {path}")
                if error.startswith(status_prefix) and error[len(status_prefix):] in TRANSIENT_HTTP:
                    if attempt == 1:
                        verification.cancelled.wait(min(0.2, verification.remaining()))
                        continue
                    status = error[len(status_prefix):].decode()
                    raise ValueError(f"Nix metadata transport returned HTTP {status} twice at {cache}: {path}")
            if error.startswith(f"error: NAR info file '{store_hash}.narinfo' is corrupt:".encode()):
                raise ValueError(f"Invalid NAR metadata at {cache}: {path}")
            raise ValueError(f"Unclassified Nix metadata failure (exit {result.returncode}) at {cache}: {path}")
        except TimeoutError as error:
            raise TimeoutError(f"{error} at {cache}: {path}") from error


def confirm_narinfo_absence(url, verification):
    # Determinate Nix reports the same missing-path error for HTTP 403 and 404.
    result = verification.run("curl", "--disable", "--silent", "--show-error", "--proto", "=https",
                              "--max-filesize", str(METADATA_OUTPUT_LIMIT), "--output", os.devnull,
                              "--write-out", "%{http_code}", "--", url)
    return result.returncode == 0 and result.stdout == b"404"


def parsed_metadata(raw, cache, path):
    message = f"Invalid Nix metadata at {cache}: {path}"
    try:
        records = json.loads(raw, object_pairs_hook=candidate._pairs_without_duplicates,
                             parse_constant=candidate._reject_constant)
    except (RecursionError, ValueError) as error:
        raise ValueError(message) from error
    if not isinstance(records, dict) or set(records) != {path} or not isinstance(records[path], dict):
        raise ValueError(message)
    info = records[path]
    if (not isinstance(info.get("narHash"), str) or type(info.get("narSize")) is not int or info["narSize"] < 0
            or any(not isinstance(info.get(field), list) or not all(isinstance(item, str) for item in info[field])
                   for field in ("references", "signatures"))):
        raise ValueError(message)
    return info


def verify_metadata_signature(openssl, path, metadata, key, signatures, verification):
    # Nix considers content-addressed paths trusted independently of their signatures.
    converted = verification.run("nix", "hash", "convert", "--hash-algo", "sha256", "--to", "nix32", metadata["narHash"])
    converted.check_returncode()
    nar_hash = converted.stdout.decode().strip()
    references = ",".join(sorted(metadata["references"]))
    fingerprint = f"1;{path};sha256:{nar_hash};{metadata['narSize']};{references}"
    with tempfile.TemporaryDirectory() as temporary:
        directory = Path(temporary)
        key_file = directory / "key.der"
        # RFC 8410 SubjectPublicKeyInfo header for a 32-byte Ed25519 key.
        key_file.write_bytes(bytes.fromhex("302a300506032b6570032100") + base64.b64decode(
            key.split(":", 1)[1], validate=True))
        message = directory / "fingerprint"
        message.write_bytes(fingerprint.encode())
        signature_file = directory / "signature"
        for signature in signatures:
            signature_file.write_bytes(base64.b64decode(signature.split(":", 1)[1], validate=True))
            verification.run(
                openssl, "pkeyutl", "-verify", "-rawin", "-pubin", "-keyform", "DER",
                "-inkey", key_file, "-in", message, "-sigfile", signature_file,
            ).check_returncode()


def closure_row(path, metadata, primary_only, caches, openssl, verification, signature_limit):
    for entry in caches:
        cache = entry["cache"]
        if path in primary_only and cache != PRIMARY_CACHE:
            continue
        info = remote_info(cache, path, verification)
        if info is None:
            continue
        if (info["narHash"], info["narSize"], sorted(info["references"])) != (
            metadata["narHash"], metadata["narSize"], sorted(metadata["references"])
        ):
            raise ValueError(f"Remote NAR identity differs from the built output at {cache}: {path}")
        prefix = entry["key"].split(":", 1)[0] + ":"
        signatures = sorted({sig for sig in info["signatures"] if sig.startswith(prefix)})
        if not signatures:
            continue
        if len(signatures) > signature_limit:
            raise ValueError(f"Too many cache signatures at {cache}: {path}")
        verify_metadata_signature(openssl, path, metadata, entry["key"], signatures, verification)
        return {
            "store_path": path, "nar_hash": metadata["narHash"], "nar_size": metadata["narSize"],
            "references": sorted(metadata["references"]),
            "locations": [{"cache": cache, "signatures": signatures}],
        }
    raise ValueError(f"No approved signed cache serves {path}")


def closure_rows(local, roots, caches, openssl):
    rows = {}
    paths = iter(sorted(local))
    primary_only = frozenset(roots.values())
    signature_limit = candidate._registry()[1]["limits"]["max_signatures_per_location"]
    stop_workers = Event()
    termination_requested = False

    def request_termination(*_):
        nonlocal termination_requested
        termination_requested = True

    handle_signal = current_thread() is main_thread()
    if handle_signal:
        previous = signal.signal(signal.SIGTERM, request_termination)
    try:
        with tempfile.TemporaryDirectory(prefix="release-narinfo-") as cache_home:
            verification = MetadataVerification(cache_home, time.monotonic() + METADATA_STAGE_TIMEOUT, stop_workers)
            with ThreadPoolExecutor(max_workers=METADATA_WORKERS) as pool:
                pending = set()
                try:
                    while not termination_requested and len(rows) < len(local):
                        verification.remaining()
                        while (not termination_requested and len(pending) < METADATA_WORKERS
                               and (path := next(paths, None)) is not None):
                            pending.add(pool.submit(closure_row, path, local[path], primary_only, caches, openssl,
                                                    verification, signature_limit))
                        finished, pending = wait(pending, timeout=min(0.1, verification.remaining()), return_when=FIRST_COMPLETED)
                        for future in finished:
                            row = future.result()
                            rows[row["store_path"]] = row
                    verification.remaining()
                finally:
                    stop_workers.set()
                    for future in pending:
                        future.cancel()
    finally:
        if handle_signal:
            signal.signal(signal.SIGTERM, previous)
        if termination_requested:
            raise InterruptedError("Signed cache verification was interrupted")
    return [rows[path] for path in sorted(rows)]


def nar_identities(metadata):
    return {
        path: (item["narHash"], item["narSize"], sorted(item["references"]))
        for path, item in metadata.items()
    }


@contextmanager
def isolated_store_directory(workspace):
    with tempfile.TemporaryDirectory(dir=workspace, prefix="acquire-") as temporary:
        directory = Path(temporary).resolve(strict=True)
        try:
            yield directory
        finally:
            for current, _, _ in os.walk(directory, followlinks=False):
                Path(current).chmod(0o700)


def verify_clean_store(root, local, system, caches, workspace):
    with isolated_store_directory(workspace) as isolated:
        store = f"local?root={isolated / 'store'}"
        retained = isolated / "pair"
        if json.loads(output(*path_info_args("--store", store, "--all"))):
            raise ValueError("Expected an empty Nix store before acquiring " + root)
        trusted = " ".join(cache["key"] for cache in caches)
        substituters = " ".join(cache["cache"] for cache in caches)
        command = [
            "nix", "build", "--store", store, "--option", "max-jobs", "0",
            "--option", "builders", "", "--option", "require-sigs", "true",
            "--option", "trusted-public-keys", trusted, "--out-link", retained,
        ]
        started = time.monotonic()
        result = subprocess.run([
            *command, "--option", "substituters", substituters,
            "--option", "narinfo-cache-negative-ttl", "0", root,
        ])
        elapsed_ms = round((time.monotonic() - started) * 1000)
        if result.returncode:
            raise ValueError(f"Could not acquire {root} for {system} from signed caches with builders disabled")
        acquired = json.loads(output(*path_info_args("--store", store, "--recursive", root)))
        expected = nar_identities(local)
        if nar_identities(acquired) != expected or str(retained.readlink()) != root:
            raise ValueError(f"The acquired closure or registered root differs for {system}: {root}")
        subprocess.run(["nix", "store", "gc", "--store", store], check=True)
        started = time.monotonic()
        subprocess.run([*command, "--offline", "--option", "substituters", "", root], check=True)
        post_gc_ms = round((time.monotonic() - started) * 1000)
        after_gc = json.loads(output(*path_info_args("--store", store, "--recursive", root)))
        if nar_identities(after_gc) != expected:
            raise ValueError(f"Garbage collection changed the retained closure for {system}: {root}")
        return {
            "closure_paths": len(acquired),
            "installed_nar_bytes": sum(item["narSize"] for item in acquired.values()),
            "acquisition_ms": elapsed_ms,
            "post_gc_ms": post_gc_ms,
            "post_gc_download_paths": 0,
            "build_recipes": 0,
        }


def pair_closure(pair, toolchain, local, system):
    direct = local[pair]["references"]
    if [path for path in direct if Path(path).name.split("-", 1)[-1] == "neo-toolchain"] != [toolchain]:
        raise ValueError(f"The {system} pair does not directly reference the exact starter toolchain {toolchain}")
    limit = candidate._registry()[1]["limits"]["max_references_per_path"]
    for path, metadata in local.items():
        count = len(metadata["references"])
        if count > limit:
            raise ValueError(f"The {system} output {path} has {count} direct references. The installer supports at most {limit}.")
    return local


def publish_closure(roots, toolchain, system, caches, cache_environment, openssl, workspace):
    pair = roots["pair"]
    local = pair_closure(pair, toolchain, json.loads(output(*path_info_args("--recursive", pair))), system)
    if not set(roots.values()) <= local.keys():
        raise ValueError("The combined package does not include both independently built tools")
    with timed_stage("cache-push"):
        subprocess.run(["cachix", "push", CACHE_NAME, pair], check=True, env=cache_environment)
    with timed_stage("cache-metadata"):
        rows = closure_rows(local, {**roots, "toolchain": toolchain}, caches, openssl)
    with timed_stage("cache-acquisition"):
        verify_clean_store(pair, local, system, caches, workspace)
    return rows


def rehearsal_closure(roots, toolchain, system, openssl, workspace):
    pair = roots["pair"]
    local = pair_closure(pair, toolchain, json.loads(output(*path_info_args("--recursive", pair))), system)
    if not set(roots.values()) <= local.keys():
        raise ValueError("The combined package does not include both independently built tools")
    with tempfile.TemporaryDirectory(dir=workspace, prefix="rehearsal-") as temporary:
        directory = Path(temporary).resolve(strict=True)
        secret = directory / "key"
        secret.touch(mode=0o600)
        with secret.open("w") as key_file:
            subprocess.run(["nix", "key", "generate-secret", "--key-name", "rehearsal-1"],
                           stdout=key_file, check=True)
        with secret.open("r") as key_file:
            key = output("nix", "key", "convert-secret-to-public", stdin=key_file)
        cache = (directory / "cache").as_uri()
        destination = f"{cache}?compression=zstd&secret-key={quote(str(secret), safe='')}"
        with timed_stage("rehearsal-cache-copy"):
            subprocess.run(["nix", "copy", "--to", destination, pair], check=True)
        caches = [{"cache": cache, "key": key}]
        with timed_stage("cache-metadata"):
            rows = closure_rows(local, {}, caches, openssl)
        with timed_stage("cache-acquisition"):
            verify_clean_store(pair, local, system, caches, directory)
        for row in rows:
            for location in row["locations"]:
                location["cache"] = candidate.REHEARSAL_CACHE
        return rows, key


def verify_toolchain_link(pair, toolchain, system):
    if (Path(pair) / TOOLCHAIN_LINK).resolve(strict=True) != Path(toolchain):
        raise ValueError(f"The {system} pair exposes a different toolchain than the starter output {toolchain}")


def smoke_neoctl(binary, workspace, port=8080):
    address = "127.0.0.1"
    with socket.socket() as available_port:
        available_port.bind((address, port))
    with tempfile.TemporaryFile() as log:
        process = subprocess.Popen([binary], cwd=workspace, stdout=log, stderr=subprocess.STDOUT)
        try:
            deadline = time.monotonic() + 30
            while process.poll() is None and time.monotonic() < deadline:
                with closing(http.client.HTTPConnection(address, port, timeout=1)) as connection:
                    try:
                        connection.request("GET", "/health")
                        response = connection.getresponse()
                        if (response.status == 200 and json.loads(response.read(4096)).get("status") == "ok"
                                and process.poll() is None):
                            return
                    except (OSError, http.client.HTTPException, ValueError):
                        pass
                time.sleep(0.25)
            log.seek(0)
            details = log.read(4096).decode(errors="replace")
            raise ValueError(f"Packaged neoctl did not become ready on /health: {details}")
        finally:
            process.terminate()
            try:
                process.wait(timeout=3)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()


def verify_pair_members(roots):
    for name in ("neo", "neoctl"):
        if not (Path(roots["pair"]) / "bin" / name).samefile(Path(roots[name]) / "bin" / name):
            raise ValueError("Combined package selected a different binary for " + name)


def verify_platform(plan, target, out, pair, inputs, publish, openssl):
    if openssl is None:
        raise ValueError("An OpenSSL executable is required for signed closure verification")
    cache_environment = None
    if publish:
        token = os.environ.pop("CACHIX_AUTH_TOKEN", None)
        if not token:
            raise ValueError("CACHIX_AUTH_TOKEN is required to publish release closures")
        cache_environment = {**os.environ, "CACHIX_AUTH_TOKEN": token}
    system = SYSTEMS[target]
    revision, version = plan["build_revision"], plan["version"]
    if output("nix", "eval", "--raw", "--impure", "--expr", "builtins.currentSystem") != system:
        raise ValueError("Release requires a native runner for " + system)
    if plan["contract_registry_sha256"] != candidate.contract_registry_sha256():
        raise ValueError("Installer policy differs from the frozen source plan")
    pair = pair.resolve(strict=True)
    roots = {"pair": str(pair), **{
        role: str((pair / "bin" / role).resolve(strict=True).parents[1]) for role in ("neo", "neoctl")
    }}
    starter_hashes = {name: file_identity(inputs / ("neo-starter-" + name))["sha256"]
                      for name in STARTER.values()}
    toolchain = str((pair / TOOLCHAIN_LINK).resolve(strict=True))
    verify_pair_members(roots)
    verify_toolchain_link(pair, toolchain, system)
    verify_nix_toolchain = {
        "nix": output("nix", "--version"),
        "flake_lock_sha256": file_identity(Path("flake.lock"))["sha256"],
    }
    cargo_toolchain = {"cargo": output("cargo", "--version"), "rustc": output("rustc", "--version", "--verbose")}
    installer = out / f"neo-installer-{target}"
    observations = {"native-installer": observe_versions(
        {"neo-installer": installer.resolve()}, version, revision, target, cargo_toolchain)}
    native = {"native-installer": file_identity(installer)}
    if target in candidate.contract_registry_projection()["resolved"]["native_neo"]["targets"]:
        binary = out / f"neo-{target}"
        native["native-neo"] = file_identity(binary)
        observations["native-neo"] = observe_versions({"neo": binary.resolve()}, version, revision, target, verify_nix_toolchain)
        receipt = {"attempt": plan["id"], "revision": revision, "binary_hash": native["native-neo"]["sha256"]}
        write_metadata(out, f"receipt-{target}.json", {
            **receipt, "target": target, "group": "platform", "native_verified": True,
            "starter_hashes": starter_hashes,
        })
        if system == "x86_64-linux":
            write_metadata(out, "consumer.json", {**receipt, "verified": True})
    for role, root in roots.items():
        programs = ("neo", "neoctl") if role == "pair" else (role,)
        observations["nix-" + role] = observe_versions(
            {name: Path(root) / "bin" / name for name in programs}, version, revision, target, verify_nix_toolchain)
    with tempfile.TemporaryDirectory() as temporary:
        workspace = Path(temporary).resolve(strict=True)
        smoke_neoctl(pair / "bin" / "neoctl", workspace)
        if publish:
            caches = candidate.active_build_caches(
                candidate._read_worktree_file(product.ROOT, "flake.nix", 2 * 1024 * 1024),
                candidate._registry()[1],
            )
            paths = publish_closure(roots, toolchain, system, caches, cache_environment, openssl, workspace)
        else:
            paths, rehearsal_key = rehearsal_closure(roots, toolchain, system, openssl, workspace)
    report = {
        "attempt": plan["id"], "revision": revision, "version": version, "target": target,
        "system": system, "roots": roots, "paths": paths, "observations": observations,
        "native": native, "starter_hashes": starter_hashes, "toolchain": toolchain,
    }
    if not publish:
        report["rehearsal_key"] = rehearsal_key
    write_metadata(out, f"platform-{target}.json", report)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--target", choices=SYSTEMS, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--pair", type=Path, required=True)
    parser.add_argument("--inputs", type=Path, required=True)
    signing = parser.add_mutually_exclusive_group(required=True)
    signing.add_argument("--openssl", type=Path)
    signing.add_argument("--rehearsal-openssl", type=Path)
    args = parser.parse_args()
    plan = json.loads((args.inputs / "plan.json").read_bytes())
    verify_platform(plan, args.target, args.out, args.pair, args.inputs, args.openssl is not None,
                    args.openssl or args.rehearsal_openssl)
