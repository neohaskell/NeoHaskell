"""Build and verify one release's installer and signed Nix package closure."""
import base64
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
from contextlib import closing, contextmanager, suppress
from dataclasses import dataclass
import http.client
import json
import os
from pathlib import Path
import re
import selectors
import shutil
import signal
import socket
import subprocess
import tempfile
from threading import Event, current_thread, main_thread
import time

import candidate
import engine as release
from assemble_candidate import STARTER, TARGETS, file_identity, read_platform_report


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
        "argv_sha256": release.digest(candidate.canonical_json(arguments)),
        "result_sha256": release.digest(candidate.canonical_json(results)),
        "toolchain_sha256": release.digest(candidate.canonical_json(toolchain)),
        "reported_versions": versions,
    }


def freeze_starter(starter, revision):
    flake = starter / "flake.nix"
    text = re.sub(r"(?<=\?rev=)[0-9a-f]{40}", revision, flake.read_text())
    text = re.sub(
        r'(neohaskellCommit = ")[0-9a-f]{40}(";)',
        lambda m: m[1] + revision + m[2],
        text,
    )
    flake.write_text(text)
    cabal = starter / "cabal.project"
    cabal.write_text(
        re.sub(
            r"(?m)^(\s*tag:\s*)[0-9a-f]{40}",
            lambda m: m[1] + revision,
            cabal.read_text(),
        )
    )
    old_lock = json.loads((starter / "flake.lock").read_text())
    subprocess.run(
        ["nix", "flake", "lock", "--update-input", "neohaskell"],
        cwd=starter,
        check=True,
    )
    new_lock = json.loads((starter / "flake.lock").read_text())
    locked = new_lock["nodes"]["neohaskell"]["locked"]
    if locked.get("rev") != revision or not locked.get("narHash", "").startswith(
        "sha256-"
    ):
        raise ValueError(
            "Nix did not produce a content-hashed lock for the release revision"
        )
    for key, value in old_lock["nodes"].items():
        if key != "neohaskell" and new_lock["nodes"].get(key) != value:
            raise ValueError("Starter lock changed an unrelated dependency")


def seed_starter(repo, revision, out):
    state = repo.root / ".agents-state/neohaskell-release"
    state.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=state, prefix="run-") as temporary:
        work = Path(temporary) / "source"
        subprocess.run(
            ["git", "clone", "--quiet", "--no-hardlinks", str(repo.root), str(work)],
            check=True,
        )
        subprocess.run(
            ["git", "checkout", "--quiet", "--detach", revision], cwd=work, check=True
        )
        starter = work / "neo/starter"
        freeze_starter(starter, revision)
        for name in ("flake.nix", "flake.lock", "cabal.project"):
            shutil.copyfile(starter / name, out / ("neo-starter-" + name))
        env = {
            **os.environ,
            "NEOHASKELL_ROOT": str(work),
            "NEO_COMPAT_STARTER": str(starter),
            "NEO_COMPAT_CARGO": str(work / "neo/Cargo.toml"),
        }
        subprocess.run(
            [str(release.SKILL_ROOT / "scripts/neo-release"), "compat", str(out.resolve())],
            env=env,
            check=True,
        )


def build_native_neo(repo, version, target, inputs, out, name):
    out = Path(out)
    out.mkdir(parents=True, exist_ok=True)
    package = "neo"
    manifest = str(repo.root / package / "Cargo.toml")
    subprocess.run(
        [
            "cargo",
            "test",
            "--release",
            "--locked",
            "--bins",
            "--manifest-path",
            manifest,
            "--target",
            target,
        ],
        check=True,
    )
    subprocess.run(
        [
            "cargo",
            "build",
            "--release",
            "--locked",
            "--manifest-path",
            manifest,
            "--target",
            target,
        ],
        check=True,
    )
    binary = repo.root / package / "target" / target / "release" / "neo"
    subprocess.run(
        [str(release.SKILL_ROOT / "scripts/neo-release"), "inspect", str(binary), target],
        check=True,
    )
    asset = out / name
    shutil.copyfile(binary, asset)
    asset.chmod(0o755)
    output = subprocess.check_output(
        [str(asset.resolve()), "--version"], text=True
    )
    if version not in output.split():
        raise ValueError("Native binary reports the wrong version")
    for name in ("flake.nix", "flake.lock", "cabal.project"):
        shutil.copyfile(
            Path(inputs) / ("neo-starter-" + name), out / ("neo-starter-" + name)
        )
    subprocess.run(
        [str(release.SKILL_ROOT / "scripts/neo-release"), "compat", str(out.resolve())],
        check=True,
    )
    subprocess.run(
        [str(release.SKILL_ROOT / "scripts/neo-release"), "checksums", str(out)], check=True
    )
    state = repo.root / ".agents-state/neohaskell-release"
    state.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=state, prefix="run-") as temp:
        installed = Path(temp) / "neo"
        subprocess.run(
            [
                str(release.SKILL_ROOT / "scripts/neo-release"),
                "install",
                str(out),
                target,
                str(installed),
            ],
            check=True,
        )
        subprocess.run([str(installed), "--version"], check=True)
    (out / "SHA256SUMS").unlink()
    return asset


def run_consumer_contract(repo, binary, *, cabal_evidence=None):
    binary.chmod(0o755)
    env = {**os.environ, "NEO_BIN": str(binary.resolve()), "NEOHASKELL_ROOT": str(repo.root)}
    if cabal_evidence is not None:
        env["NEO_REHEARSAL_CABAL_EVIDENCE"] = str(cabal_evidence)
    subprocess.run(
        [str(release.SKILL_ROOT.parent / "neohaskell-consumer-verification/scripts/neo-consumer-contract")], env=env, check=True
    )


def build_installer(repo, revision, target, out):
    executable = "neo-installer"
    target_dir = repo.root / "neo/target"
    subprocess.run([
        "cargo", "build", "--release", "--locked", "--manifest-path", str(repo.root / "neo/Cargo.toml"),
        "--target", target, "--package", "neo-lifecycle", "--bin", executable,
    ], check=True, env={**os.environ, "NEO_SOURCE_REVISION": revision, "CARGO_TARGET_DIR": str(target_dir)})
    path = out / f"{executable}-{target}"
    shutil.copy2(target_dir / target / "release" / executable, path)
    if target.endswith("-darwin"):
        subprocess.run([
            "/usr/bin/codesign", "--force", "--sign", "-", "--timestamp=none",
            "--options", "runtime,library", "--identifier", "org.neohaskell.neo-installer", path,
        ], check=True)
        subprocess.run(["/usr/bin/codesign", "--verify", "--strict", path], check=True)
    subprocess.run([release.SKILL_ROOT / "scripts/neo-release", "inspect", path, target], check=True)
    return path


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


def package_closure(roots, toolchain, system):
    pair = roots["pair"]
    local = pair_closure(pair, toolchain, json.loads(output(*path_info_args("--recursive", pair))), system)
    if not set(roots.values()) <= local.keys():
        raise ValueError("The combined package does not include both independently built tools")
    return local


def publish_closure(roots, toolchain, system, version, caches, cache_environment, openssl):
    local = package_closure(roots, toolchain, system)
    pair = roots["pair"]
    with timed_stage("cache-push"):
        subprocess.run(["cachix", "push", CACHE_NAME, pair], check=True, env=cache_environment)
    with timed_stage("cache-metadata"):
        rows = closure_rows(local, {**roots, "toolchain": toolchain}, caches, openssl)
    with timed_stage("cache-pin"):
        subprocess.run(["cachix", "pin", CACHE_NAME, f"neo-{version}-{system}", pair, "--keep-forever"], check=True, env=cache_environment)
    return rows


def build_output(repo, reference, link):
    subprocess.run([
        "nix", "build", "--accept-flake-config", "--no-update-lock-file", "--out-link", link, reference,
    ], cwd=repo.root, check=True)
    return str(link.resolve(strict=True))


def toolchain_output(repo, system, workspace):
    return build_output(repo, f"./neo/starter#packages.{system}.neo-toolchain", workspace / "neo-toolchain")


def pinned_openssl(repo, system, workspace):
    openssl_output = output(
        "nix", "build", "--accept-flake-config", "--no-update-lock-file",
        "--out-link", workspace / "openssl", "--print-out-paths",
        f".#legacyPackages.{system}.openssl.bin", cwd=repo.root,
    )
    return (Path(openssl_output) / "bin" / "openssl").resolve(strict=True)


def verify_toolchain_link(pair, toolchain, system):
    if (Path(pair) / TOOLCHAIN_LINK).resolve(strict=True) != Path(toolchain):
        raise ValueError(f"The {system} pair exposes a different toolchain than the starter output {toolchain}")


def smoke_toolchain(repo, pair, toolchain, *, release_smoke=False, cabal_evidence=None):
    smoke = release.SKILL_ROOT.parent / "neohaskell-consumer-verification/scripts/neo-toolchain-smoke"
    mode = ["--release"] if release_smoke else []
    env = None if cabal_evidence is None else {**os.environ, "NEO_REHEARSAL_CABAL_EVIDENCE": str(cabal_evidence)}
    subprocess.run([smoke, *mode, "--toolchain", toolchain, "--neo", Path(pair) / "bin" / "neo"], cwd=repo.root, check=True, env=env)


def rehearse_toolchain(repo, system, out):
    if output("nix", "eval", "--raw", "--impure", "--expr", "builtins.currentSystem") != system:
        raise ValueError("Toolchain rehearsal requires a native runner for " + system)
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as temporary:
        workspace = Path(temporary)
        toolchain = toolchain_output(repo, system, workspace)
        pair = build_output(repo, f".#packages.{system}.neo-pair", workspace / "neo-pair")
        verify_toolchain_link(pair, toolchain, system)
        local = pair_closure(pair, toolchain, json.loads(output(*path_info_args("--recursive", pair))), system)
        secret = workspace / "cache-key"
        secret.touch(mode=0o600)
        with secret.open("w") as stream:
            subprocess.run(["nix", "key", "generate-secret", "--key-name", "neo-test"], stdout=stream, check=True)
        with secret.open() as stream:
            public = output("nix", "key", "convert-secret-to-public", stdin=stream)
        cache = (workspace / "cache").as_uri()
        caches = [{"cache": cache, "key": public}]
        subprocess.run(["nix", "copy", "--to", f"{cache}?secret-key={secret}&compression=zstd", pair], check=True)
        openssl = pinned_openssl(repo, system, workspace)
        with timed_stage("cache-metadata"):
            rows = closure_rows(local, {}, caches, openssl)
        acquisition = verify_clean_store(pair, local, system, caches, workspace)
        archives = json.loads(output(*path_info_args("--store", cache, "--recursive", pair)))
        acquisition["verified_signed_metadata_paths"] = len(rows)
        acquisition["compressed_nar_bytes"] = sum(entry["downloadSize"] for entry in archives.values())
        smoke_toolchain(repo, pair, toolchain)
    report = {"system": system, "pair": pair, "toolchain": toolchain, "acquisition": acquisition}
    (out / f"toolchain-{system}.json").write_bytes(candidate.canonical_json(report))


def build(repo, plan, revision, target, inputs, out, native_neo=None):
    cache_environment = os.environ.copy()
    token = os.environ.pop("CACHIX_AUTH_TOKEN", None)
    if not token:
        raise ValueError("CACHIX_AUTH_TOKEN is required to publish and pin the release packages")
    try:
        _build(repo, plan, revision, target, inputs, out, native_neo, cache_environment)
    finally:
        os.environ["CACHIX_AUTH_TOKEN"] = token


def check_platform_inputs(repo, plan, system, inputs):
    if output("nix", "eval", "--raw", "--impure", "--expr", "builtins.currentSystem") != system:
        raise ValueError("This release requires a native runner for " + system)
    if plan.get("contract_registry_sha256") != candidate.contract_registry_sha256():
        raise ValueError("Installer policy differs from the frozen release plan")
    starter = repo.root / "neo/starter"
    starter_hashes = {}
    for name in STARTER.values():
        data = (starter / name).read_bytes()
        if data != (inputs / ("neo-starter-" + name)).read_bytes():
            raise ValueError("Build checkout differs from the frozen starter input " + name)
        starter_hashes[name] = release.digest(data)
    return starter_hashes


def smoke_built_platform(repo, plan, revision, target, inputs, report_dir):
    system = SYSTEMS[target]
    starter_hashes = check_platform_inputs(repo, plan, system, inputs)
    registry = candidate._registry()[1]
    report, paths = read_platform_report(report_dir, plan, revision, system, starter_hashes, registry)
    roots = report["roots"]
    pair, toolchain = roots["pair"], report["toolchain"]
    caches = registry["trusted_cache_keys"]
    with tempfile.TemporaryDirectory() as temporary:
        retained = Path(temporary) / "neo-pair"
        subprocess.run([
            "nix", "build", "--option", "max-jobs", "0", "--option", "builders", "",
            "--option", "require-sigs", "true", "--option", "narinfo-cache-negative-ttl", "0",
            "--option", "trusted-public-keys", " ".join(entry["key"] for entry in caches),
            "--option", "substituters", " ".join(entry["cache"] for entry in caches),
            "--out-link", retained, pair,
        ], check=True)
        if str(retained.resolve(strict=True)) != pair:
            raise ValueError("Acquired a different package pair for " + system)
        local = json.loads(output(*path_info_args("--recursive", pair)))
        expected = {path: (row["nar_hash"], row["nar_size"], sorted(row["references"])) for path, row in paths.items()}
        if nar_identities(local) != expected:
            raise ValueError("Acquired closure differs from the native build report for " + system)
        smoke_package(repo, roots, toolchain, plan["version"], revision, target, Path(temporary))


def smoke_package(repo, roots, toolchain, version, revision, target, workspace, *, cabal_evidence=None):
    pair = roots["pair"]
    verify_toolchain_link(pair, toolchain, SYSTEMS[target])
    verify_pair_members(roots)
    observe_versions({name: Path(pair) / "bin" / name for name in ("neo", "neoctl")},
                     version, revision, target, {})
    smoke_neoctl(Path(pair) / "bin" / "neoctl", workspace)
    smoke_toolchain(repo, pair, toolchain, release_smoke=True, cabal_evidence=cabal_evidence)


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


@dataclass(frozen=True)
class BuiltPlatform:
    roots: dict[str, str]
    toolchain: str
    openssl: Path
    workspace: Path
    native: dict
    observations: dict


@contextmanager
def build_platform(repo, revision, version, target, out, native_neo):
    system = SYSTEMS[target]
    rust_toolchain = {"cargo": output("cargo", "--version"), "rustc": output("rustc", "--version", "--verbose")}
    nix_toolchain = {"nix": output("nix", "--version"), "flake_lock_sha256": file_identity(repo.root / "flake.lock")["sha256"]}
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as temporary:
        workspace = Path(temporary)
        with timed_stage("openssl"):
            openssl = pinned_openssl(repo, system, workspace)
        with timed_stage("native-installer"):
            installer = build_installer(repo, revision, target, out)
        observations = {
            "native-installer": observe_versions(
                {"neo-installer": installer.resolve()}, version, revision, target, rust_toolchain
            ),
        }
        native = {"native-installer": file_identity(installer)}
        if native_neo:
            archive = Path(native_neo)
            if archive.name != f"neo-{target}":
                raise ValueError("Unexpected native neo release asset name")
            binary = workspace / archive.name
            shutil.copyfile(archive, binary)
            binary.chmod(0o755)
            native["native-neo"] = file_identity(binary)
            observations["native-neo"] = observe_versions({"neo": binary}, version, revision, target, rust_toolchain)
        roots = {}
        with timed_stage("starter-toolchain"):
            toolchain = toolchain_output(repo, system, workspace)
        for role, attribute in (("pair", "neo-pair"), ("neo", "neo"), ("neoctl", "neoctl")):
            with timed_stage(f"nix-{role}"):
                roots[role] = build_output(repo, f".#packages.{system}.{attribute}", workspace / role)
            root = Path(roots[role])
            programs = ("neo", "neoctl") if role == "pair" else (role,)
            observations["nix-" + role] = observe_versions(
                {name: root / "bin" / name for name in programs}, version, revision, target, nix_toolchain
            )
        verify_pair_members(roots)
        verify_toolchain_link(roots["pair"], toolchain, system)
        yield BuiltPlatform(roots, toolchain, openssl, workspace, native, observations)


def _build(repo, plan, revision, target, inputs, out, native_neo, cache_environment):
    system = SYSTEMS[target]
    if bool(native_neo) != (target in release.targets_for(plan)):
        raise ValueError("A downloaded native neo is required exactly on the release's standalone CLI targets")
    starter_hashes = check_platform_inputs(repo, plan, system, inputs)
    caches = candidate._registry()[1]["trusted_cache_keys"]
    with build_platform(repo, revision, plan["version"], target, out, native_neo) as built:
        paths = publish_closure(built.roots, built.toolchain, system, plan["version"], caches, cache_environment, built.openssl)
    report = {
        "attempt": plan["id"], "revision": revision, "version": plan["version"], "target": target,
        "system": system, "roots": built.roots, "paths": paths, "observations": built.observations,
        "native": built.native, "starter_hashes": starter_hashes,
        "toolchain": built.toolchain,
    }
    (out / f"platform-{target}.json").write_bytes(candidate.canonical_json(report))
