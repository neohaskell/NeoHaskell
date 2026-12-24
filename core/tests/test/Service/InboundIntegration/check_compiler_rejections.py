#!/usr/bin/env python3
from pathlib import Path
import os
import re
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parents[5]
FIXTURES = ROOT / "core/tests/test/Service/InboundIntegration/Compile"
FLAGS = (
    "-XTemplateHaskell",
    "-XTypeFamilies",
    "-XImportQualifiedPost",
    "-XNoImplicitPrelude",
    "-XStrict",
    "-XDeriveGeneric",
    "-XDuplicateRecordFields",
    "-XDataKinds",
    "-XTypeOperators",
    "-XBlockArguments",
    "-XOverloadedStrings",
    "-package",
    "nhcore",
    "-package", "nh-foundations",
    "-package", "nh-contracts",
    "-package", "nh-th",
)
CASES = (
    ("ValidWorker.hs", None),
    ("WrongTarget.hs", r"Couldn't match type.*ExpectedEntity.*WrongEntity"),
    ("OmittedCommand.hs", r"Inbound worker emitted undeclared command Omitted"),
    ("WrongWorkerSignature.hs", r"workerImpl must have type Config -> Integration.TypedInbound Outputs"),
)


def run(command: list[str], timeout: int) -> subprocess.CompletedProcess[str]:
    return subprocess.run(command, cwd=ROOT, capture_output=True, text=True, timeout=timeout)


def main() -> int:
    if compiler_dir := os.environ.get("NH_FIXTURE_GHC"):
        compiler = [str(Path(compiler_dir) / "ghc")]
    else:
        build = run(["cabal", "build", "lib:nhcore"], 900)
        if build.returncode != 0:
            print(build.stdout + build.stderr, file=sys.stderr)
            return 1
        compiler = ["cabal", "exec", "--", "ghc"]

    with tempfile.TemporaryDirectory(prefix="inbound-worker-compile-") as temporary:
        for name, diagnostic in CASES:
            source = FIXTURES / name
            output_dir = Path(temporary) / source.stem
            output_dir.mkdir()
            command = [*compiler, "-fno-code", "-fforce-recomp", "-outputdir", str(output_dir), *FLAGS, str(source)]
            result = run(command, 180)
            output = result.stdout + result.stderr
            rejected = result.returncode == 1 and str(source) in output and "error:" in output
            matched = diagnostic is not None and re.search(diagnostic, " ".join(output.split())) is not None
            if (diagnostic is None and result.returncode != 0) or (diagnostic is not None and not (rejected and matched)):
                print(f"FAIL {name}: exit {result.returncode}", file=sys.stderr)
                print(output, file=sys.stderr)
                return 1
            print(f"PASS {name}: {'accepted' if diagnostic is None else 'rejected with expected diagnostic'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
