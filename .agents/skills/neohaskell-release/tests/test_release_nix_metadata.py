import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import os
from pathlib import Path
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory
from threading import Thread
import unittest
from unittest.mock import patch

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts/releases"))
from installer_platform import closure_rows, output, path_info_args, verify_clean_store


STORE_HASH = "0" * 32
STORE_PATH = f"/nix/store/{STORE_HASH}-release-metadata-fixture"
NARINFO = f"""StorePath: {STORE_PATH}
URL: nar/fixture.nar
Compression: none
NarHash: sha256:{'0' * 52}
NarSize: 1
""".encode()


class CacheHttpHandler(BaseHTTPRequestHandler):
    def do_GET(self):
        if self.path == "/nix-cache-info":
            response = (200, b"StoreDir: /nix/store\nWantMassQuery: 0\nPriority: 30\n")
        elif self.path == f"/{STORE_HASH}.narinfo":
            self.server.lookups += 1
            response = self.server.narinfo
        else:
            response = (404, b"")
        status, body = response
        self.send_response(status)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *_):
        pass


@unittest.skipUnless(shutil.which("nix"), "Nix is required for the release metadata fixture")
class ReleaseNixMetadata(unittest.TestCase):
    def setUp(self):
        server = self.server = ThreadingHTTPServer(("127.0.0.1", 0), CacheHttpHandler)
        server.lookups = 0
        server.narinfo = (404, b"")
        thread = Thread(target=server.serve_forever, kwargs={"poll_interval": 0.01})
        thread.start()
        self.addCleanup(thread.join)
        self.addCleanup(server.server_close)
        self.addCleanup(server.shutdown)
        directory = TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.directory = Path(directory.name)
        self.url = f"http://127.0.0.1:{server.server_port}"

    def query(self, cache):
        return subprocess.run([
            "nix", "--extra-experimental-features", "nix-command", "path-info", "--json", "--json-format", "1", "--sigs",
            "--option", "narinfo-cache-negative-ttl", "0", "--option", "substituters", "",
            "--option", "filetransfer-retry-attempts", "1", "--store", self.url, STORE_PATH,
        ], env={**os.environ, "XDG_CACHE_HOME": str(cache), "LC_ALL": "C", "NO_COLOR": "1"},
            capture_output=True, text=True, timeout=10)

    def test_path_info_reports_metadata_and_transport_outcomes(self):
        version = subprocess.check_output(["nix", "--version"], text=True).strip()
        for label, status, body in (("present", 200, NARINFO), ("not-found", 404, b""), ("forbidden", 403, b""),
                                    ("rate-limited", 429, b""), ("bad-gateway", 502, b""), ("unavailable", 503, b""),
                                    ("gateway-timeout", 504, b""), ("invalid-narinfo", 200, b"not narinfo\n")):
            with self.subTest(label=label):
                self.server.narinfo = (status, body)
                result = self.query(self.directory / label)
                print(json.dumps({"version": version, "case": label, "exit": result.returncode,
                                  "stdout": result.stdout, "stderr": result.stderr}), flush=True)
                if status == 200 and label == "present":
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertIn(STORE_PATH, json.loads(result.stdout))
                else:
                    self.assertEqual(result.returncode, 1, result.stderr)
                    self.assertEqual(result.stdout, "")
                    if status in (403, 404):
                        self.assertEqual(result.stderr.splitlines(), ["don't know how to build these paths:",
                                                                     f"  {STORE_PATH}",
                                                                     f"error: path '{STORE_PATH}' is not valid"])
                    elif status in (429, 502, 503, 504):
                        self.assertEqual(result.stderr.strip(),
                                         f"error: unable to download '{self.url}/{STORE_HASH}.narinfo': HTTP error {status}")
                    else:
                        self.assertIn("is corrupt", result.stderr)

    def test_a_fresh_client_metadata_cache_does_not_reuse_an_old_positive(self):
        self.server.narinfo = (200, NARINFO)
        reused = self.directory / "reused"
        self.assertEqual(self.query(reused).returncode, 0)
        self.server.narinfo = (404, b"")
        before = self.server.lookups
        self.assertEqual(self.query(reused).returncode, 0)
        self.assertEqual(self.server.lookups, before)
        self.assertNotEqual(self.query(self.directory / "fresh").returncode, 0)
        self.assertGreater(self.server.lookups, before)


@unittest.skipUnless(shutil.which("nix") and shutil.which("openssl"), "Nix and OpenSSL are required")
class SignedDisposableCache(unittest.TestCase):
    def test_metadata_and_clean_acquisition_of_a_signed_file_cache(self):
        with TemporaryDirectory() as temporary, patch.dict(os.environ, NIX_CONFIG=(
            os.environ.get("NIX_CONFIG", "") + "\nextra-experimental-features = nix-command\n"
        )):
            workspace = Path(temporary).resolve()
            store = f"local?root={workspace / 'source'}"
            fixture = workspace / "fixture"
            fixture.write_text("Release metadata and acquisition fixture.\n")
            root = output("nix", "store", "add", "--store", store, fixture)
            secret = workspace / "key"
            secret.touch(mode=0o600)
            secret.write_text(output("nix", "key", "generate-secret", "--key-name", "release-fixture") + "\n")
            with secret.open() as stream:
                public = output("nix", "key", "convert-secret-to-public", stdin=stream)
            cache = workspace / "cache"
            caches = [{"cache": cache.as_uri(), "key": public}]
            output("nix", "copy", "--from", store, "--to", f"{cache.as_uri()}?secret-key={secret}", root)
            local = json.loads(output(*path_info_args("--store", store, "--recursive", root)))
            openssl = str(Path(shutil.which("openssl")).resolve())
            rows = closure_rows(local, {}, caches, openssl)
            self.assertEqual([row["store_path"] for row in rows], [root])
            self.assertEqual(verify_clean_store(root, local, "fixture", caches, workspace)["closure_paths"], 1)
            next(cache.glob("*.narinfo")).unlink()
            with self.assertRaises(ValueError):
                closure_rows(local, {}, caches, openssl)


if __name__ == "__main__":
    unittest.main()
