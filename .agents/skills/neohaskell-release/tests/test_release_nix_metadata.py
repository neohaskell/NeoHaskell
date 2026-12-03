import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import os
from pathlib import Path
import shutil
import ssl
import subprocess
import sys
from tempfile import TemporaryDirectory
from threading import Thread
import unittest
from unittest.mock import patch

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts/releases"))
from engine import Repo
from installer_platform import closure_rows, output, path_info_args, pinned_openssl, verify_clean_store


STORE_HASH = "0" * 32
STORE_PATH = f"/nix/store/{STORE_HASH}-release-metadata-fixture"
NARINFO = f"""StorePath: {STORE_PATH}
URL: nar/fixture.nar
Compression: none
NarHash: sha256:{'0' * 52}
NarSize: 1
""".encode()
NIX_COMMAND = os.environ.get("NIX_CONFIG", "") + "\nextra-experimental-features = nix-command\n"


class CacheHttpHandler(BaseHTTPRequestHandler):
    def do_GET(self):
        if self.path == "/nix-cache-info":
            response = (200, b"StoreDir: /nix/store\nWantMassQuery: 0\nPriority: 30\n")
        elif self.path == self.server.narinfo_path:
            self.server.lookups += 1
            response = self.server.narinfo
            agent = self.headers.get("User-Agent", "")
            if agent.startswith("curl/") and " " not in agent:
                self.server.confirmations += 1
                response = self.server.confirmation_response or response
        else:
            response = (404, b"")
        status, body = response
        self.send_response(status)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *_):
        pass


def serve_cache(test, narinfo_path, tls=None):
    server = ThreadingHTTPServer(("127.0.0.1", 0), CacheHttpHandler)
    server.lookups = server.confirmations = 0
    server.narinfo_path = narinfo_path
    server.narinfo = (404, b"")
    server.confirmation_response = None
    test.addCleanup(server.server_close)
    if tls:
        server.socket = tls.wrap_socket(server.socket, server_side=True)
    thread = Thread(target=server.serve_forever, kwargs={"poll_interval": 0.01})
    thread.start()
    test.addCleanup(thread.join)
    test.addCleanup(server.shutdown)
    return server


def signed_cache(workspace):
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
    output("nix", "copy", "--from", store, "--to", f"{cache.as_uri()}?secret-key={secret}", root)
    local = json.loads(output(*path_info_args("--store", store, "--recursive", root)))
    return root, local, cache, public


@unittest.skipUnless(shutil.which("nix"), "Nix is required for the release metadata fixture")
class ReleaseNixMetadata(unittest.TestCase):
    def setUp(self):
        self.server = serve_cache(self, f"/{STORE_HASH}.narinfo")
        directory = TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.directory = Path(directory.name)
        self.url = f"http://127.0.0.1:{self.server.server_port}"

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


@unittest.skipUnless(all(shutil.which(tool) for tool in ("nix", "curl", "openssl")), "Nix, curl and OpenSSL are required")
class ReleaseNixHttpsMetadata(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        workspace = Path(temporary.name).resolve()
        self.openssl = Path(shutil.which("openssl")).resolve()
        key, certificate = workspace / "tls-key.pem", workspace / "tls-cert.pem"
        subprocess.run([self.openssl, "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                        "-subj", "/CN=release-metadata-fixture", "-addext", "subjectAltName=IP:127.0.0.1",
                        "-keyout", key, "-out", certificate], check=True, capture_output=True, timeout=10)
        tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        tls.minimum_version = ssl.TLSVersion.TLSv1_2
        tls.load_cert_chain(certificate, key)
        environment = patch.dict(os.environ, NIX_CONFIG=NIX_COMMAND + f"ssl-cert-file = {certificate}\n",
                                 CURL_CA_BUNDLE=str(certificate), no_proxy="127.0.0.1")
        environment.start()
        self.addCleanup(environment.stop)
        self.root, self.local, cache, public = signed_cache(workspace)
        narinfo = next(cache.glob("*.narinfo"))
        self.first = serve_cache(self, "/" + narinfo.name, tls)
        self.second = serve_cache(self, "/" + narinfo.name, tls)
        self.second.narinfo = (200, narinfo.read_bytes())
        self.caches = [{"cache": f"https://127.0.0.1:{server.server_port}", "key": public}
                       for server in (self.first, self.second)]

    def test_confirmed_https_404_reaches_a_signed_cache(self):
        rows = closure_rows(self.local, {}, self.caches, self.openssl)
        self.assertEqual([row["store_path"] for row in rows], [self.root])
        self.assertEqual(rows[0]["locations"][0]["cache"], self.caches[1]["cache"])
        self.assertEqual(self.first.confirmations, 1)
        self.assertGreater(self.first.lookups, self.first.confirmations)
        self.assertGreater(self.second.lookups, 0)

    def test_https_forbidden_contradictory_and_malformed_metadata_stop(self):
        for narinfo, confirmation, error, confirmations in (
            ((403, b""), None, "Could not confirm absent Nix metadata", 1),
            ((404, b""), (200, b"not a miss"), "Could not confirm absent Nix metadata", 1),
            ((200, b"not narinfo\n"), None, "Invalid NAR metadata", 0),
        ):
            with self.subTest(narinfo=narinfo, confirmation=confirmation):
                self.first.narinfo = narinfo
                self.first.confirmation_response = confirmation
                self.first.confirmations = self.first.lookups = self.second.lookups = 0
                with self.assertRaisesRegex(ValueError, error):
                    closure_rows(self.local, {}, self.caches, self.openssl)
                self.assertEqual(self.first.confirmations, confirmations)
                self.assertGreater(self.first.lookups, self.first.confirmations)
                self.assertEqual(self.second.lookups, 0)

    def test_nix_and_curl_require_tls_trust_to_confirm_a_miss(self):
        with patch.dict(os.environ, NIX_CONFIG=NIX_COMMAND), self.assertRaisesRegex(ValueError, "Unclassified Nix metadata"):
            closure_rows(self.local, {}, self.caches, self.openssl)
        self.assertEqual(self.first.lookups, 0)
        with patch.dict(os.environ, CURL_CA_BUNDLE="", SSL_CERT_FILE=""), self.assertRaisesRegex(
            ValueError, "Could not confirm absent Nix metadata"
        ):
            closure_rows(self.local, {}, self.caches, self.openssl)
        self.assertGreater(self.first.lookups, 0)
        self.assertEqual((self.first.confirmations, self.second.lookups), (0, 0))


@unittest.skipUnless(shutil.which("nix"), "Nix is required for the pinned OpenSSL fixture")
class PinnedOpenSSL(unittest.TestCase):
    def test_pinned_openssl_runs_the_selected_bin_output_and_keeps_it_rooted(self):
        repo = Repo()
        system = output("nix", "eval", "--raw", "--impure", "--expr", "builtins.currentSystem")
        reference = f".#legacyPackages.{system}.openssl.bin.outPath"
        with TemporaryDirectory() as temporary:
            workspace = Path(temporary)
            openssl = pinned_openssl(repo, system, workspace)
            expected = Path(output("nix", "eval", "--accept-flake-config", "--no-update-lock-file", "--raw",
                                   reference, cwd=repo.root))
            self.assertEqual(openssl, (expected / "bin" / "openssl").resolve(strict=True))
            self.assertIn(expected, [link.resolve(strict=True) for link in workspace.iterdir() if link.is_symlink()])
            self.assertTrue(output(openssl, "version", timeout=10).startswith("OpenSSL "))

    def test_pinned_openssl_propagates_nix_build_failure(self):
        with TemporaryDirectory() as temporary, self.assertRaises(subprocess.CalledProcessError):
            pinned_openssl(Repo(), "no-such-system", Path(temporary))


@unittest.skipUnless(shutil.which("nix") and shutil.which("openssl"), "Nix and OpenSSL are required")
class SignedDisposableCache(unittest.TestCase):
    def test_metadata_and_clean_acquisition_of_a_signed_file_cache(self):
        with TemporaryDirectory() as temporary, patch.dict(os.environ, NIX_CONFIG=NIX_COMMAND):
            workspace = Path(temporary).resolve()
            root, local, cache, public = signed_cache(workspace)
            caches = [{"cache": cache.as_uri(), "key": public}]
            openssl = Path(shutil.which("openssl")).resolve()
            rows = closure_rows(local, {}, caches, openssl)
            self.assertEqual([row["store_path"] for row in rows], [root])
            self.assertEqual(verify_clean_store(root, local, "fixture", caches, workspace)["closure_paths"], 1)
            next(cache.glob("*.narinfo")).unlink()
            with self.assertRaises(ValueError):
                closure_rows(local, {}, caches, openssl)


if __name__ == "__main__":
    unittest.main()
