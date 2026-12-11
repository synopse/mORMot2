"""Issue a WAPT host's first certificate through a loopback ACME CA.

Run: python3 test_acme_first_issuance.py /path/to/waptserver [--schannel]
"""

import base64
import hashlib
import http.client
from http.server import BaseHTTPRequestHandler, HTTPServer
import json
from pathlib import Path
import socket
import ssl
import subprocess
import sys
import tempfile
from threading import Event, Thread
import time

from test_virtual_hosts import NAMES, enable_acme, openssl, prepare, request


TOKEN = "first-issuance"
HOST = NAMES[-1]


def decode_jws(value):
    return json.loads(base64.urlsafe_b64decode(value + "=" * (-len(value) % 4)))


class AcmeCA(HTTPServer):
    """Serve the ACME operations used by this one HTTP-01 order."""

    def __init__(self, root, http_port):
        super().__init__(("127.0.0.1", 0), AcmeHandler)
        self.url = f"http://127.0.0.1:{self.server_port}"
        self.root = root
        self.http_port = http_port
        self.checked = Event()
        self.issue = Event()
        self.error = None
        self.cert, self.key = root / "ca.pem", root / "ca-key.pem"
        self.leaf = root / "issued.pem"
        openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                "-subj", "/CN=Local ACME test CA", "-keyout", self.key, "-out", self.cert,
                "-addext", "basicConstraints=critical,CA:TRUE")

    def sign(self, csr):
        request_file = self.root / "order.csr"
        request_file.write_bytes(base64.urlsafe_b64decode(csr + "=" * (-len(csr) % 4)))
        extensions = self.root / "issued.ext"
        extensions.write_text(f"subjectAltName=DNS:{HOST}\nextendedKeyUsage=serverAuth\n")
        openssl("x509", "-req", "-inform", "DER", "-in", request_file, "-CA", self.cert,
                "-CAkey", self.key, "-CAcreateserial", "-days", "1",
                "-extfile", extensions, "-out", self.leaf)


class AcmeHandler(BaseHTTPRequestHandler):
    def log_message(self, fmt, *args):
        pass

    def reply(self, body=b"", status=200, location=None):
        if isinstance(body, dict):
            body = json.dumps(body).encode()
        self.send_response(status)
        self.send_header("Replay-Nonce", "loopback-test-nonce")
        self.send_header("Content-Length", str(len(body)))
        if location:
            self.send_header("Location", self.server.url + location)
        self.end_headers()
        if body:
            self.wfile.write(body)

    def do_GET(self):
        base = self.server.url
        assert self.path == "/directory"
        self.reply({"newNonce": base + "/nonce", "newAccount": base + "/account",
                    "newOrder": base + "/order"})

    def do_HEAD(self):
        assert self.path == "/nonce"
        self.reply(status=204)

    def do_POST(self):
        ca = self.server
        try:
            jws = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            if self.path == "/account":
                jwk = decode_jws(jws["protected"])["jwk"]
                canonical = json.dumps(jwk, sort_keys=True, separators=(",", ":")).encode()
                ca.thumbprint = base64.urlsafe_b64encode(
                    hashlib.sha256(canonical).digest()).rstrip(b"=")
                self.reply({"status": "valid"}, 201, "/registered")
            elif self.path == "/order":
                assert decode_jws(jws["payload"])["identifiers"] == [
                    {"type": "dns", "value": HOST}]
                self.reply({"status": "pending", "finalize": ca.url + "/finalize",
                            "authorizations": [ca.url + "/authorization"]}, 201, "/issued")
            elif self.path == "/authorization":
                self.reply({"status": "pending", "identifier": {"type": "dns", "value": HOST},
                            "challenges": [{"type": "http-01", "url": ca.url + "/challenge",
                                            "token": TOKEN}]})
            elif self.path == "/challenge":
                conn = http.client.HTTPConnection("127.0.0.1", ca.http_port, timeout=5)
                try:
                    conn.request("GET", "/.well-known/acme-challenge/" + TOKEN,
                                 headers={"Host": HOST})
                    response = conn.getresponse()
                    assert response.status == 200
                    assert response.read() == TOKEN.encode() + b"." + ca.thumbprint
                finally:
                    conn.close()
                ca.checked.set()
                assert ca.issue.wait(10), "test did not release first issuance"
                self.reply({"status": "valid"})
            elif self.path == "/finalize":
                ca.sign(decode_jws(jws["payload"])["csr"])
                self.reply({"status": "valid"})
            elif self.path == "/issued":
                self.reply({"status": "valid", "certificate": ca.url + "/certificate"})
            elif self.path == "/certificate":
                self.reply(ca.leaf.read_bytes())
            else:
                raise AssertionError(f"unexpected ACME request {self.path}")
        except Exception as exc:
            ca.error = exc
            ca.checked.set()
            self.reply({"detail": str(exc)}, 500)


def run(executable, schannel=False):
    with tempfile.TemporaryDirectory() as working:
        root = Path(working)
        with socket.socket() as https, socket.socket() as http:
            https.bind(("127.0.0.1", 0))
            http.bind(("127.0.0.1", 0))
            address, http_port = https.getsockname(), http.getsockname()[1]
        config, trust, _ = prepare(root, address[1], False, False)
        store = enable_acme(root, config, http_port, pending=True)
        with AcmeCA(root, http_port) as ca:
            settings = json.loads(config.read_text())
            settings["acme"].update({"directory-url": ca.url + "/directory",
                                     "renew-before-end-days": 30})
            config.write_text(json.dumps(settings))
            worker = Thread(target=ca.serve_forever, kwargs={"poll_interval": 0.05})
            worker.start()
            try:
                command = [executable, str(config)] + (["--schannel"] if schannel else [])
                with subprocess.Popen(command, stdin=subprocess.PIPE,
                                      text=True) as server:
                    try:
                        check_issuance(root, store, address, trust, ca, server)
                    finally:
                        ca.issue.set()
                        try:
                            server.communicate("\n", timeout=10)
                        except subprocess.TimeoutExpired:
                            server.kill()
                            server.wait()
                            raise
                    assert server.returncode == 0, server.returncode
            finally:
                ca.shutdown()
                worker.join()


def check_issuance(root, store, address, trust, ca, server):
    def connect(context, name=HOST):
        with socket.create_connection(address, timeout=5) as raw:
            return context.wrap_socket(raw, server_hostname=name)

    def load_client(ctx, prefix):
        ctx.load_cert_chain(root / (prefix + "-client.pem"),
                            root / (prefix + "-client-key.pem"))

    def client(prefix=None, verify=True):
        ctx = ssl.create_default_context(cafile=str(ca.cert))
        ctx.minimum_version = ctx.maximum_version = ssl.TLSVersion.TLSv1_2
        if not verify:
            ctx.check_hostname = False
            ctx.verify_mode = ssl.CERT_NONE
        if prefix:
            load_client(ctx, prefix)
        return ctx

    def rejected(ctx):
        try:
            with connect(ctx):
                raise AssertionError("TLS unexpectedly accepted the connection")
        except (ssl.SSLError, ConnectionResetError):
            pass

    deadline = time.monotonic() + 10
    while not ca.checked.wait(0.05):
        assert server.poll() is None, "WAPT stopped before HTTP-01"
        assert time.monotonic() < deadline, "ACME HTTP-01 callback was not reached"
    assert ca.error is None, ca.error
    assert not (store / "strict.crt.pem").exists()
    assert not (store / "strict.key.pem").exists()
    rejected(client("strict", verify=False))  # reject even with server verification disabled
    with connect(trust, NAMES[1]) as tls:
        request(tls, NAMES[1], 404)

    ca.issue.set()
    deadline = time.monotonic() + 10
    trusted_client = client("strict")
    while True:
        assert ca.error is None, ca.error
        try:
            with connect(trusted_client) as tls:
                assert tls.getpeercert(binary_form=True) == ssl.PEM_cert_to_DER_cert(
                    ca.leaf.read_text())
                request(tls, HOST, 403, "/protected")
            break
        except (ssl.SSLError, ConnectionResetError):
            if time.monotonic() >= deadline:
                raise
            time.sleep(0.05)
    assert (store / "strict.crt.pem").is_file() and (store / "strict.key.pem").is_file()
    rejected(client())  # missing client certificate
    rejected(client("agent"))  # valid for the agent host, rejected by the strict host
    load_client(trust, "agent")
    with connect(trust, NAMES[0]) as tls:
        request(tls, NAMES[0], 403, "/protected")


if __name__ == "__main__":
    if len(sys.argv) not in (2, 3) or (len(sys.argv) == 3 and sys.argv[2] != "--schannel"):
        raise SystemExit("usage: test_acme_first_issuance.py /path/to/waptserver [--schannel]")
    run(str(Path(sys.argv[1]).resolve()), schannel=len(sys.argv) == 3)
