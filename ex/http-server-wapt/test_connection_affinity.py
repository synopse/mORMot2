"""Wire regression: one dedicated HTTP/1.1 origin per WAPT TLS connection.

Run: python3 test_connection_affinity.py ./waptserver [--schannel] [--tls13]
Requires Python 3.8+ and the OpenSSL CLI, like test_virtual_hosts.py.
"""
import argparse
import gzip
import http.client
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import socket
import ssl
import subprocess
import tempfile
from threading import Lock, Thread
import time
import zlib


RANGE_BODY = b"0123456789abcdef" * (9 * 65536)  # 9 MiB, beyond the buffered limit
ENCODED_RESPONSE = gzip.compress(b"encoded response", mtime=0)


class Origin(ThreadingHTTPServer):
    daemon_threads = True

    def __init__(self):
        super().__init__(("127.0.0.1", 0), Handler)
        self.lock = Lock()
        self.accepted = 0
        self.active = {}

    def get_request(self):
        sock, addr = super().get_request()
        with self.lock:
            self.accepted += 1
            self.active[sock] = self.accepted
        return sock, addr

    def close_request(self, sock):
        with self.lock:
            self.active.pop(sock, None)
        super().close_request(sock)

    def session(self, sock):
        with self.lock:
            return self.active[sock]

    def disconnect(self, session):
        with self.lock:
            sock = next(s for s, n in self.active.items() if n == session)
            sock.shutdown(socket.SHUT_RDWR)

    def active_count(self):
        with self.lock:
            return len(self.active)

    @property
    def url(self):
        return "http://127.0.0.1:" + str(self.server_port)


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def setup(self):
        super().setup()
        self.session = self.server.session(self.request)
        self.requests = 0

    def log_message(self, *args):
        pass

    def reply(self, body=b""):
        self.requests += 1
        status = 401 if self.path == "/challenge" else 200
        if self.path in ("/fixed-range", "/chunked-range"):
            status = 206
            body = RANGE_BODY if self.path == "/chunked-range" else RANGE_BODY[:16]
        if self.path == "/encoded-response":
            body = ENCODED_RESPONSE
        self.send_response(status)
        self.send_header("X-Origin-Session", str(self.session))
        self.send_header("X-Origin-Requests", str(self.requests))
        encoding = self.headers.get("Content-Encoding")
        if encoding is not None:
            self.send_header("X-Origin-Content-Encoding", encoding)
        if self.path == "/encoded-response":
            self.send_header("Content-Encoding", "gzip")
        if status == 206:
            self.send_header("Content-Range", f"bytes 100-{99 + len(body)}/{100 + len(body)}")
            self.send_header("Accept-Ranges", "bytes")
        if status == 401:
            self.send_header("WWW-Authenticate", "NTLM")
        if self.path == "/extension":
            self.send_header("Connection", "close-notify")
        if self.path == "/close":
            # Close need not be the first Connection token.
            self.send_header("Connection", "keep-alive, close")
            self.close_connection = True
        if self.path == "/chunked-response":
            self.send_header("Transfer-Encoding", "chunked")
            self.end_headers()
            self.wfile.write(b"3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n")
        elif self.path == "/chunked-range":
            self.send_header("Transfer-Encoding", "chunked")
            self.end_headers()
            for i in range(0, len(body), 65536):
                chunk = body[i:i + 65536]
                self.wfile.write(f"{len(chunk):x}\r\n".encode() + chunk + b"\r\n")
            self.wfile.write(b"0\r\n\r\n")
        else:
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            if self.command != "HEAD":
                self.wfile.write(body)

    def do_GET(self):
        self.reply(b"ok")

    def do_HEAD(self):
        self.reply(b"ok")

    def do_POST(self):
        if self.headers.get("Transfer-Encoding", "").lower() == "chunked":
            body = bytearray()
            while True:
                line = self.rfile.readline()
                if not line:
                    return  # the proxy rejected/truncated the upload
                size = int(line.split(b";", 1)[0], 16)
                if not size:
                    while self.rfile.readline() not in (b"\r\n", b""):
                        pass
                    break
                data = self.rfile.read(size)
                if len(data) != size or self.rfile.read(2) != b"\r\n":
                    return
                body.extend(data)
            self.reply(body)
        else:
            self.reply(self.rfile.read(int(self.headers.get("Content-Length", "0"))))


def wait_for(test, description, timeout=6):
    end = time.monotonic() + timeout
    while time.monotonic() < end:
        if test():
            return
        time.sleep(0.02)
    raise AssertionError(description)


def openssl(*args):
    subprocess.run(["openssl", *map(str, args)], check=True,
                   stdout=subprocess.PIPE, stderr=subprocess.PIPE)


def run(executable, schannel=False, tls13=False):
    origin, other = Origin(), Origin()
    threads = [Thread(target=o.serve_forever, daemon=True) for o in (origin, other)]
    for t in threads:
        t.start()
    try:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            cert, key = root / "server.pem", root / "server-key.pem"
            openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                    "-subj", "/CN=localhost", "-addext", "subjectAltName=DNS:localhost",
                    "-addext", "extendedKeyUsage=serverAuth", "-keyout", key, "-out", cert)
            host = {"names": ["localhost"], "routes-file": "routes.json"}
            flags = ["--schannel"] if schannel else []
            if schannel:
                pfx = root / "server.pfx"
                openssl("pkcs12", "-export", "-inkey", key, "-in", cert, "-out", pfx,
                        "-keypbe", "PBE-SHA1-3DES", "-certpbe", "PBE-SHA1-3DES",
                        "-macalg", "sha1", "-passout", "pass:affinity-test")
                host.update({"certificate-file": pfx.name,
                             "private-key-password": "affinity-test"})
            else:
                host.update({"certificate-file": cert.name, "private-key-file": key.name})
            with socket.socket() as reserve:
                reserve.bind(("127.0.0.1", 0))
                port = reserve.getsockname()[1]
            config = root / "server.json"
            config.write_text(json.dumps({"server": {"port": f"127.0.0.1:{port}",
                                                       "thread-count": 4}, "hosts": [host]}))
            def route(path, source, **extra):
                return dict({"path": path, "source": source, "reverse-proxy": True,
                             "require-client-certificate": False,
                             "methods": ["get", "head", "post"]}, **extra)
            static = root / "static"
            static.mkdir()
            (static / "local.txt").write_bytes(b"local")
            (root / "routes.json").write_text(json.dumps([
                {"path": "/local/*", "strip-prefix": "/local", "source": str(static),
                 "require-client-certificate": False},
                route("/plain/*", origin.url),  # default: per-request routing
                route("/plain-other/*", other.url),
                route("/other/*", other.url, **{"connection-affinity": True}),
                route("/limited/*", origin.url, **{"max-request-bytes": 4,
                                                   "connection-affinity": True}),
                route("/*", origin.url, **{"connection-affinity": True,
                                         "allow-range": True}),
            ]))
            ctx = ssl.create_default_context(cafile=str(cert))
            version = ssl.TLSVersion.TLSv1_3 if tls13 else ssl.TLSVersion.TLSv1_2
            ctx.minimum_version = ctx.maximum_version = version
            executable = str(Path(executable).resolve())
            subprocess.run([executable, "--check", str(config), *flags], cwd=root, check=True)
            with (root / "process.log").open("w+b") as log:
                proc = subprocess.Popen([executable, str(config), *flags], cwd=root,
                                        stdin=subprocess.PIPE, stdout=log, stderr=log)
                try:
                    def connect():
                        raw = socket.create_connection(("127.0.0.1", port), timeout=5)
                        try:
                            return ctx.wrap_socket(raw, server_hostname="localhost")
                        except BaseException:
                            raw.close()
                            raise
                    def ready():
                        if proc.poll() is not None:
                            raise RuntimeError("WAPT exited during startup")
                        try:
                            connect().close()
                            return True
                        except OSError:
                            return False
                    wait_for(ready, "WAPT did not start", 12)

                    def request(sock, path="/get", method="GET", headers=b"", body=b"",
                                status=200, expected_headers=None):
                        sock.sendall(f"{method} {path} HTTP/1.1\r\nHost: localhost\r\n".encode()
                                     + headers + b"\r\n" + body)
                        response = http.client.HTTPResponse(sock, method=method)
                        response.begin()
                        content = response.read()
                        assert response.status == status, (path, response.status, status, content[:256])
                        for name, value in (expected_headers or {}).items():
                            assert response.getheader(name) == value, (path, name, response.getheader(name), value)
                        return (int(response.getheader("X-Origin-Session", "0")),
                                response.getheader("Connection", "").lower(), content)

                    def closed(sock):
                        try:
                            assert sock.recv(1) == b"", "frontend remained open"
                        except (ConnectionResetError, ssl.SSLEOFError):
                            pass

                    with connect() as a:
                        first, _, _ = request(a)
                        for _ in range(99):
                            assert request(a)[0] == first
                        assert origin.accepted == 1, origin.accepted
                        assert request(a, "/local/local.txt")[::2] == (0, b"local")
                        assert request(a, "/challenge", status=401)[0] == first
                        assert request(a, "/extension") == (first, "", b"ok")
                        assert request(a, method="HEAD")[0] == first
                        assert request(a, "/chunked-response") == (first, "", b"abcde")
                        assert request(a, method="POST", headers=b"Content-Length: 3\r\n",
                                       body=b"abc")[::2] == (first, b"abc")
                        assert request(a, method="POST", headers=b"Transfer-Encoding: chunked\r\n",
                                       body=b"2\r\nab\r\n3\r\ncde\r\n0\r\n\r\n")[::2] == (first, b"abcde")
                        # Legacy WAPT zlib with a gzip header, real gzip, unknown coding.
                        for encoding, body in [(b"gzip", zlib.compress(b"inventory")),
                                               (b"gzip", gzip.compress(b"inventory")),
                                               (b"x-wapt-test", b"opaque\x00body")]:
                            headers = b"Content-Encoding: " + encoding + b"\r\n"
                            expected = {"X-Origin-Content-Encoding": encoding.decode(),
                                        "Content-Encoding": None}
                            fixed = headers + f"Content-Length: {len(body)}\r\n".encode()
                            assert request(a, "/update_host", "POST", fixed, body,
                                           expected_headers=expected)[::2] == (first, body)
                            chunked = f"{len(body):x}\r\n".encode() + body + b"\r\n0\r\n\r\n"
                            assert request(a, "/update_host", "POST",
                                           headers + b"Transfer-Encoding: chunked\r\n", chunked,
                                           expected_headers=expected)[::2] == (first, body)
                        assert request(a, "/encoded-response",
                            headers=b"Accept-Encoding: gzip\r\n",
                            expected_headers={"Content-Encoding": "gzip"})[2] == ENCODED_RESPONSE
                        for path, body in [("/fixed-range", RANGE_BODY[:16]),
                                           ("/chunked-range", RANGE_BODY)]:
                            expected = {"Content-Range": f"bytes 100-{99 + len(body)}/{100 + len(body)}",
                                        "Accept-Ranges": "bytes", "Content-Encoding": None}
                            headers = f"Range: bytes=100-{99 + len(body)}\r\nAccept-Encoding: gzip\r\n".encode()
                            assert request(a, path, headers=headers, status=206,
                                           expected_headers=expected)[::2] == (first, body)
                        with connect() as b:
                            second, _, _ = request(b)
                            assert second != first and origin.accepted == 2
                            assert request(a)[0] == first and request(b)[0] == second
                        wait_for(lambda: origin.active_count() == 1, "idle origin leaked on frontend close")
                        assert request(a)[0] == first
                    wait_for(lambda: origin.active_count() == 0, "first origin leaked")

                    with connect() as a:
                        session, _, _ = request(a)
                        sid, conn, _ = request(a, "/close")
                        assert sid == session and conn == "close"
                        closed(a)
                    wait_for(lambda: origin.active_count() == 0, "explicit origin close leaked")

                    with connect() as a:
                        session, _, _ = request(a)
                        origin.disconnect(session)
                        closed(a)  # idle origin loss must close its frontend, not reconnect
                    wait_for(lambda: origin.active_count() == 0, "idle origin close leaked")

                    with connect() as a:
                        request(a)
                        before = other.accepted
                        request(a, "/other/get", status=421)
                        closed(a)
                        assert other.accepted == before
                    wait_for(lambda: origin.active_count() == 0, "cross-origin rejection leaked")

                    with connect() as a:
                        request(a)
                        request(a, "/limited/upload", "POST", b"Transfer-Encoding: chunked\r\n",
                                b"5\r\nabcde\r\n0\r\n\r\n", 413)
                        closed(a)
                    wait_for(lambda: origin.active_count() == 0, "rejected chunked upload leaked")
                    with connect() as a:
                        request(a)
                        request(a, "/limited/upload", "POST", b"Transfer-Encoding: chunked\r\n",
                                b"3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n", 413)
                        closed(a)
                    wait_for(lambda: origin.active_count() == 0, "cumulative limit leaked")

                    # Ordinary WAPT routes can alternate origins on one frontend socket.
                    with connect() as a:
                        before = (origin.accepted, other.accepted)
                        assert request(a, "/plain/get")[2] == b"ok"
                        assert request(a, "/plain-other/get")[2] == b"ok"
                        assert request(a, "/plain/get")[2] == b"ok"
                        assert (origin.accepted, other.accepted) == (before[0] + 2, before[1] + 1)
                    wait_for(lambda: origin.active_count() == other.active_count() == 0,
                             "non-affine origin leaked")
                    print("Connection affinity, opaque uploads and range streaming OK")
                except BaseException:
                    log.flush()
                    log.seek(0)
                    print(log.read().decode(errors="replace"))
                    raise
                finally:
                    if proc.poll() is None:
                        try:
                            proc.communicate(b"\n", timeout=8)
                        except (OSError, subprocess.TimeoutExpired):
                            proc.kill()
                            proc.wait()
    finally:
        for o in (origin, other):
            o.shutdown()
            o.server_close()
        for t in threads:
            t.join(timeout=2)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("executable")
    parser.add_argument("--schannel", action="store_true")
    parser.add_argument("--tls13", action="store_true")
    args = parser.parse_args()
    run(args.executable, args.schannel, args.tls13)
