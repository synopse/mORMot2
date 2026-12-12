"""Wire-level WAPT virtual host regression (Python 3.8+, OpenSSL CLI).

Run: python3 test_virtual_hosts.py /path/to/waptserver [--schannel] [--acme | --acme-pending] [--tls13]
On Windows run again with --schannel; --tls13 needs OS/provider TLS 1.3.
"""
import argparse
import base64
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack
import http.client
import json
import os
from pathlib import Path
from queue import Empty, Queue
from shutil import copyfile
import re
import socket
import ssl
import subprocess
import tempfile
from threading import Thread
import time


NAMES = ("agent.example.org", "repo.example.org", "strict.example.org")
AUDIT_MARKER = "wapt-observability-secret-marker"
AUDIT_TOKEN = base64.b64encode(("reader:" + AUDIT_MARKER).encode()).decode()


def openssl(*args):
    subprocess.run(["openssl", *map(str, args)], check=True,
                   stdout=subprocess.PIPE, stderr=subprocess.PIPE)


def prepare(root, port, schannel, tls13):
    hosts = []
    trust = ssl.create_default_context()
    certs = {}
    for name in NAMES:
        prefix = name.split(".")[0]
        cert, key = root / (prefix + ".pem"), root / (prefix + "-key.pem")
        openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                "-subj", "/CN=" + name, "-addext", "subjectAltName=DNS:" + name,
                "-addext", "extendedKeyUsage=serverAuth",
                "-addext", "basicConstraints=critical,CA:FALSE",
                "-keyout", key, "-out", cert)
        trust.load_verify_locations(cafile=str(cert))
        certs[name] = ssl.PEM_cert_to_DER_cert(cert.read_text())
        routes = root / (prefix + ".json")
        status = 404 if prefix == "repo" else 403
        route_list = [{"path": "/probe", "return-status": status,
                       "require-client-certificate": False}]
        host = {"names": [name], "routes-file": routes.name}
        if schannel:
            pfx = root / (prefix + ".pfx")
            openssl("pkcs12", "-export", "-inkey", key, "-in", cert, "-out", pfx,
                    "-keypbe", "PBE-SHA1-3DES", "-certpbe", "PBE-SHA1-3DES",
                    "-macalg", "sha1", "-passout", "pass:vhost-test")
            host.update({"certificate-file": pfx.name,
                         "private-key-password": "vhost-test"})
        else:
            host.update({"certificate-file": cert.name, "private-key-file": key.name})
        if prefix != "repo":
            ca, ca_key = root / (prefix + "-ca.pem"), root / (prefix + "-ca-key.pem")
            client, client_key = root / (prefix + "-client.pem"), root / (prefix + "-client-key.pem")
            csr, ext = root / (prefix + ".csr"), root / (prefix + ".ext")
            openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                    "-subj", "/CN=" + prefix + " CA", "-addext", "basicConstraints=critical,CA:TRUE",
                    "-keyout", ca_key, "-out", ca)
            openssl("req", "-new", "-newkey", "rsa:2048", "-nodes", "-subj", "/CN=" + prefix,
                    "-keyout", client_key, "-out", csr)
            ext.write_text("extendedKeyUsage=clientAuth\nkeyUsage=digitalSignature\n")
            openssl("x509", "-req", "-in", csr, "-CA", ca, "-CAkey", ca_key,
                    "-CAcreateserial", "-days", "1", "-extfile", ext, "-out", client)
            host["ca-certificates-file"] = ca.name
            host["optional-client-certificates" if prefix == "agent" else
                 "require-client-certificates"] = True
            route_list.append({"path": "/protected", "return-status": 403,
                               "require-client-certificate": True})
        routes.write_text(json.dumps(route_list))
        hosts.append(host)
    config = root / "server.json"
    config.write_text(json.dumps({"server": {"port": "127.0.0.1:" + str(port),
                                              "thread-count": 4}, "hosts": hosts}))
    version = ssl.TLSVersion.TLSv1_3 if tls13 else ssl.TLSVersion.TLSv1_2
    trust.minimum_version = trust.maximum_version = version
    return config, trust, certs


def request(sock, host, expected, path="/probe", headers=""):
    sock.sendall((f"GET {path} HTTP/1.1\r\nHost: {host}\r\n{headers}\r\n").encode())
    response = http.client.HTTPResponse(sock)
    response.begin()
    response.read()
    assert response.status == expected, (host, response.status, expected)
    if expected == 421:
        assert response.getheader("Connection", "").lower() == "close"
        assert sock.recv(1) == b"", "mismatch did not close the TLS connection"
    return response


def fragment_client_hello(data):
    """Split the initial cleartext handshake record, not its transcript bytes."""
    assert len(data) >= 5 and data[0] == 22 and data[5] == 1
    size = int.from_bytes(data[3:5], "big")
    assert size + 5 <= len(data)
    payload = data[5:5 + size]
    offset = 0
    # Split the four-byte handshake header itself and cross SNI/list boundaries.
    for count in (1, 2, 1, 7, 11, 13):
        chunk = payload[offset:offset + count]
        if not chunk:
            break
        yield data[:3] + len(chunk).to_bytes(2, "big") + chunk
        offset += len(chunk)
    # Further fragments of 17 bytes ensure hostname/extension fragmentation.
    while offset < len(payload):
        chunk = payload[offset:offset + 17]
        yield data[:3] + len(chunk).to_bytes(2, "big") + chunk
        offset += len(chunk)
    if 5 + size < len(data):
        yield data[5 + size:]


class FragmentedTls:
    """Use a real TLS client, altering only the record layer of its ClientHello."""
    def __init__(self, sock, context, name, pause=False):
        self.sock = sock
        self.incoming, self.outgoing = ssl.MemoryBIO(), ssl.MemoryBIO()
        self.tls = context.wrap_bio(self.incoming, self.outgoing, server_hostname=name)
        self.first = True
        self.sock.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
        if pause:
            # Send the real fragmented ClientHello, then let the server produce
            # its next flight. Do not feed even one byte back into the TLS engine.
            try:
                self.tls.do_handshake()
            except ssl.SSLWantReadError:
                self.flush()
            else:
                raise AssertionError("unexpected completed first TLS flight")
            assert self.sock.recv(1, socket.MSG_PEEK) == b"\x16", "missing ServerHello"
        else:
            self.resume()
        assert not self.first, "ClientHello was not fragmented"

    def resume(self):
        self.call(self.tls.do_handshake)

    def flush(self):
        while self.outgoing.pending:
            data = self.outgoing.read()
            if self.first:
                self.first = False
                for record in fragment_client_hello(data):
                    # Independently split TCP writes inside each TLS record header.
                    self.sock.sendall(record[:2])
                    time.sleep(0.001)
                    self.sock.sendall(record[2:])
            else:
                self.sock.sendall(data)

    def call(self, operation, *args):
        while True:
            try:
                result = operation(*args)
            except ssl.SSLWantReadError:
                self.flush()
                data = self.sock.recv(16384)
                if not data:
                    raise EOFError("TLS handshake/read closed")
                self.incoming.write(data)
            except ssl.SSLWantWriteError:
                self.flush()
            else:
                self.flush()
                return result

    def check_request(self, host, status):
        data = ("GET /probe HTTP/1.1\r\nHost: " + host +
                "\r\nConnection: close\r\n\r\n").encode()
        assert self.call(self.tls.write, data) == len(data)
        reply = b""
        while b"\r\n" not in reply:
            part = self.call(self.tls.read, 4096)
            assert part, "connection closed before HTTP response"
            reply += part
        assert int(reply.split(b" ")[1]) == status, reply


def check_async_accept(address, trust, certs, connect):
    """A stalled TLS flight must not consume any of the four server threads."""
    repo = NAMES[1]  # no client certificate needed, including ACME-pending runs

    def healthy():
        # Exactly one TCP/TLS/HTTP attempt. No retries on a rejected handshake.
        with connect(repo) as tls:
            assert tls.getpeercert(binary_form=True) == certs[repo]
            request(tls, repo, 404)

    with ExitStack() as stack:
        live = stack.enter_context(connect(repo))
        request(live, repo, 404)
        started = time.monotonic()
        paused = []
        for _ in range(4):
            sock = stack.enter_context(socket.create_connection(address, timeout=5))
            paused.append(FragmentedTls(sock, trust, repo, pause=True))
        # Four server flights were observed, but none of these clients has sent
        # its next flight. Exercise an existing connection and 32 fresh clients
        # concurrently, before even the first 5-second deadline can expire.
        with ThreadPoolExecutor(max_workers=32) as pool:
            pending = [pool.submit(healthy) for _ in range(32)]
            request(live, repo, 404)
            for future in pending:
                future.result()
        assert time.monotonic() - started < 5, "HTTPS waited for TLS accept timeout"
        paused[0].resume()
        assert paused[0].tls.getpeercert(binary_form=True) == certs[repo]
        paused[0].check_request(repo, 404)
        assert time.monotonic() - started < 5, "resumed handshake too late"
        # The Pascal VirtualHosts regression tests the actual timer using a
        # short per-listener deadline; do not add a five-second sleep here.
        # Close the remaining partially negotiated sockets and verify recovery.
    healthy()


def enable_acme(root, config, http_port, pending=False):
    settings = json.loads(config.read_text())
    store = root / "acme"
    store.mkdir()
    host = settings["hosts"][-1]  # the host with mandatory client certificates
    for field, suffix in (("certificate-file", ".crt.pem"),
                          ("private-key-file", ".key.pem")):
        name = "strict" + suffix
        if not pending:
            copyfile(root / host[field], store / name)
        host[field] = "acme/" + name
    (store / "strict.json").write_text(json.dumps({
        "contact": "mailto:admin@example.org", "subjects": host["names"],
    }))
    settings["acme"] = {"key-store-folder": "acme", "http-port": str(http_port),
                        "renew-before-end-days": 0}
    config.write_text(json.dumps(settings))
    return store


def check_acme(store, http_port, pending):
    assert (store / "strict.acme.pem").is_file()
    for pem, source in (("strict.crt.pem", "strict.pem"),
                        ("strict.key.pem", "strict-key.pem")):
        if pending:
            assert not (store / pem).exists()
        else:
            assert (store / pem).read_bytes() == (store.parent / source).read_bytes()
    for method, path, status, location in (
            ("GET", "/probe?q=1", 301, "https://strict.example.org/probe?q=1"),
            ("POST", "/probe", 308, "https://strict.example.org/probe"),
            ("GET", "/.well-known/acme-challenge/inactive", 404, None)):
        conn = http.client.HTTPConnection("127.0.0.1", http_port, timeout=5)
        try:
            conn.request(method, path, headers={"Host": f"strict.example.org:{http_port}"})
            response = conn.getresponse()
            assert response.status == status, (method, path, response.status)
            assert response.getheader("Location") == location
            assert response.read() == b""
        finally:
            conn.close()


def enable_observability(root, config):
    settings = json.loads(config.read_text())
    settings["server"].update({
        "options": ["enable-logging"],
        "log": {"dest-folder": "access",
                "format": "$uri $status $elapsedusec"},
    })
    settings["runtime-log"] = {"level": "debug", "dest-folder": "runtime"}
    settings["telemetry"] = {"csv": True, "json": True, "dest-folder": "telemetry"}
    config.write_text(json.dumps(settings))
    routes = root / "agent.json"
    rules = json.loads(routes.read_text())
    rules.append({"path": "/audit-auth", "return-status": 403,
                  "require-client-certificate": False,
                  "authentication": {"mode": "basic", "realm": "audit",
                                     "users": {"reader": "expected"}}})
    routes.write_text(json.dumps(rules))


def check_observability(cwd):
    access = (cwd / "access/access.log").read_text()
    expected = {"/audit-auth": 401, "/audit-missing": 404, "/audit-host": 421}
    entries = {}
    for uri, status, elapsed in (line.split() for line in access.splitlines()):
        if uri in expected:
            assert uri not in entries, access
            assert 0 <= int(elapsed) < 5_000_000, (uri, elapsed)
            entries[uri] = int(status)
    assert entries == expected, access
    audit = "\n".join(p.read_text() for p in (cwd / "runtime").glob("*.log"))
    for outcome in ("ok", "fail"):
        assert re.search(rf"AfterAccept conn=\d+ check=tls result={outcome}\b", audit)
    assert re.search(r"Authorize conn=\d+ check=client-cert result=", audit)
    assert re.search(r"DoHeaders conn=\d+ check=host-sni result=fail", audit)
    assert re.search(r"\bauth\s+[^\r\n]*Authenticate conn=\d+ "
                     r"check=credential provider=1 result=asrIncorrectPassword\b", audit)
    assert AUDIT_MARKER not in access and AUDIT_MARKER not in audit
    assert AUDIT_TOKEN not in audit and "Authorization:" not in audit
    telemetry = cwd / "telemetry"
    assert (telemetry / "telemetry.csv").stat().st_size > 0
    assert sum(row["c"] for row in json.loads((telemetry / "telemetry.json").read_text())) > 0


def check_config(executable, config, cwd, schannel, error=None):
    command = [executable, "--check", str(config)]
    if schannel:
        command.append("--schannel")
    result = subprocess.run(command, cwd=cwd, stdin=subprocess.DEVNULL,
                            capture_output=True, text=True, timeout=10)
    detail = result.stdout + result.stderr
    if error is None:
        assert result.returncode == 0 and "WAPT configuration is valid" in detail, detail
    else:
        assert result.returncode != 0 and error in detail, detail


def run(executable, schannel=False, tls13=False, acme=False, pending=False):
    acme = acme or pending
    with tempfile.TemporaryDirectory() as working:
        root = Path(working)
        with socket.socket() as reserve, socket.socket() as http_reserve:
            reserve.bind(("127.0.0.1", 0))
            address = reserve.getsockname()
            if acme:
                http_reserve.bind(("127.0.0.1", 0))
                http_port = http_reserve.getsockname()[1]
        # Exercise PFX on the original SChannel-only run, PEM on ACME runs.
        config, trust, certs = prepare(root, address[1], schannel and not acme, tls13)
        if acme:
            store = enable_acme(root, config, http_port, pending)
        else:
            enable_observability(root, config)
        # Running from a different directory also tests relative configuration paths.
        elsewhere = root / "cwd"
        elsewhere.mkdir()
        if pending:
            before = set(store.iterdir())
            check_config(executable, config, elsewhere, schannel)
            assert set(store.iterdir()) == before, "config check wrote to the ACME store"

        service = os.name == "posix" and not acme and not tls13
        command = [executable] + (["--run"] if service else []) + [str(config)]
        if schannel:
            command.append("--schannel")
        process = subprocess.Popen(command, cwd=elsewhere, stdout=subprocess.PIPE,
                                   stdin=subprocess.DEVNULL if service else subprocess.PIPE,
                                   text=True)
        try:
            ready = Queue()
            reader = Thread(target=lambda: ready.put(process.stdout.readline()), daemon=True)
            reader.start()
            try:
                banner = ready.get(timeout=10)
            except Empty:
                process.kill()
                reader.join()
                raise AssertionError("timed out waiting for WAPT startup")
            assert banner.startswith("WAPT HTTPS frontend listening on "), banner
            if acme:
                check_acme(store, http_port, pending)
            elif not tls13:
                # The active server holds the configured port during validation.
                check_config(executable, config, elsewhere, schannel)
                invalid = json.loads(config.read_text())
                route = json.loads((root / "repo.json").read_text())[0]
                (root / "duplicate.json").write_text(json.dumps([route, route]))
                invalid["hosts"][1]["routes-file"] = "duplicate.json"
                invalid_file = root / "invalid.json"
                invalid_file.write_text(json.dumps(invalid))
                check_config(executable, invalid_file, elsewhere, schannel,
                             "Duplicate location")

            def connect(name, context=trust, session=None):
                sock = socket.create_connection(address, timeout=5)
                try:
                    return context.wrap_socket(sock, server_hostname=name, session=session)
                except BaseException:
                    sock.close()
                    raise

            def client_context(prefix):
                ctx = ssl.create_default_context()
                for name in NAMES:
                    ctx.load_verify_locations(cafile=str(root / (name.split(".")[0] + ".pem")))
                ctx.minimum_version = ctx.maximum_version = trust.minimum_version
                ctx.load_cert_chain(root / (prefix + "-client.pem"),
                                    root / (prefix + "-client-key.pem"))
                return ctx

            agent, repo, strict = NAMES
            if not acme:
                with connect(agent) as tls:
                    response = request(tls, agent, 401, "/audit-auth?" + AUDIT_MARKER,
                                       f"Authorization: Basic {AUDIT_TOKEN}\r\n")
                    assert response.getheader("WWW-Authenticate").startswith("Basic ")
                    request(tls, agent, 403)  # same TLS connection after the challenge
                    request(tls, agent, 404, "/audit-missing")
                with connect(agent) as tls:
                    request(tls, repo, 421, "/audit-host")
            with connect(agent) as tls:
                assert tls.getpeercert(binary_form=True) == certs[agent]
                request(tls, agent, 403)
                request(tls, agent.upper() + ":" + str(address[1]), 403)
                session = tls.session
                request(tls, repo, 421)
            with connect(repo, session=session) as tls:
                assert not tls.session_reused, "session reused across virtual hosts"
                assert tls.getpeercert(binary_form=True) == certs[repo]
                request(tls, repo, 404)
                request(tls, agent, 421)
            with connect(repo) as tls:
                request(tls, agent, 421)  # mismatch on the very first request
            with connect(agent) as tls:
                request(tls, agent, 401, "/protected")
            with connect(agent, client_context("agent")) as tls:
                request(tls, agent, 403, "/protected")
            if pending:
                try:
                    with connect(strict, client_context("strict")):
                        raise AssertionError("TLS accepted a host with no credential")
                except (ssl.SSLError, ConnectionResetError):
                    pass
            else:
                with connect(strict, client_context("strict")) as tls:
                    assert tls.getpeercert(binary_form=True) == certs[strict]
                    request(tls, strict, 403, "/protected")

            def rejected(name, ctx):
                try:
                    with connect(name, ctx) as tls:
                        # TLS 1.3 alerts may only be observed on the first read.
                        tls.sendall(("GET /probe HTTP/1.1\r\nHost: " +
                                     (name or agent) + "\r\n\r\n").encode())
                        assert tls.recv(1) == b"", "unexpected HTTP response"
                except (ssl.SSLError, ConnectionResetError, BrokenPipeError):
                    pass

            unverified = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
            unverified.check_hostname = False
            unverified.verify_mode = ssl.CERT_NONE
            unverified.minimum_version = unverified.maximum_version = trust.minimum_version
            rejected("unknown.example.org", unverified)
            rejected(None, unverified)
            rejected(strict, trust)  # missing required client certificate
            rejected(strict, client_context("agent"))  # wrong host CA
            for name, status in ((agent, 403), (repo, 404)):
                with socket.create_connection(address, timeout=5) as sock:
                    tls = FragmentedTls(sock, trust, name)
                    assert tls.tls.getpeercert(binary_form=True) == certs[name]
                    tls.check_request(name, status)
            check_async_accept(address, trust, certs, connect)
        finally:
            try:
                if service:
                    process.terminate()
                    process.communicate(timeout=10)
                else:
                    process.communicate("\n", timeout=10)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()
                raise
        assert process.returncode == 0, process.returncode
        if not acme:
            check_observability(elsewhere)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("executable")
    parser.add_argument("--schannel", action="store_true")
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--acme", action="store_true")
    mode.add_argument("--acme-pending", action="store_true")
    parser.add_argument("--tls13", action="store_true")
    args = parser.parse_args()
    run(str(Path(args.executable).resolve()), args.schannel, args.tls13,
        args.acme, args.acme_pending)
