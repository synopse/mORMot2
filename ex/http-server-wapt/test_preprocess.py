"""Opt-in WAPT preprocessing regression (Python 3.8+, OpenSSL CLI).

Run: python3 test_preprocess.py /path/to/waptserver [--schannel]
"""
import argparse
import json
import os
from pathlib import Path
from queue import Empty, Queue
from shutil import copyfile
import socket
import subprocess
import tempfile
from threading import Thread

from test_virtual_hosts import NAMES, prepare, request


def run(executable, schannel):
    with tempfile.TemporaryDirectory() as working:
        root = Path(working)
        with socket.socket() as reserve:
            reserve.bind(("127.0.0.1", 0))
            address = reserve.getsockname()
        original, trust, _ = prepare(root, address[1], schannel, False)
        cwd = root / "elsewhere"
        cwd.mkdir()
        routes = root / "routes"
        routes.mkdir()
        fragments = routes / "fragments"
        fragments.mkdir()
        config = root / "preprocess.hjson"
        env = os.environ.copy()
        env["WAPT_TEST_LISTEN"] = f"127.0.0.1:{address[1]}"
        env.pop("WAPT_TEST_MISSING", None)
        switches = ["--preprocess", "--define", "STATUS=401",
                    "--define", "STATUS=404", "--define", "WAPT_ORIGIN=http://127.0.0.1:8080"]
        tls = ["--schannel"] if schannel else []

        def check(file=config, args=switches, error=None):
            result = subprocess.run([executable, "--check", *args, str(file), *tls],
                                    cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                                    capture_output=True, text=True, timeout=15)
            detail = result.stdout + result.stderr
            if error is None:
                assert result.returncode == 0, detail
                assert "WAPT configuration is valid" in detail, detail
            else:
                assert result.returncode != 0 and error in detail, detail
            return detail

        def write(path, content):
            path.write_text(content, encoding="utf-8")

        data = json.loads(original.read_text())
        data["hosts"] = data["hosts"][:2]
        data["hosts"][0]["routes-file"] = "routes/agent.hjson"
        data["hosts"][1]["routes-file"] = "routes/repo.hjson"
        data["server"] = "PREPROC_SERVER"
        # The main file contains its own definitions, deliberately not shared,
        # and a listener fragment resolved against the main file's directory.
        main = ('$$\nMAIN_ONLY=403\n$$\n' + json.dumps(data, indent=2)
                .replace('"PREPROC_SERVER"', '{\n$$\ninclude listener.hjson\n$$\n}'))
        write(config, main)
        write(root / "listener.hjson", 'port: $(env:WAPT_TEST_LISTEN)\nthread-count: 4\n')
        include = '[\n$$\ninclude fragments/probe.hjson\n$$\n]\n'
        write(routes / "agent.hjson", '$$\nSTATUS=403\n$$\n' + include)
        write(routes / "repo.hjson", include)
        # The nested include is relative to routes/, not routes/fragments/.
        write(fragments / "probe.hjson", '$$\ninclude $(FRAGMENT|nested.hjson)\n$$\n')
        leaf = ('{"path":"/probe","return-status":$(STATUS),'
                '"require-client-certificate":false}\n')
        write(routes / "nested.hjson", leaf)
        check(original, [])  # legacy config with no preprocessing
        check()
        check(config, [], "Invalid virtual host configuration")
        check(original, ["--define", "STATUS=404"], "Usage:")
        check(original, ["--preprocess", "--define", "bad name=value"], "Invalid name")
        check(original, ["--preprocess", "--define", "missing-equals"], "Usage:")
        check(original, ["--preprocess", "--define"], "Usage:")
        # Exercise the actual four bundled examples with generated credentials.
        sample = root / "example"
        sample.mkdir()
        for name in ("waptserver", "wapt-routes", "public-routes", "shared-routes"):
            name += ".preprocess.example.hjson"
            copyfile(Path(__file__).resolve().parent / name, sample / name)
        for name, target in (("agent.pem", "server-cert.pem"),
                             ("agent-key.pem", "server-key.pem"),
                             ("agent-ca.pem", "client-ca.pem"),
                             ("repo.pem", "repo-cert.pem"),
                             ("repo-key.pem", "repo-key.pem")):
            copyfile(root / name, sample / target)
        (sample / "static").mkdir()
        env.update(WAPT_HOST=NAMES[0], WAPT_REPO_HOST=NAMES[1])
        example = sample / "waptserver.preprocess.example.hjson"
        sample_args = switches + ["--define", f"WAPT_LISTEN={env['WAPT_TEST_LISTEN']}",
                                  "--define", f"REPOSITORY_ROOT={sample / 'static'}"]
        check(example, sample_args)
        # A required variable in an included fragment is an offline error.
        write(routes / "nested.hjson", leaf.replace("$(STATUS)", "$(MAIN_ONLY)"))
        detail = check(error="Missing variable MAIN_ONLY")
        assert "repo.hjson" in detail or "agent.hjson" in detail, detail
        write(routes / "nested.hjson", leaf.replace("$(STATUS)", "$(env:WAPT_TEST_MISSING)"))
        check(error="Missing variable env:WAPT_TEST_MISSING")
        write(routes / "nested.hjson", leaf.replace("$(STATUS)", "$(MISSING|404)"))
        check()
        write(routes / "nested.hjson", leaf.replace("$(STATUS)", "$(STATUS|$(MISSING))"))
        check()  # unused fallback is not required
        write(routes / "nested.hjson", leaf)
        check(args=switches + ["--define", "FRAGMENT=absent.hjson"], error="file not found")
        check(args=switches + ["--define", "FRAGMENT=../elsewhere/probe.hjson"], error="relative path is unsafe")
        check(args=switches + ["--define", f"FRAGMENT={routes / 'nested.hjson'}"], error="absolute paths are disabled")
        write(routes / "nested.hjson", '$$\ninclude fragments/probe.hjson\n$$\n')
        check(error="include nesting exceeds")
        write(routes / "nested.hjson", leaf + '\0')
        check(error="zero byte")
        write(routes / "nested.hjson", leaf)
        # A required origin can be injected literally; ordinary quoted proxy
        # variables are not evaluated by the preprocessor.
        write(routes / "repo.hjson", '[\n$$\ninclude fragments/probe.hjson\n$$\n'
              '{"path":"/origin","source":$(WAPT_ORIGIN),"reverse-proxy":true,'
              '"require-client-certificate":false,"request-headers":{"X-Original-URI":"$request_uri"}}\n]\n')
        check()
        check(args=switches[:-2], error="Missing variable WAPT_ORIGIN")
        # Run from a different cwd, including POSIX --run when available.
        service = os.name == "posix"
        command = [executable] + (["--run"] if service else []) + [*switches, str(config), *tls]
        process = subprocess.Popen(command, cwd=cwd, env=env, stdout=subprocess.PIPE,
                                   stdin=subprocess.DEVNULL if service else subprocess.PIPE,
                                   text=True)
        reader = None
        try:
            ready = Queue()
            reader = Thread(target=lambda: ready.put(process.stdout.readline()), daemon=True)
            reader.start()
            try:
                banner = ready.get(timeout=15)
            except Empty:
                raise AssertionError("timed out waiting for WAPT startup")
            assert banner.startswith("WAPT HTTPS frontend listening on "), banner
            check()  # --check must not bind the already active port
            for name, status in zip(NAMES[:2], (403, 404)):
                with socket.create_connection(address, timeout=5) as raw:
                    with trust.wrap_socket(raw, server_hostname=name) as conn:
                        request(conn, name, status)
        finally:
            if process.poll() is None:
                if service:
                    process.terminate()
                else:
                    process.stdin.write("\n")
                    process.stdin.flush()
                try:
                    process.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.wait()
            if reader is not None:
                reader.join(timeout=2)
            process.stdout.close()
            if process.stdin is not None:
                process.stdin.close()
        assert process.returncode == 0, process.returncode
    print("WAPT preprocessing regression passed")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("executable")
    parser.add_argument("--schannel", action="store_true")
    args = parser.parse_args()
    run(str(Path(args.executable).resolve()), args.schannel)
