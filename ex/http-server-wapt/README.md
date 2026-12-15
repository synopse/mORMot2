# WAPT HTTPS frontend

`waptserver.dpr` terminates HTTPS for one or more DNS names and routes each
host to local files, a WAPT HTTP origin, or both. It can verify WAPT agent
certificates, authenticate individual HTTP routes, and manage server
certificates with ACME HTTP-01.

`waptproxy.pas` adds WAPT route defaults and verified certificate identity
headers to the native mORMot proxy. HTTP body streaming, backpressure,
connection affinity and the WebSocket relay are implemented by the framework,
not by the sample. See [streaming and limits](proxy-configuration.md#reverse-proxy-streaming-and-limits).

## Start here

Build from the mORMot checkout with FPC and the usual mORMot static files.
This command targets Linux x86-64.

```sh
fpc -Mdelphi -Sci '-Fusrc/*' -Fisrc -Fisrc/core -Fisrc/net \
  -Flstatic/x86_64-linux ex/http-server-wapt/waptserver.dpr
```

Open [waptserver.example.hjson](waptserver.example.hjson) first. Its
`server` block binds the HTTPS listener. Each entry in `hosts` specifies
names, TLS credentials, and a `routes-file`. The two bundled route files
show a [WAPT application host](wapt-routes.example.hjson) and a
[public static host](public-routes.example.hjson).

The [configuration guide](proxy-configuration.md) walks through a complete
one-host setup, the two-host example, route matching, mTLS and HTTP
authentication, then ACME. It also explains which paths resolve relative
to the main configuration and which resolve from the working directory.
See [logs and telemetry](proxy-configuration.md#logs-and-telemetry) for
access logs, security audit events at `sllUserAuth`, and CSV/JSON snapshots.
The sample main file shows how to enable each output.

Run the executable with the **main configuration file**. Press Enter to
stop it. On Windows, append `--schannel` to select SChannel for TLS.
OpenSSL remains the default when available; Windows can also run entirely
with SChannel and native X.509 cryptography, including ACME. Verified client
subjects are cached by the TLS provider, not parsed by the sample per request.

OpenSSL uses the Pascal memory manager by default to reduce memory usage.
This disables fpcx64mm leak reporting once the OpenSSL allocator is installed.
Use `--openssl-libc-mm` to retain OpenSSL's native allocator and normal Pascal
leak reporting. The switch is also supported by `--check`, `--run` and
`--install` (and is preserved in the Windows service command line).

```text
waptserver <waptserver.hjson> [--schannel] [--openssl-libc-mm]
```

## Optional configuration preprocessing

Preprocessing is disabled by default. To share route fragments and supply
nonsecret deployment values, use the bundled
[preprocessed configuration](waptserver.preprocess.example.hjson) and its
[application routes](wapt-routes.preprocess.example.hjson),
[public routes](public-routes.preprocess.example.hjson) and
[shared fragment](shared-routes.preprocess.example.hjson). Provide the
certificate and key files named in the main configuration first.

```sh
waptserver --check --preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080 waptserver.preprocess.example.hjson
waptserver --preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080 waptserver.preprocess.example.hjson
```

Use the same options for `--check`, `--run` (Linux) or `--install` (Windows).
See [preprocessing syntax and paths](proxy-configuration.md#configuration-preprocessing)
for includes, defaults, environment variables, and quoting. Never put secrets
in `--define` arguments.

## Run as a service

Validate the configuration before starting the listener.

```sh
waptserver --check /etc/waptserver/waptserver.hjson
```

The check reads the main file and routes, compiles routing and
authentication policies, loads installed TLS credentials, and checks
ACME domain definitions and their host mappings. It opens no listener
or upstream connection and creates no ACME account. Bind availability
and ACME issuance are checked during normal operation.

On Linux, use `waptserver --run <config>` for a foreground process that
waits for SIGTERM or SIGINT independently of stdin. The
[example systemd unit](waptserver.service) runs under the `waptserver`
user and group. Install the executable and main config at the paths in
the unit, create the service account, and grant it access to the configured
keys, repositories, log directories and ACME store. Adjust the unit paths
to match your deployment. Copy the unit to
`/etc/systemd/system/waptserver.service`, then enable it. If using
preprocessing, set the same flags and definitions in **both** `ExecStartPre`
and `ExecStart` (and the same service environment for `$(env:NAME)` lookups).
For example, the following are replacement lines in the `[Service]` section:

```ini
ExecStartPre=/usr/local/bin/waptserver --check --preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080 /etc/waptserver/waptserver.hjson
ExecStart=/usr/local/bin/waptserver --run --preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080 /etc/waptserver/waptserver.hjson
```

```sh
sudo systemctl daemon-reload
sudo systemctl enable --now waptserver
```

On Windows, run these commands from an elevated shell.

```powershell
.\waptserver.exe --install "C:\WAPT\waptserver.hjson" --schannel
sc.exe start waptserver
sc.exe stop waptserver
.\waptserver.exe --uninstall
```

Omit `--schannel` to use the default provider selection. To install with
preprocessing, append `--preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080`
to the `--install` command. These options are persisted in the SCM service
command line; use nonsecret values only. The service account must have the
required environment variables when using `$(env:NAME)`; its environment
can differ from the installing user's environment. The Windows
service uses the main configuration's directory as its working
directory. For a manual `--check`, run from that same directory to
resolve relative paths the same way. On Linux, relative paths use the
process working directory, which the example unit sets explicitly.

The service shutdown path stops the proxy and flushes its logs and
telemetry. Apply configuration changes by checking the new file and
restarting the service.

## Regressions

From this directory, with Python and the OpenSSL CLI available, run the
wire tests against the built executable.

```sh
python3 test_virtual_hosts.py ./waptserver
python3 test_virtual_hosts.py ./waptserver --tls13
python3 test_virtual_hosts.py ./waptserver --acme
python3 test_virtual_hosts.py ./waptserver --acme-pending
python3 test_acme_first_issuance.py ./waptserver
python3 test_preprocess.py ./waptserver
python3 test_connection_affinity.py ./waptserver
```

The affinity regression uses a persistent HTTP/1.1 origin and checks TCP
accept counts, separate frontend identities, chunked requests and responses,
local responses between origin requests, body limits, and closure in either
direction, including idle origin loss. Run it also on Windows with `--schannel`.
The native tests in `test.net.proto.pas` exercise the underlying streaming,
framing, backpressure, affinity, timeout and WebSocket relay independently
of the WAPT executable.

The preprocessing regression checks strict offline validation and starts a
TLS listener using shared route fragments and repeated CLI definitions. On
Windows, also run `test_preprocess.py ./waptserver.exe --schannel`.

On Windows use `./waptserver.exe`, and run the virtual-host tests with
`--schannel` and, on supported Windows versions, `--schannel --tls13`.
Also combine `--schannel` with `--acme` or `--acme-pending`, and run
`test_acme_first_issuance.py ./waptserver.exe --schannel` to exercise native
PEM issuance. The first-issuance test uses a loopback CA and checks HTTPS before and
after certificate activation. The native `NetworkProtocols.VirtualHosts`
test covers credential replacement, kept-alive requests and expiration of an
unfinished TLS handshake with a short per-listener timeout. Every wire run
also suspends four genuine, fragmented TLS handshakes between flights on a
four-thread listener, then checks an existing HTTPS connection, 32 new clients
without retry, and successful handshake resumption before the normal timeout.
Run the same suite on Linux (epoll), macOS/BSD (poll), and Windows (IOCP); on
Windows also rebuild with `NO_ASYNC_WINIOCP` defined to exercise select, with
both the default TLS provider and `--schannel`. The regular virtual-host runs
also check the early `401`, `404`, and `421` access-log records, reuse of a
connection after an authentication challenge, safe debug output, and CSV/JSON
telemetry files.
