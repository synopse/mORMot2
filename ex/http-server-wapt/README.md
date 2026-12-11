# WAPT HTTPS frontend

`waptserver.dpr` terminates HTTPS for one or more DNS names and routes each
host to local files, a WAPT HTTP origin, or both. It can verify WAPT agent
certificates, authenticate individual HTTP routes, and manage server
certificates with ACME HTTP-01.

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

```text
waptserver <waptserver.hjson> [--schannel]
```

## Regressions

From this directory, with Python and the OpenSSL CLI available, run the
wire tests against the built executable.

```sh
python3 test_virtual_hosts.py ./waptserver
python3 test_virtual_hosts.py ./waptserver --tls13
python3 test_virtual_hosts.py ./waptserver --acme
python3 test_virtual_hosts.py ./waptserver --acme-pending
python3 test_acme_first_issuance.py ./waptserver
```

On Windows use `./waptserver.exe`, and run the virtual-host tests with
`--schannel` and, on supported Windows versions, `--schannel --tls13`.
Also combine `--schannel` with `--acme` or `--acme-pending`, and run
`test_acme_first_issuance.py ./waptserver.exe --schannel` to exercise native
PEM issuance. The first-issuance test uses a loopback CA and checks HTTPS before and
after certificate activation. The native `NetworkProtocols.VirtualHosts`
test covers credential replacement and kept-alive requests. The regular
virtual-host runs also check the early `401`, `404`, and `421` access-log
records, reuse of a connection after an authentication challenge, safe
debug output, and CSV/JSON telemetry files.
