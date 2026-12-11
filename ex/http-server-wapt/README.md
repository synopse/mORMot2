# Native WAPT HTTP frontend

`waptserver.dpr` is a foreground HTTPS frontend for an existing WAPT HTTP
origin. Start with [wapt-routes.example.hjson](wapt-routes.example.hjson), a
six-route HJSON example using comments, unquoted values, kebab-case settings
and ordered path patterns.
The sample explicitly selects this human-friendly naming convention at
application startup; the generic proxy retains its native RTTI names.

See the [proxy configuration guide](proxy-configuration.md) for tutorials,
command-line usage and the complete route settings reference.

## Run the sample

Build from the mORMot checkout with FPC and the usual mORMot static files.
This command targets Linux x86-64.

```sh
fpc -Mdelphi -Sci '-Fusrc/*' -Fisrc -Fisrc/core -Fisrc/net \
  -Flstatic/x86_64-linux ex/http-server-wapt/waptserver.dpr
```

The example expects a WAPT HTTP origin at `127.0.0.1:8080`. Change the
`source` values if your origin or repository paths differ. Relative
filesystem sources resolve from the working directory where you start the
frontend. To try the static routes, create the two directories and put a
test file in each.

```sh
mkdir -p wapt-static wapt-repository/wapt-host
printf 'public file\n' > wapt-static/hello.txt
printf 'protected file\n' > wapt-repository/wapt-host/hello.txt

ex/http-server-wapt/waptserver ex/http-server-wapt/waptserver.example.hjson
```

The [listener configuration](waptserver.example.hjson) serves two names on
one port. Supply a certificate and key for each. The `localhost` host also
loads `client-ca.pem` for WAPT agents. The repository host serves only the
public static route. Use exact DNS names covered by each certificate.

TLS SNI selects the host and its client trust policy once per connection.
HTTP/1.1 keep-alive is supported. A request whose Host names another site
receives 421 and closes the connection, including after an earlier valid request.
Unknown or absent SNI closes the connection during handshake.

The native `_VirtualHosts` regression in `test.net.proto.pas` exercises
certificate selection, failed/successful replacement and kept-alive requests
with OpenSSL and (on Windows) SChannel. The wire-level test also checks host
client-certificate policy and fragments the ClientHello across TLS records:

```sh
python3 test_virtual_hosts.py ./waptserver
python3 test_virtual_hosts.py ./waptserver --tls13
# On Windows (TLS 1.3 requires Windows 11 / Server 2022 or newer):
python3 test_virtual_hosts.py ./waptserver.exe --schannel
python3 test_virtual_hosts.py ./waptserver.exe --schannel --tls13
```

## ACME HTTP-01 and HTTPS redirects

With OpenSSL, an optional top-level `acme` block enables the plain HTTP
listener for ACME HTTP-01 and HTTPS redirects. A host managed by ACME can
start with empty certificate and key destinations. It rejects TLS until
its first certificate is issued and loaded with its configured client CA
and certificate policy. Supply a certificate and key at startup for each
unmanaged host. See the [ACME configuration guide](proxy-configuration.md#acme-http-01-and-https-redirects).

Run the offline wire check with ACME enabled:

```sh
python3 test_virtual_hosts.py ./waptserver --acme
python3 test_virtual_hosts.py ./waptserver --acme-pending
python3 test_acme_first_issuance.py ./waptserver
```

The first-issuance test uses a loopback CA to validate HTTP-01 and sign the
generated CSR. It checks TLS rejection before issuance and per-host client
certificate verification after activation.

## How the sample routes work

| Request path | Route and result |
| --- | --- |
| `/ping` | Exact public route. Forwards GET and HEAD to the WAPT origin with trusted frontend headers. |
| `/static/hello.txt` | Public folder alias. The `/static/` prefix is stripped, so this serves `./wapt-static/hello.txt`. |
| `/wapt-host/Packages` | The `/wapt-host/Packages*` rule returns `403` even for a verified client. It is listed before the repository glob. |
| `/wapt-host/hello.txt` | Protected repository glob. The full relative path is retained, so this serves `./wapt-repository/wapt-host/hello.txt`. |
| `/socket.io/` | Protected Socket.IO route. Proxies HTTP polling and allows WebSocket upgrades. |
| Everything else | Protected `/*` fallback. Forwards the original path and query string to the WAPT origin. |

`source` selects the local folder or HTTP origin. `reverse-proxy` enables
the native reverse proxy for an HTTP origin. `return-status` returns an
HTTP error without a source. The full path is kept unless `strip-prefix`
is set. `methods` lists HTTP verbs such as `get` and `post` (default GET
and HEAD). Both static routes disable generated directory listings.

For a listener certificate valid for `localhost`, these requests demonstrate
the public alias, the protected repository, and the explicit deny. Use the CA
that issued the **server** certificate for `--cacert`.

```sh
curl --cacert server-ca.pem https://localhost:8443/static/hello.txt
curl -i --cacert server-ca.pem https://localhost:8443/wapt-host/hello.txt
curl --cacert server-ca.pem --cert agent-cert.pem --key agent-key.pem \
  https://localhost:8443/wapt-host/hello.txt
curl -i --cacert server-ca.pem https://localhost:8443/wapt-host/Packages
```

The first and third requests return the test files. The second returns
`401` because it has no client certificate. The last returns `403`.

## Routing and client identity

The example requires OpenSSL for nginx-compatible RFC 2253 certificate
subject formatting. The listener requests client certificates and allows
anonymous requests to explicitly public locations. Locations require a
verified certificate by default. An untrusted certificate fails the TLS
handshake.

Each `path` is an exact or glob pattern. `/ping` is exact, `/static/*`
selects that subtree and `/*` catches every path. Prefix a pattern with
`(?i)` for case-insensitive matching, e.g. `(?i)/wapt/*.json`. Rules are
tried in array order: put specific and deny rules before broad rules,
and the catch-all last. A disallowed method returns `405` on the first
matching rule, without falling through. Reverse routes use native
streaming and the built-in HTTP upgrade path.

All native reverse routes regenerate `X-Real-IP`, `X-Forwarded-For`,
`X-Forwarded-Proto`, `X-Forwarded-Host` and `X-Forwarded-Port`, and
include `X-Forwarded-Prefix` for a removed mount. They preserve the original
User-Agent. Incoming identity assertions are stripped before forwarding.
`forward-ssl-auth` only adds WAPT certificate identity: it emits
`X-Ssl-Authenticated: NONE` for an anonymous TLS peer. A verified peer
gets `SUCCESS`, the certificate subject DN and its SHA-1 fingerprint.

## Transport behavior

The example uses a 60-second inactivity window and enforces the route's
request size, range and upgrade policies. The stock proxy still buffers
incoming chunked uploads up to its native limit. Per-route response
limits, timeouts and spool behavior are outside this port. Unknown JSON
settings are rejected; the old WAPT archive format must be converted.
The original `Host` authority is preserved unless
`rewrite-host: true` is set (use the configured origin authority instead). The legacy `X-Remote-IP` response header and
WAPT daemon integration are also outside this port.
