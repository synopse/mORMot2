# Native WAPT HTTP frontend

`waptserver.dpr` is a foreground HTTPS frontend for an existing WAPT HTTP
origin. Start with [wapt-routes.example.json](wapt-routes.example.json), a
six-route example. The full `wapt-routes.json` array from the WAPT reverse
proxy archive can also be loaded.

See the [proxy configuration guide](proxy-configuration.md) for tutorials,
command-line usage and the complete JSON route settings reference.

## Run the sample

Build from the mORMot checkout with FPC and the usual mORMot static files.
This command targets Linux x86-64.

```sh
fpc -Mdelphi -Sci '-Fusrc/*' -Fisrc -Fisrc/core -Fisrc/net \
  -Flstatic/x86_64-linux ex/http-server-wapt/waptserver.dpr
```

The example expects a WAPT HTTP origin at `127.0.0.1:8080`. Change the
`Source` values if your origin or repository paths differ. Relative
filesystem sources resolve from the working directory where you start the
frontend. To try the static routes, create the two directories and put a
test file in each.

```sh
mkdir -p wapt-static wapt-repository/wapt-host
printf 'public file\n' > wapt-static/hello.txt
printf 'protected file\n' > wapt-repository/wapt-host/hello.txt

ex/http-server-wapt/waptserver ex/http-server-wapt/wapt-routes.example.json \
  127.0.0.1:8443 server-cert.pem server-key.pem client-ca.pem
```

Use an HTTPS server certificate and its private key for the listener.
`client-ca.pem` is the CA that signed the WAPT client certificates.

## How the sample routes work

| Request path | Route and result |
| --- | --- |
| `/ping` | Exact public route. Forwards GET and HEAD to the WAPT origin with trusted frontend headers. |
| `/static/hello.txt` | Public folder alias. The `/static/` prefix is stripped, so this serves `./wapt-static/hello.txt`. |
| `/wapt-host/Packages` | A `prefix-no-regex` deny rule returns `403` even for a verified client. It takes precedence over the repository glob. |
| `/wapt-host/hello.txt` | Protected repository glob. `StaticRoot` retains the full relative path, so this serves `./wapt-repository/wapt-host/hello.txt`. |
| `/socket.io/` | Protected Socket.IO route. Proxies HTTP polling and allows WebSocket upgrades. |
| Everything else | Protected `/` fallback. Forwards the original path and query string to the WAPT origin. |

`Source` selects the local folder, HTTP origin, or the `return:` response
handler. `AsyncProxy` enables the native reverse proxy for an HTTP origin.
`PreservePath` keeps the public request path when forwarding. `Methods`
lists the allowed HTTP methods for the selected route. Both static routes
disable generated directory listings.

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

Exact locations win first. If the longest matching prefix is marked
`prefix-no-regex`, it wins over globs. Otherwise globs are evaluated by
ascending `LocationOrder` before falling back to that prefix. A disallowed
method returns `405` on the selected location. Reverse routes use native
streaming and the built-in HTTP upgrade path.

`ForwardSslAuth` adds `X-Real-IP`, `X-Forwarded-For` and
`X-Forwarded-Proto` from the frontend connection. It emits
`X-Ssl-Authenticated: NONE` for an anonymous TLS peer. A verified peer
gets `SUCCESS`, the certificate subject DN and its SHA-1 fingerprint.
The native proxy removes incoming identity assertions before this callback.

## Transport behavior

The example uses a 60-second inactivity window and enforces the route's
request size, range and upgrade policies. The stock proxy still buffers
incoming chunked uploads up to its native limit. The loader recognizes
the archive's `ProxyTimeoutMS`, `StreamRequest`, `StreamResponse`,
`MaxResponseBytes`, `WebSocketIdleSec`, `SpoolDirectory` and
`NginxServerName` as legacy metadata. Per-route response limits and spool
behavior are outside this port. The origin supplies the outbound `Host`
authority. The legacy `X-Remote-IP` response header and WAPT daemon
integration are also outside this port.
