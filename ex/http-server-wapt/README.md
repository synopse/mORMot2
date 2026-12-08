# Native WAPT HTTP frontend

`waptserver.dpr` loads the single `wapt-routes.json` array from the WAPT
reverse proxy archive. Update the filesystem paths and localhost origin ports
in that array for your installation. Keep the existing WAPT application as
the HTTP origin. The executable runs in the foreground.

Build from the mORMot checkout with FPC and the usual mORMot static files.
For Linux x86-64:

```sh
fpc -Mdelphi -Sci '-Fusrc/*' -Fisrc -Fisrc/core -Fisrc/net \
  -Flstatic/x86_64-linux ex/http-server-wapt/waptserver.dpr
```

```sh
ex/http-server-wapt/waptserver wapt-routes.json 127.0.0.1:8443 \
  server-cert.pem server-key.pem client-ca.pem
```

The example requires OpenSSL for nginx-compatible RFC 2253 certificate
subject formatting. The listener requests client certificates and allows
anonymous requests to explicitly public locations. Locations require a
verified certificate by default. An untrusted certificate fails the TLS
handshake.

The example uses the location router in `THttpProxyServer`. Exact locations win first. If the
longest matching prefix is marked `prefix-no-regex`, it wins over globs.
Otherwise globs are evaluated by `LocationOrder` before using that prefix.
A disallowed method is rejected on the selected location. Static roots use the full
relative path, while aliases remove the selected prefix. Reverse routes
use native streaming and the built-in HTTP upgrade path. The original
`/wapt-host/Packages` denial takes precedence over the repository glob.

`ForwardSslAuth` adds `X-Real-IP`, `X-Forwarded-For` and
`X-Forwarded-Proto` from the frontend connection. It emits
`X-Ssl-Authenticated: NONE` for an anonymous TLS peer. A verified peer
gets `SUCCESS`, the certificate subject DN and its SHA-1 fingerprint.
The native proxy removes incoming identity assertions before this callback.

The example uses a 60-second inactivity window and enforces the route's
request size, range and upgrade policies. The stock proxy still buffers
incoming chunked uploads up to its native limit. The loader recognizes
the archive's `ProxyTimeoutMS`, `StreamRequest`, `StreamResponse`,
`MaxResponseBytes`, `WebSocketIdleSec`, `SpoolDirectory` and
`NginxServerName` as legacy metadata. Per-route response limits and spool
behavior are outside this port. The origin supplies the outbound `Host`
authority. The legacy `X-Remote-IP` response header and WAPT daemon
integration are also outside this port.
