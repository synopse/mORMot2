# Configure the WAPT HTTPS frontend

The frontend serves HTTPS for your WAPT agents, administrators, and
repository clients. A **main file** defines the listener and its virtual
hosts. Each host has a **route file** that controls which requests reach
the WAPT application, a local repository, or another handler.

- [1. Start with one host](#1-start-with-one-host)
- [Configuration preprocessing](#configuration-preprocessing)
- [2. Add the WAPT application and a public repository](#2-add-the-wapt-application-and-a-public-repository)
- [3. Control access and forward identity](#3-control-access-and-forward-identity)
- [4. Issue server certificates with ACME](#4-issue-server-certificates-with-acme)
- [5. Reference](#5-reference)
- [6. Diagnose a request](#6-diagnose-a-request)

## 1. Start with one host

Build the executable as described in the [README](README.md). Create
`waptserver.hjson` with the following contents. This listener uses one DNS
name and serves a local directory over HTTPS. Have a server certificate
whose SAN covers `localhost`, its private key, and the CA certificate that
clients use to verify it.

```hjson
{
  server: {
    port: "127.0.0.1:8443"
    thread-count: 4
  }
  hosts: [
    {
      names: ["localhost"]
      certificate-file: server-cert.pem
      private-key-file: server-key.pem
      routes-file: public-routes.hjson
    }
  ]
}
```

Save this as `public-routes.hjson` beside the main file.

```hjson
[
  {
    path: "/static/*"
    source: ./wapt-static
    strip-prefix: /static
    require-client-certificate: false
    options: [no-folder-html-index]
  }
]
```

The route matches `/static/` and paths under it. It removes `/static`
before looking for the file, so `/static/hello.txt` maps to
`./wapt-static/hello.txt`. The WAPT route default requires a verified client
certificate. This public route explicitly opts out.

Run these commands from the example's deployment directory. Use the actual
path to the executable if it lives elsewhere.

```sh
mkdir -p wapt-static
printf 'public file\n' > wapt-static/hello.txt
./waptserver waptserver.hjson
```

In another terminal, confirm that the certificate verifies and the file
returns `200`.

```sh
curl -i --cacert server-ca.pem --resolve localhost:8443:127.0.0.1 \
  https://localhost:8443/static/hello.txt
```

| Path in configuration | Base directory |
| --- | --- |
| Host `routes-file`, `certificate-file`, `private-key-file`, `ca-certificates-file` | Main configuration file's directory |
| `acme.key-store-folder` | Main configuration file's directory |
| Local route `source`, HTTP-authentication `file-name`, relative POSIX `keytab` | Process working directory. Use absolute paths to make service launches independent of their working directory. |

The loader accepts JSON, JSONC, JSON5, and HJSON. The examples use HJSON
and kebab-case property names. Use `#` for HJSON comments and quote values
that could look like syntax, especially `"/*"`, numeric port strings, and
CSV strings. Route files accept an array or one route object. Keep at least
one enabled route per host. Restart the sample after editing its settings.

On Windows, `waptserver waptserver.hjson --schannel` uses SChannel for TLS.
Use the same PEM certificate chain and `private-key-file` as with OpenSSL,
or point `certificate-file` at a PFX containing the certificate and key and
omit `private-key-file`. Set `private-key-password` if needed. No OpenSSL DLL
is required when using SChannel and the native X.509 factory.
If an older `.acme.pem` account file actually contains PKCS#12, first run
with the original OpenSSL factory to migrate it to PEM without rekeying.

## Configuration preprocessing

The default loader is unchanged. Add `--preprocess` to enable mORMot's JSON
preprocessor on the main file and every `routes-file`. Repeat
`--define NAME=value` to provide literal deployment values. For example:

```sh
waptserver --check --preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080 waptserver.preprocess.example.hjson
waptserver --run --preprocess --define WAPT_ORIGIN=http://127.0.0.1:8080 waptserver.preprocess.example.hjson
```

`--run` is the Linux service/foreground mode. In console mode omit `--run`;
on Windows use `--install` to register the options for the service.
`--define` without `--preprocess` is an error. Validation uses the same
loader as startup and still makes no listener or upstream connection.

### Variables and defaults

Use `$(NAME)` as a complete JSON/HJSON value. To interpolate within a
string, use the preprocessor's `$"..."` form:

```hjson
{
  path: /ping
  source: $(WAPT_ORIGIN)
  reverse-proxy: true
  require-client-certificate: false
}
```

For a default, use `$(NAME|default)`, including inside a string:

```hjson
source: $"$(WAPT_ORIGIN|http://127.0.0.1:8080)/api/"
```

Unresolved variables without a default are errors, even within interpolated
strings and include names. An explicit empty definition (`--define NAME=`)
is a value, not a missing definition. A nested default such as
`$(NAME|$(OTHER|fallback))` is allowed. Existing `$ifdef`/`$if` conditional
syntax can test whether a variable is defined; the skipped branch is not
expanded.

CLI names are case-sensitive and use `[A-Za-z_][A-Za-z0-9_.-]*`. JSON numbers,
`true`, `false` and `null` keep their JSON types; other values are strings.
The definition is literal (its contents are not evaluated as preprocessing
syntax). Quote the entire `NAME=value` shell argument if it contains spaces
or shell metacharacters. The last repeated definition wins. File-local
`$$` definition sections may override CLI values, for example:

```hjson
$$
WAPT_ORIGIN=http://127.0.0.1:8081
$$
{
  path: /ping
  source: $(WAPT_ORIGIN)
  reverse-proxy: true
  require-client-certificate: false
}
```

Use `$(env:NAME)` for an environment lookup and `$(env:NAME|default)` to
supply a fallback. These and the existing mORMot namespaces remain available.
Ordinary quoted JSON strings are not expanded. In particular, quote any
runtime HTTP variables such as `"$request_uri"` or log-format strings;
do not prefix them with `$"` unless preprocessing is intended.

### Reuse route fragments with includes

An `include` inside a `$$` section parses its contents in place, using the
current preprocessing context. For an array of routes, include route objects
as fragments rather than wrapping each fragment in another array:

```hjson
[
  $$
  include shared-routes.preprocess.example.hjson
  $$
  {
    path: "/*"
    source: $(WAPT_ORIGIN)
    reverse-proxy: true
    forward-ssl-auth: true
  }
]
```

The [new example main file](waptserver.preprocess.example.hjson) loads
[application routes](wapt-routes.preprocess.example.hjson) and
[public repository routes](public-routes.preprocess.example.hjson), both of
which include the same [public `/ping` fragment](shared-routes.preprocess.example.hjson).
The `/ping` route intentionally does not require an agent certificate; the
application catch-all still requires one. Supply the certificate/key files
named in the main file and create the public static directory before starting.

Each top-level file has its own preprocessing context and include root:

| File or path | Resolution |
| --- | --- |
| `include` in main configuration | Main file's directory |
| `include` in a `routes-file` | That route file's directory |
| Nested `include` | Same top-level root, not the nested fragment's directory |
| `routes-file`, certificates and ACME paths | Unchanged; resolved by the existing loader |
| Static sources, auth files and log/telemetry folders | Unchanged; see the working-directory rules above |

Every file starts with the same CLI definitions. Source definitions are
visible to its own includes but do not leak into other route files or hosts.
Missing, empty, unreadable, malformed or forbidden includes fail validation.
Absolute include paths and unsafe relative paths (such as `../`) are not
allowed; the native preprocessor limits nesting to four levels. Treat the
configuration directory and its fragments as trusted administrator-controlled
files (path checks are not a filesystem sandbox). UTF-8 is validated after
BOM decoding. The normalized result must be valid JSON and pass the existing
proxy settings validation. Implicit HJSON objects are supported as before;
prefer explicit braces/brackets when inserting fragments into a document.

### Deployment and secrets

Keep CLI definitions nonsecret: they may appear in process listings,
service units, shell history and the Windows SCM registry. For sensitive
values use appropriately protected files or environment injection, taking
care with access to the service process/environment. Preprocessing does not
make an untrusted configuration safe. The loader does not dump expanded
configuration documents; errors identify the source file and missing variable
name or include failure. Validate under the service account/environment and
pass identical preprocessing options to startup. Restart the service to
apply changes; live reload is not introduced by this feature.

## 2. Add the WAPT application and a public repository

The bundled [main configuration](waptserver.example.hjson) points at
[wapt-routes.example.hjson](wapt-routes.example.hjson) for `localhost`
and [public-routes.example.hjson](public-routes.example.hjson) for
`repo.example.org`. Copy the three files together. Supply the certificate
and key pairs named in the main file, plus `client-ca.pem` for the
application host. Change the DNS names and certificate filenames together.
For local testing, curl's `--resolve repo.example.org:8443:127.0.0.1`
uses the correct SNI and HTTP Host without a DNS change.

TLS SNI selects a host, its credentials, and its route table. Each HTTP
request must use the DNS name negotiated for that connection, including
on keep-alive. Case differences and an explicit port are allowed. A
different name gets `421` and the connection closes. An absent, unknown,
or pending SNI name fails the TLS handshake. Aliases in one `names` array
share the certificate and routes, and clients use the same alias for SNI
and HTTP Host.

### Walk through the application route file

Create `wapt-static/hello.txt` and `wapt-repository/wapt-host/hello.txt`
under the working directory. Start the WAPT origin at `127.0.0.1:8080`
or update the sample's `source` values.

| Request on the application host | Selected route |
| --- | --- |
| `/ping?check=1` | Public health check. Forwards the GET or HEAD to the WAPT origin with the query intact. |
| `/static/hello.txt` | Public local file under `./wapt-static`. |
| `/wapt-host/Packages` | Explicit `403` rule before the repository glob. |
| `/wapt-host/hello.txt` | Protected local file under `./wapt-repository/wapt-host`. The full path is retained. |
| `/socket.io/` | Protected HTTP polling and WebSocket upgrade route. Test messages with a compatible Socket.IO client. |
| Other paths | Protected reverse proxy to the WAPT origin. |

On the public repository host, only `/static/*` matches. The application
host's fallback does not serve requests for that host.

### Put specific routes before broad routes

The first matching path in the selected host's array wins. An ACL failure
or a disallowed method ends dispatch on that route. A path with no match
gets `404`. Put `"/*"` last and omit the legacy flat-proxy `host` field
inside route files. The enclosing `hosts` entry supplies the host.

| Pattern | Example |
| --- | --- |
| `/ping` | Exact path. The query string is excluded. |
| `/api/*` | Matches `/api/` and descendants. `/api` needs its own route. |
| `/wapt-host/Packages*` | Matches every path with that prefix. An exact deny uses `/wapt-host/Packages`. |
| `/wapt/*.json` | `*` can span slashes. |
| `/file?.txt` | `?` matches one byte. |
| `(?i)/wapt/*.json` | Ignore ASCII case. Use the same case policy as the origin on overlapping allow and deny rules. |

Matching uses the full validated, normalized path. For example, an
encoded dot inside a filename is decoded for matching. Malformed escapes
get `400`. Traversal segments, repeated slashes, encoded separators, and
NUL bytes are forbidden. Identical patterns within a host are rejected at
startup.

`strip-prefix` is a literal leading segment or series of segments, with
no trailing slash or wildcard. It must match the spelling of the leading
part of the configured pattern. It can equal an exact pattern. For
example, `strip-prefix: /api` works with `/api/*`; `/ap` does not. After
matching, the remaining encoded path and query are forwarded.

### Add a mounted WAPT origin

Insert this object **inside** the application route array ahead of
`"/*"`. `/api/status?check=1` goes to
`http://127.0.0.1:8080/status?check=1`.

```hjson
{
  path: "/api/*"
  strip-prefix: /api
  source: "http://127.0.0.1:8080"
  reverse-proxy: true
  methods: [get, head, post, options]
  forward-ssl-auth: true
}
```

WAPT reverse routes dial plain HTTP over TCP without URL credentials.
`reverse-proxy: true` selects that transport. An HTTP(S) source without
it selects the cached GET/HEAD handler. The reverse route preserves the
client's Host by default. Set `rewrite-host: true` when the origin needs
its configured authority. Dialing always uses `source`.

## 3. Control access and forward identity

### Choose the TLS policy per host

| Goal | Host settings | Route settings |
| --- | --- | --- |
| Public site | Supply a server certificate. Leave both client-certificate flags off. | Explicitly use `require-client-certificate: false` on each route. |
| Public and protected paths on one name | Set `optional-client-certificates: true` and supply the agent `ca-certificates-file`. | Opt out on public routes. Keep the default on protected routes. |
| Require mTLS across one name | Set `require-client-certificates: true` and supply the agent `ca-certificates-file`. | The handshake requires a verified client certificate even for routes that opt out of the route check. |

Host flags are mutually exclusive. In optional mode a client can omit its
certificate. A presented but untrusted certificate fails TLS. A protected
route reached without a verified certificate returns `401`. The server
certificate CA that curl trusts and the client CA that WAPT trusts serve
different roles.

```sh
# On the bundled application host, expect 401 without an agent certificate.
curl -i --cacert server-ca.pem https://localhost:8443/wapt-host/hello.txt

# With a trusted agent certificate and the sample file present, expect 200.
curl -i --cacert server-ca.pem --cert agent-cert.pem --key agent-key.pem \
  https://localhost:8443/wapt-host/hello.txt
```

### Add route ACLs

For a private admin route, combine `require-client-certificate: true`
with `allowed-ips: "127.0.0.1,192.0.2.0/24"` on the same route.
Both checks must pass. `allowed-ips` checks the actual TCP peer and
accepts IPv4 addresses/CIDRs and `::1`. Its empty default allows all peers.
A denied peer gets `403`. The native `reject-csv` field rejects matching
file names or globs on the URI-decoded routed path, for example
`reject-csv: "*.secret,*.tmp"`.

For an unconditional location deny, use a terminal route with
`return-status: 403` and `require-client-certificate: false` before the
broader route. List the methods you intend to deny. The sample's
`/wapt-host/Packages*` rule demonstrates this. Host-wide mTLS still applies
before any route can return an HTTP status.

### Authenticate users at an HTTP route

HTTP authentication adds a check on the selected route. It runs after
route ACLs and the client-certificate requirement. Omit
`authentication` or set it to `null` to skip this check. For a route that
requires both mTLS and a password, leave
`require-client-certificate: true`. For an HTTP-only password check,
set `require-client-certificate: false` and pick a host TLS policy that
allows the client to complete the handshake.

To try Basic authentication, change the quickstart host's `routes-file`
to [auth-routes.example.hjson](auth-routes.example.hjson) and copy that
file next to the main configuration. It includes a public route and a
password-protected `/downloads/*` route. Create
`wapt-repository/hello.txt` in the working directory. Use the example
password for the local test and replace it for deployment.

```sh
# Expect 401 with WWW-Authenticate: Basic.
curl -i --cacert server-ca.pem https://localhost:8443/downloads/hello.txt

# Enter the example password at curl's prompt. Expect 200.
curl -i --cacert server-ca.pem --user reader \
  https://localhost:8443/downloads/hello.txt
```

| `authentication.mode` | Provider settings |
| --- | --- |
| `basic` | `realm` and `users` mapping usernames to passwords. |
| `basic-file` | `realm` and `file-name` for a mORMot `.htdigest` credential file. |
| `digest-memory` | `realm` and inline `users`. |
| `digest` | `realm` and `file-name` for a mORMot `.htdigest` credential file. |
| `basic-ldap` | HTTP Basic with a verified TLS bind to LDAP. Link `mormot.net.ldap`. |
| `basic-kerberos` | HTTP Basic with password verification by Kerberos. Link `mormot.net.ldap`. |
| `kerberos` | Negotiate with the OS Kerberos provider. See below. |

The local Basic and Digest providers share the native credential storage.
The default `algo` is `sha256`; file hashes must match the configured
algorithm and realm. `request-exp-sec` defaults to 60 seconds and must
be positive. `file-password` opens the mORMot encrypted credential-file
format. Use native `.htdigest` files rather than substituting Apache
`.htpasswd` hashes. Idle maintenance refreshes modified files. Restrict
access to credential files and to any configuration containing inline passwords.

Set `authentication` to an array for alternatives, such as a
`basic-file` provider followed by `digest`. Use one provider for each HTTP
scheme. The route advertises eligible challenges in that order. Empty
arrays, duplicate schemes, and unknown provider properties are invalid.
Bad or missing HTTP credentials normally yield `401` with the enabled
challenges. Basic requires HTTPS unless the **route-level**
`allow-insecure-basic` is enabled. Keep its default `false` for WAPT.

### Check HTTP Basic passwords against a directory

Add `mormot.net.ldap` to the application's `uses` list and rebuild. The unit
registers both directory-backed modes when linked. The WAPT sample can use
either mode after adding the unit to `waptserver.dpr`. Set one of the
following `authentication` blocks on an HTTPS route.

```hjson
authentication: {
  mode: basic-ldap
  realm: "WAPT downloads"
  ldap-uri: "ldaps://dc.example.org/example.org"
  ca-certificates-file: "/etc/wapt/directory-ca.pem"
  timeout-ms: 5000
  cache-timeout-sec: 300
}
```

- Use `ldaps://` for implicit TLS or `ldap+tls://` for required StartTLS.
  The proxy verifies the LDAP server's certificate before sending a
  password. Omit `ca-certificates-file` to use the TLS backend's default
  trust roots. A relative CA file path is relative to the process working
  directory.
- LDAP uses the Basic username as supplied when it includes `@`. For a
  bare username, it appends the suffix from `ldap-uri`, or the Basic
  `realm` if the URI has no suffix. In the example, `reader` binds as
  `reader@example.org`. Set the URI suffix to the directory's UPN suffix
  when the Basic realm is a display label. No anonymous bind or user
  search is needed.
- `timeout-ms` controls the LDAP socket timeout and defaults to 5000.

```hjson
authentication: {
  mode: basic-kerberos
  realm: "WAPT downloads"
  service-principal: "LDAP/dc.example.org@EXAMPLE.ORG"
  cache-timeout-sec: 300
}
```

- `service-principal` identifies the Kerberos service and realm. The proxy
  uses the system Kerberos configuration and contacts the KDC to check the
  Basic password. It acts as a Kerberos client, so an HTTP acceptor keytab
  is unnecessary. Clients still send HTTP Basic credentials over HTTPS.
- Both modes cache hashes of successful user/password pairs for
  `cache-timeout-sec` seconds, which defaults to 300. Password changes and
  account revocation can take up to that interval to take effect at the
  proxy. The upstream identity is the username supplied in the Basic
  header. Each mode occupies the Basic slot, so use at most one Basic
  provider per route.

### Use Negotiate/Kerberos on a route

Place this object in the route file of the host whose name matches your
HTTP service principal. It shows an explicit POSIX keytab configuration.

```hjson
{
  path: "/integrated/*"
  source: "http://127.0.0.1:8080"
  reverse-proxy: true
  require-client-certificate: false
  methods: [get, head, post]
  authentication: {
    mode: kerberos
    keytab: /etc/wapt/http.keytab
    service-principal: "HTTP/wapt.example.org@EXAMPLE.ORG"
    allowed-realms: ["EXAMPLE.ORG"]
    require-channel-binding: true
  }
  request-headers: {
    X-Remote-User: "$remote_user"
    X-Auth-Scheme: "$auth_scheme"
  }
}
```

- **POSIX** uses the default GSSAPI acceptor credentials if neither
  setting is supplied. With an explicit `keytab`, the library must
  support `gss_acquire_cred_from()`. A keytab alone can accept any service
  it contains. Set `service-principal` to require an exact service target.
  The proxy refreshes explicit keytabs during idle maintenance. Replace
  them atomically with a new modification time. Restart after changing
  system-default credentials.
- **Windows** uses inbound SSPI credentials for the account running WAPT.
  Register the HTTP SPN for that account and omit `keytab` and
  `service-principal` from the provider. Test the service account and
  extended protection policy on the deployment system.
- **Both** support single-round-trip Kerberos. NTLM and continuation
  handshakes are rejected. `allowed-realms` filters an explicit
  `@REALM` suffix exactly and case-sensitively. An empty list leaves the
  realm decision to Kerberos. An SSPI name without a realm cannot match
  a nonempty realm list. POSIX forwards the full Kerberos principal.
  Windows preserves the native SSPI client name.
- **Channel binding** defaults to `false`. Set
  `require-channel-binding: true` when clients support
  `tls-server-end-point`. The TLS provider must expose the actual server
  leaf for the connection. Requests that cannot establish the required
  binding are denied.

### Forward identity to the WAPT origin

`forward-ssl-auth: true` on a reverse route exports
`X-Ssl-Authenticated: SUCCESS`, the verified subject
(`X-Ssl-Client-Dn`, RFC 2253), and its DER fingerprint
(`X-Ssl-Client-Sha1`). The SHA-1 fingerprint is a WAPT identifier. The TLS
provider performs verification. An anonymous peer yields
`X-Ssl-Authenticated: NONE` and no DN or fingerprint.

Successful HTTP authentication supplies `$remote_user` and
`$auth_scheme`. To send them upstream, set the two request headers shown
in the Kerberos example. The proxy strips incoming WAPT assertions and
native user/scheme aliases. It consumes `Authorization` on routes with
frontend HTTP authentication. Routes without it can forward application
credentials. The proxy generates no synthetic Basic credentials for the
origin. Restrict direct access to an origin that trusts frontend identity
headers and confirm which headers the WAPT application consumes.

### Resolve client addresses behind an ingress

With the default empty `server.trusted-proxies`, the resolved address is
the TCP peer and incoming forwarding claims are discarded. When an
ingress connects to WAPT, set `server.trusted-proxies` to its actual IP
addresses or CIDRs, for example `["192.0.2.10", "2001:db8:20::/64"]`.
WAPT considers `X-Forwarded-For` only from a trusted immediate peer.
It walks the chain from the right, stops trusting claims at the first
untrusted hop, and retains the validated suffix with the original peer
appended. A malformed chain leaves the peer as the resolved address.
This affects forwarding and request context. The `allowed-ips` ACL still
checks the immediate peer and host authentication still uses its TLS policy.

| Generated upstream header | Value |
| --- | --- |
| `X-Real-IP` | Resolved client address. |
| `X-Forwarded-For` | Validated chain with a trusted ingress, otherwise the resolved peer. |
| `X-Forwarded-Proto` | Frontend scheme. |
| `X-Forwarded-Host`, `X-Forwarded-Port` | Original HTTP authority and port. The port defaults to the scheme's standard port when omitted. |
| `X-Forwarded-Prefix` | Configured mount removed by `strip-prefix`, when present. |

## 4. Issue server certificates with ACME

With either OpenSSL or native SChannel TLS, put a top-level `acme` object beside
`server` and `hosts`. The following complete main file uses one managed
repository host. Replace the illustrative DNS name, configure DNS, and
make public TCP port 80 reach this HTTP listener. The host can start
without its PEM files. Keep the destination paths in the configuration.

```hjson
{
  server: {
    port: "443"
  }
  acme: {
    key-store-folder: acme-store
    http-port: "80"
    renew-before-end-days: 30
  }
  hosts: [
    {
      names: ["repo.example.org"]
      certificate-file: acme-store/repo.example.org.crt.pem
      private-key-file: acme-store/repo.example.org.key.pem
      routes-file: public-routes.example.hjson
    }
  ]
}
```

Put a domain definition in `acme-store/repo.example.org.json`.
Keep the certificate and key destinations matched to this file's basename.
The `subjects` must match the host's whole `names` array.

```json
{
  "contact": "mailto:admin@example.org",
  "subjects": ["repo.example.org"]
}
```

ACME generates the separate `.acme.pem` account key when needed. For a CA
that requires External Account Binding, add an `eab` object with
`algo`, `kid`, and `mac_key` to its domain definition. The keystore must
be writable by the frontend and protected from other users.

The listener serves active HTTP-01 tokens while the pending host rejects
TLS. Inactive challenge tokens get `404`. Other plain HTTP requests
redirect to the original host, path, and query on HTTPS port 443. GET
and HEAD get `301`; other methods get `308`. Once issuance succeeds,
new TLS connections use the certificate and the host's configured client
CA policy. Other hosts continue to use their existing credentials.
Hosts without a matching domain definition need an existing PEM pair.

| ACME option | Default and behavior |
| --- | --- |
| `key-store-folder` | Empty. Set a folder to enable ACME and the HTTP listener. |
| `http-port` | `"80"`. Use a bare port to share the HTTPS interface or give an explicit `"IP:port"`. The CA still connects to public port 80. |
| `directory-url` | Let's Encrypt staging. Set the CA's production directory when ready. Staging certificates use a test CA. |
| `key-algo` | `x509-es256`. ACME certificate algorithm. |
| `private-key-password` | Empty. If set, use the same password on each managed host. |
| `renew-before-end-days` | `30`. A missing pair or a certificate expiring within this window is eligible. Checks run at startup and roughly twice a day. `0` disables issuance and renewal while leaving the HTTP listener active. |
| `renew-wait-for-seconds` | `30`. Positive wait budget for ACME validation and issuance. |

## 5. Reference

### Main configuration objects

| Object or setting | Role |
| --- | --- |
| `server` | Listener settings. Put `port`, `thread-count`, `server-name`, `options`, `log`, `favicon-file`, `trusted-proxies`, `read-batch-kb`, and `stream-buffer-kb` here. `port` defaults to `"8098"` and accepts a port or bind address and port. The thread count defaults to the logical CPU count plus one. |
| `hosts` | Required array of virtual hosts. Each host has a separate route table and TLS credential. |
| `acme` | Optional [ACME settings](#4-issue-server-certificates-with-acme). |
| `runtime-log`, `telemetry` | Optional [runtime log and HTTP telemetry settings](#logs-and-telemetry). Both are disabled by default. |
| `mem-cache`, `disk-cache` | Listener-wide [cache defaults](#caching-and-other-native-handlers). |
| `cgi-max-processes`, `cgi-max-buffered-kb` | Global CGI admission limits, default 64 processes and 262144 KiB of reserved buffering. Individual routes can impose smaller limits. |

`server.options` takes the listener's named flags, for example
`[enable-logging, disable-gzip]`. Route `options` take a separate set of
flags. Use the listener's `log` object to configure access logging when
enabled. On a virtual-host listener, add an explicit route for
`/favicon.ico`. The built-in global favicon route is skipped.

**IP banning and blacklists.** Add `ban-40x-ip` to `server.options` to
temporarily ban IPv4 peers on HTTP errors (400 or above 401, excluding
internal status codes). The following optional listener settings control
banning across all virtual hosts:

| Server setting | Role |
| --- | --- |
| `ban-40x-seconds` | Temporary ban duration in seconds, default 4, rounded to a power of two. |
| `ban-40x-max-per-second` | Maximum temporary bans remembered per second, default 1024. Set to 0 to disable temporary bans. |
| `black-list-uri` | HTTP(S) URI of a text IPv4/CIDR blacklist, empty by default. Independent of `ban-40x-ip`. |
| `black-list-uri-reload-min` | Blacklist refresh interval in minutes, default 1440 (daily). Set to 0 for a single load. |

For example, merge these fields into the existing `server` block:

```hjson
server: {
  options: [enable-logging, ban-40x-ip]
  ban-40x-seconds: 4
  ban-40x-max-per-second: 1024
  black-list-uri: "https://example.org/ipv4-blacklist.txt"
  black-list-uri-reload-min: 1440
}
```

Banning applies to the TCP peer, not the address resolved from
`X-Forwarded-For`. Take care when enabling it behind a shared ingress
proxy or NAT. These settings currently support IPv4 only.

| Host setting | Role |
| --- | --- |
| `names` | Required nonempty array of exact DNS names. Names must be unique across the listener, ignoring case. Include them in the certificate SANs. |
| `routes-file` | Required path to the host's route file. |
| `certificate-file`, `private-key-file`, `private-key-password` | TLS certificate chain, key, and optional key password. Follow the [SChannel instructions](#1-start-with-one-host) for PFX or the [ACME instructions](#4-issue-server-certificates-with-acme) for PEM destinations. |
| `ca-certificates-file`, `optional-client-certificates`, `require-client-certificates` | Per-host CA and handshake policy. See [TLS policy](#choose-the-tls-policy-per-host). |

Configure server certificates on the host entries. A server-level
certificate, CA, client-certificate mode, or `https-self-signed` option
conflicts with virtual-host configuration. Applications embedding the
proxy can call `ReloadHostCertificate(index)` after replacing the
configured files. A successful reload changes the credential for new
handshakes. Existing connections retain their selected credential.
Serialize manual reloads with configuration changes and Start/Stop.

### Logs and telemetry

The main file can enable three outputs independently. Use a writable
folder for each output. An explicit relative `dest-folder` is resolved
from the process working directory. Omit it to use mORMot's OS log
directory.

**HTTP access log.** Add `enable-logging` to `server.options` and put
the file and format settings in `server.log`. For example, merge these
fields into the existing `server` block.

```hjson
server: {
  options: [enable-logging]
  log: {
    dest-folder: logs/access
    dest-main-file: access.log
    dest-error-file: error.log
    format: "$time_iso8601 $hostname $remote_addr $request_method $uri $status $elapsedusec"
    default-rotate: daily
    default-rotate-files: 9
  }
}
```

The example records the response status and elapsed microseconds. `$uri`
omits query arguments. The default combined format includes the full
request target, so use the example format if a URL can carry a secret.
Without rotation settings, the default is 10 MiB and nine rotated
files. The error file records HTTP processing error states. Completed
HTTP error responses such as an early `401`, `404`, or `421` appear in
the access log with their HTTP status.

**Runtime log.** Add `runtime-log` alongside `server` and `hosts`.

```hjson
runtime-log: {
  level: debug
  dest-folder: logs/runtime
}
```

`level` uses mORMot application log levels `none`, `critical`, `error`,
`warning`, `info`, and `debug`. The default is `none`. Use `info` to
include startup events and `debug` to enable the async security audit
at `sllUserAuth`. The audit records TLS, rejection, and authorization
outcomes. A line such as
`Authenticate conn=42 check=credential provider=1 result=asrMatch`
shows that the provider was called for that connection. A `skipped`
credential event indicates that no credential was checked. The TLS
handshake result and the route's verified client-certificate check
are separate events. The log excludes request headers and bodies,
credentials, raw certificates, and query strings. WAPT uses this
runtime log for debug output and leaves raw frame tracing disabled.
The standard mORMot log family rotates it at 10 MiB and keeps four
files including the active file.

Applications embedding the native proxy can enable `audit-log` in
`server.options` and include `sllUserAuth` in their log class levels
before creating the connections. The async constructor drops
`acoAuditLog` if that level is disabled. A descendant can override
`TAsyncConnections.DoAuditLog` to collect the same audit events.

**HTTP telemetry.** Add `telemetry` at the same level.

```hjson
telemetry: {
  csv: true
  json: true
  dest-folder: logs/telemetry
}
```

Enable either or both formats. The analyzer writes `telemetry.csv` and
`telemetry.json` with aggregate counts, timing, and bytes by period
and scope. It consolidates completed periods in the background, starting
at the minute boundary, and flushes pending data on clean shutdown.
The files rotate daily and can be collected by a log agent.

### Route fields and handlers

Native route flags can be specified in the `options` array, as individual
boolean fields, or both. For example, these two reverse routes have the
same options:

```hjson
{ path: "/api/*"
  source: "http://127.0.0.1:8080"
  options: [reverse-proxy, rewrite-host]
  require-client-certificate: false
}
```

```hjson
{ path: "/api/*"
  source: "http://127.0.0.1:8080"
  reverse-proxy: true
  rewrite-host: true
  require-client-certificate: false
}
```

The array enables options in addition to the WAPT route defaults. An explicit
boolean overrides both the array and the defaults, regardless of field order.
For example, an empty array does not disable client-certificate verification;
use `require-client-certificate: false` for a public route. Both
`require-client-certificate` and `connection-affinity` default to true in WAPT
(connection affinity is disabled for non-reverse routes). The native set names
use the usual application-selected kebab-case RTTI naming.

| Route field | Default or behavior |
| --- | --- |
| `path`, `strip-prefix` | `path` is required. `strip-prefix` is optional and defaults to retaining the full route path. |
| `methods` | Defaults to `[get, head]`. Available names are `get`, `head`, `post`, `put`, `delete`, `patch`, and `options`. File and cached-resource handlers only support GET/HEAD. A selected handler can reject a method with `405` even if it appears in the list. |
| `disabled` | Default `false`. A disabled entry is skipped when loading routes. |
| `require-client-certificate`, `allowed-ips`, `reject-csv`, `authentication`, `allow-insecure-basic` | See [access and identity](#3-control-access-and-forward-identity). These are route settings and each route supplies its own values. |
| `source` | Local folder, a single file with `serve-file`, an HTTP(S) resource, CGI, or FastCGI. Required for source-based handlers. |
| `serve-file` | Default `false`. With a fixed filename in `source`, serves that file on GET/HEAD. |
| `reverse-proxy`, `rewrite-host`, `forward-ssl-auth` | All default `false`. Enable WAPT forwarding, override outbound Host, and export verified WAPT TLS identity, respectively. |
| `websocket`, `allow-range` | Default `false` on WAPT reverse routes. Set `websocket: true` or `allow-range: true` to enable the respective native behavior. |
| `disable-web-socket`, `reject-range` | Native reverse-proxy opt-outs (both default `false` in the base settings class); the WAPT switches above also map to them. Disallowed upgrades receive `400` and disallowed Range requests receive `501`, before dialing the origin or accepting a body. An invalid request can be rejected earlier by the HTTP parser. Local file/cache Range handling is unaffected. |
| `send-remote-ip-response-header` | Default `false`. On admitted requests, the proxy emits its resolved frontend address as `X-Remote-IP` on native responses, including 101 and gateway failures. Forwarded addresses are resolved according to the existing trusted-proxy/explicit remote-IP header settings. Origin/callback copies of the field and all hyphen/underscore aliases are removed on this route. No header is generated for an unmatched request, parser failure, ACL/authentication denial or route policy rejection. |
| `max-request-bytes` | Default `0`. Sets a route body limit in bytes. Zero or negative removes the route-specific limit. Greater limits cannot override a lower native limit. |
| `connection-affinity` | Default `true` for WAPT reverse routes (`false` in the native base settings). Opt out explicitly with `false`. Dedicates an HTTP/1.1 origin socket per frontend connection for connection-bound authentication (e.g. NTLM). Never share it with another client. |
| `return-status`, `redirect` | Terminal handlers use no `source`. Use a status from 400 to 599 for a local error, or use `redirect` with an optional 301, 302, 303, 307, or 308 status. Redirect defaults to 302. ACLs and methods still apply. |
| `request-headers`, `response-headers` | Optional header policy objects. See below. |

With affinity, every reverse route used on the same frontend connection must
select the same configured origin host, port, and outgoing Host. Reuse does
not resolve the origin again. A different origin or a non-affine reverse
route receives 421; local routes may run between origin requests. The origin
must support HTTP/1.1 persistence. If it closes, the frontend also closes;
the proxy does not replay a request or silently replace connection-bound
authentication state. Leave `connection-affinity` at `false` on all reverse
routes of a host with mixed origins (e.g. WAPT API and proxycache), or when
an origin always closes. Existing configurations relying on connection-bound
upstream authentication must explicitly set it to `true` on their same-origin
reverse routes.

### Reverse proxy streaming and limits

The native asynchronous HTTP engine automatically streams eligible request
and response bodies with Content-Length or chunked transfer encoding,
independently of connection affinity. The former `stream-fixed-length`
setting is no longer needed or supported. WAPT declares its authorization
and upstream-request callbacks as headers-only, so they do not prevent
streaming. Body-dependent callbacks in applications embedding the native
proxy can still require buffered request processing. Both paths preserve the
original request body and Content-Encoding header without decoding, including
legacy WAPT inventories. Local application routes retain normal decompression.

The transport uses bounded in-memory pipes with backpressure, without
per-transfer threads or temporary spool files. Two optional listener settings
control user-space buffer sizes (in KiB):

| Setting | Default and meaning |
| --- | --- |
| `server.stream-buffer-kb` | `0` (auto): 32 for TLS listeners, 32-bit processes, or systems with unknown or at most 1 GiB RAM; otherwise 64. Sets both streaming pipe capacities and the HTTP output batch. Explicit values are powers of two from 32 to 1024. |
| `server.read-batch-kb` | `0` uses the resolved stream buffer size. An explicit value must be a multiple of 32 from 32 to 1024. Limits newly received data per HTTP processing batch on both frontend and upstream sockets. |

Auto-selection uses detected physical RAM, not container memory quotas.
These settings do not change kernel socket buffers or impose a hard RSS
or body size limit. `max-request-bytes` limits cumulative
request body bytes, excluding chunk framing and later WebSocket messages.
The listener and parser limits still apply (the native default maximum
individual HTTP chunk is 256 MiB). A large declared request can be rejected
before the body is read; an oversized later chunk may be rejected after
earlier bytes have reached the origin. Chunked bodies are decoded and
re-chunked as needed; trailers are not forwarded.

Buffered proxy request and response bodies have an independent 8 MiB limit;
streamed bodies are not subject to that buffered limit. Fixed-length and
chunked 206 Partial Content responses are streamed with the origin's range
headers, without applying the client's Range again. EOF-delimited origin
response bodies are not generally supported; configure the origin to send
Content-Length or chunked framing.

The WAPT sample sets `ServerKeepAliveTimeOut` to 60 seconds. Active reverse
proxy HTTP exchanges use it as an inactivity timeout based on transferred
bytes on both endpoints. A timeout before the final response headers yields
504; after headers have been sent, it aborts the transfer instead. Ordinary
HTTP keep-alive uses the native connection deadline, not a sliding inactivity
window. Successful WebSocket upgrades switch to the native bidirectional
relay; this HTTP exchange timeout does not govern the upgraded tunnel.
There are no per-route spool, response size, or timeout fields from the
older WAPT archive.

### Header policies and redirects

Request policies edit outbound reverse-proxy headers. Response policies
can also edit normal local route responses. Add this to a reverse route
or use the response part on a local route.

```hjson
request-headers: {
  X-Original-URI: "$request_uri"
}
response-headers: {
  Cache-Control: "private, no-store"
  X-Legacy-Header: null
  ?Referrer-Policy: strict-origin
}
```

A plain key replaces all existing values. A string array sets several
values. `null` removes the field. Prefix a key with `+` to append or
`?` to set it only if absent. For example, `+Set-Cookie` can add a
separate cookie field. Framing, connection, TLS identity, forwarding,
and authentication challenge headers belong to the proxy, with the verified TLS
request mappings described below as the only identity-name exception. Use
`send-remote-ip-response-header: true` instead of trying to set the reserved
`X-Remote-IP` identity header through response-header templates. When enabled,
the proxy removes every upstream spelling of that header (including underscore
aliases) and emits its own resolved address, also on WebSocket upgrades.
When disabled, upstream response headers are not filtered for this purpose. The response
`Server` field supports replacement and removal. Rewrite outbound Host
with `rewrite-host`.

| Runtime variable | Value |
| --- | --- |
| `$request_uri`, `$request_path`, `$request_method` | Original encoded request target with query, encoded path without query, and method. |
| `$http_host`, `$scheme`, `$strip_prefix` | Original HTTP authority, frontend scheme, and configured mount removed on this route. |
| `$remote_addr`, `$realip_remote_addr` | Resolved client address and actual TCP peer. |
| `$remote_user`, `$auth_scheme` | Identity and scheme from successful frontend HTTP authentication. |
| `$http_<field>` | Request field with underscores treated as hyphens, e.g. `$http_user_agent`. Missing or stripped values expand to empty. |
| `$ssl_client_verify` | `SUCCESS` for a verified frontend TLS client certificate, `NONE` on TLS without one; unavailable on cleartext. |
| `$ssl_client_s_dn` | Verified client certificate subject DN in RFC 2253 format (UTF-8). |
| `$ssl_client_i_dn` | Verified client certificate issuer DN in RFC 2253 format (UTF-8). |
| `$ssl_client_fingerprint` | Lowercase hexadecimal SHA-1 fingerprint of the verified DER client certificate. |
| `$ssl_client_serial` | Uppercase hexadecimal serial number of the verified client certificate, without separators. |

For example, the WAPT identity headers can be populated without a Pascal callback:

```hjson
request-headers: {
  X-Ssl-Authenticated: "$ssl_client_verify"
  X-Ssl-Client-Dn: "$ssl_client_s_dn"
  X-Ssl-Client-Sha1: "$ssl_client_fingerprint"
  SSL-Client-I-Dn: "$ssl_client_i_dn"
  SSL-Client-Serial: "$ssl_client_serial"
}
```

A field whose entire value is an unavailable TLS variable is omitted, rather
than sent empty. Other missing variables still expand to empty as before.
Incoming TLS identity assertions are stripped before applying the policy.
The reserved request names above, and `SSL-Client-Verify`, `SSL-Client-S-Dn`,
`SSL-Client-Fingerprint` (also with an `X-` prefix), may only be removed or
replaced by their corresponding single verified TLS variable. Underscore
aliases, arbitrary literals, other variables, append/default operations and
multiple values remain forbidden. TLS identity names remain reserved in
response policies. No certificate identity is sent unless explicitly configured.


Single variables can be written as `$name`. Use `${name}` to mark a
boundary within a quoted string and `$$` for a literal dollar sign.
Treat headers and request targets as client input. The proxy validates
expanded values, including control characters and size limits. Interim
responses, unmatched requests, and TLS or parser failures have no route
response policy.

This route moves an old path to a fixed destination. Insert it before
the fallback in the corresponding host's route file.

```hjson
{
  path: "/old/*"
  redirect: "https://repo.example.org${request_uri}"
  return-status: 308
  require-client-certificate: false
}
```

A redirect target starts with one slash or uses a fixed HTTP(S) scheme
and authority. Variables can appear in the path or query. The redirect
owns its `Location` field, so its header policy cannot modify that field.

### Caching and other native handlers

Local file serving and cached HTTP(S) sources are for GET/HEAD resources.
Use reverse proxying for WAPT application traffic and personalized
responses. `cache-control-max-age-sec` controls the cache directive
returned to clients. Internal cache settings are independent.

| Field | Role |
| --- | --- |
| `mem-cache.max-size-kb`, `mem-cache.timeout-sec` | In-memory threshold per resource and lifetime. Route values inherit the main file with `-1` and disable route memory caching with `0`. Main defaults are 4 KiB and 900 seconds. |
| `mem-cache.ignore-csv`, `mem-cache.force-csv` | Path patterns that exclude a file from memory caching or make it eligible regardless of its size. Ignore wins. |
| `disk-cache.path`, `disk-cache.timeout-sec` | Cached HTTP download directory and lifetime. Default directory is `proxycache` under the executable directory. Nonpositive route lifetime inherits the main setting, normally 14400 seconds. These fields do not set a disk quota. |
| `http-keep-alive`, `http-head-cache-sec`, `http-direct-get-kb`, `http-limit-per-second` | Cached HTTP origin keep-alive, HEAD metadata lifetime, blocking GET threshold, and optional background transfer rate. Defaults are 30 seconds, 60 seconds, 16 KiB, and no rate cap. |
| `options` | Route flags, such as `no-folder-html-index`, `no-sub-folder`, and `publish-sha-256` for local files. |

Disk caching applies to cached HTTP resources. Its inherited
`max-size-kb`, `ignore-csv`, and `force-csv` fields do not enforce disk
quotas or disk filters. A zero route `disk-cache.timeout-sec` inherits
the main setting.

For broader native proxy options, see `THttpProxyUrlSettings`,
`THttpProxyUrlOption`, `THttpProxyMem`, `THttpProxyDisk`, and
`THttpProxyServerMainSettings`. WAPT converts published RTTI names to
kebab-case, including nested configuration and flag names.
[Native implementation](../../src/net/mormot.net.proxy.pas)

CGI and FastCGI are optional inherited handlers. Leave `reverse-proxy`
off for these routes. A CGI source such as `cgi:///opt/wapt/cgi-bin`
executes scripts under the frontend's OS account. Keep executable
directories separate from repositories and uploads. CGI fields include
`cgi-interpreter`, `cgi-extensions`, `cgi-timeout-sec`,
`cgi-max-processes`, and `cgi-max-output-kb`. FastCGI can use
`fcgi://127.0.0.1:9000/var/www` or
`fcgi://unix:/run/php-fpm.sock:/var/www`, with optional
`fast-cgi-index`, `fast-cgi-timeout-sec`, or the `fast-cgi-wsgi` route
flag. The regular WAPT ACL and client-certificate defaults still apply.
The native defaults are 60 seconds for each CGI/FastCGI timeout,
32 CGI processes per route, and 16384 KiB of buffered CGI output per
process. A CGI saturation limit returns `503`; a timeout returns `504`.

## 6. Diagnose a request

Use `waptserver --check <main-file>` to verify the route and TLS configuration
without binding. If preprocessing is enabled at startup, pass the same
`--preprocess` and `--define` arguments to the check. See [running as a service](README.md#run-as-a-service)
for working-directory and launch instructions.

Start with the exact DNS name and port. Use `curl --resolve` for local
tests rather than overriding Host alone. Check TLS before comparing HTTP
statuses. Then identify the selected host, the first route that matches,
and whether the response came from the proxy or the origin.

| Symptom | Check |
| --- | --- |
| Startup exits | Main-file shape, certificate and route file paths, config keys, readable credentials, port availability, and at least one enabled route per host. |
| TLS fails before an HTTP response | SNI name or alias, CA and certificate chain, mandatory client certificate, or a pending ACME host. |
| `400` | Invalid request target or Host syntax, malformed header, disallowed upgrade, or invalid expanded redirect. |
| `401` | Missing verified client certificate on a protected route, or missing/invalid HTTP credentials. Check the `WWW-Authenticate` challenge for HTTP auth. |
| `403` | Source path restriction, IP ACL, reject pattern, explicit deny, or a provider that cannot satisfy its security requirements. |
| `404` / `405` | No matching route or file, or the selected route or handler disallows the method. Check declaration order. |
| `413` / `501` | Body too large, or an unsupported operation such as a Range request on the default reverse route. |
| `421` | Host disagrees with the DNS name negotiated by SNI, or the reverse route is incompatible with the existing connection affinity. |
| `502` / `503` / `504` | Origin failure, an admission limit, or a timeout before the response headers. Check origin reachability and handler logs. |

For ACME, verify that public TCP port 80 reaches the challenge listener
and that the domain JSON, host names, PEM destinations, and keystore
permissions agree. An inactive token returning `404` confirms the HTTP
listener path. The [loopback issuance test](test_acme_first_issuance.py)
exercises an active challenge and verifies the host's mTLS policy after
activation.
