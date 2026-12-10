# WAPT proxy configuration guide

The `waptserver` sample terminates HTTPS, verifies WAPT client certificates,
serves local files and forwards requests to an existing WAPT HTTP origin.
It is a reverse proxy, not a replacement for the WAPT application server.

This guide describes the command line and route settings available in
this sample. HJSON is used throughout for human-edited configuration.
See the [README](README.md) for build instructions and the
[wapt-routes.example.hjson](wapt-routes.example.hjson) file for a six-route
starting configuration.

- [Tutorial](#tutorial)
  - [Start and test the frontend](#1-start-and-test-the-frontend)
  - [Serve files from a local repository](#2-serve-files-from-a-local-repository)
  - [Forward requests to WAPT](#3-forward-requests-to-wapt)
  - [Restrict access and deny a location](#4-restrict-access-and-deny-a-location)
  - [Enable Socket.IO and tune request handling](#5-enable-socketio-and-tune-request-handling)
  - [Add response headers](#6-add-response-headers)
- [Reference](#reference)
  - [Command line](#command-line)
  - [Route file format](#route-file-format)
  - [Routing and access control](#routing-and-access-control)
  - [Source selection and transport](#source-selection-and-transport)
  - [File serving and cached HTTP sources](#file-serving-and-cached-http-sources)
  - [Cache objects](#cache-objects)
  - [Route options flags](#route-options-flags)
  - [CGI and FastCGI](#cgi-and-fastcgi)
  - [ACME HTTP-01 and HTTPS redirects](#acme-http-01-and-https-redirects)
  - [Listener settings and limitations](#listener-settings-and-limitations)

## Tutorial

### 1. Start and test the frontend

From the mORMot checkout, build the executable as described in the README.
For these examples, assume:

- the WAPT origin is listening on `127.0.0.1:8080`;
- `server-cert.pem` and `server-key.pem` are the HTTPS listener certificate
  and private key, with a certificate valid for `localhost`;
- `repo-cert.pem` and `repo-key.pem` identify the second host, `repo.example.org`;
- `client-ca.pem` contains the CA certificates used to verify WAPT clients;
- `server-ca.pem` is the CA that issued the listener certificate;
- `agent-cert.pem` and `agent-key.pem` are a valid WAPT client certificate
  and its private key.

Prepare the sample folders and make a working copy of the configuration:

```sh
mkdir -p wapt-static wapt-repository/wapt-host
printf 'public file\n' > wapt-static/hello.txt
printf 'protected file\n' > wapt-repository/wapt-host/hello.txt
cp ex/http-server-wapt/{waptserver,wapt-routes,public-routes}.example.hjson .
```

Start the proxy in the foreground:

```sh
ex/http-server-wapt/waptserver waptserver.example.hjson
```

Use a second terminal to make requests:

```sh
# Public health check (the WAPT origin must answer /ping).
curl -i --cacert server-ca.pem https://localhost:8443/ping

# Public file: 200.
curl -i --cacert server-ca.pem https://localhost:8443/static/hello.txt

# Protected file without a certificate: 401.
curl -i --cacert server-ca.pem https://localhost:8443/wapt-host/hello.txt

# Same file with a verified certificate: 200.
curl -i --cacert server-ca.pem --cert agent-cert.pem --key agent-key.pem \
  https://localhost:8443/wapt-host/hello.txt

# The explicit deny route: 403, even with a valid certificate.
curl -i --cacert server-ca.pem --cert agent-cert.pem --key agent-key.pem \
  https://localhost:8443/wapt-host/Packages
```

The listener requests a client certificate during the TLS handshake, but
allows clients without one to reach public routes. A presented but
untrusted certificate fails the TLS handshake instead of receiving an HTTP
status. Keep server-certificate validation enabled in `curl`; the client CA
and the server CA are not necessarily the same.

Press Enter in the proxy terminal to stop it. Edit `wapt-routes.example.hjson` and
restart to apply changes. There is no configuration reload command in this
sample.

The HJSON snippets below are individual route objects: add them to the
array or replace the corresponding sample route. Do not append a second
route with the same path pattern. Separate entries with newlines; no
commas are needed between objects. Put specific and deny rules before
broad rules; keep the `/*` fallback last.

### 2. Serve files from a local repository

To expose a public directory under `/static/`, use a subtree pattern and
`strip-prefix` with an existing local directory as the source:

```hjson
{
  path: /static/*
  strip-prefix: /static
  source: ./wapt-static
  methods: [get, head]
  require-client-certificate: false
  options: [no-folder-html-index]
}
```

`/static/hello.txt` serves `./wapt-static/hello.txt`. The route prefix is
removed. Relative paths are resolved from the process working directory,
not the location of the configuration file. Disable directory listings unless
they are intentionally public.

For a protected WAPT repository, keep the full request path by omitting
`strip-prefix`:

```hjson
{
  path: /wapt-host/*
  source: ./wapt-repository
  require-client-certificate: true
  options: [no-folder-html-index]
}
```

`/wapt-host/hello.txt` maps to `./wapt-repository/wapt-host/hello.txt`.
Omitted `methods` defaults to GET and HEAD. Client certificate
authentication is also enabled by default; it is written explicitly here for clarity.

For a single fixed local file instead of a folder, use `serve-file`:

```hjson
{
  path: /downloads/notice.txt
  source: ./wapt-static/hello.txt
  serve-file: true
  require-client-certificate: false
}
```

This sends the configured file for GET or HEAD. The path is not a directory
alias, and directory/cache options for folder routes do not apply to this
special handler. Only expose files intended for the selected audience.

### 3. Forward requests to WAPT

A public health check can be forwarded without a client certificate:

```hjson
{
  path: /ping
  methods: [get, head]
  source: http://127.0.0.1:8080
  reverse-proxy: true
  require-client-certificate: false
  forward-ssl-auth: true
}
```

For the rest of the WAPT application, use a protected fallback:

```hjson
{
  path: "/*"
  methods: [get, head, post, put, delete, patch, options]
  source: http://127.0.0.1:8080
  reverse-proxy: true
  require-client-certificate: true
  forward-ssl-auth: true
}
```

`reverse-proxy` selects the native reverse proxy. The full request path
and query string are forwarded under the origin's base path by default.
For example, `/ping?check=1` is sent to the origin as `/ping?check=1`.
To mount an origin below a public prefix without passing that prefix on,
set `strip-prefix` explicitly. For example:

```hjson
{
  path: /api/*
  strip-prefix: /api
  source: http://127.0.0.1:8080
  reverse-proxy: true
}
```

This sends `/api/status?check=1` to the origin as `/status?check=1`.
The client certificate is still required by default.

Every reverse route automatically sends forwarding headers derived from
the frontend request, including the resolved remote address and original
HTTP authority. The original User-Agent and Host are preserved. Set
`rewrite-host: true` if the origin needs its configured authority instead.
This does not change the dial address or TLS SNI.

For WAPT application routes, enable `forward-ssl-auth` to send verified
certificate identity. The backend should be reachable only by trusted
components: direct access to an origin that trusts these headers could
bypass frontend authentication.

In this sample an async upstream must be plain HTTP over TCP, without
credentials in the URL. The client-to-frontend connection remains HTTPS.
Do not confuse `reverse-proxy: true` with the native cached HTTP source
(`reverse-proxy: false`), which serves GET/HEAD resources rather than relaying
WAPT API requests.

### 4. Restrict access and deny a location

Combine a verified client certificate with an IP allowlist for a private
location. For example, allow only requests from IPv4 loopback or the
specified management subnet (replace it with your own):

```hjson
{
  path: /admin/*
  source: http://127.0.0.1:8080
  reverse-proxy: true
  require-client-certificate: true
  forward-ssl-auth: true
  allowed-ips: "127.0.0.1,192.0.2.0/24"
  methods: [get, head, post]
}
```

The IP check uses the actual TCP peer, not an incoming `X-Forwarded-For`
header. If both restrictions are configured, both must pass. Test from an
allowed address with and without a certificate; with no certificate the
expected result is `401`. An address outside the allowlist gets `403`.

For a location that must never be exposed, use a return handler, including
all supported methods so that every such request receives the chosen status:

```hjson
{
  path: /wapt-host/Packages*
  methods: [get, head, post, put, delete, patch, options]
  return-status: 403
  require-client-certificate: false
}
```

Put this rule before `/wapt-host/*`. Its pattern matches every path
starting with `/wapt-host/Packages`. `require-client-certificate: false`
allows anonymous requests to receive the same denial, instead of an earlier
`401`. To deny only that exact path, remove the trailing `*`.

Case-insensitive matching is useful when an origin treats names without
regard to case. For example `(?i)/wapt-host/Packages*` also blocks
`/WAPT-HOST/packages`. The `(?i)` prefix is a configuration marker, not
part of the request URI. Keep access rules consistent with the origin's
case-sensitivity policy.

### 5. Enable Socket.IO and tune request handling

A Socket.IO location must allow HTTP polling as well as WebSocket upgrades:

```hjson
{
  path: /socket.io/*
  methods: [get, post, options]
  source: http://127.0.0.1:8080
  reverse-proxy: true
  require-client-certificate: true
  forward-ssl-auth: true
  websocket: true
}
```

If the origin supports the corresponding Engine.IO protocol version, you
can check polling (this is not a WebSocket test):

```sh
curl -i --cacert server-ca.pem --cert agent-cert.pem --key agent-key.pem \
  'https://localhost:8443/socket.io/?EIO=4&transport=polling'
```

Use a compatible Socket.IO client to test upgrades and application-level
messages. The frontend permits the upgrade, but does not implement the
Socket.IO protocol itself.

On an async HTTP route, set `max-request-bytes` to bound request bodies and
`allow-range` to permit forwarding range requests. For example, add these
fields to the protected fallback from step 3:

```hjson
{
  path: "/*"
  methods: [get, head, post, put, delete, patch, options]
  source: http://127.0.0.1:8080
  reverse-proxy: true
  require-client-certificate: true
  forward-ssl-auth: true
  max-request-bytes: 10485760
  allow-range: true
}
```

The example limit is 10 MiB. The native route limit applies to all source
modes. An oversized declared Content-Length gets `413` before `100 Continue`,
body allocation or connecting upstream. For chunked uploads the parser rejects
as soon as the cumulative declared chunk sizes exceed the effective limit,
without reading the oversized chunk. The smallest positive listener limit,
route limit and applicable transport limit wins. Buffered reverse routes
(including the chunked fallback) are still capped at 8 MiB per body; the route
limit does not change the independent response cap. The limit counts HTTP body
bytes, not headers, chunk framing or subsequent WebSocket messages.
A Range header on an async route with `allow-range: false` gets `501`. With
`allow-range: true`, the origin determines whether to return partial content.
This setting does not control local-file range handling or cached downloads.

### 6. Add response headers

Use the native `request-headers` and `response-headers` route policies to
set, remove, append or default end-to-end headers. The following replaces the `/ping`
route from step 3:

```hjson
{
  path: /ping
  source: http://127.0.0.1:8080
  reverse-proxy: true
  require-client-certificate: false
  forward-ssl-auth: true
  request-headers: {
    X-Application: wapt
    X-Original-URI: $request_uri
    X-Original-Agent: $http_user_agent
    Referer: null
  }
  response-headers: {
    Cache-Control: no-store
    ?X-Content-Type-Options: nosniff
    X-Legacy-Header: null
    Server: null
  }
}
```

Both settings are objects. A string replaces all existing lines with the
same case-insensitive field name (an empty string is an empty field value).
`null` removes all existing lines; an array of strings replaces them with
one separate line per item. An empty array also removes the field. Prefix a
name with `+` to append values or `?` to set them only if the field is absent.
These operators require a string or a nonempty string array; even an existing
empty field counts as present. Conflicting operations on the same field are
rejected, irrespective of name case or object ordering. Control characters
(including CR/LF), invalid names, non-string array elements and reserved fields
are rejected during configuration. Templates are compiled at startup.
Check the resulting headers with:

```sh
curl -i --cacert server-ca.pem https://localhost:8443/ping
```

## Reference

The sample implements WAPT-specific fields in
[`waptproxy.pas`](waptproxy.pas), on top of the published properties of
`THttpProxyUrlSettings`, `THttpProxyMem` and `THttpProxyDisk` in
[`mormot.net.proxy.pas`](../../src/net/mormot.net.proxy.pas). The reference
includes all published native route and WAPT-specific settings.
Availability depends on the selected source type.

### Command line

```text
waptserver <waptserver.hjson> [--schannel]
```

The top-level `server` object accepts the published listener settings,
including `port`, `thread-count`, `options`, `log` and `trusted-proxies`.
Global cache and CGI settings belong alongside `server`. Put TLS files in
each member of `hosts` as shown in [the example](waptserver.example.hjson).

| Host setting | Meaning |
| --- | --- |
| `names` | Exact DNS names and aliases. Names are case-insensitive and must be unique across the listener. |
| `routes-file` | Ordered routes belonging to this host. Relative filenames resolve next to the main configuration. |
| `certificate-file`, `private-key-file` | OpenSSL server certificate chain and key. Relative credential paths resolve next to the main configuration. |
| `private-key-password` | Optional password for an encrypted server key. Restrict access to configuration containing passwords. |
| `optional-client-certificates`, `ca-certificates-file` | Request a client certificate and verify it against this host's CA. Use this for hosts with both public and protected routes. |
| `require-client-certificates` | Require a verified certificate for every connection to this host, including requests to public routes. Mutually exclusive with optional mode. |

The WAPT sample uses OpenSSL for its certificate subject formatting. By default the listener uses OpenSSL. On Windows, `--schannel` selects the native
SChannel backend, with a PFX containing the host key and certificate instead
of PEM certificate/key files (omit `private-key-file`). Its existing client-certificate mode requires Windows 7 or later.

Applications can call `ReloadHostCertificate(index)` after replacing the
configured files. A successful reload applies to new handshakes. Active
connections retain the credential they selected. A failed credential build
leaves the previous credential available. Serialize configuration changes and
reload workers with Start/Stop. OpenSSL virtual hosts share listener-wide TLS
protocol/cipher/group settings; certificate and client trust policy are selected
per host. OpenSSL session resumption and renegotiation are disabled on these
listeners to avoid carrying credentials across names or generations. SChannel
requests non-resumable credentials using SCH_CRED_DISABLE_RECONNECTS; verify
that behavior on the target Windows version.

### Route file format

The usual format is an HJSON array containing route objects. The underlying
loader also accepts one object. At least one enabled route is required.
HJSON allows comments, unquoted property names and string values, and
omitted commas between newline-separated entries. mORMot also accepts
compact unquoted arrays such as `[get, head]`. Use `#` for comments.
Quote values that could be interpreted as syntax or a different type:
for example, `path: "/*"` (otherwise a comment),
`allowed-ips: "127.0.0.1,192.0.2.0/24"` (one CSV string, not separate
values), or a string that looks like a number, boolean or `null`. Ordinary
paths, URLs and enum names do not need quotes.
The native `JsonNormalizeFromFile()` normalizes JSON, JSONC, JSON5 and
HJSON regardless of extension before route validation. In this
sample, property names and option flags use mORMot RTTI `scKebabCase`;
HTTP method names are short strings. Unknown properties, methods and flags
are rejected. Disabled entries are skipped. The old WAPT archive syntax is
not accepted.

Kebab-case is an application convention, not a default of the generic
`mormot.net.proxy` unit. Native proxy settings retain their original Pascal
RTTI names unless the application explicitly selects another convention.
For human-edited configuration files, choosing a consistent naming style
at application startup is good practice. The WAPT sample opts in from
`waptproxy.pas`:

```pascal
Rtti.ByClass[TWaptRouteSettings].Props.NameChangeCase(
  scKebabCase, {NestedClasses=}true, {NestedEnums=}true);
```

This includes inherited route properties, nested cache settings and set
values (e.g. `hpoNoFolderHtmlIndex` becomes `no-folder-html-index`).
Other applications can use their own settings class (or the native
`THttpProxyUrlSettings` class) and select their preferred convention.
Because nested class and enum/set RTTI is shared process-wide, perform
this registration once, before loading settings or starting worker
threads, and keep it consistent throughout the application. Without
this opt-in, use Pascal property names such as `StripPrefix` and
original RTTI set names such as `hpoNoFolderHtmlIndex`.

For example, the following is a minimal file containing a single public
static route (the directory must exist):

```hjson
[
  {
    path: /static/*
    strip-prefix: /static
    source: ./wapt-static
    require-client-certificate: false
    options: [no-folder-html-index]
  }
]
```

Use property names and enum values as listed below. An omitted setting
retains its default; `[]` for a set means no flags or methods. Each route
is independent. In particular, authentication, method lists and header
policies are not inherited from the `/*` fallback. Listener-wide options
are not accepted as top-level configuration in this sample.

### Routing and access control

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `path` | String | Required | Exact or glob pattern on the normalized request path. See the table below. |
| `strip-prefix` | String | Empty | Remove a literal leading path segment (or segments) before source dispatch. Empty retains the full request path. |
| `methods` | String array | `[get, head]` | Allowed HTTP methods. Explicitly list all needed methods, including POST and OPTIONS for the relevant APIs. |
| `require-client-certificate` | Boolean | `true` | Requires a verified TLS client certificate; anonymous requests receive `401`. The WAPT sample overrides the native default. |
| `allowed-ips` | String (CSV) | Empty | Allows all TCP peers when empty; otherwise a comma-separated list of IPv4 addresses/CIDRs or `::1` (IPv6 loopback). A nonmatching peer receives `403`. Arbitrary IPv6 ranges and hostnames are not supported. |
| `reject-csv` | String (CSV) | Empty | Rejects matching names/globs on the URI-decoded routed path with `403`; e.g. `"*.secret,*.tmp"`. Applies before the source handler. |
| `disabled` | Boolean | `false` | Skip this route when loading the file. Other patterns may then match the path. |

Supported `methods` values:

| Value | HTTP method |
| --- | --- |
| `get` | GET |
| `head` | HEAD |
| `post` | POST |
| `put` | PUT |
| `delete` | DELETE |
| `patch` | PATCH |
| `options` | OPTIONS |

Local folders, single-file handlers and cached HTTP sources only serve GET
and HEAD; a broader method list does not add write support. The reverse
proxy and CGI/FastCGI routes can dispatch the other configured methods.
A return handler can deny any of the listed methods. Unsupported methods
receive `405`.

Path patterns use the native `TMatch` glob engine, not regular expressions:

| Pattern | Matching behavior |
| --- | --- |
| `/ping` | Exactly `/ping`, without the query string. |
| `/route/*` | `/route/` and its descendants; not `/route` or `/route2`. |
| `/wapt-host/Packages*` | Any path starting with `/wapt-host/Packages`. |
| `/wapt/*.json` | Paths starting with `/wapt/` and ending in `.json`. `*` can span slashes. |
| `/file?.txt` | One byte in place of `?`, e.g. `/file1.txt`. |
| `(?i)/wapt/*.json` | Same glob, ignoring ASCII letter case. `(?i)` also works on exact paths. |
| `/*` | All paths, including `/`. |

After the optional `(?i)` marker, patterns start with `/` and contain
letters, digits, `/`, `.`, `_`, `-`, `~`, `*` (any sequence of bytes) or
`?` (one byte). The marker is removed at configuration time; URL decoding
never interprets it as a directive.

The first matching rule in the array wins. Put exact paths, explicit denies
and narrower rules before overlapping broader patterns, then `/*` last.
There is no automatic longest-prefix or exact-match priority. Once both host and path
match, method and access checks apply to that rule: a denial or `405`
never falls through to another rule. If no rule matches, the router
returns `404`. Identical host/path pairs are rejected at startup (host
patterns are compared without regard to ASCII case).

In the multi-host configuration, TLS selects one host and its ordered route
table. Each HTTP request must have a valid Host matching the negotiated DNS
name, including requests on a reused connection. The comparison ignores
ASCII case and an optional port. A mismatch returns 421 and closes the
connection. Aliases share routes and credentials but each request uses its
negotiated name. Configure an explicit `/favicon.ico` route if needed.

The generic flat route loader still supports a per-route `host` glob.
A virtual host's route file must omit that field.


When specified, `strip-prefix` must be a nonempty literal leading segment
of the pattern
(without wildcards or a trailing slash), matching its configured spelling.
For example `/static` is valid for `/static/*`, but `/stat` is not. It may
also equal an exact pattern. The prefix is removed only after selection;
matching always uses the full normalized path. The remaining encoded
request target and query are preserved for HTTP reverse forwarding.

The router validates the request path before selection. Malformed request
targets or invalid percent escapes return `400`; forbidden path components
(e.g. traversal segments, repeated slashes, encoded separators or NUL bytes)
return `403`. An encoded dot within an ordinary filename is decoded for
matching, including `reject-csv` checks. Dot segments remain forbidden after
decoding. Route access restrictions are checked before the request reaches
its handler.

### Source selection and transport

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `source` | String | Empty | Required except for a `return-status` or `redirect` handler. Existing local folder, HTTP(S) resource URL, CGI/FastCGI URI, or fixed file. Reverse WAPT routes accept only plain HTTP TCP origins without URL credentials. |
| `reverse-proxy` | Boolean | `false` | Select the native reverse proxy for an HTTP origin instead of the cached GET/HEAD resource handler. |
| `rewrite-host` | Boolean | `false` | Replace the original HTTP Host with the configured origin authority. By default the original Host is preserved when present. Does not change the connection address or TLS SNI. |
| `stream-fixed-length` | Boolean | `false` (forced `true` on reverse routes) | Native streaming selector. The WAPT configuration overrides this field on every reverse route; setting it to `false` does not disable streaming here. |
| `serve-file` | Boolean | `false` | With `reverse-proxy: false`, treat `source` as one fixed file, served on GET/HEAD. |
| `host` | String | Empty | Legacy flat configurations only. Omit in a virtual host route file. |
| `return-status` | Integer | `0` | Without redirect, return a native HTTP error in `400..599`. With redirect, accept `301`, `302`, `303`, `307`, `308`; zero defaults to `302`. Cannot be combined with `source`, `serve-file` or `reverse-proxy`. |
| `redirect` | String | Empty | Native redirect target with compiled variables. Absolute path or HTTP(S) URL with a fixed authority. |
| `forward-ssl-auth` | Boolean | `false` | On reverse routes, generate trusted WAPT certificate identity headers from the frontend connection. |
| `websocket` | Boolean | `false` | Permit WebSocket upgrades on reverse routes. A disallowed or non-WebSocket upgrade gets `400`. The origin must support the upgrade. |
| `allow-range` | Boolean | `false` | Allow Range request headers on reverse routes; otherwise a Range request gets `501`. Does not affect other source types. |
| `max-request-bytes` | Integer (64-bit), bytes | `0` | Native per-route request body limit, including cumulative chunked uploads. Excess gets `413` before reading the oversized body or chunk. Zero/negative disables only the route-specific limit; smaller listener and transport limits still apply. |
| `request-headers` | Object | Empty | Set, remove, append or default end-to-end upstream headers on native reverse routes. |
| `response-headers` | Object | Empty | Set, remove, append or default downstream headers, including on regular local responses. |

Source modes:

| Configuration | Handler |
| --- | --- |
| `reverse-proxy: true`, `source: http://127.0.0.1:8080` | WAPT reverse proxy: forwards HTTP methods, supports streaming and optionally WebSocket upgrades. |
| `source: ./wapt-static` | Serve files from a local folder (GET/HEAD). |
| `source: https://repo.example.org/files` | Native cached HTTP(S) resource proxy (GET/HEAD). Uses separate cache settings, not the WAPT reverse transport policy. |
| `serve-file: true`, `source: ./notice.txt` | Fixed file (GET/HEAD). |
| `return-status: 403` | Native error response; method and access rules still apply. |
| `redirect: /console/`, `return-status: 308` | Native redirect, no source required. |
| `source: fcgi://127.0.0.1:9000/var/www` | Native FastCGI application (see [CGI and FastCGI](#cgi-and-fastcgi)). |
| `source: cgi:///var/www/cgi-bin` | Native CGI executable folder (see security warning below). |

All native reverse routes generate the following upstream request headers,
independently of `forward-ssl-auth`:

| Header | Value |
| --- | --- |
| `X-Real-IP` | Resolved remote IP from the request context. |
| `X-Forwarded-For` | The same resolved IP; no incoming chain is appended. |
| `X-Forwarded-Proto` | `http` or `https` from the frontend connection. |
| `X-Forwarded-Host` | Original HTTP Host, including an explicit port, when present. |
| `X-Forwarded-Port` | Original authority port, defaulting to 80 or 443 for the frontend scheme. |
| `X-Forwarded-Prefix` | Removed configured route mount, when nonempty. |

The proxy preserves the original User-Agent when supplied. Incoming
forwarding and identity headers are stripped. The default remote IP is
the socket peer (including a loopback fallback for an empty local IP).
If an application explicitly configures the native server's
`RemoteIPHeader`, its resolved value is used instead. Configure such a
header only behind a trusted ingress that replaces it with a single
client IP; the header is not a trust or CIDR validation mechanism.
The WAPT sample leaves it unset. IP ACLs continue checking the actual
TCP peer.

`forward-ssl-auth` adds only the following WAPT certificate headers:

| Header | Value |
| --- | --- |
| `X-Ssl-Authenticated` | `SUCCESS` for a verified client certificate, `NONE` for an anonymous TLS peer. |
| `X-Ssl-Client-Dn` | Verified certificate subject in nginx-compatible RFC 2253 form; only for verified clients. |
| `X-Ssl-Client-Sha1` | SHA-1 fingerprint of the verified DER client certificate; only for verified clients. |

The fingerprint identifies the client for WAPT compatibility; certificate
verification itself is performed by the TLS provider. The native async
proxy strips incoming identity assertions even when `forward-ssl-auth` is not
enabled. By default the outbound `Host` is the original HTTP authority;
`rewrite-host: true` substitutes the configured origin authority.

Both policies accept end-to-end fields such as `Cache-Control`, `Pragma`,
`Strict-Transport-Security`, `Content-Security-Policy`, `Referer`, and
`Set-Cookie`. A string now **replaces** an existing field instead of appending
another copy, including for previously supported WAPT response headers.

The policy object supports these operations:

```hjson
response-headers: {
  Cache-Control: no-store
  X-Legacy-Header: null
  X-Example: ["one", "two"]
  +Set-Cookie: proxy=1; Path=/; Secure; HttpOnly
  ?Referrer-Policy: strict-origin-when-cross-origin
}
```

Supported runtime variables (case-sensitive, available in both policies):

| Variable | Value |
| --- | --- |
| `$remote_addr` | Existing resolved client IP (`Ctxt.RemoteIP`). |
| `$realip_remote_addr` | Actual TCP peer IP; empty if unavailable. |
| `$http_host` | Original parsed HTTP authority, including its port if supplied. |
| `$scheme` | Frontend `http` or `https`. |
| `$request_uri` | Original request target including query, before prefix stripping. |
| `$request_path` | Original encoded path without query; not nginx's normalized `$uri`. |
| `$request_method` | Original HTTP method. |
| `$strip_prefix` | The effective configured mount prefix, if any. |
| `$http_<field>` | Original frontend field, e.g. `$http_user_agent` or `$http_x_request_id`. |

Variable names use ASCII letters, digits and underscores (not a leading digit).
`$http_<field>` maps underscores to hyphens and looks up the name without
regard to case. If repeated, the first parsed field value is used; absent
fields expand to the empty string. Reverse proxy exchanges resolve referenced
header slices before any header edits/callbacks. For non-empty `$http_*`
values, the snapshot retains a managed reference to the original input header
block (which may contain sensitive fields), without copying individual values
or the block. Only referenced fields can be expanded. On local responses, lookup uses
the request context at response time (so explicit application edits to it
are visible). `$http_host` uses the parser's original authority. Header names
mapped by `$http_*` must be at most 248 bytes.

Simple variables can be unquoted in HJSON (`X-Original-URI: $request_uri`).
Use quoted strings for `${variable}` with explicit boundaries, e.g.
`"${scheme}://${http_host}${request_uri}"`. `$$` is a literal dollar sign;
ordinary braces are literal except within `${...}`. For HJSON values with
structural punctuation, use quotes. The plain route JSON normalizer does
not perform configuration-time substitutions; this runtime syntax is separate
from the optional `mormot.core.fmt` preprocessor.

Redirects use the same compiled variable syntax, for example:

```hjson
{
  host: wapt.example.org
  path: /*
  redirect: "https://wapt.example.org$request_uri"
  return-status: 308
  require-client-certificate: false
  methods: [get, head, post, put, delete, patch, options]
}
```

The target must start with a single `/` or have a fixed HTTP(S) scheme
and authority. No scheme-relative URL, dynamic authority, whitespace or
backslash is permitted. Variables may follow a literal path/query boundary;
`$request_uri` or `$request_path` may follow the fixed authority directly.
The expanded target is revalidated and size-limited; invalid expansion
returns `400`. A redirect owns its single `Location` header, so its response
policy cannot set, append, default or remove `Location`. Other response
policies, method checks and ACLs still apply. Redirects use normal request
dispatch, not an early response before body reception.

Unknown fixed variable names or malformed variable syntax are errors. Expanded
values are checked again for control characters and header size. Values from
`$http_*`, `$http_host` and `$request_uri` may be client-controlled or sensitive;
never echo authorization headers, cookies or secret query parameters to an
untrusted client, and do not use arbitrary headers as verified identity.

The proxy owns framing, connection, encoding and Host fields, WebSocket
negotiation, generated forwarding and certificate identity headers (including
underscore aliases). These cannot be configured. `Content-Type`, `Date`,
`Last-Modified`, `Content-Range`, `Accept-Ranges`, `WWW-Authenticate` and
`X-Powered-By` are also reserved because some transports generate them.
`Server` is response-only and supports set/remove (not append/default); null
removes the upstream header and suppresses the regular server-generated
header. `rewrite-host` remains the way to change upstream Host handling. WAPT certificate forwarding remains unchanged.

Request policy runs after native filtering and forwarding, before existing
Pascal callbacks. Response policy runs before the existing downstream callback
on buffered and streaming reverse responses; a final validation still checks
framing and representation invariants. Regular local responses, header-time
rejections after a route is associated with the request, and proxy-generated
gateway errors receive the route policy too. Interim 100/103 responses, unmatched requests, parser/TLS failures,
and explicit application chunked-response APIs are outside this policy.
A failed expansion on an already failing gateway response leaves the original
safe error intact. This is not a listener-wide header configuration.

### File serving and cached HTTP sources

The following native settings are inherited by the WAPT route loader. Most
apply to the cached GET/HEAD resource handler or file serving, not to the
async reverse proxy. Do not use the cache as a substitute for forwarding
WAPT application requests or personalized/authenticated HTTP responses.

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `options` | Enum array | `[]` | Native flags listed in [Route options flags](#route-options-flags). |
| `cache-control-max-age-sec` | Integer, seconds | `0` | Add a `Cache-Control: max-age=...` policy to native file responses; zero disables this setting. This is separate from the proxy's internal caches. |
| `http-keep-alive` | Integer, seconds | `30` | Keep-alive value used by the cached HTTP origin client, not the async WAPT relay's inactivity timeout. |
| `http-head-cache-sec` | Integer, seconds | `60` | Memory cache lifetime for cached HTTP origin HEAD metadata; zero disables it. |
| `http-direct-get-kb` | Integer, KiB | `16` | Cached HTTP download threshold below which a blocking GET is used rather than a background file download. Unknown sizes or resources without a cache filename can also use direct GET. |
| `http-limit-per-second` | Integer, bytes/second | `0` | Optional rate limit for background cached HTTP origin downloads; zero disables it. Not an async reverse proxy bandwidth limit. |
| `mem-cache` | Object | Inherit | Per-route in-memory file/resource cache settings (see below). |
| `disk-cache` | Object | Inherit | Per-route on-disk cached HTTP resource settings (see below). |

### Cache objects

`mem-cache` and `disk-cache` are nested objects, not booleans. The
following settings belong to `THttpProxyMem` and are also published by its
`THttpProxyDisk` subclass:

| Member | Type | Default | Description |
| --- | --- | --- | --- |
| `max-size-kb` | Integer, KiB | `-1` | In-memory cache size threshold per resource (negative inherits the server default of 4 KiB; zero disables the route memory cache). Not an aggregate memory limit. See disk-cache caveat below. |
| `timeout-sec` | Integer, seconds | `-1` | In-memory cache lifetime (negative inherits the server default of 900 seconds; zero disables the route memory cache). For disk cache, a nonpositive value inherits the configured default of 14400 seconds. |
| `ignore-csv` | String (CSV) | Empty | File names/globs excluded from native in-memory file caching, e.g. `"*.tmp,*.log"`. |
| `force-csv` | String (CSV) | Empty | File names/globs eligible for in-memory file caching regardless of the size threshold. An ignore match wins. |

`disk-cache` additionally accepts:

| Member | Type | Default | Description |
| --- | --- | --- | --- |
| `path` | String | Empty | Directory for cached HTTP downloads. Empty inherits `proxycache` under the executable directory. The native proxy creates the cache directory as needed; it must be writable. |

Disk cache is only used for the native cached HTTP resource handler, not
for local folders or async WAPT routes. Its inherited `max-size-kb`,
`ignore-csv` and `force-csv` fields are accepted, but the native download
path does not enforce them as disk quotas or disk-cache filters. Do not
assume `disk-cache: {timeout-sec: 0}` disables disk caching. Size and protect
cache storage separately; the same cached resource may be shared by clients.

For example, a local public repository with a small memory cache and no
folder listing could be configured as follows (adjust the folder and policy
for your deployment):

```hjson
{
  path: /static/*
  strip-prefix: /static
  source: ./wapt-static
  require-client-certificate: false
  options: [no-folder-html-index]
  cache-control-max-age-sec: 60
  mem-cache: {
    max-size-kb: 64
    timeout-sec: 60
    ignore-csv: "*.tmp,*.log"
  }
}
```

### Route options flags

Supply zero or more short kebab-case flag names in `options`, for example
`options: [no-folder-html-index, publish-sha-256]`. The default
empty set enables none of these modifiers. These flags are inherited from
`THttpProxyUrlOption`; they do not enable WAPT reverse-proxy authentication
or transport policies.

| Flag | Applies to | Description |
| --- | --- | --- |
| `no-sub-folder` | Local folder, cached HTTP | Prevent access to subfolders of the routed path. |
| `no-folder-html-index` | Local folder | Disable generated HTML directory listings. |
| `disable-folder-html-index-cache` | Local folder | Do not cache generated HTML directory listings. Does not disable the listings themselves. |
| `publish-md-5` | Local folder | Generate `.md5` hash resources for files. |
| `publish-sha-1` | Local folder | Generate `.sha1` hash resources for files. |
| `publish-sha-256` | Local folder | Generate `.sha256` hash resources for files. Prefer SHA-256 for integrity checking; these hashes are not signatures. |
| `disable-304` | Local folder, cached HTTP | Disable native conditional file responses (`304 Not Modified`). |
| `client-cache-sub-folder` | Cached HTTP | Partition cached files into subdirectories using the first hash character. |
| `client-head-no-refresh` | Cached HTTP | Do not refresh the HEAD cache timeout on access. |
| `client-ignore-tls-error` | Cached HTTPS | Ignore origin TLS certificate errors. Avoid using this; it disables an important verification control. Does not affect listener/client certificate verification. |
| `client-allow-win-api` | Cached HTTP | Allow the native Windows API client implementation where available. |
| `client-allow-redirect` | Cached HTTP | Permit the cached HTTP client to follow origin redirects (disabled by default). |
| `client-no-cache-direct` | Cached HTTP | Disable memory caching of directly fetched content without a disk-cache filename (e.g. dynamic pages). |
| `client-lower-case-uri` | Cached HTTP | Convert the routed remote URI path to lowercase. |
| `client-normalize-case-hash` | Cached HTTP | Normalize URI case when computing the cache key; do not use for origins with case-sensitive resources unless appropriate. |
| `no-x-proxy-name` | Cached HTTP | Suppress the native `X-Proxy-Name` response header. |
| `no-x-cache` | Cached HTTP | Remove origin cache-related headers such as `X-Cache`, `X-Served-By`, `Via` and `Age`. |
| `fast-cgi-wsgi` | FastCGI | Use WSGI `SCRIPT_NAME`/`PATH_INFO` mapping instead of locating a physical script. |

### CGI and FastCGI

These are inherited native proxy handlers, not required for WAPT. Keep
`reverse-proxy` false for these sources. The WAPT client-certificate and route
ACL defaults still apply, but async WAPT header forwarding, range policy,
body-size policy and WebSocket options do not apply to them.

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `fast-cgi-timeout-sec` | Integer, seconds | `60` | FastCGI upstream inactivity timeout; timeout gives `504`. |
| `fast-cgi-index` | String | Empty | Optional FastCGI front controller, e.g. `index.php`: serves existing static files (GET/HEAD), routes scripts to FastCGI and falls back to the index script for other paths. The root must also be accessible locally. Ignored in WSGI mode. |
| `cgi-interpreter` | String | Empty | Executable to invoke with the CGI script filename as its argument. Empty executes the script directly. |
| `cgi-extensions` | String (CSV) | Empty | Allowlisted CGI script extensions, e.g. `"py,cgi"` (case-insensitive); empty accepts any extension. |
| `cgi-timeout-sec` | Integer, seconds | `60` | Maximum CGI run time before a `504`; nonpositive disables this timeout. |
| `cgi-max-processes` | Integer | `32` | Maximum simultaneous CGI processes per route; nonpositive resets to 32 at startup. Saturation gives `503`. |
| `cgi-max-output-kb` | Integer, KiB | `16384` | Limit for buffered CGI output including headers; nonpositive resets to 16384 at startup. |

FastCGI `source` can be e.g. `fcgi://127.0.0.1:9000/var/www` or
`fcgi://unix:/run/php-fpm.sock:/var/www`. For a WSGI application, add
`fast-cgi-wsgi` to the route's `options`.

CGI `source` uses `cgi://` followed by an existing executable folder. CGI
scripts run with the frontend's OS privileges and the handler follows
symbolic links. Keep the executable directory and all its parents writable
only by trusted users, separate from documents and upload directories.
Do not expose a writable repository as a CGI source. The native server-wide
CGI limits also apply (64 concurrent processes and 262144 KiB of reserved
CGI buffer capacity by default); this sample does not expose them in the route file.

### ACME HTTP-01 and HTTPS redirects

Add an optional top-level `acme` block beside `server` and `hosts`.
It uses OpenSSL TLS and is unavailable with `--schannel`.

```hjson
acme: {
  key-store-folder: acme-store
  http-port: "80"
  # Omit directory-url for Let's Encrypt staging.
  # directory-url: "https://acme-v02.api.letsencrypt.org/directory"
  renew-before-end-days: 30
}
```

| Option | Default | Meaning |
| --- | --- | --- |
| `key-store-folder` | Empty | Enables ACME and the plain HTTP listener when set. Relative paths resolve from the listener configuration file. The WAPT process must be able to read and write this directory. |
| `http-port` | `"80"` | Local port or `"IP:port"` bind address for HTTP-01 and redirects. A bare port inherits the HTTPS bind interface. The CA must be able to reach public TCP port 80 for every managed name, even when forwarding it to a different local port. |
| `directory-url` | Let's Encrypt staging | ACME directory URL. Use staging to validate the setup before specifying a production directory. Staging certificates use a test CA. |
| `key-algo` | `x509-es256` | mORMot certificate algorithm used by the ACME client. |
| `private-key-password` | Empty | Optional password for issued server keys. Set the same password on each managed host. Restrict access to configuration and key files. |
| `renew-before-end-days` | `30` | Check for missing certificates and certificates that expire within this window at startup and roughly twice a day. Set to `0` to disable automatic issuance and renewal while keeping the HTTP listener and redirects. |
| `renew-wait-for-seconds` | `30` | Positive ACME wait budget per certificate. |

Put one JSON domain definition per managed WAPT host in the keystore.
For example, save this as `acme-store/repo.example.org.json`:

```json
{
  "contact": "mailto:admin@example.org",
  "subjects": ["repo.example.org"]
}
```

The `subjects` must match that host's entire `names` array. Use the same
base filename for the PEM certificate and key in the host block:

```hjson
{
  names: ["repo.example.org"]
  certificate-file: acme-store/repo.example.org.crt.pem
  private-key-file: acme-store/repo.example.org.key.pem
  routes-file: public-routes.example.hjson
}
```

For first issuance, configure the PEM destination paths and leave the
files absent. Keep `renew-before-end-days` positive. The HTTP listener
starts immediately and serves the CA's challenge while the pending host
rejects TLS. On success, WAPT loads the issued certificate and key with
that host's existing client CA and certificate policy. If issuance fails,
the host remains unavailable over HTTPS and ACME retries on its normal
schedule. Other hosts continue to serve their own HTTPS traffic.

ACME creates a separate `.acme.pem` account key when needed. Providers
that require External Account Binding accept the existing `eab` object
with `algo`, `kid` and `mac_key` in the domain JSON. Hosts without a
domain JSON still need a configured certificate and key at startup.

On the plain HTTP listener, active challenge tokens are served directly
and inactive tokens return `404`. Other requests redirect to the same
host, path and query on the standard HTTPS port, with `301` for GET/HEAD
and `308` for other methods. The HTTP listener does not forward WAPT
requests. After renewal, new HTTPS connections use the new certificate
with the same SNI host and client CA policy.

### Listener settings and limitations

The sample uses ordered paths inside each virtual host and a 60-second
inactivity window. The listener and host objects are described under
[Command line](#command-line).

The WAPT async path forces native streaming for plain HTTP TCP upstreams.
Fixed-length request bodies can be streamed; incoming chunked requests use
the buffered fallback with an 8 MiB native body limit and no upgrade
support. A route's `max-request-bytes` can impose an additional request
limit, but cannot override native transport constraints. The sample does
not implement WAPT daemon integration, the legacy `X-Remote-IP` response
header, per-route spooling, per-route response limits or
per-route timeout tuning. These options from the old WAPT archive are not
accepted as configuration fields.

For diagnostics, check the exact configuration property names, source directory
permissions, origin reachability, certificate chains, route precedence and
HTTP method list. Common HTTP outcomes:

| Status | Typical cause |
| --- | --- |
| `400` | Malformed request target, invalid percent escape or an upgrade forbidden by the async route. |
| `401` | A verified client certificate is required but absent. |
| `403` | IP allowlist, rejected resource, forbidden path components, unsafe file path or explicit deny handler. |
| `404` | No matching route or requested resource does not exist. |
| `405` | The method is unsupported or not allowed for the selected location/handler. |
| `413` | Request body exceeds a configured or native limit. |
| `501` | Range requests are disabled on the async route, or unsupported native transport behavior. |
| `502` | Origin connection or response failure. |
| `503` | Native CGI process/buffer admission limits reached. |
| `504` | Upstream or CGI timeout. |

An origin can also return its own error codes. Check which handler produced
the response before changing ACLs or transport limits.

### Native per-route HTTP authentication (Phase 5a)

`authentication` is an object or an array of alternative providers, compiled
when routes are loaded. Omit it or use `null` for a public route. It is an
additional check after IP restrictions, client certificates and the Pascal
ACL. Unknown modes/properties, empty arrays and repeated HTTP schemes are
configuration errors. There is no fall-through on failed authentication.

```hjson
{
  path: /private/*
  source: /var/www/private
  authentication: {
    mode: basic
    realm: Private files
    users: {
      reader: "replace-this-password"
    }
  }
}
```

The `basic` and `digest-memory` modes use the same in-memory hash storage.
`basic-file` and `digest` use the existing mORMot `.htdigest` format,
not arbitrary nginx/Apache `.htpasswd` hash formats. For example:

```hjson
authentication: [
  {
    mode: basic-file
    realm: Packages
    file-name: /etc/wapt/basic.htdigest
  }
  {
    mode: digest
    realm: Packages
    file-name: /etc/wapt/digest.htdigest
    algo: sha256
    request-exp-sec: 60
  }
]
```

The default algorithm is SHA-256; it must match the hashes in the file.
`file-password` enables the existing mORMot encrypted credential-file format.
The native idle maintenance refreshes modified files. Restrict permissions on
credential and HJSON files: inline passwords are still present in the original
configuration and may be exported by existing settings serialization.

Basic is accepted only on HTTPS unless `allow-insecure-basic: true` is set
explicitly for a trusted test listener. On cleartext HTTP no Basic challenge
is emitted; if no other scheme is eligible the request is forbidden. The
route emits eligible challenges in declaration order. Credentials are removed
from protected frontend requests before passing them to a handler/upstream;
public routes retain their application Authorization header.

Native header templates may use `$remote_user` and `$auth_scheme`, populated
only by successful route authentication, e.g.:

```hjson
request-headers: {
  X-Remote-User: "$remote_user"
  X-Auth-Scheme: "$auth_scheme"
}
```

The proxy strips inbound `X-Remote-User`, `X-Auth-Scheme`, `Remote-User`,
`Auth-Scheme` and underscore aliases before these templates or callbacks run.
Use a trusted frontend-to-origin link. Do not treat arbitrary other identity
headers as verified. LDAP and Basic-over-Kerberos require subsequent providers.

### Native per-route Negotiate/Kerberos (Phase 5b)

On Windows, the provider uses inbound SSPI Negotiate credentials of the
current service account. Register the HTTP SPN in Active Directory for the
account running the service, then configure the route without a `keytab`
or `service-principal` property (these are POSIX-only):

```hjson
authentication: {
  mode: kerberos
  require-channel-binding: true
}
```

Windows domain and trust configuration determines which credentials the
service may accept. There is no per-route selection of another account or
keytab, and no NTLM fallback. The inbound credential handle belongs to the
provider, and every HTTP authentication gets its own security context.

On POSIX, the system's default GSSAPI acceptor credentials may be used with
no additional settings. Optionally select a full `service-principal`, a
`keytab`, or both. An explicit keytab requires `gss_acquire_cred_from()`;
unsupported libraries or missing/invalid explicit keytabs reject configuration
without falling back to default credentials. With a keytab but no principal,
any Kerberos service represented in that keytab may be accepted. A named
service additionally requires the authenticated target to match exactly.
For route isolation, configure both fields:

```hjson
{
  host: wapt.example.com
  path: "/*_kerberos"
  source: http://127.0.0.1:8080
  reverse-proxy: true
  stream-fixed-length: true
  require-client-certificate: false
  authentication: {
    mode: kerberos
    keytab: /etc/wapt/http.keytab
    service-principal: HTTP/wapt.example.com@EXAMPLE.COM
    allowed-realms: [EXAMPLE.COM, SUBSIDIARY.COM]
    require-channel-binding: true
  }
  request-headers: {
    X-Remote-User: "$remote_user"
    X-Auth-Scheme: "$auth_scheme"
  }
}
```

On POSIX, the authenticated identity is the full Kerberos principal (e.g.
`machine$@EXAMPLE.COM`), not a globally mapped NetBIOS name. On Windows,
SSPI supplies the native client name; a domain-qualified `DOMAIN\user`
name is retained if a native realm-qualified name is unavailable.
`allowed-realms` is an optional exact, case-sensitive filter on a native
`@REALM` suffix. It does not establish trust between realms. If configured,
a Windows identity without an explicit realm is rejected; no DNS realm is
inferred from a NetBIOS name. An omitted or empty list permits any identity
accepted by the Kerberos infrastructure. Negotiate can be combined with Basic or Digest as
alternative schemes. Only single-round-trip Kerberos is supported; NTLM,
continuation handshakes and non-Kerberos mechanisms are rejected.

`require-channel-binding` defaults to false for compatibility with existing
Kerberos clients. Enable it when all clients support RFC 5929
`tls-server-end-point` channel binding. It requires HTTPS with an engine
exposing its actual local leaf certificate (OpenSSL or SChannel). GSSAPI
must confirm the binding; SSPI receives the endpoint binding without the
allow-missing-bindings option. There is no application-level downgrade to
unbound Kerberos. Test your Windows extended protection policy as deployed.
The final Negotiate response header is preserved through native response
policies and the streaming exchange, not sent on interim responses.

For explicit POSIX keytabs, idle maintenance checks size and modification
time. A changed file is reacquired under the provider lock; missing or
invalid replacements make that provider reject authentication until it can
acquire valid credentials again. Rotate keytabs atomically and change the
modification time when replacing them. Restrict keytab access to the frontend
service. Restart/reload the proxy after changing system-default GSSAPI
credentials; the default acceptor has no explicit file to watch.

Existing listener-wide SSPI/GSSAPI Negotiate APIs are unchanged. The example
forwards a verified header only: confirm the WAPT backend's identity contract before
using this route for registration. No synthetic Basic Authorization header
is generated by the generic proxy.

For deployment validation on POSIX, use two distinct service principals/keytabs
on one listener. Exercise each with a fresh ticket, try the other service's
ticket, replay a consumed token, rotate one keytab, and verify that the other
route is unaffected. On Windows, run as the domain service account (or the
machine account where appropriate), use a registered HTTP SPN and a real
Kerberos client, and verify that NTLM is rejected. Test both buffered and
streamed requests, the realm filter, and required channel binding with matching,
missing and mismatched server-certificate hashes, using both TLS providers on
Windows. These require an actual Kerberos environment.
