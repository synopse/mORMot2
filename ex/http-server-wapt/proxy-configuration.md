# WAPT proxy configuration guide

The `waptserver` sample terminates HTTPS, verifies WAPT client certificates,
serves local files and forwards requests to an existing WAPT HTTP origin.
It is a reverse proxy, not a replacement for the WAPT application server.

This guide describes the command line and the JSON settings available in
this sample. See the [README](README.md) for build instructions and the
[wapt-routes.example.json](wapt-routes.example.json) file for a six-route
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
  - [Route Options flags](#route-options-flags)
  - [CGI and FastCGI](#cgi-and-fastcgi)
  - [Legacy WAPT fields](#legacy-wapt-fields)
  - [Listener settings and limitations](#listener-settings-and-limitations)

## Tutorial

### 1. Start and test the frontend

From the mORMot checkout, build the executable as described in the README.
For these examples, assume:

- the WAPT origin is listening on `127.0.0.1:8080`;
- `server-cert.pem` and `server-key.pem` are the HTTPS listener certificate
  and private key, with a certificate valid for `localhost`;
- `client-ca.pem` contains the CA certificates used to verify WAPT clients;
- `server-ca.pem` is the CA that issued the listener certificate;
- `agent-cert.pem` and `agent-key.pem` are a valid WAPT client certificate
  and its private key.

Prepare the sample folders and make a working copy of the configuration:

```sh
mkdir -p wapt-static wapt-repository/wapt-host
printf 'public file\n' > wapt-static/hello.txt
printf 'protected file\n' > wapt-repository/wapt-host/hello.txt
cp ex/http-server-wapt/wapt-routes.example.json wapt-routes.json
```

Start the proxy in the foreground:

```sh
ex/http-server-wapt/waptserver wapt-routes.json \
  127.0.0.1:8443 server-cert.pem server-key.pem client-ca.pem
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

Press Enter in the proxy terminal to stop it. Edit `wapt-routes.json` and
restart to apply changes. There is no configuration reload command in this
sample.

The JSON snippets below are individual route objects: add them to the array
or replace the corresponding sample route. Do not append a second route
with the same location and matching mode. Separate objects with commas.

### 2. Serve files from a local repository

To expose a public directory under `/static/`, use a prefix and an existing
local directory as the source:

```json
{
  "Url": "/static/",
  "LocationMatch": "prefix",
  "Source": "./wapt-static",
  "Methods": ["urmGet", "urmHead"],
  "RequireClientCertificate": false,
  "Options": ["hpoNoFolderHtmlIndex"]
}
```

`/static/hello.txt` serves `./wapt-static/hello.txt`. The route prefix is
removed. Relative paths are resolved from the process working directory,
not the location of the JSON file. Disable directory listings unless they
are intentionally public.

For a protected WAPT repository, keep the full request path with
`StaticRoot` and use glob patterns to select locations:

```json
{
  "Url": "host-repository",
  "LocationMatch": "glob",
  "LocationPatterns": ["/wapt-host/*"],
  "LocationOrder": 10,
  "Source": "./wapt-repository",
  "StaticRoot": true,
  "RequireClientCertificate": true,
  "Options": ["hpoNoFolderHtmlIndex"]
}
```

`/wapt-host/hello.txt` maps to `./wapt-repository/wapt-host/hello.txt`.
Here `Url` is a route identifier rather than a URL prefix. Omitted
`Methods` defaults to GET and HEAD. Client certificate authentication is
also enabled by default; it is written explicitly here for clarity.

For a single fixed local file instead of a folder, use `ServeFile`:

```json
{
  "Url": "/downloads/notice.txt",
  "LocationMatch": "exact",
  "Source": "./wapt-static/hello.txt",
  "ServeFile": true,
  "RequireClientCertificate": false
}
```

This sends the configured file for GET or HEAD. The path is not a directory
alias, and directory/cache options for folder routes do not apply to this
special handler. Only expose files intended for the selected audience.

### 3. Forward requests to WAPT

A public health check can be forwarded without a client certificate:

```json
{
  "Url": "/ping",
  "LocationMatch": "exact",
  "Methods": ["urmGet", "urmHead"],
  "Source": "http://127.0.0.1:8080",
  "AsyncProxy": true,
  "PreservePath": true,
  "RequireClientCertificate": false,
  "ForwardSslAuth": true
}
```

For the rest of the WAPT application, use a protected fallback:

```json
{
  "Url": "/",
  "LocationMatch": "prefix",
  "Methods": ["urmGet", "urmHead", "urmPost", "urmPut", "urmDelete",
              "urmPatch", "urmOptions"],
  "Source": "http://127.0.0.1:8080",
  "AsyncProxy": true,
  "PreservePath": true,
  "RequireClientCertificate": true,
  "ForwardSslAuth": true
}
```

`AsyncProxy` selects the native reverse proxy (also named `ReverseProxy`
for compatibility with the WAPT archive). `PreservePath` forwards the full
public request path, including any query string, under the origin's base
path. For example, `/ping?check=1` is sent to the origin as `/ping?check=1`.
If `PreservePath` is false, a location prefix is removed before the
remaining path and query are appended to the origin. With `Url: "/api/"`
and `Source: "http://127.0.0.1:8080"`, `/api/status?check=1` becomes
`/status?check=1`.

`ForwardSslAuth` sends the client identity and peer address derived from the
frontend connection. For WAPT application routes, enable it so that the
origin can use the trusted WAPT identity headers. The backend should be
reachable only by trusted components: direct access to an origin that
trusts these headers could bypass frontend authentication.

In this sample an async upstream must be plain HTTP over TCP, without
credentials in the URL. The client-to-frontend connection remains HTTPS.
Do not confuse `AsyncProxy: true` with the native cached HTTP source
(`AsyncProxy: false`), which serves GET/HEAD resources rather than relaying
WAPT API requests.

### 4. Restrict access and deny a location

Combine a verified client certificate with an IP allowlist for a private
location. For example, allow only requests from IPv4 loopback or the
specified management subnet (replace it with your own):

```json
{
  "Url": "/admin/",
  "LocationMatch": "prefix-no-regex",
  "Source": "http://127.0.0.1:8080",
  "AsyncProxy": true,
  "PreservePath": true,
  "RequireClientCertificate": true,
  "ForwardSslAuth": true,
  "AllowedIPs": "127.0.0.1,192.0.2.0/24",
  "Methods": ["urmGet", "urmHead", "urmPost"]
}
```

The IP check uses the actual TCP peer, not an incoming `X-Forwarded-For`
header. If both restrictions are configured, both must pass. Test from an
allowed address with and without a certificate; with no certificate the
expected result is `401`. An address outside the allowlist gets `403`.

For a location that must never be exposed, use a return handler, including
all supported methods so that every such request receives the chosen status:

```json
{
  "Url": "/wapt-host/Packages",
  "LocationMatch": "prefix-no-regex",
  "Methods": ["urmGet", "urmHead", "urmPost", "urmPut", "urmDelete",
              "urmPatch", "urmOptions"],
  "Source": "return:",
  "ReturnStatus": 403,
  "RequireClientCertificate": false
}
```

The `prefix-no-regex` location takes precedence over repository glob rules
when it is the longest matching prefix. `RequireClientCertificate: false`
allows anonymous requests to receive the same denial, instead of an earlier
`401`. For just one path, rather than all paths starting with it, choose
`exact` instead.

### 5. Enable Socket.IO and tune request handling

A Socket.IO location must allow HTTP polling as well as WebSocket upgrades:

```json
{
  "Url": "/socket.io",
  "LocationMatch": "prefix",
  "Methods": ["urmGet", "urmPost", "urmOptions"],
  "Source": "http://127.0.0.1:8080",
  "AsyncProxy": true,
  "PreservePath": true,
  "RequireClientCertificate": true,
  "ForwardSslAuth": true,
  "WebSocket": true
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

On an async HTTP route, set `MaxRequestBytes` to bound request bodies and
`AllowRange` to permit forwarding range requests. For example, add these
fields to the protected fallback from step 3:

```json
{
  "Url": "/",
  "LocationMatch": "prefix",
  "Methods": ["urmGet", "urmHead", "urmPost", "urmPut", "urmDelete",
              "urmPatch", "urmOptions"],
  "Source": "http://127.0.0.1:8080",
  "AsyncProxy": true,
  "PreservePath": true,
  "RequireClientCertificate": true,
  "ForwardSslAuth": true,
  "MaxRequestBytes": 10485760,
  "AllowRange": true
}
```

The example limit is 10 MiB. An oversized body gets `413` when detected
by the route policy (native server limits may reject it earlier). A Range
header on an async route with `AllowRange: false` gets `501`. With
`AllowRange: true`, the origin determines whether to return partial content.
These settings do not control local-file range handling or cached downloads.
Chunked uploads still use the native buffered path with its own limits;
increasing `MaxRequestBytes` does not increase those limits.

### 6. Add response headers

Use `AdditionalResponseHeaders` for response policies such as disabling
client-side caching of a health check or adding a security header. The
following replaces the `/ping` route from step 3:

```json
{
  "Url": "/ping",
  "LocationMatch": "exact",
  "Source": "http://127.0.0.1:8080",
  "AsyncProxy": true,
  "PreservePath": true,
  "RequireClientCertificate": false,
  "ForwardSslAuth": true,
  "AdditionalResponseHeaders": "Cache-Control: no-store\r\nX-Content-Type-Options: nosniff"
}
```

Separate header lines with JSON-escaped `\r\n` or `\n`, not commas or a
JSON object. Only the headers listed in the reference below are accepted.
The setting adds headers; it is not a general-purpose origin header
replacement or removal facility. Avoid conflicting policies from the origin.
Check the resulting headers with:

```sh
curl -i --cacert server-ca.pem https://localhost:8443/ping
```

## Reference

The sample implements WAPT-specific fields in
[`waptproxy.pas`](waptproxy.pas), on top of the published properties of
`THttpProxyUrlSettings`, `THttpProxyMem` and `THttpProxyDisk` in
[`mormot.net.proxy.pas`](../../src/net/mormot.net.proxy.pas). The reference
includes inherited native settings as well as WAPT archive compatibility
fields. Availability depends on the selected source type.

### Command line

```text
waptserver <routes.json> <address:port> <certificate.pem> <key.pem> <client-ca.pem>
```

All five positional arguments are required, in this order. There are no
named switches, subcommands or dedicated `--help`/`--version` commands;
calling the executable with a different number of arguments prints usage
and exits with status `2`.

| Argument | Description |
| --- | --- |
| `routes.json` | Path to the JSON route configuration file. |
| `address:port` | Listener bind address and port, e.g. `127.0.0.1:8443` for testing or `0.0.0.0:443` for all IPv4 interfaces. Use an address appropriate for your network and firewall. |
| `certificate.pem` | Listener certificate (with chain as needed). |
| `key.pem` | Private key for the listener certificate. The sample has no private-key password argument. |
| `client-ca.pem` | Trust anchors used by the listener to verify client certificates. |

OpenSSL support and an available OpenSSL library are required. TLS client
certificates are optional at the listener level; routes enforce whether a
verified certificate is mandatory. A privileged port such as 443 may
require additional OS privileges or capabilities.

### Route file format

The usual format is a JSON array containing route objects. The underlying
loader also accepts one JSON object. At least one enabled route is required.
Use strict JSON: double-quoted property names/strings, JSON booleans,
numbers, and arrays as shown, without comments or trailing commas. Unknown
properties are not supported; only the explicitly listed legacy WAPT
fields are discarded by the loader. Disabled entries are skipped.

For example, the following is a minimal file containing a single public
static route (the directory must exist):

```json
[
  {
    "Url": "/static/",
    "LocationMatch": "prefix",
    "Source": "./wapt-static",
    "RequireClientCertificate": false,
    "Options": ["hpoNoFolderHtmlIndex"]
  }
]
```

Use property names and enum values as listed below. An omitted setting
retains its default; `[]` for a set means no flags or methods. Each route
is independent. In particular, authentication, method lists and header
policies are not inherited from the `/` fallback. Listener-wide options
are not accepted as top-level configuration in this sample.

### Routing and access control

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `Url` | String | Empty | Local route path (leading `/` recommended); empty denotes the root for segment matching. For a glob, use an identifier. |
| `LocationMatch` | String | Empty (`segment`) | Selects the matching mode described below. |
| `ExactMatch` | Boolean | `false` | Archive compatibility shortcut: when `true` and `LocationMatch` is empty, selects `exact`. An explicit nonempty `LocationMatch` takes precedence. |
| `LocationPatterns` | String array | `[]` | One or more glob patterns, required for `glob` and `glob-i`. Only valid on glob locations. |
| `LocationOrder` | Integer | `0` | Unique positive priority for a glob location; lower values are tried first. Must be zero on non-glob locations. |
| `Methods` | Enum array | `["urmGet", "urmHead"]` | Allowed HTTP methods. Explicitly list all needed methods, including POST and OPTIONS for the relevant APIs. |
| `RequireClientCertificate` | Boolean | `true` | Requires a verified TLS client certificate; anonymous requests receive `401`. The WAPT sample overrides the native default. |
| `AllowedIPs` | String (CSV) | Empty | Allows all TCP peers when empty; otherwise a comma-separated list of IPv4 addresses/CIDRs or `::1` (IPv6 loopback). A nonmatching peer receives `403`. Arbitrary IPv6 ranges and hostnames are not supported. |
| `RejectCsv` | String (CSV) | Empty | Rejects matching names/globs on the URI-decoded routed path with `403`; e.g. `"*.secret,*.tmp"`. Applies before the source handler. |
| `Disabled` | Boolean | `false` | Skip this route when loading the file. Other locations may then match the path. |

Supported `Methods` values:

| Value | HTTP method |
| --- | --- |
| `urmGet` | GET |
| `urmHead` | HEAD |
| `urmPost` | POST |
| `urmPut` | PUT |
| `urmDelete` | DELETE |
| `urmPatch` | PATCH |
| `urmOptions` | OPTIONS |

Local folders, single-file handlers and cached HTTP sources only serve GET
and HEAD; a broader method list does not add write support. The async HTTP
and CGI/FastCGI routes can dispatch the other configured methods. A return
handler can deny any of the listed methods. Unsupported methods receive
`405`.

Supported `LocationMatch` values (these are strings, not Pascal enum names):

| Value | Matching behavior |
| --- | --- |
| `segment` or empty | Segment-aware prefix: `/api` matches `/api` and `/api/status`, not `/apiv2`. Only considers routes permitting the request method. |
| `exact` | Matches exactly one path, excluding its query string. |
| `prefix` | Selects paths by literal starting string; `/api` also selects `/apiv2`. Use `/api/` when a slash boundary is intended. |
| `prefix-no-regex` | Like `prefix`, but skips glob evaluation if this is the longest matching prefix. Despite its archive-compatible name, the router does not evaluate regular expressions. |
| `glob` | Case-sensitive glob match. |
| `glob-i` | Case-insensitive glob match. |

Glob patterns start with `/` and contain letters, digits, `/`, `.`, `_`,
`-`, `~`, `*` (any sequence of characters) or `?` (one byte). The query
string is excluded. Patterns and positive, unique orders are mandatory for
glob locations. An async proxy glob requires `PreservePath: true`.

Location selection is independent of the order of ordinary routes in the
file:

1. An exact match wins.
2. Find the longest matching prefix (including eligible segment locations).
   If that prefix is `prefix-no-regex`, select it immediately.
3. Try glob locations in ascending `LocationOrder`; the first match wins.
4. Fall back to the longest matching prefix, or return `404` if none matches.

Explicit locations (`exact`, `prefix`, `prefix-no-regex`, `glob`, `glob-i`)
are selected before their methods are checked: a disallowed method returns
`405`, not a fallback to a more permissive location. The legacy `segment`
mode differs by considering the method during selection. Use explicit
locations for security-sensitive rules that must reserve a path regardless
of method. Duplicate non-glob locations of the same path and exact/non-exact
category, or duplicate glob orders, are rejected at startup.

A selected prefix still has to dispatch through its route handler; for
example, a prefix-stripping source expects a path compatible with its route
prefix. Use a slash boundary or `PreservePath` as appropriate.

The router validates the request path before selection, rejecting malformed
or ambiguous paths (e.g. traversal segments, repeated slashes, encoded path
separators) with `400`. Route access restrictions are checked before the
request reaches its handler.

### Source selection and transport

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `Source` | String | Empty (required for enabled routes) | Existing local folder, HTTP(S) resource URL, CGI/FastCGI URI, or nonempty source for a special handler (see below). Async WAPT routes accept only plain HTTP TCP origins without URL credentials. |
| `AsyncProxy` | Boolean | `false` | Select the native async reverse proxy for an HTTP origin instead of the cached GET/HEAD resource handler. |
| `ReverseProxy` | Boolean | `false` | Alias for `AsyncProxy` (same underlying field). Use one name, not conflicting values for both. |
| `StreamFixedLength` | Boolean | `false` (forced `true` on async routes) | Native streaming selector. The WAPT configuration overrides this field on every async route; setting it to `false` does not disable streaming here. |
| `PreservePath` | Boolean | `false` | Keep the full public request path for async forwarding instead of stripping the route prefix. The query string is preserved in either case. This also affects native route path capture. |
| `StaticRoot` | Boolean | `false` | Use the full path relative to the source directory instead of removing the location prefix. Glob routes capture the full path. |
| `ServeFile` | Boolean | `false` | With `AsyncProxy: false`, treat `Source` as one fixed file, served on GET/HEAD. |
| `ReturnStatus` | Integer | `0` | With `AsyncProxy: false`, return this HTTP error code instead of using a source. Nonzero values must be in `400..599`; use `Source: "return:"`. Takes precedence over `ServeFile`. |
| `ForwardSslAuth` | Boolean | `false` | On async routes, generate trusted WAPT identity and forwarding headers from the frontend connection. |
| `WebSocket` | Boolean | `false` | Permit WebSocket upgrades on async routes. A disallowed or non-WebSocket upgrade gets `400`. The origin must support the upgrade. |
| `AllowRange` | Boolean | `false` | Allow Range request headers on async routes; otherwise a Range request gets `501`. Does not affect other source types. |
| `MaxRequestBytes` | Integer (64-bit), bytes | `0` | Positive values enforce a per-route request body limit on async routes using the declared content length or buffered body length. Excess gets `413`. Zero/negative disables this extra check, not native limits. |
| `AdditionalResponseHeaders` | String | Empty | Add approved response headers, one per line. See the allowlist below. |

Source modes:

| Configuration | Handler |
| --- | --- |
| `AsyncProxy: true`, `Source: "http://127.0.0.1:8080"` | WAPT reverse proxy: forwards HTTP methods, supports streaming and optionally WebSocket upgrades. |
| `AsyncProxy: false`, `Source: "./wapt-static"` | Serve files from a local folder (GET/HEAD). |
| `AsyncProxy: false`, `Source: "https://repo.example.org/files"` | Native cached HTTP(S) resource proxy (GET/HEAD). Uses separate cache settings, not the WAPT async transport policy. |
| `AsyncProxy: false`, `ServeFile: true`, `Source: "./notice.txt"` | Fixed file (GET/HEAD). |
| `AsyncProxy: false`, `ReturnStatus: 403`, `Source: "return:"` | Immediate error response; method and access rules still apply. |
| `AsyncProxy: false`, `Source: "fcgi://127.0.0.1:9000/var/www"` | Native FastCGI application (see [CGI and FastCGI](#cgi-and-fastcgi)). |
| `AsyncProxy: false`, `Source: "cgi:///var/www/cgi-bin"` | Native CGI executable folder (see security warning below). |

`ForwardSslAuth` adds the following headers to async upstream requests:

| Header | Value |
| --- | --- |
| `X-Real-IP` | TCP peer IP address, if available. |
| `X-Forwarded-For` | TCP peer IP address, if available (not the client-supplied chain). |
| `X-Forwarded-Proto` | `https` for the TLS listener. |
| `X-Ssl-Authenticated` | `SUCCESS` for a verified client certificate, `NONE` for an anonymous TLS peer. |
| `X-Ssl-Client-Dn` | Verified certificate subject in nginx-compatible RFC 2253 form; only for verified clients. |
| `X-Ssl-Client-Sha1` | SHA-1 fingerprint of the verified DER client certificate; only for verified clients. |

The fingerprint identifies the client for WAPT compatibility; certificate
verification itself is performed by the TLS provider. The native async
proxy strips incoming identity assertions even when `ForwardSslAuth` is not
enabled. The outbound `Host` authority comes from the configured origin.

Allowed `AdditionalResponseHeaders` names:
`Cache-Control`, `Pragma`, `Strict-Transport-Security`,
`X-Content-Type-Options`, `Content-Security-Policy`, `Referrer-Policy`,
`X-Frame-Options`, `Permissions-Policy`. Invalid names or control
characters in a header line fail configuration. Framing headers such as
`Content-Length` and `Transfer-Encoding` cannot be set here. The async
handler adds these policies when processing upstream response headers;
non-async routes add them to locally dispatched responses. They are not a
listener-wide policy (e.g. for TLS failures or unmatched requests).

### File serving and cached HTTP sources

The following native settings are inherited by the WAPT route loader. Most
apply to the cached GET/HEAD resource handler or file serving, not to the
async reverse proxy. Do not use the cache as a substitute for forwarding
WAPT application requests or personalized/authenticated HTTP responses.

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `Options` | Enum array | `[]` | Native flags listed in [Route Options flags](#route-options-flags). |
| `CacheControlMaxAgeSec` | Integer, seconds | `0` | Add a `Cache-Control: max-age=...` policy to native file responses; zero disables this setting. This is separate from the proxy's internal caches. |
| `HttpKeepAlive` | Integer, seconds | `30` | Keep-alive value used by the cached HTTP origin client, not the async WAPT relay's inactivity timeout. |
| `HttpHeadCacheSec` | Integer, seconds | `60` | Memory cache lifetime for cached HTTP origin HEAD metadata; zero disables it. |
| `HttpDirectGetKB` | Integer, KiB | `16` | Cached HTTP download threshold below which a blocking GET is used rather than a background file download. Unknown sizes or resources without a cache filename can also use direct GET. |
| `HttpLimitPerSecond` | Integer, bytes/second | `0` | Optional rate limit for background cached HTTP origin downloads; zero disables it. Not an async reverse proxy bandwidth limit. |
| `MemCache` | Object | Inherit | Per-route in-memory file/resource cache settings (see below). |
| `DiskCache` | Object | Inherit | Per-route on-disk cached HTTP resource settings (see below). |

### Cache objects

`MemCache` and `DiskCache` are nested JSON objects, not booleans. The
following settings belong to `THttpProxyMem` and are also published by its
`THttpProxyDisk` subclass:

| Member | Type | Default | Description |
| --- | --- | --- | --- |
| `MaxSizeKB` | Integer, KiB | `-1` | In-memory cache size threshold per resource (negative inherits the server default of 4 KiB; zero disables the route memory cache). Not an aggregate memory limit. See disk-cache caveat below. |
| `TimeoutSec` | Integer, seconds | `-1` | In-memory cache lifetime (negative inherits the server default of 900 seconds; zero disables the route memory cache). For disk cache, a nonpositive value inherits the configured default of 14400 seconds. |
| `IgnoreCsv` | String (CSV) | Empty | File names/globs excluded from native in-memory file caching, e.g. `"*.tmp,*.log"`. |
| `ForceCsv` | String (CSV) | Empty | File names/globs eligible for in-memory file caching regardless of the size threshold. An ignore match wins. |

`DiskCache` additionally accepts:

| Member | Type | Default | Description |
| --- | --- | --- | --- |
| `Path` | String | Empty | Directory for cached HTTP downloads. Empty inherits `proxycache` under the executable directory. The native proxy creates the cache directory as needed; it must be writable. |

Disk cache is only used for the native cached HTTP resource handler, not
for local folders or async WAPT routes. Its inherited `MaxSizeKB`,
`IgnoreCsv` and `ForceCsv` fields are accepted, but the native download
path does not enforce them as disk quotas or disk-cache filters. Do not
assume `DiskCache.TimeoutSec: 0` disables disk caching. Size and protect
cache storage separately; the same cached resource may be shared by clients.

For example, a local public repository with a small memory cache and no
folder listing could be configured as follows (adjust the folder and policy
for your deployment):

```json
{
  "Url": "/static/",
  "LocationMatch": "prefix",
  "Source": "./wapt-static",
  "RequireClientCertificate": false,
  "Options": ["hpoNoFolderHtmlIndex"],
  "CacheControlMaxAgeSec": 60,
  "MemCache": {
    "MaxSizeKB": 64,
    "TimeoutSec": 60,
    "IgnoreCsv": "*.tmp,*.log"
  }
}
```

### Route Options flags

Supply zero or more exact enum names in `Options`, for example
`"Options": ["hpoNoFolderHtmlIndex", "hpoPublishSha256"]`. The default
empty set enables none of these modifiers. These flags are inherited from
`THttpProxyUrlOption`; they do not enable WAPT reverse-proxy authentication
or transport policies.

| Flag | Applies to | Description |
| --- | --- | --- |
| `hpoNoSubFolder` | Local folder, cached HTTP | Prevent access to subfolders of the routed path. |
| `hpoNoFolderHtmlIndex` | Local folder | Disable generated HTML directory listings. |
| `hpoDisableFolderHtmlIndexCache` | Local folder | Do not cache generated HTML directory listings. Does not disable the listings themselves. |
| `hpoPublishMd5` | Local folder | Generate `.md5` hash resources for files. |
| `hpoPublishSha1` | Local folder | Generate `.sha1` hash resources for files. |
| `hpoPublishSha256` | Local folder | Generate `.sha256` hash resources for files. Prefer SHA-256 for integrity checking; these hashes are not signatures. |
| `hpoDisable304` | Local folder, cached HTTP | Disable native conditional file responses (`304 Not Modified`). |
| `hpoClientCacheSubFolder` | Cached HTTP | Partition cached files into subdirectories using the first hash character. |
| `hpoClientHeadNoRefresh` | Cached HTTP | Do not refresh the HEAD cache timeout on access. |
| `hpoClientIgnoreTlsError` | Cached HTTPS | Ignore origin TLS certificate errors. Avoid using this; it disables an important verification control. Does not affect listener/client certificate verification. |
| `hpoClientAlllowWinApi` | Cached HTTP | Allow the native Windows API client implementation where available. The triple `l` in `Alllow` is the actual enum spelling. |
| `hpoClientAllowRedirect` | Cached HTTP | Permit the cached HTTP client to follow origin redirects (disabled by default). |
| `hpoClientNoCacheDirect` | Cached HTTP | Disable memory caching of directly fetched content without a disk-cache filename (e.g. dynamic pages). |
| `hpoClientLowerCaseUri` | Cached HTTP | Convert the routed remote URI path to lowercase. |
| `hpoClientNormalizeCaseHash` | Cached HTTP | Normalize URI case when computing the cache key; do not use for origins with case-sensitive resources unless appropriate. |
| `hpoNoXProxyName` | Cached HTTP | Suppress the native `X-Proxy-Name` response header. |
| `hpoNoXCache` | Cached HTTP | Remove origin cache-related headers such as `X-Cache`, `X-Served-By`, `Via` and `Age`. |
| `hpoFastCgiWsgi` | FastCGI | Use WSGI `SCRIPT_NAME`/`PATH_INFO` mapping instead of locating a physical script. |

### CGI and FastCGI

These are inherited native proxy handlers, not required for WAPT. Keep
`AsyncProxy` false for these sources. The WAPT client-certificate and route
ACL defaults still apply, but async WAPT header forwarding, range policy,
body-size policy and WebSocket options do not apply to them.

| Property | Type | Default | Description |
| --- | --- | --- | --- |
| `FastCgiTimeoutSec` | Integer, seconds | `60` | FastCGI upstream inactivity timeout; timeout gives `504`. |
| `FastCgiIndex` | String | Empty | Optional FastCGI front controller, e.g. `"index.php"`: serves existing static files (GET/HEAD), routes scripts to FastCGI and falls back to the index script for other paths. The root must also be accessible locally. Ignored in WSGI mode. |
| `CgiInterpreter` | String | Empty | Executable to invoke with the CGI script filename as its argument. Empty executes the script directly. |
| `CgiExtensions` | String (CSV) | Empty | Allowlisted CGI script extensions, e.g. `"py,cgi"` (case-insensitive); empty accepts any extension. |
| `CgiTimeoutSec` | Integer, seconds | `60` | Maximum CGI run time before a `504`; nonpositive disables this timeout. |
| `CgiMaxProcesses` | Integer | `32` | Maximum simultaneous CGI processes per route; nonpositive resets to 32 at startup. Saturation gives `503`. |
| `CgiMaxOutputKB` | Integer, KiB | `16384` | Limit for buffered CGI output including headers; nonpositive resets to 16384 at startup. |

FastCGI `Source` can be e.g. `fcgi://127.0.0.1:9000/var/www` or
`fcgi://unix:/run/php-fpm.sock:/var/www`. For a WSGI application, add
`hpoFastCgiWsgi` to the route's `Options`.

CGI `Source` uses `cgi://` followed by an existing executable folder. CGI
scripts run with the frontend's OS privileges and the handler follows
symbolic links. Keep the executable directory and all its parents writable
only by trusted users, separate from documents and upload directories.
Do not expose a writable repository as a CGI source. The native server-wide
CGI limits also apply (64 concurrent processes and 262144 KiB of reserved
CGI buffer capacity by default); this sample does not expose them in JSON.

### Legacy WAPT fields

The loader discards these known fields from the original WAPT reverse proxy
archive before decoding each route. They are accepted for migration but
have **no effect**, regardless of the value supplied.

| Field | Intended archive setting | Behavior in this sample |
| --- | --- | --- |
| `ProxyTimeoutMS` | Per-route proxy timeout in milliseconds | Uses the sample's native inactivity window instead. |
| `StreamRequest` | Request streaming control | The WAPT async route enables native streaming; chunked requests use buffered fallback. |
| `StreamResponse` | Response streaming control | Native async transport determines streaming behavior. |
| `MaxResponseBytes` | Per-route response size limit | No WAPT per-route response size limit is implemented. Native transport limits still apply. |
| `WebSocketIdleSec` | Per-route WebSocket idle timeout | No independent per-route WebSocket timeout. |
| `SpoolDirectory` | Directory for spooled bodies | Request/response spooling is not implemented. This is not `DiskCache.Path`. |
| `NginxServerName` | nginx virtual host name | No nginx-style virtual host selection; locations are selected by path and method. |

Unlike these ignored fields, `ReverseProxy`, `ExactMatch`, `ServeFile`,
`ReturnStatus` and the other WAPT-specific properties listed above have
active behavior.

### Listener settings and limitations

The sample always enables location routing, requests optional client
certificates at TLS handshake time, and sets a 60-second inactivity
window. It takes the listener address and TLS file paths from the command
line, not from individual routes. There is no JSON setting to change
listener thread count, global cache defaults, log configuration, TLS key
password, or native server flags (`pso...`). To customize such settings in
an application, see `THttpProxyServerSettings` and
`THttpProxyServerMainSettings` in the native proxy unit and the setup in
[`waptserver.dpr`](waptserver.dpr).

The WAPT async path forces native streaming for plain HTTP TCP upstreams.
Fixed-length request bodies can be streamed; incoming chunked requests use
the buffered fallback with an 8 MiB native body limit and no upgrade
support. A route's `MaxRequestBytes` can impose an additional request
limit, but cannot override native transport constraints. The sample does
not implement WAPT daemon integration, the legacy `X-Remote-IP` response
header or per-route spooling and response limits.

For diagnostics, check the exact JSON property names, source directory
permissions, origin reachability, certificate chains, route precedence and
HTTP method list. Common HTTP outcomes:

| Status | Typical cause |
| --- | --- |
| `400` | Invalid request path or an upgrade forbidden by the async route. |
| `401` | A verified client certificate is required but absent. |
| `403` | IP allowlist, rejected resource, unsafe file path or explicit deny handler. |
| `404` | No matching route or requested resource does not exist. |
| `405` | The method is unsupported or not allowed for the selected location/handler. |
| `413` | Request body exceeds a configured or native limit. |
| `501` | Range requests are disabled on the async route, or unsupported native transport behavior. |
| `502` | Origin connection or response failure. |
| `503` | Native CGI process/buffer admission limits reached. |
| `504` | Upstream or CGI timeout. |

An origin can also return its own error codes. Check which handler produced
the response before changing ACLs or transport limits.
