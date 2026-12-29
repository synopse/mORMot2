# Changelog

All notable changes to the *mORMot 2 Open Source* project will be documented in this file.
Details are available [on out GitHub repository](https://github.com/synopse/mORMot2/commits/master)

## [2.5.stable] - trunk
### Added 
- Preliminary compatibility with Delphi 13.1+ Linux MacOS Android iOS and WinArm
- New `mormot.core.fmt.pas` `mormot.crypt.factory.pas` `mormot.net.peercache.pas` `mormot.net.server.win.pas` `mormot.net.proxy.pas` extracted units
- Native CNG support on Windows via `mormot.crypt.win.pas`
- Zip file password encryption via `mormot.crypt.zip.pas`
- Text resources translation via the new `mormot.core.i18n.pas` unit
- XML pull/SAX/DOM Parser
- YAML 1.2 Read and Write Support
- JOP tool JSON/XML/YAML/CSV/Text processor with DSL
- HTTP Proxy Cache with CGI/FastCGI/TLS support
- HTTP over TFTP proxy
- SChannel rewrite with full TLS server-side support
- DuckDB support (`mormot.db.sql.duckdb.pas`), including ORM integration and a native client of the DuckDB Quack protocol
- BZip2 support (`mormot.lib.bzip2.pas`), with pure pascal decompression and `libbz2` compression
### Breaking Changes
- unsafe REST remote ORM access is disabled (rsoNoTableURI is set in RestServerOptionsDefault)
- HTTP server uploads limited to 64MB, and base64 RTTI serialization disabled from SOA clients
- WebSockets now close after `DisconnectAfterInvalidHeartbeatCount` consecutive failed or unanswered PINGs, even during outgoing traffic. Allow for long-running handlers on the peer's reader thread. Set this count to 0 for keep-alives without a PONG timeout, or `HeartbeatDelay` to 0 to disable PINGs. See [#944](https://github.com/synopse/mORMot2/issues/944).
- refactored main units to reduce their size: you may need to explicitly add `mormot.core.fmt`, `mormot.core.datetime` or `mormot.core.search` to your uses clause now
- extracted the `ICrypt*` / `TCrypt*` high-level factories from `mormot.crypt.secure.pas` into the new `mormot.crypt.factory.pas` unit: add it to your `uses` clause if you call `Rnd()` `Hash()` `Sign()` `Cipher()` `Asym()` `Cert()` `Store()` or use `ICryptCert` / `ICryptStore`
- extracted `THttpPeerCache` from `mormot.net.server.pas` into the new `mormot.net.peercache.pas` unit: add it to your `uses` clause if you use the peer-to-peer cache
- extracted `THttpApiServer` and `THttpApiWebSocketServer` from `mormot.net.server.pas` into the new `mormot.net.server.win.pas` unit: add it to your `uses` clause if you use the Windows http.sys servers
- extracted `THttpProxyServer` from `mormot.net.async.pas` into the new `mormot.net.proxy.pas` unit: add it to your `uses` clause if you use the HTTP proxy cache
- deprecated GetExecutableVersion and TSynLog format as RawUtf8
- refined cross-platform and cross-cpu conditionals (e.g. new internal `ASM*` definitions)
- `mormot.crypt.x509` now writes Ed25519 certificates with the RFC 8410 signature OID: the `x509-eddsa-int` certificates of previous versions had the X25519 OID, so are now rejected and should be reissued
- `OpenSslLoad()` `X509Load()` and the OpenSSL store now select the algorithm of a certificate from its subject public key, not from its issuer signature: e.g. a P-384 certificate self-signed with SHA-256 is now loaded as ES384, and a RSA certificate issued by an ECC authority as RS256 - use an explicit factory to select another algorithm
- `TRestHttpClientWebsockets` now reconnects in the background and restores SOA callbacks within the same authenticated session over WSS or encrypted `synopsebin`. `OnWebSocketsUpgraded` may run on the reconnect thread. Check `RestoredCallbacks` before registering again. Set `Settings^.ClientAutoReconnect` and `Settings^.ClientRestoreCallbacks` to `false` before the first upgrade for the previous on-demand behavior. See [#944](https://github.com/synopse/mORMot2/issues/944).
### Changed
- Numerous bug fixes, optimisations and enhancements

## [2.4.stable] - 2026-01-13
This is the latest stable release of *mORMot* v2.
### Added
- SCRAM-MCF based REST Authentication support (secure password hashing and mutual authentication).
- Modern password hashing algorithms (`bcrypt scrypt`...) for secure server-side storage.
- AI-Generated new Samples and new Documentation.
### Changed
- Upgraded SQLite3 to 3.51.2.
- Fixed slow REST server startup when a lot of services are defined (PUT/POST not enabled by default any more for interfaces).
- Lots other bug fixes, optimisations and enhancements in all parts of the framework: more than 4500 commits since the previous version.

## [2.3.stable] - 2024-10-16
### Added
- [Swagger/OpenAPI Client Generator](https://blog.synopse.info/?post/2024/09/06/Swagger/OpenAPI-Client-Generator-for-Delphi-and-FPC)
- [IDocList/IDocDict Containers](https://blog.synopse.info/?post/2024/02/01/Easy-JSON-with-Delphi-and-FPC)
- [SID/DACL/SACL/SDDL/ACE Security Objects](https://github.com/synopse/mORMot2/blob/master/src/core/mormot.core.os.security.pas)
- async web server: IOCP support on Windows, metrics gathering and standard logging
- `TSynMustache` can work on plain data via RTTI, in addition to `TDocVariant`
- introducing `TRttiMap` for DTO process.
### Changed
- Upgraded SQLite3 to 3.46.1
- Enhancements to the LDAP client, HTTP/HTTPS client, Kerberos auth, Peer Cache, ORM.
- Lots other bug fixes, optimisations and enhancements.

## [2.2.stable] - 2024-01-02
### Added
- [OpenSSL 3.0/3.1 direct support in addition to 1.1](https://blog.synopse.info/?post/2023/09/08/End-Of-Live-OpenSSL-1.1-vs-Slow-OpenSSL-3.0)
- [Native X.509, RSA and HSM support](https://blog.synopse.info/?post/2023/12/09/Native-X.509-and-RSA-Support)
- [`mget` utility with `THttpPeerCache` peer-to-peer caching](https://blog.synopse.info/?post/2024/01/01/Happy-New-Year-2024-and-Welcome-MGET)
### Changed
- Upgraded SQLite3 to 3.44.2
- Lots of bug fixes and enhancements (especially about cryptography and networking)
- A lot of optimizations, so that we eventually reached [in top 12 ranking of all frameworks tested by TFB](https://blog.synopse.info/?post/2023/10/31/Pascal-in-the-race%3A-TFB-Challenge-Benchmarks)

## [2.1.stable] - 2023-08-24
### Added
- (C)LDAP, DNS, (S)NTP clients
- Command Line Parser
- Native digest/basic HTTP servers authentication
- Angelize services/daemons managers
- TTunnelLocal TCP port forwarding
- SHA-1/SHA-256 HW opcodes asm
- 7Zip dll wrapper
- OpenSSL CSR support
- PostgreSQL async DB with HTTP async backend (for TFB)
- LUTI continous integration cross-platform farm
### Changed
- Upgraded SQLite3 to 3.42.0
- Stabilized Mac x86_64/aarch64 platforms
- Lots of bug fixes and enhancements

## [2.0.stable] - 2023-03-06
This was the initial stable release of *mORMot* v2.
In respect to previous 1.18 revision - from https://github/synopse/mormot:
### Added
- Asynchronous High-Performance HTTP/WebSockets server.
- Native TLS/HTTPS client ans server, potentially with Let's Encrypt.
- OpenSSL 1.1/3.0, QuickJS and LibDeflate support.
- Optional modern syntax with generics and enumerators.
### Changed
- Major source code refactoring into smaller and more refined units.
- Rewrite of all the core process (e.g. RTTI and JSON), new AVX2 asm.
### Removed
- DDD and cross-platform units were not converted yet.
- Dropped Kylix, Delphi 5-6 support.

