# Synopse *mORMot 2* Framework

*The Ultimate Open Source RTL/ToolBox in modern Object Pascal, up to a Client-Server ORM/SOA/MVC Framework*

![Happy mORMot](doc/happymormot.png)

(c) 2008-2026 Synopse Informatique - Arnaud Bouchez

https://synopse.info  - http://mORMot.net

Thanks to all [Contributors](CONTRIBUTORS.md)!

**NOTICE: This version 2 replaces [*mORMot 1.18*](https://github.com/synopse/mORMot) which is now in maintainance-only mode. Consider using *mORMot 2* for any new or maintainable project.**

## Resources

You can find more about *mORMot 2* in:
- its [Official Documentation](https://synopse.info/files/doc/mORMot2.html) (work in progress) and [AI Generated Documentation](docs/README.md);
- the [Samples Folder](ex);
- the [Thomas Tutorials](ex/ThirdPartyDemos/tbo);
- the [Synopse Forum](https://synopse.info/forum/viewforum.php?id=24);
- the [Synopse Blog](https://blog.synopse.info);
- the [Source Code `src` sub-folder](src);
- the [Old mORMot 1 Documentation](https://synopse.info/files/html/Synopse%20mORMot%20Framework%20SAD%201.18.html) which still mostly apply to the new version - especially the design/conceptual parts.

To discuss about *mORMot*, in addition to [our official forum](https://synopse.info/forum), you can join:
- the [mORMot Telegram group](https://t.me/synopse_mormot);
- the [mORMot Discord server](https://discord.gg/BcmcpY6afj).

Those discussion groups are not managed by Synopse, but by some *mORMot 2* users: thanks a lot to them!

If you find it worth using, please consider [sponsoring mORMot 2 dev](https://github.com/synopse/mORMot2/blob/master/DONATE.md) if you can - and even better through [sharing your own commits](https://github.com/synopse/mORMot2/pulls). :-)

## Presentation

### mORMot What?

Synopse *mORMot 2* is the ultimate Open Source ToolBox for modern Object Pascal. It is a fully featured optimized RTL, with Client-Server ORM SOA MVC framework for Delphi 7 up to the latest revision and FPC 3.2.4/trunk, targeting Windows/Linux/BSD/MacOS for servers, and any platform for clients (including mobile or AJAX).

![mORMot map](doc/IamLost.png)

The main features of *mORMot* are therefore:

 - An optimized cross-compiler and cross-platform JSON/UTF-8 and RTTI kernel;
 - Complete and efficient Cryptography primitives (hashes, encryption, asymetric keys, X.509, PKI, OpenSSL);
 - A fully features Client/Server network layer (e.g. HTTP/S, WebSockets, OpenAPI/Swagger, async servers, LDAP, DNS, ACME, TFTP, DHCP, cached proxies);
 - Direct SQL and NoSQL database access (e.g. SQLite3, PostgreSQL, Oracle, MSSQL, OleDB, ODBC, MongoDB);
 - ORM/ODM: objects persistence on almost any database (SQL or NoSQL);
 - SOA: organize your business logic into REST services defined as `interface`;
 - Convention-over-configuration REST/JSON router, locally or over HTTP/HTTPS/WebSockets;
 - Clients: consume your data or services from any platform, via ORM/SOA APIs;
 - Web MVC: publish your ORM/SOA process as responsive Web Applications;
 - A lot of other reusable bricks (e.g. Unicode, network, threads, dictionaries, logging, binary serialization, variants, generics, cross-platform, pdf generation...).

Emphasizing speed and versatility, *mORMot* leverages the advantages of modern Object Pascal native code and easy-to-deploy solutions, reducing deployment cost and increasing ROI. It can be used:

 - to add basic ORM or Client-Server features to simple applications for hobbyists,
 - or let experienced users develop scalable service-based (DDD) projects for their customers, 
 - or leverage FPC cross-platform abilities with an existing Delphi codebase, to embrace the next decades,
 - have fun and see modern Object Pascal challenge the latest languages or frameworks.

### Sub-Folders

The *mORMOt 2* repository content is organized into the following sub-folders:

- [`src`](src) is the main source code folder, where you should find the actual framework;
- [`packages`](packages) contains IDE packages and tools to setup your dev environment;
- [`static`](static) holds the downloaded static libraries and assembly objects needed for FPC and Delphi linking;
- [`test`](test) defines the regression tests of all framework features;
- [`res`](res) to compile some resources used within `src` - e.g. the `static` third-party binaries;
- [`doc`](doc) holds the documentation of the framework;
- [`docs`](docs) holds the AI-generated documentation of the framework;
- [`ex`](ex) contains various samples.

Feel free to explore the source, and the inlined documentation.

### MPL/GPL/LGPL Three-License

The framework is licensed under a disjunctive three-license giving you the choice of one of the three following sets of free software/open source licensing terms:
- Mozilla Public License, version 1.1 or later;
- GNU General Public License, version 2.0 or later;
- GNU Lesser General Public License, version 2.1 or later.

This allows the use of our code in as wide a variety of software projects as possible, while still maintaining copy-left on code we wrote.
See [the full licensing terms](LICENCE.md).

## Quick Start

### Compiler targets

The framework source code:
- Tries to stay compatible with FPC stable and Delphi 7 and up;
- Is currently validated against FPC 3.2.4 (stable), Delphi 7, 2007, 2009, 2010, XE4, XE7, XE8, 10.4, 11.1, 12.2, 12.3, 13.1 and 13.2;
- Regression tests are built and run nightly from FPC 3.2.4 to most versions of Windows 7-11, and several Linux and MacOS distributions on i386/x86_64/arm32/aarch64.

Use stable FPC 3.2.4, except for native Windows ARM64 (`aarch64-win64`), which requires FPC trunk - we used commit `413000c56d`.

The static C libraries cover [19 architecture/OS/ABI targets](res/static/README.md): Windows (x86, x64, ARM64 and ARM64EC), Linux, macOS, FreeBSD, OpenBSD and Android. The FPC test suite compiles and links on 18 targets plus legacy Windows XP.

On Delphi, Windows is the primary target. Since *mORMot* 2.5, Delphi 13.2 ARM64EC on Windows and recent Delphi LLVM POSIX targets (Linux x64, macOS ARM64, Android and iOS/iOS simulator) have preliminary support: feedback is welcome.

Please submit pull requests for non-validated versions.

### Installation

1. Get the source, Luke!
  - By cloning the repository (preferred):
    - `git clone https://github.com/synopse/mORMot2.git` into e.g. `c:\github\mORMot2`,
    - and download and extract latest https://synopse.info/files/mormot2static.tgz or https://synopse.info/files/mormot2static.7z into `c:\github\mORMot2\static`.
  - or as direct download of a given release (e.g. for a build script):
    - Download a *Source code (zip)* release from https://github.com/synopse/mORMot2/releases and extract it e.g. into `d:\mormot2`,
    - and download and extract its associated `mormot2static.tgz` or `mormot2static.7z` file content into `d:\mormot2\static`.
2. Setup your favorite IDE: 
  - On Lazarus:
    - Just open and compile the [`/packages/lazarus/mormot2.lpk`](packages/lazarus/mormot2.lpk) package;
    - and [`mormot2ui.lpk`](packages/lazarus/mormot2ui.lpk) if needed.
  - On Delphi: 
    - Create a new environment variable `mormot2` with full path to your *mORMot 2* `src` sub-folder (*Tools - Options - IDE - Environment Variables*), e.g. `c:\github\mORMot2\src` or `d:\mormot2\src` depending on step 1; 
    - Add the following string to your IDE library paths (for each target platform):   `$(mormot2);$(mormot2)\core;$(mormot2)\lib;$(mormot2)\crypt;$(mormot2)\net;$(mormot2)\db;$(mormot2)\rest;$(mormot2)\orm;$(mormot2)\soa;$(mormot2)\app;$(mormot2)\script;$(mormot2)\ui;$(mormot2)\tools;$(mormot2)\misc`
    - For Windows ARM64EC, add `static/arm64ec-win64` to the Delphi object search path (`-O`, letter O).
    - There is no IDE or UI package needed (yet).
3. Discover and enjoy:
  - Open and compile [`test/mormot2tests.dpr`](test/mormot2tests.dpr) in the IDE, and run the regression tests on your machine.
  - Browse the [examples folder](/ex) (work in progress) - especially [Thomas Tutorials](https://github.com/synopse/mORMot2/tree/master/ex/ThirdPartyDemos/tbo) which are realistic and pedagogical.
  - Start from an example, and follow the [documentation](https://synopse.info/files/doc/mORMot2.html).
  - Feel free to contribute by posting enhancements and patches to this quickly evolving project.

Verify the downloaded archive against its SHA-256 checksum: [`mormot2static.7z.sha256`](static/mormot2static.7z.sha256) or [`mormot2static.tgz.sha256`](static/mormot2static.tgz.sha256). See the [static files README](static/README.md) for details.

## Coming From Version 1.18

### Why Rewrite a Working Solution?

The *mORMot* framework stayed in revision 1.18 for years, and is was time for a full refactoring.

The main refactoring points tried to better follow SOLID principles:
 - Switch to a more rigorous versioning policy, with regular releases;
 - Split main big units (`SynCommons.pas`, `mORMot.pas`) into smaller scope-refined units;
 - OS- or compiler- specific code separated to ease evolution;
 - Rename confusing types, e.g. `TSQLRecord` into `TOrm`, `TSQLRest` into `TRest`...;
 - Favor composition over inheritance, e.g. `TRest` class split into proper REST/ORM/SOA classes - and folders;
 - Circumvent compiler internal errors on Delphi, e.g. changed untyped const/var changed into pointers, or reduced the units size;
 - Full rewrite of the whole RTTI, JSON and REST cores, for better efficiency and maintainability;
 - Optimization of the framework `asm` kernel, using AVX2 if available;
 - New features like *OpenSSL*, *libdeflate* or *QuickJS* support;
 - New asynchronous HTTP and WebSockets servers, with optional HTTPS/TLS support via Let's Encrypt;
 - Introduce modern syntax like generics or enumerators - but optional for compatibility.

We therefore created a whole new project and repository, since switching to version 2 induced some backward uncompatible changes. New unit names were used, to avoid unexpected collision issues during migration, or if 1.18 is to remain installed for a compatibility project.

### Upgrade In Practice

Quick Steps when upgrading from a previous 1.18 revision:

1) Note all units where split and renamed, and some breaking changes introduced for enhanced features, therefore a direct update is not possible - nor wanted

2) Switch to a new folder, e.g. #\lib2 instead of #\lib

3) Download latest 2.# revision files as stated just above
  
4) Change your references to *mORMot* units:
 - All unit names changed, to avoid collision between versions;
 - Look [at the samples](ex) to see the main useful units.
 
5) Consult the documentation about breaking changes from 1.18, mainly:
 - Units refactoring (see point 4 above);
 - Types renamed in `PUREMORMOT2` mode;
 - Delphi 5-6 and Kylix compatibility removed;
 - BigTable, LVCL, RTTI-UI deprecated.
 
