# mORMot Static Compilation Reference

This folder contains the source code, patches and compilation scripts for the
third-party C libraries used by the *mORMot* Open Source framework, version 2.

**For normal use, download the precompiled static files from the latest
[release](https://github.com/synopse/mORMot2/releases) or from
https://synopse.info/files/mormot2static.7z / https://synopse.info/files/mormot2static.tgz
and extract them into the `static` folder of your mORMot2 checkout. We do not support
self-compiled versions.** The following instructions are intended for maintainers and
contributors building or updating the official static packages.

## Folder Content

- [`libsqlite3`](libsqlite3) for the SQLite3 engine, with encryption support
  and most extensions included;
- [`libdeflate`](libdeflate) for fast in-memory zlib/deflate compression;
- [`libquickjs`](libquickjs) for the QuickJS JavaScript interpreter;
- [`libzlib`](libzlib) for the official zlib compression library;
- [`liblizard`](liblizard) for the LZ5/Lizard compression library;
- [`libspidermonkey`](libspidermonkey) for the SpiderMonkey JavaScript engine;
- [`objconv-delphi`](objconv-delphi) for our patched object file converter.

## Static Compilation since mORMot 2.5

The [`compile-static.sh`](compile-static.sh) script replaces the individual
build scripts for SQLite3, QuickJS, zlib and libdeflate. It builds the Windows
statics for both Delphi and Free Pascal (FPC), and the native POSIX statics
for the supported FPC targets, from a Linux build host.

The script downloads and caches the configured versions of SQLite3, zlib and
libdeflate, using the mORMot patches and compilation options. QuickJS is built
from the sources maintained in this repository. Lizard and SpiderMonkey are
not part of this automated build.

### Build Environment

On Linux, install the usual native C/C++ development tools (GCC, binutils),
Bash, curl, unzip, patch, Python 3 and the standard command-line utilities.
For Windows, install the 32-bit and 64-bit MinGW-w64 cross-toolchains.
For the other targets, install the corresponding FPC cross-toolchains and
SDKs, e.g. using [fpcupdeluxe](https://github.com/LongDirtyAnimAlf/fpcupdeluxe).

The scripts reflect our Linux development environment; adjust the toolchain
paths and SDK versions to your setup as needed. In particular:

- `FPCUP` points to the FPC cross-toolchain installation (defaults to
  `~/fpcup`);
- `CROSS32` and `CROSS64` select the Windows tool prefixes (defaults to
  `i686-w64-mingw32` and `x86_64-w64-mingw32`);
- `OBJCONV` selects the patched converter executable (defaults to
  `res/static/objconv-delphi/objconv` within the checkout).

### Object File Conversion for Delphi

Build our patched version of [Agner Fog's objconv](https://www.agner.org/optimize/)
from the [`objconv-delphi`](objconv-delphi) folder before building the
Windows statics. The script expects the resulting executable at the location
specified by `OBJCONV`. It is also used for the SQLite3 compatibility symbol
renaming on x86_64 Linux.

The same MinGW-w64 compilation produces the original COFF modules for FPC
and, after partial linking where needed, the single objects for Delphi.
The patched converter generates the OMF32 `.obj` files for Delphi Win32
and the COFF64 `.o` files for Delphi Win64, adapting symbols and relocations
to Delphi's linker requirements. Win64 unwind information is preserved.

Use the patched converter rather than an arbitrary upstream objconv binary.

### Building and Installing

From the repository root:

```sh
cd res/static
./compile-static.sh list
./check-posix-linkers.sh
./compile-static.sh all
./install-static.sh
```

The optional [`check-posix-linkers.sh`](check-posix-linkers.sh) probe checks
the actual POSIX zlib partial-link path for each selected target, without
downloading sources or changing the installed statics. It is useful when
setting up or updating cross-toolchains.

A full compilation covers 17 targets: Win32 and Win64, plus Linux, FreeBSD,
OpenBSD, Darwin and Android on the supported x86 and ARM architectures.
Use `list` for the exact target names.

Both target groups (`windows`, `posix`, `linux`, `bsd`, `darwin`,
`android`) and individual targets may be selected, optionally followed by
one or more library names:

```sh
./compile-static.sh windows sqlite3
./compile-static.sh x86_64-linux sqlite3 quickjs zlib libdeflate
./compile-static.sh aarch64-linux libdeflate
./check-posix-linkers.sh arm-linux aarch64-darwin
```

All four libraries are built if no library name is specified.

POSIX objects are compiled with position-independent code (`-fPIC`) by
default, so they can be used when linking shared libraries, e.g. Python
extension modules. PIC does not require the final executable to be a PIE.
For a special non-PIC build, append the optional `NOPIC` parameter:

```sh
./compile-static.sh linux all NOPIC
```

This selects `-fno-pic -fno-pie` for POSIX compilation only.

The compilation stages its output under `res/static/build-static`, leaving
the live `static` folder untouched. Downloaded archives are cached in its
`sources` subfolder, and object format, symbol and archive diagnostics are
written to `logs`. The output and cache paths can be overridden with `OUT`
and `CACHE`, respectively.

[`install-static.sh`](install-static.sh) copies the staged objects and
archives into the corresponding folders under `../../static`. Partial
builds are supported. Use the same `OUT` setting when building and installing,
if overridden. Review staged outputs before installing, especially when
switching build options or updating only some libraries in an existing build
directory.

`./compile-static.sh install` is also available as an installation command.
`./compile-static.sh clean` removes temporary compilation directories and
obsolete staged Windows FPC objects, keeping the final candidates and source
cache.

### Static File Layout

Since 2.5, SQLite3, QuickJS and zlib are distributed as individual native
relocatable objects on POSIX, instead of single-member archives. For zlib,
the individual C modules are combined by the target linker into one
`zlib.o`. This simplifies maintenance and makes reuse by Delphi on POSIX
possible where its object format, ABI and linker support are compatible.

| Target | SQLite3 | QuickJS | zlib | libdeflate |
| --- | --- | --- | --- | --- |
| FPC POSIX | `sqlite3.o` | `quickjs.o` | `zlib.o` | `libdeflatepas.a` |
| FPC Windows | `libsqlite3.a` | `libquickjs.a` | `libz.a` | `libdeflatepas.a` |
| Delphi Win32 | `sqlite3.obj` | `quickjs.obj` | `zlib.obj` | `libdeflate.obj` |
| Delphi Win64 | `sqlite3.o` | `quickjs.o` | `zlib.o` | `libdeflate.o` |

FPC statics are stored in the corresponding compiler target folder, e.g.
`static/x86_64-linux`, whereas the Delphi Windows objects are stored in
`static/delphi`. The separate Win32 SQLite3 XP-compatible build
(`libsqlite3legacyxp.a` / `sqlite3legacyxp.obj`) remains available via the
`SQLITE3_LEGACYXP` conditional. The required `libgcc.a` is also staged for
ARM Linux and the BSD targets.

When migrating from an earlier static package, the obsolete POSIX
`libsqlite3.a`, `libquickjs.a` and `libz.a` can be removed from the live
target folders after installing the corresponding `.o` files. Keep
the Windows archives, `libdeflatepas.a` and any required `libgcc.a`.
Use the matching mORMot 2.5 Pascal units.

## Static Build Validation

After installation, run the companion
[`build-static-tests.sh`](../../test/build-static-tests.sh) script from the
`test` folder, adjusting its `ROOT` and `FPC` paths for your checkout and
FPC installation:

```sh
cd ../../test
./build-static-tests.sh all
# Or validate selected targets only:
./build-static-tests.sh x86_64-linux i386-win32 i386-win32-xp
```

This builds and links `mormot2tests.dpr` against the installed static
files for 18 configurations (the 17 targets plus the Win32 legacy XP
SQLite3 configuration). It checks that the expected static files exist,
uses the FPC internal linker on Windows, and keeps separate executables,
build logs, linker maps and symbol diagnostics where available under
`test/bin/static-validation`.

The script checks **compilation and linking only**. Run the resulting
regression test executables on their respective operating systems and
architectures to validate runtime behavior. Also rebuild and run the test
suite separately with Delphi Win32 and Win64.

In particular, old Delphi Win32 linkers prior to XE2 may fail to preserve
the required SIMD constant alignment in OMF objects. The Pascal-side
libdeflate initialization selects the scalar implementation for these
compilers, and for Win32 systems without OS-supported AVX, without needing
a separate static binary.

## Licensing

Please follow the license terms of each third-party library.

In addition:

- Our patches follow the third-party libraries' terms;
- Our own compilation scripts are published as GPL v3.
