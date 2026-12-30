# mORMot Static Compilation Reference

This folder contains the sources, patches and build scripts for the C libraries
used by the *mORMot* Open Source framework, version 2.

**For normal use, download the precompiled static files from the latest
[release](https://github.com/synopse/mORMot2/releases) or from
https://synopse.info/files/mormot2static.7z / https://synopse.info/files/mormot2static.tgz
and extract them into the `static` folder of your mORMot2 checkout. We do not
support self-compiled versions.** These instructions are for maintainers and
contributors updating the official static packages.

## Folder Content

- [`libsqlite3`](libsqlite3): SQLite3 with encryption and additional extensions;
- [`libdeflate`](libdeflate): fast in-memory zlib/deflate compression;
- [`libquickjs`](libquickjs): QuickJS JavaScript interpreter;
- [`libzlib`](libzlib): official zlib compression library;
- [`liblizard`](liblizard): LZ5/Lizard compression library;
- [`libspidermonkey`](libspidermonkey): SpiderMonkey JavaScript engine;
- [`armv8`](armv8): AArch64 hardware-accelerated CRC32/CRC32C, AES, PMULL/GHASH and SHA-256;
- [`delphillvm`](delphillvm): Delphi LLVM interface invocation stubs;
- [`objconv-delphi`](objconv-delphi): patched object file converter.

## Static Compilation since mORMot 2.5

The Linux-hosted C-library builds cover **19 architecture/OS/ABI targets**:

| Platform | Targets | Count |
| --- | --- | ---: |
| Windows | `i386-win32`, `x86_64-win64`, `aarch64-win64`, `arm64ec-win64` | 4 |
| Linux | `i386-linux`, `x86_64-linux`, `arm-linux`, `aarch64-linux` | 4 |
| FreeBSD | `i386-freebsd`, `x86_64-freebsd` | 2 |
| OpenBSD | `i386-openbsd`, `x86_64-openbsd` | 2 |
| Darwin (macOS) | `i386-darwin`, `x86_64-darwin`, `aarch64-darwin` | 3 |
| Android | `i386-android`, `x86_64-android`, `arm-android`, `aarch64-android` | 4 |
| **Total** | | **19** |

- [`compile-static.sh`](compile-static.sh) builds SQLite3, QuickJS, zlib and
  libdeflate for the 17 Intel Windows and POSIX targets, including Delphi
  Win32/Win64 objects and the legacy XP SQLite3 build. It also builds the
  Delphi LLVM interface stubs (including assembly-only iOS/iOS simulator
  outputs) and the existing Linux AArch64 CRC/AES/GHASH and SHA-256 objects.
- [`compile-winarm.sh`](compile-winarm.sh) builds SQLite3, zlib and ARMv8
  acceleration for native Windows ARM64 (FPC) and ARM64EC (Delphi), plus
  preliminary Delphi ARM64EC interface stubs.

Both scripts cache the configured upstream sources and use the mORMot patches
and compilation options. QuickJS is built from the repository sources;
Lizard and SpiderMonkey are not part of this automated build.

### Build Environment

On Linux, install GCC, binutils, Bash, curl, unzip, patch, Python 3 and the
usual development tools. Install the Intel MinGW-w64 cross-toolchains and
the POSIX cross-toolchains/SDKs, e.g. using
[fpcupdeluxe](https://github.com/LongDirtyAnimAlf/fpcupdeluxe).

Adjust the paths and SDK versions in the scripts for your environment:

- `FPCUP`: FPC cross-toolchain installation (default `~/fpcup`);
- `CROSS32` / `CROSS64`: Intel Windows tool prefixes (defaults
  `i686-w64-mingw32` / `x86_64-w64-mingw32`);
- `OBJCONV`: patched converter (default `res/static/objconv-delphi/objconv`);
- `CLANG`: Clang for `delphillvm` (defaults to the same LLVM-MinGW
  toolchain as `compile-winarm.sh`; adjust `LLVM` if installed elsewhere).

#### Intel Delphi object conversion

Build our patched [Agner Fog objconv](https://www.agner.org/optimize/) from
[`objconv-delphi`](objconv-delphi) before building the Intel Windows statics.
The MinGW-w64 COFF modules are used directly by FPC, and partially linked
where needed, then converted to OMF32 `.obj` for Delphi Win32 or COFF64
`.o` for Delphi Win64. The converter adapts symbols and relocations,
preserving Win64 unwind information. It is also used for SQLite3 compatibility
symbol renaming on x86_64 Linux. Use our patched version, not upstream objconv.

#### Windows ARM toolchains

On an x86_64 Debian 13 host, install the additional build dependencies:

```sh
sudo apt install build-essential bison flex texinfo zlib1g-dev libzstd-dev \
  ca-certificates curl xz-utils unzip zip patch python3
```

Install the tested LLVM-MinGW UCRT toolchain, which supplies the
`aarch64-w64-mingw32-clang` and `arm64ec-w64-mingw32-clang` compilers:

```sh
mkdir -p ~/toolchains
cd ~/toolchains
curl -fLO https://github.com/mstorsjo/llvm-mingw/releases/download/20261215/llvm-mingw-20261215-ucrt-ubuntu-22.04-x86_64.tar.xz
tar -xf llvm-mingw-20261215-ucrt-ubuntu-22.04-x86_64.tar.xz
```

Native FPC also needs GNU binutils 2.44 to generate conventional ARM64 COFF
import libraries and archives: its internal linker cannot consume the LLVM
mixed-format Kernel32 import archive directly.

```sh
cd ~/toolchains
curl -fLO https://ftp.gnu.org/gnu/binutils/binutils-2.44.tar.xz
tar -xf binutils-2.44.tar.xz
mkdir -p build-binutils-winarm
cd build-binutils-winarm
../binutils-2.44/configure --target=aarch64-w64-mingw32 \
  --prefix="$HOME/toolchains/binutils-winarm" \
  --disable-nls --disable-werror --disable-gprofng
make -j"$(nproc)"
make install
```

Both toolchains are local installations; adjust `LLVM` and `GNU` at the
top of `compile-winarm.sh` if needed. Use the current
`libsqlite3/patchsqlite3.sh`, including its ARM64EC native timer fix.

For native ARM64 Pascal compilation, install FPC trunk with the
AArch64/Win64 cross-compiler and RTL in `~/fpcuptrunk`, separately from
the stable `~/fpcup` installation. Check it with:

```sh
~/fpcuptrunk/fpc/bin/x86_64-linux/fpc.sh -Paarch64 -Twin64 -i
```

Delphi ARM64EC requires the corresponding Delphi compiler on Windows.

### Building and Installing

From the repository root, build and install all targets:

```sh
cd res/static
./compile-static.sh all
./install-static.sh
bash compile-winarm.sh all
bash compile-winarm.sh install
```

Use `./compile-static.sh list` for its target names (`win32` and `win64`
are aliases for `i386-win32` and `x86_64-win64`). It accepts individual
targets or groups (`windows`, `posix`, `linux`, `bsd`, `darwin`, `android`)
followed by optional library names. `delphillvm` and `armv8` also select
only the applicable assembly/acceleration builds, with no C-library rebuild.
The `ios` group (`aarch64-ios`, `aarch64-iossim`) is assembly-only; it is
not part of the 19 C-library targets. The ARM script accepts its two targets
or `all`, followed by one optional library name. Omitting library
selection builds all libraries for that script.

```sh
./compile-static.sh windows sqlite3
./compile-static.sh aarch64-linux libdeflate
./compile-static.sh all delphillvm
./compile-static.sh aarch64-linux armv8
bash compile-winarm.sh arm64ec-win64 sqlite3
bash compile-winarm.sh all armv8
bash compile-winarm.sh install armv8
bash compile-winarm.sh arm64ec-win64 delphillvm
bash compile-winarm.sh install delphillvm
```

POSIX objects use `-fPIC` by default, allowing reuse in shared libraries
without requiring a PIE executable. For a non-PIC build, append `NOPIC`,
e.g. `./compile-static.sh linux all NOPIC` (`-fno-pic -fno-pie`).

The optional [`check-posix-linkers.sh`](check-posix-linkers.sh) probes zlib
partial linking across selected POSIX targets without downloading or installing
sources.

Both scripts stage candidates in `res/static/build-static`, cache downloads
in `sources`, and record object format and symbol diagnostics. Windows ARM
SQLite3/zlib also use SHA256 manifests, and ARMv8 uses a COFF machine-type
check. The install commands support partial builds and copy only completed
static library groups/files into `static`. Review staged outputs first.

For `compile-static.sh`, `OUT` and `CACHE` override staging/cache directories;
use the same `OUT` when installing. `install-static.sh` delegates to
`compile-static.sh install`, and `./compile-static.sh clean` removes temporary
build directories and obsolete staged Intel Windows objects while keeping
the final candidates, sources and logs.

### Packaging the Static Release

After validation, run [`pack-static.sh`](pack-static.sh) from this folder
(requires 7-Zip, tar and gzip):

```sh
./pack-static.sh
```

It creates and verifies `mormot2static.7z` and `mormot2static.tgz` from
`../../static`, together with individual `.sha256` files, in
`~/dev/static-release` (or an output directory supplied as an argument).
Upload these files to the download location; keep the Git repository's
`static` folder free of generated binaries.

### Static File Layout

POSIX SQLite3, QuickJS and zlib use native relocatable objects; the zlib
modules are partially linked into one `zlib.o`. This also allows Delphi
POSIX reuse where the object format, ABI and linker support are compatible.

| Target | SQLite3 | QuickJS | zlib | libdeflate | ARMv8 (Windows) |
| --- | --- | --- | --- | --- | --- |
| FPC POSIX | `sqlite3.o` | `quickjs.o` | `zlib.o` | `libdeflatepas.a` | — |
| FPC Intel Windows | `libsqlite3.a` | `libquickjs.a` | `libz.a` | `libdeflatepas.a` | — |
| Delphi Win32 | `sqlite3.obj` | `quickjs.obj` | `zlib.obj` | `libdeflate.obj` | — |
| Delphi Win64 (x86_64) | `sqlite3.o` | `quickjs.o` | `zlib.o` | `libdeflate.o` | — |
| FPC Windows ARM64 | `sqlite3-winarm.o`, `chkstk.S.obj`, `libkernel32-fpc.a`, `libucrt-fpc.a` | — | `libz.a` | — | `armv8.o` |
| Delphi Windows ARM64EC | `libsqlite3.a`, `libsqlite3-kernel32.a`, `libsqlite3-ucrt.a` | — | `libz.a` | — | `libarmv8.a` |

FPC statics are stored in the corresponding `static/<target>` folder.
Intel Delphi objects use `static/delphi`; ARM64EC archives use
`static/arm64ec-win64`. Do not mix native ARM64 and ARM64EC objects:
they use different ABIs. Neither uses Intel objconv. For Delphi ARM64EC,
add the archive directory to the object search path with
`-O<static/arm64ec-win64>` (letter O).

Use the matching mORMot 2.5 Pascal units. The Windows ARM-enabled units
select SQLite3 and zlib static linking on `OSWINARM`, and select hardware
acceleration at runtime according to CPU capabilities. Windows SHA
acceleration is not part of the ARMv8 object. Existing POSIX AArch64
acceleration objects are separate.

The Delphi LLVM stubs are installed in the corresponding target directories:

| Folder under `static/` | Additional objects |
| --- | --- |
| `x86_64-linux` | `delphi-linux-x64.o` |
| `arm-android` | `delphi-android-arm.o` |
| `aarch64-android` | `delphi-android-arm64.o` |
| `aarch64-darwin` | `delphi-macos-arm64.o` |
| `aarch64-ios` | `delphi-ios-arm64.o` |
| `aarch64-iossim` | `delphi-iossim-arm64.o` |
| `aarch64-linux` | `armv8.o`, `sha256armv8.o` |
| `arm64ec-win64` | `libdelphillvm.a` (preliminary) |

These objects are included in the static package, not in the source folders
under `res/static`. The old per-directory assembly build scripts are no longer
needed. The preliminary Delphi ARM64EC stubs support native interface methods
only (no x64 emulation thunks or call checker). Passing an emulated x64
method address is unsupported. Linking and runtime still need Delphi testing.

The legacy XP SQLite3 build (`libsqlite3legacyxp.a` / `sqlite3legacyxp.obj`)
is selected by `SQLITE3_LEGACYXP`. ARM Linux and BSD also require the
staged `libgcc.a`.

When upgrading, obsolete POSIX `libsqlite3.a`, `libquickjs.a` and `libz.a`
can be removed after installing their `.o` replacements. Keep the Windows
archives, `libdeflatepas.a` and any required `libgcc.a`.

## Static Build Validation

From the `test` folder, run
[`build-static-tests.sh`](../../test/build-static-tests.sh), adjusting its
`ROOT` and FPC wrapper paths to suit your setup:

```sh
./build-static-tests.sh all
./build-static-tests.sh aarch64-win64
./build-static-tests.sh --trunk x86_64-win64 aarch64-win64
./build-static-tests.sh --debug aarch64-win64
```

The script compiles and links `mormot2tests.dpr` for **19 FPC configurations**:
18 FPC targets plus the legacy XP configuration (Delphi ARM64EC is tested
separately). Stable FPC is used by default, except for native Windows ARM64,
which needs trunk. With the updated script, `--trunk` selects trunk for every
target; `--debug` enables debug info, linker maps and `static-symbols.txt`.
Windows uses the FPC internal linker. Executables and logs are stored under
`test/bin/static-validation`.

This checks **compilation and linking only**. Run the regression tests on
the respective operating systems and architectures, including separately
built Delphi Win32, Win64 and ARM64EC tests, to validate runtime behavior.

Note that pre-XE2 Delphi Win32 linkers may not preserve SIMD constant
alignment in OMF objects. The Pascal libdeflate initialization selects
scalar code for these compilers and for Win32 without OS-supported AVX.

## Licensing

Follow the license terms of the third-party libraries. Our patches follow
their respective terms; our compilation scripts are published under GPL v3.
