# mORMot 2.5 Static Compilation

For normal use, download the matching [static package](../../static/README.md).
The instructions below are for maintainers rebuilding the official binaries.

## Build targets and sources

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

- [`compile-static.sh`](compile-static.sh) builds [SQLite3](libsqlite3/ReadMe.md),
  [QuickJS](libquickjs/README.md), [zlib](libzlib/README.md) and
  [libdeflate](libdeflate/README.md) for the 17 Intel Windows and POSIX
  targets, including Intel Delphi objects and legacy XP SQLite3. It also
  builds [ARMv8](armv8/README.md) acceleration on AArch64 Linux/Android and
  macOS, and [Delphi LLVM](delphillvm) stubs, including assembly-only iOS/iOS
  simulator.
- [`compile-winarm.sh`](compile-winarm.sh) builds SQLite3, zlib and ARMv8
  acceleration for Windows ARM64 (FPC) and ARM64EC (Delphi), plus
  preliminary ARM64EC interface invocation stubs.

SQLite3, zlib and libdeflate are downloaded at the versions pinned in the
scripts and patched when required. QuickJS is built from the repository's
adapted sources. [Lizard](liblizard) and [SpiderMonkey](libspidermonkey) are
not part of the automated build. Start release builds from a complete
existing static package to preserve ancillary objects not rebuilt here.

## Build environment

Install GCC, binutils, Bash, curl, unzip, patch, Python 3 and the usual Linux
development tools, plus Intel MinGW-w64 and POSIX cross-toolchains/SDKs
(e.g. [fpcupdeluxe](https://github.com/LongDirtyAnimAlf/fpcupdeluxe)).

Adjust paths in the scripts for your environment:

- `FPCUP`: default `~/fpcup`, for POSIX cross-toolchains and SDKs.
- `CROSS32` / `CROSS64`: Intel Windows tool prefixes (defaults
  `i686-w64-mingw32` / `x86_64-w64-mingw32`).
- `OBJCONV`: build our [patched Objconv 2.57](objconv-delphi/README.md)
  before Intel Windows builds or x86_64 Linux SQLite3. The default executable
  is `res/static/objconv-delphi/objconv`.
- `CLANG`: Delphi LLVM assembly and macOS ARMv8 C compiler, defaulting to the
  modern LLVM-MinGW toolchain below. Adjust `LLVM` in both scripts if installed
  elsewhere.

### Windows ARM toolchains

Install the tested LLVM-MinGW UCRT toolchain for Windows ARM64 and ARM64EC
and Delphi LLVM assembly:

```sh
mkdir -p ~/toolchains
cd ~/toolchains
curl -fLO https://github.com/mstorsjo/llvm-mingw/releases/download/20261215/llvm-mingw-20261215-ucrt-ubuntu-22.04-x86_64.tar.xz
tar -xf llvm-mingw-20261215-ucrt-ubuntu-22.04-x86_64.tar.xz
```

For native FPC ARM64, also build GNU binutils 2.44 to generate conventional
COFF import libraries and archives for its internal linker:

```sh
sudo apt install build-essential bison flex texinfo zlib1g-dev libzstd-dev \
  ca-certificates curl xz-utils unzip zip patch python3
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

Adjust `GNU` in `compile-winarm.sh` if needed. Install FPC trunk with the
AArch64/Win64 cross-compiler and RTL in `~/fpcuptrunk`, separately from
stable FPC. Delphi ARM64EC requires its compiler on Windows.

## Build and install

Run from `res/static`:

```sh
./compile-static.sh all
./compile-winarm.sh all
./install-static.sh
./compile-winarm.sh install
```

Both scripts stage candidates in `build-static`, cache downloads in
`sources` under that directory, and log symbol/object diagnostics. Installation
copies completed files to `../../static`. The scripts accept individual
targets and library names; for example:

```sh
./compile-static.sh list
./compile-static.sh windows sqlite3
./compile-static.sh all delphillvm armv8
./compile-winarm.sh all armv8
./compile-winarm.sh arm64ec-win64 delphillvm
./compile-winarm.sh install delphillvm
```

`compile-static.sh` also accepts target groups `windows`, `posix`, `linux`,
`bsd`, `darwin`, `android` and `ios`. POSIX objects use `-fPIC` by default;
append `NOPIC` for non-PIC builds. Use the same `OUT` staging override when
building and installing. `CACHE` overrides the download cache.
`./compile-static.sh clean` removes temporary build files, not final
candidates. [`check-posix-linkers.sh`](check-posix-linkers.sh) is an optional
zlib partial-linking probe.

## Static file layout

| Target | SQLite3 | QuickJS | zlib | libdeflate |
| --- | --- | --- | --- | --- |
| FPC POSIX | `sqlite3.o` | `quickjs.o` | `zlib.o` | `libdeflatepas.a` |
| FPC Intel Windows | `libsqlite3.a` | `libquickjs.a` | `libz.a` | `libdeflatepas.a` |
| Delphi Win32 | `sqlite3.obj` | `quickjs.obj` | `zlib.obj` | `libdeflate.obj` |
| Delphi Win64 (x86_64) | `sqlite3.o` | `quickjs.o` | `zlib.o` | `libdeflate.o` |
| Delphi Linux x64 | `sqlite3.o` | `quickjs.o` | RTL (system zlib) | `deflate.o` |
| FPC Windows ARM64 | `sqlite3-winarm.o`, `chkstk.S.obj`, `libkernel32-fpc.a`, `libucrt-fpc.a` | — | `libz.a` | — |
| Delphi Windows ARM64EC | `libsqlite3.a`, `libsqlite3-kernel32.a`, `libsqlite3-ucrt.a` | — | `libz.a` | — |

FPC and Delphi POSIX use the appropriate `static/<target>` directory; Intel
Delphi uses `static/delphi`. MinGW-w64 archives are used directly by Intel
FPC; patched Objconv converts the Intel Delphi objects, preserving Win64
unwind information. ARM64 and ARM64EC use distinct ABIs and never use Objconv.

Additional assembly files:

| Folder under `static/` | Files |
| --- | --- |
| `x86_64-linux` | `delphi-linux-x64.o` |
| `arm-android` | `delphi-android-arm.o` |
| `aarch64-android` | `delphi-android-arm64.o` |
| `aarch64-darwin` | `delphi-macos-arm64.o`, `armv8.o` |
| `aarch64-ios` | `delphi-ios-arm64.o` |
| `aarch64-iossim` | `delphi-iossim-arm64.o` |
| `aarch64-linux` | `armv8.o`, `sha256armv8.o` (shared with FPC Android) |
| `aarch64-win64` | `armv8.o` |
| `arm64ec-win64` | `libarmv8.a`, `libdelphillvm.a` (preliminary) |

ARM64EC interface stubs support native methods only, without x64 emulation
thunks. Delphi needs the archive directory on its object search path
(`-O`, letter O). Windows ARMv8 statics do not include SHA-256.

Legacy XP SQLite3 uses `libsqlite3legacyxp.a` / `sqlite3legacyxp.obj`, selected
by `SQLITE3_LEGACYXP`. Keep the staged `libgcc.a` for ARM Linux and BSD.
Old POSIX `libsqlite3.a`, `libquickjs.a` and `libz.a` can be removed after
installing their `.o` replacements.

## Validate and package

From `test`, adjust paths in [`build-static-tests.sh`](../../test/build-static-tests.sh)
then run:

```sh
./build-static-tests.sh all
./build-static-tests.sh --debug aarch64-win64
```

This checks compilation/linking in 19 FPC configurations (18 targets plus
legacy XP). Stable FPC is used except for native Windows ARM64, which uses
trunk; `--debug` produces linker maps and symbol diagnostics. Run the tests on
their target systems, including separate Delphi builds, for runtime validation.

From `res/static`, once validated:

```sh
./pack-static.sh
```

This uses 7-Zip, tar, gzip and sha256sum to create and verify
`mormot2static.7z`, `mormot2static.tgz` and their individual `.sha256` files
in `~/dev/static-release` (optional output directory argument). Both `.sha256`
files are also copied into `static/`. Upload the four release files and commit
only the two checksum files, not the generated binaries.

Follow the third-party licenses. Our patches follow the respective library
licenses; compilation scripts are published under GPL v3.
