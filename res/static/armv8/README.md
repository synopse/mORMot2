# mORMot ARMv8 Static

This folder contains the AArch64 hardware-accelerated CRC32/CRC32C, AES,
PMULL/GHASH and SHA-256 sources used by mORMot.

For normal use, download the precompiled static package from the latest
[mORMot release](https://github.com/synopse/mORMot2/releases) or
https://synopse.info/files/mormot2static.7z.

Maintainers can build the Linux and macOS AArch64 objects from `res/static`:

```sh
./compile-static.sh aarch64-linux armv8
./compile-static.sh aarch64-darwin armv8
./install-static.sh
```

This stages and installs `armv8.o` and `sha256armv8.o` in
`static/aarch64-linux` (shared with FPC Android, with X18 reserved),
and a Mach-O `armv8.o` in `static/aarch64-darwin` for FPC macOS ARM64.
The latter uses `CLANG` and needs no SDK; SHA-256 stays in Pascal on macOS.
The Windows ARM64/ARM64EC builds are handled
by `compile-winarm.sh all armv8`, as described in
the [main compilation reference](../README.md); SHA-256 is not part
of the Windows ARMv8 object.
