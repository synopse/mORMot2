# libdeflate

[libdeflate](https://github.com/ebiggers/libdeflate) provides fast,
whole-buffer DEFLATE, zlib and gzip compression/decompression.
The 2.5 build downloads version 1.27 and applies
[`libdeflate-mormot.patch`](libdeflate-mormot.patch).

The patch redirects allocation to the Pascal memory manager, adds an x86 scalar
fallback for legacy Delphi/Windows configurations and avoids a Windows C runtime
`memcmp` dependency. The upstream license is in [COPYING](COPYING).

For normal use, download the matching [static package](../../../static/README.md).

## Maintainer build

From `res/static`:

```sh
./compile-static.sh all libdeflate
./install-static.sh
```

See the [main compilation reference](../README.md) for toolchains and target
selection. FPC uses `libdeflatepas.a`; Delphi Intel Windows uses converted
objects. Windows ARM64/ARM64EC builds are not currently provided.
