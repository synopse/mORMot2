# mORMot 2 Static Files

This folder is intentionally kept free of generated binaries. Download a
package matching your mORMot sources from the
[releases page](https://github.com/synopse/mORMot2/releases), or use the latest
development statics:

- [mormot2static.7z](https://synopse.info/files/mormot2static.7z)
  ([SHA-256](mormot2static.7z.sha256) · [server copy](https://synopse.info/files/mormot2static.7z.sha256))
- [mormot2static.tgz](https://synopse.info/files/mormot2static.tgz)
  ([SHA-256](mormot2static.tgz.sha256) · [server copy](https://synopse.info/files/mormot2static.tgz.sha256))

The package covers [19 C-library targets](../res/static/README.md), plus Delphi assembly objects. Verify the downloaded archive with its corresponding checksum file, then
extract its contents directly into this folder (no additional `static`
subdirectory). For example, from the repository root:

```sh
sha256sum -c mormot2static.tgz.sha256
tar -xzf mormot2static.tgz -C static
```

Keep the static package and framework sources in sync.

## Compiler setup

- **FPC/Lazarus:** the `packages/lazarus/mormot2.lpk` package sets the static
  search paths. For command-line builds, use the matching
  `static/<TargetCPU>-<TargetOS>` directory for library (`-Fl`) and object
  (`-Fo`) searches.
- **Delphi:** Win32/Win64 objects are in `static/delphi`; POSIX objects are
  in their target folders. Delphi Linux x64 uses `sqlite3.o`, `quickjs.o`
  and `deflate.o` from `static/x86_64-linux`, keeping RTL zlib for streaming.
  For Windows ARM64EC, add
  `static/arm64ec-win64` to the object search path (`-O`, letter O).
  Do not mix ARM64 and ARM64EC objects.

Maintainers rebuilding the official archives should follow the
[static compilation reference](../res/static/README.md).
