# SQLite3 with Encryption

mORMot uses SQLite3 with a locally maintained VFS wrapper derived from
[SQLite3MultipleCiphers](https://github.com/utelle/SQLite3MultipleCiphers)
(original MIT license, copyright 2006-2020 Ulrich Telle). The wrapper redirects
encryption and key derivation to the framework's Pascal implementation.
`patchsqlite3.sh` adds the key-related hooks to the upstream amalgamation.

For normal use, download the matching [static package](../../../static/README.md).

## Maintainer build

The versioned [SQLite amalgamation](https://www.sqlite.org/download.html) is
downloaded, verified and patched automatically. The 2.5 build uses SQLite
3.55.0 and a separate 3.53.4 legacy Windows XP build
(`SQLITE3_LEGACYXP`).

From `res/static`:

```sh
./compile-static.sh all sqlite3
./install-static.sh
./compile-winarm.sh all sqlite3
./compile-winarm.sh install sqlite3
```

See the [main compilation reference](../README.md) for toolchains, target
selection, object conversion and validation. No manual amalgamation download
or per-target script is needed.
