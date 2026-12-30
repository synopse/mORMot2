# QuickJS JavaScript Engine

The mORMot source is based on [QuickJS](https://bellard.org/quickjs/) by
Fabrice Bellard and Charlie Gordon, via [c-smile's QuickJS fork](https://github.com/c-smile/quickjspp).
It includes mORMot's JSX, BIGNUM and debugger options, strict NaN boxing,
Pascal memory-manager and exception integration. The bundled
`quickjs-version.h` identifies the engine version.

For normal use, download the matching [static package](../../../static/README.md).

## Maintainer build

The central script builds the repository's adapted sources, amalgamating them
into `quickjs2.c` and applying `gcc14-dump-error.patch` when needed.
The separate `quickjs-libc` module is not linked.

From `res/static`:

```sh
./compile-static.sh all quickjs
./install-static.sh
```

See the [main compilation reference](../README.md) for supported targets,
toolchains and Delphi object conversion. QuickJS is not currently built for
Windows ARM64/ARM64EC.
