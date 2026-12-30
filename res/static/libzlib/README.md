# zlib

The 2.5 build downloads [zlib 1.4](https://zlib.net/) directly from upstream
and verifies the source archive. The static build uses `Z_SOLO` and
freestanding compilation, with allocation managed by the Pascal code.

For normal use, download the matching [static package](../../../static/README.md).

## Maintainer build

From `res/static`:

```sh
./compile-static.sh all zlib
./install-static.sh
./compile-winarm.sh all zlib
./compile-winarm.sh install zlib
```

See the [main compilation reference](../README.md) for toolchains and target
selection. Generated files are `zlib.o` on POSIX, `libz.a` on Windows
FPC/ARM64EC and converted objects for Intel Delphi.

## License

Copyright notice:

 (C) 1995-2024 Jean-loup Gailly and Mark Adler

  This software is provided 'as-is', without any express or implied
  warranty.  In no event will the authors be held liable for any damages
  arising from the use of this software.

  Permission is granted to anyone to use this software for any purpose,
  including commercial applications, and to alter it and redistribute it
  freely, subject to the following restrictions:

  1. The origin of this software must not be misrepresented; you must not
     claim that you wrote the original software. If you use this software
     in a product, an acknowledgment in the product documentation would be
     appreciated but is not required.
  2. Altered source versions must be plainly marked as such, and must not be
     misrepresented as being the original software.
  3. This notice may not be removed or altered from any source distribution.

  Jean-loup Gailly        Mark Adler
  jloup@gzip.org          madler@alumni.caltech.edu
