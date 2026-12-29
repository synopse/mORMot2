#!/usr/bin/env bash
# mORMot 2.5 — Windows ARM64 / ARM64EC static libraries.
# Install beside res/static/compile-static.sh.
# ./compile-winarm.sh [all|aarch64-win64|arm64ec-win64] [all|sqlite3|zlib]
# ./compile-winarm.sh install
set -euo pipefail
cd "$(dirname "$0")"
STATIC=$PWD
ROOT=$(realpath ../..)
OUT="$STATIC/build-static"
CACHE="$OUT/sources"
LLVM="$HOME/toolchains/llvm-mingw-20261215-ucrt-ubuntu-22.04-x86_64/bin"
GNU="$HOME/toolchains/binutils-winarm/bin/aarch64-w64-mingw32"
export PATH="$LLVM:$PATH"

install_static() {
  local target lib file dir count=0
  local -a files
  for target in aarch64-win64 arm64ec-win64; do
    dir="$OUT/$target"
    [[ -d "$dir" && ! -L "$dir" ]] || continue
    for lib in sqlite3 zlib; do
      [[ -s "$dir/$lib.sha256" ]] || continue
      case "$target/$lib" in
        aarch64-win64/sqlite3)
          files=(sqlite3-winarm.o chkstk.S.obj libkernel32-fpc.a libucrt-fpc.a);;
        arm64ec-win64/sqlite3)
          files=(libsqlite3.a libsqlite3-kernel32.a libsqlite3-ucrt.a);;
        */zlib) files=(libz.a);;
      esac
      (cd "$dir"; sha256sum -c "$lib.sha256")
      for file in "${files[@]}"; do
        [[ -s "$dir/$file" ]] || { echo "Missing $target/$file" >&2; return 1; }
      done
      for file in "${files[@]}"; do
        install -D -m 644 "$dir/$file" "$ROOT/static/$target/$file"
        echo "$target/$file"
        count=$((count + 1))
      done
    done
  done
  ((count > 0)) || { echo "No completed WinARM static libraries in $OUT" >&2; return 1; }
  echo "Installed $count files into $ROOT/static"
}

if [[ "${1:-}" == install ]]; then
  [[ $# == 1 ]] || { echo "Usage: $0 install" >&2; exit 1; }
  install_static
  exit 0
fi

case "${1:-all}" in
  all) targets=(aarch64-win64 arm64ec-win64);;
  aarch64-win64|arm64ec-win64) targets=("$1");;
  *) echo "Unknown WinARM target: $1" >&2; exit 1;;
esac
case "${2:-all}" in
  all) libraries=(sqlite3 zlib);;
  sqlite3|zlib) libraries=("$2");;
  *) echo "Unknown WinARM library: $2" >&2; exit 1;;
esac
[[ $# -le 2 ]] || { echo "Too many arguments" >&2; exit 1; }
mkdir -p "$CACHE"

download() {
  if [[ ! -s "$2" ]]; then
    curl -fL --retry 3 "$1" -o "$2.tmp"
    mv "$2.tmp" "$2"
  fi
}

# GNU dlltool creates conventional native ARM64 import objects for FPC.
make_import() {
  local lib="$1" dll="$2" name="$3" pattern="$4" sym
  { echo "LIBRARY $dll"; echo EXPORTS; grep -E "$pattern" imports.txt; } > "$name.def"
  llvm-nm -A --defined-only "$lib" | grep -iF ":$dll:" | awk '{print $NF}' > "$name.symbols"
  while read -r sym; do
    grep -Fxq "__imp_$sym" "$name.symbols" || { echo "Missing $dll export: $sym" >&2; exit 1; }
  done < <(tail -n +3 "$name.def")
  "$GNU-dlltool" -m arm64 -S "$GNU-as" -d "$name.def" -l "lib$name.a"
}

build_sqlite3() (
  local zip="$CACHE/sqlite-amalgamation-3550000.zip" src="$OUT/winarm-sqlite-source" obj
  rm -f "$DST/sqlite3.sha256"
  download https://sqlite.org/2026/sqlite-amalgamation-3550000.zip "$zip"
  mkdir -p "$src"
  cd "$src"
  cp "$STATIC/libsqlite3/"*.c "$STATIC/libsqlite3/"*.h .
  unzip -jo "$zip" '*/sqlite3.c' '*/sqlite3.h' '*/sqlite3ext.h'
  python3 -c 'import hashlib; assert hashlib.sha3_256(open("sqlite3.c","rb").read()).hexdigest()=="0ec0baba5c3f7d2a1b50193495f90d4336bf218d7d10ee29af0c7dedf16d3156", "SQLite source SHA3 mismatch"'
  sh "$STATIC/libsqlite3/patchsqlite3.sh" sqlite3.c > sqlite3patched.c
  grep -Fq 'rc = sqlite3mcHandleAttachKey(' sqlite3patched.c
  grep -Fq 'rc = sqlite3mcHandleMainKey(' sqlite3patched.c
  grep -Eq 'sqlite3mcFileControlPragma.*SQLITE_FCNTL_PRAGMA' sqlite3patched.c

  obj=sqlite3.o
  [[ "$target" != aarch64-win64 ]] || obj=sqlite3-winarm.o
  "$CC" "${FLAGS[@]}" -DWIN64 -D_WINDOWS -DNO_TCL -D_CRT_SECURE_NO_DEPRECATE \
    -D_WIN32_WINNT=0x0601 -DWINVER=0x0601 \
    -c sqlite3mc.c -o "$DST/$obj" 2>&1 | tee "$DST/sqlite3-compile.txt"
  cd "$DST"
  llvm-nm -u "$obj" > sqlite3-undefined.txt
  llvm-nm --defined-only --extern-only "$obj" > sqlite3-defined.txt
  llvm-readobj --file-headers --sections --relocations --unwind "$obj" > sqlite3-coff.txt
  if [[ "$target" == aarch64-win64 ]]; then
    llvm-ar x "$("$CC" -print-libgcc-file-name)" chkstk.S.obj
    awk '$1=="U" {s=$2; sub(/^__imp_/,"",s); if(s !~ /^Codec/ && s!="__chkstk") print s}' \
      sqlite3-undefined.txt | sort -u > imports.txt
    make_import "$("$CC" -print-file-name=libkernel32.a)" KERNEL32.dll kernel32-fpc '^[A-Z]'
    make_import "$("$CC" -print-file-name=libucrtbase.a)" ucrtbase.dll ucrt-fpc '^[a-z_]'
    sha256sum "$obj" chkstk.S.obj libkernel32-fpc.a libucrt-fpc.a > sqlite3.sha256
  else
    rm -f libsqlite3.a
    llvm-ar rcs libsqlite3.a "$obj"
    cp "$("$CC" -print-file-name=libkernel32.a)" libsqlite3-kernel32.a
    cp "$("$CC" -print-file-name=libucrtbase.a)" libsqlite3-ucrt.a
    sha256sum libsqlite3.a libsqlite3-kernel32.a libsqlite3-ucrt.a > sqlite3.sha256
  fi
)

build_zlib() (
  local zip="$CACHE/zlib-1.4.tar.gz" src="$OUT/winarm-zlib-source" name
  local -a objects=()
  rm -f "$DST/zlib.sha256"
  download https://zlib.net/fossils/zlib-1.4.tar.gz "$zip"
  echo "02dd159783677a749c04adbdd02b55b8a2bcc7e054f51b76b549199a916ad584  $zip" | sha256sum -c -
  mkdir -p "$src"
  tar -xzf "$zip" --strip-components=1 -C "$src"
  cd "$DST"
  for name in adler32 crc32 deflate infback inffast inflate inftrees trees zutil; do
    "$CC" "${FLAGS[@]}" -fno-function-sections -fno-data-sections \
      -DZ_SOLO -ffreestanding -I"$src" -c "$src/$name.c" -o "$name.o"
    objects+=("$name.o")
  done
  rm -f libz.a
  if [[ "$target" == aarch64-win64 ]]; then
    "$GNU-ar" rcs libz.a "${objects[@]}"
  else
    llvm-ar rcs libz.a "${objects[@]}"
  fi
  llvm-nm -u libz.a > zlib-undefined.txt
  llvm-readobj --file-headers libz.a > zlib-coff.txt
  sha256sum libz.a > zlib.sha256
)

# Same flags as the successful Stage B/C builds; retain ARM unwind metadata.
FLAGS=(-O2 -march=armv8-a -DNDEBUG -fno-common -fno-lto
  -fno-stack-protector -fno-ident -D__USE_MINGW_ANSI_STDIO=0)
for target in "${targets[@]}"; do
  CC="$LLVM/${target%-win64}-w64-mingw32-clang"
  DST="$OUT/$target"
  mkdir -p "$DST"
  "$CC" --version | tee "$DST/compiler.txt"
  for lib in "${libraries[@]}"; do
    "build_$lib"
    echo "Built $target/$lib"
  done
done
echo "WinARM static candidates: $OUT (live static/ unchanged)"
