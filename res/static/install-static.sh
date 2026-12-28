#!/usr/bin/env bash
# Install the generated mORMot 2.5 static libraries into ../../static.
# Run after compile-static.sh. Partial builds are supported.
set -euo pipefail
cd "$(dirname "$0")"
SRC=$(realpath -m "${OUT:-$PWD/build-static}")
DST=$(realpath -m ../../static)
[[ -d "$SRC" && "$SRC" != "$DST" ]] || { echo "Invalid build directory: $SRC" >&2; exit 1; }

count=0
copy() {
  local rel=$1
  if [[ -s "$SRC/$rel" ]]; then
    install -D -m 644 "$SRC/$rel" "$DST/$rel"
    echo "$rel"
    count=$((count + 1))
  fi
}

for target in $(bash ./compile-static.sh list); do
  case "$target" in
    win32) target=i386-win32;;
    win64) target=x86_64-win64;;
  esac
  if [[ "$target" == *-win* ]]; then
    files=(libsqlite3.a libsqlite3legacyxp.a libquickjs.a libz.a libdeflatepas.a libgcc.a)
  else
    files=(sqlite3.o quickjs.o zlib.o libdeflatepas.a libgcc.a)
  fi
  for lib in "${files[@]}"; do
    copy "$target/$lib"
  done
done
for lib in sqlite3 sqlite3legacyxp quickjs zlib libdeflate; do
  copy "delphi/$lib.obj"
  copy "delphi/$lib.o"
done
((count > 0)) || { echo "No generated static libraries in $SRC" >&2; exit 1; }
echo "Installed $count files into $DST"
