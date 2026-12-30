#!/usr/bin/env bash
# Build the release archives from ../../static and update its checksums.
# Usage: ./pack-static.sh [output-directory]
set -euo pipefail

OUT=$(realpath -m "${1:-$HOME/dev/static-release}")
cd "$(dirname "$0")/../../static"
STATIC=$PWD
case "$OUT/" in "$PWD/"*) echo "Output must be outside static/" >&2; exit 1;; esac

# Only package target directories, not README.md or archive checksums.
shopt -s nullglob
targets=(*/)
(( ${#targets[@]} )) || { echo "No static target directories" >&2; exit 1; }

SEVENZIP=7z
command -v "$SEVENZIP" >/dev/null || SEVENZIP=7zz

mkdir -p "$OUT"
TMP=$(mktemp -d "$OUT/.mormot2static.XXXXXX")
trap 'rm -rf -- "$TMP"' EXIT

"$SEVENZIP" a -t7z -mx=9 "$TMP/mormot2static.7z" "${targets[@]}"
tar -czf "$TMP/mormot2static.tgz" "${targets[@]}"

"$SEVENZIP" t "$TMP/mormot2static.7z"
gzip -t "$TMP/mormot2static.tgz"

# Publish one checksum file per archive, containing its relative filename.
cd "$TMP"
for archive in mormot2static.{7z,tgz}; do
  sha256sum "$archive" > "$archive.sha256"
done

# Replace the previous releases only after both archives pass validation.
mv -f mormot2static.{7z,tgz}{,.sha256} "$OUT/"
cp -f "$OUT"/mormot2static.{7z,tgz}.sha256 "$STATIC/"
cd "$OUT"
ls -lh mormot2static.{7z,tgz}
cat mormot2static.{7z,tgz}.sha256
