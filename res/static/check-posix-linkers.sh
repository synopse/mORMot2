#!/usr/bin/env bash
# Quick probe of the actual zlib partial-link path in compile-static.sh.
# Run beside compile-static.sh, without downloading or installing anything.
# Usage: ./check-posix-linkers.sh [TARGET ...]
set -uo pipefail
cd "$(dirname "$0")" || exit 1
[[ -f compile-static.sh ]] || { echo "Missing compile-static.sh" >&2; exit 1; }

# Reuse the production setup and packaging functions without starting a build.
source <(sed -n '/^setup_posix() {/,/^}/p; /^finish_posix() {/,/^}/p' compile-static.sh)
declare -F setup_posix finish_posix >/dev/null || exit 1
stage_gcc_runtime() { :; }  # no GCC runtime required for this probe

FPCUP=${FPCUP:-~/fpcup}
PIC=(-fPIC)
libraries=(zlib)
OUT=$(mktemp -d) || exit 1
trap 'rm -rf -- "$OUT"' EXIT
mkdir -p "$OUT/logs"
printf 'int probe_data = 42;\n' > "$OUT/a.c"
printf 'extern int probe_data; int probe_get(void) { return probe_data; }\n' > "$OUT/b.c"

if [[ $# == 0 ]]; then
  mapfile -t targets < <(bash ./compile-static.sh list | grep -v '^win')
else
  targets=("$@")
fi

failed=()
for target in "${targets[@]}"; do
  echo "=== $target ==="
  (
    set -e
    setup_posix "$target"
    echo "CC=$CC"
    echo "LD=${LD:-<compiler driver>}"
    if [[ "$target" != x86_64-linux && -z ${LD:-} ]]; then
      echo "No target linker selected: update compile-static.sh first" >&2
      exit 1
    fi
    mkdir -p "$OUT/work/$target"
    cd "$OUT/work/$target"
    for src in a b; do
      if [[ "$FPCARCH" == x86_64-openbsd ]]; then
        "$CC" "${FLAGS[@]}" -DZ_SOLO -ffreestanding -S "$OUT/$src.c" -o "$src.s"
        /usr/bin/as --64 -mrelax-relocations=no "$src.s" -o "$src.o"
      else
        "$CC" "${FLAGS[@]}" -DZ_SOLO -ffreestanding -c "$OUT/$src.c" -o "$src.o"
      fi
    done
    finish_posix zlib a.o b.o
    file "$OUT/$target/zlib.o"
    "$NM" "$OUT/$target/zlib.o" > symbols.txt
    grep -Eq '[[:space:]][Tt][[:space:]]_?probe_get$' symbols.txt
    grep -Eq '[[:space:]][Dd][[:space:]]_?probe_data$' symbols.txt
  )
  if [[ $? == 0 ]]; then
    echo "PASS: $target"
  else
    echo "FAIL: $target"
    failed+=("$target")
  fi
done

if (( ${#failed[@]} )); then
  printf 'Failed: %s\n' "${failed[@]}"
  exit 1
fi
echo "All selected linker probes passed."
