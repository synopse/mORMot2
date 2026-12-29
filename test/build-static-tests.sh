#!/usr/bin/env bash
# Install in /home/ab/dev/lib2/test.
# ./build-static-tests.sh [--debug] [all | TARGET ...]
# --debug: generate debug info, linker maps and static-symbols.txt.
# Compile/link only: run the resulting tests on the appropriate OS/CPU.
set -u
set -o pipefail

ROOT=~/dev/lib2
FPC=~/fpcup/fpc/bin/x86_64-linux/fpc.sh
FPCWINARM=~/fpcuptrunk/fpc/bin/x86_64-linux/fpc.sh
OUT="$ROOT/test/bin/static-validation"
SRC="$ROOT/src"
STATIC="$ROOT/static"
UNITS="$SRC/app;$SRC/core;$SRC/crypt;$SRC/db;$SRC/lib;$SRC/net;$SRC/orm;$SRC/rest;$SRC/soa;$SRC/script;$SRC/misc;$SRC/tools/mget"
INCLUDES="$SRC;$SRC/core;$SRC/net"

all=(i386-win32 x86_64-win64 aarch64-win64 i386-win32-xp
     x86_64-linux i386-linux arm-linux aarch64-linux
     i386-freebsd x86_64-freebsd i386-openbsd x86_64-openbsd
     i386-darwin x86_64-darwin aarch64-darwin
     i386-android x86_64-android arm-android aarch64-android)
debug=0
if [[ "${1:-}" == --debug ]]; then
  debug=1
  shift
fi
if [[ $# == 0 || ( $# == 1 && "$1" == all ) ]]; then
  targets=("${all[@]}")
else
  targets=("$@")
fi
for target in "${targets[@]}"; do
  if [[ " ${all[*]} " != *" $target "* ]]; then
    echo "Unknown target: $target" >&2
    exit 1
  fi
done
[[ -f "$ROOT/test/mormot2tests.dpr" ]] || {
  echo "Missing mormot2tests.dpr" >&2; exit 1;
}
cd "$ROOT/test" || exit 1
mkdir -p "$OUT" || exit 1

# As in build_fpc.sh, ignore IDE project options, but restore even after failure.
cfg="$ROOT/test/mormot2tests.cfg"
backup="$cfg.static-validation.$$"
restore_cfg() {
  if [[ -f "$backup" ]]; then
    mv -n -- "$backup" "$cfg"
    if [[ -f "$backup" ]]; then
      echo "Project config changed during build; original saved in $backup" >&2
    fi
  fi
}
trap restore_cfg EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
if [[ -f "$cfg" ]]; then
  mv -- "$cfg" "$backup" || exit 1
fi

build_one() {
  local name=$1 target=$1 arch os exe dir log map compiler="$FPC"
  local -a opts=(-O2 -dNO_UI)
  if [[ "$name" == i386-win32-xp ]]; then
    target=i386-win32
    opts+=(-dSQLITE3_LEGACYXP)
  fi
  arch=${target%%-*}
  os=${target#*-}
  # Native Windows ARM64 is supported by FPC trunk.
  if [[ "$target" == aarch64-win64 ]]; then
    compiler="$FPCWINARM"
  fi
  opts+=("-Fo$STATIC/$target")
  if (( debug )); then
    opts+=(-Xm)
    case "$target" in
      i386-darwin|x86_64-darwin) ;;
      *) opts+=(-g -gl -gw2);;
    esac
  fi
  exe=mormot2tests
  case "$os" in
    win32|win64) exe+=.exe; opts+=(-Xi -CX -XX);;
    linux) opts+=(-CX -XX);;
    darwin)
      case "$arch" in
        i386)           opts+=(-Cg-);;
        x86_64|aarch64) opts+=(-Cg);;
      esac
      ;;
  esac
  dir="$OUT/$name"
  log="$OUT/$name.log"
  mkdir -p "$dir/lib" || return 1
  rm -f -- "$dir/$exe" "$dir/mormot2tests.map" "$dir/$exe.map" \
    "$dir/static-symbols.txt" || return 1
  : > "$log" || return 1
  if [[ ! -x "$compiler" ]]; then
    echo "Missing FPC wrapper: $compiler" | tee -a "$log"
    return 1
  fi

  echo "=== $name ==="
  if ! "$compiler" -T"$os" -P"$arch" -MDelphi -Sci -Ci -B -Se1 \
      -veiw "${opts[@]}" \
      "-Fi$INCLUDES" "-Fu$UNITS" "-Fl$STATIC/$target" \
      "-FU$dir/lib" "-FE$dir" "-o$dir/$exe" \
      "$ROOT/test/mormot2tests.dpr" >>"$log" 2>&1; then
    tail -n 25 "$log"
    return 1
  fi
  if [[ "$os" == win* ]] &&
     grep -Eiq 'switching to external link|using (the )?external linker|linking externally' "$log"; then
    echo "Unexpected external linker on $name" | tee -a "$log"
    return 1
  fi
  [[ -s "$dir/$exe" ]] || { echo "Missing executable: $dir/$exe"; return 1; }

  # Optional diagnostic report from the linker map.
  if (( debug )); then
    map="$dir/mormot2tests.map"
    [[ -s "$map" ]] || map="$dir/$exe.map"
    if [[ -s "$map" ]]; then
      grep -Ei '(^|[[:space:]])_?(sqlite3_initialize|JS_NewRuntime2?|deflateInit_|libdeflate_alloc_compressor|crc32arm64|crc32carm64|aesencryptarm128|gf_mul_h_arm)([[:space:]]|$)' \
        "$map" > "$dir/static-symbols.txt" || :
    else
      echo "Note: linker map not found for $name"
    fi
  fi
  echo "Built $dir/$exe"
}

failed=()
passed=0
for target in "${targets[@]}"; do
  if build_one "$target"; then
    echo "PASS: $target"
    passed=$((passed + 1))
  else
    echo "FAIL: $target (see $OUT/$target.log)"
    failed+=("$target")
  fi
done
echo
echo "Build summary: $passed passed, ${#failed[@]} failed."
echo "Logs and executables: $OUT"
if (( ${#failed[@]} )); then
  printf 'Failed: %s\n' "${failed[@]}"
  exit 1
fi
