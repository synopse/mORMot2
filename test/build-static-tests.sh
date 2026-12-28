#!/usr/bin/env bash
# Install in /home/ab/dev/lib2/test.
# ./build-static-tests.sh [all | i386-win32 | i386-win32-xp | TARGET ...]
# Compile/link only: run the resulting tests on the appropriate OS/CPU.
set -u
set -o pipefail

ROOT=~/dev/lib2
FPC=~/fpcup/fpc/bin/x86_64-linux/fpc.sh
OUT="$ROOT/test/bin/static-validation"
SRC="$ROOT/src"
STATIC="$ROOT/static"
UNITS="$SRC/app;$SRC/core;$SRC/crypt;$SRC/db;$SRC/lib;$SRC/net;$SRC/orm;$SRC/rest;$SRC/soa;$SRC/script;$SRC/misc;$SRC/tools/mget"
INCLUDES="$SRC;$SRC/core;$SRC/net"

all=(i386-win32 x86_64-win64 i386-win32-xp
     x86_64-linux i386-linux arm-linux aarch64-linux
     i386-freebsd x86_64-freebsd i386-openbsd x86_64-openbsd
     i386-darwin x86_64-darwin aarch64-darwin
     i386-android x86_64-android arm-android aarch64-android)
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
[[ -x "$FPC" && -f "$ROOT/test/mormot2tests.dpr" ]] || {
  echo "Missing FPC wrapper or mormot2tests.dpr" >&2; exit 1;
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
  local name=$1 target=$1 arch os exe dir log lib map
  local -a opts=(-O2 -dNO_UI) files=(libsqlite3.a libquickjs.a libz.a libdeflatepas.a)
  if [[ "$name" == i386-win32-xp ]]; then
    target=i386-win32
    opts+=(-dSQLITE3_LEGACYXP)
    files[0]=libsqlite3legacyxp.a
  fi
  arch=${target%%-*}
  os=${target#*-}
  if [[ "$os" != win* ]]; then
    files=(sqlite3.o quickjs.o zlib.o libdeflatepas.a)
    opts+=("-Fo$STATIC/$target")
  fi
  local -a debug=(-g -gl -gw2)
  case "$target" in
    i386-darwin|x86_64-darwin)
        debug=();;
  esac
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
  for lib in "${files[@]}"; do
    if [[ ! -s "$STATIC/$target/$lib" ]]; then
      echo "Missing $STATIC/$target/$lib" | tee -a "$log"
      return 1
    fi
  done

  echo "=== $name ==="
  if ! "$FPC" -T"$os" -P"$arch" -MDelphi -Sci -Ci -B -Se1 \
      "${debug[@]}" -Xm -veiw "${opts[@]}" \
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

  # Keep the map for checking the actual C symbols selected by the linker.
  map="$dir/mormot2tests.map"
  [[ -s "$map" ]] || map="$dir/$exe.map"
  if [[ -s "$map" ]]; then
    grep -Ei '(^|[[:space:]])_?(sqlite3_initialize|JS_NewRuntime2?|deflateInit_|libdeflate_alloc_compressor)([[:space:]]|$)' \
      "$map" > "$dir/static-symbols.txt" || :
  else
    echo "Note: linker map not found for $name"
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
