#!/usr/bin/env bash
# mORMot 2.5 - Windows and FPC cross-target static libraries.
# Install in ~/dev/lib2/res/static.
# ./compile-static.sh [all|windows|posix|linux|bsd|darwin|android|ios|TARGET] [LIB...] [NOPIC]
# ./compile-static.sh list | install | clean
# Libraries: all, sqlite3, quickjs, zlib, libdeflate, delphillvm, armv8
# delphillvm includes assembly-only iOS/iOS simulator targets; armv8 is Linux/macOS AArch64.
# POSIX uses -fPIC by default; NOPIC requests -fno-pic -fno-pie.
set -euo pipefail
cd "$(dirname "$0")"
STATIC=$PWD
ROOT=$(realpath ../..)
OUT=$(realpath -m "${OUT:-$STATIC/build-static}")
CACHE=$(realpath -m "${CACHE:-$OUT/sources}")
OBJCONV=$(realpath -m "${OBJCONV:-$STATIC/objconv-delphi/objconv}")
FPCUP=${FPCUP:-~/fpcup}
# Use the same modern LLVM toolchain as compile-winarm.sh for Delphi .s files and macOS ARMv8.
LLVM="$HOME/toolchains/llvm-mingw-20261215-ucrt-ubuntu-22.04-x86_64/bin"
CLANG=${CLANG:-"$LLVM/clang"}
ZLIB_VERSION=1.4
LIBDEFLATE_VERSION=1.27
SQLITE_VERSION=3.55.0
SQLITE_XP=3.53.4
ARCH=${1:-all}
[[ $# == 0 ]] || shift
linux=(x86_64-linux i386-linux arm-linux aarch64-linux)
bsd=(i386-freebsd x86_64-freebsd i386-openbsd x86_64-openbsd)
darwin=(i386-darwin x86_64-darwin aarch64-darwin)
android=(i386-android x86_64-android arm-android aarch64-android)
ios=(aarch64-ios aarch64-iossim)
posix=("${linux[@]}" "${bsd[@]}" "${darwin[@]}" "${android[@]}")

# Stage the matching GCC runtime for ARM Linux and BSD.
stage_gcc_runtime() {
  local target=$1 compiler=$2 gcc_runtime
  shift 2
  gcc_runtime=$("$compiler" "$@" -print-libgcc-file-name)
  if [[ ! -s "$gcc_runtime" ]]; then
    gcc_runtime="$ROOT/static/$target/libgcc.a"
  fi
  [[ -s "$gcc_runtime" ]] || { echo "Missing libgcc: $gcc_runtime" >&2; return 1; }
  cp "$gcc_runtime" "$OUT/$target/libgcc.a"
}

install_static() {
  local target lib rel count=0 compiler
  local -a files
  [[ -d "$OUT" && "$OUT" != "$ROOT/static" ]] ||
    { echo "Invalid build directory: $OUT" >&2; return 1; }

  # Older build scripts staged libgcc only for ARM. Complete BSD outputs
  # without rebuilding any of the C libraries.
  for target in "${bsd[@]}"; do
    [[ -d "$OUT/$target" && ! -L "$OUT/$target" ]] || continue
    [[ -s "$OUT/$target/libgcc.a" ]] && continue
    for lib in sqlite3.o quickjs.o zlib.o libdeflatepas.a; do
      if [[ -s "$OUT/$target/$lib" ]]; then
        compiler="$FPCUP/cross/bin/$target/$target"
        [[ "$target" != *-freebsd ]] || compiler+=12
        stage_gcc_runtime "$target" "$compiler-gcc"
        break
      fi
    done
  done

  # Install platform-specific static archives and objects.
  for target in i386-win32 x86_64-win64 "${posix[@]}" "${ios[@]}" delphi; do
    [[ -d "$OUT/$target" && ! -L "$OUT/$target" ]] || continue
    if [[ "$target" == delphi ]]; then
      files=(sqlite3.obj sqlite3.o sqlite3legacyxp.obj quickjs.obj quickjs.o
        zlib.obj zlib.o libdeflate.obj libdeflate.o)
    elif [[ "$target" == *-win* ]]; then
      files=(libsqlite3.a libsqlite3legacyxp.a libquickjs.a libz.a
        libdeflatepas.a libgcc.a)
    elif [[ "$target" == aarch64-ios* ]]; then
      files=() # Delphi assembly only
    else
      files=(sqlite3.o quickjs.o zlib.o libdeflatepas.a libgcc.a)
    fi
    case "$target" in
      x86_64-linux) files+=(delphi-linux-x64.o deflate.o);;
      aarch64-linux) files+=(armv8.o sha256armv8.o);;
      arm-android) files+=(delphi-android-arm.o);;
      aarch64-android) files+=(delphi-android-arm64.o);;
      aarch64-darwin) files+=(delphi-macos-arm64.o armv8.o);;
      aarch64-ios) files+=(delphi-ios-arm64.o);;
      aarch64-iossim) files+=(delphi-iossim-arm64.o);;
    esac
    for lib in "${files[@]}"; do
      rel="$target/$lib"
      [[ -s "$OUT/$rel" ]] || continue
      install -D -m 644 "$OUT/$rel" "$ROOT/static/$rel"
      echo "$rel"
      count=$((count + 1))
    done
  done
  ((count > 0)) || { echo "No generated static libraries in $OUT" >&2; return 1; }
  echo "Installed $count files into $ROOT/static"
}

clean_static() {
  local dir target count=0
  # Remove only the work directories made by mktemp during compilation.
  # Keep the downloaded archives, logs and final candidates.
  case "$OUT" in
    /|"$ROOT"|"$STATIC"|"$ROOT/static"|"$ROOT/static/"*)
      echo "Refusing to clean $OUT" >&2; return 1;;
  esac
  for dir in "$OUT"/sqlite-*-[36][24].?????? "$OUT"/quickjs-[36][24].?????? \
             "$OUT"/zlib-[36][24].?????? "$OUT"/libdeflate-[36][24].??????; do
    [[ -d "$dir" && ! -L "$dir" ]] || continue
    [[ "$CACHE" != "$dir" && "$CACHE" != "$dir/"* ]] || continue
    rm -rf -- "$dir"
    count=$((count + 1))
  done
  # Forget obsolete loose Windows FPC objects; keep POSIX .o outputs.
  # These names are never removed from the live static/ tree or Delphi folder.
  for target in i386-win32 x86_64-win64; do
    dir="$OUT/$target"
    [[ -d "$dir" && ! -L "$dir" ]] || continue
    rm -f -- "$dir"/{sqlite3,sqlite3legacyxp,quickjs,zlib,libdeflate}.o \
      "$dir"/libdeflate_{u,cf,a,c,dc,dd,zc,zd}.o
  done
  echo "Removed $count temporary build directories and obsolete FPC objects."
  echo "Static archives, final objects, sources and logs kept."
}

case "$ARCH" in
  install) install_static; exit 0;;
  clean) clean_static; exit 0;;
  all) arches=(win32 win64 "${posix[@]}" "${ios[@]}");;
  windows) arches=(win32 win64);;
  posix) arches=("${posix[@]}" "${ios[@]}");;
  linux) arches=("${linux[@]}");;
  bsd) arches=("${bsd[@]}");;
  darwin) arches=("${darwin[@]}" "${ios[@]}");;
  android) arches=("${android[@]}");;
  ios) arches=("${ios[@]}");;
  list) printf '%s\n' win32 win64 "${posix[@]}" "${ios[@]}"; exit 0;;
  win32|i386-win32) arches=(win32);;
  win64|x86_64-win64) arches=(win64);;
  *) if [[ " ${posix[*]} ${ios[*]} " == *" $ARCH "* ]]; then arches=("$ARCH");
     else echo "Unknown target: $ARCH (use $0 list)" >&2; exit 1; fi;;
esac
PIC=(-fPIC)
libraries=()
for lib in "$@"; do
  case "$lib" in
    NOPIC) PIC=(-fno-pic -fno-pie);;
    all) libraries+=(sqlite3 quickjs zlib libdeflate delphillvm armv8);;
    sqlite3|quickjs|zlib|libdeflate|delphillvm|armv8) libraries+=("$lib");;
    *) echo "Unknown library: $lib" >&2; exit 1;;
  esac
done
[[ ${#libraries[@]} != 0 ]] || libraries=(sqlite3 quickjs zlib libdeflate delphillvm armv8)
mkdir -p "$OUT"/{delphi,i386-win32,x86_64-win64,logs} "$CACHE"

download() {
  local url=$1 file=$2 tmp
  if [[ ! -s "$file" ]]; then
    tmp=$(mktemp "$CACHE/download.XXXXXX")
    curl -fL --retry 3 "$url" -o "$tmp"
    mv "$tmp" "$file"
  fi
}

# POSIX: single native objects; libdeflate also keeps an archive for FPC.
finish_posix() {
  local name=$1 archive input output
  shift
  local -a objects=("$@") arflags=(rcs)
  case "$name" in
    zlib) archive=libz.a;;
    libdeflate) archive=libdeflatepas.a;;
    *) archive="lib$name.a";;
  esac
  # The historical Android and Darwin scripts deliberately did not strip.
  for input in "${objects[@]}"; do
    if [[ -n "$STRIP" ]]; then
      if [[ "$name" == libdeflate && ( "$FPCARCH" == arm-linux || "$FPCARCH" == aarch64-linux ) ]]; then
        "$STRIP" -d "$input"
      else
        "$STRIP" -d -x "$input"
      fi
    fi
  done
  # Preserve mORMot's older glibc pthread/dlopen shims (historical mORMot 1/2 build).
  # Only redirect on x86_64 Linux, where these Pascal wrappers are available.
  if [[ "$FPCARCH" == x86_64-linux && "$name" == sqlite3 ]]; then
    "$OBJCONV" -np:pthread:_pthread -np:dl:_dl "${objects[0]}" sqlite3-compat.o
    mv sqlite3-compat.o "${objects[0]}"
  fi
  # Preserve older glibc compatibility on 64-bit Linux.
  local glibc= objcopy=objcopy
  case "$FPCARCH" in
    x86_64-linux) glibc=GLIBC_2.2.5;;
    aarch64-linux)
      glibc=GLIBC_2.17
      objcopy="${CC%-gcc}-objcopy";;
  esac
  if [[ -n "$glibc" ]]; then
    case "$name" in
      sqlite3)
        "$objcopy" --redefine-sym "fcntl64=fcntl@$glibc" \
          --redefine-sym "log=log@$glibc" "${objects[0]}";;
      quickjs)
        # Recent glibc headers inline atoi() via __isoc23_strtol().
        "$objcopy" --redefine-sym "__isoc23_strtol=strtol@$glibc" \
          --redefine-sym "exp=exp@$glibc" \
          --redefine-sym "log=log@$glibc" \
          --redefine-sym "log2=log2@$glibc" \
          --redefine-sym "pow=pow@$glibc" \
          --redefine-sym "hypot=hypot@$glibc" \
          --redefine-sym "fmod=fmod@$glibc" "${objects[0]}";;
    esac
  fi
  if [[ "$name" == libdeflate ]]; then
    output=$archive
    [[ "$FPCARCH" != *-darwin ]] || arflags=(--format=darwin rcs)
    "$AR" "${arflags[@]}" "$output" "${objects[@]}"
    "$AR" t "$output" > "$OUT/logs/$FPCARCH-$name-members.txt"
    if [[ "$FPCARCH" == x86_64-linux ]]; then
      # Delphi Linux needs a named ELF object, not a -l archive search.
      # Reuse the same PIC modules as the FPC archive.
      "$CC" "${MACHINE[@]}" -r -nostdlib -no-pie -o deflate.o "${objects[@]}"
      [[ -s deflate.o ]] || { echo "Missing output: deflate.o" >&2; return 1; }
      "$NM" -u deflate.o > "$OUT/logs/$FPCARCH-deflate-undefined.txt"
      file deflate.o > "$OUT/logs/$FPCARCH-deflate-format.txt"
      grep -q 'relocatable' "$OUT/logs/$FPCARCH-deflate-format.txt"
    fi
  else
    output="$name.o"
    if [[ "$name" == zlib ]]; then
      # Cross compiler drivers may select the host linker or fail to find ld.
      if [[ -n "$LD" ]]; then
        local -a ldflags=(-r)
        case "$FPCARCH" in
          i386-linux) ldflags+=(-m elf_i386);;
          i386-darwin) ldflags+=(-arch i386 -macosx_version_min 10.11);;
          x86_64-darwin) ldflags+=(-arch x86_64 -macosx_version_min 10.13);;
          aarch64-darwin) ldflags+=(-arch arm64 -macosx_version_min 11.0);;
        esac
        "$LD" "${ldflags[@]}" -o "$output" "${objects[@]}"
      else
        "$CC" "${MACHINE[@]}" -r -nostdlib -o "$output" "${objects[@]}"
      fi
    fi
  fi
  [[ -s "$output" ]] || { echo "Missing output: $output" >&2; return 1; }
  "$NM" -u "$output" > "$OUT/logs/$FPCARCH-$name-undefined.txt"
  if [[ "$name" == libdeflate ]]; then
    file "${objects[@]}" > "$OUT/logs/$FPCARCH-$name-format.txt"
  else
    file "$output" > "$OUT/logs/$FPCARCH-$name-format.txt"
    grep -Eq 'relocatable|Mach-O .* object' "$OUT/logs/$FPCARCH-$name-format.txt"
  fi
  cp "$output" "$OUT/$FPCARCH/"
  if [[ "$name" == libdeflate && "$FPCARCH" == x86_64-linux ]]; then
    cp deflate.o "$OUT/$FPCARCH/"
    echo "Built $FPCARCH/deflate.o"
  fi
  if [[ "$name" != libdeflate ]]; then
    rm -f "$OUT/$FPCARCH/$archive" "$OUT/logs/$FPCARCH-$name-members.txt"
  fi
  echo "Built $FPCARCH/$output"
}

# Windows: FPC archives contain original COFF modules; Delphi uses partial linking.
finish() {
  local object
  for object in "${@:2}"; do
    [[ -s "$object" ]] || { echo "Missing compiled object: $object" >&2; return 1; }
  done
  if [[ "$WINDOWS" == 0 ]]; then finish_posix "$@"; return; fi
  local name=$1 sym target old new input archive
  shift
  local -a objects=("$@")
  [[ ${#objects[@]} -gt 0 ]] || return 1
  case "$name" in
    zlib) archive=libz.a;;
    libdeflate) archive=libdeflatepas.a;;
    *) archive="lib$name.a";;
  esac
  local coff="$PWD/$name-coff.o" candidate="$PWD/$name-delphi.$EXT"
  local -a renames=() math sections
  # Prepare each original module independently, preserving its relocations.
  for input in "${objects[@]}"; do
    "$STRIP" -d -x "$input"
    "$OBJCOPY" --remove-section=.drectve "$input"
  done
  rm -f "$archive"
  "$AR" rcs "$archive" "${objects[@]}"
  "$AR" t "$archive" > "$OUT/logs/$FPCARCH-$name-members.txt"
  # Only the Delphi candidate needs a single COFF object.
  if [[ ${#objects[@]} == 1 ]]; then
    cp "${objects[0]}" "$coff"
  else
    "$LD" -r -o "$coff" "${objects[@]}"
  fi
  "$NM" -u "$coff" | awk 'NF {print $NF}' | sort -u > "$OUT/logs/$FPCARCH-$name-undefined.txt"
  # Preserve indirect Windows/CRT import semantics: these are pointer variables,
  # not callable Pascal functions. The prefix matches mORMot's RTL shims.
  while read -r sym; do
    if [[ "$name" == sqlite3 ]]; then
      case "$sym" in
        _AcquireSRWLockExclusive@4|AcquireSRWLockExclusive|\
        _ReleaseSRWLockExclusive@4|ReleaseSRWLockExclusive|\
        _GetTickCount64@0|GetTickCount64)
          target=${sym#_}
          target=${target%%@*}
          renames+=("-nr:$sym:sqlite_$target")
          continue
          ;;
      esac
    fi
    if [[ $BITS == 32 && $sym =~ ^__imp__(_?[^@]+)(@[0-9]+)?$ ]]; then
      target=${BASH_REMATCH[1]#_}
      renames+=("-nr:$sym:imp_$target")
    elif [[ $BITS == 64 && $sym == __imp_* ]]; then
      target=${sym#__imp_}; target=${target#_}
      renames+=("-nr:$sym:imp_$target")
    elif [[ $BITS == 32 && $sym =~ ^_([^@]+)@[0-9]+$ ]]; then
      renames+=("-nr:$sym:${BASH_REMATCH[1]}")
    fi
  done < "$OUT/logs/$FPCARCH-$name-undefined.txt"
  if [[ "$name" == quickjs ]]; then
    math=(round:r0und trunc:trunk sqrt:sq4t exit:ex1t cos:c0s sin:s1n exp:e4p)
    for sym in "${math[@]}"; do
      old=${sym%%:*}; new=${sym#*:}
      [[ $BITS == 64 ]] || old="_$old"
      if grep -Fxq "$old" "$OUT/logs/$FPCARCH-$name-undefined.txt"; then
        renames+=("-nr:$old:$new")
      fi
    done
  fi
  if [[ $BITS == 32 ]]; then
    # Proven Delphi 7-compatible (also works on modern dcc32).
    sections=()
    "$OBJDUMP" -h "$coff" > "$PWD/sections.txt"
    while IFS=: read -r old new; do
      if awk -v s="$old" '$2==s {found=1} END{exit !found}' "$PWD/sections.txt"; then
        sections+=("-nr:$old:$new")
      fi
    done <<'SECTIONS'
.text:_TEXT
.data:_DATA
.bss:_BSS
.rdata:CONST
.rdata$zzz:$zzz
SECTIONS
    "$OBJCONV" -fomf32 -nu- -nd "${sections[@]}" "${renames[@]}" "$coff" "$candidate"
  else
    # XE2 and later support Microsoft-style COFF64, not ELF64 universally.
    # objconv v4 removes empty COFF64 function AUX records natively.
    # Preserve .pdata/.xdata and their image-relative relocations.
    "$OBJCONV" -fcoff64 -xp "${renames[@]}" "$coff" "$candidate"
    "$OBJDUMP" -f -h "$candidate" > "$OUT/logs/delphi64-$name-format.txt"
    grep -q 'file format pe-x86-64' "$OUT/logs/delphi64-$name-format.txt"
    "$OBJDUMP" -h "$coff" > "$PWD/sections.txt"
    for sym in .pdata .xdata; do
      if awk -v s="$sym" '$2==s {found=1} END{exit !found}' "$PWD/sections.txt"; then
        awk -v s="$sym" '$2==s {found=1} END{exit !found}' "$OUT/logs/delphi64-$name-format.txt" ||
          { echo "Missing Win64 unwind section $sym in $candidate" >&2; exit 1; }
      fi
    done
    "$NM" -u "$candidate" > "$OUT/logs/delphi64-$name-undefined.txt"
  fi
  # The converter itself can dump the OMF external/public symbols.
  "$OBJCONV" -ds "$candidate" > "$OUT/logs/delphi$BITS-$name-symbols.txt"
  cp "$archive" "$OUT/$FPCARCH/$archive"
  cp "$candidate" "$OUT/delphi/$name.$EXT"
  # Remove stale staged merged objects from previous runs (not live static/).
  rm -f "$OUT/$FPCARCH/$name.o"
  echo "Built $FPCARCH/$archive and delphi/$name.$EXT"
}

build_sqlite_version() (
  local version=$1 name=$2 code hash zip
  local src="$STATIC/libsqlite3"
  case "$version" in
    3.55.0) code=3550000; hash=0ec0baba5c3f7d2a1b50193495f90d4336bf218d7d10ee29af0c7dedf16d3156;;
    3.53.4) code=3530400; hash=67f423e9ebbbdc473cbc4772c872ee6b89f31fde4ed0279a5c25d5f65c043a16;;
    *) echo "Unknown SQLite version: $version" >&2; exit 1;;
  esac
  zip="$CACHE/sqlite-amalgamation-$code.zip"
  download "https://sqlite.org/2026/sqlite-amalgamation-$code.zip" "$zip"
  cd "$(mktemp -d "$OUT/sqlite-$version-$BITS.XXXXXX")"
  # Preserve the locally maintained mORMot SQLite3MultipleCiphers wrapper,
  # VFS, bundled extensions and compile-time flags.
  cp "$src"/*.c "$src"/*.h .
  unzip -jo "$zip" '*/sqlite3.c' '*/sqlite3.h' '*/sqlite3ext.h'
  # Source integrity check only (not the old COFF64 post-processing script).
  python3 -c 'import hashlib,sys; assert hashlib.sha3_256(open("sqlite3.c","rb").read()).hexdigest()==sys.argv[1], "SQLite source SHA3 mismatch"' "$hash"
  sh "$src/patchsqlite3.sh" sqlite3.c > sqlite3patched.c
  grep -Fq 'rc = sqlite3mcHandleAttachKey(' sqlite3patched.c
  grep -Fq 'rc = sqlite3mcHandleMainKey(' sqlite3patched.c
  grep -Eq 'sqlite3mcFileControlPragma.*SQLITE_FCNTL_PRAGMA' sqlite3patched.c
  local winver=0x0601
  [[ "$name" != sqlite3legacyxp ]] || winver=0x0501
  if [[ "$WINDOWS" == 1 ]]; then
    "$CC" "${FLAGS[@]}" "-DWIN$BITS" -D_WINDOWS -DNO_TCL -D_CRT_SECURE_NO_DEPRECATE \
      "-D_WIN32_WINNT=$winver" "-DWINVER=$winver" -c sqlite3mc.c -o sqlite3.o
  else
    local -a extra=()
    case "$FPCARCH" in
      arm-linux|aarch64-linux) extra+=(-O1);;
    esac
    if [[ "$FPCARCH" == x86_64-openbsd ]]; then
      "$CC" "${FLAGS[@]}" "${extra[@]}" -DNO_TCL -D_CRT_SECURE_NO_DEPRECATE \
        -S sqlite3mc.c -o sqlite3.s
      /usr/bin/as --64 -mrelax-relocations=no sqlite3.s -o sqlite3.o
    else
      "$CC" "${FLAGS[@]}" "${extra[@]}" -DNO_TCL -D_CRT_SECURE_NO_DEPRECATE \
        -c sqlite3mc.c -o sqlite3.o
    fi
  fi
  finish "$name" sqlite3.o
)

build_sqlite3() {
  build_sqlite_version "$SQLITE_VERSION" sqlite3
  if [[ "$WINDOWS" == 1 && $BITS == 32 ]]; then
    # Frozen opt-in XP static, never a DLL. No custom mutex or XP source patch.
    build_sqlite_version "$SQLITE_XP" sqlite3legacyxp
  fi
}

build_quickjs() (
  local src="$STATIC/libquickjs"
  cd "$(mktemp -d "$OUT/quickjs-$BITS.XXXXXX")"
  cp "$src"/*.c "$src"/*.h .
  if ! grep -Eq '^extern void js_std_dump_error\(JSContext \*ctx\);' quickjs.c; then
    patch --batch --forward -p0 < "$src/gcc14-dump-error.patch"
  fi
  cat cutils.h cutils.c libbf.c libregexp.c libunicode.c quickjs.c > quickjs2.c
  local -a extra=()
  if [[ "$WINDOWS" == 1 ]]; then
    extra=(-DWIN32 -DGCCWIN -D_WINDOWS)
  else
    case "$FPCARCH" in
      arm-linux|aarch64-linux) extra=(-O1);;
      *-linux|*-freebsd|*-openbsd)
        extra=(-include limits.h);;
      i386-darwin)
        extra+=(-include limits.h -include sys/time.h)
        sed -i 's/clock_gettime(CLOCK_REALTIME, &ts);/{ struct timeval tv; gettimeofday(\&tv, NULL); ts.tv_sec = tv.tv_sec; ts.tv_nsec = tv.tv_usec * 1000; }/' quickjs2.c
        ;;
      *-darwin)
        extra+=(-include limits.h)
        ;;
    esac
  fi
  case "$FPCARCH" in
    i386-freebsd|i386-openbsd)
        extra+=(-march=i686);;
  esac
  if [[ "$FPCARCH" == x86_64-openbsd ]]; then
    "$CC" "${FLAGS[@]}" "${extra[@]}" -std=c99 -D_GNU_SOURCE \
      -DCONFIG_BIGNUM -DJS_STRICT_NAN_BOXING -DCONFIG_JSX -DCONFIG_DEBUGGER \
      -S quickjs2.c -o quickjs.s || exit 1
    /usr/bin/as --64 -mrelax-relocations=no quickjs.s -o quickjs.o || exit 1
  else
    "$CC" "${FLAGS[@]}" "${extra[@]}" -std=c99 -D_GNU_SOURCE \
      -DCONFIG_BIGNUM -DJS_STRICT_NAN_BOXING -DCONFIG_JSX -DCONFIG_DEBUGGER \
      -c quickjs2.c -o quickjs.o || exit 1
  fi
  finish quickjs quickjs.o
)

build_zlib() (
  local zip="$CACHE/zlib-$ZLIB_VERSION.tar.gz" name
  download "https://zlib.net/fossils/zlib-$ZLIB_VERSION.tar.gz" "$zip"
  echo "02dd159783677a749c04adbdd02b55b8a2bcc7e054f51b76b549199a916ad584  $zip" | sha256sum -c -
  cd "$(mktemp -d "$OUT/zlib-$BITS.XXXXXX")"
  mkdir src; tar -xzf "$zip" --strip-components=1 -C src
  grep -Eq '^#define[[:space:]]+ZLIB_VERSION[[:space:]]+"1\.4"' src/zlib.h
  local -a objects=()
  for name in adler32 crc32 deflate infback inffast inflate inftrees trees zutil; do
    if [[ "$FPCARCH" == x86_64-openbsd ]]; then
      "$CC" "${FLAGS[@]}" -DZ_SOLO -ffreestanding -Isrc -S "src/$name.c" -o "$name.s"
      /usr/bin/as --64 -mrelax-relocations=no "$name.s" -o "$name.o"
    else
      "$CC" "${FLAGS[@]}" -DZ_SOLO -ffreestanding -Isrc -c "src/$name.c" -o "$name.o"
    fi
    objects+=("$name.o")
  done
  finish zlib "${objects[@]}"
)

build_libdeflate() (
  local zip="$CACHE/libdeflate-$LIBDEFLATE_VERSION.tar.gz"
  download "https://github.com/ebiggers/libdeflate/archive/refs/tags/v$LIBDEFLATE_VERSION.tar.gz" "$zip"
  if [[ -n ${LIBDEFLATE_SHA256:-} ]]; then
    printf '%s  %s\n' "$LIBDEFLATE_SHA256" "$zip" | sha256sum -c -
  fi
  cd "$(mktemp -d "$OUT/libdeflate-$BITS.XXXXXX")"
  mkdir src; tar -xzf "$zip" --strip-components=1 -C src
  [[ $(awk '$2 == "LIBDEFLATE_VERSION_STRING" { print $3 }' src/libdeflate.h) == "\"$LIBDEFLATE_VERSION\"" ]]
  patch --batch --forward --fuzz=0 -d src -p1 < "$STATIC/libdeflate/libdeflate-mormot.patch"
  # Keep runtime dispatch even for Win32. Pascal initialization selects XP scalar.
  local -a extra=()
  if [[ "$WINDOWS" == 1 ]]; then
    extra+=(-DMORMOT_LIBDEFLATE_MEMCMP)
    if [[ $BITS == 32 ]]; then
      extra+=(-mstackrealign -mno-sse -mno-sse2 -mno-avx -D_WIN32_WINNT=0x0501)
    fi
  fi
  local standard=c11
  [[ "$WINDOWS" == 1 ]] || standard=gnu11 # expose POSIX feature APIs (e.g. O_CLOEXEC on ARM)
  # Keep the existing object/link order, but do not accept partial outputs.
  local source object
  for source in \
    src/lib/{utils,adler32,crc32,deflate_compress,deflate_decompress,zlib_compress,zlib_decompress}.c \
      "src/lib/$CPU_FAMILY/cpu_features.c"; do
    object="${source##*/}"
    object="${object%.c}"
    if [[ "$FPCARCH" == *-openbsd ]]; then
       "$CC" "${FLAGS[@]}" "${extra[@]}" "-std=$standard" \
             -Isrc -S "$source" -o "$object.s" || exit 1

    /usr/bin/as --"$BITS" -mrelax-relocations=no \
      "$object.s" -o "$object.o" || exit 1
      else
       "$CC" "${FLAGS[@]}" "${extra[@]}" "-std=$standard" \
        -Isrc -c "$source" -o "$object.o" || exit 1
      fi
    [[ -s "$object.o" ]] || {
      echo "Missing compiled object: $object.o" >&2
      exit 1
    }
  done
  finish libdeflate ./*.o
)

# Toolchains from the Debian 13 diagnostic report, with the old Intel Darwin SDK.
setup_posix() {
  FPCARCH=$1; WINDOWS=0; EXT=o; LD=
  local bin="$FPCUP/cross/bin" sdk="$FPCUP/cross/lib/all-darwin"
  local prefix=
  CPU_FAMILY=x86; BITS=32
  MACHINE=()
  case "$FPCARCH" in
    x86_64-linux)
      # No native old-glibc x86_64 C compiler in the report. Allow an override.
      CC=${CC_X86_64_LINUX:-gcc}
      AR=${AR_X86_64_LINUX:-ar}; NM=${NM_X86_64_LINUX:-nm}; STRIP=${STRIP_X86_64_LINUX:-strip}
      MACHINE=(-m64 -march=x86-64 -mno-avx)
      if [[ -n ${SYSROOT_X86_64_LINUX:-} ]]; then MACHINE+=("--sysroot=$SYSROOT_X86_64_LINUX"); fi;;
    i386-linux)
      prefix="$bin/$FPCARCH/i386-linux"
      MACHINE=(-m32 -march=i686);;
    arm-linux)
      prefix="$bin/$FPCARCH/arm-linux-gnueabihf"
      MACHINE=(-marm -march=armv7-a+fp -mfpu=vfpv3
        -mfloat-abi=hard
          -isystem "$bin/$FPCARCH/include")
      CPU_FAMILY=arm;;
    aarch64-linux)
      prefix="$bin/$FPCARCH/aarch64-linux"
      MACHINE=(-march=armv8-a)
      CPU_FAMILY=arm;;
    *-freebsd)
      prefix="$bin/$FPCARCH/${FPCARCH}12"
      MACHINE=();;
    *-openbsd)
      prefix="$bin/$FPCARCH/$FPCARCH"
      MACHINE=();;
    *-android)
      CC="$bin/all-android/bin/clang"
      local triple toolprefix
      case "$FPCARCH" in
        i386-android) triple=i686-linux-android21; toolprefix=i686-linux-android;;
        x86_64-android) triple=x86_64-linux-android21; toolprefix=x86_64-linux-android;;
        arm-android) triple=armv7a-linux-androideabi21; toolprefix=arm-linux-androideabi; CPU_FAMILY=arm;;
        aarch64-android) triple=aarch64-linux-android21; toolprefix=aarch64-linux-android; CPU_FAMILY=arm;;
      esac
      MACHINE=("--target=$triple" "--sysroot=$bin/all-android/sysroot" -Wno-pointer-sign)
      if [[ "$FPCARCH" == arm-android ]]; then MACHINE+=(-marm -mfpu=vfpv3-d16 -mfloat-abi=softfp); fi
      LD="$bin/all-android/bin/$toolprefix-ld.bfd"
      AR="$bin/all-android/bin/$toolprefix-ar"
      NM="$bin/all-android/bin/$toolprefix-nm"
      STRIP=;;
    i386-darwin)
      # Match the working historical 32-bit Darwin compiler, not a modern SDK.
      CC="$FPCUP/__darwin/bin/x86-darwin/i386-apple-darwin15-clang"
      LD="${CC%-clang}-ld"
      MACHINE=(-target i386-apple-darwin15 -isysroot "$FPCUP/__darwin/lib/x86-darwin/MacOSX10.11.sdk" -m32 -Wno-pointer-sign)
      AR="$bin/all-apple-old/bin/llvm-ar"; NM="$bin/all-apple-old/bin/llvm-nm"; STRIP=;;
    x86_64-darwin|aarch64-darwin)
      CC="$bin/all-apple/bin/${FPCARCH%-darwin}-apple-darwin19-clang"
      LD="${CC%-clang}-ld"
      MACHINE=(-isysroot "$sdk/MacOSX12.3.sdk" -Wno-pointer-sign)
      if [[ "$FPCARCH" == aarch64-darwin ]]; then
        CPU_FAMILY=arm; MACHINE+=(-mmacosx-version-min=11.0)
      else
        MACHINE+=(-mmacosx-version-min=10.13)
      fi
      AR="$bin/all-apple-old/bin/llvm-ar"; NM="$bin/all-apple-old/bin/llvm-nm"; STRIP=;;
  esac
  if [[ -n "$prefix" ]]; then
    CC="$prefix-gcc"; AR="$prefix-ar"; NM="$prefix-nm"; STRIP="$prefix-strip"
    LD="$prefix-ld"
    # FreeBSD GCC has a version suffix; FPC binutils may not.
    if [[ "$FPCARCH" == *-freebsd && ! -x "$LD" ]]; then
      LD="$bin/$FPCARCH/$FPCARCH-ld"
    fi
  fi
  if [[ " ${libraries[*]} " == *" zlib "* && -n "$LD" && ! -x "$LD" ]]; then
    echo "Missing target linker: $LD" >&2; return 1
  fi
  # Some OpenBSD cross-toolchains lack nm.
  if [[ "$FPCARCH" == *-openbsd && ! -x "$NM" ]]; then
    NM=nm
  fi
  case "$FPCARCH" in x86_64-*|aarch64-*) BITS=64;; esac
  FLAGS=(-O2 "${MACHINE[@]}" "${PIC[@]}" -DNDEBUG -fno-common -fno-lto -fno-stack-protector
    -fno-function-sections -fno-data-sections)
  # GCC-only flags are intentionally not passed to Android/Darwin clang.
  case "$FPCARCH" in
    *-darwin) ;;
    *) FLAGS+=(-fno-asynchronous-unwind-tables -fno-unwind-tables);;
  esac
  if [[ "$FPCARCH" == x86_64-linux && " ${libraries[*]} " == *" sqlite3 "* ]]; then
    [[ -x "$OBJCONV" ]] || { echo "Missing objconv for glibc aliases: $OBJCONV" >&2; return 1; }
  fi
  for tool in "$CC" "$AR" "$NM" "$STRIP"; do
    [[ -z "$tool" ]] || command -v "$tool" >/dev/null || { echo "Missing tool: $tool" >&2; return 1; }
  done
  mkdir -p "$OUT/$FPCARCH"
  case "$FPCARCH" in
    arm-linux|aarch64-linux|*-freebsd|*-openbsd)
      stage_gcc_runtime "$FPCARCH" "$CC" "${MACHINE[@]}";;
  esac
}

# Existing Windows commands and flags remain unchanged.
setup_windows() {
  WINDOWS=1; CPU_FAMILY=x86
  case "$1" in
    win32)
      BITS=32; EXT=obj; FPCARCH=i386-win32; CROSS=${CROSS32:-i686-w64-mingw32}
      MACHINE=( -m32 -march=i686 -mfpmath=387 -fno-asynchronous-unwind-tables -fno-unwind-tables );;
    win64)
      BITS=64; EXT=o; FPCARCH=x86_64-win64; CROSS=${CROSS64:-x86_64-w64-mingw32}
      MACHINE=( -m64 -march=x86-64 -mno-avx -fasynchronous-unwind-tables );;
  esac
  [[ -x "$OBJCONV" ]] || { echo "Missing patched objconv: $OBJCONV" >&2; return 1; }
  CC="$CROSS-gcc"; LD="$CROSS-ld"; AR="$CROSS-ar"; STRIP="$CROSS-strip"; NM="$CROSS-nm"
  OBJCOPY="$CROSS-objcopy"; OBJDUMP="$CROSS-objdump"
  for tool in "$CC" "$LD" "$AR" "$STRIP" "$NM" "$OBJCOPY" "$OBJDUMP"; do
    command -v "$tool" >/dev/null || { echo "Missing $tool" >&2; return 1; }
  done
  FLAGS=(-O2 "${MACHINE[@]}" -DNDEBUG -fno-common -fno-lto -fno-stack-protector
    -fno-reorder-functions -fno-function-sections -fno-data-sections -fno-ident
    -D__USE_MINGW_ANSI_STDIO=0)
}

# Delphi LLVM interface stubs. Preserve the original target triples
# (especially the Mach-O platform/version load commands and ARM32 hard-float).
build_delphillvm() {
  local target=$1 compiler="$CLANG" source=delphi-aarch64.s object
  local -a args=(-x assembler-with-cpp)
  case "$target" in
    x86_64-linux)
      compiler=${CC_X86_64_LINUX:-gcc}
      source=delphi-linux-x64.s; object=delphi-linux-x64.o
      args=(-m64);;
    arm-android)
      source=delphi-arm.s; object=delphi-android-arm.o
      args=(--target=armv7a-linux-androideabi23);;
    aarch64-android)
      object=delphi-android-arm64.o
      args+=(--target=aarch64-linux-android23);;
    aarch64-darwin)
      object=delphi-macos-arm64.o
      args+=(--target=arm64-apple-macos11.0);;
    aarch64-ios)
      object=delphi-ios-arm64.o
      args+=(--target=arm64-apple-ios15.0);;
    aarch64-iossim)
      object=delphi-iossim-arm64.o
      args+=(--target=arm64-apple-ios15.0-simulator);;
    *) return 1;;
  esac
  mkdir -p "$OUT/$target"
  echo "=== $target: $object ==="
  rm -f "$OUT/$target/$object" "$OUT/$target/$object.tmp"
  "$compiler" "${args[@]}" -c "$STATIC/delphillvm/$source" \
    -o "$OUT/$target/$object.tmp"
  mv "$OUT/$target/$object.tmp" "$OUT/$target/$object"
}

# Linux AArch64 crypto objects, shared by FPC on Linux/Android.
# Compile the extensions only in these files, not in the baseline C libraries.
build_armv8() {
  local target=aarch64-linux
  local compiler="$FPCUP/cross/bin/$target/$target-gcc"
  local dir="$OUT/$target"
  mkdir -p "$dir"
  echo "=== $target: armv8.o / sha256armv8.o ==="
  rm -f "$dir/armv8.o" "$dir/sha256armv8.o" \
    "$dir/armv8.o.tmp" "$dir/sha256armv8.o.tmp"
  # Android reserves x18 for ShadowCallStack; generic Linux GCC does not.
  "$compiler" -c -O3 -mcpu=generic+crc+crypto "${PIC[@]}" \
    -fno-lto -fno-stack-protector -ffixed-x18 \
    "$STATIC/armv8/armv8.c" -o "$dir/armv8.o.tmp"
  "$compiler" -c -O3 -mcpu=generic+crypto "${PIC[@]}" \
    "$STATIC/armv8/sha256-armv8-aarch64.S" -o "$dir/sha256armv8.o.tmp"
  mv "$dir/armv8.o.tmp" "$dir/armv8.o"
  mv "$dir/sha256armv8.o.tmp" "$dir/sha256armv8.o"
}

# Native Apple arm64 Mach-O, not the Linux ELF or iOS object.
# This C source needs only the LLVM resource headers (no macOS SDK).
build_armv8_darwin() {
  local target=aarch64-darwin
  local dir="$OUT/$target"
  mkdir -p "$dir"
  echo "=== $target: armv8.o ==="
  rm -f "$dir/armv8.o" "$dir/armv8.o.tmp"
  "$CLANG" --target=arm64-apple-macos11.0 -c -O3 -march=armv8-a+crc+crypto \
    "${PIC[@]}" -ffreestanding -fno-lto -fno-stack-protector \
    "$STATIC/armv8/armv8.c" -o "$dir/armv8.o.tmp"
  mv "$dir/armv8.o.tmp" "$dir/armv8.o"
}

# Only set up C-library cross-toolchains when building C libraries.
# In particular, delphillvm-only builds need no target SDKs or objconv.
c_libraries=()
want_delphillvm=0
want_armv8=0
for lib in "${libraries[@]}"; do
  case "$lib" in
    delphillvm) want_delphillvm=1;;
    armv8) want_armv8=1;;
    *) c_libraries+=("$lib");;
  esac
done
built=0
for arch in "${arches[@]}"; do
  if (( ${#c_libraries[@]} )) && [[ "$arch" != aarch64-ios* ]]; then
    case "$arch" in win32|win64) setup_windows "$arch";; *) setup_posix "$arch";; esac
    echo "=== $FPCARCH: $("$CC" --version | sed -n '1p') ==="
    for lib in "${c_libraries[@]}"; do "build_$lib"; done
    built=1
  fi
  if (( want_delphillvm )); then
    case "$arch" in
      x86_64-linux|arm-android|aarch64-android|aarch64-darwin|aarch64-ios|aarch64-iossim)
        build_delphillvm "$arch"
        built=1;;
    esac
  fi
  if (( want_armv8 )); then
    case "$arch" in
      aarch64-linux) build_armv8; built=1;;
      aarch64-darwin) build_armv8_darwin; built=1;;
    esac
  fi
done
(( built )) || { echo "No selected libraries for $ARCH" >&2; exit 1; }
echo "Static candidates: $OUT (live $ROOT/static is unchanged)"
