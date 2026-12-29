#!/bin/sh
# Generate patched sqlite3.c from SQLite3 amalgamation and write it to stdout.
# Usage: ./script/patchsqlite3.sh sqlite3.c >sqlite3patched.c

INPUT="$([ "$#" -eq 1 ] && echo "$1" || echo "sqlite3.c")"
if ! [ -f "$INPUT" ]; then
  echo "Usage: $0 <SQLITE3_AMALGAMATION>" >&2
  echo " e.g.: $0 sqlite3.c" >&2
  exit 1
fi

die() {
    echo "[-]" "$@" >&2
    exit 2
}

# 1) Intercept VFS pragma handling
# 2) Add handling of KEY parameter in ATTACH statements
sed 's/sqlite3_file_control\(.*SQLITE_FCNTL_PRAGMA\)/sqlite3mcFileControlPragma\1/' "$INPUT" \
    | sed '/\#endif \/\* SQLITE3\_H \*\//a \ \n\/\* Function prototypes of SQLite3 Multiple Ciphers \*\/\nSQLITE_PRIVATE int sqlite3mcFileControlPragma(sqlite3*, const char*, int, void*);\nSQLITE_PRIVATE int sqlite3mcHandleAttachKey(sqlite3*, const char*, const char*, sqlite3_value*, char**);\nSQLITE_PRIVATE int sqlite3mcHandleMainKey(sqlite3*, const char*);\nSQLITE_PRIVATE int sqlite3mcWalEncryptPage(sqlite3_file*, void**, unsigned int, int);' \
    | sed '/sqlite3_free_filename( zPath );/i \\n  \/\* Handle KEY parameter. \*\/\n  if( rc==SQLITE_OK ){\n    rc = sqlite3mcHandleAttachKey(db, zName, zPath, argv[2], &zErrDyn);\n  }' \
    | sed '/sqlite3_free_filename(zOpen);/i \\n  \/\* Handle encryption related URI parameters. \*\/\n  if( rc==SQLITE_OK ){\n    rc = sqlite3mcHandleMainKey(db, zOpen);\n  }' \
    | sed '/^#elif !defined(__STRICT_ANSI__) && (defined(__GNUC__) && defined(__x86_64__))$/s/$/ \&\& !defined(__arm64ec__) \&\& !defined(_M_ARM64EC)/' \
    | sed '/^#elif !defined(__STRICT_ANSI__) && defined(__GNUC__) &&  defined(__aarch64__)$/s@defined(__aarch64__)@(defined(__aarch64__) || defined(__arm64ec__) || defined(_M_ARM64EC))@' \
    | awk '
      # Keep the historical plaintext WAL checksums. Encrypt only after
      # walEncodeFrame(), before SQLite can split or reorder the writes.
      /^[[:space:]]*walEncodeFrame\(p->pWal, pPage->pgno, nTruncate, pData, aFrame\);[[:space:]]*$/ {
        print
        print "  rc = sqlite3mcWalEncryptPage(p->pFd, &pData, pPage->pgno, p->szPage);"
        print "  if( rc ) return rc;"
        ++append
        next
      }
      # Overwrite of a page already written by this transaction.
      /^[[:space:]]*rc = sqlite3OsWrite\(pWal->pWalFd, pData, szPage, iOff\);[[:space:]]*$/ {
        print "        rc = sqlite3mcWalEncryptPage(pWal->pWalFd, &pData, p->pgno, szPage);"
        print "        if( rc ) return rc;"
        ++overwrite
      }
      { print }
      END {
        if (append != 1 || overwrite != 1) {
          print "SQLite WAL patch mismatch: append=" append+0 ", overwrite=" overwrite+0 > "/dev/stderr"
          exit 2
        }
      }'
