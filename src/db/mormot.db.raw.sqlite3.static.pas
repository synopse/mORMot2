/// Database Framework Low-Level Statically Linked SQLite3 Engine
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.db.raw.sqlite3.static;

{
  *****************************************************************************

    Statically linked SQLite3 3.55.0 engine with optional AES encryption
    - TSqlite3LibraryStatic Implementation
    - Encryption-Related Functions

      Just include this unit in your uses clause, and the mormot.db.raw.sqlite3
    sqlite3 global variable will be filled with linked .a/.o/.obj API entries -
    ensure you downloaded latest https://synopse.info/files/mormot2static.7z
    or https://synopse.info/files/mormot2static.tgz
      If the platform is not supported yet, fallback loading a system library.
      To patch and compile the official SQLite3 amalgamation file, follow the
    instructions from the res/static/libsqlite3 folder.

  *****************************************************************************
}

interface

{$I ..\mormot.defines.inc}


{$ifdef NOSQLITE3STATIC} // conditional defined -> auto-load local .dll/.so

uses
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.db.raw.sqlite3;


implementation

procedure DoInitialization;
begin
  FreeAndNil(sqlite3);
  try
    sqlite3 := TSqlite3LibraryDynamicSharedMM.Create(SQLITE_LIBRARY_DEFAULT_NAME);
  except
    on E: Exception do
      {$ifdef OSANDROID}
      raise; // no console: abort process startup if the library is not available
      {$else}
      DisplayFatalError(SQLITE_LIBRARY_DEFAULT_NAME + ' initialization failed',
        RawUtf8(E.ClassName +  ': ' + E.Message));
      {$endif OSANDROID}
  end;
end;

initialization
  DoInitialization;

{$else NOSTATIC}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.data,
  mormot.core.unicode,
  mormot.core.text,
  mormot.crypt.core, // for our AES encryption
  mormot.crypt.secure,
  mormot.lib.static,
  mormot.db.raw.sqlite3;

{.$define SQLITE3_LEGACYXP}
// set at project level for the frozen SQLite3 3.53.4 Win32 build (Delphi/FPC)
// - this old last official XP support won't receive subsequent security fixes
{$ifndef OSWINX86}
  {$undef SQLITE3_LEGACYXP} // legacy archives/objects exist only for Win32
{$endif OSWINX86}


{ ************ TSqlite3LibraryStatic Implementation }

type
  /// access class to the static .obj/.o SQLite3 engine
  // - the intialization section of this unit calls:
  // ! sqlite3 := TSqlite3LibraryStatic.Create;
  // therefore, adding mormot.db.raw.sqlite3.static to your uses clause is enough
  // to use the statically linked SQLite3 engine with mormot.db.raw.sqlite3
  TSqlite3LibraryStatic = class(TSqlite3Library)
  public
    /// fill the internal API reference s with the static .obj engine
    constructor Create; override;
    /// unload the static library
    destructor Destroy; override;
    /// calls ForceToUseSharedMemoryManager after SQLite3 is loaded
    procedure BeforeInitialization; override;
    /// validates EXPECTED_SQLITE3_VERSION after SQLite3 is initialized
    procedure AfterInitialization; override;
  end;


const
  /// the exact version expected by the current state of this unit
  // - an error message is generated via DisplayFatalError() if the statically
  // linked sqlite3.o(bj) does not match this expected value
  {$ifdef SQLITE3_LEGACYXP}
  EXPECTED_SQLITE3_VERSION = '3.53.4';
  {$else}
  EXPECTED_SQLITE3_VERSION = '3.55.0';
  {$endif}

  /// the github release tag associated with this EXPECTED_SQLITE3_VERSION
  // - to be used if you don't want the latest version of sqlite3, but the very
  // same binaries expected by this unit, in one of its previous version
  // - you could download the static for this exact mORMot source revision e.g. as
  // https://github.com/synopse/mORMot2/releases/download/2.4-stable/mormot2static.7z
  // https://github.com/synopse/mORMot2/releases/download/2.4-stable/mormot2static.tgz
  // - see also EXPECTED_STATIC_DOWNLOAD for the latest static binaries
  EXPECTED_RELEASE_TAG = '2.4-stable';

  /// where to download the latest available static binaries, including SQLite3
  {$ifdef OSWINDOWS}
  EXPECTED_STATIC_DOWNLOAD = 'https://synopse.info/files/mormot2static.7z';
  {$else}
  EXPECTED_STATIC_DOWNLOAD = 'https://synopse.info/files/mormot2static.tgz';
  {$endif OSWINDOWS}


{ ************ Encryption-Related Functions }

/// use this procedure to change the password for an existing SQLite3 database file
// - convenient and faster alternative to the sqlite3.rekey() API call
// - conversion is done in-place at file level, with no SQL nor BTree pages
// involved, therefore it can process very big files with best possible speed
// - the OldPassWord must be correct, otherwise the resulting file will be corrupted
// - any password can be '' to mark no encryption as input or output
// - password will use AES-128 (see ForceSQLite3AesCtr) after PBKDF2 SHAKE_128
// with rounds=1000 or a JSON (extended) serialized TSynSignerParams object like
// ${algo:"saSha512",secret:"StrongPassword",salt:"FixedSalt",rounds:10000}
// - please note that this encryption is compatible only with SQLite3 files made
// with this mormot.db.raw.sqlite3.static unit (not external/official/wxsqlite3 dll)
// - implementation is NOT compatible with the official SQLite Encryption Extension
// (SEE) file format, not the wxsqlite3 extension, but is (much) faster thanks
// to our mormot.crypt.core AES-NI enabled unit
// - if the key is not correct, a ESqlite3Exception will be raised with
// 'database disk image is malformed' (SQLITE_CORRUPT) at database opening
// - see also IsSQLite3File/IsSQLite3FileEncrypted functions
// - warning: this encryption is NOT compatible with our previous (<1.18.4413)
// cyphered format, which was much less safe (simple XOR on fixed tables), and
// was not working on any database size, making unclean patches to the official
// sqlite3.c amalgamation file, so is deprecated and unsupported any longer -
// see OldSqlEncryptTablePassWordToPlain() to convert your existing databases
function ChangeSqlEncryptTablePassWord(const FileName: TFileName;
  const OldPassWord, NewPassword: RawUtf8): boolean;

/// this function may be used to create a plain database file from an existing
// one encrypted with our old/deprecated/unsupported format (<1.18.4413)
// - then call ChangeSqlEncryptTablePassWord() to convert to the new safer format
procedure OldSqlEncryptTablePassWordToPlain(const FileName: TFileName;
  const OldPassWord: RawUtf8);

/// could be used to detect a database in old/deprecated/unsupported format (<1.18.4413)
// - to call OldSqlEncryptTablePassWordToPlain + ChangeSqlEncryptTablePassWord
// and switch to the new format
function IsOldSqlEncryptTable(const FileName: TFileName): boolean;

var
  /// global flag to use initial AES encryption scheme
  // - IV derivation was hardened in revision 1.18.4607 - set TRUE to this
  // global constant to use the former implementation (theoritically slightly
  // less resistant to brute force attacks) and convert existing databases
  ForceSQLite3LegacyAes: boolean;

  /// global flag to use AES-CTR instead of AES-OFB encryption
  // - on x86_64 our optimized asm is 2.5GB/s for CTR instead of 770MB/s for OFB
  // - enabled in PUREMORMOT2 mode, since performance is better on x86_64 (or OpenSSL)
  // - set ForceSQLite3AesCtr := true for compatibility reasons with mORMot 1
  ForceSQLite3AesCtr: boolean {$ifdef PUREMORMOT2} = true {$endif};



implementation

{$ifdef ISDELPHI}
{$ifdef OSWINDOWS}
uses
  Windows; // statically linked Delphi .obj requires the Windows API
{$endif OSWINDOWS}
{$ifdef OSLINUXX64}
uses
  Posix.Base; // for libpthread and libdl
{$endif OSLINUXX64}
{$endif ISDELPHI}


{ ************ TSqlite3LibraryStatic Implementation }

// ---------------- link Windows archives/objects or native POSIX .o files

// see res/static/libsqlite3 for patched source and build instructions

{$ifdef FPC} // FPC links native POSIX objects or Windows archives

  {$ifdef OSWINDOWS}
    {$ifdef CPUINTEL}
      // libkernel32.a should be read after libsqlite3.a: "shared" ensures it,
      // even if mormot.lib.static.pas also links it and units come from .ppu
      {$ifdef CPU64}
        {$linklib ..\..\static\x86_64-win64\libsqlite3.a}
        {$linklib ..\..\static\x86_64-win64\libkernel32.a, shared}
      {$else}
        {$ifdef SQLITE3_LEGACYXP}
          {$linklib ..\..\static\i386-win32\libsqlite3legacyxp.a}
        {$else}
          {$linklib ..\..\static\i386-win32\libsqlite3.a}
        {$endif SQLITE3_LEGACYXP}
        {$linklib ..\..\static\i386-win32\libkernel32.a, shared}
      {$endif CPU64}
    {$else}
      {$ifdef OSWINARM}
        {$L ..\..\static\aarch64-win64\sqlite3-winarm.o}
        {$L ..\..\static\aarch64-win64\chkstk.S.obj}
        {$linklib ..\..\static\aarch64-win64\libkernel32-fpc.a}
        {$linklib ..\..\static\aarch64-win64\libucrt-fpc.a}
      {$else}
        'unsupported yet'
      {$endif OSWINARM}
    {$endif CPUINTEL}
  {$endif OSWINDOWS}

  {$ifdef OSDARWIN}
    {$ifdef CPUAARCH64}
      {$L ..\..\static\aarch64-darwin\sqlite3.o}
    {$endif CPUAARCH64}
    {$ifdef CPUX86}
      {$L ..\..\static\i386-darwin\sqlite3.o}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$L ..\..\static\x86_64-darwin\sqlite3.o}
    {$endif CPUX64}
  {$endif OSDARWIN}

  {$ifdef OSANDROID}
    {$ifdef CPUAARCH64}
      {$L ..\..\static\aarch64-android\sqlite3.o}
    {$endif CPUAARCH64}
    {$ifdef CPUARM}
      {$L ..\..\static\arm-android\sqlite3.o}
    {$endif CPUARM}
    {$ifdef CPUX86}
      {$L ..\..\static\i386-android\sqlite3.o}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$L ..\..\static\x86_64-android\sqlite3.o}
    {$endif CPUX64}
  {$endif OSANDROID}

  {$ifdef OSFREEBSD}
    {$ifdef CPUX86}
      {$L ..\..\static\i386-freebsd\sqlite3.o}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$L ..\..\static\x86_64-freebsd\sqlite3.o}
    {$endif CPUX64}
  {$endif OSFREEBSD}

  {$ifdef OSOPENBSD}
    {$ifdef CPUX86}
      {$L ..\..\static\i386-openbsd\sqlite3.o}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$L ..\..\static\x86_64-openbsd\sqlite3.o}
    {$endif CPUX64}
  {$endif OSOPENBSD}

  {$ifdef OSLINUX}
    {$ifdef CPUAARCH64}
      {$L ..\..\static\aarch64-linux\sqlite3.o}
      {$linklib ..\..\static\aarch64-linux\libgcc.a}
    {$endif CPUAARCH64}
    {$ifdef CPUARM}
      {$L ..\..\static\arm-linux\sqlite3.o}
      {$linklib ..\..\static\arm-linux\libgcc.a}
    {$endif CPUARM}
    {$ifdef CPUX86}
      {$L ..\..\static\i386-linux\sqlite3.o}
    {$endif CPUX86}
    {$ifdef CPUX64}
      {$L ..\..\static\x86_64-linux\sqlite3.o}
    {$endif CPUX64}
  {$endif OSLINUX}

{$else FPC} // Delphi static linking has diverse expectations
{$ifdef WINTELDELPHI} // WINARMDELPHI will use explicit external 'libsqlite3.a'

  // no $linklib on Delphi Windows + Intel
  {$ifdef OSWINDOWS}
    // compiled with MinGW GCC and our own objconv for patching
    {$ifdef CPU64}
      {$L ..\..\static\delphi\sqlite3.o} // Delphi COFF64 format
    {$else}
      {$ifdef SQLITE3_LEGACYXP}
        {$L ..\..\static\delphi\sqlite3legacyxp.obj} // frozen to 3.54.3
      {$else}
        {$L ..\..\static\delphi\sqlite3.obj}         // latest official version
      {$endif SQLITE3_LEGACYXP}
    {$endif CPU64}
  {$endif OSWINDOWS}

// those functions will be called only under Delphi + Win32/Win64
// - FPC will use explicit public name exports from mormot.lib.static
// but Delphi requires the exports to be defined in this very same unit

function malloc(size: PtrInt): pointer; cdecl;
begin
  GetMem(result, size);
end;

procedure free(P: pointer); cdecl;
begin
  FreeMem(P);
end;

function realloc(P: pointer; Size: PtrInt): pointer; cdecl;
begin
  ReallocMem(P, Size);
  result := P;
end;

function rename(oldname, newname: PUtf8Char): integer; cdecl; 
begin
  result := libc_rename(oldname, newname);
end;

{$ifdef OSWINDOWS}

{$ifdef CPU32} // Delphi Win32 will link static sqlite3.obj

// implement all needed runtime functions in pure pascal

function log(const val: double): double; cdecl;
asm
          fld qword ptr val
          fldln2
          fxch
          fyl2x
end;

function fabs(x: double): double; cdecl; // needed since 3.44.2
begin
  result := abs(x);
end;

procedure __chkstk_ms;
asm
  jmp mormot.lib.static.__chkstk_ms
end;

procedure __divdi3;
asm
  jmp mormot.lib.static.divdi3
end;

procedure __divmoddi4;
asm
  jmp mormot.lib.static.__divmoddi4
end;

procedure __moddi3;
asm
  jmp mormot.lib.static.moddi3
end;

procedure __udivdi3;
asm
  jmp mormot.lib.static.udivdi3
end;

procedure __udivmoddi4;
asm
  jmp mormot.lib.static.udivmoddi4
end;

procedure __umoddi3;
asm
  jmp mormot.lib.static.umoddi3
end;

{$endif CPU32}

{$ifdef OSWINDOWS}
var
  imp_beginthreadex: pointer;
  imp_endthreadex: pointer;
  imp_LeaveCriticalSection: pointer;
  imp_TryEnterCriticalSection: pointer;
  imp_EnterCriticalSection: pointer;
  imp_DeleteCriticalSection: pointer;
  imp_InitializeCriticalSection: pointer;
  imp_CloseHandle: pointer;
  imp_GetCurrentThreadId: pointer;
  {$ifndef SQLITE3_LEGACYXP}
  imp_TryAcquireSRWLockExclusive: pointer;
  imp_InitializeSRWLock: pointer;
  imp_GetOverlappedResult: pointer;
  {$endif SQLITE3_LEGACYXP}
{$endif OSWINDOWS}

function strchr(p: PAnsiChar; chr: AnsiChar): PAnsiChar; cdecl;
begin // needed since 3.46.1
  result := nil;
  if p <> nil then
    while p^ <> chr do
      if p^ = #0 then
        exit // not found
      else
        inc(p);
  result := p;
end;

function memchr(p: pointer; chr: byte; n: PtrInt): PAnsiChar; cdecl;
var
  i: PtrInt;
begin // needed since 3.46.1
  result := p;
  if p = nil then
    exit;
  i := ByteScanIndex(p, n, chr); // use SSE2
  if i >= 0 then
    inc(result, i)
  else
    result := nil; // not found
end;


{$endif OSWINDOWS}

function memset(P: pointer; B: integer; count: PtrInt): pointer; cdecl;
// a fast full pascal version of the standard C library function
begin
  FillCharFast(P^, count, B);
  result := P;
end;

function memmove(dest, source: pointer; count: PtrInt): pointer; cdecl;
// a fast full pascal version of the standard C library function
begin
  MoveFast(source^, dest^, count); // move() is overlapping-friendly
  result := dest;
end;

function memcpy(dest, source: pointer; count: PtrInt): pointer; cdecl;
// a fast full pascal version of the standard C library function
begin
  MoveFast(source^, dest^, count);
  result := dest;
end;

function strlen(p: PUtf8Char): integer; cdecl;
// a fast full pascal version of the standard C library function
begin
  // called only by some obscure FTS3 functions (normal code use dedicated functions)
  result := mormot.core.base.StrLen(p);
end;

function strcmp(p1, p2: PUtf8Char): integer; cdecl;
// a fast full pascal version of the standard C library function
begin
  // called only by some obscure FTS3 functions (normal code use dedicated functions)
  result := mormot.core.base.StrComp(p1, p2);
end;

function strcspn(str, reject: PUtf8Char): integer; cdecl;
begin
  // called e.g. during LIKE process
  result := mormot.core.unicode.strcspn(str, reject);
end;

function strspn(str, reject: PUtf8Char): integer; cdecl;
begin
  // appeared with SQlite 3.44.2
  result := mormot.core.unicode.strspn(str, reject);
end;

function strrchr(s: PUtf8Char; c: AnsiChar): PUtf8Char; cdecl;
begin
  // simple full pascal version of the standard C library function
  result := nil;
  if s <> nil then
    while s^ <> #0 do
    begin
      if s^ = c then
        result := s;
      inc(s);
    end;
end;

function memcmp(p1, p2: pByte; Size: PtrInt): integer; cdecl;
begin
  result := libc_memcmp(p1, p2, Size);
end;

function strncmp(p1, p2: PByte; Size: PtrInt): integer; cdecl;
begin
  result := libc_strncmp(p1, p2, Size);
end;

procedure qsort(baseP: PByte; NElem, Width: PtrInt; comparF: qsort_compare_func); cdecl;
begin
  libc_qsort(baseP, NElem, Width, comparF);
end;

{$ifdef OSWINDOWS}

var
  { as standard C library documentation states:
  Statically allocated buffer, shared by the functions gmtime() and localtime().
  Each call of these functions overwrites the content of this structure.
  -> this buffer is shared, but SQLite3 will protect it with a mutex :) }
  atm: time_t;

function localtime(t: PCardinal): pointer; cdecl;
begin
  localtime32_s(t^, atm);
  result := @atm;
end;

{$ifdef CPU32}
function _localtime32(t: PCardinal): pointer; cdecl;
begin
  result := localtime(t);
end;
{$else}
function _localtime64(t: PInt64): pointer; cdecl;
begin
  localtime64_s(t^, atm);
  result := @atm;
end;
{$endif CPU32}

function _beginthreadex(security: pointer; stksize: dword;
  start, arg: pointer; flags: dword; var threadid: dword): THandle; cdecl;
  external _CLIB;

procedure _endthreadex(exitcode: dword); cdecl;
  external _CLIB;

{$ifdef CPU64}

// GCC Win64 COFF runtime helpers.
procedure ___chkstk_ms;
asm
  .noframe
  jmp mormot.lib.static.__chkstk_ms
end;

function fabs(x: double): double; cdecl;
begin
  result := abs(x);
end;

procedure __udivti3;
asm
  .noframe
  jmp mormot.lib.static.__udivti3
end;

procedure __udivmodti4;
asm
  .noframe
  jmp mormot.lib.static.__udivmodti4
end;

procedure __divti3;
asm
  .noframe
  jmp mormot.lib.static.__divti3
end;

procedure __umodti3;
asm
  .noframe
  jmp mormot.lib.static.__umodti3
end;

function _log(x: double): double; export; // to link LLVM bcc64 compiler
begin
  result := ln(x);
end;

function log(x: double): double; export; // to link old non-LLVM bcc64 compiler
begin
  result := ln(x);
end;

procedure __chkstk;
begin
end;

procedure __faststorefence;
asm
          .noframe
          mfence;
end;

var
  _finf: double = 1.0 / 0.0; // compiles to some double infinity constant
  _fltused: Int64 = 0; // to link old non-LLVM bcc64 compiler

{$endif CPU64}

{$endif OSWINDOWS}

{$endif WINTELDELPHI}
{$endif FPC}



{ ************ Encryption-Related Functions }

{
 Our SQLite3 static files includes a SQLite3MultipleCiphers VFS for encryption.
 See https://github.com/synopse/mORMot2/tree/master/res/static/libsqlite3
 The SQLite3 source is not patched to implement the VFS itself (it is not
 mandatory), but is patched to add some key-related high-level features - see
 https://utelle.github.io/SQLite3MultipleCiphers/docs/architecture/arch_patch
 VFS codecext.c and sqlite3mc.c redirect to those external functions below.

 Encryption is done in CodecAESProcess() using AES-CTR or AES-OFB. It uses mORMot
 optimized asm, which is faster than OpenSSL on x86_64 (our main server target).
 Each page is encrypted with an IV derived from its page number using AES. By
 default with mORMot a page size is 4KB. No overhead is used for IV or HMAC
 storage. The first bytes of the files are not encrypted, because it is mandatory
 for proper work with most SQLite3 tools. This is what all other libraries do,
 including the official (but not free) SSE extension from SQLite3 authors - see
 https://utelle.github.io/SQLite3MultipleCiphers/docs/ciphers/cipher_legacy_mode

 Key derivation from password is done in CodecGenerateKey() using PBKDF2 safe
 iterative key derivation over the SHA-3 (SHAKE_128) algorithm, reduced into
 128-bit. There is no benefit of using AES-256 in practice, because a 128-bit
 password using a 80-character alphabet (i.e. very strong computerized password)
 already require at least 21 chars, which is very unlikely in practice.
 It uses 1000 rounds by default, and you can customize the password derivation
 using overridden parameters in JSON format instead of the plain password,
 following TSynSignerParams fields, forcing e.g. a custom salt and 100000 rounds.

 TODO: if stronger encryption is needed, we could implement the following
       scheme, slightly slower than plain AES-CTR but much safer:
 1) change the bytes 0..3 into "SQL1" as encryption version magic
                     4..7 into a 32-bit random seed for each file
    then Pbkdf2(password) with salt=SHA256(bytes 0..7) and enable point 2)
    note that reqular 'SQLite3 ' magic in 0..7 fallback to AES-CTR encryption
 2) reserve 16 bytes per page (need to patch sqlite3.c) and store:
    8-byte:nonce64 8-byte:MAC with nonce64=Random128.Lo for each write
    then IV=(pagenum32||nonce64) and
         MAC=trunc64(AES-GCM TAG) and AAD=pagenum
    (alternative: MAC=trunc64(HMACSHA256(macKey,pagenum||nonce||ciphtertext) but
                  macKey from userPassword could be stored in TAes.buf)
    (note: a 64-bit nonce is enough since P(collision)=npagerewrites^2/2^65)
 3) enable BCrypt and SCrypt as additional hashing algorithms

}

{$ifndef FPC}
{$if defined(WINARMDELPHI) or defined(OSANDROIDARM64) or
     defined(OSLINUXX64)}
  // Delphi LLVM compilers link the engine from explicit external clauses
  {$define SQLITE3_EXTERNAL}
const
  SQLITE3_OBJ =
    {$ifdef WINARMDELPHI}
    'libsqlite3.a'; // native ARM64EC COFF
    {$endif WINARMDELPHI}
    {$ifdef OSANDROIDARM64}
    '../../static/aarch64-android/sqlite3.o'; // ELF
    {$endif OSANDROIDARM64}
    {$ifdef OSLINUXX64}
    '../../static/x86_64-linux/sqlite3.o'; // ELF
    {$endif OSLINUXX64}
{$ifend}
{$endif FPC}

const
  CODEC_PBKDF2_SALT = 'J6CuDftfPr22FnYn';
  // statically allocated TAes in lib/static/libsqlite3/sqlite3mc.c
  KEYLENGTH = 300;

procedure CodecGenerateKey(var aes: TAes;
  userPassword: pointer; passwordLength: integer);
var
  s: TSynSigner;
  k: THash512Rec;
begin
  if SizeOf(TAes) > KEYLENGTH then
    ESqlite3Exception.RaiseUtf8('CodecGenerateKey: TAes=%', [SizeOf(TAes)]);
  // userPassword may be TSynSignerParams JSON content with its custom salt
  s.Pbkdf2(userPassword, passwordLength, k, CODEC_PBKDF2_SALT);
  s.AssignTo(k, aes, {encrypt=}true);
end;

function CodecGetReadKey(codec: pointer):  PAes; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function CodecGetWriteKey(codec: pointer): PAes; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};

procedure CodecGenerateReadKey(codec: pointer;
  userPassword: PUtf8Char; passwordLength: integer); cdecl;
  {$ifdef FPC}public name _PREFIX + 'CodecGenerateReadKey';{$endif} export;
begin
  CodecGenerateKey(CodecGetReadKey(codec)^, userPassword, passwordLength);
end;

procedure CodecGenerateWriteKey(codec: pointer;
  userPassword: PUtf8Char; passwordLength: integer); cdecl;
  {$ifdef FPC}public name _PREFIX + 'CodecGenerateWriteKey';{$endif} export;
begin
  CodecGenerateKey(CodecGetWriteKey(codec)^, userPassword, passwordLength);
end;

procedure CodecAesProcess(page: cardinal; data: PUtf8Char; len: integer;
  aes: PAes; encrypt: boolean);
var
  plain: Int64;    // bytes 16..23 should always be unencrypted
  iv: THash128Rec; // is genuine and AES-protected (since not random)
begin
  if (len and AES_MOD <> 0) or
     (len <= 0) or
     (integer(page) <= 0) then
    ESqlite3Exception.RaiseUtf8(
      'Unexpected CodecAesProcess(page=%,len=%)', [page, len]);
  iv.c0 := page xor 668265263; // prime-based initialization
  iv.c1 := page * 2654435761;
  iv.c2 := page * 2246822519;
  iv.c3 := page * 3266489917;
  if not ForceSQLite3LegacyAes then
    aes^.Encrypt(iv.b); // avoid potential brute force attack
  len := len shr AES_SHIFT;
  if page = 1 then
    // ensure header bytes 16..23 are stored unencrypted in the first page
    if (PInt64(data)^ = SQLITE_FILE_HEADER128.lo) and
       (data[21] = #64) and
       (data[22] = #32) and
       (data[23] = #32) then // 0..15=header 16..23=unencrypted
      if encrypt then
      begin
        plain := PInt64(data + 16)^;
        if ForceSQLite3AesCtr then
          aes^.DoBlocksCtr(@iv.b, data + 16, data + 16, len - 1)
        else
          aes^.DoBlocksOfb(@iv.b, data + 16, data + 16, len - 1);
        // 8..15 are encrypted bytes 16..23
        PInt64(data + 8)^ := PInt64(data + 16)^;
        PInt64(data + 16)^ := plain;
      end
      else
      begin
        PInt64(data + 16)^ := PInt64(data + 8)^;
        if ForceSQLite3AesCtr then
          aes^.DoBlocksCtr(@iv.b, data + 16, data + 16, len - 1)
        else
          aes^.DoBlocksOfb(@iv.b, data + 16, data + 16, len - 1);
        if (data[21] = #64) and
           (data[22] = #32) and
           (data[23] = #32) then
          PHash128(data)^ := SQLITE_FILE_HEADER128.b
        else
          FillZero(PHash128(data)^); // report incorrect password
      end
    else
      FillZero(PHash128(data)^)
  else
    // whole page encryption if not the first one
    if ForceSQLite3AesCtr then
      aes^.DoBlocksCtr(@iv.b, data, data, len) // fastest on x86_64 SSE4.1
    else
      aes^.DoBlocksOfb(@iv.b, data, data, len);
end;

function CodecEncrypt(codec: pointer; page: integer; data: PUtf8Char;
  len, useWriteKey: integer): integer; cdecl;
  {$ifdef FPC}public name _PREFIX + 'CodecEncrypt';{$endif} export;
begin
  if useWriteKey = 1 then
     CodecAesProcess(page, data, len, CodecGetWriteKey(codec), true)
  else
     CodecAesProcess(page, data, len, CodecGetReadKey(codec), true);
  result := SQLITE_OK;
end;

function CodecDecrypt(codec: pointer; page: integer;
  data: PUtf8Char; len: integer): integer; cdecl;
  {$ifdef FPC}public name _PREFIX + 'CodecDecrypt';{$endif} export;
begin
  CodecAesProcess(page, data, len, CodecGetReadKey(codec), false);
  result := SQLITE_OK;
end;

function CodecTerm(codec: pointer): integer; cdecl;
  {$ifdef FPC}public name _PREFIX + 'CodecTerm';{$endif} export;
begin
  CodecGetReadKey(codec)^.Done;
  CodecGetWriteKey(codec)^.Done;
  result := SQLITE_OK;
end;

{$ifdef SQLITE3_EXTERNAL}
{$ifdef OSLINUXX64}

// compile-static.sh added a _ prefix to those symbols of x86_64-linux/sqlite3.o

function _pthread_create(__thread, __attr, __start_routine,
  __arg: pointer): integer;
  cdecl; external libpthread name 'pthread_create';
function _pthread_join(__th, __thread_return: pointer): integer;
  cdecl; external libpthread name 'pthread_join';
function _pthread_mutex_init(__mutex, __mutex_attr: pointer): integer;
  cdecl; external libpthread name 'pthread_mutex_init';
function _pthread_mutex_destroy(__mutex: pointer): integer;
  cdecl; external libpthread name 'pthread_mutex_destroy';
function _pthread_mutex_lock(__mutex: pointer): integer;
  cdecl; external libpthread name 'pthread_mutex_lock';
function _pthread_mutex_trylock(__mutex: pointer): integer;
  cdecl; external libpthread name 'pthread_mutex_trylock';
function _pthread_mutex_unlock(__mutex: pointer): integer;
  cdecl; external libpthread name 'pthread_mutex_unlock';
function _pthread_mutexattr_init(__attr: pointer): integer;
  cdecl; external libpthread name 'pthread_mutexattr_init';
function _pthread_mutexattr_destroy(__attr: pointer): integer;
  cdecl; external libpthread name 'pthread_mutexattr_destroy';
function _pthread_mutexattr_settype(__attr: pointer; Kind: integer): integer;
  cdecl; external libpthread name 'pthread_mutexattr_settype';
function _dlopen(Name: PAnsiChar; Flags: integer): pointer;
  cdecl; external libdl name 'dlopen';
function _dlsym(Lib: pointer; Name: PAnsiChar): pointer;
  cdecl; external libdl name 'dlsym';
function _dlclose(Lib: pointer): integer;
  cdecl; external libdl name 'dlclose';
function _dlerror: PAnsiChar;
  cdecl; external libdl name 'dlerror';

exports
  _pthread_create,
  _pthread_join,
  _pthread_mutex_init,
  _pthread_mutex_destroy,
  _pthread_mutex_lock,
  _pthread_mutex_trylock,
  _pthread_mutex_unlock,
  _pthread_mutexattr_init,
  _pthread_mutexattr_destroy,
  _pthread_mutexattr_settype,
  _dlopen,
  _dlsym,
  _dlclose,
  _dlerror;

{$endif OSLINUXX64}
exports
  CodecGenerateReadKey,
  CodecGenerateWriteKey,
  CodecEncrypt,
  CodecDecrypt,
  CodecTerm;
{$endif SQLITE3_EXTERNAL}

function ChangeSqlEncryptTablePassWord(const FileName: TFileName;
  const OldPassWord, NewPassword: RawUtf8): boolean;
var
  F: THandle;
  bufsize, page, pagesize, pagecount, n, p, max: cardinal;
  head: THash256Rec;
  buf: PUtf8Char;
  temp: RawByteString;
  size, posi: Int64;
  old, new: TAes;
begin
  result := false;
  if OldPassWord = NewPassword then
    exit;
  F := FileOpen(FileName, fmOpenReadWrite);
  if ValidHandle(F) then
  try
    if OldPassWord <> '' then
      CodecGenerateKey(old, pointer(OldPassWord), length(OldPassWord));
    if NewPassword <> '' then
      CodecGenerateKey(new, pointer(NewPassword), length(NewPassword));
    size := FileSize(F);
    if FileRead(F, head, SizeOf(head)) <> SizeOf(head) then
      exit;
    if size > 4 shl 20 then // use up to 4MB of R/decrypt/encrypt/W buffer
      bufsize := 4 shl 20
    else
      bufsize := size;
    pagesize := cardinal(head.b[16]) shl 8 + head.b[17];
    pagecount := size div pagesize;
    if (pagesize < 1024) or
       (pagesize and AES_MOD <> 0) or
       (pagesize > bufsize) or
       (QWord(pagecount) * pagesize <> size) or
       (head.d0 <> SQLITE_FILE_HEADER128.Lo) or
       ((head.d1 = SQLITE_FILE_HEADER128.Hi) <> (OldPassWord = '')) then
      exit;
    FileSeek64(F, 0);
    FastNewRawByteString(temp, bufsize);
    posi := 0;
    page := 1;
    while page <= pagecount do
    begin
      n := bufsize div pagesize;
      max := pagecount - page + 1;
      if n > max then
        n := max;
      buf := pointer(temp);
      if not FileReadAll(F, buf, pagesize * n) then
        exit; // stop on any read error
      for p := 0 to n - 1 do
      begin
        if OldPassWord <> '' then
        begin
          CodecAesProcess(page + p, buf, pagesize, @old, false);
          if (p = 0) and
             (page = 1) and
             (PInteger(buf)^ = 0) then
            exit; // OldPassword is obviously incorrect
        end;
        if NewPassword <> '' then
          CodecAesProcess(page + p, buf, pagesize, @new, true);
        inc(buf, pagesize);
      end;
      FileSeek64(F, posi); // update in-place where we just read
      if not FileWriteAll(F, pointer(temp), pagesize * n) then
        exit;
      inc(posi, pagesize * n);
      inc(page, n);
    end;
    result := true;
  finally
    FileClose(F);
    if OldPassWord <> '' then
      old.Done;
    if NewPassword <> '' then
      new.Done;
  end;
end;

function IsOldSqlEncryptTable(const FileName: TFileName): boolean;
var
  hdr: TBuffer2K;
begin
  result := BufferFromFile(FileName, @hdr, SizeOf(hdr)) and
     IsEqual(PHash128(@hdr)^, SQLITE_FILE_HEADER128.b) and
     // see https://www.sqlite.org/fileformat.html (4 in bigendian = 1024 bytes)
     (PWord(@hdr[16])^ = 4) and
     // B-tree leaf Type to be either 5 (interior) 10 (index) or 13 (table)
     not (ord(hdr[1024]) in [5, 10, 13]);
end;

const
  OLDENCRYPTTABLESIZE = $4000;

procedure CreateSqlEncryptTableBytes(const PassWord: RawUtf8; Table: PByteArray);
// very fast table (private key) computation from a given password
// - execution speed and code size was the goal here: can be easily broken
// - the new encryption scheme is both safer and more performant
var
  i, j, k, L: integer;
begin
  L := length(PassWord) - 1;
  j := 0;
  k := integer(L * ord(PassWord[1])) + 134775813; // initial value, prime based
  for i := 0 to OLDENCRYPTTABLESIZE - 1 do
  begin
    Table^[i] := (ord(PassWord[j + 1])) xor byte(k);
    k := integer(k * 3 + i); // fast prime-based pseudo random generator
    if j = L then
      j := 0
    else
      inc(j);
  end;
end;

procedure XorOffset(P: PByte; Index, Count: cardinal; SqlEncryptTable: PByteArray);
var
  len: cardinal;
begin
  // deprecated fast and simple Cypher using Index (= offset in file)
  if Count > 0 then
    repeat
      Index := Index and (OLDENCRYPTTABLESIZE - 1);
      len := OLDENCRYPTTABLESIZE - Index;
      if len > Count then
        len := Count;
      XorMemory(pointer(P), @SqlEncryptTable^[Index], len);
      inc(P, len);
      inc(Index, len);
      dec(Count, len);
    until Count = 0;
end;

procedure OldSqlEncryptTablePassWordToPlain(const FileName: TFileName;
  const OldPassWord: RawUtf8);
var
  F: THandle;
  R: integer;
  buf: TBuffer64K; // temp buffer for read/write (64KB seems enough)
  size, posi: Int64;
  oldtable: array[0..OLDENCRYPTTABLESIZE - 1] of byte; // 2x16KB tables
begin
  F := FileOpen(FileName, fmOpenReadWrite);
  if not ValidHandle(F) then
    exit;
  size := FileSize(F);
  if size <= 1024 then
  begin
    FileClose(F); // file is to small to be modified
    exit;
  end;
  if OldPassWord <> '' then
    CreateSqlEncryptTableBytes(OldPassWord, @oldtable);
  posi := 1024; // don't change first page, which is uncrypted
  FileSeek64(F, 1024);
  while posi < size do
  begin
    R := FileRead(F, buf, SizeOf(buf)); // read buffer
    if R < 0 then
      break; // stop on any read error
    if OldPassWord <> '' then
      XorOffset(@buf, posi, R, @oldtable); // uncrypt with oldtable key
    FileSeek64(F, posi); // update in-place where we just read
    if not FileWriteAll(F, @buf, R) then // update buffer
      break;
    inc(posi, cardinal(R));
  end;
  FileClose(F);
end;

function sqlite3_initialize: integer; cdecl; external
  {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif}
  {$ifdef WINARMDELPHI}dependency 'sqlite3-kernel32', 'sqlite3-ucrt'{$endif};
function sqlite3_shutdown: integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_open(filename: PUtf8Char; var DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_open_v2(filename: PUtf8Char; var DB: TSqlite3DB; flags: integer;
  vfs: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_close(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_key(DB: TSqlite3DB; key: pointer; keyLen: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_rekey(DB: TSqlite3DB; key: pointer; keyLen: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_create_function(DB: TSqlite3DB; FunctionName: PUtf8Char;
  nArg, eTextRep: integer; pApp: pointer; xFunc, xStep: TSqlFunctionFunc;
  xFinal: TSqlFunctionFinal): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_create_function_v2(DB: TSqlite3DB; FunctionName: PUtf8Char;
  nArg, eTextRep: integer; pApp: pointer; xFunc, xStep: TSqlFunctionFunc;
  xFinal: TSqlFunctionFinal; xDestroy: TSqlDestroyPtr): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_create_window_function(DB: TSqlite3DB; FunctionName: PUtf8Char;
  nArg, eTextRep: integer; pApp: pointer; xStep: TSqlFunctionFunc;
  xFinal, xValue: TSqlFunctionFinal; xInverse: TSqlFunctionFunc;
  xDestroy: TSqlDestroyPtr): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_set_auxdata(Context: TSqlite3FunctionContext; N: integer;
  Value: pointer; DestroyPtr: TSqlDestroyPtr); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_get_auxdata(Context: TSqlite3FunctionContext; N: integer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_create_collation(DB: TSqlite3DB; CollationName: PUtf8Char;
  StringEncoding: integer; CollateParam: pointer; cmp: TSqlCollateFunc): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_libversion: PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_libversion_number: integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_sourceid: PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_threadsafe: integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_errcode(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_extended_errcode(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_errmsg(DB: TSqlite3DB): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_errstr(Code: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_system_errno(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_extended_result_codes(DB: TSqlite3DB; OnOff: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_complete(SQL: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_keyword_count: integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_keyword_name(Nth: integer; var Identifier: PUtf8Char;
  L: PInteger): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_keyword_check(Identifier: PUtf8Char; L: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_txn_state(DB: TSqlite3DB; SchemaName: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_create_collation_v2(DB: TSqlite3DB; CollationName: PUtf8Char;
  StringEncoding: integer; CollateParam: pointer; cmp: TSqlCollateFunc;
  DestroyPtr: TSqlDestroyPtr): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_collation_needed(DB: TSqlite3DB; CollateParam: pointer;
  Callback: TSqlCollationNeededCallback): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_last_insert_rowid(DB: TSqlite3DB): Int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_set_last_insert_rowid(DB: TSqlite3DB; R: Int64); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_busy_timeout(DB: TSqlite3DB; Milliseconds: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_busy_handler(DB: TSqlite3DB;
  CallbackPtr: TSqlBusyHandler; user: pointer): integer;  cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_prepare_v2(DB: TSqlite3DB; SQL: PUtf8Char; SQL_bytes: integer;
  var S: TSqlite3Statement; var SQLtail: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_prepare_v3(DB: TSqlite3DB; SQL: PUtf8Char; SQL_bytes: integer;
  prepFlags: cardinal; var S: TSqlite3Statement; var SQLtail: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_finalize(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_exec(DB: TSqlite3DB; SQL: PUtf8Char; Callback: TSqlExecCallback;
  UserData: pointer; var ErrorMsg: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_next_stmt(DB: TSqlite3DB; S: TSqlite3Statement): TSqlite3Statement; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_reset(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_interrupt(DB: TSqlite3DB); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_progress_handler(DB: TSqlite3DB; N: integer; Callback: TSqlProgressCallback;
  UserData: pointer); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_stmt_busy(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_stmt_isexplain(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_stmt_readonly(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_stmt_scanstatus(S: TSqlite3Statement; idx: integer; iScanStatusOp: integer;
  pOut: pointer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_stmt_scanstatus_reset(S: TSqlite3Statement); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_stmt_status(S: TSqlite3Statement; Operation: integer;
  resetFlag: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_handle(S: TSqlite3Statement): TSqlite3DB; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_sql(S: TSqlite3Statement): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_expanded_sql(S: TSqlite3Statement): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_normalized_sql(S: TSqlite3Statement): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_step(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_table_column_metadata(DB: TSqlite3DB; zDbName, zTableName, zColumnName: PUtf8Char;
  var pzDataType, pzCollSeq: PUtf8Char;
  out pNotNull, pPrimaryKey, pAutoinc: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_count(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_type(S: TSqlite3Statement; Col: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_decltype(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_name(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_database_name(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_table_name(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_origin_name(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_bytes(S: TSqlite3Statement; Col: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_value(S: TSqlite3Statement; Col: integer): TSqlite3Value; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_double(S: TSqlite3Statement; Col: integer): double; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_int(S: TSqlite3Statement; Col: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_int64(S: TSqlite3Statement; Col: integer): int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_text(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_text16(S: TSqlite3Statement; Col: integer): PWideChar; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_column_blob(S: TSqlite3Statement; Col: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_type(Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_subtype(Value: TSqlite3Value): cardinal; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_numeric_type(Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_nochange(Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_frombind(Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_bytes(Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_dup(Value: TSqlite3Value): TSqlite3Value; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_value_free(Value: TSqlite3Value); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_pointer(Value: TSqlite3Value; Typ: PUtf8Char): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_double(Value: TSqlite3Value): double; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_int64(Value: TSqlite3Value): Int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_text(Value: TSqlite3Value): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_value_blob(Value: TSqlite3Value): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_pointer(Context: TSqlite3FunctionContext; Value: pointer;
  Typ: PUtf8Char; DestroyPtr: TSqlDestroyPtr); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_null(Context: TSqlite3FunctionContext); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_int64(Context: TSqlite3FunctionContext; Value: Int64); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_double(Context: TSqlite3FunctionContext; Value: double); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_blob(Context: TSqlite3FunctionContext; Value: pointer;
  Value_bytes: integer = 0; DestroyPtr: TSqlDestroyPtr = SQLITE_TRANSIENT); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_zeroblob(Context: TSqlite3FunctionContext; Value_bytes: integer); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_text(Context: TSqlite3FunctionContext; Value: PUtf8Char;
  Value_bytes: integer = -1; DestroyPtr: TSqlDestroyPtr = SQLITE_TRANSIENT); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_value(Context: TSqlite3FunctionContext; Value: TSqlite3Value); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_subtype(Context: TSqlite3FunctionContext; Value: cardinal); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_result_error(Context: TSqlite3FunctionContext; Msg: PUtf8Char;
  MsgLen: integer = -1); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_user_data(Context: TSqlite3FunctionContext): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_context_db_handle(Context: TSqlite3FunctionContext): TSqlite3DB; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_aggregate_context(Context: TSqlite3FunctionContext; nBytes: integer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_text(S: TSqlite3Statement; Param: integer;Text: PUtf8Char;
  Text_bytes: integer = -1; DestroyPtr: TSqlDestroyPtr = SQLITE_TRANSIENT): integer;cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_blob(S: TSqlite3Statement; Param: integer; Buf: pointer; Buf_bytes: integer;
  DestroyPtr: TSqlDestroyPtr = SQLITE_TRANSIENT): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_zeroblob(S: TSqlite3Statement; Param: integer; Size: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_double(S: TSqlite3Statement; Param: integer; Value: double): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_int(S: TSqlite3Statement; Param: integer; Value: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_int64(S: TSqlite3Statement; Param: integer; Value: Int64): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_null(S: TSqlite3Statement; Param: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_pointer(S: TSqlite3Statement; Param: integer; Value: pointer; Typ: PUtf8Char;
  DestroyPtr: TSqlDestroyPtr): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_value(S: TSqlite3Statement; Param: integer; Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_clear_bindings(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_parameter_count(S: TSqlite3Statement): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_parameter_index(S: TSqlite3Statement; ParamName: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_bind_parameter_name(S: TSqlite3Statement; Param: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_blob_open(DB: TSqlite3DB; DBName, TableName, ColumnName: PUtf8Char;
  RowID: Int64; Flags: integer; var Blob: TSqlite3Blob): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_blob_reopen(DB: TSqlite3DB; RowID: Int64): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_blob_close(Blob: TSqlite3Blob): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_blob_read(Blob: TSqlite3Blob; const Data; Count, Offset: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_blob_write(Blob: TSqlite3Blob; const Data; Count, Offset: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_blob_bytes(Blob: TSqlite3Blob): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_create_module_v2(DB: TSqlite3DB; const zName: PUtf8Char;
  var p: TSqlite3Module; pClientData: pointer; xDestroy: TSqlDestroyPtr): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_drop_modules(DB: TSqlite3DB; azKeep: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_declare_vtab(DB: TSqlite3DB; const zSQL: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_vtab_collation(var IndexInfo: TSqlite3IndexInfo; Index: integer): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_vtab_config(DB: TSqlite3DB; op: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_vtab_nochange(Context: TSqlite3FunctionContext): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_vtab_on_conflict(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_overload_function(DB: TSqlite3DB; zFuncName: PUtf8Char; nArg: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_auto_extension(xEntryPoint: TSqlEntryPointCallback): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_cancel_auto_extension(xEntryPoint: TSqlEntryPointCallback): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_reset_auto_extension; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_load_extension(DB: TSqlite3DB; zFile, zProc: PUtf8Char;
  var pzErrMsg: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_get_autocommit(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_set_authorizer(DB: TSqlite3DB; xAuth: TSqlAuthorizerCallback;
  pUserData: pointer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_preupdate_hook(DB: TSqlite3DB; xCallback: TSqlPreUpdateCallback;
  pArg: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_preupdate_old(DB: TSqlite3DB; N: integer; var Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_preupdate_new(DB: TSqlite3DB; N: integer; var Value: TSqlite3Value): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_preupdate_count(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_preupdate_depth(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_unlock_notify(pBlocked: TSqlite3DB; xNotify: TSqlUnlockNotify;
  pArg: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_update_hook(DB: TSqlite3DB; xCallback: TSqlUpdateCallback;
  pArg: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_commit_hook(DB: TSqlite3DB; xCallback: TSqlCommitCallback;
  pArg: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_rollback_hook(DB: TSqlite3DB;  xCallback: TSqlCommitCallback;
  pArg: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_changes(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_total_changes(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_malloc(n: integer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_realloc(pOld: pointer; n: integer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
procedure sqlite3_free(p: pointer); cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_msize(p: pointer): Int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_release_memory(N: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_release_memory(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_memory_used: Int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_memory_highwater(resetFlag: integer): Int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_status64(Operation: integer; pCurrent, pHighwater: PInt64;
  resetFlag: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_status(DB: TSqlite3DB; Operation: integer; pCurrent, pHighwater: PInteger;
  resetFlag: integer): Integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_cacheflush(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_filename(DB: TSqlite3DB; DBName: PUtf8Char): PUtf8Char; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_readonly(DB: TSqlite3DB; DBName: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_limit(DB: TSqlite3DB; id,newValue: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_backup_init(DestDB: TSqlite3DB; DestDatabaseName: PUtf8Char;
  SourceDB: TSqlite3DB; SourceDatabaseName: PUtf8Char): TSqlite3Backup; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_backup_step(Backup: TSqlite3Backup; nPages: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_backup_finish(Backup: TSqlite3Backup): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_backup_remaining(Backup: TSqlite3Backup): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_backup_pagecount(Backup: TSqlite3Backup): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_serialize(DB: TSqlite3DB; Schema: PUtf8Char; Size: PInt64;
  Flags: cardinal): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_deserialize(DB: TSqlite3DB; Schema: PUtf8Char; Data: pointer;
  DBSize, BufSize: Int64; Flags: cardinal): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_wal_hook(DB: TSqlite3DB; Callback: TSqlWalHookCallback; UserData: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_wal_autocheckpoint(DB: TSqlite3DB; N: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_wal_checkpoint_v2(DB: TSqlite3DB; zDb: PUtf8Char; eMode: integer;
  var pnLog, pnCkpt: integer): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_snapshot_get(DB: TSqlite3DB; zSchema: PUtf8Char;
  var Snapshot: PSqlite3Snapshot): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_snapshot_open(DB: TSqlite3DB; zSchema: PUtf8Char;
  Snapshot: PSqlite3Snapshot): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_snapshot_recover(DB: TSqlite3DB; zDB: PUtf8Char): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_snapshot_cmp(DB: TSqlite3DB; P1, P2: PSqlite3Snapshot): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_snapshot_free(DB: TSqlite3DB; Snapshot: PSqlite3Snapshot): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_soft_heap_limit64(N: Int64): Int64; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_config(operation: integer): integer; cdecl varargs; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_db_config(DB: TSqlite3DB; operation: integer): integer; cdecl varargs; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_trace_v2(DB: TSqlite3DB; Mask: integer; Callback: TSqlTraceCallback;
  UserData: pointer): pointer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};
function sqlite3_error_offset(DB: TSqlite3DB): integer; cdecl; external {$ifdef SQLITE3_EXTERNAL}SQLITE3_OBJ{$endif};


{ TSqlite3LibraryStatic }

constructor TSqlite3LibraryStatic.Create;
begin
  // resolve all SQLite3 API endpoints with external functions
  initialize             := @sqlite3_initialize;
  shutdown               := @sqlite3_shutdown;
  open                   := @sqlite3_open;
  open_v2                := @sqlite3_open_v2;
  key                    := @sqlite3_key;
  rekey                  := @sqlite3_rekey;
  close                  := @sqlite3_close;
  libversion             := @sqlite3_libversion;
  libversion_number      := @sqlite3_libversion_number;
  sourceid               := @sqlite3_sourceid;
  threadsafe             := @sqlite3_threadsafe;
  errcode                := @sqlite3_errcode;
  extended_errcode       := @sqlite3_extended_errcode;
  errmsg                 := @sqlite3_errmsg;
  errstr                 := @sqlite3_errstr;
  system_errno           := @sqlite3_system_errno;
  extended_result_codes  := @sqlite3_extended_result_codes;
  complete               := @sqlite3_complete;
  keyword_count          := @sqlite3_keyword_count;
  keyword_name           := @sqlite3_keyword_name;
  keyword_check          := @sqlite3_keyword_check;
  txn_state              := @sqlite3_txn_state;
  create_function        := @sqlite3_create_function;
  create_function_v2     := @sqlite3_create_function_v2;
  create_window_function := @sqlite3_create_window_function;
  set_auxdata            := @sqlite3_set_auxdata;
  get_auxdata            := @sqlite3_get_auxdata;
  create_collation       := @sqlite3_create_collation;
  create_collation_v2    := @sqlite3_create_collation_v2;
  collation_needed       := @sqlite3_collation_needed;
  last_insert_rowid      := @sqlite3_last_insert_rowid;
  set_last_insert_rowid  := @sqlite3_set_last_insert_rowid;
  busy_timeout           := @sqlite3_busy_timeout;
  busy_handler           := @sqlite3_busy_handler;
  prepare_v2             := @sqlite3_prepare_v2;
  prepare_v3             := @sqlite3_prepare_v3;
  finalize               := @sqlite3_finalize;
  exec                   := @sqlite3_exec;
  next_stmt              := @sqlite3_next_stmt;
  reset                  := @sqlite3_reset;
  interrupt              := @sqlite3_interrupt;
  progress_handler       := @sqlite3_progress_handler;
  stmt_busy              := @sqlite3_stmt_busy;
  stmt_isexplain         := @sqlite3_stmt_isexplain;
  stmt_readonly          := @sqlite3_stmt_readonly;
  stmt_scanstatus        := @sqlite3_stmt_scanstatus;
  stmt_scanstatus_reset  := @sqlite3_stmt_scanstatus_reset;
  stmt_status            := @sqlite3_stmt_status;
  db_handle              := @sqlite3_db_handle;
  sql                    := @sqlite3_sql;
  expanded_sql           := @sqlite3_expanded_sql;
  normalized_sql         := @sqlite3_normalized_sql;
  step                   := @sqlite3_step;
  table_column_metadata  := @sqlite3_table_column_metadata;
  column_count           := @sqlite3_column_count;
  column_type            := @sqlite3_column_type;
  column_decltype        := @sqlite3_column_decltype;
  column_name            := @sqlite3_column_name;
  column_database_name   := @sqlite3_column_database_name;
  column_table_name      := @sqlite3_column_table_name;
  column_origin_name     := @sqlite3_column_origin_name;
  column_bytes           := @sqlite3_column_bytes;
  column_value           := @sqlite3_column_value;
  column_double          := @sqlite3_column_double;
  column_int             := @sqlite3_column_int;
  column_int64           := @sqlite3_column_int64;
  column_text            := @sqlite3_column_text;
  column_text16          := @sqlite3_column_text16;
  column_blob            := @sqlite3_column_blob;
  value_type             := @sqlite3_value_type;
  value_subtype          := @sqlite3_value_subtype;
  value_numeric_type     := @sqlite3_value_numeric_type;
  value_nochange         := @sqlite3_value_nochange;
  value_frombind         := @sqlite3_value_frombind;
  value_bytes            := @sqlite3_value_bytes;
  value_dup              := @sqlite3_value_dup;
  value_free             := @sqlite3_value_free;
  value_pointer          := @sqlite3_value_pointer;
  value_double           := @sqlite3_value_double;
  value_int64            := @sqlite3_value_int64;
  value_text             := @sqlite3_value_text;
  value_blob             := @sqlite3_value_blob;
  result_pointer         := @sqlite3_result_pointer;
  result_null            := @sqlite3_result_null;
  result_int64           := @sqlite3_result_int64;
  result_double          := @sqlite3_result_double;
  result_blob            := @sqlite3_result_blob;
  result_zeroblob        := @sqlite3_result_zeroblob;
  result_text            := @sqlite3_result_text;
  result_value           := @sqlite3_result_value;
  result_subtype         := @sqlite3_result_subtype;
  result_error           := @sqlite3_result_error;
  user_data              := @sqlite3_user_data;
  context_db_handle      := @sqlite3_context_db_handle;
  aggregate_context      := @sqlite3_aggregate_context;
  bind_text              := @sqlite3_bind_text;
  bind_blob              := @sqlite3_bind_blob;
  bind_zeroblob          := @sqlite3_bind_zeroblob;
  bind_double            := @sqlite3_bind_double;
  bind_int               := @sqlite3_bind_int;
  bind_int64             := @sqlite3_bind_int64;
  bind_null              := @sqlite3_bind_null;
  bind_pointer           := @sqlite3_bind_pointer;
  bind_value             := @sqlite3_bind_value;
  clear_bindings         := @sqlite3_clear_bindings;
  bind_parameter_count   := @sqlite3_bind_parameter_count;
  bind_parameter_index   := @sqlite3_bind_parameter_index;
  bind_parameter_name    := @sqlite3_bind_parameter_name;
  blob_open              := @sqlite3_blob_open;
  blob_reopen            := @sqlite3_blob_reopen;
  blob_close             := @sqlite3_blob_close;
  blob_read              := @sqlite3_blob_read;
  blob_write             := @sqlite3_blob_write;
  blob_bytes             := @sqlite3_blob_bytes;
  create_module_v2       := @sqlite3_create_module_v2;
  drop_modules           := @sqlite3_drop_modules;
  declare_vtab           := @sqlite3_declare_vtab;
  vtab_collation         := @sqlite3_vtab_collation;
  vtab_config            := @sqlite3_vtab_config;
  vtab_nochange          := @sqlite3_vtab_nochange;
  vtab_on_conflict       := @sqlite3_vtab_on_conflict;
  overload_function      := @sqlite3_overload_function;
  auto_extension         := @sqlite3_auto_extension;
  cancel_auto_extension  := @sqlite3_cancel_auto_extension;
  reset_auto_extension   := @sqlite3_reset_auto_extension;
  load_extension         := @sqlite3_load_extension;
  get_autocommit         := @sqlite3_get_autocommit;
  set_authorizer         := @sqlite3_set_authorizer;
  preupdate_hook         := @sqlite3_preupdate_hook;
  preupdate_old          := @sqlite3_preupdate_old;
  preupdate_new          := @sqlite3_preupdate_new;
  preupdate_count        := @sqlite3_preupdate_count;
  preupdate_depth        := @sqlite3_preupdate_depth;
  unlock_notify          := @sqlite3_unlock_notify;
  update_hook            := @sqlite3_update_hook;
  commit_hook            := @sqlite3_commit_hook;
  rollback_hook          := @sqlite3_rollback_hook;
  changes                := @sqlite3_changes;
  total_changes          := @sqlite3_total_changes;
  malloc                 := @sqlite3_malloc;
  realloc                := @sqlite3_realloc;
  free_                  := @sqlite3_free;
  msize                  := @sqlite3_msize;
  release_memory         := @sqlite3_release_memory;
  db_release_memory      := @sqlite3_db_release_memory;
  memory_used            := @sqlite3_memory_used;
  memory_highwater       := @sqlite3_memory_highwater;
  status64               := @sqlite3_status64;
  db_status              := @sqlite3_db_status;
  db_cacheflush          := @sqlite3_db_cacheflush;
  db_filename            := @sqlite3_db_filename;
  db_readonly            := @sqlite3_db_readonly;
  trace_v2               := @sqlite3_trace_v2;
  limit                  := @sqlite3_limit;
  backup_init            := @sqlite3_backup_init;
  backup_step            := @sqlite3_backup_step;
  backup_finish          := @sqlite3_backup_finish;
  backup_remaining       := @sqlite3_backup_remaining;
  backup_pagecount       := @sqlite3_backup_pagecount;
  serialize              := @sqlite3_serialize;
  deserialize            := @sqlite3_deserialize;
  wal_hook               := @sqlite3_wal_hook;
  wal_autocheckpoint     := @sqlite3_wal_autocheckpoint;
  wal_checkpoint_v2      := @sqlite3_wal_checkpoint_v2;
  snapshot_get           := @sqlite3_snapshot_get;
  snapshot_open          := @sqlite3_snapshot_open;
  snapshot_recover       := @sqlite3_snapshot_recover;
  snapshot_cmp           := @sqlite3_snapshot_cmp;
  snapshot_free          := @sqlite3_snapshot_free;
  soft_heap_limit64      := @sqlite3_soft_heap_limit64;
  config                 := @sqlite3_config;
  db_config              := @sqlite3_db_config;
  error_offset           := @sqlite3_error_offset;

  // ForceToUseSharedMemoryManager call before initialize otherwise SQLITE_MISUSE
  BeforeInitialization;
  // note: our static SQLite3 is compiled with SQLITE_OMIT_AUTOINIT defined
  sqlite3_initialize;
  // set fVersionNumber/fVersionText and call AfterInitialization
  inherited Create;
end;

destructor TSqlite3LibraryStatic.Destroy;
begin
  if Assigned(shutdown) then
    shutdown;
  inherited;
end;

procedure TSqlite3LibraryStatic.BeforeInitialization;
begin
  inherited BeforeInitialization; // set SQLITE_CONFIG_MULTITHREAD
  {$ifdef FPC}
  ForceToUseSharedMemoryManager;
  {$else}
  {$ifdef CPUX86}
  // Delphi .obj are using FastMM4 via malloc/free/realloc above functions
  fUseInternalMM := true;
  {$else}
  ForceToUseSharedMemoryManager; // Delphi .o
  {$endif CPUX86}
  {$endif FPC}
end;

procedure TSqlite3LibraryStatic.AfterInitialization;
var
  error: RawUtf8;
begin
  inherited AfterInitialization; // do nothing by default
  if (EXPECTED_SQLITE3_VERSION <> '') and
     not IdemPChar(pointer(fVersionText), EXPECTED_SQLITE3_VERSION) then
  begin
    FormatUtf8('Static SQLite3 library as included within % is outdated!' + CRLF +
      'Linked version is % whereas the current/expected is ' + EXPECTED_SQLITE3_VERSION +
      '.' + CRLF + CRLF + 'Please download latest SQLite3 ' + EXPECTED_SQLITE3_VERSION +
      ' revision from'+ CRLF + EXPECTED_STATIC_DOWNLOAD,
      [Executable.ProgramFileName, fVersionText], error);
    // SQLite3Log.Add.Log() would do nothing: we are in .exe initialization
    DisplayFatalError(' WARNING: deprecated SQLite3 engine', error);
  end;
end;

{$ifdef WINTELDELPHI}
function GetFileSizeEx(hFile: THandle; var FileSize: Int64): BOOL;
  stdcall; external kernel32;
function SetFilePointerEx(hFile: THandle; liDistanceToMove: Int64;
  lpNewFilePointer: PInt64; dwMoveMethod: DWORD): BOOL; stdcall; external kernel32;

{$ifndef SQLITE3_LEGACYXP}
procedure sqlite_AcquireSRWLockExclusive(var P: pointer); stdcall;
begin
  mormot.core.os.AcquireSRWLockExclusive(P);
end;

procedure sqlite_ReleaseSRWLockExclusive(var P: pointer); stdcall;
begin
  mormot.core.os.ReleaseSRWLockExclusive(P);
end;

function sqlite_GetTickCount64: Int64; stdcall;
begin
  result := mormot.core.os.GetTickCount64;
end;
{$endif SQLITE3_LEGACYXP}
{$endif WINTELDELPHI}

initialization
  {$ifdef WINTELDELPHI}
  imp_beginthreadex := @_beginthreadex;
  imp_endthreadex := @_endthreadex;
  imp_LeaveCriticalSection := @Windows.LeaveCriticalSection;
  imp_TryEnterCriticalSection := @Windows.TryEnterCriticalSection;
  imp_EnterCriticalSection := @Windows.EnterCriticalSection;
  imp_DeleteCriticalSection := @Windows.DeleteCriticalSection;
  imp_InitializeCriticalSection := @Windows.InitializeCriticalSection;
  imp_CloseHandle := @Windows.CloseHandle;
  imp_GetCurrentThreadId := @Windows.GetCurrentThreadId;
  {$ifndef SQLITE3_LEGACYXP}
  imp_GetOverlappedResult := @Windows.GetOverlappedResult;
  imp_TryAcquireSRWLockExclusive := GetProcAddress(kernelHandle, 'TryAcquireSRWLockExclusive');
  imp_InitializeSRWLock := GetProcAddress(kernelHandle, 'InitializeSRWLock');
  {$endif SQLITE3_LEGACYXP}
  {$endif WINTELDELPHI}
  FreeAndNil(sqlite3);
  sqlite3 := TSqlite3LibraryStatic.Create;

{$endif NOSQLITE3STATIC} // conditional defined -> auto-load local .dll/.so

end.

