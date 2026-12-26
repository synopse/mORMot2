{
  This file is a part of the Open Source Synopse mORMot framework 2,
  licensed under a MPL/GPL/LGPL three license - see LICENSE.md

   POSIX API calls for FPC, as used by mormot.core.os.pas
}

{$ifdef FPC}

uses
  baseunix,
  unix,
  unixcp,
  unixtype,
  unixutil, // for TTZInfo/TZSeconds - as used by sysutils anyway
  {$ifdef OSBSDDARWIN}
  sysctl,
  {$else}
  linux,
  syscall,
  {$ifdef OSLINUX}
  pwd,   // seems not available on Android
  {$endif OSLINUX}
  {$endif OSBSDDARWIN}
  {$ifdef FPCUSEVERSIONINFO} // to be enabled in mormot.defines.inc
    fileinfo,        // FPC 3.0 and up
    {$ifdef OSDARWIN}
      machoreader,   // MACH-O executables
    {$else}
      elfreader,     // ELF executables
    {$endif OSDARWIN}
  {$endif FPCUSEVERSIONINFO}
  errors,
  termio,
  dl,
  initc; // we statically link the libc for some raw calls

{$else}

uses
   Posix.SysTypes,
   Posix.Pthread,
   Posix.SysMman,
   mormot.core.os.delphi;

{$endif FPC}

// support TFileName=UnicodeString for Delphi and FPC trunk in -dUNICODERTL mode

{$ifdef UNICODE}
function _utf16toascii(s: PWordArray; d: PByteArray; l: PtrInt): pointer; forward;

type
  TFNTemp = TBuffer4K; // convert up to 4KB (=MAX_PATH) of UTF-8 bytes

function PosixFN(const fn: TFileName; var tmp: TFNTemp): PAnsiChar;
var
  l: PtrInt;
begin
  l := length(fn);
  if (l = 0) or
     (l > high(tmp)) then
    exit(nil);
  if IsAnsiCompatibleW(pointer(fn), l) then // most common case
    _utf16toascii(pointer(fn), @tmp, l)
  else
    UnicodeToUtf8(@tmp, SizeOf(tmp), pointer(fn), l); // FPC RTL is just fine
  result := @tmp;
end;

function PosixOpen(const FileName: TFileName; Flags: cint): cint;
var
  tmp: TFNTemp;
begin
  result := FpOpen(PosixFN(FileName, tmp), Flags);
end;

function PosixDlopen(const FileName: TFileName): TLibHandle;
var
  tmp: TFNTemp;
begin
  result := TLibHandle(dlopen(PosixFN(FileName, tmp), RTLD_NOW));
end;

function PosixStat(const FileName: TFileName; var st: TStat;
  FollowLink: boolean = true): cint;
var
  tmp: TFNTemp;
  p: PAnsiChar;
begin
  p := PosixFN(FileName, tmp);
  if FollowLink then
    result := FpStat(p, st)
  else
    result := FpLStat(p, st);
end;

function PosixUtime(const FileName: TFileName; Times: PUtimBuf): cint;
var
  tmp: TFNTemp;
begin
  result := FpUtime(PosixFN(FileName, tmp), Times);
end;

function PosixAccess(const FileName: TFileName; Mode: cint): cint;
var
  tmp: TFNTemp;
begin
  result := FpAccess(PosixFN(FileName, tmp), Mode);
end;

function PosixUnlink(const FileName: TFileName): cint;
var
  tmp: TFNTemp;
begin
  result := FpUnlink(PosixFN(FileName, tmp));
end;

function PosixRename(const OldName, NewName: TFileName): cint;
var
  o, n: TFNTemp;
begin
  result := FpRename(PosixFN(OldName, o), PosixFN(NewName, n));
end;

function PosixRmdir(const DirName: TFileName): cint;
var
  tmp: TFNTemp;
begin
  result := FpRmdir(PosixFN(DirName, tmp));
end;

function PosixChmod(const FileName: TFileName; Mode: mode_t): cint;
var
  tmp: TFNTemp;
begin
  result := FpChmod(PosixFN(FileName, tmp), Mode);
end;

function PosixChdir(const DirName: TFileName): cint;
var
  tmp: TFNTemp;
begin
  result := FpChdir(PosixFN(DirName, tmp));
end;

function PosixSymlink(const Target, SymLink: TFileName): cint;
var
  t, l: TFNTemp;
begin
  result := FpSymlink(PosixFN(Target, t), PosixFN(SymLink, l));
end;

function PosixOpenDir(const DirName: TFileName): pDir;
var
  tmp: TFNTemp;
begin
  result := FpOpendir(PosixFN(DirName, tmp));
end;

function PosixStatFS(const Path: TFileName; Info: pointer{PStatfs}): cint;
var
  tmp: TFNTemp;
begin
  result := fpStatFS(PosixFN(Path, tmp), Info);
end;

{$ifdef FPC}
function FindResource(Instance: TLibHandle; ResourceName, ResType: PChar): TLibHandle;
var
  tmp: TBuffer4K; // use RTL UTF-16 to UTF-8 conversion
begin // FPC resourcemanager.FindResourceFunc() expects PAnsiChar parameters
  if PtrUInt(ResourceName) <= high(word) then
    exit(system.FindResource(Instance, ResourceName, ResType));
  UnicodeToUtf8(@tmp, SizeOf(tmp), ResourceName, StrLenW(ResourceName));
  result := system.FindResource(Instance, @tmp, ResType);
end;
{$endif FPC}

{$else}

function PosixOpen(const FileName: TFileName; Flags: cint): cint; inline;
begin
  result := FpOpen(pointer(FileName), Flags);
end;

function PosixDlopen(const FileName: TFileName): TLibHandle; inline;
begin
  result := TLibHandle(dlopen(pointer(FileName), RTLD_NOW));
end;

function PosixStat(const FileName: TFileName; var st: TStat;
  FollowLink: boolean = true): cint; inline;
begin
  if FollowLink then
    result := FpStat(pointer(FileName), st)
  else
    result := FpLStat(pointer(FileName), st);
end;

function PosixUtime(const FileName: TFileName; Times: PUtimBuf): cint; inline;
begin
  result := FpUtime(pointer(FileName), Times);
end;

function PosixAccess(const FileName: TFileName; Mode: cint): cint; inline;
begin
  result := FpAccess(pointer(FileName), Mode);
end;

function PosixUnlink(const FileName: TFileName): cint; inline;
begin
  result := FpUnlink(pointer(FileName));
end;

function PosixRename(const OldName, NewName: TFileName): cint; inline;
begin
  result := FpRename(pointer(OldName), pointer(NewName));
end;

function PosixRmdir(const DirName: TFileName): cint; inline;
begin
  result := FpRmdir(pointer(DirName));
end;

function PosixChmod(const FileName: TFileName; Mode: mode_t): cint; inline;
begin
  result := FpChmod(pointer(FileName), Mode);
end;

function PosixChdir(const DirName: TFileName): cint; inline;
begin
  result := FpChdir(pointer(DirName));
end;

function PosixSymlink(const Target, SymLink: TFileName): cint; inline;
begin
  result := FpSymlink(pointer(Target), pointer(SymLink));
end;

function PosixOpenDir(const DirName: TFileName): pDir; inline;
begin
  result := FpOpendir(pointer(DirName));
end;

function PosixStatFS(const Path: TFileName; Info: pointer): cint; inline;
begin
  result := FpStatFS(pointer(Path), Info);
end;

{$endif UNICODE}

// define some raw text functions, to avoid linking mormot.core.text

function _GetNextSpaced(var P: PAnsiChar): RawUtf8; forward;
function _GetNextCardinal(var P: PAnsiChar): PtrUInt; forward;

procedure LowerSelf(p: PAnsiChar);
begin
  if p <> nil then
    repeat
      if (p^ >= 'A') and
         (p^ <= 'Z') then
        inc(p^, 32);
      inc(p);
    until p^ = #0;
end;

function LowerU(const u: RawUtf8): RawUtf8;
begin
  FastSetString(result, pointer(u), length(u));
  LowerSelf(pointer(result));
end;

function IdemPChar(p, up: PUtf8Char): boolean; inline;
var
  c, u: AnsiChar;
begin
  // we know that p<>nil and up<>nil within this unit
  result := false;
  repeat
    u := up^;
    if u = #0 then
      break;
    c := p^;
    if (c >= 'a') and
       (c <= 'z') then
      dec(c, 32);
    if c <> u then
      exit;
    inc(up);
    inc(p);
  until false;
  result := true;
end;

function IdemPChars(const s: RawUtf8; up: PUtf8Char): PtrInt;
begin
  result := 0;
  if s <> '' then
    while up^ <> #0 do
    begin
      if IdemPChar(pointer(s), up) then
        exit;
      inc(up, StrLen(up) + 1);
      inc(result);
    end;
  result := -1;
end;

var
  OSSafe: TLightLock; // when GlobalLock is overkill


{ ****************** Unicode, Time, File process }

procedure FileTimeToInt64(FT: PFileTime; Q64: PQWordRec);
  {$ifdef HASINLINE} inline; {$endif}
begin
  Q64^.V := PQWord(FT)^; // TFileTime = packed record on POSIX
end;

procedure Int64ToFileTime(Q64: PQWordRec; FT: PFileTime);
  {$ifdef HASINLINE} inline; {$endif}
begin
  PQWord(FT)^ := Q64^.V;
end;

var // two flag sets of 8 items = 8-bit byte efficient storage and access
  _F0: set of (fIsDebuggerTested, fIsDebuggerPresent, fStdOutHasColors,
    fNoURandom, fNoRandom, fProcFileSystemsTested,
    fLinuxEventFdFailed, fLinuxGetRandomFailed);
  _F1: set of (fMachTimeNanoSec, fNoTryProcExe, fStubMemoryExecXorWrite,
    fSynDaemonIntercepted, fSigPipeDisabled);

function SortDynArrayFileName(const A, B): integer; // = TFileName
begin // file extension, then file name case-sensitive comparison on POSIX
  result := 0;
  if pointer(A) = pointer(B) then
    exit;
  result := {$ifdef UNICODE}StrCompW{$else}StrComp{$endif}(
              PosExtString(pointer(A)), PosExtString(pointer(B)));
  if result = 0 then
    result := {$ifdef UNICODE}StrCompW{$else}StrComp{$endif}(pointer(A), pointer(B));
end;

function TDirectoryBrowser.Make(const fn: TFileName): TFileName;
begin
  result := fCurrentDir + fn; // MAX_PATH is usually not a concern on POSIX
end;

function LibraryOpen(const LibraryName: TFileName): TLibHandle;
var
  exp: TFileName;
begin
  if Pos('/', LibraryName) > 1 then // relative path but not 'libcrypto.so.4'
  begin
    // try to load as absolute file name so that dladdr() returns full path
    exp := ExpandFileName(LibraryName);
    result := PosixDlopen(exp);
    if result <> 0 then
      exit;
  end;
  // absolute '/path/to/lib.so' or system-resolved plain 'lib.so'
  result := PosixDlopen(LibraryName);
end;

procedure LibraryClose(Lib: TLibHandle);
begin
  dlclose(pointer(Lib));
end;

function LibraryResolve(Lib: TLibHandle; ProcName: PAnsiChar): pointer;
begin
  result := dlsym(pointer(Lib), ProcName);
end;

function LibraryResolve2(Lib: TLibHandle; const a, b: string): pointer;
var
  name: RawUtf8;
begin
  _toutf8(a + b, name);
  result := LibraryResolve(Lib, pointer(name));
end;

function LibraryError: string;
begin
  result := dlerror;
end;


{ TIcuLibrary }

procedure TIcuLibrary.Done;
var
  i: PtrInt;
begin
  if fLoaded then
  begin
    for i := 0 to fSharedCount - 1 do
      ucnv_close(fSharedCnv[i]);
    fSharedCount := 0;
  end;
  if icui18n <> 0 then
    LibraryClose(icui18n);
  if icu <> 0 then
    LibraryClose(icu);
  if icudata <> 0 then
    LibraryClose(icudata);
  icu := 0;
  icudata := 0;
  icui18n := 0;
  @ucnv_open := nil;
end;

function TIcuLibrary.IsAvailable: boolean;
begin
  if Disabled then
    exit(false);
  if not fLoaded then
    DoLoad;
  result := Assigned(ucnv_open);
end;

{$ifdef FPC}
function IsWideStringManagerProperlyInstalled: boolean;
const
  u: WideChar = #$2020; // should convert to dagger glyph #134 in CP 1252
var
  d: RawByteString;
begin
  try
    widestringmanager.Unicode2AnsiMoveProc(@u, d, 1252, 1);
    result := (length(d) = 1) and
              (d[1] = #134);
    // the default RTL handler would just return '?'
  except
    result := false;
  end;
end;
{$endif FPC}

procedure TIcuLibrary.DoLoad(const LibName: TFileName; Version: string);
const
  NAMES: array[0..15] of string = (
    'ucnv_open',
    'ucnv_close',
    'ucnv_reset',
    'ucnv_setSubstChars',
    'ucnv_setFallback',
    'ucnv_fromUChars',
    'ucnv_toUChars',
    'u_strToUpper',
    'u_strToLower',
    'u_strCompare',
    'u_strCaseCompare',
    'u_getDataDirectory',
    'u_setDataDirectory',
    'u_init',
    'u_toupper',
    'u_tolower');
  ICU_MAX = 80; // latest ICU 78 was released 2025-10-30
  {$ifdef OSANDROID}
  // https://developer.android.com/guide/topics/resources/internationalization
  ICU_VER: array[1..18] of string = (
    '_3_8', '_4_2', '_44', '_46', '_48', '_50', '_51', '_53', '_55',
    '_56', '_58', '_60', '_63', '_66', '_68', '_70', '_72', '_75');
  ICU_MIN = 76; // previous versions are known and listed within ICU_VER[]
  SYSDATA: PAnsiChar = '/system/usr/icu';
  {$else}
  ICU_MIN = 44;
  SYSDATA: PAnsiChar = '';
  {$endif OSANDROID}
var
  i: integer;
  err: SizeInt;
  P: PPointerArray;
  {$ifndef OSDARWIN}
  fn, so: string;
  {$endif OSDARWIN}
  v, vers: string;
  data: PAnsiChar;
begin
  GlobalLock;
  try
    if fLoaded then
      exit; // try once
    fLoaded := true;
    fSharedCount := 0;
    if LibName <> '' then
    begin
      icu := LibraryOpen(LibName);
      if icu = 0 then
        exit;
    end
    else
    begin
      {$ifdef OSDARWIN}
      // Mach OS has its own ICU set of libraries
      icu := LibraryOpen('libicuuc.dylib');
      if icu <> 0 then
        icui18n := LibraryOpen('libicui18n.dylib');
      {$else}
      // libicudata should be loaded first because other two depend on it
      icudata := LibraryOpen('libicudata.so');
      {$ifndef OSANDROID}
      if icudata = 0 then
      begin
        // there is no link to the library -> try e.g. 'libicudata.so.67'
        if Version <> '' then
        begin
          fn := 'libicudata.so.' + Version;
          icudata := LibraryOpen(fn);
        end;
        if icudata = 0 then
          for i := ICU_MAX downto ICU_MIN do
          begin
            v := IntToStr(i);
            fn := 'libicudata.so.' + v;
            icudata := LibraryOpen(fn);
            if icudata <> 0 then
            begin
              Version := v;
              break;
            end;
          end;
        if icudata <> 0 then
          so := '.' + Version;
      end;
      {$endif OSANDROID}
      if icudata <> 0 then
      begin
        fn := 'libicuuc.so' + so;
        icu := LibraryOpen(fn);
        if icu <> 0 then
        begin
          fn := 'libicui18n.so' + so;
          icui18n := LibraryOpen(fn);
        end;
      end;
      {$ifdef OSANDROID}
      if icu = 0 then
      begin
        // current Android has no libicudata.so (its data is part of the i18n
        // APEX) but still publishes libicuuc.so/libicui18n.so to the apps
        icu := LibraryOpen('libicuuc.so');
        if icu <> 0 then
          icui18n := LibraryOpen('libicui18n.so');
      end;
      {$endif OSANDROID}
      {$endif OSDARWIN}
      if icui18n = 0 then
      begin
        {$ifdef FPC}
        // we did not find any ICU installed -> ensure iconv/RTL fallback is ok
        if not IsWideStringManagerProperlyInstalled then
          DisplayFatalError('ICU ' + CPU_ARCH_TEXT + ' is not available',
            'Either install it or put cwstring in your uses clause as fallback');
        {$endif FPC}
        Done;
        exit;
      end
    end;
    // ICU append a version prefix to all its functions e.g. ucnv_open_66
    if (Version <> '') and
       (LibraryResolve2(icu, 'ucnv_open_', Version) <> nil) then
      vers := '_' + Version // matched the explicit version
    else
    begin
      {$ifdef OSANDROID}
      for i := high(ICU_VER) downto 1 do // only check official version numbers
      begin
        if LibraryResolve2(icu, NAMES[0], ICU_VER[i]) <> nil then
        begin
          vers := ICU_VER[i];
          break;
        end;
      end;
      if vers = '' then // no official version number matched
      {$endif OSANDROID}
      if LibraryResolve(icu, 'ucnv_open') = nil then
        for i := ICU_MAX downto ICU_MIN do
        begin
          v := IntToStr(i);
          if LibraryResolve2(icu, 'ucnv_open_', v) <> nil then
          begin
            vers := '_' + v;
            break;
          end;
        end;
    end;
    P := @@ucnv_open;
    for i := 0 to high(NAMES) do
    begin
      P[i] := LibraryResolve2(icu, NAMES[i], vers);
      if P[i] = nil then
      begin
        @ucnv_open := nil;
        exit;
      end;
    end;
    data := u_getDataDirectory;
    if (data = nil) or
       (data^ = #0) then
      if SYSDATA <> '' then
        u_setDataDirectory(SYSDATA);
    err := 0;
    u_init(err);
  finally
    GlobalUnLock;
  end;
end;

function TIcuLibrary.ForceLoad(const LibName: TFileName; const Version: string): boolean;
begin
  Done;
  fLoaded := false;
  DoLoad(LibName, Version);
  result := Assigned(ucnv_open);
  if result and
     Disabled then
    Disabled := false; // reset on success
end;

function TIcuLibrary.ucnv(codepage: cardinal): pointer;
var
  cp: TShort16;
  err: SizeInt;
  {$ifdef FPC_INTEL}
  mask: cardinal;
  {$endif FPC_INTEL}
begin
  if not IsAvailable then
    exit(nil);
  Unicode_CodePageName(codepage, cp);
  {$ifdef FPC_INTEL}
  mask := GetMXCSR;
  SetMXCSR(mask or $0080 {MM_MaskInvalidOp} or $1000 {MM_MaskPrecision});
  {$endif FPC_INTEL}
  err := 0;
  result := ucnv_open(@cp[1], err);
  if result <> nil then
  begin
    err := 0;
    ucnv_setSubstChars(result, '?', 1, err);
    ucnv_setFallback(result, true);
  end;
  {$ifdef FPC_INTEL}
  SetMXCSR(mask);
  {$endif FPC_INTEL}
end;

function TIcuLibrary.SharedUcnv(codepage: cardinal; out ndx: PtrInt): pointer;
var
  i, n: PtrInt;
begin
  result := nil;
  if (codepage < CP_MIN) or
     (codepage >= CP_RAWBLOB) or
     not IsAvailable then
    exit;
  // quickly check if this codepage is part of cached converters
  n := fSharedCount;
  i := fSharedLast;
  if (PtrUInt(i) >= PtrUInt(n)) or
     (fSharedCP[i] <> codepage) then
    i := WordScanIndex(@fSharedCP, n, codepage); // SSE2 brute force search
  if i >= 0 then
  begin
    ndx := i; // for eventual SharedUcnvUnLock()
    fSharedLast := i; // optimistic usage
    if TLightLock(fSharedLock[i]).TryLock then
      result := fSharedCnv[i]; // this thread acquired this converter
    exit;
  end;
  // first time we see this codepage: try to add in our internal cache
  TLightLock(fSharedMainLock).Lock; // main write lock
  try
    n := fSharedCount;
    if (n <> length(fSharedCP)) and // cache up to 32 instances
       (WordScanIndex(@fSharedCP, n, codepage) < 0) then // paranoid
    begin
      result := ucnv(codepage);
      if result = nil then
        exit;
      ndx := n;
      fSharedLast := n;
      fSharedCP[n] := CodePage;
      fSharedLock[n] := 1; // = Init + Lock
      fSharedCnv[n] := result;
      inc(fSharedCount); // should be set last
    end;
  finally
    TLightLock(fSharedMainLock).UnLock;
  end;
end;

procedure TIcuLibrary.SharedUcnvUnLock(ndx: PtrInt);
begin
  ucnv_reset(fSharedCnv[ndx]); // clean-up from this thread (before unlock)
  TLightLock(fSharedLock[ndx]).UnLock;
end;

procedure syslog(priv: integer; fmt: PAnsiChar; arg: array of const);
  cdecl; external clib name 'syslog';

const
  MAX_SYSLOG = 1500; // mimics UDP/Ethernet frame truncation

function SysLogSend(priority: integer; msg: PUtf8Char; len: PtrInt): boolean;
var
  tmp: array[0 .. MAX_SYSLOG] of AnsiChar;
begin
  result := (len > 1) and
            (len <= MAX_SYSLOG);
  if not result then
    exit;
  if msg[len] <> #0 then
  begin
    MoveFast(msg^, tmp, len);
    tmp[len] := #0; // make ASCIIZ for %s parameter
    msg := @tmp;
  end;
  syslog(priority, '%s', [msg]);
end;

{$ifdef FPC} // if not in mormot.core.os.delphi.pas

{$ifdef NODIRECTTHREADMANAGER} // try to stabilize MacOS/BSD pthreads API calls

function GetCurrentThreadId: TThreadID;
begin
  result := system.GetCurrentThreadID();
end;

function TryEnterCriticalSection(var cs: TRTLCriticalSection): integer;
begin
  result := system.TryEnterCriticalSection(cs);
end;

procedure EnterCriticalSection(var cs: TRTLCriticalSection);
begin
  system.EnterCriticalSection(cs);
end;

procedure LeaveCriticalSection(var cs: TRTLCriticalSection);
begin
  system.LeaveCriticalSection(cs);
end;

{$endif NODIRECTTHREADMANAGER}

function CompareStringRTL(A, B: PWideChar; AL, BL, flags: integer): integer;
var
  U1, U2: UnicodeString; // allocate two temporary strings :(
begin
  // cwstring as fallback, using iconv on systems where ICU is not available
  FastSynUnicode(U1, A, AL);
  FastSynUnicode(U2, B, BL);
  result := widestringmanager.CompareUnicodeStringProc(
    U1, U2, TCompareOptions(flags));
end;

function AnsiToWideRTL(CodePage: cardinal; A: PAnsiChar; W: PWideChar;
  AL, WL: PtrInt): PtrInt;
var
  tmp: UnicodeString;
begin
  // cwstring as fallback, using iconv on systems where ICU is not available
  widestringmanager.Ansi2UnicodeMoveProc(A, CodePage, tmp, AL);
  result := length(tmp);
  if result > WL then
    result := WL;
  MoveFast(pointer(tmp)^, W^, result * 2);
end;

function WideToAnsiRTL(CodePage: cardinal; W: PWideChar; A: PAnsiChar;
  WL, AL: PtrInt): PtrInt;
var
  tmp: RawByteString;
begin
  // cwstring as fallback, using iconv on systems where ICU is not available
  widestringmanager.Unicode2AnsiMoveProc(W, tmp, CodePage, WL);
  result := length(tmp);
  if result > AL then
    result := AL;
  MoveFast(pointer(tmp)^, A^, result);
end;

{$else}

procedure FileClose(F: THandle);
var
  res: cint;
begin
  repeat
    res := fpclose(F);
  until (res <> -1) or
        (GetLastError <> ESysEINTR);
end;

function GetCurrentThreadId: TThreadID;
begin
  result := Posix.Pthread.GetCurrentThreadID();
end;

function TryEnterCriticalSection(var cs: TRTLCriticalSection): integer;
begin
  result := ord(TMonitor.TryEnter(cs));
end;

procedure EnterCriticalSection(var cs: TRTLCriticalSection);
begin
  TMonitor.Enter(cs);
end;

procedure LeaveCriticalSection(var cs: TRTLCriticalSection);
begin
  TMonitor.Exit(cs);
end;

function CompareStringRTL(A, B: PWideChar; AL, BL, flags: integer): integer;
begin
  result := StrCompW(A, B); // Delphi POSIX is likely to use ICU anyway
end;

function AnsiToWideRTL(CodePage: cardinal; A: PAnsiChar; W: PWideChar;
  AL, WL: PtrInt): PtrInt;
begin
  result := 0;
end;

function WideToAnsiRTL(CodePage: cardinal; W: PWideChar; A: PAnsiChar;
  WL, AL: PtrInt): PtrInt;
begin
  result := 0;
end;

{$endif FPC}

const
  // for CompareStringW() Windows-like call in Unicode_CompareString()
  LOCALE_USER_DEFAULT = $400; // ignored in practice
  NORM_IGNORECASE = 1 shl ord(coIgnoreCase); // [widestringmanager.coIgnoreCase]
  U_FOLD_CASE_DEFAULT = 0;
  U_COMPARE_CODE_POINT_ORDER = $8000;

function CompareStringW(locale, flags: DWORD;
  A: PWideChar; AL: integer; B: PWideChar; BL: integer): PtrInt;
var
  err: SizeInt;
begin
  if AL < 0 then
    AL := StrLenW(A);
  if BL < 0 then
    BL := StrLenW(B);
  err := 0;
  if icu.IsAvailable then // use the standard ICU library available on this system
    if flags and NORM_IGNORECASE <> 0 then
      result := icu.u_strCaseCompare(A, AL, B, BL, U_COMPARE_CODE_POINT_ORDER, err)
    else
      result := icu.u_strCompare(A, AL, B, BL, {codepointorder=}true)
  else
    result := CompareStringRTL(A, B, AL, BL, flags); // RTL fallback
  inc(result, 2); // caller would make -2 to get regular -1/0/1 comparison values
end;

function Unicode_AnsiToWide(A: PAnsiChar; W: PWideChar;
  LA, LW, CodePage: PtrInt): integer;
var
  cnv: pointer;
  err: SizeInt;
  ndx: PtrInt;
begin
  if CodePage = CP_UTF8 then
  begin
    result := Utf8ToUnicode(W, LW, A, LA); // FPC RTL is safe and fast enough
    if result > 0 then
      dec(result); // Utf8ToUnicode() returned length includes #0 terminator
    exit;
  end
  else if (CodePage < CP_MIN) or
          (CodePage >= CP_RAWBLOB) or
          (LA <= 0) then
    exit(0); // clearly invalid/unsupported CodePage or void input
  if not icu.IsAvailable then
    exit(AnsiToWideRTL(CodePage, A, W, LA, LW)); // don't try ICU at all
  err := 0;
  cnv := icu.SharedUcnv(CodePage, ndx); // try from our thread-safe cache
  if cnv <> nil then
  begin
    result := icu.ucnv_toUChars(cnv, W, LW, A, LA, err);
    icu.SharedUcnvUnLock(ndx);
  end
  else
  begin
    cnv := icu.ucnv(CodePage); // use a transient converter if locked
    if cnv <> nil then
    begin
      result := icu.ucnv_toUChars(cnv, W, LW, A, LA, err);
      icu.ucnv_close(cnv);
    end
    else // fallback to cwstring/iconv
      exit(AnsiToWideRTL(CodePage, A, W, LA, LW));
  end;
  if result < 0 then
    result := 0
  else if result > LW then
    result := LW; // cap to the required length on ICU overflow
end;

function Unicode_WideToAnsi(W: PWideChar; A: PAnsiChar;
  LW, LA, CodePage: PtrInt): integer;
var
  cnv: pointer;
  err: SizeInt;
  ndx: PtrInt;
begin
  if CodePage = CP_UTF8 then // FPC RTL is correct, and fast enough for UTF-8
  begin
    result := UnicodeToUtf8(A, LA, W, LW);
    if result > 0 then
      dec(result); // UnicodeToUtf8() result includes the #0 terminator
    exit;
  end
  else if (CodePage < CP_MIN) or
          (CodePage >= CP_RAWBLOB) or
          (LW <= 0) then
    exit(0); // clearly invalid/unsupported CodePage or void input
  if icu.IsAvailable then
  begin
    err := 0;
    cnv := icu.SharedUcnv(CodePage, ndx); // try from our thread-safe cache
    if cnv <> nil then
    begin
      result := icu.ucnv_fromUChars(cnv, A, LA, W, LW, err);
      icu.SharedUcnvUnLock(ndx);
    end
    else
    begin
      cnv := icu.ucnv(CodePage); // use a transient converter if locked
      if cnv <> nil then
      begin
        result := icu.ucnv_fromUChars(cnv, A, LA, W, LW, err);
        icu.ucnv_close(cnv);
      end
      else // fallback to cwstring/iconv (less complete than ICU)
        result := WideToAnsiRTL(CodePage, W, A, LW, LA);
    end;
  end
  else
    result := WideToAnsiRTL(CodePage, W, A, LW, LA); // don't try ICU at all
  if result > LA then
    result := LA; // cap to the required length on ICU overflow
  if result <= 0 then
    result := 0
  else
    case CodePage of
      CP_HZ: // HZ-GB2312
        if (result >= 2) and
           (PWord(A)^ = ord('~') + ord('}') shl 8) then // to match Windows API
        begin
          dec(result, 2); // trim RFC 1842 escape from HZ mode to ASCII mode
          MoveFast(A[2], A[0], result);
        end;
    end;
end;

// mimics WinAPI CharUpperBuffW/CharLowerBuffW in-place UTF-16 conversion
procedure Unicode_InPlaceCaseUtf16(W, WEnd: pointer; Upper: boolean);
var
  n: PtrInt;
  c, mapped: PtrUInt;
begin
  while PtrUInt(W) < PtrUInt(WEnd) do
  begin
    c := PWord(W)^;
    // pure ASCII fast path
    if c <= $7f then
    begin
      if Upper then
      begin
        if AnsiChar(c) in ['a' .. 'z'] then
          dec(c, 32);
      end
      else if AnsiChar(c) in ['A' .. 'Z'] then
        inc(c, 32);
      PWord(W)^ := c;
      inc(PWord(W));
      continue;
    end;
    // decode UTF-16 surrogate pair
    n := 1;
    if (c >= $d800) and
       (c <= $dbff) then
    begin
      inc(PWord(W));
      if W = WEnd then
        exit;
      mapped := PWord(W)^;
      dec(PWord(W));
      if (mapped >= $dc00) and
         (mapped <= $dfff) then
      begin
        c := $10000 + ((c - $d800) shl 10) + mapped - $dc00;
        n := 2;
      end;
    end;
    // apply single code-point mapping to keep the original WideChar count
    if Upper then
      mapped := icu.u_toupper(c)
    else
      mapped := icu.u_tolower(c);
    // in-place re-encoding, replacing only if matching input UTF-16 encoding
    if n = 1 then
    begin
      if mapped <= $ffff then
        PWord(W)^ := mapped;
    end
    else if (mapped >= $10000) and
            (mapped <= $10ffff) then
    begin
      dec(mapped, $10000);
      PCardinal(W)^ := $dc00d800 + (mapped shr 10) + (mapped and $3ff) shl 16;
    end; // keep plain input W[] if converted codepoint is not the same
    inc(PWord(W), n);
  end;
end;

function Unicode_InPlaceUpper(W: PWideChar; WLen: integer): integer;
var
  err, i: SizeInt;
begin
  if icu.IsAvailable then
  begin
    // call the more accurate ICU library
    err := 0;
    result := icu.u_strToUpper(W, WLen, W, WLen, nil, err);
    // UErrorCode is signed 32-bit: negative warnings are successful
    if (PInteger(@err)^ > 0) or
       (result < 0) or
       (result > WLen) then
    begin
      // ICU keeps the overlapping input unchanged on overflow -> u_toupper()
      Unicode_InPlaceCaseUtf16(W, W + WLen, {upper=}true);
      result := WLen;
    end;
  end
  else
  begin
    // simple fallback code only handling 'a'..'z' -> 'A'..'Z' basic conversion
    for i := 0 to WLen - 1 do
      if ord(W[i]) in [ord('a')..ord('z')] then
        dec(W[i], 32);
    result := WLen;
  end;
end;

function Unicode_InPlaceLower(W: PWideChar; WLen: integer): integer;
var
  err, i: SizeInt;
begin
  if icu.IsAvailable then
  begin
    // call the accurate ICU library
    err := 0;
    result := icu.u_strToLower(W, WLen, W, WLen, nil, err);
    if (PInteger(@err)^ > 0) or
       (result < 0) or
       (result > WLen) then
    begin
      // ICU keeps the overlapping input unchanged on overflow -> u_tolower()
      Unicode_InPlaceCaseUtf16(W, W + WLen, {upper=}false);
      result := WLen;
    end;
  end
  else
  begin
    // simple fallback code only handling 'A'..'Z' -> 'a'..'z' basic conversion
    for i := 0 to WLen - 1 do
      if ord(W[i]) in [ord('A')..ord('Z')] then
        inc(W[i], 32);
    result := WLen;
  end;
end;

function GetDesktopWindow: PtrUInt;
begin
  result := 0; // fixed result on a window-abstracted system
end;


const
  // very fast Gregorian date translation - see TSynSystemTime.FromJulianDay
  D0    = 1461;
  D1    = 146097;
  D2    = 153;
  CGREG = 1721119;
  C1970 = 2440588;
  DaysFromMarch: array[0 .. 11] of word = (
    0, 31, 61, 92, 122, 153, 184, 214, 245, 275, 306, 337);

procedure DaysToGregorian(t: cardinal; var result: TSystemTime);
var
  t2, t3: cardinal;
begin
  t := t * 4 - 1;
  t3 := t div D1;
  t2 := (t - t3 * D1) and not 3;
  t := (t2 + 3) div D0;
  result.Year := t3 * 100 + t;
  t3 := t * D0;
  inc(t2, 7);
  dec(t2, t3);
  t2 := t2 shr 2;
  t3 := t2 * 535;
  dec(t3, 202);
  t3 := t3 shr 14;
  result.Day := t2 - DaysFromMarch[t3]; // pre-computed (Month * D2 + 2) div 5
  if t3 < 10 then
    result.Month := t3 + 3
  else
  begin
    result.Month := t3 - 9;
    inc(result.Year);
  end;
  result.DayOfWeek := 0;
end;

procedure EpochToSystemTime(epoch: PtrUInt; out result: TSystemTime);
var
  t: PtrUInt;
begin
  t := epoch div SecsPerDay;
  DaysToGregorian(t + (C1970 - CGREG), result);
  dec(epoch, t * SecsPerDay);
  t := epoch div SecsPerHour;
  result.Hour := t;
  dec(epoch, t * SecsPerHour);
  t := epoch div SecsPerMin;
  result.Minute := t;
  result.Second := epoch - t * SecsPerMin;
end; // caller should set result.MilliSecond

function ToEpoch(const utc: TDateTime): TUnixTime; inline;
begin // inlined DateTimeToUnixTime() from mormot.core.datetime.pas
  result := round((utc - UnixDateDelta) * SecsPerDay);
end;

{$ifdef FPC} // if not in mormot.core.os.delphi.pas

{$if declared(TTZInfo) and
     not defined(OSANDROID)}
// TTZInfo is the new native FPC way of handling time zones on POSIX

function GetLocalBias(I64: TUnixTime): PtrInt; inline;
var
  nfo: TTZInfo; // thread-safe local copy
begin
  if GetLocalTimezone(I64, {utc=}true, nfo) then // very fast RTL function
    result := nfo.seconds
  else
    result := TZSeconds; // fallback to old global value (paranoid)
end;

function ToLocalTime(const utc: TDateTime): TDateTime; inline;
begin
  result := utc + GetLocalBias(ToEpoch(utc)) * SecsPerDate;
end;

function ToUtcTime(const local: TDateTime): TDateTime; inline;
begin // use TZSeconds to assume it is the current local time
  result := local - GetLocalBias(ToEpoch(local) - TZSeconds) * SecsPerDate;
end;

function EpochToLocal(I64: TUnixTime): TUnixTime; inline;
begin
  result := I64 + GetLocalBias(I64);
end;

{$else}

// fallback to TZSeconds i.e. libc localtime() on Android or FPC 3.2.0/3.2.2

function ToLocalTime(const utc: TDateTime): TDateTime; inline;
begin
  result := utc + TZSeconds * SecsPerDate;
end;

function ToUtcTime(const local: TDateTime): TDateTime; inline;
begin
  result := local - TZSeconds * SecsPerDate;
end;

function EpochToLocal(I64: TUnixTime): TUnixTime; inline;
begin
  result := I64 + TZSeconds;
end;

{$ifend declared(TTZInfo)}

{$endif FPC}

function UtcToLocal(utc: TDateTime): TDateTime;
begin
  result := ToLocalTime(utc);
end;

function LocalToUtc(local: TDateTime): TDateTime;
begin
  result := ToUtcTime(local);
end;

function UnixTimeToLocal(I64: TUnixTime): TDateTime;
begin
  result := EpochToLocal(I64) * SecsPerDate + UnixDateDelta;
end;

procedure UnixTimeToLocal(I64: TUnixTime; out Local: TSystemTime);
begin
  EpochToSystemTime(EpochToLocal(i64), Local);
  Local.MilliSecond := 0;
end;

function LocalToUnixTime(local: TDateTime): TUnixTime;
begin
  result := ToEpoch(ToUtcTime(local));
end;

{$ifdef OSDARWIN} // OSX has no clock_gettime() API but its own MACH API

type
  TTimebaseInfoData = record
    Numer: cardinal;
    Denom: cardinal;
  end;

function mach_absolute_time: UInt64;
  cdecl external clib name 'mach_absolute_time';

function mach_continuous_time: UInt64;
  cdecl external clib name 'mach_continuous_time';

function mach_timebase_info(var TimebaseInfoData: TTimebaseInfoData): integer;
  cdecl external clib name 'mach_timebase_info';

function host_processor_info(host, flavor: cint; var proccount: cardinal;
  var info: pointer; var infocount: cardinal): cint;
  cdecl external clib name 'host_processor_info';

function mach_host_self: cint;
  cdecl external clib name 'mach_host_self';

function vm_deallocate(task: cint; add: pointer; size: PtrUInt): cint;
  cdecl external clib name 'vm_deallocate';

function mach_task_self: cint;
  cdecl external clib name 'mach_task_self';

var
  mach_timeinfo: TTimebaseInfoData;
  mach_timecoeff: double;

const
  PROCESSOR_CPU_LOAD_INFO = 2;

procedure machtimetonanosec(var Value: Int64); inline;
begin
  if not (fMachTimeNanoSec in _F1) then // very likely to be set in practice
    if mach_timeinfo.Denom = 1 then
      // integer resolution is enough
      Value := Value * mach_timeinfo.Numer
    else
      // use floating point to avoid potential overflow
      Value := round(Value * mach_timecoeff);
end;

procedure QueryPerformanceMicroSeconds(out Value: Int64);
begin
  Value := mach_absolute_time;
  machtimetonanosec(Value);
  Value := Value div NanoSecsPerMicroSec; // ns to us
end;

function GetTickCount64: Int64;
begin
  result := mach_absolute_time;
  machtimetonanosec(result);
  result := result div NanoSecsPerMilliSec; // ns to ms
end;

function GetTickSec: cardinal;
var
  v: Int64;
begin
  v := mach_absolute_time;
  machtimetonanosec(v);
  result := v div NanoSecsPerSec; // ns to s
end;

function GetUptimeSec: cardinal;
var
  v: Int64;
begin
  v := mach_continuous_time;
  machtimetonanosec(v);
  result := v div NanoSecsPerSec; // ns to s
end;

function UnixTimeUtc: TUnixTime;
var
  tz: TTimeVal;
begin
  fpgettimeofday(@tz, nil); // from libc
  result := tz.tv_sec;
end;

function UnixMSTimeUtc: TUnixMSTime;
var
  tz: TTimeVal;
begin
  fpgettimeofday(@tz, nil);
  result := (Int64(tz.tv_sec) * MilliSecsPerSec) +
            tz.tv_usec div MicroSecsPerMilliSec; // in milliseconds
end;

procedure GetSystemTime(out result: TSystemTime);
var
  tz: TTimeVal;
begin
  fpgettimeofday(@tz, nil);
  EpochToSystemTime(tz.tv_sec, result);
  result.MilliSecond := tz.tv_usec div MicroSecsPerMilliSec;
end;

procedure GetLocalTime(out result: TSystemTime);
var
  tz: TTimeVal;
begin
  fpgettimeofday(@tz, nil);
  EpochToSystemTime(EpochToLocal(tz.tv_sec), result);
  result.MilliSecond := tz.tv_usec div MicroSecsPerMilliSec;
end;

{$else}


{$ifdef OSBSD}

const
  {$ifdef OSFREEBSD}
  // see https://github.com/freebsd/freebsd/blob/master/sys/sys/time.h
  CLOCK_REALTIME  = 0;
  CLOCK_MONOTONIC = 4;
  CLOCK_BOOTTIME  = 5;
  CLOCK_REALTIME_COARSE  = 10; // named CLOCK_REALTIME_FAST in FreeBSD 8.1+
  CLOCK_MONOTONIC_COARSE = 12;
  {$else}
  // see https://github.com/openbsd/src/blob/master/sys/sys/_time.h#L63
  CLOCK_REALTIME  = 0;
  CLOCK_MONOTONIC = 3;
  CLOCK_BOOTTIME  = 6;
  CLOCK_REALTIME_COARSE  = CLOCK_REALTIME; // no FAST/COARSE version
  CLOCK_MONOTONIC_COARSE = CLOCK_MONOTONIC;
  {$endif OSFREEBSD}

// most BSD systems have VDSO-like implementation via co-evolution of the kernel
// and C runtime - https://www.freebsd.org/status/report-2021-10-2021-12/vdso/

function clock_gettime(clk_id: cardinal; tp: ptimespec): integer;
  cdecl external clib name 'clock_gettime';

function clock_getres(clk_id: cardinal; tp: ptimespec): integer;
  cdecl external clib name 'clock_getres';

{$else}

const
  CLOCK_REALTIME         = 0;
  CLOCK_MONOTONIC        = 1;
  CLOCK_REALTIME_COARSE  = 5; // see http://lwn.net/Articles/347811
  CLOCK_MONOTONIC_COARSE = 6;
  CLOCK_BOOTTIME         = 7; // includes asleep time (2.6.39+)

// libc's clock_gettime function uses vDSO (avoid syscall) while FPC by default
// is compiled without FPC_USE_LIBC defined and do a syscall each time
//   GetTickCount64 fpc    2 494 563 op/sec
//   GetTickCount64 libc 119 919 893 op/sec
function clock_gettime(clk_id: clockid_t; tp: ptimespec): cint;
  cdecl external clib name 'clock_gettime'; // LIBC_SUFFIX fails on CentOS 7

function gettimeofday(tp: ptimeval; tzp: ptimezone): cint;
  cdecl external clib name 'gettimeofday'
    {$ifndef UNICODE} + LIBC_SUFFIX {$endif}; // FPC internal error 2015092701

{$endif OSBSD}

var
  // contains CLOCK_REALTIME_COARSE since kernel 2.6.32
  CLOCK_REALTIME_FAST: integer = CLOCK_REALTIME;

  // contains CLOCK_MONOTONIC_COARSE since kernel 2.6.32
  CLOCK_MONOTONIC_FAST: integer = CLOCK_MONOTONIC;

  // contains CLOCK_MONOTONIC_RAW since kernel 2.6.28
  // - so that QueryPerformanceMicroSeconds() is not subject to NTP adjustments
  CLOCK_MONOTONIC_HIRES: integer = CLOCK_MONOTONIC;

  // contains CLOCK_BOOTTIME since kernel 2.6.39
  CLOCK_UPTIME: integer = CLOCK_MONOTONIC;

function UnixMSTimeUtc: TUnixMSTime;
var
  r: TTimeSpec;
begin
  clock_gettime(CLOCK_REALTIME_FAST, @r); // likely = CLOCK_REALTIME_COARSE
  // convert from nanoseconds into milliseconds
  result := QWord(PtrUInt(r.tv_nsec) div PtrUInt(NanoSecsPerMilliSec)) +
            QWord(r.tv_sec) * MilliSecsPerSec;
end;

function UnixTimeUtc: TUnixTime;
var
  r: TTimeSpec;
begin
  clock_gettime(CLOCK_REALTIME_FAST, @r);
  result := r.tv_sec;
end;

procedure QueryPerformanceMicroSeconds(out Value: Int64);
var
  r : TTimeSpec;
begin
  clock_gettime(CLOCK_MONOTONIC_HIRES, @r);
  // convert from nanoseconds into microseconds
  Value := QWord(PtrUInt(r.tv_nsec) div PtrUInt(NanoSecsPerMicroSec)) +
           QWord(r.tv_sec) * MicroSecsPerSec;
end;

procedure GetSystemTime(out result: TSystemTime);
var
  r: TTimeSpec;
begin
  // faster than fpgettimeofday() which makes a syscall and don't use vDSO
  clock_gettime(CLOCK_REALTIME_FAST, @r);
  EpochToSystemTime(r.tv_sec, result);
  result.MilliSecond := PtrUInt(r.tv_nsec) div PtrUInt(NanoSecsPerMilliSec);
end;

// c_timezone: longint external 'c' name 'timezone'; is broken and returns 0

procedure GetLocalTime(out result: TSystemTime);
var
  r: TTimeSpec;
begin
  // faster than fpgettimeofday() which makes a syscall and don't use vDSO
  clock_gettime(CLOCK_REALTIME_FAST, @r);
  EpochToSystemTime(EpochToLocal(r.tv_sec), result);
  result.MilliSecond := PtrUInt(r.tv_nsec) div PtrUInt(NanoSecsPerMilliSec);
end;

function GetTickCount64: Int64;
var
  tp: TTimeSpec;
begin
  clock_gettime(CLOCK_MONOTONIC_FAST, @tp); // likely = CLOCK_MONOTONIC_COARSE
  // convert from nanoseconds into milliseconds
  result := QWord(PtrUInt(tp.tv_nsec) div PtrUInt(NanoSecsPerMilliSec)) +
            QWord(tp.tv_sec) * MilliSecsPerSec;
end;

function GetTickSec: cardinal;
var
  tp: TTimeSpec;
begin
  clock_gettime(CLOCK_MONOTONIC_FAST, @tp); // likely = CLOCK_MONOTONIC_COARSE
  result := tp.tv_sec; // no division needed
end;

function GetUptimeSec: cardinal;
var
  tp: TTimeSpec;
begin
  tp.tv_sec := 0;
  clock_gettime(CLOCK_UPTIME, @tp);
  result := tp.tv_sec;
end;

{$endif OSDARWIN}

function SetSystemTime(utctime: TUnixTime): boolean;
var
  u: TTimeVal;
begin
  u.tv_sec := utctime;
  u.tv_usec := 0;
  result := fpsettimeofday(@u, nil) = 0;
end;

function UnixMSTimeUtcFast: TUnixMSTime;
begin
  result := UnixMSTimeUtc;
end;

procedure NowUtcToWindowsFileTime(var ft: TFileTime);
begin
  UnixMSTimeToFileTime(UnixMSTimeUtc, ft);
end;

{$undef HAS_PTHREADSETNAMENP}
{$undef HAS_PTHREADSETAFFINITY}

{$ifdef OSPTHREADSLIB}
var
  {$ifdef OSLINUX}
  // pthread_setname_np for Linux https://stackoverflow.com/a/7989973/458259
  {$define HAS_PTHREADSETNAMENP}
  pthread_setname_np: function(thread: pointer; name: PAnsiChar): integer; cdecl;
  // pthread_setaffinity_np has been tested on Linux only
  {$define HAS_PTHREADSETAFFINITY}
  pthread_setaffinity_np: function(thread: pointer;
    cpusetsize: SizeUInt; cpuset: pointer): integer; cdecl;
  {$endif OSLINUX}
  pthread_cancel: function(thread: pointer): integer; cdecl;
  pthread_mutex_init: function(mutex, attr: pointer): integer; cdecl;
  pthread_mutex_destroy: function(mutex: pointer): integer; cdecl;
{$endif OSPTHREADSLIB}

{$ifdef OSPTHREADSSTATIC}
  // note: pthread_setname_np() has no consistent API across POSIX systems

{$ifdef OSDARWIN}
// we specify link to clib='c' as in rtl/darwin/pthread.inc
function pthread_cancel(thread: pointer): integer;
  cdecl; external clib name 'pthread_cancel';
function pthread_mutex_init(mutex, attr: pointer): integer;
  cdecl; external clib name 'pthread_mutex_init';
function pthread_mutex_destroy(mutex: pointer): integer;
  cdecl; external clib name 'pthread_mutex_destroy';
function pthread_mutex_lock(mutex: pointer): integer;
  cdecl; external clib name 'pthread_mutex_lock';
function pthread_mutex_trylock(mutex: pointer): integer;
  cdecl; external clib name 'pthread_mutex_trylock';
function pthread_mutex_unlock(mutex: pointer): integer;
  cdecl; external clib name 'pthread_mutex_unlock';
{$else}
// just "external" without clib='c' as in rtl/*bsd/pthread.inc
function pthread_cancel(thread: pointer): integer;           cdecl; external;
function pthread_mutex_init(mutex, attr: pointer): integer;  cdecl; external;
function pthread_mutex_destroy(mutex: pointer): integer;     cdecl; external;
function pthread_mutex_lock(mutex: pointer): integer;        cdecl; external;
function pthread_mutex_trylock(mutex: pointer): integer;     cdecl; external;
function pthread_mutex_unlock(mutex: pointer): integer;      cdecl; external;
{$endif OSDARWIN}
{$endif OSPTHREADSSTATIC}

{$ifdef FPCLINUX}

procedure _SetShell(var a, b: RawUtf8);
var
  pw: PPasswd; // from the pwd.pp unit
begin
  pw := fpgetpwuid(FpGetuid);
  if pw <> nil then
    a := pw^.pw_shell
  else if not GetSystemEnv('SHELL', a) then
    a := '/bin/sh'; // fallback
  b := a;
end;

function IsInitializedCriticalSection(var cs: TRTLCriticalSection): boolean;
begin
  result := cs.__m_kind <> 0;
end;

{$else}

procedure _SetShell(var a, b: RawUtf8);
begin
  if not GetSystemEnv('SHELL', a) then
    a := '/bin/sh';
  b := a;
end;

function IsInitializedCriticalSection(var cs: TRTLCriticalSection): boolean;
begin
  result := not IsZero(@cs, SizeOf(cs));
end;

{$endif FPCLINUX}

{$ifdef HAS_OSPTHREADS}
{$ifndef OSFUTEX}

// on Mac/BSD TOSLightLock uses pthreads_mutex - FPCLINUX is handled just above
{$define HAS_TOSLIGHTLOCK}

{ TOSLightLock }

procedure TOSLightLock.Init;
begin
  FillCharFast(self, SizeOf(self), 0); // may be bigger than pthread struct
  {$ifdef OSPTHREADSLIB}
  if not Assigned(pthread_mutex_init) then
    raise EOSException.Create('TOSLightLock.Init: no pthread_mutex_init')
    {$ifdef FPC} at get_caller_addr(get_frame), get_caller_frame(get_frame)
    {$else} at ReturnAddress {$endif}
  else // no recursive attribute -> fast mutex
  {$endif OSPTHREADSLIB}
    pthread_mutex_init(@fMutex, nil);
end;

procedure TOSLightLock.Done;
begin
  if IsInitializedCriticalSection(fMutex) then
    pthread_mutex_destroy(@fMutex);
end;

procedure TOSLightLock.Lock;
begin
  pthread_mutex_lock(@fMutex);
end;

function TOSLightLock.TryLock: boolean;
begin
  result := pthread_mutex_trylock(@fMutex) = 0;
end;

procedure TOSLightLock.UnLock;
begin
  pthread_mutex_unlock(@fMutex);
end;

{$endif OSFUTEX}
{$endif HAS_OSPTHREADS}

{$ifndef FPC}

// on Delphi POSIX, TOSLightLock calls pthread_mutex_*() with no recursive
// attribute: the TRTLCriticalSection fallback is a TMonitor, which is reentrant
{$define HAS_TOSLIGHTLOCK}

type
  PPosixMutex = ^pthread_mutex_t;

{ TOSLightLock }

procedure TOSLightLock.Init;
begin
  Assert(SizeOf(pthread_mutex_t) <= SizeOf(fMutex));
  FillCharFast(fMutex, SizeOf(fMutex), 0);
  pthread_mutex_init(PPosixMutex(@fMutex)^, nil); // no recursive attribute
end;

procedure TOSLightLock.Done;
begin
  if not IsZero(@fMutex, SizeOf(fMutex)) then
    pthread_mutex_destroy(PPosixMutex(@fMutex)^);
end;

procedure TOSLightLock.Lock;
begin
  pthread_mutex_lock(PPosixMutex(@fMutex)^);
end;

function TOSLightLock.TryLock: boolean;
begin
  result := pthread_mutex_trylock(PPosixMutex(@fMutex)^) = 0;
end;

procedure TOSLightLock.UnLock;
begin
  pthread_mutex_unlock(PPosixMutex(@fMutex)^);
end;

{$endif FPC}

procedure PosixSetThreadName(ThreadID: TThreadID; const Name: RawByteString);
var
  {%H-}trunc: TTemp16; // trunc to 16 non space chars (including #0)
  i, L, c4: integer;
begin
  if Name = '' then
    exit;
  L := 0; // trim unrelevant spaces and prefixes when filling the 16 chars
  i := 1;
  if Name[1] = 'T' then
  begin
    c4 := PCardinal(Name)^ and $dfdfdfdf;
    if (c4 = ord('T') + ord('S') shl 8 + ord('Q') shl 16 + ord('L') shl 24) or
       (c4 = ord('T') + ord('O') shl 8 + ord('R') shl 16 + ord('M') shl 24) then
      i := 5
    else
      i := 2;
  end;
  while i <= length(Name) do
  begin
    if Name[i] > ' ' then
    begin
      trunc[L] := Name[i];
      inc(L);
      if L = high(trunc) then
        break;
    end;
    inc(i);
  end;
  if L = 0 then
    exit;
  trunc[L] := #0;
  {$ifdef HAS_PTHREADSETNAMENP} // see https://stackoverflow.com/a/7989973
  {$ifdef OSPTHREADSLIB}
  if Assigned(pthread_setname_np) then
    try
      pthread_setname_np(pointer(ThreadID), @trunc[0]);
    except
      // ignore any exception (pthread confusion with its static version?)
      @pthread_setname_np := nil; // don't continue that way
    end;
  {$endif OSPTHREADSLIB}
  {$endif HAS_PTHREADSETNAMENP}
end;

procedure RawSetThreadName(ThreadID: TThreadID; const Name: RawUtf8);
begin
  if ThreadID <> MainThreadID then // don't change the main process name
    PosixSetThreadName(ThreadID, Name); // call pthread_setname_np()
end;

function RawKillThread(Thread: TThread): boolean;
begin
  result := false;
  {$ifdef OSPTHREADSLIB}
  if Assigned(pthread_cancel) then
    try
      result := pthread_cancel(pointer(Thread.ThreadID)) = 0;
    except
      // ignore any exception (pthread confusion with its static version?)
      @pthread_cancel := nil; // don't continue that way
    end;
  {$endif OSPTHREADSLIB}
  {$ifdef OSPTHREADSSTATIC}
  result := pthread_cancel(pointer(Thread.ThreadID)) = 0;
  {$endif OSPTHREADSSTATIC}
end;

procedure ResetCpuSet(out CpuSet: TCpuSet);
begin
  FillCharFast(CpuSet, SizeOf(CpuSet), 0);
end;

function SetThreadMaskAffinity(Thread: TThread; const Mask: TCpuSet): boolean;
begin
  result := false;
  {$ifdef HAS_PTHREADSETAFFINITY}
  {$ifdef OSPTHREADSLIB}
  if (Thread <> nil) and
     Assigned(pthread_setaffinity_np) then
    try
      result := pthread_setaffinity_np(
        pointer(Thread.ThreadID), SizeOf(Mask), @Mask) = 0;
    except
      // ignore any exception (pthread confusion with its static version?)
      @pthread_setaffinity_np := nil; // don't continue that way
    end;
  {$endif OSPTHREADSLIB}
  {$endif HAS_PTHREADSETAFFINITY}
end;

function GetMaskAffinity(out CpuSet: TCpuSet): boolean;
begin
  {$ifdef OSLINUXANDROID}
  {$ifdef FPC} // syscall returns the number of set bytes
  result := Do_SysCall(syscall_nr_sched_getaffinity, 0,
              SizeOf(CpuSet), PtrUInt(@CpuSet)) <> 0;
  {$else}
  result := sched_getaffinity(0, SizeOf(CpuSet), @CpuSet) = 0; // Delphi Linux
  {$endif FPC}
  {$else}
  result := false; // unsupported by now
  {$endif OSLINUXANDROID}
end;

{$ifndef NOEXCEPTIONINTERCEPT}

var
  // RaiseProc/RaiseExceptObjProc redirection in the main mormot.core.os.pas
  _RawLogException: TOnRawLogException;

{$ifdef FPC}
  // FPC: intercept via the RaiseProc global variable
  {$define WITH_RAISEPROC}
{$else}
  {$ifdef HASRAISEEXCEPTOBJPROC}
    // Delphi POSIX: intercept via the RaiseExceptObjProc global variable
    {$define WITH_RAISEEXCEPTOBJPROC}
  {$endif HASRAISEEXCEPTOBJPROC}
{$endif FPC}

{$endif NOEXCEPTIONINTERCEPT}

function FileDateToDateTime(const FileDate: TFileAge): TDateTime;
begin
  if FileDate <= 0 then
    result := 0
  else
    result := EpochToLocal(FileDate) / Int64(SecsPerDay) + Int64(UnixDelta);
end;

function FileAgeToDateTime(const FileName: TFileName): TDateTime;
begin
  // faster to use POSIX time than RTL FileDateToDateTime(FileAge())
  result := FileDateToDateTime(FileAgeToUnixTimeUtc(FileName)); // UTC to local
end;

function FileAgeToUnixTimeUtc(const FileName: TFileName; AllowDir: boolean): TUnixTime;
var
  st: TStat;
begin
  result := 0;
  if (FileName <> '') and
     (PosixStat(FileName, st) = 0) and
     (AllowDir or
      (not FpS_ISDIR(st.st_mode))) then
    result := st.st_mtime; // as TUnixTime seconds, with no local conversion
end;

function ValidHandle(Handle: THandle): boolean;
begin // FPC doc states THandle should be stated opaque
  // POSIX file descriptors are 32-bit C int even on 64-bit targets, and the
  // Delphi POSIX RTL returns INVALID_HANDLE_VALUE = DWORD(-1) = $ffffffff
  // within its 64-bit NativeUInt THandle, so PtrInt(Handle) would be >= 0
  result := integer(Handle) >= 0;
end; // 0=StdIn is a valid POSIX file descriptor

function FileHandleToUnixTimeUtc(F: THandle): TUnixTime;
var
  st: TStat;
begin
  result := 0;
  if ValidHandle(F) and
     (FpFStat(F, st) = 0) then
    result := st.st_mtime;
end;

function FileSetDateFromUnixUtc(const Dest: TFileName; Time: TUnixTime): boolean;
var
  t: TUtimBuf;
begin
  result := false;
  if (Dest = '') or
     (Time = 0) then
    exit;
  t.actime := Time;
  t.modtime := Time;
  result := PosixUtime(Dest, @t) = 0; // direct syscall
end;

function FileSetDateFrom(const Dest: TFileName; SourceHandle: THandle): boolean;
begin
  result := FileSetDateFromUnixUtc(Dest, FileHandleToUnixTimeUtc(SourceHandle));
end;

function FileSetDateFrom(const Dest, Source: TFileName): boolean;
begin
  result := FileSetDateFromUnixUtc(Dest, FileAgeToUnixTimeUtc(Source));
end;

function FileSetDateFromWindowsTime(const Dest: TFileName;
  WinTime: integer): boolean;
var
  dt: TDateTime;
begin
  dt := WindowsFileTimeToDateTime(WinTime);
  result := (Dest <> '') and
            (dt <> 0) and
            (FileSetDate(Dest, DateTimeToFileDate(dt)) = 0); // with LocalToEpoch()
end;

function SearchRecToWindowsTime(const F: TSearchRec): integer;
begin
  result := DateTimeToWindowsFileTime(FileDateToDateTime(F.{%H-}Time));
end;

function SearchRecToDateTime(const F: TSearchRec): TDateTime;
begin
  result := FileDateToDateTime(F.{%H-}Time);
end;

function SearchRecToUnixTimeUtc(const F: TSearchRec): TUnixTime;
begin
  result := F.{%H-}Time; // raw POSIX FileDate is already in UTC seconds
end;

function FileAgeToWindowsTime(F: THandle): integer;
begin
  result := DateTimeToWindowsFileTime(FileDateToDateTime(FileHandleToUnixTimeUtc(F)));
end;

function FileIsWritable(const FileName: TFileName): boolean;
begin
  result := (FileName <> '') and
            (PosixAccess(FileName, W_OK) = 0);
  { access() does not answer the "can I read/write/execute this file?" question
    - it answers a slightly different question: "(assuming I'm a setuid binary)
    can the user who invoked me read/write/execute this file?" (man access) }
end;

function DeleteFile(const aFileName: TFileName): boolean;
begin
  result := (aFileName <> '') and
            (PosixUnlink(aFileName) >= 0);
end;

function RenameFile(const aOld, aNew: TFileName): boolean;
begin
  result := (aOld <> '') and
            (aNew <> '') and
            (PosixRename(aOld, aNew) >= 0);
end;

function ReplaceFile(const aOld, aNew: TFileName): boolean;
begin
  result := (aOld <> '') and
            (aNew <> '') and
            (PosixRename(aOld, aNew) >= 0);
end;

function RemoveDir(const aDirName: TFileName): boolean;
begin
  result := (aDirName <> '') and
            (PosixRmdir(aDirName) >= 0);
end;

procedure FileSetHidden(const FileName: TFileName; ReadOnly: boolean);
var
  mode: cint;
begin
  if FileName = '' then
    exit;
  if ReadOnly then
    mode := S_IRUSR
  else
    mode := S_IRUSR or S_IWUSR;
  PosixChmod(FileName, mode);
end;

procedure FileSetSticky(const FileName: TFileName);
begin
  PosixChmod(FileName, S_IRUSR or S_IWUSR or S_IRGRP or S_IROTH or S_ISVTX);
end;

function FileSize(const FileName: TFileName): Int64;
var
  st: TStat;
begin
  if (FileName = '') or
     (PosixStat(FileName, st) <> 0) or
     FpS_ISDIR(st.st_mode) then
    result := 0
  else
    result := st.st_size;
end;

function FileExists(const FileName: TFileName; FollowLink, CheckAsDir: boolean): boolean;
var
  st: TStat;
begin
  result := (FileName <> '') and
            (PosixStat(FileName, st, FollowLink) = 0) and
            (FpS_ISDIR(st.st_mode) = CheckAsDir);
end;

function SetCurrentDir(const NewDir: TFileName): boolean;
begin
  result := (NewDir <> '') and
            (PosixChdir(NewDir) = 0);
end;

function FileCreate(const aFileName: TFileName; aMode, aRights: integer): THandle;
begin
  if aFileName = '' then
    result := INVALID_HANDLE_VALUE
  else if (aMode = 0) and
          (aRights = 0) then
    result := sysutils.FileCreate(aFileName) // direct call of the FPC RTL
  else
  begin
    if aRights = 0 then // use 644 / '-rw-r-r--' default POSIX file attributes
      aRights := S_IRUSR or S_IWUSR or S_IRGRP or S_IROTH;
    result := sysutils.FileCreate(aFileName, aMode, aRights);
  end;
end;

procedure StatTimeMS(const st: TStat; out time: TUnixMSTime); inline;
begin // no local conversion needed
  time := QWord(st.st_mtime) * MilliSecsPerSec +
          QWord(st. {$ifdef POSIXDELPHI} st_mtimensec {$else}
            {$ifdef OSLINUXANDROID} st_mtime_nsec {$else} st_mtimensec
            {$endif} {$endif}) div NanoSecsPerMilliSec;
end;

function StatFileAttr(const fn: TFileName; const st: TStat): integer;
var
  p: PCharIntArray;
begin
  result := faArchive; // as LinuxToWinAttr() in fpcsrc/rtl/unix/sysutils.pp
  p := PCharIntArray(fn);
  if p <> nil then
    p := @p[GetLastDelim(fn)]; // extract file name with no memory allocation
  if FpS_ISDIR(st.st_mode) then
  begin
    result := result or faDirectory;
    if (p <> nil) and
       (p[0] = ord('.')) and
       (p[1] <> 0) and
       (PTwoCharsInt(@p[1])^ <> ord('.')) then
      result := result or faHidden{%H-}; // '.' and '..' are not hidden
  end
  else if (p <> nil) and
          (p[0] = ord('.')) then
    result := result or faHidden{%H-}; // e.g. '.htdigest'
  if (st.st_mode and S_IWUSR) = 0 then
    result := result or faReadOnly;
  if fpS_ISSOCK(st.st_mode) or
     fpS_ISBLK(st.st_mode) or
     fpS_ISCHR(st.st_mode) or
     fpS_ISFIFO(st.st_mode) Then
    result := result or faSystemFile;
  if fpS_ISLNK(st.st_mode) then
    result := result or faSymbolicLink;
end;

function FileInfoByName(const FileName: TFileName; out FileSize: Int64;
  out FileTimestampUtc: TUnixMSTime; FileAttr: PInteger): boolean;
var
  st: TStat;
begin
  result := (FileName <> '') and
            (PosixStat(FileName, st) = 0);
  if not result then
    exit;
  if FpS_ISDIR(st.st_mode) then
    FileSize := -1
  else
    FileSize := st.st_size;
  StatTimeMS(st, FileTimestampUtc);
  if FileAttr <> nil then
    FileAttr^ := StatFileAttr(FileName, st);
end;

function FileSize(F: THandle): Int64;
var
  st: TStat;
begin
  if fpFstat(F, st) <> 0 then
    result := 0
  else
    result := st.st_size;
end;

function FileSeek64(Handle: THandle; const Offset: Int64; Origin: cardinal): Int64;
begin
  result := FPLSeek(Handle, Offset, Origin);
end;

function FileInfoByHandle(aFileHandle: THandle; FileId, FileSize: PInt64;
  LastWriteAccess, FileCreateDateTime: PUnixMSTime; FileAttr: PCardinal): boolean;
var
  mtime, atime, ctime: TUnixMSTime;
  lp: TStat;
  r: integer;
begin
  r := FpFStat(aFileHandle, lp);
  result := r >= 0;
  if not result then
    exit;
  if FileId <> nil then
    {$ifdef OSANDROID}
    {$ifdef DELPHIPOSIX}
    FileId^ := lp.__st_ino; // as named by the Delphi Android64 RTL
    {$else}
    FileId^ := lp.st_ino;
    {$endif DELPHIPOSIX}
    {$else}
    FileId^ := lp.st_ino;
    {$endif OSANDROID}
  if FileSize <> nil then
    FileSize^ := lp.st_size;
  if (LastWriteAccess = nil) and
     (FileCreateDateTime = nil) then
    exit;
  StatTimeMS(lp, mtime);
  if LastWriteAccess <> nil then
    LastWriteAccess^ := mtime;
  if FileAttr <> nil then
    FileAttr^ := StatFileAttr('', lp);
  if FileCreateDateTime = nil then
    exit;
  // some FS don't populate all fields, so we use what we actually got
  {$ifdef OSOPENBSD}
  if (lp.st_birthtime <> 0) and
     (lp.st_birthtime < lp.st_ctime) then
    lp.st_ctime := lp.st_birthtime;
  {$endif OSOPENBSD}
  // ignore nanoseconds/Milliseconds for FileCreateDateTime
  ctime := TUnixMSTime(lp.st_ctime) * MilliSecsPerSec;
  atime := TUnixMSTime(lp.st_atime) * MilliSecsPerSec;
  if mtime <> 0 then
    if (ctime = 0) or
       (ctime > mtime) then
      ctime := mtime;
  if atime <> 0 then
    if (ctime = 0) or
       (ctime > atime) then
      ctime := atime;
  FileCreateDateTime^ := ctime;
end;

function PosixFileSetMode(const FileName: TFileName;
  Mode: cardinal): boolean;
begin
  result := (FileName <> '') and
            (PosixChmod(FileName, mode_t(Mode)) = 0);
end;

function PosixProcessGroupExists(GroupID: integer): boolean;
begin
  result := false;
  if GroupID > 1 then
    result := (fpkill(-GroupID, 0) = 0) or
              (fpgeterrno <> ESysESRCH);
end;

function FileIsExecutable(const FileName: TFileName): boolean;
var
  st: TStat;
begin
  result := (FileName <> '') and
            (PosixStat(FileName, st) = 0) and
            (st.st_mode and (S_IXUSR or S_IXGRP or S_IXOTH) <> 0) and
            not FpS_ISDIR(st.st_mode);
end;

function FileIsSymLink(const FileName: TFileName): boolean;
var
  st: TStat;
begin
  result := (FileName <> '') and
            (PosixStat(FileName, st) = 0) and
            fpS_ISLNK(st.st_mode) and
            not FpS_ISDIR(st.st_mode);
end;

var
  PosixProgramInfo: dl_info; // set at startup about the main exec/library

function GetExecutableBase(aAddress: pointer): PtrUInt;
var
  dlinfo: dl_info;
begin
  if aAddress = nil then
    exit(PtrUInt(PosixProgramInfo.dli_fbase));
  FillCharFast(dlinfo, sizeof(dlinfo), 0);
  if dladdr(aAddress, @dlinfo) = 0 then
    result := 0
  else
    result := PtrUInt(dlinfo.dli_fbase);
end;

procedure GetDlInfoName(var dlinfo: dl_info; var result: TFileName);
begin
  if dlinfo.dli_fname = nil then
    result := ''
  else
    {$ifdef UNICODE}
    result := string(dlinfo.dli_fname); // use RTL from PAnsiChar to TFileName
    {$else}
    FastSetString(RawUtf8(result), dlinfo.dli_fname, StrLen(dlinfo.dli_fname));
    {$endif UNICODE}
end;

function GetExecutableName(aAddress: pointer; aBase: PPtrUInt;
  aSymbol: PPUtf8Char): TFileName;
var
  dlinfo: dl_info;
begin
  FillCharFast(dlinfo, sizeof(dlinfo), 0);
  if dladdr(aAddress, @dlinfo) = 0 then
    result := ''
  else if dlinfo.dli_fbase = PosixProgramInfo.dli_fbase then
    // main exec/library may return e.g. './mormot2tests'
    result := Executable.InstanceFileName // this value was expanded at startup
  else
    // expected to be absolute for libraries loaded via our LibraryOpen()
    GetDlInfoName(dlinfo, result);
  if aBase <> nil then
    aBase^ := PtrUInt(dlinfo.dli_fbase);
  if aSymbol <> nil then
    aSymbol^ := pointer(dlinfo.dli_sname);
end;

function IsCurrentExecutable(aAddress: pointer): boolean;
begin
  result := (GetExecutableBase(aAddress) = PtrUInt(PosixProgramInfo.dli_fbase));
end;

function CopyFile(const Source, Target: TFileName; FailIfExists: boolean): boolean;
var
  src, dst: THandleStream;
  copied: Int64;
begin
  result := false;
  if FileExists(Target) then
    if FailIfExists then
      exit
    else
      DeleteFile(Target);
  src := FileStreamSequentialRead(Source);
  if src <> nil then
  try
    try
      dst := TFileStreamEx.Create(Target, fmCreate);
      try
        copied := StreamCopyUntilEnd(src, dst); // faster than dst.CopyFrom()
        result := copied = src.Size; // paranoid check
      finally
        dst.Free;
      end;
      if result then
        FileSetDateFrom(Target, src.Handle)
      else
        DeleteFile(Target);
    finally
      src.Free;
    end;
  except
    result := false;
    DeleteFile(Target); // remove any partial file
  end;
end;

function FileSymLink(const SymLink, Target: TFileName): boolean;
begin
  result := (SymLink <> '') and
            FileExists(Target) and
            (PosixSymlink(Target, SymLink) = 0);
end;

function WaitReadPending(fd, timeout: integer): integer;
var
  p: TPollFD; // select() limits process to 1024 sockets in POSIX -> use poll()
  // https://moythreads.com/wordpress/2009/12/22/select-system-call-limitation
begin
  p.fd := fd;
  p.events := POLLIN or POLLPRI;
  p.revents := 0;
  result := FpPoll(@p, 1, timeout);
  if result > 0 then
    if p.revents and (POLLIN or POLLPRI) <> 0 then
      result := 1   // something is available
    else
      result := -1  // HUP/ERR/NVAL: not readable console input
  else if (result < 0) and
          (fpgeterrno = ESysEINTR) then
    result := 0;    // interrupted by a signal: nothing pending yet
end;

procedure ConsoleErrorWrite(const text: RawUtf8);
begin
  FileWriteAll(StdErrorHandle, pointer(Text), length(Text)); // assume UTF-8
end;

function FileOpenSequentialRead(const FileName: TFileName): integer;
begin
  // SysUtils.FileOpen = fpOpen + fpFlock
  repeat
    result := PosixOpen(FileName, O_RDONLY); // no fpFlock() call
  until (result >= 0) or
        (fpgeterrno <> ESysEINTR); // see FPC FileOpen()
end;

function FileIsReadable(const aFileName: TFileName): boolean;
var
  fd: integer;
begin
  fd := FileOpenSequentialRead(aFileName); // no fpFlock() call
  result := ValidHandle(fd);
  if result then
    FileClose(fd);
end;

procedure SetEndOfFile(F: THandle);
var
  res: cint;
begin
  repeat
    res := fpftruncate(F, FPLseek(F, 0, SEEK_CUR));
  until (res <> -1) or
        (fpgeterrno <> ESysEINTR);
end;

procedure FlushFileBuffers(F: THandle);
begin
  FpFsync(F);
end;

function GetLastError: integer;
begin
  result := fpgeterrno;
end;

procedure SetLastError(error: integer);
begin
  fpseterrno(error);
end;

function GetSystemError(error: integer): TSystemError;
begin
  case error of
    0:
      result := seSuccess;
    ESysEPERM:
      result := sePermissionDenied;
    ESysEBUSY:
      result := seBusy;
    ESysENOENT:
      result := seFileNotFound;
    ESysEIO:
      result := seIOError;
    ESysENXIO,
    ESysENODEV:
      result := seNoSuchDevice;
    ESysEACCES:
      result := seAccessDenied;
    ESysEBADF:
      result := seInvalidHandle;
    ESysEAGAIN,
    ESysEINTR:
      result := seInterrupted;
    ESysENOMEM:
      result := seOutOfMemory;
    ESysEEXIST:
      result := seAlreadyExists;
    ESysENOTDIR:
      result := seNotADirectory;
    ESysEISDIR:
      result := seIsADirectory;
    ESysEINVAL:
      result := seInvalidParameter;
    ESysENFILE,
    ESysEMFILE:
      result := seTooManyOpenFiles;
    ESysENOSPC:
      result := seDiskFull;
    ESysEPIPE:
      result := seBrokenPipe;
    ESysENAMETOOLONG:
      result := seNameTooLong;
    ESysENOTEMPTY:
      result := seDirectoryNotEmpty;
    ESysENOSYS:
      result := seNotSupported;
    else
      result := seOther;
  end;
end;

const
  _OSERR: array[TSystemError] of byte = (
    0, ESysEINVAL, ESysENOENT, ESysEEXIST, ESysEACCES, ESysENXIO, ESysENOMEM,
    ESysEBADF, ESysEPERM, ESysEBUSY, ESysEIO, ESysENOTEMPTY, ESysENAMETOOLONG,
    ESysENOTDIR, ESysEISDIR, ESysEMFILE, ESysENOSPC, ESysEPIPE, ESysEINTR,
    ESysENOSYS, 0);

procedure GetErrorShortVar(error: integer; var dest: ShortString);
begin
  OsErrorShortVar(error, dest, {noint=}true); // known 'E###' on Linux + BSD
  if dest[0] = #0 then
  {$ifdef FPC}
    dest := StrError(error) // FPC RTL returns its plain text as ShortString
  else
  begin
    AppendShortTwoCharsSafe(ord(' ') + ord('(') shl 8, dest);
    AppendShort(StrError(error), dest); // e.g. 'ECHILD (No child processes)'
    AppendShortCharSafe(')', dest);
  end;
  {$else}
    dest := 'Unknown error';
  {$endif FPC}
end;

function TMemoryMap.DoMap(aCustomOffset: Int64): boolean;
begin
  if aCustomOffset <> 0 then
    if (aCustomOffset and (SystemInfo.dwPageSize - 1)) <> 0 then
      raise EOSException.CreateFmt(
        'DoMap(aCustomOffset=%d) incompatible with dwPageSize=%d',
        [aCustomOffset, SystemInfo.dwPageSize]);
  fBuf := fpmmap(nil, fBufSize, PROT_READ, MAP_SHARED, fFile, aCustomOffset);
  if fBuf = MAP_FAILED then
  begin
    fBuf := nil;
    result := false;
  end
  else
    result := true;
end;

procedure TMemoryMap.DoUnMap;
begin
  if (fBuf <> nil) and
     (fBufSize > 0) and
     (fFile <> 0) then
    fpmunmap(fBuf, fBufSize);
end;

// we tried sched_yield() on Linux, but since we spin for a while before calling
// SwitchToThread, it made more syscalls for no wallclock benefit: nanosleep(10us)
// seems a better solution, and also prevents pathological spinning if the
// scheduler policy actually is not adapted to this usage
{ $define OSLINUX_SCHEDYIELD}     // force sched_yield syscall on Linux

{$ifdef OSLINUX_SCHEDYIELD}
procedure SwitchToThread;
begin
  // called more often than nanosleep, with no actual benefit
  Do_SysCall(syscall_nr_sched_yield); // properly defined in syscall.pp
end;
{$else}
procedure SwitchToThread;
var
  t: TTimeSpec;
begin
  // note: nanosleep() may flood the kernel with timer/scheduling events under
  // repeated calls - but here we spin-and-pause between calls so it is fine
  t.tv_sec := 0;
  t.tv_nsec := 1000; // 1us seems fair enough in respect to OS timers resolution
  fpnanosleep(@t, nil);
  // benchmarks show consistent 50us minimal for tiny requests, so 1us default
  // could prevent the kernel to jitter with too small intervals like 10ns
end;
{$endif OSLINUX_SCHEDYIELD}

procedure SleepHiRes(ms: cardinal);
var
  timeout: TTimespec;
  s: cardinal;
begin
  timeout.tv_sec := 0;
  if ms = 0 then
    // handle SleepHiRes(0) special case
    if SleepHiRes0Yield then
    begin
      // reported as unreliable by Alan on most POSIX, and despitable by Linus
      // - from our testing, it gives worse performance than fpnanosleep()
      // when waiting for some event (but may be sometimes used for spinning)
      ThreadSwitch; // FPC/Delphi RTL redirects to pthread_yield()
      exit;
    end
    else
      timeout.tv_nsec := 10000 // 10us is around timer resolution on modern HW
  else if ms < 1000 then
    timeout.tv_nsec := ms * NanoSecsPerMilliSec
  else
  begin
    s := ms div MilliSecsPerSec;
    timeout.tv_sec := s;
    timeout.tv_nsec := (ms - s * MilliSecsPerSec) * NanoSecsPerMilliSec;
  end;
  fpnanosleep(@timeout, nil)
  // no retry loop on ESysEINTR (as with regular RTL's Sleep)
end;

{$ifdef FPCLINUX} // Linux futex(2) has no dedicated libc wrapper
const
  // missing definitions from uapi\linux\futex.h
  FUTEX_WAIT         = 0;
  FUTEX_WAKE         = 1;
  FUTEX_PRIVATE_FLAG = 128; // since Linux 2.6.22 (Jul 2007)
  FUTEX_WAIT_PRIVATE = FUTEX_WAIT or FUTEX_PRIVATE_FLAG;
  FUTEX_WAKE_PRIVATE = FUTEX_WAKE or FUTEX_PRIVATE_FLAG;

{$ifdef FPC} // no syscall API possible on Delphi
procedure _futex(Value: pointer; op, val: cardinal; ts: PTimeSpec); inline;
begin
  Do_SysCall(syscall_nr_futex, PtrUInt(Value), op, val, PtrUInt(ts), 0, 0);
end;
{$endif FPC}

procedure _OsWakeOnValue(Value: PCardinal);
begin
  _futex(Value, FUTEX_WAKE_PRIVATE, 1, nil);
end;

procedure _OsWakeAllOnValue(Value: PCardinal);
begin
  _futex(Value, FUTEX_WAKE_PRIVATE, MaxInt, nil);
end;

procedure _OsWaitOnValue(Value: PCardinal; Expected, TimeoutMS: cardinal);
var
  s: cardinal;
  ts: TTimeSpec;
begin
  if TimeoutMS = INFINITE then
  begin
    _futex(Value, FUTEX_WAIT_PRIVATE, Expected, nil);
    exit;
  end;
  s := TimeoutMS div MilliSecsPerSec;
  ts.tv_sec := s;
  ts.tv_nsec := (TimeoutMS - s * MilliSecsPerSec) * NanoSecsPerMilliSec;
  _futex(Value, FUTEX_WAIT_PRIVATE, Expected, @ts);
end;
{$endif FPCLINUX}

function RtlWaitFor(state: pointer; timeout: cardinal; notified: boolean): boolean;
var
  start, stop, microsecs: Int64; // rough heuristic if timed out or signaled
begin
  if timeout = INFINITE then
  begin
    RTLEventWaitFor(state);
    exit(true); // INFINITE only returns on signal
  end;
  QueryPerformanceMicroSeconds(start);
  RTLEventWaitFor(state, timeout); // FPC RTL procedure has no signal
  if timeout = 0 then
    exit(notified); // internal flag is all what we got here
  QueryPerformanceMicroSeconds(stop);
  microsecs := Int64(timeout) * MicroSecsPerMilliSec;
  if timeout <= 10 then
    if timeout <= 2 then
      dec(microsecs, 100)
    else
      dec(microsecs, 200)
  else
    dec(microsecs, 500);
  result := (stop - start) < microsecs;
end;

{$undef HASEVENTFD}
{$undef HASGETRANDOM}
// eventfd + getrandom syscalls validated on FPC Linux i386, x86_64 and aarch64
{$ifdef FPCLINUX}
  {$ifdef CPUX64}
    {$define HASEVENTFD}
    {$define HASGETRANDOM}
  {$endif CPUX64}
  {$ifdef CPUX86}
    {$define HASEVENTFD}
    {$define HASGETRANDOM}
  {$endif CPUX86}
  {$ifdef CPUAARCH64}
    {$define HASEVENTFD} 
    {$define HASGETRANDOM}
  {$endif CPUAARCH64}
{$endif FPCLINUX}

procedure InitializeCriticalSection(var cs : TRTLCriticalSection);
begin
  InitCriticalSection(cs);
end;

procedure DeleteCriticalSection(var cs : TRTLCriticalSection);
begin
  DoneCriticalSection(cs);
end;

function GetCurrentProcessId: TThreadIDInt;
begin
  result := FpGetpid;
end;

{$ifdef FPC}
function GetFileOpenLimit(hard: boolean): integer;
var
  limit: TRLIMIT;
begin
  if fpgetrlimit(RLIMIT_NOFILE, @limit) = 0 then
    if hard then
      result := limit.rlim_max
    else
      result := limit.rlim_cur
  else
    result := -1;
end;

function SetFileOpenLimit(max: integer; hard: boolean): integer;
var
  limit: TRLIMIT;
begin
  result := -1;
  if fpgetrlimit(RLIMIT_NOFILE, @limit) <> 0 then
    exit;
  if (hard and
      (integer(limit.rlim_max) = max)) or
     (not hard and
      (integer(limit.rlim_cur) = max)) then
    exit(max); // already to the expected value
  if hard then
    limit.rlim_max := max
  else
    limit.rlim_cur := max;
  if fpsetrlimit(RLIMIT_NOFILE, @limit) = 0 then
    result := GetFileOpenLimit(hard);
end;
{$else}
function GetFileOpenLimit(hard: boolean): integer;
begin
  result := -1; // RLIMIT API is not published in Delphi POSIX
end;

function SetFileOpenLimit(max: integer; hard: boolean): integer;
begin
  result := -1;
end;
{$endif FPC}

{$ifdef OSLINUXANDROID}
// https://www.cyberciti.biz/tips/tell-what-filesystems-linux-kernel-can-handle.html

var
  _ProcFileSystems: TRawUtf8DynArray; // from /proc/filesystems without "nodev"

function IsProcFileSystem(const typ: RawUtf8): boolean; inline;
begin
  result := FindNonVoidRawUtf8(pointer(_ProcFileSystems),
    pointer(typ), length(typ), length(_ProcFileSystems)) >= 0;
end;

function LoadProcFileSystems: boolean;
var
  fs, s: RawUtf8;
  p: PUtf8Char;
begin
  include(_F0, fProcFileSystemsTested);
  result := false;
  fs := StringFromFileNoSize('/proc/filesystems');
  p := pointer(fs);
  if p = nil then
    exit;
  repeat
    while p^ = ' ' do
      inc(p);
    s := _GetNextSpaced(PAnsiChar(p));
    if (s <> '') and
       (s <> 'nodev') and
       (s <> 'squashfs') and
       (s <> 'nullfs') then
      _addutf8(_ProcFileSystems, s);
    p := GotoNextLineSmall(p);
  until p^ = #0;
  if _ProcFileSystems = nil then
    exit;
  // add some FS which may be marked as nodev but could be considered as "real"
  _addutf8(_ProcFileSystems, 'zfs');
  _addutf8(_ProcFileSystems, 'cifs');
  _addutf8(_ProcFileSystems, 'drvfs');
  result := true;
end;

{$else}

function PosixUid: cardinal;
begin
  result := FpGetuid;
end;

function PosixGid: cardinal;
begin
  result := FpGetgid;
end;

{$endif OSLINUXANDROID}

{$ifdef OSLINUX} { the systemd, eventfd or getrandom APIs are Linux-specific }

const
  SD_NAMES: array[0..5] of PAnsiChar = (
    'sd_listen_fds',
    'sd_is_socket_unix',
    'sd_journal_print',
    'sd_journal_sendv',
    'sd_notify',
    'sd_watchdog_enabled');

  // eventfd2 syscall exists since Kernel 2.6.27, getrandom since Kernel 3.17
  {$ifdef CPUX64}
  syscall_nr_eventfd2  = 290;
  syscall_nr_getrandom = 318;
  {$endif CPUX64}
  {$ifdef CPUX86}
  syscall_nr_eventfd2  = 328;
  syscall_nr_getrandom = 355;
  {$endif CPUX86}
  // other archs (like aarch64) are properly defined - see https://syscall.sh


{ TSystemD }

procedure TSystemD.DoLoad;
var
  p: PPointer;
  i, j: PtrInt;
begin
  OSSafe.Lock;
  try
    if tested then
      exit;
    systemd := LibraryOpen(LIBSYSTEMD_PATH);
    if systemd <> 0 then
    begin
      p := @@listen_fds;
      for i := 0 to high(SD_NAMES) do
      begin
        p^ := LibraryResolve(systemd, SD_NAMES[i]);
        if p^ = nil then
        begin
          p := @@listen_fds; // missing entry: reset all other API functions
          for j := 0 to i do
          begin
            p^ := nil;
            inc(p);
          end;
          break;
        end;
        inc(p);
      end;
    end;
    tested := true;
  finally
    OSSafe.UnLock;
  end;
end;

function TSystemD.IsAvailable: boolean;
begin
  if not tested then
    DoLoad;
  result := Assigned(listen_fds);
end;

const
  _MESSAGE: TTemp8 = 'MESSAGE=';

function TSystemD.Send(priority: integer; msg: PUtf8Char; len: PtrInt): boolean;
var
  v: array[0..1] of TIoVec;
  v0: TShort16;
  tmp: array[0 .. MAX_SYSLOG + 8] of AnsiChar;
begin
  result := false;
  if (len < 2) or
     (len > MAX_SYSLOG) or
     not IsAvailable then
    exit;
  // prepare and send the information to the journal
  if priority > 7 then
    priority := 7;
  v0 := 'PRIORITY=#';
  v0[10] := AnsiChar(priority + ord('0'));
  v[0].iov_base := @v0[1];
  v[0].iov_len := ord(v0[0]);
  PInt64(@tmp)^ := PInt64(@_MESSAGE)^;
  MoveFast(msg^, tmp[8], len);
  v[1].iov_base := @tmp;
  v[1].iov_len := len + 8;
  result := sd.journal_sendv(v[0], 2) = 0;
  // if systemd-journald is not running (the socket is not present), sendv()
  // does nothing, and returns 0 = success
end;

function TSystemD.ProcessIsStartedBySystemd: boolean;
begin
  result := IsAvailable and
            // parent PID = 1 e.g. under Docker or when started by init.d
            (fpgetppid() = 1) and
            // INVOCATION_ID is set e.g. on Ubuntu 20.04
            (GetSystemEnv('INVOCATION_ID', 13) <> nil);
end;

procedure TSystemD.Done;
begin
  if systemd <> 0 then
  begin
    LibraryClose(systemd);
    systemd := 0;
  end;
end;

{$ifdef HASGETRANDOM} // validated on Linux i386, x86_64 and aarch64
const
  PR_SET_NAME = 15; // see prctl.h

function LinuxSetProcessName(const NewName: RawUtf8): boolean;
var
  L: PtrInt;
  {%H-}trunc: TTemp16; // truncate to 16 chars (including #0)
begin
  L := MinPtrInt(15, length(NewName));
  MoveFast(NewName[1], trunc[0], L);
  trunc[L] := #0; // ending #0
  result := (KernelRevision >= $020609) and // since Kernel 2.6.9
            (do_syscall(syscall_nr_prctl, PR_SET_NAME, TSysParam(@trunc)) = 0);
end;

function LinuxGetRandom(buf: pointer; len: PtrInt): boolean;
var
  n: PtrInt;
begin
  result := false;
  if fLinuxGetRandomFailed in _F0 then // KernelRevision checked at startup
    exit;
  n := do_syscall(syscall_nr_getrandom, TSysParam(buf), len, 0);
  if n = len then
  begin
    if len >= SizeOf(SystemEntropy.LiveFeed) then
      crcblock(@SystemEntropy.LiveFeed, buf); // quickly shuffle live state
    result := true; // "man getrandom" states to read up to 256 bytes per call
  end
  else if (n < 0) and
          (fpgeterrno = ESysENOSYS) then
    include(_F0, fLinuxGetRandomFailed); // won't retry on missing syscall
end;
{$else}
function LinuxSetProcessName(const NewName: RawUtf8): boolean;
begin
  result := false;
end;

function LinuxGetRandom(buf: pointer; len: PtrInt): boolean;
begin
  result := false;
end;
{$endif HASGETRANDOM}

{$endif OSLINUX}

{$ifdef OSLINUXANDROID}

{$ifdef HASEVENTFD} // validated on Linux i386, x86_64 and aarch64
const
  EFD_SEMAPHORE = $00000001;
  EFD_NONBLOCK  = O_NONBLOCK;
  EFD_CLOEXEC   = O_CLOEXEC;

function LinuxEventFD(nonblocking, semaphore: boolean): integer;
var
  f: cardinal;
begin
  if not (fLinuxEventFdFailed in _F0) then // KernelRevision checked at startup
  begin
    f := 0;
    if nonblocking then
      f := EFD_NONBLOCK;
    if semaphore then
      f := f or EFD_SEMAPHORE;
    result := do_syscall(syscall_nr_eventfd2, 0, f);
    if ValidHandle(result) then
      exit;
    include(_F0, fLinuxEventFdFailed); // don't retry next time
  end;
  result := 0;
end;

function LinuxEventFDRead(fd: integer): Int64;
var
  res: Int64; // need a local variable on i386
begin
  { - If EFD_SEMAPHORE was not specified - e.g. as used by TSynEvent - and the
    eventfd counter has a nonzero value, then a read(2) returns 8 bytes
    containing that value, and the counter's value is reset to zero
    - If EFD_SEMAPHORE was specified and the eventfd counter has a nonzero value,
    then a read returns 8 bytes containing the value 1, and the counter's value
    is decremented by 1 }
  res := 0;
  if do_syscall(syscall_nr_read, fd, TSysParam(@res), SizeOf(res)) = SizeOf(res) then
    result := res
  else
    result := -1;
end;

procedure LinuxEventFDWrite(fd: integer; count: QWord);
begin
  if count <> 0 then
    do_syscall(syscall_nr_write, fd, TSysParam(@count), SizeOf(count));
end;

function LinuxEventFDWait(fd: integer; ms: integer): boolean;
begin
  result := WaitReadPending(fd, ms) > 0; // call FpPoll()
end;
{$else}
function LinuxEventFD(nonblocking, semaphore: boolean): integer;
begin
  result := 0; // non implemented (not validated by our tests) on this arch
end;

function LinuxEventFDRead(fd: integer): Int64;
begin
  result := -1;
end;

procedure LinuxEventFDWrite(fd: integer; count: QWord);
begin
  if fd > 0 then
    FpWrite(fd, @count, SizeOf(count)); // minimal implementation
end;

function LinuxEventFDWait(fd: integer; ms: integer): boolean;
begin
  result := false;
end;
{$endif HASEVENTFD}

{$endif OSLINUXANDROID}


// we bypass crt.pp since this unit cancels the SIGINT signal

var
  ConsoleCriticalSection: TOSLock; // too early to use TOSLightLock
  TextAttr: integer = -1; // always change the color at startup

procedure TestOnceDebuggerTty; forward;

function StdOutIsTTY: boolean;
begin
  if not (fIsDebuggerTested in _F0) then
    TestOnceDebuggerTty;
  result := (fStdOutHasColors in _F0);
end;

const
  TERM_DEFAULT: TShort7 = #27'[0m';
  TERM_CMD:     TShort7 = #27'[0;3#m';
  TERM_CTRL: PUtf8Char = '04261537';

procedure TextColorCmd(Color: TConsoleColor; var s: TShort7);
begin
  s[0] := #0;
  if (ord(Color) = TextAttr) or
     not StdOutIsTTY then
    exit;
  TextAttr := ord(Color);
  if Color = ccLightGray then // handle ccLightGray = ccDefault
  begin
    PInt64(@s)^ := PInt64(@TERM_DEFAULT)^;
    exit;
  end;
  PInt64(@s)^ := PInt64(@TERM_CMD)^;
  if ord(Color) >= 8 then
    s[3] := '1';
  s[6] := TERM_CTRL[(ord(Color) and 7)];
end;

procedure TextColor(Color: TConsoleColor);
var
  c: TShort7;
begin
  TextColorCmd(Color, c);
  if c[0] = #0 then
    exit;
  ConsoleCriticalSection.Lock;
  FileWrite(StdOut, c[1], ord(c[0])); // single syscall
  ConsoleCriticalSection.UnLock;
end;

procedure TextBackground(Color: TConsoleColor);
begin
  // not implemented yet - but not much needed either
end;

procedure ConsoleWriteBuf(Text: PUtf8Char; Len: PtrInt; Color: TConsoleColor;
  NoLineFeed, NoColor: boolean);
var
  c: TShort7;
  tmp: TSynTempAdder; // no heap allocation up to 4KB of output
begin
  NoColor := NoColor or (not StdOutIsTTY);
  if NoColor and
     NoLineFeed then
    tmp.Store.buf := nil // no memory allocation needed
  else
  begin
    tmp.Init;
    if not NoColor then
    begin
      TextColorCmd(Color, c);
      tmp.AddShort(c);
    end;
    tmp.Add(Text, Len);
    if not NoLineFeed then
      tmp.AddDirect(#10);
    if not NoColor then
    begin
      TextColorCmd(ccDefault, c);
      tmp.AddShort(c);
    end;
    Text := tmp.Buffer;
    Len := tmp.Size;
  end;
  // display whole line in a single syscall, and within our global lock
  ConsoleCriticalSection.Lock;
  FileWriteAll(StdOut, Text, Len); // UTF-8 console
  ConsoleCriticalSection.UnLock;
  tmp.Store.Done;
end;

procedure WaitForDaemonTermination;
begin
  if SynDaemonTerminated = 0 then
    {$ifdef FPC} // SynDaemonTerminated is a function on Delphi POSIX
    if Assigned(OsWaitOnValue) then
      OsWaitOnValue(@SynDaemonTerminated, 0, 1000) // e.g. from Linux futex
    else
    {$endif FPC}
      SleepHiRes(1000);
end;

procedure ConsoleWaitForEnterKey(doCheckSynchronize: boolean);
var
  c: AnsiChar;
  res: integer;
begin
  if GetCurrentThreadID = MainThreadID then
    SynDaemonIntercept // intercept ^C and SIGQUIT - do nothing if already set
  else
    doCheckSynchronize := false;
  while SynDaemonTerminated = 0 do
  begin
    if doCheckSynchronize then
    begin
      CheckSynchronize(1000);
      if WaitReadPending(StdInputHandle, 0) <= 0 then
        continue;
    end
    else
    begin
      res := WaitReadPending(StdInputHandle, 10000);
      if res < 0 then // HUP/ERR/NVAL -> wait to avoid 100% cpu burn
        WaitForDaemonTermination;
      if res <= 0 then
        continue;
    end;
    while SynDaemonTerminated = 0 do
    begin
      c := #0;
      res := FpRead(StdInputHandle, @c, 1);
      if res <> 1 then
      begin // EOF/error e.g. under systemd /dev/null -> always wait
        if not doCheckSynchronize then
          WaitForDaemonTermination;
        break;
      end;
      if c in [#10, #13] then
        exit; // [Enter] key pressed
    end;
  end;
end;

function ConsoleStdInputLen: integer;
var
  n: integer; // safer with an explicit local variable
begin
  if fpioctl(StdInputHandle, FIONREAD, @n) < 0 then
    result := 0
  else
    result := n;
end;

function Utf8ToConsole(const S: RawUtf8): RawByteString;
begin
  result := S; // expect a UTF-8 console under Linux/BSD
end;


{$ifdef FPCUSEVERSIONINFO} // FPC 3.0+ if enabled in .inc / project options
function TFileVersion.RetrieveInformationFromFileName: boolean;
var
  v: TVersionInfo;
  i, j: integer;
  key, value: string;
begin
  result := false;
  if fFileName = '' then
    exit;
  v := TVersionInfo.Create;
  try
    try
      // extract information - v.Load() may raise EResNotFound
      if fFileName <> Executable.ProgramFileName then
        v.Load(fFileName)
      else
        v.Load(HInstance); // load info for currently running program
      result := v.FixedInfo.FileVersion[0] <> 0;
      // set extracted version numbers
      SetVersion(v.FixedInfo.FileVersion[0],
                 v.FixedInfo.FileVersion[1],
                 v.FixedInfo.FileVersion[2],
                 v.FixedInfo.FileVersion[3]);
      // detect translation
      if v.VarFileInfo.Count > 0 then
        with v.VarFileInfo.Items[0] do
          LanguageInfo := _fmt('%.4x%.4x', [language, codepage]);
      if LanguageInfo = '' then
      begin
        // take first language
        i := 0;
        if v.StringFileInfo.Count > 0 then
          LanguageInfo := v.StringFileInfo.Items[0].Name
      end
      else
      begin
        // look for language index
        i := v.StringFileInfo.Count - 1;
        while (i >= 0) and
              (CompareText(v.StringFileInfo.Items[i].Name, LanguageInfo) <> 0) do
          dec(i);
        if i < 0 then
        begin
          i := 0; // revert to first translation
          LanguageInfo := v.StringFileInfo.Items[i].Name;
        end;
      end;
      with v.StringFileInfo.Items[i] do
        for j := 0 to Count - 1 do
        begin
          key := Keys[j];
          value := Trim(ValuesByIndex[j]);
          if key = 'CompanyName' then
            CompanyName := value
          else if key = 'FileDescription' then
            FileDescription := value
          else if key = 'FileVersion' then
            FileVersion := value
          else if key = 'InternalName' then
            InternalName := value
          else if key = 'LegalCopyright' then
            LegalCopyright := value
          else if key = 'OriginalFilename' then
            OriginalFilename := value
          else if key = 'ProductName' then
            ProductName := value
          else if key = 'ProductVersion' then
            ProductVersion := value
          else if key = 'Comments' then
            Comments := value;
        end;
    except
      // trap EResNotFound exception from v.Load()
    end;
  finally
    v.Free;
  end;
end;
{$else}
function TFileVersion.RetrieveInformationFromFileName: boolean;
begin
  result := ((Major or Minor) = 0) and   // no need to ask it twice
            RetrieveNumbersFromResource; // only for the current exe anyway
end;
{$endif FPCUSEVERSIONINFO}

function _GetSystemEnv: PPUtf8Char;
var
  b, p: PUtf8Char;
  n: PtrInt;
begin
  result := pointer(envp);
  if result = nil then
    exit;
  n := 0; // pre-compute the number of entries
  while result^ <> nil do
  begin
    if result^^ <> '=' then
      inc(n);
    inc(result);
  end;
  if n = 0 then
    exit;
  SetLength(_SystemEnvNames, n);
  SetLength(_SystemEnvValues, n);
  result := pointer(envp);
  n := 0;
  repeat
    p := result^;
    if p^ <> '=' then
    begin
      p := PosChar0(p, '=');
      FastSetString(_SystemEnvNames[n], result^, p);
      if p^ <> #0 then
        inc(p); // ignore '='
      b := p;
      inc(p, StrLen(p));
      FastSetString(_SystemEnvValues[n], b, p);
      inc(n);
    end;
    inc(result);
  until result^ = nil;
end;

function setenv(name, value: PUtf8Char; replace: integer): integer;
  cdecl external clib name 'setenv';
function unsetenv(name: PUtf8Char): integer;
  cdecl external clib name 'unsetenv';

function _SetSystemEnv(const name, value: RawUtf8): boolean;
var
  v: pointer;
begin
  v := pointer(value);
  if v = nil then
    v := @NULCHAR;
  result := setenv(pointer(name), v, {replace=}1) = 0;
end;

function _UnsetSystemEnv(const name: RawUtf8): boolean;
begin
  result := unsetenv(pointer(name)) = 0;
end;

procedure GetUserHost(out User, Host: RawUtf8);
begin
  Host := SystemInfo.uts.nodename;
  if Host = '' then
    GetSystemEnv('HOSTNAME', Host);
  if not GetSystemEnv('LOGNAME', User) then // POSIX
    GetSystemEnv('USER', User);
end;

function GetEnvFolder(name: PUtf8Char; var folder: TFileName;
  writable: boolean): boolean;
var
  res: RawUtf8; // for Delphi POSIX where TFileName = UnicodeString
begin
  if GetSystemEnv(name, res) then
  begin
    folder := string(res);
    if writable and
       not FileIsWritable(folder) then
      folder := ''
    else
      folder := IncludeTrailingPathDelimiter(folder);
  end;
  result := folder <> '';
end;

function IsExpandedPath(const FileName: TFileName): boolean;
begin
  result := (FileName = '') or
            ((FileName[1] = '/') and
             (Pos('..', FileName) = 0)); // seems already expanded
end;

procedure _ComputeSystemPath(kind: TSystemPath; var result: TFileName);
begin
  result := ''; // "out result" param is not enough for FPC
  case kind of
    spLog:
         // try '/var/log/<exename>'
      if not WritableFolder('/var/log/', TFileName(Executable.ProgramName), result) and
         // try '<exepath>/log'
         not WritableFolder(Executable.ProgramFilePath, 'log', result) then
        // fallback to '$TMP/<exename>-log' - spUserData/$HOME is no option
        result := EnsureDirectoryExists(format('%s%s-log',
          [GetSystemPath(spTemp), Executable.ProgramName]));
    // warning: $HOME is reported wrong with sudo for spUserData/spUserDocuments
    spUserData:
         // try $XDG_CACHE_HOME
      if not GetEnvFolder('XDG_CACHE_HOME', result, {writable=}true) and
         // try '$HOME/.cache'
         not WritableFolder(GetSystemPath(spUserDocuments), '.cache', result) then
        // fallback to '$TMP/<user>'
        WritableFolder(GetSystemPath(spTemp), TFileName(Executable.User), result);
    spTemp:
      begin
        // try $TMPDIR (POSIX standard) and $TMP and $TEMP
        if GetEnvFolder('TMPDIR', result, {writable=}true) or
           GetEnvFolder('TMP',    result, {writable=}true) or
           GetEnvFolder('TEMP',   result, {writable=}true) then
          exit;
        // try /tmp
        result := '/tmp/';
        if not FileIsWritable(result) then
          // fallback to /var/tmp
          result := '/var/tmp/';
      end;
    spUserDownloads: // try '$HOME/Downloads'
       if not WritableFolder(GetSystemPath(spUserDocuments), 'Downloads', result) then
         result := GetSystemPath(spUserDocuments);
  else
    // POSIX requires a value for the $HOME environment variable
    GetEnvFolder('HOME', result, {writable=}false);
  end;
end;

const
  // on POSIX, we store the SMBIOS data in a local cache for non-root users
  SMB_CACHE = '/var/tmp/.synopse.smb';
  SMB_FLAGS = $010003ff; // assume 3.0 SMB is good enough
  // local storage of fallback UUID
  UUID_CACHE = '/var/tmp/.synopse.uid';
  // note: /var/tmp is cleaned up by systemd after 30 days so we set S_ISVTX
  //   see https://systemd.io/TEMPORARY_DIRECTORIES

{$ifdef CPUINTEL}
const
  // potential location of the SMBIOS buffer pointers within a 64KB fixed frame
  SMB_START  = $000f0000;
  SMB_STOP   = $00100000;

function GetSmbEfiMem: RawByteString; forward; // Linux/BSD dedicated versions
function SearchSmbios(const mem: RawByteString; var info: TRawSmbiosInfo): PtrUInt;
  forward; // implemented later in mormot.core.os.pas

function GetRawSmbiosFromMem(var info: TRawSmbiosInfo): boolean;
var
  mem: RawByteString;
  addr: PtrUInt;
  {$ifdef OSLINUX}
  fromsysfs: boolean;
  {$endif OSLINUX}
begin
  result := false;
  {$ifdef OSLINUX}
  // on Linux, first try from sysfs tables
  fromsysfs := false;
  mem := StringFromFileNoSize('/sys/firmware/dmi/tables/smbios_entry_point');
  if mem <> '' then
    fromsysfs := true
  else
  {$endif OSLINUX}
    // then try to read system EFI entries
    mem := GetSmbEfiMem;
  if mem = '' then
    // last fallback to raw memory reading (won't work on modern/EFI systems)
    mem := ReadSystemMemory(SMB_START, SMB_STOP - SMB_START);
  if mem = '' then
    exit;
  addr := SearchSmbios(mem, info);
  if addr = 0 then
    exit;
  {$ifdef OSLINUX}
  if fromsysfs then
    info.data := StringFromFileNoSize('/sys/firmware/dmi/tables/DMI')
  else
  {$endif OSLINUX}
    info.data := ReadSystemMemory(addr, info.Length);
  result := info.data <> '';
end;
{$endif CPUINTEL}

function _GetRawSmbios(var info: TRawSmbiosInfo): boolean;
begin
  {$ifdef CPUINTEL}
  result := GetRawSmbiosFromMem(info);
  if result then
    exit;
  {$else} // do not mess with low-level RAM buffer scanning on ARM/AARCH64
  result := false; // untested and reported as clearly faulty on some platforms
  {$endif CPUINTEL}
  PCardinal(@info)^ := SMB_FLAGS; // mark as retrieved from cache
  info.Data := StringFromFile(SMB_CACHE); // cache is better than PosixInject
  if info.Data <> '' then
    try
     CompressSynLZ(info.Data, {compress=}false);
    except
      info.Data := ''; // tampered file
    end;
  if info.Data = '' then
    if Assigned(PosixInject.GetSmbiosData) then
    begin
      info.Data := PosixInject.GetSmbiosData; // e.g. from mormot.core.os.mac
      if info.Data <> '' then
        PCardinal(@info)^ := SMB_FLAGS - 1; // mark retrieved from PosixInject
    end;
  if info.Data = '' then
    exit;
  info.Length := length(info.Data);
  result := true;
end;

procedure PosixInjectSmbiosInfo(var info: TSmbiosBasicInfos);
var
  i: TSmbiosBasicInfo;
begin
  if Assigned(PosixInject.GetSmbios) then // e.g. from mormot.core.os.mac
    for i := succ(low(i)) to high(i) do
      if info[i] = '' then
        info[i] := PosixInject.GetSmbios(i);
end;

procedure _AfterDecodeSmbios(var info: TRawSmbiosInfo);
var
  s: RawByteString;
begin
  // complete information e.g. from mormot.core.os.mac
  if Assigned(PosixInject.GetSmbios) then
    PosixInjectSmbiosInfo(_Smbios);
  // check if require persistence after some HW changes
  if (PCardinal(@info)^ = SMB_FLAGS) or
     (CompressSynLZGetHash32(StringFromFile(SMB_CACHE)) = Hash32(info.Data)) then
    exit;
  // cache raw SMBIOS data for non-root users
  s := info.Data;
  CompressSynLZ(s, true); // SynLZ + Hash32 to avoid tampered file
  FileFromString(s, SMB_CACHE);
  FileSetSticky(SMB_CACHE);
  DeleteFile(UUID_CACHE); // this file is now superfluous and maybe inconsistent
end;

function SeemsRealPointer(p: pointer): boolean;
begin
  // let the GPF happen silently in the kernel (validated on Linux only)
  result := (PtrUInt(p) > 65535) and
            (fpaccess(p, F_OK) <> 0) and
            (fpgeterrno <> ESysEFAULT);
end;

const
  DT_UNKNOWN  = 0; // need to call fpstat() if this is returned (depends on FS)
  DT_FIFO     = 1;
  DT_CHR      = 2;
  DT_DIR      = 4;
  DT_BLK      = 6;
  DT_REG      = 8;
  DT_LNK      = 10;
  DT_SOCK     = 12;
  DT_WHT      = 14;

function PosixFileNames(const Folder: TFileName; Recursive: boolean;
  OnFile: TOnPosixFileName; OnFileOpaque: pointer;
  ExcludesDir, IncludeHiddenFiles, IncludeFolders: boolean): TRawUtf8DynArray;
var
  n: PtrInt;
  root: TFileName;

  procedure DoFolder(const subpath: TFileName);
  var
    dir: pDir;
    ent: pDirent;
    entlen, subcount, i: integer;
    addedpath: TFileName;
    fn: PByteArray; // is a temp RawUtf8
    sub: TRawUtf8DynArray;

    procedure MakeFileName(const path: TFileName);
    var
      plen: PtrInt;
      {$ifdef UNICODE}
      tmp: TSynTempBuffer; // sub-optimal: may use RawUtf8 everywhere
      {$endif UNICODE}
    begin
      if path <> '' then // fn := path + d_name
      begin
        {$ifdef UNICODE}
        Unicode_ToUtf8(pointer(path), tmp, length(path));
        plen := tmp.len;
        fn := FastNewString(plen + entlen, CP_UTF8);
        MoveFast(tmp.buf^, fn^, plen); // fn := path
        tmp.Done;
        {$else}
        plen := length(path);
        fn := FastNewString(plen + entlen, CP_UTF8);
        MoveFast(pointer(path)^, fn^, plen); // TFileName is UTF-8 on FPC POSIX
        {$endif UNICODE}
        MoveFast(ent^.d_name, fn[plen], entlen);
      end
      else
      begin
        fn := FastNewString(entlen, CP_UTF8);
        MoveFast(ent^.d_name, fn^, entlen); // fn := d_name
      end;
    end;

  begin
    // read all the file or directory names of this folder
    subcount := 0;
    addedpath := root + subpath;
    dir := PosixOpendir(addedpath); // faster than FindFirst()
    if dir = nil then
      exit;
    if ExcludesDir then
      addedpath := subpath;
    repeat
      ent := FpReaddir(dir^); // FPC RTL use getdents64 syscall on Linux+BSD :)
      if ent = nil then
        break;
      // handle this entry type
      entlen := StrLen(@ent^.d_name);
      case ent^.d_type of
        DT_UNKNOWN, // assume modern FS over BSD or Linux Kernel >= 2.6.4
        DT_LNK,     // symbolic link
        DT_REG:     // regular file
          if Assigned(OnFile) and
             not OnFile(OnFileOpaque, @ent^.d_name, entlen) then
            continue // e.g. no MatchAnyP()
          else if (not IncludeHiddenFiles) and
                  (AnsiChar(ent^.d_name[0]) = '.') then
            continue;
        DT_DIR:     // directory
          begin
            if (AnsiChar(ent^.d_name[0]) = '.') and
               ((not IncludeHiddenFiles) or
                (AnsiChar(ent^.d_name[1]) = #0) or
                (PWord(@ent^.d_name[1])^ = ord('.'))) then
              continue; // ignore hidden or '.' or '..' folders
            if Recursive then
            begin
              MakeFileName(subpath);
              with PStrRec(PAnsiChar(fn) - _STRRECSIZE)^ do
              begin
                fn[length] := ord('/'); // full nested path/ in sub[]
                inc(length); // FastNewString() ends with four #0
              end;
              if subcount = length(sub) then
                SetLength(sub, NextGrow(subcount));
              pointer(sub[subcount]) := fn;
              inc(subcount);
            end;
            if not IncludeFolders then
              continue;
            if Assigned(OnFile) and
               not OnFile(OnFileOpaque, @ent^.d_name, entlen) then
              continue; // simulate a FindFirst(mask) as in FindFilesRtl()
          end;
      else
        continue; // not a real file (e.g. sysproc or blockdev)
      end;
      if n = 0 then // generous initial result capacity
        SetLength(result, 128)
      else if n = length(result) then
        SetLength(result, NextGrow(n));
      MakeFileName(addedpath);
      pointer(result[n]) := fn;
      inc(n);
    until false;
    FpClosedir(dir^);
    // now process the sub-folders recursively outside of FpOpendir/FpCLoseDir
    for i := 0 to subcount - 1 do
      DoFolder(TFileName(sub[i]));
  end;

begin
  result := nil;
  n := 0;
  root := IncludeTrailingPathDelimiter(Folder);
  DoFolder('');
  if n <> 0 then
    DynArrayFakeLength(result, n);
end;

{$ifdef FPC}
var
  argv0len: PtrInt;

function PosixSetProcessName(const Name: RawUtf8): boolean;
begin
  result := false;
  if (Name = '') or
     not IsAnsiCompatible(Name) then
    exit;
  if argv0len = 0 then
    argv0len := StrLen(argv[0]); // retrieve once to keep the max possible size
  {$ifdef FPCLINUX} // untested (probably unsafe?) on Android
  if LinuxSetProcessName(Name) then // first try with the prctl syscall
    result := true
  else
  {$endif FPCLINUX}
  try
    MoveFast(pointer(Name)^, argv[0]^, MinPtrInt(argv0len, length(Name)) + 1);
    result := true;
  except
    result := false; // catch any GPF
  end;
end;
{$else}
function PosixSetProcessName(const Name: RawUtf8): boolean;
begin
  result := false;
end;
{$endif FPC}

{$ifdef OSBSDDARWIN}

procedure OsErrorShortVar(Code: cardinal; var Dest: ShortString; NoInt: boolean);
begin
  BsdErrorShortVar(Code, Dest, NoInt);
end;

function IsValidPid(pid: cardinal): boolean;
begin
  result := pid <> 0;
end;

function EnumAllProcesses: TCardinalDynArray;
begin
  result := nil;
  // not implemented yet on BSD/Darwin
  // - fpsysctl with CTL_KERN + KERN_PROC + KERN_PROC_ALL is highly OS dependent
  // and headers are over-complicated so almost impossible to safely use in FPC:
  // https://github.com/apple-opensource/xnu/blob/master/bsd/sys/sysctl.h#L975
  // https://stackoverflow.com/a/6945542/458259
  // - kvm_openfiles / kvm_getprocs may be a good option:
  // https://kaashif.co.uk/2015/06/18/how-to-get-a-list-of-processes-on-openbsd-in-c
end;

function EnumProcessName(PID: cardinal): RawUtf8;
begin
  FastAssignNew(result); // not implemented yet on BSD/Darwin
  // use fpsysctl with CTL_KERN + KERN_PROC + KERN_PROC_PID
  //  https://man.openbsd.org/sysctl.2#KERN_PROC_PID
  // another trouble is that the name is likely to be truncated to 16 chars
  // because it is defined p_comm[MAXCOMLEN + 1] in the very complex headers
end;

function _IsDebuggerPresent: boolean;
begin
  // rough detection for FPC on BSD (not yet working because of EnumProcessName)
  result := PosEx('lazarus', LowerU(EnumProcessName(FpGetppid))) <> 0;
end;

procedure __Fill256FromOs(out e: THash256Rec);
begin
  // no FillSystemRandom() to avoid endless recursive calls in XorEntropy()
  {$ifdef OSDARWIN} // OSX has no clock_gettime() API but nanosec functions
  e.d0 := mach_absolute_time;
  e.d2 := mach_continuous_time;
  {$else}
  clock_gettime(CLOCK_REALTIME_FAST, @e.l);  // fast libc call
  if SizeOf(e.h) >= SizeOf(TTimeSpec) then   // paranoid compile-time check
    clock_gettime(CLOCK_MONOTONIC_FAST, @e.h);
  {$endif OSDARWIN}
  crcblocks(@e, @SystemEntropy, SizeOf(e) div SizeOf(TBlock128)); // obfuscate
end;

function GetParentProcess(PID: cardinal): cardinal;
begin
  if PID = 0 then
    result := FpGetppid // we have a system call for the currrent process :)
  else
    result := 0; // not implemented yet on BSD/Darwin
end;

function bsdsysctl(node, id: cint; dest: pointer; len: PtrInt): PtrInt; overload;
var
  mib: array[0..1] of cint;
  s: PtrInt; // safer with an explicit psize_t transient variable
begin
  mib[0] := node;
  mib[1] := id;
  s := len;
  if fpsysctl(pointer(@mib), 2, dest, @s, nil, 0) <> 0 then
    s := 0;
  result := s;
end;

{$ifndef OPENBSD} // no sysctlbyname() on OpenBSD :(
function bsdsysctl(name: PAnsiChar; dest: pointer; len: PtrInt): PtrInt; overload;
var
  s: PtrInt; // safer with an explicit variable
begin
  s := len;
  if FPsysctlbyname(name, dest, @s, nil, 0) <> 0 then
    s := 0;
  result := s;
end;

function fpsysctlbynameint(name: PAnsiChar): QWord;
var
  q: QWord;
begin
  q := 0;
  bsdsysctl(name, @q, SizeOf(q));
  result := q;
end;

function fpsysctlbynamestr(name: PAnsiChar; var temp: ShortString): PUtf8Char;
begin
  FillCharFast(temp, high(temp) + 1, 0); // ShortString as 0-terminated buffer
  if (bsdsysctl(name, @temp, high(temp) + 1) <> 0) and
     (temp[0] <> #0) then
    result := @temp
  else
    result := nil;
end;
{$endif OPENBSD}

function fpsysctlhwint(hwid: cint): QWord;
begin
  result := 0;
  bsdsysctl(CTL_HW, hwid, @result, SizeOf(result));
end;

function fpsysctlhwstr(hwid: cint; var temp: ShortString): PUtf8Char;
begin
  FillCharFast(temp, high(temp) + 1, 0); // ShortString as 0-terminated buffer
  if (bsdsysctl(CTL_HW, hwid, @temp, SizeOf(temp)) <> 0) and
     (temp[0] <> #0) then
    result := @temp
  else
    result := nil;
end;

type
  TLoadAvg = array[0..2] of double;

function getloadavg(var loadavg: TLoadAvg; nelem: integer): integer;
  cdecl external clib name 'getloadavg';

function RetrieveLoadAvg: TShort23;
var
  avg: TLoadAvg;
begin
  result[0] := #0;
  if getloadavg(avg, 3) <> 3 then
    exit;
  AppendShort(TwoDigits(avg[0]), result);
  AppendShortChar(' ', @result);
  AppendShort(TwoDigits(avg[1]), result);
  AppendShortChar(' ', @result);
  AppendShort(TwoDigits(avg[2]), result);
end; // we didn't use AppendShortCurr64() because of expected rounding

function GetMemoryInfo(out info: TMemoryInfo; withalloc: boolean): boolean;
begin
  FillCharFast(info, SizeOf(info), 0);
  info.memtotal := SystemMemorySize; // retrieved at startup
  info.memfree := info.memtotal - fpsysctlhwint(HW_USERMEM);
  result := info.memtotal <> 0;// avoid div per 0 exception
  if result then
    info.percent := ((info.memtotal - info.memfree) * 100) div info.memtotal;
end;

type
  // emulate sysinfo() Linux syscall on BSD/Mac for RetrieveSysInfoText()
  TSysInfo = packed record
    uptime: cardinal;                    // Seconds since boot
    loads: array[0 .. 2] of cardinal;    // 1, 5, and 15 minute load averages
    totalram: cardinal;                  // Total usable main memory size
    freeram: cardinal;                   // Available memory size
    bufferram: cardinal;                 // Memory used by buffers
    totalswap: cardinal;                 // Total swap space size
    freeswap: cardinal;                  // swap space still available
    mem_unit: cardinal;                  // Memory unit size in bytes
  end;
  PSysInfo = ^TSysInfo;

function _RetrieveSysInfo(var si: TSysInfo): boolean;
var
  avg: TLoadAvg;
  i: PtrInt;
begin
  FillCharFast(si, SizeOf(si), 0);
  si.uptime := GetUptimeSec;
  if getloadavg(avg, 3) = 3 then
    for i := 0 to 2 do
      si.loads[i] := Trunc(avg[i] * 65536.0);
  si.totalram := SystemMemorySize shr 12;
  si.freeram := (SystemMemorySize - fpsysctlhwint(HW_USERMEM)) shr 12;
  si.mem_unit := 1 shl 12; // 4096
  result := true; // bufferram and totalswap/freeswap are left with 0
end;

{$ifdef OSFREEBSD}

const
  KENV_GET = 0;
  KENV_SET = 1;

function kenv(action: integer; name, value: PAnsiChar; len: integer): integer;
  cdecl external clib name 'kenv';

function GetSmbEfiMem: RawByteString;
var
  tmp: TByteToAnsiChar;
  xaddr: PtrUInt;
begin
  FastAssignNew(result);
  if kenv(KENV_GET, 'hint.smbios.0.mem', @tmp, SizeOf(tmp)) < 0 then
    exit;
  xaddr := ParseHex0x(@tmp); // typical value is '0xf05b0'
  if xaddr <> 0 then
    result := ReadSystemMemory(xaddr, 1024); // 32 bytes is enough
end;

const
  _KNOWN: array[0..14] of record
    id: TSmbiosBasicInfo;
    fn: RawUtf8;
  end = (
    (id: sbiBiosVendor;        fn: 'bios.vendor'),
    (id: sbiBiosVersion;       fn: 'bios.version'),
    (id: sbiBiosDate;          fn: 'bios.reldate'),
    (id: sbiManufacturer;      fn: 'system.maker'),
    (id: sbiProductName;       fn: 'system.product'),
    (id: sbiVersion;           fn: 'system.version'),
    (id: sbiSerial;            fn: 'system.serial'),
    (id: sbiUuid;              fn: 'system.uuid'),
    (id: sbiSku;               fn: 'system.sku'),
    (id: sbiFamily;            fn: 'system.family'),
    (id: sbiBoardManufacturer; fn: 'planar.maker'),
    (id: sbiBoardProductName;  fn: 'planar.product'),
    (id: sbiBoardVersion;      fn: 'planar.version'),
    (id: sbiBoardSerial;       fn: 'planar.serial'),
    (id: sbiBoardAssetTag;     fn: 'planar.tag')
  );

procedure _DirectSmbiosInfo(out info: TSmbiosBasicInfos);
var
  i: PtrInt;
  tmp: TByteToAnsiChar;
begin
  for i := 0 to high(_KNOWN) do
    with _KNOWN[i] do
      if kenv(KENV_GET, PAnsiChar('smbios.' + fn), @tmp, SizeOf(tmp)) >= 0 then
        info[id] := TrimU(tmp);
end;

{$else}

// on MacOS, fallback to PosixInject wrappers from mormot.core.os.mac
// OpenBSD has no simple way to retrieve the SMBios information

function GetSmbEfiMem: RawByteString;
begin
  FastAssignNew(result);
end;

{$ifdef OSDARWIN}
function ReadSystemMemory(address, size: PtrUInt): RawByteString;
begin
  FastAssignNew(result);
end;
{$endif OSDARWIN}

procedure _DirectSmbiosInfo(out info: TSmbiosBasicInfos);
begin
 // info[sbiUuid] := fpsysctlbynamestr('kern.uuid', tmp); // <> SMBios value :(
end;

{$endif OSFREEBSD}

{$ifdef OSDARWIN}

type
  TMachCpuOne = packed record
    user, system, idle, nice: cardinal;
  end;
  TMachCpuInfo = record
    count, bytes: cardinal;
    cpu: pointer;
  end;

function GetMachCpuInfo(out nfo: TMachCpuInfo): boolean;
begin
  nfo.count := 0;
  nfo.bytes := 0;
  nfo.cpu := nil;
  result := (host_processor_info(mach_host_self, PROCESSOR_CPU_LOAD_INFO,
               nfo.count, nfo.cpu, nfo.bytes) = 0) and
            (nfo.count <> 0) and
            (nfo.bytes = nfo.count shl 2) and
            (nfo.cpu <> nil);
  nfo.bytes := nfo.bytes shl 2; // more convenient as bytes
end;

procedure FreeMachCpuInfo(var nfo: TMachCpuInfo);
begin
  vm_deallocate(mach_task_self, nfo.cpu, nfo.bytes);
end;

function RetrieveSystemTimes(out IdleTime, KernelTime, UserTime: Int64): boolean;
var
  cpus: TMachCpuInfo;
  cpu: ^TMachCpuOne;
begin
  result := false;
  IdleTime := 0;
  KernelTime := 0;
  UserTime := 0;
  if not GetMachCpuInfo(cpus) then
    exit;
  cpu := cpus.cpu; // and keep original pointer for FreeMachCpuInfo()
  repeat
    //writeln('U:', p[0],' S:', p[1],' I:', p[2],' count:', p[3]);
    inc(UserTime,   cpu.user + cpu.nice);
    inc(KernelTime, cpu.system);
    inc(IdleTime,   cpu.idle);
    inc(cpu);
    dec(cpus.count);
  until cpus.count = 0;
  FreeMachCpuInfo(cpus);
  inc(KernelTime, IdleTime); // as with GetSystemTimes() WinAPI
  result := (UserTime + KernelTime) <> 0;
  //writeln('I:',IdleTime,',K:',KernelTime,',U:',UserTime,'  result=',result);
end;

procedure XorOSEntropy(var e: THash512Rec);
var
  mem: TMemoryInfo;
  avg: ^TLoadAvg;
  nfo: ^TMachCpuInfo;
begin
  // some minimal OS entropy we could get on Darwin
  mem.memtotal := mem.memtotal xor mach_absolute_time; // monotonic hi-res clock
  avg := @mem.memfree;                        // 3*64-bit double
  getloadavg(avg^, 3);                        // system stats
  DefaultHasher128(@e.h0, @mem, SizeOf(mem)); // include values on stack
  GetMemoryInfo(mem, {withalloc=}false);      // also fill mem with zeros
  DefaultHasher128(@e.h1, @mem, SizeOf(mem));
  nfo := @mem.filetotal;
  if GetMachCpuInfo(nfo^) then                // detailed per-nfo times
  begin
    DefaultHasher128(@e.h2, nfo^.cpu, nfo^.bytes);
    FreeMachCpuInfo(nfo^);
  end;
  mem.memtotal := mach_continuous_time;       // wall clock time since boot
  mem.memfree := mach_absolute_time;          // should have changed in-between
  crcblock(@e.h3, @mem);                      // another algo
end;

{$else}

type
  TBsdProcTimes = array[0 .. 4] of clong; // user/nice/system/int/idle

procedure BsdProcTimes(var times: TBsdProcTimes);
begin
  {$ifdef OPENBSD} // no sysctlbyname() on OpenBSD :(
  bsdsysctl(CTL_KERN, KERN_CPTIME, @times, SizeOf(times));
  {$else}
  bsdsysctl('kern.cp_time', @times, SizeOf(times));
  {$endif OPENBSD}
end;

function RetrieveSystemTimes(out IdleTime, KernelTime, UserTime: Int64): boolean;
var
  times: TBsdProcTimes;
begin
  // on BSD, use kern.cp_time 0=user/1=nice/2=system/3=interrupt/4=idle values
  // see https://man.openbsd.org/sysctl.2#KERN_CPTIME~2
  // - note: this does not work on MacOS - we use host_processorinfo() instead
  // https://freebsd-hackers.freebsd.narkive.com/DBF0kxOC/cpu-utilization-break-down-via-sysctl#post3
  FillCharFast(times, SizeOf(times), 0);
  BsdProcTimes(times);
  UserTime   := times[0] + times[1];
  KernelTime := times[2] + times[3] + times[4]; // krn includes idl as on Windows
  IdleTime   := times[4];
  result := (UserTime + KernelTime) <> 0;
end;

procedure XorOSEntropy(var e: THash512Rec);
var
  mem: TMemoryInfo;
  tp: TTimeSpec        absolute mem;          // in nanoseconds resolution
  avg: TLoadAvg        absolute mem.memtotal; // array[0..2] of double
  times: TBsdProcTimes absolute mem.vmtotal;  // array[0..4] of clong
begin
  // some minimal high-res OS entropy we could get on BSD
  clock_gettime(CLOCK_MONOTONIC_HIRES, @tp);  // fast VDSO call
  DefaultHasher128(@e.h0, @tp, SizeOf(tp));   // may be AesNiHash128
  GetMemoryInfo(mem, {withalloc=}false);      // also fill mem with zeros
  DefaultHasher128(@e.h1, @mem, SizeOf(mem));
  getloadavg(avg, 3);                         // system stats
  BsdProcTimes(times);                        // cpu stats
  DefaultHasher128(@e.h2, @mem, SizeOf(mem));
  clock_gettime(CLOCK_MONOTONIC_HIRES, @tp);  // should have changed in-between
  crcblock(@e.h3, @tp);                       // another algo
end;

{$endif OSDARWIN}

{$else} // Linux (and Android) specific code

procedure OsErrorShortVar(Code: cardinal; var Dest: ShortString; NoInt: boolean);
begin
  LinuxErrorShortVar(Code, Dest, NoInt);
end;

procedure FindNameValue(p: PUtf8Char; const up: ShortString; var res: RawUtf8);
var
  L: PtrInt;
begin
  while p <> nil do
    if IdemPChar(p, @up[1]) then
    begin
      inc(p, ord(up[0]));
      while p^ in [#1 .. ' '] do
        inc(p); // trim left
      L := 0;
      while p[L] > #13 do
        inc(L);
      while p[L - 1] = ' ' do
        dec(L); // trim right
      FastSetString(res, p, L);
      exit;
    end
    else
      p := GotoNextLine(p);
  FastAssignNew(res);
end;

function FindNameValueCardinal(p: PUtf8Char; const up: ShortString): PtrUInt;
begin
  while p <> nil do
    if IdemPChar(p, @up[1]) then // agressively inlined on FPC
    begin
      inc(p, ord(up[0]));
      result := GetCardinal(p);
      exit;
    end
    else
      p := GotoNextLine(p);
  result := 0;
end;

{$ifdef CPUARM3264}
procedure ParseHex32Add(p: PAnsiChar; var result: TIntegerDynArray);
var
  v: integer;
begin
  v := ParseHex0x(p);
  if v <> 0 then
    AddInteger(result, v, {nodup=}true);
end;
{$endif CPUARM3264}

function ParseLine(P: PUtf8Char): PUtf8Char;
begin
  if P <> nil then
    P := PosChar(P, ':');
  result := P;
  if P = nil then
    exit;
  repeat
    inc(P);
  until not (P^ in [#1 .. ' ']);
  result := P;
  while not (ord(P^) in [0, 10, 13]) do
  begin
    if P^ < ' ' then
      P^ := ' '; // change any tab into space
    inc(P);
  end;
  P^ := #0; // make asciiz
end;

function ParseInt(P: PUtf8Char): integer;
begin
  P := ParseLine(P);
  if (P <> nil) and
     (P^ in ['0'..'9']) then
    result := GetCardinal(P)
  else
    result := -1;
end;

function StringFromFileNoSize(const FileName: TFileName): RawByteString;
var
  h: THandle;
  pos, read: PtrInt;
  tmp: TBuffer64K; // 64KB stack buffer - /proc/cpuinfo could be huge
begin
  FastAssignNew(result);
  if FileName = '' then
    exit;
  h := FileOpenSequentialRead(FileName); // no fpFlock() call
  if PtrInt(h) <= 0 then
    exit;
  pos := 0;
  repeat
    read := FileRead(h, tmp[pos], SizeOf(tmp) - pos); // try to fill the buffer
    if read <= 0 then
      break; // end of input
    inc(pos, read);
    if pos < SizeOf(tmp) then // kernel-side may iterate on PAGE_SIZE (4KB)
      continue;               // but is likely to flush before 64KB of output
    AppendBufferToUtf8(@tmp, pos, RawUtf8(result)); // in-place resize
    pos := 0;
  until false;
  if pos <> 0 then
    AppendBufferToUtf8(@tmp, pos, RawUtf8(result));
  FileClose(h);
end;

var
  StartupObfuscate: PHash128;

function LoadProcFile(fn: PAnsiChar; var dest: TBuffer4K): PtrInt;
var
  h: THandle;
begin
  result := 0;
  dest[0] := #0; // callers expect a #0 terminated buffer, even on error
  repeat
    h := FpOpen(fn, O_RDONLY); // direct PAnsiChar syscall with no fpFlock()
  until (PtrInt(h) >= 0) or
        (fpgeterrno <> ESysEINTR); // as FileOpen()
  if PtrInt(h) < 0 then // fd=0 is valid, e.g. a daemon with closed stdin
    exit;
  result := FileRead(h, dest, SizeOf(dest) - 1); // read up to 4KB
  if result >= 0 then
    dest[result] := #0
  else
  begin
    dest[0] := #0;
    result := 0; // don't return length = -1 on reading error
  end;
  FileClose(h);
  if StartupObfuscate <> nil then // obfuscate SystemEntropy.Startup
    crc32c128(StartupObfuscate, @dest, result);
end;

procedure LoadProcFileTrimed(fn: PAnsiChar; var result: RawUtf8);
var
  buf: TBuffer4K; // reading up to 4KB of content is enough
  p: PAnsiChar;
  l: PtrInt;
begin
  l := LoadProcFile(fn, buf);
  p := @buf;
  while (l > 0) and
        (p[0] <= ' ') do // trim left
  begin
    dec(l);
    inc(p);
  end;
  while (l > 0) and
        (p[l - 1] <= ' ') do // trim right
    dec(l);
  if IsDefaultString(p, l) then
    l := 0; // 'Default string' e.g. on ProxMox containers or VMs
  FastSetString(result, p, l);
end;

function LoadProcFileTrim(fn: PAnsiChar): RawUtf8;
begin
  LoadProcFileTrimed(fn, result);
end;

procedure FindFileValue(fn: PAnsiChar; const up: ShortString; var res: RawUtf8);
var
  buf: TBuffer4K; // reading up to 4KB of content is enough
begin
  LoadProcFile(fn, buf);
  FindNameValue(@buf, up, res);
end;

function FindFileCardinal(fn: PAnsiChar; const up: ShortString): PtrUInt;
var
  buf: TBuffer4K; // reading up to 4KB of content is enough
begin
  LoadProcFile(fn, buf);
  result := FindNameValueCardinal(@buf, up)
end;

function FindPidStatus(pid: cardinal; const up: ShortString): cardinal;
var
  fn: ShortString; // avoid any memory allocation
begin
  fn := '/proc/';
  AppendShortCardinal(pid, fn);
  AppendShort('/status'#0, fn);
  result := FindFileCardinal(@fn[1], up);
end;

function IsValidPid(pid: cardinal): boolean;
begin
  // ensure is a real process, not a thread
  // https://www.memsql.com/blog/the-curious-case-of-thread-groups-identifiers
  result := (pid <> 0) and
            (FindPidStatus(pid, 'TGID:') = pid);
end;

function EnumAllProcesses: TCardinalDynArray;
var
  d: pDir;
  e: pDirent;
  n: integer;
  pid: cardinal;
begin
  result := nil;
  d := fpOpendir(PAnsiChar('/proc')); // faster alternative to FindFirst()
  if d = nil then
    exit;
  n := 0;
  SetLength(result, 128);
  repeat
    e := FpReaddir(d^); // FPC RTL uses direct getdents syscall on Linux/BSD :)
    if e = nil then
      break;
    if (e.d_type in [DT_UNKNOWN, DT_DIR]) and
       (AnsiChar(e.d_name[0]) in ['1'..'9']) then
    begin
      pid := GetCardinal(@e.d_name[0]);
      if IsValidPid(pid) then
        AddInteger(TIntegerDynArray(result), n, pid);
    end;
  until false;
  FpClosedir(d^);
  if n = 0 then
    result := nil
  else
    DynArrayFakeLength(result, n);
end;

function EnumProcessName(PID: cardinal): RawUtf8;
var
  fn: ShortString;
  tmp: TBuffer4K;
  l: PtrInt;
  n: AnsiChar;
begin
  FastAssignNew(result);
  if PID = 0 then
    exit;
  fn := '/proc/';
  AppendShortCardinal(PID, fn);
  n := fn[0];
  if not (fNoTryProcExe in _F1) then
  begin
    // may need to be root to follow /fn/[pid]/exe
    AppendShort('/exe'#0, fn);
    l := fpReadLink(@fn[1], @tmp, SizeOf(tmp)); // a single syscall is enough
    if l > 0 then
    begin
      FastSetString(result, pointer(@tmp), l);
      exit;
    end;
  end;
  fn[0] := n;
  AppendShort('/cmdline'#0, fn);
  LoadProcFile(@fn[1], tmp);
  // set of strings separated by null bytes -> exe is the first argument
  FastSetString(result, pointer(@tmp), mormot.core.base.StrLen(@tmp));
  if result <> '' then
    include(_F1, fNoTryProcExe); // no need to try again next time
end;

function IsNotCurrentExeDaemonized(PID: cardinal): boolean;
begin
  result := PosEx(Executable.ProgramName, EnumProcessName(PID)) = 0;
end;

function GetParentProcess(PID: cardinal): cardinal;
begin
  if PID = 0 then
    result := FpGetppid // we have a system call for the current process :)
  else
    result := FindPidStatus(PID, 'PPID:');
end;

function _IsDebuggerPresent: boolean;
begin
  result := FindFileCardinal('/proc/self/status', 'TRACERPID:') <> 0;
end;

function _RetrieveSysInfo(var si: TSysInfo): boolean;
begin // single syscall gives enough information on Linux
  result := SysInfo(@si) = 0;
end;

// 1 sec cache or single syscall (faster than /proc/loadavg)
function RetrieveSysInfo(si: PSysInfo; txt: PAnsiChar; max: PtrInt): boolean; forward;

function RetrieveLoadAvg: TShort23;
var
  si: TSysInfo;  // Linuxism
begin
  result[0] := #0;
  if not RetrieveSysInfo(@si, nil, 0) then
    exit;
  AppendShort(TwoDigits(si.loads[0] / double(65536.0)), result);
  AppendShortChar(' ', @result);
  AppendShort(TwoDigits(si.loads[1] / double(65536.0)), result);
  AppendShortChar(' ', @result);
  AppendShort(TwoDigits(si.loads[2] / double(65536.0)), result);
end; // we didn't use AppendShortCurr64() because of expected rounding

// read one complete decimal field, without scanning into the next line
function ProcNextUInt64(var P: PAnsiChar; out Value: QWord;
  AllowMinus: boolean = false): boolean;
var
  c: cardinal;
begin
  result := false;
  Value := 0;
  while P^ in [' ', #9] do
    inc(P);
  if AllowMinus and
     (P^ = '-') then
    inc(P); // only used for fields whose signed value is skipped
  if not (P^ in ['0'..'9']) then
    exit;
  repeat
    c := ord(P^) - ord('0');
    if (Value shr 63 <> 0) or
       (Int64(Value) > 1844674407370955161) or
       ((Int64(Value) = 1844674407370955161) and
        (c > 5)) then
      exit; // avoid 64-bit overflow
    Value := Value * 10 + c;
    inc(P);
  until not (P^ in ['0'..'9']);
  result := P^ in [#0, #9, #10, #13, ' '];
end;

function ParseLinuxProcStat(P: PAnsiChar;
  out IdleTime, KernelTime, UserTime: Int64): boolean;
var
  t: array[0..7] of QWord; // user nice system idle iowait irq softirq steal
  total: QWord;
  i: PtrInt;
begin
  result := false;
  IdleTime := 0;
  KernelTime := 0;
  UserTime := 0;
  if (P = nil) or
     (P^ <> 'c') or
     (P[1] <> 'p') or
     (P[2] <> 'u') or
     not (P[3] in [' ', #9]) then
    exit;
  inc(P, 3);
  FillCharFast(t, SizeOf(t), 0);
  total := 0;
  for i := 0 to high(t) do
  begin
    while P^ in [' ', #9] do
      inc(P);
    if (i >= 4) and
       (P^ in [#0, #10, #13]) then
      break; // older kernels may not provide the last four fields
    if not ProcNextUInt64(P, t[i]) or
       (t[i] shr 63 <> 0) or
       (Int64(t[i]) > high(Int64) - Int64(total)) then
      exit;
    inc(total, t[i]);
  end;
  if total = 0 then
    exit;
  // guest/guest_nice are already included in user/nice: don't add them again
  UserTime := Int64(t[0] + t[1]);
  IdleTime := Int64(t[3] + t[4] + t[7]); // idle, iowait, stolen CPU time
  KernelTime := Int64(total) - UserTime; // includes irq, softirq and idle
  result := true;
end;

function RetrieveSystemTimes(out IdleTime, KernelTime, UserTime: Int64): boolean;
var
  tmp: TBuffer4K;
begin
  LoadProcFile('/proc/stat', tmp);
  result := ParseLinuxProcStat(@tmp, IdleTime, KernelTime, UserTime);
end;

function ParseLinuxPidStat(P: PAnsiChar; PageSize: cardinal;
  out KernelTime, UserTime: Int64; out WorkKB, VirtualKB: cardinal): boolean;
const
  MAX_KB_BYTES: Int64 = (Int64(high(cardinal)) shl 10) + 1023;
var
  e: PAnsiChar;
  n, usr, krn, vsz, rss: QWord;
  i: PtrInt;
begin
  result := false;
  KernelTime := 0;
  UserTime := 0;
  WorkKB := 0;
  VirtualKB := 0;
  if (P = nil) or
     (PageSize = 0) or
     not ProcNextUInt64(P, n) or
     (n = 0) then
    exit;
  while P^ in [' ', #9] do
    inc(P);
  if P^ <> '(' then
    exit;
  // comm may contain spaces, line feeds and parentheses: find the last ')'
  e := P + StrLen(P);
  while (e > P) and
        (e[-1] <> ')') do
    dec(e);
  if e = P then
    exit;
  P := e;
  if (P^ <> ' ') or
     (P[1] <= ' ') or
     (P[2] <> ' ') then
    exit;
  inc(P, 3); // skip the state letter (field 3)
  for i := 4 to 13 do
    if not ProcNextUInt64(P, n, {AllowMinus=}true) then
      exit;
  if not ProcNextUInt64(P, usr) or // 14=utime
     not ProcNextUInt64(P, krn) or // 15=stime
     (usr shr 63 <> 0) or
     (krn shr 63 <> 0) then
    exit;
  for i := 16 to 22 do
    if not ProcNextUInt64(P, n, {AllowMinus=}true) then
      exit;
  if not ProcNextUInt64(P, vsz) or   // 23=vsize in bytes
     not ProcNextUInt64(P, rss) then // 24=rss in pages
    exit;
  // the public memory fields are 32-bit KB: saturate instead of wrapping
  // avoid unsigned 64-bit comparisons for cross-compiler consistency
  if vsz shr 42 <> 0 then
    VirtualKB := high(cardinal)
  else
    VirtualKB := cardinal(vsz shr 10);
  if (rss shr 42 <> 0) or
     (Int64(rss) > MAX_KB_BYTES div Int64(PageSize)) then
    WorkKB := high(cardinal)
  else
    WorkKB := cardinal((Int64(rss) * Int64(PageSize)) shr 10);
  UserTime := Int64(usr);
  KernelTime := Int64(krn);
  result := true;
end;

function RetrieveProcessInfo(PID: cardinal; out KernelTime, UserTime: Int64;
  out WorkKB, VirtualKB: cardinal): boolean;
var
  fn: ShortString; // avoid any memory allocation
  tmp: TBuffer4K;
begin
  tmp[0] := #0;
  if PID <> 0 then
  begin
    fn := '/proc/';
    AppendShortCardinal(PID, fn);
    AppendShort('/stat'#0, fn);
    if LoadProcFile(@fn[1], tmp) >= SizeOf(tmp) - 1 then
      tmp[0] := #0; // refuse an unexpectedly truncated process record
  end;
  result := ParseLinuxPidStat(@tmp, SystemInfo.dwPageSize,
    KernelTime, UserTime, WorkKB, VirtualKB);
end;

function TProcessInfo.Init: boolean;
var
  krn, usr: Int64;
  work, virt: cardinal;
begin
  FillCharFast(self, SizeOf(self), 0);
  result := RetrieveProcessInfo(GetCurrentProcessId, krn, usr, work, virt);
end;

function TProcessInfo.Start: boolean;
var
  idl, krn, usr: Int64;
begin
  result := RetrieveSystemTimes(idl, krn, usr);
  fDiffTotal := 0;
  if not result then
    exit;
  fDiffIdle   := idl - fSysPrevIdle;
  fDiffKernel := krn - fSysPrevKernel;
  fDiffUser   := usr - fSysPrevUser;
  // counters may decrease (e.g. Linux iowait accounting or CPU hotplug)
  if (fDiffIdle >= 0) and
     (fDiffKernel >= fDiffIdle) and
     (fDiffUser >= 0) then
  begin
    fDiffTotal := fDiffKernel + fDiffUser;
    dec(fDiffKernel, fDiffIdle);
  end;
  // always rebase, even if this interval cannot be used
  fSysPrevIdle   := idl;
  fSysPrevKernel := krn;
  fSysPrevUser   := usr;
end;

function TProcessInfo.PerProcess(PID: cardinal; Now: PDateTime;
  out Data: TSystemUseData; var PrevKernel, PrevUser: Int64): boolean;
var
  pkrn, pusr: Int64;
begin
  FillCharFast(Data, SizeOf(Data), 0);
  result := RetrieveProcessInfo(PID, pkrn, pusr, Data.WorkKB, Data.VirtualKB);
  if not result then
  begin
    PrevKernel := 0;
    PrevUser := 0;
    exit;
  end;
  if Now <> nil then
    Data.Timestamp := Now^;
  if ((PrevKernel or PrevUser) <> 0) and // stime may stay at 0 on Linux
     (PrevKernel >= 0) and
     (PrevUser >= 0) and
     (pkrn >= PrevKernel) and
     (pusr >= PrevUser) and
     (fDiffTotal > 0) then
  begin
    Data.Kernel := ((pkrn - PrevKernel) * 100.0) / fDiffTotal;
    Data.User   := ((pusr - PrevUser)   * 100.0) / fDiffTotal;
  end;
  PrevKernel := pkrn;
  PrevUser := pusr;
end;

function TProcessInfo.PerSystem(out Idle, Kernel, User: single): boolean;
var
  I, K, U, S: Int64;
begin
  if (fSysPrevIdle or fSysPrevKernel or fSysPrevUser) = 0 then
  begin
    // Start was never called: return the values since boot, as previously
    result := RetrieveSystemTimes(I, K, U);
    S := K + U; // kernel time also includes idle time
    dec(K, I);
  end
  else
  begin
    result := true;
    K := fDiffKernel;
    U := fDiffUser;
    S := fDiffTotal;
  end;
  result := result and
            (S > 0);
  if result then
  begin
    Kernel := {%H-}SimpleRoundTo2Digits((K * 100.0) / S);
    User   := {%H-}SimpleRoundTo2Digits((U * 100.0) / S);
    if User > 100 - Kernel then
      User := 100 - Kernel; // independent rounding may exceed 100%
    Idle := 100 - Kernel - User;
  end
  else
  begin
    Idle   := 0;
    Kernel := 0;
    User   := 0;
  end;
end;

procedure __Fill256FromOs(out e: THash256Rec);
var
  si: TSysInfo;
begin
  // no FillSystemRandom() to avoid endless recursive calls in XorEntropy()
  {$ifdef HASGETRANDOM}
  // try to get whole 256-bit from OS crypto-PRNG in 1 syscall - kernel >= 3.17
  if not LinuxGetRandom(@e, SizeOf(e)) then
  {$endif HASGETRANDOM}
  begin
    clock_gettime(CLOCK_MONOTONIC_FAST, @e.l); // fast VDSO call as fallback
    crcblock(@e.l, @SystemEntropy.LiveFeed);   // obfuscate
  end;
  SysInfo(@si); // this very fast syscall won't hurt
  DefaultHasher128(@e.h, @si, SizeOf(si)); // maybe AesNiHash128
end;

function GetMemoryInfo(out info: TMemoryInfo; withalloc: boolean): boolean;
var
  tmp: TBuffer4K;
  U: PUtf8Char;
  P: PAnsiChar;
begin
  result := false;
  FillCharFast(info, SizeOf(info), 0);
  // sysinfo() syscall has not enough information: use /proc sysfiles
  if LoadProcFile('/proc/meminfo', tmp) <= 0 then
    exit;
  U := @tmp;
  info.memtotal  := QWord(FindNameValueCardinal(U, 'MEMTOTAL:')) shl 10;
  info.memfree   := QWord(FindNameValueCardinal(U, 'MEMAVAILABLE:')) shl 10;
  info.filetotal := QWord(FindNameValueCardinal(U, 'SWAPTOTAL:')) shl 10;
  info.filefree  := QWord(FindNameValueCardinal(U, 'SWAPFREE:')) shl 10;
  // note: Windows-like virtual memory information is not available under Linux
  info.vmtotal   := QWord(FindNameValueCardinal(U, 'COMMITLIMIT:')) shl 10;
  info.vmfree    := QWord(FindNameValueCardinal(U, 'MEMFREE:')) shl 10;
  if info.memfree = 0 then // kernel < 3.14 may not have the MemAvailable field
    info.memfree  := info.vmfree + QWord(
                       FindNameValueCardinal(U, 'BUFFERS:') +
                       FindNameValueCardinal(U, 'CACHED:')  +
                       FindNameValueCardinal(U, 'SRECLAIMABLE:') -
                       FindNameValueCardinal(U, 'SHMEM:')) shl 10;
  if info.memtotal <> 0 then
  begin
    info.percent := ((info.memtotal - info.memfree) * 100) div info.memtotal;
    result := true;
  end;
  if not withalloc then
    exit;
  // GetHeapStatus is only about current thread -> use /proc/[pid]/statm
  if LoadProcFile('/proc/self/statm', tmp) <= 0 then
    exit;
  P := @tmp;
  info.allocreserved := QWord(_GetNextCardinal(P)) * SystemInfo.dwPageSize; // VmSize
  info.allocused     := QWord(_GetNextCardinal(P)) * SystemInfo.dwPageSize; // VmRSS
end;

procedure XorOSEntropy(var e: THash512Rec);
var
  tmp: TBuffer4K;
  si: TSysInfo  absolute tmp; // Linuxism
  rt: TTimeSpec absolute tmp; // in nanoseconds resolution
begin
  clock_gettime(CLOCK_MONOTONIC_HIRES, @rt);
  DefaultHasher128(@e.h0, @rt, SizeOf(rt)); // maybe AesNiHash128
  SysInfo(@si); // uptime + loadavg + meminfo + numprocess
  DefaultHasher128(@e.h0, @si, SizeOf(si));
  // detailed CPU execution context and timing from Linux kernel
  DefaultHasher128(@e.h0, @tmp, LoadProcFile('/proc/self/statm', tmp));
  DefaultHasher128(@e.h0, @tmp, LoadProcFile('/proc/self/stat', tmp));
  DefaultHasher128(@e.h0, @tmp, LoadProcFile('/proc/self/io', tmp));
  DefaultHasher128(@e.h1, @tmp, LoadProcFile('/proc/stat', tmp));
  clock_gettime(CLOCK_UPTIME, @rt);
  DefaultHasher128(@e.h2, @rt, SizeOf(rt));
  clock_gettime(CLOCK_MONOTONIC_HIRES, @rt); // should have changed in-between
  DefaultHasher128(@e.h3, @rt, SizeOf(rt));
  {$ifdef HASGETRANDOM}
  // eventually XOR with 512-bit getrandom syscall if available
  if LinuxGetRandom(@tmp, SizeOf(e)) then
  begin
    XorMemory(@e, @tmp, SizeOf(e));
    FillZero(PHash512(@tmp)^);
  end
  else
  {$endif HASGETRANDOM}
    // read-only 122-bit random UUID text '6fd5a44b-35f4-4ad4-a9b9-6b9be13e1fe9'
    DefaultHasher128(@e.h2, @tmp, LoadProcFile('/proc/sys/kernel/random/uuid', tmp));
end;

{$ifdef OSANDROID}

procedure _DirectSmbiosInfo(out info: TSmbiosBasicInfos);
begin
end;

{$else} // pure Linux

const
  // read some of the /sys/class/dmi/id/* files (may require root access)
  _KNOWN: array[0..15] of record
    id: TSmbiosBasicInfo;
    fn: TShort15;
  end = (
    (id: sbiBiosVendor;        fn: 'bios_vendor'),
    (id: sbiBiosVersion;       fn: 'bios_version'),
    (id: sbiBiosDate;          fn: 'bios_date'),
    (id: sbiBiosRelease;       fn: 'bios_release'),
    (id: sbiManufacturer;      fn: 'sys_vendor'),
    (id: sbiProductName;       fn: 'product_name'),
    (id: sbiVersion;           fn: 'product_version'),
    (id: sbiSerial;            fn: 'product_serial'),
    (id: sbiUuid;              fn: 'product_uuid'),
    (id: sbiSku;               fn: 'product_sku'),
    (id: sbiFamily;            fn: 'product_family'),
    (id: sbiBoardManufacturer; fn: 'board_vendor'),
    (id: sbiBoardProductName;  fn: 'board_name'),
    (id: sbiBoardVersion;      fn: 'board_version'),
    (id: sbiBoardSerial;       fn: 'board_serial'),
    (id: sbiBoardAssetTag;     fn: 'board_asset_tag')
  );

procedure _DirectSmbiosInfo(out info: TSmbiosBasicInfos);
var
  i: PtrInt;
  n: ShortString;
begin
  n := '/sys/class/dmi/id/';
  for i := 0 to high(_KNOWN) do
    with _KNOWN[i] do
    begin
      n[0] := #18;
      AppendShort(fn, n);
      AppendShortChar(#0, @n);
      LoadProcFileTrimed(@n[1], info[id]);
    end;
  // note: /var/lib/dbus/machine-id and /etc/machine-id are SW generated from
  // random at system install so do NOT match sbiUuid HW DMI value - see
  // https://www.freedesktop.org/software/systemd/man/machine-id.html
end;

{$endif OSANDROID}

{$endif OSBSDDARWIN}

procedure TestOnceDebuggerTty;
var
  env: RawUtf8;
begin
  include(_F0, fIsDebuggerTested);
  if _IsDebuggerPresent then // search TRACERPID: in /proc/self/status
  begin
    include(_F0, fIsDebuggerPresent);
    exit; // no color in Lazarus console windows
  end;
  if GetSystemEnv('NO_COLOR', 8) = nil then // see https://no-color.org
    if (IsATTY(StdOut) = 1) and
       GetSystemEnv('TERM', env) and
       (IdemPChars(env, 'XTERM'#0'SCREEN'#0'TMUX'#0'RXVT'#0 +
         'LINUX'#0'CYGWIN'#0'ANSI'#0'VT100'#0) >= 0) then
      include(_F0, fStdOutHasColors);
end;

function IsDebuggerPresent: boolean;
begin
  if not (fIsDebuggerTested in _F0) then
    TestOnceDebuggerTty;
  result := fIsDebuggerPresent in _F0;
end;

procedure DebuggerBreak; // unsupported outside Delphi Wintel
begin
end;

{$ifdef OSDARWIN}
type
  fsid_t = record
    val: array[0..1] of cint;
  end;
{$if defined(cpuarm) or defined(cpuaarch64) or defined(iphonesim)}
const // FPC RTL defined wrong field lengths for TStatfs in darwin/ptypes.inc
  MFSTYPENAMELEN = 16;

type // see https://keith.github.io/xcode-man-pages/statfs.2.html
  TStatfs = record
    bsize: cuint32;
    iosize: cint32;
    blocks: cuint64;
    bfree: cuint64;
    bavail: cuint64;
    files: cuint64;
    ffree: cuint64;
    fsid: fsid_t;
    owner: uid_t;
    ftype: cuint32;
    fflags: cuint32;
    fssubtype: cuint32;
    fstypename:  array[0 .. MFSTYPENAMELEN - 1] of AnsiChar;
    mountpoint:  array[0 .. PATH_MAX - 1]       of AnsiChar;
    mntfromname: array[0 .. PATH_MAX - 1]       of AnsiChar;
    reserved:    array[0 .. 7] of cuint32;
  end;
  {$else}
const
  MFSNAMELEN = 15;
  MNAMELEN   = 90;
type // we define it here since it is missing on Delphi
  TStatfs = record
    otype: cshort;
    oflags: cshort;
    bsize: clong;
    iosize: clong;
    blocks: clong;
    bfree: clong;
    bavail: clong;
    files: clong;
    ffree: clong;
    fsid: fsid_t;
    fowner: TUid;
    reserved1: cshort;
    ftype: cshort;
    fflags: clong;
    reserved2:   array[0 .. 1] of clong;
    fstypename:  array[0 .. MFSNAMELEN - 1] of AnsiChar;
    mountpoint:  array[0 .. MNAMELEN - 1]   of AnsiChar;
    mntfromname: array[0 .. MNAMELEN - 1]   of AnsiChar;
    f_reserved3: AnsiChar;
    reserved4: array[0 .. 3] of clong;
  end;
{$ifend}
{$else}
// on POSIX systems, /dev/mem may be available from root
// but sometimes even root can't access it on hardened systems
function ReadSystemMemory(address, size: PtrUInt): RawByteString;
var
  mem: cInt;
  map: PAnsiChar;
  off: PtrUInt;
begin
  FastAssignNew(result);
  if size > 4 shl 20 then
    exit; // read up to 4MB
  mem := FileOpenSequentialRead('/dev/mem');
  if mem <= 0 then
    exit;
  // Fpmmap() is more complex but works around problems using plain read() calls
  off := address mod SystemInfo.dwPageSize;
  map := Fpmmap(nil, off + size, PROT_READ, MAP_SHARED, mem, address - off);
  if map <> MAP_FAILED then
  begin
    FastSetRawByteString(result, map + off, size);
    Fpmunmap(map, off + size);
  end;
  FileClose(mem);
end;
{$endif OSDARWIN}

procedure DirectSmbiosInfo(out info: TSmbiosBasicInfos);
begin
  // retrieve OS-dependent information
  _DirectSmbiosInfo(info);
  // normalize some entries
  LowerSelf(pointer(info[sbiUuid]));
  // some missing info may have retrieved at startup of this unit
  if info[sbiCpuVersion] = '' then
    info[sbiCpuVersion] := CpuInfoText;
  // e.g. from mormot.core.os.mac
  if Assigned(PosixInject.GetSmbios) then
    PosixInjectSmbiosInfo(info);
end;

{$ifdef OSBSDDARWIN}
function RetrieveProcessInfo(PID: cardinal; out KernelTime, UserTime: Int64;
  out WorkKB, VirtualKB: cardinal): boolean;
begin
  result := false;
end;

function TProcessInfo.Init: boolean;
begin
  FillCharFast(self, SizeOf(self), 0);
  result := false;
end;

function TProcessInfo.Start: boolean;
begin
  result := false;
end;

function TProcessInfo.PerProcess(PID: cardinal; Now: PDateTime;
  out Data: TSystemUseData; var PrevKernel, PrevUser: Int64): boolean;
begin
  result := false;
end;

function TProcessInfo.PerSystem(out Idle, Kernel, User: single): boolean;
var
  I, K, U, S: Int64;
begin
  result := false;
   if not RetrieveSystemTimes(I, K, U) then
    exit;
  S := U + K; // KernelTime includes IdleTime, as with GetSystemTimes() WinAPI
  dec(K, I);
  if S = 0 then
    exit;
  Kernel := {%H-}SimpleRoundTo2Digits((K * 100) / S);
  User   := {%H-}SimpleRoundTo2Digits((U * 100) / S);
  Idle   := 100 - Kernel - User; // ensure sum is always 100%
  result := true;
end; { TODO : use a diff approach for TProcessInfo.PerSystem on Linux? }
{$endif OSBSDDARWIN}

const
  // FillSystemRandom() retrieves 256 bytes max (2048-bit) from the OS API
  // - "man urandom" Usage states that 256-bit makes sense for /dev/urandom - as
  // it is usually called in our framework, e.g. from TAesPrng.GetEntropy
  // - but we pushed the limit up since it may be called by TBigInt.FillPrime to
  // generate e.g. 4096-bit RSA keys which requires one 2048-bit random number
  // - "man getrandom" states that the Linux syscall can always return 256 bytes
  MAXFROMOS = 256;

  // /dev/random may block on older Linux kernels due to entropy depletion, or
  // on Linux/FreeBSD/NetBSD before initial seeding
  // - on OpenBSD and macOS, /dev/random and /dev/urandom are equivalent
  // - keep entropy acquisition small for legacy and embedded systems
  MAXFROMRANDOM = 16;

function FillSystemRandom(Buffer: PByteArray; Len: integer; AllowBlocking: boolean): boolean;
var
  rd, dev, n, got: integer;
begin
  result := false;
  if (Buffer = nil) or
     (Len <= 0) then
    exit;
  // limit OS randomness consumption and stay within the Linux getrandom()
  // small-read guarantees once the kernel entropy pool is initialized
  rd := MinPtrInt(MAXFROMOS, Len);
  {$ifdef HASGETRANDOM} // a single syscall to rule them all on Linux
  result := LinuxGetRandom(Buffer, rd);
  if not result then
  {$endif HASGETRANDOM}
  begin
    dev := -1;
    if not (fNoURandom in _F0) then
      // /dev/urandom non blocking on Linux, but may block at boot time on BSD
      dev := FileOpenSequentialRead('/dev/urandom');
    if dev < 0 then
    begin
      if (not (fNoURandom in _F0)) and
         (fpgeterrno = ESysENOENT) then
        include(_F0, fNoURandom); // device absent e.g. in a chroot
      if AllowBlocking and // paranoid: any decent POSIX system has /dev/urandom
         not (fNoRandom in _F0) then
      begin
        rd := MinPtrInt(MAXFROMRANDOM, rd);     // avoid blocking /dev/random
        repeat
          dev := FpOpen('/dev/random', O_RDONLY); // direct PAnsiChar syscall
        until (dev >= 0) or
              (fpgeterrno <> ESysEINTR);
        if (dev < 0) and
           (fpgeterrno = ESysENOENT) then
          include(_F0, fNoRandom);
      end;
    end;
    if dev >= 0 then // we can read some bytes from /dev/urandom or /dev/random
    begin
      got := 0;
      try
        while got < rd do
        begin
          n := fpRead(dev, @Buffer[got], rd - got);
          if n <= 0 then
            if (n < 0) and
               (fpgeterrno = ESysEINTR) then
              continue
            else
              break;
          inc(got, n);
        end;
      finally
        FileClose(dev);
      end;
      result := got = rd;
      if result and
         (rd >= SizeOf(SystemEntropy.LiveFeed)) then // got at least 16 bytes
        crcblock(@SystemEntropy.LiveFeed, pointer(Buffer));
    end;
  end;
  if result then
  begin
    dec(Len, rd);
    if Len = 0 then
      exit;
    // pad remaining bytes without consuming more OS entropy
    FillCharFast(Buffer[rd], Len, 0);
    LecuyerDiffusion(@Buffer[rd], Len, pointer(Buffer));
  end
  else
  begin
    // on OS API failure, keep result=false: the fallback is not a CSPRNG
    FillCharFast(Buffer^, Len, 0); // SharedRandom.Fill XORs its destination
    SharedRandom.Fill(Buffer, Len);
  end;
end;

function GetDiskInfo(var aDriveFolderOrFile: TFileName;
  out aAvailableBytes, aFreeBytes, aTotalBytes: QWord): boolean;
var
  fs: TStatfs; // TStatfs may be redefined above for darwin aarch64
begin
  if aDriveFolderOrFile = '' then
    aDriveFolderOrFile := '.';
  FillCharFast(fs, SizeOf(fs), 0);
  result := PosixStatFS(aDriveFolderOrFile, @fs) = 0;
  //writeln('fpStatFS(',aDriveFolderOrFile,')=',result);
  //writeln('avail=',fs.bavail,' blocksize=',fs.bsize, 'total=',fs.blocks);
  aAvailableBytes := QWord(fs.bavail) * QWord(fs.bsize);
  aFreeBytes := aAvailableBytes; // no user Quota involved here
  aTotalBytes := QWord(fs.blocks) * QWord(fs.bsize);
end;

function IsRealFileSystem(const fs: RawUtf8): boolean;
begin
  {$ifdef OSLINUXANDROID}
  if _ProcFileSystems <> nil then   // caller made LoadProcFileSystems once
    result := IsProcFileSystem(fs) // from /proc/filesystems
  else
  {$endif OSLINUXANDROID}
    // wild guess via fallback white/block list for BSD/MacOS
    result := (IdemPChars(fs, 'EXT'#0'XFS'#0'BTRFS'#0'ZFS'#0'APFS'#0 +
                'HFS'#0'FAT'#0'EXFAT'#0'NTFS'#0'UFS'#0'FFS'#0) >= 0) or
              (IdemPChars(fs, 'AUTO'#0'PROC'#0'SUB'#0'DEBUG'#0'DEV'#0'SYS'#0 +
      'FUSE'#0'MQUEUE'#0'RPC'#0'KERN'#0'PTY'#0'IGNORE'#0'NONE'#0'TMP'#0 +
      'SECURITY'#0'RAM'#0'ROOT'#0'HUGETLB'#0'NSFS'#0'CGROUP'#0'ISO9660'#0 +
      'OVERLAY'#0'CONFIG'#0'PSTORE'#0'SHM'#0) < 0);
end;

procedure AddDiskPartition(const n, mnt, fs: RawUtf8;
  var result: TDiskPartitions; var count: PtrInt);
// e.g. on Linux: n=udev           mnt=/dev fs=devtmpfs
//                n=/dev/nvme0n1p2 mnt=/    fs=ext4
//      on Mac:   n=/dev/disk1s4s1 mnt=/    fs=apfs
var
  av, fr, tot: QWord;
  fn: TFileName;
begin
  //writeln(#10'AddDiskPartition n=',n,' mnt=',mnt,' fs=',fs);
  //writeln('IsRealFileSystem(',fs,')=',IsRealFileSystem(fs));
  //writeln('IdemPChars()=',IdemPChars(mnt, '/PROC/'#0'/SYS/'#0'/RUN/'#0));
  if (fs = '') or
     (mnt = '') or
     (n = '') or
     (n = 'rootfs') or
     (mnt = '/mnt') or
     IdemPChar(pointer(n), '/DEV/LOOP') or
     (IdemPChars(mnt, '/PROC/'#0'/SYS/'#0'/RUN/'#0) >= 0) or
     not IsRealFileSystem(fs) then
    exit;
  fn := string(mnt);
  //writeln('GetDiskInfo=',GetDiskInfo(fn, av, fr, tot));
  //writeln('fs=',fs,' mnt=',fn,' n=',n, ' av=',KB(av),' fr=',KB(fr),' tot=',KB(tot));
  if not (GetDiskInfo(fn, av, fr, tot)) or
     (tot < 1 shl 20) then
    exit;
  if count = length(result) then
    SetLength(result, NextGrow(count));
  with result[count] do
  begin
    name := n;
    mounted := fn;
    size := tot;
  end;
  inc(count);
end;

// we tried with libc setmntent/getmntent but it is Linux only :(
// and Darwin has no /etc/mtab - so we use the getfsstat() BSD/Mac API

{$ifdef OSBSDDARWIN}

(*procedure WrDeb(const t: ShortString; const p; l: PtrInt); // internal use below
var
  tmp: RawUtf8;
begin
  ToHumanHex(tmp, @p, l);
  {$I-}writeln(t, ' = ',tmp);{$I+}
end;*)

const
  MNT_WAIT = 1;

// getmntinfo() is not thread-safe: we favor getfsstat() dual call
function getfsstat(statfs: pointer; bufsize: clong; mode: cint): cint;
  cdecl; external clib name 'getfsstat';

function GetDiskPartitions: TDiskPartitions;
var
  stat: ^TStatfs; // TStatfs may be redefined above for Darwin
  temp: array of TStatFs;
  max, n: PtrInt;
  name, mnt, fs: RawUtf8;      // FPC aarch64 requires explicit temp variables
  pname, pmnt, pfs: PUtf8Char; // BSD are not consistent about field names
begin
  result := nil;
  max := getfsstat(nil, 0, MNT_WAIT); // return the number to allocate
  if max <= 0 then
    exit;
  SetLength(temp, max);
  stat := pointer(temp);
  max := getfsstat(stat, max * SizeOf(stat^), MNT_WAIT); // fill temp[]
  if max <= 0 then
    exit;
  n := 0;
  repeat
    //WrDeb('stat^.mntfromname', stat^.mntfromname, SizeOf(stat^.mntfromname));
    //WrDeb('stat^.mountpoint',  stat^.mountpoint,  SizeOf(stat^.mountpoint));
    //WrDeb('stat^.fstypename',  stat^.fstypename,  SizeOf(stat^.fstypename));
    {$ifdef OSFREEBSD} // the FPC RTL headers has field names issues
    pname := @stat^.f_mntfromname;
    pmnt  := @stat^.f_mntonname;
    pfs   := @stat^.f_fstypename;
    {$else}
    pname := @stat^.mntfromname;
    {$ifdef OSDARWIN}
    pmnt  := @stat^.mountpoint;
    {$else}
    pmnt  := @stat^.mntonname;
    {$endif OSDARWIN}
    pfs   := @stat^.fstypename;
    {$endif OSFREEBSD}
    FastSetString(name, pname, StrLen(pname));
    FastSetString(mnt,  pmnt,  StrLen(pmnt));
    FastSetString(fs,   pfs,   StrLen(pfs));
    AddDiskPartition(name, mnt, fs, result, n);
    inc(stat);
    dec(max);
  until max = 0;
  SetLength(result, n);
end;

{$else}

function GetDiskPartitions: TDiskPartitions;
var
  mounts, name, mnt, fs: RawUtf8;
  p: PAnsiChar;
  n: PtrInt;
begin
  // see https://github.com/gagern/gnulib/blob/master/lib/mountlist.c
  result := nil;
  mounts := StringFromFileNoSize('/proc/self/mounts');
  if mounts = '' then
    mounts := StringFromFileNoSize('/etc/mtab');
  p := pointer(mounts);
  if p = nil then // e.g. Darwin has no /etc/mtab :(
    exit;
  {$ifdef OSLINUXANDROID}
  if not (fProcFileSystemsTested in _F0) then
    LoadProcFileSystems; // read once from /proc/filesystems
  {$endif OSLINUXANDROID}
  n := 0;
  repeat
    name := _GetNextSpaced(p);
    mnt  := _GetNextSpaced(p);
    fs   := _GetNextSpaced(p);
    AddDiskPartition(name, mnt, fs, result, n);
    p := pointer(GotoNextLineSmall(pointer(p)));
  until p^ = #0;
  SetLength(result, n);
end;

{$endif OSBSDDARWIN}

// BSD/MacOS and Android: default safe/slow RX -> RW -> RX pattern
{$ifdef OSLINUX}
  // Linux allow direct RX -> RWX and keep list of unprotected pages
  {$define USEPATCHRWX}
{$endif OSLINUX}

const
  PROT_READWRITE = PROT_READ or PROT_WRITE;
  MAP_DEFAULT = MAP_PRIVATE or MAP_ANONYMOUS;

function mprotect(Addr: PtrUInt; Len: size_t; Prot: integer): integer;
  cdecl external clib name 'mprotect';

function PatchHardened(Old, New: pointer; Size: PtrInt; Backup: pointer): boolean;
var
  siz, adr, restore: PtrUInt;
begin
  result := false;
  if Size = 0 then
    exit;
  restore := PROT_READ or PROT_EXEC; // from RedirectCode()
  if Size < 0 then
  begin
    restore := PROT_READ; // from PatchPointer(VMT)
    Size := -Size;
  end;
  if Backup <> nil then
    MoveByOne(Old, Backup, Size); // do not use Move() here
  siz := SystemInfo.dwPageSize;
  adr := (PtrUInt(Old) div siz) * siz;
  while PtrUInt(Old) + PtrUInt(Size) > adr + siz do
    inc(siz, SystemInfo.dwPageSize);
  OSSafe.Lock;
  try
    if mprotect(adr, siz, PROT_READWRITE) <> 0 then // RW
      exit;
    // no try..finally since could be part of the RTL
    MoveByOne(New, Old, Size);
    if mprotect(adr, siz, restore) <> 0 then // back to RX (code) / R (data)
      exit; // process execution is likely to break anyway
  finally
    OSSafe.UnLock;
  end;
  result := CompareMem(Old, New, Size);
end;

{$ifdef USEPATCHRWX} // maintain RX/R -> RWX/RW lists of unprotected pages
var // we tried 64KB pages: slightly faster but GPF (overlap 4KB boundaries)
  PatchedCode, PatchedVmt: TPtrUIntDynArray;
  PatchedCodeCount, PatchedVmtCount: integer;
  PatchedHardened: boolean; // RWX disabled e.g. by SELinux/container policy

function PatchProcess(Old, New: pointer; Size: PtrInt; Backup: pointer): boolean;
var
  siz, adr, bytes: PtrUInt;
begin
  result := false;
  if Size = 0 then
    exit;
  if PatchedHardened then // won't try any more - but is likely to fail
  begin
    result := PatchHardened(Old, New, Size, Backup); // e.g. SELinux
    exit;
  end;
  bytes := abs(Size);
  siz := SystemInfo.dwPageSize;
  adr := (PtrUInt(Old) div siz) * siz;
  OSSafe.Lock;
  try
    repeat
      if Size < 0 then // from PatchPointer(VMT)
      begin
        if not PtrUIntScanExists(pointer(PatchedVmt), PatchedVmtCount, adr) then
          if mprotect(adr, siz, PROT_READWRITE) = 0 then
            AddPtrUInt(PatchedVmt, PatchedVmtCount, adr) // mark set to RW
          else
            PatchedHardened := true;
      end // Size > 0 from RedirectCode()
      else if not PtrUIntScanExists(pointer(PatchedCode), PatchedCodeCount, adr) then
          if mprotect(adr, siz, PROT_READWRITE or PROT_EXEC) = 0 then
            AddPtrUInt(PatchedCode, PatchedCodeCount, adr) // mark set to RWX
          else
            PatchedHardened := true;
      if PatchedHardened then
      begin
        result := PatchHardened(Old, New, Size, Backup);
        exit;
      end;
      inc(adr, siz); // need another page ?
    until adr >= PtrUInt(Old) + bytes;
    // if we reached here, all the pages are in RW or RWX state
    if Backup <> nil then
      MoveByOne(Old, Backup, bytes); // do not use Move() here
    MoveByOne(New, Old, bytes);
  finally
    OSSafe.UnLock;
  end;
  result := CompareMem(Old, New, bytes);
end;

procedure PatchCodeProtectBack;
var
  i: PtrInt;
begin
  if PatchedCodeCount = 0 then
    exit;
  OSSafe.Lock;
  try
    QuickSortPtrInt(pointer(PatchedCode), 0, PatchedCodeCount - 1);
    for i := 0 to PatchedCodeCount - 1 do
      mprotect(PatchedCode[i], SystemInfo.dwPageSize, PROT_READ or PROT_EXEC);
    PatchedCodeCount := 0;
  finally
    OSSafe.UnLock;
  end;
end; // mprotect(PatchedVmt[]) triggers some GPF but RW is not unsafe by design

{$else} // BSD and Android require RX -> RW -> RX

function PatchProcess(Old, New: pointer; Size: PtrInt; Backup: pointer): boolean;
begin
  result := PatchHardened(Old, New, Size, Backup);
end;

procedure PatchCodeProtectBack;
begin // nothing to do on Android/BSD/Darwin
end;

{$endif USEPATCHRWX}


// on most platforms, Compute_FAKEVMT is run once with all JITted stubs
// on i386, it needs ArgsSizeInStack adjustement, but only 24 bytes per method
{$ifdef CPUARM}

var
  StubCallAllocMemLastStart: PtrUInt; // avoid unneeded fpmmap() calls
  StubCallFakeStubAddr: pointer;      // = ArmFakeStubAddr parameter

function StubCallAllocMem(const Size, flProtect: DWORD): pointer;
const
  STUB_RELJMP = {$ifdef CPUARM} $7fffff {$else} $7fffffff {$endif}; // rel jmp
  STUB_INTERV = STUB_RELJMP + 1; // try to reserve in closed stub interval
  STUB_ALIGN = QWord($ffffffffffff0000); // align to STUB_SIZE
var
  start, stop, stub, dist: PtrUInt;
begin
  stub := PtrUInt(StubCallFakeStubAddr); // = @TInterfacedObjectFake.ArmFakeStub
  if StubCallAllocMemLastStart <> 0 then
    start := StubCallAllocMemLastStart
  else
  begin
    start := stub - STUB_INTERV;
    if start > stub then
      start := 0; // avoid range overflow
    start := start and STUB_ALIGN;
  end;
  stop := stub + STUB_INTERV;
  if stop < stub then
    stop := high(PtrUInt);
  stop := stop and STUB_ALIGN;
  while start < stop do
  begin
    // try whole -STUB_INTERV..+STUB_INTERV range
    inc(start, STUB_SIZE);
    result := fpmmap(pointer(start), STUB_SIZE, flProtect, MAP_DEFAULT, -1, 0);
    if result <> MAP_FAILED then
    begin
      // close enough for a 24/32-bit relative jump?
      dist := abs(stub - PtrUInt(result));
      if dist < STUB_RELJMP then
      begin
        StubCallAllocMemLastStart := start;
        exit;
      end
      else
        fpmunmap(result, STUB_SIZE);
    end;
  end;
  result := MAP_FAILED; // error
end;

{$else}

// other platforms (Intel+Arm64) use plain Kernel call and PtrInt jump
function StubCallAllocMem(const Size, flProtect: DWORD): pointer;
begin
  result := fpmmap(nil, STUB_SIZE, flProtect, MAP_DEFAULT, -1, 0);
end;

{$endif CPUARM}

function StubMemoryAlloc: pointer;
begin
  result := MAP_FAILED;
  if not (fStubMemoryExecXorWrite in _F1) then // W and X are exclusive on some OS
    result := StubCallAllocMem(STUB_SIZE, PROT_READWRITE or PROT_EXEC);
  if result = MAP_FAILED then
  begin
    // i.e. on OpenBSD or OSX aarch64, we can not have W and X protection
    result := StubCallAllocMem(STUB_SIZE, PROT_READWRITE);
    if result <> MAP_FAILED then
      include(_F1, fStubMemoryExecXorWrite);
  end;
  if result = MAP_FAILED then
    result := nil;
end;

procedure StubMemoryFree(stub: pointer);
begin
  fpmunmap(stub, STUB_SIZE);
end;

procedure ReserveExecutableMemoryPageAccess(Reserved: pointer; Exec: boolean);
var
  aligned, pagesize: PtrUInt;
  flags: cardinal;
begin
  if not (fStubMemoryExecXorWrite in _F1) then
    // nothing to be done on this platform
    exit;
  // toggle execution permission of memory to be able to write into memory
  pagesize := SystemInfo.dwPageSize;
  aligned := (PtrUInt(Reserved) div pagesize) * pagesize;
  if Exec then
    flags := PROT_READ OR PROT_EXEC
  else
    flags := PROT_READWRITE;
  if mprotect(aligned, pagesize shl 1, flags) < 0 then
     raise EOSException.Create('ReserveExecutableMemoryPageAccess: mprotect fail');
end;

function _GetmemDualAccessPages: pointer;
var
  s: PtrUInt;
begin
  s := SystemInfo.dwPageSize;
  result := fpmmap(nil, s * 2, PROT_READWRITE, MAP_DEFAULT, -1, 0);
  if result = nil then
    exit;
  inc(PByte(result), s);
  mprotect(PtrUInt(result), s, PROT_NONE); // silently ignore any problem
end;

const
  // Transparent Huge Pages (THP) exist since Linux 2.6.38, Superpages provide
  // a similar benefit on FreeBSD, and macOS is less predictable but likely
  // to prefer such alignement
  // - so we ensure large blocks are always 2MB aligned on all POSIX systems
  // - note that Windows has no such automated mechanism, requires explicit
  // MEM_LARGE_PAGES flag and - even worse - enabling SeLockMemoryPrivilege
  PMD_SIZE = 2 shl 20;
  PMD_MASK = PMD_SIZE - 1; // aligned := (size + align - 1) AND NOT (align - 1)

{.$define OSLINUXHUGEPAGES}
// Huge Pages pool is void by default on most distros, and affects only mremap
// - so it is disabled but you may experiment using this conditional
// - in practice, THP is the preferred way and aligning to PMD_SIZE is enough

{$ifdef OSLINUXHUGEPAGES} // try Huge Page support on x86_64 and ARM64
const
  /// populate (prefault) pagetables to avoid page faults later - since 2.5.46
  // - even for large blocks, it may not be a good idea - not set
  MAP_POPULATE = $08000;

const
  /// explicit huge pages - with MAP_HUGE_2MB since Kernel 3.8
  MAP_HUGETLB    = $40000;
  MAP_HUGE_SHIFT = 26;
  MAP_HUGE_2MB   = 21 shl MAP_HUGE_SHIFT; // modifier combined with MAP_HUGETLB

var
  MAP_HUGE_SIZE: PtrUInt; // equals PMD_SIZE = 2MB since Kernel 3.8

function _GetLargeMem(BigSize: PtrUInt): pointer;
var
  flags: cardinal;
begin
  flags := MAP_DEFAULT;
  if BigSize >= PMD_SIZE * 2 then
    BigSize := (BigSize + PMD_MASK) and not PMD_MASK;
  if (MAP_HUGE_SIZE <> 0) and
     (BigSize >= PMD_SIZE * 8) then
  begin
    flags := flags or MAP_HUGETLB or MAP_HUGE_2MB;
    result := fpmmap(nil, BigSize, PROT_READWRITE, flags, -1, 0);
    if result <> MAP_FAILED then
      exit;
    // on mmap() failure, /proc/sys/vm/nr_hugepages is likely to be 0
    // - check   "cat /proc/meminfo | grep HugePages_Free"
    // - and try "echo 1000 > /proc/sys/vm/nr_hugepages" as root
    // - but we did not see any noticeable benefit for this process
    MAP_HUGE_SIZE := 0; // disable this feature from now on
    flags := MAP_DEFAULT;
  end;
  result := fpmmap(nil, BigSize, PROT_READWRITE, flags, -1, 0);
  if result = MAP_FAILED then
    result := nil; // as VirtualAlloc()
end;
{$else}
function _GetLargeMem(BigSize: PtrUInt): pointer;
begin
  if BigSize >= PMD_SIZE * 2 then  // ensure 2MB aligned for Size >= 4MB
    BigSize := (BigSize + PMD_MASK) and not PMD_MASK;
  result := fpmmap(nil, BigSize, PROT_READWRITE, MAP_DEFAULT, -1, 0);
  if result = MAP_FAILED then
    result := nil; // as VirtualAlloc()
end;
{$endif OSLINUXHUGEPAGES}

procedure _FreeLargeMem(p: pointer; BigSize: PtrUInt);
begin
  if BigSize >= PMD_SIZE * 2 then
    BigSize := (BigSize + PMD_MASK) and not PMD_MASK; // as in mmap()
  fpmunmap(p, BigSize);
end;


{ ****************** Unix Daemon and Windows Service Support }

// Linux/POSIX signal interception

var
  SynDaemonInterceptLog: TSynLogProc;

{$ifdef FPC}
procedure DoShutDown(Sig: integer; Info: PSigInfo; Context: PSigContext); cdecl;
var
  level: TSynLogLevel;
  si_code: integer;
  text: TShort7; // code below has no memory allocation
begin
  if Assigned(SynDaemonInterceptLog) then
  begin
    case Sig of
      SIGQUIT:
        text := 'QUIT';
      SIGTERM:
        text := 'TERM';
      SIGINT:
        text := 'INT';
      SIGABRT:
        text := 'ABRT';
    else
      text := 'SIG';
    end;
    level := sllExceptionOS; // abort after panic
    if Sig = SIGTERM then
      level := sllInfo;      // polite quit
    si_code := 0;
    if Info <> nil then
      try
        si_code := Info^.si_code;
      except
        si_code := -1; // paranoid
      end;
    SynDaemonInterceptLog(level,
      'SynDaemonIntercepted received SIG%=% si_code=%',
      [text, Sig, si_code], nil);
  end;
  SynDaemonTerminated := Sig;
  if Assigned(OsWakeAllOnValue) then
    OsWakeAllOnValue(@SynDaemonTerminated); // wake e.g. all Linux futexes
end;

procedure SynDaemonIntercept(const onlog: TSynLogProc);
var
  sa: SigactionRec;
begin
  // note: SIGFPE/SIGSEGV/SIGBUS/SIGILL are handled by the RTL
  if fSynDaemonIntercepted in _F1 then
    exit;
  OSSafe.Lock;
  try
    if fSynDaemonIntercepted in _F1 then
      exit;
    SynDaemonInterceptLog := onlog;
    FillCharFast(sa, SizeOf(sa), 0);
    sa.sa_flags := SA_SIGINFO; // sa_handler() 3-params signature
    sa.sa_handler := @DoShutDown;
    fpSigaction(SIGQUIT, @sa, nil);
    fpSigaction(SIGTERM, @sa, nil);
    fpSigaction(SIGINT,  @sa, nil);
    fpSigaction(SIGABRT, @sa, nil);
    include(_F1, fSynDaemonIntercepted); // set AFTER interception
  finally
    OSSafe.UnLock;
  end;
end;

// per-thread signal masking is no solution for OpenSSL - rather upgrade to 4+
procedure SigPipeIntercept;
var
  sa: SigactionRec;
begin
  if fSigPipeDisabled in _F1 then
    exit; // quickly return if already done
  OSSafe.Lock;
  try
    if fSigPipeDisabled in _F1 then
      exit;
    FillCharFast(sa, SizeOf(sa), 0);
    sa.sa_handler := SigActionHandler(SIG_IGN);
    if fpSigaction(SIGPIPE, @sa, nil) = 0 then
      include(_F1, fSigPipeDisabled); // set once AFTER disabling it
  finally
    OSSafe.UnLock;
  end;
end;

{$else} // Delphi for POSIX hooks its own signal handler in System.SysUtils

procedure SynDaemonIntercept(const onlog: TSynLogProc);
begin
  DeferUserInterrupts := true; // global SysUtils flag
end;

function SynDaemonTerminated: integer;
begin
  result := 0;
  if not DeferUserInterrupts then
    exit;
  if SIGINTIssued then
    result := SIGINT
  else if SIGQUITIssued then
    result := SIGQUIT;
end;

procedure SigPipeIntercept;
begin
  if fSigPipeDisabled in _F1 then
    exit; // quickly return if already done
  OSSafe.Lock;
  try
    if not (fSigPipeDisabled in _F1) and
       (fpsigignore(SIGPIPE) = 0) then
      include(_F1, fSigPipeDisabled); // set once AFTER disabling it
  finally
    OSSafe.UnLock;
  end;
end;

{$endif FPC}

type
  TPasswd = record
    pw_name: PAnsiChar;    // user name
    pw_passwd: PAnsiChar;  // encrypted password
    pw_uid: TUid;	   // user uid
    pw_gid: TGid;	   // user gid
    // following fields are not consistent on BSD or Linux, but not needed
  end;
  PPasswd  = ^TPasswd;

// retrieve information of a given user by name
function getpwnam(name: PAnsiChar): PPasswd;
  cdecl external clib name 'getpwnam';

// sets the supplementary group IDs for the calling process
function setgroups(n: size_t; groups: PGid): integer;
  cdecl external clib name 'setgroups';

function setuid(uid: TUid): integer;
  cdecl external clib name 'setuid';
function setgid(gid: TGid): integer;
  cdecl external clib name 'setgid';

// changes the root directory of the calling process
function chroot(rootpath: PAnsiChar): integer;
  cdecl external clib name 'chroot';

function DropPriviledges(const UserName: RawUtf8): boolean;
var
  pwnam: PPasswd;
begin
  result := false;
  pwnam := getpwnam(pointer(UserName));
  if (pwnam = nil) or
     ((setgid(pwnam.pw_gid) <> 0) and
      (fpgeterrno <> ESysEPERM)) or
     ((setuid(pwnam.pw_uid) <> 0) and
      (fpgeterrno <> ESysEPERM)) then
    exit;
  result := true;
end;

function ChangeRoot(const FolderName: TFileName): boolean;
begin
  result := (FolderName <> '') and
            (PosixChdir(FolderName) = 0) and
            (chroot('.') = 0);
end;

const
  OS_RUN = {$ifdef OPENBSD} '/var/run' {$else} '/run' {$endif};

function RunUntilSigTerminatedPidFile: TFileName;
var
  crc: cardinal;
begin
  result := RunUntilSigTerminatedPidFileName;
  if result <> '' then
    exit;
  // guess the folder to use for this daemon
  result := RunUntilSigTerminatedPidFilePath;
  if result = '' then
    if FileIsWritable(Executable.ProgramFilePath) then // fpaccess is enough
      result := Executable.ProgramFilePath
    else if FileIsWritable(OS_RUN) then
      result := OS_RUN + '/' // favor tmpfs for transient file
    else
      result := GetSystemPath(spTemp)
  else
    result := IncludeTrailingPathDelimiter(result); // fixed user-supplied path
  // compute the geniune /run/.[ProgramName]-[ProgramFilePathHash].pid name
  crc := RunUntilSigTerminatedPidFileGenuine;
  if (crc = 0) and
     (result = Executable.ProgramFilePath) then // no [ProgramFilePathHash]
    result := Format('%s.%s.pid', [result, Executable.ProgramName])
  else
  begin
    if crc = 0 then // allow several executable instances in several folders
      crc := crc32cHash(RawUtf8(Executable.ProgramFilePath));
    result := Format('%s.%s%x.pid', [result, Executable.ProgramName, crc]);
  end;
  RunUntilSigTerminatedPidFileName := result;
end;

function RunUntilSigTerminatedState: TServiceState;
begin
  if FileExists(RunUntilSigTerminatedPidFile) then
    result := ssRunning
  else
    result := ssStopped;
end;

function RunUntilSigTerminatedForKill(waitseconds: integer): boolean;
var
  pid, pidnew: PtrInt;
  pidfile: TFileName;
  tix: Int64;
begin
  result := false;
  pidfile := RunUntilSigTerminatedPidFile;
  pid := GetInteger(pointer(StringFromFile(pidfile)));
  if (pid <= 0) or
     (pid = PtrInt(FpGetpid)) then
    exit;
  {$ifdef OSLINUX} // BSD does not implement this (yet)
  if IsNotCurrentExeDaemonized(pid) then
    result := DeleteFile(pidfile) // this daemon does not exist any more
  else
  {$endif OSLINUX}
  if fpkill(pid, SIGTERM) <> 0 then  // polite/weak quit failed
  begin
    if fpgeterrno = ESysESRCH then   // ESysESRCH = no such process
      result := DeleteFile(pidfile); // crashed and not restarted -> clean
  end
  else if waitseconds <= 0 then
    result := true // TERM sent and no wait needed
  else
  begin
    tix := GetTickCount64 + waitseconds * MilliSecsPerSec; // need ms resolution
    repeat
      // RunUntilSigTerminated() below should eventually delete the .pid file
      SleepHiRes(10);
      pidnew := GetInteger(pointer(StringFromFile(pidfile)));
      result := (pidnew = 0) or
                (pidnew <> pid); // stopped or restarted
      if result then
        {$ifdef OPENBSD}
        fpExit(0); // avoid "bogus pointer (double free?)" error
        {$else}
        exit;
        {$endif OPENBSD}
    until GetTickCount64 > tix;
    // timeout: murder with finesse
    if {$ifdef OSLINUX}
       IsNotCurrentExeDaemonized(pid) or
       {$endif OSLINUX}
       ((fpkill(pid, SIGKILL) <> 0) and
        (fpgeterrno = ESysESRCH)) then
      DeleteFile(pidfile); // process crashed and not reboot -> clean
  end;
end;

procedure CleanAfterFork;
begin
  fpUMask(0); // reset file mask
  chdir('/'); // avoid locking current directory
  Close(input);
  AssignFile(input, '/dev/null');
  ReWrite(input);
  Close(output);
  AssignFile(output, '/dev/null');
  ReWrite(output);
  Close({$ifdef FPC} stderr {$else} ErrOutput {$endif});
end;

procedure RunUntilSigTerminated(daemon: TObject; dofork: boolean;
  const start, stop: TThreadMethod; const onlog: TSynLogProc;
  const servicename: RawUtf8);
var
  pid, sid: TPID;
  pidfilename: TFileName;
  s: AnsiString;
const
  TXT: array[boolean] of TShort7 = ('run', 'fork');
begin
  SynDaemonIntercept(onlog);
  if dofork then
  begin
    pidfilename := RunUntilSigTerminatedPidFile;
    pid := GetInteger(pointer(StringFromFile(pidfilename)));
    if pid > 0 then
      if (fpkill(pid, 0) = 0) or
         not DeleteFile(pidfilename) then
        EOSException.RaiseFmt(daemon,
          'CommandLine Fork failed: %s is already forked as pid=%d',
          [Executable.ProgramName, PtrInt(pid)]);
    pid := fpFork;
    if pid < 0 then
      EOSException.RaiseFmt(daemon, 'CommandLine Fork failed', []);
    if pid > 0 then  // main program - just terminate
      fpExit(0);     // need to kill the parent process especially
                     // to avoid "bogus pointer (double free?)" error on OpenBSD
    // clean forked instance
    sid := fpSetSID;
    if sid < 0 then // new session (process group) created?
      EOSException.RaiseFmt(daemon, 'CommandLine SetSID failed', []);
    CleanAfterFork;
    // create local .[Executable.ProgramName].pid file
    pid := fpgetpid;
    str(pid, s);
    FileFromString(s, pidfilename);
  end;
  try
    if Assigned(onlog) then
      onlog(sllNewRun, 'Start % /% %',
        [servicename, TXT[dofork], Executable.Version.DetailedOrVoid], nil);
    Start;
    if GetCurrentThreadID = MainThreadID then
      while SynDaemonTerminated = 0 do
        CheckSynchronize(100)
    {$ifdef FPC} // SynDaemonTerminated is a function on Delphi POSIX
    else if Assigned(OsWaitOnValue) then // use clean futex on Linux to wait
      OsWaitOnValue(@SynDaemonTerminated, 0, INFINITE)
    {$endif FPC}
    else
      while SynDaemonTerminated = 0 do
        SleepHiRes(100);
  finally
    if Assigned(onlog) then
      onlog(sllNewRun, 'Stop /% from Sig=%',
        [TXT[dofork], SynDaemonTerminated], nil);
    try
      Stop;
    finally
      if dofork and
         (pidfilename <> '') then
      begin
        DeleteFile(pidfilename);
        if Assigned(onlog) then
          onlog(sllTrace, 'RunUntilSigTerminated: deleted file %',
            [pidfilename], nil);
      end;
    end;
  end;
end;

type
  // stack-allocated storage for RunBuildEnv() child environment pointers
  TRunEnv = array[0..511] of PUtf8Char; // max 512 environment variables

// compute the child environment pointers from Windows-layout env pairs
// - to be called before fork(), since it may not be fork-safe
// - returns false on too many environment variables
// - returns true and envpp=nil to reuse the current process environment,
// or envpp<>nil pointing to e[] entries (values from env and current envp)
function RunBuildEnv(const env: TRunArg; options: TRunOptions;
  var e: TRunEnv; out envpp: PPUtf8Char): boolean;
var
  cur: PPUtf8Char;
  P: PUtf8Char;
  n: PtrInt;
begin
  envpp := pointer(envp); // Delphi POSIX uses wrongly a PWideChar here
  if env <> '' then
  begin
    result := false; // -ESysE2BIG on too many variables
    n := 0;
    if (roEnvAddExisting in options) and
       (envpp <> nil) then
    begin
      cur := envpp;
      while cur^ <> nil do
      begin
        if PosChar(cur^, #10) = nil then
        begin
          // filter to add only single-line variables
          if n = high(e) - 1 then
            exit;
          e[n] := cur^;
          inc(n);
        end;
        inc(cur);
      end;
    end;
    P := pointer(env); // env follows Windows layout 'n1=v1'#0'n2=v2'#0#0
    while P^ <> #0 do
    begin
      if n = high(e) - 1 then
        exit;
      e[n] := P; // makes POSIX compatible
      inc(n);
      inc(P, StrLen(P) + 1);
    end;
    e[n] := nil; // end with null
    envpp := @e;
  end;
  result := true;
end;

function RunFork: TPID; {$ifdef HASINLINE} inline; {$endif}
begin
  // vfork is required with libc on BSD/SunOS - as FPC RTL POpen_internal()
  {$if (defined(BSD) or defined(SUNOS)) and defined(FPC_USE_LIBC)}
  result := FpvFork;
  {$else}
  result := FpFork;
  {$ifend}
end;

function RunInternal(args: PPAnsiChar; waitfor: boolean; const env: TRunArg;
  options: TRunOptions): integer;
var
  pid: TPID;
  e: TRunEnv;
  envpp: PPUtf8Char;
begin
  // prepare the child environment before fork() for fork-safety
  if not RunBuildEnv(env, options, e, envpp) then
  begin
    result := -ESysE2BIG;
    exit;
  end;
  pid := RunFork;
  if pid < 0 then
  begin
    // fork failed
    result := -1;
    exit;
  end;
  if pid = 0 then
  begin
    // we are in child process -> switch to new executable
    if not waitfor then
      // don't share the same console
      CleanAfterFork;
    FpExecve(args^, args, envpp);
    FpExit(127);
  end;
  if waitfor then
  begin
    result := WaitProcess(pid);
    if result = 127 then
      // execv() failed in child process
      result := -result;
  end
  else
    // fork success (don't wait for the child process to fail)
    result := 0;
end;

function RunProcess(const path, arg1: TRunArg; waitfor: boolean;
  const arg2, arg3, arg4, arg5, env: TRunArg; options: TRunOptions): integer;
var
  a: array[0..6] of PAnsiChar; // assume no UNICODE on POSIX, i.e. as TFileName
begin
  a[0] := pointer(path);
  a[1] := pointer(arg1);
  a[2] := pointer(arg2);
  a[3] := pointer(arg3);
  a[4] := pointer(arg4);
  a[5] := pointer(arg5);
  a[6] := nil; // end pointer list with null
  result := RunInternal(@a, waitfor, env, options);
end;

function RunCommand(const cmd: TRunArg; waitfor: boolean;
  const env: TRunArg; options: TRunOptions; parsed: PParseCommands): integer;
var
  temp: RawUtf8;
  err: TParseCommands;
  a: TParseCommandsArgs;
begin
  err := ParseCommandArgs(cmd, @a, nil, @temp);
  if parsed <> nil then
    parsed^ := err;
  if err = [] then
    // no need to spawn the shell for simple commands
    result := RunInternal(@a, waitfor, env, options)
  else if err * PARSECOMMAND_ERROR <> [] then
    // no system call for clearly invalid command line
    result := -ESysEPERM
  else
  begin
    // execute complex commands via the shell
    a[0] := pointer(GetSystemShell);
    a[1] := '-c';
    a[2] := pointer(cmd);
    a[3] := nil;
    result := RunInternal(@a, waitfor, env, options);
  end;
end;

// retrieve the PATH= value from the environment to be passed to execve()
// - i.e. from the RunBuildEnv() output, or the current environment
function RunEnvPath(envpp: PPUtf8Char): RawUtf8;
var
  p: PPUtf8Char;
begin
  FastAssignNew(result);
  p := envpp;
  if p = nil then
    p := pointer(envp);
  if p <> nil then
    while p^ <> nil do
    begin
      // keep the last PATH=, so explicit env values override inherited ones
      if IdemPChar(p^, 'PATH=') then
        FastSetString(result, p^ + 5, StrLen(p^ + 5));
      inc(p);
    end;
end;

// search the supplied PATH for a command name, as a shell would
// - a name which already contains a / is returned as-is (absolute/relative)
// - returns '' if name was not found in the pathenv folders
function RunSearchPath(name: PAnsiChar; const pathenv: RawUtf8): RawUtf8;
var
  p, s: PUtf8Char;
begin
  if name <> nil then
    if PosChar(PUtf8Char(name), '/') <> nil then
    begin
      // a supplied path is used as-is, with no $PATH lookup - as a shell would
      FastSetString(result, name, StrLen(name));
      exit;
    end;
  p := pointer(pathenv);
  if (p <> nil) and
     (name <> nil) then
    repeat
      s := p;
      while not (s^ in [#0, ':']) do
        inc(s);
      if s <> p then
      begin
        FastSetString(result, p, s - p);
        result := result + '/' + RawUtf8(name);
        if fpaccess(pointer(result), X_OK) = 0 then
          exit; // found an executable file with this name
      end;
      if s^ = #0 then
        break;
      p := s + 1;
    until false;
  FastAssignNew(result); // not found: caller would fallback to the shell
end;

{ TExternalProcess }

{$ifdef FPCLINUX} // direct syscall: no glibc 2.34 dependency
  {$if defined(CPUINTEL) or defined(CPUARM) or defined(CPUAARCH64)}
const
  {$define HASCLOSERANGE}
  {$ifdef CPUARM}
  syscall_nr_close_range = syscall_nr_base + 436; // older ARM OABI support
  {$else}
  syscall_nr_close_range = 436;
  {$endif}
  // not defined by all FPC RTL versions/architectures
  {$if not declared(syscall_nr_pipe2)}
    {$ifdef CPUX64}     syscall_nr_pipe2 = 293;                   {$endif}
    {$ifdef CPUX86}     syscall_nr_pipe2 = 331;                   {$endif}
    {$ifdef CPUARM}     syscall_nr_pipe2 = syscall_nr_base + 359; {$endif}
    {$ifdef CPUAARCH64} syscall_nr_pipe2 = 59;                    {$endif}
  {$ifend}
  {$ifend}
{$endif FPCLINUX}

{$ifdef OSBSD} // FreeBSD 8+, OpenBSD 3.5+, NetBSD 3+
procedure closefrom(lowfd: cint);
  cdecl; external clib name 'closefrom';
{$endif OSBSD}

const
  // same values on Linux, BSD and MacOS - not defined by the RTL on Linux
  FCNTL_DUPFD   = 0;
  FCNTL_CLOEXEC = 1;
  {$ifdef DELPHIPOSIX}
  F_SETFL = 4;
  POLLOUT = 4;
  {$endif DELPHIPOSIX}

procedure CloseValid(var fd: cint);
begin
  if fd < 0 then
    exit;
  fpclose(fd);
  fd := -1;
end;

procedure CloseValids(const fd: array of pcint);
var
  i: PtrInt;
begin
  for i := 0 to high(fd) do
    CloseValid(fd[i]^);
end;

// set close-on-exec, and move a descriptor above stdin/stdout/stderr, so that
// the dup2() calls in the child process won't overlap: the parent may have
// closed its own standard descriptors, e.g. as a daemon
function EnsureCloseOnExec(fd: cint): cint;
begin
  result := fd;
  if fd < 0 then
    exit;
  if fd > 2 then
  begin
    {$ifndef OSLINUX} // O_CLOEXEC is set at creation on Linux
    fpfcntl(fd, F_SETFD, FCNTL_CLOEXEC);
    {$endif OSLINUX}
    exit;
  end;
  result := fpfcntl(fd, FCNTL_DUPFD, 3);
  if result >= 0 then
    fpfcntl(result, F_SETFD, FCNTL_CLOEXEC);
  fpclose(fd);
end;

// create a pipe with close-on-exec, to be inherited only via dup2()
function NewPipe(var fd: TFilDes): boolean;
begin
  fd[0] := -1;
  fd[1] := -1;
  // without pipe2() e.g. on MacOS, there is a race window with any concurrent
  // fork() by another library - but our own children close all their
  // inherited descriptors anyway
  {$ifdef OSLINUX}
  {$ifdef FPC}
  result := Do_SysCall(syscall_nr_pipe2, TSysParam(@fd), O_CLOEXEC) = 0;
  {$else}
  result := pipe2(@fd, O_CLOEXEC) = 0; // Delphi POSIX has no syscall
  {$endif FPC}
  {$else}
  result := fppipe(fd) = 0;
  {$endif OSLINUX}
  if not result then
    exit;
  fd[0] := EnsureCloseOnExec(fd[0]);
  fd[1] := EnsureCloseOnExec(fd[1]);
  result := (fd[0] >= 0) and
            (fd[1] >= 0);
end;

function OpenNull(mode: cint = O_RDONLY): cint;
begin
  result := EnsureCloseOnExec(FpOpen('/dev/null',
              mode {$ifdef OSLINUX} or O_CLOEXEC {$endif}));
end;

// close all descriptors >= lowfd, in the child process
procedure CloseDescriptorsFrom(lowfd, maxfd: cint);
begin
  {$ifdef HASCLOSERANGE}
  if Do_SysCall(syscall_nr_close_range, TSysParam(lowfd),
       TSysParam($ffffffff), 0) = 0 then
    exit; // Linux 5.9+
  {$endif HASCLOSERANGE}
  {$ifdef OSBSD}
  closefrom(lowfd);
  {$else}
  while lowfd < maxfd do
  begin
    fpclose(lowfd);
    inc(lowfd);
  end;
  {$endif OSBSD}
end;

function MaxDescriptors: cint;
begin
  result := GetFileOpenLimit; // -1 on Delphi POSIX
  if (result <= 0) or
     (result > 1 shl 20) then
    result := 1 shl 20; // reasonable upper limit
end;

{$ifdef HASCLOSERANGE}
var
  CloseRangeState: integer; // 0 = not tested yet, 1 = available, 2 = missing

function CloseRangeAvailable: boolean;
begin
  if CloseRangeState = 0 then
    // nothing to close so far in the table, but ENOSYS before Linux 5.9
    if Do_SysCall(syscall_nr_close_range, TSysParam($fffffffe),
         TSysParam($fffffffe), 0) = 0 then
      CloseRangeState := 1
    else
      CloseRangeState := 2;
  result := CloseRangeState = 1;
end;
{$endif HASCLOSERANGE}

// upper bound of the opened descriptors, for the closing loop of the child
// - without closefrom() nor close_range(), e.g. on MacOS, Linux < 5.9 or
// Delphi POSIX, a loop up to RLIMIT_NOFILE costs 118ms per execution with
// 524288 descriptors, as set by TPollSockets from the hard limit
// - descriptors opened by other threads until fork() take the lowest free
// numbers, so should be within the margin
function ChildMaxDescriptor: cint;
{$ifdef OSBSD}
begin
  result := 0; // not used with closefrom()
end;
{$else}
var
  d: pDir;
  e: pDirent;
  fd, n: integer;
begin
  result := MaxDescriptors;
  {$ifdef HASCLOSERANGE}
  if CloseRangeAvailable then
    exit;
  {$endif HASCLOSERANGE}
  d := fpOpendir(PAnsiChar({$ifdef OSLINUX}'/proc/self/fd'{$else}'/dev/fd'{$endif}));
  if d = nil then
    exit; // e.g. no /proc mounted
  fd := -1;
  repeat
    e := FpReaddir(d^);
    if e = nil then
      break;
    if AnsiChar(e.d_name[0]) in ['0'..'9'] then
    begin
      n := GetCardinal(@e.d_name[0]);
      if n > fd then
        fd := n;
    end;
  until false;
  FpClosedir(d^);
  if (fd >= 0) and
     (fd + 65 < result) then
    result := fd + 65; // margin of 64 descriptors
end;
{$endif OSBSD}

function TExternalProcess.DoStart(const cmd: TRunArg; const args: array of TRunArg;
  const env: TRunArg; const wrkdir: TFileName; options: TRunOptions;
  withthread: boolean): boolean;
var
  i: PtrInt;
  pid, nul, maxfd, e, childrep: cint;
  n: ssize_t;
  inp, outp, errp, rep, wake: TFilDes;
  err: TParseCommands;
  a: TParseCommandsArgs;
  temp, path, wdir: RawUtf8;
  ev: TRunEnv;
  envpp: PPUtf8Char;
  nomask: TSigSet;
  dfl: SigactionRec;
  nullin, nullerr: boolean;

  function ChildRedirect: boolean;
  begin
    result := false;
    if roStdinPipe in options then
    begin
      if fpdup2(inp[0], 0) < 0 then
        exit;
    end
    else if nullin and
            (fpdup2(nul, 0) < 0) then
      exit;
    if fpdup2(outp[1], 1) < 0 then
      exit;
    if roStderrPipe in options then
    begin
      if fpdup2(errp[1], 2) < 0 then
        exit;
    end
    else if roStderrMerge in options then
    begin
      if fpdup2(1, 2) < 0 then
        exit;
    end
    else if nullerr and
            (fpdup2(nul, 2) < 0) then
      exit;
    result := true;
  end;

  procedure CloseAll;
  begin
    CloseValids([@inp[0], @inp[1], @outp[0], @outp[1], @errp[0], @errp[1],
                 @rep[0], @rep[1], @wake[0], @wake[1], @nul]);
  end;

begin
  result := false;
  fState := epsFailed; // until proven otherwise
  fOptions := options;
  // prepare the whole execution context before fork(): heap allocations
  // are not fork-safe in a multi-threaded process
  if not RunBuildEnv(env, options, ev, envpp) then
    exit; // too many environment variables
  a[0] := nil;
  if cmd <> '' then
  begin
    err := ParseCommandArgs(cmd, @a, nil, @temp);
    if err = [] then
    begin
      // no need to spawn the shell for simple commands - but resolve the
      // executable as a shell would, from the PATH= actually supplied to
      // execve(), and fallback to the shell if not found (e.g. for a
      // shell built-in like "exit")
      path := RunSearchPath(a[0], RunEnvPath(envpp));
      if path <> '' then
        a[0] := pointer(path)
      else
        err := [pcHasShellVariable]; // let the shell handle it below
    end
    else if err * PARSECOMMAND_ERROR <> [] then
      exit; // no system call for clearly invalid command line
    if err <> [] then
    begin
      // execute complex commands via the shell
      path := GetSystemShell;
      a[0] := pointer(path);
      a[1] := '-c';
      a[2] := pointer(cmd);
      a[3] := nil;
    end;
  end
  else
  begin
    // explicit arguments: no parsing, no shell, but search the env PATH
    if length(args) > high(a) then
      exit;
    path := RunSearchPath(pointer(args[0]), RunEnvPath(envpp));
    if path = '' then
      exit; // not found
    a[0] := pointer(path);
    for i := 1 to high(args) do
      if args[i] = '' then
        a[i] := @NULCHAR // a void argument is not the end of argv[]
      else
        a[i] := pointer(args[i]);
    a[length(args)] := nil;
  end;
  wdir := RawUtf8(wrkdir);
  // create all the descriptors with close-on-exec
  nul := -1;
  inp[0] := -1;
  inp[1] := -1;
  errp[0] := -1;
  errp[1] := -1;
  rep[0] := -1;
  rep[1] := -1;
  wake[0] := -1;
  wake[1] := -1;
  outp[0] := -1;
  outp[1] := -1;
  nullin := (roStdinNull in options) and
            not (roStdinPipe in options);
  nullerr := (roStderrNull in options) and
             (options * [roStderrPipe, roStderrMerge] = []);
  if nullerr then
    if nullin then
      nul := OpenNull(O_RDWR)
    else
      nul := OpenNull(O_WRONLY)
  else if nullin then
    nul := OpenNull;
  if not NewPipe(outp) or
     ((roStdinPipe in options) and
      not NewPipe(inp)) or
     ((nullin or nullerr) and
      (nul < 0)) or
     ((roStderrPipe in options) and
      not NewPipe(errp)) or
     ((fStdinPosition <> 0) and
      ((inp[1] < 0) or
       (fpfcntl(inp[1], F_SETFL, O_NONBLOCK) < 0))) or
     not NewPipe(rep) or
     (withthread and
      not NewPipe(wake)) then
  begin
    CloseAll;
    exit;
  end;
  if roStdinPipe in options then
    SigPipeIntercept; // Write() should return false, not raise SIGPIPE
  maxfd := ChildMaxDescriptor; // after all our own descriptors were opened
  fpsigemptyset(nomask);
  FillCharFast(dfl, SizeOf(dfl), 0); // SIG_DFL = nil handler on all systems
  {$if defined(OSANDROID) and not defined(FPC)}
  pid := fpvfork; // bionic fork() runs pthread_atfork() handlers - see fpvfork
  {$else}
  pid := RunFork;
  {$ifend}
  if pid = 0 then
  begin
    // we are in the child process: only low-level fork/vfork-safe syscalls
    // until execve(), sending errno to the parent on any failure - and no
    // write to the parent variables, which are shared after vfork()
    childrep := rep[1];
    if (fpsigprocmask(SIG_SETMASK, @nomask, nil) = 0) and // as RTL fpSystem
       (fpsigaction(SIGPIPE, @dfl, nil) = 0) and // as set by SigPipeIntercept
       (fpsetsid >= 0) and // new session/group, so the group can be signaled
       ChildRedirect and
       ((rep[1] = 3) or
        ((fpdup2(rep[1], 3) >= 0) and
         (fpfcntl(3, F_SETFD, FCNTL_CLOEXEC) >= 0))) then
    begin
      childrep := 3;
      CloseDescriptorsFrom(4, maxfd); // don't leak any descriptor of this process
      if (wdir = '') or
         (FpChdir(pointer(wdir)) = 0) then
        FpExecve(a[0], @a, envpp);
    end;
    e := fpgeterrno;
    fpwrite(childrep, @e, SizeOf(e));
    FpExit(127);
  end;
  // in the parent process: close the descriptors of the child
  CloseValids([@inp[0], @outp[1], @errp[1], @rep[1], @nul]);
  if pid < 0 then
  begin
    CloseAll; // fork failed
    exit;
  end;
  // wait for execve() to succeed (EOF on close-on-exec) or fail (errno)
  repeat
    n := fpread(rep[0], @e, SizeOf(e));
  until (n >= 0) or
        (fpgeterrno <> ESysEINTR);
  CloseValid(rep[0]);
  if n <> 0 then
  begin
    // execve() or a previous call failed: reap the child, and abort
    repeat
    until (fpWaitPid(pid, nil, 0) >= 0) or
          (fpgeterrno <> ESysEINTR);
    CloseAll;
    exit;
  end;
  fPid := pid;
  fStdin := inp[1];
  fStdout := outp[0];
  fStderr := errp[0];
  fWakeUpRead := wake[0];
  fWakeUpWrite := wake[1];
  fState := epsRunning;
  result := true;
end;

{$if defined(OSLINUX) or defined(OSDARWIN) or defined(OSFREEBSD)}
  {$define HASWAITID} // not validated on other systems
{$ifend}

{$ifdef HASWAITID}

const
  // waitid() is not defined by the FPC RTL
  {$ifdef OSFREEBSD}
  WAITID_P_PID   = 0;
  WAITID_WEXITED = $10;
  WAITID_WNOWAIT = 8;
  {$else}
  WAITID_P_PID   = 1;
  WAITID_WEXITED = 4;
  WAITID_WNOWAIT = {$ifdef OSDARWIN} $20 {$else} $01000000 {$endif};
  {$endif OSFREEBSD}
  // siginfo_t starts with si_signo, si_errno, si_code, then si_pid, si_uid,
  // si_status as integers - after some padding on Linux 64-bit
  SIGINFO_CODE   = 2;
  SIGINFO_STATUS = {$if defined(OSLINUX) and defined(CPU64)} 6 {$else} 5 {$ifend};

{$ifdef FPC}
function fpwaitid(idtype, id: cint; info: pointer; options: cint): cint;
{$ifdef OSLINUX}
begin
  result := Do_SysCall(syscall_nr_waitid, idtype, id, TSysParam(info), options,
    {rusage*=}0);
end;
{$else}
  cdecl external clib name 'waitid';
{$endif OSLINUX}
{$endif FPC}

// get the exit code of an ended child with no reaping: its zombie keeps
// its pid, so its process group number, from being reused
// - returns 1 if ended, 0 if still running, -1 on error
function ChildEndedNoReap(pid: cint; var exitcode: integer): integer;
var
  info: array[0 .. 31] of cint; // siginfo_t is up to 128 bytes
begin
  FillCharFast(info, SizeOf(info), 0);
  repeat
    result := fpwaitid({$ifdef FPC} WAITID_P_PID, {$endif}
      pid, @info, WNOHANG or WAITID_WEXITED or WAITID_WNOWAIT);
  until (result >= 0) or
        (fpgeterrno <> ESysEINTR);
  if result < 0 then
    exit;
  case info[SIGINFO_CODE] of // MacOS may also notify a stopped process
    1: // CLD_EXITED
      exitcode := info[SIGINFO_STATUS];
    2, 3: // CLD_KILLED, CLD_DUMPED
      exitcode := -info[SIGINFO_STATUS]; // as RTL WaitProcess()
  else
    exit; // result = 0 = still running
  end;
  result := 1;
end;

{$endif HASWAITID}

function TExternalProcess.DoReap: boolean;
var
  r, status: cint;
begin
  fSafe.Lock;
  try
    {$ifdef HASWAITID}
    if (fState = epsRunning) and
       (roCloseChildren in fOptions) then
    begin
      // don't reap yet: DoClose will kill the process group of this zombie
      r := ChildEndedNoReap(fPid, fExitCode);
      if r <> 0 then
      begin
        if r > 0 then
          SetFlag(fZombie);
        fState := epsExited; // r < 0 e.g. ECHILD if SIGCHLD = SIG_IGN
      end;
    end
    else
    {$endif HASWAITID}
    if fState = epsRunning then
    begin
      repeat
        r := fpWaitPid(fPid, @status, WNOHANG); // 0 = no state change
      until (r >= 0) or
            (fpgeterrno <> ESysEINTR);
      if r = cint(fPid) then
      begin
        if wifexited(status) then // as RTL WaitProcess()
          fExitCode := wexitstatus(status)
        else
          fExitCode := -status;
        fState := epsExited;
      end
      else if r < 0 then
        fState := epsExited; // e.g. ECHILD if SIGCHLD = SIG_IGN
    end;
    result := fState <> epsRunning;
  finally
    fSafe.UnLock;
  end;
end;

procedure TExternalProcess.DoSignal(hard: boolean);
const
  SIG: array[boolean] of cint = (SIGTERM, SIGKILL);
begin
  fSafe.Lock;
  try
    if fState = epsRunning then // never signal a reaped (maybe reused) pid
      // the child did setsid: signal its whole process group so that even
      // grand-children (e.g. spawned by a shell) won't leak as orphans
      if fpkill(-cint(fPid), SIG[hard]) <> 0 then
        fpkill(cint(fPid), SIG[hard]);
  finally
    fSafe.UnLock;
  end;
end;

function TExternalProcess.DoPump(timeoutms: integer): integer;
var
  p: array[0 .. 3] of TPollFD;
  n, i: PtrInt;
  r: ssize_t;
  fd: cint;
  buf: TBuffer64K;

  procedure Add(h: cint; events: integer = POLLIN or POLLPRI);
  begin
    p[n].fd := h;
    p[n].events := events;
    p[n].revents := 0;
    inc(n);
  end;

begin
  n := 0;
  if fStdout >= 0 then
    Add(fStdout);
  if fStderr >= 0 then
    Add(fStderr);
  if n = 0 then
  begin
    SetFlag(fOutputEof);
    exit(-1);
  end;
  if fWakeUpRead >= 0 then
    Add(fWakeUpRead);
  if fStdinPosition <> 0 then
    Add(fStdin, POLLOUT);
  result := 0;
  if FpPoll(@p, n, timeoutms) <= 0 then
    exit; // timeout or EINTR
  for i := 0 to n - 1 do
    if p[i].revents <> 0 then
    begin
      fd := p[i].fd;
      if (fStdinPosition <> 0) and
         (fd = fStdin) then
        PumpStdin
      else if fd = fWakeUpRead then
        fpread(fd, @buf, 16) // from DoWakeUp: the caller checks fTerminated
      else
      begin
        if p[i].revents and (POLLIN or POLLPRI) <> 0 then
          r := fpread(fd, @buf, SizeOf(buf))
        else
          r := 0; // HUP/ERR/NVAL with nothing to read = closed by the child
        if r > 0 then
        begin
          DoOutput(@buf, r, fd = fStderr);
          inc(result, r);
        end
        else if (r = 0) or
                (fpgeterrno <> ESysEINTR) then
          if fd = fStdout then
            CloseValid(fStdout)
          else
            CloseValid(fStderr);
      end;
    end;
  if (fStdout < 0) and
     (fStderr < 0) then
  begin
    if fStdinPosition <> 0 then
      EndStdinContent;
    SetFlag(fOutputEof);
    if result = 0 then
      result := -1;
  end;
end;

function TExternalProcess.DoWriteSome(p: pointer; len: integer): integer;
begin
  result := fpwrite(fStdin, p, len);
  if (result < 0) and
     (fpgeterrno in [ESysEAGAIN, ESysEINTR]) then
    result := 0;
end;

function TExternalProcess.DoWrite(p: pointer; len: PtrInt): boolean;
var
  w: ssize_t;
begin
  result := false;
  if fStdin < 0 then
    exit;
  while len > 0 do
  begin
    w := fpwrite(fStdin, p, len);
    if w < 0 then
      if fpgeterrno = ESysEINTR then
        continue
      else
        exit; // e.g. EPIPE if the process ended
    inc(PByte(p), w);
    dec(len, w);
  end;
  result := true;
end;

procedure TExternalProcess.DoCloseStdin;
begin
  CloseValid(fStdin);
end;

procedure TExternalProcess.DoClose;
begin
  if IsSet(fZombie) then
  begin
    // roCloseChildren: the zombie kept its process group number
    SetFlag(fZombie, false);
    fpkill(-cint(fPid), SIGKILL); // kill any child still running
    repeat
    until (fpWaitPid(fPid, nil, 0) >= 0) or // eventually reap the process
          (fpgeterrno <> ESysEINTR);
  end;
  CloseValids([@fStdin, @fStdout, @fStderr, @fWakeUpRead, @fWakeUpWrite]);
end;

procedure TExternalProcess.DoWakeUp;
var
  b: byte;
begin
  b := 0;
  if fWakeUpWrite >= 0 then
    fpwrite(fWakeUpWrite, @b, 1);
end;

function RunRedirect(const cmd: TRunArg; exitcode: PInteger;
  const onoutput: TOnRedirect; waitfordelayms: cardinal; setresult: boolean;
  const env: TRunArg; const wrkdir: TFileName; options: TRunOptions): RawByteString;
var
  p: TExternalProcess;
begin
  FastAssignNew(result);
  if exitcode <> nil then
    exitcode^ := -1; // if not executed or aborted
  p := TExternalProcess.Create;
  try
    p.fOnOutput := onoutput;
    if p.DoStart(cmd, [], env, wrkdir,
         options - [roStdinPipe, roStderrPipe, roCloseChildren],
         {withthread=}false) then
      result := p.Redirect(waitfordelayms, setresult, exitcode);
  finally
    p.Free;
  end;
end;


{ ****************** Gather Operating System Information }

{$ifdef OSANDROID}

function GetSmbEfiMem: RawByteString;
begin
  FastAssignNew(result);
end;

const
  get_nprocs = 1; // at least one core

{$endif OSANDROID}

{$ifdef OSLINUX}

function get_nprocs: integer; // fallback on limited /proc/cpuinfo content
  cdecl external clib name 'get_nprocs';
// note: get_nprocs = sysconf(_SC_NPROCESSORS_ONLN) with the glibc
//       and both do read /sys/devices/system/cpu/online = '0..19'

procedure SetLinuxDistrib(const release: RawUtf8);
var
  distrib: TOperatingSystem;
  rel, dist: RawUtf8;
begin
  rel := LowerU(release);
  for distrib := osArch to pred(osAndroid) do
  begin
    dist := LowerU(OS_NAME[distrib]);
    if PosEx(dist, rel) > 0 then
    begin
      OS_KIND := distrib;
      break;
    end;
  end;
end;

{$ifndef NOPATCHRTL}
function clock_gettime_c(clk_id: clockid_t; tp: ptimespec): cint;
begin
  // FPC only knows the regular clocks: convert to the *_FAST version
  case clk_id of
    // 1 ms resolution is good enough for milliseconds-based RTL functions
    CLOCK_REALTIME:
      clk_id := CLOCK_REALTIME_FAST;
    CLOCK_MONOTONIC:
      clk_id := CLOCK_MONOTONIC_FAST;
    // no CLOCK_MONOTONIC_RAW redirect because it doesn't match CLOCK_MONOTONIC
    // and cthreads.pp forces pthread_condattr_setclock(CLOCK_MONOTONIC_RAW)
  end;
  // it is much faster to not use the Linux syscall but the libc vDSO call
  result := clock_gettime(clk_id, tp);
end;

function gettimeofday_c(tp: ptimeval; tzp: ptimezone): cint;
begin
  // it is much faster to not use the Linux syscall but the libc vDSO call
  result := gettimeofday(tp, tzp);
end;

function fpc_time(var tloc: TTime): TTime; external name 'FPC_SYSC_TIME';

function fptime_c(tloc : pTime_t): Time_t; // = 'FPC_SYSC_TIME'
var
  r: TTimeSpec;
begin
  // it is much faster to not use the Linux syscall but the libc vDSO call
  clock_gettime(CLOCK_REALTIME_FAST, @r);
  result := r.tv_sec;
  if tloc <> nil then
    tloc^ := result;
end;
{$endif NOPATCHRTL}

function GetSmbEfiMem: RawByteString;
var
  efi, addr: RawUtf8;
  xaddr: cardinal;
begin
  // retrieve raw EFI information from systab
  FastAssignNew(result);
  efi := StringFromFileNoSize('/sys/firmware/efi/systab');
  if efi = '' then
    efi := StringFromFileNoSize('/proc/efi/systab'); // old Linux<2.6.6
  if efi = '' then
    exit;
  FindNameValue(pointer(efi), 'SMBIOS', addr);
  xaddr := ParseHex0x(pointer(addr));
  if xaddr <> 0 then
    result := ReadSystemMemory(xaddr, 32); // 32 bytes is enough
end;

// on Android, /sys/class/net is not readable from the standard user :(
function _GetSystemMacAddress: TRawUtf8DynArray;
var
  SR: TSearchRec;
  fn: ShortString;
  fnl: AnsiChar;
  f: RawUtf8;
begin
  result := nil;
  if FindFirst('/sys/class/net/*', faDirectory, SR) <> 0 then
    exit;
  repeat
    _toUtf8(SR.Name, f); // explicit for Delphi POSIX
    if (f <> 'lo') and
       not IdemPChar(pointer(f), 'DOCKER') and
       SearchRecValidFolder(SR) then
    begin
      fn := '/sys/class/net/';
      AppendShortAnsi7String(f, fn);
      fnl := fn[0];
      AppendShort('/flags'#0, fn);
      LoadProcFileTrimed(@fn[1], f);
      if (length(f) > 2) and // e.g. '0x40' or '0x1043'
         (ParseHex0x(pointer(f)) and {IFF_LOOPBACK:}8 = 0) then
      begin
        fn[0] := fnl;
        AppendShort('/address'#0, fn);
        LoadProcFileTrimed(@fn[1], f);
        if f <> '' then
          _addutf8(result, f);
      end;
    end;
  until FindNext(SR) <> 0;
  FindClose(SR);
end;

{$endif OSLINUX}

procedure TrimDualSpaces(var s: RawUtf8); forward;

{$ifdef OSLINUXANDROID}

var
  _BiosInfoText, _BiosInfoHardwareFromCpuInfo, _CpuInfoFeatures: RawUtf8;
  _CpuCores, _CpuSockets: cardinal;
  _CpuSocketsMask: TCpuSets;

{$ifdef FPC}
function CpuThreads: cardinal;
var
  tmp: TCpuSet; // up to 1024 cores - no need to fill with zero first
begin
  // very fast syscall to retrieve the current number of active cores
  result := Do_SysCall(syscall_nr_sched_getaffinity, 0, SizeOf(tmp), PtrUInt(@tmp));
  if integer(result) > 0 then
    // syscall returned the number of set bytes
    result := GetBitsCount(tmp, result shl 3) // may use SSE4.2 popcnt
  else
    // on syscall failure, fallback to /proc/cpuinfo or get_nprocs
    result := SystemInfo.dwNumberOfProcessors;
end;
{$else}
function CpuThreads: cardinal; // static fallback for Delphi for Linux
begin
  result := SystemInfo.dwNumberOfProcessors; // from /proc/cpuinfo or get_nprocs
end;
{$endif FPC}

function ReadCpuInfo: PUtf8Char; // read slow /proc/cpuinfo and return modname
var
  modname, modnum, beg, cache, cpuinfo: PUtf8Char;
  procid, phyid, phyndx, cacheshr, threads: integer;
  phy: TIntegerDynArray;
  {$ifdef CPUARM3264}
  act, aci: TIntegerDynArray;
  temparm: ShortString;
  i: PtrInt;
  {$endif CPUARM3264}
begin
  CpuInfoLinux := StringFromFileNoSize('/proc/cpuinfo'); // too big for LoadProcFile
  modname := nil;
  modnum := nil;
  cache := nil;
  _CpuSockets := 0;
  procid := -1;
  cpuinfo := pointer(CpuInfoLinux);
  while cpuinfo <> nil do
  begin
    beg := cpuinfo;
    cpuinfo := GotoNextLine(cpuinfo);
    case IdemPChars(beg, 'PROCESSOR'#0'MODEL NAME'#0'MODEL'#0'FEATURES'#0'FLAGS'#0 +
      'HARDWARE'#0'SERIAL'#0'CACHE SIZE'#0'CPU CORES'#0'PHYSICAL ID'#0) of
    0:
      if beg^ <> 'P' then
      begin
        // loop over all "processor : 0 .. 1 .. 2" lines to count the CPUs
        inc(SystemInfo.dwNumberOfProcessors);
        procid := ParseInt(beg);
        if procid >= integer(SystemInfo.dwNumberOfProcessors) then
          procid := -1; // paranoid
      end
      else if modname = nil then
        modname := ParseLine(beg); // Processor : ARMv7
    1:
      if modname = nil then
        modname := ParseLine(beg);
    2:
      if modnum = nil then
        modnum := ParseLine(beg);
    3, 4:
      if _CpuInfoFeatures = '' then
        _CpuInfoFeatures := ParseLine(beg);
    5:
      if _BiosInfoHardwareFromCpuInfo = '' then
        _BiosInfoHardwareFromCpuInfo := ParseLine(beg);
    6:
      if _Smbios[sbiSerial] = '' then
        _Smbios[sbiSerial] := LowerU(TrimU(ParseLine(beg)));
    7:
      if cache = nil then
        cache := ParseLine(beg);
    8:
      if _CpuCores = 0 then
      begin
        threads := ParseInt(beg);
        if threads > 0 then
          _CpuCores := threads;
      end;
    9:
      begin
        phyid := ParseInt(beg); // in practice, may be 0,3,... and not 0,1,...
        if phyid < 0 then
          continue;
        phyndx := IntegerScanIndex(pointer(phy), _CpuSockets, phyid);
        if phyndx < 0 then
        begin
          AddInteger(phy, integer(_CpuSockets), phyid);
          SetLength(_CpuSocketsMask, _CpuSockets);
          phyndx := _CpuSockets - 1;
        end;
        if (procid >= 0) and
           (procid < SizeOf(TCpuSet) shl 3) then
          SetBitPtr(@_CpuSocketsMask[phyndx], procid);
      end;
    {$ifdef CPUARM3264}
    else if IdemPChar(beg, 'CPU IMPLEMENTER') then
      ParseHex32Add(beg, aci)
    else if IdemPChar(beg, 'CPU PART') then
      ParseHex32Add(beg, act);
    {$endif CPUARM3264}
    end;
  end;
  {$ifdef CPUARM3264}
  if act <> nil then // decode CPU part/implementer hexadecimal numbers
  begin
    temparm[0] := #0;
    for i := 0 to high(aci) do
      ArmCpuImplementerNameAppend(ArmCpuImplementer(aci[i]), aci[i], temparm);
    FastSetString(CpuArmImplementer, @temparm[1], ord(temparm[0]) - 1);
    for i := 0 to high(act) do
      ArmCpuTypeNameAppend(ArmCpuType(act[i]), act[i], temparm);
    FastSetString(CpuArmModel, @temparm[1], ord(temparm[0]) - 1);
    modname := pointer(CpuArmModel); // more detailed
  end;
  if CpuFeatures = [] then // fallback to /proc/cpuinfo "Features:" text
  begin
    if PosEx(' aes', _CpuInfoFeatures) >= 0 then
      include(CpuFeatures, ahcAes);
    if PosEx(' pmull', _CpuInfoFeatures) >= 0 then
      include(CpuFeatures, ahcPmull);
    if PosEx(' sha1', _CpuInfoFeatures) >= 0 then
      include(CpuFeatures, ahcSha1);
    if PosEx(' sha2', _CpuInfoFeatures) >= 0 then
      include(CpuFeatures, ahcSha2);
    if PosEx(' crc32', _CpuInfoFeatures) >= 0 then
      include(CpuFeatures, ahcCrc32);
  end;
  {$endif CPUARM3264}
  if (cache <> nil) and
     {$ifdef ASMINTEL} (IntelCpuCacheCount = 0) and {$endif}
     (CpuCache[3].Size = 0) then // if not already from CPUID
  begin
    CpuCache[3].Size := _GetNextCardinal(PAnsiChar(cache));
    while cache^ = ' ' do
      inc(cache);
    case cache^ of
      'k', 'K':
        cacheshr := 10;
      'm', 'M':
        cacheshr := 20;
      'g', 'G':
        cacheshr := 30;
    else
      cacheshr := 0;
    end;
    CpuCache[3].Size := CpuCache[3].Size shl cacheshr;
    CpuCache[3].LineSize := 64;
  end;
  if SystemInfo.dwNumberOfProcessors = 0 then // e.g. QEMU limited /proc/cpuinfo
    SystemInfo.dwNumberOfProcessors := get_nprocs; // fallback once to libc
  if SystemInfo.dwNumberOfProcessors = 0 then
    SystemInfo.dwNumberOfProcessors := 1; // paranoid
  if _CpuSockets = 0 then
    _CpuSockets := 1;
  if _CpuCores = 0 then
    _CpuCores := SystemInfo.dwNumberOfProcessors;
  if modname = nil then
    modname := modnum;
  result := modname;
end;

function CpuCores: cardinal;
begin
  if _CpuCores = 0 then
    ReadCpuInfo;
  result := _CpuCores;
end;

function CpuSockets: cardinal;
begin
  if _CpuSockets = 0 then
    ReadCpuInfo;
  result := _CpuSockets;
end;

function CpuSocketsMask: TCpuSets;
begin
  if _CpuSockets = 0 then
    ReadCpuInfo;
  result := _CpuSocketsMask;
end;

function CpuInfoFeatures: RawUtf8;
begin
  if _CpuSockets = 0 then
    ReadCpuInfo;
  result := _CpuInfoFeatures;
end;

procedure SetBiosInfoText(var txt: RawUtf8);
{$ifdef OSLINUX}
var
  prod: RawUtf8;
{$endif OSLINUX}
begin
  {$ifdef OSLINUX}
  TrimU(Join([LoadProcFileTrim('/sys/class/dmi/id/sys_vendor'), ' ',
              LoadProcFileTrim('/sys/class/dmi/id/product_name')]), txt);
  if txt <> '' then
  begin // e.g. 'QEMU KVM Virtual Machine' or 'LENOVO 20HES23B0U'
    LoadProcFileTrimed('/sys/class/dmi/id/product_version', prod);
    if prod <> '' then
      txt := Join([txt, ' ', prod]);
  end
  else
    // return e.g. 'Raspberry Pi 3 Model B Rev 1.2'
    LoadProcFileTrimed('/proc/device-tree/model', txt);
  {$else} // get this information the Android way
  TrimU(Join([GetSystemProperty('ro.product.brand'), ' ',
              GetSystemProperty('ro.product.name'), ' ',
              GetSystemProperty('ro.product.device')]), txt);
  {$endif OSLINUX}
  {$ifndef CPUINTEL} // Hardware: field appears e.g. on ARM but not on Intel/AMD
  if _CpuSockets = 0 then
    ReadCpuInfo;     // populate _BiosInfoHardwareFromCpuInfo
  {$endif CPUINTEL}
  if _BiosInfoHardwareFromCpuInfo <> '' then // e.g. 'Hardware : BCM2709' on RPi3
    if txt = '' then
      txt := _BiosInfoHardwareFromCpuInfo
    else
      txt := Join([txt, ' (', _BiosInfoHardwareFromCpuInfo, ')'])
  else if txt = '' then
    {$ifdef CPUARM3264}
    if CpuArmModel <> '' then
      Join(['Unamed ', CpuArmModel, ' system'], txt)
    else
    {$endif CPUARM3264}
      txt := 'Generic ' + CPU_ARCH_TEXT + ' system';
  TrimDualSpaces(txt);
end;

function BiosInfoText: RawUtf8;
begin
  if _BiosInfoText = '' then
    SetBiosInfoText(_BiosInfoText);
  result := _BiosInfoText;
end;

const // from auxvec.h - note: AT_*_CACHESIZE only for riscv/powerpc
  AT_PAGESZ        = 6;
  AT_UID           = 11;
  AT_GID           = 13;
  AT_PLATFORM      = 15;
  AT_CLKTCK        = 17;
  AT_RANDOM        = 25;
  AT_EXECFN        = 31;

{$endif OSLINUXANDROID}

{$ifdef CPUARM3264} // POSIX libc is faster than FPC RTL or our pascal code

function libc_strlen(s: PAnsiChar): SizeInt;
  cdecl external clib name 'strlen';

function libc_memmove(dst, src: pointer; n: SizeInt): pointer;
  cdecl external clib name 'memmove';

function libc_memset(dst: pointer; c: integer; n: SizeInt): pointer;
  cdecl external clib name 'memset';

function libc_memchr(s: pointer; c: integer; n: SizeInt): pointer;
  cdecl external clib name 'memchr';

function StrLenLibc(s: PAnsiChar): SizeInt;
begin
  if s = nil then
    result := PtrUInt(s)
  else
    result := libc_strlen(s);
end;

procedure MoveFastLibC(const source; var dest; count: SizeInt);
begin
  if (@dest <> @source) and
     (count > 0) then
    libc_memmove(@dest, @source, count);
end;

procedure FillCharLibC(var dest; count: PtrInt; value: byte);
begin
  if (@dest <> nil) and
     (count > 0) then
    libc_memset(@dest, value, count);
end;

function ByteScanIndexLibC(P: PByteArray; Count: PtrInt; Value: byte): PtrInt;
var
  found: PByte;
begin
  result := -1;
  if (P = nil) or
     (Count <= 0) then
    exit;
  found := libc_memchr(P, Value, Count);
  if found <> nil then
    result := PAnsiChar(found) - PAnsiChar(P);
end;

{$endif CPUARM3264}

{$undef ARMV8STATIC}
{$ifdef CPUAARCH64}
{$ifdef OSLINUXANDROID}
// AARCH64 armv8.o is only validated on Linux
// (it should work on other POSIX ABI, but was reported to fail)

{$define ARMV8STATIC}
{$L ..\..\static\aarch64-linux\armv8.o} // ARMv8 crc32c Linux code

function crc32carm64(crc: cardinal; buf: PAnsiChar; len: cardinal): cardinal; external;
function crc32arm64(crc: cardinal; buf: PAnsiChar; len: cardinal): cardinal; external;
function crc32cby4arm64(crc, value: cardinal): cardinal; external;
procedure crc32blockarm64(crc128, data128: PBlock128); external;
procedure crc32blocksarm64(crc128, data128: PBlock128; count: integer); external;

{$endif OSLINUXANDROID}
{$endif CPUAARCH64}

procedure InitializeSpecificUnit;
var
  i: PtrInt;
  P: PAnsiChar;
  a: PPointer;
  modname: PUtf8Char;
  uts: UtsName;
  {$ifndef NODIRECTTHREADMANAGER}
  tm: TThreadManager;
  {$endif NODIRECTTHREADMANAGER}
  {$ifdef OSDARWIN}
  kern: PtrUInt;
  {$else}
  tpfail: integer;
  tp: array[0 .. 1{$ifdef OSLINUX} + 2{$endif}] of TTimeSpec;
  {$endif OSDARWIN}
  {$ifdef OSBSDDARWIN}
  beg: PUtf8Char;
  temp1, temp2: ShortString;
  {$else}
  release: RawUtf8;
  auxv: PPtrUIntArray;
  {$ifdef OSLINUX}
  dist: RawUtf8;
  SR: TSearchRec;
  si: TSysInfo;  // Linuxism
  {$endif OSLINUX}
  {$endif OSBSDDARWIN}
begin
  // retrieve command line args into ParamUtf8[]
  SetLength(ParamUtf8, {$ifdef FPC} argc {$else} ArgCount {$endif});
  a := pointer({$ifdef FPC} argv {$else} ArgValues {$endif});
  for i := 1 to length(ParamUtf8) - 1 do
  begin
    inc(a); // ParamUtf8[0] is set later from Executable.ProgramFileName
    FastSetString(ParamUtf8[i], a^, StrLen(a^));
  end;
  // some ARM/AARCH64 specific initialization
  {$ifdef CPUARM3264}
  StrLen := @StrLenLibc; // libc version is faster than plain pascal or RTL code
  MoveFast := @MoveFastLibC;
  FillCharFast := @FillCharLibC;
  ByteScanIndex := @ByteScanIndexLibC; // FPC RTL IndexByte() is a byte loop
  {$ifdef ARMV8STATIC}
  if ahcCrc32 in CpuFeatures then
    try
      if (crc32cby4arm64(0, 1) = 3712330424) and
         (crc32carm64(0, @uts, SizeOf(uts)) = crc32cfast(0, @uts, SizeOf(uts))) then
      begin
        crc32c          := @crc32carm64;
        DefaultHasher   := @crc32carm64; // no murmur-like finalizer on ARMv8 yet
        InterningHasher := @crc32carm64;
        crc32cby4       := @crc32cby4arm64;
        crcblock        := @crc32blockarm64;
        crcblocks       := @crc32blocksarm64;
      end;
      if crc32arm64(0, @uts, SizeOf(uts)) = crc32fast(0, @uts, SizeOf(uts)) then
        crc32 := @crc32arm64;
    except
      exclude(CpuFeatures, ahcCrc32); // crc32 was actually not supported
    end;
  {$endif ARMV8STATIC}
  {$endif CPUARM3264}
  // retrieve Kernel and Hardware information
  StdOut := StdOutputHandle;
  modname := nil;
  {$ifdef OSBSDDARWIN}
  // pure FreeBSD NetBSD MacOS branch
  SystemInfo.dwPageSize := fpsysctlhwint(HW_PAGESIZE);
  beg := fpsysctlhwstr(HW_MACHINE, temp1);
  {$ifdef OSDARWIN}
  SystemInfo.dwNumberOfProcessors := fpsysctlbynameint('hw.logicalcpu');
  CpuCores := fpsysctlbynameint('hw.physicalcpu');
  if PosChar(beg, ' ') = nil then // e.g. from a Parallels VM
    beg := fpsysctlhwstr(HW_MODEL, temp1);
  modname := fpsysctlbynamestr('machdep.cpu.brand_string', temp2);
  {$endif OSDARWIN}
  FastSetString(BiosInfoText, beg, StrLen(beg));
  if SystemInfo.dwNumberOfProcessors = 0 then
    SystemInfo.dwNumberOfProcessors := fpsysctlhwint(HW_NCPU);
  if modname = nil then
    modname := fpsysctlhwstr(HW_MODEL, temp2);
  {$ifdef OSDARWIN}
  // pure MACOS branch
  CpuCache[1].LineSize := fpsysctlhwint(HW_CACHELINE);
  CpuCache[1].Size     := fpsysctlhwint(HW_L1DCACHESIZE);
  CpuCache[2].LineSize := fpsysctlhwint(HW_CACHELINE);
  CpuCache[2].Size     := fpsysctlhwint(HW_L2CACHESIZE);
  CpuCache[3].LineSize := fpsysctlhwint(HW_CACHELINE);
  CpuCache[3].Size     := fpsysctlhwint(HW_L3CACHESIZE);
  SystemMemorySize := fpsysctlhwint(HW_MEMSIZE);
  {$else}
  SystemMemorySize := fpsysctlhwint(HW_PHYSMEM);
  {$endif OSDARWIN}
  {$else}
  StartupObfuscate := @SystemEntropy.Startup; // for LoadProcFile()
  {$ifdef OSANDROID}
  // pure ANDROID branch
  release := GetSystemProperty('ro.build.version.release');
  {$else}
  // pure LINUX branch
  GetSystemMacAddress := _GetSystemMacAddress;
  if Sysinfo(@si) = 0 then // uptime + loadavg + meminfo + numprocess
    SystemMemorySize := si.totalram * si.mem_unit;
  crc32c128(@SystemEntropy.Startup, @si, SizeOf(si));
  // https://www.freedesktop.org/software/systemd/man/latest/os-release.html
  FindFileValue('/etc/os-release', 'PRETTY_NAME=', release); // new "standard"
  if release = '' then // oldest Linux Standard Base location
    FindFileValue('/etc/lsb-release', 'DISTRIB_DESCRIPTION=', release);
  if (release <> '') and
     (release[1] = '"') then
    release := copy(release, 2, length(release) - 2);
  TrimSelf(release);
  if (release = '') and
     (FindFirst('/etc/*-release', faAnyFile, SR) = 0) then // fast enough
  begin // http://linuxmafia.com/faq/Admin/release-files.html
    _toutf8(SR.Name, release); // 'redhat-release' 'SuSE-release'
    if IdemPChar(pointer(release), 'LSB-') and // /etc/lsb-release done above
       (FindNext(SR) = 0) then
      _toutf8(SR.Name, release);
    release := Split(release, '-');
    dist := Split(StringFromFileNoSize('/etc/' + SR.Name), #10);
    if (dist <> '') and
       (PosExChar('=', dist) = 0) and
       (PosExChar(' ', dist) > 0) then
      // e.g. dist='Red Hat Enterprise Linux Server release 6.7 (Santiago)'
      SetLinuxDistrib(dist)
    else
      dist := '';
    FindClose(SR);
  end;
  if (release <> '') and
     (OS_KIND = osLinux) then
  begin
    SetLinuxDistrib(release);
    if (OS_KIND = osLinux) and
       ({%H-}dist <> '') then
    begin
      SetLinuxDistrib(dist);
      release := dist;
    end;
    if OS_KIND = osLinux then
      if (PosEx('RH', release) > 0) or
         (PosEx('Red Hat', release) > 0) then
        OS_KIND := osRedHat
      else if (FpAccess('/usr/bin/apt', F_OK) = 0) or
              (FpAccess('/usr/bin/apt-get', F_OK) = 0) then
        OS_KIND := osApt  // seems Debian-based
      else if FpAccess('/usr/bin/rpm', F_OK) = 0 then
        OS_KIND := osRpm; // seems RPM-based
  end;
  {$endif OSANDROID}
  // OSLINUXANDROID branch
  SystemInfo.release := release;
  OS_DISTRI := LinuxDistribution(OS_KIND);
  auxv := pointer(_GetSystemEnv); // auxiliary vectors are just after regular env
  if auxv <> nil then
  begin
    auxv := @auxv[1]; // set by kernel's ELF binary loader after all env PPAnsiChar
    P := pointer(auxv);
    while auxv[0] <> 0 do
    begin
      case auxv[0] of
        AT_RANDOM: // 16 random bytes (for stack canaries) since kernel 2.6.29
          with SystemEntropy do // see https://lwn.net/Articles/519085/
          begin
            LiveFeed := PHash128Rec(auxv[1])^; // great initial source from Kernel
            XorMemory(Startup, PHash128Rec(auxv[1])^); // won't hurt
          end;
        AT_PAGESZ:
          SystemInfo.dwPageSize := auxv[1];
        AT_UID:
          PosixUid := auxv[1];
        AT_GID:
          PosixGid := auxv[1];
        AT_PLATFORM:
          SystemInfo.platform := pointer(auxv[1]);
        AT_EXECFN:
          SystemInfo.execfn := pointer(auxv[1]);
        AT_CLKTCK:
          SystemInfo.clktck := auxv[1];
      end;
      auxv := @auxv[2];
    end;
    crc32c128(@SystemEntropy.Startup, P, PAnsiChar(auxv) - P); // all auxv info
  end;
  {$ifdef ASMINTEL} // Intel/AMD CPUID could avoid reading /proc/cpuinfo
  if IntelCpuCacheCount <> 0 then
    SystemInfo.dwNumberOfProcessors := CpuThreads; // sched_getaffinity syscall
  {$endif ASMINTEL}
  if SystemInfo.dwNumberOfProcessors = 0 then
  begin
    modname := ReadCpuInfo; // need to read /proc/cpuinfo
    crc32c128(@SystemEntropy.Startup, pointer(CpuInfoLinux), length(CpuInfoLinux));
  end;
  {$endif OSBSDDARWIN}
  if modname <> nil then
    FastSetString(CpuInfoText, modname, StrLen(modname));
  if fpuname(uts) < 0 then
    FillChar(uts, SizeOf(uts), 0);
  crc32c128(@SystemEntropy.Startup, @uts, SizeOf(uts));
  SystemInfo.uts.release  := uts.Release;
  SystemInfo.uts.sysname  := uts.SysName;
  SystemInfo.uts.version  := uts.Version;
  SystemInfo.uts.nodename := uts.NodeName;
  OSVersionText := Join([SystemInfo.uts.sysname, ' ', SystemInfo.uts.release]);
  {$ifdef OSLINUXANDROID}
  if SystemInfo.release <> '' then
    OSVersionText := Join([SystemInfo.release, ' - ', OSVersionText]);
  {$endif OSLINUXANDROID}
  P := @uts.release[0];
  KernelRevision := _GetNextCardinal(P) shl 16 +
                    _GetNextCardinal(P) shl 8 +
                    _GetNextCardinal(P); // 24-bit big endian for easy compare
  OSVersion32.os := OS_KIND;
  MoveByOne(@KernelRevision, @OSVersion32.utsrelease, 3); // 24-bit
  {$ifdef OSANDROID}
  OSVersionText := Join(['Android (', OSVersionText, ')']);
  {$endif OSANDROID}
  if SystemInfo.dwNumberOfProcessors = 0 then
    SystemInfo.dwNumberOfProcessors := 1; // at least one CPU
  if SystemInfo.dwPageSize = 0 then
    SystemInfo.dwPageSize := 4096; // paranoid - the libc uses AT_PAGESZ also
  {$ifdef CPUX64}
  {$ifdef OSLINUX}
  {$ifndef NOPATCHRTL}
  // redirect some syscall FPC RTL functions to faster vDSO libc variant
  {$ifndef FPC_USE_LIBC}
  RedirectCode(@Linux.clock_gettime, @clock_gettime_c);
  RedirectCode(@fpgettimeofday, @gettimeofday_c);
  RedirectCode(@fpc_time, @fptime_c);
  {$endif FPC_USE_LIBC}
  {$endif NOPATCHRTL}
  {$endif OSLINUX}
  {$endif CPUX64}
  // initialize supported APIs
  TimeZoneLocalBias := -GetLocalTimeOffset; // = Tzseconds div 60
  _Fill256FromOs    := @__Fill256FromOs;
  {$ifdef OSLINUX}
  {$ifdef FPC} // futex() has no libc api -> no Delphi for POSIX compatibility
  if KernelRevision >= $020616 then // FUTEX_PRIVATE_FLAG since Linux 2.6.22
  begin
    OsWaitOnValue    := @_OsWaitOnValue;
    OsWakeOnValue    := @_OsWakeOnValue;
    OsWakeAllOnValue := @_OsWakeAllOnValue;
  end;
  {$endif FPC}
  {$ifdef OSLINUXHUGEPAGES}
  if KernelRevision >= $030800 then // since Kernel 3.8
    MAP_HUGE_SIZE := PMD_SIZE; // explicit huge pages for _GetLargeMem()
  {$endif OSLINUXHUGEPAGES}
  {$ifdef HASGETRANDOM}
  if KernelRevision < $031100 then // since Kernel 3.17
    include(_F0, fLinuxGetRandomFailed);
  {$endif HASGETRANDOM}
  {$ifdef HASEVENTFD}
  if KernelRevision < $02061b then // since Kernel 2.6.27
    include(_F0, fLinuxEventFdFailed);
  {$endif HASEVENTFD}
  {$endif OSLINUX}
  // for inlined RTL calls (avoid one level of redirection)
  {$ifndef NODIRECTTHREADMANAGER}
  GetThreadManager(tm);
  @GetCurrentThreadId      := @tm.GetCurrentThreadId;
  @TryEnterCriticalSection := @tm.TryEnterCriticalSection;
  @EnterCriticalSection    := @tm.EnterCriticalSection;
  @LeaveCriticalSection    := @tm.LeaveCriticalSection;
  {$endif NODIRECTTHREADMANAGER}
  {$ifdef OSDARWIN}
  temp1 := 'macOS ';
  modname := fpsysctlbynamestr('kern.osproductversion', temp2); // '15.7.3'
  kern := MacKernel(OSVersion32);
  if modname = nil then // '15' main number from kernel revision
    AppendShort(MACOS_NUM[kern], temp1)
  else                  // '15.7.3'
    AppendShortBuffer(pointer(modname), StrLen(modname), high(temp1), @temp1);
  AppendShortCharSafe(' ', temp1);
  AppendShort(MACOS_NAME[kern], temp1);
  ShortStringToAnsi7String(temp1, OSVersionShort); // 'macOS 15.7.3 Sequoia'
  OSVersionText := Join([OSVersionShort, ' (', OSVersionText, ')']);
  mach_timebase_info(mach_timeinfo);
  mach_timecoeff := mach_timeinfo.Numer / mach_timeinfo.Denom;
  if (mach_timeinfo.Numer = 1) and
     (mach_timeinfo.Denom = 1) then
    include(_F1, fMachTimeNanoSec);
  PInt64Array(@uts)[0] := mach_absolute_time;
  PInt64Array(@uts)[1] := PInt64(@mach_timecoeff)^;
  crcblock(@SystemEntropy.Startup, @uts); // nanoseconds timestamp + coeff
  {$else}
  // try Linux kernel 2.6.32+ or FreeBSD 8.1+ fastest clocks
  tpfail := 0;
  if clock_gettime(CLOCK_REALTIME_COARSE, @tp[0]) = 0 then
    CLOCK_REALTIME_FAST := CLOCK_REALTIME_COARSE
  else if clock_gettime(CLOCK_REALTIME_FAST, @tp[0]) <> 0 then
    tpfail := 1;
  if clock_gettime(CLOCK_MONOTONIC_COARSE, @tp[1]) = 0 then
    CLOCK_MONOTONIC_FAST := CLOCK_MONOTONIC_COARSE
  else if clock_gettime(CLOCK_MONOTONIC_FAST,  @tp[1]) <> 0 then
    tpfail := tpfail or 2;
  {$ifdef OSLINUX}
  if clock_gettime(CLOCK_MONOTONIC_RAW, @tp[2]) = 0 then
    CLOCK_MONOTONIC_HIRES := CLOCK_MONOTONIC_RAW
  else if clock_gettime(CLOCK_MONOTONIC_HIRES, @tp[2]) <> 0 then
    tpfail := tpfail or 4;
  if clock_gettime(CLOCK_BOOTTIME, @tp[3]) = 0 then // 2.6.39+
    CLOCK_UPTIME := CLOCK_BOOTTIME
  else if clock_gettime(CLOCK_UPTIME, @tp[3]) <> 0 then
    tpfail := tpfail or 8;
  {$endif OSLINUX}
  // CpuCache, Executable.Hash, CpuFeatures will be added in main mormot.core.os
  if tpfail <> 0 then
    ConsoleErrorWrite(_fmt('clock_gettime(%d) failed on %s - errno=%d',
      [tpfail, OSVersionText, fpgeterrno])); // process is likely to fail anyway
  crc32c128(@SystemEntropy.Startup, @tp, SizeOf(tp)); // tp[0..n] in nanoseconds
  // direct access to the pthread library if possible (Linux only)
  {$ifdef OSPTHREADSLIB}
  // mutex_lock() is blocking when dlopen run from a .so: cthreads uses both
  // static and dynamic linking, which is really confusing to our code
  // -> we don't open libpthread but we get its symbol
  pthread := dlopen('libpthread.so.0', RTLD_LAZY);
  if pthread <> nil then
  begin
    @pthread_cancel        := dlsym(pthread, 'pthread_cancel');
    @pthread_mutex_init    := dlsym(pthread, 'pthread_mutex_init');
    @pthread_mutex_destroy := dlsym(pthread, 'pthread_mutex_destroy');
    @pthread_mutex_trylock := dlsym(pthread, 'pthread_mutex_trylock');
    @pthread_mutex_lock    := dlsym(pthread, 'pthread_mutex_lock');
    @pthread_mutex_unlock  := dlsym(pthread, 'pthread_mutex_unlock');
    {$ifdef HAS_PTHREADSETNAMENP}
    @pthread_setname_np    := dlsym(pthread, 'pthread_setname_np');
    {$endif HAS_PTHREADSETNAMENP}
    {$ifdef HAS_PTHREADSETAFFINITY}
    @pthread_setaffinity_np := dlsym(pthread, 'pthread_setaffinity_np');
    {$endif HAS_PTHREADSETAFFINITY}
  end;
  {$endif OSPTHREADSLIB}
  {$endif OSDARWIN}
  // CpuCache, Executable.Hash, CpuFeatures will be added in main mormot.core.os
end;

procedure FinalizeSpecificUnit;
begin
  {$ifdef OSPTHREADSLIB}
  if pthread <> nil then
    dlclose(pthread);
  {$endif OSPTHREADSLIB}
  {$ifdef OSLINUX} // systemd API is Linux-specific
  sd.Done;
  {$endif OSLINUX}
  icu.Done;
  SynDaemonInterceptLog := nil;
end;


