{
  This file is a part of the Open Source Synopse mORMot framework 2,
  licensed under a MPL/GPL/LGPL three license - see LICENSE.md

  Windows API calls for FPC/Delphi, as used by mormot.core.os.pas
}


{ ****************** Unicode, Time, File process }

{$Z4} // enumerates should be DWORD / 32-bit - see jediapilib.inc

function _utf16toascii(s: PWordArray; d: PByteArray; l: PtrInt): pointer; forward;
procedure _utf16fromascii(s: PByteArray; d: PWordArray; l: PtrInt); forward;

function IsExtendedPathNameW(Name: PWideChar): boolean; // in '\\?\...' format
begin
  result := (Name <> nil) and
            (PCardinalArray(Name)[0] = ord('\') + ord('\') shl 16) and
            (PCardinalArray(Name)[1] = ord('?') + ord('\') shl 16);
end;

function Win32FullPathW(Name, Dest: PWideChar; MaxDest: DWord): boolean;
var
  len: DWord;
  dummy: PWideChar;
begin
  len := GetFullPathNameW(Name, MaxDest, Dest, dummy);
  result := (len > 0) and
            (len <= MaxDest); // ensure was not actually truncated in Dest[]
end;

procedure ExtendedPathName(Name: PWideChar; Len: PtrInt; var Temp: TW32Temp);
begin
  Len := Len * 2 + 2; // in bytes, +2 to include ending #0
  if (Len <= MAX_PATH * 2) or
     ((Len <= SizeOf(Temp)) and
      IsExtendedPathNameW(Name)) then // in '\\?\...' format
  begin
    MoveFast(Name^, Temp[0], Len); // we can use the supplied UTF-16 file name
    exit;
  end;
  // need to switch to extended-length path
  Temp[0] := #0;
  if Len >= SizeOf(Temp) - 16 then
    exit; // avoid buffer overflow
  // append the full path name to the \\?\ prefix
  PCardinal(@Temp[0])^ := ord('\') + ord('\') shl 16;
  PCardinal(@Temp[2])^ := ord('?') + ord('\') shl 16;
  if (ord(Name[0]) in [ord('A')..ord('Z'), ord('a')..ord('z')]) and
     (Name[1] = ':') then // 'c:\toto' can directly return '\\?\c:\toto'
    MoveFast(Name^, Temp[4], Len)
  else if PCardinal(Name)^ = ord('\') + ord('\') shl 16 then
  begin // '\\server\toto' should return '\\?\UNC\server\toto'
    PCardinal(@Temp[4])^ := ord('U') + ord('N') shl 16;
    PCardinal(@Temp[6])^ := ord('C') + ord('\') shl 16;
    MoveFast(Name[2], Temp[8], Len - 4);
  end
  else if not Win32FullPathW(Name, @Temp[4], high(Temp) - 4) then
    Temp[0] := #0; // GetFullPathNameW() failure or W32_MAX overflow
end;

procedure Win32PWideCharToUtf8(P: PWideChar; Len: PtrInt; out res: RawUtf8);
begin
  Unicode_ToUtf8(P, Len, res);
end;

{$ifdef UNICODE}

function IsExtendedPathName(const Name: TFileName): boolean;
begin
  result := IsExtendedPathNameW(pointer(Name)); // string=PWideChar
end;

function W32(const FileName: TFileName; var Temp: TW32Temp; DoCopy: boolean): PWideChar;
var
  len: PtrInt;
begin
  result := pointer(FileName);
  len := length(FileName);
  if (len = 0) or
     ((not DoCopy) and // temp copy is forced e.g. for GetFileVersionInfoSizeW()
      ((len < MAX_PATH) or
       IsExtendedPathName(FileName))) then
    exit; // most common case could direclty use FileName[] UTF-16 content
  ExtendedPathName(pointer(FileName), len, Temp);
  result := @Temp;
end;

procedure Win32PWideCharToString(P: PWideChar; l: PtrInt; var s: string); inline;
begin
  SetString(s, P, l); // TFileName is UnicodeString
end;

procedure SetStringFromAnsi7Buffer(var d: string; s: PByteArray; l: PtrInt);
begin
  SetString(d, nil, l);
  if pointer(d) <> nil then
    _utf16fromascii(s, pointer(d), l);
end;

{$else}

function IsExtendedPathName(const Name: TFileName): boolean; // string=PAnsiChar
begin
  result := (Name <> '') and
            (PCardinal(Name)^ = ord('\') + ord('\') shl 8 +
                                ord('?') shl 16 + ord('\') shl 24);
end;

procedure W32Convert(const FileName: TFileName; var Temp: TW32Temp);
var
  u: SynUnicode;
begin
  u := SynUnicode(FileName); // let the RTL do the conversion
  ExtendedPathName(pointer(u), length(u), Temp);
end;

function W32(const FileName: TFileName; var Temp: TW32Temp; DoCopy: boolean): PWideChar;
var
  len: PtrInt;
begin
  result := nil;
  if FileName = '' then
    exit;
  len := length(FileName);
  if ((len < MAX_PATH) or
      ((len < W32_MAX) and
       IsExtendedPathName(FileName))) and
     IsAnsiCompatible(pointer(FileName), len) then
    // most common cases do not need any Unicode conversion
    _utf16fromascii(pointer(FileName), @Temp, len)
  else
    // use a temporary SynUnicode variable for complex UTF-16 conversion
    // or if MAX_PATH is reached and \\?\ prefix is needed for extended-length
    W32Convert(FileName, Temp);
  result := @Temp;
end;

procedure Win32SynUnicodeConvert(P: PWideChar; l: PtrInt; var s: string);
var
  u: SynUnicode; // transient UTF-16 variable
begin
  SetString(u, P, l);
  s := string(u); // let the RTL do the conversion
end;

procedure Win32PWideCharToString(P: PWideChar; l: PtrInt; var s: string);
begin
  if IsAnsiCompatibleW(P, l) then // most common case
  begin
    SetString(s, nil, l);
    if pointer(s) <> nil then
      _utf16toascii(pointer(P), pointer(s), l); // fast direct conversion
  end
  {$ifdef FPC}
  else if DefaultRTLFileSystemCodePage = CP_UTF8 then // happens with Lazarus
    Unicode_ToUtf8(P, l, RawUtf8(s)) // use RTL or mormot.core.unicode
  {$endif FPC}
  else
    Win32SynUnicodeConvert(P, l, s);
end;

procedure SetStringFromAnsi7Buffer(var d: string; s: PAnsiChar; l: PtrInt);
  {$ifdef HASINLINE} inline; {$endif}
begin
  SetString(d, s, l);
end;

{$endif UNICODE}

procedure Win32PWideCharToFileName(P: PWideChar; out fn: TFileName);
begin
  Win32PWideCharToString(P, StrLenW(P), string(fn));
end;

procedure Win32PWideCharToUtf8(P: PWideChar; out res: RawUtf8);
begin
  if P <> nil then
    Unicode_ToUtf8(P, StrLenW(P), res);
end;

function Utf8ToWin32PWideChar(const u: RawUtf8; var d: TSynTempBuffer): PWideChar;
begin
  result := Unicode_FromUtf8(pointer(u), length(u), d);
end;

const
  DefaultCharVar: AnsiChar = '?';

function Unicode_AnsiToWide(A: PAnsiChar; W: PWideChar; LA, LW, CodePage: PtrInt): integer;
var
  flags: cardinal;
begin
  flags := 0;
  if CodePage < 50220 then // MBCS wild guess - FPC RTL would always use 0 anyway
    if CodePage = 951 then // 951 is a "fake" code page
      CodePage := 950
    else if (CodePage <> 932) and (CodePage <> 949) then
      flags := MB_PRECOMPOSED; // force no diaresis in output
  result := MultiByteToWideChar(CodePage, flags, A, LA, W, LW);
end;

function Unicode_WideToAnsi(W: PWideChar; A: PAnsiChar; LW, LA, CodePage: PtrInt): integer;
var
  defchar: PAnsiChar;
begin
  defchar := nil;
  if CodePage < 50220 then // MBCS wild guess - FPC RTL would always use 0 anyway
    if CodePage = 951 then // 951 is a "fake" code page
      CodePage := 950
    else if (CodePage <> 932) and (CodePage <> 949) then
      defchar := @DefaultCharVar;
  result := WideCharToMultiByte(CodePage, 0, W, LW, A, LA, defchar, nil);
end;

function Win32Utf8ToAnsi(P: pointer; L, CP: integer; var A: RawByteString): boolean;
var
  tmpW, tmpA: TSynTempBuffer;
begin // fast enough: used internally only by Utf8ToConsole() if CP <> CP_UTF8
  result := false;
  tmpW.Init(L * 2);
  L := Utf8ToUnicode(tmpW.Buf, L + 8, P, L); // convert to UTF-16 with the RTL
  if L > 0 then // valid UTF-8
  begin
    dec(L); // Utf8ToUnicode() included trailing #0
    tmpA.Init(L * 3);
    L := Unicode_WideToAnsi(tmpW.buf, tmpA.buf, L, tmpA.len + 16, CP); // WinAPI
    if L > 0 then
    begin
      FastSetStringCP(A, tmpA.buf, L, CP); // keep A untouched on failure
      result := true; // success
    end;
    tmpA.Done;
  end;
  tmpW.Done;
end;

function StrICompPChar(Str1, Str2: PChar): PtrInt;
var
  c1, c2: PtrInt;
begin // StrIComp() from Delphi does not support Str1/Str2 = nil
  result := 0;
  if Str1 <> Str2 then
    if Str1 <> nil then
      if Str2 <> nil then
        repeat
          c1 := ord(Str1^);
          if (c1 >= ord('a')) and (c1 <= ord('z')) then
            dec(c1, 32);
          c2 := ord(Str2^);
          if (c2 >= ord('a')) and (c2 <= ord('z')) then
            dec(c2, 32);
          result := c1 - c2;
          if result <> 0 then
            exit;
          if c1 = 0 then
            exit; // Str1 = Str2
          inc(Str1);
          inc(Str2);
        until false
      else
        inc(result) // Str2=''
    else
      dec(result);  // Str1=''
end;

function SortDynArrayFileName(const A, B): integer;
begin // case-insensitive extension, then filename using plain string/PChar
  result := 0;
  if @A = @B then
    exit;
  result := StrICompPChar(PosExtString(pointer(A)), PosExtString(pointer(B)));
  if result = 0 then
    result := AnsiCompareFileName(string(A), string(B)); // as user-expected
end;

// https://learn.microsoft.com/en-us/windows/win32/fileio/maximum-file-path-limitation
function TDirectoryBrowser.Make(const fn: TFileName): TFileName;
begin
  if not fExtendedPath and
     (length(fCurrentDir) + length(fn) >= MAX_PATH - 5) then
  begin
    // use long path prefix from now on
    fExtendedPath := true;
    if (fCurrentDir[1] <> '\') and
       (fCurrentDir[2] <> '\') then
      // convert e.g. into '\\?\c:\toto\'
      fCurrentDir := '\\?\' + fCurrentDir
    else
    begin
      // '\\server\toto\' should translate into '\\?\UNC\server\toto\'
      delete(fCurrentDir, 1, 1);
      fCurrentDir := '\\?\UNC' + fCurrentDir;
    end;
  end;
  result := fCurrentDir + fn;
end;

function SetDllDirectoryW(lpPathName: PWideChar): BOOL; // affects LoadLibrary()
  stdcall; external kernel32; // XP SP1+

function LibrarySetDirectory(const Folder: TFileName): boolean;
var
  tmp: TW32Temp;
begin
  result := SetDllDirectoryW(W32(Folder, tmp));
end;

function LibraryOpen(const LibraryName: TFileName): TLibHandle;
var
  tmp: TW32Temp;
  err: DWord;
  {$ifdef CPUX86}
  x87cw: word;
  {$endif CPUX86}
begin
  // note: GetErrorMode() is not available on XP
  err := SetErrorMode(SEM_NOOPENFILEERRORBOX or SEM_FAILCRITICALERRORS);
  {$ifdef CPUX86}
  asm
      fnstcw x87cw // save x87 flags
  end;
  {$endif CPUX86}
  result := Windows.LoadLibraryW(W32(LibraryName, tmp));
  {$ifdef CPUX86}
  asm
      fnclex       // clear pending x87 exceptions
      fldcw x87cw  // restore flags (Visual C++ librairies usually change them)
  end;
  {$endif CPUX86}
  SetErrorMode(err);
end;

procedure LibraryClose(Lib: TLibHandle);
begin
  if pointer(Lib) <> nil then
    Windows.FreeLibrary(Lib);
end;

// Delphi Unicode has an ambiguous GetProcAddress() overload with PWideChar
function LibraryResolve(Lib: TLibHandle; ProcName: PAnsiChar): pointer;
  external kernel32 name 'GetProcAddress'; // this is an Ansi-only API

function LibraryError: string;
begin
  result := WinLastError('LoadLibrary');
end;

procedure FileTimeToInt64(FT: PFileTime; Q64: PQWordRec);
  {$ifdef HASINLINE} inline; {$endif}
begin
  Q64^.L := FT^.dwLowDateTime; // Delphi 2007 bug with PInt64()
  Q64^.H := FT^.dwHighDateTime;
end;

procedure Int64ToFileTime(Q64: PQWordRec; FT: PFileTime);
  {$ifdef HASINLINE} inline; {$endif}
begin
  FT^.dwLowDateTime  := Q64^.L; // Delphi 2007 bug with PInt64()
  FT^.dwHighDateTime := Q64^.H;
end;

// To account for daylight saving time when converting a file time to a local time,
// use the following functions in place of using Win32 FileTimeToLocalFileTime API:
// https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-filetimetolocalfiletime

function SystemTimeToTzSpecificLocalTime(lpTimeZoneInformation: pointer;
  var lpUniversalTime, lpLocalTime: TSystemTime): BOOL;
  stdcall; external kernel32;
function TzSpecificLocalTimeToSystemTime(lpTimeZoneInformation: pointer;
  var lpLocalTime, lpUniversalTime: TSystemTime): BOOL;
  stdcall; external kernel32; // missing in FPC and oldest Delphi

function FileTimeToLocalSystemTime(const ft: FILETIME; out lt: TSystemTime): boolean;
var
  st: TSystemTime;
begin
  result := FileTimeToSystemTime(ft, st) and
            SystemTimeToTzSpecificLocalTime(nil, st, lt);
end;

procedure UnixTimeToLocal(I64: TUnixTime; out Local: TSystemTime);
var
  ft: TFileTime;
begin
  UnixTimeToFileTime(I64, ft);
  if not FileTimeToLocalSystemTime(ft, Local) then
    FillCharFast(Local, SizeOf(Local), 0);
end;

function LocalToUnixTime(local: TDateTime): TUnixTime;
var
  ft: TFileTime;
  st: TSystemTime;
begin
  DateTimeToSystemTime(local, st);
  if TzSpecificLocalTimeToSystemTime(nil, st, st) and
     SystemTimeToFileTime(st, ft)  then
    result := FileTimeToUnixTime(ft)
  else
    result := 0;
end;

function UnixTimeToLocal(I64: TUnixTime): TDateTime;
var
  ft: TFileTime;
  st: TSystemTime;
begin
  UnixTimeToFileTime(I64, ft);
  if FileTimeToLocalSystemTime(ft, st) then
    result := SystemTimeToDateTime(st)
  else
    result := 0;
end;

function UtcToLocal(utc: TDateTime): TDateTime;
var
  ft: TFileTime;
  st: TSystemTime;
begin
  DateTimeToFileTime(utc, ft);
  if FileTimeToLocalSystemTime(ft, st) then
    result := SystemTimeToDateTime(st)
  else
    result := 0;
end;

function LocalToUtc(local: TDateTime): TDateTime;
var
  st: TSystemTime;
begin
  DateTimeToSystemTime(local, st);
  if TzSpecificLocalTimeToSystemTime(nil, st, st) then
    result := SystemTimeToDateTime(st)
  else
    result := 0;
end;

function UnixTimeUtc: TUnixTime;
var
  ft: TFileTime;
begin
  GetSystemTimeAsFileTime(ft); // fast (HW resolution is < TUnixTime second)
  result := FileTimeToUnixTime(ft);
end;

var
  // redirect to a slower but more accurate API available since Windows 8
  // - points to GetSystemTimeAsFileTime() before Windows 8
  GetSystemTimePreciseAsFileTime: procedure(var ft: TFILETIME); stdcall;

function UnixMSTimeUtc: TUnixMSTime;
var
  ft: TFileTime;
begin
  GetSystemTimePreciseAsFileTime(ft); // slower, but try to achieve ms resolution
  result := FileTimeToUnixMSTime(ft);
end;

function UnixMSTimeUtcFast: TUnixMSTime;
var
  ft: TFileTime;
begin
  GetSystemTimeAsFileTime(ft); // faster, but with HW interupt resolution
  result := FileTimeToUnixMSTime(ft);
end;

procedure NowUtcToWindowsFileTime(var ft: TFileTime);
begin
  GetSystemTimeAsFileTime(ft);
end;

procedure GetSystemTime;              external kernel32;
procedure GetLocalTime;               external kernel32;
procedure InitializeCriticalSection;  external kernel32;
procedure EnterCriticalSection;       external kernel32;
procedure LeaveCriticalSection;       external kernel32;
procedure DeleteCriticalSection;      external kernel32;
function  TryEnterCriticalSection;    external kernel32;
function  CloseHandle;                external kernel32;
procedure FileClose;                  external kernel32 name 'CloseHandle';
function  GetCurrentThreadId;         external kernel32;
procedure SwitchToThread;             external kernel32;
function  GetCurrentProcessId;        external kernel32;
function  GetCurrentProcess;          external kernel32;
function  WaitForSingleObject;        external kernel32;
function  GetEnvironmentStringsW;     external kernel32;
function  FreeEnvironmentStringsW;    external kernel32;
function  RtlCaptureStackBackTrace;   external kernel32;
function  IsDebuggerPresent;          external kernel32;
procedure SetEndOfFile;               external kernel32;
procedure FlushFileBuffers;           external kernel32;
function  GetLastError;               external kernel32;
procedure SetLastError;               external kernel32;
function  LocalFree;                  external kernel32;
function  IocpCreate;                 external kernel32 name 'CreateIoCompletionPort';
function  IocpGetQueuedStatus;        external kernel32 name 'GetQueuedCompletionStatus';
function  IocpPostQueuedStatus;       external kernel32 name 'PostQueuedCompletionStatus';
function  GetDesktopWindow;           external user32;
function  Unicode_InPlaceUpper;       external user32 name 'CharUpperBuffW';
function  Unicode_InPlaceLower;       external user32 name 'CharLowerBuffW';
function  SysAllocString;             external oleaut32;
function  SysAllocStringLen;          external oleaut32;
procedure SysFreeString;              external oleaut32;

var
  ConsoleCriticalSection: TOSLock; // too early to use TOSLightLock
  ConsoleOutputCP: cardinal;       // to call the Windows API once
  TextAttr, DefaultTextAttr: integer;
  {$ifdef ISDELPHI}
  StdInputHandle: THandle;         // Delphi doesn't define this global variable
  {$endif ISDELPHI}

function HasConsole: boolean;
var
  nfo: TConsoleScreenBufferInfo;
begin
  if StdOut = 0 then
    StdOut := GetStdHandle(STD_OUTPUT_HANDLE);
  result := (StdOut <> 0) and
            (StdOut <> INVALID_HANDLE_VALUE);
  if result and
     (DefaultTextAttr = 0) then
    if GetConsoleScreenBufferInfo(StdOut, nfo) then
      DefaultTextAttr := nfo.wAttributes // typically 7 = ord(ccLightGray)
    else
      DefaultTextAttr := ord(ccLightGray);
end;

procedure WinAllocConsole;
begin
  ConsoleOutputCP := 0; // reset to force calling GetConsoleOutputCP() again
  Windows.AllocConsole;
  HasConsole; // ensure setup StdOut/DefaultTextAttr global variables
end;

function ConsoleNeedConversion(P: pointer; Len: PtrInt): boolean;
begin
  result := false;
  if IsAnsiCompatible(P, Len) then
    exit; // most common case
  if ConsoleOutputCP = 0 then // retrieve once CP_OEM final code page
    ConsoleOutputCP := GetConsoleOutputCP; // makes a syscall
  result := ConsoleOutputCP <> CP_UTF8;
end;

function Utf8ToConsole(const S: RawUtf8): RawByteString;
begin
  if not ConsoleNeedConversion(pointer(S), length(S)) or
     not Win32Utf8ToAnsi(pointer(S), length(S), ConsoleOutputCP, result) then
    result := S; // no conversion needed, or conversion failed
end;

procedure ConsoleErrorWrite(const text: RawUtf8);
var
  err: THandle;
  txt: RawByteString;
begin
  // better than a MessageBox() especially for services
  if not HasConsole then
    AllocConsole; // will create one black window console if none
  err := GetStdHandle(STD_ERROR_HANDLE);
  if (err = INVALID_HANDLE_VALUE) or
     (err = 0) then
    exit;
  ConsoleOutputCP := 0; // reset to force calling GetConsoleOutputCP() again
  txt := Utf8ToConsole(text); // convert to GetConsoleOutputCP() code page
  FileWriteAll(err, pointer(txt), length(txt));
end;

function GetSystemError(error: integer): TSystemError;
begin
  case error of
    ERROR_SUCCESS,
    ERROR_NO_MORE_FILES:
      result := seSuccess;
    ERROR_INVALID_PARAMETER,
    ERROR_INVALID_FUNCTION,
    ERROR_INVALID_ACCESS,
    ERROR_INVALID_DATA,
    ERROR_INVALID_BLOCK,
    ERROR_BAD_FORMAT:
      result := seInvalidParameter;
    ERROR_FILE_NOT_FOUND,
    ERROR_PATH_NOT_FOUND,
    ERROR_INVALID_DRIVE:
      result := seFileNotFound;
    ERROR_ALREADY_EXISTS,
    ERROR_FILE_EXISTS:
      result := seAlreadyExists;
    ERROR_ACCESS_DENIED,
    ERROR_NETWORK_ACCESS_DENIED:
      result := seAccessDenied;
    ERROR_BAD_UNIT:
      result := seNoSuchDevice;
    ERROR_NOT_ENOUGH_MEMORY,
    ERROR_OUTOFMEMORY:
      result := seOutOfMemory;
    ERROR_INVALID_HANDLE:
      result := seInvalidHandle;
    ERROR_WRITE_PROTECT,
    ERROR_CANNOT_MAKE:
      result := sePermissionDenied;
    ERROR_BUSY,
    ERROR_BUSY_DRIVE,
    ERROR_SHARING_VIOLATION,
    ERROR_LOCK_VIOLATION:
      result := seBusy;
    ERROR_READ_FAULT,
    ERROR_WRITE_FAULT,
    ERROR_CRC:
      result := seIOError;
    ERROR_DIRECTORY:
      result := seNotADirectory;
    ERROR_INVALID_NAME:
      result := seIsADirectory;
    ERROR_DIR_NOT_EMPTY:
      result := seDirectoryNotEmpty;
    ERROR_FILENAME_EXCED_RANGE:
      result := seNameTooLong;
    ERROR_TOO_MANY_OPEN_FILES:
      result := seTooManyOpenFiles;
    ERROR_DISK_FULL,
    ERROR_HANDLE_DISK_FULL:
      result := seDiskFull;
    ERROR_BROKEN_PIPE:
      result := seBrokenPipe;
    ERROR_OPERATION_ABORTED:
      result := seInterrupted;
    ERROR_NOT_SUPPORTED,
    ERROR_CALL_NOT_IMPLEMENTED:
      result := seNotSupported;
  else
    result := seOther;
  end;
end;

const
  _OSERR: array[TSystemError] of cardinal = (
    0, ERROR_INVALID_PARAMETER, ERROR_FILE_NOT_FOUND, ERROR_ALREADY_EXISTS,
    ERROR_ACCESS_DENIED, ERROR_BAD_UNIT, ERROR_NOT_ENOUGH_MEMORY,
    ERROR_INVALID_HANDLE, ERROR_WRITE_PROTECT, ERROR_SHARING_VIOLATION,
    ERROR_READ_FAULT, ERROR_DIR_NOT_EMPTY, ERROR_FILENAME_EXCED_RANGE,
    ERROR_DIRECTORY, ERROR_INVALID_NAME, ERROR_TOO_MANY_OPEN_FILES, ERROR_DISK_FULL,
    ERROR_BROKEN_PIPE, ERROR_OPERATION_ABORTED, ERROR_NOT_SUPPORTED, 0);

function GetModuleHandle(lpModuleName: PChar): HMODULE;
begin
  result := Windows.GetModuleHandle(lpModuleName); // call either A or W API
end;

function WinError(err: cardinal; lib: HMODULE; ss: PShortString; s: PString): boolean;
var
  errbak, flags, len: PtrUInt;
  tmp: array[0..511] of WideChar;
begin
  errbak := GetLastError;
  flags := FORMAT_MESSAGE_FROM_SYSTEM;
  if lib <> 0 then
    flags := FORMAT_MESSAGE_FROM_HMODULE;
  // first try if there is an English message version of this error err
  len := FormatMessageW(flags, pointer(lib), err, ENGLISH_LANGID, @tmp, SizeOf(tmp), nil);
  if len = 0 then
    // typically ERROR_RESOURCE_LANG_NOT_FOUND or ERROR_MUI_FILE_NOT_FOUND
    len := FormatMessageW(flags, pointer(lib), err, 0, @tmp, SizeOf(tmp), nil);
  while (len <> 0) and
        (ord(tmp[len - 1]) in [0..32, ord('.')]) do
    dec(len); // trim right
  if s <> nil then
    Win32PWideCharToString(@tmp, len, s^)
  else
    Unicode_WideToShort(@tmp, len, CP_UTF8, ss^);
  SetLastError(errbak);
  result := len <> 0;
end;

function WinApiErrorString(Code: cardinal; Lib: HMODULE): string;
var
  tmp: TShort47;
begin
  if Lib <> 0 then
    if WinError(Code, Lib, nil, @result) then
      exit; // retrieved directly from supplied library name
  tmp[0] := #0;
  if AppendWinErrorText(Code, tmp, #0) then // try known system constants
    SetStringFromAnsi7Buffer(result, @tmp[1], ord(tmp[0]))
  else
    WinError(Code, 0, nil, @result); // fallback to FormatMessageW()
end;

function WinApiErrorShort(Code: cardinal; Lib: HMODULE): ShortString;
begin
  if (Lib = 0) or
     not WinError(Code, Lib, @result, nil) then // try from library name
    GetErrorShortVar(Code, result); // regular system information
end;

function WinApiErrorUtf8(Code: cardinal; Lib: HMODULE): RawUtf8;
var
  tmp: ShortString;
begin
  if (Lib = 0) or
     not WinError(Code, Lib, @tmp, nil) then // try from library name
    GetErrorShortVar(Code, tmp); // regular system information
  ShortStringToAnsi7String(tmp, result);
end;

procedure GetErrorShortVar(error: integer; var dest: ShortString);
begin
  dest[0] := #0;
  if not AppendWinErrorText(error, dest, #0) then // try known system constants
    WinError(error, 0, @dest, nil); // fallback to FormatMessageW
end;

procedure OsErrorShortVar(Code: cardinal; var Dest: ShortString; NoInt: boolean);
begin
  WinErrorShortVar(Code, Dest, NoInt);
end;

procedure RaiseLastModuleError(const Context: ShortString; Lib: HMODULE;
  ModuleException: ExceptClass);
var
  code: integer;
begin
  code := GetLastError;
  raise ModuleException.CreateFmt('%s error [%s] (0x%x)',
    [Context, WinApiErrorString(code, Lib), code]);
end;

function WinLastError(const Context: ShortString; Code: integer): string;
begin
  if Code = 0 then
    Code := GetLastError;
  result := Format('%s error [%s] (0x%x)',
    [Context, WinApiErrorString(Code), code]);
end;

procedure RaiseLastError(const Context: ShortString;
  RaisedException: ExceptClass; Code: integer);
begin
  if RaisedException = nil then
    RaisedException := EOSException;
  raise RaisedException.Create(WinLastError(Context, Code))
end;

procedure WinCheck(const Context: ShortString; Code: integer;
  RaisedException: ExceptClass);
begin
  if Code <> NO_ERROR then
    RaiseLastError(Context, RaisedException, Code);
end;

procedure WinDebugOutput(p: PUtf8Char; len: PtrInt);
var
  u: TSynTempBuffer;
begin
  OutputDebugStringW(Unicode_FromUtf8(p, len, u));
  u.Done;
end;

function PostMessage(hWnd: HWND; Msg: UINT; wParam: WPARAM; lParam: LPARAM): BOOL;
begin
  result := Windows.PostMessage(hWnd, Msg, wParam, lParam); // call either A or W API
end;

function ExpandEnvVars(const aStr: string): string;
// adapted from http://delphidabbler.com/articles?article=6
var
  size: integer;
begin
  // Get required buffer size
  size := ExpandEnvironmentStrings(pointer(aStr), nil, 0);
  if size > 0 then
  begin
    // Read expanded string into result string (calling the A or W API)
    SetString(result, nil, size - 1);
    ExpandEnvironmentStrings(pointer(aStr), pointer(result), size);
  end
  else
    result := aStr; // return the original file name
end;

function IsInitializedCriticalSection(var cs: TRTLCriticalSection): boolean;
begin
  result := not IsZero(@cs, SizeOf(cs));
end;

var
  // value is documented as stable after boot, so we get it at startup
  _QueryPerformanceFrequency: QWord;
  // from HyperV or if HPET disabled e.g. -> direct division
  _QueryPerformanceFrequencyPer10: boolean;

procedure QueryPerformanceMicroSeconds(out Value: Int64);
var
  v: Int64; // for proper alignment on some old Delphi revisions + Win32
begin
  QueryPerformanceCounter(v);
  if _QueryPerformanceFrequencyPer10 then
    Value := QWord(v) div 10 // faster div by a constant (especially on FPC_64)
  else
    Value := QWord((QWord(v) * MicroSecsPerSec) div _QueryPerformanceFrequency);
end;

var
  shlwapiDll: THandle; // lazy loading (only by TNetClientProtocolFile)
  PathCreateFromUrlW: function(pszUrl, pszPath: PWideChar;
    var pcchPath: cardinal; dwFlags: cardinal): HRESULT; stdcall;

function GetFileNameFromUrl(const Uri: RawUtf8): TFileName;
var
  len: DWord;
  u: TSynTempBuffer;
  fn: array[0 .. MAX_PATH] of WideChar;
begin
  result := '';
  Utf8ToWin32PWideChar(Uri, u);
  len := MAX_PATH;
  if DelayedProc(PathCreateFromUrlW, shlwapiDll, 'shlwapi.dll',
       'PathCreateFromUrlW') and
     (PathCreateFromUrlW(u.buf, @fn, len, 0) = S_OK) then
    Win32PWideCharToFileName(fn, result);
  u.Done;
end;

function FileDateToDateTime(const FileDate: TFileAge): TDateTime;
begin
  result := WindowsFileTimeToDateTime(FileDate);
end;

{$ifdef ISDELPHI20062007} // circumvent Delphi 2007 RTL inlining issue
function AnsiCompareFileName(const S1, S2 : TFileName): integer;
begin
  result := SysUtils.AnsiCompareFileName(S1, S2);
end;
{$endif ISDELPHI20062007}

// some definitions missing on oldest Delphi
const
  FILE_ATTRIBUTE_REPARSE_POINT = $0000400; // = faSymLink = faSymbolicLink

function FindFirstFileExW(lpfilename: PWideChar; fInfoLevelId: FINDEX_INFO_LEVELS;
   lpFindFileData: pointer; fSearchOp: FINDEX_SEARCH_OPS;
   lpSearchFilter: pointer = nil; dwAdditionalFlags: cardinal = 0): THandle;
  stdcall; external kernel32;

// an alternative to GetFileAttributesExW() with fallback to FindFirstFileEx API
function GetFileAttributesRaw(fn: PWideChar;
  out Attr: WIN32_FILE_ATTRIBUTE_DATA): boolean;
var
  h: THandle;
  fd: TWin32FindDataW;
begin
  // this API is much faster than CreateFile/GetFileTime/GetFileSize/CloseHandle
  result := GetFileAttributesExW(fn, GetFileExInfoStandard, @Attr);
  if result or
     (GetLastError in [ERROR_FILE_NOT_FOUND, ERROR_PATH_NOT_FOUND,
        ERROR_INVALID_NAME, ERROR_INVALID_DRIVE, ERROR_NOT_READY,
        ERROR_INVALID_PARAMETER, ERROR_BAD_PATHNAME, ERROR_BAD_NETPATH,
        ERROR_BAD_NET_NAME]) then
    exit;
  // access denied, or locked file: fallback to slower but regular API
  h := FindFirstFileExW(fn, FindExInfoStandard, @fd, FindExSearchNameMatch);
  if not ValidHandle(h) then
    exit;
  windows.FindClose(h);
  Attr.dwFileAttributes := fd.dwFileAttributes;
  Attr.ftCreationTime   := fd.ftCreationTime;
  Attr.ftLastAccessTime := fd.ftLastAccessTime;
  Attr.ftLastWriteTime  := fd.ftLastWriteTime;
  Attr.nFileSizeHigh    := fd.nFileSizeHigh;
  Attr.nFileSizeLow     := fd.nFileSizeLow;
  result := true;
end;

function GetFileAttributesInternal(const FileName: TFileName;
  out Attr: WIN32_FILE_ATTRIBUTE_DATA; FollowLink: boolean = true): boolean;
var
  fn: PWideChar;
  h: THandle;
  f: cardinal;
  lp: TByHandleFileInformation;
  tmp: TW32Temp;
begin
  result := false;
  if FileName = '' then
    exit;
  fn := W32(FileName, tmp);
  result := GetFileAttributesRaw(fn, Attr);
  if result and
     FollowLink and
     (Attr.dwFileAttributes and FILE_ATTRIBUTE_REPARSE_POINT <> 0) then
  begin
    // we need to follow a symbolic link
    f := 0;
    if Attr.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY <> 0 then
      f := FILE_FLAG_BACKUP_SEMANTICS; // to access folder handle
    FillCharFast(Attr, SizeOf(Attr), 0); // enough for FileExists()
    // raw file access seems better than FileGetSymLinkTarget() in our case
    // and it will be consistent on both FPC and Delphi (including pre-Unicode)
    // - if we require file information, it is likely we would like to access it
    // - note that FPC and Delphi RTL seems overcomplicated and non-consistent
    // about symbolic links: mORMot will share this function everywhere
    h := CreateFileW(fn, GENERIC_READ, FILE_SHARE_READ, nil, OPEN_EXISTING, f, 0);
    if ValidHandle(h) then
    begin
      if GetFileInformationByHandle(h, lp) then
      begin
        Attr.dwFileAttributes := lp.dwFileAttributes;
        Attr.ftCreationTime   := lp.ftCreationTime;
        Attr.ftLastAccessTime := lp.ftLastAccessTime;
        Attr.ftLastWriteTime  := lp.ftLastWriteTime;
        Attr.nFileSizeHigh    := lp.nFileSizeHigh;
        Attr.nFileSizeLow     := lp.nFileSizeLow;
      end
      else
        result := false;
      CloseHandle(h);
    end
    else
      result := GetLastSystemError = seBusy;
  end;
end;

function FileAgeToDateTime(const FileName: TFileName): TDateTime;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
  systim, loctim: TSystemTime;
begin
  if (FileName <> '') and
     GetFileAttributesInternal(FileName, fa) and
     FileTimeToSystemTime({%H-}fa.ftLastWriteTime, systim) and
     SystemTimeToTzSpecificLocalTime(nil, systim, loctim) then
    result := SystemTimeToDateTime(loctim)
  else
    result := 0;
end;

function FileAgeToUnixTimeUtc(const FileName: TFileName; AllowDir: boolean): TUnixTime;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
begin
  if (FileName <> '') and
     GetFileAttributesInternal(FileName, fa) and
     (AllowDir or ({%H-}fa.dwFileAttributes and faDirectory = 0)) then
    result := FileTimeToUnixTime(fa.ftLastWriteTime) // no local time conversion
  else
    result := 0;
end;

function FileTimeToDosTime(const ft: FILETIME): integer;
var
  lst: TSystemTime;
  lft: TFileTime;
begin
  result := 0;
  if FileTimeToLocalSystemTime(ft, lst) and // no FileTimeToLocalFileTime
     SystemTimeToFileTime(lst, lft) then
    FileTimeToDosDateTime(lft, LongRec(result).Hi, LongRec(result).Lo);
end;

function FileAgeToWindowsTime(F: THandle): integer;
var
  wt: FILETIME;
begin
  result := 0;
  if ValidHandle(F) and
     GetFileTime(F, nil, nil, @wt) then
    result := FileTimeToDosTime(wt);
end;

function FileSetDateFromWindowsTime(const Dest: TFileName; WinTime: integer): boolean;
begin
  result := FileSetDate(Dest, WinTime) = 0; // we already are on Windows
end;

function FileSetDateFromUnixUtc(const Dest: TFileName; Time: TUnixTime): boolean;
var
  h: THandle;
  ft: TFileTime;
begin
  result := false;
  if (Dest = '') or
     (Time = 0) then
    exit;
  h := FileOpen(Dest, fmOpenWriteShared); // may be read by another thread
  if not ValidHandle(h) then
    exit;
  UnixTimeToFileTime(Time, ft);
  result := SetFileTime(h, nil, nil, @ft);
  FileClose(h);
end;

function SearchRecToWindowsTime(const F: TSearchRec): integer;
begin // don't use F.Time since latest Delphi (and FPC) RTL deprecated it
 result := FileTimeToDosTime(F.FindData.ftLastWriteTime);
end;

function SearchRecToDateTime(const F: TSearchRec): TDateTime;
var
  lst: TSystemTime;
begin // don't use F.Time since latest Delphi (and FPC) RTL deprecated it
  if FileTimeToLocalSystemTime(F.FindData.ftLastWriteTime, lst) then
    result := SystemTimeToDateTime(lst) // no FileTimeToLocalFileTime
  else
    result := 0;
end;

function SearchRecToUnixTimeUtc(const F: TSearchRec): TUnixTime;
begin // return the search record timestamp with no local time conversion
  result := FileTimeToUnixTime(F.FindData.ftLastWriteTime);
end;

function FileInfoByHandle(aFileHandle: THandle; FileId, FileSize: PInt64;
  LastWriteAccess, FileCreateDateTime: PUnixMSTime; FileAttr: PCardinal): boolean;
var
  mtime, atime, ctime: Int64;
  lp: TByHandleFileInformation;
begin
  result := GetFileInformationByHandle(aFileHandle, lp);
  if not result then
    exit;
  if FileId <> nil then
  begin
    PInt64Rec(FileId)^.lo := lp.nFileIndexLow;
    PInt64Rec(FileId)^.hi := lp.nFileIndexHigh;
  end;
  if FileSize <> nil then
  begin
    PInt64Rec(FileSize)^.lo := lp.nFileSizeLow;
    PInt64Rec(FileSize)^.hi := lp.nFileSizeHigh;
  end;
  if FileAttr <> nil then
    FileAttr^ := lp.dwFileAttributes;
  if (LastWriteAccess = nil) and
     (FileCreateDateTime = nil) then
    exit;
  mtime := FileTimeToUnixMSTime(lp.ftLastWriteTime);
  if LastWriteAccess <> nil then
    LastWriteAccess^ := mtime;
  if FileCreateDateTime = nil then
    exit;
  atime := FileTimeToUnixMSTime(lp.ftLastAccessTime);
  ctime := FileTimeToUnixMSTime(lp.ftCreationTime);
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

function FileIsExecutable(const FileName: TFileName): boolean;
var
  header: word;
begin
  result := BufferFromFile(FileName, @header, SizeOf(header)) and
            (header = $5A4D); // DOS Magic Number
end;

function GetModuleHandleExW(dwFlags: cardinal; lpModuleName: pointer;
 var phModule: PtrUInt): BOOL; stdcall; external kernel32;

const
  GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT = $00000002;
  GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS       = $00000004;

function GetExecutableBase(aAddress: pointer): PtrUInt;
var
  hm: PtrUInt;
begin
  if aAddress = nil then
    result := PtrUInt(HInstance) // current exe/dll
  else if GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS or
            GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT, aAddress, hm) then
    result := hm
  else
    result := 0;
end;

function GetExecutableName(aAddress: pointer; aBase: PPtrUInt;
  aSymbol: PPUtf8Char): TFileName;
var
  tmp: TW32Temp;
  base, len: PtrUInt;
begin
  result := '';
  base := GetExecutableBase(aAddress);
  if base = 0 then
    exit; // not found
  if aBase <> nil then
    aBase^ := base;
  if aSymbol <> nil then
    aSymbol^ := nil; // no simple API on Windows to retrieve the symbol name
  len := GetModuleFileNameW(HMODULE(base), @tmp, SizeOf(tmp));
  if len <> 0 then
    Win32PWideCharToString(@tmp, len, string(result));
end;

function IsCurrentExecutable(aAddress: pointer): boolean;
begin
  result := GetExecutableBase(aAddress) = PtrUInt(HInstance); // current exe/dll
end;

{$ifdef ISDELPHI} // FPC pre-loads all its resources in memory
procedure _OsLoadResString(Rec: PResStringRec; var Res: string);
var
  tmp: array[0 .. 4095] of Char;
begin
  Res := '';
  if Rec <> nil then
    if Rec^.Identifier < 64 shl 10 then
      SetString(Res, tmp, LoadString(FindResourceHInstance(Rec^.Module^),
        Rec^.Identifier, @tmp, SizeOf(tmp))) // proper WinAPI call
    else
      Res := PChar(Rec^.Identifier);
end;
{$endif ISDELPHI}

function FileIsWritable(const FileName: TFileName): boolean;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
begin
  result := (FileName <> '') and
            GetFileAttributesInternal(FileName, fa) and
            (fa.dwFileAttributes and faReadOnly = 0);
end;

function FileExists(const FileName: TFileName; FollowLink, CheckAsDir: boolean): boolean;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
begin
  result := (FileName <> '') and
            GetFileAttributesInternal(FileName, fa, FollowLink) and
            ((fa.dwFileAttributes and faDirectory <> 0) = CheckAsDir);
end;

function FileSize(const FileName: TFileName): Int64;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
begin
  if (FileName <> '') and
     GetFileAttributesInternal(FileName, fa) and
     (fa.dwFileAttributes and faDirectory = 0) then
    result := Qword(fa.nFileSizeHigh) shl 32 + fa.nFileSizeLow
  else
    result := 0;
end;

function FileInfoByName(const FileName: TFileName; out FileSize: Int64;
  out FileTimestampUtc: TUnixMSTime; FileAttr: PInteger): boolean;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
begin
  result := (FileName <> '') and
            GetFileAttributesInternal(FileName, fa);
  if not result then
    exit;
  if fa.dwFileAttributes and faDirectory = 0 then
  begin
    PInt64Rec(@FileSize)^.Lo := fa.nFileSizeLow;
    PInt64Rec(@FileSize)^.Hi := fa.nFileSizeHigh;
  end
  else
    FileSize := -1; // FileName is a folder
  FileTimestampUtc := FileTimeToUnixMSTime(fa.ftLastWriteTime); // no local time
  if FileAttr <> nil then
    FileAttr^ := fa.dwFileAttributes;
end;

function FileIsSymLink(const FileName: TFileName): boolean;
var
  fa: WIN32_FILE_ATTRIBUTE_DATA;
begin
  result := (FileName <> '') and
            GetFileAttributesInternal(FileName, fa, {followlink=}false) and
            (fa.dwFileAttributes and FILE_ATTRIBUTE_REPARSE_POINT <> 0);
end;

function GetFileSizeEx(hFile: THandle; var FileSize: Int64): BOOL;
  stdcall; external kernel32;

function FileSize(F: THandle): Int64;
begin
  if (PtrInt(F) <= 0) or
     not GetFileSizeEx(F, result) then
    result := 0;
end;

function FileSeek64(Handle: THandle; const Offset: Int64;
  Origin: cardinal): Int64;
var
  r: TQWordRec;
begin
  r.V := Offset;
  r.L := SetFilePointer(Handle, r.L, @r.H, Origin);
  if (r.Li = -1) and
     (GetLastError <> 0) then
    result := -1
  else
    result := r.V;
end;

function SetCurrentDir(const NewDir: TFileName): boolean;
var
  tmp: TW32Temp;
begin
  result := (NewDir <> '') and
            SetCurrentDirectoryW(W32(NewDir, tmp));
end;

function DeleteFile(const aFileName: TFileName): boolean;
var
  tmp: TW32Temp;
begin
  result := (aFileName <> '') and
            DeleteFileW(W32(aFileName, tmp));
end;

function RenameFile(const aOld, aNew: TFileName): boolean;
var
  o, n: TW32Temp;
begin
  result := (aOld <> '') and
            (aNew <> '') and
            MoveFileW(W32(aOld, o), W32(aNew, n));
end;

const // not defined on oldest FPC
  MOVEFILE_REPLACE_EXISTING = $00000001;
  MOVEFILE_WRITE_THROUGH    = $00000008;

function ReplaceFile(const aOld, aNew: TFileName): boolean;
var
  o, n: TW32Temp;
begin
  result := (aOld <> '') and
            (aNew <> '') and
            MoveFileExW(W32(aOld, o), W32(aNew, n),
              MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH);
end;

function RemoveDir(const aDirName: TFileName): boolean;
var
  tmp: TW32Temp;
begin
  result := (aDirName <> '') and
            RemoveDirectoryW(W32(aDirName, tmp));
end;

function FileShare(aMode: integer): DWord;
begin
  case (aMode and $f0) of
    fmShareRead:       // fmShareDenyWrite = $20
      result := FILE_SHARE_READ;
    fmShareWrite:      // fmShareDenyRead = $30
      result := FILE_SHARE_WRITE;
    {$ifndef HASSAFEINLINE}
    $f0, // fmCreate=$ffff on oldest Delphi 7-2009 :( -> assume shared R+W
    {$endif HASSAFEINLINE}
    fmShareReadWrite:  // fmShareDenyNone = $40
      result := FILE_SHARE_READ or FILE_SHARE_WRITE;
  else
    result := 0;
  end;
end;

function FileCreate(const aFileName: TFileName; aMode, aRights: integer): THandle;
var
  tmp: TW32Temp;
begin
  // aRights parameter is just ignored on Windows
  if aFileName = '' then
    result := INVALID_HANDLE_VALUE
  else
    result := CreateFileW(W32(aFileName, tmp), GENERIC_READ or GENERIC_WRITE,
      FileShare(aMode), nil, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, 0);
end;

const
  FILE_WRITE_ATTRIBUTES = $0100; // not defined on oldest Delphi
  FILE_ACCESS: array[fmOpenRead .. fmOpenReadWrite {0..2}] of DWord = (
    GENERIC_READ,                                            // fmOpenRead
    GENERIC_WRITE,                                           // fmOpenWrite
    GENERIC_READ or GENERIC_WRITE or FILE_WRITE_ATTRIBUTES); // fmOpenReadWrite

// W32() will support length > MAX_PATH even if aFileName is UnicodeString
function FileOpen(const aFileName: TFileName; aMode: integer): THandle;
var
  tmp: TW32Temp;
begin
  if aFileName = '' then
    result := INVALID_HANDLE_VALUE
  else
   result := CreateFileW(W32(aFileName, tmp), FILE_ACCESS[aMode and 3],
      FileShare(aMode), nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
end;

// atomically open or create without truncating another writer's log
function FileOpenOrCreateForLog(const aFileName: TFileName): THandle;
var
  tmp: TW32Temp;
begin
  if aFileName = '' then
    result := INVALID_HANDLE_VALUE
  else
    result := CreateFileW(W32(aFileName, tmp), GENERIC_READ or GENERIC_WRITE,
      FILE_SHARE_READ, nil, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, 0);
end;

function FileSetDateFrom(const Dest: TFileName; SourceHandle: THandle): boolean;
var
  ft: TFileTime;
  d: THandle;
begin
  if (Dest = '') or
     not ValidHandle(SourceHandle) then
    result := false
  else
  begin
    d := FileOpen(Dest, fmOpenWrite);
    if ValidHandle(d) then
    begin
      result := GetFileTime(SourceHandle, nil, nil, @ft) and
                SetFileTime(d, nil, nil, @ft);
      FileClose(d);
    end
    else
      result := false;
  end;
end;

function FileSetDateFrom(const Dest, Source: TFileName): boolean;
var
  s: THandle;
begin
  result := false;
  if (Dest = '') or
     (Source = '') then
    exit;
  s := FileOpen(Source, fmOpenReadShared);
  if not ValidHandle(s) then
    exit;
  result := FileSetDateFrom(Dest, s);
  FileClose(s);
end;

procedure FileSetAttr(const FileName: TFileName; Attr: integer); // internal
var
  tmp: TW32Temp;
begin
  if FileName <> '' then
    SetFileAttributesW(W32(FileName, tmp), Attr);
end;

procedure FileSetHidden(const FileName: TFileName; ReadOnly: boolean);
const
  FLAGS: array[boolean] of integer = (
    FILE_ATTRIBUTE_HIDDEN,
    FILE_ATTRIBUTE_HIDDEN or FILE_ATTRIBUTE_READONLY);
begin
  FileSetAttr(FileName, FLAGS[ReadOnly]);
end;

procedure FileSetSticky(const FileName: TFileName);
begin
  FileSetAttr(FileName, FILE_ATTRIBUTE_HIDDEN or FILE_ATTRIBUTE_SYSTEM);
end;

function FileSetTime(const FileName: TFileName;
  const Created, Accessed, Written: Int64): boolean;
var
  tmp: TW32Temp;
  h: THandle;
  pct, pat, pwt: pointer;
begin
  result := false;
  h := CreateFileW(W32(FileName, tmp), FILE_WRITE_ATTRIBUTES,
    FILE_SHARE_READ, nil, OPEN_ALWAYS, 0, 0);
  if ValidHandle(h) then
    try
      // some input code may not set all properties: use what we got
      if Created <> 0 then
        pct := @Created
      else if Written <> 0 then
        pct := @Written
      else if Accessed <> 0 then
        pct := @Accessed
      else
        exit;
      if Accessed <> 0 then
        pat := @Accessed
      else if Written <> 0 then
        pat := @Written
      else
        pat := @Created;
      if Written <> 0 then
        pwt := @Written
      else if Created <> 0 then
        pwt := @Created
      else
        pwt := @Accessed;
      result := SetFileTime(h, pct, pat, pwt);
    finally
      CloseHandle(h);
    end;
end;

function IsExpandedPath(const FileName: TFileName): boolean;
begin
  result := (FileName = '') or
     ((FileName[2] = ':') and
      (length(FileName) < MAX_PATH) and
      (ord(FileName[1]) in [ord('A')..ord('Z'), ord('a')..ord('z')]) and
      (Pos('..', FileName) = 0)); // seems already expanded
end;

function ExpandFileName(const FileName: TFileName): TFileName;
var
  w: PWideChar;
  t1, t2: TW32Temp;
begin
  result := FileName;
  if IsExpandedPath(FileName) then
    exit; // it seems to be already expanded 
  w := W32(FileName, t1);
  if w = nil then
    exit;
  if not IsExtendedPathNameW(w) then // W32() may have converted w^ to \\?\
    if Win32FullPathW(w, @t2, high(t2)) then
      w := @t2 // full expanded file name from Windows API
    else
      exit; // GetFullPathNameW() failure or W32_MAX overflow
  Win32PWideCharToFileName(w, result);
end;

function CopyFile(const Source, Target: TFileName; FailIfExists: boolean): boolean;
var
  s, t: TW32Temp;
begin
  result := false;
  if (Source <> '') and
     (Target <> '') then
    if Windows.CopyFileW(W32(Source, s), W32(Target, t), FailIfExists) then
      result := true
    else if not FailIfExists then
      DeleteFile(Target); // remove any partial file
end;

const
  SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE = 2; // try devmode first
var
  CreateSymbolicLinkW: function(lpSymlinkFileName, lpTargetFileName: PWideChar;
    dwFlags: DWord): byte; stdcall; // BYTEBOOL, not BOOL
  CreateSymbolicLinkFlags: DWord = SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE;

function FileSymLink(const SymLink, Target: TFileName): boolean;
var
  s, t: TW32Temp;
  sw, tw: PWideChar;
begin
  result := (SymLink <> '') and
            Assigned(CreateSymbolicLinkW) and // Vista+
            FileExists(Target);
  if not result then
    exit;
  sw := W32(SymLink, s);
  tw := W32(Target, t);
  result := CreateSymbolicLinkW(sw, tw, CreateSymbolicLinkFlags) <> 0;
  if not result and
     (CreateSymbolicLinkFlags <> 0) and
     (GetLastError = ERROR_INVALID_PARAMETER) then
  begin
    CreateSymbolicLinkFlags := 0; // fallback
    result := CreateSymbolicLinkW(sw, tw, 0) <> 0;
  end;
  if result and
     (wsWine in WindowsSpecs) then // some Wine stub always returns true
    result := FileIsSymLink(SymLink);
end;

function ValidHandle(Handle: THandle): boolean;
begin
  result := PtrInt(Handle) > 0;
end;

function FileOpenSequentialRead(const FileName: TFileName): integer;
var
  tmp: TW32Temp;
begin
  result := CreateFileW(W32(FileName, tmp), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING,
    FILE_FLAG_SEQUENTIAL_SCAN, 0);
end;

function FileIsReadable(const aFileName: TFileName): boolean;
var
  tmp: TW32Temp;
  h: THandle;
begin
  h := CreateFileW(W32(aFileName, tmp), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);
  result := ValidHandle(h);
  if result then
    CloseHandle(h);
end;

threadvar // mandatory: GetTickCount seems per-thread on XP :(
  LastTickXP: TQWordRec;

function GetTickCount64ForXP: Int64; stdcall;
var
  t32: cardinal;
  p: PQWordRec;
begin
  // warning: GetSystemTimeAsFileTime() is fast, but not monotonic!
  t32 := Windows.GetTickCount; // we only have the 32-bit counter on XP
  p := @LastTickXP;
  if t32 < p^.L then // wrap-up overflow after 49.7 days
    inc(p^.H);
  p^.L := t32;
  result := p^.V;
end; // warning: FPC's GetTickCount64 doesn't handle 49.7 days wrap on XP :(

procedure InitializeSRWLockForXP(var P: pointer); stdcall;
begin
  PLightLock(@P)^.Init; // our TLightLock is good enough on XP
end;

procedure AcquireSRWLockExclusiveForXP(var P: pointer); stdcall;
begin
  PLightLock(@P)^.Lock;
end;

procedure ReleaseSRWLockExclusiveForXP(var P: pointer); stdcall;
begin
  PLightLock(@P)^.UnLock;
end;

function GetTickSec: cardinal;
begin
  result := GetTickCount64 div MilliSecsPerSec;
end;

function GetUptimeSec: cardinal;
begin
  result := GetTickCount64 div MilliSecsPerSec; // good enough
end;

procedure SleepHiRes(ms: cardinal);
begin
  if ms <> 0 then
    Windows.Sleep(ms) // follow the HW timer: typically up to 16ms on Windows
  else
    SwitchToThread;
end;


// Win8+ WaitOnAddress/WakeByAddressSingle futex-like efficient API
// see also warnings at https://devblogs.microsoft.com/oldnewthing/20160826-00
var
  // function returns when Address^ differs from the value at CompareAddress^
  WaitOnAddress: function(Address, CompareAddress: pointer;
    AddressSize, dwMilliseconds: PtrUInt): BOOL; stdcall;
  WakeByAddressSingle, WakeByAddressAll: procedure(Address: pointer); stdcall;

procedure _OsWaitOnValue(Value: PCardinal; Expected, TimeoutMS: cardinal);
begin
  WaitOnAddress(Value, @Expected, SizeOf(Expected), TimeOutMS); // Win8+ API
end;

// used only on XP/Vista/7 as fallback - follow FPC RTL PRTLEvent syntax
type
  PRTLEvent = pointer;

function RTLEventCreate: PRTLEvent;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := pointer(Windows.CreateEvent(nil, false, false, nil));
end;

procedure RTLEventDestroy(state: PRTLEvent);
  {$ifdef HASINLINE} inline; {$endif}
begin
  Windows.CloseHandle(THandle(state));
end;

procedure RTLEventSetEvent(state: PRTLEvent);
  {$ifdef HASINLINE} inline; {$endif}
begin
  Windows.SetEvent(THandle(state));
end;

procedure RTLEventResetEvent(state: PRTLEvent);
  {$ifdef HASINLINE} inline; {$endif}
begin
  Windows.ResetEvent(THandle(state));
end;

function RtlWaitFor(state: PRTLEvent; timeout: cardinal; notif: boolean): boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin // Windows API returns true if it was signaled
  result := WaitForSingleObject(THandle(state), timeout) = WAIT_OBJECT_0;
end;

// thread naming and "int 3" debug opcode only validated on Delphi Wintel
{$ifndef WINTELDELPHI}
  {$define NOSETTHREADNAME}
{$endif WINTELDELPHI}

const
  // see http://msdn.microsoft.com/en-us/library/xcb2z8hs
  cSetThreadNameException = $406D1388;

{$ifdef NOSETTHREADNAME} // only available on Delphi Wintel

procedure RawSetThreadName(ThreadID: TThreadID; const Name: RawUtf8);
begin
end;

procedure DebuggerBreak;
begin
end;

{$else}

procedure RawSetThreadName(ThreadID: TThreadID; const Name: RawUtf8);
var
  s: AnsiString;
  {$ifndef ISDELPHIXE2}
  info: record
    FType: LongWord;     // must be 0x1000
    FName: PAnsiChar;    // pointer to name (in user address space)
    FThreadID: LongWord; // thread ID (-1 indicates caller thread)
    FFlags: LongWord;    // reserved for future use, must be zero
  end;
  {$endif ISDELPHIXE2}
begin
  if not IsDebuggerPresent then
    exit;
  s := AnsiString(Name);
  {$ifdef ISDELPHIXE2}
  TThread.NameThreadForDebugging(s, ThreadID); // use
  {$else}
  info.FType := $1000;
  info.FName := pointer(s);
  info.FThreadID := ThreadID;
  info.FFlags := 0;
  try
    RaiseException(
      cSetThreadNameException, 0, SizeOf(info) div SizeOf(LongWord), @info);
  except
    {ignore}
  end;
  {$endif ISDELPHIXE2}
end;

procedure DebuggerBreak;
asm
    int  3
end;

{$endif NOSETTHREADNAME}

function RawKillThread(Thread: TThread): boolean;
begin
  result := (Thread <> nil) and
            Windows.TerminateThread(Thread.Handle, 777);
end;

procedure ResetCpuSet(out CpuSet: TCpuSet);
begin
  CpuSet := 0;
end;

function SetThreadMaskAffinity(Thread: TThread; const Mask: TCpuSet): boolean;
begin
  result := (Thread <> nil) and
            (Windows.SetThreadAffinityMask(Thread.Handle, Mask) <> 0);
end;

function GetProcessAffinityMask(hProcess: THandle;
  var lpProcessAffinityMask, lpSystemAffinityMask: TCpuSet): BOOL;
    stdcall; external kernel32; // redefined for Delphi 7 compatibility

function GetMaskAffinity(out CpuSet: TCpuSet): boolean;
var
  process, thread: TCpuSet;
begin
  result := GetProcessAffinityMask(GetCurrentProcess, process, thread);
  if result then
    CpuSet := process;
end;

type
  // avoid linking of ComObj.pas just for EOleSysError - same for Delphi and FPC
  EOleSysError = class(Exception)
  public
    ErrorCode: cardinal;
  end;

{$ifndef NOEXCEPTIONINTERCEPT}

type
  // https://docs.microsoft.com/en-us/archive/blogs/yizhang/interpreting-hresults-returned-from-netclr-0x8013xxxx
  // see also https://referencesource.microsoft.com/#mscorlib/system/__hresults.cs
  TDotNetException = (
    _Access,                            // $8013151a
    _AmbiguousMatch,                    // $8000211d
    _appdomainUnloaded,                 // $80131015
    _Application,                       // $80131600
    _Argument,                          // $80070057
    _ArgumentNull,                      // $80004003
    _ArgumentOutOfRange,                // $80131502
    _Arithmetic,                        // $80070216
    _ArrayTypeMismatch,                 // $80131503
    _BadImageFormat,                    // $8007000b
    _CannotUnloadappdomain,             // $80131015
    _ContextMarshal,                    // $80090020
    _Cryptographic,                     // $80004001
    _CryptographicUnexpectedOperation,  // $80131431
    _CustomAttributeFormat,             // $80131537
    _DirectoryNotFound,                 // $80070003
    _DirectoryNotFound2,                // $80030003
    _DivideByZero,                      // $80020012
    _DllNotFound,                       // $80131524
    _DuplicateWaitObject,               // $80131529
    _EndOfStream,                       // $80070026
    _EntryPointNotFound,                // $80131522
    _,                                  // $80131500 - name is plain Exception
    _ExecutionEngine,                   // $80131506
    _External,                          // $80004005
    _FieldAccess,                       // $80131507
    _FileLoad,                          // $80131621
    _FileLoad2,                         // $80131018
    _FileNotFound,                      // $80070002
    _Format,                            // $80131537
    _IndexOutOfRange,                   // $80131508
    _InvalidCast,                       // $80004002
    _InvalidComObject,                  // $80131527
    _InvalidFilterCriteria,             // $80131601
    _InvalidOleVariantType,             // $80131531
    _InvalidOperation,                  // $80131509
    _InvalidProgram,                    // $8013153a
    _IO,                                // $80131620
    _IsolatedStorage,                   // $80131450
    _MarshalDirective,                  // $80131535
    _MethodAccess,                      // $80131510
    _MissingField,                      // $80131511
    _MissingManifestResource,           // $80131532
    _MissingMember,                     // $80131512
    _MissingMethod,                     // $80131513
    _MulticastNotSupported,             // $80131514
    _NotFiniteNumber,                   // $80131528
    _NotImplemented,                    // $80004001
    _NotSupported,                      // $80131515
    _NullReference,                     // $80004003
    _OutOfMemory,                       // $8007000e
    _Overflow,                          // $80131516
    _PlatformNotSupported,              // $80131539
    _Policy,                            // $80131416
    _Rank,                              // $80131517
    _ReflectionTypeLoad,                // $80131602
    _Remoting,                          // $8013150b
    _RemotingTimeout,                   // $8013150b
    _SafeArrayTypeMismatch,             // $80131533
    _SafeArrayRankMismatch,             // $80131538
    _Security,                          // $8013150a
    _SEH,                               // $80004005
    _Serialization,                     // $8013150c
    _Server,                            // $8013150e
    _StackOverflow,                     // $800703e9
    _SUDSGenerator,                     // $80131500
    _SUDSParser,                        // $80131500
    _SynchronizationLock,               // $80131518
    _System,                            // $80131501
    _Target,                            // $80131603
    _TargetInvocation,                  // $80131604
    _TargetParameterCount,              // $80138002
    _ThreadAbort,                       // $80131530
    _ThreadInterrupted,                 // $80131519
    _ThreadState,                       // $80131520
    _ThreadStop,                        // $80131521
    _TypeInitialization,                // $80131534
    _TypeLoad,                          // $80131522
    _TypeUnloaded,                      // $80131013
    _UnauthorizedAccess,                // $80070005
    _InClassConstructor,                // $80131543
    _KeyNotFound,                       // $80131577
    _InsufficientStack,                 // $80131578
    _InsufficientMemory,                // $8013153d
    _Verification,                      // $8013150d
    _HostProtection,                    // $80131640
    _MinGrantFailed,                    // $80131417
    _Crypto,                            // $80131430
    _CryptoUnexOper,                    // $80131431
    _Overflow2,                         // $8002000a
    _InvalidName,                       // $80131047
    _TypeMismatch);                     // $80028ca0
const
  DOTNET_EXCEPTIONHRESULT: array[TDotNetException] of cardinal = (
    $8013151a,  // AccessException
    $8000211d,  // AmbiguousMatchException
    $80131015,  // appdomainUnloadedException
    $80131600,  // ApplicationException
    $80070057,  // ArgumentException
    $80004003,  // ArgumentNullException
    $80131502,  // ArgumentOutOfRangeException
    $80070216,  // ArithmeticException
    $80131503,  // ArrayTypeMismatchException
    $8007000b,  // BadImageFormatException
    $80131015,  // CannotUnloadappdomainException
    $80090020,  // ContextMarshalException
    $80004001,  // CryptographicException
    $80131431,  // CryptographicUnexpectedOperationException
    $80131537,  // CustomAttributeFormatException
    $80070003,  // DirectoryNotFoundException
    $80030003,  // DirectoryNotFound2Exception
    $80020012,  // DivideByZeroException
    $80131524,  // DllNotFoundException
    $80131529,  // DuplicateWaitObjectException
    $80070026,  // EndOfStreamException
    $80131522,  // EntryPointNotFoundException
    $80131500,  // Exception
    $80131506,  // ExecutionEngineException
    $80004005,  // ExternalException
    $80131507,  // FieldAccessException
    $80131621,  // FileLoadException
    $80131018,  // FileLoad2Exception
    $80070002,  // FileNotFoundException
    $80131537,  // FormatException
    $80131508,  // IndexOutOfRangeException
    $80004002,  // InvalidCastException
    $80131527,  // InvalidComObjectException
    $80131601,  // InvalidFilterCriteriaException
    $80131531,  // InvalidOleVariantTypeException
    $80131509,  // InvalidOperationException
    $8013153a,  // InvalidProgramException
    $80131620,  // IOException
    $80131450,  // IsolatedStorageException
    $80131535,  // MarshalDirectiveException
    $80131510,  // MethodAccessException
    $80131511,  // MissingFieldException
    $80131532,  // MissingManifestResourceException
    $80131512,  // MissingMemberException
    $80131513,  // MissingMethodException
    $80131514,  // MulticastNotSupportedException
    $80131528,  // NotFiniteNumberException
    $80004001,  // NotImplementedException
    $80131515,  // NotSupportedException
    $80004003,  // NullReferenceException
    $8007000e,  // OutOfMemoryException
    $80131516,  // OverflowException
    $80131539,  // PlatformNotSupportedException
    $80131416,  // PolicyException
    $80131517,  // RankException
    $80131602,  // ReflectionTypeLoadException
    $8013150b,  // RemotingException
    $8013150b,  // RemotingTimeoutException
    $80131533,  // SafeArrayTypeMismatchException
    $80131538,  // SafeArrayRankMismatchException
    $8013150a,  // SecurityException
    $80004005,  // SEHException
    $8013150c,  // SerializationException
    $8013150e,  // ServerException
    $800703e9,  // StackOverflowException
    $80131500,  // SUDSGeneratorException
    $80131500,  // SUDSParserException
    $80131518,  // SynchronizationLockException
    $80131501,  // SystemException
    $80131603,  // TargetException
    $80131604,  // TargetInvocationException
    $80138002,  // TargetParameterCountException
    $80131530,  // ThreadAbortException
    $80131519,  // ThreadInterruptedException
    $80131520,  // ThreadStateException
    $80131521,  // ThreadStopException
    $80131534,  // TypeInitializationException
    $80131522,  // TypeLoadException
    $80131013,  // TypeUnloadedException
    $80070005,  // UnauthorizedAccessException
    $80131543,  // InClassConstructorException
    $80131577,  // KeyNotFoundException
    $80131578,  // InsufficientStackException
    $8013153d,  // InsufficientMemoryException
    $8013150d,  // VerificationException
    $80131640,  // HostProtectionException
    $80131417,  // MinGrantFailedException
    $80131430,  // CryptoException
    $80131431,  // CryptoUnexOperException
    $8002000a,  // Overflow2Exception
    $80131047,  // InvalidNameException
    $80028ca0); // TypeMismatchException

function Win32DotNetExceptions(code: cardinal; var dest: ShortString): boolean;
var
  e: TDotNetException;
  ps: PByteArray;
  p: PAnsiChar;
begin
  result := false;
  if integer(code) >= 0 then // not $80xxxxxx values
    exit;
  dest[0] := #0;
  for e := low(e) to high(e) do
    // manual loop: the same error code can appear several times
    if DOTNET_EXCEPTIONHRESULT[e] = code then
    begin
      ps := pointer(GetEnumNameRtti(TypeInfo(TDotNetException), ord(e)));
      if ps^[0] = 0 then
        continue;
      if dest[0] = #0 then
        dest := ' [.NET/CLR unhandled'
      else if PtrUInt(dest[0]) + ps^[0] >= PtrUInt(high(dest)) then
        break; // paranoid
      p := @dest[ord(dest[0]) + 1];
      p^ := ' '; // replace leading '_' by ' '
      MoveFast(ps^[2], p[1], ps^[0] - 1);
      inc(dest[0], ps^[0]);
      AppendShort('Exception', dest);
      result := true;
    end;
  if result then
    AppendShortCharSafe(']', dest)
end;

function TSynLogExceptionContext.AdditionalInfo(var dest: ShortString): boolean;
begin
  result := ClassInheritsFromName(EClass, 'EOleSysError') and
            Win32DotNetExceptions(EOleSysError(EInstance).ErrorCode, dest);
end;

var
  _RawLogException: TOnRawLogException;

{$ifdef CPU64}
  {$define WITH_VECTOREXCEPT}     // Win64 SEH AddVectoredExceptionHandler API
{$else}
  {$ifdef FPC}
    {$ifdef FPC_USE_WIN32_SEH}
      {$define WITH_VECTOREXCEPT} // Win32 SEH since FPC 3.2
    {$else}                       // Win32 < FPC 3.2, Linux/POSIX
      {$define WITH_RAISEPROC}    // RaiseProc is set in main mormot.core.os.pas
    {$endif FPC_USE_WIN32_SEH}
  {$else}
    {$define WITH_RTLUNWINDPROC}  // global raw i386 asm on Delphi Win32
  {$endif FPC}
{$endif CPU64}
{$ifdef HASRAISEEXCEPTOBJPROC}    // Delphi 2009+ new global variable
  {$define WITH_RAISEEXCEPTOBJPROC} // direct support of Delphi exceptions
{$endif HASRAISEEXCEPTOBJPROC}      // (also with WITH_VECTOREXCEPT)

{$ifndef KEEP_STACKFRAMES}
{$STACKFRAMES ON} // we need {$W+} stack frame for the backtrace API calls below
{$endif KEEP_STACKFRAMES}

{$ifdef WITH_RAISEPROC}
  // RaiseProc redirection is implemented in the main mormot.core.os.pas
{$else}

type
  PExceptionRecord = ^TExceptionRecord;
  TExceptionRecord = record
    ExceptionCode: DWord;
    ExceptionFlags: DWord;
    OuterException: PExceptionRecord;
    ExceptionAddress: PtrUInt;
    NumberParameters: integer;
    case {IsOsException:} boolean of
      true:
        (ExceptionInformation: array[0 .. 14] of PtrUInt);
      false: // ExceptionCode = cRtlException
        (ExceptAddr: PtrUInt;
         ExceptObject: Exception);
  end;
  TOnGetExceptionClass = function(const P: TExceptionRecord): ExceptClass;

const
  {$ifdef FPC}
  cRtlException  = $E0465043; // $E0 F P C
  {$else}
  cRtlException  = $0EEDFADE; // Delphi exception
  cLastException = $0EEDFAE5; // Delphi last fake exception (cDelphiExitFinally)
  {$endif FPC}

procedure LogExcept(stack: PPtrUInt; const Exc: TExceptionRecord);
var
  ctxt: TSynLogExceptionContext;
  backuplasterror: DWord;
begin
  if (Exc.ExceptionCode = cSetThreadNameException) or
     {$ifdef ISDELPHI}
     ((Exc.ExceptionCode > cRtlException) and
      (Exc.ExceptionCode <= cLastException)) or
     {$endif ISDELPHI}
     not Assigned(_RawLogException) then
    exit;
  backuplasterror := GetLastError;
  try
    ctxt.EStack := pointer(stack); // for manual unwinding on Delphi x86
    ctxt.EStackCount := 0;
    ctxt.ECode := Exc.ExceptionCode;
    if (Exc.ExceptionCode = cRtlException) and
       (Exc.ExceptObject <> nil) then
    begin
      if Exc.ExceptObject.InheritsFrom(Exception) then
      begin
        ctxt.EClass := PPointer(Exc.ExceptObject)^;
        {$ifdef FPC} // fpc_RaiseException() calls GetBacktrace() as needed
        if (Exc.NumberParameters >= 4) and
           (Exc.ExceptionInformation[2] < 63) and
           (Exc.ExceptionInformation[3] <> 0) then
        begin
          ctxt.EStackCount := Exc.ExceptionInformation[2];
          ctxt.EStack := pointer(Exc.ExceptionInformation[3]);
        end;
        {$endif FPC}
      end
      else
        ctxt.EClass := EExternalException;
      ctxt.EInstance := Exc.ExceptObject;
      ctxt.ELevel := sllException;
      ctxt.EAddr := Exc.ExceptAddr;
    end
    else
    begin
      {$ifndef LLVM}
      if Assigned(ExceptClsProc) then
        ctxt.EClass := TOnGetExceptionClass(ExceptClsProc)(Exc)
      else
      {$endif LLVM}
        ctxt.EClass := EExternal;
      ctxt.EInstance := nil;
      ctxt.ELevel := sllExceptionOS;
      ctxt.EAddr := Exc.ExceptionAddress;
    end;
    ctxt.ETimestamp := UnixTimeUtc; // the fastest API call possible
    _RawLogException(ctxt);
  except
    { ignore any nested exception }
  end;
  SetLastError(backuplasterror); // code above could have changed this
end;

{$ifdef WITH_VECTOREXCEPT}

type
  PExceptionInfo = ^TExceptionInfo;
  TExceptionInfo = packed record
    ExceptionRecord: PExceptionRecord;
    ContextRecord: pointer;
  end;

const
  EXCEPTION_CONTINUE_SEARCH = 0;

var // to register SynLogVectoredHandler once
  AddVectoredExceptionHandlerCalled: boolean;
  // RemoveVectoredContinueHandler() is available under 64 bit editions only

function AddVectoredExceptionHandler(FirstHandler: cardinal;
  VectoredHandler: pointer): PtrInt; stdcall; external kernel32;

function SynLogVectoredHandler(ExceptionInfo: PExceptionInfo): PtrInt; stdcall;
begin
  if Assigned(_RawLogException) then
    {$ifdef WITH_RAISEEXCEPTOBJPROC}
    if ExceptionInfo^.ExceptionRecord^.ExceptionCode <> cRtlException then
    {$endif WITH_RAISEEXCEPTOBJPROC}
      LogExcept(nil, ExceptionInfo^.ExceptionRecord^);
  result := EXCEPTION_CONTINUE_SEARCH;
end;

{$endif WITH_VECTOREXCEPT}

{$ifndef KEEP_STACKFRAMES}
{$STACKFRAMES OFF} // back to {$W-} normal state, as in mormot.defines.inc
{$endif KEEP_STACKFRAMES}

{$ifdef WITH_RTLUNWINDPROC} // Delphi Win32 general exception interceptor

var
  OldUnWindProc: pointer;

procedure SynRtlUnwind(TargetFrame, TargetIp: pointer;
  ExceptionRecord: PExceptionRecord; ReturnValue: pointer); stdcall;
asm
        cmp     dword ptr _RawLogException, 0
        jz      @old
        pushad
        mov     edx, ExceptionRecord
        test    edx, edx
        jz      @done
        {$ifdef WITH_RAISEEXCEPTOBJPROC} // duplicate no RaiseExceptObjProc
        mov     eax, dword ptr [edx].TExceptionRecord.ExceptionCode
        cmp     eax, cRtlException
        jb      @ok
        cmp     eax, cLastException
        jbe     @done                    // internal Delphi fake exceptions
@ok:    {$endif WITH_RAISEEXCEPTOBJPROC}
        mov     eax, TargetFrame
        mov     edx, ExceptionRecord
        call    LogExcept
@done:  popad
@old:   pop     ebp                      // hidden push ebp at asm level
        jmp     OldUnWindProc
end;

{$endif WITH_RTLUNWINDPROC}

{$endif WITH_RAISEPROC}

{$endif NOEXCEPTIONINTERCEPT}


{ TMemoryMap }

function TMemoryMap.DoMap(aCustomOffset: Int64): boolean;
begin
  with PInt64Rec(@fFileSize)^ do
    fMap := CreateFileMapping(fFile, nil, PAGE_READONLY, Hi, Lo, nil);
  if fMap = 0 then
    RaiseLastError('TMemoryMap.Map: CreateFileMapping');
  with PInt64Rec(@aCustomOffset)^ do
    fBuf := MapViewOfFile(fMap, FILE_MAP_READ, Hi, Lo, fBufSize);
  if fBuf = nil then
  begin
    // Windows failed to find a contiguous VA space -> fall back on direct read
    CloseHandle(fMap);
    fMap := 0;
  end;
  result := fMap <> 0;
end;

procedure TMemoryMap.DoUnMap;
begin
  if fMap <> 0 then
  begin
    UnmapViewOfFile(fBuf);
    CloseHandle(fMap);
    fMap := 0;
  end;
end;

type
  TProcessMemoryCounters = record
    cb: DWord;
    PageFaultCount: DWord;
    PeakWorkingSetSize: PtrUInt;
    WorkingSetSize: PtrUInt;
    QuotaPeakPagedPoolUsage: PtrUInt;
    QuotaPagedPoolUsage: PtrUInt;
    QuotaPeakNonPagedPoolUsage: PtrUInt;
    QuotaNonPagedPoolUsage: PtrUInt;
    PagefileUsage: PtrUInt;
    PeakPagefileUsage: PtrUInt;
  end;

const
  PROCESS_QUERY_LIMITED_INFORMATION = $1000;

var
  OSSafe: TLightLock; // when GlobalLock is overkill
  // PROCESS_QUERY_INFORMATION (XP) / PROCESS_QUERY_LIMITED_INFORMATION (Vista+)
  OpenProcessAccess: DWord;

  // Vista+/WS2008+ (use GetModuleFileNameEx on XP)
  QueryFullProcessImageNameW: function(hProcess: THandle; dwFlags: DWord;
    lpExeName: PWideChar; lpdwSize: PDWord): BOOL; stdcall;
  // PSAPI API late-binding via DelayedProc()
  GetProcessMemoryInfo: function(Process: THandle;
    var ppsmemCounters: TProcessMemoryCounters; cb: DWord): BOOL; stdcall;
  EnumProcesses: function(lpidProcess: PDWord; cb: DWord;
    var cbNeeded: DWord): BOOL; stdcall;
  GetModuleFileNameExW: function(hProcess: THandle; hModule: HMODULE;
    lpBaseName: PWideChar; nSize: DWord): DWord; stdcall;

function DelayedProc(var api; var lib: THandle;
  libname: PChar; procname: PAnsiChar): boolean;
var
  proc: pointer;
begin
  if pointer(api) = nil then
  begin
    proc := nil;
    OSSafe.Lock; // avoid race condition
    if lib = 0 then
      lib := Windows.LoadLibrary(libname);
    if lib >= 32 then
      proc := LibraryResolve(lib, procname)
    else
      lib := 1; // try to load the library once
    if proc = nil then
      proc := pointer(1); // mark non available
    pointer(api) := proc; // set it last
    OSSafe.UnLock;
  end;
  result := pointer(api) <> pointer(1);
end;

const
  PAGE_GUARD = $0100;
  PAGE_VALID = $00e6; // PAGE_READONLY or PAGE_READWRITE or PAGE_EXECUTE or
      // PAGE_EXECUTE_READ or PAGE_EXECUTE_READWRITE or PAGE_EXECUTE_WRITECOPY

var
  LastMemInfo: TMemoryBasicInformation; // simple cache

function SeemsRealPointer(p: pointer): boolean;
var
  meminfo: TMemoryBasicInformation;
begin
  result := false;
  if PtrUInt(p) <= 65535 then
    exit; // first 64KB is not a valid pointer by definition
  if (LastMemInfo.State <> 0) and
     (PtrUInt(p) - PtrUInt(LastMemInfo.BaseAddress) < PtrUInt(LastMemInfo.RegionSize)) then
    result := true // quick check against last valid memory region
  else
  begin
    // VirtualQuery API is slow but better than raising an exception
    // see https://stackoverflow.com/a/37547837/458259
    FillCharFast(meminfo, SizeOf(meminfo), 0);
    result := (VirtualQuery(p, meminfo, SizeOf(meminfo)) = SizeOf(meminfo)) and
              (meminfo.State = MEM_COMMIT) and
              (PtrUInt(p) - PtrUInt(meminfo.BaseAddress) < PtrUInt(meminfo.RegionSize)) and
              (meminfo.Protect and PAGE_VALID <> 0) and
              (meminfo.Protect and PAGE_GUARD = 0);
    if result then
      LastMemInfo := meminfo;
  end;
end;

var
  PsapiDll: THandle;

function EnumAllProcesses: TCardinalDynArray;
var
  n, count: cardinal;
begin
  result := nil;
  if not DelayedProc(EnumProcesses, PsapiDll, psapi, 'EnumProcesses') then
    exit;
  count := 0;
  n := 2048; // retrieve 2KB of IDs, i.e. 512 processes, by default
  repeat
    SetLength(result, n);
    if EnumProcesses(pointer(result), n * 4, count) then
      count := count shr 2 // from bytes to count
    else
      count := 0; // error
    if count < n then
      break;
    // count=n if buffer was too small
    inc(n, 1024);
  until n > 8192;
  if count = 0 then
    result := nil // on error
  else
    DynArrayFakeLength(result, count); // no realloc
end;

function EnumProcessName(PID: cardinal): RawUtf8;
var
  h: THandle;
  len: DWord;
  name: TWide4K;
begin
  FastAssignNew(result);
  if PID = 0 then
    exit;
  h := OpenProcess(OpenProcessAccess, false, PID);
  if h <> 0 then
    try
      if Assigned(QueryFullProcessImageNameW) then
      begin
        len := high(name);
        if QueryFullProcessImageNameW(h, 0, name, @len) then
          Unicode_ToUtf8(name, len, result);
      end
      else if DelayedProc(GetModuleFileNameExW, PsapiDll, psapi,
                'GetModuleFileNameExW') and
              (GetModuleFileNameExW(h, 0, name, high(name)) <> 0) then
        Win32PWideCharToUtf8(name, result);
    finally
      CloseHandle(h);
    end;
end;

// some definitions missing on Delphi and/or FPC
type
  TProcessEntry32 = record
    dwSize: DWord;
    cntUsage: DWord;
    th32ProcessID: DWord;          // this process
    th32DefaultHeapID: PtrUInt;
    th32ModuleID:DWord;            // associated exe
    cntThreads: DWord;
    th32ParentProcessID: DWord;    // this process's parent process
    pcPriClassBase: integer;       // base priority of process's threads
    dwFlags: DWord;
    szExeFile: array[0..MAX_PATH - 1] of WideChar;   // Path
  end;

  TThreadEntry32 = record
    dwSize: DWord;
    cntUsage: DWord;
    th32ThreadID: DWord;       // this thread
    th32OwnerProcessID: DWord; // process this thread is associated with
    tpBasePri: integer;
    tpDeltaPri: integer;
    dwFlags: DWord;
  end;

const
  TH32CS_SNAPPROCESS = $00000002;
  TH32CS_SNAPTHREAD  = $00000004;

// direct Windows API defitions if not available on some compiler revisions
function GetSystemTimes(var lpIdleTime, lpKernelTime, lpUserTime: TFileTime): BOOL;
  stdcall; external kernel32;
function GetProcessTimes(hProcess: THandle;
    var lpCreationTime, lpExitTime, lpKernelTime, lpUserTime: TFileTime): BOOL;
  stdcall; external kernel32;
function AttachConsole(pid: cardinal): BOOL;
  stdcall; external kernel32;
function GetConsoleWindow: HWND;
  stdcall; external kernel32;
function CreateToolhelp32Snapshot(dwFlags, th32ProcessID: DWord): THandle;
  stdcall; external kernel32;
function Process32FirstW(hSnapshot: THandle; var lppe: TProcessEntry32): BOOL;
  stdcall; external kernel32;
function Process32NextW(hSnapshot: THandle; var lppe: TProcessEntry32): BOOL;
  stdcall; external kernel32;
function Thread32First(hSnapshot: THandle; var lpte: TThreadEntry32): BOOL;
  stdcall; external kernel32;
function Thread32Next(hSnapshot: THandle; var lpte: TThreadEntry32): BOOL;
  stdcall; external kernel32;

function PostThreadMessage(idThread: DWord; Msg: UINT; wParam: WPARAM;
    lParam: LPARAM): BOOL;
  stdcall; external user32 name 'PostThreadMessageW';

function RawProcessInfo(pid: cardinal; var e: TProcessEntry32): boolean;
var
  snap: THandle;
begin
  result := false;
  if integer(pid) <= 0 then
    pid := GetCurrentProcessId;
  snap := CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
  if snap <= 0 then
    exit;
  FillCharFast(e, SizeOf(e), 0);
  e.dwSize := SizeOf(e);
  if Process32FirstW(snap, e) then // loop over all processes of the system
    repeat
      result := e.th32ProcessID = pid;
    until result or
          not Process32NextW(snap, e);
  CloseHandle(snap);
end;

function GetParentProcess(PID: cardinal): cardinal;
var
  e: TProcessEntry32;
begin
  if RawProcessInfo(PID, e) then
    result := e.th32ParentProcessID
  else
    result := 0;
end;

function RetrieveSystemTimes(out IdleTime, KernelTime, UserTime: Int64): boolean;
var
  ftidl, ftkrn, ftusr: TFileTime;
begin
  result := GetSystemTimes(ftidl, ftkrn, ftusr);
  if not result then
    exit;
  FileTimeToInt64(@ftidl, @IdleTime);
  FileTimeToInt64(@ftkrn, @KernelTime); // on Windows, ftkrn includes ftidl
  FileTimeToInt64(@ftusr, @UserTime);
end;

function RetrieveLoadAvg: TShort23;
begin
  result := RetrieveSystemTimesText;
end;

function DelayedGetProcessMemoryInfo: boolean;
begin
  result:= DelayedProc(GetProcessMemoryInfo, PsapiDll, psapi,
    'GetProcessMemoryInfo');
end;

function RetrieveProcessInfo(PID: cardinal; out KernelTime, UserTime: Int64;
  out WorkKB, VirtualKB: cardinal): boolean;
var
  h: THandle;
  ftkrn, ftusr, ftp, fte: TFileTime;
  mem: TProcessMemoryCounters;
begin
  result := false;
  WorkKB := 0; // even if GetProcessMemoryInfo() fails
  VirtualKB := 0;
  if not DelayedGetProcessMemoryInfo then
    exit;
  h := OpenProcess(OpenProcessAccess, false, PID);
  if h <> 0 then
  try
    if GetProcessTimes(h, ftp, fte, ftkrn, ftusr) then
    begin
      FileTimeToInt64(@ftkrn, @KernelTime);
      FileTimeToInt64(@ftusr, @UserTime);
      FillCharFast(mem, SizeOf(mem), 0);
      mem.cb := SizeOf(mem);
      if GetProcessMemoryInfo(h, mem, SizeOf(mem)) then
      begin
        WorkKB := mem.WorkingSetSize shr 10;
        VirtualKB := mem.PagefileUsage shr 10;
      end;
      result := true;
    end;
  finally
    CloseHandle(h);
  end;
end;

{$ifndef UNICODE} // 64-bit aware Windows API missing on FPC and oldest Delphi

type
  TMemoryStatusEx = record
    dwLength: DWord;
    dwMemoryLoad: DWord;
    ullTotalPhys: QWord;
    ullAvailPhys: QWord;
    ullTotalPageFile: QWord;
    ullAvailPageFile: QWord;
    ullTotalVirtual: QWord;
    ullAvailVirtual: QWord;
    ullAvailExtendedVirtual: QWord;
  end;

// Windows system's current usage of both physical and virtual memory
function GlobalMemoryStatusEx(var lpBuffer: TMemoryStatusEx): BOOL;
  stdcall; external kernel32;

{$endif UNICODE}

function CoCreateGuid(out guid: THash128): HRESULT;
  stdcall; external ole32;

procedure XorOSEntropy(var e: THash512Rec);
var
  ft: packed record
    krn, usr, p, e: TFileTime;
  end;
  i: PtrInt;
  mem: TProcessMemoryCounters;
  memst: TMemoryStatusEx;
  u: THash128Rec absolute memst;
begin
  QueryPerformanceCounter(u.Lo); // e.h3 xored with raw timestamps
  e.i[6] := e.i[6] xor u.Lo;
  GetProcessTimes(GetCurrentProcess, ft.p, ft.e, ft.krn, ft.usr);
  DefaultHasher128(@e.h0, @ft, SizeOf(ft)); // maybe AesNiHash128
  mem.cb := SizeOf(mem);
  if Assigned(GetProcessMemoryInfo) then // may have been delayed
    GetProcessMemoryInfo(GetCurrentProcess, mem, SizeOf(mem));
  DefaultHasher128(@e.h1, @mem, SizeOf(mem));
  memst.dwLength := SizeOf(memst);
  GlobalMemoryStatusEx(memst);
  DefaultHasher128(@e.h2, @memst, SizeOf(memst));
  GetSystemTimes(ft.usr, ft.p, ft.e);
  DefaultHasher128(@e.h3, @ft, SizeOf(ft));
  for i := 0 to high(e.r) do
  begin
    CoCreateGuid(u.b); // very fast on Windows - used to obfuscate system info
    XorMemory(e.r[i], u);
  end;
  QueryPerformanceCounter(u.Lo); // is likely to have changed in-between
  e.i[7] := e.i[7] xor u.Lo;     // e.h3 XORed with raw timestamps
end;

function TProcessInfo.Init: boolean;
begin
  FillCharFast(self, SizeOf(self), 0);
  // no monitoring API available under oldest Windows (need at least XP SP1)
  result := DelayedGetProcessMemoryInfo;
end;

function TProcessInfo.Start: boolean;
var
  ftidl, ftkrn, ftusr: TFileTime;
  sidl, skrn, susr: Int64;
begin
  result := GetSystemTimes(ftidl, ftkrn, ftusr);
  if not result then
    exit;
  FileTimeToInt64(@ftidl, @sidl);
  FileTimeToInt64(@ftkrn, @skrn);
  FileTimeToInt64(@ftusr, @susr);
  fDiffIdle   := sidl - fSysPrevIdle;
  fDiffKernel := skrn - fSysPrevKernel;
  fDiffUser   := susr - fSysPrevUser;
  fDiffTotal  := fDiffKernel + fDiffUser; // kernel time also includes idle time
  dec(fDiffKernel, fDiffIdle);
  fSysPrevIdle   := sidl;
  fSysPrevKernel := skrn;
  fSysPrevUser   := susr;
end;

function TProcessInfo.PerProcess(PID: cardinal; Now: PDateTime;
  out Data: TSystemUseData; var PrevKernel, PrevUser: Int64): boolean;
var
  h: THandle;
  ftkrn, ftusr, ftp, fte: TFileTime;
  pkrn, pusr: Int64;
  mem: TProcessMemoryCounters;
begin
  result := false;
  FillCharFast(Data, SizeOf(Data), 0);
  h := OpenProcess(OpenProcessAccess, false, PID);
  if h <> 0 then
  try
    if GetProcessTimes(h, ftp, fte, ftkrn, ftusr) then
    begin
      if Now <> nil then
        Data.Timestamp := Now^;
      FileTimeToInt64(@ftkrn, @pkrn);
      FileTimeToInt64(@ftusr, @pusr);
      if (PrevKernel <> 0) and
         (fDiffTotal > 0) then
      begin
        Data.Kernel := ((pkrn - PrevKernel) * 100) / fDiffTotal;
        Data.User   := ((pusr - PrevUser)   * 100) / fDiffTotal;
      end;
      PrevKernel := pkrn;
      PrevUser := pusr;
      FillCharFast(mem, SizeOf(mem), 0);
      mem.cb := SizeOf(mem);
      if GetProcessMemoryInfo(h, mem, SizeOf(mem)) then
      begin
        Data.WorkKB    := mem.WorkingSetSize shr 10;
        Data.VirtualKB := mem.PagefileUsage  shr 10;
      end;
      result := true;
    end;
  finally
    CloseHandle(h);
  end;
end;

function TProcessInfo.PerSystem(out Idle, Kernel, User: single): boolean;
begin
  if fDiffTotal <= 0 then
  begin
    Idle   := 0;
    Kernel := 0;
    User   := 0;
    result := false;
  end
  else
  begin
    Kernel := {%H-}SimpleRoundTo2Digits((fDiffKernel * 100) / fDiffTotal);
    User   := {%H-}SimpleRoundTo2Digits((fDiffUser * 100)   / fDiffTotal);
    Idle   := 100 - Kernel - User; // ensure sum is always 100%
    result := true;
  end;
end;


var
  BCryptPrimitives, BCryptApi: THandle;
  ProcessPrng: function(dest: pointer; len: PtrUInt): BOOL; stdcall; // Win8+
  RtlGenRandom: function(dest: pointer; len: cardinal): boolean; stdcall;
  BCryptGenRandom: function(hAlgorithm, pBuffer: pointer;
    cbBuffer, dwFlags: ULONG): cardinal; stdcall; // Vista+
const
  SYSTEM_PREFERRED_RNG = $00000002;

function FillSystemRandom(Buffer: PByteArray; Len: integer; AllowBlocking: boolean): boolean;
begin
  result := false;
  if (Buffer = nil) or
     (Len <= 0) then
    exit;
  // try the Win8+ per-processor ProcessPrng() AES-CTR-DRBG first
  if (OSVersion >= wEight) and
     DelayedProc(ProcessPrng, BCryptPrimitives, 'BCryptPrimitives.dll', 'ProcessPrng') then
    result := ProcessPrng(Buffer, Len);
  if not result then
  begin
    // fallback to RtlGenRandom() or BCryptGenRandom() on older systems
    if not Assigned(RtlGenRandom) then // always available on XP/Vista/Seven
      RtlGenRandom := LibraryResolve(GetModuleHandle(advapi32), 'SystemFunction036');
    if Assigned(RtlGenRandom) then
      result := RtlGenRandom(Buffer, Len);
    if (not result) and // never called in practice
       (OSVersion >= wVista) and
       DelayedProc(BCryptGenRandom, BCryptApi, 'bcrypt.dll', 'BCryptGenRandom') then
     result := BCryptGenRandom(nil, Buffer, Len, SYSTEM_PREFERRED_RNG) = NOERROR;
  end;
  if not result then
  begin
    // OS API failure: non-cryptographic fallback, result remains false
    FillCharFast(Buffer^, Len, 0);
    SharedRandom.Fill(pointer(Buffer), Len);
  end
  else if Len >= SizeOf(SystemEntropy.LiveFeed) then
    crcblock(@SystemEntropy.LiveFeed, pointer(Buffer)); // shuffle live state
end;

type
  // emulate sysinfo() Linux syscall on Windows for RetrieveSysInfoText()
  TSysInfo = packed record
    uptime: cardinal;                    // Seconds since boot
    loads: array[0 .. 1] of cardinal;    // User and Kernel current percent
    totalram: cardinal;                  // Total usable main memory size
    freeram: cardinal;                   // Available memory size
    totalswap: cardinal;                 // Total swap space size
    freeswap: cardinal;                  // swap space still available
    mem_unit: cardinal;                  // Memory unit size in bytes
  end;
  PSysInfo = ^TSysInfo;

function _RetrieveSysInfo(var si: TSysInfo): boolean;
var
  global: TMemoryStatusEx;
  I, K, U, S: Int64;
begin
  FillCharFast(si, SizeOf(si), 0);
  si.uptime := GetUptimeSec;
  if RetrieveSystemTimes(i, k, u) then
  begin
    dec(K, I); // raw KernelTime includes IdleTime with GetSystemTimes() WinAPI
    S := I + K + U;
    if S <> 0 then
    begin
      si.loads[0] := ((U * 100) shl 16) div S;
      si.loads[1] := ((K * 100) shl 16) div S;
    end;
  end;
  global.dwLength := SizeOf(global);
  result := GlobalMemoryStatusEx(global);
  if not result then
    exit;
  si.totalram  := global.ullTotalPhys shr 12;
  si.freeram   := global.ullAvailPhys shr 12;
  si.totalswap := global.ullTotalPageFile shr 12;
  si.freeswap  := global.ullAvailPageFile shr 12;
  si.mem_unit := 1 shl 12; // 4096
end;

function GetMemoryInfo(out info: TMemoryInfo; withalloc: boolean): boolean;
{$ifdef WITH_FASTMM4STATS}
var
  Heap: TMemoryManagerState;
  sb: PtrInt;
{$endif WITH_FASTMM4STATS}
var
  global: TMemoryStatusEx;
  mem: TProcessMemoryCounters;
begin
  FillCharFast(global, SizeOf(global), 0);
  global.dwLength := SizeOf(global);
  result := GlobalMemoryStatusEx(global);
  info.percent   := global.dwMemoryLoad;
  info.memtotal  := global.ullTotalPhys;
  info.memfree   := global.ullAvailPhys;
  info.filetotal := global.ullTotalPageFile;
  info.filefree  := global.ullAvailPageFile;
  info.vmtotal   := global.ullTotalVirtual;
  info.vmfree    := global.ullAvailVirtual;
  info.allocreserved := 0;
  info.allocused     := 0;
  if not withalloc then
    exit;
  {$ifdef WITH_FASTMM4STATS} // override OS information by actual FastMM4
  GetMemoryManagerState(Heap); // direct raw FastMM4 access
  info.allocused := Heap.TotalAllocatedMediumBlockSize +
                    Heap.TotalAllocatedLargeBlockSize;
  info.allocreserved := Heap.ReservedMediumBlockAddressSpace +
                        Heap.ReservedLargeBlockAddressSpace;
  for sb := 0 to high(Heap.SmallBlockTypeStates) do
    with Heap.SmallBlockTypeStates[sb] do
    begin
      inc(info.allocused, UseableBlockSize * AllocatedBlockCount);
      inc(info.allocreserved, ReservedAddressSpace);
    end;
  {$else}
  if not DelayedGetProcessMemoryInfo then
    exit;
  FillcharFast(mem, SizeOf(mem), 0);
  mem.cb := SizeOf(mem);
  GetProcessMemoryInfo(GetCurrentProcess, mem, SizeOf(mem));
  info.allocreserved := mem.PeakWorkingSetSize;
  info.allocused     := mem.WorkingSetSize;
  {$endif WITH_FASTMM4STATS}
end;

function GetDiskFreeSpaceExW(lpDirectoryName: PWideChar;
  var lpFreeBytesAvailableToCaller, lpTotalNumberOfBytes,
  lpTotalNumberOfFreeBytes: QWord): LongBool;
   stdcall; external kernel32;

{
// DeviceIoControl(IOCTL_DISK_GET_PARTITION_INFO) requires root -> not used
function DeviceIoControl(hDevice: THandle; dwIoControlCode: DWord;
  lpInBuffer: pointer; nInBufferSize: DWord; lpOutBuffer: pointer;
  nOutBufferSize: DWord; var lpBytesReturned: DWord;
  lpOverlapped: POverlapped): BOOL; stdcall; external kernel32;
}

function GetDiskInfo(var aDriveFolderOrFile: TFileName;
  out aAvailableBytes, aFreeBytes, aTotalBytes: QWord;
  aVolumeName: PSynUnicode): boolean;
var
  tmp: array[0..MAX_PATH - 1] of WideChar;
  dummy, flags: DWord;
  dn: SynUnicode;
begin
  if aDriveFolderOrFile = '' then
    aDriveFolderOrFile := SysUtils.UpperCase(
      ExtractFileDrive(Executable.ProgramFilePath));
  dn := SynUnicode(aDriveFolderOrFile); // use RTL for UTF-16 conversion
  if (dn <> '') and
     (dn[2] = ':') and
     (dn[3] = #0) then
    dn := dn + '\';
  if (aVolumeName <> nil) and
     (aVolumeName^ = '') then
  begin
    tmp[0] := #0;
    GetVolumeInformationW(pointer(dn), tmp, MAX_PATH, nil, dummy, flags, nil, 0);
    aVolumeName^ := tmp;
  end;
  result := GetDiskFreeSpaceExW(pointer(dn),
    aAvailableBytes, aTotalBytes, aFreeBytes);
end;

function GetDiskPartitions: TDiskPartitions;
var
  drives, m: DWord;
  drive, n: integer;
  fn: TFileName;
  volume: SynUnicode;
  av, fr, tot: QWord;
  p: ^TDiskPartition;
begin
  result := nil;
  n := 0;
  fn := '#:';
  drives := GetLogicalDrives and not 3; // ignore A: and B: floppies
  m := 1 shl 2; // bit 2 = drive 3 = C:
  for drive := 3 to 26 do
  begin
    // retrieve partitions mounted as C: .. Z: drives
    if drives and m <> 0 then
    begin
      fn[1] := char(64 + drive);
      if GetDiskInfo(fn, av, fr, tot, @volume) then
      begin
        SetLength(result, n + 1);
        p := @result[n];
        Unicode_ToUtf8(pointer(volume), length(volume), p^.name);
        p^.mounted := fn;
        p^.size := tot;
        volume := '';
        inc(n);
      end;
      drives := drives and not m;
      if drives = 0 then
        exit; // no more drives
    end;
    m := m shl 1; // next drive from C: to Z:
  end;
end;

procedure TextColor(Color: TConsoleColor);
var
  oldAttr: integer;
begin
  if not HasConsole then
    exit;
  oldAttr := TextAttr;
  TextAttr := (TextAttr and $F0) or ord(Color);
  if TextAttr = oldAttr then
    exit;
  if Color = ccLightGray then // = ccDefault
    TextAttr := DefaultTextAttr or (TextAttr and $F0);
  SetConsoleTextAttribute(StdOut, TextAttr);
end;

procedure TextBackground(Color: TConsoleColor);
var
  oldAttr: integer;
begin
  if not HasConsole then
    exit;
  oldAttr := TextAttr;
  TextAttr := (TextAttr and $0F) or (ord(Color) shl 4);
  if TextAttr <> oldAttr then
    SetConsoleTextAttribute(StdOut, TextAttr);
end;

procedure ConsoleWriteBuf(Text: PUtf8Char; Len: PtrInt; Color: TConsoleColor;
  NoLineFeed, NoColor: boolean);
var
  tmp: RawByteString; // the Windows console is so slow anyway
begin
  if not HasConsole then
    exit;
  if Len > 0 then
    if not ConsoleNeedConversion(Text, Len) or
       not Win32Utf8ToAnsi(Text, Len, ConsoleOutputCP, tmp) then
      FastSetStringCP(tmp, Text, Len, CP_UTF8);
  Len := length(tmp);
  if not NoLineFeed then
  begin
    SetLength(tmp, Len + 2); // faster to resize than WriteFile() twice
    PWord(@PByteArray(tmp)[Len])^ := EOLW;
    inc(Len, 2);
  end
  else if Len = 0 then
    exit;
  ConsoleCriticalSection.Lock;
  try
    if not NoColor then
      TextColor(Color);
    FileWriteAll(StdOut, pointer(tmp), Len);
    if not NoColor then
      TextColor(ccDefault);
    // FlushFileBuffers(StdOut); // don't: would block until read on the pipe
  finally
    ConsoleCriticalSection.UnLock;
  end;
end;

function ConsoleKeyPressed(ExpectedKey: Word): boolean;
var
  read: DWord;
  rec: TInputRecord;
  h: THandle;
begin
  result := false;
  h := GetStdHandle(STD_INPUT_HANDLE);
  repeat
    read := 0;
    if not PeekConsoleInput(h, rec, 1, read) or
       (read = 0) then
      exit;
    ReadConsoleInput(h, rec, 1, read); // consume the event
    if rec.EventType = KEY_EVENT then
      if rec.Event.KeyEvent.bKeyDown and
         ((ExpectedKey = 0) or
          (rec.Event.KeyEvent.wVirtualKeyCode = ExpectedKey)) then
        result := true;
  until result; // keep draining the queue if the key was not pressed
end;

type
  TConsoleHandleCtrlC = class
  private
    class procedure HandleCtrlC;
  end;
var
  ConsoleHandleCtrlCPressed: boolean;

class procedure TConsoleHandleCtrlC.HandleCtrlC;
begin
  ConsoleHandleCtrlCPressed := true;
end;

function WinWaitFor(ms: cardinal; h: THandle; checkSubThreadQuit, checkSync: boolean): TWinWaitFor;
var
  mainthread: boolean;
  msg: TMsg;
begin
  mainthread := (GetCurrentThreadID = MainThreadID);
  // first process Windows messages (if needed)
  result := wwfQuit;
  if mainthread then // same logic than Application.ProcessMessages
    while PeekMessage(msg, 0, 0, 0, PM_REMOVE) do
      if msg.Message = WM_QUIT then
        exit // always stop waiting when the process is gracefully closing
      else
      begin
        TranslateMessage(msg);
        DispatchMessage(msg);
      end
  else if checkSubThreadQuit then // e.g. from ConsoleWaitForEnterKey
    while PeekMessage(msg, 0, 0, 0, PM_REMOVE) do
      if msg.Message = WM_QUIT then
        exit;
  // proper Sleep/WaitForSingleObject call
  checkSync := checkSync and mainthread and IsMultiThread;
  if h = 0 then
  begin
    if checkSync then
      CheckSynchronize(ms) // call any Synchronize() event at full speed
    else
      Windows.Sleep(ms);
    result := wwfTimeout;
    exit;
  end;
  if checkSync then
    CheckSynchronize(0);
  case WaitForSingleObject(h, ms) of
    WAIT_TIMEOUT:
      result := wwfTimeout;
    WAIT_OBJECT_0:
      result := wwfSignaled;
  else
    result := wwfFailed;
  end;
  if checkSync then
    CheckSynchronize(0);
end;

procedure ConsoleWaitForEnterKey(doCheckSynchronize: boolean);
begin
  ConsoleHandleCtrlCPressed := false;
  HandleCtrlC(TConsoleHandleCtrlC.HandleCtrlC);
  try
    while (WinWaitFor({ms=}500, {handle=}0, {wm_quit=}true,
             doCheckSynchronize) = wwfTimeout) and
          not ConsoleKeyPressed(VK_RETURN) and
          not ConsoleHandleCtrlCPressed do ;
  finally
    HandleCtrlC(nil);
  end;
end;

function ConsoleStdInputLen: integer;
var
  n: cardinal; // safer with an explicit local variable
begin
  if StdInputHandle = 0 then
    StdInputHandle := GetStdHandle(STD_INPUT_HANDLE);
  if PeekNamedPipe(StdInputHandle, nil, 0, nil, @n, nil) then
    result := n
  else
    result := 0;
end;

function TFileVersion.RetrieveInformationFromFileName: boolean;
var
  siz, siz2: DWord;
  trans: PWordArray;
  lngnfo: RawUtf8;
  pt: RawByteString;
  nfo: ^TVSFixedFileInfo;
  tmp: TW32Temp;

  procedure ReadResourceByName(const From: RawUtf8; var Res: RawUtf8);
  var
    str: pointer;
    sz: DWord;
    u: TSynTempBuffer;
  begin
    sz := 0;
    if VerQueryValueW(pointer(pt),
         Utf8ToWin32PWideChar(Join([lngnfo, From]), u), str, sz) and
       (sz > 0) then
      begin
      // sz is in WideChars and includes the #0 terminator, if any
      if PWideChar(str)[sz - 1] = #0 then
        dec(sz);
      Unicode_ToUtf8(str, sz, Res);
      end
    else
      FastAssignNew(Res);
    u.Done;
  end;

begin
  result := false;
  if fFileName = '' then
    exit;
  // GetFileVersionInfo() modifies the filename parameter data while parsing
  // -> copy the FileName into local tmp buffer to create a writable copy
  siz := GetFileVersionInfoSizeW(W32(fFileName, tmp, {copy=}true), siz2);
  if siz <= 0 then
    exit;
  FastNewRawByteString(pt, siz);
  if not GetFileVersionInfoW(W32(fFileName, tmp, {copy=}true), 0, siz, pointer(pt)) then
    exit;
  result := true;
  if VerQueryValueW(pointer(pt), '\', pointer(nfo), siz2) and
     (siz2 >= SizeOf(nfo^))  then
    SetVersionRaw(nfo^.dwFileVersionMS, nfo^.dwFileVersionLS,
                  nfo^.dwFileDateMS,    nfo^.dwFileDateLS);
  if not VerQueryValueW(pointer(pt), '\VarFileInfo\Translation', pointer(trans), siz2) or
     (siz2 < 4) then
    exit;
  _fmt('\StringFileInfo\%4.4x%4.4x\', [trans^[0], trans^[1]], lngnfo);
  ReadResourceByName('CompanyName',      CompanyName);
  ReadResourceByName('FileDescription',  FileDescription);
  ReadResourceByName('FileVersion',      FileVersion);
  ReadResourceByName('InternalName',     InternalName);
  ReadResourceByName('LegalCopyright',   LegalCopyright);
  ReadResourceByName('OriginalFilename', OriginalFilename);
  ReadResourceByName('ProductName',      ProductName);
  ReadResourceByName('ProductVersion',   ProductVersion);
  ReadResourceByName('Comments',         Comments);
end;

procedure GetUserHost(out User, Host: RawUtf8);
var
  tmp: TByteToWideChar;
  tmpsize: cardinal;
begin
  tmpsize := SizeOf(tmp);
  GetComputerNameW(tmp{%H-}, tmpsize);
  Win32PWideCharToUtf8(@tmp, Host);
  tmpsize := SizeOf(tmp);
  GetUserNameW(tmp, tmpsize);
  Win32PWideCharToUtf8(@tmp, User);
end;

var
  Shell32Dll: THandle;
  // avoid unneeded reference to ShlObj.pas
  // - late binding is mandatory to be used on WinPE which does NOT have this dll
  // - late binding also ensure that we load libraries only when needed
  SHGetFolderPathW: function(hwnd: hwnd; csidl: integer; hToken: THandle;
    dwFlags: DWord; pszPath: PWideChar): HRESULT; stdcall;
  SHGetKnownFolderPath: function(const rfid: TGuid; dwFlags:DWORD; hToken: THandle;
    out ppszPath: PWideChar): HRESULT; stdcall;
  CommandLineToArgvW: function(cmd: PWideChar; var argc: integer): PPointer; stdcall;

procedure CoTaskMemFree(_para1: pointer); stdcall; external ole32;

const
  CSIDL_PERSONAL         = $0005;
  CSIDL_LOCAL_APPDATA    = $001C; // local non roaming user folder
  CSIDL_COMMON_APPDATA   = $0023;
  CSIDL_COMMON_DOCUMENTS = $002E;
  FOLDERID_Downloads: TGUID = '{374DE290-123F-4565-9164-39C4925E467B}'; // Vista+
  CSIDL: array[TSystemPath] of integer = (
    CSIDL_COMMON_APPDATA,   // spCommonData      C:\ProgramData
    CSIDL_LOCAL_APPDATA,    // spUserData        C:\Users\<user>\AppData\Local
    CSIDL_COMMON_DOCUMENTS, // spCommonDocuments C:\Users\Public\Documents
    CSIDL_PERSONAL,         // spUserDocuments   C:\Users\<user>\Documents
    0,                      // spUserDownloads
    0,                      // spTemp
    0);                     // spLog
  // note: for SYSTEM user, got C:\Windows\System32\config\systemprofile\AppData
  // or C:\Windows\SysWOW64\config\systemprofile\AppData (on Win32 over Win64)

procedure _ComputeSystemPath(kind: TSystemPath; var result: TFileName);
const
  _ENV: array[TSystemPath] of RawUtf8 = (
    'ALLUSERSAPPDATA', // spCommonData
    'LOCALAPPDATA',    // spUserData
    '',                // spCommonDocuments
    '',                // spUserDocuments
    '',                // spUserDownloads
    'TEMP',            // spTemp
    '');               // spLog
var
  tmp: array[0..MAX_PATH] of WideChar;
  pw: PWideChar;
begin
  result := '';
  case kind of
    spLog:
      begin
        // try <exepath>\log - without [idwExcludeWinSys] (writable is enough)
        result := Executable.ProgramFilePath;
        if not IsDirectoryWritable(result) then
          // fallback to 'C:\Users\<user>\AppData\Local\<exename>-log'
          result := format('%s%s-',
                      [GetSystemPath(spUserData), Executable.ProgramName]);
        result := EnsureDirectoryExists(result + 'log');
        if IsDirectoryWritable(result) then
          exit; // found a folder able to receive new logs
        // 'C:\Users\<user>\AppData\Local\Temp\<exename>-log'
        result := EnsureDirectoryExists(format('%s%s-log',
                    [GetSystemPath(spTemp), Executable.ProgramName]));
      end;
    spTemp:
      begin
        // typically 'C:\Users\<user>\AppData\Local\Temp'
        if GetTempPathW(MAX_PATH, @tmp) <> 0 then // first try Windows API
          Win32PWideCharToFileName(tmp, result);
        if result = '' then
          result := GetSystemEnvString(_ENV[spTemp]); // fallback
      end;
    spUserDownloads:
      if DelayedProc(SHGetKnownFolderPath, Shell32Dll, shell32,
           'SHGetKnownFolderPath') and
         (SHGetKnownFolderPath(FOLDERID_Downloads, 0, 0, pw) = S_OK) then
      begin
        // retrieved from Vista+ GUID
        Win32PWideCharToFileName(pw, result);
        CoTaskMemFree(pw);
      end
      else
        result := GetSystemPath(spUserDocuments); // fallback on XP or WinPE
  else
    if (CSIDL[kind] <> 0) and
       DelayedProc(SHGetFolderPathW, Shell32Dll, shell32,
         'SHGetFolderPathW') and
       (SHGetFolderPathW(0, CSIDL[kind], 0, 0, @tmp) = S_OK) then
      // retrieved from official CSIDL
      Win32PWideCharToFileName(@tmp, result)
    else
    begin
      // fallback to environment variables (very unlikely - possible on WinPE)
      result := GetSystemEnvString(_ENV[kind]);
      if result = '' then
      begin
        result := GetSystemEnvString('APPDATA');
        if result = '' then
          result := Executable.ProgramFilePath;
      end;
    end;
  end;
  if result <> '' then
    result := IncludeTrailingPathDelimiter(result); // no EnsureDirectoryExists
end;

procedure _SetShell(var a, b: RawUtf8);
begin
  if not GetSystemEnv('COMSPEC', a) then
    if GetSystemEnv('WINDIR', b) then
      a := Join([b, '\system32\cmd.exe'])
    else
      a := 'c:\windows\system32\cmd.exe';
  b := a;
end;

var
  _SystemEnvUnicode: SynUnicode; // for RunCommandWin() below

procedure _GetSystemEnv;
var
  p, e, env: PWideChar;
  n: PtrInt;
begin
  env := GetEnvironmentStringsW;
  p := env;
  if p = nil then
    exit;
  n := 0; // pre-compute the number of entries
  while p^ <> #0 do
  begin
    if p^ <> '=' then
      inc(n);
    inc(p, StrLenW(p) + 1);
  end;
  FastSynUnicode(_SystemEnvUnicode, env, p - env);
  if n <> 0 then // empty environment block (#0#0)
  begin
    SetLength(_SystemEnvNames, n);
    SetLength(_SystemEnvValues, n);
    n := 0;
    p := env;
    repeat
      if p^ = '=' then
        inc(p, StrLenW(p)) // no void string in _SystemEnvNames[]
      else
      begin
        e := p;
        repeat
          inc(p);
        until (p^ = #0) or (p^ = '=');
        Unicode_ToUtf8(e, p - e, _SystemEnvNames[n]);
        if p^ <> #0 then
          inc(p); // ignore '='
        e := p;
        inc(p, StrLenW(p));
        Unicode_ToUtf8(e, p - e, _SystemEnvValues[n]);
        inc(n);
      end;
      inc(p); // ignore #0 for this entry
    until p^ = #0;
  end;
  FreeEnvironmentStringsW(env);
end;

function _SetSystemEnv(const name, value: RawUtf8): boolean;
var
  n, v: TSynTempBuffer;
begin
  if value = '' then
    PWideChar(v.InitOnStack)^ := #0 // void but not nil UTF-16 buffer
  else
    Utf8ToWin32PWideChar(value, v);
 result := SetEnvironmentVariableW(Utf8ToWin32PWideChar(name, n), v.buf);
 n.Done;
 v.Done;
end;

function _UnsetSystemEnv(const name: RawUtf8): boolean;
var
  n: TSynTempBuffer;
begin
  result := SetEnvironmentVariableW(Utf8ToWin32PWideChar(name, n), nil);
  n.Done;
end;

function PatchProcess(Old, New: pointer; Size: PtrInt; Backup: pointer): boolean;
var
  restore, ignore: DWord;
begin
  result := false;
  Size := abs(Size); // here restore would now the kind of segment
  if Size = 0 then
    exit;
  if Backup <> nil then
    MoveByOne(Old, Backup, Size); // do not use Move() here
  OSSafe.Lock;
  try
    if VirtualProtect(Old, Size, PAGE_EXECUTE_READWRITE, restore) then // RW
    try
      MoveByOne(New, Old, Size);
    finally
      VirtualProtect(Old, Size, restore, ignore);          // back to RX or R
      FlushInstructionCache(GetCurrentProcess, Old, Size); // for ARM64
    end;
  finally
    OSSafe.UnLock;
  end;
  result := CompareMem(Old, New, Size);
end;

procedure PatchCodeProtectBack;
begin // nothing to do on Windows
end;

function StubMemoryAlloc: pointer;
begin
  result := VirtualAlloc(nil, STUB_SIZE, MEM_COMMIT, PAGE_EXECUTE_READWRITE);
end;

procedure StubMemoryFree(stub: pointer);
begin
  VirtualFree(stub, 0, MEM_RELEASE);
end;

procedure ReserveExecutableMemoryPageAccess(Reserved: pointer; Exec: boolean);
begin
  // nothing to be done on Windows: PAGE_EXECUTE_READWRITE always work
end;

function _GetmemDualAccessPages: pointer;
var
  s: PtrUInt;
  ignore: DWord;
begin
  s := SystemInfo.dwPageSize;
  result := VirtualAlloc(nil, s * 2, MEM_COMMIT, PAGE_READWRITE);
  if result = nil then
    exit;
  inc(PByte(result), s);
  VirtualProtect(result, s, PAGE_NOACCESS, ignore);
end;

function _GetLargeMem(BigSize: PtrUInt): pointer;
begin
  result := VirtualAlloc(nil, BigSize, MEM_COMMIT, PAGE_READWRITE);
end;

procedure _FreeLargeMem(p: pointer; BigSize: PtrUInt);
begin
  VirtualFree(p, 0, MEM_RELEASE);
end;


{ ****************** Operating System Specific Types (e.g. TWinRegistry) }

{ TWinRegistry }

const
  _HKEY: array[TWinRegistryRoot] of HKEY = (
    HKEY_CLASSES_ROOT,
    HKEY_CURRENT_USER,
    HKEY_LOCAL_MACHINE,
    HKEY_USERS);

function TWinRegistry.ReadOpen(root: TWinRegistryRoot; const keyname: RawUtf8;
  closefirst: boolean): boolean;
var
  tmp: TSynTempBuffer;
begin
  if closefirst then
    Close;
  key := 0;
  result := RegOpenKeyExW(_HKEY[root], Utf8ToWin32PWideChar(keyname, tmp), 0,
              KEY_READ, key) = NO_ERROR;
  tmp.Done;
end;

function TWinRegistry.ReadOpenValue(root: TWinRegistryRoot; const keyname: TWideConst): boolean;
begin
  key := 0;
  result := RegOpenKeyExW(_HKEY[root], pointer(keyname), 0, KEY_QUERY_VALUE, key) = NO_ERROR;
end;

function TWinRegistry.ReadReOpen(root: TWinRegistryRoot;
  const keynames: array of RawByteString; closefirst: boolean): boolean;
var
  name: RawUtf8;
begin
  Join(keynames, name);
  result := ReadOpen(root, name, closefirst);
end;

procedure TWinRegistry.Close;
begin
  if key = 0 then
    exit;
  RegCloseKey(key);
  key := 0;
end;

procedure SetWinRegistryKind(const kind: PWinRegistryKind; rtype: DWord);
  {$ifdef HASINLINE} inline; {$endif}
begin
  if kind = nil then
    exit;
  if rtype > byte(high(TWinRegistryKind)) then
    rtype := REG_NONE; // return wrkNone
  PByte(kind)^ := rtype;
end;

function TWinRegistry.ReadTempBuffer(const entry: TWideConst; var data: TSynTempBuffer;
  allowed: TWinRegistryKinds; kind: PWinRegistryKind): boolean;
var
  rsize, res, rtype: DWord;
  k: TWinRegistryKind;
begin
  result := false;
  if key = 0 then
    exit;
  rsize := {%H-}data.Init; // most of the time, a single call is enough
  rtype := 0;
  res := RegQueryValueExW(key, pointer(entry), nil, @rtype, data.buf, @rsize);
  SetWinRegistryKind(@k, rtype);
  if (allowed <> []) and
     not (k in allowed) then
    exit;
  if res <> NO_ERROR then
    if res = ERROR_MORE_DATA then // need more than 4KB of data (unlikely)
      res := RegQueryValueExW(key, pointer(entry), nil, nil, data.Init(rsize), @rsize)
    else
      exit; // most probably ERROR_FILE_NOT_FOUND for unknown entry name
  if res = NO_ERROR then
  begin
    PCardinal(data.BufEnd)^ := 0; // ensure is #0#0 terminated: the string might
    // NOT have been stored with the proper terminating null characters
    // https://learn.microsoft.com/en-us/windows/win32/api/winreg/nf-winreg-regqueryvalueexw
    if kind <> nil then
      kind^ := k;
    result := true;
  end
  else
    data.Done;
end;

function TWinRegistry.ReadString(const entry: TWideConst; andtrim: boolean): RawUtf8;
var
  k: TWinRegistryKind;
  tmp: TSynTempBuffer;
begin
  FastAssignNew(result);
  if not ReadTempBuffer(entry, tmp, wrkStrings, @k) or
     (tmp.Len = 0) then
    exit;
  Win32PWideCharToUtf8(tmp.buf, result); // use StrLenW() to get first string
  if andtrim then
    TrimSelf(result);
  tmp.Done;
end;

function TWinRegistry.ReadStrings(const entry: TWideConst; andtrim: boolean): TRawUtf8DynArray;
var
  n, l: PtrUInt;
  p: PWideChar;
  d: PRawUtf8;
  k: TWinRegistryKind;
  tmp: TSynTempBuffer;
begin
  Finalize(result);
  if not ReadTempBuffer(entry, tmp, wrkStrings, @k) or
     (tmp.Len = 0) then
    exit;
  p := tmp.buf;
  n := 0;
  case k of
    wrkString,
    wrkExpandString:
      n := 1;
    wrkMultiString:
      while p^ <> #0 do
      begin
        inc(p, StrLenW(p) + 1); // first pass to compute length(result)
        inc(n);
      end;
  end;
  if n <> 0 then
  begin
    p := tmp.buf;
    SetLength(result, n);
    d := pointer(result);
    repeat
      l := StrLenW(p);
      Win32PWideCharToUtf8(p, l, d^);
      if andtrim then
        TrimSelf(d^);
      inc(d);
      inc(p, l + 1);
      dec(n);
    until n = 0;
  end;
  tmp.Done;
end;

function TWinRegistry.ReadStringU(const entry: RawUtf8; andtrim: boolean): RawUtf8;
var
  tmp: TSynTempBuffer;
begin
  result := ReadString(Utf8ToWin32PWideChar(entry, tmp), andtrim);
  tmp.Done;
end;

function TWinRegistry.ReadFileName(const entry: TWideConst): TFileName;
var
  tmp: TSynTempBuffer;
begin
  result := '';
  if not ReadTempBuffer(entry, tmp, wrkStrings) then
    exit;
  Win32PWideCharToFileName(tmp.buf, result); // use StrLenW()
  tmp.Done;
end;

function TWinRegistry.ReadData(const entry: TWideConst): RawByteString;
var
  rsize: DWord;
begin
  FastAssignNew(result);
  rsize := 0;
  if (RegQueryValueExW(key, pointer(entry), nil, nil, nil, @rsize) <> NO_ERROR) and
     (rsize <> 0) then
    exit;
  if RegQueryValueExW(key, pointer(entry), nil, nil,
       FastNewRawByteString(result, rsize), @rsize) <> NO_ERROR then
    FastAssignNew(result);
end;

function TWinRegistry.ReadDword(const entry: TWideConst): cardinal;
var
  n, t: DWord; // safer with an explicit n local variable
begin
  if ReadBuffer(entry, @n, SizeOf(n), @t) then
    if t = REG_DWORD_BIG_ENDIAN then
      result := bswap32(n)
    else
      result := n
  else
    result := 0;
end;

function TWinRegistry.ReadQword(const entry: TWideConst): QWord;
var
  q: QWord; // safer with an explicit local variable
begin
  if ReadBuffer(entry, @q, SizeOf(q)) then
    result := q
  else
    result := 0;
end;

function TWinRegistry.ReadBuffer(const entry: TWideConst; data: pointer; datalen: DWord;
  kind: PWinRegistryKind): boolean;
var
  rtype: DWord;
begin
  rtype := 0;
  result := (key <> 0) and
            (RegQueryValueExW(key, pointer(entry), nil, @rtype, data, @datalen) = NO_ERROR);
  if result then
    SetWinRegistryKind(kind, rtype);
end;

function TWinRegistry.ReadBufferU(const entry: RawUtf8; data: pointer; datalen: DWord): boolean;
var
  tmp: TSynTempBuffer;
begin
  result := ReadBuffer(Utf8ToWin32PWideChar(entry, tmp), data, datalen);
  tmp.Done;
end;

function TWinRegistry.ReadMax(const entry: TWideConst; Data: pointer; MaxDataLen: DWord): DWord;
var
  tmp: RawByteString;
begin
  tmp := ReadData(entry); // we need to read the whole entry or the API fails
  result := length(tmp);
  if result = 0 then
    exit;
  if result > MaxDataLen then
    result := MaxDataLen;
  MoveFast(pointer(tmp)^, Data^, result);
end;

function TWinRegistry.ReadSize(const entry: TWideConst; kind: PWinRegistryKind): integer;
var
  n, rtype: cardinal; // safer with an explicit local variable
begin
  n := 0;
  rtype := 0;
  if RegQueryValueExW(key, pointer(entry), nil, @rtype, nil, @n) = NO_ERROR then
  begin
    SetWinRegistryKind(kind, rtype);
    result := n;
  end
  else
    result := -1;
end;

function TWinRegistry.ReadEnumEntries: TRawUtf8DynArray;
var
  count, maxlen, i, len: DWord;
  tmp: TSynTempBuffer;
begin
  result := nil;
  count := 0;
  if (RegQueryInfoKeyW(key, nil, nil, nil, @count, @maxlen,
       nil, nil, nil, nil, nil, nil) <> NO_ERROR) or
     (count = 0) then
    exit;
  SetLength(result, count);
  inc(maxlen);
  tmp.Init(maxlen * 2);
  for i := 0 to count - 1 do
  begin
    len := maxlen;
    if RegEnumKeyExW(key, i, tmp.buf, len, nil, nil, nil, nil) = NO_ERROR then
      Unicode_ToUtf8(tmp.buf, len, result[i]);
  end;
  tmp.Done;
end;

function TWinRegistry.ReadEnumValueNames: TRawUtf8DynArray;
var
  count, maxlen, i, len: DWord;
  tmp: TSynTempBuffer;
begin
  result := nil;
  count := 0;
  if (RegQueryInfoKeyW(key, nil, nil, nil, nil, nil, nil,
       @count, @maxlen, nil, nil, nil) <> NO_ERROR) or
     (count = 0) then
    exit;
  SetLength(result, count);
  inc(maxlen);
  tmp.Init(maxlen * SizeOf(WideChar));
  try
    for i := 0 to count - 1 do
    begin
      len := maxlen;
      if RegEnumValueW(key, i, tmp.buf, len, nil, nil, nil, nil) <> NO_ERROR then
      begin
        result := nil;
        exit;
      end;
      Unicode_ToUtf8(tmp.buf, len, result[i]);
    end;
  finally
    tmp.Done;
  end;
end;


const
  _TokenVirtualizationEnabled = TTokenInformationClass(24); // for oldest Delphi

function IsSystemFolder(const Folder: TFileName): boolean;
begin
  if CompareText(copy(Folder, 2,  9), ':\windows') = 0 then
    result := ord(Folder[11]) in [0, ord('\')]
  else
    result := (CompareText(copy(Folder, 2, 15), ':\program files') = 0) and
              ((ord(Folder[17]) in [0, ord('\')]) or
               (CompareText(copy(Folder, 17, 6), ' (x86)') = 0));
end;

{$ifdef CPU32}
var
  IsUacEnabled: TLibraryState;

function IsUacVirtualizationEnabled: boolean;
var
  token: THandle;
  enabled, len: DWord;
begin
  if IsUacEnabled = lsUntested then
    if OSVersion < wVista then
      IsUacEnabled := lsNotAvailable // no UAC on Windows XP
    else
    begin
      IsUacEnabled := lsAvailable; // enabled by default
      if OpenProcessToken(GetCurrentProcess, TOKEN_QUERY, token) then
      begin
        enabled := 1;
        len := SizeOf(enabled);
        if GetTokenInformation(token, _TokenVirtualizationEnabled,
             @enabled, SizeOf(enabled), len) and
           (enabled = 0) then
          // returns enabled=0 if mormot.win.default.manifest.res is included
          IsUacEnabled := lsNotAvailable;
        CloseHandle(token);
      end;
    end;
  result := IsUacEnabled = lsAvailable;
end;

function IsUacVirtualFolder(const Folder: TFileName): boolean;
begin
  // note: IsUacVirtualizationEnabled returns false if our manifest is included
  result := (OSVersion >= wVista) and // no UAC on Windows XP
            IsUacVirtualizationEnabled and
            IsSystemFolder(Folder);
end;

{$else}

function IsUacVirtualizationEnabled: boolean;
begin
  result := false; // never enabled for a Win64 process
end;

function IsUacVirtualFolder(const Folder: TFileName): boolean;
begin
  result := false; // never enabled for a Win64 process
end;

{$endif CPU32}

type
  NTSTATUS = integer;
  PVOID = pointer;
  PPVOID = ^PVOID;

  PUNICODE_STRING = ^UNICODE_STRING;
  UNICODE_STRING = packed record
    Length: word;
    MaximumLength: word;
    {$ifdef CPU64}
    _align: array[0..3] of byte;
    {$endif CPU64}
    Buffer: PWideChar;
  end;

  OBJECT_ATTRIBUTES = record
    Length: ULONG;
    RootDirectory: THandle;
    ObjectName: PUNICODE_STRING;
    Attributes: ULONG;
    SecurityDescriptor: pointer;       // Points to type SECURITY_DESCRIPTOR
    SecurityQualityOfService: pointer; // Points to type SECURITY_QUALITY_OF_SERVICE
  end;
  POBJECT_ATTRIBUTES = ^OBJECT_ATTRIBUTES;

var
  // low-level (undocumented) ntdll.dll functions - accessed via late-binding
  RtlInitUnicodeString: function(var DestinationString: UNICODE_STRING;
    const SourceString: PWideChar): NTSTATUS; stdcall;
  NtOpenSection: function (SectionHandle: PHANDLE; DesiredAccess: ACCESS_MASK;
    ObjectAttributes: POBJECT_ATTRIBUTES): NTSTATUS; stdcall;
  NtMapViewOfSection: function (SectionHandle, ProcessHandle: THandle;
    BaseAddress: PPVOID; ZeroBits: ULONG; CommitSize: ULONG;
    var SectionOffset: TLargeInteger; ViewSize: PULONG; InheritDisposition: DWord;
    AllocationType: ULONG; Protect: ULONG): NTSTATUS; stdcall;
  NtUnmapViewOfSection: function (ProcessHandle: THandle;
    BaseAddress: PVOID): NTSTATUS; stdcall;
  NtDllChecked: TLibraryState;

function ReadSystemMemory(address, size: PtrUInt): RawByteString;
var
  memfile: UNICODE_STRING;
  att: OBJECT_ATTRIBUTES;
  mem: THandle;
  add: TLargeInteger;
  virt: pointer;
begin
  if NtDllChecked = lsUnTested then
  begin // late-binding until really needed to circumvent antivirus heuristic
    NtDllChecked := lsNotAvailable;
    if ntHandle > 0 then
    begin
      RtlInitUnicodeString := LibraryResolve(ntHandle, 'RtlInitUnicodeString');
      NtOpenSection        := LibraryResolve(ntHandle, 'NtOpenSection');
      NtMapViewOfSection   := LibraryResolve(ntHandle, 'NtMapViewOfSection');
      NtUnmapViewOfSection := LibraryResolve(ntHandle, 'NtUnmapViewOfSection');
      if Assigned(RtlInitUnicodeString) and
         Assigned(NtOpenSection) and
         Assigned(NtMapViewOfSection) and
         Assigned(NtUnmapViewOfSection) then
        NtDllChecked := lsAvailable;
    end;
  end;
  FastAssignNew(result);
  if (size <= 4 shl 20) and // map up to 4MB
     (NtDllChecked = lsAvailable) then
  begin
    RtlInitUnicodeString(memfile, '\device\physicalmemory');
    FillCharFast(att, SizeOf(att), 0);
    att.Length := SizeOf(att);
    att.ObjectName := @memfile;
    att.Attributes := $40; // OBJ_CASE_INSENSITIVE
    if NtOpenSection(@mem, SECTION_MAP_READ, @att) <> 0 then
      exit;
    add := address;
    virt := nil;
    if NtMapViewOfSection(mem, INVALID_HANDLE_VALUE, @virt, 0, size, add, @size,
         1, 0, PAGE_READONLY) = 0 then
    begin
      FastSetRawByteString(result, virt, size);
      NtUnmapViewOfSection(INVALID_HANDLE_VALUE, virt);
    end;
    CloseHandle(mem);
  end;
end;

function ReadRegString(Root: TWinRegistryRoot; const Path, Value: TWideConst): string;
var
  reg: TWinRegistry;
begin
  reg.ReadOpenValue(Root, Path);
  result := reg.ReadFileName(Value); // return '' if not found
  reg.Close;
end;

function ReadRegDWord(Root: TWinRegistryRoot; const Path, Value: TWideConst): cardinal;
var
  reg: TWinRegistry;
begin
  reg.ReadOpenValue(Root, Path);
  result := reg.ReadDword(Value); // return 0 if not found
  reg.Close;
end;

function SearchSmbios(const mem: RawByteString; var info: TRawSmbiosInfo): PtrUInt;
  forward; // implemented later in mormot.core.os.pas

const
  // raw SMBIOS firmware table provider signature = 'RSMB' in big-endian
  _RSMB_ = $52534D42;
  // potential location of the SMBIOS buffer pointers within a 64KB fixed frame
  SMB_START  = $000f0000;
  SMB_STOP   = $00100000;

function _GetRawSmbios(var info: TRawSmbiosInfo): boolean;
var
  siz: DWord;
  tmp: RawByteString;
  {$ifdef CPUINTEL}
  addr: PtrUInt;
  {$endif CPUINTEL}
  get: function(sig, id: DWord; buf: pointer; siz: DWord): PtrUInt; stdcall;
begin
  // first try to use Vista+ API which supports EFI (even on aarch64-win64!)
  get := LibraryResolve(kernelHandle, 'GetSystemFirmwareTable');
  if Assigned(get) then
  begin
    siz := get(_RSMB_, 0, nil, 0); // first call to retrieve the full size
    if siz > SizeOf(info) then
    begin
      pointer(tmp) := FastNewString(siz);
      get(_RSMB_, 0, pointer(tmp), siz);
      PInt64(@info)^ := PInt64(tmp)^; // header fields = 64-bit
      FastSetRawByteString(info.data, @PInt64Array(tmp)[1], siz - SizeOf(Int64));
      result := true;
      exit;
    end;
  end;
  // on XP, read directly from physical memory via ntdll.dll low-level API
  result := false;
  {$ifdef CPUINTEL} // don't even try on aarch64-win64
  tmp := ReadSystemMemory(SMB_START, SMB_STOP - SMB_START);
  if tmp = '' then
    exit;
  addr := SearchSmbios(tmp, info);
  if addr = 0 then
    exit;
  info.data := ReadSystemMemory(addr, info.Length);
  result := info.data <> '';
  {$endif CPUINTEL}
end;

procedure DirectSmbiosInfo(out info: TSmbiosBasicInfos);
begin
  // not needed - GetRawSmbios() is likely to work with no administrator rights
end;

threadvar // do not publish for compilation within Delphi packages
  CoInitCounter: integer;

// avoid including ActiveX unit
function CoInitialize(_para1: pointer): HRESULT;
  stdcall; external ole32;
procedure CoUninitialize;
  stdcall; external ole32;

procedure CoInit;
begin
  inc(CoInitCounter); // is a threadvar: no InterlockedIncrement() needed
  if CoInitCounter = 1 then
    CoInitialize(nil);
end;

procedure CoUninit;
begin
  if CoInitCounter <= 0 then
    raise EOleSysError.Create('Should call TOleDBConnection.Free/CoUninit from ' +
      'the same thread which called Create: i.e. call MyProps.EndCurrentThread ' +
      'from an THttpServerGeneric.OnHttpThreadTerminate event');
  dec(CoInitCounter);
  if CoInitCounter = 0 then
    CoUninitialize;
end;


{ ****************** Unix Daemon and Windows Service Support }

function OpenServiceManager(const TargetComputer, DatabaseName: RawUtf8;
  dwDesiredAccess: cardinal): SC_HANDLE;
var
  t1, t2: TSynTempBuffer;
begin
  result := OpenSCManagerW(
    Utf8ToWin32PWideChar(TargetComputer, t1),
    Utf8ToWin32PWideChar(DatabaseName, t2), dwDesiredAccess);
  t1.Done;
  t2.Done;
end;

function OpenServiceInstance(hSCManager: SC_HANDLE; const ServiceName: RawUtf8;
  dwDesiredAccess: cardinal): SC_HANDLE;
var
  t: TSynTempBuffer;
begin
  result := OpenServiceW(
    hSCManager, Utf8ToWin32PWideChar(ServiceName, t), dwDesiredAccess);
  t.Done;
end;


{ TServiceController }

type
  EService = class(Exception);

constructor TServiceController.CreateNewService(const TargetComputer,
  DatabaseName, Name, DisplayName: RawUtf8; const Path: TFileName;
  const OrderGroup: RawUtf8; const Dependencies: RawUtf8;
  const Username: RawUtf8; const Password: RawUtf8; DesiredAccess: cardinal;
  ServiceType: cardinal; StartType: cardinal; ErrorControl: cardinal);
var
  exeName: TFileName;
  exeNameW: SynUnicode;
  depW: PWideChar;
  i: PtrInt;
  t0, t1, t2, t3, t4, t5: TSynTempBuffer;
begin
  inherited Create;
  if Path = '' then
  begin
    if Assigned(WindowsServiceLog) then
      TService.DoLog(sllError, 'CreateNewService(''%'',''%'') with no Path',
        [Name, DisplayName], self);
    exit;
  end;
  if TargetComputer = '' then
    if GetDriveType(pointer(ExtractFileDrive(Path))) = DRIVE_REMOTE then
    begin
      exeName := ExpandUNCFileName(Path);
      if (copy(exeName, 1, 12) <> '\\localhost\') or
         (exeName[14] <> '$') then
        raise EService.CreateFmt(
          '%s.CreateNewService(''%s'',''%s'') on remote drive: Path=%s is %s',
          [ClassNameShort(self)^, Name, DisplayName, Path, exeName]);
      system.delete(exeName, 1, 12); // \\localhost\c$\... -> c:\...
      exeName[2] := ':';
    end
    else
      exeName := Path;
  exeNameW := SynUnicode(exeName); // use RTL for TFileName to UTF-16
  fName := Name;
  fSCHandle := OpenServiceManager(
    TargetComputer, DatabaseName, SC_MANAGER_ALL_ACCESS);
  if fSCHandle = 0 then
    RaiseLastError('TServiceController.CreateService: OpenServiceManager', EService);
  depW := Utf8ToWin32PWideChar(Dependencies, t0);
  if depW <> nil then
  begin
    for i := 0 to t0.len - 1 do
      if depW[i] = ';' then
        depW[i] := #0; // as expected by CreateServiceW() API
    depW[t0.len + 1] := #0; // should end with #0#0
  end;
  fHandle := CreateServiceW(fSCHandle,
    Utf8ToWin32PWideChar(Name, t1), Utf8ToWin32PWideChar(DisplayName, t2),
    DesiredAccess, ServiceType, StartType,
    ErrorControl, pointer(exeNameW), Utf8ToWin32PWideChar(OrderGroup, t3),
    nil, depW, Utf8ToWin32PWideChar(Username, t4),
    Utf8ToWin32PWideChar(Password, t5));
  t0.Done;
  t1.Done;
  t2.Done;
  t3.Done;
  t4.Done;
  t5.Done;
  if fHandle = 0 then
    RaiseLastError('TServiceController.CreateService:', EService);
  if Assigned(WindowsServiceLog) then
    TService.DoLog(sllInfo, 'CreateService(''%'',''%'',''%'')',
      [Name, DisplayName, exeName], self);
end;

constructor TServiceController.CreateOpenService(
  const TargetComputer, DataBaseName, ServiceName: RawUtf8; DesiredAccess: cardinal);
begin
  inherited Create;
  fName := ServiceName;
  fSCHandle := OpenServiceManager(TargetComputer, DataBaseName, GENERIC_READ);
  if fSCHandle = 0 then
  begin
    TService.DoLog(sllLastError, 'OpenSCManager(''%'',''%'') for [%]',
      [TargetComputer, DataBaseName, ServiceName], self);
    exit;
  end;
  fHandle := OpenServiceInstance(fSCHandle, ServiceName, DesiredAccess);
  if fHandle = 0 then
    TService.DoLog(sllLastError, 'OpenService(%)', [ServiceName], self);
end;

function TServiceController.Delete: boolean;
begin
  result := false;
  if fHandle <> 0 then
    if DeleteService(fHandle) then
    begin
      result := CloseServiceHandle(fHandle);
      fHandle := 0;
    end
    else
      TService.DoLog(sllLastError, 'DeleteService(%)', [fName], self);
end;

destructor TServiceController.Destroy;
begin
  if fHandle <> 0 then
  begin
    CloseServiceHandle(fHandle);
    fHandle := 0;
  end;
  if fSCHandle <> 0 then
  begin
    CloseServiceHandle(fSCHandle);
    fSCHandle := 0;
  end;
  inherited;
end;

function TServiceController.GetState: TServiceState;
begin
  if (self = nil) or
     (fSCHandle = 0) or
     (fHandle = 0) then
    result := ssNotInstalled
  else
    result := CurrentStateToServiceState(GetStatus.dwCurrentState);
  if Assigned(WindowsServiceLog) then
    TService.DoLog(sllTrace, 'GetState(%)=%', [fName, ToText(result)^], self);
end;

function TServiceController.GetStatus: TServiceStatus;
begin
  FillCharFast(fStatus, SizeOf(fStatus), 0);
  QueryServiceStatus(fHandle, fStatus);
  result := fStatus;
end;

function TServiceController.Pause: boolean;
begin
  if fHandle = 0 then
    result := false
  else
    result := ControlService(fHandle, SERVICE_CONTROL_PAUSE, fStatus);
end;

function TServiceController.Refresh: boolean;
begin
  if fHandle = 0 then
    result := false
  else
    result := ControlService(fHandle, SERVICE_CONTROL_INTERROGATE, fStatus);
end;

function TServiceController.Resume: boolean;
begin
  if fHandle = 0 then
    result := false
  else
    result := ControlService(fHandle, SERVICE_CONTROL_CONTINUE, fStatus);
end;

function TServiceController.Shutdown: boolean;
begin
  if fHandle = 0 then
    result := false
  else
    result := ControlService(fHandle, SERVICE_CONTROL_SHUTDOWN, fStatus);
end;

function TServiceController.Start(const Args: array of PWideChar): boolean;
begin
  TService.DoLog(sllDebug, 'Start(%) Args=% Handle=%',
    [fName, length(Args), fHandle], self);
  if fHandle = 0 then
  begin
    TService.DoLog(sllError, 'Start(%): no Service', [fName], self);
    result := false;
    exit;
  end;
  if length(Args) = 0 then
    result := StartServiceW(fHandle, 0, nil)
  else
    result := StartServiceW(fHandle, length(Args), @Args[0]);
  if not result then
    TService.DoLog(sllLastError, 'Start(%) failed', [fName], self);
end;

function TServiceController.Stop: boolean;
begin
  if fHandle = 0 then
    result := false
  else
    result := ControlService(fHandle, SERVICE_CONTROL_STOP, fStatus);
end;

function TServiceController.SetDescription(const Description: RawUtf8): boolean;
var
  sd: TServiceDescription;
  t: TSynTempBuffer;
begin
  if Description = '' then
  begin
    result := false;
    exit;
  end;
  sd.lpDestription := Utf8ToWin32PWideChar(Description, t);
  result := ChangeServiceConfig2W(fHandle, SERVICE_CONFIG_DESCRIPTION, @sd);
  t.Done;
end;

class procedure TServiceController.CheckParameters(
  const ExeFileName: TFileName; const ServiceName, DisplayName,
  Description: RawUtf8; const Dependencies: RawUtf8);
var
  param: RawUtf8;
  i: PtrInt;

  procedure ShowError(Msg: RawUtf8);
  begin
    Msg := _fmt('%s: "%s" failed for %s', [ServiceName, Msg, param]);
    TService.DoLog(sllLastError, '%', [Msg], nil);
    ConsoleWrite(Msg, ccLightRed);
  end;

begin
  for i := 1 to high(ParamUtf8) do
  begin
    param := ParamUtf8[i];
    TService.DoLog(sllInfo,
      'Controling % with command [%]', [ServiceName, param], nil);
    if PropNameEquals(param, '/install') then
      TServiceController.Install(
        ServiceName, DisplayName, Description, true, ExeFileName, Dependencies)
    else
      with TServiceController.CreateOpenService('', '', ServiceName) do
      try
        if State = ssErrorRetrievingState then
          ShowError('State')
        else if PropNameEquals(param, '/uninstall') then
        begin
          if not Stop then
            ShowError('Stop');
          if not Delete then
            ShowError('Delete');
        end
        else if PropNameEquals(param, '/stop') then
        begin
          if not Stop then
            ShowError('Stop');
        end
        else if PropNameEquals(param, '/start') then
        begin
          if not Start([]) then
            ShowError('Start');
        end;
      finally
        Free;
      end;
  end;
end;

class function TServiceController.Install(
  const Name, DisplayName, Description: RawUtf8; AutoStart: boolean;
  ExeName: TFileName; const Dependencies, Username, Password: RawUtf8): TServiceState;
var
  ctrl: TServiceController;
  start: cardinal;
begin
  if AutoStart then
    start := SERVICE_AUTO_START
  else
    start := SERVICE_DEMAND_START;
  if ExeName = '' then
    ExeName := Executable.ProgramFileName;
  ctrl := TServiceController.CreateNewService(
    '', '', Name, DisplayName, ExeName, '', Dependencies, UserName, Password,
    SERVICE_ALL_ACCESS, SERVICE_WIN32_OWN_PROCESS, start);
  try
    result := ctrl.State;
    if result <> ssNotInstalled then
      ctrl.SetDescription(Description);
    TService.DoLog(sllDebug,
      'Install(%)=%', [Name, ToText(result)^], ctrl);
  finally
    ctrl.Free;
  end;
end;

class function TServiceController.CurrentState(const Name: RawUtf8): TServiceState;
begin
  try
    with CreateOpenService('', '', Name, SERVICE_QUERY_STATUS) do
      try
        result := GetState;
      finally
        Free;
      end;
  except
    result := ssErrorRetrievingState;
  end;
end;


{ TService }

class procedure TService.DoLog(Level: TSynLogLevel; Fmt: PUtf8Char;
  const Args: array of const; Instance: TObject);
begin
  if Assigned(WindowsServiceLog) then
    WindowsServiceLog(Level, Fmt, Args, Instance);
end;

constructor TService.Create(const aServiceName, aDisplayName: RawUTf8);
begin
  fServiceName := aServiceName;
  if aDisplayName = '' then
    fDisplayName := aServiceName
  else
    fDisplayName := aDisplayName;
  fServiceType := SERVICE_WIN32_OWN_PROCESS or SERVICE_INTERACTIVE_PROCESS;
  fStartType := SERVICE_AUTO_START;
  fStatusRec.dwServiceType := fServiceType;
  fStatusRec.dwCurrentState := SERVICE_STOPPED;
  fStatusRec.dwControlsAccepted := 31;
  fStatusRec.dwWin32ExitCode := NO_ERROR;
  DoLog(sllDebug, 'Create: % (%) running as [%]',
    [ServiceName, aDisplayName, Executable.ProgramFullSpec], self);
end;

procedure TService.CtrlHandle(Code: cardinal);
begin
  DoCtrlHandle(Code);
end;

const
  _CMD: array[0.. 5] of TShort15 = (
    'UNKNOWN', 'STOP', 'PAUSE', 'CONTINUE', 'INTERROGATE', 'SHUTDOWN');

procedure TService.DoCtrlHandle(Code: cardinal);
var
  c: PShortString;
begin
  if Code <= high(_CMD) then
    c := @_CMD[Code]
  else
    c := @_CMD[0];
  DoLog(sllTrace, '% DoCtrlHandle(SERVICE_CONTROL_%=%)',
    [ServiceName, c^, Code], self);
  try
    case Code of
      SERVICE_CONTROL_STOP:
        begin
          ReportStatus(SERVICE_STOP_PENDING, NO_ERROR, 0);
          try
            if Assigned(fOnStop) then
              fOnStop(Self);
            ReportStatus(SERVICE_STOPPED, NO_ERROR, 0);
          except
            ReportStatus(SERVICE_STOPPED, ERROR_CAN_NOT_COMPLETE, 0);
          end;
        end;
      SERVICE_CONTROL_PAUSE:
        begin
          ReportStatus(SERVICE_PAUSE_PENDING, NO_ERROR, 0);
          try
            if Assigned(fOnPause) then
              fOnPause(Self);
            ReportStatus(SERVICE_PAUSED, NO_ERROR, 0)
          except
            ReportStatus(SERVICE_PAUSED, ERROR_CAN_NOT_COMPLETE, 0)
          end;
        end;
      SERVICE_CONTROL_CONTINUE:
        begin
          ReportStatus(SERVICE_CONTINUE_PENDING, NO_ERROR, 0);
          try
            if Assigned(fOnResume) then
              fOnResume(Self);
            ReportStatus(SERVICE_RUNNING, NO_ERROR, 0);
          except
            ReportStatus(SERVICE_RUNNING, ERROR_CAN_NOT_COMPLETE, 0);
          end;
        end;
      SERVICE_CONTROL_SHUTDOWN:
        begin
          if Assigned(fOnShutdown) then
            fOnShutdown(Self);
          Code := 0;
        end;
      SERVICE_CONTROL_INTERROGATE:
        begin
          SetServiceStatus(fStatusHandle, fStatusRec);
          if Assigned(fOnInterrogate) then
            fOnInterrogate(Self);
        end;
    end;
    if Assigned(fOnControl) then
      fOnControl(Self, Code);
  except
  end;
  DoLog(sllTrace, '% DoCtrlHandle(SERVICE_CONTROL_%=%) finished',
    [ServiceName, c^, Code], self);
end;

procedure TService.Execute;
begin
  try
    if Assigned(fOnStart) then
      fOnStart(Self);
    ReportStatus(SERVICE_RUNNING, NO_ERROR, 0);
    if Assigned(fOnExecute) then
      fOnExecute(Self);
  except
    ReportStatus(SERVICE_RUNNING, ERROR_CAN_NOT_COMPLETE, 0);
  end;
  DoLog(sllTrace, '% Execute finished', [ServiceName], self);
end;

function TService.GetArgCount: integer;
begin
  result := length(fArgsList);
end;

function TService.GetArgs(Idx: integer): RawUtf8;
begin
  if cardinal(Idx) > cardinal(high(fArgsList)) then
    FastAssignNew(result)
  else
    // avoid GPF
    result := fArgsList[Idx];
end;

function TService.GetControlHandler: TServiceControlHandler;
begin
  result := fControlHandler;
  if not Assigned(result) then
    DoLog(sllError, '% GetControlHandler=nil: use TServiceSingle or ' +
      'assign a custom ControlHandler', [ServiceName], self);
end;

function TService.GetInstalled: boolean;
begin
  with TServiceController.CreateOpenService(
    '', '', fServiceName, SERVICE_QUERY_STATUS) do
  try
    result := Handle <> 0;
  finally
    Free;
  end;
end;

function TService.Install(const Params: TFileName): boolean;
var
  schService: SC_HANDLE;
  schSCManager: SC_HANDLE;
  ServicePath: TFileName;
  p: SynUnicode;
  t1, t2: TSynTempBuffer;
begin
  result := false;
  if installed then
    exit;
  ServicePath := Executable.ProgramFileName;
  if Params <> '' then
    ServicePath := ServicePath + ' ' + Params;
  p := SynUnicode(ServicePath); // use RTL for TFileName to UTF-16 conversion
  schSCManager := OpenSCManagerW(nil, nil, SC_MANAGER_ALL_ACCESS);
  if schSCManager <= 0 then
    exit;
  schService := CreateServiceW(schSCManager,
    Utf8ToWin32PWideChar(fServiceName, t1),
    Utf8ToWin32PWideChar(fDisplayName, t2),
    SERVICE_ALL_ACCESS, fServiceType, fStartType, SERVICE_ERROR_NORMAL,
    pointer(p), nil, nil, nil, nil, nil);
  t1.Done;
  t2.Done;
  if schService > 0 then
  begin
    result := true;
    CloseServiceHandle(schService);
  end;
  CloseServiceHandle(schSCManager);
end;

procedure TService.Remove;
begin
  with TServiceController.CreateOpenService(
    '', '', fServiceName, SERVICE_ALL_ACCESS) do
  try
    if Handle = 0 then
      exit;
    Stop;
    Delete;
  finally
    Free;
  end;
end;

function TService.ReportStatus(dwState, dwExitCode, dwWait: cardinal): BOOL;
var
  status: PShortString;
begin
  status := ToText(CurrentStateToServiceState(dwState));
  DoLog(sllTrace, '% ReportStatus(%,%)=%', [ServiceName,
    WinErrorShort(dwExitCode), dwWait, status^], self);
  if dwState = SERVICE_START_PENDING then
    fStatusRec.dwControlsAccepted := 0
  else
    fStatusRec.dwControlsAccepted := 31;
  fStatusRec.dwCurrentState := dwState;
  fStatusRec.dwWin32ExitCode := dwExitCode;
  fStatusRec.dwWaitHint := dwWait;
  if (dwState = SERVICE_RUNNING) or
     (dwState = SERVICE_STOPPED) then
    fStatusRec.dwCheckPoint := 0
  else
    inc(fStatusRec.dwCheckPoint);
  result := SetServiceStatus(fStatusHandle, fStatusRec);
  if not result then
    DoLog(sllLastError, '% ReportStatus(%,%)=% SetServiceStatus() failed',
      [ServiceName, dwExitCode, dwWait, status^], self);
end;

procedure TService.SetControlHandler(const Value: TServiceControlHandler);
begin
  fControlHandler := Value;
end;

procedure TService.SetStatus(const Value: TServiceStatus);
begin
  fStatusRec := Value;
  if fStatusHandle <> 0 then
    SetServiceStatus(fStatusHandle, fStatusRec);
end;

procedure TService.Start;
begin
  with TServiceController.CreateOpenService(
    '', '', fServiceName, SERVICE_ALL_ACCESS) do
  try
    Start([]);
  finally
    Free;
  end;
end;

procedure TService.Stop;
begin
  with TServiceController.CreateOpenService(
    '', '', fServiceName, SERVICE_ALL_ACCESS) do
  try
    Stop;
  finally
    Free;
  end;
end;

procedure TService.ServiceProc(ArgCount: integer; Args: PPWideChar);
var
  i: PtrInt;
  t: TSynTempBuffer;
begin
  SetCurrentThreadName('ServiceProc');
  DoLog(sllTrace, 'ServiceProc: ArgCount=% ServiceSingle=%',
    [ArgCount, self], self);
  if self = nil then
    exit;
  dec(ArgCount); // first argument is the service name to be ignored
  if (Args = nil) or
     (ArgCount <= 0) then
    fArgsList := nil // no argument
  else
  begin
    SetLength(fArgsList, ArgCount);
    for i := 0 to ArgCount - 1 do
    begin
      inc(Args); // first was service name
      Win32PWideCharToUtf8(Args^, fArgsList[i]); // to string
    end;
  end;
  fStatusHandle := RegisterServiceCtrlHandlerW(
    Utf8ToWin32PWideChar(fServiceName, t), @ControlHandler);
  t.Done;
  if fStatusHandle = 0 then
  begin
    ReportStatus(SERVICE_STOPPED, GetLastError, 0);
    exit;
  end;
  ReportStatus(SERVICE_START_PENDING, 0, 0);
  Execute;
end;


function CurrentStateToServiceState(CurrentState: cardinal): TServiceState;
begin
  case CurrentState of
    SERVICE_STOPPED:
      result := ssStopped;
    SERVICE_START_PENDING:
      result := ssStarting;
    SERVICE_STOP_PENDING:
      result := ssStopping;
    SERVICE_RUNNING:
      result := ssRunning;
    SERVICE_CONTINUE_PENDING:
      result := ssResuming;
    SERVICE_PAUSE_PENDING:
      result := ssPausing;
    SERVICE_PAUSED:
      result := ssPaused;
  else
    // e.g. SERVICE_CONTROL_SHUTDOWN
    result := ssNotInstalled;
  end;
end;

function GetServicePid(const aServiceName: RawUtf8;
  aServiceState: PServiceState): cardinal;
var
  ss: TServiceState;
  st: TServiceStatus;
  ssp: TServiceStatusProcess;
  scm: THandle;
  svc: THandle;
  size: cardinal;
begin
  result := 0;
  ss := ssErrorRetrievingState;
  scm := OpenSCManagerW(nil, nil, SC_MANAGER_CONNECT);
  if scm <> 0 then
  try
    svc := OpenServiceInstance(scm, aServiceName, SERVICE_QUERY_STATUS);
    if svc <> 0 then
    try
      if QueryServiceStatusEx(svc, SC_STATUS_PROCESS_INFO,
          @ssp, SizeOf(TServiceStatusProcess), size) then
      begin
        result := ssp.dwProcessId;
        if aServiceState <> nil then
        begin
          FillCharFast(st, SizeOf(st), 0);
          QueryServiceStatus(svc, st);
          ss := CurrentStateToServiceState(st.dwCurrentState);
        end;
      end
      else
        TService.DoLog(sllLastError, 'GetServicePid(%)', [aServiceName]);
    finally
      CloseServiceHandle(svc);
    end
    else
      ss := ssNotInstalled;
  finally
    CloseServiceHandle(scm);
  end;
  if aServiceState <> nil then
    aServiceState^ := ss;
end;

{  function that a service process specifies as the entry point function
   of a particular service. The function can have any application-defined name
  - Args points to an array of pointers that point to null-terminated
    argument strings. The first argument in the array is the name of the service,
    and subsequent arguments are any strings passed to the service by the process
    that called the StartService function to start the service. Args can
    be nil if there are no arguments. }

procedure ServiceProc(ArgCount: cardinal; Args: PPWideChar); stdcall;
begin
  ServiceSingle.ServiceProc(ArgCount, Args);
end;

function ServiceSingleRun: boolean;
var
  S: array[0..1] of TServiceTableEntry;
  t: TSynTempBuffer;
begin
  if ServiceSingle = nil then
  begin
    result := false;
    exit;
  end;
  S[0].lpServiceName := Utf8ToWin32PWideChar(ServiceSingle.ServiceName, t);
  S[0].lpServiceProc := ServiceProc;
  S[1].lpServiceName := nil;
  S[1].lpServiceProc := nil;
  { TODO : disable EExternal exception logging in ServicesSingleRun? }
  result := StartServiceCtrlDispatcherW(@S);
  t.Done;
end;


{ TServiceSingle }

procedure SingleServiceControlHandler(Opcode: LongWord); stdcall;
begin
  if ServiceSingle <> nil then
    ServiceSingle.DoCtrlHandle(Opcode);
end;

constructor TServiceSingle.Create(const aServiceName, aDisplayName: RawUtf8);
begin
  if ServiceSingle <> nil then
    raise EOSException.Create('Only one TServiceSingle is allowed at a time');
  inherited Create(aServiceName, aDisplayName);
  ServiceSingle := self;
  SetControlHandler(SingleServiceControlHandler);
end;

destructor TServiceSingle.Destroy;
begin
  try
    inherited;
  finally
    if ServiceSingle = self then
      ServiceSingle := nil;
  end;
end;


function WaitProcess(pid: cardinal; waitseconds: integer): boolean;
var
  ph: THandle;
begin
  result := false;
  ph := OpenProcess(SYNCHRONIZE, false, pid);
  if ph = 0 then
    exit;
  result := WaitForSingleObject(ph, waitseconds * 1000) = WAIT_OBJECT_0;
  CloseHandle(ph);
end;

function CancelProcess(pid: cardinal; waitseconds: integer): boolean;
begin
  result := false;
  if (integer(pid) <= 0) or
     (GetConsoleWindow <> 0) or
     not AttachConsole(pid) then
    exit;
  // we are now attached to the pid console
  SetConsoleCtrlHandler(nil, true);          // nil=ignore the event ourself
  GenerateConsoleCtrlEvent(CTRL_C_EVENT, 0); // send Ctrl+C event
  FreeConsole;                               // detach
  SetConsoleCtrlHandler(nil, false);         // remove our nil=ignore handler
  result := (waitseconds = 0) or
            WaitProcess(pid, waitseconds);
end;

function QuitProcess(pid: cardinal; waitseconds: integer): boolean;
var
  snap: THandle;
  e: TThreadEntry32;
begin
  result := false;
  if integer(pid) <= 0 then
    exit;
  snap := CreateToolhelp32Snapshot(TH32CS_SNAPTHREAD, 0);
  if snap <= 0 then
    exit;
  FillCharFast(e, SizeOf(e), 0);
  e.dwSize := SizeOf(e);
  if Thread32First(snap, e) then // loop over all threads of the system
    repeat
      if e.th32OwnerProcessID = pid then
        if PostThreadMessage(e.th32ThreadID, WM_QUIT, 0, 0) then
          result := true; // at least one thread found
    until not Thread32Next(snap, e);
  CloseHandle(snap);
  if result and
     (waitseconds <> 0) then
    result := WaitProcess(pid, waitseconds);
end;

function KillProcess(pid: cardinal; waitseconds: integer): boolean;
var
  ph: THandle;
begin
  result := false;
  if integer(pid) <= 0 then
    exit;
  ph := OpenProcess(PROCESS_TERMINATE or SYNCHRONIZE, false, pid);
  if ph = 0 then
    exit;
  result := TerminateProcess(ph, 0) and
            (WaitForSingleObject(ph, waitseconds * 1000) <> WAIT_TIMEOUT);
  CloseHandle(ph);
end;

var
  OnHandleCtrlC: TThreadMethod;

function ConsoleCtrlHandler(typ: DWord): BOOL; stdcall;
begin
  result := false;
  if Assigned(OnHandleCtrlC) then
    case typ of
      CTRL_C_EVENT,
      CTRL_CLOSE_EVENT,
      CTRL_LOGOFF_EVENT,
      CTRL_SHUTDOWN_EVENT:
        begin
          OnHandleCtrlC();
          result := true;
        end;
    end;
end;

function HandleCtrlC(const OnClose: TThreadMethod): boolean;
begin
  result := SetConsoleCtrlHandler(@ConsoleCtrlHandler, Assigned(OnClose));
  if result then
    OnHandleCtrlC := OnClose;
end;

function DropPriviledges(const UserName: RawUtf8): boolean;
begin
  result := false;
end;

function ChangeRoot(const FolderName: TFileName): boolean;
begin
  result := false;
end;

type
  TJobObjectInfoClass = (
    BasicLimitInformation              = 2,
    JobObjectBasicProcessIdList        = 3,
    BasicUIRestrictions                = 4,
    SecurityLimitInformation           = 5,
    EndOfJobTimeInformation            = 6,
    AssociateCompletionPortInformation = 7,
    ExtendedLimitInformation           = 9,
    GroupInformation                   = 11);

  TJobObjectBasicLimitInformation = record
    PerProcessUserTimeLimit: LARGE_INTEGER;
    PerJobUserTimeLimit:     LARGE_INTEGER;
    LimitFlags:            DWord;
    MinimumWorkingSetSize: PtrUInt;
    MaximumWorkingSetSize: PtrUInt;
    ActiveProcessLimit:    DWord;
    Affinity:              PtrUInt;
    PriorityClass:         DWord;
    SchedulingClass:       DWord;
  end;

  TIOCounter = record
    ReadOperationCount:  QWord;
    WriteOperationCount: QWord;
    OtherOperationCount: QWord;
    ReadTransferCount:   QWord;
    WriteTransferCount:  QWord;
    OtherTransferCount:  QWord;
  end;

  TJobObjectExtendedLimitInformation = record
    BasicLimitInformation: TJobObjectBasicLimitInformation;
    IoInfo:                TIOCounter;
    ProcessMemoryLimit:    PtrUInt;
    JobMemoryLimit:        PtrUInt;
    PeakProcessMemoryUsed: PtrUInt;
    PeakJobMemoryUsed:     PtrUInt;
  end;

const
  // to create a child process in a new job object
  // https://learn.microsoft.com/en-us/windows/win32/procthread/job-objects
  CREATE_BREAKAWAY_FROM_JOB =  $1000000;

  JOB_OBJECT_LIMIT_PROCESS_MEMORY             = $00000100;
  JOB_OBJECT_LIMIT_JOB_MEMORY                 = $00000200;
  JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION = $00000400;
  JOB_OBJECT_LIMIT_BREAKAWAY_OK               = $00000800;
  JOB_OBJECT_LIMIT_SILENT_BREAKAWAY_OK        = $00001000;
  JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE          = $00002000;

function CreateJobObjectA(lpJobAttributes: PSecurityAttributes;
   lpName: PWideChar): THandle;
  stdcall; external kernel32;
function SetInformationJobObject(hJob: THandle;
   JobObjectInformationClass: TJobObjectInfoClass; lpJobObjectInformation: pointer;
   cbJobObjectInformationLength: DWord): BOOL;
  stdcall; external kernel32;
function AssignProcessToJobObject(hJob, hProcess: THandle): BOOL;
  stdcall; external kernel32;

// redefined here so that we can share code with FPC and Delphi
function CreateProcessW(lpApplicationName: PWideChar; lpCommandLine: PWideChar;
   lpProcessAttributes, lpThreadAttributes: PSecurityAttributes;
   bInheritHandles: BOOL; dwCreationFlags: cardinal; lpEnvironment: pointer;
   lpCurrentDirectory: PWideChar; const lpStartupInfo: TStartupInfo;
   out lpProcessInformation: TProcessInformation): BOOL;
  stdcall; external kernel32;

function GetExitCodeProcess(hProcess: THandle; out lpExitCode: cardinal): BOOL;
  stdcall; external kernel32;

function CreateJobToClose(parentpid: cardinal; const ctxt: ShortString;
   allowSilentBreakaway, allowBreakaway: boolean): THandle;
var
  security: TSecurityAttributes;
  limits: TJobObjectExtendedLimitInformation;
  flags: cardinal;
  jobname: RawUtf8;
begin
  security.nLength := SizeOf(security);
  security.bInheritHandle := false; // should be false
  security.lpSecurityDescriptor := nil;
  _fmt('AutoCloseChild%d', [parentpid], jobname);
  result := CreateJobObjectA(@security, pointer(jobname));
  if result = 0 then
  begin
    if Assigned(WindowsServiceLog) then
      TService.DoLog(sllLastError, '%: CreateJobObjectA(%)', [ctxt, jobname]);
    exit;
  end;
  FillCharFast(limits, SizeOf(limits), 0);
  flags := JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
  if allowBreakaway then
    flags := flags or JOB_OBJECT_LIMIT_BREAKAWAY_OK;
  if allowSilentBreakaway then // relaxed for children (e.g. ServiceUI.exe)
    flags := flags or JOB_OBJECT_LIMIT_SILENT_BREAKAWAY_OK;
  limits.BasicLimitInformation.LimitFlags := flags;
  if SetInformationJobObject(result, ExtendedLimitInformation,
       @limits, SizeOf(limits)) then
  begin
    if Assigned(WindowsServiceLog) then
      TService.DoLog(sllTrace, '%: SetInformationJobObject(%) success',
        [ctxt, jobname]);
    exit; // success
  end;
  if Assigned(WindowsServiceLog) then
    TService.DoLog(sllLastError, '%: SetInformationJobObject(%)',
      [ctxt, jobname]);
  CloseHandle(result); // error initializing the job (too old or too new OS?)
  result := 0;
end;

function AssignJobToProcess(job, process: THandle; const ctxt: ShortString): boolean;
begin
  result := AssignProcessToJobObject(job, process);
  if not result then
    TService.DoLog(sllLastError, '%: AssignProcessToJobObject', [ctxt])
  else if Assigned(WindowsServiceLog) then
    TService.DoLog(sllTrace, '%: AssignProcessToJobObject success', [ctxt]);
end;

function RunProcess(const path, arg1: TFileName; waitfor: boolean;
  const arg2, arg3, arg4, arg5, env: TFileName; options: TRunOptions): integer;
begin
  result := RunCommand(Format('"%s" %s %s %s %s %s',
    [path, arg1, arg2, arg3, arg4, arg5]), waitfor, env, options);
end;

function RunCommand(const cmd: TRunArg; waitfor: boolean; const env: TRunArg;
  options: TRunOptions; processhandle: PHandle): integer;
var
  processinfo: TProcessInformation;
begin
  result := RunCommandWin(cmd, waitfor, processinfo, env, options);
  if processhandle <> nil then
    processhandle^ := processinfo.hProcess;
end;

function RunRedirect(const cmd: TFileName; exitcode: PInteger;
  const onoutput: TOnRedirect; waitfordelayms: cardinal; setresult: boolean;
  const env, wrkdir: TFileName; options: TRunOptions): RawByteString;
var
  res: integer;
  redir: PRawByteString;
  processinfo: TProcessInformation;
begin
  FastAssignNew(result);
  redir := nil; // if onoutput is enough (e.g. to avoid huge result)
  if setresult then
    redir := @result;
  res := RunCommandWin(cmd, {wait=}true, processinfo, env, options,
    waitfordelayms, redir, onoutput, wrkdir);
  if exitcode <> nil then
    exitcode^ := res;
end;

function RunCommandWin(const cmd: TFileName; waitfor: boolean;
  var processinfo: TWinProcessInfo; const env: TFileName;
  options: TRunOptions; waitfordelayms: cardinal;
  redirected: PRawByteString; const onoutput: TOnRedirect;
  const wrkdir: TFileName; jobtoclose: PHandle): integer;
var
  startupinfo: TStartupInfo; // _STARTUPINFOW or _STARTUPINFOA is equal here
  procsec, pipesec: TSecurityAttributes;
  exe, path: TFileName;
  rd, wr, job: THandle;
  // CreateProcess can alter the strings -> use local SynUnicode temp variables
  wcmd, wenv, wpath: SynUnicode;
  endtix: Int64;
  flags, exitcode: cardinal;
  ram: TRunAbortMethods;
  created: boolean;
  i, l: PtrInt;

  procedure ReturnLastError(const Api: ShortString; ctxt: cardinal);
  var
    err: cardinal;
  begin
    err := GetLastError;
    TService.DoLog(sllDebug, 'RunCommand: % = % (ctxt=%)',
      [Api, WinErrorShort(err), Int64(ctxt)]);
    result := -err; // returns OS API error as negative number
  end;

  function RedirectOutputAborted(killed: boolean): boolean;
  var
    new: RawByteString;
    pending, n: cardinal;
    tmp: TBuffer4K;
  begin
    result := false;
    if rd = 0 then
      exit;
    repeat
      pending := 0;
      if not PeekNamedPipe(rd, nil, 0, nil, @pending, nil) or
         (pending = 0) then // idle
      begin
        if Assigned(onoutput) then
          result := onoutput('', processinfo.dwProcessId); // true = aborted
        break;
      end;
      if pending > SizeOf(tmp) then
        pending := SizeOf(tmp);
      n := 0;
      if not ReadFile(rd, tmp, pending, n, nil) then
      begin
        ReturnLastError('ReadFile', pending);
        result := true; // abort
        exit;
      end;
      if n <= 0 then
        break;
      if redirected <> nil then
      begin
        SetLength(redirected^, l + PtrInt(n));
        MoveFast(tmp, PByteArray(redirected^)[l], n); // append without convert
        inc(l, n);
      end;
      if Assigned(onoutput) and
         not result then
      begin
        FastSetRawByteString(new, @tmp, n);
        if onoutput(new, processinfo.dwProcessId) then // notify new content
        begin
          result := true; // onoutput() returned true to abort
          if not killed then
            break;
        end;
      end;
    until false;
  end;

  function RedirectAndWait(endtix: Int64): boolean;
  begin
    repeat
      // note: WaitForMultipleObjects() with rd burns 100% of one core :(
      case WinWaitFor({ms=}500, processinfo.hProcess, roWinCheckSynchronize in options) of
        wwfSignaled:
          break;
        wwfFailed, wwfQuit:
          begin
            ReturnLastError('RedirectAndWait abort', processinfo.dwProcessId);
            result := false;
            exit;
          end;
      end;
    until RedirectOutputAborted({killed=}false) or
          ((endtix <> 0) and
           (GetTickCount64 > endtix));
    result := true;
  end;

  procedure AbortProcess;
  var
    terminated: boolean;

  begin
    // it is time to gracefully or force process ending
    if RunAbortTimeoutSecs > 0 then
    begin
      endtix := GetTickCount64 + RunAbortTimeoutSecs * 1000;
      terminated := false;
      if ramCtrlC in ram then
      begin
        // try Ctrl+C (if not disabled above)
        terminated := CancelProcess(processinfo.dwProcessId, {wait=}0) and
                      RedirectAndWait(endtix);
        TService.DoLog(sllTrace, 'RunCommand: CancelProcess(pid=%)=%',
          [processinfo.dwProcessId, ord(terminated)]);
      end;
      if (ramQuit in ram) and
         not terminated then
      begin
        // try WM_QUIT
        terminated := QuitProcess(processinfo.dwProcessId, {wait=}0) and
                      RedirectAndWait(endtix);
        TService.DoLog(sllTrace, 'RunCommand: QuitProcess(%)=%',
          [processinfo.dwProcessId, ord(terminated)]);
      end;
      if GetExitCodeProcess(processinfo.hProcess, exitcode) then
        result := exitcode
      else
        ReturnLastError('GetExitCodeProcess(soft)', processinfo.dwProcessId)
    end;
    if exitcode <> STILL_ACTIVE then
      exit;
    // soft ending via Ctrl+C or WM_QUIT was not enough: hard kill
    result := 255;
    terminated := TerminateProcess(processinfo.hProcess, result);
    TService.DoLog(sllTrace, 'RunCommand: TerminateProcess(%)=%',
      [processinfo.dwProcessId, ord(terminated)]);
  end;

begin
  // https://support.microsoft.com/en-us/help/175986/info-understanding-createprocess-and-command-line-arguments
  result := -1;
  FillCharFast(processinfo, SizeOf(processinfo), 0);
  // extract path and exe from cmd input
  if cmd = '' then
    exit;
  if cmd[1] = '"' then
  begin
    exe := copy(cmd, 2, maxInt);
    i := Pos('"', exe);
    if i = 0 then
      exit;
    SetLength(exe, i - 1); // unquote "exe" string
  end
  else
  begin
    i := Pos(' ', cmd);
    if i = 0 then
      exe := cmd // no parameter
    else
      exe := copy(cmd, 1, i - 1); // split exe and parameter(s)
  end;
  path := wrkdir;
  if (path = '') and
     (exe <> '') then
    path := ExtractFilePath(ExpandFileName(exe));
  if (path = '') and
     FileExists(Executable.ProgramFilePath + exe) then
    path := Executable.ProgramFilePath; // prefers the current folder
  // prepare the main CreateProcessW arguments
  wcmd := SynUnicode(cmd);
  UniqueString(wcmd); // CreateProcessW() modifies wcmd buffer in-place
  wpath := SynUnicode(path);
  if env <> '' then
  begin
    wenv := SynUnicode(env);
    if roEnvAddExisting in options then
    begin
      if _SystemEnvUnicode = '' then
        _GetSystemEnv;
      wenv := _SystemEnvUnicode + wenv;
    end
    else
      UniqueString(wenv);
  end;
  // prepare redirection and execution context
  FillCharFast(procsec, SizeOf(procsec), 0);
  procsec.nLength := SizeOf(procsec);
  FillCharFast(startupinfo, SizeOf(startupinfo), 0);
  startupinfo.cb := SizeOf(startupinfo);
  l := 0;
  rd := 0;
  job := 0;
  if Assigned(jobtoclose) then
    jobtoclose^ := job;
  ram := RunAbortMethods; // local copy to exclude ramCtrlC
  if Assigned(onoutput) or
     (redirected <> nil) then
  begin
    FillCharFast(pipesec, SizeOf(pipesec), 0);
    pipesec.nLength := SizeOf(pipesec);
    pipesec.bInheritHandle := true;
    if CreatePipe(rd, wr, @pipesec, 0) then
    begin
      procsec.bInheritHandle := true;
      SetHandleInformation(rd, HANDLE_FLAG_INHERIT, 0);
      startupinfo.wShowWindow := SW_HIDE;
      startupinfo.hStdInput := GetStdHandle(STD_INPUT_HANDLE);
      startupinfo.hStdOutput := wr;
      startupinfo.hStdError := wr;
      startupinfo.dwFlags := STARTF_USESTDHANDLES or STARTF_USESHOWWINDOW;
      if redirected <> nil then
        redirected^ := '';
      exclude(ram, ramCtrlC); // not compatible with redirection
    end
    else
      rd := 0;
  end;
  // https://docs.microsoft.com/en-en/windows/desktop/ProcThread/process-creation-flags
  flags := CREATE_UNICODE_ENVIRONMENT or CREATE_DEFAULT_ERROR_MODE;
  // by default, just behave as a standard Windows process would
  if not (roWinNoProcessDetach in options) then
  begin
    // RunProcess() option is [] to launch a detached console and a new process group
    // RunCommand() and RunRedirect() use RUN_CMD = [roWinNoProcessDetach]
    flags := flags or (DETACHED_PROCESS or CREATE_NEW_PROCESS_GROUP);
    exclude(ram, ramCtrlC); // not compatible with detached console or group
  end;
  if roWinNewConsole in options then
  begin
    // DETACHED_PROCESS is mutually exclusive with CREATE_NEW_CONSOLE
    flags := (flags or CREATE_NEW_CONSOLE) and not DETACHED_PROCESS;
    exclude(ram, ramCtrlC); // not compatible with stand-alone console
  end;
  if roCloseChildren in options then
    flags := flags or CREATE_BREAKAWAY_FROM_JOB; // child process in a new job
  // actually create the new process
  created := CreateProcessW(nil, pointer(wcmd), @procsec, @procsec, true,
    flags, pointer({%H-}wenv), pointer(wpath), startupinfo, processinfo);
  if (not created) and
     (flags and CREATE_BREAKAWAY_FROM_JOB <> 0) then
  begin
    TService.DoLog(sllLastError,
      'RunCommand: possible unsupported CREATE_BREAKAWAY_FROM_JOB', []);
    flags := flags and (not CREATE_BREAKAWAY_FROM_JOB);
    wcmd := SynUnicode(cmd); // CreateProcesW() modified wcmd content: recreate
    UniqueString(wcmd);
    created := CreateProcessW(nil, pointer(wcmd), @procsec, @procsec, true,
      flags, pointer({%H-}wenv), pointer(wpath), startupinfo, processinfo);
  end;
  if created then
  try
    // setup the newly created process
    if flags and CREATE_BREAKAWAY_FROM_JOB <> 0 then
    begin
      // roCloseChildren = run the new process in its own Job
      job := CreateJobToClose(processinfo.dwProcessID, 'CloseChildren',
        {allowSilentBreakaway:}true);
      if (job <> 0) and
         not AssignJobToProcess(job, processinfo.hProcess, 'CloseChildren') then
      begin
        CloseHandle(job);
        job := 0;
      end
      else if Assigned(jobtoclose) then
        jobtoclose^ := job;
    end;
    if Assigned(onoutput) then
      onoutput('', processinfo.dwProcessId); // notify started
    // main wait (and redirect) until the process is finished (or not)
    endtix := 0;
    if waitfordelayms <> INFINITE then
      endtix := GetTickCount64 + waitfordelayms;
    if rd <> 0 then
      CloseHandle(wr) // https://stackoverflow.com/a/25725197/458259
    else if not waitfor then
    begin
      // no wait nor redirection: just launch the process
      result := 0; // 0 is no true exit code, but CreateProcessW() success
      exit;
    end;
    RedirectAndWait(endtix);
    // retrieve the exit code or abort the process on timeout
    if GetExitCodeProcess(processinfo.hProcess, exitcode) and
       (exitcode <> STILL_ACTIVE) then
      result := exitcode // process finished with an exit code
    else
      AbortProcess;
    // eventually retrieve any pending output
    if rd <> 0 then
      RedirectOutputAborted({killed=}true);
  finally
    // release the handles created for this process
    CloseHandle(processinfo.hProcess);
    CloseHandle(processinfo.hThread);
    if rd <> 0 then // CloseHandle(wr) has already be done
      CloseHandle(rd);
    if (job <> 0) and
       not Assigned(jobtoclose) then
        CloseHandle(job); // caller should make CloseHandle(jobtoclose^)
  end
  else
    ReturnLastError('CreateProcessW', flags);
end;


{ TExternalProcess }

const
  PROC_THREAD_ATTRIBUTE_HANDLE_LIST = $00020002;
  EXTENDED_STARTUPINFO_PRESENT      = $00080000;

type
  TStartupInfoEx = record
    StartupInfo: TStartupInfo;
    lpAttributeList: pointer;
  end;

function TerminateJobObject(hJob: THandle; uExitCode: cardinal): BOOL;
  stdcall; external kernel32;

var
  // Vista+ API to restrict the handles inherited by a new process
  // - resolved once at startup by InitializeSpecificUnit, i.e. thread-safe
  InitializeProcThreadAttributeList: function(lpAttributeList: pointer;
    dwAttributeCount, dwFlags: DWord; var lpSize: PtrUInt): BOOL; stdcall;
  UpdateProcThreadAttribute: function(lpAttributeList: pointer; dwFlags: DWord;
    Attribute: PtrUInt; lpValue: pointer; cbSize: PtrUInt;
    lpPreviousValue, lpReturnSize: pointer): BOOL; stdcall;
  DeleteProcThreadAttributeList: procedure(lpAttributeList: pointer); stdcall;
  // serialize the inheritable handles window if there is no such API
  ExternalProcessSafe: TLightLock;

function HasProcThreadAttribute: boolean;
begin
  result := Assigned(InitializeProcThreadAttributeList) and
            Assigned(UpdateProcThreadAttribute) and
            Assigned(DeleteProcThreadAttributeList);
end;

procedure CloseValid(var h: THandle);
begin
  if h = 0 then
    exit;
  CloseHandle(h);
  h := 0;
end;

// a duplicated inheritable handle of the current stdin/stdout/stderr, or 0
function DuplicateStdHandle(std: cardinal): THandle;
var
  h: THandle;
begin
  result := 0;
  h := GetStdHandle(std);
  if (h = 0) or
     (h = INVALID_HANDLE_VALUE) or
     not DuplicateHandle(GetCurrentProcess, h, GetCurrentProcess, @result,
       0, {inherit=}true, DUPLICATE_SAME_ACCESS) then
    result := 0;
end;

function WinQuoteCommandArg(const arg: TRunArg; AlwaysQuote: boolean): TRunArg;
var
  i, bs: PtrInt;
  c: char;
begin
  if not AlwaysQuote and
     (arg <> '') and
     (Pos(' ', arg) = 0) and
     (Pos(#9, arg) = 0) and
     (Pos('"', arg) = 0) then
  begin
    result := arg;
    exit;
  end;
  result := '"';
  bs := 0;
  for i := 1 to length(arg) do
  begin
    c := arg[i];
    if c = '\' then
    begin
      inc(bs); // backslashes are only escaped before a double quote
      continue;
    end;
    if c = '"' then
      bs := bs * 2 + 1; // escape the backslashes and the double quote
    result := result + StringOfChar('\', bs) + c;
    bs := 0;
  end;
  result := result + StringOfChar('\', bs * 2) + '"'; // before the final quote
end;

// append one argument, preserving the existing minimal quoting
procedure AppendArg(var line: TRunArg; const arg: TRunArg);
  {$ifdef HASINLINE} inline; {$endif}
begin
  if line <> '' then
    line := line + ' ';
  line := line + WinQuoteCommandArg(arg, {AlwaysQuote=}false);
end;

function TExternalProcess.DoStart(const cmd: TRunArg; const args: array of TRunArg;
  const env: TRunArg; const wrkdir: TFileName; options: TRunOptions;
  withthread: boolean): boolean;
var
  si: TStartupInfoEx;
  pi: TProcessInformation;
  inr, inw, outr, outw, errr, errw: THandle;
  list: array[0..2] of THandle;
  n, i: PtrInt;
  attrsize: PtrUInt;
  flags: cardinal;
  line: TFileName;
  wcmd, wenv, wpath: SynUnicode;
  created, locked: boolean;

  procedure AddToList(h: THandle);
  var
    j: PtrInt;
  begin
    if h = 0 then
      exit;
    for j := 0 to n - 1 do
      if list[j] = h then
        exit; // e.g. stderr merged into stdout
    SetHandleInformation(h, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
    list[n] := h;
    inc(n);
  end;

  procedure CloseChildHandles;
  begin
    CloseValid(inr);
    if errw = outw then
      errw := 0; // stderr merged into stdout
    CloseValid(outw);
    CloseValid(errw);
  end;

begin
  result := false;
  fState := epsFailed; // until proven otherwise
  fOptions := options;
  // prepare the CreateProcessW() parameters
  if cmd <> '' then
    line := cmd
  else
    for i := 0 to high(args) do
      AppendArg(line, args[i]);
  wcmd := SynUnicode(line);    // inc(refcnt) on Delphi where SynUnicode=TRunArg
  UniqueString(wcmd);          // CreateProcessW() modifies wcmd buffer in-place
  wpath := SynUnicode(wrkdir); // '' = inherit the current folder, as on POSIX
  if env <> '' then
  begin
    wenv := SynUnicode(env);
    if roEnvAddExisting in options then
    begin
      if _SystemEnvUnicode = '' then
        _GetSystemEnv;
      wenv := _SystemEnvUnicode + wenv;
    end
    else
      UniqueString(wenv);
  end;
  // create all the handles as not inheritable
  inr := 0;
  inw := 0;
  outr := 0;
  outw := 0;
  errr := 0;
  errw := 0;
  if not CreatePipe(outr, outw, nil, 0) then
    exit;
  if roStdinPipe in options then
  begin
    if fStdinPosition <> 0 then
      n := 65536 // allow several nonblocking 4 KiB writes per poll
    else
      n := 0;
    CreatePipe(inr, inw, nil, n);
  end
  else if roStdinNull in options then
    inr := CreateFileW('NUL', GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE,
      nil, OPEN_EXISTING, 0, 0)
  else
    inr := DuplicateStdHandle(STD_INPUT_HANDLE);
  if inr = INVALID_HANDLE_VALUE then
    inr := 0;
  if roStderrPipe in options then
    CreatePipe(errr, errw, nil, 0)
  else if roStderrMerge in options then
    errw := outw
  else if roStderrNull in options then
      errw := CreateFileW('NUL', GENERIC_WRITE, FILE_SHARE_READ or FILE_SHARE_WRITE,
        nil, OPEN_EXISTING, 0, 0)
  else
    errw := DuplicateStdHandle(STD_ERROR_HANDLE);
  flags := PIPE_NOWAIT;
  if ((fStdinPosition <> 0) and
      ((inw = 0) or
       not SetNamedPipeHandleState(inw, flags, nil, nil))) or
     ((roStdinPipe in options) and
      (inw = 0)) or
     ((roStdinNull in options) and
      (inr = 0)) or
     ((roStderrPipe in options) and
      (errr = 0)) or
     (errw = INVALID_HANDLE_VALUE) then
  begin
    if errw = INVALID_HANDLE_VALUE then
      errw := 0;
    CloseChildHandles;
    CloseValid(inw);
    CloseValid(outr);
    CloseValid(errr);
    exit;
  end;
  if withthread then
    fWakeUpRead := CreateEvent(nil, false, false, nil);
  // https://docs.microsoft.com/en-en/windows/desktop/ProcThread/process-creation-flags
  // - own process group to send CTRL_BREAK, suspended until assigned to its job
  flags := CREATE_UNICODE_ENVIRONMENT or CREATE_DEFAULT_ERROR_MODE or
           CREATE_NEW_PROCESS_GROUP or CREATE_SUSPENDED;
  if not (roWinNoProcessDetach in options) then
    flags := flags or DETACHED_PROCESS;
  if roWinNewConsole in options then
    flags := (flags or CREATE_NEW_CONSOLE) and not DETACHED_PROCESS;
  if roCloseChildren in options then
    flags := flags or CREATE_BREAKAWAY_FROM_JOB;
  FillCharFast(si, SizeOf(si), 0);
  si.StartupInfo.cb := SizeOf(si.StartupInfo);
  si.StartupInfo.dwFlags := STARTF_USESTDHANDLES or STARTF_USESHOWWINDOW;
  si.StartupInfo.wShowWindow := SW_HIDE;
  si.StartupInfo.hStdInput := inr;
  si.StartupInfo.hStdOutput := outw;
  si.StartupInfo.hStdError := errw;
  // the child should inherit its own handles, and nothing else
  n := 0;
  AddToList(inr);
  AddToList(outw);
  AddToList(errw);
  locked := not HasProcThreadAttribute;
  if not locked then
  begin
    attrsize := 0;
    InitializeProcThreadAttributeList(nil, 1, 0, attrsize);
    GetMem(si.lpAttributeList, attrsize);
    if InitializeProcThreadAttributeList(si.lpAttributeList, 1, 0, attrsize) then
      if UpdateProcThreadAttribute(si.lpAttributeList, 0,
           PROC_THREAD_ATTRIBUTE_HANDLE_LIST, @list, n * SizeOf(THandle),
           nil, nil) then
      begin
        si.StartupInfo.cb := SizeOf(si);
        flags := flags or EXTENDED_STARTUPINFO_PRESENT;
      end
      else
        DeleteProcThreadAttributeList(si.lpAttributeList);
    if flags and EXTENDED_STARTUPINFO_PRESENT = 0 then
    begin
      FreeMem(si.lpAttributeList);
      si.lpAttributeList := nil;
      locked := true;
    end;
  end;
  if locked then
    ExternalProcessSafe.Lock; // no concurrent CreateProcessW() from this class
  try
    created := CreateProcessW(nil, pointer(wcmd), nil, nil, {inherit=}true,
      flags, pointer({%H-}wenv), pointer(wpath), si.StartupInfo, pi);
    if (not created) and
       (flags and CREATE_BREAKAWAY_FROM_JOB <> 0) and
       (GetLastError = ERROR_ACCESS_DENIED) then
    begin
      // our own job forbids breakaway: keep the child in it - since Windows 8,
      // jobs nest, so the job created below still applies
      flags := flags and not CREATE_BREAKAWAY_FROM_JOB;
      wcmd := SynUnicode(line);
      UniqueString(wcmd);
      created := CreateProcessW(nil, pointer(wcmd), nil, nil, true,
        flags, pointer(wenv), pointer(wpath), si.StartupInfo, pi);
    end;
    CloseChildHandles;
  finally
    if locked then
      ExternalProcessSafe.UnLock;
    if si.lpAttributeList <> nil then
    begin
      DeleteProcThreadAttributeList(si.lpAttributeList);
      FreeMem(si.lpAttributeList);
    end;
  end;
  if not created then
  begin
    CloseValid(inw);
    CloseValid(outr);
    CloseValid(errr);
    CloseValid(fWakeUpRead);
    exit;
  end;
  // put the process in its own job, to terminate it with its children
  if roCloseChildren in options then
    fJob := CreateJobToClose(pi.dwProcessId, 'ExternalProcess',
      {allowSilentBreakaway=}false, {allowBreakaway=}false)
  else
    fJob := CreateJobObjectA(nil, nil);
  if (fJob <> 0) and
     not AssignJobToProcess(fJob, pi.hProcess, 'ExternalProcess') then
    CloseValid(fJob);
  // with roCloseChildren, never resume a child if containment failed
  created := not ((roCloseChildren in options) and (fJob = 0));
  if created then
    created := ResumeThread(pi.hThread) <> cardinal(-1);
  if not created then
  begin
    TerminateProcess(pi.hProcess, 255);
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    CloseValid(fJob);
    CloseValid(inw);
    CloseValid(outr);
    CloseValid(errr);
    CloseValid(fWakeUpRead);
    exit; // fState is still epsFailed
  end;
  CloseHandle(pi.hThread);
  fProcess := pi.hProcess;
  fPid := pi.dwProcessId;
  fStdin := inw;
  fStdout := outr;
  fStderr := errr;
  fState := epsRunning;
  result := true;
end;

function TExternalProcess.DoReap: boolean;
var
  code: cardinal;
begin
  fSafe.Lock;
  try
    // WaitForSingleObject() is reliable, whereas STILL_ACTIVE = 259 is not
    if (fState = epsRunning) and
       (WaitForSingleObject(fProcess, 0) <> WAIT_TIMEOUT) then
    begin
      if GetExitCodeProcess(fProcess, code) then
        fExitCode := integer(code);
      fState := epsExited;
    end;
    result := fState <> epsRunning;
  finally
    fSafe.UnLock;
  end;
end;

procedure TExternalProcess.DoSignal(hard: boolean);
begin
  fSafe.Lock;
  try
    if fState <> epsRunning then
      exit;
    if hard then
    begin
      // stop the process and all its children, as on POSIX
      if (fJob = 0) or
         not TerminateJobObject(fJob, 255) then
        TerminateProcess(fProcess, 255);
    end
    else
    begin
      // the process has its own group: CTRL_BREAK if it shares our console
      if (roWinNoProcessDetach in fOptions) and
         not (roWinNewConsole in fOptions) then
        GenerateConsoleCtrlEvent(CTRL_BREAK_EVENT, fPid);
      QuitProcess(fPid, 0); // WM_QUIT for GUI processes
    end;
  finally
    fSafe.UnLock;
  end;
end;

function TExternalProcess.DoPump(timeoutms: integer): integer;
var
  endtix: Int64;
  ms: cardinal;
  wrote: boolean;
  buf: TBuffer64K;

  // anonymous pipes can't be waited for: peek, and read what is available
  function ReadPipe(var h: THandle; iserror: boolean): integer;
  var
    avail, n: cardinal;
  begin
    result := 0;
    if h = 0 then
      exit;
    avail := 0;
    if not PeekNamedPipe(h, nil, 0, nil, @avail, nil) then
    begin
      CloseValid(h); // ERROR_BROKEN_PIPE = closed by the child = EOF
      exit;
    end;
    if avail = 0 then
      exit;
    if avail > SizeOf(buf) then
      avail := SizeOf(buf);
    n := 0;
    if ReadFile(h, buf, avail, n, nil) and
       (n > 0) then
    begin
      DoOutput(@buf, n, iserror);
      result := n;
    end
    else
      CloseValid(h);
  end;

begin
  endtix := 0;
  if timeoutms > 0 then
    endtix := GetTickCount64 + timeoutms;
  ms := 1;
  repeat
    result := ReadPipe(fStdout, false) + ReadPipe(fStderr, true);
    if (fStdout = 0) and
       (fStderr = 0) then
    begin
      if fStdinPosition <> 0 then
        EndStdinContent;
      SetFlag(fOutputEof);
      if result = 0 then
        result := -1;
      exit;
    end;
    wrote := (fStdinPosition <> 0) and PumpStdin;
    if (result > 0) or
       IsSet(fTerminated) or
       (timeoutms = 0) or
       ((endtix <> 0) and
        (GetTickCount64 >= endtix)) then
      exit;
    if wrote then
    begin
      ms := 1;
      continue;
    end;
    if fWakeUpRead <> 0 then
      WaitForSingleObject(fWakeUpRead, ms) // DoWakeUp
    else
      SleepHiRes(ms);
    if ms < 16 then
      ms := ms shl 1; // poll up to every 16 ms when idle
  until false;
end;

function TExternalProcess.DoWriteSome(p: pointer; len: integer): integer;
var
  n: cardinal;
begin
  if WriteFile(fStdin, p^, len, n, nil) then
    result := n
  else
    result := -1;
end;

function TExternalProcess.DoWrite(p: pointer; len: PtrInt): boolean;
var
  n: cardinal;
begin
  result := false;
  if fStdin = 0 then
    exit;
  while len > 0 do
  begin
    n := 0;
    if not WriteFile(fStdin, p^, len, n, nil) then
      exit; // e.g. ERROR_NO_DATA if the process ended
    inc(PByte(p), n);
    dec(len, n);
  end;
  result := true;
end;

procedure TExternalProcess.DoCloseStdin;
begin
  CloseValid(fStdin);
end;

procedure TExternalProcess.DoClose;
begin
  CloseValid(fStdin);
  CloseValid(fStdout);
  CloseValid(fStderr);
  CloseValid(fWakeUpRead);
  CloseValid(fProcess);
  CloseValid(fJob); // with roCloseChildren, kill any remaining child
end;

procedure TExternalProcess.DoWakeUp;
begin
  if fWakeUpRead <> 0 then
    SetEvent(fWakeUpRead);
end;


{ ****************** Gather Operating System Information }

const
  // lpMinimumApplicationAddress retrieved from Windows is very low ($10000)
  // - i.e. maximum number of ID per table would be 65536 in TOrm.GetID
  // - so we'll force an higher and almost "safe" value as 1,048,576
  // (real value from runnning Windows is greater than $400000)
  MIN_PTR_VALUE = $100000;

  // see http://msdn.microsoft.com/en-us/library/ms724833(v=vs.85).aspx
  VER_NT_WORKSTATION = 1;
  VER_NT_DOMAIN_CONTROLLER = 2;
  VER_NT_SERVER = 3;
  SM_SERVERR2 = 89;
  PROCESSOR_ARCHITECTURE_AMD64 = 9;

type
  TSystemLogicalProcessorRelation = (
    RelationProcessorCore,
    RelationNumaNode,
    RelationCache,
    RelationProcessorPackage,
    RelationGroup);
  TSystemLogicalProcessorCache = (
    CacheUnified,
    CacheInstruction,
    CacheData,
    CacheTrace);
  TSystemCacheDescriptor = record
    Level: byte;
    Associativity: byte;
    LineSize: Word;
    Size: DWord;
    CacheType: TSystemLogicalProcessorCache;
  end;
  TSystemLogicalProcessorInformation = record
    ProcessorMask: PtrUInt;
    case Relationship: TSystemLogicalProcessorRelation of
      RelationProcessorCore: (
        ProcessorCoreFlags: byte);
      RelationNumaNode: (
        NumaNodeNumber: DWord);
      RelationCache: (
        Cache: TSystemCacheDescriptor);
      RelationGroup: (
        Reserved: array[0..1] of QWord); // to define the actual struct size
  end;

{$ifndef UNICODE}
function GetVersionEx(var lpVersionInformation: TOSVersionInfoEx): BOOL;
  stdcall; external kernel32 name 'GetVersionExA';
{$endif UNICODE}

function GetLocalTimeOffset: integer; // not defined in oldest Delphi
var
  tzi: TTimeZoneInformation;
begin
   case GetTimeZoneInformation(tzi) of
     TIME_ZONE_ID_UNKNOWN:
       result := tzi.Bias;
     TIME_ZONE_ID_STANDARD:
       result := tzi.Bias + tzi.StandardBias;
     TIME_ZONE_ID_DAYLIGHT:
       result := tzi.Bias + tzi.DaylightBias;
   else
     result := 0;
   end;
end;

function UUID_CACHE: TFileName;
begin // where to cache our computed UUID as a local file
  result := GetSystemPath(spCommonData) + 'synopse.uuid';
end;

const // https://learn.microsoft.com/en-us/windows/win32/sysinfo/image-file-machine-constants
  IMAGE_FILE_MACHINE_UNKNOWN = 0; // if the process is not under WOW64
  IMAGE_FILE_MACHINE_I386    = $014c;
  IMAGE_FILE_MACHINE_AMD64   = $8664;
  IMAGE_FILE_MACHINE_ARM64   = $aa64;

procedure InitializeSpecificUnit;
var
  h: THandle;
  IsWow64Process: function(Handle: THandle; var Res: BOOL): BOOL; stdcall;
  IsWow64Process2: function(Handle: THandle; var Process, Machine: word): BOOL; stdcall;
  GetNativeSystemInfo: procedure(var SystemInfo: TSystemInfo); stdcall;
  GetLogicalProcessorInformation: function(Info: pointer; var Len: DWord): BOOL; stdcall;
  wine_get_version: function: PAnsiChar; stdcall;
  mem: TMemoryStatusEx;
  res: BOOL;
  process, machine: word;
  P: pointer;
  Vers: TWindowsVersion;
  reg: TWinRegistry;
  rnd: PHash128;
  proc: array of TSystemLogicalProcessorInformation;
  pi: ^TSystemLogicalProcessorInformation;
  n: PtrInt;
  argv, a: PPointer;
  argc: integer; // not PtrInt
  siz: DWord;
begin
  // 1. minimal fallback to support of very old 32-bit CPU without SSE2
  {$ifdef ASMX86}
  {$ifndef HASNOSSE2}
  if not (cfSSE2 in CpuFeatures) then // introduced in year 2000 with Pentium 4
  begin
    ConsoleWrite('WARNING: too old CPU - recompile with HASNOSSE2', ccLightRed);
    // avoid illegal opcode in MoveFast() and SynLZ functions
    {$ifdef ISDELPHI} // FPC_X86 already redirect to FastCode RTL Move()
    RedirectCode(@MoveFast, @System.Move);
    {$endif ISDELPHI}
    RedirectCode(@SynLZdecompress1, @SynLZdecompress1Pas); // bypass SSE2 code
    ByteScanIndex := @ByteScanIndexPas;
    RedirectCode(@IntegerScanIndex, @IntegerScanIndexPas);
    RedirectCode(@WordScanIndex,    @WordScanIndexPas);
    // note: FillCharFast is handled by mormot.core.base via ERMSB, but some
    // other (e.g. crypto) code is likely to fail at runtime - use HASNOSSE2
  end;
  {$endif HASNOSSE2}
  {$endif ASMX86}
  // 2. late-binding of newest Windows APIs
  h := GetModuleHandle(kernel32);
  kernelHandle := h;
  GetSystemTimePreciseAsFileTime :=
    LibraryResolve(h, 'GetSystemTimePreciseAsFileTime'); // Win8+
  if not Assigned(GetSystemTimePreciseAsFileTime) then
    GetSystemTimePreciseAsFileTime := @GetSystemTimeAsFileTime;
  QueryPerformanceFrequency(PInt64(@_QueryPerformanceFrequency)^);
  if _QueryPerformanceFrequency = 0 then
    raise Exception.Create('QueryPerformanceFrequency=0'); // paranoid
  _QueryPerformanceFrequencyPer10 := _QueryPerformanceFrequency = 10000000;
  IsWow64Process := LibraryResolve(h, 'IsWow64Process');
  res := false;
  IsWow64 := Assigned(IsWow64Process) and
             IsWow64Process(GetCurrentProcess, res) and
             res;
  if IsWow64 then
  begin
    // see http://msdn.microsoft.com/en-us/library/ms724381(v=VS.85).aspx
    GetNativeSystemInfo := LibraryResolve(h, 'GetNativeSystemInfo');
    include(WindowsSpecs, wsWow64);
  end
  else
    @GetNativeSystemInfo := nil;
  // see https://learn.microsoft.com/en-us/windows/arm/apps-on-arm-x86-emulation
  IsWow64Process2 := LibraryResolve(h, 'IsWow64Process2'); // Windows 10+
  process := 0;
  machine := IMAGE_FILE_MACHINE_UNKNOWN; // default = not under WOW64
  IsWow64Emulation :=
    Assigned(IsWow64Process2) and
    IsWow64Process2(GetCurrentProcess, process, machine) and
    {$ifdef CPUINTEL} not {$endif} // detecting PRISM is enough by now
    ((machine = IMAGE_FILE_MACHINE_I386) or
     (machine = IMAGE_FILE_MACHINE_AMD64));
  if IsWow64Emulation then
    WindowsSpecs := WindowsSpecs + // adapt to PRISM limitations at runtime
      [wsWow64Emulation, wsPrism, wsFavorFewThreads, wsWeakDpAPI, wsWeakHttpApi];
  // Vista+ kernel32.dll APIs
  GetTickCount64 := LibraryResolve(h, 'GetTickCount64'); // Vista+
  if not Assigned(GetTickCount64) then
    GetTickCount64 := @GetTickCount64ForXP;
  QueryFullProcessImageNameW     := LibraryResolve(h, 'QueryFullProcessImageNameW');
  InitializeProcThreadAttributeList :=
    LibraryResolve(h, 'InitializeProcThreadAttributeList');
  UpdateProcThreadAttribute      := LibraryResolve(h, 'UpdateProcThreadAttribute');
  DeleteProcThreadAttributeList  := LibraryResolve(h, 'DeleteProcThreadAttributeList');
  GetLogicalProcessorInformation := LibraryResolve(h, 'GetLogicalProcessorInformation');
  CreateSymbolicLinkW            := LibraryResolve(h, 'CreateSymbolicLinkW');
  InitializeSRWLock              := LibraryResolve(h, 'InitializeSRWLock');
  AcquireSRWLockExclusive        := LibraryResolve(h, 'AcquireSRWLockExclusive');
  ReleaseSRWLockExclusive        := LibraryResolve(h, 'ReleaseSRWLockExclusive');
  if not Assigned(InitializeSRWLock) or
     not Assigned(AcquireSRWLockExclusive) or
     not Assigned(ReleaseSRWLockExclusive) then
  begin // SRW was introduced with Vista: on XP, fallback to our TLightLock
    InitializeSRWLock       := @InitializeSRWLockForXP;
    AcquireSRWLockExclusive := @AcquireSRWLockExclusiveForXP;
    ReleaseSRWLockExclusive := @ReleaseSRWLockExclusiveForXP;
  end;
  // 3. retrieve system information
  TimeZoneLocalBias := -GetLocalTimeOffset;
  FillcharFast(SystemInfo, SizeOf(SystemInfo), 0);
  if Assigned(GetNativeSystemInfo) then
    GetNativeSystemInfo(SystemInfo)
  else
    Windows.GetSystemInfo(SystemInfo);
  GetMem(P, 10); // ensure that using MIN_PTR_VALUE won't break anything
  if (PtrUInt(P) > MIN_PTR_VALUE) and
     (PtrUInt(SystemInfo.lpMinimumApplicationAddress) <= MIN_PTR_VALUE) then
    PtrUInt(SystemInfo.lpMinimumApplicationAddress) := MIN_PTR_VALUE;
  FreeMem(P);
  FillCharFast(mem, SizeOf(mem), 0);
  mem.dwLength := SizeOf(mem);
  if GlobalMemoryStatusEx(mem) then
    SystemMemorySize := mem.ullTotalPhys;
  OSVersionInfo.dwOSVersionInfoSize := SizeOf(OSVersionInfo);
  GetVersionEx(OSVersionInfo);
  Vers := wUnknown;
  with OSVersionInfo do
    // see https://msdn.microsoft.com/en-us/library/windows/desktop/ms724833
    case dwMajorVersion of
      5:
        case dwMinorVersion of
          0:
            Vers := w2000; // should not happen, but maybe with API translation
          1:
            Vers := wXP;
          2:
            if (wProductType = VER_NT_WORKSTATION) and
               (SystemInfo.wProcessorArchitecture = PROCESSOR_ARCHITECTURE_AMD64) then
              Vers := wXP_64
            else if GetSystemMetrics(SM_SERVERR2) = 0 then
              Vers := wServer2003
            else
              Vers := wServer2003_R2;
        end;
      6:
        case dwMinorVersion of
          0:
            Vers := wVista;
          1:
            Vers := wSeven;
          2:
            Vers := wEight;
          3:
            Vers := wEightOne;
          4:
            Vers := wTen;
        end;
      10:
        Vers := wTen;
    end;
  if Vers >= wVista then
  begin
    // see https://en.wikipedia.org/wiki/List_of_Microsoft_Windows_versions
    if OSVersionInfo.wProductType <> VER_NT_WORKSTATION then
    begin
      // Server edition
      inc(Vers, 2); // e.g. wEight -> wServer2012
      if Vers = wServer2016 then
        // we identify only LTSC server versions
        // see e.g. https://betawiki.net/wiki/Windows_Server_2025
        if OSVersionInfo.dwBuildNumber >= 17609 then     // up to 17763 RTM
          if OSVersionInfo.dwBuildNumber >= 19504 then   // up to 20348 Preview
            if OSVersionInfo.dwBuildNumber >= 25871 then // up to 26100 Preview
              if OSVersionInfo.dwBuildNumber >= 29531 then
                Vers := wServer2028_64
              else
                Vers := wServer2025_64
            else
              Vers := wServer2022_64
          else
            Vers := wServer2019_64;
    end
    else if (Vers = wTen) and
            (OSVersionInfo.dwBuildNumber >= 22000) then
      // Windows 11 has always 22000.###
      Vers := wEleven;
    if (SystemInfo.wProcessorArchitecture = PROCESSOR_ARCHITECTURE_AMD64) and
       (Vers < wServer2019_64) then
      inc(Vers);   // e.g. wEight -> wEight64
  end;
  OSVersion := Vers;
  OpenProcessAccess := PROCESS_QUERY_LIMITED_INFORMATION;
  if Vers < wVista then
    OpenProcessAccess := PROCESS_QUERY_INFORMATION or PROCESS_VM_READ;
  OSVersion32.os := osWindows;
  OSVersion32.win := Vers;
  OSVersion32.winbuild := OSVersionInfo.dwBuildNumber;
  if OSVersion >= wEight then
  begin
    h := Windows.LoadLibrary('API-MS-Win-Core-Synch-l1-2-0.dll'); // Win8+
    WaitOnAddress       := LibraryResolve(h, 'WaitOnAddress');
    WakeByAddressSingle := LibraryResolve(h, 'WakeByAddressSingle');
    WakeByAddressAll    := LibraryResolve(h, 'WakeByAddressAll');
    if Assigned(WaitOnAddress) and
       Assigned(WakeByAddressSingle) and
       Assigned(WakeByAddressAll) then
    begin
      OsWaitOnValue    := @_OsWaitOnValue;
      OsWakeOnValue    := @WakeByAddressSingle; // defined as stdcall
      OsWakeAllOnValue := @WakeByAddressAll;    // defined as stdcall
    end;
  end;
  if (OSVersion in [wEleven, wEleven_64]) or
     (OSVersion >= wServer2022_64) then
    // TLS 1.3 is officially supported starting in Windows 11 and Server 2022:
    // enabling TLS 1.3 on earlier versions of Windows is possible through the
    // registry, but is explictly documented as unsafe by Microsoft
    include(WindowsSpecs, wsTls13);
  h := GetModuleHandle(ntdll); // late binding over unstable / altered API
  if h > 0 then
  begin
    ntHandle := h;
    wine_get_version := LibraryResolve(h, 'wine_get_version');
    if Assigned(wine_get_version) then
    begin
      OSVersionInfoEx := wine_get_version;
      OSVersionInfoEx := TrimU(Join(['Wine ', TrimU(OSVersionInfoEx)]));
      WindowsSpecs := WindowsSpecs +
        [wsWine, wsWeakDpAPI, wsWeakHttpApi, wsWeakHttpSys, wsWeakCng];
    end
    {$ifdef CPUINTEL}
    else if IsWow64Emulation then
      OSVersionInfoEx := 'Prism'
    {$endif CPUINTEL};
    RtlIpv6StringToAddress := LibraryResolve(h, 'RtlIpv6StringToAddressA');
  end;
  // 4. retrieve Software/Hardware information from Registry
  if reg.ReadOpen(wrLocalMachine, 'Software\Microsoft\Windows NT\CurrentVersion') then
  begin
    WindowsUbr            := reg.ReadDword('UBR');
    WindowsProductName    := reg.ReadString('ProductName');
    WindowsDisplayVersion := reg.ReadString('DisplayVersion');
  end;
  with OSVersionInfo do
  begin
    _fmt('Windows %s (%d.%d.%d)', [WINDOWS_NAME[Vers],
      dwMajorVersion, dwMinorVersion, dwBuildNumber], OSVersionText);
    if wServicePackMajor <> 0 then
      insert(_fmt('SP%d ', [wServicePackMajor]), OSVersionText,
        PosExChar('(', OSVersionText));
  end;
  if WindowsUbr <> 0 then
    insert(_fmt('.%d', [WindowsUbr]), OSVersionText, length(OSVersionText));
  if WindowsDisplayVersion <> '' then // append e.g. '25H2'
    insert(Join([WindowsDisplayVersion, ' ']), OSVersionText,
      PosExChar('(', OSVersionText));
  if OSVersionInfoEx <> '' then
    OSVersionText := Join([OSVersionText, ' - ', OSVersionInfoEx]);
  {$ifdef ASMINTEL}  // from CPUID
  CpuInfoText := IntelBrand;
  if CpuInfoText = '' then
  {$endif ASMINTEL}
    if reg.ReadOpen(wrLocalMachine,
      'Hardware\Description\System\CentralProcessor\0', {close=}true) then
    begin
      {$ifdef CPUINTEL} // too vague on WinArm - e.g. 'virt-10.0'
      CpuInfoText := reg.ReadString('ProcessorNameString');
      if CpuInfoText = '' then
      {$endif CPUINTEL}
        CpuInfoText := reg.ReadString('Identifier');
    end;
  if {%H-}CpuInfoText = '' then
    CpuInfoText := GetSystemEnv('PROCESSOR_IDENTIFIER');
  if reg.ReadOpen(wrLocalMachine, 'Hardware\Description\System\BIOS', true) then
  begin
    _Smbios[sbiManufacturer]      := reg.ReadString('SystemManufacturer');
    _Smbios[sbiProductName]       := reg.ReadString('SystemProductName');
    _Smbios[sbiVersion]           := reg.ReadString('SystemVersion');
    _Smbios[sbiBiosVersion]       := reg.ReadString('BIOSVersion');
    _Smbios[sbiBiosVendor]        := reg.ReadString('BIOSVendor');
    _Smbios[sbiBiosDate]          := reg.ReadString('BIOSReleaseDate');
    _Smbios[sbiSku]               := reg.ReadString('SystemSKU');
    _Smbios[sbiBoardManufacturer] := reg.ReadString('BaseBoardManufacturer');
    _Smbios[sbiBoardProductName]  := reg.ReadString('BaseBoardProduct');
    _Smbios[sbiBoardVersion]      := reg.ReadString('BaseBoardVersion');
  end;
  if (_Smbios[sbiProductName] = '') or
     (_Smbios[sbiBiosVersion] = '') then // e.g. XP has no System\BIOS entry
    if reg.ReadOpen(wrLocalMachine, 'Hardware\Description\System', true) then
    begin
      if _Smbios[sbiProductName] = '' then
        _Smbios[sbiProductName] := reg.ReadString('SystemBiosVersion');
      if _Smbios[sbiBiosVersion] = '' then
        _Smbios[sbiBiosVersion] := reg.ReadString('VideoBiosVersion');
    end;
  reg.Close;
  Join([_Smbios[sbiManufacturer], ' ', _Smbios[sbiProductName], ' ',
        _Smbios[sbiBiosVersion]], BiosInfoText);
  siz := 0;
  if Assigned(GetLogicalProcessorInformation) and
     not GetLogicalProcessorInformation(nil, siz) and
     (GetLastError = ERROR_INSUFFICIENT_BUFFER) then
  begin
    n := siz div SizeOf(pi^);
    if (n <= 2048) and
       (DWord(n) * SizeOf(pi^) = siz) then
    begin
      SetLength(proc, n);
      if GetLogicalProcessorInformation(pointer(proc), siz) then
      begin
        pi := pointer(proc);
        repeat
          case pi^.Relationship of
            RelationProcessorCore:
              inc(CpuCores);
            RelationProcessorPackage: // physical processor socket
              AddPtrUInt(TPtrUIntDynArray(CpuSocketsMask), integer(CpuSockets),
                pi^.ProcessorMask);
            RelationCache:            // raw cache information
              if pi^.Cache.CacheType in [CacheUnified, CacheData] then
                if (pi^.Cache.Level >= low(CpuCache)) and
                   (pi^.Cache.Level <= high(CpuCache)) then
                  with CpuCache[pi^.Cache.Level] do
                    if (Count = 0) or
                       (pi^.Cache.CacheType <> CacheUnified) then
                    begin
                      inc(Count);
                      Size := pi^.Cache.Size;
                      LineSize := pi^.Cache.LineSize;
                    end;
          end;
          inc(pi);
          dec(n);
        until n = 0;
      end;
    end;
  end;
  // 5. compute some minimal entropy using the just retrieved info
  rnd := @SystemEntropy.Startup;
  CoCreateGuid(rnd^); // very fast and unique (but not strong)
  SystemEntropy.LiveFeed.b := rnd^;
  crc32c128(rnd, @SystemInfo, SizeOf(SystemInfo));
  crc32c128(rnd, @mem, SizeOf(mem));
  crc32c128(rnd, @OSVersionInfo, SizeOf(OSVersionInfo));
  // CpuCache, Executable.Hash, CpuFeatures will be added in main mormot.core.os
  // 6. fill ParamUtf8[] using the proper Windows API
  argv := nil;
  if DelayedProc(CommandLineToArgvW, Shell32Dll, shell32,
       'CommandLineToArgvW') then
    argv := CommandLineToArgvW(Windows.GetCommandLineW, argc);
  if argv <> nil then
  begin
    // use standard OS parser, consistent between Delphi and FPC
    SetLength(ParamUtf8, argc);
    a := argv;
    for n := 1 to argc - 1 do
    begin
      inc(a); // ParamUtf8[0] is set later
      Win32PWideCharToUtf8(a^, ParamUtf8[n]);
    end;
    LocalFree(argv);
  end
  else
  begin
    // fallback for WinPE without shell32.dll
    n := ParamCount;
    if n < 0 then
      n := 0;
    SetLength(ParamUtf8, n + 1);
    for n := 1 to high(ParamUtf8) do
      _toutf8(ParamStr(n), ParamUtf8[n]);
  end;
end;

procedure FinalizeSpecificUnit;
begin
  if CoInitCounter <> 0 then
    ConsoleWrite('Missing CoUninit (e.g. TOleDBConnection.Destroy call)');
end;


