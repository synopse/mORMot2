/// BZip2 compression and decompression
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.lib.bzip2;

{
  *****************************************************************************

   Cross-Platform and Cross-Compiler BZip2 Compression and Decompression
   - Pure Pascal BZip2 Decompression Stream
   - Low-Level libbz2 API Dynamic Binding
   - BZip2 Compression Stream via libbz2
   - TAlgoBzip2 High-Level Algorithm

  *****************************************************************************

  Decompression is implemented in pure pascal, from our mORMot 1 SynBzPas.pas
  unit, so has no external dependency: it streams its output block per block,
  verifies the block and stream CRCs, and checks all values read from the input
  as libbzip2 1.0.8 does - at about the libbz2 speed, e.g. 49MB/s vs 51MB/s for
  source code text on x86_64.
  Compression calls the libbz2 library (.dll/.so/.dylib), loaded on demand.

}

interface

{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,      // for TSynLibrary
  mormot.core.buffers; // for TAlgoCompress


{ ****************** Pure Pascal BZip2 Decompression Stream }

const
  /// maximum number of Huffman tables in a bzip2 block
  BZ_N_GROUPS = 6;
  /// maximum number of symbols in a bzip2 Huffman alphabet
  BZ_MAX_ALPHA_SIZE = 258;
  /// maximum length of a bzip2 Huffman code, plus 3 for decoding tables
  BZ_MAX_CODE_LEN = 23;
  /// maximum number of Huffman table selectors in a bzip2 block
  // - libbzip2 1.0.8 accepts up to 32767 selectors but ignores any above
  BZ_MAX_SELECTORS = 18002;

type
  /// the errors detected by TBzip2Reader
  TBzip2Error = (
    bzeNone,
    bzeTruncated,
    bzeHeader,
    bzeData,
    bzeCrc);

  /// byte frequencies for inverse Burrows-Wheeler transformation
  TBzip2Freq = array[0 .. 256] of integer;

  /// a TStream decompressing some .bz2 content in pure pascal
  // - Read() returns the uncompressed data of the .bz2 source, which may
  // consist of several concatenated streams, e.g. as written by pbzip2
  // - the block and stream CRCs are verified, and each value read from the
  // input is checked, so that corrupted or truncated input, or any data after
  // the last stream, raise an EAlgoCompress exception
  // - randomized blocks (deprecated since bzip2 0.9.5) are not supported
  TBzip2Reader = class(TStreamWithNoSeek)
  protected
    fIn, fInEnd: PByte;
    fBits, fBitsCount: cardinal;
    fError: TBzip2Error;
    fInBlock: boolean;
    fRun, fLast, fRepeat: byte;
    fCrc, fBlockCrc, fStreamCrc: cardinal;
    fPos, fLeft: cardinal;
    fBlockSize, fStreams, fTTLen: integer;
    fTT: PCardinalArray;
    fSource: TStream;
    fBuf: RawByteString;
    fSeqToUnseq: TByteToByte;
    fMinLen: array[0 .. BZ_N_GROUPS - 1] of byte;
    fLen:    array[0 .. BZ_N_GROUPS - 1, 0 .. BZ_MAX_ALPHA_SIZE - 1] of byte;
    fPerm:   array[0 .. BZ_N_GROUPS - 1, 0 .. BZ_MAX_ALPHA_SIZE - 1] of word;
    fLimit, fBase: array[0 .. BZ_N_GROUPS - 1, 0 .. BZ_MAX_CODE_LEN - 1] of integer;
    fSelector: array[0 .. BZ_MAX_SELECTORS - 1] of byte;
    procedure SetError(Error: TBzip2Error);
    function ReadInput: boolean;
    procedure NeedInput;
    function GetBits(const Count: cardinal): cardinal;
      {$ifdef HASINLINE} inline; {$endif}
    function GetOneBit: cardinal;
      {$ifdef HASINLINE} inline; {$endif}
    function GrowTT(Needed: integer): boolean;
    procedure MakeDecodeTables(Group, AlphaSize: PtrInt);
    function ReadMappingTable: integer;
    function ReadSelectors(out Groups: integer): integer;
    function ReadHuffmanTables(Groups, Alpha: integer): boolean;
    function DecodeSymbols(Alpha, NSel: integer; var CfTab: TBzip2Freq): integer;
    procedure InverseBwt(NBlock, Orig: integer; var CfTab: TBzip2Freq);
    function ReadBlock: boolean;
    function NextBlock: boolean;
    function DoRead(Dest: PByte; Count: PtrInt): PtrInt;
  public
    /// prepare the decompression of a .bz2 stream, e.g. a TFileStreamEx
    constructor Create(Source: TStream); overload;
    /// prepare the decompression of a .bz2 memory buffer
    // - the buffer should remain available during the instance lifetime
    constructor Create(Source: pointer; SourceLen: PtrInt); overload;
    /// release the used memory
    destructor Destroy; override;
    /// read and decompress some data from the .bz2 source
    // - returns less than Count bytes only at the end of the input, i.e. once
    // the CRCs of the last block and of the stream have been verified
    // - raise EAlgoCompress on any corrupted or truncated input
    function Read(var Buffer; Count: Longint): Longint; override;
  end;


{ ****************** Low-Level libbz2 API Dynamic Binding }

const
  BZ_RUN = 0;
  BZ_FINISH = 2;

  BZ_OK = 0;
  BZ_RUN_OK = 1;
  BZ_FINISH_OK = 3;
  BZ_STREAM_END = 4;
  BZ_OUTBUFF_FULL = -8;

type
  /// the bz_stream structure, as defined in bzlib.h
  TBzStream = record
    next_in: PAnsiChar;
    avail_in: cardinal;
    total_in_lo32: cardinal;
    total_in_hi32: cardinal;
    next_out: PAnsiChar;
    avail_out: cardinal;
    total_out_lo32: cardinal;
    total_out_hi32: cardinal;
    state: pointer;
    bzalloc: pointer;
    bzfree: pointer;
    opaque: pointer;
  end;

  /// direct access to the libbz2 compression API
  // - use the libbz2 global variable, once Bzip2IsAvailable returned true
  // - on Win32, functions are stdcall, as with the official libbz2.dll
  TLibBzip2 = class(TSynLibrary)
  public
    bzlibVersion: function: PAnsiChar;
      {$ifdef OSWINDOWS} stdcall; {$else} cdecl; {$endif}
    bzCompressInit: function(var strm: TBzStream;
      blockSize100k, verbosity, workFactor: integer): integer;
      {$ifdef OSWINDOWS} stdcall; {$else} cdecl; {$endif}
    bzCompress: function(var strm: TBzStream; action: integer): integer;
      {$ifdef OSWINDOWS} stdcall; {$else} cdecl; {$endif}
    bzCompressEnd: function(var strm: TBzStream): integer;
      {$ifdef OSWINDOWS} stdcall; {$else} cdecl; {$endif}
    bzBuffToBuffCompress: function(dest: pointer; var destLen: cardinal;
      source: pointer; sourceLen: cardinal;
      blockSize100k, verbosity, workFactor: integer): integer;
      {$ifdef OSWINDOWS} stdcall; {$else} cdecl; {$endif}
  end;

var
  /// direct access to the libbz2 API, once Bzip2IsAvailable returned true
  libbz2: TLibBzip2;

/// try to load the libbz2 library on first call, and return if it is available
// - the library is searched as libbz2.dll, bz2.dll or libbz2-1.dll on Windows
// (also in the executable folder), and as libbz2.so.1.0, libbz2.so.1 or
// libbz2.so on POSIX (libbz2.dylib on Mac)
function Bzip2IsAvailable: boolean;


{ ****************** BZip2 Compression Stream via libbz2 }

type
  /// a TStream compressing its written data into a .bz2 stream using libbz2
  TBzip2Writer = class(TStreamWithNoSeek)
  protected
    fDest: TStream;
    fInitialized: boolean;
    fStrm: TBzStream;
    fBuf: TBuffer64K;
    procedure Process(Action: integer);
  public
    /// initialize the compression into a .bz2 stream, e.g. a TFileStreamEx
    // - BlockSize100k is 1..9 as with the bzip2 -1..-9 command line options
    // - raise EAlgoCompress if libbz2 is not available
    constructor Create(Dest: TStream; BlockSize100k: integer = 9); reintroduce;
    /// finalize the compression by calling Finish
    destructor Destroy; override;
    /// compress some data into the Dest stream
    function Write(const Buffer; Count: Longint): Longint; override;
    /// flush the pending compressed data and write the end of the .bz2 stream
    // - is called by Destroy, but could be called explicitly before using Dest
    procedure Finish;
  end;


{ ****************** TAlgoBzip2 High-Level Algorithm }

var
  /// implement bzip2 compression as AlgoID = COMPRESS_BZIP2 = 12
  // - decompression is always available, in pure pascal code
  // - compression uses libbz2, or stores data uncompressed (COMPRESS_STORED)
  // if this library is not available
  AlgoBzip2: TAlgoCompress;


implementation


{ ****************** Pure Pascal BZip2 Decompression Stream }

const
  BZIP2_ERROR: array[TBzip2Error] of string[23] = (
    '',
    'truncated input',
    'invalid stream header',
    'invalid block data',
    'CRC mismatch');

  BZ_G_SIZE = 50; // symbols per Huffman table selector

var
  // MSB-first CRC-32 table, as used by bzip2 (polynomial $04c11db7)
  BZ_CRC: array[byte] of cardinal;
  // returned as input after its end, until the decoding stops on fError
  BZ_ZERO: array[0 .. 15] of byte;

procedure InitializeBzCrc;
var
  i, j: PtrInt;
  c: cardinal;
begin
  // delayed initialization of the MSB-first CRC-32 table (not the same as zlib)
  for i := 0 to 255 do
  begin
    c := cardinal(i) shl 24;
    for j := 1 to 8 do
      if c and $80000000 <> 0 then
        c := (c shl 1) xor $04c11db7
      else
        c := c shl 1;
    BZ_CRC[i] := c;
  end;
end;


{ TBzip2Reader }

constructor TBzip2Reader.Create(Source: TStream);
begin
  if BZ_CRC[high(BZ_CRC)] = 0 then
    InitializeBzCrc;
  fSource := Source;
end;

constructor TBzip2Reader.Create(Source: pointer; SourceLen: PtrInt);
begin
  if BZ_CRC[high(BZ_CRC)] = 0 then
    InitializeBzCrc;
  fIn := Source;
  fInEnd := Source;
  if SourceLen > 0 then
    fInEnd := PByte(PAnsiChar(Source) + SourceLen);
end;

destructor TBzip2Reader.Destroy;
begin
  FreeMem(fTT);
  inherited Destroy;
end;

procedure TBzip2Reader.SetError(Error: TBzip2Error);
begin
  if fError = bzeNone then
    fError := Error; // keep the first (e.g. bzeTruncated) error
end;

function TBzip2Reader.ReadInput: boolean;
var
  n: PtrInt;
begin
  result := false;
  if fSource = nil then
    exit;
  if fBuf = '' then
    FastNewRawByteString(fBuf, 64 shl 10); // 64KB internal buffer
  n := fSource.Read(pointer(fBuf)^, length(fBuf));
  if n <= 0 then
    exit;
  fIn := pointer(fBuf);
  fInEnd := PByte(PAnsiChar(fIn) + n);
  result := true;
end;

procedure TBzip2Reader.NeedInput;
begin
  if ReadInput then
    exit;
  // all loops are bounded by the format, so decode zeros until fError is seen
  SetError(bzeTruncated);
  fIn := @BZ_ZERO;
  fInEnd := @BZ_ZERO[high(BZ_ZERO)];
end;

function TBzip2Reader.GetBits(const Count: cardinal): cardinal;
begin
  while fBitsCount < Count do // Count <= 24
  begin
    if fIn = fInEnd then
      NeedInput;
    fBits := (fBits shl 8) or fIn^;
    inc(fIn);
    inc(fBitsCount, 8);
  end;
  dec(fBitsCount, Count);
  result := (fBits shr fBitsCount) and ((cardinal(1) shl Count) - 1);
end;

function TBzip2Reader.GetOneBit: cardinal;
var
  n: cardinal;
begin
  n := fBitsCount;
  if n <> 0 then
  begin
    dec(n);
    fBitsCount := n;
    result := (fBits shr n) and 1;
  end
  else
  begin
    if fIn = fInEnd then
      NeedInput;
    result := fIn^;
    inc(fIn);
    fBits := result;
    fBitsCount := 7;
    result := result shr 7;
  end;
end;

function TBzip2Reader.GrowTT(Needed: integer): boolean;
var
  n: integer;
begin
  result := Needed <= fBlockSize; // the maximum block size of this stream
  if not result then
    exit;
  n := fTTLen * 2;
  if n < 64 shl 10 then
    n := 64 shl 10; // start with 256KB for small content
  if n < Needed then
    n := Needed;
  if n > fBlockSize then
    n := fBlockSize;
  ReallocMem(fTT, n * SizeOf(fTT[0]));
  fTTLen := n;
end;

procedure TBzip2Reader.MakeDecodeTables(Group, AlphaSize: PtrInt);
var
  i, j, pp: PtrInt;
  vec: integer;
  b, minlen, maxlen: byte;
  len: PByteArray;
  limit, base: PIntegerArray;
  perm: PWordArray;
begin
  // same algorithm than BZ2_hbCreateDecodeTables() from libbzip2
  len   := @fLen[Group];
  minlen := 32;
  maxlen := 0;
  for i := 0 to AlphaSize - 1 do
  begin
    b := len[i];
    if b > maxlen then
      maxlen := b;
    if b < minlen then
      minlen := b;
  end;
  fMinLen[Group] := minlen;
  pp := 0;
  perm  := @fPerm[Group];
  for i := minlen to maxlen do
    for j := 0 to AlphaSize - 1 do
      if len[j] = i then
      begin
        perm[pp] := j;
        inc(pp);
      end;
  base  := @fBase[Group];
  FillCharFast(base^, BZ_MAX_CODE_LEN * SizeOf(integer), 0);
  for i := 0 to AlphaSize - 1 do
    inc(base[len[i] + 1]);
  for i := 1 to BZ_MAX_CODE_LEN - 1 do
    inc(base[i], base[i - 1]);
  limit := @fLimit[Group];
  FillCharFast(limit^, BZ_MAX_CODE_LEN * SizeOf(integer), 0);
  vec := 0;
  for i := minlen to maxlen do
  begin
    inc(vec, base[i + 1] - base[i]);
    limit[i] := vec - 1; // signed: -1 means no code of this length
    vec := vec shl 1;
  end;
  for i := minlen + 1 to maxlen do
    base[i] := ((limit[i - 1] + 1) shl 1) - base[i];
end;

function TBzip2Reader.ReadMappingTable: integer;
var
  i, j, v, t, n: PtrInt;
begin
  // the bytes used in this block
  v := GetBits(16);
  n := 0;
  for i := 0 to 15 do
    if v and (32768 shr i) <> 0 then
    begin
      t := GetBits(16);
      for j := 0 to 15 do
        if (t and (32768 shr j)) <> 0 then
        begin
          fSeqToUnseq[n] := i * 16 + j;
          inc(n);
        end;
    end;
  result := n;
end;

function TBzip2Reader.ReadSelectors(out Groups: integer): integer;
var
  i, v, nsel, ngroups: integer;
  uc: byte;
  pos: array[0 .. BZ_N_GROUPS - 1] of byte;
begin
  result := 0;
  // the Huffman table selectors, stored as MTF values
  ngroups := GetBits(3);
  nsel := GetBits(15);
  if (ngroups < 2) or
     (ngroups > BZ_N_GROUPS) or
     (nsel = 0) then
    exit;
  for i := 0 to ngroups - 1 do
    pos[i] := i;
  for i := 0 to nsel - 1 do
  begin
    v := 0;
    while GetOneBit <> 0 do
    begin
      inc(v);
      if v = ngroups then
        exit;
    end;
    uc := pos[v];
    while v <> 0 do
    begin
      pos[v] := pos[v - 1];
      dec(v);
    end;
    pos[0] := uc;
    if i < BZ_MAX_SELECTORS then
      fSelector[i] := uc;
  end;
  if nsel > BZ_MAX_SELECTORS then
    nsel := BZ_MAX_SELECTORS;
  Groups := ngroups;
  result := nsel;
end;

function TBzip2Reader.ReadHuffmanTables(Groups, Alpha: integer): boolean;
var
  t, i: PtrInt;
  zn: integer;
  len: PByteArray;
begin
  result := false;
  // the Huffman tables, stored as delta-encoded code lengths
  for t := 0 to Groups - 1 do
  begin
    len := @fLen[t];
    zn := GetBits(5);
    for i := 0 to alpha - 1 do
    begin
      repeat
        if cardinal(zn - 1) >= 20 then
          exit;
        if GetOneBit = 0 then
          break;
        if GetOneBit = 0 then
          inc(zn)
        else
          dec(zn);
      until false;
      len[i] := zn;
    end;
    MakeDecodeTables(t, alpha);
  end;
  result := true;
end;

function TBzip2Reader.DecodeSymbols(Alpha, NSel: integer;
  var CfTab: TBzip2Freq): integer;
var
  t, v, nblock, ttmax, es, n, groupno, grouppos,
  gminlen, zn, zvec, sym: integer;
  glimit, gbase: PIntegerArray;
  gperm: PWordArray;
  uc: byte;
  tt: PCardinalArray;
  mtf: TByteToByte;
begin
  result := 0;
  // decode the Huffman symbols, then the RLE2 and MTF transforms
  ttmax := fTTLen;
  if ttmax > fBlockSize then
    ttmax := fBlockSize; // from a previous stream with bigger blocks
  tt := fTT;
  FillIncreasingB(@mtf, 0, 255);
  FillCharFast(cftab, SizeOf(cftab), 0);
  nblock := 0;
  es := 0;
  n := 1;
  groupno := -1;
  grouppos := 0;
  gminlen := 0;
  glimit := nil;
  gbase := nil;
  gperm := nil;
  repeat
    if grouppos = 0 then
    begin
      inc(groupno);
      if groupno >= nsel then
        exit;
      grouppos := BZ_G_SIZE;
      t := fSelector[groupno];
      gminlen := fMinLen[t];
      glimit := @fLimit[t];
      gbase := @fBase[t];
      gperm := @fPerm[t];
    end;
    dec(grouppos);
    zn := gminlen;
    zvec := GetBits(zn);
    while zvec > glimit[zn] do
    begin
      inc(zn);
      if zn > 20 then
        exit;
      zvec := (zvec shl 1) or integer(GetOneBit);
    end;
    dec(zvec, gbase[zn]);
    if cardinal(zvec) >= cardinal(alpha) then
      exit;
    sym := gperm[zvec];
    if sym <= 1 then
    begin
      // RUNA/RUNB symbols encode the run length of the first MTF value
      if n >= 2 shl 20 then
        exit;
      inc(es, n shl sym);
      n := n shl 1;
      continue;
    end;
    if es <> 0 then
    begin
      if es > ttmax - nblock then
      begin
        if not GrowTT(nblock + es) then
          exit;
        tt := fTT;
        ttmax := fTTLen;
      end;
      uc := fSeqToUnseq[mtf[0]];
      inc(cftab[uc + 1], es);
      repeat
        tt[nblock] := uc;
        inc(nblock);
        dec(es);
      until es = 0;
      n := 1;
    end;
    if sym = alpha - 1 then
      break; // EOB
    if nblock >= ttmax then
    begin
      if not GrowTT(nblock + 1) then
        exit;
      tt := fTT;
      ttmax := fTTLen;
    end;
    v := sym - 1;
    uc := mtf[v];
    MoveFast(mtf[0], mtf[1], v);
    mtf[0] := uc;
    uc := fSeqToUnseq[uc];
    inc(cftab[uc + 1]);
    tt[nblock] := uc;
    inc(nblock);
  until false;
  result := nblock;
end;

procedure TBzip2Reader.InverseBwt(NBlock, Orig: integer;
  var CfTab: TBzip2Freq);
var
  i, v: PtrInt;
  uc: byte;
  tt: PCardinalArray;
begin
  tt := fTT;
  // inverse Burrows-Wheeler transform: link the bytes in output order
  for i := 1 to 256 do
    inc(cftab[i], cftab[i - 1]);
  for i := 0 to nblock - 1 do
  begin
    uc := tt[i] and $ff;
    v := cftab[uc];
    tt[v] := tt[v] or (cardinal(i) shl 8);
    cftab[uc] := v + 1;
  end;
  fPos := tt[orig] shr 8;
end;

function TBzip2Reader.ReadBlock: boolean;
var
  alpha, ngroups, nsel, nblock, orig: integer;
  cftab: TBzip2Freq;
label
  bad;
begin
  // called just after the $314159265359 block magic - follow libbzip2 1.0.8
  result := false;
  fBlockCrc := GetBits(16) shl 16;
  fBlockCrc := fBlockCrc or GetBits(16);
  if GetOneBit <> 0 then
    goto bad; // randomized block
  orig := GetBits(24);
  alpha := ReadMappingTable;
  if alpha = 0 then
    goto bad;
  inc(alpha, 2); // RUNA RUNB + n - 1 MTF values + EOB
  nsel := ReadSelectors(ngroups);
  if nsel = 0 then
    goto bad;
  if not ReadHuffmanTables(ngroups, alpha) then
    goto bad;
  nblock := DecodeSymbols(alpha, nsel, cftab);
  if orig >= nblock then
    goto bad;
  InverseBwt(nblock, orig, cftab);
  fLeft := nblock;
  fCrc := $ffffffff;
  fRun := 0;
  fInBlock := true;
  result := fError = bzeNone;
  exit;
bad:
  SetError(bzeData);
end;

function TBzip2Reader.NextBlock: boolean;
var
  magic1, magic2, crc: cardinal;
begin
  result := false;
  if fError <> bzeNone then
    exit;
  if fInBlock then
  begin
    fInBlock := false;
    if not fCrc <> fBlockCrc then
    begin
      SetError(bzeCrc);
      exit;
    end;
    fStreamCrc := ((fStreamCrc shl 1) or (fStreamCrc shr 31)) xor fBlockCrc;
  end;
  repeat
    if fBlockSize = 0 then
    begin
      // stream header
      if (fStreams <> 0) and
         (fIn = fInEnd) and
         not ReadInput then
        exit; // no more stream: end of input
      if GetBits(24) <> $425a68 then // 'BZh'
        break;
      magic1 := GetBits(8) - ord('0');
      if (magic1 = 0) or
         (magic1 > 9) then
        break;
      fBlockSize := magic1 * 100000;
      fStreamCrc := 0;
      inc(fStreams);
    end;
    magic1 := GetBits(24);
    magic2 := GetBits(24);
    if (magic1 = $314159) and
       (magic2 = $265359) then
    begin
      result := ReadBlock;
      exit;
    end
    else if (magic1 <> $177245) or
            (magic2 <> $385090) then
      break;
    // end of stream
    crc := GetBits(16) shl 16;
    crc := crc or GetBits(16);
    if crc <> fStreamCrc then
    begin
      SetError(bzeCrc);
      exit;
    end;
    fBitsCount := 0; // each stream is padded to a whole byte
    fBlockSize := 0;
  until false;
  SetError(bzeHeader);
end;

function TBzip2Reader.DoRead(Dest: PByte; Count: PtrInt): PtrInt;
var
  pos, left, run, last, b, crc: cardinal;
  n: PtrInt;
  tt: PCardinalArray;
begin
  result := 0;
  while Count > 0 do
    if fRepeat <> 0 then
    begin
      // RLE1: a byte value after four identical bytes is a repeat count
      n := fRepeat;
      if n > Count then
        n := Count;
      FillCharFast(Dest^, n, fLast);
      inc(Dest, n);
      inc(result, n);
      dec(Count, n);
      dec(fRepeat, n);
      crc := fCrc;
      b := fLast;
      repeat
        crc := (crc shl 8) xor BZ_CRC[(crc shr 24) xor b];
        dec(n);
      until n = 0;
      fCrc := crc;
    end
    else if fLeft = 0 then
    begin
      if not NextBlock then
        break; // end of input, or fError
    end
    else
    begin
      // follow the inverse BWT links, and decode RLE1 runs
      tt := fTT;
      pos := fPos;
      left := fLeft;
      run := fRun;
      last := fLast;
      crc := fCrc;
      repeat
        pos := tt[pos];
        b := pos and $ff;
        pos := pos shr 8;
        dec(left);
        if run = 4 then
        begin
          fRepeat := b;
          run := 0;
          break;
        end;
        if b = last then
          inc(run)
        else
        begin
          last := b;
          run := 1;
        end;
        Dest^ := b;
        inc(Dest);
        crc := (crc shl 8) xor BZ_CRC[(crc shr 24) xor b];
        inc(result);
        dec(Count);
      until (left = 0) or
            (Count = 0);
      fPos := pos;
      fLeft := left;
      fRun := run;
      fLast := last;
      fCrc := crc;
    end;
end;

function TBzip2Reader.Read(var Buffer; Count: Longint): Longint;
begin
  result := DoRead(@Buffer, Count);
  if fError <> bzeNone then
    EAlgoCompress.RaiseUtf8('%.Read: %', [self, BZIP2_ERROR[fError]]);
  inc(fPosition, result);
  fSize := fPosition;
end;


{ ****************** Low-Level libbz2 API Dynamic Binding }

const
  LIBBZ2_ENTRIES: array[0 .. 5] of PAnsiChar = (
    'bzlibVersion',
    'bzCompressInit',
    'bzCompress',
    'bzCompressEnd',
    'bzBuffToBuffCompress',
    nil);

var
  libbz2State: TLibraryState;

procedure LoadLibBzip2;
var
  lib: TLibBzip2;
begin
  lib := TLibBzip2.Create;
  {$ifdef OSWINDOWS}
  lib.TryFromExecutableFolder := true;
  {$endif OSWINDOWS}
  if lib.TryLoadResolve([
    {$ifdef OSWINDOWS}
       'libbz2.dll', 'bz2.dll', 'libbz2-1.dll'
    {$else}
    {$ifdef OSDARWIN}
       'libbz2.dylib', 'libbz2.1.0.dylib'
    {$else}
       'libbz2.so.1.0', 'libbz2.so.1', 'libbz2.so'
    {$endif OSDARWIN}
    {$endif OSWINDOWS}
       ], 'BZ2_', @LIBBZ2_ENTRIES, @@lib.bzlibVersion) then
  begin
    libbz2 := lib;
    libbz2State := lsAvailable;
    exit;
  end;
  lib.Free;
  libbz2State := lsNotAvailable;
end;

function Bzip2IsAvailable: boolean;
begin
  result := LibraryAvailable(libbz2State, LoadLibBzip2);
end;


{ ****************** BZip2 Compression Stream via libbz2 }

{ TBzip2Writer }

constructor TBzip2Writer.Create(Dest: TStream; BlockSize100k: integer);
begin
  inherited Create;
  if not Bzip2IsAvailable then
    EAlgoCompress.RaiseUtf8('%.Create: libbz2 is not available', [self]);
  fDest := Dest;
  if libbz2.bzCompressInit(fStrm, BlockSize100k, 0, 0) <> BZ_OK then
    EAlgoCompress.RaiseUtf8('%.Create(%): BZ2_bzCompressInit failed',
      [self, BlockSize100k]);
  fInitialized := true;
end;

destructor TBzip2Writer.Destroy;
begin
  Finish;
  inherited Destroy;
end;

procedure TBzip2Writer.Process(Action: integer);
var
  res: integer;
begin
  repeat
    fStrm.next_out := @fBuf;
    fStrm.avail_out := SizeOf(fBuf);
    res := libbz2.bzCompress(fStrm, Action);
    if res < 0 then
      EAlgoCompress.RaiseUtf8('%: BZ2_bzCompress error %', [self, res]);
    if fStrm.avail_out <> SizeOf(fBuf) then
      fDest.WriteBuffer(fBuf, SizeOf(fBuf) - fStrm.avail_out);
  until (res = BZ_STREAM_END) or
        ((Action = BZ_RUN) and
         (fStrm.avail_in = 0));
end;

function TBzip2Writer.Write(const Buffer; Count: Longint): Longint;
begin
  result := Count;
  if Count <= 0 then
    exit;
  if not fInitialized then
    EAlgoCompress.RaiseUtf8('%.Write after Finish', [self]);
  fStrm.next_in := @Buffer;
  fStrm.avail_in := Count;
  Process(BZ_RUN);
  inc(fPosition, Count);
  fSize := fPosition;
end;

procedure TBzip2Writer.Finish;
begin
  if not fInitialized then
    exit;
  fInitialized := false;
  try
    fStrm.avail_in := 0;
    Process(BZ_FINISH);
  finally
    libbz2.bzCompressEnd(fStrm);
  end;
end;


{ ****************** TAlgoBzip2 High-Level Algorithm }

type
  TAlgoBzip2 = class(TAlgoCompressWithNoDestLen)
  protected
    function RawProcess(src, dst: pointer; srcLen, dstLen, dstMax: integer;
      process: TAlgoCompressWithNoDestLenProcess): integer; override;
  public
    constructor Create; override;
    function AlgoCompressDestLen(PlainLen: integer): integer; override;
    function AlgoDecompressPartial(Comp: pointer; CompLen: integer;
      Partial: pointer; PartialLen, PartialLenMax: integer): integer; override;
  end;

constructor TAlgoBzip2.Create;
begin
  fAlgoID := COMPRESS_BZIP2; // 12
  fAlgoFileExt := '.synbz2';
  inherited Create;
end;

function TAlgoBzip2.AlgoCompressDestLen(PlainLen: integer): integer;
begin
  result := PlainLen + 5; // + ToVarUInt32() - RawProcess() won't write more
end;

function TAlgoBzip2.RawProcess(src, dst: pointer; srcLen, dstLen,
  dstMax: integer; process: TAlgoCompressWithNoDestLenProcess): integer;
var
  len: cardinal;
  level: integer;
  bz: TBzip2Reader;
  dummy: byte;
begin
  result := 0;
  case process of
    doCompress:
      begin
        result := srcLen; // fallback to COMPRESS_STORED if not available
        len := MinPtrInt(srcLen, dstLen);
        // a block size just above the input size compresses as well as level 9,
        // but faster and with less memory, e.g. 53us instead of 87us for 1.5KB
        level := srcLen div 100000 + 1;
        if level > 9 then
          level := 9;
        if Bzip2IsAvailable and
           (libbz2.bzBuffToBuffCompress(
             dst, len, src, srcLen, level, 0, 0) = BZ_OK) then
          result := len;
      end;
    doUnCompress,
    doUncompressPartial:
      begin
        if (src = nil) or
           (dst = nil) or
           (srcLen <= 0) or
           (dstLen <= 0) or
           ((process = doUncompressPartial) and
            (dstMax < dstLen)) then
          exit;
        bz := TBzip2Reader.Create(src, srcLen);
        try
          if bz.DoRead(dst, dstLen) <> dstLen then
            exit;
          if (process = doUnCompress) and
             (bz.DoRead(@dummy, 1) <> 0) then
            exit; // reached the end with no trailing data
          if bz.fError = bzeNone then
            result := dstLen;
        finally
          bz.Free;
        end;
      end;
  end;
end;

function TAlgoBzip2.AlgoDecompressPartial(Comp: pointer; CompLen: integer;
  Partial: pointer; PartialLen, PartialLenMax: integer): integer;
var
  src, last: PByte;
  n: cardinal;
  process: TAlgoCompressWithNoDestLenProcess;
begin
  result := 0;
  if (Comp = nil) or
     (CompLen <= 0) or
     (Partial = nil) or
     (PartialLen <= 0) or
     (PartialLenMax < PartialLen) then
    exit;
  last := PByte(PAnsiChar(Comp) + CompLen);
  src := FromVarUInt32Safe(PByte(Comp), last, n);
  if (src = nil) or
     (src = last) or
     (n < cardinal(PartialLen)) or
     (n > cardinal(MaxInt)) then
    exit;
  if PartialLenMax > integer(n) then
    PartialLenMax := integer(n);
  if PartialLen = integer(n) then
    process := doUnCompress // enforce CRC and EOF validation
  else
    process := doUncompressPartial;
  result := RawProcess(src, Partial,
    PAnsiChar(last) - PAnsiChar(src),
    PartialLen, PartialLenMax, process);
end;


initialization
  AlgoBzip2 := TAlgoBzip2.Create;

finalization
  libbz2.Free;

end.
