/// Framework Core Zip/Deflate Compression Support
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.core.zip;

{
  *****************************************************************************

   High-Level Zip/Deflate Compression features shared by all framework units
    - TSynZipCompressor/TSynZipDecompressor Stream Classes
    - GZ Read/Write Support
    - .ZIP Archive File Support
    - TAlgoDeflate and TAlgoGZ High-Level Compression Algorithms

  *****************************************************************************
}

interface

{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.datetime,
  mormot.core.buffers, // for TAlgoCompress
  mormot.lib.z;


{ ************ TSynZipCompressor Stream Class }

type
  /// exception type raised by this unit
  ESynZip = class(ESynException);

  /// the format used for storing data
  TSynZipCompressorFormat = (
    szcfRaw,
    szcfZip,
    szcfGZ);

  /// abstract TStream as inherited by TSynZipCompressor/TSynZipDecompressor
  TSynZipStream = class(TStream)
  protected
    fInitialized: boolean;
    fDestStreamOwned: boolean;
    fFormat: TSynZipCompressorFormat;
    fDestStream: TStream;
    Z: TZLib;
    fCrc: cardinal;
    fSizeIn, fSizeOut: Int64;
    {$ifdef FPC}
    function GetPosition: Int64; override;
    {$endif FPC}
    function GetSize: Int64; override;
  public
    /// release associated DestStream if DestStreamOwned was set
    destructor Destroy; override;
    /// this method will raise an error: it's a compression-only stream
    function Read(var Buffer; Count: Longint): Longint; override;
    /// used to return the current position, i.e. the real byte written count
    // - for real seek, this method will raise an error: it's a compression-only stream
    function Seek(Offset: Longint; Origin: Word): Longint; override;
    /// used to return the current position, i.e. the real byte written count
    // - for real seek, this method will raise an error: it's a compression-only stream
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    /// the number of byte read, i.e. the current (un)compressed size
    property SizeIn: Int64
      read fSizeIn;
    /// the number of byte sent to the destination stream, i.e. the current
    // (un)compressed size
    property SizeOut: Int64
      read fSizeOut;
    /// the current crc32 of the read or written data, i.e. the uncompressed CRC
    property Crc: cardinal
      read fCrc;
    /// access to the raw associated destination TStream
    property DestStream: TStream
      read fDestStream;
    /// by default, true for TSynZipCompressor and false for TSynZipDecompressor
    property DestStreamOwned: boolean
      read fDestStreamOwned write fDestStreamOwned;
  end;

  /// a TStream descendant for compressing data into a stream using Zip/Deflate
  // - supports forward only Write() compression
  TSynZipCompressor = class(TSynZipStream)
  public
    /// create a compression stream, writing the compressed data into
    // the specified stream (e.g. a file stream)
    constructor Create(outStream: TStream; CompressionLevel: integer;
      Format: TSynZipCompressorFormat = szcfRaw); reintroduce; overload;
    /// create a compression stream, writing the compressed data into
    // the specified file name
    constructor Create(const outFile: TFileName; CompressionLevel: integer;
      Format: TSynZipCompressorFormat = szcfRaw); reintroduce; overload;
    /// release memory and write the .gz ending packet if needed
    destructor Destroy; override;
    /// update the global CRC and compress some data
    function Write(const Buffer; Count: Longint): Longint; override;
    /// write all pending compressed data into outStream
    procedure Flush;
  end;

  /// a TStream descendant for uncompressing data into a stream using Zip/Deflate
  // - supports forward only Write() decompression
  TSynZipDecompressor = class(TSynZipStream)
  protected
    fMaxSize: QWord;
  public
    /// create a decompression stream, writing the uncompressed data into
    // the specified stream (e.g. a file stream)
    // - only supported formats are szcfRaw and szcfZip (not szcfGZ)
    constructor Create(outStream: TStream;
      Format: TSynZipCompressorFormat = szcfRaw; MaxSize: QWord = 0);
    /// release memory
    destructor Destroy; override;
    /// decompress some data and update the global CRC
    function Write(const Buffer; Count: Longint): Longint; override;
    /// write all pending uncompressed data into outStream
    procedure Flush;
  end;

{ ************  GZ Read/Write Support }

type
  /// simple wrapper class to decompress a .gz file into memory or stream/file
  {$ifdef USERECORDWITHMETHODS}
  TGZRead = record
  {$else}
  TGZRead = object
  {$endif USERECORDWITHMETHODS}
  private
    comp, zsdest: pointer;
    zscrc: cardinal;
    zssize, zscode: integer;
    z: TZLib;
  public
    complen: PtrInt;
    uncomplen32: cardinal; // modulo 2^32 by gzip design
    crc32: cardinal;
    unixmodtime: cardinal;
    fname, fcomment, extra: PAnsiChar;
    /// read and validate the .gz header
    // - on success, return true and fill complen/uncomplen32/crc32c properties
    function Init(gz: PAnsiChar; gzLen: PtrInt; noHCRCcheck: boolean = false): boolean;
    /// uncompress the .gz content into a memory buffer
    // - warning: output could be truncated to uncomplen32 32-bit overflow
    function ToMem(E: ExceptionClass = nil): RawByteString;
    /// uncompress the .gz content into a memory buffer
    // - warning: dest should be at least uncomplen32 in size (works only if
    // was not truncated to 2^32)
    function ToBuffer(dest: PAnsiChar; maxDest: PtrInt = 0;
      noCRCcheck: boolean = false): boolean;
    /// uncompress the .gz content into a stream
    function ToStream(stream: TStream; tempBufSize: integer = 0): boolean;
    /// uncompress the .gz content into a file
    function ToFile(const filename: TFileName; tempBufSize: integer = 0): boolean;
    /// allow low level iterative decompression using an internal TZLib structure
    function ZStreamStart(dest: pointer; destsize: integer): boolean;
    /// return true if ZStreamStart() has been successfully called
    function ZStreamStarted: boolean;
      {$ifdef HASINLINE}inline;{$endif}
    /// will uncompress into dest/destsize buffer as supplied to ZStreamStart
    // - return the number of bytes uncompressed (<=destsize)
    // - return 0 if the input stream is finished
    function ZStreamNext: integer;
    /// any successful call to ZStreamStart should always run ZStreamDone
    // - return true if the crc and the uncompressed size are ok
    function ZStreamDone: boolean;
  end;


/// uncompress a .gz file content
// - return '' if the .gz content is invalid (e.g. bad crc)
function GZRead(gz: PAnsiChar; gzLen: integer): RawByteString; overload;

/// uncompress a .gz file by name
// - return '' if the file content is invalid (e.g. bad crc)
function GZRead(const gzfile: TFileName): RawByteString; overload;

/// compress a memory buffer into a .gz file content
function GZWrite(buf: pointer; len, level: PtrInt): RawByteString; overload;

/// guess the maximum possible size of a .gz file output content
function GZWriteLen(PlainLen: integer): integer;

/// compress a memory buffer into a .gz file buffer content
// - dest should contain at least GZWriteLen(len) bytes
function GZWrite(buf, dest: pointer; len, level: PtrInt): PtrInt; overload;

/// compress a file content into a new .gz file
// - will use libdeflate if possible, then TSynZipCompressor for minimal memory
// use during (huge) file compression
function GZFile(const orig, destgz: TFileName;
  CompressionLevel: integer = Z_USUAL_COMPRESSION;
  copydate: boolean = false): boolean; overload;

/// compress a memory buffer into a new .gz file
// - will use libdeflate if possible, then TSynZipCompressor for minimal memory
// use during (huge) file compression
function GZFile(buf: pointer; len: PtrInt; const destgz: TFileName;
  CompressionLevel: integer = Z_USUAL_COMPRESSION): boolean; overload;

{$ifdef LIBDEFLATESTATIC}
var
  // libdeflate + AVX is much faster than zlib, but its API expects only buffers
  // - files or buffers up to 64MB (on 32-bit OS) or 128MB (on 64-bit OS) will
  // call libdeflate and a temporary memory buffer
  // - at startup, on a PC with more than 4/8GB of RAM, allow up to 256/512MB
  LIBDEFLATE_MAXSIZE: Int64 = {$ifdef CPU32} 64 {$else} 128 {$endif} shl 20;
{$endif LIBDEFLATESTATIC}


{ ************  .ZIP Archive File Support }

{$A-} // all internal record/object data structures are packed from now on

type
  PFileInfo = ^TFileInfo;

  /// generic file information structure, as used in .zip file format
  // - used in any header, contains info about following block
  {$ifdef USERECORDWITHMETHODS}
  TFileInfo = record
  {$else}
  TFileInfo = object
  {$endif USERECORDWITHMETHODS}
  public
    /// ZIP_VERSION[] is either 20 for regular .zip or 45 for zip64/4.5
    // - use ToByte() for the format version - high 8-bit may identify the OS
    neededVersion: word;
    /// 0
    flags: word;
    /// 0=Z_STORED 8=Z_DEFLATED 12=BZ2 14=LZMA
    zzipMethod: word;
    /// time in DOS 32-bit encoding
    zlastMod: integer;
    /// crc32 checksum of uncompressed data
    zcrc32: cardinal;
    /// 32-bit size of compressed data - may equal ZIP32_MAXSIZE on zip64
    zzipSize: cardinal;
    /// 32-bit size of uncompressed data - may equal ZIP32_MAXSIZE on zip64
    zfullSize: cardinal;
    /// length(name) as appended just after this block
    nameLen: word;
    /// length(extra) - e.g. SizeOf(TFileInfoExtra64)
    extraLen: word;
    /// guess/comparison of the content of two TFileInfo - check zcrc32 + sizes
    function SameAs(aInfo: PFileInfo): boolean;
    /// set the the UTF-Language encoding flag (EFS)
    procedure SetUtf8FileNameFlag;
      {$ifdef HASINLINEFPC}inline;{$endif}
    /// remove the the UTF-Language encoding flag (EFS)
    procedure UnSetUtf8FileNameFlag;
      {$ifdef HASINLINEFPC}inline;{$endif}
    /// check if flags contains the UTF-Language encoding flag (EFS)
    function GetUtf8FileNameFlag: boolean;
      {$ifdef HASINLINEFPC}inline;{$endif}
    /// used by mORMot 1 with method=Z_STORED, to store our TAlgoCompress.AlgoID
    // - set 0..15 from flags bits 7..10 (marked as unused in PKware appnote)
    procedure SetAlgoID(Algorithm: integer);
    /// used by mORMot 1 with method=Z_STORED, to store our TAlgoCompress.AlgoID
    // - return 0..15 from flags bits 7..10 (marked as unused in PKware appnote)
    function GetAlgoID: integer;
      {$ifdef HASINLINE}inline;{$endif}
    /// check if neededVersion was created from ZIP_VERSION[{zip64=}true]
    function IsZip64: boolean;
      {$ifdef HASINLINE}inline;{$endif}
  end;

  /// extra file information structure header
  TFileInfoExtra = record
    /// contains the ID of the block, e.g. ZIP64_EXTRA_ID or UNICODEPATH_EXTRA_ID
    id: word;
    /// block size in bytes
    size: word;
  end;
  PFileInfoExtra = ^TFileInfoExtra;

  /// extra file information structure, as used in zip64 file format
  // - warning: some fields may be missing on disk - here only if ZIP32_MAXSIZE
  TFileInfoExtra64 = record
    /// contains ZIP64_EXTRA_ID = 0x0001
    zip64id: word;
    /// = 16 (2*QWord) after local info, = 24 including offset in directory
    size: word;
    /// 64-bit size of uncompressed data
    zfullSize: QWord;
    /// 64-bit size of compressed data
    zzipSize: QWord;
    /// 64-bit offset of the data
    // - not stored after local info, but only after trailing TFileHeader
    offset: QWord;
  end;
  PFileInfoExtra64 = ^TFileInfoExtra64;

  /// extra file information structure, storing UTF-8 path name
  // - as generated e.g. by the build-in zip on latest Windows 10 Home
  // - see 'Unicode Path Extra Field' in PKware appnote
  TFileInfoExtraName = record
    /// contains UNICODEPATH_EXTRA_ID = $7075
    id: word;
    /// block size
    size: word;
    /// version of this extra field, currently 1
    version: byte;
    /// File Name Field CRC32 Checksum
    nameCrc32: cardinal;
    /// UTF-8 version of the entry File Name of size bytes length
    utf8Name: AnsiChar;
  end;
  PFileInfoExtraName = ^TFileInfoExtraName;

  /// WinZip AES extra field ($9901), AE-1/2 or AE-3 AES-256-GCM
  // - see https://www.winzip.com/en/support/aes-encryption
  // - AE-3's extra field is 2 bytes longer (13 bytes) than AE-1/2 (11 bytes)
  TFileInfoExtraAes = record
    /// contains AES_EXTRA_ID = $9901
    id: word;
    /// 7 bytes for AE-1/2, 9 for AE-3
    size: word;
    /// 1=AE-1 (crc32), 2=AE-2 (no crc32), 3=AE-3 (AES-256-GCM)
    version: word;
    /// 'AE' as vendor ID
    vendor: word;
    /// 1 = AES-128, 2 = AES-192, 3 = AES-256
    strength: byte;
    /// the actual compression method, e.g. Z_STORED or Z_DEFLATED
    method: word;
    /// AE-3 only: PBKDF2 iteration count in units of 10,000 (60 = 600,000)
    // - won't read this field when size = 7 (AE-1 or AE-2)
    iterations: word;
  end;
  PFileInfoExtraAes = ^TFileInfoExtraAes;

  /// information returned by RetrieveFileInfo()
  TFileInfoFull = record
    /// standard zip file information, as written on disk
    // - use f64 field values for actual 64-bit zzipSize/zfullSize/offset
    f32: TFileInfo;
    /// 64-bit file zzipSize/zfullSize/offset information
    // - contains f32 values or parsed zip64 extension if f32.IsZip64 is true
    f64: TFileInfoExtra64;
    /// actual size of the stored local file header
    localsize: PtrInt;
  end;

  /// directory file information structure, as used in .zip file format
  // - used at the end of the zip file to recap all entries
  {$ifdef USERECORDWITHMETHODS}
  TFileHeader = record
  {$else}
  TFileHeader = object
  {$endif USERECORDWITHMETHODS}
  public
    /// $02014b50 PK#1#2 = ENTRY_SIGNATURE_INC - 1
    signature: cardinal;
    /// ZIP_VERSION[] is either 20 for regular .zip or 45 for zip64/4.5
    madeBy: word;
    /// file information - copied from the TLocalFileHeader before each data
    fileInfo: TFileInfo;
    /// 0
    commentLen: word;
    /// 0
    firstDiskNo: word;
    /// 0 = binary; 1 = text
    intFileAttr: word;
    /// system-depending file attributes, typically $A0 on MSDOS
    extFileAttr: cardinal;
    /// 32-bit offset to @TLocalFileHeader
    localHeadOff: cardinal;
    /// check if extFileAttr contains the folder flag (bit 4)
    // - not to be used in practice, since it is system-dependent: checking
    // for trailing / \ character seems the way to go
    function IsDosFolder: boolean;
      {$ifdef HASINLINE}inline;{$endif}
    /// initialize the signature/madeby/fileinfo field information
    procedure SetVersion(NeedZip64: boolean);
    /// search for a file info extension up to extraLen bytes
    function LocateExtra(aID: word): pointer;
  end;
  PFileHeader = ^TFileHeader;

  /// internal file information structure, as used in .zip file format
  // - used locally inside the file stream, followed by the name and the data
  {$ifdef USERECORDWITHMETHODS}
  TLocalFileHeader = record
  {$else}
  TLocalFileHeader = object
  {$endif USERECORDWITHMETHODS}
  public
    /// $04034b50 PK#3#4 = FIRSTHEADER_SIGNATURE_INC - 1
    signature: cardinal;
    /// information about the following file
    fileInfo: TFileInfo;
    /// returns the stored header size
    // - i.e. SizeOf(self) + fileInfo.extraLen + fileInfo.nameLen bytes
    function Size: PtrInt;
      {$ifdef HASINLINE} inline; {$endif}
    /// point to the data part of this PLocalFileHeader
    // - jump over fileInfo.extraLen + fileInfo.nameLen bytes
    function Data: PAnsiChar;
    /// fill the local file header from Source input stream
    procedure Load(Source: TStream; LocalOffset: Int64);
    /// move Source position to the data part of this file content
    // - jump over fileInfo.extraLen + fileInfo.nameLen bytes
    procedure LoadAndDataSeek(Source: TStream; LocalOffset: Int64);
  end;
  PLocalFileHeader = ^TLocalFileHeader;

  /// last header structure, as used in .zip file format
  // - those 22 bytes end the file and are used to find the TFileHeader entries
  // - in practice, this is the minimal size of a valid but void .zip file
  TLastHeader = record
    /// $06054b50 PK#5#6 = LASTHEADER_SIGNATURE_INC
    signature: cardinal;
    /// 0
    thisDisk: word;
    /// 0
    headerDisk: word;
    /// 1 - may equal ZIP32_MAXFILE on zip64
    thisFiles: word;
    /// 1 - may equal ZIP32_MAXFILE on zip64
    totalFiles: word;
    /// SizeOf(TFileHeaders + names)
    headerSize: cardinal;
    /// 32-bit offset to the central directory, i.e. the first TFileHeader
    headerOffset: cardinal;
    /// 0
    commentLen: word;
  end;
  PLastHeader = ^TLastHeader;

  /// last header structure, as used in zip64 file format
  // - this header ends the file and is used to find the TFileHeader entries
  TLastHeader64 = record
    /// $06064b50 PK#6#6 = LASTHEADER64_SIGNATURE_INC - 1
    signature: cardinal;
    /// length in bytes of this header
    recordsize: QWord;
    /// ZIP_VERSION[true] i.e. 45 for zip64/4.5
    madeBy: word;
    /// ZIP_VERSION[true] i.e. 45 for zip64/4.5
    neededVersion: word;
    /// 0
    thisDisk: cardinal;
    /// 0
    headerDisk: cardinal;
    /// 1
    thisFiles: QWord;
    /// 1
    totalFiles: QWord;
    /// SizeOf(TFileHeaders + names)
    headerSize: QWord;
    /// 64-bit offset to the central directory, i.e. the first TFileHeader
    headerOffset: Qword;
  end;
  PLastHeader64 = ^TLastHeader64;

  /// locator structure, as used in zip64 file format
  // - this header ends the file and is used to find the TLastHeader64 position
  TLocator64 = record
    /// $07064b50 PK#6#7 = LASTHEADERLOCATOR64_SIGNATURE_INC - 1
    signature: cardinal;
    /// 0
    thisDisk: cardinal;
    /// 64-bit offset to the TLastHeader64
    headerOffset: QWord;
    /// 1
    totalDisks: cardinal;
  end;
  PLocator64 = ^TLocator64;

{$A+}

type
  /// used internally by TZipRead to store the zip entries
  {$ifdef USERECORDWITHMETHODS}
  TZipReadEntry = record
  {$else}
  TZipReadEntry = object
  {$endif USERECORDWITHMETHODS}
  public
    /// the information of this file, as stored at the end of the .zip archive
    // - may differ from local^ content, depending of the zipper tool used
    dir: PFileHeader;
    /// the zip64 information of this file, as stored just after dir
    // - may be nil for regular zip 2.0 entry
    // - warning: some fields may be missing - match ZIP32_MAXSIZE marked fields
    dir64: PFileInfoExtra64;
    /// points to the local file header in the .zip archive, stored in memory
    // - local^.data points to the stored/deflated data
    // - may be nil if the file size is bigger than TZipRead.Create WorkingMem
    local: PLocalFileHeader;
    /// name of the file inside the .zip archive
    // - converted from DOS/OEM or UTF-8 into generic (Unicode) string
    zipName: TFileName;
    /// decoded file information, zip64-ready
    fileinfo: TFileInfoExtra64;
    /// name of the file inside the .zip archive
    // - not ASCIIZ: length = dir^.fileInfo.nameLen
    storedName: PAnsiChar;
    /// points to the next local file header in the archive, stored in memory
    // - may be a folder, which do not appear with regular Entry[]
    // - only used for FLAG_DATADESCRIPTOR files (MacOS)
    nextlocal: PLocalFileHeader;
    /// offset to the next local file header in the .zip archive
    // - only used for FLAG_DATADESCRIPTOR files (MacOS)
    nextlocaloffs: QWord;
    /// the WinZip AES information of this file, as stored just after dir
    // - nil if this file is not AES encrypted
    aes: PFileInfoExtraAes;
    /// false if no crc32 is stored for this entry, i.e. for WinZip AE-2
    function HasCrc: boolean;
      {$ifdef HASINLINE} inline; {$endif}
  end;
  PZipReadEntry = ^TZipReadEntry;
  TZipReadEntryDynArray = array of TZipReadEntry;

const
  // from PKware appnote, Bit 3: sizes and crc are 0 and a data descriptor
  // follows the compressed data - generated by some tools, mainly MacOS itself
  FLAG_DATADESCRIPTOR = 1 shl 3;

type
  /// abstract encryption algorithm of .zip entries, as used by TZipWrite/TZipRead
  // - never instantiate this abstract class
  // - traditional PKWARE encryption (ZipCrypto) and WinZip AES encryptions
  // (AE-1, AE-2 and even latest AE-3 with AES-GCM) are implemented in the
  // mormot.crypt.zip unit, and registered into global ZipCryptClass[] variable
  TZipCrypt = class
  protected
    fHeaderLen, fTrailerLen, fAesStrength: byte;
    fAesIterations: cardinal;
  public
    /// initialize this encryption instance
    // - AesStrength is 0 for ZipCrypto, or 1/2/3 for AES-128/AES-192/AES-256,
    // or 4 as an internal discriminator for AE-3 AES-256-GCM
    constructor Create(AesStrength: integer); virtual;
    /// initialize the encryption of a new entry
    // - fill HeaderLen bytes into Header, to be written before the data
    procedure EncryptInit(const Password: RawByteString; Crc: cardinal;
      Header: PByteArray); virtual; abstract;
    /// in-place encryption of some entry data
    procedure Encrypt(Data: PByteArray; Len: PtrInt); virtual; abstract;
    /// fill TrailerLen bytes into Trailer, to be written after the data
    // - this default implementation does nothing
    procedure EncryptDone(Trailer: PByteArray); virtual;
    /// initialize the decryption of an entry from its HeaderLen stored bytes
    // - returns false if Password is incorrect
    function DecryptInit(const Password: RawByteString; const Info: TFileInfo;
      Header: PByteArray): boolean; virtual; abstract;
    /// restart decryption after an authenticated first pass
    // - defaults to DecryptInit() for algorithms without a fast reset
    function DecryptReset(const Password: RawByteString; const Info: TFileInfo;
      Header: PByteArray): boolean; virtual;
    /// in-place decryption of some entry data
    procedure Decrypt(Data: PByteArray; Len: PtrInt;
      AuthOnly: boolean = false); virtual; abstract;
    /// validate the TrailerLen bytes stored after the entry data
    // - this default implementation returns true
    function DecryptDone(Trailer: PByteArray): boolean; virtual;
    /// number of bytes stored before the encrypted data
    property HeaderLen: byte
      read fHeaderLen;
    /// number of bytes stored after the encrypted data
    property TrailerLen: byte
      read fTrailerLen;
    /// 0 for ZipCrypto, 1/2/3 for AES-128/AES-192/AES-256, or 4 for AE-3
    property AesStrength: byte
      read fAesStrength;
    /// AE-3 PBKDF2 work factor, set from the zip entry's validated extra field
    property AesIterations: cardinal
      read fAesIterations write fAesIterations;
  end;

  /// meta-class of the .zip encryption algorithms
  TZipCryptClass = class of TZipCrypt;

  /// the encryption algorithms available in TZipWrite.Encryption
  // - zeAes256 is the WinZip AE-2 format, supported e.g. by 7-Zip, WinZip,
  // WinRAR or libarchive/bsdtar - this is the default and secure algorithm
  // - zeZipCrypto is the only one supported by the Windows Explorer, but is weak
  // - zeAes256Gcm is WinZip's 2026 AE-3 format, not understood by old unzip
  // - all those algorithms require the mormot.crypt.zip unit to be used
  TZipEncryption = (
    zeAes256,
    zeZipCrypto,
    zeAes256Gcm);

var
  /// the encryption classes, as registered by the mormot.crypt.zip unit
  // - nil unless mormot.crypt.zip is part of the project
  ZipCryptClass: array[TZipEncryption] of TZipCryptClass;

type
  TZipAbstract = class
  protected
    fCount: integer;
    fZipNamePathDelim, fZipNamePathDelimReversed: AnsiChar;
    fZipNamePathDelimString, fZipNamePathDelimReversedString: string;
    fFileName: TFileName;
    fInfo: TProgressInfo;
    fPassword: RawByteString;
    fCrypt: TZipCrypt;
    function GetCrypt(AesStrength: integer): TZipCrypt;
    procedure InfoStart(ExpectedSize: Int64; const Action, Name: TFileName);
    procedure SetZipNamePathDelim(Value: AnsiChar);
    function NormalizeZipName(const aZipName: TFileName): TFileName;
    procedure NormalizeIntZipName(var intName: RawByteString);
  public
    /// initialize this class
    constructor Create;
    /// finalize this instance
    destructor Destroy; override;
    /// the number of files inside a .zip archive
    // - never trust the Entry[] array, which length is used as growing
    // capacity so is likely to be bigger than the actual Count
    property Count: integer
      read fCount;
    /// how sub folders names are handled in the ZIP
    // - by default, is '/' to follow 4.4.17 of reference PKware appnote
    // - you can force '\' if you want backward compatibility
    property ZipNamePathDelim: AnsiChar
      read fZipNamePathDelim write SetZipNamePathDelim;
    /// TSynLog.DoLog can be assigned for low-level Zip/Unzip progression logging
    property OnLog: TSynLogProc
      read fInfo.OnLog write fInfo.OnLog;
    /// optional TOnInfoProgress callback triggered during Zip/Unzip
    // - at least at process startup and finish, and following ReportDelay ms
    // for the methods supporting it, i.e. if streams are used, not libdeflate
    property OnProgress: TOnInfoProgress
      read fInfo.OnProgress write fInfo.OnProgress;
    /// number of milliseconds between each OnLog/OnProgress notification
    // - default is 200 ms
    property ReportDelay: Int64
      read fInfo.ReportDelay write fInfo.ReportDelay;
    /// optional password to encrypt or decrypt the entries
    // - TZipWrite will encrypt all following AddDeflated/AddStored files
    // using the TZipWrite.Encryption algorithm
    // - TZipRead will use it to decrypt any ZipCrypto or WinZip AES entry -
    // AES requires the mormot.crypt.zip unit to be included in the project
    // - ZipCrypto is the only encryption natively supported by the Windows
    // Explorer, and also by 7-Zip, WinZip, WinRAR, Info-ZIP unzip or the macOS
    // Finder - but it is a weak legacy algorithm, vulnerable to known plaintext
    // attacks: consider zeAes256 if security matters more than compatibility
    // - the password is used as raw bytes: stick to ASCII-7 characters to
    // ensure interoperability, since each tool may use a diverse code page
    property Password: RawByteString
      read fPassword write fPassword;
  end;

  /// read-only access to a .zip archive file
  // - can open directly a specified .zip file - only trailing WorkingMem bytes
  // are read in the memory, and should contain at least the Central Directory
  // - can open a .zip archive file content from a resource (embedded in the executable)
  // - can open a .zip archive file content from memory
  TZipRead = class(TZipAbstract)
  private
    fEntry: TZipReadEntryDynArray;
    fSource: TStream; // if .zip is a file bigger than 1MB
    fSourceOffset: QWord; // where the .zip start in fSource (if appended)
    fSourceBuffer: RawByteString; // last 1MB of fSource (central dir)
    fCentralDirectoryOffset, fCentralDirectoryTotalFiles: Int64;
    fCentralDirectory: PFileHeader;
    fResource: TExecutableResource;
    procedure LocateCentralDirectory(BufZip: PByteArray; Size: PtrInt;
      Offset: Int64);
    function UnZipStream(aIndex: integer; const aInfo: TFileInfoFull;
      aDest: TStream; AuthenticateFirst: boolean = true): boolean;
    // return the actual compression method, and the TZipCrypt if encrypted
    function CryptPrepare(e: PZipReadEntry; const info: TFileInfoFull;
      out method: integer): TZipCrypt;
    // validate the encryption header of an encrypted entry
    procedure CryptHeader(c: TZipCrypt; e: PZipReadEntry;
      const info: TFileInfoFull; head: PByteArray;
      Reset: boolean = false);
    // load and decrypt an entry into tmp from memory or fSource
    // - returns the plain data, or nil on authentication failure
    function CryptLoad(c: TZipCrypt; e: PZipReadEntry;
      const info: TFileInfoFull; out tmp: RawByteString): pointer;
    // verifies the ciphertext before UnZipStream writes plaintext
    function CryptAuthenticate(c: TZipCrypt; e: PZipReadEntry;
      const info: TFileInfoFull): boolean;
  public
    /// open a .zip archive file as Read Only
    // - if the .zip content has been appended to the file, search for its
    // first local zip header at ZipStartOffset
    constructor Create(const aFileName: TFileName; ZipStartOffset: QWord = 0;
      Size: QWord = 0; WorkingMem: QWord = 1 shl 20); overload;
    /// open a .zip archive file from its File Handle
    constructor Create(aFile: THandle; ZipStartOffset: QWord = 0;
      Size: QWord = 0; WorkingMem: QWord = 1 shl 20;
      DontReleaseHandle: boolean = false); overload;
    /// open a .zip archive file directly from a resource
    constructor Create(Instance: TLibHandle; const ResName: string;
      ResType: PChar); overload;
    /// open a .zip archive file directly from memory
    // - supplied BufZip[0 .. Size - 1] buffer contain at least the zip central
    // directory, and should remain until Destroy
    // - main initalization process, called by overloaded Create() constructors
    // - Offset refers to the position of BufZip[] in respect to the .zip start
    constructor Create(BufZip: PByteArray; Size: PtrInt; Offset: Int64 = 0); overload;
    /// release associated memory
    destructor Destroy; override;

    /// get the index of a file inside the .zip archive
    function NameToIndex(const aName: TFileName): integer;
    /// uncompress a file stored inside the .zip archive into memory
    // - will refuse to uncompress more than aMaxSize - i.e. 256 MB of content
    function UnZip(aIndex: integer; aMaxSize: Int64 = 256 shl 20): RawByteString; overload;
    /// uncompress a file stored inside the .zip archive into a stream
    function UnZip(aIndex: integer; aDest: TStream): boolean; overload;
    /// uncompress a file stored inside the .zip archive into a destination directory
    function UnZip(aIndex: integer; const DestDir: TFileName;
      DestDirIsFileName: boolean = false): boolean; overload;
    /// uncompress a file stored inside the .zip archive into memory
    function UnZip(const aName: TFileName): RawByteString; overload;
    /// uncompress a file stored inside the .zip archive into a destination directory
    function UnZip(const aName, DestDir: TFileName;
      DestDirIsFileName: boolean = false): boolean; overload;
    /// uncompress all files stored inside the .zip archive into the supplied
    // destination directory
    // - returns -1 on success, or the index in Entry[] of the failing file
    function UnZipAll(DestDir: TFileName): integer;
    /// uncompress and check the crc of all files of this .zip archive
    function TestAll: boolean;
    /// retrieve information about a file
    // - in some cases (e.g. for a .zip created by latest Java JRE),
    // Info.local^.zzipSize/zfullSize/zcrc32 may equal 0: this method is able
    // to retrieve the information either from the ending "central directory",
    // or by searching the "data descriptor" block
    // - returns TRUE if the Index is correct and the info was retrieved
    // - returns FALSE if the information was not successfully retrieved
    function RetrieveFileInfo(Index: integer; out Info: TFileInfoFull): boolean;
    /// retrieve low-level local information about a file
    // - to be used only for test purposes to validate the low-level zip format
    function RetrieveLocalFileHeader(Index: integer;
      out Header: TLocalFileHeader): boolean;

    /// the files inside the .zip archive
    // - use the Count property to find out how many files are stored
    property Entry: TZipReadEntryDynArray
      read fEntry;
  end;

  /// used internally by TZipWrite to store the zip entries
  TZipWriteEntry = record
    /// the file name, as stored in the .zip internal directory
    // - may be Ansi or UTF-8 if zweUtf8name flag is set
    intName: RawByteString;
    /// low-level zip header
    h32: TFileHeader;
    /// low-level zip64 extra header
    h64: TFileInfoExtra64;
    /// low-level WinZip AES extra header
    aes: TFileInfoExtraAes;
    /// convenient internal content description
    flags: set of (zweZip64, zweUtf8Name, zweAes);
  end;
  PZipWriteEntry = ^TZipWriteEntry;
  TZipWriteEntryDynArray = array of TZipWriteEntry;

  /// callback used by TZipWrite.AddFolder() to customize the file creation
  // - return false to ignore this file, true to add this file
  // - you can customize the CompressLevel (-1 = Z_STORED) and ZipFolder/ZipName
  TOnZipWriteAdd = function(const FolderName, FileName: TFileName;
    var CompressLevel: integer;
    var ZipFolder, ZipName: TFileName): boolean of object;

  /// callback used by TZipWrite.CreateFrom() to delete some files in the .zip
  // - return false to ignore this file, true to keep this file
  // - note that Entry.ZipName internal path delimiters are normalized to '/'
  // by default
  TOnZipWriteCreateFrom = function(
    const Entry: TZipReadEntry): boolean of object;

  /// the current step of TOnZipWrite
  // - zwsReadFile is triggerred during CreateFrom(TZipRead)
  // - zwsWriteMem/zwsWriteFile is set during AddDeflated/AddStored process
  TOnZipWriteStep = (
    zwsReadFile,
    zwsWriteMem,
    zwsWriteFile);

  /// write-only access for creating a .zip archive
  // - update can be done manualy by using CreateFrom()
  TZipWrite = class(TZipAbstract)
  protected
    fDest: TStream;
    fEntry: TZipWriteEntryDynArray;
    fAppendOffset: QWord;
    fNeedZip64: boolean;
    fDestOwned: boolean;
    fForceZip64: boolean;
    fOnCreateFromFilesIgnore: TFileNameDynArray;
    fOnProgressStep: TOnZipWriteStep;
    fEncryption: TZipEncryption;
    fAe3Iterations: cardinal; // 0 = the secure 600k-iteration default
    fCryptWriter: TStream;
    procedure SetEncryption(Value: TZipEncryption);
    procedure SetAe3Iterations(Value: cardinal);
    function OnCreateFrom(const Entry: TZipReadEntry): boolean;
    // returns @Entry[Count], allocating if necessary
    function NextEntry: PZipWriteEntry;
    function NewEntry(method, crc32, fileage: cardinal): PZipWriteEntry;
    // set offset, and write TFileInfo+TFileInfoExtra64 for LastEntry^
    function WriteHeader(const zipName: TFileName): PtrInt;
    function WriteRawHeader: PtrInt;
    // WriteHeader() and return the stream to write the Entry[Count] data to
    // - i.e. fDest, or fCryptWriter after the encryption header if Password<>''
    function WriteHeaderDest(const zipName: TFileName; Crc: cardinal): TStream;
    // write the encryption trailer (if any) after the data written to Dest
    procedure WriteTrailer(Dest: TStream);
    /// write trailer and close destination file, then release associated memory
    procedure FinalFlush;
  public
    /// initialize the .zip archive
    // - a new .zip file content is prepared
    constructor Create(const aDestFileName: TFileName); overload;
    /// initialize the .zip archive
    // - a new .zip file content is prepared
    constructor Create(aDest: TStream); overload;
    /// initialize the .zip archive from a file handle
    // - a new .zip file content is prepared
    constructor Create(aDest: THandle; const aDestFileName: TFileName = ''); overload;
    /// initialize the .zip archive to be appended to an existing TStream
    // - the .zip content will be appended at aDest current position
    constructor CreateAppend(aDest: TStream; const aDestFileName: TFileName = '');
    /// open an existing .zip archive, ready to add some new files
    // - if the OnAdd callback returns false, the file won't be added to
    // Entry[]/Count list and the .zip content will be moved accordingly
    // - Dest stream is positioned next after the existing data (possibly
    // ignoring OnAdd files), ready to call AddDeflated/AddStored
    constructor CreateFrom(const aFileName: TFileName;
      WorkingMem: QWord = 1 shl 20; const OnAdd: TOnZipWriteCreateFrom = nil;
      const OnInfoProgress: TOnInfoProgress = nil);
    /// open an existing .zip archive, ready to add some new files
    // - overloaded constructor converting a file list into a corresponding
    // TOnZipWriteCreateFrom callback for case-insensitive file exclusion
    // - this is a convenient way of updating a .zip in-place: e.g. to replace a
    // file, supply it to the IgnoreZipFiles array, then call AddDeflate
    constructor CreateFromIgnore(const aFileName: TFileName;
      const IgnoreZipFiles: array of TFileName; WorkingMem: QWord = 1 shl 20;
      const OnInfoProgress: TOnInfoProgress = nil);
    /// flush pending content, then release associated memory
    destructor Destroy; override;
    /// compress (using the deflate method) a memory buffer, and add it to the zip file
    // - by default, current date/time is used if no FileAge is supplied; see also
    // DateTimeToWindowsFileTime() and FileAgeToWindowsTime()
    // - can use faster libdeflate instead of plain zlib if available
    // - will call IsContentCompressed() to detect and use Z_STORED if applying
    procedure AddDeflated(const aZipName: TFileName; Buf: pointer; Size: PtrInt;
      CompressLevel: integer = Z_USUAL_COMPRESSION;
      FileAge: integer = 0); overload;
    /// add a memory buffer to the zip file, without compression
    // - content is stored, not deflated
    // - by default, current date/time is used if no FileAge is supplied; see also
    // DateTimeToWindowsFileTime() and FileAgeToWindowsTime()
    procedure AddStored(const aZipName: TFileName; Buf: pointer; Size: PtrInt;
      FileAge: integer = 0); overload;
    /// add an empty folder to the zip file
    // - warning: aZipName is expected to have a / or \ trailing path delimiter
    procedure AddEmptyFolder(const aZipName: TFileName; FileAge: integer = 0);
    /// compress an existing file, and add it to the zip
    // - deflate reading 1MB chunks of input, triggerring zip64 format if needed
    // - can use faster libdeflate (if available) for files up to 64 MB, but
    // fallback to zlib with 1MB chunks for bigger files
    procedure AddDeflated(const aFileName: TFileName;
      RemovePath: boolean = true; CompressLevel: integer = Z_USUAL_COMPRESSION;
      ZipName: TFileName = ''); overload;
    /// compress some data into a new zip entry as a TStream instance
    // - data will be compressed by one or several calls to result.Write()
    // - compression will be finalized when result.Free is called
    // - limited to 4GB of data, unless ForceZip64 is set to true
    // - currently do not support any OnProgressStep notification, because
    // we don't know the input size ahead of time
    // - CompressLevel <= 0 still uses the Z_DEFLATED method, with zlib
    // uncompressed (stored) blocks
    // - will raise an ESynZip if Password is set with zeZipCrypto, because
    // ZipCrypto needs the crc32 of the whole content ahead of time
    function AddDeflatedStream(const aZipName: TFileName;
      FileAge: integer = 0; CompressLevel: integer = Z_USUAL_COMPRESSION): TStream;
    /// add a (huge) file to the zip file, without compression
    // - copy reading 1MB chunks of input, triggerring zip64 format if needed
    // - just a wrapper around AddDeflated() with CompressLevel=-1
    procedure AddStored(const aFileName: TFileName;
      RemovePath: boolean = true; ZipName: TFileName = ''); overload;
    /// compress (using AddDeflate) all files within a folder, and
    // add it to the zip file
    // - if Recursive is TRUE, would include files from nested sub-folders
    // - you may set CompressLevel=-1 to force Z_STORED method with no deflate
    // - OnAdd callback could be used to customize the process
    // - IncludeVoidFolders=TRUE would include void folders entries to the zip
    // - you can specify a ZipFolder to store as parent folder for the files
    // - returns the number of files added
    function AddFolder(const FolderName: TFileName;
      const Mask: TFileName = FILES_ALL; Recursive: boolean = true;
      CompressLevel: integer = Z_USUAL_COMPRESSION;
      const OnAdd: TOnZipWriteAdd = nil; IncludeVoidFolders: boolean = false;
      ZipFolder: TFileName = ''): integer;
    /// compress (using AddDeflate) the supplied files
    // - you may set CompressLevel=-1 to force Z_STORED method with no deflate
    procedure AddFiles(const aFiles: array of TFileName;
      RemovePath: boolean = true; CompressLevel: integer = Z_USUAL_COMPRESSION);
    /// add a file from an already compressed zip entry
    procedure AddFromZip(ZipSource: TZipRead; ZipEntry: integer);
    /// append a file content into the destination file
    // - should be called before any file has been added
    // - useful  e.g. to add initial Setup.exe file before zipping some files
    // - see also FileAppend/ZipAppendFolder/ZipAppendFiles functions
    procedure Append(const Content: RawByteString);
    /// the destination file name, as given to the Create(TFileName) constructor
    property FileName: TFileName
      read fFileName;
    /// set to true when the archive needs the 64-bit extension
    property NeedZip64: boolean
      read fNeedZip64;
    /// low-level access to the TStream used to write the .zip content
    property Dest: TStream
      read fDest;
    /// the resulting file entries, ready to be written as a .zip catalog
    // - those will be appended after the data blocks at the end of the .zip file
    // - this array is likely to have a capacity bigger than the actual Count:
    // always use Count, not length(Entry) or "for entry in ZipWrite.Entry"
    property Entry: TZipWriteEntryDynArray
      read fEntry;
    /// mainly used during debugging - default false is safe and more efficient
    property ForceZip64: boolean
      read fForceZip64 write fForceZip64;
    /// the encryption algorithm used when Password is set
    // - default zeAes256 is secure - zeZipCrypto is weak, but the only one
    // the Windows Explorer can extract - zeAes256Gcm selects AE-3 (AES-256-GCM),
    // introduced with WinZip 77.2 in 2026, safer much less widely adopted
    // - all those algorithms require the mormot.crypt.zip unit in your project
    // "uses" clause, otherwise it will raise an ESynZip
    property Encryption: TZipEncryption
      read fEncryption write SetEncryption;
    /// optional AE-3 PBKDF2 iterations for newly encrypted ZIP entries
    // - 0 (default) means 600,000 iterations
    // - otherwise, valid values are 320,000..5,000,000, in 10,000 steps
    // - use only with zeAes256Gcm; it does not affect AE-1/2 or ZipCrypto
    property Ae3Iterations: cardinal
      read fAe3Iterations write SetAe3Iterations;
    /// some details about the context when OnProgress is called
    property OnProgressStep: TOnZipWriteStep
      read fOnProgressStep;
  end;


{$ifndef PUREMORMOT2}
/// deprecated types: use TZipWrite instead
type
  TZipWriteAbstract = TZipWrite;
  TZipWriteToStream = TZipWrite;
{$endif PUREMORMOT2}

/// wrap TZipRead.Create + UnZipAll + Free over a memory buffer containing a .zip
function UnZipMemAll(const ZipMem: RawByteString; const DestFolder: TFileName): boolean;

/// wrap TZipRead.Create + UnZipAll + Free over a .zip file
function UnZipAll(const ZipFile: TFileName; const DestFolder: TFileName): boolean;

var
  /// the default compression level to be applied to EventArchiveZip()
  // - you may set Z_BEST_SPEED (1) for faster process (and lower compression)
  EventArchiveZipCompressLevel: integer = Z_USUAL_COMPRESSION;

/// a TSynLogArchiveEvent handler which will compress older .log files
// into .zip archive files
// - resulting file will be named YYYYMM.zip and will be located in the
// aDestinationPath directory, i.e. TSynLogFamily.ArchivePath+'\log\YYYYMM.zip'
// - an existing YYYYMM.zip which can't be updated, e.g. because it was broken
// by a crash, will be kept as is, but renamed with a timestamp suffix
function EventArchiveZip(
  const aOldLogFileName, aDestinationPath: TFileName): boolean;

/// check the content of a .zip file, decompressing and checking all crc
// - just a wrapper around TZipRead.Create and TZipRead.TestAll
function ZipTest(const ZipName: TFileName; NoTestAll: boolean = false): boolean;

/// add AppendFile after the end of MainFile with a magic markup for its position
// - the magic will be used as trailer to locate the offset of appended data
// - could be used e.g. to add a .zip to an executable
procedure FileAppend(const MainFile, AppendFile: TFileName); overload;

/// add AppendFile after the end of MainFile into NewFile
// - could be used e.g. to add a .zip to an executable
// - if PreserveWinDigSign is set, the Windows PE digital signature is kept using
// https://blog.barthe.ph/2009/02/22/change-signed-executable legacy method -
// but such naive "append" is now rejected by Windows, so StuffExeCertificate()
// from mormot.crypt.secure is to be used instead
procedure FileAppend(const MainFile, AppendFile, NewFile: TFileName;
  PreserveWinDigSign: boolean = false); overload;

/// zip a folder content after the end of MainFile into NewFile
// - PreserveWinDigSign legacy method is rejected by modern Windows, so
// StuffExeCertificate() from mormot.crypt.secure is to be used instead
procedure ZipAppendFolder(const MainFile, NewFile, ZipFolder: TFileName;
  const Mask: TFileName = FILES_ALL; Recursive: boolean = true;
  CompressionLevel: integer = Z_USUAL_COMPRESSION;
  const OnAdd: TOnZipWriteAdd = nil; PreserveWinDigSign: boolean = false);

/// zip a some files after the end of MainFile into NewFile
// - PreserveWinDigSign legacy method is rejected by modern Windows, so
// StuffExeCertificate() from mormot.crypt.secure is to be used instead
procedure ZipAppendFiles(const MainFile, NewFile: TFileName;
  const ZipFiles: array of TFileName; RemovePath: boolean = true;
  CompressionLevel: integer = Z_USUAL_COMPRESSION;
  PreserveWinDigSign: boolean = false);


/// (un)compress a data content using the gzip algorithm
// - as expected by THttpClientSocket/THttpServerGeneric.RegisterCompress
// - use internally a level compression of 1, i.e. fastest available (content of
// 4803 bytes is compressed into 700, and request is 440 us instead of 220 us)
// - can use faster libdeflate instead of plain zlib if available
function CompressGZip(var Data: RawByteString; Compress: boolean;
  MaxSize: PtrUInt = 0): RawUtf8;

/// (un)compress a data content using the Deflate algorithm (i.e. "raw deflate")
// - as expected by THttpClientSocket/THttpServerGeneric.RegisterCompress
// - use internally a level compression of 1, i.e. fastest available
// - HTTP 'Content-Encoding: deflate' is pretty inconsistent in practice on client
// side, so use CompressGZip() instead - https://stackoverflow.com/a/5186177
// - can use faster libdeflate instead of plain zlib if available
function CompressDeflate(var Data: RawByteString; Compress: boolean;
  MaxSize: PtrUInt = 0): RawUtf8;

/// (un)compress a data content using the zlib algorithm
// - as expected by THttpClientSocket/THttpServerGeneric.RegisterCompress
// - use internally a level compression of 1, i.e. fastest available
// - HTTP 'Content-Encoding: zlib' is pretty inconsistent in practice on client
// side, so use CompressGZip() instead - https://stackoverflow.com/a/5186177
// - can use faster libdeflate instead of plain zlib if available
function CompressZLib(var Data: RawByteString; Compress: boolean;
  MaxSize: PtrUInt = 0): RawUtf8;

{$ifndef PUREMORMOT2}
// backward compatibility functions

/// compress some data, with a proprietary format (deflate + Adler32)
// - for backward compatibility - consider using TAlgoCompress instead
function CompressString(const data: RawByteString; failIfGrow: boolean = false;
  CompressionLevel: integer = Z_USUAL_COMPRESSION) : RawByteString;

/// uncompress some data, with a proprietary format (deflate + Adler32)
// - for backward compatibility - consider using TAlgoCompress instead
// - return '' in case of a decompression failure
function UncompressString(const data: RawByteString) : RawByteString;

{$endif PUREMORMOT2}


type
  /// TStreamRedirect with crc32 32-bit checksum
  TStreamRedirectCrc32 = class(TStreamRedirectHash32)
  protected
    procedure DoHash(data: pointer; len: integer); override;
  public
    class function GetHashFileExt: RawUtf8; override;
  end;


/// THasher-compatible wrapper to the mormot.lib.z.crc32() low-level function
function crc32wrapper(crc: cardinal; buf: PAnsiChar; len: cardinal): cardinal;

/// compute the crc32 checksum of a given file
// - this function maps the THashFile signature as defined in mormot.core.buffers
function HashFileCrc32(const FileName: TFileName): RawUtf8;



{ ************ TAlgoDeflate and TAlgoGZ High-Level Compression Algorithms }

var
  /// acccess to Zip Deflate compression in level Z_USUAL_COMPRESSION (6)
  // as a TAlgoCompress class
  // - will use faster libdeflate instead of plain zlib if available
  AlgoDeflate: TAlgoCompress;

  /// acccess to Zip Deflate compression in level Z_BEST_SPEED (1)
  // as a TAlgoCompress class
  // - will use faster libdeflate instead of plain zlib if available
  AlgoDeflateFast: TAlgoCompress;

  /// acccess to .gz compression in level Z_USUAL_COMPRESSION (6)
  // as a TAlgoCompress class for buffers and files (not stream)
  // - since .gz is a file-level algorithm, this class won't use our custom
  // TAlgoCompress file layout and only supports buffer and file methods
  // - will use faster libdeflate instead of plain zlib if available
  AlgoGZ: TAlgoCompress;

  /// acccess to .gz compression in level Z_BEST_SPEED (1)
  // as a TAlgoCompress class for buffers and files (not stream)
  // - since .gz is a file-level algorithm, this class won't use our custom
  // TAlgoCompress file layout and only supports buffer and file methods
  // - will use faster libdeflate instead of plain zlib if available
  // - this algorithm is perfect for LogCompressAlgo #.log.gz rotation
  AlgoGZFast: TAlgoCompress;



implementation

{ ************ TSynZipCompressor Stream Class }

const
  // number of bytes of the .gz file format header
  GZHEAD_SIZE = 10;

  // default simple .gz header file, with no flag enable and no timestamp
  // the .gz file ends with the crc32c and the uncompressed size of the content
  GZHEAD: array[0..2] of cardinal = (
    GZ_MAGIC, 0, 0);


{ TSynZipStream }

{$ifdef FPC}
function TSynZipStream.GetPosition: Int64;
begin
  result := fSizeIn;
end;
{$endif FPC}

function TSynZipStream.GetSize: Int64;
begin
  result := fSizeIn;
end;

function TSynZipStream.Seek(Offset: Longint; Origin: Word): Longint;
begin
  result := Seek(Offset, TSeekOrigin(Origin)); // redirect to the 64-bit method
end;

function TSynZipStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  result := 0;
  if fInitialized then
    if (Offset = 0) and
       (Origin in [soCurrent, soEnd]) then
      // for TStream.Position/GetSize on Delphi
      result := fSizeIn
    else if (Offset <> 0) or
            (Origin <> soBeginning) or
            (fSizeIn <> 0) then
      RaiseStreamError(self, 'Seek');
end;

function TSynZipStream.{%H-}Read(var Buffer; Count: Longint): Longint;
begin
  RaiseStreamError(self, 'Read');
  result := 0; // make compiler happy
end;

destructor TSynZipStream.Destroy;
begin
  inherited Destroy;
  if fDestStreamOwned then
    FreeAndNil(fDestStream);
end;


{ TSynZipCompressor }

constructor TSynZipCompressor.Create(outStream: TStream;
  CompressionLevel: integer; Format: TSynZipCompressorFormat);
begin
  fDestStream := outStream;
  fFormat := Format;
  if fFormat = szcfGZ then
    fDestStream.WriteBuffer(GZHEAD, GZHEAD_SIZE); // default simple .gz header
  Z.Init(nil, 0, outStream, nil, nil, 0, 256 shl 10); // use 256KB buffers
  fInitialized := Z.CompressInit(CompressionLevel, fFormat = szcfZip);
end;

constructor TSynZipCompressor.Create(const outFile: TFileName;
  CompressionLevel: integer; Format: TSynZipCompressorFormat);
begin
  fDestStreamOwned := true;
  Create(TFileStreamEx.Create(outFile, fmCreate), CompressionLevel, Format);
end;

destructor TSynZipCompressor.Destroy;
var
  trailer: array[0..1] of cardinal;
begin
  if fInitialized then
  begin
    try
      Flush;
      if fFormat = szcfGZ then
      begin
        // .gz format expects 2 x 32-bit of uncompressed data trailing information
        trailer[0] := fCrc;              // CRC
        trailer[1] := Z.Stream.total_in; // Size (truncated to 32-bit)
        fDestStream.WriteBuffer(trailer, SizeOf(trailer));
      end;
    except
      // ignore any exception e.g. when zip was aborted
    end;
    Z.CompressEnd;
  end;
  inherited Destroy; // handle fDestStreamOwned
end;

function TSynZipCompressor.Write(const Buffer; Count: Longint): Longint;
var
  code: integer;
begin
  if (self = nil) or
     not fInitialized or
     (Count <= 0) then
  begin
    result := 0;
    exit;
  end;
  inc(fSizeIn, Count);
  Z.Stream.next_in := pointer(@Buffer);
  Z.Stream.avail_in := Count;
  fCrc := mormot.lib.z.crc32(fCrc, @Buffer, Count); // manual crc32
  while Z.Stream.avail_in > 0 do
  begin
    // compress pending data
    code := Z.Check(Z.Compress(Z_NO_FLUSH), [Z_OK], 'TSynZipCompressor.Write');
    if Z.Stream.avail_out = 0 then
      Z.DoFlush(code);
  end;
  Z.Stream.next_in := nil;
  Z.Stream.avail_in := 0;
  fSizeOut := Z.Written;
  result := Count;
end;

procedure TSynZipCompressor.Flush;
begin
  if not fInitialized then
    exit;
  while (Z.Check(Z.Compress(Z_FINISH),
          [Z_OK, Z_STREAM_END], 'TSynZipCompressor.Flush') <> Z_STREAM_END) and
        (Z.Stream.avail_out = 0) do
    Z.DoFlush(Z_OK);
  Z.DoFlush(Z_STREAM_END);
  fSizeOut := Z.Written;
end;


{ TSynZipDecompressor }

constructor TSynZipDecompressor.Create(outStream: TStream;
  Format: TSynZipCompressorFormat; MaxSize: QWord);
begin
  if fFormat = szcfGZ then
    RaiseStreamError(self, 'Create: unsupported szcfGZ');
  fDestStream := outStream;
  fFormat := Format;
  fMaxSize := MaxSize;;
  Z.Init(nil, 0, outStream, @fCrc, nil, 0, 256 shl 10); // use 256KB buffers
  fInitialized := Z.UncompressInit(fFormat = szcfZip);
end;

destructor TSynZipDecompressor.Destroy;
begin
  if fInitialized then
  begin
    try
      Flush;
    except
      // ignore any exception e.g. when unzip was aborted
    end;
    Z.UncompressEnd;
  end;
  inherited Destroy;
end;

function TSynZipDecompressor.Write(const Buffer; Count: Longint): Longint;
begin
  if (self = nil) or
     not fInitialized or
     (Count <= 0) then
  begin
    result := 0;
    exit;
  end;
  inc(fSizeIn, Count);
  Z.Stream.next_in := pointer(@Buffer);
  Z.Stream.avail_in := Count;
  while Z.Stream.avail_in > 0 do
  begin
    // uncompress pending data
    result := Z.Check(Z.Uncompress(Z_NO_FLUSH), [Z_OK, Z_STREAM_END],
      'TSynZipDecompressor.Write');
    if Z.Stream.avail_out = 0 then
      Z.DoFlush(Z_OK, fMaxSize);
    if result = Z_STREAM_END then
      break;
  end;
  Z.Stream.next_in := nil;
  Z.Stream.avail_in := 0;
  fSizeOut := Z.Written;
  result := Count;
end;

procedure TSynZipDecompressor.Flush;
begin
  if not fInitialized then
    exit;
  while (Z.Check(Z.Uncompress(Z_FINISH),
          [Z_OK, Z_STREAM_END], 'TSynZipDecompressor.Flush') <> Z_STREAM_END) and
        (Z.Stream.avail_out = 0) do
    Z.DoFlush(Z_OK, fMaxSize);
  Z.DoFlush(Z_STREAM_END, fMaxSize);
  fSizeOut := Z.Written;
end;



{ ************  GZ Read/Write Support }

type
  // low-level flags used in the .gz file header
  TGZFlags = set of (
    gzfText,
    gzfHCRC,
    gzfExtra,
    gzfName,
    gzfComment);

{ TGZRead }

function TGZRead.Init(gz: PAnsiChar; gzLen: PtrInt; noHCRCcheck: boolean): boolean;
var
  offset: PtrInt;
  flags: TGZFlags;
begin
  result := false;
  // see https://www.ietf.org/rfc/rfc1952.txt
  comp := nil;
  complen := 0;
  uncomplen32 := 0;
  zsdest := nil;
  extra := nil;
  fname := nil;
  fcomment := nil;
  if (gz = nil) or
     (gzLen <= 18) or
     (PCardinal(gz)^ and $ffffff <> GZ_MAGIC) then
    exit; // .gz file as header + compressed + crc32 + len32 format
  flags := TGZFlags(gz[3]);
  unixmodtime := PCardinal(gz + 4)^;
  offset := GZHEAD_SIZE;
  if gzfExtra in flags then
  begin
    extra := gz + offset;
    inc(offset, PWord(extra)^ + SizeOf(word));
  end;
  if gzfName in flags then
  begin
    // FNAME flag (as created e.g. by 7Zip)
    fname := gz + offset;
    while (offset < gzLen) and
          (gz[offset] <> #0) do
      inc(offset);
    inc(offset);
  end;
  if gzfComment in flags then
  begin
    fcomment := gz + offset;
    while (offset < gzLen) and
          (gz[offset] <> #0) do
      inc(offset);
    inc(offset);
  end;
  if gzfHCRC in flags then
    if noHCRCcheck or
       (PWord(gz + offset)^ = mormot.lib.z.crc32(0, gz, offset) and $ffff) then
      inc(offset, SizeOf(word))
    else
      exit;
  if offset >= gzLen - 8 then
    exit;
  uncomplen32 := PCardinal(@gz[gzLen - 4])^; // modulo 2^32 by design (may be 0)
  comp := gz + offset;
  complen := gzLen - offset - 8;
  crc32 := PCardinal(@gz[gzLen - 8])^;
  result := true;
end;

function TGZRead.ToMem(E: ExceptionClass): RawByteString;
begin
  if (comp = nil) or
     ((uncomplen32 = 0) and
      (crc32 = 0)) or
     not ToBuffer(FastSetString(RawUtf8(result{%H-}), uncomplen32)) then
    // invalid CRC or truncated uncomplen32
    if E = nil then
      FastAssignNew(result)
    else
      raise E.Create('TGZRead.ToMem failure');
end;

function TGZRead.ToBuffer(dest: PAnsiChar; maxDest: PtrInt;
  noCRCcheck: boolean): boolean;
begin
  result := false;
  if (comp = nil) or
     (dest = nil) or
     ((uncomplen32 = 0) and
      (crc32 = 0)) then
    exit;
  if maxDest = 0 then
    maxDest := uncomplen32;
  if (cardinal(UnCompressMem(comp, dest, complen, maxDest)) = uncomplen32) and
     (noCRCcheck or
      (maxDest <> PtrInt(uncomplen32)) or // no crc32 for partial output
      (mormot.lib.z.crc32(0, dest, maxDest) = crc32)) then
    result := true;
end;

function TGZRead.ToStream(stream: TStream; tempBufSize: integer): boolean;
var
  crc: cardinal;
begin
  crc := 0;
  if (comp = nil) or
     ((uncomplen32 = 0) and
      (crc32 = 0)) then
    // weird .gz file of 0 length stream, with only header
    result := true
  else
    result := (comp <> nil) and
              (stream <> nil) and
              (UnCompressStream(comp, complen,
                stream, @crc, {zlib=}false, tempBufSize) = uncomplen32) and
              (crc = crc32);
end;

function TGZRead.ToFile(const filename: TFileName; tempBufSize: integer): boolean;
var
  f: TStream;
begin
  result := false;
  if (comp = nil) or
     (filename = '') then
    exit;
  {$ifdef LIBDEFLATESTATIC}
  // files up to 64MB/128MB will call libdeflate using a temporary memory buffer
  if uncomplen32 < LIBDEFLATE_MAXSIZE then
    FileFromString(ToMem, filename)
  else
  {$endif LIBDEFLATESTATIC}
  begin
    f := TFileStreamEx.Create(filename, fmCreate);
    try
      result := ToStream(f, tempBufSize);
    finally
      f.Free;
    end;
  end;
end;

function TGZRead.ZStreamStart(dest: pointer; destsize: integer): boolean;
begin
  result := false;
  zscode := Z_STREAM_ERROR;
  if (comp = nil) or
     (dest = nil) or
     (destsize <= 0) then
    exit;
  z.Init(comp, dest, complen, destsize);
  if z.UncompressInit({zlibformat=}false) then
  begin
    zscode := Z_OK;
    zscrc := 0;
    zsdest := dest;
    zssize := destsize;
    result := true;
  end;
end;

function TGZRead.ZStreamStarted: boolean;
begin
  result := zsdest <> nil;
end;

function TGZRead.ZStreamNext: integer;
begin
  result := 0;
  if (comp = nil) or
     (zsdest = nil) or
     not ((zscode = Z_OK) or
     (zscode = Z_STREAM_END) or
     (zscode = Z_BUF_ERROR)) then
    exit;
  if zscode <> Z_STREAM_END then
  begin
    zscode := z.Check(z.Uncompress(Z_FINISH),
      [Z_OK, Z_STREAM_END, Z_BUF_ERROR], 'TGZRead.ZStreamNext');
    result := zssize - integer(z.Stream.avail_out);
    if result = 0 then
      exit;
    zscrc := mormot.lib.z.crc32(zscrc, zsdest, result);
    z.Stream.next_out := zsdest;
    z.Stream.avail_out := zssize;
  end;
end;

function TGZRead.ZStreamDone: boolean;
begin
  result := false;
  if (comp <> nil) and
     (zsdest <> nil) then
  begin
    z.UncompressEnd;
    zsdest := nil;
    result := (zscrc = crc32) and
              (cardinal(z.Stream.total_out) = uncomplen32);
  end;
end;

function GZRead(gz: PAnsiChar; gzLen: integer): RawByteString;
var
  gzr: TGZRead;
begin
  if gzr.Init(gz, gzLen) then
    result := gzr.ToMem
  else
    FastAssignNew(result);
end;

function GZRead(const gzfile: TFileName): RawByteString;
var
  tmp: RawByteString;
begin
  tmp := StringFromFile(gzFile);
  result := GZRead(pointer(tmp), length(tmp));
end;

function GZWrite(buf: pointer; len, level: PtrInt): RawByteString;
begin
  if len > 0 then
    len := GZWrite(buf, FastNewRawByteString(result{%H-}, GZWriteLen(len)), len, level);
  if len <= 0 then
    FastAssignNew(result) // error
  else
    FakeLength(result, len); // no realloc
end;

function GZWrite(buf, dest: pointer; len, level: PtrInt): PtrInt;
var
  complen: PtrInt;
  p: PAnsiChar;
begin
  result := 0;
  if (buf = nil) or
     (len <= 0) or
     (dest = nil) then
    exit;
  p := pointer(dest);
  MoveFast(GZHEAD, p^, GZHEAD_SIZE);
  inc(p, GZHEAD_SIZE);
  complen := CompressMem(buf, p, len, zlibCompressMax(len), level, {zlib=}false);
  if complen <= 0 then // error (maybe from libdeflate_deflate_compress)
    exit;
  inc(p, complen);
  PCardinal(P)^ := crc32(0, buf, len); // may call libdeflate_crc32
  inc(PCardinal(p));
  PCardinal(p)^ := len;
  inc(PCardinal(p));
  result := p - dest; // return compressed size
end;

function GZWriteLen(PlainLen: integer): integer;
begin
  result := zlibCompressMax(PlainLen); // (GZHEAD_SIZE + 8) already included
end;

function GZFile(const orig, destgz: TFileName; CompressionLevel: integer;
  copydate: boolean): boolean;
var
  gz: TSynZipCompressor;
  s: TStream;
  {$ifdef LIBDEFLATESTATIC}
  src, dst: RawByteString;
  {$endif LIBDEFLATESTATIC}
begin
  try
    {$ifdef LIBDEFLATESTATIC}
    // libdeflate is much faster than zlib, but its API expects only buffers
    if FileSize(orig) <= LIBDEFLATE_MAXSIZE then
    begin
      src := StringFromFile(orig);
      dst := GZWrite(pointer(src), length(src), CompressionLevel);
      result := (dst <> '') and
                FileFromString(dst, destgz);
    end
    else
    {$endif LIBDEFLATESTATIC}
    begin
      s := TFileStreamEx.Create(orig, fmOpenReadShared);
      try
        gz := TSynZipCompressor.Create(destgz, CompressionLevel, szcfGZ);
        try
          StreamCopyUntilEnd(s, gz); // faster and safer than gz.CopyFrom(s, 0);
          result := true;
        finally
          gz.Free;
        end;
      finally
        s.Free;
      end;
    end;
    if copydate then
      FileSetDateFrom(destgz, orig);
  except
    result := false;
  end;
end;

function GZFile(buf: pointer; len: PtrInt; const destgz: TFileName;
  CompressionLevel: integer): boolean;
var
  gz: TSynZipCompressor;
  {$ifdef LIBDEFLATESTATIC}
  dst: RawByteString;
  {$endif LIBDEFLATESTATIC}
begin
  try
    {$ifdef LIBDEFLATESTATIC}
    // libdeflate is much faster than zlib, but its API expects only buffers
    if len <= LIBDEFLATE_MAXSIZE then
    begin
      dst := GZWrite(buf, len, CompressionLevel);
      result := (dst <> '') and
                FileFromString(dst, destgz);
      exit;
    end;
    {$endif LIBDEFLATESTATIC}
    gz := TSynZipCompressor.Create(destgz, CompressionLevel, szcfGZ);
    try
      if (buf <> nil) and
         (len > 0) then
        gz.WriteBuffer(buf^, len);
      result := true;
    finally
      gz.Free;
    end;
  except
    result := false;
  end;
end;


{ ************  .ZIP Archive File Support }

const
  // those PK## constants have +1 to avoid finding it in the exe
  ENTRY_SIGNATURE_INC               = $02014b50 + 1; // PK#1#2
  FIRSTHEADER_SIGNATURE_INC         = $04034b50 + 1; // PK#3#4
  LASTHEADER_SIGNATURE_INC          = $06054b50 + 1; // PK#5#6
  LASTHEADER64_SIGNATURE_INC        = $06064b50 + 1; // PK#6#6
  LASTHEADERLOCATOR64_SIGNATURE_INC = $07064b50 + 1; // PK#6#7
  DATADESCRIPTOR_SIGNATURE_INC      = $08074b50 + 1; // PK#7#8
  SPANHEADER_SIGNATURE_INC          = $30304b50 + 1; // PK00

  // custom marker (+1) as written by FileAppend/FileAppendSignature()
  FILEAPPEND_SIGNATURE_INC = $a5ababa5 + 1;

  // identify the OS used to forge the .zip - see PKware appnote 4.4.2
  ZIP_OS = (
      {$ifdef OSDARWIN}
        19 // OS X (Darwin)
      {$else}
      {$ifdef OSWINDOWS}
        3 // UNIX was reported to work with UTF-8 by MPV
          // 10 = Windows NTFS is not recognized as such, and 0 = MS_DOS
      {$else}
        3  // UNIX
      {$endif OSWINDOWS}
      {$endif OSDARWIN}) shl 8;

  // regular .zip format is version 2.0, zip64 format has version 4.5
  ZIP_VERSION: array[{zip64:}boolean] of cardinal = (
    20 + ZIP_OS,
    45 + ZIP_OS);

  // from PKware appnote, Bit 11: Language encoding flag (EFS)
  FLAG_UTF8ENCODING   = 1 shl 11;

  ZIP64_EXTRA_ID       = $0001; // zip64 extended information
  NTFS_EXTRA_ID        = $000a; // NTFS
  UNIX_EXTRA_ID        = $000d; // UNIX
  EXT_TIME_EXTRA_ID    = $5455; // Extended timestamp
  INFOZIP_UNIX_EXTRAID = $5855; // Info-ZIP Unix extension
  UNICODEPATH_EXTRA_ID = $7075; // Unicode Path extended information

  ZIP_MAXNAMELEN = 2048; // support file names up to 2048 bytes long (with path)

  ZIP_MINSIZE_DEFLATE = 256; // size < 256 bytes -> always Z_STORED

  ZIP32_MAXSIZE = cardinal(-1);   // > 4GB trigger size for ZIP64 format
  ZIP32_MAXFILE = (1 shl 16) - 1; // > 64K trigger file count for ZIP64 format

  // from PKware appnote, Bit 0: traditional PKWARE encryption (ZipCrypto)
  FLAG_ENCRYPTED = 1 shl 0;

  // WinZip AES encryption method, with its AES_EXTRA_ID extra information
  Z_AES = 99;
  AES_EXTRA_ID = $9901;
  AES_EXTRA_SIZE = 7;
  AES_EXTRA_SIZE_AE3 = AES_EXTRA_SIZE + 2;
  AES_VENDOR = ord('A') + ord('E') shl 8;
  // strength 4 is a TZipCrypt-internal mode selector, not a ZIP strength byte
  AES_STRENGTH: array[TZipEncryption] of byte = (3, 0, 4);
  ENCRYPTION_NAME: array[TZipEncryption] of RawUtf8 = (
    'WinZip AES', 'ZipCrypto', 'WinZip AES-GCM');


{ TZipCrypt }

constructor TZipCrypt.Create(AesStrength: integer);
begin
  fAesStrength := AesStrength;
end;

procedure TZipCrypt.EncryptDone(Trailer: PByteArray);
begin
end;

function TZipCrypt.DecryptReset(const Password: RawByteString;
  const Info: TFileInfo; Header: PByteArray): boolean;
begin
  result := DecryptInit(Password, Info, Header);
end;

function TZipCrypt.DecryptDone(Trailer: PByteArray): boolean;
begin
  result := true;
end;

type
  /// encrypting stream redirection, as used by TZipWrite.WriteHeaderDest
  TZipCryptWriter = class(TStreamWithNoSeek)
  protected
    fDest: TStream;
    fCrypt: TZipCrypt;
  public
    function Write(const Buffer; Count: Longint): Longint; override;
  end;

function TZipCryptWriter.Write(const Buffer; Count: Longint): Longint;
var
  p: PByteArray;
  n: PtrInt;
  tmp: TBuffer32K; // encrypt by chunks with no heap allocation
begin
  result := Count;
  inc(fPosition, Count);
  fSize := fPosition;
  p := @Buffer;
  while Count > 0 do
  begin
    n := Count;
    if n > SizeOf(tmp) then
      n := SizeOf(tmp);
    MoveFast(p^, tmp, n);
    fCrypt.Encrypt(@tmp, n);
    fDest.WriteBuffer(tmp, n);
    inc(PByte(p), n);
    dec(Count, n);
  end;
end;


{ TLocalFileHeader }

function TLocalFileHeader.Size: PtrInt;
begin
  result := SizeOf(self) + fileInfo.extraLen + fileInfo.nameLen;
end;

function TLocalFileHeader.Data: PAnsiChar;
begin
  result := @Self;
  inc(result, Size);
end;

procedure TLocalFileHeader.Load(Source: TStream; LocalOffset: Int64);
begin
  if Source = nil then
    ESynZip.RaiseU('Zip: LoadAndDataSeek with Source=nil');
  // we read the real local header content before calling Size for its offset
  Source.Seek(LocalOffset, soBeginning);
  if Source.Read(self, SizeOf(self)) <> SizeOf(self) then
    ESynZip.RaiseU('Zip: LoadAndDataSeek reading error');
end;

procedure TLocalFileHeader.LoadAndDataSeek(Source: TStream; LocalOffset: Int64);
begin
  Load(Source, LocalOffset);
  // now we can compute and ignore the local header size -> seek on data
  Source.Seek(LocalOffset + Size, soBeginning);
end;


{ TFileHeader }

function TFileHeader.IsDosFolder: boolean;
begin
  result := (@self <> nil) and
            (extFileAttr and $10 <> 0);
end;

procedure TFileHeader.SetVersion(NeedZip64: boolean);
begin
  signature := ENTRY_SIGNATURE_INC;
  dec(signature); // constant was +1 to avoid finding it in the exe
  madeBy := ZIP_VERSION[NeedZip64];
  extFileAttr := $A0; // archive, normal (ignored by most readers)
  fileInfo.neededVersion := ToByte(madeBy);
end;

function TFileHeader.LocateExtra(aID: word): pointer;
var
  p: PFileInfoExtra;
  remaining, len: PtrInt;
begin
  result := nil;
  remaining := fileInfo.extraLen;
  if remaining = 0 then
    exit;
  p := pointer(PAnsiChar(@self) + sizeof(self) + fileInfo.NameLen);
  while remaining >= SizeOf(TFileInfoExtra) do
  begin
    len := SizeOf(TFileInfoExtra) + p^.size;
    if len > remaining then
      exit; // malformed extra field
    if p^.id = aID then
    begin
      result := p; // we found it
      exit;
    end;
    inc(PByte(p), len);
    dec(remaining, len);
  end;
end;


{ TFileInfo }

function TFileInfo.SameAs(aInfo: PFileInfo): boolean;
begin
  // checking 32-bit sizes (which may be -1 for zip64) + zcrc32 seems enough
  // (i.e. tolerate a time change through a network)
  if (zzipSize = 0) or
     (aInfo.zzipSize = 0) then
    ESynZip.RaiseU('SameAs() with crc+sizes in FLAG_DATADESCRIPTOR');
  result := (zzipMethod = aInfo.zzipMethod) and
            (flags = aInfo.flags) and
            (zzipSize = aInfo.zzipSize) and    // =cardinal(-1) if zip64
            (zfullSize = aInfo.zfullSize) and  // =cardinal(-1) if zip64
            (zcrc32 = aInfo.zcrc32);
end;

function TFileInfo.GetAlgoID: integer;
begin
  // in PKware appnote, bits 7..10 of general purpose bit flags are not used
  result := (flags shr 7) and 15; // mORMot 1 proprietary flag
end;

procedure TFileInfo.SetAlgoID(Algorithm: integer);
begin
  zzipMethod := Z_STORED; // file is stored, accorging to .ZIP standard
  // in PKware appnote, bits 7..10 of general purpose bit flag are not used
  flags := (flags and $F87F) or
           (Algorithm and 15) shl 7; // mORMot 1 proprietary flag
end;

function TFileInfo.GetUtf8FileNameFlag: boolean;
begin
  result := (flags and FLAG_UTF8ENCODING) <> 0;
end;

procedure TFileInfo.SetUtf8FileNameFlag;
begin
  flags := flags or FLAG_UTF8ENCODING;
end;

procedure TFileInfo.UnSetUtf8FileNameFlag;
begin
  flags := flags and not FLAG_UTF8ENCODING;
end;

function TFileInfo.IsZip64: boolean;
begin
  result := ToByte(neededVersion) >= 45; // ignore OS flag from ZIP_VERSION[]
end;

function IsFolder(const zipName: TFileName): boolean;
  {$ifdef HASINLINE}inline;{$endif}
begin
  result := (zipName <> '') and
            (ord(zipName[length(zipName)]) in [ord('\'), ord('/')]);
end;


{ TZipAbstract }

constructor TZipAbstract.Create;
begin
  SetZipNamePathDelim('/'); // PKware appnote 4.4.17: MUST be forward slashes
  fInfo.ReportDelay := 200; // report to callbacks every 200 ms by default
end;

destructor TZipAbstract.Destroy;
begin
  fCrypt.Free;
  inherited Destroy;
end;

function TZipAbstract.GetCrypt(AesStrength: integer): TZipCrypt;
var
  enc: TZipEncryption;
begin
  if (fCrypt = nil) or
     (fCrypt.AesStrength <> AesStrength) then
  begin
    FreeAndNil(fCrypt);
    case AesStrength of
      0:
        enc := zeZipCrypto;
      4:
        enc := zeAes256Gcm;
    else
      enc := zeAes256; // 1/2/3
    end;
    if ZipCryptClass[enc] = nil then
      ESynZip.RaiseUtf8('%.GetCrypt: % requires the mormot.crypt.zip unit',
        [self, ENCRYPTION_NAME[enc]]);
    fCrypt := ZipCryptClass[enc].Create(AesStrength);
  end;
  result := fCrypt;
end;

procedure TZipAbstract.InfoStart(
  ExpectedSize: Int64; const Action, Name: TFileName);
begin
  if Assigned(OnLog) or
     Assigned(OnProgress) then
    fInfo.DoStart(self, ExpectedSize, Action + Name)
  else
    fInfo.ExpectedSize := 0;
end;

procedure TZipAbstract.SetZipNamePathDelim(Value: AnsiChar);
begin
  if Value = fZipNamePathDelim then
    exit;
  if Value = '/' then
    fZipNamePathDelimReversed := '\'
  else if Value = '\' then
    fZipNamePathDelimReversed := '/'
  else
    exit; // do nothing if not one of two common folder delimiters
  fZipNamePathDelim := Value;
  fZipNamePathDelimString := string(Value);
  fZipNamePathDelimReversedString := string(fZipNamePathDelimReversed);
end;

function TZipAbstract.NormalizeZipName(const aZipName: TFileName): TFileName;
begin
  result := aZipName;
  if Pos(fZipNamePathDelimReversedString, aZipName) > 0 then
    result := StringReplace(aZipName, fZipNamePathDelimReversedString,
      fZipNamePathDelimString, [rfReplaceAll]);
end;

procedure TZipAbstract.NormalizeIntZipName(var intName: RawByteString);
var
  i, L: PtrInt;
begin
  // normalize TZipWriteEntry.intName
  L := length(intName);
  i := ByteScanIndex(pointer(intName), L, ord(fZipNamePathDelimReversed));
  if i >= 0 then
    repeat
      inc(i);
      if intName[i] = fZipNamePathDelimReversed then
        intName[i] := fZipNamePathDelim;
    until i = L;
end;


{ TZipWrite }

constructor TZipWrite.Create(aDest: TStream);
begin
  Create;
  fDest := aDest;
end;

constructor TZipWrite.Create(aDest: THandle; const aDestFileName: TFileName);
begin
  if not ValidHandle(aDest) then
    ESynZip.RaiseUtf8('%.Create(%): invalid dest handle %',
      [self, {%H-}pointer(aDest), aDestFileName]);
  fFileName := aDestFileName;
  fDestOwned := true;
  Create(TFileStreamEx.CreateFromHandle(aDest, aDestFileName));
end;

constructor TZipWrite.Create(const aDestFileName: TFileName);
begin
  fFileName := aDestFileName;
  fDestOwned := true;
  Create(TFileStreamEx.Create(aDestFileName, fmCreate));
end;

constructor TZipWrite.CreateAppend(aDest: TStream; const aDestFileName: TFileName);
begin
  fFileName := aDestFileName;
  fAppendOffset := aDest.Position;
  Create(aDest);
end;

constructor TZipWrite.CreateFrom(const aFileName: TFileName; WorkingMem: QWord;
  const OnAdd: TOnZipWriteCreateFrom; const OnInfoProgress: TOnInfoProgress);
var
  R: TZipRead;
  h: THandle;
  s: PZipReadEntry;
  d: PZipWriteEntry;
  writepos, readpos, len: Int64;
  info: TFileInfoFull;
  i, read: integer;
  tomove: boolean;
  tmp: RawByteString;
begin
  fInfo.OnProgress := OnInfoProgress;
  h := FileOpen(aFileName, fmOpenReadWrite or fmShareRead);
  if ValidHandle(h) then
  try
    // we need fDest for WriteRawHeader below
    Create(h, aFileName);
    // read the existing .zip directory
    R := TZipRead.Create(h, 0, 0, WorkingMem, {nohandleclose=}true);
    try
      if (R.fSourceOffset <> 0) or
         (fAppendOffset <> 0) then
        ESynZip.RaiseUtf8('%.CreateFrom: % is not a plain .zip file',
          [self, aFileName]);
      SetLength(fEntry, R.Count + 10);
      writepos := 0; // where to add new files
      tomove := false;
      s := pointer(R.Entry);
      d := pointer(fEntry);
      for i := 0 to R.Count - 1 do
      begin
        if Assigned(OnAdd) and
           not OnAdd(s^) then
          // we were asked to ignore this file -> overwrite/move its content
          tomove := true
        else
        begin
          // append this entry to the TZipWrite directory
          if not R.RetrieveFileInfo(i, info) then
            ESynZip.RaiseUtf8('%.CreateFrom(%) failed on %',
              [self, aFileName, s^.zipName]);
          d^.h64 := info.f64;
          d^.h32.fileInfo := info.f32;
          if s^.aes <> nil then
          begin
            // AE-1/2 contains only 11 bytes; never over-read the trailing 2
            FillCharFast(d^.aes, SizeOf(d^.aes), 0);
            MoveFast(s^.aes^, d^.aes, SizeOf(TFileInfoExtra) + s^.aes^.size);
            include(d^.flags, zweAes);
          end;
          if tomove then
          begin
            // some files were ignored -> move content over deleted file(s)
            len := info.f64.zzipSize;
            if writepos >= Int64(s^.fileinfo.offset) then
              ESynZip.RaiseUtf8('%.CreateFrom deletion overlap', [self]);
            FileSeek64(h, writepos);
            inc(writepos, WriteHeader(s^.zipName));
            if len > 0 then
              if s^.local <> nil then
              begin
                // this file is small enough to be in the current work memory
                FileWrite(h, s^.local^.Data^, len);
                inc(writepos, len);
              end
              else
              begin
                // read and move the file by 1MB chunks
                InfoStart(len, 'Read ', s^.zipName);
                if {%H-}tmp = '' then
                  pointer(tmp) := FastNewString(1 shl 20);
                readpos := Int64(s^.fileinfo.offset) + info.localsize;
                repeat
                  FileSeek64(h, readpos);
                  read := length(tmp);
                  if len < read then
                    read := len;
                  read := FileRead(h, pointer(tmp)^, read);
                  FileSeek64(h, writepos);
                  FileWrite(h, pointer(tmp)^, read);
                  inc(readpos, read);
                  inc(writepos, read);
                  if fInfo.ExpectedSize <> 0 then
                    fInfo.DoAfter(self, read);
                  dec(len, read)
                until len = 0;
              end;
          end
          else
          begin
            // we can keep the file content in-place -> just update dir entry
            d^.h32.SetVersion(info.f32.IsZip64);
            d^.h64.offset := writepos;
            if d^.h64.zip64id = 0 then
            begin
              d^.h32.localHeadOff := writepos;
              d^.h32.fileInfo.extraLen := 0; // FinalFlush writes our extras
              if zweAes in d^.flags then
                d^.h32.fileInfo.extraLen := SizeOf(TFileInfoExtra) + d^.aes.size;
            end
            else
            begin
              // zip64 input
              len := SizeOf(d^.h64);
              if zweAes in d^.flags then
                inc(len, SizeOf(TFileInfoExtra) + d^.aes.size);
              if d^.h32.fileInfo.extraLen <> len then
                // e.g. TFileInfoExtra64 with TFileInfoExtraName extension
                ESynZip.RaiseUtf8(
                  '%.CreateFrom unsupported fileinfo.extralen for % in %',
                  [self, s^.zipName, aFileName]);
              include(d^.flags, zweZip64);
              d^.h32.localHeadOff := ZIP32_MAXSIZE;
              dec(d^.h32.fileInfo.extraLen, SizeOf(d^.h64.offset));
              dec(d^.h64.size, SizeOf(d^.h64.offset));
            end;
            SetString(d^.intName, s^.storedName, d^.h32.fileInfo.nameLen);
            NormalizeIntZipName(d^.intName);
            inc(writepos, info.localsize + Int64(info.f64.zzipSize));
          end;
          inc(fCount);
          inc(d);
        end;
        inc(s);
      end;
      // rewind to the position fitted for new files appending
      FileSeek64(h, writepos);
    finally
      R.Free;
    end;
  except
    FreeAndNil(fDest); // no FinalFlush over this file in Destroy
    raise;
  end
  else
    // we need to create a new .zip file
    Create(FileCreate(aFileName), aFileName);
end;

function TZipWrite.OnCreateFrom(const Entry: TZipReadEntry): boolean;
var
  i: PtrInt;
begin
  result := false;
  for i := 0 to length(fOnCreateFromFilesIgnore) - 1 do
    // case-insensitive even on POSIX (no AnsiCompareFileName)
    if SameTextS(Entry.zipName, fOnCreateFromFilesIgnore[i]) then
      exit;
  result := true;
end;

constructor TZipWrite.CreateFromIgnore(const aFileName: TFileName;
  const IgnoreZipFiles: array of TFileName; WorkingMem: QWord;
  const OnInfoProgress: TOnInfoProgress);
var
  i: PtrInt;
begin
  Create; // for proper SetZipNamePathDelim() call
  SetLength(fOnCreateFromFilesIgnore, length(IgnoreZipFiles));
  for i := 0 to high(IgnoreZipFiles) do
    fOnCreateFromFilesIgnore[i] := NormalizeZipName(IgnoreZipFiles[i]);
  CreateFrom(aFileName, WorkingMem, OnCreateFrom, OnInfoProgress);
  fOnCreateFromFilesIgnore := nil;
end;

procedure TZipWrite.SetEncryption(Value: TZipEncryption);
begin
  if ZipCryptClass[Value] = nil then
    ESynZip.RaiseUtf8('%.Encryption: % requires the mormot.crypt.zip unit',
      [self, ENCRYPTION_NAME[Value]]);
  fEncryption := Value;
end;

procedure TZipWrite.SetAe3Iterations(Value: cardinal);
begin
  if (Value <> 0) and
     ((Value < 320000) or (Value > 5000000) or
      (Value mod 10000 <> 0)) then
    ESynZip.RaiseUtf8('%.Ae3Iterations: invalid work factor %',
      [self, Value]);
  fAe3Iterations := Value;
end;

destructor TZipWrite.Destroy;
begin
  if fDest <> nil then
    FinalFlush; // write central directory to disk
  inherited Destroy;
  fCryptWriter.Free;
  if fDestOwned then
    fDest.Free;
end;

function TZipWrite.NextEntry: PZipWriteEntry;
begin
  if Count >= length(fEntry) then
    SetLength(fEntry, NextGrow(length(fEntry)));
  result := @fEntry[Count];
end;

function TZipWrite.NewEntry(method, crc32, fileage: cardinal): PZipWriteEntry;
begin
  result := NextEntry;
  FillCharFast(result^, SizeOf(result^), 0);
  result^.h32.fileInfo.zzipMethod := method;
  result^.h32.fileInfo.zcrc32 := crc32;
  if fileage = 0 then
    fileage := DateTimeToWindowsFileTime(Now); // current local timestamp
  result^.h32.fileInfo.zlastMod := fileage;
end;

function TZipWrite.WriteHeader(const zipName: TFileName): PtrInt;
begin
  with Entry[Count] do
  begin
    // caller should have set h64.zzipSize64/zfullSize64
    // and h32.zzipMethod/zcrc32/zlastMod - e.g. with NewEntry()
    h64.offset := QWord(fDest.Position) - fAppendOffset;
    if ForceZip64 or
       (h64.zzipSize  >= ZIP32_MAXSIZE) or
       (h64.zfullSize >= ZIP32_MAXSIZE) or
       (h64.offset    >= ZIP32_MAXSIZE) then
      // big files requires the zip64 format with h64 extra information
      include(flags, zweZip64);
    h32.SetVersion(zweZip64 in flags);
    if zweZip64 in flags then
    begin
      fNeedZip64 := true;
      h32.fileInfo.zzipSize  := ZIP32_MAXSIZE;
      h32.fileInfo.zfullSize := ZIP32_MAXSIZE;
      h32.fileInfo.extraLen  := SizeOf(h64) - SizeOf(h64.offset);
      h32.localHeadOff       := ZIP32_MAXSIZE;
      h64.zip64id := ZIP64_EXTRA_ID;
      h64.size    := SizeOf(h64.zzipSize) + SizeOf(h64.zfullSize);
    end
    else
    begin
      h32.fileInfo.zzipSize  := h64.zzipSize;
      h32.fileInfo.zfullSize := h64.zfullSize;
      h32.localHeadOff       := h64.offset;
      h32.fileInfo.extraLen  := 0; // AddFromZip() source may have something here
    end;
    if zweAes in flags then
      inc(h32.fileInfo.extraLen, SizeOf(TFileInfoExtra) + aes.size);
    {$ifdef UNICODE}
    if IsAnsiCompatibleW(pointer(zipName)) then
    {$else}
    if IsAnsiCompatible(zipName) then
    {$endif UNICODE}
      // ZIP should handle CP437 charset, but fails sometimes (e.g. Korean)
      intName := StringToAnsi7(zipName)
    else
    begin
      // safe UTF-8 file name encoding
      intName := StringToUtf8(zipName);
      include(flags, zweUtf8Name);
      h32.fileInfo.SetUtf8FileNameFlag;
    end;
    h32.fileInfo.nameLen := length(intName);
    NormalizeIntZipName(intName);
    result := WriteRawHeader;
  end;
end;

function TZipWrite.WriteRawHeader: PtrInt;
var
  P: PAnsiChar;
  tmp: TSynTempBuffer;
begin
  with Entry[Count] do
  begin
    P := tmp.Init(SizeOf(cardinal) +
      SizeOf(h32.fileInfo) + h32.fileInfo.nameLen + h32.fileInfo.extraLen);
    PCardinal(P)^ := FIRSTHEADER_SIGNATURE_INC;
    dec(PCardinal(P)^); // +1 to avoid finding it in the exe generated code
    inc(PCardinal(P));
    PFileInfo(P)^ := h32.fileInfo;
    inc(PFileInfo(P));
    MoveFast(pointer(intName)^, P^, h32.fileInfo.nameLen);
    if ByteScanIndex(pointer(P), h32.fileInfo.nameLen, ord(fZipNamePathDelimReversed)) >= 0 then
      ESynZip.RaiseUtf8('%.WriteRawHeader(%)', [self, intName]); // paranoid
    inc(P, h32.fileInfo.nameLen);
    if zweZip64 in flags then
    begin
      MoveFast(h64, P^, SizeOf(h64) - SizeOf(h64.offset));
      inc(P, SizeOf(h64) - SizeOf(h64.offset));
    end;
    if zweAes in flags then
      MoveFast(aes, P^, SizeOf(TFileInfoExtra) + aes.size);
    fDest.WriteBuffer(tmp.buf^, tmp.len); // write once to disk/stream
    result := tmp.Len; // returns the number of bytes written
    tmp.Done;
  end;
end;

function TZipWrite.WriteHeaderDest(const zipName: TFileName;
  Crc: cardinal): TStream;
var
  c: TZipCrypt;
  e: PZipWriteEntry;
  head: THash512;
begin
  result := fDest;
  if fPassword = '' then
  begin
    WriteHeader(zipName);
    exit;
  end;
  c := GetCrypt(AES_STRENGTH[fEncryption]);
  if c.AesStrength = 4 then
    if fAe3Iterations = 0 then
      c.AesIterations := 600000 // restore default AE-3 if previously customized
    else
      c.AesIterations := fAe3Iterations;
  e := @Entry[Count];
  e^.h32.fileInfo.flags := e^.h32.fileInfo.flags or FLAG_ENCRYPTED;
  inc(e^.h64.zzipSize, c.HeaderLen + c.TrailerLen);
  if c.AesStrength <> 0 then
  begin
    e^.aes.id := AES_EXTRA_ID;
    if c.AesStrength = 4 then
    begin
      // AE-3: 9 bytes of extra data and no unencrypted CRC32
      e^.aes.size := AES_EXTRA_SIZE_AE3;
      e^.aes.version := 3;
      e^.aes.strength := 3; // wire format uses AES-256 strength 3
      e^.aes.iterations := c.AesIterations div 10000;
      e^.h32.fileInfo.zcrc32 := 0;
    end
    else
    begin
      e^.aes.size := AES_EXTRA_SIZE;
      if e^.h64.zfullSize >= 20 then
        // follow WinZip 11: use AE-1 for files >= 20 bytes
        e^.aes.version := 1
      else
      begin
        // AE-2 prevents CRC-based plaintext disclosure on tiny files
        e^.aes.version := 2;
        e^.h32.fileInfo.zcrc32 := 0;
      end;
      e^.aes.strength := c.AesStrength;
    end;
    e^.aes.vendor := AES_VENDOR;
    e^.aes.method := e^.h32.fileInfo.zzipMethod;
    e^.h32.fileInfo.zzipMethod := Z_AES;
    include(e^.flags, zweAes);
  end;
  WriteHeader(zipName);
  c.EncryptInit(fPassword, Crc, @head);
  fDest.WriteBuffer(head, c.HeaderLen);
  if fCryptWriter = nil then
    fCryptWriter := TZipCryptWriter.Create;
  TZipCryptWriter(fCryptWriter).fDest := fDest;
  TZipCryptWriter(fCryptWriter).fCrypt := c;
  result := fCryptWriter;
end;

procedure TZipWrite.WriteTrailer(Dest: TStream);
var
  trailer: TTemp64;
begin
  if (Dest = fDest) or
     (fCrypt.TrailerLen = 0) then
    exit;
  fCrypt.EncryptDone(@trailer);
  fDest.WriteBuffer(trailer, fCrypt.TrailerLen);
end;

procedure TZipWrite.AddDeflated(const aZipName: TFileName;
  Buf: pointer; Size: PtrInt; CompressLevel: integer; FileAge: integer);
var
  e: PZipWriteEntry;
  crc: cardinal;
  dest: TStream;
  tmp: TSynTempBuffer;
begin
  if self = nil then
    exit;
  if (Size < ZIP_MINSIZE_DEFLATE) or
     IsContentCompressed(Buf, Size)  then
  begin
    AddStored(aZipName, Buf, Size, FileAge);
    exit;
  end;
  // may call libdeflate_crc32 / libdeflate_deflate_compress
  crc := mormot.lib.z.crc32(0, Buf, Size);
  e := NewEntry(Z_DEFLATED, crc, FileAge);
  e^.h64.zfullSize := Size;
  fOnProgressStep := zwsWriteMem;
  InfoStart(Size, 'Deflate ', aZipName);
  tmp.Init(zlibCompressMax(Size));
  try
    tmp.len := CompressMem(Buf, tmp.buf, Size, tmp.len, CompressLevel);
    e^.h64.zzipSize := tmp.len;
    dest := WriteHeaderDest(aZipName, crc);
    dest.WriteBuffer(tmp.buf^, tmp.len);
    WriteTrailer(dest);
    inc(fCount);
  finally
    tmp.Done;
  end;
  if fInfo.ExpectedSize <> 0 then
    fInfo.DoAfter(self, Size);
end;

procedure TZipWrite.AddStored(const aZipName: TFileName;
  Buf: pointer; Size: PtrInt; FileAge: integer);
var
  crc: cardinal;
  dest: TStream;
begin
  if self = nil then
    exit;
  fOnProgressStep := zwsWriteMem;
  InfoStart(Size, 'Store ', aZipName);
  crc := mormot.lib.z.crc32(0, Buf, Size); // may call libdeflate_crc32
  with NewEntry(Z_STORED, crc, FileAge)^ do
  begin
    h64.zfullSize := Size;
    h64.zzipSize := Size;
    dest := WriteHeaderDest(aZipName, crc);
    dest.WriteBuffer(Buf^, Size); // write stored data
    WriteTrailer(dest);
    inc(fCount);
  end;
  if fInfo.ExpectedSize <> 0 then
    fInfo.DoAfter(self, Size);
end;

procedure TZipWrite.AddStored(const aFileName: TFileName;
  RemovePath: boolean; ZipName: TFileName);
begin
  AddDeflated(aFileName, RemovePath, {level=} -1, ZipName);
end;

procedure TZipWrite.AddEmptyFolder(const aZipName: TFileName; FileAge: integer);
begin
  NewEntry(Z_STORED, {crc32=}0, FileAge); // crc32 of no data is 0
  WriteHeader(aZipName); // no data to write nor any fInfo progress to notify
  inc(fCount);
end;

function FileCrc32(f: THandle; size: QWord; const tmp: RawByteString;
  const fn: TFileName): cardinal;
var
  len: PtrInt;
begin
  result := 0;
  while size <> 0 do
  begin
    len := FileRead(f, pointer(tmp)^, length(tmp));
    if len <= 0 then
      ESynZip.RaiseUtf8('FileCrc32: failed to read % [%]', [fn, GetLastError]);
    result := mormot.lib.z.crc32(result, pointer(tmp), len);
    dec(size, len);
  end;
  FileSeek64(f, 0);
end;

procedure TZipWrite.AddDeflated(const aFileName: TFileName;
  RemovePath: boolean; CompressLevel: integer; ZipName: TFileName);
var
  f: THandle;
  headerpos, datapos, newpos, todo, len: QWord;
  met, age, crc: cardinal;
  deflate: TSynZipCompressor;
  dest: TStream;
  tmp: RawByteString;
begin
  if self = nil then
    exit;
  // compute the name inside the .zip if not specified
  if ZipName = '' then
    if RemovePath then
      ZipName := ExtractFileName(aFileName) // no path = normalized for sure
    else
      ZipName := NormalizeZipName(aFileName);
  // open the input file
  f := FileOpen(aFileName, fmOpenReadShared);
  if ValidHandle(f) then
    try
      // retrieve file size and date
      todo := FileSize(f);
      age := FileAgeToWindowsTime(f); // stored in 32-bit DOS format
      // check if the file should be stored or use libdeflate
      met := Z_DEFLATED;
      if (CompressLevel < 0) or
         (todo < ZIP_MINSIZE_DEFLATE) then
        met := Z_STORED; // tiny file, or called from AddStored()
      {$ifdef LIBDEFLATESTATIC}
      // libdeflate is much faster than zlib, but its API expects only buffers
      if (met = Z_DEFLATED) and
         (Int64(todo) <= LIBDEFLATE_MAXSIZE) then
      begin
        // files up to 64MB/128MB will be loaded into memory and call libdeflate
        pointer(tmp) := FastNewString(todo);
        if not FileReadAll(f, pointer(tmp), todo) then
          ESynZip.RaiseUtf8('%.AddDeflated: failed to read % [%]',
            [self, aFileName, GetLastError]);
        AddDeflated(ZipName, pointer(tmp), todo, CompressLevel, age);
        exit;
      end;
      // bigger/stored files will fallback to zlib streaming methods
      {$endif LIBDEFLATESTATIC}
      // prepare new entry and write initial version of the local file header
      fOnProgressStep := zwsWriteFile;
      InfoStart(todo, 'Deflate ', ZipName);
      len := 1 shl 20;
      if todo < len then
        len := todo;
      pointer(tmp) := FastNewString(len); // 1MB temporary chunk for reading
      crc := 0;
      if (fPassword <> '') and
         (fEncryption = zeZipCrypto) then
        // the ZipCrypto header requires the crc32 before any data is written
        crc := FileCrc32(f, todo, tmp, aFileName);
      with NewEntry(met, 0, age)^ do
      begin
        h64.zfullSize := todo;
        if met = Z_STORED then
          h64.zzipSize := todo
        else
          h64.zzipSize := zlibCompressMax(todo);
        headerpos := fDest.Position;
        dest := WriteHeaderDest(ZipName, crc);
        // append the stored/deflated data using TSynZipCompressor stream
        datapos := fDest.Position;
        if dest <> fDest then
          dec(datapos, fCrypt.HeaderLen); // for the final assert() below
        deflate := nil;
        if met = Z_DEFLATED then
          deflate := TSynZipCompressor.Create(dest, CompressLevel, szcfRaw);
        try
          while todo <> 0 do
          begin
            len := FileRead(f, pointer(tmp)^, length(tmp));
            if integer(len) <= 0 then
              ESynZip.RaiseUtf8('%.AddDeflated: failed to read % [%]',
                [self, aFileName, GetLastError]);
            if deflate = nil then
            begin
              h32.fileInfo.zcrc32 := // manual (libdeflate) crc computation
                mormot.lib.z.crc32(h32.fileInfo.zcrc32, pointer(tmp), len);
              dest.WriteBuffer(pointer(tmp)^, len);   // store
            end
            else
              deflate.WriteBuffer(pointer(tmp)^, len); // crc and compress
            if fInfo.ExpectedSize <> 0 then
              fInfo.DoAfter(self, len);
            dec(todo, len);
          end;
          if deflate <> nil then
          begin
            deflate.Flush;
            if deflate.SizeIn <> h64.zfullSize then
              ESynZip.RaiseUtf8('%.AddDeflated: failed to deflate %',
                [self, aFileName]);
            h64.zzipSize := deflate.SizeOut;
            if dest <> fDest then
              inc(h64.zzipSize, fCrypt.HeaderLen + fCrypt.TrailerLen);
            h32.fileInfo.zcrc32 := deflate.CRC;
          end;
          if dest <> fDest then
          begin
            WriteTrailer(dest);
            if zweAes in flags then
            begin
              if aes.version in [2, 3] then // AE-2/3 never store a CRC32
                h32.fileInfo.zcrc32 := 0;
            end
            else if h32.fileInfo.zcrc32 <> crc then
              ESynZip.RaiseUtf8('%.AddDeflated: % modified during process',
                [self, aFileName]);
          end;
          if not (zweZip64 in flags) then
            h32.fileInfo.zzipSize := h64.zzipSize; // zip64 store ZIP32_MAXSIZE
        finally
          deflate.Free;
        end;
        // overwrite the local file header with the exact values
        newpos := fDest.Position;
        fDest.Seek(headerpos, soBeginning);
        WriteRawHeader;
        assert(QWord(fDest.Position) = datapos);
        fDest.Seek(newpos, soBeginning);
      end;
      inc(fCount);
    finally
      FileClose(f);
    end;
end;

type
  TZipWriteCompressor = class(TSynZipCompressor)
  protected
    fHeaderPos: Int64;
    fOwner: TZipWrite;
  public
    destructor Destroy; override;
  end;

destructor TZipWriteCompressor.Destroy;
var
  newpos: Int64;
begin
  // flush output compression buffers
  inherited Destroy;
  if fOwner = nil then // paranoid: if Create() failed
    exit;
  // set final zip entry state
  with fOwner.Entry[fOwner.Count] do
  begin
    if fDestStream <> fOwner.fDest then
    begin
      fOwner.WriteTrailer(fDestStream);
      inc(fSizeOut, fOwner.fCrypt.HeaderLen + fOwner.fCrypt.TrailerLen);
    end;
    if not (zweZip64 in flags) then
    begin
      if (fSizeIn shr 32 <> 0) or
         (fSizeOut shr 32 <> 0) then
        ESynZip.RaiseUtf8(
          '%.AddDeflatedStream: too much data in % - try ForceZip64=true',
          [fOwner, intName]);
      h32.fileInfo.zfullSize := fSizeIn; // zip64 store ZIP32_MAXSIZE here
      h32.fileInfo.zzipSize  := fSizeOut;
    end;
    if zweAes in flags then
      if aes.version = 3 then
        h32.fileInfo.zcrc32 := 0 // AE-3 never includes a ZIP CRC32
      else if fSizeIn >= 20 then
      begin
        // follow WinZip 11 behavior: favor AE-1 with crc
        aes.version := 1; // AE-1
        h32.fileInfo.zcrc32 := fCrc;
      end
      else
      begin
        aes.version := 2; // AE-2 for smallest files
        h32.fileInfo.zcrc32 := 0;
      end
    else
      h32.fileInfo.zcrc32 := fCrc;
    h64.zfullSize := fSizeIn; // h64 is always set
    h64.zzipSize := fSizeOut;
  end;
  // overwrite the local file header with the final values
  newpos := fOwner.fDest.Position;
  fOwner.fDest.Seek(fHeaderPos, soBeginning);
  fOwner.WriteRawHeader;
  fOwner.fDest.Seek(newpos, soBeginning);
  inc(fOwner.fCount);
end;

function TZipWrite.AddDeflatedStream(const aZipName: TFileName;
  FileAge, CompressLevel: integer): TStream;
var
  headerpos: Int64;
begin
  if (fPassword <> '') and
     (fEncryption = zeZipCrypto) then
    // the ZipCrypto header requires the crc32 before any data is written
    ESynZip.RaiseUtf8('%.AddDeflatedStream(%) does not support ZipCrypto',
      [self, aZipName]);
  if CompressLevel <= 0 then
    CompressLevel := 0; // store
  // create the new entry - level 0 still emits raw deflate (stored) blocks
  NewEntry(Z_DEFLATED, 0, FileAge);
  headerpos := fDest.Position;
  // initialize the compression stream
  result := TZipWriteCompressor.Create(
    WriteHeaderDest(aZipName, 0), CompressLevel, szcfRaw);
  TZipWriteCompressor(result).fHeaderPos := headerpos;
  TZipWriteCompressor(result).fOwner := self;
  // caller now makes TZipWriteCompressor.Write then TZipWriteCompressor.Free
end;

// note: TDirectoryBrowser is not easy to use here due to IncludeVoidFolders
// and the nested zip names generation

function TZipWrite.AddFolder(const FolderName: TFileName;
  const Mask: TFileName; Recursive: boolean; CompressLevel: integer;
  const OnAdd: TOnZipWriteAdd; IncludeVoidFolders: boolean;
  ZipFolder: TFileName): integer;

  function RecursiveAdd(const fileDir, zipDir: TFileName): integer;
  var
    f: TSearchRec;
    cl: integer;
    zf, zn: TFileName;
  begin
    result := 0;
    if Recursive then
      if FindFirst(fileDir + FILES_ALL, faDirectory, f) = 0 then
      begin
        repeat
          if SearchRecValidFolder(f) then
          begin
            zf := zipDir + f.Name + fZipNamePathDelimString;
            inc(result, RecursiveAdd(fileDir + f.Name + PathDelim, zf));
          end;
        until FindNext(f) <> 0;
        FindClose(f);
      end;
    if FindFirst(fileDir + Mask, faAnyfile - faDirectory, f) = 0 then
    begin
      repeat
        if SearchRecValidFile(f) then
        begin
          cl := CompressLevel;
          zf := zipDir;
          zn := f.Name;
          if (not Assigned(OnAdd)) or
             OnAdd(fileDir, f.Name, cl, zf, zn) then
          begin
            AddDeflated(fileDir + f.Name, {removepath=}false, cl, zf + zn);
            inc(result);
          end;
        end;
      until FindNext(f) <> 0;
      FindClose(f);
    end;
    if IncludeVoidFolders and
       (zipDir <> '') and
       (result = 0) and
       (Mask = FILES_ALL) then
    begin
      AddEmptyFolder(zipDir, SearchRecToWindowsTime(f));
      inc(result);
    end;
  end;

begin
  if ZipFolder <> '' then
    ZipFolder:= IncludeTrailingPathDelimiter(ZipFolder);
  result := RecursiveAdd(IncludeTrailingPathDelimiter(FolderName), ZipFolder);
end;

procedure TZipWrite.AddFiles(const aFiles: array of TFileName;
  RemovePath: boolean; CompressLevel: integer);
var
  i: PtrInt;
begin
  for i := 0 to high(aFiles) do
    AddDeflated(aFiles[i], RemovePath, CompressLevel);
end;

procedure TZipWrite.AddFromZip(ZipSource: TZipRead; ZipEntry: integer);
var
  local: TLocalFileHeader;
  z: PZipReadEntry;
begin
  if (self <> nil) and
     (ZipSource <> nil) and
     (cardinal(ZipEntry) < cardinal(ZipSource.Count)) then
    with NextEntry^ do
    begin
      // retrieve file information, as expected by WriteHeader()
      z := @ZipSource.Entry[ZipEntry];
      if (z^.dir64 = nil) and
         (h32.fileInfo.flags and FLAG_DATADESCRIPTOR <> 0) then
        ESynZip.RaiseUtf8('%.AddFromZip failed on %: unexpected ' +
          'FLAG_DATADESCRIPTOR (MacOS) format', [self, z^.zipName]);
      h32 := z^.dir^;
      h64:= z^.fileinfo; // from TZipRead.Create()
      flags := [];
      if z^.aes <> nil then
      begin
        FillCharFast(aes, SizeOf(aes), 0);
        MoveFast(z^.aes^, aes, SizeOf(TFileInfoExtra) + z^.aes^.size);
        include(flags, zweAes);
      end;
      // append new header and file content
      fOnProgressStep := zwsWriteFile;
      InfoStart(h64.zzipSize, 'Add ', z^.zipName);
      WriteHeader(z^.zipName);
      if h64.zzipSize <> 0 then
        if z^.local = nil then
        begin
          local.LoadAndDataSeek(ZipSource.fSource, z^.fileinfo.offset);
          fDest.CopyFrom(ZipSource.fSource, h64.zzipSize);
        end
        else
          fDest.WriteBuffer(z^.local^.Data^, h64.zzipSize);
      if fInfo.ExpectedSize <> 0 then
        fInfo.DoAfter(self, h64.zzipSize);
      inc(fCount);
    end;
end;

procedure TZipWrite.Append(const Content: RawByteString);
begin
  if (self = nil) or
     (Count <> 0) then
    ESynZip.RaiseU('TZipWrite.Append: invalid call');
  inc(fAppendOffset, length(Content));
  fDest.WriteBuffer(pointer(Content)^, length(Content));
end;

procedure TZipWrite.FinalFlush;
var
  lh: TLastHeader;
  lh64: TLastHeader64;
  loc64: TLocator64;
  tmp: RawByteString; // efficient single write of all central directory
  P: PAnsiChar;
  i: PtrInt;
begin
  FillcharFast(lh, SizeOf(lh), 0);
  lh.signature := LASTHEADER_SIGNATURE_INC;
  dec(lh.signature); // +1 to avoid finding it in the exe
  FillcharFast(lh64, SizeOf(lh64), 0);
  lh64.headerOffset := QWord(fDest.Position) - fAppendOffset;
  lh64.headerSize := SizeOf(TFileHeader) * Count;
  for i := 0 to Count - 1 do
    with Entry[i] do
    begin
      inc(lh64.headerSize, h32.fileInfo.nameLen);
      if zweZip64 in flags then
      begin
        // zip64 directory header contains an additional 64-bit offset
        inc(h32.fileInfo.extraLen, SizeOf(h64.offset));
        inc(h64.size, SizeOf(h64.offset));
        inc(lh64.headerSize, SizeOf(h64));
      end;
      if zweAes in flags then
        inc(lh64.headerSize, SizeOf(TFileInfoExtra) + aes.size);
    end;
  P := FastNewString(lh64.headerSize + SizeOf(lh) + SizeOf(lh64) + SizeOf(loc64));
  pointer(tmp) := P;
  for i := 0 to Count - 1 do
    with Entry[i] do
    begin
      PFileHeader(P)^ := h32;
      inc(PFileHeader(P));
      MoveFast(pointer(IntName)^, P^, h32.fileInfo.nameLen);
      inc(P, h32.fileInfo.nameLen);
      if zweZip64 in flags then
      begin
        MoveFast(h64, P^, SizeOf(h64));
        inc(P, SizeOf(h64));
      end;
      if zweAes in flags then
      begin
        MoveFast(aes, P^, SizeOf(TFileInfoExtra) + aes.size);
        inc(P, SizeOf(TFileInfoExtra) + aes.size);
      end;
    end;
  assert(P - pointer(tmp) = lh64.headerSize);
  if fNeedZip64 or
     (Count >= ZIP32_MAXFILE) or
     (lh64.headerOffset >= ZIP32_MAXSIZE) then
  begin
    // need zip64 format to store more than 65534 files or more than 2GB
    lh64.signature := LASTHEADER64_SIGNATURE_INC;
    dec(lh64.Signature);
    lh64.recordsize := SizeOf(lh64) - SizeOf(lh64.signature) - SizeOf(lh64.recordsize);
    lh64.madeBy := ZIP_VERSION[{zip64=}true];
    lh64.neededVersion := ToByte(lh64.madeBy);
    lh64.thisFiles := Count;
    lh64.totalFiles := Count;
    loc64.signature := LASTHEADERLOCATOR64_SIGNATURE_INC;
    dec(loc64.signature);
    loc64.thisDisk := 0;
    loc64.headerOffset := lh64.headerOffset + lh64.headerSize; // lh64 offset
    loc64.totalDisks := 1;
    MoveFast(lh64, P^, SizeOf(lh64));
    inc(P, SizeOf(lh64));
    MoveFast(loc64, P^, SizeOf(loc64));
    inc(P, SizeOf(loc64));
    lh.thisFiles    := ZIP32_MAXFILE;
    lh.totalFiles   := ZIP32_MAXFILE;
    lh.headerSize   := ZIP32_MAXSIZE;
    lh.headerOffset := ZIP32_MAXSIZE;
  end
  else
  begin
    // regular .zip format
    lh.thisFiles := Count;
    lh.totalFiles := Count;
    lh.headerSize := lh64.headerSize;
    lh.headerOffset := lh64.headerOffset;
  end;
  PLastHeader(P)^ := lh;
  inc(PLastHeader(P));
  fDest.WriteBuffer(pointer(tmp)^, P - pointer(tmp)); // write at once to fDest
  fDest.Size := fDest.Position; // files need to be truncated
end;

function FindZipStart(P: pointer; Last: PtrInt = 0): PtrInt;
begin
  for result := 0 to Last do
  begin
    // we need to check more than the signature because of false positives
    case PCardinal(P)^ + 1 of
      FIRSTHEADER_SIGNATURE_INC:
        with PLocalFileHeader(P)^.fileInfo do
          if (ToByte(neededVersion) in [10, 20, 45, 51]) and // 51 = AES
             (zzipMethod in [Z_STORED, Z_DEFLATED, Z_AES]) and
             (nameLen  < ZIP_MAXNAMELEN) and
             (extraLen < ZIP_MAXNAMELEN) then // e.g. UNICODEPATH_EXTRA_ID
            exit;
      LASTHEADER_SIGNATURE_INC:
        if PInt64(@PLastHeader(P)^.totalFiles)^ = 0 then // *Disk=0
          exit;
    end;
    inc(PByte(P));
  end;
  result := -1;
end;

function LocateEndCentralDirectory(BufZip: PByteArray; Size: PtrInt;
  Offset: Int64; out head64: PLastHeader64): PLastHeader;
var
  loc64: PLocator64;
  min: PtrUInt;
begin
  // search for the PK#5#6 marker in trailing 64KB (comment size)
  result := @BufZip[Size - SizeOf(TLastHeader)];
  min := PtrUInt(@BufZip[MaxPtrInt(0, Size - 65536)]);
  while PtrUInt(result) >= min do
  begin
    if result^.signature + 1 = LASTHEADER_SIGNATURE_INC then
    begin
      if (result^.thisFiles    = ZIP32_MAXFILE) or
         (result^.totalFiles   = ZIP32_MAXFILE) or
         (result^.headerSize   = ZIP32_MAXSIZE) or
         (result^.headerOffset = ZIP32_MAXSIZE) then
      begin
        // validate zip64 locator, stored just before this 32-bit TLastHeader
        loc64 := pointer(result);
        dec(loc64);
        if (PtrUInt(loc64) < PtrUInt(BufZip)) or
           (loc64^.signature + 1 <> LASTHEADERLOCATOR64_SIGNATURE_INC) or
           (loc64^.headerOffset + SizeOf({%H-}head64^) >= QWord(Offset + Size)) then
          break;
        // validate zip64 last header, stored before the zip64 locator
        head64 := @BufZip[loc64^.headerOffset - QWord(Offset)];
        if head64^.signature + 1 <> LASTHEADER64_SIGNATURE_INC then
          break;
      end
      else
        // regular zip 2.0 trailer
        head64 := nil;
      exit;
    end;
    dec(PByte(result)); // search backward
  end;
  result := nil;
end;


{ TZipReadEntry }

function TZipReadEntry.HasCrc: boolean;
begin
  result := (aes = nil) or
            (aes^.version = 1); // WinZip AE-2/3 stores no crc32
end;


{ TZipRead }

function IsAscii7(P: PAnsiChar; rev, new: AnsiChar): boolean;
begin
  result := true;
  repeat
    if P^ = rev then // normalize path delimiter
      P^ := new
    else if P^ > #127 then
      result := false; // this file name requires some decoding
    inc(P);
  until P^ = #0;
end;

procedure TZipRead.LocateCentralDirectory(BufZip: PByteArray; Size: PtrInt;
  Offset: Int64);
var
  lh32: PLastHeader;
  lh64: PLastHeader64;
begin
  lh32 := nil;
  lh64 := nil;
  if (BufZip <> nil) and
     (Size >= SizeOf(TLastHeader)) then
    lh32 := LocateEndCentralDirectory(BufZip, Size, Offset, lh64);
  if lh32 = nil then
    ESynZip.RaiseUtf8(
      '%.Create(%): zip trailer signature not found', [self, fFileName]);
  if lh64 <> nil then
  begin
    fCentralDirectoryOffset     := lh64^.headerOffset;
    fCentralDirectoryTotalFiles := lh64^.totalFiles;
  end
  else
  begin
    fCentralDirectoryOffset     := lh32^.headerOffset;
    fCentralDirectoryTotalFiles := lh32^.totalFiles;
  end;
end;

constructor TZipRead.Create(BufZip: PByteArray; Size: PtrInt; Offset: Int64);
var
  h, hnext: PFileHeader;
  extraname: PFileInfoExtraName;
  e, prev: PZipReadEntry;
  i, needed: PtrInt;
  p64: PQWord;
  tmp: RawByteString;
begin
  Create;
  // locate the central directory in the zip trailer, potentially in zip64 format
  if fCentralDirectoryOffset = 0 then // if not already searched
  begin
    LocateCentralDirectory(BufZip, Size, Offset);
    if (fCentralDirectoryOffset < Offset) or
       ((fCentralDirectoryTotalFiles <> 0) and
        (fCentralDirectoryOffset +
         (fCentralDirectoryTotalFiles * SizeOf(TFileHeader)) > Offset + Size)) then
      ESynZip.RaiseUtf8('%.Create(BufZip): corrupted Central Directory ' +
        'or truncated Size=% for % files (Offset=%) %', [self,
        Size, fCentralDirectoryTotalFiles, fCentralDirectoryOffset]);
  end;
  if fCentralDirectoryTotalFiles = 0 then
    exit; // a void .zip file has no central directory nor any file header
  fCentralDirectory := @BufZip[fCentralDirectoryOffset - Offset];
  // parse the central directory into Entry[]
  SetLength(fEntry, fCentralDirectoryTotalFiles);
  e := pointer(fEntry);
  prev := nil;
  h := fCentralDirectory;
  for i := 1 to fCentralDirectoryTotalFiles do
  begin
    // validate this entry header
    if (PtrUInt(h) + SizeOf(TFileHeader) >= PtrUInt(@BufZip[Size])) or
       (h^.signature + 1 <> ENTRY_SIGNATURE_INC) or
       (h^.fileInfo.nameLen = 0) then
      ESynZip.RaiseUtf8('%.Create: corrupted file header #%/% %',
        [self, i, fCentralDirectoryTotalFiles, fFileName]);
    hnext := pointer(PtrUInt(h) + SizeOf(h^) + h^.fileInfo.NameLen +
      h^.fileInfo.extraLen + h^.commentLen);
    if PtrUInt(hnext) >= PtrUInt(@BufZip[Size]) then
      ESynZip.RaiseUtf8('%.Create: corrupted header in %', [self, fFileName]);
    // retrieve the entry file name with proper Unicode/UTF-8 support
    e^.dir := h;
    e^.storedName := PAnsiChar(h) + SizeOf(h^);
    SetString(tmp, e^.storedName, h^.fileInfo.nameLen); // better for FPC
    if IsAscii7(pointer(tmp), fZipNamePathDelimReversed, fZipNamePathDelim) then
      // plain ASCII file name needs no conversion
      Ansi7ToString(tmp, string(e^.zipName))
    else
    begin
      extraname := h^.LocateExtra(UNICODEPATH_EXTRA_ID);
      if extraname <> nil then
        if extraname^.size < 5 then // at least version + nameCrc
          ESynZip.RaiseUtf8('%.Create: truncated Unicode Path extra in %',
            [self, fFileName])
        else if (extraname^.version <> 1) or
                (extraname^.nameCrc32 <>
                   mormot.lib.z.crc32(0, e^.storedName, h^.fileInfo.nameLen)) or
                (extraname^.size = 5) then
          extraname := nil; // skip unsupported/stale Unicode Path metadata
      if extraname <> nil then
      begin
        // unicode path stored in file info extra block
        SetString(tmp, PAnsiChar(@extraname.utf8Name), extraname.size - 5);
        Utf8ToFileName(tmp, e^.zipName)
      end
      else if h^.fileInfo.GetUtf8FileNameFlag or
              IsValidUtf8Small(tmp) then
        // flag let decode UTF-8 file name into native string/TFileName type
        // also detects UTF-8/Ascii7 without the flag (e.g. from POSIX zippers)
        Utf8ToFileName(tmp, e^.zipName)
      else
        // fallback to legacy Windows-OEM-CP437 encoding
        e^.zipName := AnsiToString(tmp, CP_437);
    end;
    // validate entry
    if h^.fileInfo.zZipMethod = Z_AES then
    begin
      // WinZip AES encryption: actual method is stored in the extra field
      e^.aes := h^.LocateExtra(AES_EXTRA_ID);
      if (e^.aes = nil) or
         (h^.fileInfo.flags and FLAG_ENCRYPTED = 0) then
        ESynZip.RaiseUtf8('%.Create: invalid AES header for %',
          [self, e^.zipName]);
      if (e^.aes^.vendor <> AES_VENDOR) or
         not (e^.aes^.method in [Z_STORED, Z_DEFLATED]) then
        ESynZip.RaiseUtf8('%.Create: unsupported AES format for %',
          [self, e^.zipName]);
      if e^.aes^.version = 3 then
      begin
        // Check size before reading AE-3-only iterations (absent from AE-1/2).
        if (e^.aes^.size <> AES_EXTRA_SIZE_AE3) or
           (e^.aes^.strength <> 3) or
           // bound KDF work when archives are supplied by untrusted parties
           (e^.aes^.iterations < 32) or
           (e^.aes^.iterations > 500) then
          ESynZip.RaiseUtf8('%.Create: unsupported AES-3 format for %',
            [self, e^.zipName]);
      end
      else if not (e^.aes^.version in [1, 2]) or
              (e^.aes^.size <> AES_EXTRA_SIZE) or
              not (e^.aes^.strength in [1 .. 3]) then
        ESynZip.RaiseUtf8('%.Create: unsupported AES format for %',
          [self, e^.zipName]);
    end
    else if not (h^.fileInfo.zZipMethod in [Z_STORED, Z_DEFLATED]) and
       not IsFolder(e^.zipName) then
      ESynZip.RaiseUtf8('%.Create: Unsupported zipmethod % for % in %',
        [self, h^.fileInfo.zZipMethod, e^.zipName, fFileName]);
    // proper zip64 support
    needed := 0;
    { TFileInfoExtra64 is the layout of the zip64 extended info "extra" block.
      If one of the size or offset fields in the Local or Central directory
      record is too small to hold the required data, a zip64 extended information
      record is created. The order of the fields in the zip64 extended information
      record is fixed, but the fields **MUST only appear** if the corresponding
      Local or Central directory record field is set to 0xFFFF or 0xFFFFFFFF. }
    if h^.fileInfo.zfullSize = ZIP32_MAXSIZE then
      inc(needed, SizeOf(QWord));
    if h^.fileInfo.zzipSize = ZIP32_MAXSIZE then
      inc(needed, SizeOf(QWord));
    if h^.localHeadOff = ZIP32_MAXSIZE then
      inc(needed, SizeOf(QWord));
    if needed <> 0 then
    begin
      if not h^.fileInfo.IsZip64 then
        ESynZip.RaiseUtf8('%.Create: zip64 version % error for % in %',
          [self, ToByte(h^.fileInfo.neededVersion), e^.zipName, fFileName]);
      e^.dir64 := h^.LocateExtra(ZIP64_EXTRA_ID);
      if e^.dir64 = nil then
        ESynZip.RaiseUtf8('%.Create: zip64 extra not found for % in %',
          [self, e^.zipName, fFileName]);
      if e^.dir64^.size < needed then
        ESynZip.RaiseUtf8('%.Create: zip64 truncated extra (% < %) for %',
          [self, e^.dir64^.size, needed, e^.zipName]);
      e^.fileinfo.zip64id := ZIP64_EXTRA_ID;
      e^.fileinfo.size := 3 * SizeOf(QWord);
    end;
    p64 := nil;
    if e^.dir64 <> nil then
      p64 := @e^.dir64^.zfullSize;
    if e^.dir^.fileInfo.zfullSize = ZIP32_MAXSIZE then
    begin
      if e^.dir64 = nil then // also ensure
        ESynZip.RaiseUtf8('%.Create: zip64 FullSize format error for % in %',
          [self, e^.zipName, fFileName]);
      e^.fileinfo.zfullSize := p64^;
      inc(p64); // go to the next field
    end
    else
      e^.fileinfo.zfullSize := e^.dir^.fileInfo.zfullSize;
    if e^.dir^.fileInfo.zzipSize = ZIP32_MAXSIZE then
    begin
      if e^.dir64 = nil then
        ESynZip.RaiseUtf8('%.Create: zip64 ZipSize format error for % in %',
          [self, e^.zipName, fFileName]);
      e^.fileinfo.zzipSize := p64^;
      inc(p64);
    end
    else
      e^.fileinfo.zzipSize := e^.dir^.fileInfo.zzipSize;
    if e^.dir^.localHeadOff = ZIP32_MAXSIZE then
      if e^.dir64 = nil then
        ESynZip.RaiseUtf8('%.Create: zip64 LocalHeadOff format error for % in %',
          [self, e^.zipName, fFileName])
      else
        e^.fileinfo.offset := p64^
    else
      e^.fileinfo.offset := e^.dir^.localHeadOff;
    // prepare for direct in-memory access, if possible
    if e^.fileinfo.offset >= QWord(Offset) then
    begin
      // check size metadata against actual file layout
      if (Size < SizeOf(TLocalFileHeader)) or
         (e^.fileinfo.offset >= QWord(fCentralDirectoryOffset)) then
        ESynZip.RaiseUtf8('%.Create: invalid local offset', [self]);
      if e^.fileinfo.offset - QWord(Offset) >
         QWord(Size - SizeOf(TLocalFileHeader)) then
        ESynZip.RaiseUtf8('%.Create: truncated local header', [self]);
      // we can unzip directly from the existing memory buffer: store pointer
      e^.local := @BufZip[Int64(e^.fileinfo.offset) - Offset];
      with e^.local^.fileInfo do
        if flags and (FLAG_DATADESCRIPTOR or FLAG_ENCRYPTED) =
             FLAG_DATADESCRIPTOR then
          // crc+sizes in "data descriptor" -> call RetrieveFileInfo()
          // (Info-ZIP also writes the sizes for encrypted entries)
          if (zcrc32 <> 0) or
             ((zzipSize <> 0) and
              not (IsZip64 and (zzipSize = ZIP32_MAXSIZE))) or
             ((zfullSize <> 0) and
              not (IsZip64 and (zfullSize = ZIP32_MAXSIZE))) then
            ESynZip.RaiseUtf8('%.Create: FLAG_DATADESCRIPTOR (MacOS) with ' +
              'sizes for % %', [self, e^.zipName, fFileName]);
      if prev <> nil then
        prev^.nextlocal := e^.local;
    end;
    if prev <> nil then
      prev^.nextlocaloffs := e^.fileinfo.offset;
    prev := e;
    // add file (or folder) to Entry[]
    inc(fCount);
    inc(e);
    h := hnext;
  end;
  if prev <> nil then
  begin
    prev^.nextlocaloffs := fCentralDirectoryOffset; // last file backward search
    if prev^.local <> nil then
      // the central directory is in memory and follows the last file data:
      // allow SearchFromDataDescriptor() to work without any fSource
      prev^.nextlocal := pointer(fCentralDirectory);
  end;
  if fCount = 0 then
    fEntry := nil
  else if fCount <> fCentralDirectoryTotalFiles then
    DynArrayFakeLength(fEntry, fCount); // so that length(Entry)=Count 
end;

constructor TZipRead.Create(Instance: TLibHandle;
  const ResName: string; ResType: PChar);
// resources are memory maps of the executable -> direct access
begin
  if fResource.Open(PChar(ResName), ResType, Instance) then
    // warning: resources size may be aligned rounded up -> handled in Create()
    Create(fResource.Buffer, fResource.Size);
end;

constructor TZipRead.Create(aFile: THandle;
  ZipStartOffset, Size, WorkingMem: QWord; DontReleaseHandle: boolean);
var
  read, i: PtrInt;
  P: PByteArray;
  local: TLocalFileHeader;
  centraldirsize: Int64;
begin
  // initialize source stream - released (possibly with handle) on ESynZip below
  if not ValidHandle(aFile) then
    exit;
  fSource := TFileStreamEx.CreateFromHandle(aFile, fFileName, DontReleaseHandle);
  // prepare the internal buffer - contains at least the central directory
  if Size = 0 then
    Size := FileSize(aFile);
  if Size < WorkingMem then
    WorkingMem := Size; // up to 1MB by default
  if WorkingMem < SizeOf(TLastHeader) then // minimal void .zip file is 22 bytes
    ESynZip.RaiseUtf8('%.Create: % is not a zip file', [self, fFileName]);
  P := FastNewRawByteString(fSourceBuffer, WorkingMem);
  // search for the first zip file local header
  if ZipStartOffset = 0 then
  begin
    fSource.Seek(0, soBeginning);
    if WorkingMem = SizeOf(TLastHeader) then
    begin
      fSource.ReadBuffer(P^, WorkingMem);
      Create(P, WorkingMem); // void .zip
      exit;
    end;
    if (fSource.Read(local, SizeOf(local)) = SizeOf(local)) and
       (FindZipStart(@local) >= 0) then
    begin
      // it seems to be a regular .zip -> read WorkingMem trailing content
      fSource.Seek(Size - WorkingMem, soBeginning);
      fSource.ReadBuffer(P^, WorkingMem);
      read := WorkingMem;
      LocateCentralDirectory(P, read, Size - WorkingMem);
      WorkingMem := read;
      centraldirsize := Int64(Size) - fCentralDirectoryOffset;
      if centraldirsize > Int64(WorkingMem) then
      begin
        // WorkingMem (default 1MB) was not enough (e.g. > 40,000 files)
        WorkingMem := centraldirsize + 1024;
        if WorkingMem > Size then
          WorkingMem := Size;
        P := FastNewRawByteString(fSourceBuffer, WorkingMem); // alloc bigger
        fSource.Seek(Size - WorkingMem, soBeginning);
        fSource.ReadBuffer(P^, WorkingMem);
      end;
      Create(P, WorkingMem, Size - WorkingMem);
      exit;
    end;
  end;
  // search FileAppend/FileAppendSignature() markers from the trailing bytes
  fSource.Seek(Size - WorkingMem, soBeginning);
  fSource.ReadBuffer(P^, WorkingMem);
  for i := WorkingMem - 16 downto WorkingMem - 32 do // up to 16 bytes alignment
    if (i >= 0) and  // expects "magic4 + offset8 + magic4" pattern
       (PCardinal(@P[i     ])^ + 1 = FILEAPPEND_SIGNATURE_INC) and
       (PCardinal(@P[i + 12])^ + 1 = FILEAPPEND_SIGNATURE_INC) then
    begin
      fSourceOffset := PQWord(@P[i + 4])^;
      if (fSourceOffset > 0) and
         (fSourceOffset < Size - 16) then
      begin
         fSource.Seek(fSourceOffset, soBeginning);
         if (fSource.Read(local, SizeOf(local)) = SizeOf(local)) and
            (FindZipStart(@local) >= 0) then
         begin
           Create(P, i, Size - WorkingMem - fSourceOffset);
           exit;
         end;
      end;
    end;
  // manual search of the first zip local file header
  repeat
    if Size <> WorkingMem then
    begin
      fSource.Seek(ZipStartOffset, soBeginning); // search by chunks
      read := fSource.Read(P^, WorkingMem);
    end
    else
      read := WorkingMem; // we already have the whole file content in P^
    i := FindZipStart(P, read - SizeOf(TLocalFileHeader));
    if i >= 0 then
    begin
      fSourceOffset := ZipStartOffset + Qword(i);
      if (i >= 4) and
         (PCardinal(@P[i - 4])^ + 1 = SPANHEADER_SIGNATURE_INC) then
      begin
        dec(i, 4); // PK00 prefix of single zip file from spanning mode
        dec(fSourceOffset, 4); // all offsets start from this PK00 header
      end;
      if Size = WorkingMem then
        // small files could reuse the existing buffer
        Create(@P[i], read - i, 0)
      else
      begin
        // big files just read the last WorkingMem bytes for centraldir lookup
        fSource.Seek(Size - WorkingMem, soBeginning);
        fSource.ReadBuffer(P^, WorkingMem);
        Create(P, WorkingMem, Size - WorkingMem - fSourceOffset);
      end;
      exit;
    end;
    inc(ZipStartOffset, WorkingMem - SizeOf(TLocalFileHeader)); // search next
  until (Size = WorkingMem) or
        (QWord(read) <> WorkingMem);
  // if we reached here, we found no ZIP marker anywhere
  ESynZip.RaiseUtf8('%.Create: No ZIP header found in % %',
    [self, KBNoSpace(Size), fFileName]);
end;

constructor TZipRead.Create(const aFileName: TFileName;
  ZipStartOffset, Size, WorkingMem: QWord);
var
  h: TLibHandle;
begin
  fFileName := aFileName;
  h := FileOpen(aFileName, fmOpenReadShared);
  if not ValidHandle(h) then
    ESynZip.RaiseUtf8('%.Create(%): no such zip file', [self, aFileName]);
  Create(h, ZipStartOffset, Size, WorkingMem);
end;

destructor TZipRead.Destroy;
begin
  fResource.Close; // do nothing if fResource.Open() was not called
  FreeAndNilSafe(fSource);
  inherited Destroy;
end;

function TZipRead.NameToIndex(const aName: TFileName): integer;
var
  normalized: TFileName;
begin
  if (self <> nil) and
     (aName <> '') then
  begin
    // TZipRead did ensure ZipNamePathDelim was stored in Entry[].zipName
    normalized := NormalizeZipName(aName);
    for result := 0 to Count - 1 do
      if SameTextS(Entry[result].zipName, normalized) then
        exit;
  end;
  result := -1;
end;

function TZipRead.RetrieveLocalFileHeader(Index: integer;
  out Header: TLocalFileHeader): boolean;
var
  e: PZipReadEntry;
begin
  result := false;
  if (self = nil) or
     (cardinal(Index) >= cardinal(Count)) then
    exit;
  // try to get information from central directory
  e := @Entry[Index];
  if e^.local = nil then
    Header.Load(fSource, e^.fileinfo.offset + fSourceOffset)
  else
    Header := e^.local^;
  result := true;
end;

function TZipRead.RetrieveFileInfo(Index: integer;
  out Info: TFileInfoFull): boolean;
var
  e: PZipReadEntry;
  remaining: QWord;
  zip64: boolean;
  local: TLocalFileHeader;

  function ReadLocal(Rel: QWord; Dest: pointer; Len: PtrInt): boolean;
  var
    posi: QWord;
  begin
    result := false;
    if (Rel > remaining) or
       (QWord(Len) > remaining - Rel) then
      exit;
    if e^.local <> nil then
      MoveFast(PAnsiChar(e^.local)[PtrUInt(Rel)], Dest^, Len)
    else
    begin
      posi := Info.f64.offset + Rel;
      if (fSource = nil) or
         (fSourceOffset > QWord(High(Int64)) - posi) then
        exit;
      fSource.Seek(Int64(posi + fSourceOffset), soBeginning);
      if not StreamReadAll(fSource, Dest, Len) then
        exit;
    end;
    result := true;
  end;

  function CheckDataDescriptor: boolean; // generated e.g. by MacOS finder
  var
    rel, avail: QWord;
    n, need, extra: PtrInt;
    ext: TFileInfoExtra;
    d: array[0..5] of cardinal;

    function Matches(offset: PtrInt): boolean;
    var
      compressed, uncompressed: QWord;
    begin
      result := false;
      if (n < need + offset * SizeOf(cardinal)) or
        (e^.HasCrc and
         (d[offset] <> Info.f32.zcrc32)) then
        exit;
      if zip64 then
      begin
        compressed   := PQWord(@d[offset + 1])^;
        uncompressed := PQWord(@d[offset + 3])^;
      end
      else
      begin
        compressed   := d[offset + 1];
        uncompressed := d[offset + 2];
      end;
      result := (compressed   = Info.f64.zzipSize) and
                (uncompressed = Info.f64.zfullSize);
    end;

  begin
    result := false;
    // ZIP64 size fields may be present even for small streamed entries
    zip64 := (Info.f32.zzipSize  = ZIP32_MAXSIZE) or
             (Info.f32.zfullSize = ZIP32_MAXSIZE) or
             (local.fileInfo.zzipSize  = ZIP32_MAXSIZE) or
             (local.fileInfo.zfullSize = ZIP32_MAXSIZE);
    rel := SizeOf(TLocalFileHeader) + local.fileInfo.nameLen;
    extra := local.fileInfo.extraLen;
    while extra <> 0 do
    begin
      if (extra < SizeOf(ext)) or
         not ReadLocal(rel, @ext, SizeOf(ext)) then
        exit;
      inc(rel, SizeOf(ext));
      dec(extra, SizeOf(ext));
      if ext.size > extra then
        exit;
      if ext.id = ZIP64_EXTRA_ID then
      begin
        if ext.size < 2 * SizeOf(QWord) then
          exit;
        zip64 := true;
      end;
      inc(rel, ext.size);
      dec(extra, ext.size);
    end;
    need := 3 * SizeOf(cardinal);
    if zip64 then
      need := 5 * SizeOf(cardinal);
    // APPNOTE 4.3.9: descriptor immediately follows compressed data
    rel := QWord(Info.localsize) + Info.f64.zzipSize;
    avail := remaining - rel;
    // do not read into the next known local header (if ordered by offset)
    if (e^.nextlocaloffs > Info.f64.offset) and
       (e^.nextlocaloffs - Info.f64.offset < remaining) then
    begin
      if rel > e^.nextlocaloffs - Info.f64.offset then
        exit;
      avail := e^.nextlocaloffs - Info.f64.offset - rel;
    end;
    if avail < QWord(need) then
      exit;
    n := need + SizeOf(cardinal);
    if avail < QWord(n) then
      n := PtrInt(avail);
    if not ReadLocal(rel, @d, n) then
      exit;
    // optional signature can also occur as an ordinary CRC32 value
    if (d[0] + 1 = DATADESCRIPTOR_SIGNATURE_INC) and
       Matches(1) then
      result := true
    else
      result := Matches(0);
  end;

begin
  result := false;
  if (self = nil) or
     (cardinal(Index) >= cardinal(Count)) then
    exit;
  // the central directory is authoritative, including decoded ZIP64 fields
  e := @Entry[Index];
  Info.f32 := e^.dir^.fileInfo;
  Info.f64 := e^.fileinfo;
  if (fCentralDirectoryOffset < 0) or
     (Info.f64.zfullSize > QWord(High(Int64))) or
     (Info.f64.offset > QWord(fCentralDirectoryOffset)) then
    exit;
  remaining := QWord(fCentralDirectoryOffset) - Info.f64.offset;
  if (remaining < SizeOf(local)) or
     not RetrieveLocalFileHeader(Index, local) then
    exit;
  Info.localsize := local.Size;
  // validate sizes before computing or reading the descriptor position
  if (Info.localsize < SizeOf(TLocalFileHeader)) or
     (QWord(Info.localsize) > remaining) or
     (Info.f64.zzipSize > remaining - QWord(Info.localsize)) then
    exit;
  if local.fileInfo.flags and FLAG_DATADESCRIPTOR <> 0 then
    if not CheckDataDescriptor then
      exit;
  result := true;
end;

function TZipRead.CryptPrepare(e: PZipReadEntry; const info: TFileInfoFull;
  out method: integer): TZipCrypt;
var
  strength: integer;
begin
  result := nil;
  method := info.f32.zZipMethod;
  strength := 0;
  if e^.aes <> nil then
  begin
    method := e^.aes^.method;
    if e^.aes^.version = 3 then
      strength := 4 // TZipCryptGcm internal discriminator
    else
      strength := e^.aes^.strength;
  end;
  if not (method in [Z_STORED, Z_DEFLATED]) then
    ESynZip.RaiseUtf8('%.UnZip: Unsupported method % for % %',
      [self, method, e^.zipName, fFileName]);
  if (info.f32.flags and FLAG_ENCRYPTED <> 0) or
     (e^.aes <> nil) then
  begin
    if fPassword = '' then
      ESynZip.RaiseUtf8('%.UnZip: % is encrypted: missing Password',
        [self, e^.zipName]);
    result := GetCrypt(strength);
    if strength = 4 then
      result.AesIterations := cardinal(e^.aes^.iterations) * 10000;
    if info.f64.zzipSize < result.HeaderLen + result.TrailerLen then
      ESynZip.RaiseUtf8('%.UnZip: truncated %', [self, e^.zipName]);
  end;
  if method = Z_STORED then
    if result = nil then
    begin
      if info.f64.zzipSize <> info.f64.zfullSize then
        ESynZip.RaiseUtf8('%.UnZip: invalid stored size for %',
          [self, e^.zipName]);
    end
    else if info.f64.zzipSize - result.HeaderLen - result.TrailerLen <>
            info.f64.zfullSize then
      ESynZip.RaiseUtf8('%.UnZip: invalid stored size for %',
        [self, e^.zipName]);
end;

procedure TZipRead.CryptHeader(c: TZipCrypt; e: PZipReadEntry;
  const info: TFileInfoFull; head: PByteArray; Reset: boolean);
begin
  if Reset then
  begin
    if c.DecryptReset(fPassword, info.f32, head) then
      exit;
  end
  else if c.DecryptInit(fPassword, info.f32, head) then
    exit;
  ESynZip.RaiseUtf8('%.UnZip: invalid Password for %', [self, e^.zipName]);
end;

function TZipRead.CryptLoad(c: TZipCrypt; e: PZipReadEntry;
  const info: TFileInfoFull; out tmp: RawByteString): pointer;
var
  len: PtrInt;
begin
  len := info.f64.zzipSize;
  pointer(tmp) := FastNewString(len);
  if e^.local = nil then
  begin
    fSource.Seek(e^.fileinfo.offset + fSourceOffset +
      PtrUInt(info.localsize), soBeginning);
    fSource.ReadBuffer(pointer(tmp)^, len);
  end
  else
    MoveFast(e^.local^.Data^, pointer(tmp)^, len); // in-place decryption below
  CryptHeader(c, e, info, pointer(tmp));
  dec(len, c.HeaderLen + c.TrailerLen);
  result := @PByteArray(tmp)[c.HeaderLen];
  c.Decrypt(result, len);
  if not c.DecryptDone(@PByteArray(result)[len]) then
    result := nil;
end;

function TZipRead.CryptAuthenticate(c: TZipCrypt;
  e: PZipReadEntry; const info: TFileInfoFull): boolean;
var
  local: TLocalFileHeader;
  head: TTemp64;
  tmp: TBuffer32K;
  remaining: Int64;
  n: PtrInt;
begin
  // only called for file-backed entries, after CryptPrepare
  if info.f64.zzipSize >= High(Int64) then
    ESynZip.RaiseUtf8('%.UnZip: entry too large (%) for %',
      [self, KBNoSpace(info.f64.zzipSize), e^.zipName]);
  local.LoadAndDataSeek(fSource, e^.fileinfo.offset + fSourceOffset);
  fSource.ReadBuffer(head, c.HeaderLen);
  CryptHeader(c, e, info, @head);
  remaining := Int64(info.f64.zzipSize) -
    c.HeaderLen - c.TrailerLen;
  while remaining > 0 do
  begin
    n := SizeOf(tmp);
    if remaining < n then
      n := remaining;
    fSource.ReadBuffer(tmp, n);
    c.Decrypt(@tmp, n, {AuthOnly=}true);
    dec(remaining, n);
  end;
  if c.TrailerLen <> 0 then
    fSource.ReadBuffer(head, c.TrailerLen);
  result := c.DecryptDone(@head);
end; // caller calls CryptHeader() again to reset state

function TZipRead.UnZip(aIndex: integer; aMaxSize: Int64): RawByteString;
var
  e: PZipReadEntry;
  len, ziplen: PtrUInt;
  method: integer; // not PtrInt
  data: PAnsiChar;
  tmp: RawByteString;
  c: TZipCrypt;
  info: TFileInfoFull;
begin
  FastAssignNew(result{%H-});
  if not RetrieveFileInfo(aIndex, info) or
     ((aMaxSize > 0) and
      ((info.f64.zzipSize > aMaxSize) or
       (info.f64.zfullSize > aMaxSize))) then
    exit;
  e := @Entry[aIndex];
  c := CryptPrepare(e, info, method);
  len := info.f64.zfullsize;
  if len = 0 then
  begin
    if c <> nil then // even void files should be authenticated
      if CryptLoad(c, e, info, tmp) = nil then
        ESynZip.RaiseUtf8('%.UnZip(%): authentication failure from %',
          [self, e^.zipName, fFileName]);
    exit;
  end;
  FastSetString(RawUtf8(result), len); // assume CP_UTF8 for FPC
  ziplen := info.f64.zzipSize;
  if c <> nil then
  begin
    data := CryptLoad(c, e, info, tmp);
    if data = nil then
      ESynZip.RaiseUtf8('%.UnZip(%): authentication failure from %',
        [self, e^.zipName, fFileName]);
    dec(ziplen, c.HeaderLen + c.TrailerLen);
  end
  else if e^.local <> nil then
    data := e^.local^.Data // direct access from the .zip memory buffer
  else
  begin
    // read from the .zip file
    fSource.Seek(e^.fileinfo.offset + fSourceOffset +
      PtrUInt(info.localsize), soBeginning);
    if method = Z_STORED then
      data := pointer(result) // direct read with no temporary copy
    else
    begin
      pointer(tmp) := FastNewString(ziplen);
      data := pointer(tmp);
    end;
    fSource.ReadBuffer(data^, ziplen);
  end;
  if method = Z_DEFLATED then
    // call libdeflate_crc32 / libdeflate_deflate_decompress if available
    len := UnCompressMem(data, pointer(result), ziplen, len)
  else if data <> pointer(result) then
  begin
    if ziplen < len then
      len := ziplen; // detect truncated content below
    MoveFast(data^, pointer(result)^, len);
  end;
  if (len <> info.f64.zfullsize) or
     (e^.HasCrc and
      (mormot.lib.z.crc32(0, pointer(result), len) <> info.f32.zcrc32)) then
    ESynZip.RaiseUtf8('%.UnZip(%): error from % (len=% %)',
      [self, e^.zipName, fFileName, len, info.f64.zfullSize]);
end;

function TZipRead.UnZipStream(aIndex: integer; const aInfo: TFileInfoFull;
  aDest: TStream; AuthenticateFirst: boolean): boolean;
var
  e: PZipReadEntry;
  crc: cardinal;
  method: integer; // not PtrInt
  data: pointer;
  deflate: TSynZipDecompressor;
  tmp, plain: RawByteString;
  tmplen, len, ziplen, written: Int64;
  read: PtrInt;
  c: TZipCrypt;
  local: TLocalFileHeader;
  buf: TTemp64; // encryption header or trailer
begin
  result := false;
  if (self = nil) or
     (cardinal(aIndex) >= cardinal(Count)) then
    exit;
  e := @Entry[aIndex];
  c := CryptPrepare(e, aInfo, method);
  len := aInfo.f64.zfullsize;
  if len = 0 then
  begin
    // a void file should be properly authenticated
    if c = nil then
      result := true
    else if e^.local <> nil then
      result := CryptLoad(c, e, aInfo, plain) <> nil
    else
      result := CryptAuthenticate(c, e, aInfo);
    exit;
  end;
  // required for caller-owned streams, whose writes cannot be rolled back
  if AuthenticateFirst and 
     (c <> nil) then
    if (e^.local = nil) and
       (c.TrailerLen <> 0) then
      if not CryptAuthenticate(c, e, aInfo) then
        exit;
  InfoStart(len, 'UnZip ', e^.zipName);
  ziplen := aInfo.f64.zzipSize;
  if c <> nil then
    dec(ziplen, c.HeaderLen + c.TrailerLen);
  if e^.local = nil then
  begin
    local.LoadAndDataSeek(fSource, e^.fileinfo.offset + fSourceOffset);
    if c <> nil then
    begin
      // data will be decrypted in-place after each read
      fSource.ReadBuffer(buf, c.HeaderLen);
      CryptHeader(c, e, aInfo, @buf,
        {Reset=}AuthenticateFirst and (c.TrailerLen <> 0));
    end;
    {$ifdef LIBDEFLATESTATIC}
    // up to 64MB/128MB will call libdeflate using a temporary memory buffer
    if (method = Z_DEFLATED) and
       (len < LIBDEFLATE_MAXSIZE) and
       (ziplen <= len + (1 shl 20)) and
       (ziplen <= High(PtrInt) - len) then
    begin
      pointer(tmp) := FastNewString(ziplen + len); // alloc zip+unziped
      if not StreamReadAll(fSource, pointer(tmp), ziplen) then
        exit;
      if c <> nil then
        c.Decrypt(pointer(tmp), ziplen);
      data := @PByteArray(tmp)[ziplen];
      if UnCompressMem(pointer(tmp), data, ziplen, len) <> len then
         exit;
      crc := mormot.lib.z.crc32(0, data, len);
      aDest.WriteBuffer(data^, len);
    end
    else
    // big files will use the slower but unlimited zlib streaming abilities
    {$endif LIBDEFLATESTATIC}
    begin
      deflate := nil;
      if method = Z_DEFLATED then
        deflate := TSynZipDecompressor.Create(aDest, szcfRaw,
          {maxsize=}aInfo.f64.zfullSize);
      try
        len := ziplen;
        tmpLen := 1 shl 20; // use a 1MB temporary buffer
        if len < tmpLen then
          tmpLen := len;
        pointer(tmp) := FastNewString(tmpLen);
        crc := 0; // for Z_STORED
        repeat
          if len < tmpLen then
            tmpLen := len;
          read := fSource.Read(pointer(tmp)^, tmpLen);
          if read <= 0 then
            exit; // error reading
          if c <> nil then
            c.Decrypt(pointer(tmp), read);
          dec(len, read);
          if deflate = nil then
          begin
            crc := mormot.lib.z.crc32(crc, pointer(tmp), read);
            aDest.WriteBuffer(pointer(tmp)^, read);
            written := read;
          end
          else
          begin
            written := deflate.SizeOut;
            deflate.Write(pointer(tmp)^, read);
            if len = 0 then
            begin
              deflate.Flush; // needed for accurate CRC final value
              crc := deflate.CRC;
              if deflate.SizeOut <> aInfo.f64.zfullSize then
                exit; // AES HMAC authenticates compressed ciphertext
            end;
            written := deflate.SizeOut - written;
          end;
          if fInfo.ExpectedSize <> 0 then
            fInfo.DoAfter(self, written);
        until len = 0;
      finally
        deflate.Free;
      end;
      fInfo.ExpectedSize := 0; // no final DoAfter() below needed
    end;
    if c <> nil then
    begin
      fSource.ReadBuffer(buf, c.TrailerLen);
      if not c.DecryptDone(@buf) then
        exit; // authentication failure
    end;
  end
  else
  begin
    // directly decompress from the .zip content memory buffer
    if c = nil then
      data := e^.local^.Data
    else
    begin
      data := CryptLoad(c, e, aInfo, plain);
      if data = nil then
        exit; // authentication failure
    end;
    case method of
      Z_STORED:
        begin
          if ziplen < len then
            exit; // truncated content
          aDest.WriteBuffer(data^, len);
          crc := mormot.lib.z.crc32(0, data, len);
        end;
      Z_DEFLATED:
        {$ifdef LIBDEFLATESTATIC}
        // up to 64MB/128MB will call libdeflate using a temporary memory buffer
        if len < LIBDEFLATE_MAXSIZE then
        begin
          pointer(tmp) := FastNewString(len);
          if UnCompressMem(data, pointer(tmp), ziplen, len) <> len then
            exit;
          crc := mormot.lib.z.crc32(0, pointer(tmp), len);
          aDest.WriteBuffer(pointer(tmp)^, len);
        end
        else
        // big files will use the slower but unlimited zlib streaming abilities
        {$endif LIBDEFLATESTATIC}
        if UnCompressStream(data, ziplen, aDest, @crc, {zlib=}false,
             {tempbuf=}0, {maxsize=}aInfo.f64.zfullSize) <> len then
          exit;
    end;
  end;
  if fInfo.ExpectedSize <> 0 then // notify final if was not done above
    fInfo.DoAfter(self, aInfo.f64.zfullSize);
  result := (crc = aInfo.f32.zcrc32) or
            not e^.HasCrc;
end;

function TZipRead.UnZip(aIndex: integer; aDest: TStream): boolean;
var
  info: TFileInfoFull;
begin
  if not RetrieveFileInfo(aIndex, info) then
    result := false
  else
    result := UnZipStream(aIndex, info, aDest);
end;

function TZipRead.UnZip(aIndex: integer; const DestDir: TFileName;
  DestDirIsFileName: boolean): boolean;
var
  FS: TStream;
  LocalZipName, LocalPath, Dest, Partial: TFileName;
  info: TFileInfoFull;
begin
  result := false;
  if not RetrieveFileInfo(aIndex, info) then
    exit;
  if DestDirIsFileName then
    Dest := DestDir
  else
  begin
    LocalZipName := Entry[aIndex].zipName;
    if fZipNamePathDelim <> PathDelim then
      LocalZipName := NormalizeFileName(LocalZipName);
    if not SafeFileName(LocalZipName) then
      ESynZip.RaiseUtf8('%.UnZip(%): unsafe file name ''%''',
        [self, fFileName, LocalZipName]);
    Dest := EnsureDirectoryExistsNoExpand(DestDir);
    if Dest = '' then
      exit;
    LocalPath := ExtractFilePath(LocalZipName);
    if LocalPath <> '' then
    begin
      LocalZipName := ExtractFileName(LocalZipName);
      Dest := EnsureDirectoryExistsNoExpand(MakePath([Dest, LocalPath]));
    end; // expliclit MakePath() for Delphi 7
    if not FileIsWritable(Dest) then
      exit; // impossible to write in this folder
    Dest := Dest + LocalZipName;
  end;
  if IsFolder(Entry[aIndex].zipName) then
    result := EnsureDirectoryExistsNoExpand(Dest) <> ''
  else
  begin
    // write only to a temporary file until full authentication succeeds
    Partial := Dest + '.partial';
    if FileExists(Partial, {FollowLink=}false) or
       DirectoryExists(Partial, {FollowLink=}false) then
      exit; // never overwrite another (possibly concurrent) partial file
    FS := TFileStreamEx.Create(Partial, fmCreate);
    try
      try
        result := UnZipStream(aIndex, info, FS,
          {AuthenticateFirst=}false); // only one pass over ciphertext
      finally
        FS.Free; // close before rename, notably on Windows
      end;
      if result then
        result := ReplaceFile(Partial, Dest);
    finally
      if not result then
        DeleteFile(Partial); // invalid tag / bad CRC / exception
    end;
  end;
  if result then
    FileSetDateFromWindowsTime(Dest, info.f32.zlastMod);
end;

function TZipRead.UnZipAll(DestDir: TFileName): integer;
begin
  DestDir := EnsureDirectoryExists(DestDir, ESynZip, {noexpand=}true);
  for result := 0 to Count - 1 do
    if not UnZip(result, DestDir) then
      exit;
  result := -1;
end;

function TZipRead.TestAll: boolean;
var
  i: integer;
  fake: TStream;
  info: TFileInfoFull;
begin
  result := false;
  fake := TFakeWriterStream.Create;
  try
    for i := 0 to Count - 1 do
      // checking ending authentication tag is enough - avoid extra read pass
      if not RetrieveFileInfo(i, info) or
         not UnZipStream(i, info, fake, {AuthenticateFirst=}false) then
        exit;
  finally
    fake.Free;
  end;
  result := true;
end;

function TZipRead.UnZip(const aName, DestDir: TFileName;
  DestDirIsFileName: boolean): boolean;
var
  aIndex: integer;
begin
  aIndex := NameToIndex(aName);
  if aIndex < 0 then
    result := false
  else
    result := UnZip(aIndex, DestDir, DestDirIsFileName);
end;

function TZipRead.UnZip(const aName: TFileName): RawByteString;
var
  aIndex: integer;
begin
  aIndex := NameToIndex(aName);
  if aIndex < 0 then
    FastAssignNew(result{%H-})
  else
    result := UnZip(aIndex);
end;


function UnZipMemAll(const ZipMem: RawByteString; const DestFolder: TFileName): boolean;
var
  z: TZipRead;
begin
  result := false;
  if ZipMem <> '' then
  try
    z := TZipRead.Create(pointer(ZipMem), length(ZipMem));
    try
      result := z.UnZipAll(Destfolder) < 0; // -1 = success
    finally
      z.Free;
    end;
  except
    result := false; // indicates error
  end;
end;

function UnZipAll(const ZipFile: TFileName; const DestFolder: TFileName): boolean;
var
  z: TZipRead;
begin
  result := false;
  if ZipFile <> '' then
  try
    z := TZipRead.Create(ZipFile);
    try
      result := z.UnZipAll(Destfolder) < 0; // -1 = success
    finally
      z.Free;
    end;
  except
    result := false; // indicates error
  end;
end;

var
  EventArchiveZipSafe: TLightLock; // paranoid but better safe than sorry
  EventArchiveZipWrite: TZipWrite = nil;

function EventArchiveZip(
  const aOldLogFileName, aDestinationPath: TFileName): boolean;
var
  n: integer;
  z, s: TStream;
  fsize: Int64;
  ftime: TUnixMSTime;
  zipname, decname: TFileName;
begin
  result := false;
  EventArchiveZipSafe.Lock;
  try
    if aOldLogFileName = '' then
      // last call with '' to eventually close the current .zip
      FreeAndNilSafe(EventArchiveZipWrite)
    else if not FileInfoByName(aOldLogFileName, fsize, ftime) or
            (fsize < 0) then
      // this file does not exist (or is a folder)
      exit
    else if fsize = 0 then
      // just delete a void aOldLogFileName (not from TSynLog, but anyway)
      result := DeleteFile(aOldLogFileName)
    else
    begin
      // ensure the .zip archive is opened
      if EventArchiveZipWrite = nil then
      begin
        zipname := copy(aDestinationPath, 1, length(aDestinationPath) - 1) +
                     '.zip';
        try
          EventArchiveZipWrite := TZipWrite.CreateFrom(zipname);
        except
          on ESynZip do
          begin
            // e.g. broken by a crash during a previous call: keep this file
            if not RenameFile(zipname,
                     FormatString('%.%', [zipname, NowToFileShort])) then
              raise;
            EventArchiveZipWrite := TZipWrite.CreateFrom(zipname);
          end;
        end;
      end;
      // compute readable, but unique timestamped filename in the .zip
      n := EventArchiveZipWrite.Count; // unique by design
      zipname := FormatString('%-%.log',
        [UnixMSTimeToFileShort(ftime), ToHexShort(@n, SizeOf(n))]);
      // add the file content to the .zip
      if (LogCompressAlgo = nil) or
         not LogCompressAlgo.FileIsCompressed(aOldLogFileName, LOG_MAGIC) then
        // file is a plain text log so can be directly compressed into .zip
        EventArchiveZipWrite.AddDeflated(
          aOldLogFileName, false, EventArchiveZipCompressLevel, zipname)
      else
      // decompress and re-compress the .synlz/.synliz content into .zip
      if LogCompressAlgo.AlgoHasForcedFormat then
      begin
        // use a temporary file (e.g. for AlgoGZ) if streaming is no option
        decname := aOldLogFileName + '.plain';
        try
          if LogCompressAlgo.FileUnCompress(aOldLogFileName, decname, LOG_MAGIC) then
            EventArchiveZipWrite.AddDeflated(
              decname, false, EventArchiveZipCompressLevel, zipname);
        finally
          DeleteFile(decname);
        end;
      end
      else
      begin
        // use efficient direct streaming decompression/recompression
        s := TFileStreamEx.CreateRead(aOldLogFileName);
        try
          z := EventArchiveZipWrite.AddDeflatedStream(zipname,
             DateTimeToWindowsFileTime(UnixMSTimeToDateTime(ftime)),
             EventArchiveZipCompressLevel);
          try
            // re-compression is done for each TAlgoCompress chunk
            LogCompressAlgo.StreamUnCompress(s, z, LOG_MAGIC, {hash32=}true, true);
          finally
            z.Free; // finalize the .zip entry
          end;
        finally
          s.Free;
        end;
      end;
      // eventually delete the archived log file
      if (EventArchiveZipWrite.Count = n + 1) and
         DeleteFile(aOldLogFileName) then
        result := true;
    end;
  finally
    EventArchiveZipSafe.UnLock;
  end;
end;

function ZipTest(const ZipName: TFileName; NoTestAll: boolean): boolean;
var
  zr: TZipRead;
begin
  if FileExists(ZipName) then
    try
      zr := TZipRead.Create(ZipName);
      try
        result := NoTestAll or zr.TestAll;
      finally
        zr.Free;
      end;
    except
      result := false; // TZipRead.Create exception means wrong .zip format
    end
  else
    result := false; // clearly not a .zip file
end;

procedure FileAppendSignature(O: TStream; APos: Int64);
var
  magic: cardinal;
begin
  magic := FILEAPPEND_SIGNATURE_INC; // stored as +1 in the executable
  dec(magic);
  // TZipRead expects "magic4 + offset8 + magic4" pattern
  O.WriteBuffer(magic, SizeOf(magic));
  O.WriteBuffer(APos,  SizeOf(APos));
  O.WriteBuffer(magic, SizeOf(magic));
end;

procedure FileAppend(const MainFile, AppendFile: TFileName);
var
  m, a: TStream;
  pos: Int64;
begin
  m := TFileStreamEx.Create(MainFile, fmOpenReadWrite);
  try
    pos := m.Seek(0, soEnd);
    a := TFileStreamEx.Create(AppendFile, fmOpenReadShared);
    try
      StreamCopyUntilEnd(a, m); // faster than m.CopyFrom(a, 0);
      FileAppendSignature(m, pos);
    finally
      a.Free;
    end;
  finally
    m.Free;
  end;
end;

procedure InternalFileAppend(const ctxt: ShortString;
  const main, append, new, zipfolder, mask: TFileName; flag: boolean;
  const onadd: TOnZipWriteAdd; const zipfiles: array of TFileName;
  level: integer; keepdigitalsign: boolean);
const
  CERTIFICATE_ENTRY_OFFSET = 152;
var
  M, A, O: TStream;
  i, read: PtrInt;
  Apos, Asize: Int64;
  parsePEheader: boolean;
  certoffs, certlenoffs, certlen, certlen2: cardinal;
  zip: TZipWrite;
  buf: TBuffer128K; // 128KB of temp copy buffer on stack
begin
  if new = main then
    ESynZip.RaiseUtf8('%: main=new=%', [ctxt, main]);
  certoffs := 0;
  certlenoffs := 0;
  O := TFileStreamEx.Create(new, fmCreate);
  try
    try
      parsePEheader := keepdigitalsign;
      // copy main source file
      M := TFileStreamEx.Create(main, fmOpenReadShared);
      try
        repeat
          read := M.Read(buf, SizeOf(buf));
          if read < 0 then
            ESynZip.RaiseUtf8('%: % read error', [ctxt, main]);
          if parsePEheader then
          begin
            // search for COFF/PE header in the first block
            i := 0;
            repeat
              if i >= read - (CERTIFICATE_ENTRY_OFFSET + 8) then
                ESynZip.RaiseUtf8(
                  '%: % is not a PE executable', [ctxt, main]);
              if PCardinal(@buf[i])^ = ord('P') + ord('E') shl 8 then
                break; // typical DOS header is $100
              inc(i);
            until false;
            // parse PE header
            inc(i, CERTIFICATE_ENTRY_OFFSET);
            certoffs := PCardinal(@buf[i])^;
            certlenoffs := i + 4;
            certlen  := PCardinal(@buf[certlenoffs])^;
            // parse certificate table
            M.Seek(certoffs, soBeginning);
            if (M.Read(certlen2, 4) <> 4) or
               (certlen2 <> certlen) then
              ESynZip.RaiseUtf8('%: % has no certificate', [ctxt, main]);
            if certoffs + certlen <> M.Size then
              ESynZip.RaiseUtf8(
                '%: % should end with a certificate', [ctxt, main]);
            M.Seek(read, soBeginning);
            parsePEheader := false; // do it once
          end;
          if read > 0 then
            O.WriteBuffer(buf, read);
        until read < SizeOf(buf);
      finally
        M.Free;
      end;
      // append the additional payload - which may be some zipped files
      APos := O.Position;
      if append <> '' then
      begin
        A := TFileStreamEx.Create(append, fmOpenReadShared);
        try
          StreamCopyUntilEnd(A, O);
        finally
          A.Free;
        end;
      end
      else
      begin
        zip := TZipWrite.CreateAppend(O, new);
        try
          if zipfolder <> '' then
            zip.AddFolder(zipfolder, mask, flag, level, onadd)
          else if high(zipfiles) >= 0 then
            zip.AddFiles(zipfiles, flag, level)
          else
            ESynZip.RaiseUtf8('%: invalid call for %', [ctxt, main]);
        finally
          zip.Free;
        end;
      end;
      FileAppendSignature(O, APos);
      if keepdigitalsign then
      begin
        // the certificate length should be 64-bit aligned -> pad the payload
        ASize := O.Position - APos;
        buf[0] := #0;
        while ASize and 7 <> 0 do
        begin
          O.WriteBuffer(buf[0], 1);
          inc(ASize);
        end;
        // include appended content to the certificate length
        inc(certlen, ASize);
        O.Seek(certlenoffs, soBeginning); // in PE header
        O.WriteBuffer(certlen, 4);
        O.Seek(certoffs, soBeginning);    // in the certificate table
        O.WriteBuffer(certlen, 4);
      end;
    except
      DeleteFile(new); // aborted file is clearly invalid
    end;
  finally
    O.Free;
  end;
end;

procedure FileAppend(const MainFile, AppendFile, NewFile: TFileName;
  PreserveWinDigSign: boolean);
begin
  InternalFileAppend('FileAppend', MainFile, AppendFile, NewFile,
    '', '', false, nil, [], 0, PreserveWinDigSign);
end;

procedure ZipAppendFolder(const MainFile, NewFile, ZipFolder, Mask: TFileName;
  Recursive: boolean; CompressionLevel: integer;
  const OnAdd: TOnZipWriteAdd; PreserveWinDigSign: boolean);
begin
  InternalFileAppend('ZipAppendFolder', MainFile, '', NewFile,
    ZipFolder, Mask, Recursive, OnAdd, [], CompressionLevel, PreserveWinDigSign);
end;

procedure ZipAppendFiles(const MainFile, NewFile: TFileName;
  const ZipFiles: array of TFileName; RemovePath: boolean;
  CompressionLevel: integer; PreserveWinDigSign: boolean);
begin
  InternalFileAppend('ZipAppendFiles', MainFile, '', NewFile,
    '', '', RemovePath, nil, ZipFiles, CompressionLevel, PreserveWinDigSign);
end;

const
  HTTP_LEVEL = Z_BEST_SPEED; // 1 is enough and way faster

function CompressGZip(var Data: RawByteString; Compress: boolean; MaxSize: PtrUInt): RawUtf8;
var
  r: TGZRead;
begin
  if Compress then
    Data := GZWrite(pointer(Data), length(Data), HTTP_LEVEL)
  else if r.Init(pointer(Data), length(Data)) then
    if (MaxSize = 0) or
       (r.uncomplen32 <= MaxSize) then
      Data := r.ToMem(EZLib) // may use libdeflate
    else
      raise ESizeOverflow.Create('CompressGZip')
  else
    raise EZLib.Create('CompressGZip: wrong format');
  result := 'gzip';
end;

procedure CompressRaw(var Data: RawByteString; Compress, ZLib: boolean; MaxSize: PtrUInt);
var
  src: RawByteString;
  max, L: integer;
begin
  src := Data;
  L := length(src);
  if Compress then
  begin
    max := zlibCompressMax(L);
    L := CompressMem(pointer(src), FastNewRawByteString(Data, max),
           L, max, HTTP_LEVEL, ZLib);
    if L <= 0 then
      FastAssignNew(Data)
    else
      FakeLength(Data, L);
  end
  else
    Data := UnCompressZipString(pointer(src), L, nil, ZLib, {tempsize=}0, MaxSize);
end;

function CompressDeflate(var Data: RawByteString; Compress: boolean; MaxSize: PtrUInt): RawUtf8;
begin
  CompressRaw(Data, Compress, {zlib=}false, MaxSize);
  result := 'deflate';
end;

function CompressZLib(var Data: RawByteString; Compress: boolean; MaxSize: PtrUInt): RawUtf8;
begin
  CompressRaw(Data, Compress, {zlib=}true, MaxSize);
  result := 'zlib';
end;

{$ifndef PUREMORMOT2}

function CompressString(const data: RawByteString; failIfGrow: boolean;
  CompressionLevel: integer): RawByteString;
var
  len : integer;
begin
  FastNewRawByteString(result{%H-}, 12 + zlibCompressMax(length(data)));
  PInt64(result)^ := length(data);
  PCardinalArray(result)^[2] := adler32(0, pointer(data), length(data));
  // use faster libdeflate instead of plain zlib if available
  len := CompressMem(pointer(data), @PByteArray(result)[12], length(data),
    length(result) - 12, CompressionLevel);
  if (len > 0) and
     ( (12 + len < length(data)) or
       not failIfGrow ) then
    SetLength(result, 12 + len)
  else
    FastAssignNew(result);
end;

function UncompressString(const data: RawByteString): RawByteString;
begin
  FastAssignNew(result{%H-});
  if Length(data) > 12 then
  begin
    SetLength(result, PCardinal(data)^);
    // use faster libdeflate instead of plain zlib if available
    SetLength(result, UncompressMem(@PByteArray(data)[12], pointer(result),
      length(data) - 12, length(result)));
    if (result <> '') and
       ((Adler32(0, pointer(result), length(result))) <> PCardinalArray(data)^[2]) then
      FastAssignNew(result);
  end;
end;

{$endif PUREMORMOT2}


{ TStreamRedirectCrc32 }

procedure TStreamRedirectCrc32.DoHash(data: pointer; len: integer);
begin
  fHash := mormot.lib.z.crc32(fHash, data, len);
end;

class function TStreamRedirectCrc32.GetHashFileExt: RawUtf8;
begin
  result := '.crc32';
end;


function crc32wrapper(crc: cardinal; buf: PAnsiChar; len: cardinal): cardinal;
begin
  result := mormot.lib.z.crc32(crc, buf, len);
end;

function HashFileCrc32(const FileName: TFileName): RawUtf8;
begin
  result := CardinalToHexLower(HashFile(FileName, crc32wrapper));
end;


{ ************ TAlgoDeflate and TAlgoGZ High-Level Compression Algorithms }

{ TAlgoDeflate }

type
  // implements the AlgoDeflate global variable
  TAlgoDeflate = class(TAlgoCompressWithNoDestLen)
  protected
    fDeflateLevel: integer;
    function RawProcess(src, dst: pointer; srcLen, dstLen, dstMax: integer;
      process: TAlgoCompressWithNoDestLenProcess): integer; override;
  public
    /// set AlgoID = 2 as genuine byte identifier for Deflate
    constructor Create; override;
    function AlgoCompressDestLen(PlainLen: integer): integer; override;
  end;

constructor TAlgoDeflate.Create;
begin
  if fAlgoID = 0 then // TAlgoDeflateFast.Create may have already set it
    fAlgoID := COMPRESS_DEFLATE; // 2
  fAlgoFileExt := '.synz';
  inherited Create;
  fDeflateLevel := Z_USUAL_COMPRESSION; // 6
end;

function TAlgoDeflate.RawProcess(src, dst: pointer; srcLen, dstLen,
  dstMax: integer; process: TAlgoCompressWithNoDestLenProcess): integer;
begin
  case process of
    doCompress:
      result := mormot.lib.z.CompressMem(
        src, dst, srcLen, dstLen, fDeflateLevel);
    doUnCompress,
    doUncompressPartial:
      result := mormot.lib.z.UnCompressMem(
        src, dst, srcLen, dstLen);
  else
    result := 0;
  end;
end;

function TAlgoDeflate.AlgoCompressDestLen(PlainLen: integer): integer;
begin
  result := zlibCompressMax(PlainLen);
end;


{ TAlgoDeflateFast }

type
  // implements the AlgoDeflateFast global variable
  TAlgoDeflateFast = class(TAlgoDeflate)
  public
    /// set AlgoID = 3 as genuine byte identifier for Deflate Fast
    constructor Create; override;
  end;

constructor TAlgoDeflateFast.Create;
begin
  fAlgoID := COMPRESS_DEFLATEFAST; // 3
  fAlgoFileExt := '.synz';
  inherited Create;
  fDeflateLevel := Z_BEST_SPEED; // 1
end;

type
  /// implement the AlgoGZ global variable
  // - since .gz is a file-level algorithm, this class won't use the regular
  // TAlgoCompress file layout and only support raw buffer and file methods
  TAlgoGZ = class(TAlgoCompress)
  protected
    fCompressionLevel: integer;
    function UseLevel(Plain: PAnsiChar; PlainLen, CompSizeTrigger: integer;
      CheckCompressed: boolean): integer;
  public
    /// set AlgoID = 9 as genuine byte identifier for .gz (even if not used)
    constructor Create; override;
    /// this raw method raises EAlgoCompress: use DecompressHeader() for .gz
    function AlgoDecompressDestLen(Comp: pointer; CompLen: integer): integer; override;
    // those other methods are properly implemented for .gz content
    function AlgoCompressDestLen(PlainLen: integer): integer; override;
    function AlgoCompress(Plain: pointer; PlainLen: integer;
      Comp: pointer): integer; override;
    function AlgoDecompress(Comp: pointer; CompLen: integer;
      Plain: pointer): integer; override;
    function AlgoDecompressPartial(Comp: pointer; CompLen: integer;
      Partial: pointer; PartialLen, PartialLenMax: integer): integer; override;
    function Compress(Plain: PAnsiChar; PlainLen, CompressionSizeTrigger: integer;
      CheckMagicForCompressed: boolean; BufferOffset: integer): RawByteString; override;
    function Compress(Plain, Comp: PAnsiChar;
      PlainLen, CompLen, CompressionSizeTrigger: integer;
      CheckMagicForCompressed: boolean): integer; override;
    function DecompressHeader(Comp: PAnsiChar; CompLen: integer;
      Load: TAlgoCompressLoad): integer; override;
    function DecompressBody(Comp, Plain: PAnsiChar; CompLen, PlainLen: integer;
      Load: TAlgoCompressLoad): boolean; override;
    function DecompressPartial(Comp, Partial: PAnsiChar; CompLen,
      PartialLen, PartialLenMax: integer): integer; override;
    class function FileIsCompressed(const Name: TFileName;
      Magic: cardinal): boolean; override;
    function FileCompress(const Source, Dest: TFileName; Magic: cardinal;
      ForceHash32: boolean; ChunkBytes: Int64; WithTrailer: boolean): boolean; override;
    function FileUnCompress(const Source, Dest: TFileName; Magic: cardinal;
      ForceHash32: boolean): boolean; override;
  end;

{ TAlgoGZFast }

constructor TAlgoGZ.Create;
begin
  if fAlgoID = 0 then // if not overriden by TAlgoGZFast
    fAlgoID := COMPRESS_GZ; // 9
  fAlgoFileExt := '.gz';
  fCompressionLevel := Z_USUAL_COMPRESSION;
  fAlgoHasForcedFormat := true; // trigger EAlgoCompress e.g. on stream methods
  inherited Create;
end;

function TAlgoGZ.AlgoCompressDestLen(PlainLen: integer): integer;
begin
  result := GZWriteLen(PlainLen);
end;

function TAlgoGZ.AlgoCompress(Plain: pointer; PlainLen: integer;
  Comp: pointer): integer;
begin
   result := GZWrite(Plain, Comp, PlainLen, fCompressionLevel);
end;

function TAlgoGZ.AlgoDecompressDestLen(Comp: pointer; CompLen: integer): integer;
begin
  // preserve the forced-format API: DecompressHeader() handles .gz
  EnsureAlgoHasNoForcedFormat('AlgoDecompressDestLen');
  result := 0; // make compiler happy
end;

function TAlgoGZ.AlgoDecompress(Comp: pointer; CompLen: integer;
  Plain: pointer): integer;
var
  gzr: TGZRead;
begin
  if gzr.Init(Comp, CompLen, {noHCRCcheck=}false) and
     gzr.ToBuffer(Plain) then
    result := gzr.uncomplen32
  else
    result := 0;
end;

function TAlgoGZ.AlgoDecompressPartial(Comp: pointer; CompLen: integer;
  Partial: pointer; PartialLen, PartialLenMax: integer): integer;
var
  gzr: TGZRead;
begin
  if gzr.Init(Comp, CompLen, {noHCRCcheck=}true) and
     gzr.ToBuffer(Partial, PartialLen) then
    result := PartialLen
  else
    result := 0;
end;

function TAlgoGZ.UseLevel(Plain: PAnsiChar; PlainLen, CompSizeTrigger: integer;
  CheckCompressed: boolean): integer;
begin
  result := fCompressionLevel;
  if (PlainLen < CompSizeTrigger) or
     (CheckCompressed and
      IsContentCompressed(Plain, PlainLen)) then
    result := Z_NO_COMPRESSION; // already compressed: use .gz format but stored
end;

function TAlgoGZ.Compress(Plain: PAnsiChar; PlainLen,
  CompressionSizeTrigger: integer; CheckMagicForCompressed: boolean;
  BufferOffset: integer): RawByteString;
begin
  if BufferOffset <> 0 then
    EnsureAlgoHasNoForcedFormat('Compress(BufferOffet<>0)');
  result := GZWrite(Plain, PlainLen,
    UseLevel(Plain, PlainLen, CompressionSizeTrigger, CheckMagicForCompressed));
end;

function TAlgoGZ.Compress(Plain, Comp: PAnsiChar; PlainLen, CompLen,
  CompressionSizeTrigger: integer; CheckMagicForCompressed: boolean): integer;
begin
  if CompLen < GZWriteLen(PlainLen) then
    result := 0
  else
    result := GZWrite(Plain, Comp, PlainLen,
      UseLevel(Plain, PlainLen, CompressionSizeTrigger, CheckMagicForCompressed));
end;

function TAlgoGZ.DecompressHeader(Comp: PAnsiChar; CompLen: integer;
  Load: TAlgoCompressLoad): integer;
var
  gzr: TGZRead;
begin
  result := 0;
  if gzr.Init(Comp, CompLen, {noHCRCcheck=}true) then
    result := gzr.uncomplen32;
end;

function TAlgoGZ.DecompressBody(Comp, Plain: PAnsiChar;
  CompLen, PlainLen: integer; Load: TAlgoCompressLoad): boolean;
var
  gzr: TGZRead;
  nocrc: boolean;
begin
  nocrc := Load = aclNoCrcFast;
  result := gzr.Init(Comp, CompLen, nocrc) and
            gzr.ToBuffer(Plain, PlainLen, nocrc);
end;

function TAlgoGZ.DecompressPartial(Comp, Partial: PAnsiChar;
  CompLen, PartialLen, PartialLenMax: integer): integer;
begin
  result := AlgoDecompressPartial(Comp, CompLen, Partial, PartialLen, PartialLenMax);
end;

class function TAlgoGZ.FileIsCompressed(
  const Name: TFileName; Magic: cardinal): boolean;
var
  h: array[0..4] of cardinal; // .gz file should be at least 20 bytes long
begin
  result := BufferFromFile(Name, @h, SizeOf(h)) and
            ({%H-}h[0] and $ffffff = GZ_MAGIC); // only check the .gz magic
end;

function TAlgoGZ.FileCompress(const Source, Dest: TFileName; Magic: cardinal;
  ForceHash32: boolean; ChunkBytes: Int64; WithTrailer: boolean): boolean;
begin
  result := GZFile(Source, Dest, fCompressionLevel, {copydate=}true);
end;

function TAlgoGZ.FileUnCompress(const Source, Dest: TFileName; Magic: cardinal;
  ForceHash32: boolean): boolean;
var
  gzr: TGZRead;
  tmp: RawByteString;
begin
  tmp := StringFromFile(Source);
  result := gzr.Init(pointer(tmp), length(tmp)) and
            gzr.ToFile(Dest);
  if result then
    FileSetDateFrom(Dest, Source);
end;


{ TAlgoGZFast }

type
  TAlgoGZFast = class(TAlgoGZ)
  public
    constructor Create; override;
  end;

constructor TAlgoGZFast.Create;
begin
  fAlgoID := COMPRESS_GZFAST; // 10
  inherited Create;
  // fastest - ideal for logs, especially with libdeflate
  fCompressionLevel := Z_BEST_SPEED; // = 1
end;


procedure InitializeUnit;
begin
  AlgoDeflate     := TAlgoDeflate.Create;
  AlgoDeflateFast := TAlgoDeflateFast.Create;
  AlgoGZ          := TAlgoGZ.Create;
  AlgoGZFast      := TAlgoGZFast.Create;
  // libdeflate: when memory is cheap, use it rather than the CPU
  {$ifdef LIBDEFLATESTATIC}
  {$ifdef CPU64}
  if SystemMemorySize > 4 shl 30 then
    if SystemMemorySize > 8 shl 30 then // more than 8 GB:
      LIBDEFLATE_MAXSIZE := 512 shl 20  // allow up to 512 MB for libdeflate
    else
      LIBDEFLATE_MAXSIZE := 256 shl 20; // more than 4 GB: allow up to 256 MB
  {$endif CPU64}
  {$endif LIBDEFLATESTATIC}
  // if you don't like those defaults, you can set your own LIBDEFLATE_MAXSIZE
end;

initialization
  InitializeUnit;

end.

