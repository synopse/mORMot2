/// Framework Core Cryptographic Process (Hashing and Cypher)
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.crypt.core;

{
  *****************************************************************************

   High-Performance Cryptographic Features shared by all framework units
    - Low-Level Memory Buffers Helper Functions
    - 256-bit BigInt Low-Level Computation for ECC
    - AES Encoding/Decoding with optimized asm and AES-NI/CLMUL support
    - AES-256 Cryptographic Pseudorandom Number Generator (CSPRNG)
    - SHA-2 SHA-3 Secure Hashing
    - HMAC Authentication over SHA-256
    - PBKDF2 Key Derivation over SHA-256 and SHA-3
    - Digest/Hash to Hexadecimal Text Conversion
    - Deprecated MD5 SHA-1 Algorithms
    - Non Cryptographic Random Generators for Testing or IV Filling

   Validated against OpenSSL. Faster than OpenSSL on x86_64 (but AES-GCM).

  *****************************************************************************

   Original Copyright Notices of some Open Source implementations, included
   with (deep) refactoring (other routines are our own coding):
   - aes_pascal, keccak_pascal: (c) Wolfgang Ehrhardt under zlib license
   - KeccakPermutationKernel MMX/i386: (c) Eric Grange
   - Andy Polyakov's keccak1600-avx2.pl from the CRYPTOGAMS project
   - MD5_386.asm: (c) Maxim Masiutin - Ritlabs, SRL
   - sha512-x86: (c) Project Nayuki under MIT license
   - sha512-x64sse4, sha256-sse4, crc32c64: (c) Intel Corporation w/ OS licence

   Legal Notice: as stated by our LICENSE.md terms, make sure that you comply
   to any restriction about the use of cryptographic software in your country.

}

interface

{$I ..\mormot.defines.inc}

uses
  classes,
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.os.security, // low-level Windows Security API
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.rtti,
  mormot.core.buffers;


type
  /// class of Exceptions raised by this unit
  ESynCrypto = class(ESynException);

{$ifdef ASMX64NOTPIC}
  {$ifdef ASMAESNI}          // compiler supports asm with aesenc/aesdec opcodes
    {$define USEAESNI}
    {$define USEAESNI64}
    {$define USEAESNICTR}    // 8x interleaved aesni
    {$ifdef ASMX64AVX0}      // Delphi x86_64 SSE asm is buggy before XE7
      {$define USECLMUL}     // pclmulqdq opcodes
      {$define USEGCMAVX}    // 8x interleaved aesni + pclmulqdq asm for AES-GCM
      {$define USEAESNIHASH} // aesni+sse4.1 32-64-128 aeshash
    {$endif ASMX64AVX0}
  {$endif ASMAESNI}
  {$ifdef OSWINDOWS}
    {$define CRC32C_X64}     // external crc32_iscsi_01 for win64/lin64
    {$define SHA512_X64}     // external sha512_sse4 for win64/lin64
  {$endif OSWINDOWS}
  {$ifdef OSLINUX}
    {$define CRC32C_X64}     // external crc32_iscsi_01.o for win64/lin64
    {$define SHA512_X64}     // external sha512_sse4.o for win64/lin64
  {$endif OSLINUX}
{$endif ASMX64NOTPIC}

{$ifdef ASMX86NOTPIC}        // our x86 asm requires global variables access
  {$define USEAESNI}
  {$define USEAESNI32}
  {$ifdef ASMAESNI}          // compiler supports asm with aesenc/aesdec opcodes
    {$define USECLMUL}       // pclmulqdq opcodes
    {$define USEAESNIHASH}   // aesni+sse4.1 32-64-128 aeshash
    {$define USEAESNICTR}    // 4x interleaved aesni
  {$endif ASMAESNI}
  {$ifdef OSWINDOWS}
    {$define SHA512_X86}     // external sha512-x86.o for win32/lin32
  {$endif OSWINDOWS}
  {$ifdef OSLINUX}
    {$define SHA512_X86}     // external sha512-x86.o for win32/lin32
  {$endif OSLINUX}
{$endif ASMX86NOTPIC}

{$ifdef CPUAARCH64}
  {$ifdef ARMV8STATIC}
    // AARCH64 armv8.o AES/GCM opcodes on Linux/Android/macOS/WinArm
    {$define USEARMCRYPTO}
    {$define USEAESCTRHW}   // 4x interleaved ARMv8 AES
  {$endif ARMV8STATIC}
  {$ifdef OSLINUXANDROID}
    {$define USEARMSHA}
    // AARCH64 sha256armv8.o are only validated on Linux yet
  {$endif OSLINUXANDROID}
{$endif CPUAARCH64}

{$ifdef USEAESNICTR}
  {$define USEAESCTRHW}
{$endif USEAESNICTR}


{ ****************** Low-Level Memory Buffers Helper Functions }

/// apply the A = A XOR B operation to the supplied binary buffers of 16 bytes
procedure XorBlock16(A, B: PPtrIntArray);
  {$ifdef HASINLINE}inline;{$endif} overload;

/// apply the B = A XOR C operation to the supplied binary buffers of 16 bytes
procedure XorBlock16(A, B, C: PPtrIntArray);
 {$ifdef HASINLINE}inline;{$endif} overload;

/// logical XOR memory buffers with a 32-bit mask, as done e.g. during HMAC
// - fill all dst[] cardinals, by 128-bit chunks (e.g. last = 15 or 31):
// ! dst[i] := src[i] xor mask;
procedure Xor32By128(dst, src: PCardinalArray; last: PtrUInt; mask: cardinal);

/// logical "dst := dst XOR src" of 256-bit = 32 bytes
procedure Xor256(dst, src: PPtrIntArray);
  {$ifdef CPU64} inline;{$endif}

/// logical "dst := dst XOR src" of 512-bit = 64 bytes - use SSE2 on Intel/AMD
procedure Xor512(dst, src: PPtrIntArray);
  {$ifndef ASMINTEL} inline;{$endif}

/// efficient "dst := src" Move of 512-bit = 64 bytes - use SSE2 on Intel/AMD
procedure Move512(dst, src: PPtrIntArray);
  {$ifndef ASMINTEL} inline;{$endif}

// little endian fast conversion of 160 bits = 5 integers values
// - use fast bswap asm in x86/x64 mode
procedure bswap160(s, d: PIntegerArray);

// little endian fast conversion of 256-bit = 8 integers = 32 bytes values
// - use fast bswap asm in x86/x64 mode
procedure bswap256(s, d: PIntegerArray);

/// low-level function able to derivate a 0..1 floating-point from 128-bit of data
// - used e.g. by TAesPrng.RandomExt
// - only the lower part of P^ will be used for derivation thanks to AES input
function Hash128ToExt(P: PHash128Rec): TSynExtended;
 {$ifdef FPC} inline; {$endif} { Delphi has troubles inlining floats results }

/// low-level function able to derivate a [0..1) 64-bit floating-point from 128-bit of data
// - used e.g. by TAesPrng.RandomDouble
// - only the higher part of P^ will be used for derivation thanks to AES input
function Hash128ToDouble(P: PHash128Rec): double;
 {$ifdef FPC} inline; {$endif}

/// low-level function able to derivate a [0..1) 32-bit floating-point from 128-bit of data
// - only the lower part of P^ will be used for derivation thanks to AES input
function Hash128ToSingle(P: PHash128Rec): single;
 {$ifdef FPC} inline; {$endif}

/// entry point of the raw MD5 transform function - for low-level use
procedure RawMd5Compress(var Hash; Data: pointer);

/// entry point of the raw SHA-1 transform function - for low-level use
procedure RawSha1Compress(var Hash; Data: pointer);

/// entry point of the raw SHA-256 transform function - for low-level use
procedure RawSha256Compress(var Hash; Data: pointer);

/// entry point of the raw SHA-512 transform function - for low-level use
procedure RawSha512Compress(var Hash; Data: pointer);

type
  /// the prototype of our SCrypt() raw function
  TSCriptRaw = function(const Password: RawUtf8; const Salt: RawByteString;
    N, R, P, DestLen: PtrUInt): RawByteString;

  /// the prototype of our Argon2id() raw function
  TArgon2Raw = function(const Password: RawUtf8; const Salt: RawByteString;
    M, T, P: cardinal; DestLen: PtrUInt): RawByteString;

var
  /// 32-bit truncation of GoLang runtime aeshash, using aesni opcode
  // - just a wrapper around AesNiHash128() with proper 32-bit zeroing
  // - Assigned(AesNiHash32) only if AES-NI and SSE 3 are available on this CPU
  // - faster than any SSE4.2 crc32c function, with less collision
  // - warning: the hashes will be consistent only during a process: at startup,
  // AesNiHashAntiFuzzTable is computed to prevent attacks on forged input
  // - DefaultHasher() is assigned to this function, when available on the CPU
  AesNiHash32: THasher;

  /// 64-bit aeshash as implemented in GoLang runtime, using aesni opcode
  // - is the fastest and probably one of the safest non-cryptographic hash
  // - just a wrapper around AesNiHash128() with proper 64-bit zeroing
  // - Assigned(AesNiHash64) only if AES-NI and SSE 3 are available on this CPU
  // - warning: the hashes will be consistent only during a process: at startup,
  // AesNiHashAntiFuzzTable is computed to prevent attacks on forged input
  // - DefaultHasher64() is assigned to this function, when available on the CPU
  AesNiHash64: function(seed: QWord; data: pointer; len: PtrUInt): QWord;

  /// 128-bit aeshash as implemented in GoLang runtime, using aesni opcode
  // - access to the raw function implementing both AesNiHash64 and AesNiHash32
  // - Assigned(AesNiHash128) only if AES-NI and SSE 3 are available on this CPU
  // - warning: the hashes will be consistent only during a process: at startup,
  // AesNiHashAntiFuzzTable is computed to prevent attacks on forged input
  // - DefaultHasher128() is assigned to this function, when available on the CPU
  AesNiHash128: procedure(hash: PHash128; data: pointer; len: PtrUInt);

  /// BCrypt raw implementation function - injected by mormot.crypt.other.pas
  // - Cost should be in range 4..31 and Salt '' or exactly 22 characters (128-bit)
  // - returns e.g. '$2b$12$GhvMmNVjRW29ulnudl.LbuAnUtN/LRfe1JsBm1Xu6LE3059z5Tr8m'
  BCrypt: function(const Password: RawUtf8; const Salt: RawUtf8 = '';
    Cost: byte = 12; HashPos: PInteger = nil; PreSha256: boolean = false): RawUtf8;

  /// SCrypt raw implementation function
  // - injected by mormot.crypt.openssl.pas or by mormot.crypt.other.pas (slower)
  // - as defined by http://www.tarsnap.com/scrypt.html and RFC 7914
  // - for password storage and interactive login, consider SCryptHash() from
  // this unit with default N=65536=2^16, R=8, P=2 (148ms and 64MB of RAM)
  // - for local key derivation (e.g. file encryption) consider using this
  // function directly with e.g. N=1048576=2^20, R=8, P=1 (1.23s and 1GB) to
  // compute the binary encryption key
  SCrypt: TSCriptRaw;

  /// Argon2id raw implementation function
  // - injected by mormot.crypt.openssl.pas with OpenSSL 3.2 and later, so is
  // nil if no such library is available
  // - as defined by RFC 9106, with M the memory size in KB, T the number of
  // passes and P the degree of parallelism (lanes)
  // - for password storage and interactive login, consider Argon2idHash() from
  // mormot.crypt.secure.pas with default M=65536 (64MB), T=3 and P=4
  Argon2id: TArgon2Raw;


{ *************** 256-bit BigInt Low-Level Computation for ECC }

/// optimized 128-bit addition (with Intel/AMD asm) - used by ecc256r1
procedure _inc128(var Value: THash256Rec; var Added: THash128Rec);
  {$ifndef ASMINTEL} inline; {$endif}

/// optimized 64-bit addition (with Intel/AMD asm) - used by ecc256r1
procedure _inc64(var Value: THash128Rec; var Added: QWord);
  {$ifndef ASMINTEL} inline; {$endif}

{$ifndef ASMARM64} // mormot.core.base.asmarm.inc has its own ARMv8 asm

/// optimized 256-bit addition (with Intel/AMD asm) - used by ecc256r1
function _add256(out Output: THash256Rec; const Left, Right: THash256Rec): PtrUInt;
  {$ifndef ASMINTEL} inline; {$endif}

/// optimized 256-bit substraction (with Intel/AMD asm) - used by ecc256r1
function _sub256(out Output: THash256Rec; const Left, Right: THash256Rec): PtrUInt;
  {$ifndef ASMINTEL} inline; {$endif}

/// optimized 256-bit addition (with Intel/AMD asm) - used by ecc256r1
function _inc256(var Value: THash256Rec; const Added: THash256Rec): PtrUInt;
  {$ifndef ASMINTEL} inline; {$endif}

/// optimized 256-bit substraction (with Intel/AMD asm) - used by ecc256r1
function _dec256(var Value: THash256Rec; const Subs: THash256Rec): PtrUInt;
  {$ifndef ASMINTEL} inline; {$endif}

/// 128-to-256-bit multiplication (with Intel/AMD asm) - used by ecc256r1
procedure _mult128({$ifdef FPC}constref{$else}const{$endif} l, r: THash128Rec;
  out product: THash256Rec);
  {$ifndef ASMINTEL} inline; {$endif}

/// 256-to-512-bit multiplication (with Intel/AMD asm) - used by ecc256r1
procedure _mult256(out Output: THash512Rec; const Left, Right: THash256Rec);
  {$ifndef ASMINTEL} inline; {$endif}

/// right shift of 1 bit of a 256-bit value - used by ecc256r1
procedure _rshift1(var V: THash256Rec);
  {$ifdef HASINLINE}{$ifndef ASMX64}inline;{$endif}{$endif}

/// left shift of 1 bit of a 256-bit value - used by ecc256r1
function _lshift1(var V: THash256Rec): PtrUInt;
  {$ifdef HASINLINE}inline;{$endif}

/// returns sign of 256-bit Left - Right comparison - used by ecc256r1
function _cmp256(const Left, Right: THash256Rec): integer;
  {$ifdef HASINLINE}{$ifndef ASMX64}inline;{$endif}{$endif}

{$endif ASMARM64}

/// 256-to-512-bit ^2 computation - used by ecc256r1
procedure _square256(out Output: THash512Rec; const Left: THash256Rec);
  {$ifndef ASMINTEL} inline; {$endif}

/// move and change endianness of a 256-bit value - not as 32-bit bswap256()
// - warning: this code requires dest <> source
procedure _bswap256(dest, source: PQWordArray);

// computes Output = Input shl Shift, returning carry, of a 256-bit value
// - can modify in place (if Output == Input). 0 < Shift < 64
function _lshift(var Output: THash256Rec; const Input: THash256Rec; Shift: integer): QWord;

/// compute the highest bit set of a 256-bit value - used by ecc256r1
function _numbits256(const V: THash256Rec): integer;
  {$ifdef FPC}inline;{$endif}

{$ifdef ASMINTEL} { x86_64/i386 asm sub-routines for mormot.crypt.rsa }

/// add of two TBigInt 512/1024-bit buffers - as used by mormot.crypt.rsa
function _xasmadd(Value, Adds: pointer; Carry: PtrUInt): PtrUInt;

/// sub of two TBigInt 512/1024-bit buffers - as used by mormot.crypt.rsa
function _xasmsub(Value, Subs: pointer; Carry: PtrUInt): PtrUInt;

/// mul-by-integer of a TBigInt 256/512-bit buffer - as used by mormot.crypt.rsa
function _xasmmul(Src, Dst: pointer; Factor, Carry: PtrUInt): PtrUInt;

/// mul-and-add of a TBigInt 256/512-bit buffer - as used by mormot.crypt.rsa
function _xasmmuladd(Src, Dst: pointer; Factor, Carry: PtrUInt): PtrUInt;

/// div-by-integer of a TBigInt 512/1024-bit buffer - as used by mormot.crypt.rsa
function _xasmdiv(Value: pointer; Factor, Carry: PtrUInt): PtrUInt;

/// mod-by-integer of a TBigInt 512/1024-bit buffer - as used by mormot.crypt.rsa
function _xasmmod(Value: pointer; Factor, Carry: PtrUInt): PtrUInt;

/// fast diagonal mul-and-add helper as used by TBigInt.Square with Count > 0
procedure _xasmsquarediagonal(Src, Dst: pointer; Count: PtrUInt);

const
  _xasmaddn    = SizeOf(pointer) * 16; // 512/1024 bits per call
  _xasmsubn    = SizeOf(pointer) * 16; // 512/1024 bits per call
  _xasmmuln    = SizeOf(pointer) * 8;  // 256/512  bits per call
  _xasmmuladdn = SizeOf(pointer) * 8;  // 256/512  bits per call
  _xasmdivn    = SizeOf(pointer) * 16; // 512/1024 bits per call
  _xasmmodn    = SizeOf(pointer) * 16; // 512/1024 bits per call

{ x86_64/i386 asm specific mormot.crypt.ecc256r1 computation }
procedure _mmodP(out Output: THash256Rec; var Product: THash512Rec);
{$endif ASMINTEL}


{ *************** AES Encoding/Decoding with optimized asm and AES-NI support }

const
  /// power of two for a standard AES block size during cypher/uncypher
  // - used as "1 shl AES_SHIFT" or "1 shr AES_SHIFT" for fast */div
  AES_SHIFT = 4;
  /// bit mask for fast modulo of AES block size
  AES_MOD = 15;
  /// the AES-GCM GMAC size (in bytes)
  GMAC_SIZE = SizeOf(THash128);

type
  /// 128-bit memory block for AES data cypher/uncypher
  TAesBlock = THash128;
  PAesBlock = ^TAesBlock;
  /// 256-bit memory block for maximum AES key storage
  TAesKey = THash256;

/// quickly check if the supplied number of bits is either 128, 192 or 256
function ValidAesKeyBits(bits: cardinal): boolean;
  {$ifdef HASINLINE} inline; {$endif}

type
  /// internal low-level static engine to handle raw AES cypher/uncypher
  // - this is the default Electronic codebook (ECB) mode
  // - will use AES-NI hardware instructions, if available
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance as a static memory copy
  // - do not use this raw data structure, but TAesFast[] high-level classes
  {$ifdef USERECORDWITHMETHODS}
  TAes = record
  {$else}
  TAes = object
  {$endif USERECORDWITHMETHODS}
  private
    RK: packed array[0 .. 14] of TAesBlock; // asm expects this as first field
    iv: THash128Rec;                 // IV or CTR used e.g. by GCM or TAesPrng
    buf: THash128Rec;                // work buffer used e.g. by GCM
    DoBlock: procedure(const Ctxt, Source, Dest); // set at runtime from HW
    {$ifdef USEAESNI32}
    AesNi32: pointer;                // xmm7 AES-NI raw encoding function for i386
    {$endif USEAESNI32}
    Flags: set of (aesInitialized, aesNi, aesNiSse41);
    Rounds: byte;                    // number of AES rounds
  public
    /// key size in bits (128/192/256)
    KeyBits: integer;
    /// to be called if this TAes was not filled with zeros, e.g. not used as
    // TObject field or global variable, but simply declared on the local stack
    procedure InitOnStack;
      {$ifdef FPC}inline;{$endif}
    /// Initialize AES context for cypher
    // - first method to call before using this object for encryption
    // - KeySize is in bits, i.e. 128, 192 or 256
    function EncryptInit(const Key; KeySize: cardinal): boolean;
    /// Initialize AES context for cipher, using CSPRNG as transient key source
    // - used e.g. by TAesSignature or Random128() for their initialization
    // - Bits=0 will instantiate AES-128 or AES-256 if HasHWAes is available
    procedure EncryptInitRandom(Bits: integer = 0);
    /// encrypt an AES data block into another data block
    // - this method is thread-safe, unless you call EncryptInit/DecryptInit
    procedure Encrypt(const BI: TAesBlock; var BO: TAesBlock); overload;
      {$ifdef FPC}inline;{$endif}
    /// encrypt an AES data block
    // - this method is thread-safe, unless you call EncryptInit/DecryptInit
    procedure Encrypt(var B: TAesBlock); overload;
      {$ifdef FPC}inline;{$endif}

    /// Initialize AES context for uncypher
    // - first method to call before using this object for decryption
    // - KeySize is in bits, i.e. 128, 192 or 256
    // - note that any stack-allocated TAes instance requires a InitOnStack call
    // before calling this method (nothing is expected if a zeroed TObject field)
    function DecryptInit(const Key; KeySize: cardinal): boolean;
    /// Initialize AES context for uncypher, from another TAes.EncryptInit
    // - note that any stack-allocated TAes instance requires a InitOnStack call
    // before calling this method (nothing is expected if a zeroed TObject field)
    function DecryptInitFrom(const Encryption: TAes; const Key;
      KeySize: cardinal): boolean;
    /// decrypt an AES data block
    // - this method is thread-safe, unless you call EncryptInit/DecryptInit
    procedure Decrypt(var B: TAesBlock); overload;
      {$ifdef FPC}inline;{$endif}
    /// decrypt an AES data block into another data block
    // - this method is thread-safe, unless you call EncryptInit/DecryptInit
    procedure Decrypt(const BI: TAesBlock; var BO: TAesBlock); overload;
      {$ifdef FPC}inline;{$endif}

    /// Finalize AES contexts for both cypher and uncypher
    // - would fill the TAes instance with zeros, for (paranoid) safety
    procedure Done;  {$ifdef FPC}inline;{$endif}

    /// generic initialization method for AES contexts
    // - call either EncryptInit() either DecryptInit() method
    function DoInit(const Key; KeySize: cardinal; doEncrypt: boolean): boolean;
    /// perform the AES cypher or uncypher to continuous memory blocks
    // - call either Encrypt() either Decrypt() method
    procedure DoBlocks(pIn, pOut: PAesBlock; out oIn, oOut: PAesBLock;
      Count: integer; doEncrypt: boolean); overload;
    /// perform the AES cypher or uncypher to continuous memory blocks
    // - call either Encrypt() either Decrypt() method
    procedure DoBlocks(pIn, pOut: PAesBlock; Count: integer;
      doEncrypt: boolean); overload;
    /// performs AES-OFB encryption and decryption on whole blocks
    // - may be called instead of TAesOfb when only a raw TAes is available
    // - as used e.g. by mormot.db.raw.sqlite3.static.pas for its DB encryption
    // - this method is thread-safe, and is optimized for AES-NI on x86_64
    procedure DoBlocksOfb(piv: PAesBlock; src, dst: pointer;
      blockcount: PtrUInt);
    /// performs AES-CTR NIST encryption and decryption on whole blocks
    // - may be called instead of TAesCtr when only a raw TAes is available
    // - as used e.g. by mormot.db.raw.sqlite3.static.pas for its DB encryption
    // - thread-safe on x86_64/ARM64, with interleaved AES hardware acceleration
    procedure DoBlocksCtr(piv: PAesBlock; src, dst: pointer;
      blockcount: PtrUInt);
      {$ifdef FPC}inline;{$endif}
    /// TRUE if the context was initialized via EncryptInit/DecryptInit
    function Initialized: boolean;
      {$ifdef FPC}inline;{$endif}
  end;

  /// points to one TAes encryption/decryption instance
  PAes = ^TAes;

  /// points to one TAesGcmEngine encryption/decryption instance
  PAesGcmEngine = ^TAesGcmEngine;

  /// internal low-level static engine to handle raw AES-GCM processing
  // - implements standard AEAD (authenticated-encryption with associated-data)
  // algorithm, as defined by NIST Special Publication 800-38D
  // - will use AES-NI/CLMUL or ARMv8 AES/PMULL instructions if available
  // - do not use this raw data structure, but TAesFast[mGCM] with proper padding,
  // unless you work on small messages (a few bytes) and require
  {$ifdef USERECORDWITHMETHODS}
  TAesGcmEngine = record
  {$else}
  TAesGcmEngine = object
  {$endif USERECORDWITHMETHODS}
  private
    /// standard AES encryption context
    aes: TAes;
    /// internal AES-GCM state structure
    state: record
      /// ghash value of the Authentication Data
      aad_ghv: TAesBlock;
      /// ghash value of the Ciphertext
      txt_ghv: TAesBlock;
      /// ghash H current value
      ghash_h: TAesBlock;
      /// number of Authentication Data bytes processed
      aad_cnt: TQWordRec;
      /// number of bytes of the Ciphertext
      atx_cnt: TQWordRec;
      /// initial 32-bit ctr val - to be reused in Final()
      y0_val: integer;
      /// current 0..15 position in encryption block
      blen: byte;
      /// the state of this context
      flags: set of (flagFinalComputed, flagFlushed, flagCLMUL, flagAVX);
    end;
    /// 4KB lookup table for fast Galois Finite Field multiplication
    // - is defined as last field of the object for better code generation
    // - only first 256 bytes and last 32 bytes are used in flagAVX mode
    // - ARM PMULL uses the first 96 bytes for reflected H, H^2, H^3, H^4
    //   and their XORed 64-bit halves for Karatsuba multiplication
    gf_t4k: array[byte] of THash128Rec;
    /// build the gf_t4k[] internal table from current state.ghash_h
    procedure Make4K_Table;
    /// compute a * ghash_h in Galois Finite Field 2^128 using gf_t4k[]
    procedure gf_mul_h_pas(var a: TAesBlock);
    /// low-level AES-CTR encryption
    procedure internal_crypt(ptp, ctp: PByte; ILen: PtrUInt);
    /// low-level GCM authentication
    procedure internal_auth(ctp: PByte; ILen: PtrUInt;
      var ghv: TAesBlock; var gcnt: TQWordRec);
    {$ifdef USEARMCRYPTO}
    procedure ArmProcess(src, dst: PByte; ILen: PtrUInt; Encrypt: boolean);
    {$endif USEARMCRYPTO}
    {$ifdef USEGCMAVX}
    function txt_pending: PAesBlock; inline; // = @gf_t4k[254]
    function aad_pending: PAesBlock; inline; // = @gf_t4k[255]
    /// redirected from Encrypt() and Decrypt() in flagAVX mode
    procedure AvxProcess(BufIn, BufOut: PByte; Count: cardinal; Encrypt: boolean);
    procedure AvxAuth(p: PByte; len: PtrInt; pending: PAesBlock; var count: TQWordRec);
    {$endif USEGCMAVX}
  public
    /// initialize the AES-GCM structure for the supplied Key
    function Init(const Key; KeyBits: PtrInt; AllowAvx: boolean = true): boolean;
    /// start AES-GCM encryption with a given Initialization Vector
    // - IV_len is in bytes use 12 for exact IV setting, otherwise the
    // supplied buffer will be hashed using gf_mul_h()
    function Reset(pIV: PHash128Rec; IV_len: PtrInt): boolean;
    /// copy this AES-GCM engine key and state into another instance
    procedure Clone(another: PAesGcmEngine);
    /// encrypt a buffer with AES-GCM, updating the associated authentication data
    function Encrypt(ptp, ctp: pointer; ILen: PtrInt): boolean;
    /// decrypt a buffer with AES-GCM, updating the associated authentication data
    // - also validate the GMAC with the supplied ptag/tlen if ptag<>nil, and
    // return false if the authentication doesn't match - the AES-CTR phase is
    // skipped by the dual pass process only, not by the single pass branches
    function Decrypt(ctp, ptp: pointer; ILen: PtrInt;
      ptag: pointer = nil; tlen: PtrInt = 0): boolean;
    /// update the authentication data of the cipher text
    // - same as Decrypt() without the AES-CTR phase - but also requires a Reset
    function Auth(ctp: pointer; ILen: PtrInt): boolean;
    /// append some data to be authenticated, but not encrypted
    function Add_AAD(pAAD: pointer; aLen: PtrInt): boolean;
    /// finalize the AES-GCM encryption, returning the authentication tag
    // - will also flush the AES context to avoid forensic issues, unless
    // andDone is forced to false
    function Final(out tag: TAesBlock; andDone: boolean = true): boolean;
    /// flush the AES context to avoid forensic issues
    // - do nothing if Final() has been already called
    procedure Done;
    /// single call AES-GCM encryption and authentication process
    // - mostly used for testing purpose with reference vectors
    function FullEncryptAndAuthenticate(const Key; KeyBits: PtrInt;
      pIV, pAAD, ptp, ctp: pointer; IV_len, aLen, pLen: PtrInt;
      out tag: TAesBlock; allowavx: boolean = true): boolean;
    /// single call AES-GCM decryption and verification process
    // - mostly used for testing purpose with reference vectors
    function FullDecryptAndVerify(const Key; KeyBits: PtrInt;
      pIV, pAAD, ctp, ptp, ptag: pointer; IV_len, aLen, pLen, tLen: PtrInt;
      allowavx: boolean = true): boolean;
  end;

  /// transient simple digital signature of a 32-bit number/ID using AES-128
  // - typical use is e.g. TRestServerAuthenticationHttpAbstract cookie process
  // when TBinaryCookieGenerator from mormot.crypt.secure is overkill since
  // TRestServer maintains a list of active sessions with proper expiration
  // - uses a 96-bit signature with AES encryption as secure MAC with a random
  // nonce (stored in TAes.iv), which is similar to CMAC or TLS/AES-GCM
  // - modern standards consider this sufficient for authenticity in scenarios
  // with limited message volumes (not billions of tokens issued per secret key)
  {$ifdef USERECORDWITHMETHODS}
  TAesSignature = record
  {$else}
  TAesSignature = object
  {$endif USERECORDWITHMETHODS}
  private
    fEngine: TAes; // hidden internal AES-128 state (storing mask in iv)
  public
    /// create the transient random secret key needed for this process
    // - the internal secret can't be persisted, and will remain in memory
    procedure Init;
    /// compute the 128-bit digital signature from a given 32-bit value <> 0
    procedure Generate(aValue: cardinal; aSignature: PHash128Rec);
    /// compute a 32-chars hexadecimal cookie from a given 32-bit value
    function GenerateCookie(aValue: cardinal): RawUtf8;
    /// check and extract the 32-bit value from a 128-bit digital signature
    // - return 0 if the signature is invalid, or the decoded 32-bit value
    function Validate(aSignature: PHash128Rec): cardinal;
    /// check and extract the 32-bit value from 32-chars hexadecimal cookie
    // - return 0 if the cookie is invalid, or the decoded 32-bit value
    function ValidateCookie(aHex: PUtf8Char; aHexLen: PtrInt): cardinal; overload;
    /// check and extract the 32-bit value from 32-chars hexadecimal cookie
    // - return 0 if the cookie is invalid, or the decoded 32-bit value
    function ValidateCookie(const aCookie: RawUtf8): cardinal; overload;
      {$ifdef HASSAFEINLINE} inline; {$endif}
    /// extract the 32-bit value from a 128-bit digital signature
    // - without validating the AES-128 signature itself
    // - could be used e.g. when Validate() has already been called once
    function Extract(const aSignature: THash128Rec): cardinal; overload;
      {$ifdef FPC} inline; {$endif}
    /// extract the 32-bit value from a 32-chars hexadecimal bearer
    // - without validating the AES-128 signature itself
    // - could be used e.g. when Validate() has already been called once
    function Extract(aHex: PUtf8Char): cardinal; overload;
  end;
  PAesSignature = ^TAesSignature;

  /// the AES chaining modes implemented by this unit
  // - mEcb is unsafe and should not be used as such
  // - mC64 is a non standard AES-CTR mode with 64-bit CRC - use mCtr for NIST
  // - mCfc, mOfc and mCtc are non standard AEAD modes with 256-bit crc32c
  // - matching algo names are e.g. 'aes-128-cfb', 'aes-256-ctc' or 'aes-256-gcm'
  TAesMode = (
    mEcb,
    mCbc,
    mCfb,
    mOfb,
    mC64,
    mCtr,
    mCfc,
    mOfc,
    mCtc,
    mGcm);

  /// class-reference type (metaclass) of an AES cypher/uncypher
  TAesAbstractClass = class of TAesAbstract;

  TAesAbstractClasses = array[TAesMode] of TAesAbstractClass;

  {$M+}
  /// handle AES cypher/uncypher with chaining
  // - use any of the inherited implementation, corresponding to the chaining
  // mode required - TAesEcb, TAesCbc, TAesCfb, TAesOfb and TAesCtr classes to
  // handle in ECB, CBC, CFB, OFB and CTR mode (including PKCS7-like padding)
  TAesAbstract = class
  protected
    fKeySize: cardinal;
    fKeySizeBytes: cardinal;
    fKey: TAesKey;
    fIV: TAesBlock;
    fAlgoMode: TAesMode;
    fIVUpdated: boolean; // so you can chain Encrypt/Decrypt() calls
    procedure AfterCreate; virtual; // circumvent Delphi bug about const aKey
    function InternalCopy: TAesAbstract; // copy main properties for Clone()
    function DecryptPkcs7Len(var InputLen, ivsize: PtrInt; Input: pointer;
      IVAtBeginning, RaiseESynCryptoOnError: boolean): boolean;
  public
    /// Initialize AES context for cypher
    // - first method to call before using this class
    // - KeySize is in bits, i.e. either 128, 192 or 256
    // - warning: aKey is an untyped constant, i.e. expects a raw set of memory
    // bytes: do NOT use assign it with a string or a TBytes instance: you would
    // use the pointer to the data as key - either digest the string via
    // CreateFromPbkdf2 or use Create(TBytes)
    constructor Create(const aKey; aKeySizeBits: cardinal;
      aIV: PAesBlock = nil); reintroduce; overload; virtual;
    /// Initialize AES context for AES-128 cypher
    // - first method to call before using this class
    // - just a wrapper around Create(aKey,128);
    constructor Create(const aKey: THash128); reintroduce; overload;
    /// Initialize AES context for AES-256 cypher
    // - first method to call before using this class
    // - just a wrapper around Create(aKey,256);
    constructor Create(const aKey: THash256); reintroduce; overload;
    /// Initialize AES context for AES-256 cypher
    // - first method to call before using this class
    // - here, aKey is expected to be a 128-bit, 192-bit or 256-bit TBytes,
    // i.e. with 16, 24 or 32 bytes
    constructor Create(const aKey: TBytes); reintroduce; overload;
    /// Initialize AES context for cypher, from some TAesPrng random bytes
    // - may be used to hide some sensitive information from memory, like
    // CryptDataForCurrentUser but with a temporary key
    constructor CreateTemp(aKeySize: cardinal);
    {$ifndef PUREMORMOT2}
    /// Initialize AES context for cypher, from SHA-256 hash
    // - here the Key is supplied as a string, and will be hashed using SHA-256
    // via the Sha256Weak proprietary algorithm - to be used only for backward
    // compatibility of existing code
    // - since Sha256Weak() is deprecated, consider using the more secure
    // (and more standard and proven) CreateFromPbkdf2() constructor
    constructor CreateFromSha256(const aKey: RawUtf8); deprecated;
    {$endif PUREMORMOT2}
    /// Initialize AES context for cypher, from Pbkdf2HmacSha256 derivation
    // - here the Key is supplied as a string, and will be hashed using
    // Pbkdf2HmacSha256 with the specified salt and rounds
    constructor CreateFromPbkdf2(const aKey: RawUtf8; const aSalt: RawByteString;
      aRounds: integer);
    /// compute a class instance similar to this one
    // - could be used to have a thread-safe re-use of a given encryption key
    function Clone: TAesAbstract; virtual;
    /// compute a class instance similar to this one, for performing the
    // reverse encryption/decryption process using the identical key
    // - this default implementation calls Clone, but CFB/OFB/CTR chaining modes
    // using only AES encryption (i.e. inheriting from TAesAbstractEncryptOnly)
    // will return self to avoid creating two instances
    function CloneEncryptDecrypt: TAesAbstract; virtual;
    /// release the used instance memory and resources
    // - also fill the secret fKey buffer with zeros, for safety
    destructor Destroy; override;
    /// quick check if this cipher is available on the system
    // - this default implementation returns true
    // - TAesAbstractOsl.IsAvailable returns false if OpenSSL is not installed
    class function IsAvailable: boolean; virtual;

    /// perform the AES cypher in the corresponding mode to Count bytes
    // - when used in block chaining mode, you should have set the IV property
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); virtual; abstract;
    /// perform the AES un-cypher in the corresponding mode to Count bytes
    // - when used in block chaining mode, you should have set the IV property
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); virtual; abstract;

    /// encrypt a memory buffer using a PKCS7 padding pattern
    // - PKCS7 padding is described in RFC 5652 - it will add up to 16 bytes to
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    // - if IVAtBeginning is TRUE, a random 128-bit Initialization Vector will
    // be generated by TAesPrng and stored at the beginning of the output buffer
    // - if TrailerLen is <> 0, some last bytes will be reserved in output buffer
    function EncryptPkcs7(const Input: RawByteString;
      IVAtBeginning: boolean = false; TrailerLen: PtrInt = 0): RawByteString; overload;
    /// decrypt a memory buffer using a PKCS7 padding pattern
    // - PKCS7 padding is described in RFC 5652 - it will trim up to 16 bytes from
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    // - if IVAtBeginning is TRUE, the Initialization Vector will be taken
    // from the beginning of the input binary buffer
    // - if RaiseESynCryptoOnError=false, returns '' on any decryption error
    // - if TrailerLen is <> 0, some last bytes from Input will be ignored
    function DecryptPkcs7(const Input: RawByteString; IVAtBeginning: boolean = false;
      RaiseESynCryptoOnError: boolean = true; TrailerLen: PtrInt = 0): RawByteString; overload;
    /// encrypt a memory buffer using a PKCS7 padding pattern
    // - PKCS7 padding is described in RFC 5652 - it will add up to 16 bytes to
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    // - if IVAtBeginning is TRUE, a random Initialization Vector will be
    // generated by TAesPrng and stored at the beginning of the output buffer
    function EncryptPkcs7(const Input: TBytes;
      IVAtBeginning: boolean = false; TrailerLen: PtrInt = 0): TBytes; overload;
    /// decrypt a memory buffer using a PKCS7 padding pattern
    // - PKCS7 padding is described in RFC 5652 - it will trim up to 16 bytes from
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    // - if IVAtBeginning is TRUE, the Initialization Vector will be taken
    // from the beginning of the input binary buffer
    // - if RaiseESynCryptoOnError=false, returns [] on any decryption error
    function DecryptPkcs7(const Input: TBytes; IVAtBeginning: boolean = false;
      RaiseESynCryptoOnError: boolean = true; TrailerLen: PtrInt = 0): TBytes; overload;
    /// compute how many bytes would be needed in the output buffer, when
    // encrypte using a PKCS7 padding pattern
    // - could be used to pre-compute the OutputLength for EncryptPkcs7Buffer()
    // - PKCS7 padding is described in RFC 5652 - it will add up to 16 bytes to
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    function EncryptPkcs7Length(InputLen: cardinal; IVAtBeginning: boolean): cardinal;
      {$ifdef HASINLINE}inline;{$endif}
    /// encrypt a memory buffer using a PKCS7 padding pattern
    // - PKCS7 padding is described in RFC 5652 - it will add up to 16 bytes to
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    // - use EncryptPkcs7Length() function to compute the actual needed length
    // - if IVAtBeginning is TRUE, a random Initialization Vector will be
    // generated by TAesPrng and stored at the beginning of the output buffer
    // - returns TRUE on success, FALSE if OutputLen is not correct - you should
    // use EncryptPkcs7Length() to compute the exact needed number of bytes
    function EncryptPkcs7Buffer(Input, Output: pointer; InputLen, OutputLen: PtrUInt;
      IVAtBeginning: boolean): boolean;
    /// decrypt a memory buffer using a PKCS7 padding pattern
    // - PKCS7 padding is described in RFC 5652 - it will trim up to 16 bytes from
    // the input buffer; note this method uses the padding only, not the whole
    // PKCS#7 Cryptographic Message Syntax
    // - if IVAtBeginning is TRUE, the Initialization Vector will be taken
    // from the beginning of the input binary buffer
    // - if RaiseESynCryptoOnError=false, returns '' on any decryption error
    function DecryptPkcs7Buffer(Input: pointer; InputLen: PtrInt;
      IVAtBeginning: boolean; RaiseESynCryptoOnError: boolean = true): RawByteString;
      {$ifdef HASINLINE} inline; {$endif}
    /// decrypt a memory buffer using a PKCS7 padding pattern
    // - as called by DecryptPkcs7Buffer()
    function DecryptPkcs7Var(Input: pointer; InputLen: PtrInt;
      IVAtBeginning: boolean; var Plain: RawByteString): boolean;

    /// just fill the IV with zeros
    procedure IVFillZero;
    /// initialize AEAD (authenticated-encryption with associated-data) nonce
    // - i.e. setup 256-bit MAC computation before next Encrypt/Decrypt call
    // - may be used e.g. for AES-GCM or our custom AES-CTR modes
    // - default implementation, for a non AEAD protocol, returns false
    function MacSetNonce(DoEncrypt: boolean; const RandomNonce: THash256;
      const Associated: RawByteString = ''): boolean; virtual;
    /// returns AEAD (authenticated-encryption with associated-data) MAC
    // - returns a MAC hash (up to 256-bit), computed during the last Encryption
    // - may be used e.g. for TAesGcm or our custom TAesOfc/TAesCfbCr modes
    // - default implementation, for a non AEAD protocol, returns false
    function MacEncryptGetTag(out EncryptMac: THash256): boolean; virtual;
    /// validates an AEAD (authenticated-encryption with associated-data) MAC
    // - check if the MAC computed during the last Decryption matches DecryptMac
    // - default implementation, for a non AEAD protocol, returns false
    function MacDecryptCheckTag(const DecryptMac: THash256): boolean; virtual;
    /// validate if an encrypted buffer matches the stored AEAD MAC
    // - called before the decryption process to ensure the input is not corrupted
    // - default implementation, for a non AEAD protocol, returns false
    function MacCheckError(Encrypted: pointer; Count: cardinal): boolean; virtual;
    /// perform one step PKCS7 encryption/decryption and authentication from
    // a given 256-bit key over a small memory block
    // - wrapper which creates a TAesAbsract instance and calls MacAndCrypt()
    class function MacEncrypt(const Data: RawByteString; const Key: THash256;
      Encrypt: boolean; const Associated: RawByteString = '';
      IV: PAesBlock = nil): RawByteString; overload;
    /// perform one step PKCS7 encryption/decryption and authentication from
    // a given 128-bit key over a small memory block
    // - wrapper which creates a TAesAbstract instance and calls MacAndCrypt()
    class function MacEncrypt(const Data: RawByteString; const Key: THash128;
      Encrypt: boolean; const Associated: RawByteString = '';
      IV: PAesBlock = nil): RawByteString; overload;
    /// perform one step PKCS7 encryption/decryption and authentication with
    // the curent AES instance over a small memory block
    // - returns '' on any (MAC) issue during decryption (Encrypt=false) or if
    // this class does not support AEAD MAC
    // - as used e.g. by CryptDataForCurrentUser()
    // - do not use this abstract class, but TAesGcm/TAesCfc/TAesOfc
    // - TAesCfc/TAesOfc will store a header with its own CRC, so detection
    // of most invalid formats (e.g. from fuzzing input) will occur before any
    // AES/MAC process - for TAesGcm, authentication requires decryption
    // - EndingSize can be used if some custom info is stored at the end of Data
    function MacAndCrypt(const Data: RawByteString; Encrypt, IVAtBeginning: boolean;
      const Associated: RawByteString = ''; EndingSize: cardinal = 0): RawByteString; virtual;

    {$ifndef PUREMORMOT2}
    /// deprecated wrapper able to cypher/decypher any in-memory content
    // - deprecated due to wrong IV process - use AesPkcs7() instead
    class function SimpleEncrypt(const Input: RawByteString; const Key;
      KeySize: integer; Encrypt: boolean; IVAtBeginning: boolean = false;
      RaiseESynCryptoOnError: boolean = true): RawByteString; overload;
    /// deprecated wrapper able to cypher/decypher any file content
    // - deprecated due to wrong IV process - use AesPkcs7File() instead
    class function SimpleEncryptFile(const InputFile, Outputfile: TFileName;
      const Key; KeySize: integer; Encrypt: boolean; IVAtBeginning: boolean = false;
      RaiseESynCryptoOnError: boolean = true): boolean; overload;
    /// deprecated wrapper able to cypher/decypher any in-memory content
    // - deprecated due to wrong IV process - use AesPkcs7() instead
    // - will use Sha256Weak() and PKCS7 padding with the current class mode,
    // so is to be considered as **really** deprecated
    class function SimpleEncrypt(const Input, Key: RawByteString;
      Encrypt: boolean; IVAtBeginning: boolean = false;
      RaiseESynCryptoOnError: boolean = true): RawByteString; overload;
    /// deprecated wrapper able to cypher/decypher any file content
    // - deprecated due to wrong IV process - use AesPkcs7File() instead
    // - will use Sha256Weak() and PKCS7 padding with the current class mode,
    // so is to be considered as **really** deprecated
    class function SimpleEncryptFile(const InputFile, OutputFile: TFileName;
      const Key: RawByteString; Encrypt: boolean; IVAtBeginning: boolean = false;
      RaiseESynCryptoOnError: boolean = true): boolean; overload; deprecated;
    {$endif PUREMORMOT2}

    /// OpenSSL-like Cipher name encoding of this AES engine
    // - return e.g. 'aes-128-cfb' or 'aes-256-gcm'
    // - our TAesC64, TAesCfc, TAesOfc, TAesCtc custom algorithms
    // use non-standard trailing 'c64', 'cfc', 'ofc' and 'ctc' mode names e.g.
    // as 'aes-256-cfc'
    function AlgoName: TShort15; overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// OpenSSL-like Cipher name encoding of this AES engine
    procedure AlgoName(out Result: TShort15); overload;
    /// the chaining mode of this AES engine
    property AlgoMode: TAesMode
      read fAlgoMode;
    /// associated Key Size, in bits (i.e. 128,192,256)
    property KeySize: cardinal
      read fKeySize;
    /// associated Initialization Vector
    // - all modes (except ECB) do expect an IV to be supplied for chaining,
    // before any encryption or decryption is performed
    // - you could also use PKCS7 encoding with IVAtBeginning=true option
    property IV: TAesBlock
      read fIV write fIV;
    /// low-level flag indicating you can call Encrypt/Decrypt several times
    // - i.e. the IV and AEAD MAC are updated after each Encrypt/Decrypt call
    // - is enabled for our internal classes, and also for OpenSSL, but may be
    // disabled for some libraries or APIs (e.g. Windows CryptoApi classes)
    // - if you call EncryptPkcs7/DecryptPkcs7 you don't have to care about it
    property IVUpdated: boolean
      read fIVUpdated;
  end;
  {$M-}

  /// handle AES cypher/uncypher with chaining with our own optimized code
  // - use any of the inherited implementation, corresponding to the chaining
  // mode required - TAesEcb, TAesCbc, TAesCfb, TAesOfb and TAesCtr classes to
  // handle in ECB, CBC, CFB, OFB and CTR mode (including PKCS7-like padding)
  // - this class will use AES-NI hardware instructions, if available
  // - those classes are re-entrant, i.e. that you can call the Encrypt*
  // or Decrypt* methods on the same instance several times
  TAesAbstractSyn = class(TAesAbstract)
  protected
    fIn, fOut: PAesBlock;
    fAes: TAes;
    fAesInit: (initNone, initEncrypt, initDecrypt);
    procedure AfterCreate; override;
    procedure EncryptInit;
    procedure DecryptInit;
    procedure TrailerBytes(count: cardinal);
  public
    /// creates a new instance with the very same values
    // - by design, our classes will use TAes stateless context, so this method
    // will just copy all current static fields to a new instance, by-passing
    // the key creation step and reuse the current state of this instance
    function Clone: TAesAbstract; override;
    /// release the used instance memory and resources
    // - also fill the TAes instance with zeros, for safety
    destructor Destroy; override;
    /// perform the AES cypher in the corresponding mode
    // - this abstract method will set fIn/fOut from BufIn/BufOut
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the corresponding mode
    // - this abstract method will set fIn/fOut from BufIn/BufOut
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// handle AES cypher/uncypher without chaining (ECB)
  // - this mode is known to be less secure than the others, and should not be
  // needed in practice, but from some legacy / unsafe purposes
  // - IV property should be set to a fixed value to encode the trailing bytes
  // of the buffer by a simple XOR - but you should better use the PKC7 pattern
  // - this class will use AES-NI hardware instructions, if available
  // - use TAesFast[mEcb] to retrieve the fastest implementation at runtime
  TAesEcb = class(TAesAbstractSyn)
  public
    /// perform the AES cypher in the ECB mode
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the ECB mode
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// handle AES cypher/uncypher with Cipher-block chaining (CBC)
  // - this class will use AES-NI hardware instructions, if available
  // - expect IV to be set before process, or IVAtBeginning=true
  // - on x86_64, our TAesCbc class is slightly slower than OpenSSL 3.0:
  // $  mormot aes-128-cbc in 4.48ms i.e. 544.9K/s or 1.1 GB/s
  // $  mormot aes-256-cbc in 5.46ms i.e. 446.9K/s or 0.9 GB/s
  // $  openssl aes-128-cbc in 3.23ms i.e. 755.6K/s or 1.6 GB/s
  // $  openssl aes-256-cbc in 4.04ms i.e. 602.9K/s or 1.2 GB/s
  // - also on i386:
  // $  mormot aes-128-cbc in 4.59ms i.e. 530.8K/s or 1.1 GB/s
  // $  mormot aes-256-cbc in 5.45ms i.e. 447.8K/s or 0.9 GB/s
  // $  openssl aes-128-cbc in 3.50ms i.e. 697.1K/s or 1.4 GB/s
  // $  openssl aes-256-cbc in 4.36ms i.e. 558.8K/s or 1.1 GB/s
  // - use TAesFast[mCbc] to retrieve the fastest implementation at runtime
  TAesCbc = class(TAesAbstractSyn)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the CBC mode
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the CBC mode
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;

    /// Kerberos AES-CBC-CTS cypher in the corresponding mode to Count bytes
    // - follow Kerberos CipherText Stealing (CTS) padding from RFC 3962 (not NIST)
    // - this method is not re-entrant and should be called once with process tail
    // - Count is expected to be >= 16 bytes (i.e. at least one block)
    procedure EncryptCts(BufIn, BufOut: pointer; Count: cardinal); overload;
    /// Kerberos AES-CBC-CTS un-cypher in the corresponding mode to Count bytes
    // - follow Kerberos CipherText Stealing (CTS) padding from RFC 3962 (not NIST)
    // - this method is not re-entrant and should be called once with process tail
    // - Count is expected to be >= 16 bytes (i.e. at least one block)
    procedure DecryptCts(BufIn, BufOut: pointer; Count: cardinal); overload;
    /// Kerberos AES-CBC-CTS cypher in the corresponding mode to a buffer
    // - follow Kerberos CipherText Stealing (CTS) padding from RFC 3962 (not NIST)
    // - if IVAtBeginning is TRUE, a random Initialization Vector will be
    // generated by TAesPrng and stored at the beginning of the output buffer
    // - length(Input) is expected to be >= 16 bytes (i.e. at least one block)
    function EncryptCts(const Input: RawByteString;
      IVAtBeginning: boolean = false): RawByteString; overload;
    /// Kerberos AES-CBC-CTS un-cypher in the corresponding mode to a buffer
    // - follow Kerberos CipherText Stealing (CTS) padding from RFC 3962 (not NIST)
    // - if IVAtBeginning is TRUE, the Initialization Vector will be taken
    // from the beginning of the input binary buffer
    // - length(result) is expected to be >= 16 bytes (i.e. at least one block)
    function DecryptCts(const Input: RawByteString;
      IVAtBeginning: boolean = false): RawByteString; overload;
  end;

  /// abstract parent class for chaining modes using only AES encryption
  TAesAbstractEncryptOnly = class(TAesAbstractSyn)
  protected
    procedure AfterCreate; override;
  public
    /// compute a class instance similar to this one, for performing the
    // reverse encryption/decryption process
    // - will return self to avoid creating two instances
    function CloneEncryptDecrypt: TAesAbstract; override;
  end;

  /// handle AES cypher/uncypher with Cipher feedback (CFB)
  // - this class will use AES-NI hardware instructions, if available
  // - expect IV to be set before process, or IVAtBeginning=true
  // - on x86_64, our TAesCfb class is really faster than OpenSSL 3.0:
  // $  mormot aes-128-cfb in 2.64ms i.e. 0.9M/s or 1.9 GB/s
  // $  mormot aes-256-cfb in 3.48ms i.e. 700.7K/s or 1.4 GB/s
  // $  openssl aes-128-cfb in 4.95ms i.e. 492.4K/s or 1 GB/s
  // $  openssl aes-256-cfb in 5.80ms i.e. 420.6K/s or 0.9 GB/s
  // - on i386, our code is almost twice faster:
  // $  mormot aes-128-cfb in 2.57ms i.e. 0.9M/s or 2 GB/s
  // $  mormot aes-256-cfb in 3.45ms i.e. 706.2K/s or 1.5 GB/s
  // $  openssl aes-128-cfb in 5.56ms i.e. 438.5K/s or 0.9 GB/s
  // $  openssl aes-256-cfb in 6.41ms i.e. 380.8K/s or 830 MB/s
  // - is used e.g. by CryptDataForCurrentUser or WebSockets ProtocolAesClass
  // - use TAesFast[mCfb] to retrieve the fastest implementation at runtime
  TAesCfb = class(TAesAbstractEncryptOnly)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the CFB mode
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the CFB mode
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// handle AES cypher/uncypher with Output feedback (OFB)
  // - this class will use AES-NI hardware instructions, if available
  // - expect IV to be set before process, or IVAtBeginning=true
  // - on x86_64, our TAesOfb class is faster than OpenSSL 1.1:
  // $  mormot aes-128-ofb in 2.62ms i.e. 0.9M/s or 1.9 GB/s
  // $  mormot aes-256-ofb in 3.49ms i.e. 699.3K/s or 1.4 GB/s
  // $  openssl aes-128-ofb in 3.49ms i.e. 698.7K/s or 1.4 GB/s
  // $  openssl aes-256-ofb in 4.36ms i.e. 558.8K/s or 1.1 GB/s
  // - on i386, our code is faster in a similar way:
  // $  mormot aes-128-ofb in 2.57ms i.e. 0.9M/s or 2 GB/s
  // $  mormot aes-256-ofb in 3.45ms i.e. 707K/s or 1.5 GB/s
  // $  openssl aes-128-ofb in 3.97ms i.e. 614.8K/s or 1.3 GB/s
  // $  openssl aes-256-ofb in 4.80ms i.e. 508.2K/s or 1 GB/s
  // - use TAesFast[mOfb] to retrieve the fastest implementation at runtime
  TAesOfb = class(TAesAbstractEncryptOnly)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the OFB mode
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the OFB mode
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// handle AES cypher/uncypher with non-standard 64-bit Counter mode (CTR)
  // - WARNING: BREAKING CHANGE since mORMot 1.18 in which it was named TAESCTR:
  // use TAesCtr NIST class instead - it is also much faster - or continue
  // to use this TAesC64 class which behaves the same as the old TAESCTR
  // - the CTR will use a counter in bytes 7..0 - which is not standard, and
  // can be changed via the ComposeIV() methods
  // - this class will use AES-NI hardware instructions, if available, but
  // does not benefit from the optimized x86_64 of TAesCtr which is much faster
  // - expect IV to be set before process, or IVAtBeginning=true
  TAesC64 = class(TAesAbstractEncryptOnly)
  protected
    fCTROffset, fCTROffsetMin: PtrInt;
    procedure AfterCreate; override;
  public
    /// defines how the IV is set and updated in CTR mode
    // - default (if you don't call this method) uses a Counter in bytes 7..0
    // - you can specify startup Nonce and Counter, and the Counter position
    // - NonceLen + CounterLen should be 16 - otherwise it fails and returns false
    function ComposeIV(Nonce, Counter: PAesBlock; NonceLen, CounterLen: integer;
      LSBCounter: boolean): boolean; overload;
    /// defines how the IV is set and updated in CTR mode
    // - you can specify startup Nonce and Counter, and the Counter position
    // - Nonce + Counter lengths should add to 16 - otherwise returns false
    function ComposeIV(const Nonce, Counter: TByteDynArray;
      LSBCounter: boolean): boolean; overload;
    /// perform the AES cypher in the CTR mode
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the CTR mode
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// handle AES cypher/uncypher with 128-bit Counter mode (CTR)
  // - this class matches the NIST behavior for the CTR, so is compatible
  // with reference implementations like OpenSSL - see also TAesCtrOsl
  // - WARNING: BREAKING CHANGE mORMot 1.18 SynCrypto's TAESCTR is TAesC64
  // - on x86_64 we use a 8x interleaved optimized asm which is faster
  // than OpenSSL in our benchmarks (here in comparison with OpenSSL 3.0):
  // $  mormot aes-128-ctr in 596us i.e. 4M/s or 8.7 GB/s
  // $  mormot aes-256-ctr in 716us i.e. 3.3M/s or 7.2 GB/s
  // $  openssl aes-128-ctr in 1.13ms i.e. 2.1M/s or 4.5 GB/s
  // $  openssl aes-256-ctr in 1.27ms i.e. 1.8M/s or 4 GB/s
  // - on i386, numbers shows that our own 4x interleaved asm works great
  // (here in comparison with OpenSSL 3.5 on Win32):
  // $  mormot aes-128-ctr in 644us i.e. 3.7M/s or 8 GB/s
  // $  mormot aes-256-ctr in 836us i.e. 2.8M/s or 6.2 GB/s
  // $  openssl aes-128-ctr in 1.52ms i.e. 1.5M/s or 3.4 GB/s
  // $  openssl aes-256-ctr in 1.68ms i.e. 1.4M/s or 3 GB/s
  // 100 bytes:
  // $  mormot aes-128-ctr 100 in 37us i.e. 12.8M/s, aver. 74ns, 1.2 GB/s
  // $  mormot aes-256-ctr 100 in 42us i.e. 11.3M/s, aver. 84ns, 1.1 GB/s
  // $  openssl aes-128-ctr 100 in 119us i.e. 4M/s, aver. 238ns, 400.7 MB/s
  // $  openssl aes-256-ctr 100 in 121us i.e. 3.9M/s, aver. 242ns, 394 MB/s
  // 1000 bytes:
  // $  mormot aes-128-ctr 1000 in 74us i.e. 6.4M/s, aver. 148ns, 6.2 GB/s
  // $  mormot aes-256-ctr 1000 in 93us i.e. 5.1M/s, aver. 186ns, 5 GB/s
  // $  openssl aes-128-ctr 1000 in 154us i.e. 3.1M/s, aver. 308ns, 3 GB/s
  // $  openssl aes-256-ctr 1000 in 165us i.e. 2.8M/s, aver. 330ns, 2.8 GB/s
  // - use TAesFast[mCtr] to retrieve the fastest implementation at runtime
  TAesCtr = class(TAesC64)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the CTR mode
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// internal 256-bit structure used for TAesAbstractAead MAC storage
  TAesMac256 = record
    /// the AES-encrypted MAC of the plain content
    // - digital signature of the plain text, to perform message authentication
    // and integrity after it has been decrypted
    // - used by TAesAbstractAead.MacDecryptCheckTag()
    plain: THash128;
    /// the plain MAC of the encrypted content
    // - digital signature of the encrypted text, to check e.g. for transmissions
    // errors or storage corruption, with no compromission of the plain content
    // - used by TAesAbstractAead.MacCheckError()
    encrypted: THash128;
  end;

  /// header layout used for TAesAbstract.MacAndCrypt format
  TMacAndCryptData = packed record
    nonce, mac: THash256;
    crc: cardinal; // crc32c(nonce+mac) to avoid naive fuzzing
    data: byte;
  end;
  PMacAndCryptData = ^TMacAndCryptData;


  /// AEAD (authenticated-encryption with associated-data) abstract class
  // - don't use this abstract class, but actual usable inherited classes
  // - perform AES encryption and on-the-fly MAC computation, i.e. computes
  // a proprietary 256-bit MAC during AES cyphering, as 128-bit CRC of the
  // encrypted data and 128-bit CRC of the plain data, seeded from a Key, then
  // encrypted using the current AES engine
  // - returned 256-bit MAC value has cryptographic level, and ensures data
  // integrity, authenticity, and transmission issues - it therefore avoids
  // the https://moxie.org/2011/12/13/the-cryptographic-doom-principle.html
  TAesAbstractAead = class(TAesAbstractEncryptOnly)
  protected
    fMac: TAesMac256;
    {$ifdef USEAESNI64}
    fAesNiSse42: boolean;
    {$endif USEAESNI64}
    procedure AfterCreate; override;
  public
    /// release the used instance memory and resources
    // - also fill the internal internal MAC hashes with zeros, for safety
    destructor Destroy; override;
    /// initialize 256-bit MAC computation for next Encrypt/Decrypt call
    // - initialize the internal fMacKey property, and returns true
    // - only the plain text crc is seeded from RandomNonce - encrypted message
    // crc will use -1 as fixed seed, to avoid RandomNonce compromission
    // - should be set with a new MAC key value before each message, to avoid
    // replay attacks (as called from TEcdheProtocol.SetKey)
    function MacSetNonce(DoEncrypt: boolean; const RandomNonce: THash256;
      const Associated: RawByteString = ''): boolean; override;
    /// returns AEAD (authenticated-encryption with associated-data) MAC
    // - returns a 256-bit MAC hash, computed during the last Encryption
    // - encrypt the internal fMac property value using the current AES cypher
    // on the plain content and returns true; only the plain content CRC-128 is
    // AES encrypted, to avoid reverse attacks against the known encrypted data
    function MacEncryptGetTag(out EncryptMac: THash256): boolean; override;
    /// validates an AEAD (authenticated-encryption with associated-data) MAC
    // - check if the MAC computed during the last Decryption matches DecryptMac
    // - default implementation, for a non AEAD protocol, returns false
    function MacDecryptCheckTag(const DecryptMac: THash256): boolean; override;
    /// validate if an encrypted buffer matches the stored AEAD MAC
    // - called before the decryption process to ensure the input is not corrupted
    // - expects the 256-bit MAC, as returned after Encrypt() by MacEncryptGetTag,
    // to be stored after the encrypted data
    // - returns true if the 128-bit CRC of the encrypted text matches the
    // supplied buffer, ignoring the 128-bit CRC of the plain data
    // - since it is easy to forge such 128-bit CRC, it will only indicate
    // that no transmission error occurred, but won't be an integrity or
    // authentication proof (which will need full Decrypt + MacDecryptCheckTag)
    // - checked CRC includes any MacSetNonce() Associated value
    function MacCheckError(Encrypted: pointer; Count: cardinal): boolean; override;
    /// direct access to the low-level 256-bit CRC used for AEAD process
    // - could be set before Encrypt/Decrypt, as rough alternative to MacSetNonce()
    // - note that MacEncryptGetTag() uses this value, but finalizes its plain
    // 128-bit hash by applying the current AES cypher on it
    property Mac: TAesMac256
      read fMac write fMac;
  end;

  /// AEAD combination of AES with Cipher feedback (CFB) and 256-bit crc32c MAC
  // - expect IV and MAC to be set before process, or IVAtBeginning=true
  // - this class will use AES-NI and CRC32C hardware instructions, if available
  // $  mormot aes-128-cfc in 2.74ms i.e. 889K/s or 1.8 GB/s
  // $  mormot aes-256-cfc in 3.63ms i.e. 671.2K/s or 1.4 GB/s
  // - on i386, numbers are similar:
  // $  mormot aes-128-cfc in 2.83ms i.e. 859.9K/s or 1.8 GB/s
  // $  mormot aes-256-cfc in 3.68ms i.e. 663K/s or 1.4 GB/s
  TAesCfc = class(TAesAbstractAead)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the CFB mode, and compute a 256-bit MAC
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the CFB mode, and compute 256-bit MAC
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// AEAD combination of AES and 256-bit MAC with symmetrical Encrypt/Decrypt
  // - don't use this abstract class, but actual usable TAesOfc or TAesCtc
  TAesSymCrc = class(TAesAbstractAead)
  public
    /// perform the AES uncypher calling Encrypt()
    // - will reverse fMac.plain/encrypted before and after Encrypt()
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// AEAD combination of AES with Output feedback (OFB) and 256-bit crc32c MAC
  // - expect IV and MAC to be set before process, or IVAtBeginning=true
  // - this class will use AES-NI and CRC32C hardware instructions, if available
  // $  mormot aes-128-ofc in 3.06ms i.e. 795.7K/s or 1.6 GB/s
  // $  mormot aes-256-ofc in 3.97ms i.e. 614.9K/s or 1.3 GB/s
  // - on i386, numbers are similar:
  // $  mormot aes-128-ofc in 2.82ms i.e. 863.3K/s or 1.8 GB/s
  // $   mormot aes-256-ofc in 3.69ms i.e. 660.3K/s or 1.4 GB/s
  TAesOfc = class(TAesSymCrc)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the OFB mode, and compute a 256-bit MAC
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// AEAD combination of AES with Counter (CTR) and 256-bit crc32c MAC
  // - this class will use AES-NI and CRC32C hardware instructions, if available
  // - could be used as an alternative to AES-GCM, for internal projects
  // - expect IV and MAC to be set before process, or IVAtBeginning=true
  // - on x86_64 we use a 8*128-bit interleaved optimized asm:
  // $  mormot aes-128-ctc in 965us i.e. 2.4M/s or 5.3 GB/s
  // $  mormot aes-256-ctc in 1.10ms i.e. 2.1M/s or 4.7 GB/s
  // - on i386, numbers are lower, because they are not interleaved:
  // $  mormot aes-128-ctc in 3.80ms i.e. 641.6K/s or 1.3 GB/s
  // $  mormot aes-256-ctc in 4.68ms i.e. 521.3K/s or 1.1 GB/s
  TAesCtc = class(TAesSymCrc)
  protected
    procedure AfterCreate; override;
  public
    /// perform the AES cypher in the CTR mode, and compute a 256-bit MAC
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// abstract parent to handle AES-GCM cypher/uncypher with built-in authentication
  // - implements AEAD (authenticated-encryption with associated-data) process
  // via MacSetNonce/MacEncrypt or AesGcmAad/AesGcmFinal methods
  // - don't use this abstract class, but TAesFast[mGcm] - i.e. TAesGcm/TAesGcmOsl
  TAesGcmAbstract = class(TAesAbstract)
  protected
    fStarted: (stNone, stEnc, stDec); // used to call AES.Reset()
    fAssociated: RawByteString;
    procedure AfterCreate; override;
    // abstract methods which should be overriden with the AES-GCM engine
    function AesGcmInit: boolean; virtual; abstract; // from fKey/fKeySize
    procedure AesGcmClone(another: TAesGcmAbstract); virtual; abstract;
    procedure AesGcmDone; virtual; abstract;
    procedure AesGcmReset; virtual; abstract; // from fIV/CTR_POS
    function AesGcmProcess(BufIn, BufOut: pointer; Count: cardinal): boolean; virtual; abstract;
  public
    /// release the used instance memory and resources
    // - also fill the internal TAes instance with zeros, for safety
    destructor Destroy; override;
    /// creates a new instance with the very same values using AesGcmClone()
    function Clone: TAesAbstract; override;
    /// perform the AES-GCM cypher and authentication
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher and authentication
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// prepare the AES-GCM process before Encrypt/Decrypt is called
    // - RandomNonce is not used: AES-GCM has its own nonce setting algorithm
    // for its GMAC, and IV is likely to be randomly set by EncryptPkcs7()
    // - will just include any supplied associated data to the GMAC tag
    // - see AesGcmAad() method as a "pure AES-GCM" alternative
    function MacSetNonce(DoEncrypt: boolean; const RandomNonce: THash256;
      const Associated: RawByteString = ''): boolean; override;
    /// returns the AES-GCM GMAC after Encryption
    // - returns the 128-bit GMAC into EncryptMac.Lo
    // - see AesGcmFinal() method as a "pure AES-GCM" alternative
    // - warning: by design, you should always call MacEncryptGetTag() or
    // MacDecryptCheckTag() after Encrypt/Decrypt before reusing this instance
    function MacEncryptGetTag(out EncryptMac: THash256): boolean; override;
    /// validates the AES-GCM GMAC after Decryption
    // - the expected 128-bit GMAC should be available in DecryptMac.Lo
    // - see AesGcmFinal() method as a "pure AES-GCM" alternative
    function MacDecryptCheckTag(const DecryptMac: THash256): boolean; override;
    /// validate if an encrypted buffer matches the stored AEAD MAC
    // - always return true, since AES-GCM is a one pass process, and perform
    // the authentication during the decryption process
    function MacCheckError(Encrypted: pointer; Count: cardinal): boolean; override;
    /// perform one step PKCS7 encryption/decryption and authentication with
    // the curent AES instance over a small memory block
    // - overriden to generate the standard AES-GCM output, which does not match
    // our TAesAbstract.MacAndCrypt() layout with dual 256-bit signatures
    function MacAndCrypt(const Data: RawByteString; Encrypt, IVAtBeginning: boolean;
      const Associated: RawByteString = ''; EndingSize: cardinal = 0): RawByteString; override;
    /// AES-GCM pure alternative to MacSetNonce()
    // - if the MacEncrypt pattern is not convenient for your purpose
    // - set the IV as usual (only the first 12 bytes will be used for GCM),
    // then optionally append any AEAD data with this method; warning: you need
    // to call Encrypt() once before - perhaps as Encrypt(nil, nil, 0)
    procedure AesGcmAad(Buf: pointer; Len: integer); virtual; abstract;
    /// AES-GCM pure alternative to MacEncryptGetTag/MacDecryptCheckTag
    // - if the MacEncrypt pattern is not convenient for your purpose
    // - after Encrypt, fill tag with the GCM value of the data and return true
    // - after Decrypt, return true only if the GCM value of the data match tag
    // - you can customize the tag length in bytes, if 16 if too big
    // - warning: by design, you should always call AesGcmFinal() after
    // Encrypt/Decrypt before reusing this instance
    function AesGcmFinal(var Tag: TAesBlock; TagLen: integer = 16): boolean; virtual; abstract;
    /// AES-GCM pure alternative to MacAndCrypt() over memory buffers
    // - will use PKCS-7 padding and optional 16-byte of IV if needed so it is
    // not the most standard layout either - but more than MacAndCrypt() anyway
    // - consider AesGcmAad + Encrypt/Decrypt + AesGcmFinal with your own IV and
    // proper tag appending to have a more standard encoding
    // - returns -1 on error, or the number of bytes written to Output (which
    // may be 0 with a 16-byte input padding)
    function AesGcmBuffer(Input, Output: pointer; InputLen, OutputMax: PtrInt;
      Encrypt, IVAtBeginning: boolean; const Associated: RawByteString = ''): PtrInt;
  end;

  /// meta-class of TAesGcmAbstract types
  TAesGcmAbstractClass = class of TAesGcmAbstract;

  /// handle AES-GCM cypher/uncypher using our TAesGcmEngine
  // - implements AEAD (authenticated-encryption with associated-data) process
  // via MacSetNonce/MacEncrypt or AesGcmAad/AesGcmFinal methods
  // - will use AES-NI and CLMUL hardware instructions, if available
  // - expect IV to be set before process, or IVAtBeginning=true
  // - by design, AES-GCM doesn't expect any Nonce to be supplied before process
  // - our TAesGcm class is 8x interleaved for both GMAC and AES-CTR on x86_64,
  // and noticeably faster than OpenSSL 3.0 (for small buffers):
  // $  mormot aes-128-gcm in 1.03ms i.e. 2.3M/s or 5 GB/s
  // $  mormot aes-256-gcm in 1.18ms i.e. 2M/s or 4.4 GB/s
  // $  openssl aes-128-gcm in 2.50ms i.e. 0.9M/s or 2 GB/s
  // $  openssl aes-256-gcm in 2.64ms i.e. 0.9M/s or 1.9 GB/s
  // - on i386, mormot numbers are only slightly lower than OpenSSL after 2KB,
  // but still much faster for small blocks:
  // $  mormot aes-128-gcm in 5.18ms i.e. 470.8K/s or 1 GB/s
  // $  mormot aes-256-gcm in 5.34ms i.e. 456.5K/s or 0.9 GB/s
  // $  openssl aes-128-gcm in 3.83ms i.e. 635.9K/s or 1.3 GB/s
  // $  openssl aes-256-gcm in 4.02ms i.e. 606.4K/s or 1.2 GB/s
  // 8 bytes:
  // $  mormot aes-128-gcm in 56us i.e. 8.5M/s, aver. 112ns, 68.1 MB/s
  // $  mormot aes-256-gcm in 60us i.e. 7.9M/s, aver. 120ns, 63.5 MB/s
  // $  openssl aes-128-gcm in 457us i.e. 1M/s, aver. 914ns, 8.3 MB/s
  // $  openssl aes-256-gcm in 467us i.e. 1M/s, aver. 934ns, 8.1 MB/s
  // 50 bytes:
  // $  mormot aes-128-gcm in 97us i.e. 4.9M/s, aver. 194ns, 245.7 MB/s
  // $  mormot aes-256-gcm in 102us i.e. 4.6M/s, aver. 204ns, 233.7 MB/s
  // $  openssl aes-128-gcm in 515us i.e. 0.9M/s, aver. 1.03us, 46.2 MB/s
  // $  openssl aes-256-gcm in 541us i.e. 0.8M/s, aver. 1.08us, 44 MB/s
  // 100 bytes:
  // $  mormot aes-128-gcm in 110us i.e. 4.3M/s, aver. 220ns, 433.4 MB/s
  // $  mormot aes-256-gcm in 117us i.e. 4M/s, aver. 234ns, 407.5 MB/s
  // $  openssl aes-128-gcm in 525us i.e. 0.9M/s, aver. 1.05us, 90.8 MB/s
  // $  openssl aes-256-gcm in 521us i.e. 0.9M/s, aver. 1.04us, 91.5 MB/s
  // - use TAesFast[mGcm] to retrieve the fastest implementation at runtime
  TAesGcm = class(TAesGcmAbstract)
  protected
    fGcm: TAesGcmEngine;
    function AesGcmInit: boolean; override; // from fKey/fKeySize
    procedure AesGcmClone(another: TAesGcmAbstract); override;
    procedure AesGcmDone; override;
    procedure AesGcmReset; override; // from fIV/CTR_POS
    function AesGcmProcess(BufIn, BufOut: pointer; Count: cardinal): boolean; override;
  public
    /// AES-GCM pure alternative to MacSetNonce()
    // - set the IV as usual (only the first 12 bytes will be used for GCM),
    // then optionally append any AEAD data with this method; warning: you need
    // to call Encrypt() once before - perhaps as Encrypt(nil, nil, 0)
    procedure AesGcmAad(Buf: pointer; Len: integer); override;
    /// AES-GCM pure alternative to MacEncryptGetTag/MacDecryptCheckTag
    // - after Encrypt, fill tag with the GCM value of the data and return true
    // - after Decrypt, return true only if the GCM value of the data match tag
    function AesGcmFinal(var Tag: TAesBlock; TagLen: integer): boolean; override;
  end;

  /// abstract parent class to TAesPkcs7Writer and TAesPkcs7Reader
  TAesPkcs7Abstract = class(TStreamWithNoSeek)
  protected
    fStream: TStream;
    fAes: TAesAbstract;
    fBuf: RawByteString; // internal buffer
    fBufPos, fBufAvailable: integer;
  public
    /// initialize AES encryption/decryption stream for a given stream and key
    // - aStream is typically a TMemoryStream or a TFileStreamEx
    // - a trailing random IV is generated/retrieved, unless an IV is supplied
    // - AES is performed on an internal buffer of 128KB by default for efficiency
    constructor Create(aStream: TStream; const key; keySizeBits: cardinal;
      aesMode: TAesMode = mCtr; IV: PAesBlock = nil;
      bufferSize: integer = 128 shl 10); overload; virtual;
    /// initialize AES encryption/decryption stream for a given stream and password
    // - will derivate the password using PBKDF2 over HMAC-SHA-256, using lower
    // 128-bit as AES-CTR-128 key, and the upper 128-bit as IV
    // - you can customize the parameters if needed
    constructor Create(aStream: TStream; const password: RawUtf8;
      const salt: RawByteString = ''; rounds: cardinal = 1000;
      aesMode: TAesMode = mCtr; bufferSize: integer = 128 shl 10); overload;
    /// finalize the AES encryption stream
    destructor Destroy; override;
    /// access to the associated stream, e.g. a TFileStreamEx instance
    property Stream: TStream
      read fStream;
  end;

  /// multi-mode PKCS7-padded buffered AES encryption stream
  // - output will follow standard PKCS7 padding, with a trailing IV if needed,
  // i.e. TAesAbstract.DecryptPkcs7 and TAesPkcs7Reader encoding
  TAesPkcs7Writer = class(TAesPkcs7Abstract)
  public
    /// initialize the AES encryption stream into a given stream and a key
    // - outStream is typically a TMemoryStream or a TFileStreamEx
    // - aesMode should be one of the supported AES_PKCS7WRITER chaining mode
    // - by default, a trailing random IV is generated, unless IV is supplied
    // - see also Create() overload with PBKDF2 password derivation
    constructor Create(outStream: TStream; const key; keySizeBits: cardinal;
      aesMode: TAesMode = mCtr; IV: PAesBlock = nil;
      bufferSize: integer = 128 shl 10); override;
    /// finalize the AES encryption stream
    // - internally call the Finish method
    destructor Destroy; override;
    /// append some data to the outStream, after encryption
    function Write(const Buffer; Count: Longint): Longint; override;
    /// write pending data to the Dest stream
    // - should always be called before closing the outStream (some data may
    // still be in the internal buffers)
    procedure Finish;
  end;

  /// multi-mode PKCS7-padded buffered AES decryption stream
  // - input should follow standard PKCS7 padding, with a trailing IV if needed,
  // i.e. TAesAbstract.EncryptPkcs7 and TAesPkcs7Writer encoding
  TAesPkcs7Reader = class(TAesPkcs7Abstract)
  protected
    fStreamSize: Int64;
  public
    /// initialize the AES decryption stream from an intput stream and a key
    // - inStream is typically a TMemoryStream or a TFileStreamEx
    // - inStream.Size will be checked for proper PKCS7 padding
    // - aesMode should be one of the supported AES_PKCS7WRITER chaining mode
    // - by default, a trailing random IV is read, unless IV is supplied
    // - see also Create() overload with PBKDF2 password derivation
    constructor Create(inStream: TStream; const key; keySizeBits: cardinal;
      aesMode: TAesMode = mCtr; IV: PAesBlock = nil;
      bufferSize: integer = 128 shl 10); override;
    /// read and decode some data from the inStream
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

/// cypher/decypher any buffer using AES and PKCS7 padding, from a key buffer
// - on decryption, returns '' in case of invalid input
function AesPkcs7(const src: RawByteString; encrypt: boolean; const key;
  keySizeBits: cardinal; aesMode: TAesMode = mCtr; IV: PAesBlock = nil): RawByteString; overload;

/// cypher/decypher any buffer using AES and PKCS7 padding, from a key buffer
// - will derivate the password using PBKDF2 over HMAC-SHA-256, using lower
// 128-bit as AES-CTR-128 key, and the upper 128-bit as IV
function AesPkcs7(const src: RawByteString; encrypt: boolean;
  const password: RawUtf8; const salt: RawByteString = '';
  rounds: cardinal = 1000; aesMode: TAesMode = mCtr): RawByteString; overload;

/// cypher/decypher any file using AES and PKCS7 padding, from a key buffer
// - just a wrapper around TAesPkcs7Writer/TAesPkcs7Reader and TFileStreamEx
// - by default, a trailing random IV is expected, unless IV is supplied
// - if src=dst a temporary .partial file is created, then will replace src
// - raise an exception on error (e.g. missing or invalid input file)
// - returns the number of bytes written to dst file
function AesPkcs7File(const src, dst: TFileName; encrypt: boolean; const key;
  keySizeBits: cardinal; aesMode: TAesMode = mCtr; IV: PAesBlock = nil): Int64; overload;

/// cypher/decypher any file using AES and PKCS7 padding, from a password
// - just a wrapper around TAesPkcs7Writer/TAesPkcs7Reader and TFileStreamEx
// - will derivate the password using PBKDF2 over HMAC-SHA-256, using lower
// 128-bit as AES-CTR-128 key, and the upper 128-bit as IV
// - returns the number of bytes written to dst file
function AesPkcs7File(const src, dst: TFileName; encrypt: boolean;
  const password: RawUtf8; const salt: RawByteString = '';
  rounds: cardinal = 1000; aesMode: TAesMode = mCtr): Int64; overload;

var
  /// the fastest AES implementation classes available on the system, per mode
  // - mormot.crypt.openssl may register its own classes, e.g. TAesGcmOsl
  TAesFast: TAesAbstractClasses = (
    TAesEcb, TAesCbc, TAesCfb, TAesOfb, TAesC64, TAesCtr,
    TAesCfc, TAesOfc, TAesCtc, TAesGcm);

const
  /// the internal AES implementation classes available on the system, per mode
  // - mormot.crypt.openssl won't override those classes
  TAesInternal: TAesAbstractClasses = (
    TAesEcb, TAesCbc, TAesCfb, TAesOfb, TAesC64, TAesCtr,
    TAesCfc, TAesOfc, TAesCtc, TAesGcm);

/// create one AES instance which updates its IV between Encrypt/Decrypt calls
// - will return either TAesFast[aesMode] or TAesInternal[aesMode] as fallback
function AesIvUpdatedCreate(aesMode: TAesMode;
  const key; keySizeBits: cardinal; iv: PAesBlock = nil): TAesAbstract;

/// increment the 96-bit AES-GCM nonce from bytes [0..11] in big-endian order
// - could be used to ensure a genuine IV is used for new TAesGcmAbstract round
// especially since TAesGcmOsl
procedure GCM_IncIV(var x: TAesBlock);

const
  /// the AES chaining modes which supports AEAD process
  AES_AEAD = [mCfc, mOfc, mCtc, mGcm];

  /// our non standard chaining modes, which do not exist e.g. on OpenSSL
  AES_INTERNAL = [mC64, mCfc, mOfc, mCtc];

  /// the AES chaining modes supported by TAesPkcs7Writer/TAesPkcs7Reader
  // - ECB is unsafe and has no IV, and AEAD modes are out of context
  // because we don't handle the additional AEAD information yet
  AES_PKCS7WRITER = [mCbc .. mGcm] - AES_AEAD;

var
  /// low-level flags to globally disable some asm optimization at runtime
  // - flags are platform-dependent and may have no effect
  DisabledAsm: set of (
    daAesNiSse41,
    daAesNiSse42,
    daAesGcmAvx,
    daKeccakAvx2,
    daAesCtrArm,      // disable ARM bulk CTR (not single-block AES)
    daAesGhashArm4,   // disable ARM aggregated GHASH (not single-block PMULL)
    daAesGcmArmFused); // disable pipelined ARM GCM; also disabled by either above

function HasKeccakAvx2: boolean;
function HasAesGcmAvx: boolean;

function ToText(algo: TAesMode): PShortString; overload;

/// OpenSSL-like Cipher name encoding of mormot.crypt.core AES engines
// - return e.g. 'aes-128-cfb' or 'aes-256-gcm'
// - our mC64, mCfc, mOfc, mCtc custom algorithms use non-standard
// trailing 'c64', 'cfc', 'ofc' and 'ctc' mode names e.g. as 'aes-256-cfc'
function AesAlgoNameEncode(Mode: TAesMode; KeyBits: integer): RawUtf8; overload;

/// OpenSSL-like Cipher name encoding of mormot.crypt.core AES engines
// - returned TShort15 is #0 ended so @Result[1] can be transtyped to a PUtf8Char
procedure AesAlgoNameEncode(Mode: TAesMode; KeyBits: integer;
  out Result: TShort15); overload;

/// OpenSSL-like Cipher name decoding into mormot.crypt.core AES engines
// - input AesAlgoName length should be already checked as 11
// - decode e.g. 'aes-128-cfb' into Mode=mCfb and KeyBits=128
function AesAlgoNameDecode(AesAlgoName: PUtf8Char;
  out Mode: TAesMode; out KeyBits: integer): boolean; overload;

/// OpenSSL-like Cipher name decoding into a mormot.crypt.core TAesAbstract class
// - decode e.g. 'aes-256-cfb' into TAesFast[mCfb] and KeyBits=256
function AesAlgoNameDecode(const AesAlgoName: RawUtf8;
  out KeyBits: integer): TAesAbstractClass; overload;

// used for deprecated Xorblock/XorOffset process from mormot.crypt.other.pas
function AesTables: pointer;

// used by test.core.crypto.pas for paranoid safety
function AesTablesTest: boolean;

// used by test.core.crypto.pas to validate AesNiHash128() accross platforms
function AesNiHashAntiFuzzTable: pointer;


{$ifndef PUREMORMOT2}

type
  TAesCfbCrc = TAesCfc;
  TAesOfbCrc = TAesOfc;
  TAesCtrCrc = TAesCtc;
  /// BREAKING CHANGE since mORMOt 1.18: our 64-bit CTR was not standard, so
  // SynCrypto.pas' TAESCTR class was wrongly named and TAesCtr in this unit
  // refers to the standard NIST implementation (also much faster on x86_64)
  // - so you need to rename any mORMot 1 TAESCTR class into TAesC64
  TAesCtrAny  = TAesC64;
  TAesCtrNist = TAesCtr;


var
  /// the DEPRECATED AES-256 encoding class used by CompressShaAes() global function
  // - DO NOT USE: since HTTP compression is optional, this scheme is not safe
  // - use any of the implementation classes, corresponding to the chaining
  // mode required - TAesEcb, TAesCbc, TAesCfb, TAesOfb and TAesCtr* classes to
  // handle in ECB, CBC, CFB, OFB and CTR mode (including PKCS7-like padding)
  // - set to the secure and efficient CFB mode by default
  CompressShaAesClass: TAesAbstractClass = TAesCfb;

/// set an text-based encryption key for DEPRECATED CompressShaAes() global function
// - DO NOT USE: since HTTP compression is optional, this scheme is not safe
// - will compute the key via Sha256Weak() and set CompressShaAesKey
// - the key is global to the whole process
procedure CompressShaAesSetKey(const Key: RawByteString;
  AesClass: TAesAbstractClass = nil);

/// encrypt data content using the DEPRECATED AES-256/CFB algorithm, after SynLZ
// - DO NOT USE: since HTTP compression is optional, this scheme is not safe
// - as expected by THttpClientSocket/THttpServerGeneric.RegisterCompress
// - will return 'synshaaes' as ACCEPT-ENCODING: header parameter
// - will use global CompressShaAesKey / CompressShaAesClass variables to be set
// according to the expected algorithm and Key e.g. via a call to CompressShaAesSetKey()
// - if you want to change the chaining mode, you can customize the global
// CompressShaAesClass variable to the expected TAes* class name
// - will store a hash of both cyphered and clear stream: if the
// data is corrupted during transmission, will instantly return ''
function CompressShaAes(var Data: RawByteString; Compress: boolean;
  MaxSize: PtrUInt = 0): RawUtf8;

{$endif PUREMORMOT2}


{ ************* AES-256 Cryptographic Pseudorandom Number Generator (CSPRNG) }

type
  /// thread-safe class containing a TAes encryption/decryption engine
  TAesLocked = class(TObjectOSLightLock)
  protected
    fAes: TAes; // TAes is enough for cache line padding of this lock
  public
    /// finalize all used memory and the TAes instance
    destructor Destroy; override;
  end;

  /// sources used by TAesPrng.GetEntropy() to gather its entropy
  // - gesSystemOnly and gesSystemOnlyMayBlock return FillSystemRandom() entropy
  // material, including possible non-cryptographic POSIX padding; the latter
  // permits /dev/random fallback, and both raise on OS-source failure
  // - gesSystemFast and gesSystemFull XOR this buffer with "userland"
  // entropy expanded by SHAKE-256 in XOF mode; gesSystemFull also absorbs
  // slower mormot.core.os XorOSEntropy()
  // - gesUserOnly does not retrieve Len bytes directly from the system RNG, but
  // absorbs an initial 256-bit seed at startup, then some additional OS entropy
  // at each Seed(), and expands it with SHAKE-256 in XOF mode
  TAesPrngGetEntropySource = (
    gesSystemFast,
    gesSystemFull,
    gesSystemOnly,
    gesSystemOnlyMayBlock,
    gesUserOnly);

  /// abstract parent for TAesPrng* classes
  // - you should never use this class, but TAesPrng, TSystemPrng or
  // TAesPrngOsl
  TAesPrngAbstract = class(TAesLocked)
  protected
    fTotalBytes: QWord;
  public
    /// quick check if this class PRNG is available on the system
    // - this default implementation returns true
    // - TAesPrnOpenSsl.IsAvailable returns false if OpenSSL is not installed
    class function IsAvailable: boolean; virtual;
    /// returns a shared instance of a TAesPrng* instance
    // - if you need to generate some random content, just call the
    // TAesPrng*.Main.FillRandom() overloaded methods, or directly
    // TAesPrng*.Fill() class methods
    class function Main: TAesPrngAbstract; virtual; abstract;
    /// retrieve some entropy bytes from the Operating System and process state
    // - to gather randomness, use TAesPrng.Main.FillRandom() or TAesPrng.Fill()
    // methods, but NOT this class method - which will be much slower
    // - mixes several independent entropy sources (OS CSPRNG, internal process
    // state and optional external providers) using SHAKE-256 in XOF mode
    // - maintains a 256-bit secret chaining state updated on every call, for
    // forward secrecy and backtracking resistance across successive invocations
    // - the supplied AppNonce is used as a personalization/domain-separation
    // string, allowing independent applications or protocols to derive
    // unrelated entropy streams from the same implementation
    // - in gesSystemFast and gesSystemFull modes, XOR SHAKE-256 output with
    // FillSystemRandom() entropy material for resilience to a weak source
    // - system-only modes return that material without SHAKE-256 conditioning;
    // see FillSystemRandom() for the POSIX limits and padding behavior
    class procedure GetEntropy(Dest: pointer; Len: integer;
      Source: TAesPrngGetEntropySource = gesSystemFast;
      const AppNonce: RawByteString = ''); overload; virtual;
    /// retrieve some entropy bytes from the Operating System and process state
    // - overloaded high-level method filling a raw memory buffer
    // - defined as procedure to ensure RefCnt=1 so that FillZero(Buffer) works
    class procedure GetEntropy(var Buffer: RawByteString; Len: integer;
      Source: TAesPrngGetEntropySource = gesSystemFast;
      const AppNonce: RawByteString = ''); overload;
    /// fill a TAesBlock with some pseudorandom data
    // - could be used e.g. to compute an AES Initialization Vector (IV)
    // - this method is thread-safe
    procedure FillRandom(out Block: TAesBlock); overload; virtual;
    /// fill a 256-bit buffer with some pseudorandom data
    // - this method is thread-safe
    procedure FillRandom(out Buffer: THash256); overload; virtual;
    /// fill a binary buffer with some pseudorandom data
    // - this method should be thread-safely implemented when overriden
    procedure FillRandom(Buffer: pointer; Len: PtrInt); overload; virtual; abstract;
    /// returns a binary buffer filled with some pseudorandom data
    // - this method is thread-safe, and its AES process is non blocking
    function FillRandom(Len: integer): RawByteString; overload;
    /// returns a binary buffer filled with some pseudorandom data
    // - defined as procedure to ensure RefCnt=1 so that FillZero(Buffer) works
    procedure FillRandomVar(var Buffer: RawByteString; Len: integer);
    /// returns a binary buffer filled with some pseudorandom data
    // - this method is thread-safe, and its AES process is non blocking
    function FillRandomBytes(Len: integer): TBytes;
    /// returns an hexa-encoded binary buffer filled with some pseudorandom data
    // - this method is thread-safe, and its AES process is non blocking
    function FillRandomHex(Len: integer): RawUtf8;
    /// fill a binary buffer with some pseudorandom data but no zero byte
    procedure FillRandomNotZero(Buffer: pointer; Len: PtrInt);
    /// gather entropy material from available external CSPRNG sources
    // - first call FillSystemRandom(), potentially blocking: keep Len small
    // - on Intel/AMD, XOR complete words with RDRAND if cfRAND is set after the
    // startup sanity check; individual instruction success is not checked
    // - if OS acquisition fails, use FillRandom() before RDRAND mixing, or
    // return '' when cfRAND is unavailable
    // - intended for RSA prime candidate generation and cryptographic seeding
    // - does not claim NIST SP 800-90A approval or FIPS 140 validation
    function FillRandomTrusted(Len: PtrInt): RawByteString;
    /// compute a pseudorandom UUid value according to the RFC 4122
    // - RandomGuid() from this unit uses Random128() so is likely strong
    // - to derivate a Uuid from a name see IdentifierGuid()/DotNetIdentifierGuid()
    procedure FillGuid(out Guid: TGuid);
    /// xor a binary buffer with some pseudorandom data
    // - call FillRandom then xor the supplied buffer content
    procedure XorRandom(Buffer: pointer; Len: PtrInt);
    /// returns a 32-bit unsigned random number
    // - is twice slower than TLecuyer Random32 of mormot.core.base unit, but
    // is cryptographic secure - probably pointless for a 32-bit value
    function Random32: cardinal; overload;
    /// returns a 32-bit unsigned random number, with a maximum value
    // - is twice slower than TLecuyer Random32 of mormot.core.base unit, but
    // is cryptographic secure - probably pointless for a 32-bit value
    // - returns a value in range 0 <= Random32(max) < max
    function Random32(max: cardinal): cardinal; overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// returns a 64-bit unsigned random number
    function Random64: QWord;
    /// returns a floating-point random number in range [0..1]
    function RandomExt: TSynExtended;
    /// returns a 64-bit floating-point random number in range [0..1]
    function RandomDouble: double;
    /// returns a contemporary date/time, starting from Jan 14, 2004
    function RandomDateTime: TDateTime;
    /// computes a random ASCII password following proper common safety rules
    // - will contain uppercase/lower letters, digits and $.:()?%!-+*/@#
    // excluding ;,= to allow direct use in CSV content
    // - won't return the letters O and I to avoid confusion with digits 0 and 1
    function RandomPassword(Len: integer): SpiUtf8;
    /// validate or generate a random Salt with custom Base64-URI encoding
    // - as used e.g. by the "Modular Crypt" process
    function RandomSalt(var bin, b64: RawByteString; defsiz: integer = 0;
      const salt: RawUtf8 = ''; enc: PChar64 = nil; dec: PAnsiCharDec = nil): boolean;
    /// would force the internal generator to re-seed its private key
    // - would be called by FillRandom() methods to periodically reinitialize
    // the internal state of the generator e.g. from SHAKE-256 GetEntropy(),
    // for forward secrecy and backtracking resistance to state compromise
    // - this method is thread-safe, and does nothing by default
    procedure Seed; virtual;
    /// create a TKS1 anti-forensic representation of a key for safe storage
    // - a binary buffer will be split into StripesCount items, ready to be
    // saved on disk; returned length is BufferBytes*(StripesCount+1) bytes
    // - AFSplit supports secure data destruction crucial for secure on-disk
    // key management. The key idea is to bloat information and therefore
    // improve the chance of destroying a single bit of it. The information
    // is bloated in such a way, that a single missing bit causes the original
    // information become unrecoverable
    // - this implementation uses SHA-256 as diffusion element, and the current
    // TAesPrngAbstract instance to gather randomness
    // - for reference, see TKS1 as used for LUKS and defined in
    // @https://gitlab.com/cryptsetup/cryptsetup/wikis/TKS1-draft.pdf
    function AFSplit(const Buffer; BufferBytes,
      StripesCount: integer): RawByteString; overload;
    /// create a TKS1 anti-forensic representation of a key for safe storage
    // - a binary buffer will be split into StripesCount items, ready to be
    // saved on disk; returned length is BufferBytes*(StripesCount+1) bytes
    // - just a wrapper around the other overloaded AFSplit() funtion
    function AFSplit(const Buffer: RawByteString;
      StripesCount: integer): RawByteString; overload;
    /// retrieve a key from TKS1 anti-forensic SHA-256-stretched representation
    // - is the reverse function of AFSplit() method
    // - returns TRUE if the input buffer matches BufferBytes value
    // - is defined as a class function since is stand-alone
    class function AFUnsplit(const Split: RawByteString;
      out Buffer; BufferBytes: integer): boolean; overload;
    /// retrieve a key from TKS1 anti-forensic SHA-256-stretched representation
    // - is the reverse function of AFSplit() method
    // - returns the un-splitted binary content
    // - returns '' if StripesCount is incorrect
    // - is defined as a class function since is stand-alone
    class function AFUnsplit(const Split: RawByteString;
      StripesCount: integer): RawByteString; overload;
    /// just a wrapper around TAesPrngAbstract.Main.FillRandom() function
    // - this method is thread-safe, but you may use your own TAesPrng
    // instance if you need some custom entropy level
    class procedure Fill(Buffer: pointer; Len: integer); overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// just a wrapper around TAesPrngAbstract.Main.FillRandom() function
    // - this method is thread-safe, but you may use your own TAesPrng instance
    // if you need some custom entropy level
    class procedure Fill(out Block: TAesBlock); overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// just a wrapper around TAesPrngAbstract.Main.FillRandom() function
    // - this method is thread-safe, but you may use your own TAesPrng instance
    // if you need some custom entropy level
    class procedure Fill(out Block: THash256); overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// just a wrapper around TAesPrng.Main.FillRandom() function
    // - this method is thread-safe, but you may use your own TAesPrng instance
    // if you need some custom entropy level
    class function Fill(Len: integer): RawByteString; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// just a wrapper around TAesPrngAbstract.Main.FillRandomBytes() function
    // - this method is thread-safe, but you may use your own TAesPrng instance
    // if you need some custom entropy level
    class function Bytes(Len: integer): TBytes;
      {$ifdef HASINLINE}inline;{$endif}
  published
    /// how many bytes this generator did compute
    property TotalBytes: QWord
      read fTotalBytes;
  end;

  /// meta-class for our CSPRNG implementations
  TAesPrngClass = class of TAesPrngAbstract;

  /// cryptographically secure pseudorandom number generator (CSPRNG) based on
  // AES-CTR with periodic reseeding from entropy mixed by SHAKE-256
  // - use as a shared instance via the TAesPrng.Fill*() overloaded class methods
  // - random data is generated by encrypting successive counter values with
  // AES-128 or AES-256 in CTR mode using a secret key
  // - the key is periodically regenerated from multiple entropy sources
  // (Operating System, hardware and process state) mixed with SHAKE-256 in XOF
  // mode, with a secret chaining state for forward secrecy
  // - the security of the generated stream relies on the cryptographic strength
  // of AES and the unpredictability of the derived secret key
  // - FillRandom() is fully thread-safe and minimizes lock contention: only
  // the shared counter allocation is synchronized, while the AES computation
  // itself is performed without blocking for FillRandom() over buffers
  // - consider FillSystemRandom() or TSystemPrng for the OS official CSPRNG
  // - use fast hardware AES-NI, and our 8X interleaved asm on x86_64 asm:
  // $  mORMot FillRandom in 1.22ms, 7.6 GB/s
  // $  OpenSSL FillRandom in 1.22ms, 7.6 GB/s
  // - for small blocks, the OpenSSL overhead seems huge (40x slower):
  // $  mORMot Random32 in 1.32ms i.e. 72M/s, aver. 13ns, 288.3 MB/s
  // $  OpenSSL Random32 in 49.61ms i.e. 1.9M/s, aver. 496ns, 7.6 MB/s
  // - on i386, numbers are quite similar, thanks to our 4X interleaved asm:
  // $  mORMot FillRandom in 1.23ms, 7.5 GB/s
  // $  OpenSSL FillRandom in 1.23ms, 7.5 GB/s
  // $  mORMot Random32 in 1.32ms i.e. 71.7M/s, aver. 13ns, 287 MB/s
  // $  OpenSSL Random32 in 73.33ms i.e. 1.3M/s, aver. 733ns, 5.2 MB/s
  TAesPrng = class(TAesPrngAbstract)
  protected
    fBytesSinceSeed: PtrUInt;
    fSeedAfterBytes: PtrUInt;
    fAesKeySize: integer;
    fSeedEntropySource: TAesPrngGetEntropySource;
    fSeedNonce: RawByteString;
    procedure LockAndPrepareFill(Len: PtrInt); {$ifdef HASINLINE} inline; {$endif}
  public
    /// initialize the internal secret key, using Operating System entropy
    // - once created, you can tune this instance before any Fill() by setting
    // Nonce, SeedAfterBytes, SeedEntropySource or AesKeySize properties
    // - Seed execution is delayed until the first Fill() is actually made
    constructor Create; override;
    /// fill a TAesBlock with some pseudorandom data
    // - this method is thread-safe
    procedure FillRandom(out Block: TAesBlock); override;
    /// fill a 256-bit buffer with some pseudorandom data
    // - this method is thread-safe
    procedure FillRandom(out Buffer: THash256); override;
    /// fill a binary buffer with some pseudorandom data
    // - this method is thread-safe, and not-blocking for Len > 256 bytes
    procedure FillRandom(Buffer: pointer; Len: PtrInt); override;
    /// would force the internal generator to re-seed its private key
    // - as called by FillRandom() methods when SeedAfterBytes limit is reached
    // - (re)initialize the internal AES-CTR engine from SHAKE-256 GetEntropy()
    // for forward secrecy and improve backtracking resistance to state compromise
    // - this method is thread-safe
    procedure Seed; override;
    /// returns a shared instance of a TAesPrng instance
    // - if you need to generate some random content, just call the
    // TAesPrng.Main.FillRandom() overloaded methods, or directly TAesPrng.Fill()
    class function Main: TAesPrngAbstract; override;
    /// application-specific text/binary domain to personalize this instance
    property Nonce: RawByteString
      read fSeedNonce write fSeedNonce;
  published
    /// after how many generated bytes Seed method would be called
    // - default is 256 shl 20 = 256 MB; setting 0 would disable re-seeding
    property SeedAfterBytes: PtrUInt
      read fSeedAfterBytes write fSeedAfterBytes;
    /// the source of entropy used during seeding - gesSystemFast by default
    property SeedEntropySource: TAesPrngGetEntropySource
      read fSeedEntropySource write fSeedEntropySource;
    /// AES key size in bits (256 with hardware AES by default)
    property AesKeySize: integer
      read fAesKeySize write fAesKeySize;
  end;

  /// TAesPrng-compatible wrapper around FillSystemRandom()
  // - inherits its OS entropy acquisition limits and non-cryptographic padding
  // on POSIX; use TAesPrng.Fill() for general-purpose CSPRNG output
  // - may block at startup on some systems, depending on the OS source
  // - unlike TAesPrng, does not add cryptographic conditioning or expansion
  TSystemPrng = class(TAesPrngAbstract)
  public
    /// fill a binary buffer with system entropy material
    // - this method is thread-safe
    // - raises on FillSystemRandom() failure
    procedure FillRandom(Buffer: pointer; Len: PtrInt); override;
    /// returns the single system-wide instance of TSystemPrng
    // - if you need to generate some random content, just call the
    // TSystemPrng.Main.FillRandom() overloaded methods, or directly
    // TSystemPrng.Fill() class methods
    class function Main: TAesPrngAbstract; override;
  end;

{$ifndef PUREMORMOT2}
type
  /// most Operating System PRNG are very unlikely AES based - confusing
  TAesPrngSystem = TSystemPrng;
{$endif PUREMORMOT2}


var
  /// the shared TAesPrng instance returned by TAesPrng.Main class function
  // - you may override this to a customized instance, e.g. for a specific
  // random generator to be used, like TSystemPrng or TAesPrngOsl
  MainAesPrng: TAesPrngAbstract;

  /// low-level RAND_bytes() OpenSSL API function set by mormot.crypt.openssl
  // - used by TAesPrng.GetEntropy if available to add some audited entropy
  OpenSslRandBytes: function(buf: PByte; num: integer): integer; cdecl;

  /// global flag set by mormot.crypt.openssl when the OpenSSL engine is used
  HasOpenSsl: boolean;

function ToText(s: TAesPrngGetEntropySource): PShortString; overload;

/// low-level function as called by TAesPrngAbstract.RandomPassword()
// - for length>4, reduce to uppercase/lower letters, digits and $.:()?%!-+*/@#
// excluding ;,= to allow direct use in CSV content and OI against 01 confusion
function MakeStrongPassWord(var Rnd: SpiUtf8; Iteration: PInteger = nil): boolean;

/// low-level TKS1 anti-forensic diffusion of a memory buffer using SHA-256
// - shuffle in-place buf[size] using rnd[size] as reference material
// - as used by TAesPrng.AFSplit and TAesPrng.AFUnSplit
procedure AFDiffusion(buf, rnd: pointer; size: cardinal);

var
  /// salt for CryptDataForCurrentUser() per-user local file name computation
  // - is filled with some random bytes by default, but you may override
  // it for a set of custom processes calling CryptDataForCurrentUser()
  CryptProtectDataEntropy: THash256 = (
    $19, $8e, $ba, $52, $fa, $d6, $56, $99, $7b, $73, $1b, $d0, $8b, $3a, $95, $ab,
    $94, $63, $c2, $c0, $78, $05, $9c, $8b, $85, $b7, $a1, $e3, $ed, $93, $27, $18);

/// protect some data via AES-256-CFB and a secret known by the current user only
// - will include a TAesCfc.MacEncrypt() checksum to the encrypted output, so
// if Encrypt=false, would detect and return '' on incorrect Data/AppSecret
// - the application can specify a secret salt text, which should reflect the
// current execution context, to ensure nobody could decrypt the data without
// knowing this application-specific AppSecret value
// - here data is cyphered using a random secret key stored in a file located in
// ! GetSystemPath(spUserData)+sep+Pbkdf2HmacSha256(CryptProtectDataEntropy,User)
// with sep='syn_' under Windows, and sep='.syn-' under Linux/Posix
// - under Windows, it will encode the secret file via CryptProtectData DPAPI,
// so has the same security level than plain CryptDataForCurrentUserDPAPI(),
// but will be much faster, since it won't call the API each time
// - under Linux/POSIX, using $HOME user's .xxxxxxxxxxx secret file with chmod 400
// is considered to be a safe enough approach for user-specific protection
// - this function is up to 100 times faster than CryptDataForCurrentUserDPAPI,
// generates smaller results, and is consistent on all Operating Systems
// - you can use this function over a specified variable, to cypher it in place,
// with try ... finally block to protect memory access of the plain data:
// !  constructor TMyClass.Create;
// !  ...
// !    fSecret := CryptDataForCurrentUser('Some Secret Value','appsalt',true);
// !  ...
// !  procedure TMyClass.DoSomething;
// !  var plain: RawByteString;
// !  begin
// !    plain := CryptDataForCurrentUser(fSecret,'appsalt',false);
// !    try
// !      // here plain = 'Some Secret Value'
// !    finally
// !      FillZero(plain); // safely erase uncyphered content from heap
// !    end;
// !  end;
function CryptDataForCurrentUser(const Data, AppSecret: RawByteString;
  Encrypt: boolean): RawByteString;

/// symmetrical protect/obfuscate some data from some secret(s)
// - a "private key" is derivated using Pbkdf2Sha3Crypt() from the supplied
// secret values, then applied in SHAKE-128 XOF cipher mode to the input data
// - may be used as a stateless fallback to CryptDataForCurrentUser() to obfuscate
// some data, but not as secure than pure asymmetric public/private cryptogaphy
// - note that this function is much slower than CryptDataForCurrentUser()
// because of Pbkdf2Sha3(Rounds) execution time (typically 1000-3000 calls/sec)
// - pure function, by which encryption/decryption is the same symmetrical
// process, and which result length will match input's
// - at decryption, this function won't check the Data integrity nor the Secret
// accuracy: it will just uncipher and may return unexpected/aberrant content
function CryptDataWithSecret(const Data: RawByteString;
  const Secret: array of const; Rounds: integer = 1000;
  const Salt: RawByteString = 'f21d40859d9f7f4c82e7b1759c1f0ed9'): RawByteString;


{ ****************** SHA-2 SHA-3 Secure Hashing }

type
  /// shared SHA-1/SHA-2 context as used by both TSha1 and TSha256
  TShaContext = record
    /// current hash state (TSha256/224.Init expect this field to be the first)
    Hash: THash256Rec;
    /// 64-bit msg length
    MLen: QWord;
    /// 512-bit block buffer
    Buffer: THash512;
    /// current position in Buffer[0..63]
    Index: integer;
  end;

  /// 224-bit (24 bytes) memory block for SHA-224 hash digest storage
  TSha224Digest = THash224;
  PSha224Digest = ^TSha224Digest;

  /// 256-bit (32 bytes) memory block for SHA-256 hash digest storage
  TSha256Digest = THash256;
  PSha256Digest = ^TSha256Digest;

  /// 384-bit (48 bytes) memory block for SHA-384 hash digest storage
  TSha384Digest = THash384;
  PSha384Digest = ^TSha384Digest;

  /// 512-bit (64 bytes) memory block for SHA-512 hash digest storage
  TSha512Digest = THash512;
  PSha512Digest = ^TSha512Digest;

  /// implements SHA-256 hashing - and optionally SHA-224
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance, e.g. for THmacSha256
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  // - can use several asm versions with HW opcodes support on x86_64 and aarch64
  // - SHA-224 is just a truncated SHA-256 with difference initial values
  {$ifdef USERECORDWITHMETHODS}
  TSha256 = record
  {$else}
  TSha256 = object
  {$endif USERECORDWITHMETHODS}
  private
    Data: TShaContext;
  public
    /// initialize SHA-256 context for hashing
    procedure Init;
    /// initialize SHA-224 context for hashing
    procedure Init224;
    /// update the SHA-224/SHA-256 context with some data
    procedure Update(Buffer: pointer; Len: integer); overload;
    /// update the SHA-224/SHA-256 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// append one big-endian encoded 32-bit value
    procedure UpdateBigEndian(c: cardinal);
    /// finalize and compute the resulting SHA-224/SHA-256 hash Digest of all data
    // affected to Update() method
    procedure Final(out Digest: TSha256Digest; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-224/SHA-256 hash Digest of all data
    // affected to Update() method
    function Final(NoInit: boolean = false): TSha256Digest; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// one method to rule them all as SHA-256
    // - call Init, then Update(), then Final()
    procedure Full(Buffer: pointer; Len: integer; out Digest: TSha256Digest);
    /// one method to rule them all as SHA-224
    // - call Init224, then Update(), then Final()
    procedure Full224(Buffer: pointer; Len: integer; out Digest: TSha224Digest);
  end;

  /// points to SHA-256 hashing instance
  PSha256 = ^TSha256;

/// direct SHA-256 hash calculation of some binary data
// - result is returned in TSha256Digest binary format
// - since the result would be stored temporarly in the stack, it may be
// safer to use an explicit TSha256Digest variable, which would be filled
// with zeros by a ... finally FillZero()
function Sha256Digest(Data: pointer; Len: integer): TSha256Digest; overload;

/// direct SHA-256 hash calculation of some binary data
// - result is returned in TSha256Digest binary format
// - since the result would be stored temporarly in the stack, it may be
// safer to use an explicit TSha256Digest variable, which would be filled
// with zeros by a ... finally FillZero()
function Sha256Digest(const Data: RawByteString): TSha256Digest; overload;

/// direct SHA-256 hash calculation of one 256-bit data
procedure Sha256Digest(var Dest, Data: TSha256Digest); overload;

/// direct SHA-224 hash calculation of some binary data
// - result is returned in TSha224Digest binary format
// - since the result would be stored temporarly in the stack, it may be
// safer to use an explicit TSha224Digest variable, which would be filled
// with zeros by a ... finally FillZero()
function Sha224Digest(Data: pointer; Len: integer): TSha224Digest; overload;

/// direct SHA-224 hash calculation of some binary data
// - result is returned in TSha224Digest binary format
// - since the result would be stored temporarly in the stack, it may be
// safer to use an explicit TSha224Digest variable, which would be filled
// with zeros by a ... finally FillZero()
function Sha224Digest(const Data: RawByteString): TSha224Digest; overload;


type
  TSha512Hash = record
    a, b, c, d, e, f, g, h: QWord;
  end;

  /// abstract parent for implementing SHA-384, SHA-512/256 and SHA-512 hashing
  {$ifdef USERECORDWITHMETHODS}
  TSha384512 = record
  {$else}
  TSha384512 = object
  {$endif USERECORDWITHMETHODS}
  private
    Index: PtrUInt;
    MLen: QWord;
    Hash: TSha512Hash;
    Data: THash1024;
    procedure Init(InitHashes: pointer);
      {$ifdef HASINLINE} inline; {$endif}
    /// perform the final step into Hash private field
    procedure FinalStep;
  public
    /// update the SHA-384 / SHA-512/256 /  SHA-512 context with some data
    procedure Update(Buffer: pointer; Len: integer);
  end;

  /// implements SHA-384 hashing
  // - it is in fact a TSha512 truncated hash, with other initial hash values
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance, e.g. for THmacSha384
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  {$ifdef USERECORDWITHMETHODS}
  TSha384 = record
  {$else}
  TSha384 = object
  {$endif USERECORDWITHMETHODS}
  private
    Engine: TSha384512;
  public
    /// initialize SHA-384 context for hashing
    procedure Init;
    /// update the SHA-384 context with some data
    procedure Update(Buffer: pointer; Len: integer); overload;
      {$ifdef HASSAFEINLINE} inline; {$endif}
    /// update the SHA-384 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// finalize and compute the resulting SHA-384 hash Digest of all data
    // affected to Update() method
    // - will also call Init to reset all internal temporary context, for safety
    procedure Final(out Digest: TSha384Digest; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-384 hash Digest of all data
    // affected to Update() method
    function Final(NoInit: boolean = false): TSha384Digest; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// one method to rule them all
    // - call Init, then Update(), then Final()
    procedure Full(Buffer: pointer; Len: integer; out Digest: TSha384Digest);
  end;

  /// points to SHA-384 hashing instance
  PSha384 = ^TSha384;

  /// implements SHA-512/256 hashing
  // - it is in fact a TSha512 truncated hash, with other initial hash values
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  {$ifdef USERECORDWITHMETHODS}
  TSha512_256 = record
  {$else}
  TSha512_256 = object
  {$endif USERECORDWITHMETHODS}
  private
    Engine: TSha384512;
  public
    /// initialize SHA-512/256 context for hashing
    procedure Init;
    /// update the SHA-512/256 context with some data
    procedure Update(Buffer: pointer; Len: integer); overload;
      {$ifdef HASSAFEINLINE} inline; {$endif}
    /// update the SHA-512/256 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// finalize and compute the resulting SHA-512/256 hash Digest of all data
    // affected to Update() method
    // - will also call Init to reset all internal temporary context, for safety
    procedure Final(out Digest: TSha256Digest; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-384 hash Digest of all data
    // affected to Update() method
    function Final(NoInit: boolean = false): TSha256Digest; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// one method to rule them all
    // - call Init, then Update(), then Final()
    procedure Full(Buffer: pointer; Len: integer; out Digest: TSha256Digest);
  end;

  /// points to SHA-512/256 hashing instance
  PSha512_256 = ^TSha512_256;

  /// implements SHA-512 hashing
  // - by design, this algorithm is expected to be much faster on 64-bit CPU,
  // since all internal process involves QWord - but we included a SSE3 asm
  // optimized version on 32-bit CPU under Windows and Linux, which is almost
  // as fast as on plain x64, and even faster than SHA-256 and SHA-3
  // - under x86/Delphi, plain pascal is 40MB/s, SSE3 asm 180MB/s
  // - on x64, pascal Delphi is 150MB/s, and FPC is 190MB/s (thanks to native
  // RorQWord intrinsic compiler function) - we also included a SSE4 asm version
  // which outperforms other cryptographic hashes to more than 380MB/s
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance, e.g. for HMAC process
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  {$ifdef USERECORDWITHMETHODS}
  TSha512 = record
  {$else}
  TSha512 = object
  {$endif USERECORDWITHMETHODS}
  private
    Engine: TSha384512;
  public
    /// initialize SHA-512 context for hashing
    procedure Init;
    /// update the SHA-512 context with some data
    procedure Update(Buffer: pointer; Len: integer); overload;
      {$ifdef HASSAFEINLINE} inline; {$endif}
    /// update the SHA-512 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// finalize and compute the resulting SHA-512 hash Digest of all data
    // affected to Update() method
    // - will also call Init to reset all internal temporary context, for safety
    procedure Final(out Digest: TSha512Digest; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-512 hash Digest of all data
    // affected to Update() method
    function Final(NoInit: boolean = false): TSha512Digest; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// one method to rule them all
    // - call Init, then Update(), then Final()
    procedure Full(Buffer: pointer; Len: integer; out Digest: TSha512Digest);
  end;

  /// points to SHA-512 hashing instance
  PSha512 = ^TSha512;

const
  cKeccakNumberOfRounds   = 24;
  cKeccakMaximumRateBits  = 1536;
  cKeccakPermutationBits  = 1600;
  cKeccakMaximumRateBytes = cKeccakMaximumRateBits div 8;
  cKeccakPermutationQWord = cKeccakPermutationBits div 64;

type
  /// SHA-3, SHAKE and original Keccak instances
  // - SHA3_224..SHA3_512 output 224, 256, 384 and 512 bits of cryptographic hash
  // - SHAKE_128 and SHAKE_256 implements a XOF/cipher generator
  // - KECCAK_256 uses the original padding, as required e.g. by Ethereum
  TSha3Algo = (
    SHA3_224,
    SHA3_256,
    SHA3_384,
    SHA3_512,
    SHAKE_128,
    SHAKE_256,
    KECCAK_256);

  /// raw SHA-3 / Keccak state engine as used by the TSha3 high-level wrapper
  {$ifdef USERECORDWITHMETHODS}
  TSha3Context = record
  {$else}
  TSha3Context = object
  {$endif USERECORDWITHMETHODS}
  public
    State: array[0 .. cKeccakPermutationQWord - 1] of QWord;
    DataQueue: array[0 .. cKeccakMaximumRateBytes - 1] of byte;
    Rate: integer;
    Capacity: integer;
    BitsInQueue: integer;
    BitsAvailableForSqueezing: integer;
    Algo: TSha3Algo;
    Squeezing: boolean;
    procedure Init(aAlgo: TSha3Algo);
    procedure AbsorbQueue;
    procedure Absorb(Data: PByteArray; databitlen: integer);
    procedure AbsorbFinal(Data: PByteArray; databitlen: integer);
    procedure PadAndSwitchToSqueezingPhase;
    procedure Squeeze(output: PByteArray; outputLength: PtrInt);
    procedure FinalBit_LSB(bits: byte; bitlen: integer; hashval: pointer;
      numbits: integer);
  end;
  PSha3Context = ^TSha3Context;

  /// implements SHA-3 (Keccak) hashing
  // - Keccak was the winner of the NIST hashing competition for a new hashing
  // algorithm to provide an alternative to SHA-256. It became SHA-3 and was
  // named by NIST a FIPS 180-4, then FIPS 202 hashing standard in 2015
  // - by design, SHA-3 doesn't need to be encapsulated into a HMAC algorithm,
  // since it already includes proper padding, so keys could be concatenated
  // - this implementation is based on Wolfgang Ehrhardt's and Eric Grange's,
  // with manually optimized x64 assembly, with AVX2 runtime detection
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance, e.g. after InitCypher
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  {$ifdef USERECORDWITHMETHODS}
  TSha3 = record
  {$else}
  TSha3 = object
  {$endif USERECORDWITHMETHODS}
  private
    Data: TSha3Context;
  public
    /// initialize SHA-3 context for hashing
    // - in practice, you may use SHA3_256 or SHA3_512 to return THash256
    // or THash512 digests
    procedure Init(Algo: TSha3Algo);
    /// update the SHA-3 context with some data
    procedure Update(Buffer: pointer; Len: integer); overload;
    /// update the SHA-3 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// finalize and compute the resulting SHA-3 hash 256-bit Digest
    procedure Final(out Digest: THash256; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-3 hash 512-bit Digest
    procedure Final(out Digest: THash512; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-3 hash 256-bit Digest
    function Final256(NoInit: boolean = false): THash256;
    /// finalize and compute the resulting SHA-3 hash 512-bit Digest
    function Final512(NoInit: boolean = false): THash512;
    /// finalize and compute the resulting SHA-3 hash Digest
    // - Digest destination buffer must contain enough bytes
    // - default DigestBits=0 will write the default number of bits to Digest
    // output memory buffer, according to the current TSha3Algo
    // - with NoInit=true, you can call this method several times, to use this
    // SHA-3 hasher in "Extendable-Output Function" (XOF) mode
    procedure Final(Digest: pointer; DigestBits: integer = 0;
      NoInit: boolean = false); overload;
    /// compute a SHA-3 hash 256-bit Digest from a buffer, in one call
    // - call Init, then Update(), then Final() using SHA3_256 into a THash256
    procedure Full(Buffer: pointer; Len: integer; out Digest: THash256); overload;
    /// compute a SHA-3 hash 512-bit Digest from a buffer, in one call
    // - call Init, then Update(), then Final() using SHA3_512 into a THash512
    procedure Full(Buffer: pointer; Len: integer; out Digest: THash512); overload;
    /// compute a SHA-3 hash Digest from a buffer, in one call
    // - call Init, then Update(), then Final() using the supplied algorithm
    // - default DigestBits=0 will write the default number of bits to Digest
    // output memory buffer, according to the specified TSha3Algo
    procedure Full(Algo: TSha3Algo; Buffer: pointer; Len: integer;
      Digest: pointer; DigestBits: integer = 0); overload;
    /// compute a SHA-3 hash hexadecimal Digest from a buffer, in one call
    // - call Init, then Update(), then Final() using the supplied algorithm
    // - default DigestBits=0 will write the default number of bits to Digest
    // output memory buffer, according to the specified TSha3Algo
    function FullStr(Algo: TSha3Algo; Buffer: pointer; Len: integer;
      DigestBits: integer = 0): RawUtf8;
    /// uses SHA-3 in "Extendable-Output Function" (XOF) to cypher some content
    // - there is no MAC stored in the resulting binary
    // - Source and Dest will have the very same DataLen size in bytes,
    // and Dest will be Source XORed with the XOF output, so encryption and
    // decryption are just obtained by the same symmetric call
    // - in this implementation, Source and Dest should point to two diverse buffers
    // - for safety, the Key should be a secret value, pre-pended with a random
    // salt/IV or a resource-specific identifier (e.g. a record ID or a S/N),
    // to avoid reverse composition of the cypher from known content - note that
    // concatenating keys with SHA-3 is as safe as computing a HMAC for SHA-2
    procedure Cypher(Key, Source, Dest: pointer; KeyLen, DataLen: integer;
      Algo: TSha3Algo = SHAKE_256); overload;
    /// uses SHA-3 in "Extendable-Output Function" (XOF) to cypher some content
    // - this overloaded function works with RawByteString content
    // - resulting string will have the very same size than the Source
    // - XOF is implemented as a symmetrical algorithm: use this Cypher()
    // method for both encryption and decryption of any buffer
    function Cypher(const Key, Source: RawByteString;
      Algo: TSha3Algo = SHAKE_256): RawByteString; overload;
    /// uses SHA-3 in "Extendable-Output Function" (XOF) to cypher some content
    // - prepare the instance to further Cypher() calls
    // - you may reuse the very same TSha3 instance by copying it to a local
    // variable before calling this method (this copy is thread-safe)
    // - works with RawByteString content
    procedure InitCypher(Key: pointer; KeyLen: integer;
      Algo: TSha3Algo = SHAKE_256); overload;
    /// uses SHA-3 in "Extendable-Output Function" (XOF) to cypher some content
    // - prepare the instance to further Cypher() calls
    // - you may reuse the very same TSha3 instance by copying it to a local
    // variable before calling this method (this copy is thread-safe)
    // - works with RawByteString content
    procedure InitCypher(const Key: RawByteString;
      Algo: TSha3Algo = SHAKE_256); overload;
    /// uses SHA-3 in "Extendable-Output Function" (XOF) to cypher some content
    // - this overloaded function expects the instance to have been prepared
    // by previous InitCypher call and requires Source <> Dest by design
    // - resulting Dest buffer will have the very same size than the Source
    // - XOF is implemented as a symmetrical algorithm: use this Cypher()
    // method for both encryption and decryption of any buffer
    // - you can call this method several times, to work with a stream buffer;
    // but for safety, you should eventually call Done
    procedure Cypher(Source, Dest: pointer; DataLen: integer); overload;
    /// uses SHA-3 in "Extendable-Output Function" (XOF) to cypher some content
    // - this overloaded function expects the instance to have been prepared
    // by previous InitCypher call
    // - resulting string will have the very same size than the Source
    // - XOF is implemented as a symmetrical algorithm: use this Cypher()
    // method for both encryption and decryption of any buffer
    // - you can call this method several times, to work with a stream buffer;
    // but for safety, you should eventually call Done
    function Cypher(const Source: RawByteString): RawByteString; overload;
    /// returns the algorithm specified at Init()
    function Algorithm: TSha3Algo;
    /// fill all used memory context with zeros, for safety
    // - is necessary only when NoInit is set to true (e.g. after InitCypher)
    procedure Done;
  end;

  /// points to SHA-3 hashing instance
  PSha3 = ^TSha3;

function ToText(algo: TSha3Algo): PShortString; overload;



{ ****************** Deprecated MD5 SHA-1 Algorithms }

type
  /// 128-bit memory block for MD5 hash digest storage
  TMd5Digest = THash128;
  PMd5Digest = ^TMd5Digest;

  /// 160 bits memory block for SHA-1 hash digest storage
  TSha1Digest = THash160;
  PSha1Digest = ^TSha1Digest;

  TMd5In = TBlock512;
  PMd5In = ^TMd5In;
  TMd5Buf = TBlock128;

  /// implements MD5 hashing  - and could also implement MD4 if really needed
  // - those algorithms have known weaknesses, so should not be considered as
  // cryptographic secure, but are available for compatibility purposes
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  // - this implementation has optimized x86 and x64 assembly, and a pure-pascal
  // fallback code on other CPUs (and for the MD4 algorithm)
  // - you can use this engine with MD4 by using mormot.crypt.other.pas functions
  {$ifdef USERECORDWITHMETHODS}
  TMd5 = record
  {$else}
  TMd5 = object
  {$endif USERECORDWITHMETHODS}
  private
    in_: TMd5In;
    bytes: array[0..1] of cardinal;
    buf: TMd5Buf;
    transform: procedure(var mdbuf: TMd5Buf; const mdin: TMd5In);
  public
    /// initialize MD5 context for hashing
    // - can use this instance with MD4 by using mormot.crypt.other.pas functions
    procedure Init(process: pointer = nil);
    /// update the MD5 context with some data
    procedure Update(const buffer; Len: cardinal); overload;
    /// update the MD5 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// finalize the MD5 hash process
    // - the resulting hash digest would be stored in buf public variable
    procedure Finalize;
    /// finalize and compute the resulting MD5 hash Digest of all data
    // affected to Update() method
    procedure Final(out result: TMd5Digest; aNoInit: boolean = true); overload;
    /// finalize and compute the resulting MD5 hash Digest of all data
    // affected to Update() method
    function Final: TMd5Digest; overload;
    /// one method to rule them all
    // - call Init, Update(), then Final() with a stack-allocated context
    procedure Full(Buffer: pointer; Len: integer; out Digest: TMd5Digest);
  end;
  PMd5 = ^TMd5;

  /// implements SHA-1 hashing
  // - this algorithm has known weaknesses, so should not be considered as
  // cryptographic secure, but is available for other purposes
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of one initialized instance, e.g. for HMAC process
  // - see TSynHasher if you expect to support more than one algorithm at runtime
  {$ifdef USERECORDWITHMETHODS}
  TSha1 = record
  {$else}
  TSha1 = object
  {$endif USERECORDWITHMETHODS}
  private
    Data: TShaContext;
  public
    /// initialize SHA-1 context for hashing
    procedure Init;
    /// update the SHA-1 context with some data
    procedure Update(Buffer: pointer; Len: integer); overload;
    /// update the SHA-1 context with some data
    procedure Update(const Buffer: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// finalize and compute the resulting SHA-1 hash Digest of all data
    // affected to Update() method
    // - will also call Init to reset all internal temporary context, for safety
    procedure Final(out Digest: TSha1Digest; NoInit: boolean = false); overload;
    /// finalize and compute the resulting SHA-1 hash Digest of all data
    // affected to Update() method
    // - will also call Init to reset all internal temporary context, for safety
    function Final(NoInit: boolean = false): TSha1Digest; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// one method to rule them all
    // - call Init, then Update(), then Final()
    procedure Full(Buffer: pointer; Len: integer; out Digest: TSha1Digest);
  end;

  /// points to SHA-1 hashing instance
  PSha1 = ^TSha1;

/// direct MD5 hash calculation of some data
function Md5Buf(const Buffer; Len: cardinal): TMd5Digest;

/// compute the HTDigest for a user and a realm, according to a supplied password
// - apache-compatible: 'agent007:download area:8364d0044ef57b3defcfa141e8f77b65'
function HTDigest(const user, realm, pass: RawByteString): RawUtf8;


{ ****************** HMAC Authentication over SHA-256 }

// other HMAC algorithms are available via mormot.core.secure.pas TSynSigner:
// we kept here only HMAC-SHA-256 which is used internally by this unit

// HMAC-CRC-256C and HMAC-CRC-32C non-cryptographic algorithms have been moved
// to the mormot.crypt.ecc unit, which is the only one making use of those

type
  /// compute the HMAC message authentication code using SHA-256 as hash function
  // - you may use HmacSha256() overloaded functions for one-step process
  // - we defined a record instead of a class, to allow stack allocation and
  // thread-safe reuse of a given instance via Compute(), e.g. for fast PBKDF2
  {$ifdef USERECORDWITHMETHODS}
  THmacSha256 = record
  {$else}
  THmacSha256 = object
  {$endif USERECORDWITHMETHODS}
  private
    sha: TSha256;
    step7data: THash512Rec;
  public
    /// prepare the SHA-256 HMAC authentication with the supplied key
    // - content of this record is stateless, so you can prepare a HMAC for a
    // key using Init, then copy this THmacSha256 instance to a local variable,
    // and use this local thread-safe copy for actual HMAC computing
    procedure Init(key: pointer; keylen: integer); overload;
    /// prepare the SHA-256 HMAC authentication with the supplied key
    procedure Init(const key: RawByteString); overload;
    /// call this method for each continuous message block
    // - iterate over all message blocks, then call Done to retrieve the HMAC
    procedure Update(msg: pointer; msglen: integer); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// call this method for each continuous message block
    // - iterate over all message blocks, then call Done to retrieve the HMAC
    procedure Update(const msg: THash128); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// call this method for each continuous message block
    // - iterate over all message blocks, then call Done to retrieve the HMAC
    procedure Update(const msg: THash256); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// call this method for each continuous message block
    // - iterate over all message blocks, then call Done to retrieve the HMAC
    procedure Update(const msg: RawByteString); overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// append one big-endian encoded 32-bit value
    procedure UpdateBigEndian(c: cardinal);
      {$ifdef HASINLINE} inline; {$endif}
    /// computes the HMAC of all supplied message according to the key
    procedure Done(out result: TSha256Digest; NoInit: boolean = false); overload;
    /// computes the HMAC of all supplied message according to the key
    procedure Done(out result: RawUtf8; NoInit: boolean = false); overload;
    /// computes the HMAC of the supplied message according to the key
    // - expects a previous call on Init() to setup the shared key
    // - similar to a single Update(msg,msglen) followed by Done, but re-usable
    // - this method is thread-safe on any shared THmacSha256 instance
    procedure Compute(msg: pointer; msglen: integer; out result: TSha256Digest);
  end;

  /// points to a HMAC message authentication context using SHA-256
  PHmacSha256 = ^THmacSha256;

/// compute the HMAC message authentication code using SHA-256 as hash function
procedure HmacSha256(const key, msg: RawByteString;
  out result: TSha256Digest); overload;

/// compute the HMAC message authentication code using SHA-256 as hash function
procedure HmacSha256(const key: TSha256Digest; const msg: RawByteString;
  out result: TSha256Digest); overload;

/// compute the HMAC message authentication code using SHA-256 as hash function
procedure HmacSha256(key, msg: pointer; keylen, msglen: integer;
  out result: TSha256Digest); overload;

/// compute the HMAC message authentication code using SHA-256 as hash function
procedure HmacSha256U(key: pointer; len: integer; const msg: array of RawByteString;
  out result: TSha256Digest; msgSeparator: AnsiChar = #0);


{ ****************** PBKDF2 Key Derivation over SHA-256 and SHA-3 }

// other PBKDF2 algorithms are available via mormot.core.secure.pas TSynSigner:
// we kept here only SHA-256 and SHA-3  which is used internally by this unit

/// compute the PBKDF2 derivation of a password using HMAC over SHA-256
// - this function expect the resulting key length to match SHA-256 digest size
procedure Pbkdf2HmacSha256(const password, salt: RawByteString;
  count: integer; out result: TSha256Digest; const saltdefault: RawByteString = '';
  partnumber: integer = 1); overload;

/// compute the PBKDF2 derivation of a password using HMAC over SHA-256
// - overload to iterate Pbkdf2HmacSha256() until destlen bytes are returned
function Pbkdf2HmacSha256(const password, salt: RawByteString;
  count, destlen: cardinal): RawByteString; overload;

/// safe key derivation using iterated SHA-3 hashing
// - you can use SHA3_224, SHA3_256, SHA3_384, SHA3_512 algorithm to fill
// the result buffer with the default sized derivated key of 224,256,384 or 512
// bits (leaving resultbytes = 0)
// - or you may select SHAKE_128 or SHAKE_256, and specify any custom key size
// in resultbytes (used e.g. by  Pbkdf2Sha3Crypt)
procedure Pbkdf2Sha3(algo: TSha3Algo; const password, salt: RawByteString;
  count: integer; result: PByte; resultbytes: integer = 0);

/// encryption/decryption of any data using iterated SHA-3 hashing key derivation
// - specified algo is expected to be SHAKE_128 or SHAKE_256
// - expected the supplied data buffer to be small, because the whole buffer
// will be hashed in XOF mode count time, so it would be slow - for big content,
// consider using an AES Cypher after 256-bit Pbkdf2Sha3 key derivation
// - as used e.g. by the CryptDataWithSecret() function
procedure Pbkdf2Sha3Crypt(algo: TSha3Algo; const password, salt: RawByteString;
  count: integer; var data: RawByteString);


{ ****************** Digest/Hash to Hexadecimal Text Conversion }

const
  SHA1DIGESTSTRLEN = SizeOf(TSha1Digest) * 2;
  SHA256DIGESTSTRLEN = SizeOf(TSha256Digest) * 2;
  MD5DIGESTSTRLEN = SizeOf(TMd5Digest) * 2;

/// compute the hexadecial representation of an AES 16-byte block
// - returns a stack-allocated short string
function AesBlockToShortString(const block: TAesBlock): TShort32; overload;
  {$ifdef HASINLINE}inline;{$endif}

/// compute the hexadecial representation of an AES 16-byte block
// - fill a stack-allocated short string
procedure AesBlockToShortString(const block: TAesBlock; out result: TShort32); overload;
  {$ifdef HASINLINE}inline;{$endif}

/// compute the hexadecial representation of an AES 16-byte block
function AesBlockToString(const block: TAesBlock): RawUtf8;


/// direct MD5 hash calculation of some data (string-encoded)
// - result is returned in lowercase hexadecimal format
function Md5(const s: RawByteString): RawUtf8;

/// compute the lowercase hexadecimal representation of a MD5 digest
function Md5DigestToString(const dig: TMd5Digest): RawUtf8;
  {$ifdef HASINLINE}inline;{$endif}

/// compute the MD5 digest from its hexadecimal representation
// - returns true on success (i.e. Source has the expected size and characters)
// - just a wrapper around mormot.core.text.HexToBin()
function Md5StringToDigest(const Source: RawUtf8; out Dest: TMd5Digest): boolean;

/// direct SHA-1 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
function Sha1(const s: RawByteString): RawUtf8;

/// compute the hexadecimal representation of a SHA-1 digest
function Sha1DigestToString(const dig: TSha1Digest): RawUtf8;
  {$ifdef HASINLINE}inline;{$endif}

/// compute the SHA-1 digest from its hexadecimal representation
// - returns true on success (i.e. Source has the expected size and characters)
// - just a wrapper around mormot.core.text.HexToBin()
function Sha1StringToDigest(const Source: RawUtf8; out Dest: TSha1Digest): boolean;
  {$ifdef HASINLINE}inline;{$endif}

/// direct SHA-224 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
function Sha224(const s: RawByteString): RawUtf8; overload;

/// direct SHA-224 hash calculation of some binary data
// - result is returned in hexadecimal format
function Sha224(Data: pointer; Len: integer): RawUtf8; overload;

/// compute the hexadecimal representation of a SHA-224 digest
function Sha224DigestToString(const dig: TSha224Digest): RawUtf8;
  {$ifdef HASINLINE}inline;{$endif}

/// compute the SHA-224 digest from its hexadecimal representation
// - returns true on success (i.e. Source has the expected size and characters)
// - just a wrapper around mormot.core.text.HexToBin()
function Sha224StringToDigest(const Source: RawUtf8; out Dest: TSha224Digest): boolean;
  {$ifdef HASINLINE}inline;{$endif}

/// direct SHA-256 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
function Sha256(const s: RawByteString): RawUtf8; overload;

/// direct SHA-256 hash calculation of some binary data
// - result is returned in hexadecimal format
function Sha256(Data: pointer; Len: integer): RawUtf8; overload;

/// direct SHA-256 hash calculation of some appended string-encoded binary values
// - result is returned in hexadecimal format
function Sha256U(const s: array of RawByteString): RawUtf8;

/// compute the hexadecimal representation of a SHA-256 digest
function Sha256DigestToString(const dig: TSha256Digest): RawUtf8;
  {$ifdef HASINLINE}inline;{$endif}

/// compute the SHA-256 digest from its hexadecimal representation
// - returns true on success (i.e. Source has the expected size and characters)
// - just a wrapper around mormot.core.text.HexToBin()
function Sha256StringToDigest(const Source: RawUtf8; out Dest: TSha256Digest): boolean;
  {$ifdef HASINLINE}inline;{$endif}

/// direct SHA-384 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
function Sha384(const s: RawByteString): RawUtf8;

/// compute the hexadecimal representation of a SHA-384 digest
function Sha384DigestToString(const dig: TSha384Digest): RawUtf8;
  {$ifdef HASINLINE}inline;{$endif}

/// direct SHA-512/256 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
function Sha512_256(const s: RawByteString): RawUtf8;

/// direct SHA-512 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
function Sha512(const s: RawByteString): RawUtf8;

/// compute the hexadecimal representation of a SHA-512 digest
function Sha512DigestToString(const dig: TSha512Digest): RawUtf8;
  {$ifdef HASINLINE}inline;{$endif}

/// direct SHA-3 hash calculation of some data (string-encoded)
// - result is returned in hexadecimal format
// - default DigestBits=0 will write the default number of bits to Digest
// output memory buffer, according to the specified TSha3Algo
function Sha3(Algo: TSha3Algo; const s: RawByteString;
  DigestBits: integer = 0): RawUtf8; overload;

/// direct SHA-3 hash calculation of some binary buffer
// - result is returned in hexadecimal format
// - default DigestBits=0 will write the default number of bits to Digest
// output memory buffer, according to the specified TSha3Algo
function Sha3(Algo: TSha3Algo; Buffer: pointer; Len: integer;
  DigestBits: integer = 0): RawUtf8; overload;

/// compute an original Keccak-256 binary digest (distinct from SHA3-256)
procedure Keccak256Full(Buffer: pointer; Len: integer; out Digest: THash256);

/// compute an original Keccak-256 lowercase hexadecimal digest
function Keccak256(const s: RawByteString): RawUtf8;

/// SHA-256 hash calculation with length padding if shorter than 256 bytes
// - WARNING: this algorithm is DEPRECATED, and supplied only for backward
// compatibility with mORMot 1 code (CryptDataForCurrentUser or TProtocolAes)
// - DO NOT use for new code or newly generated data
// - see TSynSigner.Pbkdf2 or "Modular Crypt" for safer password derivation
procedure Sha256Weak(const s: RawByteString; out Digest: TSha256Digest);


{ ************ Non Cryptographic Random Generators for Testing or IV Filling }

/// get 128-bit of unpredictable random, suitable for Initialization Vectors
// - will use its own AES-CTR instance, feeded once from TAesPrng.Main
// - ensure uniqueness, unpredictability, high entropy, large period and
// resistance to cryptographic attacks with an efficient thread-safe process
// - TLecuyer is predictable so is considered unsafe to generate IV or MAC
// - can optionally return additional 128-bit of output
procedure Random128(iv: PAesBlock; iv2: PAesBlock = nil); overload;

/// get 128-bit of unpredictable random as 16-byte RawByteString
procedure Random128(var Value: RawByteString); overload;

/// initialize a Pierre L'Ecuyer gsl_rng_taus2 Tausworthe/LFSR generator
// - used e.g. as a local thread-safe source of uniformly distributed randomness
function RandomLecuyer(var rnd: TLecuyer): PLecuyer;

/// get a random 100000000..999999999, i.e. exactly 9 digits with no leading zero
// - returns 0 if our Random128() unpredictable generator is clearly broken
function Random9Digits: cardinal;

/// compute a random UUid value from the Random128() generator and RFC 4122
// - to derivate a Uuid from a name see IdentifierGuid()/DotNetIdentifierGuid()
procedure RandomGuid(out result: TGuid); overload;

/// compute a random UUid value from the Random128() generator and RFC 4122
// - to derivate a Uuid from a name see IdentifierGuid()/DotNetIdentifierGuid()
function RandomGuid: TGuid; overload;
  {$ifdef HASINLINE}inline;{$endif}

/// check if the supplied UUid value was randomly-generated according to RFC 4122
function IsRandomGuid(u: PHash128): boolean;

const
  /// RFC 4122 standard UUID v5 namespace for domain names e.g. 'example.com'
  UUID_DNS:  TGuid = '{6ba7b810-9dad-11d1-80b4-00c04fd430c8}';
  /// RFC 4122 standard UUID v5 namespace for URL, e.g. 'https://example.com/page'
  UUID_URL:  TGuid = '{6ba7b811-9dad-11d1-80b4-00c04fd430c8}';
  /// RFC 4122 standard UUID v5 namespace for ISO Object Identifiers
  UUID_OID:  TGuid = '{6ba7b812-9dad-11d1-80b4-00c04fd430c8}';
  /// RFC 4122 standard UUID v5 namespace for X.500 Distinguished Names (DN)
  UUID_X500: TGuid = '{6ba7b814-9dad-11d1-80b4-00c04fd430c8}';

/// compute a GUID from an identifier, following RFC 4122 standard UUID v5
// - use standard UUID_DNS/UUID_URL/UUID_OID/UUID_X500 or your own namespace
// - the name is case-sensitive during this generation
// - e.g. 'www.opentofu.org' DNS into {df1e675d-b743-5f6c-9952-6311d0f141df}
procedure IdentifierGuid(const name: RawUtf8; out guid: TGuid;
  const namespace: TGuid);

/// compute a GUID from an identifier, as does DotNet using SHA-1 hashing
// - the name is case-insensitive during this generation
// - compatible with Windows ETW name-based Provider ID / Control GUID
// - e.g. 'MyCompany.MyComponent' into {ce5fa4ea-ab00-5402-8b76-9f76ac858fb5}
procedure DotNetIdentifierGuid(const name: RawUtf8; out guid: TGuid);

/// check if the supplied UUid value was identifier-derivated according to RFC 4122
function IsIdentifierGuid(u: PHash128): boolean;

/// this unit maintains per-thread TLecuyer generators initalized by RandomLecuyer()
// - e.g. so that tests won't interfere with SharedRandom actual framework process
// - as used e.g. by RandomByteString(), RandomUtf8() or RandomIdentifier()
function ThreadRandom: PLecuyer;

{$ifndef PUREMORMOT2}
function Lecuyer: PLecuyer; {$ifdef HASINLINE} inline; {$endif}
{$endif PUREMORMOT2}

/// fill a RawByteString with random bytes from per-thread gsl_rng_taus2 generator
// - content is really binary, i.e. would contain the whole #0..#255 byte range
// - use the same ThreadRandom generator than RandomAnsi7() or RandomIdentifier()
function RandomByteString(Count: integer; var Dest;
  CodePage: cardinal = CP_RAWBYTESTRING): pointer;

/// create a temporary string random content, WinAnsi (code page 1252) content
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
function RandomWinAnsi(CharCount: integer): WinAnsiString;

/// create a temporary UTF-8 random string, from RandomWinAnsi() content
// - CharCount is the number of random WinAnsi chars, so it is very likely that
// length(result) > CharCount once encoded into UTF-8
// - use the same ThreadRandom generator than RandomAnsi7() or RandomIdentifier()
function RandomUtf8(CharCount: integer): RawUtf8;

/// create a temporary UTF-16 random string, from RandomWinAnsi() content
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
function RandomUnicode(CharCount: integer): SynUnicode;

/// create a temporary string random content, using only ASCII 7-bit chars
// - e.g. RandomAnsi7(10) = '1d2I(\?U; ' (from #$20 space to #$7e tilde)
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
function RandomAnsi7(CharCount: integer; CodePage: integer = CP_UTF8): RawByteString;

/// create a temporary string random content, using A..Z,_,0..9 chars only
// - for a strong password, use safer TAesPrng.Main.RandomPassword method
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
function RandomIdentifier(CharCount: integer): RawUtf8;

/// create a temporary string random content, using uri-compatible chars only
// - RandomIdentifier() only has uppercase chars whereas this one has lower too
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
function RandomUri(CharCount: integer): RawUtf8;

/// create a temporary string, containing some fake text, with paragraphs
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
function RandomTextParagraph(WordCount: integer; LastPunctuation: AnsiChar = '.';
  const RandomInclude: RawUtf8 = ''): RawUtf8;

/// add some "bla bli blo blu" text, with paragraphs, to a TextWriter instance
// - use the same ThreadRandom generator than RandomUtf8() or RandomIdentifier()
procedure AddRandomTextParagraph(WR: TTextWriter; WordCount: integer;
  LastPunctuation: AnsiChar = '.'; const RandomInclude: RawUtf8 = '';
  NoLineFeed: boolean = false);

{$ifndef PUREMORMOT2}
function RandomString(CharCount: integer): WinAnsiString;
  {$ifdef HASINLINE}inline;{$endif}
{$endif PUREMORMOT2}


implementation

{ ****************** Include Tuned INTEL/AMD Assembly }

{ we need to define now some shared types and constants used also from asm }

type
  TShaHash = record
    // will use A..E with TSha1, A..H with TSha256
    A, B, C, D, E, F, G, H: cardinal;
  end;
  {$ifdef ASMAESNI}
  TAesNiBlocks4Params = record
    ctxt, src, dst: pointer;
    groups: PtrUInt; // groups of four blocks, not a byte count
  end;
  {$endif ASMAESNI}

const
  // used by SHA-256
  K256: TBlock2048 = (
    $428a2f98, $71374491, $b5c0fbcf, $e9b5dba5, $3956c25b, $59f111f1, $923f82a4,
    $ab1c5ed5, $d807aa98, $12835b01, $243185be, $550c7dc3, $72be5d74, $80deb1fe,
    $9bdc06a7, $c19bf174, $e49b69c1, $efbe4786, $0fc19dc6, $240ca1cc, $2de92c6f,
    $4a7484aa, $5cb0a9dc, $76f988da, $983e5152, $a831c66d, $b00327c8, $bf597fc7,
    $c6e00bf3, $d5a79147, $06ca6351, $14292967, $27b70a85, $2e1b2138, $4d2c6dfc,
    $53380d13, $650a7354, $766a0abb, $81c2c92e, $92722c85, $a2bfe8a1, $a81a664b,
    $c24b8b70, $c76c51a3, $d192e819, $d6990624, $f40e3585, $106aa070, $19a4c116,
    $1e376c08, $2748774c, $34b0bcb5, $391c0cb3, $4ed8aa4a, $5b9cca4f, $682e6ff3,
    $748f82ee, $78a5636f, $84c87814, $8cc70208, $90befffa, $a4506ceb, $bef9a3f7,
    $c67178f2);

var
  {$ifdef USEAESNIHASH}
  // SSE2-aligned 64 random bytes set at startup to avoid hash flooding
  AesNiHashKey: PHash512; // = AesNiHashAntiFuzzTable
  {$endif USEAESNIHASH}
  // filled by ComputeAesStaticTables if needed - don't change the order below
  Td0, Td1, Td2, Td3, Te0, Te1, Te2, Te3: TByteToCardinal;
  SBox, InvSBox: TByteToByte;

{$ifdef ASMX64}
  {$include mormot.crypt.core.asmx64.inc}
{$endif ASMX64}

{$ifdef ASMX86}
  {$include mormot.crypt.core.asmx86.inc}
{$endif ASMX86}

// AARCH64 hardware acceleration is done via linked .o files of C intrinsics
// - see USEARMCRYPTO conditional and armv8.o / sha256armv8.o statics


{ ****************** Low-Level Memory Buffers Helper Functions }

procedure XorBlock16(A, B: PPtrIntArray);
begin
  A[0] := A[0] xor B[0];
  A[1] := A[1] xor B[1];
  {$ifdef CPU32}
  A[2] := A[2] xor B[2];
  A[3] := A[3] xor B[3];
  {$endif CPU32}
end;

procedure XorBlock16(A, B, C: PPtrIntArray);
begin
  B[0] := A[0] xor C[0];
  B[1] := A[1] xor C[1];
  {$ifdef CPU32}
  B[2] := A[2] xor C[2];
  B[3] := A[3] xor C[3];
  {$endif CPU32}
end;

procedure Xor32By128(dst, src: PCardinalArray; last: PtrUInt; mask: cardinal);
begin
  last := PtrUInt(@src[last]);
  repeat
    dst[0] := src[0] xor mask; // perform 128-bit per iteration
    dst[1] := src[1] xor mask;
    dst[2] := src[2] xor mask;
    dst[3] := src[3] xor mask;
    src := @src[4];
    dst := @dst[4];
  until PtrUInt(src) >= last;
end;

procedure XorMemoryTrailer(Dest, Source1, Source2: PByteArray; Size: PtrUInt);
  {$ifdef HASINLINE}inline;{$endif}
begin // just XOR 0..15 of bytes
  while Size <> 0 do
  begin
    dec(Size);
    Dest[Size] := Source1[Size] xor Source2[Size];
  end;
end;

procedure Xor256(dst, src: PPtrIntArray);
begin
  dst[0] := dst[0] xor src[0];
  dst[1] := dst[1] xor src[1];
  dst[2] := dst[2] xor src[2];
  dst[3] := dst[3] xor src[3];
  {$ifdef CPU32}
  dst[4] := dst[4] xor src[4];
  dst[5] := dst[5] xor src[5];
  dst[6] := dst[6] xor src[6];
  dst[7] := dst[7] xor src[7];
  {$endif CPU32}
end;

{$ifndef ASMSSE2}
{$ifdef CPU32}
procedure Xor512(dst, src: PPtrIntArray); {$ifdef HASINLINE} inline; {$endif}
var
  i: PtrInt;
begin
  for i := 0 to 15 do
    dst[i] := dst[i] xor src[i];
end;

procedure Move512(dst, src: PPtrIntArray); {$ifdef HASINLINE} inline; {$endif}
var
  i: PtrInt;
begin
  for i := 0 to 15 do
    dst[i] := src[i];
end;
{$else}
procedure Xor512(dst, src: PPtrIntArray); inline;
begin
  dst[0] := dst[0] xor src[0];
  dst[1] := dst[1] xor src[1];
  dst[2] := dst[2] xor src[2];
  dst[3] := dst[3] xor src[3];
  dst[4] := dst[4] xor src[4];
  dst[5] := dst[5] xor src[5];
  dst[6] := dst[6] xor src[6];
  dst[7] := dst[7] xor src[7];
end;

procedure Move512(dst, src: PPtrIntArray); inline;
begin
  dst[0] := src[0];
  dst[1] := src[1];
  dst[2] := src[2];
  dst[3] := src[3];
  dst[4] := src[4];
  dst[5] := src[5];
  dst[6] := src[6];
  dst[7] := src[7];
end;
{$endif CPU32}
{$endif ASMSSE2}

function Hash128ToExt(P: PHash128Rec): TSynExtended;
const
  COEFF64: TSynExtended = (1.0 / $80000000) / $100000000;  // 2^-63
begin
  // no need to XOR with P.Hi since P input is from an AES permutation algorithm
  result := (P.Lo and $7fffffffffffffff) * COEFF64;
  P.Lo := 0;
end;

function Hash128ToDouble(P: PHash128Rec): double;
const
  COEFF64: double = (1.0 / $80000000) / $100000000;  // 2^-63
begin
  // no need to XOR with P.Lo since P input is from an AES permutation algorithm
  result := (P.Hi and $7fffffffffffffff) * COEFF64;
  P.Hi := 0;
end;

function Hash128ToSingle(P: PHash128Rec): single;
const
  COEFF64: single = (1.0 / $80000000) / $100000000;  // 2^-63
begin
  // no need to XOR with P.Hi since P input is from an AES permutation algorithm
  result := (P.Lo and $7fffffffffffffff) * COEFF64;
  P.Lo := 0;
end;


{ *************** 256-bit BigInt Low-Level Computation for ECC }

{$ifndef ASMINTEL} // i386+x64 asm of all those 128-bit and 256-bit functions

procedure bswap256(s, d: PIntegerArray);
begin
  {$ifdef FPC} // use fast platform-specific function
  d[0] := SwapEndian(s[0]);
  d[1] := SwapEndian(s[1]);
  d[2] := SwapEndian(s[2]);
  d[3] := SwapEndian(s[3]);
  d[4] := SwapEndian(s[4]);
  d[5] := SwapEndian(s[5]);
  d[6] := SwapEndian(s[6]);
  d[7] := SwapEndian(s[7]);
  {$else}
  d[0] := bswap32(s[0]);
  d[1] := bswap32(s[1]);
  d[2] := bswap32(s[2]);
  d[3] := bswap32(s[3]);
  d[4] := bswap32(s[4]);
  d[5] := bswap32(s[5]);
  d[6] := bswap32(s[6]);
  d[7] := bswap32(s[7]);
  {$endif FPC}
end;

procedure bswap160(s, d: PIntegerArray);
begin
  {$ifdef FPC} // use fast platform-specific function
  d[0] := SwapEndian(s[0]);
  d[1] := SwapEndian(s[1]);
  d[2] := SwapEndian(s[2]);
  d[3] := SwapEndian(s[3]);
  d[4] := SwapEndian(s[4]);
  {$else}
  d[0] := bswap32(s[0]);
  d[1] := bswap32(s[1]);
  d[2] := bswap32(s[2]);
  d[3] := bswap32(s[3]);
  d[4] := bswap32(s[4]);
  {$endif FPC}
end;

// computes Output = Left + Right, returning carry. Can modify in place
function _add256(out Output: THash256Rec; const Left, Right: THash256Rec): PtrUInt;
const
  HALFSHIFTADD = SizeOf(pointer) * 4; // 32 or 16
var
  l: THalfUIntArray absolute Left; // branchless operation over half registers
  r: THalfUIntArray absolute Right;
  o: THalfUIntArray absolute Output;
begin
  result := PtrUInt(l[0]) + r[0];
  o[0] := result;
  result := PtrUInt(l[1]) + r[1] + (result shr HALFSHIFTADD);
  o[1] := result;
  result := PtrUInt(l[2]) + r[2] + (result shr HALFSHIFTADD);
  o[2] := result;
  result := PtrUInt(l[3]) + r[3] + (result shr HALFSHIFTADD);
  o[3] := result;
  result := PtrUInt(l[4]) + r[4] + (result shr HALFSHIFTADD);
  o[4] := result;
  result := PtrUInt(l[5]) + r[5] + (result shr HALFSHIFTADD);
  o[5] := result;
  result := PtrUInt(l[6]) + r[6] + (result shr HALFSHIFTADD);
  o[6] := result;
  result := PtrUInt(l[7]) + r[7] + (result shr HALFSHIFTADD);
  o[7] := result;
  {$ifdef CPU32}
  result := PtrUInt(l[8]) + r[8] + (result shr HALFSHIFTADD);
  o[8] := result;
  result := PtrUInt(l[9]) + r[9] + (result shr HALFSHIFTADD);
  o[9] := result;
  result := PtrUInt(l[10]) + r[10] + (result shr HALFSHIFTADD);
  o[10] := result;
  result := PtrUInt(l[11]) + r[11] + (result shr HALFSHIFTADD);
  o[11] := result;
  result := PtrUInt(l[12]) + r[12] + (result shr HALFSHIFTADD);
  o[12] := result;
  result := PtrUInt(l[13]) + r[13] + (result shr HALFSHIFTADD);
  o[13] := result;
  result := PtrUInt(l[14]) + r[14] + (result shr HALFSHIFTADD);
  o[14] := result;
  result := PtrUInt(l[15]) + r[15] + (result shr HALFSHIFTADD);
  o[15] := result;
  {$endif CPU32}
  result := result shr HALFSHIFTADD;
end;

{$ifdef CPU32}

function _inc256(var Value: THash256Rec; const Added: THash256Rec): PtrUInt;
begin
  result := _add256(Value, Value, Added);
end;

{$else}

function _inc256(var Value: THash256Rec; const Added: THash256Rec): PtrUInt;
begin
  result := PtrUInt(Value.c[0]) + Added.c[0];
  Value.c[0] := result;
  result := PtrUInt(Value.c[1]) + Added.c[1] + (result shr 32);
  Value.c[1] := result;
  result := PtrUInt(Value.c[2]) + Added.c[2] + (result shr 32);
  Value.c[2] := result;
  result := PtrUInt(Value.c[3]) + Added.c[3] + (result shr 32);
  Value.c[3] := result;
  result := PtrUInt(Value.c[4]) + Added.c[4] + (result shr 32);
  Value.c[4] := result;
  result := PtrUInt(Value.c[5]) + Added.c[5] + (result shr 32);
  Value.c[5] := result;
  result := PtrUInt(Value.c[6]) + Added.c[6] + (result shr 32);
  Value.c[6] := result;
  result := PtrUInt(Value.c[7]) + Added.c[7] + (result shr 32);
  Value.c[7] := result;
  result := result shr 32;
end;

{$endif CPU32}

// computes Output = Left - Right, returning borrow - can modify in place
function _sub256(out Output: THash256Rec; const Left, Right: THash256Rec): PtrUInt;
const
  HALFSHIFTSUB = SizeOf(pointer) * 8 - 1;  // 63 or 31
var
  l: THalfUIntArray absolute Left; // branchless operation over half registers
  r: THalfUIntArray absolute Right;
  o: THalfUIntArray absolute Output;
begin
  result := PtrUInt(l[0]) - r[0];
  o[0] := result;
  result := PtrUInt(l[1]) - r[1] - (result shr HALFSHIFTSUB);
  o[1] := result;
  result := PtrUInt(l[2]) - r[2] - (result shr HALFSHIFTSUB);
  o[2] := result;
  result := PtrUInt(l[3]) - r[3] - (result shr HALFSHIFTSUB);
  o[3] := result;
  result := PtrUInt(l[4]) - r[4] - (result shr HALFSHIFTSUB);
  o[4] := result;
  result := PtrUInt(l[5]) - r[5] - (result shr HALFSHIFTSUB);
  o[5] := result;
  result := PtrUInt(l[6]) - r[6] - (result shr HALFSHIFTSUB);
  o[6] := result;
  result := PtrUInt(l[7]) - r[7] - (result shr HALFSHIFTSUB);
  o[7] := result;
  {$ifdef CPU32}
  result := PtrUInt(l[8]) - r[8] - (result shr HALFSHIFTSUB);
  o[8] := result;
  result := PtrUInt(l[9]) - r[9] - (result shr HALFSHIFTSUB);
  o[9] := result;
  result := PtrUInt(l[10]) - r[10] - (result shr HALFSHIFTSUB);
  o[10] := result;
  result := PtrUInt(l[11]) - r[11] - (result shr HALFSHIFTSUB);
  o[11] := result;
  result := PtrUInt(l[12]) - r[12] - (result shr HALFSHIFTSUB);
  o[12] := result;
  result := PtrUInt(l[13]) - r[13] - (result shr HALFSHIFTSUB);
  o[13] := result;
  result := PtrUInt(l[14]) - r[14] - (result shr HALFSHIFTSUB);
  o[14] := result;
  result := PtrUInt(l[15]) - r[15] - (result shr HALFSHIFTSUB);
  o[15] := result;
  {$endif CPU32}
  result := result shr HALFSHIFTSUB;
end;

function _dec256(var Value: THash256Rec; const Subs: THash256Rec): PtrUInt;
begin
  result := _sub256(Value, Value, Subs);
end;

procedure _inc64(var Value: THash128Rec; var Added: QWord);
const
  HALFSHIFTADD = SizeOf(pointer) * 4; // 32 or 16
var
  r: THalfUIntArray absolute Added; // branchless operation over half registers
  o: THalfUIntArray absolute Value;
  c: PtrUInt;
begin
  c := PtrUInt(o[0]) + r[0];
  o[0] := c;
  c := PtrUInt(o[1]) + r[1] + (c shr HALFSHIFTADD);
  o[1] := c;
  c := PtrUInt(o[2]) + (c shr HALFSHIFTADD);
  o[2] := c;
  c := PtrUInt(o[3]) + (c shr HALFSHIFTADD);
  o[3] := c;
  {$ifdef CPU32}
  c := PtrUInt(o[4]) + (c shr HALFSHIFTADD);
  o[4] := c;
  c := PtrUInt(o[5]) + (c shr HALFSHIFTADD);
  o[5] := c;
  c := PtrUInt(o[6]) + (c shr HALFSHIFTADD);
  o[6] := c;
  c := PtrUInt(o[7]) + (c shr HALFSHIFTADD);
  o[7] := c;
  {$endif CPU32}
end;

procedure _inc128(var Value: THash256Rec; var Added: THash128Rec);
const
  HALFSHIFTADD = SizeOf(pointer) * 4; // 32 or 16
var
  r: THalfUIntArray absolute Added; // branchless operation over half registers
  o: THalfUIntArray absolute Value;
  c: PtrUInt;
begin
  c := PtrUInt(o[0]) + r[0];
  o[0] := c;
  c := PtrUInt(o[1]) + r[1] + (c shr HALFSHIFTADD);
  o[1] := c;
  c := PtrUInt(o[2]) + r[2] + (c shr HALFSHIFTADD);
  o[2] := c;
  c := PtrUInt(o[3]) + r[3] + (c shr HALFSHIFTADD);
  o[3] := c;
  c := PtrUInt(o[4]) + (c shr HALFSHIFTADD);
  o[4] := c;
  c := PtrUInt(o[5]) + (c shr HALFSHIFTADD);
  o[5] := c;
  c := PtrUInt(o[6]) + (c shr HALFSHIFTADD);
  o[6] := c;
  c := PtrUInt(o[7]) + (c shr HALFSHIFTADD);
  o[7] := c;
  {$ifdef CPU32}
  c := PtrUInt(o[8]) + (c shr HALFSHIFTADD);
  o[8] := c;
  c := PtrUInt(o[9]) + (c shr HALFSHIFTADD);
  o[9] := c;
  c := PtrUInt(o[10]) + (c shr HALFSHIFTADD);
  o[10] := c;
  c := PtrUInt(o[11]) + (c shr HALFSHIFTADD);
  o[11] := c;
  c := PtrUInt(o[12]) + (c shr HALFSHIFTADD);
  o[12] := c;
  c := PtrUInt(o[13]) + (c shr HALFSHIFTADD);
  o[13] := c;
  c := PtrUInt(o[14]) + (c shr HALFSHIFTADD);
  o[14] := c;
  c := PtrUInt(o[15]) + (c shr HALFSHIFTADD);
  o[15] := c;
  {$endif CPU32}
end;

{$ifdef ASMARM64} // mormot.core.base.asmarm.inc publishes _mult128/_mult256

procedure _square256(out Output: THash512Rec; const Left: THash256Rec);
begin
  _mult256(Output, Left, Left); // mormot.core.base.asmarm.inc unrolled asm
end;

{$else}

procedure _mult128({$ifdef FPC}constref{$else}const{$endif} l, r: THash128Rec;
  out product: THash256Rec);
var
  t1, t2: THash128Rec;
begin
  mul64x64(l.L, r.L, t1);  // t1.V := l.L * r.L;
  product.L.L := t1.L;
  mul64x64(l.H, r.L, t2);
  _inc64(t2, t1.H);         // t2.V := l.H * r.L + t1.H;
  mul64x64(l.L, r.H, t1);
  _inc64(t1, t2.L);         // t1.V := l.L * r.H + t2.L;
  mul64x64(l.H, r.H, product.h);
  _inc64(product.H, t2.H);
  _inc64(product.H, t1.H);  // product.H := l.H * r.H + t2.H + t1.H;
  product.L.H := t1.L;      // product.L := t3.V shl 64 or t1.L;
end;

// original 256-bit rolled multiplication as proposed in micro-ecc
procedure _mult256(out Output: THash512Rec; const Left, Right: THash256Rec);
var
  k, n: PtrInt;
  product: THash128Rec;
  carry: cardinal;
  prev, rlo, rhi: UInt64;
  l, r: PUInt64;
begin
  rlo := 0;
  rhi := 0;
  for k := 0 to 6 do
  begin
    carry := 0;
    if k < 4 then
    begin
      n := k + 1;
      l := @Left.Q[0];
      r := @Right.Q[k];
    end
    else
    begin
      n := 7 - k;
      l := @Left.Q[k - 3];
      r := @Right.Q[3];
    end;
    repeat
      mul64x64(l^, r^, product);
      prev := rlo;
      inc(rlo, product.L);
      prev := product.H + PtrUInt(ord(rlo < prev));
      inc(rhi, prev);
      inc(carry, ord(rhi < prev));
      inc(l);
      dec(r);
      dec(n);
    until n = 0;
    PQWordArray(@Output)[k] := rlo;
    rlo := rhi;
    rhi := carry;
  end;
  PQWordArray(@Output)[7] := rlo;
end;

procedure _square256(out Output: THash512Rec; const Left: THash256Rec);
var
  i, j, k, min: PtrInt;
  product: THash128Rec;
  carry, prev, rlo, rhi: UInt64; // force UInt64 comparisons
begin
  rlo := 0;
  rhi := 0;
  min := 0;
  for k := 0 to 2 * 4 - 2 do
  begin
    carry := 0;
    if k >= 4 then
      min := k + (1 - 4);
    for i := min to k do
    begin
      j := k - i;
      if i > j then
        break;
      mul64x64(Left.Q[i], Left.Q[j], product);
      if i < j then
      begin
        inc(carry, product.H shr 63);
        product.H := (product.H shl 1) or (product.L shr 63);
        product.L := product.L shl 1;
      end;
      prev := rlo;
      inc(rlo, product.L);
      inc(rhi, product.H);
      inc(rhi, ord(rlo < prev));
      inc(carry, ord(rhi < product.H));
    end;
    Output.Q[k] := rlo;
    rlo := rhi;
    rhi := carry;
  end;
  Output.Q[4 * 2 - 1] := rlo;
end;

{$endif ASMARM64}
{$endif ASMINTEL}

{$ifdef CPU32}

function _cmp256(const Left, Right: THash256Rec): integer;
var
  l, r: cardinal;
begin
  l := Left.C[7];
  r := Right.C[7];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[6];
  r := Right.C[6];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[5];
  r := Right.C[5];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[4];
  r := Right.C[4];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[3];
  r := Right.C[3];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[2];
  r := Right.C[2];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[1];
  r := Right.C[1];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.C[0];
  r := Right.C[0];
  result := ord(l > r) - ord(l < r);
end;

procedure _rshift1(var V: THash256Rec);
var
  carry, temp: PtrUInt;
begin
  carry := V.C[7] shl 31;
  V.C[7] := V.C[7] shr 1;
  temp := V.C[6];
  V.C[6] := (temp shr 1) or carry;
  carry := temp shl 31;
  temp := V.C[5];
  V.C[5] := (temp shr 1) or carry;
  carry := temp shl 31;
  temp := V.C[4];
  V.C[4] := (temp shr 1) or carry;
  carry := temp shl 31;
  temp := V.C[3];
  V.C[3] := (temp shr 1) or carry;
  carry := temp shl 31;
  temp := V.C[2];
  V.C[2] := (temp shr 1) or carry;
  carry := temp shl 31;
  temp := V.C[1];
  V.C[1] := (temp shr 1) or carry;
  carry := temp shl 31;
  temp := V.C[0];
  V.C[0] := (temp shr 1) or carry;
end;

function _lshift1(var V: THash256Rec): PtrUInt;
var
  temp: PtrUInt;
begin
  result := V.C[0] shr 31;
  V.C[0] := V.C[0] shl 1;
  temp := V.C[1];
  V.C[1] := (temp shl 1) or result;
  result := temp shr 31;
  temp := V.C[2];
  V.C[2] := (temp shl 1) or result;
  result := temp shr 31;
  temp := V.C[3];
  V.C[3] := (temp shl 1) or result;
  result := temp shr 31;
  temp := V.C[4];
  V.C[4] := (temp shl 1) or result;
  result := temp shr 31;
  temp := V.C[5];
  V.C[5] := (temp shl 1) or result;
  result := temp shr 31;
  temp := V.C[6];
  V.C[6] := (temp shl 1) or result;
  result := temp shr 31;
  temp := V.C[7];
  V.C[7] := (temp shl 1) or result;
  result := temp shr 31;
end;

{$else} // CPU64 branch:

{$ifndef ASMX64}   // x64 asm versions in mormot.crypt.core.asmx64.inc
{$ifndef ASMARM64} // aarch64 asm versions in mormot.core.base.asmarm.inc
procedure _rshift1(var V: THash256Rec);
var
  carry, temp: PtrUInt;
begin
  temp := V.Q[3];
  carry := temp shl 63;
  V.Q[3] := temp shr 1;
  temp := V.Q[2];
  V.Q[2] := (temp shr 1) or carry;
  carry := temp shl 63;
  temp := V.Q[1];
  V.Q[1] := (temp shr 1) or carry;
  carry := temp shl 63;
  temp := V.Q[0];
  V.Q[0] := (temp shr 1) or carry;
end;

function _cmp256(const Left, Right: THash256Rec): integer;
var
  l, r: QWord;
begin
  l := Left.Q[3];
  r := Right.Q[3];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.Q[2];
  r := Right.Q[2];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.Q[1];
  r := Right.Q[1];
  result := ord(l > r) - ord(l < r);
  if result <> 0 then
    exit;
  l := Left.Q[0];
  r := Right.Q[0];
  result := ord(l > r) - ord(l < r);
end;
{$endif ASMARM64}
{$endif ASMX64}

function _lshift1(var V: THash256Rec): PtrUInt;
var
  temp: PtrUInt;
begin
  temp := V.Q[0];
  result := temp shr 63;
  V.Q[0] := temp shl 1;
  temp := V.Q[1];
  V.Q[1] := (temp shl 1) or result;
  result := temp shr 63;
  temp := V.Q[2];
  V.Q[2] := (temp shl 1) or result;
  result := temp shr 63;
  temp := V.Q[3];
  V.Q[3] := (temp shl 1) or result;
  result := temp shr 63;
end;

{$endif CPU32}

function _lshift(var Output: THash256Rec; const Input: THash256Rec;
  Shift: integer): QWord;
var
  temp: QWord;
  rev: integer;
begin
  rev := 64 - Shift;
  result := Input.Q[0] shr rev;
  Output.Q[0] := Input.Q[0] shl Shift;
  temp := Input.Q[1];
  Output.Q[1] := (temp shl Shift) or result;
  result := temp shr rev;
  temp := Input.Q[2];
  Output.Q[2] := (temp shl Shift) or result;
  result := temp shr rev;
  temp := Input.Q[3];
  Output.Q[3] := (temp shl Shift) or result;
  result := temp shr rev;
end;

{$ifdef FPC}
function _numbits256(const V: THash256Rec): integer;
begin
  result := BsrQWord(V.Q[3]) + 1; // use fast BSR intrinsic (returns 255 if 0)
  if byte(result) = 0 then        // byte(255 + 1) = 0
  begin
    result := BsrQWord(V.Q[2]) + 1;
    if byte(result) = 0 then
    begin
      result := BsrQWord(V.Q[1]) + 1;
      if byte(result) = 0 then
      begin
        result := BsrQWord(V.Q[0]) + 1;
        if byte(result) = 0 then
          result := 0;
      end
      else
        inc(result, 64);
    end
    else
      inc(result, 2 * 64);
  end
  else
    inc(result, 3 * 64);
end;
{$else}
function _numbits256(const V: THash256Rec): integer;
var
  digit: QWord;
begin
  digit := V.Q[3];
  if digit = 0 then
  begin
    if V.Q[2] <> 0 then
      result := 2
    else if V.Q[1] <> 0 then
      result := 1
    else
    begin
      result := 0;
      if V.Q[0] = 0 then
        exit;
    end;
    digit := V.Q[result];
    result := result shl 6;
  end
  else
    result := 3 shl 6;
  repeat
    inc(result);
    digit := digit shr 1;
  until digit = 0;
end;
{$endif FPC}

procedure _bswap256(dest, source: PQWordArray);
begin
  // warning: our code requires dest <> source
  dest[0] := bswap64(source[3]);
  dest[1] := bswap64(source[2]);
  dest[2] := bswap64(source[1]);
  dest[3] := bswap64(source[0]);
end;


{ ********************* AES Encoding/Decoding }

procedure ComputeAesStaticTables;
var
  i, x, y: byte;
  j: PtrInt;
  pow, log: TByteToByte;
  c: cardinal;
begin
  // 744 bytes of x86_64 code for delayed computation of 4.5 KB tables
  x := 1;
  for i := 0 to 255 do
  begin
    pow[i] := x;
    log[x] := i;
    if x and $80 <> 0 then
      x := x xor (x shl 1) xor $1B
    else
      x := x xor (x shl 1);
  end;
  SBox[0] := $63;
  InvSBox[$63] := 0;
  for j := 1 to 255 do
  begin
    x := pow[255 - log[j]];
    y := (x shl 1) + (x shr 7);
    x := x xor y;
    y := (y shl 1) + (y shr 7);
    x := x xor y;
    y := (y shl 1) + (y shr 7);
    x := x xor y;
    y := (y shl 1) + (y shr 7);
    x := x xor y xor $63;
    SBox[j] := x;
    InvSBox[x] := j;
  end;
  for j := 0 to 255 do
  begin
    x := SBox[j];
    y := x shl 1;
    if x and $80 <> 0 then
      y := y xor $1B;
    c := y + x shl 8 + x shl 16 + (y xor x) shl 24;
    Te0[j] := c;
    c := c shl 8 + c shr 24;
    Te1[j] := c;
    c := c shl 8 + c shr 24;
    Te2[j] := c;
    Te3[j] := c shl 8 + c shr 24;
    x := InvSBox[j];
    if x = 0 then
      continue;
    c := log[x]; // Td0[c] = Si[c].[0e,09,0d,0b] -> e.g. log[$0e]=223 below
    c := pow[(c + 223) mod 255] + pow[(c + 199) mod 255] shl 8 +
         pow[(c + 238) mod 255] shl 16 + pow[(c + 104) mod 255] shl 24;
    Td0[j] := c;
    c := c shl 8 + c shr 24;
    Td1[j] := c;
    c := c shl 8 + c shr 24;
    Td2[j] := c;
    c := c shl 8 + c shr 24;
    Td3[j] := c;
  end;
end; // last computed item is Td3[255] = $d04257b8

function ValidAesKeyBits(bits: cardinal): boolean;
begin
  result := (bits = 128) or (bits = 192) or (bits = 256);
end;

{$ifndef ASMINTELNOTPIC}
procedure aesencryptpas(const ctxt: TAes; bi, bo: PBlock128);
{ AES_PASCAL version (c) Wolfgang Ehrhardt under zlib license:
 Permission is granted to anyone to use this software for any purpose,
 including commercial applications, and to alter it and redistribute it
 freely, subject to the following restrictions:
 1. The origin of this software must not be misrepresented; you must not
    claim that you wrote the original software. If you use this software in
    a product, an acknowledgment in the product documentation would be
    appreciated but is not required.
 2. Altered source versions must be plainly marked as such, and must not be
    misrepresented as being the original software.
 3. This notice may not be removed or altered from any source distribution.
 -> code has been refactored and tuned by AB especially for FPC non-Intel/AMD }
var
  t: PCardinalArray;       // faster on a PIC/RISC systems
  sb: PByteArray;
  s0, s1, s2, s3: PtrUInt; // TAesBlock s# as separate variables
  t0, t1, t2: cardinal;    // TAesBlock t# as separate variables
  pk: PBlock128;
  i: integer;
begin
  pk := @ctxt.RK;
  s0 := bi[0] xor pk[0];
  s1 := bi[1] xor pk[1];
  s2 := bi[2] xor pk[2];
  s3 := bi[3] xor pk[3];
  inc(pk);
  t := @Te0;
  for i := 1 to ctxt.rounds - 1 do
  begin
    t0 := t[s0 and $ff] xor t[$100 + s1 shr 8 and $ff] xor
          t[$200 + s2 shr 16 and $ff] xor t[$300 + s3 shr 24];
    t1 := t[s1 and $ff] xor t[$100 + s2 shr 8 and $ff] xor
          t[$200 + s3 shr 16 and $ff] xor t[$300 + s0 shr 24];
    t2 := t[s2 and $ff] xor t[$100 + s3 shr 8 and $ff] xor
          t[$200 + s0 shr 16 and $ff] xor t[$300 + s1 shr 24];
    s3 := t[s3 and $ff] xor t[$100 + s0 shr 8 and $ff] xor
          t[$200 + s1 shr 16 and $ff] xor t[$300 + s2 shr 24] xor pk[3];
    s0 := t0 xor pk[0];
    s1 := t1 xor pk[1];
    s2 := t2 xor pk[2];
    inc(pk);
  end;
  sb := @SBox;
  bo[0] := ((sb[s0 and $ff]) xor (sb[s1 shr 8 and $ff]) shl 8 xor
     (sb[s2 shr 16 and $ff]) shl 16 xor (sb[s3 shr 24]) shl 24) xor pk[0];
  bo[1] := ((sb[s1 and $ff]) xor (sb[s2 shr 8 and $ff]) shl 8 xor
     (sb[s3 shr 16 and $ff]) shl 16 xor (sb[s0 shr 24]) shl 24) xor pk[1];
  bo[2] := ((sb[s2 and $ff]) xor (sb[s3 shr 8 and $ff]) shl 8 xor
     (sb[s0 shr 16 and $ff]) shl 16 xor (sb[s1 shr 24]) shl 24) xor pk[2];
  bo[3] := ((sb[s3 and $ff]) xor (sb[s0 shr 8 and $ff]) shl 8 xor
     (sb[s1 shr 16 and $ff]) shl 16 xor (sb[s2 shr 24]) shl 24) xor pk[3];
end;
{$endif ASMINTELNOTPIC}

{$ifndef ASMX86NOTPIC} // fallback for the PIC-incompatible i386 asm

procedure aesdecryptpas(const ctxt: TAes; bi, bo: PBlock128);
var
  s0, s1, s2, s3: PtrUInt; // TAesBlock s# as separate variables
  t0, t1, t2: cardinal;    // TAesBlock t# as separate variables
  i: integer;
  pk: PBlock128;
  tab: PCardinalArray; // faster on a PIC/RISC system - Td# = tab[#*$100]
  ib: PByteArray;
begin
  tab := @Td0;
  // Setup key pointer
  pk := @ctxt.RK[ctxt.Rounds];
  // Initialize with input block
  s0 := bi[0] xor pk[0];
  s1 := bi[1] xor pk[1];
  s2 := bi[2] xor pk[2];
  s3 := bi[3] xor pk[3];
  dec(pk);
  for i := 1 to ctxt.Rounds - 1 do
  begin
    t0 := tab[s0 and $ff] xor
          tab[$100 + s3 shr 8 and $ff] xor
          tab[$200 + s2 shr 16 and $ff] xor
          tab[$300 + s1 shr 24];
    t1 := tab[s1 and $ff] xor
          tab[$100 + s0 shr 8 and $ff] xor
          tab[$200 + s3 shr 16 and $ff] xor
          tab[$300 + s2 shr 24];
    t2 := tab[s2 and $ff] xor
          tab[$100 + s1 shr 8 and $ff] xor
          tab[$200 + s0 shr 16 and $ff] xor
          tab[$300 + s3 shr 24];
    s3 := tab[s3 and $ff] xor
          tab[$100 + s2 shr 8 and $ff] xor
          tab[$200 + s1 shr 16 and $ff] xor
          tab[$300 + s0 shr 24] xor pk[3];
    s0 := t0 xor pk[0];
    s1 := t1 xor pk[1];
    s2 := t2 xor pk[2];
    dec(pk);
  end;
  ib := @InvSBox;
  bo[0] := ((ib[s0 and $ff]) xor
            (ib[s3 shr 8 and $ff]) shl 8 xor
            (ib[s2 shr 16 and $ff]) shl 16 xor
            (ib[s1 shr 24]) shl 24) xor
            pk[0];
  bo[1] := ((ib[s1 and $ff]) xor
            (ib[s0 shr 8 and $ff]) shl 8 xor
            (ib[s3 shr 16 and $ff]) shl 16 xor
            (ib[s2 shr 24]) shl 24) xor
            pk[1];
  bo[2] := ((ib[s2 and $ff]) xor
            (ib[s1 shr 8 and $ff]) shl 8 xor
            (ib[s0 shr 16 and $ff]) shl 16 xor
            (ib[s3 shr 24]) shl 24) xor
            pk[2];
  bo[3] := ((ib[s3 and $ff]) xor
            (ib[s2 shr 8 and $ff]) shl 8 xor
            (ib[s1 shr 16 and $ff]) shl 16 xor
            (ib[s0 shr 24]) shl 24) xor
            pk[3];
end;

{$endif ASMX86NOTPIC}

const
  // used by AES
  RCon: array[0..9] of cardinal = (
    $01, $02, $04, $08, $10, $20, $40, $80, $1b, $36);

procedure ShiftAes(KeySize: cardinal; pk: PCardinalArray);
var
  i: PtrUInt;
  sb, x: PByteArray; // faster on PIC
begin
  sb := @SBox;
  case KeySize of
    128:
      for i := 0 to 9 do
      begin
        x := @pk^[3];
        // SubWord(RotWord(x)) if "word" count mod 4 = 0
        pk^[4] := ((sb[x[0]]) shl 24) xor
                  ((sb[x[1]])) xor
                  ((sb[x[2]]) shl 8) xor
                  ((sb[x[3]]) shl 16) xor
                  pk^[0] xor
                  RCon[i];
        pk^[5] := pk^[1] xor pk^[4];
        pk^[6] := pk^[2] xor pk^[5];
        pk^[7] := pk^[3] xor pk^[6];
        pk := @pk[4];
      end;
    192:
      for i := 0 to 7 do
      begin
        x := @pk^[5];
        // SubWord(RotWord(x)) if "word" count mod 6 = 0
        pk^[6] := ((sb[x[0]]) shl 24) xor
                  ((sb[x[1]])) xor
                  ((sb[x[2]]) shl 8) xor
                  ((sb[x[3]]) shl 16) xor
                  pk^[0] xor
                  RCon[i];
        pk^[7] := pk^[1] xor pk^[6];
        pk^[8] := pk^[2] xor pk^[7];
        pk^[9] := pk^[3] xor pk^[8];
        if i = 7 then
          break;
        pk^[10] := pk^[4] xor pk^[9];
        pk^[11] := pk^[5] xor pk^[10];
        pk := @pk[6];
      end;
  else // 256
    for i := 0 to 6 do
    begin
      x := @pk^[7];
      // SubWord(RotWord(x)) if "word" count mod 8 = 0
      pk^[8] := ((sb[x[0]]) shl 24) xor
                ((sb[x[1]])) xor
                ((sb[x[2]]) shl 8) xor
                ((sb[x[3]]) shl 16) xor
                pk^[0] xor
                RCon[i];
      pk^[9]  := pk^[1] xor pk^[8];
      pk^[10] := pk^[2] xor pk^[9];
      pk^[11] := pk^[3] xor pk^[10];
      if i = 6 then
        break;
      x := @pk^[11];
      // SubWord(x) if "word" count mod 8 = 4
      pk^[12] := ((sb[x[0]])) xor
                 ((sb[x[1]]) shl 8) xor
                 ((sb[x[2]]) shl 16) xor
                 ((sb[x[3]]) shl 24) xor
                 pk^[4];
      pk^[13] := pk^[5] xor pk^[12];
      pk^[14] := pk^[6] xor pk^[13];
      pk^[15] := pk^[7] xor pk^[14];
      pk := @pk[8];
    end;
  end;
end;

// compute AES decryption key from encryption key
procedure MakeDecrKeyAes(rounds: integer; k: PByteArray);
var
  tab: PCardinalArray; // faster on a PIC system - Td# = tab[#*$100]
  sb: PByteArray;
begin
  tab := @Td0;
  sb := @SBox;
  dec(rounds);
  repeat
    k := @k[16];
    PCardinal(@k[0])^  := tab[sb[k[0]]] xor
                          tab[sb[k[1]] + $100] xor
                          tab[sb[k[2]] + $200] xor
                          tab[sb[k[3]] + $300];
    PCardinal(@k[4])^  := tab[sb[k[4]]] xor
                          tab[sb[k[5]] + $100] xor
                          tab[sb[k[6]] + $200] xor
                          tab[sb[k[7]] + $300];
    PCardinal(@k[8])^  := tab[sb[k[8]]] xor
                          tab[sb[k[9]]  + $100] xor
                          tab[sb[k[10]] + $200] xor
                          tab[sb[k[11]] + $300];
    PCardinal(@k[12])^ := tab[sb[k[12]]] xor
                          tab[sb[k[13]] + $100] xor
                          tab[sb[k[14]] + $200] xor
                          tab[sb[k[15]] + $300];
    dec(rounds);
  until rounds = 0;
end;


{ TAes }

{$ifdef USEARMCRYPTO}

var
  AesArmAvailable,
  PmullArmAvailable: boolean;
{$ifdef USEARMSHA}
  ShaArmAvailable: boolean;
{$endif USEARMSHA}

{$ifdef CPUAARCH64}

// armv8.o is already linked by mormot.core.os on FPC
// - keep the Pascal callback ABI: FPC only adds the Mach-O C prefix for cdecl
procedure aesencryptarm128(const Ctxt, Source, Dest);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesencryptarm128'{$endif}
    {$ifdef FPCDARWIN}name '_aesencryptarm128'{$endif};
procedure aesencryptarm192(const Ctxt, Source, Dest);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesencryptarm192'{$endif}
    {$ifdef FPCDARWIN}name '_aesencryptarm192'{$endif};
procedure aesencryptarm256(const Ctxt, Source, Dest);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesencryptarm256'{$endif}
    {$ifdef FPCDARWIN}name '_aesencryptarm256'{$endif};
procedure aesdecryptarm128(const Ctxt, Source, Dest);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesdecryptarm128'{$endif}
    {$ifdef FPCDARWIN}name '_aesdecryptarm128'{$endif};
procedure aesdecryptarm192(const Ctxt, Source, Dest);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesdecryptarm192'{$endif}
    {$ifdef FPCDARWIN}name '_aesdecryptarm192'{$endif};
procedure aesdecryptarm256(const Ctxt, Source, Dest);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesdecryptarm256'{$endif}
    {$ifdef FPCDARWIN}name '_aesdecryptarm256'{$endif};
procedure aesctrarm32(src, dst: pointer; blocks: PtrUInt;
  keys, iv: pointer; rounds: cardinal); cdecl;
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesctrarm32'{$endif};
procedure gf_mul_h_arm(a, b: pointer);
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'gf_mul_h_arm'{$endif}
    {$ifdef FPCDARWIN}name '_gf_mul_h_arm'{$endif};
procedure ghasharm_init(powers, h: pointer); cdecl;
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'ghasharm_init'{$endif};
procedure ghasharm4(ghv, src: pointer; blocks: PtrUInt; powers: pointer); cdecl;
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'ghasharm4'{$endif};
procedure aesgcmarm4(src, dst: pointer; groups: PtrUInt; keys, iv: pointer;
  rounds: cardinal; ghv, powers: pointer; encrypt: cardinal); cdecl;
  external {$ifdef WINARMDELPHI}'libarmv8.a' name 'aesgcmarm4'{$endif};

{$ifdef USEARMSHA}
{$L ..\..\static\aarch64-linux\sha256armv8.o}
procedure sha256_block_data_order(ctx, bi: pointer; count: PtrInt); external;
{$endif USEARMSHA}

{$endif CPUAARCH64}

{$endif USEARMCRYPTO}

procedure TAes.InitOnStack;
begin
  Flags := [];
end;

procedure TAes.Encrypt(var B: TAesBlock);
begin
  DoBlock(self, B, B);
end;

procedure TAes.Encrypt(const BI: TAesBlock; var BO: TAesBlock);
begin
  DoBlock(self, BI, BO);
end;

function TAes.EncryptInit(const Key; KeySize: cardinal): boolean;
var
  Nk: integer;
begin
  result := false;
  Flags := []; // = InitOnStack
  if not ValidAesKeyBits(KeySize) then
    exit;
  include(Flags, aesInitialized);
  Nk := KeySize div 32;
  MoveFast(Key, RK, 4 * Nk);
  {$ifdef ASMINTELNOTPIC}
  DoBlock := @AesEncryptAsm;
  {$ifdef USEAESNI}
  if cfAESNI in CpuFeatures then
  begin
    include(Flags, aesNi); // for AESENC/AESDEC opcodes
    case KeySize of
      128:
        DoBlock := @AesNiEncrypt128;
      192:
        DoBlock := @AesNiEncrypt192;
      256:
        DoBlock := @AesNiEncrypt256;
    end;
    if (cfSSE41 in CpuFeatures) and
       not (daAesNiSse41 in DisabledAsm) then
      include(Flags, aesNiSse41); // for PSHUF and PINSR opcodes
    {$ifdef USEAESNI32}
    case KeySize of
      128:
        AesNi32 := @AesNiEncryptXmm7_128;
      192:
        AesNi32 := @AesNiEncryptXmm7_192;
      256:
        AesNi32 := @AesNiEncryptXmm7_256;
    end;
    {$endif USEAESNI32}
  end;
  {$endif USEAESNI}
  {$else}
  DoBlock := @aesencryptpas;
  {$ifdef USEARMCRYPTO}
  if AesArmAvailable then
    case KeySize of
      128:
        DoBlock := @aesencryptarm128;
      192:
        DoBlock := @aesencryptarm192;
      256:
        DoBlock := @aesencryptarm256;
    end;
  {$endif USEARMCRYPTO}
  {$endif ASMINTELNOTPIC}
  Rounds := 6 + Nk;
  KeyBits := KeySize;
  // Calculate encryption round keys
  {$ifdef USEAESNI}
  // 192 is more complex and seldom used -> skip to pascal
  if (KeySize <> 192) and
     (aesNi in Flags) then
    ShiftAesNi(KeySize, @RK)
  else
  begin
    if Td3[255] <> $d04257b8 then // last filled item for thread-safe late init
      ComputeAesStaticTables;
    ShiftAes(KeySize, pointer(@RK));
  end;
  {$else}
  ShiftAes(KeySize, pointer(@RK)); // for ARM or
  {$endif USEAESNI}
  result := true;
end;

procedure TAes.EncryptInitRandom(Bits: integer);
var
  rnd: THash256;
begin // note: we can't use Random128() here to avoid endless recursion
  if Bits = 0 then
    Bits := 128 shl ord(HasHWAes);      // AES-128 or AES-256 with HW AES opcodes
  if MainAesPrng <> nil then
    MainAesPrng.FillRandom(rnd)         // favor our CSPRNG if available
  else
    FillSystemRandom(@rnd, Bits shr 3, false); // seed from OS as fallback
  EncryptInit(rnd, Bits);               // transient AES-128/256 secret
  FillZero(iv.b);  // as per NIST SP 800-90A
  FillZero(rnd);                        // anti-forensic
end;

function TAes.DecryptInitFrom(const Encryption: TAes; const Key;
  KeySize: cardinal): boolean;
begin
  if not (aesInitialized in Flags) then
    // e.g. called from DecryptInit()
    EncryptInit(Key, KeySize)
  else if @Encryption <> @self then
    // direct binary copy from initialized encryption instance, including flags
    MoveFast(Encryption, self, SizeOf(self));
  result := aesInitialized in Flags;
  if not result then
    exit; // e.g. invalid KeySize
  {$ifdef ASMX86NOTPIC} // PIC-incompatible i386 asm
  DoBlock := @aesdecrypt386;
  {$else}
  DoBlock := @aesdecryptpas;
  {$ifdef USEARMCRYPTO}
  if AesArmAvailable then
    case KeySize of
      128:
        DoBlock := @aesdecryptarm128;
      192:
        DoBlock := @aesdecryptarm192;
      256:
        DoBlock := @aesdecryptarm256;
    end;
  {$endif USEARMCRYPTO}
  {$endif ASMX86NOTPIC}
  {$ifdef USEAESNI}
  if aesNi in Flags then
  begin
    MakeDecrKeyAesNi(Rounds, @RK);
    case KeySize of
      128:
        DoBlock := @AesNiDecrypt128;
      192:
        DoBlock := @AesNiDecrypt192;
      256:
        DoBlock := @AesNiDecrypt256;
    end;
  end
  else
  {$endif USEAESNI}
    MakeDecrKeyAes(Rounds, @RK);
end;

function TAes.DecryptInit(const Key; KeySize: cardinal): boolean;
begin
  result := DecryptInitFrom(self, Key, KeySize);
end;

procedure TAes.Decrypt(var B: TAesBlock);
begin
  DoBlock(self, B, B);
end;

procedure TAes.Decrypt(const BI: TAesBlock; var BO: TAesBlock);
begin
  DoBlock(self, BI, BO);
end;

procedure TAes.DoBlocks(pIn, pOut: PAesBlock; out oIn, oOut: PAesBLock;
  Count: integer; doEncrypt: boolean);
{$ifdef ASMAESNI}
var
  p: TAesNiBlocks4Params;
  n: integer;
{$endif ASMAESNI}
begin
  {$ifdef ASMAESNI}
  if (Count >= 4) and
     (aesNi in Flags) then
  begin
    n := Count and not 3; // number of complete 4-block groups
    p.ctxt := @self;
    p.src := pIn;
    p.dst := pOut;
    p.groups := n shr 2;
    if doEncrypt then
      AesNiEncryptBlocks4(p)
    else
      AesNiDecryptBlocks4(p);
    inc(pIn, n);
    inc(pOut, n);
    dec(Count, n); // 0..3 blocks left for the ordinary per-block path
  end;
  {$endif ASMAESNI}
  if Count > 0 then
    repeat
      DoBlock(self, pIn^, pOut^);
      inc(pIn);
      inc(pOut);
      dec(Count);
    until Count = 0;
  oIn := pIn;
  oOut := pOut;
end;

function TAes.DoInit(const Key; KeySize: cardinal; doEncrypt: boolean): boolean;
begin
  if doEncrypt then
    result := EncryptInit(Key, KeySize)
  else
    result := DecryptInit(Key, KeySize);
end;

procedure TAes.DoBlocks(pIn, pOut: PAesBlock; Count: integer; doEncrypt: boolean);
begin
  DoBlocks(pIn, pOut, pIn, pOut, Count, doEncrypt);
end;

procedure TAes.DoBlocksOfb(piv: PAesBlock; src, dst: pointer;
  blockcount: PtrUInt);
var
  cv: TAesBlock;
begin
  {$ifdef USEAESNI64}
  if aesNi in Flags then
    case integer(KeyBits) of
      128:
        begin
          AesNiEncryptOfb128(piv, @self, src, dst, blockcount);
          exit;
        end;
      256:
        begin
          AesNiEncryptOfb256(piv, @self, src, dst, blockcount);
          exit;
        end;
    end;
  {$endif USEAESNI64}
  cv := piv^;
  if blockcount > 0 then
    repeat
      DoBlock(self, cv, cv); // cv=AES(cv)
      XorBlock16(src, dst, pointer(@cv));
      inc(PAesBlock(src));
      inc(PAesBlock(dst));
      dec(blockcount);
    until blockcount = 0;
  piv^ := cv;
end;

procedure CtrNistCarryBigEndian(var iv: TAesBlock);
  {$ifdef HASINLINE} inline; {$endif}
var
  offs: PtrInt;
begin
  offs := 14;
  repeat
    inc(iv[offs]);
    if (iv[offs] <> 0) or
       (offs = 0) then
      break;
    dec(offs);
  until false;
end;

procedure DoBlocksCtrPas(iv: PAesBlock; src, dst: pointer;
  blockcount: PtrUInt; const ctxt: TAes);
var
  tmp: TAesBlock;
begin // sub-procedure for better code generation
  if blockcount > 0 then
    repeat
      ctxt.DoBlock(ctxt, iv^, tmp); // tmp=AES(iv)
      inc(iv^[15]);                 // inc(iv)
      if iv^[15] = 0 then
        CtrNistCarryBigEndian(iv^); // manual big-endian increment
      XorBlock16(src, dst, @tmp);   // dst := src xor buf
      inc(PAesBlock(src));
      inc(PAesBlock(dst));
      dec(blockcount);
    until blockcount = 0;
  FillZero(tmp);
end;

{$ifdef USEAESCTRHW}
// AES-NI + SSE 4.1 (4x/8x) or ARMv8 AES (4x) interleaved CTR

function AesCtrAccelerated(ctxt: PAes): boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin
  {$ifdef USEAESNICTR}
  result := aesNiSse41 in ctxt^.Flags;
  {$else}
  result := AesArmAvailable and
            not (daAesCtrArm in DisabledAsm);
  {$endif USEAESNICTR}
end;

// starting IV is the first block; caller manages the 32-bit counter afterwards:
// the i386 asm may modify IV and ctxt^.buf
procedure AesEncryptCtr32(src, dst: pointer; blocks: PtrUInt;
  ctxt: PAes; iv: PHash128Rec);
  {$ifdef HASINLINE} inline; {$endif}
begin
  {$ifdef USEAESNICTR}
  AesNiEncryptCtrNist32(src, dst, blocks, ctxt, iv);
  {$else}
  aesctrarm32(src, dst, blocks, @ctxt^.RK, iv, ctxt^.Rounds);
  {$endif USEAESNICTR}
end;

procedure CtrNistCarry12(ctr: PAesBlock); // not worth inlining
var
  n: PtrUInt;
  carry: cardinal;
begin
  n := 12;
  carry := 1;
  repeat
    dec(n);
    inc(carry, ctr[n]);
    ctr[n] := byte(carry);
    carry := carry shr 8;
  until (carry = 0) or
        (n = 0);
end;

// NIST CTR propagates carry into the upper 96 bits, unlike GCM inc32()
procedure AesEncryptCtrNist(src, dest: PByte; blockcount: PtrUInt;
  ctxt: PAes; iv: PHash128Rec);
var
  ctr, blocks: cardinal;
begin
  if blockcount = 0 then
    exit;
  ctr := bswap32(iv.c3);
  repeat
    // keep each call within the original AES-NI cardinal byte-count limit
    blocks := MinPtrUInt(blockcount, high(cardinal) shr AES_SHIFT);
    inc(ctr, blocks);
    if ctr < blocks then
    begin
      // 32-bit counter overflow -> will loop until all processed
      dec(blocks, ctr);
      ctr := 0;
    end;
    AesEncryptCtr32(src, dest, blocks, ctxt, iv);
    iv.c3 := bswap32(ctr);
    if ctr = 0 then
      CtrNistCarry12(@iv.b);
    dec(blockcount, blocks);
    blocks := blocks shl AES_SHIFT;
    inc(src, blocks);
    inc(dest, blocks);
  until blockcount = 0;
end;

{$endif USEAESCTRHW}

procedure TAes.DoBlocksCtr(piv: PAesBlock; src, dst: pointer;
  blockcount: PtrUInt);
begin
  {$ifdef USEAESCTRHW}
  if AesCtrAccelerated(@self) then
    AesEncryptCtrNist(src, dst, blockcount, @self, pointer(piv))
  else
  {$endif USEAESCTRHW}
    DoBlocksCtrPas(piv, src, dst, blockcount, self);
end;

function TAes.Initialized: boolean;
begin
  result := aesInitialized in Flags;
end;

procedure TAes.Done;
begin
  FillcharFast(self, SizeOf(self), 0); // always erase key in memory after use
end;

function AesTables: pointer;
begin
  {$ifdef USEAESNI}
  if Td3[255] <> $d04257b8 then // last filled item for thread-safe delayed init
    ComputeAesStaticTables;
  {$endif USEAESNI}
  result := @TD0;
end;

function AesNiHashAntiFuzzTable: pointer;
begin
  {$ifdef USEAESNIHASH}
  result := AesNiHashKey;
  {$else}
  result := nil;
  {$endif USEAESNIHASH}
end;

function AesTablesTest: boolean;
var
  tab: PCardinalArray;
begin
  tab := AesTables; // when accessed from test.core.crypt or mormot.crypt.other
  result := // ensure that we have $2000 bytes of contiguous XOR tables ;)
            (PtrUInt(@TD0) + $400 = PtrUInt(@TD1)) and
            (PtrUInt(@TD0) + $800 = PtrUInt(@TD2)) and
            (PtrUInt(@TD0) + $C00 = PtrUInt(@TD3)) and
            (PtrUInt(@TD0) + $1000 = PtrUInt(@TE0)) and
            (PtrUInt(@TD0) + $1400 = PtrUInt(@TE1)) and
            (PtrUInt(@TD0) + $1800 = PtrUInt(@TE2)) and
            (PtrUInt(@TD0) + $1C00 = PtrUInt(@TE3)) and
            (@tab[$000] = @TD0) and
            (@tab[$100] = @TD1) and
            (@tab[$200] = @TD2) and
            (@tab[$300] = @TD3) and
            (@tab[$400] = @TE0) and
            (@tab[$500] = @TE1) and
            (@tab[$600] = @TE2) and
            (@tab[$700] = @TE3) and
            // validate the AES constants as generated by ComputeAesStaticTables
            (SBox[255] = $16) and
            (InvSBox[0] = $52) and
            (InvSBox[255] = $7d) and
            (Te0[0] = $a56363c6) and
            (Te0[255] = $3a16162c) and
            (Te1[0] = $6363c6a5) and
            (Te1[255] = $16162c3a) and
            (Te3[0] = $c6a56363) and
            (Te3[255] = $2c3a1616) and
            (Td0[0] = $50a7f451) and
            (Td0[99] = 0) and
            (Td0[255] = $4257b8d0) and
            (Td3[0] = $5150a7f4) and
            (Td3[255] = $d04257b8);
end;


{ AES-GCM Support }

const
  // 512 bytes lookup table as used by mul_x/gf_mul/gf_mul_h pascal code
  gft_le: TByteToWord = (
     $0000, $c201, $8403, $4602, $0807, $ca06, $8c04, $4e05,
     $100e, $d20f, $940d, $560c, $1809, $da08, $9c0a, $5e0b,
     $201c, $e21d, $a41f, $661e, $281b, $ea1a, $ac18, $6e19,
     $3012, $f213, $b411, $7610, $3815, $fa14, $bc16, $7e17,
     $4038, $8239, $c43b, $063a, $483f, $8a3e, $cc3c, $0e3d,
     $5036, $9237, $d435, $1634, $5831, $9a30, $dc32, $1e33,
     $6024, $a225, $e427, $2626, $6823, $aa22, $ec20, $2e21,
     $702a, $b22b, $f429, $3628, $782d, $ba2c, $fc2e, $3e2f,
     $8070, $4271, $0473, $c672, $8877, $4a76, $0c74, $ce75,
     $907e, $527f, $147d, $d67c, $9879, $5a78, $1c7a, $de7b,
     $a06c, $626d, $246f, $e66e, $a86b, $6a6a, $2c68, $ee69,
     $b062, $7263, $3461, $f660, $b865, $7a64, $3c66, $fe67,
     $c048, $0249, $444b, $864a, $c84f, $0a4e, $4c4c, $8e4d,
     $d046, $1247, $5445, $9644, $d841, $1a40, $5c42, $9e43,
     $e054, $2255, $6457, $a656, $e853, $2a52, $6c50, $ae51,
     $f05a, $325b, $7459, $b658, $f85d, $3a5c, $7c5e, $be5f,
     $00e1, $c2e0, $84e2, $46e3, $08e6, $cae7, $8ce5, $4ee4,
     $10ef, $d2ee, $94ec, $56ed, $18e8, $dae9, $9ceb, $5eea,
     $20fd, $e2fc, $a4fe, $66ff, $28fa, $eafb, $acf9, $6ef8,
     $30f3, $f2f2, $b4f0, $76f1, $38f4, $faf5, $bcf7, $7ef6,
     $40d9, $82d8, $c4da, $06db, $48de, $8adf, $ccdd, $0edc,
     $50d7, $92d6, $d4d4, $16d5, $58d0, $9ad1, $dcd3, $1ed2,
     $60c5, $a2c4, $e4c6, $26c7, $68c2, $aac3, $ecc1, $2ec0,
     $70cb, $b2ca, $f4c8, $36c9, $78cc, $bacd, $fccf, $3ece,
     $8091, $4290, $0492, $c693, $8896, $4a97, $0c95, $ce94,
     $909f, $529e, $149c, $d69d, $9898, $5a99, $1c9b, $de9a,
     $a08d, $628c, $248e, $e68f, $a88a, $6a8b, $2c89, $ee88,
     $b083, $7282, $3480, $f681, $b884, $7a85, $3c87, $fe86,
     $c0a9, $02a8, $44aa, $86ab, $c8ae, $0aaf, $4cad, $8eac,
     $d0a7, $12a6, $54a4, $96a5, $d8a0, $1aa1, $5ca3, $9ea2,
     $e0b5, $22b4, $64b6, $a6b7, $e8b2, $2ab3, $6cb1, $aeb0,
     $f0bb, $32ba, $74b8, $b6b9, $f8bc, $3abd, $7cbf, $bebe);

procedure mul_x(var a: THash128Rec; const b: THash128Rec);
// {$ifdef HASINLINE}inline;{$endif} // inlining has no benefit here
var
  t: cardinal;
  y: TBlock128 absolute b;
const
  MASK_80 = cardinal($80808080);
  MASK_7F = cardinal($7f7f7f7f);
begin
  t := gft_le[(y[3] shr 17) and MASK_80];
  a.c3 := ((y[3] shr 1) and MASK_7F) or
          (((y[3] shl 15) or (y[2] shr 17)) and MASK_80);
  a.c2 := ((y[2] shr 1) and MASK_7F) or
          (((y[2] shl 15) or (y[1] shr 17)) and MASK_80);
  a.c1 := ((y[1] shr 1) and MASK_7F) or
          (((y[1] shl 15) or (y[0] shr 17)) and MASK_80);
  a.c0 := (((y[0] shr 1) and MASK_7F) or
          ((y[0] shl 15) and MASK_80)) xor t;
end;

procedure gf_mul_pas(var a: TAesBlock; const b: TAesBlock);
var
  p: array[0 .. 7] of THash128Rec;
  x: THash128Rec;
  t: cardinal;
  i: PtrInt;
  j: integer;
  c: byte;
begin
  p[0].b := b;
  for i := 1 to 7 do
    mul_x(p[i], p[i - 1]);
  FillZero(x.b);
  for i := 0 to 15 do
  begin
    c := a[15 - i];
    if i > 0 then
    begin
      // inlined mul_x8()
      t := gft_le[x.c3 shr 24];
      x.c3 := (x.c3 shl 8) or
              (x.c2 shr 24);
      x.c2 := (x.c2 shl 8) or
              (x.c1 shr 24);
      x.c1 := (x.c1 shl 8) or
              (x.c0 shr 24);
      x.c0 := (x.c0 shl 8) xor t;
    end;
    for j := 0 to 7 do
      if c and ($80 shr j) <> 0 then
      begin
        x.c3 := x.c3 xor p[j].c3;
        x.c2 := x.c2 xor p[j].c2;
        x.c1 := x.c1 xor p[j].c1;
        x.c0 := x.c0 xor p[j].c0;
      end;
  end;
  a := x.b;
end;

procedure gf_mul(var a: TAesBlock; const b: TAesBlock);
  {$ifdef HASINLINE} inline; {$endif}
begin
  {$ifdef USECLMUL}
  if cfCLMUL in CpuFeatures then
    gf_mul_pclmulqdq(@a, @b)
  else
  {$endif USECLMUL}
  {$ifdef USEARMCRYPTO}
  if PmullArmAvailable then
    gf_mul_h_arm(@a, @b)
  else
  {$endif USEARMCRYPTO}
    gf_mul_pas(a, b);
end;

procedure gf_mul_h(const engine: TAesGcmEngine; var a: TAesBlock);
  {$ifdef HASINLINE} inline; {$endif}
begin
  {$ifdef USECLMUL}
  if flagCLMUL in engine.state.flags then
    gf_mul_pclmulqdq(@a, @engine.state.ghash_h)
  else
  {$endif USECLMUL}
  {$ifdef USEARMCRYPTO}
  if flagCLMUL in engine.state.flags then
    gf_mul_h_arm(@a, @engine.state.ghash_h)
  else
  {$endif USEARMCRYPTO}
    // use pure pascal efficient code with 4KB pre-computed table
    engine.gf_mul_h_pas(a);
end;


{ TAesGcmEngine }

procedure TAesGcmEngine.Make4K_Table;
var
  j, k: PtrInt;
begin
  FillCharFast(gf_t4k, SizeOf(gf_t4k), 0); 
  gf_t4k[128].b := state.ghash_h;
  j := 64;
  while j > 0 do
  begin
    mul_x(gf_t4k[j], gf_t4k[j + j]);
    j := j shr 1;
  end;
  j := 2;
  while j < 256 do
  begin
    for k := 1 to j - 1 do
      XorBlock16(@gf_t4k[k], @gf_t4k[j + k], @gf_t4k[j]);
    inc(j, j);
  end;
end;

procedure TAesGcmEngine.gf_mul_h_pas(var a: TAesBlock);
var
  i: PtrUInt;
  x0, x1, x2, x3, t: cardinal; // will use registers on x86_64/arm
  p: PBlock128;
begin
  with gf_t4k[a[15]] do
  begin
    x0 := c0;
    x1 := c1;
    x2 := c2;
    x3 := c3;
  end;
  for i := 14 downto 0 do
  begin
    p := @gf_t4k[a[i]];
    t := gft_le[x3 shr 24];
    // efficient mul_x8 and xor using pre-computed table entries
    x3 := ((x3 shl 8) or  (x2 shr 24)) xor p^[3];
    x2 := ((x2 shl 8) or  (x1 shr 24)) xor p^[2];
    x1 := ((x1 shl 8) or  (x0 shr 24)) xor p^[1];
    x0 := ((x0 shl 8) xor t) xor p^[0];
  end;
  with PHash128Rec(@a)^ do
  begin
    c0 := x0;
    c1 := x1;
    c2 := x2;
    c3 := x3;
  end;
end;

procedure GCM_IncCtr(var x: TAesBlock);
  {$ifdef HASINLINE} inline; {$endif}
begin
  // in AES-GCM, CTR covers only lowest Big-Endian 32-bit, i.e. x[15]..x[12]
  inc(x[15]);
  if x[15] <> 0 then
    exit;
  inc(x[14]);
  if x[14] <> 0 then
    exit;
  inc(x[13]);
  if x[13] = 0 then
    inc(x[12]);
end;

procedure GCM_IncIV(var x: TAesBlock);
var
  i: PtrInt;
begin
  i := 11; // Big-Endian increase, 32-bit CTR [12..15] untouched
  repeat
    inc(x[i]);
    if (x[i] <> 0) or
       (i = 0) then
      break;
    dec(i);
  until false;
end;

procedure TAesGcmEngine.internal_crypt(ptp, ctp: PByte; ILen: PtrUInt);
var
  b_pos, blocks: PtrUInt;
  {$ifdef USEAESCTRHW}
  ctr: cardinal;
  {$endif USEAESCTRHW}
begin
  if ILen = 0 then
    exit;
  b_pos := state.blen;
  inc(state.blen, ILen);
  state.blen := state.blen and AES_MOD;
  if b_pos = 0 then
    b_pos := SizeOf(TAesBlock)
  else
    while (ILen > 0) and
          (b_pos < SizeOf(TAesBlock)) do
    begin
      ctp^ := ptp^ xor aes.buf.b[b_pos];
      inc(b_pos);
      inc(ptp);
      inc(ctp);
      dec(ILen);
    end;
  blocks := ILen shr AES_SHIFT;
  if blocks <> 0 then
    {$ifdef USEAESCTRHW}
    if AesCtrAccelerated(@aes) then
    begin
      // GCM keeps the last-used counter and increments before encryption:
      // its 32-bit counter wraps without any carry into the 96-bit nonce
      ctr := bswap32(aes.iv.c3) + cardinal(blocks);
      GCM_IncCtr(aes.iv.b);
      AesEncryptCtr32(ptp, ctp, blocks, @aes, @aes.iv);
      aes.iv.c3 := bswap32(ctr);
      blocks := blocks shl AES_SHIFT;
      inc(ptp, blocks);
      inc(ctp, blocks);
      ILen := ILen and AES_MOD;
    end
    else
    {$endif USEAESCTRHW}
    repeat
      GCM_IncCtr(aes.iv.b);
      aes.Encrypt(aes.iv.b, aes.buf.b); // maybe AES-NI
      XorBlock16(pointer(ptp), pointer(ctp), @aes.buf);
      inc(PAesBlock(ptp));
      inc(PAesBlock(ctp));
      dec(ILen, SizeOf(TAesBlock));
    until ILen < SizeOf(TAesBlock);
  while ILen > 0 do
  begin
    if b_pos = SizeOf(TAesBlock) then
    begin
      GCM_IncCtr(aes.iv.b);
      aes.Encrypt(aes.iv.b, aes.buf.b);
      b_pos := 0;
    end;
    ctp^ := aes.buf.b[b_pos] xor ptp^;
    inc(b_pos);
    inc(ptp);
    inc(ctp);
    dec(ILen);
  end;
end;

procedure TAesGcmEngine.internal_auth(ctp: PByte; ILen: PtrUInt;
  var ghv: TAesBlock; var gcnt: TQWordRec);
var
  b_pos, tomove: PtrUInt;
begin
  if ILen = 0 then
    exit;
  b_pos := PPtrUInt(@gcnt)^ and AES_MOD;
  inc(gcnt.V, ILen);
  // complete any pending partial block without multiplying it yet
  if b_pos <> 0 then
  begin
    tomove := MinPtrUInt(ILen, SizeOf(TAesBlock) - b_pos);
    XorMemory(@ghv[b_pos], pointer(ctp), tomove);
    dec(ILen, tomove);
    if ILen = 0 then
      exit;
    inc(ctp, tomove);
  end;
  // ghv is still the deferred accumulator: multiply BEFORE XORing each
  // new block - ARM can aggregate four such steps using one reduction
  {$ifdef USEARMCRYPTO}
  if (ILen >= 4 * SizeOf(TAesBlock)) and
     (flagCLMUL in state.flags) and
     not (daAesGhashArm4 in DisabledAsm) then
  begin
    tomove := ILen and not PtrUInt(AES_MOD);
    ghasharm4(@ghv, ctp, tomove shr AES_SHIFT, @gf_t4k);
    inc(ctp, tomove);
    dec(ILen, tomove);
  end;
  {$endif USEARMCRYPTO}
  while ILen >= SizeOf(TAesBlock) do
  begin
    gf_mul_h(self, ghv); // maybe CLMUL
    XorBlock16(@ghv, pointer(ctp));
    inc(PAesBlock(ctp));
    dec(ILen, SizeOf(TAesBlock));
  end;
  if ILen <> 0 then
  begin
    gf_mul_h(self, ghv);
    XorMemory(@ghv, pointer(ctp), ILen);
  end;
end;

{$ifdef USEARMCRYPTO}
const
  ARM_GHASH_TABLE_BLOCKS = 6; // armv8.c: four H powers + two packed XOR vectors
  ARM_GCM_FUSED_MIN = 8 * SizeOf(TAesBlock); // prime + at least one overlap

function AesGcmArmFused: boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := AesArmAvailable and
            (DisabledAsm * [daAesCtrArm, daAesGhashArm4, daAesGcmArmFused] = []);
end;

procedure TAesGcmEngine.ArmProcess(src, dst: PByte; ILen: PtrUInt;
  Encrypt: boolean);
var
  n: PtrUInt;
  ctr: cardinal;
begin
  // at most three passes: complete a partial block, bulk groups of four,
  // then the tail: reuse the generic byte/partial-block implementations
  while ILen <> 0 do
  begin
    if (state.blen = 0) and
       (ILen >= ARM_GCM_FUSED_MIN) then
    begin
      n := ILen and not PtrUInt(4 * SizeOf(TAesBlock) - 1);
      ctr := bswap32(aes.iv.c3) + cardinal(n shr AES_SHIFT);
      GCM_IncCtr(aes.iv.b);
      aesgcmarm4(src, dst, n shr (AES_SHIFT + 2), @aes.RK, @aes.iv,
        aes.Rounds, @state.txt_ghv, @gf_t4k, ord(Encrypt));
      aes.iv.c3 := bswap32(ctr);
      inc(state.atx_cnt.V, n);
    end
    else
    begin
      n := ILen;
      if state.blen <> 0 then
        n := MinPtrUInt(n, SizeOf(TAesBlock) - state.blen);
      if Encrypt then
      begin
        internal_crypt(src, dst, n);
        internal_auth(dst, n, state.txt_ghv, state.atx_cnt);
      end
      else
      begin
        internal_auth(src, n, state.txt_ghv, state.atx_cnt);
        internal_crypt(src, dst, n);
      end;
    end;
    inc(src, n);
    inc(dst, n);
    dec(ILen, n);
  end;
end;
{$endif USEARMCRYPTO}

{$ifdef USEGCMAVX}
function TAesGcmEngine.txt_pending: PAesBlock;
begin
  result := @gf_t4k[pred(high(gf_t4k))];
end;

function TAesGcmEngine.aad_pending: PAesBlock;
begin
  result := @gf_t4k[high(gf_t4k)];
end;

procedure TAesGcmEngine.AvxProcess(BufIn, BufOut: PByte; Count: cardinal;
  Encrypt: boolean);
var
  blocks, ctr, onepass, n, i, pos: PtrUInt;
  txt, buf: PAesBlock;
begin
  if Count = 0 then
    exit;
  if state.atx_cnt.V = 0 then // AAD must precede ciphertext
  begin
    n := state.aad_cnt.L and AES_MOD;
    if n <> 0 then
      GcmAvxAuth(@gf_t4k, aad_pending, n, @state.txt_ghv);
  end;
  txt := txt_pending;
  buf := @aes.buf;
  inc(state.atx_cnt.V, Count);
  if state.blen <> 0 then // continue partial CTR
  begin
    pos := state.blen;
    n := MinPtrUInt(Count, SizeOf(TAesBlock) - pos);
    for i := 0 to n - 1 do
    begin
      if Encrypt then
      begin
        BufOut^ := BufIn^ xor buf^[pos + i];
        txt^[pos + i] := BufOut^;
      end
      else
      begin
        txt^[pos + i] := BufIn^;
        BufOut^ := BufIn^ xor buf^[pos + i];
      end;
      inc(BufIn);
      inc(BufOut);
    end;
    inc(state.blen, n);
    dec(Count, n);
    if state.blen = SizeOf(TAesBlock) then // complete ciphertext GHASH block
    begin
      GcmAvxAuth(@gf_t4k, txt, SizeOf(TAesBlock), @state.txt_ghv);
      state.blen := 0;
    end;
    if Count = 0 then
      exit;
  end;
  while Count >= SizeOf(TAesBlock) do // // 8x interleaved aesni + pclmulqdq
  begin // keep chunks <= 1 MB to fit in the CPU cache
    onepass := MinPtrUInt(1 shl 20, Count and not cardinal(AES_MOD));
    if not Encrypt then
      GcmAvxAuth(@gf_t4k, BufIn, onepass, @state.txt_ghv); // decrypt: AAD first
    // AES-CTR using AES-NI and SSE4.1 over a 32-bit counter
    blocks := onepass shr AES_SHIFT;
    ctr := bswap32(aes.iv.c3) + blocks;
    GCM_IncCtr(aes.iv.b);
    AesNiEncryptCtrNist32(BufIn, BufOut, blocks, @aes, @aes.iv);
    aes.iv.c3 := bswap32(ctr);
    if Encrypt then
      GcmAvxAuth(@gf_t4k, BufOut, onepass, @state.txt_ghv); // encrypt: AAD last
    dec(Count,  onepass);
    inc(BufIn,  onepass);
    inc(BufOut, onepass);
  end;
  if Count = 0 then // remaining 1..15 bytes
    exit;
  GCM_IncCtr(aes.iv.b);
  aes.Encrypt(aes.iv.b, buf^);
  for i := 0 to Count - 1 do
  begin
    if Encrypt then
    begin
      BufOut^ := BufIn^ xor buf^[i];
      txt^[i] := BufOut^;
    end
    else
    begin
      txt^[i] := BufIn^;
      BufOut^ := BufIn^ xor buf^[i];
    end;
    inc(BufIn);
    inc(BufOut);
  end;
  state.blen := Count;
end;

procedure TAesGcmEngine.AvxAuth(p: PByte; len: PtrInt;
  pending: PAesBlock; var count: TQWordRec);
var
  used, n: PtrInt;
begin
  used := count.L and AES_MOD;
  inc(count.V, len);
  // complete a pending block from the previous call
  if used <> 0 then
  begin
    n := MinPtrInt(len, SizeOf(TAesBlock) - used);
    MoveFast(p^, pending^[used], n);
    inc(p, n);
    dec(len, n);
    inc(used, n);
    if used = SizeOf(TAesBlock) then
      GcmAvxAuth(@gf_t4k, pending, SizeOf(TAesBlock), @state.txt_ghv);
  end;
  // authenticate complete blocks directly
  if len >= SizeOf(TAesBlock) then
  begin
    n := len and not PtrInt(AES_MOD);
    GcmAvxAuth(@gf_t4k, p, n, @state.txt_ghv);
    inc(p, n);
    dec(len, n);
  end;
  // Leave an incomplete block for the next call or Final()
  if len <> 0 then
    MoveFast(p^, pending^, len);
end;

function HasAesGcmAvx: boolean;
begin
  result := (cpuAESGCM in X64CpuFeatures) and
            not (daAesGcmAvx in DisabledAsm);
end;
{$else}
function HasAesGcmAvx: boolean;
begin
  result := false;
end;
{$endif USEGCMAVX}

function TAesGcmEngine.Init(const Key; KeyBits: PtrInt; AllowAvx: boolean): boolean;
begin
  FillCharFast(state, SizeOf(state), 0);
  result := aes.EncryptInit(Key, KeyBits);
  if not result then
    exit;
  aes.Encrypt(state.ghash_h, state.ghash_h);
  {$ifdef USEGCMAVX}
  if AllowAvx and
     HasAesGcmAvx then
  begin
    // 8x interleaved aesni + pclmulqdq x86_64 asm - using 256 bytes in gf_t4k[]
    state.flags := [flagAVX, flagCLMUL];
    GcmAvxInit(@gf_t4k, @aes, aes.Rounds);
  end
  else
  {$endif USEGCMAVX}
  // regular TAesGcmEngine
  {$ifdef USECLMUL}
  if cfCLMUL in CpuFeatures then
    include(state.flags, flagCLMUL) // no gf_t4k[] use
  else
  {$endif USECLMUL}
  {$ifdef USEARMCRYPTO}
  if PmullArmAvailable then
  begin
    include(state.flags, flagCLMUL);
    ghasharm_init(@gf_t4k, @state.ghash_h); // keep ready if runtime flags change
  end
  else
  {$endif USEARMCRYPTO}
    Make4K_Table;
end;

const
  CTR_POS = 12; // "perfect" size of IV in AES-GCM mode

function TAesGcmEngine.Reset(pIV: PHash128Rec; IV_len: PtrInt): boolean;
var
  i, n_pos: PtrInt;
  iv: PHash128Rec;
begin
  result := false;
  if (pIV = nil) or
     (IV_len = 0) then
    exit;
  iv := @aes.iv;
  if IV_len = CTR_POS then
  begin
    // IV has perfect size of 12 bytes - as forced by TAesGcm.AesGcmReset
    iv^.L := pIV^.L;
    iv^.c2 := pIV^.c2; // = MoveFast(pIV^, iv^, CTR_POS)
    iv^.c3 := $01000000;
  end
  else
  begin
    // IV is otherwise computed from GHASH(IV,H) - also used for USEGCMAVX
    n_pos := IV_len;
    FillZero(iv^.b);
    while n_pos >= SizeOf(TAesBlock) do
    begin
      XorBlock16(pointer(iv), pointer(pIV));
      inc(pIV);
      dec(n_pos, SizeOf(TAesBlock));
      gf_mul_h(self, iv^.b); // maybe CLMUL
    end;
    if n_pos > 0 then
    begin
      for i := 0 to n_pos - 1 do
        iv^.b[i] := iv^.b[i] xor pIV^.b[i];
      gf_mul_h(self, iv^.b); // maybe CLMUL
    end;
    n_pos := IV_len shl 3;
    i := 15;
    while n_pos > 0 do
    begin
      iv^.b[i] := iv^.b[i] xor byte(n_pos);
      n_pos := n_pos shr 8;
      dec(i);
    end;
    gf_mul_h(self, iv^.b); // maybe CLMUL
  end;
  // reset internal state and counters
  state.y0_val := iv^.c3;
  FillZero(state.aad_ghv);
  FillZero(state.txt_ghv);
  state.aad_cnt.V := 0;
  state.atx_cnt.V := 0;
  state.blen := 0;
  state.flags := state.flags - [flagFinalComputed, flagFlushed];
  result := true;
end;

procedure TAesGcmEngine.Clone(another: PAesGcmEngine);
begin // only copy what is really needed
  {$ifdef USEGCMAVX}
  if flagAVX in state.flags then // x86_64 asm uses 256+32 bytes in gf_t4k[]
  begin
    MoveFast(self, another^, PtrInt(@PAesGcmEngine(nil)^.gf_t4k[256 div 16]));
    another^.aad_pending^ := aad_pending^;
    another^.txt_pending^ := txt_pending^;
  end
  else
  {$endif USEGCMAVX}
  if flagCLMUL in state.flags then
    {$ifdef USEARMCRYPTO} // copy the PMULL powers and Karatsuba factors
    MoveFast(self, another^,
      PtrInt(@PAesGcmEngine(nil)^.gf_t4k[ARM_GHASH_TABLE_BLOCKS]))
    {$else} // USECLMUL: no gf_t4k[] use
    MoveFast(self, another^, PtrInt(@PAesGcmEngine(nil)^.gf_t4k))
    {$endif USEARMCRYPTO}
  else
    MoveFast(self, another^, SizeOf(self));
end;

function TAesGcmEngine.Encrypt(ptp, ctp: pointer; ILen: PtrInt): boolean;
begin
  result := true;
  if ILen <= 0 then
    exit;
  result := false;
  if (ptp = nil) or
     (ctp = nil) or
     (flagFinalComputed in state.flags) then
    exit;
  {$ifdef USEGCMAVX}
  if flagAVX in state.flags then
    AvxProcess(ptp, ctp, ILen, {encrypt=}true)
  else
  {$endif USEGCMAVX}
  {$ifdef USEARMCRYPTO}
  if AesGcmArmFused and
     (flagCLMUL in state.flags) and
     (ILen >= ARM_GCM_FUSED_MIN) then
    ArmProcess(ptp, ctp, ILen, {encrypt=}true)
  else
  {$endif USEARMCRYPTO}
  if (ILen and AES_MOD = 0) and
     {$ifdef USEAESCTRHW} // faster with interleaved internal_crypt()
     not AesCtrAccelerated(@aes) and
     {$endif USEAESCTRHW}
     {$ifdef USEARMCRYPTO} // aggregate GHASH even when only PMULL is available
     ((ILen < 4 * SizeOf(TAesBlock)) or
      not (flagCLMUL in state.flags) or
      (daAesGhashArm4 in DisabledAsm)) and
     {$endif USEARMCRYPTO}
     (state.blen = 0) then
  begin
    inc(state.atx_cnt.V, ILen);
    ILen := ILen shr AES_SHIFT;
    repeat
      // single-pass loop e.g. for PKCS7 padding without interleaved AES
      {%H-}GCM_IncCtr(aes.iv.b);
      aes.DoBlock(aes, aes.iv,
        aes.buf); // buf=AES(iv) maybe AES-NI
      XorBlock16(ptp, ctp, @aes.buf);
      gf_mul_h(self, state.txt_ghv);  // maybe CLMUL
      XorBlock16(@state.txt_ghv, ctp);
      inc(PAesBlock(ptp));
      inc(PAesBlock(ctp));
      dec(ILen);
    until ILen = 0;
  end
  else
  begin
    // dual pass generic process, supporting GCM truncation (ILen and 15 <> 0)
    internal_crypt(ptp, ctp,iLen);
    internal_auth(ctp, ILen, state.txt_ghv, state.atx_cnt);
  end;
  result := true;
end;

function TAesGcmEngine.Decrypt(ctp, ptp: pointer; ILen: PtrInt;
  ptag: pointer; tlen: PtrInt): boolean;
var
  tag: TAesBlock;
begin
  result := false;
  if (ILen < 0) or
     ((ILen <> 0) and
       ((ptp = nil) or
        (ctp = nil))) or
     (flagFinalComputed in state.flags) then
    exit;
  {$ifdef USEGCMAVX}
  if (flagAVX in state.flags) and
     (ILen <> 0) then
    AvxProcess(ctp, ptp, ILen, {encrypt=}false) // single pass GMAC + AES-CTR
  else
  {$endif USEGCMAVX}
  {$ifdef USEARMCRYPTO}
  // any supplied tag must still be checked before writing any plaintext
  if AesGcmArmFused and
     (flagCLMUL in state.flags) and
     (ILen >= ARM_GCM_FUSED_MIN) and
     ((ptag = nil) or (tlen <= 0)) then
    ArmProcess(ctp, ptp, ILen, {encrypt=}false)
  else
  {$endif USEARMCRYPTO}
  if (ILen <> 0) and
     (ILen and AES_MOD = 0) and
     {$ifdef USEAESCTRHW} // faster with interleaved internal_crypt()
     not AesCtrAccelerated(@aes) and
     {$endif USEAESCTRHW}
     {$ifdef USEARMCRYPTO} // retain authenticate-before-decrypt with any flags
     ((ptag = nil) or (tlen <= 0)) and
     ((ILen < 4 * SizeOf(TAesBlock)) or
      not (flagCLMUL in state.flags) or
      (daAesGhashArm4 in DisabledAsm)) and
     {$endif USEARMCRYPTO}
     (state.blen = 0) then
  begin
    inc(state.atx_cnt.V, ILen);
    ILen := ILen shr AES_SHIFT;
    repeat
      // single-pass loop optimized e.g. for PKCS7 padding without interleaved AES
      gf_mul_h(self, state.txt_ghv); // maybe CLMUL
      XorBlock16(@state.txt_ghv, ctp);
      GCM_IncCtr(aes.iv.b);
      aes.Encrypt(aes.iv.b, aes.buf.b); // maybe AES-NI
      XorBlock16(ctp, ptp, @aes.buf);
      inc(PAesBlock(ptp));
      inc(PAesBlock(ctp));
      dec(ILen);
    until ILen = 0;
  end
  else
  begin
    // generic process in dual steps
    internal_auth(ctp, ILen, state.txt_ghv, state.atx_cnt);
    if (ptag <> nil) and
       (tlen > 0) then
    begin
      Final(tag, {anddone=}false);
      if not IsEqual(tag, ptag^, tlen) then
        // check authentication before decryption
        exit;
      tlen := 0; // already verified
    end;
    internal_crypt(ctp, ptp, iLen);
  end;
  if (ptag <> nil) and
     (tlen > 0) then
  begin
    Final(tag, {anddone=}false);
    if not IsEqual(tag, ptag^, tlen) then
      // check authentication after single pass decryption
      exit;
  end;
  result := true;
end;

function TAesGcmEngine.Auth(ctp: pointer; ILen: PtrInt): boolean;
{$ifdef USEGCMAVX}
var
  n: PtrInt;
{$endif USEGCMAVX}
begin
  result := (ILen >= 0) and
            ((ILen = 0) or (ctp <> nil)) and
            not (flagFinalComputed in state.flags);
  if not result or (ILen = 0) then
    exit;
  {$ifdef USEGCMAVX}
  if flagAVX in state.flags then
  begin
    if state.atx_cnt.V = 0 then // flush any partial AAD
    begin
      n := state.aad_cnt.L and AES_MOD;
      if n <> 0 then
        GcmAvxAuth(@gf_t4k, aad_pending, n, @state.txt_ghv);
    end;
    AvxAuth(ctp, ILen, txt_pending, state.atx_cnt);
    state.blen := state.atx_cnt.L and AES_MOD; // as used by Final()
    exit;
  end;
  {$endif USEGCMAVX}
  internal_auth(ctp, ILen, state.txt_ghv, state.atx_cnt);
end;

function TAesGcmEngine.Add_AAD(pAAD: pointer; aLen: PtrInt): boolean;
begin
  result := true;
  if aLen <= 0 then
    exit;
  result := (pAAD <> nil) and
            not (flagFinalComputed in state.flags) and
            (state.atx_cnt.V = 0);
  if not result then
    exit;
  {$ifdef USEGCMAVX}
  if flagAVX in state.flags then
    AvxAuth(pAAD, aLen, aad_pending, state.aad_cnt)
  else
  {$endif USEGCMAVX}
    internal_auth(pAAD, aLen, state.aad_ghv, state.aad_cnt);
end;

function TAesGcmEngine.Final(out tag: TAesBlock; andDone: boolean): boolean;
var
  e, t: THash128Rec;
  ln: cardinal;
begin
  // validate current state - Final() should be called once
  result := not (flagFinalComputed in state.flags);
  if not result then
    exit;
  include(state.flags, flagFinalComputed);
  // compute E(K,Y0)
  e := aes.iv;
  e.c3 := state.y0_val; // restore initial CTR
  aes.Encrypt(e.b);
  // compute GMAC = GHASH(H, AAD, ctp) xor E(K,Y0)
  {$ifdef USEGCMAVX}
  if flagAVX in state.flags then // x86_64 asm uses 256 bytes in gf_t4k[]
  begin
    if state.atx_cnt.V = 0 then // AvxProcess() was never called
    begin
      ln := state.aad_cnt.L and AES_MOD;
      if ln <> 0 then
        GcmAvxAuth(@gf_t4k, aad_pending, ln, @state.txt_ghv);
    end;
    if state.blen <> 0 then // include incomplete final ciphertext block
      GcmAvxAuth(@gf_t4k, txt_pending, state.blen, @state.txt_ghv);
    GcmAvxGetTag(@gf_t4k, @e, @state.txt_ghv, state.atx_cnt.V, state.aad_cnt.V);
    tag := state.txt_ghv;
  end
  else
  {$endif USEGCMAVX}
  begin
    // compute GHASH(H, AAD, ctp)
    gf_mul_h(self, state.aad_ghv); // maybe CLMUL
    gf_mul_h(self, state.txt_ghv);
    // compute len(AAD) || len(ctp) with each len as 64-bit big-endian
    ln := (state.atx_cnt.V + AES_MOD) shr AES_SHIFT;
    if (state.aad_cnt.V > 0) and
       (ln <> 0) then
    begin
      t.b := state.ghash_h;
      while ln <> 0 do
      begin
        if ln and 1 <> 0 then
          gf_mul(state.aad_ghv, t.b); // maybe CLMUL
        ln := ln shr 1;
        if ln <> 0 then
          gf_mul(t.b, t.b);
      end;
    end;
    t.c0 := bswap32((state.aad_cnt.L shr 29) or (state.aad_cnt.H shl 3));
    t.c1 := bswap32((state.aad_cnt.L shl  3));
    t.c2 := bswap32((state.atx_cnt.L shr 29) or (state.atx_cnt.H shl 3));
    t.c3 := bswap32((state.atx_cnt.L shl  3));
    XorBlock16(@t, @state.txt_ghv);
    XorBlock16(@state.aad_ghv, @t);
    gf_mul_h(self, state.aad_ghv); // maybe CLMUL
    // GMAC = GHASH(H, AAD, ctp) xor E(K,Y0)
    XorBlock16(@e, @tag, @state.aad_ghv);
  end;
  if andDone then
    Done;
  result := true;
end;

procedure TAesGcmEngine.Done;
begin
  if flagFlushed in state.flags then
    exit;
  aes.Done;
  {$ifdef USEARMCRYPTO}
  if flagCLMUL in state.flags then
    FillCharFast(gf_t4k[0], ARM_GHASH_TABLE_BLOCKS * SizeOf(THash128Rec), 0);
  {$endif USEARMCRYPTO}
  include(state.flags, flagFlushed);
end;

function TAesGcmEngine.FullEncryptAndAuthenticate(const Key; KeyBits: PtrInt;
  pIV, pAAD, ptp, ctp: pointer; IV_len, aLen, pLen: PtrInt;
  out tag: TAesBlock; allowavx: boolean): boolean;
begin // allowavx is set to false in test.core.crypt for testing purpose
  result := Init(Key, KeyBits, allowavx) and
            Reset(pIV, IV_len) and
            Add_AAD(pAAD, aLen) and
            Encrypt(ptp, ctp, pLen) and
            Final(tag);
  Done;
end;

function TAesGcmEngine.FullDecryptAndVerify(const Key; KeyBits: PtrInt;
  pIV, pAAD, ctp, ptp, ptag: pointer; IV_len, aLen, pLen, tLen: PtrInt;
  allowavx: boolean): boolean;
begin
  result := Init(Key, KeyBits, allowavx) and
            Reset(pIV, IV_len) and
            Add_AAD(pAAD, aLen) and
            Decrypt(ctp, ptp, pLen, ptag, tlen);
  Done;
end;


{ TAesSignature }

procedure TAesSignature.Init;
begin // AES-256 is 40% slower but twice stronger against Quantum attacks
  fEngine.EncryptInitRandom;           // random AES-128 key (AES-256 if HW AES)
  Random128(@fEngine.iv); // another random source to obfuscate
end;

procedure TAesSignature.Generate(aValue: cardinal; aSignature: PHash128Rec);
begin // 32-bit lower = masked session, 96-bit upper = digital signature
  if (@self = nil) or
     (aValue = 0) then
    ESynCrypto.RaiseU('Unexpected TAesSignature.Generate(0)');
  aValue := aValue xor fEngine.iv.c0; // masked/obfuscated session ID
  aSignature^.c0 := aValue;
  aSignature^.c1 := fEngine.iv.c1;    // aes.iv is a transient hidden secret
  aSignature^.H  := fEngine.iv.H;
  fEngine.DoBlock(fEngine, aSignature^, aSignature^); // fast and thread-safe
  aSignature^.c0 := aValue;
end;

function TAesSignature.GenerateCookie(aValue: cardinal): RawUtf8;
var
  sign: THash128Rec;
begin
  Generate(aValue, @sign);
  BinToHexDisplayLower(@sign, FastSetString(result, SizeOf(sign) * 2), SizeOf(sign));
end; // 32 hexadecimal chars is perfect for a cookie - no need of Base-64

function TAesSignature.Validate(aSignature: PHash128Rec): cardinal;
var
  sign: THash128Rec;
begin
  result := 0; // failure
  if (@self = nil) or
     (aSignature = nil) then
    exit;
  sign.c0 := aSignature^.c0;
  sign.c1 := fEngine.iv.c1;
  sign.H  := fEngine.iv.H;
  fEngine.DoBlock(fEngine, sign, sign); // fast and thread-safe
  if (sign.c1 = aSignature^.c1) and
     (sign.H  = aSignature^.H) then
    result := aSignature^.c0 xor fEngine.iv.c0;
end;

function TAesSignature.ValidateCookie(aHex: PUtf8Char; aHexLen: PtrInt): cardinal;
var
  sign: THash128Rec;
begin
  if (aHexLen = SizeOf(sign) * 2) and
     HexDisplayToBin(pointer(aHex), @sign, SizeOf(sign)) then
    result := Validate(@sign)
  else
    result := 0; // failure
end;

function TAesSignature.ValidateCookie(const aCookie: RawUtf8): cardinal;
begin
  result := 0;
  if aCookie <> '' then
    result := ValidateCookie(pointer(aCookie),
      PStrLen(PAnsiChar(pointer(aCookie)) - _STRLEN)^);
end;

function TAesSignature.Extract(const aSignature: THash128Rec): cardinal;
begin
  result := aSignature.c0 xor fEngine.iv.c0; // just de-obfuscate
end;

function TAesSignature.Extract(aHex: PUtf8Char): cardinal;
var
  sign: THash128Rec;
begin
  if HexDisplayToBin(pointer(aHex), @sign, SizeOf(sign)) then
    result := Extract(sign)
  else
    result := 0;
end;


{ TAesAbstract }

constructor TAesAbstract.Create(const aKey; aKeySizeBits: cardinal; aIV: PAesBlock);
begin
  if not ValidAesKeyBits(aKeySizeBits) then
    ESynCrypto.RaiseUtf8('%.Create(aKeySizeBits=%): 128/192/256 required',
      [self, aKeySizeBits]);
  if @aKey = nil then
    ESynCrypto.RaiseUtf8('%.Create(aKey=nil)', [self]);
  fKeySize := aKeySizeBits;
  fKeySizeBytes := fKeySize shr 3;
  MoveFast(aKey, fKey, fKeySizeBytes);
  if aIV <> nil then
    fIV := aIV^;
  AfterCreate;
end;

procedure TAesAbstract.AfterCreate;
begin
end;

constructor TAesAbstract.Create(const aKey: THash128);
begin
  Create(aKey, 128);
end;

constructor TAesAbstract.Create(const aKey: THash256);
begin
  Create(aKey, 256);
end;

constructor TAesAbstract.Create(const aKey: TBytes);
begin
  Create(pointer(aKey)^, length(aKey) shl 3);
end;

constructor TAesAbstract.CreateTemp(aKeySize: cardinal);
var
  tmp: THash256Rec;
begin
  if MainAesPrng <> nil then
    MainAesPrng.FillRandom(tmp.b)   // 256-bit from our CSPRNG (if available)
  else
    Random128(@tmp.l, @tmp.h);      // 256-bit of unpredictable random
  Create(tmp, aKeySize);
  FillZero(tmp, aKeySize shr 3);
end;

{$ifndef PUREMORMOT2}

{$warn SYMBOL_DEPRECATED OFF} // we know it is deprecated

constructor TAesAbstract.CreateFromSha256(const aKey: RawUtf8);
var
  Digest: TSha256Digest;
begin
  Sha256Weak(aKey, Digest);
  Create(Digest, 256);
  FillZero(Digest);
end;

{$endif PUREMORMOT2}

constructor TAesAbstract.CreateFromPbkdf2(const aKey: RawUtf8;
  const aSalt: RawByteString; aRounds: integer);
var
  Digest: TSha256Digest;
begin
  Pbkdf2HmacSha256(aKey, aSalt, aRounds, Digest, ToText(ClassType));
  Create(Digest, 256);
  FillZero(Digest);
end;

destructor TAesAbstract.Destroy;
begin
  inherited Destroy;
  FillZero(fKey);
end;

function TAesAbstract.InternalCopy: TAesAbstract;
begin
  result := TAesAbstract(NewInstance); // new instance with same main properties
  result.fKey := fKey;
  result.fKeySize := fKeySize;
  result.fKeySizeBytes := fKeySizeBytes;
  result.fAlgoMode := fAlgoMode;
  result.fIVUpdated := fIVUpdated;
end;

class function TAesAbstract.IsAvailable: boolean;
begin
  result := true;
end;

function TAesAbstract.AlgoName: TShort15;
begin
  AlgoName(Result);
end;

procedure TAesAbstract.AlgoName(out Result: TShort15);
begin
  if self = nil then
    PCardinal(@Result)^ := 0
  else
    AesAlgoNameEncode(fAlgoMode, fKeySize, Result);
end;

function TAesAbstract.EncryptPkcs7(const Input: RawByteString;
  IVAtBeginning: boolean; TrailerLen: PtrInt): RawByteString;
var
  inlen, outlen: PtrInt;
begin
  inlen := length(Input);
  outlen := EncryptPkcs7Length(inlen, IVAtBeginning);
  FastNewRawByteString(result, outlen + TrailerLen);
  EncryptPkcs7Buffer(pointer(Input), pointer(result), inlen, outlen, IVAtBeginning);
end;

function TAesAbstract.EncryptPkcs7(const Input: TBytes;
  IVAtBeginning: boolean; TrailerLen: PtrInt): TBytes;
var
  inlen, outlen: PtrInt;
begin
  inlen := length(Input);
  outlen := EncryptPkcs7Length(inlen, IVAtBeginning);
  result := nil;
  SetLength(result, outlen + TrailerLen);
  EncryptPkcs7Buffer(pointer(Input), pointer(result), inlen, outlen, IVAtBeginning);
end;

function TAesAbstract.EncryptPkcs7Length(InputLen: cardinal;
  IVAtBeginning: boolean): cardinal;
begin
  result := InputLen + SizeOf(TAesBlock) - (InputLen and AES_MOD);
  if IVAtBeginning then
    inc(result, SizeOf(TAesBlock));
end;

function TAesAbstract.EncryptPkcs7Buffer(Input, Output: pointer;
  InputLen, OutputLen: PtrUInt; IVAtBeginning: boolean): boolean;
var
  padding, ivsize, by16: PtrUInt;
begin
  padding := SizeOf(TAesBlock) - (InputLen and AES_MOD);
  if IVAtBeginning then
    ivsize := SizeOf(TAesBlock)
  else
    ivsize := 0;
  result := false;
  if OutputLen <> ivsize + InputLen + padding then
    exit;
  if IVAtBeginning then
  begin
    Random128(@fIV); // unpredictable
    PAesBlock(Output)^ := fIV;
    inc(PAesBlock(Output));
  end;
  if fIVUpdated then // this class update the IV/MAC so we can call Encrypt() twice
  begin
    by16 := InputLen + padding - 16;
    Encrypt(Input, Output, by16); // and avoid a (potentially huge) MoveFast()
    inc(PByte(Input), by16);
    inc(PByte(Output), by16);
    dec(InputLen, by16);
  end;
  MoveFast(Input^, Output^, InputLen);
  FillcharFast(PByteArray(Output)^[InputLen], padding, padding);
  Encrypt(Output, Output, InputLen + padding);
  result := true;
end;

function TAesAbstract.DecryptPkcs7Len(var InputLen, ivsize: PtrInt;
  Input: pointer; IVAtBeginning, RaiseESynCryptoOnError: boolean): boolean;
var
  needed: integer;
begin
  result := false;
  needed := SizeOf(TAesBlock);
  if IVAtBeginning then
    inc(needed, SizeOf(TAesBlock));
  if (InputLen < needed) or
     (InputLen and AES_MOD <> 0) then
    if RaiseESynCryptoOnError then
      ESynCrypto.RaiseUtf8('%.DecryptPkcs7: Invalid InputLen=%',
        [self, InputLen])
    else
      exit;
  if IVAtBeginning then
  begin
    fIV := PAesBlock(Input)^;
    dec(InputLen, SizeOf(TAesBlock));
    ivsize := SizeOf(TAesBlock);
  end
  else
    ivsize := 0;
  result := true;
end;

function CheckPadding(P: PByte): PtrInt;
var
  padding, n: byte;
begin
  padding := P^;
  result := 0; // error
  if (padding = 0) or
     (padding > SizeOf(TAesBlock)) then
    exit;
  n := padding;
  repeat
    dec(P);
    dec(n);
    if n = 0 then
      break;
    if P^ <> padding then
      exit; // all PKCS-7 padded bytes should equal the padding length
  until false;
  result := padding;
end;

function TAesAbstract.DecryptPkcs7Buffer(Input: pointer; InputLen: PtrInt;
  IVAtBeginning, RaiseESynCryptoOnError: boolean): RawByteString;
begin
  if not DecryptPkcs7Var(Input, InputLen, IVAtBeginning, result) and
     RaiseESynCryptoOnError then
    ESynCrypto.RaiseUtf8('%.DecryptPkcs7Buffer: Invalid Input', [self]);
end;

function TAesAbstract.DecryptPkcs7Var(Input: pointer; InputLen: PtrInt;
  IVAtBeginning: boolean; var Plain: RawByteString): boolean;
var
  ivsize, padding: PtrInt;
begin
  Plain := '';
  result := false;
  if not DecryptPkcs7Len(InputLen, ivsize, Input, IVAtBeginning, false) then
    exit;
  pointer(Plain) := FastNewString(InputLen, CP_UTF8); // CP_UTF8 for FPC RTL bug
  Decrypt(@PByteArray(Input)^[ivsize], pointer(Plain), InputLen);
  padding := CheckPadding(@PByteArray(Plain)^[InputLen - 1]);
  if padding = 0 then
    Plain := ''
  else
  begin
    FakeSetLength(Plain, InputLen - padding); // no memory realloc, but maybe ''
    result := true;
  end;
end;

function TAesAbstract.DecryptPkcs7(const Input: RawByteString;
  IVAtBeginning, RaiseESynCryptoOnError: boolean; TrailerLen: PtrInt): RawByteString;
begin
  if not DecryptPkcs7Var(pointer(Input), length(Input) - TrailerLen, IVAtBeginning, result) and
     RaiseESynCryptoOnError then
    ESynCrypto.RaiseUtf8('%.DecryptPkcs7: Invalid Input', [self]);
end;

function TAesAbstract.DecryptPkcs7(const Input: TBytes;
  IVAtBeginning, RaiseESynCryptoOnError: boolean; TrailerLen: PtrInt): TBytes;
var
  len, ivsize, padding: PtrInt;
begin
  result := nil;
  len := length(Input) - TrailerLen;
  if not DecryptPkcs7Len(len, ivsize, pointer(Input),
      IVAtBeginning, RaiseESynCryptoOnError) then
    exit;
  SetLength(result, len);
  Decrypt(@PByteArray(Input)^[ivsize], pointer(result), len);
  padding := CheckPadding(@PByteArray(result)^[len - 1]);
  if padding = 0 then
    if RaiseESynCryptoOnError then
      ESynCrypto.RaiseUtf8('%.DecryptPkcs7: Invalid Input', [self])
    else
      result := nil
  else
    SetLength(result, len - padding); // fast in-place resize
end;

procedure TAesAbstract.IVFillZero;
begin
  FillZero(fIV);
end;

function TAesAbstract.MacSetNonce(DoEncrypt: boolean; const RandomNonce: THash256;
  const Associated: RawByteString): boolean;
begin
  result := false;
end;

function TAesAbstract.MacEncryptGetTag(out EncryptMac: THash256): boolean;
begin
  result := false;
end;

function TAesAbstract.MacDecryptCheckTag(const DecryptMac: THash256): boolean;
begin
  result := false;
end;

function TAesAbstract.MacCheckError(Encrypted: pointer; Count: cardinal): boolean;
begin
  result := false;
end;

// minimum RecordSave/RecordLoad implementation to avoid mormot.core.data link

function ToVarUInt32Length(Value: PtrUInt): PtrUInt;
begin
  result := 1;
  while Value > $7F do
  begin
    Value := Value shr 7;
    inc(result);
  end;
end;

function ToVarUInt32(Value: cardinal; Dest: PByte): PByte;
begin
  while Value > $7F do
  begin
    Dest^ := (Value and $7F) or $80;
    Value := Value shr 7;
    inc(Dest);
  end;
  Dest^ := Value;
  inc(Dest);
  result := Dest;
end;

function FromVarUInt32(var Source: PByte): cardinal;
var
  c, n: cardinal;
begin
  result := 0;
  n := 0;
  repeat
    c := Source^;
    inc(Source);
    if c <= $7f then
      break;
    c := c and $7F;
    result := result or (c shl n);
    inc(n, 7);
  until false;
  result := result or (c shl n);
end;

function TAesAbstract.MacAndCrypt(const Data: RawByteString;
  Encrypt, IVAtBeginning: boolean; const Associated: RawByteString;
  EndingSize: cardinal): RawByteString;
const
  VERSION = 1;                     // prepared for any change in our format
  CRCSIZ = SizeOf(THash256) * 2;   // nonce + mac blocks as in TMacAndCryptData
  SIZ = CRCSIZ + SizeOf(cardinal); // TMacAndCryptData header before data
var
  len, enclen: cardinal;
  pcd: PMacAndCryptData absolute Data;
  rcd: PMacAndCryptData absolute result;
  nonce: THash256Rec;
  P: PByteArray;
begin
  FastAssignNew(result); // e.g. MacSetNonce not supported
  // our non-standard mCfc/mOfc/mCtc modes with 256-bit crc32c
  if Encrypt then
  begin
    Random128(@nonce.Lo, @nonce.Hi); // safer than TLecuyer, not really slower
    if not MacSetNonce({encrypt=}true, nonce.b, Associated) then
      exit; // leave ASAP if this class doesn't support AEAD process
    len := length(Data); // inlined EncryptPkcs7() + RecordSave()
    enclen := EncryptPkcs7Length(len, IVAtBeginning);
    rcd := FastNewString(SIZ + ToVarUInt32Length(enclen) + enclen + EndingSize);
    P := pointer(ToVarUInt32(enclen, @rcd^.data));
    if EncryptPkcs7Buffer(pointer(Data), P, len, enclen, IVAtBeginning) and
       MacEncryptGetTag(rcd.mac) then // hi=crc(encrypted) lo=aes(crc(plain))
    begin
      rcd.nonce := nonce.b;
      rcd.crc := crc32c(VERSION, @rcd.nonce, CRCSIZ);
    end
    else
      FastAssignNew(result)
  end
  else
  begin
    enclen := cardinal(length(Data)) - EndingSize; // decrypt: validate header
    if (enclen <= SIZ) or
       (pcd^.crc <> crc32c(VERSION, @pcd.nonce, CRCSIZ)) then
      exit;
    P := @pcd^.data; // inlined RecordLoad() for paranoid safety
    len := FromVarUInt32(PByte(P));
    if enclen - len <> PtrUInt(PAnsiChar(P) - pointer(Data)) then
      exit; // avoid buffer overflow
    if MacSetNonce({encrypt=}false, pcd^.nonce, Associated) then
      DecryptPkcs7Var(P, len, IVAtBeginning, result);
    if result <> '' then // decrypt and check MAC
      if not MacDecryptCheckTag(pcd^.mac) then
      begin
        FillZero(result);
        FastAssignNew(result);
      end;
  end;
end;

class function TAesAbstract.MacEncrypt(const Data: RawByteString;
  const Key: THash256; Encrypt: boolean; const Associated: RawByteString;
  IV: PAesBlock): RawByteString;
var
  aes: TAesAbstract;
begin
  aes := Create(Key, 256, IV);
  try
    result := aes.MacAndCrypt(Data, Encrypt, IV = nil, Associated);
  finally
    aes.Free;
  end;
end;

class function TAesAbstract.MacEncrypt(const Data: RawByteString;
  const Key: THash128; Encrypt: boolean; const Associated: RawByteString;
  IV: PAesBlock): RawByteString;
var
  aes: TAesAbstract;
begin
  aes := Create(Key, 128, IV);
  try
    result := aes.MacAndCrypt(Data, Encrypt, IV = nil, Associated);
  finally
    aes.Free;
  end;
end;

{$ifndef PUREMORMOT2}

class function TAesAbstract.SimpleEncrypt(const Input, Key: RawByteString;
  Encrypt, IVAtBeginning, RaiseESynCryptoOnError: boolean): RawByteString;
var
  instance: TAesAbstract;
begin
  instance := CreateFromSha256(Key){%H-};
  try
    if Encrypt then
      result := instance.EncryptPkcs7(Input, IVAtBeginning)
    else
      result := instance.DecryptPkcs7(Input, IVAtBeginning, RaiseESynCryptoOnError);
  finally
    instance.Free;
  end;
end;

class function TAesAbstract.SimpleEncryptFile(const InputFile, OutputFile: TFileName;
  const Key: RawByteString; Encrypt, IVAtBeginning, RaiseESynCryptoOnError: boolean): boolean;
var
  src, dst: RawByteString;
begin
  result := false;
  src := StringFromFile(InputFile);
  if src <> '' then
  begin
    dst := SimpleEncrypt(src, Key, Encrypt, IVAtBeginning, RaiseESynCryptoOnError){%H-};
    if dst <> '' then
      result := FileFromString(dst, OutputFile);
  end;
end;

class function TAesAbstract.SimpleEncrypt(const Input: RawByteString;
  const Key; KeySize: integer; Encrypt, IVAtBeginning,
  RaiseESynCryptoOnError: boolean): RawByteString;
var
  instance: TAesAbstract;
begin
  instance := Create(Key, KeySize);
  try
    if Encrypt then
      result := instance.EncryptPkcs7(Input, IVAtBeginning)
    else
      result := instance.DecryptPkcs7(Input, IVAtBeginning, RaiseESynCryptoOnError);
  finally
    instance.Free;
  end;
end;

class function TAesAbstract.SimpleEncryptFile(
  const InputFile, Outputfile: TFileName; const Key; KeySize: integer;
  Encrypt, IVAtBeginning, RaiseESynCryptoOnError: boolean): boolean;
var
  src, dst: RawByteString;
begin
  result := false;
  src := StringFromFile(InputFile);
  if src <> '' then
  begin
    dst := SimpleEncrypt(src, Key, KeySize, Encrypt, IVAtBeginning, RaiseESynCryptoOnError);
    if dst <> '' then
      result := FileFromString(dst, Outputfile);
  end;
end;

{$endif PUREMORMOT2}

function TAesAbstract.Clone: TAesAbstract;
begin
  result := TAesAbstractClass(ClassType).Create(fKey, fKeySize);
end;

function TAesAbstract.CloneEncryptDecrypt: TAesAbstract;
begin
  result := Clone;
end;


{ TAesAbstractSyn }

destructor TAesAbstractSyn.Destroy;
begin
  inherited Destroy;
  fAes.Done; // fill buffer with 0 for safety
end;

function TAesAbstractSyn.Clone: TAesAbstract;
begin
  result := NewInstance as TAesAbstractSyn;
  MoveFast(pointer(self)^, pointer(result)^, InstanceSize); // copy all fields
end;

procedure TAesAbstractSyn.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  fIn := BufIn;
  fOut := BufOut;
end;

procedure TAesAbstractSyn.DecryptInit;
begin
  if fAes.DecryptInit(fKey, fKeySize) then
    fAesInit := initDecrypt
  else
    ESynCrypto.RaiseUtf8('%.DecryptInit', [self]);
end;

procedure TAesAbstractSyn.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  fIn := BufIn;
  fOut := BufOut;
end;

procedure TAesAbstractSyn.AfterCreate;
begin
  fIVUpdated := true;
end;

procedure TAesAbstractSyn.EncryptInit;
begin
  if fAes.EncryptInit(fKey, fKeySize) then
    fAesInit := initEncrypt
  else
    ESynCrypto.RaiseUtf8('%.EncryptInit', [self]);
end;

procedure TAesAbstractSyn.TrailerBytes(count: cardinal);
begin
  if fAesInit <> initEncrypt then
    EncryptInit;
  fAes.DoBlock(fAes, fIV, fIV); // fIV=AES(fIV)
  XorMemoryTrailer(pointer(fOut), pointer(fIn), @fIV, count);
end;


{ TAesEcb }

procedure TAesEcb.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
begin
  inherited; // set fIn,fOut
  if fAesInit <> initDecrypt then
    DecryptInit;
  for i := 1 to Count shr AES_SHIFT do
  begin
    fAes.DoBlock(fAes, fIn^, fOut^); // fOut=AES(fIn)
    inc(fIn);
    inc(fOut);
  end;
  Count := Count and AES_MOD;
  if Count <> 0 then
    TrailerBytes(Count);
end;

procedure TAesEcb.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
begin
  inherited; // set fIn,fOut
  if fAesInit <> initEncrypt then
    EncryptInit;
  for i := 1 to Count shr AES_SHIFT do
  begin
    fAes.DoBlock(fAes, fIn^, fOut^);  // fOut=AES(fIn)
    inc(fIn);
    inc(fOut);
  end;
  Count := Count and AES_MOD;
  if Count <> 0 then
    TrailerBytes(Count);
end;


{ TAesCbc }

procedure TAesCbc.AfterCreate;
begin
  inherited AfterCreate;
  fAlgoMode := mCbc;
end;

procedure TAesCbc.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
  piv: pointer;
begin
  inherited; // set fIn,fOut
  if fAesInit <> initEncrypt then
    EncryptInit;
  piv := @fIV;
  for i := 1 to Count shr AES_SHIFT do
  begin
    XorBlock16(pointer(fIn), pointer(fOut), piv);   // fOut = fIn xor iv
    fAes.DoBlock(fAes, fOut^, fOut^);  // fOut = AES(fOut)
    piv := fOut;
    inc(fIn);
    inc(fOut);
  end;
  fIV := PAesBlock(piv)^;
  Count := Count and AES_MOD;
  if Count <> 0 then
    TrailerBytes(Count);
end;

procedure TAesCbc.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
  tmp: TAesBlock;
begin
  inherited; // set fIn,fOut
  if integer(Count) >= SizeOf(TAesBlock) then
  begin
    if fAesInit <> initDecrypt then
      DecryptInit;
    for i := 1 to Count shr AES_SHIFT do
    begin
      tmp := fIn^;
      fAes.DoBlock(fAes, fIn^, fOut^); // fOut = AES(fIn)
      XorBlock16(pointer(fOut), pointer(@fIV));     // fOut = fOut xor iv
      fIV := tmp;
      inc(fIn);
      inc(fOut);
    end;
  end;
  Count := Count and AES_MOD;
  if Count <> 0 then
    TrailerBytes(Count);
end;

// see https://datatracker.ietf.org/doc/html/rfc3962#section-5
// and https://en.wikipedia.org/wiki/Ciphertext_stealing

procedure TAesCbc.EncryptCts(BufIn, BufOut: pointer; Count: cardinal);
var
  pad: cardinal;
  prev: PAesBlock;
  padded: TAesBlock;
begin
  if fAesInit <> initEncrypt then
    EncryptInit;
  if Count < SizeOf(TAesBlock) then
    // RFC 3962 says it would pad the input with random up to 16 bytes
    ESynCrypto.RaiseUtf8('%.EncryptCts with Count=%', [self, Count])
  else if Count = SizeOf(TAesBlock) then
  begin
    fAes.Encrypt(PAesBlock(BufIn)^, PAesBlock(BufOut)^); // RFC says to use ECB
    exit;
  end;
  pad := Count and AES_MOD;
  if pad = 0 then
    pad := SizeOf(TAesBlock); // multiple of AES blocks = just swap the tail
  Encrypt(BufIn, BufOut, Count - pad); // up to last block
  prev := fOut;
  dec(prev);
  FillZero(padded);
  MoveFast(fIn^, padded, pad);
  MoveFast(prev^, fOut^, pad);
  Encrypt(@padded, prev, SizeOf(TAesBlock)); // last block
  FillZero(padded); // anti-forensic
end;

procedure TAesCbc.DecryptCts(BufIn, BufOut: pointer; Count: cardinal);
var
  pad: cardinal;
  tail: array[0..1] of TAesBlock;
begin
  if fAesInit <> initDecrypt then
    DecryptInit;
  if Count < SizeOf(TAesBlock) then
    ESynCrypto.RaiseUtf8('%.DecryptCts with Count=%', [self, Count])
  else if Count = SizeOf(TAesBlock) then
  begin
    fAes.Decrypt(PAesBlock(BufIn)^, PAesBlock(BufOut)^); // ECB
    exit;
  end;
  pad := Count and AES_MOD;
  if pad = 0 then
    pad := SizeOf(TAesBlock);
  Decrypt(BufIn, BufOut, Count - pad - SizeOf(TAesBlock)); // to second-to-tail
  fAes.Decrypt(fIn^, {%H-}tail[1]);
  inc(fIn);
  FillZero(tail[0]);
  MoveFast(fIn^, tail[0], pad);
  XorBlock16(@tail[1], @tail[0]);
  MoveFast(tail[1][pad], tail[0][pad], SizeOf(TAesBlock) - pad);
  Decrypt(@tail[0], fOut, SizeOf(TAesBlock));
  MoveFast(tail[1], fOut^, pad);
  FillZero(THash256(tail));
end;

function TAesCbc.EncryptCts(const Input: RawByteString;
  IVAtBeginning: boolean): RawByteString;
var
  len: PtrInt;
  p: PAesBlock;
begin
  FastAssignNew(result);
  if (self = nil) or
     (Input = '') then
    exit;
  len := length(Input);
  if IVAtBeginning then
    inc(len, SizeOf(TAesBlock));
  pointer(result) := FastNewString(len);
  p := pointer(result);
  if IVAtBeginning then
  begin
    Random128(@fIV); // unpredictable
    p^ := fIV;
    inc(p);
  end;
  EncryptCts(pointer(Input), p, length(Input));
end;

function TAesCbc.DecryptCts(const Input: RawByteString;
  IVAtBeginning: boolean): RawByteString;
var
  len: PtrInt;
  p: PAesBlock;
begin
  FastAssignNew(result);
  if (self = nil) or
     (Input = '') then
    exit;
  p := pointer(Input);
  len := length(Input);
  if IVAtBeginning then
  begin
    fIV := p^;
    inc(p);
    dec(len, SizeOf(p^));
  end;
  DecryptCts(p, FastSetString(RawUtf8(result), len), len);
end;


{ TAesAbstractEncryptOnly }

procedure TAesAbstractEncryptOnly.AfterCreate;
begin
  fIVUpdated := true;
  EncryptInit; // as expected by overriden Encrypt/Decrypt methods below
end;

function TAesAbstractEncryptOnly.CloneEncryptDecrypt: TAesAbstract;
begin
  result := self;
end;



{ TAesCfb }

procedure TAesCfb.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
  tmp: TAesBlock;
begin
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) then
    AesNiCfbDecrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  {$ifdef USEAESNI64}
  if (Count and AES_MOD = 0) and
     (aesNi in fAes.Flags) then
    case integer(fAes.KeyBits) of
      128:
        begin
          AesNiDecryptCfb128(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
      256:
        begin
          AesNiDecryptCfb256(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
    end;
  {$endif USEAESNI64}
  begin
    inherited; // set fIn,fOut
    for i := 1 to Count shr AES_SHIFT do
    begin
      tmp := fIn^;
      fAes.DoBlock(fAes, fIV, fIV);  // fIV=AES(fIV)
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@fIV));
      fIV := tmp;
      inc(fIn);
      inc(fOut);
    end;
    Count := Count and AES_MOD;
    if Count <> 0 then
      TrailerBytes(Count);
  end;
end;

procedure TAesCfb.AfterCreate;
begin
  inherited AfterCreate;
  fAlgoMode := mCfb;
end;

procedure TAesCfb.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
begin
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) then
    AesNiCfbEncrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  {$ifdef USEAESNI64}
  if (Count and AES_MOD = 0) and
     (aesNi in fAes.Flags) then
    case integer(fAes.KeyBits) of
      128:
        begin
          AesNiEncryptCfb128(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
      256:
        begin
          AesNiEncryptCfb256(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
    end;
  {$endif USEAESNI64}
  begin
    inherited; // set fIn,fOut
    for i := 1 to Count shr AES_SHIFT do
    begin
      fAes.DoBlock(fAes, fIV, fIV); // fIV=AES(fIV)
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@fIV));
      fIV := fOut^;
      inc(fIn);
      inc(fOut);
    end;
    Count := Count and AES_MOD;
    if Count <> 0 then
      TrailerBytes(Count);
  end;
end;


{ TAesAbstractAead }

procedure TAesAbstractAead.AfterCreate;
begin
  inherited AfterCreate;
  {$ifdef USEAESNI64}
  fAesNiSse42 := (cfAESNI in CpuFeatures) and
                 (cfSSE42 in CpuFeatures) and
                 not (daAesNiSse42 in DisabledAsm);
  {$endif USEAESNI64}
end;

destructor TAesAbstractAead.Destroy;
begin
  inherited Destroy;
  FillCharFast(fMac, SizeOf(fMac), 0);
end;

function TAesAbstractAead.MacSetNonce(DoEncrypt: boolean;
  const RandomNonce: THash256; const Associated: RawByteString): boolean;
begin
  // safe seed for plain text crc, before AES encryption
  // from TEcdheProtocol.SetKey, RandomNonce uniqueness will avoid replay attacks
  fMac.plain := THash256Rec(RandomNonce).Lo;
  XorBlock16(@fMac.plain, @THash256Rec(RandomNonce).Hi);
  // neutral seed for encrypted crc, to check for errors, with no compromission
  if (Associated <> '') then
    crc128c(pointer(Associated), length(Associated), fMac.encrypted)
  else
    FillcharFast(fMac.encrypted, SizeOf(THash128), 255); // -1 seed
  result := true;
end;

function TAesAbstractAead.MacEncryptGetTag(out EncryptMac: THash256): boolean;
begin
  // encrypt the plain text crc, to perform message authentication and integrity
  fAes.Encrypt(fMac.plain, THash256Rec({%H-}EncryptMac).Lo);
  // store the encrypted text crc, to check for errors, with no compromission
  THash256Rec(EncryptMac).Hi := fMac.encrypted;
  result := true;
end;

function TAesAbstractAead.MacDecryptCheckTag(const DecryptMac: THash256): boolean;
var
  expected: THash256;
begin
  result := MacEncryptGetTag(expected) and
            IsEqual(expected, DecryptMac);
end;

function TAesAbstractAead.MacCheckError(Encrypted: pointer; Count: cardinal): boolean;
var
  crc: THash128;
begin
  result := false;
  if (Count < 32) or
     (Count and AES_MOD <> 0) then
    exit;
  crc := fMac.encrypted;
  crcblocks(@crc, Encrypted, (Count shr 4) - 2);
  // the encrypted text crc is EncryptMac.Hi, i.e. stored last in the stream
  result := IsEqual(crc, PHash128(@PByteArray(Encrypted)[Count - SizeOf(crc)])^);
end;


{ TAesCfc }

procedure TAesCfc.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
  tmp: TAesBlock;
begin
  if Count = 0 then
    exit;
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) and
     (Count and AES_MOD = 0) then
    AesNiCfbCrcDecrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  {$ifdef USEAESNI64}
  if (Count and AES_MOD = 0) and
     fAesNiSse42 then
    case integer(fAes.KeyBits) of
      128:
        begin
          AesNiDecryptCfbCrc128(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
      256:
        begin
          AesNiDecryptCfbCrc256(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
    end;
  {$endif USEAESNI64}
  begin
    inherited; // set fIn,fOut
    for i := 1 to Count shr AES_SHIFT do
    begin
      tmp := fIn^; // fIn may be = fOut -> make copy
      crcblock(@fMac.encrypted, pointer(fIn));
      fAes.DoBlock(fAes, fIV, fIV); // fIV=AES(fIV)
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@fIV));
      fIV := tmp;
      crcblock(@fMac.plain, pointer(fOut));
      inc(fIn);
      inc(fOut);
    end;
    Count := Count and AES_MOD;
    if Count <> 0 then
    begin
      TrailerBytes(Count);
      with fMac do // includes trailing bytes to the plain crc
        PCardinal(@plain)^ := crc32c(PCardinal(@plain)^, pointer(fOut), Count);
    end;
  end;
end;

procedure TAesCfc.AfterCreate;
begin
  inherited AfterCreate;
  fAlgoMode := mCfc;
end;

procedure TAesCfc.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
begin
  if Count = 0 then
    exit;
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) and
     (Count and AES_MOD = 0) then
    AesNiCfbCrcEncrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  {$ifdef USEAESNI64}
  if (Count and AES_MOD = 0) and
     fAesNiSse42 then
     case integer(fAes.KeyBits) of
       128:
         begin
          AesNiEncryptCfbCrc128(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
       256:
         begin
          AesNiEncryptCfbCrc256(BufIn, BufOut, self, Count shr AES_SHIFT);
          exit;
        end;
     end;
  {$endif USEAESNI64}
  begin
    inherited; // set fIn,fOut
    for i := 1 to Count shr AES_SHIFT do
    begin
      fAes.DoBlock(fAes, fIV, fIV); // fIV=AES(fIV)
      crcblock(@fMac.plain, pointer(fIn)); // fOut may be = fIn
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@fIV));
      fIV := fOut^;
      crcblock(@fMac.encrypted, pointer(fOut));
      inc(fIn);
      inc(fOut);
    end;
    Count := Count and AES_MOD;
    if Count <> 0 then
    begin
      with fMac do // includes trailing bytes to the plain crc
        PCardinal(@plain)^ := crc32c(PCardinal(@plain)^, pointer(fIn), Count);
      TrailerBytes(Count);
    end;
  end;
end;


{ TAesSymCrc }

procedure TAesSymCrc.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  tmp: THash128;
begin
  if Count = 0 then
    exit;
  tmp := fMac.plain; // reverse to reuse the Encrypt() code
  fMac.plain := fMac.encrypted;
  fMac.encrypted := tmp;
  Encrypt(BufIn, BufOut, Count);
  tmp := fMac.plain; // restore
  fMac.plain := fMac.encrypted;
  fMac.encrypted := tmp;
end;


{ TAesOfc }

procedure TAesOfc.AfterCreate;
begin
  inherited AfterCreate;
  fAlgoMode := mOfc;
end;

procedure TAesOfc.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
begin
  if Count = 0 then
    exit;
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) and
     (Count and AES_MOD = 0) then
    AesNiOfbCrcEncrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  begin
    inherited Encrypt(BufIn, BufOut, Count); // set fIn,fOut
    for i := 1 to Count shr AES_SHIFT do
    begin
      fAes.DoBlock(fAes, fIV, fIV); // fIV=AES(fIV)
      crcblock(@fMac.plain, pointer(fIn)); // fOut may be = fIn
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@fIV));
      crcblock(@fMac.encrypted, pointer(fOut));
      inc(fIn);
      inc(fOut);
    end;
    Count := Count and AES_MOD;
    if Count <> 0 then
    begin
      with fMac do // includes trailing bytes to the plain crc
        PCardinal(@plain)^ := crc32c(PCardinal(@plain)^, pointer(fIn), Count);
      TrailerBytes(Count);
    end;
  end;
end;


{ TAesCtc }

procedure TAesCtc.AfterCreate;
begin
  inherited AfterCreate;
  fAlgoMode := mCtc;
end;

procedure TAesCtc.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
  tmp, iv: TAesBlock;
begin
  if Count = 0 then
    exit;
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) and
     (Count and AES_MOD = 0) then
    AesNiCtrCrcEncrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  {$ifdef USEAESNI64} // very fast x86_64 AES-NI asm with 8x interleave factor
  if (Count and AES_MOD = 0) and
     fAesNiSse42 then
    AesNiEncryptCtrCrc(BufIn, BufOut, Count, self)
  else
  {$endif USEAESNI64}
  begin
    inherited Encrypt(BufIn, BufOut, Count); // set fIn,fOut
    iv := fIV;
    for i := 1 to Count shr AES_SHIFT do
    begin
      crcblock(@fMac.plain, pointer(fIn)); // fOut may be = fIn
      fAes.DoBlock(fAes, iv, tmp{%H-}); // tmp=AES(fIV)
      inc(iv[15]);
      if iv[15] = 0 then // manual big-endian increment
        CtrNistCarryBigEndian(iv);
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@tmp));
      crcblock(@fMac.encrypted, pointer(fOut));
      inc(fIn);
      inc(fOut);
    end;
    fIV := iv;
    Count := Count and AES_MOD;
    if Count <> 0 then
    begin
      with fMac do // includes trailing bytes to the plain crc
        PCardinal(@plain)^ := crc32c(PCardinal(@plain)^, pointer(fIn), Count);
      TrailerBytes(Count);
    end;
  end;
end;


{ TAesOfb }

procedure TAesOfb.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  Encrypt(BufIn, BufOut, Count); // by definition
end;

procedure TAesOfb.AfterCreate;
begin
  inherited AfterCreate;
  fAlgoMode := mOfb;
end;

procedure TAesOfb.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
begin
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) then
    AesNiOfbEncrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  {$ifdef USEAESNI64}
  if Count and AES_MOD = 0 then
    fAes.DoBlocksOfb(@fIV, BufIn, BufOut, Count shr AES_SHIFT)
  else
  {$endif USEAESNI64}
  begin
    inherited; // set fIn,fOut
    for i := 1 to Count shr AES_SHIFT do
    begin
      fAes.DoBlock(fAes, fIV, fIV); // fIV=AES(fIV)
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@fIV));
      inc(fIn);
      inc(fOut);
    end;
    Count := Count and AES_MOD;
    if Count <> 0 then
      TrailerBytes(Count);
  end;
end;


{ TAesC64 }

procedure TAesC64.AfterCreate;
begin
  EncryptInit;
  fCTROffset := 7; // counter is in the lower 64 bits, nonce in the upper 64 bits
  fAlgoMode := mC64;
end;

function TAesC64.ComposeIV(Nonce, Counter: PAesBlock;
  NonceLen, CounterLen: integer; LSBCounter: boolean): boolean;
begin
  result := (NonceLen + CounterLen = 16) and
            (CounterLen > 0);
  if result then
    if LSBCounter then
    begin
      MoveFast(Nonce[0], fIV[0], NonceLen);
      MoveFast(Counter[0], fIV[NonceLen], CounterLen);
      fCTROffset := 15;
      fCTROffsetMin := 16 - CounterLen;
    end
    else
    begin
      MoveFast(Counter[0], fIV[0], CounterLen);
      MoveFast(Nonce[0], fIV[CounterLen], NonceLen);
      fCTROffset := CounterLen - 1;
      fCTROffsetMin := 0;
    end;
end;

function TAesC64.ComposeIV(const Nonce, Counter: TByteDynArray;
  LSBCounter: boolean): boolean;
begin
  result := ComposeIV(pointer(Nonce), pointer(Counter),
    length(Nonce), length(Counter), LSBCounter);
end;

procedure TAesC64.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
var
  i: cardinal;
  offs: PtrInt;
  tmp, iv: TAesBlock;
begin
  {$ifdef USEAESNI32}
  if Assigned(fAes.AesNi32) then
    AesNiCtrAnyEncrypt(self, BufIn, BufOut, Count)
  else
  {$endif USEAESNI32}
  begin
    inherited; // set fIn,fOut
    iv := fIV;
    for i := 1 to Count shr AES_SHIFT do
    begin
      fAes.DoBlock(fAes, iv, tmp{%H-}); // tmp=AES(fIV)
      offs := fCTROffset;
      inc(iv[offs]);
      if iv[offs] = 0 then // manual big-endian increment
        repeat
          dec(offs);
          inc(iv[offs]);
        until (iv[offs] <> 0) or
              (offs = fCTROffsetMin);
      XorBlock16(pointer(fIn), pointer(fOut), pointer(@tmp));
      inc(fIn);
      inc(fOut);
    end;
    fIV := iv;
    Count := Count and AES_MOD;
    if Count = 0 then
      exit;
    fAes.DoBlock(fAes, fIV, tmp);
    XorMemoryTrailer(pointer(fOut), pointer(fIn), @tmp, Count);
  end;
end;

procedure TAesC64.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  Encrypt(BufIn, BufOut, Count); // by definition
end;


{ TAesCtr }

procedure TAesCtr.AfterCreate;
begin
  EncryptInit;
  fCTROffset := 15; // counter covers 128-bit, as required by NIST specs
  fAlgoMode := mCtr;
end;

procedure TAesCtr.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  if Count <> 0 then
    if Count and AES_MOD = 0 then
      fAes.DoBlocksCtr(@fIV, BufIn, BufOut, Count shr AES_SHIFT)
    else
      // fallback to inherited TAesC64 code if our propertary padding is needed
      inherited Encrypt(BufIn, BufOut, Count);
end;


{ TAesGcmAbstract }

procedure TAesGcmAbstract.AfterCreate;
begin
  fIVUpdated := true;
  fAlgoMode := mGcm;
  if not AesGcmInit then
    ESynCrypto.RaiseUtf8('%.Create(keysize=%) failed', [self, fKeySize]);
end;

destructor TAesGcmAbstract.Destroy;
begin
  inherited Destroy;
  AesGcmDone;
  FillZero(fIV);
end;

function TAesGcmAbstract.Clone: TAesAbstract;
begin
  // we can just copy the main properties
  result := InternalCopy;
  AesGcmClone(TAesGcmAbstract(result));
end;

procedure TAesGcmAbstract.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  if fStarted <> stEnc then
  begin
    if fStarted = stDec then
      ESynCrypto.RaiseUtf8('Unexpected %.Encrypt', [self]);
    fStarted := stEnc;
    AesGcmReset; // caller should have set the IV
    if fAssociated <> '' then
      AesGcmAad(pointer(fAssociated), length(fAssociated));
  end;
  if (Count <> 0) and
     not AesGcmProcess(BufIn, BufOut, Count) then
    ESynCrypto.RaiseUtf8('%.Encrypt called after GCM final state', [self]);
end;

procedure TAesGcmAbstract.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  if fStarted <> stDec then
  begin
    if fStarted = stEnc then
      ESynCrypto.RaiseUtf8('Unexpected %.Decrypt', [self]);
    fStarted := stDec;
    AesGcmReset; // caller should have set the IV
    if fAssociated <> '' then
      AesGcmAad(pointer(fAssociated), length(fAssociated));
  end;
  if (Count <> 0) and
     not AesGcmProcess(BufIn, BufOut, Count) then
    ESynCrypto.RaiseUtf8('%.Decrypt called after GCM final state', [self]);
end;

function TAesGcmAbstract.MacSetNonce(DoEncrypt: boolean;
  const RandomNonce: THash256; const Associated: RawByteString): boolean;
begin
  result := false; // should be called before Encrypt/Decrypt
  if fStarted <> stNone then
    exit;
  // RandomNonce is ignored since not used during AES-GCM GMAC computation
  fAssociated := Associated;
  result := true;
end;

function TAesGcmAbstract.MacEncryptGetTag(out EncryptMac: THash256): boolean;
begin
  if fStarted <> stEnc then
    result := false // should be called after Encrypt
  else
  begin
    // a 128-bit GMAC was computed during Encrypt/AesGcmProcess
    FillZero(THash256Rec(EncryptMac).Hi); // upper 128-bit are not used
    result := AesGcmFinal(THash256Rec(EncryptMac).Lo);
  end;
end;

function TAesGcmAbstract.MacDecryptCheckTag(const DecryptMac: THash256): boolean;
begin
  if fStarted <> stDec then
    result := false // should be called after Decrypt
  else
    // validate the GMAC with the supplied lower 128-bit
    result := AesGcmFinal(PAesBlock(@THash256Rec(DecryptMac).Lo)^);
end;

function TAesGcmAbstract.MacCheckError(Encrypted: pointer; Count: cardinal): boolean;
begin
  result := true; // AES-GCM is a one-pass algorithm -> GMAC is checked later
end;

function TAesGcmAbstract.MacAndCrypt(const Data: RawByteString;
  Encrypt, IVAtBeginning: boolean; const Associated: RawByteString;
  EndingSize: cardinal): RawByteString;
var
  l: PtrInt;
begin
  l := length(Data);
  FastNewRawByteString(result, l + SizeOf(TAesBlock) * 3 + PtrInt(EndingSize));
  l := AesGcmBuffer(pointer(Data), pointer(result), l, length(result),
    Encrypt, IVAtBeginning, Associated);
  if l < 0 then
    FastAssignNew(result) // error
  else
    FakeSetLength(result, l + PtrInt(EndingSize));
end;

function TAesGcmAbstract.AesGcmBuffer(Input, Output: pointer;
  InputLen, OutputMax: PtrInt; Encrypt, IVAtBeginning: boolean;
  const Associated: RawByteString): PtrInt;
var
  enclen, ivsize, padding: PtrInt;
begin
  result := -1; // indicates error
  if (fStarted <> stNone) or
     ((Input = nil) and (InputLen <> 0)) or
     (Output = nil) then
    exit;
  fAssociated := Associated; // see TAesGcmAbstract.MacAndCrypt()
  if Encrypt then
  begin
    enclen := EncryptPkcs7Length(InputLen, IVAtBeginning);
    if (enclen + SizeOf(TAesBlock) <= OutputMax) and
       EncryptPkcs7Buffer(Input, Output, InputLen, enclen, IVAtBeginning) and
       AesGcmFinal(PAesBlock(@PByteArray(Output)^[enclen])^) then
      result := enclen + SizeOf(TAesBlock);
  end
  else
  begin
    dec(InputLen, SizeOf(TAesBlock));
    enclen := InputLen;
    if not DecryptPkcs7Len(InputLen, ivsize, Input, IVAtBeginning, false) or
       (InputLen > OutputMax) then
      exit;
    Decrypt(@PByteArray(Input)[ivsize], Output, InputLen);
    padding := CheckPadding(@PByteArray(Output)^[InputLen - 1]);
    if AesGcmFinal(PAesBlock(@PByteArray(Input)^[enclen])^) and
       (padding <> 0) then
      result := InputLen - padding; // may be 0
  end;
end;


{ TAesGcm }

function TAesGcm.AesGcmInit: boolean;
begin
  result := fGcm.Init(fKey, fKeySize, true);
end;

procedure TAesGcm.AesGcmClone(another: TAesGcmAbstract);
begin
  fGcm.Clone(@(another as TAesGcm).fGcm);
end;

procedure TAesGcm.AesGcmDone;
begin
  fGcm.Done;
end;

procedure TAesGcm.AesGcmReset;
begin
  fGcm.Reset(@fIV, CTR_POS);
end;

function TAesGcm.AesGcmProcess(BufIn, BufOut: pointer; Count: cardinal): boolean;
begin
  if fStarted = stEnc then
    result := fGcm.Encrypt(BufIn, BufOut, Count)
  else
    result := fGcm.Decrypt(BufIn, BufOut, Count);
end;

procedure TAesGcm.AesGcmAad(Buf: pointer; Len: integer);
begin
  if Len <> 0 then
    if (Len < 0) or
       (Buf = nil) or
       (fStarted = stNone) or
       not fGcm.Add_AAD(Buf, Len) then
      ESynCrypto.RaiseUtf8('%.AesGcmAad: invalid AAD or GCM state', [self]);
end;
function TAesGcm.AesGcmFinal(var Tag: TAesBlock; TagLen: integer): boolean;
var
  decoded: THash128Rec;
begin
  result := false;
  if (fStarted = stNone) or
     (cardinal(TagLen) > 16) then
    exit;
  fGcm.Final(decoded.b, {andDone=}false);
  case fStarted of
    stEnc:
      begin
        FillZero(Tag);
        MoveFast(decoded.b, Tag, TagLen);
        result := true;
      end;
    stDec:
      result := IsEqual(decoded.b, Tag, TagLen);
  end;
  fStarted := stNone; // allow reuse of this fGcm instance
end;


{ TAesPkcs7Abstract }

var
  AesModeIvUpdated: TAesAbstractClasses; // IVUpdated=true -> chain En/Decrypt

function AesIvUpdatedCreate(aesMode: TAesMode;
  const key; keySizeBits: cardinal; iv: PAesBlock): TAesAbstract;
begin
  if AesModeIvUpdated[aesMode] = nil then
    AesModeIvUpdated[aesMode] := TAesFast[aesMode]; // first try the fastest
  result := AesModeIvUpdated[aesMode].Create(key, keySizeBits, iv);
  if not result.IVUpdated then // requires sequencial Encrypt/Decrypt() calls
  begin
    result.Free;
    AesModeIvUpdated[aesMode] := TAesInternal[aesMode]; // our code sets the IV
    result := TAesInternal[aesMode].Create(key, keySizeBits, iv); // fallback once
  end;
end;

constructor TAesPkcs7Abstract.Create(aStream: TStream; const key;
  keySizeBits: cardinal; aesMode: TAesMode; IV: PAesBlock; bufferSize: integer);
begin
  if not (aesMode in AES_PKCS7WRITER) then
    RaiseStreamError(self, ToText(aesMode)^);
  dec(bufferSize, bufferSize and AES_MOD); // fBuf[] have full AES blocks
  if (aStream = nil) or
     (bufferSize < 1024) then
    RaiseStreamError(self, 'Create');
  fBufAvailable := bufferSize;
  fStream := aStream;
  fAes := AesIvUpdatedCreate(aesMode, key, keySizeBits, IV);
end;

const
  TAESPKCS7WRITER_SALT = 'saltDefaultC1F942D';

constructor TAesPkcs7Abstract.Create(aStream: TStream; const password: RawUtf8;
  const salt: RawByteString; rounds: cardinal; aesMode: TAesMode;
  bufferSize: integer);
var
  dig: THash256Rec;
begin
  Pbkdf2HmacSha256(password, salt, rounds, dig.b, TAESPKCS7WRITER_SALT);
  Create(aStream, dig.Lo, 128, aesMode, @dig.Hi, bufferSize);
  FillZero(dig.b);
end;

destructor TAesPkcs7Abstract.Destroy;
begin
  inherited Destroy;
  fAes.Free;
end;


{ TAesPkcs7Writer }

constructor TAesPkcs7Writer.Create(outStream: TStream; const key;
  keySizeBits: cardinal; aesMode: TAesMode; IV: PAesBlock; bufferSize: integer);
begin
  inherited Create(outStream, key, keySizeBits, aesMode, IV, bufferSize);
  SetLength(fBuf, fBufAvailable + SizeOf(TAesBlock)); // space for padding
  if IV <> nil then
    exit; // IV supplied by caller: don't include here
  Random128(@fAes.fIV); // unpredictable
  fStream.WriteBuffer(fAes.fIV, SizeOf(fAes.fIV)); // stream starts with IV
end;

destructor TAesPkcs7Writer.Destroy;
begin
  if fBuf <> '' then
    Finish;
  inherited Destroy;
end;

function TAesPkcs7Writer.Write(const Buffer; Count: Longint): Longint;
var
  chunk: integer;
begin
  if fBuf = '' then
    RaiseStreamError(self, 'Write: no buffer');
  result := 0;
  repeat
    chunk := fBufAvailable;
    if chunk > Count then
      chunk := Count;
    if chunk <> 0 then
    begin
      MoveFast(PByteArray(@Buffer)[result], PByteArray(fBuf)[fBufPos], chunk);
      inc(result, chunk);
      inc(fPosition, chunk);
      inc(fSize, chunk);
      inc(fBufPos, chunk);
      dec(fBufAvailable, chunk);
      dec(Count, chunk);
    end;
    if fBufAvailable = 0 then
    begin
      if fBufPos and AES_MOD <> 0 then
        RaiseStreamError(self, 'Write: modulo');
      fAes.Encrypt(pointer(fBuf), pointer(fBuf), fBufPos); // full AES blocks
      fStream.WriteBuffer(pointer(fBuf)^, fBufPos);
      fBufPos := 0;
      fBufAvailable := length(fBuf) - SizeOf(TAesBlock); // for PKCS7 padding
    end;
  until Count = 0;
end;

procedure TAesPkcs7Writer.Finish;
var
  padding: integer;
begin
  if fBuf = '' then
    RaiseStreamError(self, 'Finish: twice');
  padding := SizeOf(TAesBlock) - (fBufPos and AES_MOD); // PKCS7 padding
  FillcharFast(PByteArray(fBuf)^[fBufPos], padding, padding);
  inc(padding, fBufPos); // now we can encrypt as full AES blocks
  fAes.Encrypt(pointer(fBuf), pointer(fBuf), padding);
  fStream.WriteBuffer(pointer(fBuf)^, padding);
  Finalize(fBuf); // allow Finish once
end;


{ TAesPkcs7Reader }

constructor TAesPkcs7Reader.Create(inStream: TStream; const key;
  keySizeBits: cardinal; aesMode: TAesMode; IV: PAesBlock; bufferSize: integer);
begin
  fStreamSize := inStream.Size; // including padding bytes
  fSize := fStreamSize; // guess +/- 15 bytes
  inherited Create(inStream, key, keySizeBits, aesMode, IV, bufferSize);
  if (fStreamSize and AES_MOD <> 0) or
     (fStreamSize < SizeOf(TAesBlock)) then
    RaiseStreamError(self, 'Create: invalid size');
  SetLength(fBuf, fBufAvailable);
  fBufAvailable := 0;
  if IV = nil then // not supplied by caller
  begin
    inStream.ReadBuffer(fAes.fIV, SizeOf(fAes.IV)); // stream starts with IV
    dec(fStreamSize, SizeOf(fAes.IV));
    if fStreamSize < SizeOf(TAesBlock) then
      RaiseStreamError(self, 'Create: invalid size after IV');
  end;
end;

function TAesPkcs7Reader.Read(var Buffer; Count: Longint): Longint;
var
  chunk, padding, max: integer;
begin
  result := 0;
  if Count > fStreamSize then
    Count := fStreamSize;
  if Count <= 0 then
    exit;
  // now Count is the number of bytes available
  repeat
    if fBufAvailable = 0 then
    begin
      // we need to read and decode input stream into fBuf[]
      fBufPos := 0;
      fBufAvailable := 0;
      max := length(fBuf);
      repeat
        chunk := fStream.Read(PByteArray(fBuf)[fBufAvailable], max);
        if chunk <= 0 then
          break;
        inc(fBufAvailable, chunk); // may need several Read() calls
        dec(max, chunk);
      until max = 0;
      if fBufAvailable = 0 then
        break;
      if fBufAvailable and AES_MOD <> 0 then
        RaiseStreamError(self, 'Read: invalid size modulo');
      fAes.Decrypt(pointer(fBuf), pointer(fBuf), fBufAvailable);
      if fBufAvailable >= fStreamSize then
      begin
        // last 16 bytes includes PKCS7 padding -> decode
        padding := PByteArray(fBuf)[fBufAvailable - 1];
        if (padding = 0) or
           (padding > SizeOf(TAesBlock)) then
          RaiseStreamError(self, 'Read: invalid padding');
        dec(fBufAvailable, padding);
        dec(fSize, padding); // refine stream size
      end;
    end;
    // read next possible chunk from fBuf[]
    chunk := fBufAvailable;
    if chunk > Count then
      chunk := Count;
    if chunk = 0 then
      break;
    MoveFast(PByteArray(fBuf)[fBufPos], PByteArray(@Buffer)[result], chunk);
    inc(result, chunk);
    inc(fPosition, chunk);
    inc(fBufPos, chunk);
    dec(fBufAvailable, chunk);
    dec(fStreamSize, chunk);
    dec(Count, chunk);
  until Count = 0;
end;


function AesPkcs7(const src: RawByteString; encrypt: boolean; const key;
  keySizeBits: cardinal; aesMode: TAesMode; IV: PAesBlock): RawByteString;
var
  aes: TAesAbstract;
begin
  if src = '' then
    FastAssignNew(result)
  else
  begin
    aes := TAesFast[aesMode].Create(key, keySizeBits);
    try
      if IV <> nil then
        aes.IV := IV^;
      if encrypt then
        result := aes.EncryptPkcs7(src, IV = nil)
      else
        result := aes.DecryptPkcs7(src, IV = nil, {raiseexc=}false);
    finally
      aes.Free;
    end;
  end;
end;

function AesPkcs7(const src: RawByteString; encrypt: boolean;
  const password: RawUtf8; const salt: RawByteString; rounds: cardinal;
  aesMode: TAesMode): RawByteString;
var
  dig: THash256Rec; // see AesPkcs7File() and TAesPkcs7Abstract.Create overload
begin
  Pbkdf2HmacSha256(password, salt, rounds, dig.b, TAESPKCS7WRITER_SALT);
  try
    result := AesPkcs7(src, encrypt, dig.Lo, 128, aesMode, @dig.Hi);
  finally
    FillZero(dig.b);
  end;
end;

function AesPkcs7File(const src, dst: TFileName; encrypt: boolean; const key;
  keySizeBits: cardinal; aesMode: TAesMode; IV: PAesBlock): Int64;
var
  fn: TFileName;
  s, d: THandleStream;
  siz: Int64;
  aes: TAesPkcs7Abstract;
begin
  siz := FileSize(src);
  if siz <= 0 then
    ESynCrypto.RaiseUtf8('AesPkcs7File: no %', [src]);
  if siz > 1 shl 20 then
    siz := 1 shl 20
  else
    inc(siz, 512); // allocate what we need for a small file < 1MB
  fn := dst;
  if dst = src then
  begin
    fn := dst + '.partial'; // allow in-place replacement
    if FileExists(fn) then
      ESynCrypto.RaiseUtf8('AesPkcs7File: already existing %', [fn]);
  end;
  try
    s := TFileStreamEx.Create(src, fmOpenReadShared);
    try
      d := TFileStreamEx.Create(fn, fmCreate);
      try
        if encrypt then
        begin
          aes := TAesPkcs7Writer.Create(d, key, keySizeBits, aesMode, IV, siz);
          try
            result := StreamCopyUntilEnd(s, aes);
            TAesPkcs7Writer(aes).Finish; // write padding
          finally
            aes.Free;
          end;
        end
        else
        begin
          aes := TAesPkcs7Reader.Create(s, key, keySizeBits, aesMode, IV, siz);
          try
            result := StreamCopyUntilEnd(aes, d); // d.CopyFrom(aes, 0) fails on Delphi
          finally
            aes.Free;
          end;
        end;
      finally
        d.Free;
      end;
      FileSetDateFrom(fn, s.Handle); // copy original file date
    finally
      s.Free;
    end;
    if dst = src then // in-place replacement from .partial file
      if not DeleteFile(dst) or
         not RenameFile(fn, dst) then
        ESynCrypto.RaiseUtf8('AesPkcs7File: error renaming %', [fn]);
  except
    if fn <> dst then
      DeleteFile(fn); // remove any remaining .partial file on error
    raise;
  end;
end;

function AesPkcs7File(const src, dst: TFileName; encrypt: boolean;
  const password: RawUtf8; const salt: RawByteString; rounds: cardinal;
  aesMode: TAesMode): Int64;
var
  dig: THash256Rec; // see TAesPkcs7Abstract.Create() overload
begin
  Pbkdf2HmacSha256(password, salt, rounds, dig.b, TAESPKCS7WRITER_SALT);
  try
    result := AesPkcs7File(src, dst, encrypt, dig.Lo, 128, aesMode, @dig.Hi);
  finally
    FillZero(dig.b);
  end;
end;

function ToText(algo: TAesMode): PShortString;
begin
  result := GetEnumName(TypeInfo(TAesMode), ord(algo));
end;

const
  AESMODE_TXT: array[TAesMode] of TTemp4 = (
    'ecb', 'cbc', 'cfb', 'ofb', 'c64', 'ctr', 'cfc', 'ofc', 'ctc', 'gcm');

procedure AesAlgoNameEncode(Mode: TAesMode; KeyBits: integer;
  out Result: TShort15);
begin
  if ValidAesKeyBits(KeyBits) then
  begin
    Result[0] := #11;
    PCardinal(@Result[1])^ := AES_LO + ord('-') shl 24;
    PCardinal(@Result[5])^ := UINT_999[KeyBits].TextLo;
    Result[8] := '-'; // UINT_999[] put a #0 there
    PCardinal(@Result[9])^ := PCardinal(@AESMODE_TXT[Mode])^;
  end
  else
    PCardinal(@Result)^ := 0;
end;

function AesAlgoNameEncode(Mode: TAesMode; KeyBits: integer): RawUtf8;
var
  tmp: TShort15;
begin
  AesAlgoNameEncode(Mode, KeyBits, tmp);
  FastSetString(result, @tmp[1], ord(tmp[0]));
end;

function AesAlgoNameDecode(AesAlgoName: PUtf8Char;
  out Mode: TAesMode; out KeyBits: integer): boolean;
var
  i: integer;
  tab: PByteArray;
begin
  result := false;
  if (AesAlgoName = nil) or
     (PCardinal(AesAlgoName)^ and $ffdfdfdf <> AES_HI + ord('-') shl 24) then
    exit;
  case PCardinal(AesAlgoName + 4)^ of
    ord('1') + ord('2') shl 8 + ord('8') shl 16 + ord('-') shl 24:
      KeyBits := 128;
    ord('1') + ord('9') shl 8 + ord('2') shl 16 + ord('-') shl 24:
      KeyBits := 192;
    ord('2') + ord('5') shl 8 + ord('6') shl 16 + ord('-') shl 24:
      KeyBits := 256;
  else
    exit;
  end;
  tab := @NormToLowerAnsi7Byte;
  i := IntegerScanIndex(@AESMODE_TXT, length(AESMODE_TXT),
         cardinal(tab[ord(AesAlgoName[8])]) +
         cardinal(tab[ord(AesAlgoName[9])]) shl 8 +
         cardinal(tab[ord(AesAlgoName[10])]) shl 16);
  if i < 0 then
    exit;
  Mode := TAesMode(i);
  result := true;
end;

function AesAlgoNameDecode(const AesAlgoName: RawUtf8;
  out KeyBits: integer): TAesAbstractClass;
var
  mode: TAesMode;
begin
  if (length(AesAlgoName) <> 11) or
     not AesAlgoNameDecode(pointer(AesAlgoName), mode, KeyBits) then
    result := nil
  else
    result := TAesFast[mode];
end;


{$ifndef PUREMORMOT2}

var
  /// the encryption key used by CompressShaAes() global function
  // - the key is global to the whole process
  // - use CompressShaAesSetKey() procedure to set this Key from text
  CompressShaAesKey: TSha256Digest;

procedure CompressShaAesSetKey(const Key: RawByteString;
  AesClass: TAesAbstractClass);
begin
  if Key = '' then
    FillZero(CompressShaAesKey)
  else
    Sha256Weak(Key, CompressShaAesKey);
end;

function CompressShaAes(var Data: RawByteString; Compress: boolean;
  MaxSize: PtrUInt): RawUtf8;
begin
  if (Data <> '') and
     (CompressShaAesClass <> nil) then
    with CompressShaAesClass.Create(CompressShaAesKey, 256) do
    try
      if Compress then
      begin
        CompressSynLZ(Data, true);
        Data := EncryptPkcs7(Data, true);
      end
      else
      begin
        Data := DecryptPkcs7(Data, {ivatbeg=}true, {raiseexc=}true);
        CompressSynLZ(Data, false, MaxSize); // raise exception on invalid input
      end;
    finally
      Free;
    end;
  result := 'synshaaes'; // mark success
end;

{$endif PUREMORMOT2}



{ ************* AES-256 Cryptographic Pseudorandom Number Generator (CSPRNG) }

procedure AFDiffusion(buf, rnd: pointer; size: cardinal);
var
  sha: TSha256;
  dig: TSha256Digest;
  last: cardinal;
  i: integer;
begin
  XorMemory(buf, rnd, size);
  sha.Init;
  last := size div SizeOf(dig);
  for i := 0 to last - 1 do
  begin
    sha.UpdateBigEndian(i); // host byte order independent (as in TKS1/LUKS)
    sha.Update(buf, SizeOf(dig));
    sha.Final(PSha256Digest(buf)^); // shuffle each 32-byte block via SHA-256
    inc(PSha256Digest(buf));
  end;
  dec(size, last * SizeOf(dig));
  if size = 0 then
    exit;
  sha.UpdateBigEndian(last);
  sha.Update(buf, size);
  sha.Final(dig);
  MoveFast(dig, buf^, size); // shuffle trailing 1..31 bytes
end;


{ TAesLocked }

destructor TAesLocked.Destroy;
begin
  inherited Destroy;
  fAes.Done; // anti-forensic: fill AES buffer with 0
end;


{ TAesPrngAbstract }

class function TAesPrngAbstract.IsAvailable: boolean;
begin
  result := true;
end;

procedure TAesPrngAbstract.FillRandom(out Block: TAesBlock);
begin
  FillRandom(@Block, SizeOf(Block));
end;

procedure TAesPrngAbstract.FillRandom(out Buffer: THash256);
begin
  FillRandom(@Buffer, SizeOf(Buffer));
end;

function TAesPrngAbstract.FillRandom(Len: integer): RawByteString;
begin
  FillRandomVar(result, Len);
end;

procedure TAesPrngAbstract.FillRandomVar(var Buffer: RawByteString; Len: integer);
begin
  FillZero(Buffer);
  FillRandom(FastNewRawByteString(Buffer, Len), Len);
end;

function TAesPrngAbstract.FillRandomBytes(Len: integer): TBytes;
begin
  if Len <> length(result) then
    result := nil;
  SetLength(result, Len);
  FillRandom(pointer(result), Len);
end;

procedure TAesPrngAbstract.FillRandomNotZero(Buffer: pointer; Len: PtrInt);
var
  rnd: TAesBlock;
  rndavail, i, rounds: PtrInt;
  p: PByte;
begin
  if (Buffer = nil) or
     (Len <= 0) then
    exit;
  FillRandom(Buffer, Len);
  rndavail := 0;
  p := pointer(Buffer);
  for i := 1 to Len do
  begin
    rounds := 0;
    while p^ = 0 do
    begin
      if rndavail = 0 then
      begin
        FillRandom(rnd);
        rndavail := 16;
        inc(rounds);
        if rounds = 5 then
          break; // avoid infinite loops
      end;
      dec(rndavail);
      p^ := rnd[rndavail];
    end;
    inc(p);
  end;
  FillZero(rnd);
  if ByteScanIndex(Buffer, Len, 0) >= 0 then // paranoid
    ESynCrypto.RaiseUtf8('%.FillRandomNotZero failure', [self]);
end;

function TAesPrngAbstract.FillRandomTrusted(Len: PtrInt): RawByteString;
var
  p: pointer;
  fromsys: boolean;
begin
  p := FastNewRawByteString(result, Len);
  if Len <= 0 then
    exit;
  fromsys := FillSystemRandom(p, Len, {mayblock=}true);
  {$ifdef ASMINTEL} // claims to be NIST SP 800-90A and FIPS 140-2 compliant
  if cfRAND in CpuFeatures then
  begin
    if not fromsys then
      FillRandom(p, Len);   // fallback to our CSPRNG as padding
    RdRand32(p, Len shr 2); // xor compliant HW CPU rdrand
    exit;                   // we estimate we got enough randomness
  end;
  {$endif ASMINTEL}
  if not fromsys then
    FillZero(result);        // no strong enough CSPRNG available
end;

function TAesPrngAbstract.FillRandomHex(Len: integer): RawUtf8;
var
  bin: pointer;
begin
  bin := @PByteArray(FastSetString(result, Len * 2))[Len];
  if Len = 0 then
    exit;
  FillRandom(bin, Len);
  BinToHexLower(bin, pointer(result), Len);
end;

procedure TAesPrngAbstract.FillGuid(out Guid: TGuid);
begin
  FillRandom(PAesBlock(@Guid)^);
  MakeRandomGuid(@Guid);
end;

procedure TAesPrngAbstract.XorRandom(Buffer: pointer; Len: PtrInt);
var
  tmp: TBuffer8K;
  n, wipe: PtrInt;
begin
  wipe := MinPtrInt(SizeOf(tmp), Len);
  while Len > 0 do
  begin
    n := MinPtrInt(SizeOf(tmp), Len);
    FillRandom(@tmp, n);
    XorMemory(Buffer, @tmp, n);
    inc(PByte(Buffer), n);
    dec(Len, n);
  end;
  FillCharFast(tmp, wipe, 0); // avoid leaking the secret on the stack
end;

function TAesPrngAbstract.Random32: cardinal;
var
  block: THash128Rec;
begin
  FillRandom(block.b);
  result := block.c0; // no need to XOR with c1, c2, c3 for a permutation algo
  block.L := 0;
end;

function TAesPrngAbstract.Random32(max: cardinal): cardinal;
begin
  result := (QWord(Random32) * max) shr 32;
end;

function TAesPrngAbstract.Random64: QWord;
var
  block: THash128Rec;
begin
  FillRandom(block.b);
  result := block.L; // no need to XOR with block.H
  block.L := 0;
end;

function TAesPrngAbstract.RandomExt: TSynExtended;
var
  block: THash128;
begin
  FillRandom(block);
  result := Hash128ToExt(@block);
end;

function TAesPrngAbstract.RandomDouble: double;
var
  block: THash128;
begin
  FillRandom(block);
  result := Hash128ToDouble(@block);
end;

function TAesPrngAbstract.RandomDateTime: TDateTime;
begin
  result := 38000 + Int64(Random32) / (maxInt shr 12);
end;

function MakeStrongPassWord(var Rnd: SpiUtf8; Iteration: PInteger): boolean;
const
  CHARS: array[0..127] of AnsiChar =
    'abcdefghijklmnopqrstuvwxyzABCDEFGH[JKLMN0PQRSTUVWXYZ0123456789' +
    ':bcd.fgh(jklmn)pqrst?vwx_z+BCD%FGH!JKLMN/PQRST@VWX#Z$.:()?%!,;*/]#';
var
  i: integer;
  haspunct: boolean;
  P: PAnsiChar;
begin
  result := true;
  if Rnd = '' then
    exit;
  haspunct := false;
  P := UniqueRawUtf8(RawUtf8(Rnd)); // Rnd is likely to have been just allocated
  for i := 1 to length(Rnd) do
  begin
    P^ := CHARS[ord(P^) and 127];
    if not haspunct and
       not (tcWord in TEXT_BYTES[ord(P^)]) then // not 0..9 a..z A..Z
      haspunct := true;
    inc(P);
  end;
  FakeCodePage(RawByteString(Rnd), CP_UTF8);
  if length(Rnd) > 4 then
    result := haspunct and (not (IsUpper(Rnd) or IsLower(Rnd)));
  if Assigned(Iteration) and
     not result then
    if Iteration^ = 128 then // never loop forever
      ESynCrypto.RaiseU('MakeStrongPassword failure: weak PRNG')
    else
      inc(Iteration^);
end;

function TAesPrngAbstract.RandomPassword(Len: integer): SpiUtf8;
var
  c: integer;
begin
  c := 0;
  repeat
    FillRandomVar(RawByteString(result), Len);
  until MakeStrongPassword(result, @c);
end;

function TAesPrngAbstract.RandomSalt(var bin, b64: RawByteString;
  defsiz: integer; const salt: RawUtf8; enc: PChar64; dec: PAnsiCharDec): boolean;
begin
  result := true;
  if salt = '' then
  begin
    if defsiz = 0 then
      defsiz := 16; // 128-bit is the common salt size in proper cryptography
    bin := TAesPrng.Fill(defsiz); // from CSPRNG
    b64 := BinToBase64uri(bin, enc);
  end
  else if (dec <> nil) and
          Base64uriToBin(pointer(salt), length(salt), bin, dec) then
    b64 := salt
  else
    result := false;
end;

procedure TAesPrngAbstract.Seed;
begin
  // do nothing
end;

function TAesPrngAbstract.AFSplit(const Buffer;
  BufferBytes, StripesCount: integer): RawByteString;
var
  dst: pointer;
  tmp: TBytes;
  i: integer;
begin
  FastAssignNew(result);
  if (self = nil) or
     (BufferBytes <= 0) then
    exit;
  dst := FastNewString(BufferBytes * (StripesCount + 1));
  pointer(result) := dst;
  SetLength(tmp, BufferBytes); // filled with zeros
  for i := 1 to StripesCount do
  begin
    FillRandom(dst, BufferBytes);                // each stripe is random
    AFDiffusion(pointer(tmp), dst, BufferBytes); // TKS1 SHA-256 accumulation
    inc(PByte(dst), BufferBytes);
  end;
  XorMemory(dst, @Buffer, pointer(tmp), BufferBytes); // to final stripe
  FillZero(tmp);
end;

function TAesPrngAbstract.AFSplit(const Buffer: RawByteString;
  StripesCount: integer): RawByteString;
begin
  result := AFSplit(pointer(Buffer)^, length(Buffer), StripesCount);
end;

class function TAesPrngAbstract.AFUnsplit(const Split: RawByteString;
  out Buffer; BufferBytes: integer): boolean;
var
  len, unsplit, i: cardinal;
  src: pointer;
  tmp: TBytes;
begin
  len := length(Split);
  unsplit := len div cardinal(BufferBytes);
  result := (len <> 0) and
            (unsplit * cardinal(BufferBytes) = len);
  if not result then
    exit;
  src := pointer(Split);
  SetLength(tmp, BufferBytes); // // filled with zeros
  for i := 2 to unsplit do
  begin
    AFDiffusion(pointer(tmp), src, BufferBytes); // TKS1 SHA-256 accumulation
    inc(PByte(src), BufferBytes);                // next stripe
  end;
  XorMemory(@Buffer, src, pointer(tmp), BufferBytes); // from final stripe
  FillZero(tmp);
end;

class function TAesPrngAbstract.AFUnsplit(const Split: RawByteString;
  StripesCount: integer): RawByteString;
var
  len, unsplit: cardinal;
begin
  FastAssignNew(result);
  len := length(Split);
  inc(StripesCount);
  unsplit := len div cardinal(StripesCount);
  if (len = 0) or
     (unsplit * cardinal(StripesCount) <> len) then
    exit;
  pointer(result) := FastNewString(unsplit);
  if not AFUnsplit(Split, pointer(result)^, unsplit) then
    FastAssignNew(result);
end;

class procedure TAesPrngAbstract.Fill(Buffer: pointer; Len: integer);
begin
  Main.FillRandom(Buffer, Len);
end;

class procedure TAesPrngAbstract.Fill(out Block: TAesBlock);
begin
  Main.FillRandom(Block);
end;

class procedure TAesPrngAbstract.Fill(out Block: THash256);
begin
  Main.FillRandom(Block);
end;

class function TAesPrngAbstract.Fill(Len: integer): RawByteString;
begin
  Main.FillRandomVar(result, Len);
end;

class function TAesPrngAbstract.Bytes(Len: integer): TBytes;
begin
  result := Main.FillRandomBytes(Len);
end;

class procedure TAesPrngAbstract.GetEntropy(var Buffer: RawByteString; Len: integer;
  Source: TAesPrngGetEntropySource; const AppNonce: RawByteString);
begin
  FillZero(Buffer);
  if Len > 0 then
    GetEntropy(FastNewRawByteString(Buffer, Len), Len, Source, AppNonce);
end;

function ToText(s: TAesPrngGetEntropySource): PShortString;
begin
  result := GetEnumName(TypeInfo(TAesPrngGetEntropySource), ord(s));
end;

var
  _EntropyChainSafe: TLightLock;
  _EntropyChain: THash256Rec; // 256-bit secret chaining for forward security

class procedure TAesPrngAbstract.GetEntropy(Dest: pointer; Len: integer;
  Source: TAesPrngGetEntropySource; const AppNonce: RawByteString);
var
  data: THash512Rec;
  sha3: TSha3;
  fromsys: boolean;
  tmp: TSynTempBuffer; // for SHAKE-256 output
begin
  if Len <= 0 then
    exit;
  // fill Dest with Len bytes of official "system" entropy
  if Source <> gesUserOnly then
  begin
    fromsys := FillSystemRandom(Dest, Len, Source = gesSystemOnlyMayBlock);
    if Source in [gesSystemOnly, gesSystemOnlyMayBlock] then
      if fromsys then
        exit // enough for some usecases
      else
        ESynCrypto.RaiseUtf8('%.GetEntropy(%) OS API failure',
          [self, ToText(Source)^]);
  end;
  // XOR with Len bytes of "userland" entropy
  sha3.Init(SHAKE_256); // SHA-3 in XOF mode for variable-length output
  try
    // 128-bit system/process information used as salt/padding
    sha3.Update(@Executable.Hash, SizeOf(Executable.Hash));
    // 512-bit of mormot.core.base startup entropy
    sha3.Update(@BaseEntropy, SizeOf(BaseEntropy));
    // 256-bit of mormot.core.os randomness state with strong forward secrecy
    sha3.Update(@SystemEntropy, SizeOf(SystemEntropy));
    // 512-bit from the optional OpenSSL random generator
    FillZero(data.b);
    if Assigned(OpenSslRandBytes) then
      if OpenSslRandBytes(@data, SizeOf(data)) = 1 then
        sha3.Update(@data, SizeOf(data))
      else
        FillZero(data.b); // RAND_bytes failed: do not claim fresh provider data
    if Source <> gesSystemFast then // bypass this slow function by default
    begin
      // 512-bit of low-level Operating System current state from mormot.core.os
      XorOSEntropy(data); // detailed system cpu and memory info + system random
      sha3.Update(@data, SizeOf(data));
    end;
    // 512-bit from mormot.core.base _Fill256FromOs + RdRand/Rdtsc + threadid
    XorEntropy(data);
    sha3.Update(@data, SizeOf(data));
    // append the supplied nonce (library name by default) as domain separation
    sha3.Update(AppNonce);
    // thread-safe 256-bit state ratcheting
    _EntropyChainSafe.Lock;
    try
      // ensure proper initialization from OS e.g. for gesUserOnly mode
      if _EntropyChain.d0 = 0 then
        FillSystemRandom(@_EntropyChain, SizeOf(_EntropyChain), {block=}false);
      // 256-bit hash of previous state
      sha3.Update(@_EntropyChain, SizeOf(_EntropyChain));
      // perfect forward secrecy by squeezing next seed chain from SHAKE-256
      sha3.Final(_EntropyChain.b, {NoInit=}true);
    finally
      _EntropyChainSafe.UnLock;
    end;
    // squeeze Len bytes of SHAKE-256 output as "userland" entropy
    if Source = gesUserOnly then
    begin
      sha3.Final(Dest, {bits=}Len shl 3, {NoInit=}true); // direct expand
      exit;
    end;
    sha3.Final(tmp.Init(Len), {bits=}Len shl 3, {NoInit=}true);
    XorMemory(Dest, tmp.buf, Len); // returns "system" XOR "userland"
    FillZero(tmp.buf^, Len);
    tmp.Done;
  finally
    sha3.Done;
    FillZero(data.b);
  end;
end;


{ TAesPrng }

constructor TAesPrng.Create;
begin
  inherited Create;                     // initialize an associated TOSLightLock
  fSeedAfterBytes := 256 shl 20;        // reseed after 256MB by default
  fAesKeySize := 128 shl ord(HasHWAes); // AES-128 or AES-256 with HW AES opcodes
  fSeedNonce := 'mORMot AES-PRNG Seed'; // default personalization string
end;

procedure TAesPrng.Seed;
var
  e: THash512Rec;
begin
  // gather 512-bit seed of SHAKE-256 XOF from several sources of entropy
  GetEntropy(@e, SizeOf(e), fSeedEntropySource, fSeedNonce);
  // initialize the new thread-safe state as its AES-CTR key
  fSafe.Lock;
  try
    fAes.Done;                          // anti-forensic + set IV = 0
    fAes.EncryptInit(e.l, fAesKeySize); // up to 256-bit
    fAes.iv.L := e.q[7];   // keep high part = CTR = 0
    fBytesSinceSeed := 1;               // reset counter for next Seed (not 0)
  finally
    fSafe.UnLock;
    FillZero(e.b);                      // anti-forensic
  end;
end;

procedure TAesPrng.LockAndPrepareFill(Len: PtrInt);
begin
  if (fBytesSinceSeed = 0) or // never seeded
     ((fSeedAfterBytes <> 0) and
      (fBytesSinceSeed >= fSeedAfterBytes)) then // re-seed needed
    Seed;
  fSafe.Lock;
  inc(fBytesSinceSeed, Len);
  inc(fTotalBytes, Len);
end;

procedure DoRndBlock(var ctx: TAes; out dest); // random from AES-CTR
begin
  ctx.DoBlock(ctx, ctx.iv, dest); // dest := AES(iv)
  inc(ctx.iv.b[15]);              // big-endian inc(iv)
  if ctx.iv.b[15] = 0 then
    CtrNistCarryBigEndian(ctx.iv.b);
end;

procedure TAesPrng.FillRandom(out Block: TAesBlock);
begin
  LockAndPrepareFill(16);
  DoRndBlock(fAes, Block);
  fSafe.UnLock;
end;

procedure TAesPrng.FillRandom(out Buffer: THash256);
begin
  LockAndPrepareFill(32);
  DoRndBlock(fAes, THash256Rec({%H-}Buffer).Lo);
  DoRndBlock(fAes, THash256Rec({%H-}Buffer).Hi);
  fSafe.UnLock;
end;

procedure DoRnd(var ctx: TAes; dest: PByte; main, remain: PtrUInt);
begin
  if main <> 0 then
    {$ifdef USEAESCTRHW}
    if AesCtrAccelerated(@ctx) and
       (main >= {$ifdef USEAESNI64} 8 {$else} 4 {$endif}) then
    begin
      FillCharFast(dest^, main shl AES_SHIFT, 0); // dst := 0 xor ctx(iv) -> PRNG
      AesEncryptCtrNist(dest, dest, main, @ctx, @ctx.iv);
      inc(PByte(dest), main shl AES_SHIFT);
    end
    else
    {$endif USEAESCTRHW}
    repeat
      DoRndBlock(ctx, dest^);
      inc(PAesBlock(dest));
      dec(main)
    until main = 0;
  if remain = 0 then
    exit;
  DoRndBlock(ctx, ctx.buf);         // ctx.buf as temporary buffer
  MoveFast(ctx.buf, dest^, remain); // 1..15 trailing bytes from ctx.buf
end;

procedure TAesPrng.FillRandom(Buffer: pointer; Len: PtrInt);
var
  main, remain: PtrInt;
  local: TAes; // local copy if Seed is called in another thread
  h: Int64;
begin
  // prepare the local rounds in a thread-safe way
  if Len <= 0 then
    exit;
  main := Len shr AES_SHIFT;
  remain := Len and AES_MOD;
  Len := main shl AES_SHIFT;
  if remain <> 0 then
    inc(Len, SizeOf(TAesBlock));
  LockAndPrepareFill(Len);
  if main <= 16 then
  begin
    // small buffers (up to 16 * 16 = 256 bytes) are filled within the lock
    DoRnd(fAes, Buffer, main, remain);
    fSafe.UnLock;
    exit;
  end;
  // big buffers will update the CTR IV and release the lock before processing
  MoveFast(fAes, local, SizeOf(local));
  h := bswap64(local.iv.Hi); // start at 0, seed after 2^24 blocks: never overflows
  fAes.iv.Hi := bswap64(h + (main + ord(remain <> 0)));
  fSafe.UnLock;
  // unlocked local AES-CTR computation of buffers > 256 bytes
  DoRnd(local, Buffer, main, remain);
  FillCharFast(local, SizeOf(local), 0); // anti-forensic
end;

function SetMainAesPrng: TAesPrngAbstract;
begin
  GlobalLock; // RegisterGlobalShutdownRelease() will use it anyway
  try
    if MainAesPrng = nil then
      MainAesPrng := RegisterGlobalShutdownRelease(TAesPrng.Create);
  finally
    GlobalUnLock;
  end;
  result := MainAesPrng;
end;

class function TAesPrng.Main: TAesPrngAbstract;
begin
  result := MainAesPrng;
  if result = nil then
    result := SetMainAesPrng;
end;


{ TSystemPrng }

procedure TSystemPrng.FillRandom(Buffer: pointer; Len: PtrInt);
begin // calls mormot.core.os function
  if Len <= 0 then
    exit;
  if not FillSystemRandom(Buffer, Len, {allowblocking=}false) then
    ESynCrypto.RaiseUtf8('%.FillRandom(%): OS API failure', [self, Len]);
  inc(fTotalBytes, Len);
end;

var
  MainAesPrngSystem: TSystemPrng;

class function TSystemPrng.Main: TAesPrngAbstract;
begin
  result := MainAesPrngSystem;
  if result = nil then
  begin
    GlobalLock; // RegisterGlobalShutdownRelease() will use it anyway
    try
      if MainAesPrngSystem = nil then
        MainAesPrngSystem := RegisterGlobalShutdownRelease(TSystemPrng.Create);
    finally
      GlobalUnLock;
    end;
    result := MainAesPrngSystem;
  end;
end;


{ CryptDataForCurrentUser }

var
  _h: record
    safe: TLightLock;
    k: THash256;      // decoded local private key file (sensitive)
    mac: THmacSha256; // initialized from CryptProtectDataEntropy salt
  end;

procedure read_h;
var
  fn: TFileName;
  k256: THash256;
  key, key2, appsec: RawByteString;
  usrdata {$ifdef OSWINDOWS}, fn64 {$endif}: TFileName;
begin
  _h.safe.Lock;
  try
    // try again for true thread-safety
    if not IsZero(_h.k) then
      exit;
    // CryptProtectDataEntropy used as salt
    _h.mac.Init(@CryptProtectDataEntropy, 32);
    // CryptProtectDataEntropy derivated for current user -> fn + k256
    FastSetRawByteString(appsec, @CryptProtectDataEntropy, 32);
    Pbkdf2HmacSha256(appsec, Executable.User, 100, k256);
    FillZero(appsec);
    usrdata := GetSystemPath(spUserData);
    {$ifdef OSWINDOWS}
    // Windows is case insensitive, so mORMot 1 Base64-URI file name may collide
    fn := FormatString('%syn_%', [usrdata, BinToHexLower(@k256, 15)]);
    if wsWeakDpApi in WindowsSpecs then // inconsistent CryptProtectData() API
      fn := fn + '_prism';   // another encryption of local key for PRISM
    if not FileExists(fn) then
    begin
      fn64 := FormatString('%_%', [usrdata, BinToBase64uri(@k256, 15)]);
      if FileExists(fn64) then
        RenameFile(fn64, fn); // smooth transition from base64 file name to hexa
    end;
    {$else}
    // .* files are hidden under Linux, and case sensitive (so base64uri is fine)
    fn := FormatString('%.syn-%', [usrdata, BinToBase64uri(@k256, 15)]);
    {$endif OSWINDOWS}
    FastSetRawByteString(appsec, @k256[15], 17); // use remaining bytes as key
    Sha256Weak(appsec, k256); // just a common simple way to reduce to 256-bit
    try
      // extract private user key from local hidden file
      key := StringFromFile(fn);
      if key <> '' then
      begin
        try
          key2 := AesPkcs7(key, {encrypt=}false, k256, 256, mCfb);
        except
          key2 := ''; // handle decryption error
        end;
        FillZero(key);
        {$ifdef OSWINDOWS}
        // may probably enhance privacy by using Windows API
        key := CryptDataForCurrentUserDPAPI(key2, appsec, false);
        {$else}
        // chmod 400 + AES-CFB + AFUnSplit is enough for privacy on POSIX
        key := key2;
        {$endif OSWINDOWS}
        if TAesPrng.AFUnsplit(key, _h.k, SizeOf(_h.k)) then
          // successfully extracted secret key in _h
          exit;
      end;
      // generate and persist a new private user key into local hidden file
      if FileExists(fn) then
      begin
        // allow rewrite of an invalid local file
        FileSetHidden(fn, {ReadOnly=}false);
        DeleteFile(fn); // WinApi FileCreate can NOT overwrite a hidden file
      end;
      TAesPrng.Main.FillRandom(_h.k); // 256-bit from strong CSPRNG random
      key := TAesPrng.Main.AFSplit(_h.k, SizeOf(_h.k), 126);
      {$ifdef OSWINDOWS}
      // 4KB local file, DPAPI-cyphered but with no DPAPI BLOB layout
      key2 := CryptDataForCurrentUserDPAPI(key, appsec, true);
      FillZero(key);
      {$else}
      // 4KB local chmod 400 hidden .file in $HOME folder under Linux/POSIX
      key2 := key;
      {$endif OSWINDOWS}
      key := AesPkcs7(key2, {encrypt=}true, k256, 256, mCfb);
      if not FileFromString(key, fn) then
        ESynCrypto.RaiseUtf8('Unable to write %', [fn]);
      FileSetHidden(fn, {ReadOnly=}true); // chmod 400
    finally
      FillZero(key);
      FillZero(key2);
      FillZero(appsec);
      FillZero(k256);
    end;
  finally
    _h.Safe.UnLock;
  end;
end;

function CryptDataForCurrentUser(const Data, AppSecret: RawByteString;
  Encrypt: boolean): RawByteString;
var
  hmac: THmacSha256;
  secret: THash256;
begin
  FastAssignNew(result);
  if Data = '' then
    exit;
  if IsZero(_h.k) then
    read_h;                 // read once the local syn-xxxxx per-user file key
  try
    hmac := _h.mac;         // thread-safe reuse of CryptProtectDataEntropy salt
    hmac.Update(AppSecret); // application-specific context as additional salt
    hmac.Update(_h.k);      // includes secret per-user key file decoded content
    hmac.Done(secret);
    result := TAesCfc.MacEncrypt(Data, secret, Encrypt); // fast cipher + crc
  finally
    FillZero(secret);
  end;
  DetectRawUtf8(result); // detect and mark as CP_UTF8 to circumvent FPC RTL bug
end;

function CryptDataWithSecret(const Data: RawByteString; const Secret: array of const;
  Rounds: integer; const Salt: RawByteString): RawByteString;
var
  sec: RawUtf8;
begin
  FastSetRawByteString(result, pointer(Data), length(Data)); // in-place encrypt
  if Data = '' then
    exit;
  Make(Secret, sec);
  Pbkdf2Sha3Crypt(SHAKE_128, sec, Salt, Rounds, result); // XOF/cipher mode
  FillZero(sec);
end;


{ ****************** SHA-2 SHA-3 Hashing }

{ --------- SHA-2 Hashing }

// under Win32, with a Core i7 CPU: pure pascal: 152ms - x86: 112ms
// under Win64, with a Core i7 CPU: pure pascal: 202ms - SSE4: 78ms

{$ifdef ASMX86NOTPIC} // PIC-incompatible i386 asm

procedure Sha256CompressPas(var Hash: TShaHash; Data: pointer);
var
  HW: packed record
    H: TShaHash;
    W: TBlock2048;
  end;
begin
  // calculate "expanded message blocks"
  Sha256ExpandMessageBlocks(@HW.W, Data); // fast x86 asm
  // assign old working hash to local variables A..H
  HW.H.A := Hash.A;
  HW.H.B := Hash.B;
  HW.H.C := Hash.C;
  HW.H.D := Hash.D;
  HW.H.E := Hash.E;
  HW.H.F := Hash.F;
  HW.H.G := Hash.G;
  HW.H.H := Hash.H;
  // SHA-256 compression function - optimized by A.B. for pipelined CPU
  Sha256Compressx86(@HW);  // fast but PIC-incompatible x86 asm
  // calculate new working hash
  inc(Hash.A, HW.H.A);
  inc(Hash.B, HW.H.B);
  inc(Hash.C, HW.H.C);
  inc(Hash.D, HW.H.D);
  inc(Hash.E, HW.H.E);
  inc(Hash.F, HW.H.F);
  inc(Hash.G, HW.H.G);
  inc(Hash.H, HW.H.H);
end;

{$else}

procedure Sha256ExpandMessageBlocks(W: PCardinalArray; n : cardinal);
var
  w2, w15: cardinal; // we have additional registers on x86_64/arm
begin
  repeat
    w15 := W[16 - 15];
    w2  := W[16 - 2];
    {$ifdef FPC} // uses fast built-in right rotate intrinsic
    W[16] := (RorDWord(w2, 17) xor RorDWord(w2,  19) xor (w2 shr 10)) +
             W[16 - 7] +
             (RorDWord(w15, 7) xor RorDWord(w15, 18) xor (w15 shr 3)) +
             W[16 - 16];
    {$else}
    W[16] := (((w2 shr 17) or (w2 shl 15)) xor
              ((w2 shr 19) or (w2 shl 13)) xor
              (w2 shr 10)) + W[16 - 7] +
             (((w15 shr 7) or (w15 shl 25)) xor
              ((w15 shr 18) or (w15 shl 14)) xor
              (w15 shr 3)) + W[16 - 16];
    {$endif FPC}
    W := @W[1];
    dec(n);
  until n = 0;
end;

procedure Sha256ProcessBlock(W: PCardinalArray; var Hash: TShaHash);
var
  i: PtrInt;
  t1, t2, a, b, c, d, e, f, g, h: cardinal; // x86_64/arm additional registers
begin
  // assign old working hash to local variables A..H
  a := Hash.A;
  b := Hash.B;
  c := Hash.C;
  d := Hash.D;
  e := Hash.E;
  f := Hash.F;
  g := Hash.G;
  h := Hash.H;
  // SHA-256 main compression function
  for i := 0 to 63 do
  begin
    {$ifdef FPC} // uses built-in right rotate intrinsic
    t1 := h +
      (RorDWord(e, 6) xor RorDWord(e, 11) xor RorDWord(e, 25)) +
      ((e and f) xor (not e and g)) + K256[i] + W[i];
    t2 := (RorDWord(a, 2) xor RorDWord(a, 13) xor RorDWord(a, 22)) +
          ((a and b) xor (a and c) xor (b and c));
    {$else}
    t1 := H + (((e shr 6) or (e shl 26)) xor
      ((e shr 11) or (e shl 21)) xor
      ((e shr 25) or (e shl 7))) +
      ((e and f) xor (not e and g)) + K256[i] + W[i];
    t2 := (((a shr 2) or (a shl 30)) xor
      ((a shr 13) or (a shl 19)) xor
      ((a shr 22) xor (a shl 10))) +
      ((a and b) xor (a and c) xor (b and c));
    {$endif FPC}
    h := g;
    g := f;
    f := e;
    e := d + t1;
    d := c;
    c := b;
    b := a;
    a := t1 + t2;
  end;
  // calculate new working hash
  inc(Hash.A, a);
  inc(Hash.E, e);
  inc(Hash.B, b);
  inc(Hash.C, c);
  inc(Hash.D, d);
  inc(Hash.F, f);
  inc(Hash.G, g);
  inc(Hash.H, h);
end;

procedure Sha256CompressPas(var Hash: TShaHash; Data: PCardinalArray);
var
  W: TBlock2048; // expanded buffer
begin
  // calculate "expanded message blocks"
  bswap256(@Data[0], @W[0]); // 256-bit = 8 cardinals
  bswap256(@Data[8], @W[8]); // 256-bit = 8 cardinals
  Sha256ExpandMessageBlocks(@W, 64 - 16);
  // hash this expanded block
  Sha256ProcessBlock(@W, Hash);
end;

{$endif ASMX86NOTPIC}

procedure RawSha256Compress(var Hash; Data: pointer);
begin
  {$ifdef ASMX64NOTPIC}
  if K256Aligned <> nil then
    if cfSHA in CpuFeatures then
      Sha256ni(Data^, Hash, 1)   // Intel SHA HW opcodes
    else
      Sha256Sse4(Data^, Hash, 1) // Intel SSE4.2 asm
  else
  {$endif ASMX64NOTPIC}
  {$ifdef USEARMSHA}
  if ShaArmAvailable then
    sha256_block_data_order(@Hash, Data, 1) // from sha256armv8.o
  else
  {$endif USEARMSHA}
    Sha256CompressPas(TShaHash(Hash), Data);
end;


{ TSha256 }

const
  SHA256_INIT: TBlock256 = (
    $6a09e667, $bb67ae85, $3c6ef372, $a54ff53a,
    $510e527f, $9b05688c, $1f83d9ab, $5be0cd19);
  SHA224_INIT: TBlock256 = (
    $c1059ed8, $367cd507, $3070dd17, $f70e5939,
    $ffc00b31, $68581511, $64f98fa7, $befa4fa4);

procedure TSha256.Init;
begin
  MoveFast(SHA256_INIT, Data.Hash, SizeOf(Data.Hash));
  FillcharFast(Data.MLen, SizeOf(Data) - SizeOf(Data.Hash), 0);
end;

procedure TSha256.Init224;
begin
  MoveFast(SHA224_INIT, Data.Hash, SizeOf(Data.Hash));
  FillcharFast(Data.MLen, SizeOf(Data) - SizeOf(Data.Hash), 0);
end;

procedure TSha256.Update(Buffer: pointer; Len: integer);
var
  bytes: integer;
begin
  if (Buffer = nil) or
     (Len <= 0) then
    exit; // avoid GPF
  inc(Data.MLen, QWord(cardinal(Len)) shl 3);
  while Len > 0 do
  begin
    bytes := 64 - Data.Index;
    if bytes <= Len then
    begin
      if Data.Index <> 0 then
      begin
        MoveFast(Buffer^, Data.Buffer[Data.Index], bytes);
        RawSha256Compress(Data.Hash, @Data.Buffer);
        Data.Index := 0;
      end
      else
        {$ifdef ASMX64NOTPIC} // try optimized Intel x86_64 asm over whole blocks
        if K256Aligned <> nil then
        begin
          if cfSHA in CpuFeatures then
            Sha256ni(Buffer^, Data.Hash, Len shr 6)     // Intel SHA HW opcodes
          else
            Sha256Sse4(Buffer^, Data.Hash, Len shr 6);  // Intel SSE4.2 asm
          bytes := Len and (not 63); // all whole blocks have been added
        end
        else
          Sha256CompressPas(TShaHash(Data.Hash), Buffer); // process on old CPU
        {$else}
        RawSha256Compress(Data.Hash, Buffer); // may be AARCH64 version
        {$endif ASMX64NOTPIC}
      dec(Len, bytes);
      inc(PByte(Buffer), bytes);
    end
    else
    begin
      MoveFast(Buffer^, Data.Buffer[Data.Index], Len);
      inc(Data.Index, Len);
      break;
    end;
  end;
end;

procedure TSha256.Update(const Buffer: RawByteString);
begin
  Update(pointer(Buffer), length(Buffer));
end;

procedure TSha256.UpdateBigEndian(c: cardinal);
begin
  c := bswap32(c);
  Update(@c, 4);
end;

procedure TSha256.Final(out Digest: TSha256Digest; NoInit: boolean);
// finalize SHA-256 calculation, clear context
begin
  // append bit '1' after Buffer
  Data.Buffer[Data.Index] := $80;
  FillcharFast(Data.Buffer[Data.Index + 1], 63 - Data.Index, 0);
  // compress if more than 448-bit (no space for 64 bit length storage)
  if Data.Index >= 56 then
  begin
    RawSha256Compress(Data.Hash, @Data.Buffer);
    FillcharFast(Data.Buffer, 56, 0);
  end;
  // write 64 bit Buffer length into the last bits of the last block
  // (in big endian format) and do a final compress
  PInteger(@Data.Buffer[56])^ := bswap32(TQWordRec(Data.MLen).h);
  PInteger(@Data.Buffer[60])^ := bswap32(TQWordRec(Data.MLen).L);
  RawSha256Compress(Data.Hash, @Data.Buffer);
  // Hash -> Digest to little endian format
  bswap256(@Data.Hash, @Digest);
  // clear Data and internally stored Digest
  if not NoInit then
    Init;
end;

function TSha256.Final(NoInit: boolean): TSha256Digest;
begin
  Final(result, NoInit);
end;

procedure TSha256.Full(Buffer: pointer; Len: integer;
  out Digest: TSha256Digest);
begin
  Init;
  Update(Buffer, Len);
  Final(Digest);
end;

procedure TSha256.Full224(Buffer: pointer; Len: integer;
  out Digest: TSha224Digest);
var
  d256: TSha256Digest;
begin
  Init224;
  Update(Buffer, Len);
  Final(d256);
  Digest := PSha224Digest(@d256)^; // truncate
end;


function Sha256Digest(Data: pointer; Len: integer): TSha256Digest;
var
  SHA: TSha256;
begin
  SHA.Full(Data, Len, result);
end;

procedure Sha256Digest(var Dest, Data: TSha256Digest);
var
  SHA: TSha256;
begin
  SHA.Full(@Data, SizeOf(Data), Dest);
end;

function Sha256Digest(const Data: RawByteString): TSha256Digest;
var
  SHA: TSha256;
begin
  SHA.Full(pointer(Data), Length(Data), result);
end;

function Sha224Digest(Data: pointer; Len: integer): TSha224Digest;
var
  SHA: TSha256;
begin
  SHA.Full224(Data, Len, result);
end;

function Sha224Digest(const Data: RawByteString): TSha224Digest;
var
  SHA: TSha256;
begin
  SHA.Full224(pointer(Data), Length(Data), result);
end;


{ SHA384/SHA512 hashing kernel }

const
  SHA512K: array[0..79] of QWord = (
    QWord($428a2f98d728ae22), QWord($7137449123ef65cd), QWord($b5c0fbcfec4d3b2f),
    QWord($e9b5dba58189dbbc), QWord($3956c25bf348b538), QWord($59f111f1b605d019),
    QWord($923f82a4af194f9b), QWord($ab1c5ed5da6d8118), QWord($d807aa98a3030242),
    QWord($12835b0145706fbe), QWord($243185be4ee4b28c), QWord($550c7dc3d5ffb4e2),
    QWord($72be5d74f27b896f), QWord($80deb1fe3b1696b1), QWord($9bdc06a725c71235),
    QWord($c19bf174cf692694), QWord($e49b69c19ef14ad2), QWord($efbe4786384f25e3),
    QWord($0fc19dc68b8cd5b5), QWord($240ca1cc77ac9c65), QWord($2de92c6f592b0275),
    QWord($4a7484aa6ea6e483), QWord($5cb0a9dcbd41fbd4), QWord($76f988da831153b5),
    QWord($983e5152ee66dfab), QWord($a831c66d2db43210), QWord($b00327c898fb213f),
    QWord($bf597fc7beef0ee4), QWord($c6e00bf33da88fc2), QWord($d5a79147930aa725),
    QWord($06ca6351e003826f), QWord($142929670a0e6e70), QWord($27b70a8546d22ffc),
    QWord($2e1b21385c26c926), QWord($4d2c6dfc5ac42aed), QWord($53380d139d95b3df),
    QWord($650a73548baf63de), QWord($766a0abb3c77b2a8), QWord($81c2c92e47edaee6),
    QWord($92722c851482353b), QWord($a2bfe8a14cf10364), QWord($a81a664bbc423001),
    QWord($c24b8b70d0f89791), QWord($c76c51a30654be30), QWord($d192e819d6ef5218),
    QWord($d69906245565a910), QWord($f40e35855771202a), QWord($106aa07032bbd1b8),
    QWord($19a4c116b8d2d0c8), QWord($1e376c085141ab53), QWord($2748774cdf8eeb99),
    QWord($34b0bcb5e19b48a8), QWord($391c0cb3c5c95a63), QWord($4ed8aa4ae3418acb),
    QWord($5b9cca4f7763e373), QWord($682e6ff3d6b2b8a3), QWord($748f82ee5defb2fc),
    QWord($78a5636f43172f60), QWord($84c87814a1f0ab72), QWord($8cc702081a6439ec),
    QWord($90befffa23631e28), QWord($a4506cebde82bde9), QWord($bef9a3f7b2c67915),
    QWord($c67178f2e372532b), QWord($ca273eceea26619c), QWord($d186b8c721c0c207),
    QWord($eada7dd6cde0eb1e), QWord($f57d4f7fee6ed178), QWord($06f067aa72176fba),
    QWord($0a637dc5a2c898a6), QWord($113f9804bef90dae), QWord($1b710b35131c471b),
    QWord($28db77f523047d84), QWord($32caab7b40c72493), QWord($3c9ebe0a15c9bebc),
    QWord($431d67c49c100d4c), QWord($4cc5d4becb3e42b6), QWord($597f299cfc657e2a),
    QWord($5fcb6fab3ad6faec), QWord($6c44198c4a475817));

procedure sha512ExpandMessageBlocks(W: PQWordArray; n : cardinal);
var
  w2, w15: QWord; // leverage additional registers on CPU64
begin
  repeat
    w15 := W[16 - 15];
    w2  := W[16 - 2];
    {$ifdef FPC} // uses explicit built-in right rotate intrinsic
    W[16] := (RorQWord(w2, 19) xor RorQWord(w2, 61) xor
             (w2 shr 6)) + W[16 - 7] + (RorQWord(w15, 1) xor
             RorQWord(w15, 8) xor (w15 shr 7)) + W[16 - 16];
    {$else}
    W[16] := (((w2 shr 19) or (w2 shl 45)) xor
              ((w2 shr 61) or (w2 shl 3)) xor (w2 shr 6)) +
             W[16 - 7] + (((w15 shr 1) or (w15 shl 63)) xor
             ((w15 shr 8) or (w15 shl 56)) xor (w15 shr 7)) +
             W[16 - 16];
    {$endif FPC}
    W := @W[1];
    dec(n);
  until n = 0;
end;

procedure sha512_compresspas(var Hash: TSha512Hash; Data: PQWordArray);
var
  a, b, c, d, e, f, g, h, t1, t2: QWord; // use registers on CPU64
  w: array[0..79] of QWord;
  i: PtrInt;
begin
  bswap64array(Data, @w, 16);
  sha512ExpandMessageBlocks(@w, 80 - 16);
  a := Hash.a;
  b := Hash.b;
  c := Hash.c;
  d := Hash.d;
  e := Hash.e;
  f := Hash.f;
  g := Hash.g;
  h := Hash.h;
  for i := 0 to 79 do
  begin
    {$ifdef FPC}
    t1 := h +
          (RorQWord(e, 14) xor
           RorQWord(e, 18) xor
           RorQWord(e, 41)) +
          ((e and f) xor (not e and g)) +
          SHA512K[i] + w[i];
    t2 := (RorQWord(a, 28) xor
           RorQWord(a, 34) xor
           RorQWord(a, 39)) +
          ((a and b) xor (a and c) xor (b and c));
    {$else}
    t1 := h +
          (((e shr 14) or (e shl 50)) xor
           ((e shr 18) or (e shl 46)) xor
           ((e shr 41) or (e shl 23))) +
          ((e and f) xor (not e and g)) +
          SHA512K[i] + w[i];
    t2 := (((a shr 28) or (a shl 36)) xor
           ((a shr 34) or (a shl 30)) xor
           ((a shr 39) or (a shl 25))) +
          ((a and b) xor (a and c) xor (b and c));
    {$endif FPC}
    h := g;
    g := f;
    f := e;
    e := d + t1;
    d := c;
    c := b;
    b := a;
    a := t1 + t2;
  end;
  inc(Hash.a, a);
  inc(Hash.b, b);
  inc(Hash.c, c);
  inc(Hash.d, d);
  inc(Hash.e, e);
  inc(Hash.f, f);
  inc(Hash.g, g);
  inc(Hash.h, h);
end;

procedure RawSha512Compress(var Hash; Data: pointer);
begin
  {$ifdef SHA512_X86}
  if cfSSSE3 in CpuFeatures then
    sha512_compress(@Hash, Data)
  else
  {$endif SHA512_X86}
  {$ifdef SHA512_X64}
  if cfSSE41 in CpuFeatures then
    sha512_sse4(Data, @Hash, 1)
  else
  {$endif SHA512_X64}
    sha512_compresspas(TSha512Hash(Hash), Data);
end;


{ TSha384512 }

const
  InitSha512_256: array[0..7] of QWord = (
    QWord($22312194fc2bf72c), QWord($9f555fa3c84c64c2), QWord($2393b86b6f53b151),
    QWord($963877195940eabd), QWord($96283ee2a88effe3), QWord($be5e1e2553863992),
    QWord($2b0199fc2c85b8aa), QWord($0eb72ddc81c52ca2));
  InitSha384: array[0..7] of QWord = (
    QWord($cbbb9d5dc1059ed8), QWord($629a292a367cd507), QWord($9159015a3070dd17),
    QWord($152fecd8f70e5939), QWord($67332667ffc00b31), QWord($8eb44a8768581511),
    QWord($db0c2e0d64f98fa7), QWord($47b5481dbefa4fa4));
  InitSha512: array[0..7] of QWord = (
    QWord($6a09e667f3bcc908), QWord($bb67ae8584caa73b), QWord($3c6ef372fe94f82b),
    QWord($a54ff53a5f1d36f1), QWord($510e527fade682d1), QWord($9b05688c2b3e6c1f),
    QWord($1f83d9abfb41bd6b), QWord($5be0cd19137e2179));

procedure TSha384512.Init(InitHashes: pointer);
begin
  Index := 0;
  MLen := 0;
  Move512(@Hash, InitHashes);
  FillcharFast(Data, SizeOf(Data), 0);
end;

procedure TSha384512.Update(Buffer: pointer; Len: integer);
var
  aLen: integer;
begin
  if (Buffer = nil) or
     (Len <= 0) then
    exit; // avoid GPF
  inc(MLen, Len);
  repeat
    aLen := SizeOf(Data) - Index;
    if aLen <= Len then
    begin
      if Index <> 0 then
      begin
        MoveFast(Buffer^, Data[Index], aLen);
        RawSha512Compress(Hash, @Data);
        Index := 0;
      end
      {$ifdef SHA512_X64}
      else if (Len > SizeOf(Data)) and
              (cfSSE41 in CpuFeatures) then
      begin
        sha512_sse4(Buffer, @Hash, Len shr 7);
        aLen := Len and (not 127);
      end
      {$endif SHA512_X64}
      else
        RawSha512Compress(Hash, Buffer);
      dec(Len, aLen);
      inc(PByte(Buffer), aLen);
    end
    else
    begin
      MoveFast(Buffer^, Data[Index], Len);
      inc(Index, Len);
      break;
    end;
  until Len <= 0;
end;

procedure TSha384512.FinalStep;
begin
  Data[Index] := $80;
  FillcharFast(Data[Index + 1], 127 - Index, 0);
  if Index >= 112 then
  begin
    RawSha512Compress(Hash, @Data);
    FillcharFast(Data, 112, 0);
  end;
  PQWord(@Data[112])^ := bswap64(MLen shr 61);
  PQWord(@Data[120])^ := bswap64(MLen shl 3);
  RawSha512Compress(Hash, @Data);
end;

{ TSha512_256 }

procedure TSha512_256.Init;
begin
  Engine.Init(@InitSha512_256);
end;

procedure TSha512_256.Update(Buffer: pointer; Len: integer);
begin
  Engine.Update(Buffer, Len);
end;

procedure TSha512_256.Update(const Buffer: RawByteString);
begin
  Engine.Update(pointer(Buffer), length(Buffer));
end;

procedure TSha512_256.Final(out Digest: TSha256Digest; NoInit: boolean);
begin
  Engine.FinalStep;
  bswap64array(@Engine.Hash, @Digest, 4);
  if not NoInit then
    Init;
end;

function TSha512_256.Final(NoInit: boolean): TSha256Digest;
begin
  Final(result, NoInit);
end;

procedure TSha512_256.Full(Buffer: pointer; Len: integer; out Digest: TSha256Digest);
begin
  Init;
  Update(Buffer, Len); // final bytes
  Final(Digest);
end;


{ TSha384 }

procedure TSha384.Init;
begin
  Engine.Init(@InitSha384);
end;

procedure TSha384.Update(Buffer: pointer; Len: integer);
begin
  Engine.Update(Buffer, Len);
end;

procedure TSha384.Update(const Buffer: RawByteString);
begin
  Engine.Update(pointer(Buffer), length(Buffer));
end;

procedure TSha384.Final(out Digest: TSha384Digest; NoInit: boolean);
begin
  Engine.FinalStep;
  bswap64array(@Engine.Hash, @Digest, 6);
  if not NoInit then
    Init;
end;

function TSha384.Final(NoInit: boolean): TSha384Digest;
begin
  Final(result, NoInit);
end;

procedure TSha384.Full(Buffer: pointer; Len: integer; out Digest: TSha384Digest);
begin
  Init;
  Update(Buffer, Len); // final bytes
  Final(Digest);
end;


{ TSha512 }

procedure TSha512.Init;
begin
  Engine.Init(@InitSha512);
end;

procedure TSha512.Update(Buffer: pointer; Len: integer);
begin
  Engine.Update(Buffer, Len);
end;

procedure TSha512.Update(const Buffer: RawByteString);
begin
  Engine.Update(pointer(Buffer), length(Buffer));
end;

procedure TSha512.Final(out Digest: TSha512Digest; NoInit: boolean);
begin
  Engine.FinalStep;
  bswap64array(@Engine.Hash, @Digest, 8);
  if not NoInit then
    Init;
end;

function TSha512.Final(NoInit: boolean): TSha512Digest;
begin
  Final(result, NoInit);
end;

procedure TSha512.Full(Buffer: pointer; Len: integer; out Digest: TSha512Digest);
begin
  Init;
  Update(Buffer, Len); // final bytes
  Final(Digest);
end;


{ --------- SHA-3 Hashing }

{ SHA-3 / Keccak original code (c) Wolfgang Ehrhardt under zlib license:
 Permission is granted to anyone to use this software for any purpose,
 including commercial applications, and to alter it and redistribute it
 freely, subject to the following restrictions:
 1. The origin of this software must not be misrepresented; you must not
    claim that you wrote the original software. If you use this software in
    a product, an acknowledgment in the product documentation would be
    appreciated but is not required.
 2. Altered source versions must be plainly marked as such, and must not be
    misrepresented as being the original software.
 3. This notice may not be removed or altered from any source distribution. }

const
  cRoundConstants: array[0 .. cKeccakNumberOfRounds - 1] of QWord = (
    QWord($0000000000000001), QWord($0000000000008082), QWord($800000000000808A),
    QWord($8000000080008000), QWord($000000000000808B), QWord($0000000080000001),
    QWord($8000000080008081), QWord($8000000000008009), QWord($000000000000008A),
    QWord($0000000000000088), QWord($0000000080008009), QWord($000000008000000A),
    QWord($000000008000808B), QWord($800000000000008B), QWord($8000000000008089),
    QWord($8000000000008003), QWord($8000000000008002), QWord($8000000000000080),
    QWord($000000000000800A), QWord($800000008000000A), QWord($8000000080008081),
    QWord($8000000000008080), QWord($0000000080000001), QWord($8000000080008008));

function HasKeccakAvx2: boolean;
begin
  {$ifdef ASMX64AVX1}
  result := (cpuAVX2 in X64CpuFeatures) and
            not (daKeccakAvx2 in DisabledAsm);
  {$else}
  result := false;
  {$endif ASMX64AVX1}
end;

{$ifdef ASMINTELNOTPIC}

procedure KeccakPermutation(A: PQWordArray);
var
  B: array[0..24] of QWord;
  C: array[0..4] of QWord;
  i: PtrInt;
begin
  {$ifdef ASMX64AVX1}
  if (cpuAVX2 in X64CpuFeatures) and
     not (daKeccakAvx2 in DisabledAsm) then
  begin
    B[0]  := A[0]; // AVX2 asm has a diverse state order to perform its rotations
    B[1]  := A[1];
    B[2]  := A[2];
    B[3]  := A[3];
    B[4]  := A[4];
    B[7]  := A[5];
    B[21] := A[6];
    B[10] := A[7];
    B[15] := A[8];
    B[20] := A[9];
    B[5]  := A[10];
    B[13] := A[11];
    B[22] := A[12];
    B[19] := A[13];
    B[12] := A[14];
    B[8]  := A[15];
    B[9]  := A[16];
    B[18] := A[17];
    B[23] := A[18];
    B[16] := A[19];
    B[6]  := A[20];
    B[17] := A[21];
    B[14] := A[22];
    B[11] := A[23];
    B[24] := A[24];
    KeccakPermutationAvx2(@B);
    A[0]  := B[0];
    A[1]  := B[1];
    A[2]  := B[2];
    A[3]  := B[3];
    A[4]  := B[4];
    A[5]  := B[7];
    A[6]  := B[21];
    A[7]  := B[10];
    A[8]  := B[15];
    A[9]  := B[20];
    A[10] := B[5];
    A[11] := B[13];
    A[12] := B[22];
    A[13] := B[19];
    A[14] := B[12];
    A[15] := B[8];
    A[16] := B[9];
    A[17] := B[18];
    A[18] := B[23];
    A[19] := B[16];
    A[20] := B[6];
    A[21] := B[17];
    A[22] := B[14];
    A[23] := B[11];
    A[24] := B[24];
  end
  else
  {$endif ASMX64AVX1}
    // regular pascal/IntelAsm code
    for i := 0 to high(cRoundConstants) do
    begin
      KeccakPermutationKernel(@B, A, @C);
      A[00] := A[00] xor cRoundConstants[i];
    end;
  {$ifdef ASMX86}
  asm
     emms // reset MMX state after use
  end;
  {$endif ASMX86}
end;

{$else}

{$ifdef FPC} // RotL/RolQword are intrinsic functions under FPC :)

function RotL(const x: QWord; c: integer): QWord; inline;
begin
  result := RolQword(x, c);
end;

function RotL1(const x: QWord): QWord; inline;
begin
  result := RolQword(x);
end;

{$else} // Delphi has no ROL operators -> implemented as double shifts

function RotL(const x: QWord; c: integer): QWord;
  {$ifdef HASINLINE}inline;{$endif}
begin
  result := (x shl c) or (x shr (64 - c));
end;

function RotL1(var x: QWord): QWord;
  {$ifdef HASINLINE}inline;{$endif}
begin
  result := (x shl 1) or (x shr (64 - 1));
end;

{$endif FPC}

procedure KeccakPermutation(A: PQWordArray);
var
  B: array[0..24] of QWord;
  C0, C1, C2, C3, C4, D0, D1, D2, D3, D4: QWord;
  i: PtrInt;
begin
  for i := 0 to high(cRoundConstants) do
  begin
    C0 := A[00] xor A[05] xor A[10] xor A[15] xor A[20];
    C1 := A[01] xor A[06] xor A[11] xor A[16] xor A[21];
    C2 := A[02] xor A[07] xor A[12] xor A[17] xor A[22];
    C3 := A[03] xor A[08] xor A[13] xor A[18] xor A[23];
    C4 := A[04] xor A[09] xor A[14] xor A[19] xor A[24];
    D0 := RotL1(C0) xor C3;
    D1 := RotL1(C1) xor C4;
    D2 := RotL1(C2) xor C0;
    D3 := RotL1(C3) xor C1;
    D4 := RotL1(C4) xor C2;
    B[00] := A[00] xor D1;
    B[01] := RotL(A[06] xor D2, 44);
    B[02] := RotL(A[12] xor D3, 43);
    B[03] := RotL(A[18] xor D4, 21);
    B[04] := RotL(A[24] xor D0, 14);
    B[05] := RotL(A[03] xor D4, 28);
    B[06] := RotL(A[09] xor D0, 20);
    B[07] := RotL(A[10] xor D1, 3);
    B[08] := RotL(A[16] xor D2, 45);
    B[09] := RotL(A[22] xor D3, 61);
    B[10] := RotL(A[01] xor D2, 1);
    B[11] := RotL(A[07] xor D3, 6);
    B[12] := RotL(A[13] xor D4, 25);
    B[13] := RotL(A[19] xor D0, 8);
    B[14] := RotL(A[20] xor D1, 18);
    B[15] := RotL(A[04] xor D0, 27);
    B[16] := RotL(A[05] xor D1, 36);
    B[17] := RotL(A[11] xor D2, 10);
    B[18] := RotL(A[17] xor D3, 15);
    B[19] := RotL(A[23] xor D4, 56);
    B[20] := RotL(A[02] xor D3, 62);
    B[21] := RotL(A[08] xor D4, 55);
    B[22] := RotL(A[14] xor D0, 39);
    B[23] := RotL(A[15] xor D1, 41);
    B[24] := RotL(A[21] xor D2, 2);
    A[00] := B[00] xor ((not B[01]) and B[02]);
    A[01] := B[01] xor ((not B[02]) and B[03]);
    A[02] := B[02] xor ((not B[03]) and B[04]);
    A[03] := B[03] xor ((not B[04]) and B[00]);
    A[04] := B[04] xor ((not B[00]) and B[01]);
    A[05] := B[05] xor ((not B[06]) and B[07]);
    A[06] := B[06] xor ((not B[07]) and B[08]);
    A[07] := B[07] xor ((not B[08]) and B[09]);
    A[08] := B[08] xor ((not B[09]) and B[05]);
    A[09] := B[09] xor ((not B[05]) and B[06]);
    A[10] := B[10] xor ((not B[11]) and B[12]);
    A[11] := B[11] xor ((not B[12]) and B[13]);
    A[12] := B[12] xor ((not B[13]) and B[14]);
    A[13] := B[13] xor ((not B[14]) and B[10]);
    A[14] := B[14] xor ((not B[10]) and B[11]);
    A[15] := B[15] xor ((not B[16]) and B[17]);
    A[16] := B[16] xor ((not B[17]) and B[18]);
    A[17] := B[17] xor ((not B[18]) and B[19]);
    A[18] := B[18] xor ((not B[19]) and B[15]);
    A[19] := B[19] xor ((not B[15]) and B[16]);
    A[20] := B[20] xor ((not B[21]) and B[22]);
    A[21] := B[21] xor ((not B[22]) and B[23]);
    A[22] := B[22] xor ((not B[23]) and B[24]);
    A[23] := B[23] xor ((not B[24]) and B[20]);
    A[24] := B[24] xor ((not B[20]) and B[21]);
    A[00] := A[00] xor cRoundConstants[i];
  end;
end;

{$endif ASMINTELNOTPIC}

{ TSha3Context }

const
  SHA3_DEF_LEN: array[TSha3Algo] of integer = (
    224, 256, 384, 512, 256, 512, 256);

procedure TSha3Context.Init(aAlgo: TSha3Algo);
var
  bits: integer;
begin
  FillCharFast(self, SizeOf(self), 0);
  bits := SHA3_DEF_LEN[aAlgo];
  if (aAlgo < SHAKE_128) or
     (aAlgo = KECCAK_256) then
    bits := bits shl 1;
  Rate := cKeccakPermutationBits - bits;
  Capacity := bits;
  Algo := aAlgo;
end;

procedure TSha3Context.AbsorbQueue;
begin
  XorMemory(@State, @DataQueue, Rate shr 3);
  KeccakPermutation(@State);
end;

procedure TSha3Context.Absorb(data: PByteArray; databitlen: integer);
var
  written, blocks, available, chunk, tail: integer; // all lengths are in bits
  p: PByte;
begin
  if BitsInQueue and 7 <> 0 then
    ESynCrypto.RaiseU('TSha3Context.Absorb: only last can be partial');
  if Squeezing then
    ESynCrypto.RaiseU('TSha3Context.Absorb: already squeezed');
  written := 0;
  while written < databitlen do
  begin
    chunk := databitlen - written;
    if (BitsInQueue = 0) and
       (chunk >= Rate) then
    begin
      blocks := cardinal(chunk) div cardinal(Rate);
      p := @data^[written shr 3];
      inc(written, blocks * Rate);
      repeat
        XorMemory(@State, pointer(p), Rate shr 3);
        KeccakPermutation(@State);
        inc(p, Rate shr 3);
        dec(blocks);
      until blocks = 0;
    end
    else
    begin
      available := Rate - BitsInQueue;
      if chunk > available then
        chunk := available;
      tail := chunk and 7;
      dec(chunk, tail);
      MoveFast(data^[written shr 3], DataQueue[BitsInQueue shr 3], chunk shr 3);
      inc(BitsInQueue, chunk);
      inc(written, chunk);
      if BitsInQueue = Rate then
      begin
        AbsorbQueue;
        BitsInQueue := 0;
      end;
      if tail > 0 then
      begin
        DataQueue[BitsInQueue shr 3] := data^[written shr 3] and ((1 shl tail) - 1);
        inc(BitsInQueue, tail);
        inc(written, tail);
      end;
    end;
  end;
end;

procedure TSha3Context.AbsorbFinal(data: PByteArray; databitlen: integer);
var
  lastByte: byte;
begin
  if databitlen and 7 = 0 then
    Absorb(data, databitlen)
  else
  begin
    Absorb(data, databitlen - (databitlen and 7));
    // Align the last partial byte to the least significant bits
    lastByte := data^[databitlen shr 3] shr (8 - (databitlen and 7));
    Absorb(@lastByte, databitlen and 7);
  end;
end;

procedure TSha3Context.PadAndSwitchToSqueezingPhase;
var
  i: PtrInt;
begin
  // note: the bits are numbered from 0=LSB to 7=MSB
  if BitsInQueue + 1 = Rate then
  begin
    i := BitsInQueue shr 3;
    DataQueue[i] := DataQueue[i] or (1 shl (BitsInQueue and 7));
    AbsorbQueue;
    FillCharFast(DataQueue, Rate shr 3, 0);
  end
  else
  begin
    i := BitsInQueue shr 3;
    FillCharFast(DataQueue[(BitsInQueue + 7) shr 3],
      Rate shr 3 - (BitsInQueue + 7) shr 3, 0);
    DataQueue[i] := DataQueue[i] or (1 shl (BitsInQueue and 7));
  end;
  i := (Rate - 1) shr 3;
  DataQueue[i] := DataQueue[i] or (1 shl ((Rate - 1) and 7));
  AbsorbQueue;
  MoveFast(State, DataQueue, Rate shr 3);
  BitsAvailableForSqueezing := Rate;
  Squeezing := true;
end;

procedure TSha3Context.Squeeze(output: PByteArray; outputLength: PtrInt);
var
  written, needed, chunk: PtrInt; // all lengths are in bits
begin
  if not Squeezing then
    PadAndSwitchToSqueezingPhase;
  if outputLength and 7 <> 0 then
    ESynCrypto.RaiseUtf8('TSha3Context.Squeeze(%?)', [outputLength]);
  written := 0;
  while written < outputLength do
  begin
    if BitsAvailableForSqueezing = 0 then
    begin
      KeccakPermutation(@State);
      MoveFast(State, DataQueue, Rate shr 3);
      BitsAvailableForSqueezing := Rate;
    end;
    chunk := BitsAvailableForSqueezing;
    needed := outputLength - written;
    if chunk > needed then
      chunk := needed;
    MoveFast(DataQueue[(Rate - BitsAvailableForSqueezing) shr 3],
      output^[written shr 3], chunk shr 3);
    dec(BitsAvailableForSqueezing, chunk);
    inc(written, chunk);
  end;
end;

procedure TSha3Context.FinalBit_LSB(bits: byte; bitlen: integer;
  hashval: pointer; numbits: integer);
var
  ll: integer;
  lw: cardinal;
begin
  // compute the masked bits
  bitlen := bitlen and 7;
  if bitlen = 0 then
    lw := 0
  else
    lw := bits and Pred(cardinal(1) shl bitlen);
  // append the domain separation bits
  if Algo = KECCAK_256 then
    ll := bitlen // original Keccak: pad10*1 without SHA-3 domain bits
  else if Algo >= SHAKE_128 then
  begin
    // SHAKE: append four MSB bits 1111
    lw := lw or (cardinal($0f) shl bitlen);
    ll := bitlen + 4;
  end
  else
  begin
    // SHA-3: append two MSB bits 01
    lw := lw or (cardinal($02) shl bitlen);
    ll := bitlen + 2;
  end;
  // update state with final bits
  if ll < 9 then
  begin
    // 0..8 bits, one call to update
    lw := lw shl (8 - ll);
    AbsorbFinal(@lw, ll);
    // squeeze the digits from the sponge
    Squeeze(hashval, numbits);
  end
  else
  begin
    // more than 8-bit, first a regular update with low byte
    AbsorbFinal(@lw, 8);
    // finally update remaining last bits
    dec(ll, 8);
    lw := lw shr ll;
    AbsorbFinal(@lw, ll);
    Squeeze(hashval, numbits);
  end;
end;


{ TSha3 }

procedure TSha3.Init(Algo: TSha3Algo);
begin
  Data.Init(Algo);
end;

function TSha3.Algorithm: TSha3Algo;
begin
  result := Data.algo;
end;

procedure TSha3.Update(const Buffer: RawByteString);
begin
  Update(pointer(Buffer), Length(Buffer));
end;

procedure TSha3.Update(Buffer: pointer; Len: integer);
begin
  if Len > 0 then
    Data.Absorb(Buffer, Len shl 3);
end;

procedure TSha3.Final(out Digest: THash256; NoInit: boolean);
begin
  Final(@Digest, 256, NoInit);
end;

procedure TSha3.Final(out Digest: THash512; NoInit: boolean);
begin
  Final(@Digest, 512, NoInit);
end;

procedure TSha3.Final(Digest: pointer; DigestBits: integer; NoInit: boolean);
begin
  if DigestBits = 0 then
    DigestBits := SHA3_DEF_LEN[Data.Algo];
  if Data.Squeezing then // used as Extendable-Output Function
    Data.Squeeze(Digest, DigestBits)
  else
    Data.FinalBit_LSB(0, 0, Digest, DigestBits);
  if not NoInit then
    FillCharFast(Data, SizeOf(Data), 0);
end;

function TSha3.Final256(NoInit: boolean): THash256;
begin
  Final(result, NoInit);
end;

function TSha3.Final512(NoInit: boolean): THash512;
begin
  Final(result, NoInit);
end;

procedure TSha3.Full(Buffer: pointer; Len: integer; out Digest: THash256);
begin
  Full(SHA3_256, Buffer, Len, @Digest, 256);
end;

procedure TSha3.Full(Buffer: pointer; Len: integer; out Digest: THash512);
begin
  Full(SHA3_512, Buffer, Len, @Digest, 512);
end;

procedure TSha3.Full(Algo: TSha3Algo; Buffer: pointer; Len: integer;
  Digest: pointer; DigestBits: integer);
begin
  Init(Algo);
  Update(Buffer, Len);
  Final(Digest, DigestBits);
end;

function TSha3.FullStr(Algo: TSha3Algo; Buffer: pointer;
  Len, DigestBits: integer): RawUtf8;
var
  tmp: THash512;
begin
  if DigestBits = 0 then
    DigestBits := SHA3_DEF_LEN[Algo];
  if DigestBits > 512 then
    ESynCrypto.RaiseUtf8('TSha3.FullStr(bits=%)?', [DigestBits]);
  Full(Algo, Buffer, Len, @tmp, DigestBits);
  result := mormot.core.text.BinToHex(@tmp, DigestBits shr 3);
  FillZero(tmp);
end;

procedure TSha3.Cypher(Key, Source, Dest: pointer; KeyLen, DataLen: integer;
  Algo: TSha3Algo);
begin
  if DataLen <= 0 then
    exit;
  if Source = Dest then
    ESynCrypto.RaiseU('Unexpected TSha3.Cypher(Source=Dest)');
  Full(Algo, Key, KeyLen, Dest, DataLen shl 3);
  XorMemory(Dest, Source, DataLen); // just as simple as that!
end;

function TSha3.Cypher(const Key, Source: RawByteString;
  Algo: TSha3Algo): RawByteString;
var
  len: PtrInt;
begin
  len := length(Source);
  Cypher(pointer(Key), pointer(Source),
    FastNewRawByteString(result, len), length(Key), len);
end;

procedure TSha3.InitCypher(Key: pointer; KeyLen: integer; Algo: TSha3Algo);
begin
  Init(Algo);
  Update(Key, KeyLen);
  Data.FinalBit_LSB(0, 0, nil, 0);
end;

procedure TSha3.InitCypher(const Key: RawByteString; Algo: TSha3Algo);
begin
  InitCypher(pointer(Key), length(Key), Algo);
end;

procedure TSha3.Cypher(Source, Dest: pointer; DataLen: integer);
begin
  if Source = Dest then
    ESynCrypto.RaiseU('Unexpected TSha3.Cypher(Source=Dest)');
  Final(Dest, DataLen shl 3, {noinit=}true); // in XOF mode
  XorMemory(Dest, Source, DataLen);
end;

function TSha3.Cypher(const Source: RawByteString): RawByteString;
var
  len: PtrInt;
begin
  len := length(Source);
  Cypher(pointer(Source), FastNewRawByteString(result, len), len);
end;

procedure TSha3.Done;
begin
  FillCharFast(self, SizeOf(self), 0);
end;


function ToText(algo: TSha3Algo): PShortString;
begin
  result := GetEnumName(TypeInfo(TSha3Algo), ord(algo));
end;


{ ****************** HMAC Authentication over SHA-256  }

{ THmacSha256 }

procedure THmacSha256.Init(key: pointer; keylen: integer);
var
  k0: THash512Rec;
begin
  FillZero(k0.b);
  if keylen > SizeOf(k0) then
    SHA.Full(key, keylen, k0.Lo)
  else
    MoveFast(key^, k0, keylen);
  Xor32By128(@step7data, @k0, 15, $5c5c5c5c);
  Xor32By128(@k0, @k0, 15, $36363636);
  SHA.Init;
  SHA.Update(@k0, SizeOf(k0));
  FillZero(k0.b);
end;

procedure THmacSha256.Init(const key: RawByteString);
begin
  Init(pointer(key), length(key));
end;

procedure THmacSha256.Update(msg: pointer; msglen: integer);
begin
  SHA.Update(msg, msglen);
end;

procedure THmacSha256.Update(const msg: THash128);
begin
  SHA.Update(@msg, SizeOf(msg));
end;

procedure THmacSha256.Update(const msg: THash256);
begin
  SHA.Update(@msg, SizeOf(msg));
end;

procedure THmacSha256.Update(const msg: RawByteString);
begin
  SHA.Update(pointer(msg), length(msg));
end;

procedure THmacSha256.UpdateBigEndian(c: cardinal);
begin
  SHA.UpdateBigEndian(c);
end;

procedure THmacSha256.Done(out result: TSha256Digest; NoInit: boolean);
begin
  SHA.Final(result, {NoInit=}true);
  SHA.Init;
  SHA.Update(@step7data, SizeOf(step7data));
  SHA.Update(@result, SizeOf(result));
  SHA.Final(result, NoInit);
  if not NoInit then
    FillZero(step7data.b);
end;

procedure THmacSha256.Done(out result: RawUtf8; NoInit: boolean);
var
  res: THash256;
begin
  Done(res, NoInit);
  BinToHexLower(@res, SizeOf(res), result);
  if not NoInit then
    FillZero(res);
end;

procedure THmacSha256.Compute(msg: pointer; msglen: integer;
  out result: TSha256Digest);
var
  temp: THmacSha256;
begin
  temp := self; // thread-safe copy
  temp.Update(msg, msglen);
  temp.Done(result);
end;

procedure HmacSha256(key, msg: pointer; keylen, msglen: integer;
  out result: TSha256Digest);
var
  mac: THmacSha256;
begin
  mac.Init(key, keylen);
  mac.Update(msg, msglen);
  mac.Done(result);
end;

procedure HmacSha256(const key, msg: RawByteString;
  out result: TSha256Digest);
begin
  HmacSha256(pointer(key), pointer(msg), length(key), length(msg), result);
end;

procedure HmacSha256(const key: TSha256Digest; const msg: RawByteString;
  out result: TSha256Digest);
begin
  HmacSha256(@key, pointer(msg), SizeOf(key), length(msg), result);
end;

procedure HmacSha256U(key: pointer; len: integer; const msg: array of RawByteString;
  out result: TSha256Digest; msgSeparator: AnsiChar);
var
  mac: THmacSha256;
  i: PtrInt;
begin
  mac.Init(key, len);
  for i := 0 to high(msg) do
  begin
    mac.Update(msg[i]);
    if (msgSeparator <> #0) and
       (i < high(msg)) then
      mac.Update(@msgSeparator, 1);
  end;
  mac.Done(result);
end;


{ ****************** PBKDF2 Key Derivation over SHA-256 and SHA-3 }

procedure Pbkdf2HmacSha256(const password, salt: RawByteString; count: integer;
  out result: TSha256Digest; const saltdefault: RawByteString; partnumber: integer);
var
  i: integer;
  tmp: TSha256Digest;
  mac, first: THmacSha256; // re-use SHA context for best performance
begin
  first.Init(pointer(password), length(password));
  mac := first;
  if salt = '' then
    mac.Update(saltdefault)
  else
    mac.Update(salt); 
  mac.UpdateBigEndian(partnumber); // e.g. $01000000 for default 1
  mac.Done(result, {noinit=}true);
  if count > 1 then
  begin
    tmp := result;
    for i := 2 to count do
    begin
      mac := first;
      mac.sha.Update(@tmp, SizeOf(tmp));
      mac.Done(tmp, true);
      XorMemory(@result, @tmp, SizeOf(result));
    end;
  end;
  FillcharFast(first, SizeOf(first), 0);
  FillcharFast(mac, SizeOf(mac), 0);
  FillZero(tmp);
end;

function Pbkdf2HmacSha256(const password, salt: RawByteString;
  count, destlen: cardinal): RawByteString;
var
  l, r, part, i: cardinal;
  ti: PHash256;
  tmp: TSha256Digest;
  mac, first: THmacSha256; // re-use SHA context for best performance
begin
  FastAssignNew(result);
  if (count = 0) or
     (count > 16 shl 20) or
     (destlen = 0) or
     (destlen > 512 shl 20) then
    exit;
  l := destlen shr 5;
  r := destlen - (l * 32); // mod
  if r <> 0 then
    inc(l); // ceil()
  // DK = T1 + T2 + .. + Tl with Ti = F(secret, salt, round, part)
  ti := FastNewString(l * 32); // pre-allocate destination buffer
  pointer(result) := ti;
  first.Init(pointer(password), length(password));
  if count = 1 then // optimze for this specific case e.g. from RawSCrypt()
  begin
    first.Update(salt);
    if l = 1 then
    begin
      first.UpdateBigEndian(1); // single part output
      first.Done(ti^, true);
    end
    else
      for part := 1 to l do
      begin
        mac := first;
        mac.UpdateBigEndian(part);
        mac.Done(ti^, {noinit=}part < l);
        inc(ti); // just concatenate each Ti
      end;
  end
  else
    for part := 1 to l do
    begin
      mac := first;
      mac.Update(salt);
      mac.UpdateBigEndian(part);
      mac.Done(ti^, true);
      tmp := ti^;
      for i := 2 to count do
      begin
        mac := first;
        mac.sha.Update(@tmp, SizeOf(tmp));
        mac.Done(tmp, true);
        XorMemory(pointer(ti), @tmp, SizeOf(ti^));
      end;
      inc(ti); // just concatenate each Ti
    end;
  FillcharFast(first, SizeOf(first), 0);
  if (count <> 1) or
     (l <> 1) then
    FillcharFast(mac, SizeOf(mac), 0);
  FillZero(tmp);
  if r <> 0 then
    FakeLength(result, destlen); // truncate to the expected destination size
end;

procedure Pbkdf2Sha3(algo: TSha3Algo; const password, salt: RawByteString;
  count: integer; result: PByte; resultbytes: integer);
var
  i: integer;
  tmp: RawByteString;
  mac, first: TSha3; // re-use SHA context for best performance
begin
  if resultbytes <= 0 then
    resultbytes := SHA3_DEF_LEN[algo] shr 3;
  pointer(tmp) := FastNewString(resultbytes);
  first.Init(algo);
  first.Update(password);
  mac := first;
  mac.Update(salt);
  mac.Final(pointer(tmp), resultbytes shl 3, true);
  MoveFast(pointer(tmp)^, result^, resultbytes);
  for i := 2 to count do
  begin
    mac := first;
    mac.Update(pointer(tmp), resultbytes);
    mac.Final(pointer(tmp), resultbytes shl 3, true);
    XorMemory(pointer(result), pointer(tmp), resultbytes);
  end;
  FillcharFast(mac, SizeOf(mac), 0);
  FillcharFast(first, SizeOf(first), 0);
  FillZero(tmp);
end;

procedure Pbkdf2Sha3Crypt(algo: TSha3Algo; const password, salt: RawByteString;
  count: integer; var data: RawByteString);
var
  key: RawByteString;
  len: integer;
begin
  len := length(data);
  if len = 0 then
    exit;
  pointer(key) := FastNewString(len);
  Pbkdf2Sha3(algo, password, salt, count, pointer(key), len);
  XorMemory(pointer(data), pointer(key), len);
  FillZero(key);
end;


{ ****************** Deprecated MD5 SHA-1 Algorithms }

{$ifndef ASMINTEL}

procedure MD5Transform(var buf: TMd5Buf; const in_: TMd5In);
var
  a, b, c, d: cardinal; // unrolled -> compiler will only use cpu registers :)
// the code below is very fast, and can be compared proudly against C or ASM
begin
  a := buf[0];
  b := buf[1];
  c := buf[2];
  d := buf[3];
  {$ifdef FPC} // uses faster built-in right rotate intrinsic
  inc(a, in_[0] + $d76aa478 + (d xor (b and (c xor d))));
  a := RolDWord(a, 7) + b;
  inc(d, in_[1] + $e8c7b756 + (c xor (a and (b xor c))));
  d := RolDWord(d, 12) + a;
  inc(c, in_[2] + $242070db + (b xor (d and (a xor b))));
  c := RolDWord(c, 17) + d;
  inc(b, in_[3] + $c1bdceee + (a xor (c and (d xor a))));
  b := RolDWord(b, 22) + c;
  inc(a, in_[4] + $f57c0faf + (d xor (b and (c xor d))));
  a := RolDWord(a, 7) + b;
  inc(d, in_[5] + $4787c62a + (c xor (a and (b xor c))));
  d := RolDWord(d, 12) + a;
  inc(c, in_[6] + $a8304613 + (b xor (d and (a xor b))));
  c := RolDWord(c, 17) + d;
  inc(b, in_[7] + $fd469501 + (a xor (c and (d xor a))));
  b := RolDWord(b, 22) + c;
  inc(a, in_[8] + $698098d8 + (d xor (b and (c xor d))));
  a := RolDWord(a, 7) + b;
  inc(d, in_[9] + $8b44f7af + (c xor (a and (b xor c))));
  d := RolDWord(d, 12) + a;
  inc(c, in_[10] + $ffff5bb1 + (b xor (d and (a xor b))));
  c := RolDWord(c, 17) + d;
  inc(b, in_[11] + $895cd7be + (a xor (c and (d xor a))));
  b := RolDWord(b, 22) + c;
  inc(a, in_[12] + $6b901122 + (d xor (b and (c xor d))));
  a := RolDWord(a, 7) + b;
  inc(d, in_[13] + $fd987193 + (c xor (a and (b xor c))));
  d := RolDWord(d, 12) + a;
  inc(c, in_[14] + $a679438e + (b xor (d and (a xor b))));
  c := RolDWord(c, 17) + d;
  inc(b, in_[15] + $49b40821 + (a xor (c and (d xor a))));
  b := RolDWord(b, 22) + c;
  inc(a, in_[1] + $f61e2562 + (c xor (d and (b xor c))));
  a := RolDWord(a, 5) + b;
  inc(d, in_[6] + $c040b340 + (b xor (c and (a xor b))));
  d := RolDWord(d, 9) + a;
  inc(c, in_[11] + $265e5a51 + (a xor (b and (d xor a))));
  c := RolDWord(c, 14) + d;
  inc(b, in_[0] + $e9b6c7aa + (d xor (a and (c xor d))));
  b := RolDWord(b, 20) + c;
  inc(a, in_[5] + $d62f105d + (c xor (d and (b xor c))));
  a := RolDWord(a, 5) + b;
  inc(d, in_[10] + $02441453 + (b xor (c and (a xor b))));
  d := RolDWord(d, 9) + a;
  inc(c, in_[15] + $d8a1e681 + (a xor (b and (d xor a))));
  c := RolDWord(c, 14) + d;
  inc(b, in_[4] + $e7d3fbc8 + (d xor (a and (c xor d))));
  b := RolDWord(b, 20) + c;
  inc(a, in_[9] + $21e1cde6 + (c xor (d and (b xor c))));
  a := RolDWord(a, 5) + b;
  inc(d, in_[14] + $c33707d6 + (b xor (c and (a xor b))));
  d := RolDWord(d, 9) + a;
  inc(c, in_[3] + $f4d50d87 + (a xor (b and (d xor a))));
  c := RolDWord(c, 14) + d;
  inc(b, in_[8] + $455a14ed + (d xor (a and (c xor d))));
  b := RolDWord(b, 20) + c;
  inc(a, in_[13] + $a9e3e905 + (c xor (d and (b xor c))));
  a := RolDWord(a, 5) + b;
  inc(d, in_[2] + $fcefa3f8 + (b xor (c and (a xor b))));
  d := RolDWord(d, 9) + a;
  inc(c, in_[7] + $676f02d9 + (a xor (b and (d xor a))));
  c := RolDWord(c, 14) + d;
  inc(b, in_[12] + $8d2a4c8a + (d xor (a and (c xor d))));
  b := RolDWord(b, 20) + c;
  inc(a, in_[5] + $fffa3942 + (b xor c xor d));
  a := RolDWord(a, 4) + b;
  inc(d, in_[8] + $8771f681 + (a xor b xor c));
  d := RolDWord(d, 11) + a;
  inc(c, in_[11] + $6d9d6122 + (d xor a xor b));
  c := RolDWord(c, 16) + d;
  inc(b, in_[14] + $fde5380c + (c xor d xor a));
  b := RolDWord(b, 23) + c;
  inc(a, in_[1] + $a4beea44 + (b xor c xor d));
  a := RolDWord(a, 4) + b;
  inc(d, in_[4] + $4bdecfa9 + (a xor b xor c));
  d := RolDWord(d, 11) + a;
  inc(c, in_[7] + $f6bb4b60 + (d xor a xor b));
  c := RolDWord(c, 16) + d;
  inc(b, in_[10] + $bebfbc70 + (c xor d xor a));
  b := RolDWord(b, 23) + c;
  inc(a, in_[13] + $289b7ec6 + (b xor c xor d));
  a := RolDWord(a, 4) + b;
  inc(d, in_[0] + $eaa127fa + (a xor b xor c));
  d := RolDWord(d, 11) + a;
  inc(c, in_[3] + $d4ef3085 + (d xor a xor b));
  c := RolDWord(c, 16) + d;
  inc(b, in_[6] + $04881d05 + (c xor d xor a));
  b := RolDWord(b, 23) + c;
  inc(a, in_[9] + $d9d4d039 + (b xor c xor d));
  a := RolDWord(a, 4) + b;
  inc(d, in_[12] + $e6db99e5 + (a xor b xor c));
  d := RolDWord(d, 11) + a;
  inc(c, in_[15] + $1fa27cf8 + (d xor a xor b));
  c := RolDWord(c, 16) + d;
  inc(b, in_[2] + $c4ac5665 + (c xor d xor a));
  b := RolDWord(b, 23) + c;
  inc(a, in_[0] + $f4292244 + (c xor (b or (not d))));
  a := RolDWord(a, 6) + b;
  inc(d, in_[7] + $432aff97 + (b xor (a or (not c))));
  d := RolDWord(d, 10) + a;
  inc(c, in_[14] + $ab9423a7 + (a xor (d or (not b))));
  c := RolDWord(c, 15) + d;
  inc(b, in_[5] + $fc93a039 + (d xor (c or (not a))));
  b := RolDWord(b, 21) + c;
  inc(a, in_[12] + $655b59c3 + (c xor (b or (not d))));
  a := RolDWord(a, 6) + b;
  inc(d, in_[3] + $8f0ccc92 + (b xor (a or (not c))));
  d := RolDWord(d, 10) + a;
  inc(c, in_[10] + $ffeff47d + (a xor (d or (not b))));
  c := RolDWord(c, 15) + d;
  inc(b, in_[1] + $85845dd1 + (d xor (c or (not a))));
  b := RolDWord(b, 21) + c;
  inc(a, in_[8] + $6fa87e4f + (c xor (b or (not d))));
  a := RolDWord(a, 6) + b;
  inc(d, in_[15] + $fe2ce6e0 + (b xor (a or (not c))));
  d := RolDWord(d, 10) + a;
  inc(c, in_[6] + $a3014314 + (a xor (d or (not b))));
  c := RolDWord(c, 15) + d;
  inc(b, in_[13] + $4e0811a1 + (d xor (c or (not a))));
  b := RolDWord(b, 21) + c;
  inc(a, in_[4] + $f7537e82 + (c xor (b or (not d))));
  a := RolDWord(a, 6) + b;
  inc(d, in_[11] + $bd3af235 + (b xor (a or (not c))));
  d := RolDWord(d, 10) + a;
  inc(c, in_[2] + $2ad7d2bb + (a xor (d or (not b))));
  c := RolDWord(c, 15) + d;
  inc(b, in_[9] + $eb86d391 + (d xor (c or (not a))));
  b := RolDWord(b, 21) + c;
  {$else}
  inc(a, in_[0] + $d76aa478 + (d xor (b and (c xor d))));
  a := ((a shl 7) or (a shr (32 - 7))) + b;
  inc(d, in_[1] + $e8c7b756 + (c xor (a and (b xor c))));
  d := ((d shl 12) or (d shr (32 - 12))) + a;
  inc(c, in_[2] + $242070db + (b xor (d and (a xor b))));
  c := ((c shl 17) or (c shr (32 - 17))) + d;
  inc(b, in_[3] + $c1bdceee + (a xor (c and (d xor a))));
  b := ((b shl 22) or (b shr (32 - 22))) + c;
  inc(a, in_[4] + $f57c0faf + (d xor (b and (c xor d))));
  a := ((a shl 7) or (a shr (32 - 7))) + b;
  inc(d, in_[5] + $4787c62a + (c xor (a and (b xor c))));
  d := ((d shl 12) or (d shr (32 - 12))) + a;
  inc(c, in_[6] + $a8304613 + (b xor (d and (a xor b))));
  c := ((c shl 17) or (c shr (32 - 17))) + d;
  inc(b, in_[7] + $fd469501 + (a xor (c and (d xor a))));
  b := ((b shl 22) or (b shr (32 - 22))) + c;
  inc(a, in_[8] + $698098d8 + (d xor (b and (c xor d))));
  a := ((a shl 7) or (a shr (32 - 7))) + b;
  inc(d, in_[9] + $8b44f7af + (c xor (a and (b xor c))));
  d := ((d shl 12) or (d shr (32 - 12))) + a;
  inc(c, in_[10] + $ffff5bb1 + (b xor (d and (a xor b))));
  c := ((c shl 17) or (c shr (32 - 17))) + d;
  inc(b, in_[11] + $895cd7be + (a xor (c and (d xor a))));
  b := ((b shl 22) or (b shr (32 - 22))) + c;
  inc(a, in_[12] + $6b901122 + (d xor (b and (c xor d))));
  a := ((a shl 7) or (a shr (32 - 7))) + b;
  inc(d, in_[13] + $fd987193 + (c xor (a and (b xor c))));
  d := ((d shl 12) or (d shr (32 - 12))) + a;
  inc(c, in_[14] + $a679438e + (b xor (d and (a xor b))));
  c := ((c shl 17) or (c shr (32 - 17))) + d;
  inc(b, in_[15] + $49b40821 + (a xor (c and (d xor a))));
  b := ((b shl 22) or (b shr (32 - 22))) + c;
  inc(a, in_[1] + $f61e2562 + (c xor (d and (b xor c))));
  a := ((a shl 5) or (a shr (32 - 5))) + b;
  inc(d, in_[6] + $c040b340 + (b xor (c and (a xor b))));
  d := ((d shl 9) or (d shr (32 - 9))) + a;
  inc(c, in_[11] + $265e5a51 + (a xor (b and (d xor a))));
  c := ((c shl 14) or (c shr (32 - 14))) + d;
  inc(b, in_[0] + $e9b6c7aa + (d xor (a and (c xor d))));
  b := ((b shl 20) or (b shr (32 - 20))) + c;
  inc(a, in_[5] + $d62f105d + (c xor (d and (b xor c))));
  a := ((a shl 5) or (a shr (32 - 5))) + b;
  inc(d, in_[10] + $02441453 + (b xor (c and (a xor b))));
  d := ((d shl 9) or (d shr (32 - 9))) + a;
  inc(c, in_[15] + $d8a1e681 + (a xor (b and (d xor a))));
  c := ((c shl 14) or (c shr (32 - 14))) + d;
  inc(b, in_[4] + $e7d3fbc8 + (d xor (a and (c xor d))));
  b := ((b shl 20) or (b shr (32 - 20))) + c;
  inc(a, in_[9] + $21e1cde6 + (c xor (d and (b xor c))));
  a := ((a shl 5) or (a shr (32 - 5))) + b;
  inc(d, in_[14] + $c33707d6 + (b xor (c and (a xor b))));
  d := ((d shl 9) or (d shr (32 - 9))) + a;
  inc(c, in_[3] + $f4d50d87 + (a xor (b and (d xor a))));
  c := ((c shl 14) or (c shr (32 - 14))) + d;
  inc(b, in_[8] + $455a14ed + (d xor (a and (c xor d))));
  b := ((b shl 20) or (b shr (32 - 20))) + c;
  inc(a, in_[13] + $a9e3e905 + (c xor (d and (b xor c))));
  a := ((a shl 5) or (a shr (32 - 5))) + b;
  inc(d, in_[2] + $fcefa3f8 + (b xor (c and (a xor b))));
  d := ((d shl 9) or (d shr (32 - 9))) + a;
  inc(c, in_[7] + $676f02d9 + (a xor (b and (d xor a))));
  c := ((c shl 14) or (c shr (32 - 14))) + d;
  inc(b, in_[12] + $8d2a4c8a + (d xor (a and (c xor d))));
  b := ((b shl 20) or (b shr (32 - 20))) + c;
  inc(a, in_[5] + $fffa3942 + (b xor c xor d));
  a := ((a shl 4) or (a shr (32 - 4))) + b;
  inc(d, in_[8] + $8771f681 + (a xor b xor c));
  d := ((d shl 11) or (d shr (32 - 11))) + a;
  inc(c, in_[11] + $6d9d6122 + (d xor a xor b));
  c := ((c shl 16) or (c shr (32 - 16))) + d;
  inc(b, in_[14] + $fde5380c + (c xor d xor a));
  b := ((b shl 23) or (b shr (32 - 23))) + c;
  inc(a, in_[1] + $a4beea44 + (b xor c xor d));
  a := ((a shl 4) or (a shr (32 - 4))) + b;
  inc(d, in_[4] + $4bdecfa9 + (a xor b xor c));
  d := ((d shl 11) or (d shr (32 - 11))) + a;
  inc(c, in_[7] + $f6bb4b60 + (d xor a xor b));
  c := ((c shl 16) or (c shr (32 - 16))) + d;
  inc(b, in_[10] + $bebfbc70 + (c xor d xor a));
  b := ((b shl 23) or (b shr (32 - 23))) + c;
  inc(a, in_[13] + $289b7ec6 + (b xor c xor d));
  a := ((a shl 4) or (a shr (32 - 4))) + b;
  inc(d, in_[0] + $eaa127fa + (a xor b xor c));
  d := ((d shl 11) or (d shr (32 - 11))) + a;
  inc(c, in_[3] + $d4ef3085 + (d xor a xor b));
  c := ((c shl 16) or (c shr (32 - 16))) + d;
  inc(b, in_[6] + $04881d05 + (c xor d xor a));
  b := ((b shl 23) or (b shr (32 - 23))) + c;
  inc(a, in_[9] + $d9d4d039 + (b xor c xor d));
  a := ((a shl 4) or (a shr (32 - 4))) + b;
  inc(d, in_[12] + $e6db99e5 + (a xor b xor c));
  d := ((d shl 11) or (d shr (32 - 11))) + a;
  inc(c, in_[15] + $1fa27cf8 + (d xor a xor b));
  c := ((c shl 16) or (c shr (32 - 16))) + d;
  inc(b, in_[2] + $c4ac5665 + (c xor d xor a));
  b := ((b shl 23) or (b shr (32 - 23))) + c;
  inc(a, in_[0] + $f4292244 + (c xor (b or (not d))));
  a := ((a shl 6) or (a shr (32 - 6))) + b;
  inc(d, in_[7] + $432aff97 + (b xor (a or (not c))));
  d := ((d shl 10) or (d shr (32 - 10))) + a;
  inc(c, in_[14] + $ab9423a7 + (a xor (d or (not b))));
  c := ((c shl 15) or (c shr (32 - 15))) + d;
  inc(b, in_[5] + $fc93a039 + (d xor (c or (not a))));
  b := ((b shl 21) or (b shr (32 - 21))) + c;
  inc(a, in_[12] + $655b59c3 + (c xor (b or (not d))));
  a := ((a shl 6) or (a shr (32 - 6))) + b;
  inc(d, in_[3] + $8f0ccc92 + (b xor (a or (not c))));
  d := ((d shl 10) or (d shr (32 - 10))) + a;
  inc(c, in_[10] + $ffeff47d + (a xor (d or (not b))));
  c := ((c shl 15) or (c shr (32 - 15))) + d;
  inc(b, in_[1] + $85845dd1 + (d xor (c or (not a))));
  b := ((b shl 21) or (b shr (32 - 21))) + c;
  inc(a, in_[8] + $6fa87e4f + (c xor (b or (not d))));
  a := ((a shl 6) or (a shr (32 - 6))) + b;
  inc(d, in_[15] + $fe2ce6e0 + (b xor (a or (not c))));
  d := ((d shl 10) or (d shr (32 - 10))) + a;
  inc(c, in_[6] + $a3014314 + (a xor (d or (not b))));
  c := ((c shl 15) or (c shr (32 - 15))) + d;
  inc(b, in_[13] + $4e0811a1 + (d xor (c or (not a))));
  b := ((b shl 21) or (b shr (32 - 21))) + c;
  inc(a, in_[4] + $f7537e82 + (c xor (b or (not d))));
  a := ((a shl 6) or (a shr (32 - 6))) + b;
  inc(d, in_[11] + $bd3af235 + (b xor (a or (not c))));
  d := ((d shl 10) or (d shr (32 - 10))) + a;
  inc(c, in_[2] + $2ad7d2bb + (a xor (d or (not b))));
  c := ((c shl 15) or (c shr (32 - 15))) + d;
  inc(b, in_[9] + $eb86d391 + (d xor (c or (not a))));
  b := ((b shl 21) or (b shr (32 - 21))) + c;
  {$endif FPC}
  inc(buf[0], a);
  inc(buf[1], b);
  inc(buf[2], c);
  inc(buf[3], d);
end;

{$endif ASMINTEL}

{$ifndef FPC} // this operation is an intrinsic with the FPC compiler
function RolDWord(value: cardinal; count: integer): cardinal;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := (value shl count) or (value shr (32 - count));
end;
{$endif FPC}


{ TMd5 }

procedure TMd5.Init(process: pointer);
begin
  buf[0] := $67452301;
  buf[1] := $efcdab89;
  buf[2] := $98badcfe;
  buf[3] := $10325476;
  bytes[0] := 0;
  bytes[1] := 0;
  if process = nil then
    process := @MD5Transform;
  transform := process;
end;

function TMd5.Final: TMd5Digest;
begin
  Finalize;
  result := TMd5Digest(buf);
end;

procedure TMd5.Final(out result: TMd5Digest; aNoInit: boolean);
begin
  Finalize;
  result := TMd5Digest(buf);
  if not aNoInit then
    Init;
end;

procedure TMd5.Finalize;
var
  count: integer;
  p: PByte;
begin
  count := bytes[0] and $3f;  // number of pending bytes in
  p := @in_;
  inc(p, count);
  // Set the first char of padding to 0x80.  There is always room
  p^ := $80;
  inc(p);
  // Bytes of padding needed to make 56 bytes (-8..55)
  count := 55 - count;
  if count < 0 then
  begin
    // Padding forces an extra block
    FillcharFast(p^, count + 8, 0);
    transform(buf, in_);
    p := @in_;
    count := 56;
  end;
  FillcharFast(p^, count, 0);
  // Append length in bits and transform
  in_[14] := bytes[0] shl 3;
  in_[15] := (bytes[1] shl 3) or (bytes[0] shr 29);
  transform(buf, in_);
end;

procedure TMd5.Full(Buffer: pointer; Len: integer; out Digest: TMd5Digest);
begin
  Init;
  bytes[0] := Len;
  while Len >= SizeOf(TMd5In) do
  begin
    transform(buf, PMd5In(Buffer)^);
    inc(PMd5In(Buffer));
    dec(Len, SizeOf(TMd5In));
  end;
  MoveFast(Buffer^, in_, Len);
  Buffer := PAnsiChar(@in_) + Len;
  PByte(Buffer)^ := $80;
  inc(PByte(Buffer));
  Len := 55 - Len;
  if Len >= 0 then
    FillcharFast(Buffer^, Len, 0)
  else
  begin
    FillcharFast(Buffer^, Len + 8, 0);
    transform(buf, in_);
    FillcharFast(in_, 56, 0);
  end;
  Len := bytes[0];
  in_[14] := Len shl 3;
  in_[15] := Len shr 29;
  transform(buf, in_);
  Digest := TMd5Digest(buf);
end;

procedure TMd5.Update(const buffer; len: cardinal);
var
  p: PMd5In;
  t, i: cardinal;
begin
  if len = 0 then
    exit;
  p := @buffer;
  // Update byte count
  t := bytes[0];
  inc(bytes[0], len);
  if bytes[0] < t then
    // 64 bit carry from low to high
    inc(bytes[1]);
  t := 64 - (t and 63);  // space available in in_ (at least 1)
  if t > len then
  begin
    MoveFast(p^, PAnsiChar(@in_)[64 - t], len);
    exit;
  end;
  // First chunk is an odd size
  MoveFast(p^, PAnsiChar(@in_)[64 - t], t);
  transform(buf, in_);
  inc(PByte(p), t);
  dec(len, t);
  // Process data in 64-byte chunks
  for i := 1 to len shr 6 do
  begin
    transform(buf, p^);
    inc(p);
  end;
  // handle any remaining bytes of data
  MoveFast(p^, in_, len and 63);
end;

procedure TMd5.Update(const Buffer: RawByteString);
begin
  Update(pointer(Buffer)^, length(Buffer));
end;


function Md5Buf(const Buffer; Len: cardinal): TMd5Digest;
var
  md: TMd5;
begin
  md.Full(@Buffer, Len, result);
end;

function HTDigest(const user, realm, pass: RawByteString): RawUtf8;
// apache-compatible: agent007:download area:8364d0044ef57b3defcfa141e8f77b65
//    hash=`echo -n "$user:$realm:$pass" | md5sum | cut -b -32`
//    echo "$user:$realm:$hash"
var
  tmp: RawUtf8;
begin
  FormatUtf8('%:%:', [user, realm], tmp);
  result := tmp;
  Append(tmp, pass);
  Append(result, Md5(tmp));
end;


{ TSha1 }

{$ifndef ASMINTEL}
procedure Sha1ExpandMessageBlocks(W: PCardinalArray; n: cardinal);
var
  x: cardinal;
begin
  repeat
    x := W[16 - 16] xor W[16 - 14] xor W[16 - 8] xor W[16 - 3];
    W[16] := (x shl 1) or (x shr 31);
    x := W[16 - 16 + 1] xor W[16 - 14 + 1] xor W[16 - 8 + 1] xor W[16 - 3 + 1];
    W[16 + 1] := (x shl 1) or (x shr 31);
    W := @W[2];
    dec(n, 2);
  until n = 0;
end;
{$endif ASMINTEL}

procedure Sha1CompressPas(var Hash: TShaHash; Data: PByteArray);
var
  A, B, C, D, E: cardinal; // will efficiently use registers on x86_64/arm
  W: array[0..79] of cardinal;
begin
  // init W[] + A..E
  bswap256(@Data[0],  @W[0]);
  bswap256(@Data[32], @W[8]);
  Sha1ExpandMessageBlocks(@W, 80 - 16);
  A := Hash.A;
  B := Hash.B;
  C := Hash.C;
  D := Hash.D;
  E := Hash.E;
  // unrolled loop -> all is computed in cpu registers
  // note: FPC detects "(A shl 5) or (A shr 27)" pattern into "RolDWord(A,5)" :)
  inc(E, ((A shl 5) or (A shr 27)) + (D xor (B and (C xor D))) + $5A827999 + W[0]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (C xor (A and (B xor C))) + $5A827999 + W[1]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (B xor (E and (A xor B))) + $5A827999 + W[2]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (A xor (D and (E xor A))) + $5A827999 + W[3]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (E xor (C and (D xor E))) + $5A827999 + W[4]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (D xor (B and (C xor D))) + $5A827999 + W[5]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (C xor (A and (B xor C))) + $5A827999 + W[6]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (B xor (E and (A xor B))) + $5A827999 + W[7]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (A xor (D and (E xor A))) + $5A827999 + W[8]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (E xor (C and (D xor E))) + $5A827999 + W[9]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (D xor (B and (C xor D))) + $5A827999 + W[10]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (C xor (A and (B xor C))) + $5A827999 + W[11]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (B xor (E and (A xor B))) + $5A827999 + W[12]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (A xor (D and (E xor A))) + $5A827999 + W[13]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (E xor (C and (D xor E))) + $5A827999 + W[14]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (D xor (B and (C xor D))) + $5A827999 + W[15]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (C xor (A and (B xor C))) + $5A827999 + W[16]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (B xor (E and (A xor B))) + $5A827999 + W[17]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (A xor (D and (E xor A))) + $5A827999 + W[18]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (E xor (C and (D xor E))) + $5A827999 + W[19]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $6ED9EBA1 + W[20]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $6ED9EBA1 + W[21]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $6ED9EBA1 + W[22]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $6ED9EBA1 + W[23]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $6ED9EBA1 + W[24]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $6ED9EBA1 + W[25]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $6ED9EBA1 + W[26]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $6ED9EBA1 + W[27]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $6ED9EBA1 + W[28]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $6ED9EBA1 + W[29]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $6ED9EBA1 + W[30]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $6ED9EBA1 + W[31]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $6ED9EBA1 + W[32]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $6ED9EBA1 + W[33]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $6ED9EBA1 + W[34]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $6ED9EBA1 + W[35]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $6ED9EBA1 + W[36]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $6ED9EBA1 + W[37]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $6ED9EBA1 + W[38]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $6ED9EBA1 + W[39]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + ((B and C) or (D and (B or C))) + $8F1BBCDC + W[40]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + ((A and B) or (C and (A or B))) + $8F1BBCDC + W[41]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + ((E and A) or (B and (E or A))) + $8F1BBCDC + W[42]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + ((D and E) or (A and (D or E))) + $8F1BBCDC + W[43]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + ((C and D) or (E and (C or D))) + $8F1BBCDC + W[44]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + ((B and C) or (D and (B or C))) + $8F1BBCDC + W[45]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + ((A and B) or (C and (A or B))) + $8F1BBCDC + W[46]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + ((E and A) or (B and (E or A))) + $8F1BBCDC + W[47]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + ((D and E) or (A and (D or E))) + $8F1BBCDC + W[48]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + ((C and D) or (E and (C or D))) + $8F1BBCDC + W[49]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + ((B and C) or (D and (B or C))) + $8F1BBCDC + W[50]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + ((A and B) or (C and (A or B))) + $8F1BBCDC + W[51]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + ((E and A) or (B and (E or A))) + $8F1BBCDC + W[52]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + ((D and E) or (A and (D or E))) + $8F1BBCDC + W[53]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + ((C and D) or (E and (C or D))) + $8F1BBCDC + W[54]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + ((B and C) or (D and (B or C))) + $8F1BBCDC + W[55]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + ((A and B) or (C and (A or B))) + $8F1BBCDC + W[56]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + ((E and A) or (B and (E or A))) + $8F1BBCDC + W[57]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + ((D and E) or (A and (D or E))) + $8F1BBCDC + W[58]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + ((C and D) or (E and (C or D))) + $8F1BBCDC + W[59]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $CA62C1D6 + W[60]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $CA62C1D6 + W[61]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $CA62C1D6 + W[62]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $CA62C1D6 + W[63]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $CA62C1D6 + W[64]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $CA62C1D6 + W[65]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $CA62C1D6 + W[66]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $CA62C1D6 + W[67]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $CA62C1D6 + W[68]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $CA62C1D6 + W[69]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $CA62C1D6 + W[70]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $CA62C1D6 + W[71]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $CA62C1D6 + W[72]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $CA62C1D6 + W[73]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $CA62C1D6 + W[74]);
  C := (C shl 30) or (C shr 2);
  inc(E, ((A shl 5) or (A shr 27)) + (B xor C xor D) + $CA62C1D6 + W[75]);
  B := (B shl 30) or (B shr 2);
  inc(D, ((E shl 5) or (E shr 27)) + (A xor B xor C) + $CA62C1D6 + W[76]);
  A := (A shl 30) or (A shr 2);
  inc(C, ((D shl 5) or (D shr 27)) + (E xor A xor B) + $CA62C1D6 + W[77]);
  E := (E shl 30) or (E shr 2);
  inc(B, ((C shl 5) or (C shr 27)) + (D xor E xor A) + $CA62C1D6 + W[78]);
  D := (D shl 30) or (D shr 2);
  inc(A, ((B shl 5) or (B shr 27)) + (C xor D xor E) + $CA62C1D6 + W[79]);
  C := (C shl 30) or (C shr 2);
  // Calculate new working hash
  inc(Hash.A, A);
  inc(Hash.B, B);
  inc(Hash.C, C);
  inc(Hash.D, D);
  inc(Hash.E, E);
end;

procedure TSha1.Final(out Digest: TSha1Digest; NoInit: boolean);
begin
  // 1. append bit '1' after Buffer
  Data.Buffer[Data.Index] := $80;
  FillcharFast(Data.Buffer[Data.Index + 1], 63 - Data.Index, 0);
  // 2. Compress if more than 448-bit, (no room for 64 bit length)
  if Data.Index >= 56 then
  begin
    RawSha1Compress(Data.Hash, @Data.Buffer);
    FillcharFast(Data.Buffer, 56, 0);
  end;
  // Write 64 bit Buffer length into the last bits of the last block
  // (in big endian format) and do a final compress
  PCardinal(@Data.Buffer[56])^ := bswap32(TQWordRec(Data.MLen).h);
  PCardinal(@Data.Buffer[60])^ := bswap32(TQWordRec(Data.MLen).L);
  {$ifdef ASMX64NOTPIC}
  if cfSHA in CpuFeatures then
    Sha1ni(Data.Buffer, Data.Hash, 64)     // Intel SHA HW opcodes
  else
  {$endif ASMX64NOTPIC}
    Sha1CompressPas(TShaHash(Data.Hash), @Data.Buffer); // regular code
  // Hash -> Digest to little endian format
  bswap160(@Data.Hash, @Digest);
  // Clear Data
  if not NoInit then
    Init;
end;

function TSha1.Final(NoInit: boolean): TSha1Digest;
begin
  Final(result, NoInit);
end;

procedure TSha1.Full(Buffer: pointer; Len: integer; out Digest: TSha1Digest);
begin
  Init;
  Update(Buffer, Len);
  Final(Digest);
end;

procedure TSha1.Init;
begin
  Data.Hash.c[0] := $67452301;
  Data.Hash.c[1] := $EFCDAB89;
  Data.Hash.c[2] := $98BADCFE;
  Data.Hash.c[3] := $10325476;
  Data.Hash.c[4] := $C3D2E1F0;
  FillcharFast(Data.MLen, SizeOf(Data) - SizeOf(Data.Hash), 0);
end;

procedure TSha1.Update(Buffer: pointer; Len: integer);
var
  aLen: integer;
begin
  if Buffer = nil then
    exit; // avoid GPF
  inc(Data.MLen, QWord(cardinal(Len)) shl 3);
  while Len > 0 do
  begin
    aLen := SizeOf(Data.Buffer) - Data.Index;
    if aLen <= Len then
    begin
      if Data.Index <> 0 then
      begin
        MoveFast(Buffer^, Data.Buffer[Data.Index], aLen);
        RawSha1Compress(Data.Hash, @Data.Buffer);
        Data.Index := 0;
      end
      else
        // direct compression to avoid uneeded temporary copy
        {$ifdef ASMX64NOTPIC}
        if cfSHA in CpuFeatures then
        begin
          aLen := Len and (not 63);
          Sha1ni(Buffer^, Data.Hash, aLen);    // Intel SHA HW opcodes
        end
        else
        {$endif ASMX64NOTPIC}
          Sha1CompressPas(TShaHash(Data.Hash), Buffer); // regular code
      dec(Len, aLen);
      inc(PByte(Buffer), aLen);
    end
    else
    begin
      MoveFast(Buffer^, Data.Buffer[Data.Index], Len);
      inc(Data.Index, Len);
      break;
    end;
  end;
end;

procedure TSha1.Update(const Buffer: RawByteString);
begin
  Update(pointer(Buffer), length(Buffer));
end;

procedure RawSha1Compress(var Hash; Data: pointer);
begin
  {$ifdef ASMX64NOTPIC}
  if cfSHA in CpuFeatures then
    Sha1ni(Data^, Hash, 64)     // Intel SHA HW opcodes
  else
  {$endif ASMX64NOTPIC}
    Sha1CompressPas(TShaHash(Hash), Data); // regular code
end;

procedure RawMd5Compress(var Hash; Data: pointer);
begin
  MD5Transform(TMd5Buf(Hash), PMd5In(Data)^);
end;


{ ****************** Digest/Hash to Hexadecimal Text Conversion }

procedure AesBlockToShortString(const block: TAesBlock; out result: TShort32);
begin
  result[0] := #32;
  mormot.core.text.BinToHex(@block, @result[1], 16);
end;

function AesBlockToShortString(const block: TAesBlock): TShort32;
begin
  AesBlockToShortString(block, result);
end;

function AesBlockToString(const block: TAesBlock): RawUtf8;
begin
  mormot.core.text.BinToHex(@block, FastSetString(result, 32), 16);
end;

function Md5(const s: RawByteString): RawUtf8;
var
  md: TMd5;
  dig: TMd5Digest;
begin
  md.Full(pointer(s), Length(s), dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Md5DigestToString(const dig: TMd5Digest): RawUtf8;
begin
  BinToHexLower(@dig, SizeOf(dig), result);
end;

function Md5StringToDigest(const Source: RawUtf8; out Dest: TMd5Digest): boolean;
begin
  result := mormot.core.text.HexToBin(pointer(Source), @Dest, SizeOf(Dest));
end;

function Sha1(const s: RawByteString): RawUtf8;
var
  sha: TSha1;
  dig: TSha1Digest;
begin
  sha.Full(pointer(s), length(s), dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha1DigestToString(const dig: TSha1Digest): RawUtf8;
begin
  BinToHexLower(@dig, SizeOf(dig), result);
end;

function Sha1StringToDigest(const Source: RawUtf8; out Dest: TSha1Digest): boolean;
begin
  result := mormot.core.text.HexToBin(pointer(Source), @Dest, SizeOf(Dest));
end;

function Sha224(const s: RawByteString): RawUtf8;
begin
  result := Sha224(pointer(s), length(s));
end;

function Sha224(Data: pointer; Len: integer): RawUtf8;
var
  sha: TSha256;
  dig: TSha224Digest;
begin
  sha.Full224(Data, Len, dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha224DigestToString(const dig: TSha224Digest): RawUtf8;
begin
  BinToHexLower(@dig, SizeOf(dig), result);
end;

function Sha224StringToDigest(const Source: RawUtf8; out Dest: TSha224Digest): boolean;
begin
  result := mormot.core.text.HexToBin(pointer(Source), @Dest, SizeOf(Dest));
end;

function Sha256(const s: RawByteString): RawUtf8;
begin
  result := Sha256(pointer(s), length(s));
end;

function Sha256(Data: pointer; Len: integer): RawUtf8;
var
  sha: TSha256;
  dig: TSha256Digest;
begin
  sha.Full(Data, Len, dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha256U(const s: array of RawByteString): RawUtf8;
var
  i: PtrInt;
  sha: TSha256;
  dig: TSha256Digest;
begin
  sha.Init;
  for i := 0 to high(s) do
    sha.Update(s[i]);
  sha.Final(dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha256DigestToString(const dig: TSha256Digest): RawUtf8;
begin
  BinToHexLower(@dig, SizeOf(dig), result);
end;

function Sha256StringToDigest(const Source: RawUtf8; out Dest: TSha256Digest): boolean;
begin
  result := mormot.core.text.HexToBin(pointer(Source), @Dest, SizeOf(Dest));
end;

function Sha384DigestToString(const dig: TSha384Digest): RawUtf8;
begin
  BinToHexLower(@dig, SizeOf(dig), result);
end;

function Sha384(const s: RawByteString): RawUtf8;
var
  sha: TSha384;
  dig: TSha384Digest;
begin
  sha.Full(pointer(s), length(s), dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha512_256(const s: RawByteString): RawUtf8;
var
  sha: TSha512_256;
  dig: TSha256Digest;
begin
  sha.Full(pointer(s), length(s), dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha512DigestToString(const dig: TSha512Digest): RawUtf8;
begin
  BinToHexLower(@dig, SizeOf(dig), result);
end;

function Sha512(const s: RawByteString): RawUtf8;
var
  sha: TSha512;
  dig: TSha512Digest;
begin
  sha.Full(pointer(s), length(s), dig);
  BinToHexLower(@dig, SizeOf(dig), result);
  FillZero(dig);
end;

function Sha3(Algo: TSha3Algo; const s: RawByteString; DigestBits: integer): RawUtf8;
begin
  result := Sha3(Algo, pointer(s), length(s), DigestBits);
end;

function Sha3(Algo: TSha3Algo; Buffer: pointer; Len, DigestBits: integer): RawUtf8;
var
  sha: TSha3;
begin
  result := sha.FullStr(Algo, Buffer, Len, DigestBits);
end;

procedure Keccak256Full(Buffer: pointer; Len: integer; out Digest: THash256);
var
  sha: TSha3;
begin
  sha.Full(KECCAK_256, Buffer, Len, @Digest, 256);
end;

function Keccak256(const s: RawByteString): RawUtf8;
var
  dig: THash256;
begin
  Keccak256Full(pointer(s), length(s), dig);
  BinToHexLower(@dig, SizeOf(dig), result);
end;

// required by read_h -> deprecated even if available with PUREMORMOT2
procedure Sha256Weak(const s: RawByteString; out Digest: TSha256Digest);
var
  l: integer;
  P: PAnsiChar;
  sha: TSha256;
  tmp: TByteToByte;
begin
  l := length(s);
  P := pointer(s);
  if l < SizeOf(tmp) then // add some padding up to 256 bytes
  begin
    FillcharFast(tmp, SizeOf(tmp), l);
    if l > 0 then
      MoveFast(P^, tmp, l);
    sha.Full(@tmp, SizeOf(tmp), Digest);
  end
  else
    sha.Full(P, l, Digest);
end;


{ ************ Non Cryptographic Random Generators for Testing or IV Filling }

var
  rnd128safe: TLightLock; // explicit local variable for aarch64 alignment
  rnd128gen: TAes;        // dedicated thread-safe AES-CTR with 64-bit counter

procedure Random128(iv, iv2: PAesBlock);
var
  aes: PAes;
begin
  rnd128safe.Lock;                  // thread safe with minimal contention
  aes := @rnd128gen;
  if PPtrUInt(aes)^ = 0 then
    PAes(aes)^.EncryptInitRandom;   // initialize AES-128 (or AES-256 if HW AES)
  iv^ := aes^.iv.b;                 // AES-CTR with little endian 64-bit counter
  inc(aes^.iv.Lo);                  // overflow after 268,435,456 TB of output
  if iv2 <> nil then
  begin
    iv2^ := aes^.iv.b;              // additional 128-bit
    inc(aes^.iv.Lo);
  end;
  rnd128safe.UnLock;
  aes^.DoBlock(aes^, iv^, iv^);     // thread-safe non-blocking process
  if iv2 <> nil then
    aes^.DoBlock(aes^, iv2^, iv2^); // optional 256-bit output
end;

procedure Random128(var Value: RawByteString);
begin
  Random128(FastNewRawByteString(Value, SizeOf(TAesBlock)));
end;

function RandomLecuyer(var rnd: TLecuyer): PLecuyer;
begin
  Random128(@rnd);    // 88-bit seed from our CSPRNG
  rnd.SeedGenerator;  // inlined TLecuyer.Seed
  result := @rnd;
end;

function Random9Digits: cardinal;
var
  rnd: THash128Rec;
begin
  Random128(@rnd);    // unpredictable
  result := rnd.c0 mod 900000000;
  if result = 0 then
    result := rnd.c1 mod 900000000;
  if result = 0 then
    result := rnd.c2 mod 900000000;
  FillZero(rnd.b);    // anti forensic
  if result <> 0 then // only 1 in 7 x 10^26 probability
    inc(result, 100000000);
end;

function IsRandomGuid(u: PHash128): boolean;
begin
  result := ((u[7] and $f0) = $40) and ((u[8] and $c0) = $80);
end;

procedure RandomGuid(out result: TGuid);
begin
  Random128(@result); // 122-bit seed from our CSPRNG
  MakeRandomGuid(@result);
end;

function RandomGuid: TGuid;
begin
  RandomGuid(result);
end;

procedure IdentifierGuid(const name: RawUtf8; out guid: TGuid;
  const namespace: TGuid);
var
  sha1: TSha1;
  dig: TSha1Digest;
  be: TGuid absolute dig; // hash over big endian values
begin
  be := namespace;
  SwapGuid(be);
  sha1.Init;
  sha1.Update(@be, SizeOf(be));
  sha1.Update(name);
  sha1.Final(dig, {noinit=}true);
  SwapGuid(PGuid(@dig)^);
  dig[7] := (dig[7] and $0f) or $50; // mark as version 5 = name-based GUID
  dig[8] := (dig[8] and $3f) or $80; // set variant as per RFC 4122
  guid := PGuid(@dig)^;
end;

const
  DOTNET_NAMESPACE: TGuid = '{b22d2c48-90c3-c847-87f8-1a15bfc130fb}';

procedure DotNetIdentifierGuid(const name: RawUtf8; out guid: TGuid);
var
  sha1: TSha1;
  dig: TSha1Digest;
  up: RawUtf8;
  n: PtrInt;
  tmp: TSynTempBuffer;
begin
  FillZero(guid);
  UpperCaseCopy(name, up);           // normalize identifier to uppercase
  n := Utf8DecodeToUnicode(up, tmp); // UTF-16 little endian
  if n = 0 then
    exit;
  bswap16array(tmp.buf, n);  // UTF-16 big endian conversion
  sha1.Init;
  sha1.Update(@DOTNET_NAMESPACE, SizeOf(DOTNET_NAMESPACE));
  sha1.Update(tmp.buf, n * 2);
  sha1.Final(dig, {noinit=}true);
  tmp.Done; // unlikely
  dig[7] := (dig[7] and $0f) or $50; // mark as version 5 = name-based GUID
  guid := PGuid(@dig)^;
end;

function IsIdentifierGuid(u: PHash128): boolean;
begin
  result := (u[7] and $f0) = $50; // version 5 = name-based GUID
end;

threadvar // do not make public for compilation within Delphi packages
  _RandomTests: TLecuyer; // 16 bytes per thread for each TLecuyer generator

function ThreadRandom: PLecuyer;
begin
  result := @_RandomTests;
  if PPtrUInt(result)^ = 0 then
    RandomLecuyer(result^); // 88-bit seed from our CSPRNG once per thread
end;

{$ifndef PUREMORMOT2}
function Lecuyer: PLecuyer;
begin
  result := ThreadRandom;
end;
{$endif PUREMORMOT2}

function RandomByteString(Count: integer; var Dest; CodePage: cardinal): pointer;
begin
  FastSetStringCP(Dest, nil, Count, CodePage);
  ThreadRandom.Fill(pointer(Dest), Count);
  result := pointer(Dest);
end;

procedure _Random2WinAnsi(p: PByte; n: integer);
var
  c: byte;
begin
  if n <> 0 then
    repeat
      c := p^;         // in two steps for FPC
      c := c and 127;  // in range 00..7f +$20 = 20..9f
      case c of        // note: 81, 8d, 8f, 90, 9d are unused in CP1252
        $5f .. $6f:
          inc(c, $60); // 80..$8f -> c0..cf uppercase accents (7f=DEL)
        $70 .. $7f:
          inc(c, $70); // 90..9f -> e0..ef lowercase accents
      else
        inc(c, $20);   // -> 20..7e chars (' '..'~' range)
      end;
      p^ := c;
      inc(p);
      dec(n);
    until n = 0;
end;

function RandomWinAnsi(CharCount: integer): WinAnsiString;
begin
  _Random2WinAnsi(RandomByteString(CharCount, result, CP_WINANSI), CharCount);
end;

function RandomAnsi7(CharCount, CodePage: integer): RawByteString;
var
  i: PtrInt;
  R: PByteArray;
begin
  R := RandomByteString(CharCount, result, CodePage);
  for i := 0 to CharCount - 1 do
    R[i] := (R[i] mod 95) + 32; // [' ' .. #$7e] (#126=tilde) range
end;

procedure InitRandom64(chars64: PAnsiChar; count: integer; var result: RawUtf8);
var
  i: PtrInt;
  R: PAnsiChar;
begin
  R := RandomByteString(count, result, CP_UTF8);
  for i := 0 to count - 1 do
    R[i] := chars64[PtrUInt(R[i]) and 63];
end;

const
  IDENT_CHARS: TChar64 =
    'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_ABCDEFGHIJKLMNOPQRSTUVWXYZ_';
  URL_CHARS: TChar64 =
    'abcdefghijklmnopqrstuvwxyz0123456789-ABCDEFGH.JKLMNOP-RSTUVWXYZ.';

function RandomIdentifier(CharCount: integer): RawUtf8;
begin
  InitRandom64(@IDENT_CHARS, CharCount, result);
end;

function RandomUri(CharCount: integer): RawUtf8;
begin
  InitRandom64(@URL_CHARS, CharCount, result);
end;

function RandomUtf8(CharCount: integer): RawUtf8;
var
  win: TSynTempBuffer;
begin
  _Random2WinAnsi(win.Init(CharCount), CharCount); // include accentuated chars
  WinAnsiConvert.AnsiBufferToRawUtf8(win.buf, CharCount, result);
  win.Done;
end;

function RandomUnicode(CharCount: integer): SynUnicode;
begin
  result := WinAnsiConvert.AnsiToUnicodeString(RandomWinAnsi(CharCount));
end;

function RandomTextParagraph(WordCount: integer;
  LastPunctuation: AnsiChar; const RandomInclude: RawUtf8): RawUtf8;
var
  tmp: TTextWriterStackBuffer; // 8KB work buffer on stack
  WR: TTextWriter;
begin
  WR := TTextWriter.CreateOwnedStream(tmp);
  try
    AddRandomTextParagraph(WR, WordCount, LastPunctuation, RandomInclude);
    WR.SetText(result);
  finally
    WR.Free;
  end;
end;

procedure AddRandomTextParagraph(WR: TTextWriter; WordCount: integer;
  LastPunctuation: AnsiChar; const RandomInclude: RawUtf8; NoLineFeed: boolean);
type
  TKind = (
    space, comma, dot, question, paragraph);
const
  bla: array[0 .. 15] of TShort3 = (
    'bla', 'ble', 'bli', 'blo', 'blu', 'bla', 'bli', 'blo',
    'cha', 'che', 'chi', 'cho', 'chu', 'cha', 'chi', 'cho');
  endKind = [dot, paragraph, question];
var
  n: integer;
  s: TShort7;
  last: TKind;
  rnd: cardinal;
  lec: PLecuyer;
begin
  lec := ThreadRandom; // retrieve once the random seed for this thread
  last := paragraph;
  while WordCount > 0 do
  begin
    rnd := lec^.Next;      // 32-bit of randomness for up to 5 words per loop
    n := (rnd and 3) + 2;  // n = 2..5
    rnd := rnd shr 2;      // consume 2 bits
    repeat
      PCardinal(@s)^ := PCardinal(@bla[rnd and 15])^;
      rnd := rnd shr 4;    // consume up to 5*4 = 20 bits from rnd
      s[0] := #4;
      s[4] := ' ';
      if last in endKind then
      begin
        last := space;
        s[1] := 'P';
      end;
      WR.AddShorter(s);
      dec(WordCount);
      if WordCount = 0 then
        break;
      dec(n);
    until n = 0;
    WR.CancelLastChar(' ');
    case rnd and 127 of // consume 7 bits from rnd (total up to 29 bits)
      0 .. 4:
        begin
          if RandomInclude <> '' then
          begin
            WR.AddDirect(' ');
            WR.AddString(RandomInclude); // 5/128 = 4% chance of text inclusion
          end;
          last := space;
        end;
      5 .. 50:
        last := space;
      51 .. 90:
        last := comma;
      91 .. 105:
        last := dot;
      106 .. 115:
        last := question;
      116 .. 127:
        if NoLineFeed then
          last := dot
        else
          last := paragraph;
    end;
    case last of
      space:
        WR.AddDirect(' ');
      comma:
        WR.AddDirect(',', ' ');
      dot:
        WR.AddDirect('.', ' ');
      question:
        WR.AddDirect('?', ' ');
      paragraph:
        WR.AddDirect('.', #13, #10);
    end;
  end;
  if (LastPunctuation <> ' ') and
     not (last in endKind) then
    WR.AddDirect('b', 'l', 'a', LastPunctuation);
end;

{$ifndef PUREMORMOT2}
function RandomString(CharCount: integer): WinAnsiString;
begin
  result := RandomWinAnsi(CharCount);
end;
{$endif PUREMORMOT2}



procedure InitializeUnit;
{$ifdef USEARMCRYPTO}
var
  bi, bo: TAesBlock;
  {$ifdef USEARMSHA}
  i: PtrInt;
  {$endif USEARMSHA}
{$endif USEARMCRYPTO}
begin
  {$ifndef USEAESNI}
  ComputeAesStaticTables; // ARM or pure pascal would need those tables anyway
  {$endif USEAESNI}
  {$ifdef ASMX64NOTPIC}
  {$ifdef CRC32C_X64}
  if (cfSSE42 in CpuFeatures) and
     (cfAesNi in CpuFeatures) and
     (cfCLMUL in CpuFeatures) then
    // we can use SSE4.2+pclmulqdq instructions
    crc32c := @crc32c_sse42_aesni;
    // but keep DefaultHasher/InterningHasher to hashsse42() which adds
    // a murmur-like finalizer and is usually called < 256 bytes
  {$endif CRC32C_X64}
  if (cfSSE41 in CpuFeatures) and   // PINSRD/Q
     (cfSSE3 in CpuFeatures) then   // PSHUFB
  begin
    // optimized Intel's .asm using SSE4 or SHA-NI HW opcodes
    K256Aligned := @K256;
    if PtrUInt(K256Aligned) and 15 <> 0 then
      K256Aligned := GetMemAligned(SizeOf(K256), @K256);
    if cfSHA in CpuFeatures then // detect cpuid with SSE4.1 + SHA opcodes
      try
        Sha256ni(SystemEntropy, SystemEntropy, 1); // cryptographic shuffle
      except
        exclude(CpuFeatures, cfSHA); // SHA256 HW opcodes seem not available
      end;
  end;
  {$endif ASMX64NOTPIC}
  {$ifdef USEAESNIHASH}
  {$ifdef OSWINDOWS}
  if not (wsPrism in WindowsSpecs) then // seems inconsistent with a few aesenc
  {$endif OSWINDOWS}
  if (cfAesNi in CpuFeatures) and   // AES-NI
     (cfSSE3 in CpuFeatures) then   // PSHUFB
  begin
    // 32/64/128-bit aesnihash as implemented in Go runtime, using aesenc opcode
    AesNiHashKey := GetMemAligned(64, @BaseEntropy);            // non-void init
    LecuyerDiffusion(AesNiHashKey, 64, @SystemEntropy.Startup); // 128 to 512-bit
    AesNiHash32      := @_AesNiHash32;
    AesNiHash64      := @_AesNiHash64;
    AesNiHash128     := @_AesNiHash128;
    DefaultHasher    := @_AesNiHash32; // better than hashsse42()
    InterningHasher  := @_AesNiHash32;
    DefaultHasher64  := @_AesNiHash64;
    DefaultHasher128 := @_AesNiHash128;
  end;
  {$endif USEAESNIHASH}
  {$ifdef USEARMCRYPTO}
  // probe the advertised HW instructions; known-answer tests are external
  if ahcAes in CpuFeatures then
    try
      aesencryptarm128(TD0, bi, bo);
      AesArmAvailable := true;
    except
      // ARMv8 AES HW opcodes seem not available
      exclude(CpuFeatures, ahcAes);
    end;
  if ahcPmull in CpuFeatures then
    try
      gf_mul_h_arm(@bi, @bo);
      PmullArmAvailable := true;
    except
      // ARMv8 PMULL HW opcodes seem not available
      exclude(CpuFeatures, ahcPmull);
    end;
  {$ifdef USEARMSHA}
  if ahcSha2 in CpuFeatures then
    try
      sha256_block_data_order(@SystemEntropy, @SystemEntropy, 1); // shuffle
      ShaArmAvailable := true;
    except
      // ARMv8 SHA HW opcodes seem not available
      exclude(CpuFeatures, ahcSha2);
    end;
  i := PosEx('x generic', CpuInfoText);
  if i <> 0 then
  begin // some VM/QEMU software don't actually return a proper CPU name
    inc(i, 9);
    if ahcCRC32 in CpuFeatures then
      insert(' crc', CpuInfoText, i);
    if ahcSha2 in CpuFeatures then
      insert(' sha', CpuInfoText, i);
    if ahcAes in CpuFeatures then
      insert(' aes', CpuInfoText, i);
  end;
  {$endif USEARMSHA}
  {$endif USEARMCRYPTO}
  {$ifdef WINARMDELPHI}
  // ARM64EC has only 16 SIMD registers: avoid fused GCM register spilling
  include(DisabledAsm, daAesGcmArmFused);
  {$endif WINARMDELPHI}
  assert(SizeOf(TMd5Buf) = SizeOf(TMd5Digest));
  assert(SizeOf(TAes) <= 300); // lib/static/libsqlite3/sqlite3mc.c KEYLENGTH
  assert(SizeOf(TSha3Context) = SizeOf(TSha3));
  assert(1 shl AES_SHIFT = SizeOf(TAesBlock));
  assert(SizeOf(TSha256) = SizeOf(TSha1));
  assert(SizeOf(TSha512) > SizeOf(TSha256));
  assert(SizeOf(TSha3) > SizeOf(TSha512));
end;

procedure FinalizeUnit;
begin
  {$ifdef ASMX64NOTPIC}
  if K256Aligned <> @K256 then
    FreeMemAligned(K256Aligned, SizeOf(K256Aligned^));
  {$endif ASMX64NOTPIC}
  {$ifdef USEAESNIHASH}
  if AesNiHashKey <> nil then
    FreeMemAligned(AesNiHashKey, SizeOf(AesNiHashKey^));
  {$endif USEAESNIHASH}
  FillZero(_h.k); // anti-forensic of the dead process
end;


initialization
  InitializeUnit;

finalization
  FinalizeUnit;

end.
