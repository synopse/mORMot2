/// Framework Core Cryptography using Windows API
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.crypt.win;

{
  *****************************************************************************

    Direct Cryptography using Windows API
    - AES cypher/uncypher using PROV_RSA_AES CryptoApi
    - High-Level Windows Certificate Store Integration
    - Middle-Level Windows CNG Private Key Integration
    - Windows CNG Post-Quantum ML-DSA and ML-KEM Keys

  *****************************************************************************

   Legal Notice: as stated by our LICENSE.md terms, make sure that you comply
   to any restriction about the use of cryptographic software in your country.
}

interface

{$I ..\mormot.defines.inc}

{$ifdef OSWINDOWS} // do-nothing unit outside of Windows

uses
  classes,
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.os.security, // low-level Windows Security API
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.rtti,
  mormot.core.log,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.crypt.factory,
  mormot.crypt.rsa,
  mormot.crypt.x509,
  mormot.lib.sspi;



{ ***************** AES cypher/uncypher using PROV_RSA_AES CryptoApi }

{$ifdef USE_PROV_RSA_AES}

type
  /// handle AES cypher/uncypher using Windows CryptoApi and the
  // official Microsoft AES Cryptographic Provider (PROV_RSA_AES)
  // - see @http://msdn.microsoft.com/en-us/library/windows/desktop/aa386979
  // - timing of our optimized asm versions, for small (<=8KB) block processing
  // (similar to standard web pages or most typical JSON/XML content),
  // benchmarked on a Core i7 notebook and compiled as Win32 platform:
  // ! AES128 - ECB:79.33ms CBC:83.37ms CFB:80.75ms OFB:78.98ms CTR:80.45ms
  // ! AES192 - ECB:91.16ms CBC:96.06ms CFB:96.45ms OFB:92.12ms CTR:93.38ms
  // ! AES256 - ECB:103.22ms CBC:119.14ms CFB:111.59ms OFB:107.00ms CTR:110.13ms
  // - timing of the same process, using CryptoApi official PROV_RSA_AES provider:
  // ! AES128 - ECB_API:102.88ms CBC_API:124.91ms
  // ! AES192 - ECB_API:115.75ms CBC_API:129.95ms
  // ! AES256 - ECB_API:139.50ms CBC_API:154.02ms
  // - but the CryptoApi does not supports AES-NI, whereas our classes handle it,
  // with a huge speed benefit
  // - under Win64, the official CryptoApi is slower our x86_64 asm version,
  // and the Win32 version of CryptoApi itself, but slower than our AES-NI code
  // ! AES128 - ECB:107.95ms CBC:112.65ms CFB:109.62ms OFB:107.23ms CTR:109.42ms
  // ! AES192 - ECB:130.30ms CBC:133.04ms CFB:128.78ms OFB:127.25ms CTR:130.22ms
  // ! AES256 - ECB:145.33ms CBC:147.01ms CFB:148.36ms OFB:145.96ms CTR:149.67ms
  // ! AES128 - ECB_API:89.64ms CBC_API:100.84ms
  // ! AES192 - ECB_API:99.05ms CBC_API:105.85ms
  // ! AES256 - ECB_API:107.11ms CBC_API:118.04ms
  // - in practice, you could forget about using the CryptoApi, unless you are
  // required to do so, for legal/corporate reasons
  TAesAbstractApi = class(TAesAbstract)
  protected
    fKeyHeader: packed record
      bType: byte;
      bVersion: byte;
      reserved: word;
      aiKeyAlg: cardinal;
      dwKeyLength: cardinal;
    end;
    fKeyHeaderKey: TAesKey; // should be just after fKeyHeader record
    fKeyCryptoApi: pointer;
    fInternalMode: cardinal;
    procedure AfterCreate; override;
    procedure InternalSetMode; virtual; abstract;
    procedure EncryptDecrypt(BufIn, BufOut: pointer; Count: cardinal;
      DoEncrypt: boolean);
  public
    /// release the AES execution context
    destructor Destroy; override;
    /// perform the AES cypher in the ECB mode
    // - if Count is not a multiple of a 16 bytes block, the IV will be used
    // to XOR the trailing bytes - so it won't be compatible with our
    // TAesAbstractSyn classes: you should better use PKC7 padding instead
    procedure Encrypt(BufIn, BufOut: pointer; Count: cardinal); override;
    /// perform the AES un-cypher in the ECB mode
    // - if Count is not a multiple of a 16 bytes block, the IV will be used
    // to XOR the trailing bytes - so it won't be compatible with our
    // TAesAbstractSyn classes: you should better use PKC7 padding instead
    procedure Decrypt(BufIn, BufOut: pointer; Count: cardinal); override;
  end;

  /// handle AES cypher/uncypher without chaining (ECB) using Windows CryptoApi
  TAesEcbApi = class(TAesAbstractApi)
  protected
    /// will set fInternalMode := CRYPT_MODE_ECB
    procedure InternalSetMode; override;
  end;

  /// handle AES cypher/uncypher Cipher-block chaining (CBC) using Windows CryptoApi
  TAesCbcApi = class(TAesAbstractApi)
  protected
    /// will set fInternalMode := CRYPT_MODE_CBC
    procedure InternalSetMode; override;
  end;

  /// handle AES cypher/uncypher Cipher feedback (CFB) using Windows CryptoApi
  // - NOT TO BE USED: the current PROV_RSA_AES provider does not return
  // expected values for CFB
  TAesCfbApi = class(TAesAbstractApi)
  protected
    /// will set fInternalMode := CRYPT_MODE_CFB
    procedure InternalSetMode; override;
  end;

  /// handle AES cypher/uncypher Output feedback (OFB) using Windows CryptoApi
  // - NOT TO BE USED: the current PROV_RSA_AES provider does not implement
  // this mode, and returns a NTE_BAD_ALGID error
  TAesOfbApi = class(TAesAbstractApi)
  protected
    /// will set fInternalMode := CRYPT_MODE_OFB
    procedure InternalSetMode; override;
  end;

{$endif USE_PROV_RSA_AES}


{ ***************** High-Level Windows Certificate Store Integration }

type
  ECryptCertCng = class(ECryptCert);

  /// Certificate interface backed by a Windows CNG private key
  // - inherits all the regular ICryptCert X.509 methods
  // - may represent an identity from a Windows system store, including a
  // smart card/hardware KSP, or a transient PKCS#12/PFX identity
  // - the certificate is represented internally by TX509 whereas all private
  // key operations remain inside the Windows CNG Key Storage Provider
  // - ML-DSA/ML-KEM are expected on Windows 11 24H2/25H2 and Server 2025
  // with the November 2025 cumulative update KB5068861 or later, and newer
  // releases: CNG primitives and certificate support are available since then
  // - the actual KSP must support the key, and ML-KEM needs the optional
  // NCryptDecapsulate() export (still documented as a Windows Insider API)
  // - don't infer KSP support from OSVersion, nor assume that the TPM or a
  // smart card supports either algorithm
  // - instances could be returned from a Windows store via TCryptCertAlgoCng,
  // or from a PKCS#12/PFX identity from TCryptCertCng.LoadPkcs12()
  ICryptCertCng = interface(ICryptCert)
    /// change the asymmetric signing algorithm used with this certificate
    // - regular RSA keys may use RSxxx or PSxxx
    // - RSA-PSS restricted keys only accept PSxxx
    // - ECC and ML-DSA keys only accept their matching algorithm
    // - ML-KEM keys have no signature algorithm
    procedure SetAsymAlgo(caa: TCryptAsymAlgo);
    /// allow or forbid user interface from the underlying CNG provider
    // - false allows e.g. a smart-card PIN dialog when signing
    // - true is typically required for services and other unattended processes
    // - for ML-KEM this applies to key acquisition only: NCryptDecapsulate()
    // has no silent flag, so unattended use requires a non-interactive KSP
    procedure SetSilent(Value: boolean);
    /// return true if KSP user interface has been disabled
    function Silent: boolean;
    /// retrieve the Windows system store this identity originated from
    // - returns true for instances obtained from TCryptCertAlgoCng methods
    // - returns false for transient identities, e.g. from LoadPkcs12() factory
    function GetSystemStore(out CertStore: TSystemCertificateStore;
      out Location: TWinCertStoreLocation): boolean;
    /// the CNG Key Storage Provider name associated with this certificate
    // e.g. 'Microsoft Software Key Storage Provider' or
    // 'Microsoft Smart Card Key Storage Provider'
    function KeyProvider: RawUtf8;
    /// the CNG private key/container name associated with this certificate
    // - may be a human-readable key/container name or an opaque vendor-specific ID
    // - corresponds to CRYPT_KEY_PROV_INFO.pwszContainerName / NCryptOpenKey pszKeyName
    function KeyContainer: RawUtf8;
    /// access the retained Windows certificate context
    // - caller should never free this context
    // - it remains valid while this ICryptCertCng instance is alive
    // - warning: could be assigned e.g. to TNetTlsContext.CertificateRaw from
    // any local TCryptCertAlgoCng store instances, but TCryptCertCng.LoadPkcs12
    // instances require an explicit ForSChannel = true parameter
    function WinContext: PCCERT_CONTEXT;
  end;

  /// store several Windows Certificate interface instances
  ICryptCertCngs = array of ICryptCertCng;

  TCryptCertCng = class;

  /// catalog of certificates from Windows system stores
  // - Create() immediately enumerates the requested store and location(s),
  // by default CurrentUser\MY and LocalMachine\MY
  // - use Cert(), Find() or FindOne() to retrieve CNG-backed ICryptCertCng
  // - this class is a store catalog, not a generic certificate factory:
  // New/Load/Generate operations inherited from TCryptCertAlgo are unsupported
  TCryptCertAlgoCng = class(TCryptCertAlgo)
  protected
    fLog: TSynLogClass;
    fCertStore: TSystemCertificateStore;
    fLocations: TWinCertStoreLocations;
    fCert: ICryptCertCngs;
    procedure LoadStore(Location: TWinCertStoreLocation);
  public
    /// enumerate identities from the supplied Windows system store
    // - legacy certificates would also be included
    constructor Create(aCertStore: TSystemCertificateStore = scsMY;
      aLocations: TWinCertStoreLocations = [wcslCurrentUser, wcslLocalMachine];
      aLog: TSynLogClass = nil); reintroduce;
    /// refresh the list of available certificates
    // - existing ICryptCertCng references remain valid because each instance
    // owns a duplicated PCCERT_CONTEXT
    procedure Refresh;
    /// search the internal certificate list for a given attribute
    function Find(const Value: RawByteString;
      Method: TCryptCertComparer = ccmSerialNumber;
      MaxCount: integer = 0): ICryptCertCngs;
    /// return the first certificate matching a given attribute
    function FindOne(const Value: RawByteString;
      Method: TCryptCertComparer = ccmSerialNumber): ICryptCertCng;
    /// raw access to all currently recognized Windows certificates
    function Cert: ICryptCertCngs;
      {$ifdef HASINLINE} inline; {$endif}
    /// logging class used by this provider
    property Log: TSynLogClass
      read fLog;
  published
    /// logical Windows system certificate store
    property CertificateStore: TSystemCertificateStore
      read fCertStore;
    /// Windows certificate store locations being enumerated
    property Locations: TWinCertStoreLocations
      read fLocations;
  end;

  /// ICryptCert implementation backed by a Windows private key via the CNG API
  // - instances are normally obtained from TCryptCertAlgoCng.Cert/Find/FindOne
  // for Windows-store identities, or LoadPkcs12() for a transient PFX identity
  // - TCryptCertX509Abstract/TX509 handle certificate parsing and verification
  // whereas signing and other private operations are delegated to Windows CNG
  // - some legacy CSP key may fail when accessed through the CNG API
  // - private key material is never exposed through this class
  TCryptCertCng = class(TCryptCertX509Abstract, ICryptCertCng)
  protected
    fContext: PCCERT_CONTEXT;
    fCertStore: TSystemCertificateStore;
    fStoreLocation: TWinCertStoreLocation;
    fKeyOptions: TWinCertCngKeyOptions;
    fCaa: TCryptAsymAlgo;
    fLogClass: TSynLogClass;
    fKeyProvider: RawUtf8;
    fKeyContainer: RawUtf8;
    fImportedStore: HCERTSTORE; // temporary store holding Schannel PFX keys
    procedure RaiseError(const Msg: ShortString); overload; override;
  public
    /// create a certificate from a context currently enumerated in a store
    // - duplicates aContext so this instance owns its certificate context
    // - you should not call this constructor directly but TCryptCertAlgoCng
    // methods for the system stores or TCryptCertCng.LoadPkcs12() factory
    constructor Create(aOwner: TCryptCertAlgoCng; aLogClass: TSynLogClass;
      aContext: PCCERT_CONTEXT; aLocation: TWinCertStoreLocation;
      aKeyOptions: TWinCertCngKeyOptions;
      aInfo: PWinCertKeyProviderInfo = nil); reintroduce;
    /// clear both the TX509 representation and retained Windows context
    procedure Clear; override;
    // ICryptCert methods
    function AsymAlgo: TCryptAsymAlgo; override;
    function CertAlgo: TCryptCertAlgo; override;
    function Generate(Usages: TCryptCertUsages; const Subjects: RawUtf8;
      const Authority: ICryptCert; ExpireDays, ValidDays: integer;
      Fields: PCryptCertFields): ICryptCert; override;
    function Load(const Saved: RawByteString; Content: TCryptCertContent;
      const PrivatePassword: SpiUtf8): boolean; override;
    function Save(Content: TCryptCertContent;
      const PrivatePassword: SpiUtf8;
      Format: TCryptCertFormat): RawByteString; override;
    function SetPrivateKey(const saved: RawByteString): boolean; override;
    function Sign(Data: pointer; Len: integer;
      Usage: TCryptCertUsage): RawByteString; override;
    procedure Sign(const Authority: ICryptCert); override;
    // ICryptCertCng methods
    procedure SetAsymAlgo(caa: TCryptAsymAlgo);
    procedure SetSilent(Value: boolean);
    function Silent: boolean;
    function GetSystemStore(out CertStore: TSystemCertificateStore;
      out Location: TWinCertStoreLocation): boolean;
    function KeyProvider: RawUtf8;
    function KeyContainer: RawUtf8;
    function WinContext: PCCERT_CONTEXT;
    /// load a certificate and private key from a PKCS#12/PFX buffer as CNG key
    // - private key is imported into an ephemeral KSP with PKCS12_NO_PERSIST_KEY
    // unless ForSChannel is true and a named CNG key container is used so that
    // it could be assigned on client side for mTLS connection as such:
    // ! Http.TLS.CertificateRaw := Cert.WinContext;
    // - returns the first certificate having an accessible CNG private key
    class function LoadPkcs12(const Pfx: RawByteString;
      const Password: SpiUtf8 = ''; aLog: TSynLogClass = nil;
      ForSChannel: boolean = false): ICryptCertCng;
  end;

const
  /// text to identify the location of a Windows system certificate store
  // - used mainly for logging purpose
  WINCNG_LOCATION_TEXT: array[TWinCertStoreLocation] of TShort15 = (
    'CurrentUser',
    'LocalMachine');


{ ***************** Windows CNG Private Key Integration }

type
  /// non-exportable private key redirecting operations to Windows CNG API
  // - some legacy CSP key may fail when accessed through the CNG API
  TCryptPrivateKeyCng = class(TCryptPrivateKey)
  protected
    fCert: TCryptCertCng;
    function RsaModulus: integer;
    function KeyInit(var key: TWinCertCngKey; var log: ISynLog;
      const ctx: ShortString): boolean;
    function FromDer(algo: TCryptKeyAlgo; const der: RawByteString;
      pub: TCryptPublicKey): boolean; override;
    function SignDigest(const Dig: THash512Rec; DigLen: integer;
      DigAlgo: TCryptAsymAlgo): RawByteString; override;
    function DecryptPkcs1(Input: pointer): RawByteString;
  public
    /// initialize this adapter for its owning certificate
    constructor Create(aCert: TCryptCertCng); reintroduce;
    /// unsupported: key generation belongs to Windows CNG
    function Generate(Algorithm: TCryptAsymAlgo): RawByteString; override;
    /// returns '' because the private key is not exportable through this class
    function ToDer: RawByteString; override;
    /// return the public key stored in the associated X.509 certificate
    function ToSubjectPublicKey: RawByteString; override;
    /// sign a message using pure ML-DSA, or the inherited RSA/ECC signing
    function Sign(Algorithm: TCryptAsymAlgo;
      Data: pointer; DataLen: integer): RawByteString; overload; override;
    /// decapsulate ML-KEM using a KSP key without exporting the private key
    function Decapsulate(const Cipher: RawByteString;
      out Secret: RawByteString): boolean; override;
    /// decrypt an RSA-sealed message using the CNG private key
    function Open(const Message: RawByteString;
      const Cipher: RawUtf8): RawByteString; override;
  end;

/// small internal conversion function between algorithms types enumerates
function CngSignParams(Algo: TCryptAsymAlgo;
  out Hash: TNcryptHashAlgo; out Mode: TNcryptSignMode): boolean;


{ ***************** Windows CNG Post-Quantum ML-DSA and ML-KEM Keys }

type
  /// ML-DSA or ML-KEM public key using the CNG API of Windows 11 24H2+
  // - set to CryptPublicKey[ckaMlDsa44 .. ckaMlKem1024] at startup if Windows
  // knows the algorithm - RegisterOpenSsl overrides it with OpenSSL 3.5+
  TCryptPublicKeyCngMl = class(TCryptPublicKey)
  protected
    fKey: BCRYPT_KEY_HANDLE;
  public
    destructor Destroy; override;
    /// load a raw FIPS 204 / FIPS 203 public key, or its PEM or DER encoding
    function Load(Algorithm: TCryptKeyAlgo;
      const PublicKeySaved: RawByteString): boolean; override;
    /// verify a pure ML-DSA signature of the message itself
    function Verify(Algorithm: TCryptAsymAlgo;
      Data, Sig: pointer; DataLen, SigLen: integer): boolean; overload; override;
    /// returns false because these keys have no x,y parameters
    function GetParams(out x, y: RawByteString): boolean; override;
    /// returns '' because ML-KEM gives a shared secret, not an encryption
    function Seal(const Message: RawByteString;
      const Cipher: RawUtf8): RawByteString; override;
    /// generate a ML-KEM shared secret and its encapsulation
    function Encapsulate(out Cipher, Secret: RawByteString): boolean; override;
  end;

  /// ML-DSA or ML-KEM private key using the CNG API of Windows 11 24H2+
  // - set to CryptPrivateKey[ckaMlDsa44 .. ckaMlKem1024] at startup if Windows
  // knows the algorithm - RegisterOpenSsl overrides it with OpenSSL 3.5+
  // - the key is not persisted in any Windows key storage provider
  // - is saved as a PKCS#8 with only its seed, as accepted by OpenSSL 3.5, or
  // with its expanded key if it was loaded with no seed
  TCryptPrivateKeyCngMl = class(TCryptPrivateKey)
  protected
    fKey: BCRYPT_KEY_HANDLE;
    function FromDer(algo: TCryptKeyAlgo; const der: RawByteString;
      pub: TCryptPublicKey): boolean; override;
  public
    destructor Destroy; override;
    /// generate a new ML-DSA key pair
    function Generate(Algorithm: TCryptAsymAlgo): RawByteString;
      overload; override;
    /// generate a new ML-DSA or ML-KEM key pair
    function Generate(Algorithm: TCryptKeyAlgo): RawByteString;
      overload; override;
    /// return the PKCS#8 PrivateKeyInfo with the seed or the expanded key
    function ToDer: RawByteString; override;
    /// return the raw FIPS 204 / FIPS 203 public key
    function ToSubjectPublicKey: RawByteString; override;
    /// create a pure ML-DSA signature of the message itself
    function Sign(Algorithm: TCryptAsymAlgo;
      Data: pointer; DataLen: integer): RawByteString; overload; override;
    /// returns '' because ML-KEM gives a shared secret, not an encryption
    function Open(const Message: RawByteString;
      const Cipher: RawUtf8): RawByteString; override;
    /// retrieve a ML-KEM shared secret from its encapsulation
    function Decapsulate(const Cipher: RawByteString;
      out Secret: RawByteString): boolean; override;
  end;



implementation


{ ***************** AES cypher/uncypher using PROV_RSA_AES CryptoApi }

{$ifdef USE_PROV_RSA_AES}

var
  CryptoApiAesProvider: HCRYPTPROV = HCRYPTPROV_NOTTESTED;

procedure EnsureCryptoApiAesProviderAvailable;
begin
  if CryptoApiAesProvider = nil then
    ESynCrypto.RaiseU('PROV_RSA_AES provider not installed');
  if CryptoApiAesProvider <> HCRYPTPROV_NOTTESTED then
    exit;
  CryptoApiAesProvider := nil;
  if CryptoApi.Available then
    if not CryptoApi.AcquireContextA(CryptoApiAesProvider, nil, nil,
            PROV_RSA_AES, CRYPT_VERIFYCONTEXT) then
      if (HRESULT(GetLastError) <> NTE_BAD_KEYSET) or
         not CryptoApi.AcquireContextA(CryptoApiAesProvider, nil, nil,
           PROV_RSA_AES, CRYPT_NEWKEYSET) then
        ESynCrypto.RaiseLastOSError('in AcquireContext', []);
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


{ TAesAbstractApi }

procedure TAesAbstractApi.AfterCreate;
begin
  EnsureCryptoApiAesProviderAvailable;
  InternalSetMode;
  fKeyHeader.bType := PLAINTEXTKEYBLOB;
  fKeyHeader.bVersion := CUR_BLOB_VERSION;
  case fKeySize of
    128:
      fKeyHeader.aiKeyAlg := CALG_AES_128;
    192:
      fKeyHeader.aiKeyAlg := CALG_AES_192;
    256:
      fKeyHeader.aiKeyAlg := CALG_AES_256;
  end;
  fKeyHeader.dwKeyLength := fKeySizeBytes;
  fKeyHeaderKey := fKey;
end;

destructor TAesAbstractApi.Destroy;
begin
  if fKeyCryptoApi <> nil then
    CryptoApi.DestroyKey(fKeyCryptoApi);
  FillCharFast(fKeyHeaderKey, SizeOf(fKeyHeaderKey), 0);
  inherited;
end;

procedure TAesAbstractApi.EncryptDecrypt(BufIn, BufOut: pointer; Count: cardinal;
  DoEncrypt: boolean);
var
  n: cardinal;
begin
  if Count = 0 then
    exit; // nothing to do
  if fKeyCryptoApi <> nil then
  begin
    CryptoApi.DestroyKey(fKeyCryptoApi);
    fKeyCryptoApi := nil;
  end;
  if not CryptoApi.ImportKey(CryptoApiAesProvider, @fKeyHeader,
     SizeOf(fKeyHeader) + fKeySizeBytes, nil, 0, fKeyCryptoApi) then
    ESynCrypto.RaiseLastOSError('in CryptImportKey for %', [self]);
  if not CryptoApi.SetKeyParam(fKeyCryptoApi, KP_IV, @fIV, 0) then
    ESynCrypto.RaiseLastOSError('in CryptSetKeyParam(KP_IV) for %', [self]);
  if not CryptoApi.SetKeyParam(fKeyCryptoApi, KP_MODE, @fInternalMode, 0) then
    ESynCrypto.RaiseLastOSError('in CryptSetKeyParam(KP_MODE,%) for %',
       [fInternalMode, self]);
  if BufOut <> BufIn then
    MoveFast(BufIn^, BufOut^, Count);
  n := Count and not AES_MOD;
  if DoEncrypt then
  begin
    if not CryptoApi.Encrypt(fKeyCryptoApi, nil, false, 0, BufOut, n, Count) then
      ESynCrypto.RaiseLastOSError('in Encrypt() for %', [self]);
  end
  else if not CryptoApi.Decrypt(fKeyCryptoApi, nil, false, 0, BufOut, n) then
    ESynCrypto.RaiseLastOSError('in Decrypt() for %', [self]);
  dec(Count, n);
  if Count > 0 then // remaining bytes will be XORed with the supplied IV
    XorMemoryTrailer(@PByteArray(BufOut)[n], @PByteArray(BufIn)[n], @fIV, Count);
end;

procedure TAesAbstractApi.Encrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  EncryptDecrypt(BufIn, BufOut, Count, true);
end;

procedure TAesAbstractApi.Decrypt(BufIn, BufOut: pointer; Count: cardinal);
begin
  EncryptDecrypt(BufIn, BufOut, Count, false);
end;


{ TAesEcbApi }

procedure TAesEcbApi.InternalSetMode;
begin
  fInternalMode := CRYPT_MODE_ECB;
  fAlgoMode := mEcb;
end;


{ TAesCbcApi }

procedure TAesCbcApi.InternalSetMode;
begin
  fInternalMode := CRYPT_MODE_CBC;
  fAlgoMode := mCbc;
end;


{ TAesCfbApi }

procedure TAesCfbApi.InternalSetMode;
begin
  ESynCrypto.RaiseUtf8('%: CRYPT_MODE_CFB is not compliant', [self]);
  fInternalMode := CRYPT_MODE_CFB;
  fAlgoMode := mCfb;
end;


{ TAesOfbApi }

procedure TAesOfbApi.InternalSetMode;
begin
  ESynCrypto.RaiseUtf8('%: CRYPT_MODE_OFB not implemented by PROV_RSA_AES', [self]);
  fInternalMode := CRYPT_MODE_OFB;
  fAlgoMode := mOfb;
end;

{$endif USE_PROV_RSA_AES}


{ ***************** Windows CNG Private Key Integration }

function CngSignParams(Algo: TCryptAsymAlgo;
  out Hash: TNcryptHashAlgo; out Mode: TNcryptSignMode): boolean;
begin // seldom called: function is easier than array[TCryptAsymAlgo] constants
  result := false;
  case CAA_HF[Algo] of
    hfSHA256:
      Hash := nhaSha256;
    hfSHA384:
      Hash := nhaSha384;
    hfSHA512:
      Hash := nhaSha512;
  else
    exit;
  end;
  case Algo of
    caaRS256 .. caaRS512:
      Mode := nsmRsaPkcs1;
    caaPS256 .. caaPS512:
      Mode := nsmRsaPss;
    caaES256,
    caaES384,
    caaES512:
      Mode := nsmEcdsa;
  else
    exit;
  end;
  result := true;
end;


{ TCryptPrivateKeyCng }

constructor TCryptPrivateKeyCng.Create(aCert: TCryptCertCng);
begin
  inherited Create;
  fCert := aCert;
  if (aCert <> nil) and
     (aCert.fX509 <> nil) then
    fKeyAlgo := XKA_TO_CKA[aCert.fX509.Signed.SubjectPublicKeyAlgorithm];
end;

function TCryptPrivateKeyCng.RsaModulus: integer;
begin
  if (fCert = nil) or
     (fCert.fX509 = nil) or
     not (fKeyAlgo in CKA_RSA) then
    result := 0
  else
    result := (fCert.fX509.Signed.SubjectPublicKeyBits + 7) shr 3;
end;

function TCryptPrivateKeyCng.KeyInit(var key: TWinCertCngKey; var log: ISynLog;
  const ctx: ShortString): boolean;
var
  err: integer;
begin
  fCert.fLogClass.EnterLocal(log, '% %', [ctx, fCert.fKeyContainer], self);
  err := key.Init(fCert.fContext, fCert.fKeyOptions);
  if err = NO_ERROR then
  begin
    result := true;
    exit;
  end;
  if Assigned(log) then
    log.Log(sllTrace,
      '% CryptAcquireCertificatePrivateKey failed as % key=% provider=%',
      [ctx, OsErrorShort(err), fCert.fKeyContainer, fCert.fKeyProvider]);
  result := false;
end;

function TCryptPrivateKeyCng.SignDigest(const Dig: THash512Rec;
  DigLen: integer; DigAlgo: TCryptAsymAlgo): RawByteString;
var
  hash: TNcryptHashAlgo;
  mode: TNcryptSignMode;
  key: TWinCertCngKey; // safe short-lived CNG private key access
  log: ISynLog;
begin
  FastAssignNew(result);
  if (fCert <> nil) and
     (fCert.fX509 <> nil) and
     (DigAlgo = fCert.fCaa) and
     (HASH_SIZE[CAA_HF[DigAlgo]] = DigLen) and
     CngSignParams(DigAlgo, hash, mode) and
     KeyInit(key, log, 'SignDigest') then
  try
    try
      // TNCrypt.KeySign() avoids an extra size-query signing operation,
      // which is important for smartcards and interactive hardware KSPs
      result := NCrypt.KeySign(key.Handle, @Dig.b, DigLen,
        hash, mode, {PssSaltLen=}0, wckSilent in fCert.fKeyOptions);
      if (mode = nsmEcdsa) and
         (result <> '') then
        // CNG returns fixed-width r || s whereas ICryptCert expects DER
        result := SetSignatureSecurityRaw(DigAlgo, RawUtf8(result));
      if Assigned(log) then
        log.Log(sllTrace,
         'SignDigest: returns len=%', [length(result)], self);
    except
      on E: Exception do
        if Assigned(log) then
          log.Log(sllTrace, 'SignDigest failed due to %', [E], self);
    end;
  finally
    key.Done; // release the private key handle ASAP for safety
  end;
end;

function TCryptPrivateKeyCng.Sign(Algorithm: TCryptAsymAlgo;
  Data: pointer; DataLen: integer): RawByteString;
var
  key: TWinCertCngKey;
  log: ISynLog;
  len, flags: cardinal;
  err: integer;
  empty: byte;
begin
  FastAssignNew(result);
  if not (Algorithm in CAA_MLDSA) then
  begin
    if not (fKeyAlgo in CKA_MLKEM + CKA_MLDSA) then
      result := inherited Sign(Algorithm, Data, DataLen);
    exit;
  end;
  if (fCert = nil) or
     (fCert.fX509 = nil) or
     (Algorithm <> fCert.fCaa) or
     (CAA_CKA[Algorithm] <> fKeyAlgo) or
     (DataLen < 0) or
     ((DataLen <> 0) and (Data = nil)) or
     not Assigned(NCrypt.SignHash) or
     not KeyInit(key, log, 'Sign') then
    exit;
  try
    // pure ML-DSA signs the message itself with an empty context, not a hash
    // - no size query or private key export, as for the classical KSP path
    flags := 0;
    if wckSilent in fCert.fKeyOptions then
      flags := NCRYPT_SILENT_FLAG;
    len := MLDSA_SIGSIZE[Algorithm];
    if Data = nil then
    begin
      empty := 0;
      Data := @empty; // non-nil buffer for a zero-length message
    end;
    err := NCrypt.SignHash(key.Handle, nil, Data, DataLen,
      FastNewRawByteString(result, len), len, len, flags);
    if (err <> NO_ERROR) or
       (len <> MLDSA_SIGSIZE[Algorithm]) then
    begin
      FastAssignNew(result);
      if Assigned(log) then
        log.Log(sllTrace, 'Sign: NCryptSignHash failed as % len=%',
          [OsErrorShort(err), len], self);
    end;
  finally
    key.Done;
  end;
end;

function TCryptPrivateKeyCng.Decapsulate(const Cipher: RawByteString;
  out Secret: RawByteString): boolean;
var
  key: TWinCertCngKey;
  log: ISynLog;
  slen: cardinal;
  err: integer;
begin
  result := false;
  if (fCert = nil) or
     (fCert.fX509 = nil) or
     not (fKeyAlgo in CKA_MLKEM) or
     (length(Cipher) <> MLKEM_CIPHERSIZE[fKeyAlgo]) or
     not Assigned(NCrypt.Decapsulate) or
     not KeyInit(key, log, 'Decapsulate') then
    exit;
  try
    slen := MLKEM_SECRETSIZE;
    // implicit rejection may return success with an unrelated secret as FIPS 203
    // - NCryptDecapsulate reserves dwFlags (no NCRYPT_SILENT_FLAG), whereas
    // KeyInit above honors wckSilent at acquisition time
    err := NCrypt.Decapsulate(key.Handle, pointer(Cipher), length(Cipher),
      FastNewRawByteString(Secret, slen), slen, slen, 0);
    result := (err = NO_ERROR) and
              (slen = MLKEM_SECRETSIZE);
    if not result then
      if Assigned(log) then
        log.Log(sllTrace, 'Decapsulate: NCryptDecapsulate failed as % len=%',
          [OsErrorShort(err), slen], self);
  finally
    if not result then
      FillZero(Secret);
    key.Done;
  end;
end;

function TCryptPrivateKeyCng.DecryptPkcs1(Input: pointer): RawByteString;
var
  key: TWinCertCngKey;
  modlen: cardinal;
  log: ISynLog;
begin
  FastAssignNew(result);
  modlen := RsaModulus; // also ensure fCert has a valid RSA public key
  if (modlen <> 0) and
     (Input <> nil) and
     KeyInit(key, log, 'DecryptPkcs1') then
  try
    try
      result := NCrypt.KeyDecryptPkcs1(key.Handle, Input, modlen,
        wckSilent in fCert.fKeyOptions);
      if Assigned(log) then
        log.Log(sllTrace, 'DecryptPkcs1: returns len=%', [length(result)], self);
    except
      on E: Exception do
        if Assigned(log) then
          log.Log(sllTrace, 'DecryptPkcs1 failed due to %', [E], self);
    end;
  finally
    key.Done;
  end;
end;

function TCryptPrivateKeyCng.FromDer(algo: TCryptKeyAlgo;
  const der: RawByteString; pub: TCryptPublicKey): boolean;
begin
  result := false; // private key stays in the Windows CNG provider
end;

function TCryptPrivateKeyCng.Generate(
  Algorithm: TCryptAsymAlgo): RawByteString;
begin
  FastAssignNew(result); // key generation belongs to Windows CNG
end;

function TCryptPrivateKeyCng.ToDer: RawByteString;
begin
  FastAssignNew(result); // private key stays in the Windows CNG provider
end;

function TCryptPrivateKeyCng.ToSubjectPublicKey: RawByteString;
begin
  if (fCert = nil) or
     (fCert.fX509 = nil) then
    FastAssignNew(result)
  else
    result := fCert.fX509.Signed.SubjectPublicKey;
end;

function TCryptPrivateKeyCng.Open(const Message: RawByteString;
  const Cipher: RawUtf8): RawByteString;
var
  mode: TAesMode;
  bits, modlen: integer;
begin
  FastAssignNew(result);
  if not AesAlgoNameDecode(pointer(Cipher), mode, bits) then
    exit;
  modlen := RsaModulus; // also ensure fCert has a valid RSA public key
  if modlen <> 0 then
    result := RsaOpen(TAesFast[mode], bits, modlen, Message, DecryptPkcs1);
end;


{ ***************** Windows CNG Post-Quantum ML-DSA and ML-KEM Keys }

type
  // the key material stored in a ML-DSA or ML-KEM CNG key blob
  TCngMlBlob = (
    cmbPublic,   // FIPS 204 public key or FIPS 203 encapsulation key
    cmbPrivate,  // FIPS 204 private key or FIPS 203 decapsulation key
    cmbSeed);    // 32-byte ML-DSA or 64-byte ML-KEM (d || z) private seed

  // header of BCRYPT_PQDSA_KEY_BLOB and BCRYPT_MLKEM_KEY_BLOB, followed by the
  // parameter set as UTF-16 text with its ending #0, then by the key material
  TCngMlKeyBlob = record
    dwMagic: cardinal;
    cbParameterSet: cardinal;
    cbKey: cardinal;
  end;
  PCngMlKeyBlob = ^TCngMlKeyBlob;

const
  CKA_CNGML = CKA_MLDSA + CKA_MLKEM;
  // CNG algorithm identifiers, blob types and magic numbers, by "is ML-KEM"
  CNGML_ALGORITHM: array[boolean] of PWideChar = (
    'ML-DSA', 'ML-KEM');
  CNGML_BLOB: array[boolean, TCngMlBlob] of PWideChar = (
    ('PQDSAPUBLICBLOB', 'PQDSAPRIVATEBLOB', 'PQDSAPRIVATESEEDBLOB'),
    ('MLKEMPUBLICBLOB', 'MLKEMPRIVATEBLOB', 'MLKEMPRIVATESEEDBLOB'));
  CNGML_MAGIC: array[boolean, TCngMlBlob] of cardinal = (
    ($4b505344, $4b535344, $53535344),  // 'DSPK' 'DSSK' 'DSSS'
    ($504b4c4d, $524b4c4d, $534b4c4d)); // 'MLKP' 'MLKR' 'MLKS'
  // CNG "ParameterSetName" property values
  CNGML_PARAMSET: array[ckaMlDsa44 .. ckaMlKem1024] of PWideChar = (
    '44', '65', '87', '512', '768', '1024');

var
  // the ML-DSA and ML-KEM algorithm providers, opened at startup if available
  CngMlProvider: array[boolean] of BCRYPT_ALG_HANDLE;

// all those functions expect cka in CKA_CNGML, as checked by their callers

function CngMlSize(cka: TCryptKeyAlgo; blob: TCngMlBlob): PtrInt;
var
  caa: TCryptAsymAlgo;
begin
  // the exact FIPS 204 / FIPS 203 size in bytes of this key material
  result := 0;
  if cka in CKA_MLKEM then
    case blob of
      cmbPublic:
        result := MLKEM_PUBSIZE[cka];
      cmbPrivate:
        result := MLKEM_PRIVSIZE[cka];
      cmbSeed:
        result := MLKEM_SEEDSIZE;
    end
  else if blob = cmbSeed then
    result := MLDSA_SEEDSIZE
  else
    for caa := low(MLDSA_PUBSIZE) to high(MLDSA_PUBSIZE) do
      if CAA_CKA[caa] = cka then
      begin
        if blob = cmbPublic then
          result := MLDSA_PUBSIZE[caa]
        else
          result := MLDSA_PRIVSIZE[caa];
        break;
      end;
end;

function CngMlParamSet(cka: TCryptKeyAlgo; out len: PtrInt): PWideChar;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := CNGML_PARAMSET[cka];
  len := (StrLenW(result) + 1) * 2; // UTF-16 with its ending #0
end;

procedure CngMlFree(var key: BCRYPT_KEY_HANDLE);
begin
  if key = nil then
    exit;
  WinBCrypt.DestroyKey(key);
  key := nil;
end;

function CngMlGenerate(cka: TCryptKeyAlgo): BCRYPT_KEY_HANDLE;
var
  alg: BCRYPT_ALG_HANDLE;
  ps: PWideChar;
  pslen: PtrInt;
begin
  result := nil;
  alg := CngMlProvider[cka in CKA_MLKEM];
  if alg = nil then
    exit;
  ps := CngMlParamSet(cka, pslen);
  if WinBCrypt.GenerateKeyPair(alg, result, 0, 0) <> 0 then
    result := nil
  else if (WinBCrypt.SetProperty(result, 'ParameterSetName', ps, pslen, 0) <> 0) or
          (WinBCrypt.FinalizeKeyPair(result, 0) <> 0) then
    CngMlFree(result);
end;

function CngMlImport(cka: TCryptKeyAlgo; blob: TCngMlBlob;
  key: pointer; keylen: PtrInt): BCRYPT_KEY_HANDLE;
var
  kem: boolean;
  ps: PWideChar;
  pslen: PtrInt;
  h: PCngMlKeyBlob;
  tmp: TSynTempBuffer;
begin
  result := nil;
  kem := cka in CKA_MLKEM;
  if (CngMlProvider[kem] = nil) or
     (key = nil) or
     (keylen <> CngMlSize(cka, blob)) then // exact size before any allocation
    exit;
  ps := CngMlParamSet(cka, pslen);
  h := tmp.Init(SizeOf(h^) + pslen + keylen); // header + parameter set + key
  try
    h^.dwMagic := CNGML_MAGIC[kem, blob];
    h^.cbParameterSet := pslen;
    h^.cbKey := keylen;
    inc(h);
    MoveFast(ps^, h^, pslen);
    MoveFast(key^, PByteArray(h)[pslen], keylen);
    if WinBCrypt.ImportKeyPair(CngMlProvider[kem], nil, CNGML_BLOB[kem, blob],
         result, tmp.buf, tmp.len, 0) <> 0 then
      result := nil;
  finally
    if blob <> cmbPublic then
      FillCharFast(tmp.buf^, tmp.len, 0); // anti-forensic
    tmp.Done;
  end;
end;

function CngMlExport(key: BCRYPT_KEY_HANDLE; cka: TCryptKeyAlgo;
  blob: TCngMlBlob): RawByteString;
var
  kem: boolean;
  typ, ps: PWideChar;
  keylen, pslen: PtrInt;
  len: cardinal;
  h: PCngMlKeyBlob;
  tmp: TSynTempBuffer;
begin
  // returns '' on error, e.g. for the cmbSeed of a key imported as cmbPrivate
  FastAssignNew(result);
  if key = nil then
    exit;
  kem := cka in CKA_MLKEM;
  typ := CNGML_BLOB[kem, blob];
  keylen := CngMlSize(cka, blob);
  ps := CngMlParamSet(cka, pslen);
  len := 0;
  if (WinBCrypt.ExportKey(key, nil, typ, nil, 0, len, 0) <> 0) or
     (len <> cardinal(SizeOf(h^) + pslen + keylen)) then // before allocation
    exit;
  h := tmp.Init(len);
  try
    if (WinBCrypt.ExportKey(key, nil, typ, h, len, len, 0) = 0) and
       (len = cardinal(tmp.len)) and
       (h^.dwMagic = CNGML_MAGIC[kem, blob]) and
       (h^.cbParameterSet = cardinal(pslen)) and
       (h^.cbKey = cardinal(keylen)) and
       CompareMem(@PByteArray(h)[SizeOf(h^)], ps, pslen) then
      FastSetRawByteString(result, @PByteArray(h)[SizeOf(h^) + pslen], keylen);
  finally
    if blob <> cmbPublic then
      FillCharFast(tmp.buf^, tmp.len, 0); // anti-forensic
    tmp.Done;
  end;
end;


{ TCryptPublicKeyCngMl }

destructor TCryptPublicKeyCngMl.Destroy;
begin
  inherited Destroy;
  CngMlFree(fKey);
end;

function TCryptPublicKeyCngMl.Load(Algorithm: TCryptKeyAlgo;
  const PublicKeySaved: RawByteString): boolean;
var
  raw: RawByteString;
begin
  result := false;
  if (fKeyAlgo <> ckaNone) or
     not (Algorithm in CKA_CNGML) then
    exit;
  // the raw format, as stored in a X.509 certificate, has a fixed size
  raw := PublicKeySaved;
  if length(raw) <> CngMlSize(Algorithm, cmbPublic) then
    // or the regular ASN1_SEQ format in PEM or DER, with this algorithm OID
    raw := SeqToEccPubKey(Algorithm, PemToDer(raw));
  fKey := CngMlImport(Algorithm, cmbPublic, pointer(raw), length(raw));
  if fKey = nil then
    exit;
  fKeyAlgo := Algorithm;
  result := true;
end;

function TCryptPublicKeyCngMl.Verify(Algorithm: TCryptAsymAlgo;
  Data, Sig: pointer; DataLen, SigLen: integer): boolean;
begin
  // no padding info is pure ML-DSA with an empty context, as X.509 or JWT
  result := (self <> nil) and
            (fKey <> nil) and
            (Algorithm in CAA_MLDSA) and
            (CAA_CKA[Algorithm] = fKeyAlgo) and // ML-DSA with this key size
            (DataLen >= 0) and // those are 32-bit unsigned values for Windows
            ((DataLen = 0) or (Data <> nil)) and
            (Sig <> nil) and
            (SigLen = MLDSA_SIGSIZE[Algorithm]) and
            (WinBCrypt.VerifySignature(
               fKey, nil, Data, DataLen, Sig, SigLen, 0) = 0);
end;

function TCryptPublicKeyCngMl.GetParams(out x, y: RawByteString): boolean;
begin
  result := false;
end;

function TCryptPublicKeyCngMl.Seal(const Message: RawByteString;
  const Cipher: RawUtf8): RawByteString;
begin
  FastAssignNew(result);
end;

function TCryptPublicKeyCngMl.Encapsulate(
  out Cipher, Secret: RawByteString): boolean;
var
  clen, slen: cardinal;
begin
  result := false;
  if (self = nil) or
     (fKey = nil) or
     not (fKeyAlgo in CKA_MLKEM) then
    exit;
  // no size query: FIPS 203 encapsulations and secrets have a fixed size
  clen := MLKEM_CIPHERSIZE[fKeyAlgo];
  slen := MLKEM_SECRETSIZE;
  try
    result := (WinBCrypt.Encapsulate(fKey,
                 FastNewRawByteString(Secret, slen), slen, slen,
                 FastNewRawByteString(Cipher, clen), clen, clen, 0) = 0) and
              (slen = MLKEM_SECRETSIZE) and
              (clen = MLKEM_CIPHERSIZE[fKeyAlgo]);
  finally
    if not result then
    begin
      FillZero(Secret);
      FastAssignNew(Cipher);
    end;
  end;
end;


{ TCryptPrivateKeyCngMl }

destructor TCryptPrivateKeyCngMl.Destroy;
begin
  inherited Destroy;
  CngMlFree(fKey);
end;

function TCryptPrivateKeyCngMl.FromDer(algo: TCryptKeyAlgo;
  const der: RawByteString; pub: TCryptPublicKey): boolean;
var
  bin, choice, raw: RawByteString;
  inp, key, seed, exp: TAsnBuffer;
  typ: integer;
begin
  result := false;
  if (fKey <> nil) or
     not (algo in CKA_CNGML) then
    exit;
  try
    bin := PemToDer(der);
    choice := SeqToEccPrivKey(algo, bin); // check the OID of this algorithm
    inp.Data := pointer(choice);
    inp.Len := length(choice);
    typ := AsnNextDer(inp, key);
    if inp.Len = 0 then // a single CHOICE - CngMlImport() checks its exact size
      case typ of
        ASN1_CTX0:   // seed
          fKey := CngMlImport(algo, cmbSeed, key.Data, key.Len);
        ASN1_OCTSTR: // expandedKey
          fKey := CngMlImport(algo, cmbPrivate, key.Data, key.Len);
        ASN1_SEQ:    // both, as saved by OpenSSL: they should be consistent
          if (AsnNextDer(key, seed) = ASN1_OCTSTR) and
             (seed.Len = CngMlSize(algo, cmbSeed)) and
             (AsnNextDer(key, exp) = ASN1_OCTSTR) and
             (exp.Len = CngMlSize(algo, cmbPrivate)) and
             (key.Len = 0) then
          begin
            fKey := CngMlImport(algo, cmbSeed, seed.Data, seed.Len);
            raw := CngMlExport(fKey, algo, cmbPrivate);
            if (raw = '') or
               not IsEqual(pointer(raw)^, exp.Data^, exp.Len) then // constant-time
              CngMlFree(fKey);
            FillZero(raw);
          end;
      end;
    // an associated public key should match this private key
    if (fKey <> nil) and
       (pub <> nil) then
    begin
      raw := CngMlExport(fKey, algo, cmbPublic);
      if (raw = '') or
         (PClass(pub)^ <> TCryptPublicKeyCngMl) or
         (pub.KeyAlgo <> algo) or
         (raw <> CngMlExport(TCryptPublicKeyCngMl(pub).fKey, algo, cmbPublic)) then
        CngMlFree(fKey);
    end;
    result := fKey <> nil;
  finally
    if not result then
      CngMlFree(fKey);
    FillZero(raw);
    FillZero(choice);
    FillZero(bin);
  end;
end;

function TCryptPrivateKeyCngMl.Generate(Algorithm: TCryptAsymAlgo): RawByteString;
begin
  result := Generate(CAA_CKA[Algorithm]);
end;

function TCryptPrivateKeyCngMl.Generate(Algorithm: TCryptKeyAlgo): RawByteString;
begin
  FastAssignNew(result);
  if (self = nil) or
     (fKeyAlgo <> ckaNone) or
     not (Algorithm in CKA_CNGML) then
    exit;
  fKey := CngMlGenerate(Algorithm);
  try
    result := CngMlExport(fKey, Algorithm, cmbPublic);
    if result <> '' then
      fKeyAlgo := Algorithm;
  finally
    if fKeyAlgo = ckaNone then
      CngMlFree(fKey); // no key is kept if its public key can not be returned
  end;
end;

function TCryptPrivateKeyCngMl.ToDer: RawByteString;
var
  typ: integer;
  key, oct: RawByteString;
begin
  FastAssignNew(result);
  if (self = nil) or
     (fKey = nil) then
    exit;
  try
    // the seed is what FIPS 204 / FIPS 203 compute the keys from
    typ := ASN1_CTX0;
    key := CngMlExport(fKey, fKeyAlgo, cmbSeed);
    if key = '' then
    begin
      // this key was loaded with no seed
      typ := ASN1_OCTSTR;
      key := CngMlExport(fKey, fKeyAlgo, cmbPrivate);
      if key = '' then
        exit;
    end;
    // PKCS#8 PrivateKeyInfo with the private key CHOICE, as OpenSSL 3.5
    oct := Asn(typ, [key]);
    FillZero(key);
    key := AsnOctStr(oct);
    FillZero(oct);
    result := Asn(ASN1_SEQ, [
                Asn(0), // version
                CkaToSeq(fKeyAlgo),
                key
              ]);
  finally
    FillZero(key);
    FillZero(oct);
  end;
end;

function TCryptPrivateKeyCngMl.ToSubjectPublicKey: RawByteString;
begin
  if (self = nil) or
     (fKey = nil) then
    FastAssignNew(result)
  else
    result := CngMlExport(fKey, fKeyAlgo, cmbPublic);
end;

function TCryptPrivateKeyCngMl.Sign(Algorithm: TCryptAsymAlgo;
  Data: pointer; DataLen: integer): RawByteString;
var
  len: cardinal;
begin
  FastAssignNew(result);
  if (self = nil) or
     (fKey = nil) or
     not (Algorithm in CAA_MLDSA) or
     (CAA_CKA[Algorithm] <> fKeyAlgo) or // ML-DSA with this key size
     (DataLen < 0) or // is a 32-bit unsigned value for Windows
     ((DataLen <> 0) and (Data = nil)) then
    exit;
  // no size query: FIPS 204 signatures have a fixed size
  len := MLDSA_SIGSIZE[Algorithm];
  // no padding info is pure ML-DSA with an empty context, as X.509 or JWT
  if (WinBCrypt.SignHash(fKey, nil, Data, DataLen,
        FastNewRawByteString(result, len), len, len, 0) <> 0) or
     (len <> MLDSA_SIGSIZE[Algorithm]) then
    FastAssignNew(result);
end;

function TCryptPrivateKeyCngMl.Open(const Message: RawByteString;
  const Cipher: RawUtf8): RawByteString;
begin
  FastAssignNew(result);
end;

function TCryptPrivateKeyCngMl.Decapsulate(const Cipher: RawByteString;
  out Secret: RawByteString): boolean;
var
  slen: cardinal;
begin
  result := false;
  if (self = nil) or
     (fKey = nil) or
     not (fKeyAlgo in CKA_MLKEM) or
     (length(Cipher) <> MLKEM_CIPHERSIZE[fKeyAlgo]) then
    exit;
  // a tampered Cipher returns true with an unrelated Secret, as FIPS 203
  slen := MLKEM_SECRETSIZE;
  try
    result := (WinBCrypt.Decapsulate(fKey, pointer(Cipher), length(Cipher),
                 FastNewRawByteString(Secret, slen), slen, slen, 0) = 0) and
              (slen = MLKEM_SECRETSIZE);
  finally
    if not result then
      FillZero(Secret);
  end;
end;


type
  /// 'ML-DSA-44' .. 'ML-DSA-87' Asym() algorithms over the classes above
  TCryptAsymCngMl = class(TCryptAsym)
  protected
    fCaa: TCryptAsymAlgo;
  public
    constructor Create(const name: RawUtf8); override;
    function KeyAlgo: TCryptKeyAlgo; override;
    procedure GenerateDer(out pub, priv: RawByteString;
      const privpwd: RawUtf8); override;
    function Sign(hasher: TCryptHasher; msg: pointer; msglen: PtrInt;
      const priv: RawByteString; out sig: RawByteString;
      const privpwd: RawUtf8 = ''): boolean; override;
    function Verify(hasher: TCryptHasher; msg: pointer; msglen: PtrInt;
      const pub, sig: RawByteString): boolean; override;
  end;


{ TCryptAsymCngMl }

constructor TCryptAsymCngMl.Create(const name: RawUtf8);
begin
  fCaa := caaMlDsa44; // name is CAA_JWT[] with an optional '-cng' suffix
  while not IdemPChar(pointer(name), pointer(CAA_JWT[fCaa])) do
    if fCaa = caaMlDsa87 then
      ECrypt.RaiseUtf8('%.Create: unsupported %', [self, name])
    else
      inc(fCaa);
  inherited Create(name); // also register it to GlobalCryptAlgo main list
end;

function TCryptAsymCngMl.KeyAlgo: TCryptKeyAlgo;
begin
  result := CAA_CKA[fCaa];
end;

procedure TCryptAsymCngMl.GenerateDer(out pub, priv: RawByteString;
  const privpwd: RawUtf8);
var
  key: ICryptPrivateKey;
begin
  if privpwd <> '' then
    ECrypt.RaiseUtf8('%.GenerateDer(%): unsupported privpwd', [self, fName]);
  key := TCryptPrivateKeyCngMl.Create;
  pub := key.Generate(fCaa);
  if pub = '' then
    exit;
  priv := key.ToDer;
  if priv = '' then
    FastAssignNew(pub)
  else
    pub := X509PubKeyToDer(CAA_CKA[fCaa], pub);
end;

function TCryptAsymCngMl.Sign(hasher: TCryptHasher; msg: pointer;
  msglen: PtrInt; const priv: RawByteString; out sig: RawByteString;
  const privpwd: RawUtf8): boolean;
var
  key: ICryptPrivateKey;
begin
  result := false;
  FastAssignNew(sig);
  if (PtrUInt(msglen) > PtrUInt(high(integer))) or
     ((msglen <> 0) and (msg = nil)) then
    exit; // do not narrow an out-of-range PtrInt on Win64
  key := TCryptPrivateKeyCngMl.Create; // hasher is ignored: pure signature
  if key.Load(CAA_CKA[fCaa], nil, priv, privpwd) then
    sig := key.Sign(fCaa, msg, integer(msglen));
  result := sig <> '';
end;

function TCryptAsymCngMl.Verify(hasher: TCryptHasher; msg: pointer;
  msglen: PtrInt; const pub, sig: RawByteString): boolean;
var
  key: ICryptPublicKey;
begin
  result := false;
  if (PtrUInt(msglen) > PtrUInt(high(integer))) or
     ((msglen <> 0) and (msg = nil)) or
     (length(sig) <> MLDSA_SIGSIZE[fCaa]) then
    exit;
  key := TCryptPublicKeyCngMl.Create;
  result := key.Load(CAA_CKA[fCaa], pub) and
            key.Verify(fCaa, msg, pointer(sig), integer(msglen), length(sig));
end;


{ ***************** High-Level Windows Certificate Store Integration }

{ TCryptCertAlgoCng }

constructor TCryptCertAlgoCng.Create(aCertStore: TSystemCertificateStore;
  aLocations: TWinCertStoreLocations; aLog: TSynLogClass);
begin
  if aLog = nil then
    aLog := TSynLog;
  fLog := aLog;
  fCertStore := aCertStore;
  fLocations := aLocations;
  Refresh;
end;

procedure TCryptCertAlgoCng.LoadStore(Location: TWinCertStoreLocation);
var
  store: TWinCertStore;
  cert: ICryptCertCng;
  n: PtrInt;
  info: TWinCertKeyProviderInfo;
  log: ISynLog;
begin
  fLog.EnterLocal(log, 'LoadStore %', [WINCNG_LOCATION_TEXT[Location]], self);
  store := TWinCertStore.Create(fCertStore, Location);
  try
    if store.Handle <> nil then
      while store.Next do
      begin
        if WinCertCtxtKeyProvider(store.Context, info) then
        try
          cert := TCryptCertCng.Create(self, fLog, store.Context,
            Location, [wckCompareKey], @info);
          n := length(fCert);
          SetLength(fCert, n + 1);
          fCert[n] := cert;
        except
          on E: Exception do
            if Assigned(log) then
              log.Log(sllTrace, 'LoadStore: ignored % at % certificate due to %',
                [info.Container, info.Provider, E], self);
        end;
      end
    else if Assigned(log) then
      log.Log(sllLastError, 'LoadStore: CertOpenStore failed', self)
  finally
    store.Free;
  end;
end;

procedure TCryptCertAlgoCng.Refresh;
var
  wcsl: TWinCertStoreLocation;
begin
  if self = nil then
    exit;
  fCert := nil; // clear any previous certificates
  if not NCrypt.Exists then
  begin
    fLog.Add.Log(sllWarning,
      'Refresh: Windows CNG is not available on %', [OSVersionShort], self);
    exit;
  end;
  for wcsl := low(wcsl) to high(wcsl) do
    if wcsl in fLocations then
      LoadStore(wcsl);
  fLog.Add.Log(sllDebug,
    'Refresh: loaded % CNG certificate(s)', [length(fCert)], self);
end;

function TCryptCertAlgoCng.Find(const Value: RawByteString;
  Method: TCryptCertComparer; MaxCount: integer): ICryptCertCngs;
begin
  result := nil;
  if (self <> nil) and
     (fCert <> nil) then
    TCryptCertCng.InternalFind(pointer(fCert), Value, Method, length(fCert),
      MaxCount, ICryptCerts(result));
end;

function TCryptCertAlgoCng.FindOne(const Value: RawByteString;
  Method: TCryptCertComparer): ICryptCertCng;
var
  found: ICryptCertCngs;
begin
  result := nil;
  if self = nil then
    exit;
  found := Find(Value, Method, 1);
  if found <> nil then
    result := found[0]; // return the first
end;

function TCryptCertAlgoCng.Cert: ICryptCertCngs;
begin
  if self = nil then
    result := nil
  else
    result := fCert;
end;


{ TCryptCertCng }

constructor TCryptCertCng.Create(aOwner: TCryptCertAlgoCng;
  aLogClass: TSynLogClass; aContext: PCCERT_CONTEXT; aLocation: TWinCertStoreLocation;
  aKeyOptions: TWinCertCngKeyOptions; aInfo: PWinCertKeyProviderInfo);
var
  der: RawByteString;
  xka: TXPublicKeyAlgorithm;
begin
  if aContext = nil then
    ECryptCertCng.RaiseU('TCryptCertCng.Create: invalid context');
  inherited Create;
  fKeyOptions := aKeyOptions;
  fLogClass := aLogClass;
  if aOwner <> nil then // nil from LoadPkcs12()
  begin
    fCryptAlgo := aOwner;
    fCertStore := aOwner.fCertStore;
    fStoreLocation := aLocation;
    if aInfo = nil then
      ECryptCertCng.RaiseU('TCryptCertCng.Create: missing provider info');
    fKeyProvider := aInfo^.Provider;
    fKeyContainer := aInfo^.Container;
  end;
  fContext := CertDuplicateCertificateContext(aContext); // increment refcount
  if fContext = nil then
    RaiseError('Create: CertDuplicateCertificateContext failed');
  FastSetRawByteString(
    der, fContext^.pbCertEncoded, fContext^.cbCertEncoded);
  fX509 := TX509.Create;
  if not fX509.LoadFromDer(der) then
    RaiseError('Create: invalid X.509 certificate');
  xka := fX509.Signed.SubjectPublicKeyAlgorithm;
  if not (xka in [xkaRsa, xkaRsaPss, xkaEcc256, xkaEcc384, xkaEcc512,
                  xkaMlDsa44 .. xkaMlDsa87, xkaMlKem512 .. xkaMlKem1024]) then
    RaiseError('Create: unsupported public key algorithm %',
      [ToText(xka)^]);
  // XKA_TO_CAA defaults RSA/RSA-PSS to SHA-256, as with PKCS#11
  // - its range excludes ML-KEM, which has no signature algorithm
  if not (XKA_TO_CKA[xka] in CKA_MLKEM) then
    fCaa := XKA_TO_CAA[xka];
  // safe access of its own private key using the Windows CNG API
  fPrivateKey := TCryptPrivateKeyCng.Create(self);
end;

const
  PKCS12_FLAGS: array[boolean] of cardinal = (
    // non-persistent key handle for in-process CNG signing/decryption
    PKCS12_INCLUDE_EXTENDED_PROPERTIES or
    PKCS12_ALWAYS_CNG_KSP or
    PKCS12_NO_PERSIST_KEY,
    // Schannel needs a KSP name it can reopen, not a process-local key handle:
    // force current-user keys and ignore saved certificate extended properties
    PKCS12_ALWAYS_CNG_KSP or
    CRYPT_USER_KEYSET);

  PKCS12_WCK: array[boolean] of TWinCertCngKeyOptions = (
    // we can cache instances from the Windows store
    [wckCache,
     wckSilent],
    // SChannel won't cache its transient instance but should be searchable
    [wckCompareKey,
     wckSilent]);

class function TCryptCertCng.LoadPkcs12(const Pfx: RawByteString;
  const Password: SpiUtf8; aLog: TSynLogClass; ForSChannel: boolean): ICryptCertCng;
var
  store: HCERTSTORE;
  ctxt: PCCERT_CONTEXT;
  key: TWinCertCngKey;
  cert: TCryptCertCng;
  opt: TWinCertCngKeyOptions;
  err: cardinal;
  info: TWinCertKeyProviderInfo;
  log: ISynLog;
begin
  result := nil;
  if aLog = nil then
    aLog := TSynLog;
  aLog.EnterLocal(log, '%.LoadPkcs12 len=% SChannel=%',
    [self, length(Pfx), ord(ForSChannel)], nil);
  if Pfx = '' then
    exit;
  if not NCrypt.Exists then
  begin
    aLog.Add.Log(sllWarning, '%.LoadPkcs12: Windows CNG is not available on %',
      [OSVersionShort]);
    exit;
  end;
  store := nil;
  ctxt := nil;
  err := WinCertStoreImportPfx(Pfx, Password, store, PKCS12_FLAGS[ForSChannel]);
  if err <> NO_ERROR then
  begin
    if Assigned(log) then
      log.Log(sllTrace, '%.LoadPkcs12: PFXImportCertStore failed %',
        [self, OsErrorShort(err)], nil);
    exit;
  end;
  try
    // search for the first key in this PFX
    opt := PKCS12_WCK[ForSChannel];
    repeat
      ctxt := CertEnumCertificatesInStore(store, {prevcert=}ctxt);
      if ctxt = nil then
        exit;
    until key.Init(ctxt, opt) = NO_ERROR;
    key.Done;
    if not WinCertCtxtKeyProvider(ctxt, info) then
      if ForSChannel then // CNG signing/decryption succeed without any provider
      begin
        if Assigned(log) then
          log.Log(sllLastError,
            '%.LoadPkcs12: WinCertCtxtKeyProvider failed', [self], nil);
        exit; // Schannel cannot reopen this key in its own process
      end;
    if ForSChannel then
      if (info.ProviderType <> 0) or // LoadPKCS12() is CNG-only
         (info.Provider = '') or
         (info.Container = '') then
      begin
        if Assigned(log) then
          log.Log(sllTrace,
            '%.LoadPkcs12: unsupported type=% prov=% cont=% for SChannel',
            [self, info.ProviderType, info.Provider, info.Container], nil);
        exit; // Schannel cannot reopen this key in its own process
      end;
    cert := TCryptCertCng.Create({owner=}nil, aLog, ctxt, wcslCurrentUser, opt);
    result := cert; // interface must own the instance even if a later step raises
    if ForSChannel then
    begin
      // setup internal hidden parameters for proper ownership
      cert.fKeyProvider := info.Provider;
      cert.fKeyContainer := info.Container;
      cert.fImportedStore := store; // transfer key cleanup ownership
      store := nil; // no WinCertStoreDeleteImportedCngKeys() release below
    end;
    if Assigned(log) then
      log.Log(sllDebug,
        '%.LoadPkcs12: loaded prov=% cont=% sn=% cn=% skid=% sha1=%',
        [self, info.Provider, info.Container, result.GetSerial,
         result.GetSubject, result.GetSubjectKey, info.Hash]);
  finally
    if ctxt <> nil then
      CertFreeCertificateContext(ctxt);
    if store <> nil then
    try
      if ForSChannel then
        WinCertStoreDeleteImportedCngKeys(store, aLog.DoLog);
    finally
      CertCloseStore(store, CERT_CLOSE_STORE_DEFAULT);
    end;
  end;
end;

procedure TCryptCertCng.Clear;
begin
  // also called by Destroy
  if fContext <> nil then
  begin
    CertFreeCertificateContext(fContext);
    fContext := nil;
  end;
  inherited Clear; // release fPrivateKey and fX509 instances
  if fImportedStore = nil then
    exit;
  // the caller must already have released all Schannel TLS connections
  try
    WinCertStoreDeleteImportedCngKeys(fImportedStore, fLogClass.DoLog);
  except
    // do not propagate cleanup errors from a destructor
    on E: Exception do
      if fLogClass <> nil then
        fLogClass.Add.Log(sllWarning,
          'LoadPkcs12: imported CNG key cleanup raised %', [PClass(E)^]);
  end;
  CertCloseStore(fImportedStore, CERT_CLOSE_STORE_DEFAULT);
  fImportedStore := nil;
end;

procedure TCryptCertCng.RaiseError(const Msg: ShortString);
begin
  ECryptCertCng.RaiseUtf8('% (provider=% key=%) %',
    [self, fKeyProvider, fKeyContainer, Msg]);
end;

// ICryptCert methods

function TCryptCertCng.AsymAlgo: TCryptAsymAlgo;
begin
  // don't return fCryptAlgo.AsymAlgo which is not relevant here
  if IsKem then
    result := CertAlgo.AsymAlgo // raises: KEM has no signature algorithm
  else
    result := fCaa;
end;

function TCryptCertCng.CertAlgo: TCryptCertAlgo;
begin
  // certificate parsing/verification still uses the regular TX509 engine
  result := ResolveCertAlgo(fCaa);
end;

function TCryptCertCng.Generate(Usages: TCryptCertUsages;
  const Subjects: RawUtf8; const Authority: ICryptCert;
  ExpireDays, ValidDays: integer; Fields: PCryptCertFields): ICryptCert;
begin
  result := nil; // certificate/key generation belongs to Windows
end;

function TCryptCertCng.Load(const Saved: RawByteString;
  Content: TCryptCertContent; const PrivatePassword: SpiUtf8): boolean;
begin
  result := false; // identities are discovered from Windows stores
end;

function TCryptCertCng.Save(Content: TCryptCertContent;
  const PrivatePassword: SpiUtf8; Format: TCryptCertFormat): RawByteString;
begin
  FastAssignNew(result);
  if not (Format in [ccfBinary, ccfPem]) then
    // hexa/base64 variants are handled by TCryptCert
    result := inherited Save(Content, PrivatePassword, Format)
  else
    case Content of
      cccCertOnly:
        if fX509 <> nil then
        begin
          result := fX509.SaveToDer;
          if Format = ccfPem then
            result := DerToPem(result, pemCertificate);
        end;
    else
      RaiseError(
        'Save: only cccCertOnly is supported for a Windows CNG key');
    end;
end;

function TCryptCertCng.SetPrivateKey(
  const saved: RawByteString): boolean;
begin
  result := false; // private material stays in Windows CNG
end;

function TCryptCertCng.Sign(Data: pointer; Len: integer;
  Usage: TCryptCertUsage): RawByteString;
begin
  if HasPrivateSecret and
     (fX509 <> nil) and
     not IsKem and
     (Usage in fX509.Usages) then
    result := fPrivateKey.Sign(fCaa, Data, Len)
  else
    FastAssignNew(result);
end;

procedure TCryptCertCng.Sign(const Authority: ICryptCert);
begin
  RaiseError(
    'Sign(Authority) is not supported - use TCryptCertX509 instead');
end;

// ICryptCertCng methods

procedure TCryptCertCng.SetAsymAlgo(caa: TCryptAsymAlgo);
begin
  if IsKem then
    RaiseError('SetAsymAlgo: KEM has no signature algorithm');
  if caa = fCaa then
    exit;
  if fX509 = nil then
    RaiseError('SetAsymAlgo: no X.509 certificate');
  case fX509.Signed.SubjectPublicKeyAlgorithm of
    xkaRsa:
      // an unrestricted RSA CNG key may sign with PKCS#1 or PSS
      if caa in CAA_RSA then
      begin
        fCaa := caa;
        exit;
      end;
    xkaRsaPss:
      // an RSA-PSS SubjectPublicKeyInfo remains PSS-restricted
      if caa in CAA_PSS then
      begin
        fCaa := caa;
        exit;
      end;
  else
    // ECC and ML-DSA should remain exactly compatible with their key algorithm
    if CAA_CKA[fCaa] = CAA_CKA[caa] then
    begin
      fCaa := caa;
      exit;
    end;
  end;
  RaiseError('SetAsymAlgo(%): incompatible with the % public key',
    [ToText(caa)^, ToText(fX509.Signed.SubjectPublicKeyAlgorithm)^]);
end;

procedure TCryptCertCng.SetSilent(Value: boolean);
begin
  if Value then
    include(fKeyOptions, wckSilent)
  else
    exclude(fKeyOptions, wckSilent);
end;

function TCryptCertCng.Silent: boolean;
begin
  result := wckSilent in fKeyOptions;
end;

function TCryptCertCng.GetSystemStore(out CertStore: TSystemCertificateStore;
  out Location: TWinCertStoreLocation): boolean;
begin
  CertStore := fCertStore;
  Location := fStoreLocation;
  result := fCryptAlgo <> nil;
end;

function TCryptCertCng.KeyProvider: RawUtf8;
begin
  result := fKeyProvider;
end;

function TCryptCertCng.KeyContainer: RawUtf8;
begin
  result := fKeyContainer;
end;

function TCryptCertCng.WinContext: PCCERT_CONTEXT;
begin
  result := fContext;
end;



procedure InitializeUnit;
var
  kem: boolean;
  cka: TCryptKeyAlgo;
  caa: TCryptAsymAlgo;
begin
  // Windows 11 24H2+ knows ML-DSA and ML-KEM: asking for an algorithm provider
  // is the only way to know it - RegisterOpenSsl may override those classes
  if not (wsWeakCng in WindowsSpecs) and // Wine only implements stubs
     WinBCrypt.Available then
    for kem := false to Assigned(WinBCrypt.Encapsulate) and // ML-KEM own API
                        Assigned(WinBCrypt.Decapsulate) do
      if WinBCrypt.OpenAlgorithmProvider(
           CngMlProvider[kem], CNGML_ALGORITHM[kem], nil, 0) <> 0 then
        CngMlProvider[kem] := nil;
  for cka := ckaMlDsa44 to ckaMlKem1024 do
    if CngMlProvider[cka in CKA_MLKEM] <> nil then
    begin
      CryptPublicKey[cka]  := TCryptPublicKeyCngMl;
      CryptPrivateKey[cka] := TCryptPrivateKeyCngMl;
    end;
  if CngMlProvider[{kem=}false] <> nil then
    for caa := caaMlDsa44 to caaMlDsa87 do
      CryptAsym[caa] := TCryptAsymCngMl.Implements([
        CAA_JWT[caa], CAA_JWT[caa] + '-cng']);
end;

procedure FinalizeUnit;
var
  kem: boolean;
begin
  for kem := false to true do
    if CngMlProvider[kem] <> nil then
      WinBCrypt.CloseAlgorithmProvider(CngMlProvider[kem], 0);
  {$ifdef USE_PROV_RSA_AES}
  if (CryptoApiAesProvider <> nil) and
     (CryptoApiAesProvider <> HCRYPTPROV_NOTTESTED) then
    CryptoApi.ReleaseContext(CryptoApiAesProvider, 0);
  {$endif USE_PROV_RSA_AES}
end;

initialization
  InitializeUnit;

finalization
  FinalizeUnit;

{$else}
implementation // do-nothing unit on POSIX
{$endif OSWINDOWS}

end.
