/// Framework Core X.509 Certificates Support
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.crypt.x509;

{
  *****************************************************************************

   X.509 Certificates Implementation - see RFC 5280
    - X.509 Fields Logic
    - X.509 Certificates and Certificate Signing Request (CSR)
    - X.509 Certificate Revocation List (CRL)
    - X.509 Private Key Infrastructure (PKI)
    - Registration of our X.509 Engine to the TCryptCert/TCryptStore Factories

  *****************************************************************************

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
  mormot.core.os.security,
  mormot.core.rtti,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.data,
  mormot.core.datetime,
  mormot.core.variants,
  mormot.core.json,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.crypt.factory,
  mormot.crypt.ecc256r1,
  mormot.crypt.ecc,
  mormot.crypt.rsa;


{ **************** X.509 Fields Logic }

// note: all X.509 type names in this unit start with TX

type
  /// exception raised by this unit
  EX509 = class(ESynException);

  /// known X.501 Type Names, as stored in X.509 Certificates attributes
  // - as defined in RFC 5280 appendix A, and available via TXName.Names[]
  // - corresponding Relative Distinguished Name (RDN) text follows most
  // identifiers, e.g. xaCN for 'CN' - see also TextToXa() and XA_TEXT[]
  // - should match TXAttrOs as defined in mormot.core.os.Security.pas
  TXAttr = (
    xaNone,
    xaDC,   // domainComponent (0.9.2342.19200300.100.1.25)
    xaUID,  // userID (0.9.2342.19200300.100.1.1)
    xaCN,   // commonName (2.5.4.3)
    xaSER,  // serialNumber (2.5.4.5)
    xaC,    // countryName (2.5.4.6)
    xaL,    // localityName (2.5.4.7)
    xaST,   // stateOrProvinceName (2.5.4.8)
    xaSA,   // streetAddress (2.5.4.9)
    xaO,    // organizationName (2.5.4.10)
    xaOU,   // organizationalUnitName (2.5.4.11)
    xaT,    // title (2.5.4.12)
    xaTN,   // telephoneNumber (2.5.4.20)
    xaN,    // name (2.5.4.41)
    xaSN,   // surname (2.5.4.4)
    xaGN,   // givenName (2.5.4.42)
    xaI,    // initials (2.5.4.43)
    xaGQ,   // generationQualifier (2.5.4.44)
    xaQ,    // distinguishedNameQualifier (2.5.4.46)
    xaP,    // pseudonym (2.5.4.65)
    xaE);   // emailAddress (1.2.840.113549.1.9.1)

  /// known X.509 v3 Certificate extensions
  // - standard extensions as defined in RFC 5280 4.2.1
  TXExtension = (
    xeNone,
    xeSubjectDirAttributes,             // 2.5.29.9
    xeSubjectKeyIdentifier,             // 2.5.29.14
    xeKeyUsage,                         // 2.5.29.15
    xeSubjectAlternativeName,           // 2.5.29.17
    xeIssuerAlternativeName,            // 2.5.29.18
    xeBasicConstraints,                 // 2.5.29.19
    xeNameConstraints,                  // 2.5.29.30
    xeCrlDistributionPoints,            // 2.5.29.31
    xeCertificatePolicies,              // 2.5.29.32
    xePolicyMappings,                   // 2.5.29.33
    xeAuthorityKeyIdentifier,           // 2.5.29.35
    xePolicyConstraints,                // 2.5.29.36
    xeExtendedKeyUsage,                 // 2.5.29.37
    xeAuthorityInformationAccess,       // 1.3.6.1.5.5.7.1.1 = ASN1_OID_AIA
    xeGoogleSignedCertificateTimestamp, // 1.3.6.1.4.1.11129.2.4.2
    xeNetscapeComment);                 // 2.16.840.1.113730.1.13

  /// X.509 Certificate Key Usage - see RFC 5280 Section 4.2.1.3
  // - bit order is inverted to the RFC due to BITSTRING encoding
  TXKeyUsage = (
    xuEncipherOnly,
    xuCrlSign,
    xuKeyCertSign,
    xuKeyAgreement,
    xuDataEncipherment,
    xuKeyEncipherment,
    xuNonRepudiation,
    xuDigitalsignature,
    xuDecipherOnly);

  /// set of X.509 Certificate Key Usages - see RFC 5280 Section 4.2.1.3
  TXKeyUsages = set of TXKeyUsage;

  /// X.509 Certificate Extended Key Usage - see RFC 5280 Section 4.2.1.12
  TXExtendedKeyUsage = (
    xkuNone,
    xkuServerAuth,         // 1.3.6.1.5.5.7.3.1
    xkuClientAuth,         // 1.3.6.1.5.5.7.3.2
    xkuCodeSigning,        // 1.3.6.1.5.5.7.3.3
    xkuEmailProtection,    // 1.3.6.1.5.5.7.3.4
    xkuTimeStamping,       // 1.3.6.1.5.5.7.3.8
    xkuOcspSigning,        // 1.3.6.1.5.5.7.3.9
    xkuMsPublisher);       // 1.3.6.1.4.1.311.76.8.1

  /// set of X.509 Certificate Extended Key Usage - see RFC 5280 Section 4.2.1.12
  TXExtendedKeyUsages = set of TXExtendedKeyUsage;

  /// supported X.509 Signature Algorithms
  // - implement RSA, RSA-PSS and ECC-256 asymmetric algorithms using our units
  // - ECC-384, ECC-512, EdDSA and ML-DSA are available if mormot.crypt.openssl
  // is set - the latter with OpenSSL 3.5+
  // - for safety, any unsafe algorithms (e.g. MD5 or SHA-1) are not defined
  TXSignatureAlgorithm = (
    xsaNone,
    xsaSha256Rsa,
    xsaSha384Rsa,
    xsaSha512Rsa,
    xsaSha256RsaPss,
    xsaSha384RsaPss,
    xsaSha512RsaPss,
    xsaSha256Ecc256,
    xsaSha384Ecc384,
    xsaSha512Ecc512,
    xsaSha512EdDSA,
    xsaMlDsa44,
    xsaMlDsa65,
    xsaMlDsa87);

  /// supported TX509.SubjectPublicKeyAlgorithm values
  TXPublicKeyAlgorithm = (
    xkaNone,
    xkaRsa,
    xkaRsaPss,
    xkaEcc256,
    xkaEcc384,
    xkaEcc512,
    xkaEdDSA,
    xkaMlDsa44,
    xkaMlDsa65,
    xkaMlDsa87,
    xkaMlKem512,
    xkaMlKem768,
    xkaMlKem1024);

  /// store the CSV of the values of each kind of known attributes
  // - as used in TXName.Name and TX509.Issuer
  TXAttrNames = array[TXAttr] of RawUtf8;

  /// decoded extensions as defined for X.509 v3 certificates
  // - as used in TXTbsCertificate.Extension[] and TX509.Extension
  TXExtensions = array[TXExtension] of RawUtf8;

  /// a X.501 Type Name as used in X.509 Certificate Issuer and Subject fields
  {$ifdef USERECORDWITHMETHODS}
  TXName = record
  {$else}
  TXName = object
  {$endif USERECORDWITHMETHODS}
  private
    fSafe: TLightLock;
    fCachedAsn, fCachedCanonical: RawByteString;
    fCachedText: RawUtf8;
    procedure ComputeAsn;
    procedure ComputeText;
    procedure ComputeCanonical;
  public
    /// CSV of the values of each kind of known attributes
    // - each CSV part will emit its own SETOF: multi-valued RDNs (using + in
    // RFC 4514 notation) are not supported nor generated
    // - only a naive CSV is used, and it is encoded in a fixed conventional
    // order - use FromDNText() if you want to specify any kind of RFC 4514 DN
    Name: TXAttrNames;
    /// values which are not part of the known attributes
    Other: TCryptCustomExts;
    /// convert Name[a] from CSV to an array of RawUtf8
    function NameArray(a: TXAttr): TRawUtf8DynArray;
    /// the raw ASN1_SEQ encoded value of this name
    // - is cached internally for efficiency
    function ToBinary: RawByteString;
    /// return the values as a single line RFC 4514 Distinguished Name (DN) text
    // - e.g. 'C=US,O=Let''s Encrypt,CN=R3' - following XA_TEXT[] attribute names
    // - is cached internally for efficiency
    function AsDNText: RawUtf8;
    /// could be used when TXName was not initialized as part of a class
    procedure Init;
    /// fill the whole record with zeros - but keep internal fSafe counter
    procedure Clear;
    /// unserialize the X.501 Type Name from raw ASN1_SEQ binary
    function FromAsn(const seq: TAsnObject): boolean;
    /// unserialize the X.501 Type Name from the next raw ASN1_SEQ binary
    function FromAsnNext(var pos: integer; const der: TAsnObject): boolean;
      {$ifdef HASINLINE}inline;{$endif}
    /// fill the whole record from RFC 4514 Distinguished Name (DN) text
    // - e.g. 'CN=John Doe+UID=123,O=Example\, Inc.,C=US' supporting multiple RDN
    // - is encoded directly into internal ASN.1 binary in the same exact order
    // - returns false on incorrect input, e.g. invalid RFC 4514 escaped UTF-8
    // - is the reverse to AsDNText method - following XA_TEXT[] attribute names
    function FromDNText(const text: RawUtf8): boolean;
    /// fill Name[] attributes with TCryptCertFields information
    procedure FromFields(const fields: TCryptCertFields);
    /// fill TCryptCertFields information with Name[] attributes
    procedure ToFields(var fields: TCryptCertFields);
    /// return Name[] by RDN, or ToDigest() by hash name, or by FindOid()
    function Get(const Rdn: RawUtf8): RawUtf8;
    /// return the hash of the normalized Binary of this field
    function ToDigest(algo: THashAlgo = hfSha1): RawUtf8;
    /// compare the ToBinary DER content of two X.501 names
    function CompareBinary(var Another: TXName): integer;
    /// compare the content of two X.501 names more relaxed than CompareBinary()
    // - use an internal normalization encoding similar to X509_NAME_cmp()
    function CompareCanonical(var Another: TXName): integer;
    /// return the UTF-8 text value of a given text OID
    // - search in Other[] then Name[]
    function FindOid(const oid: RawUtf8): RawUtf8;
    /// to be called once any field has been changed to refresh internal caches
    procedure AfterModified;
  end;

/// convert a X.501 name ASN.1 binary as a single line Distinguished Name text
function XNameAsDN(const Der: TAsnObject): RawUtf8;

/// normalize a X.501 name text into lowercase, removing unneeded spaces
// - d^ should have at least send-s+4 bytes available
// - store a 32-bit big-endian length followed by the normalized UTF-8
// - returns the total number of bytes written, including the length prefix
function XNameNormalize(s, send, d: PUtf8Char): PtrInt;

function ToText(e: TXExtension): PShortString; overload;
function ToText(u: TXKeyUsage): PShortString; overload;
function ToText(x: TXExtendedKeyUsage): PShortString; overload;
function ToText(a: TXSignatureAlgorithm): PShortString; overload;
function ToText(a: TXPublicKeyAlgorithm): PShortString; overload;

/// identifies the known RDN text e.g. 'CN' as xaCN or 'OU' as xaOU
function TextToXa(const Rdn: RawUtf8): TXAttr;

const
  /// internal lookup table from X.509 Signature to Public Key Algorithms
  XSA_TO_XKA: array[TXSignatureAlgorithm] of TXPublicKeyAlgorithm = (
    xkaNone,     // xsaNone
    xkaRsa,      // xsaSha256Rsa
    xkaRsa,      // xsaSha384Rsa
    xkaRsa,      // xsaSha512Rsa
    xkaRsaPss,   // xsaSha256RsaPss
    xkaRsaPss,   // xsaSha384RsaPss
    xkaRsaPss,   // xsaSha512RsaPss
    xkaEcc256,   // xsaSha256Ecc256
    xkaEcc384,   // xsaSha384Ecc384
    xkaEcc512,   // xsaSha512Ecc512
    xkaEdDSA,    // xsaSha512EdDSA
    xkaMlDsa44,  // xsaMlDsa44
    xkaMlDsa65,  // xsaMlDsa65
    xkaMlDsa87); // xsaMlDsa87

  /// internal lookup table from X.509 Signature to Hash Algorithms
  XSA_TO_HF: array[TXSignatureAlgorithm] of THashAlgo = (
    hfSha256,    // xsaNone
    hfSha256,    // xsaSha256Rsa
    hfSha384,    // xsaSha384Rsa
    hfSha512,    // xsaSha512Rsa
    hfSha256,    // xsaSha256RsaPss
    hfSha384,    // xsaSha384RsaPss
    hfSha512,    // xsaSha512RsaPss
    hfSha256,    // xsaSha256Ecc256
    hfSha384,    // xsaSha384Ecc384
    hfSha512,    // xsaSha512Ecc512
    hfSha512,    // xsaSha512EdDSA - the hash is embedded with OpenSSL
    hfSha512,    // xsaMlDsa44 - has no digest: SHA-512 as RFC 9882 for CMS
    hfSha512,    // xsaMlDsa65
    hfSha512);   // xsaMlDsa87

  /// internal lookup table from X.509 Signature to ICryptCert Algorithms
  XSA_TO_CAA: array[TXSignatureAlgorithm] of TCryptAsymAlgo = (
    caaES256K,   // xsaNone
    caaRS256,    // xsaSha256Rsa
    caaRS384,    // xsaSha384Rsa
    caaRS512,    // xsaSha512Rsa
    caaPS256,    // xsaSha256RsaPss
    caaPS384,    // xsaSha384RsaPss
    caaPS512,    // xsaSha512RsaPss
    caaES256,    // xsaSha256Ecc256
    caaES384,    // xsaSha256Ecc384
    caaES512,    // xsaSha256Ecc512
    caaEdDSA,    // xsaSha512EdDSA
    caaMlDsa44,  // xsaMlDsa44
    caaMlDsa65,  // xsaMlDsa65
    caaMlDsa87); // xsaMlDsa87

  /// internal lookup table from ICryptCert Algorithms to X.509 Signature
  CAA_TO_XSA: array[TCryptAsymAlgo] of TXSignatureAlgorithm = (
    xsaSha256Ecc256,  // caaES256
    xsaSha384Ecc384,  // caaES384
    xsaSha512Ecc512,  // caaES512
    xsaNone,          // caaES256K
    xsaSha256Rsa,     // caaRS256
    xsaSha384Rsa,     // caaRS384
    xsaSha512Rsa,     // caaRS512
    xsaSha256RsaPss,  // caaPS256
    xsaSha384RsaPss,  // caaPS384
    xsaSha512RsaPss,  // caaPS512
    xsaSha512EdDSA,   // caaEdDSA
    xsaMlDsa44,       // caaMlDsa44
    xsaMlDsa65,       // caaMlDsa65
    xsaMlDsa87);      // caaMlDsa87

  /// internal lookup table from X.509 Signature Algorithm as text
  XSA_TXT: array[TXSignatureAlgorithm] of RawUtf8 = (
    'none',                           // xsaNone
    'SHA256 with RSA encryption',     // xsaSha256Rsa
    'SHA384 with RSA encryption',     // xsaSha384Rsa
    'SHA512 with RSA encryption',     // xsaSha512Rsa
    'SHA256 with RSA-PSS encryption', // xsaSha256RsaPss
    'SHA384 with RSA-PSS encryption', // xsaSha384RsaPss
    'SHA512 with RSA-PSS encryption', // xsaSha512RsaPss
    'SHA256 with prime256v1 ECDSA',   // xsaSha256Ecc256
    'SHA384 with secp384r1 ECDSA',    // xsaSha384Ecc384
    'SHA512 with secp521r1 ECDSA' ,   // xsaSha512Ecc512
    'SHA512 with Ed25519 ECDSA',      // xsaSha512EdDSA
    'ML-DSA-44',                      // xsaMlDsa44
    'ML-DSA-65',                      // xsaMlDsa65
    'ML-DSA-87');                     // xsaMlDsa87

  /// internal lookup table from X.509 Public Key Algorithm as text
  XKA_TXT: array[TXPublicKeyAlgorithm] of RawUtf8 = (
    '',                    // xkaNone
    'RSA encryption',      // xkaRsa
    'RSA-PSS encryption',  // xkaRsaPss
    'prime256v1 ECDSA',    // xkaEcc256
    'secp384r1 ECDSA',     // xkaEcc384
    'secp521r1 ECDSA',     // xkaEcc512
    'Ed25519 ECDSA',       // xkaEdDSA
    'ML-DSA-44',           // xkaMlDsa44
    'ML-DSA-65',           // xkaMlDsa65
    'ML-DSA-87',          // xkaMlDsa87
    'ML-KEM-512',         // xkaMlKem512
    'ML-KEM-768',         // xkaMlKem768
    'ML-KEM-1024');       // xkaMlKem1024

  /// internal lookup table from X.509 Public Key Algorithm to our key algorithm
  XKA_TO_CKA: array[TXPublicKeyAlgorithm] of TCryptKeyAlgo = (
    ckaNone,      // xkaNone
    ckaRsa,       // xkaRsa
    ckaRsaPss,    // xkaRsaPss
    ckaEcc256,    // xkaEcc256
    ckaEcc384,    // xkaEcc384
    ckaEcc512,    // xkaEcc512
    ckaEdDSA,     // xkaEdDSA
    ckaMlDsa44,   // xkaMlDsa44
    ckaMlDsa65,   // xkaMlDsa65
    ckaMlDsa87,   // xkaMlDsa87
    ckaMlKem512,  // xkaMlKem512
    ckaMlKem768,  // xkaMlKem768
    ckaMlKem1024);// xkaMlKem1024

  /// internal lookup table from our key algorithm to X.509 Public Key Algorithm
  // - this unit does not support all key types yet
  CKA_TO_XKA: array[TCryptKeyAlgo] of TXPublicKeyAlgorithm = (
    xkaNone,      // ckaNone
    xkaRsa,       // ckaRsa
    xkaRsaPss,    // ckaRsaPss
    xkaEcc256,    // ckaEcc256
    xkaEcc384,    // ckaEcc384
    xkaEcc512,    // ckaEcc512
    xkaNone,      // ckaEcc256k
    xkaEdDSA,     // ckaEdDSA
    xkaMlDsa44,   // ckaMlDsa44
    xkaMlDsa65,   // ckaMlDsa65
    xkaMlDsa87,   // ckaMlDsa87
    xkaMlKem512,  // ckaMlKem512
    xkaMlKem768,  // ckaMlKem768
    xkaMlKem1024);// ckaMlKem1024

  /// internal lookup table from X.509 Public Key Algorithm to our key algorithm
  // - this unit does not support all key types yet
  // - default to 256-bit hash for RSA and RSA-PSS
  // - KEM keys have no TCryptAsymAlgo: intentionally exclude them from this table
  XKA_TO_CAA: array[xkaNone .. xkaMlDsa87] of TCryptAsymAlgo = (
    caaES256,  // xkaNone
    caaRS256,  // xkaRsa
    caaPS256,  // xkaRsaPss
    caaES256,  // xkaEcc256
    caaES384,  // xkaEcc384
    caaES512,  // xkaEcc512
    caaEdDSA,    // xkaEdDSA
    caaMlDsa44,  // xkaMlDsa44
    caaMlDsa65,  // xkaMlDsa65
    caaMlDsa87); // xkaMlDsa87

  /// the OID of all known TX509Name attributes, as defined in RFC 5280 A.1
  XA_OID: array[TXAttr] of PUtf8Char = (
    '',                           // xaNone
    '0.9.2342.19200300.100.1.25', // xaDC  domainComponent
    '0.9.2342.19200300.100.1.1',  // xaUID userID
    '2.5.4.3',                    // xaCN  commonName
    '2.5.4.5',                    // xaSER serialNumber
    '2.5.4.6',                    // xaC   countryName
    '2.5.4.7',                    // xaL   localityName
    '2.5.4.8',                    // xaST  stateOrProvinceName
    '2.5.4.9',                    // xaSA  streetAddress
    '2.5.4.10',                   // xaO   organizationName
    '2.5.4.11',                   // xaOU  organizationalUnitName
    '2.5.4.12',                   // xaT   title
    '2.5.4.20',                   // xaTN  telephoneNumber
    '2.5.4.41',                   // xaN   name
    '2.5.4.4',                    // xaSN  surname
    '2.5.4.42',                   // xaGN  givenName
    '2.5.4.43',                   // xaI   initials
    '2.5.4.44',                   // xaGQ  generationQualifier
    '2.5.4.46',                   // xaQ   distinguishedNameQualifier
    '2.5.4.65',                   // xaP   pseudonym
    '1.2.840.113549.1.9.1');      // xaE   emailAddress

  /// the OID of all known X.509 v3 Certificate extensions, as in RFC 5280 4.2.1
  // - with some additional common values
  XE_OID: array[TXExtension] of PUtf8Char = (
    '',                          // xeNone
    '2.5.29.9',                  // xeSubjectDirAttributes
    '2.5.29.14',                 // xeSubjectKeyIdentifier
    '2.5.29.15',                 // xeKeyUsage
    '2.5.29.17',                 // xeSubjectAlternativeName
    '2.5.29.18',                 // xeIssuerAlternativeName
    '2.5.29.19',                 // xeBasicConstraints
    '2.5.29.30',                 // xeNameConstraints
    ASN1_OID_CDP,                 // xeCrlDistributionPoints
    '2.5.29.32',                 // xeCertificatePolicies
    '2.5.29.33',                 // xePolicyMappings
    '2.5.29.35',                 // xeAuthorityKeyIdentifier
    '2.5.29.36',                 // xePolicyConstraints
    '2.5.29.37',                 // xeExtendedKeyUsage
    ASN1_OID_AIA,                // xeAuthorityInformationAccess
    '1.3.6.1.4.1.11129.2.4.2',   // xeGoogleSignedCertificateTimestamp
    '2.16.840.1.113730.1.13');   // xeNetscapeComment

  /// the OID of all known X.509 Certificate Extended Key Usage
  XKU_OID: array[TXExtendedKeyUsage] of PUtf8Char = (
    '',                        // xkuNone
    '1.3.6.1.5.5.7.3.1',       // xkuServerAuth
    '1.3.6.1.5.5.7.3.2',       // xkuClientAuth
    '1.3.6.1.5.5.7.3.3',       // xkuCodeSigning
    '1.3.6.1.5.5.7.3.4',       // xkuEmailProtection
    '1.3.6.1.5.5.7.3.8',       // xkuTimeStamping
    '1.3.6.1.5.5.7.3.9',       // xkuOcspSigning
    '1.3.6.1.4.1.311.76.8.1'); // xkuMsPublisher

  /// the OID of all known X.509 Signature Algorithms
  // - RSA-PSS store CKA_OID[ckaRsaPss] with the THashAlgo as parameters
  ASN1_OID_SIGNATURE: array[TXSignatureAlgorithm] of RawUtf8 = (
     '',
     '1.2.840.113549.1.1.11',  // xsaSha256Rsa
     '1.2.840.113549.1.1.12',  // xsaSha384Rsa
     '1.2.840.113549.1.1.13',  // xsaSha512Rsa
     '2.16.840.1.101.3.4.2.1', // xsaSha256RsaPss = ASN1_OID_HASH[hfSHA256]
     '2.16.840.1.101.3.4.2.2', // xsaSha384RsaPss = ASN1_OID_HASH[hfSHA384]
     '2.16.840.1.101.3.4.2.3', // xsaSha512RsaPss = ASN1_OID_HASH[hfSHA256]
     '1.2.840.10045.4.3.2',    // xsaSha256Ecc256 = sha256ECDSA
     '1.2.840.10045.4.3.3',    // xsaSha384Ecc384 = sha384ECDSA
     '1.2.840.10045.4.3.4',    // xsaSha512Ecc512 = sha512ECDSA
     '1.3.101.112',            // xsaSha512EdDSA = CKA_OID[ckaEdDSA]
     '2.16.840.1.101.3.4.3.17', // xsaMlDsa44 = CKA_OID[ckaMlDsa44]
     '2.16.840.1.101.3.4.3.18', // xsaMlDsa65 = CKA_OID[ckaMlDsa65]
     '2.16.840.1.101.3.4.3.19'); // xsaMlDsa87 = CKA_OID[ckaMlDsa87]

  ASN1_OID_PKCS1_MGF               = '1.2.840.113549.1.1.8';
  ASN1_OID_PKCS9_EXTREQ            = '1.2.840.113549.1.9.14';
  ASN1_OID_STATEMENT_OF_POSSESSION = '1.3.6.1.4.1.22112.2.1'; // RFC 9883

  ASN1_OID_X509_CRL_REASON  = '2.5.29.21';
  ASN1_OID_X509_CRL_INVDATE = '2.5.29.24';
  ASN1_OID_X509_CRL_ISSUER  = '2.5.29.29';

function XsaToSeq(xsa: TXSignatureAlgorithm): TAsnObject;
function OidToXsa(const oid: RawUtf8; out xsa: TXSignatureAlgorithm): boolean;
function OidToXka(const oid, oid2: RawUtf8; out xka: TXPublicKeyAlgorithm): boolean;
function OidToXa(bin: pointer; len: PtrInt): TXAttr;
function OidToXe(bin: pointer; len: PtrInt): TXExtension;
function OidToXku(bin: pointer; len: PtrInt): TXExtendedKeyUsage;
function XkuToOids(usages: TXExtendedKeyUsages): RawByteString;

/// append one X.509 v3 Certificate extension raw value per known TXExtension
procedure AddExt(var result: TAsnObject; xe: TXExtension;
  const value: RawByteString; critical: boolean = false); overload;

/// append one X.509 extension raw value per raw OID
procedure AddExt(var result: TAsnObject; const oid, value: RawByteString;
  critical: boolean = false); overload;

/// append one X.509 v3 Certificate extension CSV value per known TXExtension
procedure AddExtCsv(var result: TAsnObject; xe: TXExtension;
  const csv: RawUtf8; critical: boolean = false; checkip: boolean = false); overload;

/// append one X.509 extension CSV value per raw OID
procedure AddExtCsv(var result: TAsnObject; const oid: RawByteString;
  csv: PUtf8Char; critical: boolean = false; checkip: boolean = false); overload;

/// append one X.509 v3 Certificate extension array values per known TXExtension
procedure AddExtArray(var result: TAsnObject; xe: TXExtension;
  const values: array of RawUtf8; critical: boolean = false);

/// append X.509 v3 Certificate extensions from all Exts[] entries
procedure AddExts(var result: TAsnObject; const exts: TCryptCustomExts);


{ **************** X.509 Certificates and Certificate Signing Request (CSR) }

type
  /// X.509 Certificate fields, as defined in RFC 5280 #4.1.2 and in TX509.Signed
  // - contains information associated with the subject of the certificate
  // and the CA that issued it
  {$ifdef USERECORDWITHMETHODS}
  TXTbsCertificate = record
  {$else}
  TXTbsCertificate = object
  {$endif USERECORDWITHMETHODS}
  private
    fSafe: TLightLock;
    fCachedDer: RawByteString; // for ToDer
    fRawSubjectKeyIdentifier, fRawAuthorityKeyIdentifier: RawByteString;
    procedure ComputeCachedDer;
    function DerWithExtensions(const ext: TAsnObject): TAsnObject;
    procedure ComputeCertUsages;
    procedure AddNextExtensions(pos: integer; const der: TAsnObject);
    function ComputeExtensions: TAsnObject;
    procedure Generate(ExpireDays, ValidDays: integer);
  public
    /// describes the version of the encoded X.509 Certificate
    // - equals usually 3, once extensions are used
    Version: integer;
    /// raw binary of a positive integer assigned by the CA to each certificate
    // - maps PBigInt.Save binary serialization
    // - use SerialNumberHex/SerialNumberText functions for human readable text
    SerialNumber: RawByteString;
    /// hexadecimal text of the integer assigned by the CA to each certificate
    // - e.g. '03:cc:83:aa:af:f9:c1:e2:1c:fa:fa:80:af:e6:67:6e:27:4c'
    SerialNumberHex: RawUtf8;
    /// the cryptographic algorithm used by the CA over the TX509.Signed field
    // - match TX509.SignatureAlgorithm field
    Signature: TXSignatureAlgorithm;
    /// decoded AlgorithmIdentifier structure of the stored public key
    SubjectPublicKeyAlgorithm: TXPublicKeyAlgorithm;
    /// date on which the certificate validity period begins
    NotBefore: TDateTime;
    /// date on which the certificate validity period ends
    // - may equal 0 if '99991231235959Z' was stored as "unspecified end date"
    // (see RFC 5280 #4.1.2.5)
    NotAfter: TDateTime;
    /// identifies the entity associated with the public key stored in the
    // subject public key field of this certificate
    Subject: TXName;
    /// identifies the entity that has signed and issued the certificate
    Issuer: TXName;
    /// decoded number of bits of the stored public key
    // - typically 2048 for RSA, or 256 for ECC
    SubjectPublicKeyBits: integer;
    /// public key raw binary
    SubjectPublicKey: RawByteString;
    /// decoded extensions as defined for X.509 v3 certificates
    // - will contain the ready-to-use UTF-8 text of the value
    // - some types are not yet decoded, so you may need to use ExtensionRaw[]
    Extension: TXExtensions;
    /// if a decoded extension was marked as Critical
    ExtensionCritical: array[TXExtension] of boolean;
    /// raw ASN1_OCTSTR of decoded Extension[] after FromDer()
    ExtensionRaw: array[TXExtension] of RawByteString;
    /// unsupported extensions as defined for X.509 v3 certificates
    ExtensionOther: TCryptCustomExts;
    /// declared X.509 v3 certificate Key Usages from extensions
    KeyUsages: TXKeyUsages;
    /// declared X.509 v3 certificate Extended Key Usages from extensions
    ExtendedKeyUsages: TXExtendedKeyUsages;
    /// declared X.509 v3 certificate Usages in mormot.crypt.secure form
    // - aggregate KeyUsages and ExtendedKeyUsages X.509 fields with
    // cuCA from Extension[xeBasicConstraints]
    CertUsages: TCryptCertUsages;
    /// 32-bit limit that followed cA=TRUE in Extension[xeBasicConstraints]
    // - equals -1 if none was specified
    PathLenConstraint: integer;
    /// CA Issuer URIs from declared X.509 v3 Authority Information Access extension
    // - only http:// https:// ldap:// ldaps:// URIs are decoded here
    CaIssuers: TRawUtf8DynArray;
    /// CA OCSP URIs from declared X.509 v3 Authority Information Access extension
    // - only http:// https:// URIs are decoded here
    Ocsp: TRawUtf8DynArray;
    /// X.509 v3 CRL Distribution Points from Extension[xeCrlDistributionPoints]
    // - only http:// https:// URIs are decoded here
    CrlDistPoint: TRawUtf8DynArray;
    /// decimal text of a positive integer assigned by the CA to each certificate
    // - e.g. '330929475774275458452528262248458246563660'
    function SerialNumberText: RawUtf8;
    /// convert Extension[x] from CSV to an array of RawUtf8
    function ExtensionArray(x: TXExtension): TRawUtf8DynArray;
    /// check a date/time coherency with NotBefore/NotAfter
    // - a grace period of CERT_DEPRECATION_THRESHOLD (half a day) is applied
    function IsValidDate(timeutc: TDateTime = 0): boolean;
    /// ensure AKI (if set) matches auth.SKI
    function CompareAuthority(const aki: RawByteString): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// init all non-zero fields
    procedure Init;
    /// reset all internal context
    procedure Clear;
    /// serialize those fields into ASN.1 DER binary
    function ToDer: TAsnObject;
    /// unserialize those fields from ASN.1 DER binary
    // - following RFC 5280 #4.1.2 encoding
    function FromDer(const der: TCertDer): boolean;
    /// to be called once any field has been changed to refresh ToDer cache
    // - following RFC 5280 #4.1.2 encoding
    procedure AfterModified;
  end;

  /// pointer to a X.509 Certificate fields, as stored in TX509.Signed
  PXTbsCertificate = ^TXTbsCertificate;

  /// a X.509 signed Certificate, as defined in RFC 5280
  TX509 = class(TObjectLightLock)
  public
    /// actual to-be-signed Certificate content
    Signed: TXTbsCertificate;
  protected
    fSignatureValue: RawByteString;
    fSignatureAlgorithm: TXSignatureAlgorithm;
    fPublicKey: ICryptPublicKey;
    fCachedDer: RawByteString;
    fCachedHash: array[THashAlgo] of RawUtf8;
    fCachedPeerInfo: RawUtf8;
    fCachedExtensions: TCryptCustomExts;
    fLastVerifyAuthPublicKey: RawByteString;
    fIsSelfSigned: boolean;
    fIsRevokedTag: integer; // <0 as reason if revoked, or = TCryptStoreX509 tag
    procedure AfterLoaded;
    procedure ComputeCachedDer;
    procedure ComputeCachedPeerInfo;
    procedure ComputeCachedHash(algo: THashAlgo);
    procedure ComputeCachedExtensions;
    function GetIssuerDN: RawUtf8;
      {$ifdef HASINLINE} inline; {$endif}
    function GetSubjectDN: RawUtf8;
      {$ifdef HASINLINE} inline; {$endif}
    function GetSubjectPublicKeyAlgorithm: RawUtf8;
    function VerifyData(Algorithm: TCryptAsymAlgo; Sig, Data: pointer;
      SigLen, DataLen: integer; IgnoreError: TCryptCertValidities;
      TimeUtc: TDateTime): TCryptCertValidity;
  public
    /// setup this instance
    constructor Create; override;
    /// reset all internal context
    procedure Clear;
    /// verify the digital signature of this Certificate using a X.509 Authority
    // - some errors can be ignored, e.g. cvWrongUsage or cvDeprecatedAuthority
    // - certificate expiration date can be specified instead of current time
    // - use a cache so the next calls with the same Authority will be immediate
    // - this method is thread-safe
    function Verify(Authority: TX509 = nil; IgnoreError: TCryptCertValidities = [];
      TimeUtc: TDateTime = 0): TCryptCertValidity; overload;
    /// verify the digital signature of a memory buffer using the SubjectPublicKey
    // of this Certificate
    // - some errors can be ignored, e.g. cvWrongUsage or cvDeprecatedAuthority
    // - certificate expiration date can be specified instead of current time
    // - this method is thread-safe
    function Verify(Sig, Data: pointer; SigLen, DataLen: integer;
      IgnoreError: TCryptCertValidities = [];
      TimeUtc: TDateTime = 0): TCryptCertValidity; overload;
    /// to be called once any field has been changed to refresh the Binary cache
    procedure AfterModified;
    /// serialize those fields into ASN.1 DER binary
    // - following RFC 5280 #4.1.1 encoding
    // - value is cached internally after LoadFromDer() or re-computation
    function SaveToDer: TCertDer;
    /// serialize those fields into ASN.1 PEM text
    function SaveToPem: TCertPem;
    /// unserialize those fields from ASN.1 DER binary
    // - following RFC 5280 #4.1.1 encoding
    function LoadFromDer(const der: TCertDer): boolean;
    /// unserialize those fields from a PEM content
    // - will fallback and try as ASN.1 DER binary if content is not PEM
    function LoadFromPem(const pem: TCertPem): boolean;
    /// fill those fields from a Certificate Signing Request PEM or DER content
    function LoadFromCsr(const Csr: RawByteString): boolean;
    /// verify an RFC 9883 PKCS#10 request for an ML-KEM public key
    // - Trust must be the CA's configured X.509 store, never built from the CSR
    // - Signer is the independently resolved signature certificate, or nil to
    // use the embedded one; an omitted embedded certificate requires Signer
    // - the Trust engine must enforce full path validation (no depth limit shortcut)
    // - requires a valid certification path, signature, signing key usage,
    // identical DER subject and, if requested, identical DER subjectAltName
    // - this is a statement of possession, NOT a proof of the KEM private key
    // - call only if the CA's certificate policy allows RFC 9883 enrollment
    function LoadFromKemCsr(const Csr: RawByteString; const Signer: ICryptCert;
      const Trust: ICryptStore): boolean;
    /// the lowercase hexa hash of the normalized Binary of this Certificate
    // - default hfSha1 value is cached internally so is efficient for lookup
    function FingerPrint(algo: THashAlgo = hfSha1): RawUtf8;
    /// check if a FingerPrint() hexa hash match a supplied value
    // - will inline the hash computation to avoid temporary string allocation
    // and use case-insensitive hexadecimal hash comparison
    function FingerPrintCompare(const Value: RawUtf8;
      Algo: THashAlgo = hfSha1): integer; overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// check if a FingerPrint() hexa hash match the hash of another certificate
    // - will inline the hash computation to avoid temporary string allocation
    function FingerPrintCompare(Another: TX509;
      Algo: THashAlgo = hfSha1): integer; overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// check if this certificate has been issued by the specified certificate
    // - i.e. Authority SubjectDN + SKI match this certificate IssuerDN + AKI
    // - check the names but won't verify the actual digital signature
    function IsAuthorizedBy(Authority: TX509): boolean;
    /// compare two certificates
    function Compare(Another: TX509; Method: TCryptCertComparer = ccmBinary): integer;
    /// return the associated Public Key instance
    // - initialize it from stored Signed.SubjectPublicKey, if needed
    // - may be a faster TCryptPublicKeyOpenSsl, if available
    // - returns nil if the key is missing, invalid or not supported
    function PublicKey: ICryptPublicKey;
    /// compute the number of security bits of the digital signature
    // - e.g. 112 for RSA-2048, 128 for ECC-256
    function SignatureSecurityBits: integer;
    /// an array of (DNS) Subject names covered by this Certificate
    // - convert the Extension[xeSubjectAlternativeName] CSV as a RawUtf8 array
    function SubjectAlternativeNames: TRawUtf8DynArray;
    /// an array of (DNS) Subject names covered by the Issuer of this Certificate
    // - convert the Extension[xeIssuerAlternativeName] CSV as a RawUtf8 array
    function IssuerAlternativeNames: TRawUtf8DynArray;
    /// return some multi-line text of the main information of this Certificate
    // - in a layout similar to X509_print() OpenSSL usual formatting
    // - is cached internally for efficiency
    function PeerInfo: RawUtf8;
    /// convenient wrapper to HasCertUsage(usage, Signed.CertUsages)
    function HasUsage(const usage: TCryptCertUsage): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// return the main information of this Certificate into
    procedure ToParsedInfo(out Info: TX509Parsed);
    /// returns the raw X.509 extensions as binary OID and Value pairs
    function GetExtensions: TCryptCustomExts;
    /// compute the raw certificate digest from a DER certificate or PEM chain
    // - for PEM input, selects the first CERTIFICATE block (the leaf certificate)
    // - will assume SHA-512 for Ed25519 signature, as defined by RFC 8032
    class function HashForChannelBinding(const Cert: RawByteString): RawByteString;
    /// true if the Certificate Issuer is also its Subject
    property IsSelfSigned: boolean
      read fIsSelfSigned;
    /// main properties of the entity associated with the public key stored
    // in this certificate
    // - e.g. for an Internet certificate, Subject[xaCN] is 'synopse.info'
    // - see SubjectDN to retrieve the full Distinguished Name of the Subject
    property Subject: TXAttrNames
      read Signed.Subject.Name;
    /// main properties of the entity that has signed and issued the certificate
    // - e.g. for an Internet certificate, Issuer[xaO] may be 'Let''s Encrypt'
    // - see IssuerDN to retrieve the full Distinguished Name of the Issuer
    property Issuer: TXAttrNames
      read Signed.Issuer.Name;
    /// main extensions as defined for X.509 v3 certificates
    // - will contain the ready-to-use UTF-8 CSV text of each value
    // - Extension[xeSubjectKeyIdentifier] and Extension[xeAuthorityKeyIdentifier]
    // are also useful to validate a full PKI certification paths and trust
    // (as used by function IsAuthorizedBy() method)
    // - see also the SubjectAlternativeName property
    property Extension: TXExtensions
      read Signed.Extension;
    /// raw binary digital signature computed upon Signed.ToDer
    property SignatureValue: RawByteString
      read fSignatureValue;
  published
    /// hexadecimal of a positive integer assigned by the CA to each certificate
    // - e.g. '03:cc:83:aa:af:f9:c1:e2:1c:fa:fa:80:af:e6:67:6e:27:4c'
    property SerialNumber: RawUtf8
      read Signed.SerialNumberHex;
    /// issuer entity of this Certificate as Distinguished Name text
    // - e.g. 'CN=R3, C=US, O=Let''s Encrypt'
    // - see Issuer[] property to retrieve one specific field of the DN
    property IssuerDN: RawUtf8
      read GetIssuerDN;
    /// date on which the certificate validity period begins
    property NotBefore: TDateTime
      read Signed.NotBefore;
    /// date on which the certificate validity period ends
    // - may equal 0 for an "unspecified end date" as per RFC 5280
    property NotAfter: TDateTime
      read Signed.NotAfter;
    /// declared X.509 v3 certificate Usages in mormot.crypt.secure form
    // - aggregate KeyUsages and ExtendedKeyUsages X.509 fields
    // - e.g. for an Internet certificate, is typically
    // ! [cuDigitalSignature, cuKeyEncipherment, cuTlsServer, cuTlsClient]
    property Usages: TCryptCertUsages
      read Signed.CertUsages;
    /// subject entity of this Certificate as Distinguished Name text
    // - e.g. 'CN=synopse.info'
    // - see Subject[] property to retrieve one specific field of the DN
    property SubjectDN: RawUtf8
      read GetSubjectDN;
    /// Subject names covered by this Certificate, as CSV
    // - e.g. for an Internet certificate is 'synopse.info,www.synopse.info'
    property SubjectAlternativeName: RawUtf8
      read Signed.Extension[xeSubjectAlternativeName];
    /// the cryptographic algorithm used by the stored public key
    property SubjectPublicKeyAlgorithm: RawUtf8
      read GetSubjectPublicKeyAlgorithm;
    /// the cryptographic algorithm used by the CA over the Signed field
    // - match Signed.Signature internal field
    property SignatureAlgorithm: TXSignatureAlgorithm
      read fSignatureAlgorithm;
  end;


{ **************** X.509 Certificate Revocation List (CRL) }

type
  /// known X.509 CRL v2 extensions
  // - standard extensions as defined in RFC 5280 5.2
  // - currently only the mandatory xceAuthorityKeyIdentifier,
  // xceIssuerAlternativeName and xceCrlNumber are handled from and to DER/PEM
  TXCrlExtension = (
    xceNone,
    xceAuthorityKeyIdentifier,
    xceIssuerAlternativeName,
    xceCrlNumber,
    xceDeltaCrlIndicator,
    xceIssuingDistributionPoints,
    xceDeltaCrlDistributionPoints,
    xceAuthorityInformationAccess);

  /// decoded extensions as defined for X.509 v2 CRL
  // - as used in TXTbsCertList.Extension[] and TX509Crt.Extension
  TXCrlExtensions = array[TXCrlExtension] of RawUtf8;

  /// store one revoked certificate as defined in RFC 5280 5.1.2.6 and 5.3
  // and used in TXTbsCertList.Revoked[]
  {$ifdef USERECORDWITHMETHODS}
  TXCrlRevokedCert = record
  {$else}
  TXCrlRevokedCert = object
  {$endif USERECORDWITHMETHODS}
  public
    /// revoked certificates are listed by their raw binary Serial Number
    SerialNumber: RawByteString;
    /// date on which the revocation occurred
    RevocationDate: TDateTime;
    /// non-critical CRL entry extension that identifies the reason for
    // the certificate revocation
    ReasonCode: TCryptCertRevocationReason;
    /// non-critical CRL entry extension that provides the date on which it is
    // known or suspected that the private key was compromised or that the
    // certificate otherwise became invalid
    InvalidityDate: TDateTime;
    /// optional distinguished name (DN) from the issuer field of the
    // certificate that corresponds to this CRL entry
    // - present only if the certificate issuer was not the CRL issuer
    // - should be marked as critital
    CertificateIssuerDN: RawUtf8;
    /// serialize those fields into ASN.1 DER binary
    function ToDer: TAsnObject;
    /// unserialize those fields from ASN.1 DER binary
    // - following RFC 5280 encoding
    function FromDer(const der: TCertDer): boolean;
  end;

  // a pointer to one revoked certificate as stored in TXTbsCertList.Revoked[]
  PXCrlRevokedCert = ^TXCrlRevokedCert;

  /// the revoked certificates as stored in TXTbsCertList.Revoked[]
  TXCrlRevokedCerts = array of TXCrlRevokedCert;

  /// the X.509 CRL fields, as defined in RFC 5280 and in TX509Crl.Signed
  // - contains information associated with the subject of the certificate
  // and the CA that issued it
  {$ifdef USERECORDWITHMETHODS}
  TXTbsCertList = record
  {$else}
  TXTbsCertList = object
  {$endif USERECORDWITHMETHODS}
  private
    fCachedDer: RawByteString;
  public
    /// describes the version of the encoded X.509 CRL
    // - equals usually 2, once extensions are used
    Version: integer;
    /// the cryptographic algorithm used by the CA over the TX509Crl.Signed field
    // - match TX509Crl.SignatureAlgorithm field
    Signature: TXSignatureAlgorithm;
    /// date on which the CRL validity period begins
    ThisUpdate: TDateTime;
    /// date on which the CRL validity period ends
    // - may equal 0 if the "nextUpdate" Time optional field was not present
    NextUpdate: TDateTime;
    /// identifies the entity that has signed and issued this CRL
    Issuer: TXName;
    /// list of revoked certificates
    Revoked: TXCrlRevokedCerts;
    /// decoded known X.509 CRL v2 extensions as defined in RFC 5280 5.2
    // - will contain the ready-to-use UTF-8 text of the value
    // - only xceAuthorityKeyIdentifier, xceIssuerAlternativeName and xceCrlNumber
    // are decoded yet, so you may need to use ExtensionRaw[] for other values
    Extension: TXCrlExtensions;
    /// raw ASN1_OCTSTR of decoded Extension[] after FromDer()
    ExtensionRaw: array[TXCrlExtension] of RawByteString;
    /// raw binary Extension[xceAuthorityKeyIdentifier] value after FromDer()
    RawAuthorityKeyIdentifier: RawByteString;
    /// reset all internal context
    procedure Clear;
    /// return the entry in Revoked[] from the supplied binary Serial Number
    // - returns nil if the serial is not found in the internal list
    function FindRevoked(const RawSerialNumber: RawByteString): PXCrlRevokedCert;
    /// serialize those fields into ASN.1 DER binary
    function ToDer: TAsnObject;
    /// unserialize those fields from ASN.1 DER binary
    // - following RFC 5280 #5.1.2 encoding
    function FromDer(const der: TCertDer): boolean;
  end;

  /// a X.509 signed Certificate Revocation List (CRL), as defined in RFC 5280
  TX509Crl = class(TSynPersistent)
  protected
    fCachedDer: RawByteString;
    fSignatureValue: RawByteString;
    fSignatureAlgorithm: TXSignatureAlgorithm;
    fCrlNumber: QWord;
    function GetIssuerDN: RawUtf8;
      {$ifdef HASINLINE} inline; {$endif}
    function GetCrlNumber: QWord;
      {$ifdef HASINLINE} inline; {$endif}
    procedure SetCrlNumber(Value: QWord);
  public
    /// actual to-be-signed revoked Certificate List content for this AKI
    Signed: TXTbsCertList;
    /// raw binary digital signature computed upon Signed.ToDer
    property SignatureValue: RawByteString
      read fSignatureValue;
  public
    /// reset all internal context
    procedure Clear;
    /// append a revoked certificate to the internal list
    // - will initialize the internal fields, if possible
    // - caller should eventually call Sign() with the corresponding CA
    function AddRevocation(const Serial: RawUtf8;
      Reason: TCryptCertRevocationReason; ValidDays: integer = 0;
      Date: TDateTime = 0; CertIssuerDN: RawUtf8 = ''): boolean;
    /// serialize those fields into ASN.1 DER binary
    // - following RFC 5280 #5.1.1 encoding
    // - value is not cached internally
    function SaveToDer: TCertDer;
    /// serialize those fields into ASN.1 PEM text
    function SaveToPem: TCertPem;
    /// unserialize those fields from ASN.1 DER binary
    // - following RFC 5280 #5.1.1 encoding
    function LoadFromDer(const der: TCertDer): boolean;
    /// unserialize those fields from ASN.1 DER binary
    // - following RFC 5280 #5.1.1 encoding
    function LoadFromPem(const pem: TCertPem): boolean;
    /// to be called once any field has been changed to refresh internal caches
    procedure AfterModified;
    /// quickly check if a date is compatible with ThisUpdate/NextUpdate values
    function IsValidDate(TimeUtc: TDateTime): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// check if an hexadecimal Serial Number is part of Signed.Revoked[]
    // - returns crrNotRevoked if this Serial Number was not found, or
    // the notified revocation reason
    function IsRevoked(const SerialNumber: RawUtf8): TCryptCertRevocationReason;
    /// return Signed.Revoked[].SerialNumber values as hexadecimal
    function Revoked: TRawUtf8DynArray;
    /// verify the digital signature of this CRL using a X.509 Authority
    // - the supplied authority should have the cuCrlSign usage
    // - some errors can be ignored, e.g. cvWrongUsage or cvDeprecatedAuthority
    // - detection / revocation date can be specified instead of the current time
    // - this method is thread-safe
    function Verify(Authority: TX509 = nil; IgnoreError: TCryptCertValidities = [];
      TimeUtc: TDateTime = 0): TCryptCertValidity;
    /// let a X.509 authority verify the digital signature of this CRL
    // - accept TCryptCertX509 or TCryptCertOpenSsl kind of authorities
    // - the supplied authority should have the cuCrlSign usage
    // - will use internally a TCryptCertX509 instance for the computation
    function VerifyCryptCert(const Authority: ICryptCert;
      IgnoreError: TCryptCertValidities = []; TimeUtc: TDateTime = 0): TCryptCertValidity;
    /// let a X.509 authority compute the digital signature of this CRL
    // - accept TCryptCertX509 or TCryptCertOpenSsl kind of authorities
    // - the supplied authority should have the cuCrlSign usage
    // - will use internally a TCryptCertX509 instance for the computation
    procedure SignCryptCert(const Authority: ICryptCert;
      AuthorityCrlNumber: QWord);
    /// main properties of the entity that has signed and issued the CRL
    // - e.g. for an Internet certificate, Issuer[xaO] may be 'Cloudflare'
    property Issuer: TXAttrNames
      read Signed.Issuer.Name;
  published
    /// the cryptographic algorithm used by the CA over the Signed field
    // - match Signed.Signature internal field
    property SignatureAlgorithm: TXSignatureAlgorithm
      read fSignatureAlgorithm;
    /// issuer entity of this Certificate as Distinguished Name text
    // - e.g. 'CN=Cloudflare Inc ECC CA-3, C=US, O=Cloudflare, O=Inc.'
    // - see Issuer[] property to retrieve one specific field of the DN
    property IssuerDN: RawUtf8
      read GetIssuerDN;
    /// date on which the CRL validity period begins
    property ThisUpdate: TDateTime
      read Signed.ThisUpdate;
    /// date on which the CRL validity period ends
    // - may equal 0 if the "nextUpdate" Time optional field was not present
    property NextUpdate: TDateTime
      read Signed.NextUpdate;
    /// the KeyID of the public key corresponding to the private key used to
    // sign this CRL
    // - this value may be more precise than IssuerDN
    property AuthorityKeyIdentifier: RawUtf8
      read Signed.Extension[xceAuthorityKeyIdentifier];
    /// monotonically increasing sequence number for a given CRL scope and
    // CRL issuer as defined in RFC 5280 5.2.3
    // - any number > 63-bit should use Signed.ExtensionRaw[xceCrlNumber]
    property CrlNumber: QWord
      read GetCrlNumber write SetCrlNumber;
  end;

  /// a dynamic array of TX509Crl instances
  TX509CrlObjArray = array of TX509Crl;

  /// store several TX509Crl instances
  TX509CrlList = class(TObjectRWLightLock)
  protected
    fList: TX509CrlObjArray; // sorted by AKID for O(log(n)) search
    fCount: integer; // not PtrInt
    fDA: TDynArray;
    function GetRevoked: integer;
  public
    /// initialize this instance
    constructor Create; override;
    /// finalize this list
    destructor Destroy; override;
    /// include a X.509 CRL instance to the internal list
    // - from now on, it will be owned by this TX509CrlList class
    // - will replace any existing CRL with its AKID, if older
    procedure Add(Crl: TX509Crl);
    /// include a X.509 CRL from its DER binary representation to the list
    function AddFromDer(const Der: TCertDer): boolean;
    /// append a revoked certificate to the corresponding CRL in the list
    // - will add a new TX509Crl item, if needed
    // - caller should eventually call Sign() with the corresponding CA
    function AddRevocation(const AuthorityKeyIdentifier, Serial: RawUtf8;
      Reason: TCryptCertRevocationReason; ValidDays: integer = 0;
      Date: TDateTime = 0; CertIssuerDN: RawUtf8 = ''): boolean;
    /// search the most recent X.509 CRL of a given authority from its own AKID
    function FindByKeyIssuer(const AuthorityKeyIdentifier: RawUtf8): TX509Crl;
    /// search the most recent X.509 CRL of a given authority from its own AKID
    function FindByKeyIssuerRaw(const AuthorityKeyIdentifier: RawByteString): TX509Crl;
    /// search the most recent X.509 CRL of a given authority from a DNS name
    // - the DNS name value search is case-insensitive
    function FindByAlternativeName(const DnsName: RawUtf8;
      TimeUtc: TDateTime = 0): TX509CrlObjArray;
    /// quickly check if a given certificate was part of one known CRL
    // - returns crrNotRevoked is the serial is not known as part of the CRL
    // - returns the reason why this certificate has been revoked otherwise
    function IsRevoked(const AuthorityKeyIdentifier,
      SerialNumber: RawUtf8): TCryptCertRevocationReason;
    /// quickly check if a given certificate was part of one known CRL
    // - internal method directly working on binary buffers
    function IsRevokedRaw(const akid, sn: RawByteString): TCryptCertRevocationReason;
    /// return a copy of the internal list items
    // - the list is sorted by AuthorityKeyIdentifier and CrlNumber
    // - caller should NOT free the returned items
    function List: TX509CrlObjArray;
    /// persist all stored CRL in PEM format
    procedure SaveToPem(W: TTextWriter; WithExplanatoryText: boolean = false);
  published
    /// how many CRL are currently in the list
    property Count: integer
      read fCount;
    /// how many certificates are currently revoked
    property Revoked: integer
      read GetRevoked;
  end;


const
  /// the OID of all known X.509 CRL v2 extensions, as in RFC 5280 5.2
  XCE_OID: array[TXCrlExtension] of PUtf8Char = (
    '',             // xceNone
    '2.5.29.35',    // xceAuthorityKeyIdentifier
    '2.5.29.18',    // xceIssuerAlternativeName
    '2.5.29.20',    // xceCrlNumber
    '2.5.29.27',    // xceDeltaCrlIndicator
    '2.5.29.28',    // xceIssuingDistributionPoints
    '2.5.29.46',    // xceDeltaCrlDistributionPoints
    ASN1_OID_AIA);  // xceAuthorityInformationAccess

function OidToXce(const oid: RawByteString): TXCrlExtension;


{ **************** X.509 Private Key Infrastructure (PKI) }

type
  /// 'x509-pki' ICryptStore algorithm using TX509 and TX509Crl for its process
  TCryptStoreAlgoX509 = class(TCryptStoreAlgo)
  public
    function New: ICryptStore; override; // = TCryptStoreX509.Create(self)
    function DefaultCertAlgo: TCryptCertAlgo; override;
  end;

  /// 'x509-pki' ICryptStore using TX509 and TX509Crl as a full featured PKI
  // - will maintain a cache of ICryptCert instances, a list of trusted
  // certificates, a list of signed CRL (received from a CA) and a list
  // of unsigned CRL (manually registered via the Revoke method)
  // - Certification Path Validation follows RFC 5280 section 6 requirements
  // - published here to make it expandable if needed (by inheritance)
  TCryptStoreX509 = class(TCryptStore)
  protected
    fTrust: TCryptCertList;     // certificates
    fCA: TCryptCertList;
    fSignedCrl: TX509CrlList;   // from a CA
    fUnsignedCrl: TX509CrlList; // from manual Revoke()
    fValidDepth: integer;
    fIsRevokedTag: integer; // always >= 0 - to store in TX509.fIsRevokedTag
    function GetRevoked: integer;
    function GetCacheCount: integer;
    function GetCACount: integer;
    function ComputeIsRevoked(cert: TX509): TCryptCertRevocationReason;
  public
    /// initialize a 'x509-pki' ICryptStore
    constructor Create(algo: TCryptAlgo); override;
    /// finalize this ICryptStore instance
    destructor Destroy; override;
    /// check both signed CRL list (for CA) and unsigned CRL list (manual Revoke)
    // - use TX509.fIsRevokedTag instance cache if possible
    function IsRevokedX509(cert: TX509): TCryptCertRevocationReason;
      {$ifdef HASINLINE} inline; {$endif}
    // ICryptStore methods
    procedure Clear; override;
    function Save: RawByteString; override;
    function GetBySerial(const Serial: RawUtf8): ICryptCert; override;
    function GetBySubjectKey(const Key: RawUtf8): ICryptCert; override;
    function FindOne(const Value: RawByteString;
      Method: TCryptCertComparer): ICryptCert; override;
    function IsRevoked(const cert: ICryptCert): TCryptCertRevocationReason; override;
    function Add(const cert: ICryptCert): boolean; override;
    function AddFromBuffer(const Content: RawByteString): TRawUtf8DynArray; override;
    function Revoke(const Cert: ICryptCert; Reason: TCryptCertRevocationReason;
      RevocationDate: TDateTime): boolean; override;
    function IsValid(const cert: ICryptCert;
      date: TDateTime): TCryptCertValidity; override;
    function Verify(const Signature: RawByteString; Data: pointer; Len: integer;
      IgnoreError: TCryptCertValidities; TimeUtc: TDateTime): TCryptCertValidity; override;
    function Count: integer; override;
    function CrlCount: integer; override;
  public
    /// how many levels IsValid() should iterate over the trusted certificates
    // before finding a self-signed "root anchor"
    // - equals 32 by default which is more than enough for most PKI, and don't
    // affect performance because most context is cached during the process
    // - 0 would mean that IsValid() checks for a single issuer in the known
    // Trust[] list, and consider it successful even if the "root anchor" was
    // not reached - but may be unsafe if the "root anchor" has been revoked
    property ValidDepth: integer
      read fValidDepth write fValidDepth;
    /// access to the internal trusted ICryptCert list of this PKI
    // - i.e. all trusted certificates, some being self-signed "root anchors",
    // others being intermediate certificates
    // - you usually should not need to access this list, but call ICryptStore
    // IsValid() and IsRevoked() convenient methods
    property Trust: TCryptCertList
      read fTrust;
    /// access to the internal list of CRL signed by some root CA
    // - never change directly, but in the context of its CA owner
    property SignedCrl: TX509CrlList
      read fSignedCrl;
    /// access to the internal list of unsigned CRL, set by Revoke() calls
    // - will be persisted as PEM with no signature, which is mORMot-specific
    // - never change directly, e.g. don't call UnSignedCrl.AddRevocation()
    property UnsignedCrl: TX509CrlList
      read fUnsignedCrl;
  published
    /// how many trusted certificates are actually stored
    property Trusted: integer
      read Count;
    /// how many certificates are currently revoked
    // - in both SignedCrl and UnsignedCrl lists
    property Revoked: integer
      read GetRevoked;
    /// how many ICryptCert instances are actually cached
    property Cached: integer
      read GetCacheCount;
  end;

  /// maintain a cache of X.509 ICryptCert instances, from their DER/binary
  // - to speed up typical PKI process, no DER parsing would be necessary
  // and ECC/RSA digital signature verifications and certificate revocation
  // state will be cached at TX509 level, in this bounded context
  // - this class is thread-safe and will flush its oldest entries automatically
  TCryptCertCacheX509 = class(TCryptCertCache)
  protected
    // properly overidden to call X509Load() and return a TCryptCertX509
    function InternalLoad(const Cert: RawByteString): ICryptCert; override;
  end;


{ ******** Registration of our X.509 Engine to the TCryptCert/TCryptStore Factories }

/// high-level function to decode X.509 certificate main properties using TX509
// - assigned to mormot.core.secure X509Parse() redirection by this unit
function TX509Parse(const Cert: RawByteString; out Info: TX509Parsed): boolean;

/// compute a new ICryptCert instance from DER or PEM input
// - returns nil if the input is not correct or not supported
// - or returns a TCryptCertX509 instance from function TX509.LoadFromDer()
// - will guess the proper TCryptCertAlgoX509 to use for the ICryptCert from
// its subject public key - or from its issuer if this key is not registered
// - called e.g. by TCryptCertCacheX509 which is the preferred factory
function X509Load(const Cert: RawByteString): ICryptCert;

/// generate an RFC 9883 PKCS#10 PEM request from an existing ML-KEM key
// - Key must already be generated or loaded; it is never exported
// - Signer must have its signing private key and digitalSignature or
// nonRepudiation usage; may be backed by OpenSSL or a hardware provider
// - subject and subjectAltName are copied from Signer, not user supplied
// - supported signature algorithms are the native catalog except RSA-PSS
// - IncludeSigner=false omits the optional certificate, not its issuer/serial
// - returns '' on validation/signature failure; provider exceptions may propagate
function X509CreateKemCsr(const Key: ICryptPrivateKey; const Signer: ICryptCert;
  IncludeSigner: boolean = true): RawUtf8;

/// extract the untrusted RFC 9883 signer locator from a PKCS#10 request
// - IssuerSerial is the DER IssuerAndSerialNumber SEQUENCE; EmbeddedCert is
// empty if the optional certificate was omitted
// - allows the CA to resolve a signer via its enrollment database
// - ALWAYS call LoadFromKemCsr or X509IssueKemCsr to authenticate the request
function X509KemCsrSigner(const Csr: RawByteString;
  out IssuerSerial, EmbeddedCert: RawByteString): boolean;

/// explicitly opt into RFC 9883 ML-KEM enrollment with a trusted signing cert
// - the CA policy must authorize statements of possession before calling this
// - requires the same issuing CA as the signature certificate (no cross-CA
// enrollment policy), its private key, and a configured X.509 Trust store
// - Signer may be nil if included in Csr; its trust is always validated
// - the Trust engine must enforce full certification path validation
// - issues a public-only native ICryptCert with keyEncipherment, no CA usage,
// and the verified requested subjectAltName (other requested extensions are
// not copied: the CA controls its certificate profile)
// - returns nil on validation/signature failure; provider exceptions may propagate
// - never changes the legacy GenerateFromCsr semantics
function X509IssueKemCsr(const Csr: RawByteString; const Signer, Authority: ICryptCert;
  const Trust: ICryptStore; ExpireDays: integer = 365;
  ValidDays: integer = 0): ICryptCert;

/// encrypt id-data into a DER CMS AuthEnvelopedData with one ML-KEM recipient
// - RFC 9629 / RFC 9936, HKDF-SHA256, AES Key Wrap, AES-128/256-GCM
// - Recipient must be an already validated/trusted ML-KEM certificate; this
// helper checks key usage, not trust or dates, and does not authenticate sender
// - returns '' on failure; provider exceptions may propagate
function X509CmsKemEncrypt(Recipient: TX509; const Message: RawByteString;
  KeyBits: integer = 256): RawByteString;

/// decrypt the supported DER CMS AuthEnvelopedData profile with an ML-KEM key
// - Key must be associated with Recipient, e.g. from a hardware key provider
// - accepts issuerAndSerialNumber or subjectKeyIdentifier, optional ukm,
// AES-128/256-GCM with 12-byte nonce and 12..16 byte tag, no attributes
// - KeyBits = 0 accepts either content cipher; otherwise requires exact match
// - returns false and no plaintext on validation/authentication failure;
// provider exceptions may propagate; true also supports empty plaintext
// - Message and Cms must be distinct variables
function X509CmsKemDecrypt(Recipient: TX509; const Key: ICryptPrivateKey;
  const Cms: RawByteString; out Message: RawByteString;
  KeyBits: integer = 0): boolean;

/// could be called once additional CryptPublicKey[] / CryptPrivateKey[]
// factories have been defined
// - is called once in this unit initialization section to register the already
// known algorithms, i.e. ckaRsa, ckaRsaPss and ckaEcc256
// - can be called after RegisterOpenSsl from mormot.crypt.openssl to register
// TCryptCertAlgoX509 with the ckaEcc384, ckaEcc512, ckaEdDSA and ckaMlDsa44/65/87
// algorithms
procedure RegisterX509;

{
  NOTICE:
  - the algorithms of this unit are available as 'x509-es256' and 'x509-rs256'
    to 'x509-ps256', and 'x509-pki'
  - mormot.crypt.secure also exposes CryptCertX509[] and CryptStoreX509 globals
  - if OpenSSL is loaded, the 'x509-*' algorithms will be overriden but you can
    still have access to 'x509-rs256-int' 'x509-ps256-int' and 'x509-es256-int'
  - if OpenSSL is loaded and RegisterX509 is called, all algorithms would be
    available from this unit
  - if OpenSSL is loaded, this unit will use it RSA and ECC-256 key work, so it
    is likely to be faster and more complete than OpenSSL certs
  - they are fully compatible with X.509 certificates, and the 'x509-pki' store
    from TCryptStoreX509 is the only fully compliant with RFC recommendations
}

type
  /// abstract parent class implementing ICryptCert using our TX509 class
  // - will store a certificate as TX509 and an abstract ICryptPrivateKey
  // - is the parent of TCryptCertX509 in this unit, TCryptCertPkcs11 in
  // mormot.crypt.pkcs11.pas and TCryptCertCng in mormot.crypt.win.pas
  TCryptCertX509Abstract = class(TCryptCert)
  protected
    fX509: TX509;
    // may be nil or a TCryptPrivateKeyRsa, TCryptPrivateKeyEcc,
    // TCryptPrivateKeyOpenSsl, TCryptPrivateKeyPkcs11 or TCryptPrivateKeyCng
    fPrivateKey: ICryptPrivateKey;
    // overriden to use a faster search with no temporary memory allocation
    class procedure InternalFind(Cert: PICryptCert; const Value: RawByteString;
      Method: TCryptCertComparer; Count, MaxCount: integer;
      out Chain: ICryptCerts); override;
  public
    destructor Destroy; override;
    procedure Clear; virtual;
    // ICryptCert methods - redirected to the internal TX509 instance
    function GetSerial: RawUtf8; override;
    function GetSubjectName: RawUtf8; override;
    function GetSubject(const Rdn: RawUtf8): RawUtf8; override;
    function GetSubjects: TRawUtf8DynArray; override;
    function GetIssuerName: RawUtf8; override;
    function GetIssuer(const Rdn: RawUtf8): RawUtf8; override;
    function GetIssuers: TRawUtf8DynArray; override;
    function GetSubjectKey: RawUtf8; override;
    function GetAuthorityKey: RawUtf8; override;
    function GetFields(var fields: TCryptCertFields; withexts: boolean): boolean; override;
    function GetExtensions: TCryptCustomExts; override;
    function IsSelfSigned: boolean; override;
    function IsAuthorizedBy(const Authority: ICryptCert): boolean; override;
    function Compare(const Another: ICryptCert; Method: TCryptCertComparer): integer; override;
    function GetNotBefore: TDateTime; override;
    function GetNotAfter: TDateTime; override;
    function IsValidDate(date: TDateTime): boolean; override;
    function GetUsage(PathLen: PInteger): TCryptCertUsages; override;
    function GetPeerInfo: RawUtf8; override;
    function GetSignatureInfo: RawUtf8; override;
    function GetDigest(Algo: THashAlgo): RawUtf8; override;
    function GetPublicKey: RawByteString; override;
    function HasPrivateSecret: boolean; override;
    function GetPrivateKey: RawByteString; override;
    function Handle: pointer; override; // a TX509 instance
    function GetKeyParams(out x, y: RawByteString): boolean; override;
    function Verify(Sign, Data: pointer; SignLen, DataLen: integer;
      IgnoreError: TCryptCertValidities; TimeUtc: TDateTime): TCryptCertValidity; override;
    function Verify(const Authority: ICryptCert; IgnoreError: TCryptCertValidities;
      TimeUtc: TDateTime): TCryptCertValidity; override;
    function Encrypt(const Message: RawByteString;
      const Cipher: RawUtf8): RawByteString; override;
    function Decrypt(const Message: RawByteString;
      const Cipher: RawUtf8): RawByteString; override;
    function SharedSecret(const pub: ICryptCert): RawByteString; override;
    function PrivateKeyHandle: pointer; override; // a ICryptPrivateKey weak ref
    property X509: TX509
      read fX509;
  end;


implementation


{ **************** X.509 Fields Logic}

function XNameAsDN(const Der: TAsnObject): RawUtf8;
var
  x: TXName;
begin
  x.Clear;
  if x.FromAsn(Der) then
    result := x.AsDNText
  else
    FastAssignNew(result);
end;

function ToText(e: TXExtension): PShortString;
begin
  result := GetEnumName(TypeInfo(TXExtension), ord(e));
end;

function ToText(u: TXKeyUsage): PShortString;
begin
  result := GetEnumName(TypeInfo(TXKeyUsage), ord(u));
end;

function ToText(x: TXExtendedKeyUsage): PShortString;
begin
  result := GetEnumName(TypeInfo(TXExtendedKeyUsage), ord(x));
end;

function ToText(a: TXSignatureAlgorithm): PShortString;
begin
  result := GetEnumName(TypeInfo(TXSignatureAlgorithm), ord(a));
end;

function ToText(a: TXPublicKeyAlgorithm): PShortString;
begin
  result := GetEnumName(TypeInfo(TXPublicKeyAlgorithm), ord(a));
end;

function TextToXa(const Rdn: RawUtf8): TXAttr;
begin
  result := TXAttr(FindPropName(@XA_TEXT[succ(low(TXAttrOs))], Rdn, high(TXAttrOs)) + 1);
end;

var
  // fast OID binary comparison search - initialized at unit startup
  XE_OID_ASN:  array[TXExtension] of TAsnObject;
  XCE_OID_ASN: array[TXCrlExtension] of TAsnObject;
  XKU_OID_ASN: array[TXExtendedKeyUsage] of TAsnObject;
  // some other pre-computed ASN.1 constants
  XSA_OBJ_ASN, XSA_SEQ_ASN: array[TXSignatureAlgorithm] of TAsnObject;
  PKCS9_EXTREQ_ASN, STATEMENT_OF_POSSESSION_ASN: TAsnObject;

function XsaToSeq(xsa: TXSignatureAlgorithm): TAsnObject;
begin
  case xsa of
    xsaNone:
      result := Asn(ASN1_SEQ, [
                      Asn(ASN1_OBJID, [])]); // e.g. for fUnsignedCrl
    xsaSha256Rsa .. xsaSha512Rsa:
      result := Asn(ASN1_SEQ, [
                  XSA_OBJ_ASN[xsa],
                  ASN1_NULL_VALUE // optional parameters
                ]);
    xsaSha256RsaPss .. xsaSha512RsaPss:
      // ASN1_OID_SIGNATURE[xsa] is the hash algorithm for RSA-PSS
      result :=
        Asn(ASN1_SEQ, [
          AsnOid(pointer(CKA_OID[ckaRsaPss])),
          Asn(ASN1_SEQ, [ // RSASSA-PSS-params - see RFC 8017 A.2.3
            Asn(ASN1_CTC0, [Asn(ASN1_SEQ, [ // HashAlgorithm
                              XSA_OBJ_ASN[xsa],
                              ASN1_NULL_VALUE
                              ])
                           ]),
            Asn(ASN1_CTC1, [Asn(ASN1_SEQ, [ // MaskGenAlgorithm
                              AsnOid(ASN1_OID_PKCS1_MGF),
                              Asn(ASN1_SEQ, [
                                XSA_OBJ_ASN[xsa],
                                ASN1_NULL_VALUE
                              ])
                            ])
                           ]),
            Asn(ASN1_CTC2, [Asn(HASH_SIZE[XSA_TO_HF[xsa]])]) // saltLength
          ])
        ]);
    xsaSha256Ecc256 .. xsaMlDsa87: // with no parameters
      result := XSA_SEQ_ASN[xsa];
  end;
end;

function AsnNextAlgoOid(var pos: integer; const der: TAsnObject;
  var oid, oid2: RawByteString; subjectkey: boolean = false): boolean;
var
  posseq: integer;
  seq: RawByteString;
begin
  FastAssignNew(oid2); // note: oid/oid2 are returned as '1.2.xx' text
  posseq := 1;
  result := (AsnNextRaw(pos, der, seq) = ASN1_SEQ) and
            (AsnNext(posseq, seq, @oid) = ASN1_OBJID); // decode OID as text
  if result and
     (OidToCka(oid, '') in (CKA_MLDSA + CKA_MLKEM)) then
  begin
    result := posseq > length(seq); // RFC 9881 / RFC 9935: no parameters
    exit;
  end;
  if result then
    case AsnNext(posseq, seq, @oid2) of
      ASN1_OBJID:
        ; // e.g. xkaEcc256 or xsaSha256Ecc256 will check oid2 = ECDSA_P256
      ASN1_SEQ:
        // the native key representation does not retain RSA-PSS restrictions
        if subjectkey and
           (oid = CKA_OID[ckaRsaPss]) then
          result := false // use OpenSSL for parameter-restricted PSS keys
        // e.g. for xsaSha256RsaPss
        else if (AsnNext(posseq, seq) <> ASN1_CTC0) or
           (AsnNext(posseq, seq) <> ASN1_SEQ) or
           (AsnNext(posseq, seq, @oid2) <> ASN1_OBJID) then
          oid2 := ''
        else if OidToCka(oid2, '') in [ckaMlDsa44 .. ckaMlDsa87] then
          result := false // ML-DSA is not an RSA-PSS hash algorithm
        else
          // ASN1_OID_SIGNATURE[xsa] is the hash algorithm for RSA-PSS
          oid := oid2;
      // TODO: support non-standard saltLength as generated by OpenSSL? :(
      // OpenSSL puts e.g. saltLength=222 for Sha256 but FIPS 185-4 5.5 states
      // it should not be bigger than SizeOf(Sha256)=32 -> keep it standard
    else
      oid2 := ''; // e.g. ASN1_NULL for xkaRsa/xkaRsaPss or xsaSha256Rsa
    end;
end;

function OidToXsa(const oid: RawUtf8; out xsa: TXSignatureAlgorithm): boolean;
var
  x: TXSignatureAlgorithm;
begin
  for x := succ(low(x)) to high(x) do
    if SortDynArrayRawByteString(oid, ASN1_OID_SIGNATURE[x]) = 0 then
    begin
      xsa := x;
      result := true;
      exit;
    end;
  result := false;
end;

function OidToXka(const oid, oid2: RawUtf8; out xka: TXPublicKeyAlgorithm): boolean;
begin
  xka := CKA_TO_XKA[OidToCka(oid, oid2)];
  result := xka <> xkaNone;
end;

function OidToXa(bin: pointer; len: PtrInt): TXAttr;
begin
  result := TXAttr(AsnNameAttributeIndex(bin, len));
end;

function OidToXe(bin: pointer; len: PtrInt): TXExtension;
var
  p: PPUtf8Char;
begin
  p := @XE_OID_ASN[succ(low(result))];
  if len > 0 then
    for result := succ(low(result)) to high(result) do
      if (PStrLen(p^ - _STRLEN)^ = len) and
         CompareMemSmall(p^, bin, len) then
        exit
      else
        inc(p);
  result := xeNone;
end;

function OidToXce(const oid: RawByteString): TXCrlExtension;
begin
  if oid <> '' then
    for result := succ(low(result)) to high(result) do
      if SortDynArrayRawByteString(oid, XCE_OID_ASN[result]) = 0 then
        exit;
  result := xceNone;
end;

function OidToXku(bin: pointer; len: PtrInt): TXExtendedKeyUsage;
var
  p: PPUtf8Char;
begin
  p := @XKU_OID_ASN[succ(low(result))];
  if len > 0 then
    for result := succ(low(result)) to high(result) do
      if (PStrLen(p^ - _STRLEN)^ = len) and
         CompareMemSmall(p^, bin, len) then
        exit
      else
        inc(p);
  result := xkuNone;
end;

function XkuToOids(usages: TXExtendedKeyUsages): RawByteString;
var
  xku: TXExtendedKeyUsage;
begin
  FastAssignNew(result);
  for xku := succ(low(xku)) to high(xku) do
    if xku in usages then
      Append(result, AsnObjId(XKU_OID_ASN[xku]));
end;

function KuToBitStr(usages: TXKeyUsages): RawByteString;
begin
  // return expected ASN1_BITSTR value for xeKeyUsage
  FastSetRawByteString(result, @usages, 2);
  if xuDecipherOnly in usages then
    result[2] := #$80
  else
    FakeLength(result, 1);
end;


{ TX509Name }

const
  // preferred presentation order for ASN.1 generation of RDNs from Name[] fields
  // - this is NOT the DER/RFC canonical order but a common reference used
  // to produce deterministic output for new certificates
  XSORT: array[0 .. ord(pred(high(TXAttr)))] of TXAttr = (
    xaCN,  // Common Name - identity first
    xaUID, // User ID
    xaSN,  // Surname
    xaGN,  // Given Name
    xaI,   // Initials
    xaGQ,  // Generation Qualifier
    xaP,   // Pseudonym
    xaSER, // Serial Number
    xaO,   // Organization - organization second
    xaOU,  // Organizational Unit
    xaSA,  // streetAddress - address third
    xaL,   // Locality
    xaST,  // State/Province
    xaC,   // Country
    xaDC,  // Domain Component - domain information
    xaE,   // EmailAddress
    xaTN,  // Telephone Number - contact information
    xaT,   // Title - rarely-used
    xaQ,   // DN Qualifier
    xaN    // Name
  );

function AsnRdn(const oid, v: TAsnObject): TAsnObject;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := Asn(ASN1_SEQ, [Asn(ASN1_OBJID, oid), AsnText(v)])
end;

procedure AsnAddRdn(var data: TAsnObject; const rdn: TAsnObject); overload;
begin
  if rdn <> '' then
    Append(data, AsnTyped(rdn, ASN1_SETOF));
end;

procedure AsnAddRdn(var data: TAsnObject; const oid, v: TAsnObject); overload;
begin
  AsnAddRdn(data, AsnRdn(oid, v));
end;

procedure TXName.ComputeAsn;
var
  p: PUtf8Char;
  o: PtrInt;
  a: TXAttr;
  v: RawUtf8;
  tmp, one: RawByteString;
begin
  // note: multi-valued RDNs (using + in RFC 4514 notation) are not supported
  // from Name[] and Other[] fields, but via the canonical FromDNText() method
  fSafe.Lock;
  try
    if fCachedAsn <> '' then
      exit;
    for o := 0 to high(XSORT) do
    begin
      a := XSORT[o];
      p := pointer(Name[a]);
      if p = nil then
        continue;
      one := '';
      repeat
        GetNextItemTrimed(p, ',', v);
        AsnAddRdn(tmp, XA_OID_ASN[TXAttrOs(a)], v);
      until p = nil;
    end;
    for o := 0 to high(Other) do
      with Other[o] do
        AsnAddRdn(tmp, Oid, Value);
    fCachedAsn := AsnSeq(tmp);
  finally
    fSafe.UnLock;
  end;
end;

function TXName.ToBinary: RawByteString;
begin
  if fCachedAsn = '' then
    ComputeAsn;
  result := fCachedAsn;
end;

procedure TXName.ComputeText;
var
  pos, typ: integer;
  xa: TXAttr;
  first, multivaluerdn: boolean;
  one, oid, v: TAsnBuffer;
  utf: RawUtf8;
  tmp: TSynTempAdder; // 4KB work buffer on stack for the output text
begin
  if fCachedAsn = '' then
    ComputeAsn; // we need some reference (before main fSafe.Lock)
  fSafe.Lock;
  try
    if fCachedText <> '' then
      exit;
    tmp.Init;
    first := true;
    pos := 1;
    if AsnNext(pos, fCachedAsn) = ASN1_SEQ then
      while AsnNextBuffer(pos, fCachedAsn, one) = ASN1_SETOF do
      begin
        multivaluerdn := false;
        while AsnNextBuffer(one) = ASN1_SEQ do
        begin
          if (AsnNextBuffer(one, oid) <> ASN1_OBJID) or
             (oid.Len = 0) then
            continue;
          typ := AsnNextBuffer(one, v);
          if not (typ in ASN1_TEXT) then
            continue;
          if (typ <> ASN1_UTF8STRING) and
             ((typ in [ASN1_BMPSTRING, ASN1_UNIVERSALSTRING]) or
              not IsAnsiCompatible(v.Data, v.Len)) then
          begin
            SetAsnText(utf, typ, v.Data, v.Len); // allocate only if needed
            v.Data := pointer(utf);
            v.Len := length(utf);
          end;
          if multivaluerdn then
            tmp.AddDirect('+')
          else if not first then
            tmp.AddDirect(',');
          xa := OidToXa(oid.Data, oid.Len);
          if xa <> xaNone then   // known attribute e.g. CN=Toto
            tmp.Add(XA_TEXT[TXAttrOs(xa)])
          else                   // as OID text e.g. 1.2.3.4=Something
          if not AsnDecOidAdd(oid.Data, oid.Len, tmp) then
            tmp.AddDirect('?');
          tmp.AddDirect('=');
          XNameRfc4514(tmp, v.Data, PUtf8Char(v.Data) + v.Len);
          multivaluerdn := true;
          first := false;
        end;
      end;
    tmp.Done(fCachedText);
  finally
    fSafe.UnLock;
  end;
end;

function TXName.CompareBinary(var Another: TXName): integer;
begin
  // update cache manually to avoid temporary strings with ToBinary method
  if fCachedAsn = '' then
    ComputeAsn;
  if Another.fCachedAsn = '' then
    Another.ComputeAsn;
  result := SortDynArrayRawByteString(fCachedAsn, Another.fCachedAsn);
end;

function TXName.CompareCanonical(var Another: TXName): integer;
begin
  if fCachedCanonical = '' then
    ComputeCanonical;
  if Another.fCachedCanonical = '' then
    Another.ComputeCanonical;
  result := SortDynArrayRawByteString(fCachedCanonical, Another.fCachedCanonical);
  if result = 0 then
    fCachedCanonical := Another.fCachedCanonical; // for fast pointer comparison
end;

function TXName.NameArray(a: TXAttr): TRawUtf8DynArray;
begin
  result := nil;
  CsvToRawUtf8DynArray(pointer(Name[a]), result);
end;

function TXName.AsDNText: RawUtf8;
begin
  if fCachedText = '' then
    ComputeText;
  result := fCachedText;
end;

procedure TXName.Init;
begin
  fSafe.Init;
  Finalize(self);
end;

procedure TXName.Clear;
begin
  Finalize(self); // but keep fSafe
end;

function TXName.FromAsn(const seq: TAsnObject): boolean;
var
  typ: integer;
  xa: TXAttr;
  v: RawUtf8;
  input, root, rdn, entry, oid, value: TAsnBuffer;
begin
  result := false;
  Clear;
  input.Data := pointer(seq);
  input.Len := length(seq);
  if (AsnNextDer(input, root) <> ASN1_SEQ) or
     (input.Len <> 0) then
    exit;
  while root.Len > 0 do
  begin
    if (AsnNextDer(root, rdn) <> ASN1_SETOF) or
       (rdn.Len = 0) then
      exit;
    while rdn.Len > 0 do
    begin
      if (AsnNextDer(rdn, entry) <> ASN1_SEQ) or
         (AsnNextDer(entry, oid) <> ASN1_OBJID) or
         (oid.Len = 0) then
        exit;
      typ := AsnNextDer(entry, value);
      if not (typ in ASN1_TEXT) or
         (entry.Len <> 0) then
        exit;
      SetAsnText(v, typ, value.Data, value.Len);
      xa := OidToXa(oid.Data, oid.Len);
      if (xa = xaNone) or
         not IsValidUtf8Small(v) then
        AddCustomExts(Other, oid, v) // unsupported OID or not true UTF-8
      else
        AddToCsv(v, Name[xa]);       // known attribute
    end;
  end;
  fCachedAsn := seq; // cache only after successful parsing
  result := true;
end;

function TXName.FromDNText(const text: RawUtf8): boolean;
var
  p, pend, d: PUtf8Char;
  n, v, work: RawUtf8;
  xa: TXAttr;
  lastsep: AnsiChar;
  tmp, oid, rdn: TAsnObject;
begin
  result := false;
  if (text = '') or
     not IsValidUtf8NotVoid(text) then
    exit;
  Clear;
  lastsep := #0;
  p := pointer(text);
  pend := p + length(text);
  SetLength(work, length(text)); // unescaping never increases the size
  repeat
    // find the attribute type
    GetNextItem(p, '=', n);
    if (p = nil) or
       (n = '') then
      exit;
    xa := TextToXa(n);
    if xa = xaNone then
      AsnEncOidVar(pointer(n), oid)    // 1.2.3.4=value
    else
      oid := XA_OID_ASN[TXAttrOs(xa)]; // DC=value
    if oid = '' then
      exit;
    // parse the attribute value
    d := pointer(work);
    while not (p^ in [#0, ',', '+']) do
    begin
      if p^ = '\' then // unescape as expected by RFC 4514
        if p[1] in ASN1_NAME_ESC + [' ', '#', '=', ''''] then
          inc(p)
        else
        begin
          if (p + 2 >= pend) or
             not HexToChar(@p[1], d) then
            exit; // invalid or truncated hexadecimal escape
          inc(p, 3);
          inc(d);
          continue;
        end;
      d^ := p^;
      inc(d);
      inc(p);
    end;
    FastSetString(v, pointer(work), d);
    if not IsValidUtf8NotVoid(v) then
      exit;
    // update internal high-level fields just like FromAsn()
    if xa <> xaNone then
      AddToCsv(v, Name[xa])
    else
      AddCustomExts(Other, oid, v);
    // append the corresponding ASN.1 with multi-valued RDN support
    if lastsep = ',' then
    begin
      AsnAddRdn(tmp, rdn);
      rdn := '';
    end;
    Append(rdn, AsnRdn(oid, v));
    if p^ = #0 then
      break;
    lastsep := p^;
    inc(p);
  until false;
  AsnAddRdn(tmp, rdn); // trailing RDN
  fCachedAsn := AsnSeq(tmp);
  result := true;
end;

function XNameNormalize(s, send, d: PUtf8Char): PtrInt;
var
  p: PUtf8Char;
begin
  result := 0;
  p := d + 4; // reserve the length prefix
  if s <> nil then
  begin
    while (s < send) and
          (s^ = ' ') do
      inc(s); // trim left
    while s < send do
    begin
      while (s + 1 < send) and
            (PWord(s)^ = $2020) do
        inc(s); // trim dual spaces
      p[result] := NormToLowerAnsi7[s^];
      inc(result);
      inc(s);
    end;
    while (result > 0) and
          (p[result - 1] = ' ') do
      dec(result); // trim right
  end;
  PCardinal(d)^ := bswap32(result);
  inc(result, 4); // total length including 32-bit prefix
end;

procedure TXName.ComputeCanonical;
var
  xa: TXAttr;
  pos, typ, count, i: integer;
  start: PtrInt;
  rdn, entry, oid, v: TAsnBuffer;
  utf: RawUtf8;
  attrs: TRawByteStringDynArray;
  tmp: TSynTempAdder;
begin
  if fCachedAsn = '' then
    ComputeAsn; // before main fSafe.Lock
  tmp.Init;
  fSafe.Lock;
  try
    if fCachedCanonical <> '' then
      exit;
    pos := 1;
    if AsnNext(pos, fCachedAsn) = ASN1_SEQ then
      while AsnNextBuffer(pos, fCachedAsn, rdn) = ASN1_SETOF do
      begin
        tmp.AddDirect(#255); // RDN marker
        count := 0;
        while AsnNextBuffer(rdn, entry) = ASN1_SEQ do
        begin
          if (AsnNextBuffer(entry, oid) <> ASN1_OBJID) or
             (oid.Len = 0) then
            continue;
          typ := AsnNextBuffer(entry, v);
          if not (typ in ASN1_TEXT) or
             (entry.Len <> 0) then
            continue;
          if (typ <> ASN1_UTF8STRING) and
             ((typ in [ASN1_BMPSTRING, ASN1_UNIVERSALSTRING]) or
              not IsAnsiCompatible(v.Data, v.Len)) then
          begin
            SetAsnText(utf, typ, v.Data, v.Len); // allocate if needed
            v.Data := pointer(utf);
            v.Len := length(utf);
          end;
          // append one normalized attribute
          start := tmp.Size;
          xa := OidToXa(oid.Data, oid.Len);
          tmp.AddDirect(AnsiChar(xa));
          if xa = xaNone then
          begin
            tmp.Add32BigEndian(oid.Len);
            tmp.Add(oid.Data, oid.Len);
          end;
          inc(tmp.Store.Added, XNameNormalize(
            v.Data, PUtf8Char(v.Data) + v.Len, tmp.Prepare(v.Len + 4)));
          // collect multi-valued RDN attributes for sorting
          if (rdn.Len <> 0) or
             (count <> 0) then
          begin
            if count = length(attrs) then
              SetLength(attrs, NextGrow(count));
            FastSetRawByteString(attrs[count],
              PAnsiChar(tmp.Buffer) + start, tmp.Size - start);
            inc(count);
            tmp.Store.Added := start; // rollback the buffer for next attrs[]
          end;
        end;
        // append multi-valued RDN attributes in canonical order
        if count <> 0 then // no transient attrs[] for a single value
        begin
          if count > 1 then
            QuickSortRawByteString(attrs, count); // full binary sort
          for i := 0 to count - 1 do
            tmp.Add(attrs[i]);
        end;
      end;
    tmp.Done(fCachedCanonical, CP_RAWBYTESTRING);
  finally
    fSafe.UnLock;
    tmp.Store.Done;
  end;
end;

function TXName.FromAsnNext(var pos: integer; const der: TAsnObject): boolean;
var
  seq: RawByteString; // will be stored in fCachedAsn anyway
begin
  result := (AsnNextRaw(pos, der, seq, {includeheader=}true) = ASN1_SEQ) and
            FromAsn(seq);
end;

procedure TXName.FromFields(const fields: TCryptCertFields);
begin // do not use TrimU() because e.g. CN=' ' is accepted e.g. by OpenSSL
  if fields.DistinguishedName <> '' then
  begin
    if not FromDNText(fields.DistinguishedName) then
    begin
      Clear; // discard any partially parsed attributes
      EX509.RaiseUtf8('TXName.FromFields: invalid DistinguishedName=%',
        [fields.DistinguishedName]);
    end;
    exit; // exclusive to other single fields
  end;
  Name[xaC]   := fields.Country;
  Name[xaST]  := fields.State;
  Name[xaL]   := fields.Locality;
  Name[xaO]   := fields.Organization;
  Name[xaOU]  := fields.OrgUnit;
  Name[xaCN]  := fields.CommonName;
  Name[xaE]   := fields.EmailAddress;
  Name[xaSN]  := fields.SurName;
  Name[xaGN]  := fields.GivenName;
  Name[xaSER] := fields.SerialNumber;
  AfterModified; // invalidate any previously computed caches
end;

procedure TXName.ToFields(var fields: TCryptCertFields);
begin
  fields.Country      := Name[xaC];
  fields.State        := Name[xaST];
  fields.Locality     := Name[xaL];
  fields.Organization := Name[xaO];
  fields.OrgUnit      := Name[xaOU];
  fields.CommonName   := Name[xaCN];
  fields.EmailAddress := Name[xaE];
  fields.SurName      := Name[xaSN];
  fields.GivenName    := Name[xaGN];
  fields.SerialNumber := Name[xaSER];
end;

function TXName.Get(const Rdn: RawUtf8): RawUtf8;
var
  xa: TXAttr;
  h: THashAlgo;
begin
  FastAssignNew(result);
  if Rdn = '' then
    exit;
  xa := TextToXa(Rdn);
  if xa <> xaNone then
    result := Name[xa]
  else if IsDer(Rdn) then
    result := ToBinary
  else if TextToHashAlgo(Rdn, h) then
    result := ToDigest(h)
  else
    result := FindOid(Rdn);
end;

procedure TXName.AfterModified;
begin
  fSafe.Lock;
  try
    fCachedAsn := '';
    fCachedText := '';
    fCachedCanonical := '';
  finally
    fSafe.UnLock;
  end;
end;

function TXName.ToDigest(algo: THashAlgo): RawUtf8;
begin
  result := HashFull(algo, ToBinary);
end;

function TXName.FindOid(const oid: RawUtf8): RawUtf8;
var
  o: TAsnObject;
  xa: TXAttr;
begin
  FastAssignNew(result);
  AsnEncOidVar(pointer(Oid), o);
  if o = '' then
    exit;
  result := FindCustomExtsAsn(pointer(Other), length(Other), o);
  if result <> '' then
    exit;
  xa := OidToXa(pointer(o), length(o));
  if xa <> xaNone then
    result := Name[xa];
end;


// some internal functions shared with X.509 Certificate and CSR

procedure CertInfoPrepare(var Subject: TXName; var Extension: TXExtensions;
  const Subjects: RawUtf8; Fields: PCryptCertFields);
var
  subs: TRawUtf8DynArray;
  sub: RawUtf8;
begin
  CsvToRawUtf8DynArray(pointer(Subjects), subs, ',', {trim=}true);
  if (subs = nil) and
     (Fields <> nil) then
    sub := TrimU(Fields^.CommonName) // like TCryptCertOpenSsl.Generate()
  else
    sub := RawUtf8ArrayToCsv(subs); // normalized
  Extension[xeSubjectAlternativeName] := sub;
  Subject.Name[xaCN] := GetFirstCsvItem(sub);
  if Fields <> nil then
  begin
    Subject.FromFields(Fields^);
    Extension[xeNetscapeComment] := Fields^.Comment;
  end;
end;

function HumanRandomID: RawUtf8;
var
  rnd: THash256Rec;
begin
  Random128(@rnd.l, @rnd.h);     // unpredictable
  // $40..$7f = positive ASN1_INT with no padding, as expected by DER
  rnd.b[0] := (rnd.b[0] and $3f) or $40;
  ToHumanHex(result, @rnd, SizeOf(rnd.sha1)); // 20 bytes is the usual size
end;

procedure AddExt(var result: TAsnObject; const oid, value: RawByteString;
  critical: boolean);
begin
  Append(result, Asn(ASN1_SEQ, [
                   Asn(ASN1_OBJID, [oid]),
                   ASN1_BOOLEAN_NONE[critical],
                   Asn(ASN1_OCTSTR, [value])
                 ]));
end;

procedure AddExt(var result: TAsnObject; xe: TXExtension;
  const value: RawByteString; critical: boolean);
begin
  AddExt(result, XE_OID_ASN[xe], value, critical);
end;

procedure AddExtCsv(var result: TAsnObject; const oid: RawByteString;
  csv: PUtf8Char; critical, checkip: boolean);
var
  seq: TAsnObject;
  one: RawUtf8;
  ip4, ctx: cardinal;
begin
  while csv <> nil do
  begin
    one := TrimU(GetNextItem(csv));
    if checkip and
       IPToCardinalRaw(pointer(one), ip4) then
    begin
      // RFC 5280 #4.2.1.6: iPAddress = 4 bytes in network order for IPv4
      FastSetString(one, @ip4, 4);
      ctx := ASN1_CTX7; // IPAddress [7]
    end
    else
      ctx := ASN1_CTX2; // dNSName [2]
    AsnAdd(seq, one, ctx);
  end;
  AddExt(result, oid, AsnSeq(seq), critical);
end;

procedure AddExtCsv(var result: TAsnObject; xe: TXExtension;
  const csv: RawUtf8; critical, checkip: boolean);
begin
  AddExtCsv(result, XE_OID_ASN[xe], pointer(csv), critical, checkip);
end;

procedure AddExtArray(var result: TAsnObject; xe: TXExtension;
  const values: array of RawUtf8; critical: boolean);
var
  i: PtrInt;
  seq: TAsnObject;
begin
  for i := 0 to high(values) do
    AsnAdd(seq, values[i], ASN1_CTX2);
  AddExt(result, XE_OID_ASN[xe], AsnSeq(seq), critical);
end;

procedure AddExts(var result: TAsnObject; const exts: TCryptCustomExts);
var
  i: PtrInt;
begin
  for i := 0 to length(exts) - 1 do
    AddExt(result, exts[i].Oid, exts[i].Value, exts[i].Critical);
end;

const
  KU: array[cuEncipherOnly .. cuDecipherOnly] of TXKeyUsage = (
    xuEncipherOnly,
    xuCrlSign,
    xuKeyCertSign,
    xuKeyAgreement,
    xuDataEncipherment,
    xuKeyEncipherment,
    xuNonRepudiation,
    xuDigitalsignature,
    xuDecipherOnly);

  XU: array[cuTlsServer .. cuTimestamp] of TXExtendedKeyUsage = (
    xkuServerAuth,
    xkuClientAuth,
    xkuEmailProtection,
    xkuCodeSigning,
    xkuOcspSigning,
    xkuTimeStamping);

function CertInfoCompute(usages: TCryptCertUsages; const ext: TXExtensions;
  pathlen: integer; out xku: TXKeyUsages; out xeku: TXExtendedKeyUsages;
  Fields: PCryptCertFields; kem: boolean = false): TAsnObject;
var
  r: TCryptCertUsage;
  p: TAsnObject;
begin
  FastAssignNew(result);
  // high-level usages values are converted into usages and xku
  xku := [];
  for r := low(KU) to high(KU) do
    if r in usages then
      include(xku, KU[r]);
  xeku := [];
  for r := low(XU) to high(XU) do
    if r in usages then
      include(xeku, XU[r]);
  // RFC 5280 #4.2.1.9
  if (cuCA in usages) and
     (pathlen >= 0) then
    p := Asn(pathlen);
  AddExt(result, xeBasicConstraints,
    Asn(ASN1_SEQ, [ASN1_BOOLEAN_NONE[cuCA in usages], p]), {critical=}true);
  // RFC 5280 #4.2.1.3
  if kem and
     (xku = [xuKeyEncipherment]) then
    AddExt(result, xeKeyUsage, OID_KU_KEYENCIPHERMENT, {critical=}true)
  else if xku <> [] then
    AddExt(result, xeKeyUsage,
      AsnBitStr(KuToBitStr(xku)), {critical=}true);
  // RFC 5280 #4.2.1.12
  if xeku <> [] then
    AddExt(result, xeExtendedKeyUsage,
      AsnSeq(XkuToOids(xeku)));
  // custom binary extension(s) could be supplied in Fields^.CustomExts
  // - currently ExtensionOther[] and ExtensionRaw[] values are ignored
  if (Fields <> nil) and
     (Fields^.CustomExts <> nil) then
    AddExts(result, Fields^.CustomExts);
  // ext[] RawUtf8 are used as source
  // RFC 5280 #4.2.1.2
  if ext[xeSubjectKeyIdentifier] <> '' then
    AddExt(result, xeSubjectKeyIdentifier,
      AsnOctStr(HumanHexToBin(ext[xeSubjectKeyIdentifier])));
  // RFC 5280 #4.2.1.1
  if ext[xeAuthorityKeyIdentifier] <> '' then
    AddExt(result, xeAuthorityKeyIdentifier,
      AsnSeq(AsnTyped(HumanHexToBin(ext[xeAuthorityKeyIdentifier]), ASN1_CTX0)));
  // RFC 5280 #4.2.1.6
  if ext[xeSubjectAlternativeName] <> '' then
    AddExtCsv(result, xeSubjectAlternativeName, ext[xeSubjectAlternativeName],
      {critical=}false, {checkip=}true);
  // RFC 5280 #4.2.1.7
  if ext[xeIssuerAlternativeName] <> '' then
    AddExtCsv(result, xeIssuerAlternativeName, ext[xeIssuerAlternativeName],
      {critical=}false, {checkip=}true);
  // non-standard ext - but defined as TCryptCertFields.Comment
  if ext[xeNetscapeComment] <> '' then
    AddExt(result, xeNetscapeComment, AsnIA5(ext[xeNetscapeComment]));
  // xeAuthorityInformationAccess and xeCertificatePolicies not yet persisted
end;


{ **************** X.509 Certificates and Certificate Signing Request (CSR) }

{ TXTbsCertificate }

function TXTbsCertificate.ComputeExtensions: TAsnObject;
begin
  result := CertInfoCompute(CertUsages, Extension, PathLenConstraint,
    KeyUsages, ExtendedKeyUsages, nil,
    XKA_TO_CKA[SubjectPublicKeyAlgorithm] in CKA_MLKEM);
end;

procedure TXTbsCertificate.ComputeCachedDer;
var
  ext: RawByteString;
begin
  fSafe.Lock;
  try
    if fCachedDer = '' then
    begin
      if Version >= 3 then
        // compute the X.509 v3 extensions block
        ext := Asn(ASN1_CTC3, [
                 AsnSeq(ComputeExtensions)
               ]);
      fCachedDer := DerWithExtensions(ext);
    end;
  finally
    fSafe.UnLock;
  end;
end;

// the supplied extension block includes its explicit [3] tag
function TXTbsCertificate.DerWithExtensions(const ext: TAsnObject): TAsnObject;
begin
  result := Asn(ASN1_SEQ, [
            AsnTyped(Asn(Int64(Version) - 1), ASN1_CTC0),
            AsnTyped(SerialNumber, ASN1_INT),
            XsaToSeq(Signature),
            Issuer.ToBinary,
            Asn(ASN1_SEQ, [
              AsnTime(NotBefore),
              AsnTime(NotAfter)
            ]),
            Subject.ToBinary,
            X509PubKeyToDer(XKA_TO_CKA[SubjectPublicKeyAlgorithm],
              SubjectPublicKey),
            ext
          ]);
end;

procedure TXTbsCertificate.AddNextExtensions(pos: integer; const der: TAsnObject);
var
  buf, seq: TAsnBuffer;
  ext, v: RawByteString;
  decoded: RawUtf8;
  vt, extpos, pl: integer;
  xe: TXExtension;
  xku: TXExtendedKeyUsage;
  critical: boolean;
  w: word;
begin
  while (AsnNext(pos, der) = ASN1_SEQ) and
        (AsnNextBuffer(pos, der, buf) = ASN1_OBJID) do
  begin
    // loop for each X.509 v3 extension
    critical := false;
    vt := AsnNextRaw(pos, der, ext);
    if vt = ASN1_BOOL then // optional Critical flag
    begin
      critical := ext = #$ff;
      vt := AsnNextRaw(pos, der, ext);
    end;
    if vt <> ASN1_OCTSTR then // extnValue
      exit;
    xe := OidToXe(buf.Data, buf.Len);
    if xe = xeNone then
      // unsupported buf are stored as raw binary values
      AddCustomExts(ExtensionOther, buf, ext, critical)
    else
    begin
      // decode most common extensions as RawUtf8 in Extension[xe]
      ExtensionCritical[xe] := critical;
      ExtensionRaw[xe] := ext;
      FastAssignNew(decoded);
      extpos := 1;
      case xe of
        xeAuthorityKeyIdentifier:    // RFC 5280 #4.2.1.1
          if (AsnNext(extpos, ext) = ASN1_SEQ) and
             (AsnNextRaw(extpos, ext, v) = ASN1_CTX0) then
             begin
               fRawAuthorityKeyIdentifier := v; // for fast AKI=SKI comparison
               ToHumanHex(decoded, pointer(v), length(v));
             end;
             // ASN1_CTX1:GeneralNames ASN1_CTX2:SerialNumber in ExtensionRaw[]
        xeSubjectKeyIdentifier:       // RFC 5280 #4.2.1.2
          if AsnNextRaw(extpos, ext, v) = ASN1_OCTSTR then
          begin
            fRawSubjectKeyIdentifier := v;     // for fast AKI=SKI comparison
            ToHumanHex(decoded, pointer(v), length(v));
          end;
        xeSubjectAlternativeName,    // RFC 5280 #4.2.1.6
        xeIssuerAlternativeName:     // RFC 5280 #4.2.1.7
          if AsnNext(extpos, ext) = ASN1_SEQ then
            while AsnNextGeneralName(extpos, ext, RawUtf8(v)) do
              if v <> '' then
                AddToCsv(v, decoded);
        xeBasicConstraints:          // RFC 5280 #4.2.1.9
          if (AsnNext(extpos, ext) = ASN1_SEQ) and
             (AsnNextBuffer(extpos, ext, buf) = ASN1_BOOL) and
             (buf.Len = 1) and
             (PByte(buf.Data)^ = $ff) then // cA BOOLEAN DEFAULT FALSE
          begin
            decoded := 'CA'; // as expected by ComputeCertUsages below
            if (AsnNextInt32(extpos, ext, pl) = ASN1_INT) and
               (pl >= 0) then
              PathLenConstraint := pl; // optional but requires cA=TRUE
          end;
        xeKeyUsage:                  // RFC 5280 #4.2.1.3
          if (AsnNextBuffer(extpos, ext, buf) = ASN1_BITSTR) and
             (PtrUInt(buf.Len - 1) < 2) then
          begin
            if buf.Len = 1 then
              w := PByte(buf.Data)^
            else
              w := PWord(buf.Data)^;
            KeyUsages := TXKeyUsages(w and $ff);
            if w and $8000 <> 0 then
              include(KeyUsages, xuDecipherOnly);
          end;
        xeExtendedKeyUsage:          // RFC 5280 #4.2.1.12
          if AsnNext(extpos, ext) = ASN1_SEQ then
            while AsnNextBuffer(extpos, ext, buf) = ASN1_OBJID do
            begin
              xku := OidToXku(buf.Data, buf.Len);
              if xku <> xkuNone then
                include(ExtendedKeyUsages, xku);
            end;
        xeCrlDistributionPoints:    // RFC 5280 #4.2.1.13
          if AsnNextRaw(extpos, ext, v, {includhead=}true) = ASN1_SEQ then
          begin
            CrlDistPoint := AsnDecCdp(v);
            decoded := RawUtf8ArrayToCsv(CrlDistPoint);
          end;
        xeAuthorityInformationAccess: // RFC 5280 #4.2.2.1
          // e.g. 'ocsp=(http://r3.o.lencr.org) caIssuers=(http://r3.i.lencr.org/)'
          if (AsnNextRaw(extpos, ext, v, {includhead=}true) = ASN1_SEQ) and
             AsnDecAia(v, Ocsp, CaIssuers) then
          begin
            if Ocsp <> nil then
              Join(['ocsp=(', RawUtf8ArrayToCsv(Ocsp), ') '], decoded);
            if CaIssuers <> nil then
              Append(decoded, ['caIssuers=(', RawUtf8ArrayToCsv(CaIssuers), ')']);
          end;
        xeCertificatePolicies:      // RFC 5280 #4.2.1.4
          if AsnNext(extpos, ext) = ASN1_SEQ then
            while AsnNextBuffer(extpos, ext, seq) = ASN1_SEQ do
              if AsnNextBuffer(seq, buf) = ASN1_OBJID then
              begin
                AsnDecOidBuffer(buf.Data, buf.Len, RawUtf8(v));
                AddToCsv(v, decoded);
              end;
        xeNetscapeComment:
          if AsnNext(extpos, ext, @v) in ASN1_TEXT then // typically IA5String
            decoded := v;
      end;
      if decoded <> '' then
        Extension[xe] := decoded;
    end;
  end;
  ComputeCertUsages;
end;

procedure TXTbsCertificate.ComputeCertUsages;
var
  c: TCryptCertUsages;
  r: TCryptCertUsage;
  u: TXKeyUsages;
  x: TXExtendedKeyUsages;
begin
  c := [];
  if Extension[xeBasicConstraints] = 'CA' then
    include(c, cuCA);
  u := KeyUsages;
  if u <> [] then
    for r := low(KU) to high(KU) do
      if KU[r] in u then
        include(c, r);
  x := ExtendedKeyUsages;
  if x <> [] then
    for r := low(XU) to high(XU) do
      if XU[r] in x then
        include(c, r);
  CertUsages := c;
end;

procedure TXTbsCertificate.Generate(ExpireDays, ValidDays: integer);
var
  start: TDateTime;
begin
  // fill the main certificate fields
  Version := 3;
  SerialNumberHex := HumanRandomID;
  SerialNumber := HumanHexToBin(SerialNumberHex);
  Extension[xeSubjectKeyIdentifier] := HumanRandomID;
  // ValidDays and ExpireDays are relative to the current time
  start := NowUtc;
  NotBefore := start + ValidDays;
  NotAfter := start + ExpireDays;
end;

function TXTbsCertificate.SerialNumberText: RawUtf8;
begin
  result := BigIntToText(SerialNumber);
end;

function TXTbsCertificate.ExtensionArray(x: TXExtension): TRawUtf8DynArray;
begin
  result := nil;
  CsvToRawUtf8DynArray(pointer(Extension[x]), result);
end;

function TXTbsCertificate.IsValidDate(timeutc: TDateTime): boolean;
begin
  result := IsCertValidDate(timeutc, NotAfter, NotBefore);
end;

function TXTbsCertificate.CompareAuthority(const aki: RawByteString): boolean;
begin
  result := true;
  if fRawAuthorityKeyIdentifier <> '' then
    if SortDynArrayRawByteString(fRawAuthorityKeyIdentifier, aki) <> 0 then
      result := false
    else
      fRawAuthorityKeyIdentifier := aki; // faster per-pointer comparison
end;

function TXTbsCertificate.ToDer: TAsnObject;
begin
  if fCachedDer = '' then
    ComputeCachedDer;
  result := fCachedDer;
end;

// bound the extension data before passing it to the common decoder
function X509ExtensionsValid(const der: RawByteString; kem: boolean): boolean;
var
  inp, seq, ext, oid, val: TAsnBuffer;
  seen: TRawByteStringDynArray;
  xe: TXExtension;
  raw: RawByteString;
  i, vt: integer;
begin
  result := false;
  inp.Data := pointer(der);
  inp.Len := length(der);
  if (AsnNextDer(inp, seq) <> ASN1_SEQ) or
     (inp.Len <> 0) or
     (seq.Len = 0) then
    exit;
  while seq.Len > 0 do
  begin
    if (AsnNextDer(seq, ext) <> ASN1_SEQ) or
       (AsnNextDer(ext, oid) <> ASN1_OBJID) or
       (oid.Len = 0) then
      exit;
    FastSetRawByteString(raw, oid.Data, oid.Len);
    for i := 0 to high(seen) do
      if seen[i] = raw then
        exit; // RFC 5280: no duplicate extensions
    i := length(seen);
    SetLength(seen, i + 1);
    seen[i] := raw;
    vt := AsnNextDer(ext, val);
    if vt = ASN1_BOOL then
    begin
      if (val.Len <> 1) or
         (PByte(val.Data)^ <> $ff) then
        exit; // DER: DEFAULT FALSE is omitted
      vt := AsnNextDer(ext, val);
    end;
    if (vt <> ASN1_OCTSTR) or
       (val.Len = 0) or
       (ext.Len <> 0) then
      exit;
    if kem then
    begin
      xe := OidToXe(oid.Data, oid.Len);
      if xe in [xeBasicConstraints, xeKeyUsage] then
      begin
        FastSetRawByteString(raw, val.Data, val.Len);
        if xe = xeBasicConstraints then
        begin
          if raw <> OID_SEQUENCE_EMPTY then
            exit;
        end
        else if (raw <> OID_KU_KEYENCIPHERMENT) and
                (raw <> OID_KU_KEYENCIPHERMENT_OLD) then
          exit; // accept legacy mORMot zero unused-bits encoding
      end;
    end;
  end;
  result := true;
end;

function TXTbsCertificate.FromDer(const der: TCertDer): boolean;
var
  pos, vt, sp: integer;
  oid, oid2, spki, exts: RawByteString;
begin
  result := false;
  Clear;
  fCachedDer := der;
  // read main X.509 tbsCertificate fields
  pos := 1;
  if (AsnNext(pos, der) <> ASN1_SEQ) or
     (AsnNext(pos, der) <> ASN1_CTC0) then
    exit;
  Version := AsnNextInteger(pos, der, vt) + 1;
  if (vt <> ASN1_INT) or
     not (Version in [2..3]) or
     (AsnNextRaw(pos, der, SerialNumber) <> ASN1_INT) or
     not AsnNextAlgoOid(pos, der, oid, oid2) or
     not OidToXsa(oid, Signature) or
     not Issuer.FromAsnNext(pos, der) or
     (AsnNext(pos, der) <> ASN1_SEQ) or // validity
     not AsnNextTime(pos, der, NotBefore) or
     not AsnNextTime(pos, der, NotAfter) or
     not Subject.FromAsnNext(pos, der) or
     (AsnNextRaw(pos, der, spki, {includeheader=}true) <> ASN1_SEQ) then
    exit;
  sp := 1;
  if (AsnNext(sp, spki) <> ASN1_SEQ) or
     not AsnNextAlgoOid(sp, spki, oid, oid2, {subjectkey=}true) or
     not OidToXka(oid, oid2, SubjectPublicKeyAlgorithm) or
     (AsnNextRaw(sp, spki, SubjectPublicKey) <> ASN1_BITSTR) then
    exit;
  // RFC 9935: exact size, absent parameters, octet-aligned BIT STRING
  if (XKA_TO_CKA[SubjectPublicKeyAlgorithm] in CKA_MLKEM) and
     ((length(SubjectPublicKey) <>
       MLKEM_PUBSIZE[XKA_TO_CKA[SubjectPublicKeyAlgorithm]]) or
      (SeqToEccPubKey(XKA_TO_CKA[SubjectPublicKeyAlgorithm], spki) <>
       SubjectPublicKey)) then
    exit;
  // handle X.509 v3 extensions
  if XKA_TO_CKA[SubjectPublicKeyAlgorithm] in CKA_MLKEM then
  begin
    while (pos <= length(der)) and
          (der[pos] in [#$81, #$82]) do // optional issuer/subject unique IDs
      if not (AsnNextRaw(pos, der, exts) in [ASN1_CTX1, ASN1_CTX2]) then
        exit;
    if pos <= length(der) then
    begin
      if (Version <> 3) or
         (AsnNextRaw(pos, der, exts) <> ASN1_CTC3) or
         (pos <= length(der)) or
         not X509ExtensionsValid(exts, {kem=}true) then
        exit;
      sp := 1;
      if AsnNext(sp, exts) <> ASN1_SEQ then
        exit;
      AddNextExtensions(sp, exts);
    end;
  end
  else if (Version = 3) and
          (AsnNext(pos, der) = ASN1_CTC3) and
          (AsnNext(pos, der) = ASN1_SEQ) then
    AddNextExtensions(pos, der);
  result := true;
end;

procedure TXTbsCertificate.Init;
begin
  PathLenConstraint := -1;
end;

procedure TXTbsCertificate.Clear;
begin
  Finalize(self);
  FillCharFast(self, SizeOf(self), 0);
  Init;
end;

procedure TXTbsCertificate.AfterModified;
begin
  fSafe.Lock;
  try
    fCachedDer := ''; // reset the cache
  finally
    fSafe.UnLock;
  end;
  Subject.AfterModified;
  Issuer.AfterModified;
end;


{ TX509 }

constructor TX509.Create;
begin
  inherited Create;
  Signed.Init; // set e.g. PathLenConstraint := -1
end;

procedure TX509.Clear;
begin
  Signed.Clear;
  fCachedDer := '';
  Finalize(fCachedHash);
  fCachedPeerInfo := '';
  fCachedExtensions := nil;
  fLastVerifyAuthPublicKey := '';
  fSignatureAlgorithm := xsaNone;
  fSignatureValue := '';
  fIsSelfSigned := false;
  fPublicKey := nil;
end;

function CanVerify(auth: TX509; usage: TCryptCertUsage; selfsigned: boolean;
  ignored: TCryptCertValidities; timeutc: TDateTime): TCryptCertValidity;
begin
  if auth <> nil then
    if (cvWrongUsage in ignored) or
       (selfsigned or HasCertUsage(usage, auth.Signed.CertUsages)) then
      if (cvDeprecatedAuthority in ignored) or
         auth.Signed.IsValidDate(timeutc) then
        result := cvValidSigned
      else
        result := cvDeprecatedAuthority
    else
      result := cvWrongUsage
  else
    result := cvUnknownAuthority;
end;

// the subject key selects the algorithm, e.g. caaES256 for a P-256 key signed
// by a P-384 authority - but an RSA key keeps the digest of an RSA issuer
function X509SubjectAlgo(x: TX509): TCryptAsymAlgo;
var
  issuer: TCryptAsymAlgo;
begin
  if x.Signed.SubjectPublicKeyAlgorithm in
     [xkaMlKem512 .. xkaMlKem1024] then
    EX509.RaiseU('ML-KEM subject key has no signature algorithm');
  issuer := XSA_TO_CAA[x.SignatureAlgorithm];
  result := XKA_TO_CAA[x.Signed.SubjectPublicKeyAlgorithm];
  if [issuer, result] <= CAA_RSA then
    while CAA_HF[result] <> CAA_HF[issuer] do
      inc(result); // e.g. caaRS384 for an RSA key signed with caaPS384
end;

function X509KeyMatches(x: TX509; expected: TXPublicKeyAlgorithm): boolean;
begin
  // KEM parameter sets are distinct and never compatible with signing keys
  if (expected in [xkaMlKem512 .. xkaMlKem1024]) or
     (x.Signed.SubjectPublicKeyAlgorithm in
      [xkaMlKem512 .. xkaMlKem1024]) then
  begin
    result := x.Signed.SubjectPublicKeyAlgorithm = expected;
    exit;
  end;
  result := (x.Signed.SubjectPublicKeyAlgorithm = expected) or
            ([XKA_TO_CAA[x.Signed.SubjectPublicKeyAlgorithm],
              XKA_TO_CAA[expected]] * CAA_PURESIGNATURE = []);
end;

function TX509.Verify(Authority: TX509; IgnoreError: TCryptCertValidities;
  TimeUtc: TDateTime): TCryptCertValidity;
begin
   result := cvBadParameter;
   if self = nil then
     exit;
   // check the supplied Authority
   if IsSelfSigned then
     Authority := self
   else if Authority <> nil then
   begin
     result := cvInvalidSignature;
     if (SignatureAlgorithm = xsaNone) or
        (Authority.Signed.SubjectPublicKey = '') or
        (Authority.Signed.SubjectPublicKeyAlgorithm <>
          XSA_TO_XKA[SignatureAlgorithm]) then
       exit;
     result := cvUnknownAuthority;
     if not IsAuthorizedBy(Authority) then
       exit; // Auth xeSubjectKeyIdentifier <> xeAuthorityKeyIdentifier
   end;
   // check the verification context (e.g. date, usage)
   result := CanVerify(
     Authority, cuKeyCertSign, Authority = self, IgnoreError, TimeUtc);
   if result <> cvValidSigned then
     exit;
   // verify the digital signature
   result := cvInvalidSignature;
   if (fLastVerifyAuthPublicKey = '') or
      (SortDynArrayRawByteString(fLastVerifyAuthPublicKey,
        Authority.Signed.SubjectPublicKey) <> 0) then
   begin
     // check signature with asymmetric RSA or ECC cryptography
     if Signed.fCachedDer = '' then
       Signed.ComputeCachedDer;
     if (Authority.PublicKey = nil) or
        not Authority.fPublicKey.Verify(XSA_TO_CAA[SignatureAlgorithm],
              Signed.fCachedDer, SignatureValue) then
        exit;
     // don't call slow PublicKey.Verify() the next time with this authority
     fLastVerifyAuthPublicKey := Authority.Signed.SubjectPublicKey;
   end;
   // if we reached here, this certificate content has been verified
   if Authority = self then
     result := cvValidSelfSigned
   else
     result := cvValidSigned;
end;

function TX509.Verify(Sig, Data: pointer; SigLen, DataLen: integer;
  IgnoreError: TCryptCertValidities; TimeUtc: TDateTime): TCryptCertValidity;
begin
  if (self <> nil) and
     (Signed.SubjectPublicKeyAlgorithm in [xkaMlKem512 .. xkaMlKem1024]) then
  begin
    result := cvNotSupported; // issuer signature verification is separate
    exit;
  end;
  if self = nil then
    result := cvBadParameter
  else
    result := VerifyData(X509SubjectAlgo(self), Sig, Data, SigLen, DataLen,
      IgnoreError, TimeUtc);
end;

function TX509.VerifyData(Algorithm: TCryptAsymAlgo; Sig, Data: pointer;
  SigLen, DataLen: integer; IgnoreError: TCryptCertValidities;
  TimeUtc: TDateTime): TCryptCertValidity;
begin
  result := cvNotSupported;
  if (self <> nil) and
     (Signed.SubjectPublicKeyAlgorithm in [xkaMlKem512 .. xkaMlKem1024]) then
    exit;
  result := cvBadParameter;
  if (self = nil) or
     (SigLen <= 0) or
     (DataLen <= 0) or
     (PublicKey = nil) then
    exit;
  result := CanVerify(self, cuDigitalSignature, false, IgnoreError, TimeUtc);
  if result = cvValidSigned then
    if fPublicKey.Verify(Algorithm, Data, Sig, DataLen, SigLen) then
      if IsSelfSigned then
        result := cvValidSelfSigned
      else
        result := cvValidSigned
    else
      result := cvInvalidSignature;
end;

function TX509.PublicKey: ICryptPublicKey;
var
  cka: TCryptKeyAlgo;
begin
  result := nil;
  if self = nil then
    exit;
  result := fPublicKey;
  if (result <> nil) or
     (Signed.SubjectPublicKey = '') or
     (Signed.SubjectPublicKeyAlgorithm = xkaNone) or
     (CryptPublicKey[XKA_TO_CKA[Signed.SubjectPublicKeyAlgorithm]] = nil) then
    exit; // e.g. xkaEcc384 with no OpenSSL
  fSafe.Lock;
  try
    if fPublicKey = nil then
    begin
      cka := XKA_TO_CKA[Signed.SubjectPublicKeyAlgorithm];
      fPublicKey := CryptPublicKey[cka].Create;
      if fPublicKey.Load(cka, Signed.SubjectPublicKey) then
        result := fPublicKey
      else
        fPublicKey := nil;
    end;
  finally
    fSafe.UnLock;
  end;
end;

procedure TX509.ToParsedInfo(out Info: TX509Parsed);
begin
  Info.Serial          := SerialNumber;
  Info.SubjectDN       := SubjectDN;
  Info.IssuerDN        := IssuerDN;
  Info.SubjectID       := Extension[xeSubjectKeyIdentifier];
  Info.IssuerID        := Extension[xeAuthorityKeyIdentifier];
  Info.SubjectAltNames := StringReplaceAll(
    Extension[xeSubjectAlternativeName], ',', ', '); // more human friendly
  Info.SigAlg          := XSA_TXT[SignatureAlgorithm];
  Info.PubAlg          := GetSubjectPublicKeyAlgorithm;
  Info.Usage           := Usages;
  Info.NotBefore       := NotBefore;
  Info.NotAfter        := NotAfter;
  Info.PubKey          := Signed.SubjectPublicKey;
  Info.PeerInfo        := ParsedToText(Info); // should be the last
end;

function TX509.SaveToDer: TCertDer;
begin
  if fCachedDer = '' then
    ComputeCachedDer;
  result := fCachedDer;
end;

function TX509.SaveToPem: TCertPem;
begin
  result := DerToPem(SaveToDer, pemCertificate);
end;

function TX509.GetIssuerDN: RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
    result := Signed.Issuer.AsDNText;
end;

function TX509.GetSubjectDN: RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
    result := Signed.Subject.AsDNText;
end;

function TX509.GetSubjectPublicKeyAlgorithm: RawUtf8;
begin
  FormatUtf8('%-bit %', [Signed.SubjectPublicKeyBits,
    XKA_TXT[Signed.SubjectPublicKeyAlgorithm]], result);
end;

procedure TX509.AfterLoaded;
begin
  ToHumanHex(Signed.SerialNumberHex, pointer(Signed.SerialNumber), length(Signed.SerialNumber));
  if XKA_TO_CKA[Signed.SubjectPublicKeyAlgorithm] in CKA_MLKEM + CKA_MLDSA then
    Signed.SubjectPublicKeyBits := length(Signed.SubjectPublicKey) * 8
  else
    Signed.SubjectPublicKeyBits := X509PubKeyBits(Signed.SubjectPublicKey);
  if (fCachedDer = '') and
     (SignatureValue <> '') then // not possible yet (e.g. after LoadFromCsr)
    ComputeCachedDer;
  if Signed.fRawSubjectKeyIdentifier = '' then // e.g. after Generate + ComputeCacheDer
    HumanHexToBin(Signed.Extension[xeSubjectKeyIdentifier], Signed.fRawSubjectKeyIdentifier);
  if Signed.fRawAuthorityKeyIdentifier = '' then
    HumanHexToBin(Signed.Extension[xeAuthorityKeyIdentifier], Signed.fRawAuthorityKeyIdentifier);
  // a self-issued KEM certificate (same DN) is never self-signed
  fIsSelfSigned := not (XKA_TO_CKA[Signed.SubjectPublicKeyAlgorithm] in CKA_MLKEM) and
                   (Signed.Issuer.CompareCanonical(Signed.Subject) = 0);
  fIsRevokedTag := 0;
  fLastVerifyAuthPublicKey := '';
end;

procedure TX509.ComputeCachedDer;
begin
  if (SignatureAlgorithm = xsaNone) or
     (SignatureValue = '') then
    EX509.RaiseU('TX509.ToDer with no previous Sign() call');
  fSafe.Lock;
  try
    if fCachedDer = '' then
    begin
      Finalize(fCachedHash);
      fCachedPeerInfo := '';
      fCachedExtensions := nil;
      fCachedDer := Asn(ASN1_SEQ, [
                      Signed.ToDer,
                      XsaToSeq(SignatureAlgorithm),
                      AsnBitStr(SignatureValue)
                    ]);
    end;
    AfterLoaded;
  finally
    fSafe.UnLock;
  end;
end;

procedure TX509.ComputeCachedPeerInfo;
var
  info: TX509Parsed;
begin
  ToParsedInfo(info);
  fCachedPeerInfo := info.PeerInfo;
end;

procedure TX509.ComputeCachedExtensions;
var
  xe: TXExtension;
begin
  fCachedExtensions := Signed.ExtensionOther;
  for xe := succ(xeNone) to high(xe) do
    if (xe <> xeNetscapeComment) and
       (Signed.ExtensionRaw[xe] <> '') then
      AddCustomExts(fCachedExtensions, XE_OID_ASN[xe],
        Signed.ExtensionRaw[xe], Signed.ExtensionCritical[xe]);
end;

procedure TX509.ComputeCachedHash(algo: THashAlgo);
var
  tmp: RawUtf8;
begin
  tmp := HashFull(algo, SaveToDer); // SaveToDer should be done outside the lock
  fSafe.Lock;
  try
    fCachedHash[algo] := tmp;
  finally
    fSafe.UnLock;
  end;
end;

function TX509.LoadFromDer(const der: TCertDer): boolean;
var
  pos: integer;
  tbs, oid, oid2: RawByteString;
begin
  Clear;
  fCachedDer := der;
  pos := 1;
  result := (der <> '') and
            (AsnNext(pos, der) = ASN1_SEQ) and
            (AsnNextRaw(pos, der, tbs, {includeheader=}true) = ASN1_SEQ) and
            Signed.FromDer(tbs) and
            AsnNextAlgoOid(pos, der, oid, oid2) and
            OidToXsa(oid, fSignatureAlgorithm) and
            (AsnNextRaw(pos, der, fSignatureValue) = ASN1_BITSTR) and
            (fSignatureAlgorithm = Signed.Signature);
  if result then
    AfterLoaded
  else
    Clear;
end;

function TX509.LoadFromPem(const pem: TCertPem): boolean;
begin
  result := LoadFromDer(PemToDer(pem));
end;

// read an entire TLV while keeping the parent bounds and original signed bytes
function X509NextDer(var inp: TAsnBuffer; out buf: TAsnBuffer;
  var der: RawByteString): integer;
var
  p: pointer;
  len: PtrInt;
begin
  p := inp.Data;
  len := inp.Len;
  result := AsnNextDer(inp, buf);
  if inp.Len < len then
    FastSetRawByteString(der, p, len - inp.Len)
  else
    FastAssignNew(der);
end;

function CsrOidEquals(const oid: TAsnBuffer; const bin: RawByteString): boolean;
begin
  result := (oid.Len = length(bin)) and
            CompareMemSmall(oid.Data, pointer(bin), oid.Len);
end;

// parse PKCS#10 attributes independently of order; both known attributes
// are single-valued and MUST NOT be duplicated
function CsrAttributes(var attrs: TAsnBuffer;
  out exts, issuerSerial, embedded: RawByteString): boolean;
var
  attr, oid, vals, val, statement, identifier, name, serial: TAsnBuffer;
  len: PtrInt;
begin
  result := false;
  while attrs.Len > 0 do
  begin
    if (AsnNextDer(attrs, attr) <> ASN1_SEQ) or
       (AsnNextDer(attr, oid) <> ASN1_OBJID) or
       (oid.Len = 0) or
       (AsnNextDer(attr, vals) <> ASN1_SETOF) or
       (attr.Len <> 0) or
       (vals.Len = 0) then
      exit;
    if CsrOidEquals(oid, PKCS9_EXTREQ_ASN) then
    begin
      if (exts <> '') or
         (X509NextDer(vals, val, exts) <> ASN1_SEQ) or
         (vals.Len <> 0) then
        exit;
    end
    else if CsrOidEquals(oid, STATEMENT_OF_POSSESSION_ASN) then
    begin
      if (issuerSerial <> '') or
         (AsnNextDer(vals, statement) <> ASN1_SEQ) or
         (vals.Len <> 0) or
         (X509NextDer(statement, identifier, issuerSerial) <> ASN1_SEQ) or
         (AsnNextDer(identifier, name) <> ASN1_SEQ) or
         (AsnNextDer(identifier, serial) <> ASN1_INT) or
         (serial.Len = 0) or
         (identifier.Len <> 0) then
        exit;
      if statement.Len <> 0 then
        if (X509NextDer(statement, val, embedded) <> ASN1_SEQ) or
           (statement.Len <> 0) then
          exit;
    end
    else // ignore unknown attributes, but require structurally valid values
      while vals.Len <> 0 do
      begin
        len := vals.Len;
        AsnNextDer(vals, val);
        if vals.Len >= len then
          exit;
      end;
  end;
  result := true;
end;

// common structural parser: does not authenticate the request on its own
function CsrParse(x: TX509; const Csr: RawByteString; kem: boolean;
  out nfo, sig, identifier, embedded: RawByteString;
  out xsa: TXSignatureAlgorithm): boolean;
var
  inp, root, info, spki, alg, bits, val, attrs: TAsnBuffer;
  der, raw, pk, sa, oid, oid2, exts: RawByteString;
  pos: integer;
  cka: TCryptKeyAlgo;
begin
  result := false;
  der := PemToDer(Csr);
  inp.Data := pointer(der);
  inp.Len := length(der);
  if (AsnNextDer(inp, root) <> ASN1_SEQ) or
     (inp.Len <> 0) or
     (X509NextDer(root, info, nfo) <> ASN1_SEQ) or
     (AsnNextDer(info, val) <> ASN1_INT) or
     (val.Len <> 1) or
     (PByte(val.Data)^ <> 0) or
     (X509NextDer(info, val, raw) <> ASN1_SEQ) or
     not x.Signed.Subject.FromAsn(raw) or
     (X509NextDer(info, spki, pk) <> ASN1_SEQ) or
     (X509NextDer(spki, alg, raw) <> ASN1_SEQ) or
     (AsnNextDer(spki, bits) <> ASN1_BITSTR) or
     (bits.Len = 0) or
     (PAnsiChar(bits.Data)[-1] <> #0) or
     (spki.Len <> 0) then
    exit;
  pos := 1;
  if not AsnNextAlgoOid(pos, raw, oid, oid2, {subjectkey=}true) or
     not OidToXka(oid, oid2, x.Signed.SubjectPublicKeyAlgorithm) then
    exit;
  cka := XKA_TO_CKA[x.Signed.SubjectPublicKeyAlgorithm];
  if (cka in CKA_MLKEM) <> kem then
    exit;
  FastSetRawByteString(x.Signed.SubjectPublicKey, bits.Data, bits.Len);
  if kem and
     ((bits.Len <> MLKEM_PUBSIZE[cka]) or
      (SeqToEccPubKey(cka, pk) <> x.Signed.SubjectPublicKey)) then
    exit;
  // support older ordinary CSRs omitting the attributes field altogether
  if info.Len <> 0 then
    if (AsnNextDer(info, attrs) <> ASN1_CTC0) or
       (info.Len <> 0) or
       not CsrAttributes(attrs, exts, identifier, embedded) then
      exit;
  if (identifier <> '') <> kem then
    exit; // never treat a possession statement as ordinary proof of possession
  if (X509NextDer(root, alg, sa) <> ASN1_SEQ) or
     (AsnNextDer(root, bits) <> ASN1_BITSTR) or
     (bits.Len = 0) or
     (PAnsiChar(bits.Data)[-1] <> #0) or
     (root.Len <> 0) then
    exit;
  pos := 1;
  if not AsnNextAlgoOid(pos, sa, oid, oid2) or
     not OidToXsa(oid, xsa) then
    exit;
  // only advertise/accept signature parameters supported by our KEM CSR
  // profile (in particular, never silently ignore RSA-PSS parameters)
  if kem and
     ((xsa in [xsaSha256RsaPss .. xsaSha512RsaPss]) or
      ((sa <> XsaToSeq(xsa)) and
       not ((xsa in [xsaSha256Rsa .. xsaSha512Rsa]) and
            (sa = XSA_SEQ_ASN[xsa])))) then
    exit;
  FastSetRawByteString(sig, bits.Data, bits.Len);
  if exts <> '' then
  begin
    if not X509ExtensionsValid(exts, kem) then
      exit;
    pos := 1;
    if AsnNext(pos, exts) <> ASN1_SEQ then
      exit;
    x.Signed.AddNextExtensions(pos, exts);
  end;
  if kem and
     ((x.Signed.ExtensionRaw[xeKeyUsage] <> '') and
      (x.Signed.KeyUsages <> [xuKeyEncipherment])) then
    exit;
  result := x.PublicKey <> nil;
end;

function X509KemCsrSigner(const Csr: RawByteString;
  out IssuerSerial, EmbeddedCert: RawByteString): boolean;
var
  x: TX509;
  nfo, sig: RawByteString;
  xsa: TXSignatureAlgorithm;
begin
  x := TX509.Create;
  try
    result := CsrParse(x, Csr, true, nfo, sig, IssuerSerial, EmbeddedCert, xsa);
    if not result then
    begin
      IssuerSerial := '';
      EmbeddedCert := '';
    end;
  finally
    x.Free;
  end;
end;

function TX509.LoadFromCsr(const Csr: RawByteString): boolean;
var
  nfo, sig, identifier, embedded: RawByteString;
  xsa: TXSignatureAlgorithm;
begin
  result := false;
  if self = nil then
    exit;
  Clear;
  try
    if CsrParse(self, Csr, false, nfo, sig, identifier, embedded, xsa) and
       fPublicKey.Verify(XSA_TO_CAA[xsa], nfo, sig) then
    begin
      AfterLoaded;
      result := true;
    end;
  finally
    if not result then
      Clear;
  end;
end;

// issuerAndSerialNumber as used by RFC 9883 and CMS
function X509IssuerSerial(x: TX509): RawByteString;
begin
  result := Asn(ASN1_SEQ, [
              x.Signed.Issuer.ToBinary,
              AsnTyped(x.Signed.SerialNumber, ASN1_INT)]);
end;

function CsrSigningUsage(x: TX509; out usage: TCryptCertUsage): boolean;
begin
  result := true;
  if xuDigitalsignature in x.Signed.KeyUsages then
    usage := cuDigitalSignature
  else if xuNonRepudiation in x.Signed.KeyUsages then
    usage := cuNonRepudiation
  else
    result := false; // no implicit "all usages" for RFC 9883
end;

function CsrSignatureValid(x: TX509; xsa: TXSignatureAlgorithm;
  const nfo, sig: RawByteString): boolean;
var
  cka, alg: TCryptKeyAlgo;
begin
  cka := XKA_TO_CKA[x.Signed.SubjectPublicKeyAlgorithm];
  alg := CAA_CKA[XSA_TO_CAA[xsa]];
  // the generic OpenSSL key Verify() does not enforce PSS padding/salt
  // parameters for all RSA key types: do not advertise PSS in this profile yet
  result := not (xsa in [xsaNone, xsaSha256RsaPss .. xsaSha512RsaPss]) and
            (cka = alg) and
            (x.PublicKey <> nil) and
            x.fPublicKey.Verify(XSA_TO_CAA[xsa], nfo, sig);
end;

// return the actual authenticated signer, also needed by the issuing CA
function CsrVerifyKem(x: TX509; const Csr: RawByteString;
  const Signer: ICryptCert; const Trust: ICryptStore): ICryptCert;
var
  nfo, sig, identifier, embedded, der: RawByteString;
  xsa: TXSignatureAlgorithm;
  auth: TX509;
  cert: ICryptCert;
  usage: TCryptCertUsage;
begin
  result := nil;
  x.Clear;
  if Trust = nil then
    exit;
  auth := TX509.Create;
  try
    if not CsrParse(x, Csr, true, nfo, sig, identifier, embedded, xsa) then
      exit;
    if Signer <> nil then
      der := Signer.Save
    else
      der := embedded;
    if not AsnDecChunk(der) or
       ((embedded <> '') and (embedded <> der)) or
       not auth.LoadFromDer(der) or
       (X509IssuerSerial(auth) <> identifier) or
       not CsrSigningUsage(auth, usage) or
       not auth.Signed.IsValidDate or
       (x.Signed.Subject.CompareBinary(auth.Signed.Subject) <> 0) or
       ((x.Signed.ExtensionRaw[xeSubjectAlternativeName] <> '') and
        (x.Signed.ExtensionRaw[xeSubjectAlternativeName] <>
         auth.Signed.ExtensionRaw[xeSubjectAlternativeName])) then
      exit;
    // use the store's own engine, without adding the untrusted certificate
    if Trust.Cache = nil then
      exit;
    cert := Trust.Cache.Load(der);
    if (cert = nil) or
       not (Trust.IsValid(cert) in CV_VALIDSIGN) or
       not CsrSignatureValid(auth, xsa, nfo, sig) then
      exit;
    x.AfterLoaded;
    result := cert;
  finally
    auth.Free;
    if result = nil then
      x.Clear;
  end;
end;

function TX509.LoadFromKemCsr(const Csr: RawByteString; const Signer: ICryptCert;
  const Trust: ICryptStore): boolean;
begin
  result := (self <> nil) and
            (CsrVerifyKem(self, Csr, Signer, Trust) <> nil);
end;

function TX509.FingerPrint(algo: THashAlgo): RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
  begin
    result := fCachedHash[algo];
    if result <> '' then
      exit;
    ComputeCachedHash(algo);
    result := fCachedHash[algo];
  end;
end;

function TX509.FingerPrintCompare(const Value: RawUtf8; Algo: THashAlgo): integer;
begin
  if fCachedHash[Algo] = '' then
    ComputeCachedHash(Algo);
  result := HumanHexCompare(pointer(fCachedHash[Algo]), pointer(Value));
end;

function TX509.FingerPrintCompare(Another: TX509; Algo: THashAlgo): integer;
begin
  if Another <> nil then
  begin
    if Another.fCachedHash[Algo] = '' then
      Another.ComputeCachedHash(Algo);
    result := FingerPrintCompare(Another.fCachedHash[algo], Algo);
  end
  else
    result := 1;
end;

function TX509.IsAuthorizedBy(Authority: TX509): boolean;
begin
  result := // ensure both certificates are not void
            (self <> nil) and
            (Authority <> nil) and
            (Authority.Signed.SubjectPublicKey <> '') and
            // ensure AKI (if set) is Authority SKI - first since faster
            Signed.CompareAuthority(Authority.Signed.fRawSubjectKeyIdentifier) and
            // ensure IssuerDN matches Authority.SubjectDN after normalization
            (Signed.Issuer.CompareCanonical(Authority.Signed.Subject) = 0);
end;

function TX509.Compare(Another: TX509; Method: TCryptCertComparer): integer;
begin
  // no memory allocation occurs during this comparison
  if self <> nil then
    if Another <> nil then
      case Method of
        ccmSerialNumber:
          result := SortDynArrayRawByteString(
                      Signed.SerialNumber, Another.Signed.SerialNumber);
        ccmSubjectName:
          result := Signed.Subject.CompareCanonical(Another.Signed.Subject);
        ccmIssuerName:
          result := Signed.Issuer.CompareCanonical(Another.Signed.Issuer);
        ccmSubjectCN:
          result := SortDynArrayAnsiString(
                      Signed.Subject.Name[xaCN], Another.Signed.Subject.Name[xaCN]);
        ccmIssuerCN:
          result := SortDynArrayAnsiString(
                      Signed.Issuer.Name[xaCN], Another.Signed.Issuer.Name[xaCN]);
        ccmSubjectKey:
          result := SortDynArrayRawByteString(
                      Signed.ExtensionRaw[xeSubjectKeyIdentifier],
                      Another.Signed.ExtensionRaw[xeSubjectKeyIdentifier]);
        ccmAuthorityKey:
          result := SortDynArrayRawByteString(
                      Signed.ExtensionRaw[xeAuthorityKeyIdentifier],
                      Another.Signed.ExtensionRaw[xeAuthorityKeyIdentifier]);
        ccmSubjectAltName:
          result := SortDynArrayAnsiString(
                      Signed.Extension[xeSubjectAlternativeName],
                      Another.Signed.Extension[xeSubjectAlternativeName]);
        ccmIssuerAltName:
          result := SortDynArrayAnsiString(
                      Signed.Extension[xeIssuerAlternativeName],
                      Another.Signed.Extension[xeIssuerAlternativeName]);
        ccmUsage:
          result := word(Signed.CertUsages) - word(Another.Signed.CertUsages);
        ccmBinary: // fCachedDer should have been set by AfterLoaded
          result := SortDynArrayRawByteString(fCachedDer, Another.fCachedDer);
        ccmSha1:
          result := FingerPrintCompare(Another, hfSHA1);
        ccmSha256:
          result := FingerPrintCompare(Another, hfSHA256);
        ccmIssuedBy:
          result := SortDynArrayAnsiString(
                      Signed.fRawAuthorityKeyIdentifier,
                      Another.Signed.fRawSubjectKeyIdentifier);
      else
        result := ComparePointer(self, Another); // e.g. ccmInstance
      end
    else
      result := 1
  else if Another = nil then
    result := 0
  else
    result := -1;
end;

function TX509.SignatureSecurityBits: integer;
begin
  if (self <> nil) and
     (SignatureAlgorithm <> xsaNone) then
    result := GetSignatureSecurityBits(
      XSA_TO_CAA[SignatureAlgorithm], length(SignatureValue))
  else
    result := 0;
end;

function TX509.SubjectAlternativeNames: TRawUtf8DynArray;
begin
  if self = nil then
    result := nil
  else
    result := Signed.ExtensionArray(xeSubjectAlternativeName);
end;

function TX509.IssuerAlternativeNames: TRawUtf8DynArray;
begin
  if self = nil then
    result := nil
  else
    result := Signed.ExtensionArray(xeIssuerAlternativeName);
end;

function TX509.PeerInfo: RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
  begin
    if fCachedPeerInfo = '' then
      ComputeCachedPeerInfo;
    result := fCachedPeerInfo;
  end;
end;

function TX509.HasUsage(const usage: TCryptCertUsage): boolean;
begin
  if self <> nil then
    result := HasCertUsage(usage, Signed.CertUsages)
  else
    result := false;
end;

function TX509.GetExtensions: TCryptCustomExts;
begin
  result := nil;
  if self = nil then
    exit;
  if fCachedExtensions = nil then
    ComputeCachedExtensions;
  result := fCachedExtensions;
end;

procedure TX509.AfterModified;
begin
  fSafe.Lock;
  try
    fCachedDer := '';
    Finalize(fCachedHash);
    fCachedPeerInfo := '';
    fCachedExtensions := nil;
    fLastVerifyAuthPublicKey := '';
    fSignatureValue := '';
  finally
    fSafe.UnLock;
  end;
  Signed.AfterModified;
end;

class function TX509.HashForChannelBinding(const Cert: RawByteString): RawByteString;
var
  der: TCertDer;
  x: TX509;
  size: PtrInt;
  dig: THash512Rec;
begin
  FastAssignNew(result);
  der := PemToCert(Cert);
  if der = '' then
    der := Cert;  // assume a DER was specified
  if not AsnDecChunk(Cert) then // basic input validation
    exit;
  x := TX509.Create;
  try
    if not x.LoadFromDer(Der) or
       (x.SignatureAlgorithm = xsaNone) then
      exit;
    size := mormot.crypt.secure.HashForChannelBinding(der,
      HASH_TXT[XSA_TO_HF[x.SignatureAlgorithm]], dig);
    if size <> 0 then
      FastSetRawByteString(result, @dig, size);
  finally
    x.Free;
  end;
end;


{ **************** X.509 Certificate Revocation List (CRL) }

{ TXCrlRevokedCert }

function TXCrlRevokedCert.ToDer: TAsnObject;
var
  ext: RawByteString;
begin
  if not (ReasonCode in [crrUnspecified, crrNotRevoked]) then
    ext := Asn(ASN1_SEQ, [
             AsnOid(ASN1_OID_X509_CRL_REASON),
             AsnOctStr(AsnEnum(ord(ReasonCode)))
           ]);
  if InvalidityDate <> 0 then
    Append(ext, Asn(ASN1_SEQ, [
                  AsnOid(ASN1_OID_X509_CRL_INVDATE),
                  AsnOctStr(AsnTime(InvalidityDate))
                ]));
  if CertificateIssuerDN <> '' then
    Append(ext, Asn(ASN1_SEQ, [
                  AsnOid(ASN1_OID_X509_CRL_ISSUER),
                  AsnOctStr(AsnTyped(CertificateIssuerDN, ASN1_CTX2))
                ]));
  if ext <> '' then
    ext := AsnSeq(ext);
  result := Asn(ASN1_SEQ, [
              Asn(ASN1_INT, [SerialNumber]),
              AsnTime(RevocationDate),
              ext
            ]);
end;

function TXCrlRevokedCert.FromDer(const der: TCertDer): boolean;
var
  pos, extpos, vpos, vint: integer;
  ext, v, dn: RawByteString;
  oid: RawUtf8;
begin
  result := false;
  pos := 1;
  if (AsnNextRaw(pos, der, SerialNumber) <> ASN1_INT) or
     not AsnNextTime(pos, der, RevocationDate) then
    exit;
  extpos := 1;
  if AsnNextRaw(pos, der, ext) = ASN1_SEQ then
    while (AsnNext(extpos, ext) = ASN1_SEQ) and
          (AsnNext(extpos, ext, @oid) = ASN1_OBJID) and
          (AsnNextRaw(extpos, ext, v) = ASN1_OCTSTR) do
    begin
      vpos := 1;
      if oid = ASN1_OID_X509_CRL_REASON then
      begin
        if AsnNextInt32(vpos, v, vint) = ASN1_ENUM then
        begin
          ReasonCode := TCryptCertRevocationReason(vint);
          if (ReasonCode > high(TCryptCertRevocationReason)) or
             (ReasonCode = crrNotRevoked) then
            ReasonCode := crrUnspecified;
        end;
      end
      else if oid = ASN1_OID_X509_CRL_INVDATE then
        AsnNextTime(vpos, v, InvalidityDate)
      else if oid = ASN1_OID_X509_CRL_ISSUER then
        if AsnNextRaw(vpos, v, dn) = ASN1_CTX2 then
        begin
          EnsureRawUtf8(dn);
          CertificateIssuerDN := dn;
        end;
    end;
  result := true;
end;


{ TXTbsCertList }

procedure TXTbsCertList.Clear;
begin
  Finalize(self);
  FillCharFast(self, SizeOf(self), 0);
end;

function TXTbsCertList.FindRevoked(const RawSerialNumber: RawByteString): PXCrlRevokedCert;
var
  n: integer;
begin
  result := pointer(Revoked);
  if result = nil then
    exit;
  n := PDALen(PAnsiChar(result) - _DALEN)^ + _DAOFF;
  repeat
    if SortDynArrayRawByteString(result^.SerialNumber, RawSerialNumber) = 0 then
      exit;
    dec(n);
    if n = 0 then
      break;
    inc(result);
  until false;
  result := nil;
end;

procedure AddCrlExt(var result: TAsnObject; xce: TXCrlExtension;
  const value: RawByteString);
begin
  AddExt(result, XCE_OID_ASN[xce], value, {critical=}false);
end;

function TXTbsCertList.ToDer: TAsnObject;
var
  nextup, rev, ext: RawByteString;
  i: PtrInt;
begin
  result := fCachedDer;
  if result <> '' then
    exit;
  // optional nextUpdate time
  if NextUpdate <> 0 then
    nextup := AsnTime(NextUpdate);
  // compute the revoked certificate(s) sequence content
  for i := 0 to length(Revoked) - 1 do
    Append(rev, Revoked[i].ToDer);
  // export known extensions - no ExtensionRaw[] support yet
  if Extension[xceAuthorityKeyIdentifier] <> '' then
    AddCrlExt(ext, xceAuthorityKeyIdentifier,
      AsnSeq(
        AsnTyped(HumanHexToBin(Extension[xceAuthorityKeyIdentifier]), ASN1_CTX0)
        ));
  if Extension[xceIssuerAlternativeName] <> '' then
    AddExtCsv(ext, XCE_OID_ASN[xceIssuerAlternativeName],
      pointer(Extension[xceIssuerAlternativeName]),
      {critical=}false, {checkip=}true);
  if Extension[xceCrlNumber] <> '' then
    AddCrlExt(ext, xceCrlNumber,
      Asn(GetInt64(pointer(Extension[xceCrlNumber])))); // 63-bit resolution
  if ext <> '' then
    ext := AsnTyped(AsnSeq(ext), ASN1_CTC0);
  // generate the whole CRL DER content
  result := Asn(ASN1_SEQ, [
              Asn(1),  // write X.509 CRL version 2, including extensions
              XsaToSeq(Signature),
              Issuer.ToBinary,
              AsnTime(ThisUpdate),
              nextup,
              AsnSeq(rev),
              ext
            ]);
  fCachedDer := result;
end;

function TXTbsCertList.FromDer(const der: TCertDer): boolean;
var
  pos, posv, vt, nrev: integer;
  v64: QWord;
  oid, oid2, v, rev, ext: RawByteString;
  u: RawUtf8;
  xce: TXCrlExtension;
begin
  fCachedDer := der;
  result := false;
  // decode main CRL fields
  pos := 1;
  if AsnNext(pos, der) <> ASN1_SEQ then
    exit;
  Version := AsnNextInteger(pos, der, vt) + 1;
  if (vt <> ASN1_INT) or
     not (Version in [1..2]) or
     not AsnNextAlgoOid(pos, der, oid, oid2) or
     ((oid <> '') and // allow fUnsignedCrl
      not OidToXsa(oid, Signature)) or
     not Issuer.FromAsnNext(pos, der) or
     not AsnNextTime(pos, der, ThisUpdate) or
     (pos > length(der)) or
     ((ord(der[pos]) in [ASN1_UTCTIME, ASN1_GENTIME]) and // optional
       not AsnNextTime(pos, der, NextUpdate)) then
    exit;
  if ((pos <= length(der))) and
     (ord(der[pos]) = ASN1_SEQ) then // revokedCertificates SEQ is optional
  begin
    if AsnNextRaw(pos, der, v) <> ASN1_SEQ then
      exit;
    if v <> '' then
    begin
      // retrieve the revoked certificates list
      SetLength(Revoked, 8);
      nrev := 0;
      posv := 1;
      while (AsnNextRaw(posv, v, rev) = ASN1_SEQ) and
            Revoked[nrev].FromDer(rev) do
      begin
        inc(nrev);
        if nrev = length(Revoked) then
          SetLength(Revoked, NextGrow(nrev));
      end;
      if nrev = 0 then
        Revoked := nil
      else
        DynArrayFakeLength(Revoked, nrev);
    end;
  end;
  // parse X.509 CRL version 2 extensions (also optional)
  if (Version >= 2) and
     (AsnNext(pos, der) = ASN1_CTC0) then
    if AsnNext(pos, der) <> ASN1_SEQ then
      exit
    else
      while (AsnNext(pos, der) = ASN1_SEQ) and
            (AsnNextRaw(pos, der, oid) = ASN1_OBJID) and
            (AsnNextRaw(pos, der, v) = ASN1_OCTSTR) do
      begin
        xce := OidToXce(oid);
        if xce = xceNone then
          continue;
        ExtensionRaw[xce] := v;
        posv := 1;
        case xce of
          xceAuthorityKeyIdentifier:
            if (AsnNext(posv, v) = ASN1_SEQ) and
               (AsnNextRaw(posv, v, ext) = ASN1_CTX0) then
            begin
              RawAuthorityKeyIdentifier := ext;
              ToHumanHex(Extension[xceAuthorityKeyIdentifier],
                pointer(ext), length(ext));
            end; // ASN1_CTX1:GeneralNames ASN1_CTX2:Serial in ExtensionRaw[]
          xceIssuerAlternativeName:
            if AsnNext(posv, v) = ASN1_SEQ then
              while AsnNextGeneralName(posv, v, u) do
                if u <> '' then
                  AddToCsv(u, Extension[xceIssuerAlternativeName]);
          xceCrlNumber:
            begin
              v64 := AsnNextInteger(posv, v, vt);
              if vt = ASN1_INT then
                UInt64ToUtf8(v64, Extension[xceCrlNumber]);
              // any number > 63-bit should use ExtensionRaw[xceCrlNumber]
            end;
        end;
      end;
  result := true;
end;


{ TX509Crl }

function TX509Crl.GetIssuerDN: RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
    result := Signed.Issuer.AsDNText;
end;

function TX509Crl.GetCrlNumber: QWord;
begin
  if fCrlNumber = 0 then // simple cache
    SetQWord(pointer(Signed.Extension[xceCrlNumber]), fCrlNumber);
  result := fCrlNumber;
end;

procedure TX509Crl.SetCrlNumber(Value: QWord);
begin
  if (self = nil) and
     (Value <> fCrlNumber) then
     exit;
  fCrlNumber := Value;
  UInt64ToUtf8(Value, Signed.Extension[xceCrlNumber]);
end;

procedure TX509Crl.Clear;
begin
  Signed.Clear;
  fCachedDer := '';
  fSignatureAlgorithm := xsaNone;
  fSignatureValue := '';
  fCrlNumber := 0;
end;

function TX509Crl.AddRevocation(const Serial: RawUtf8;
  Reason: TCryptCertRevocationReason; ValidDays: integer;
  Date: TDateTime; CertIssuerDN: RawUtf8): boolean;
var
  n: PtrInt;
  next: TDateTime;
  sn: RawByteString;
begin
  result := false;
  if (self = nil) or
     (Reason = crrNotRevoked) or
     not HumanHexToBin(Serial, sn) then
    exit;
  AfterModified;
  if Date = 0 then
    Date := NowUtc;
  Signed.Version := 2;
  if Signed.ThisUpdate = 0 then
    Signed.ThisUpdate := Date;
  if ValidDays > 0 then
  begin
    next := Date + ValidDays;
    if (Signed.NextUpdate = 0) or
       (Signed.NextUpdate > next) then
      Signed.NextUpdate := next;
  end;
  n := length(Signed.Revoked);
  SetLength(Signed.Revoked, n + 1);
  with Signed.Revoked[n] do
  begin
    SerialNumber := sn;
    RevocationDate := Date;
    ReasonCode := Reason;
    InvalidityDate := Date;
    CertificateIssuerDN := CertIssuerDN;
  end;
  result := true;
end;

function TX509Crl.SaveToDer: TCertDer;
begin
  if fCachedDer = '' then
    fCachedDer := Asn(ASN1_SEQ, [
                    Signed.ToDer,
                    XsaToSeq(SignatureAlgorithm),
                    AsnBitStr(SignatureValue)
                  ]);
  result := fCachedDer;
end;

function TX509Crl.SaveToPem: TCertPem;
begin
  result := DerToPem(SaveToDer, pemCrl);
end;

function TX509Crl.LoadFromDer(const der: TCertDer): boolean;
var
  pos: integer;
  tbs, oid, oid2: RawByteString;
begin
  Clear;
  fCachedDer := der;
  pos := 1;
  result := (der <> '') and
            (AsnNext(pos, der) = ASN1_SEQ) and
            (AsnNextRaw(pos, der, tbs, {includeheader=}true) = ASN1_SEQ) and
            Signed.FromDer(tbs) and
            AsnNextAlgoOid(pos, der, oid, oid2) and
            ((oid = '') or // allow fUnsignedCrl
             OidToXsa(oid, fSignatureAlgorithm)) and
            (AsnNextRaw(pos, der, fSignatureValue) = ASN1_BITSTR) and
            (fSignatureAlgorithm = Signed.Signature);
end;

function TX509Crl.LoadFromPem(const pem: TCertPem): boolean;
begin
  result := LoadFromDer(PemToDer(pem));
end;

procedure TX509Crl.AfterModified;
begin
  fCachedDer := '';
  Signed.fCachedDer := '';
end;

function TX509Crl.IsValidDate(TimeUtc: TDateTime): boolean;
begin
  result := IsCertValidDate(TimeUtc, Signed.NextUpdate, Signed.ThisUpdate);
end;

function TX509Crl.IsRevoked(const SerialNumber: RawUtf8): TCryptCertRevocationReason;
var
  bin: RawByteString;
  res: PXCrlRevokedCert;
begin
  result := crrNotRevoked;
  if (self = nil) or
     (Signed.Revoked = nil) or
     not HumanHexToBin(SerialNumber, bin) then
    exit;
  res := Signed.FindRevoked(bin);
  if res <> nil then
    result := res^.ReasonCode;
end;

function TX509Crl.Revoked: TRawUtf8DynArray;
var
  i, n: PtrInt;
begin
  if self = nil then
    n := 0
  else
    n := length(Signed.Revoked);
  SetLength(result, n);
  for i := 0 to n - 1 do
    with Signed.Revoked[i] do
      ToHumanHex(result[i], pointer(SerialNumber), length(SerialNumber));
end;

function TX509Crl.Verify(Authority: TX509; IgnoreError: TCryptCertValidities;
  TimeUtc: TDateTime): TCryptCertValidity;
begin
   result := cvBadParameter;
   if (self = nil) or
      (Authority = nil) or
      (PClass(Authority)^ <> TX509) then
     exit;
   result := cvInvalidSignature;
   if (SignatureAlgorithm = xsaNone) or
      (Authority.Signed.SubjectPublicKeyAlgorithm <>
         XSA_TO_XKA[SignatureAlgorithm]) then
     exit;
   result := cvUnknownAuthority;
   if (Authority.Signed.Extension[xeSubjectKeyIdentifier] <>
                 Signed.Extension[xceAuthorityKeyIdentifier]) or
      (Authority.Signed.SubjectPublicKey = '') then
     exit;
   result := CanVerify(
     Authority, cuCrlSign, {selfsigned=}false, IgnoreError, TimeUtc);
   if result = cvValidSigned then
     if (Authority.PublicKey = nil) or
        not Authority.fPublicKey.Verify(XSA_TO_CAA[SignatureAlgorithm],
              Signed.ToDer, SignatureValue) then
       result := cvInvalidSignature;
end;


{ TX509CrlList }

function TX509CrlCompareWithAkid(const A, B): integer;
begin
  // FastLocateSorted() calls fCompare(RawAKI, P[n * fInfo.Cache.ItemSize])
  result := SortDynArrayAnsiString(A, TX509Crl(B).Signed.RawAuthorityKeyIdentifier);
end;

constructor TX509CrlList.Create;
begin
  inherited Create;
  fDA.Init(TypeInfo(TX509CrlObjArray), fList, @fCount);
  fDA.Compare := TX509CrlCompareWithAkid; // FastLocateSorted() search by AKID
end;

destructor TX509CrlList.Destroy;
begin
  inherited Destroy;
  ObjArrayClear(fList, fCount);
end;

procedure TX509CrlList.Add(Crl: TX509Crl);
var
  i: integer; // not PtrInt
begin
  if (Crl = nil) or
     (Crl.Signed.RawAuthorityKeyIdentifier = '') then
  begin
    Crl.Free; // avoid memory leak
    exit;
  end;
  fSafe.WriteLock;
  try
    // use fast O(log(n)) binary search of this AKID
    if fDA.FastLocateSorted(Crl.Signed.RawAuthorityKeyIdentifier, i) then
      // there is already a CRL with this AKID
      if fList[i].CrlNumber < Crl.CrlNumber then
      begin
        fList[i].Free; // replace existing CRL
        fList[i] := Crl;
      end
      else
        Crl.Free // this supplied CRL is older than the existing -> ignore
    else if i >= 0 then
      // add this CRL with its unknown AKID at the expected sorted position
      fDA.FastAddSorted(i, Crl)
    else
      EX509.RaiseUtf8('Inconsistent %.Add order', [self]); // paranoid
  finally
    fSafe.WriteUnLock;
  end;
end;

function TX509CrlList.AddFromDer(const Der: TCertDer): boolean;
var
  crl: TX509Crl;
begin
  result := false;
  crl := TX509Crl.Create;
  try
    if not crl.LoadFromDer(Der) then
      exit;
    Add(crl);
    crl := nil; // will be owned by fList from now on
  finally
    crl.Free;
  end;
  result := true;
end;

function TX509CrlList.AddRevocation(const AuthorityKeyIdentifier,
  Serial: RawUtf8; Reason: TCryptCertRevocationReason; ValidDays: integer;
  Date: TDateTime; CertIssuerDN: RawUtf8): boolean;
var
  i: integer;
  crl: TX509Crl;
  akid: RawByteString;
begin
  result := false;
  if (self = nil) or
     (Serial = '') or
     (Reason = crrNotRevoked) or
     not HumanHexToBin(AuthorityKeyIdentifier, akid) then
    exit;
  fSafe.WriteLock;
  try
    if fDA.FastLocateSorted(akid, i) then
      crl := fList[i]
    else if i >= 0 then
    begin
      crl := TX509Crl.Create;
      crl.Signed.Issuer.Name[xaCN] := Executable.Host;
      crl.Signed.Extension[xceAuthorityKeyIdentifier] := AuthorityKeyIdentifier;
      crl.Signed.RawAuthorityKeyIdentifier := akid; // for internal search
      fDA.FastAddSorted(i, crl);
    end
    else
      EX509.RaiseUtf8('Inconsistent % order', [self]); // paranoid
    result := crl.AddRevocation(Serial, Reason, ValidDays, Date, CertIssuerDN);
    if result then
      crl.CrlNumber := crl.CrlNumber + 1; // ensure in increasing sequence
  finally
    fSafe.WriteUnLock;
  end;
end;

function TX509CrlList.GetRevoked: integer;
var
  i: PtrInt;
begin
  result := 0;
  if (self = nil) or
     (fCount = 0) then
    exit;
  fSafe.ReadLock;
  try
    for i := 0 to fCount - 1 do
      inc(result, length(fList[i].Signed.Revoked));
  finally
    fSafe.ReadUnLock;
  end;
end;

function TX509CrlList.FindByKeyIssuer(const AuthorityKeyIdentifier: RawUtf8): TX509Crl;
var
  akid: RawByteString;
begin
  if HumanHexToBin(AuthorityKeyIdentifier, akid) then
    result := FindByKeyIssuerRaw(akid)
  else
    result := nil;
end;

function TX509CrlList.FindByKeyIssuerRaw(
  const AuthorityKeyIdentifier: RawByteString): TX509Crl;
var
  i: integer;
begin
  result := nil;
  if (self = nil) or
     (fCount = 0) then
    exit;
  fSafe.ReadLock;
  try
    // efficient O(log(n)) binary search of this AKI binary
    if fDA.FastLocateSorted(AuthorityKeyIdentifier, i) then
      result := fList[i]; // Add() should have made this unique per AKID
  finally
    fSafe.ReadUnLock;
  end;
end;

function TX509CrlList.FindByAlternativeName(const DnsName: RawUtf8;
  TimeUtc: TDateTime): TX509CrlObjArray;
var
  p: ^TX509Crl;
  i: integer;
begin
  result := nil;
  if (self = nil) or
     (fCount = 0) or
     (DnsName = '') then
    exit;
  if TimeUtc = 0 then
    TimeUtc := NowUtc;
  fSafe.ReadLock;
  try
    // brute force O(n) linear search
    p := pointer(fList);
    for i := 1 to fCount do
    begin
      if CsvContains(p^.Signed.Extension[xceIssuerAlternativeName],
           DnsName, ',', {casesensitive=}false) and
         p^.IsValidDate(TimeUtc) then
        PtrArrayAdd(result, p^);
      inc(p);
    end;
  finally
    fSafe.ReadUnLock;
  end;
end;

function TX509CrlList.IsRevoked(const AuthorityKeyIdentifier,
  SerialNumber: RawUtf8): TCryptCertRevocationReason;
var
  akid, sn: RawByteString;
begin
  if (self <> nil) and
     (fCount <> 0) and
     HumanHexToBin(AuthorityKeyIdentifier, akid) and
     HumanHexToBin(SerialNumber, sn) then
    result := IsRevokedRaw(akid, sn)
  else
    result := crrNotRevoked;
end;

function TX509CrlList.IsRevokedRaw(const akid, sn: RawByteString): TCryptCertRevocationReason;
var
  i: integer;
  res: PXCrlRevokedCert;
begin
  result := crrNotRevoked;
  if (self = nil) or
     (fCount = 0) or
     (akid = '') or
     (sn = '') then
    exit;
  fSafe.ReadLock; // reentrant multi-read lock
  try
    if not fDA.FastLocateSorted(akid, i) then // inlined FindByKeyIssuerRaw()
      exit;
    res := fList[i].Signed.FindRevoked(sn); // few items O(n) search
    if res <> nil then
      result := res^.ReasonCode;
  finally
    fSafe.ReadUnLock;
  end;
end;

function TX509CrlList.List: TX509CrlObjArray;
begin
  fSafe.ReadLock;
  try
    SetLength(result, fCount);
    MoveFast(pointer(fList)^, pointer(result)^, fCount * SizeOf(TX509Crl));
  finally
    fSafe.ReadUnLock;
  end;
end;

procedure TX509CrlList.SaveToPem(W: TTextWriter; WithExplanatoryText: boolean);
var
  i: PtrInt;
  c: TX509Crl;
begin
  fSafe.ReadLock;
  try
    for i := 0 to fCount - 1 do
    begin
      c := fList[i];
      if WithExplanatoryText then
        // see https://datatracker.ietf.org/doc/html/rfc7468#section-5.2
        W.Add('Issuer: %'#13#10'Validity: from %Z to %Z'#13#10'Signature: %'#13#10,
         [c.IssuerDN, DateTimeToIso8601Short(c.ThisUpdate),
          DateTimeToIso8601Short(c.NextUpdate), XSA_TXT[c.SignatureAlgorithm]]);
      W.AddString(c.SaveToPem);
      W.AddCR;
    end;
  finally
    fSafe.ReadUnLock;
  end;
end;



{ **************** X.509 Private Key Infrastructure (PKI) }

function ComputeSelfSignedCsr(const PrivateKey: ICryptPrivateKey;
  Algorithm: TXSignatureAlgorithm; const Subjects: RawUtf8;
  Usages: TCryptCertUsages; Fields: PCryptCertFields): RawUtf8;
var
  pub, extreq, der, sig: RawByteString;
  caa: TCryptAsymAlgo;
  sub: TXName;
  ext: TXExtensions;
  xu: TXKeyUsages;
  xku: TXExtendedKeyUsages;
begin
  FastAssignNew(result);
  if (PrivateKey = nil) or
     (Algorithm = xsaNone) or
     (PrivateKey.KeyAlgo in CKA_MLKEM) then
    exit;
  // create a new key pair if not supplied
  caa := XSA_TO_CAA[Algorithm];
  if PrivateKey.KeyAlgo <> ckaNone then
    pub := PrivateKey.ToSubjectPublicKey
  else
    pub := PrivateKey.Generate(caa);
  if pub = '' then
    exit;
  // setup the CSR fields
  FillCharFast(sub, SizeOf(sub), 0);
  CertInfoPrepare(sub, ext, Subjects, Fields);
  extreq := CertInfoCompute(Usages, ext, {pathlen=}-1, xu, xku, Fields);
  if extreq <> '' then
    // extensionRequest (PKCS #9 via CRMF)
    extreq := Asn(ASN1_CTC0, [
                Asn(ASN1_SEQ, [
                  AsnOid(ASN1_OID_PKCS9_EXTREQ),
                  Asn(ASN1_SETOF, [
                    AsnSeq(extreq)
                  ])
                ])
              ])
  else
    // empty [0] set seems mandatory - OpenSSL and most libraries include it
    extreq := AsnTyped('', ASN1_CTC0);
  // compute the main CSR body
  der := Asn(ASN1_SEQ, [
           Asn(0), // version
           sub.ToBinary,
           X509PubKeyToDer(PrivateKey.KeyAlgo, pub),
           extreq
         ]);
  // sign and return the whole CSR as PEM, never encode a failed signature
  sig := PrivateKey.Sign(caa, der);
  if sig <> '' then
    result := DerToPem(Asn(ASN1_SEQ, [
                        der,
                        XsaToSeq(Algorithm),
                        AsnBitStr(sig)
                      ]), pemCertificateRequest);
end;


{ RFC 9629 / RFC 9936 CMS ML-KEM AuthEnvelopedData }

const
  CMS_OID_AUTHENV = '1.2.840.113549.1.9.16.1.23';
  CMS_OID_KEMORI  = '1.2.840.113549.1.9.16.13.3';
  CMS_OID_DATA    = '1.2.840.113549.1.7.1';
  CMS_OID_HKDF256 = '1.2.840.113549.1.9.16.3.28';
  CMS_OID_WRAP128 = '2.16.840.1.101.3.4.1.5';
  CMS_OID_WRAP256 = '2.16.840.1.101.3.4.1.45';
  CMS_OID_GCM128  = '2.16.840.1.101.3.4.1.6';
  CMS_OID_GCM256  = '2.16.840.1.101.3.4.1.46';

var
  CMS_AUTHENV, CMS_KEMORI, CMS_DATA, CMS_HKDF256,
  CMS_WRAP128, CMS_WRAP256, CMS_GCM128, CMS_GCM256: TAsnObject;

// RFC 9936 mandatory-to-implement key wrapping profile
function CmsKemWrap(cka: TCryptKeyAlgo; out len: integer): TAsnObject;
begin
  if cka = ckaMlKem512 then
  begin
    len := 16;
    result := CMS_WRAP128;
  end
  else
  begin
    len := 32;
    result := CMS_WRAP256;
  end;
end;

// exact DER comparison of one bounded TLV (including AlgorithmIdentifier params)
function CmsNextMatch(var inp: TAsnBuffer; const der: RawByteString): boolean;
var
  p: pointer;
  len: PtrInt;
  v: TAsnBuffer;
begin
  p := inp.Data;
  len := inp.Len;
  result := (AsnNextDer(inp, v) > 0) and
            (len - inp.Len = length(der)) and
            CompareMem(p, pointer(der), length(der));
end;

function X509CmsKemEncrypt(Recipient: TX509; const Message: RawByteString;
  KeyBits: integer): RawByteString;
var
  cka: TCryptKeyAlgo;
  pk: ICryptPublicKey;
  ct, secret, kek, cek, nonce, cipher, rid, wrap, info, ori, alg, wrapped,
  mac: RawByteString;
  keklen: integer;
  tag: TAesBlock;
  gcm: TAesGcmEngine;
begin
  FastAssignNew(result);
  if (Recipient = nil) or
     not Recipient.HasUsage(cuKeyEncipherment) or
     ((KeyBits <> 128) and (KeyBits <> 256)) or
     (length(Message) > MaxInt - 4096) then
    exit;
  cka := XKA_TO_CKA[Recipient.Signed.SubjectPublicKeyAlgorithm];
  if not (cka in CKA_MLKEM) then
    exit;
  pk := Recipient.PublicKey;
  if (pk = nil) or
     (pk.KeyAlgo <> cka) then
    exit;
  // prefer issuerAndSerialNumber; SKI is also accepted on input
  if Recipient.Signed.SerialNumber = '' then
    exit;
  rid := X509IssuerSerial(Recipient);
  wrap := CmsKemWrap(cka, keklen);
  info := Asn(ASN1_SEQ, [wrap, Asn(keklen)]);
  try
    if not pk.Encapsulate(ct, secret) or
       (length(ct) <> MLKEM_CIPHERSIZE[cka]) or
       (length(secret) <> MLKEM_SECRETSIZE) then
      exit;
    kek := Hkdf(saSha256, secret, '', info, keklen);
    if length(kek) <> keklen then
      exit;
    TAesPrng.Main.FillRandomVar(cek, KeyBits shr 3);
    wrapped := AesKeyWrap(kek, cek);
    if length(wrapped) <> length(cek) + 8 then
      exit;
    TAesPrng.Main.FillRandomVar(nonce, 12);
    FastNewRawByteString(cipher, length(Message));
    if not gcm.FullEncryptAndAuthenticate(pointer(cek)^, KeyBits,
      pointer(nonce), nil, pointer(Message), pointer(cipher),
      length(nonce), 0, length(Message), tag) then
      exit;
    // OtherRecipientInfo [4] IMPLICIT, not an EXPLICIT SEQUENCE
    ori := Asn(ASN1_CTC4, [
             CMS_KEMORI,
             Asn(ASN1_SEQ, [
               Asn(0), rid, CkaToSeq(cka), AsnOctStr(ct), CMS_HKDF256,
               Asn(keklen), wrap, AsnOctStr(wrapped)])]);
    if KeyBits = 128 then
      alg := CMS_GCM128
    else
      alg := CMS_GCM256;
    alg := Asn(ASN1_SEQ, [alg, Asn(ASN1_SEQ, [AsnOctStr(nonce), Asn(16)])]);
    AsnTyped(@tag, SizeOf(tag), ASN1_OCTSTR, mac);
    // ContentInfo containing AuthEnvelopedData: id-data needs no authAttrs
    result := Asn(ASN1_SEQ, [
                CMS_AUTHENV,
                Asn(ASN1_CTC0, [
                  Asn(ASN1_SEQ, [
                    Asn(0),
                    Asn(ASN1_SETOF, [ori]),
                    Asn(ASN1_SEQ, [
                      CMS_DATA, alg, AsnTyped(cipher, ASN1_CTX0)]),
                    mac])])]);
  finally
    FillZero(secret);
    FillZero(kek);
    FillZero(cek);
    FillCharFast(gcm, SizeOf(gcm), 0);
  end;
end;

function X509CmsKemDecrypt(Recipient: TX509; const Key: ICryptPrivateKey;
  const Cms: RawByteString; out Message: RawByteString; KeyBits: integer): boolean;
var
  cka: TCryptKeyAlgo;
  inp, root, env, recips, ori, kri, enc, alg, params, nonce, ct, tag,
  tmp, ukm: TAsnBuffer;
  wrap, kemct, wrapped, info, ukmder, secret, kek, cek, plain: RawByteString;
  keklen, ceklen, taglen, vt: integer;
  gcm: TAesGcmEngine;
begin
  result := false;
  FastAssignNew(Message);
  if (Recipient = nil) or
     (Key = nil) or
     not Recipient.HasUsage(cuKeyEncipherment) or
     (length(Cms) > MaxInt - 4096) then
    exit;
  cka := XKA_TO_CKA[Recipient.Signed.SubjectPublicKeyAlgorithm];
  if not (cka in CKA_MLKEM) or
     (Key.KeyAlgo <> cka) or
     (Key.ToSubjectPublicKey <> Recipient.Signed.SubjectPublicKey) then
    exit;
  wrap := CmsKemWrap(cka, keklen);
  inp.Data := pointer(Cms);
  inp.Len := length(Cms);
  if (AsnNextDer(inp, root) <> ASN1_SEQ) or
     (inp.Len <> 0) or
     not CmsNextMatch(root, CMS_AUTHENV) or
     (AsnNextDer(root, env) <> ASN1_CTC0) or
     (root.Len <> 0) or
     (AsnNextDer(env, root) <> ASN1_SEQ) or
     (env.Len <> 0) or
     not CmsNextMatch(root, Asn(0)) or
     (AsnNextDer(root, recips) <> ASN1_SETOF) or
     (AsnNextDer(recips, ori) <> ASN1_CTC4) or
     (recips.Len <> 0) or
     not CmsNextMatch(ori, CMS_KEMORI) or
     (AsnNextDer(ori, kri) <> ASN1_SEQ) or
     (ori.Len <> 0) or
     not CmsNextMatch(kri, Asn(0)) then
    exit;
  if kri.Len = 0 then
    exit;
  vt := PByte(kri.Data)^;
  case vt of
    ASN1_SEQ:
      if (Recipient.Signed.SerialNumber = '') or
         not CmsNextMatch(kri, X509IssuerSerial(Recipient)) then
        exit;
    ASN1_CTX0:
      if (Recipient.Signed.fRawSubjectKeyIdentifier = '') or
         not CmsNextMatch(kri, AsnTyped(Recipient.Signed.fRawSubjectKeyIdentifier,
           ASN1_CTX0)) then
        exit;
  else
    exit;
  end;
  if not CmsNextMatch(kri, CkaToSeq(cka)) or
     (AsnNextDer(kri, tmp) <> ASN1_OCTSTR) or
     (tmp.Len <> MLKEM_CIPHERSIZE[cka]) then
    exit;
  FastSetRawByteString(kemct, tmp.Data, tmp.Len);
  if not CmsNextMatch(kri, CMS_HKDF256) or
     not CmsNextMatch(kri, Asn(keklen)) then
    exit;
  // optional user keying material is included verbatim in DER KDF info
  if (kri.Len > 0) and
     (PByte(kri.Data)^ = ASN1_CTC0) then
    if (X509NextDer(kri, ukm, ukmder) <> ASN1_CTC0) or
       (AsnNextDer(ukm, tmp) <> ASN1_OCTSTR) or
       (ukm.Len <> 0) then
      exit;
  if not CmsNextMatch(kri, wrap) or
     (AsnNextDer(kri, tmp) <> ASN1_OCTSTR) or
     ((tmp.Len <> 24) and (tmp.Len <> 40)) or
     (kri.Len <> 0) then
    exit;
  FastSetRawByteString(wrapped, tmp.Data, tmp.Len);
  if (AsnNextDer(root, enc) <> ASN1_SEQ) or
     not CmsNextMatch(enc, CMS_DATA) or
     (AsnNextDer(enc, alg) <> ASN1_SEQ) then
    exit;
  // save position because CmsNextMatch consumes a TLV even if not equal
  tmp := alg;
  if CmsNextMatch(alg, CMS_GCM128) then
    ceklen := 16
  else
  begin
    alg := tmp;
    if not CmsNextMatch(alg, CMS_GCM256) then
      exit;
    ceklen := 32;
  end;
  if ((KeyBits <> 0) and 
      (KeyBits <> ceklen shl 3)) or
     (length(wrapped) <> ceklen + 8) or
     (AsnNextDer(alg, params) <> ASN1_SEQ) or
     (alg.Len <> 0) or
     (AsnNextDer(params, nonce) <> ASN1_OCTSTR) or
     (nonce.Len <> 12) then
    exit;
  taglen := 12; // RFC 5084 DEFAULT aes-ICVlen
  if params.Len <> 0 then
  begin
    if (AsnNextDer(params, tmp) <> ASN1_INT) or
       (tmp.Len <> 1) or
       (params.Len <> 0) then
      exit;
    taglen := PByte(tmp.Data)^;
    if (taglen < 12) or
       (taglen > 16) then
      exit;
  end;
  if (AsnNextDer(enc, ct) <> ASN1_CTX0) or
     (enc.Len <> 0) or
     (AsnNextDer(root, tag) <> ASN1_OCTSTR) or
     (tag.Len <> taglen) or
     (root.Len <> 0) then
    exit; // no detached content or attributes in this profile
  info := Asn(ASN1_SEQ, [wrap, Asn(keklen), ukmder]);
  try
    if not Key.Decapsulate(kemct, secret) or
       (length(secret) <> MLKEM_SECRETSIZE) then
      exit;
    kek := Hkdf(saSha256, secret, '', info, keklen);
    if length(kek) <> keklen then
      exit;
    cek := AesKeyUnwrap(kek, wrapped);
    if length(cek) <> ceklen then
      exit; // also detects ML-KEM implicit rejection
    FastNewRawByteString(plain, ct.Len);
    if not gcm.FullDecryptAndVerify(pointer(cek)^, ceklen shl 3,
             nonce.Data, nil, ct.Data, pointer(plain), tag.Data,
             nonce.Len, 0, ct.Len, tag.Len) then
      exit;
    Message := plain;
    result := true;
  finally
    if not result then
      FillZero(plain);
    FillZero(secret);
    FillZero(kek);
    FillZero(cek);
    FillCharFast(gcm, SizeOf(gcm), 0);
  end;
end;

function X509CreateKemCsr(const Key: ICryptPrivateKey; const Signer: ICryptCert;
  IncludeSigner: boolean): RawUtf8;
var
  x: TX509;
  cka: TCryptKeyAlgo;
  xsa: TXSignatureAlgorithm;
  usage: TCryptCertUsage;
  pub, der, cert, ext, extreq, statement, attrs, nfo, sig: RawByteString;
begin
  FastAssignNew(result);
  if (Key = nil) or
     (Signer = nil) or
     not Signer.HasPrivateSecret then
    exit;
  cka := Key.KeyAlgo;
  if not (cka in CKA_MLKEM) then
    exit;
  pub := Key.ToSubjectPublicKey;
  if length(pub) <> MLKEM_PUBSIZE[cka] then
    exit;
  x := TX509.Create;
  try
    der := Signer.Save;
    if not x.LoadFromDer(der) or
       not CsrSigningUsage(x, usage) or
       (Signer.CertAlgo = nil) or
       Signer.CertAlgo.NoAsymAlgo then
      exit;
    xsa := CAA_TO_XSA[Signer.AsymAlgo];
    if xsa in [xsaNone, xsaSha256RsaPss .. xsaSha512RsaPss] then
      exit;
    if IncludeSigner then
      cert := der;
    statement := Asn(ASN1_SEQ, [
                   AsnTyped(STATEMENT_OF_POSSESSION_ASN, ASN1_OBJID),
                   Asn(ASN1_SETOF, [
                     Asn(ASN1_SEQ, [X509IssuerSerial(x), cert])])]);
    AddExt(ext, xeBasicConstraints, OID_SEQUENCE_EMPTY, {critical=}true);
    AddExt(ext, xeKeyUsage, OID_KU_KEYENCIPHERMENT, {critical=}true);
    if x.Signed.ExtensionRaw[xeSubjectAlternativeName] <> '' then
      AddExt(ext, xeSubjectAlternativeName,
        x.Signed.ExtensionRaw[xeSubjectAlternativeName],
        x.Signed.ExtensionCritical[xeSubjectAlternativeName]);
    extreq := Asn(ASN1_SEQ, [
                AsnTyped(PKCS9_EXTREQ_ASN, ASN1_OBJID),
                Asn(ASN1_SETOF, [AsnSeq(ext)])]);
    // DER ordering of the IMPLICIT SET OF Attribute
    if SortDynArrayRawByteString(extreq, statement) < 0 then
      attrs := extreq + statement
    else
      attrs := statement + extreq;
    nfo := Asn(ASN1_SEQ, [
             Asn(0),
             x.Signed.Subject.ToBinary,
             X509PubKeyToDer(cka, pub),
             AsnTyped(attrs, ASN1_CTC0)]);
    sig := Signer.Sign(nfo, usage);
    if (sig <> '') and
       CsrSignatureValid(x, xsa, nfo, sig) then
      result := DerToPem(Asn(ASN1_SEQ, [
                  nfo, XsaToSeq(xsa), AsnBitStr(sig)]), pemCertificateRequest);
  finally
    x.Free;
  end;
end;

function X509IssueKemCsr(const Csr: RawByteString; const Signer, Authority: ICryptCert;
  const Trust: ICryptStore; ExpireDays, ValidDays: integer): ICryptCert;
var
  x, auth, signing: TX509;
  cert, ca: ICryptCert;
  ext, tbs, sig, der, san: RawByteString;
  xsa: TXSignatureAlgorithm;
  xu: TXKeyUsages;
  xku: TXExtendedKeyUsages;
begin
  result := nil;
  if (Authority = nil) or
     (Trust = nil) or
     not Authority.HasPrivateSecret or
     (Authority.CertAlgo = nil) or
     Authority.CertAlgo.NoAsymAlgo or
     (ExpireDays <= ValidDays) then
    exit;
  x := TX509.Create;
  auth := TX509.Create;
  signing := TX509.Create;
  try
    cert := CsrVerifyKem(x, Csr, Signer, Trust);
    if (cert = nil) or
       not signing.LoadFromDer(cert.Save) or
       not auth.LoadFromDer(Authority.Save) or
       not auth.Signed.IsValidDate or
       not (cuCA in auth.Signed.CertUsages) or
       not (xuKeyCertSign in auth.Signed.KeyUsages) or
       (signing.Signed.Issuer.CompareBinary(auth.Signed.Subject) <> 0) or
       not signing.IsAuthorizedBy(auth) or
       not CsrSignatureValid(auth, signing.SignatureAlgorithm,
         signing.Signed.ToDer, signing.SignatureValue) then
      exit; // default policy: no delegation to a different CA
    ca := Trust.Cache.Load(auth.SaveToDer);
    if (ca = nil) or
       not (Trust.IsValid(ca) in CV_VALIDSIGN) then
      exit;
    xsa := CAA_TO_XSA[Authority.AsymAlgo];
    if xsa in [xsaNone, xsaSha256RsaPss .. xsaSha512RsaPss] then
      exit;
    // keep the authenticated subject/SPKI and only the permitted SAN extension
    san := x.Signed.ExtensionRaw[xeSubjectAlternativeName];
    if (x.Signed.Subject.ToBinary = OID_SEQUENCE_EMPTY) and
       ((san = '') or not x.Signed.ExtensionCritical[xeSubjectAlternativeName]) then
      exit; // RFC 5280: empty subject requires a critical SAN
    x.Signed.Generate(ExpireDays, ValidDays);
    if not x.Signed.Issuer.FromAsn(auth.Signed.Subject.ToBinary) then
      exit;
    x.Signed.Signature := xsa;
    x.Signed.CertUsages := [cuKeyEncipherment];
    x.Signed.Extension[xeAuthorityKeyIdentifier] := auth.Extension[xeSubjectKeyIdentifier];
    x.Signed.Extension[xeSubjectAlternativeName] := '';
    x.Signed.Extension[xeIssuerAlternativeName] := '';
    x.Signed.Extension[xeNetscapeComment] := '';
    ext := CertInfoCompute([cuKeyEncipherment], x.Signed.Extension,
      -1, xu, xku, nil, {kem=}true);
    if san <> '' then
      AddExt(ext, xeSubjectAlternativeName, san,
        x.Signed.ExtensionCritical[xeSubjectAlternativeName]);
    tbs := x.Signed.DerWithExtensions(AsnTyped(AsnSeq(ext), ASN1_CTC3));
    sig := Authority.Sign(tbs, cuKeyCertSign);
    if (sig = '') or
       not CsrSignatureValid(auth, xsa, tbs, sig) then
      exit;
    der := Asn(ASN1_SEQ, [tbs, XsaToSeq(xsa), AsnBitStr(sig)]);
    result := X509Load(der);
  finally
    signing.Free;
    auth.Free;
    x.Free;
  end;
end;


{ TCryptCertX509Abstract }

destructor TCryptCertX509Abstract.Destroy;
begin
  inherited Destroy;
  Clear;
end;

procedure TCryptCertX509Abstract.Clear;
begin
  FreeAndNil(fX509);
  fPrivateKey := nil;
end;

class procedure TCryptCertX509Abstract.InternalFind(Cert: PICryptCert;
  const Value: RawByteString; Method: TCryptCertComparer;
  Count, MaxCount: integer; out Chain: ICryptCerts);
var
  found: boolean;
  n: integer;
  bin: RawByteString;
begin
  if Count = 0 then
    exit;
  // prepare the search
  case Method of
    ccmSerialNumber,
    ccmSubjectKey,
    ccmAuthorityKey,
    ccmIssuedBy:
      if not HumanHexToBin(Value, bin) then
        bin := Value; // allow Value to be in hexadecimal or raw binary
  end;
  if MaxCount <= 0 then
    MaxCount := MaxInt;
  // O(n) efficient search loop with no temporary memory allocation
  n := 0;
  repeat
    with TX509(Cert^.Handle) do // retrieve the TX509 in a single method call
      case Method of
        ccmSerialNumber:
          found := SortDynArrayRawByteString(Signed.SerialNumber, bin) = 0;
        ccmSubjectName:
          with Signed.Subject do
          begin
            if fCachedText = '' then
              ComputeText;
            found := SortDynArrayAnsiString(fCachedText, Value) = 0;
          end;
        ccmIssuerName:
          with Signed.Issuer do
          begin
            if fCachedText = '' then
              ComputeText;
            found := SortDynArrayAnsiString(fCachedText, Value) = 0;
          end;
        ccmSubjectCN:
          found := PropNameEquals(Signed.Subject.Name[xaCN], Value);
        ccmIssuerCN:
          found := PropNameEquals(Signed.Issuer.Name[xaCN], Value);
        ccmSubjectKey:
          found := SortDynArrayRawByteString(
                     Signed.fRawSubjectKeyIdentifier, bin) = 0;
        ccmAuthorityKey,
        ccmIssuedBy:
          found := SortDynArrayRawByteString(
                     Signed.fRawAuthorityKeyIdentifier, bin) = 0;
        ccmSubjectAltName:
          found := CsvContains(Signed.Extension[xeSubjectAlternativeName],
                     Value, ',', {casesensitive=}false);
        ccmIssuerAltName:
          found := CsvContains(Signed.Extension[xeIssuerAlternativeName],
                     Value, ',', {casesensitive=}false);
        ccmBinary: // fCachedDer has been set by AfterLoaded
          found := SortDynArrayRawByteString(fCachedDer, Value) = 0;
        ccmSha1:
          found := FingerPrintCompare(Value, hfSHA1) = 0;
        ccmSha256:
          found := FingerPrintCompare(Value, hfSHA256) = 0;
      else
        found := false; // unsupported search method (e.g. ccmUsage)
      end;
    if found then
    begin
      if (Chain = nil) and
         (MaxCount = 1) then
      begin
        SetLength(Chain, 1); // most common case
        Chain[0] := Cert^;
        exit;
      end;
      InterfaceArrayAddCount(Chain, n, Cert^);
      dec(MaxCount);
      if MaxCount = 0 then
        break;
    end;
    inc(Cert);
    dec(Count);
  until Count = 0;
  if n <> length({%H-}Chain) then
    DynArrayFakeLength(Chain, n);
end;

function TCryptCertX509Abstract.GetSerial: RawUtf8;
begin
  if fX509 <> nil then
    result := fX509.Signed.SerialNumberHex
  else
    FastAssignNew(result);
end;

function TCryptCertX509Abstract.GetSubjectName: RawUtf8;
begin
  result := fX509.GetSubjectDN;
end;

function TCryptCertX509Abstract.GetSubject(const Rdn: RawUtf8): RawUtf8;
begin
  FastAssignNew(result);
  if (Rdn = '') or
     (fX509 = nil) then
    exit;
  result := fX509.Signed.Subject.Get(Rdn); // RDN or hash or OID
  if (result = '') and
     IsCN(Rdn) then
    // CN fallback to first DNS: as with mormot.crypt.ecc and mormot.crypt.openssl
    result := GetFirstCsvItem(fX509.Extension[xeSubjectAlternativeName]);
end;

function TCryptCertX509Abstract.GetSubjects: TRawUtf8DynArray;
begin
  result := fX509.SubjectAlternativeNames;
end;

function TCryptCertX509Abstract.GetIssuerName: RawUtf8;
begin
  result := fX509.GetIssuerDN;
end;

function TCryptCertX509Abstract.GetIssuer(const Rdn: RawUtf8): RawUtf8;
begin
  if (Rdn = '') or
     (fX509 = nil) then
    FastAssignNew(result)
  else
    result := fX509.Signed.Issuer.Get(Rdn); // RDN or hash or OID
end;

function TCryptCertX509Abstract.GetIssuers: TRawUtf8DynArray;
begin
  result := fX509.IssuerAlternativeNames;
end;

function TCryptCertX509Abstract.GetSubjectKey: RawUtf8;
begin
  if fX509 = nil then
    FastAssignNew(result)
  else
    result := fX509.Signed.Extension[xeSubjectKeyIdentifier];
end;

function TCryptCertX509Abstract.GetAuthorityKey: RawUtf8;
begin
  if fX509 = nil then
    FastAssignNew(result)
  else
    result := fX509.Signed.Extension[xeAuthorityKeyIdentifier];
end;

function TCryptCertX509Abstract.GetFields(var fields: TCryptCertFields;
  withexts: boolean): boolean;
begin
  result := false;
  if fX509 = nil then
    exit;
  fX509.Signed.Subject.ToFields(fields);
  fields.Comment := fX509.Extension[xeNetscapeComment];
  if withexts then
    fields.CustomExts := fX509.GetExtensions;
  result := true;
end;

function TCryptCertX509Abstract.GetExtensions: TCryptCustomExts;
begin
  result := fX509.GetExtensions;
end;

function TCryptCertX509Abstract.IsSelfSigned: boolean;
begin
  result := (fX509 <> nil) and
            fX509.IsSelfSigned;
end;

function TCryptCertX509Abstract.IsAuthorizedBy(const Authority: ICryptCert): boolean;
begin
  if Assigned(Authority) then
    if Authority.Instance.InheritsFrom(TCryptCertX509Abstract) then
      result := fX509.IsAuthorizedBy(Authority.Instance.Handle)
    else
      result := inherited IsAuthorizedBy(Authority) // support other classes
  else
    result := false;
end;

function TCryptCertX509Abstract.Compare(const Another: ICryptCert;
  Method: TCryptCertComparer): integer;
var
  a: TCryptCertX509Abstract;
begin
  if Assigned(Another) then
  begin
    a := pointer(Another.Instance);
    if a.InheritsFrom(TCryptCertX509Abstract) then
      result := fX509.Compare(a.fX509, Method)
    else
      result := 1
  end
  else
    result := 1;
end;

function TCryptCertX509Abstract.GetNotBefore: TDateTime;
begin
  if fX509 = nil then
    result := 0
  else
    result := fX509.Signed.NotBefore;
end;

function TCryptCertX509Abstract.GetNotAfter: TDateTime;
begin
  if fX509 = nil then
    result := 0
  else
    result := fX509.Signed.NotAfter;
end;

function TCryptCertX509Abstract.IsValidDate(date: TDateTime): boolean;
begin
  result := (fX509 <> nil) and
            fX509.Signed.IsValidDate(date);
end;

function TCryptCertX509Abstract.GetUsage(PathLen: PInteger): TCryptCertUsages;
begin
  if fX509 = nil then
  begin
    result := [];
    if PathLen <> nil then
      PathLen^ := -1;
  end
  else
  begin
    result := fX509.Signed.CertUsages;
    if PathLen <> nil then
      PathLen^ := fX509.Signed.PathLenConstraint;
  end;
end;

function TCryptCertX509Abstract.GetPeerInfo: RawUtf8;
begin
  result := fX509.PeerInfo;
end;

function TCryptCertX509Abstract.GetSignatureInfo: RawUtf8;
var
  bits: integer;
begin
  bits := fX509.SignatureSecurityBits;
  if bits = 0 then
    FastAssignNew(result)
  else
    FormatUtf8('% %', [bits, XSA_TXT[fX509.SignatureAlgorithm]], result);
end;

function TCryptCertX509Abstract.GetDigest(Algo: THashAlgo): RawUtf8;
begin
  result := fX509.FingerPrint(Algo);
end;

function TCryptCertX509Abstract.GetPublicKey: RawByteString;
begin
  if fX509 = nil then
    FastAssignNew(result)
  else
    result := fX509.Signed.SubjectPublicKey;
end;

function TCryptCertX509Abstract.HasPrivateSecret: boolean;
begin
  result := fPrivateKey <> nil;
end;

function TCryptCertX509Abstract.GetPrivateKey: RawByteString;
begin
  if fPrivateKey = nil then
    FastAssignNew(result)
  else
    result := fPrivateKey.ToDer;
end;

function TCryptCertX509Abstract.Verify(Sign, Data: pointer; SignLen, DataLen: integer;
  IgnoreError: TCryptCertValidities; TimeUtc: TDateTime): TCryptCertValidity;
begin
  if NoAsymAlgo or
     ((fX509 <> nil) and // check the actual key for provider-backed instances
      (XKA_TO_CKA[fX509.Signed.SubjectPublicKeyAlgorithm] in CKA_MLKEM)) then
  begin
    result := cvNotSupported;
    exit;
  end;
  if (fX509 <> nil) and
     (CAA_CKA[AsymAlgo] = XKA_TO_CKA[fX509.Signed.SubjectPublicKeyAlgorithm]) then
    // as Sign(), e.g. an explicit RSA factory may select another digest
    result := fX509.VerifyData(AsymAlgo, Sign, Data, SignLen, DataLen,
      IgnoreError, TimeUtc)
  else
    result := fX509.Verify(Sign, Data, SignLen, DataLen, IgnoreError, TimeUtc);
end;

function TCryptCertX509Abstract.Verify(const Authority: ICryptCert;
  IgnoreError: TCryptCertValidities; TimeUtc: TDateTime): TCryptCertValidity;
var
  auth, tempauth: TX509;
begin
  result := cvBadParameter;
  if fX509 = nil then
    exit;
  auth := nil;
  tempauth := nil;
  if Authority <> nil then
    if Authority.Instance.InheritsFrom(TCryptCertX509Abstract) then
      auth := Authority.Handle
    else
    begin
      // create a temp TX509 for the verification (slow, but working)
      tempauth := TX509.Create;
      if tempauth.LoadFromDer(Authority.Save) then
        auth := tempauth;
    end;
  // TX509 has a cache so the next calls with the same auth will be immediate
  result := fX509.Verify(auth, IgnoreError, TimeUtc);
  tempauth.Free;
end;

function TCryptCertX509Abstract.Encrypt(const Message: RawByteString;
  const Cipher: RawUtf8): RawByteString;
begin
  if (fX509.HasUsage(cuDataEncipherment) or
      fX509.HasUsage(cuEncipherOnly)) and
     (fX509.PublicKey <> nil) then
    result := fX509.fPublicKey.Seal(Message, Cipher)
  else
    FastAssignNew(result);
end;

function TCryptCertX509Abstract.Decrypt(const Message: RawByteString;
  const Cipher: RawUtf8): RawByteString;
begin
  if (fPrivateKey <> nil) and
     (fX509.HasUsage(cuDataEncipherment) or
      fX509.HasUsage(cuDecipherOnly)) then
    result := fPrivateKey.Open(Message, Cipher)
  else
    FastAssignNew(result);
end;

function TCryptCertX509Abstract.SharedSecret(const pub: ICryptCert): RawByteString;
begin
  if (fPrivateKey <> nil) and
     fX509.HasUsage(cuKeyAgreement) and
     Assigned(pub) and
     pub.Instance.InheritsFrom(TCryptCertX509Abstract) and
     TX509(pub.Handle).HasUsage(cuKeyAgreement) then
    result := fPrivateKey.SharedSecret(TX509(pub.Handle).PublicKey)
  else
    FastAssignNew(result);
end;

function TCryptCertX509Abstract.PrivateKeyHandle: pointer;
begin
  result := pointer(fPrivateKey);
end;

function TCryptCertX509Abstract.Handle: pointer;
begin
  result := fX509;
end;

function TCryptCertX509Abstract.GetKeyParams(out x, y: RawByteString): boolean;
begin
  result := (fX509.PublicKey <> nil) and
            fX509.fPublicKey.GetParams(x, y);
end;


type
  ECryptCertX509 = class(ECryptCert);

  /// ICryptCert factory using our TX509 class
  TCryptCertAlgoX509 = class(TCryptCertAlgo)
  protected
    fXsa: TXSignatureAlgorithm;
    fXka: TXPublicKeyAlgorithm;
  public
    constructor Create(xsa: TXSignatureAlgorithm;
      const suffix: RawUtf8); reintroduce; overload;
    constructor CreateKem(cka: TCryptKeyAlgo; const suffix: RawUtf8);
    // TCryptCertAlgo methods
    function New: ICryptCert; override; // = TCryptCertX509.Create(self)
    function FromHandle(Handle: pointer): ICryptCert; override;
    function CreateSelfSignedCsr(const Subjects: RawUtf8;
      const PrivateKeyPassword: SpiUtf8; var PrivateKeyPem: RawUtf8;
      Usages: TCryptCertUsages; Fields: PCryptCertFields): RawUtf8; override;
  end;

  /// class implementing ICryptCert using our TX509 class
  // - will store a certificate as TX509 and/or a ICryptPrivateKey instance
  TCryptCertX509 = class(TCryptCertX509Abstract)
  protected
    function AlgoXsa: TXSignatureAlgorithm; // from TCryptCertAlgoX509
      {$ifdef HASINLINE} inline; {$endif}
    function AlgoXka: TXPublicKeyAlgorithm; // from TCryptCertAlgoX509
      {$ifdef HASINLINE} inline; {$endif}
    function VerifyAuthority(const Authority: ICryptCert): TCryptCert;
    procedure GeneratePrivateKey;
  public
    // ICryptCert methods - relative to fPrivateKey process
    function Generate(Usages: TCryptCertUsages; const Subjects: RawUtf8;
      const Authority: ICryptCert; ExpireDays, ValidDays: integer;
      Fields: PCryptCertFields): ICryptCert; override;
    function GenerateFromCsr(const Csr: RawByteString;
      const Authority: ICryptCert; ExpireDays, ValidDays: integer): ICryptCert; override;
    function Load(const Saved: RawByteString; Content: TCryptCertContent;
      const PrivatePassword: SpiUtf8): boolean; override;
    function Save(Content: TCryptCertContent; const PrivatePassword: SpiUtf8;
      Format: TCryptCertFormat): RawByteString; override;
    function SetPrivateKey(const saved: RawByteString): boolean; override;
    function Sign(Data: pointer; Len: integer;
      Usage: TCryptCertUsage): RawByteString; override;
    procedure Sign(const Authority: ICryptCert); override;
  end;


{ TCryptCertAlgoX509 }

constructor TCryptCertAlgoX509.Create(xsa: TXSignatureAlgorithm;
  const suffix: RawUtf8);
begin
  if xsa = xsaNone then
    ECryptCertX509.RaiseUtf8('Unexpected %.Create(%)', [self, ToText(xsa)^]);
  fXsa := xsa;
  fXka := XSA_TO_XKA[xsa];
  fKeyAlgo := XKA_TO_CKA[fXka];
  fCaa := XSA_TO_CAA[xsa];
  inherited Create('x509-' + LowerCase(CAA_JWT[fCaa]) + suffix);
end;

constructor TCryptCertAlgoX509.CreateKem(cka: TCryptKeyAlgo;
  const suffix: RawUtf8);
const
  NAMES: array[ckaMlKem512 .. ckaMlKem1024] of RawUtf8 = (
    'x509-ml-kem-512', 'x509-ml-kem-768', 'x509-ml-kem-1024');
begin
  if not (cka in CKA_MLKEM) then
    ECryptCertX509.RaiseUtf8('Unexpected %.CreateKem(%)',
      [self, ToText(cka)^]);
  fXsa := xsaNone;
  fXka := CKA_TO_XKA[cka];
  fKeyAlgo := cka;
  fNoAsymAlgo := true;
  inherited Create(NAMES[cka] + suffix);
end;

function TCryptCertAlgoX509.New: ICryptCert;
begin
  result := TCryptCertX509.Create(self);
end;

function TCryptCertAlgoX509.FromHandle(Handle: pointer): ICryptCert;
var
  instance: TCryptCertX509;
begin
  if (Handle = nil) or
     not TObject(Handle).InheritsFrom(TX509) or
     not X509KeyMatches(TX509(Handle), fXka) then
    instance := nil
  else
  begin
    instance := TCryptCertX509.Create(self);
    instance.fX509 := Handle;
  end;
  result := instance;
end;

function TCryptCertAlgoX509.CreateSelfSignedCsr(const Subjects: RawUtf8;
  const PrivateKeyPassword: SpiUtf8; var PrivateKeyPem: RawUtf8;
  Usages: TCryptCertUsages; Fields: PCryptCertFields): RawUtf8;

  procedure RaiseError(const msg: ShortString);
  begin
    raise ECryptCertX509.CreateUtf8(
      '%.CreateSelfSignedCsr %: % error', [self, JwtName, msg]);
  end;

var
  cka: TCryptKeyAlgo;
  key: ICryptPrivateKey;
begin
  if fNoAsymAlgo then
    RaiseError('non-signing key cannot sign a PKCS#10 CSR');
  if Subjects = '' then
    RaiseError('no Subjects');
  cka := fKeyAlgo;
  key := CryptPrivateKey[cka].Create;
  // load or generate a public/private key pair
  if PrivateKeyPem <> '' then
    if not key.Load(cka, nil, PrivateKeyPem, PrivateKeyPassword) then
      RaiseError('PrivateKeyPem');
  // setup the CSR fields, self-sign the CSR and return it as PEM
  result := ComputeSelfSignedCsr(key, fXsa, Subjects, Usages, Fields);
  // save the generated private key (if was not previously loaded)
  if (result <> '') and
     (PrivateKeyPem = '') then
    PrivateKeyPem := key.Save({aspem=}true, PrivateKeyPassword);
end;


{ TCryptCertX509 }

function TCryptCertX509.AlgoXsa: TXSignatureAlgorithm;
begin
  result := TCryptCertAlgoX509(fCryptAlgo).fXsa;
end;

function TCryptCertX509.AlgoXka: TXPublicKeyAlgorithm;
begin
  result := TCryptCertAlgoX509(fCryptAlgo).fXka;
end;

function TCryptCertX509.VerifyAuthority(const Authority: ICryptCert): TCryptCert;
begin
  if (fX509 <> nil) or
     HasPrivateSecret then
    RaiseErrorGenerate('duplicated call');
  result := self; // self-signed if no Authority supplied
  if Authority <> nil then
    if Authority.HasPrivateSecret then
      result := Authority.Instance // any TCryptCert class would do
    else
      RaiseErrorGenerate('Authority has no private key to sign');
end;

procedure TCryptCertX509.GeneratePrivateKey;
var
  cka: TCryptKeyAlgo;
begin
  if HasPrivateSecret then
    RaiseErrorGenerate('duplicated GeneratePrivateKey');
  cka := CertAlgo.KeyAlgo;
  if CryptPrivateKey[cka] = nil then
    RaiseError('GeneratePrivateKey: provider unavailable');
  fPrivateKey := CryptPrivateKey[cka].Create;
  if NoAsymAlgo then
    fX509.Signed.SubjectPublicKey := fPrivateKey.Generate(cka)
  else
    fX509.Signed.SubjectPublicKey := fPrivateKey.Generate(XKA_TO_CAA[AlgoXka]);
  if fX509.Signed.SubjectPublicKey = '' then
    RaiseError('GeneratePrivateKey(%) failed', [ToText(AlgoXka)^]);
  fX509.Signed.SubjectPublicKeyAlgorithm := AlgoXka;
  fX509.Signed.SubjectPublicKeyBits :=
    X509PubKeyBits(fX509.Signed.SubjectPublicKey);
end;

function TCryptCertX509.Generate(Usages: TCryptCertUsages;
  const Subjects: RawUtf8; const Authority: ICryptCert;
  ExpireDays, ValidDays: integer; Fields: PCryptCertFields): ICryptCert;
var
  auth: TCryptCert; // may be self
begin
  if fX509 <> nil then
    RaiseErrorGenerate('duplicated call - not a void instance');
  if NoAsymAlgo and
     (Authority = nil) then
    RaiseErrorGenerate('non-signing key needs a signing authority');
  if IsKem and
     ((cuCA in Usages) or
      (Usages * CU_KEY_USAGE <> [cuKeyEncipherment])) then
    RaiseErrorGenerate('KEM requires keyEncipherment only');
  auth := VerifyAuthority(Authority);
  fX509 := TX509.Create;
  try
    // fill the supplied certificate fields
    fX509.Signed.CertUsages := Usages; // used by SetFromCertUsages
    CertInfoPrepare(fX509.Signed.Subject, fX509.Signed.Extension,
      Subjects, Fields);
    fX509.Signed.Generate(ExpireDays, ValidDays);
    // generate a new public/private key pair to store with this instance
    GeneratePrivateKey;
    // (self-)sign this certificate
    Sign(auth);
    // ensure all TX509 DER/raw binary fields are properly set
    if not fX509.LoadFromDer(fX509.SaveToDer) then
      RaiseErrorGenerate('invalid generated DER');
    if fPrivateKey.ToSubjectPublicKey <> fX509.Signed.SubjectPublicKey then
      RaiseErrorGenerate('inconsistent DER generation');
    // we successully generated a new signed X.509 certificate
    result := self;
  except
    Clear;
  end;
end;

function TCryptCertX509.GenerateFromCsr(const Csr: RawByteString;
  const Authority: ICryptCert; ExpireDays, ValidDays: integer): ICryptCert;
var
  auth: TCryptCert; // may be self
begin
  result := nil;
  if NoAsymAlgo then
    exit; // a non-signing key cannot sign a PKCS#10 CSR
  if fX509 <> nil then
    RaiseErrorGenerate('(FromCsr) duplicated call');
  auth := VerifyAuthority(Authority);
  fX509 := TX509.Create;
  try
    // fill the certificate fields from the supplied CSR information
    if not fX509.LoadFromCsr(Csr) then
      RaiseErrorGenerate('LoadFromCsr');
    if not X509KeyMatches(fX509, AlgoXka) then
      RaiseErrorGenerate('LoadFromCsr: unexpected key algorithm');
    fX509.Signed.Generate(ExpireDays, ValidDays);
    // (self-)sign this certificate
    if auth = self then
      // the CSR has only a public key: generate a new key pair
      GeneratePrivateKey;
    Sign(auth);
    // ensure all TX509 DER/raw binary fields are properly set
    if not fX509.LoadFromDer(fX509.SaveToDer) then
      RaiseErrorGenerate('invalid generated DER');
    // we successully generated a new signed X.509 certificate from this CSR
    result := self;
  except
    Clear;
  end;
end;

function TCryptCertX509.Load(const Saved: RawByteString;
  Content: TCryptCertContent; const PrivatePassword: SpiUtf8): boolean;
var
  bin, der: RawByteString;
  cka: TCryptKeyAlgo;
begin
  result := false;
  if Saved <> '' then
  try
    case Content of
      cccPrivateKeyOnly:
        begin
          cka := CertAlgo.KeyAlgo;
          if CryptPrivateKey[cka] = nil then
            exit; // e.g. ML-KEM without an available provider
          // try standard PKCS#8 PBES2 and our mormot.crypt.secure encryption
          der := PemToDer(Saved); // see also TCryptPrivateKey.Load
          fPrivateKey := CryptPrivateKey[cka].Create; // replace
          if fPrivateKey.Load(cka, fX509.PublicKey, der, PrivatePassword) then
            result := true
          else
            fPrivateKey := nil;
        end;
      cccCertOnly:
        begin
          EnsureCanWrite('Load');
          Clear;
          fX509 := TX509.Create;
          // as with OpenSSL, an EdDSA or ML-DSA key requires its own factory
          if fX509.LoadFromPem(Saved) and
             X509KeyMatches(fX509, AlgoXka) then
            result := true
          else
            FreeAndNil(fX509);
        end;
      cccCertWithPrivateKey:
        // unconcatenate cert PEM and private key PEM - no PKCS#12/.PFX yet
        result := PemToCertAndPrivKey(Saved, der, bin) and
                  Load(der, cccCertOnly, '') and
                  Load(bin, cccPrivateKeyOnly, PrivatePassword)
    end;
  finally
    FillZero(bin);
    FillZero(der);
  end;
end;

function TCryptCertX509.Save(Content: TCryptCertContent;
  const PrivatePassword: SpiUtf8; Format: TCryptCertFormat): RawByteString;
var
  pem: RawUtf8;
begin
  FastAssignNew(result);
  if not (Format in [ccfBinary, ccfPem]) then
    // hexa or base64 encoding of the binary output is handled by TCryptCert
    result := inherited Save(Content, PrivatePassword, Format)
  else
    // we implement ccfPem and ccfBinary here
    case Content of
      cccCertOnly:
        if fX509 <> nil then
        begin
          result := fX509.SaveToDer;
          if Format = ccfPem then
            result := DerToPem(result, pemCertificate);
        end;
      cccCertWithPrivateKey:
        if fX509 <> nil then
          if HasPrivateSecret then
          try
            // save as concatenated PEM, even if ccfBinary was requested
            // (no PKCS#12/.PFX support yet)
            pem := Save(cccPrivateKeyOnly, PrivatePassword, ccfPem);
            result := Save(cccCertOnly, '', ccfPem) + RawUtf8(#13#10) + pem;
          finally
            FillZero(pem);
          end
          else
            RaiseError('Save(cccCertWithPrivateKey) with no Private Key');
      cccPrivateKeyOnly:
        if HasPrivateSecret then
          result := fPrivateKey.Save(Format = ccfPem, PrivatePassword)
        else
          RaiseError('Save(cccPrivateKeyOnly) with no Private Key');
    end;
end;

function TCryptCertX509.SetPrivateKey(const saved: RawByteString): boolean;
var
  cka: TCryptKeyAlgo;
begin
  result := false;
  fPrivateKey := nil; // always release - SetPrivateKey('') is "wipe out"
  if saved <> '' then
  begin
    cka := CertAlgo.KeyAlgo;
    if CryptPrivateKey[cka] = nil then
      exit; // no key provider for this algorithm
    // note: SetPrivateKey() may be called without a public key yet
    fPrivateKey := CryptPrivateKey[cka].Create;
    if fPrivateKey.Load(cka, fX509.PublicKey, saved, '') then
      result := true
    else
      fPrivateKey := nil;
  end;
end;

function TCryptCertX509.Sign(Data: pointer; Len: integer;
  Usage: TCryptCertUsage): RawByteString;
begin
  FastAssignNew(result);
  if NoAsymAlgo then
    exit;
  if HasPrivateSecret and
     fX509.HasUsage(Usage) then
    result := fPrivateKey.Sign(XSA_TO_CAA[AlgoXsa], Data, Len)
  else
    FastAssignNew(result);
end;

procedure TCryptCertX509.Sign(const Authority: ICryptCert);
var
  a: TCryptCert;
  u: TCryptCertUsage;
  xsa: TXSignatureAlgorithm;
begin
  EnsureCanWrite('Sign');
  if Assigned(Authority) and
    Authority.HasPrivateSecret then
  begin
    // validate usage
    a := Authority.Instance; // may be self
    if (Authority.CertAlgo <> nil) and
       Authority.CertAlgo.NoAsymAlgo then
      RaiseError('Sign: Authority has no signature algorithm');
    xsa := CAA_TO_XSA[a.AsymAlgo]; // the issuer actually signs the certificate
    if xsa = xsaNone then
      RaiseError('Sign: unsupported % Authority algorithm', [a]);
    u := cuKeyCertSign;
    if a = self then
      u := GetFirstUsage(GetUsage(nil)) // any usage to let Sign() pass below
    else if not HasCertUsage(u, a.GetUsage) then
      RaiseError('Sign: % Authority has no keyCertSign', [a]);
    // assign the Issuer information (from any TCryptCert kind of class)
    if not fX509.Signed.Issuer.FromAsn(a.GetSubject('DER')) then
      RaiseError('Sign: invalid % Authority DER', [a]);
    if a <> self then // same as OpenSSL: no AKID for for self-signed certs
      fX509.Signed.Extension[xeAuthorityKeyIdentifier] := a.GetSubjectKey;
    // compute the digital signature
    fX509.AfterModified;
    fX509.Signed.Signature := xsa;
    fX509.fSignatureValue := a.Sign(fX509.Signed.ToDer, u);
    if fX509.fSignatureValue = '' then
      RaiseError('Sign: % Authority failed its digital signature', [a]);
    fX509.fSignatureAlgorithm := xsa;
    fX509.ComputeCachedDer;
  end
  else
    RaiseError('Sign: Authority is not a CA');
end;


{ those methods are defined here for proper TCryptCertX509 knowledge }

// retrieve an authority as TCryptCertX509 instance
function AuthToCryptCertX509(const Authority: ICryptCert;
  Content: TCryptCertContent; var TempCryptCert: ICryptCert): TCryptCertX509;
var
  xsa: TXSignatureAlgorithm;
  auth: TCryptCertX509;
  pem: RawUtf8; // TCryptCertX509.Load(cccCertWithPrivateKey) only supports PEM
begin
  result := nil;
  if (Authority = nil) or
     ((Authority.CertAlgo <> nil) and
      Authority.CertAlgo.NoAsymAlgo) then
    exit;
  xsa := CAA_TO_XSA[Authority.AsymAlgo];
  if xsa = xsaNone then
    exit;
  auth := pointer(Authority.Instance);
  if auth.InheritsFrom(TCryptCertX509) then
    // quickly return the ICryptCert Authority of the expected type
    result := auth
  else if CryptCertX509[Authority.AsymAlgo] <> nil then
  try
    // create a new temporary TCryptCertX509 instance from this Authority PEM
    pem := Authority.Save(Content, '', ccfPem); // e.g. a TCryptCertAlgoOpenSsl
    if pem = '' then
      exit;
    TempCryptCert := CryptCertX509[Authority.AsymAlgo].New;
    if TempCryptCert.Load(pem, Content, '') then
      result := TempCryptCert.Instance as TCryptCertX509;
  finally
    FillZero(pem);
  end;
end;

procedure TX509Crl.SignCryptCert(const Authority: ICryptCert;
  AuthorityCrlNumber: QWord);
var
  auth: TCryptCertX509;
  temp: ICryptCert;
begin
  if (self <> nil) and
     Assigned(Authority) and
     Authority.HasPrivateSecret then
  begin
    // retrieve a compatible authority instance
    auth := AuthToCryptCertX509(Authority, cccCertWithPrivateKey, temp);
    if auth = nil then
      EX509.RaiseUtf8('%.Sign: unsupported Authority % %',
        [self, Authority.Instance, ToText(Authority.AsymAlgo)^]);
    if auth.fX509 = nil then
      EX509.RaiseUtf8('%.Sign: authority has no public key', [self]);
    // validate usage
    if not auth.fX509.HasUsage(cuCrlSign) then
      EX509.RaiseUtf8('%.Sign: authority has no crlSign', [self]);
    // assign the Issuer information
    Signed.Issuer := auth.fX509.Signed.Subject;
    Signed.Extension[xceAuthorityKeyIdentifier] :=
                     auth.fX509.Signed.Extension[xeSubjectKeyIdentifier];
    Signed.RawAuthorityKeyIdentifier := auth.fX509.Signed.fRawSubjectKeyIdentifier;
    if AuthorityCrlNumber = 0 then
      // we need some increasing value for conformity
      AuthorityCrlNumber := UnixTimeMinimalUtc; // increase every second
    SetCrlNumber(AuthorityCrlNumber);
    // compute the digital signature
    AfterModified;
    Signed.Signature := auth.AlgoXsa;
    fSignatureValue := auth.fPrivateKey.Sign(
                         XSA_TO_CAA[auth.AlgoXsa], Signed.ToDer);
    fSignatureAlgorithm := auth.AlgoXsa;
  end
  else
    EX509.RaiseUtf8('%.Sign: not a CA', [self]);
end;

function TX509Crl.VerifyCryptCert(const Authority: ICryptCert;
  IgnoreError: TCryptCertValidities; TimeUtc: TDateTime): TCryptCertValidity;
var
  auth: TCryptCertX509;
  temp: ICryptCert;
begin
  result := cvBadParameter;
  if (self <> nil) and
     Assigned(Authority) and
     (Authority.Handle <> nil) then
  begin
    // use a compatible authority instance for digital signature verification
    auth := AuthToCryptCertX509(Authority, cccCertOnly, temp);
    if auth <> nil then
      result := Verify(auth.fX509, IgnoreError, TimeUtc);
  end;
end;


{ TCryptCertCacheX509 }

function TCryptCertCacheX509.InternalLoad(const Cert: RawByteString): ICryptCert;
begin
  result := X509Load(Cert);
end;


{ TCryptStoreAlgoX509 }

function TCryptStoreAlgoX509.New: ICryptStore;
begin
  result := TCryptStoreX509.Create(self);
end;

function TCryptStoreAlgoX509.DefaultCertAlgo: TCryptCertAlgo;
begin
  result := CryptCertX509[CryptAlgoDefault];
end;


{ TCryptStoreX509 }

function TCryptStoreX509.GetCacheCount: integer;
begin
  result := fCache.Count;
end;

function TCryptStoreX509.GetRevoked: integer;
begin
  result := fSignedCrl.Revoked + fUnsignedCrl.Revoked;
end;

function TCryptStoreX509.GetCACount: integer;
begin
  result := fCA.Count;
end;

constructor TCryptStoreX509.Create(algo: TCryptAlgo);
begin
  inherited Create(algo);
  fIsRevokedTag := Random32 shr 10; // to force ComputeIsRevoked between stores
  fCache := TCryptCertCacheX509.Create;
  TCryptCertCacheX509(fCache).SetCryptCertClass(TCryptCertX509);
  fValidDepth := 32;
  fTrust := fCache.NewList;
  fCA := fCache.NewList;
  fSignedCrl := TX509CrlList.Create;
  fUnsignedCrl := TX509CrlList.Create;
end;

destructor TCryptStoreX509.Destroy;
begin
  inherited Destroy;
  fUnsignedCrl.Free;
  fSignedCrl.Free;
  fCA.Free;
  fTrust.Free;
end;

procedure TCryptStoreX509.Clear;
begin
  // keep fCache intact, just re-create all nested storage classes
  fUnsignedCrl.Free;
  fSignedCrl.Free;
  fCA.Free;
  fTrust.Free;
  fTrust := fCache.NewList;
  fCA := fCache.NewList;
  fSignedCrl := TX509CrlList.Create;
  fUnsignedCrl := TX509CrlList.Create;
end;

function TCryptStoreX509.Save: RawByteString;
var
  tmp: TTextWriterStackBuffer; // 8KB work buffer on stack
  w: TTextWriter;
begin
  w := TTextWriter.CreateOwnedStream(tmp);
  try
    fTrust.SaveToPem(W, {WithExplanatoryText=}true);
    w.AddCR;
    fSignedCrl.SaveToPem(W, {WithExplanatoryText=}true);
    fUnsignedCrl.SaveToPem(W, {WithExplanatoryText=}true);
    w.SetText(RawUtf8(result));
  finally
    w.Free;
  end;
end;

function TCryptStoreX509.GetBySerial(const Serial: RawUtf8): ICryptCert;
begin
  result := fTrust.FindOne(Serial, ccmSerialNumber);
end;

function TCryptStoreX509.GetBySubjectKey(const Key: RawUtf8): ICryptCert;
begin
  result := fTrust.FindBySubjectKey(Key);
end;

function TCryptStoreX509.FindOne(const Value: RawByteString;
  Method: TCryptCertComparer): ICryptCert;
begin
  result := fTrust.FindOne(Value, Method);
end;

function TCryptStoreX509.ComputeIsRevoked(cert: TX509): TCryptCertRevocationReason;
var
  id: PRawByteString;
  tag: integer;
begin
  // multi-thread safety: get tag sequence number before searches
  tag := fIsRevokedTag;
  // retrieve the AKID of this certificate (maybe SKID if self-signed)
  id := @cert.Signed.fRawAuthorityKeyIdentifier;
  if id^ = '' then
    id := @cert.Signed.fRawSubjectKeyIdentifier; // happens when self-signed
  // ask the fSignedCrl and fUnsignedCrl lists
  result := fSignedCrl.IsRevokedRaw(id^, cert.Signed.SerialNumber);
  if result = crrNotRevoked then
    result := fUnsignedCrl.IsRevokedRaw(id^, cert.Signed.SerialNumber);
  // cache the result into cert.fIsRevokedTag
  if result = crrNotRevoked then
    cert.fIsRevokedTag := tag // no need to test until next revocation
  else
    cert.fIsRevokedTag := -(integer(result) + 1); // -1..-11 to mark as revoked
    // as a nice side effect: once revoked, always revoked
end;

function TCryptStoreX509.IsRevokedX509(cert: TX509): TCryptCertRevocationReason;
var
  tag: integer;
begin
  // very quick resolution using the per-TX509 instance cache tag
  result := crrNotRevoked; // most common case is "known as not revoked"
  if cert = nil then
    exit;
  tag := cert.fIsRevokedTag;
  if tag <> fIsRevokedTag then // are we in sync with the store?
    if tag < 0 then
      result := TCryptCertRevocationReason(-(tag + 1)) // revoked
    else
      result := ComputeIsRevoked(cert); // ask once both TX509CrlList
end;

function TCryptStoreX509.IsRevoked(const cert: ICryptCert): TCryptCertRevocationReason;
var
  x: TCryptCert;
begin
  result := crrNotRevoked;
  if not Assigned(cert) then
    exit;
  x := cert.Instance;
  if x.InheritsFrom(TCryptCertX509Abstract) then
    result := IsRevokedX509(TCryptCertX509Abstract(x).fX509);
end;

function TCryptStoreX509.Add(const cert: ICryptCert): boolean;
begin
  result := (cert <> nil) and
            cert.Instance.InheritsFrom(TCryptCertX509Abstract) and
            fTrust.Add(cert);
end;

function TCryptStoreX509.AddFromBuffer(const Content: RawByteString): TRawUtf8DynArray;
var
  k: TPemKind;
  p: PUtf8Char;
  der: TCertDer;
  crl: TX509Crl;
  cert: ICryptCert;
  new: ICryptCerts;
  i: PtrInt;
begin
  result := nil;
  if IsPem(Content) then
  begin
    // expect certificate(s) and/or CRL(s) stored as (concatenated) PEM text
    p := pointer(Content);
    repeat
      der := NextPemToDer(p, @k);
      if der = '' then
        break;
      case k of
        pemUnspecified,
        pemCertificate:
          begin
            cert := fCache.Load(der);
            if cert <> nil then
              ChainAdd(new, cert);
          end;
        pemCrl:
          begin
            crl := TX509Crl.Create;
            try
              if crl.LoadFromDer(der) then
              begin
                if crl.SignatureValue = '' then
                  fUnsignedCrl.Add(crl)   // unsigned: from AddRevocation()
                else
                  fSignedCrl.Add(crl);    // signed by a CA
                inc(fIsRevokedTag);
                crl := nil; // owned by one of the two lists
              end;
            finally
              crl.Free;
            end;
          end;
      end;
    until false;
  end
  else
    // a single DER file should be a certificate
    new := fCache.Load([Content]);
  for i := 0 to high(new) do
    if Add(new[i]) then
      AddRawUtf8(result, new[i].GetSerial);
  if fIsRevokedTag < 0 then
    fIsRevokedTag := 0; // paranoid 31-bit overflow
end;

function TCryptStoreX509.Revoke(const Cert: ICryptCert;
  Reason: TCryptCertRevocationReason; RevocationDate: TDateTime): boolean;
var
  akid: RawUtf8;
begin
  result := false;
  if Cert = nil then
    exit;
  akid := Cert.GetAuthorityKey;
  if akid = '' then
    akid := Cert.GetSubjectKey; // self-signed certificate
  result := fUnsignedCrl.AddRevocation(
              akid, Cert.GetSerial, Reason, 0, RevocationDate);
  if not result then
    exit;
  inc(fIsRevokedTag);
  if fIsRevokedTag < 0 then
    fIsRevokedTag := 0; // paranoid 31-bit overflow
end;

function TCryptStoreX509.IsValid(const cert: ICryptCert;
  date: TDateTime): TCryptCertValidity;
var
  c: TCryptCert;
  x, xa: TX509;
  a, f: ICryptCert;
  skid, akid: PRawByteString;
  level: integer;
begin
  // validate this certificate context
  result := cvUnknownAuthority;
  if not Assigned(cert) then
    exit;
  c := cert.Instance;
  if (c = nil) or
     not c.InheritsFrom(TCryptCertX509Abstract) then
    exit;
  x := TCryptCertX509Abstract(c).fX509;
  if x = nil then
    exit;
  result := cvInvalidDate;
  if not x.Signed.IsValidDate(date) then
    exit;
  result := cvRevoked;
  if IsRevokedX509(x) <> crrNotRevoked then // has a TX509 cache
    exit;
  // search within our database of known certificates
  result := cvCorrupted;
  skid := @x.Signed.fRawSubjectKeyIdentifier;
  if skid^ = '' then
    exit; // we need a SKI
  f := fTrust.FindBySubjectKeyRaw(skid^);
  if (f <> nil) and
     (x.Compare(f.Handle, ccmBinary) <> 0) then
    exit; // this certificate was forged
  result := cvUnknownAuthority;
  if fTrust.Count = 0 then
    exit;
  if x.IsSelfSigned then
  begin
    if f <> nil then // self-signed certs should be known
      // verify the self signature of this trusted cert
      result := x.Verify(x, [], x.NotBefore);
    exit;
  end;
  // check all known issuers until we reach ValidDepth or a root anchor
  for level := 0 to ValidDepth do
  begin
    result := cvCorrupted;
    akid := @x.Signed.fRawAuthorityKeyIdentifier;
    if akid^ = '' then
      if x.IsSelfSigned then
        akid := skid // self-signed X.509 may have no AKI but IssuerDN=SubjectDN
      else
        exit; // missing AKI field
    result := cvUnknownAuthority;
    a := fTrust.FindBySubjectKeyRaw(akid^);
    if a = nil then
      exit;
    // verify the cert digital signature with the issuer public key
    xa := a.Handle;
    result := x.Verify(xa, [], x.NotBefore); // has a TX509 cache
    if result = cvValidSelfSigned then
    begin
      // we reached a root anchor: success
      if not cert.IsSelfSigned then
        result := cvValidSigned;
      exit;
    end
    else if result <> cvValidSigned then
      exit;
    // continue to the next level
    skid := akid;
    x := xa;
    result := cvRevoked;
    if IsRevokedX509(x) <> crrNotRevoked then
      exit;
  end;
  // if we reached as many level as requested, consider it done
  if cert.IsSelfSigned then
    result := cvValidSelfSigned
  else
    result := cvValidSigned;
end;

function TCryptStoreX509.Verify(const Signature: RawByteString;
  Data: pointer; Len: integer; IgnoreError: TCryptCertValidities;
  TimeUtc: TDateTime): TCryptCertValidity;
begin
  result := cvNotSupported; // we don't know which signing authority to use
end;

function TCryptStoreX509.Count: integer;
begin
  result := fTrust.Count;
end;

function TCryptStoreX509.CrlCount: integer;
begin
  result := fSignedCrl.Count + fUnsignedCrl.Count;
end;


{ **************** Registration of our X.509 Engine to the TCryptCert Factory }

function TX509Parse(const Cert: RawByteString; out Info: TX509Parsed): boolean;
var
  x: TX509;
begin
  x := TX509.Create;
  try
    result := x.LoadFromPem(Cert); // support PEM or DER input
    if result then
      x.ToParsedInfo(Info);
  finally
    x.Free;
  end;
end;

function X509Load(const Cert: RawByteString): ICryptCert;
var
  x: TX509;
  der: RawByteString;
  algo: TCryptCertAlgo;
begin
  result := nil;
  der := PemToDer(Cert);
  if not AsnDecChunk(der) then // basic input validation
    exit;
  x := TX509.Create;
  try
    if x.LoadFromDer(der) and
       (x.SignatureAlgorithm <> xsaNone) then
    begin
      if x.Signed.SubjectPublicKeyAlgorithm in
         [xkaMlKem512 .. xkaMlKem1024] then
        algo := CryptCertX509Kem[XKA_TO_CKA[x.Signed.SubjectPublicKeyAlgorithm]]
      else
      begin
        algo := CryptCertX509[X509SubjectAlgo(x)];
        if algo = nil then // fallback to issuer factory for conventional keys
          algo := CryptCertX509[XSA_TO_CAA[x.SignatureAlgorithm]];
      end;
      if algo <> nil then
        result := algo.FromHandle(x);
      if result <> nil then
        x := nil;
    end;
  finally
    x.Free;
  end;
end;

procedure RegisterX509;
var
  xsa: TXSignatureAlgorithm;
  caa: TCryptAsymAlgo;
begin
  for xsa := succ(low(xsa)) to high(xsa) do
    if (CryptCertX509[XSA_TO_CAA[xsa]] = nil) and
       (CryptPublicKey[XKA_TO_CKA[XSA_TO_XKA[xsa]]] <> nil) then
    begin
      caa := XSA_TO_CAA[xsa];
      CryptCertX509[caa] := TCryptCertAlgoX509.Create(xsa, '-int');
      if CryptCert[caa] = nil then
        CryptCert[caa] := CryptCertX509[caa];
    end;
end;

procedure InitializeUnit;
var
  o: TXExtension;
  c: TXCrlExtension;
  k: TXExtendedKeyUsage;
  x: TXSignatureAlgorithm;
  caa: TCryptAsymAlgo;
begin
  for o := succ(low(o)) to high(o) do
    AsnEncOidVar(XE_OID[o], XE_OID_ASN[o]);
  for c := succ(low(c)) to high(c) do
    AsnEncOidVar(XCE_OID[c], XCE_OID_ASN[c]);
  for k := succ(low(k)) to high(k) do
    AsnEncOidVar(XKU_OID[k], XKU_OID_ASN[k]);
  for x := succ(low(x)) to high(x) do
    AsnOidSeq(pointer(ASN1_OID_SIGNATURE[x]), XSA_OBJ_ASN[x], XSA_SEQ_ASN[x]);
  AsnEncOidVar(ASN1_OID_PKCS9_EXTREQ, PKCS9_EXTREQ_ASN);
  AsnEncOidVar(ASN1_OID_STATEMENT_OF_POSSESSION, STATEMENT_OF_POSSESSION_ASN);
  AsnOid(CMS_OID_AUTHENV, CMS_AUTHENV);
  AsnOid(CMS_OID_KEMORI, CMS_KEMORI);
  AsnOid(CMS_OID_DATA, CMS_DATA);
  CMS_HKDF256 := AsnSeq(AsnOid(CMS_OID_HKDF256));
  CMS_WRAP128 := AsnSeq(AsnOid(CMS_OID_WRAP128));
  CMS_WRAP256 := AsnSeq(AsnOid(CMS_OID_WRAP256));
  AsnOid(CMS_OID_GCM128, CMS_GCM128);
  AsnOid(CMS_OID_GCM256, CMS_GCM256);
  // register this unit to our high-level cryptographic catalog
  // 'x509-rs256-int' 'x509-ps256-int' and 'x509-es256-int' match this unit
  // ('x509-rs/ps384/512-int' methods seem superfluous so are not defined)
  TCryptCertAlgoX509.Create(xsaSha256Rsa,    {suffix=}'-int');
  TCryptCertAlgoX509.Create(xsaSha256RsaPss, {suffix=}'-int');
  TCryptCertAlgoX509.Create(xsaSha256Ecc256, {suffix=}'-int');
  // register 'x509-rs256' 'x509-rs384' 'x509-rs512' 'x509-ps256' 'x509-ps384'
  // 'x509-ps512' and 'x509-es256' certificates
  // - may be overriden by the faster mormot.crypt.openssl if included
  // - but still accessible from CryptCertX509[] global factories
  for x := succ(low(x)) to high(x) do
    if CryptPublicKey[XKA_TO_CKA[XSA_TO_XKA[x]]] <> nil then
    begin
      caa := XSA_TO_CAA[x];
      CryptCertX509[caa] := TCryptCertAlgoX509.Create(x, '');
      if CryptCert[caa] = nil then
        CryptCert[caa] := CryptCertX509[caa];
    end;
  // KEM certificates have no TCryptAsymAlgo: register by subject key, not CAA
  CryptCertX509Kem[ckaMlKem512] := TCryptCertAlgoX509.CreateKem(ckaMlKem512, '-int');
  CryptCertX509Kem[ckaMlKem768] := TCryptCertAlgoX509.CreateKem(ckaMlKem768, '-int');
  CryptCertX509Kem[ckaMlKem1024] := TCryptCertAlgoX509.CreateKem(ckaMlKem1024, '-int');
  // register 'x509-pki' store to our catalog
  CryptStoreX509 := TCryptStoreAlgoX509.Create('x509-pki');
  // use our class for X.509 parsing - unless mormot.crypt.openssl is included
  X509Parse := @TX509Parse;
end;


initialization
  InitializeUnit;

end.
