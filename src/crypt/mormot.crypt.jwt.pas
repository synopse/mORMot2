/// Framework Core JSON Web Tokens (JWT) Support
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.crypt.jwt;

{
  *****************************************************************************

   JSON Web Tokens (JWT) Implementation - see RFC 7797
    - Abstract JWT Parsing and Computation
    - JWT Implementation of HS* and S3* Symmetric Algorithms
    - JWT Implementation of ES256 Asymmetric Algorithm
    - JWT Implementation of RS256/RS384/RS512 Asymmetric Algorithms
    - TJwtCrypt Implementation via ICryptPublicKey/ICryptPrivateKey

   Uses optimized mormot.crypt.core.pas and mormot.crypt.ecc for its process.
   Include mormot.crypt.openssl.pas to support all other JWT algorithms.
   The TJwtCrypt class is the way to go to support JWT in your projects.

  *****************************************************************************
}

interface

{$I ..\mormot.defines.inc}

uses
  classes,
  sysutils,
  mormot.core.base,
  mormot.core.os,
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


{ **************** Abstract JWT Parsing and Computation }

type
  /// JWT Registered Claims, as defined in RFC 7519
  // - known registered claims have a specific name and behavior, and will be
  // handled automatically by TJwtAbstract
  // - corresponding field names are iss,sub,aud,exp,nbf,iat,jti - as defined
  // in JWT_CLAIMS_TEXT constant
  // - jrcIssuer identifies the server which originated the token, e.g.
  // "iss":"https://example.auth0.com/" when the token comes from Auth0 servers
  // - jrcSubject is the application-specific extent which is protected by this
  // JWT, e.g. an User or Resource ID, e.g. "sub":"auth0|57fe9f1bad961aa242870e"
  // - jrcAudience claims that the token is valid only for one or several
  // resource servers (may be a JSON string or a JSON array of strings), e.g.
  // "aud":["https://myshineyfileserver.sometld"] - TJwtAbstract will check
  // that the supplied "aud" field does match an expected list of identifiers
  // - jrcExpirationTime contains the Unix timestamp in seconds after which
  // the token must not be granted access, e.g. "exp":1477474667
  // - jrcNotBefore contains the Unix timestamp in seconds before which the
  // token must not be granted access, e.g. "nbf":147745438
  // - jrcIssuedAt contains the Unix timestamp in seconds when the token was
  // generated, e.g. "iat":1477438667
  // - jrcJwtID provides a unique identifier for the JWT, to prevent any replay;
  // TJwtAbstract.Compute will set an obfuscated TSynUniqueIdentifierGenerator
  // hexadecimal value stored as "jti" payload field
  // - jrcData does not reflect any RFC 7519 registered claim, it is set when
  // TJwtContent.data TDocVariant has been filled with some non-standard fields
  TJwtClaim = (
    jrcIssuer,
    jrcSubject,
    jrcAudience,
    jrcExpirationTime,
    jrcNotBefore,
    jrcIssuedAt,
    jrcJwtID,
    jrcData);

  /// set of JWT Registered Claims, as in TJwtAbstract.Claims
  TJwtClaims = set of TJwtClaim;

  /// Exception raised when running JSON Web Tokens
  EJwtException = class(ESynException);

  /// TJwtContent.result codes after TJwtAbstract.Verify method call
  TJwtResult = (
    jwtValid,
    jwtNoToken,
    jwtWrongFormat,
    jwtInvalidAlgorithm,
    jwtInvalidPayload,
    jwtUnexpectedClaim,
    jwtMissingClaim,
    jwtUnknownAudience,
    jwtExpired,
    jwtNotBeforeFailed,
    jwtInvalidIssuedAt,
    jwtInvalidID,
    jwtInvalidSignature);

  //// set of TJwtContent.result codes
  TJwtResults = set of TJwtResult;

  /// JWT decoded content, as processed by TJwtAbstract
  // - optionally cached in memory
  TJwtContent = record
    /// store latest Verify() result
    result: TJwtResult;
    /// set of known/registered claims, as stored in the JWT payload
    claims: TJwtClaims;
    /// match TJwtAbstract.Audience[] indexes for reg[jrcAudience]
    // - is not decoded if joNoAudienceCheck option was defined
    audience: set of 0..15;
    /// known/registered claims UTF-8 values, as stored in the JWT payload
    // - e.g. reg[jrcSubject]='1234567890' and reg[jrcIssuer]='' for
    // $ {"sub": "1234567890","name": "John Doe","admin": true}
    // - jrcData claim is stored in the data TDocVariant field
    reg: array[low(TJwtClaim)..jrcJwtID] of RawUtf8;
    /// custom/unregistered claim values, as stored in the JWT payload
    // - registered claims will be available from reg[], not in this field
    // - e.g. data.U['name']='John Doe' and data.B['admin']=true for
    // $ {"sub": "1234567890","name": "John Doe","admin": true}
    // but data.U['sub'] if not defined, and reg[jrcSubject]='1234567890'
    data: TDocVariantData;
    /// match the jrcJwtID "jti" claim 64-bit desobfuscated value
    // - is not decoded if joNoJwtIDCheck option was defined
    id: TSynUniqueIdentifierBits;
    /// internal cache context: exclusions supplied to Verify()
    cacheexcluded: TJwtClaims;
  end;

  /// pointer to a JWT decoded content, as processed by TJwtAbstract
  PJwtContent = ^TJwtContent;

  /// used to store a list of JWT decoded content
  // - as used e.g. by TJwtAbstract cache
  TJwtContentDynArray = array of TJwtContent;

  /// available options for TJwtAbstract process
  // - joHeaderParse won't expect a fixed '{"alg":"%","typ":"JWT"}' header, but
  // parse for any valid variant (slower)
  // - joAllowUnexpectedClaims won't reject JWT with unknown TJwtAbstract.Claims
  // - joAllowUnexpectedAudience won't reject JWT with unknown "aud" item(s)
  // - joNoJwtIDGenerate won't compute a new "jti" item, but expect it to be
  // supplied as a DataNameValue pair to TJwtAbstract.Compute()
  // - joNoJwtIDCheck won't decode/deobfuscate the "jti" item
  // - joNoAudienceCheck won't decode and check the "aud" - so is faster
  // - joDoubleInData will allow double floting point values in TJwtContent.data
  // - joAllClaimsInData will append all claims into TJwtContent.data
  TJwtOption = (
    joHeaderParse,
    joAllowUnexpectedClaims,
    joAllowUnexpectedAudience,
    joNoJwtIDGenerate,
    joNoJwtIDCheck,
    joNoAudienceCheck,
    joDoubleInData,
    joAllClaimsInData);

  /// store options for TJwtAbstract process
  TJwtOptions = set of TJwtOption;

  /// abstract parent class for implementing JSON Web Tokens
  // - to represent claims securely between two parties, as defined in industry
  // standard @http://tools.ietf.org/html/rfc7519
  // - you should never use this abstract class directly, but e.g. TJwtHS256,
  // TJwtHS384, TJwtHS512 or TJwtEs256 inherited classes
  // - for security reasons, one inherited class is implementing a single
  // algorithm, as is very likely to be the case on production: you pickup one
  // "alg", then you stick to it; if your server needs more than one algorithm
  // for compatibility reasons, use a separate key and URI - this design will
  // reduce attack surface, and fully avoid weaknesses as described in
  // @https://auth0.com/blog/critical-vulnerabilities-in-json-web-token-libraries
  // and @http://tools.ietf.org/html/rfc7518#section-8.5
  TJwtAbstract = class(TSynPersistent)
  protected
    fAlgorithm: RawUtf8;
    fHeader: RawUtf8;
    fHeaderB64: RawUtf8;
    fClaims: TJwtClaims;
    fOptions: TJwtOptions;
    fAudience: TRawUtf8DynArray;
    fIDGen: TSynUniqueIdentifierGenerator;
    fExpirationSeconds: integer;
    fVerifyTimeToleranceSeconds: integer;
    fCacheTimeoutSeconds: integer;
    fCacheResults: TJwtResults;
    fCache: TSynDictionary; // TRawUtf8DynArray/TJwtContentDynArray
    procedure SetCacheTimeoutSeconds(value: integer); virtual;
    procedure SetCacheResults(res: TJwtResults);
    procedure SetOptions(value: TJwtOptions);
    procedure SetVerifyTimeToleranceSeconds(value: integer);
    function PayloadToJson(const DataNameValue: array of const;
      const Issuer, Subject, Audience: RawUtf8; NotBefore: TDateTime;
      ExpirationMinutes: cardinal): RawUtf8; virtual;
    function GetCurrentUnixTime: TUnixTime; virtual; // for testing
    function CheckAgainstActualTimestamp(var Jwt: TJwtContent): boolean;
    procedure ParsePayload(P: PUtf8Char; var Jwt: TJwtContent;
      excluded: TJwtClaims);
    // abstract methods which should be overriden by inherited classes
    function ComputeSignature(const headpayload: RawUtf8): RawUtf8; virtual;
    function CheckSignature(headpayload: PValuePUtf8Char;
      const signature: RawByteString): TJwtResult; virtual;
  public
    /// initialize the JWT processing instance
    // - the supplied set of claims are expected to be defined in the JWT payload
    // - aAudience are the allowed values for the jrcAudience claim
    // - aExpirationMinutes is the deprecation time for the jrcExpirationTime claim
    // - aIDIdentifier and aIDObfuscationKey/aIDObfuscationKeyNewKdf are passed
    // to a TSynUniqueIdentifierGenerator instance used for jrcJwtID claim
    constructor Create(const aAlgorithm: RawUtf8; aClaims: TJwtClaims;
      const aAudience: array of RawUtf8; aExpirationMinutes: integer;
      aIDIdentifier: TSynUniqueIdentifierProcess = 0; aIDObfuscationKey: RawUtf8 = '';
      aIDObfuscationKeyNewKdf: integer = 0); reintroduce;
    /// finalize the instance
    destructor Destroy; override;
    /// compute a new JWT for a given payload
    // - here the data payload is supplied as Name,Value pairs - by convention,
    // some registered Names (see TJwtClaim) should not be used here, and private
    // claims names are expected to be short (typically 3 chars), or an URI
    // - depending on the instance Claims, you should also specify associated
    // Issuer, Subject, Audience and NotBefore values; expected 'exp', 'nbf',
    // 'iat', 'jti' claims will also be generated and included, if needed
    // - you can override the aExpirationMinutes value as defined in Create()
    // - Audience is usually a single text, serialized as a JSON string, but
    // if the value supplied starts with '[', it is expected to be an array
    // of text values, already serialized as a JSON array of strings
    // - this method is thread-safe
    function Compute(const DataNameValue: array of const;
      const Issuer: RawUtf8 = ''; const Subject: RawUtf8 = '';
      const Audience: RawUtf8 = ''; NotBefore: TDateTime = 0;
      ExpirationMinutes: integer = 0; Signature: PRawUtf8 = nil): RawUtf8;
    /// compute a HTTP Authorization header containing a JWT for a given payload
    // - just a wrapper around Compute(), returned the HTTP header value:
    // $ Authorization: <HttpAuthorizationHeader>
    // following the expected pattern:
    // $ Authorization: Bearer <Token>
    // - this method is thread-safe
    function ComputeAuthorizationHeader(const DataNameValue: array of const;
      const Issuer: RawUtf8 = ''; const Subject: RawUtf8 = '';
      const Audience: RawUtf8 = ''; NotBefore: TDateTime = 0;
      ExpirationMinutes: integer = 0): RawUtf8;
    /// check a JWT value, and its signature
    // - will validate all expected Claims (minus ExcludedClaims optional
    // parameter, jrcData being for JWT.data), and the associated signature
    // - verification state is returned in JWT.result (jwtValid for a valid JWT),
    // together with all parsed payload information
    // - supplied JWT is transmitted e.g. in HTTP header:
    // $ Authorization: Bearer <Token>
    // - this method is thread-safe
    procedure Verify(const Token: RawUtf8; out Jwt: TJwtContent;
      ExcludedClaims: TJwtClaims = []); overload;
    /// check a JWT value, and its signature
    // - will validate all expected Claims, and the associated signature
    // - verification state is returned as function result
    // - supplied JWT is transmitted e.g. in HTTP header:
    // $ Authorization: Bearer <Token>
    // - this method is thread-safe
    function Verify(const Token: RawUtf8): TJwtResult; overload;
    /// check a HTTP Authorization header value as JWT, and its signature
    // - will validate all expected Claims, and the associated signature
    // - verification state is returned in Jwt.result (jwtValid for a valid JWT),
    // together with all parsed payload information
    // - expect supplied HttpAuthorizationHeader as transmitted in HTTP header:
    // $ Authorization: <HttpAuthorizationHeader>
    // - this method is thread-safe
    function VerifyAuthorizationHeader(const HttpAuthorizationHeader: RawUtf8;
      out Jwt: TJwtContent): boolean; overload;
    /// internal method to parse a token according to this JWT expectations
    // - without any cache, digital signature nor time consistency check
    // - as called internally by Verify(), which is the preferred method to call
    // - see also the associated ParseJwt() function
    procedure Parse(const Token: RawUtf8; var Jwt: TJwtContent;
      headpayload: PValuePUtf8Char = nil; signature: PRawByteString = nil;
      excluded: TJwtClaims = []); virtual;
    /// in-place decoding and quick check of the JWT header and paylod
    // - it won't check the signature, only the header and payload
    // - the header's algorithm is checked against ExpectedAlgo (if not '')
    // - it will parse the JWT payload and check for its expiration, and some
    // mandatory fied values - you can optionally retrieve the Expiration time,
    // the ending Signature, and/or the Payload decoded as TDocVariant
    // - TimeTolerance allows to define some grace delay for "nbf"/"exp" fields
    // - may be used on client side to quickly validate a JWT received from
    // server, without knowing the exact algorithm or secret keys
    class function VerifyPayload(const Token,
      ExpectedAlgo, ExpectedSubject, ExpectedIssuer, ExpectedAudience: RawUtf8;
      Expiration: PUnixTime; Signature, Subject, Issuer, HeadPayload: PRawUtf8;
      Payload: PVariant = nil;
      IgnoreTime: boolean = false; TimeTolerance: TUnixTime = 15): TJwtResult;
    /// in-place decoding of the JWT header, returning the algorithm
    // - checking there is a payload and a signature, without decoding them
    // - could be used to quickly check if a token is likely to be a JWT
    class function ExtractAlgo(const Token: RawUtf8): RawUtf8;
    /// in-place check of the JWT header algorithm
    // - just a wrapper around PropNameEquals(MatchAlgo(Token), Algo);
    class function MatchAlgo(const Token, Algo: RawUtf8): boolean;
  published
    /// the name of the algorithm used by this instance (e.g. 'HS256')
    property Algorithm: RawUtf8
      read fAlgorithm;
    /// allow to tune the Verify and Compute method process
    property Options: TJwtOptions
      read fOptions write SetOptions;
    /// the JWT Registered Claims, as implemented by this instance
    // - Verify() method will ensure all claims are defined in the payload,
    // then fill TJwtContent.reg[] with all corresponding values
    property Claims: TJwtClaims
      read fClaims;
    /// the period, in seconds, for the "exp" claim
    property ExpirationSeconds: integer
      read fExpirationSeconds;
    /// allow to relax the "exp" and "nbf" claims against current timestamp
    // - default is 30 seconds, to allow small clock sync issue between nodes
    property VerifyTimeToleranceSeconds: integer
      read fVerifyTimeToleranceSeconds write SetVerifyTimeToleranceSeconds;
    /// the audience string values associated with this instance
    // - will be checked by Verify() method, and set in TJwtContent.audience
    property Audience: TRawUtf8DynArray
      read fAudience;
    /// delay of optional in-memory cache of Verify() TJwtContent
    // - equals 0 by default, i.e. cache is disabled
    // - may be useful if the signature process is very resource consumming
    // (e.g. for TJwtEs256 or even HMAC-SHA-256) - see also CacheResults
    // - each time this property is assigned, internal cache content is flushed
    property CacheTimeoutSeconds: integer
      read fCacheTimeoutSeconds write SetCacheTimeoutSeconds;
    /// which TJwtContent.result should be stored in in-memory cache
    // - default is [jwtValid, jwtNotBeforeFailed]
    // - cached temporal failures are rechecked before signature verification
    // - you may also include jwtInvalidSignature
    // if signature checking uses a lot of resources
    // - only used if CacheTimeoutSeconds>0
    property CacheResults: TJwtResults
      read fCacheResults write SetCacheResults;
    /// access to the low-level generator associated with jrcJwtID "jti" claim
    property IDGen: TSynUniqueIdentifierGenerator
      read fIDGen;
  end;

  /// class-reference type (metaclass) of a JWT algorithm process
  TJwtAbstractClass = class of TJwtAbstract;

   /// abstract parent class for implementing JWT with asymmetric cryptography
  TJwtAsym = class(TJwtAbstract)
  public
    /// returns the algorithm used to compute the JWT digital signature
    class function GetAsymAlgo: TCryptAsymAlgo; virtual; abstract;
  end;

  /// implements JSON Web Tokens using 'none' algorithm
  // - as defined in @http://tools.ietf.org/html/rfc7518 paragraph 3.6
  // - you should never use this weak algorithm in production, unless your
  // communication is already secured by other means, and use JWT as cookies
  TJwtNone = class(TJwtAbstract)
  protected
    function CheckSignature(headpayload: PValuePUtf8Char;
      const signature: RawByteString): TJwtResult; override;
  public
    /// initialize the JWT processing using the 'none' algorithm
    // - the supplied set of claims are expected to be defined in the JWT payload
    // - aAudience are the allowed values for the jrcAudience claim
    // - aExpirationMinutes is the deprecation time for the jrcExpirationTime claim
    // - aIDIdentifier and aIDObfuscationKey/aIDObfuscationKeyNewKdf are passed
    // to a TSynUniqueIdentifierGenerator instance used for jrcJwtID claim
    constructor Create(aClaims: TJwtClaims; const aAudience: array of RawUtf8;
      aExpirationMinutes: integer = 0;
      aIDIdentifier: TSynUniqueIdentifierProcess = 0;
      aIDObfuscationKey: RawUtf8 = '';
      aIDObfuscationKeyNewKdf: integer = 0); reintroduce;
  end;


const
  /// the text field names of the registerd claims, as defined by RFC 7519
  // - see TJwtClaim enumeration and TJwtClaims set
  // - RFC standard expects those to be case-sensitive
  JWT_CLAIMS_TEXT: array[TJwtClaim] of RawUtf8 = (
    'iss',    // jrcIssuer
    'sub',    // jrcSubject
    'aud',    // jrcAudience
    'exp',    // jrcExpirationTime
    'nbf',    // jrcNotBefore
    'iat',    // jrcIssuedAt
    'jti',    // jrcJwtID
    'data');  // jrcData

  /// the maximum size, in chars, of a JWT
  // - is the only size limit of TJwtAbstract.Compute and TJwtAbstract.Verify
  // - so that 'Authorization: Bearer <jwt>' fits in the 8190 bytes of a HTTP
  // header line, as accepted by our THttpServer and THttpAsyncServer, and by
  // the default settings of Apache or nginx
  // - 4096 was not enough for the 4412 or 6170 base-64 chars of a ML-DSA-65
  // or ML-DSA-87 signature
  JWT_MAXSIZE = 8168;

function ToText(res: TJwtResult): PShortString; overload;
function ToCaption(res: TJwtResult): string; overload;
function ToText(claim: TJwtClaim): PShortString; overload;
function ToText(claims: TJwtClaims): ShortString; overload;

/// try to recognize a JWT from a supplied text, which may be an URI
// - will ignore any trailing spaces, then extract any ending Base64-URI encoded
// text which matches the JWT 'algo.payload.sign' layout
// - returns '' if no JWT-like pattern was found
// - it won't validate the exact JWT format, nor any signature, only guess if
// there is a chance the supplied text contains a JWT, and extract it
function ParseTrailingJwt(const aText: RawUtf8; noDotCheck: boolean = false): RawUtf8;

/// raw parsing of a JWT into its main fields (without signature or timestamp check)
function ParseJwt(const aToken: RawUtf8; var aInfo: TJwtContent;
  aOptions: TJwtOptions = []): TJwtResult;


{ **************** JWT Implementation of HS and S3 Algorithms }

type
  /// abstract parent of JSON Web Tokens using HMAC-SHA2 or SHA-3 algorithms
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - digital signature will be processed by an internal TSynSigner instance
  // - never use this abstract class, but any inherited class, or
  // JWT_CLASS[].Create to instantiate a JWT process from a given algorithm
  TJwtSynSignerAbstract = class(TJwtAbstract)
  protected
    fSignPrepared: TSynSigner;
    function GetAlgo: TSignAlgo; virtual; abstract;
    function ComputeSignature(const headpayload: RawUtf8): RawUtf8; override;
    function CheckSignature(headpayload: PValuePUtf8Char;
      const signature: RawByteString): TJwtResult; override;
    function GetSignatureSize: integer;
      {$ifdef HASINLINE} inline; {$endif}
    function GetSignatureAlgo: TSignAlgo;
      {$ifdef HASINLINE} inline; {$endif}
  public
    /// initialize the JWT processing using SHA3 algorithm
    // - the supplied set of claims are expected to be defined in the JWT payload
    // - the supplied secret text will be used to compute the digital signature,
    // directly if aSecretPbkdf2Round=0, or via PBKDF2 iterative key derivation
    // if some number of rounds were specified
    // - aAudience are the allowed values for the jrcAudience claim
    // - aExpirationMinutes is the deprecation time for the jrcExpirationTime claim
    // - aIDIdentifier and aIDObfuscationKey/aIDObfuscationKeyNewKdf are passed
    // to a TSynUniqueIdentifierGenerator instance used for jrcJwtID claim
    // - optionally return the PBKDF2 derivated key for aSecretPbkdf2Round>0
    constructor Create(const aSecret: RawUtf8; aSecretPbkdf2Round: integer;
      aClaims: TJwtClaims; const aAudience: array of RawUtf8;
      aExpirationMinutes: integer = 0;
      aIDIdentifier: TSynUniqueIdentifierProcess = 0;
      aIDObfuscationKey: RawUtf8 = '';
      aIDObfuscationKeyNewKdf: integer = 0;
      aPBKDF2Secret: PHash512Rec = nil); reintroduce;
    /// finalize the instance
    destructor Destroy; override;
    /// low-level read access to the internal signature structure
    property SignPrepared: TSynSigner
      read fSignPrepared;
    /// the digital signature size, in bytes
    property SignatureSize: integer
      read GetSignatureSize;
    /// the TSynSigner raw algorithm used for digital signature
    property SignatureAlgo: TSignAlgo
      read GetSignatureAlgo;
  end;

  /// meta-class for TJwtSynSignerAbstract creations
  TJwtSynSignerAbstractClass = class of TJwtSynSignerAbstract;


type
  /// implements JSON Web Tokens using non-standard 'HS1' (HMAC SHA-1) algorithm
  // - resulting signature size will be of 160 bits
  TJwtHS1 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// implements JSON Web Tokens using 'HS224' (HMAC SHA-224) algorithm
  // - resulting signature size will be of 224 bits
  TJwtHS224 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// implements JSON Web Tokens using 'HS256' (HMAC SHA-256) algorithm
  // - as defined in @http://tools.ietf.org/html/rfc7518 paragraph 3.2
  // - our HMAC SHA-256 implementation used is thread safe, and very fast
  // (x86: 3us, x64: 2.5us) so cache is not needed
  // - resulting signature size will be of 256 bits
  TJwtHS256 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// implements JSON Web Tokens using 'HS384' (HMAC SHA-384) algorithm
  // - as defined in @http://tools.ietf.org/html/rfc7518 paragraph 3.2
  // - our HMAC SHA-384 implementation used is thread safe, and very fast
  // even on x86 (if the CPU supports SSE3 opcodes)
  // - resulting signature size will be of 384 bits
  TJwtHS384 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// implements JSON Web Tokens using 'HS512' (HMAC SHA-512) algorithm
  // - as defined in @http://tools.ietf.org/html/rfc7518 paragraph 3.2
  // - our HMAC SHA-512 implementation used is thread safe, and very fast
  // even on x86 (if the CPU supports SSE3 opcodes)
  // - resulting signature size will be of 512 bits
  TJwtHS512 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// experimental JSON Web Tokens using 'S3224' (SHA3-224) algorithm
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - resulting signature size will be of 224 bits
  TJwtS3224 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// experimental JSON Web Tokens using 'S3256' (SHA3-256) algorithm
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - resulting signature size will be of 256 bits
  TJwtS3256 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// experimental JSON Web Tokens using 'S3384' (SHA3-384) algorithm
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - resulting signature size will be of 384 bits
  TJwtS3384 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// experimental JSON Web Tokens using 'S3512' (SHA3-512) algorithm
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - resulting signature size will be of 512 bits
  TJwtS3512 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// experimental JSON Web Tokens using 'S3S128' (SHA3-SHAKE128) algorithm
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - resulting signature size will be of 256 bits
  TJwtS3S128 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;

  /// experimental JSON Web Tokens using 'S3S256' (SHA3-SHAKE256) algorithm
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  // but could be used as a safer (and sometimes faster) alternative to HMAC-SHA2
  // - resulting signature size will be of 512 bits
  TJwtS3S256 = class(TJwtSynSignerAbstract)
  protected
    function GetAlgo: TSignAlgo; override;
  end;


const
  /// how TJwtSynSignerAbstract algorithms are identified in the JWT
  // - SHA-1 is non-standard and may suffer from collisions so should not be used
  // on production even if it is likely to be the fastest (especially with SHA-NI)
  // - SHA-3 is not yet officially defined in @http://tools.ietf.org/html/rfc7518
  JWT_TEXT: array[TSignAlgo] of RawUtf8 = (
    'HS1',
    'HS256',
    'HS384',
    'HS512',
    'S3224',
    'S3256',
    'S3384',
    'S3512',
    'S3S128',
    'S3S256',
    'HS224');

  /// able to instantiate any of the TJwtSynSignerAbstract instance expected
  // - SHA-1 and SHA-3 algorithms are non-standard so are for internal use only
  // - typical use is the following:
  // ! result := JWT_CLASS[algo].Create(master, round, claims, [], expirationMinutes);
  JWT_CLASS: array[TSignAlgo] of TJwtSynSignerAbstractClass = (
    TJwtHS1,
    TJwtHS256,
    TJwtHS384,
    TJwtHS512,
    TJwtS3224,
    TJwtS3256,
    TJwtS3384,
    TJwtS3512,
    TJwtS3S128,
    TJwtS3S256,
    TJwtHS224);


{ ************** JWT Implementation of ES256 Algorithm }

type
  /// implements JSON Web Tokens using 'ES256' algorithm
  // - i.e. ECDSA using the P-256 curve and the SHA-256 hash algorithm
  // - as defined in http://tools.ietf.org/html/rfc7518 paragraph 3.4
  // - since ECDSA signature and verification is CPU consumming (especially
  // under x86) you may enable CacheTimeoutSeconds
  // - will use the OpenSSL library if available - about 5 times faster than
  // our pascal/asm code - here are some numbers on x86_64:
  // $ TJwtEs256 pascal:  100 ES256 in 33.57ms i.e. 2.9K/s, aver. 335us
  // $ TJwtEs256 OpenSSL: 100 ES256 in 6.90ms i.e. 14.1K/s, aver. 69us
  // - our direct OpenSSL access is even slightly faster than TJwtEs256Osl:
  // $ TJwtEs256Osl:      100 ES256 in 8.64ms i.e. 11.3K/s, aver. 86us
  TJwtEs256 = class(TJwtAsym)
  protected
    fCertificate: TEccCertificate;
    fVerify: TEcc256r1VerifyAbstract; // includes pre-computed public key
    fOwnCertificate: boolean;
    function ComputeSignature(const headpayload: RawUtf8): RawUtf8; override;
    function CheckSignature(headpayload: PValuePUtf8Char;
      const signature: RawByteString): TJwtResult; override;
  public
    /// initialize the JWT processing instance using ECDSA P-256 algorithm
    // - the supplied set of claims are expected to be defined in the JWT payload
    // - the supplied ECC certificate should be a TEccCertificate storing the
    // public key needed for Verify(), or a TEccCertificateSecret storing also
    // the private key required by Compute()
    // - aCertificate is owned by this instance if property OwnCertificate is true
    // - aAudience are the allowed values for the jrcAudience claim
    // - aExpirationMinutes is the deprecation time for the jrcExpirationTime claim
    // - aIDIdentifier and aIDObfuscationKey/aIDObfuscationKeyNewKdf are passed
    // to a TSynUniqueIdentifierGenerator instance used for jrcJwtID claim
    constructor Create(aCertificate: TEccCertificate; aClaims: TJwtClaims;
      const aAudience: array of RawUtf8; aExpirationMinutes: integer = 0;
      aIDIdentifier: TSynUniqueIdentifierProcess = 0;
      aIDObfuscationKey: RawUtf8 = '';
      aIDObfuscationKeyNewKdf: integer = 0); reintroduce;
    /// finalize the instance
    destructor Destroy; override;
    /// overriden to return caaES256
    class function GetAsymAlgo: TCryptAsymAlgo; override;
    /// access to the associated TEccCertificate instance
    // - which may be a TEccCertificateSecret for Compute() private key
    property Certificate: TEccCertificate
      read fCertificate;
    /// if the associated TEccCertificate is to be owned by this instance
    property OwnCertificate: boolean
      read fOwnCertificate write fOwnCertificate;
  end;


{ ************** JWT Implementation of RS256/RS384/RS512 Algorithms }

type
  /// abstract parent for JSON Web Tokens using our mormot.crypt.rsa unit
  // - inherited TJwtRs256/TJwtRs384/TJwtRs512 classes implement proper
  // RS256/RS384/RS512 algorithms as defined in https://jwt.io
  TJwtRsa = class(TJwtAsym)
  protected
    fRsa: TRsa;
    fHash: THashAlgo;
    function ComputeSignature(const headpayload: RawUtf8): RawUtf8; override;
    function CheckSignature(headpayload: PValuePUtf8Char;
      const signature: RawByteString): TJwtResult; override;
  public
    /// initialize the JWT processing instance calling SetAlgorithm abstract method
    // - should supply one RSA key, eigher private or public, in PEM or raw DER
    // binary format, of at least 2048-bit (as required by NIST SP800-131A) but
    // it could be 3072-bit for support up to 2030
    // - the supplied set of claims are expected to be defined in the JWT payload
    // - aAudience are the allowed values for the jrcAudience claim
    // - aExpirationMinutes is the deprecation time for the jrcExpirationTime claim
    // - aIDIdentifier and aIDObfuscationKey/aIDObfuscationKeyNewKdf are passed
    // to a TSynUniqueIdentifierGenerator instance used for jrcJwtID claim
    constructor Create(const aKey: RawByteString; aClaims: TJwtClaims;
      const aAudience: array of RawUtf8; aExpirationMinutes: integer = 0;
      aIDIdentifier: TSynUniqueIdentifierProcess = 0;
      aIDObfuscationKey: RawUtf8 = ''; aIDObfuscationKeyNewKdf: integer = 0);
      reintroduce;
    /// finalize this JWT instance and its stored key
    destructor Destroy; override;
    /// access to the low-level associated TRsa instance
    property Rsa: TRsa
      read fRsa;
  end;

  /// meta-class of TJwtRsa classes
  TJwtRsaClass = class of TJwtRsa;

  /// implements 'RS256' RSA algorithm over SHA-256
  // - you may consider faster TJwtRs256Osl from mormot.crypt.openssl instead
  TJwtRs256 = class(TJwtRsa)
  public
    class function GetAsymAlgo: TCryptAsymAlgo; override;
  end;

  /// implements 'RS384' RSA algorithm over SHA-384
  // - you may consider faster TJwtRs384Osl from mormot.crypt.openssl instead
  TJwtRs384 = class(TJwtRsa)
  public
    class function GetAsymAlgo: TCryptAsymAlgo; override;
  end;

  /// implements 'RS512' RSA algorithm over SHA-512
  // - you may consider faster TJwtRs512Osl from mormot.crypt.openssl instead
  TJwtRs512 = class(TJwtRsa)
  public
    class function GetAsymAlgo: TCryptAsymAlgo; override;
  end;

  /// implements 'PS256' PSA algorithm over SHA-256
  // - you may consider faster TJwtPs256Osl from mormot.crypt.openssl instead
  TJwtPs256 = class(TJwtRsa)
  public
    class function GetAsymAlgo: TCryptAsymAlgo; override;
  end;

  /// implements 'PS384' PSA algorithm over SHA-384
  // - you may consider faster TJwtPs384Osl from mormot.crypt.openssl instead
  TJwtPs384 = class(TJwtRsa)
  public
    class function GetAsymAlgo: TCryptAsymAlgo; override;
  end;

  /// implements 'PS512' PSA algorithm over SHA-512
  // - you may consider faster TJwtPs512Osl from mormot.crypt.openssl instead
  TJwtPs512 = class(TJwtRsa)
  public
    class function GetAsymAlgo: TCryptAsymAlgo; override;
  end;


{ *********** JWT Implementation via ICryptPublicKey/ICryptPrivateKey Factories }

type
  /// implements JSON Web Tokens using ICryptPublicKey/ICryptPrivateKey wrappers
  // - this may be the easiest way to work with JWT in our framework
  // - you may try the other dedicated classes, from this unit (TJwtEs256 ..
  // TJwtPs512) or from mormot.crypt.openssl (the TJwt*Osl classes) but this
  // class seems to be the fastest, cleanest, and with the less overhead
  TJwtCrypt = class(TJwtAbstract)
  protected
    fAsymAlgo: TCryptAsymAlgo;
    fKeyAlgo: TCryptKeyAlgo;
    fPublicKey: ICryptPublicKey;
    fPrivateKey: ICryptPrivateKey;
    function ComputeSignature(const headpayload: RawUtf8): RawUtf8; override;
    function CheckSignature(headpayload: PValuePUtf8Char;
      const signature: RawByteString): TJwtResult; override;
  public
    /// check if a given algorithm is supported by this class
    // - just a wrapper to check that CryptPublicKey[aAlgo] factory do exist
    class function Supports(aAlgo: TCryptAsymAlgo): boolean;
    /// initialize this JWT instance from a supplied public key and algorithm
    // - aPublicKey is expected to be a public key in PEM or DER format, but
    // a private key with no password encryption is also accepted here
    // - if no aPublicKey is supplied, it will generate a new key pair and the
    // PublicKey/PrivateKey properties could be used for proper persistence
    // (warning: generating a key pair could be very slow with RSA/RSAPSS)
    // - the supplied set of claims are expected to be defined in the JWT payload
    // - aAudience are the allowed values for the jrcAudience claim
    // - aExpirationMinutes is the deprecation time for the jrcExpirationTime claim
    // - aIDIdentifier and aIDObfuscationKey/aIDObfuscationKeyNewKdf are passed
    // to a TSynUniqueIdentifierGenerator instance used for jrcJwtID claim
    constructor Create(aAlgo: TCryptAsymAlgo; const aPublicKey: RawByteString;
      aClaims: TJwtClaims; const aAudience: array of RawUtf8;
      aExpirationMinutes: integer = 0; aIDIdentifier: TSynUniqueIdentifierProcess = 0;
      aIDObfuscationKey: RawUtf8 = ''; aIDObfuscationKeyNewKdf: integer = 0);
      reintroduce;
    /// add a private key to this instance execution context
    // - so that the Compute() method could be used
    // - will check that the supplied private key do match aPublicKey as
    // supplied to the constructor
    function LoadPrivateKey(const aPrivateKey: RawByteString;
      const aPassword: SpiUtf8 = ''): boolean;
    /// the asymmetric algorithm with hashing, as supplied to the constructor
    property AsymAlgo: TCryptAsymAlgo
      read fAsymAlgo;
    /// the asymmetric key algorithm of this instance
    property KeyAlgo: TCryptKeyAlgo
      read fKeyAlgo;
    /// low-level access to the associated public key, as supplied to Create()
    property PublicKey: ICryptPublicKey
      read fPublicKey;
    /// low-level access to an associated private key
    // - if you want the Compute method to be able to sign a new JWT, you should
    // either call LoadPrivateKey() or initialize and assign to this property
    // a ICryptPrivateKey instance
    property PrivateKey: ICryptPrivateKey
      read fPrivateKey write fPrivateKey;
  end;


implementation


{ **************** Abstract JWT Parsing and Computation }

var
  _TJwtResult: array[TJwtResult] of PShortString;
  _TJwtClaim:  array[TJwtClaim]  of PShortString;

function ToText(res: TJwtResult): PShortString;
begin
  result := _TJwtResult[res];
end;

function ToCaption(res: TJwtResult): string;
begin
  GetCaptionFromTrimmed(_TJwtResult[res], result);
end;

function ToText(claim: TJwtClaim): PShortString;
begin
  result := _TJwtClaim[claim];
end;

function ToText(claims: TJwtClaims): ShortString;
begin
  GetSetNameShort(TypeInfo(TJwtClaims), claims, result);
end;

function ParseTrailingJwt(const aText: RawUtf8; noDotCheck: boolean): RawUtf8;
var
  txtlen, beg, dotcount: PtrInt;
  tc: PTextCharSet;
begin
  FastAssignNew(result); // no JWT found
  txtlen := length(aText);
  while (txtlen > 10) and
        (aText[txtlen] <= ' ') do // trim right
    dec(txtlen);
  beg := txtlen + 1;
  dotcount := 0;
  tc := @TEXT_CHARS;
  while (beg > 1) and
        (tcURIUnreserved in tc[aText[beg - 1]]) do // search backward end of JWT
  begin
    dec(beg);
    if aText[beg] = '.' then
      inc(dotcount);
  end;
  dec(txtlen, beg - 1);
  if not noDotCheck then
    if (dotcount <> 2) or
       (txtlen <= 10) then
      exit;
  result := copy(aText, beg, txtlen); // trim base64 encoded part
end;

function ParseJwt(const aToken: RawUtf8; var aInfo: TJwtContent;
  aOptions: TJwtOptions): TJwtResult;
var
  algo: RawUtf8;
  jwt: TJwtAbstract;
begin
  algo := TJwtAbstract.ExtractAlgo(aToken);
  if algo = '' then
  begin
    RecordZero(@aInfo, TypeInfo(TJwtContent));
    aInfo.result := jwtInvalidAlgorithm;
  end
  else
  begin
    jwt := TJwtAbstract.Create(algo, [], [], 0);
    try
      jwt.Options := aOptions + [joHeaderParse, joAllowUnexpectedClaims];
      jwt.Parse(aToken, aInfo, nil, nil, []);
    finally
      jwt.Free;
    end;
  end;
  result := aInfo.result;
end;


{ TJwtAbstract }

constructor TJwtAbstract.Create(const aAlgorithm: RawUtf8; aClaims: TJwtClaims;
  const aAudience: array of RawUtf8; aExpirationMinutes: integer;
  aIDIdentifier: TSynUniqueIdentifierProcess; aIDObfuscationKey: RawUtf8;
  aIDObfuscationKeyNewKdf: integer);
begin
  inherited Create; // may have been overriden
  if aAlgorithm = '' then
    EJwtException.RaiseUtf8('%.Create(algo?)', [self]);
  if high(aAudience) >= 0 then
  begin
    fAudience := TRawUtf8DynArrayFrom(aAudience);
    include(aClaims, jrcAudience);
  end;
  if aExpirationMinutes > 0 then
  begin
    include(aClaims, jrcExpirationTime);
    fExpirationSeconds := aExpirationMinutes * 60;
  end
  else
    exclude(aClaims, jrcExpirationTime);
  fAlgorithm := aAlgorithm;
  fClaims := aClaims;
  if jrcJwtID in aClaims then
    fIDGen := TSynUniqueIdentifierGenerator.Create(
      aIDIdentifier, aIDObfuscationKey, aIDObfuscationKeyNewKdf);
  if fHeader = '' then
    FormatUtf8('{"alg":"%","typ":"JWT"}', [aAlgorithm], fHeader);
  fHeaderB64 := BinToBase64Uri(fHeader) + '.';
  fCacheResults := [jwtValid, jwtNotBeforeFailed];
  fVerifyTimeToleranceSeconds := 30; // default grace delay
end;

destructor TJwtAbstract.Destroy;
begin
  fIDGen.Free;
  fCache.Free;
  inherited;
end;

function TJwtAbstract.Compute(const DataNameValue: array of const;
  const Issuer, Subject, Audience: RawUtf8; NotBefore: TDateTime;
  ExpirationMinutes: integer; Signature: PRawUtf8): RawUtf8;
var
  payload, headpayload, sig: RawUtf8;
begin
  FastAssignNew(result);
  if self = nil then
    exit;
  payload := PayloadToJson(DataNameValue, Issuer, Subject, Audience,
    NotBefore, ExpirationMinutes);
  headpayload := fHeaderB64 + BinToBase64Uri(payload);
  sig := ComputeSignature(headpayload);
  result := headpayload + '.' + sig;
  if length(result) > JWT_MAXSIZE then
    EJwtException.RaiseUtf8('%.Compute oversize: len=%',
      [self, length(result)]);
  if Signature <> nil then
    Signature^ := sig;
end;

function TJwtAbstract.ComputeAuthorizationHeader(
  const DataNameValue: array of const; const Issuer, Subject, Audience: RawUtf8;
  NotBefore: TDateTime; ExpirationMinutes: integer): RawUtf8;
begin
  if self = nil then
    FastAssignNew(result)
  else
    result := 'Bearer ' + Compute(DataNameValue, Issuer, Subject, Audience,
      NotBefore, ExpirationMinutes);
end;

function TJwtAbstract.PayloadToJson(const DataNameValue: array of const;
  const Issuer, Subject, Audience: RawUtf8; NotBefore: TDateTime;
  ExpirationMinutes: cardinal): RawUtf8;

  procedure RaiseMissing(c: TJwtClaim);
  begin
    EJwtException.RaiseUtf8('%.PayloadToJson: missing % (''%'')',
      [self, _TJwtClaim[c]^, JWT_CLAIMS_TEXT[c]]);
  end;

var
  payload: TDocVariantData;
begin
  FastAssignNew(result);
  payload.InitObject(DataNameValue, JSON_FAST);
  if jrcIssuer in fClaims then
    if Issuer = '' then
      RaiseMissing(jrcIssuer)
    else
      payload.AddValueText(JWT_CLAIMS_TEXT[jrcIssuer], Issuer, true);
  if jrcSubject in fClaims then
    if Subject = '' then
      RaiseMissing(jrcSubject)
    else
      payload.AddValueText(JWT_CLAIMS_TEXT[jrcSubject], Subject, true);
  if jrcAudience in fClaims then
    if Audience = '' then
      RaiseMissing(jrcAudience)
    else if Audience[1] = '[' then
      payload.AddOrUpdateValue(JWT_CLAIMS_TEXT[jrcAudience], _JsonFast(Audience))
    else
      payload.AddValueText(JWT_CLAIMS_TEXT[jrcAudience], Audience, true);
  if jrcNotBefore in fClaims then
    if NotBefore <= 0 then
      payload.AddOrUpdateValue(JWT_CLAIMS_TEXT[jrcNotBefore], UnixTimeUtc)
    else
      payload.AddOrUpdateValue(JWT_CLAIMS_TEXT[jrcNotBefore], DateTimeToUnixTime(NotBefore));
  if jrcIssuedAt in fClaims then
    payload.AddOrUpdateValue(JWT_CLAIMS_TEXT[jrcIssuedAt], UnixTimeUtc);
  if jrcExpirationTime in fClaims then
  begin
    if ExpirationMinutes = 0 then
      ExpirationMinutes := fExpirationSeconds
    else
      ExpirationMinutes := ExpirationMinutes * 60;
    payload.AddOrUpdateValue(JWT_CLAIMS_TEXT[jrcExpirationTime],
      UnixTimeUtc + ExpirationMinutes);
  end;
  if jrcJwtID in fClaims then
    if joNoJwtIDGenerate in fOptions then
    begin
      if payload.GetValueIndex(JWT_CLAIMS_TEXT[jrcJwtID]) < 0 then
        exit; // not generated, but should be supplied
    end
    else
      payload.AddValueText(JWT_CLAIMS_TEXT[jrcJwtID],
        fIDGen.ToObfuscated(fIDGen.ComputeNew));
  result := payload.ToJson;
end;

procedure TJwtAbstract.SetCacheTimeoutSeconds(value: integer);
begin
  fCacheTimeoutSeconds := value;
  FreeAndNil(fCache);
  if (value > 0) and
     (fCacheResults <> []) then
    fCache := TSynDictionary.Create(
      TypeInfo(TRawUtf8DynArray), TypeInfo(TJwtContentDynArray), false, value);
end;

procedure TJwtAbstract.SetCacheResults(res: TJwtResults);
begin
  if res = fCacheResults then
    exit;
  fCacheResults := res;
  SetCacheTimeoutSeconds(fCacheTimeoutSeconds);
end;

procedure TJwtAbstract.SetOptions(value: TJwtOptions);
begin
  if value = fOptions then
    exit;
  fOptions := value;
  fCache.DeleteAll;
end;

procedure TJwtAbstract.SetVerifyTimeToleranceSeconds(value: integer);
begin
  if value < 0 then
    value := 0; // normalize
  if value = fVerifyTimeToleranceSeconds then
    exit;
  fVerifyTimeToleranceSeconds := value;
  fCache.DeleteAll;
end;

procedure TJwtAbstract.Verify(const Token: RawUtf8; out Jwt: TJwtContent;
  ExcludedClaims: TJwtClaims);
var
  headpayload: TValuePUtf8Char; // no allocation: points within Token[]
  signature: RawByteString;
  fromcache: boolean;
begin
  Jwt.result := jwtNoToken;
  if (self = nil) or
     (Token = '') then
    exit;
  fromcache := false;
  if fCache <> nil then
  begin
    fromcache := fCache.FindAndCopy(Token, Jwt) and // may have jwtNotBeforeFailed
                 (Jwt.cacheexcluded = ExcludedClaims);
    fCache.DeleteDeprecated;
  end;
  if fromcache then
    case Jwt.result of
      jwtValid:
        begin
          CheckAgainstActualTimestamp(Jwt);
          exit;
        end;
      jwtNotBeforeFailed,
      jwtExpired,
      jwtInvalidIssuedAt:
        if not CheckAgainstActualTimestamp(Jwt) then
          exit;
    else
      exit;
    end;
  // a cached temporal rejection has not necessarily been authenticated
  Parse(Token, Jwt, @headpayload, @signature, ExcludedClaims);
  if (Jwt.result = jwtValid) and
     CheckAgainstActualTimestamp(Jwt) then
    Jwt.result := CheckSignature(@headpayload, signature{%H-});
  if (fCache <> nil) and
     (Jwt.result in fCacheResults) then
  begin
    Jwt.cacheexcluded := ExcludedClaims;
    fCache.AddOrUpdate(Token, Jwt);
  end;
end;

function TJwtAbstract.Verify(const Token: RawUtf8): TJwtResult;
var
  jwt: TJwtContent;
begin
  Verify(Token, jwt, [jrcData]); // we won't use jwt.data for sure
  result := jwt.result;
end;

function TJwtAbstract.CheckSignature(headpayload: PValuePUtf8Char;
  const signature: RawByteString): TJwtResult;
begin
  result := jwtValid;
end;

function TJwtAbstract.ComputeSignature(const headpayload: RawUtf8): RawUtf8;
begin
  FastAssignNew(result);
end;

function TJwtAbstract.GetCurrentUnixTime: TUnixTime;
begin
  result := UnixTimeUtc;
end;

function TJwtAbstract.CheckAgainstActualTimestamp(var Jwt: TJwtContent): boolean;
var
  nowunix, unix, tolerance: PtrUInt; // assume 64-bit only in 2038
begin
  if [jrcExpirationTime, jrcNotBefore, jrcIssuedAt] * Jwt.claims <> [] then
  begin
    result := false;
    tolerance := fVerifyTimeToleranceSeconds;
    nowunix := GetCurrentUnixTime; // validate against actual timestamp
    // tolerant GetCardinal() since RFC 7519 allows fractional dates
    if jrcExpirationTime in Jwt.claims then
    begin
      unix := GetCardinal(pointer(Jwt.reg[jrcExpirationTime]));
      if (unix < UNIXTIME_MINIMAL) or
         (nowunix > {%H-}unix + tolerance) then
      begin
        Jwt.result := jwtExpired;
        exit;
      end;
    end;
    if jrcNotBefore in Jwt.claims then
    begin
      unix := GetCardinal(pointer(Jwt.reg[jrcNotBefore]));
      if (unix < UNIXTIME_MINIMAL) or
         (nowunix + tolerance < unix) then
      begin
        Jwt.result := jwtNotBeforeFailed;
        exit;
      end;
    end;
    if jrcIssuedAt in Jwt.claims then
    begin
      unix := GetCardinal(pointer(Jwt.reg[jrcIssuedAt]));
      if (unix < UNIXTIME_MINIMAL) or
         (nowunix + tolerance < unix)then
      begin
        Jwt.result := jwtInvalidIssuedAt;
        exit;
      end;
    end;
  end;
  result := true;
  Jwt.result := jwtValid;
end;

const
  JWT_HEAD: array[0..1] of PUtf8Char = (
    'alg',  // 0
    'typ'); // 1
var
  JWT_CLAIMS_TEXT4: array[TJwtClaim] of cardinal;

procedure TJwtAbstract.Parse(const Token: RawUtf8; var Jwt: TJwtContent;
  headpayload: PValuePUtf8Char; signature: PRawByteString; excluded: TJwtClaims);
var
  payloadend, toklen, headerlen: integer;
  head: array[0..high(JWT_HEAD)] of TValuePUtf8Char;
  tok: PAnsiChar absolute Token;
  temp: TSynTempBuffer; // fast in-place and on-stack JSON parsing
begin
  // 0. initialize parsing result
  RecordZero(@Jwt, TypeInfo(TJwtContent));
  Jwt.result := jwtNoToken;
  toklen := length(Token);
  if (toklen = 0) or
     (self = nil) then
    exit;
  // 1. validate the header (including algorithm "alg" verification)
  Jwt.result := jwtInvalidAlgorithm;
  if joHeaderParse in fOptions then
  begin
    // (slightly) slower parsing
    headerlen := PosExChar('.', Token);
    if (headerlen = 0) or
       (headerlen > 512) then // <4KB so no temp.Done needed
      exit;
    if not Base64UriToBin(tok, headerlen - 1, temp) or
       (JsonDecode(temp.buf, @JWT_HEAD, length(JWT_HEAD), @head) = nil) or
       not {%H-}head[0].Idem(fAlgorithm) or
       ((head[1].Text <> nil) and
        not head[1].Idem('Jwt')) then
      headerlen := 0;
    if headerlen = 0 then
      exit;
  end
  else
  begin
    // fast direct compare of fHeaderB64 (including "alg")
    headerlen := length(fHeaderB64);
    if (toklen <= headerlen) or
       not mormot.core.base.CompareMem(pointer(fHeaderB64), tok, headerlen) then
      exit;
  end;
  // 2. extract the payload and signature
  Jwt.result := jwtWrongFormat;
  if toklen > JWT_MAXSIZE then
    exit;
  payloadend := PosEx('.', Token, headerlen + 1);
  if payloadend = 0 then
    exit;
  if signature <> nil then
  begin
    Base64UriToBin(tok + payloadend, toklen - payloadend, signature^);
    if (signature^ = '') and
       (payloadend <> toklen) then
      exit;
  end;
  // 3. decode payload into Jwt.reg[]/Jwt.claims (known) and Jwt.data (custom)
  Jwt.result := jwtInvalidPayload;
  if Base64UriToBin(tok + headerlen, payloadend - headerlen - 1, temp) then
    ParsePayload(temp.buf, Jwt, excluded);
  temp.Done; // a payload bigger than 4KB was not decoded on the stack
  if (Jwt.result <> jwtValid) or
     (headpayload = nil) then
    exit;
  headpayload^.Text := pointer(Token); // no memory allocation
  headpayload^.Len :=  payloadend - 1;
end;

procedure TJwtAbstract.ParsePayload(P: PUtf8Char; var Jwt: TJwtContent;
  excluded: TJwtClaims);
var
  c, Nlen, a: integer;
  N: PUtf8Char;
  info, aud: TGetJsonField;
  claim: TJwtClaim absolute c;
  requiredclaims: TJwtClaims;
begin
  requiredclaims := fClaims - excluded;
  P := GotoNextNotSpace(P);
  if P^ <> '{' then
    exit;
  repeat
    inc(P)
  until not (P^ in [#1 .. ' ']);
  info.Json := P;
  if P^ <> '}' then
  repeat
    Jwt.result := jwtInvalidPayload;
    N := GetJsonPropName(info.Json, @Nlen);
    if N = nil then
      exit;
    info.GetJsonFieldOrObjectOrArray;
    if (info.Json = nil) or
       not (info.EndOfObject in [',', '}']) then
      exit; // error in parsed input
    c := -1;
    if (Nlen = 3) and
       (info.Value <> nil) then
      // check for the standard non-null JWT claims
      c := IntegerScanIndex(@JWT_CLAIMS_TEXT4, length(Jwt.reg), PInteger(N)^);
    if c >= 0 then // found claim = c
    begin
      if info.ValueLen = 0 then
        exit;
      include(Jwt.claims, claim);
      Jwt.result := jwtUnexpectedClaim;
      if not (claim in fClaims) and
         not (joAllowUnexpectedClaims in fOptions) then
        exit;
      FastSetString(Jwt.reg[claim], info.Value, info.ValueLen);
      if claim in requiredclaims then
        case claim of
          jrcJwtID:
            if not (joNoJwtIDCheck in fOptions) then
              if not fIDGen.FromObfuscated(Jwt.reg[jrcJwtID], Jwt.id.Value) or
                 (Jwt.id.CreateTimeUnix < UNIXTIME_MINIMAL) then
              begin
                Jwt.result := jwtInvalidID;
                exit;
              end;
          jrcAudience:
            if not (joNoAudienceCheck in fOptions) then
            begin
              Jwt.result := jwtUnknownAudience;
              if (info.Value^ = '[') and
                 not info.WasString then
              begin // "aud": ["https://example.com", "https://another.com"]
                aud.Json := info.Value + 1;
                repeat
                  aud.GetJsonField;
                  if aud.Json = nil then
                    exit; // invalid or empty audience array
                  a := -1;
                  if aud.WasString then
                    a := FindNonVoidRawUtf8(pointer(fAudience),
                      aud.Value, aud.ValueLen, length(fAudience));
                  if a >= 0 then
                    include(Jwt.audience, a)
                  else if not (joAllowUnexpectedAudience in fOptions) then
                    exit;
                until aud.EndOfObject = ']';
                if joAllClaimsInData in fOptions then
                  // aud.GetJsonField did invalidate info.Value -> restore
                  MoveFast(pointer(Jwt.reg[jrcAudience])^, info.Value^, info.ValueLen);
              end
              else
              begin // "aud": "https://example.com"
                a := FindRawUtf8(fAudience, Jwt.reg[jrcAudience]);
                if a >= 0 then
                  include(Jwt.audience, a)
                else if not (joAllowUnexpectedAudience in fOptions) then
                  exit;
              end;
            end;
          end;
      if not (joAllClaimsInData in fOptions) then
        continue; // don't add this known claim into Jwt.data
    end
    else if jrcData in excluded then
      continue; // caller didn't want to fill Jwt.data with unknown claims
    include(Jwt.claims, jrcData);
    if Jwt.data.Count = 0 then
      if joDoubleInData in fOptions then
        TSynVarData(Jwt.data).VType := JSON_VTYPE[dvObject, mFastFloat]
      else
        TSynVarData(Jwt.data).VType := JSON_VTYPE[dvObject, mFast];
    Jwt.data.AddValueJson(N, Nlen, info);
  until info.EndOfObject = '}';
  Jwt.result := jwtMissingClaim;
  if requiredclaims - Jwt.claims = [] then
    Jwt.result := jwtValid;
end;

function TJwtAbstract.VerifyAuthorizationHeader(
  const HttpAuthorizationHeader: RawUtf8; out Jwt: TJwtContent): boolean;
var
  len: PtrInt;
begin
  len := length(HttpAuthorizationHeader);
  if (len < 10) or
     (len > JWT_MAXSIZE + 7) or
     not IdemPChar(pointer(HttpAuthorizationHeader), 'BEARER ') then
    Jwt.result := jwtWrongFormat
  else
    Verify(copy(HttpAuthorizationHeader, 8, maxInt), Jwt);
  result := Jwt.result = jwtValid;
end;

class function TJwtAbstract.ExtractAlgo(const Token: RawUtf8): RawUtf8;
var
  P: PUtf8Char;
  V: TValuePUtf8Char; // only JWT_HEAD[0] = 'alg'
  temp: TSynTempBuffer;
begin
  FastAssignNew(result);
  P := PosCharU(Token, '.');
  if (P = nil) or
     (PosChar(P + 1, '.') = nil) then
    exit;
  if Base64UriToBin(pointer(Token), P - pointer(Token), temp) and
     (JsonDecode(temp.buf, @JWT_HEAD, 1, @V, false) <> nil) then
    V.ToUtf8(result);
  temp.Done;
end;

class function TJwtAbstract.MatchAlgo(const Token, Algo: RawUtf8): boolean;
begin
  result := PropNameEquals(ExtractAlgo(Token), Algo);
end;

const
  JWT_PLD: array[0..4] of PUtf8Char = (
    'iss',  // 0
    'aud',  // 1
    'exp',  // 2
    'nbf',  // 3
    'sub'); // 4

class function TJwtAbstract.VerifyPayload(const Token,
  ExpectedAlgo, ExpectedSubject, ExpectedIssuer, ExpectedAudience: RawUtf8;
  Expiration: PUnixTime; Signature, Subject, Issuer, HeadPayload: PRawUtf8;
  Payload: PVariant; IgnoreTime: boolean; TimeTolerance: TUnixTime): TJwtResult;
var
  P, B: PUtf8Char;
  V: array[0..high(JWT_PLD)] of TValuePUtf8Char;
  now, time: PtrUInt;
  temp, temp2: TSynTempBuffer;
begin
  result := jwtNoToken;
  if Token = '' then
    exit;
  result := jwtInvalidAlgorithm;
  P := PosCharU(Token, '.'); // use fast SSE2 asm on x86_64
  if P = nil then
    exit;
  if self <> TJwtAbstract then
  begin
    B := pointer(Token);
    if not Base64UriToBin(PAnsiChar(B), P - B, temp) or
       (JsonDecode(temp.buf, @JWT_HEAD, 1, @V, false) = nil) or
       ((ExpectedAlgo <> '') and
        not {%H-}V[0].Idem(ExpectedAlgo)) then
      B := nil;
    temp.Done;
    if B = nil then
      exit;
  end;
  B := P + 1;
  P := PosChar(B, '.');
  result := jwtInvalidSignature;
  if P = nil then
    exit;
  result := jwtInvalidPayload;
  repeat // avoid try..finally for temp.Done: break = goto end
    if not Base64UriToBin(PAnsiChar(B), P - B, temp) then
      break;
    if HeadPayload <> nil then
      FastSetString(HeadPayload^, pointer(Token), P);
    if Payload <> nil then
    begin
      VarClear(PayLoad^);
      temp2.Init(temp.buf, temp.len); // its own copy for in-place parsing
      PDocVariantData(PayLoad)^.InitJsonInPlace(temp2.buf, JSON_FAST);
      temp2.Done;
    end;
    if JsonDecode(temp.buf, @JWT_PLD, length(JWT_PLD), @V, true) = nil then
      break;
    result := jwtUnexpectedClaim;
    if ((ExpectedSubject <> '') and
        not V[4].Idem(ExpectedSubject)) or
       ((ExpectedIssuer <> '') and
        not V[0].Idem(ExpectedIssuer)) then
      break;
    result := jwtUnknownAudience;
    if (ExpectedAudience <> '') and
       not V[1].Idem(ExpectedAudience) then
      break;
    if Expiration <> nil then
      Expiration^ := 0;
    if (V[2].Text <> nil) or
       (V[3].Text <> nil) then
    begin // note: "iat" is just ignored here
      if IgnoreTime then
        now := 0
      else
        now := UnixTimeUtc;
      if V[2].Text <> nil then
      begin
        time := V[2].ToCardinal;
        result := jwtExpired;
        if (now <> 0) and
           (now > time + PtrUInt(TimeTolerance)) then
          break;
        if Expiration <> nil then
          Expiration^ := time;
      end;
      if (now <> 0) and
         (V[3].Text <> nil) then
      begin
        time := V[3].ToCardinal;
        result := jwtNotBeforeFailed;
        if (time = 0) or
           (now + PtrUInt(TimeTolerance) < time) then
          break;
      end;
    end;
    // if we reached here, we got a valid JWT payload
    if Issuer <> nil then
      V[0].ToUtf8(Issuer^);
    if Subject <> nil then
      V[4].ToUtf8(Subject^);
    inc(P);
    if Signature <> nil then
      FastSetString(Signature^, P, StrLen(P));
    result := jwtValid;
    break;
  until false;
  temp.Done;
end;


{ TJwtNone }

constructor TJwtNone.Create(aClaims: TJwtClaims;
  const aAudience: array of RawUtf8; aExpirationMinutes: integer;
  aIDIdentifier: TSynUniqueIdentifierProcess; aIDObfuscationKey: RawUtf8;
  aIDObfuscationKeyNewKdf: integer);
begin
  fHeader := '{"alg":"none"}'; // "typ":"JWT" is optional, so we save a few bytes
  inherited Create('none', aClaims, aAudience, aExpirationMinutes,
    aIDIdentifier, aIDObfuscationKey, aIDObfuscationKeyNewKdf);
end;

function TJwtNone.CheckSignature(headpayload: PValuePUtf8Char;
  const signature: RawByteString): TJwtResult;
begin
  if signature = '' then // JWA defined empty string for "none" JWS
    result := jwtValid
  else
    result := jwtInvalidSignature;
end;



{ **************** JWT Implementation of HS* and S3* Algorithms }

{ TJwtSynSignerAbstract }

function TJwtSynSignerAbstract.GetSignatureAlgo: TSignAlgo;
begin
  result := fSignPrepared.Algo
end;

function TJwtSynSignerAbstract.GetSignatureSize: integer;
begin
  result := fSignPrepared.SignatureSize;
end;

constructor TJwtSynSignerAbstract.Create(const aSecret: RawUtf8;
  aSecretPbkdf2Round: integer; aClaims: TJwtClaims;
  const aAudience: array of RawUtf8; aExpirationMinutes: integer;
  aIDIdentifier: TSynUniqueIdentifierProcess; aIDObfuscationKey: RawUtf8;
  aIDObfuscationKeyNewKdf: integer; aPBKDF2Secret: PHash512Rec);
var
  algo: TSignAlgo;
begin
  algo := GetAlgo;
  inherited Create(JWT_TEXT[algo], aClaims, aAudience, aExpirationMinutes,
    aIDIdentifier, aIDObfuscationKey, aIDObfuscationKeyNewKdf);
  if (aSecret <> '') and
     (aSecretPbkdf2Round > 0) then
    fSignPrepared.Init(algo, aSecret, fHeaderB64, aSecretPbkdf2Round, aPBKDF2Secret)
  else
    fSignPrepared.Init(algo, aSecret);
end;

function TJwtSynSignerAbstract.CheckSignature(headpayload: PValuePUtf8Char;
  const signature: RawByteString): TJwtResult;
var
  signer: TSynSigner;
  temp: THash512Rec;
begin
  result := jwtInvalidSignature;
  if (headpayload = nil) or
     (length(signature) <> fSignPrepared.SignatureSize) then
    exit;
  signer := fSignPrepared; // thread-safe re-use of prepared TSynSigner
  signer.Update(headpayload^.Text, headpayload^.Len);
  signer.Final(@temp);
  if CompareMem(@temp, pointer(signature), fSignPrepared.SignatureSize) then
    result := jwtValid;
end;

function TJwtSynSignerAbstract.ComputeSignature(
  const headpayload: RawUtf8): RawUtf8;
var
  signer: TSynSigner;
  temp: THash512Rec;
begin
  signer := fSignPrepared;
  signer.Update(pointer(headpayload), length(headpayload));
  signer.Final(@temp);
  result := BinToBase64Uri(@temp, fSignPrepared.SignatureSize);
end;

destructor TJwtSynSignerAbstract.Destroy;
begin
  fSignPrepared.Done;
  inherited Destroy;
end;

{ TJwtHSHA1}

function TJwtHS1.GetAlgo: TSignAlgo;
begin
  result := saSha1;
end;

{ TJwtHS224 }

function TJwtHS224.GetAlgo: TSignAlgo;
begin
  result := saSha224;
end;

{ TJwtHS256 }

function TJwtHS256.GetAlgo: TSignAlgo;
begin
  result := saSha256;
end;

{ TJwtHS384 }

function TJwtHS384.GetAlgo: TSignAlgo;
begin
  result := saSha384;
end;

{ TJwtHS512 }

function TJwtHS512.GetAlgo: TSignAlgo;
begin
  result := saSha512;
end;

{ TJwtS3224 }

function TJwtS3224.GetAlgo: TSignAlgo;
begin
  result := saSha3224;
end;

{ TJwtS3256 }

function TJwtS3256.GetAlgo: TSignAlgo;
begin
  result := saSha3256;
end;

{ TJwtS3384 }

function TJwtS3384.GetAlgo: TSignAlgo;
begin
  result := saSha3384;
end;

{ TJwtS3512 }

function TJwtS3512.GetAlgo: TSignAlgo;
begin
  result := saSha3512;
end;

{ TJwtS3S128 }

function TJwtS3S128.GetAlgo: TSignAlgo;
begin
  result := saSha3S128;
end;

{ TJwtS3S256 }

function TJwtS3S256.GetAlgo: TSignAlgo;
begin
  result := saSha3S256;
end;



{ ************** JWT Implementation of ES256 Algorithm }

{ TJwtEs256 }

constructor TJwtEs256.Create(aCertificate: TEccCertificate; aClaims: TJwtClaims;
  const aAudience: array of RawUtf8; aExpirationMinutes: integer;
  aIDIdentifier: TSynUniqueIdentifierProcess; aIDObfuscationKey: RawUtf8;
  aIDObfuscationKeyNewKdf: integer);
begin
  if not aCertificate.CheckCRC then
    EJwtException.RaiseUtf8('%.Create(aCertificate?)', [self]);
  inherited Create('ES256', aClaims, aAudience, aExpirationMinutes,
    aIDIdentifier, aIDObfuscationKey, aIDObfuscationKeyNewKdf);
  fCertificate := aCertificate;
  fVerify := TEcc256r1Verify.Create(fCertificate.Content.Head.Signed.PublicKey);
end;

destructor TJwtEs256.Destroy;
begin
  if fOwnCertificate then
    fCertificate.Free;
  fVerify.Free;
  inherited;
end;

function TJwtEs256.CheckSignature(headpayload: PValuePUtf8Char;
  const signature: RawByteString): TJwtResult;
var
  sha: TSha256;
  hash: TSha256Digest;
begin
  result := jwtInvalidSignature;
  if (headpayload = nil) or
     (length(signature) <> SizeOf(TEccSignature)) then
    exit;
  sha.Full(headpayload^.Text, headpayload^.Len, hash);
  if fVerify.Verify(hash, PEccSignature(signature)^) then
    result := jwtValid;
end;

class function TJwtEs256.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaES256;
end;

function TJwtEs256.ComputeSignature(const headpayload: RawUtf8): RawUtf8;
var
  sha: TSha256;
  hash: TSha256Digest;
  sign: TEccSignature;
begin
  if not fCertificate.InheritsFrom(TEccCertificateSecret) or
     not TEccCertificateSecret(fCertificate).HasSecret then
    EEccException.RaiseUtf8('%.ComputeSignature expects % (%) to hold ' +
      'a private key', [self, fCertificate, fCertificate.Serial]);
  sha.Full(pointer(headpayload), length(headpayload), hash);
  if not Ecc256r1Sign(TEccCertificateSecret(fCertificate).PrivateKey, hash, sign) then
    EEccException.RaiseUtf8('%.ComputeSignature: ecdsa_sign?', [self]);
  result := BinToBase64Uri(@sign, SizeOf(sign));
end;


{ ************** JWT Implementation of RS256/RS384/RS512 Algorithms }

{ TJwtRsa }

constructor TJwtRsa.Create(const aKey: RawByteString; aClaims: TJwtClaims;
  const aAudience: array of RawUtf8; aExpirationMinutes: integer;
  aIDIdentifier: TSynUniqueIdentifierProcess; aIDObfuscationKey: RawUtf8;
  aIDObfuscationKeyNewKdf: integer);
var
  a: TCryptAsymAlgo;
begin
  a := GetAsymAlgo;
  fAlgorithm := CAA_JWT[a];
  fHash := CAA_HF[a];
  case a of
    caaRS256 .. caaRS512:
      fRsa := TRsa.Create;
    caaPS256 .. caaPS512:
      fRsa := TRsaPss.Create;
  else
    EJwtException.RaiseUtf8('%.Create with %', [self, ToText(a)^]);
  end;
  try
    if aKey <> '' then
      // try as private key, then as public key
      if fRsa.LoadFromPrivateKeyPem(aKey) then  // handle PEM or DER
      begin
        if (fRsa.ModulusBits < 2048) or
           not fRsa.CheckPrivateKey then
        ERsaException.RaiseUtf8('%.Create: invalid %-bit private key',
          [self, fRsa.ModulusBits]);
      end
      else if fRsa.LoadFromPublicKeyPem(aKey) or   // PEM or DER
              fRsa.LoadFromPublicKeyJwk(aKey) then // JWT JSON
        if fRsa.ModulusBits < 2048 then
          ERsaException.RaiseUtf8(
            '%.Create: invalid %-bit public key', [self, fRsa.ModulusBits]);
    if not fRsa.HasPublicKey then
      ERsaException.RaiseUtf8('%.Create: invalid key', [self]);
  except
    FreeAndNil(fRsa);
    raise;
  end;
  inherited Create(fAlgorithm, aClaims, aAudience, aExpirationMinutes,
    aIDIdentifier, aIDObfuscationKey, aIDObfuscationKeyNewKdf);
end;

destructor TJwtRsa.Destroy;
begin
  inherited Destroy;
  fRsa.Free;
end;

function TJwtRsa.ComputeSignature(const headpayload: RawUtf8): RawUtf8;
var
  h: TSynHasher;
  dig: THash512Rec;
  sig: RawByteString;
begin
  if not fRsa.HasPrivateKey then
    ERsaException.RaiseUtf8(
      '%.ComputeSignature requires a private key', [self]);
  h.Full(fHash, pointer(headpayload), length(headpayload), dig);
  sig := fRsa.Sign(@dig.b, fHash); // = encrypt with private key
  if sig = '' then
    ERsaException.RaiseUtf8(
      '%.ComputeSignature: %.Sign failed', [self, fRsa]);
  result := BinToBase64Uri(pointer(sig), length(sig));
end;

function TJwtRsa.CheckSignature(headpayload: PValuePUtf8Char;
  const signature: RawByteString): TJwtResult;
var
  h: TSynHasher;
  dig: THash512Rec;
begin
  if fRsa = nil then
    ERsaException.RaiseUtf8(
      '%.CheckSignature requires a public key', [self]);
  result := jwtInvalidSignature;
  if (headpayload = nil) or
     (length(signature) <> fRsa.ModulusLen) then
    exit;
  h.Full(fHash, headpayload^.Text, headpayload^.Len, dig);
  if fRsa.Verify(@dig, fHash, signature) then // = decrypt with public key
    result := jwtValid;
end;


class function TJwtRs256.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaRS256;
end;

class function TJwtRs384.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaRS384;
end;

class function TJwtRs512.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaRS512;
end;

class function TJwtPs256.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaPS256;
end;

class function TJwtPs384.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaPS384;
end;

class function TJwtPs512.GetAsymAlgo: TCryptAsymAlgo;
begin
  result := caaPS512;
end;


{ *********** JWT Implementation via ICryptPublicKey/ICryptPrivateKey Factories }

{ TJwtCrypt }

constructor TJwtCrypt.Create(aAlgo: TCryptAsymAlgo;
  const aPublicKey: RawByteString; aClaims: TJwtClaims;
  const aAudience: array of RawUtf8; aExpirationMinutes: integer;
  aIDIdentifier: TSynUniqueIdentifierProcess; aIDObfuscationKey: RawUtf8;
  aIDObfuscationKeyNewKdf: integer);
begin
  fAsymAlgo := aAlgo;
  fAlgorithm := CAA_JWT[aAlgo];
  fKeyAlgo := CAA_CKA[aAlgo];;
  if CryptPublicKey[fKeyAlgo] = nil then
    EJwtException.RaiseUtf8('%.Create with unsupported %',
            [self, ToText(aAlgo)^]);
  fPublicKey := CryptPublicKey[fKeyAlgo].Create;
  if aPublicKey = '' then
  begin
    // no public key supplied: generate a new key pair
    fPrivateKey := CryptPrivateKey[fKeyAlgo].Create;
    if not fPublicKey.Load(fKeyAlgo, fPrivateKey.Generate(fAsymAlgo)) then
      EJwtException.RaiseUtf8('%.Create: impossible to generate a % key',
              [self, ToText(fKeyAlgo)^]);
  end
  else if not fPublicKey.Load(fKeyAlgo, aPublicKey) then
  begin
    // is not a public key: try to load a private key here
    fPrivateKey := CryptPrivateKey[fKeyAlgo].Create;
    if not fPrivateKey.Load(fKeyAlgo, nil, aPublicKey, '') or
       // and generate the associated public key from this private key
       not fPublicKey.Load(fKeyAlgo, fPrivateKey.ToSubjectPublicKey) then
      EJwtException.RaiseUtf8('%.Create: impossible to load this % key',
        [self, ToText(fKeyAlgo)^]);
  end;
  inherited Create(fAlgorithm, aClaims, aAudience, aExpirationMinutes,
    aIDIdentifier, aIDObfuscationKey, aIDObfuscationKeyNewKdf);
end;

function TJwtCrypt.LoadPrivateKey(const aPrivateKey: RawByteString;
  const aPassword: SpiUtf8): boolean;
begin
  result := false;
  if (self = nil) or
     Assigned(fPrivateKey) then
    exit;
  fPrivateKey := CryptPrivateKey[fKeyAlgo].Create;
  if fPrivateKey.Load(fKeyAlgo, fPublicKey, aPrivateKey, aPassword) then
    result := true
  else
    fPrivateKey := nil;
end;

class function TJwtCrypt.Supports(aAlgo: TCryptAsymAlgo): boolean;
begin
  result := CryptPublicKey[CAA_CKA[aAlgo]] <> nil;
end;

function TJwtCrypt.ComputeSignature(const headpayload: RawUtf8): RawUtf8;
var
  sig: RawByteString;
begin
  if not Assigned(fPrivateKey) then
    EJwtException.RaiseUtf8('%.ComputeSignature requires a private key', [self]);
  sig := fPrivateKey.Sign(fAsymAlgo, headpayload); // = encrypt with private key
  if sig = '' then
    EJwtException.RaiseUtf8('%.ComputeSignature: % Sign failed', [self, fAlgorithm]);
  result := GetSignatureSecurityRaw(fAsymAlgo, sig); // into base-64 encoded raw
end;

function TJwtCrypt.CheckSignature(headpayload: PValuePUtf8Char;
  const signature: RawByteString): TJwtResult;
var
  der: RawByteString;
begin
  if not Assigned(fPublicKey) then
    EJwtException.RaiseUtf8('%.CheckSignature requires a public key', [self]);
  der := SetSignatureSecurityRaw(fAsymAlgo, signature);
  if (der <> '') and
     fPublicKey.Verify(fAsymAlgo, headpayload^.Text, pointer(der),
                       headpayload^.Len, length(der)) then // = decrypt
    result := jwtValid
  else
    result := jwtInvalidSignature;
end;




procedure InitializeUnit;
var
  c: TJwtClaim;
begin
  GetEnumNames(TypeInfo(TJwtResult), @_TJwtResult);
  GetEnumNames(TypeInfo(TJwtClaim),  @_TJwtClaim);
  for c := low(c) to high(c) do
    JWT_CLAIMS_TEXT4[c] := PInteger(JWT_CLAIMS_TEXT[c])^;
end;


initialization
  InitializeUnit;
  
end.
