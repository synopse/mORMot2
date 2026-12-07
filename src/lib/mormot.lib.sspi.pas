/// low-level access to the SSPI/SChannel API for Win32/Win64
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.lib.sspi;


{
  *****************************************************************************

   Security Support Provider Interface (SSPI) Support on Windows
   - Low-Level SSPI/SChannel Functions
   - Middle-Level SSPI Wrappers
   - High-Level Client and Server Authentication using SSPI
   - Lan Manager Access Functions
   - Windows Application Installation and Servicing (msi)
   - Low-Level Cryptography Next Generation (CNG) API

  *****************************************************************************

}

interface

{$I ..\mormot.defines.inc}

{$ifdef OSPOSIX}

// do-nothing-unit on non Windows system

implementation

{$else}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.os.security;
  // since we use it from mormot.net.sock, we avoid mormot.core.unicode


{ ****************** Low-Level SSPI/SChannel Functions }

type
  LONG_PTR = PtrInt;

  TTimeStamp = record
    dwLowDateTime: cardinal;
    dwHighDateTime: cardinal;
  end;
  PTimeStamp = ^TTimeStamp;

  ALG_ID = cardinal;
  TALG_IDs = array[word] of ALG_ID;
  PALG_IDs = ^TALG_IDs;

  /// SSPI context handle
  TSecHandle = record
    dwLower: LONG_PTR;
    dwUpper: LONG_PTR;
  end;
  PSecHandle = ^TSecHandle;

  // some context aliases, as defined in SSPI headers
  TCredHandle = type TSecHandle;
  PCredHandle = type PSecHandle;
  TCtxtHandle = type TSecHandle;
  PCtxtHandle = type PSecHandle;

  /// SSPI high-level Auth context
  TSecContext = record
    CredHandle: TSecHandle;
    CtxHandle: TSecHandle;
    ChannelBindingsHash: pointer;
    ChannelBindingsHashLen: cardinal;
  end;
  PSecContext = ^TSecContext;

  /// defines a SSPI buffer
  {$ifdef USERECORDWITHMETHODS}
  TSecBuffer = record
  {$else}
  TSecBuffer = object
  {$endif USERECORDWITHMETHODS}
  public
    cbBuffer: cardinal;
    BufferType: cardinal;
    pvBuffer: pointer;
    procedure Init(aType: cardinal; aData: pointer = nil; aSize: cardinal = 0);
      {$ifdef HASINLINE} inline; {$endif}
  end;
  PSecBuffer = ^TSecBuffer;
  TSecBufferArray = array[byte] of TSecBuffer;
  PSecBufferArray = ^TSecBufferArray;

  /// describes a SSPI buffer
  {$ifdef USERECORDWITHMETHODS}
  TSecBufferDesc = record
  {$else}
  TSecBufferDesc = object
  {$endif USERECORDWITHMETHODS}
  public
    ulVersion: cardinal;
    cBuffers: cardinal;
    pBuffers: PSecBufferArray;
    Data: array[0..2] of TSecBuffer;
    procedure Init;
    procedure Add(aType: cardinal; aData: pointer = nil; aSize: cardinal = 0); overload;
    procedure Add(aType: cardinal; const aData: RawByteString); overload;
  end;
  PSecBufferDesc = ^TSecBufferDesc;

  /// store the name associated with the context
  SecPkgContext_NamesW = record
    sUserName: PWideChar;
  end;

  /// store information about a SSPI package
  TSecPkgInfoW = record
    fCapabilities: cardinal;
    wVersion: Word;
    wRPCID: Word;
    cbMaxToken: cardinal;
    Name: PWideChar;
    Comment: PWideChar;
  end;
  /// pointer to information about a SSPI package
  PSecPkgInfoW = ^TSecPkgInfoW;

  /// store negotation information about a SSPI package
  TSecPkgContext_NegotiationInfo = record
    PackageInfo: PSecPkgInfoW;
    NegotiationState: cardinal;
  end;

  /// store various working buffer sizes of a SSPI command
  TSecPkgContext_Sizes = record
    cbMaxToken: cardinal;
    cbMaxSignature: cardinal;
    cbBlockSize: cardinal;
    cbSecurityTrailer: cardinal;
  end;

  /// store various working buffer sizes of a SSPI stream
  TSecPkgContext_StreamSizes = record
    cbHeader: cardinal;
    cbTrailer: cardinal;
    cbMaximumMessage: cardinal;
    cBuffers: cardinal;
    cbBlockSize: cardinal;
  end;

  /// information about SSPI supported algorithm
  TSecPkgCred_SupportedAlgs = record
    cSupportedAlgs: cardinal;
    palgSupportedAlgs: pointer;
  end;
  /// pointer to SSPI supported algorithm
  PSecPkgCred_SupportedAlgs = ^TSecPkgCred_SupportedAlgs;

  /// information about a SSPI connection (XP's SECPKG_ATTR_CONNECTION_INFO)
  {$ifdef USERECORDWITHMETHODS}
  TSecPkgConnectionInfo = record
  {$else}
  TSecPkgConnectionInfo = object
  {$endif USERECORDWITHMETHODS}
  public
    dwProtocol: cardinal;
    aiCipher: ALG_ID;
    dwCipherStrength: cardinal;
    aiHash: ALG_ID;
    dwHashStrength: cardinal;
    aiExch: ALG_ID;
    dwExchStrength: cardinal;
    /// retrieve some decoded text representation of this raw information
    // - typically 'ECDHE256-AES128-SHA256 TLSv1.2'
    // - used only on XP, where SECPKG_ATTR_CIPHER_INFO is not available
    function ToText: RawUtf8;
  end;
  PSecPkgConnectionInfo = ^TSecPkgConnectionInfo;

  TSecPkgCipherInfoText = array[0..63] of WideChar;

  /// information about a SSPI connection (Vista+ SECPKG_ATTR_CIPHER_INFO)
  TSecPkgCipherInfo = record
    /// should be set to SECPKGCONTEXT_CIPHERINFO_V1
    dwVersion: cardinal;
    dwProtocol: cardinal;
    dwCipherSuite: cardinal;
    dwBaseCipherSuite: cardinal;
    /// fully qualified connection name
    // - e.g. 'TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384_P384'
    szCipherSuite: TSecPkgCipherInfoText;
    szCipher: TSecPkgCipherInfoText;
    dwCipherLen: cardinal;
    dwCipherBlockLen: cardinal;    // in bytes
    szHash: TSecPkgCipherInfoText;
    dwHashLen: cardinal;
    szExchange: TSecPkgCipherInfoText;
    dwMinExchangeLen: cardinal;
    dwMaxExchangeLen: cardinal;
    szCertificate: TSecPkgCipherInfoText;  // e.g. 'RSA'
    dwKeyType: cardinal;
  end;

  /// information about SSPI Authority Identify
  TSecWinntAuthIdentityW = record
    User: PWideChar;
    UserLength: cardinal;
    Domain: PWideChar;
    DomainLength: cardinal;
    Password: PWideChar;
    PasswordLength: cardinal;
    Flags: cardinal
  end;
  /// pointer to SSPI Authority Identify
  PSecWinntAuthIdentityW = ^TSecWinntAuthIdentityW;

  /// SSPI SECPKG_ATTR_C_ACCESS_TOKEN / SECPKG_ATTR_C_FULL_ACCESS_TOKEN result
  SecPkgContext_AccessToken = record
    AccessToken: pointer;
  end;

  /// SEC_CHANNEL_BINDINGS to specify channel binding information for a security context
  TSecChannelBindings = record
    dwInitiatorAddrType: cardinal;
    cbInitiatorLength: cardinal;
    dwInitiatorOffset: cardinal;
    dwAcceptorAddrType: cardinal;
    cbAcceptorLength: cardinal;
    dwAcceptorOffset: cardinal;
    cbApplicationDataLength: cardinal;
    dwApplicationDataOffset: cardinal;
  end;
  PSecChannelBindings = ^TSecChannelBindings;

const
  SECBUFFER_VERSION = 0;

  SECBUFFER_EMPTY            = 0;
  SECBUFFER_DATA             = 1;
  SECBUFFER_TOKEN            = 2;
  SECBUFFER_MISSING          = 4;
  SECBUFFER_EXTRA            = 5;
  SECBUFFER_STREAM_TRAILER   = 6;
  SECBUFFER_STREAM_HEADER    = 7;
  SECBUFFER_PADDING          = 9;
  SECBUFFER_STREAM           = 10;
  SECBUFFER_CHANNEL_BINDINGS = 14;
  SECBUFFER_ALERT            = 17;

  SECPKG_CRED_INBOUND  = 1;
  SECPKG_CRED_OUTBOUND = 2;

  SECPKG_ATTR_SIZES               = 0;
  SECPKG_ATTR_NAMES               = 1;
  SECPKG_ATTR_STREAM_SIZES        = 4;
  SECPKG_ATTR_NEGOTIATION_INFO    = 12;
  SECPKG_ATTR_ACCESS_TOKEN        = 13;
  SECPKG_ATTR_REMOTE_CERT_CONTEXT = $53;
  SECPKG_ATTR_CONNECTION_INFO     = $5a;
  SECPKG_ATTR_CIPHER_INFO         = $64; // Vista+ new API
  SECPKG_ATTR_C_ACCESS_TOKEN      = $80000012;
  SECPKG_ATTR_C_FULL_ACCESS_TOKEN = $80000082;

  SECPKGCONTEXT_CIPHERINFO_V1 = 1;

  SECURITY_NETWORK_DREP = 0;
  SECURITY_NATIVE_DREP  = $10;

  ISC_REQ_DELEGATE               = $00000001;
  ISC_REQ_MUTUAL_AUTH            = $00000002;
  ISC_REQ_REPLAY_DETECT          = $00000004;
  ISC_REQ_SEQUENCE_DETECT        = $00000008;
  ISC_REQ_CONFIDENTIALITY        = $00000010;
  ISC_REQ_USE_SESSION_KEY        = $00000020;
  ISC_REQ_PROMPT_FOR_CREDS       = $00000040;
  ISC_REQ_USE_SUPPLIED_CREDS     = $00000080;
  ISC_REQ_ALLOCATE_MEMORY        = $00000100;
  ISC_REQ_USE_DCE_STYLE          = $00000200;
  ISC_REQ_DATAGRAM               = $00000400;
  ISC_REQ_CONNECTION             = $00000800;
  ISC_REQ_CALL_LEVEL             = $00001000;
  ISC_REQ_FRAGMENT_SUPPLIED      = $00002000;
  ISC_REQ_EXTENDED_ERROR         = $00004000;
  ISC_REQ_STREAM                 = $00008000;
  ISC_REQ_INTEGRITY              = $00010000;
  ISC_REQ_IDENTIFY               = $00020000;
  ISC_REQ_NULL_SESSION           = $00040000;
  ISC_REQ_MANUAL_CRED_VALIDATION = $00080000;
  ISC_REQ_RESERVED1              = $00100000;
  ISC_REQ_FRAGMENT_TO_FIT        = $00200000;
  ISC_REQ_FLAGS = ISC_REQ_SEQUENCE_DETECT or
                  ISC_REQ_REPLAY_DETECT or
                  ISC_REQ_CONFIDENTIALITY or
                  ISC_REQ_EXTENDED_ERROR or
                  ISC_REQ_ALLOCATE_MEMORY or
                  ISC_REQ_STREAM;

  ASC_REQ_MUTUAL_AUTH     = $00000002;
  ASC_REQ_REPLAY_DETECT   = $00000004;
  ASC_REQ_SEQUENCE_DETECT = $00000008;
  ASC_REQ_CONFIDENTIALITY = $00000010;
  ASC_REQ_ALLOCATE_MEMORY = $00000100;
  ASC_REQ_EXTENDED_ERROR  = $00008000;
  ASC_REQ_STREAM          = $00010000;
  ASC_REQ_FLAGS = ASC_REQ_SEQUENCE_DETECT or
                  ASC_REQ_REPLAY_DETECT or
                  ASC_REQ_CONFIDENTIALITY or
                  ASC_REQ_EXTENDED_ERROR or
                  ASC_REQ_ALLOCATE_MEMORY or
                  ASC_REQ_STREAM;

  SEC_E_OK = 0;

  SEC_I_CONTINUE_NEEDED        = $00090312;
  SEC_I_COMPLETE_NEEDED        = $00090313;
  SEC_I_COMPLETE_AND_CONTINUE  = $00090314;
  SEC_I_CONTEXT_EXPIRED	       = $00090317;
  SEC_I_INCOMPLETE_CREDENTIALS = $00090320;
  SEC_I_RENEGOTIATE            = $00090321;

  SEC_E_UNSUPPORTED_FUNCTION   = $80090302;
  SEC_E_INVALID_TOKEN          = $80090308;
  SEC_E_NO_CREDENTIALS         = $8009030E;
  SEC_E_MESSAGE_ALTERED        = $8009030F;
  SEC_E_CONTEXT_EXPIRED        = $80090317;
  SEC_E_INCOMPLETE_MESSAGE     = $80090318;
  SEC_E_BUFFER_TOO_SMALL       = $80090321;
  SEC_E_ILLEGAL_MESSAGE        = $80090326;
  SEC_E_CERT_UNKNOWN           = $80090327;
  SEC_E_CERT_EXPIRED           = $80090328;
  SEC_E_ENCRYPT_FAILURE        = $80090329;
  SEC_E_DECRYPT_FAILURE        = $80090330;
  SEC_E_ALGORITHM_MISMATCH     = $80090331;

  SEC_WINNT_AUTH_IDENTITY_UNICODE = $02;

  SCHANNEL_SHUTDOWN = 1;

  SCHANNEL_CRED_VERSION   = 4;
  SCH_CREDENTIALS_VERSION = 5;

  SCH_CRED_NO_SYSTEM_MAPPER                    = $00000002;
  SCH_CRED_NO_SERVERNAME_CHECK                 = $00000004;
  SCH_CRED_MANUAL_CRED_VALIDATION              = $00000008;
  SCH_CRED_NO_DEFAULT_CREDS                    = $00000010;
  SCH_CRED_AUTO_CRED_VALIDATION                = $00000020;
  SCH_CRED_USE_DEFAULT_CREDS                   = $00000040;
  SCH_CRED_DISABLE_RECONNECTS                  = $00000080;
  SCH_CRED_REVOCATION_CHECK_END_CERT           = $00000100;
  SCH_CRED_REVOCATION_CHECK_CHAIN              = $00000200;
  SCH_CRED_REVOCATION_CHECK_CHAIN_EXCLUDE_ROOT = $00000400;
  SCH_CRED_IGNORE_NO_REVOCATION_CHECK          = $00000800;
  SCH_CRED_IGNORE_REVOCATION_OFFLINE           = $00001000;
  SCH_CRED_RESTRICTED_ROOTS                    = $00002000;
  SCH_CRED_REVOCATION_CHECK_CACHE_ONLY         = $00004000;
  SCH_CRED_CACHE_ONLY_URL_RETRIEVAL            = $00008000;
  SCH_CRED_MEMORY_STORE_CERT                   = $00010000;
  SCH_CRED_CACHE_ONLY_URL_RETRIEVAL_ON_CREATE  = $00020000;
  SCH_SEND_ROOT_CERT                           = $00040000;
  SCH_USE_STRONG_CRYPTO                        = $00400000;

// secur32.dll API calls

function QuerySecurityPackageInfoW(pszPackageName: PWideChar;
  var ppPackageInfo: PSecPkgInfoW): integer; stdcall;

function AcquireCredentialsHandleW(pszPrincipal, pszPackage: PWideChar;
  fCredentialUse: cardinal; pvLogonId: pointer; pAuthData: PSecWinntAuthIdentityW;
  pGetKeyFn: pointer; pvGetKeyArgument: pointer; phCredential: PSecHandle;
  ptsExpiry: PTimeStamp): integer; stdcall;

function InitializeSecurityContextW(phCredential: PSecHandle; phContext: PSecHandle;
  pszTargetName: PWideChar; fContextReq, Reserved1, TargetDataRep: cardinal;
  pInput: PSecBufferDesc; Reserved2: cardinal; phNewContext: PSecHandle;
  pOutput: PSecBufferDesc; var pfContextAttr: cardinal;
  ptsExpiry: PTimeStamp): integer; stdcall;

function AcceptSecurityContext(phCredential: PSecHandle; phContext: PSecHandle;
  pInput: PSecBufferDesc; fContextReq, TargetDataRep: cardinal;
  phNewContext: PSecHandle; pOutput: PSecBufferDesc; var pfContextAttr: cardinal;
  ptsExpiry: PTimeStamp): integer; stdcall;

function CompleteAuthToken(phContext: PSecHandle;
  pToken: PSecBufferDesc): integer; stdcall;

function QueryContextAttributesW(phContext: PSecHandle; ulAttribute: cardinal;
  pBuffer: pointer): integer; stdcall;

function ApplyControlToken(phContext: PCtxtHandle;
  pInput: PSecBufferDesc): cardinal; stdcall;

function QuerySecurityContextToken(phContext: PSecHandle;
  var Token: THandle): integer; stdcall;

function EncryptMessage(phContext: PSecHandle; fQOP: cardinal;
  pToken: PSecBufferDesc; MessageSeqNo: cardinal): integer; stdcall;

function DecryptMessage(phContext: PSecHandle; pToken: PSecBufferDesc;
  MessageSeqNo: cardinal; var fQOP: cardinal): integer; stdcall;

function FreeContextBuffer(pvContextBuffer: pointer): integer; stdcall;

function DeleteSecurityContext(phContext: PSecHandle): integer; stdcall;

function FreeCredentialsHandle(phCredential: PSecHandle): integer; stdcall;


type
  _HMAPPER = pointer;

  /// SChannel credential information as SCHANNEL_CRED legacy format
  TSChannelCredOld = record
    dwVersion: cardinal;
    cCreds: cardinal;
    paCred: PPCCERT_CONTEXT;
    hRootStore: HCERTSTORE;
    cMappers: cardinal;
    aphMappers: _HMAPPER;
    cSupportedAlgs: cardinal;
    palgSupportedAlgs: PALG_IDs;
    grbitEnabledProtocols: cardinal;
    dwMinimumCipherStrength: cardinal;
    dwMaximumCipherStrength: cardinal;
    dwSessionLifespan: cardinal;
    dwFlags: cardinal;
    dwCredFormat: cardinal;
  end;

  /// SChannel TLS information within new Win10+ SCH_CREDENTIALS
  TSChannelCredTls = record
    cAlpnIds: cardinal;
    rgstrAlpnIds: PUNICODE_STRING;
    grbitDisabledProtocols: cardinal;
    cDisabledCrypto: cardinal;
    pDisabledCrypto: pointer;
    dwFlags: cardinal;
  end;
  PSChannelCredTls = ^TSChannelCredTls;

  /// SChannel credential information as Win10+ SCH_CREDENTIALS
  TSChannelCredNew = record
    dwVersion: cardinal;
    dwCredFormat: cardinal;
    cCreds: cardinal;
    paCred: PPCCERT_CONTEXT;
    hRootStore: HCERTSTORE;
    cMappers: cardinal;
    aphMappers: _HMAPPER;
    dwSessionLifespan: cardinal;
    dwFlags: cardinal;
    cTlsParameters: cardinal;
    pTlsParameters: PSChannelCredTls;
  end;

  /// SChannel credential information, in legacy or Win11 format
  TSChannelCred = record
    case integer of // not a true dwVersion field to avoid Win64 alignment issue
      SCHANNEL_CRED_VERSION: (
        Old: TSChannelCredOld;
      );
      SCH_CREDENTIALS_VERSION: (
        New: TSChannelCredNew;
        Tls: TSChannelCredTls; // referred from New.pTlsParameters
      );
  end;

  /// store a memory buffer during SChannel encryption
  TCryptDataBlob = record
    cbData: cardinal;
    pbData: pointer;
  end;

  CTL_USAGE = record
    cUsageIdentifier: cardinal;
    rgpszUsageIdentifier: PPAnsiCharArray;
  end;
  PCERT_ENHKEY_USAGE = ^CTL_USAGE;

  CERT_USAGE_MATCH = record
    dwType: cardinal;
    Usage: CTL_USAGE;
  end;

  CERT_CHAIN_PARA = record
    cbSize: cardinal;
    RequestedUsage: CERT_USAGE_MATCH;
    RequestedIssuancePolicy: CERT_USAGE_MATCH;
    dwUrlRetrievalTimeout: cardinal;
    fCheckRevocationFreshnessTime: BOOL;
    dwRevocationFreshnessTime: cardinal;
    pftCacheResync: pointer;
    pStrongSignPara: pointer;
    dwStrongSignFlags: cardinal;
  end;
  PCERT_CHAIN_PARA = ^CERT_CHAIN_PARA;

  CERT_TRUST_STATUS = record
    dwErrorStatus: cardinal;
    dwInfoStatus: cardinal;
  end;

  PCERT_CHAIN_ELEMENT = ^CERT_CHAIN_ELEMENT;
  PPCERT_CHAIN_ELEMENT_ARRAY = ^TPCERT_CHAIN_ELEMENT_ARRAY;
  TPCERT_CHAIN_ELEMENT_ARRAY = array[0..65535] of PCERT_CHAIN_ELEMENT;
  CERT_CHAIN_ELEMENT = record
    cbSize: cardinal;
    pCertContext: PCCERT_CONTEXT;
    TrustStatus: CERT_TRUST_STATUS;
    pRevocationInfo: pointer;
    pIssuanceUsage: PCERT_ENHKEY_USAGE;
    pApplicationUsage: PCERT_ENHKEY_USAGE;
    pwszExtendedErrorInfo: PWideChar;
  end;

  PCERT_SIMPLE_CHAIN = ^CERT_SIMPLE_CHAIN;
  PPCERT_SIMPLE_CHAIN_ARRAY = ^TPCERT_SIMPLE_CHAIN_ARRAY;
  TPCERT_SIMPLE_CHAIN_ARRAY = array[0..65535] of PCERT_SIMPLE_CHAIN;
  CERT_SIMPLE_CHAIN = record
    cbSize: cardinal;
    TrustStatus: CERT_TRUST_STATUS;
    cElement: cardinal;
    rgpElement: PPCERT_CHAIN_ELEMENT_ARRAY;
    pTrustListInfo: pointer;
    fHasRevocationFreshnessTime: BOOL;
    dwRevocationFreshnessTime: cardinal;
  end;

  PCERT_CHAIN_CONTEXT = ^CERT_CHAIN_CONTEXT;
  CERT_CHAIN_CONTEXT = record
    cbSize: cardinal;
    TrustStatus: CERT_TRUST_STATUS;
    cChain: cardinal;
    rgpChain: PPCERT_SIMPLE_CHAIN_ARRAY;
    cLowerQualityChainContext: cardinal;
    rgpLowerQualityChainContext: pointer;
    fHasRevocationFreshnessTime: BOOL;
    dwRevocationFreshnessTime: cardinal;
  end;

  SSL_EXTRA_CERT_CHAIN_POLICY_PARA = record
    cbSize: cardinal;
    dwAuthType: cardinal;
    fdwChecks: cardinal;
    pwszServerName: PWideChar;
  end;

  CERT_CHAIN_POLICY_PARA = record
    cbSize: cardinal;
    dwFlags: cardinal;
    pvExtraPolicyPara: pointer;
  end;

  CERT_CHAIN_POLICY_STATUS = record
    cbSize: cardinal;
    dwError: cardinal;
    lChainIndex: integer;
    lElementIndex: integer;
    pvExtraPolicyStatus: pointer;
  end;

  HCERTCHAINENGINE = pointer;
  CERT_CHAIN_ENGINE_CONFIG = record
    cbSize: cardinal;
    hRestrictedRoot: HCERTSTORE;
    hRestrictedTrust: HCERTSTORE;
    hRestrictedOther: HCERTSTORE;
    cAdditionalStore: cardinal;
    rghAdditionalStore: pointer;
    dwFlags: cardinal;
    dwUrlRetrievalTimeout: cardinal;
    MaximumCachedCertificates: cardinal;
    CycleDetectionModulus: cardinal;
    hExclusiveRoot: HCERTSTORE;
    hExclusiveTrustedPeople: HCERTSTORE;
    dwExclusiveFlags: cardinal;
  end;

const
  UNISP_NAME = 'Microsoft Unified Security Protocol Provider';

  SP_PROT_TLS1_0_SERVER = $0040;
  SP_PROT_TLS1_0_CLIENT = $0080;
  SP_PROT_TLS1_1_SERVER = $0100;
  SP_PROT_TLS1_1_CLIENT = $0200;
  SP_PROT_TLS1_2_SERVER = $0400; // first SP_PROT_TLS_SAFE protocol
  SP_PROT_TLS1_2_CLIENT = $0800;
  SP_PROT_TLS1_3_SERVER = $1000; // Windows 11 or Windows Server 2022 ;)
  SP_PROT_TLS1_3_CLIENT = $2000;
  // SSL 2/3 protocols ($04,$08,$10,$20) are just not defined at all
  SP_PROT_TLS1_0 = SP_PROT_TLS1_0_CLIENT or SP_PROT_TLS1_0_SERVER;
  SP_PROT_TLS1_1 = SP_PROT_TLS1_1_CLIENT or SP_PROT_TLS1_1_SERVER;
  SP_PROT_TLS1_2 = SP_PROT_TLS1_2_CLIENT or SP_PROT_TLS1_2_SERVER;
  SP_PROT_TLS1_3 = SP_PROT_TLS1_3_CLIENT or SP_PROT_TLS1_3_SERVER;
  // TLS 1.0 and TLS 1.1 are universally deprecated
  SP_PROT_TLS_SAFE   = SP_PROT_TLS1_2 or SP_PROT_TLS1_3;
  SP_PROT_TLS_UNSAFE = pred(SP_PROT_TLS1_2_SERVER);

  PKCS12_INCLUDE_EXTENDED_PROPERTIES = $10;
  PKCS12_NO_PERSIST_KEY = $00008000;

  CRYPT_USER_KEYSET = $00001000; // force PFX-imported keys into CurrentUser

  CRYPT_ACQUIRE_COMPARE_KEY_FLAG     = $00000004;
  CRYPT_ACQUIRE_SILENT_FLAG          = $00000040;
  CRYPT_ACQUIRE_ONLY_NCRYPT_KEY_FLAG = $00040000;

  CERT_STORE_PROV_MEMORY = 2;
  CERT_STORE_ADD_USE_EXISTING = 2;

  USAGE_MATCH_TYPE_AND = 0;
  CERT_CHAIN_POLICY_SSL = 4;
  AUTHTYPE_CLIENT = 1;

  CERT_CHAIN_EXCLUSIVE_ENABLE_CA_FLAG            = $00000001;
  CERT_CHAIN_POLICY_IGNORE_ALL_REV_UNKNOWN_FLAGS = $00000f00;
  CERT_CHAIN_REVOCATION_CHECK_CHAIN_EXCLUDE_ROOT = $40000000;

  szOID_PKIX_KP_CLIENT_AUTH: PAnsiChar = '1.3.6.1.5.5.7.3.2';

  // CERT_KEY_CONTEXT Keys associated with a CNG CSP
  CERT_NCRYPT_KEY_SPEC = $ffffffff;

  // no check is made to determine whether memory for contexts remains allocated
  CERT_CLOSE_STORE_DEFAULT = 0;
  // force freeing all contexts associated with the store
  CERT_CLOSE_STORE_FORCE_FLAG = 1;
  // checks for nonfreed certificate, CRL, and CTL context to report an error on leak
  CERT_CLOSE_STORE_CHECK_FLAG = 2;

  CRYPT_ASN_ENCODING  = $00000001;
  CRYPT_NDR_ENCODING  = $00000002;
  X509_ASN_ENCODING   = $00000001;
  X509_NDR_ENCODING   = $00000002;
  PKCS_7_ASN_ENCODING = $00010000;
  PKCS_7_NDR_ENCODING = $00020000;
                                          // TCryptCertUsage mormot.crypt.secure
  CERT_OFFLINE_CRL_SIGN_KEY_USAGE  = $02; // cuCrlSign
  CERT_KEY_CERT_SIGN_KEY_USAGE     = $04; // cuKeyCertSign
  CERT_KEY_AGREEMENT_KEY_USAGE     = $08; // cuKeyAgreement
  CERT_DATA_ENCIPHERMENT_KEY_USAGE = $10; // cuDataEncipherment
  CERT_KEY_ENCIPHERMENT_KEY_USAGE  = $20; // cuKeyEncipherment
  CERT_NON_REPUDIATION_KEY_USAGE   = $40; // cuNonRepudiation
  CERT_DIGITAL_SIGNATURE_KEY_USAGE = $80; // cuDigitalSignature

  CERT_KEY_PROV_INFO_PROP_ID = 2;
  CERT_HASH_PROP_ID          = 3;
  CERT_FRIENDLY_NAME_PROP_ID = 11;

  CERT_SIMPLE_NAME_STR = 1;
  CERT_OID_NAME_STR    = 2;
  CERT_X500_NAME_STR   = 3;

  CRYPT_OID_INFO_OID_KEY   = 1;

  CRYPT_ACQUIRE_CACHE_FLAG            = $00000001;
  PKCS12_ALWAYS_CNG_KSP               = $00000200;
  CRYPT_ACQUIRE_ALLOW_NCRYPT_KEY_FLAG = $00010000;

// crypt32.dll API calls

function CertFindCertificateInStore(hCertStore: HCERTSTORE;
  dwCertEncodingType, dwFindFlags, dwFindType: cardinal; pvFindPara: pointer;
  pPrevCertContext: PCCERT_CONTEXT): PCCERT_CONTEXT; stdcall;

function CertAddCertificateContextToStore(hCertStore: HCERTSTORE;
  pCertContext: PCCERT_CONTEXT; dwAddDisposition: cardinal;
  ppStoreContext: PPCCERT_CONTEXT): BOOL; stdcall;

function CertAddEncodedCertificateToStore(hCertStore: HCERTSTORE;
  dwCertEncodingType: cardinal; pbCertEncoded: PByte; cbCertEncoded,
  dwAddDisposition: cardinal; ppCertContext: PPCCERT_CONTEXT): BOOL; stdcall;

function PFXImportCertStore(pPFX: pointer; szPassword: PWideChar;
  dwFlags: cardinal): HCERTSTORE; stdcall;

function CertCreateCertificateContext(dwCertEncodingType: cardinal;
  pbCertEncoded: PByte; cbCertEncoded: cardinal): PCCERT_CONTEXT; stdcall;

function CertStrToNameW(dwCertEncodingType: cardinal; pszX500: PWideChar;
  dwStrType: cardinal; pvReserved, pbEncoded: pointer;
  var pcbEncoded: cardinal; ppszError: pointer): BOOL; stdcall;

function CertCreateSelfSignCertificate(hCryptProvOrNCryptKey: HCRYPTPROV;
  pSubjectIssuerBlob: pointer; dwFlags: cardinal;
  pKeyProvInfo: PCRYPT_KEY_PROV_INFO;
  pSignatureAlgorithm: pointer; pStartTime, pEndTime: pointer;
  pExtensions: PCERT_EXTENSIONS): PCCERT_CONTEXT; stdcall;

function CertGetIntendedKeyUsage(dwCertEncodingType: cardinal; pCertInfo: PCERT_INFO;
  pbKeyUsage: PByte; cbKeyUsage: cardinal): BOOL; stdcall;

function CertGetEnhancedKeyUsage(pCertContext: PCCERT_CONTEXT; dwFlags: cardinal;
  pUsage: PCERT_ENHKEY_USAGE; var pcbUsage: cardinal): BOOL; stdcall;

function CertGetCertificateContextProperty(pCertContext: PCCERT_CONTEXT;
  dwPropId: cardinal; pvData: pointer; var pcbData: cardinal): BOOL; stdcall;

function CryptAcquireCertificatePrivateKey(pCert: PCCERT_CONTEXT; dwFlags: cardinal;
  pvReserved: pointer; var phCryptProv: HCRYPTPROV; var pdwKeySpec: cardinal;
  var pfCallerFreeProv: BOOL): BOOL; stdcall;

function CertCreateCertificateChainEngine(
  const pConfig: CERT_CHAIN_ENGINE_CONFIG;
  var phChainEngine: HCERTCHAINENGINE): BOOL; stdcall;

procedure CertFreeCertificateChainEngine(
  hChainEngine: HCERTCHAINENGINE); stdcall;

function CertGetCertificateChain(hChainEngine: HCERTCHAINENGINE;
  pCertContext: PCCERT_CONTEXT; pTime: pointer; hAdditionalStore: HCERTSTORE;
  const pChainPara: CERT_CHAIN_PARA; dwFlags: cardinal; pvReserved: pointer;
  var ppChainContext: PCERT_CHAIN_CONTEXT): BOOL; stdcall;

procedure CertFreeCertificateChain(
  pChainContext: PCERT_CHAIN_CONTEXT); stdcall;

function CertVerifyCertificateChainPolicy(pszPolicyOID: PAnsiChar;
  pChainContext: PCERT_CHAIN_CONTEXT; const pPolicyPara: CERT_CHAIN_POLICY_PARA;
  var pPolicyStatus: CERT_CHAIN_POLICY_STATUS): BOOL; stdcall;

function CertNameToStrW(dwCertEncodingType: cardinal; var pName: CERT_NAME_BLOB;
  dwStrType: cardinal; psz: PWideChar; csz: cardinal): cardinal; stdcall;

function CryptFindOIDInfo(dwKeyType: cardinal; pvKey: pointer;
  dwGroupId: cardinal): PCRYPT_OID_INFO; stdcall;


{ ****************** Middle-Level SSPI Wrappers }

type
  /// exception class raised during SSPI process
  ESynSspi = class(ExceptionWithProps)
  public
    class procedure RaiseSspiError(const Ctx: ShortString; Res: cardinal);
  end;


/// set aSecHandle fields to empty state for a new handshake
procedure InvalidateSecContext(var aSecContext: TSecContext);

/// free aSecContext on client or server side
procedure FreeSecContext(var aSecContext: TSecContext);

/// Encrypts a message using 'sign and seal' (i.e. integrity and encryption)
// - aSecContext must be set e.g. from previous success call to ServerSspiAuth
// or ClientSspiAuth
// - aPlain contains data that must be encrypted
// - returns encrypted message
function SecEncrypt(var aSecContext: TSecContext;
  const aPlain: RawByteString): RawByteString;

/// decrypt a message
// - aSecContext must be set e.g. from previous success call to ServerSspiAuth
// or ClientSspiAuth
// - aEncrypted contains data that must be decrypted
// - returns decrypted message
// - warning: aEncrypted is modified in-place during the process
function SecDecrypt(var aSecContext: TSecContext;
  var aEncrypted: RawByteString): RawByteString;

/// retrieve the connection information text of a given TLS connection
function TlsConnectionInfo(var Ctxt: TCtxtHandle): RawUtf8;

type
  /// each possible key usage of a certificate, as decoded into TWinCertInfo
  // - match TCryptCertUsage from mormot.crypt.secure
  TWinCertUsage = (
    wkuCA,
    wkuEncipherOnly,
    wkuCrlSign,
    wkuKeyCertSign,
    wkuKeyAgreement,
    wkuDataEncipherment,
    wkuKeyEncipherment,
    wkuNonRepudiation,
    wkuDigitalSignature,
    wkuDecipherOnly,
    wkuTlsServer,
    wkuTlsClient,
    wkuEmail,
    wkuCodeSign,
    wkuOcspSign,
    wkuTimestamp);

  /// the key usages of a certificate, as decoded into TWinCertInfo
  // - match 16-bit TCryptCertUsages from mormot.crypt.secure
  TWinCertUsages = set of TWinCertUsage;

  /// a X509 certificate extension, as decoded into TWinCertInfo.Extension
  TWinCertExtension = record
    /// the OID of this extension
    OID: RawUtf8;
    /// if this extension was marked as "critical"
    Critical: boolean;
    /// the extension data, stored as 'xx:xx:xx:xx...' hexa text
    Value: RawUtf8;
  end;
  PWinCertExtension = ^TWinCertExtension;

  /// decoded information about a X509 certificate as returned by WinCertDecode
  TWinCertInfo = record
    /// the certificate Serial Number, stored as 'xx:xx:xx:xx...' hexa text
    Serial: RawUtf8;
    /// the main key usages of this certificate
    // - match 16-bit TCryptCertUsages from mormot.crypt.secure
    Usage: TWinCertUsages;
    /// the friendly name of this certificate
    // - will try subject CN= O= then CERT_FRIENDLY_NAME_PROP_ID property
    Name: RawUtf8;
    /// the certificate Issuer, decoded as RFC 1779 text, with X500 key names
    // - contains e.g. 'C=FR, O=Certplus, CN=Class 3P Primary CA'
    // - you can use ExtractX500() to retrieve one actual field value
    IssuerName: RawUtf8;
    /// the certificate Subject, decoded as RFC 1779 text, with X500 key names
    // - contains e.g. 'C=FR, O=Certplus, CN=Class 3P Primary CA'
    // - you can use ExtractX500() to retrieve one actual field value
    SubjectName: RawUtf8;
    /// the certificate Alternate Subject names as a CSV array
    // - contains e.g. 'synopse.info, www.synopse.info'
    SubjectAltNames: RawUtf8;
    /// the certificate Issuer ID, stored as 'xx:xx:xx:xx...' hexa text
    IssuerID: RawUtf8;
    /// the certificate Subject ID, stored as 'xx:xx:xx:xx...' hexa text
    SubjectID: RawUtf8;
    /// the certificate validity start date
    NotBefore: TDateTime;
    /// the certificate validity end date
    NotAfter: TDateTime;
    /// the certificate algorithm, as OID text
    // - e.g. '1.2.840.113549.1.1.5' for 'sha1RSA' AlgorithmName
    Algorithm: RawUtf8;
    /// the certificate algorithm name, as converted by WinCertAlgoName()
    // - typical values are 'md5RSA','sha1RSA','sha256RSA','sha384RSA','sha1ECC'
    AlgorithmName: RawUtf8;
    /// the certificate binary SHA1 fingerprint as 40 hexadecimal chars
    Hash: RawUtf8;
    /// the certificate public key algorithm, as OID text
    // - e.g. ' 1.2.840.113549.1.1.1' for 'RSA' PublicKeyAlgorithmName
    PublicKeyAlgorithm: RawUtf8;
    /// the certificate public key algorithm name, converted by WinCertAlgoName()
    // - is most likely 'RSA', but could be e.g. 'ECC'
    PublicKeyAlgorithmName: RawUtf8;
    /// the certificate public key ASN1 raw binary as stored in the certificate
    // - for 'RSA', is a SEQUENCE of the two exponent + modulus INTEGER
    // - for 'ECC', is a BITSTRING with a $04 leading byte - see e.g. the
    // Ecc256r1CompressAsn1() decoder from mormot.crypt.ecc256r1.pas
    PublicKeyContent: RawByteString;
    /// the key container name
    KeyContainer: RawUtf8;
    /// the key container provider name
    KeyProvider: RawUtf8;
    /// the key provider type from CRYPT_KEY_PROV_INFO.dwProvType
    // - 0 identifies a CNG Key Storage Provider
    // - high(cardinal) means no CERT_KEY_PROV_INFO_PROP_ID was available
    KeyProviderType: cardinal;
    /// the CRYPT_KEY_PROV_INFO.dwFlags value
    // - may contain NCRYPT_MACHINE_KEY_FLAG for a CNG machine key
    KeyProviderFlags: cardinal;
    /// the CRYPT_KEY_PROV_INFO.dwKeySpec value
    KeySpec: cardinal;
    /// the raw X509 extensions of this certificate
    Extension: array of TWinCertExtension;
  end;
  PWinCertInfo = ^TWinCertInfo;

  /// key provider information associated with a Windows certificate
  // - decoded from its CERT_KEY_PROV_INFO_PROP_ID property
  TWinCertKeyProviderInfo = record
    /// key container/key name
    Container: RawUtf8;
    /// CSP or CNG Key Storage Provider name
    Provider: RawUtf8;
    /// binary SHA1 fingerprint as 40 hexadecimal chars
    Hash: RawUtf8;
    /// provider type as legacy CryptoAPI CSP identifier
    // - equals 0 for CNG Key Storage as identified by Provider/Container fields
    // - high(cardinal) means no provider information was available
    // - any other value (e.g. 1 or 24) identifies a legacy CryptoAPI provider
    ProviderType: cardinal;
    /// CRYPT_KEY_PROV_INFO.dwFlags
    Flags: cardinal;
    /// CRYPT_KEY_PROV_INFO.dwKeySpec
    KeySpec: cardinal;
  end;
  PWinCertKeyProviderInfo = ^TWinCertKeyProviderInfo;

const
  WIN_CERT_USAGE: array[wkuCrlSign .. wkuDigitalSignature] of byte = (
    CERT_OFFLINE_CRL_SIGN_KEY_USAGE,    // wkuCrlSign
    CERT_KEY_CERT_SIGN_KEY_USAGE,       // wkuKeyCertSign
    CERT_KEY_AGREEMENT_KEY_USAGE,       // wkuKeyAgreement
    CERT_DATA_ENCIPHERMENT_KEY_USAGE,   // wkuDataEncipherment
    CERT_KEY_ENCIPHERMENT_KEY_USAGE,    // wkuKeyEncipherment
    CERT_NON_REPUDIATION_KEY_USAGE,     // wkuNonRepudiation
    CERT_DIGITAL_SIGNATURE_KEY_USAGE);  // wkuDigitalSignature

/// return the whole algorithm name from a OID text using Windows API
procedure WinCertAlgoName(const OID: RawUtf8; out Name: RawUtf8);

/// decode a CERT_NAME_BLOB binary blob into RFC 1779 text, with X500 key names
procedure WinCertName(var Name: CERT_NAME_BLOB; out Text: RawUtf8;
  StrType: cardinal = CERT_X500_NAME_STR);

/// decode an ASN-1 binary X509 certificate information using the WinCrypto API
function WinCertDecode(const Asn1: RawByteString; out Cert: TWinCertInfo;
  StrType: cardinal = CERT_X500_NAME_STR): boolean;

/// decode a raw WinCrypto API PCCERT_CONTEXT struct
function WinCertCtxtDecode(Ctxt: PCCERT_CONTEXT; out Cert: TWinCertInfo;
  StrType: cardinal = CERT_X500_NAME_STR): boolean;

/// retrieve the key provider information associated with a certificate
// - returns false if there is no CERT_KEY_PROV_INFO_PROP_ID property
// - Info.ProviderType=0 identifies a CNG Key Storage Provider
function WinCertCtxtKeyProvider(Ctxt: PCCERT_CONTEXT;
  out Info: TWinCertKeyProviderInfo): boolean;

/// import a PKCS#12/PFX buffer into a temporary Windows certificate store
// - returns NO_ERROR on success, otherwise the GetLastError() value returned
// by PFXImportCertStore()
// - caller owns Store and should eventually call CertCloseStore()
// - Password is converted to UTF-16 in a temporary wiped buffer
function WinCertStoreImportPfx(const Pfx: RawByteString;
  const Password: SpiUtf8; out Store: HCERTSTORE;
  Flags: cardinal = PKCS12_INCLUDE_EXTENDED_PROPERTIES): cardinal;

/// cleanup of a certificate temporary imported into the Windows certificate store
// - PFXImportCertStore() persists private keys separately from its temporary
// certificate store: this deletes every imported CNG key, not just the selected leaf
// - call only for a store freshly imported by PKCS12_SCHANNEL_FLAGS: no key from
// TCryptCertAlgoCng's system-store catalog is ever passed to this routine
procedure WinCertStoreDeleteImportedCngKeys(Store: HCERTSTORE;
  const Log: TSynLogProc = nil);

/// could be used to extract CERT_X500_NAME_STR values
// - for instance, in TWinCertInfo Name := ExtractX500('CN=', SubjectName);
function ExtractX500(const Pattern, Text: RawUtf8): RawUtf8;

/// retrieve the end certificate information of a given TLS connection
function TlsCertInfo(var Ctxt: TCtxtHandle; out Info: TWinCertInfo): boolean;

/// retrieve the raw end certificate binary of a given TLS connection
// - and optionally its signature algorithm OID as text
function TlsCertRaw(var Ctxt: TCtxtHandle; SignOid: PRawUtf8 = nil): RawByteString;

/// return some multi-line text of the main TWinCertInfo fields
// - in a layout similar to X509_print() OpenSSL formatting
// - fully implemented by mormot.crypt.secure - a cut-down version is set by
// this unit, missing some less-used fields
var
  WinCertInfoToText: function(const c: TWinCertInfo): RawUtf8;


{ ****************** High-Level Client and Server Authentication using SSPI }

/// client-side authentication procedure
// - aSecContext holds information between function calls
// - aInData contains data received from server
// - aSecKerberosSpn is the plain Service Principal Name, e.g. 'HTTP/webserver@REALM'
// - aOutData contains data that must be sent to server
// - if function returns True, client must send aOutData to server
// and call function again with the data returned from servsr
function ClientSspiAuth(var aSecContext: TSecContext;
  const aInData: RawByteString; const aSecKerberosSpn: RawUtf8;
  out aOutData: RawByteString): boolean;

/// client-side authentication procedure with clear text password
//  - this function must be used when application need to use different
// user credentials (not credentials of logged-in user)
// - aSecContext holds information between function calls
// - aInData contains data received from server
// - aUserName is the domain and user name, in form of 'DomainName\UserName' -
// if no DomainName is set, it will be extracted from aSecKerberosSpn
// - aPassword is the user clear text password
// - aOutData contains data that must be sent to server
// - if function returns True, client must send aOutData to server
// and call function again with the data returned from server
function ClientSspiAuthWithPassword(var aSecContext: TSecContext;
  const aInData: RawByteString; const aUserName: RawUtf8;
  const aPassword: SpiUtf8;  const aSecKerberosSpn: RawUtf8;
  out aOutData: RawByteString): boolean;

/// check if a binary request packet from a client is using NTLM
function ServerSspiDataNtlm(const aInData: RawByteString): boolean;

/// server-side authentication procedure
// - aSecContext holds information between function calls
// - aInData contains data received from client
// - aOutData contains data that must be sent to client
// - will raise an ESynSspi if authentication failed (e.g. invalid credentials)
// - server must send aOutData to the client (if any), and if True was returned,
// call this function again with any new data receive from the client
// - consider mormot.net.client HTTP "Negotiate" KerberosServerAuthHeader() wrapper
function ServerSspiAuth(var aSecContext: TSecContext;
  const aInData: RawByteString; out aOutData: RawByteString): boolean;

/// Server-side function that returns authenticated user name
// - aSecContext must be received from a previous successful call to
// ServerSspiAuth()
// - aUserName contains authenticated user name
// - consider mormot.net.client HTTP "Negotiate" KerberosServerAuthHeader() wrapper
procedure ServerSspiAuthUser(var aSecContext: TSecContext;
  out aUserName: RawUtf8);

/// Server-side function that return the security token of an authenticated user
// - returns INVALID_HANDLE_VALUE if QuerySecurityContextToken() failed
// - otherwise, you can use RawTokenGetInfo/TokenGroupsText/TokenHasGroup()
// - caller should always make a CloseHandle(result) once done with it
function ServerSspiAuthToken(var aSecContext: TSecContext): THandle;

/// Server-side function that check if an authenticated user is member of
// some supplied group SIDs
function ServerSspiAuthGroup(var aSecContext: TSecContext;
  const aGroup: RawSidDynArray): boolean;

/// return the name of the security package that has been used
// during the negotiation process
// - aSecContext must be received from previous successful call to
// ServerSspiAuth() or ClientSspiAuth()
function SecPackageName(var aSecContext: TSecContext): RawUtf8;

/// force using a Kerberos SPN for server identification
// - aSecKerberosSpn is the Service Principal Name, as registered in domain,
// e.g. 'HTTP/webserver@REALM'
procedure ClientForceSpn(const aSecKerberosSpn: RawUtf8);

/// return the value set by ClientForceSpn()
function ClientForcedSpn: RawUtf8;

/// high-level cross-platform initialization function
// - e.g. by mormot.rest.client/server.pas or mormot.net.client/ldap/server
function InitializeDomainAuth: boolean;


const
  /// the API available on this system to implement Kerberos
  SECPKGNAMEAPI = 'SSPI';

  /// character used as marker in user name to indicates the associated domain
  SSPI_USER_CHAR = '\';

  /// HTTP Challenge name
  // - GSS API only supports Negotiate/Kerberos and NTLM is unsafe and deprecated
  SECPKGNAMEHTTP = 'Negotiate';

  /// HTTP Challenge name, converted into uppercase for IdemPChar() pattern
  SECPKGNAMEHTTP_UPPER = 'NEGOTIATE';

  /// HTTP header to be set for authentication
  // - GSS API only supports Negotiate/Kerberos - NTLM is unsafe and deprecated
  SECPKGNAMEHTTPWWWAUTHENTICATE = 'WWW-Authenticate: Negotiate ';

  /// by default, no GSSAPI is to be loaded with the Windows SSPI
  GssApi_LastLoadError = '';


{ ****************** Lan Manager Access Functions }

// netapi32.dll API calls

const
  MAX_PREFERRED_LENGTH = cardinal(-1);
  LG_INCLUDE_INDIRECT = 1;

type
  // _USER_INFO_0, _LOCALGROUP_MEMBERS_INFO_3 and _LOCALGROUP_INFO_0 do match
  TGroupInfo0 = record
    name: PWideChar;
  end;
  PGroupInfo0 = ^TGroupInfo0;
  TGroupInfo0Array = array[0..MaxInt div SizeOf(TGroupInfo0) - 1] of TGroupInfo0;
  PGroupInfo0Array = ^TGroupInfo0Array;

  TGroupInfo1 = record
    name: PWideChar;
    comment: PWideChar;
  end;
  PGroupInfo1 = ^TGroupInfo1;

  TGroupInfo3 = record
    name: PWideChar;
    comment: PWideChar;
    group_sid: PSid;
    attributes: cardinal;
  end;
  PGroupInfo3 = ^TGroupInfo3;

function NetApiBufferAllocate(ByteCount: cardinal;
  var Buffer: pointer): TNetApiStatus; stdcall;

function NetApiBufferReallocate(OldBuffer: pointer; NewByteCount: cardinal;
  var NewBuffer: pointer): TNetApiStatus; stdcall;

function NetApiBufferSize(Buffer: pointer;
  var ByteCount: cardinal): TNetApiStatus; stdcall;


function NetUserAdd(servername: PWideChar; level: cardinal;
  buf: PByte; parm_err: PCardinal): TNetApiStatus; stdcall;

function NetUserEnum(servername: PWideChar; level, filter: cardinal;
  var bufptr: pointer; prefmaxlen: cardinal;
  entriesread, totalentries: PCardinal;
  resumehandle: PCardinal = nil): TNetApiStatus; stdcall;

function NetUserGetInfo(servername, username: PWideChar; level: cardinal;
  var bufptr: pointer): TNetApiStatus; stdcall;

function NetUserSetInfo(servername, username: PWideChar; level: cardinal;
  buf: pointer; parm_err: PCardinal): TNetApiStatus; stdcall;

function NetUserDel(servername: PWideChar; username: PWideChar): TNetApiStatus; stdcall;

function NetUserGetGroups(servername, username: PWideChar; level: cardinal;
  var bufptr: pointer; prefmaxlen: cardinal;
  entriesread, totalentries: PCardinal): TNetApiStatus; stdcall;

function NetUserSetGroups(servername, username: PWideChar; level: cardinal;
  buf: pointer; num_entries: cardinal): TNetApiStatus; stdcall;

function NetUserGetLocalGroups(servername, username: PWideChar;
  level, flags: cardinal; var bufptr: pointer; prefmaxlen: cardinal;
  entriesread, totalentries: PCardinal): TNetApiStatus; stdcall;

function NetUserModalsGet(servername: PWideChar; level: cardinal;
  var bufptr: pointer): TNetApiStatus; stdcall;

function NetUserModalsSet(servername: PWideChar; level: cardinal;
  buf: pointer; parm_err: PCardinal): TNetApiStatus; stdcall;

function NetUserChangePassword(domainname, username,
  oldpassword, newpassword: PWideChar): TNetApiStatus; stdcall;


function NetGroupEnum(servername: PWideChar; level: cardinal;
  var bufptr: pointer; prefmaxlen: cardinal; entriesread, totalentries: PCardinal;
  resume_handle: PPtrUInt = nil): TNetApiStatus; stdcall;


function NetLocalGroupAdd(servername: PWideChar; level: cardinal;
  buf: pointer; parm_err: PCardinal): TNetApiStatus; stdcall;

function NetLocalGroupAddMember(servername, groupname: PWideChar;
  membersid: PSID): TNetApiStatus; stdcall;

function NetLocalGroupEnum(servername: PWideChar; level: cardinal;
  var bufptr: pointer; prefmaxlen: cardinal; entriesread, totalentries: PCardinal;
  resumehandle: PPtrUInt = nil): TNetApiStatus; stdcall;

function NetLocalGroupGetInfo(servername, groupname: PWideChar;
  level: cardinal; var bufptr: pointer): TNetApiStatus; stdcall;

function NetLocalGroupSetInfo(servername, groupname: PWideChar;
  level: cardinal; buf: pointer; parm_err: PCardinal): TNetApiStatus; stdcall;

function NetLocalGroupDel(servername: PWideChar;
  groupname: PWideChar): TNetApiStatus; stdcall;

function NetLocalGroupDelMember(servername: PWideChar;
  groupname: PWideChar; membersid: PSID): TNetApiStatus; stdcall;

function NetLocalGroupGetMembers(servername, localgroupname: PWideChar;
  level: cardinal; var bufptr: pointer; prefmaxlen: cardinal;
  entriesread, totalentries: PCardinal; resumehandle: PPtrUInt): TNetApiStatus; stdcall;

function NetLocalGroupSetMembers(servername, groupname: PWideChar;
  level: cardinal; buf: pointer; totalentries: cardinal): TNetApiStatus; stdcall;

function NetLocalGroupAddMembers(servername, groupname: PWideChar;
  level: cardinal; buf: pointer; totalentries: cardinal): TNetApiStatus; stdcall;

function NetLocalGroupDelMembers(servername, groupname: PWideChar;
  level: cardinal; buf: pointer; totalentries: cardinal): TNetApiStatus; stdcall;


/// retrieves global group names to which a specified user belongs
// - server is the DNS or NetBIOS name of the remote server to query (typically
// '\\MyDomainNameDns') - if server is '', the local computer is used
// - user is typically 'user.name' or 'DOMAIN\user.name'
// - call NetUserGetGroups() unless Local is true for NetUserGetLocalGroups()
// - will return only the groups explicitly assigned to the user, not the
// nested groups assigned to other local groups
function GetGroups(const server, user: RawUtf8;
  Local: boolean = false): TRawUtf8DynArray; overload;

/// retrieve information about each global group names on a given server
// - server is the DNS or NetBIOS name of the remote server to query (typically
// '\\MyDomainNameDns') - if server is '', the local computer is used
// - call NetGroupEnum() API
// - return the group names, and optionally the associated SID text
function GetGroups(const server: RawUtf8; sid: PRawUtf8DynArray = nil;
  Local: boolean = false): TRawUtf8DynArray; overload;

/// retrieve the textual SID of a group name on a given server
// - server is the DNS or NetBIOS name of the remote server to query (typically
// '\\MyDomainNameDns') - if server is '', the local computer is used
// - call NetGroupEnum() API then filter for the first supplied GroupName
function GetGroupSid(const Server, GroupName: RawUtf8;
  Local: boolean = false): RawUtf8;

type
  TGetUsersFilterAccount = set of (
    gufTempDuplicate,
    gufNormal,
    gufProxyAccount,
    gufInterdomainTrust,
    gufWorkstationTrust,
    gufServerTrust);

///  retrieves information about all user accounts on a server
// - server is the DNS or NetBIOS name of the remote server to query (typically
// '\\MyDomainNameDns') - if server is '', the local computer is used
// - call NetUserEnum()
function GetUsers(const server: RawUtf8 = '';
  filter: TGetUsersFilterAccount = []): TRawUtf8DynArray;

/// retrieves local group names to which the current user belongs
// - call NetLocalGroupEnum()
function GetLocalGroups(const server: RawUtf8 = ''): TRawUtf8DynArray;

/// retrieves a list of the members of a particular local group
// - server is the DNS or NetBIOS name of the remote server to query (typically
// '\\MyDomainNameDns') - if server is '', the local computer is used
// - return the account and domain names of the local group member
// - call NetLocalGroupGetMembers()
function GetLocalGroupMembers(const server, group: RawUtf8): TRawUtf8DynArray;


{ ****************** Windows Application Installation and Servicing (msi) }

{ some low-level msi.dll API definitions }

type
  TMsiHandle = type cardinal; // 32-bit on all platforms

  /// exception class raised during MSI process
  EMsiDll = class(ExceptionWithProps);

function MsiOpenProductW(szProduct: PWideChar; out hProduct: TMsiHandle): cardinal; stdcall;
function MsiGetProductPropertyW(hProduct: TMsiHandle; szProperty, lpValueBuf: PWideChar;
  pcchValueBuf: PCardinal): cardinal; stdcall;
function MsiSetInternalUI(dwUILevel: cardinal; var phWnd: HWND): cardinal; stdcall;
function MsiEnumProductsA(iProductIndex: cardinal; lpProductBuf: PAnsiChar): cardinal; stdcall;
function MsiOpenDatabaseW(DatabasePath, Persist: PWideChar;
  out hDb: TMsiHandle): cardinal; stdcall;
function MsiDatabaseOpenViewW(hdb: TMsiHandle; query: PWideChar;
  out hView: TMsiHandle): cardinal; stdcall;
function MsiViewExecute(hView, hRecord: TMsiHandle): cardinal; stdcall;
function MsiViewFetch(hView: TMsiHandle; out hRecord: TMsiHandle): cardinal; stdcall;
function MsiViewClose(hView: TMsiHandle): cardinal; stdcall;
function MsiRecordGetFieldCount(hRecord: TMsiHandle): cardinal; stdcall;
function MsiRecordGetStringW(hRecord: TMsiHandle; iField: cardinal;
  szValueBuf: PWideChar; var pcchValueBuf: cardinal): cardinal; stdcall;
function MsiCloseHandle(hAny: TMsiHandle): cardinal; stdcall;
function MsiGetFileSignatureInformationW(szSignedObjectPath: PWideChar;
  dwFlags: cardinal; var ppcCertContext: PCCERT_CONTEXT; pbHashData: PByte;
  pcbHashData: PCardinal): HRESULT; stdcall;

const
  /// read-only MsiOpenDatabaseW(), no persistent changes
  MSIDBOPEN_READONLY     = PWideChar(0);
  /// read/write MsiOpenDatabaseW() in transaction mode
  MSIDBOPEN_TRANSACT     = PWideChar(1);
  /// direct read/write MsiOpenDatabaseW() without transaction
  MSIDBOPEN_DIRECT       = PWideChar(2);
  /// MsiOpenDatabaseW() creates new database, transact mode read/write
  MSIDBOPEN_CREATE       = PWideChar(3);
  /// MsiOpenDatabaseW() creates new database, direct mode read/write
  MSIDBOPEN_CREATEDIRECT = PWideChar(4);

  /// flag set for MsiGetFileSignatureInformationW() to return a fatal error
  // for an invalid hash
  MSI_INVALID_HASH_IS_FATAL = 1;

/// low-level return a .msi record field value as UTF-8 text
function MsiGetString(hRecord: TMsiHandle; index: integer; var str: RawUtf8): boolean;

/// execute a query on a given .msi file
// - return '' and the resultset as one array of record text fields on success
// - or return a text error message
// - default 'SELECT * FROM Property' query could be converted directly via
// TDocVariantData.InitObjectFromDual(Record) into an object document of all
// file properties
function MsiExecuteQuery(const MsiFile: TFileName;
  out Records: TRawUtf8DynArrayDynArray;
  const Query: SynUnicode = 'SELECT * FROM Property'): string;

/// verify a signed .msi or .exe file digital signature
// - returns '' on success (valid signature), or an error message
// - can optionally return the associated certificate decoded information
// - warning: this complex API function may be slow (up to a few seconds)
function MsiVerify(const MsiExeFile: TFileName;
  Certificate: PWinCertInfo = nil; HashIgnore: boolean = false): string;


{ **************** Low-Level Cryptography Next Generation (CNG) API }

type
  // define various CNG handles as abstract pointers
  NCRYPT_HANDLE             = pointer;
  NCRYPT_PROV_HANDLE        = type NCRYPT_HANDLE;
  NCRYPT_KEY_HANDLE         = type NCRYPT_HANDLE;
  NCRYPT_DESCRIPTOR_HANDLE  = type NCRYPT_HANDLE;
  PNCRYPT_DESCRIPTOR_HANDLE = ^NCRYPT_DESCRIPTOR_HANDLE;

  /// RSA PKCS#1 padding parameters expected by NCryptSignHash()
  TBcryptPkcs1PaddingInfo = record
    pszAlgId: PWideChar;
  end;
  PBcryptPkcs1PaddingInfo = ^TBcryptPkcs1PaddingInfo;

  /// RSA-PSS padding parameters expected by NCryptSignHash()
  TBcryptPssPaddingInfo = record
    pszAlgId: PWideChar;
    cbSalt: cardinal;
  end;
  PBcryptPssPaddingInfo = ^TBcryptPssPaddingInfo;

type
  /// middle-level hash algorithm identifier supplied to CNG RSA padding
  // - kept local to mormot.lib.sspi to avoid any mormot.crypt dependency
  TNcryptHashAlgo = (
    nhaSha256,
    nhaSha384,
    nhaSha512);

  /// middle-level signature mode for TNCrypt.KeySign()
  // - nsmEcdsa uses no CNG padding and returns the native raw r || s signature
  // - nsmRsaPkcs1 uses PKCS#1 v1.5 signature padding
  // - nsmRsaPss uses RSA-PSS signature padding
  TNcryptSignMode = (
    nsmEcdsa,
    nsmRsaPkcs1,
    nsmRsaPss);

const
  /// default Microsoft software Key Storage Provider
  MS_KEY_STORAGE_PROVIDER = 'Microsoft Software Key Storage Provider';

  // common NCrypt operation flags
  NCRYPT_SILENT_FLAG      = $00000040;
  NCRYPT_MACHINE_KEY_FLAG = $00000020;

  // NCryptSignHash / NCryptDecrypt padding flags
  NCRYPT_NO_PADDING_FLAG   = $00000001;
  NCRYPT_PAD_PKCS1_FLAG    = $00000002;
  NCRYPT_PAD_OAEP_FLAG     = $00000004;
  NCRYPT_PAD_PSS_FLAG      = $00000008;

  // NCRYPT_KEY_USAGE_PROPERTY flags
  NCRYPT_ALLOW_DECRYPT_FLAG       = $00000001;
  NCRYPT_ALLOW_SIGNING_FLAG       = $00000002;
  NCRYPT_ALLOW_KEY_AGREEMENT_FLAG = $00000004;

  // common NCrypt object properties names
  NCRYPT_LENGTH_PROPERTY    = 'Length';
  NCRYPT_KEY_USAGE_PROPERTY = 'Key Usage';

  // BCrypt hash algorithm identifiers used by NCryptSignHash()
  BCRYPT_ALGORITHM: array[TNcryptHashAlgo] of PWideChar = (
    'SHA256', 'SHA384', 'SHA512');

type
  /// exception class raised during NCrypt / CNG API process
  ENCrypt = class(ExceptionWithProps);

  /// dynamically loaded CNG key storage API (unavailable on Windows XP)
  //- don't use TNCrypt.Create but global NCrypt factory function instead
  TNCrypt = class(TSynLibrary)
  public
    /// open a CNG Key Storage Provider
    // - pszProviderName may be e.g. MS_KEY_STORAGE_PROVIDER
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    // - the returned provider handle should be released by FreeObject()
    OpenStorageProvider: function(var phProvider: NCRYPT_PROV_HANDLE;
      pszProviderName: PWideChar; dwFlags: cardinal): integer; stdcall;
    /// open an existing CNG key from a Key Storage Provider
    // - the returned key should be released by FreeObject()
    OpenKey: function(hProvider: NCRYPT_PROV_HANDLE;
      var phKey: NCRYPT_KEY_HANDLE; pszKeyName: PWideChar;
      dwLegacyKeySpec, dwFlags: cardinal): integer; stdcall;
    /// create a new persisted or ephemeral CNG key
    // - pszAlgId may be e.g. NCRYPT_RSA_ALGORITHM or NCRYPT_ECDSA_P256_ALGORITHM
    // - pszKeyName=nil creates an ephemeral key, otherwise a persisted key
    // - dwLegacyKeySpec is usually 0, or AT_KEYEXCHANGE/AT_SIGNATURE if needed
    // - call SetProperty() as needed, then FinalizeKey() before using the key
    // - the returned key handle should be released by FreeObject() or DeleteKey()
    CreatePersistedKey: function(hProvider: NCRYPT_PROV_HANDLE;
      var phKey: NCRYPT_KEY_HANDLE; pszAlgId, pszKeyName: PWideChar;
      dwLegacyKeySpec, dwFlags: cardinal): integer; stdcall;
    /// retrieve a property from a CNG provider or key object
    GetProperty: function(hObject: NCRYPT_HANDLE; pszProperty: PWideChar;
      pbOutput: pointer; cbOutput: cardinal; var pcbResult: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// set a property on a CNG provider or key object
    // - pszProperty identifies the property, e.g. NCRYPT_LENGTH_PROPERTY
    // - pbInput/cbInput contain the property value
    // - some key properties should be set before FinalizeKey()
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    SetProperty: function(hObject: NCRYPT_HANDLE; pszProperty: PWideChar;
      pbInput: pointer; cbInput, dwFlags: cardinal): integer; stdcall;
    /// finalize a newly created or imported CNG key
    // - applies the configured key properties and makes the key usable
    // - should be called once after CreatePersistedKey() and SetProperty()
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    FinalizeKey: function(hKey: NCRYPT_KEY_HANDLE;
      dwFlags: cardinal): integer; stdcall;
    /// delete a persisted CNG key and release its handle
    // - removes the key from its Key Storage Provider
    // - the supplied handle should not be used after a successful call
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    DeleteKey: function(hKey: NCRYPT_KEY_HANDLE;
      dwFlags: cardinal): integer; stdcall;
    /// release a CNG provider or key handle
    // - accepts handles returned by OpenStorageProvider(), CreatePersistedKey()
    // and other NCrypt* functions
    // - does not delete a persisted key from its provider
    // - returns ERROR_SUCCESS on success, or a NTE_* error code
    FreeObject: function(hObject: NCRYPT_HANDLE): integer; stdcall;
    /// create a RSA or ECDSA signature over an already computed hash
    SignHash: function(hKey: NCRYPT_KEY_HANDLE; pPaddingInfo: pointer;
      pbHashValue: PByte; cbHashValue: cardinal; pbSignature: PByte;
      cbSignature: cardinal; var pcbResult: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// decrypt one asymmetric encrypted block
    // - added here already because it belongs to the same basic NCrypt surface
    // - used by KeyDecryptPkcs1() for high-level RSA envelope decryption
    Decrypt: function(hKey: NCRYPT_KEY_HANDLE; pbInput: PByte;
      cbInput: cardinal; pPaddingInfo: pointer; pbOutput: PByte;
      cbOutput: cardinal; var pcbResult: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// protect an in-memory secret using a CNG protection descriptor
    // - hDescriptor defines how the secret is protected
    // - pbData/cbData contain the clear-text input buffer
    // - returns an allocated protected blob in ppbProtectedBlob/pcbProtectedBlob
    // - release the returned buffer with LocalFree()
    // - returns ERROR_SUCCESS on success, or a NTE_* / Win32 error code
    ProtectSecret: function(hDescriptor: NCRYPT_DESCRIPTOR_HANDLE; dwFlags: cardinal;
      pbData: pointer; cbData: cardinal; pMemPara: pointer; hWnd: HWND;
      var ppbProtectedBlob: pointer; var pcbProtectedBlob: cardinal): integer; stdcall;
    /// unprotect a blob previously generated by ProtectSecret()
    // - returns the associated protection descriptor in phDescriptor
    // - pbProtectedBlob/cbProtectedBlob contain the encrypted input blob
    // - returns an allocated clear-text buffer in ppbData/pcbData
    // - release the returned buffer with LocalFree()
    // - close phDescriptor with CloseProtectionDescriptor() when done
    // - returns ERROR_SUCCESS on success, or a NTE_* / Win32 error code
    UnprotectSecret: function(phDescriptor: PNCRYPT_DESCRIPTOR_HANDLE; dwFlags: cardinal;
      pbProtectedBlob: pointer; cbProtectedBlob: cardinal; pMemPara: pointer;
      hWnd: HWND; var ppbData: pointer; var pcbData: cardinal): integer; stdcall;
    /// release a CNG protection descriptor handle
    // - accepts handles returned by protection descriptor APIs or UnprotectSecret()
    // - the supplied handle should not be used after a successful call
    // - returns ERROR_SUCCESS on success, or a NTE_* / Win32 error code
    CloseProtectionDescriptor: function(
      hDescriptor: NCRYPT_DESCRIPTOR_HANDLE): integer; stdcall;
  public
    /// same as FreeObject() but raise ENCrypt on XP instead of GPF
    function FreeSafe(hObject: NCRYPT_HANDLE): integer;
    /// retrieve a cardinal property from a CNG provider or key
    // - raise ENCrypt on any NCryptGetProperty() error
    function GetCardinal(hObject: NCRYPT_HANDLE; PropertyName: PWideChar): cardinal;
    /// retrieve any CNG object property into a binary buffer
    // - returns '' for a zero-length property
    // - raise ENCrypt on NCryptGetProperty() errors
    function GetBuffer(hObject: NCRYPT_HANDLE; PropertyName: PWideChar): RawByteString;
    /// return the size in bits of a CNG key
    function KeyBits(hKey: NCRYPT_KEY_HANDLE): cardinal;
      {$ifdef HASINLINE} inline; {$endif}
    /// return the allowed NCRYPT_ALLOW_* usages of a CNG key
    function KeyUsage(hKey: NCRYPT_KEY_HANDLE): cardinal;
      {$ifdef HASINLINE} inline; {$endif}
    /// sign an already computed hash with a CNG private key
    // - Algo identifies the hash for RSA PKCS#1/PSS padding
    // - Mode selects ECDSA, RSA PKCS#1 or RSA-PSS signing
    // - PssSaltLen=0 means use HashLen, as expected by JOSE
    // - Silent adds NCRYPT_SILENT_FLAG to forbid any KSP user interface
    // - ECDSA result is the native fixed-width r || s returned by CNG
    // - raise ENCrypt on API or key-property errors
    function KeySign(hKey: NCRYPT_KEY_HANDLE; Hash: pointer; HashLen: cardinal;
      Algo: TNcryptHashAlgo; Mode: TNcryptSignMode; PssSaltLen: cardinal = 0;
      Silent: boolean = false): RawByteString;
    /// decrypt one RSA PKCS#1 v1.5 block with a CNG private key
    // - InputLen should match the RSA modulus size in bytes
    // - preallocates InputLen bytes to avoid a preliminary NCryptDecrypt()
    // size query, which could trigger an extra hardware-token operation
    // - Silent adds NCRYPT_SILENT_FLAG
    // - raises ENCrypt on CNG errors
    function KeyDecryptPkcs1(hKey: NCRYPT_KEY_HANDLE; Input: pointer;
      InputLen: cardinal; Silent: boolean = false): RawByteString;
    /// wrapper around the UnprotectSecret() API
    function Unprotect(Buf: pointer; Len: cardinal;
      Flags: cardinal = NCRYPT_SILENT_FLAG): RawByteString;
    /// try to decrypt a msLAPS-EncryptedPassword attribute binary value
    // - caller should pass TLdapAttribute.GetRaw binary value not the hexa text
    // - raise ENCrypt exception on decoding issue e.g. before Windows 8
    function LapsDecrypt(const bin: RawByteString): RawUtf8;
  end;

  /// define how TWinCertCngKey.Init() should allocate its CNG key
  // - wckSilent forbids any KSP user interface, e.g. PIN dialogs
  // - wckCompareKey verifies that the private key matches the certificate
  // - wckCache reuses the key attached to the certificate context, notably
  // CERT_KEY_CONTEXT_PROP_ID from PKCS12_NO_PERSIST_KEY imports
  TWinCertCngKeyOptions = set of (
    wckSilent,
    wckCompareKey,
    wckCache);

  /// short-lived CNG private key associated with a Windows certificate
  // - call Init() then Done(), typically within a try..finally block
  // - hides CryptAcquireCertificatePrivateKey() ownership semantics
  TWinCertCngKey = object
  private
    fCallerFree: boolean;
  public
    /// CNG private key returned by CryptAcquireCertificatePrivateKey()
    Handle: NCRYPT_KEY_HANDLE;
    /// acquire the CNG private key associated with a certificate
    // - returns NO_ERROR on success, or a Win32/NTE_* error code
    // - wckSilent forbids any KSP user interface
    // - default wckCompareKey verifies the key against the certificate
    // - wckCache reuses/caches CERT_KEY_CONTEXT_PROP_ID and takes precedence
    function Init(Ctxt: PCCERT_CONTEXT;
      Options: TWinCertCngKeyOptions = [wckCompareKey]): cardinal;
    /// release the CNG key if Windows told us that we own the handle
    procedure Done;
  end;

type
  // define CNG primitives handles as abstract pointers
  BCRYPT_HANDLE     = pointer;
  BCRYPT_ALG_HANDLE = type BCRYPT_HANDLE;
  BCRYPT_KEY_HANDLE = type BCRYPT_HANDLE;

  /// the FIPS 204 ML-DSA and FIPS 203 ML-KEM parameter sets of Windows 11 CNG
  // - kept local to mormot.lib.sspi to avoid any mormot.crypt dependency
  // - in the same order than ckaMlDsa44 .. ckaMlKem1024 in mormot.crypt.factory
  TBcryptMlAlgo = (
    bmaMlDsa44,
    bmaMlDsa65,
    bmaMlDsa87,
    bmaMlKem512,
    bmaMlKem768,
    bmaMlKem1024);

  /// the key material stored in a ML-DSA or ML-KEM CNG key blob
  // - bmbPublic is the FIPS 204 public key or FIPS 203 encapsulation key
  // - bmbPrivate is the FIPS 204 private key or FIPS 203 decapsulation key
  // - bmbSeed is the 32-byte ML-DSA or 64-byte ML-KEM (d || z) private seed
  TBcryptMlBlob = (
    bmbPublic,
    bmbPrivate,
    bmbSeed);

  /// header of BCRYPT_PQDSA_KEY_BLOB and BCRYPT_MLKEM_KEY_BLOB
  // - followed by the parameter set as UTF-16 text with its ending #0,
  // then by the raw key material, with no padding between them
  TBcryptMlKeyBlob = record
    dwMagic: cardinal;
    cbParameterSet: cardinal;
    cbKey: cardinal;
  end;
  PBcryptMlKeyBlob = ^TBcryptMlKeyBlob;

const
  /// BCrypt ML-DSA and ML-KEM algorithm identifiers, indexed by "is ML-KEM"
  BCRYPT_ML_ALGORITHM: array[boolean] of PWideChar = (
    'ML-DSA', 'ML-KEM');
  /// BCrypt ML-DSA and ML-KEM "ParameterSetName" property values
  BCRYPT_ML_PARAMETERSET: array[TBcryptMlAlgo] of PWideChar = (
    '44', '65', '87', '512', '768', '1024');
  /// BCrypt ML-DSA and ML-KEM key blob types, indexed by "is ML-KEM"
  BCRYPT_ML_BLOB: array[boolean, TBcryptMlBlob] of PWideChar = (
    ('PQDSAPUBLICBLOB', 'PQDSAPRIVATEBLOB', 'PQDSAPRIVATESEEDBLOB'),
    ('MLKEMPUBLICBLOB', 'MLKEMPRIVATEBLOB', 'MLKEMPRIVATESEEDBLOB'));
  /// BCrypt ML-DSA and ML-KEM key blob magic numbers, indexed by "is ML-KEM"
  BCRYPT_ML_MAGIC: array[boolean, TBcryptMlBlob] of cardinal = (
    ($4b505344, $4b535344, $53535344),  // 'DSPK' 'DSSK' 'DSSS'
    ($504b4c4d, $524b4c4d, $534b4c4d)); // 'MLKP' 'MLKR' 'MLKS'
  /// size in bytes of a ML-DSA signature or of a ML-KEM encapsulation
  BCRYPT_ML_SIZE: array[TBcryptMlAlgo] of word = (
    2420, 3309, 4627, 768, 1088, 1568);
  /// size in bytes of the shared secret of any ML-KEM parameter set
  BCRYPT_MLKEM_SECRET = 32;

type
  /// dynamically loaded CNG primitives API (unavailable on Windows XP)
  // - don't use TWinBCrypt.Create but global WinBCrypt factory function instead
  // - only defines what ML-DSA and ML-KEM need, as added to Windows 11 24H2
  TWinBCrypt = class(TSynLibrary)
  protected
    fMl: array[boolean] of BCRYPT_ALG_HANDLE; // cached ML-DSA / ML-KEM providers
  public
    /// load a CNG algorithm provider
    // - returns STATUS_SUCCESS (0) on success, or a NTSTATUS error code
    // - the returned handle should be released by CloseAlgorithmProvider()
    OpenAlgorithmProvider: function(var phAlgorithm: BCRYPT_ALG_HANDLE;
      pszAlgId, pszImplementation: PWideChar; dwFlags: cardinal): integer; stdcall;
    /// release a CNG algorithm provider
    CloseAlgorithmProvider: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      dwFlags: cardinal): integer; stdcall;
    /// create an empty key pair
    // - call SetProperty() as needed, then FinalizeKeyPair() before using the key
    GenerateKeyPair: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      var phKey: BCRYPT_KEY_HANDLE; dwLength, dwFlags: cardinal): integer; stdcall;
    /// set a property on a CNG algorithm provider or key
    SetProperty: function(hObject: BCRYPT_HANDLE; pszProperty: PWideChar;
      pbInput: pointer; cbInput, dwFlags: cardinal): integer; stdcall;
    /// compute the key pair created by GenerateKeyPair()
    FinalizeKeyPair: function(hKey: BCRYPT_KEY_HANDLE;
      dwFlags: cardinal): integer; stdcall;
    /// import a public key or a key pair from a key blob
    // - the returned key should be released by DestroyKey()
    ImportKeyPair: function(hAlgorithm: BCRYPT_ALG_HANDLE;
      hImportKey: BCRYPT_KEY_HANDLE; pszBlobType: PWideChar;
      var phKey: BCRYPT_KEY_HANDLE; pbInput: pointer;
      cbInput, dwFlags: cardinal): integer; stdcall;
    /// export a key into a key blob
    // - pbOutput = nil returns the expected size in pcbResult
    ExportKey: function(hKey, hExportKey: BCRYPT_KEY_HANDLE;
      pszBlobType: PWideChar; pbOutput: pointer; cbOutput: cardinal;
      var pcbResult: cardinal; dwFlags: cardinal): integer; stdcall;
    /// release a CNG key
    DestroyKey: function(hKey: BCRYPT_KEY_HANDLE): integer; stdcall;
    /// create a signature - of the message itself for ML-DSA
    SignHash: function(hKey: BCRYPT_KEY_HANDLE; pPaddingInfo, pbInput: pointer;
      cbInput: cardinal; pbOutput: pointer; cbOutput: cardinal;
      var pcbResult: cardinal; dwFlags: cardinal): integer; stdcall;
    /// verify a signature - of the message itself for ML-DSA
    VerifySignature: function(hKey: BCRYPT_KEY_HANDLE;
      pPaddingInfo, pbHash: pointer; cbHash: cardinal; pbSignature: pointer;
      cbSignature, dwFlags: cardinal): integer; stdcall;
    /// generate a shared secret and its encapsulation for a public key
    // - may be nil before Windows 11 24H2
    Encapsulate: function(hKey: BCRYPT_KEY_HANDLE; pbSecretKey: pointer;
      cbSecretKey: cardinal; var pcbSecretKey: cardinal; pbCipherText: pointer;
      cbCipherText: cardinal; var pcbCipherText: cardinal;
      dwFlags: cardinal): integer; stdcall;
    /// retrieve a shared secret from its encapsulation with a private key
    // - may be nil before Windows 11 24H2
    Decapsulate: function(hKey: BCRYPT_KEY_HANDLE; pbCipherText: pointer;
      cbCipherText: cardinal; pbSecretKey: pointer; cbSecretKey: cardinal;
      var pcbSecretKey: cardinal; dwFlags: cardinal): integer; stdcall;
  public
    /// release the cached algorithm providers and the library
    destructor Destroy; override;
    /// check if this Windows version knows ML-DSA or ML-KEM
    function MlAvailable(Kem: boolean): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// generate a new ML-DSA or ML-KEM key pair
    // - returns nil on error, or a key to be released by DestroyKey()
    function MlGenerate(Algo: TBcryptMlAlgo): BCRYPT_KEY_HANDLE;
    /// import a ML-DSA or ML-KEM key from its raw key material
    // - returns nil on error, e.g. if KeyLen does not match this parameter set,
    // or a key to be released by DestroyKey()
    function MlImport(Algo: TBcryptMlAlgo; Blob: TBcryptMlBlob;
      Key: pointer; KeyLen: PtrInt): BCRYPT_KEY_HANDLE;
    /// export the raw key material of a ML-DSA or ML-KEM key
    // - returns '' on error, e.g. for the bmbSeed of a key imported as bmbPrivate
    function MlExport(hKey: BCRYPT_KEY_HANDLE; Algo: TBcryptMlAlgo;
      Blob: TBcryptMlBlob): RawByteString;
    /// sign a message using pure ML-DSA with an empty context
    // - returns '' on error
    function MlSign(hKey: BCRYPT_KEY_HANDLE; Algo: TBcryptMlAlgo;
      Msg: pointer; MsgLen: PtrInt): RawByteString;
    /// generate a ML-KEM shared secret and its encapsulation for a public key
    function MlEncapsulate(hKey: BCRYPT_KEY_HANDLE; Algo: TBcryptMlAlgo;
      out Cipher, Secret: RawByteString): boolean;
    /// retrieve a ML-KEM shared secret from its encapsulation
    // - a tampered Cipher returns true with an unrelated Secret, as FIPS 203
    function MlDecapsulate(hKey: BCRYPT_KEY_HANDLE; Cipher: pointer;
      CipherLen: PtrInt; out Secret: RawByteString): boolean;
  end;


/// factory for late binding access to the Cryptography Next Generation (CNG) API
// - on XP may return nil for the functions so you may need to call NCrypt.Exists
function NCrypt: TNCrypt;
  {$ifdef HASINLINE} inline; {$endif}

/// factory for late binding access to the CNG primitives API of bcrypt.dll
// - is named WinBCrypt because BCrypt is a password hash in mormot.crypt.core
// - on XP may return nil for the functions: call e.g. WinBCrypt.MlAvailable()
function WinBCrypt: TWinBCrypt;
  {$ifdef HASINLINE} inline; {$endif}

var
  /// global variable used when inlining NCrypt wrapper function
  _NCrypt: TNCrypt;
  /// global variable used when inlining WinBCrypt wrapper function
  _WinBCrypt: TWinBCrypt;

/// function used when inlining NCrypt wrapper function
function InitializeNCrypt: TNCrypt;

/// function used when inlining WinBCrypt wrapper function
function InitializeWinBCrypt: TWinBCrypt;


implementation


{ ****************** Low-Level SSPI/SChannel Functions }

const
  secur32 = 'secur32.dll';

function QuerySecurityPackageInfoW;  external secur32;
function AcquireCredentialsHandleW;  external secur32;
function InitializeSecurityContextW; external secur32;
function AcceptSecurityContext;      external secur32;
function CompleteAuthToken;          external secur32;
function QueryContextAttributesW;    external secur32;
function ApplyControlToken;          external secur32;
function QuerySecurityContextToken;  external secur32;
function EncryptMessage;             external secur32;
function DecryptMessage;             external secur32;
function FreeContextBuffer;          external secur32;
function DeleteSecurityContext;      external secur32;
function FreeCredentialsHandle;      external secur32;

function CertFindCertificateInStore;        external crypt32;
function CertAddCertificateContextToStore;  external crypt32;
function CertAddEncodedCertificateToStore;  external crypt32;
function PFXImportCertStore;                external crypt32;
function CertCreateCertificateContext;      external crypt32;
function CertStrToNameW;                    external crypt32;
function CertCreateSelfSignCertificate;     external crypt32;
function CertGetIntendedKeyUsage;           external crypt32;
function CertGetEnhancedKeyUsage;           external crypt32;
function CertGetCertificateContextProperty; external crypt32;
function CryptAcquireCertificatePrivateKey; external crypt32;
function CertCreateCertificateChainEngine;  external crypt32;
procedure CertFreeCertificateChainEngine;   external crypt32;
function CertGetCertificateChain;           external crypt32;
procedure CertFreeCertificateChain;         external crypt32;
function CertVerifyCertificateChainPolicy;  external crypt32;
function CertNameToStrW;                    external crypt32;
function CryptFindOIDInfo;                  external crypt32;


{ TSecBuffer }

procedure TSecBuffer.Init(aType: cardinal; aData: pointer; aSize: cardinal);
begin
  BufferType := aType;
  pvBuffer := aData;
  cbBuffer := aSize;
end;


{ TSecBufferDesc }

procedure TSecBufferDesc.Init;
begin
  ulVersion := SECBUFFER_VERSION;
  pBuffers := @Data;
  cBuffers := 0;
end;

procedure TSecBufferDesc.Add(aType: cardinal; aData: pointer; aSize: cardinal);
begin
  if cBuffers >= cardinal(length(Data)) then
    raise ESynSspi.Create('TSecBufferDesc overflow)');
  Data[cBuffers].Init(aType, aData, aSize);
  inc(cBuffers);
end;

procedure TSecBufferDesc.Add(aType: cardinal; const aData: RawByteString);
begin
  Add(aType, pointer(aData), length(aData));
end;


{ TSecPkgConnectionInfo }

procedure FixProtocol(var dwProtocol: cardinal);
begin
  if dwProtocol and SP_PROT_TLS1_0 <> 0 then
    dwProtocol := 0
  else if dwProtocol and SP_PROT_TLS1_1 <> 0 then
    dwProtocol := 1
  else if dwProtocol and SP_PROT_TLS1_2 <> 0 then
    dwProtocol := 2
  else if dwProtocol and SP_PROT_TLS1_3 <> 0 then
    dwProtocol := 3;
end;

function TSecPkgConnectionInfo.ToText: RawUtf8;  // fallback on XP
var
  h: byte;
  alg, hsh, xch: TShort23;
begin
  // see https://learn.microsoft.com/en-us/windows/win32/seccrypto/alg-id                       
  FixProtocol(dwProtocol);
  if aiCipher and $1f in [14..17] then
    alg := 'AES'
  else if aiCipher = $6801 then
    alg := 'RC4-'
  else if aiCipher = $6603 then
    alg := '3DES-'
  else
    ToShortU(aiCipher and $1f, @alg);
  h := aiHash and $1f;
  case h of
    1..2:
      hsh := 'MD';
    3:
      hsh := 'MD5-';
    4, 12..14:
      begin
        hsh := 'SHA';
        if dwHashStrength = 0 then
          case h of
            4:
              dwHashStrength := 1;
            12:
              dwHashStrength := 256;
            13:
              dwHashStrength := 384;
            14:
              dwHashStrength := 512;
          end;
      end;
    9:
      hsh := 'HMAC';
  else
    ToShortU(h, @hsh);
  end;
  if (aiExch = $a400) or
     (aiExch = $2400) then
    xch := 'RSA'
  else if aiExch = $aa02 then
    xch := 'DH'
  else if aiExch = $aa05 then
    xch := 'ECDH'
  else if aiExch = $ae06 then
    xch := 'ECDHE'
  else if aiExch = $2203 then
    xch := 'ECDSA'
  else
    ToShortU(aiExch, @xch);
  _fmt('%s%d-%s%d-%s%d TLSv1.%d ', [xch, dwExchStrength, alg,
    dwCipherStrength, hsh, dwHashStrength, dwProtocol], result);
end;



{ ****************** Middle-Level SSPI Wrappers }

{ ESynSspi }

procedure CheckOK(const Ctx: ShortString; Res: cardinal);
  {$ifdef HASINLINE} inline; {$endif}
begin
  // SSPI does not use GetLastError but directly returns the error code
  // -> we use WinCheck() below for non-SSPI API which requires GetLastError
  if Res <> SEC_E_OK then
    ESynSspi.RaiseSspiError(Ctx, Res);
end;

class procedure ESynSspi.RaiseSspiError(const Ctx: ShortString; Res: cardinal);
begin
  raise CreateFmt('%s returned %s', [Ctx, OsErrorShort(Res)]);
end;

procedure InvalidateSecContext(var aSecContext: TSecContext);
begin
  aSecContext.CredHandle.dwLower := -1;
  aSecContext.CredHandle.dwUpper := -1;
  aSecContext.CtxHandle.dwLower  := -1;
  aSecContext.CtxHandle.dwUpper  := -1;
  aSecContext.ChannelBindingsHash := nil;
  aSecContext.ChannelBindingsHashLen := 0;
end;

procedure FreeSecurityContext(var handle: TSecHandle);
begin
  if (handle.dwLower = -1) and
     (handle.dwUpper = -1) then
    exit;
  DeleteSecurityContext(@handle);
  handle.dwLower := -1;
  handle.dwUpper := -1;
end;

procedure FreeCredentialsContext(var handle: TSecHandle);
begin
  if (handle.dwLower = -1) and
     (handle.dwUpper = -1) then
    exit;
  FreeCredentialsHandle(@handle);
  handle.dwLower := -1;
  handle.dwUpper := -1;
end;

procedure FreeSecContext(var aSecContext: TSecContext);
begin
  FreeSecurityContext(aSecContext.CtxHandle);
  FreeCredentialsContext(aSecContext.CredHandle);
  InvalidateSecContext(aSecContext);
end;


function SecEncrypt(var aSecContext: TSecContext;
  const aPlain: RawByteString): RawByteString;
var
  sizes: TSecPkgContext_Sizes;
  len: cardinal;
  token:   TTemp128; // Usually 60 bytes
  padding: TTemp64;  // Usually 1 byte
  inDesc: TSecBufferDesc;
  buffer: RawByteString;
  status: integer;
  res: PByte;
begin
  FastAssignNew(result);
  // sizes.cbSecurityTrailer is size of the trailer (signature + padding) block
  CheckOK('SecEncrypt QueryContextAttributesW',
    QueryContextAttributesW(@aSecContext.CtxHandle, SECPKG_ATTR_SIZES, @sizes));
  if (sizes.cbSecurityTrailer > SizeOf(token)) or
     (sizes.cbBlockSize > SizeOf(padding)) then
    raise ESynSspi.Create('SecEncrypt: unexpected ATTR_SIZES');
  FillCharFast(token, sizes.cbSecurityTrailer, 0);
  FillCharFast(padding, sizes.cbBlockSize, 0);
  // Encoding done in-place, so we copy the data into the local buffer
  FastSetRawByteString(buffer, pointer(aPlain), Length(aPlain));
  // Encrypted data buffer structure:
  //
  // SSPI/Kerberos Interoperability with GSSAPI
  // https://msdn.microsoft.com/library/windows/desktop/aa380496.aspx
  // https://learn.microsoft.com/en-us/windows/win32/secauthn/sspi-kerberos-interoperability-with-gssapi
  //
  // GSS-API wrapper for Microsoft's Kerberos SSPI in Windows 2000
  // http://www.kerberos.org/software/samples/gsskrb5/gsskrb5/krb5/krb5msg.c
  //
  //   cbSecurityTrailer bytes   SrcLen bytes     cbBlockSize bytes or less
  //   (60 bytes)                                 (0 bytes, not used)
  // +-------------------------+----------------+--------------------------+
  // | Trailer                 | Data           | padding                  |
  // +-------------------------+----------------+--------------------------+
  {%H-}inDesc.Init;
  inDesc.Add(SECBUFFER_TOKEN, @token[0], sizes.cbSecurityTrailer);
  inDesc.Add(SECBUFFER_DATA, buffer);
  inDesc.Add(SECBUFFER_PADDING, @padding, sizes.cbBlockSize);
  status := EncryptMessage(@aSecContext.CtxHandle, 0, @inDesc, 0);
  if status < 0 then
    CheckOK('EncryptMessage', status);
  len := inDesc.Data[0].cbBuffer + inDesc.Data[1].cbBuffer + inDesc.Data[2].cbBuffer;
  SetLength(result, len);
  res := pointer(result);
  MoveFast(inDesc.Data[0].pvBuffer^, res^, inDesc.Data[0].cbBuffer);
  inc(res, inDesc.Data[0].cbBuffer);
  MoveFast(inDesc.Data[1].pvBuffer^, res^, inDesc.Data[1].cbBuffer);
  inc(res, inDesc.Data[1].cbBuffer);
  MoveFast(inDesc.Data[2].pvBuffer^, res^, inDesc.Data[2].cbBuffer);
end;

function SecDecrypt(var aSecContext: TSecContext;
  var aEncrypted: RawByteString): RawByteString;
var
  enclen, siglen: cardinal;
  buf: PByte;
  inDesc: TSecBufferDesc;
  status: integer;
  qop: cardinal;
begin
  enclen := Length(aEncrypted);
  buf := PByte(aEncrypted);
  if enclen < SizeOf(cardinal) then
    raise ESynSspi.CreateFmt('SecDecrypt enclen=%d', [enclen]);
  // Hack for compatibility with previous versions.
  // Should be removed in future.
  // Old version buffer format - first 4 bytes is Trailer length, skip it.
  // 16 bytes for NTLM and 60 bytes for Kerberos
  siglen := PCardinal(buf)^;
  if (siglen = 16) or
     (siglen = 60) then
  begin
    inc(buf, SizeOf(cardinal));
    dec(enclen, SizeOf(cardinal));
  end;
  {%H-}inDesc.Init;
  inDesc.Add(SECBUFFER_STREAM, buf, enclen);
  inDesc.Add(SECBUFFER_DATA);
  status := DecryptMessage(@aSecContext.CtxHandle, @inDesc, 0, qop);
  if status < 0 then
    CheckOK('DecryptMessage', status);
  FastSetRawByteString(result, inDesc.Data[1].pvBuffer, inDesc.Data[1].cbBuffer);
end;


function TlsConnectionInfo(var Ctxt: TCtxtHandle): RawUtf8;
var
  nfo: TSecPkgConnectionInfo;
  cip: TSecPkgCipherInfo; // Vista+ attribute
begin
  FastAssignNew(result);
  FillCharFast(nfo, SizeOf(nfo), 0);
  if QueryContextAttributesW(
      @Ctxt, SECPKG_ATTR_CONNECTION_INFO, @nfo) <> SEC_E_OK then
    exit;
  FillCharFast(cip, SizeOf(cip), 0);
  cip.dwVersion := SECPKGCONTEXT_CIPHERINFO_V1;
  if (OSVersion >= wVista) and
     (QueryContextAttributesW(
        @Ctxt, SECPKG_ATTR_CIPHER_INFO, @cip) = SEC_E_OK) and
     (cip.szCipherSuite[0] <> #0) then
  begin
    FixProtocol(nfo.dwProtocol); // cip.dwProtocol seems incorrect :(
    _fmt('%s TLSv1.%d ',
      [PWideChar(@cip.szCipherSuite), nfo.dwProtocol], result);
  end
  else
    result := nfo.ToText; // fallback on XP
end;

function TlsCertInfo(var Ctxt: TCtxtHandle; out Info: TWinCertInfo): boolean;
var
  nfo: PCCERT_CONTEXT;
begin
  result := false;
  nfo := nil;
  if QueryContextAttributesW(
      @Ctxt, SECPKG_ATTR_REMOTE_CERT_CONTEXT, @nfo) = SEC_E_OK then
    try
      result := WinCertCtxtDecode(nfo, Info);
    finally
      CertFreeCertificateContext(nfo);
    end;
end;

function TlsCertRaw(var Ctxt: TCtxtHandle; SignOid: PRawUtf8): RawByteString;
var
  nfo: PCCERT_CONTEXT;
begin
  FastAssignNew(result);
  if SignOid <> nil then
    SignOid^ := '';
  nfo := nil;
  if QueryContextAttributesW(
      @Ctxt, SECPKG_ATTR_REMOTE_CERT_CONTEXT, @nfo) = SEC_E_OK then
    try
      FastSetRawByteString(result, nfo.pbCertEncoded, nfo.cbCertEncoded);
      if (SignOid <> nil) and
         (nfo^.pCertInfo <> nil) then
        SignOid^ := nfo^.pCertInfo^.SignatureAlgorithm.pszObjId;
    finally
      CertFreeCertificateContext(nfo);
    end;
end;

procedure WinCertAlgoName(const OID: RawUtf8; out Name: RawUtf8);
var
  nfo: PCRYPT_OID_INFO;
begin
  if OID = '' then
    exit;
  nfo := CryptFindOIDInfo(CRYPT_OID_INFO_OID_KEY, pointer(OID), 0);
  if nfo <> nil then
    // from Windows API
    Win32PWideCharToUtf8(nfo^.pwszName, Name)
  else
    // minimal decoding fallback for Windows XP
    Name := CertAlgoName(OID);
end;

procedure WinCertName(var Name: CERT_NAME_BLOB; out Text: RawUtf8;
  StrType: cardinal);
var
  len: PtrInt;
  tmp: TWide4K;
begin
  len := CertNameToStrW(X509_ASN_ENCODING, Name, StrType, @tmp, SizeOf(tmp));
  if len <> 0 then
    Win32PWideCharToUtf8(@tmp, len - 1, Text);
end;

function WinCertDecode(const Asn1: RawByteString; out Cert: TWinCertInfo;
  StrType: cardinal): boolean;
var
  ctx: PCCERT_CONTEXT;
begin
  result := false;
  ctx := CertCreateCertificateContext(
    X509_ASN_ENCODING or PKCS_7_ASN_ENCODING, pointer(Asn1), length(Asn1));
  if ctx = nil then
    exit; // caller may use GetLastError
  result := WinCertCtxtDecode(ctx, Cert, StrType);
  CertFreeCertificateContext(ctx);
end;

function ExtractX500(const Pattern, Text: RawUtf8): RawUtf8;
var
  i, j, o: PtrInt;
  t: RawUtf8;
begin
  FastAssignNew(result);
  o := 1;
  repeat
    i := PosEx(Pattern, Text, o);
    if i = 0 then
      exit;
    o := i + 1;
  until (i = 1) or
        (Text[i - 1] in [',', ' ']);
  inc(i, length(Pattern));
  t := Text;
  if t[i] = '"' then
  begin
    inc(i);
    o := i;
    repeat
      j := PosEx('"', t, o);
      if (j = 0) or
         (t[j + 1] <> '"') then
        break;
      delete(t, j, 1); // "" -> "
      o := j + 1;
    until false;
  end
  else
    j := PosEx(',', t, i);
  if j = 0 then
    j := 1000;
  TrimCopy(t, i, j - i, result);
end;

function ParseAltNames(P: PByteArray; L: PtrInt): RawUtf8;
begin // rough parsing, but works with most simple content
  FastAssignNew(result);
  { 2.5.29.17 = 30:20:
                  82:0c: 73:79:6e:6f:70:73:65:2e:69:6e:66:6f:
                  82:10: 77:77:77:2e:73:79:6e:6f:70:73:65:2e:69:6e:66:6f
    into 'synopse.info, www.synopse.info' }
  dec(L, 2);
  if (L <= 0) or
     (P[0] <> $30) or
     (P[1] and $80 <> 0) or
     (P[1] <> L) then
    exit;
  P := @P[2]; // 30:xx initial sequence
  repeat
    if (L <= 2) or
       (P[1] and $80 <> 0) then
      exit;
    dec(L, P[1] + 2);
    if L < 0 then
      exit;
    if P[0] = $82 then // CHOICE dNSName [2] IA5String
    begin
      AppendBufferToUtf8(pointer(@P[2]), P[1], result);
      if L = 0 then
        break;
      AppendShortToUtf8(', ', result);
    end;
    P := @P[P[1] + 2]; // next choice
  until L = 0;
end;

const
  ENU_PREFIX: PAnsiChar = '1.3.6.1.5.5.7.3.';    // len=16
  ENU_SUFFIX: array[wkuTlsServer..wkuTimestamp] of AnsiChar = (
    '1',  // wkuTlsServer
    '2',  // wkuTlsClient
    '4',  // wkuEmail
    '3',  // wkuCodeSign
    '9',  // wkuOcspSign
    '8'); // wkuTimestamp

function WinCertCtxtDecode(Ctxt: PCCERT_CONTEXT; out Cert: TWinCertInfo;
  StrType: cardinal): boolean;
var
  nfo: PCERT_INFO;
  i, j, o: PtrInt;
  oid: PAnsiChar;
  u: TWinCertUsage;
  ku: byte;
  len: cardinal;
  sub: RawUtf8;
  e: PCERT_EXTENSION;
  c: PWinCertExtension;
  key: TWinCertKeyProviderInfo;
  tmp: TSynTempBuffer;
begin
  result := false;
  if Ctxt = nil then
    exit;
  Finalize(Cert);
  FillcharFast(Cert, SizeOf(Cert), 0);
  Cert.KeyProviderType := high(cardinal); // 0 means CNG, high() means unknown
  nfo := Ctxt^.pCertInfo;
  with nfo^.SerialNumber do
    ToHumanHex(Cert.Serial, pointer(pbData), cbData, {reverse=}true);
  ku := 0;
  if CertGetIntendedKeyUsage(X509_ASN_ENCODING, nfo, @ku, SizeOf(ku)) then
    for u := low(WIN_CERT_USAGE) to high(WIN_CERT_USAGE) do
      if ku and WIN_CERT_USAGE[u] <> 0 then
        include(Cert.Usage, u);
  len := {%H-}tmp.Init;
  if CertGetEnhancedKeyUsage(Ctxt, 0, tmp.buf, len) then
    with PCERT_ENHKEY_USAGE(tmp.buf)^ do
      for i := 0 to integer(cUsageIdentifier) - 1 do
      begin
        oid := rgpszUsageIdentifier[i];
        if not CompareMemSmall(oid, ENU_PREFIX, 16) then
          continue;
        inc(oid, 16);
        if oid[1] = #0 then
        begin
          j := ByteScanIndex(@ENU_SUFFIX, length(ENU_SUFFIX), ord(oid[0]));
          if j >= 0 then
            include(Cert.Usage, TWinCertUsage(j + ord(low(ENU_SUFFIX))));
        end;
      end;
  WinCertName(nfo^.Issuer, Cert.IssuerName, StrType);
  WinCertName(nfo^.Subject, Cert.SubjectName, StrType);
  if StrType = CERT_X500_NAME_STR then
    sub := Cert.SubjectName // we already have the expected layout
  else
    WinCertName(nfo^.Subject, sub, CERT_X500_NAME_STR);
  Cert.Name := ExtractX500('CN=', sub);
  if Cert.Name = '' then
    Cert.Name := ExtractX500('O=', sub);
  if Cert.Name = '' then
  begin
    len := tmp.Init;
    if CertGetCertificateContextProperty(
        Ctxt, CERT_FRIENDLY_NAME_PROP_ID, tmp.buf, len) then
      Win32PWideCharToUtf8(tmp.buf, Cert.Name);
  end;
  with nfo^.IssuerUniqueId do
    ToHumanHex(Cert.IssuerID, pointer(pbData), cbData);
  with nfo^.SubjectUniqueId do
    ToHumanHex(Cert.SubjectID, pointer(pbData), cbData);
  Cert.NotBefore := FileTimeToDateTime(nfo^.NotBefore);
  Cert.NotAfter  := FileTimeToDateTime(nfo^.NotAfter);
  Cert.Algorithm := nfo^.SignatureAlgorithm.pszObjId;
  WinCertAlgoName(Cert.Algorithm, Cert.AlgorithmName);
  Cert.PublicKeyAlgorithm := nfo^.SubjectPublicKeyInfo.Algorithm.pszObjId;
  WinCertAlgoName(Cert.PublicKeyAlgorithm, Cert.PublicKeyAlgorithmName);
  with nfo^.SubjectPublicKeyInfo.PublicKey do
    FastSetRawByteString(Cert.PublicKeyContent, pbData, cbData);
  if WinCertCtxtKeyProvider(Ctxt, key) then
  begin
    Cert.KeyContainer     := key.Container;
    Cert.KeyProvider      := key.Provider;
    Cert.KeyProviderType  := key.ProviderType;
    Cert.KeyProviderFlags := key.Flags;
    Cert.KeySpec          := key.KeySpec;
    Cert.Hash             := key.Hash;
  end;
  SetLength(Cert.Extension, nfo^.cExtension);
  c := pointer(Cert.Extension);
  e := nfo^.rgExtension;
  for i := 1 to nfo^.cExtension do
  begin
    // store the raw extension content as hexadecimal
    c^.OID := e^.pszObjId;
    c^.Critical := e^.fCritical;
    ToHumanHex(c^.Value, pointer(e^.Blob.pbData), e^.Blob.cbData);
    // decode most needed information
    if c^.OID = '2.5.29.17' then // e.g. 'synopse.info, www.synopse.info'
      Cert.SubjectAltNames := ParseAltNames(e^.Blob.pbData, e^.Blob.cbData)
    else if c^.OID = '2.5.29.19' then
    begin
      if PosEx('01:ff', c^.Value) <> 0 then
        include(Cert.Usage, wkuCA); // X509v3 Basic Constraints: CA:TRUE
    end
    else if c^.OID = '2.5.29.14' then
    begin
     if (Cert.SubjectID = '') and
        (copy(c^.Value, 1, 6) = '04:14:') then // rough parsing of 20-byte IDs
       Cert.SubjectID := copy(c^.Value, 7, 59)
    end
    else if c^.OID = '2.5.29.35' then // authorityKeyIdentifier
    begin
      if (Cert.IssuerID = '') and
         (length(c^.Value) > 60) then
      begin
        o := PosEx('80:14:', c^.Value); // rough detection of 20-byte IDs
        if o <> 0 then
          Cert.IssuerID := copy(c^.Value, o + 6, 59);
      end;
    end;
    inc(c);
    inc(e);
  end;
  result := true;
end;

function _WinCertInfoToText(const c: TWinCertInfo): RawUtf8;
begin
  // roughly follow X509_print() OpenSSL formatting with basic fields only
  Join([
    'Certificate:'#13#10 +
    '  Serial Number:'#13#10 +
    '    ', c.Serial, #13#10 +
    '  Signature Algorithm: ', c.AlgorithmName, #13#10 +
    '  Issuer: ', c.IssuerName, #13#10 +
    '  Validity:'#13#10 +
    '    Not Before: ', OsDateTimeToText(c.NotBefore), #13#10 +
    '    Not After : ', OsDateTimeToText(c.NotAfter), #13#10 +
    '  Subject: ', c.SubjectName, #13#10 +
    '  Subject Public Key Info:'#13#10 +
    '    Public Key Algorithm: ', c.PublicKeyAlgorithmName, #13#10 +
    '    OID: ', c.PublicKeyAlgorithm, #13#10 +
    '  X509v3 extensions:'#13#10], result);
  if c.SubjectID <> '' then
    result := Join([result, '    X509v3 Subject Key Identifier:'#13#10 +
                            '      ', c.SubjectID, #13#10]);
  if c.IssuerID <> '' then
    result := Join([result, '    X509v3 Authority Key Identifier:'#13#10 +
                            '      ', c.IssuerID, #13#10]);
  if c.SubjectAltNames <> '' then
    result := Join([result, '    X509v3 Subject Alternative Name:'#13#10 +
                            '      ', c.SubjectAltNames, #13#10]);
  // other extensions will be properly written by mormot.crypt.secure code
end;

function WinCertCtxtKeyProvider(Ctxt: PCCERT_CONTEXT;
  out Info: TWinCertKeyProviderInfo): boolean;
var
  len: cardinal;
  p: PCRYPT_KEY_PROV_INFO;
  tmp: TSynTempBuffer;
  h: THash160 absolute tmp;
begin
  result := false;
  Finalize(Info);
  FillCharFast(Info, SizeOf(Info), 0);
  Info.ProviderType := high(cardinal);
  if Ctxt = nil then
    exit;
  len := 0;
  if not CertGetCertificateContextProperty(
      Ctxt, CERT_KEY_PROV_INFO_PROP_ID, nil, len) or
     (len < SizeOf(CRYPT_KEY_PROV_INFO)) then
    exit;
  tmp.Init(len);
  try
    if not CertGetCertificateContextProperty(
        Ctxt, CERT_KEY_PROV_INFO_PROP_ID, tmp.buf, len) then
      exit;
    p := tmp.buf;
    Win32PWideCharToUtf8(p^.pwszContainerName, Info.Container);
    Win32PWideCharToUtf8(p^.pwszProvName, Info.Provider);
    Info.ProviderType := p^.dwProvType;
    Info.Flags := p^.dwFlags;
    Info.KeySpec := p^.dwKeySpec;
    result := true;
  finally
    tmp.Done;
  end;
  len := SizeOf(h); // 20 bytes of a SHA-1 hash
  if CertGetCertificateContextProperty(Ctxt, CERT_HASH_PROP_ID, @h, len) then
    ToHumanHex(Info.Hash, @h, len);
end;

function WinCertStoreImportPfx(const Pfx: RawByteString; const Password: SpiUtf8;
  out Store: HCERTSTORE; Flags: cardinal): cardinal;
var
  blob: TCryptDataBlob;
  pwd: PWideChar;
  tmp: TSynTempBuffer;
begin
  Store := nil;
  result := ERROR_INVALID_DATA;
  if Pfx = '' then
    exit;
  blob.cbData := length(Pfx);
  blob.pbData := pointer(Pfx);
  pwd := nil;
  if Password <> '' then
    pwd := Utf8ToWin32PWideChar(Password, tmp);
  try
    Store := PFXImportCertStore(@blob, pwd, Flags);
    if Store <> nil then
      result := NO_ERROR
    else
      result := GetLastError; // capture before wiping/freeing temporary data
  finally
    if pwd <> nil then
    begin
      FillCharFast(tmp.buf^, tmp.len * SizeOf(WideChar), 0); // wipe UTF-16
      tmp.Done;
    end;
  end;
end;

procedure WinCertStoreDeleteImportedCngKeys(Store: HCERTSTORE; const Log: TSynLogProc);
var
  ctxt: PCCERT_CONTEXT;
  info: TWinCertKeyProviderInfo;
  prov: NCRYPT_PROV_HANDLE;
  key: NCRYPT_KEY_HANDLE;
  providerName, containerName: SynUnicode;
  id: RawUtf8;
  ids: TRawUtf8DynArray;
  err: cardinal;
begin
  if Store = nil then
    exit;
  ctxt := nil;
  try
    repeat
      ctxt := CertEnumCertificatesInStore(Store, ctxt);
      if ctxt = nil then
        break;
      if not WinCertCtxtKeyProvider(ctxt, info) or
         (info.ProviderType <> 0) or // LoadPKCS12() is CNG-only
         (info.Container = '') or
         (info.Provider = '') then
        continue;
      // a chain may contain several certificates referencing the same key
      Join([info.Provider, #0, Info.Container], id);
      if (ids <> nil) and
         (FindNonVoidRawUtf8(pointer(ids), pointer(id), length(id), length(ids)) >= 0) then
        continue;
      _addutf8(ids, id);
      prov := nil;
      providerName := SynUnicode(info.Provider);
      err := NCrypt.OpenStorageProvider(prov, pointer(providerName), 0);
      if err = NO_ERROR then
        try
          key := nil;
          containerName := SynUnicode(info.Container);
          err := NCrypt.OpenKey(prov, key, pointer(containerName), 0,
            info.Flags and NCRYPT_MACHINE_KEY_FLAG);
          if err = NO_ERROR then
          begin
            err := NCrypt.DeleteKey(key, 0); // also frees the key on success
            if err <> NO_ERROR then
              NCrypt.FreeObject(NCRYPT_HANDLE(key));
          end;
        finally
          NCrypt.FreeObject(NCRYPT_HANDLE(prov));
        end;
      if (err <> NO_ERROR) and
         Assigned(Log) then
        Log(sllWarning,
          'LoadPkcs12: unable to delete imported CNG key % via % [%]',
          [info.Container, info.Provider, OsErrorShort(err)], nil);
    until false;
  finally
    if ctxt <> nil then
      CertFreeCertificateContext(ctxt);
  end;
end;


{ ****************** High-Level Client and Server Authentication using SSPI }

var
  ForceSecKerberosSpn: SynUnicode;
  NtlmName, NegotiateName: SynUnicode;

type
  TGssBindIdent = array[0..20] of AnsiChar;
  TGssBind = packed record
    head: TSecChannelBindings;
    ident: TGssBindIdent;
    hash: THash512;
  end;

const
  GSS_SERVERENDPOINT: TGssBindIdent = 'tls-server-end-point:';

procedure SetBind(const SC: TSecContext; var Desc: TSecBufferDesc; var Bind: TGssBind);
begin
  if OSVersion < wSeven then
    exit; // this API is not available on XP and Vista
  if SC.ChannelBindingsHashLen > SizeOf(Bind.hash) then
     raise ESynSspi.CreateFmt('ClientSspi: ChannelBindingsHashLen=%d>%d',
       [SC.ChannelBindingsHashLen, SizeOf(Bind.hash)]);
  FillCharFast(Bind.head, SizeOf(Bind.head), 0);
  Bind.ident := GSS_SERVERENDPOINT;
  MoveFast(SC.ChannelBindingsHash^, Bind.hash, SC.ChannelBindingsHashLen);
  Bind.head.dwApplicationDataOffset := SizeOf(Bind.head);
  Bind.head.cbApplicationDataLength := SizeOf(Bind.Ident) + SC.ChannelBindingsHashLen;
  Desc.Add(SECBUFFER_CHANNEL_BINDINGS,
    @Bind, SizeOf(Bind.head) + Bind.head.cbApplicationDataLength);
end;

function ClientSspiAuthWorker(var aSecContext: TSecContext;
  const aInData: RawByteString; pszTargetName: PWideChar;
  pAuthData: PSecWinntAuthIdentityW;
  out aOutData: RawByteString): boolean;
var
  inDesc, outDesc: TSecBufferDesc;
  ctx: PSecHandle;
  isc, attr: cardinal;
  status: integer;
  bind: TGssBind;
begin
  {%H-}inDesc.Init;
  {%H-}outDesc.Init;
  if (aSecContext.CredHandle.dwLower = -1) and
     (aSecContext.CredHandle.dwUpper = -1) then
  begin
    CheckOK('Client AcquireCredentialsHandleW',
      AcquireCredentialsHandleW(nil, pointer(NegotiateName), SECPKG_CRED_OUTBOUND,
      nil, pAuthData, nil, nil, @aSecContext.CredHandle, nil));
    ctx := nil;
  end
  else
  begin
    inDesc.Add(SECBUFFER_TOKEN, aInData);
    ctx := @aSecContext.CtxHandle;
  end;
  if aSecContext.ChannelBindingsHash <> nil then
    SetBind(aSecContext, inDesc, bind);
  outDesc.Add(SECBUFFER_TOKEN);
  isc := ISC_REQ_ALLOCATE_MEMORY or
         ISC_REQ_CONFIDENTIALITY or
         ISC_REQ_INTEGRITY;
  if pszTargetName <> nil then
    isc := isc or ISC_REQ_MUTUAL_AUTH;
  status := InitializeSecurityContextW(@aSecContext.CredHandle, ctx,
    pszTargetName, isc, 0, SECURITY_NATIVE_DREP, @inDesc, 0,
    @aSecContext.CtxHandle, @outDesc, attr, nil);
  result := (status = SEC_I_CONTINUE_NEEDED) or
            (status = SEC_I_COMPLETE_AND_CONTINUE);
  if (status = SEC_I_COMPLETE_NEEDED) or
     (status = SEC_I_COMPLETE_AND_CONTINUE) then
  begin
    status := CompleteAuthToken(@aSecContext.CtxHandle, @outDesc);
    if status < 0 then
      CheckOK('Client CompleteAuthToken', status);
  end
  else if status < 0 then
    CheckOK('Client InitializeSecurityContextW', status);
  FastSetRawByteString(aOutData, outDesc.Data[0].pvBuffer, outDesc.Data[0].cbBuffer);
  FreeContextBuffer(outDesc.Data[0].pvBuffer);
end;

function ClientSspiAuth(var aSecContext: TSecContext;
  const aInData: RawByteString; const aSecKerberosSpn: RawUtf8;
  out aOutData: RawByteString): boolean;
var
  name: PWideChar;
begin
  if aSecKerberosSpn <> '' then
    name := pointer(SynUnicode(aSecKerberosSpn))
  else
    name := pointer(ForceSecKerberosSpn);
  result :=  ClientSspiAuthWorker(
    aSecContext, aInData, name, nil, aOutData);
end;

function ClientSspiAuthWithPassword(var aSecContext: TSecContext;
  const aInData: RawByteString; const aUserName: RawUtf8;
  const aPassword: SpiUtf8;  const aSecKerberosSpn: RawUtf8;
  out aOutData: RawByteString): boolean;
var
  i, j: PtrInt;
  domain, user, password: SynUnicode;
  ident: TSecWinntAuthIdentityW;
  spn: PWideChar;
  u: RawUtf8;
begin
  if aSecKerberosSpn <> '' then
    spn := pointer(SynUnicode(aSecKerberosSpn))
  else
    spn := pointer(ForceSecKerberosSpn);
  i := PosExChar('\', aUserName);
  if i = 0 then
  begin
    if spn <> nil then
    begin
      // extract from 'HTTP/webserver@REALM'
      u := RawUtf8(spn);
      j := PosExChar('@', u);
      if j <> 0 then
        domain := SynUnicode(copy(u, j + 1, 100));
      // domain is required, otherwise deprecated NTLM is used
    end;
    user := SynUnicode(aUserName);
  end
  else
  begin
    // extract from 'domain\user'
    domain := SynUnicode(Copy(aUserName, 1, i - 1));
    user   := SynUnicode(Copy(aUserName, i + 1, MaxInt));
  end;
  password := SynUnicode(aPassword);
  FillCharFast(ident, SizeOf(ident), 0);
  ident.Domain         := pointer(domain);
  ident.DomainLength   := Length(domain);
  ident.User           := pointer(user);
  ident.UserLength     := Length(user);
  ident.Password       := pointer(password);
  ident.PasswordLength := Length(password);
  ident.Flags          := SEC_WINNT_AUTH_IDENTITY_UNICODE;
  result := ClientSspiAuthWorker(aSecContext, aInData, spn, @ident, aOutData);
  //FillCharFast(pointer(password)^, length(password) * 2, 0); // anti-forensic
end;

function ServerSspiDataNtlm(const aInData: RawByteString): boolean;
begin
  result := (length(aInData) >= SizeOf(cardinal)) and
            (PCardinal(aInData)^ or $20202020 = NTLM_LO);
end;

function ServerSspiAuth(var aSecContext: TSecContext;
  const aInData: RawByteString; out aOutData: RawByteString): boolean;
var
  inDesc, outDesc: TSecBufferDesc;
  pkg: PWideChar;
  ctx: PSecHandle;
  attr: cardinal;
  status: integer;
  bind: TGssBind;
begin
  {%H-}inDesc.Init;
  {%H-}outDesc.Init;
  inDesc.Add(SECBUFFER_TOKEN, aInData);
  if (aSecContext.CredHandle.dwLower = -1) and
     (aSecContext.CredHandle.dwUpper = -1) then
  begin
    if ServerSspiDataNtlm(aInData) then
      pkg := pointer(NtlmName) // backward compatible but unsafe/legacy
    else
      pkg := pointer(NegotiateName);
    CheckOK('Server AcquireCredentialsHandleW',
      AcquireCredentialsHandleW(nil, pkg, SECPKG_CRED_INBOUND,
        nil, nil, nil, nil, @aSecContext.CredHandle, nil));
    ctx := nil;
  end
  else
    ctx := @aSecContext.CtxHandle;
  if aSecContext.ChannelBindingsHash <> nil then
    SetBind(aSecContext, inDesc, bind);
  outDesc.Add(SECBUFFER_TOKEN);
  status := AcceptSecurityContext(@aSecContext.CredHandle, ctx, @inDesc,
    ASC_REQ_ALLOCATE_MEMORY or ASC_REQ_CONFIDENTIALITY,
    SECURITY_NATIVE_DREP, @aSecContext.CtxHandle, @outDesc, attr, nil);
  result := (status = SEC_I_CONTINUE_NEEDED) or
            (status = SEC_I_COMPLETE_AND_CONTINUE); // need more client input
  if (status = SEC_I_COMPLETE_NEEDED) or
     (status = SEC_I_COMPLETE_AND_CONTINUE) then
  begin
    status := CompleteAuthToken(@aSecContext.CtxHandle, @outDesc);
    if status < 0 then
      CheckOK('Server CompleteAuthToken', status);
  end
  else if status < 0 then
    CheckOK('Server AcceptSecurityContext', status);
  FastSetRawByteString(aOutData, outDesc.Data[0].pvBuffer, outDesc.Data[0].cbBuffer);
  FreeContextBuffer(outDesc.Data[0].pvBuffer);
end;

procedure ServerSspiAuthUser(var aSecContext: TSecContext;
  out aUserName: RawUtf8);
var
  Names: SecPkgContext_NamesW;
begin
  CheckOK('ServerSspiAuthUser QueryContextAttributesW',
    QueryContextAttributesW(@aSecContext.CtxHandle, SECPKG_ATTR_NAMES, @Names));
  Win32PWideCharToUtf8(Names.sUserName, aUserName);
  FreeContextBuffer(Names.sUserName);
end;

function ServerSspiAuthToken(var aSecContext: TSecContext): THandle;
begin
  if QuerySecurityContextToken(@aSecContext.CtxHandle, result) <> 0 then
    result := INVALID_HANDLE_VALUE;
end;

function ServerSspiAuthGroup(var aSecContext: TSecContext;
  const aGroup: RawSidDynArray): boolean;
var
  token: THandle;
begin
  result := false;
  if QuerySecurityContextToken(@aSecContext.CtxHandle, token) <> 0 then
    exit;
  result := TokenHasAnyGroup(token, aGroup);
  CloseHandle(token);
end;

function SecPackageName(var aSecContext: TSecContext): RawUtf8;
var
  NegotiationInfo: TSecPkgContext_NegotiationInfo;
begin
  CheckOK('SecPackageName',
    QueryContextAttributesW(@aSecContext.CtxHandle,
      SECPKG_ATTR_NEGOTIATION_INFO, @NegotiationInfo));
  Win32PWideCharToUtf8(NegotiationInfo.PackageInfo^.Name, result);
  FreeContextBuffer(NegotiationInfo.PackageInfo);
end;

procedure ClientForceSpn(const aSecKerberosSpn: RawUtf8);
begin
  ForceSecKerberosSpn := SynUnicode(aSecKerberosSpn);
end;

function ClientForcedSpn: RawUtf8;
begin
  result := RawUtf8(ForceSecKerberosSpn); // from SynUnicode
end;

procedure GetPackageNames;
var
  SecPkgInfo: PSecPkgInfoW;
begin
  if QuerySecurityPackageInfoW('NTLM', SecPkgInfo) = 0 then
  begin
    NtlmName := SecPkgInfo^.Name; // typically 'NTLM'
    FreeContextBuffer(SecPkgInfo);
  end
  else
    NtlmName := 'NTLM';
  if QuerySecurityPackageInfoW('Negotiate', SecPkgInfo) = 0 then
  begin
    NegotiateName := SecPkgInfo^.Name;
    FreeContextBuffer(SecPkgInfo); // typically 'Negotiate'
  end
  else
    NegotiateName := 'Negotiate';
end;

function InitializeDomainAuth: boolean;
begin
  // resolve security package names once at startup 
  if NegotiateName = '' then
    GetPackageNames;
  // SSPI is linked from standard secur32.dll so is always available
  result := true;
end;



{ ****************** Lan Manager Access Functions }

function NetApiBufferAllocate;    external netapi32;
function NetApiBufferReallocate;  external netapi32;
function NetApiBufferSize;        external netapi32;

function NetUserAdd;              external netapi32;
function NetUserEnum;             external netapi32;
function NetUserGetInfo;          external netapi32;
function NetUserSetInfo;          external netapi32;
function NetUserDel;              external netapi32;
function NetUserGetGroups;        external netapi32;
function NetUserSetGroups;        external netapi32;
function NetUserGetLocalGroups;   external netapi32;
function NetUserModalsGet;        external netapi32;
function NetUserModalsSet;        external netapi32;
function NetUserChangePassword;   external netapi32;

function NetGroupEnum;            external netapi32;

function NetLocalGroupAdd;        external netapi32;
function NetLocalGroupAddMember;  external netapi32;
function NetLocalGroupEnum;       external netapi32;
function NetLocalGroupGetInfo;    external netapi32;
function NetLocalGroupSetInfo;    external netapi32;
function NetLocalGroupDel;        external netapi32;
function NetLocalGroupDelMember;  external netapi32;
function NetLocalGroupGetMembers; external netapi32;
function NetLocalGroupSetMembers; external netapi32;
function NetLocalGroupAddMembers; external netapi32;
function NetLocalGroupDelMembers; external netapi32;

procedure GetNames(g: PGroupInfo0Array; n: integer; var res: TRawUtf8DynArray);
var
  i: PtrInt;
begin
  if n > 0 then
  begin
    SetLength(res, n);
    for i := 0 to high(res) do
      Win32PWideCharToUtf8(g[i].name, res[i]);
  end;
  NetAPIBufferFree(g);
end;

function GetGroups(const server, user: RawUtf8; Local: boolean): TRawUtf8DynArray;
var
  dwEntriesRead, dwEntriesTotal: cardinal;
  v: pointer;
  s, u: PWideChar;
  res: integer;
  srv, usr: TSynTempBuffer;
begin
  result := nil;
  s := Utf8ToWin32PWideChar(server, srv);
  u := Utf8ToWin32PWideChar(user, usr);
  if Local then
    res := NetUserGetLocalGroups(s, u, 0, LG_INCLUDE_INDIRECT,
      v, MAX_PREFERRED_LENGTH, @dwEntriesRead, @dwEntriesTotal)
  else
    res := NetUserGetGroups(s, u, 0,
      v, MAX_PREFERRED_LENGTH, @dwEntriesRead, @dwEntriesTotal);
  if res = NERR_SUCCESS then
    GetNames(v, dwEntriesRead, result);
  srv.Done;
  usr.Done;
end;

function GetUsers(const server: RawUtf8;
  filter: TGetUsersFilterAccount): TRawUtf8DynArray;
var
  dwEntriesRead, dwEntriesTotal: cardinal;
  v: pointer;
  srv: TSynTempBuffer;
begin
  result := nil;
  if NetUserEnum(Utf8ToWin32PWideChar(server, srv), 0, byte(filter), v,
      MAX_PREFERRED_LENGTH, @dwEntriesRead, @dwEntriesTotal) = NERR_Success then
    // note: _USER_INFO_0 and _LOCALGROUP_INFO_0 are identical
    GetNames(v, dwEntriesRead, result);
  srv.Done;
end;

function GetGroups(const server: RawUtf8;
  sid: PRawUtf8DynArray; Local: boolean): TRawUtf8DynArray;
var
  dwEntriesRead, dwEntriesTotal: cardinal;
  v: pointer;
  s: PWideChar;
  g: PGroupInfo3;
  i: PtrInt;
  res: integer;
  srv: TSynTempBuffer;
begin
  result := nil;
  s := Utf8ToWin32PWideChar(server, srv);
  if (sid = nil) or
     Local then // NetLocalGroupEnum() does not support level 3 
  begin
    if Local then
      res := NetLocalGroupEnum(s, {level=}0, v, MAX_PREFERRED_LENGTH,
          @dwEntriesRead, @dwEntriesTotal)
    else
      res := NetGroupEnum(s, {level=}0, v, MAX_PREFERRED_LENGTH,
        @dwEntriesRead, @dwEntriesTotal);
    if res = NERR_Success then
      GetNames(v, dwEntriesRead, result);
  end
  else
  begin
    res := NetGroupEnum(s, {level=}3, v, MAX_PREFERRED_LENGTH,
              @dwEntriesRead, @dwEntriesTotal);
    if res = NERR_Success then // returns ERROR_INVALID_LEVEL if unsupported
    begin
      g := v;
      SetLength(result, dwEntriesRead);
      SetLength(sid^, dwEntriesRead);
      for i := 0 to integer(dwEntriesRead) - 1 do
      begin
        Win32PWideCharToUtf8(g^.name, result[i]);
        SidToText(g^.group_sid, sid^[i]);
        inc(g);
      end;
      NetAPIBufferFree(v);
    end;
  end;
  srv.Done;
end;

function GetGroupSid(const Server, GroupName: RawUtf8; Local: boolean): RawUtf8;
var
  dwEntriesRead, dwEntriesTotal: cardinal;
  v: pointer;
  s: PWideChar;
  g: PGroupInfo3;
  res: integer;
  name: RawUtf8;
  srv: TSynTempBuffer;
begin
  FastAssignNew(result);
  if GroupName = '' then
    exit;
  s := Utf8ToWin32PWideChar(Server, srv);
  if Local then
    res := NetLocalGroupEnum(s, {level=}3, v, MAX_PREFERRED_LENGTH,
            @dwEntriesRead, @dwEntriesTotal)
  else
    res := NetGroupEnum(s, {level=}3, v, MAX_PREFERRED_LENGTH,
            @dwEntriesRead, @dwEntriesTotal);
  if res = NERR_Success then
  begin
    g := v;
    while dwEntriesRead <> 0 do
    begin
      Win32PWideCharToUtf8(g^.name, Name);
      if PropNameEquals(Name, GroupName) then
      begin
        SidToText(g^.group_sid, result);
        break;
      end;
      inc(g);
      dec(dwEntriesRead);
    end;
    NetAPIBufferFree(v);
  end;
  srv.Done;
end;

function GetLocalGroups(const server: RawUtf8): TRawUtf8DynArray;
var
  dwEntriesRead, dwEntriesTotal: cardinal;
  v: pointer;
  srv: TSynTempBuffer;
begin
  result := nil;
  if NetLocalGroupEnum(Utf8ToWin32PWideChar(server, srv), 0, v,
      MAX_PREFERRED_LENGTH, @dwEntriesRead, @dwEntriesTotal) = NERR_Success then
    GetNames(v, dwEntriesRead, result);
  srv.Done;
end;

function GetLocalGroupMembers(const server, group: RawUtf8): TRawUtf8DynArray;
var
  dwEntriesRead, dwEntriesTotal: cardinal;
  v: pointer;
  s, g: PWideChar;
  srv, grp: TSynTempBuffer;
begin
  result := nil;
  s := Utf8ToWin32PWideChar(server, srv);
  g := Utf8ToWin32PWideChar(group, grp);
  if NetLocalGroupGetMembers(s, g, 3, v, MAX_PREFERRED_LENGTH,
      @dwEntriesRead, @dwEntriesTotal, nil) = NERR_Success then
    // note: _LOCALGROUP_MEMBERS_INFO_3 and _LOCALGROUP_INFO_0 are identical
    GetNames(v, dwEntriesRead, result);
  srv.Done;
  grp.Done;
end;


{ ****************** Windows Application Installation and Servicing (msi) }

const
  msidll = 'msi.dll'; // introduced with Windows 2000

function MsiOpenProductW;        external msidll;
function MsiGetProductPropertyW; external msidll;
function MsiSetInternalUI;       external msidll;
function MsiEnumProductsA;       external msidll;
function MsiOpenDatabaseW;       external msidll;
function MsiDatabaseOpenViewW;   external msidll;
function MsiViewExecute;         external msidll;
function MsiViewFetch;           external msidll;
function MsiViewClose;           external msidll;
function MsiRecordGetFieldCount; external msidll;
function MsiRecordGetStringW;    external msidll;
function MsiCloseHandle;         external msidll;
function MsiGetFileSignatureInformationW; external msidll;

function MsiGetString(hRecord: TMsiHandle; index: integer; var str: RawUtf8): boolean;
var
  sz, res: cardinal;
  tmp: TSynTempBuffer;
begin
  result := false;
  sz := tmp.Init shr 1; // size in WideChar
  res := MsiRecordGetStringW(hRecord, index, tmp.buf, sz);
  if res = ERROR_MORE_DATA then // unlikely > 4KB: requires temp allocation
    res := MsiRecordGetStringW(hRecord, index, tmp.Init(sz shl 1), sz);
  if res = NO_ERROR then
  begin
    Win32PWideCharToUtf8(tmp.buf, sz, str);
    result := true;
  end;
  tmp.Done;
end;

function MsiExecuteQuery(const MsiFile: TFileName;
  out Records: TRawUtf8DynArrayDynArray; const Query: SynUnicode): string;
var
  h, v, r: TMsiHandle;
  res: integer;
  nr, nf: PtrInt;
begin
  res := MsiOpenDatabaseW(pointer(SynUnicode(MsiFile)), MSIDBOPEN_READONLY, h);
  if res = NO_ERROR then
  try
    try
      WinCheck('MsiExecuteQuery: unable to open view',
        MsiDatabaseOpenViewW(h, pointer(Query), v), EMsiDll);
      try
        nr := 0;
        if MsiViewExecute(v, 0) = NO_ERROR then
          while MsiViewFetch(v, r) = NO_ERROR do
          begin
            res := MsiRecordGetFieldCount(r); // may be 0xFFFFFFFF
            if res > 0 then
            begin
              SetLength(Records, nr + 1);
              SetLength(Records[nr], res);
              for nf := 0 to res - 1 do
                MsiGetString(r, nf + 1, Records[nr][nf]);
              inc(nr);
            end;
            MsiCloseHandle(r);
          end;
      finally
        MsiCloseHandle(v); // MsiViewClose() needed only to call again OpenView
      end;
    finally
      MsiCloseHandle(h);
    end;
    result := ''; // success
  except
    on E: Exception do
      result := E.Message;
  end
  else
    result := WinLastError('MsiExecuteQuery: unable to open file', res);
end;

function MsiVerify(const MsiExeFile: TFileName; Certificate: PWinCertInfo;
  HashIgnore: boolean): string;
var
  cc: PCCERT_CONTEXT;
  res, flags: integer;
begin
  flags := 0;
  if not HashIgnore then
    flags := MSI_INVALID_HASH_IS_FATAL;
  cc := nil;
  res := MsiGetFileSignatureInformationW(
    pointer(SynUnicode(MsiExeFile)), flags, cc, nil, nil);
  if res <> NO_ERROR then
  begin
    result := WinLastError('MsiVerify:', res);
    exit;
  end;
  if Certificate <> nil then
    WinCertCtxtDecode(cc, Certificate^);
  CertFreeCertificateContext(cc);
  result := ''; // success
end;


{ **************** Low-Level Cryptography API: Next Generation (CNG) Functions }

procedure EnsureExists(Api: pointer; const Name: ShortString);
begin
  if not Assigned(Api) then
    raise ENCrypt.CreateFmt('NCrypt%s unavailable on %s', [Name, OSVersionShort]);
end;

procedure CheckNCrypt(const Name: ShortString; Status: integer);
begin
  if status <> NO_ERROR then
    // OSErrorShort() knows most NTE_* error constants returned by CNG API
    raise ENCrypt.CreateFmt('NCrypt%s failed %s', [Name, OsErrorShort(Status)]);
end;


{ TNCrypt }

function TNCrypt.FreeSafe(hObject: NCRYPT_HANDLE): integer;
begin
  EnsureExists(@FreeObject, 'FreeObject');
  result := FreeObject(hObject);
end;

function TNCrypt.GetCardinal(hObject: NCRYPT_HANDLE;
  PropertyName: PWideChar): cardinal;
var
  len: cardinal;
begin
  result := 0;
  EnsureExists(@GetProperty, 'GetProperty');
  if (hObject = nil) or
     (PropertyName = nil) then
    ENCrypt.RaiseFmt(self, 'GetCardinal: invalid parameter', []);
  len := 0;
  CheckNCrypt('GetProperty',
    GetProperty(hObject, PropertyName, @result, SizeOf(result), len, 0));
  if len <> SizeOf(result) then
    ENCrypt.RaiseFmt(self,
      'GetCardinal: unexpected property size %d', [len]);
end;

function TNCrypt.GetBuffer(hObject: NCRYPT_HANDLE;
  PropertyName: PWideChar): RawByteString;
var
  len, outlen: cardinal;
begin
  FastAssignNew(result);
  EnsureExists(@GetProperty, 'GetProperty');
  if (hObject = nil) or
     (PropertyName = nil) then
    ENCrypt.RaiseFmt(self, 'GetBuffer: invalid parameter', []);
  len := 0;
  CheckNCrypt('GetProperty Buffer Size',
    GetProperty(hObject, PropertyName, nil, 0, len, 0));
  if len = 0 then
    exit;
  pointer(result) := FastNewString(len);
  outlen := len;
  CheckNCrypt('GetProperty Buffer Value',
    GetProperty(hObject, PropertyName, pointer(result), len, outlen, 0));
  if outlen > len then
    ENCrypt.RaiseFmt(self,
      'GetBuffer: unexpected property size %d > %d', [outlen, len]);
  if outlen <> len then
    FakeLength(result, outlen);
end;

function TNCrypt.KeyBits(hKey: NCRYPT_KEY_HANDLE): cardinal;
begin
  result := GetCardinal(hKey, NCRYPT_LENGTH_PROPERTY);
end;

function TNCrypt.KeyUsage(hKey: NCRYPT_KEY_HANDLE): cardinal;
begin
  result := GetCardinal(hKey, NCRYPT_KEY_USAGE_PROPERTY);
end;

function TNCrypt.KeySign(hKey: NCRYPT_KEY_HANDLE; Hash: pointer; HashLen: cardinal;
  Algo: TNcryptHashAlgo; Mode: TNcryptSignMode; PssSaltLen: cardinal;
  Silent: boolean): RawByteString;
var
  bits, len, outlen, flags: cardinal;
  padding: pointer;
  pkcs1: TBcryptPkcs1PaddingInfo;
  pss: TBcryptPssPaddingInfo;
begin
  FastAssignNew(result);
  EnsureExists(@SignHash, 'SignHash');
  if (hKey = nil) or
     (Hash = nil) or
     (HashLen = 0) then
    ENCrypt.RaiseFmt(self, 'KeySign: invalid parameter', []);
  padding := nil;
  flags := 0;
  case Mode of
    nsmEcdsa:
       pkcs1.pszAlgId := nil; // ECDSA expects raw hash and no padding information
    nsmRsaPkcs1:
      begin
        pkcs1.pszAlgId := BCRYPT_ALGORITHM[Algo];
        padding := @pkcs1;
        flags := NCRYPT_PAD_PKCS1_FLAG;
      end;
    nsmRsaPss:
      begin
        if PssSaltLen = 0 then
          PssSaltLen := HashLen;
        pss.pszAlgId := BCRYPT_ALGORITHM[Algo];
        pss.cbSalt := PssSaltLen;
        padding := @pss;
        flags := NCRYPT_PAD_PSS_FLAG;
      end;
  else // paranoid
    ENCrypt.RaiseFmt(self, 'KeySign: invalid signature mode %d', [ord(Mode)]);
  end;
  if Silent then
    flags := flags or NCRYPT_SILENT_FLAG;
  // don't issue the conventional NCryptSignHash(nil output) size query
  // - for a hardware KSP we want a single actual signing operation
  bits := KeyBits(hKey);
  case Mode of
    nsmEcdsa:
      // NCrypt ECDSA signature is fixed-width r || s concatenation
      len := ((bits + 7) shr 3) shl 1;
  else
    // RSA signature size is the modulus size
    len := (bits + 7) shr 3;
  end;
  if len = 0 then
    ENCrypt.RaiseFmt(self, 'KeySign: invalid key size', []);
  pointer(result) := FastNewString(len);
  outlen := len;
  CheckNCrypt('SignHash',
    SignHash(hKey, padding, Hash, HashLen, pointer(result), len, outlen, flags));
  if outlen > len then
    ENCrypt.RaiseFmt(self,
      'KeySign: unexpected signature size %d > %d', [outlen, len]);
  if outlen <> len then
    FakeLength(result, outlen);
end;

function TNCrypt.KeyDecryptPkcs1(hKey: NCRYPT_KEY_HANDLE;
  Input: pointer; InputLen: cardinal; Silent: boolean): RawByteString;
var
  len, outlen, flags: cardinal;
  status: integer;
begin
  FastAssignNew(result);
  EnsureExists(@Decrypt, 'Decrypt');
  if (hKey = nil) or
     (Input = nil) or
     (InputLen = 0) then
    ENCrypt.RaiseFmt(self, 'KeyDecryptPkcs1: invalid parameter', []);
  // RSA plaintext can never be bigger than its encrypted modulus-sized block
  len := InputLen;
  pointer(result) := FastNewString(len);
  outlen := len;
  flags := NCRYPT_PAD_PKCS1_FLAG;
  if Silent then
    flags := flags or NCRYPT_SILENT_FLAG;
  // don't issue the conventional nil-output size query: for a hardware KSP
  // we want a single actual private-key operation
  status := Decrypt(hKey, Input, InputLen, nil, pointer(result), len, outlen, flags);
  if status <> NO_ERROR then
  begin
    FillZero(result); // paranoid cleaning of any partial result
    CheckNCrypt('Decrypt', status); // raises ENCrypt
  end;
  if outlen > len then
  begin
    FillZero(result);
    ENCrypt.RaiseFmt(self,
      'KeyDecryptPkcs1: unexpected plaintext size %d > %d', [outlen, len]);
  end;
  if outlen = 0 then
    FillZero(result)
  else if outlen <> len then
    FakeLength(result, outlen);
end;

function TNCrypt.Unprotect(Buf: pointer; Len, Flags: cardinal): RawByteString;
var
  desc: NCRYPT_DESCRIPTOR_HANDLE;
  plain: pointer;
  plainlen: cardinal;
begin
  FastAssignNew(result);
  EnsureExists(@UnprotectSecret, 'UnprotectSecret');
  desc := nil;
  plain := nil;
  plainlen := 0;
  CheckNCrypt('UnprotectSecret',
    UnprotectSecret(@desc, Flags, Buf, Len, nil, 0, plain, plainlen));
  if plain <> nil then
  begin
    if plainlen <> 0 then
    begin
      FastSetRawByteString(result, plain, plainlen);
      FillCharFast(plain^, plainlen, 0); // anti-forensic
    end;
    LocalFree(plain);
  end;
  if (desc <> nil) and
     Assigned(CloseProtectionDescriptor) then
    CloseProtectionDescriptor(desc);
end;

function TNCrypt.LapsDecrypt(const bin: RawByteString): RawUtf8;
var
  b: PAnsiChar;
  len, expected, reserved: cardinal;
  utf16: RawByteString;
begin
  result := '';
  len := length(bin);
  if len < 16 then
    ENCrypt.RaiseFmt(self, 'LapsDecrypt: invalid LAPS blob (len=%d)', [len]);
  b := pointer(bin);
  expected := len - 16;
  len := PCardinal(b + 8)^;
  if len <> expected then
    ENCrypt.RaiseFmt(self, 'LapsDecrypt: header=%d actual=%d', [len, expected]);
  reserved := PCardinal(b + 12)^;
  if reserved <> 0 then
    ENCrypt.RaiseFmt(self, 'LapsDecrypt: Reserved=0x%.8x', [reserved]);
  utf16 := NCrypt.Unprotect(b + 16, len, NCRYPT_SILENT_FLAG);
  Win32PWideCharToUtf8(pointer(utf16), length(utf16) shr 1, result); // UTF-16
  FillZero(utf16);
end;

var
  _NCryptSafe: TLightLock;

function NCrypt: TNCrypt;
begin
  result := _NCrypt;
  if result = nil then
    result := InitializeNCrypt; // delayed thread-safe loading
end;

const
  NCRYPT_NAMES: array[0 .. 13] of PAnsiChar = (
    'OpenStorageProvider',
    'OpenKey',
    'CreatePersistedKey',
    'GetProperty',
    'SetProperty',
    'FinalizeKey',
    'DeleteKey',
    'FreeObject',
    'SignHash',
    'Decrypt',
    '?ProtectSecret', // Win8+ APIs
    '?UnprotectSecret',
    '?CloseProtectionDescriptor',
    nil);

function InitializeNCrypt: TNCrypt;
begin
  _NCryptSafe.Lock;
  result := _NCrypt;
  if result = nil then
  begin
    result := TNCrypt.Create;
    if (OSVersion >= wVista) and            // not available on XP
       not (wsWeakCng in WindowsSpecs) then // Wine only implements stubs
       result.TryLoadResolve(['ncrypt.dll'], 'NCrypt', @NCRYPT_NAMES,
         @@result.OpenStorageProvider, ESynSspi);
    _NCrypt := result; // should be set last
  end;
  _NCryptSafe.UnLock;
end;


{ TWinBCrypt }

destructor TWinBCrypt.Destroy;
var
  kem: boolean;
begin
  for kem := false to true do
    if fMl[kem] <> nil then
      CloseAlgorithmProvider(fMl[kem], 0);
  inherited Destroy;
end;

function TWinBCrypt.MlAvailable(Kem: boolean): boolean;
begin
  result := fMl[Kem] <> nil;
end;

function TWinBCrypt.MlGenerate(Algo: TBcryptMlAlgo): BCRYPT_KEY_HANDLE;
var
  alg: BCRYPT_ALG_HANDLE;
  ps: PWideChar;
begin
  result := nil;
  alg := fMl[Algo >= bmaMlKem512];
  if alg = nil then
    exit;
  ps := BCRYPT_ML_PARAMETERSET[Algo];
  if GenerateKeyPair(alg, result, 0, 0) = 0 then
    if (SetProperty(result, 'ParameterSetName',
          ps, (StrLenW(ps) + 1) * 2, 0) = 0) and // UTF-16 with its ending #0
       (FinalizeKeyPair(result, 0) = 0) then
      exit
    else
      DestroyKey(result);
  result := nil;
end;

function TWinBCrypt.MlImport(Algo: TBcryptMlAlgo; Blob: TBcryptMlBlob;
  Key: pointer; KeyLen: PtrInt): BCRYPT_KEY_HANDLE;
var
  kem: boolean;
  ps: PWideChar;
  pslen: PtrInt;
  h: PBcryptMlKeyBlob;
  tmp: TSynTempBuffer;
begin
  result := nil;
  kem := Algo >= bmaMlKem512;
  if (fMl[kem] = nil) or
     (Key = nil) or
     (KeyLen <= 0) then
    exit;
  ps := BCRYPT_ML_PARAMETERSET[Algo];
  pslen := (StrLenW(ps) + 1) * 2;
  h := tmp.Init(SizeOf(h^) + pslen + KeyLen); // header + parameter set + key
  h^.dwMagic := BCRYPT_ML_MAGIC[kem, Blob];
  h^.cbParameterSet := pslen;
  h^.cbKey := KeyLen;
  inc(h);
  MoveFast(ps^, h^, pslen);
  MoveFast(Key^, PByteArray(h)[pslen], KeyLen);
  if ImportKeyPair(fMl[kem], nil, BCRYPT_ML_BLOB[kem, Blob],
       result, tmp.buf, tmp.len, 0) <> 0 then
    result := nil; // e.g. KeyLen does not match this parameter set
  if Blob <> bmbPublic then
    FillCharFast(tmp.buf^, tmp.len, 0); // anti-forensic
  tmp.Done;
end;

function TWinBCrypt.MlExport(hKey: BCRYPT_KEY_HANDLE; Algo: TBcryptMlAlgo;
  Blob: TBcryptMlBlob): RawByteString;
var
  typ: PWideChar;
  len: cardinal;
  h: PBcryptMlKeyBlob;
  tmp: TSynTempBuffer;
begin
  FastAssignNew(result);
  typ := BCRYPT_ML_BLOB[Algo >= bmaMlKem512, Blob];
  len := 0;
  if (hKey = nil) or
     (ExportKey(hKey, nil, typ, nil, 0, len, 0) <> 0) or
     (len <= SizeOf(h^)) then
    exit;
  h := tmp.Init(len);
  if (ExportKey(hKey, nil, typ, h, len, len, 0) = 0) and
     (len = SizeOf(h^) + h^.cbParameterSet + h^.cbKey) then
    FastSetRawByteString(result,
      @PByteArray(h)[SizeOf(h^) + h^.cbParameterSet], h^.cbKey);
  if Blob <> bmbPublic then
    FillCharFast(tmp.buf^, tmp.len, 0); // anti-forensic
  tmp.Done;
end;

function TWinBCrypt.MlSign(hKey: BCRYPT_KEY_HANDLE; Algo: TBcryptMlAlgo;
  Msg: pointer; MsgLen: PtrInt): RawByteString;
var
  len, outlen: cardinal;
begin
  FastAssignNew(result);
  if hKey = nil then
    exit;
  // no size query: FIPS 204 signatures have a fixed size
  len := BCRYPT_ML_SIZE[Algo];
  pointer(result) := FastNewString(len);
  outlen := 0;
  // no padding info is pure ML-DSA with an empty context, as X.509 or JWT
  if (SignHash(hKey, nil, Msg, MsgLen, pointer(result), len, outlen, 0) <> 0) or
     (outlen <> len) then
    FastAssignNew(result);
end;

function TWinBCrypt.MlEncapsulate(hKey: BCRYPT_KEY_HANDLE; Algo: TBcryptMlAlgo;
  out Cipher, Secret: RawByteString): boolean;
var
  clen, slen: cardinal;
begin
  result := false;
  if (hKey = nil) or
     not Assigned(Encapsulate) then
    exit;
  // no size query: FIPS 203 encapsulations and secrets have a fixed size
  clen := BCRYPT_ML_SIZE[Algo];
  slen := BCRYPT_MLKEM_SECRET;
  pointer(Cipher) := FastNewString(clen);
  pointer(Secret) := FastNewString(slen);
  result := (Encapsulate(hKey, pointer(Secret), slen, slen,
               pointer(Cipher), clen, clen, 0) = 0) and
            (clen = BCRYPT_ML_SIZE[Algo]) and
            (slen = BCRYPT_MLKEM_SECRET);
  if result then
    exit;
  FillZero(Secret);
  FastAssignNew(Cipher);
end;

function TWinBCrypt.MlDecapsulate(hKey: BCRYPT_KEY_HANDLE; Cipher: pointer;
  CipherLen: PtrInt; out Secret: RawByteString): boolean;
var
  slen: cardinal;
begin
  result := false;
  if (hKey = nil) or
     not Assigned(Decapsulate) then
    exit;
  slen := BCRYPT_MLKEM_SECRET;
  pointer(Secret) := FastNewString(slen);
  result := (Decapsulate(hKey, Cipher, CipherLen,
               pointer(Secret), slen, slen, 0) = 0) and
            (slen = BCRYPT_MLKEM_SECRET);
  if result then
    exit;
  FillZero(Secret);
end;

var
  _WinBCryptSafe: TLightLock;

function WinBCrypt: TWinBCrypt;
begin
  result := _WinBCrypt;
  if result = nil then
    result := InitializeWinBCrypt; // delayed thread-safe loading
end;

const
  BCRYPT_NAMES: array[0 .. 12] of PAnsiChar = (
    'OpenAlgorithmProvider',
    'CloseAlgorithmProvider',
    'GenerateKeyPair',
    'SetProperty',
    'FinalizeKeyPair',
    'ImportKeyPair',
    'ExportKey',
    'DestroyKey',
    'SignHash',
    'VerifySignature',
    '?Encapsulate', // Windows 11 24H2+ APIs
    '?Decapsulate',
    nil);

function InitializeWinBCrypt: TWinBCrypt;
var
  kem: boolean;
begin
  _WinBCryptSafe.Lock;
  result := _WinBCrypt;
  if result = nil then
  begin
    result := TWinBCrypt.Create;
    if not (wsWeakCng in WindowsSpecs) and // Wine only implements stubs
       result.TryLoadResolve(['bcrypt.dll'], 'BCrypt', @BCRYPT_NAMES,
         @@result.OpenAlgorithmProvider) then
      // asking for an algorithm is the only way to know if it is supported
      for kem := false to Assigned(result.Encapsulate) and // ML-KEM own API
                          Assigned(result.Decapsulate) do
        if result.OpenAlgorithmProvider(result.fMl[kem],
             BCRYPT_ML_ALGORITHM[kem], nil, 0) <> 0 then
          result.fMl[kem] := nil;
    _WinBCrypt := result; // should be set last
  end;
  _WinBCryptSafe.UnLock;
end;


{ TWinCertCngKey }

function TWinCertCngKey.Init(Ctxt: PCCERT_CONTEXT;
  Options: TWinCertCngKeyOptions): cardinal;
var
  h: HCRYPTPROV;
  keyspec, flags: cardinal;
  callerfree: BOOL;
begin
  Handle := nil;
  fCallerFree := false;
  result := ERROR_INVALID_PARAMETER;
  if Ctxt = nil then
    exit;
  flags := CRYPT_ACQUIRE_ONLY_NCRYPT_KEY_FLAG; // this is a CNG-only wrapper
  if wckCache in Options then
    flags := flags or CRYPT_ACQUIRE_CACHE_FLAG
  else if wckCompareKey in Options then
    flags := flags or CRYPT_ACQUIRE_COMPARE_KEY_FLAG;
  if wckSilent in Options then
    flags := flags or CRYPT_ACQUIRE_SILENT_FLAG;
  h := nil;
  keyspec := 0;
  callerfree := false;
  if not CryptAcquireCertificatePrivateKey(
      Ctxt, flags, nil, h, keyspec, callerfree) then
  begin
    result := GetLastError;
    exit;
  end;
  if keyspec <> CERT_NCRYPT_KEY_SPEC then
  begin
    // paranoid (impossible with CRYPT_ACQUIRE_ONLY_NCRYPT_KEY_FLAG)
    if (h <> nil) and
       callerfree and
       CryptoApi.Available then
      CryptoApi.ReleaseContext(h, 0);
    result := ERROR_INVALID_DATA;
    exit;
  end;
  result := ERROR_INVALID_HANDLE;
  if h = nil then
    exit;
  Handle := NCRYPT_KEY_HANDLE(h);
  fCallerFree := callerfree;
  result := NO_ERROR;
end;

procedure TWinCertCngKey.Done;
begin
  if fCallerFree and
     (Handle <> nil) then
    NCrypt.FreeSafe(Handle);
  Handle := nil;
  fCallerFree := false;
end;



initialization
  WinCertInfoToText := @_WinCertInfoToText;

finalization
  _NCrypt.Free;
  _WinBCrypt.Free;

{$endif OSPOSIX}

end.

