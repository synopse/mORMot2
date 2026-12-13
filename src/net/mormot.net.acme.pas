/// Network ACME / Let's Encrypt - ZeroSSL Support
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.net.acme;

{
  *****************************************************************************

   Automatic Certificate Management Environment (ACME v2) Client
    - JWS HTTP-client implementation
    - ACME client implementation
    - Let's Encrypt - ZeroSSL TLS / HTTPS Encryption Certificates Support
    - HTTP-01 Let's Encrypt Challenges HTTP Server on port 80
    - HTTP/HTTPS Fully Featured Multi-Host Web Server

  *****************************************************************************

}

interface

{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.data,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.datetime,
  mormot.core.variants,
  mormot.core.rtti,
  mormot.core.json,
  mormot.core.log,
  mormot.core.threads,
  mormot.core.search,
  mormot.crypt.core,
  mormot.crypt.jwt,
  mormot.crypt.secure,
  mormot.crypt.factory,
  mormot.crypt.x509, // register the native X.509 factory (OpenSSL is optional)
  mormot.net.sock,
  mormot.net.http,
  mormot.net.client, // for TJwsHttpClient
  mormot.net.server, // for the standalone HTTP-01 challenge server
  mormot.net.async,
  mormot.net.proxy;


{ **************** JWS HTTP-client implementation }

type
  /// exception associated with TJwsHttpClient
  EJwsHttp = class(ESynException);

  /// JSON Web Signature (JWS) HTTP-client
  // - send content secured with digital signature
  TJwsHttpClient = class(TSimpleHttpClient)
  protected
    fCert: ICryptCert;
    fNonce: RawUtf8;
    fKid: RawUtf8;
    fJwkThumbprint: RawUtf8;
    fLog: TSynLogClass;
    function GetNonceAndBody: RawJson;
  public
    /// initialize this JWS-oriented HTTP client
    constructor Create(aLog: TSynLogClass; const aCert: ICryptCert);
    /// perform a HEAD request, not signed/authenticated
    function Head(const aUrl: RawUtf8): RawJson;
    /// perform a GET request, not signed/authenticated
    function Get(const aUrl: RawUtf8): RawJson;
    /// perform a POST request, with a signed JWS body as plain JSON
    function Post(const aUrl: RawUtf8; const aJson: RawJson): RawJson; overload;
    /// perform a POST request, with a signed JWS body as key/value pairs
    function Post(const aUrl: RawUtf8; const aNameValues: array of const): RawJson; overload;
    /// JWK Thumbprint as SHA-256
    property JwkThumbprint: RawUtf8
      read fJwkThumbprint;
  end;


{ **************** ACME client implementation }

type
  /// exception associated with TAcmeClient
  EAcmeClient = class(ESynException);

  /// the status of a given ACME challenge
  TAcmeStatus = (
    asInvalid,
    asPending,
    asValid
  );

  /// the details of one ACME HTTP-01 challenge
  TAcmeChallenge = record
    /// the current status of this challenge
    Status: TAcmeStatus;
    /// the "identifier.type" field, typically 'dns'
    SubjectType: RawUtf8;
    /// the "identifier.value" field, typically 'synopse.info'
    SubjectValue: RawUtf8;
    /// the "url" field of the challenge
    // - used to trigger and check the challenge state
    // - e.g. 'https://<LETSENCRYPT>/acme/chall/prV_B7yEyA4' in RFC 8555
    Url: RawUtf8;
    /// the "token" field of the challenge
    // - e.g. 'DGyRejmCefe7v4NfDGDKfA' in RFC 8555
    Token: RawUtf8;
    /// the key authorization, i.e. the challenge content to be returned
    // - i.e. the concatenation of the Token, '.', and the JWK base-64 hash
    // - from URI as http://<Domain>/.well-known/acme-challenge/<Token>
    Key: RawUtf8;
  end;

  /// the details of all ACME challenges
  TAcmeChallengeDynArray = array of TAcmeChallenge;

  /// callback to actually implement one HTTP-01 ACME challenge
  // - is called once before the challenge process with non void Key
  // - is called once after the challenge process with Key = '', so that
  // you can remove the challenge content (e.g. files) from your web server
  // - should publish the Key content into the expected HTTP server URI,
  // i.e. http://<Domain>/.well-known/acme-challenge/<Token>
  TOnAcmeChallenge = procedure(Sender: TObject;
    const Domain, Key, Token: RawUtf8) of object;

  /// ACME client processing class
  // - implements the ACME V2 client (specified in RFC8555) to download
  // free domain validated certificates, mainly from Let's Encrypt or ZeroSSL
  // - see https://letsencrypt.org/how-it-works for a high-level description
  TAcmeClient = class(TObjectOSLightLock)
  protected
    fDirectoryUrl: RawUtf8;
    fContact: RawUtf8;
    fSubjects: RawUtf8;
    fSubject: TRawUtf8DynArray;
    fEabAlgo: TSignAlgo;
    fEabKid: RawUtf8;
    fEabMacKey: RawUtf8;
    fHttpClient: TJwsHttpClient;
    fChallenges: TAcmeChallengeDynArray;
    fOnChallenges: TOnAcmeChallenge;
    fChallengeWwwFolder: TFileName;
    fLog: TSynLogClass;
    // URI filled by ReadDirectory
    fNewNonce: RawUtf8;
    fNewAccount: RawUtf8;
    fNewOrder: RawUtf8;
    // URI filled by CreateOrder
    fOrder: RawUtf8;
    fFinalize: RawUtf8;
    procedure ReadDirectory;
    procedure ComputeEab(out result: RawUtf8);
    procedure CreateAccount;
    function CreateOrder: TAcmeStatus;
    function RequestAuth(const aJson: RawJson): integer;
    procedure OnChallengeWwwFolder(Sender: TObject;
      const Domain, Key, Token: RawUtf8);
  public
    /// create an ACME client instance
    // - aDirectoryUrl is the main URL of a directory object, typically
    // ACME_LETSENCRYPT_URL / ACME_ZEROSSL_URL (for production) or
    // ACME_LETSENCRYPT_DEBUG_URL / ACME_ZEROSSL_DEBUG_URL (for testing)
    // - aCert is a local private certificate used to identify the client
    // account for the JWK requests - so is not involved in the TLS chain
    constructor Create(aLog: TSynLogClass; const aCert: ICryptCert;
      const aDirectoryUrl, aContact, aSubjects: RawUtf8); reintroduce;
    /// finalize the instance
    destructor Destroy; override;
    /// check if a Server Name text is part of associated Subjects
    function MatchAny(const aServerName: RawUtf8): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// search for a given Challenge token, and return the associated key
    function GetChallenge(aUri: PUtf8Char; aUriLen: PtrInt;
      var Content: RawUtf8): boolean;
    /// register account and applying for Certificate Issuance
    // - caller should have set the OnChallenges, Contact and Subjects
    // properties with the expected event or values
    procedure StartDomainRegistration;
    /// check if challenge for a domain is completed
    function CheckChallengesStatus: TAcmeStatus;
    /// finalize the order by submitting a Certificate Signing Request (CSR)
    // - RegisterAndWait will eventually wait and call CompleteDomainRegistration()
    // to actually download the signed certificate
    // - aPrivateKey contains the PEM private key generated locally,
    // optionally encrypted via aPrivateKeyPassword, corresponding to the CSR
    function FinalizeDomainRegistration(out aPrivateKey: RawUtf8;
      const aPrivateKeyPassword: SpiUtf8): TAcmeStatus;
    /// download the signed certificate
    // - aCert contain the final PEM certificate as signed by the ACME server
    function CompleteDomainRegistration(out aCert: RawUtf8): TAcmeStatus;
    /// call OnChallenges to clear temp files, if needed
    procedure ClearDomainRegistration;
    /// will run StartDomainRegistration and wait until it is completed
    // - low-level wrapper using any TOnAcmeChallenge callback
    // - won't execute function CompleteDomainRegistration() if OutSignedCert
    // or OutPrivateKey are not set
    function RegisterAndWait(const OnChallenge: TOnAcmeChallenge;
      const OutSignedCert, OutPrivateKey: TFileName;
      const aPrivateKeyPassword: SpiUtf8; WaitForSec: cardinal;
      Terminated: PBoolean): TAcmeStatus;
    /// will run StartDomainRegistration and wait until it is completed
    // - ChallengeWwwFolder is a local folder where to store the temporary
    // challenges, to be served by an external web server, e.g. nginx - the
    // method will append ACME_CHALLENGE_PATH to the supplied local folder name
    function RegisterAndWaitFolder(
      const ChallengeWwwFolder, OutSignedCert, OutPrivateKey: TFileName;
      const aPrivateKeyPassword: SpiUtf8; WaitForSec: integer): TAcmeStatus;
    /// associated contact as mailto: link, e.g. 'mailto:admin@synopse.info'
    property Contact: RawUtf8
      read fContact write fContact;
    /// associated subjects as CSV, typically domain names to authenticate
    // - e.g. 'synopse.info,www.synopse.info'
    // - match Subject[] array field
    property Subjects: RawUtf8
      read fSubjects write fSubjects;
    /// associated subjects as array, typically domain names to authenticate
    // - e.g. ['synopse.info', 'www.synopse.info']
    // - match Subjects CSV field
    property Subject: TRawUtf8DynArray
      read fSubject write fSubject;
    /// EAB MAC algoritm
    // - "External Account Binding" can be used to associate an ACME account
    // with an existing account in non-ACME system
    // - typically saSha256
    property EabAlgo: TSignAlgo
      read fEabAlgo write fEabAlgo;
    /// EAB key identifier
    // - provided by external system
    property EabKid: RawUtf8
      read fEabKid write fEabKid;
    /// EAB MAC key
    // - provided by external system
    property EabMacKey: RawUtf8
      read fEabMacKey write fEabMacKey;
    /// low-level direct access to the associated challenges
    // - may be used instead of OnChallenges callback
    property Challenges: TAcmeChallengeDynArray
      read fChallenges;
    /// callback to let the top-level application publish the challenges
    property OnChallenges: TOnAcmeChallenge
      read fOnChallenges write fOnChallenges;
  end;

  TAcmeClientObjArray = array of TAcmeClient;



function ToText(status: TAcmeStatus): PShortString; overload;


{ ********** Let's Encrypt - ZeroSSL TLS / HTTPS Encryption Certificates Support }

const
  ACME_LETSENCRYPT_URL =
    'https://acme-v02.api.letsencrypt.org/directory';
  ACME_LETSENCRYPT_DEBUG_URL =
    'https://acme-staging-v02.api.letsencrypt.org/directory';

  ACME_ZEROSSL_URL =
    'https://acme.zerossl.com/v2/DV90';
  ACME_ZEROSSL_DEBUG_URL =
    'https://acme.zerossl.com/v2/DV90/staging';

  ACME_CHALLENGE_PATH =
    '/.well-known/acme-challenge/';
  ACME_CHALLENGE_PATH_LEN = length(ACME_CHALLENGE_PATH);

type
  EAcmeLetsEncrypt = class(ESynException);

  TAcmeLetsEncrypt = class;

  /// used to generate or renew one Let's Encrypt - ZeroSSL domain certificate
  TAcmeLetsEncryptClient = class(TAcmeClient)
  protected
    fDomainJson, fReferenceCert, fSignedCert, fPrivKey: TFileName;
    fOwner: TAcmeLetsEncrypt;
    fCredential: TNetTlsCredential; // owns the current TLS generation
    fRedirectHttps: RawUtf8;
    fRenewing: boolean;
    fServerContextTix32: cardinal;
    fSignedCertTime, fPrivKeyTime: TUnixTime;
    // called under Safe by the standalone server's SNI selector
    procedure GetServerCredential(out Credential: TNetTlsCredential);
    procedure NewServerCredential(const CertFile, KeyFile: TFileName;
      out Credential: TNetTlsCredential);
    procedure ReplaceCredential(const Credential: TNetTlsCredential);
    // validate staged files with the actual TLS provider before replacing them
    procedure InstallCertificate(const TempCert, TempKey: TFileName);
  public
    /// initialize certificate management with Let's Encrypt of one domain
    // - aDomainFile is the ##.json of this domain to be read from disk
    // with its associated ##.acme.pem, ##.crt.me, and ##.key.pem files
    // - typically aDomainFile is
    // $ {"contact":"mailto:admin@synopse.info","subjects":["synopse.info","www.synopse.info"]}
    // optionally with a "eab" member e.g. for ZeroSSL:
    // $ { .. , "eab":{"algo":"Sha256","kid":"xxx","mac_key":"zzzzz'}}
    constructor Create(aOwner: TAcmeLetsEncrypt; const aDomainFile: TFileName); reintroduce;
    /// path of the deployed certificate chain
    property CertificateFile: TFileName
      read fSignedCert;
    /// path of the deployed private key
    property PrivateKeyFile: TFileName
      read fPrivKey;
  end;
  TAcmeLetsEncryptClientObjArray = array of TAcmeLetsEncryptClient;

  /// legacy external publication callback after the validated files are installed
  // - called during renewal, outside of the client's lock
  // - must not publish a new credential then raise an exception
  TOnAcmeCertificateRenewed = procedure(Client: TAcmeLetsEncryptClient) of object;

  /// prepare the external server's complete credential from the staged PEM pair
  TOnAcmePrepareCredential = procedure(Client: TAcmeLetsEncryptClient;
    const CertFile, KeyFile: TFileName; out Credential: TNetTlsCredential) of object;

  /// publish the already prepared generation after both files are installed
  // - must perform any fallible validation before swapping the generation
  TOnAcmePublishCredential = procedure(Client: TAcmeLetsEncryptClient;
    const Credential: TNetTlsCredential) of object;

  /// handle one or several Let's Encrypt - ZeroSSL domains certificates
  // - with automated generation and renewal
  // - information is located in a single aKeyStoreFolder directory, as
  // associated ##.json, ##.acme.pem, ##.crt.me, and ##.key.pem files
  TAcmeLetsEncrypt = class(TObjectRWLightLock)
  protected
    fClient: TAcmeLetsEncryptClientObjArray;
    fKeyStoreFolder: TFileName;
    fPrivateKeyPassword: SpiUtf8;
    fDirectoryUrl, fAlgo: RawUtf8;
    fLog: TSynLogClass;
    fRenewBeforeEndDays: integer;
    fRenewWaitForSeconds: integer;
    fClientsRenewing: boolean;
    fRenewThread: TLoggedWorkThread;
    fRenewThreadSafe: TLightLock;
    fShutdown: boolean;
    fOnChallenge: TOnAcmeChallenge;
    fOnCertificateRenewed: TOnAcmeCertificateRenewed;
    fOnPrepareCredential: TOnAcmePrepareCredential;
    fOnPublishCredential: TOnAcmePublishCredential;
    fTlsPolicy: TNetTlsContext; // common standalone listener policy
    function GetClient(const ServerName: RawUtf8): TAcmeLetsEncryptClient;
    function GetClientLocked(const ServerName: RawUtf8): TAcmeLetsEncryptClient;
    procedure WaitUntilNotRenewing(const Context: ShortString);
    procedure SetCallbackForLoadFromKeyStoreFolder(Enabled: boolean); virtual; abstract;
  public
    /// initialize certificates management with Let's Encrypt - ZeroSSL
    // - if aDirectoryUrl is not '', will use the "staging" environment - you
    // should specify ACME_LETSENCRYPT_URL / ACME_ZEROSSL_URL on production
    // - if aAlgo is '', will use 'x509-es256' as default
    // - a global aPrivateKeyPassword could be set to protect ##.key.pem files
    constructor Create(aLog: TSynLogClass; const aKeyStoreFolder: TFileName;
      const aDirectoryUrl, aAlgo: RawUtf8;
      const aPrivateKeyPassword: SpiUtf8); reintroduce;
    /// finalize the certificates management
    destructor Destroy; override;
    /// read the certificates from the local storage folder
    procedure LoadFromKeyStoreFolder;
    /// validate the stored certificates in a background TLoggedWorkThread
    procedure CheckCertificatesBackground;
    /// run by CheckCertificatesBackground to validate the stored certificates
    // - load each one, check their expiration date against RenewBeforeEndDays,
    // and generate or renew them in order
    // - follow RenewWaitForSeconds timeout for each certificate
    // - this blocking process could take some time (several seconds per domain)
    procedure CheckCertificates(Sender: TObject);
    /// provider-independent SNI selection of a prepared certificate generation
    // - unknown or absent SNI is rejected, as for the proxy's virtual hosts
    function OnSelectCredential(const Name: RawUtf8; Context: PNetTlsContext;
      var Tls: INetTls): integer;
    /// compute the challenge to be returned by the HTTP server on port 80
    // - ACME typical uri is '/.well-known/acme-challenge/<TOKEN>'
    function HttpServerChallenge(const domain, uri: RawUtf8;
      var content: RawUtf8): boolean;
    /// raw access to the internal Client list
    property Client: TAcmeLetsEncryptClientObjArray
      read fClient;
    /// a callback which may be needed during CheckCertificates() process
    // - not needed if an internal HTTP server is processed
    property OnChallenge: TOnAcmeChallenge
      read fOnChallenge write fOnChallenge;
  published
    /// the algorithm used for the certificates
    property KeyAlgo: RawUtf8
      read fAlgo;
    /// where the certificates and related information are persisted
    property KeyStoreFolder: TFileName
      read fKeyStoreFolder;
    /// the URI root folder used for ACME authentication
    // - typically ACME_LETSENCRYPT_URL / ACME_ZEROSSL_URL (for production) or
    // ACME_LETSENCRYPT_DEBUG_URL / ACME_ZEROSSL_DEBUG_URL (for testing)
    property DirectoryUrl: RawUtf8
      read fDirectoryUrl;
    /// how many days before expiration CheckCertificates() should renew a
    // certificate
    // - default is 30 days, as stated by https://letsencrypt.org/docs/faq
    // - set to <= 0 to disable the whole CheckCertificates() process
    property RenewBeforeEndDays: integer
      read fRenewBeforeEndDays write fRenewBeforeEndDays;
    /// how many seconds CheckCertificates() should wait for getting a certificate
    // - default is 30 seconds, which seems fair enough
    property RenewWaitForSeconds: integer
      read fRenewWaitForSeconds write fRenewWaitForSeconds;
  end;


{ *********** HTTP-01 Let's Encrypt - ZeroSSL Challenges HTTP Server on port 80 }

type
  /// handle one or several Let's Encrypt - ZeroSSL domains certificates with an
  // associated HTTP server running on port 80
  // - will support HTTP-01 challenge answers when renewing is active
  // - will redirect any plain HTTP port 80 request to HTTPS port 443
  // - at startup, then twice a day, will try to renew the certificates in the
  // background, following RenewBeforeEndDays property policy
  // - is typically associated to a main THttpAsyncServer for the HTTPS requests
  TAcmeLetsEncryptServer = class(TAcmeLetsEncrypt)
  protected
    fHttpServer: THttpServer; // a single threaded HTTP server is enough
    fHttpsServer: THttpServerGeneric;
    fNextCheckTix: Int64;
    fRedirectHttpsCount: integer; // how many active custom Redirect()
    fSelectorInstalled: boolean;
    // install the provider-neutral selector before the listener's TLS AfterBind
    procedure SetCallbackForLoadFromKeyStoreFolder(Enabled: boolean); override;
    // main entry point for all HTTP requests on port 80
    function OnHeaderParsed(Request: THttpServerSocket): THttpServerSocketGetRequestResult;
    procedure Http01Response(var Http: THttpRequestContext);
    // will check twice a day if any certificate is to be renewed
    procedure OnAcceptIdle(Sender: TObject; Tix64: Int64);
  public
    /// initialize certificates management and HTTP server with Let's Encrypt
    // - if aDirectoryUrl is not '', will use the ACME_LETSENCRYPT_DEBUG_URL
    // "staging" environment - you should specify ACME_LETSENCRYPT_URL /
    // ACME_ZEROSSL_URL on production
    // - if aAlgo is '', will use 'x509-es256' as default
    // - a global aPrivateKeyPassword could be set to protect ##.key.pem files
    // - you can specify the associated main HTTPS server into aHttpsServer so
    // that our plain HTTP server will follow its configuration (e.g. logging)
    // - set the socket TLS policy, then LoadFromKeyStoreFolder before TLS binding
    // or exposing the listener; ACME must outlive that HTTPS listener
    // - by default, the port 80 HTTP server will consume a single thread, but
    // you can set e.g. aHttpServerThreadCount = 2 on a production server
    // - aPort can be set to something else than 80, e.g. behind a reverse proxy
    // - will raise an exception if port 80 is not available for binding
    // (e.g. if the user is not root on Linux/POSIX)
    constructor Create(aLog: TSynLogClass; const aKeyStoreFolder: TFileName;
      const aDirectoryUrl, aAlgo: RawUtf8; const aPrivateKeyPassword: SpiUtf8;
      aHttpsServer: THttpServerGeneric = nil;
      aHttpServerThreadCount: integer = -1; const aPort: RawUtf8 = ''); reintroduce;
    /// serve HTTP-01 and HTTPS redirects on an existing async server's extra port
    // - for ACME-owned SNI, set the socket TLS policy then LoadFromKeyStoreFolder
    // before AfterBind or the first connection; no legacy default certificate fallback
    // - an empty aPort means port 80 on the same interface as HTTPS
    // - the HTTPS server owns the returned instance and frees it at shutdown
    // - HttpServer is nil; HttpsServer refers to the supplied server
    // - supply aOnPrepare and aOnPublish together to manage external credentials
    // (e.g. a proxy), or the legacy aOnRenewed alone; ACME leaves SNI untouched
    constructor CreateAsync(aHttpsServer: THttpAsyncServer;
      const aKeyStoreFolder: TFileName; const aPort: RawUtf8 = '';
      const aDirectoryUrl: RawUtf8 = ''; const aAlgo: RawUtf8 = '';
      const aPrivateKeyPassword: SpiUtf8 = '';
      const aOnRenewed: TOnAcmeCertificateRenewed = nil;
      const aOnPrepare: TOnAcmePrepareCredential = nil;
      const aOnPublish: TOnAcmePublishCredential = nil);
    /// finalize the certificates management and the associated HTTP server
    destructor Destroy; override;
    /// customize the https URI to redirect from any request on port 80
    // - Redirection should include the full URI, e.g. 'https://blog.synopse.info'
    function Redirect(const Domain, Redirection: RawUtf8): boolean;
  published
    /// the associated HTTPS server as supplied to Create()
    // - could be also set later one, if really needed
    property HttpsServer: THttpServerGeneric
      read fHttpsServer write fHttpsServer;
    /// the limited HTTP server launched by this class, running on port 80
    // - a single-threaded OnHeaderParsed() process scales well enough
    property HttpServer: THttpServer
      read fHttpServer;
  end;


{ **************** HTTP/HTTPS Fully Featured Multi-Host Web Server }

type
  /// optional ACME HTTP-01 settings for a native OpenSSL reverse proxy
  TAcmeProxySettings = class(TSynPersistent)
  protected
    fKeyStoreFolder: TFileName;
    fHttpPort, fDirectoryUrl, fKeyAlgo: RawUtf8;
    fPrivateKeyPassword: SpiUtf8;
    fRenewBeforeEndDays, fRenewWaitForSeconds: integer;
  public
    constructor Create; override;
  published
    property KeyStoreFolder: TFileName
      read fKeyStoreFolder write fKeyStoreFolder;
    property HttpPort: RawUtf8
      read fHttpPort write fHttpPort;
    property DirectoryUrl: RawUtf8
      read fDirectoryUrl write fDirectoryUrl;
    property KeyAlgo: RawUtf8
      read fKeyAlgo write fKeyAlgo;
    property PrivateKeyPassword: SpiUtf8
      read fPrivateKeyPassword write fPrivateKeyPassword;
    property RenewBeforeEndDays: integer
      read fRenewBeforeEndDays write fRenewBeforeEndDays;
    property RenewWaitForSeconds: integer
      read fRenewWaitForSeconds write fRenewWaitForSeconds;
  end;

  /// virtual-host proxy settings with an optional top-level Acme object
  TAcmeHttpProxySettings = class(THttpProxyServerSettings)
  protected
    fAcme: TAcmeProxySettings;
  public
    procedure LoadVirtualHosts(const FileName: TFileName); override;
  published
    property Acme: TAcmeProxySettings
      read fAcme;
  end;

  /// add HTTP-01, HTTPS redirects and certificate renewal to a reverse proxy
  // - pass a TAcmeHttpProxySettings instance to Create and set Acme.KeyStoreFolder
  // - each ACME domain JSON must match one host's names and PEM destination paths
  // - a host awaiting its first credential rejects TLS until issuance succeeds
  TAcmeHttpProxyServer = class(THttpProxyServer)
  protected
    function AcmeSettings: TAcmeProxySettings;
    function AcmeHostIndex(const CertFile, KeyFile: TFileName;
      const Subjects: TRawUtf8DynArray): integer;
    procedure AcmePrepareCredential(Client: TAcmeLetsEncryptClient;
      const CertFile, KeyFile: TFileName; out Credential: TNetTlsCredential);
    procedure AcmePublishCredential(Client: TAcmeLetsEncryptClient;
      const Credential: TNetTlsCredential);
    procedure LoadHostCertificate(HostIndex: integer); override;
    procedure AfterServerStarted; override;
  public
    /// validate domain definitions without creating ACME accounts or listeners
    procedure CheckConfig; override;
  end;


implementation


{ **************** JWS HTTP-client implementation }

{ TJwsHttpClient }

constructor TJwsHttpClient.Create(aLog: TSynLogClass; const aCert: ICryptCert);
begin
  inherited Create({aOnlyUseClientSocket=}false);
  fLog := aLog;
  fCert := aCert;
end;

function TJwsHttpClient.GetNonceAndBody: RawJson;
var
  err: RawUtf8;
begin
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, '% = % %',
       [fUri, fStatus, KBNoSpace(length(fBody))], self);
  // the server includes a Replay-Nonce header field in every response
  {%H-}FindNameValue(fHeaders, 'REPLAY-NONCE:', fNonce);
  // validate the response
  if not (fStatus in [HTTP_SUCCESS, HTTP_CREATED, HTTP_NOCONTENT]) then
  begin
    err := JsonDecode(pointer(fBody), 'detail', nil, {handlejsonobjarr=} false);
    if err = '' then
      err := StatusCodeToText(fStatus)^;
    EJwsHttp.RaiseUtf8('Error % [%] while querying %', [fStatus, err, fUri]);
  end;
  result := fBody;
end;

function TJwsHttpClient.Head(const aUrl: RawUtf8): RawJson;
begin
  Request(aUrl, 'HEAD');
  result := GetNonceAndBody;
end;

function TJwsHttpClient.Get(const aUrl: RawUtf8): RawJson;
begin
  Request(aUrl, 'GET');
  result := GetNonceAndBody;
end;

function TJwsHttpClient.Post(const aUrl: RawUtf8; const aJson: RawJson): RawJson;
var
  jwk, header: RawUtf8;
  thumb: TSha256Digest;
  header_enc, json_enc, body_enc: RawUtf8;
  sign: RawUtf8;
  data: RawUtf8;
begin
  if fKid <> '' then
  begin
    // we have the key identifier provided by the server
    header := FormatJson('{"alg":?,"kid":?,"nonce":?,"url":?}', [],
      [CAA_JWT[fCert.AsymAlgo], fKid, fNonce, aUrl])
  end
  else
  begin
    // no key identifier, need to provide JSON Web Key
    if not fCert.HasPrivateSecret then
      EJwsHttp.RaiseUtf8('%.Post: No private key', [self]);
    // compute JWK JSON object - e.g. '{"e":..,"kty":"RSA","n":..}' for RSA
    jwk := fCert.JwkCompute;
    // the thumbprint of a JWK is computed with no whitespace or line breaks
    // before or after any syntaxic elements and with the required members
    // ordered lexicographically, using SHA-256 hashing
    thumb := Sha256Digest(jwk);
    fJwkThumbprint := BinToBase64uri(thumb);
    header := FormatJson('{"alg":?,"jwk":%,"nonce":?,"url":?}',
      [jwk], [CAA_JWT[fCert.AsymAlgo], fNonce, aUrl]);
  end;
  header_enc := BinToBase64uri(header);
  json_enc := BinToBase64uri(aJson);
  body_enc := header_enc + '.' + json_enc;
  sign := GetSignatureSecurityRaw(fCert.AsymAlgo, fCert.Sign(body_enc));
  data := FormatJson('{"protected":?,"payload":?,"signature":?}',
    [], [header_enc, json_enc, sign]);
  Request(aUrl, 'POST', '', data, 'application/jose+json');
  result := GetNonceAndBody;
  if fKid = '' then
    FindNameValue(fHeaders, 'LOCATION:', fKid);
end;

function TJwsHttpClient.Post(const aUrl: RawUtf8;
  const aNameValues: array of const): RawJson;
begin
  result := Post(aUrl, JsonEncode(aNameValues));
end;


{ **************** ACME client implementation }

function AcmeTextToStatus(p: PUtf8Char): TAcmeStatus;
begin
  case IdemPCharSep(p, 'VALID|READY|PENDING|PROCESSING|') of
    0, 1:
      result := asValid;
    2, 3:
      result := asPending;
  else
    result := asInvalid;
  end;
end;

function ToText(status: TAcmeStatus): PShortString;
begin
  result := GetEnumName(TypeInfo(TAcmeStatus), ord(status));
end;

// return identifers TDocVariant array from Subjects, as
// [ {"type":"dns", "value":"synopse.info"} ]
function GetIdentifiersArr(const aSubjects: TRawUtf8DynArray): variant;
var
  i, j: PtrInt;
  typ, val: RawUtf8;
begin
  VarClear(result{%H-});
  TDocVariantData(result).InitFast(length(aSubjects), dvArray);
  for i := 0 to length(aSubjects) - 1 do
  begin
    val := aSubjects[i];
    j := PosExChar(':', val);
    if j > 0 then
    begin
      typ := copy(val, 1, j - 1);
      delete(val, 1, j);
    end
    else
      typ := 'dns';
    TDocVariantData(result).AddItem(_ObjFast([
      'type',  typ,
      'value', val]));
  end;
end;


{ TAcmeClient }

constructor TAcmeClient.Create(aLog: TSynLogClass; const aCert: ICryptCert;
  const aDirectoryUrl, aContact, aSubjects: RawUtf8);
var
  i: PtrInt;
begin
  fLog := aLog;
  inherited Create;
  fDirectoryUrl := aDirectoryUrl;
  fContact := aContact;
  if aSubjects = '' then
    EAcmeClient.RaiseUtf8('%.Create with aSubjects=nil', [self]);
  fSubjects := aSubjects;
  fSubject := CsvToRawUtf8DynArray(fSubjects);
  for i := 0 to high(fSubject) do
    if fSubject[i] = '' then // not allowed by FindPropName()
      EAcmeClient.RaiseUtf8('%.Create with a void entry in aSubjects=%',
        [self, aSubjects]);
  fHttpClient := TJwsHttpClient.Create(fLog, aCert);
end;

destructor TAcmeClient.Destroy;
begin
  FreeAndNil(fHttpClient);
  inherited Destroy;
end;

function TAcmeClient.MatchAny(const aServerName: RawUtf8): boolean;
begin
  // very fast case insensitive O(n) search
  result := FindPropName(pointer(fSubject), aServerName, length(fSubject)) >= 0;
end;

function TAcmeClient.GetChallenge(aUri: PUtf8Char; aUriLen: PtrInt;
  var Content: RawUtf8): boolean;
var
  i: integer;
  c: ^TAcmeChallenge;
begin
  c := pointer(fChallenges);
  if aUriLen > 0 then
    for i := 1 to length(fChallenges) do
      if EqualBuf(c^.Token, aUri, aUriLen) then
      begin
        if Assigned(fLog) then
          fLog.Add.Log(sllTrace, 'GetChallenge %', [c^.SubjectValue], self);
        result := true;
        Content := c^.Key;
        exit;
      end
      else
        inc(c);
  result := false;
end;

procedure TAcmeClient.ReadDirectory;
var
  resp: RawJson;
  v: array[0..2] of TValuePUtf8Char;
begin
  // In order to help clients configure themselves with the right URLs for
  // each ACME operation, ACME servers provide a directory object
  resp := fHttpClient.Get(fDirectoryUrl);
  if Assigned(fLog) then
    fLog.Add.Log(sllTrace, 'ReadDirectory %', [resp], self);
  JsonDecode(pointer(resp), [
    'newNonce',
    'newAccount',
    'newOrder'], @v, {handlejsonobjarr=} true);
  v[0].ToUtf8(fNewNonce);
  v[1].ToUtf8(fNewAccount);
  v[2].ToUtf8(fNewOrder);
  if (fNewNonce = '') or
     (fNewAccount = '') or
     (fNewOrder = '') then
    EAcmeClient.RaiseUtf8('Invalid directory %', [fDirectoryUrl]);
end;

procedure TAcmeClient.ComputeEab(out result: RawUtf8);
var
  protected: RawUtf8;
  payload: RawUtf8;
  signature: RawUtf8;
  signer: TSynSigner;
  hash: THash512Rec;
begin
  protected := BinToBase64uri(FormatJson('{"alg":?,"kid":?,"url":?',
    [], [JWT_TEXT[fEabAlgo], fEabKid, fNewAccount]));
  payload := BinToBase64uri(fHttpClient.fCert.JwkCompute);
  signer.Init(fEabAlgo, Base64uriToBin(fEabMacKey));
  signer.Update(protected);
  signer.Update('.');
  signer.Update(payload);
  signer.Final(@hash);
  signature := BinToBase64uri(@hash, signer.SignatureSize);
  result := FormatJson(
    ',"externalAccountBinding":{"protected":?,"payload":?,"signature":?}',
    [], [protected, payload, signature]);
end;

procedure TAcmeClient.CreateAccount;
var
  eab: RawUtf8;
  req: RawJson;
  resp: RawJson;
  status: RawUtf8;
begin
  // Optional External Account Binding member
  if (fEabKid <> '') and
     (fEabMacKey <> '') then
    ComputeEab(eab);
  // A client creates a new account with the server by sending a POST
  // request to the server's newAccount URL
  req := FormatJson('{"termsOfServiceAgreed":true,"contact":[?]%}',
      [{%H-}eab], [fContact]);
  resp := fHttpClient.Post(fNewAccount, req);
  status := JsonDecode(pointer(resp), 'status', nil, {handlejsonobjarr=} true);
  if AcmeTextToStatus(pointer(status)) <> asValid then
    EAcmeClient.RaiseUtf8('% returned status % (expected "valid")',
      [fNewAccount, status]);
end;

function TAcmeClient.CreateOrder: TAcmeStatus;
var
  i, j, n: PtrInt;
  ch: ^TAcmeChallenge;
  r1, r2: RawJson;
  v1, v2: array[0..2] of TValuePUtf8Char;
  auth: TRawUtf8DynArray;
  p: PUtf8Char;
  chs: TPUtf8CharDynArray;
begin
  fChallenges := nil;
  // The client begins the certificate issuance process by sending a POST
  // request to the server's newOrder resource
  r1 := fHttpClient.Post(fNewOrder, ['identifiers', GetIdentifiersArr(fSubject)]);
  if not fHttpClient.Header('Location', fOrder) then
    EAcmeClient.RaiseU('Location not found for new order');
  JsonDecode(pointer(r1), [
    'status',
    'finalize',
    'authorizations'], @v1, {handleJsonObjectsOrArray=}true);
  result := AcmeTextToStatus(v1[0].Text);
  if result = asInvalid then
    EAcmeClient.RaiseUtf8('% returned "%" (expected "pending" or "ready")',
      [fNewOrder, v1[0].Text]);
  v1[1].ToUtf8(fFinalize);
  // When a client receives an order from the server in reply to a
  // newOrder request, it downloads the authorization resources by sending
  // requests to the indicated URLs
  n := 0;
  DynArrayLoadJson(auth, v1[2].Text, TypeInfo(TRawUtf8DynArray));
  SetLength(fChallenges, length(auth));
  ch := pointer(fChallenges);
  for i := 0 to length(auth) - 1 do
  begin
    r2 := fHttpClient.Post(auth[i], '');
    JsonDecode(pointer(r2), [
      'status',
      'identifier',
      'challenges'], @v1, {handlejsonobjarr=} true);
    ch^.Status := AcmeTextToStatus(v1[0].Text);
    JsonDecode(v1[1].Text, [
      'type',
      'value'], @v2, {handlejsonobjarr=} false);
    v2[0].ToUtf8(ch^.SubjectType);
    v2[1].ToUtf8(ch^.SubjectValue);
    if ch^.Status = asPending then
    begin
      p := v1[2].Text;
      if NextNotSpaceCharIs(p, '[') then
        JsonArrayDecode(p, chs)
      else
        chs := nil;
      for j := 0 to length(chs) - 1 do
      begin
        JsonDecode(chs[j], [
          'type',
          'url',
          'token'], @v2, {handlejsonobjarr=} false);
        // support only HTTP validation by now
        if v2[0].Idem('HTTP-01') then
        begin
          v2[1].ToUtf8(ch^.Url);
          v2[2].ToUtf8(ch^.Token);
          // A key authorization is a string that
          // concatenates the token for the challenge with a key fingerprint
          // (using the SHA-256 digest), separated by a "." character
          ch^.Key := ch^.Token + '.' + fHttpClient.JwkThumbprint;
          inc(n);
          break; // we found and stored the "http-01" challenge
        end;
      end;
    end;
    inc(ch);
  end;
  fLog.Add.Log(sllDebug, 'CreateOrder chal=%/%', [n, length(fChallenges)], self);
end;

function TAcmeClient.RequestAuth(const aJson: RawJson): integer;
var
  i: integer;
  resp: RawJson;
  status: RawUtf8;
  c: ^TAcmeChallenge;
begin
  result := 0; // return how many pending
  // the client indicates to the server that it is ready for the challenge
  // validation by sending an empty body aJson = {}
  // - if aJson = '' then the client requests validation state
  c := pointer(fChallenges);
  for i := 1 to length(fChallenges) do
  begin
    if c^.Status = asPending then
    begin
      resp := fHttpClient.Post(c^.Url, aJson);
      status := JsonDecode(pointer(resp), 'status', nil, {handleobjarr=} false);
      c^.Status := AcmeTextToStatus(pointer(status));
      inc(result, ord(c^.Status = asPending));
    end;
    inc(c);
  end;
end;

procedure TAcmeClient.OnChallengeWwwFolder(Sender: TObject;
  const Domain, Key, Token: RawUtf8);
var
  fn: TFileName;
begin
  if fChallengeWwwFolder = '' then
    exit;
  fn := FormatString('%%', [fChallengeWwwFolder, Token]);
  if Key <> '' then
    FileFromString(Key, fn) // initial call
  else
    DeleteFile(fn);         // final call
end;

procedure TAcmeClient.StartDomainRegistration;
var
  i, n: PtrInt;
begin
  fLog.Add.Log(sllTrace, 'StartDomainRegistration %', [fSubjects], self);
  // In order to help clients configure themselves with the right URLs for
  // each ACME operation, ACME servers provide a directory object
  ReadDirectory;
  // Before sending a POST request to the server, an ACME client needs to
  // have a fresh anti-replay nonce to put in the "nonce" header of the JWS
  fHttpClient.Head(fNewNonce);
  // Create an account on an ACME server or retrieve existing
  CreateAccount;
  // Applying for Certificate Issuance
  if CreateOrder = asPending then
  begin
    // Notify top-level application
    if Assigned(fOnChallenges) then
      for i := 0 to length(fChallenges) - 1 do
        with fChallenges[i] do
          if Key <> '' then
            fOnChallenges(self, fSubjects, Key, Token);
    // Queue challenge testing by sending {} to initiate the server process
    n := RequestAuth('{}');
    fLog.Add.Log(sllTrace, 'StartDomainRegistration pending=%', [n], self);
  end;
end;

function TAcmeClient.CheckChallengesStatus: TAcmeStatus;
var
  i, pending, valid: integer;
  c: ^TAcmeChallenge;
begin
  // Before sending a POST request to the server, an ACME client needs to
  // have a fresh anti-replay nonce to put in the "nonce" header of the JWS
  fHttpClient.Head(fNewNonce);
  // Check if challenge for a domain is completed
  pending := RequestAuth(''); // {} to initiate, '' to check status
  // Compute result:
  // One invalid -> invalid
  // All valid -> valid
  // else pending
  result := asPending;
  valid := 0;
  c := pointer(fChallenges);
  for i := 1 to length(fChallenges) do
  begin
    case c^.Status of
      asInvalid:
        result := asInvalid;
      asValid:
        inc(valid);
    end;
    inc(c);
  end;
  if (result = asPending) and
     (valid = length(fChallenges)) then
    result := asValid;
  fLog.Add.Log(sllDebug, 'CheckChallengesStatus=% pending=% valid=% count=%',
    [ToText(result)^, pending, valid, length(fChallenges)], self);
end;

function TAcmeClient.FinalizeDomainRegistration(out aPrivateKey: RawUtf8;
  const aPrivateKeyPassword: SpiUtf8): TAcmeStatus;
var
  csr: RawByteString;
  pk, resp: RawUtf8;
  status: RawUtf8;
begin
  try
    // Generate a new private key and its PKCS#10 Certificate Signing Request
    csr := PemToDer(fHttpClient.fCert.CertAlgo.CreateSelfSignedCsr(
      fSubjects, aPrivateKeyPassword, pk));
    if (csr = '') or
       (pk = '') then
      EAcmeClient.RaiseU('ACME certificate factory cannot generate a CSR and key');
    // Before sending a POST request to the server, an ACME client needs to
    // have a fresh anti-replay nonce to put in the "nonce" header of the JWS
    fHttpClient.Head(fNewNonce);
    // Once the validation process is complete and the server is satisfied
    // that the client has met its requirements, the client finalizes the
    // order by submitting the Certificate Signing Request (CSR)
    resp := fHttpClient.Post(fFinalize, [
      'csr', BinToBase64uri(csr)]);
    status := JsonDecode(pointer(resp), 'status', nil, {handleobjarr=} false);
    result := AcmeTextToStatus(pointer(status));
    if result in [asValid, asPending] then
      // only keep the generated private key on success
      aPrivateKey := pk
  finally
    FillZero(pk);
  end;
end;

function TAcmeClient.CompleteDomainRegistration(out aCert: RawUtf8): TAcmeStatus;
var
  resp: RawUtf8;
  v: array[0..1] of TValuePUtf8Char;
begin
  try
    // Before sending a POST request to the server, an ACME client needs to
    // have a fresh anti-replay nonce to put in the "nonce" header of the JWS
    fHttpClient.Head(fNewNonce);
    // If a request to finalize an order is successful, the server will
    // return a 200 (OK) with an updated order object. The status of the
    // order will indicate what action the client should take
    resp := fHttpClient.Post(fOrder, '');
    JsonDecode(pointer(resp), [
      'status',
      'certificate'], @v, {handlejsonobjarr=} true);
    result := AcmeTextToStatus(v[0].Text);
    if result = asValid then
    begin
      // the server has issued the certificate and provisioned its
      // URL to the "certificate" field of the order - download the certificate
      aCert := fHttpClient.Post(v[1].ToUtf8, '');
      if IsPem(aCert) then
        fLog.Add.Log(sllDebug, 'CompleteDomainRegistration cert=%',
          [aCert], self)
      else
        result := asInvalid;
    end;
  finally
    FillZero(resp);
  end;
end;

procedure TAcmeClient.ClearDomainRegistration;
var
  i: PtrInt;
begin
  if Assigned(fOnChallenges) then
    // call with key = '' to notify final state
    for i := 0 to length(fChallenges) - 1 do
      with fChallenges[i] do
        if Key <> '' then
          fOnChallenges(nil, fSubjects, {key=}'', Token);
  fChallenges := nil;
  fOrder := '';
  fFinalize := '';
end;

function TAcmeClient.RegisterAndWait(const OnChallenge: TOnAcmeChallenge;
  const OutSignedCert, OutPrivateKey: TFileName;
  const aPrivateKeyPassword: SpiUtf8; WaitForSec: cardinal;
  Terminated: PBoolean): TAcmeStatus;
var
  endtix: cardinal;
  cert, pk: RawUtf8;
  log: ISynLog;
begin
  fLog.EnterLocal(log, self, 'RegisterAndWait');
  fOnChallenges := OnChallenge;
  try
    StartDomainRegistration;
    // First loop: wait for domain validation
    endtix := GetTickSec + WaitForSec; // e.g. RenewWaitForSeconds = 30 secs
    repeat
      result := asInvalid;
      if Terminated = nil then
        SleepHiRes(500)
      else if SleepHiRes(500, Terminated^) then
        exit;
      result := CheckChallengesStatus; // checking twice per second seems fair
      if result <> asPending then
        break;
    until GetTickSec > endtix;
    if (result <> asValid) or
       (OutSignedCert = '') or
       (OutPrivateKey = '') then
      exit;
    // Send CSR
    result := FinalizeDomainRegistration(pk, aPrivateKeyPassword);
    if Assigned(log) then
      log.Log(sllDebug, 'FinalizeDomainRegistration=%', [ToText(result)^], self);
    if result = asInvalid then
      exit;
    // Second loop: wait for certificate
    repeat
      result := asInvalid;
      if Terminated = nil then
        SleepHiRes(500)
      else if SleepHiRes(500, Terminated^) then
        exit;
      result := CompleteDomainRegistration(cert); // retry twice per second
      if result <> asPending then
        break;
    until GetTickSec > endtix;
    if Assigned(log) then
      log.Log(sllDebug, 'CompleteDomainRegistration=%', [ToText(result)^], self);
    if result = asValid then
      try
        if not FileFromString(cert, OutSignedCert) or
           not FileFromString(pk, OutPrivateKey) then
          result := asInvalid;
      finally
        FillZero(cert);
        FillZero(pk);
      end;
  finally
    ClearDomainRegistration;
  end;
end;

function TAcmeClient.RegisterAndWaitFolder(
  const ChallengeWwwFolder, OutSignedCert, OutPrivateKey: TFileName;
  const aPrivateKeyPassword: SpiUtf8; WaitForSec: integer): TAcmeStatus;
begin
  if fChallengeWwwFolder <> '' then
    EAcmeClient.RaiseUtf8(
      '%.RegisterAndWaitFolder: already called as %', [self, fChallengeWwwFolder]);
  if not DirectoryExists(ChallengeWwwFolder) then
    EAcmeClient.RaiseUtf8(
      '%.RegisterAndWaitFolder: unknown %', [self, ChallengeWwwFolder]);
  fChallengeWwwFolder := EnsureDirectoryExists(
    [ChallengeWwwFolder, '.well-known', 'acme-challenge'], EAcmeClient);
  try
    result := RegisterAndWait(OnChallengeWwwFolder,
      OutSignedCert, OutPrivateKey, aPrivateKeyPassword, WaitForSec, nil);
  finally
    fChallengeWwwFolder := '';
  end;
end;


{ ********** Let's Encrypt - ZeroSSL TLS / HTTPS Encryption Certificates Support }

function LoadAcmeAccount(const Algo, Subject: RawUtf8;
  const FileName: TFileName): ICryptCert;
var
  factory, fallback: TCryptCertAlgo;
  previous, check: ICryptCert;
  saved, pem: RawByteString;
  jwk: RawUtf8;
  tmp: TFileName;

  function LoadAccount(aFactory: TCryptCertAlgo;
    const Data: RawByteString): ICryptCert;
  begin
    result := nil;
    if aFactory = nil then
      exit;
    try
      result := aFactory.Load(Data, cccCertWithPrivateKey);
      if (result <> nil) and not result.HasPrivateSecret then
        result := nil;
    except
      result := nil;
    end;
  end;

begin
  factory := CertAlgo(Algo);
  if factory = nil then
    EAcmeLetsEncrypt.RaiseUtf8('Unsupported ACME certificate factory %', [Algo]);
  try
    if FileExists(FileName) then
    begin
      saved := StringFromFile(FileName);
      result := LoadAccount(factory, saved);
      if result = nil then
      begin
        // the preferred factory may have changed since a PKCS#12 account was
        // written - use the best registered factory to migrate without rekeying
        fallback := CryptCert[factory.AsymAlgo];
        if fallback <> factory then
          previous := LoadAccount(fallback, saved);
        if previous = nil then
          EAcmeLetsEncrypt.RaiseUtf8(
            'Cannot load ACME account %: convert it to PEM using the original factory',
            [FileName]);
        pem := previous.Save(cccCertWithPrivateKey, '', ccfPem);
        result := LoadAccount(factory, pem);
        if (result = nil) or 
           (result.JwkCompute <> previous.JwkCompute) then
          EAcmeLetsEncrypt.RaiseUtf8('Cannot migrate ACME account %', [FileName]);
      end
      else if IsPem(saved) then
      begin
        if result.JwkCompute = '' then
          EAcmeLetsEncrypt.RaiseUtf8('Invalid ACME account %', [FileName]);
        exit; // a valid portable account need not be rewritten
      end
      else
        pem := result.Save(cccCertWithPrivateKey, '', ccfPem);
    end
    else
    begin
      result := factory.Generate([cuDigitalSignature], Subject, nil, 3650);
      if (result = nil) or not result.HasPrivateSecret then
        EAcmeLetsEncrypt.RaiseUtf8('Cannot generate ACME account %', [FileName]);
      pem := result.Save(cccCertWithPrivateKey, '', ccfPem);
    end;
    jwk := result.JwkCompute;
    check := LoadAccount(factory, pem);
    if (jwk = '') or
       (check = nil) or
       (check.JwkCompute <> jwk) or
       not IsPem(pem) then
      EAcmeLetsEncrypt.RaiseUtf8('Invalid PEM serialization of ACME account %', [FileName]);
    // ReplaceFile replaces the original on both Windows and POSIX: a failed
    // write/rename must not destroy the only copy of an existing account
    tmp := FileName + '.tmp';
    try
      if not FileFromString(pem, tmp) or
         not ReplaceFile(tmp, FileName) then
        EAcmeLetsEncrypt.RaiseUtf8('Cannot persist ACME account %', [FileName]);
    finally
      DeleteFile(tmp);
    end;
  finally
    FillZero(saved);
    FillZero(pem);
  end;
end;


{ TAcmeLetsEncryptClient }

procedure ReadAcmeDomain(const FileName: TFileName;
  out Subjects: TRawUtf8DynArray; out Contact, Kid, MacKey: RawUtf8;
  out EabAlgo: TSignAlgo);
var
  dom: TDocVariantData;
  json, algo: RawUtf8;
  eab: PDocVariantData;
begin
  json := StringFromFile(FileName);
  dom.InitJsonInPlace(pointer(json), []);
  dom.A['subjects'].ToRawUtf8DynArray(Subjects);
  if Subjects = nil then
    EAcmeLetsEncrypt.RaiseUtf8('Missing ACME subjects in %', [FileName]);
  Contact := dom.U['contact'];
  if Contact = '' then
    EAcmeLetsEncrypt.RaiseUtf8('Missing ACME contact in %', [FileName]);
  if dom.GetAsDocVariant('eab', eab) then
  begin
    algo := eab^.U['algo'];
    if not TextToSignAlgo(algo, EabAlgo) then
      EAcmeLetsEncrypt.RaiseUtf8('Unsupported ACME eab.algo in %', [FileName]);
    Kid := eab^.U['kid'];
    MacKey := eab^.U['mac_key'];
  end;
end;

constructor TAcmeLetsEncryptClient.Create(
  aOwner: TAcmeLetsEncrypt; const aDomainFile: TFileName);
var
  local: ICryptCert;
  cont: RawUtf8;
  sub: TRawUtf8DynArray;
begin
  fOwner := aOwner;
  fDomainJson    := aDomainFile + '.json';
  fReferenceCert := aDomainFile + '.acme.pem';
  fSignedCert    := aDomainFile + '.crt.pem';
  fPrivKey       := aDomainFile + '.key.pem';
  ReadAcmeDomain(fDomainJson, sub, cont, fEabKid, fEabMacKey, fEabAlgo);
  // the account key signs JWK requests and is independent of the deployed TLS pair
  local := LoadAcmeAccount(fOwner.fAlgo, sub[0], fReferenceCert);
  // initialize the process
  inherited Create(fOwner.fLog, local, fOwner.fDirectoryUrl,
    cont, RawUtf8ArrayToCsv(sub));
end;

procedure TAcmeLetsEncryptClient.NewServerCredential(
  const CertFile, KeyFile: TFileName; out Credential: TNetTlsCredential);
var
  tls: TNetTlsContext;
begin
  tls := fOwner.fTlsPolicy;
  tls.CertificateBin := StringFromFile(CertFile);
  if tls.CertificateBin = '' then
    EAcmeLetsEncrypt.RaiseUtf8('Missing ACME certificate %', [CertFile]);
  if not FileExists(KeyFile) then
    EAcmeLetsEncrypt.RaiseUtf8('Missing ACME private key %', [KeyFile]);
  StringToUtf8(CertFile, tls.CertificateFile);
  StringToUtf8(KeyFile, tls.PrivateKeyFile);
  tls.CertificateRaw := nil;
  tls.PrivateKeyRaw := nil;
  tls.PrivatePassword := fOwner.fPrivateKeyPassword;
  tls.OnPrivatePassword := nil;
  PrepareNetTlsCredential(tls, fSubject[0], Credential);
end;

procedure TAcmeLetsEncryptClient.GetServerCredential(out Credential: TNetTlsCredential);
var
  sc, pk: TUnixTime;
  tix32: cardinal;
  next: TNetTlsCredential;
begin
  // caller holds Safe: copy the retained provider, never a naked AcceptCert
  Credential := fCredential;
  tix32 := GetTickSec;
  if fRenewing or
     (fServerContextTix32 = tix32) then
    exit;
  fServerContextTix32 := tix32;
  sc := FileAgeToUnixTimeUtc(fSignedCert);
  pk := FileAgeToUnixTimeUtc(fPrivKey);
  if (sc <= 0) or
     (pk <= 0) or
     ((Credential.Provider <> nil) and
      (fSignedCertTime = sc) and
      (fPrivKeyTime = pk)) then
    exit;
  try
    NewServerCredential(fSignedCert, fPrivKey, next);
    fCredential := next;
    fSignedCertTime := sc;
    fPrivKeyTime := pk;
    Credential := next;
  except
    on E: Exception do
      fLog.Add.Log(sllWarning, 'GetServerCredential(%): %', [fSubjects, E], self);
      // a broken external replacement must not discard the previous generation
  end;
end;

procedure TAcmeLetsEncryptClient.ReplaceCredential(const Credential: TNetTlsCredential);
var
  {%H-}previous: INetTls;
  sc, pk: TUnixTime;
begin
  sc := FileAgeToUnixTimeUtc(fSignedCert);
  pk := FileAgeToUnixTimeUtc(fPrivKey);
  fSafe.Lock;
  try
    previous := fCredential.Provider;
    fCredential := Credential;
    fSignedCertTime := sc;
    fPrivKeyTime := pk;
  finally
    fSafe.UnLock;
  end;
  previous := nil;
end;

procedure TAcmeLetsEncryptClient.InstallCertificate(const TempCert, TempKey: TFileName);
var
  leaf: ICryptCert;
  names: TRawUtf8DynArray;
  credential: TNetTlsCredential;
  bakCert, bakKey: TFileName;
  savedCert, savedKey, newCert, newKey, restored: boolean;
  i: PtrInt;

  procedure MoveFile(const Source, Dest: TFileName);
  begin
    if not RenameFile(Source, Dest) then
      EAcmeLetsEncrypt.RaiseUtf8('ACME cannot rename % to %', [Source, Dest]);
  end;

  function Restore(const Backup, Dest: TFileName;
    Saved, Installed: boolean): boolean;
  begin
    if Saved then
      result := ReplaceFile(Backup, Dest) // replaces any newly installed file
    else if Installed then
      result := DeleteFile(Dest)
    else
      result := true;
  end;

begin
  leaf := Cert(fOwner.fAlgo);
  if (leaf = nil) or
     not leaf.LoadFromFile(TempCert) or
     not leaf.IsValidDate then
    EAcmeLetsEncrypt.RaiseUtf8('Invalid ACME leaf certificate %', [TempCert]);
  names := leaf.GetSubjects;
  if length(names) <> length(fSubject) then
    EAcmeLetsEncrypt.RaiseUtf8('ACME certificate has unexpected subjects: %', [fSubjects]);
  for i := 0 to high(fSubject) do
    if FindPropName(pointer(names), fSubject[i], length(names)) < 0 then
      EAcmeLetsEncrypt.RaiseUtf8('ACME certificate is missing subject %', [fSubject[i]]);
  // prepare the REAL credential (including the proxy's client CA and mTLS
  // policy) using temporary files. Do not construct a second TLS context
  if Assigned(fOwner.fOnPrepareCredential) then
    fOwner.fOnPrepareCredential(self, TempCert, TempKey, credential)
  else
    NewServerCredential(TempCert, TempKey, credential);
  if (credential.Provider = nil) or
     (credential.Context.AcceptCert = nil) then
    EAcmeLetsEncrypt.RaiseU('ACME did not prepare a TLS credential');
  StringToUtf8(fSignedCert, credential.Context.CertificateFile);
  StringToUtf8(fPrivKey, credential.Context.PrivateKeyFile);
  bakCert := fSignedCert + '.acme-bak';
  bakKey := fPrivKey + '.acme-bak';
  if FileExists(bakCert) or FileExists(bakKey) then
    EAcmeLetsEncrypt.RaiseUtf8('ACME recovery required: backup exists for %', [fSubjects]);
  savedCert := false;
  savedKey := false;
  newCert := false;
  newKey := false;
  try
    if FileExists(fSignedCert) then
    begin
      MoveFile(fSignedCert, bakCert);
      savedCert := true;
    end;
    if FileExists(fPrivKey) then
    begin
      MoveFile(fPrivKey, bakKey);
      savedKey := true;
    end;
    MoveFile(TempCert, fSignedCert);
    newCert := true;
    MoveFile(TempKey, fPrivKey);
    newKey := true;
    // all fallible work is done before the atomic publication by the owner
    if fOwner.fShutdown then
      EAcmeLetsEncrypt.RaiseU('ACME is shutting down');
    if Assigned(fOwner.fOnPublishCredential) then
      fOwner.fOnPublishCredential(self, credential)
    else if Assigned(fOwner.fOnCertificateRenewed) then
      fOwner.fOnCertificateRenewed(self) // compatibility with external callers
    else
      ReplaceCredential(credential);
  except
    restored := Restore(bakCert, fSignedCert, savedCert, newCert);
    if not Restore(bakKey, fPrivKey, savedKey, newKey) then
      restored := false;
    if not restored then
      fLog.Add.Log(sllLastError, 'ACME rollback failed for %: keep .acme-bak files',
        [fSubjects], self);
    raise;
  end;
  // do not roll back a successful publication if backup cleanup fails
  if savedCert and
     not DeleteFile(bakCert) then
    fLog.Add.Log(sllWarning, 'ACME cannot delete backup %', [bakCert], self);
  if savedKey and
     not DeleteFile(bakKey) then
    fLog.Add.Log(sllWarning, 'ACME cannot delete backup %', [bakKey], self);
end;


{ TAcmeLetsEncrypt }

constructor TAcmeLetsEncrypt.Create(aLog: TSynLogClass;
  const aKeyStoreFolder: TFileName; const aDirectoryUrl, aAlgo: RawUtf8;
  const aPrivateKeyPassword: SpiUtf8);
begin
  inherited Create;
  fLog := aLog;
  if aAlgo = '' then
    // Let's Encrypt accepts RSA keys that are 2048, 3072, or 4096 bits in length
    // and P-256 or P-384 ECDSA keys - we favor the later for their shortness
    fAlgo := 'x509-es256'
  else
    fAlgo := aAlgo;
  if aDirectoryUrl = '' then
    fDirectoryUrl := ACME_LETSENCRYPT_DEBUG_URL
  else
    fDirectoryUrl := aDirectoryUrl;
  fKeyStoreFolder := EnsureDirectoryExists(aKeyStoreFolder, EAcmeLetsEncrypt);
  fPrivateKeyPassword := aPrivateKeyPassword;
  InitNetTlsContext(fTlsPolicy, {server=}true);
  fRenewWaitForSeconds := 30;
  fRenewBeforeEndDays := 30;
end;

procedure TAcmeLetsEncrypt.WaitUntilNotRenewing(const Context: ShortString);
var
  endtix: cardinal;
begin
  endtix := GetTickSec + 30; // never wait forever
  with fLog.Enter('%: WaitUntilNotRenewing', [Context], self) do
    repeat
      SleepHiRes(50); // wait for background task to abort
    until (GetTickSec > endtix) or
          not fClientsRenewing;
end;

destructor TAcmeLetsEncrypt.Destroy;
begin
  fRenewThreadSafe.Lock;
  fShutdown := true; // set flag to abort any background task
  fRenewThreadSafe.UnLock;
  FreeAndNil(fRenewThread); // joins even a worker which has not started yet
  if fClientsRenewing then
    WaitUntilNotRenewing('Destroy');
  FillZero(fPrivateKeyPassword);
  ObjArrayClear(fClient);
  inherited Destroy;
end;

procedure TAcmeLetsEncrypt.LoadFromKeyStoreFolder;
var
  f: TSearchRec;
  fn: TFileName;
  next: TAcmeLetsEncryptClientObjArray;
  i: PtrInt;
  log: ISynLog;
begin
  fLog.EnterLocal(log, self, 'LoadFromKeyStoreFolder');
  if fShutdown then
    exit;
  if fClientsRenewing then
    WaitUntilNotRenewing('LoadFromKeyStoreFolder');
  if fShutdown then
    exit;
  fSafe.WriteLock;
  try
    if fClientsRenewing then
      EAcmeLetsEncrypt.RaiseU('Cannot reload ACME domains during renewal');
    try
      if FindFirst(fKeyStoreFolder + '*.json', faAnyFile, f) = 0 then
      try
        repeat
          if SearchRecValidFile(f, {includehidden=}true) then
          begin
            fn := fKeyStoreFolder + GetFileNameWithoutExt(f.Name);
            ObjArrayAdd(next, TAcmeLetsEncryptClient.Create(self, fn));
            if Assigned(log) then
              log.Log(sllDebug, 'LoadFromKeyStoreFolder: added %', [fn], self);
          end;
        until FindNext(f) <> 0;
      finally
        FindClose(f);
      end;
      // an unreadable account is a configuration error, not a reason to
      // silently drop a domain or generate a different ACME account:
      // no new GetClientLocked can enter while we own the write lock
      for i := 0 to high(fClient) do
      begin
        fClient[i].Safe.Lock;
        fClient[i].Safe.UnLock;
      end;
      ObjArrayClear(fClient);
      fClient := next;
      next := nil;
    finally
      ObjArrayClear(next);
    end;
  finally
    fSafe.WriteUnLock;
  end;
  if fClient <> nil then
    SetCallbackForLoadFromKeyStoreFolder({enabled=}true);
  if Assigned(log) then
    log.Log(sllDebug, 'LoadFromKeyStoreFolder: added %',
      [Plural('domain', length(fClient))], self);
end;

procedure TAcmeLetsEncrypt.CheckCertificates(Sender: TObject);
var
  i: PtrInt;
  c: TAcmeLetsEncryptClient;
  cc: ICryptCert;
  sub: RawUtf8;
  needed: TRawUtf8DynArray; // no long standing fSafe.Lock
  expired: TDateTime;
  res: TAcmeStatus;
  tmpCert, tmpKey: TFileName;
  log: ISynLog;
begin
  // this method is run from a transient TLoggedWorkThread
  fLog.EnterLocal(log, self, 'CheckCertificates');
  if (self = nil) or
     (fClient = nil) or
     fShutdown or
     (fRenewBeforeEndDays <= 0) or
     fClientsRenewing then
    exit;
  // quickly retrieve all certificates which need generation/renewal
  cc := Cert(fAlgo);
  if cc = nil then
    exit;
  expired := NowUtc + fRenewBeforeEndDays;
  fSafe.ReadLock;
  try
    for i := 0 to length(fClient) - 1 do
    begin
      c := fClient[i];
      if c.Subject = nil then
        continue; // paranoid
      sub := c.Subject[0];
      if GetClient(sub) = c then // avoid duplicated names confusion
        if not FileExists(c.fPrivKey) or // incomplete certificate pair
           not cc.LoadFromFile(c.fSignedCert) or // needs generation
           (cc.GetNotAfter < expired) then       // needs renewal
          AddRawUtf8(needed, sub);
    end;
  finally
    fSafe.ReadUnLock;
  end;
  if Assigned(log) then
    log.Log(sllDebug, 'CheckCertificates: renew %',
      [Plural('certificate', length(needed))], self);
  if needed = nil then
    exit;
  // protect the fClient[] list and the c instance during the slow process below
  fSafe.WriteLock;
  try
    if fClientsRenewing then
      exit; // (unlikely) race condition
    fClientsRenewing := true;
  finally
    fSafe.WriteUnLock;
  end;
  // renew all needed certifiates
  res := asInvalid;
  try
    for i := 0 to length(needed) - 1 do
    begin
      if fShutdown then
        exit;
      c := GetClientLocked(needed[i]); // lookup by subject
      if c = nil then
        continue; // paranoid
      if c.fRenewing then
      begin
        c.Safe.UnLock;
        continue; // (unlikely) race condition
      end;
      c.fRenewing := true;
      c.Safe.UnLock; // allow e.g. HttpServerChallenge() background lookup
      tmpCert := c.fSignedCert + '.tmp';
      tmpKey := c.fPrivKey + '.tmp';
      try
        try
          // do not accidentally validate leftover files from an earlier failure
          if (FileExists(tmpCert) and
              not DeleteFile(tmpCert)) or
             (FileExists(tmpKey) and
              not DeleteFile(tmpKey)) then
            EAcmeLetsEncrypt.RaiseUtf8('Cannot remove stale ACME staging files for %',
              [needed[i]]);
          res := c.RegisterAndWait(nil, tmpCert, tmpKey, fPrivateKeyPassword,
                   fRenewWaitForSeconds, @fShutdown);
          if res = asValid then
          begin
            res := asInvalid;
            if not fShutdown then
            begin
              c.InstallCertificate(tmpCert, tmpKey);
              res := asValid;
            end;
          end;
        except
          on E: Exception do
          begin
            res := asInvalid;
            if Assigned(log) then
              log.Log(sllWarning, 'CheckCertificates(%): %', [needed[i], E], self);
          end;
        end;
      finally
        DeleteFile(tmpCert);
        DeleteFile(tmpKey);
        c.Safe.Lock;
        try
          c.fRenewing := false;
        finally
          c.Safe.UnLock;
        end;
      end;
      if Assigned(log) then
        log.Log(sllTrace, 'CheckCertificates: % = %',
          [needed[i], ToText(res)^], self);
    end;
  finally
    fClientsRenewing := false;
  end;
end;

procedure TAcmeLetsEncrypt.CheckCertificatesBackground;
begin
  fRenewThreadSafe.Lock;
  try
    if fShutdown then
      exit;
    if fRenewThread <> nil then
      if fRenewThread.Finished then
        FreeAndNil(fRenewThread)
      else
        exit;
    fRenewThread := TLoggedWorkThread.Create(fLog, 'CheckCertificates',
      self, CheckCertificates, {suspended=}false, {ManualWaitForAndFree=}true);
  finally
    fRenewThreadSafe.UnLock;
  end;
end;

function TAcmeLetsEncrypt.GetClient(
  const ServerName: RawUtf8): TAcmeLetsEncryptClient;
var
  i: integer;
  p: ^TAcmeLetsEncryptClient;
begin
  p := pointer(fClient);
  for i := 1 to length(fClient) do
  begin
    result := p^;
    if result.MatchAny(ServerName) then
      exit;
    inc(p);
  end;
  result := nil; // not found
end;

function TAcmeLetsEncrypt.GetClientLocked(
  const ServerName: RawUtf8): TAcmeLetsEncryptClient;
begin
  fSafe.ReadLock;
  try
    result := GetClient(ServerName); // case-insensitive search
    if result <> nil then
      result.Safe.Lock; // caller should eventually call result.Safe.UnLock
  finally
    fSafe.ReadUnLock;
  end;
end;

function TAcmeLetsEncrypt.OnSelectCredential(const Name: RawUtf8;
  Context: PNetTlsContext; var Tls: INetTls): integer;
var
  i: PtrInt;
  client: TAcmeLetsEncryptClient;
  credential: TNetTlsCredential;
begin
  result := 0;
  Tls := nil;
  if (Context = nil) or
     not IsDnsHostName(pointer(Name)) or
     (StrLen(pointer(Name)) <> length(Name)) then
    exit;
  // keep the domain array and its index stable until the provider is retained
  fSafe.ReadLock;
  try
    for i := 0 to high(fClient) do
    begin
      client := fClient[i];
      if client.MatchAny(Name) then
      begin
        client.Safe.Lock;
        try
          client.GetServerCredential(credential);
          if credential.Provider <> nil then
          begin
            Tls := credential.Provider;
            Context^ := credential.Context;
            result := i + 1;
          end;
        finally
          client.Safe.UnLock;
        end;
        exit;
      end;
    end;
  finally
    fSafe.ReadUnLock;
  end;
end;

const
  _ACME_CHALLENGE_PATH: PUtf8Char = ACME_CHALLENGE_PATH;

function TAcmeLetsEncrypt.HttpServerChallenge(const domain, uri: RawUtf8;
  var content: RawUtf8): boolean;
var
  client: TAcmeLetsEncryptClient;
  P: PUtf8Char;
  len: PtrInt;
begin
  result := false;
  if fShutdown or
     (fClient = nil) or
     not fClientsRenewing then
    exit; // no challenge currently happening
  // quickly parse the /.well-known/acme-challenge/<token> case-insensitive URI
  P := pointer(uri);
  len := length(uri) - ACME_CHALLENGE_PATH_LEN;
  if (len <= 0) or
     not CompareMem(P, _ACME_CHALLENGE_PATH, ACME_CHALLENGE_PATH_LEN) then
    exit;
  // recognize the <token> and return its matching TAcmeChallenge.Key
  client := GetClientLocked(domain);
  if client <> nil then
    try
      result := client.GetChallenge(P + ACME_CHALLENGE_PATH_LEN, len, content);
    finally
      client.Safe.UnLock;
    end;
end;


{ *********** HTTP-01 Let's Encrypt - ZeroSSL Challenges HTTP Server on port 80 }

{ TAcmeLetsEncryptServer }

function AcmeHttpPort(Https: THttpServerGeneric; const Port: RawUtf8): RawUtf8;
var
  address: RawUtf8;
begin
  result := Port;
  if result = '' then
    result := '80';
  if (Https is THttpServerSocketGeneric) and
     (PosExChar(':', result) = 0) then
  begin
    SplitRight(THttpServerSocketGeneric(Https).SockPort, ':', @address);
    if address <> '' then
      result := address + ':' + result;
  end;
end;

constructor TAcmeLetsEncryptServer.Create(aLog: TSynLogClass;
  const aKeyStoreFolder: TFileName; const aDirectoryUrl, aAlgo: RawUtf8;
  const aPrivateKeyPassword: SpiUtf8; aHttpsServer: THttpServerGeneric;
  aHttpServerThreadCount: integer; const aPort: RawUtf8);
var
  opt: THttpServerOptions;
  p: RawUtf8;
  log: ISynLog;
begin
  fHttpsServer := aHttpsServer;
  p := AcmeHttpPort(aHttpsServer, aPort);
  opt := [hsoBan40xIP, hsoNoXPoweredHeader];
  if (fHttpsServer <> nil) and
     (hsoEnableLogging in fHttpsServer.Options) then
    include(opt, hsoEnableLogging); // also write "access80.log"
  // start a basic HTTP server on port 80
  aLog.EnterLocal(log, 'Create: start THttpServer on %', [p], self);
  fHttpServer := THttpServer.Create(p, nil, nil, 'Acme Server',
    aHttpServerThreadCount, 30000, opt, aLog);
  // retrieve some parameters from the main HTTPS server
  if fHttpsServer <> nil then
  begin
    fHttpServer.ServerName := fHttpsServer.ServerName;
    if hsoEnableLogging in opt then
    begin
      fHttpServer.Logger.CopyParams(fHttpsServer.Logger);
      fHttpServer.Logger.Settings.DestMainFile := 'access80.log';
    end;
  end;
  // setup the ACME configuration
  inherited Create(aLog, aKeyStoreFolder, aDirectoryUrl, aAlgo,
    aPrivateKeyPassword);
  // handle requests on port 80 as HTTP/1.0 redirection or ACME challenges
  fHttpServer.OnHeaderParsed := OnHeaderParsed;
  // ban an IP for 4 seconds on any DoS attack
  fHttpServer.HeaderRetrieveAbortDelay := 200; // grTimeOut after 200ms headers
  // automated certificate renewal
  fHttpServer.OnAcceptIdle := OnAcceptIdle; // try now, then every half a day
  // log the current state
  if Assigned(log) then
    log.Log(sllTrace, self);
end;

constructor TAcmeLetsEncryptServer.CreateAsync(aHttpsServer: THttpAsyncServer;
  const aKeyStoreFolder: TFileName; const aPort, aDirectoryUrl, aAlgo: RawUtf8;
  const aPrivateKeyPassword: SpiUtf8; const aOnRenewed: TOnAcmeCertificateRenewed;
  const aOnPrepare: TOnAcmePrepareCredential; const aOnPublish: TOnAcmePublishCredential);
begin
  if (aHttpsServer = nil) or
     not (hsoEnableTls in aHttpsServer.Options) or
     (aHttpsServer.Sock = nil) then
    EAcmeLetsEncrypt.RaiseU('CreateAsync requires an HTTPS server');
  if (Assigned(aOnPrepare) <> Assigned(aOnPublish)) or
     (Assigned(aOnRenewed) and
      Assigned(aOnPrepare)) then
    EAcmeLetsEncrypt.RaiseU('Invalid ACME external credential callbacks');
  if not Assigned(aOnRenewed) and not Assigned(aOnPrepare) and
     (Assigned(aHttpsServer.Sock.TLS.OnSelectCredential) or
      Assigned(aHttpsServer.Sock.TLS.OnAcceptServerName)) then
    EAcmeLetsEncrypt.RaiseU('CreateAsync requires its own TLS credential selection');
  inherited Create(aHttpsServer.LogClass, aKeyStoreFolder, aDirectoryUrl,
    aAlgo, aPrivateKeyPassword);
  fOnCertificateRenewed := aOnRenewed;
  fOnPrepareCredential := aOnPrepare;
  fOnPublishCredential := aOnPublish;
  fHttpsServer := aHttpsServer;
  aHttpsServer.AddHttpPort(AcmeHttpPort(aHttpsServer, aPort),
    Http01Response, OnAcceptIdle, self);
end;

destructor TAcmeLetsEncryptServer.Destroy;
begin
  fShutdown := true; // abort any background task ASAP
  FreeAndNil(fHttpServer);
  inherited Destroy;
end;

function TAcmeLetsEncryptServer.Redirect(
  const Domain, Redirection: RawUtf8): boolean;
var
  client: TAcmeLetsEncryptClient;
begin
  result := false;
  client := GetClientLocked(Domain);
  if client <> nil then
    try
      if (Redirection <> '') <> (client.fRedirectHttps <> '') then
        if Redirection = '' then
          LockedDec32(@fRedirectHttpsCount)
        else
          LockedInc32(@fRedirectHttpsCount);
      client.fRedirectHttps := Redirection;
      result := true;
    finally
      client.Safe.UnLock;
    end;
end;

function TAcmeLetsEncryptServer.OnHeaderParsed(
  Request: THttpServerSocket): THttpServerSocketGetRequestResult;
begin
  Http01Response(Request.Http);
  Request.SndLow(Request.Http.Content);
  // no regular OnRequest() event or IP ban for an intercepted request
  result := grIntercepted;
end;

procedure TAcmeLetsEncryptServer.Http01Response(var Http: THttpRequestContext);
var
  client: TAcmeLetsEncryptClient;
  host, port, body, redirect, headers, server: RawUtf8;
  status, bodylen: integer;
begin
  if fShutdown then
    status := HTTP_UNAVAILABLE
  else if not HttpParseHostAuthority(Http.Host, host, port) or
          (Http.CommandUri = '') or
          (Http.CommandUri[1] <> '/') then
    status := HTTP_BADREQUEST
  else if StartWithExact(Http.CommandUri, '/.well-known/') then
    if HttpServerChallenge(host, Http.CommandUri, body) then
    begin
      status := HTTP_SUCCESS;
      headers := BINARY_CONTENT_TYPE_HEADER + #13#10;
    end
    else
      status := HTTP_NOTFOUND // inactive or unknown token
  else
  begin
    if IsGet(Http.CommandMethod) or IsHead(Http.CommandMethod) then
      status := HTTP_MOVEDPERMANENTLY
    else
      status := HTTP_PERMANENTREDIRECT; // preserve the method
    if fRedirectHttpsCount <> 0 then
    begin
      client := GetClientLocked(host);
      if client <> nil then
      try
        redirect := client.fRedirectHttps;
      finally
        client.Safe.UnLock;
      end;
    end;
    if redirect = '' then
      redirect := 'https://' + host + Http.CommandUri;
    headers := 'Location: ' + redirect + #13#10;
  end;
  if fHttpServer <> nil then
    server := fHttpServer.ServerName
  else
    server := fHttpsServer.ServerName;
  bodylen := length(body);
  if IsHead(Http.CommandMethod) then
    body := '';
  Http.Content := FormatUtf8('HTTP/1.0 %'#13#10'%Server: %'#13#10 +
    'Content-Length: %'#13#10'Connection: close'#13#10#13#10'%',
    [StatusCodeToShort(status), headers, server, bodylen, body]);
end;

procedure TAcmeLetsEncryptServer.OnAcceptIdle(Sender: TObject; Tix64: Int64);
begin
  if fClientsRenewing or
     fShutdown or
     (fRenewBeforeEndDays <= 0) or
     (fClient = nil) or
     (fHttpsServer = nil) or
     (Tix64 < fNextCheckTix) then
    exit;
  fNextCheckTix := Tix64 + (MilliSecsPerDay shr 1); // retry every half a day
  CheckCertificatesBackground; // launch a dedicated background thread
end;

procedure TAcmeLetsEncryptServer.SetCallbackForLoadFromKeyStoreFolder(Enabled: boolean);
var
  server: THttpServerSocketGeneric;
  bootstrap: TNetTlsContext;
begin
  // the selector is immutable after AfterBind. Reload only changes its domain
  // table under the owner lock; external proxies keep their own selector
  if not Enabled or
     fSelectorInstalled or
    (fHttpsServer = nil) or
     Assigned(fOnCertificateRenewed) or
     Assigned(fOnPrepareCredential) then
    exit;
  if not (fHttpsServer is THttpServerSocketGeneric) or
     not (hsoEnableTls in fHttpsServer.Options) then
    EAcmeLetsEncrypt.RaiseU('ACME SNI requires a socket HTTPS server');
  server := THttpServerSocketGeneric(fHttpsServer);
  server.WaitStarted;
  if (server.Sock = nil) or
     server.Sock.TLS.Enabled or
     Assigned(server.Sock.TLS.OnSelectCredential) or
     Assigned(server.Sock.TLS.OnAcceptServerName) then
    EAcmeLetsEncrypt.RaiseU('Install ACME SNI before binding TLS or accepting clients');
  fTlsPolicy := server.Sock.TLS;
  if not (fTlsPolicy.ClientCertificateAuthentication or
          fTlsPolicy.ClientCertificateOptional) then
    fTlsPolicy.IgnoreCertificateErrors := true;
  // only listener-wide protocol and cipher settings are used by the bootstrap:
  // per-host trust, callbacks and certificate inputs are in the selected context
  bootstrap := fTlsPolicy;
  bootstrap.CertificateFile := '';
  bootstrap.CertificateBin := '';
  bootstrap.CertificateRaw := nil;
  bootstrap.PrivateKeyFile := '';
  bootstrap.PrivateKeyRaw := nil;
  bootstrap.PrivatePassword := '';
  bootstrap.OnPrivatePassword := nil;
  bootstrap.OnSelectCredential := OnSelectCredential;
  server.WaitStarted(30, @bootstrap);
  if not server.Sock.TLS.Enabled then
    EAcmeLetsEncrypt.RaiseU('ACME TLS selector was not initialized');
  fSelectorInstalled := true;
end;


{ **************** HTTP/HTTPS Fully Featured Multi-Host Web Server }

{ TAcmeHttpProxyServer }

constructor TAcmeProxySettings.Create;
begin
  inherited Create;
  fRenewBeforeEndDays := 30;
  fRenewWaitForSeconds := 30;
end;

procedure TAcmeHttpProxySettings.LoadVirtualHosts(const FileName: TFileName);
var
  config: TFileName;
begin
  config := ExpandFileName(FileName);
  inherited LoadVirtualHosts(config);
  if (fAcme <> nil) and
     (fAcme.KeyStoreFolder <> '') then
  begin
    if not IsExpandedPath(fAcme.KeyStoreFolder) then
      fAcme.KeyStoreFolder := ExtractPath(config) + fAcme.KeyStoreFolder;
    fAcme.KeyStoreFolder := ExpandFileName(fAcme.KeyStoreFolder);
  end;
end;

function TAcmeHttpProxyServer.AcmeHostIndex(const CertFile, KeyFile: TFileName;
  const Subjects: TRawUtf8DynArray): integer;
var
  i, j: integer;
  host: THttpProxyVirtualHost;
  samecert, samekey: boolean;
begin
  result := -1;
  for i := 0 to high(Settings.Hosts) do
  begin
    host := Settings.Hosts[i];
    samecert := AnsiCompareFileName(ExpandFileName(host.CertificateFile), CertFile) = 0;
    samekey := AnsiCompareFileName(ExpandFileName(host.PrivateKeyFile), KeyFile) = 0;
    if not (samecert or samekey) then
      continue;
    if not (samecert and samekey) or
       (result >= 0) then
      EHttpProxyServer.RaiseUtf8(
        'ACME certificate and key must belong to one virtual host: %', [CertFile]);
    result := i;
  end;
  if result < 0 then
    EHttpProxyServer.RaiseUtf8(
      'ACME certificate and key do not match any virtual host: %', [CertFile]);
  host := Settings.Hosts[result];
  if length(host.Names) <> length(Subjects) then
    EHttpProxyServer.RaiseUtf8(
      'ACME subjects must match the host names for %', [CertFile]);
  for j := 0 to high(host.Names) do
    if FindPropName(pointer(Subjects), host.Names[j], length(Subjects)) < 0 then
      EHttpProxyServer.RaiseUtf8(
        'ACME subjects must match the host names for %', [CertFile]);
end;

procedure TAcmeHttpProxyServer.AcmePrepareCredential(Client: TAcmeLetsEncryptClient;
  const CertFile, KeyFile: TFileName; out Credential: TNetTlsCredential);
begin
  PrepareHostCredential(AcmeHostIndex(Client.CertificateFile, Client.PrivateKeyFile,
    Client.Subject), CertFile, KeyFile, Credential);
end;

procedure TAcmeHttpProxyServer.AcmePublishCredential(Client: TAcmeLetsEncryptClient;
  const Credential: TNetTlsCredential);
begin
  // the HTTPS server joins the renewal worker before Stop clears the slots
  PublishHostCredential(AcmeHostIndex(Client.CertificateFile, Client.PrivateKeyFile,
    Client.Subject), Credential);
end;

function TAcmeHttpProxyServer.AcmeSettings: TAcmeProxySettings;
begin
  result := nil;
  if Settings is TAcmeHttpProxySettings then
    result := TAcmeHttpProxySettings(Settings).Acme;
  if (result <> nil) and
     (result.KeyStoreFolder = '') then
    result := nil;
end;

procedure TAcmeHttpProxyServer.LoadHostCertificate(HostIndex: integer);
var
  host: THttpProxyVirtualHost;
  tls: TNetTlsContext;
begin
  if AcmeSettings <> nil then
  begin
    host := Settings.Hosts[HostIndex];
    if (host.CertificateFile <> '') and
       (host.PrivateKeyFile <> '') and
       (not FileExists(host.CertificateFile) or not FileExists(host.PrivateKeyFile)) then
    begin
      // check the configured mTLS mode now. The TLS provider loads the CA when
      // the full credential is built. AfterServerStarted checks the ACME mapping
      host.SetupTls(tls);
      if (host.CACertificatesFile <> '') and
         not FileExists(host.CACertificatesFile) then
        EHttpProxyServer.RaiseUtf8('Missing client CA file for %', [host.Names[0]]);
      exit; // the empty slot fails SNI selection until issuance
    end;
  end;
  inherited LoadHostCertificate(HostIndex);
end;

procedure TAcmeHttpProxyServer.CheckConfig;
var
  config: TAcmeProxySettings;
  host: THttpProxyVirtualHost;
  managed: TBooleanDynArray;
  subjects: TRawUtf8DynArray;
  contact, kid, key: RawUtf8;
  algo: TSignAlgo;
  files: TSearchRec;
  folder, base: TFileName;
  i: integer;
  found: boolean;
begin
  inherited CheckConfig;
  config := AcmeSettings;
  if config = nil then
    exit;
  if config.RenewWaitForSeconds <= 0 then
    EHttpProxyServer.RaiseU('ACME renew-wait-for-seconds must be positive');
  CheckListenAddress(config.HttpPort);
  folder := IncludeTrailingPathDelimiter(config.KeyStoreFolder);
  SetLength(managed, length(Settings.Hosts));
  found := false;
  if FindFirst(folder + '*.json', faAnyFile, files) = 0 then
  try
    repeat
      if not SearchRecValidFile(files, {includehidden=}true) then
        continue;
      ReadAcmeDomain(folder + files.Name, subjects, contact, kid, key, algo);
      FillZero(key);
      base := folder + GetFileNameWithoutExt(files.Name);
      i := AcmeHostIndex(base + '.crt.pem', base + '.key.pem', subjects);
      if Settings.Hosts[i].PrivateKeyPassword <> config.PrivateKeyPassword then
        EHttpProxyServer.RaiseUtf8('ACME and virtual host private key passwords differ for %',
          [base]);
      managed[i] := true;
      found := true;
    until FindNext(files) <> 0;
  finally
    FindClose(files);
  end;
  if not found then
    EHttpProxyServer.RaiseU('No ACME domain definitions were loaded');
  for i := 0 to high(managed) do
  begin
    host := Settings.Hosts[i];
    if not managed[i] and
       (host.CertificateFile <> '') and
       (host.PrivateKeyFile <> '') and
       (not FileExists(host.CertificateFile) or not FileExists(host.PrivateKeyFile)) then
      EHttpProxyServer.RaiseUtf8('No ACME domain definition for host % with missing PEM files',
        [host.Names[0]]);
  end;
end;

procedure TAcmeHttpProxyServer.AfterServerStarted;
var
  config: TAcmeProxySettings;
  acme: TAcmeLetsEncryptServer;
  managed: TBooleanDynArray;
  i, host: integer;
begin
  inherited AfterServerStarted;
  config := AcmeSettings;
  if config = nil then
    exit;
  if Settings.Hosts = nil then
    EHttpProxyServer.RaiseU('ACME proxy requires virtual hosts');
  if not Assigned(NewNetTls) then
    EHttpProxyServer.RaiseU('ACME proxy requires a TLS provider');
  if config.RenewWaitForSeconds <= 0 then
    EHttpProxyServer.RaiseU('ACME renew-wait-for-seconds must be positive');
  acme := TAcmeLetsEncryptServer.CreateAsync(Server, ExpandFileName(config.KeyStoreFolder),
    config.HttpPort, config.DirectoryUrl, config.KeyAlgo,
    config.PrivateKeyPassword, nil, AcmePrepareCredential, AcmePublishCredential);
  acme.RenewBeforeEndDays := 0;
  acme.RenewWaitForSeconds := config.RenewWaitForSeconds;
  acme.LoadFromKeyStoreFolder;
  if acme.Client = nil then
    EHttpProxyServer.RaiseU('No ACME domain definitions were loaded');
  SetLength(managed, length(Settings.Hosts));
  for i := 0 to high(acme.Client) do
  begin
    host := AcmeHostIndex(acme.Client[i].CertificateFile,
      acme.Client[i].PrivateKeyFile, acme.Client[i].Subject);
    managed[host] := true;
    if Settings.Hosts[host].PrivateKeyPassword <> config.PrivateKeyPassword then
      EHttpProxyServer.RaiseUtf8('ACME and virtual host private key passwords differ for %',
        [acme.Client[i].PrivateKeyFile]);
  end;
  for host := 0 to high(managed) do
    if not managed[host] and
       (fCredentials[host].Provider = nil) then
      EHttpProxyServer.RaiseUtf8(
        'No ACME domain definition for host % with missing PEM files',
        [Settings.Hosts[host].Names[0]]);
  acme.RenewBeforeEndDays := config.RenewBeforeEndDays;
end;


end.
