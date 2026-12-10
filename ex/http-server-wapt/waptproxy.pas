/// WAPT location configuration for the native mORMot HTTP reverse proxy
unit waptproxy;

interface

{$I ..\..\src\mormot.defines.inc}

uses
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.search,
  mormot.core.json,
  {$ifdef USE_OPENSSL}
  mormot.net.acme,
  {$endif USE_OPENSSL}
  mormot.net.http,
  mormot.net.server,
  mormot.net.proxy;

type
  /// application settings added to the native proxy's routing and ACL settings
  TWaptRouteSettings = class(THttpProxyUrlSettings)
  protected
    fServeFile: boolean;
    fForwardSslAuth, fWebSocket, fAllowRange: boolean;
    function AuthorizeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure ForwardIdentity(Ctxt: THttpServerRequest; var Headers: RawUtf8);
    function SpecialRequest(Ctxt: THttpServerRequestAbstract;
      const Uri: TUriMatchName; Met: TUriRouterMethod; Route: THttpProxyUrl): cardinal;
    procedure Configure;
  public
    constructor Create; override;
  published
    property ServeFile: boolean read fServeFile write fServeFile;
    property ForwardSslAuth: boolean read fForwardSslAuth write fForwardSslAuth;
    property Websocket: boolean read fWebSocket write fWebSocket;
    property AllowRange: boolean read fAllowRange write fAllowRange;
  end;

  TWaptAcmeSettings = class(TSynPersistent)
  protected
    fKeyStoreFolder: TFileName;
    fHttpPort, fDirectoryUrl, fKeyAlgo: RawUtf8;
    fPrivateKeyPassword: SpiUtf8;
    fRenewBeforeEndDays, fRenewWaitForSeconds: integer;
  public
    constructor Create; override;
  published
    property KeyStoreFolder: TFileName read fKeyStoreFolder write fKeyStoreFolder;
    property HttpPort: RawUtf8 read fHttpPort write fHttpPort;
    property DirectoryUrl: RawUtf8 read fDirectoryUrl write fDirectoryUrl;
    property KeyAlgo: RawUtf8 read fKeyAlgo write fKeyAlgo;
    property PrivateKeyPassword: SpiUtf8 read fPrivateKeyPassword write fPrivateKeyPassword;
    property RenewBeforeEndDays: integer read fRenewBeforeEndDays write fRenewBeforeEndDays;
    property RenewWaitForSeconds: integer read fRenewWaitForSeconds write fRenewWaitForSeconds;
  end;

  TWaptProxySettings = class(THttpProxyServerSettings)
  protected
    fAcme: TWaptAcmeSettings;
    function LoadUrlSettings(One: THttpProxyUrlSettings;
      const Json: RawUtf8): boolean; override;
  public
    constructor Create; override;
    procedure LoadVirtualHosts(const FileName: TFileName); reintroduce;
  published
    property Acme: TWaptAcmeSettings read fAcme;
  end;

  TWaptProxyServer = class(THttpProxyServer)
  protected
    procedure SetServer(var Options: THttpServerOptions); override;
    procedure AfterServerStarted; override;
    {$ifdef USE_OPENSSL}
    function AcmeHostIndex(Client: TAcmeLetsEncryptClient): integer;
    procedure AcmeCertificateRenewed(Client: TAcmeLetsEncryptClient);
    {$endif USE_OPENSSL}
  end;

implementation

uses
  mormot.core.text,
  mormot.core.unicode,
  mormot.core.rtti,
  mormot.crypt.core,
  mormot.net.sock,
  mormot.net.async
  {$ifdef USE_OPENSSL}
  , mormot.lib.openssl11
  {$endif USE_OPENSSL}
  ;

function CertificateSubject(const Der: RawByteString): RawUtf8;
{$ifdef USE_OPENSSL}
var
  cert: PX509;
  subject: PX509_NAME;
{$endif USE_OPENSSL}
begin
  result := '';
  {$ifdef USE_OPENSSL}
  cert := LoadCertificate(Der);
  if cert <> nil then
    try
      subject := cert^.GetSubjectName;
      if subject <> nil then
        // the same DN format as nginx's ssl_client_s_dn
        subject^.ToUtf8(result, XN_FLAG_RFC2253 and not ASN1_STRFLGS_ESC_MSB);
    finally
      cert^.Free;
    end;
  {$endif USE_OPENSSL}
  if (result = '') or HasControlChars(pointer(result), length(result)) then
    EHttpProxyServer.RaiseUtf8('Unable to format the verified client subject', []);
end;

procedure TWaptRouteSettings.ForwardIdentity(Ctxt: THttpServerRequest;
  var Headers: RawUtf8);
var
  front: THttpAsyncServerConnection;
  subject: RawUtf8;
  cert: RawByteString;
begin
  // The native proxy already strips incoming identity assertions and
  // generates the standard forwarding headers for every reverse route.
  if not (hsrSecured in Ctxt.ConnectionFlags) then
    exit;
  front := THttpAsyncServerConnection(Ctxt.Connection);
  cert := front.VerifiedClientCertificate;
  if cert = '' then
    AppendLine(Headers, ['X-Ssl-Authenticated: NONE'], #13#10)
  else
  begin
    subject := CertificateSubject(cert);
    // SHA-1 is the WAPT identifier. The TLS provider verifies the certificate.
    AppendLine(Headers, ['X-Ssl-Authenticated: SUCCESS'#13#10 +
      'X-Ssl-Client-Dn: ', subject, #13#10'X-Ssl-Client-Sha1: ', Sha1(cert)], #13#10);
  end;
end;

function TWaptRouteSettings.AuthorizeRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  front: THttpAsyncServerConnection;
begin
  result := HTTP_SUCCESS;
  if not ReverseProxy then
    exit;
  front := THttpAsyncServerConnection(THttpServerRequest(Ctxt).Connection);
  if (hfConnectionUpgrade in front.Http.HeaderFlags) and
     (not fWebSocket or not PropNameEquals(
       front.Http.HeaderGetValue('UPGRADE'), 'websocket')) then
    result := HTTP_BADREQUEST
  else if not fAllowRange and (front.Http.HeaderGetValue('RANGE') <> '') then
    result := HTTP_NOTIMPLEMENTED;
end;

function TWaptRouteSettings.SpecialRequest(Ctxt: THttpServerRequestAbstract;
  const Uri: TUriMatchName; Met: TUriRouterMethod; Route: THttpProxyUrl): cardinal;
begin
  result := HTTP_NOTALLOWED;
  if Met in [urmGet, urmHead] then
  begin
    Ctxt.OutContent := Source;
    Ctxt.OutContentType := STATICFILE_CONTENT_TYPE;
    result := HTTP_SUCCESS;
  end;
end;

constructor TWaptRouteSettings.Create;
begin
  inherited Create;
  RequireClientCertificate := true; // public WAPT locations must opt out explicitly
end;

procedure TWaptRouteSettings.Configure;
var
  uri: TUri;
begin
  if (ReturnStatus <> 0) or (Redirect <> '') then
  begin
    if fServeFile then
      EHttpProxyServer.RaiseUtf8('Invalid serve-file return/redirect route for %', [Path]);
    // native proxy validates and dispatches terminal routes
  end
  else
  begin
    if Source = '' then
      EHttpProxyServer.RaiseUtf8('Missing WAPT source for %', [Path]);
    if ReverseProxy then
    begin
      // A configured backend is independent of the client-supplied Host header.
      if fServeFile or not uri.From(Source) or uri.Https or (uri.Layer <> nlTcp) or
         (uri.User <> '') or (uri.Password <> '') then
        EHttpProxyServer.RaiseUtf8('Invalid WAPT HTTP origin for %', [Path]);
      StreamFixedLength := true;
      if fForwardSslAuth then
        OnUpstreamRequest := ForwardIdentity;
    end
    else if fServeFile then
      OnRequest := SpecialRequest;
  end;
  OnAuthorize := AuthorizeRequest;
end;

constructor TWaptAcmeSettings.Create;
begin
  inherited Create;
  fRenewBeforeEndDays := 30;
  fRenewWaitForSeconds := 30;
end;

constructor TWaptProxySettings.Create;
begin
  fUrlSettingsClass := TWaptRouteSettings;
  inherited Create;
end;

procedure TWaptProxySettings.LoadVirtualHosts(const FileName: TFileName);
var
  config: TFileName;
begin
  config := ExpandFileName(FileName);
  inherited LoadVirtualHosts(config);
  if fAcme.KeyStoreFolder <> '' then
  begin
    if not IsExpandedPath(fAcme.KeyStoreFolder) then
      fAcme.KeyStoreFolder := ExtractPath(config) + fAcme.KeyStoreFolder;
    fAcme.KeyStoreFolder := ExpandFileName(fAcme.KeyStoreFolder);
  end;
end;

function TWaptProxySettings.LoadUrlSettings(One: THttpProxyUrlSettings;
  const Json: RawUtf8): boolean;
begin
  result := inherited LoadUrlSettings(One, Json) and not One.Disabled;
  if result then
    TWaptRouteSettings(One).Configure;
end;

procedure TWaptProxyServer.SetServer(var Options: THttpServerOptions);
begin
  inherited SetServer(Options);
  // Archive routes use a 60-second inactivity window, including Socket.IO.
  Server.ServerKeepAliveTimeOut := 60000;
end;

{$ifdef USE_OPENSSL}
function TWaptProxyServer.AcmeHostIndex(Client: TAcmeLetsEncryptClient): integer;
var
  i, j: integer;
  host: THttpProxyVirtualHost;
  samecert, samekey: boolean;
begin
  result := -1;
  for i := 0 to high(Settings.Hosts) do
  begin
    host := Settings.Hosts[i];
    samecert := AnsiCompareFileName(ExpandFileName(host.CertificateFile),
      Client.CertificateFile) = 0;
    samekey := AnsiCompareFileName(ExpandFileName(host.PrivateKeyFile),
      Client.PrivateKeyFile) = 0;
    if not (samecert or samekey) then
      continue;
    if not (samecert and samekey) or (result >= 0) then
      EHttpProxyServer.RaiseUtf8('ACME certificate and key must belong to one WAPT host: %',
        [Client.CertificateFile]);
    result := i;
  end;
  if result < 0 then
    EHttpProxyServer.RaiseUtf8('ACME certificate and key do not match any WAPT host: %',
      [Client.CertificateFile]);
  host := Settings.Hosts[result];
  if length(host.Names) <> length(Client.Subject) then
    EHttpProxyServer.RaiseUtf8('ACME subjects must match the host names for %',
      [Client.CertificateFile]);
  for j := 0 to high(host.Names) do
    if not Client.MatchAny(host.Names[j]) then
      EHttpProxyServer.RaiseUtf8('ACME subjects must match the host names for %',
        [Client.CertificateFile]);
end;

procedure TWaptProxyServer.AcmeCertificateRenewed(Client: TAcmeLetsEncryptClient);
begin
  // ReloadHostCertificate builds a full new credential with the same client CA
  // settings. The HTTPS server joins this renewal worker before Stop clears it.
  ReloadHostCertificate(AcmeHostIndex(Client));
end;
{$endif USE_OPENSSL}

procedure TWaptProxyServer.AfterServerStarted;
var
  config: TWaptAcmeSettings;
  {$ifdef USE_OPENSSL}
  acme: TAcmeLetsEncryptServer;
  i, host: integer;
  {$endif USE_OPENSSL}
begin
  inherited AfterServerStarted;
  config := TWaptProxySettings(Settings).Acme;
  if config.KeyStoreFolder = '' then
    exit;
  {$ifdef USE_OPENSSL}
  if @NewNetTls <> @NewOpenSslNetTls then
    EHttpProxyServer.RaiseU('WAPT ACME requires OpenSSL TLS');
  if config.RenewWaitForSeconds <= 0 then
    EHttpProxyServer.RaiseU('ACME renew-wait-for-seconds must be positive');
  acme := TAcmeLetsEncryptServer.CreateAsync(Server, config.KeyStoreFolder,
    config.HttpPort, config.DirectoryUrl, config.KeyAlgo,
    config.PrivateKeyPassword, AcmeCertificateRenewed);
  acme.RenewBeforeEndDays := 0;
  acme.RenewWaitForSeconds := config.RenewWaitForSeconds;
  acme.LoadFromKeyStoreFolder;
  if acme.Client = nil then
    EHttpProxyServer.RaiseU('No ACME domain definitions were loaded');
  for i := 0 to high(acme.Client) do
  begin
    host := AcmeHostIndex(acme.Client[i]);
    if Settings.Hosts[host].PrivateKeyPassword <> config.PrivateKeyPassword then
      EHttpProxyServer.RaiseUtf8('ACME and WAPT private key passwords differ for %',
        [acme.Client[i].PrivateKeyFile]);
  end;
  acme.RenewBeforeEndDays := config.RenewBeforeEndDays;
  {$else}
  EHttpProxyServer.RaiseU('WAPT ACME requires OpenSSL TLS');
  {$endif USE_OPENSSL}
end;

initialization
  // Application-level JSON naming policy, including inherited properties,
  // nested cache settings and enum/set identifiers.
  Rtti.ByClass[TWaptProxySettings].Props.NameChangeCase(scKebabCase, true, true);
  Rtti.ByClass[THttpProxyVirtualHost].Props.NameChangeCase(scKebabCase, true, true);
  Rtti.ByClass[TWaptRouteSettings].Props.NameChangeCase(scKebabCase, true, true);

end.
