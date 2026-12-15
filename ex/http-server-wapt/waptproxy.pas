/// WAPT location configuration for the native mORMot HTTP reverse proxy
unit waptproxy;

interface

{$I ..\..\src\mormot.defines.inc}

uses
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.rtti,
  mormot.core.log,
  mormot.core.search,
  mormot.crypt.core,
  mormot.net.sock,
  mormot.net.http,
  mormot.net.server,
  mormot.net.async,
  mormot.net.proxy,
  mormot.net.acme;

type
  TWaptRuntimeLogSettings = class(TSynPersistent)
  protected
    fLevel: TAppLogLevel;
    fDestFolder: TFileName;
  public
    procedure Apply;
  published
    property Level: TAppLogLevel
      read fLevel write fLevel;
    property DestFolder: TFileName
      read fDestFolder write fDestFolder;
  end;

  TWaptTelemetrySettings = class(TSynPersistent)
  protected
    fCsv, fJson: boolean;
    fDestFolder: TFileName;
  published
    property Csv: boolean
      read fCsv write fCsv;
    property Json: boolean
      read fJson write fJson;
    property DestFolder: TFileName
      read fDestFolder write fDestFolder;
  end;

  /// application settings added to the native proxy's routing and ACL settings
  TWaptRouteSettings = class(THttpProxyUrlSettings)
  protected
    fServeFile: boolean;
    fForwardSslAuth, fWebSocket, fAllowRange: boolean;
    function AuthorizeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure ForwardIdentity(Ctxt: THttpServerRequest; var Headers: RawUtf8);
    function SpecialRequest(Ctxt: THttpServerRequestAbstract;
      const {%H-}Uri: TUriMatchName; Met: TUriRouterMethod; {%H-}Route: THttpProxyUrl): cardinal;
    procedure Configure;
  public
    constructor Create; override;
  published
    property ServeFile: boolean
      read fServeFile write fServeFile;
    property ForwardSslAuth: boolean
      read fForwardSslAuth write fForwardSslAuth;
    property Websocket: boolean
      read fWebSocket write fWebSocket;
    property AllowRange: boolean
      read fAllowRange write fAllowRange;
  end;

  TWaptProxySettings = class(TAcmeHttpProxySettings)
  protected
    fRuntimeLog: TWaptRuntimeLogSettings;
    fTelemetry: TWaptTelemetrySettings;
    function LoadUrlSettings(One: THttpProxyUrlSettings;
      const Json: RawUtf8): boolean; override;
  public
    constructor Create; override;
  published
    property RuntimeLog: TWaptRuntimeLogSettings
      read fRuntimeLog write fRuntimeLog;
    property Telemetry: TWaptTelemetrySettings
      read fTelemetry write fTelemetry;
  end;

  TWaptProxyServer = class(TAcmeHttpProxyServer)
  protected
    procedure SetServer(var Options: THttpServerOptions); override;
  end;


implementation


{ TWaptRuntimeLogSettings }

procedure TWaptRuntimeLogSettings.Apply;
var
  folder: TFileName;
  log: TSynLogFamily;
  levels: TSynLogLevels;
begin
  if (self = nil) or (fLevel = aplNone) then
    exit;
  folder := fDestFolder;
  if folder = '' then
    folder := GetSystemPath(spLog);
  folder := EnsureDirectoryExists(folder, EHttpProxyServer);
  if not IsDirectoryWritable(folder, [idwExcludeWinSys]) then
    EHttpProxyServer.RaiseUtf8('Read-only runtime-log folder %', [folder]);
  log := TSynLog.Family;
  log.DestinationPath := folder;
  log.RotateFileSizeKB := 10240;
  log.RotateFileCount := 4;
  // This family is also used by the framework. Keep wire traces and exception
  // dumps off, even at the debug setting.
  levels := LOG_APP[fLevel];
  if fLevel >= aplInfo then
    include(levels, sllNewRun);
  log.Level := levels;
end;


{ TWaptRouteSettings }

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
  cert := front.VerifiedClientCertificate(@subject);
  if cert = '' then
    AppendLine(Headers, ['X-Ssl-Authenticated: NONE'], #13#10)
  else
  begin
    // Never assert SUCCESS if the cached verified identity cannot be formatted.
    if (subject = '') or
       HasControlChars(pointer(subject), length(subject)) then
      EHttpProxyServer.RaiseUtf8('Unable to format the verified client subject', []);
    // SHA-1 is the WAPT identifier. The TLS provider verifies the certificate.
    AppendLine(Headers, ['X-Ssl-Authenticated: SUCCESS'#13#10 +
      'X-Ssl-Client-Dn: ', subject, #13#10'X-Ssl-Client-Sha1: ', Sha1(cert)], #13#10);
  end;
end;

function TWaptRouteSettings.AuthorizeRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  front: THttpAsyncServerConnection;
  len: PtrInt;
begin
  result := HTTP_SUCCESS;
  if not ReverseProxy then
    exit;
  front := (Ctxt as THttpServerRequest).Connection as THttpAsyncServerConnection;
  if (hfConnectionUpgrade in front.Http.HeaderFlags) and
     (not fWebSocket or
      not PropNameEquals(front.Http.Upgrade, 'websocket')) then
    result := HTTP_BADREQUEST
  else if not fAllowRange and
          (FindNameValuePointer(pointer(Ctxt.InHeaders), 'RANGE:', len) <> nil) and
          (len <> 0) then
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
  ConnectionAffinity := true;
end;

procedure TWaptRouteSettings.Configure;
var
  uri: TUri;
begin
  if not ReverseProxy then
    ConnectionAffinity := false;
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
      if fServeFile or
         not uri.From(Source) or
         uri.Https or
         (uri.Layer <> nlTcp) or
         (uri.User <> '') or
         (uri.Password <> '') then
        EHttpProxyServer.RaiseUtf8('Invalid WAPT HTTP origin for %', [Path]);
      RequestCallbacksHeadersOnly := true;
      if fForwardSslAuth then
        OnUpstreamRequest := ForwardIdentity;
    end
    else if fServeFile then
      OnRequest := SpecialRequest;
  end;
  OnAuthorize := AuthorizeRequest;
end;


{ TWaptProxySettings }

constructor TWaptProxySettings.Create;
begin
  fUrlSettingsClass := TWaptRouteSettings;
  inherited Create;
end;

function TWaptProxySettings.LoadUrlSettings(One: THttpProxyUrlSettings;
  const Json: RawUtf8): boolean;
begin
  result := inherited LoadUrlSettings(One, Json) and not One.Disabled;
  if result then
    (One as TWaptRouteSettings).Configure;
end;


{ TWaptProxyServer }

procedure TWaptProxyServer.SetServer(var Options: THttpServerOptions);
var
  config: TWaptProxySettings;
  telemetry: TWaptTelemetrySettings;
begin
  config := fSettings as TWaptProxySettings;
  // Keep runtime tracing independent from the raw HTTP frame logger.
  exclude(Options, hsoLogVerbose);
  if (config.RuntimeLog <> nil) and
     (config.RuntimeLog.Level = aplDebug) then
    include(Options, hsoAuditLog);
  telemetry := config.Telemetry;
  if telemetry <> nil then
  begin
    if telemetry.Csv then
      include(Options, hsoTelemetryCsv);
    if telemetry.Json then
      include(Options, hsoTelemetryJson);
  end;
  inherited SetServer(Options);
  if (telemetry <> nil) and
     (telemetry.DestFolder <> '') and
     (Server.Analyzer <> nil) then
    Server.Analyzer.DestFolder := telemetry.DestFolder;
  // HTTP keep-alive and reverse-proxy exchange inactivity timeout, not the relay
  Server.ServerKeepAliveTimeOut := 60000;
end;

initialization
  // Application-level JSON naming policy, including inherited properties,
  // nested cache settings and enum/set identifiers.
  Rtti.ByClass[TWaptProxySettings].Props.NameChangeCase(scKebabCase, true, true);
  Rtti.ByClass[THttpProxyVirtualHost].Props.NameChangeCase(scKebabCase, true, true);
  Rtti.ByClass[TWaptRouteSettings].Props.NameChangeCase(scKebabCase, true, true);

end.
