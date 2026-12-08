/// WAPT location configuration for the native mORMot HTTP reverse proxy
unit waptproxy;

interface

{$I ..\..\src\mormot.defines.inc}

uses
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.search,
  mormot.net.http,
  mormot.net.server,
  mormot.net.proxy;

type
  /// application settings added to the native proxy's routing and ACL settings
  TWaptRouteSettings = class(THttpProxyUrlSettings)
  protected
    fReturnStatus: integer;
    fMaxRequestBytes: Int64;
    fServeFile: boolean;
    fForwardSslAuth, fWebSocket, fAllowRange: boolean;
    fResponseHeaders: variant;
    fAdditionalResponseHeaders: RawUtf8; // validated CRLF-separated header lines
    function AuthorizeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure ForwardIdentity(Ctxt: THttpServerRequest; var Headers: RawUtf8);
    procedure ApplyResponseHeaders(const Method, Url: RawUtf8; Status: integer;
      var Headers: RawUtf8);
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
    property MaxRequestBytes: Int64 read fMaxRequestBytes write fMaxRequestBytes;
    property ReturnStatus: integer read fReturnStatus write fReturnStatus;
    property ResponseHeaders: variant read fResponseHeaders write fResponseHeaders;
  end;

  TWaptProxySettings = class(THttpProxyServerSettings)
  protected
    function LoadUrlSettings(One: THttpProxyUrlSettings;
      const Json: RawUtf8): boolean; override;
  public
    constructor Create; override;
    /// load the JSON route array for the WAPT frontend
    procedure LoadRoutes(const FileName: TFileName);
  end;

  TWaptProxyServer = class(THttpProxyServer)
  protected
    procedure SetServer(var Options: THttpServerOptions); override;
    function OnExecute(Ctxt: THttpServerRequestAbstract): cardinal; override;
  end;

implementation

uses
  variants,
  mormot.core.text,
  mormot.core.unicode,
  mormot.core.rtti,
  mormot.core.variants,
  mormot.crypt.core,
  mormot.net.sock,
  mormot.net.async
  {$ifdef USE_OPENSSL}
  , mormot.lib.openssl11
  {$endif USE_OPENSSL}
  ;

procedure AddHeaders(var Dest: RawUtf8; const Headers: RawUtf8);
begin
  if Headers <> '' then
  begin
    if Dest <> '' then
      Append(Dest, #13#10);
    Append(Dest, Headers);
  end;
end;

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
  addr: TNetAddr;
  ip, subject: RawUtf8;
  cert: RawByteString;
begin
  // The native proxy has already removed client-supplied identity headers.
  front := THttpAsyncServerConnection(Ctxt.Connection);
  if front.Socket.GetPeer(addr) = nrOk then
  begin
    ip := addr.IP(false);
    if ip <> '' then
    begin
      AddHeaders(Headers, 'X-Real-IP: ' + ip);
      AddHeaders(Headers, 'X-Forwarded-For: ' + ip);
    end;
  end;
  if not (hsrSecured in Ctxt.ConnectionFlags) then
  begin
    AddHeaders(Headers, 'X-Forwarded-Proto: http');
    exit;
  end;
  AddHeaders(Headers, 'X-Forwarded-Proto: https');
  cert := front.VerifiedClientCertificate;
  if cert = '' then
    AddHeaders(Headers, 'X-Ssl-Authenticated: NONE')
  else
  begin
    subject := CertificateSubject(cert);
    AddHeaders(Headers, 'X-Ssl-Authenticated: SUCCESS');
    AddHeaders(Headers, 'X-Ssl-Client-Dn: ' + subject);
    // SHA-1 is the WAPT identifier. The TLS provider verifies the certificate.
    AddHeaders(Headers, 'X-Ssl-Client-Sha1: ' + Sha1(cert));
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
  if (fMaxRequestBytes > 0) and
     ((front.Http.ContentLength > fMaxRequestBytes) or
      (length(Ctxt.InContent) > fMaxRequestBytes)) then
    result := HTTP_PAYLOADTOOLARGE
  else if (hfConnectionUpgrade in front.Http.HeaderFlags) and
          (not fWebSocket or not PropNameEquals(
            front.Http.HeaderGetValue('UPGRADE'), 'websocket')) then
    result := HTTP_BADREQUEST
  else if not fAllowRange and (front.Http.HeaderGetValue('RANGE') <> '') then
    result := HTTP_NOTIMPLEMENTED;
end;

procedure TWaptRouteSettings.ApplyResponseHeaders(const Method, Url: RawUtf8;
  Status: integer; var Headers: RawUtf8);
begin
  AddHeaders(Headers, fAdditionalResponseHeaders);
end;

function TWaptRouteSettings.SpecialRequest(Ctxt: THttpServerRequestAbstract;
  const Uri: TUriMatchName; Met: TUriRouterMethod; Route: THttpProxyUrl): cardinal;
begin
  result := fReturnStatus;
  if result <> 0 then
    exit;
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
  fields: PDocVariantData;
  i, j: PtrInt;
  name, line, value: RawUtf8;
begin
  if fReturnStatus <> 0 then
  begin
    if (fReturnStatus < 400) or (fReturnStatus > 599) or
       ReverseProxy or fServeFile or (Source <> '') then
      EHttpProxyServer.RaiseUtf8('Invalid return-status route for %', [Path]);
    OnRequest := SpecialRequest; // no dummy Source is necessary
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

  // A JSON object is more natural than escaped CRLF-separated header lines.
  // Validate names and values before producing the internal HTTP representation.
  fAdditionalResponseHeaders := '';
  if not VarIsEmpty(fResponseHeaders) then
  begin
    if not _SafeObject(fResponseHeaders, fields) then
      EHttpProxyServer.RaiseUtf8('Expected response-headers object for %', [Path]);
    for i := 0 to fields^.Count - 1 do
    begin
      name := fields^.Names[i];
      if not VarIsStr(fields^.Values[i]) then
        EHttpProxyServer.RaiseUtf8('Expected string response header %', [name]);
      value := VariantToUtf8(fields^.Values[i]);
      line := name + ': ' + value;
      if (PosExChar(':', name) <> 0) or
         HasControlChars(pointer(line), length(line)) or
         (IdemPCharSep(pointer(line), 'CACHE-CONTROL:|PRAGMA:|STRICT-TRANSPORT-SECURITY:|' +
          'X-CONTENT-TYPE-OPTIONS:|CONTENT-SECURITY-POLICY:|REFERRER-POLICY:|' +
          'X-FRAME-OPTIONS:|PERMISSIONS-POLICY:|') < 0) then
        EHttpProxyServer.RaiseUtf8('Invalid WAPT response header for %', [Path]);
      for j := 0 to i - 1 do
        if PropNameEquals(name, fields^.Names[j]) then
          EHttpProxyServer.RaiseUtf8('Duplicate response header %', [name]);
      AddHeaders(fAdditionalResponseHeaders, line);
    end;
  end;
  if ReverseProxy and (fAdditionalResponseHeaders <> '') then
    OnDownstreamResponseHeaders := ApplyResponseHeaders;
  OnAuthorize := AuthorizeRequest;
end;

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
    TWaptRouteSettings(One).Configure;
end;

procedure TWaptProxySettings.LoadRoutes(const FileName: TFileName);
begin
  if AddFromFile(FileName) = 0 then
    EHttpProxyServer.RaiseUtf8('No enabled WAPT routes in %', [FileName]);
end;

procedure TWaptProxyServer.SetServer(var Options: THttpServerOptions);
begin
  inherited SetServer(Options);
  // Archive routes use a 60-second inactivity window, including Socket.IO.
  Server.ServerKeepAliveTimeOut := 60000;
end;

function TWaptProxyServer.OnExecute(Ctxt: THttpServerRequestAbstract): cardinal;
var
  route: THttpProxyUrl;
  settings: TWaptRouteSettings;
begin
  result := inherited OnExecute(Ctxt);
  route := Ctxt.RouteOpaque;
  if (result = 0) or (route = nil) or not (route.Settings is TWaptRouteSettings) then
    exit;
  settings := TWaptRouteSettings(route.Settings);
  if not settings.ReverseProxy and (settings.fAdditionalResponseHeaders <> '') then
    Ctxt.SetOutCustomHeader([settings.fAdditionalResponseHeaders]);
end;

initialization
  // Application-level JSON naming policy, including inherited properties,
  // nested cache settings and enum/set identifiers.
  Rtti.ByClass[TWaptRouteSettings].Props.NameChangeCase(scKebabCase, true, true);

end.
