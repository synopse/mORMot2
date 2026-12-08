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
  TWaptLocationKind = (wlSegment, wlExact, wlPrefix, wlPrefixNoGlob, wlGlob, wlGlobI);

  /// application settings added to the native proxy's routing and ACL settings
  TWaptRouteSettings = class(THttpProxyUrlSettings)
  protected
    fLocationMatch: RawUtf8;
    fLocationPatterns: TRawUtf8DynArray;
    fLocationOrder, fReturnStatus: integer;
    fMaxRequestBytes: Int64;
    fReverseProxy, fStaticRoot, fExactMatch, fServeFile: boolean;
    fForwardSslAuth, fWebSocket, fAllowRange: boolean;
    fAdditionalResponseHeaders: RawUtf8;
    fKind: TWaptLocationKind;
    function AuthorizeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure ForwardIdentity(Ctxt: THttpServerRequest; var Headers: RawUtf8);
    procedure ResponseHeaders(const Method, Url: RawUtf8; Status: integer;
      var Headers: RawUtf8);
    function SpecialRequest(Ctxt: THttpServerRequestAbstract;
      const Uri: TUriMatchName; Met: TUriRouterMethod; Route: THttpProxyUrl): cardinal;
    procedure Configure;
  public
    constructor Create; override;
  published
    property LocationMatch: RawUtf8 read fLocationMatch write fLocationMatch;
    property LocationPatterns: TRawUtf8DynArray
      read fLocationPatterns write fLocationPatterns;
    property LocationOrder: integer read fLocationOrder write fLocationOrder;
    property ReverseProxy: boolean read fReverseProxy write fReverseProxy;
    property StaticRoot: boolean read fStaticRoot write fStaticRoot;
    property ExactMatch: boolean read fExactMatch write fExactMatch;
    property ServeFile: boolean read fServeFile write fServeFile;
    property ForwardSslAuth: boolean read fForwardSslAuth write fForwardSslAuth;
    property WebSocket: boolean read fWebSocket write fWebSocket;
    property AllowRange: boolean read fAllowRange write fAllowRange;
    property MaxRequestBytes: Int64 read fMaxRequestBytes write fMaxRequestBytes;
    property ReturnStatus: integer read fReturnStatus write fReturnStatus;
    property AdditionalResponseHeaders: RawUtf8
      read fAdditionalResponseHeaders write fAdditionalResponseHeaders;
  end;

  TWaptProxySettings = class(THttpProxyServerSettings)
  public
    constructor Create; override;
    /// load the single JSON route array from the WAPT migration configuration
    procedure LoadRoutes(const FileName: TFileName);
  end;

  /// compiled WAPT location with a native router for request execution
  TWaptLocation = class
  public
    Settings: TWaptRouteSettings;
    Path: RawUtf8;
    Matcher: TMatchs;
    Router: TUriRouter;
    destructor Destroy; override;
  end;

  TWaptProxyServer = class(THttpProxyServer)
  protected
    fLocations: array of TWaptLocation;
    procedure BuildRoutes(Router: TUriRouter); override;
    procedure SetServer(var Options: THttpServerOptions); override;
    function OnEarlyRequest(Ctxt: THttpServerRequestAbstract): cardinal; override;
    function DispatchRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    function DispatchEarly(Ctxt: THttpServerRequestAbstract): cardinal;
    function Dispatch(Ctxt: THttpServerRequestAbstract; Early: boolean): cardinal;
    function SelectLocation(const Path: RawUtf8; Met: TUriRouterMethod): TWaptLocation;
  public
    destructor Destroy; override;
  end;

implementation

uses
  mormot.core.text,
  mormot.core.unicode,
  mormot.core.buffers,
  mormot.core.json,
  mormot.core.variants,
  mormot.crypt.core,
  mormot.net.sock,
  mormot.net.async
  {$ifdef USE_OPENSSL}
  , mormot.lib.openssl11
  {$endif USE_OPENSSL}
  ;

const
  ALL_METHODS: TUriRouterMethods = [low(TUriRouterMethod) .. high(TUriRouterMethod)];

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
  if not fReverseProxy then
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

procedure TWaptRouteSettings.ResponseHeaders(const Method, Url: RawUtf8;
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
  p, colon: PUtf8Char;
  line, pattern, headers: RawUtf8;
  i: PtrInt;
begin
  if fLocationMatch = '' then
    if fExactMatch then
      fKind := wlExact
    else
      fKind := wlSegment
  else if fLocationMatch = 'exact' then
    fKind := wlExact
  else if fLocationMatch = 'prefix' then
    fKind := wlPrefix
  else if fLocationMatch = 'prefix-no-regex' then
    fKind := wlPrefixNoGlob
  else if fLocationMatch = 'glob' then
    fKind := wlGlob
  else if fLocationMatch = 'glob-i' then
    fKind := wlGlobI
  else
    EHttpProxyServer.RaiseUtf8('Unsupported WAPT location kind % for %',
      [fLocationMatch, Url]);

  if fKind in [wlGlob, wlGlobI] then
  begin
    if (fLocationOrder <= 0) or (fLocationPatterns = nil) then
      EHttpProxyServer.RaiseUtf8('Missing WAPT glob pattern or order for %', [Url]);
    for pattern in fLocationPatterns do
    begin
      if (pattern = '') or (pattern[1] <> '/') then
        EHttpProxyServer.RaiseUtf8('Invalid WAPT glob %', [pattern]);
      for i := 1 to length(pattern) do
        if not (pattern[i] in ['a'..'z', 'A'..'Z', '0'..'9', '/', '.', '_', '-',
                               '~', '*', '?']) then
          EHttpProxyServer.RaiseUtf8('Invalid WAPT glob %', [pattern]);
    end;
  end;

  if Source = '' then
    EHttpProxyServer.RaiseUtf8('Missing WAPT source for %', [Url]);
  if fReverseProxy then
  begin
    // A configured backend is independent of the client-supplied Host header.
    if not uri.From(Source) or uri.Https or (uri.Layer <> nlTcp) or
       (uri.User <> '') or (uri.Password <> '') or
       ((fKind in [wlGlob, wlGlobI]) and not PreservePath) then
      EHttpProxyServer.RaiseUtf8('Invalid WAPT HTTP origin for %', [Url]);
    fAsyncProxy := true;
    StreamFixedLength := true;
    if fForwardSslAuth then
      OnUpstreamRequest := ForwardIdentity;
  end
  else if (fReturnStatus <> 0) or fServeFile then
  begin
    if (fReturnStatus <> 0) and
       ((fReturnStatus < 400) or (fReturnStatus > 599)) then
      EHttpProxyServer.RaiseUtf8('Invalid WAPT return status for %', [Url]);
    OnRequest := SpecialRequest;
  end;

  // Preserve the supplied end-to-end response policy, excluding framing.
  p := pointer(fAdditionalResponseHeaders);
  while (p <> nil) and (p^ <> #0) do
  begin
    line := GetNextItem(p, #10);
    if (line <> '') and (line[length(line)] = #13) then
      SetLength(line, length(line) - 1);
    colon := PosChar(pointer(line), ':');
    if (colon = nil) or HasControlChars(pointer(line), length(line)) or
       (IdemPCharSep(pointer(line), 'CACHE-CONTROL:|PRAGMA:|STRICT-TRANSPORT-SECURITY:|' +
        'X-CONTENT-TYPE-OPTIONS:|CONTENT-SECURITY-POLICY:|REFERRER-POLICY:|' +
        'X-FRAME-OPTIONS:|PERMISSIONS-POLICY:|') < 0) then
      EHttpProxyServer.RaiseUtf8('Invalid WAPT response header for %', [Url]);
    AddHeaders(headers, line);
  end;
  fAdditionalResponseHeaders := headers;
  if fReverseProxy and (headers <> '') then
    OnDownstreamResponseHeaders := ResponseHeaders;
  // Install even for public routes so selection/validation also runs at headers.
  OnAuthorize := AuthorizeRequest;
end;

constructor TWaptProxySettings.Create;
begin
  fUrlSettingsClass := TWaptRouteSettings;
  inherited Create;
end;

procedure TWaptProxySettings.LoadRoutes(const FileName: TFileName);
var
  json, item: RawUtf8;
  p, e: PUtf8Char;
  route: TWaptRouteSettings;
  fields: TDocVariantData;
  i, saved, entry: PtrInt;
begin
  json := RawUtf8FromFile(FileName);
  p := pointer(json);
  if p <> nil then
    p := GotoNextNotSpace(p);
  if (p = nil) or (p^ <> '[') or not IsValidJson(json, true) then
    EHttpProxyServer.RaiseUtf8('Expected a WAPT JSON route array in %', [FileName]);
  saved := length(fUrl);
  entry := 0;
  try
    p := GotoNextNotSpace(p + 1);
    while p^ <> ']' do
    begin
      inc(entry);
      if p^ <> '{' then
        EHttpProxyServer.RaiseUtf8('Expected a WAPT route object in %', [FileName]);
      e := GotoEndJsonItemStrict(p);
      if e = nil then
        EHttpProxyServer.RaiseUtf8('Invalid WAPT route object in %', [FileName]);
      FastSetString(item, p, e);
      if not fields.InitJson(item, JSON_FAST) then
        EHttpProxyServer.RaiseUtf8('Invalid WAPT route object in %', [FileName]);
      // Recognize the archive's legacy transport metadata. Keep strict parsing
      // for route and ACL fields so a misspelled policy fails at startup.
      fields.Delete(['ProxyTimeoutMS', 'StreamRequest', 'StreamResponse',
        'MaxResponseBytes', 'WebSocketIdleSec', 'SpoolDirectory', 'NginxServerName']);
      route := TWaptRouteSettings(CreateUrlSettings);
      try
        if not ObjectLoadJson(route, fields.ToJson) then
          EHttpProxyServer.RaiseUtf8('Invalid WAPT route settings in % at entry %',
            [FileName, entry]);
        if not route.Disabled then
        begin
          route.Configure;
          AddUrl(route);
          route := nil;
        end;
      finally
        route.Free;
      end;
      p := e; // strict parser stopped at the comma or array terminator
      if p^ <> ']' then
        p := GotoNextNotSpace(p + 1);
    end;
    if length(fUrl) = saved then
      EHttpProxyServer.RaiseUtf8('No enabled WAPT routes in %', [FileName]);
  except
    for i := saved to high(fUrl) do
      fUrl[i].Free;
    SetLength(fUrl, saved);
    raise;
  end;
end;

function NormalizeWaptPath(const Target: RawUtf8; out Path: RawUtf8): boolean;
var
  p, e: PUtf8Char;
  decoded: AnsiChar;
  len: PtrInt;
  escaped: boolean;
begin
  result := false;
  if (Target = '') or (Target[1] <> '/') or
     HasControlChars(pointer(Target), length(Target)) or
     (PosExChar(' ', Target) <> 0) or (PosExChar('#', Target) <> 0) or
     (PosExChar('\', Target) <> 0) then
    exit;
  p := pointer(Target);
  e := PosChar(p, '?');
  if e = nil then
    e := p + length(Target);
  len := e - p;
  escaped := false;
  while p < e do
  begin
    case p^ of
      ';':
        exit;
      '%':
        begin
          if (e - p < 3) or
             not HexToChar(p + 1, @decoded) or
             (decoded in [#0..#31, #127, '.', '/', '\', '%', '?', '#', ';']) then
            exit;
          escaped := true;
          inc(p, 2);
        end;
    end;
    inc(p);
  end;
  if escaped then
    UrlDecodeVar(pointer(Target), len, Path, '+')
  else if len = length(Target) then
    Path := Target
  else
    FastSetString(Path, pointer(Target), len);
  len := length(Path);
  result := (PosEx('//', Path) = 0) and
            (PosEx('/./', Path) = 0) and (PosEx('/../', Path) = 0) and
            (copy(Path, len - 1, 2) <> '/.') and
            (copy(Path, len - 2, 3) <> '/..');
end;

destructor TWaptLocation.Destroy;
begin
  Router.Free;
  Matcher.Free;
  inherited Destroy;
end;

destructor TWaptProxyServer.Destroy;
begin
  Stop; // wait for route callbacks before releasing the locations
  ObjArrayClear(fLocations);
  inherited Destroy;
end;

procedure TWaptProxyServer.SetServer(var Options: THttpServerOptions);
begin
  inherited SetServer(Options);
  // Archive routes use a 60-second inactivity window, including Socket.IO.
  Server.ServerKeepAliveTimeOut := 60000;
end;

procedure TWaptProxyServer.BuildRoutes(Router: TUriRouter);
var
  route: THttpProxyUrl;
  loc, other: TWaptLocation;
  path: RawUtf8;
  full: boolean;
  i: PtrInt;
begin
  ObjArrayClear(fLocations);
  for route in Url do
  begin
    loc := TWaptLocation.Create;
    try
      loc.Settings := TWaptRouteSettings(route.Settings);
      with loc.Settings do
      begin
        if route.Source = hpsUndefined then
          EHttpProxyServer.RaiseUtf8('Unusable WAPT source % for %', [Source, Url]);
        if fKind in [wlGlob, wlGlobI] then
          loc.Matcher := TMatchs.Create(LocationPatterns, fKind = wlGlobI)
        else
        begin
          loc.Path := Url;
          if (loc.Path = '') or (loc.Path[1] <> '/') then
            insert('/', loc.Path, 1);
        end;
        if fKind = wlSegment then
          while (length(loc.Path) > 1) and (loc.Path[length(loc.Path)] = '/') do
            SetLength(loc.Path, length(loc.Path) - 1);
        for other in fLocations do
          if ((loc.Matcher <> nil) and (other.Matcher <> nil) and
              (LocationOrder = other.Settings.LocationOrder)) or
             ((loc.Matcher = nil) and (other.Matcher = nil) and
              (loc.Path = other.Path) and
              ((fKind = wlExact) = (other.Settings.fKind = wlExact))) then
            EHttpProxyServer.RaiseUtf8('Duplicate WAPT location or order for %', [Url]);
        full := (loc.Matcher <> nil) or StaticRoot or PreservePath or
                (route.Source = hpsEvent);
      end;
      loc.Router := TUriRouter.Create(TUriTreeNode);
      path := loc.Path;
      if full then
        path := '';
      while (path <> '') and (path[length(path)] = '/') do
        SetLength(path, length(path) - 1);
      if path <> '' then
        loc.Router.Run(ALL_METHODS, path, OnExecute, route);
      loc.Router.Run(ALL_METHODS, path + '/', OnExecute, route);
      loc.Router.Run(ALL_METHODS, path + '/*', OnExecute, route);
      // The first glob in configuration order wins.
      PtrArrayAdd(fLocations, loc);
      i := high(fLocations);
      while (i > 0) and
            (fLocations[i - 1].Settings.LocationOrder > loc.Settings.LocationOrder) do
      begin
        fLocations[i] := fLocations[i - 1];
        dec(i);
      end;
      fLocations[i] := loc;
      loc := nil;
    finally
      loc.Free;
    end;
  end;
  Router.Run(ALL_METHODS, '/', DispatchRequest);
  Router.Run(ALL_METHODS, '/*', DispatchRequest);
end;

function TWaptProxyServer.SelectLocation(const Path: RawUtf8;
  Met: TUriRouterMethod): TWaptLocation;
var
  loc, prefix: TWaptLocation;
  prefixlen: PtrInt;
begin
  prefix := nil;
  for loc in fLocations do
    case loc.Settings.fKind of
      wlExact:
        if Path = loc.Path then
        begin
          result := loc;
          exit;
        end;
      wlPrefix, wlPrefixNoGlob, wlSegment:
        begin
          prefixlen := length(loc.Path);
          if (length(Path) >= prefixlen) and
             ((prefix = nil) or (prefixlen > length(prefix.Path))) and
             CompareMem(pointer(Path), pointer(loc.Path), prefixlen) and
             ((loc.Settings.fKind <> wlSegment) or
              ((Met in loc.Settings.Methods) and
               ((loc.Path = '/') or (length(Path) = prefixlen) or
                (Path[prefixlen + 1] = '/')))) then
            prefix := loc;
        end;
    end;
  result := prefix;
  if (prefix <> nil) and (prefix.Settings.fKind = wlPrefixNoGlob) then
    exit;
  for loc in fLocations do
    if (loc.Matcher <> nil) and (loc.Matcher.Match(Path) >= 0) then
    begin
      result := loc;
      exit;
    end;
end;

function TWaptProxyServer.Dispatch(Ctxt: THttpServerRequestAbstract;
  Early: boolean): cardinal;
var
  path: RawUtf8;
  met: TUriRouterMethod;
  loc: TWaptLocation;
begin
  result := HTTP_BADREQUEST;
  if not NormalizeWaptPath(Ctxt.Url, path) then
    exit;
  result := HTTP_NOTALLOWED;
  if not UriMethod(Ctxt.Method, met) then
    exit;
  result := HTTP_NOTFOUND;
  loc := SelectLocation(path, met);
  if loc = nil then
    exit;
  result := HTTP_NOTALLOWED;
  if not (met in loc.Settings.Methods) then
    exit;
  if Early then
    result := loc.Router.Process(Ctxt, OnExecute, OnEarlyExecute)
  else
  begin
    result := loc.Router.Process(Ctxt);
    if result = 0 then
      result := HTTP_NOTFOUND
    else if not loc.Settings.ReverseProxy and
            (loc.Settings.AdditionalResponseHeaders <> '') then
      Ctxt.SetOutCustomHeader([loc.Settings.AdditionalResponseHeaders]);
  end;
end;

function TWaptProxyServer.DispatchEarly(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := Dispatch(Ctxt, true);
end;

function TWaptProxyServer.DispatchRequest(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := Dispatch(Ctxt, false);
end;

function TWaptProxyServer.OnEarlyRequest(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := Server.Router.Process(Ctxt, DispatchRequest, DispatchEarly);
end;

end.
