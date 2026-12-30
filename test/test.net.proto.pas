/// regression tests for Several Network Protocols
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.net.proto;

interface

{$I ..\src\mormot.defines.inc}

{$ifdef OSWINDOWS}
{$ifdef USE_OPENSSL}
  {$define SCHANNEL_VERIFY}
{$endif USE_OPENSSL}
{$endif OSWINDOWS}


uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.os.security,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.core.interfaces,
  mormot.core.data,
  mormot.core.variants,
  mormot.core.json,
  mormot.core.fmt,
  mormot.core.log,
  mormot.core.test,
  mormot.core.perf,
  mormot.core.threads,
  mormot.core.search,
  mormot.core.zip,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.crypt.factory,
  mormot.crypt.x509,
  mormot.net.tftp.client,
  mormot.net.tftp.server,
  {$ifdef OSPOSIX}
  mormot.lib.curl, // client code for TFTP server validation
  {$endif OSPOSIX}
  {$ifdef OSLINUX}
  {$ifdef FPC}
  baseunix, // fpioctl(TIOCOUTQ) and SO_LINGER in DoHttpAsyncChunkedClose
  termio,
  sockets,
  {$endif FPC}
  {$endif OSLINUX}
  mormot.net.sock,
  mormot.net.http,
  {$ifdef USEWININET}
  mormot.lib.winhttp,
  {$endif USEWININET}
  {$ifdef USE_OPENSSL}
  mormot.lib.openssl11,
  {$endif USE_OPENSSL}
  mormot.net.acme,
  {$ifdef OSWINDOWS}
  mormot.lib.sspi,
  {$endif OSWINDOWS}
  {$ifdef SCHANNEL_VERIFY}
  mormot.crypt.openssl,
  mormot.crypt.win,
  {$endif SCHANNEL_VERIFY}
  mormot.net.client,
  mormot.net.server,
  {$ifdef USEHTTPSYS}
  mormot.net.server.win,
  {$endif USEHTTPSYS}
  mormot.net.peercache,
  mormot.net.async,
  mormot.net.proxy,
  mormot.net.ws.core,
  mormot.net.ws.client,
  mormot.net.ws.server,
  mormot.net.ws.async,
  mormot.net.openapi,
  mormot.net.ldap,
  mormot.net.dns,
  mormot.net.dhcp,
  mormot.net.rtsphttp,
  mormot.net.tunnel,
  mormot.soa.core,
  mormot.rest.core,
  mormot.rest.server,
  mormot.rest.memserver,
  mormot.rest.http.server,
  mormot.rest.http.client;

const
  SYNOPSE_IP = '82.67.73.95'; // the mormot's home in the French mountains :)

type
  /// this test case will validate several low-level protocols
  TNetworkProtocols = class(TSynTestCase)
  protected
    safe: TLightLock;
    fHeartbeatClosed, fHeartbeatPings: integer;
    TempDir: TFileName;
    // for DNSAndLDAP
    synopsednsip: RawUtf8;
    hasinternet: boolean;
    // for _THttpPeerCache
    peercacheopt: THttpRequestExtendedOptions;
    peercachedirect: THttpPeerCache;
    // for _TUriTree
    reqone, reqtwo: RawUtf8;
    reqthree: boolean;
    reqfour: Int64;
    // for FileRange
    rangefile, rangesmall: TFileName;
    // for HttpProxyServer
    proxysmall, proxybig, proxyfresh: RawByteString;
    proxyfreshmod: RawUtf8;
    proxyget, proxyhead, proxyevent: integer;
    // for HttpFastCgi
    fcgibig: RawByteString;
    fcgirequests: integer;
    // for HttpAsyncClient
    asyncstates: TOnHttpClientStates;
    asyncstatus: integer;
    asyncfinished, asyncfailed, asyncfirstread: integer;
    asyncbody: RawByteString;
    // for OutStream
    outdata: RawByteString;
    outjson: TRawUtf8DynArray;
    outkept: TRawByteStringStream; // supplied with aOwned=false
    outresume: RawByteString; // small content downloaded by WGet()
    outdropped: boolean;
    // for BodyDownload
    bodyfile: TFileName;
    bodytype: RawUtf8;
    bodystreamed, bodyhash: cardinal;
    bodyseq: integer;
    bodyeventlen: Int64;
    // for AsyncShutdown
    shutdownsrv: THttpAsyncServer;
    shutdownslow, shutdownrequests: integer;
    // for HttpClientRetry
    retryrequests: integer;
    // for AcceptPending (not on IOCP)
    acceptblocked, acceptreleased: integer;
    // for WinIocpUnsubscribe
    iocpclosed: integer;
    iocpstop: boolean;
    // for _TTunnelLocal
    tunnelappsec: RawUtf8;
    tunneloptions: TTunnelOptions;
    tunnelsequence: integer;
    // for _SocketIO
    sions: TSocketIORemoteNamespace;
    sioacks: integer;
    procedure DoSocketIOAck(const Message: TSocketIOMessage);
    procedure DoSocketIOAcknowledge(const Params: array of const);
    procedure Setup; override;
    procedure CleanUp; override;
    procedure TunnelExecute(Sender: TObject);
    procedure TunnelDeferredExecute(Sender: TObject);
    function TunnelBackgroundDeferred(l: TTunnelLocal; s: TTunnelSession;
      const r: ITunnelTransmit; const address: RawUtf8): TLoggedWorkThread;
    procedure TunnelDeferred(const agent: ITunnelAgent;
      const console: ITunnelConsole);
    function TunnelBackgroundOpen(l: TTunnelLocal; s: TTunnelSession;
      const r: ITunnelTransmit; const sc, vc: ICryptCert;
      const kvm: ITunnelTransmit = nil): TLoggedWorkThread;
    procedure TunnelDirect;
    procedure CheckBlocks(const log: ISynLog; const sent, recv: RawByteString;
      num: integer);
    procedure TunnelTest(const clientcert, servercert: ICryptCert; packets: integer = 100);
    procedure TunnelSocket(const log: ISynLog; clientinstance, serverinstance: TTunnelLocal; packets: integer);
    procedure TunnelRelay(relay: TTunnelRelay; const agent: array of ITunnelAgent;
      const console: array of ITunnelConsole; packets: integer);
    procedure RunLdapClient(Sender: TObject);
    procedure RunPeerCacheDirect(Sender: TObject);
    function OnPeerCacheDirect(var aUri: TUri; var aHeader: RawUtf8;
      var aOptions: THttpRequestExtendedOptions): integer;
    function OnPeerCacheRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    // event used by FileRange
    function DoRangeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    // events used by OutStream
    function DoOutStreamRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure DoOutStreamProgress(Sender: TStreamRedirect);
    // both events used by BodyDownload
    function DoBodyDownload(const aUrl, aMethod, aInHeaders, aInContentType,
      aRemoteIP: RawUtf8; aContentLength: Int64): TStream;
    function DoBodyRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    // event used by AsyncShutdown
    function DoShutdownRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    // callback used by _TUriTree
    function DoRequest_(Ctxt: THttpServerRequestAbstract): cardinal;
    // this is the main method called by RtspOverHttp[BufferedWrite]
    procedure DoRtspOverHttp(options: TAsyncConnectionsOptions;
      const aRtspPort, aHttpPort: RawUtf8);
    // helper invoked from OpenAPI to verify YAML dispatch
    procedure OpenApiYamlDispatch;
    /// validate mormot.net.tftp.server using libcurl (so only POSIX by now)
    procedure DoTFTPServer(Sender: TObject);
    /// validate that a TFTP server owns all connection threads until shutdown
    procedure DoTFTPShutdown;
    {$ifdef OSPOSIX}
    /// validate Unix domain socket server bind and stale .socket file cleanup
    procedure DoUnixDomainSocket(Sender: TObject);
    {$endif OSPOSIX}
    /// validate THttpServerGeneric.OnBodyDownload streamed body upload
    procedure DoHttpBodyDownload(Sender: TObject);
    /// validate strict framing headers and bounded fixed-length body spans
    procedure DoHttpBodyFraming(Sender: TObject);
    /// receive streamed HTTP bodies through the ordinary asynchronous pool
    procedure DoHttpAsyncInputStream(Sender: TObject);
    /// validate chunked bodies with trailer fields and pipelined requests
    procedure DoHttpChunkTrailers(Sender: TObject);
    /// validate THttpAsyncServer "Expect: 100-continue" interim response
    procedure DoHttpExpect100(Sender: TObject);
    /// validate early WWW-Authenticate challenges on both socket servers
    procedure DoHttpUnauthorized(Sender: TObject);
    function DoUnauthorizedBeforeBody(var aUrl, aMethod, aInHeaders,
      aInContentType, aRemoteIP, aBearerToken: RawUtf8; aContentLength: Int64;
      aFlags: THttpServerRequestFlags): cardinal;
    function DoExpectRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    function DoExpectDownload(const aUrl, aMethod, aInHeaders, aInContentType,
      aRemoteIP: RawUtf8; aContentLength: Int64): TStream;
    /// validate 'Range:' file responses, especially against invalid offsets
    procedure DoHttpFileRange(Sender: TObject);
    /// validate THttpServerRequestAbstract.SetOutStream streamed body download
    procedure DoHttpOutStream(Sender: TObject);
    /// validate TWebSocketAsyncServer.WebSocketBroadcast with closing peers
    procedure DoTWebSocketAsyncServer(Sender: TObject);
    procedure DoTWebProcessInFrame;
    procedure HeartbeatClosed(Sender: TObject);
    procedure WebSocketsHeartbeatWire;
    /// validate that THttpAsyncServer shutdown does close all its connections
    procedure DoHttpAsyncShutdown(Sender: TObject);
    /// async responses produced before Request() returned, with several threads
    procedure DoHttpAsyncEarly(Sender: TObject);
    {$ifndef USE_WINIOCP} // IOCP has no pending queue at accept()
    /// validate that accept() only counts the events still pending
    procedure DoHttpAcceptPending(Sender: TObject);
    function DoAcceptPendingRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    {$endif USE_WINIOCP}
    /// regressions #743 and #750: early async replies and failed sends
    procedure DoHttpAsyncResponses(Sender: TObject);
    procedure DoHttpAsyncPort(Sender: TObject);
    procedure DoAcmeHttpPort(Sender: TObject);
    procedure DoAcmeCredential;
    /// a client closing a silent streamed response must be noticed, and ending
    // a streamed response must not block the producer thread
    procedure DoHttpAsyncChunkedClose(Sender: TObject);
    {$ifdef USE_OPENSSL}
    /// validate TNetTlsContext.Groups and the negotiated group over OpenSSL
    procedure DoTlsGroups(Sender: TObject);
    /// virtual host selection, HTTP keep-alive and credential generation lifetime
    procedure DoVirtualHosts(Sender: TObject);
    {$endif USE_OPENSSL}
    /// validate TLS options and their backward-compatible persistence
    procedure DoTNetTlsContext;
    /// validate that hsoHeadersUnfiltered applies to kept-alive requests
    procedure DoHttpKeepAliveOptions(Sender: TObject);
    function DoKeepAliveOptionsRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    /// regression #859: retry policies for already transmitted requests
    procedure DoHttpClientRetry(Sender: TObject);
    function DoHttpRetryRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    /// HTTP client wire-level response regression tests
    procedure DoHttpClientWire(Sender: TObject);
    /// validate hsoTextError and hsoDebugError on both socket server families
    procedure DoHttpErrors(Sender: TObject);
    function DoHttpErrorRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    /// validate that THttpAsyncServer rejects an endless header or chunk line
    procedure DoHttpLongLine(Sender: TObject);
    /// validate that THttpAsyncServer streams a big body by ReadMaxBytes blocks
    procedure DoHttpReadMaxBytes(Sender: TObject);
    /// verify that TCP FIN does not close the opposite direction
    procedure DoTcpHalfClose(Sender: TObject);
    /// verify one read notification per reserved transfer slot
    procedure DoPollReadOnce(Sender: TObject);
    {$ifndef USE_WINIOCP}
    /// pending queue ownership must not depend on the execution lock
    procedure DoPollReadPending(Sender: TObject);
    {$endif USE_WINIOCP}
    /// validate bounded bidirectional payload ownership and directional EOF
    procedure DoTcpRelaySlots(Sender: TObject);
    /// verify owner-control wake, coalescing and queue-owned references
    procedure DoTcpRelayWork(Sender: TObject);
    procedure DoHttpAsyncClient(Sender: TObject);
    procedure DoHttpAsyncProxy(Sender: TObject);
    procedure DoHttpProxyAcl(Sender: TObject);
    procedure DoHttpAsyncClientFirstRead(Sender: TPollAsyncConnection);
    function DoHttpAsyncClientOrigin(Ctxt: THttpServerRequestAbstract): cardinal;
    function DoHttpAsyncClientState(Sender: TObject; State: TOnHttpClientState;
      Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
    function DoReadMaxBytesRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    function DoReadMaxBytesDownload(const aUrl, aMethod, aInHeaders,
      aInContentType, aRemoteIP: RawUtf8; aContentLength: Int64): TStream;
    /// validate THttpProxyServer local folder, remote URI and event sources
    procedure DoHttpProxyServer(Sender: TObject);
    procedure DoHttpFastCgi(Sender: TObject);
    procedure DoHttpCgi(Sender: TObject);
    procedure DoFastCgiApp(Sender: TObject);
    function DoProxyOriginRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    function DoProxyEventRequest(Ctxt: THttpServerRequestAbstract;
      const Uri: TUriMatchName; Met: TUriRouterMethod;
      ProxyUrl: THttpProxyUrl): cardinal;
    /// validate clean start/shutdown of several DHCP servers
    procedure DoDhcpServerShutdown(Sender: TObject);
    /// validate that TCrtSocket.Close won't touch a handle closed by Abort
    procedure CrtSocketAbort;
    procedure CrtSocketAbortRecv(Sender: TObject);
    {$ifdef OSWINDOWS}
    /// validate that TWinIocp won't call closesocket() twice on Unsubscribe
    procedure DoWinIocpUnsubscribe(Sender: TObject);
    /// verify that shutdown releases pending and forwarded IOCP completions
    procedure DoWinIocpDrain(Sender: TObject);
    procedure WinIocpWorker(Sender: TObject);
    procedure WinIocpLog(Level: TSynLogLevel; const Format: RawUtf8;
      const Args: array of const; Instance: TObject = nil);
    /// native PEM/CNG credential loading, rejection and owned-key cleanup
    procedure _SChannelPem;
    {$endif OSWINDOWS}
    // some DHCP tests
    procedure DoDHCPSetupStaticMac;
    procedure DoDHCPSetupStaticUuid;
    procedure DoDHCPParserAndBounds;
    procedure DoDHCPSubPools;
    procedure DoDHCPStaticLeaseConsistency;
    procedure DoDHCPLeaseImport;
    procedure DoDHCPStaticRemoval;
    procedure DoDHCPSharedLeaseLifecycle;
    procedure DoDHCPPersistentHolds;
    procedure DoDHCPDnsScript;
    procedure DoDHCPRemoveLease;
  published
    {$ifdef USEWININET}
    {$ifdef USEHTTPSYS}
    /// validate lazy initialization of the http.sys WebSocket API
    procedure _HttpApiWebSocketServer;
    {$endif USEHTTPSYS}
    {$endif USEWININET}
    /// asynchronously start slow tests in background threads on /multithread
    procedure SlowTests;
    /// detect unanswered PINGs even on a busy connection
    procedure WebSocketsHeartbeat;
    /// Engine.IO and Socket.IO regression tests
    procedure _SocketIO;
    /// validate DNS and LDAP clients (and NTP/SNTP)
    procedure DNSAndLDAP;
    /// validate our DHCP process
    procedure DHCP;
    /// validate THttpPeerCache process
    procedure _THttpPeerCache;
    /// some HTTP shared/low-level process
    procedure HTTP;
    /// validate THttpProxyCache process
    procedure _THttpProxyCache;
    /// validate TUriTree high-level structure
    procedure _TUriTree;
    /// validate mormot.net.tunnel
    procedure Tunnel;
    /// RTSP over HTTP, as implemented in mormot.net.rtsphttp unit
    procedure RTSPOverHTTP;
    /// RTSP over HTTP, with always temporary buffering
    procedure RTSPOverHTTPBufferedWrite;
    /// validate IP processing functions
    procedure IPAddresses;
    /// validate mormot.net.openapi unit
    procedure OpenAPI;
    {$ifdef OSWINDOWS}
    /// validate native PEM loading and, with OpenSSL, SChannel mTLS HTTPS
    // - override the main NewNetTls so can't be run in the background
    procedure _SChannel;
    {$endif OSWINDOWS}
  end;


implementation

uses
  mormot.core.mvc;

var
  TftpConnectionStarted: integer;
  TftpConnectionDestroyed: integer;
  TftpOwnerAccessed: integer;

var
  FakeTlsSocketClosed: integer;
  FakeTlsDestroyed: integer;
  FakeTlsReceiving: integer;
  FakeTlsSending: integer;

type
  // minimal INetTls to track how TCrtSocket.Close releases its TLS layer
  TFakeNetTls = class(TInterfacedObject, INetTls)
  protected
    fSocket: TNetSocket;
  public
    destructor Destroy; override;
    procedure AfterConnection(Socket: TNetSocket; var Context: TNetTlsContext;
      const ServerAddress: RawUtf8);
    procedure AfterBind(Socket: TNetSocket; var Context: TNetTlsContext;
      const ServerAddress: RawUtf8);
    procedure AfterAccept(Socket: TNetSocket; const BoundContext: TNetTlsContext;
      LastError, CipherName: PRawUtf8; Async: boolean = false; Deadline: Int64 = 0);
    function GetAcceptState(Deadline: PInt64 = nil): TNetTlsAcceptState;
    function GetServerName(var HostName: RawUtf8): integer;
    function GetCipherName: RawUtf8;
    function GetRawTls: pointer;
    function GetRawCert(SignHashName: PRawUtf8): RawByteString;
    function GetRawLocal(SignHashName: PRawUtf8): RawByteString;
    function VerifiedClientCertificate(Cert: PNetTlsClientCertificate): boolean;
    function Receive(Buffer: pointer; var Length: integer): TNetResult; virtual;
    function ReceivePending: integer;
    function Send(Buffer: pointer; var Length: integer): TNetResult; virtual;
    function ReleaseBuffers: PtrInt;
    procedure SocketClosed;
  end;

  // to inject a TFakeNetTls instance with no TLS handshake
  TFakeTlsCrtSocket = class(TCrtSocket)
  public
    procedure SetFakeTls;
  end;

destructor TFakeNetTls.Destroy;
begin
  LockedInc32(@FakeTlsDestroyed);
  inherited Destroy;
end;

procedure TFakeNetTls.AfterConnection(Socket: TNetSocket;
  var Context: TNetTlsContext; const ServerAddress: RawUtf8);
begin
end;

procedure TFakeNetTls.AfterBind(Socket: TNetSocket;
  var Context: TNetTlsContext; const ServerAddress: RawUtf8);
begin
end;

procedure TFakeNetTls.AfterAccept(Socket: TNetSocket;
  const BoundContext: TNetTlsContext; LastError, CipherName: PRawUtf8;
  Async: boolean; Deadline: Int64);
begin
end;

function TFakeNetTls.GetAcceptState(Deadline: PInt64): TNetTlsAcceptState;
begin
  if Deadline <> nil then
    Deadline^ := 0;
  result := tasUnsupported; // this test double does not negotiate TLS
end;

function TFakeNetTls.GetServerName(var HostName: RawUtf8): integer;
begin
  HostName := '';
  result := 0;
end;

function TFakeNetTls.GetCipherName: RawUtf8;
begin
  result := '';
end;

function TFakeNetTls.GetRawTls: pointer;
begin
  result := nil;
end;

function TFakeNetTls.GetRawCert(SignHashName: PRawUtf8): RawByteString;
begin
  result := '';
end;

function TFakeNetTls.GetRawLocal(SignHashName: PRawUtf8): RawByteString;
begin
  result := '';
  if SignHashName <> nil then
    SignHashName^ := '';
end;

function TFakeNetTls.VerifiedClientCertificate(Cert: PNetTlsClientCertificate): boolean;
begin
  if Cert <> nil then
    Finalize(Cert^);
  result := false;
end;

function TFakeNetTls.Receive(Buffer: pointer; var Length: integer): TNetResult;
begin
  LockedInc32(@FakeTlsReceiving);
  result := fSocket.Recv(Buffer, Length); // plain blocking recv()
end;

function TFakeNetTls.ReceivePending: integer;
begin
  result := 0;
end;

function TFakeNetTls.Send(Buffer: pointer; var Length: integer): TNetResult;
begin
  LockedInc32(@FakeTlsSending);
  result := fSocket.Send(Buffer, Length);
end;

function TFakeNetTls.ReleaseBuffers: PtrInt;
begin
  result := 0;
end;

procedure TFakeNetTls.SocketClosed;
begin
  LockedInc32(@FakeTlsSocketClosed);
end;

procedure TFakeTlsCrtSocket.SetFakeTls;
var
  tls: TFakeNetTls;
begin
  tls := TFakeNetTls.Create;
  tls.fSocket := fSock;
  fSecure := tls;
end;

type
  TSlowTftpConnection = class(TTftpConnectionThread)
  protected
    procedure DoExecute; override;
  public
    destructor Destroy; override;
  end;

  TTestTftpServer = class(TTftpServerThread)
  public
    procedure AddTestConnection(Connection: TTftpConnectionThread);
    procedure TerminateAndWaitFinished(TimeOutMs: integer = 5000); override;
  end;

  {$ifdef USEHTTPSYS}
  {$ifdef USEWININET}
  TWebSocketApiInitializeThread = class(TThreadAbstract)
  protected
    fReady: PCardinal;
    fStart: PCardinal;
    fError: RawUtf8;
    procedure Execute; override;
  public
    constructor Create(Ready, Start: PCardinal); reintroduce;
    property Error: RawUtf8
      read fError;
  end;
  {$endif USEWININET}
  {$endif USEHTTPSYS}

procedure TSlowTftpConnection.DoExecute;
begin
  LockedInc32(@TftpConnectionStarted);
  while not Terminated do
    SleepHiRes(1);
  // remain alive past the deliberately short server timeout, then access owner
  SleepHiRes(100);
  if fOwner.MaxRetry >= 0 then
    LockedInc32(@TftpOwnerAccessed);
end;

destructor TSlowTftpConnection.Destroy;
begin
  inherited Destroy;
  LockedInc32(@TftpConnectionDestroyed);
end;

procedure TTestTftpServer.AddTestConnection(
  Connection: TTftpConnectionThread);
begin
  fConnection.Add(Connection);
  if Connection.Suspended then
    Connection.Start;
end;

procedure TTestTftpServer.TerminateAndWaitFinished(TimeOutMs: integer);
begin
  inherited TerminateAndWaitFinished(1);
end;

{$ifdef USEHTTPSYS}
{$ifdef USEWININET}
constructor TWebSocketApiInitializeThread.Create(Ready, Start: PCardinal);
begin
  fReady := Ready;
  fStart := Start;
  inherited Create({CreateSuspended=}true);
end;

procedure TWebSocketApiInitializeThread.Execute;
var
  err: HRESULT;
  handle: WEB_SOCKET_HANDLE;
begin
  LockedInc32(PInteger(fReady));
  while LockedExc32(fStart^, 0, 0) do
    SleepHiRes(0);
  handle := nil;
  try
    try
      WebSocketApiInitialize;
      if not WebSocketApi.WebSocketEnabled then
        fError := 'WebSocket API not enabled'
      else
      begin
        err := WebSocketApi.CreateServerHandle(nil, 0, handle);
        if err <> 0 then
          fError := FormatUtf8('WebSocketCreateServerHandle failed: %', [err])
        else if handle = nil then
          fError := 'WebSocketCreateServerHandle returned no handle';
      end;
    finally
      if handle <> nil then
        WebSocketApi.DeleteHandle(handle);
    end;
  except
    on E: Exception do
      Make([E, ': ', E.Message], fError);
  end;
end;

procedure TNetworkProtocols._HttpApiWebSocketServer;
const
  CHILD_ENV = 'MORMOT2_TEST_ISSUE418_HTTPAPIWEBSOCKET_CHILD';
  CHILD_CONSTRUCTOR = 'constructor-first-v1';
  CHILD_PARALLEL = 'parallel-init-v1';
  THREAD_COUNT = 16;
var
  i: integer;
  exitcode: integer;
  ready, start: cardinal;
  server: THttpApiWebSocketServer;
  handle: WEB_SOCKET_HANDLE;
  threads: array[0 .. THREAD_COUNT - 1] of TWebSocketApiInitializeThread;
  cmd: TFileName;
  mode: RawUtf8;
  output: RawByteString;

  procedure RunChild(const ChildMode: RawUtf8);
  begin
    exitcode := -1;
    if not SetSystemEnv(CHILD_ENV, ChildMode) then
    begin
      Check(false, 'set child environment');
      exit;
    end;
    try
      output := RunRedirect(TRunArg(cmd), @exitcode, nil,
        30 * MilliSecsPerSec, true, '', Executable.ProgramFilePath, RUN_CMD);
    finally
      ResetSystemEnv(CHILD_ENV);
    end;
    CheckEqual(exitcode, 0, output);
    CheckUtf8(PosEx('All tests passed successfully', output) <> 0,
      ChildMode + ' WebSocket API test did not complete');
  end;

begin
  exit;
  if (OSVersion < wEight) or // websocket.dll is only available since Windows 8
     (wsWine in WindowsSpecs) then // Wine only implements some minimal stubs
    exit;
  mode := GetSystemEnv(CHILD_ENV);
  if (mode <> CHILD_CONSTRUCTOR) and
     (mode <> CHILD_PARALLEL) then
  begin
    // each path needs a fresh process because the API state is process-global
    cmd := QuoteFileName(Executable.ProgramFileName) +
      ' /test TNetworkProtocols._HttpApiWebSocketServer /noenter';
    RunChild(CHILD_CONSTRUCTOR);
    RunChild(CHILD_PARALLEL);
    exit;
  end;
  Check(not WebSocketApi.WebSocketEnabled,
    'websocket.dll should initially be loaded lazily');
  Check(WebSocketApi.LibraryHandle = 0,
    'websocket.dll should initially be loaded lazily');
  if mode = CHILD_CONSTRUCTOR then
  begin
    // regression for #418: server creation itself is the very first API use
    server := THttpApiWebSocketServer.Create;
    try
      Check(WebSocketApi.WebSocketEnabled,
        'THttpApiWebSocketServer.Create should initialize websocket.dll');
      Check(WebSocketApi.LibraryHandle <> 0,
        'THttpApiWebSocketServer.Create should load websocket.dll');
      handle := nil;
      try
        CheckEqual(WebSocketApi.CreateServerHandle(nil, 0, handle), 0,
          'WebSocketCreateServerHandle');
        Check(handle <> nil, 'WebSocketCreateServerHandle returned no handle');
      finally
        if handle <> nil then
          WebSocketApi.DeleteHandle(handle);
      end;
    finally
      server.Free;
    end;
    WinHttpApiInitialize;
    Check(WinHttpApi.WebSocketEnabled,
      'WinHTTP WebSockets should remain available after server initialization');
    Check(WebSocketApi.WebSocketEnabled,
      'WinHTTP initialization should preserve the server WebSocket API');
    exit;
  end;
  // Exercise concurrent first use: no thread may observe a partially bound API
  ready := 0;
  start := 0;
  FillCharFast(threads, SizeOf(threads), 0);
  try
    for i := 0 to high(threads) do
    begin
      threads[i] := TWebSocketApiInitializeThread.Create(@ready, @start);
      threads[i].Start;
    end;
    for i := 1 to 10000 do
    begin
      if LockedExc32(ready, THREAD_COUNT, THREAD_COUNT) then
        break;
      SleepHiRes(1);
    end;
    CheckEqual(ready, THREAD_COUNT, 'WebSocket API threads ready');
    LockedExc32(start, 1, 0);
  finally
    LockedExc32(start, 1, 0);
    for i := 0 to high(threads) do
      if threads[i] <> nil then
      begin
        threads[i].WaitFor;
        CheckUtf8(threads[i].Error = '', threads[i].Error);
        threads[i].Free;
      end;
  end;
  Check(WebSocketApi.WebSocketEnabled,
    'parallel initialization should enable websocket.dll');
  Check(WebSocketApi.LibraryHandle <> 0,
    'parallel initialization should load websocket.dll');
  server := THttpApiWebSocketServer.Create;
  server.Free;
  WinHttpApiInitialize;
  Check(WinHttpApi.WebSocketEnabled,
    'WinHTTP WebSockets should remain available after parallel initialization');
  Check(WebSocketApi.WebSocketEnabled,
    'WinHTTP initialization should preserve the parallel WebSocket API');
end;
{$endif USEWININET}
{$endif USEHTTPSYS}

procedure TNetworkProtocols.Setup;
begin
  // use a temporary file, not WorkDir: some other background tests do scan that
  // folder (e.g. the TFTP server root), and would see this one appear
  TempDir := EnsureDirectoryExists(MakeString([Executable.ProgramFilePath, 'temp']));
  // only these expected errors originate in server-owned worker threads:
  // register before scheduling the tests, remove after all workers are joined
  TSynLog.Family.ExceptionIgnore.AddSeveral([EHttpSocket, ENetSock, ESizeOverflow]);
  {$ifdef USE_OPENSSL}
  TSynLog.Family.ExceptionIgnore.Add(EOpenSslNetTls);
  {$endif USE_OPENSSL}
end;

procedure TNetworkProtocols.CleanUp;
begin
  {$ifdef USE_OPENSSL}
  TSynLog.Family.ExceptionIgnore.Remove(EOpenSslNetTls);
  {$endif USE_OPENSSL}
  TSynLog.Family.ExceptionIgnore.RemoveSeveral([EHttpSocket, ENetSock, ESizeOverflow]);
  inherited CleanUp;
end;

procedure TNetworkProtocols.DoTFTPShutdown;
var
  context: TTftpContext;
  connection: TSlowTftpConnection;
  server: TTestTftpServer;
  started: Int64;
  destroyed: integer;
begin
  TftpConnectionStarted := 0;
  TftpConnectionDestroyed := 0;
  TftpOwnerAccessed := 0;
  FillCharFast(context, SizeOf(context), 0);
  context.BlockSize := 512;
  context.FrameLen := 2;
  GetMem(context.Frame, context.FrameLen);
  FillCharFast(context.Frame^, context.FrameLen, 0);
  server := nil;
  try
    context.FileStream := TMemoryStream.Create;
    server := TTestTftpServer.Create('', [], nil, '127.0.0.1', '0',
      'tftp-lifetime', {CacheTimeoutSecs=}0);
    connection := TSlowTftpConnection.Create(context, server);
    context.FileStream := nil; // ownership moved into connection.fContext
    server.AddTestConnection(connection);
    started := GetTickCount64;
    while (TftpConnectionStarted = 0) and
          (GetTickCount64 - started < 5000) do
      SleepHiRes(1);
    CheckEqual(TftpConnectionStarted, 1, 'connection started');
  finally
    server.Free;
    FreeMem(context.Frame);
    context.FileStream.Free;
  end;
  destroyed := TftpConnectionDestroyed;
  if destroyed <> 1 then
    // let a broken pre-fix worker finish before the test process continues
    SleepHiRes(250);
  CheckEqual(destroyed, 1, 'connection outlived its owner');
  CheckEqual(TftpOwnerAccessed, 1, 'owner access after terminate');
end;

procedure TNetworkProtocols.SlowTests;
begin
  // start some slow tests in background if /multithread is enabled
  Run(DoHttpProxyServer,       self, 'HttpProxyServer',       true, false);
  Run(DoHttpCgi,               self, 'HttpCgi',               true, false);
  Run(DoHttpFastCgi,           self, 'HttpFastCgi',           true, false);
  {$ifdef USE_OPENSSL}
  Run(DoVirtualHosts,          self, 'VirtualHosts',          true, false);
  {$ifdef FPCPOSIX}
  if not IsDebuggerPresent then // SIGPIPE is not debugger friendly
  {$endif FPCPOSIX}
    Run(DoTlsGroups,           self, 'TlsGroups',             true, false);
  {$endif USE_OPENSSL}
  Run(DoHttpBodyDownload,      self, 'HttpBodyDownload',      true, false);
  Run(DoHttpBodyFraming,       self, 'HttpBodyFraming',       true, false);
  Run(DoHttpAsyncInputStream,  self, 'HttpAsyncInputStream',  true, false);
  Run(DoHttpChunkTrailers,     self, 'HttpChunkTrailers',     true, false);
  Run(DoHttpExpect100,         self, 'HttpExpect100',         true, false);
  Run(DoHttpUnauthorized,      self, 'HttpUnauthorized',      true, false);
  Run(DoHttpFileRange,         self, 'HttpFileRange',         true, false);
  Run(DoHttpOutStream,         self, 'HttpOutStream',         true, false);
  Run(DoTFTPServer,            self, 'TFTPServer',            true, false);
  Run(DoTWebSocketAsyncServer, self, 'WSBroadcast',           true, false);
  Run(DoHttpAsyncShutdown,     self, 'HttpAsyncShutdown',     true, false);
  Run(DoHttpAsyncResponses,    self, 'HttpAsyncResponses',    true, false);
  Run(DoHttpAsyncPort,         self, 'HttpAsyncPort',         true, false);
  Run(DoAcmeHttpPort,          self, 'AcmeHttpPort',          true, false);
  Run(DoHttpAsyncChunkedClose, self, 'HttpAsyncChunkedClose', true, false);
  Run(DoHttpKeepAliveOptions,  self, 'HttpKeepAliveOptions',  true, false);
  Run(DoHttpClientRetry,       self, 'HttpClientRetry',       true, false);
  Run(DoHttpAsyncEarly,        self, 'HttpAsyncEarly',        true, false);
  Run(DoHttpClientWire,        self, 'HttpClientWire',        true, false);
  Run(DoHttpErrors,            self, 'HttpErrors',            true, false);
  Run(DoHttpLongLine,          self, 'HttpLongLine',          true, false);
  Run(DoHttpReadMaxBytes,      self, 'HttpReadMaxBytes',      true, false);
  Run(DoHttpAsyncClient,       self, 'HttpAsyncClient',       true, false);
  Run(DoHttpAsyncProxy,        self, 'HttpAsyncProxy',        true, false);
  Run(DoHttpProxyAcl,          self, 'HttpProxyAcl',          true, false);
  Run(DoTcpHalfClose,          self, 'TcpHalfClose',          true, false);
  Run(DoPollReadOnce,          self, 'PollReadOnce',          true, false);
  {$ifndef USE_WINIOCP}
  Run(DoPollReadPending,       self, 'PollReadPending',       true, false);
  {$endif USE_WINIOCP}
  Run(DoTcpRelaySlots,         self, 'TcpRelaySlots',         true, false);
  Run(DoTcpRelayWork,          self, 'TcpRelayWork',          true, false);
  {$ifdef OSPOSIX}
  Run(DoUnixDomainSocket,      self, 'UnixDomainSocket',      true, false);
  Run(DoHttpAcceptPending,     self, 'HttpAcceptPending',     true, false);
  {$else}
  Run(DoWinIocpUnsubscribe,    self, 'WinIocpUnsubscribe',    true, false);
  Run(DoWinIocpDrain,          self, 'WinIocpDrain',          true, false);
  {$endif OSPOSIX}
end;

type
  /// feed TWebProcessInFrame from a memory buffer, with no socket involved
  TWebSocketProcessMem = class(TWebSocketProcess)
  protected
    fInput: RawByteString;
    fInputPos: PtrInt;
    fFailSend: boolean;
    fPingCount: integer;
    fLastPing: RawByteString;
    function ComputeContext(
      out RequestProcess: TOnHttpServerRequest): THttpServerRequestAbstract; override;
  public
    function Parse(const Input: RawByteString;
      out PayloadLen: integer): TWebProcessInFrameState;
    function ReceiveBytes(P: PAnsiChar; count: PtrInt): integer; override;
    function SendBytes(P: pointer; Len: PtrInt): boolean; override;
    function CanGetFrame(TimeOut: cardinal;
      ErrorWithoutException: PInteger): boolean; override;
  end;

function TWebSocketProcessMem.ComputeContext(
  out RequestProcess: TOnHttpServerRequest): THttpServerRequestAbstract;
begin
  RequestProcess := nil;
  result := nil;
end;

function TWebSocketProcessMem.Parse(const Input: RawByteString;
  out PayloadLen: integer): TWebProcessInFrameState;
var
  f: TWebProcessInFrame;
  frame: TWebSocketFrame;
  bak: boolean;
begin
  fInput := Input;
  fInputPos := 0;
  f.Init(self, @frame);
  bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    try
      result := f.Step(nil);
    except
      on EWebSockets do
        result := pfsError;
    end;
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
  end;
  PayloadLen := length(frame.payload);
end;

function TWebSocketProcessMem.ReceiveBytes(P: PAnsiChar; count: PtrInt): integer;
begin
  // as TWebSocketAsyncProcess: return what is available, up to count bytes
  result := MinPtrInt(length(fInput) - fInputPos, count);
  MoveFast(PByteArray(fInput)[fInputPos], P^, result);
  inc(fInputPos, result);
end;

function TWebSocketProcessMem.SendBytes(P: pointer; Len: PtrInt): boolean;
begin
  result := not fFailSend;
  if result and (Len >= 2) and
     (PByte(P)^ = byte(FRAME_OPCODE_FIN or byte(focPing))) then
  begin
    inc(fPingCount);
    FastSetRawByteString(fLastPing, P, Len);
  end;
end;

function TWebSocketProcessMem.CanGetFrame(TimeOut: cardinal;
  ErrorWithoutException: PInteger): boolean;
begin
  result := fInputPos < length(fInput);
end;

// an unmasked frame header with a 16-bit or 64-bit length, then BodyLen bytes
function WebSocketRawFrame(First: byte; Len: Int64; BodyLen: PtrInt): RawByteString;
var
  h: TFrameHeader;
  n: PtrInt;
begin
  h.first := First;
  if Len shr 16 = 0 then
  begin
    h.two := FRAME_LEN_2BYTES;
    PWord(@h.len64)^ := bswap16(word(Len));
    n := 4;
  end
  else
  begin
    h.two := FRAME_LEN_8BYTES;
    h.len64 := bswap64(Len);
    n := 10;
  end;
  FastNewRawByteString(result, n + BodyLen);
  MoveFast(h, pointer(result)^, n);
  FillCharFast(PByteArray(result)[n], BodyLen, ord('x'));
end;

type
  // Keep the socket open, answering only the second PING correctly.
  THeartbeatPeer = class(TWebSocketProcessServer)
  protected
    fPings: integer;
    fLastPong: RawByteString;
  public
    function SendBytes(P: pointer; Len: PtrInt): boolean; override;
  end;

procedure TNetworkProtocols.HeartbeatClosed(Sender: TObject);
begin
  if Sender.InheritsFrom(THeartbeatPeer) then
    fHeartbeatPings := THeartbeatPeer(Sender).fPings
  else
    InterlockedIncrement(fHeartbeatClosed);
end;

function THeartbeatPeer.SendBytes(P: pointer; Len: PtrInt): boolean;
begin
  if (Len >= 2) and
     (PByte(P)^ = byte(FRAME_OPCODE_FIN or byte(focPong))) then
    case InterlockedIncrement(fPings) of
      2:
        FastSetRawByteString(fLastPong, P, Len); // echo as usual
      4:
        begin
          result := inherited SendBytes(pointer(fLastPong), length(fLastPong));
          exit; // a stale PONG must not reset the count
        end;
    else
      result := true; // swallow the PONG
      exit;
    end;
  result := inherited SendBytes(P, Len);
end;

procedure TNetworkProtocols.WebSocketsHeartbeatWire;

  procedure TestClient(const port: RawUtf8; traffic: boolean);
  var
    srv: TRestServerFullMemory;
    http: TRestHttpServer;
    c: TRestHttpClientWebsockets;
    t, next: Int64;
    sent: integer;
    frame: TWebSocketFrame;
  begin
    fHeartbeatClosed := 0;
    fHeartbeatPings := 0;
    srv := TRestServerFullMemory.CreateWithOwnModel([], false);
    try
      http := TRestHttpServer.Create('127.0.0.1:' + port, [srv],
        '127.0.0.1', useBidirSocket);
      try
        with http.WebSocketsEnable(srv, '', true)^ do
        begin
          HeartbeatDelay := 0;
          OnClientDisconnected := HeartbeatClosed;
        end;
        (http.HttpServer as TWebSocketServer).ProcessClass := THeartbeatPeer;
        c := TRestHttpClientWebsockets.Create('127.0.0.1', port, srv.Model);
        try
          c.OnWebSocketsClosed := HeartbeatClosed;
          c.Settings^.HeartbeatDelay := 150;
          c.Settings^.LoopDelay := 10;
          c.Settings^.DisconnectAfterInvalidHeartbeatCount := 3;
          c.Settings^.ClientAutoReconnect := false; // check the closed socket
          Check(c.WebSocketsUpgrade('', true) = '', 'client upgrade');
          frame.opcode := focPong;
          frame.content := [];
          frame.tix := 0;
          sent := 0;
          t := GetTickCount64;
          next := t;
          while (fHeartbeatClosed = 0) and
                (GetTickCount64 - t < 3000) do
          begin
            if traffic and
               (GetTickCount64 >= next) then
            begin
              if c.WebSockets.WebSockets.SendFrame(frame) then
                inc(sent);
              inc(next, 30);
            end;
            SleepHiRes(2);
          end;
          CheckEqual(fHeartbeatClosed, 1);
          Check(not c.WebSocketsConnected);
          t := GetTickCount64 + 1000;
          while (fHeartbeatPings = 0) and
                (GetTickCount64 < t) do
            SleepHiRes(1);
          CheckEqual(fHeartbeatPings, 5);
          CheckEqual(c.WebSockets.WebSockets.InvalidPingSendCount, 3);
          if traffic then
            Check(sent > 3);
        finally
          c.Free;
        end;
      finally
        http.Free;
      end;
    finally
      srv.Free;
    end;
  end;

  procedure TestServer(mode: TRestHttpServerUse; const port: RawUtf8;
    traffic: boolean);
  var
    srv: TRestServerFullMemory;
    http: TRestHttpServer;
    peer: TCrtSocket;
    proc: TWebSocketProcessServer;
    st: TWebSocketProcessSettings;
    settings: PWebSocketProcessSettings;
    line: RawUtf8;
    frame, msg: TWebSocketFrame;
    t, next: Int64;
    received, err, count, budget: integer;
  begin
    fHeartbeatClosed := 0;
    srv := TRestServerFullMemory.CreateWithOwnModel([], false);
    try
      http := TRestHttpServer.Create('127.0.0.1:' + port, [srv], '127.0.0.1', mode);
      try
        settings := http.WebSocketsEnable(srv, '', true);
        settings^.HeartbeatDelay := 200;
        settings^.LoopDelay := 10;
        settings^.DisconnectAfterInvalidHeartbeatCount := 2;
        settings^.OnClientDisconnected := HeartbeatClosed;
        peer := TCrtSocket.Open('127.0.0.1', port, nlTcp, 2000);
        try
          peer.SockSend(['GET /root HTTP/1.1'#13#10'Host: 127.0.0.1'#13#10,
            'Upgrade: websocket'#13#10'Connection: Upgrade'#13#10,
            'Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ=='#13#10,
            'Sec-WebSocket-Version: 13'#13#10,
            'Sec-WebSocket-Protocol: synopsejson'#13#10]);
          peer.SockSendFlush;
          peer.SockRecvLn(line);
          if CheckFailed(IdemPChar(pointer(line), 'HTTP/1.1 101')) then
            exit;
          repeat
            peer.SockRecvLn(line);
          until line = '';
          st.SetDefaults;
          // Read complete frames without starting the automatic PONG handler.
          proc := TWebSocketProcessServer.Create(peer,
            TWebSocketProtocolChat.Create('', ''), nil, @st, 'silent');
          try
            count := 0;
            received := 0;
            budget := 2500;
            if mode = useBidirAsync then
              budget := 6000; // one-second async timer granularity
            msg.opcode := focText;
            msg.payload := 'out';
            msg.content := [];
            msg.tix := 0;
            t := GetTickCount64;
            next := t + 30;
            while (fHeartbeatClosed = 0) and
                  (GetTickCount64 - t < budget) do
            begin
              if traffic and
                 (GetTickCount64 >= next) then
              begin
                if mode = useBidirSocket then
                  TWebSocketServer(http.HttpServer).WebSocketBroadcast(msg)
                else
                  TWebSocketAsyncServer(http.HttpServer).WebSocketBroadcast(msg, nil);
                inc(next, 50);
              end;
              if proc.CanGetFrame(5, @err) and
                 proc.GetFrame(frame, true, @err) then
                case frame.opcode of
                  focPing:
                    inc(count);
                  focText:
                    inc(received);
                end;
              if err <> 0 then
                SleepHiRes(1);
            end;
            CheckEqual(fHeartbeatClosed, 1);
            CheckEqual(count, 2);
            if traffic then
              Check(received > 2);
            // The stale peer should disappear from the broadcast targets.
            if mode = useBidirSocket then
            begin
              next := GetTickCount64 + 1000;
              while (TWebSocketServer(http.HttpServer).WebSocketConnections <> 0) and
                    (GetTickCount64 < next) do
                SleepHiRes(1);
              CheckEqual(TWebSocketServer(http.HttpServer).WebSocketConnections, 0);
            end
            else
              CheckEqual(TWebSocketAsyncServer(http.HttpServer).
                WebSocketBroadcast(msg, nil), 0);
          finally
            proc.Free;
          end;
        finally
          peer.Free;
        end;
      finally
        http.Free;
      end;
    finally
      srv.Free;
    end;
  end;

begin
  TestClient('19043', false);
  TestClient('19044', true);
  TestServer(useBidirSocket, '19045', false);
  TestServer(useBidirSocket, '19046', true);
  TestServer(useBidirAsync, '19047', false);
  TestServer(useBidirAsync, '19048', true);
end;

procedure TNetworkProtocols.WebSocketsHeartbeat;

  procedure TestSequence(traffic, client: boolean);
  var
    settings: TWebSocketProcessSettings;
    p: TWebSocketProcessMem;
    now: Int64;
    stale: RawByteString;

    procedure Pong(const token: RawByteString);
    var
      frame: TWebSocketFrame;
    begin
      frame.opcode := focPong;
      frame.content := [];
      frame.tix := 0;
      frame.payload := token;
      p.ProcessLoopReceived(frame);
    end;

    procedure Tick(pings, missed: integer; closed: boolean);
    var
      frame: TWebSocketFrame;
      token: RawByteString;
    begin
      inc(now, settings.HeartbeatDelay);
      if traffic then
      begin
        frame.opcode := focText;
        frame.content := [];
        frame.tix := 0;
        frame.payload := 'out';
        Check(p.SendFrame(frame), 'outgoing traffic');
        frame.payload := 'in';
        p.ProcessLoopReceived(frame);
        Pong(''); // unsolicited PONG must not acknowledge a pending PING
      end;
      Check(not p.CheckHeartbeat(now - 1), 'no early PING');
      Check(p.CheckHeartbeat(now), 'heartbeat due despite traffic');
      CheckEqual(p.fPingCount, pings, 'PING count');
      CheckEqual(p.InvalidPingSendCount, missed, 'missed PONG count');
      if closed then
      begin
        Check(p.State = wpsClose, 'unresponsive peer closed');
        Check(not p.fWaitingPong, 'no pending PONG after close');
        Check(p.fConnectionCloseWasSent, 'no close handshake with silent peer');
        Check(not p.CheckHeartbeat(now + settings.HeartbeatDelay),
          'no PING after close');
      end
      else
      begin
        Check(p.State = wpsRun, 'still connected');
        Check(p.fWaitingPong, 'awaiting PONG');
        CheckEqual(p.fHeartbeatTicks, now, 'monotonic PING timestamp');
        FastSetRawByteString(token, @now, SizeOf(now));
        CheckEqual(length(p.fLastPing), 2 + SizeOf(now), 'PING wire length');
        CheckEqual(copy(p.fLastPing, 3, MaxInt), token, 'PING wire token');
      end;
    end;

  begin
    settings.SetDefaults;
    settings.HeartbeatDelay := 200;
    settings.DisconnectAfterInvalidHeartbeatCount := 2 + ord(client);
    p := TWebSocketProcessMem.Create(
      TWebSocketProtocolChat.Create('', ''), nil, @settings, 'heartbeat');
    try
      now := 1000;
      p.fState := wpsRun;
      p.fHeartbeatTicks := now;
      Tick(1, 0, false);
      Tick(2, 1, false);
      if client then
      begin
        // Same sequence as the wire client: only PING #2 is acknowledged.
        stale := copy(p.fLastPing, 3, MaxInt);
        Pong(stale);
        CheckEqual(p.InvalidPingSendCount, 0, 'matching PONG resets misses');
        Check(not p.fWaitingPong, 'matching PONG clears pending state');
        Tick(3, 0, false);
        Tick(4, 1, false);
        Check(stale <> copy(p.fLastPing, 3, MaxInt), 'distinct PING tokens');
        Pong(stale); // replay the genuine PONG for PING #2
        CheckEqual(p.InvalidPingSendCount, 1, 'stale PONG ignored');
        Check(p.fWaitingPong, 'stale PONG does not acknowledge current PING');
        Tick(5, 2, false);
        Tick(5, 3, true);
      end
      else
        Tick(2, 2, true);
    finally
      p.fState := wpsCreate; // no processing thread or close handshake
      p.Free;
    end;
  end;

var
  settings: TWebSocketProcessSettings;
  p: TWebSocketProcessMem;
begin
  settings.SetDefaults;
  settings.HeartbeatDelay := 200;
  p := TWebSocketProcessMem.Create(
    TWebSocketProtocolChat.Create('', ''), nil, @settings, 'heartbeat');
  try
    p.fState := wpsRun;
    p.fHeartbeatTicks := 1000;
    settings.DisconnectAfterInvalidHeartbeatCount := 0;
    Check(p.CheckHeartbeat(1200));
    Check(p.CheckHeartbeat(1400));
    CheckEqual(p.fPingCount, 2, 'keep-alive PINGs');
    CheckEqual(length(p.fLastPing), 2, 'keep-alive PING has no token');
    CheckEqual(p.InvalidPingSendCount, 0, 'keep-alive only');
    Check(not p.fWaitingPong);
    settings.DisconnectAfterInvalidHeartbeatCount := 2;
    Check(p.CheckHeartbeat(1600));
    Check(p.CheckHeartbeat(1800));
    CheckEqual(p.InvalidPingSendCount, 1);
    Check(p.fWaitingPong);
    settings.HeartbeatDelay := 0;
    Check(not p.CheckHeartbeat(2000), 'heartbeat disabled');
    CheckEqual(p.InvalidPingSendCount, 0, 'disabled clears misses');
    Check(not p.fWaitingPong, 'disabled clears pending PONG');
    settings.HeartbeatDelay := 200;
    p.fFailSend := true;
    Check(p.CheckHeartbeat(2000));
    CheckEqual(p.InvalidPingSendCount, 1, 'failed send counted once');
    Check(p.State = wpsRun);
    Check(p.CheckHeartbeat(2200));
    CheckEqual(p.InvalidPingSendCount, 2);
    Check(p.State = wpsClose);
  finally
    p.fState := wpsCreate;
    p.Free;
  end;
  TestSequence(false, true);
  TestSequence(true, true);
  TestSequence(false, false);
  TestSequence(true, false);
  // slow (8 seconds) real client/socket/async heartbeat scheduling and broadcast
  if not fOwner.MultiThread then
    WebSocketsHeartbeatWire;
end;

procedure TNetworkProtocols.DoTWebProcessInFrame;
const
  FIN = FRAME_OPCODE_FIN;
  BIN = byte(focBinary);
  MB  = 1 shl 20;
var
  p: TWebSocketProcessMem;
  settings: TWebSocketProcessSettings;
  bak: PtrUInt;
  s: RawByteString;
  i, len: integer;
begin
  settings.SetDefaults;
  bak := WebSocketsMaxFrameMB;
  p := TWebSocketProcessMem.Create(
    TWebSocketProtocolChat.Create('', ''), nil, @settings, 'test');
  try
    WebSocketsMaxFrameMB := 1;
    // single frames on both sides of the limit
    Check(p.Parse(WebSocketRawFrame(FIN or BIN, 3, 3), len) = pfsDone);
    CheckEqual(len, 3);
    Check(p.Parse(WebSocketRawFrame(FIN or BIN, MB, MB), len) = pfsDone);
    CheckEqual(len, MB);
    Check(p.Parse(WebSocketRawFrame(FIN or BIN, MB + 1, MB + 1), len) = pfsError);
    // RFC 6455 5.2: the most significant bit of a 64-bit length must be 0
    Check(p.Parse(WebSocketRawFrame(FIN or BIN, Low(Int64), 0), len) = pfsError);
    Check(p.Parse(WebSocketRawFrame(FIN or BIN, Low(Int64) + 3, 3), len) = pfsError);
    // the limit also applies to a whole fragmented message
    s := WebSocketRawFrame(BIN, 65535, 65535);
    for i := 2 to 16 do
      Append(s, WebSocketRawFrame(ord(focContinuation), 65535, 65535));
    CheckEqual(length(s), 16 * (65535 + 4));
    Check(p.Parse(s + WebSocketRawFrame(FIN, 16, 16), len) = pfsDone);
    CheckEqual(len, MB);
    Check(p.Parse(s + WebSocketRawFrame(FIN, 17, 17), len) = pfsError);
  finally
    WebSocketsMaxFrameMB := bak;
    p.Free;
  end;
end;

type
  TSocketIORemoteNamespaceHook = class(TSocketIORemoteNamespace); // to test protected methods

procedure TNetworkProtocols._SocketIO;
var
  m: TSocketIOMessage;
  abc, event: RawUtf8;
  d: TDocVariantData;
  ws: TSha1Digest;
  i: integer;
begin
  // from https://datatracker.ietf.org/doc/html/rfc6455#section-1.3
  ComputeChallenge('dGhlIHNhbXBsZSBub25jZQ==', ws);
  CheckEqual(Sha1DigestToString(ws), 'b37a4f2cc0624f1690f64606cf385945b2bec4ea');
  // validate low-level Socket.IO message decoder
  Check(not m.Init(''));
  Check(not m.Init('z'));
  Check(m.Init('0'));
  Check(m.PacketType = sioConnect);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs(''));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('0/test,{}'));
  Check(m.PacketType = sioConnect);
  Check(m.NameSpaceIs('/test'));
  Check(m.DataIs('{}'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('1'));
  Check(m.PacketType = sioDisconnect);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs(''));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('1/admin,'));
  Check(m.PacketType = sioDisconnect);
  Check(m.NameSpaceIs('/admin'));
  Check(not m.NameSpaceIs('/admi'));
  Check(not m.NameSpaceIs('/admiN'));
  Check(m.DataIs(''));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('0/admin,{"sid":"oSO0OpakMV_3jnilAAAA"}'));
  Check(m.PacketType = sioConnect);
  Check(m.NameSpaceIs('/admin'));
  Check(m.DataIs('{"sid":"oSO0OpakMV_3jnilAAAA"}'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('4{"message":"Not authorized"}'));
  Check(m.PacketType = sioConnectError);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs('{"message":"Not authorized"}'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('2["foo"]'));
  Check(m.PacketType = sioEvent);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs('["foo"]'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('2/admin,["bar"]'));
  Check(m.PacketType = sioEvent);
  Check(m.NameSpaceIs('/admin'));
  Check(m.DataIs('["bar"]'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('212["foo"]'));
  Check(m.PacketType = sioEvent);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs('["foo"]'));
  CheckEqual(m.ID, 12);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('3/admin,13["bar"]'));
  Check(m.PacketType = sioAck);
  Check(m.NameSpaceIs('/admin'));
  Check(m.DataIs('["bar"]'));
  CheckEqual(m.ID, 13);
  CheckEqual(m.BinaryAttachment, 0);
  Check(m.Init('51-["baz",{"_placeholder":true,"num":0}]'));
  Check(m.PacketType = sioBinaryEvent);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs('["baz",{"_placeholder":true,"num":0}]'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 1);
  abc := 'abc';
  Check(m.AddBinaryAttachment(pointer(abc), 1));
  if CheckEqual(length(m.Base64Attachment), 1) then
    CheckEqual(m.Base64Attachment[0], BinToBase64(pointer(abc), 1));
  Check(m.DataDecode(d, @event));
  CheckEqual(event, 'baz');
  CheckEqual(d.ToJson, '["YQ=="]');
  Check(m.Init('52-/admin,["baz",{"_placeholder":true,"num":0},{"_placeholder":true,"num":1}]'));
  Check(m.PacketType = sioBinaryEvent);
  Check(m.NameSpaceIs('/admin'));
  CheckEqual(m.ID, SIO_NO_ACK);
  CheckEqual(m.BinaryAttachment, 2);
  Check(m.DataIs('["baz",{"_placeholder":true,"num":0},{"_placeholder":true,"num":1}]'));
  Check(not m.AddBinaryAttachment(pointer(abc), 1));
  Check(m.AddBinaryAttachment(pointer(abc), 2));
  Check(m.DataIs('["baz",{"_placeholder":true,"num":0},{"_placeholder":true,"num":1}]'));
  if CheckEqual(length(m.Base64Attachment), 2) then
  begin
    CheckEqual(m.Base64Attachment[0], BinToBase64(pointer(abc), 1));
    CheckEqual(m.Base64Attachment[1], BinToBase64(pointer(abc), 2));
  end;
  Check(m.DataDecode(d, @event));
  CheckEqual(event, 'baz');
  CheckEqual(d.ToJson, '["YQ==","YWI="]');
  Check(m.Init('61-15["bar",{"_placeholder":true,"num":0}]'));
  Check(m.PacketType = sioBinaryAck);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs('["bar",{"_placeholder":true,"num":0}]'));
  CheckEqual(m.ID, 15);
  CheckEqual(m.BinaryAttachment, 1);
  Check(m.Init('61-/admin,1[{"_placeholder":true,"num":0}]'));
  Check(m.PacketType = sioBinaryAck);
  Check(m.NameSpaceIs('/admin'));
  Check(m.DataIs('[{"_placeholder":true,"num":0}]'));
  CheckEqual(m.ID, 1);
  CheckEqual(m.BinaryAttachment, 1);
  Check(m.AddBinaryAttachment(pointer(abc), 3));
  if CheckEqual(length(m.Base64Attachment), 1) then
    CheckEqual(m.Base64Attachment[0], BinToBase64(pointer(abc), 3));
  Check(m.DataDecode(d));
  CheckEqual(d.ToJson, '["YWJj"]');
  // 0 is a valid ID, e.g. the first ack of each socket.io-client socket
  Check(m.Init('20["foo"]'));
  Check(m.PacketType = sioEvent);
  Check(m.NameSpaceIs('/'));
  Check(m.DataIs('["foo"]'));
  CheckEqual(m.ID, 0);
  Check(m.ID <> SIO_NO_ACK);
  Check(m.Init('2/admin,0["bar"]'));
  Check(m.NameSpaceIs('/admin'));
  Check(m.DataIs('["bar"]'));
  CheckEqual(m.ID, 0);
  Check(m.ID <> SIO_NO_ACK);
  Check(m.Init('51-0["baz",{"_placeholder":true,"num":0}]'));
  Check(m.PacketType = sioBinaryEvent);
  CheckEqual(m.BinaryAttachment, 1);
  CheckEqual(m.ID, 0);
  Check(m.ID <> SIO_NO_ACK);
  // our own ack IDs start at 1, and ID 0 should never match a void slot
  sions := TSocketIORemoteNamespace.Create(nil, '', 'sid', '');
  try
    sioacks := 0;
    for i := 1 to 10 do
      CheckEqual(TSocketIORemoteNamespaceHook(sions).GenerateAckId(DoSocketIOAck), i);
    CheckRaised(DoSocketIOAcknowledge, ['30[]'], ESocketIO);
    for i := 1 to 10 do
      DoSocketIOAcknowledge([FormatUtf8('3%[]', [i])]);
    CheckEqual(sioacks, 10);
    CheckRaised(DoSocketIOAcknowledge, ['30[]'], ESocketIO);
    CheckRaised(DoSocketIOAcknowledge, ['31[]'], ESocketIO); // already consumed
    CheckEqual(sioacks, 10);
  finally
    FreeAndNil(sions);
  end;
end;

procedure TNetworkProtocols.DoSocketIOAck(const Message: TSocketIOMessage);
begin
  inc(sioacks);
end;

procedure TNetworkProtocols.DoSocketIOAcknowledge(const Params: array of const);
var
  m: TSocketIOMessage;
  txt: RawUtf8;
begin
  VarRecToUtf8(@Params[0], txt);
  if m.Init(txt) then
    sions.Acknowledge(m);
end;

type
   TMyEnum = (eNone, e1, e2);
const
  MYENUM2TXT: array[TMyEnum] of RawUtf8 = ('', 'one', 'and 2');

const
  // some reference OpenAPI/Swagger definitions
  // - downloaded as openapi-ref.zip since some of those endpoints are unstable
  OpenApiName: array[0 .. 6] of RawUtf8 = (
    'FinTrack',
    'Nakama',  // https://github.com/heroiclabs/nakama
    'Pets2',   // https://petstore.swagger.io/v2/swagger.json
    'Pets3',   // https://petstore3.swagger.io/api/v3/openapi.json
    'Qdrant',  // https://qdrant.github.io/qdrant/redoc/v1.8.x/openapi.json
    'VAS',     // https://platform-api-staging.vas.com/api/v1/swagger.json
    'JTL');    // https://developer.jtl-software.com/_spec/products/erpapi/@1.1-onprem/openapi.json?download

procedure TNetworkProtocols.OpenAPI;
var
  i: PtrInt;
  fn: TFileName;
  key, prev, dto, client: RawUtf8;
  refzip: RawByteString;
  api: TRawUtf8DynArray;
  oa: TOpenApiParser;
  timer: TPrecisionTimer;
begin
  CheckEqual(FindCustomEnum(MYENUM2TXT, 'and 2'), 2);
  CheckEqual(FindCustomEnum(MYENUM2TXT, 'one'), 1);
  CheckEqual(FindCustomEnum(MYENUM2TXT, ''), 0);
  CheckEqual(FindCustomEnum(MYENUM2TXT, 'and'), 0);
  CheckEqual(FindCustomEnum(MYENUM2TXT, 'and 3'), 0);
  for i := 0 to high(RESERVED_KEYWORDS) do
  begin
    key := RESERVED_KEYWORDS[i];
    CheckUtf8(StrComp(pointer(prev), pointer(key)) < 0, key);
    prev := key;
    Check(IsReservedKeyWord(key));
    inc(key[1], 32);    // lowercase first char
    Check(IsReservedKeyWord(key));
    LowerCaseSelf(key); // lowercase all chars
    Check(IsReservedKeyWord(key));
    key := key + 's';
    Check(not IsReservedKeyWord(key));
    Check(not IsReservedKeyWord(UInt32ToUtf8(i)));
  end;
  // the default value of a boolean parameter
  oa := TOpenApiParser.Create('Lookup', OPENAPI_CONCISE);
  try
    oa.ParseJson('{"openapi":"3.0.1","info":{"title":"Herd","version":"1"},' +
      '"paths":{"/lookup":{"get":{"parameters":[' +
      '{"name":"alive","in":"query","schema":{"type":"boolean",' +
      '"default":true}},' +
      '{"name":"all","in":"query","schema":{' +
      '"$ref":"#/components/schemas/Flag"}},' +
      '{"name":"any","in":"query","schema":{"default":false,' +
      '"allOf":[{"$ref":"#/components/schemas/Flag"}]}},' +
      '{"name":"both","in":"query","schema":{' +
      '"allOf":[{"$ref":"#/components/schemas/Flag"}]}},' +
      '{"name":"full","in":"query","schema":{"type":"boolean"}},' +
      '{"name":"brief","in":"query","required":true,' +
      '"schema":{"type":"boolean","default":true}}],' +
      '"responses":{"204":{"description":"Done"}}}}},' +
      '"components":{"schemas":{"Flag":{"type":"boolean","default":true}}}}');
    client := oa.GenerateClientUnit;
    Check(PosEx('Alive: boolean = true', client) <> 0, 'schema');
    Check(PosEx('All: boolean = true', client) <> 0, '$ref');
    Check(PosEx('Any: boolean = false', client) <> 0, 'allOf');
    Check(PosEx('Both: boolean = true', client) <> 0, 'allOf $ref');
    Check(PosEx('Full: boolean = false', client) <> 0, 'no default');
    Check(PosEx('Brief: boolean;', client) <> 0, 'required');
  finally
    oa.Free;
  end;
  SetLength(api, length(OpenApiName));
  for i := 0 to high(OpenApiName) do
    if OpenApiName[i] <> '' then
    begin
      fn := '';
      if PosExChar('.', OpenApiName[i]) = 0 then
        fn := '.json';
      fn := FormatString('%OpenApi%%', [WorkDir, OpenApiName[i], fn]);
      api[i] := StringFromFile(fn);
      if api[i] <> '' then
        continue; // already downloaded
      if refzip <> '' then
        continue; // download .zip once
      refzip := DownloadFile('https://synopse.info/files/openapi-ref.zip');
      if refzip = '' then
        refzip := 'none'
      else if UnZipMemAll(refzip, WorkDir) then // one url to rule them all
        api[i] := StringFromFile(fn); // try once
    end;
  for i := 0 to high(api) do
    if api[i] <> '' then
    begin
      timer.Start;
      oa := TOpenApiParser.Create(OpenApiName[i]);
      try
        //oa.Options := oa.Options + [opoGenerateStringType];
        //oa.Options := oa.Options + OPENAPI_CONCISE;
        //oa.Options := oa.Options + [opoNoEnum];
        //oa.Options := oa.Options + [opoGenerateOldDelphiCompatible];
        //oa.Options := oa.Options + [opoClientOnlySummary];
        //oa.Options := oa.Options + [opoDtoNoDescription, opoClientNoDescription];
        //oa.Options := oa.Options + [opoDtoNoReduce];
        //oa.Options := oa.Options + [opoDtoReduceNamed];
        oa.ParseJson(api[i]);
        // ensure there was something properly parsed
        Check(oa.Version <> oavUnknown, 'version');
        Check(oa.Title <> '', 'title');
        Check(oa.Operations <> nil, 'operations');
        // generate the dto/client units
        dto := oa.GenerateDtoUnit;
        client := oa.GenerateClientUnit;
        Check((opoGenerateSingleApiUnit in oa.Options) or (dto <> ''), 'dto');
        Check(client <> '', 'client');
        {$ifdef OSLINUX}
        //oa.ExportToDirectory('/home/ab/dev/lib2/test/');
        {$endif OSLINUX}
        //ConsoleWrite(dto);
        //ConsoleWrite(client);
      finally
        oa.Free;
      end;
      NotifyTestSpeed('%', [OpenApiName[i]], 0, length(dto) + length(client), @timer);
    end;
  // deduplicate only inlined types with the very same simple fields
  oa := TOpenApiParser.Create('Report', [opoDtoNoReduceNested]);
  try
    oa.ParseJson('{"openapi":"3.0.0","info":{"title":"Report","version":"1"},' +
      '"paths":{},"components":{"schemas":{"Report":{"type":"object",' +
      '"properties":{"done":{"type":"object","properties":{' +
      '"description":{"type":"string"}}},"target":{"type":"object",' +
      '"properties":{"address":{"type":"string"}}},' +
      '"next":{"type":"object","properties":{' +
      '"description":{"type":"string"}}},' +
      '"owner":{"type":"object","properties":{' +
      '"user_id":{"type":"string"}}},' +
      '"author":{"type":"object","properties":{' +
      '"userId":{"type":"string"}}}}}}}}');
    dto := oa.GenerateDtoUnit;
    CheckEqual(CountOccurrences('Description: RawUtf8;', dto), 1, 'same');
    CheckEqual(CountOccurrences('Address: RawUtf8;', dto), 1, 'other');
    CheckEqual(CountOccurrences('UserId: RawUtf8;', dto), 2, 'JSON names');
  finally
    oa.Free;
  end;
  // YAML dispatch smoke test: TOpenApiParser must produce identical output
  // for a YAML spec and its JSON counterpart when consumed via ParseYaml/
  // ParseFile. Covers the spec-approved invariant behind mopenapi's .yaml
  // support.
  OpenApiYamlDispatch;
end;

procedure TNetworkProtocols.OpenApiYamlDispatch;
const
  YAML_SPEC: RawUtf8 =
    'openapi: 3.0.0'#10 +
    'info:'#10 +
    '  title: DispatchTest'#10 +
    '  version: 1.0.0'#10 +
    'paths:'#10 +
    '  /ping:'#10 +
    '    get:'#10 +
    '      operationId: ping'#10 +
    '      responses:'#10 +
    '        "200":'#10 +
    '          description: OK'#10 +
    'components:'#10 +
    '  schemas:'#10 +
    '    Info:'#10 +
    '      type: object'#10 +
    '      properties:'#10 +
    '        name:'#10 +
    '          type: string'#10;
  JSON_SPEC: RawUtf8 =
    '{"openapi":"3.0.0",' +
    '"info":{"title":"DispatchTest","version":"1.0.0"},' +
    '"paths":{"/ping":{"get":{"operationId":"ping",' +
    '"responses":{"200":{"description":"OK"}}}}},' +
    '"components":{"schemas":{"Info":{"type":"object",' +
    '"properties":{"name":{"type":"string"}}}}}}';
var
  oaY, oaJ, oaF: TOpenApiParser;
  dtoY, dtoJ, dtoF, clientY, clientJ, clientF: RawUtf8;
  fn: TFileName;
begin
  oaY := TOpenApiParser.Create('DispatchTest');
  oaJ := TOpenApiParser.Create('DispatchTest');
  oaF := TOpenApiParser.Create('DispatchTest');
  try
    oaY.ParseYaml(YAML_SPEC);
    oaJ.ParseJson(JSON_SPEC);
    dtoY := oaY.GenerateDtoUnit;
    dtoJ := oaJ.GenerateDtoUnit;
    CheckEqual(dtoY, dtoJ);
    Check(dtoY <> '', 'yaml dto');
    Check(dtoJ <> '', 'json dto');
    clientY := oaY.GenerateClientUnit;
    clientJ := oaJ.GenerateClientUnit;
    CheckEqual(clientY, clientJ);
    Check(clientY <> '', 'yaml client');
    Check(clientJ <> '', 'json client');
    // ParseFile with .yaml extension must dispatch to the YAML path
    check(DirectoryExists(TempDir), 'tempdir1');
    fn := TempDir + 'test.openapi.dispatch.yaml';
    FileFromString(YAML_SPEC, fn);
    try
      oaF.Name := 'DispatchTest'; // match oaY so outputs are comparable
      oaF.ParseFile(fn);
      dtoF := oaF.GenerateDtoUnit;
      clientF := oaF.GenerateClientUnit;
      CheckEqual(dtoF, dtoY, 'ParseFile(.yaml) dto must equal ParseYaml');
      CheckEqual(clientF, clientY, 'ParseFile(.yaml) client must equal ParseYaml');
    finally
      DeleteFile(fn);
    end;
  finally
    oaY.Free;
    oaJ.Free;
    oaF.Free;
  end;
end;

procedure RtspRegressionTests(proxy: TRtspOverHttpServer; test: TSynTestCase;
  clientcount, steps: integer);
var
  streamer: TCrtSocket;
  req: array of record
    get: THttpSocket;
    post: TCrtSocket;
    stream: TCrtSocket;
    session: RawUtf8;
  end;

  procedure Shutdown;
  var
    r, rmax: PtrInt;
    log: ISynLog;
    timer, one: TPrecisionTimer;
  begin
    proxy.LogClass.EnterLocal(log, proxy, 'Shutdown');
    // first half deletes POST first, second half deletes GET first
    timer.Start;
    rmax := clientcount - 1;
    for r := 0 to rmax shr 1 do
      req[r].post.Free;
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests SHUTDOWN 1 %', [timer.Stop], proxy);
    timer.Start;
    req[0].stream.Free; // validates remove POST when RTSP already down
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests SHUTDOWN 2 %', [timer.Stop], proxy);
    timer.Start;
    for r := (rmax shr 1) + 1 to rmax do
      req[r].get.Free;
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests SHUTDOWN 3 %', [timer.Stop], proxy);
    timer.Start;
    for r := 0 to rmax shr 1 do
      req[r].get.Free;
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests SHUTDOWN 4 %', [timer.Stop], proxy);
    timer.Start;
    for r := (rmax shr 1) + 1 to rmax do
      req[r].post.Free;
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests SHUTDOWN 5 %', [timer.Stop], proxy);
    timer.Start;
    sleep(10);
    //proxy.Shutdown; // don't make any difference
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests SHUTDOWN 6 %', [timer.Stop], proxy);
    for r := 1 to rmax do
    begin
      one.Start;
      //req[r].stream.OnLog := TSynLog.DoLog;
      req[r].stream.Free;
      if log <> nil then
        log.Log(sllCustom1, 'RegressionTests SHUTDOWN 6-% %', [r, one.Stop], proxy);
    end;
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests % SHUTDOWN 7 %', [timer.Stop], proxy);
    timer.Start;
    streamer.Free;
    if log <> nil then
      log.Log(sllCustom1, 'RegressionTests ENDED %', [timer.Stop], proxy);
  end;

var
  rmax, r, i: PtrInt;
  res: TNetResult;
  raw: integer;
  text: RawUtf8;
  log: ISynLog;
begin
  // here we follow the steps and content stated by https://goo.gl/CX6VA3
  proxy.LogClass.EnterLocal(log, proxy, 'Tests');
  if (proxy = nil) or
     (proxy.RtspServer <> '127.0.0.1') then
    test.Check(false, 'expect a running proxy on 127.0.0.1')
  else
  try
    if CpuThreads < 8 then
      Sleep(50); // seems mandatory from LUTI regression tests
    rmax := clientcount - 1;
    streamer := TCrtSocket.Bind(proxy.RtspPort);
    try
      if log <> nil then
        log.Log(sllCustom1, 'RegressionTests % GET', [clientcount], proxy);
      SetLength(req, clientcount);
      for r := 0 to rmax do
        with req[r] do
        begin
          session := RandomIdentifier(20 + r and 15);
          get := THttpSocket.Open('localhost', proxy.Server.Port, nlTcp, 1000);
          get.SndLow('GET /sw.mov HTTP/1.0'#13#10 +
                     'User-Agent: QTS (qtver=4.1;cpu=PPC;os=Mac 8.6)'#13#10 +
                     'x-sessioncookie: ' + session + #13#10 +
                     'Accept: ' + RTSP_MIME + #13#10 +
                     'Pragma: no-cache'#13#10 +
                     'Cache-Control: no-cache'#13#10#13#10);
          get.CreateSockIn; // much faster process
          get.SockRecvLn(text);
          test.CheckEqual(text, 'HTTP/1.0 200 OK');
          get.GetHeader(false);
          get.CloseSockIn; // buffer not needed from now on
          test.CheckUtf8(hfConnectionClose in get.Http.HeaderFlags,
            'flags=%', [ToText(get.Http.HeaderFlags)]);
          test.Check(get.SockConnected, 'conn');
          test.CheckEqual(get.Http.ContentType, RTSP_MIME);
        end;
      if log <> nil then
        log.Log(sllCustom1, 'RegressionTests % POST', [clientcount], proxy);
      if CpuThreads < 8 then
        Sleep(50); // seems mandatory from LUTI regression tests
      for r := 0 to rmax do
        with req[r] do
        begin
          test.Check(get.SockConnected);
          post := TCrtSocket.Open('localhost', proxy.Server.Port);
          post.SndLow('POST /sw.mov HTTP/1.0'#13#10 +
            'User-Agent: QTS (qtver=4.1;cpu=PPC;os=Mac 8.6)'#13#10 +
            'x-sessioncookie: ' + session + #13#10 +
            'Content-Type: ' + RTSP_MIME + #13#10 +
            'Pragma: no-cache'#13#10 +
            'Cache-Control: no-cache'#13#10 +
            'Content-Length: 32767'#13#10 +
            'Expires: Sun, 9 Jan 1972 00:00:00 GMT'#13#10#13#10);
          if log <> nil then
            log.Log(sllTrace, 'req[%].get=% connected=%',
              [r, get.Sock, get.SockConnected], proxy);
          test.Check(get.SockConnected);
          stream := streamer.AcceptIncoming(nil, {async=}false);
          if stream = nil then
          begin
            test.Check(false);
            exit;
          end;
          stream.Sock.SetLinger(-1); // otherwise shutdown takes 40ms with epoll
          test.Check(get.SockConnected);
          test.Check(post.SockConnected);
        end;
      for i := 0 to steps do
      begin
        if log <> nil then
          log.Log(sllCustom1, 'RegressionTests % RUN #%', [clientcount, i], proxy);
        // send a RTSP command once in a while to the POST request
        if i and 7 = 0 then
        begin
          for r := 0 to rmax do
            req[r].post.SndLow(
              'REVTQ1JJQkUgcnRzcDovL3R1Y2tydS5hcHBsZS5jb20vc3cubW92IFJUU1AvMS4w'#13#10 +
              'DQpDU2VxOiAxDQpBY2NlcHQ6IGFwcGxpY2F0aW9uL3NkcA0KQmFuZHdpZHRoOiAx'#13#10 +
              'NTAwMDAwDQpBY2NlcHQtTGFuZ3VhZ2U6IGVuLVVTDQpVc2VyLUFnZW50OiBRVFMg'#13#10 +
              'KHF0dmVyPTQuMTtjcHU9UFBDO29zPU1hYyA4LjYpDQoNCg=='); 
          for r := 0 to rmax do
          begin
            text := req[r].stream.SockReceiveString(@res, @raw);
            test.CheckUtf8(text =
              'DESCRIBE rtsp://tuckru.apple.com/sw.mov RTSP/1.0'#13#10 +
              'CSeq: 1'#13#10 +
              'Accept: application/sdp'#13#10 +
              'Bandwidth: 1500000'#13#10 +
              'Accept-Language: en-US'#13#10 +
              'User-Agent: QTS (qtver=4.1;cpu=PPC;os=Mac 8.6)'#13#10#13#10,
              'describe res=% raw=%', [_NR[res], raw]);
          end;
        end;
        // stream output should be redirected to the GET request
        for r := 0 to rmax do
          req[r].stream.SndLow(req[r].session); // session text as video stream
        if log <> nil then
          log.Log(sllCustom1, 'RegressionTests % RUN #% SndLow',
            [clientcount, i], proxy);
        for r := 0 to rmax do
          with req[r] do
          begin
            text := get.SockReceiveString(@res, @raw);
            //if log <> nil then
            //  log.Log(sllCustom1, 'RegressionTests % #%/% received %',
            //    [clientcount, r, rmax, text], proxy);
            test.CheckUtf8(text = session, 'session res=% raw=%', [_NR[res], raw]);
          end;
      end;
      if log <> nil then
        log.Log(sllCustom1, 'RegressionTests % SHUTDOWN', [clientcount], proxy);
    finally
      Shutdown;
      //sleep(1000); // ensure all client sockets are detected as closed
    end;
  except
    on E: Exception do
      test.FailedRaised(E);
  end;
end;

procedure TNetworkProtocols.DoRtspOverHttp(options: TAsyncConnectionsOptions;
  const aRtspPort, aHttpPort: RawUtf8);
var
  N: integer;
  proxy: TRtspOverHttpServer;
begin
  {$ifdef OSDARWIN}
  N := 10;
  {$else}
  N := 100;
  {$endif OSDARWIN}
  proxy := TRtspOverHttpServer.Create(
    '127.0.0.1', aRtspPort, aHttpPort, TSynLog, nil, nil, options, {threads=}1);
    // threads=1 is the safest & fastest - but you may set 16 for testing
  try
    proxy.WaitStarted(10);
    RtspRegressionTests(proxy, self, N, 10);
  finally
    proxy.Free;
  end;
end;

const
  //ASYNC_OPTION = ASYNC_OPTION_DEBUG;
  ASYNC_OPTION = ASYNC_OPTION_VERBOSE;

procedure TNetworkProtocols.RTSPOverHTTP;
begin
  //RunWait; // let the Tunnel stuff close down
  DoRtspOverHttp(ASYNC_OPTION, '3997', '3996');
end;

procedure TNetworkProtocols.RTSPOverHTTPBufferedWrite;
begin
  DoRtspOverHttp(ASYNC_OPTION + [acoWritePollOnly], '3999', '3998');
end;

type
  TWebSocketBroadcastTask = class
  public
    Server: TWebSocketAsyncServer;
    Connected, Done: TSynEvent;
    Sent: integer;
    ConnHandle: TConnectionAsyncHandle; // set by WebSocketConnect
    constructor Create(aServer: TWebSocketAsyncServer);
    destructor Destroy; override;
    procedure Broadcast(Sender: TObject);
    procedure WebSocketConnect(Sender: TWebSocketAsyncConnection);
  end;

constructor TWebSocketBroadcastTask.Create(
  aServer: TWebSocketAsyncServer);
begin
  inherited Create;
  Server := aServer;
  Connected := TSynEvent.Create;
  Done := TSynEvent.Create;
end;

destructor TWebSocketBroadcastTask.Destroy;
begin
  Done.Free;
  Connected.Free;
  inherited Destroy;
end;

procedure TWebSocketBroadcastTask.Broadcast(Sender: TObject);
var
  frame: TWebSocketFrame;
begin
  frame.opcode := focText;
  frame.content := [];
  frame.tix := 0;
  frame.payload := '{"ping":1}';
  Sent := Server.WebSocketBroadcast(frame, nil, {timeout=}0);
  TSynLog.Add.Log(sllTrace, 'Broadcast: sent=%', [Sent], self);
  Done.SetEvent;
end;

procedure TWebSocketBroadcastTask.WebSocketConnect(
  Sender: TWebSocketAsyncConnection);
begin
  // DoConnect() is called after the 101 response has been written,
  // fProcess has been created, ProcessStart() called and state set to wpsRun
  ConnHandle := Sender.Handle;
  Connected.SetEvent;
  // each broadcast is synchronized with an actual WebSocket upgrade
end;

procedure TNetworkProtocols.DoTWebSocketAsyncServer(Sender: TObject);
const
  EMPTY_PONG: array[0..1] of byte = ($8a, 0);
var
  server: TWebSocketAsyncServerRest;
  bcast: TWebSocketBroadcastTask;
  csp: TCrtSocketPending;
  client: TCrtSocket;
  sock: TNetSocket;
  rounds, i: PtrInt;
  endtix: cardinal;
  sent: integer; // not PtrInt
  wedged: boolean;
  status, line: RawUtf8;

  function Broadcast(const msg: RawUtf8): boolean;
  begin
    bcast.Connected.ResetEvent;
    bcast.Sent := -1;
    RunTask(bcast.Broadcast, msg);
    result := CheckUtf8(bcast.Done.WaitFor(5000), '% timeout', [msg]);
    if not result then
      // a task stuck in WebSocketBroadcast() may still reference both
      // bcast and server, so don't attempt to free them below
      wedged := true;
  end;

begin
  DoTWebProcessInFrame;
  wedged := false;
  sent := 0;
  if fOwner.MultiThread then
    rounds := 20
  else
    rounds := 50;
  server := TWebSocketAsyncServerRest.Create(
    '8897', nil, nil, 'wsbcast', 2, '', '', {ajax=}true, [], TSynLog);
  server.WaitStarted(10);
  bcast := TWebSocketBroadcastTask.Create(server);
  server.OnWebSocketConnect := bcast.WebSocketConnect;
  try
    // first check that broadcasting with no WebSocket connection is harmless
    Broadcast('WebSocket broadcast empty');
    CheckEqual(bcast.Sent, 0, 'broadcast without client');
    for i := 1 to rounds do
    begin
      TSynLog.Add.Log(sllTrace, 'WebSocketAsyncServer: client #%', [i], self);
      client := TCrtSocket.Open('127.0.0.1', '8897', nlTcp, 5000);
      try
        client.SockSend([ // SockSend() appends the final CRLF
          'GET / HTTP/1.1'#13#10'Host: 127.0.0.1'#13#10,
          'Upgrade: websocket'#13#10'Connection: Upgrade'#13#10,
          'Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ=='#13#10,
          'Sec-WebSocket-Version: 13'#13#10,
          'Sec-WebSocket-Protocol: synopsejson'#13#10]);
        client.SockSendFlush;
        // a deadlocked server would not answer any new connection
        try
          client.SockRecvLn(status);
        except
          on E: ENetSock do
          begin
            wedged := E.LastError = nrTimeout;
            StringToUtf8(E.Message, status);
          end;
        end;
        if not CheckUtf8(IdemPChar(pointer(status), 'HTTP/1.1 101'),
            'upgrade %', [status]) then
          break;
        // Consume the whole HTTP upgrade response. Reading only the status
        // line would make SockReceivePending() below see the remaining HTTP
        // headers instead of the WebSocket frame.
        repeat
          client.SockRecvLn(line);
        until line = '';
        // The HTTP response may reach us just before the server executes
        // DoConnect(), so explicitly wait until fProcess is fully initialized.
        if not Check(bcast.Connected.WaitFor(5000), 'websocket connected') then
          break;
        // On slow systems (e.g. RPi), the first read may finish the WebSocket
        // upgrade before the connection is registered.
        endtix := GetTickSec + 5;
        while (server.Async.ConnectionFind(bcast.ConnHandle) = nil) and
              (GetTickSec <= endtix) do
          SleepHiRes(1);
        if not Check(server.Async.ConnectionFind(bcast.ConnHandle) <> nil,
            'websocket registered') then
          break;
        // Run one broadcast from the shared test thread pool now that this
        // connection is known to be a fully initialized WebSocket.
        // From the second iteration onward, the preceding client has just
        // been reset, so this broadcast may also exercise SendDirect() on
        // that stale/reset connection.
        Broadcast('WebSocket broadcast');
        if not Check(bcast.Sent > 0, 'broadcast sent') then
          break;
        inc(sent, bcast.Sent);
        // Now that all HTTP headers have been consumed, pending input really
        // is the WebSocket frame emitted by the task above.
        csp := client.SockReceivePending(1000);
        if not Check(csp in [cspDataAvailable, cspDataAvailableOnClosedSocket],
            'broadcast received') then
          break;
        if i = 1 then
          Check(server.Async.Sockets.WriteNoClose(server.Async.ConnectionFind(
            bcast.ConnHandle), @EMPTY_PONG, SizeOf(EMPTY_PONG), 1000), 'write pong');
        // Leave the WebSocket frame unread and force a RST. The next
        // WebSocketBroadcast() should survive an eventual failed Write().
        sock := client.Sock;
        client.Sock := NO_SOCKET; // Free must not close a reused socket handle
        sock.SetLinger(0); // 0 = abortive close (TCP RST)
        sock.Close;
      finally
        client.Free;
      end;
      if wedged then
        break;
    end;
    if not wedged then
      // The last client has no following upgrade to trigger another broadcast.
      // Explicitly broadcast once more immediately after its RST so that the
      // final reset peer gets the same deadlock regression coverage.
      Broadcast('WebSocket broadcast after reset');
    CheckUtf8(sent >= rounds, 'sent=%', [sent]);
  finally
    server.OnWebSocketConnect := nil;
    if not wedged then
    begin
      // no background task can reference bcast/server now
      server.Free;
      bcast.Free;
    end;
    // Intentionally leak these objects on the regression failure path:
    // a task blocked inside WebSocketBroadcast() still references both.
    // Trying to destroy the server here could reproduce the same deadlock
    // on the test thread and prevent the test suite from reporting it.
  end;
end;

// Regression tests for #743 and #750: early async replies and reset peers.
type
  THttpAsyncResponseRegression = class
  public
    Server: THttpAsyncServer;
    Worker: TLoggedWorkThread;
    ReadStarted, AnswerStarted, ReleaseRead, ReleaseAnswer, AnswerDone: TSynEvent;
    Handle: TConnectionAsyncHandle;
    DelayMS: integer;
    ResetPeer: boolean;
    BigBody, RequestError, AnswerError: RawUtf8;
    constructor Create;
    destructor Destroy; override;
    procedure Reset;
    function OnRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure Answer(Sender: TObject);
  end;

constructor THttpAsyncResponseRegression.Create;
begin
  inherited Create;
  ReadStarted := TSynEvent.Create;
  AnswerStarted := TSynEvent.Create;
  ReleaseRead := TSynEvent.Create;
  ReleaseAnswer := TSynEvent.Create;
  AnswerDone := TSynEvent.Create;
end;

destructor THttpAsyncResponseRegression.Destroy;
begin
  // The caller has joined and freed Worker before destroying this context.
  AnswerDone.Free;
  ReleaseAnswer.Free;
  ReleaseRead.Free;
  AnswerStarted.Free;
  ReadStarted.Free;
  inherited Destroy;
end;

procedure THttpAsyncResponseRegression.Reset;
begin
  ReadStarted.ResetEvent;
  AnswerStarted.ResetEvent;
  ReleaseRead.ResetEvent;
  ReleaseAnswer.ResetEvent;
  AnswerDone.ResetEvent;
  RequestError := '';
  AnswerError := '';
end;

procedure THttpAsyncResponseRegression.Answer(Sender: TObject);
begin
  try
    AnswerStarted.SetEvent;
    if ResetPeer and
       not ReleaseAnswer.WaitFor(5000) then
      ESynLogSilent.RaiseU('reset was not signaled to answer worker');
    if ResetPeer then
      Server.AsyncResponse(Handle, BigBody, BINARY_CONTENT_TYPE)
    else
      Server.AsyncResponse(Handle, 'early', TEXT_CONTENT_TYPE);
  except
    on E: Exception do
      StringToUtf8(E.Message, AnswerError);
  end;
  AnswerDone.SetEvent;
end;

function THttpAsyncResponseRegression.OnRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := HTTP_SUCCESS;
  if Ctxt.Url = '/alive' then
  begin
    Ctxt.OutContent := 'alive';
    exit;
  end;
  Handle := (Ctxt as THttpServerRequest).AsyncHandle;
  Worker := TLoggedWorkThread.Create(TSynLog, 'async-response-regression',
    self, Answer, {suspended=}false, {ManualWaitForAndFree=}true);
  // The read lock is still held throughout this handler. Make sure the
  // answering worker was actually scheduled before holding it for > 40ms.
  if not AnswerStarted.WaitFor(5000) then
    RequestError := 'answer worker did not start';
  ReadStarted.SetEvent;
  if ResetPeer and
     not ReleaseRead.WaitFor(5000) then
    RequestError := 'client reset was not signaled to handler';
  SleepHiRes(DelayMS);
  result := HTTP_ASYNCRESPONSE;
end;

type
  THttpAsyncPortTestListener = class(THttpAsyncPortListener);

  THttpAsyncPortTestServer = class(THttpAsyncServer)
  public
    MainCalls: integer;
    function MainRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure SimpleRequest(var Http: THttpRequestContext);
    function CallbackPort: RawUtf8;
  end;

const
  HTTP_CALLBACK_RESPONSE: RawUtf8 = 'HTTP/1.0 200 OK'#13#10 +
    'Content-Length: 2'#13#10'Connection: close'#13#10#13#10'ok';

function THttpAsyncPortTestServer.MainRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  LockedInc32(@MainCalls);
  result := HTTP_NOTFOUND;
end;

procedure THttpAsyncPortTestServer.SimpleRequest(var Http: THttpRequestContext);
begin
  Http.Content := HTTP_CALLBACK_RESPONSE;
end;

function THttpAsyncPortTestServer.CallbackPort: RawUtf8;
begin
  result := THttpAsyncPortTestListener(fHttp10Listener).fListener.Port;
end;

procedure TNetworkProtocols.DoHttpAsyncPort(Sender: TObject);
var
  srv: THttpAsyncPortTestServer;
  client: TNetSocket;
  reply: RawByteString;

  procedure Request(const Headers: RawUtf8);
  begin
    if not Check(NewTcpClientSocket('127.0.0.1', srv.CallbackPort, 5000,
             client) = nrOk, 'connect to the callback port') then
      exit;
    try
      Check(client.SendAll(pointer(Headers), length(Headers)) = nrOk);
      SetLength(reply, length(HTTP_CALLBACK_RESPONSE));
      Check(client.RecvAll(5000, pointer(reply), length(reply)) = nrOk);
      CheckEqual(reply, HTTP_CALLBACK_RESPONSE, 'one complete callback response');
      Check(client.RecvWait(5000, reply) = nrClosed, 'callback closes after send');
    finally
      client.Close;
    end;
  end;

begin
  srv := THttpAsyncPortTestServer.Create('127.0.0.1:0', nil, nil, 'http-port',
    2, 30000, [hsoEnablePipelining]);
  try
    // Ensure even small replies take the deferred write path.
    srv.Async.Sockets.Options := srv.Async.Sockets.Options + [paoWritePollOnly];
    srv.OnRequest := srv.MainRequest;
    srv.AddHttpPort('127.0.0.1:0', srv.SimpleRequest);
    Request('GET / HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
    Request('GET / HTTP/1.1'#13#10'Host: localhost'#13#10#13#10 +
            'GET / HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
    Request('POST / HTTP/1.1'#13#10'Host: localhost'#13#10 +
      'Content-Length: 10'#13#10#13#10); // reply before the client sends a body
    CheckEqual(srv.MainCalls, 0, 'callback requests bypass the main handler');
  finally
    srv.Free;
  end;
end;

type
  TAcmeHttpTestClient = class(TAcmeLetsEncryptClient)
  public
    constructor CreateFixture;
  end;

  TAcmeHttpTestServer = class(TAcmeLetsEncryptServer)
  public
    procedure RejectPublish(Client: TAcmeLetsEncryptClient;
      const Credential: TNetTlsCredential);
  end;

procedure TAcmeHttpTestServer.RejectPublish(Client: TAcmeLetsEncryptClient;
  const Credential: TNetTlsCredential);
begin
  raise ESynLogSilent.Create('Test publication failure');
end;

constructor TAcmeHttpTestClient.CreateFixture;
begin
  // Only MatchAny() and GetChallenge() are used. No account or CA is contacted.
  AddRawUtf8(fSubject, 'example.org');
  SetLength(fChallenges, 1);
  fChallenges[0].Token := 'test-token';
  fChallenges[0].Key := 'test-key-authorization';
end;

procedure TNetworkProtocols.DoAcmeHttpPort(Sender: TObject);
var
  srv: THttpAsyncPortTestServer;
  acme: TAcmeHttpTestServer;
  port: RawUtf8;
  mode: integer;

  procedure Request(const Method, Target, Host: RawUtf8; Status: integer;
    const Location: RawUtf8 = ''; const Body: RawUtf8 = ''; BodyLen: integer = 0);
  var
    c: TNetSocket;
    req, part: RawByteString;
    response: RawUtf8;
    res: TNetResult;
    pos: PtrInt;
  begin
    if not Check(NewTcpClientSocket('127.0.0.1', port, 2000, c) = nrOk) then
      exit;
    try
      req := Method + ' ' + Target + ' HTTP/1.1'#13#10'Host: ' + Host + #13#10#13#10;
      if not Check(c.SendAll(pointer(req), length(req)) = nrOk) then
        exit;
      repeat
        res := c.RecvWait(2000, part);
        if res = nrOk then
          Append(response, part);
      until res <> nrOk;
      Check(res = nrClosed, 'HTTP-01 closes after replying');
      Check(StartWithExact(response, 'HTTP/1.0 ' + UInt32ToUtf8(Status) + ' '));
      Check(PosEx('Content-Length: ' + UInt32ToUtf8(BodyLen) + #13#10, response) > 0);
      if Location <> '' then
        Check(PosEx('Location: ' + Location + #13#10, response) > 0)
      else
        Check(PosEx('Location: ', response) = 0);
      pos := PosEx(#13#10#13#10, response);
      if Check(pos > 0) then
        CheckEqual(copy(response, pos + 4, MaxInt), Body);
    finally
      c.Close;
    end;
  end;

begin
  for mode := 0 to 1 do
  begin
    srv := nil;
    acme := nil;
    try
      if mode = 0 then
      begin
        acme := TAcmeHttpTestServer.Create(TSynLog, TempDir, '', '', '',
          nil, -1, '127.0.0.1:0');
        acme.HttpServer.WaitStarted;
        port := acme.HttpServer.Sock.Port;
      end
      else
      begin
        srv := THttpAsyncPortTestServer.Create('127.0.0.1:0', nil, nil, 'acme',
          2, 30000, [hsoEnableTls], TSynLog);
        acme := TAcmeHttpTestServer.CreateAsync(srv, TempDir, '0');
        Check(acme.HttpServer = nil, 'ACME shares the async server');
        CheckEqual(THttpAsyncPortTestListener(srv.fHttp10Listener).fListener.Server,
          '127.0.0.1', 'ACME inherits the HTTPS bind address');
        port := srv.CallbackPort;
      end;
      acme.RenewBeforeEndDays := 0;
      ObjArrayAdd(acme.fClient, TAcmeHttpTestClient.CreateFixture);
      Request('GET', '/packages?test=1', 'example.org:8080', HTTP_MOVEDPERMANENTLY,
        'https://example.org/packages?test=1');
      Request('GET', ACME_CHALLENGE_PATH + 'test-token', 'example.org', HTTP_NOTFOUND);
      acme.fClientsRenewing := true;
      Request('GET', ACME_CHALLENGE_PATH + 'test-token', 'EXAMPLE.ORG:8080',
        HTTP_SUCCESS, '', 'test-key-authorization', 22);
      Request('HEAD', ACME_CHALLENGE_PATH + 'test-token', 'example.org',
        HTTP_SUCCESS, '', '', 22);
      Request('GET', ACME_CHALLENGE_PATH + 'unknown', 'example.org', HTTP_NOTFOUND);
      Request('GET', ACME_CHALLENGE_PATH + 'test-token', 'other.example', HTTP_NOTFOUND);
      Check(acme.Redirect('example.org', 'https://repo.example.org/'));
      Request('POST', '/packages', 'example.org', HTTP_PERMANENTREDIRECT,
        'https://repo.example.org/');
    finally
      if acme <> nil then
        acme.fClientsRenewing := false;
      if srv <> nil then
        srv.Free // also owns and frees the ACME instance
      else
        acme.Free;
    end;
  end;
  DoAcmeCredential;
end;

procedure TNetworkProtocols.DoAcmeCredential;
const
  ALGO = 'x509-es256-int'; // force the native X.509 factory even with OpenSSL loaded
  PWD = 'acme-native-test';
var
  folder, domain, accountFile, certFile, keyFile, tmpCert, tmpKey: TFileName;
  acme: TAcmeHttpTestServer;
  srv: THttpAsyncPortTestServer;
  client: TAcmeHttpTestClient;
  factory: TCryptCertAlgo;
  account, leaf1, leaf2: ICryptCert;
  saved, pem1, pem2, key1, key2: RawByteString;
  tls: TNetTlsContext;
  old, current: INetTls;
  rejected, hasTls, bak: boolean;

  procedure Stage(const Pem, Key: RawByteString);
  begin
    Check(FileFromString(Pem, tmpCert));
    Check(FileFromString(Key, tmpKey));
  end;

  procedure CheckPeer(const Expected: ICryptCert);
  var
    socket: TNetSocket;
    secure: INetTls;
    context: TNetTlsContext;
  begin
    {$ifdef FPCPOSIX}
    if IsDebuggerPresent then // SIGPIPE is not debugger friendly
      exit;
    {$endif FPCPOSIX}
    socket := nil;
    if not Check(NewTcpClientSocket('127.0.0.1', srv.Sock.Port, 5000,
      socket) = nrOK) then
      exit;
    try
      InitNetTlsContext(context);
      context.IgnoreCertificateErrors := true;
      secure := NewNetTls;
      secure.AfterConnection(socket, context, 'example.org');
      Check(secure.GetRawCert = Expected.Save(cccCertOnly, '', ccfBinary),
        'the listener must serve the selected ACME leaf');
    finally
      secure := nil;
      socket.ShutdownAndClose(false);
    end;
  end;

begin
  folder := EnsureDirectoryExists(TempDir + 'acme-native-credential');
  domain := folder + 'example.org';
  accountFile := domain + '.acme.pem';
  certFile := domain + '.crt.pem';
  keyFile := domain + '.key.pem';
  tmpCert := certFile + '.tmp';
  tmpKey := keyFile + '.tmp';
  DeleteFile(accountFile);
  DeleteFile(certFile);
  DeleteFile(keyFile);
  DeleteFile(tmpCert);
  DeleteFile(tmpKey);
  DeleteFile(certFile + '.acme-bak');
  DeleteFile(keyFile + '.acme-bak');
  acme := nil;
  srv := nil;
  try
    Check(FileFromString('{"contact":"mailto:test@example.org",' +
      '"subjects":["example.org"]}', domain + '.json'));
    hasTls := Assigned(NewNetTls);
    {$ifdef OSWINDOWS}
    // SChannel may exist even when native PEM/CNG import is unavailable (Wine)
    if hasTls and (@NewNetTls = @NewSChannelNetTls) then
      hasTls := (OSVersion >= wSeven) and
                not (wsWeakCng in WindowsSpecs);
    {$endif OSWINDOWS}
    if hasTls then
    begin
      current := NewNetTls;
      hasTls := current <> nil;
      current := nil;
    end;
    if hasTls then
    begin
      srv := THttpAsyncPortTestServer.Create('127.0.0.1:0', nil, nil, 'acme-native',
        2, 30000, [hsoEnableTls], TSynLog);
      acme := TAcmeHttpTestServer.CreateAsync(srv, folder, '0', '', ALGO, PWD);
    end
    else
      acme := TAcmeHttpTestServer.Create(TSynLog, folder, '', ALGO, PWD,
        nil, -1, '127.0.0.1:0');
    acme.RenewBeforeEndDays := 0; // no CA or external HTTP request
    acme.LoadFromKeyStoreFolder;
    CheckEqual(length(acme.Client), 1);
    factory := CertAlgo(ALGO);
    if not Check(factory <> nil) then
      exit;
    saved := StringFromFile(accountFile);
    Check(IsPem(saved), 'portable account PEM');
    account := factory.Load(saved, cccCertWithPrivateKey);
    if not Check(account <> nil) then
      exit;
    Check(account.HasPrivateSecret);
    acme.LoadFromKeyStoreFolder;
    Check(StringFromFile(accountFile) = saved, 'account must not be rekeyed');
    // Corrupt accounts must fail without deleting the original or the domain.
    Check(FileFromString('corrupt-account', accountFile));
    rejected := false;
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      try
        acme.LoadFromKeyStoreFolder;
      except
        on E: EAcmeLetsEncrypt do
          rejected := true;
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    Check(rejected, 'an unreadable ACME account was silently replaced');
    Check(StringFromFile(accountFile) = 'corrupt-account');
    CheckEqual(length(acme.Client), 1);
    Check(FileFromString(saved, accountFile));
    if not hasTls then
      exit;
    // First issuance: no credential until validated and published.
    InitNetTlsContext(tls);
    CheckEqual(acme.OnSelectCredential('example.org', @tls, current), 0);
    Check(current = nil);
    client := TAcmeHttpTestClient(acme.Client[0]);
    leaf1 := factory.Generate([cuTlsServer], 'example.org');
    leaf2 := factory.Generate([cuTlsServer], 'example.org');
    if not Check((leaf1 <> nil) and (leaf2 <> nil)) then
      exit;
    pem1 := leaf1.Save(cccCertOnly, '', ccfPem);
    pem2 := leaf2.Save(cccCertOnly, '', ccfPem);
    key1 := leaf1.Save(cccPrivateKeyOnly, PWD, ccfPem);
    key2 := leaf2.Save(cccPrivateKeyOnly, PWD, ccfPem);
    Stage(pem1, key1);
    client.InstallCertificate(tmpCert, tmpKey);
    CheckEqual(acme.OnSelectCredential('example.org', @tls, old), 1);
    Check(old <> nil);
    CheckPeer(leaf1);
    CheckEqual(acme.OnSelectCredential('other.example', @tls, current), 0);
    Check(current = nil);
    // A wrong key must fail preparation without changing either deployed file.
    Stage(pem2, key1);
    rejected := false;
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      try
        client.InstallCertificate(tmpCert, tmpKey);
      except
        rejected := true;
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    Check(rejected, 'ACME accepted a mismatched private key');
    Check(StringFromFile(certFile) = pem1);
    Check(StringFromFile(keyFile) = key1);
    // Fail after BOTH renames, before publishing: exercise the rollback path.
    Stage(pem2, key2);
    acme.fOnPublishCredential := acme.RejectPublish;
    rejected := false;
    try
      try
        client.InstallCertificate(tmpCert, tmpKey);
      except
        on E: ESynLogSilent do
          rejected := true;
      end;
    finally
      acme.fOnPublishCredential := nil;
    end;
    Check(rejected, 'ACME publication failure was ignored');
    Check(StringFromFile(certFile) = pem1);
    Check(StringFromFile(keyFile) = key1);
    Check(not FileExists(certFile + '.acme-bak'));
    Check(not FileExists(keyFile + '.acme-bak'));
    CheckPeer(leaf1);
    // Successful renewal publishes a new retained generation without restart.
    Stage(pem2, key2);
    client.InstallCertificate(tmpCert, tmpKey);
    CheckEqual(acme.OnSelectCredential('example.org', @tls, current), 1);
    Check((current <> nil) and (current <> old));
    CheckPeer(leaf2);
    Check(StringFromFile(certFile) = pem2);
    Check(StringFromFile(keyFile) = key2);
  finally
    current := nil;
    old := nil;
    if srv <> nil then
      srv.Free // owns acme
    else
      acme.Free;
    DeleteFile(domain + '.json');
    DeleteFile(accountFile);
    DeleteFile(certFile);
    DeleteFile(keyFile);
    DeleteFile(tmpCert);
    DeleteFile(tmpKey);
    DeleteFile(certFile + '.acme-bak');
    DeleteFile(keyFile + '.acme-bak');
    FillZero(saved);
    FillZero(key1);
    FillZero(key2);
  end;
end;

procedure TNetworkProtocols.DoHttpAsyncResponses(Sender: TObject);
var
  srv: THttpAsyncServer;
  ctx: THttpAsyncResponseRegression;
  raw: TCrtSocket;
  sock: TNetSocket;
  rounds, i, tested: integer;
  wedged: boolean;
  csp: TCrtSocketPending;

  function ReadOk(const uri, expected: RawUtf8): boolean;
  var
    client: TCrtSocket;
    line, status, body: RawUtf8;
    len: integer;
  begin
    result := false;
    client := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    try
      try
        client.CreateSockIn;
        client.SockSend(['GET ', uri, ' HTTP/1.1'#13#10,
          'Host: 127.0.0.1'#13#10, 'Connection: close'#13#10]);
        client.SockSendFlush;
        csp := client.SockReceivePending(3000);
        if not CheckUtf8(csp in [cspDataAvailable, cspDataAvailableOnClosedSocket],
            '% async response pending=%', [uri, ToText(csp)^]) then
          exit;
        client.SockRecvLn(status);
        if not CheckUtf8(PosEx(' 200 ', status) > 0,
            '% status %', [uri, status]) then
          exit;
        len := -1;
        repeat
          client.SockRecvLn(line);
          if IdemPChar(pointer(line), 'CONTENT-LENGTH:') then
            len := Utf8ToInteger(TrimU(copy(line, 16, 20)), -1);
        until line = '';
        CheckEqual(len, length(expected), 'async content length');
        if len <> length(expected) then
          exit;
        body := client.SockInRead(len);
        CheckEqual(body, expected, 'async content');
        result := body = expected;
      except
        on E: ENetSock do
          CheckUtf8(false, '% network error: %', [uri, E.Message]);
      end;
    finally
      client.Free;
    end;
  end;

  function JoinWorker(const stage: RawUtf8): boolean;
  begin
    result := CheckUtf8(ctx.AnswerDone.WaitFor(8000),
      '% response worker timeout', [stage]);
    if not result then
    begin
      wedged := true; // do not free objects referenced by a stuck worker
      exit;
    end;
    ctx.Worker.WaitFor;
    FreeAndNil(ctx.Worker);
    CheckUtf8(ctx.RequestError = '', '% handler: %', [stage, ctx.RequestError]);
    CheckUtf8(ctx.AnswerError = '', '% answer: %', [stage, ctx.AnswerError]);
  end;

begin
  if fOwner.MultiThread then
    rounds := 4
  else
    rounds := 8;
  ctx := THttpAsyncResponseRegression.Create;
  srv := nil;
  wedged := false;
  try
    srv := THttpAsyncServer.Create('8878', nil, nil, 'asyncissues', 1);
    ctx.Server := srv;
    srv.OnRequest := ctx.OnRequest;
    srv.WaitStarted(10);

    // #743: the answer is produced before OnRequest has released its read
    // lock. The previous 40ms single attempt lost it without any HTTP reply.
    ctx.Reset;
    ctx.ResetPeer := false;
    ctx.DelayMS := 75; // still holds the read lock beyond the former 40ms retry
    ReadOk('/early', 'early');
    if not JoinWorker('#743') then
      exit;

    // #750: repeat large AsyncResponse writes after an abortive client close.
    // A single server read thread remains in OnRequest while RST is sent,
    // keeping the connection available for the response worker to race with
    // the failed send. Check that later, unrelated connections still work.
    ctx.BigBody := RawUtf8OfChar('x', 4 shl 20);
    tested := 0;
    for i := 1 to rounds do
    begin
      ctx.Reset;
      ctx.ResetPeer := true;
      ctx.DelayMS := 5;
      raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
      try
        raw.SockSend(['GET /reset HTTP/1.1'#13#10,
          'Host: 127.0.0.1'#13#10]);
        raw.SockSendFlush;
        if not Check(ctx.ReadStarted.WaitFor(5000),
            '#750 handler entered') then
        begin
          wedged := true;
          break;
        end;
        sock := raw.Sock;
        raw.Sock := NO_SOCKET; // Free must not close a reused socket handle
        sock.SetLinger(0); // abortive close: send TCP RST
        sock.Close;
      finally
        raw.Free;
        ctx.ReleaseRead.SetEvent;
        ctx.ReleaseAnswer.SetEvent;
      end;
      if not JoinWorker('#750') then
        break;
      // let the 100ms GC grace period elapse once, not per reset
      if i = rounds div 2 then
        SleepHiRes(120);
      if not ReadOk('/alive', 'alive') then
        break;
      inc(tested);
    end;
    CheckEqual(tested, rounds, '#750 reset rounds');
  finally
    ctx.ReleaseRead.SetEvent;
    ctx.ReleaseAnswer.SetEvent;
    if not wedged and
       (ctx.Worker <> nil) then
      if ctx.AnswerDone.WaitFor(8000) then
      begin
        ctx.Worker.WaitFor;
        FreeAndNil(ctx.Worker);
      end
      else
        wedged := true;
    if not wedged then
    begin
      srv.Free;
      ctx.Free;
    end;
    // On a genuine deadlock, leaking the server and its worker is safer than
    // freeing objects still used by that worker (as in WSBroadcast above).
  end;
end;

function ChunkedPayloadLen(const raw: RawByteString; out last: boolean): Int64;
var
  p, n, digits: PtrInt;
  size: Int64;
  c: AnsiChar;

  function CrLf(at: PtrInt): boolean;
  begin
    result := (at + 1 <= n) and
              (raw[at] = #13) and
              (raw[at + 1] = #10);
  end;

begin
  // strictly sum the chunk sizes of a raw chunked response: -1 on bad framing
  result := -1;
  last := false;
  p := PosEx(#13#10#13#10, raw);
  if p = 0 then
    exit;
  inc(p, 4);
  n := length(raw);
  result := 0;
  repeat
    size := 0;
    digits := 0;
    while (p <= n) and
          (raw[p] <> #13) do
    begin
      c := raw[p];
      case c of
        '0'..'9':
          size := size * 16 + ord(c) - ord('0');
        'a'..'f':
          size := size * 16 + ord(c) - (ord('a') - 10);
        'A'..'F':
          size := size * 16 + ord(c) - (ord('A') - 10);
      else
        break;
      end;
      inc(digits);
      if digits > 15 then
        break; // Int64 overflow
      inc(p);
    end;
    if (digits = 0) or
       (digits > 15) or
       not CrLf(p) then
      break;
    inc(p, 2);
    if size = 0 then
    begin
      // the last chunk has no trailer here: only a final CRLF
      last := CrLf(p) and
              (p + 1 = n);
      if not last then
        result := -1;
      exit;
    end;
    if (size > n - p - 1) or
       not CrLf(p + size) then
      break; // truncated, or no CRLF after the data
    inc(result, size);
    inc(p, size + 2);
  until false;
  result := -1;
end;

// AsyncResponseEnd() closes the connection from the producer thread: on Linux
// the accepted socket inherits SO_LINGER=5 from the listener, so close() could
// block this thread up to 5 seconds while the client has unread data
type
  THttpAsyncChunkedRegression = class
  public
    Server: THttpAsyncServer;
    Ready: TSynEvent;
    Handle: TConnectionAsyncHandle;
    constructor Create;
    destructor Destroy; override;
    function OnRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    // send a request and wait for its OnRequest
    function Request(Client: TCrtSocket): boolean;
    // retry on acrBackpressure, or until Expected is returned, for 5 seconds
    function Start: THttpAsyncChunkResult;
    function Chunk(const Data: RawByteString): THttpAsyncChunkResult;
    function Pending(Expected: PtrInt): PtrInt;
  end;

constructor THttpAsyncChunkedRegression.Create;
begin
  inherited Create;
  Ready := TSynEvent.Create;
end;

destructor THttpAsyncChunkedRegression.Destroy;
begin
  Ready.Free;
  inherited Destroy;
end;

function THttpAsyncChunkedRegression.OnRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  Handle := (Ctxt as THttpServerRequest).AsyncHandle;
  Ready.SetEvent;
  result := HTTP_ASYNCRESPONSE;
end;

function THttpAsyncChunkedRegression.Request(Client: TCrtSocket): boolean;
begin
  Ready.ResetEvent;
  Client.SndLow('GET /stream HTTP/1.1'#13#10'Host: 127.0.0.1'#13#10#13#10);
  result := Ready.WaitFor(5000);
end;

function THttpAsyncChunkedRegression.Start: THttpAsyncChunkResult;
var
  endtix: Int64;
begin
  endtix := GetTickCount64 + 5000;
  repeat
    result := Server.AsyncResponseStart(Handle, HTTP_SUCCESS, TEXT_CONTENT_TYPE);
    if result <> acrBackpressure then
      break;
    SleepHiRes(1);
  until GetTickCount64 > endtix;
end;

function THttpAsyncChunkedRegression.Chunk(
  const Data: RawByteString): THttpAsyncChunkResult;
var
  endtix: Int64;
begin
  endtix := GetTickCount64 + 5000;
  repeat
    result := Server.AsyncResponseChunk(Handle, pointer(Data), length(Data));
    if result <> acrBackpressure then
      break;
    SleepHiRes(1);
  until GetTickCount64 > endtix;
end;

function THttpAsyncChunkedRegression.Pending(Expected: PtrInt): PtrInt;
var
  endtix: Int64;
begin
  endtix := GetTickCount64 + 5000;
  repeat
    result := Server.AsyncResponsePending(Handle); // -2 if busy
    if result = Expected then
      break;
    SleepHiRes(1);
  until GetTickCount64 > endtix;
end;

// bytes not yet acknowledged by the peer, i.e. what a lingering close() waits for
function UnackedBytes(sock: TNetSocket): integer;
begin
  result := -1; // unknown
  {$ifdef OSLINUX}
  {$ifdef FPC}
  if fpioctl(sock.Socket, TIOCOUTQ, @result) <> 0 then // = SIOCOUTQ
    result := -1;
  {$endif FPC}
  {$endif OSLINUX}
end;

// 1 if SO_LINGER is enabled, 0 if not, -1 if unknown
function LingerOnOff(sock: TNetSocket): integer;
{$ifdef OSLINUX}
{$ifdef FPC}
var
  v: record
    onoff, seconds: integer;
  end;
  len: TSockLen;
{$endif FPC}
{$endif OSLINUX}
begin
  result := -1;
  {$ifdef OSLINUX}
  {$ifdef FPC}
  len := SizeOf(v);
  if fpgetsockopt(sock.Socket, SOL_SOCKET, SO_LINGER, @v, @len) = 0 then
    result := v.onoff;
  {$endif FPC}
  {$endif OSLINUX}
end;

procedure TNetworkProtocols.DoHttpAsyncChunkedClose(Sender: TObject);
const
  PAYLOAD = 64 shl 10; // far more than the client window, less than server buffer
var
  srv: THttpAsyncServer;
  ctx: THttpAsyncChunkedRegression;
  client: TCrtSocket;
  sock: TNetSocket;
  addr: TNetAddr;
  conn: TAsyncConnection;
  line: RawUtf8;
  data, raw: RawByteString;
  r: THttpAsyncChunkResult;
  pending: PtrInt;
  i, unacked, sndbuf: integer;
  start, ms: Int64;
  res: TNetResult;
  last: boolean;
begin
  ctx := THttpAsyncChunkedRegression.Create;
  srv := nil;
  client := nil;
  try
    srv := THttpAsyncServer.Create('127.0.0.1:0', nil, nil, 'asyncchunked', 1);
    srv.OnRequest := ctx.OnRequest;
    srv.WaitStarted(10);
    ctx.Server := srv;
    // a producer waiting for its own source writes nothing for a while: it polls
    // AsyncResponsePending() to know that the client is gone, so the server has
    // to notice a closed peer of an open stream without any write
    client := TCrtSocket.Open('127.0.0.1', srv.Sock.Port, nlTcp, 5000);
    if not Check(ctx.Request(client), 'silent request') or
       CheckFailed(ctx.Start = acrAccepted, 'silent start') then
      exit;
    // 1. the stream stays open while its client reads: once the first chunk
    // was received, a second one is still accepted and delivered
    data := 'silent';
    for i := 1 to 2 do
    begin
      if CheckFailed(ctx.Chunk(data) = acrAccepted, 'silent chunk') then
        exit;
      if i = 1 then
        repeat
          client.SockRecvLn(line); // response headers
        until line = '';
      client.SockRecvLn(line); // chunk size
      client.SockRecvLn(line); // chunk data
      CheckEqual(line, 'silent', 'silent data');
    end;
    CheckEqual(ctx.Pending(0), 0, 'silent stream is open');
    // 2. the client goes away, and the server writes nothing from now on
    FreeAndNil(client);
    start := GetTickCount64;
    pending := ctx.Pending(-1);
    CheckUtf8(pending = -1, 'silent close not seen after %ms (pending=%)',
      [GetTickCount64 - start, pending]);
    // 3. the stream is over for its producer
    CheckEqual(ord(ctx.Chunk(data)), ord(acrClosed), 'silent chunk after close');
    // 4. same if the close is notified while the producer owns the connection
    client := TCrtSocket.Open('127.0.0.1', srv.Sock.Port, nlTcp, 5000);
    if not Check(ctx.Request(client), 'busy request') or
       CheckFailed(ctx.Start = acrAccepted, 'busy start') then
      exit;
    repeat
      client.SockRecvLn(line); // response headers
    until line = '';
    conn := srv.Async.ConnectionFindAndWaitLock(ctx.Handle, false, 1000);
    if CheckFailed(conn <> nil, 'busy lock') then
      exit;
    FreeAndNil(client);
    SleepHiRes(10); // let the server be notified: it can't read for now
    conn.UnLock(false);
    CheckEqual(ctx.Pending(-1), -1, 'busy close');
    // AsyncResponseEnd() closes the connection from the producer thread: check
    // it with another client, which has a tiny receive buffer, set before
    // connect() to limit its window, and which won't read anything until
    // AsyncResponseEnd() returned
    if CheckFailed(addr.SetFrom('127.0.0.1', srv.Sock.Port,
         nlTcp) = nrOk, 'chunked addr') then
      exit;
    sock := NewRawSocket(nfIP4, nlTcp);
    {$ifdef OSPOSIX} // not working as documented on Windows
    sock.RecvBufferSize := 4096;
    {$endif OSPOSIX}
    if CheckFailed(addr.SocketConnect(sock, 5000) = nrOk, 'chunked connect') then
    begin
      sock.Close;
      exit;
    end;
    client := TCrtSocket.Create(5000);
    client.OpenBind('127.0.0.1', srv.Sock.Port, {bind=}false,
      {tls=}false, nlTcp, sock);
    if not Check(ctx.Request(client), 'chunked request') then
      exit;
    // a large server send buffer, so that the whole payload and the last chunk
    // fit in it: AsyncResponseEnd() can then send it and close() by itself
    conn := srv.Async.ConnectionFind(ctx.Handle);
    if CheckFailed(conn <> nil, 'chunked connection') then
      exit;
    {$ifdef OSLINUX}
    {$ifdef FPC} // the fix itself: no linger inherited from the listener
    CheckEqual(LingerOnOff(conn.Socket), 0, 'accepted socket linger');
    {$endif FPC}
    {$endif OSLINUX}
    {$ifdef OSPOSIX}
    conn.Socket.SendBufferSize := 4 * PAYLOAD; // may be capped by the OS
    {$endif OSPOSIX}
    sndbuf := conn.Socket.SendBufferSize;
    {$ifdef OSLINUX}
    if not CheckUtf8(sndbuf >= 2 * PAYLOAD, 'send buffer % too small (wmem_max?)',
         [sndbuf]) then
      exit;
    {$endif OSLINUX}
    if CheckFailed(ctx.Start = acrAccepted, 'chunked start') then
      exit;
    // 1. the payload goes into the server socket buffer, not to the client
    SetLength(data, PAYLOAD);
    FillCharFast(pointer(data)^, PAYLOAD, ord('x'));
    if CheckFailed(ctx.Chunk(data) = acrAccepted, 'chunked data') then
      exit;
    // 2. AsyncResponseEnd() must close() by itself while data is not acknowledged
    if CheckFailed(ctx.Pending(0) = 0, 'chunked payload in socket buffer') then
      exit;
    unacked := UnackedBytes(conn.Socket); // conn is still registered here
    {$ifdef OSLINUX}
    {$ifdef FPC}
    if CheckFailed(unacked > 0, 'chunked unacked data') then
      exit;
    {$endif FPC}
    {$endif OSLINUX}
    // 3. end the stream: should not wait for the client to read
    start := GetTickCount64;
    repeat
      r := srv.AsyncResponseEnd(ctx.Handle);
      if r <> acrBackpressure then
        break;
      SleepHiRes(1);
    until GetTickCount64 - start > 5000;
    ms := GetTickCount64 - start;
    CheckEqual(ord(r), ord(acrAccepted), 'chunked end');
    CheckUtf8(ms < 1000, 'AsyncResponseEnd blocked %ms (unacked=% sndbuf=%)',
      [ms, unacked, sndbuf]);
    // 4. the unread data and the terminating chunk are still delivered
    raw := '';
    res := nrOk;
    while client.SockReceiveStringAppend(raw, @res) do
      ;
    CheckUtf8(res = nrClosed, 'chunked close %', [ToText(res)^]);
    CheckEqual(ChunkedPayloadLen(raw, last), PAYLOAD, 'chunked payload');
    Check(last, 'last chunk');
  finally
    client.Free;
    srv.Free;
    ctx.Free;
  end;
end;

function TNetworkProtocols.DoShutdownRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  LockedInc32(@shutdownrequests);
  if Ctxt.Url = '/large' then
    Ctxt.OutContent := RawUtf8OfChar('x', 16 shl 20) // 16MB
  else if Ctxt.Url = '/slow' then
  begin
    // keep the only processing thread busy until the server is shut down
    LockedInc32(@shutdownslow);
    repeat
      SleepHiRes(1);
    until shutdownsrv.Async.Terminated;
  end;
  result := HTTP_SUCCESS;
end;

procedure TNetworkProtocols.DoHttpAsyncShutdown(Sender: TObject);
const
  URI: array[0..7] of RawUtf8 = (
    '/idle', '/headers', '/body', '/large', '/slow',
    '/pending', '/pending2', '/pending3');
var
  srv: THttpAsyncServer;
  i, mode, round, first, threads: PtrInt;
  endtix: Int64;
  fast: TCrtSocket;
  client: array[0 .. high(URI)] of TCrtSocket;

  function ClosedByServer(sock: TNetSocket): boolean;
  var
    tmp: TBuffer8K;
    len: integer;
    deadline: Int64;
  begin
    result := false;
    sock.MakeAsync;
    deadline := GetTickCount64 + 2000; // total deadline, also for large responses
    repeat
      if sock.WaitFor(10, [neRead, neError]) <> [] then
      begin
        len := SizeOf(tmp); // ignore any response still buffered before shutdown
        if not (sock.Recv(@tmp, len) in [nrOk, nrRetry]) then
        begin
          result := true;
          exit;
        end;
      end;
    until GetTickCount64 >= deadline;
  end;

begin
  // repeat on the same port, exercising both single-reader and queued workers
  for mode := 0 to 2 do
    for round := 1 to 2 do
    begin
      {$ifdef USE_WINIOCP}
      if mode = 1 then
        continue; // same configuration as mode 0
      {$endif USE_WINIOCP}
      FillCharFast(client, SizeOf(client), 0);
      shutdownslow := 0;
      shutdownrequests := 0;
      // keep exactly one request worker so /slow blocks further requests
      threads := 1;
      {$ifndef USE_WINIOCP}
      if mode <> 0 then
        threads := 2; // one polling thread and one request worker
      {$endif USE_WINIOCP}
      first := 0;
      if mode = 2 then
        // test initial queued/processing requests without idle subscribers
        first := 4;
      srv := THttpAsyncServer.Create('8898', nil, nil, 'shutdown', threads);
      try
        shutdownsrv := srv;
        srv.OnRequest := DoShutdownRequest;
        srv.WaitStarted(10);
        // HTTP/1.0 responses completed without needing asynchronous writes
        for i := 1 to 16 do
        begin
          fast := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
          try
            fast.SockSend(['GET /fast HTTP/1.0'#13#10'Host: localhost'#13#10]);
            fast.SockSendFlush;
            Check(ClosedByServer(fast.Sock), 'fast closed');
          finally
            fast.Free;
          end;
        end;
        CheckEqual(shutdownrequests, 16, 'fast requests');
        {$ifndef USE_WINIOCP}
        if threads = 2 then
          CheckEqual(srv.Async.ConnectionHigh, 0, 'fast requests not registered');
        {$endif USE_WINIOCP}
        for i := first to high(client) do
        begin
          client[i] := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
          {$ifdef OSPOSIX}
          if i = 3 then
            // Bound the receive window so /large needs the queued write path.
            client[i].Sock.RecvBufferSize := 16 shl 10;
          {$endif OSPOSIX}
          case i of
            1: client[i].SndLow('GET /headers HTTP/1.1'#13#10'Host:');
            2: client[i].SndLow('POST /body HTTP/1.1'#13#10 +
                 'Host: localhost'#13#10'Content-Length: 100'#13#10#13#10'x');
          else
            begin
              client[i].SockSend(['GET ', URI[i], ' HTTP/1.1'#13#10,
                'Host: 127.0.0.1'#13#10]);
              client[i].SockSendFlush;
            end;
          end;
          endtix := GetTickCount64 + 5000; // a fresh deadline for each state
          case i of
            0:
              Check(neRead in client[i].Sock.WaitFor(5000, [neRead, neError]),
                'idle response');
            {$ifndef USE_WINIOCP}
            1, 2:
              begin
                while (srv.Async.Sockets.PollRead.Count < i + 1) and
                      (GetTickCount64 < endtix) do
                  SleepHiRes(1);
                Check(srv.Async.Sockets.PollRead.Count >= i + 1,
                  'partial request subscribed');
              end;
            3:
              begin
                while (srv.Async.Sockets.PollWrite.Count = 0) and
                      (GetTickCount64 < endtix) do
                  SleepHiRes(1);
                Check(srv.Async.Sockets.PollWrite.Count > 0,
                  'large response subscribed');
              end;
            {$else}
            3:
              Check(neRead in client[i].Sock.WaitFor(5000, [neRead, neError]),
                'large response started');
            {$endif USE_WINIOCP}
            4:
              begin
                while (shutdownslow = 0) and
                      (GetTickCount64 < endtix) do
                  SleepHiRes(1);
                CheckEqual(shutdownslow, 1, 'slow request entered');
              end;
          end;
        end;
        endtix := GetTickCount64 + 5000;
        while (srv.Async.Accepted < 16 + length(client) - first) and
              (GetTickCount64 < endtix) do
          SleepHiRes(1);
        CheckEqual(srv.Async.Accepted, 16 + length(client) - first, 'accepted');
        {$ifndef USE_WINIOCP}
        if threads = 2 then
        begin
          while (srv.Async.Sockets.PollRead.Pending < 3) and
                (GetTickCount64 < endtix) do
            SleepHiRes(1);
          Check(srv.Async.Sockets.PollRead.Pending >= 3, 'queued');
        end;
        {$endif USE_WINIOCP}
        if first = 0 then
          CheckEqual(shutdownrequests, 19, 'idle large slow only')
        else
          CheckEqual(shutdownrequests, 17, 'slow only');
        // explicitly exercise repeated Shutdown as well as the destructor
        srv.Shutdown; // stop HTTP keep-alive before terminating its workers
        srv.Async.Shutdown;
        CheckEqual(srv.Async.ConnectionCount, 0);
        srv.Async.Shutdown;
        CheckEqual(srv.Async.ConnectionCount, 0);
        FreeAndNil(srv);
        for i := first to high(client) do
          CheckUtf8(ClosedByServer(client[i].Sock), 'closed % mode=% round=%',
            [URI[i], mode, round]);
      finally
        srv.Free;
        shutdownsrv := nil;
        for i := 0 to high(client) do
          client[i].Free;
      end;
    end;
end;

{$ifndef USE_WINIOCP}

function TNetworkProtocols.DoAcceptPendingRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  n: integer;
  endtix: Int64;
begin
  if Ctxt.Url = '/block' then
  begin
    // keep the only request worker busy until the test releases this request
    n := InterlockedIncrement(acceptblocked);
    endtix := GetTickCount64 + 10000;
    while (acceptreleased < n) and
          (GetTickCount64 < endtix) do
      SleepHiRes(1);
  end;
  Ctxt.OutContent := 'ok';
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

procedure TNetworkProtocols.DoHttpAcceptPending(Sender: TObject);
const
  URI: array[0..5] of RawUtf8 = (
    '/block', '/block', '/one', '/two', '/three', '/new');
var
  srv: THttpAsyncServer;
  client: array[0 .. high(URI)] of TCrtSocket;
  i: PtrInt;
  endtix: Int64;
  line: RawUtf8;

  procedure Request(n: PtrInt);
  begin
    client[n] := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    client[n].SockSend(['GET ', URI[n], ' HTTP/1.1'#13#10'Host: localhost'#13#10]);
    client[n].SockSendFlush;
  end;

  procedure WaitFor(var value: integer; expected: integer);
  begin
    endtix := GetTickCount64 + 5000;
    while (value < expected) and
          (GetTickCount64 < endtix) do
      SleepHiRes(1);
  end;

begin
  acceptblocked := 0;
  acceptreleased := 0;
  FillCharFast(client, SizeOf(client), 0);
  // one polling thread and one request worker, with no keep alive
  srv := THttpAsyncServer.Create('8874', nil, nil, 'acceptpending', 2, 0);
  try
    srv.OnRequest := DoAcceptPendingRequest;
    srv.HttpQueueLength := 3; // up to 3 accepted connections waiting for a read
    srv.WaitStarted(10);
    // the worker takes the first request, then is blocked
    Request(0);
    WaitFor(acceptblocked, 1);
    CheckEqual(acceptblocked, 1, 'first blocked');
    // four more connections are queued, then the worker takes one of them
    for i := 1 to 4 do
      Request(i);
    endtix := GetTickCount64 + 5000;
    while (srv.Async.Sockets.PollRead.Pending < 4) and
          (GetTickCount64 < endtix) do
      SleepHiRes(1);
    CheckEqual(srv.Async.Sockets.PollRead.Pending, 4, 'queued');
    acceptreleased := 1;
    WaitFor(acceptblocked, 2);
    CheckEqual(acceptblocked, 2, 'second blocked');
    // the queue array has 4 events, but only 3 are still pending
    CheckEqual(srv.Async.Sockets.PollRead.PendingCount, 4, 'count');
    CheckEqual(srv.Async.Sockets.PollRead.PendingIndex, 1, 'index');
    CheckEqual(srv.Async.Sockets.PollRead.Pending, 3, 'pending');
    // so a new connection is not above HttpQueueLength, and should be accepted
    Request(5);
    endtix := GetTickCount64 + 2000;
    while (srv.Async.Accepted < 6) and
          (GetTickCount64 < endtix) do
      SleepHiRes(1);
    CheckEqual(srv.Async.Accepted, 6, 'accepted with 3 pending');
    // all requests, including the new one, are eventually answered
    acceptreleased := 2;
    for i := 0 to high(client) do
    begin
      line := '';
      try
        client[i].CreateSockIn;
        client[i].SockRecvLn(line);
      except
        line := ''; // closed by the server
      end;
      CheckUtf8(IdemPChar(pointer(line), 'HTTP/1.1 200'), '% answered: %',
        [URI[i], line]);
    end;
  finally
    acceptreleased := 2;
    srv.Free;
    for i := 0 to high(client) do
      client[i].Free;
  end;
end;

{$endif USE_WINIOCP}

function TNetworkProtocols.DoRequest_(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  // echo the route-specific opaque value, including nil for /plaintext
  Ctxt.OutContent := Int32ToUtf8(PtrInt(Ctxt.RouteOpaque));
  reqone := Ctxt['one'];
  Ctxt.RouteUtf8('two', reqtwo);
  reqthree := Ctxt.RouteEquals('three', '3');
  if not Ctxt.RouteInt64('four', reqfour) then
    reqfour := -1;
  result := HTTP_SUCCESS;
end;

const
  NODES: array[0..10] of RawUtf8 = (
    'water', 'slow', 'slower', 'waste', 'watch', 'water',
    'toaster', 'team', 'tester', 't', 'toast');

// a producer thread may answer before Request() returned HTTP_ASYNCRESPONSE
// (as in #743), but with several threads ProcessClientStart() delays the
// registration of a new connection: its Handle was then reported as closed
// - now registered once AsyncHandle is retrieved, also for HTTP/1.0 requests
// (other fast requests are still not registered, see DoHttpAsyncShutdown)
type
  THttpAsyncEarlyRegression = class
  public
    Server: THttpAsyncServer;
    Worker: TLoggedWorkThread;
    Handle: TConnectionAsyncHandle;
    Chunked, Found: boolean;
    FirstResult, EndResult: THttpAsyncChunkResult;
    Attempted, Done: TSynEvent;
    AnswerError: RawUtf8;
    constructor Create;
    destructor Destroy; override;
    procedure Reset;
    function OnRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure Answer(Sender: TObject);
  end;

constructor THttpAsyncEarlyRegression.Create;
begin
  inherited Create;
  Attempted := TSynEvent.Create;
  Done := TSynEvent.Create;
end;

destructor THttpAsyncEarlyRegression.Destroy;
begin
  Done.Free;
  Attempted.Free;
  inherited Destroy;
end;

procedure THttpAsyncEarlyRegression.Reset;
begin
  Attempted.ResetEvent;
  Done.ResetEvent;
  FirstResult := acrInvalid;
  EndResult := acrInvalid;
  Found := false;
  AnswerError := '';
end;

function THttpAsyncEarlyRegression.OnRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  Handle := (Ctxt as THttpServerRequest).AsyncHandle;
  // deterministic: the connection is registered once AsyncHandle is retrieved
  Found := Server.Async.ConnectionFind(Handle) <> nil;
  Worker := TLoggedWorkThread.Create(TSynLog, 'async-early-regression',
    self, Answer, {suspended=}false, {ManualWaitForAndFree=}true);
  // ensure the first attempt is made while this handler still runs
  Attempted.WaitFor(5000);
  if not Chunked then
    SleepHiRes(100);
  result := HTTP_ASYNCRESPONSE;
end;

procedure THttpAsyncEarlyRegression.Answer(Sender: TObject);
var
  r: THttpAsyncChunkResult;
  endtix: Int64;
  txt: RawUtf8;
begin
  try
    if Chunked then
    begin
      // inside Request(): "not yet" (acrBackpressure), never "closed"
      FirstResult := Server.AsyncResponseStart(Handle, HTTP_SUCCESS,
        TEXT_CONTENT_TYPE);
      Attempted.SetEvent;
      r := FirstResult;
      endtix := GetTickCount64 + 5000;
      while (r = acrBackpressure) and
            (GetTickCount64 < endtix) do
      begin
        SleepHiRes(1);
        r := Server.AsyncResponseStart(Handle, HTTP_SUCCESS, TEXT_CONTENT_TYPE);
      end;
      if r = acrAccepted then
      begin
        repeat
          txt := 'early';
          r := Server.AsyncResponseChunk(Handle, pointer(txt), length(txt));
          if r <> acrBackpressure then
            break;
          SleepHiRes(1);
        until GetTickCount64 > endtix;
        repeat
          r := Server.AsyncResponseEnd(Handle);
          if r <> acrBackpressure then
            break;
          SleepHiRes(1);
        until GetTickCount64 > endtix;
        EndResult := r;
      end;
    end
    else
    begin
      // AsyncResponse() retries by itself until Request() returned
      Attempted.SetEvent;
      Server.AsyncResponse(Handle, 'early', TEXT_CONTENT_TYPE);
    end;
  except
    on E: Exception do
      StringToUtf8(E.Message, AnswerError);
  end;
  Done.SetEvent;
end;

procedure TNetworkProtocols.DoHttpAsyncEarly(Sender: TObject);
var
  srv: THttpAsyncServer;
  ctx: THttpAsyncEarlyRegression;
  client: TCrtSocket;
  raw, marker: RawByteString;
  wedged: boolean;
  rounds, mode, i, ok: integer;
begin
  if fOwner.MultiThread then
    rounds := 2
  else
    rounds := 8;
  ctx := THttpAsyncEarlyRegression.Create;
  srv := nil;
  wedged := false;
  try
    // several threads: ProcessClientStart() delays the subscription
    srv := THttpAsyncServer.Create('127.0.0.1:0', nil, nil, 'asyncearly', 4);
    ctx.Server := srv;
    srv.OnRequest := ctx.OnRequest;
    srv.WaitStarted(10);
    // mode 0/1 = plain/chunked keep-alive, 2/3 = plain/chunked HTTP/1.0
    // (e.g. from nginx): such requests are not registered unless AsyncHandle
    // was retrieved, as HttpAsyncShutdown validates for fast requests
    for mode := 0 to 3 do
    begin
      ok := 0;
      for i := 1 to rounds do
      begin
        ctx.Reset;
        ctx.Chunked := odd(mode);
        raw := '';
        client := TCrtSocket.Open('127.0.0.1', srv.Sock.Port, nlTcp, 5000);
        try
          client.ReceiveTimeout := 3000;
          // keep-alive: a chunked stream closes, AsyncResponse() does not
          if mode < 2 then
            client.SndLow('GET /early HTTP/1.1'#13#10'Host: 127.0.0.1'#13#10#13#10)
          else
            client.SndLow('GET /early HTTP/1.0'#13#10#13#10);
          // a chunked response must be complete: up to its last chunk with
          // HTTP/1.1, or up to the connection close with HTTP/1.0
          if mode = 1 then
            marker := '0'#13#10#13#10
          else
            marker := 'early';
          while ((mode = 3) or
                 (PosEx(marker, raw) = 0)) and
                client.SockReceiveStringAppend(raw) do
            ;
        finally
          client.Free;
        end;
        if not CheckUtf8(ctx.Done.WaitFor(8000), 'early worker mode=%',
            [mode]) then
        begin
          wedged := true; // do not free objects referenced by a stuck worker
          exit;
        end;
        ctx.Worker.WaitFor;
        FreeAndNil(ctx.Worker);
        CheckUtf8(ctx.AnswerError = '', 'early answer: %', [ctx.AnswerError]);
        CheckUtf8(ctx.Found, 'early handle found mode=%', [mode]);
        if odd(mode) then
          CheckUtf8(ctx.EndResult = acrAccepted, 'early end mode=%: %',
            [mode, ord(ctx.EndResult)]);
        if odd(mode) then
          CheckUtf8(ctx.FirstResult = acrBackpressure,
            'early start mode=% inside Request()=% (acrClosed=0)',
            [mode, ord(ctx.FirstResult)]);
        if (PosEx(' 200 ', raw) > 0) and
           (PosEx('early', raw) > 0) and
           (PosEx(marker, raw) > 0) then
          inc(ok);
      end;
      CheckUtf8(ok = rounds, 'early responses mode=%: %/%', [mode, ok, ROUNDS]);
    end;
  finally
    if not wedged then
    begin
      srv.Free;
      ctx.Free;
    end;
  end;
end;

procedure TNetworkProtocols._TUriTree;
var
  tree: TUriTree;
  router: TUriRouter;
  ctxt: THttpServerRequest;
  i: PtrInt;
  n: TRadixTreeNode;
  timer: TPrecisionTimer;
  rnd: array[0..999] of RawUtf8;

  procedure Call(const uri, exp1, exp2: RawUtf8; exp3: boolean = false;
    exp4: Int64 = -1; expstatus: integer = HTTP_SUCCESS;
    const met: RawUtf8 = 'GET');
  begin
    ctxt.OutContent := ''; // distinguish no callback from a nil opaque value
    reqone := '';
    reqtwo := '';
    reqthree := false;
    reqfour := -1;
    ctxt.Method := met;
    ctxt.Url := uri;
    CheckEqual(router.Process(ctxt), expstatus);
    CheckEqual(reqone, exp1);
    CheckEqual(reqtwo, exp2);
    Check(reqthree = exp3);
    CheckEqual(reqfour, exp4);
  end;

  procedure Compute(const uri, expected: RawUtf8; const met: RawUtf8 = 'POST';
    expstatus: integer = 0);
  begin
    ctxt.Method := met;
    ctxt.Url := uri;
    CheckEqual(router.Process(ctxt), expstatus);
    if expected <> '' then
      CheckEqual(ctxt.Url, expected);
  end;

begin
  tree := TUriTree.Create(TUriTreeNode);
  try
    tree.insert('romane');
    tree.insert('romanus');
    tree.insert('romulus');
    tree.insert('rubens');
    tree.insert('ruber');
    tree.insert('rubicon');
    tree.insert('rubicundus');
    CheckHash(tree.ToText, $0946B9A0);
    CheckEqual(tree.Root.Lookup('rubens', nil).FullText, 'rubens');
    Check(tree.Root.Lookup('Rubens', nil) = nil);
  finally
    tree.Free;
  end;
  tree := TUriTree.Create(TUriTreeNode, [rtoCaseInsensitiveUri]);
  try
    tree.insert('romanus');
    tree.insert('romane');
    tree.insert('rubicundus');
    tree.insert('rubicon');
    tree.insert('ruber');
    tree.insert('romulus');
    tree.insert('rubens');
    CheckHash(tree.ToText, $305E57F1);
    CheckEqual(tree.Root.Lookup('rubens', nil).FullText, 'rubens');
    CheckEqual(tree.Root.Lookup('Rubens', nil).FullText, 'rubens');
  finally
    tree.Free;
  end;
  tree := TUriTree.Create(TUriTreeNode);
  try
    tree.insert('/plaintext');
    tree.insert('/');
    tree.insert('/plain');
    //writeln(tree.ToText);
    CheckHash(tree.ToText, $B3522B86);
  finally
    tree.Free;
  end;
  tree := TUriTree.Create(TUriTreeNode);
  try
    for i := 0 to high(NODES) do
      CheckEqual(tree.Insert(NODES[i]).FullText, NODES[i]);
    //writeln(tree.ToText);
    CheckHash(tree.ToText, $CC40347C);
    for i := 0 to high(NODES) do
    begin
      n := tree.Find(NODES[i]);
      CheckUtf8(n <> nil, NODES[i]);
      CheckEqual(n.FullText, NODES[i]);
    end;
    for i := 0 to high(NODES) do
      CheckEqual(tree.Insert(NODES[i]).FullText, NODES[i]);
    tree.AfterInsert; // sort by depth
    //writeln(tree.ToText);
    CheckHash(tree.ToText, $200CAEEB);
    for i := 0 to high(NODES) do
      CheckEqual(tree.Find(NODES[i]).FullText, NODES[i]);
  finally
    tree.Free;
  end;
  tree := TUriTree.Create(TUriTreeNode);
  try
    for i := 0 to high(rnd) do
      rnd[i] := RandomIdentifier(Random32(24) * 2 + 1);
    for i := 0 to high(rnd) do
      CheckEqual(tree.Insert(rnd[i]).FullText, rnd[i]);
    timer.Start;
    for i := 0 to high(rnd) do
      CheckEqual(tree.Find(rnd[i]).FullText, rnd[i]);
    NotifyTestSpeed('big tree lookups', length(rnd), 0, @timer);
  finally
    tree.Free;
  end;
  ctxt := THttpServerRequest.Create(nil, 0, nil, 0, [], nil);
  router := TUriRouter.Create(TUriTreeNode);
  try
    Call('/plaintext', '', '', false, -1, 0);
    Call('/', '', '', false, -1, 0);
    router.Get('/plaintext', DoRequest_);
    router.Get('/plaintext', DoRequest_);
    CheckEqual(ctxt.OutContent, '');
    Call('/plaintext', '', '');
    Call('/', '', '', false, -1, 0);
    //writeln(router.Tree[urmGet].ToText);
    router.Get('/', DoRequest_, pointer(1));
    Call('/plaintext', '', '');
    CheckEqual(ctxt.OutContent, '0');
    Call('/', '', '', false);
    CheckEqual(ctxt.OutContent, '1');
    router.Get('/do/<one>/pic/<two>', DoRequest_, pointer(1));
    router.Get('/do/<one>', DoRequest_, pointer(2));
    router.Get('/do/<one>/pic', DoRequest_, pointer(3));
    router.Get('/do/<one>/pic/<two>/', DoRequest_, pointer(4));
    router.Get('/da/<one>/<two>/<three>/<four>/', DoRequest_, pointer(5));
    //writeln(router.Tree[urmGet].ToText);
    Call('/do/a', 'a', '');
    CheckEqual(ctxt.OutContent, '2');
    Call('/do/123', '123', '');
    CheckEqual(ctxt.OutContent, '2');
    Call('/do/toto/pic', 'toto', '');
    CheckEqual(ctxt.OutContent, '3');
    Call('/do/toto/pic/titi/', 'toto', 'titi');
    CheckEqual(ctxt.OutContent, '4');
    Call('/do/toto/pic/titi', 'toto', 'titi');
    CheckEqual(ctxt.OutContent, '1');
    Call('/do/toto/pic/titi/', 'toto', 'titi');
    CheckEqual(ctxt.OutContent, '4');
    Call('/da/1/2/3/4', '', '', false, -1, 0);
    CheckEqual(ctxt.OutContent, '');
    Call('/da/1/2/3/4/', '1', '2', true, 4);
    CheckEqual(ctxt.OutContent, '5');
    Call('/da/a1/b2/3/47456/', 'a1', 'b2', true, 47456);
    CheckEqual(ctxt.OutContent, '5');
    Compute('/static', '/static');
    Compute('/static2', '/static2');
    Compute('/', '/');
    router.Post('/static', '/some/static');
    Compute('/static', '/some/static');
    Compute('/static2', '/static2');
    Compute('/', '/');
    Compute('/static?fmt=text', '/some/static?fmt=text');
    router.Post('/static2', '/some2/static');
    router.Post('/', '/index');
    Compute('/static', '/some/static');
    Compute('/static2', '/some2/static');
    Compute('/', '/index');
    Compute('/stat', '/stat');
    router.Post('/user/<id>', '/root/user.new?id=<id>');
    Compute('/user/1234', '/root/user.new?id=1234');
    Compute('/user/1234/', '/user/1234/');
    router.Post('/user/<id>/picture', '/root/user.newpic?id=<id>&pic=');
    router.Post('/user/<id>/picture/<pic>', '/root/user.newpic?pic=<pic>&id=<id>');
    Compute('/user/1234/picture', '/root/user.newpic?id=1234&pic=');
    Compute('/user/1234/picture/5', '/root/user.newpic?pic=5&id=1234');
    Compute('/user/1234/picture/', '/user/1234/picture/');
    Compute('/user/1234', '/root/user.new?id=1234');
    Compute('/user/1234/', '/user/1234/');
    Compute('/user/1234?fmt=json', '/root/user.new?id=1234&fmt=json');
    Compute('/user/123', '/root/user.new?id=123');
    Compute('/static', '/some/static');
    Compute('/static2', '/some2/static');
    Compute('/', '/index');
    Compute('/stat', '/stat');
    timer.Start;
    for i := 1 to 1000 do
      CheckEqual(router.Tree[urmPost].Find('/static').FullText, '/static');
    NotifyTestSpeed('URI lookups', 1000, 0, @timer);
    timer.Start;
    for i := 1 to 1000 do
      Compute('/static', '/some/static');
    NotifyTestSpeed('URI static rewrites', 1000, 0, @timer);
    timer.Start;
    for i := 1 to 1000 do
      Compute('/user/1234', '/root/user.new?id=1234');
    NotifyTestSpeed('URI parametrized rewrites', 1000, 0, @timer);
    timer.Start;
    for i := 1 to 1000 do
      Compute('/plaintext', '', 'GET', 200);
    NotifyTestSpeed('URI static execute', 1000, 0, @timer);
    timer.Start;
    for i := 1 to 1000 do
      Compute('/do/toto/pic', '', 'GET', 200);
    NotifyTestSpeed('URI parametrized execute', 1000, 0, @timer);
    router.Put('/index.php', '404');
    router.Put('/index.php', '404');
    router.Put('/admin.php', '404');
    Compute('/index.php', '/index.php', 'PUT', 404);
    Compute('/admin.php', '/admin.php', 'PUT', 404);
    router.Delete('/*', '/static/*');
    router.Delete('/root1/<path:url>', '/roota/<url>');
    router.Delete('/root2/*', '/rootb/*');
    router.Delete('/root3/<url>', '/rootc/<url>');
    router.Delete('/root4/<int:id>', '/rootd/<id>');
    Compute('/root1/one', '/roota/one', 'DELETE');
    Compute('/root1/one/', '/roota/one/', 'DELETE');
    Compute('/root1/one/two', '/roota/one/two', 'DELETE');
    Compute('/root2/one', '/rootb/one', 'DELETE');
    Compute('/root2/one/', '/rootb/one/', 'DELETE');
    Compute('/root2/one/two', '/rootb/one/two', 'DELETE');
    Compute('/root3/one', '/rootc/one', 'DELETE');
    Compute('/root3/one/', '/static/root3/one/', 'DELETE');
    Compute('/root3/one/two', '/static/root3/one/two', 'DELETE');
    Compute('/root4/one', '/static/root4/one', 'DELETE');
    Compute('/root4/1', '/rootd/1', 'DELETE');
    Compute('/root4/123', '/rootd/123', 'DELETE');
    Compute('/roota/one', '/static/roota/one', 'DELETE');
    Compute('/one', '/static/one', 'DELETE');
    Compute('/one/two', '/static/one/two', 'DELETE');
    //writeln(router.Tree[urmGet].ToText);
    //writeln(router.Tree[urmPost].ToText);
    //writeln(router.Tree[urmPut].ToText);
    //writeln(router.Tree[urmDelete].ToText);
    CheckHash(router.Tree[urmGet].ToText, $18A0BF58);
    CheckHash(router.Tree[urmPost].ToText, $E173FBB0);
    CheckHash(router.Tree[urmPut].ToText, $80F7A0EF);
    CheckHash(router.Tree[urmDelete].ToText, $39501147);
    router.Clear([urmPost]);
    Call('/plaintext', '', '');
    Compute('/static', '/static');
    router.Clear;
    Call('/plaintext', '', '', false, -1, 0);
    Compute('/static', '/static');
  finally
    router.Free;
    ctxt.Free;
  end;
end;

procedure CheckSynopseReverse(test: TNetworkProtocols; const ip: RawUtf8);
begin
  if (ip = 'blog.synopse.info') or
     (ip = 'adic.hd.free.fr') then // occurs on some weird DNS servers
    test.Check(true)
  else // French marmots have fiber connection in their mountains
    test.CheckUtf8(PosEx('fbx.proxad.net', ip) <> 0, ip);
end;

procedure TNetworkProtocols.RunLdapClient(Sender: TObject);
var
  rev: RawUtf8;
  endtix: cardinal;
  one: TLdapClient;
  dv: variant;
begin
  // async validate actual LDAP client on public ldap.forumsys.com server
  try
    one := TLdapClient.Create;
    try
      if TSynLogTestLog.HasLevel([sllTrace, sllDebug, sllError]) then
        one.Log := TSynLogTestLog;
      one.Settings.TargetUri := 'ldap://ldap.forumsys.com';
      one.Settings.UserName := 'uid=einstein,dc=example,dc=com';
      one.Settings.Password := 'password';
      one.Settings.AllowUnsafePasswordBind := true;
      inc(fAssertions);
      if not one.Connect then // third party server issue -> skip
      begin
        NotifyProgress(['Warning: Connect to ', one.Settings.TargetUri,
          ' failed as ', one.ResultString], ccLightRed);
        exit;
      end;
      CheckUtf8(one.Bind, 'bind=%', [one.ResultString]);
      CheckEqual(one.BoundUser, one.Settings.UserName);
      CheckEqual(one.ExtWhoAmI, 'dn:uid=einstein,dc=example,dc=com');
      Check(one.Connected, 'before close');
      one.Sock.Close; // simulate socket disconnection
      Check(not one.Connected, 'closed'); // validate Reconnect
      dv := one.SearchAllRaw('uid=einstein,dc=example,dc=com', '', [], []);
      //ConsoleWrite(_Safe(dv)^.ToHumanJson);
      CheckHash(_Safe(dv)^.ToHumanJson, $47808069, one.Settings.UserName);
    finally
      one.Free;
    end;
  except
    on E: Exception do
      FailedRaised(E);
  end;
  // retry reverse lookup DNS after some time
  if synopsednsip <> '' then
  begin
    endtix := GetTickSec + 5; // never wait forever
    repeat
      inc(fAssertions);
      rev := DnsReverseLookup(synopsednsip);
      if rev <> '' then
        break; // success
      Sleep(100); // wait a little and retry up to 2 seconds
    until GetTickSec > endtix;
    CheckSynopseReverse(self, rev);
  end;
end;

procedure TNetworkProtocols.DNSAndLDAP;
var
  ip, rev, u, v, json, sid: RawUtf8;
  o: TAsnObject;
  c: cardinal;
  withntp, kerberosusrpwd: boolean;
  guid: TGuid;
  i, j, k, n: PtrInt;
  dns, clients, a: TRawUtf8DynArray;
  le: TLdapError;
  rl, rl2: TLdapResultList;
  r: TLdapResult;
  at: TLdapAttributeType;
  ats, ats2: TLdapAttributeTypes;
  sat: TSamAccountType;
  gt: TGroupType;
  gts: TGroupTypes;
  ua: TUserAccountControl;
  uas: TUserAccountControls;
  sf: TSystemFlag;
  sfs: TSystemFlags;
  l: TLdapClientSettings;
  one: TLdapClient;
  keytab: RawByteString;
  keytabfile: TFileName;
  res: TLdapResult;
  utc1, utc2: TDateTime;
  ntp, usr, pwd, ku, main, txt: RawUtf8;
  dn: TNameValueDNs;
  dr: TDnsResult;
  hdr: PDnsHeader;
  endtix: cardinal;
  start: Int64;
  ap: integer;
  av, ai: TAsnBuffer;
  ar: RawByteString;
const
  ASN_NULL = mormot.core.os.security.ASN1_NULL; // not the OpenSSL type
  ASN_BADLEN: array[0 .. 8] of RawUtf8 = (
    '0484fffffffa', '0488fffffffffffffffa', '04847ffffffa',
    '04', '0482', '048201', '0485010000000161',
    '048901000000000000000161', '0300');
begin
  // validate NTP/SNTP client using NTP_DEFAULT_SERVER = time.google.com
  if not Executable.Command.Get('ntp', ntp) then
    ntp := NTP_DEFAULT_SERVER;
  withntp := not Executable.Command.Option('nontp');
  if Executable.Command.Has('dns') and
     Executable.Command.Has(['t', 'test']) then
    hasinternet := false // once is enough (e.g. from LUTI)
  else
  begin
    QueryPerformanceMicroSeconds(start);
    hasinternet := DnsQuery('yahoo.com', dr, drrA, '', 500);
    hdr := pointer(dr.RawAnswer);
    if hasinternet then
    begin
      AddConsole('yahoo.com OK in % raw=% answer=% parsed=%',
        [MicroSecToString(dr.ElapsedMicroSec), length(dr.RawAnswer),
         dr.Header.AnswerCount, length(dr.Answer)]);
      if CheckUtf8(hdr <> nil, 'hdr') then
      begin
        CheckEqual(bswap16(hdr^.QuestionCount), dr.Header.QuestionCount, 'ques');
        CheckEqual(bswap16(hdr^.AnswerCount), dr.Header.AnswerCount, 'answ');
      end;
    end
    else if hdr = nil then
      AddConsole('yahoo.com fail in % with no raw answer', [MicroSecFrom(start)])
    else
      AddConsole('yahoo.com FAIL in %us raw=% rcode=% q=% a=% tc=% ra=%',
        [dr.ElapsedMicroSec, length(dr.RawAnswer), hdr^.ResponseCode,
         bswap16(hdr^.QuestionCount), bswap16(hdr^.AnswerCount),
         hdr^.Truncation, hdr^.RecursionAvailable]);
  end;
  if hasinternet then
  begin
    utc1 := GetSntpTime(ntp);
    if utc1 <> 0 then // may be 0 if server is asked several times from same IP
    begin
      utc2 := NowUtc;
      AddConsole('% : % = %', [ntp, DateTimeMSToString(utc1), DateTimeMSToString(utc2)]);
      // only make a single GetSntpTime call - most servers refuse to scale
      if withntp then
        CheckSame(utc1, utc2, 1, 'NTP system A'); // allow 1 day diff
    end;
  end;
  // validate some IP releated process
  Check(not NetIsIP4(nil));
  Check(not NetIsIP4('1'));
  Check(not NetIsIP4('1.2'));
  Check(not NetIsIP4('1.2.3'));
  Check(not NetIsIP4('1.2.3.'));
  Check(not NetIsIP4('1.2.3.4.'));
  Check(not NetIsIP4('1.2.3.4.5'));
  Check(NetIsIP4('1.2.3.4'));
  Check(NetIsIP4('12.3.4.5'));
  Check(NetIsIP4('12.34.5.6'));
  Check(NetIsIP4('12.34.56.7'));
  Check(NetIsIP4('12.34.56.78'));
  Check(NetIsIP4('112.134.156.178'));
  Check(not NetIsIP4('312.34.56.78'));
  Check(not NetIsIP4('12.334.56.78'));
  Check(not NetIsIP4('12.34.256.78'));
  Check(not NetIsIP4('12.34.56.278'));
  c := 0;
  Check(NetIsIP4('1.2.3.4', @c));
  CheckEqual(c, $04030201);
  // validate host name in DNS or general name resolution context
  Check(not IsHostName(nil));
  Check(IsHostName('a'));
  Check(IsHostName('ab'));
  Check(IsHostName('a-b'));
  Check(IsHostName('1.2.3.4'));
  Check(IsHostName('xn--mnchen-3ya.de'));
  Check(IsHostName('_sip._tcp.example.com'));
  Check(IsHostName('_acme-challenge.example.com'));
  Check(IsHostName('localhost'));
  Check(IsHostName('my_server'));
  Check(IsHostName('nas$'));
  Check(IsHostName('db~backup'));
  Check(IsHostName('test+lab'));
  Check(not IsHostName('a b'));
  Check(not IsHostName(' ab'));
  Check(not IsHostName('ab '));
  Check(not IsHostName('1..2.3.4'));
  Check(IsHostName('.'));
  Check(not IsHostName('..'));
  Check(not IsHostName('...'));
  Check(not IsDnsName(nil));
  Check(IsDnsName('a'));
  Check(IsDnsName('ab'));
  Check(IsDnsName('a-b'));
  Check(IsDnsName('1.2.3.4'));
  Check(IsDnsName('xn--mnchen-3ya.de'));
  Check(IsDnsName('_sip._tcp.example.com'));
  Check(IsDnsName('_acme-challenge.example.com'));
  Check(IsDnsName('localhost'));
  Check(IsDnsName('my_server'));
  Check(not IsDnsName('nas$'));
  Check(not IsDnsName('db~backup'));
  Check(not IsDnsName('test+lab'));
  Check(not IsDnsName('a b'));
  Check(not IsDnsName(' ab'));
  Check(not IsDnsName('ab '));
  Check(not IsDnsName('1..2.3.4'));
  Check(IsDnsName('.'));
  Check(not IsDnsName('..'));
  Check(not IsDnsName('...'));
  // RFC 6066 DNS host name validation
  Check(not IsDnsHostName(nil));
  Check(not IsDnsHostName(''));
  Check(IsDnsHostName('a'));
  Check(IsDnsHostName('ab'));
  Check(IsDnsHostName('localhost'));
  Check(IsDnsHostName('example.com'));
  Check(IsDnsHostName('www.example.com'));
  Check(IsDnsHostName('a-b.example.com'));
  Check(IsDnsHostName('123.example.com'));
  Check(IsDnsHostName('1a.example.com'));
  Check(IsDnsHostName('xn--mnchen-3ya.de'));
  // SNI does not accept IP literals
  Check(not IsDnsHostName('1.2.3.4'));
  Check(not IsDnsHostName('127.0.0.1'));
  Check(not IsDnsHostName('255.255.255.255'));
  Check(not IsDnsHostName('::1'));
  Check(not IsDnsHostName('2001:db8::1'));
  // but purely numeric DNS labels are legal if it isn't an IPv4 literal
  Check(IsDnsHostName('123'));
  Check(IsDnsHostName('1.2.3.4.5'));
  Check(IsDnsHostName('999.2.3.4'));
  // invalid label separators / endings
  Check(not IsDnsHostName('.example.com'));
  Check(not IsDnsHostName('example.com.'));
  Check(not IsDnsHostName('example..com'));
  Check(not IsDnsHostName('..'));
  Check(not IsDnsHostName('a..b'));
  // '-' is allowed only inside a label
  Check(not IsDnsHostName('-example.com'));
  Check(not IsDnsHostName('example-.com'));
  Check(not IsDnsHostName('a.-example.com'));
  Check(not IsDnsHostName('a.example-.com'));
  Check(IsDnsHostName('a-b.c-d'));
  // '_' is valid for DNS service names, but not host names / SNI
  Check(IsDnsName('_sip._tcp.example.com'));
  Check(IsDnsName('_acme-challenge.example.com'));
  Check(IsDnsName('my_server'));
  Check(not IsDnsHostName('_sip._tcp.example.com'));
  Check(not IsDnsHostName('_acme-challenge.example.com'));
  Check(not IsDnsHostName('my_server'));
  // relaxed host-name characters are not DNS host-name characters
  Check(not IsDnsHostName('nas$'));
  Check(not IsDnsHostName('db~backup'));
  Check(not IsDnsHostName('test+lab'));
  Check(not IsDnsHostName('a b'));
  Check(not IsDnsHostName('a/b'));
  Check(not IsDnsHostName('user@example.com'));
  CheckEqual(ord(drrOPT), 41);
  CheckEqual(ord(drrHTTPS), 65);
  CheckEqual(ord(drrSPF), 99);
  CheckEqual(ord(drrEUI64), 109);
  CheckEqual(ord(drrTKEY), 249);
  CheckEqual(ord(drrAMTRELAY), 260);
  CheckEqual(DnsLookup(''), '');
  CheckEqual(DnsLookup('localhost'), '127.0.0.1');
  CheckEqual(DnsLookup('LocalHost'), '127.0.0.1');
  CheckEqual(DnsLookup('::1'), '127.0.0.1');
  CheckEqual(DnsLookup('1.2.3.4'), '1.2.3.4');
  CheckEqual(NetAddrResolve('1.2.3.4'), '1.2.3.4');
  if hasinternet then
  begin
    endtix := GetTickSec + 5; // never wait forever
    repeat
      inc(fAssertions);
      ip := DnsLookup('synopse.info');
      if ip <> '' then
        break;
      Sleep(100); // some DNS servers may fail at first: wait a little
    until GetTickSec > endtix;
    CheckEqual(NetAddrResolve('synopse.info'), ip, 'NetAddrResolve');
    rev := SYNOPSE_IP; // the marmots' home IP
    CheckEqual(ip, rev, 'dns1');
    repeat
      inc(fAssertions);
      ip := DnsLookup('blog.synopse.info');
      if ip <> '' then
        break;
      Sleep(100); // some DNS servers may fail at first: wait a little
    until GetTickSec > endtix;
    CheckEqual(ip, rev, 'dns2');
    inc(fAssertions);
    rev := DnsReverseLookup(ip);
    if rev = '' then
      synopsednsip := ip // we will retry in the background thread
    else
      CheckSynopseReverse(self, rev);
    // async validate actual LDAP client on public ldap.forumsys.com server
    if not fOwner.MultiThread then
      Run(RunLdapClient, self, 'ldap', true, false); // fails in the background
  end;
  // validate LDAP distinguished name conversion (no client)
  u := 'CN=User1,OU=Users,OU=London,DC=xyz,DC=local';
  CheckEqual(DNToCN(u), 'xyz.local/London/Users/User1');
  CheckEqual(DNToCN(u, false, [dnDC]), 'xyz.local');
  CheckEqual(DNToCN(u, false, [dnDC, dnOU]), 'xyz.local/London/Users');
  CheckEqual(DNToCN(u, false, [dnOU]), '/London/Users');
  CheckEqual(DNToCN(u, false, [dnCN]), '/User1');
  CheckEqual(DNToCN(
    'cn=JDoe,ou=Widgets,ou=Manufacturing,dc=USRegion,dc=OrgName,dc=com'),
    'USRegion.OrgName.com/Manufacturing/Widgets/JDoe');
  CheckEqual(DNToCN(
    'OU=d..zaf(fds )da\,z \"\"((''\\/ df\3D\3Dez,OU=test_wapt,OU=computers,' +
    'OU=tranquilit,DC=ad,DC=tranquil,DC=it'),
    'ad.tranquil.it/tranquilit/computers/test_wapt/d\.\.zaf(fds )da,z ""((''\\\/ df==ez');
  CheckEqual(DNToCN('dc=ad,dc=company,dc=it'), 'ad.company.it');
  CheckEqual(DNToCN('cn=foo, ou=bar'), '/bar/foo');
  CheckEqual(NormalizeDN('cn=foo, ou = bar'), 'CN=foo,OU=bar');
  // the values are kept, and not escaped as in a canonical name
  u := 'CN=Smith\, John,OU=St. Louis,DC=xyz,DC=local';
  CheckEqual(NormalizeDN(
    'cn=Smith\, John, ou = St. Louis, dc=xyz, dc=local'), u);
  CheckEqual(DNToCN(u), 'xyz.local/St\. Louis/Smith, John');
  u := 'CN=Smith\2c John,CN=#0C03426F62,CN=a+OU=b,OU=\#1 \\ a/b,DC=xyz';
  CheckEqual(NormalizeDN(u), u);
  Check(ParseDn('dc=ad, dc=company, dc = it', dn));
  CheckEqual(length(dn), 3);
  CheckEqual(dn[0].Name, 'dc');
  CheckEqual(dn[0].Value, 'ad');
  CheckEqual(dn[1].Name, 'dc');
  CheckEqual(dn[1].Value, 'company');
  CheckEqual(dn[2].Name, 'dc');
  CheckEqual(dn[2].Value, 'it');
  Check(ParseDn('uid=33\,test\=dans le nom,ou=Users,ou=montaigu,dc=sermo,dc=fr', dn));
  CheckEqual(length(dn), 5);
  CheckEqual(dn[0].Name, 'uid');
  CheckEqual(dn[0].Value, '33\,test\=dans le nom');
  CheckEqual(dn[1].Name, 'ou');
  CheckEqual(dn[1].Value, 'Users');
  CheckEqual(dn[2].Name, 'ou');
  CheckEqual(dn[2].Value, 'montaigu');
  CheckEqual(dn[3].Name, 'dc');
  CheckEqual(dn[3].Value, 'sermo');
  CheckEqual(dn[4].Name, 'dc');
  CheckEqual(dn[4].Value, 'fr');
  Check(not ParseDn('dc=ad, dc=company, dc', dn, {noraise=}true));
  // validate LDAP error recognition
  Check(RawLdapError(-1) = leUnknown);
  Check(RawLdapError(LDAP_RES_TOO_LATE) = leTooLate);
  Check(RawLdapError(10000) = leUnknown);
  Check(RawLdapError(LDAP_RES_AUTHORIZATION_DENIED) = leAuthorizationDenied);
  Check(RawLdapError(LDAP_RES_ESYNC_REFRESH_REQUIRED) = leEsyncRefreshRequired);
  Check(RawLdapError(LDAP_RES_NO_OPERATION) = leNoOperation);
  for le := low(le) to high(le) do
    Check(LDAP_ERROR_TEXT[le] <> '');
  for le := low(LDAP_RES_CODE) to high(LDAP_RES_CODE) do
    CheckUtf8(RawLdapError(LDAP_RES_CODE[le]) = le, LDAP_ERROR_TEXT[le]);
  CheckEqual(LDAP_ERROR_TEXT[leUnknown], 'unknown');
  CheckEqual(LDAP_ERROR_TEXT[leCompareTrue], 'compareTrue');
  CheckEqual(LDAP_ERROR_TEXT[leEsyncRefreshRequired], 'e-syncRefreshRequired');
  // validate LDAP escape/unescape
  for c := 0 to 200 do
  begin
    u := RandomIdentifier(c); // alphanums are never escaped
    CheckEqual(LdapEscape(u), u);
    CheckEqual(LdapUnescape(u), u);
    if u <> '' then
      CheckEqual(LdapEscapeName(u), u);
    CheckEqual(LdapEscapeCN(u), u);
    u := RandomAnsi7(c);
    CheckEqual(LdapUnescape(LdapEscape(u)), u);
  end;
  CheckEqual(LdapUnescape('abc\>'), 'abc>');
  CheckEqual(LdapUnescape('abc\>e'), 'abc>e');
  CheckEqual(LdapUnescape('abc\'), 'abc');
  Check(LdapSafe(''));
  Check(LdapSafe('abc'));
  Check(LdapSafe('ab cd'));
  Check(LdapSafe('@abc'));
  Check(not LdapSafe('\abc'));
  Check(not LdapSafe('abc*'));
  Check(not LdapSafe('a(bc'));
  Check(not LdapSafe('abc)'));
  Check(not LdapSafe('*'));
  Check(not LdapSafe('()'));
  // validate LDIF format
  Check(IsLdifSafe(nil, 0));
  Check(IsLdifSafe('toto', 0));
  Check(IsLdifSafe(nil, -1));
  Check(IsLdifSafe('toto', -1));
  Check(IsLdifSafe('toto', 1));
  Check(IsLdifSafe('toto', 2));
  Check(IsLdifSafe('toto', 3));
  Check(IsLdifSafe('toto', 4));
  Check(not IsLdifSafe('toto', 5), 'ending #0');
  Check(not IsLdifSafe(':oto', 4));
  Check(IsLdifSafe('t:to', 4));
  Check(IsLdifSafe('tot:', 4));
  Check(not IsLdifSafe(' oto', 4));
  Check(IsLdifSafe('t to', 4));
  Check(not IsLdifSafe('tot ', 4));
  Check(not IsLdifSafe('<oto', 4));
  Check(IsLdifSafe('t<to', 4));
  Check(IsLdifSafe('tot<', 4));
  Check(not IsLdifSafe(#0'oto', 4));
  Check(not IsLdifSafe('t'#0'to', 4));
  Check(not IsLdifSafe('tot', 4));
  Check(IsLdifSafe(#1'oto', 4));
  Check(IsLdifSafe('t'#1'to', 4));
  Check(IsLdifSafe('tot'#1'', 4));
  Check(not IsLdifSafe(#10'oto', 4));
  Check(not IsLdifSafe('t'#10'to', 4));
  Check(not IsLdifSafe('tot'#10'', 4));
  Check(not IsLdifSafe(#13'oto', 4));
  Check(not IsLdifSafe('t'#13'to', 4));
  Check(not IsLdifSafe('tot'#13'', 4));
  k := 100;
  u := RandomIdentifier(k);
  for i := 0 to k + 1 do
    Check(IsLdifSafe(pointer(u), i) = (i <= k));
  Append(u, ' '); // trailing space is unsafe
  for i := 0 to k + 2 do
    Check(IsLdifSafe(pointer(u), i) = (i <= k));
  // validate LDAP filter text parsing
  // against https://ldap.com/ldapv3-wire-protocol-reference-search reference
  CheckEqual(RawLdapTranslateFilter('', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('', {noraise=}false), '');
  o := RawLdapTranslateFilter('(attr=toto)');
  CheckHash(o, $E2C7F47C);
  o := RawLdapTranslateFilter('&(attr=toto)');
  CheckHash(o, $7B08F48C);
  o := RawLdapTranslateFilter('(&(attr1=a)(attr2=b)(attr3=c)(attr4=d))');
  CheckHash(o, $1AAB9884);
  o := RawLdapTranslateFilter('&(attr1=a)(attr2=b)(attr3=c)(attr4=d)');
  CheckHash(o, $1AAB9884);
  o := RawLdapTranslateFilter('(& ( attr1=a) (attr2=b) (attr3=c) (attr4=d))');
  CheckHash(o, $1AAB9884);
  o := RawLdapTranslateFilter('( & (attr1=a)(attr2=b)(attr3=c)(attr4=d) )');
  CheckHash(o, $1AAB9884);
  o := RawLdapTranslateFilter('(&(attr1=a)(&(attr2=b)(&(attr3=c)(attr4=d))))');
  CheckHash(o, $B1BB5EE1);
  o := RawLdapTranslateFilter('(&(givenName=John)(sn=Doe))');
  CheckHash(o, $372C9EF2);
  o := RawLdapTranslateFilter('(&)');
  CheckHash(o, $00A000A0, 'absolute true');
  o := RawLdapTranslateFilter('(|(givenName=John)(givenName=Jonathan))');
  CheckHash(o, $A9670687);
  o := RawLdapTranslateFilter('|(givenName=John)(givenName=Jonathan)');
  CheckHash(o, $A9670687);
  o := RawLdapTranslateFilter('(!(givenName=John))');
  CheckHash(o, $231C39EF);
  o := RawLdapTranslateFilter('(|)');
  CheckHash(o, $00A100A1, 'absolute false');
  o := RawLdapTranslateFilter('*');
  CheckHash(o, $01AD0187, 'present1');
  o := RawLdapTranslateFilter('(*)');
  CheckHash(o, $01AD0187, 'present2');
  o := RawLdapTranslateFilter('(uid:=jdoe)');
  CheckHash(o, $C93ADF87);
  o := RawLdapTranslateFilter('(:caseIgnoreMatch:=foo)');
  CheckHash(o, $4F000E3E);
  o := RawLdapTranslateFilter('(uid:dn:caseIgnoreMatch:=jdoe)');
  CheckHash(o, $921D9031);
  o := RawLdapTranslateFilter('(cn=*)');
  CheckHash(o, $6B6D0287, 'present3');
  o := RawLdapTranslateFilter('(cn=abc*)');
  CheckHash(o, $E8897DEA);
  o := RawLdapTranslateFilter('(cn=*lmn*)');
  CheckHash(o, $F5897DF6);
  o := RawLdapTranslateFilter('(cn=*xyz)');
  CheckHash(o, $019B7E03);
  o := RawLdapTranslateFilter('(cn=abc*def*lmn*uvw*xyz)');
  CheckHash(o, $9BA95FBA);
  o := RawLdapTranslateFilter('(createTimestamp>=20170102030405.678Z)');
  CheckHash(o, $D4CECB30);
  o := RawLdapTranslateFilter('(accountBalance<=1234)');
  CheckHash(o, $075CEC71);
  o := RawLdapTranslateFilter('accountBalance<=1234');
  CheckHash(o, $075CEC71);
  o := RawLdapTranslateFilter('(givenName~=John)');
  CheckHash(o, $7C293651);
  o := RawLdapTranslateFilter('(&(|(cn=Jon)(sn=Brion)(!(cn=Alex))))');
  CheckHash(o, $ADF30CEA);
  o := RawLdapTranslateFilter('&(objectCategory=person)(objectClass=user)' +
    '(useraccountcontrol:1.2.840.113556.1.4.803:=16)');
  CheckHash(o, $82EE2554);
  //writeln(AsnDump(o));
  CheckEqual(RawLdapTranslateFilter('(givenName=John', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('(!(givenName=John)', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('!', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('&', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('|', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('! ', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('& ', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('| ', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('!( )', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('&()', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('| ( )', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('(toto)', {noraise=}true), '');
  CheckEqual(RawLdapTranslateFilter('x', {noraise=}true), '');
  // validate ASN.1 length decoding
  o := mormot.core.text.HexToBin('0403616263');
  ap := 1;
  CheckEqual(AsnNext(ap, o), ASN1_OCTSTR);
  CheckEqual(ap, 6);
  ap := 1;
  CheckEqual(AsnNextBuffer(ap, o, av), ASN1_OCTSTR);
  CheckEqual(ap, 6);
  CheckEqual(av.Len, 3);
  ai.Data := pointer(o);
  ai.Len := length(o);
  CheckEqual(AsnNextDer(ai, av), ASN1_OCTSTR);
  CheckEqual(ai.Len, 0);
  // BER long-form length is accepted by the generic decoder, not DER
  o := mormot.core.text.HexToBin('048103616263');
  ap := 1;
  CheckEqual(AsnNext(ap, o), ASN1_OCTSTR);
  ai.Data := pointer(o);
  ai.Len := length(o);
  CheckEqual(AsnNextDer(ai, av), ASN_NULL);
  CheckEqual(ai.Len, length(o));
  // invalid initial positions must not access the buffer
  ap := 0;
  CheckEqual(AsnNext(ap, o), ASN_NULL);
  CheckEqual(ap, 0);
  Check(AsnDecLen(ap, o) = high(cardinal));
  CheckEqual(ap, 0);
  ap := -1;
  CheckEqual(AsnNextBuffer(ap, o, av), ASN_NULL);
  CheckEqual(ap, -1);
  for i := 0 to high(ASN_BADLEN) do
  begin
    // truncated or overflowing lengths, and a missing BIT STRING header byte
    o := mormot.core.text.HexToBin(ASN_BADLEN[i]);
    ap := 1;
    CheckEqual(AsnNext(ap, o), ASN_NULL, ASN_BADLEN[i]);
    CheckEqual(ap, 1, ASN_BADLEN[i]);
    ap := 1;
    CheckEqual(AsnNextBuffer(ap, o, av), ASN_NULL, ASN_BADLEN[i]);
    CheckEqual(ap, 1, ASN_BADLEN[i]);
    ap := 1;
    CheckEqual(AsnNextRaw(ap, o, ar), ASN_NULL, ASN_BADLEN[i]);
    CheckEqual(ap, 1, ASN_BADLEN[i]);
    CheckUtf8(ar = '', ASN_BADLEN[i]);
  end;
  // validate LDAP attributes definitions
  n := 0;
  ats2 := [];
  for at := low(at) to high(at) do
  begin
    CheckEqual(ToText(at), AttrTypeName[at]);
    CheckUtf8(AttributeNameType(AttrTypeName[at]) = at, AttrTypeName[at]);
    u := AttrTypeName[at];
    CheckEqual(u, AttrTypeName[at]);
    Check(pointer(u) = pointer(AttrTypeName[at]));
    UpperCaseSelf(u);
    Check(IdemPropNameU(u, AttrTypeName[at]));
    Check((u = '') or (pointer(u) <> pointer(AttrTypeName[at])));
    AttributeNameNormalize(u);
    CheckEqual(u, AttrTypeName[at]);
    Check(pointer(u) = pointer(AttrTypeName[at]));
    ats := [at];
    a := ToText(ats);
    if at = low(at) then
      Check(a = nil)
    else
    begin
      CheckEqual(length(a), 1);
      CheckEqual(a[0], ToText(at));
      include(ats2, at);
      inc(n);
      a := ToText(ats2);
      CheckEqual(length(a), n);
      for i := 0 to n - 1 do
        CheckEqual(a[i], ToText(TLdapAttributeType(i + 1)));
    end;
  end;
  for i := low(AttrTypeNameAlt) to high(AttrTypeNameAlt) do
    CheckUtf8(AttributeNameType(AttrTypeNameAlt[i]) = AttrTypeAltType[i],
      AttrTypeNameAlt[i]);
  ats := [];
  Check(ToText(ats) = nil);
  a := ToText([atOrganizationUnitName, atObjectClass, atCommonName]);
  CheckEqual(RawUtf8ArrayToCsv(a), 'objectClass,cn,ou');
  // validate LDAP attributes values and high-level recognition
  for sat := low(sat) to high(sat) do
  begin
    c := SamAccountTypeValue(sat);
    Check((c = 0) = (sat = satUnknown));
    Check(SamAccountTypeFromText(UInt32ToUtf8(c)) = sat);
  end;
  for gt := low(gt) to high(gt) do
  begin
    gts := [gt];
    Check(GroupTypesFromInteger(GroupTypesValue(gts)) = gts);
  end;
  gts := [];
  Check(GroupTypesValue(gts) = 0);
  for gt := low(gt) to high(gt) do
  begin
    include(gts, gt);
    Check(GroupTypesFromInteger(GroupTypesValue(gts)) = gts);
  end;
  for ua := low(ua) to high(ua) do
  begin
    uas := [ua];
    Check(UserAccountControlsFromInteger(UserAccountControlsValue(uas)) = uas);
  end;
  uas := [];
  Check(UserAccountControlsValue(uas) = 0);
  for ua := low(ua) to high(ua) do
  begin
    include(uas, ua);
    Check(UserAccountControlsFromInteger(UserAccountControlsValue(uas)) = uas);
  end;
  for sf := low(sf) to high(sf) do
  begin
    sfs := [sf];
    Check(SystemFlagsFromInteger(SystemFlagsValue(sfs)) = sfs);
  end;
  sfs := [];
  Check(SystemFlagsValue(sfs) = 0);
  for sf := low(sf) to high(sf) do
  begin
    include(sfs, sf);
    Check(SystemFlagsFromInteger(SystemFlagsValue(sfs)) = sfs);
  end;
  // validate LDAP resultset and LDIF content
  rl2 := nil;
  rl := TLdapResultList.Create;
  try
    u := rl.Dump({noTime=}true);
    CheckEqual(u, 'results: 0' + CRLF);
    rl2 := CopyObject(rl);
    Check(rl2 <> nil);
    Check(rl2.ClassType = TLdapResultList);
    CheckEqual(rl2.Dump({noTime=}true), u);
    CheckEqual(rl.ExportToLdifContent,
      'version: 1'#$0A'# total number of entries: 0'#$0A);
    CheckEqual(rl.Count, 0);
    CheckEqual(rl.GetJson, '{}');
    r := rl.Add;
    r.ObjectName := 'cn=foo, ou=bar';
    CheckEqual(r.ObjectName, 'CN=foo,OU=bar', 'normalized');
    CheckEqual(r.Attributes.Count, 0);
    v := 'John E Doxx';
    PWord(PAnsiChar(UniqueRawUtf8(v)) + 9)^ := $a9c3; // UTF-8 'e'acute (Delphi)
    r.Attributes[atObjectClass] := 'person';
    CheckEqual(r.Attributes.Count, 1);
    r.Attributes.AddPairs(['cn', 'John Doe',
                           'CN', v,           // CN will be identified as cn
                           'Sn', 'Doe']);     // Sn will be normalized as sn
    CheckEqual(r.Attributes.Count, 3);
    json := rl.GetJson([]);
// '{"bar":{"foo":{"objectName":"CN=foo,OU=bar","objectClass":"person","cn":["John Doe",v],"sn":"Doe"}}}'
    CheckHash(json, $8AAB69D2);
    CheckHash(rl.GetJson([roRawValues]), $8AAB69D2);
    CheckHash(rl.GetJson([roNoDCAtRoot]), $8AAB69D2);
    CheckHash(rl.GetJson([roNoObjectName]), $6A4853FA);
    CheckHash(rl.GetJson([roCanonicalNameAtRoot]), $20AF5125);
    CheckHash(rl.GetJson([roObjectNameAtRoot]), $92FE1BFD);
    CheckHash(rl.GetJson([roCommonNameAtRoot]), $047EED2F);
    CheckHash(rl.GetJson([roObjectNameWithoutDCAtRoot, roNoObjectName]), $F41233F2);
    CheckHash(rl.GetJson([roWithCanonicalName]), $C4BA2ED3);
    CheckHash(rl.GetJson([roNoObjectName, roWithCanonicalName]), $0BCFC3BC);
    c := {$ifdef OSWINDOWS}$8D553E5D{$else}$D74DDA27{$endif};
    CheckHash(rl.Dump({noTime=}true), c, 'hashDump');
    CheckHash(rl.ExportToLdifContent, $4A97B4B2, 'hashLdif');
    CopyObject(rl, rl2);
    CheckHash(rl2.Dump({noTime=}true), c, 'hashDump2');
    CheckHash(rl2.ExportToLdifContent, $4A97B4B2, 'hashLdif2');
    CheckHash(rl2.ExportToLdifContent({human=}true), $E6C54523, 'hashLdif3');
    r.Attributes.Delete(atCommonName);
    CheckEqual(r.Attributes.Count, 2);
    v := rl.GetJson([roNoObjectName]);
    CheckEqual(v, '{"bar":{"foo":{"objectClass":"person","sn":"Doe"}}}');
    r.ObjectName := 'cn=foo, ou=bar, dc=toto, dc=it';
    CheckHash(rl.GetJson([]), $DF03674D);
    CheckHash(rl.GetJson([roRawValues]), $DF03674D);
    CheckHash(rl.GetJson([roNoDCAtRoot]), $DB4EF1DC);
    CheckEqual(rl.GetJson([roNoObjectName, roNoDCAtRoot]), v);
    CheckHash(rl.ExportToLdifContent, $31A4283C, 'hashLdif4');
    o := RandomWinAnsi(200 + Random32(300));   // force not UTF-8
    Check(not IsValidUtf8(o), 'utf8');
    r.Attributes.Add('jpegphoto', o);
    o := RandomUri(50 + Random32(200)); // force pure US-ASCII
    r.Attributes.Add('longname', o); //.KnownType := atAlias;
    u := rl.ExportToLdifContent({human=}false, {maxline=}80);
    CheckEqual(rl.ExportToLdifContent({human=}true, {maxline=}80), u);
    v := rl.ExportToLdifContent({human=}false, {maxline=}0);
    CheckNotEqual(v, u);
    u := StringReplaceAll(u, #10' ', ''); // mimics maxline=0
    CheckEqual(v, u);
    CheckEqual(rl.ExportToLdifContent({human=}true,  {maxline=}0), u);
//sleep(1010); consolewrite(rl.ExportToLdifContent(true));
  finally
    rl.Free;
    rl2.Free;
  end;
  // validate LDAP settings
  l := TLdapClientSettings.Create;
  try
    CheckEqual(l.TargetUri, '');
    CheckEqual(l.KerberosDN, '');
    l.TargetHost := 'ad.synopse.info';
    CheckEqual(l.TargetUri, 'ldap://ad.synopse.info');
    l.Tls := true;
    CheckEqual(l.TargetUri, 'ldaps://ad.synopse.info:389');
    l.TargetPort := LDAP_TLS_PORT;
    CheckEqual(l.TargetUri, 'ldaps://ad.synopse.info');
    l.TargetPort := '1234';
    u := l.TargetUri;
    CheckEqual(u, 'ldaps://ad.synopse.info:1234');
    l.TargetUri := 'http://ad.synopse.com';
    CheckEqual(l.TargetUri, '');
    l.TargetUri := 'ldap2://ad.synopse.com';
    CheckEqual(l.TargetUri, '');
    l.TargetUri := 'ldap://ad.synopse.com';
    CheckEqual(l.TargetUri, 'ldap://ad.synopse.com');
    l.TargetUri := 'ad.synopse.info';
    CheckEqual(l.TargetUri, 'ldap://ad.synopse.info');
    CheckEqual(l.KerberosDN, '');
    l.TargetUri := 'ldaps://dc.test.local/test.local';
    CheckEqual(l.TargetPort, LDAP_TLS_PORT, 'ldaps:');
    Check(l.Tls);
    CheckEqual(l.KerberosDN, 'test.local');
    l.TargetUri := 'ldaps://dc.test.local:389/test.local';
    CheckEqual(l.TargetPort, LDAP_PORT, 'explicit port');
    Check(l.Tls);
    l.TargetUri := 'dc.test.local/test.local';
    CheckEqual(l.TargetPort, LDAP_PORT, 'no scheme');
    Check(not l.Tls);
    l.TargetUri := 'dc.test.local:1234/test.local';
    CheckEqual(l.TargetPort, '1234', 'no scheme with port');
    Check(not l.Tls);
    l.TargetUri := 'ldap+tls://dc.test.local/test.local';
    Check(l.StartTls);
    Check(not l.Tls);
    CheckEqual(l.TargetPort, LDAP_PORT);
    CheckEqual(l.KerberosDN, 'test.local');
    CheckEqual(l.TargetUri, 'ldap+tls://dc.test.local/test.local');
    l.TargetUri := 'LDAP+TLS://dc.test.local:1389/test.local';
    Check(l.StartTls);
    CheckEqual(l.TargetPort, '1389');
    l.Tls := true; // as after a successful StartTLS handshake
    CheckEqual(l.TargetUri, 'ldap+tls://dc.test.local:1389/test.local');
    one := TLdapClient.Create(l); // published settings copy
    try
      Check(one.Settings.StartTls);
      CheckEqual(one.Settings.TargetUri, l.TargetUri);
    finally
      one.Free;
    end;
    l.TargetUri := 'ldap://dc.test.local';
    Check(not l.StartTls);
    Check(not l.Tls);
    l.TargetUri := 'ldap+tls://dc.test.local';
    l.TargetUri := 'ldaps://dc.test.local';
    Check(not l.StartTls);
    Check(l.Tls);
    CheckEqual(l.TargetPort, LDAP_TLS_PORT);
  finally
    l.Free;
  end;
  l := TLdapClientSettings.Create;
  try
    CheckEqual(l.TargetUri, '');
    CheckEqual(l.KerberosDN, '');
    l.TargetHost := 'dc.synopse.com';
    CheckEqual(l.TargetUri, 'ldap://dc.synopse.com');
    CheckEqual(l.KerberosDN, '');
    l.KerberosDN := 'ad.synopse.com';
    v := l.TargetUri;
    CheckEqual(v, 'ldap://dc.synopse.com/ad.synopse.com');
    l.TargetUri := u;
    CheckEqual(l.TargetUri, u);
    CheckEqual(l.TargetUri, 'ldaps://ad.synopse.info:1234');
    CheckEqual(l.KerberosDN, '');
    l.TargetUri := v;
    CheckEqual(l.TargetUri, v);
    CheckEqual(l.KerberosDN, 'ad.synopse.com');
  finally
    l.Free;
  end;
  // optional LDAP client tests
  if Executable.Command.Get(['dns'], dns) then
    for i := 0 to high(dns) do
    begin
      // syntax is -dns server1 [-dns server2]
      clients := DnsLdapServices(dns[i]);
      if clients = nil then
      begin
        CheckUtf8(false, 'no Ldap for --dns %', [dns[i]]);
        continue;
      end;
      main := CldapGetBestLdapController(clients, dns[i], '');
      utc1 := GetSntpTime(dns[i]);
      if utc1 <> 0 then
      begin
        utc2 := NowUtc;
        AddConsole('% : % = %',
          [dns[i], DateTimeMSToString(utc1), DateTimeMSToString(utc2)]);
        if withntp then
          CheckSame(utc1, utc2, 1, 'NTP system B'); // allow 1 day diff
      end;
      for j := 0 to high(clients) do
      begin
        txt := '';
        if clients[j] = main then
          txt := ' (main)';
        kerberosusrpwd := false;
        one := TLdapClient.Create;
        try
          one.Settings.TargetUri := clients[j];
          one.Settings.KerberosDN := dns[i];
          if Executable.Command.Option('ldapstarttls') then
          begin
            one.Settings.TargetPort := LDAP_PORT;
            one.Settings.StartTls := true;
          end;
          try
            if Executable.Command.Get('ldapusr', usr) and
               Executable.Command.Get('ldappwd', pwd) then
            begin
              if keytab = '' then
                keytab := TKerberosKeyTabGenerator.Generate(usr, pwd);
              one.Settings.UserName := usr;
              one.Settings.Password := pwd;
              if one.Settings.StartTls or
                 Executable.Command.Option('ldaps') then
              begin
                // plain over TLS
                if not one.Settings.StartTls then
                  one.Settings.TargetPort := LDAP_TLS_PORT; // force TLS
                if one.Bind then
                  AddConsole('connected to % with TLS + plain Bind',
                    [one.Settings.TargetUri])
                else
                begin
                  CheckUtf8(false, 'Bind % res=% [%]%',
                    [one.Settings.TargetUri, one.ResultCode, one.ResultString, txt]);
                  continue;
                end;
              end
              else
                // Windows/SSPI and POSIX/GSSAPI with no prior loggued user
                if one.BindSaslKerberos('', @ku) then
                begin
                  AddConsole('connected to % with specific user % = %',
                    [one.Settings.TargetUri, usr, ku]);
                  kerberosusrpwd := true;
                end
                else
                begin
                  CheckUtf8(false, '% on ldap:% [%]%',
                    [usr, clients[j], one.ResultString, txt]);
                  continue;
                end;
            end
            else
              // Windows/SSPI and POSIX/GSSAPI with a prior loggued user (kinit)
              if one.BindSaslKerberos('', @ku) then
                AddConsole('connected to % with current Kerberos user %',
                  [one.Settings.TargetUri, ku])
              else
              begin
                CheckUtf8(false, 'currentuser on ldap:% [%]%',
                  [clients[j], one.ResultString, txt]);
                continue;
              end;
            if one.Settings.StartTls then
            begin
              Check(one.Sock.TLS.Enabled, 'StartTLS active');
              Check(one.Transmission = lctEncrypted, 'StartTLS');
              one.Sock.Close; // simulate disconnection
              Check(not one.Connected);
              Check(one.EnsureConnected('StartTLS'), 'StartTLS reconnect');
              Check(one.Transmission = lctEncrypted, 'StartTLS reconnected');
              if one.Connected then
                Check(one.Sock.TLS.Enabled, 'StartTLS active after reconnect');
            end;
            Check(one.NetbiosDN <> '', 'NetbiosDN');
            Check(one.ConfigDN <> '', 'ConfigDN');
            Check(one.Search(one.WellKnownObject(lkoUsers), {typesonly=}false,
                  '(cn=users)', ['*']), 'Search');
            Check(one.SearchResult.Count <> 0, 'SeachResult');
            AddConsole('%% = % search=%', [one.Settings.TargetHost, txt,
              one.NetbiosDN, one.SearchResult.Count]);
            for k := 0 to one.SearchResult.Count - 1 do
            begin
              res := one.SearchResult.Items[k];
              Check(res.ObjectName <> '', 'objectName');
              Check(res[atDistinguishedName] <> '', 'distinguishedName');
              sid := '';
              if res.CopyObjectSid(sid) then
                Check(sid <> '');
              FillZero(guid);
              Check(res.CopyObjectGuid(guid), 'objectGUID');
              Check(not IsNullGuid(guid));
              CheckEqual(res.CanonicalName, DNToCN(res.ObjectName));
              Check(IdemPropNameU(res.Attributes[atCommonName], 'users'), 'cn');
              Check(res.Attributes.GetByName('name') <> '', 'name');
              Check(res.Attributes.SystemFlags <> [], 'sf');
            end;
            //writeln(one.SearchResult.Dump);
          except
            on E: Exception do
              FailedRaised(E);
          end;
        finally
          one.Free;
        end;
        if kerberosusrpwd then
        begin
          Check(keytab <> '', 'keytab?');
          Check(BufferIsKeyTab(keytab), 'keytab!');
          check(DirectoryExists(TempDir), 'tempdir2');
          keytabfile := TempDir + 'keytab';
          try
            FileFromString(keytab, keytabfile);
            ku := FileIsKeyTabMachineAccountPrincipal(keytabfile, true);
            CheckUtf8(IdemPropNameU(ku, usr), '%=%', [ku, usr]);
            {$ifdef OSPOSIX}
            one := TLdapClient.Create;
            try
              one.Settings.TargetUri := clients[j];
              //one.Settings.UserName := usr;        // user from keytab
              //one.Settings.KerberosDN := dns[i];   // DN from keytab
              one.Settings.KerberosLocal := keytabfile;
              ku := '';
              Check(one.BindSaslKerberos('', @ku), 'Bind keytab');
              AddConsole('connected via keytab to % with specific user % = %',
                [one.Settings.TargetUri, usr, ku]);
            finally
              one.Free;
            end;
            {$endif OSPOSIX}
          finally
            DeleteFile(keytabfile);
          end;
        end;
      end;
    end;
end;


procedure TNetworkProtocols.DoDhcpServerShutdown;
var
  mac: TMacAddress;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  server: TDhcpServer;
  probe: TNetSocket;
  addr: TNetAddr;
  port: RawUtf8;
  i, n: integer;

  function PortCanBind: boolean;
  var
    s: TNetSocket;
  begin
    result := NewSocket(mac.IP, port, nlUdp,
                {bind=}true, 100, 100, 100, 0, s) = nrOk;
    if s <> nil then
      s.ShutdownAndClose(false);
  end;

begin
  if not GetMainMacAddress(mac, [mafRequireBroadcast]) then
  begin
    AddConsole('DHCP socket test skipped: no suitable interface');
    exit;
  end;
  // Ask the OS to select an available port.
  probe := nil;
  Check(NewSocket(cAnyHost, '0', nlUdp, {bind=}true, 100, 100, 100, 0,
    probe, @addr) = nrOk, 'ephemeral UDP bind');
  if probe = nil then
    exit;
  port := UInt32ToUtf8(addr.Port);
  probe.ShutdownAndClose(false);
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope;
    if not scope.From(mac) then
    begin
      AddConsole('DHCP socket test skipped: no scope from interface');
      exit;
    end;
    scope.ServerPort := addr.Port;
    if fOwner.MultiThread then
      n := 4   // quick test
    else
      n := 16; // default full pressure
    for i := 1 to n do
    begin
      server := TDhcpServer.Create;
      try
        server.Setup(settings);
        server.Bind(mac.IP);
        // Ensure the server actually owns the port.
        Check(not PortCanBind, 'UDP port must be occupied');
        // Exercise explicit and implicit shutdown.
        if i and 1 = 0 then
        begin
          server.Shutdown;
          Check(PortCanBind, 'UDP port reusable after Shutdown');
          // Shutdown must also be idempotent.
          server.Shutdown;
        end;
      finally
        server.Free;
      end;
      Check(PortCanBind, 'UDP port reusable after Free');
    end;
  finally
    settings.Free;
  end;
end;

function DhcpSetupError(server: TDhcpProcess; settings: TDhcpServerSettings): string;
var
  bak: boolean;
begin
  result := '';
  bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    try
      server.Setup(settings);
    except
      on E: Exception do
        result := E.ClassName + ': ' + E.Message;
    end;
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
  end;
end;

const
  DHCP_SETUP_MAC: TNetMac = ($02, 0, 0, 0, 0, 1);
  DHCP_SETUP_IP = '192.168.1.200';

function DhcpDiscoverOffer(server: TDhcpProcess; const mac: TNetMac;
  const uuid: RawByteString = ''): RawUtf8;
var
  d: TDhcpState;
  f: PAnsiChar;
begin
  FillCharFast(d, SizeOf(d), 0);
  d.BootTix32 := GetUptimeSec;
  f := d.ClientNew(dmtDiscover, mac);
  if uuid <> '' then
    DhcpAddOptionBuf(f, doClientIdentifier, pointer(uuid), length(uuid));
  d.ClientFlush(f);
  result := '';
  if (server.ComputeResponse(d) > 0) and
     (d.SendType = dmtOffer) and
     (d.Send.yiaddr <> 0) then
    result := IP4ToText(@d.Send.yiaddr);
end;

procedure TNetworkProtocols.DoDHCPSetupStaticMac;
const
  DYNAMIC_MAC: TNetMac = ($02, 0, 0, 0, 0, 2);
  RULE_MAC: TNetMac = ($02, 0, 0, 0, 0, 3);
  RUNTIME_MAC: TNetMac = ($02, 0, 0, 0, 0, 4);
  RUNTIME_IP = '192.168.1.201';
var
  scope: TDhcpScopeSettings;
  rule: TDhcpRuleSettings;
  ip: RawUtf8;
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  err: string;
begin
  settings := TDhcpServerSettings.Create;
  server := TDhcpProcess.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Static :=
      CsvToRawUtf8DynArray(MacToText(@DHCP_SETUP_MAC) + '=' + DHCP_SETUP_IP);
    err := DhcpSetupError(server, settings);
    if CheckFailed(err = '', err) then
      exit;
    CheckEqual(DhcpDiscoverOffer(server, DHCP_SETUP_MAC), DHCP_SETUP_IP,
      'configured MAC offer');
    ip := DhcpDiscoverOffer(server, DYNAMIC_MAC);
    if CheckFailed(ip <> '', 'expected a dynamic offer') then
      exit;
    rule := scope.Main.AddRule;
    rule.Mac := MacToText(@RULE_MAC);
    rule.IP := ip;
    Check(server.AddStatic(MacToText(@RUNTIME_MAC) + '=' + RUNTIME_IP));
    CheckEqual(DhcpDiscoverOffer(server, RUNTIME_MAC), RUNTIME_IP);
    server.Setup(settings);
    CheckEqual(server.Count, 1, 'removed runtime OFFER is still held');
    CheckEqual(DhcpDiscoverOffer(server, RULE_MAC), ip, 'static MAC rule');
    ip := DhcpDiscoverOffer(server, RUNTIME_MAC);
    if Check(ip <> '', 'expected an offer after reload') then
      CheckNotEqual(ip, RUNTIME_IP, 'drop runtime MAC reservation');
  finally
    server.Free;
    settings.Free;
  end;
end;

procedure TNetworkProtocols.DoDHCPSetupStaticUuid;
const
  UUID_HEX = '00112233445566778899aabbccddeeff';
  RESERVATION = UUID_HEX + '=' + DHCP_SETUP_IP;
  OTHER_MAC: TNetMac = ($02, 0, 0, 0, 0, 2);
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  uuid: RawByteString;
  offer: RawUtf8;
  err: string;
begin
  settings := TDhcpServerSettings.Create;
  server := TDhcpProcess.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Static := CsvToRawUtf8DynArray(RESERVATION);
    err := DhcpSetupError(server, settings);
    scope.Main.Static := nil;
    uuid := mormot.core.text.HexToBin(UUID_HEX);
    if CheckFailed(err = '', err) then
    begin
      // complete the sequence even if the first setup failed
      server.Setup(settings);
      offer := DhcpDiscoverOffer(server, DHCP_SETUP_MAC, uuid);
      if Check(offer <> '', 'expected an OFFER with the empty settings') then
        CheckNotEqual(offer, DHCP_SETUP_IP, 'UUID from rejected settings');
      AddConsole(FormatString('OFFER after removing rejected UUID setting: %', [offer]));
      // seed the old pool to exercise reload independently
      if CheckFailed(server.AddStatic(RESERVATION), 'seed UUID after Setup') then
        exit;
    end;
    if not CheckEqual(DhcpDiscoverOffer(server, DHCP_SETUP_MAC, uuid),
               DHCP_SETUP_IP, 'UUID offer before reload') then
      exit;
    server.Setup(settings);
    // a different chaddr rules out reusing a dynamic offer by MAC
    offer := DhcpDiscoverOffer(server, OTHER_MAC, uuid);
    if Check(offer <> '', 'expected an OFFER after reload') then
      CheckNotEqual(offer, DHCP_SETUP_IP, 'removed UUID still reserved after Setup');
  finally
    server.Free;
    settings.Free;
  end;
end;

procedure TNetworkProtocols.DoDHCPParserAndBounds;
const
  ARCH: array[0..1] of byte = (0, 7);
var
  d: TDhcpState;
  f: PAnsiChar;
  lens: TDhcpParsed;
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  rule: TDhcpRuleSettings;
  value: RawUtf8;
begin
  FillCharFast(d, SizeOf(d), 0);
  d.ClientNew(dmtDiscover, DHCP_SETUP_MAC, []);
  f := @d.Recv.options;
  FillCharFast(f^, 256, 0); // PAD before option 53: offset must be a word
  inc(f, 256);
  DhcpAddOptionByte(f, 53, ord(dmtDiscover));
  f^ := #0; // odd number of PAD bytes between TLVs
  inc(f);
  DhcpAddOptionU(f, byte(56), 'marker');
  DhcpAddOptionBuf(f, doClientArchitecture, @ARCH, SizeOf(ARCH));
  d.ClientFlush(f);
  Check(DhcpParse(@d.Recv, d.RecvLen, lens) = dmtDiscover, 'late option 53');
  CheckEqual(lens[doMessageType], 257);
  Check(lens[doClientArchitecture] > 255, 'late option 93');
  Check(DhcpFindOption(@d.Recv, 56) <> nil, 'raw option after PAD');
  Check(PosEx('"message-type":"DISCOVER"',
    DhcpParseToJson(@d.Recv, d.RecvLen)) <> 0, 'PAD in JSON decoder');
  Check(DhcpParse(@d.Recv, DHCP_PACKET_HEADER, lens) = dmtUndefined);
  Check(DhcpParse(@d.Recv, DHCP_PACKET_HEADER + 1, lens) = dmtUndefined);
  Check(DhcpParse(@d.Recv, d.RecvLen - 1, lens) = dmtUndefined, 'missing END');
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Boot.X64 := 'x64.efi';
    rule := scope.Main.AddRule;
    rule.All := Join(['{boot:"', BOOT_TXT[dcbX64], '",56:"marker"}']);
    rule.Always := '{domain-name:"pxe.local"}';
    server.Setup(settings);
    Check(server.ComputeResponse(d) > 0, 'large request');
    Check(d.RecvBoot = dcbX64, 'late architecture');
    Check(PosEx('pxe.local', d.SendToJson) <> 0, 'boot and raw option rule');
    // malformed relay-agent sub-option header must not leave decoded offsets
    f := d.ClientNew(dmtDiscover, DHCP_SETUP_MAC);
    DhcpAddOptionByte(f, 82, 1);
    d.ClientFlush(f);
    Check(d.Parse, 'outer TLV is valid');
    CheckEqual(d.RecvLensRai[dorCircuitId], 0, 'truncated RAI');
    // four legal options fit the full packet, but exceed the options-only size
    rule := scope.Main.AddRule;
    value := RawUtf8OfChar('x', 245);
    rule.Always := Join(['{200:"', value, '",201:"', value, '",202:"',
      value, '",203:"', value, '"}']);
    server.Setup(settings);
    f := d.ClientNew(dmtDiscover, DHCP_SETUP_MAC);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > DHCP_MAX_OPTIONS, 'valid large response');
    Check(d.SendLen <= SizeOf(d.Send));
    Check(DhcpParse(@d.Send, d.SendLen, lens) = dmtOffer, 'large OFFER');
    // the same precomputed blob must be rejected before writing past Send
    value := RawUtf8OfChar('x', 250);
    rule.Always := Join(['{200:"', value, '",201:"', value, '",202:"',
      value, '",203:"', value, '",204:"', value, '"}']);
    server.Setup(settings);
    f := d.ClientNew(dmtDiscover, DHCP_SETUP_MAC);
    d.ClientFlush(f);
    d.BootTix32 := 12345;
    CheckEqual(server.ComputeResponse(d), 0, 'oversized always blob');
    CheckEqual(d.SendLen, 0);
    CheckEqual(d.BootTix32, 12345, 'no write after Send');
  finally
    settings.Free;
    server.Free;
  end;
  // the last available byte can hold END; a 256-byte TLV cannot be encoded
  FillCharFast(d, SizeOf(d), 0);
  d.SendEnd := @d.Send.options[high(d.Send.options)];
  CheckEqual(d.Flush, SizeOf(d.Send), 'exact packet capacity');
  CheckEqual(d.Send.options[high(d.Send.options)], 255);
  d.SendEnd := @d.Send.options;
  d.SendOptions := [];
  value := RawUtf8OfChar('x', 256);
  d.AddOptionOnceU(doDomainName, pointer(value));
  CheckEqual(d.Flush, 0, 'TLV length overflow');
end;

procedure TNetworkProtocols.DoDHCPSubPools;
const
  RULE_MAC: TNetMac = ($02, 0, 0, 0, 0, 2);
  DYNAMIC_MAC: TNetMac = ($02, 0, 0, 0, 0, 3);
  POOL_A_MAC: TNetMac = ($02, 0, 0, 0, 0, 4);
  POOL_B_MAC: TNetMac = ($02, 0, 0, 0, 0, 5);
  UUID_HEX = '00112233445566778899aabbccddeeff';
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  a, b: TDhcpPoolSettings;
  rule: TDhcpRuleSettings;
  d: TDhcpState;
  f: PAnsiChar;
  mac: TNetMac;
  uuid: RawByteString;
  i: integer;
begin
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Min := '192.168.1.10';
    scope.Main.Max := '192.168.1.17';
    // intentionally unsorted; a rule in A reserves an IP in later pool B
    a := scope.AddPool;
    a.Min := '192.168.1.16';
    a.Max := '192.168.1.17';
    a.Mac := MacToText(@POOL_A_MAC);
    rule := a.AddRule;
    rule.Mac := MacToText(@RULE_MAC);
    rule.IP := '192.168.1.11';
    b := scope.AddPool;
    b.Min := '192.168.1.10';
    b.Max := '192.168.1.11';
    b.Mac := MacToText(@POOL_B_MAC);
    scope.Main.Static := CsvToRawUtf8DynArray(
      MacToText(@DHCP_SETUP_MAC) + '=192.168.1.10');
    server.Setup(settings);
    CheckEqual(DhcpDiscoverOffer(server, DHCP_SETUP_MAC), '192.168.1.10');
    CheckEqual(DhcpDiscoverOffer(server, RULE_MAC), '192.168.1.11');
    // a main-pool client cannot request a free IP belonging to a subpool
    FillCharFast(d, SizeOf(d), 0);
    f := d.ClientNew(dmtDiscover, DYNAMIC_MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4('192.168.1.16'));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(IP4ToText(@d.Send.yiaddr), '192.168.1.12', 'pool ownership');
    // a new static reservation overrides even the cached dynamic lease
    Check(server.AddStatic(MacToText(@DYNAMIC_MAC) + '=192.168.1.16'));
    CheckEqual(DhcpDiscoverOffer(server, DYNAMIC_MAC), '192.168.1.16');
    // fill the remaining main pool; wrapping must skip the initial subpool
    mac := DYNAMIC_MAC;
    for i := 13 to 15 do
    begin
      mac[5] := i;
      CheckEqual(DhcpDiscoverOffer(server, mac),
        '192.168.1.' + Int32ToUtf8(i));
    end;
    mac[5] := 18;
    CheckEqual(DhcpDiscoverOffer(server, mac), '', 'main pool exhausted');
    // a MAC-style option 61 must not suppress a matching option 97 UUID
    Check(server.AddStatic(UUID_HEX + '=192.168.1.17'));
    uuid := mormot.core.text.HexToBin('00' + UUID_HEX);
    CheckEqual(length(uuid), 17, 'UUID97 size');
    CheckEqualHex(uuid, '00' + UUID_HEX, 'UUID97 bytes');
    f := d.ClientNew(dmtDiscover, DHCP_SETUP_MAC);
    DhcpAddOptionBuf(f, doClientIdentifier, @DHCP_SETUP_MAC, SizeOf(TNetMac));
    DhcpAddOptionBuf(f, doUuidClientIdentifier, pointer(uuid), length(uuid));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(IP4ToText(@d.Send.yiaddr), '192.168.1.17', 'UUID fallback');
    server.Setup(settings);
    CheckEqual(DhcpDiscoverOffer(server, DHCP_SETUP_MAC), '192.168.1.10');
    CheckEqual(DhcpDiscoverOffer(server, RULE_MAC), '192.168.1.11');
  finally
    settings.Free;
    server.Free;
  end;
end;

procedure TNetworkProtocols.DoDHCPStaticLeaseConsistency;
const
  OTHER_MAC: TNetMac = ($02, 0, 0, 0, 0, 2);
  THIRD_MAC: TNetMac = ($02, 0, 0, 0, 0, 3);
  FOURTH_MAC: TNetMac = ($02, 0, 0, 0, 0, 4);
  UUID_HEX = '00112233445566778899aabbccddeeff';
  IP1 = '192.168.1.10';
  IP2 = '192.168.1.11';
  IP3 = '192.168.1.12';
  SUBIP = '192.168.1.20';
  SUBFREE = '192.168.1.21';
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  sub: TDhcpPoolSettings;
  s: PDhcpScope;
  p: PDhcpLease;
  d: TDhcpState;
  f: PAnsiChar;
  total: integer;
  sequence: cardinal;
  mac, other, third: RawUtf8;

  procedure Discover(const m: TNetMac; const ip: RawUtf8);
  begin
    f := d.ClientNew(dmtDiscover, m);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(ip));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtOffer);
    CheckEqual(d.Send.yiaddr, ToIP4(ip));
  end;

  procedure Request(const m: TNetMac; const ip: RawUtf8; renew: boolean);
  begin
    f := d.ClientNew(dmtRequest, m);
    if renew then
      d.Recv.ciaddr := ToIP4(ip)
    else
      DhcpAddOption32(f, doRequestedAddress, ToIP4(ip));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtAck);
    CheckEqual(d.Send.yiaddr, ToIP4(ip));
  end;

begin
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Min := IP1;
    scope.Main.Max := '192.168.1.30';
    sub := scope.AddPool;
    sub.Min := SUBIP;
    sub.Max := '192.168.1.30';
    sub.Mac := MacToText(@THIRD_MAC);
    // intentionally unsorted subpools, also check lease retention on reload
    sub := scope.AddPool;
    sub.Min := '192.168.1.15';
    sub.Max := '192.168.1.19';
    sub.Mac := MacToText(@FOURTH_MAC);
    server.Setup(settings);
    FillCharFast(d, SizeOf(d), 0);
    d.BootTix32 := GetUptimeSec;
    mac := MacToText(@DHCP_SETUP_MAC);
    other := MacToText(@OTHER_MAC);
    third := MacToText(@THIRD_MAC);
    Discover(DHCP_SETUP_MAC, IP1);
    Check(not server.AddStatic(other + '=' + IP1), 'pending OFFER conflict');
    Request(DHCP_SETUP_MAC, IP1, false);
    Discover(THIRD_MAC, SUBIP);
    Request(THIRD_MAC, SUBIP, false);
    Check(not server.AddStatic(other + '=' + IP1), 'active MAC conflict');
    Check(not server.AddStatic(UUID_HEX + '=' + IP1), 'active UUID conflict');
    Check(not server.AddStatic(IP1), 'active bare IP conflict');
    Check(not server.AddStatic(mac + '=' + SUBFREE), 'active MAC moved to subpool');
    CheckEqual(server.Count, 2);
    s := server.GetScope(IP1);
    Check(not s^.Main.IsStaticIP(ToIP4(IP1)), 'no partial static registration');
    // a rejected reload must keep the live lease database and remain operational
    scope.Main.Static := CsvToRawUtf8DynArray(other + '=' + IP1);
    Check(settings.Verify = '', 'valid configuration without live leases');
    sequence := server.ModifSequence;
    Check(DhcpSetupError(server, settings) <> '', 'reload IP conflict');
    CheckEqual(server.ModifSequence, sequence, 'failed reload not dirty');
    CheckEqual(server.Count, 2);
    Request(DHCP_SETUP_MAC, IP1, true); // no successful Setup() in between
    scope.Main.Static := CsvToRawUtf8DynArray(mac + '=' + SUBFREE);
    sequence := server.ModifSequence;
    Check(DhcpSetupError(server, settings) <> '', 'reload MAC move conflict');
    CheckEqual(server.ModifSequence, sequence, 'failed reload not dirty');
    CheckEqual(server.Count, 2);
    Request(THIRD_MAC, SUBIP, true);
    scope.Main.Static := nil;
    server.Setup(settings);
    Request(DHCP_SETUP_MAC, IP1, true);
    Request(THIRD_MAC, SUBIP, true);
    s := server.GetScope(SUBIP);
    Check(s^.FindPool(ToIP4(SUBIP))^.FindIp4(ToIP4(SUBIP)) <> nil,
      'active subpool lease retained after reload');
    // same MAC and same IP: convert, no duplicate persisted dynamic entry
    Check(server.AddStatic(mac + '=' + IP1), 'convert active lease to static');
    CheckEqual(server.Count, 1);
    Check(not server.AddStatic(mac + '=' + SUBFREE), 'duplicate MAC across pools');
    Check(server.AddStatic(UUID_HEX + '=192.168.1.22'));
    Check(not server.AddStatic(UUID_HEX + '=192.168.1.14'), 'duplicate UUID across pools');
    CheckEqual(DhcpDiscoverOffer(server, DHCP_SETUP_MAC), IP1);
    CheckEqual(PosEx(' ' + IP1, server.SaveToText), 0);
    // same-MAC conversion through settings reload, including a subpool
    scope.Main.Static := CsvToRawUtf8DynArray(third + '=' + SUBIP);
    server.Setup(settings);
    CheckEqual(server.Count, 1, 'reload converts matching lease and holds old IP');
    CheckEqual(DhcpDiscoverOffer(server, THIRD_MAC), SUBIP);
    scope.Main.Static := nil;
    server.Setup(settings);
    // expired dynamic entry may be reclaimed by another client
    Discover(OTHER_MAC, IP2);
    Request(OTHER_MAC, IP2, false);
    s := server.GetScope(IP2);
    p := s^.Main.FindIp4(ToIP4(IP2));
    if CheckFailed(p <> nil, 'lease before expiry') then
      exit;
    total := 0;
    s^.CheckOutdated(p^.Expired + 1, total);
    Check(p^.State = lsOutdated);
    Check(server.AddStatic(third + '=' + IP2), 'recycle outdated lease');
    Check(s^.Main.FindIp4(ToIP4(IP2)) = nil);
    CheckEqual(DhcpDiscoverOffer(server, THIRD_MAC), IP2);
    // a live DECLINE quarantine is not a recyclable lease
    Discover(OTHER_MAC, IP3);
    f := d.ClientNew(dmtDecline, OTHER_MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP3));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0);
    p := s^.Main.FindIp4(ToIP4(IP3));
    if CheckFailed(p <> nil, 'quarantined lease') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(not server.AddStatic(IP3), 'reject active quarantine');
    scope.Main.Static := CsvToRawUtf8DynArray(IP3);
    Check(DhcpSetupError(server, settings) <> '', 'reject reload quarantine');
    // rejection leaves the previous database intact
    s := server.GetScope(IP3);
    p := s^.Main.FindIp4(ToIP4(IP3));
    if CheckFailed(p <> nil, 'quarantine preserved') then
      exit;
    total := 0;
    s^.CheckOutdated(p^.Expired + 1, total);
    scope.Main.Static := nil;
    server.Setup(settings);
    Check(server.AddStatic(IP3), 'reserve after quarantine expiration');
  finally
    server.Free;
    settings.Free;
  end;
end;

procedure TNetworkProtocols.DoDHCPLeaseImport;
const
  MAIN_IP = '192.168.1.10';
  SUB_IP = '192.168.1.20';
  STATIC_IP = '192.168.1.21';
  MAC1: TNetMac = ($02, 0, 0, 0, 0, 1);
  MAC2: TNetMac = ($02, 0, 0, 0, 0, 2);
  MAC3: TNetMac = ($02, 0, 0, 0, 0, 3);
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  sub: TDhcpPoolSettings;
  s: PDhcpScope;
  future, past, good: RawUtf8;
  fn, badfn: TFileName;
  sequence: cardinal;
begin
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  fn := WorkDir + 'dhcp-import-test.leases';
  badfn := WorkDir + 'dhcp-import-invalid.leases';
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Min := MAIN_IP;
    scope.Main.Max := '192.168.1.30';
    sub := scope.AddPool;
    sub.Min := SUB_IP;
    sub.Max := '192.168.1.25';
    scope.Main.Static := CsvToRawUtf8DynArray(MacToText(@MAC3) + '=' + STATIC_IP);
    future := Int64ToUtf8(UnixTimeUtc + 3600) + ' ';
    past := Int64ToUtf8(UnixTimeUtc - 1) + ' ';
    good := future + MacToText(@MAC1) + ' ' + MAIN_IP + #10 +
            future + MacToText(@MAC2) + ' ' + SUB_IP + #10;
    // FileName can be set before Setup(): Main then subpool in the file
    Check(FileFromString(good, fn));
    server.FileName := fn;
    server.Setup(settings);
    s := server.GetScope(MAIN_IP);
    CheckEqual(server.Count, 2);
    Check(s^.Main.FindIp4(ToIP4(MAIN_IP)) <> nil, 'main imported');
    Check(s^.Main.FindIp4(ToIP4(SUB_IP)) = nil, 'no subpool lease in main');
    Check(s^.FindPool(ToIP4(SUB_IP))^.FindIp4(ToIP4(SUB_IP)) <> nil);
    Check(not server.LoadFromText(good + future + MacToText(@MAC2) + ' ' +
      STATIC_IP + #10), 'reject active lease on static IP');
    CheckEqual(server.Count, 2, 'failed load keeps leases');
    Check(not server.LoadFromText(future + MacToText(@MAC3) + ' ' + MAIN_IP),
      'reject active MAC at different reserved IP');
    Check(not server.LoadFromText(good + future + MacToText(@MAC1) + ' ' +
      SUB_IP + #10), 'reject duplicate IP');
    Check(not server.LoadFromText(good + future + MacToText(@MAC1) +
      ' 192.168.1.11'#10), 'reject duplicate MAC');
    CheckEqual(server.Count, 2);
    Check(s^.Main.FindIp4(ToIP4(MAIN_IP)) <> nil);
    Check(s^.FindPool(ToIP4(SUB_IP))^.FindIp4(ToIP4(SUB_IP)) <> nil);
    // a new lease file may fail even after the candidate scope was prepared
    Check(FileFromString(future + MacToText(@MAC2) + ' ' + STATIC_IP + #10, badfn));
    settings.FileName := badfn;
    sequence := server.ModifSequence;
    Check(DhcpSetupError(server, settings) <> '', 'reject conflicting live lease file');
    Check(server.GetScope(MAIN_IP) = s, 'old scope retained');
    Check(server.FileName = fn, 'old lease file retained');
    CheckEqual(server.ModifSequence, sequence, 'failed file reload not dirty');
    CheckEqual(server.Count, 2);
    CheckEqual(DhcpDiscoverOffer(server, MAC1), MAIN_IP, 'still serving old binding');
    settings.FileName := '';
    s := server.GetScope(MAIN_IP);
    Check(server.LoadFromText(good + past + MacToText(@MAC1) + ' ' +
      STATIC_IP + #10 + future + MacToText(@MAC3) + ' ' + STATIC_IP + #10),
      'skip expired conflict and convert matching static');
    CheckEqual(server.Count, 2);
    Check(s^.FindPool(ToIP4(STATIC_IP))^.FindIp4(ToIP4(STATIC_IP)) = nil);
    Check(server.RemoveStatic(STATIC_IP), 'remove imported static binding');
    Check(not server.AddStatic(MacToText(@MAC2) + '=' + STATIC_IP),
      'imported active expiry was retained');
    // a conflicting startup file must not enable the server
    FreeAndNil(server);
    server := TDhcpProcess.Create;
    good := future + MacToText(@MAC2) + ' ' + STATIC_IP + #10;
    Check(FileFromString(good, fn));
    server.FileName := fn;
    Check(DhcpSetupError(server, settings) <> '', 'reject startup conflict');
    CheckEqual(DhcpDiscoverOffer(server, MAC1), '', 'failed startup does not serve');
    server.Shutdown;
    FreeAndNil(server);
    CheckEqual(StringFromFile(fn), good, 'failed setup must not overwrite leases');
  finally
    server.Free;
    settings.Free;
    DeleteFile(fn);
    DeleteFile(badfn);
  end;
end;

procedure TNetworkProtocols.DoDHCPStaticRemoval;
const
  IP = '192.168.1.10';
  MAC2: TNetMac = ($02, 0, 0, 0, 0, 2);
  UUID_HEX = '00112233445566778899aabbccddeeff';
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  pool: PDhcpPool;
  p: PDhcpLease;
  d: TDhcpState;
  f: PAnsiChar;
  now, expiry: cardinal;
  total: integer;
  mac, other: RawUtf8;
  uuid: RawByteString;
begin
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Min := IP;
    scope.Main.Max := '192.168.1.11';
    scope.LeaseTimeSeconds := 120;
    mac := MacToText(@DHCP_SETUP_MAC);
    other := MacToText(@MAC2);
    scope.Main.Static := CsvToRawUtf8DynArray(mac + '=' + IP + ',192.168.1.11');
    server.Setup(settings);
    pool := @server.Scope[0].Main;
    // never used: no hold is needed
    Check(server.RemoveStatic(IP));
    Check(pool^.FindIp4(ToIP4(IP)) = nil);
    Check(server.AddStatic(mac + '=' + IP));
    FillCharFast(d, SizeOf(d), 0);
    now := GetUptimeSec;
    d.BootTix32 := now;
    f := d.ClientNew(dmtRequest, DHCP_SETUP_MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtAck);
    expiry := pool^.StaticMac[0].Expired;
    CheckEqual(expiry, now + 120, 'static ACK expiry');
    pool^.AddRule(['{mac:"', mac, '",always:{"lease-time":3600}}']);
    d.ClientFlush(d.ClientNew(dmtRequest, DHCP_SETUP_MAC));
    Check(server.ComputeResponse(d) > 0);
    expiry := pool^.StaticMac[0].Expired;
    CheckEqual(expiry, now + 3600, 'custom option 51 expiry');
    Check(pool^.DeleteRule(0));
    d.ClientFlush(d.ClientNew(dmtRequest, DHCP_SETUP_MAC));
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(pool^.StaticMac[0].Expired, expiry, 'shorter ACK keeps old expiry');
    d.ClientFlush(d.ClientNew(dmtDiscover, DHCP_SETUP_MAC));
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(pool^.StaticMac[0].Expired, expiry, 'OFFER keeps ACK expiry');
    d.ClientFlush(d.ClientNew(dmtInform, DHCP_SETUP_MAC));
    d.Recv.ciaddr := ToIP4(IP);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(pool^.StaticMac[0].Expired, expiry, 'INFORM keeps ACK expiry');
    server.Setup(settings); // unchanged reservation retains its expiry
    pool := @server.Scope[0].Main;
    CheckEqual(pool^.StaticMac[0].Expired, expiry, 'reload keeps ACK expiry');
    scope.Main.Static := CsvToRawUtf8DynArray(other + '=' + IP + ',192.168.1.11');
    Check(DhcpSetupError(server, settings) <> '', 'reject active owner change');
    scope.Main.Static := CsvToRawUtf8DynArray('192.168.1.11');
    server.Setup(settings); // remove the reservation through reload
    pool := @server.Scope[0].Main;
    p := pool^.FindIp4(ToIP4(IP));
    if CheckFailed(p <> nil, 'removed reservation hold') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(IsZero(p^.Mac));
    CheckEqual(p^.Expired, expiry);
    CheckEqual(pool^.NextIp4, 0, 'exhausted pool cannot recycle hold');
    Check(not server.AddStatic(other + '=' + IP), 'hold also blocks static registration');
    Check(not server.LoadFromText(Int64ToUtf8(UnixTimeUtc + 3600) + ' ' +
      other + ' ' + IP), 'import cannot override hold');
    Check(server.LoadFromText(''), 'live import preserves holds');
    p := pool^.FindIp4(ToIP4(IP));
    if CheckFailed(p <> nil, 'hold survived import') then
      exit;
    total := 0;
    pool^.Scope^.CheckOutdated(expiry + 1, total);
    CheckEqual(pool^.NextIp4, ToIP4(IP), 'hold recycled after expiration');
    // valid RELEASE of a known static MAC clears its individual expiry
    Check(server.AddStatic(mac + '=' + IP));
    pool^.AddRule(['{mac:"', mac, '",always:{"lease-time":4294967295}}']);
    d.ClientFlush(d.ClientNew(dmtRequest, DHCP_SETUP_MAC));
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(pool^.StaticMac[0].Expired, high(cardinal), 'infinite lease');
    Check(pool^.DeleteRule(0));
    d.ClientFlush(d.ClientNew(dmtRelease, DHCP_SETUP_MAC));
    d.Recv.ciaddr := ToIP4(IP);
    CheckEqual(server.ComputeResponse(d), 0);
    Check(server.RemoveStatic(IP));
    Check(pool^.FindIp4(ToIP4(IP)) = nil, 'released static MAC not held');
    // anonymous UUID: conservative scope watermark, no per-reservation array
    Check(server.AddStatic(UUID_HEX + '=' + IP));
    uuid := mormot.core.text.HexToBin(UUID_HEX);
    f := d.ClientNew(dmtRequest, MAC2);
    DhcpAddOptionBuf(f, doClientIdentifier, pointer(uuid), length(uuid));
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtAck);
    Check(server.RemoveStatic(IP));
    p := pool^.FindIp4(ToIP4(IP));
    if CheckFailed(p <> nil, 'removed UUID held') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(p^.Expired > now);
    CheckEqual(pool^.NextIp4, 0, 'UUID hold prevents reuse');
    total := 0;
    pool^.Scope^.CheckOutdated(p^.Expired + 1, total);
    CheckEqual(pool^.NextIp4, ToIP4(IP));
    // rule with IP assignment must stop offering it after RemoveStatic()
    pool^.AddRule(['{all:{"user-class":"hold"},ip:"', IP,
      '",always:{"domain-name":"test"}}']);
    f := d.ClientNew(dmtRequest, MAC2);
    DhcpAddOptionShort(f, doUserClass, 'hold');
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtAck);
    Check(server.RemoveStatic(IP));
    CheckEqual(pool^.Policies[0].ip, 0, 'rule no longer assigns removed IP');
    f := d.ClientNew(dmtDiscover, MAC2);
    DhcpAddOptionShort(f, doUserClass, 'hold');
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0, 'removed rule cannot bypass hold');
  finally
    server.Free;
    settings.Free;
  end;
end;

procedure DhcpAbortResponse(Sender: TDhcpProcess; var State: TDhcpState);
begin
  State.SendEnd := nil;
end;

procedure TNetworkProtocols.DoDHCPSharedLeaseLifecycle;
const
  IP1 = '192.168.1.10';
  IP2 = '192.168.1.11';
  IP3 = '192.168.1.12';
  MAC2: TNetMac = ($02, 0, 0, 0, 0, 2);
  MAC3: TNetMac = ($02, 0, 0, 0, 0, 3);
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  pool: PDhcpPool;
  p: PDhcpLease;
  d: TDhcpState;
  f: PAnsiChar;
  now, expiry: cardinal;
  mac, saved: RawUtf8;

  procedure Frame(kind: TDhcpMessageType; const m: TNetMac; const ip: RawUtf8);
  begin
    f := d.ClientNew(kind, m);
    if ip <> '' then
      DhcpAddOption32(f, doRequestedAddress, ToIP4(ip));
    d.ClientFlush(f);
  end;

begin
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Min := IP1;
    scope.Main.Max := '192.168.1.13';
    scope.LeaseTimeSeconds := 120;
    scope.Options := scope.Options + [dsoInformRateLimit];
    server.Setup(settings);
    pool := @server.Scope[0].Main;
    FillCharFast(d, SizeOf(d), 0);
    now := GetUptimeSec;
    d.BootTix32 := now;
    mac := MacToText(@DHCP_SETUP_MAC);
    Frame(dmtDiscover, DHCP_SETUP_MAC, IP1);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(d.Send.yiaddr, ToIP4(IP1));
    Frame(dmtDiscover, DHCP_SETUP_MAC, '');
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(d.Send.yiaddr, ToIP4(IP1), 'retransmitted OFFER keeps IP');
    Frame(dmtRequest, DHCP_SETUP_MAC, IP1);
    Check(server.ComputeResponse(d) > 0);
    p := pool^.FindIp4(ToIP4(IP1));
    if CheckFailed(p <> nil, 'dynamic binding') then
      exit;
    Check(p^.State = lsAck);
    CheckEqual(p^.Expired, now + 120);
    d.BootTix32 := now + 1;
    Frame(dmtDiscover, DHCP_SETUP_MAC, IP2);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(d.Send.yiaddr, ToIP4(IP1));
    Check(p^.State = lsAck, 'DISCOVER preserves ACK');
    CheckEqual(p^.Expired, now + 120);
    Check(PosEx(' ' + mac + ' ' + IP1, server.SaveToText) <> 0, 'ACK still persisted');
    p := pool^.FindIp4(ToIP4(IP1)); // SaveToText may compact
    if CheckFailed(p <> nil, 'expected binding') then
      exit;
    pool^.AddRule(['{mac:"', mac, '",always:{"lease-time":3600}}']);
    Frame(dmtRequest, DHCP_SETUP_MAC, IP1);
    Check(server.ComputeResponse(d) > 0);
    expiry := now + 1 + 3600;
    CheckEqual(p^.Expired, expiry, 'dynamic custom lease time');
    Check(pool^.DeleteRule(0));
    Frame(dmtRequest, DHCP_SETUP_MAC, '');
    d.Recv.ciaddr := ToIP4(IP1);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(p^.Expired, expiry, 'shorter ACK preserves expiry');
    Frame(dmtRequest, DHCP_SETUP_MAC, IP2);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtNak, 'wrong option 50');
    Frame(dmtRequest, DHCP_SETUP_MAC, '');
    d.Recv.ciaddr := ToIP4(IP2);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtNak, 'wrong ciaddr');
    CheckEqual(p^.Expired, expiry);
    pool^.AddRule(['{mac:"', mac, '",always:{"lease-time":7200}}']);
    server.OnComputeResponse := DhcpAbortResponse;
    Frame(dmtRequest, DHCP_SETUP_MAC, IP1);
    CheckEqual(server.ComputeResponse(d), 0);
    Check(p^.State = lsAck);
    CheckEqual(p^.Expired, expiry, 'aborted ACK preserves old binding');
    Frame(dmtRequest, MAC2, IP2);
    CheckEqual(server.ComputeResponse(d), 0);
    Check(pool^.FindIp4(ToIP4(IP2)) = nil, 'aborted new ACK not committed');
    server.OnComputeResponse := nil;
    Check(pool^.DeleteRule(0));
    // INFORM tracking must never downgrade or duplicate an acknowledged lease
    server.OnIdle(Int64(now) * 1000); // enable optional per-second tracking
    p := pool^.FindIp4(ToIP4(IP1));
    if CheckFailed(p <> nil, 'expected binding') then
      exit;
    Frame(dmtInform, DHCP_SETUP_MAC, '');
    d.Recv.ciaddr := ToIP4(IP1);
    Check(server.ComputeResponse(d) > 0);
    Check(p^.State = lsAck, 'INFORM preserves ACK');
    CheckEqual(p^.Expired, expiry);
    Frame(dmtInform, MAC2, '');
    d.Recv.ciaddr := ToIP4(IP1);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(server.Count, 2, 'INFORM adds only a MAC rate-limit slot');
    p := pool^.FindMac(d.Mac64);
    if CheckFailed(p <> nil, 'INFORM rate slot') then
      exit;
    CheckEqual(p^.IP4, 0);
    Check(server.ComputeResponse(d) > 0);
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(server.ComputeResponse(d), 0, 'unknown MAC INFORM rate limited');
    p := pool^.FindIp4(ToIP4(IP1)); // the rate-limit slot may reallocate Entry[]
    if CheckFailed(p <> nil, 'binding after foreign INFORM') then
      exit;
    Frame(dmtDecline, DHCP_SETUP_MAC, IP2);
    CheckEqual(server.ComputeResponse(d), 0);
    Check(p^.State = lsAck, 'mismatched DECLINE preserves lease');
    Check(pool^.FindIp4(ToIP4(IP2)) = nil);
    f := d.ClientNew(dmtDecline, DHCP_SETUP_MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP1));
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.1.2'));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0);
    Check(p^.State = lsAck, 'DECLINE for another server ignored');
    Frame(dmtDecline, DHCP_SETUP_MAC, IP1);
    CheckEqual(server.ComputeResponse(d), 0);
    p := pool^.FindIp4(ToIP4(IP1));
    if CheckFailed(p <> nil, 'DECLINE after ACK') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(IsZero(p^.Mac));
    // infinite dynamic lease is representable both on the wire and on disk
    pool^.AddRule(['{mac:"', MacToText(@MAC2), '",always:{"lease-time":4294967295}}']);
    Frame(dmtRequest, MAC2, IP2);
    Check(server.ComputeResponse(d) > 0);
    p := pool^.FindIp4(ToIP4(IP2));
    if CheckFailed(p <> nil, 'expected binding') then
      exit;
    CheckEqual(p^.Expired, high(cardinal));
    saved := server.SaveToText;
    Check(PosEx('0 ' + MacToText(@MAC2) + ' ' + IP2, saved) <> 0,
      'infinite lease persisted');
    Check(server.LoadFromText(saved));
    p := pool^.FindIp4(ToIP4(IP2));
    if CheckFailed(p <> nil, 'infinite lease restored') then
      exit;
    Check(p^.State = lsAck);
    CheckEqual(p^.Expired, high(cardinal));
    scope.Main.Min := IP3;
    server.Setup(settings);
    pool := @server.Scope[0].Main;
    p := pool^.FindIp4(ToIP4(IP2));
    if CheckFailed(p <> nil, 'range shrink retains outstanding IP') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(IsZero(p^.Mac));
    CheckEqual(p^.Expired, high(cardinal));
    scope.Main.Min := IP1;
    server.Setup(settings);
    pool := @server.Scope[0].Main;
    Check(not server.AddStatic(MacToText(@MAC3) + '=' + IP2), 'range restored: hold remains');
    Frame(dmtRequest, MAC3, IP2);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtNak, 'retired address cannot be reallocated');
    // INFORM-only hold must not be re-used as a DHCP binding of that MAC
    Frame(dmtInform, MAC3, '');
    d.Recv.ciaddr := ToIP4(IP3);
    Check(server.ComputeResponse(d) > 0);
    p := pool^.FindIp4(ToIP4(IP3));
    if CheckFailed(p <> nil, 'INFORM-only hold') then
      exit;
    Check(p^.State = lsUnavailable);
    Frame(dmtRequest, MAC3, IP3);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtNak, 'INFORM hold not a reusable lease');
  finally
    server.Free;
    settings.Free;
  end;
end;

type
  // store the DDNS commands, instead of running the script in the background
  TDhcpProcessHook = class(TDhcpProcess)
  protected
    function OnBackgroundExecute(
      const ctx: TOnDhcpBackgroundExecute): boolean; override;
  public
    Commands: RawUtf8;
  end;

function TDhcpProcessHook.OnBackgroundExecute(
  const ctx: TOnDhcpBackgroundExecute): boolean;
begin
  Append(Commands, StringToUtf8(ctx.cmd), #10);
  result := true;
end;

procedure TNetworkProtocols.DoDHCPDnsScript;
const
  IP = '192.168.1.10';
  MAC: TNetMac = ($02, $11, $22, $33, $44, $55);
var
  server: TDhcpProcessHook;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  d: TDhcpState;
  f: PAnsiChar;
  script: RawUtf8;
begin
  server := TDhcpProcessHook.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.DynDnsScript := Executable.ProgramFileName; // any existing file
    script := StringToUtf8(scope.DynDnsScript);
    scope.Main.Min := IP;
    scope.Main.Max := '192.168.1.11';
    server.Setup(settings);
    FillCharFast(d, SizeOf(d), 0);
    d.BootTix32 := GetUptimeSec;
    // validate the exact command lines, with the default DynDnsTrustSecs
    f := d.ClientNew(dmtRequest, MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP));
    DhcpAddOptionShort(f, doHostName, 'host');
    DhcpAddOptionU(f, doFqdn, UnescapeHex('\00\00\00host.test'));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtAck);
    CheckEqual(server.Commands,
      script + ' IPV4 add 192.168.1.10 02:11:22:33:44:55 host.test'#10, 'add');
    server.Commands := '';
    d.ClientFlush(d.ClientNew(dmtRelease, MAC));
    d.Recv.ciaddr := ToIP4(IP);
    CheckEqual(server.ComputeResponse(d), 0);
    CheckEqual(server.Commands,
      script + ' IPV4 delete 192.168.1.10 02:11:22:33:44:55'#10, 'delete');
  finally
    server.Free;
    settings.Free;
  end;
end;

procedure TNetworkProtocols.DoDHCPRemoveLease;
const
  IP1 = '192.168.1.10';
  IP2 = '192.168.1.11';
  IP3 = '192.168.1.12';
  IP4 = '192.168.1.13';
  SUBIP = '192.168.1.14'; // in a secondary pool
  MAC2: TNetMac = ($02, 0, 0, 0, 0, 2);
  MAC3: TNetMac = ($02, 0, 0, 0, 0, 3);
  SUBMAC: TNetMac = ($02, 0, 0, 0, 0, 4);
var
  server: TDhcpProcessHook;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  sub: TDhcpPoolSettings;
  s: PDhcpScope;
  pool: PDhcpPool;
  p: PDhcpLease;
  d: TDhcpState;
  f: PAnsiChar;
  sequence: cardinal;
  txt1, txt2: RawUtf8;

  procedure Request(const mac: TNetMac; const ip: RawUtf8;
    const host: ShortString = '');
  begin
    f := d.ClientNew(dmtRequest, mac);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(ip));
    if host <> '' then
      DhcpAddOptionShort(f, doHostName, host);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtAck, 'ACK');
    CheckEqual(IP4ToText(@d.Send.yiaddr), ip);
  end;

begin
  server := TDhcpProcessHook.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.DynDnsScript := Executable.ProgramFileName; // any existing file
    scope.Main.Min := IP1;
    scope.Main.Max := '192.168.1.15';
    sub := scope.AddPool;
    sub.Min := SUBIP;
    sub.Max := '192.168.1.15';
    sub.Mac := MacToText(@SUBMAC);
    scope.LeaseTimeSeconds := 120;
    scope.DeclineTimeSeconds := 300;
    txt1 := MacToText(@DHCP_SETUP_MAC);
    txt2 := MacToText(@MAC2);
    scope.Main.Static := CsvToRawUtf8DynArray(txt1 + '=' + IP1 + ',' + txt2 + '=' + IP2);
    server.Setup(settings);
    s := @server.Scope[0];
    pool := @s^.Main;
    FillCharFast(d, SizeOf(d), 0);
    d.BootTix32 := GetUptimeSec;
    // nothing to remove: no persistence notification
    sequence := server.ModifSequence;
    Check(not server.RemoveLease(IP1), 'no lease');
    Check(not server.RemoveLease('192.168.2.10'), 'other subnet');
    Check(not server.RemoveLease('not an ip'), 'invalid ip');
    CheckEqual(server.ModifSequence, sequence, 'not dirty');
    // swap the reserved addresses of two clients with active leases
    Request(DHCP_SETUP_MAC, IP1);
    Request(MAC2, IP2);
    Check(server.RemoveStatic(IP1));
    Check(server.RemoveStatic(IP2));
    Check(not server.AddStatic(txt2 + '=' + IP1), 'hold blocks the swap');
    Check(PosEx('# hold ', server.SaveToText) <> 0, 'hold persisted');
    sequence := server.ModifSequence;
    Check(server.RemoveLease(IP1), 'remove hold 1');
    Check(server.ModifSequence <> sequence, 'dirty');
    sequence := server.ModifSequence;
    Check(s^.RemoveLease(ToIP4(IP2)), 'remove hold 2');
    Check(server.ModifSequence <> sequence, 'scope level dirty');
    Check(pool^.FindIp4(ToIP4(IP1)) = nil);
    Check(pool^.FindIp4(ToIP4(IP2)) = nil);
    CheckEqual(PosEx('# hold ', server.SaveToText), 0, 'hold not persisted');
    Check(server.AddStatic(txt2 + '=' + IP1), 'swap 1');
    Check(server.AddStatic(txt1 + '=' + IP2), 'swap 2');
    Request(DHCP_SETUP_MAC, IP2);
    Request(MAC2, IP1);
    // the reservation is kept, but its MAC binding is no longer held
    Check(server.RemoveLease(IP2), 'active static lease');
    Check(pool^.IsStaticIP(ToIP4(IP2)), 'reservation kept');
    Check(not server.RemoveLease(IP2), 'static lease already removed');
    Check(server.RemoveStatic(IP2));
    Check(pool^.FindIp4(ToIP4(IP2)) = nil, 'no hold after RemoveLease');
    // pending OFFER of a dynamic address
    d.ClientFlush(d.ClientNew(dmtDiscover, MAC3));
    Check(server.ComputeResponse(d) > 0);
    Check(d.SendType = dmtOffer);
    p := pool^.FindIp4(d.Send.yiaddr);
    if CheckFailed(p <> nil, 'OFFER') then
      exit;
    Check(p^.State = lsReserved);
    Check(server.RemoveLease(IP4ToText(@d.Send.yiaddr)), 'remove OFFER');
    Check(pool^.FindIp4(d.Send.yiaddr) = nil);
    // acknowledged dynamic lease, without then with a DDNS registration
    Request(MAC3, IP3);
    p := pool^.FindIp4(ToIP4(IP3));
    if CheckFailed(p <> nil, 'dynamic ACK') then
      exit;
    Check(p^.State = lsAck);
    Check(server.RemoveLease(IP3), 'remove ACK');
    Check(pool^.FindIp4(ToIP4(IP3)) = nil);
    CheckEqual(server.Commands, '', 'no DDNS command');
    Request(MAC3, IP3, 'host');
    p := pool^.FindIp4(ToIP4(IP3));
    if CheckFailed(p <> nil, 'DDNS ACK') then
      exit;
    Check(p^.State = lsAckDdns);
    server.Commands := ''; // only check the RemoveLease() notification
    Check(server.RemoveLease(IP3), 'remove DDNS ACK');
    CheckEqual(server.Commands, StringToUtf8(scope.DynDnsScript) +
      ' IPV4 delete 192.168.1.12 02:00:00:00:00:03'#10, 'DDNS delete');
    Check(pool^.FindIp4(ToIP4(IP3)) = nil);
    // DECLINE quarantine
    Request(MAC3, IP4);
    f := d.ClientNew(dmtDecline, MAC3);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP4));
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.1.1'));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0);
    p := pool^.FindIp4(ToIP4(IP4));
    if CheckFailed(p <> nil, 'DECLINE hold') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(server.RemoveLease(IP4), 'remove DECLINE hold');
    Check(pool^.FindIp4(ToIP4(IP4)) = nil);
    Request(MAC3, IP4);
    // lease of a secondary pool
    Request(SUBMAC, SUBIP);
    Check(s^.FindPool(ToIP4(SUBIP)) <> pool);
    Check(s^.FindPool(ToIP4(SUBIP))^.FindIp4(ToIP4(SUBIP)) <> nil, 'sub ACK');
    CheckEqual(server.Count, 2, 'main + sub');
    Check(server.RemoveLease(SUBIP), 'remove sub ACK');
    Check(s^.FindPool(ToIP4(SUBIP))^.FindIp4(ToIP4(SUBIP)) = nil);
    Check(pool^.FindIp4(ToIP4(IP4)) <> nil, 'main lease kept');
    CheckEqual(server.Count, 1, 'main only');
    // the free entries have IP 0, so it is rejected even if the subnet matches
    s^.Subnet.ip := 0;
    s^.Subnet.mask := 0;
    Check(not s^.RemoveLease(0), 'free entries');
    CheckEqual(server.Count, 1, 'free entries not reused twice');
  finally
    server.Free;
    settings.Free;
  end;
end;

procedure TNetworkProtocols.DoDHCPPersistentHolds;
const
  IP1 = '192.168.1.10';
  IP2 = '192.168.1.11';
  MAC2: TNetMac = ($02, 0, 0, 0, 0, 2);
var
  server: TDhcpProcess;
  settings: TDhcpServerSettings;
  scope: TDhcpScopeSettings;
  pool: PDhcpPool;
  p: PDhcpLease;
  d: TDhcpState;
  f: PAnsiChar;
  now, expiry: cardinal;
  saved, mac: RawUtf8;
  total: integer;
begin
  server := TDhcpProcess.Create;
  settings := TDhcpServerSettings.Create;
  try
    scope := settings.AddScope(TDhcpScopeSettings.Create);
    scope.Main.Min := IP1;
    scope.Main.Max := IP2;
    scope.LeaseTimeSeconds := 120;
    scope.DeclineTimeSeconds := 300;
    mac := MacToText(@DHCP_SETUP_MAC);
    scope.Main.Static := CsvToRawUtf8DynArray(mac + '=' + IP1);
    server.Setup(settings);
    pool := @server.Scope[0].Main;
    FillCharFast(d, SizeOf(d), 0);
    now := GetUptimeSec;
    d.BootTix32 := now;
    d.ClientFlush(d.ClientNew(dmtDiscover, DHCP_SETUP_MAC));
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(d.Send.yiaddr, ToIP4(IP1));
    // DECLINE must match the configured/previously offered address
    f := d.ClientNew(dmtDecline, DHCP_SETUP_MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP2));
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.1.1'));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0);
    Check(pool^.FindIp4(ToIP4(IP2)) = nil);
    f := d.ClientNew(dmtDecline, DHCP_SETUP_MAC);
    DhcpAddOption32(f, doRequestedAddress, ToIP4(IP1));
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.1.1'));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0);
    p := pool^.FindIp4(ToIP4(IP1));
    if CheckFailed(p <> nil, 'static DECLINE hold') then
      exit;
    Check(p^.State = lsUnavailable);
    Check(IsZero(p^.Mac));
    expiry := p^.Expired;
    CheckEqual(expiry, now + 300);
    d.BootTix32 := now + 1;
    CheckEqual(server.ComputeResponse(d), 0, 'duplicate static DECLINE');
    CheckEqual(p^.Expired, expiry, 'duplicate DECLINE did not extend hold');
    d.ClientFlush(d.ClientNew(dmtDiscover, DHCP_SETUP_MAC));
    CheckEqual(server.ComputeResponse(d), 0, 'static OFFER blocked');
    d.ClientFlush(d.ClientNew(dmtRequest, DHCP_SETUP_MAC));
    CheckEqual(server.ComputeResponse(d), 0, 'static ACK blocked');
    saved := server.SaveToText;
    Check(PosEx('# hold ', saved) <> 0);
    Check(server.LoadFromText(saved), 'live reload of same hold');
    CheckEqual(server.Count, 1, 'hold not duplicated');
    server.Setup(settings); // unchanged reservation with an outstanding DECLINE
    CheckEqual(server.ComputeResponse(d), 0, 'static hold survives Setup');
    FreeAndNil(server);
    server := TDhcpProcess.Create;
    server.Setup(settings);
    Check(server.LoadFromText(saved), 'restart restores static hold');
    pool := @server.Scope[0].Main;
    CheckEqual(server.ComputeResponse(d), 0, 'static hold survives restart');
    p := pool^.FindIp4(ToIP4(IP1));
    if CheckFailed(p <> nil, 'restored hold') then
      exit;
    total := 0;
    d.BootTix32 := p^.Expired + 1;
    pool^.Scope^.CheckOutdated(d.BootTix32, total);
    Check(server.ComputeResponse(d) > 0, 'static reservation after expiry');
    Check(d.SendType = dmtAck);
    // infinite anonymous holds outside the range survive restart and expansion
    scope.Main.Static := nil;
    scope.Main.Min := '192.168.1.12';
    scope.Main.Max := '192.168.1.13';
    server.Setup(settings);
    saved := '# hold 0 ' + IP2 + #10;
    Check(server.LoadFromText(saved));
    saved := server.SaveToText;
    Check(PosEx('# hold 0 ' + IP2, saved) <> 0);
    FreeAndNil(server);
    server := TDhcpProcess.Create;
    server.Setup(settings);
    Check(server.LoadFromText(saved));
    pool := @server.Scope[0].Main;
    p := pool^.FindIp4(ToIP4(IP2));
    if CheckFailed(p <> nil, 'infinite hold restored') then
      exit;
    CheckEqual(p^.Expired, high(cardinal));
    scope.Main.Min := IP1;
    scope.Main.Max := IP2;
    server.Setup(settings);
    pool := @server.Scope[0].Main;
    Check(not server.AddStatic(MacToText(@MAC2) + '=' + IP2));
    Check(not server.LoadFromText(saved + '0 ' + MacToText(@MAC2) + ' ' + IP2 + #10),
      'lease cannot shadow hold');
    // deletion of a rule's reservation must remove its IP exclusion too
    server.ClearLeases;
    pool^.AddRule(['{all:{"user-class":"hold"},ip:"', IP2,
      '",always:{"domain-name":"test"}}']);
    Check(pool^.IsStaticIP(ToIP4(IP2)));
    Check(pool^.DeleteRule(0));
    Check(not pool^.IsStaticIP(ToIP4(IP2)));
    // compaction can leave a stale infinite expiry behind Count
    p := pool^.NewLease(d.Mac64);
    p^.IP4 := ToIP4(IP2);
    p^.Expired := high(cardinal);
    p^.State := lsOutdated;
    p := pool^.NewLease(d.Mac64);
    p^.IP4 := ToIP4(IP1);
    p^.Expired := high(cardinal);
    p^.State := lsAck;
    // use an explicitly free first slot to force compaction
    pool^.ReuseLease(@pool^.Entry[0]);
    server.SaveToText;
    p := pool^.NewLease(d.Mac64);
    CheckEqual(p^.IP4, 0, 'new slot clears stale address');
    CheckEqual(p^.Expired, 0, 'new slot clears stale expiry');
  finally
    server.Free;
    settings.Free;
  end;
end;

const
  FND_RESP = [doSubnetMask, doLeaseTime, doMessageType,
    doServerIdentifier, doRenewalTime, doRebindingTime];
  UUID_97: packed record
    kind: byte; // $00 + SMBIOS_UUID for option 97
    uuid: TGuid;
  end = (kind: 0; uuid: '{5D52D772-0CCA-461D-A22D-90D892F7EBA2}');

procedure TNetworkProtocols.DHCP;
var
  refdisc, refoffer, refreq, refack, bin: RawByteString;
  mac, ip, uuid, txt, json: RawUtf8;
  fn: TFileName;
  lens: TDhcpParsed;
  fnd: TDhcpOptions;
  opt, opt2: TDhcpOption;
  dor, dor2: TDhcpOptionRai;
  dmt, dmt2: TDhcpMessageType;
  ip4, sip4: TNetIP4;
  xid: cardinal;
  d: TDhcpState;
  i, n, l, ndx: PtrInt;
  server, restored: TDhcpProcess;
  pool: PDhcpPool;
  settings: TDhcpServerSettings;
  macs: TNetMacs;
  ips: TNetIP4s;
  timer: TPrecisionTimer;
  f: PAnsiChar;
  hostname, option: TShort15;
  rnd: PLecuyer;
  nfo: TMacIP;
  m1, m2: TDhcpMetrics;
  rv: TRuleValue;

  procedure DoRequest(ndx: PtrInt);
  var
    f: PAnsiChar;
  begin
    f := d.ClientNew(dmtRequest, macs[ndx]);
    DhcpAddOption32(f, doServerIdentifier, sip4);
    d.ClientFlush(f);
    Check(IsEqual(macs[ndx], PNetMac(@d.Recv.chaddr)^));
    CheckNotEqual(xid, d.Recv.xid);
    xid := d.Recv.xid;
    Check(server.ComputeResponse(d) > 0, 'ack#');
    Check(d.SendType = dmtAck, 'ack');
    CheckEqual(d.Send.xid, xid);
    Check(IsEqual(macs[ndx], PNetMac(@d.Send.chaddr)^));
    Check(server.GetScope(d.Send.yiaddr) <> nil);
    CheckEqual(ips[ndx], d.Send.yiaddr);
  end;

  procedure CheckSaveToTextMatch(const saved: RawUtf8);
  var
    s: TDhcpProcess;
    new: RawUtf8;
  begin
    s := TDhcpProcess.Create;
    try
      s.Setup(settings); // fill s.Scope[] with good subnet
      Check(s.LoadFromText(saved), 'loadfromtext1');
      new := s.SaveToText;
      if new <> saved then // allow one (unlikely) GetTickSec slip
      begin
        // no s.Clear: would also remove s.Scope[]
        Check(s.LoadFromText(saved), 'loadfromtext2');
        new := s.SaveToText;
      end;
      CheckEqual(new, saved, 'LoadFromText');
    finally
      s.Free;
    end;
  end;

  procedure CheckTlv(const json, bin: RawUtf8);
  var
    tlv: RawByteString;
  begin
    tlv := TlvFromJson(json);
    CheckEqual(EscapeHex(tlv, ESC_ASCII, '$'), bin);
    CheckUtf8(IsValidTlv(pointer(tlv), length(tlv)), json);
  end;

  procedure CheckRfc3925(const hex, json: RawUtf8);
  var
    bin, tlv: RawByteString;
  begin
    bin := mormot.core.text.HexToBin(hex);
    Check(IsValidRfc3925(pointer(bin), length(bin)));
    Prepend(bin, [AnsiChar($7c), AnsiChar(length(bin))]); // make as option
    CheckEqual(TlvOptionToJson(pointer(bin), true), json);
    tlv := TlvFromJson(Join(['{124:', json, '}']));
    CheckUtf8(IsValidTlv(pointer(tlv), length(tlv)), json);
  end;

  procedure CheckCidrRoute(const cidr, hex: RawUtf8);
  var
    bin: RawByteString;
  begin
    Check(CidrRoutes(pointer(cidr), bin));
    CheckEqualHex(bin, hex, 'cidr');
  end;

  procedure CheckDns(dns: ShortString);
  var
    bin, txt: ShortString;
    v: PByteArray;
    l: PtrInt;
    p: PUtf8Char;
  begin
    dns[ord(dns[0]) + 1] := #0; // make local copy ASCIIZ
    bin[0] := #0;
    p := DnsLabelAppendBin(@dns[1], bin);
    if CheckFailed(p <> nil) then
      exit;
    Check(p^ = #0);
    Check(bin[0] > dns[0], 'bin>dns');
    txt[0] := #0;
    v := @bin[1];
    l := ord(bin[0]);
    Check(DnsLabelAppendText(v, l, txt));
    CheckEqual(l, 0);
    CheckEqualShort(txt, dns);
    Check(not DnsLabelAppendText(v, l, txt));
    txt[0] := #0;
    CheckEqualShort(txt, '');
    Check(DnsLabelToText(@bin[1], ord(bin[0]), txt));
    CheckEqualShort(txt, dns);
  end;

begin
  DoDHCPSetupStaticMac;
  DoDHCPSetupStaticUuid;
  DoDHCPParserAndBounds;
  DoDHCPSubPools;
  DoDHCPStaticLeaseConsistency;
  DoDHCPLeaseImport;
  DoDHCPStaticRemoval;
  DoDHCPSharedLeaseLifecycle;
  DoDHCPPersistentHolds;
  DoDHCPDnsScript;
  DoDHCPRemoveLease;
  Run(DoDhcpServerShutdown, self, 'DHCPShutdown', true, false);
  rnd := ThreadRandom; // use the TLecuyer of this thread
  // validate some DHCP protocol definitions
  CheckEqual(ord(dmtTls), 18, 'dmt');
  CheckEqual(SizeOf(TDhcpPacket), 1468, 'TDhcpPacket');
  CheckEqual(PtrUInt(@PDhcpPacket(nil)^.options), DHCP_PACKET_HEADER, 'optionA');
  CheckEqual(SizeOf(d.Recv) - SizeOf(d.Recv.options), DHCP_PACKET_HEADER, 'optionB');
  CheckEqual(PtrUInt(@PRuleValue(nil)^.value), SizeOf(Int64), 'TRuleValue');
  CheckEqual(SizeOf(TRuleValue), 8 + SizeOf(pointer));
  CheckEqual(SizeOf(TDhcpLease), 16, 'TDhcpLease');
  CheckEqual(DHCP_OPTION[doSubnetMask], 'subnet-mask');
  CheckEqual(DHCP_OPTION[doRouters], 'routers');
  CheckEqual(DHCP_OPTION[doTftpServerName], 'tftp-server-name');
  CheckEqual(DHCP_OPTION[doRelayAgentInformation], 'relay-agent-information');
  for dmt := low(dmt) to high(dmt) do
  begin
    dmt2 := pred(dmt);
    Check(FromText(DHCP_TXT[dmt], dmt2));
    Check(dmt = dmt2);
    txt := LowerCase(DHCP_TXT[dmt]);
    dmt2 := pred(dmt);
    Check(FromText(txt, dmt2));
    Check(dmt = dmt2);
    txt := TrimLeftLowerCaseShort(ToText(dmt));
    dmt2 := pred(dmt);
    Check(FromText(txt, dmt2));
    Check(dmt = dmt2);
    LowerCaseSelf(txt);
    dmt2 := pred(dmt);
    Check(FromText(txt, dmt2));
    Check(dmt = dmt2);
  end;
  Check(not FromText('none', dmt2));
  for opt := low(opt) to high(opt) do
  begin
    opt2 := pred(opt);
    Check(FromText(DHCP_OPTION[opt], opt2));
    Check(opt = opt2);
    txt := UpperCase(DHCP_OPTION[opt]);
    opt2 := pred(opt);
    Check(FromText(txt, opt2));
    Check(opt = opt2);
    txt := TrimLeftLowerCaseShort(ToText(opt));
    opt2 := pred(opt);
    Check(FromText(txt, opt2));
    Check(opt = opt2);
    UpperCaseSelf(txt);
    opt2 := pred(opt);
    Check(FromText(txt, opt2));
    Check(opt = opt2);
    if opt in [low(DHCP_OPTION_ALTERNATE)..high(DHCP_OPTION_ALTERNATE)] then
    begin
      opt2 := pred(opt);
      Check(FromText(DHCP_OPTION_ALTERNATE[opt], opt2));
      Check(opt = opt2);
      txt := UpperCase(DHCP_OPTION_ALTERNATE[opt]);
      opt2 := pred(opt);
      Check(FromText(txt, opt2));
      Check(opt = opt2);
    end;
  end;
  Check(not FromText('none', opt2));
  for dor := low(dor) to high(dor) do
  begin
    dor2 := pred(dor);
    Check(FromText(RAI_OPTION[dor], dor2));
    Check(dor = dor2);
  end;
  // validate TRuleValue binary layout against TDhcpState.MatchOne expectations
  PInt64(@rv)^ := -1;
  CheckEqual(rv.num, 255);
  Check(not IsZero(rv.mac));;
  rv.value := 'rv.value';
  CheckEqual(PInt64(@rv)^, -1, 'rv');
  CheckEqual(rv.value, 'rv.value');
  PInt64(@rv)^ := 0;
  CheckEqual(rv.num, 0);
  CheckEqual(ord(rv.kind), 0, 'rv.kind');
  CheckEqual(PInt64(@rv)^, 0, 'rv');
  Check(IsZero(rv.mac));
  Check(TextToMac('ff:ff:ff:ff:ff:ff', @rv.mac));
  Check(not IsZero(rv.mac));
  CheckEqual(PInt64(@rv)^, -65536, 'rv');
  CheckEqual(PInt64(@rv)^ shr 16, $FFFFFFFFFFFF, 'rv');
  rv.num := 255;
  PByte(@rv.kind)^ := 255;
  CheckEqual(PInt64(@rv)^, -1, 'rv2');
  CheckEqual(rv.value, 'rv.value');
  // validate CIDR routes encoding following RFC 3442
  CheckCidrRoute('', '');
  CheckCidrRoute('192.168.1.0/24,10.0.0.5',     '18C0A8010A000005');
  Check(not CidrRoutes('192.168.1.300/24,10.0.0.5', bin));
  Check(not CidrRoutes('192.168.1.0/24,10.0.0.', bin));
  Check(not CidrRoutes('10.0.0.0/8,', bin), 'empty router');
  Check(not CidrRoutes('192.168.1.0/24,0.0.0.0', bin));
  CheckCidrRoute('10.0.0.0/8,192.168.1.1',      '080AC0A80101');
  CheckCidrRoute('192.168.1.0/24,10.0.0.5;10.0.0.0/8,192.168.1.1',
                 '18C0A8010A000005080AC0A80101');
  CheckCidrRoute('10.0.0.1,192.168.0.1',        '200A000001C0A80001');
  CheckCidrRoute('10.0.0.1/32,192.168.0.1',     '200A000001C0A80001');
  CheckCidrRoute('10.0.0.1/33,192.168.0.1',     '200A000001C0A80001');
  CheckCidrRoute('0.0.0.0/0,10.0.0.1',          '000A000001');
  CheckCidrRoute('0.0.0.0/0,8.8.8.8',           '0008080808');
  CheckCidrRoute('8.8.8.8/32,1.1.1.1',          '200808080801010101');
  CheckCidrRoute('172.16.0.0/16,192.168.1.1',   '10AC10C0A80101');
  CheckCidrRoute('192.168.1.0/24,10.0.0.5,10.0.0.1,192.168.1.1,',
                 '18C0A8010A000005200A000001C0A80101');
  // validate Type-Length-Value (TLV) encoding e.g. for DHCP option 43/82
  CheckEqual(TlvFromJson(''), '');
  CheckTlv('{6:"bcd"}',                    '$06$03bcd');
  CheckTlv('{6:"uint8:7"}',                '$06$01$07');
  CheckTlv('{6:"uint16:7"}',               '$06$02$00$07');
  CheckTlv('{6:7}',                        '$06$04$00$00$00$07');
  CheckTlv('{6:"hex:010203"}',             '$06$03$01$02$03');
  CheckTlv('{6:false}',                    '$06$01$00');
  CheckTlv('{6:true}',                     '$06$01$01');
  CheckTlv('{6:"ip:4.3.2.1"}',             '$06$04$04$03$02$01');
  CheckTlv('{6:"ip:8.7.6.5,4.3.2.1"}',     '$06$08$08$07$06$05$04$03$02$01');
  CheckTlv('{6:["ip:8.7.6.5","4.3.2.1"]}', '$06$08$08$07$06$05$04$03$02$01');
  CheckTlv('{6:"mac:06:05:04:03:02:01"}',  '$06$06$06$05$04$03$02$01');
  CheckTlv('{6:"mac:06:05:04:03:02:01,16:15:14:13:12:11"}',
           '$06$0C$06$05$04$03$02$01$16$15$14$13$12$11');
  CheckTlv('{6:"esc:ab$00c",7:"uuid:{8C36C986-F291-4DA0-B2D0-3A6F4468D6C3}"}',
           '$06$04ab$00c$07$10$86$C96$8C$91$F2$A0M$B2$D0:oDh$D6$C3');
  CheckTlv('{"6":"IP:10.0.0.5,1.2.3.4","9": "BASE64:Zm9vYmFy"}',
           '$06$08$0A$00$00$05$01$02$03$04$09$06foobar');
  CheckTlv('{6:true,7:{0:"a",1:"b"},8:"c"}',
           '$06$01$01$07$06$00$01a$01$01b$08$01c');
  CheckTlv('{6:"cidr:192.168.1.0/24,10.0.0.5"}',
           '$06$08$18$C0$A8$01$0A$00$00$05');
  CheckTlv('{6:["cidr:192.168.1.0/24", "10.0.0.5"]}',
           '$06$08$18$C0$A8$01$0A$00$00$05');
  // validate RFC 3925 options decoding
  CheckRfc3925(
    '000000090849502070686F6E6500000DE910726F757465722D6D6F64656C2D616263',
    '{9:"IP phone",3561:"router-model-abc"}');
  CheckRfc3925(
    '0000621F0601040A001405',
    '{25119:{1:"0a:00:14:05"}}');
  CheckRfc3925(
    '000000090E050666772E62696E0604C0A8010A',
    '{9:{5:"fw.bin",6:"c0:a8:01:0a"}}');
  CheckRfc3925(
    '000004034869643A697070686F6E652E6D6974656C2E636F6D3B73775F746674703D' +
    '3139322E3136382E31302E353B63616C6C5F7372763D3139322E3136382E31302E35' +
    '3B766C616E3D31303B',
    '{1027:"id:ipphone.mitel.com;sw_tftp=192.168.10.5;call_srv=192.168.10.5;vlan=10;"}');
  CheckRfc3925(
    '00007ED9134578616D706C65436F72702D44657669636558',
    '{32473:"ExampleCorp-DeviceX"}');
  CheckRfc3925(
    '000000090849502070686F6E6500000DE910726F757465722D6D6F64656C2D616263',
    '{9:"IP phone",3561:"router-model-abc"}');
  CheckRfc3925(
    '0000000900',         // enterprise 9, data-len=0
    '{9:""}');
  CheckRfc3925(
    '00000009020400',     // enterprise 9, data-len=3, sub=4 len=0
    '{9:{4:""}}');
  CheckRfc3925(
    '000000090401000000', // enterprise 9, data-len=4, sub=1 len=0, sub=0 len=0
    '{9:{1:"",0:""}}' );
  // validate DNS label encoding/decoding from text
  CheckDns('toto');
  CheckDns('toto.com');
  CheckDns('example.toto.com');
  // validate client DISCOVER disc from WireShark
  refdisc := Base64ToBin(
    'AQEGAAAAPR0AAAAAAAAAAAAAAAAAAAAAAAAAAAALggH8QgAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAABjglNjNQEBPQcBAAuCAfxCMgQAAAAANwQBAwYq/wAAAAAAAAA=');
  Check(refdisc <> '', 'refdisc');
  CheckEqual(PDhcpPacket(refdisc)^.xid, $1d3d0000);
  mac := '00:0b:82:01:fc:42';
  CheckEqual(MacToText(@PDhcpPacket(refdisc)^.chaddr), mac);
  fnd := [doPad, doEnd];
  Check(DhcpParse(pointer(refdisc), length(refdisc), lens, @fnd) = dmtDiscover);
  Check(fnd = [doMessageType, doClientIdentifier, doRequestedAddress,
    doParameterRequestList]);
  CheckEqual(lens[doPad], 0);
  CheckEqual(lens[doMessageType], 1);
  CheckNotEqual(lens[doClientIdentifier], 0);
  CheckEqual(MacToText(DhcpMac(pointer(refdisc), lens[doClientIdentifier])), mac);
  CheckNotEqual(lens[doRequestedAddress], 0);
  CheckEqual(DhcpIP4(pointer(refdisc), lens[doRequestedAddress]), 0);
  Check(DhcpRequestList(pointer(refdisc), lens) =
    [doSubnetMask, doRouters, doDomainNameServers, doNtpServers]);
  CheckHash(refdisc, $79ADDD50, 'no modif');
  CheckEqual(DhcpParseToJson(PDhcpPacket(refdisc), length(refdisc)),
    '{"op":"request","chaddr":"00:0b:82:01:fc:42","message-type":"DISCOVER",' +
     '"client-identifier":"00:0b:82:01:fc:42","requested-address":' +
     '"0.0.0.0","parameter-request-list":[1,3,6,42]}');
  // validate server OFFER frame from WireShark
  refoffer := Base64ToBin(
    'AgEGAAAAPR0AAAAAAAAAAMCoAArAqAABAAAAAAALggH8QgAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABjglNjNQECAQT///8AOgQAAAcIOwQAAAxOMw' +
    'QAAA4QNgTAqAAB/wAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA');
  Check(refoffer <> '', 'refoffer');
  CheckEqual(PDhcpPacket(refoffer)^.xid, $1d3d0000);
  CheckEqual(MacToText(@PDhcpPacket(refoffer)^.chaddr), mac);
  Check(DhcpParse(pointer(refoffer), length(refoffer), lens, @fnd) = dmtOffer);
  Check(fnd = FND_RESP);
  CheckEqual(DhcpIP4(pointer(refoffer), lens[doSubnetMask]), IP4Netmask(24));
  CheckEqual(DhcpInt(pointer(refoffer), lens[doRenewalTime]), 1800);
  CheckEqual(DhcpInt(pointer(refoffer), lens[doRebindingTime]), 3150);
  CheckEqual(DhcpInt(pointer(refoffer), lens[doLeaseTime]), 3600);
  ip4 := DhcpIP4(pointer(refoffer), lens[doServerIdentifier]);
  CheckEqual(IP4ToText(@ip4), '192.168.0.1');
  CheckEqual(DhcpParseToJson(PDhcpPacket(refoffer), length(refoffer)),
    '{"op":"reply","yiaddr":"192.168.0.10","siaddr":"192.168.0.1",' +
     '"chaddr":"00:0b:82:01:fc:42",' +
     '"message-type":"OFFER","subnet-mask":"255.255.255.0",' +
     '"renewal-time":1800,"rebinding-time":3150,' +
     '"lease-time":3600,"server-identifier":"192.168.0.1"}');
  // validate client REQUEST frame from WireShark
  refreq := Base64ToBin(
    'AQEGAAAAPR4AAAAAAAAAAAAAAAAAAAAAAAAAAAALggH8QgAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAABjglNjNQEDPQcBAAuCAfxCMgTAqAAKNgTAqAABNwQ' +
    'BAwYq/wA=');
  Check(refreq <> '', 'refreq');
  CheckEqual(PDhcpPacket(refreq)^.xid, $1e3d0000);
  CheckEqual(MacToText(@PDhcpPacket(refreq)^.chaddr), mac);
  fnd := [];
  Check(DhcpParse(pointer(refreq), length(refreq), lens, @fnd) = dmtRequest);
  Check(fnd = [doRequestedAddress, doMessageType, doServerIdentifier,
    doParameterRequestList, doClientIdentifier]);
  CheckEqual(lens[doMessageType], 1);
  CheckNotEqual(lens[doClientIdentifier], 0);
  CheckEqual(MacToText(DhcpMac(pointer(refreq), lens[doClientIdentifier])), mac);
  ip4 := DhcpIP4(pointer(refreq), lens[doServerIdentifier]);
  CheckEqual(IP4ToText(@ip4), '192.168.0.1');
  ip4 := DhcpIP4(pointer(refreq), lens[doRequestedAddress]);
  CheckEqual(IP4ToText(@ip4), '192.168.0.10');
  Check(DhcpRequestList(pointer(refreq), lens) =
    [doSubnetMask, doRouters, doDomainNameServers, doNtpServers]);
  CheckEqual(DhcpParseToJson(PDhcpPacket(refreq), length(refreq)),
    '{"op":"request","chaddr":"00:0b:82:01:fc:42","message-type":' +
    '"REQUEST","client-identifier":"00:0b:82:01:fc:42",' +
    '"requested-address":"192.168.0.10","server-identifier":' +
    '"192.168.0.1","parameter-request-list":[1,3,6,42]}');
  // validate server ACK frame from WireShark
  refack := Base64ToBin(
    'AgEGAAAAPR4AAAAAAAAAAMCoAAoAAAAAAAAAAAALggH8QgAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA' +
    'AAAAAAAAAAAAAAAAAAAAAAAAAABjglNjNQEFOgQAAAcIOwQAAAxOMwQAAA4QNgTAqAABAQT/' +
    '//8A/wAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA');
  Check(refack <> '', 'refack');
  CheckEqual(PDhcpPacket(refack)^.xid, $1e3d0000);
  CheckEqual(MacToText(@PDhcpPacket(refack)^.chaddr), mac);
  Check(DhcpParse(pointer(refack), length(refack), lens, @fnd) = dmtAck);
  Check(fnd = FND_RESP);
  CheckEqual(DhcpIP4(pointer(refack), lens[doSubnetMask]), IP4Netmask(24));
  CheckEqual(DhcpInt(pointer(refack), lens[doRenewalTime]),   1800);
  CheckEqual(DhcpInt(pointer(refack), lens[doRebindingTime]), 3150);
  CheckEqual(DhcpInt(pointer(refack), lens[doLeaseTime]),     3600);
  ip4 := DhcpIP4(pointer(refack), lens[doServerIdentifier]);
  CheckEqual(IP4ToText(@ip4), '192.168.0.1');
  CheckEqual(DhcpParseToJson(PDhcpPacket(refack), length(refack), true),
    '{op:"reply",yiaddr:"192.168.0.10",chaddr:"00:0b:82:01:fc:42",message-type:"ACK",' +
    'renewal-time:1800,rebinding-time:3150,lease-time:3600,' +
    'server-identifier:"192.168.0.1",subnet-mask:"255.255.255.0"}');
  // validate TDhcpProcess logic (without any actual UDP transmission)
  settings := TDhcpServerSettings.Create;
  server := TDhcpProcess.Create;
  try
    // custom settings for our tests
    settings.AddScope(TDhcpScopeSettings.Create); // with default/fixed subnet
    CheckEqual(settings.Scope[0].SubnetMask, '192.168.1.1/24');
    settings.Scope[0].SubnetMask := '192.168.0.1/14'; // allow 262,144 IPs
    //ConsoleObject(settings);
    //ConsoleWrite(ObjectToIni(settings, 'Dhcp'));
    // setup the DHCP server logic
    server.Log := TSynLog;
    Check(server.FileName = '');
    check(DirectoryExists(TempDir), 'tempdir3');
    fn := TempDir + 'dnsmasq.leases';
    if FileExists(fn) then
      Check(DeleteFile(fn), 'deletefile');
    server.FileName := fn;
    Check(not FileExists(fn), fn);
    Check(server.FileName = fn);
    server.Setup(settings);
    // validate metrics persistence
    server.MetricsFolder := WorkDir;
    json := server.SaveMetricsToJson;
    CheckUtf8(IsValidJson(json, {strict=}true), json);
    server.ComputeMetrics(m1);
    CheckEqual(MetricsToJson(m1), json);
    // precompute some random MAC addresses and setup a few statics
    n := 2000;
    SetLength(macs, n);
    for i := 0 to n - 1 do
      Check(IsZero(macs[i]));
    rnd.Fill(pointer(macs), SizeOf(macs[0]) * n);
    Check(server.AddStatic('192.168.0.100'));
    Check(server.AddStatic(Join([MacToText(@macs[10]), '=192.168.0.110'])));
    Join([MacToText(@macs[1]), '=192.168.0.110'], txt);
    Check(not server.AddStatic(txt));
    Check(server.RemoveStatic('192.168.0.110'));
    Check(server.AddStatic(txt));
    Check(not server.AddStatic('2.167.1.100'));
    Check(not server.RemoveStatic('192.168.0.111'));
    Check(server.AddStatic('414243444546474849=192.168.0.111'));
    Check(not server.AddStatic('414243444546474849=192.168.0.111'));
    Check(not server.AddStatic('514243444546474849=192.168.0.111'));
    Check(not server.AddStatic('414243444546474849=192.168.0.112'));
    Check(server.AddStatic('616263666566676869=192.168.0.112'));
    Check(server.RemoveStatic('192.168.0.112'));
    Check(not server.RemoveStatic('192.168.0.112'));
    Check(server.RemoveStatic('192.168.0.111'));
    Check(not server.RemoveStatic('192.168.0.111'));
    Check(server.FileName = fn);
    Check(server.GetScope('192.168.0.1') <> nil);
    Check(server.GetScope('192.168.1.1') <> nil);
    Check(server.GetScope('8.8.8.8') = nil);
    CheckEqual(server.SaveToText, CRLF);
    // DISCOVER -> OFFER
    d.RecvLen := length(refdisc);
    d.RecvIp4 := 0; // use the default server.Scope[]
    d.BootTix32 := GetUptimeSec; // ComputeResponse() requires Tix32
    MoveFast(pointer(refdisc)^, d.Recv, d.RecvLen);
    i := server.ComputeResponse(d);
    CheckEqual(i, d.SendLen);
    Check(d.SendLen > 0, 'discover');
    CheckEqual(d.Send.xid, $1d3d0000);
    CheckEqual(MacToText(@d.Send.chaddr), mac);
    Check(DhcpParse(@d.Send, d.SendLen, lens, @fnd) = dmtOffer);
    Check(fnd = FND_RESP + [doClientIdentifier]);
    sip4 := DhcpIP4(@d.Send, lens[doServerIdentifier]);
    CheckEqual(IP4ToText(@sip4), '192.168.0.1');
    CheckEqual(d.Send.siaddr, sip4);
    CheckEqual(IP4ToText(@d.Send.yiaddr), '192.168.0.10');
    CheckEqual(DhcpIP4(@d.Send, lens[doSubnetMask]), IP4Netmask(14));
    CheckEqual(DhcpInt(@d.Send, lens[doRenewalTime]),   60);
    CheckEqual(DhcpInt(@d.Send, lens[doRebindingTime]), 105);
    CheckEqual(DhcpInt(@d.Send, lens[doLeaseTime]),     120);
    CheckEqual(server.SaveToText, CRLF, 'offer not saved');
    CheckEqual(DhcpParseToJson(@d.Send, d.SendLen, true),
      '{op:"reply",yiaddr:"192.168.0.10",siaddr:"192.168.0.1",chaddr:' +
      '"00:0b:82:01:fc:42",message-type:"OFFER",server-identifier:' +
      '"192.168.0.1",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105,client-identifier:' +
      '"00:0b:82:01:fc:42"}');
    // REQUEST -> ACK
    d.RecvLen := length(refreq);
    MoveFast(pointer(refreq)^, d.Recv, d.RecvLen);
    ip4 := 0;
    for i := 1 to 3 do // validate offer + renewal
    begin
      n := server.ComputeResponse(d);
      CheckEqual(n, d.SendLen);
      Check(d.SendLen > 0, 'request');
      CheckEqual(d.Send.xid, $1e3d0000);
      CheckEqual(MacToText(@d.Send.chaddr), mac);
      Check(DhcpParse(@d.Send, d.SendLen, lens, @fnd) = dmtAck);
      Check(fnd = FND_RESP + [doClientIdentifier]);
      sip4 := DhcpIP4(@d.Send, lens[doServerIdentifier]);
      CheckEqual(IP4ToText(@sip4), '192.168.0.1');
      CheckEqual(d.Send.siaddr, sip4);
      if ip4 = 0 then
        ip4 := d.Send.yiaddr
      else
        CheckEqual(d.Send.yiaddr, ip4, 'consecutive ips');
      CheckEqual(DhcpIP4(@d.Send, lens[doSubnetMask]), IP4Netmask(14));
      CheckEqual(DhcpInt(@d.Send, lens[doRenewalTime]),   60);
      CheckEqual(DhcpInt(@d.Send, lens[doRebindingTime]), 105);
      CheckEqual(DhcpInt(@d.Send, lens[doLeaseTime]),     120);
      CheckEqual(DhcpParseToJson(@d.Send, d.SendLen, true),
        '{op:"reply",yiaddr:"192.168.0.10",siaddr:"192.168.0.1",chaddr:' +
        '"00:0b:82:01:fc:42",message-type:"ACK",server-identifier:' +
        '"192.168.0.1",subnet-mask:"255.252.0.0",lease-time:120,' +
        'renewal-time:60,rebinding-time:105,client-identifier:' +
        '"00:0b:82:01:fc:42"}');
    end;
    d.Recv := d.Send;
    d.RecvLen := d.SendLen;
    Check(server.ComputeResponse(d) < 0, 'ack');
    Check(d.RecvHostName^[0] = #0, 'no hostname');
    CheckEqual(server.Count, 1);
    txt := server.SaveToText;
    CheckNotEqual(txt, CRLF, 'offer not saved');
    Check(PosEx(' 00:0b:82:01:fc:42 192.168.0.10', txt) <> 0, 'mac ip saved');
    Check(length(txt) < 1000, 'saved len');
    CheckSaveToTextMatch(txt);
    d.Recv.cookie := 0;
    Check(server.ComputeResponse(d) < 0, 'invalid frame');
    CheckEqual(DhcpParseToJson(@d.Recv, d.RecvLen, true), '');
    CheckEqual(d.RecvToJson, '');
    // make N concurrent requests
    n := length(macs);
    SetLength(ips, n);
    timer.Start;
    xid := 0;
    for i := 0 to n - 1 do
    begin
      hostname := 'HOST';
      AppendShortCardinal(i, hostname);
      f := d.ClientNew(dmtDiscover, macs[i]);
      DhcpAddOptionShort(f, doHostName, hostname);
      d.ClientFlush(f);
      Check(IsEqual(macs[i], PNetMac(@d.Recv.chaddr)^));
      CheckNotEqual(xid, d.Recv.xid);
      xid := d.Recv.xid;
      PInt64(@d.RecvLensRai)^ := -1;
      l := server.ComputeResponse(d);
      Check(l > 0, 'request#');
      CheckEqual(d.Send.xid, xid);
      Check(IsZero(THash128(d.RecvLensRai)), 'rai');
      Check(d.RecvHostName^ = hostname, 'hostname');
      Check(IsEqual(macs[i], PNetMac(@d.Recv.chaddr)^));
      Check(IsEqual(macs[i], PNetMac(@d.Send.chaddr)^));
      ips[i] := d.Send.yiaddr; // OFFERed IP
      Check(server.GetScope(ips[i]) <> nil);
      if i <> 0 then
        continue;
      mac := MacToText(@macs[0]);
      CheckEqual(d.RecvToJson(true),
        '{op:"request",chaddr:"' + mac + '",message-type:"DISCOVER",' +
        'parameter-request-list:[1,3,6,15,28],host-name:"HOST0"}');
      CheckEqual(DhcpParseToJson(@d.Send, d.SendLen, true),
        '{op:"reply",yiaddr:"192.168.0.11",siaddr:"192.168.0.1",chaddr:"' +
        mac + '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
        'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:60,' +
        'rebinding-time:105}');
    end;
    CheckEqual(length(server.SaveToText), length(txt), 'only offer');
    CheckEqual(server.Count, n, 'one is static');
    for i := n - 1 downto 0 do // in reverse order
      DoRequest(i);
    NotifyTestSpeed('DHCP handshakes', n, 0, @timer);
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:"REQUEST",' +
      'parameter-request-list:[1,3,6,15,28],' +
      'server-identifier:"192.168.0.1"}');
    CheckEqual(server.Count, n);
    txt := server.SaveToText;
    CheckSaveToTextMatch(txt);
    CheckNotEqual(txt, CRLF, 'offer not saved');
    Check(PosEx(' 00:0b:82:01:fc:42 192.168.0.10', txt) <> 0, 'saved 2');
    CheckEqual(PosEx(' 192.168.0.100', txt), 0, 'no static ip');
    Check(PosEx(' 192.168.0.101', txt) <> 0, 'saved 3');
    Check(PosEx(' 192.168.0.109', txt) <> 0, 'saved 4');
    CheckEqual(PosEx(' 192.168.0.110', txt), 0, 'static ip');
    Check(PosEx(' 192.168.0.111', txt) <> 0, 'saved 5');
    CheckEqual(PosEx(MacToText(@macs[1]), txt), 0, 'static mac1');
    for i := 2 to 100 do
      CheckNotEqual(PosEx(MacToText(@macs[i]), txt), 0, 'no static macs');
    Check(length(txt) > 2000, 'saved len2');
    // validate ParseMacIP() with our random macs[] and assigned ip[]
    for i := 0 to n - 1 do
    begin
      CheckNotEqual(ips[i], 0, 'ips');
      FillZero(nfo.mac);
      Check(IsZero(nfo.mac));
      ip := IP4ToText(@ips[i]);
      Check(ParseMacIP(nfo, ip));
      Check(IsZero(nfo.mac));
      CheckEqual(nfo.uuid, '');
      Check(not IsEqual(nfo.mac, macs[i]));
      CheckEqual(nfo.ip, ips[i]);
      if i and 1 = 0 then
        Make([MacToShort(@macs[i]), '=', ip], mac)
      else
        Make([MacToShort(@macs[i]), ' = ', ip], mac);
      Check(ParseMacIP(nfo, mac));
      Check(not IsZero(nfo.mac));
      CheckEqual(nfo.uuid, '');
      Check(IsEqual(nfo.mac, macs[i]));
      Check(not IsZero(nfo.mac));
      CheckEqual(nfo.ip, ips[i]);
      Make([BinToHexLower(@macs[i], 5), ' = ', ip], mac);
      Check(ParseMacIP(nfo, mac));
      Check(IsZero(nfo.mac));
      CheckEqual(length(nfo.uuid), 5);
      Check(CompareMem(pointer(nfo.uuid), @macs[i], 5));
    end;
    // twice with the requests to validate efficient renewal after INIT-REBOOT
    timer.Start;
    for i := 1 to n do
      DoRequest(rnd.Next(n)); // in Random order
    NotifyTestSpeed('DHCP renewals', n, 0, @timer);
    CheckEqual(length(server.SaveToText), length(txt), 'no new offer');
    DoRequest(77);
    Check(d.SendLen > DHCP_PACKET_HEADER);
    mac := MacToText(@macs[77]);
    ip := IP4ToText(@ips[77]);
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:' +
      '"REQUEST",parameter-request-list:[1,3,6,15,28],' +
      'server-identifier:"192.168.0.1"}');
    CheckEqual(DhcpParseToJson(@d.Send, d.SendLen, true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:60,' +
      'rebinding-time:105}');
    // validate OnIdle() metrics and file persistence background process
    Check(not IsZero(server.Scope[0].Metrics.Current));
    Check(not FileExists(fn), 'file before OnIdle');
    CheckEqual(server.OnIdle(2000), 0, 'onidle persist but no outdated');
    Check(IsZero(server.Scope[0].Metrics.Current));
    Check(not IsZero(server.Scope[0].Metrics.Total));
    Check(FileExists(fn), 'file after OnIdle');
    // benchmark OnIdle() performance
    timer.Start;
    for i := 1 to 2000 do // increasing tix32 to trigger CheckOutdated
      CheckEqual(server.OnIdle((i * 1000) mod 6000), 0, 'onidle');
    NotifyTestSpeed('DHCP OnIdle', 2000, 0, @timer);
    // ensure OnIdle() did persist the file on disk
    CheckEqual(server.Count, n, 'count');
    Check(server.FileName = fn, fn);
    Check(FileExists(fn), 'file after OnIdle');
    CheckEqual(length(StringFromFile(fn)), length(txt));
    // metrics check - including JSON serialization
    rnd.Fill(@m1, SizeOf(m1));
    Check(not IsZero(m1));
    json := MetricsToJson(m1);
    FillZero(m2);
    Check(IsZero(m2));
    m2[high(m2)] := 1;
    Check(not IsZero(m2), 'last metric');
    FillZero(m2);
    Check(not IsEqual(m1, m2));
    Check(MetricsFromJson(json, m2), 'MetricsFromJson0');
    Check(IsEqual(m1, m2), 'MetricsFromJson1');
    Check(not IsZero(m1));
    json := server.SaveMetricsToJson;
    Check(MetricsFromJson(json, m1), 'MetricsFromJson2');
    CheckUtf8(IsValidJson(json, {strict=}true), json);
    CheckEqual(MetricsToJson(m1), json, 'MetricsToJson2');
    CheckNotEqual(m1[dsmDiscover], 0);
    CheckNotEqual(m1[dsmOffer], 0);
    CheckNotEqual(m1[dsmRequest], 0);
    CheckNotEqual(m1[dsmAck], 0);
    CheckNotEqual(m1[dsmLeaseRenewed], 0);
    CheckEqual(m1[dsmDiscover], m1[dsmOffer]);
    CheckEqual(m1[dsmAck], m1[dsmRequest]);
    CheckEqual(m1[dsmLeaseRenewed], m1[dsmRequest]);
    CheckEqual(m1[dsmStaticHits] + m1[dsmDynamicHits],
               m1[dsmDiscover]   + m1[dsmRequest], 'hits');
    Check(not IsEqual(m1, m2), 'm2');
    server.ComputeMetrics(m2);
    Check(IsEqual(m1, m2), 'ComputeMetrics12');
    server.SaveMetricsFolder({csv=}true);
    // Setup() should reload persisted metrics without a nested scope lock
    settings.MetricsFolder := WorkDir;
    restored := TDhcpProcess.Create;
    try
      restored.Setup(settings);
      Check(restored.MetricsFolder <> '', 'setup metrics folder');
      restored.ComputeMetrics(m2);
      Check(IsEqual(m1, m2), 'metrics after Setup');
    finally
      restored.Free;
      settings.MetricsFolder := '';
    end;
    // clear all previous leases
    server.ClearLeases;
    server.ComputeMetrics(m2);
    Check(not IsZero(m2));
    Check(IsEqual(m1, m2), 'metrics after ClearLeases');
    CheckEqual(m2[dsmDecline], 0);
    server.ResetMetrics;
    server.ComputeMetrics(m2);
    Check(IsZero(m2));
    Check(not IsEqual(m1, m2), 'metrics after ResetMetrics');
    CheckEqual(server.Count, 0, 'after clear');
    CheckEqual(server.SaveToText, CRLF, 'after clear');
    // validate OFFER process - and option 82 Relay Agent
    option[0] := #6;
    option[1] := #1;                     // T = circuit-id
    option[2] := #4;                     // L = 4
    PCardinal(@option[3])^ := $41424344; // V = DCBA
    Check(PShortString(@option[2])^ = 'DCBA', 'DCBA');
    CheckEqual(server.OnIdle(1), 0, 'onidle'); // trigger MaxDeclinePerSec process
    f := d.ClientNew(dmtDiscover, macs[0]);
    DhcpAddOptionShort(f, doRelayAgentInformation, option);
    d.ClientFlush(f);
    Check(IsEqual(macs[0], PNetMac(@d.Recv.chaddr)^));
    CheckNotEqual(xid, d.Recv.xid);
    xid := d.Recv.xid;
    Check(server.ComputeResponse(d) > 0, 'request1');
    CheckEqual(d.Send.xid, xid);
    CheckNotEqual(d.Send.yiaddr, ips[0]);
    Check(not IsZero(THash128(d.RecvLensRai)), 'rai_opt82');
    for dor := low(dor) to high(dor) do
      Check((d.RecvLensRai[dor] <> 0) = (dor = dorCircuitId));
    Check(DhcpData(@d.Recv, d.RecvLensRai[dorCircuitId])^ = 'DCBA');
    Check(DhcpData(@d.Recv, d.RecvLensRai[dorRemoteId])^[0] = #0);
    Check(server.GetScope(d.Send.yiaddr) <> nil);
    CheckEqual(lens[doRelayAgentInformation], 0, 'no relay agent');
    Check(DhcpParse(@d.Send, d.SendLen, lens, @fnd) = dmtOffer);
    Check(fnd = FND_RESP + [doRelayAgentInformation]);
    CheckNotEqual(lens[doRelayAgentInformation], 0, 'propagated relay agent');
    Check(DhcpData(@d.Send, lens[doRelayAgentInformation])^ = option, 'o82a');
    Check(DhcpIdem(@d.Send, lens[doRelayAgentInformation], option), 'o82b');
    Check(not DhcpIdem(@d.Send, lens[doRelayAgentInformation], 'totoro'), 'o82c');
    ips[0] := d.Send.yiaddr;
    mac := MacToText(@macs[0]);
    ip := IP4ToText(@ips[0]);
    json := d.RecvToJson(true);
    CheckEqual(json,
      '{op:"request",chaddr:"' + mac + '",message-type:' +
      '"DISCOVER",parameter-request-list:[1,3,6,15,28],' +
      'relay-agent-information:{circuit-id:"DCBA"}}');
    CheckEqual(DhcpParseToJson(@d.Send, d.SendLen, true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:60,' +
      'rebinding-time:105,relay-agent-information:{circuit-id:"DCBA"}}');
    // validate Relay Agent rules
    pool := @server.Scope[0].Main;
    ndx := pool.AddRule([
      '{any:{"circuit-id":"1234","circuit-id":"DCBA"},' +
       'always:{202:"titi"},name:"circuit-id"}']);
    ips[0] := d.Send.yiaddr;
    CheckEqual(d.RecvToJson(true), json);
    Check(server.ComputeResponse(d) > 0, 'rai rule');
    ip := IP4ToText(@d.Send.yiaddr);
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      '202:"titi",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105,' +
      'relay-agent-information:{circuit-id:"DCBA"}}');
    pool.DeleteRule(ndx);
    // validate DECLINE process with no specified IP: should flush last
    d.ClientFlush(d.ClientNew(dmtDecline, macs[0]));
    xid := d.Recv.xid;
    CheckEqual(server.ComputeResponse(d), 0, 'decline has no resp');
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:' +
      '"DECLINE",parameter-request-list:[1,3,6,15,28]}');
    txt := server.SaveToText;
    Check(PosEx('# hold ', txt) <> 0, 'declined IP persisted');
    CheckEqual(PosEx(mac, txt), 0, 'declined client not persisted');
    // validate DISCOVER process after DECLINE
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[0]));
    xid := d.Recv.xid;
    Check(server.ComputeResponse(d) > 0, 'request3');
    CheckEqual(d.Recv.xid, xid);
    CheckEqual(d.Send.xid, xid);
    Check(IsEqual(macs[0], PNetMac(@d.Send.chaddr)^));
    Check(server.GetScope(d.Send.yiaddr) <> nil);
    CheckNotEqual(d.Send.yiaddr, ips[0]);
    CheckEqual(DhcpParseToJson(@d.Recv, d.RecvLen, true),
      '{op:"request",chaddr:"' + mac + '",message-type:' +
      '"DISCOVER",parameter-request-list:[1,3,6,15,28]}');
    ip := IP4ToText(@d.Send.yiaddr);
    CheckEqual(DhcpParseToJson(@d.Send, d.SendLen, true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:60,' +
      'rebinding-time:105}');
    txt := server.SaveToText;
    Check(PosEx('# hold ', txt) <> 0, 'hold still saved');
    CheckEqual(PosEx(mac, txt), 0, 'new OFFER not saved');
    server.ComputeMetrics(m2);
    CheckEqual(m2[dsmDecline], 1);
    CheckEqual(m2[dsmDiscover], 3);
    CheckEqual(m2[dsmOffer], 3);
    CheckEqual(m2[dsmOption82Hits], 2);
    Check(not IsEqual(m1, m2), 'ComputeMetrics Declined');
    json := MetricsToJson(m2, [woDontStoreVoid]);
    CheckEqual(json, '{"discover":3,"offer":3,"decline":1,"lease-allocated":2,' +
      '"dynamic-hits":3,"option-82-hits":2,"rule":1}');
    // validate DECLINE process with a given IP which is not in OFFER state
    f := d.ClientNew(dmtDecline, macs[10]);
    DhcpAddOption32(f, doRequestedAddress, ips[10]);
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0, 'decline has no resp');
    mac := MacToText(@macs[10]);
    ip := IP4ToText(@ips[10]);
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:' +
      '"DECLINE",parameter-request-list:[1,3,6,15,28],' +
      'requested-address:"' + ip + '"}');
    server.ComputeMetrics(m2);
    json := MetricsToJson(m2, [woDontStoreVoid]);
    CheckEqual(json, '{"discover":3,"offer":3,"decline":2,"lease-allocated":2,' +
      '"dynamic-hits":3,"option-82-hits":2,"rule":1,"dropped-packets":1}');
    // validate DISCOVER + DECLINE with the specific IP
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[10]));
    xid := d.Recv.xid;
    Check(server.ComputeResponse(d) > 0, 'requestDecline');
    CheckEqual(d.Recv.xid, xid);
    CheckEqual(d.Send.xid, xid);
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:' +
      '"DISCOVER",parameter-request-list:[1,3,6,15,28]}');
    ip4 := d.Send.yiaddr;
    ip := IP4ToText(@ip4);
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:60,' +
      'rebinding-time:105}');
    CheckEqual(server.Scope[0].Metrics.Current[dsmDecline], 2);
    CheckEqual(server.Scope[0].Metrics.Current[dsmDiscover], 4);
    CheckEqual(server.Scope[0].Metrics.Current[dsmOffer], 4);
    CheckEqual(server.Scope[0].Metrics.Current[dsmOption82Hits], 2);
    f := d.ClientNew(dmtDecline, macs[10]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0, 'decline has no resp');
    server.ComputeMetrics(m2);
    json := MetricsToJson(m2, [woDontStoreVoid]);
    CheckEqual(json, '{"discover":4,"offer":4,"decline":3,"lease-allocated":4,' +
      '"dynamic-hits":4,"option-50-hits":1,"option-82-hits":2,' +
      '"rule":1,"dropped-packets":1}');
    // validate INFORM with no ciaddr
    d.ClientFlush(d.ClientNew(dmtInform, macs[10], []));
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:"INFORM"}');
    CheckEqual(server.ComputeResponse(d), 0, 'wrong inform has no resp');
    CheckEqual(server.Scope[0].Metrics.Current[dsmInform], 1);
    CheckEqual(server.Scope[0].Metrics.Current[dsmDroppedInvalidIP], 1);
    // validate INFORM with proper ciaddr
    d.ClientFlush(d.ClientNew(dmtInform, macs[11]));
    d.Recv.ciaddr := ip4;
    d.RecvBoot := dcbBios;
    CheckNotEqual(server.ComputeResponse(d), 0, 'inform');
    Check(d.RecvBoot = dcbDefault, 'noboot');
    mac := MacToText(@macs[11]);
    CheckEqual(d.RecvToJson(true),
      '{op:"request",ciaddr:"' + ip + '",chaddr:"' + mac +
       '",message-type:"INFORM",parameter-request-list:' +
       '[1,3,6,15,28]}');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0"}');
    // validate PXE selection with missing response boot file in settings
    f := d.ClientNew(dmtDiscover, macs[8]);
    DhcpAddOptionShort(f, doVendorClassIdentifier, 'PXEClient:Arch:00006');
    d.ClientFlush(f);
    d.RecvBoot := dcbBios;
    CheckNotEqual(server.ComputeResponse(d), 0, 'pxe 0006');
    Check(d.RecvBoot = dcbDefault, 'missing boot file');
    // validate PXE selection with proper settings
    Check(Assigned(d.Scope), 'scope');
    d.Scope^.Boot.Remote[dcbX86] := 'ipxe.efi';
    d.Scope^.Boot.Remote[dcbX64] := 'x86-64-efi/ipxe.efi';
    d.Scope^.Boot.Remote[dcbIpxeX64] :=
      'http://mydomain.lan/api/v3/baseipxe?uefi=false&keymap=fr';
    d.Scope^.Boot.Remote[dcbA64Http] := 'http://mydomain.lan/aarch64/ipxe.efi';
    CheckNotEqual(server.ComputeResponse(d), 0, 'pxe 0006');
    Check(d.RecvBoot = dcbX86, 'with boot file');
    mac := MacToText(@macs[8]);
    ip := IP4ToText(@d.Send.yiaddr);
    Check(not pool.IsStaticIP(d.Send.yiaddr), 'dynamic');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'boot-file-name:"ipxe.efi",vendor-class-identifier:' +
      '"PXEClient:Arch:00006",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105}');
    // validate PXE selection with next-server information in settings
    d.RecvBoot := dcbBios;
    d.Scope^.Boot.NextServer := '192.168.0.254';
    CheckNotEqual(server.ComputeResponse(d), 0, 'nextserver');
    ip := IP4ToText(@d.Send.yiaddr);
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'tftp-server-name:"192.168.0.254",' +
      'boot-file-name:"ipxe.efi",vendor-class-identifier:' +
      '"PXEClient:Arch:00006",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105}');
    // validate PXE selection with another architecture
    f := d.ClientNew(dmtRequest, macs[8]);
    DhcpAddOptionShort(f, doVendorClassIdentifier, 'PXEClient:Arch:00007');
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'Arch007');
    Check(d.RecvBoot = dcbX64, 'boot file and nextserver');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'tftp-server-name:"192.168.0.254",' +
      'boot-file-name:"x86-64-efi/ipxe.efi",vendor-class-identifier:' +
      '"PXEClient:Arch:00007",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105}');
    // validate PXE selection in iPXE mode
    DhcpAddOptionShort(f, doUserClass, 'iPXE');
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'iPXE007');
    Check(d.RecvBoot = dcbIpxeX64, 'ipxe7');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'tftp-server-name:"192.168.0.254",boot-file-name:"http://mydomain.lan' +
      '/api/v3/baseipxe?uefi=false&keymap=fr",vendor-class-identifier:' +
      '"PXEClient:Arch:00007",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105}');
    // validate PXE selection with option 93 and HTTPClient mode
    option[0] := #2;
    option[1] := #0;
    option[2] := #12; // option 93 as uint16 (00:0c) for aarch64 architecture
    f := d.ClientNew(dmtRequest, macs[8]);
    DhcpAddOptionShort(f, doClientArchitecture, option);
    DhcpAddOptionShort(f, doVendorClassIdentifier, 'HTTPClient');
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'aarch64');
    Check(d.RecvBoot = dcbA64Http, 'HTTPClient');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'tftp-server-name:"192.168.0.254",boot-file-name:"http://mydomain.lan/' +
      'aarch64/ipxe.efi",vendor-class-identifier:' +
      '"HTTPClient",subnet-mask:"255.252.0.0",lease-time:120,' +
      'renewal-time:60,rebinding-time:105}');
    // add some custom "rule"
    CheckEqual(length(pool.Rules), 0, 'no rule yet');
    pool.AddRule([
      '{all:{user-class: "iPXE", client-architecture: 5},' +
       'always:{tftp-server-name:"192.168.0.254"}, '+
       'requested:{boot-file-name:"ipxe.5"},name:"ipxe5"}']);
    CheckEqual(length(pool.Rules), 1, 'one rule');
    // incomplete "all":
    f := d.ClientNew(dmtRequest, macs[8]);
    option[2] := #5;  // option 93 as uint16 (00:05)
    DhcpAddOptionShort(f, doClientArchitecture, option);
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'not all');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // complete "all": into "always" but not "requested"
    DhcpAddOptionShort(f, doUserClass, 'iPXE');
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'all');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'tftp-server-name:"192.168.0.254",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // complete "all": into "always" and "requested"
    f := d.ClientNew(dmtRequest, macs[8], DHCP_REQUEST + [doBootFileName]);
    DhcpAddOptionShort(f, doUserClass, 'iPXE');
    DhcpAddOptionShort(f, doClientArchitecture, option);
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'requested');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'tftp-server-name:"192.168.0.254",boot-file-name:"ipxe.5",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // "rule" with "mac" and "ip" should go to static list
    ips[8] := d.Send.yiaddr; // current ACK, not the pre-ClearLeases address
    Check(not pool.IsStaticIP(ips[8]), 'none8');
    mac := MacToText(@macs[8]);
    ip := IP4ToText(@ips[8]);
    pool.AddRule([
      '{mac:"', mac, '",ip:"' + ip + '"}']);
    CheckEqual(length(pool.Rules), 1, 'static not rule');
    Check(pool.IsStaticIP(ips[8]), 'static8');
    // "rule" with "mac" and "ip" and custom options
    mac := MacToText(@macs[7]);
    ip := IP4ToText(@ips[7]);
    uuid :=  ToUtf8(UUID_97.uuid);
    pool.AddRule([
      '{all:{mac:["', MacToText(@macs[6]), '","', mac,  // validate pvkMacs
      '"],client-uuid:"', uuid, '"},' +
      'always:{ntp-server:["1.1.1.1", "4.4.4.4"]},' +
      'requested:{domain:"mydomain"},name:"macs"}']);
    pool.AddRule([
      '{mac:"', mac, '",ip:"' + ip + '",' +
       'requested:{domain-name:"mydomain"}}']);
    CheckEqual(length(pool.Rules), 3, 'rule2');
    // deterministic first matching "rule" wins - static
    f := d.ClientNew(dmtRequest, macs[7]);
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'static7');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'domain-name:"mydomain",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // deterministic first matching "rule" wins - macs+uuid but no IP
    DhcpAddOptionBuf(f, doUuidClientIdentifier, @UUID_97, SizeOf(UUID_97));
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'uuid7');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"ACK",server-identifier:"192.168.0.1",' +
      'ntp-servers:["1.1.1.1","4.4.4.4"],domain-name:"mydomain",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // validate option 81 from a Windows DHCP client with no associated DDNS
    mac := MacToText(@macs[8]);
    f := d.ClientNew(dmtDiscover, macs[8]);
    DhcpAddOptionU(f, doFqdn, UnescapeHex(
      '\05\00\00\0eDESKTOP-ABC123\04corp\07example\03com\00'));
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'fqdn win');
    json := d.RecvToJson(true);
    CheckEqual(json,
      '{op:"request",chaddr:"' + mac +
       '",message-type:"DISCOVER",parameter-request-list:' +
       '[1,3,6,15,28],fqdn:{server:"DESKTOP-ABC123.corp.example.com"}}');
    ip := IP4ToText(@d.Send.yiaddr);
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105,fqdn:{client:"DESKTOP-ABC123.corp.example.com"}}');
    // validate ASCII option 81 with custom "fqdn" simple rule value
    ndx := pool.AddRule([
      '{mac:"', mac, '",' +
       'always:{81:"mydomain"},name:"mydomain"}']);
    CheckEqual(ndx, high(pool.Rules));
    CheckNotEqual(server.ComputeResponse(d), 0, 'fqdn ascii');
    CheckEqual(d.RecvToJson(true), json);
    ip := IP4ToText(@d.Send.yiaddr); // OFFER twice returns the next IP
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'fqdn:{client:"mydomain"},' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // replace the last rule with an explicit {server:"fqdn"} for flags S=1
    Check(pool.DeleteRule(ndx), 'del1');
    Check(not pool.DeleteRule(ndx), 'del2');
    CheckEqual(ndx, pool.AddRule([
      '{mac:"', mac, '",' +
       'always:{fqdn:{server:"mydomain.com"}},name:"fqdn"}']));
    // validate ASCII option 81 with the new {server:"fqdn"} rule
    CheckNotEqual(server.ComputeResponse(d), 0, 'fqdn server');
    CheckEqual(d.RecvToJson(true), json);
    ip := IP4ToText(@d.Send.yiaddr); // OFFER twice returns the next IP
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'fqdn:{server:"mydomain.com"},' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // validate domain-search option 119 with multiple DNS domains
    Check(pool.DeleteRule(ndx), 'del2');
    CheckEqual(ndx, pool.AddRule([
      '{mac:"', mac, '",' +
       'always:{domain-search:"mydomain.com,another.domain.net"}}']));
    CheckNotEqual(server.ComputeResponse(d), 0, 'domainsearch');
    CheckEqual(d.RecvToJson(true), json);
    ip := IP4ToText(@d.Send.yiaddr); // OFFER twice returns the next IP
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'domain-search:"mydomain.com,another.domain.net",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105,fqdn:{client:"DESKTOP-ABC123.corp.example.com"}}');
    // validate pvkRaw non standard options "any" match and also in response
    Check(pool.DeleteRule(ndx), 'del2');
    CheckEqual(ndx, pool.AddRule([
      '{any:{fqdn:"",200:"none",200:"trigger"},' +
       'always:{201:"toto"},name:"200/201"}']));
    f := d.ClientNew(dmtDiscover, macs[8]);
    option := 'trigger';
    DhcpAddOptionRaw(f, 200, @option[1], ord(option[0]));
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'pvkRaw');
    CheckEqual(d.RecvToJson(true),
      '{op:"request",chaddr:"' + mac + '",message-type:"DISCOVER",' +
      'parameter-request-list:[1,3,6,15,28],200:"trigger"}');
    ip := IP4ToText(@d.Send.yiaddr); // OFFER twice returns the next IP
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      '201:"toto",subnet-mask:"255.252.0.0",' +
      'lease-time:120,renewal-time:60,rebinding-time:105}');
    // validate scope "domain-name" option 15 sent with the regular options
    settings.Scope[0].DomainName := 'lan.local';
    server.Setup(settings); // Setup() can be called again on a live server
    mac := MacToText(@macs[9]);
    f := d.ClientNew(dmtDiscover, macs[9]);
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'domain');
    ip := IP4ToText(@d.Send.yiaddr);
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'subnet-mask:"255.252.0.0",domain-name:"lan.local",' +
      'lease-time:120,renewal-time:60,rebinding-time:105}');
    // "rule" domain-name has precedence over the scope domain-name
    pool := @server.Scope[0].Main; // Setup() did rebuild the scope
    mac := MacToText(@macs[12]);
    pool.AddRule([
      '{mac:"', mac, '",requested:{domain-name:"mydomain"}}']);
    f := d.ClientNew(dmtDiscover, macs[12]);
    d.ClientFlush(f);
    CheckNotEqual(server.ComputeResponse(d), 0, 'domain rule');
    ip := IP4ToText(@d.Send.yiaddr);
    CheckEqual(d.SendToJson(true),
      '{op:"reply",yiaddr:"' + ip + '",siaddr:"192.168.0.1",chaddr:"' + mac +
      '",message-type:"OFFER",server-identifier:"192.168.0.1",' +
      'domain-name:"mydomain",' +
      'subnet-mask:"255.252.0.0",lease-time:120,renewal-time:' +
      '60,rebinding-time:105}');
    // validate the DHCPNAK frame content as expected by RFC 2131 Table 3
    mac := MacToText(@macs[1500]);
    f := d.ClientNew(dmtRequest, macs[1500]);
    DhcpAddOption32(f, doRequestedAddress, ToIP4('8.8.8.8')); // wrong network
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'nak');
    CheckEqual(d.SendToJson(true), // no yiaddr/siaddr, no lease time, no network
      '{op:"reply",chaddr:"' + mac + '",message-type:"NAK",' +
      'server-identifier:"192.168.0.1"}', 'nak frame');
    // a DHCPNAK should not be polluted by the options of a matching "rule"
    pool.AddRule(['{always:{202:"titi"}}']); // no all/any = default rule
    mac := MacToText(@macs[1501]);
    f := d.ClientNew(dmtRequest, macs[1501]);
    DhcpAddOption32(f, doRequestedAddress, ToIP4('8.8.8.8'));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'nak with rule');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",chaddr:"' + mac + '",message-type:"NAK",' +
      'server-identifier:"192.168.0.1"}', 'nak rule option');
    // RFC 2131 Table 3: DHCPNAK 'chaddr' is the client hardware address, which
    // may not be the MAC supplied within its option 61 client identifier - and
    // the options 61/82 are still echoed back as RFC 6842/3046 expect
    f := d.ClientNew(dmtRequest, macs[1502]);
    DhcpAddOption32(f, doRequestedAddress, ToIP4('8.8.8.8'));
    option[0] := #7;
    option[1] := #1; // hardware type = Ethernet
    PNetMac(@option[2])^ := macs[1503];
    DhcpAddOptionShort(f, doClientIdentifier, option);
    option[0] := #6;
    option[1] := #1;                     // T = circuit-id
    option[2] := #4;                     // L = 4
    PCardinal(@option[3])^ := $41424344; // V = DCBA
    DhcpAddOptionShort(f, doRelayAgentInformation, option);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'nak with options 61/82');
    CheckEqual(d.SendToJson(true),
      '{op:"reply",chaddr:"' + MacToText(@macs[1502]) + '",message-type:"NAK",' +
      'server-identifier:"192.168.0.1",client-identifier:"' +
      MacToText(@macs[1503]) + '",relay-agent-information:{circuit-id:"DCBA"}}',
      'nak 61/82');
    // validate REQUEST handling with static reservations
    mac := MacToText(@macs[1510]);
    Check(server.AddStatic(Join([mac, '=192.168.0.120'])), 'static120');
    ip4 := ToIP4('192.168.0.120');
    // matching option 50 is acknowledged
    f := d.ClientNew(dmtRequest, macs[1510]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'static ack');
    Check(d.SendType = dmtAck, 'static ack type');
    CheckEqual(d.Send.yiaddr, ip4, 'static ack ip');
    // no explicit requested address keeps existing/PXE-friendly behavior
    d.ClientFlush(d.ClientNew(dmtRequest, macs[1510]));
    Check(server.ComputeResponse(d) > 0, 'static noip');
    Check(d.SendType = dmtAck, 'static noip type');
    CheckEqual(d.Send.yiaddr, ip4, 'static noip ip');
    // move the reservation, simulating an administrative change
    Check(server.RemoveStatic('192.168.0.120'), 'del120');
    Check(server.AddStatic(Join([mac, '=192.168.0.121'])), 'static121');
    sip4 := ToIP4('192.168.0.121');
    // INIT-REBOOT: option 50, no server identifier -> conflicting IP is NAKed
    f := d.ClientNew(dmtRequest, macs[1510]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'static init-reboot nak');
    Check(d.SendType = dmtNak, 'static init-reboot nak type');
    // SELECTING this server: option 50 + our option 54 -> conflicting IP is NAKed
    f := d.ClientNew(dmtRequest, macs[1510]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.0.1'));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'static selecting nak');
    Check(d.SendType = dmtNak, 'static selecting nak type');
    // RENEWING a retired reservation must not ACK a different address
    d.ClientFlush(d.ClientNew(dmtRequest, macs[1510]));
    d.Recv.ciaddr := ip4;
    Check(server.ComputeResponse(d) > 0, 'static renewing');
    Check(d.SendType = dmtNak, 'static renewing type');
    CheckEqual(d.Send.yiaddr, 0, 'static renewing NAK IP');
    // after a NAK, DISCOVER offers the configured reservation
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[1510]));
    Check(server.ComputeResponse(d) > 0, 'discover after nak');
    Check(d.SendType = dmtOffer, 'offer after nak type');
    CheckEqual(d.Send.yiaddr, sip4, 'offer reserved ip');
    // RFC 2131 3.1: a SELECTING request naming another server gets no reply
    f := d.ClientNew(dmtRequest, macs[1510]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.0.2'));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0, 'static other server');
    // ensure the other-server check applies to all REQUESTs, not only static ones
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[1511]));
    Check(server.ComputeResponse(d) > 0, 'dynamic discover');
    ip4 := d.Send.yiaddr;
    f := d.ClientNew(dmtRequest, macs[1511]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.0.2'));
    d.ClientFlush(f);
    CheckEqual(server.ComputeResponse(d), 0, 'dynamic other server');
    // selecting this server still follows normal dynamic REQUEST processing
    f := d.ClientNew(dmtRequest, macs[1511]);
    DhcpAddOption32(f, doRequestedAddress, ip4);
    DhcpAddOption32(f, doServerIdentifier, ToIP4('192.168.0.1'));
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'dynamic this server');
    Check(d.SendType = dmtAck, 'dynamic this server type');
    CheckEqual(d.Send.yiaddr, ip4, 'dynamic this server ip');
    // malformed option 50 should not cause a static-conflict NAK
    option := 'bad';
    f := d.ClientNew(dmtRequest, macs[1510]);
    DhcpAddOptionShort(f, doRequestedAddress, option);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'bad opt50');
    Check(d.SendType = dmtAck, 'bad opt50 type');
    // malformed option 54 should not be interpreted as another server
    f := d.ClientNew(dmtRequest, macs[1510]);
    DhcpAddOptionShort(f, doServerIdentifier, option);
    d.ClientFlush(f);
    Check(server.ComputeResponse(d) > 0, 'bad opt54');
    Check(d.SendType = dmtAck, 'bad opt54 type');
    // removing the middle MAC reservation should preserve both neighbors
    Join([MacToText(@macs[1512]), '=192.168.0.122'], txt);
    Check(server.AddStatic(txt));
    Check(server.AddStatic(Join([MacToText(@macs[1513]), '=192.168.0.123'])));
    Check(server.RemoveStatic('192.168.0.122'));
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[1510]));
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(d.Send.yiaddr, ToIP4('192.168.0.121'), 'static121 after delete');
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[1513]));
    Check(server.ComputeResponse(d) > 0);
    CheckEqual(d.Send.yiaddr, ToIP4('192.168.0.123'), 'static123 after delete');
    Check(server.RemoveStatic('192.168.0.123'));
    Check(server.AddStatic(txt), 'restore static122');
    // no relay: FindScope uses ciaddr of a configured client, then RecvIp4 as
    // the bound server IP which received the frame - not the client source IP
    settings.AddScope(TDhcpScopeSettings.Create).SubnetMask := '10.0.0.1/24';
    server.Setup(settings);
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[1520]));
    d.RecvIp4 := ToIP4('10.0.0.1'); // received on the 2nd server interface
    Check(server.ComputeResponse(d) > 0, 'scope recvip4');
    ip4 := d.Send.yiaddr;
    Check(server.Scope[1].Subnet.Match(ip4), 'scope recvip4 subnet');
    d.ClientFlush(d.ClientNew(dmtRequest, macs[1520])); // RENEWING unicast
    d.Recv.ciaddr := ip4;
    d.RecvIp4 := ToIP4('192.168.0.1'); // routed to the 1st server interface
    Check(server.ComputeResponse(d) > 0, 'scope ciaddr');
    Check(d.SendType = dmtAck, 'scope ciaddr type');
    CheckEqual(d.Send.yiaddr, ip4, 'scope ciaddr ip');
    // no giaddr: DISCOVER ignores ciaddr and uses the receiving interface
    d.ClientFlush(d.ClientNew(dmtDiscover, macs[1521]));
    d.Recv.ciaddr := ToIP4('192.168.0.50');
    d.RecvIp4 := ToIP4('10.0.0.1');
    Check(server.ComputeResponse(d) > 0, 'scope discover');
    Check(server.Scope[1].Subnet.Match(d.Send.yiaddr), 'scope discover subnet');
    // no giaddr: RELEASE uses ciaddr even when received on another interface
    d.ClientFlush(d.ClientNew(dmtRelease, macs[1520]));
    d.Recv.ciaddr := ip4;
    d.RecvIp4 := ToIP4('192.168.0.1');
    CheckEqual(server.ComputeResponse(d), 0, 'scope release');
    CheckEqual(server.Scope[1].Metrics.Current[dsmRelease], 1, 'scope release ciaddr count');
    CheckEqual(server.Scope[0].Metrics.Current[dsmRelease], 0, 'scope release recvip4 count');
  finally
    server.Free;
    settings.Free;
  end;
end;

type
   TTunnelExecute = class
   public
     local: TTunnelLocal;
     session: TTunnelSession;
     remote, kvm: ITunnelTransmit;
     signcert, verifcert: ICryptCert;
   end;

   TTunnelDeferredExecute = class
   public
     local: TTunnelLocal;
     session: TTunnelSession;
     remote: ITunnelTransmit;
     address: RawUtf8;
   end;

   // Minimal in-process KVM endpoint: receives decrypted binary frames.
   TTunnelKvmReceiver = class(TInterfacedObject, ITunnelTransmit)
   public
     Frames: integer;
     LastFrame: RawByteString;
     procedure TunnelSend(const Frame: RawByteString);
     function TunnelInfo: variant;
   end;

procedure TTunnelKvmReceiver.TunnelSend(const Frame: RawByteString);
begin
  inc(Frames);
  LastFrame := Frame;
end;

function TTunnelKvmReceiver.TunnelInfo: variant;
begin
  VarClear(result);
end;

function TNetworkProtocols.TunnelBackgroundOpen(l: TTunnelLocal; s: TTunnelSession;
  const r: ITunnelTransmit; const sc, vc: ICryptCert;
  const kvm: ITunnelTransmit): TLoggedWorkThread;
var
  context: TTunnelExecute;
  name: RawUtf8;
begin
  context := TTunnelExecute.Create;
  context.local := l;
  context.session := s;
  context.remote := r;
  context.kvm := kvm;
  context.signcert := sc;
  context.verifcert := vc;
  inc(tunnelsequence);
  Make(['open', tunnelsequence], name);
  result := TLoggedWorkThread.Create(TSynLog, name, context,
    TunnelExecute, {suspended=}false, {ManualWaitForAndFree=}true);
end;

procedure TNetworkProtocols.TunnelExecute(Sender: TObject);
var
  exec: TTunnelExecute;
  port: TNetPort;
begin
  exec := Sender as TTunnelExecute;
  // one of the two handshakes should be done in another thread
  if Check(exec <> nil) then
  try
    check(exec.local <> nil);
    check(exec.session <> 0);
    if exec.kvm <> nil then
    begin
      with exec do
        Check(local.OpenDirect(session, remote, kvm, tunneloptions, 1000,
          tunnelappsec, ['side', 'kvm'], signcert, verifcert), 'direct server');
      Check(exec.local.Thread = nil, 'direct worker thread');
      CheckEqual(exec.local.Port, 0);
    end
    else
    begin
      with exec do
        port := local.Open(session, remote, tunneloptions, 1000, tunnelappsec,
          cLocalHost, ['remoteHost', Executable.Host], signcert, verifcert);
      check(port <> 0);
      checkEqual(port, exec.local.Port);
      check(exec.local.Port <> 0);
      check(exec.local.RemotePort <> 0);
    end;
  finally
    exec.Free; // always free transient call parameters
  end;
end;

function TNetworkProtocols.TunnelBackgroundDeferred(l: TTunnelLocal;
  s: TTunnelSession; const r: ITunnelTransmit;
  const address: RawUtf8): TLoggedWorkThread;
var
  context: TTunnelDeferredExecute;
  name: RawUtf8;
begin
  context := TTunnelDeferredExecute.Create;
  context.local := l;
  context.session := s;
  context.remote := r;
  context.address := address;
  inc(tunnelsequence);
  Make(['deferred', tunnelsequence], name);
  result := TLoggedWorkThread.Create(TSynLog, name, context,
    TunnelDeferredExecute, {suspended=}false, {ManualWaitForAndFree=}true);
end;

procedure TNetworkProtocols.TunnelDeferredExecute(Sender: TObject);
var
  exec: TTunnelDeferredExecute;
  port: TNetPort;
begin
  exec := Sender as TTunnelDeferredExecute;
  if Check(exec <> nil) then
  try
    Check(exec.local <> nil, 'deferred local');
    Check(exec.session <> 0, 'deferred session');
    // This is the exact synchronization point replacing Sleep/ReadLn/polling:
    // no backend TCP connect is attempted until the peer emits its handshake.
    if Check(exec.local.WaitForHandshake(exec.session, 5000),
        'deferred WaitForHandshake') then
    begin
      port := exec.local.Open(exec.session, exec.remote, [toEcdhe], 1000,
        tunnelappsec, exec.address, ['side', 'backend']);
      Check(port <> 0, 'deferred backend Open');
    end;
  finally
    exec.Free;
  end;
end;

procedure TNetworkProtocols.CheckBlocks(const log: ISynLog; const sent, recv: RawByteString; num: integer);
begin
  CheckUtf8(sent = recv, 'block% %=%', [num, length(sent), length(recv)]);
  if (sent <> recv) and
     Assigned(log) then
  begin
    log.Log(sllDebug, 'block%: sent=%', [num, sent], self);
    log.Log(sllDebug, 'block%: recv=%', [num, recv], self);
  end;
end;

procedure TNetworkProtocols.TunnelSocket(const log: ISynLog;
  clientinstance, serverinstance: TTunnelLocal; packets: integer);

  procedure DebugSendAll(dest: TNetSocket; const sent: RawUtf8; id: integer);
  var
    nr: TNetResult;
  begin
    nr := dest.SendAll(pointer(sent), length(sent));
    if nr <> nrOk then
      TSynLog.Add.Log(sllFail,
        'SendAll%=% CLIENT: thread=% processing=% flags=% port=% remote=% ' +
        'SERVER: thread=% processing=% flags=% port=% remote=%',
        [id, _NR[nr],
         clientinstance.Thread,
         clientinstance.Thread.Processing,
         ToText(clientinstance.Flags),
         clientinstance.Port,
         clientinstance.RemotePort,
         serverinstance.Thread,
         serverinstance.Thread.Processing,
         ToText(serverinstance.Flags),
         serverinstance.Port,
         serverinstance.RemotePort], self);
    CheckUtf8(nr = nrOk, 'SendAll%=%', [id, _NR[nr]]);
  end;

var
  i: integer;
  nr: TNetResult;
  local, remote: TNetPort;
  clientsock, serversock: TNetSocket;
  sent, sent2: RawUtf8;
  received, received2: RawByteString;
  nfo: variant;
  endtix: cardinal;
  rnd: PLecuyer;
begin
  rnd := ThreadRandom; // use the TLecuyer of this thread
  local := clientinstance.Port;
  remote := serverinstance.Port;
  Check(local <> 0, 'no local');
  Check(remote <> 0, 'no remote');
  Check(remote = clientinstance.RemotePort);
  Check(local = serverinstance.RemotePort);
  Check(clientinstance.LocalPort <> '', 'no client localport');
  Check(serverinstance.LocalPort <> '', 'no server localport');
  Check(serverinstance.LocalPort <> clientinstance.LocalPort, 'ports');
  if Assigned(log) then
    log.Log(sllTrace, 'TunnelTest: sockets start', self);
  nr := NewTcpClientSocket('127.0.0.1', clientinstance.LocalPort, 1000, clientsock);
  CheckUtf8(nr = nrOk, 'clientsock=%', [_NR[nr]]);
  nr := NewTcpClientSocket('127.0.0.1', serverinstance.LocalPort, 1000, serversock);
  CheckUtf8(nr = nrOk, 'serversock=%', [_NR[nr]]);
  if Check(Assigned(clientinstance.Thread), 'no client thread') and
     Check(Assigned(serverinstance.Thread), 'no server thread') then
  try
    // validate raw TCP tunnelling
    if Assigned(log) then
      log.Log(sllTrace, 'TunnelTest: sockets started', self);
    CheckEqual(clientinstance.BytesIn, 0);
    CheckEqual(clientinstance.BytesOut, 0);
    CheckEqual(serverinstance.BytesIn, 0);
    CheckEqual(serverinstance.BytesOut, 0);
    for i := 1 to packets do
    begin
      rnd.FillAscii(rnd.Next(200) + 1, sent);
      PByteArray(sent)[length(sent) shr 1] := 0;
      rnd.FillAscii(rnd.Next(200) + 1, sent2);
      PByteArray(sent2)[length(sent2) shr 1] := ord('"');
      DebugSendAll(clientsock, sent, 1);
      nr := serversock.RecvWait(1000, received);
      CheckUtf8(nr = nrOk, 'RecvWait1=%', [_NR[nr]]);
      CheckBlocks(log, sent, received, 1);
      if CheckFailed(clientinstance.Thread.Processing, 'no client process') or
         CheckFailed(serverinstance.Thread.Processing, 'no server process') then
        break; // don't try any further
      DebugSendAll(clientsock, sent2, 2);
      DebugSendAll(serversock, sent, 3);
      nr := clientsock.RecvWait(1000, received);
      CheckUtf8(nr = nrOk, 'RecvWait2=%', [_NR[nr]]);
      nr := serversock.RecvWait(1000, received2);
      CheckUtf8(nr = nrOk, 'RecvWait3=%', [_NR[nr]]);
      CheckBlocks(log, sent, received, 2);
      CheckBlocks(log, sent2, received2, 3);
      CheckEqual(clientinstance.BytesIn, serverinstance.BytesOut);
      CheckEqual(clientinstance.BytesOut, serverinstance.BytesIn);
      Check(clientinstance.BytesIn <> 0);
      Check(clientinstance.BytesOut <> 0);
      Check(serverinstance.BytesIn <> 0);
      Check(serverinstance.BytesOut <> 0);
    end;
    Check(clientinstance.BytesIn < clientinstance.BytesOut, 'smaller');
    Check(serverinstance.BytesIn > serverinstance.BytesOut, 'bigger');
    CheckEqual(serverinstance.FramesIn, clientinstance.FramesOut, 'frames1');
    CheckEqual(serverinstance.FramesOut, clientinstance.FramesIn, 'frames2');
    nfo := serverinstance.TunnelInfo;
    Check(_Safe(nfo)^.Count > 4);
    if Assigned(log) then
      log.Log(sllTrace, 'TunnelTest: server=%', [nfo], self);
    nfo := clientinstance.TunnelInfo;
    Check(_Safe(nfo)^.Count > 4);
    if Assigned(log) then
      log.Log(sllTrace, 'TunnelTest: client=%', [nfo], self);
  finally
    if Assigned(log) then
      log.Log(sllTrace, 'TunnelTest: sockets stop', self);
    clientsock.ShutdownAndClose(true);
    serversock.ShutdownAndClose(true);
  end;
  clientinstance.ClosePort;
  endtix := GetTickSec + 2;
  while (GetTickSec < endtix) and
        not (fClosed in serverinstance.Flags) do
    Sleep(1);
end;

procedure TNetworkProtocols.TunnelDirect;
var
  log: ISynLog;
  sess: TTunnelSession;
  client, server: TTunnelLocal;
  clientwire, serverwire: ITunnelLocal;
  clientlocal, serverlocal: ITunnelTransmit;
  clientkvm, serverkvm: TTunnelKvmReceiver;
  worker: TLoggedWorkThread;
  data: RawByteString;
  i: integer;
begin
  TSynLogTestLog.EnterLocal(log, 'TunnelDirect [%]', [ToText(tunneloptions)], self);
  client := TTunnelLocalClient.Create(TSynLog);
  server := TTunnelLocalServer.Create(TSynLog);
  clientwire := client;
  serverwire := server;
  clientkvm := TTunnelKvmReceiver.Create;
  serverkvm := TTunnelKvmReceiver.Create;
  clientlocal := clientkvm;
  serverlocal := serverkvm;
  repeat
    sess := ThreadRandom.Next31;
  until sess <> 0;
  tunnelappsec := 'mORMot KVM in-process regression';
  try
    // The two cryptographic roles still exchange a reciprocal handshake.
    worker := TunnelBackgroundOpen(server, sess, clientwire,
      nil, nil, serverlocal);
    try
      Check(client.OpenDirect(sess, serverwire, clientlocal, tunneloptions,
        1000, tunnelappsec, ['side', 'viewer']), 'direct client');
      Check(worker.WaitFinished(5000), 'direct handshake');
    finally
      worker.Free;
    end;
    CheckEqual(client.Port, 0);
    CheckEqual(server.Port, 0);
    CheckEqual(client.RemotePort, 0);
    CheckEqual(server.RemotePort, 0);
    Check(client.Thread = nil, 'no client TCP thread');
    Check(server.Thread = nil, 'no server TCP thread');
    Check(client.Encrypted = (toEncrypted * tunneloptions <> []), 'cDirectEncrypted');
    Check(server.Encrypted = (toEncrypted * tunneloptions <> []), 'sDirectEncrypted');
    // Binary KVM video and input messages, delivered with no TCP port.
    for i := 1 to 8 do
    begin
      data := mormot.core.text.HexToBin('766964656F0080FF'); // 'video'#0#128#255
      client.SendData(data);
      CheckEqual(serverkvm.Frames, i);
      CheckBlocks(log, data, serverkvm.LastFrame, 1);
      data := mormot.core.text.HexToBin('6B657900011B');; // 'key'#0#1#27
      server.SendData(data);
      CheckEqual(clientkvm.Frames, i);
      CheckBlocks(log, data, clientkvm.LastFrame, 2);
    end;
    CheckEqual(client.BytesOut, server.BytesIn);
    CheckEqual(server.BytesOut, client.BytesIn);
    client.ClosePort;
    Check(fClosed in server.Flags, 'direct closure propagated');
    client.SendData('ignored after close');
    CheckEqual(serverkvm.Frames, 8);
  finally
    // Break the interface cycle introduced by this in-memory relay.
    client.ClosePort;
    client.RawTransmit := nil;
    server.RawTransmit := nil;
    clientwire := nil;
    serverwire := nil;
  end;
end;

procedure TNetworkProtocols.TunnelTest(const clientcert, servercert: ICryptCert;
  packets: integer);
var
  log: ISynLog;
  sess: TTunnelSession;
  clientinstance, serverinstance: TTunnelLocal;
  clienttunnel, servertunnel: ITunnelLocal;
  local, remote: TNetPort;
  worker: TLoggedWorkThread;
  rnd: PLecuyer;
begin
  // setup the two instances with the specified options and certificates
  TSynLogTestLog.EnterLocal(log, 'TunnelTest [%]', [ToText(tunneloptions)], self);
  clientinstance := TTunnelLocalClient.Create(TSynLog);
  serverinstance := TTunnelLocalServer.Create(TSynLog);
  //clientinstance.VerboseLog := true;
  //serverinstance.VerboseLog := true;
  clienttunnel := clientinstance;
  servertunnel := serverinstance;
  // perform handshaking
  rnd := ThreadRandom; // use the TLecuyer of this thread
  repeat
    sess := rnd.Next31;
  until sess <> 0;
  rnd.FillAscii(10, tunnelappsec);
  worker := TunnelBackgroundOpen(
    serverinstance, sess, clienttunnel, servercert, clientcert);
  try
    local := clientinstance.Open(
      sess, servertunnel, tunneloptions, 1000, tunnelappsec, clocalhost,
      ['remoteHost', Executable.Host], clientcert, servercert);
    worker.WaitFinished(5000);
  finally
    worker.Free;
  end;
  remote := clienttunnel.RemotePort;
  CheckEqual(local, servertunnel.RemotePort);
  CheckEqual(remote, serverinstance.Port);
  Check(clienttunnel.Encrypted = (toEncrypted * tunneloptions <> []), 'cEncrypted');
  Check(servertunnel.Encrypted = (toEncrypted * tunneloptions <> []), 'sEncrypted');
  // create two local sockets and let them play with the tunnel
  TunnelSocket(log, clientinstance, serverinstance, packets);
  // avoid circular references memory leak (not needed over SOA websockets)
  clientinstance.RawTransmit := nil;
end;

procedure TNetworkProtocols.TunnelDeferred(const agent: ITunnelAgent;
  const console: ITunnelConsole);
var
  log: ISynLog;
  session: TTunnelSession;
  agentlocal, consolelocal: TTunnelLocal;
  agentcallback, consolecallback: ITunnelTransmit;
  worker: TLoggedWorkThread;
  backendlisten, viewerlisten: TNetSocket;
  backendsock, viewerclient, viewersock: TNetSocket;
  backendaddr, vieweraddr: TNetAddr;
  backendport, viewerport, port: TNetPort;
  address: RawUtf8;
  nr: TNetResult;
  serverbanner, clienthello, received: RawByteString;
begin
  TSynLogTestLog.EnterLocal(log, self, 'TTunnel demand-driven');
  backendlisten := nil;
  viewerlisten := nil;
  backendsock := nil;
  viewerclient := nil;
  viewersock := nil;
  worker := nil;
  agentlocal := TTunnelLocalClient.Create(TSynLog);
  consolelocal := TTunnelLocalServer.Create(TSynLog);
  agentcallback := agentlocal;
  consolecallback := consolelocal;
  try
    // Fake the VNC server listener and the console-side forwarded listener.
    nr := NewSocket(cLocalHost, '0', nlTcp, {bind=}true,
      500, 500, 500, {retry=}0, backendlisten, @backendaddr);
    CheckUtf8(nr = nrOk, 'backend listen=%', [_NR[nr]]);
    backendport := backendaddr.Port;
    Check(backendport <> 0, 'backend port');
    nr := NewSocket(cLocalHost, '0', nlTcp, {bind=}true,
      500, 500, 500, {retry=}0, viewerlisten, @vieweraddr);
    CheckUtf8(nr = nrOk, 'viewer listen=%', [_NR[nr]]);
    viewerport := vieweraddr.Port;
    Check(viewerport <> 0, 'viewer port');
    Make([cLocalHost, ':', backendport], address);
    // Register routing only.  In particular there is no TCP connection to the
    // fake VNC backend at this point, matching ssh -R setup semantics.
    session := agent.TunnelPrepare(agentcallback);
    Check(session <> 0, 'deferred prepare');
    Check(console.TunnelAccept(session, consolecallback), 'deferred accept');
    Check(not agentlocal.WaitForHandshake(session, 0),
      'no handshake before viewer');
    // Agent blocks on the handshake event.  It will connect backendport only
    // after console OpenSocket() below has accepted a real viewer and emitted
    // the first handshake frame.
    worker := TunnelBackgroundDeferred(agentlocal, session, agent, address);
    nr := NewTcpClientSocket(cLocalHost, UInt32ToUtf8(viewerport),
      1000, viewerclient);
    CheckUtf8(nr = nrOk, 'viewer client=%', [_NR[nr]]);
    nr := viewerlisten.Accept(viewersock, vieweraddr, {async=}false);
    CheckUtf8(nr = nrOk, 'viewer accept=%', [_NR[nr]]);
    Check(viewersock <> nil, 'viewer accepted socket');
    // The accepted application socket is handed to TTunnelLocal.  This call
    // emits the first handshake and wakes TunnelDeferredExecute() above.
    port := consolelocal.OpenSocket(session, console, [toEcdhe], 1000,
      tunnelappsec, viewersock, viewerport, ['side', 'viewer']);
    CheckEqual(port, viewerport, 'OpenSocket port');
    Check(viewersock = nil, 'OpenSocket ownership');
    worker.WaitFinished(5000);
    CheckEqual(agentlocal.Port, backendport, 'backend local port');
    CheckEqual(agentlocal.RemotePort, viewerport, 'backend remote port');
    CheckEqual(consolelocal.Port, viewerport, 'viewer local port');
    CheckEqual(consolelocal.RemotePort, backendport, 'viewer remote port');
    Check(agentlocal.Encrypted, 'backend encrypted');
    Check(consolelocal.Encrypted, 'viewer encrypted');
    // The agent Open(host:port) has now connected to our fake VNC listener.
    // Accept it and reproduce the RFB behavior where the VNC server speaks
    // first.  Do this BEFORE TunnelCommit(): pending sessions must already route
    // handshake and early data, otherwise real VNC can deadlock here.
    nr := backendlisten.Accept(backendsock, backendaddr, {async=}false);
    CheckUtf8(nr = nrOk, 'backend accept=%', [_NR[nr]]);
    serverbanner := 'RFB 003.008'#10;
    nr := backendsock.SendAll(pointer(serverbanner), length(serverbanner));
    CheckUtf8(nr = nrOk, 'backend banner send=%', [_NR[nr]]);
    nr := viewerclient.RecvWait(1000, received);
    CheckUtf8(nr = nrOk, 'viewer banner recv=%', [_NR[nr]]);
    CheckBlocks(log, serverbanner, received, 10);
    Check(agent.TunnelCommit(session), 'deferred agent commit');
    Check(console.TunnelCommit(session), 'deferred console commit');
    // Then validate the opposite direction like the viewer's RFB reply.
    clienthello := 'RFB 003.008'#10;
    nr := viewerclient.SendAll(pointer(clienthello), length(clienthello));
    CheckUtf8(nr = nrOk, 'viewer hello send=%', [_NR[nr]]);
    nr := backendsock.RecvWait(1000, received);
    CheckUtf8(nr = nrOk, 'backend hello recv=%', [_NR[nr]]);
    CheckBlocks(log, clienthello, received, 11);
    Check(agentlocal.Thread.Processing, 'backend processing');
    Check(consolelocal.Thread.Processing, 'viewer processing');
    Check(agentlocal.BytesIn <> 0, 'backend bytes in');
    Check(agentlocal.BytesOut <> 0, 'backend bytes out');
    CheckEqual(agentlocal.BytesIn, consolelocal.BytesOut, 'deferred bytes1');
    CheckEqual(agentlocal.BytesOut, consolelocal.BytesIn, 'deferred bytes2');
  finally
    if viewerclient <> nil then
      viewerclient.ShutdownAndClose(true);
    if backendsock <> nil then
      backendsock.ShutdownAndClose(true);
    if viewersock <> nil then
      viewersock.ShutdownAndClose(true);
    agentlocal.ClosePort;
    consolelocal.ClosePort;
    if viewerlisten <> nil then
      viewerlisten.ShutdownAndClose(true);
    if backendlisten <> nil then
      backendlisten.ShutdownAndClose(true);
    worker.Free;
    agentcallback := nil;
    consolecallback := nil;
  end;
end;

const
  AGENT_COUNT = 7;
  CONSOLE_COUNT = 4;

procedure TNetworkProtocols.TunnelRelay(relay: TTunnelRelay;
  const agent: array of ITunnelAgent; const console: array of ITunnelConsole;
  packets: integer);
var
  log: ISynLog;
  a: ITunnelAgent;
  session: array of TTunnelSession;
  worker: array of TLoggedWorkThread; // as multi-threaded as possible
  agentcallback, consolecallback: array of ITunnelTransmit;
  agentlocal, consolelocal: array of TTunnelLocal;
  sess: TTunnelSession;
  i, j, c: PtrInt;
  local: TNetPort;

  procedure CheckRelayInfo;
  var
    i, j, k, expected, sid, count: integer;
    ai, ci: TVariantDynArray;
    list: variant;
    d, a: PDocVariantData;
    seen: array[0 .. AGENT_COUNT - 1] of boolean;
  begin
    // validate agent-side TTunnelList.GetAllInfo()
    ai := relay.AgentsInfo;
    CheckEqual(length(ai), AGENT_COUNT, 'AgentsInfo count');
    FillCharFast(seen, SizeOf(seen), 0);
    for i := 0 to high(ai) do
    begin
      d := _Safe(ai[i]);
      if not Check(d^.IsObject, 'AgentsInfo object') then
        continue;
      sid := 0;
      if not Check(d^.GetAsInteger('session', sid), 'AgentsInfo session') then
        continue;
      j := IntegerScanIndex(pointer(session), length(session), sid);
      if not CheckUtf8(j >= 0, 'AgentsInfo unknown session=% info=%',
          [sid, ai[i]]) then
        continue;
      Check(not seen[j], 'AgentsInfo duplicate session');
      seen[j] := true;
    end;
    for i := 0 to high(seen) do
      Check(seen[i], 'AgentsInfo missing session');
    // validate console-side TTunnelList.GetAllInfo()
    ci := relay.ConsolesInfo;
    CheckEqual(length(ci), length(console), 'ConsolesInfo count');
    for i := 0 to high(ci) do
    begin
      // sessions are distributed round-robin over console[]
      expected := 0;
      for j := 0 to high(session) do
        if j mod length(console) = i then
          inc(expected);
      d := _Safe(ci[i]);
      if not Check(d^.IsObject, 'ConsolesInfo object') then
        continue;
      count := -1;
      if Check(d^.GetAsInteger('count', count), 'ConsolesInfo count field') then
        CheckEqual(count, expected, 'console session count');
      VarClear(list);
      if not Check(d^.GetValueByPath('list', list), 'ConsolesInfo list') then
        continue;
     a := _Safe(list);
       if not Check(a^.IsArray, 'ConsolesInfo list array') then
        continue;
      CheckEqual(a^.Count, expected, 'ConsolesInfo list count');
      // validate that each listed session belongs to this console
      for k := 0 to a^.Count - 1 do
      begin
        sid := 0;
        if not Check(
            _Safe(a^.Values[k])^.GetAsInteger('session', sid),
            'console session') then
          continue;
        j := IntegerScanIndex(pointer(session), length(session), sid);
        if not CheckUtf8(j >= 0, 'console unknown session=% info=%',
            [sid, a^.Values[k]]) then
          continue;
        CheckEqual(j mod length(console), i, 'wrong console');
      end;
    end;
  end;

begin
  TSynLogTestLog.EnterLocal(log, self, 'TTunnelRelay');
  if CheckFailed(length(console) <> 0) then
    exit; // avoid division per zero in "i mod length(console)" below
  // emulate connection of AGENT_COUNT tunnels using several consoles
  // (see ITunnelOpen main comment about the typical TTunnelRelay steps)
  SetLength(agentcallback, AGENT_COUNT);
  SetLength(consolecallback, AGENT_COUNT);
  SetLength(agentlocal, AGENT_COUNT);
  SetLength(consolelocal, AGENT_COUNT);
  // 1) TTunnelLocal.Create() to have an ITunnelTransmit callback
  if Assigned(log) then
    log.Log(sllInfo, 'Tunnel: create % TTunnelLocal callbacks', [AGENT_COUNT], self);
  for i := 0 to AGENT_COUNT - 1 do
  begin
    agentlocal[i]   := TTunnelLocalClient.Create(TSynLog);
    consolelocal[i] := TTunnelLocalServer.Create(TSynLog);
    agentcallback[i]   := agentlocal[i];
    consolecallback[i] := consolelocal[i];
    check(Assigned(agentcallback[i]));
    check(Assigned(consolecallback[i]));
  end;
  // 2) ITunnelConsole/ITunnelAgent.TunnelPrepare/TunnelAccept
  if Assigned(log) then
    log.Log(sllInfo, 'Tunnel: ITunnelOpen.TunnelPrepare', self);
  SetLength(session, AGENT_COUNT);
  for i := 0 to AGENT_COUNT - 1 do
  begin
    c := i mod length(console); // round-robin of agents over consoles
    Check(c <= high(console));
    if i >= length(agent) then
      a := agent[0]
    else
      a := agent[i];
    if (i and 3) = 0 then // initiate from one endpoint or the other
    begin
      sess := console[c].TunnelPrepare(consolecallback[i]);
      check(a.TunnelAccept(sess, agentcallback[i]));
    end
    else
    begin
      sess := a.TunnelPrepare(agentcallback[i]);
      check(console[c].TunnelAccept(sess, consolecallback[i]));
    end;
    check(sess <> 0, 'session=0');
    for j := 0 to i - 1 do
      check(session[j] <> sess, 'unique session');
    session[i] := sess;
  end;
  if not CheckEqual(relay.ConsoleCount, length(console), 'ConsoleCount') then
    exit; // all console[] should be connected to the relay
  // 3) TTunnelLocal.Open() on the console and agent sides
  if Assigned(log) then
    log.Log(sllInfo, 'Tunnel: reciprocal Open() handshake', self);
  try
    SetLength(worker, AGENT_COUNT);
    for i := 0 to AGENT_COUNT - 1 do
    begin
      if i >= length(agent) then
        a := agent[0]
      else
        a := agent[i];
      worker[i] := TunnelBackgroundOpen(agentlocal[i], session[i], a, nil, nil);
      c := i mod length(console); // round-robin of agents over consoles
      local := consolelocal[i].Open(
        session[i], console[c], tunneloptions, 1000, tunnelappsec, cLocalhost,
        ['agentNumber', i]);
      check(local <> 0, 'local');
      checkEqual(local, consolelocal[i].Port);
    end;
    if Assigned(log) then
      log.Log(sllInfo, 'Tunnel: wait for background threads', self);
    for i := 0 to AGENT_COUNT - 1 do
    begin
      worker[i].WaitFinished(1000);
      CheckEqual(agentlocal[i].RemotePort, consolelocal[i].Port);
      CheckEqual(agentlocal[i].Port, consolelocal[i].RemotePort);
    end;
    // 5a) ITunnelOpen.TunnelCommit or TunnelRollback against Open() result
    if Assigned(log) then
      log.Log(sllInfo, 'Tunnel: all TunnelCommit()', self);
    for i := 0 to AGENT_COUNT - 1 do
    begin
      if i >= length(agent) then
        a := agent[0]
      else
        a := agent[i];
      Check(a.TunnelCommit(session[i]));
      c := i mod length(console); // round-robin of agents over consoles
      Check(console[c].TunnelCommit(session[i]));
    end;
    // validate GetAllInfo() twice to validate caching path
    CheckRelayInfo;
    CheckRelayInfo;
    // create two local sockets and let them play with each tunnel
    if Assigned(log) then
      log.Log(sllInfo, 'Tunnel: actual sockets relay on loopback', self);
    for i := 0 to AGENT_COUNT - 1 do
      TunnelSocket(log, agentlocal[i], consolelocal[i], packets);
  finally
    for i := 0 to AGENT_COUNT - 1 do
      worker[i].Free;
  end;
  // release internal references
  if Assigned(log) then
    log.Log(sllInfo, 'Tunnel: finalize agent/console references', self);
  // release SOA agents + consoles endpoints (emulated on stack)
  agentcallback := nil;
  consolecallback := nil;
end;

const
  WS_KEY = ''; // no encryption is needed at WebSockets level - Tunnel ecdhe

procedure TNetworkProtocols.Tunnel;
var
  clientcert, servercert: ICryptCert;
  bak: TSynLogLevels;
  relay: TTunnelRelay;
  i: PtrInt;
  agent: array of ITunnelAgent;     // single instance (sicShared mode)
  console: array of ITunnelConsole; // one per console (sicPerSession)
  restserver: TRestServerFullMemory;
  httpserver: TRestHttpServer;
  agentclient, consoleclient: array of TRestHttpClientWebsockets;
begin
  // 1. validate TTunnelLocal and all its handshaking options
  bak := TSynLog.Family.Level;
  //TSynLog.Family.Level := LOG_VERBOSE; // for convenient LUTI debugging
  // plain tunnelling
  TunnelTest(nil, nil);
  TunnelDirect;
  // symmetric secret encrypted tunnelling
  tunneloptions := [toEncrypt];
  TunnelTest(nil, nil);
  TunnelDirect;
  // ECDHE encrypted tunnelling
  tunneloptions := [toEcdhe];
  TunnelTest(nil, nil);
  TunnelDirect;
  // tunnelling with mutual authentication
  tunneloptions := [];
  clientcert := Cert('syn-es256').Generate([cuDigitalSignature]);
  servercert := Cert('syn-es256').Generate([cuDigitalSignature]);
  TunnelTest(clientcert, servercert);
  // symmetric secret encrypted tunnelling with mutual authentication
  tunneloptions := [toEncrypt];
  TunnelTest(clientcert, servercert);
  // ECDHE encrypted tunnelling with mutual authentication
  tunneloptions := [toEcdhe];
  TunnelTest(clientcert, servercert);
  // options (e.g. encryption/ecdhe) are now considered validated
  tunneloptions := [];
  // 2. validate TTunnelRelay and its associated TTunnelAgent/TTunnelConsole
  SetLength(console, CONSOLE_COUNT); // several agents per console
  relay := TTunnelRelay.Create(TSynLog, {timeoutsecs=}120);
  try
    // 2.1. no SOA transmission first
    TSynLog.Add.Log(sllInfo, 'Tunnel: retrieve SOA endpoints', self);
    SetLength(agent, 1);
    Check(relay.Resolve(ITunnelAgent, agent[0]), 'sicShared agent');
    Check(Assigned(agent[0]));
    CheckEqual(relay.ConsoleCount, 0);
    for i := 0 to high(console) do
      Check(relay.Resolve(ITunnelConsole, console[i]), 'sicPerSession');
    TunnelRelay(relay, agent, console, {packets=}10);
    // same TCP topology as ssh -R / TISHelp: listener first, backend on demand
    tunnelappsec := 'mORMot demand-driven regression';
    TunnelDeferred(agent[0], console[0]);
    agent := nil;
    console := nil;
    // 2.2. setup a SOA WebSockets server as actual relay over WebSockets
    TSynLog.Add.Log(sllInfo, 'Tunnel: start WebSockets server', self);
    restserver := TRestServerFullMemory.CreateWithOwnModel(
      [], {withauth=}true, 'tun');
    try
      restserver.Options := restserver.Options +
        [rsoSessionInConnectionOpaque, // also validate some security options :)
         rsoPerConnectionNonce];
      // validate SetUser('User', 'password') below using SCRAM-MD5CRYPT
      //AuthUserDefaultPassword := '$1$3azHgidD$SrJPt7B.9rekpmwJwtON31';
      AuthUserDefaultPassword := ScramPersistedKey(mcfMd5Crypt, 'password', 'User');
      //AuthUserDefaultPassword := Sha256('saltpassword');
      restserver.Server.CreateMissingTables;
      AuthUserDefaultPassword := DEFAULT_HASH_SYNOPSE;
      restserver.ServiceDefine(relay.Agent, [ITunnelAgent]);
      restserver.ServiceContainer.InjectResolver([relay]);
      restserver.ServiceDefine(TTunnelconsole, [ITunnelConsole], sicPerSession);
      restserver.LogClass := TSynLog;
      WebSocketLog := TSynLog;
      httpserver := TRestHttpServer.Create('8888', [restserver], '+',
        WEBSOCKETS_DEFAULT_MODE, {threads=}2); // TunnelRelay() is sequential
      try
        httpserver.WebSocketsEnable('', WS_KEY, {WSjson=}false, [])^.
          SendDelay := 0; // disable frame gathering on the loopback
        // setup as many SOA clients over WebSockets as needed
        TSynLog.Add.Log(sllInfo, 'Tunnel: connect agentclient[]', self);
        SetLength(agentclient, AGENT_COUNT);
        SetLength(agent, AGENT_COUNT);
        for i := 0 to high(agentclient) do
        begin
          agentclient[i] := TRestHttpClientWebsockets.CreateWithOwnModel(
            'localhost', '8888', 'tun');
          agentclient[i].WebSocketsUpgrade(WS_KEY, false, []);
          check(agentclient[i].SetUser('User', 'password'), 'setuser1');
          agentclient[i].ServiceDefine(ITunnelAgent, sicShared);
          agentclient[i].Resolve(ITunnelAgent, agent[i]);
        end;
        TSynLog.Add.Log(sllInfo, 'Tunnel: connect consoleclient[]', self);
        SetLength(consoleclient, CONSOLE_COUNT);
        SetLength(console, CONSOLE_COUNT);
        for i := 0 to high(consoleclient) do
        begin
          consoleclient[i] := TRestHttpClientWebsockets.CreateWithOwnModel(
            'localhost', '8888', 'tun');
          consoleclient[i].WebSocketsUpgrade(WS_KEY, false, []);
          check(consoleclient[i].SetUser('User', 'password'), 'setuser2');
          consoleclient[i].ServiceDefine(ITunnelConsole, sicPerSession);
          consoleclient[i].Resolve(ITunnelConsole, console[i]);
        end;
        TSynLog.Add.Log(sllInfo, 'Tunnel: call TunnelRelay', self);
        TunnelRelay(relay, agent, console, {packets=}5);
        // repeat through actual SOA callbacks over WebSockets, where the
        // handshake event is raised from the WebSocket callback thread
        TunnelDeferred(agent[0], console[0]);
      finally
        agent := nil; // keep refcount clean
        console := nil;
        ObjArrayClear(consoleclient);
        ObjArrayClear(agentclient);
        httpserver.Free;
      end;
    finally
      restserver.Free;
    end;
  finally
    TSynLog.Add.Log(sllInfo, 'Tunnel: eventual TTunnelRelay.Free', self);
    relay.Free;
  end;
  // 3. cleanup
  TSynLog.Family.Level := bak;
end;

procedure TNetworkProtocols.IPAddresses;
var
  i, n, n2: PtrInt;
  srv, cli: TNetSocket;
  addr, frame, remote: TNetAddr;
  ifindex, sendindex: integer;
  ip4: cardinal;
  s: ShortString;
  txt, uri: RawUtf8;
  ip: TNetIP6;
  sn: TIp4SubNet;
  sub: TIp4SubNets;
  bin, bin2: RawByteString;
  timer: TPrecisionTimer;

  procedure TestIP6(const expected: ShortString);
  var
    ip2, ip3: TNetIP6;
  begin
    IP6Short(@ip, s);
    CheckEqualShort(s, expected);
    AppendShortChar(#0, @s);
    Check(not IsHostName(@s[1]));
    Check(not IsDnsName(@s[1]));
    RandomGuid(ip2.guid);
    Check(not IsEqual(ip.b, ip2.b));
    IP6Text(@ip2, txt);
    Check(txt <> '');
    FillZero(ip3.b);
    Check(not IsEqual(ip3.b, ip2.b));
    Check(ToIP6(txt, ip3));
    Check(IsEqual(ip3.b, ip2.b));
    FillZero(ip3.b);
    Check(ToIP6(Join(['[', txt, ']']), ip3));
    Check(IsEqual(ip3.b, ip2.b));
    Check(NetIsIP6(@s[1], @ip2));
    Check(NetIsIP6(@s[1]));
    Check(IsEqual(ip.b, ip2.b));
    IP6Text(@ip, txt);
    if (txt = '') or
       (txt = '127.0.0.1') then
      exit;
    Check(not IsHostName(pointer(txt)));
    Check(not IsDnsName(pointer(txt)));
    FillZero(ip2.b);
    Check(not IsEqual(ip.b, ip2.b));
    Check(not IsEqual(ip3.b, ip2.b));
    Check(ToIP6(txt, ip2));
    Check(IsEqual(ip.b, ip2.b));
    Check(NetIsIP6(pointer(txt)));
  end;

  procedure TestIpAddr;
  var
    a: TIpAddr;
    net: TIpSubNet;
    ip6, saved: TNetIP6;
    socketaddr: TNetAddr;

    procedure Invalid(const Text: RawUtf8);
    begin
      Check(not IpAddrFromText(Text, a, {strict=}true));
      Check(a.Family = nfUnknown);
    end;

    procedure Match(const Text: RawUtf8; Expected: boolean);
    begin
      if Check(IpAddrFromText(Text, a, {strict=}true)) then
        CheckUtf8(IpSubNetMatch(net, a) = Expected, Text);
    end;

  begin
    Check(IpAddrFromText('192.0.2.1', a, {strict=}true));
    Check(a.Family = nfIP4);
    CheckEqual(a.Ip4, ToIP4('192.0.2.1'));
    Check(not IpAddrIsLoopback(a));
    Check(IpAddrFromText('127.9.8.7', a, {strict=}true));
    Check(IpAddrIsLoopback(a));
    Check(IpAddrFromText('0.0.0.0', a, {strict=}true));
    CheckEqual(a.Ip4, 0);
    Check(IpAddrFromText('255.255.255.255', a, {strict=}true));
    CheckEqual(a.Ip4, cAnyHost32);
    Check(IpAddrFromText('192.0.2.1/24', a)); // legacy permissive decoding
    Check(IpAddrFromText('[::1]', a));
    Check(a.Family = nfIP6);
    Check(IpAddrIsLoopback(a));
    Check(IpAddrFromText('::1', a, {strict=}true));
    Check(IpAddrIsLoopback(a));
    Check(IpAddrFromText('::', a, {strict=}true));
    Check(not IpAddrIsLoopback(a));
    Check(IpAddrFromText('::ffff:192.0.2.1', a, {strict=}true));
    Check(a.Family = nfIP6);
    Check(not IpAddrIsLoopback(a));
    Invalid('');
    Invalid('192.0.02.1');
    Invalid('192.0.2.256');
    Invalid('192.0.2');
    Invalid('192.0.2.1.1');
    Invalid('192.0.2.1 ');
    Invalid('192.0.2.1'#0'junk');
    Invalid('192.0.2.1/24');
    Invalid('192.0.2.1:80');
    Invalid('192.0.2.1,192.0.2.2');
    Invalid('192.0. 2.1');
    Invalid('example.com');
    Invalid('[::1]');
    Invalid('[::1]:80');
    Invalid('::1%lo');
    Invalid('::1'#0'junk');
    Invalid('::ffff:192.0.02.1');
    Invalid('2001:::1');
    // parse bounded slices of a larger header buffer, not temporary strings
    Check(IpAddrFromBuffer('192.0.2.1, 10.0.0.1', 9, a));
    Check(a.Family = nfIP4);
    CheckEqual(a.Ip4, ToIP4('192.0.2.1'));
    Check(IpAddrFromBuffer('::ffff:192.0.2.1, next', 16, a));
    Check(a.Family = nfIP6);
    Check(ToIP6('::ffff:192.0.2.1', ip6));
    Check(IsEqual(a.Ip6.b, ip6.b));
    Check(IpAddrFromBuffer('::1, next', 3, a));
    Check(IpAddrIsLoopback(a));
    Check(not IpAddrFromBuffer('192.0.2.1, next', 10, a));
    Check(a.Family = nfUnknown);
    Check(not IpAddrFromBuffer('::1'#0'junk', 8, a));
    Check(a.Family = nfUnknown);
    Check(not IpAddrFromBuffer(nil, 9, a));
    Check(a.Family = nfUnknown);
    Check(IpSubNetFromText('192.0.2.129/25', net));
    CheckEqual(net.Prefix, 25);
    Match('192.0.2.128', true);
    Match('192.0.2.255', true);
    Match('192.0.2.127', false);
    Match('::ffff:192.0.2.129', false);
    Check(IpSubNetFromText('2001:db8:0:1:abcd::1/65', net));
    CheckEqual(net.Prefix, 65);
    Match('2001:db8:0:1:8000::', true);
    Match('2001:db8:0:1:ffff::', true);
    Match('2001:db8:0:1:7fff::', false);
    Match('192.0.2.1', false);
    Check(IpSubNetFromText('2001:db8::1', net));
    CheckEqual(net.Prefix, 128);
    Match('2001:db8::1', true);
    Match('2001:db8::2', false);
    Check(IpSubNetFromText('0.0.0.0/0', net));
    Match('192.0.2.1', true);
    Match('::1', false);
    Check(IpSubNetFromText('::/0', net));
    Match('2001:db8::1', true);
    Match('192.0.2.1', false);
    Check(not IpSubNetFromText('192.0.2.1/33', net));
    Check(net.Family = nfUnknown);
    Check(not IpSubNetFromText('::/129', net));
    Check(not IpSubNetFromText('::/64junk', net));
    Check(not IpSubNetFromText('::/', net));
    Check(not IpSubNetFromText('::/64/1', net));
    Check(ToIP6('2001:db8::1234', saved));
    socketaddr.Clear;
    Check(socketaddr.SetIP6Port(saved, 80) = nrOk);
    Check(socketaddr.IP6(ip6));
    Check(IsEqual(ip6.b, saved.b));
    Check(socketaddr.SetIP4Port(cLocalhost32, 80) = nrOk);
    Check(not socketaddr.IP6(ip6));
    Check(IsEqual(ip6.b, saved.b), 'non-IPv6 leaves output untouched');
  end;

begin
  CheckEqual(SizeOf(TNetIP4), 4);
  CheckEqual(SizeOf(TNetIP6), 16);
  CheckEqual(SizeOf(TNetAddr), SOCKADDR_SIZE);
  TestIpAddr;
  txt := '1.2.3.4';
  Check(IPToCardinal(txt, ip4));
  CheckEqual(ip4, $04030201);
  Check(IPToCardinalRaw('4.3.2.1', ip4));
  CheckEqual(ip4, $01020304);
  Check(IPToCardinalRaw('127.0.0.1', ip4));
  CheckEqual(ip4, cLocalhost32);
  txt := '127.0.0.1';
  Check(not IPToCardinal(txt, ip4));
  CheckEqual(ip4, 0);
  Check(IPToCardinalRaw('0127. 000. 000. 01', ip4));
  CheckEqual(ip4, cLocalhost32);
  Check(not IPToCardinalRaw('127.0.0.1.2', ip4));
  CheckEqual(ip4, 0);
  Check(not IPToCardinalRaw('127.0.00', ip4));
  CheckEqual(ip4, 0);
  Check(not IPToCardinalRaw('1..3.4', ip4));
  Check(not IPToCardinalRaw('.2.3.4', ip4));
  Check(not IPToCardinalRaw('1.2.3.', ip4));
  Check(not IPToCardinalRaw('www.dev.example.com', ip4));
  Check(not IPToCardinalRaw('1.2.3.4.example.com', ip4));
  Check(not IPToCardinalRaw('4294967296.1.2.3', ip4));
  Check(not IPToCardinalRaw('18446744073709551616.1.2.3', ip4));
  // validate the receiving interface of UDP frames
  Check(NewSocket(cLocalhost, '0', nlUdp, {bind=}true,
    100, 100, 100, 0, srv, @addr) = nrOk, 'udp bind');
  Check(srv.GetName(addr) = nrOk, 'udp port');
  {$ifdef HAS_IP_PKTINFO}
  Check(srv.SetPacketInfo(true) = nrOk, 'pktinfo');
  {$else}
  Check(srv.SetPacketInfo(true) = nrNotImplemented, 'pktinfo');
  {$endif HAS_IP_PKTINFO}
  cli := addr.NewSocket(nlUdp);
  sendindex := 0; // first with no interface, then through the loopback
  for i := 1 to 2 do
  begin
    Check(cli.SendToIf(@addr, SizeOf(addr), addr, sendindex) = nrOk, 'sendto');
    FillCharFast(frame, SizeOf(frame), 0);
    CheckEqual(srv.RecvFromIf(@frame, SizeOf(frame), remote, ifindex),
      SizeOf(addr), 'recvfrom');
    Check(CompareMem(@frame, @addr, SizeOf(addr)), 'udp frame');
    {$ifdef HAS_IP_PKTINFO}
    Check(ifindex > 0, 'ifindex');
    {$else}
    CheckEqual(ifindex, 0, 'ifindex');
    {$endif HAS_IP_PKTINFO}
    sendindex := ifindex;
  end;
  cli.ShutdownAndClose({rdwr=}false);
  srv.ShutdownAndClose({rdwr=}true);
  FillZero(ip.b);
  Check(IsZero(ip.b));
  IP4Short(@ip, s);
  Check(s = '0.0.0.0');
  IP4Text(@ip, txt);
  CheckEqual(txt, '');
  TestIP6('::');
  IP6Text(@ip, txt);
  CheckEqual(txt, '');
  ip.b[15] := 1;
  TestIP6('::1');
  IP6Text(@ip, txt);
  CheckEqual(txt, '127.0.0.1', 'IPv6 loopback');
  ip.b[15] := 2;
  TestIP6('::2');
  ip.b[15] := 9;
  TestIP6('::9');
  ip.b[15] := 15;
  TestIP6('::f');
  ip.b[15] := 255;
  TestIP6('::ff');
  ip.b[0] := 1;
  TestIP6('100::ff');
  ip.b[15] := 1;
  TestIP6('100::1');
  ip.b[15] := 0;
  TestIP6('100::');
  ip.b[6] := $70;
  TestIP6('100:0:0:7000::');
  for i := 0 to 7 do
    ip.b[i] := i;
  IP6Text(@ip, txt);
  CheckEqual(txt, '1:203:405:607::');
  TestIP6('1:203:405:607::');
  for i := 8 to 15 do
    ip.b[i] := i;
  IP6Text(@ip, txt);
  CheckEqual(txt, '1:203:405:607:809:a0b:c0d:e0f');
  TestIP6('1:203:405:607:809:a0b:c0d:e0f');
  for i := 0 to 15 do
    ip.b[i] := i or $70;
  IP6Text(@ip, txt);
  CheckEqual(txt, '7071:7273:7475:7677:7879:7a7b:7c7d:7e7f');
  TestIP6('7071:7273:7475:7677:7879:7a7b:7c7d:7e7f');
  Check(mormot.core.text.HexToBin('200100B80A0B12F00000000000000001', PByte(@ip), 16));
  IP6Text(@ip, txt);
  CheckEqual(txt, '2001:b8:a0b:12f0::1');
  TestIP6('2001:b8:a0b:12f0::1');
  CheckEqual(IP4Netmask(1), $00000080);
  CheckEqual(IP4Netmask(8), $000000ff);
  CheckEqual(IP4Netmask(24), $00ffffff);
  CheckEqual(IP4Netmask(31), $feffffff);
  CheckEqual(IP4Netmask(32), $ffffffff);
  CheckEqual(IP4Netmask(0),  0, 'invalid prefix=0');
  CheckEqual(IP4Netmask(33), 0, 'invalid prefix=33');
  CheckEqual(IP4Prefix('128.0.0.0'), 1);
  CheckEqual(IP4Prefix('192.0.0.0'), 2);
  CheckEqual(IP4Prefix('254.0.0.0'), 7);
  CheckEqual(IP4Prefix('255.0.0.0'), 8);
  CheckEqual(IP4Prefix('255.128.0.0'), 9);
  CheckEqual(IP4Prefix('255.192.0.0'), 10);
  CheckEqual(IP4Prefix('255.254.0.0'), 15);
  CheckEqual(IP4Prefix('255.255.0.0'), 16);
  CheckEqual(IP4Prefix('255.255.128.0'), 17);
  CheckEqual(IP4Prefix('255.255.192.0'), 18);
  CheckEqual(IP4Prefix('255.255.254.0'), 23);
  CheckEqual(IP4Prefix('255.255.255.0'), 24);
  CheckEqual(IP4Prefix('255.255.255.128'), 25);
  CheckEqual(IP4Prefix('255.255.255.252'), 30);
  CheckEqual(IP4Prefix('255.255.255.254'), 31);
  CheckEqual(IP4Prefix('255.255.255.255'), 32);
  CheckEqual(IP4Prefix(''), 0, 'invalid netmask 1');
  CheckEqual(IP4Prefix('0.0.0.0'), 0, 'invalid netmask 2');
  CheckEqual(IP4Prefix('0.0.0.1'), 0, 'invalid netmask 3');
  CheckEqual(IP4Prefix('255.254.1.0'), 0, 'invalid netmask 4');
  CheckEqual(IP4Prefix('255.255.255.256'), 0, 'invalid netmask 5');
  CheckEqual(IP4Subnet('192.168.1.135', '255.255.255.0'), '192.168.1.0/24');
  Check(IP4Match('192.168.1.1',   '192.168.1.0/24'), 'match1');
  Check(IP4Match('192.168.1.135', '192.168.1.0/24'), 'match2');
  Check(IP4Match('192.168.1.250', '192.168.1.0/24'), 'match3');
  Check(not IP4Match('192.168.2.135', '192.168.1.0/24'), 'match4');
  Check(not IP4Match('191.168.1.250', '192.168.1.0/24'), 'match5');
  Check(not IP4Match('192.168.1',     '192.168.1.0/24'), 'match6');
  Check(not IP4Match('192.168.1.135', '192.168.1/24'),   'match7');
  Check(not IP4Match('192.168.1.135', '192.168.1.0/65'), 'match8');
  Check(not IP4Match('193.168.1.1',   '192.168.1.0/24'), 'match9');
  Check(IP4Match('192.168.1.250', '192.168.1.250'),     'match10');
  Check(not IP4Match('192.168.1.251', '192.168.1.250'), 'match11');
  Check(sn.From('1.2.3.4/24'));
  CheckEqualShort(sn.ToShort, '1.2.3.0/24');
  CheckEqual(sn.ToBroadCast, '1.2.3.255');
  Check(sn.Match('1.2.3.0'));
  Check(sn.Match('1.2.3.4'));
  Check(sn.Match('1.2.3.5'));
  Check(not sn.Match('1.2.4.5'));
  sub := TIp4SubNets.Create;
  try
    Check(sub.SubNet = nil);
    CheckEqual(sub.AfterAdd, 0);
    bin := sub.SaveToBinary;
    if CheckEqual(length(bin), 8) then
      CheckEqual(PInt64(bin)^, IP4SUBNET_MAGIC);
    Check(not sub.Match('190.16.1.1'));
    Check(not sub.Match('190.16.1.135'));
    Check(not sub.Match('190.16.1.250'));
    Check(not sub.Match('190.16.2.135'));
    Check(sub.Add('190.16.1.0/24'));
    Check(sub.SubNet <> nil);
    Check(sub.Match('190.16.1.1'));
    Check(sub.Match('190.16.1.135'));
    Check(sub.Match('190.16.1.250'));
    Check(not sub.Match('193.168.1.1'));
    Check(not sub.Match('190.16.2.135'));
    Check(not sub.Match('191.168.1.250'));
    CheckEqual(sub.AfterAdd, 1);
    bin := sub.SaveToBinary;
    sub.Clear;
    Check(sub.SubNet = nil);
    CheckEqual(sub.AfterAdd, 0);
    Check(sub.SubNet = nil);
    Check(not sub.Match('190.16.1.1'));
    Check(not sub.Match('190.16.1.135'));
    Check(not sub.Match('190.16.1.250'));
    CheckEqual(sub.LoadFromBinary(bin), 1, 'load1');
    Check(sub.SubNet <> nil);
    CheckEqual(sub.AfterAdd, 1);
    Check(sub.Match('190.16.1.1'));
    Check(sub.Match('190.16.1.135'));
    Check(sub.Match('190.16.1.250'));
    Check(not sub.Match('193.168.1.1'));
    sub.Clear;
    Check(sub.Add('190.16.40.0/21'));
    Check(sub.Match('190.16.43.1'));
    Check(sub.Match('190.16.44.1'));
    Check(sub.Match('190.16.45.1'));
    Check(not sub.Match('190.16.55.1'));
    Check(sub.Add('190.16.1.0/24'));
    Check(sub.Match('190.16.1.1'));
    Check(sub.Match('190.16.1.135'));
    Check(sub.Match('190.16.1.250'));
    Check(sub.Match('190.16.43.1'));
    Check(sub.Match('190.16.44.1'));
    Check(sub.Match('190.16.45.1'));
    Check(not sub.Match('190.16.55.1'));
    CheckEqual(sub.AfterAdd, 2);
    bin := sub.SaveToBinary;
    sub.Clear;
    Check(not sub.Match('190.16.43.1'));
    CheckEqual(sub.LoadFromBinary(bin), 2, 'load');
    CheckEqual(sub.AfterAdd, 2);
    Check(sub.Match('190.16.1.1'));
    Check(sub.Match('190.16.1.135'));
    Check(sub.Match('190.16.1.250'));
    Check(sub.Match('190.16.43.1'));
    Check(sub.Match('190.16.44.1'));
    Check(sub.Match('190.16.45.1'));
    Check(sub.SaveToBinary = bin, 'save');
    sub.Clear;
    CheckEqual(sub.AddFromText('# test'#10'190.16.40.0/21 # comment'#10 +
      '190.16.1.0/24'), 2);
    Check(sub.SaveToBinary = bin, 'loadtext');
    CheckEqual(sub.AfterAdd, 2);
    sub.Clear;
    Check(sub.Add('1.2.3.4'));
    Check(sub.Match('1.2.3.4'));
    Check(not sub.Match('1.2.3.5'));
    bin := sub.SaveToBinary;
    sub.Clear;
    CheckEqual(sub.AddFromText('1.2.3.4 ; comment'#10), 1);
    CheckEqual(sub.AfterAdd, 1);
    Check(sub.SaveToBinary = bin, 'loadtext');
    Check(sub.Match('1.2.3.4'));
    Check(not sub.Match('1.2.3.5'));
    //deleteFile('firehol.netset');
    txt := DownloadFile('https://raw.githubusercontent.com/firehol/blocklist-ipsets/' +
      'refs/heads/master/firehol_level1.netset', 'firehol.netset');
    if txt <> '' then
    begin
      Make(['file://', WorkDir, 'firehol.netset'], uri);
      CheckUtf8(DownloadFile(uri) = txt, uri);
      sub.Clear;
      timer.Start;
      n := sub.AddFromText(txt);
      NotifyTestSpeed('parse TIp4SubNets', n, length(txt), @timer);
      // typically 4491 subnets, 612,537,665 unique IPs, 19 unique subnets
      Check(n > 4000);
      CheckEqual(sub.AfterAdd, n);
      CheckUtf8(length(sub.SubNet) in [17 .. 20], 'sub=%', [length(sub.SubNet)]);
      Check(not sub.Match('1.2.3.4'));
      Check(not sub.Match('1.2.3.5'));
      Check(not sub.Match('192.168.1.1'), '192'); // only IsPublicIP() was added
      Check(not sub.Match('10.18.1.1'), '10');
      Check(not sub.Match(SYNOPSE_IP), 'synopse.info');
      // 223.254.0.0/16 as https://check.spamhaus.org/results/?query=SBL212803
      Check(sub.Match('223.254.0.1') ,'a0');
      Check(sub.Match('223.254.1.1'), 'b0');
      Check(sub.Match('223.254.200.129'), 'c0');
      CheckEqual(sub.AddFromText(txt), 0, 'twice');
      // e.g. 18 masks, 4471 subnets, 612.950.208 unique IPs: around 16M/s
      timer.Start;
      for i := 1 to 20000 do
        Check(not sub.Match($01010101), '1.1.1.1');
      NotifyTestSpeed('blacklist TIp4SubNets', 20000, 0, @timer);
      bin := sub.SaveToBinary;
      Check(length(bin) < length(txt), 'bin<txt'); // 18020 < 71138
      FileFromString(bin, WorkDir + 'firehol-bin.netset');
      // TSynAlgo.Compress: bin=18020 AlgoSynLZ=16598 AlgoDeflate=11923
      Check(IP4SubNetMatch(bin, '223.254.0.1') ,'a1');
      Check(IP4SubNetMatch(bin, '223.254.1.1'), 'b1');
      Check(IP4SubNetMatch(bin, '223.254.200.129'), 'c1');
      // IP4SubNetMatch() is actually not faster than sub.Match()
      timer.Start;
      for i := 1 to 20000 do
        Check(not IP4SubNetMatch(pointer(bin), $01010101), 'IP4SubNetMatch');
      NotifyTestSpeed('blacklist direct', 20000, 0, @timer);
      txt := DownloadFile('https://www.spamhaus.org/drop/drop.txt',
        'spamhaus.netset');
      if txt <> '' then
      begin
        Check(sub.AddFromText(txt) < 1000, 'spamhaus within firehol');
        sub.Clear;
        Check(not sub.Match('10.18.1.1'), '10');
        n2 := sub.AddFromText(txt);
        Check(n2 > 1000, 'spamhaus=1525');
        Check(not sub.Match(SYNOPSE_IP), 'cauterets.site');
        Check(sub.Match('223.254.0.1') ,'a2'); // 223.254.0.0/16
        Check(sub.Match('223.254.1.1'), 'b2');
        Check(sub.Match('223.254.200.129'), 'c2');
        bin2 := sub.SaveToBinary;
        CheckEqual(sub.AddFromText(txt), 0, 'twice');
        CheckEqual(sub.SaveToBinary, bin2);
        sub.Clear;
        CheckEqual(sub.LoadFrom(txt), n2, 'loadtxt');
        Check(sub.SaveToBinary = bin2, 'savebin');
      end;
      CheckEqual(sub.LoadFrom(bin), n, 'loadfrom');
      Check(sub.SaveToBinary = bin, 'savebin');
      Check(sub.Match('223.254.0.1') ,'a3'); // 223.254.0.0/16
      Check(sub.Match('223.254.1.1'), 'b3');
      Check(sub.Match('223.254.200.129'), 'c3');
    end;
  finally
    sub.Free;
  end;
end;

const
  HTTP_TIMEOUT = 30000;

type
  THttpPeerCacheHook = class(THttpPeerCache); // to test protected methods
  THttpPeerCryptHook = class(THttpPeerCrypt);

function TNetworkProtocols.OnPeerCacheDirect(var aUri: TUri;
  var aHeader: RawUtf8; var aOptions: THttpRequestExtendedOptions): integer;
begin
  // ext parameters only for the first resource
  CheckUtf8((aUri.Address = '0') = aOptions.TLS.IgnoreCertificateErrors, aUri.Address);
  if aOptions.TLS.IgnoreCertificateErrors then
    CheckEqual(aOptions.TLS.PrivatePassword, 'password')
  else
    CheckEqual(aOptions.TLS.PrivatePassword, '');
  // it is time to setup our custom parameters, needed e.g. with https
  aOptions.TLS.IgnoreCertificateErrors := true;
  // continue
  result := HTTP_SUCCESS;
end;

function FakeGif(const Url: RawUtf8): RawByteString;
begin // not a true GIF, but enough for GetMimeContentType()
  result := Join(['GIF89a', Url]);
end;

function TNetworkProtocols.OnPeerCacheRequest(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  // a local web server is safer and less error-prone than an Internet resource
  result := HTTP_SUCCESS;
  Ctxt.OutContent := FakeGif(Ctxt.Url);
  Ctxt.OutContentType := 'image/gif';
  Check(Assigned(peercachedirect));
  CheckEqual(peercachedirect.HttpServer.CurrentProcess, 1, 'hpcState');
  Check(gasProcessing in peercachedirect.State, 'hpcStateRequest');
end;

procedure TNetworkProtocols.RunPeerCacheDirect(Sender: TObject);
var
  hpc: THttpPeerCacheHook absolute Sender;
  msg2: THttpPeerCacheMessage;
  dUri, dBearer, dTok, dAddr, ctyp, params, url, gif, hash: RawUtf8;
  cache: TFileName;
  i: PtrInt;
  status, len: integer;
  res: THttpPeerCryptMessageDecode;
  hcs: THttpClientSocket;
  decoded: TUri;
  tls: TNetTlsContext;
  popt: PHttpRequestExtendedOptions;
  localserver: THttpServer;

  procedure WaitNotProcessing(const Context: string);
  var
    endtix: Int64; // ms resolution
  begin
    if not (gasProcessing in hpc.State) then
    begin
      Check(true, Context); // most common case
      exit;
    end;
    endtix := GetTickCount64 + 500; // never wait forever
    repeat
      SleepHiRes(10); // let the HTTP thread finalize its course
    until (not (gasProcessing in hpc.State)) or
          (GetTickCount64 > endtix);
    CheckUtf8(not (gasProcessing in hpc.State),
      '%=%', [Context, ToText(hpc.State)]);
  end;

begin
  hcs := nil;
  localserver := THttpServer.Create('8889', nil, nil, 'local', 2);
  try
    peercachedirect := hpc;
    Check(hpc.State = [], 'hpcState1');
    localserver.OnRequest := OnPeerCacheRequest; // return the URL
    localserver.WaitStarted; // ensure :8889 is bound
    hpc.OnDirectOptions := OnPeerCacheDirect;
    try
      // validate all resources
      popt := @peercacheopt;
      for i := 0 to 2 do
      begin
        // test according to local cache status
        url := '/' + SmallUInt32Utf8[i];
        gif := FakeGif(url);
        CheckEqual(GetMimeContentType(gif), 'image/gif');
        hash := Sha256(gif);
        cache := MakeString([hpc.TempFilesPath, '02', hash, '.cache']);
        DeleteFile(cache);
        // compute the direct proxy URI and bearer
        Check(hpc.Settings.HttpDirectUri('secret', 'http://127.0.0.1:8889' + url,
          hash, dUri, dBearer, false, false, popt));
        popt := nil; // ext parameters only for the first
        Check(PosEx(':8008', dUri) <> 0, ':8008');
        Check(dBearer <> '', 'dBearer');
        Check(IdemPChar(pointer(dBearer), HEADER_BEARER_UPPER));
        Check(decoded.From(dUri), 'decoded');
        // decode dBearer
        dTok := '';
        Check(FindNameValue(PAnsiChar(pointer(dBearer)),
                HEADER_BEARER_UPPER, dTok), 'dTok');
        params := '';
        FillCharFast(msg2, SizeOf(msg2), 0);
        res := hpc.BearerDecode(dTok, pcfBearerDirect, msg2, @params);
        if i = 0 then
          Check(params <> '', 'params')
        else
          CheckEqual(params, '');
        Check(res = mdOk, 'directDecode');
        Check(msg2.Kind = pcfBearerDirect, 'directKind');
        // first GET request to download from reference website
        if hcs = nil then
        begin
          InitNetTlsContext(tls);
          tls.IgnoreCertificateErrors := true;
          hcs := THttpClientSocket.OpenUri(dUri, dAddr, '', 10000, @tls);
          hcs.OnLog := TSynLog.DoLog;
          CheckEqual(dAddr, decoded.Address);
        end;
        status := hcs.Get(decoded.Address, HTTP_TIMEOUT, dBearer);
        CheckEqual(status, HTTP_SUCCESS);
        CheckEqual(Sha256(hcs.Content), hash);
        CheckEqual(HashFileSha256(cache), hash);
        ctyp := hcs.ContentType;
        CheckEqual(ctyp, 'image/gif');
        len := hcs.ContentLength;
        CheckUtf8(PosEx('Repr-Digest: sha-256=:', hcs.Headers) <> 0, hcs.Headers);
        WaitNotProcessing('hpcState2');
        // GET twice to retrieve from cache
        status := hcs.Get(decoded.Address, HTTP_TIMEOUT, dBearer);
        CheckEqual(status, HTTP_SUCCESS);
        CheckEqual(hcs.ContentLength, len);
        CheckEqual(hcs.ContentType, ctyp);
        CheckEqual(Sha256(hcs.Content), hash);
        WaitNotProcessing('hpcState3');
        // HEAD should work with cache
        status := hcs.Head(decoded.Address, HTTP_TIMEOUT, dBearer);
        CheckEqual(status, HTTP_SUCCESS);
        CheckEqual(hcs.ContentLength, len);
        CheckEqual(hcs.ContentType, ctyp);
        CheckUtf8(PosEx('Repr-Digest: sha-256=:', hcs.Headers) <> 0, hcs.Headers);
        WaitNotProcessing('hpcState4');
        // prepare local requests on cache in pcfBearer mode (like a peer)
        hpc.MessageInit(pcfBearer, 0, msg2);
        CheckEqual(msg2.IP4, hpc.IP4);
        Check(msg2.Hash.Algo = low(THashAlgo), 'hfMD5');
        hpc.MessageEncodeBearer(msg2, dTok);
        Check(dTok <> dBearer);
        // GET on cache in pcfBearer mode
        status := hcs.Get('dummy', HTTP_TIMEOUT, dTok);
        CheckEqual(status, HTTP_NOTFOUND, 'no hash');
        msg2.Hash.Algo := hfSHA256;
        Check(Sha256StringToDigest(hash, msg2.Hash.Bin.Lo), 'sha');
        hpc.MessageEncodeBearer(msg2, dTok);
        status := hcs.Get('dummy', HTTP_TIMEOUT, dTok);
        CheckEqual(status, HTTP_SUCCESS);
        CheckEqual(hcs.ContentLength, len);
        CheckEqual(hcs.ContentType, ctyp, 'ctyp from cached content');
        CheckEqual(Sha256(hcs.Content), hash);
        WaitNotProcessing('hpcState5');
        // HEAD on cache in pcfBearer mode
        status := hcs.Head('dummies', HTTP_TIMEOUT, dtok);
        CheckEqual(status, HTTP_SUCCESS);
        CheckEqual(hcs.ContentLength, len);
        CheckEqual(hcs.ContentType, '');
        WaitNotProcessing('hpcState6');
        // HEAD should work without cache and call directly the http server
        Check(DeleteFile(cache));
        status := hcs.Head(decoded.Address, HTTP_TIMEOUT, dBearer);
        CheckEqual(status, HTTP_SUCCESS);
        CheckEqual(hcs.ContentLength, len);
        CheckEqual(hcs.ContentType, ctyp);
        WaitNotProcessing('hpcState7');
      end;
    finally
      hcs.Free;
    end;
  finally
    WaitNotProcessing('hpcStateFinal');
    localserver.Free;
    peercachedirect := nil;
    hpc.Settings.Free;
    hpc.Free;
  end;
end;

function MsgToText(const msg: THttpPeerCacheMessage): RawUtf8; // reference code
var
  algoext: PUtf8Char;
  algohex: string[SizeOf(msg.Hash.Bin.b) * 2];
  tmp: ShortString;
begin
  tmp[0] := #0;
  if msg.Kind > high(msg.Kind) then
    exit; // clearly invalid message
  algoext := nil;
  algohex[0] := #0;
  if not IsZero(msg.Hash.Bin.b) then // append e.g. 'xxxHexaHashxxx.sha256'
  begin
    BinToHexLower(@msg.Hash.Bin, @algohex[1], HASH_SIZE[msg.Hash.Algo]);
    algohex[0] := AnsiChar(HASH_SIZE[msg.Hash.Algo] * 2);
    algoext := pointer(HASH_EXT[msg.Hash.Algo]);
  end; // IsZero(Hash.Bin) = no hash known = no hash computed nor verified
  with msg do
    FormatShort('% #% % %% % % to % % % %Mb/s % %% siz=% con=% ',
      [ToText(Kind)^, PointerToHexShort(pointer(PtrUInt(Seq))),
       OS_INITIAL[Os.os], OsvToShort(Os)^, WinOsBuild(Os, ' '),
       MAK_TXT[Hardware], IP4ToShort(@IP4), IP4ToShort(@DestIP4),
       IP4ToShort(@MaskIP4), IP4ToShort(@BroadcastIP4), Speed,
       UnixTimeToFileShort(QWord(Timestamp) + UNIXTIME_MINIMAL),
       algohex, algoext, Size, Connections], tmp);
  AppendShortUuid(msg.Uuid, tmp);
  result := ShortStringToUtf8(tmp);
end;

procedure TNetworkProtocols.DoTNetTlsContext;
const
  PERSISTED: TNetTlsOptions = [toIgnoreCertificateErrors, toAllowDeprecatedTls,
    toDisableTls13, toClientAllowUnsafeRenegotation, toIgnoreNoRevocationCheck];
var
  tls, other: TNetTlsContext;
  opt: THttpRequestExtendedOptions;
  o: TNetTlsOption;
  v: TDocVariantData;
  options: TNetTlsOptions;
  params: RawUtf8;
begin
  InitNetTlsContext(tls);
  Check(tls.Options = []);
  tls.Enabled := true;
  for o := low(o) to high(o) do
  begin
    tls.Options := [o];
    Check(tls.Options = [o]);
    Check(tls.IgnoreCertificateErrors = (o = toIgnoreCertificateErrors));
    Check(tls.WithPeerInfo = (o = toWithPeerInfo));
    Check(tls.AllowDeprecatedTls = (o = toAllowDeprecatedTls));
    Check(tls.DisableTls13 = (o = toDisableTls13));
    Check(tls.ClientCertificateAuthentication = (o = toClientCertificateAuthentication));
    Check(tls.ClientCertificateOptional = (o = toClientCertificateOptional));
    Check(tls.ClientVerifyOnce = (o = toClientVerifyOnce));
    Check(tls.ClientAllowUnsafeRenegotation = (o = toClientAllowUnsafeRenegotation));
    Check(tls.ReleaseBuffers = (o = toReleaseBuffers));
    Check(tls.IgnoreNoRevocationCheck = (o = toIgnoreNoRevocationCheck));
    Check(tls.Enabled);
  end;
  tls.Options := [];
  Check(tls.Options = []);
  tls.IgnoreCertificateErrors := true;
  tls.WithPeerInfo := true;
  tls.AllowDeprecatedTls := true;
  tls.DisableTls13 := true;
  tls.ClientCertificateAuthentication := true;
  tls.ClientCertificateOptional := true;
  tls.ClientVerifyOnce := true;
  tls.ClientAllowUnsafeRenegotation := true;
  tls.ReleaseBuffers := true;
  tls.IgnoreNoRevocationCheck := true;
  options := [low(TNetTlsOption) .. high(TNetTlsOption)];
  Check(tls.Options = options);
  // do not reuse an established connection with a different revocation policy
  other := tls;
  tls.IgnoreCertificateErrors := false;
  other.IgnoreCertificateErrors := false;
  Check(SameNetTlsContext(tls, other));
  other.IgnoreNoRevocationCheck := false;
  Check(not SameNetTlsContext(tls, other));
  Check(not SameNetTlsContext(other, tls));
  tls.IgnoreCertificateErrors := true;
  ResetNetTlsContext(tls);
  Check(not tls.Enabled);
  Check(tls.Options = options);
  opt.Init;
  opt.TLS := tls;
  opt.TLS.Enabled := true;
  opt.TLS.CertificateFile := '/c';
  opt.TLS.CACertificatesFile := '/ca';
  opt.TLS.PrivateKeyFile := '/p';
  opt.ReceiveTimeoutMS := 4321;
  CheckEqual(VariantSaveJson(opt.ToDocVariant),
    '{"te":true,"ti":true,"ta":true,"td":true,"tu":true,"tn":true,' +
    '"cf":"/c","ca":"/ca","pf":"/p","tr":4321}');
  params := opt.ToUrlEncode('');
  CheckEqual(params,
    '?te=1&ti=1&ta=1&td=1&tu=1&tn=1&cf=%2Fc&ca=%2Fca&pf=%2Fp&tr=4321');
  Check(opt.InitFromUrl(copy(params, 2, MaxInt)), 'InitFromUrl');
  Check(opt.TLS.Enabled, 'TLS.Enabled');
  Check(opt.TLS.Options = PERSISTED, 'TLS.Options');
  CheckEqual(opt.ReceiveTimeoutMS, 4321);
  // loading individual keys should not clear omitted or non-persisted flags
  v.InitObject(['ti', false, 'td', false], JSON_FAST);
  LoadNetTlsContext(tls, v);
  Check(tls.Options = options - [toIgnoreCertificateErrors, toDisableTls13]);
  Check(tls.IgnoreNoRevocationCheck, 'missing tn preserves the flag');
  v.Clear;
  v.InitObject(['tn', false], JSON_FAST);
  LoadNetTlsContext(tls, v);
  Check(not tls.IgnoreNoRevocationCheck);
  Check(tls.Options = options - [toIgnoreCertificateErrors, toDisableTls13,
    toIgnoreNoRevocationCheck]);
  // tn is opt-in and does not interfere with the existing receive timeout tr
  opt.Init;
  Check(opt.InitFromUrl('tn=1&tr=4321'));
  Check(opt.TLS.IgnoreNoRevocationCheck);
  Check(not opt.TLS.IgnoreCertificateErrors);
  CheckEqual(opt.ReceiveTimeoutMS, 4321);
  CheckEqual(VariantSaveJson(opt.ToDocVariant), '{"tn":true,"tr":4321}');
  Check(opt.InitFromUrl('tn=0&tr=4321'));
  Check(not opt.TLS.IgnoreNoRevocationCheck);
  CheckEqual(VariantSaveJson(opt.ToDocVariant), '{"tr":4321}');
end;

procedure TNetworkProtocols._THttpPeerCache;
var
  hpc: THttpPeerCacheHook;
  hpc2: THttpPeerCryptHook; // another instance to validate remote decoding
  hps: THttpPeerCacheSettings;
  msg, msg2: THttpPeerCacheMessage;
  m, m2: RawUtf8;
  res: THttpPeerCryptMessageDecode;
  i, n, alter: integer;
  tmp: THttpPeerCacheMessageEncoded;
  dUri, dBearer, dTok, params, err: RawUtf8;
  mac: TMacAddress;
  decoded: TUri;
  timer: TPrecisionTimer;
begin
  CheckEqual(SizeOf(msg), 192);
  CheckEqual(SizeOf(THttpPeerCacheMessage), 192);
  CheckEqual(PEER_CACHE_MESSAGELEN, SizeOf(msg) + 4 + SizeOf(TAesBlock) * 3);
  CheckEqual(Base64uriToBinLength(PEER_CACHE_BEARERLEN), PEER_CACHE_MESSAGELEN);
  // validate THttpRequestExtendedOptions serialization
  peercacheopt.Init;
  Check(not peercacheopt.TLS.IgnoreCertificateErrors, 'tice1');
  Check(VarIsEmptyOrNull(peercacheopt.ToDocVariant), 'tdv1');
  CheckEqual(peercacheopt.ToUrlEncode('/root'), '/root');
  peercacheopt.TLS.IgnoreCertificateErrors := true;
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), '{"ti":true}');
  CheckEqual(peercacheopt.ToUrlEncode('/root'), '/root?ti=1');
  peercacheopt.Auth.Scheme := wraNegotiate;
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), '{"ti":true,"as":3}');
  CheckEqual(peercacheopt.ToUrlEncode('/root'), '/root?ti=1&as=3');
  peercacheopt.Init;
  Check(not peercacheopt.TLS.IgnoreCertificateErrors, '2');
  Check(VarIsEmptyOrNull(peercacheopt.ToDocVariant), 'tdv2');
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), 'null');
  Check(peercacheopt.InitFromUrl('ti=1&as=3'));
  Check(peercacheopt.TLS.IgnoreCertificateErrors, 'tice3');
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), '{"ti":true,"as":3}');
  Check(peercacheopt.InitFromUrl('ti=1'));
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), '{"ti":true}');
  Check(peercacheopt.TLS.IgnoreCertificateErrors);
  peercacheopt.TLS.PrivatePassword := 'password';
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), '{"ti":true}');
  Check(peercacheopt.InitFromUrl('pp=RGUUac6iP4Y&ti=1'));
  Check(peercacheopt.TLS.IgnoreCertificateErrors);
  CheckEqual(peercacheopt.TLS.PrivatePassword, '', 'missing pf');
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant), '{"ti":true}');
  peercacheopt.TLS.PrivateKeyFile := '/p/f';
  peercacheopt.TLS.PrivatePassword := 'password'; // also for OnPeerCacheDirect() below
  CheckEqual(VariantSaveJson(peercacheopt.ToDocVariant),
    '{"ti":true,"pf":"/p/f","pp":"Y7rINao7mcc"}');
  params := peercacheopt.ToUrlEncode('/root');
  CheckEqual(params, '/root?ti=1&pf=%2Fp%2Ff&pp=Y7rINao7mcc');
  peercacheopt.Init;
  CheckEqual(peercacheopt.TLS.PrivatePassword, '');
  Check(peercacheopt.InitFromUrl(params));
  CheckEqual(peercacheopt.TLS.PrivatePassword, 'password');
  peercacheopt.TLS.IgnoreCertificateErrors := true;
  params := '';
  // for further tests, use the dedicated "mORMot GET" (mget) sample
  hps := THttpPeerCacheSettings.Create;
  try
    hps.CacheTempPath := Executable.ProgramFilePath + 'peercachetemp';
    hps.CachePermPath := Executable.ProgramFilePath + 'peercacheperm';
    hps.CacheTempMinBytes := 100;
    hps.BroadCastDirectMinBytes := 10000; // broadcast for HTTP_LINK[1] only
    hps.Port := 8008; // don't use default 8099
    hps.Options := [pcoHttpDirect, pcoCacheTempNoCheckSize,
      pcoVerboseLog, pcoHttpReprDigest {}, pcoSelfSignedHttps{}];
    {$ifdef OSWINDOWS}
    if wsPrism in WindowsSpecs then
    begin
      hps.Options := hps.Options - [pcoSelfSignedHttps];
      AddConsole('Peer cache: HTTP instead of HTTPS on PRISM');
    end;
    {$endif OSWINDOWS}
    err := hps.GuessInterface(mac);
    if err <> '' then
    begin
      AddConsole('Skipped: %', [err]);
      exit;
    end;
    try
      hpc := THttpPeerCacheHook.Create(hps, 'secret'{,THttpAsyncServer});
      try
        hpc2 := THttpPeerCryptHook.Create('secret', nil, nil);
        try
          hpc2.fSettings := hps;
          hpc2.AfterSettings;
          FillCharFast(msg, SizeOf(msg2), 0);
          CheckEqual(msg.IP4, 0);
          hpc.MessageInit(pcfBearer, 0, msg);
          CheckEqual(msg.IP4, hpc.IP4);
          msg.Hash.Algo := hfSHA256;
          RandomBytes(@msg.Hash.Bin, HASH_SIZE[msg.Hash.Algo]);
          // validate UDP messages encoding/decoding
          timer.Start;
          n := 1000;
          for i := 1 to n do
          begin
            msg.Size := i;
            msg.Hash.Bin.i0 := i;
            hpc.MessageEncode(msg, tmp);
            res := hpc2.MessageDecode(@tmp, SizeOf(tmp), msg2);
            Check(res = mdOk, 'hpc2');
            CheckEqual(msg2.Size, i);
            Check(CompareMem(@msg, @msg2, SizeOf(msg)), 'hpc2mem');
          end;
          NotifyTestSpeed('messages', n * 2, n * 2 * SizeOf(msg), @timer);
          m := RawUtf8(ToText(msg));
          m2 := RawUtf8(ToText(msg2));
          CheckEqual(m, m2);
          CheckEqual(m, MsgToText(msg));
          // validate UDP messages alteration (quick CRC identification)
          timer.Start;
          n := 10000;
          for i := 1 to n do
          begin
            alter := Random32(SizeOf(tmp));
            inc(PByteArray(@tmp)[alter]); // should be detected at crc level
            res := hpc2.MessageDecode(@tmp, SizeOf(tmp), msg2);
            if CheckFailed(res = mdCrc, 'alt') then
              TestFailed('alt=%', [ToText(res)^]);
            dec(PByteArray(@tmp)[alter]); // restore
          end;
          NotifyTestSpeed('altered', n, n * SizeOf(msg), @timer);
          res := hpc.MessageDecode(@tmp, SizeOf(tmp), msg2);
          Check(res = mdOk, 'hpc');
          Check(CompareMem(@msg, @msg2, SizeOf(msg)));
          // validate the UDP client/server stack is running
          if hpc.Ping <> nil then // multiple VMs may ping - twice may fail
            Check(not fOwner.MultiThread, 'ping<>nil') // LUTI = not multithread
          else
            Check(true, 'ping=nil');
          // validate THttpPeerCrypt.HttpDirectUri request encoding/decoding
          Check(THttpPeerCrypt.HttpDirectUri('secret',
            'https://synopse.info/forum', ToText(msg.Hash), dUri, dBearer), 'direct');
          CheckEqual(dUri, '/https/synopse.info/forum');
          Check(THttpPeerCrypt.HttpDirectUriReconstruct(pointer(dUri), decoded), 'reconst');
          CheckEqual(decoded.URI, 'https://synopse.info/forum');
          Check(dBearer <> '', 'dBearer');
          FillCharFast(msg2, SizeOf(msg2), 0);
          Check(msg2.Hash.Algo <> hfSHA256);
          Check(not CompareMem(@msg.Hash.Bin, @msg2.Hash.Bin, HASH_SIZE[hfSHA256]));
          Check(not HashDigestEqual(@msg.Hash, @msg2.Hash), 'hde0');
          res := hpc2.BearerDecode(dBearer, pcfBearerDirect, msg2);
          Check(res = mdBParam, 'directB64');
          dTok := '';
          Check(FindNameValue(PAnsiChar(pointer(dBearer)), HEADER_BEARER_UPPER, dTok));
          FillCharFast(msg2, SizeOf(msg2), 0);
          res := hpc2.BearerDecode(dTok, pcfBearer, msg2);
          Check(res = mdBearer, 'directKo');
          FillCharFast(msg2, SizeOf(msg2), 0);
          res := hpc2.BearerDecode(dTok, pcfBearerDirect, msg2);
          Check(res = mdOk, 'directOk');
          Check(not CompareMem(@msg, @msg2, SizeOf(msg)), 'cm');
          Check(CompareMem(@msg.Hash.Bin, @msg2.Hash.Bin, HASH_SIZE[hfSHA256]));
          Check(HashDigestEqual(@msg.Hash, @msg2.Hash), 'hde1');
          Check(msg2.Kind = pcfBearerDirect);
          CheckEqual(msg2.Opaque, 7142701337754149600, 'Opaque');
          Check(msg2.Hash.Algo = hfSHA256);
          Check(CompareMem(@msg.Hash.Bin, @msg2.Hash.Bin, HASH_SIZE[hfSHA256]));
          Check(HashDigestEqual(@msg.Hash, @msg2.Hash), 'hde2');
          FillCharFast(msg2, SizeOf(msg2), 0);
          inc(dTok[10]);
          res := hpc2.BearerDecode(dTok, pcfBearer, msg2);
          Check(res in [mdCrc, mdB64], 'altered');
          Check(THttpPeerCrypt.HttpDirectUri('secret',
            'https://synopse.info:123/forum', ToText(msg.Hash), dUri, dBearer,
            {permanent=}true, @peercacheopt));
          CheckEqual(dUri, '/https/synopse.info_123/forum');
          Check(THttpPeerCrypt.HttpDirectUriReconstruct(pointer(dUri), decoded), 'reconst');
          CheckEqual(decoded.URI, 'https://synopse.info:123/forum');
          dTok := '';
          Check(FindNameValue(PAnsiChar(pointer(dBearer)), HEADER_BEARER_UPPER, dTok));
          FillCharFast(msg2, SizeOf(msg2), 0);
          Check(msg2.Kind = pcfPing);
          CheckEqual(params, '');
          res := hpc2.BearerDecode(dTok, pcfBearerDirectPermanent, msg2, @params);
          CheckEqual(params, 'ti=1&pf=%2Fp%2Ff&pp=NCpB3InJzms');
          Check(res = mdOk, 'directOkParams');
          Check(msg2.Kind = pcfBearerDirectPermanent);
        finally
          hpc2.Free;
        end;
        // validate pcoHttpDirect proxy mode with some constant web resources
        // in a background thread due to remote http://ictuswin.com access
        // (will also validate rfProgressiveStatic process of our web server)
        if hasinternet then // checked by above DNSAndLDAP method
        begin
          Run(RunPeerCacheDirect, hpc, 'peercachedirect', true, false, false);
          hpc := nil; // will be owned and freed by RunPeerCacheDirect from now on
          hps := nil;
        end;
      finally
        hpc.Free;
      end;
    except
      // exception here is likely to be port 8008 already used -> continue
    end;
  finally
    hps.Free;
  end;
end;

const
  HDR1: PUtf8Char = 'one: value'#13#10'cookie: name=value';
  HDR2: PUtf8Char = 'one: value'#13#10'cookie: name = value ';
  HDR3: PUtf8Char = 'cookie: name=value'#13#10 +
    'Cookie: name 1=value1; name 2 = value 2; name3=value3'#13#10 +
    'cookone: value'#13#10;
  HDR4: PUtf8Char = 'cookie: name=value'#10'toto: titi'#10#10 +
    'Cookie: name 1=value1; name 2 = value 2; name3=value3'#13#10 +
    'cookone: value'#13#10#13#10;

procedure TNetworkProtocols.HTTP;
const
  MODIFIED = 'If-Modified-Since: Thu, 01 Jan 1970 00:00:01 GMT';
var
  met: TUriMethod;
  s: RawUtf8;
  hc: THttpCookies;
  mvcsession: TMvcSessionSingle;
  cookiectx: TRestUriContext;
  U: TUri;
  h, v: PUtf8Char;
  l: PtrInt;
  dig: THashDigest;
  s32: TShort32;
  ctx: THttpRequestContext;
  dest: TRawByteStringBuffer;
  ms: TRawByteStringStream;
  req: THttpServerRequest;
  bak: boolean;

  procedure CheckGzipLimit;
  var
    enc: THttpSocketCompressRec;
    http: THttpRequestContext;
  begin
    CheckEqual(MaximumAllowedContentLengthDefault, 64 shl 20, 'maxContent');
    FillCharFast(http, SizeOf(http), 0);
    http.ResetZero;
    enc.Func := CompressGZip;
    enc.Name := 'gzip';
    http.ContentEncoding := @enc;
    http.Content := RawUtf8OfChar('x', 64);
    CompressGZip(http.Content, true);
    Check(length(http.Content) < 63, 'gzip<63');
    http.ContentMaxSize := 63; // small test, no costly allocation
    try
      try
        http.UncompressData;
        Check(false, 'gzip must respect the inflated size limit');
      except
        on E: ESizeOverflow do
          Check(true);
      end;
      http.ContentMaxSize := 64;
      http.UncompressData;
      CheckEqual(http.ContentLength, 64);
    finally
      http.Reset;
    end;
  end;

  procedure CheckFileStatus(const Headers: RawUtf8; Status: integer);
  var
    outheaders: RawUtf8;
  begin
    Check(FileHttp304NotModified(123, 1000, pointer(Headers), outheaders) =
      (Status = HTTP_NOTMODIFIED), 'file validators');
    req.InHeaders := Headers;
    CheckEqual(req.SetOutFile('remote', true, 123, 1000), Status,
      'remote validators');
  end;

  procedure CheckResponse(Code: integer; DefaultOk, InformationalOk: boolean);
  var
    status: integer;
  begin
    ctx.CommandUri := FormatUtf8('HTTP/1.1 % Test', [Code]);
    CheckUtf8(ctx.ParseResponse(status) = DefaultOk, ctx.CommandUri);
    if DefaultOk then
      CheckEqual(status, Code, ctx.CommandUri);
    status := 0;
    CheckUtf8(ctx.ParseResponse(status, {min=}100) = InformationalOk, ctx.CommandUri);
    if InformationalOk then
      CheckEqual(status, Code, ctx.CommandUri);
  end;

  procedure CheckBadLocation(const Location: RawUtf8);
  begin
    s := '/unchanged';
    CheckUtf8(not U.FromLocation(s, 'a', '80', false, Location), Location);
    CheckEqual(s, '/unchanged', Location);
    Check(U.UriScheme = usUndefined);
    CheckEqual(U.Server, '');
    CheckEqual(U.Address, '');
  end;

  procedure CheckLocation(const Base, Location, Expected: RawUtf8);
  begin
    s := Base;
    CheckUtf8(U.FromLocation(s, 'a', '80', false, Location), Location);
    CheckEqual(s, Expected, Location);
    CheckEqual(U.Address, copy(Expected, 2, MaxInt), Location);
    CheckEqual(U.URI, 'http://a' + Expected, Location);
    // detect an embedded #0 or damaged trailing terminator
    CheckEqual(StrLen(pointer(s)), length(s), Location);
    CheckEqual(PByteArray(s)[length(s)], 0, Location);
    CheckEqual(StrLen(pointer(U.Address)), length(U.Address), Location);
  end;

  procedure Check4;
  begin
    CheckEqual(NameTextBufferPair(hc.Cookies, 0), 'name');
    CheckEqual(ValueTextBufferPair(hc.Cookies, 0), 'value');
    CheckEqual(NameTextBufferPair(hc.Cookies, 1), 'name 1');
    CheckEqual(ValueTextBufferPair(hc.Cookies, 1), 'value1');
    CheckEqual(NameTextBufferPair(hc.Cookies, 2), 'name 2');
    CheckEqual(ValueTextBufferPair(hc.Cookies, 2), 'value 2');
    CheckEqual(NameTextBufferPair(hc.Cookies, 3), 'name3');
    CheckEqual(ValueTextBufferPair(hc.Cookies, 3), 'value3');
    {$ifdef HASINLINE}
    CheckEqual(hc.Cookie['name'], 'value');
    CheckEqual(hc.Cookie['name 1'], 'value1');
    CheckEqual(hc.Cookie['name 2'], 'value 2');
    CheckEqual(hc.Cookie['name3'], 'value3');
    {$else}
    CheckEqual(hc.GetCookie('name'), 'value');
    CheckEqual(hc.GetCookie('name 1'), 'value1');
    CheckEqual(hc.GetCookie('name 2'), 'value 2');
    CheckEqual(hc.GetCookie('name3'), 'value3');
    {$endif HASINLINE}
  end;

  procedure CheckCookieLookup(const Headers, Name, WireName, Expected: RawUtf8;
    Secured: boolean);
  var
    cookies: THttpCookies;
    c: PHttpCookie;
    p: PUtf8Char;
    value: RawUtf8;
    len: PtrInt;
  begin
    cookies.ParseServer(pointer(Headers));
    c := cookies.FindCookie(Name, Secured);
    value := 'stale';
    cookies.RetrieveCookie(Name, value, Secured);
    CheckEqual(value, Expected, Headers);
    CheckEqual(cookies.GetCookie(WireName), Expected, Headers);
    {$ifdef HASINLINE}
    CheckEqual(cookies.Cookie[WireName], Expected, Headers);
    {$endif HASINLINE}
    p := 'stale';
    len := CookieFromHeaders(pointer(Headers), WireName, p);
    CheckEqual(len, length(Expected), Headers);
    CheckEqual(CookieFromHeaders(pointer(Headers), WireName), Expected, Headers);
    if Expected = '' then
    begin
      Check(c = nil);
      Check(p = nil);
    end
    else
    begin
      Check(c <> nil);
      Check(p <> nil);
      if c <> nil then
      begin
        Check(c^.ValueStart = p); // both lookups are zero-copy
        CheckEqual(c^.ValueLen, length(Expected), Headers);
      end;
      if (p <> nil) and
         (len = length(Expected)) then
      begin
        FastSetString(value, p, len);
        CheckEqual(value, Expected, Headers);
      end;
    end;
  end;

  procedure CheckServerCookies;
  var
    server: TRestServerFullMemory;

    procedure CheckCookie(const Name, Value, Expected: RawUtf8;
      Options: TRestServerOptions);
    var
      ctxt: TRestServerUriContext;
      call: TRestUriParams;
    begin
      server.Options := Options;
      call.Init('api', 'GET', '', '');
      ctxt := TRestServerUriContext.Create;
      try
        ctxt.Prepare(server, call, mGET);
        ctxt.OutCookie[Name] := Value;
        CheckEqual(ctxt.OutSetCookie, Expected);
        ctxt.OutHeadFromCookie;
        if rsoCookieIncludeRootPath in Options then
          CheckEqual(call.OutHead, 'Set-Cookie: ' + Expected + '; Path=/')
        else
          CheckEqual(call.OutHead, 'Set-Cookie: ' + Expected);
      finally
        ctxt.Free;
      end;
    end;

  begin
    server := TRestServerFullMemory.CreateWithOwnModel([], false, 'api');
    try
      CheckCookie('__Host-sid', 'abc',
        '__Host-sid=abc; Path=/; HttpOnly; Secure', [rsoCookieSecure]);
      CheckCookie('sid', 'abc',
        '__Secure-sid=abc; Path=/api; HttpOnly; Secure', [rsoCookieSecure]);
      CheckCookie('__Secure-sid', 'abc',
        '__Secure-sid=abc; Path=/api; HttpOnly; Secure', [rsoCookieSecure]);
      CheckCookie('sid', 'abc', 'sid=abc; Path=/api; HttpOnly', []);
      CheckCookie('__Host-sid', 'abc', '__Host-sid=abc; Path=/; HttpOnly', []);
      CheckCookie('__Host-sid', 'abc; Path=/; HttpOnly; Secure',
        '__Host-sid=abc; Path=/; HttpOnly; Secure', [rsoCookieSecure]);
      CheckCookie('sid', 'abc; Path=/custom', 'sid=abc; Path=/custom', []);
      CheckCookie('__Host-sid', 'abc', '__Host-sid=abc; Path=/; Secure',
        [rsoCookieSecure, rsoCookieHttpOnlyFlagDisable]);
      CheckCookie('__Host-sid', COOKIE_EXPIRED,
        '__Host-sid=' + COOKIE_EXPIRED + '; Path=/; HttpOnly; Secure',
        [rsoCookieSecure]);
      CheckCookie('sid', 'abc', '__Secure-sid=abc; Path=/api; HttpOnly; Secure',
        [rsoCookieSecure, rsoCookieIncludeRootPath]);
      CheckCookie('__Host-sid', 'abc', '__Host-sid=abc; Path=/; HttpOnly; Secure',
        [rsoCookieSecure, rsoCookieIncludeRootPath]);
      CheckCookie('__Host-sid', 'abc; Path=/api', '__Host-sid=abc; Path=/api; Secure',
        [rsoCookieSecure, rsoCookieIncludeRootPath]);
    finally
      server.Free;
    end;
  end;

begin
  CheckGzipLimit;
  // validate method names and HTTP status codes or schemes
  Check(ToMethod('') = mNone);
  Check(ToMethod('toto') = mNone);
  Check(ToMethod('get') = mGET);
  Check(ToMethod('Patch') = mPATCH);
  Check(ToMethod('OPTIONS') = mOPTIONS);
  Check(not IsGet('get'));
  Check(IsGet('GET'));
  Check(not IsPost('Post'));
  Check(IsPost('POST'));
  for met := low(met) to high(met) do
  begin
    s := RawUtf8(ToText(met));
    Check(ToMethod(s) = met);
    LowerCaseSelf(s);
    Check(ToMethod(s) = met);
  end;
  Check(IsOptions('OPTIONS'));
  Check(not IsOptions('opTIONS'));
  Check(IsUrlFavIcon('/favicon.ico'));
  Check(not IsUrlFavIcon('/favicon.ice'));
  Check(not IsHttp('http:'));
  Check(IsHttp('https:'));
  Check(IsHttp('http://toto'));
  Check(IsHttp('https://titi'));
  Check(not IsHttp('c:\'));
  Check(not IsHttp('c:\toto'));
  Check(not IsHttp('file://toto'));
  CheckEqual(StatusCodeToText(100)^, 'Continue');
  CheckEqual(StatusCodeToText(200)^, 'OK');
  CheckEqual(StatusCodeToText(206)^, 'Partial Content');
  CheckEqual(StatusCodeToText(300)^, 'Multiple Choices');
  CheckEqual(StatusCodeToText(503)^, 'Service Unavailable');
  CheckEqual(StatusCodeToText(513)^, 'Invalid Request');
  CheckEqual(StatusCodeToText(514)^, 'Invalid Request');
  CheckEqual(StatusCodeToText(499)^, 'Invalid Request');
  CheckEqual(StatusCodeToText(666)^, 'Client Side Connection Error');
  // validate TUri data structure
  U.Clear;
  Check(U.UriScheme = usUndefined);
  CheckEqual(U.Uri, '');
  Check(U.From('toto.com'));
  CheckEqual(U.Uri, 'http://toto.com/');
  Check(U.UriScheme = usHttp);
  Check(not U.Https);
  Check(U.From('toto.com:123'));
  CheckEqual(U.Uri, 'http://toto.com:123/');
  Check(U.UriScheme = usHttp);
  Check(not U.Https);
  Check(U.From('https://toto.com:123/tata/titi'));
  CheckEqual(U.Uri, 'https://toto.com:123/tata/titi');
  Check(U.UriScheme = usHttps);
  Check(U.Https);
  CheckEqual(U.Address, 'tata/titi');
  Check(U.From('https://toto.com:123/tata/tutu:tete'));
  Check(U.UriScheme = usHttps);
  CheckEqual(U.Address, 'tata/tutu:tete');
  CheckEqual(U.Uri, 'https://toto.com:123/tata/tutu:tete');
  Check(not U.From('http://'));
  Check(not U.From('https://'));
  Check(not U.From('http:/'));
  Check(not U.From('https:/'));
  Check(not U.From('x:/'));
  Check(not U.From('server:/path'));
  Check(not U.From('server:'));
  Check(not U.From('http\://'));
  Check(not U.From('http://server:/path'));
  Check(U.From('server'));
  Check(U.From('server/path'));
  Check(U.From('server:80/path'));
  Check(U.From('https://server/path'));
  Check(U.From('http://user:password@server:port/address'));
  Check(not U.Https);
  CheckEqual(U.Uri, 'http://server:port/address');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'password');
  CheckEqual(U.Address, 'address');
  Check(U.From('https://user@server:port/address'));
  Check(U.Https);
  CheckEqual(U.Uri, 'https://server:port/address');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, '');
  Check(not U.From(''));
  Check(U.UriScheme = usUndefined);
  CheckEqual(U.Server, '');
  CheckEqual(U.Port, '');
  CheckEqual(U.Address, '');
  Check(U.From('toto.com/tata/tutu:tete'));
  Check(U.UriScheme = usHttp);
  CheckEqual(U.Uri, 'http://toto.com/tata/tutu:tete');
  CheckEqual(U.User, '');
  CheckEqual(U.Password, '');
  CheckEqual(U.URI, 'http://toto.com/tata/tutu:tete');
  Check(U.From('file://server/path/to%20image.jpg'));
  CheckEqual(U.Scheme, 'file');
  Check(U.UriScheme = usFile);
  CheckEqual(U.Server, 'server');
  CheckEqual(U.Address, 'path/to%20image.jpg');
  CheckEqual(U.Uri, 'file://server/path/to%20image.jpg');
  Check(U.From('file://server/c:\path\to'));
  CheckEqual(U.Scheme, 'file');
  CheckEqual(U.Server, 'server');
  CheckEqual(U.Address, 'c:\path\to');
  Check(U.From('file:////server/folder/data.xml'));
  CheckEqual(U.Scheme, 'file');
  CheckEqual(U.Server, 'server');
  CheckEqual(U.Address, 'folder/data.xml');
  Check(not U.From('file:///C:/DirA/DirB/With%20Spaces.txt'));
  CheckEqual(U.Scheme, 'file');
  CheckEqual(U.Server, '');
  CheckEqual(U.Address, 'C:/DirA/DirB/With%20Spaces.txt');
  Check(not U.From('FILE:///path/to%20image.jpg'), 'false if valid');
  CheckEqual(U.Scheme, 'FILE');
  Check(U.UriScheme = usFile);
  CheckEqual(U.Server, '');
  CheckEqual(U.User, '');
  CheckEqual(U.Password, '');
  CheckEqual(U.Address, 'path/to%20image.jpg');
  CheckEqual(U.Uri, 'file:///path/to%20image.jpg');
  Check(U.From('ftp://user:password@host:port/path'), 'ftp');
  CheckEqual(U.Scheme, 'ftp');
  Check(U.UriScheme = usFtp);
  CheckEqual(U.Server, 'host');
  CheckEqual(U.Port, 'port');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'password');
  CheckEqual(U.Address, 'path');
  CheckEqual(U.Uri, 'ftp://host:port/path');
  Check(U.From('ftpS://user:password@host/path'), 'ftps');
  CheckEqual(U.Scheme, 'ftpS');
  Check(U.UriScheme = usFtps);
  CheckEqual(U.Server, 'host');
  CheckEqual(U.Port, '989');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'password');
  CheckEqual(U.Address, 'path');
  CheckEqual(U.Uri, 'ftps://host/path');
  s := '?subject=This%20is%20the%20subject' +
       '&cc=someone_else@example.com&body=This%20is%20the%20body';
  Check(U.From('mailto://someone@example.com' + s));
  CheckEqual(U.Scheme, 'mailto');
  Check(U.UriScheme = usCustom);
  CheckEqual(U.Server, 'example.com');
  CheckEqual(U.Port, '');
  CheckEqual(U.User, 'someone');
  CheckEqual(U.Password, '');
  CheckEqual(U.Address, s);
  CheckEqual(U.Uri, 'mailto://example.com/' + s);
  Check(U.From('https://1.2.3.4:123/tata/tutu'));
  Check(U.UriScheme = usHttps);
  CheckEqual(U.Server, '1.2.3.4');
  CheckEqual(U.PortInt, 123);
  CheckEqual(U.Address, 'tata/tutu');
  CheckEqual(U.Uri, 'https://1.2.3.4:123/tata/tutu');
  Check(U.From('  https://localhost:123/tata/tutu  '));
  Check(U.UriScheme = usHttps);
  CheckEqual(U.Server, 'localhost');
  CheckEqual(U.PortInt, 123);
  CheckEqual(U.Address, 'tata/tutu');
  CheckEqual(U.Uri, 'https://localhost:123/tata/tutu');
  Check(U.From('https://[::1]:123/tata/tutu'));
  Check(U.UriScheme = usHttps);
  CheckEqual(U.Server, '[::1]');
  CheckEqual(U.PortInt, 123);
  CheckEqual(U.Address, 'tata/tutu');
  CheckEqual(U.Uri, 'https://[::1]:123/tata/tutu');
  Check(U.From('https://[ff02::1]:123/tata/tutu'));
  Check(U.UriScheme = usHttps);
  CheckEqual(U.Server, '[ff02::1]');
  CheckEqual(U.PortInt, 123);
  CheckEqual(U.Address, 'tata/tutu');
  CheckEqual(U.Uri, 'https://[ff02::1]:123/tata/tutu');
  Check(U.From('http://UniX:/path/to/socket.sock:/url/path'));
  Check(U.UriScheme = usHttp);
  CheckEqual(U.Server, '/path/to/socket.sock');
  CheckEqual(U.PortInt, 0);
  CheckEqual(U.Address, 'url/path');
  CheckEqual(U.Uri, 'http://unix:/path/to/socket.sock:/url/path');
  Check(U.From('https://cdn.example#fragment'));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.Address, '#fragment');
  CheckEqual(U.URI, 'https://cdn.example/#fragment');
  Check(U.From('https://cdn.example?x=1#fragment'));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.Address, '?x=1#fragment');
  Check(U.From('https://cdn.example:8443#fragment'));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.Port, '8443');
  CheckEqual(U.Address, '#fragment');
  Check(U.From('https://cdn.example:8443?x=1'));
  CheckEqual(U.Port, '8443');
  CheckEqual(U.Address, '?x=1');
  Check(U.From('https://cdn.example?email=a@b'));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.User, '');
  CheckEqual(U.Password, '');
  CheckEqual(U.Address, '?email=a@b');
  Check(U.From('https://cdn.example/file?email=a@b'));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.User, '');
  Check(U.From('https://user:pass@cdn.example?email=a@b'));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'pass');
  Check(U.From('  https://cdn.example  '));
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.URI, 'https://cdn.example/');
  s := 'https://good.example'#0'evil.example';
  Check(not U.From(s));
  Check(U.UriScheme = usUndefined);
  CheckEqual(U.Server, '');
  CheckEqual(U.Port, '');
  CheckEqual(U.Address, '');
  Check(U.From('http://proxy.example'));
  Check(U.Same('proxy.example', '80', false));
  Check(U.Same('PROXY.EXAMPLE', '80', false));
  Check(not U.Same('proxy.example', '8080', false));
  Check(not U.Same('proxy.example', '80', true));
  Check(U.From('https://proxy.example'));
  Check(U.Same('proxy.example', '443', true));
  Check(not U.Same('proxy.example', '80', true));
  Check(U.From('http://proxy.example:3128'));
  Check(not U.Https, 'httpU');
  Check(not U.Same('proxy.example', '80', U.Https));
  Check(U.Same('proxy.example', '3128', U.Https));
  CheckEqual(U.Port, '3128');
  CheckEqual(U.PortInt, 3128);
  Check(U.From('ws://server/path'));
  Check(U.UriScheme = usWs);
  Check(not U.Https);
  CheckEqual(U.Port, '80');
  CheckEqual(U.PortInt, 80);
  CheckEqual(U.Address, 'path');
  CheckEqual(U.URI, 'ws://server/path');
   Check(U.From('wss://server/chat'));
  Check(U.UriScheme = usWss);
  Check(U.Https);
  CheckEqual(U.Port, '443');
  CheckEqual(U.PortInt, 443);
  CheckEqual(U.Address, 'chat');
  CheckEqual(U.URI, 'wss://server/chat');
  Check(U.From('ws://server:8080/chat?x=1'));
  CheckEqual(U.URI({NormalizeToHttp=}true),
    'http://server:8080/chat?x=1');
  Check(U.From('wss://server:8443/chat?x=1'));
  CheckEqual(U.URI({NormalizeToHttp=}true),
    'https://server:8443/chat?x=1');
  Check(U.From('ws://server:80/chat'));
  CheckEqual(U.URI(true), 'http://server/chat');
  Check(U.From('wss://server:443/chat'));
  CheckEqual(U.URI(true), 'https://server/chat');
  Check(U.FromScheme(usWs, 'server', '', '/chat'));
  CheckEqual(U.Port, '80');
  CheckEqual(U.Address, 'chat');
  CheckEqual(U.URI, 'ws://server/chat');
  CheckEqual(U.URI(true), 'http://server/chat');
  Check(U.FromScheme(usWss, 'server', '8443', '/chat?x=1'));
  Check(U.Https);
  CheckEqual(U.Port, '8443');
  CheckEqual(U.Address, 'chat?x=1');
  CheckEqual(U.URI, 'wss://server:8443/chat?x=1');
  CheckEqual(U.URI(true), 'https://server:8443/chat?x=1');
  Check(U.FromScheme(usWs, 'server', '', '//chat'));
  CheckEqual(U.Address, '/chat');
  CheckEqual(U.URI, 'ws://server//chat');
  Check(U.From('http://user:pass@proxy.example:3128/path'));
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'pass');
  CheckEqual(U.Server, 'proxy.example');
  CheckEqual(U.Port, '3128');
  CheckEqual(U.URI, 'http://proxy.example:3128/path');
  Check(not U.From('http://server:')); // malformed port: documents
  CheckEqual(U.Server, ''); // invalid
  Check(not U.From('http://server:   '));
  CheckEqual(U.Server, '');
  Check(not U.From('http://server:?x=1'));
  CheckEqual(U.Server, '');
  Check(not U.From('http://[::1]garbage'));
  CheckEqual(U.Server, '');
  Check(not U.From('http://user:pass@server:'));
  CheckEqual(U.Server, '');
  // TUri may be used to create an URI from some parameters
  U.Clear;
  U.Server := 'server';
  U.Port := '8080';
  Check(U.UriScheme = usUndefined);
  Check(U.UriScheme in HTTP_SCHEME);
  CheckEqual(U.URI, 'http://server:8080/');
  U.Clear;
  U.Server := 'server';
  U.Port := '8443';
  U.Https := true;
  Check(U.UriScheme = usUndefined);
  Check(U.UriScheme in HTTP_SCHEME);
  CheckEqual(U.URI, 'https://server:8443/');
  U.Clear;
  U.Server := '127.0.0.1';
  U.Port := '991';
  U.Address := 'endpoint';
  CheckEqual(U.Uri, 'http://127.0.0.1:991/endpoint');
  U.Clear;
  U.Https := true;
  U.Server := '127.0.0.1';
  U.Address := 'endpoint';
  CheckEqual(U.Port, '');
  CheckEqual(U.Uri, 'https://127.0.0.1/endpoint');
  CheckEqual(U.Port, '');
  U.Port := '443';
  CheckEqual(U.Uri, 'https://127.0.0.1/endpoint');
  U.Port := '444';
  CheckEqual(U.Uri, 'https://127.0.0.1:444/endpoint');
  // validate TUri.FromLocation
  s := '/repository/file';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    '//cdn.example/path/file'));
  CheckEqual(s, '/path/file');
  Check(U.Https);
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.Port, '443');
  CheckEqual(U.URI, 'https://cdn.example/path/file');
  s := '/repository/file';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    'https://cdn.example:8443/a/../file?download=1#fragment'));
  CheckEqual(s, '/file?download=1');
  Check(U.Https);
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.Port, '8443');
  CheckEqual(U.URI, 'https://cdn.example:8443/file?download=1');
  s := '/repository/file';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    'https://user:password@cdn.example/file'));
  CheckEqual(s, '/file');
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'password');
  s := '/repository/file';
  Check(not U.FromLocation(s, 'origin.example', '443', true,
    'ftp://cdn.example/file'));
  CheckEqual(s, '/repository/file');
  s := '/repository/file';
  Check(not U.FromLocation(s, 'origin.example', '443', true, ''));
  CheckEqual(s, '/repository/file');
  s := '/old/path/file';
  Check(U.FromLocation(s, 'origin.test', '443', true,
    '//cdn.test/new/file'));
  CheckEqual(s, '/new/file');
  CheckEqual(U.Server, 'cdn.test');
  Check(U.Https);
  CheckEqual(U.Uri, 'https://cdn.test/new/file');
  s := '/old/file';
  Check(U.FromLocation(s, 'origin.test', '443', true,
    'https://user:pass@cdn.test/file'));
  CheckEqual(s, '/file');
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'pass');
  s := '/old';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    'https://cdn.example'));
  CheckEqual(s, '/');
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.URI, 'https://cdn.example/');
  s := '/old';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    'https://cdn.example?x=1'));
  CheckEqual(s, '/?x=1');
  CheckEqual(U.URI, 'https://cdn.example/?x=1');
  s := '/old';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    '//cdn.example'));
  CheckEqual(s, '/');
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.URI, 'https://cdn.example/');
  s := '/old';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    '//cdn.example?x=1'));
  CheckEqual(s, '/?x=1');
  CheckEqual(U.URI, 'https://cdn.example/?x=1');
  s := '/old';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    'https://cdn.example#fragment'));
  CheckEqual(s, '/');
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.URI, 'https://cdn.example/');
  s := '/old';
  Check(U.FromLocation(s, 'origin.example', '443', true,
    '//cdn.example#fragment'));
  CheckEqual(s, '/');
  CheckEqual(U.Server, 'cdn.example');
  CheckEqual(U.URI, 'https://cdn.example/');
  Check(U.From('https://stale.example/path'));
  CheckEqual(U.Server, 'stale.example');
  s := '/old';
  Check(U.FromLocation(s, 'a', '80', false, 'HTTP://example.com/file'));
  CheckEqual(s, '/file');
  CheckEqual(U.Server, 'example.com');
  s := '/old';
  Check(U.FromLocation(s, 'a', '80', false, 'HtTpS://example.com/file'));
  CheckEqual(s, '/file');
  Check(U.Https);
  s := '/old';
  Check(U.FromLocation(s, 'a', '80', false, 'https://a/new'));
  CheckEqual(s, '/new');
  Check(U.Https);
  CheckEqual(U.Server, 'a');
  CheckEqual(U.Port, '443');
  CheckEqual(U.URI, 'https://a/new');
  s := '/old';
  Check(U.FromLocation(s, 'a', '80', false, 'HtTpS://a/new'));
  CheckEqual(s, '/new');
  Check(U.Https);
  CheckEqual(U.Server, 'a');
  CheckEqual(U.Port, '443');
  CheckEqual(U.URI, 'https://a/new');
  s := '/a/b';
  Check(U.FromLocation(s, 'origin', '8443', true, 'g'));
  CheckEqual(s, '/a/g');
  CheckEqual(U.Port, '8443');
  s := '/old';
  Check(U.FromLocation(s, 'origin', '8443', true, '//cdn/new'));
  CheckEqual(s, '/new');
  Check(U.Https);
  CheckEqual(U.Port, '443');
  s := '/old';
  Check(U.FromLocation(s, 'origin', '443', true,
    '//user:pass@cdn/new'));
  CheckEqual(U.User, 'user');
  CheckEqual(U.Password, 'pass');
  s := '/old';
  Check(U.FromLocation(s, 'origin', '443', true,
    'https://cdn?email=a@b'));
  CheckEqual(U.User, '');
  CheckEqual(U.Server, 'cdn');
  CheckEqual(s, '/?email=a@b');
  CheckBadLocation('/good'#0'evil');
  CheckBadLocation('');
  CheckBadLocation('x:');
  CheckBadLocation('x:/');
  CheckBadLocation('x://');
  CheckBadLocation('x://server');
  CheckBadLocation('http:');
  CheckBadLocation('http:/');
  CheckBadLocation('http://');
  CheckBadLocation('ftp://server/file');
  CheckBadLocation('mailto:user@example.com');
  CheckBadLocation('//');
  CheckBadLocation('///');
  CheckBadLocation('c:d/e');
  CheckBadLocation('x:y');
  CheckBadLocation('1x:y');
  CheckBadLocation('+x:y');
  CheckBadLocation('.x:y');
  CheckBadLocation('1x://server');
  CheckBadLocation('http\://server');
  CheckLocation('', 'g', '/g');
  CheckLocation('', '?x', '/?x');
  CheckLocation('/a/b', 'x/y:z', '/a/x/y:z');
  CheckLocation('/a/b', './x:y', '/a/x:y');
  CheckLocation('/old', 'http://a/new',  '/new');
  CheckLocation('/old', 'HTTP://a/new',  '/new');
  CheckLocation('/old', 'http://a',  '/');
  CheckLocation('/old', 'http://a?x', '/?x');
  CheckLocation('/old', 'http://a#f', '/');
  CheckLocation('/old', '//a/new',   '/new');
  CheckLocation('/old', '//a',       '/');
  CheckLocation('/old', '//a?x',     '/?x');
  CheckLocation('/old', '//a#f',     '/');
  CheckLocation('/a/b', 'c/d:e',     '/a/c/d:e');
  CheckLocation('/a/b', '/c:d',      '/c:d');
  CheckLocation('/a/b', '?x=a:b',    '/a/b?x=a:b');
  CheckLocation('/a/b', 'c?x=a:b',   '/a/c?x=a:b');
  CheckLocation('/a/b', '#a:b',      '/a/b');
  CheckLocation('/a/b', 'c/d:e',  '/a/c/d:e');
  CheckLocation('/a/b', './c:d',   '/a/c:d');
  CheckLocation('/a/b', '../c:d',  '/c:d');
  CheckLocation('/a/b', '/c:d',    '/c:d');
  CheckLocation('/a/b', '?x=c:d',  '/a/b?x=c:d');
  CheckLocation('/a/b', 'c?x=d:e', '/a/c?x=d:e');
  CheckLocation('/a/b', '1x/y:z', '/a/1x/y:z');
  CheckLocation('/a/b', '+x/y:z', '/a/+x/y:z');
  CheckLocation('/b/c/d;p?q', 'g',       '/b/c/g');
  CheckLocation('/b/c/d;p?q', './g',     '/b/c/g');
  CheckLocation('/b/c/d;p?q', '../g',    '/b/g');
  CheckLocation('/b/c/d;p?q', '../../g', '/g');
  CheckLocation('/b/c/d;p?q', '/g',      '/g');
  CheckLocation('/b/c/d;p?q', '?y',      '/b/c/d;p?y');
  CheckLocation('/b/c/d;p?q', '#s',      '/b/c/d;p?q');
  CheckLocation('/b/c/d;p?q', 'g?y#s',   '/b/c/g?y');
  CheckLocation('/b/c/d;p?q', 'g/./h',   '/b/c/g/h');
  CheckLocation('/b/c/d;p?q', 'g/../h',  '/b/c/h');
  CheckLocation('/b/c/d;p?q', '../../../g', '/g');
  CheckLocation('/b/c/d;p?q', 'g?y/../x', '/b/c/g?y/../x');
  CheckLocation('/b/c/d;p?q', 'g/.',      '/b/c/g/');
  CheckLocation('/b/c/d;p?q', '%2e%2e/g', '/b/c/%2e%2e/g');
  CheckLocation('/b/c/d;p?q', '?',        '/b/c/d;p?');
  CheckLocation('/', 'g',                    '/g');
  CheckLocation('/', './g',                  '/g');
  CheckLocation('/', '../g',                 '/g');
  CheckLocation('/b/c/d;p?q', '.',           '/b/c/');
  CheckLocation('/b/c/d;p?q', './',          '/b/c/');
  CheckLocation('/b/c/d;p?q', '..',          '/b/');
  CheckLocation('/b/c/d;p?q', '../',         '/b/');
  CheckLocation('/b/c/d;p?q', '../..',       '/');
  CheckLocation('/b/c/d;p?q', '../../',      '/');
  CheckLocation('/b/c/d;p?q', '../../../../g', '/g');
  CheckLocation('/b/c/d;p?q', '/./g',        '/g');
  CheckLocation('/b/c/d;p?q', '/../g',       '/g');
  CheckLocation('/b/c/d;p?q', '/a/b/../../g','/g');
  CheckLocation('/b/c/d;p?q', 'g/.',         '/b/c/g/');
  CheckLocation('/b/c/d;p?q', 'g/..',        '/b/c/');
  CheckLocation('/b/c/d;p?q', 'g/../',       '/b/c/');
  CheckLocation('/b/c/d;p?q', 'g/../h/',     '/b/c/h/');
  CheckLocation('/b/c/d;p?q', '?',           '/b/c/d;p?');
  CheckLocation('/b/c/d;p?q', '?y',          '/b/c/d;p?y');
  CheckLocation('/b/c/d;p?q', '?y#frag',     '/b/c/d;p?y');
  CheckLocation('/b/c/d;p?q', 'g?',          '/b/c/g?');
  CheckLocation('/b/c/d;p?q', 'g?x?y',       '/b/c/g?x?y');
  CheckLocation('/b/c/d;p?q', 'g?y/../x',    '/b/c/g?y/../x');
  CheckLocation('/b/c/d;p?q', '#s',          '/b/c/d;p?q');
  CheckLocation('/b/c/d;p?q', '#',           '/b/c/d;p?q');
  CheckLocation('/b/c/d;p?q', 'g#s',         '/b/c/g');
  CheckLocation('/b/c/d;p?q', 'g#s?y',       '/b/c/g');
  CheckLocation('/b/c/d;p?q', 'g?y#s',       '/b/c/g?y');
  CheckLocation('/b/c/d;p?q', '%2e/g',       '/b/c/%2e/g');
  CheckLocation('/b/c/d;p?q', '%2e%2e/g',    '/b/c/%2e%2e/g');
  CheckLocation('/b/c/d;p?q', 'g/%2e%2e/h',  '/b/c/g/%2e%2e/h');
  CheckLocation('/b/c/d;p?q', 'g;x=1/../h',  '/b/c/h');
  CheckLocation('/b/c/d;p?q', './g:h',       '/b/c/g:h');
  CheckLocation('/b/c/d;p?q', 'g//h',        '/b/c/g//h');
  CheckLocation('/b/c/d;p?q', '/g//h',       '/g//h');
  CheckLocation('/a/../b?q', '?x', '/a/../b?x');
  CheckLocation('/a/../b?q', '#fragment', '/a/../b?q');
  CheckLocation('/a/../b?q', './c',  '/c');
  CheckLocation('/a/../b?q', '../c', '/c');
  CheckLocation('/a/../b?q', 'c',    '/c');
  // validate TUri.FromScheme wrapper
  Check(U.FromScheme(usHttp, 'server'));
  Check(U.UriScheme = usHttp);
  CheckEqual(U.Scheme, 'http');
  CheckEqual(U.URI, 'http://server/');
  Check(U.SameUri('http://server'));
  Check(U.FromScheme(usHttps, 'server'));
  Check(U.UriScheme = usHttps);
  CheckEqual(U.Scheme, 'https');
  Check(U.Https);
  CheckEqual(U.URI, 'https://server/');
  Check(U.SameUri('https://server'));
  Check(U.FromScheme(usWs, 'server'));
  CheckEqual(U.Scheme, 'ws');
  CheckEqual(U.URI, 'ws://server/');
  Check(U.FromScheme(usWss, 'server'));
  CheckEqual(U.Scheme, 'wss');
  CheckEqual(U.URI, 'wss://server/');
  Check(U.FromScheme(usFtp, 'server'));
  CheckEqual(U.Scheme, 'ftp');
  CheckEqual(U.URI, 'ftp://server/');
  Check(U.FromScheme(usLdaps, 'server'));
  CheckEqual(U.Scheme, 'ldaps');
  CheckEqual(U.URI, 'ldaps://server/');
  // validate ProxyByPassMatch() and NoProxyMatch()
  Check(not ProxyByPassMatch('', '*'));
  Check(not ProxyByPassMatch('example.com', ''));
  Check(ProxyByPassMatch('example.com', 'example.com'));
  Check(ProxyByPassMatch('EXAMPLE.COM', 'example.com'));
  Check(ProxyByPassMatch('www.example.com', '*.example.com'));
  Check(ProxyByPassMatch('some-foo-server', '*FOO*'));
  Check(ProxyByPassMatch('abcXYZdef', 'a*d*f'));
  Check(ProxyByPassMatch('10.20.30.40', 'localhost; 10.*; *.local'));
  Check(ProxyByPassMatch('server', '<local>'));
  Check(not ProxyByPassMatch('server.local', '<local>'));
  Check(not ProxyByPassMatch('example.org', '*.example.com; 10.*'));
  Check(not NoProxyMatch('', '*'));
  Check(not NoProxyMatch('example.com', ''));
  Check(NoProxyMatch('example.com', '*'));
  Check(NoProxyMatch('example.com', 'example.com'));
  Check(NoProxyMatch('EXAMPLE.COM', 'example.com'));
  Check(NoProxyMatch('www.example.com', 'example.com'));
  Check(NoProxyMatch('www.example.com', '.example.com'));
  Check(NoProxyMatch('foo.www.example.com', 'other.com, example.com'));
  Check(not NoProxyMatch('notexample.com', 'example.com'));
  Check(not NoProxyMatch('example.org', 'example.com, localhost'));
  Check(NoProxyMatch('localhost', 'example.com, localhost'));
  Check(NoProxyMatch('192.168.1.10', '192.168.1.10'));
  Check(not NoProxyMatch('192.168.1.10', '168.1.10'));
  // validate bounded HTTP tokens (RFC 9110)
  Check(HttpTokenValid('X-Test: value', 6));
  Check(not HttpTokenValid('X-Test: value', 7));
  Check(not HttpTokenValid('X-Test', 0));
  Check(not HttpTokenValid('X-Test', -1));
  Check(not HttpTokenValid(nil, 1));
  // validate outgoing cookie names (RFC 6265)
  Check(CookieNameValid('mORMot'));
  Check(CookieNameValid('my-app'));
  Check(CookieNameValid('__Host-sid'));
  Check(CookieNameValid('__Secure-sid'));
  Check(CookieNameValid('!#$%&''*+-.^_`|~0123456789ABCabc'));
  Check(not CookieNameValid(''));
  Check(not CookieNameValid('my app'));
  Check(not CookieNameValid('my/app'));
  Check(not CookieNameValid('name=value'));
  Check(not CookieNameValid('name; Secure'));
  Check(not CookieNameValid('name'#13#10'other'));
  Check(not CookieNameValid('name'#0'other'));
  Check(not CookieNameValid('name'#$c3#$a9));
  Check(not PropNameValid('my-app'));
  mvcsession := TMvcSessionSingle.Create(nil);
  try
    mvcsession.CookieName := '__Host-sid';
    CheckEqual(mvcsession.CookieName, '__Host-sid');
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      try
        mvcsession.CookieName := 'name'#0'other';
        Check(false, 'invalid MVC cookie name accepted');
      except
        on EMvcException do
          Check(true);
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    CheckEqual(mvcsession.CookieName, '__Host-sid');
  finally
    mvcsession.Free;
  end;
  cookiectx := TRestUriContext.Create;
  try
    cookiectx.OutCookie['my-app'] := 'abc';
    CheckEqual(cookiectx.OutSetCookie, 'my-app=abc');
    cookiectx.OutCookie['__Host-sid'] := 'abc';
    CheckEqual(cookiectx.OutSetCookie, '__Host-sid=abc');
    cookiectx.OutCookie['legacy/root'] := 'abc';
    CheckEqual(cookiectx.OutSetCookie, 'legacy_root=abc');
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      try
        cookiectx.OutCookie['name; Secure'] := 'abc';
        Check(false, 'invalid REST cookie name accepted');
      except
        on ERestException do
          Check(true);
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    CheckEqual(cookiectx.OutSetCookie, 'legacy_root=abc');
  finally
    cookiectx.Free;
  end;
  CheckServerCookies;
  // validate THttpCookies and CookieFromHeaders()
  hc.ParseServer('');
  CheckEqual(length(hc.Cookies), 0);
  hc.ParseServer(HDR1);
  CheckEqual(NameTextBufferPair(hc.Cookies, 0), 'name');
  CheckEqual(ValueTextBufferPair(hc.Cookies, 0), 'value');
  CheckEqual(length(hc.Cookies), 1);
  CheckEqual(hc.GetCookie('name'), 'value');
  CheckEqual(hc.Cookies[0].NameLen, 4);
  CheckEqual(hc.Cookies[0].ValueLen, 5);
  Check(hc.GetCookie('name2') <> 'value');
  hc.Clear;
  CheckEqual(length(hc.Cookies), 0);
  hc.ParseServer(HDR2);
  CheckEqual(NameTextBufferPair(hc.Cookies, 0), 'name');
  CheckEqual(ValueTextBufferPair(hc.Cookies, 0), 'value');
  CheckEqual(length(hc.Cookies), 1);
  CheckEqual(hc.GetCookie('name'), 'value');
  CheckEqual(hc.Cookies[0].NameLen, 4);
  CheckEqual(hc.Cookies[0].ValueLen, 5);
  Check(hc.GetCookie('name2') <> 'value');
  hc.ParseServer(HDR3);
  CheckEqual(length(hc.Cookies), 4);
  Check4;
  hc.ParseServer(HDR4);
  CheckEqual(length(hc.Cookies), 4, 'malformatted CRLF');
  Check4;
  v := nil;
  CheckEqual(CookieFromHeaders(HDR1, 'name', v), 5);
  Check((v <> nil) and (v^ = 'v'));
  CheckEqual(CookieFromHeaders(HDR1, 'name'), 'value');
  CheckEqual(CookieFromHeaders(HDR1, 'name2', v), 0);
  CheckEqual(CookieFromHeaders(HDR1, 'name3'), '');
  v := nil;
  CheckEqual(CookieFromHeaders(HDR2, 'name', v), 5);
  Check((v <> nil) and (v^ = 'v'));
  CheckEqual(CookieFromHeaders(HDR2, 'name'), 'value');
  CheckEqual(CookieFromHeaders(HDR2, 'name3'), '');
  CheckEqual(CookieFromHeaders(HDR3, 'name'), 'value');
  CheckEqual(CookieFromHeaders(HDR3, 'name 1'), 'value1');
  CheckEqual(CookieFromHeaders(HDR3, 'name 2'), 'value 2');
  CheckEqual(CookieFromHeaders(HDR3, 'name3'), 'value3');
  CheckEqual(CookieFromHeaders(HDR4, 'name'), 'value');
  CheckEqual(CookieFromHeaders(HDR4, 'name 1'), 'value1');
  CheckEqual(CookieFromHeaders(HDR4, 'name 2'), 'value 2');
  CheckEqual(CookieFromHeaders(HDR4, 'name3'), 'value3');
  hc.ParseServer('Cookie: other=1; __Secure-probe=abc'#13#10);
  CheckEqual(hc.GetCookie('probe'), '');
  hc.RetrieveCookie('probe', s, {secured=}false);
  CheckEqual(s, '');
  hc.RetrieveCookie('probe', s, {secured=}true);
  CheckEqual(s, 'abc');
  CheckEqual(CookieFromHeaders(
    'Cookie: other=1; probe=abc'#13#10, 'probe'), 'abc');
  FastAssignNew(s);
  CheckEqual(s, '');
  s := CookieFromHeaders('Cookie: other=1; __Secure-probe=abc'#13#10,
    '__Secure-probe');
  CheckEqual(s, 'abc');
  // secure cookie lookup must never fall back to a plain cookie
  hc.ParseServer('Cookie: probe=plain'#13#10);
  hc.RetrieveCookie('probe', s, {secured=}true);
  CheckEqual(s, '');
  CheckEqual(hc.GetCookie('probe'), 'plain');
  // preserve cookie names, regardless of pair ordering
  hc.ParseServer('Cookie: probe=plain; __Secure-probe=abc'#13#10);
  CheckEqual(hc.GetCookie('probe'), 'plain');
  CheckEqual(hc.GetCookie('__Secure-probe'), 'abc');
  hc.RetrieveCookie('probe', s, {secured=}true);
  CheckEqual(s, 'abc');
  hc.ParseServer('Cookie: __Secure-probe=abc; probe=plain'#13#10);
  hc.RetrieveCookie('probe', s, {secured=}true);
  CheckEqual(s, 'abc');
  // cookie names are case-sensitive
  hc.ParseServer('Cookie: __secure-probe=abc'#13#10);
  hc.RetrieveCookie('probe', s, {secured=}true);
  CheckEqual(s, '');
  CheckEqual(hc.GetCookie('__secure-probe'), 'abc');
  // never alias __Secure-__Host- to __Host-
  hc.ParseServer('Cookie: __Secure-__Host-probe=abc'#13#10);
  Check(hc.FindCookie('__Host-probe', true) = nil);
  CheckEqual(hc.GetCookie('__Secure-__Host-probe'), 'abc');
  // explicitly prefixed names
  hc.ParseServer('Cookie: __Host-probe=abc'#13#10);
  hc.RetrieveCookie('__Host-probe', s, {secured=}true);
  CheckEqual(s, 'abc');
  // CookieFromHeaders must use the exact wire name
  CheckEqual(CookieFromHeaders(
    'Cookie: __Secure-probe=abc'#13#10, 'probe'), '');
  CheckEqual(CookieFromHeaders(
    'Cookie: __Secure-probe=abc'#13#10, '__Secure-probe'), 'abc');
  CheckEqual(CookieFromHeaders(
    'Cookie: __Secure-__Host-probe=abc'#13#10, '__Host-probe'), '');
  // empty Cookie must not consume the next header
  hc.ParseServer('Cookie:'#13#10'X-Other: name=value'#13#10'Cookie:name=value'#13#10);
  CheckEqual(length(hc.Cookies), 1);
  CheckEqual(hc.GetCookie('name'), 'value');
  CheckEqual(CookieFromHeaders('Cookie:'#9#13#10'X-Other: name=value'#13#10,
    'X-Other: name'), '');
  CheckEqual(CookieFromHeaders('Cookie:'#9'name=value'#13#10, 'name'), 'value');
  // #899: never select a cookie by the ordering of duplicate names
  CheckCookieLookup('Cookie: sid=first; sid=second', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=second; sid=first', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=same; sid=same; sid=third',
    'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=same; sid=same', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=first'#13#10'X-Other: foo'#13#10 +
    'cOoKiE: sid=second', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=first'#10'Cookie: sid=second'#10,
    'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=; sid=abc', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=abc; sid=', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid='#13#10'Cookie: sid=abc',
    'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid= ', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=abc; SID=xyz; sid2=2; x=1; x=2',
    'sid', 'sid', 'abc', false);
  CheckCookieLookup('Cookie: sid=abc; SID=xyz', 'SID', 'SID', 'xyz', false);
  CheckCookieLookup('Cookie: sid=abc', 'absent', 'absent', '', false);
  CheckCookieLookup('Cookie: sid=abc', '', '', '', false);
  CheckCookieLookup('', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=a=b==; other=1', 'sid', 'sid', 'a=b==', false);
  CheckCookieLookup('Cookie: sid=plain; __Secure-sid=first; __Secure-sid=second',
    'sid', '__Secure-sid', '', true);
  CheckCookieLookup('Cookie: __Secure-sid=first'#13#10'Cookie: __Secure-sid=second',
    '__Secure-sid', '__Secure-sid', '', true);
  CheckCookieLookup('Cookie: __Host-sid=first; __Host-sid=second',
    '__Host-sid', '__Host-sid', '', true);
  CheckCookieLookup('Cookie: sid=plain; sid=other; __Secure-sid=abc',
    'sid', '__Secure-sid', 'abc', true);
  CheckCookieLookup('Cookie: sid=plain; __Secure-sid=first; __Secure-sid=second',
    'sid', 'sid', 'plain', false);
  CheckCookieLookup('Cookie: sid=plain; __Secure-sid=abc; __secure-sid=other',
    'sid', '__Secure-sid', 'abc', true);
  CheckCookieLookup('Cookie: sid=plain', 'sid', '__Secure-sid', '', true);
  // the extra scan must stay within the current header and pair boundaries
  CheckCookieLookup('Cookie: sid=first ;'#9' sid = second '#13#10,
    'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=first'#9'; sid=second', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: broken; sid=first; sid=second', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=abc; broken', 'sid', 'sid', 'abc', false);
  CheckCookieLookup('Cookie: sid', 'sid', 'sid', '', false);
  CheckCookieLookup('Cookie: sid=abc; '#13#10'X-Other: sid=other'#13#10,
    'sid', 'sid', 'abc', false);
  CheckCookieLookup('Cookie: sid=abc; '#13#10'X-Other: sid=other'#13#10,
    'X-Other: sid', 'X-Other: sid', '', false);
  // ParseServer() exposes only unique non-empty pairs, in original order
  hc.ParseServer('Cookie: sid=; sid=abc');
  CheckEqual(length(hc.Cookies), 0);
  Check(hc.FindCookie('sid') = nil);
  hc.ParseServer('Cookie: a=1; sid=first; b=2; x=1; sid=second'#13#10 +
    'Cookie: x=2; sid=third; SID=ok; empty=; c=3');
  CheckEqual(length(hc.Cookies), 4);
  CheckEqual(NameTextBufferPair(hc.Cookies, 0), 'a');
  CheckEqual(NameTextBufferPair(hc.Cookies, 1), 'b');
  CheckEqual(NameTextBufferPair(hc.Cookies, 2), 'SID');
  CheckEqual(NameTextBufferPair(hc.Cookies, 3), 'c');
  Check(FindTextBufferPair('sid', hc.Cookies) = nil);
  Check(FindTextBufferPair('x', hc.Cookies) = nil);
  Check(FindTextBufferPair('empty', hc.Cookies) = nil);
  CheckEqual(hc.GetCookie('SID'), 'ok');
  CheckEqual(hc.GetCookie('c'), '3');
  hc.ParseServer('Cookie: sid=abc');
  CheckEqual(length(hc.Cookies), 1);
  CheckEqual(hc.GetCookie('sid'), 'abc'); // no duplicate state across requests
  // validate HttpRequestLength() and HttpRequestHash()
  h := HttpRequestLength(
    'Content-Length: 100'#13#10'content-range: bytes 100-199/3083'#13#10, @l);
  check(h <> nil);
  checkEqual(l, 4);
  Check(IdemPropName('3083', h, 4));
  h := HttpRequestLength('Content-Length: 100'#13#10, @l);
  check(h <> nil);
  checkEqual(l, 3);
  Check(IdemPropName('100', h, 3));
  h := HttpRequestLength('Content-Length:100'#13#10, @l);
  Check(h <> nil);
  CheckEqual(l, 3);
  Check(IdemPropName('100', h, 3));
  h := HttpRequestLength('Content-Range:'#9' bytes 100-199/2000'#13#10, @l);
  Check(h <> nil);
  CheckEqual(l, 4);
  Check(IdemPropName('2000', h, 4));
  Check(HttpRequestLength('Content-Length:'#13#10, @l) = nil);
  Check(HttpRequestLength('Content-Range:'#13#10, @l) = nil);
  Check(HttpRequestLength('Content-Range:1234'#13#10, @l) = nil);
  Check(HttpRequestLength('Content-Range: bytes 0-1/'#13#10, @l) = nil);
  h := HttpRequestLength('Content-Range: 100-199/2000'#13#10, @l);
  check(h <> nil);
  checkEqual(l, 4);
  Check(IdemPropName('2000', h, 4));
  h := HttpRequestLength('Content-Range: 100-199'#13#10, @l);
  check(h = nil);
  check(U.From('https://ictuswin.com/toto/titi'));
  h := HttpRequestLength('Content-Lengths: 100'#13#10, @l);
  check(h = nil);
  FillCharFast(dig, SizeOf(dig), 0);
  CheckEqual(ord(dig.Algo), 0);
  l := HttpRequestHash(hfSHA256, U, 'etag: "1234"'#13#10, dig);
  CheckEqual(l, SizeOf(THash256));
  Check(dig.Algo = hfSHA256);
  CheckEqual(Sha256DigestToString(dig.Bin.Lo),
    '19b9f18055bc3307c80f58159938f4e6bd0eb583f672fe7793e1b0df50e60bb2');
  FillCharFast(dig, SizeOf(dig), 0);
  CheckEqual(ord(dig.Algo), 0);
  l := HttpRequestHash(hfSHA256, U, 'etag: "1234"'#13#10, dig, {upper=}true);
  CheckEqual(l, SizeOf(THash256));
  Check(dig.Algo = hfSHA256);
  CheckEqual(Sha256DigestToString(dig.Bin.Lo),
    '5b355c973ac5542e7348831eaf439fb0fc0e61fa7f86f45b541c6d2d206ade42');
  FillCharFast(dig, SizeOf(dig), 0);
  l := HttpRequestHash(hfSHA256, U,
    'Content-Length: 100'#13#10'Last-Modified: 2025', dig);
  CheckEqual(l, SizeOf(THash256));
  Check(dig.Algo = hfSHA256);
  CheckEqual(Sha256DigestToString(dig.Bin.Lo),
    'dd36778462987d817a662b4a602accde058d26f4247aa55ca70bf476a9a442e7');
  Check(HttpRequestHashBase32(U, @s32,
    'Content-Length: 100'#13#10'Last-Modified: 2025'));
  CheckEqualShort(s32, '3u3hpbdctb6yc6tgfnfgakwm3ycy2jxu');
  Check(HttpRequestHashBase32(U, @s32,
    'Content-Length: 101'#13#10'Last-Modified: 2025'));
  CheckEqualShort(s32, 'utip3vleydamax5oayo7tjfyaoub6y5w');
  Check(HttpRequestHashBase32(U, @s32, nil));
  CheckEqualShort(s32, 'na3q2n4gw6cly5fvf5da4frmek667zk2');
  s32[0] := #0;
  checkEqual(U.Address, 'toto/titi');
  U.Address := U.Address + '#ignore=10';
  checkEqual(U.Address, 'toto/titi#ignore=10');
  Check(HttpRequestHashBase32(U, @s32, nil));
  CheckEqualShort(s32, 'na3q2n4gw6cly5fvf5da4frmek667zk2');
  // validate GetNextRange() overflow clamping
  s := '0-1';
  v := pointer(s);
  Check(GetNextRange(v) = 0, 'range 0');
  s := '1024-2047';
  v := pointer(s);
  Check(GetNextRange(v) = 1024, 'range 1024');
  Check(v^ = '-', 'range stops on non digit');
  s := '9223372036854775800-'; // last digits below High(Int64) are not clamped
  v := pointer(s);
  Check(GetNextRange(v) = 9223372036854775800, 'range below maxint64');
  s := '9223372036854775806-';
  v := pointer(s);
  Check(GetNextRange(v) = 9223372036854775806, 'range maxint64 - 1');
  s := '9223372036854775807-'; // = High(Int64)
  v := pointer(s);
  Check(GetNextRange(v) = Qword(High(Int64)), 'range maxint64');
  s := '9223372036854775808-'; // = High(Int64) + 1 -> clamped
  v := pointer(s);
  Check(GetNextRange(v) = Qword(High(Int64)), 'range above maxint64');
  s := '18446744073709551615-'; // = High(Qword): would wrap to -1 as Int64
  v := pointer(s);
  Check(GetNextRange(v) = Qword(High(Int64)), 'range clamped');
  Check(v^ = '-', 'range clamped stops on non digit');
  s := '99999999999999999999999999-'; // way above High(Qword)
  v := pointer(s);
  Check(GetNextRange(v) = Qword(High(Int64)), 'range clamped huge');
  // validate ValidateRange() against such an out-of-range offset
  FillCharFast(ctx, SizeOf(ctx), 0);
  ctx.Reset;
  ctx.ContentLength := 1000;
  ctx.RangeOffset := High(Int64);
  ctx.RangeLength := -1;
  Check(not ctx.ValidateRange, 'offset above size');
  ctx.ContentLength := 1000;
  ctx.RangeOffset := -1; // paranoid: never from GetNextRange() any more
  ctx.RangeLength := -1;
  Check(not ctx.ValidateRange, 'negative offset');
  ctx.ContentLength := 1000;
  ctx.RangeOffset := 100;
  ctx.RangeLength := -1;
  Check(ctx.ValidateRange, 'valid offset');
  CheckEqual(ctx.ContentLength, 900, 'range tosend');
  CheckEqual(ctx.RangeLength, 1000, 'range total');
  ctx.ContentLength := 1000;
  ctx.RangeOffset := 100;
  ctx.RangeLength := High(Int64) - 99; // 'Range: bytes=100-18446744073709551615'
  Check(ctx.ValidateRange, 'huge end offset'); // RangeOffset + RangeLength would
  CheckEqual(ctx.ContentLength, 900, 'huge end tosend'); // overflow to negative
  CheckEqual(ctx.RangeLength, 1000, 'huge end total');
  CheckResponse(99, false, false);
  CheckResponse(100, false, true);
  CheckResponse(101, false, true);
  CheckResponse(103, false, true);
  CheckResponse(200, true, true);
  CheckResponse(599, true, true);
  CheckResponse(600, false, false);
  req := THttpServerRequest.Create(nil, 0, nil, 0, [], nil);
  try
    s := '';
    Check(not FileHttp304NotModified(123, 1000, nil, s));
    req.OutCustomHeaders := s;
    Check(FindNameValue(req.OutCustomHeaders, 'ETAG:', s));
    CheckFileStatus('If-None-Match: "old"'#13#10 + MODIFIED, HTTP_SUCCESS);
    CheckFileStatus(MODIFIED, HTTP_NOTMODIFIED);
    CheckFileStatus('If-None-Match: ' + s, HTTP_NOTMODIFIED);
    // validate OutContentStreamToBuffer() for the non-streaming servers
    req.SetOutStream(TRawByteStringStream.Create('1234567890'), [hosOwned]);
    Check(req.OutContentStreamToBuffer, 'buffer ok');
    CheckEqual(req.OutContent, '1234567890', 'buffer content');
    Check(req.OutContentStreamToBuffer, 'buffer twice');
    // a body bigger than what we would keep in memory for a file is refused -
    // note that this stream is fully readable, so only the size limit rejects
    // it: a short stream would fail in StreamReadAll() for another reason
    ms := TRawByteStringStream.Create;
    ms.Size := HttpContentFromFileSizeInMemory + 1;
    req.SetOutStream(ms, [hosOwned]);
    Check(not req.OutContentStreamToBuffer, 'buffer too big');
    CheckEqual(req.OutContent, '', 'buffer too big void');
    CheckEqual(req.RespStatus, HTTP_SERVERERROR, 'buffer too big status');
  finally
    req.Free;
  end;
  // validate ProcessBody() abort on a stream shorter than ContentLength
  ctx.Reset;
  ctx.CommandMethod := 'GET';
  ms := TRawByteStringStream.Create('12345'); // 5 bytes only
  try
    ctx.ContentStream := ms;
    ctx.ContentLength := 8; // claim 3 bytes more than the stream can supply
    ctx.Process.Clear;
    dest.Clear;
    dest.Reserve(1024);
    Check(ctx.ProcessBody(dest, 100) = hrpSend, 'body avail');
    CheckEqual(dest.Len, 5, 'body avail len');
    CheckEqual(dest.Capacity, 1024, 'body reused destination');
    CheckEqual(ctx.Process.Capacity, 0, 'body no scratch buffer');
    dest.AsText(s);
    CheckEqual(s, '12345', 'body direct content');
    dest.Reset;
    Check(ctx.ProcessBody(dest, 100) = hrpAbort, 'body eof aborts');
    CheckEqual(dest.Len, 0, 'body eof len');
    // a nonempty destination must preserve its already queued output
    ms.Position := 0;
    ctx.ContentLength := 5;
    dest.Append('prefix');
    Check(ctx.ProcessBody(dest, 100) = hrpSend, 'body append');
    dest.AsText(s);
    CheckEqual(s, 'prefix12345', 'body append content');
    CheckEqual(ctx.ContentLength, 0, 'body append done');
  finally
    ctx.ContentStream := nil;
    ms.Free;
  end;
  CrtSocketAbort;
end;

procedure TNetworkProtocols.CrtSocketAbortRecv(Sender: TObject);
var
  buf: array[0..15] of byte;
  len: integer;
begin
  len := SizeOf(buf);
  // blocking recv() released by Abort, then TrySockRecv() calls Close at once
  Check(not TCrtSocket(Sender).TrySockRecv(@buf, len), 'aborted recv');
end;

procedure TNetworkProtocols.CrtSocketAbort;
var
  srv, cli: TCrtSocket;
  {$ifdef OSWINDOWS}
  other: array[0..15] of TCrtSocket;
  abortedsock: TNetSocket;
  addr: TNetAddr;
  reused: boolean;
  {$endif OSWINDOWS}
  i: PtrInt;
  th: TLoggedWorkThread;
begin
  srv := TCrtSocket.Bind('127.0.0.1:0'); // ephemeral port
  try
    // 1. sequential Abort + Close, with a new socket opened in-between
    FakeTlsSocketClosed := 0;
    FakeTlsDestroyed := 0;
    {$ifdef OSWINDOWS}
    FillCharFast(other, SizeOf(other), 0);
    {$endif OSWINDOWS}
    cli := TFakeTlsCrtSocket.Open('127.0.0.1', srv.Port, nlTcp, 5000);
    try
      TFakeTlsCrtSocket(cli).SetFakeTls;
      {$ifdef OSWINDOWS}
      abortedsock := cli.Sock;
      {$endif OSWINDOWS}
      cli.Abort; // as THttpServerResp.Shutdown from THttpServer.Destroy
      Check(cli.Aborted, 'aborted');
      {$ifdef OSWINDOWS}
      // Abort did closesocket(): Windows will eventually reuse this handle
      for i := 0 to high(other) do
      begin
        other[i] := TCrtSocket.Open('127.0.0.1', srv.Port, nlTcp, 5000);
        reused := other[i].Sock = abortedsock;
        if reused then
          break;
      end;
      {$endif OSWINDOWS}
      cli.Close; // as THttpServerResp.Execute cleanup
      CheckEqual(FakeTlsDestroyed, 1, 'tls released');
      {$ifdef OSWINDOWS}
      CheckEqual(FakeTlsSocketClosed, 1, 'no close_notify after Abort');
      if reused then
        Check(other[i].Sock.GetName(addr) = nrOk, 'reused handle not closed')
      else
        AddConsole('CrtSocketAbort: handle not reused');
      {$else}
      CheckEqual(FakeTlsSocketClosed, 0, 'POSIX Abort does not close');
      {$endif OSWINDOWS}
    finally
      cli.Free;
      {$ifdef OSWINDOWS}
      for i := 0 to high(other) do
        other[i].Free;
      {$endif OSWINDOWS}
    end;
    // 2. Abort releasing a blocking recv() in another thread
    FakeTlsSocketClosed := 0;
    FakeTlsDestroyed := 0;
    FakeTlsReceiving := 0;
    cli := TFakeTlsCrtSocket.Open('127.0.0.1', srv.Port, nlTcp, 5000);
    try
      TFakeTlsCrtSocket(cli).SetFakeTls;
      th := TLoggedWorkThread.Create(TSynLog, 'abortrecv', cli,
        CrtSocketAbortRecv, {suspended=}false, {ManualWaitForAndFree=}true);
      try
        i := 0;
        while (FakeTlsReceiving = 0) and
              (i < 500) do
        begin
          SleepHiRes(10); // wait for the thread to enter Receive()
          inc(i);
        end;
        CheckEqual(FakeTlsReceiving, 1, 'recv entered');
        SleepHiRes(50); // let the thread actually block in recv()
        cli.Abort;
        th.WaitFor;
      finally
        th.Free;
      end;
      // TrySockRecv() did call Close within the thread, not cli.Free below
      CheckEqual(FakeTlsDestroyed, 1, 'recv tls released');
      {$ifdef OSWINDOWS}
      CheckEqual(FakeTlsSocketClosed, 1, 'recv no close_notify after Abort');
      {$endif OSWINDOWS}
    finally
      cli.Free;
    end;
  finally
    srv.Free;
  end;
end;

{$ifdef OSWINDOWS}

procedure TNetworkProtocols.WinIocpLog(Level: TSynLogLevel;
  const Format: RawUtf8; const Args: array of const; Instance: TObject);
begin
  if PosEx('unsub closesocket=', Format) > 0 then
    LockedInc32(@iocpclosed); // one logged close from FinishNext()
  //TSynLogTestLog.Add.Log(Level, Format, Args, Instance);
end;

procedure TNetworkProtocols.WinIocpWorker(Sender: TObject);
var
  ev: TWinIocpEvent;
  bytes: cardinal;
  iocp: TWinIocp;
  sub: PWinIocpSubscription;
begin
  iocp := TWinIocp(Sender);
  while not iocpstop do
  begin
    sub := iocp.GetNext(50, ev, bytes);
    if sub <> nil then
      iocp.FinishNext(sub);
  end;
end;

procedure TNetworkProtocols.DoWinIocpUnsubscribe(Sender: TObject);
const
  LOOPS = 1000;
  WORKERS = 4;
var
  srv: TCrtSocket;
  iocp: TWinIocp;
  th: array[0 .. WORKERS - 1] of TLoggedWorkThread;
  kept: array of TNetSocket;
  cli, acc, next: TNetSocket;
  sub: PWinIocpSubscription;
  addr: TNetAddr;
  i, n, alive: PtrInt;
begin
  srv := TCrtSocket.Bind('127.0.0.1:0'); // ephemeral port
  try
    iocpclosed := 0;
    iocpstop := false;
    FillCharFast(th, SizeOf(th), 0);
    iocp := TWinIocp.Create(WORKERS, [wioUnsubscribeShutdownSocket]);
    try
      iocp.OnLog := WinIocpLog;
      for i := 0 to high(th) do
        th[i] := TLoggedWorkThread.Create(TSynLog, 'iocp', iocp,
          WinIocpWorker, {suspended=}false, {ManualWaitForAndFree=}true);
      SetLength(kept, LOOPS);
      n := 0;
      for i := 0 to LOOPS - 1 do
      begin
        fOwner.DoLog(sllDebug, 'WinIocpUnsubscribe #%', [i]);
        if (NewSocket(cLocalHost, srv.Port, nlTcp, {bind=}false,
              0, 1000, 1000, 0, cli) <> nrOk) or
           (srv.Sock.Accept(acc, addr, {async=}false) <> nrOk) then
          break;
        // as mormot.net.async: a 'next' wieRecv is pending after ProcessRead,
        // then the server closes the connection and Unsubscribe() posts its
        // own 'unsub' wieRecv on the very same subscription
        sub := iocp.Subscribe(acc, 1);
        iocp.PrepareNext('next', sub, wieRecv);
        iocp.Unsubscribe(sub);
        cli.Close; // both wieRecv complete, maybe on two threads at once
        // a new connection may reuse the handle: it should never be closed
        if (NewSocket(cLocalHost, srv.Port, nlTcp, {bind=}false,
              0, 1000, 1000, 0, next) <> nrOk) or
           (srv.Sock.Accept(kept[n], addr, {async=}false) <> nrOk) then
          break;
        inc(n);
        next.Close;
      end;
      CheckEqual(n, LOOPS, 'connections');
      i := 0;
      while (iocpclosed < n) and
            (i < 500) do
      begin
        SleepHiRes(10); // wait for all closesocket() in GetNext()
        inc(i);
      end;
      SleepHiRes(100); // a second closesocket() would happen now
      alive := 0;
      for i := 0 to n - 1 do
        if kept[i].GetName(addr) = nrOk then
        begin
          inc(alive);
          kept[i].Close;
        end;
      CheckEqual(iocpclosed, n, 'one closesocket per connection');
      CheckEqual(alive, n, 'no other connection closed');
    finally
      iocpstop := true;
      for i := 0 to high(th) do
        if th[i] <> nil then
        begin
          th[i].WaitFor;
          th[i].Free;
        end;
      iocp.Free;
    end;
  finally
    srv.Free;
  end;
end;

procedure TNetworkProtocols.DoWinIocpDrain(Sender: TObject);
var
  srv: TCrtSocket;
  iocp, forwarded: TWinIocp;
  cli, acc: TNetSocket;
  sub: PWinIocpSubscription;
  addr: TNetAddr;
  ev: TWinIocpEvent;
  bytes: cardinal;
  deadline: Int64;
  received, pending: RawByteString;

  function Connect: boolean;
  begin
    result := false;
    if not Check(NewTcpClientSocket(cLocalHost, srv.Port, 5000, cli) = nrOk,
        'client connect') or
       not Check(neRead in srv.Sock.WaitFor(5000, [neRead]), 'accept ready') or
       not Check(srv.Sock.Accept(acc, addr, {async=}false) = nrOk,
         'accept') then
      exit;
    sub := iocp.Subscribe(acc, 1);
    if not Check(sub <> nil, 'subscribe') then
      exit;
    acc := nil; // now owned by iocp
    result := true;
  end;

  function CheckCopiedSend: boolean;
  const
    DATA: RawByteString = 'owned'#0#13#10'IOCP send';
  var
    done: PWinIocpSubscription;
    dataCopy: RawByteString;
  begin
    result := false;
    FastSetRawByteString(dataCopy, pointer(DATA), length(DATA));
    if not Check(iocp.PrepareNext('copy', sub, wieSend, pointer(dataCopy),
        length(dataCopy), nil, {copySend=}true), 'post copied send') then
      exit;
    FillCharFast(pointer(dataCopy)^, length(dataCopy), $ff);
    dataCopy := ''; // simulate fWr reuse while the completion is outstanding
    done := iocp.GetNext(5000, ev, bytes);
    if not Check(done <> nil, 'send completion') then
      exit;
    try
      if not Check(done = sub, 'send subscription') or
         not Check(ev = wieSend, 'send event') or
         not CheckEqual(bytes, length(DATA), 'completed bytes') then
        exit;
    finally
      iocp.FinishNext(done);
    end;
    SetLength(received, length(DATA));
    if not Check(cli.RecvAll(5000, pointer(received), length(DATA)) = nrOk,
        'receive copied send') then
      exit;
    result := CheckEqual(received, DATA, 'immutable send bytes');
  end;

begin
  cli := nil;
  acc := nil;
  iocp := nil;
  forwarded := nil;
  srv := TCrtSocket.Bind('127.0.0.1:0');
  try
    iocp := TWinIocp.Create(1, [wioUnsubscribeShutdownSocket]);
    forwarded := TWinIocp.Create(1);
    if not Connect then
      exit;
    // as when an IOCP worker forwards wieSend to the server's writer queue
    if not Check(forwarded.Enqueue(sub, wieSend), 'forward completion') or
       not Check(iocp.Unsubscribe(sub), 'retire subscription') then
      exit;
    cli.ShutdownAndClose({rdwr=}true);
    cli := nil;
    deadline := GetTickCount64 + 5000;
    while (iocp.Posted <> 0) and
          (GetTickCount64 < deadline) do
    begin
      sub := iocp.GetNext(50, ev, bytes);
      if sub <> nil then
        iocp.FinishNext(sub);
    end;
    CheckEqual(iocp.Posted, 0, 'original completions drained');
    CheckEqual(iocp.Count, 1, 'forwarded completion still owns subscription');
    FreeAndNil(forwarded); // must release the last reference in original port
    if not CheckEqual(iocp.Count, 0, 'forwarded completion released') then
      exit;
    // reuse the same send slot after its completion
    if not Connect or
       not CheckCopiedSend or
       not CheckCopiedSend then
      exit;
    // a real pending zero-byte receive is canceled by closing the owned
    // socket at queue destruction, without dispatching an application callback
    if not Check(iocp.PrepareNext('drain', sub, wieRecv), 'pending receive') then
      exit;
    CheckEqual(iocp.Posted, 1, 'one outstanding I/O');
    FreeAndNil(iocp);
    Check(cli.RecvWait(5000, received) = nrClosed, 'owned socket closed');
    cli.ShutdownAndClose({rdwr=}true);
    cli := nil;
    // also destroy the queue with an unconsumed send completion: its private
    // copy must survive the original buffer, including on cancellation
    iocp := TWinIocp.Create(1, [wioUnsubscribeShutdownSocket]);
    if not Connect then
      exit;
    SetLength(pending, 32 shl 10);
    FillCharFast(pointer(pending)^, length(pending), $a5);
    if not Check(iocp.PrepareNext('cancel', sub, wieSend, pointer(pending),
        length(pending), nil, {copySend=}true), 'post send before destroy') then
      exit;
    pending := '';
    CheckEqual(iocp.Posted, 1, 'outstanding send completion');
    FreeAndNil(iocp);
  finally
    forwarded.Free; // original owner is still alive
    iocp.Free;
    cli.ShutdownAndClose({rdwr=}true);
    acc.ShutdownAndClose({rdwr=}true);
    srv.Free;
  end;
end;

{$endif OSWINDOWS}

var
  // how many TCountedStringStream have been released, to validate that
  // SetOutStream(aOwned=true) does free the stream - and aOwned=false does not
  outstreamfreed: integer;
  outpipe: TAsyncPipeStream; // borrowed by /pipe until its response completes

type
  // a non-blocking TStream which is deliberately not a TPipeStreamAbstract
  TAsyncPipeReadStream = class(TStreamWithNoSeek)
  public
    Pipe: TAsyncPipeStream; // borrowed: the test owns the actual pipe
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

  // a stream which does count its own destruction, from the server threads
  TCountedStringStream = class(TRawByteStringStream)
  public
    destructor Destroy; override;
  end;

  // a readable stream which raises on Position/Seek, and does NOT descend
  // from TStreamWithNoSeek: SetOutStream() should detect it the hard way -
  // note that GetPosition is overriden for FPC only, because Delphi has no
  // such virtual method and does call Seek(0, soCurrent) instead
  TRaiseSeekStream = class(TRawByteStringStream)
  protected
    {$ifdef FPC}
    function GetPosition: Int64; override;
    {$endif FPC}
  public
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

  // a readable stream which does answer its position, but can not jump to
  // any other one: only ContentFromStream() will notice, on the actual Seek()
  TNoJumpStream = class(TRawByteStringStream)
  public
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

  // a stream which does raise in Read(), e.g. a broken database connection
  TRaiseReadStream = class(TRawByteStringStream)
  public
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

  // a readable stream which does not support any Seek(), e.g. like a pipe:
  // used to validate the SetOutStream() 'Accept-Ranges: none' fallback
  TNoSeekReadStream = class(TStreamWithNoSeek)
  protected
    fData: RawByteString;
  public
    constructor Create(const aData: RawByteString); reintroduce;
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

  // simulate e.g. a full disk: raise EWriteError after 64KB
  TFailingStream = class(TStream)
  protected
    fWritten: Int64;
  public
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

  // consume a TPipeStream body while the server is still receiving it
  TPipeConsumerThread = class(TThreadAbstract)
  protected
    fPipe: TPipeStream;
    fExpected: Int64;
    fReceived: RawByteString;
    procedure Execute; override;
  public
    constructor Create(aPipe: TPipeStream; aExpected: Int64); reintroduce;
    property Received: RawByteString
      read fReceived;
  end;

  // the server-owned input stream also owns its consumer, including on abort
  TBodyDownloadPipe = class(TPipeStream)
  protected
    fConsumer: TPipeConsumerThread;
  public
    constructor Create(aExpected: Int64); reintroduce;
    destructor Destroy; override;
    function Finish: RawByteString;
  end;

function TAsyncPipeReadStream.Read(var Buffer; Count: Longint): Longint;
begin
  result := Pipe.Read(Buffer, Count);
end;

destructor TCountedStringStream.Destroy;
begin
  LockedInc32(@outstreamfreed); // released from the server thread
  inherited Destroy;
end;

function TRaiseSeekStream.Write(const Buffer; Count: Longint): Longint;
begin
  result := RaiseStreamError(self, 'Write (read-only)');
end;

function TRaiseSeekStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin // also called by the Position property on Delphi
  result := RaiseStreamError(self, 'Seek');
end;

{$ifdef FPC}
function TRaiseSeekStream.GetPosition: Int64;
begin // on FPC, the Position property does not call Seek()
  result := RaiseStreamError(self, 'GetPosition');
end;
{$endif FPC}

function TRaiseReadStream.Read(var Buffer; Count: Longint): Longint;
begin
  result := RaiseStreamError(self, 'Read');
end;

function TNoJumpStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  if (Offset = 0) and
     (Origin = soCurrent) then
    result := inherited Seek(Offset, Origin) // just reading the position
  else
    result := RaiseStreamError(self, 'Seek with jump');
end;

constructor TNoSeekReadStream.Create(const aData: RawByteString);
begin
  inherited Create;
  fData := aData;
  fSize := length(aData);
end;

function TNoSeekReadStream.Read(var Buffer; Count: Longint): Longint;
begin
  result := fSize - fPosition;
  if result > Count then
    result := Count;
  if result <= 0 then
  begin
    result := 0;
    exit;
  end;
  MoveFast(PByteArray(fData)[fPosition], Buffer, result);
  inc(fPosition, result);
end;

function TFailingStream.Read(var Buffer; Count: Longint): Longint;
begin
  result := 0; // never read from, but avoid an abstract method
end;

function TFailingStream.Write(const Buffer; Count: Longint): Longint;
begin
  inc(fWritten, Count);
  if fWritten > 65536 then
    raise EWriteError.Create('TFailingStream: simulated full disk');
  result := Count;
end;

function TFailingStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  result := 0;
end;

constructor TPipeConsumerThread.Create(aPipe: TPipeStream; aExpected: Int64);
begin
  fPipe := aPipe;
  fExpected := aExpected;
  inherited Create({suspended=}false);
end;

procedure TPipeConsumerThread.Execute;
var
  ms: TRawByteStringStream;
  tmp: TBuffer64K;
  n: integer;
begin
  // the server Write() blocks on a full pipe, so this thread is what makes
  // the whole upload advance - it stops once the announced size is reached
  ms := TRawByteStringStream.Create;
  try
    while ms.Size < fExpected do
    begin
      n := fPipe.Read(tmp, SizeOf(tmp));
      if n <= 0 then
        break; // timeout, or Abort from TBodyDownloadPipe.Destroy
      ms.WriteBuffer(tmp, n);
    end;
    fReceived := ms.DataString;
  finally
    ms.Free;
  end;
end;

constructor TBodyDownloadPipe.Create(aExpected: Int64);
begin
  inherited Create; // 64KB buffer, much less than the body
  // bound both waits so a regression of #543 fails instead of hanging the suite
  WriteTimeout := 30000;
  ReadTimeout := 30000;
  fConsumer := TPipeConsumerThread.Create(self, aExpected);
end;

destructor TBodyDownloadPipe.Destroy;
begin
  if fConsumer <> nil then
  begin
    Abort; // wake any pending Read() while the pipe/events are still alive
    fConsumer.WaitFor;
    FreeAndNil(fConsumer);
  end;
  inherited Destroy;
end;

function TBodyDownloadPipe.Finish: RawByteString;
begin
  // all input bytes have been written before OnRequest is called
  fConsumer.WaitFor;
  result := fConsumer.Received;
  FreeAndNil(fConsumer);
end;

function TNetworkProtocols.DoBodyDownload(const aUrl, aMethod, aInHeaders,
  aInContentType, aRemoteIP: RawUtf8; aContentLength: Int64): TStream;
begin
  result := nil;
  bodyeventlen := aContentLength;
  if aUrl = '/mem' then
    exit; // in-memory Content fallback
  if aUrl = '/ram' then
    result := TRawByteStringStream.Create // not a file: no InContent name
  else if aUrl = '/pipe' then
    result := TBodyDownloadPipe.Create(aContentLength)
  else if aUrl = '/fail' then
    result := TFailingStream.Create
  else
  begin
    check(DirectoryExists(TempDir), 'tempdir4');
    bodyfile := MakeString([TempDir, 'body', InterlockedIncrement(bodyseq)]);
    if FileExists(bodyfile) then
      Check(DeleteFile(bodyfile), 'delete old body');
    // fmShareRead is needed because the stream is still open (as
    // InContentStream) when the request reads the spool file by its name
    if aUrl = '/del' then
      // this stream removes its own file: no rfContentFileNameNeedDelete
      result := TFileStreamEventuallyDelete.Create(bodyfile,
        fmCreate or fmShareRead)
    else if aUrl = '/keep' then
    begin
      // this callback takes ownership of the spool file: neither the stream
      // nor the server should delete it
      result := TFileStreamEventuallyDelete.Create(bodyfile,
        fmCreate or fmShareRead);
      TFileStreamEventuallyDelete(result).DeleteFileOnDestroy := false;
    end
    else
      result := TFileStreamEx.Create(bodyfile, fmCreate or fmShareRead);
  end;
  LockedInc32(@bodystreamed); // increment last: the tests poll on this counter
end;

type
  THttpBodyDownloadConnection = class(THttpAsyncServerConnection)
  protected
    function OnRead: TPollAsyncSocketOnReadWrite; override;
  public
    MemBodyHandle: TConnectionAsyncHandle;
    MemBodyReleased: boolean;
  end;

function THttpBodyDownloadConnection.OnRead: TPollAsyncSocketOnReadWrite;
begin
  // AfterWrite has reset the HTTP state, but Prepare has not yet recycled
  // the previous request: check its body without racing the server thread.
  if (MemBodyHandle = Handle) and
     (fHttp.State = hrsGetCommand) and
     (fRequest <> nil) and
     (fRequest.Url = '/mem') then
    MemBodyReleased := fRequest.InContent = '';
  result := inherited OnRead;
end;

function TNetworkProtocols.DoBodyRequest(Ctxt: THttpServerRequestAbstract): cardinal;
var
  conn: THttpBodyDownloadConnection;
  ct: RawUtf8;
  received: RawByteString;
  fn: TFileName;
  fs: TFileStreamEx;
  dec: THttpMultiPartDecoder;
  ms: TRawByteStringStream;
  h: cardinal;
begin
  conn := nil;
  if Ctxt.Connection is THttpAsyncServerConnection then
    conn := Ctxt.Connection as THttpBodyDownloadConnection;
  result := HTTP_SUCCESS;
  if Ctxt.Url = '/mem' then
  begin
    // default in-memory process, since DoBodyDownload returned nil
    CheckEqual(Ctxt.InContentType, bodytype, 'mem typ');
    Check(Ctxt.InContentStream = nil, 'mem no stream');
    h := crc32cHash(Ctxt.InContent);
    CheckEqual(h, bodyhash, 'mem hash');
    if conn <> nil then
    begin
      conn.MemBodyHandle := conn.Handle;
      conn.MemBodyReleased := false;
    end;
  end
  else if Ctxt.Url = '/pipe' then
  begin
    // join the consumer of this request before reading its result
    CheckEqual(Ctxt.InContent, '', 'pipe no content');
    if not Check(Ctxt.InContentStream is TBodyDownloadPipe, 'pipe stream') then
    begin
      result := HTTP_SERVERERROR;
      exit;
    end;
    received := TBodyDownloadPipe(Ctxt.InContentStream).Finish;
    CheckEqual(length(received), bodyeventlen, 'pipe len');
    h := crc32cHash(received);
    CheckEqual(h, bodyhash, 'pipe hash');
  end
  else if Ctxt.Url = '/ram' then
  begin
    // the event returned a stream which is not a file: no InContent name, but
    // the stream itself is available to this request as InContentStream
    CheckEqual(Ctxt.InContentType, bodytype, 'ram typ');
    CheckEqual(Ctxt.InContent, '', 'ram no content');
    Check(Ctxt.InContentStream <> nil, 'ram stream');
    Check(Ctxt.InContentStream.InheritsFrom(TRawByteStringStream), 'ram class');
    // a seekable stream is rewinded, so can be read back from here
    CheckEqual(Ctxt.InContentStream.Position, 0, 'ram rewind');
    ms := TRawByteStringStream.Create;
    try
      StreamCopyUntilEnd(Ctxt.InContentStream, ms);
      h := crc32cHash(ms.DataString);
    finally
      ms.Free;
    end;
    CheckEqual(h, bodyhash, 'ram hash');
  end
  else
  begin
    if (conn <> nil) and
       (Ctxt.Url = '/del') then
    begin
      CheckEqual(conn.MemBodyHandle, conn.Handle, 'mem keep-alive reused');
      Check(conn.MemBodyReleased, 'mem request body released');
    end;
    // the body has been spooled into a local temporary file
    CheckEqual(Ctxt.InContentType, STATICFILE_CONTENT_TYPE, 'static typ');
    Check(FindNameValue(Ctxt.InHeaders, 'CONTENT-TYPE:', ct), 'headers typ');
    CheckEqual(ct, bodytype, 'original typ');
    Utf8ToFileName(Ctxt.InContent, fn); // as ProcessStaticFile does
    Check(fn = bodyfile, 'spool name');
    Check(FileExists(fn), 'spool exists');
    if Ctxt.Url = '/mp' then
    begin
      // decode a multipart body directly from the spooled file - see #292
      fs := TFileStreamEx.CreateRead(fn);
      try
        dec := THttpMultiPartDecoder.CreateFromContentType(fs, ct);
        try
          Check(dec.NextPart, 'mp part');
          CheckEqual(dec.Name, 'field', 'mp name');
          ms := TRawByteStringStream.Create;
          try
            StreamCopyUntilEnd(dec.Content, ms);
            h := crc32cHash(ms.DataString);
            CheckEqual(h, bodyhash, 'mp hash');
          finally
            ms.Free;
          end;
          Check(dec.Close, 'mp close');
        finally
          dec.Free;
        end;
      finally
        fs.Free;
      end;
    end
    else
    begin
      received := StringFromFile(fn);
      h := crc32cHash(received);
      CheckEqual(h, bodyhash, 'spool hash');
      // the spool stream is still open, rewinded, and readable from here
      Check(Ctxt.InContentStream <> nil, 'spool stream');
      Check(Ctxt.InContentStream.InheritsFrom(TFileStreamEx), 'spool class');
      CheckEqual(Ctxt.InContentStream.Position, 0, 'spool rewind');
      ms := TRawByteStringStream.Create;
      try
        StreamCopyUntilEnd(Ctxt.InContentStream, ms);
        CheckEqual(crc32cHash(ms.DataString), bodyhash, 'spool stream hash');
      finally
        ms.Free;
      end;
    end;
  end;
  Ctxt.OutContent := Make(['ok ', CardinalToHexShort(h)]);
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
end;

function TNetworkProtocols.DoRangeRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  if Ctxt.Url = '/small' then
    result := Ctxt.SetOutFile(rangesmall, {Handle304NotModified=}false,
      BINARY_CONTENT_TYPE)
  else
    result := Ctxt.SetOutFile(rangefile, {Handle304NotModified=}false,
      BINARY_CONTENT_TYPE);
end;

procedure TNetworkProtocols.DoHttpFileRange(Sender: TObject);
var
  srv: THttpServerSocketGeneric;
  clt: THttpClientSocket;
  fam: integer;
  data: RawByteString; // not RawUtf8: RandomWinAnsi() is no UTF-8 content
  datahash: cardinal;
  hosthead: RawUtf8;

  procedure RawRange(const range, expected, context: RawUtf8;
    expectedlength: Int64 = -1; const expectedcontentrange: RawUtf8 = '';
    const url: RawUtf8 = '/file');
  var
    raw: TCrtSocket;
    cmd, len, contentrange: RawUtf8;
    contentranges: integer;
  begin
    // THttpClientSocket.RangeStart is an Int64, so such an offset needs to be
    // sent from a raw socket - with a timeout, so that a regression of the
    // send loop shows up as a failure here instead of hanging the whole suite
    raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    try
      raw.CreateSockIn; // needed for proper SockRecvLn() below
      raw.SockSend(['GET ', url, ' HTTP/1.1']);
      raw.SockSend(hosthead);
      raw.SockSend(['Range: bytes=', range]);
      raw.SockSend('Connection: close');
      raw.SockSendCRLF; // void line: end of headers
      raw.SockSendFlush;
      cmd := '';
      raw.SockRecvLn(cmd);
      CheckUtf8(PosEx(expected, cmd) > 0, '% [%] got %', [context, range, cmd]);
      if (expectedlength < 0) and
         (expectedcontentrange = '') then
        exit;
      len := '';
      contentrange := '';
      contentranges := 0;
      repeat
        cmd := '';
        raw.SockRecvLn(cmd);
        if IdemPChar(pointer(cmd), 'CONTENT-LENGTH: ') then
          len := copy(cmd, 17, 30)
        else if IdemPChar(pointer(cmd), 'CONTENT-RANGE: ') then
        begin
          contentrange := copy(cmd, 16, 100);
          inc(contentranges);
        end;
      until cmd = ''; // end of response headers
      // the announced body size should never exceed the actual file content
      if expectedlength >= 0 then
        CheckUtf8(GetInt64(pointer(len)) = expectedlength,
          '% [%] length=% expected=%', [context, range, len, expectedlength]);
      if expectedcontentrange <> '' then
      begin
        CheckUtf8(contentrange = expectedcontentrange,
          '% [%] content-range=% expected=%',
          [context, range, contentrange, expectedcontentrange]);
        CheckUtf8(contentranges = 1, '% [%] % content-range headers',
          [context, range, contentranges]);
      end;
    finally
      raw.Free;
    end;
  end;

begin
  // this file is bigger than HttpContentFromFileSizeInMemory, so that it is
  // served from a ContentStream by the send loop - which is where an invalid
  // range used to announce more bytes than the file actually holds
  data := RandomWinAnsi(3 shl 20); // 3MB
  CheckEqual(length(data), 3 shl 20, 'range data');
  datahash := crc32cHash(data);
  // use a temporary file, not WorkDir: other background tests do scan that
  // folder (e.g. the TFTP server root), and would see this one appear
  check(DirectoryExists(TempDir), 'tempdir5');
  rangefile := TempDir + 'range';
  Check(FileFromString(data, rangefile), 'range file');
  // a file smaller than the error page which a 416 sends instead of it
  rangesmall := TempDir + 'rangesmall';
  Check(FileFromString('x', rangesmall), 'range small file');
  try
    for fam := 0 to 1 do
    begin
      // validate both socket server families with the very same steps
      if fam = 0 then
        srv := THttpServer.Create('8893', nil, nil, 'filerange', 2)
      else
        srv := THttpAsyncServer.Create('8894', nil, nil, 'filerange', 2);
      try
        Join(['Host: 127.0.0.1:', srv.SockPort], hosthead);
        srv.OnRequest := DoRangeRequest;
        srv.WaitStarted(10);
        // an offset which does not fit in an Int64 should be rejected as 416,
        // not wrap into a negative offset and pass the ValidateRange() check
        RawRange('18446744073709551615-', ' 416 ', 'high qword');
        RawRange('99999999999999999999999999-', ' 416 ', 'above qword');
        // a plain out-of-range offset was already rejected, and still is
        RawRange('4194304-', ' 416 ', 'above size');
        // RFC 9110 #15.5.17: a 416 SHOULD tell the current representation size
        RawRange('4194304-', ' 416 ', 'above size range', -1,
          'bytes */' + Int64ToUtf8(3 shl 20));
        // the range should not be validated again against the error page:
        // a 1 byte file would have its 'bytes=1-' range accepted by the HTML
        // error body, with a second and wrong Content-Range: header
        RawRange('1-', ' 416 ', 'small file', -1, 'bytes */1', '/small');
        // a huge END offset is valid: it should be truncated to the actual
        // file size, and not overflow the RangeOffset + RangeLength check
        RawRange('100-18446744073709551615', ' 206 ', 'huge end',
          (3 shl 20) - 100);
        RawRange('0-18446744073709551615', ' 206 ', 'huge end from 0', 3 shl 20);
        // the server must still serve regular requests after those rejections
        clt := THttpClientSocket.Open('127.0.0.1', srv.SockPort);
        try
          clt.RangeStart := 100;
          clt.RangeEnd := 199;
          CheckEqual(clt.Get('/file'), HTTP_PARTIALCONTENT, 'range status');
          CheckEqual(length(clt.Content), 100, 'range length');
          CheckEqual(clt.Content, copy(data, 101, 100), 'range content');
          CheckEqual(clt.Get('/file'), HTTP_SUCCESS, 'full status');
          CheckEqual(length(clt.Content), length(data), 'full length');
          CheckEqual(crc32cHash(clt.Content), datahash, 'full content');
        finally
          clt.Free;
        end;
      finally
        srv.Free;
      end;
    end;
  finally
    Check(DeleteFile(rangefile), 'range file deleted');
    Check(DeleteFile(rangesmall), 'range small file deleted');
  end;
end;

type
  TOutStreamJson = class(TPersistent)
  protected
    fValues: TRawUtf8DynArray;
  published
    property Values: TRawUtf8DynArray
      read fValues write fValues;
  end;

function TNetworkProtocols.DoOutStreamRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  ms: TNoSeekReadStream;
  tmp: RawByteString;
  req: THttpServerRequest;
  reader: TAsyncPipeReadStream;
  obj: TOutStreamJson;
  small: RawUtf8;
  s: TStream;
begin
  result := HTTP_SUCCESS;
  if (Ctxt.Url = '/json-small') or
     (Ctxt.Url = '/json-large') or
     (Ctxt.Url = '/json-object') or
     (Ctxt.Url = '/json-replaced') then
  begin
    req := Ctxt as THttpServerRequest;
    if Ctxt.Url = '/json-object' then
    begin
      obj := TOutStreamJson.Create;
      try
        obj.Values := outjson;
        result := req.SetOutJson(obj);
      finally
        obj.Free;
      end;
    end
    else if Ctxt.Url = '/json-large' then
      result := req.SetOutJson(@outjson, TypeInfo(TRawUtf8DynArray))
    else
    begin
      if Ctxt.Url = '/json-replaced' then
        if (req.SetOutJson(@outjson, TypeInfo(TRawUtf8DynArray)) <> HTTP_SUCCESS) or
           (Ctxt.OutContentStream = nil) then
        begin
          result := HTTP_SERVERERROR;
          exit;
        end;
      small := 'small';
      result := req.SetOutJson(@small, TypeInfo(RawUtf8));
    end;
    // check the representation before the http send loop can consume it
    s := Ctxt.OutContentStream;
    if s = nil then
      Ctxt.SetOutCustomHeader(['X-Json-Storage: text'])
    else if (s is TRawByteStringStream) and
            (s.Position = 0) and
            (hosOwned in Ctxt.OutContentStreamOptions) and
            (Ctxt.OutContent = '') then
      Ctxt.SetOutCustomHeader(['X-Json-Storage: stream'])
    else
      result := HTTP_SERVERERROR;
  end
  else if (Ctxt.Url = '/pipe') or
          (Ctxt.Url = '/chunkpipe') then
  begin
    req := Ctxt as THttpServerRequest;
    if not (req.Server is THttpAsyncServer) or
       (outpipe <> nil) then
    begin
      result := HTTP_SERVERERROR;
      exit;
    end;
    outpipe := TAsyncPipeStream.Create(THttpAsyncServer(req.Server).Async,
      req.AsyncHandle, 0, 512); // eight bufferfuls: enough readiness edges
    if Ctxt.Url = '/pipe' then
      outpipe.ExpectedSize := 4096;
    reader := TAsyncPipeReadStream.Create;
    reader.Pipe := outpipe;
    result := req.SetOutStream(reader, [hosOwned, hosNonBlocking],
      BINARY_CONTENT_TYPE, outpipe.ExpectedSize);
  end
  else if Ctxt.Url = '/nonblocking' then
    result := Ctxt.SetOutStream(TRawByteStringStream.Create('123'),
      [hosOwned, hosNonBlocking], BINARY_CONTENT_TYPE, 3)
  else if Ctxt.Url = '/ram' then
    // the regular case: a stream owned by the server, released once sent
    Ctxt.SetOutStream(TCountedStringStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE)
  else if Ctxt.Url = '/keep' then
  begin
    // this stream belongs to the test, and should survive the response
    outkept.Position := 0;
    Ctxt.SetOutStream(outkept, [], BINARY_CONTENT_TYPE);
  end
  else if Ctxt.Url = '/noseek' then
    // a stream which can not Seek(): no Range: support, but still served
    Ctxt.SetOutStream(TNoSeekReadStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE)
  else if Ctxt.Url = '/half' then
    // an explicit length, shorter than what the stream could supply
    Ctxt.SetOutStream(TCountedStringStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE, length(outdata) shr 1)
  else if Ctxt.Url = '/replaced' then
  begin
    // a second SetOutStream() call should release the first stream at once
    Ctxt.SetOutStream(TCountedStringStream.Create('discarded'), [hosOwned]);
    Ctxt.SetOutStream(TCountedStringStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE);
  end
  else if Ctxt.Url = '/raise' then
  begin
    // a handler which fails after SetOutStream(): the error response should
    // never send that body, and the stream should not leak
    Ctxt.SetOutStream(TCountedStringStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE);
    raise EHttpServer.Create('SetOutStream regression test');
  end
  else if (Ctxt.Url = '/notfound') or
          (Ctxt.Url = '/routed') then
  begin
    // a handler answering a non-200 status from its own stream body: the
    // range must be ignored, and the body left untouched - /routed reaches
    // this very code through the TUriRouter, which has its own void body check
    Ctxt.SetOutStream(TCountedStringStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE);
    result := HTTP_NOTFOUND;
  end
  else if Ctxt.Url = '/noseekpos' then
  begin
    // a TStreamWithNoSeek partially consumed before SetOutStream(): it does
    // allow reading its position, so only the remainder is the body
    ms := TNoSeekReadStream.Create(outdata);
    SetLength(tmp, 1000);
    ms.Read(pointer(tmp)^, 1000); // consume the first 1000 bytes
    Ctxt.SetOutStream(ms, [hosOwned], BINARY_CONTENT_TYPE);
  end
  else if Ctxt.Url = '/norange' then
    // the same stream, but explicitly flagged as not serving any range
    // from a stream whose Position/Seek methods both raise
    Ctxt.SetOutStream(TRaiseSeekStream.Create(outdata), [hosOwned, hosNoRange],
      BINARY_CONTENT_TYPE, length(outdata))
  else if Ctxt.Url = '/failseek' then
    // a stream whose Position/Seek both raise, and which is not a
    // TStreamWithNoSeek: it needs an explicit length, and no Range: support
    Ctxt.SetOutStream(TRaiseSeekStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE, length(outdata))
  else if Ctxt.Url = '/failrange' then
    // a stream which does answer Position/Size, so its length and its
    // Range: support are detected, but whose actual Seek() does raise
    Ctxt.SetOutStream(TNoJumpStream.Create(outdata), [hosOwned],
      BINARY_CONTENT_TYPE)
  else if Ctxt.Url = '/offset' then
  begin
    // a stream supplied already positioned: only the remainder is the body
    outkept.Position := 1000;
    Ctxt.SetOutStream(outkept, [], BINARY_CONTENT_TYPE);
  end
  else if (Ctxt.Url = '/resume') or
          IsHead(Ctxt.Method) then
    // WGet() does call HEAD first, then GET with a Range: header
    Ctxt.SetOutStream(TRawByteStringStream.Create(outresume), [hosOwned],
      BINARY_CONTENT_TYPE)
  else if (Ctxt.Url = '/resume-dropped') and
          not outdropped then
  begin
    // ignore Range:, and close the first connection before any content
    outdropped := true;
    Ctxt.SetOutStream(TRawByteStringStream.Create, [hosOwned, hosNoRange],
      BINARY_CONTENT_TYPE, length(outresume));
  end
  else if (Ctxt.Url = '/resume-norange') or
          (Ctxt.Url = '/resume-dropped') then
    Ctxt.SetOutStream(TRawByteStringStream.Create(outresume),
      [hosOwned, hosNoRange], BINARY_CONTENT_TYPE)
  else
    result := HTTP_NOTFOUND;
end;

procedure TNetworkProtocols.DoOutStreamProgress(Sender: TStreamRedirect);
begin
  if Sender.ExpectedSize <> 0 then // may be unknown with file://
    CheckEqual(Sender.ExpectedSize, length(outresume), 'resume progress');
end;

procedure TNetworkProtocols.DoHttpOutStream(Sender: TObject);
var
  srv: THttpServerSocketGeneric;
  clt: THttpClientSocket;
  fam: integer;
  hosthead, ctr, jsonarray, jsonobject: RawUtf8;

  procedure CheckRestart(aClass: TStreamRedirectClass;
    dest: TRawByteStringStream; const hash: RawUtf8);
  var
    redirect: TStreamRedirect;
  begin
    redirect := aClass.Create(dest);
    try
      if dest <> nil then
        redirect.Append;
      redirect.WriteBuffer(pointer(outresume)^, 1000);
      redirect.Restart;
      redirect.WriteBuffer(pointer(outresume)^, 100);
      CheckEqual(redirect.Size, 100, 'restart size');
      CheckEqual(redirect.GetHash, hash, 'restart hash');
      if dest <> nil then
        CheckEqual(dest.DataString, copy(outresume, 1, 100), 'restart content');
    finally
      redirect.Free;
    end;
  end;

  procedure CheckResume(const url: RawUtf8; received: Int64;
    verifyhash: boolean = true);
  var
    params: THttpClientSocketWGet;
    dest, res: TFileName;
  begin
    dest := TempDir + 'wget-resume-test.bin';
    FileFromString(copy(outresume, 1, 10000), dest + '.part');
    params.Clear;
    params.Resume := true;
    params.KeepAlive := 5000;
    if verifyhash then
    begin
      params.Hasher := TStreamRedirectSha256;
      params.Hash := Sha256(outresume);
    end;
    params.OnProgress := DoOutStreamProgress;
    outdropped := false;
    try
      if received = 0 then
        res := params.WGet(url, dest) // e.g. file://
      else
        res := clt.WGet(url, dest, params);
    except
      on E: EHttpSocket do
        res := '';
    end;
    Check(wgsResume in params.OutSteps, 'resume');
    if received <> 0 then
      CheckEqual(clt.RangeStart, 0, 'resume range');
    if received < 0 then
      Check(res = '', 'resume failed')
    else if Check(res = dest, 'resume result') then
    begin
      Check(not (wgsDeleteFile in params.OutSteps), 'resume once');
      Check(EqualBuf(StringFromFile(dest), outresume), 'resume content');
      if received <> 0 then
        CheckEqual(clt.Http.ContentLength, received, 'resume received');
    end;
    DeleteFile(dest);
  end;

  procedure CheckNoRestart;
  var
    redirect: TStreamRedirect;
  begin
    // only WGet() could truncate its own stream
    redirect := TStreamRedirect.Create(TRawByteStringStream.Create('partial'));
    try
      redirect.Append;
      clt.RangeStart := redirect.Position;
      CheckEqual(clt.Request('/resume-norange', 'GET', 5000, '', '', '',
        {retry=}false, {instream=}nil, redirect), HTTP_SUCCESS);
      CheckEqual(redirect.Size, length(outresume) + 7, 'no restart');
    finally
      redirect.Free;
    end;
  end;

  function RawGet(const url, range: RawUtf8; out headers: RawUtf8;
    body: PRawByteString = nil; const accept: RawUtf8 = ''): RawUtf8;
  var
    raw: TCrtSocket;
    cmd, len: RawUtf8;
  begin
    // a raw socket with a timeout, so that a regression of the send loop shows
    // up as a failed assertion here instead of hanging the whole test suite
    raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    try
      raw.CreateSockIn; // needed for proper SockRecvLn() below
      raw.SockSend(['GET ', url, ' HTTP/1.1']);
      raw.SockSend(hosthead);
      if range <> '' then
        raw.SockSend(['Range: bytes=', range]);
      if accept <> '' then
        raw.SockSend(['Accept-Encoding: ', accept]);
      raw.SockSend('Connection: close');
      raw.SockSendCRLF; // void line: end of headers
      raw.SockSendFlush;
      result := '';
      raw.SockRecvLn(result); // the status line
      headers := '';
      repeat
        cmd := '';
        raw.SockRecvLn(cmd);
        if cmd <> '' then
          AppendLine(headers, [cmd]);
      until cmd = ''; // end of response headers
      if body = nil then
        exit;
      // actually read the body, so that a truncated one is detected here -
      // SockInRead() and not SockRecv(), since the headers above were read
      // through SockIn, whose buffer does already hold some body bytes
      len := '';
      FindNameValue(headers, 'CONTENT-LENGTH:', len);
      body^ := raw.SockInRead(GetInteger(pointer(len)));
    finally
      raw.Free;
    end;
  end;

  procedure InitJson;
  var
    i: PtrInt;
    value: RawUtf8;
    parts: TRawByteStringDynArray;
  begin
    // many small values exercise the regular json flush and promotion path
    SetLength(outjson, 1536);
    SetLength(parts, length(outjson) + 2);
    value := RawUtf8(StringOfChar('x', 2048));
    parts[0] := '[';
    for i := 0 to high(outjson) do
    begin
      outjson[i] := Make([i, ':', value]);
      if i = 0 then
        parts[i + 1] := Join(['"', outjson[i], '"'])
      else
        parts[i + 1] := Join([',"', outjson[i], '"']);
    end;
    parts[high(parts)] := ']';
    // independent expected content, not generated by the serializer under test
    jsonarray := Join(parts);
    jsonobject := Join(['{"Values":', jsonarray, '}']);
    Check(length(jsonarray) > 3 shl 20, 'json large payload');
  end;

  procedure CheckJson(const url, expected, storage: RawUtf8);
  begin
    CheckEqual(clt.Get(url, 30000), HTTP_SUCCESS, 'json status');
    CheckEqual(clt.HeaderGetValue('X-JSON-STORAGE'), storage, 'json storage');
    CheckEqual(clt.ContentType, JSON_CONTENT_TYPE_VAR, 'json type');
    CheckEqual(length(clt.Content), length(expected), 'json length');
    Check(clt.Content = expected, 'json content');
  end;

  function HeaderValue(const headers, name: RawUtf8): RawUtf8;
  begin
    result := ''; // needed before being supplied as a var parameter below
    FindNameValue(headers, pointer(name), result); // '' if not found
  end;

  procedure CheckJsonResponses;
  var
    opts: THttpServerOptions;
    status, headers: RawUtf8;
    body: RawByteString;
  begin
    // alternate small and large replies over the same keep-alive connection
    CheckJson('/json-small', '"small"', 'text');
    CheckJson('/json-large', jsonarray, 'stream');
    CheckJson('/json-small', '"small"', 'text');
    CheckJson('/json-object', jsonobject, 'stream');
    CheckJson('/json-replaced', '"small"', 'text');
    // keep the existing random-access response semantics for large json
    status := RawGet('/json-large', '131000-196999', headers, @body);
    CheckUtf8(PosEx(' 206 ', status) > 0, 'json range status %', [status]);
    CheckEqual(HeaderValue(headers, 'X-JSON-STORAGE:'), 'stream', 'json range storage');
    CheckEqual(HeaderValue(headers, 'CONTENT-RANGE:'),
      Make(['bytes 131000-196999/', length(jsonarray)]), 'json content-range');
    Check(body = copy(jsonarray, 131001, 66000), 'json range content');
    // the option must disable streaming without changing the json content
    opts := srv.Options;
    try
      srv.Options := opts + [hsoNoStreamJson];
      CheckJson('/json-large', jsonarray, 'text');
      CheckJson('/json-object', jsonobject, 'text');
      CheckJson('/json-small', '"small"', 'text');
    finally
      srv.Options := opts;
    end;
    // registered gzip alone does not prevent streaming, negotiation does
    status := RawGet('/json-large', '', headers, @body, 'gzip');
    CheckUtf8(PosEx(' 200 ', status) > 0, 'json gzip status %', [status]);
    CheckEqual(HeaderValue(headers, 'X-JSON-STORAGE:'), 'text', 'json gzip storage');
    CheckEqual(HeaderValue(headers, 'CONTENT-ENCODING:'), 'gzip', 'json gzip encoding');
    Check(GZRead(pointer(body), length(body)) = jsonarray, 'json gzip content');
    CheckJson('/json-large', jsonarray, 'stream');
  end;

  procedure CheckAsyncPipe(Chunked: boolean);
  var
    raw: TCrtSocket;
    line, headers, value, url: RawUtf8;
    data: RawByteString;
    pos, n: integer;
    deadline: Int64;

    procedure SendGet(const url, conn: RawUtf8);
    begin
      raw.SockSend(['GET ', url, ' HTTP/1.1']);
      raw.SockSend(hosthead);
      if (url = '/pipe') or
         (url = '/chunkpipe') then
        raw.SockSend('Range: bytes=0-9') // non-blocking is always sequential
      else
        raw.SockSend('Range: bytes=0-63'); // ordinary range after pipe completion
      raw.SockSend(['Connection: ', conn]);
      raw.SockSendCRLF;
      raw.SockSendFlush;
    end;

    function ReadHeader(const url, expected: RawUtf8): integer;
    begin
      line := '';
      try
        raw.SockRecvLn(line);
      except
        on E: ENetSock do
        begin
          CheckUtf8(false, 'pipe fam=% %: %', [fam, url, StringToUtf8(E.Message)]);
          raise; // preserve the original socket error and timeout
        end;
      end;
      CheckUtf8(PosEx(expected, line) > 0, 'pipe % status %', [url, line]);
      headers := '';
      repeat
        line := '';
        raw.SockRecvLn(line);
        if line <> '' then
          AppendLine(headers, [line]);
      until line = '';
      value := '';
      FindNameValue(headers, 'CONTENT-LENGTH:', value);
      if value = '' then
        result := -1
      else
        result := GetInteger(pointer(value));
    end;

  begin
    raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    try
      raw.CreateSockIn;
      if Chunked then
        url := '/chunkpipe'
      else
        url := '/pipe';
      SendGet(url, 'keep-alive');
      n := ReadHeader(url, ' 200 ');
      if Chunked then
      begin
        CheckEqual(n, -1, 'no content length');
        value := '';
        FindNameValue(headers, 'TRANSFER-ENCODING:', value);
        CheckEqual(value, 'chunked', 'chunked stream header');
      end
      else if not CheckEqual(n, 4096, 'pipe length') then
        exit;
      value := '';
      FindNameValue(headers, 'ACCEPT-RANGES:', value);
      CheckEqual(value, 'none', 'pipe no range');
      if not Check(outpipe <> nil, 'pipe created') then
        exit;
      if Chunked then
        SendGet('/ram', 'close'); // pipeline before the stream is complete
      pos := 0;
      deadline := GetTickCount64 + 5000;
      repeat
        n := outpipe.Write(outdata[pos + 1], 4096 - pos);
        if n < 0 then
          break;
        inc(pos, n);
        if n = 0 then
          SleepHiRes(1);
      until (pos = 4096) or
            (GetTickCount64 >= deadline);
      if not CheckEqual(pos, 4096, 'pipe produced') then
        exit;
      if Chunked then
      begin
        data := '';
        pos := 0;
        repeat
          line := '';
          raw.SockRecvLn(line);
          n := ParseHex0x(pointer(line), true);
          if not Check((n > 0) and
                       (n <= 4096 - pos), 'chunk size') then
            exit;
          data := data + raw.SockInRead(n);
          inc(pos, n);
          line := '';
          raw.SockRecvLn(line);
          CheckEqual(line, '', 'chunk crlf');
        until pos = 4096;
        outpipe.Finish; // wake the reader even if no payload remains
        line := '';
        raw.SockRecvLn(line);
        CheckEqual(line, '0', 'last chunk');
        line := '';
        raw.SockRecvLn(line);
        CheckEqual(line, '', 'last chunk crlf');
      end
      else
        data := raw.SockInRead(4096);
      CheckEqual(data, copy(outdata, 1, 4096), 'pipe content');
      if not Chunked then
        SendGet('/ram', 'close');
      if CheckEqual(ReadHeader('/ram after pipe', ' 206 '), 64, 'after pipe length') then
      begin
        CheckEqual(raw.SockInRead(64), copy(outdata, 1, 64), 'after pipe content');
        FreeAndNil(outpipe); // the following response confirms stream completion
      end;
    finally
      raw.Free;
    end;
  end;

  procedure CheckChunkBody(Http10, Aborted: boolean);
  var
    ctx: THttpRequestContext;
    pipe: TAsyncPipeStream;
    data: RawUtf8;
  begin
    FillCharFast(ctx, SizeOf(ctx), 0);
    ctx.Reset;
    ctx.CommandMethod := 'GET';
    pipe := TAsyncPipeStream.Create(nil, 0, 0, 4);
    try
      if Http10 then
        include(ctx.ResponseFlags, rfHttp10);
      CheckEqual(ctx.ContentFromStream(pipe, 0, -1, [hosNonBlocking]),
        HTTP_SUCCESS, 'unknown stream');
      Check(ctx.ProcessBody(ctx.Head, 4) = hrpWait, 'empty stream waits');
      CheckEqual(ctx.ContentLength, -1);
      if Aborted then
      begin
        pipe.Abort;
        Check(ctx.ProcessBody(ctx.Head, 4) = hrpAbort, 'abort is not eof');
        CheckEqual(ctx.Head.Len, 0, 'abort has no terminator');
        exit;
      end;
      data := 'ab'#0'c';
      CheckEqual(pipe.Write(pointer(data)^, 4), 4);
      pipe.Finish; // buffered bytes must still be readable
      CheckEqual(pipe.Write(pointer(data)^, 1), -1, 'write after finish');
      Check(ctx.ProcessBody(ctx.Head, 4) = hrpSend, 'drain finished pipe');
      ctx.Head.AsText(data);
      if Http10 then
        CheckEqual(data, 'ab'#0'c', 'http/1.0 raw body')
      else
        CheckEqual(data, '00000004'#13#10'ab'#0'c'#13#10, 'chunk frame');
      ctx.Head.Reset;
      if Http10 then
      begin
        Check(ctx.ProcessBody(ctx.Head, 4) = hrpDone, 'http/1.0 eof');
        Check(ctx.State = hrsResponseDone);
        CheckEqual(ctx.Head.Len, 0);
      end
      else
      begin
        Check(ctx.ProcessBody(ctx.Head, 4) = hrpSend, 'chunked eof');
        ctx.Head.AsText(data);
        CheckEqual(data, '0'#13#10#13#10, 'last frame');
      end;
      CheckEqual(ctx.ContentLength, 0, 'stream completed');
    finally
      ctx.Reset;
      pipe.Free;
    end;
  end;

  procedure WaitFreed(expected: integer; const context: RawUtf8);
  var
    endsec: cardinal;
  begin
    // the stream is released by the server thread, just after the last byte
    // has been sent: the client may notice the end of the body slightly before
    endsec := GetTickSec + 5;
    while (outstreamfreed < expected) and
          (GetTickSec < endsec) do
      SleepHiRes(1);
    CheckEqual(outstreamfreed, expected, context);
  end;

var
  status, headers: RawUtf8;
  res: integer;
  body: RawByteString;
  req: THttpServerRequest;
  ctx: THttpRequestContext;
  kept: TRawByteStringStream;
  hex: RawUtf8;
  fn: TFileName;
begin
  // no logging e.g. of the expected '/raise' tests below
  TSynLog.Family.ExceptionIgnore.AddSeveral(
    [EHttpServer, EHttpSocket, EStreamError]);
  outdata := RandomWinAnsi(3 shl 20); // 3MB, way above any socket buffer
  CheckEqual(length(outdata), 3 shl 20, 'outdata');
  CheckChunkBody(false, false);
  CheckChunkBody(true, false);
  CheckChunkBody(false, true);
  // validate stream guards without a server
  req := THttpServerRequest.Create(nil, 0, nil, 0, [], nil);
  try
    // a stream raising in Read() should be reported, not let escape: the
    // non-streaming servers have already started their response by then
    req.RespStatus := HTTP_SUCCESS;
    req.SetOutStream(TRaiseReadStream.Create('1234567890'), [hosOwned]);
    Check(not req.OutContentStreamToBuffer, 'buffer raise');
    CheckEqual(req.OutContent, '', 'buffer raise void');
    CheckEqual(req.RespStatus, HTTP_SERVERERROR, 'buffer raise status');
    Check(req.OutContentStream = nil, 'buffer raise freed');
    // ordinary streams still require a known length
    CheckEqual(req.SetOutStream(TRaiseSeekStream.Create('123'), [hosOwned]),
      HTTP_SERVERERROR, 'no length refused');
    Check(req.OutContentStream = nil, 'no length freed');
    CheckEqual(req.SetOutStream(TRawByteStringStream.Create('123'),
      [hosOwned, hosNonBlocking]), HTTP_SUCCESS, 'unknown non-blocking length');
    Check(not req.OutContentStreamToBuffer, 'unknown stream not bufferable');
    Check(req.OutContentStream = nil, 'unknown stream freed');
    req.RespStatus := HTTP_SUCCESS;
    CheckEqual(req.SetOutStream(TRawByteStringStream.Create('123'),
      [hosOwned, hosNonBlocking], BINARY_CONTENT_TYPE, 3), HTTP_SUCCESS,
      'non-blocking explicit length');
    Check(not req.OutContentStreamToBuffer, 'non-blocking not bufferable');
    CheckEqual(req.RespStatus, HTTP_SERVERERROR, 'non-blocking buffer status');
    Check(req.OutContentStream = nil, 'non-blocking buffer freed');
    Check(req.OutContentStreamOptions = [], 'pending options cleared');
  finally
    req.Free;
  end;
  // a body already set as a ContentStream - e.g. by ContentFromFile() after
  // SetOutFile() - must not be leaked, nor make us free a stream we do not own
  FillCharFast(ctx, SizeOf(ctx), 0);
  ctx.Reset;
  ctx.CommandMethod := 'GET';
  // identical empty TStreams must have different EOF/wait semantics
  try
    CheckEqual(ctx.ContentFromStream(TRawByteStringStream.Create(''), 0, 1,
      [hosOwned, hosNonBlocking]), HTTP_SUCCESS, 'non-blocking context');
    Check(ctx.ProcessBody(ctx.Head, 1) = hrpWait, 'empty non-blocking stream');
    CheckEqual(ctx.ContentLength, 1, 'no content consumed on wait');
    ctx.ProcessDone;
    Check(ctx.ContentStreamOptions = [], 'context options cleared');
    CheckEqual(ctx.ContentFromStream(TRawByteStringStream.Create(''), 0, 1,
      [hosOwned]), HTTP_SUCCESS, 'ordinary context');
    Check(ctx.ProcessBody(ctx.Head, 1) = hrpAbort, 'ordinary EOF aborts');
  finally
    ctx.Reset;
  end;
  ctx.CommandMethod := 'GET';
  outstreamfreed := 0;
  ctx.ContentStream := TCountedStringStream.Create('12345');
  include(ctx.ResponseFlags, rfContentStreamNeedFree); // as ContentFromFile()
  kept := TRawByteStringStream.Create('67890');
  try
    CheckEqual(ctx.ContentFromStream(kept, 0, 5, []), HTTP_SUCCESS, 'from stream');
    CheckEqual(outstreamfreed, 1, 'previous owned stream released');
    Check(not (rfContentStreamNeedFree in ctx.ResponseFlags), 'not ours to free');
    Check(ctx.ContentStream = kept, 'stream did replace the file one');
  finally
    ctx.ContentStream := nil;
    kept.Free;
  end;
  // validate TStreamRedirect.Restart and WGet() resume without a server
  outresume := copy(outdata, 1, 40000);
  body := copy(outdata, 1, 100);
  hex := CardinalToHexLower(crc32cHash(body));
  CheckRestart(TStreamRedirect, TRawByteStringStream.Create(outresume), '');
  CheckRestart(TStreamRedirectCrc32c,
    TRawByteStringStream.Create(outresume), hex);
  CheckRestart(TStreamRedirectCrc32c, nil, hex); // if we just want the hash
  CheckRestart(TStreamRedirectSha256,
    TRawByteStringStream.Create(outresume), Sha256(body));
  fn := TempDir + 'wget-resume-source.bin';
  FileFromString(outresume, fn);
  CheckResume(Make(['file://', fn]), 0); // no Range: support
  DeleteFile(fn);
  outkept := TRawByteStringStream.Create(outdata);
  try
    InitJson;
    for fam := 0 to 2 do
    begin
      // validate both socket server families, plus focused hsoWriteDirect checks
      case fam of
        0:
          srv := THttpServer.Create('8895', nil, nil, 'outstream', 2);
        1:
          srv := THttpAsyncServer.Create('8896', nil, nil, 'outstream', 2);
      else // and the async server sending its bodies from its thread pool
        srv := THttpAsyncServer.Create('8914', nil, nil, 'outstream', 2, 30000,
          [hsoWriteDirect]);
      end;
      try
        Join(['Host: 127.0.0.1:', srv.SockPort], hosthead);
        srv.OnRequest := DoOutStreamRequest;
        srv.Route.Get('/routed', DoOutStreamRequest); // cover the router path too
        srv.RegisterCompress(CompressGZip);
        srv.WaitStarted(10);
        clt := THttpClientSocket.Open('127.0.0.1', srv.SockPort);
        try
          CheckJsonResponses;
          // a whole body sent from a server-owned stream
          outstreamfreed := 0;
          CheckEqual(clt.Get('/ram'), HTTP_SUCCESS, 'ram status');
          CheckEqual(length(clt.Content), length(outdata), 'ram length');
          CheckEqual(crc32cHash(clt.Content), crc32cHash(outdata), 'ram content');
          CheckEqual(clt.ContentType, BINARY_CONTENT_TYPE, 'ram type');
          WaitFreed(1, 'ram freed'); // aOwned=true: released once sent
          if fam = 2 then
          begin
            CheckAsyncPipe(false);
            CheckAsyncPipe(true);
            continue; // the other range/header/ownership cases were tested above
          end;
          // a Range: request should be served like a static file does
          clt.RangeStart := 100;
          clt.RangeEnd := 199;
          CheckEqual(clt.Get('/ram'), HTTP_PARTIALCONTENT, 'range status');
          CheckEqual(length(clt.Content), 100, 'range length');
          CheckEqual(clt.Content, copy(outdata, 101, 100), 'range content');
          // an unsatisfiable Range: should be rejected as 416
          clt.RangeStart := 4 shl 20; // above the 3MB content
          clt.RangeEnd := (4 shl 20) + 10;
          CheckEqual(clt.Get('/ram'), HTTP_RANGENOTSATISFIABLE, 'range 416');
          CheckEqual(clt.HeaderGetValue('CONTENT-RANGE'),
            'bytes */' + Int64ToUtf8(length(outdata)), 'range 416 size');
          clt.RangeStart := 0; // Range: is only auto-reset on a 2xx status
          clt.RangeEnd := 0;
          WaitFreed(3, 'range 416 freed'); // 3 requests, 3 owned streams so far
          // an explicit length shorter than the stream content
          CheckEqual(clt.Get('/half'), HTTP_SUCCESS, 'half status');
          CheckEqual(length(clt.Content), length(outdata) shr 1, 'half length');
          CheckEqual(clt.Content, copy(outdata, 1, length(outdata) shr 1),
            'half content');
          WaitFreed(4, 'half freed'); // the 416 stream was freed by then too
          // a second SetOutStream() call replaces (and frees) the first stream
          CheckEqual(clt.Get('/replaced'), HTTP_SUCCESS, 'replaced status');
          CheckEqual(crc32cHash(clt.Content), crc32cHash(outdata),
            'replaced content');
          WaitFreed(6, 'replaced freed'); // both the discarded and the sent one
          // a stream we do own ourselves should survive the response
          CheckEqual(clt.Get('/keep'), HTTP_SUCCESS, 'keep status');
          CheckEqual(crc32cHash(clt.Content), crc32cHash(outdata),
            'keep content');
          CheckEqual(outkept.Size, length(outdata), 'keep alive'); // not freed
          CheckEqual(outstreamfreed, 6, 'keep not freed'); // aOwned=false
          // a handler raising after SetOutStream() must not send that body:
          // the stream is in place when the 500 error response is generated
          CheckEqual(clt.Get('/raise'), HTTP_SERVERERROR, 'raise status');
          CheckNotEqual(length(clt.Content), length(outdata), 'raise no body');
          Check(PosEx('EHttpServer', clt.Content) > 0,
            'raise class');
          Check(PosEx('SetOutStream regression test', clt.Content) = 0,
            'raise no message');
          WaitFreed(7, 'raise freed'); // and the stream is still released
          // a stream supplied already positioned: only the remainder is sent
          res := clt.Get('/offset');
          CheckUtf8(res = HTTP_SUCCESS, 'offset status: fam=% status=% context=%',
            [fam, res, clt.RequestContext]);
          CheckEqual(length(clt.Content), length(outdata) - 1000, 'offset length');
          CheckEqual(clt.Content, copy(outdata, 1001, maxInt), 'offset content');
          CheckEqual(outstreamfreed, 7, 'offset not freed'); // aOwned=false
          // WGet() after an interrupted download, with and without Range:
          CheckResume('/resume', length(outresume) - 10000);
          CheckResume('/resume-norange', length(outresume), {verifyhash=}false);
          CheckResume('/resume-dropped', length(outresume));
          CheckResume('/resume-missing', {failed=}-1);
          CheckNoRestart;
        finally
          clt.Free;
        end;
        // a non-seekable stream: served sequentially, but no Range: support
        status := RawGet('/noseek', '', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'noseek status %', [status]);
        CheckEqual(HeaderValue(headers, 'ACCEPT-RANGES:'), 'none', 'noseek none');
        ctr := HeaderValue(headers, 'CONTENT-LENGTH:');
        CheckEqual(GetInt64(pointer(ctr)), length(outdata), 'noseek length');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'noseek body');
        // a Range: on that stream is ignored, and the whole body is sent
        status := RawGet('/noseek', '100-199', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'noseek range status %', [status]);
        ctr := HeaderValue(headers, 'CONTENT-LENGTH:');
        CheckEqual(GetInt64(pointer(ctr)), length(outdata), 'noseek range length');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'noseek range body');
        // a seekable stream does advertise its Range: support, and a ranged
        // response does include the expected Content-Range: header
        status := RawGet('/ram', '', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'ram raw status %', [status]);
        CheckEqual(HeaderValue(headers, 'ACCEPT-RANGES:'), 'bytes', 'ram bytes');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'ram raw body');
        status := RawGet('/ram', '100-199', headers, @body);
        CheckUtf8(PosEx(' 206 ', status) > 0, 'ram 206 %', [status]);
        CheckEqual(HeaderValue(headers, 'CONTENT-RANGE:'),
          Make(['bytes 100-199/', length(outdata)]), 'ram content-range');
        CheckEqual(body, copy(outdata, 101, 100), 'ram 206 body');
        // a non-200 response from a stream: the range is ignored, so the
        // handler's own body is sent whole, with its own status
        status := RawGet('/notfound', '100-199', headers, @body);
        CheckUtf8(PosEx(' 404 ', status) > 0, 'notfound status %', [status]);
        CheckEqual(HeaderValue(headers, 'CONTENT-RANGE:'), '', 'notfound no range');
        // and should not advertise a Range: support which was just disabled
        CheckEqual(HeaderValue(headers, 'ACCEPT-RANGES:'), 'none', 'notfound none');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'notfound body');
        // the very same answer, but routed by TUriRouter: its own 'no body'
        // check must see the pending stream, or it replaces it by an error page
        status := RawGet('/routed', '', headers, @body);
        CheckUtf8(PosEx(' 404 ', status) > 0, 'routed status %', [status]);
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'routed body');
        // a TStreamWithNoSeek already partially read: its position is readable,
        // so only the remaining bytes are announced and sent
        status := RawGet('/noseekpos', '', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'noseekpos status %', [status]);
        ctr := HeaderValue(headers, 'CONTENT-LENGTH:');
        CheckEqual(GetInt64(pointer(ctr)), length(outdata) - 1000, 'noseekpos len');
        CheckEqual(body, copy(outdata, 1001, maxInt), 'noseekpos body');
        // a stream whose very Position raises: SetOutStream() detects it as
        // not seekable at all, so it is served whole with no Range: support,
        // the point being that the exception never escapes SetupResponse
        status := RawGet('/failseek', '', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'failseek status %', [status]);
        CheckEqual(HeaderValue(headers, 'ACCEPT-RANGES:'), 'none', 'failseek none');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'failseek body');
        status := RawGet('/failseek', '100-199', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'failseek range %', [status]);
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'failseek range body');
        // a stream which does answer Position/Size, so its Range: support is
        // advertised, but whose actual Seek() raises: 416, and no exception
        status := RawGet('/failrange', '', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'failrange status %', [status]);
        CheckEqual(HeaderValue(headers, 'ACCEPT-RANGES:'), 'bytes', 'failrange bytes');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'failrange body');
        status := RawGet('/failrange', '100-199', headers, @body);
        CheckUtf8(PosEx(' 416 ', status) > 0, 'failrange range %', [status]);
        CheckEqual(HeaderValue(headers, 'CONTENT-RANGE:'),
          'bytes */' + Int64ToUtf8(length(outdata)), 'failrange size');
        // the same stream with the hosNoRange option: no range is even tried,
        // so it is served sequentially with an 'Accept-Ranges: none' header
        status := RawGet('/norange', '', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'norange status %', [status]);
        CheckEqual(HeaderValue(headers, 'ACCEPT-RANGES:'), 'none', 'norange none');
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'norange body');
        status := RawGet('/norange', '100-199', headers, @body);
        CheckUtf8(PosEx(' 200 ', status) > 0, 'norange range %', [status]);
        CheckEqual(crc32cHash(body), crc32cHash(outdata), 'norange range body');
        // a Range: on a stream supplied already positioned is relative to that
        // initial position, not to the start of the stream
        status := RawGet('/offset', '0-99', headers, @body);
        CheckUtf8(PosEx(' 206 ', status) > 0, 'offset 206 %', [status]);
        CheckEqual(HeaderValue(headers, 'CONTENT-RANGE:'),
          Make(['bytes 0-99/', length(outdata) - 1000]), 'offset content-range');
        CheckEqual(body, copy(outdata, 1001, 100), 'offset 206 body');
        WaitFreed(11, 'raw freed'); // 2 x /ram + /notfound + /routed owned one
        if fam <> 0 then
        begin
          CheckAsyncPipe(false);
          CheckAsyncPipe(true);
        end
        else
        begin
          status := RawGet('/nonblocking', '', headers, @body);
          CheckUtf8(PosEx(' 500 ', status) > 0, 'blocking server status %',
            [status]);
        end;
      finally
        // the test owns its pipe: cancel before destroying its notification
        // owner, and free it only after the workers have stopped using it
        if outpipe <> nil then
          outpipe.Abort;
        srv.Free;
        FreeAndNil(outpipe);
      end;
    end;
  finally
    FreeAndNil(outkept);
    outdata := '';
    outjson := nil;
    outresume := '';
    TSynLog.Family.ExceptionIgnore.RemoveSeveral(
      [EHttpServer, EHttpSocket, EStreamError]);
  end;
end;

function TNetworkProtocols.DoExpectRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  data: RawByteString;
begin
  // echo the length and hash of the body, received either in memory or
  // through the stream supplied by DoExpectDownload
  if Ctxt.InContentStream <> nil then
  begin
    SetLength(data, Ctxt.InContentStream.Size);
    Ctxt.InContentStream.Position := 0;
    Ctxt.InContentStream.ReadBuffer(pointer(data)^, length(data));
  end
  else
    data := Ctxt.InContent;
  Ctxt.OutContent := Make(['ok ', length(data), ' ',
    CardinalToHexShort(crc32cHash(data))]);
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

function TNetworkProtocols.DoExpectDownload(const aUrl, aMethod, aInHeaders,
  aInContentType, aRemoteIP: RawUtf8; aContentLength: Int64): TStream;
begin
  if aUrl = '/stream' then
    result := TRawByteStringStream.Create // the body is written to this stream
  else
    result := nil; // in-memory Content fallback
end;

procedure TNetworkProtocols.DoHttpExpect100(Sender: TObject);
var
  srv: THttpAsyncServer;
  raw: TCrtSocket;
  body: RawByteString;
  hosthead, ok, cmd: RawUtf8;
  i, clen: integer;

  procedure Post(const url: RawUtf8; expect, waitfor100: boolean);
  var
    received100: boolean;
  begin
    // send the headers, optionally wait for the interim response, then send
    // the body and read the final response - all on the same connection
    raw.SockSend(['POST ', url, ' HTTP/1.1']);
    raw.SockSend(hosthead);
    raw.SockSend(['Content-Length: ', length(body)]);
    raw.SockSend('Content-Type: application/dummy');
    if expect then
      raw.SockSend('Expect: 100-continue');
    raw.SockSendCRLF; // void line: end of headers
    raw.SockSendFlush;
    received100 := false;
    if expect and waitfor100 then
    begin
      // RFC 9110 10.1.1: the 100 interim response lets the client send the body
      cmd := '';
      raw.SockRecvLn(cmd);
      CheckUtf8(IdemPChar(pointer(cmd), 'HTTP/1.1 100 '),
        '% 100 %', [url, cmd]);
      cmd := '';
      raw.SockRecvLn(cmd); // void line ending the interim response
      CheckEqual(cmd, '', '100 void line');
      received100 := true;
    end;
    raw.SockSendFlush(body);
    cmd := '';
    raw.SockRecvLn(cmd);
    if expect and not received100 then
    begin
      // the client did not wait: the interim response is still sent first
      CheckUtf8(IdemPChar(pointer(cmd), 'HTTP/1.1 100 '),
        '% early 100 %', [url, cmd]);
      cmd := '';
      raw.SockRecvLn(cmd);
      CheckEqual(cmd, '', 'early 100 void line');
      cmd := '';
      raw.SockRecvLn(cmd);
    end;
    CheckUtf8(PosEx(' 200 ', cmd) > 0, '% final %', [url, cmd]);
    clen := 0;
    repeat
      cmd := '';
      raw.SockRecvLn(cmd);
      if IdemPChar(pointer(cmd), 'CONTENT-LENGTH:') then
        clen := Utf8ToInteger(TrimU(copy(cmd, 16, 20)), 0);
    until cmd = '';
    // SockInRead() and not SockRecv(), since the headers were read via SockIn
    CheckEqual(raw.SockInRead(clen), ok, url);
  end;

begin
  body := RandomWinAnsi(200 shl 10); // 200KB, i.e. way above the socket buffer
  CheckEqual(length(body), 200 shl 10);
  Make(['ok ', length(body), ' ', CardinalToHexShort(crc32cHash(body))], ok);
  for i := 0 to 1 do
  begin
    // validate both immediate and polled writes of the interim response
    if i = 0 then
      srv := THttpAsyncServer.Create('8899', nil, nil, 'expect100', 2)
    else
      srv := THttpAsyncServer.Create('8890', nil, nil, 'expect100poll', 2);
    try
      if i = 1 then
        srv.Async.Sockets.Options :=
          srv.Async.Sockets.Options + [paoWritePollOnly];
      srv.OnBodyDownload := DoExpectDownload;
      srv.OnRequest := DoExpectRequest;
      srv.WaitStarted(10);
      Join(['Host: 127.0.0.1:', srv.SockPort], hosthead);
      raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
      try
        raw.CreateSockIn; // needed for proper SockRecvLn() below
        // in-memory body, then a body supplied as a stream, then again in
        // memory: three Expect: requests on the same kept-alive connection
        Post('/mem', true, true);
        Post('/stream', true, true);
        Post('/mem', true, true);
        // a client sending the body without waiting for the interim response
        Post('/mem', true, false);
        // a request without Expect: is not affected
        Post('/mem', false, false);
      finally
        raw.Free;
      end;
    finally
      srv.Free;
    end;
  end;
end;

function TNetworkProtocols.DoUnauthorizedBeforeBody(var aUrl, aMethod,
  aInHeaders, aInContentType, aRemoteIP, aBearerToken: RawUtf8;
  aContentLength: Int64; aFlags: THttpServerRequestFlags): cardinal;
begin
  result := HTTP_SUCCESS;
  if aUrl = '/forbidden' then
  begin
    aBearerToken := 'WWW-Authenticate: Bearer'#13#10;
    result := HTTP_FORBIDDEN;
  end
  else if aUrl = '/legacy' then
  begin
    // rely on the server's configured authentication
    if not (hsrAuthorized in aFlags) then
      result := HTTP_UNAUTHORIZED;
  end
  else if aUrl = '/malformed' then
  begin
    aBearerToken := 'WWW-Authenticate: Bearer'#13#10'X-Injected: yes'#13#10;
    result := HTTP_UNAUTHORIZED;
  end
  else if (aUrl = '/auth') and
          (aBearerToken <> 'valid') and
          not (hsrAuthorized in aFlags) then
  begin
    // override the server's configured authentication challenge
    if aBearerToken = '' then
      aBearerToken := 'WWW-Authenticate: Bearer realm="api"'#13#10
    else
      aBearerToken := 'WWW-Authenticate: Bearer realm="api", ' +
                      'error="invalid_token"'#13#10;
    result := HTTP_UNAUTHORIZED;
  end;
end;

procedure TNetworkProtocols.DoHttpUnauthorized(Sender: TObject);
const
  SERVERS: array[0..1] of THttpServerSocketGenericClass =
    (THttpServer, THttpAsyncServer);
  CHALLENGE = 'Bearer realm="api"';
  INVALID = CHALLENGE + ', error="invalid_token"';
  BASIC = 'Basic realm="builtin"';
  GET_AUTH = 'GET /auth HTTP/1.1'#13#10'Host: localhost'#13#10;
  GET_LEGACY = 'GET /legacy HTTP/1.1'#13#10'Host: localhost'#13#10;
  GET_MALFORMED = 'GET /malformed HTTP/1.1'#13#10'Host: localhost'#13#10;
  GET_FORBIDDEN = 'GET /forbidden HTTP/1.1'#13#10'Host: localhost'#13#10;
  POST_AUTH = 'POST /auth HTTP/1.1'#13#10'Host: localhost'#13#10 +
              'Content-Length: 16'#13#10'Expect: 100-continue'#13#10;
  POST_BODY = 'POST /auth HTTP/1.1'#13#10'Host: localhost'#13#10 +
              'Content-Length: 16'#13#10;
  POST_CHUNKED = 'POST /auth HTTP/1.1'#13#10'Host: localhost'#13#10 +
                 'Transfer-Encoding: chunked'#13#10;
  VALID_AUTH = 'Authorization: Bearer valid'#13#10#13#10;
  INVALID_AUTH = 'Authorization: Bearer invalid'#13#10#13#10;
  BASIC_AUTH = 'Authorization: Basic dXNlcjpwd2Q='#13#10#13#10;
var
  srv: THttpServerSocketGeneric;
  raw: TCrtSocket;
  fam: integer;

  procedure Exchange(sock: TCrtSocket; const req, challenge: RawUtf8;
    status: integer; handshake: boolean; expectclose: boolean = false);
  var
    line, value: RawUtf8;
    count, clen: integer;
    closed: boolean;
  begin
    sock.SndLow(req);
    sock.SockRecvLn(line);
    CheckEqual(Utf8ToInteger(copy(line, 10, 3), 0), status, line);
    if status <> HTTP_SUCCESS then
      if handshake then
        CheckEqual(copy(line, 1, 8), 'HTTP/1.1')
      else
        CheckEqual(copy(line, 1, 8), 'HTTP/1.0');
    count := 0;
    clen := -1;
    closed := false;
    repeat
      sock.SockRecvLn(line);
      if IdemPChar(pointer(line), 'WWW-AUTHENTICATE:') then
      begin
        inc(count);
        value := TrimU(copy(line, 18, MaxInt));
        if challenge = 'Digest ' then
          CheckUtf8(IdemPChar(pointer(value), 'DIGEST '), value)
        else
          CheckEqual(value, challenge);
      end
      else if IdemPChar(pointer(line), 'CONTENT-LENGTH:') then
        clen := Utf8ToInteger(TrimU(copy(line, 16, 20)), -1)
      else if IdemPChar(pointer(line), 'CONNECTION: CLOSE') then
        closed := true
      else if line <> '' then
        Check(not IdemPChar(pointer(line), 'X-INJECTED:'));
    until line = '';
    CheckEqual(count, ord(challenge <> ''), req);
    if Check(clen >= 0, 'Content-Length') and
       (clen > 0) and
       not IdemPChar(pointer(req), 'HEAD ') then
      CheckEqual(length(sock.SockInRead(clen)), clen);
    if expectclose then
    begin
      Check(closed, 'Connection: close');
      Check(sock.SockInPending(2000) < 0, '401 must close the socket');
    end;
  end;

  procedure Request(const req, challenge: RawUtf8; status: integer;
    handshake: boolean; expectclose: boolean = false);
  var
    sock: TCrtSocket;
  begin
    sock := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    try
      sock.CreateSockIn;
      Exchange(sock, req, challenge, status, handshake, expectclose);
    finally
      sock.Free;
    end;
  end;

begin
  for fam := 0 to high(SERVERS) do
  begin
    srv := SERVERS[fam].Create('19282', nil, nil, 'earlyauth', 2, 30000, []);
    try
      srv.OnBeforeBody := DoUnauthorizedBeforeBody;
      srv.OnRequest := DoExpectRequest;
      srv.WaitStarted(10);
      // legacy behavior without configured authentication
      Request(GET_LEGACY + #13#10, '', HTTP_UNAUTHORIZED, false);
      Request(GET_LEGACY + INVALID_AUTH, '', HTTP_UNAUTHORIZED, false);
      // never reflect an incoming token as a response header
      Request(GET_LEGACY +
        'Authorization: Bearer WWW-Authenticate: Bearer fake'#13#10#13#10,
        '', HTTP_UNAUTHORIZED, false);
      // reject malformed custom headers
      Request(GET_MALFORMED + #13#10, '', HTTP_UNAUTHORIZED, false);
      // custom authentication before 100 Continue or body download
      Request(POST_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      Request(POST_AUTH + INVALID_AUTH, INVALID, HTTP_UNAUTHORIZED, true);
      // request-local Bearer challenges
      Request(GET_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      Request(GET_AUTH + INVALID_AUTH, INVALID, HTTP_UNAUTHORIZED, true);
      Request(GET_AUTH + VALID_AUTH, '', HTTP_SUCCESS, false);
      // ignore custom challenges on non-401 responses
      Request(GET_FORBIDDEN + #13#10, '', HTTP_FORBIDDEN, false);
      // authentication retry on an established keep-alive connection
      raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
      try
        raw.CreateSockIn;
        Exchange(raw, GET_AUTH + VALID_AUTH,
          '', HTTP_SUCCESS, false);
        Exchange(raw, GET_AUTH + INVALID_AUTH,
          INVALID, HTTP_UNAUTHORIZED, true);
        Exchange(raw, GET_AUTH + VALID_AUTH,
          '', HTTP_SUCCESS, false);
      finally
        raw.Free;
      end;
      if fam = 0 then // blocking server must not wait for rejected bodies
      begin
        Request(POST_BODY + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true, true);
        Request(POST_CHUNKED + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true, true);
        Request(POST_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true, true);
        Request(GET_AUTH + 'Connection: close'#13#10#13#10,
          CHALLENGE, HTTP_UNAUTHORIZED, true, true);
        raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
        try
          raw.CreateSockIn;
          // a first, bodyless challenge is handled in the thread pool
          Exchange(raw, GET_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
          Exchange(raw, GET_AUTH + VALID_AUTH, '', HTTP_SUCCESS, false);
          // HEAD on an established connection must not send any body
          Exchange(raw, 'HEAD /auth HTTP/1.1'#13#10'Host: localhost'#13#10#13#10,
            CHALLENGE, HTTP_UNAUTHORIZED, true);
          Exchange(raw, GET_AUTH + VALID_AUTH, '', HTTP_SUCCESS, false);
          // then reject a framed body on the dedicated keep-alive thread
          Exchange(raw, POST_BODY + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true, true);
        finally
          raw.Free;
        end;
      end;
      // configured Basic authentication as default
      srv.SetAuthorizeBasic(
        TDigestAuthServerMem.Create('builtin', daSHA3_256));
      srv.AuthorizeServerMem.SetCredential('user', 'pwd');
      Request(GET_LEGACY + #13#10, BASIC, HTTP_UNAUTHORIZED, true);
      Request(GET_LEGACY + BASIC_AUTH, '', HTTP_SUCCESS, false);
      // explicit custom challenge overrides configured Basic authentication
      Request(GET_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      Request(POST_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      // malformed custom challenge falls back to Basic
      Request(GET_MALFORMED + #13#10, BASIC, HTTP_UNAUTHORIZED, true);
      Request(GET_FORBIDDEN + #13#10, '', HTTP_FORBIDDEN, false);
      // custom challenge did not modify the global authentication
      Request(GET_LEGACY + #13#10, BASIC, HTTP_UNAUTHORIZED, true);
      // configured Digest authentication as default
      srv.SetAuthorizeDigest(
        TDigestAuthServerMem.Create('digest', daSHA256_Sess));
      Request(GET_LEGACY + #13#10, 'Digest ', HTTP_UNAUTHORIZED, true);
      // explicit custom challenge overrides configured Digest authentication
      Request(GET_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      Request(POST_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      // malformed custom challenge falls back to Digest
      Request(GET_MALFORMED + #13#10, 'Digest ', HTTP_UNAUTHORIZED, true);
      // custom challenge did not modify the global authentication
      Request(GET_LEGACY + #13#10, 'Digest ', HTTP_UNAUTHORIZED, true);
      // remove configured authentication
      srv.SetAuthorizeNone;
      Request(GET_AUTH + #13#10, CHALLENGE, HTTP_UNAUTHORIZED, true);
      Request(GET_LEGACY + #13#10, '', HTTP_UNAUTHORIZED, false);
      Request(GET_MALFORMED + #13#10, '', HTTP_UNAUTHORIZED, false);
    finally
      srv.Free;
    end;
  end;
end;

function TNetworkProtocols.DoKeepAliveOptionsRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  // Content-Length: is only kept in InHeaders with hsoHeadersUnfiltered
  // - the connection ID tells whether the requests did share a connection
  if FindNameValue(pointer(Ctxt.InHeaders), 'CONTENT-LENGTH:') <> nil then
    Ctxt.OutContent := Make(['unfiltered ', Ctxt.ConnectionID])
  else
    Ctxt.OutContent := Make(['filtered ', Ctxt.ConnectionID]);
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

procedure TNetworkProtocols.DoHttpKeepAliveOptions(Sender: TObject);
var
  srv: THttpServerSocketGeneric;
  clt: THttpClientSocket;
  fam, i: integer;
  first: RawUtf8;
begin
  DoTNetTlsContext;
  for fam := 0 to 1 do
  begin
    // the request options computed from the server options should apply to
    // every request of a connection, not only to its first one
    if fam = 0 then
      srv := THttpServer.Create('8885', nil, nil, 'keepopt', 2, 30000,
        [hsoHeadersUnfiltered])
    else
      srv := THttpAsyncServer.Create('8886', nil, nil, 'keepopt', 2, 30000,
        [hsoHeadersUnfiltered]);
    try
      srv.OnRequest := DoKeepAliveOptionsRequest;
      srv.WaitStarted(10);
      clt := THttpClientSocket.Open('127.0.0.1', srv.SockPort);
      try
        for i := 1 to 3 do // three requests on the same kept-alive connection
        begin
          CheckEqual(clt.Post('/opt', 'body', TEXT_CONTENT_TYPE, 30000), HTTP_SUCCESS,
            'keepopt status');
          CheckUtf8(IdemPChar(pointer(clt.Content), 'UNFILTERED '),
            'keepopt fam=% #%: %', [fam, i, clt.Content]);
          if i = 1 then
            first := clt.Content
          else
            CheckEqual(clt.Content, first, 'keepopt same connection');
        end;
      finally
        clt.Free;
      end;
    finally
      srv.Free;
    end;
  end;
end;

function TNetworkProtocols.DoHttpRetryRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  req: THttpServerRequest;
  conn: TAsyncConnection;
begin
  if (InterlockedIncrement(retryrequests) = 1) and
     (Ctxt.Url = '/retry') then
  begin
    // The full request was dispatched. Send EOF before any response headers
    // so the client exercises the post-send retry path without timing out.
    req := THttpServerRequest(Ctxt);
    conn := THttpAsyncServer(req.Server).Async.ConnectionFind(req.AsyncHandle);
    if (conn = nil) or
       (conn.Socket.ShutdownSend <> nrOk) then
      result := HTTP_SERVERERROR
    else
      result := HTTP_ASYNCRESPONSE;
    exit;
  end;
  Ctxt.OutContent := 'ok';
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

procedure TNetworkProtocols.DoHttpClientRetry(Sender: TObject);
var
  srv: THttpAsyncServer;

  procedure TestRetry(const method: RawUtf8; options: THttpClientOptions;
    expected, count: integer);
  var
    clt: THttpClientSocket;
    data: RawByteString;
  begin
    retryrequests := 0;
    clt := THttpClientSocket.Open('127.0.0.1', srv.Sock.Port, nlTcp, 1000);
    try
      Check(clt.RequestOptions = [], 'default retry options');
      clt.RequestOptions := options;
      data := '';
      if method <> 'GET' then
        data := 'body';
      CheckEqual(clt.Request('/retry', method, 10000, '', data, TEXT_CONTENT_TYPE),
        expected, method);
      CheckEqual(retryrequests, count, 'number of requests processed');
      if expected = HTTP_CLIENTERROR then
        Check(not clt.SockIsDefined, 'failed connection was closed');
      // no stale response should be returned by a later request
      if not (hcoNoRetry in options) then
      begin
        CheckEqual(clt.Get('/ready'), HTTP_SUCCESS, 'next request');
        CheckEqual(clt.Content, 'ok');
        CheckEqual(retryrequests, count + 1);
      end;
    finally
      clt.Free;
    end;
  end;

  procedure TestClosed(options: THttpClientOptions; expected, count: integer;
    asretry: boolean);
  var
    clt: THttpClientSocket;
    uri: TUri;
    opt: THttpRequestExtendedOptions;
  begin
    retryrequests := 0;
    if not Check(uri.From(Make(['http://127.0.0.1:', srv.Sock.Port]))) then
      exit;
    opt.Init;
    opt.Proxy := 'none';
    opt.CreateTimeoutMS := 1000;
    opt.RequestOptions := options;
    clt := THttpClientSocket.OpenOptions(uri, opt);
    try
      Check(clt.RequestOptions = options, 'OpenOptions');
      Check(clt.SameOpenOptions(uri, opt));
      opt.RequestOptions := [hcoNoRetry, hcoNoRetryAfterSend,
        hcoNoRetryNonIdempotent];
      Check(not clt.SameOpenOptions(uri, opt), 'changed request options');
      clt.Close; // deterministically exercise the pre-send retry path
      CheckEqual(clt.Request('/ready', 'POST', 10000, '', 'body',
        TEXT_CONTENT_TYPE, asretry), expected, 'closed connection');
      CheckEqual(retryrequests, count);
    finally
      clt.Free;
    end;
  end;

begin
  // One worker registers the connection before dispatching its first request.
  srv := THttpAsyncServer.Create('0', nil, nil, 'clientretry', 1);
  try
    srv.OnRequest := DoHttpRetryRequest;
    srv.WaitStarted(10);
    // legacy behavior, and RFC 9110 9.2.2 opt-in
    TestRetry('POST', [], HTTP_SUCCESS, 2);
    TestRetry('POST', [hcoNoRetryNonIdempotent], HTTP_CLIENTERROR, 1);
    TestRetry('PATCH', [hcoNoRetryNonIdempotent], HTTP_CLIENTERROR, 1);
    TestRetry('GET', [hcoNoRetryNonIdempotent], HTTP_SUCCESS, 2);
    TestRetry('PUT', [hcoNoRetryNonIdempotent], HTTP_SUCCESS, 2);
    TestRetry('GET', [hcoNoRetryAfterSend], HTTP_CLIENTERROR, 1);
    TestRetry('POST', [hcoNoRetry], HTTP_CLIENTERROR, 1);
    // safe reconnection is still allowed, except with hcoNoRetry or AsRetry
    TestClosed([], HTTP_SUCCESS, 1, false);
    TestClosed([hcoNoRetryNonIdempotent], HTTP_SUCCESS, 1, false);
    TestClosed([hcoNoRetryAfterSend], HTTP_SUCCESS, 1, false);
    TestClosed([hcoNoRetry], HTTP_CLIENTERROR, 0, false);
    TestClosed([hcoNoRetryNonIdempotent], HTTP_CLIENTERROR, 0, true);
  finally
    srv.Free;
  end;
end;

type
  THttpClientWirePeer = class
  public
    Listener: TCrtSocket;
    Reply, NextReply, Interim, ReceivedBody: RawByteString;
    Error: RawUtf8;
    CheckExpect, RejectBody, LateContinue: boolean;
    AuthCalls: integer;
    function Authorize(Sender: THttpClientSocket; var Context: THttpClientRequest;
      const Authenticate: RawUtf8): boolean;
    procedure Serve(Sender: TObject);
    procedure ReadRequest(Peer: TCrtSocket);
  end;

function THttpClientWirePeer.Authorize(Sender: THttpClientSocket;
  var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
begin
  inc(AuthCalls);
  result := false; // do not actually resubmit: count challenge callback calls
end;

procedure THttpClientWirePeer.ReadRequest(Peer: TCrtSocket);
var
  line: RawUtf8;
  len, expectcount: integer;
begin
  len := 0;
  expectcount := 0;
  repeat
    line := '';
    Peer.SockRecvLn(line);
    if line = '' then
      break;
    if IdemPChar(pointer(line), 'CONTENT-LENGTH:') then
      len := Utf8ToInteger(TrimU(copy(line, 16, MaxInt)), 0)
    else if IdemPChar(pointer(line), 'EXPECT:') then
      if PropNameEquals(TrimU(copy(line, 8, MaxInt)), '100-continue') then
        inc(expectcount);
  until false;
  if CheckExpect then
  begin
    if expectcount <> 1 then
      ESynLogSilent.RaiseUtf8('missing or duplicate Expect header count=%',
        [expectcount]);
    // A timeout fallback may legally send the body before we are scheduled.
    if (RejectBody or ((Interim <> '') and not LateContinue)) and
       (Peer.SockInPending(30) > 0) then
      ESynLogSilent.RaiseU('body sent before Continue');
    if RejectBody then
      exit;
    if LateContinue then
    begin
      ReceivedBody := Peer.SockInRead(1 shl 20);
      Peer.SndLow(Interim);
      dec(len, 1 shl 20);
    end
    else if Interim <> '' then
      Peer.SndLow(Interim);
  end;
  if len > 0 then
    ReceivedBody := ReceivedBody + Peer.SockInRead(len);
end;

procedure THttpClientWirePeer.Serve(Sender: TObject);
var
  peer: TCrtSocket;
  ev: TNetEvents;
begin
  try
    ev := Listener.Sock.WaitFor(5000, [neRead, neError]);
    if not (neRead in ev) then
      ESynException.RaiseUtf8('accept timeout ev=%', [byte(ev)]);
    peer := Listener.AcceptIncoming;
    if peer = nil then
      ESynException.RaiseU('accept failed');
    try
      peer.SetTimeouts(5000, 5000, 5000);
      ReadRequest(peer);
      peer.SndLow(Reply);
      if NextReply <> '' then
      begin
        ReadRequest(peer);
        peer.SndLow(NextReply);
      end;
    finally
      peer.Free;
    end;
  except
    on E: Exception do
      StringToUtf8(E.Message, Error);
  end;
end;

procedure TNetworkProtocols.DoHttpClientWire(Sender: TObject);
const
  OK = 'HTTP/1.1 200 OK'#13#10'Content-Length: 2'#13#10#13#10'ok';
var
  content, headers, upload, interim: RawByteString;
  authcalls: integer;
  http10, expectheader, rejectbody, streambody, explicitexpect, latecontinue: boolean;

  procedure Exchange(const reply, next: RawByteString;
    options: THttpClientOptions; expected: integer);
  var
    wire: THttpClientWirePeer;
    worker: TLoggedWorkThread;
    clt: THttpClientSocket;
    stream: TRawByteStringStream;
    head: RawUtf8;
  begin
    wire := THttpClientWirePeer.Create;
    worker := nil;
    clt := nil;
    stream := nil;
    try
      wire.Reply := reply;
      wire.NextReply := next;
      wire.Interim := interim;
      wire.CheckExpect := expectheader;
      wire.RejectBody := rejectbody;
      wire.LateContinue := latecontinue;
      wire.Listener := TCrtSocket.Bind('127.0.0.1:0');
      worker := TLoggedWorkThread.Create(TSynLog, 'http-client-wire', wire,
        wire.Serve, {suspended=}false, {ManualWaitForAndFree=}true);
      clt := THttpClientSocket.Open('127.0.0.1', wire.Listener.Port, nlTcp, 3000);
      clt.RequestOptions := options + [hcoNoRetry];
      clt.OnAuthorize := wire.Authorize;
      clt.OnProxyAuthorize := wire.Authorize;
      if rejectbody or ((interim <> '') and not latecontinue) then
        clt.ExpectContinueTimeoutMS := 3000 // allow for a delayed wire peer
      else if fOwner.MultiThread then
        clt.ExpectContinueTimeoutMS := 50   // quick --multithread execution
      else
        clt.ExpectContinueTimeoutMS := 250; // exercise the timeout fallback
      head := '';
      if explicitexpect then
        head := 'Expect: 100-continue';
      if upload = '' then
        CheckEqual(clt.Get('/wire', 10000), expected)
      else if streambody then
      begin
        stream := TRawByteStringStream.Create(upload);
        CheckEqual(clt.Request('/wire', 'POST', 10000, head, '',
          BINARY_CONTENT_TYPE, false, stream), expected);
      end
      else
        CheckEqual(clt.Request('/wire', 'POST', 10000, head, upload,
          BINARY_CONTENT_TYPE), expected);
      content := clt.Content;
      headers := clt.Headers;
      authcalls := wire.AuthCalls;
      http10 := rfHttp10 in clt.Http.ResponseFlags;
      if next <> '' then
      begin
        CheckEqual(clt.Get('/next', 10000), HTTP_SUCCESS, 'next response');
        CheckEqual(clt.Content, 'ok');
      end;
    finally
      clt.Free;
      if worker <> nil then
      begin
        worker.WaitFor;
        worker.Free;
      end;
      CheckEqual(wire.Error, '', 'wire peer');
      if rejectbody then
        CheckEqual(wire.ReceivedBody, '', 'no upload after final response')
      else
        CheckEqual(wire.ReceivedBody, upload, 'entire upload received');
      stream.Free;
      wire.Listener.Free;
      wire.Free;
    end;
  end;

begin
  upload := '';
  interim := '';
  expectheader := false;
  rejectbody := false;
  streambody := false;
  explicitexpect := false;
  latecontinue := false;
  Check(IsIdempotent('GET'));
  Check(IsIdempotent('HEAD'));
  Check(IsIdempotent('PUT'));
  Check(IsIdempotent('DELETE'));
  Check(IsIdempotent('OPTIONS'));
  Check(IsIdempotent('TRACE'));
  Check(not IsIdempotent('POST'));
  Check(not IsIdempotent('HEADERS'));
  Check(not IsIdempotent('TRACK'));
  Check(not IsIdempotent('DELETEALL'));
  Check(not IsIdempotent(''));
  Exchange('HTTP/1.1 103 Early Hints'#13#10'Link: </x>'#13#10#13#10 +
    'HTTP/1.1 100 Continue'#13#10#13#10 + OK, '', [], HTTP_SUCCESS);
  CheckEqual(content, 'ok');
  Check(PosEx('Link:', headers) = 0, 'interim headers discarded');
  Exchange('HTTP/1.1 304 Not Modified'#13#10'Content-Length: 999'#13#10#13#10,
    OK, [], HTTP_NOTMODIFIED);
  CheckEqual(content, '');
  Exchange('HTTP/1.1 204 No Content'#13#10#13#10, OK, [], HTTP_NOCONTENT);
  CheckEqual(content, '');
  Exchange('HTTP/1.0 200 OK'#13#10'Content-Length: 2'#13#10#13#10'ok',
    '', [], HTTP_SUCCESS);
  Check(http10, 'HTTP/1.0 flag survives header parsing');
  Exchange('HTTP/1.1 200 OK'#13#10#13#10'close delimited', '', [], HTTP_SUCCESS);
  CheckEqual(content, 'close delimited');
  // 103 then 100, a caller-supplied Expect header, and the timeout fallback
  upload := 'request body';
  expectheader := true;
  interim := 'HTTP/1.1 103 Early Hints'#13#10#13#10 +
             'HTTP/1.1 100 Continue'#13#10#13#10;
  Exchange(OK, '', [hcoExpect100Continue], HTTP_SUCCESS);
  explicitexpect := true;
  Exchange(OK, '', [hcoExpect100Continue], HTTP_SUCCESS);
  Exchange(OK, '', [], HTTP_SUCCESS);
  explicitexpect := false;
  interim := '';
  Exchange(OK, '', [hcoExpect100Continue], HTTP_SUCCESS);
  // A final response before 100 must suppress the body entirely
  rejectbody := true;
  Exchange('HTTP/1.1 413 Content Too Large'#13#10'Content-Length: 0'#13#10#13#10,
    '', [hcoExpect100Continue], 413);
  Exchange('HTTP/1.1 417 Expectation Failed'#13#10'Content-Length: 0'#13#10#13#10,
    '', [hcoExpect100Continue], 417);
  rejectbody := false;
  // The late 100 after the initial wait must not truncate a streamed upload
  upload := RandomWinAnsi(3 shl 20);
  streambody := true;
  latecontinue := true;
  interim := 'HTTP/1.1 100 Continue'#13#10#13#10;
  Exchange(OK, '', [hcoExpect100Continue], HTTP_SUCCESS);
  upload := '';
  interim := '';
  expectheader := false;
  streambody := false;
  latecontinue := false;
  Exchange('HTTP/1.1 401 Unauthorized'#13#10'Content-Length: 0'#13#10 +
    'WWW-Authenticate: Basic realm="test"'#13#10#13#10, '', [], HTTP_UNAUTHORIZED);
  CheckEqual(authcalls, 1, 'normal authentication callback');
  Exchange('HTTP/1.1 401 Unauthorized'#13#10'Content-Length: 0'#13#10 +
    'WWW-Authenticate: Basic realm="test"'#13#10#13#10,
    '', [hcoNoAuthRetry], HTTP_UNAUTHORIZED);
  CheckEqual(authcalls, 0, 'disabled authentication callback');
  Exchange('HTTP/1.1 407 Proxy Authentication Required'#13#10'Content-Length: 0'#13#10 +
    'Proxy-Authenticate: Basic realm="test"'#13#10#13#10,
    '', [], HTTP_PROXYAUTHREQUIRED);
  CheckEqual(authcalls, 1, 'normal proxy authentication callback');
  Exchange('HTTP/1.1 407 Proxy Authentication Required'#13#10'Content-Length: 0'#13#10 +
    'Proxy-Authenticate: Basic realm="test"'#13#10#13#10,
    '', [hcoNoAuthRetry], HTTP_PROXYAUTHREQUIRED);
  CheckEqual(authcalls, 0, 'disabled proxy authentication callback');
end;

{$ifdef USE_OPENSSL}

procedure TNetworkProtocols.DoTlsGroups(Sender: TObject);
var
  srv: THttpServerSocketGeneric;
  tls: TNetTlsContext;
  ossl3: boolean;

  // return the negotiated group, '?' if unknown, or '' if the handshake failed
  function Negotiated(const groups: RawUtf8): RawUtf8;
  var
    clt: THttpClientSocket;
    ctx: TNetTlsContext;
    i: PtrInt;
  begin
    result := '';
    InitNetTlsContext(ctx);
    ctx.IgnoreCertificateErrors := true; // the server is self-signed
    ctx.Groups := groups;
    try
      clt := THttpClientSocket.Open(
        '127.0.0.1', srv.SockPort, nlTcp, 5000, {tls=}true, @ctx);
      try
        i := PosEx(' Group=', clt.TLS.CipherName);
        CheckUtf8((i <> 0) = ossl3, 'group in %', [clt.TLS.CipherName]);
        if i = 0 then
          result := '?' // OpenSSL 1.1 does not return the negotiated group
        else
          result := copy(clt.TLS.CipherName, i + 7, 100);
      finally
        clt.Free;
      end;
    except
      result := ''; // e.g. no shared group
    end;
  end;

  procedure CheckGroup(const groups, expected: RawUtf8);
  var
    grp: RawUtf8;
  begin
    grp := Negotiated(groups);
    if ossl3 then
      CheckUtf8(PropNameEquals(grp, expected), '%=%', [groups, grp])
    else
      CheckEqual(grp, '?', groups);
  end;

begin
  if not OpenSslIsAvailable or
     (@NewNetTls <> @NewOpenSslNetTls) then
    exit; // TNetTlsContext.Groups is not used on SChannel
  ossl3 := OpenSslVersion >= OPENSSL3_VERNUM;
  // server with the default OpenSSL groups
  InitNetTlsContextSelfSignedServer(tls);
  srv := THttpServer.Create('8912', nil, nil, 'tlsgrp', 2, 30000, [hsoEnableTls]);
  try
    srv.WaitStarted(10, @tls);
    Check(Negotiated('') <> '', 'default groups');
    CheckGroup('secp384r1', 'secp384r1');
    CheckGroup('X25519:secp384r1', 'x25519');
    if OpenSslVersion >= $30500000 then // hybrid ML-KEM appeared in OpenSSL 3.5
    begin
      CheckGroup('X25519MLKEM768', 'X25519MLKEM768');
      CheckGroup('X25519MLKEM768:X25519', 'X25519MLKEM768');
    end;
  finally
    srv.Free;
  end;
  // server restricted to a single group
  InitNetTlsContextSelfSignedServer(tls);
  tls.Groups := 'secp384r1';
  srv := THttpServer.Create('8913', nil, nil, 'tlsgrp', 2, 30000, [hsoEnableTls]);
  try
    srv.WaitStarted(10, @tls);
    CheckGroup('', 'secp384r1');
    CheckGroup('X25519:secp384r1', 'secp384r1');
    CheckEqual(Negotiated('X25519'), '', 'no shared group');
  finally
    srv.Free;
  end;
end;

{$endif USE_OPENSSL}

type
  EHttpErrorTest = class(Exception);

function CompressHttpError(var Data: RawByteString; Compress: boolean;
  MaxSize: PtrUInt): RawUtf8;
begin
  result := 'test-error';
  if not Compress then
    raise EHttpErrorTest.Create('private <detail>');
end;

function TNetworkProtocols.DoHttpErrorRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  if Ctxt.Url = '/public' then
  begin
    THttpServerRequest(Ctxt).ErrorMessage := 'public error';
    result := HTTP_BADREQUEST;
  end
  else
    raise EHttpErrorTest.Create('private <detail>');
end;

procedure TNetworkProtocols.DoHttpErrors(Sender: TObject);
var
  srv: THttpServerSocketGeneric;
  clt: THttpClientSocket;
  fam, opt, kind, status: integer;
  opts: THttpServerOptions;
begin
  TSynLog.Family.ExceptionIgnore.Add(EHttpErrorTest);
  for fam := 0 to 1 do
  begin
    if fam = 0 then
      srv := THttpServer.Create('8910', nil, nil, 'httperrors', 2)
    else
      srv := THttpAsyncServer.Create('8911', nil, nil, 'httperrors', 2);
    try
      srv.OnRequest := DoHttpErrorRequest;
      srv.RegisterCompress(CompressHttpError);
      srv.WaitStarted(10);
      for opt := 0 to 3 do
      begin
        opts := [];
        if opt and 1 <> 0 then
          include(opts, hsoTextError);
        if opt and 2 <> 0 then
          include(opts, hsoDebugError);
        srv.Options := opts;
        for kind := 0 to 2 do
        begin
          clt := THttpClientSocket.Open('127.0.0.1', srv.SockPort);
          try
            case kind of
              0: status := clt.Get('/exception');
              1: status := clt.Post('/exception', 'body', TEXT_CONTENT_TYPE, 0,
                     'Content-Encoding: test-error');
              else
                status := clt.Get('/public');
            end;
            if kind = 0 then
              CheckEqual(status, HTTP_SERVERERROR)
            else
              CheckEqual(status, HTTP_BADREQUEST);
            if hsoTextError in opts then
              CheckEqual(clt.ContentType, TEXT_CONTENT_TYPE)
            else
              CheckEqual(clt.ContentType, HTML_CONTENT_TYPE);
            if kind = 2 then
              Check(PosEx('public error', clt.Content) > 0)
            else
            begin
              Check(PosEx('EHttpErrorTest', clt.Content) > 0);
              Check((PosEx('private', clt.Content) > 0) =
                (hsoDebugError in opts));
              if hsoDebugError in opts then
                if hsoTextError in opts then
                  Check(PosEx('<detail>', clt.Content) > 0)
                else
                begin
                  Check(PosEx('&lt;detail&gt;', clt.Content) > 0);
                  Check(PosEx('<detail>', clt.Content) = 0);
                end;
            end;
          finally
            clt.Free;
          end;
        end;
      end;
    finally
      srv.Free;
    end;
  end;
end;

procedure TNetworkProtocols.DoHttpLongLine(Sender: TObject);
var
  srv: THttpAsyncServer;
  raw: TCrtSocket;
  hosthead, cmd: RawUtf8;
  chunked: boolean;
begin
  srv := THttpAsyncServer.Create('8887', nil, nil, 'longline', 2);
  try
    srv.OnRequest := DoExpectRequest; // never reached
    srv.WaitStarted(10);
    Join(['Host: 127.0.0.1:', srv.SockPort], hosthead);
    for chunked := false to true do
    begin
      // a line with no #13 yet should be rejected once over
      // MaxHttpHeaderLineSize - not buffered until its #13 arrives, if ever:
      // the server would wait with no response, until our 5 seconds timeout
      raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
      try
        raw.CreateSockIn; // needed for proper SockRecvLn() below
        raw.SockSend('POST /mem HTTP/1.1');
        raw.SockSend(hosthead);
        if chunked then
        begin
          // an endless chunk size line, e.g. with a chunk extension
          raw.SockSend('Transfer-Encoding: chunked'#13#10);
          raw.SockSendFlush;
          raw.SndLow('1;x=');
        end
        else
        begin
          // an endless header line
          raw.SockSendFlush;
          raw.SndLow('X-Long: ');
        end;
        raw.SndLow(RawUtf8OfChar('a', MaxHttpHeaderLineSize * 2));
        cmd := '';
        try
          raw.SockRecvLn(cmd);
        except
          on ENetSock do
            cmd := ''; // timeout: no response at all
        end;
        CheckUtf8(PosEx(' 400 ', cmd) > 0, 'longline chunked=% %',
          [ord(chunked), cmd]);
      finally
        raw.Free;
      end;
    end;
  finally
    srv.Free;
  end;
end;

type
  // a stream which does not store anything, but tracks its biggest Write(),
  // i.e. the biggest input processed at once by THttpAsyncServerConnection
  TMaxWriteStream = class(TFakeWriterStream)
  public
    MaxWrite: integer;
    function Write(const Buffer; Count: Longint): Longint; override;
  end;

function TMaxWriteStream.Write(const Buffer; Count: Longint): Longint;
begin
  if Count > MaxWrite then
    MaxWrite := Count;
  result := inherited Write(Buffer, Count);
end;

function TNetworkProtocols.DoReadMaxBytesDownload(const aUrl, aMethod,
  aInHeaders, aInContentType, aRemoteIP: RawUtf8; aContentLength: Int64): TStream;
begin
  result := TMaxWriteStream.Create; // owned and released by the server
end;

function TNetworkProtocols.DoReadMaxBytesRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  // return the received body size, and its biggest block
  if Ctxt.InContentStream is TMaxWriteStream then
    Ctxt.OutContent := Make([Ctxt.InContentStream.Size, ' ',
      TMaxWriteStream(Ctxt.InContentStream).MaxWrite])
  else
    Ctxt.OutContent := 'no stream';
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

type
  TAsyncClientTestConnection = class(THttpAsyncClientConnection);
  TAsyncDialTestOwner = class(THttpAsyncConnections);
  TAsyncDialTestSockets = class(TAsyncConnectionsSockets);

  // exercise the very same dial on a non-HTTP connection
  TAsyncDialTestConnection = class(TAsyncConnection)
  protected
    function AfterWrite: TPollAsyncSocketOnReadWrite; override;
    function OnRead: TPollAsyncSocketOnReadWrite; override;
    procedure OnAfterWriteSubscribe; override;
  end;

  // deterministic short sends and fragmented input over the real loopback socket
  TAsyncClientTestTransport = class(TFakeNetTls)
  protected
    fSendStep: integer;
  public
    function Send(Buffer: pointer; var Length: integer): TNetResult; override;
    function Receive(Buffer: pointer; var Length: integer): TNetResult; override;
  end;

function TAsyncDialTestConnection.AfterWrite: TPollAsyncSocketOnReadWrite;
begin
  if not HasFlag(fWriteWait) then
    result := inherited AfterWrite
  else
  begin
    result := soClose;
    with TAsyncDialTestSockets(fOwner.Sockets) do
      if FinishConnect(self) and
         SubscribeClientRead(self) then
        result := soDone;
  end;
end;

function TAsyncDialTestConnection.OnRead: TPollAsyncSocketOnReadWrite;
begin
  result := soClose;
  if fOwner.Sockets.WriteNoClose(self, fRd.Buffer, fRd.Len, {timeout=}0) then
  begin
    fRd.Reset; // echo the bytes without any HTTP state
    result := soContinue;
  end;
end;

procedure TAsyncDialTestConnection.OnAfterWriteSubscribe;
begin
  // as TFastCgiAsyncConnection on the shared HTTP pool
  THttpAsyncConnections(fOwner).WakeupServerMainThread;
end;

function TAsyncClientTestTransport.Send(Buffer: pointer; var Length: integer): TNetResult;
begin
  case fSendStep of
    0: if Length > 5 then
         Length := 5;
    1: begin
         inc(fSendStep);
         Length := 0;
         result := nrRetry;
         exit;
       end;
  end;
  result := fSocket.Send(Buffer, Length);
  if result = nrOk then
    inc(fSendStep);
end;

function TAsyncClientTestTransport.Receive(Buffer: pointer; var Length: integer): TNetResult;
begin
  if Length > 5 then
    Length := 5;
  result := fSocket.Recv(Buffer, Length);
end;

procedure TNetworkProtocols.DoHttpAsyncClientFirstRead(Sender: TPollAsyncConnection);
begin
  LockedInc32(@asyncfirstread); // model the listener's first-read TLS hook
end;

function TNetworkProtocols.DoHttpAsyncClientOrigin(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  if IsPost(Ctxt.Method) then
    Ctxt.OutContent := Ctxt.InContent
  else
    Ctxt.OutContent := 'async client';
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

function TNetworkProtocols.DoHttpAsyncClientState(Sender: TObject;
  State: TOnHttpClientState; Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
var
  transport: TAsyncClientTestTransport;
begin
  if (Sender = nil) and
     (State = hcsBeforeSendHeaders) then
  begin
    transport := TAsyncClientTestTransport.Create;
    transport.fSocket := Connection.Socket;
    TAsyncClientTestConnection(Connection).fSecure := transport;
  end;
  // called from the threads of the THttpAsyncServer
  safe.Lock;
  if State in [hcsFinished, hcsFailed] then
    asyncstatus := Connection.ResponseStatus;
  if State = hcsFinished then
  begin
    inc(asyncfinished);
    asyncbody := TAsyncClientTestConnection(Connection).fHttp.Content;
  end
  else if State = hcsFailed then
    inc(asyncfailed);
  include(asyncstates, State); // last, since the test thread waits for it
  safe.UnLock;
  if (State = hcsFinished) and
     not Connection.KeepAlive then
    result := soClose // a successful consumer may close its connection
  else
    result := soContinue;
end;

procedure TNetworkProtocols.DoTcpHalfClose(Sender: TObject);
const
  REQUEST: RawByteString = 'request'#0#13#10'payload';
  RESPONSE: RawByteString = 'response'#0#13#10'payload';
var
  listener: TCrtSocket;
  client, peer: TNetSocket;
  addr: TNetAddr;

  function SendAndFinish(source, dest: TNetSocket;
    const data: RawByteString): boolean;
  var
    received: RawByteString;
  begin
    result := false;
    if not Check(source.SendAll(pointer(data), length(data)) = nrOk, 'send') or
       not Check(source.ShutdownSend = nrOk, 'send half-close') then
      exit;
    SetLength(received, length(data));
    if not Check(dest.RecvAll(5000, pointer(received), length(data)) = nrOk,
        'data before EOF') then
      exit;
    CheckEqual(received, data, 'binary payload');
    result := Check(dest.RecvWait(5000, received) = nrClosed, 'directional EOF');
  end;

begin
  client := nil;
  peer := nil;
  Check(client.ShutdownSend = nrNoSocket, 'undefined socket');
  listener := TCrtSocket.Bind('127.0.0.1:0');
  try
    if not Check(NewTcpClientSocket('127.0.0.1', listener.Port, 5000,
        client) = nrOk, 'connect') or
       not Check(neRead in listener.Sock.WaitFor(5000, [neRead]), 'accept ready') or
       not Check(listener.Sock.Accept(peer, addr, {async=}false) = nrOk,
         'accept') then
      exit;
    if not SendAndFinish(client, peer, REQUEST) then
      exit;
    // a request ending with FIN is not a full disconnect: the other endpoint
    // can still send a response, which the first endpoint must receive intact
    SendAndFinish(peer, client, RESPONSE);
  finally
    client.ShutdownAndClose({rdwr=}true);
    peer.ShutdownAndClose({rdwr=}true);
    listener.Free;
  end;
end;

type
  TPollReadOnceTest = class(TPollSockets);

procedure TNetworkProtocols.DoPollReadOnce(Sender: TObject);
var
  few: TPollSocketAbstract;

  procedure CheckPoll(pollClass: TPollSocketClass);
  const
    DATA: RawByteString = 'once'#0#13#10'data';
    TAG = 123;
  var
    listener: TCrtSocket;
    poll: TPollReadOnceTest;
    cli, peer: TNetSocket;
    addr: TNetAddr;
    notif: TPollSocketResult;
    i, len: integer;
    ch: AnsiChar;

    function Paused: boolean;
    var
      pending: PtrInt;
    begin
      pending := poll.Pending;
      result := not poll.GetOne(0, 'once', notif);
      CheckUtf8(result, '% pause hides unread data pending=% tag=% events=%',
        [pollClass, pending, ResToTag(notif), byte(ResToEvents(notif))]);
    end;

    function Ready: boolean;
    var
      pending: PtrInt;
      t: TPollSocketTag;
      e: TPollSocketEvents;
    begin
      result := false;
      pending := poll.Pending;
      if not Check(poll.GetOne(5000, 'once', notif), 'read ready') then
        exit;
      e := ResToEvents(notif);
      t := ResToTag(notif);
      if CheckUtf8(t = TAG, 'read tag % cli=% peer=% pending=% tag=% e=%',
           [pollClass, pointer(cli), pointer(peer), pending, t, byte(e)]) then
        result := CheckUtf8(e * [pseRead, pseClosed] <> [],
                'read or EOF e=%', [byte(e)]);
    end;

  begin
    cli := nil;
    peer := nil;
    poll := nil;
    listener := TCrtSocket.Bind('127.0.0.1:0');
    try
      poll := TPollReadOnceTest.Create(pollClass);
      if not Check(NewTcpClientSocket(cLocalHost, listener.Port, 5000,
          cli) = nrOk, 'connect') or
         not Check(neRead in listener.Sock.WaitFor(5000, [neRead]), 'accept ready') or
         not Check(listener.Sock.Accept(peer, addr, {async=}false) = nrOk,
           'accept') or
         not Check(poll.Subscribe(cli, [pseRead], TAG + 1), 'other registration') or
         not Check(poll.Subscribe(peer, [pseRead], TAG), 'ordinary subscribe') or
         not Check(cli.SendAll(pointer(DATA), length(DATA)) = nrOk, 'send data') then
        exit;
      // TLS handshake readiness changes must keep the same registration and
      // ignore unread input until the provider asks for read readiness again.
      if not Ready or
         not Check(poll.UpdateInterest(peer, [pseWrite], TAG), 'want write') or
         not Check(poll.GetOne(5000, 'tls-write', notif), 'write ready') or
         not CheckEqual(ResToTag(notif), TAG, 'write tag') or
         not Check(ResToEvents(notif) = [pseWrite], 'write only') or
         not Check(poll.GetOne(5000, 'tls-write', notif), 'continuous write') or
         not Check(ResToEvents(notif) = [pseWrite], 'still write only') or
         not CheckEqual(poll.Count, 2, 'write mask keeps registration') or
         not Check(poll.UpdateInterest(peer, [pseRead], TAG), 'want read') then
        exit;
      // existing level-triggered registrations still report unread data
      if not Ready or
         not Ready or
         not Check(poll.ArmRead(peer, TAG, psmReadPause),
           'pause continuous read') or
         not Paused or
         not CheckEqual(poll.Count, 2, 'pause keeps registration') or
         not Check(poll.ArmRead(peer, TAG, psmReadRearm), 'resume as one-shot') or
         not Ready then
        exit;
      for i := 1 to length(DATA) do
      begin
        len := 1; // only one byte of storage credit
        if not Check(peer.Recv(@ch, len) = nrOk, 'receive byte') or
           not CheckEqual(len, 1, 'one byte') then
          exit;
        CheckEqual(ord(ch), ord(DATA[i]), 'ordered data');
        // unread bytes remain in the kernel until the next real read grant
        Check(not poll.GetOne(0, 'once', notif), 'no notification without credit');
        if i = 1 then
        begin
          // remove the preceding ordinary slot: poll/select compact their
          // arrays, but must keep the dormant registration and its identity
          poll.Unsubscribe(cli, TAG + 1);
          Check(not poll.GetOne(0, 'once', notif), 'dormant after compaction');
          CheckEqual(poll.Count, 1, 'one registration after compaction');
          Check(cli.ShutdownSend = nrOk, 'FIN while credit exhausted');
          Check(not poll.GetOne(0, 'once', notif), 'FIN does not grant credit');
        end;
        if not Check(poll.ArmRead(peer, TAG, psmReadRearm), 'next read grant') or
           not Ready then
          exit;
      end;
      len := 1;
      Check(peer.Recv(@ch, len) = nrClosed, 'EOF after all data');
      Check(not poll.GetOne(0, 'once', notif), 'no repeated EOF');
      CheckEqual(poll.Count, 1, 'dormant registration still owned');
      // cancel queued interest changes as well as the existing subscription
      Check(poll.ArmRead(peer, TAG, psmReadRearm), 'rearm before remove');
      Check(poll.ArmRead(peer, TAG, psmReadPause),
        'pause before remove');
      poll.Unsubscribe(peer, TAG);
      Check(not poll.GetOne(0, 'once', notif), 'removed registration');
      CheckEqual(poll.Count, 0, 'removed count');
      // fresh one-shot registration, then remove it while dormant
      if not Check(poll.ArmRead(peer, TAG, psmReadOnce), 'fresh once') or
         not Ready then
        exit;
      poll.Unsubscribe(peer, TAG);
      Check(not poll.GetOne(0, 'once', notif), 'dormant removal');
      CheckEqual(poll.Count, 0, 'no registration left');
      // ordinary reuse must not inherit the one-shot property
      if not Check(poll.Subscribe(peer, [pseRead], TAG), 'ordinary reuse') or
         not Ready or
         not Ready then
        exit;
      poll.Unsubscribe(peer, TAG);
      Check(not poll.GetOne(0, 'once', notif), 'removed ordinary reuse');
      // cancel an update both on an existing and a not-yet-applied registration
      Check(poll.Subscribe(peer, [pseRead], TAG), 'read before update');
      if not Ready then
        exit;
      Check(poll.UpdateInterest(peer, [pseWrite], TAG), 'update before remove');
      poll.Unsubscribe(peer, TAG);
      Check(not poll.GetOne(0, 'once', notif), 'removed pending update');
      CheckEqual(poll.Count, 0, 'removed updated count');
      Check(poll.Subscribe(peer, [pseRead], TAG), 'subscribe before cancel');
      Check(poll.UpdateInterest(peer, [pseWrite], TAG), 'update before cancel');
      poll.Unsubscribe(peer, TAG);
      Check(not poll.GetOne(0, 'once', notif), 'canceled subscribe and update');
      CheckEqual(poll.Count, 0, 'canceled updated count');
      // cancel a new registration before the poll owner applies it
      Check(poll.ArmRead(peer, TAG, psmReadOnce), 'arm before remove');
      poll.Unsubscribe(peer, TAG);
      Check(not poll.GetOne(0, 'once', notif), 'canceled new registration');
      CheckEqual(poll.Count, 0, 'no canceled registration left');
      // a closed socket number may be reused before the poll owner did apply
      // its removal: the new registration and its tag should not be lost
      Check(poll.Subscribe(peer, [pseWrite], TAG), 'first owner');
      poll.Unsubscribe(peer, TAG);
      Check(poll.Subscribe(peer, [pseWrite], TAG + 2), 'second owner');
      if Check(poll.GetOne(1000, 'reuse', notif), 'reused before applied') then
        CheckEqual(ResToTag(notif), TAG + 2, 'second tag');
      poll.Unsubscribe(peer, TAG + 2);
      Check(poll.Subscribe(peer, [pseWrite], TAG + 3), 'third owner');
      if Check(poll.GetOne(1000, 'reuse', notif), 'reused after applied') then
        CheckEqual(ResToTag(notif), TAG + 3, 'third tag');
      CheckEqual(poll.Count, 1, 'single reused registration');
      poll.Unsubscribe(peer, TAG + 3);
      Check(not poll.GetOne(0, 'reuse', notif), 'removed reused registration');
      CheckEqual(poll.Count, 0, 'no reused registration left');
      // several owners could be queued before the poll owner applies anything
      Check(poll.Subscribe(peer, [pseWrite], TAG), 'owner A');
      poll.Unsubscribe(peer, TAG);
      Check(poll.Subscribe(peer, [pseWrite], TAG + 2), 'owner B');
      poll.Unsubscribe(peer, TAG + 2);
      Check(poll.Subscribe(peer, [pseWrite], TAG + 3), 'owner C');
      if Check(poll.GetOne(1000, 'order', notif), 'last owner') then
        CheckEqual(ResToTag(notif), TAG + 3, 'last owner tag');
      CheckEqual(poll.Count, 1, 'last owner count');
      // a redundant Unsubscribe() should not cancel a later Subscribe()
      poll.Unsubscribe(peer, TAG + 3);
      poll.Unsubscribe(peer, TAG + 3);
      Check(poll.Subscribe(peer, [pseRead], TAG + 4), 'owner D');
      Check(poll.UpdateInterest(peer, [pseWrite], TAG + 4), 'queued update');
      if Check(poll.GetOne(1000, 'order', notif), 'after redundant') then
      begin
        CheckEqual(ResToTag(notif), TAG + 4, 'updated owner tag');
        Check(ResToEvents(notif) = [pseWrite], 'updated mask');
      end;
      CheckEqual(poll.Count, 1, 'updated owner count');
      // an update queued before Unsubscribe() should not reach the next owner
      Check(poll.UpdateInterest(peer, [pseRead], TAG + 4), 'obsolete update');
      poll.Unsubscribe(peer, TAG + 4);
      Check(poll.Subscribe(peer, [pseWrite], TAG + 5), 'owner E');
      if Check(poll.GetOne(1000, 'order', notif), 'after obsolete update') then
      begin
        CheckEqual(ResToTag(notif), TAG + 5, 'final owner tag');
        Check(ResToEvents(notif) = [pseWrite], 'final owner mask');
      end;
      poll.Unsubscribe(peer, TAG + 5);
      Check(not poll.GetOne(0, 'order', notif), 'removed final owner');
      CheckEqual(poll.Count, 0, 'no ordered registration left');
      // the opposite direction remains usable after read EOF and removal
      ch := 'x';
      Check(peer.SendAll(@ch, 1) = nrOk, 'reverse direction');
      ch := #0;
      Check(cli.RecvAll(5000, @ch, 1) = nrOk, 'receive reverse');
      CheckEqual(ord(ch), ord('x'), 'reverse byte');
      // epoll can report a full hangup even with no read interest.
      if not Check(poll.Subscribe(peer, [pseRead], TAG), 'subscribe before hangup') then
        exit;
      if not Check(poll.ArmRead(peer, TAG, psmReadPause),
          'pause before hangup') then
        exit;
      Check(peer.ShutdownSend = nrOk, 'complete half-close');
      cli.Close;
      cli := nil;
      Check(not poll.GetOne(0, 'once', notif), 'paused hangup stays internal');
      Check(not poll.GetOne(0, 'once', notif), 'no repeated paused hangup');
      if Check(poll.ArmRead(peer, TAG, psmReadRearm), 'resume after hangup') then
        Ready;
      poll.Unsubscribe(peer, TAG);
    finally
      poll.Free;
      cli.ShutdownAndClose({rdwr=}true);
      peer.ShutdownAndClose({rdwr=}true);
      listener.Free;
    end;
  end;

begin
  CheckPoll(PollSocketClass);
  // exercise poll() too on Linux, without requiring a second compiler build
  few := PollFewSockets;
  try
    if few.ClassType <> PollSocketClass then
      CheckPoll(TPollSocketClass(few.ClassType));
  finally
    few.Free;
  end;
end;


type
  TAsyncRelaySlotTest = class(TAsyncConnectionRelay);
  TAsyncRelayTestServer = class(TAsyncServer);
  {$ifdef USE_WINIOCP}
  TAsyncRelayIocpTestServer = class(TAsyncServer)
  protected
    ReadEntered, ReadProceed: TSynEvent;
    ReadTimedOut: boolean;
    procedure HoldFirstRead(Sender: TPollAsyncConnection);
  end;
  {$endif USE_WINIOCP}
  TAsyncRelayTestConnection = class(TAsyncConnection)
  protected
    function OnRead: TPollAsyncSocketOnReadWrite; override;
    procedure OnAfterWriteSubscribe; override;
  public
    procedure SetFakeTlsSocket(aSocket: TNetSocket);
  end;
  {$ifndef USE_WINIOCP}
  TPollReadPendingTest = class(TPollReadSockets)
    function MergeRead(aConnection: TPollAsyncConnection): integer;
  end;
  TPollWritePendingTest = class(TPollAsyncSockets)
  protected
    function OnError(connection: TPollAsyncConnection;
      events: TPollSocketEvents): boolean; override;
    procedure OnClosed(connection: TPollAsyncConnection); override;
    procedure RegisterConnection(connection: TPollAsyncConnection); override;
  public
    ClosedCount: integer;
  end;
  {$endif USE_WINIOCP}
  TAsyncRelayWorkOwner = class(TAsyncConnections)
    function QueueClosed: boolean;
  end;

  TAsyncRelayStopThread = class(TThreadAbstract)
  protected
    Owner: TAsyncConnections;
    procedure Execute; override;
  end;

  TPollWakeTest = class(TPollSockets);
  TPollWakeGroup = class(TPollSocketAbstract);
  TPollWakeWaiter = class(TThreadAbstract)
  protected
    Poll: TPollWakeTest;
    Started: TSynEvent;
    WaitForSocket: boolean;
    Received: boolean;
    EmptyReturns: integer;
    Notification: TPollSocketResult;
    procedure Execute; override;
  end;

  PAsyncRelayWorkTestState = ^TAsyncRelayWorkTestState;
  TAsyncRelayWorkTestState = record
    Entered, Proceed, Destroyed: TSynEvent;
    Calls: integer;
    First, Second: TAsyncRelayWork;
    TimedOut: boolean;
  end;

  TAsyncRelayWorkTest = class(TAsyncConnectionRelay)
  protected
    fTest: PAsyncRelayWorkTestState;
    procedure ProcessWork(aOwner: TAsyncConnections;
      aWork: TAsyncRelayWork); override;
  public
    destructor Destroy; override;
  end;

{$ifdef USE_WINIOCP}
procedure TAsyncRelayIocpTestServer.HoldFirstRead(Sender: TPollAsyncConnection);
begin
  ReadEntered.SetEvent;
  ReadTimedOut := not ReadProceed.WaitFor(20000);
end;
{$endif USE_WINIOCP}

function TAsyncRelayWorkOwner.QueueClosed: boolean;
begin
  fRelayWorkSafe.Lock;
  result := fRelayWorkClosed;
  fRelayWorkSafe.UnLock;
end;

procedure TAsyncRelayStopThread.Execute;
begin
  Owner.Shutdown;
end;

procedure TPollWakeWaiter.Execute;
var
  deadline: Int64;
  remaining: integer;
begin
  Started.SetEvent;
  if not WaitForSocket then
  begin
    Received := Poll.GetOne(5000, 'relay-wait-wake', Notification);
    exit;
  end;
  // A control wake can end GetOne without returning a socket event.
  remaining := 1000;
  deadline := GetTickCount64 + remaining;
  repeat
    Received := Poll.GetOne(remaining, 'relay-wait-udp', Notification);
    if Received then
      exit;
    inc(EmptyReturns);
    remaining := deadline - GetTickCount64;
  until remaining <= 0;
end;

procedure TAsyncRelayWorkTest.ProcessWork(aOwner: TAsyncConnections;
  aWork: TAsyncRelayWork);
begin
  inc(fTest^.Calls);
  if fTest^.Calls = 1 then
  begin
    fTest^.First := aWork;
    TAsyncRelayWorkOwner(aOwner).QueueRelayWork(self, [arwForwardArm]);
    fTest^.Entered.SetEvent;
    // test-only barrier: publish new work while the current batch owns us
    fTest^.TimedOut := not fTest^.Proceed.WaitFor(5000);
  end
  else
    fTest^.Second := aWork;
end;

destructor TAsyncRelayWorkTest.Destroy;
begin
  if fTest <> nil then
    fTest^.Destroyed.SetEvent;
  inherited Destroy;
end;

function TAsyncRelayTestConnection.OnRead: TPollAsyncSocketOnReadWrite;
begin
  result := soClose; // any native read would stop the relay
end;

procedure TAsyncRelayTestConnection.OnAfterWriteSubscribe;
begin
  ESynLogSilent.RaiseU('unexpected protocol write subscription');
end;

procedure TAsyncRelayTestConnection.SetFakeTlsSocket(aSocket: TNetSocket);
var
  tls: TFakeNetTls;
begin
  fSocket := aSocket;
  tls := TFakeNetTls.Create;
  tls.fSocket := aSocket;
  fSecure := tls;
end;

{$ifndef USE_WINIOCP}

function TPollWritePendingTest.OnError(connection: TPollAsyncConnection;
  events: TPollSocketEvents): boolean;
begin
  result := false;
end;

procedure TPollWritePendingTest.OnClosed(connection: TPollAsyncConnection);
begin
  inc(ClosedCount); // test owns the instance; no owner or connection GC
end;

procedure TPollWritePendingTest.RegisterConnection(connection: TPollAsyncConnection);
begin
  // subscriptions are installed explicitly by the test
end;

function TPollReadPendingTest.MergeRead(aConnection: TPollAsyncConnection): integer;
var
  notif: TPollSocketResults;
begin
  notif.Count := 1;
  SetLength(notif.Events, 1);
  SetRes(notif.Events[0], TPollSocketTag(aConnection), [pseRead]);
  fPendingSafe.Lock;
  try
    result := MergePendingEvents(notif);
  finally
    fPendingSafe.UnLock;
  end;
end;

procedure TNetworkProtocols.DoPollReadPending(Sender: TObject);
var
  poll: TPollReadPendingTest;
  a, b, c: TAsyncRelayTestConnection;
  addr: TNetAddr;
  notif: TPollSocketResult;

  procedure CheckWriteHangup;
  var
    conn: TAsyncRelayTestConnection;
    sockets: TPollWritePendingTest;
    event: TPollSocketResult;
    tag: TPollSocketTag;
    token: byte;
  begin
    if not PollSocketClass.FollowEpoll then
      exit;
    conn := nil;
    sockets := nil;
    try
      sockets := TPollWritePendingTest.Create([], 1);
      conn := TAsyncRelayTestConnection.Create(nil, addr);
      conn.fHandle := 1;
      // A real epoll descriptor, but no TCP handshake, traffic or peer.
      conn.fSocket := NewRawSocket(nfIP4, nlTcp);
      if not Check(conn.Socket <> nil, 'write hangup socket') then
        exit;
      tag := TPollSocketTag(conn);
      if not Check(sockets.PollRead.ArmRead(conn.Socket, tag, psmReadOnce)) then
        exit;
      conn.SetFlag(fSubRead);
      conn.SetFlag(fHttpReadOnce);
      if not Check(sockets.PollRead.ArmRead(conn.Socket, tag, psmReadPause),
          'pause streaming reader') then
        exit;
      token := 1;
      conn.fWr.Append(@token, 1);
      if not Check(sockets.PollWrite.Subscribe(conn.Socket, [pseWrite], tag),
          'pending streaming write') then
        exit;
      conn.SetFlag(fSubWrite);
      CheckEqual(sockets.PollWrite.Count, 1, 'write subscription installed');
      CheckEqual(sockets.PollRead.Count, 1, 'read subscription installed');
      // Inject the exact terminal notification observed on Linux. No wait.
      SetRes(event, tag, [pseWrite, pseError, pseClosed]);
      sockets.ProcessWrite(event, 0);
      Check(conn.IsClosed, 'terminal write closes paused HTTP endpoint');
      CheckEqual(sockets.ClosedCount, 1, 'closed once');
      CheckEqual(sockets.PollWrite.Count, 0, 'write subscription retired');
      CheckEqual(sockets.PollRead.Count, 0, 'read subscription retired');
      Check(not sockets.PollWrite.GetOne(0, 'write-hangup', event),
        'no repeated terminal write event');
    finally
      if (sockets <> nil) and
         (conn <> nil) and
         not conn.IsClosed then
        sockets.Stop(conn, 'write-hangup cleanup');
      sockets.Free;
      conn.Free;
    end;
  end;

  function Next(expected: TPollAsyncConnection): boolean;
  begin
    result := Check(poll.GetOnePending(notif, 'read-pending'), 'pending read') and
              CheckEqual(ResToTag(notif), TPollSocketTag(expected), 'read tag');
  end;

begin
  if not Check(addr.SetFrom('127.0.0.1', '0', nlTcp) = nrOk, 'address') then
    exit;
  CheckWriteHangup;
  poll := nil;
  a := nil;
  b := nil;
  c := nil;
  try
    // No OS I/O is needed: feed the actual merge/dequeue path deterministically
    poll := TPollReadPendingTest.Create;
    a := TAsyncRelayTestConnection.Create(nil, addr);
    b := TAsyncRelayTestConnection.Create(nil, addr);
    c := TAsyncRelayTestConnection.Create(nil, addr);
    a.fHandle := 1;
    b.fHandle := 2;
    c.fHandle := 3;
    CheckEqual(poll.MergeRead(a), 1, 'first readiness');
    CheckEqual(poll.MergeRead(a), 0, 'deduplicate queued readiness');
    CheckEqual(poll.MergeRead(b), 1, 'second readiness');
    CheckEqual(poll.MergeRead(c), 1, 'third readiness');
    a.fRWSafe[0].Lock;
    try
      // Busy continuous read is skipped, but B and C keep the queue nonempty
      if not Next(b) then
        exit;
      Check(not a.HasFlagFast(fReadPending), 'discard clears pending bit');
    finally
      a.fRWSafe[0].UnLock;
    end;
    CheckEqual(poll.Pending, 1, 'queue has not drained');
    if not CheckEqual(poll.MergeRead(a), 1, 'readiness after unlock') then
      exit;
    CheckEqual(poll.MergeRead(a), 0, 'deduplicate new readiness');
    if not Next(c) or
       not Next(a) then
      exit;
    CheckEqual(poll.Pending, 0, 'queue drained');
    Check(not a.HasFlagFast(fReadPending), 'dequeue clears pending bit');

    // One-shot relay readiness cannot be discarded even if its owner is busy
    a.SetFlag(fRelayActive);
    a.fRWSafe[0].Lock;
    try
      CheckEqual(poll.MergeRead(a), 1, 'relay readiness');
      if not Next(a) then
        exit;
      Check(not a.HasFlagFast(fReadPending), 'relay pending bit cleared');
    finally
      a.fRWSafe[0].UnLock;
      a.ClearFlag(fRelayActive);
    end;

    // Initial accept() notifications do not necessarily set fReadPending
    poll.AddOnePending(TPollSocketTag(a), [pseRead], false);
    Check(not a.HasFlagFast(fReadPending), 'synthetic read without flag');
    if not Next(a) then
      exit;
    a.fHandle := 0;
    poll.AddOnePending(TPollSocketTag(a), [pseRead], false);
    poll.AddOnePending(0, [pseRead], false);
    Check(not poll.GetOnePending(notif, 'read-pending'), 'invalid tags ignored');
  finally
    poll.Free;
    c.Free;
    b.Free;
    a.Free;
  end;
end;

{$endif USE_WINIOCP}

procedure TNetworkProtocols.DoTcpRelayWork(Sender: TObject);
type
  TRelayFlow = (rfPaired, rfDialed, rfListener);
var
  raw: TAsyncServer;
  http: THttpAsyncServer;

  procedure CheckWake;
  var
    poll: TPollSockets;
    notif: TPollSocketResult;
    start: Int64;
    {$ifdef OSWINDOWS}
    iocp: TWinIocp;
    ev: TWinIocpEvent;
    bytes: cardinal;
    wakeup: boolean;
    {$endif OSWINDOWS}
  begin
    poll := TPollSockets.Create(nil, {aWakeup=}true);
    try
      if Check(poll.WakeUp, 'poll control wake') then
      begin
        start := GetTickCount64;
        Check(not poll.GetOne(5000, 'relay-work', notif), 'no socket event');
        Check(GetTickCount64 - start < 1000, 'no poll timeout');
        CheckEqual(poll.Pending, 0, 'no pending socket event');
        CheckEqual(poll.Count, 0, 'no subscription');
      end;
    finally
      poll.Free;
    end;
    {$ifdef OSWINDOWS}
    iocp := TWinIocp.Create;
    try
      if Check(iocp.WakeUp, 'IOCP control wake') then
      begin
        wakeup := false;
        Check(iocp.GetNext(5000, ev, bytes, @wakeup) = nil, 'no I/O reference');
        Check(wakeup, 'control notification');
        CheckEqual(iocp.Posted, 0, 'no outstanding I/O');
        CheckEqual(iocp.Count, 0, 'no subscription');
        iocp.Terminate;
        wakeup := true;
        Check(iocp.GetNext(5000, ev, bytes, @wakeup) = nil, 'terminated queue');
        Check(not wakeup, 'termination is not a control wake');
      end;
    finally
      iocp.Free;
    end;
    {$endif OSWINDOWS}
  end;

  procedure CheckActiveWait;
  var
    poll: TPollWakeTest;
    waiter: TPollWakeWaiter;
    started: TSynEvent;
    first, second: TNetSocket;
    addr: TNetAddr;
    start: Int64;
    token: byte;
    i: integer;

    function Subscribe(socket: TNetSocket; tag: TPollSocketTag): boolean;
    var
      notif: TPollSocketResult;
    begin
      result := Check(poll.Subscribe(socket, [pseRead], tag), 'subscribe wake test');
      if result and not poll.PollClass.FollowEpoll then
        // poll/select queues a control wake for each subscription
        result := Check(not poll.GetOne(1000, 'relay-wait-setup', notif),
                    'no socket event during subscription') and
                  Check(poll.fWakeReceived, 'subscription wake consumed');
    end;

  begin
    first := nil;
    second := nil;
    poll := TPollWakeTest.Create(nil, true);
    try
      if not Check(NewSocket('127.0.0.1', '0', nlUdp, true, 0, 0, 0, 0,
          first) = nrOk) or
         not Check(NewSocket('127.0.0.1', '0', nlUdp, true, 0, 0, 0, 0,
          second) = nrOk) or
         not Check(second.GetName(addr) = nrOk) then
        exit;
      if not PollSocketClass.FollowEpoll then
        TPollWakeGroup(poll.fPoll[0]).fMaxSockets := 2; // control + first
      if not Subscribe(first, 11) or
         not Subscribe(second, 22) or
         not CheckEqual(poll.Count, 2, 'both UDP sockets registered') then
        exit;
      if not PollSocketClass.FollowEpoll then
      begin
        CheckEqual(length(poll.fPoll), 2);
        poll.fPollIndex := 0; // enter group 1 on the next wait
      end;
      token := 1;
      for i := 0 to 1 do
      begin
        waiter := nil;
        started := TSynEvent.Create;
        try
          waiter := TPollWakeWaiter.Create(true);
          waiter.Poll := poll;
          waiter.Started := started;
          waiter.WaitForSocket := i = 1;
          waiter.Start;
          start := GetTickCount64;
          Check(started.WaitFor(1000), 'waiter started');
          if i = 0 then
            Check(poll.WakeUp, 'interrupt active wait')
          else
            Check(first.SendTo(@token, 1, addr) = nrOk, 'genuine socket readiness');
          waiter.WaitFor;
          if i = 0 then
          begin
            Check(GetTickCount64 - start < 1000, 'control wake returned promptly');
            Check(not waiter.Received, 'control wake returned no socket event');
          end
          else if waiter.Received then
          begin
            CheckEqual(ResToTag(waiter.Notification), 22, 'UDP readiness tag');
            Check(pseRead in ResToEvents(waiter.Notification), 'UDP socket readable');
          end
          else
            CheckUtf8(false, 'UDP readiness timeout port=% elapsed=%ms empty=% readable=%',
              [addr.Port, GetTickCount64 - start, waiter.EmptyReturns,
               neRead in second.WaitFor(0, [neRead])]);
          CheckEqual(poll.Pending, 0);
        finally
          waiter.Free;
          started.Free;
        end;
      end;
    finally
      poll.Free;
      if first <> nil then
        first.Close;
      if second <> nil then
        second.Close;
    end;
  end;

  procedure CheckStoppedDial(owner: TAsyncConnections; existing: integer);
  var
    listener: TCrtSocket;
    client, front: TNetSocket;
    addr: TNetAddr;
    handles: TConnectionAsyncHandleDynArray;
    received: RawByteString;
  begin
    client := nil;
    front := nil;
    listener := TCrtSocket.Bind('127.0.0.1:0');
    try
      if not Check(NewTcpClientSocket('127.0.0.1', listener.Port, 5000,
                  client) = nrOk, 'cancellation client connect') or
         not Check(neRead in listener.Sock.WaitFor(5000, [neRead])) or
         not Check(listener.Sock.Accept(front, addr, false) = nrOk) or
         not Check(listener.Sock.GetName(addr) = nrOk) or
         not Check(owner.DialTcpRelay(front, addr) = nrOk, 'start pending dial') or
         not Check(front = nil, 'pending dial owns frontend') or
         not Check(neRead in listener.Sock.WaitFor(5000, [neRead]),
           'pending dial reached upstream') then
        exit;
      // The connect consumer is blocked. The dial has the newest handle.
      handles := owner.GetConnectionHandles;
      if CheckEqual(length(handles), existing + 1, 'pending dial registered') and
         Check(owner.ConnectionRemove(handles[existing]), 'cancel pending dial') then
      begin
        Check(client.RecvWait(1000, received) = nrClosed, 'cancel closed frontend');
        CheckEqual(owner.ConnectionCount, existing, 'pending dial removed');
      end;
    finally
      listener.Free;
      client.Close;
      front.Close;
    end;
  end;
  {$ifdef USE_WINIOCP}
  procedure CheckIocpStoppedDial;
  var
    server: TAsyncRelayIocpTestServer;
    blocker: TNetSocket;
    token: byte;
  begin
    blocker := nil;
    server := TAsyncRelayIocpTestServer.Create('0', nil, nil,
      TAsyncRelayTestConnection, 'relay-dial-cancel', TSynLog, [acoRelayWork], 1);
    try
      server.ReadEntered := TSynEvent.Create;
      server.ReadProceed := TSynEvent.Create;
      server.WaitStarted(5);
      server.Sockets.OnFirstRead := server.HoldFirstRead;
      token := 1;
      if not Check(NewTcpClientSocket('127.0.0.1', server.Server.Port, 5000,
                  blocker) = nrOk, 'IOCP blocker connect') or
         not Check(blocker.SendAll(@token, 1) = nrOk, 'IOCP blocker send') or
         not Check(server.ReadEntered.WaitFor(5000), 'IOCP worker blocked') then
        exit;
      // The only recv/send worker is in HoldFirstRead, so it cannot dispatch
      // the ConnectEx completion. The listener uses its own completion port.
      CheckStoppedDial(server, 1);
    finally
      if server.ReadProceed <> nil then
        server.ReadProceed.SetEvent;
      blocker.Close;
      server.Shutdown; // join the recv/send worker before freeing its events
      Check(not server.ReadTimedOut, 'IOCP read barrier');
      server.ReadProceed.Free;
      server.ReadEntered.Free;
      server.Free;
    end;
  end;
  {$endif USE_WINIOCP}

  procedure CheckWork(owner: TAsyncConnections; discard: boolean);
  var
    state: TAsyncRelayWorkTestState;
    relay: TAsyncRelayWorkTest;
    stop: TAsyncRelayStopThread;
    deadline: Int64;
  begin
    relay := nil;
    FillCharFast(state, SizeOf(state), 0);
    state.Entered := TSynEvent.Create;
    state.Proceed := TSynEvent.Create;
    state.Destroyed := TSynEvent.Create;
    try
      relay := TAsyncRelayWorkTest.Create;
      relay.fTest := @state;
      if not Check(TAsyncRelayWorkOwner(owner).QueueRelayWork(relay,
           [arwForwardRead]), 'queue first action') or
         not Check(state.Entered.WaitFor(5000), 'writer woke without socket I/O') then
        exit;
      Check(state.First = [arwForwardRead], 'first batch');
      {$ifndef USE_WINIOCP}
      if not discard then
        CheckStoppedDial(owner, 0);
      {$endif USE_WINIOCP}
      if not Check(TAsyncRelayWorkOwner(owner).QueueRelayWork(relay,
           [arwForwardWrite]), 'queue next action') or
         not Check(TAsyncRelayWorkOwner(owner).QueueRelayWork(relay,
           [arwReverseRead, arwForwardWrite]), 'coalesce next actions') then
        exit;
      relay.Release; // only current and queued work may retain the instance
      relay := nil;
      if discard then
      begin
        stop := TAsyncRelayStopThread.Create(true);
        try
          stop.Owner := owner;
          stop.Start;
          deadline := GetTickCount64 + 3000;
          while not TAsyncRelayWorkOwner(owner).QueueClosed and
                (GetTickCount64 < deadline) do
            SleepHiRes(1);
          Check(TAsyncRelayWorkOwner(owner).QueueClosed, 'closed during dispatch');
        finally
          state.Proceed.SetEvent;
          stop.WaitFor;
          stop.Free;
        end;
      end
      else
        state.Proceed.SetEvent;
      if not Check(state.Destroyed.WaitFor(5000), 'last queue reference released') then
        exit;
      Check(not state.TimedOut, 'dispatch barrier');
      if discard then
        CheckEqual(state.Calls, 1, 'no dispatch after termination')
      else
      begin
        CheckEqual(state.Calls, 2, 'one entry for merged work');
        Check(state.Second = [arwForwardWrite, arwReverseRead, arwForwardArm], 'merged work bits');
      end;
    finally
      state.Proceed.SetEvent;
      if relay <> nil then
        relay.Release;
      owner.Shutdown; // join consumers before freeing the test state
      state.Destroyed.Free;
      state.Proceed.Free;
      state.Entered.Free;
    end;
  end;

  procedure CheckFlow(flow: TRelayFlow);
  var
    server: TAsyncServer;
    listener: TCrtSocket;
    client, origin, front, back, same, udp, unconnected, refused: TNetSocket;
    addr: TNetAddr;
    payload, received, buffered: RawByteString;
    deadline, acceptStart: Int64;
    status: TNetResult;

    function Connect(var outer, inner: TNetSocket): boolean;
    begin
      result := Check(NewTcpClientSocket('127.0.0.1', listener.Port, 5000,
                  outer) = nrOk, 'relay socket connect') and
                Check(neRead in listener.Sock.WaitFor(5000, [neRead]),
                  'relay socket accept ready') and
                Check(listener.Sock.Accept(inner, addr, false) = nrOk,
                  'relay socket accept');
    end;

    function ForwardAndFinish(source, dest: TNetSocket;
      alreadySent: integer = 0): boolean;
    var
      expected: RawByteString;
    begin
      Append(expected, buffered, payload); // no code page conversion
      SetLength(received, length(expected));
      result := Check(source.SendAll(@payload[alreadySent + 1],
                  length(payload) - alreadySent) = nrOk, 'send relay payload') and
                Check(source.ShutdownSend = nrOk, 'send FIN') and
                Check(dest.RecvAll(5000, pointer(received), length(received)) = nrOk,
                  'receive relay payload') and
                CheckEqual(received, expected, 'ordered relay payload') and
                Check(dest.RecvWait(5000, received) = nrClosed, 'receive FIN');
    end;

  begin
    client := nil;
    origin := nil;
    front := nil;
    back := nil;
    udp := nil;
    unconnected := nil;
    refused := nil;
    server := nil;
    listener := TCrtSocket.Bind('127.0.0.1:0');
    try
      if flow = rfListener then
      begin
        if not Check(listener.Sock.GetName(addr) = nrOk, 'relay listener upstream') then
          exit;
        server := TAsyncServer.CreateRelay('127.0.0.1:0', addr, 'relay-flow', TSynLog);
      end
      else
        server := TAsyncRelayTestServer.Create('0', nil, nil, TAsyncRelayTestConnection,
          'relay-flow', TSynLog, [acoRelayWork], 2);
      server.WaitStarted(5);
      payload := RandomWinAnsi(2 * ASYNC_RELAY_SLOT_SIZE + 17) + #0;
      if flow = rfListener then
      begin
        if not Check(NewTcpClientSocket('127.0.0.1', server.Server.Port, 5000,
                  client) = nrOk, 'connect through relay listener') then
          exit;
      end
      else if not Connect(client, front) then
        exit;
      if flow <> rfPaired then
      begin
        if (flow = rfDialed) and
           (not Check(addr.SetFrom('127.0.0.1', listener.Port, nlTcp) = nrOk,
              'resolved relay upstream') or
            not Check(server.DialTcpRelay(front, addr) = nrOk, 'dial TCP relay') or
            not Check(front = nil, 'dial owns frontend')) then
          exit;
        if not Check(neRead in listener.Sock.WaitFor(5000, [neRead]),
             'dial arrived at origin') or
           not Check(listener.Sock.Accept(origin, addr, false) = nrOk,
             'accept relay dial') then
          exit;
      end
      else
      begin
        if not Connect(origin, back) then
          exit;
        same := front;
        Check(server.StartTcpRelay(front, same) = nrInvalidParameter,
          'reject pairing a socket with itself');
        if not Check((front <> nil) and (front = same), 'reject keeps ownership') or
           not Check(addr.SetFrom('127.0.0.1', listener.Port, nlTcp) = nrOk) then
          exit;
        udp := addr.NewSocket(nlUdp);
        unconnected := addr.NewSocket(nlTcp);
        if not Check((udp <> nil) and (unconnected <> nil), 'preflight sockets') or
           not Check(addr.SocketConnect(udp, 5000) = nrOk, 'UDP connected') or
           not Check(udp.GetPeer(addr) = nrOk, 'UDP has a peer address') or
           not Check(server.StartTcpRelay(front, udp) = nrInvalidParameter,
             'reject connected UDP') or
           not Check((front = same) and (udp <> nil), 'UDP rejection keeps ownership') or
           not Check(server.StartTcpRelay(front, unconnected) <> nrOk,
             'reject unconnected TCP') or
           not Check((front = same) and (unconnected <> nil),
             'unconnected rejection keeps ownership') or
           not CheckEqual(server.ConnectionCount, 0, 'no registration on rejection') then
          exit;
        buffered := RandomWinAnsi(ASYNC_RELAY_SLOT_SIZE - 1) + #0;
        if not Check(server.StartTcpRelay(front, back, pointer(buffered),
                 length(buffered) + 1) = nrInvalidParameter, 'reject oversized prefix') or
           not Check((front = same) and (back <> nil), 'prefix rejection keeps ownership') or
           not Check(client.SendAll(pointer(payload), 1) = nrOk, 'queue first socket byte') or
           not Check(server.StartTcpRelay(front, back, pointer(buffered),
                 length(buffered)) = nrOk, 'start TCP relay with buffered input') or
           not Check((front = nil) and (back = nil), 'relay took both sockets') then
          exit;
      end;
      if not ForwardAndFinish(client, origin, ord(flow = rfPaired)) then
        exit;
      buffered := '';
      payload := 'response after FIN';
      if not ForwardAndFinish(origin, client) then
        exit;
      deadline := GetTickCount64 + 5000;
      while (server.ConnectionCount <> 0) and (GetTickCount64 < deadline) do
        SleepHiRes(1);
      CheckEqual(server.ConnectionCount, 0, 'relay endpoints retired');
      if flow = rfListener then
      begin
        CheckEqual(server.Accepted, 1, 'one accepted relay client');
        // An unconnected TCP socket makes the dial return before taking ownership.
        if not Check(addr.SetFrom('127.0.0.1', '0', nlTcp) = nrOk) then
          exit;
        unconnected := addr.NewSocket(nlTcp);
        if not Check(unconnected <> nil) or
           not Check(addr.SocketBind(unconnected) = nrOk) then
          exit;
        acceptStart := 0;
        Check(not TAsyncRelayTestServer(server).ProcessAcceptedConnection(
          unconnected, addr, false, acceptStart), 'relay dial rejected');
        Check(unconnected = nil, 'rejected relay dial consumes socket');
        server.MaxConnections := 0;
        if Check(NewTcpClientSocket('127.0.0.1', server.Server.Port, 5000,
             front) = nrOk, 'connect at relay connection limit') then
        begin
          Check(front.RecvWait(1000, received) = nrClosed, 'relay limit closes client');
          CheckEqual(server.Accepted, 2, 'relay limit rejects before dialing');
        end;
      end
      else if flow = rfDialed then
      begin
        // Reserve a local port without listening, so no other test can take it.
        client.Close;
        client := nil;
        if not Connect(client, front) or
           not Check(addr.SetFrom('127.0.0.1', '0', nlTcp) = nrOk) then
          exit;
        refused := addr.NewSocket(nlTcp);
        if not Check(refused <> nil, 'create refused upstream') or
           not Check(addr.SocketBind(refused) = nrOk, 'bind without listening') or
           not Check(refused.GetName(addr) = nrOk, 'get refused upstream address') then
          exit;
        {$ifdef OSDARWIN}
        // a bound socket with no listen() would timeout on macOS: release the
        // port just before dialing
        refused.Close;
        refused := nil;
        {$endif OSDARWIN}
        status := server.DialTcpRelay(front, addr);
        Check(status in [nrOk, nrRefused], 'dial posted or refused immediately');
        Check(front = nil, 'failed upstream dial consumed the frontend');
        Check(client.RecvWait(5000, received) = nrClosed, 'refusal closed frontend');
        deadline := GetTickCount64 + 5000;
        while (server.ConnectionCount <> 0) and (GetTickCount64 < deadline) do
          SleepHiRes(1);
        CheckEqual(server.ConnectionCount, 0, 'refused endpoint retired');
      end;
    finally
      server.Free;
      listener.Free;
      client.Close;
      origin.Close;
      front.Close;
      back.Close;
      udp.Close;
      unconnected.Close;
      refused.Close;
    end;
  end;

begin
  CheckFlow(rfPaired);
  CheckFlow(rfDialed);
  CheckFlow(rfListener);
  CheckWake;
  CheckActiveWait;
  {$ifdef USE_WINIOCP}
  CheckIocpStoppedDial;
  {$endif USE_WINIOCP}
  // raw writer must wake even before its first accepted connection
  raw := TAsyncServer.Create('0', nil, nil, TAsyncDialTestConnection,
    'relay-work', TSynLog, [acoRelayWork], 2);
  try
    raw.WaitStarted(5);
    CheckWork(raw, false);
  finally
    raw.Free;
  end;
  // HTTP uses a different writer wait on POSIX
  http := THttpAsyncServer.Create('0', nil, nil, 'relay-work', 2, 30, [hsoRelayWork]);
  try
    http.WaitStarted;
    CheckWork(http.Async, true);
  finally
    http.Free;
  end;
end;

procedure TNetworkProtocols.DoTcpRelaySlots(Sender: TObject);
const
  REVERSE_DATA: RawByteString = 'reverse'#0#13#10'payload';
  BUFFERED_PREFIX = 17;
var
  relay: TAsyncRelaySlotTest;
  frontconn, backconn: TAsyncRelayTestConnection;
  listener: TCrtSocket;
  client, front, origin, back: TNetSocket;
  addr: TNetAddr;
  sent, received, reversed, eof, buffered: RawByteString;
  i, total, revtotal, n: integer;
  p, q: pointer;
  res: TNetResult;

  function NewPair(var outer, inner: TNetSocket): boolean;
  begin
    result := Check(NewTcpClientSocket('127.0.0.1', listener.Port, 5000,
                outer) = nrOk, 'relay connect') and
              Check(neRead in listener.Sock.WaitFor(5000, [neRead]),
                'relay accept ready') and
              Check(listener.Sock.Accept(inner, addr, {async=}false) = nrOk,
                'relay accept') and
              Check(inner.MakeAsync = nrOk, 'relay nonblocking');
  end;

  function RelayConnection(sock: TNetSocket): TAsyncRelayTestConnection;
  begin
    if sock = front then
      result := frontconn
    else
      result := backconn;
  end;

  function ReceiveSlot(d: TAsyncRelayDirection; sock: TNetSocket;
    out r: TNetResult): boolean;
  var
    len: integer;
  begin
    result := false;
    r := nrFatalError;
    if not Check(sock.WaitFor(5000, [neRead, neError]) *
        [neRead, neClosed] <> [], 'relay readable') then
      exit;
    result := Check(relay.ReadSocket(d, RelayConnection(sock), r, len),
              'receive credit') and
              Check(r in [nrOk, nrClosed], 'relay receive') and
              Check(not relay.Aborted, 'valid receive completion');
  end;

  function DrainSlot(d: TAsyncRelayDirection; dest, sink: TNetSocket;
    var output: RawByteString; var written: integer): boolean;
  var
    buf, next: pointer;
    len, avail: integer;
    r: TNetResult;
  begin
    result := false;
    avail := relay.WriteBegin(d, buf);
    if avail <> 0 then
    begin
      // deterministically exercise a would-block before any real send
      relay.WriteEnd(d, nrRetry, 0);
      if not CheckEqual(relay.WriteBegin(d, next), avail, 'retry length') or
         not Check(next = buf, 'retry pointer') then
        exit;
    end;
    while avail <> 0 do
    begin
      // Release the inspection borrow before the production send claims it.
      relay.WriteEnd(d, nrRetry, 0);
      if not Check(neWrite in dest.WaitFor(5000, [neWrite]), 'relay writable') or
         not Check(relay.WriteSocket(d, RelayConnection(dest), 997, r, len),
              'send claim') or
         not Check((r = nrOk) and (len > 0) and (len <= avail), 'relay send') or
         not Check(len <= length(output) - written, 'output bounds') then
        exit;
      if not Check(sink.RecvAll(5000, @PByteArray(output)[written], len) = nrOk,
          'relayed bytes') then
        exit;
      inc(written, len);
      if len < avail then
      begin
        // a partial send must not make the slot available to the receiver
        if not CheckEqual(relay.ReadBegin(d, next), 0, 'partial write credit') then
          exit;
        Check(next = nil, 'no writable span');
        next := buf;
        inc(PByte(next), len);
        avail := avail - len;
        if not CheckEqual(relay.WriteBegin(d, buf), avail, 'remaining suffix') or
           not Check(buf = next, 'no compaction') then
          exit;
      end
      else
        avail := relay.WriteBegin(d, buf);
    end;
    result := Check(not relay.Aborted, 'valid write completion');
  end;

  function FinishDirection(d: TAsyncRelayDirection; dest, sink: TNetSocket): boolean;
  var
    r: TNetResult;
    len: integer;
  begin
    result := Check(relay.WriteSocket(d, RelayConnection(dest),
                ASYNC_RELAY_SLOT_SIZE, r, len),
                'FIN after drained payload') and
              Check(r = nrOk, 'forward FIN') and
              CheckEqual(len, 0, 'FIN carries no payload') and
              Check(sink.RecvWait(5000, eof) = nrClosed, 'relayed EOF') and
              Check(not relay.WriteSocket(d, RelayConnection(dest),
                ASYNC_RELAY_SLOT_SIZE, r, len),
                'no repeated FIN');
  end;

begin
  // A logical abort cannot release a receive or an immutable send borrow.
  relay := TAsyncRelaySlotTest.Create;
  try
    CheckEqual(relay.fSlot[ardForward].Data.Capacity, ASYNC_RELAY_SLOT_SIZE);
    CheckEqual(relay.fSlot[ardReverse].Data.Capacity, ASYNC_RELAY_SLOT_SIZE);
    if not CheckEqual(relay.ReadBegin(ardForward, p), ASYNC_RELAY_SLOT_SIZE) then
      exit;
    PByte(p)^ := $a5;
    relay.ReadEnd(ardForward, nrOk, 1);
    if not CheckEqual(relay.WriteBegin(ardForward, p), 1) or
       not CheckEqual(relay.ReadBegin(ardReverse, q), ASYNC_RELAY_SLOT_SIZE) then
      exit;
    relay.Abort;
    Check(relay.Aborted, 'aborted');
    Check(not relay.CanRelease, 'two outstanding borrows');
    CheckEqual(PByte(p)^, $a5, 'borrow still valid');
    relay.ReadEnd(ardReverse, nrOk, 1);
    Check(not relay.CanRelease, 'send still borrowed');
    relay.WriteEnd(ardForward, nrOk, 1);
    Check(relay.CanRelease, 'all borrows acknowledged');
    CheckEqual(relay.ReadBegin(ardForward, p), 0, 'no receive after abort');
    CheckEqual(relay.WriteBegin(ardReverse, p), 0, 'no send after abort');
  finally
    relay.Free;
  end;
  relay := TAsyncRelaySlotTest.Create;
  try
    CheckEqual(relay.ReadBegin(ardForward, p), ASYNC_RELAY_SLOT_SIZE);
    relay.ReadEnd(ardForward, nrClosed, -1); // reset/error is not orderly EOF
    Check(relay.Aborted, 'non-FIN close aborts the pair');
    Check(not relay.FinBegin(ardForward), 'no FIN on socket error');
    Check(relay.CanRelease, 'error acknowledged');
  finally
    relay.Free;
  end;
  // Two real TCP connections, with the forward slot deliberately held while
  // reverse traffic is sent and half-closed. No HTTP parser is involved.
  client := nil;
  front := nil;
  origin := nil;
  back := nil;
  frontconn := nil;
  backconn := nil;
  relay := nil;
  listener := TCrtSocket.Bind('127.0.0.1:0');
  try
    relay := TAsyncRelaySlotTest.Create;
    if not NewPair(client, front) or
       not NewPair(origin, back) then
      exit;
    // Exercise the same Recv/Send dispatch used by a TLS-enabled async
    // connection. FIN stays raw here: AttachRelay still rejects TLS until
    // INetTls can forward a proper close_notify half-close.
    frontconn := TAsyncRelayTestConnection.Create(nil, addr);
    backconn := TAsyncRelayTestConnection.Create(nil, addr);
    frontconn.SetFakeTlsSocket(front);
    backconn.SetFakeTlsSocket(back);
    FakeTlsReceiving := 0;
    FakeTlsSending := 0;
    SetLength(sent, ASYNC_RELAY_SLOT_SIZE + 17);
    for i := 1 to length(sent) do
      sent[i] := AnsiChar(i and $ff);
    SetLength(received, length(sent));
    SetLength(reversed, length(REVERSE_DATA));
    total := 0;
    revtotal := 0;
    // Real nonblocking Recv with no input returns nrRetry and restores credit.
    n := relay.ReadBegin(ardForward, p);
    if not CheckEqual(n, ASYNC_RELAY_SLOT_SIZE) then
      exit;
    res := frontconn.Recv(p, n);
    relay.ReadEnd(ardForward, res, n);
    if not Check(res = nrRetry, 'empty nonblocking receive') or
       not Check(not relay.Aborted, 'retry not fatal') then
      exit;
    {$ifdef OSPOSIX}
    client.SendBufferSize := 128 shl 10;
    front.RecvBufferSize := 128 shl 10;
    {$endif OSPOSIX}
    // Simulate the protocol having consumed a prefix before relay takeover.
    SetLength(buffered, BUFFERED_PREFIX);
    if not Check(client.SendAll(pointer(sent), length(sent)) = nrOk, 'forward data') or
       not Check(client.ShutdownSend = nrOk, 'forward EOF') or
       not Check(front.RecvAll(5000, pointer(buffered), length(buffered)) = nrOk,
         'protocol read ahead') or
       not CheckEqual(relay.ReadBuffered(ardForward, pointer(buffered),
         length(buffered)), BUFFERED_PREFIX, 'hand off protocol bytes') then
      exit;
    buffered := ''; // the slot owns its copy
    CheckEqual(relay.ReadBegin(ardForward, p), 0, 'stalled forward credit');
    Check(not relay.FinBegin(ardForward), 'FIN cannot overtake data');
    if not Check(origin.SendAll(pointer(REVERSE_DATA), length(REVERSE_DATA)) = nrOk,
         'reverse data') or
       not Check(origin.ShutdownSend = nrOk, 'reverse EOF') then
      exit;
    repeat
      if not ReceiveSlot(ardReverse, back, res) or
         not DrainSlot(ardReverse, front, client, reversed, revtotal) then
        exit;
    until res = nrClosed;
    CheckEqual(revtotal, length(REVERSE_DATA), 'reverse count');
    CheckEqual(reversed, REVERSE_DATA, 'reverse bytes while forward stalled');
    if not FinishDirection(ardReverse, front, client) then
      exit;
    Check(not relay.CanRelease, 'reverse FIN preserves forward data');
    CheckEqual(relay.ReadBegin(ardForward, p), 0, 'forward remains stalled');
    if not DrainSlot(ardForward, back, origin, received, total) then
      exit;
    repeat
      if not ReceiveSlot(ardForward, front, res) or
         not DrainSlot(ardForward, back, origin, received, total) then
        exit;
    until res = nrClosed;
    CheckEqual(total, length(sent), 'forward count');
    CheckEqual(received, sent, 'forward binary bytes');
    CheckEqual(relay.ReadBegin(ardForward, p), 0, 'no read after EOF');
    if not FinishDirection(ardForward, back, origin) then
      exit;
    Check(relay.CanRelease, 'both directions finished');
    Check(not relay.Aborted, 'clean half-close');
    Check(FakeTlsReceiving > 0, 'relay reads through TLS dispatch');
    Check(FakeTlsSending > 0, 'relay writes through TLS dispatch');
    CheckEqual(relay.fSlot[ardForward].Data.Capacity, ASYNC_RELAY_SLOT_SIZE);
    CheckEqual(relay.fSlot[ardReverse].Data.Capacity, ASYNC_RELAY_SLOT_SIZE);
  finally
    relay.Free;
    frontconn.Free;
    backconn.Free;
    client.ShutdownAndClose({rdwr=}true);
    front.ShutdownAndClose({rdwr=}true);
    origin.ShutdownAndClose({rdwr=}true);
    back.ShutdownAndClose({rdwr=}true);
    listener.Free;
  end;
end;

type
  TAsyncHttpProxyTest = class
  public
    First, Second, Front: THttpAsyncServer;
    RefusedPort: RawUtf8;
    procedure EditHeaders(const Method, Url: RawUtf8; Status: integer;
      var Headers: RawUtf8);
    procedure ReplaceInputHeaders(Ctxt: THttpServerRequest; var Headers: RawUtf8);
    function AuthorizeStream(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure ForwardStream(Ctxt: THttpServerRequest; var Headers: RawUtf8);
    function Request(Ctxt: THttpServerRequestAbstract): cardinal;
    function LocalEcho(Ctxt: THttpServerRequestAbstract;
      const Uri: TUriMatchName; Met: TUriRouterMethod;
      ProxyUrl: THttpProxyUrl): cardinal;
  end;

procedure TAsyncHttpProxyTest.EditHeaders(const Method, Url: RawUtf8;
  Status: integer; var Headers: RawUtf8);
begin
  if Headers <> '' then
    Append(Headers, #13#10);
  if ((Url = '/buffered/big-in') and (Status = 0)) or
     ((Url = '/api/big-out') and (Status <> 0)) then
    Headers := Join(['X-Test: ', RawUtf8OfChar('x', 70000)])
  else if Status = 0 then
    Append(Headers, 'X-Route: injected')
  else
    Append(Headers, 'X-Edited: yes');
  if (Status <> 0) and
     (Url = '/remote-ip/remote-ip') then
    AppendLine(Headers, ['x-Remote-IP: 192.0.2.6'], #13#10);
end;

procedure TAsyncHttpProxyTest.ReplaceInputHeaders(Ctxt: THttpServerRequest;
  var Headers: RawUtf8);
begin
  // after capture, discard the request context's original reference; the
  // response policy must still expand the original values, not this field
  Ctxt.InHeaders := 'X-Policy-URI: changed by callback';
end;

function TAsyncHttpProxyTest.AuthorizeStream(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  if FindNameValue(pointer(Ctxt.InHeaders), 'X-STREAM-ALLOW:') <> nil then
    result := HTTP_SUCCESS
  else
    result := HTTP_FORBIDDEN;
end;

procedure TAsyncHttpProxyTest.ForwardStream(Ctxt: THttpServerRequest;
  var Headers: RawUtf8);
begin
  AppendLine(Headers, ['X-Stream-Callback: yes'], #13#10);
end;

function TAsyncHttpProxyTest.LocalEcho(Ctxt: THttpServerRequestAbstract;
  const Uri: TUriMatchName; Met: TUriRouterMethod;
  ProxyUrl: THttpProxyUrl): cardinal;
begin
  Ctxt.OutContent := Ctxt.InContent;
  Ctxt.OutContentType := BINARY_CONTENT_TYPE;
  if Ctxt.Url = '/local-remote-ip/x' then
    Ctxt.AddOutHeader(['X_Remote-IP: 192.0.2.9'#13#10'X-Remote-IP: 192.0.2.10']);
  result := HTTP_SUCCESS;
end;

function TAsyncHttpProxyTest.Request(Ctxt: THttpServerRequestAbstract): cardinal;
const
  ECHO_HEADERS: array[0..6] of RawUtf8 = (
    'X-REAL-IP', 'X-FORWARDED-FOR', 'X-FORWARDED-PROTO', 'X-FORWARDED-HOST',
    'X-FORWARDED-PORT', 'X-FORWARDED-PREFIX', 'USER-AGENT');
var
  r: THttpServerRequest absolute Ctxt;
  uri: TUri;
  port, value: RawUtf8;
  i: integer;
begin
  if r.Server = Front then
  begin
    if Ctxt.Url = '/first' then
      port := First.Async.Server.Port
    else if Ctxt.Url = '/refused' then
      port := RefusedPort
    else
      port := Second.Async.Server.Port;
    if uri.From('http://127.0.0.1:' + port + Ctxt.Url) then
      if Ctxt.Url = '/limit' then
        result := HttpAsyncProxyRequest(r, uri, '', 4)
      else
        result := HttpAsyncProxyRequest(r, uri)
    else
      result := HTTP_BADREQUEST;
    exit;
  end;
  Ctxt.OutContentType := BINARY_CONTENT_TYPE;
  if r.Server = First then
    Ctxt.OutContent := 'first'
  else if PosEx('/base/', Ctxt.Url) = 1 then
  begin
    // exercise AddAsyncProxy route rewriting, method/body forwarding and headers
    Ctxt.OutContent := Ctxt.InContent;
    Ctxt.OutCustomHeaders := 'X-Origin-Request: ' + Ctxt.Method + ' ' + Ctxt.Url;
    if GetHeader(Ctxt.InHeaders, 'X-POLICY-URI', value) then
    begin
      Ctxt.AddOutHeader(['X-Origin-Policy-URI: ', value]);
      if GetHeader(Ctxt.InHeaders, 'X-POLICY-INFO', value) then
        Ctxt.AddOutHeader(['X-Origin-Policy-Info: ', value]);
      if GetHeader(Ctxt.InHeaders, 'REFERER', value) then
        Ctxt.AddOutHeader(['X-Leaked-Referer: ', value]);
      Ctxt.AddOutHeader(['X-Policy-Replace: old'#13#10'x-policy-replace: older']);
      Ctxt.AddOutHeader(['X-Policy-Remove: old']);
      Ctxt.AddOutHeader(['Set-Cookie: origin=1']);
      Ctxt.AddOutHeader(['X-Policy-Multi: old']);
      Ctxt.AddOutHeader(['X-Policy-Default: origin']);
      if GetHeader(Ctxt.InHeaders, 'X-POLICY-COPY', value) then
        Ctxt.AddOutHeader(['X-Origin-Policy-Copy: ', value]);
      if GetHeader(Ctxt.InHeaders, 'X-POLICY-DEFAULT', value) then
        Ctxt.AddOutHeader(['X-Origin-Policy-Default: ', value]);
      if GetHeader(Ctxt.InHeaders, 'X-POLICY-APPEND', value) then
        Ctxt.AddOutHeader(['X-Origin-Policy-Append: ', value]);
      if PosEx('X-Policy-Append: appended', Ctxt.InHeaders) <> 0 then
        Ctxt.AddOutHeader(['X-Origin-Appended: yes']);
    end;
    if GetHeader(Ctxt.InHeaders, 'HOST', value) then
      Ctxt.OutCustomHeaders := Ctxt.OutCustomHeaders + #13#10 +
        'X-Origin-Host: ' + value;
    if GetHeader(Ctxt.InHeaders, 'X-ROUTE', value) then
      Ctxt.OutCustomHeaders := Ctxt.OutCustomHeaders + #13#10 +
        'X-Origin-Route: ' + value;
    if GetHeader(Ctxt.InHeaders, 'CONTENT-ENCODING', value) then
      Ctxt.AddOutHeader(['X-Origin-Content-Encoding: ', value]);
    for i := low(ECHO_HEADERS) to high(ECHO_HEADERS) do
      if GetHeader(Ctxt.InHeaders, ECHO_HEADERS[i], value) then
        Ctxt.AddOutHeader(['X-Origin-', ECHO_HEADERS[i], ': ', value]);
    if GetHeader(Ctxt.InHeaders, 'X_FORWARDED_FOR', value) or
       GetHeader(Ctxt.InHeaders, 'X-SSL-AUTHENTICATED', value) then
      Ctxt.AddOutHeader(['X-Leaked-Identity: ', value]);
  end
  else if Ctxt.Url = '/limit' then
    Ctxt.OutContent := 'too large'
  else
    Ctxt.OutContent := Ctxt.InContent;
  if (PosEx('/base/', Ctxt.Url) <> 1) and
     GetHeader(Ctxt.InHeaders, 'X-ROUTE', value) then
    Ctxt.OutCustomHeaders := 'X-Origin: ' + value;
  if GetHeader(Ctxt.InHeaders, 'X-LOCAL', value) then
    Ctxt.OutContent := 'leaked connection option';
  if Ctxt.Url = '/base/slow' then
    Ctxt.OutContent := RawUtf8OfChar('s', 4 shl 20);
  if Ctxt.Url = '/base/large' then
    Ctxt.OutContent := RawUtf8OfChar('l', 9 shl 20);
  if Ctxt.Url = '/base/upload-digest' then
    // validate a large binary upload without sending it back over both sockets
    Ctxt.OutContent := FormatUtf8('%:%', [length(Ctxt.InContent),
      crc32cHash(Ctxt.InContent)]);
  if Ctxt.Url = '/base/remote-ip' then
    Ctxt.AddOutHeader(['X-Remote-IP: 192.0.2.1'#13#10'x-remote-ip: 192.0.2.2'#13#10 +
      'X_Remote_IP: 192.0.2.3'#13#10'X-Remote_IP: 192.0.2.4'#13#10 +
      'X-Remote-IP-Note: kept'#13#10'X_Remote-IP: 192.0.2.5']);
  if Ctxt.Url = '/base/range' then
  begin
    // Let the origin HTTP engine apply Range to the full representation.
    Ctxt.OutContent := '0abc456';
    if GetHeader(Ctxt.InHeaders, 'RANGE', value) then
      Ctxt.AddOutHeader(['X-Origin-Range: ', value]);
  end;
  result := HTTP_SUCCESS;
end;

type
  TTestNegotiateAuthServer = class(THttpAuthServer)
  public
    function Realm: RawUtf8; override;
    function Challenge(const Scheme: RawUtf8; Opaque: Int64): RawUtf8; override;
    function Authenticate(const Scheme: RawUtf8; const Request: THttpAuthRequest;
      out User, Response: RawUtf8): TAuthServerResult; override;
  end;

  TTestNegotiateAuthSettings = class(THttpAuthServerSettings)
  public
    function NewServer: IHttpAuthServer; override;
  end;

var
  TestNegotiateAuthCalls: integer;

function TTestNegotiateAuthServer.Realm: RawUtf8;
begin
  result := '';
end;

function TTestNegotiateAuthServer.Challenge(const Scheme: RawUtf8;
  Opaque: Int64): RawUtf8;
begin
  result := 'WWW-Authenticate: Negotiate'#13#10;
end;

function TTestNegotiateAuthServer.Authenticate(const Scheme: RawUtf8;
  const Request: THttpAuthRequest; out User, Response: RawUtf8): TAuthServerResult;
begin
  LockedInc32(@TestNegotiateAuthCalls);
  User := '';
  Response := '';
  result := asrRejected;
  // Deliberately fake GSS tokens: exercise the generic HTTP lifecycle only.
  if (Scheme = 'Negotiate') and (Request.Token = 'ZmFrZQ==') then
  begin
    User := 'machine$@EXAMPLE.COM';
    Response := 'WWW-Authenticate: Negotiate ZmluYWw='#13#10;
    result := asrMatch;
  end;
end;

function TTestNegotiateAuthSettings.NewServer: IHttpAuthServer;
begin
  result := TTestNegotiateAuthServer.Create;
end;

procedure TNetworkProtocols.DoHttpAsyncProxy(Sender: TObject);
var
  env: TAsyncHttpProxyTest;
  client: THttpClientSocket;
  raw: THttpSocket;
  line: RawUtf8;
  settings: THttpProxyServerSettings;
  proxy: THttpProxyServer;
  payload: RawByteString;
  uri: RawUtf8;
  addr: TNetAddr;
  refused: TNetSocket;
  listener: TCrtSocket;
  readbytes, streambytes: integer;
  {$ifdef USE_OPENSSL}
  tls: TNetTlsContext;
  {$endif USE_OPENSSL}

  function Start(const name: RawUtf8; options: THttpServerOptions = []): THttpAsyncServer;
  begin
    result := THttpAsyncServer.Create('127.0.0.1:0', nil, nil, name, 2, 30000, options);
    result.OnRequest := env.Request;
    result.WaitStarted;
  end;

  procedure CheckRemoteIPHeader(const Headers, Expected: RawUtf8);
  var
    value: RawUtf8;
    len: PtrInt;
  begin
    if Expected = '' then
      Check(FindNameValue(pointer(Headers), 'X-REMOTE-IP:') = nil, 'no response IP')
    else
    begin
      Check(GetHeader(Headers, 'X-REMOTE-IP', value));
      CheckEqual(value, Expected, 'resolved response IP');
      Check(FindNameValuePointerUnique(pointer(Headers), 'X-REMOTE-IP:', len) <> nil,
        'exactly one response IP');
    end;
    Check(FindNameValue(pointer(Headers), 'X_REMOTE_IP:') = nil, 'no underscore alias');
    Check(FindNameValue(pointer(Headers), 'X_REMOTE-IP:') = nil, 'no mixed alias');
    Check(FindNameValue(pointer(Headers), 'X-REMOTE_IP:') = nil, 'no mixed alias');
  end;

  procedure CheckPeerAddressCache;
  var
    addr: TNetAddr;
    conn: THttpAsyncServerConnection;
    ip6: TNetIP6;
    ip: RawUtf8;
    peer: TIpAddr;
  begin
    addr.Clear;
    Check(addr.SetIP4Port(cLocalhost32, 12345) = nrOk);
    conn := THttpAsyncServerConnection.Create(nil, addr);
    try
      peer := conn.Peer;
      Check(peer.Family = nfIP4);
      conn.GetPeerIP(ip);
      CheckEqual(ip, '127.0.0.1');
      CheckEqual(peer.Ip4, cLocalhost32);
      FillChar(ip6, SizeOf(ip6), 0);
      PByteArray(@ip6)^[15] := 1;
      Check(addr.SetIP6Port(ip6, 12345) = nrOk);
      conn.Recycle(addr);
      peer := conn.Peer;
      Check(peer.Family = nfIP6);
      conn.GetPeerIP(ip);
      CheckEqual(ip, '::1');
      Check(IsEqual(peer.Ip6.b, ip6.b), 'cached IPv6 peer bytes');
      Check(addr.SetIP4Port(ToIP4('192.0.2.1'), 12345) = nrOk);
      conn.Recycle(addr);
      peer := conn.Peer;
      Check(peer.Family = nfIP4);
      conn.GetPeerIP(ip);
      CheckEqual(ip, '192.0.2.1');
      CheckEqual(peer.Ip4, ToIP4('192.0.2.1'));
    finally
      conn.Free;
    end;
  end;

  procedure CheckTrustedProxyChains;
  const
    LOOPBACK = '127.0.0.1';
    XFF = 'X-Forwarded-For: ';
    POLICY = '{"X-Test-Remote":"$remote_addr","X-Test-Peer":"$realip_remote_addr"}';
  var
    cfg: THttpProxyServerSettings;
    srv: THttpProxyServer;
    c: THttpClientSocket;
    sock: THttpSocket;
    reply: RawUtf8;
    trust: TRawUtf8DynArray;
    target: RawUtf8;
    failed: boolean;
    bak: boolean;

    procedure Expect(const Path, Headers, Ip, Chain: RawUtf8);
    begin
      CheckEqual(c.Get(Path, 5000, Headers), HTTP_SUCCESS);
      CheckEqual(c.HeaderGetValue('X-ORIGIN-X-REAL-IP'), Ip);
      CheckEqual(c.HeaderGetValue('X-ORIGIN-X-FORWARDED-FOR'), Chain);
      CheckEqual(c.HeaderGetValue('X-TEST-REMOTE'), Ip);
      CheckRemoteIPHeader(c.Headers, Ip);
      CheckEqual(c.HeaderGetValue('X-TEST-PEER'), LOOPBACK);
      CheckEqual(c.HeaderGetValue('X-ORIGIN-X-FORWARDED-PROTO'), 'http');
      CheckEqual(c.HeaderGetValue('X-LEAKED-IDENTITY'), '');
    end;

    function Open: boolean;
    begin
      srv := THttpProxyServer.Create(cfg);
      srv.Start;
      c := THttpClientSocket.Open(LOOPBACK, srv.Server.Async.Server.Port);
      result := Check(c <> nil);
    end;

  begin
    cfg := THttpProxyServerSettings.Create;
    srv := nil;
    c := nil;
    try
      cfg.Server.Port := LOOPBACK + ':0';
      cfg.Server.ThreadCount := 2;
      target := 'http://127.0.0.1:' + env.Second.Async.Server.Port + '/base';
      with cfg.AddAsyncProxy(target, '/buffered') do
      begin
        AllowedIPs := LOOPBACK;
        ResponseHeaders := _Json(POLICY);
        SetOptions([hpoSendRemoteIPResponseHeader]);
      end;
      with cfg.AddAsyncProxy(target, '/alternate') do
      begin
        AllowedIPs := LOOPBACK;
        ResponseHeaders := _Json(POLICY);
        SetOptions([hpoSendRemoteIPResponseHeader]);
      end;
      with cfg.AddAsyncProxy(target, '/denied') do
      begin
        AllowedIPs := '198.51.100.42';
        SetOptions([hpoSendRemoteIPResponseHeader]);
      end;
      with cfg.AddAsyncProxy(target, '/tls-auth') do
      begin
        Authentication := _Json('{"mode":"basic","realm":"tls",' +
          '"users":{"reader":"secret"}}');
      end;
      SetLength(trust, 3);
      trust[0] := LOOPBACK + '/32';
      trust[1] := '10.10.0.0/24';
      trust[2] := '2001:db8:feed::/48';
      cfg.Server.TrustedProxies := trust;
      if not Open then
        exit;
      // The untrusted prefix must not be used, even behind two trusted hops.
      Expect('/buffered/get', XFF + '192.0.2.1, 198.51.100.42, 10.10.0.10',
        '198.51.100.42', '198.51.100.42, 10.10.0.10, ' + LOOPBACK);
      Expect('/alternate/get', XFF + '192.0.2.1, 2001:db8:abcd::1, ' +
        '2001:db8:feed::5, 10.10.0.10'#13#10'X-Forwarded-Proto: https',
        '2001:db8:abcd::1', '2001:db8:abcd::1, 2001:db8:feed::5, 10.10.0.10, ' + LOOPBACK);
      // Keep the original IP spelling, but normalize comma/space separators.
      Expect('/alternate/get', XFF + #9'192.0.2.1 , 198.51.100.42'#9',' +
        #9'2001:DB8:FEED::5  ,10.10.0.10'#9,
        '198.51.100.42', '198.51.100.42, 2001:DB8:FEED::5, 10.10.0.10, ' + LOOPBACK);
      // All hops trusted: retain the leftmost address and the complete suffix.
      Expect('/buffered/get', XFF + '10.10.0.1,2001:db8:feed::5',
        '10.10.0.1', '10.10.0.1, 2001:db8:feed::5, ' + LOOPBACK);
      Expect('/alternate/get', XFF + CsvOfValue('10.10.0.1', 32, ','),
        '10.10.0.1', CsvOfValue('10.10.0.1', 32, ', ') + ', ' + LOOPBACK);
      Expect('/buffered/get', XFF + CsvOfValue('10.10.0.1', 33, ','),
        LOOPBACK, LOOPBACK);
      // Even discarded hops must be syntactically valid, with no empty entries.
      Expect('/alternate/get', XFF + 'bad, 198.51.100.42, 10.10.0.10', LOOPBACK, LOOPBACK);
      Expect('/buffered/get', XFF + ',198.51.100.42,10.10.0.10', LOOPBACK, LOOPBACK);
      Expect('/alternate/get', XFF + '198.51.100.42,,10.10.0.10', LOOPBACK, LOOPBACK);
      // No inherited chain on the same connection, across both routes.
      Expect('/buffered/get', '', LOOPBACK, LOOPBACK);
      Expect('/alternate/get', XFF + 'bad, 10.10.0.10', LOOPBACK, LOOPBACK);
      Expect('/buffered/get', XFF + '198.51.100.42,', LOOPBACK, LOOPBACK);
      Expect('/alternate/get', XFF + '198.51.100.42'#13#10 + XFF + '10.10.0.10',
        LOOPBACK, LOOPBACK);
      Expect('/buffered/get', 'X_Forwarded_For: 198.51.100.42', LOOPBACK, LOOPBACK);
      CheckEqual(srv.Server.Async.Accepted, 1, 'trusted chain keep-alive');
      // A hop-by-hop nomination must not be used as forwarding metadata.
      sock := THttpSocket.Open(LOOPBACK, srv.Server.Async.Server.Port, nlTcp, 5000);
      if Check(sock <> nil) then
      try
        sock.CreateSockIn;
        sock.SndLow('GET /alternate/get HTTP/1.1'#13#10'Host: localhost'#13#10 +
          'Connection: keep-alive'#13#10 + XFF + '198.51.100.42'#13#10 +
          'Connection: x-custom, x-FoRwArDeD-fOr'#13#10#13#10);
        sock.SockRecvLn(reply);
        if Check(PosEx(' 200 ', reply) > 0) and Check(sock.GetHeader(true)) then
        begin
          CheckEqual(sock.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-FOR'), LOOPBACK);
          sock.GetBody;
        end;
      finally
        sock.Free;
      end;
      CheckEqual(c.Get('/denied/get', 5000, XFF + '198.51.100.42'), HTTP_FORBIDDEN,
        'AllowedIPs still checks TCP peer');
      CheckRemoteIPHeader(c.Headers, '');
      CheckEqual(c.Get('/tls-auth/get', 5000, XFF + '198.51.100.42'#13#10 +
        'X-Forwarded-Proto: https'#13#10'Authorization: Basic cmVhZGVyOnNlY3JldA=='),
        HTTP_FORBIDDEN, 'forwarded scheme cannot authorize cleartext Basic');
      FreeAndNil(c);
      FreeAndNil(srv);
      // Trust only a different network, not the actual loopback peer.
      SetLength(trust, 1);
      trust[0] := '10.10.0.0/24';
      cfg.Server.TrustedProxies := trust;
      if not Open then
        exit;
      srv.Server.RemoteIPHeader := 'X-Real-IP'; // native resolver must take precedence
      Expect('/alternate/get', XFF + '198.51.100.42, 10.10.0.10'#13#10 +
        'X-Real-IP: 198.51.100.42', LOOPBACK, LOOPBACK);
      FreeAndNil(c);
      FreeAndNil(srv);
      // Invalid CIDR or a trust-all network is rejected before listening.
      trust[0] := '10.10.0.0/33';
      cfg.Server.TrustedProxies := trust;
      srv := THttpProxyServer.Create(cfg);
      failed := false;
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          srv.Start;
        except
          on E: EHttpProxyServer do
            failed := true;
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      Check(failed, 'invalid trusted proxy CIDR');
      Check(srv.Server = nil, 'no listener on invalid trusted proxy config');
      FreeAndNil(srv);
      trust[0] := '::/0';
      cfg.Server.TrustedProxies := trust;
      srv := THttpProxyServer.Create(cfg);
      failed := false;
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          srv.Start;
        except
          on E: EHttpProxyServer do
            failed := true;
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      Check(failed, 'trust-all CIDR rejected');
      Check(srv.Server = nil, 'no listener on trust-all config');
      FreeAndNil(srv);
      // Keep the old explicit single-header mode, without cross-request leakage.
      cfg.Server.TrustedProxies := nil;
      if not Open then
        exit;
      srv.Server.RemoteIPHeader := 'X-Real-IP';
      Expect('/buffered/get', 'X-Real-IP: 198.51.100.42', '198.51.100.42', '198.51.100.42');
      Expect('/alternate/get', '', LOOPBACK, LOOPBACK);
      CheckEqual(srv.Server.Async.Accepted, 1, 'legacy RemoteIPHeader keep-alive');
    finally
      c.Free;
      srv.Free;
      cfg.Free;
    end;
  end;

  procedure CheckForwardHeaders(const Path, Host, Prefix: RawUtf8);
  var
    c: THttpSocket;
    status: RawUtf8;
  begin
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      c.SndLow('GET ' + Path + ' HTTP/1.1'#13#10 +
        'Host: public.example:8443'#13#10'User-Agent: proxy-test-agent'#13#10 +
        'X-Real-IP: 192.0.2.1'#13#10'X-Forwarded-For: 192.0.2.2'#13#10 +
        'X_FORWARDED_FOR: 192.0.2.3'#13#10'X-Forwarded-Host: forged'#13#10 +
        'X-Forwarded-Proto: https'#13#10'X-Forwarded-Port: 443'#13#10 +
        'X-Forwarded-Prefix: /forged'#13#10'X-Ssl-Authenticated: SUCCESS'#13#10 +
        'Connection: X-Forwarded-For'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-HOST'), Host);
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-REAL-IP'), '127.0.0.1');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-FOR'), '127.0.0.1');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-PROTO'), 'http');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-HOST'), 'public.example:8443');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-PORT'), '8443');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-PREFIX'), Prefix);
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-USER-AGENT'), 'proxy-test-agent');
      Check(not c.Http.HeaderHasValue('X-LEAKED-IDENTITY:'));
      c.GetBody;
      // The next request must not inherit the previous authority or agent.
      c.SndLow('GET ' + Path + ' HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      if Host = 'public.example:8443' then
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-HOST'), 'localhost')
      else
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-HOST'), Host);
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-HOST'), 'localhost');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-X-FORWARDED-PORT'), '80');
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-USER-AGENT'), '');
      c.GetBody;
    finally
      c.Free;
    end;
  end;

  procedure CheckRequestLimit(const Path, Framing, Body: RawUtf8;
    Status: integer; const Echo: RawUtf8 = ''; const Encoding: RawUtf8 = '');
  var
    c: THttpSocket;
    reply, expected, headers: RawUtf8;
  begin
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    if not Check(c <> nil) then
      exit;
    try
      c.CreateSockIn;
      headers := Framing;
      if Encoding <> '' then
        Append(headers, 'Content-Encoding: ' + Encoding + #13#10);
      c.SndLow(Join(['POST ', Path, ' HTTP/1.1'#13#10'Host: localhost'#13#10 +
        'Content-Type: application/octet-stream'#13#10, headers, #13#10, Body]));
      c.SockRecvLn(reply);
      FormatUtf8(' % ', [Status], expected);
      if CheckUtf8(PosEx(expected, reply) > 0, Join([Path, ': ', reply])) and
         (Status = HTTP_SUCCESS) and Check(c.GetHeader(true)) then
      begin
        c.GetBody;
        CheckEqual(c.Http.Content, Echo);
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-CONTENT-ENCODING'), Encoding);
      end;
    finally
      c.Free;
    end;
  end;

  procedure CheckRequestLimits;
  const
    FIXED4 = 'Content-Length: 4'#13#10;
    FIXED5 = 'Content-Length: 5'#13#10;
    CHUNKED = 'Transfer-Encoding: chunked'#13#10;
    EXPECT100 = 'Expect: 100-continue'#13#10;
    CLOSE = 'Connection: close'#13#10;
    CHUNKS4 = '2'#13#10'ab'#13#10'2'#13#10'cd'#13#10'0'#13#10#13#10;
    CHUNKS5 = '2'#13#10'ab'#13#10'3'#13#10; // no oversized chunk data sent
  var
    oldlimit: Int64;
    accepted: Int64;
    big, chunks, digest, path, gzip, legacy: RawUtf8;
    i: integer;
  begin
    CheckRequestLimit('/limit-buffered/x', FIXED4 + CLOSE, 'abcd', HTTP_SUCCESS, 'abcd');
    CheckRequestLimit('/limit-buffered/x', FIXED5 + EXPECT100 + CLOSE, '', HTTP_PAYLOADTOOLARGE);
    CheckRequestLimit('/limit-buffered/x', CHUNKED + CLOSE, CHUNKS4, HTTP_SUCCESS, 'abcd');
    CheckRequestLimit('/limit-buffered/x', CHUNKED + CLOSE, CHUNKS5, HTTP_PAYLOADTOOLARGE);
    // A configured limit is never allowed to enlarge the buffered transport cap.
    CheckRequestLimit('/limit-large/x', 'Content-Length: 8388609'#13#10 + EXPECT100 + CLOSE,
      '', HTTP_PAYLOADTOOLARGE);
    CheckRequestLimit('/limit-large/x', CHUNKED + CLOSE, '800001'#13#10, HTTP_PAYLOADTOOLARGE);
    // #947: /limit-large has a body-dependent callback, so it buffers.
    // Genuine gzip and legacy WAPT zlib, both representing 'ab'.
    gzip := mormot.core.text.HexToBin('1f8b08000000000002ff4b4c02006d48839e02000000');
    legacy := mormot.core.text.HexToBin('789c4b4c0200012600c4');
    CheckEqual(client.Request('/limit-large/x', 'POST', 5000,
      'Content-Encoding: gzip', gzip, BINARY_CONTENT_TYPE), HTTP_SUCCESS);
    CheckEqual(client.Content, gzip, 'buffered gzip bytes');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-CONTENT-ENCODING'), 'gzip');
    // A local route on the same connection must still decode gzip.
    accepted := proxy.Server.Async.Accepted;
    CheckEqual(client.Request('/local-echo/x', 'POST', 5000,
      'Content-Encoding: gzip', gzip, BINARY_CONTENT_TYPE), HTTP_SUCCESS);
    CheckEqual(client.Content, 'ab', 'local gzip decoded');
    CheckEqual(proxy.Server.Async.Accepted, accepted, 'same frontend connection');
    CheckRequestLimit('/limit-large/x',
      CHUNKED + CLOSE, Join(['a'#13#10, legacy, #13#10'0'#13#10#13#10]),
      HTTP_SUCCESS, legacy, 'gzip');
    // Just above the buffered cap, with distinct bytes across the pipe boundaries.
    // The origin returns length + CRC32C instead of echoing the whole upload:
    // all four combinations below transfer less data than two full 9 MiB echoes.
    big := RawUtf8OfChar('p', (8 shl 20) + 1);
    for i := 0 to 127 do
      big[(i shl 16) + 1] := AnsiChar(i);
    big[length(big)] := #0;
    digest := FormatUtf8('%:%', [length(big), crc32cHash(big)]);
    // Neither chunk alone exceeds the old cap, but their cumulative size does.
    chunks := '400000'#13#10 + copy(big, 1, 4 shl 20) + #13#10'400001'#13#10 +
      copy(big, (4 shl 20) + 1, MaxInt) + #13#10'0'#13#10#13#10;
    for i := 0 to 1 do
    begin
      if i = 0 then
        path := '/limit-streamed/upload-digest'
      else
        path := '/limit-streamed-independent/upload-digest';
      // streaming is independent of affinity, but still honors the route limit
      CheckRequestLimit(path, 'Content-Length: 16777217'#13#10 + EXPECT100 + CLOSE,
        '', HTTP_PAYLOADTOOLARGE);
      CheckRequestLimit(path, CHUNKED + CLOSE, '1000001'#13#10, HTTP_PAYLOADTOOLARGE);
      // #947: unknown encodings are opaque, including above the buffered cap.
      CheckRequestLimit(path, 'Content-Length: 8388609'#13#10 + CLOSE,
        big, HTTP_SUCCESS, digest, 'x-wapt-test');
      CheckRequestLimit(path, CHUNKED + CLOSE, chunks, HTTP_SUCCESS, digest,
        'x-wapt-test');
    end;
    // A smaller listener limit must also win, including for cumulative chunks.
    oldlimit := proxy.Server.MaximumAllowedContentLength;
    proxy.Server.MaximumAllowedContentLength := 3;
    try
      CheckRequestLimit('/limit-buffered/x', FIXED4 + EXPECT100 + CLOSE, '', HTTP_PAYLOADTOOLARGE);
      CheckRequestLimit('/limit-buffered/x', CHUNKED + CLOSE, '2'#13#10'ab'#13#10'2'#13#10,
        HTTP_PAYLOADTOOLARGE);
    finally
      proxy.Server.MaximumAllowedContentLength := oldlimit;
    end;
    // Check route-local state is cleared on a reused connection.
    CheckEqual(client.Post('/limit-buffered/x', 'abcd', BINARY_CONTENT_TYPE, 5000), HTTP_SUCCESS);
    CheckEqual(client.Content, 'abcd');
    accepted := proxy.Server.Async.Accepted;
    CheckEqual(client.Post('/api/after-limit', 'abcde', BINARY_CONTENT_TYPE, 5000), HTTP_SUCCESS);
    CheckEqual(client.Content, 'abcde');
    CheckEqual(proxy.Server.Async.Accepted, accepted, 'body limits preserve keep-alive');
  end;

  procedure CheckHeaderPolicies(const Prefix: RawUtf8);
  var
    c: THttpSocket;
    status, target, request, original: RawUtf8;
    i: integer;
  begin
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      for i := 1 to 2 do
      begin
        target := Prefix + '/a%62?q=' + UInt32ToUtf8(i);
        request := 'GET ' + target + ' HTTP/1.1'#13#10 +
          'Host: public.example:8443'#13#10'Referer: forged'#13#10;
        if i = 1 then
        begin
          Append(request, 'X-Policy-URI: forged'#13#10'x-policy-uri: forged-again'#13#10 +
            'X-Policy-Append: existing'#13#10'X-Policy-Default: keep'#13#10 +
            'X-Token:  first  '#13#10'X-Extra:   last  '#13#10 +
            'X-Empty:   '#13#10);
          original := 'forged';
        end
        else
          original := ''; // second request: missing variables, no keep-alive leak
        c.SndLow(request + #13#10);
        c.SockRecvLn(status);
        if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
          exit;
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-URI'), target);
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-INFO'),
          '127.0.0.1|127.0.0.1|public.example:8443|http|' +
          Prefix + '/a%62|GET|' + Prefix);
        CheckEqual(c.Http.HeaderGetValue('X-RESPONSE-URI'), target);
        CheckEqual(c.Http.HeaderGetValue('X-ORIGINAL-HEADER'), original);
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-COPY'), original);
        if i = 1 then
        begin
          CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-DEFAULT'), 'keep');
          CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-APPEND'), 'existing');
          CheckEqual(c.Http.HeaderGetValue('X-VARIABLE-BOUNDARY'), 'GETsuffix:$first');
          CheckEqual(c.Http.HeaderGetValue('X-CAPTURE-SLOTS'),
            'forged|forged|last|||first|http|' + target + '|' + Prefix + '/a%62');
        end
        else
        begin
          CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-DEFAULT'), 'default');
          CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-POLICY-APPEND'), 'appended');
          CheckEqual(c.Http.HeaderGetValue('X-VARIABLE-BOUNDARY'), 'GETsuffix:$');
          CheckEqual(c.Http.HeaderGetValue('X-CAPTURE-SLOTS'),
            '||||||http|' + target + '|' + Prefix + '/a%62');
        end;
        CheckEqual(c.Http.HeaderGetValue('X-LITERAL-BRACES'), '{literal}-${request_uri}');
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-APPENDED'), 'yes');
        CheckEqual(c.Http.HeaderGetValue('X-POLICY-DEFAULT'), 'origin');
        CheckEqual(c.Http.HeaderGetValue('X-POLICY-MISSING'), 'added');
        CheckEqual(c.Http.HeaderGetValue('X-POLICY-REPLACE'), 'new');
        Check(PosEx('X-Policy-Replace: old', c.Http.Headers) = 0);
        Check(PosEx('x-policy-replace: older', c.Http.Headers) = 0);
        Check(not c.Http.HeaderHasValue('X-POLICY-REMOVE:'));
        Check(not c.Http.HeaderHasValue('X-LEAKED-REFERER:'));
        Check(not c.Http.HeaderHasValue('SERVER:'));
        Check(PosEx('Set-Cookie: origin=1', c.Http.Headers) > 0);
        Check(PosEx('Set-Cookie: a=1', c.Http.Headers) >
              PosEx('Set-Cookie: origin=1', c.Http.Headers));
        Check(PosEx('Set-Cookie: b=2', c.Http.Headers) >
              PosEx('Set-Cookie: a=1', c.Http.Headers));
        Check(PosEx('X-Policy-Multi: old', c.Http.Headers) = 0);
        Check(PosEx('X-Policy-Multi: one', c.Http.Headers) > 0);
        Check(PosEx('X-Policy-Multi: two', c.Http.Headers) > 0);
        c.GetBody;
      end;
    finally
      c.Free;
    end;
  end;

  procedure CheckPipeline;
  const
    PATH: array[0..3] of RawUtf8 = ('/api/one', '/buffered/slow',
      '/buffered/three', '/api/four');
  var
    c: THttpSocket;
    requests, status: RawUtf8;
    i: integer;
  begin
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      for i := 0 to high(PATH) do
        requests := requests + 'GET ' + PATH[i] + ' HTTP/1.1'#13#10'Host: localhost'#13#10#13#10;
      c.SndLow(requests);
      for i := 0 to high(PATH) do
      begin
        c.SockRecvLn(status);
        if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
          exit;
        CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-REQUEST'),
          'GET /base/' + copy(PATH[i], PosEx('/', PATH[i], 2) + 1, MaxInt));
        c.GetBody;
        if i = 1 then
          CheckEqual(length(c.Http.Content), 4 shl 20, 'large streamed pipelined response')
        else
          CheckEqual(length(c.Http.Content), 0);
      end;
    finally
      c.Free;
    end;
  end;

  procedure CheckRejectedStream;
  var
    pipe: TAsyncPipeStream;
  begin
    pipe := TAsyncPipeStream.Create(nil, 0, 0);
    try
      pipe.Retain;
      Check(not proxy.Server.AsyncResponseStream(0, pipe, BINARY_CONTENT_TYPE,
        -1, HTTP_SUCCESS, '', [hosNonBlocking], pipe.ReaderDone));
      Check(pipe.Closed, 'rejected response aborts and releases its reader');
    finally
      pipe.Release;
    end;
  end;

  procedure CheckFragmentedPipeline(Chunked, Truncated: boolean);
  var
    c: THttpSocket;
    peer: TNetSocket;
    remote: TNetAddr;
    request, reply: RawByteString;
    status: RawUtf8;
  begin
    peer := nil;
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      c.SndLow('GET /api/first HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      c.GetBody;
      c.SndLow('GET /wire-buffered/hold HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
      if not Check(neRead in listener.Sock.WaitFor(5000, [neRead])) or
         not Check(listener.Sock.Accept(peer, remote, false) = nrOk) or
         not Check(peer.RecvWait(5000, request) = nrOk) then
        exit;
      // keep the pipelined suffix until the streamed response completes
      c.SndLow('GET /api/after HTTP/1.1'#13#10'Host: local');
      c.SndLow('host'#13#10#13#10'GET /api/last HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
      reply := 'HTTP/1.1 200 OK'#13#10;
      if Chunked then
        reply := reply + 'Transfer-Encoding: chunked'#13#10#13#10
      else
        reply := reply + 'Content-Length: 4'#13#10#13#10;
      if not Check(peer.SendAll(pointer(reply), length(reply)) = nrOk) then
        exit;
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      // the frontend must send headers before receiving the body
      CheckEqual(ord(hfTransferChunked in c.Http.HeaderFlags), ord(Chunked), 'chunked');
      if not Chunked then
        CheckEqual(c.Http.ContentLength, 4);
      if Truncated then
      begin
        if Chunked then
          reply := '2'#13#10'ho'#13#10
        else
          reply := 'ho';
        Check(peer.SendAll(pointer(reply), length(reply)) = nrOk);
        peer.ShutdownAndClose(true);
        peer := nil;
        try
          c.GetBody;
          Check(false, 'truncated response must not complete');
        except
          on E: ENetSock do
            Check(E.LastError <> nrTimeout, 'truncated response closed');
          on EHttpSocket do
            Check(true, 'truncated chunked response rejected');
        end;
        exit;
      end;
      if Chunked then
        reply := '2'#13#10'ho'#13#10'2'#13#10'ld'#13#10'0'#13#10#13#10
      else
        reply := 'hold';
      if not Check(peer.SendAll(pointer(reply), length(reply)) = nrOk) then
        exit;
      c.GetBody;
      CheckEqual(c.Http.Content, 'hold');
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-REQUEST'), 'GET /base/after');
      c.GetBody;
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-REQUEST'), 'GET /base/last');
      c.GetBody;
    finally
      if peer <> nil then
        peer.ShutdownAndClose(true);
      c.Free;
    end;
  end;

  procedure CheckStreamedRequest(Chunked, Aborted: boolean; EarlyStatus: integer;
    HeaderCallbacks: boolean = false; const Encoding: RawUtf8 = '');
  const
    REPLY: RawByteString = 'HTTP/1.1 200 OK'#13#10'Content-Length: 2'#13#10#13#10'ab';
    NEXT: RawByteString = 'GET /api/after HTTP/1.1'#13#10'Host: localhost'#13#10#13#10;
  var
    c: THttpSocket;
    peer: TNetSocket;
    remote: TNetAddr;
    req, part, first, last, earlyreply: RawByteString;
    status, framing, route: RawUtf8;
    n: PtrInt;
    deadline: Int64;
  begin
    peer := nil;
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      if Chunked then
      begin
        framing := 'Transfer-Encoding: chunked'#13#10;
        first := '00000001'#13#10'a'#13#10;
        last := '00000001'#13#10'b'#13#10'0'#13#10#13#10;
      end
      else
      begin
        framing := 'Content-Length: 2'#13#10;
        first := 'a';
        last := 'b';
      end;
      if HeaderCallbacks then
        route := '/wire-callbacks/upload'
      else
        route := '/wire-buffered/upload';
      if Encoding <> '' then
        Append(framing, 'Content-Encoding: ' + Encoding + #13#10);
      c.SndLow('POST ' + route + ' HTTP/1.1'#13#10'Host: localhost'#13#10 +
        'X-Stream-Allow: yes'#13#10'Content-Type: application/octet-stream'#13#10 +
        framing + 'Expect: 100-continue'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 100 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      if Chunked then
        c.SndLow('1'#13#10'a'#13#10)
      else
        c.SndLow('a');
      // the origin must receive payload before the frontend finishes its body
      if not Check(neRead in listener.Sock.WaitFor(5000, [neRead]), 'early dial') or
         not Check(listener.Sock.Accept(peer, remote, false) = nrOk) then
        exit;
      deadline := GetTickCount64 + 5000;
      repeat
        if not Check(peer.RecvWait(5000, part) = nrOk, 'streamed request bytes') then
          exit;
        Append(req, part);
        n := PosEx(#13#10#13#10, req);
        if (n <> 0) and
           (length(req) >= n + 3 + length(first)) then
          break;
        if not Check((length(req) < 65536) and
                     (GetTickCount64 < deadline), 'streamed request headers') then
          exit;
      until false;
      Check(PosEx('POST /upload HTTP/1.1', req) = 1, 'upstream target');
      if Encoding <> '' then
        Check(PosEx(#13#10'Content-Encoding: ' + Encoding + #13#10, req) > 0,
          'upstream content encoding');
      if HeaderCallbacks then
        Check(PosEx(#13#10'X-Stream-Callback: yes'#13#10, req) > 0,
          'header callback before upload completion');
      CheckEqual(copy(req, n + 4, MaxInt), first, 'first payload before completion');
      if Aborted then
      begin
        FreeAndNil(c);
        Check(peer.RecvWait(5000, part) = nrClosed, 'aborted upload closes origin');
        exit;
      end;
      if EarlyStatus <> 0 then
      begin
        earlyreply := 'HTTP/1.1 103 Early Hints'#13#10'Link: </x>; rel=preload'#13#10#13#10;
        if not Check(peer.SendAll(pointer(earlyreply), length(earlyreply)) = nrOk) then
          exit;
        if EarlyStatus <> 103 then
        begin
          if EarlyStatus = HTTP_NOCONTENT then
            earlyreply := 'HTTP/1.1 204 No Content'#13#10#13#10
          else
          begin
            if EarlyStatus = HTTP_SUCCESS then
              earlyreply := 'HTTP/1.1 200 OK'#13#10
            else
              earlyreply := 'HTTP/1.1 413 Payload Too Large'#13#10;
            if Chunked then
              Append(earlyreply, 'Transfer-Encoding: chunked'#13#10#13#10)
            else
              Append(earlyreply, 'Content-Length: 2'#13#10#13#10);
          end;
          if not Check(peer.SendAll(pointer(earlyreply), length(earlyreply)) = nrOk) then
            exit;
          c.SockRecvLn(status);
          if not Check(PosEx(' ' + UInt32ToUtf8(EarlyStatus) + ' ', status) > 0,
                       'final status before upload completion') or
             not Check(c.GetHeader(true)) then
            exit;
          Check(hfConnectionClose in c.Http.HeaderFlags, 'unfinished request closes');
          if EarlyStatus <> HTTP_NOCONTENT then
          begin
            if Chunked then
              earlyreply := '2'#13#10'ab'#13#10'0'#13#10#13#10
            else
              earlyreply := 'ab';
            if not Check(peer.SendAll(pointer(earlyreply), length(earlyreply)) = nrOk) then
              exit;
            c.GetBody;
            CheckEqual(c.Http.Content, 'ab', 'early streamed response');
          end;
          Check(peer.RecvWait(5000, part) = nrClosed, 'early response closes origin');
          exit;
        end;
      end;
      if Chunked then
        c.SndLow('1'#13#10'b'#13#10'0'#13#10'X-Upload-Trailer: ignored'#13#10#13#10 + NEXT)
      else
        c.SndLow('b' + NEXT);
      SetLength(part, length(last));
      if not Check(peer.RecvAll(5000, pointer(part), length(part)) = nrOk) then
        exit;
      CheckEqual(part, last, 'exact remaining payload and framing');
      if not Check(peer.SendAll(pointer(REPLY), length(REPLY)) = nrOk) then
        exit;
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      c.GetBody;
      CheckEqual(c.Http.Content, 'ab');
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-REQUEST'), 'GET /base/after');
      c.GetBody;
    finally
      if peer <> nil then
        peer.ShutdownAndClose(true);
      c.Free;
    end;
  end;

  procedure CheckFailedUpload;
  var
    c: THttpSocket;
    status: RawUtf8;
  begin
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      c.SndLow('POST /down-buffered/failure HTTP/1.1'#13#10'Host: localhost'#13#10 +
        'Content-Length: 100000'#13#10#13#10);
      c.SockRecvLn(status);
      Check(PosEx(' 502 ', status) > 0, 'upstream refusal before upload completion');
    finally
      c.Free;
    end;
  end;

  function ReadAffinityRequest(peer: TNetSocket;
    const Target, Body: RawByteString): boolean;
  var
    part, req: RawByteString;
    deadline: Int64;
    n: PtrInt;
  begin
    result := false;
    req := '';
    deadline := GetTickCount64 + 5000;
    repeat
      if not Check(peer.RecvWait(5000, part) = nrOk, 'affinity origin read') then
        exit;
      Append(req, part);
      n := PosEx(#13#10#13#10, req);
      if (n > 0) and
         (length(req) >= n + 3 + length(Body)) then
        break;
      if not Check((length(req) < 65536) and
                   (GetTickCount64 < deadline), 'affinity request framing') then
        exit;
    until false;
    result := Check(PosEx(Target + ' HTTP/1.1', req) = 1, 'affinity target');
    CheckEqual(copy(req, n + 4, MaxInt), Body, 'affinity request payload');
  end;

  procedure CheckAffinity(Mode: integer; Chunked: boolean = false);
  const
    FIRST: RawByteString = 'GET /wire-affinity/one HTTP/1.1'#13#10 +
      'Host: localhost'#13#10#13#10;
    REPLY: RawByteString = 'HTTP/1.1 200 OK'#13#10 +
      'Content-Length: 2'#13#10#13#10'ab';
    LAST: RawByteString = 'HTTP/1.1 200 OK'#13#10'Connection: close'#13#10 +
      'Transfer-Encoding: chunked'#13#10#13#10'2'#13#10'xy'#13#10'0'#13#10#13#10;
  var
    c: THttpSocket;
    peer: TNetSocket;
    remote: TNetAddr;
    part, firstbody, lastbody: RawByteString;
    status, framing: RawUtf8;
  begin
    peer := nil;
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      c.SndLow(FIRST);
      if not Check(neRead in listener.Sock.WaitFor(5000, [neRead])) or
         not Check(listener.Sock.Accept(peer, remote, false) = nrOk) then
        exit;
      if not ReadAffinityRequest(peer, 'GET /one', '') or
         not Check(peer.SendAll(pointer(REPLY), length(REPLY)) = nrOk) then
        exit;
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or
         not Check(c.GetHeader(true)) then
        exit;
      Check(not (hfConnectionClose in c.Http.HeaderFlags), 'affinity keep alive');
      c.GetBody;
      CheckEqual(c.Http.Content, 'ab');
      case Mode of
        0:
          begin
            if Chunked then
            begin
              framing := 'Transfer-Encoding: chunked'#13#10;
              firstbody := '00000001'#13#10'a'#13#10;
              lastbody := '00000001'#13#10'b'#13#10'0'#13#10#13#10;
            end
            else
            begin
              framing := 'Content-Length: 2'#13#10;
              firstbody := 'a';
              lastbody := 'b';
            end;
            c.SndLow('POST /wire-affinity/two HTTP/1.1'#13#10'Host: localhost'#13#10 +
              'Content-Type: application/octet-stream'#13#10 +
              framing + 'Expect: 100-continue'#13#10#13#10);
            c.SockRecvLn(status);
            if not Check(PosEx(' 100 ', status) > 0) or
               not Check(c.GetHeader(true)) then
              exit;
            if Chunked then
              c.SndLow('1'#13#10'a'#13#10)
            else
              c.SndLow('a');
            // even after reuse, the first chunk reaches the same origin before EOF
            if not ReadAffinityRequest(peer, 'POST /two', firstbody) then
              exit;
            if Chunked then
              c.SndLow('1'#13#10'b'#13#10'0'#13#10#13#10)
            else
              c.SndLow('b');
            SetLength(part, length(lastbody));
            if not Check(peer.RecvAll(5000, pointer(part), length(part)) = nrOk) then
              exit;
            CheckEqual(part, lastbody);
            if not Check(peer.SendAll(pointer(LAST), length(LAST)) = nrOk) then
              exit;
            c.SockRecvLn(status);
            if not Check(PosEx(' 200 ', status) > 0) or
               not Check(c.GetHeader(true)) then
              exit;
            Check(hfConnectionClose in c.Http.HeaderFlags, 'origin close propagated');
            c.GetBody;
            CheckEqual(c.Http.Content, 'xy');
            Check(peer.RecvWait(5000, part) = nrClosed, 'origin closed');
          end;
        1:
          begin
            FreeAndNil(c);
            Check(peer.RecvWait(5000, part) = nrClosed, 'frontend close retires origin');
          end;
        2:
          begin
            peer.ShutdownAndClose(true);
            peer := nil;
            try
              c.SndLow(FIRST);
              c.SockRecvLn(status);
              Check(PosEx(' 502 ', status) > 0, 'closed origin not replaced');
            except
              on E: ENetSock do
                Check(E.LastError = nrClosed, 'idle teardown won the race');
            end;
          end;
        3:
          begin
            c.SndLow('GET /wire-buffered/other HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
            c.SockRecvLn(status);
            Check(PosEx(' 421 ', status) > 0, 'affinity not bypassed');
          end;
        4:
          begin
            c.SndLow('GET /wire-affinity/other HTTP/1.1'#13#10'Host: other'#13#10#13#10);
            c.SockRecvLn(status);
            Check(PosEx(' 421 ', status) > 0, 'affinity authority mismatch');
          end;
      end;
      Check(not (neRead in listener.Sock.WaitFor(0, [neRead])), 'no second origin dial');
    finally
      if peer <> nil then
        peer.ShutdownAndClose(true);
      c.Free;
    end;
  end;

  procedure CheckAffinityIdle;
  const
    REPLY: RawByteString = 'HTTP/1.1 200 OK'#13#10 +
      'Content-Length: 2'#13#10#13#10'ab';
  var
    front: array[0..2] of THttpSocket;
    peer: array[0..2] of TNetSocket;
    remote: TNetAddr;
    part: RawByteString;
    status: RawUtf8;
    i: integer;
    savedKeepAlive: cardinal;
  begin
    FillChar(front, SizeOf(front), 0);
    FillChar(peer, SizeOf(peer), 0);
    savedKeepAlive := proxy.Server.ServerKeepAliveTimeOut;
    try
      // Establish all three scenarios before waiting for the idle events:
      // one idle affinity origin closes, two origins stall before any response.
      for i := 0 to high(front) do
      begin
        if i = 1 then
          // the first frontend was established with the normal keep-alive
          proxy.Server.ServerKeepAliveTimeOut := 1000;
        front[i] := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port,
          nlTcp, 5000);
        if not Check(front[i] <> nil) then
          exit;
        front[i].CreateSockIn;
        if i = 2 then
          front[i].SndLow('GET /wire-buffered/one HTTP/1.1'#13#10 +
            'Host: localhost'#13#10#13#10)
        else
          front[i].SndLow('GET /wire-affinity/one HTTP/1.1'#13#10 +
            'Host: localhost'#13#10#13#10);
        if not Check(neRead in listener.Sock.WaitFor(5000, [neRead])) or
           not Check(listener.Sock.Accept(peer[i], remote, false) = nrOk) or
           not ReadAffinityRequest(peer[i], 'GET /one', '') then
          exit;
        if i = 0 then
        begin
          if not Check(peer[i].SendAll(pointer(REPLY), length(REPLY)) = nrOk) then
            exit;
          front[i].SockRecvLn(status);
          if not Check(PosEx(' 200 ', status) > 0) or
             not Check(front[i].GetHeader(true)) then
            exit;
          Check(not (hfConnectionClose in front[i].Http.HeaderFlags), 'affinity keep alive');
          front[i].GetBody;
          CheckEqual(front[i].Http.Content, 'ab');
          peer[i].ShutdownAndClose(true);
          peer[i] := nil;
        end;
      end;
      Check(front[0].Sock.RecvWait(5000, part) = nrClosed, 'idle origin closes frontend');
      for i := 1 to high(front) do
      begin
        front[i].SockRecvLn(status);
        Check(PosEx(' 504 ', status) > 0, 'idle upstream before response');
        Check(peer[i].RecvWait(5000, part) = nrClosed, 'timed out upstream closed');
      end;
      Check(not (neRead in listener.Sock.WaitFor(0, [neRead])), 'no second origin dial');
    finally
      proxy.Server.ServerKeepAliveTimeOut := savedKeepAlive;
      for i := 0 to high(front) do
      begin
        if peer[i] <> nil then
          peer[i].ShutdownAndClose(true);
        front[i].Free;
      end;
    end;
  end;

  procedure CheckRejectedRange;
  var
    c: THttpSocket;
    request, status: RawUtf8;
    i: integer;
  begin
    for i := 0 to 2 do
    begin
      c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
      if not Check(c <> nil) then
        exit;
      try
        c.CreateSockIn;
        if i = 0 then
          request := 'GET /wire-restricted/range HTTP/1.1'#13#10'Host: localhost'#13#10
        else
          request := 'POST /wire-restricted/range HTTP/1.1'#13#10'Host: localhost'#13#10 +
            'Expect: 100-continue'#13#10;
        if i = 1 then
          Append(request, 'Content-Length: 4'#13#10)
        else if i = 2 then
          Append(request, 'Transfer-Encoding: chunked'#13#10);
        c.SndLow(request + 'Range: bytes=1-3'#13#10#13#10);
        c.SockRecvLn(status);
        Check(PosEx(' 501 ', status) > 0, 'Range rejected before body or 100 Continue');
        if Check(c.GetHeader(true)) then
          CheckRemoteIPHeader(c.Http.Headers, '');
        Check(not (neRead in listener.Sock.WaitFor(50, [neRead])), 'no upstream dial');
      finally
        c.Free;
      end;
    end;
  end;

  procedure CheckWebSocket(Mode: integer; aTls: PNetTlsContext = nil;
    Affinity: boolean = false; HeaderCallbacks: boolean = false);
  const
    UPGRADE: RawByteString = ' HTTP/1.1'#13#10 +
      'Host: localhost'#13#10'Connection: Upgrade'#13#10'Upgrade: websocket'#13#10 +
      'Sec-WebSocket-Version: 13'#13#10 +
      'Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ=='#13#10;
    SWITCH: RawByteString = 'HTTP/1.1 101 Switching Protocols'#13#10 +
      'Connection: Upgrade'#13#10'Upgrade: websocket'#13#10;
    ACCEPT: RawByteString = 'Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo='#13#10;
  var
    c: THttpSocket;
    peer: TNetSocket;
    remote: TNetAddr;
    request, req, part, reply: RawByteString;
    CLIENTFRAME, SERVERFRAME: RawByteString;
    status: RawUtf8;
    n: PtrInt;
    deadline: Int64;

    function AcceptOrigin: boolean;
    begin
      result := Check(neRead in listener.Sock.WaitFor(5000, [neRead])) and
                Check(listener.Sock.Accept(peer, remote, false) = nrOk);
    end;

    function ReadOriginHeaders: boolean;
    begin
      result := false;
      req := '';
      deadline := GetTickCount64 + 5000;
      repeat
        if not Check(peer.RecvWait(5000, part) = nrOk) then
          exit;
        Append(req, part);
        n := PosEx(#13#10#13#10, req);
        if n <> 0 then
          break;
        if not Check((length(req) < 65536) and
                     (GetTickCount64 < deadline)) then
          exit;
      until false;
      result := true;
    end;

  begin
    CLIENTFRAME := mormot.core.text.HexToBin('81810102030460');
    SERVERFRAME := mormot.core.text.HexToBin('810162');
    peer := nil;
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port,
      nlTcp, 5000, aTls <> nil, aTls);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      if Mode = 6 then
        request := 'GET /wire-restricted/ws' + UPGRADE
      else if Affinity then
        request := 'GET /wire-affinity/ws' + UPGRADE
      else if HeaderCallbacks then
      begin
        request := 'GET /wire-callbacks/ws' + UPGRADE;
        if Mode <> 5 then
          Append(request, 'X-Stream-Allow: yes'#13#10);
      end
      else
        request := 'GET /wire-buffered/ws' + UPGRADE;
      if Mode in [5, 6] then
      begin
        c.SndLow(request + #13#10);
        c.SockRecvLn(status);
        if Mode = 5 then
          Check(PosEx(' 403 ', status) > 0, 'upgrade denied by route callback')
        else
        begin
          Check(PosEx(' 400 ', status) > 0, 'upgrade denied by DisableWebSocket');
          if Check(c.GetHeader(true)) then
            CheckRemoteIPHeader(c.Http.Headers, '');
        end;
        Check(not (neRead in listener.Sock.WaitFor(0, [neRead])), 'no upstream dial');
        exit;
      end;
      if Mode = 4 then
      begin
        c.SndLow(Join([request, 'Content-Length: 1'#13#10#13#10]));
        c.SockRecvLn(status);
        Check(PosEx(' 400 ', status) > 0, 'upgrade with body rejected');
        Check(not (neRead in listener.Sock.WaitFor(50, [neRead])), 'no upstream dial');
        exit;
      end;
      if Affinity then
      begin
        // first bind an ordinary HTTP request to the upstream socket
        c.SndLow('GET /wire-affinity/poll HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
        if not AcceptOrigin or
           not ReadOriginHeaders then
          exit;
        Check(PosEx('GET /poll HTTP/1.1', req) = 1, 'affinity polling target');
        reply := 'HTTP/1.1 200 OK'#13#10'Content-Length: 2'#13#10#13#10'ok';
        if not Check(peer.SendAll(pointer(reply), length(reply)) = nrOk) then
          exit;
        c.SockRecvLn(status);
        if not Check(PosEx(' 200 ', status) > 0) or
           not Check(c.GetHeader(true)) then
          exit;
        Check(not (hfConnectionClose in c.Http.HeaderFlags), 'poll keeps affinity');
        c.GetBody;
        CheckEqual(c.Http.Content, 'ok');
      end;
      // deliberately retain a frame in the same receive buffer as the request
      c.SndLow(Join([request, #13#10, CLIENTFRAME]));
      if not Affinity and
         not AcceptOrigin then
        exit;
      if not ReadOriginHeaders then
        exit;
      if Affinity then
        Check(not (neRead in listener.Sock.WaitFor(0, [neRead])), 'upgrade reuses origin');
      Check(PosEx('GET /ws HTTP/1.1', req) = 1, 'rewritten target');
      Check(PosEx('Connection: Upgrade'#13#10, req) > 0, 'upstream connection');
      Check(PosEx('Upgrade: websocket'#13#10, req) > 0, 'upstream protocol');
      if HeaderCallbacks then
        Check(PosEx(#13#10'X-Stream-Callback: yes'#13#10, req) > 0,
          'upstream upgrade header callback');
      CheckEqual(length(req), n + 3, 'no frame sent before upstream 101');
      case Mode of
        0:
          reply := Join([SWITCH + ACCEPT +
            'X-Remote-IP: 192.0.2.1'#13#10'x-remote-ip: 192.0.2.2'#13#10 +
            'X_Remote_IP: 192.0.2.3'#13#10'X-Remote_IP: 192.0.2.4'#13#10 +
            'X-Remote-IP-Note: kept'#13#10'X_Remote-IP: 192.0.2.5'#13#10#13#10,
            SERVERFRAME]);
        1:
          reply := 'HTTP/1.1 403 Forbidden'#13#10'Content-Length: 0'#13#10#13#10;
        2:
          reply := SWITCH + 'Sec-WebSocket-Accept: invalid'#13#10#13#10;
      else
        reply := SWITCH + ACCEPT + 'Upgrade: websocket'#13#10#13#10;
      end;
      if not Check(peer.SendAll(pointer(reply), length(reply)) = nrOk) then
        exit;
      c.SockRecvLn(status);
      if Mode <> 0 then
      begin
        if Mode = 1 then
          Check(PosEx(' 403 ', status) > 0, 'origin refused upgrade')
        else
          Check(PosEx(' 502 ', status) > 0, 'invalid 101 rejected');
        if Check(c.GetHeader(true)) then
          Check(hfConnectionClose in c.Http.HeaderFlags, 'failed handshake closes');
        exit;
      end;
      if not Check(PosEx(' 101 ', status) > 0) or
         not Check(c.GetHeader(true)) then
        exit;
      Check(hfConnectionUpgrade in c.Http.HeaderFlags);
      CheckEqual(c.Http.HeaderGetValue('SEC-WEBSOCKET-ACCEPT'),
        's3pPLMBiTxaQ9kYGzzhZRbK+xOo=');
      CheckRemoteIPHeader(c.Http.Headers, '127.0.0.1');
      CheckEqual(c.Http.HeaderGetValue('X-REMOTE-IP-NOTE'), 'kept');
      CheckEqual(c.SockInRead(length(SERVERFRAME)), SERVERFRAME, 'upstream buffered frame');
      SetLength(part, length(CLIENTFRAME));
      if not Check(peer.RecvAll(5000, pointer(part), length(part)) = nrOk) then
        exit;
      CheckEqual(part, CLIENTFRAME, 'frontend buffered frame');
      c.SndLow(CLIENTFRAME);
      Check(peer.RecvAll(5000, pointer(part), length(part)) = nrOk);
      CheckEqual(part, CLIENTFRAME, 'relay forward');
      Check(peer.SendAll(pointer(SERVERFRAME), length(SERVERFRAME)) = nrOk);
      CheckEqual(c.SockInRead(length(SERVERFRAME)), SERVERFRAME, 'relay reverse');
      FreeAndNil(c);
      Check(peer.RecvWait(5000, part) = nrClosed, 'relay closes peer');
    finally
      if peer <> nil then
        peer.ShutdownAndClose(true);
      c.Free;
    end;
  end;

  {$ifdef USE_OPENSSL}
  procedure CheckTlsUploadBatch(Chunked: boolean);
  var
    c: THttpSocket;
    body, framing: RawByteString;
    status: RawUtf8;
  begin
    c := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port,
      nlTcp, 5000, true, @tls);
    try
      if not Check(c <> nil) then
        exit;
      c.CreateSockIn;
      body := RandomWinAnsi(64 shl 10) + #0;
      if Chunked then
        framing := 'Transfer-Encoding: chunked'#13#10
      else
        framing := 'Content-Length: ' + UInt32ToUtf8(length(body)) + #13#10;
      c.SndLow('POST /api/tls HTTP/1.1'#13#10'Host: localhost'#13#10 +
        'Content-Type: application/octet-stream'#13#10 + framing +
        'Expect: 100-continue'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 100 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit; // ensure the one-shot upload reader has been installed
      if Chunked then
        c.SndLow('10001'#13#10); // one 64 KiB + 1 byte HTTP chunk
      // mix short and full TLS records, including a non-aligned final byte
      c.SndLow(copy(body, 1, 4096));
      c.SndLow(copy(body, 4097, 16384));
      c.SndLow(copy(body, 20481, MaxInt));
      if Chunked then
        c.SndLow(#13#10'0'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      c.GetBody;
      CheckEqual(c.Http.Content, body, 'TLS upload batch: exact binary payload');
      c.SndLow('GET /api/after HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
      c.SockRecvLn(status);
      if not Check(PosEx(' 200 ', status) > 0) or not Check(c.GetHeader(true)) then
        exit;
      CheckEqual(c.Http.HeaderGetValue('X-ORIGIN-REQUEST'), 'GET /base/after',
        'TLS upload batch: keep-alive');
      c.GetBody;
    finally
      c.Free;
    end;
  end;
  {$endif USE_OPENSSL}

begin
  env := TAsyncHttpProxyTest.Create;
  client := nil;
  settings := nil;
  proxy := nil;
  refused := nil;
  listener := nil;
  try
    if not Check(addr.SetFrom('127.0.0.1', '0', nlTcp) = nrOk) then
      exit;
    refused := addr.NewSocket(nlTcp);
    if not Check(refused <> nil) or not Check(addr.SocketBind(refused) = nrOk) or
       not Check(refused.GetName(addr) = nrOk) then
      exit;
    env.RefusedPort := UInt32ToUtf8(addr.Port);
    env.First := Start('proxy-first');
    env.Second := Start('proxy-second', [hsoHeadersUnfiltered]);
    env.Front := Start('proxy-front', [hsoHeadersUnfiltered]);
    {$ifdef OSDARWIN}
    // a bound socket with no listen() would timeout on macOS: release the port
    // once all servers did bind their own
    refused.Close;
    refused := nil;
    {$endif OSDARWIN}
    client := THttpClientSocket.Open('127.0.0.1', env.Front.Async.Server.Port);
    if not Check(client <> nil) then
      exit;
    CheckEqual(client.Get('/first', 5000, 'X-Route: test'#13#10 +
      'X-Local: hidden'#13#10'Connection: X-Local'), HTTP_SUCCESS);
    CheckEqual(client.Content, 'first');
    CheckEqual(client.HeaderGetValue('X-ORIGIN'), 'test', 'end-to-end headers');
    payload := RandomWinAnsi(128 shl 10) + #0;
    CheckEqual(client.Post('/second', payload, BINARY_CONTENT_TYPE, 5000), HTTP_SUCCESS);
    CheckEqual(client.Content, payload, 'binary POST through second route');
    CheckEqual(client.Get('/limit', 5000), HTTP_BADGATEWAY, 'oversized response');
    CheckEqual(client.Get('/refused', 5000), HTTP_BADGATEWAY);
    CheckEqual(env.Front.Async.Accepted, 1, 'same frontend connection for all routes');
    // exercise the AddAsyncProxy public route through THttpProxyServer
    client.Free;
    client := nil;
    TTestNegotiateAuthSettings.Register('negotiate-test', 'Negotiate');
    TestNegotiateAuthCalls := 0;
    settings := THttpProxyServerSettings.Create;
    settings.Server.Port := '0';
    settings.Server.ThreadCount := 2;
    CheckEqual(settings.Server.ReadBatchKB, 0);
    CheckEqual(settings.Server.StreamBufferKB, 0);
    settings.Server.ResolveBufferSizes(true, readbytes, streambytes);
    CheckEqual(readbytes, 32 shl 10, 'readbytes');
    CheckEqual(streambytes, 32 shl 10, 'streambytes');
    settings.Server.ResolveBufferSizes(false, readbytes, streambytes);
    {$ifdef CPU32}
    CheckEqual(streambytes, 32 shl 10, 'streambytes32');
    {$else}
    if SystemMemorySize > 1 shl 30 then
      CheckEqual(streambytes, 64 shl 10, 'streambytes64')
    else
      CheckEqual(streambytes, 32 shl 10, 'streambytes64');
    {$endif CPU32}
    CheckEqual(readbytes, streambytes, 'stream=read');
    // exercise existing fixed/chunked streaming cases with explicit sizes
    settings.Server.ReadBatchKB := 64;
    settings.Server.StreamBufferKB := 32;
    uri := 'http://127.0.0.1:' + env.Second.Async.Server.Port + '/base';
    with settings.AddAsyncProxy(uri, 'buffered') do
    begin
      OnUpstreamRequestHeaders := env.EditHeaders;
      OnDownstreamResponseHeaders := env.EditHeaders;
    end;
    with settings.AddAsyncProxy(uri, 'api') do
    begin
      SetOptions([hpoRewriteHost]); // explicit nginx-like origin authority
      OnDownstreamResponseHeaders := env.EditHeaders;
    end;
    with settings.AddAsyncProxy(uri, 'remote-ip') do
    begin
      SetOptions([hpoSendRemoteIPResponseHeader]);
      OnDownstreamResponseHeaders := env.EditHeaders;
    end;
    with settings.AddAsyncProxy(uri, 'remote-ip-buffered') do
    begin
      SetOptions([hpoSendRemoteIPResponseHeader]);
      OnUpstreamRequest := env.ForwardStream; // force buffering for this test
    end;
    settings.AddEvent(env.LocalEcho, 'local-echo').Methods := [urmPost];
    with settings.AddEvent(env.LocalEcho, 'local-remote-ip') do
    begin
      Methods := [urmPost];
      SetOptions([hpoSendRemoteIPResponseHeader]);
    end;
    with settings.AddAsyncProxy(uri, 'limit-buffered') do
      MaxRequestBytes := 4;
    with settings.AddAsyncProxy(uri, 'limit-large') do
    begin
      MaxRequestBytes := 16 shl 20;
      OnUpstreamRequest := env.ForwardStream; // keep the buffered path
    end;
    with settings.AddAsyncProxy(uri, 'limit-streamed') do
    begin
      MaxRequestBytes := 16 shl 20;
      OnUpstreamRequest := env.ForwardStream;
      RequestCallbacksHeadersOnly := true;
      SetOptions([hpoConnectionAffinity]);
    end;
    with settings.AddAsyncProxy(uri, 'limit-streamed-independent') do
    begin
      MaxRequestBytes := 16 shl 20;
      OnUpstreamRequest := env.ForwardStream;
      RequestCallbacksHeadersOnly := true;
      UnsetOptions([hpoConnectionAffinity]);
    end;
    with settings.AddAsyncProxy(uri) do
    begin
      Path := '/policy-buffered/*';
      StripPrefix := '/policy-buffered';
      RequestHeaders := _Json('{"X-Policy-URI":"$request_uri","Referer":null,' +
        '"X-Policy-Info":"$remote_addr|$realip_remote_addr|$http_host|$scheme|' +
        '$request_path|$request_method|$strip_prefix",' +
        '"X-Policy-Copy":"$http_x_policy_uri",' +
        '"+X-Policy-Append":"appended","?X-Policy-Default":"default"}');
      ResponseHeaders := _Json('{"X-Policy-Replace":"new","X-Policy-Remove":null,' +
        '"+Set-Cookie":["a=1","b=2"],"X-Policy-Multi":["one","two"],' +
        '"?X-Policy-Default":"proxy","?X-Policy-Missing":"added",' +
        '"X-Response-URI":"$request_uri","X-Original-Header":"$http_x_policy_uri",' +
        '"X-Variable-Boundary":"${request_method}suffix:$$${http_x_token}",' +
        '"X-Literal-Braces":"{literal}-$${request_uri}",' +
        '"X-Capture-Slots":"$http_X_POLICY_URI|$http_x_policy_uri|' +
        '$http_x_extra|$http_x_absent|$http_x_empty|$http_x_token|' +
        '$scheme|$request_uri|$request_path",' +
        '"Server":null}');
      OnUpstreamRequest := env.ReplaceInputHeaders;
      OnDownstreamResponseHeaders := env.EditHeaders;
    end;
    with settings.AddAsyncProxy(uri) do
    begin
      Path := '/auth-buffered/*';
      StripPrefix := '/auth-buffered';
      SetOptions([hpoSendRemoteIPResponseHeader]);
      Authentication := _Json('{"mode":"basic","realm":"buffered",' +
        '"users":{"reader":"secret"}}');
      SetOptions([hpoAllowInsecureBasic]);
      RequestHeaders := _Json('{"X-Policy-URI":"$remote_user|$auth_scheme|' +
        '$http_authorization|$http_x_remote_user"}');
      ResponseHeaders := _Json('{"X-Auth-Test":"$remote_user|$auth_scheme"}');
    end;
    with settings.AddAsyncProxy(uri) do
    begin
      Path := '/negotiate-buffered/*';
      StripPrefix := '/negotiate-buffered';
      SetOptions([hpoSendRemoteIPResponseHeader]);
      Authentication := _Json('{"mode":"negotiate-test"}');
      RequestHeaders := _Json('{"X-Policy-URI":"$remote_user|$auth_scheme|' +
        '$http_authorization|$http_x_remote_user"}');
      ResponseHeaders := _Json('{"X-Auth-Test":"$remote_user|$auth_scheme"}');
      OnDownstreamResponseHeaders := env.EditHeaders;
    end;
    with settings.AddAsyncProxy(uri) do
    begin
      Path := '/negotiate-alternative/*';
      StripPrefix := '/negotiate-alternative';
      Authentication := _Json('[{"mode":"negotiate-test"},' +
        '{"mode":"basic","realm":"alternative","users":{"reader":"secret"}}]');
      SetOptions([hpoAllowInsecureBasic]);
      RequestHeaders := _Json('{"X-Policy-URI":"$remote_user|$auth_scheme|' +
        '$http_authorization|$http_x_remote_user"}');
      ResponseHeaders := _Json('{"X-Auth-Test":"$remote_user|$auth_scheme"}');
      OnDownstreamResponseHeaders := env.EditHeaders;
    end;
    with settings.AddAsyncProxy(uri) do
    begin
      Path := '(?i)/mounted/*';
      StripPrefix := '/mounted';
    end;
    with settings.AddAsyncProxy(uri) do
    begin
      Path := '/preserved/*';
    end;
    listener := TCrtSocket.Bind('127.0.0.1:0');
    if not Check(listener <> nil, 'buffered origin listener') then
      exit;
    settings.AddAsyncProxy('http://127.0.0.1:' + listener.Port,
      'wire-buffered').SetOptions([hpoSendRemoteIPResponseHeader]);
    with settings.AddAsyncProxy('http://127.0.0.1:' + listener.Port, 'wire-affinity') do
    begin
      SetOptions([hpoConnectionAffinity, hpoSendRemoteIPResponseHeader]);
    end;
    with settings.AddAsyncProxy('http://127.0.0.1:' + listener.Port, 'wire-restricted') do
    begin
      SetOptions([hpoDisableWebSocket, hpoRejectRange, hpoSendRemoteIPResponseHeader]);
    end;
    with settings.AddAsyncProxy('http://127.0.0.1:' + listener.Port, 'wire-callbacks') do
    begin
      SetOptions([hpoSendRemoteIPResponseHeader]);
      RequestCallbacksHeadersOnly := true;
      OnAuthorize := env.AuthorizeStream;
      OnUpstreamRequest := env.ForwardStream;
    end;
    with settings.AddAsyncProxy('http://127.0.0.1:' + env.RefusedPort, 'down-buffered') do
    begin
      ResponseHeaders := _Json('{"X-Policy-Error":"$request_uri","Server":null}');
      SetOptions([hpoSendRemoteIPResponseHeader]);
    end;
    proxy := THttpProxyServer.Create(settings);
    proxy.Start;
    CheckEqual(proxy.Server.Async.Sockets.ReadMaxBytes, 64 shl 10);
    CheckEqual(proxy.Server.Async.Sockets.WriteMaxBytes, 32 shl 10);
    client := THttpClientSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port);
    if not Check(client <> nil, 'routed proxy client') then
      exit;
    CheckEqual(client.Get('/auth-buffered/get', 5000), HTTP_UNAUTHORIZED);
    CheckRemoteIPHeader(client.Headers, '');
    CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), 'Basic realm="buffered"');
    CheckEqual(client.Get('/auth-buffered/get', 5000,
      'Authorization: Basic cmVhZGVyOnNlY3JldA=='#13#10'X-Remote-User: forged'),
      HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-ORIGIN-POLICY-URI'), 'reader|Basic||');
    CheckEqual(client.HeaderGetValue('X-AUTH-TEST'), 'reader|Basic');
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckEqual(client.Get('/negotiate-buffered/get', 5000), HTTP_UNAUTHORIZED);
    CheckRemoteIPHeader(client.Headers, '');
    CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), 'Negotiate');
    CheckEqual(client.Get('/negotiate-buffered/get', 5000,
      'Authorization: Negotiate ZmFrZQ=='#13#10'X-Remote-User: forged'), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), 'Negotiate ZmluYWw=');
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-POLICY-URI'),
      'machine$@EXAMPLE.COM|Negotiate||');
    CheckEqual(client.HeaderGetValue('X-AUTH-TEST'), 'machine$@EXAMPLE.COM|Negotiate');
    CheckEqual(client.HeaderGetValue('X-EDITED'), 'yes');
    CheckEqual(TestNegotiateAuthCalls, 1, 'one buffered authentication');
    CheckEqual(client.Get('/negotiate-alternative/get', 5000), HTTP_UNAUTHORIZED);
    Check(PosEx('WWW-Authenticate: Negotiate'#13#10, client.Headers) > 0);
    Check(PosEx('WWW-Authenticate: Basic realm="alternative"', client.Headers) >
      PosEx('WWW-Authenticate: Negotiate'#13#10, client.Headers));
    CheckEqual(client.Get('/negotiate-alternative/get', 5000,
      'Authorization: Negotiate ZmFrZQ=='), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), 'Negotiate ZmluYWw=');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-POLICY-URI'),
      'machine$@EXAMPLE.COM|Negotiate||');
    CheckEqual(client.HeaderGetValue('X-AUTH-TEST'), 'machine$@EXAMPLE.COM|Negotiate');
    CheckEqual(client.HeaderGetValue('X-EDITED'), 'yes');
    CheckEqual(TestNegotiateAuthCalls, 2, 'one alternative authentication');
    CheckEqual(client.Get('/negotiate-alternative/get', 5000,
      'Authorization: Negotiate invalid'), HTTP_UNAUTHORIZED);
    CheckEqual(TestNegotiateAuthCalls, 3);
    CheckEqual(client.Get('/negotiate-alternative/get', 5000,
      'Authorization: Basic cmVhZGVyOnNlY3JldA=='), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), '', 'no stale final token');
    CheckEqual(client.HeaderGetValue('X-AUTH-TEST'), 'reader|Basic');
    CheckEqual(TestNegotiateAuthCalls, 3, 'no fallback to Negotiate');
    CheckEqual(client.Get('/policy-buffered/a%62?q=1', 5000,
      'Referer: forged'#13#10'X-Policy-URI: forged'), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-ORIGIN-POLICY-URI'), '/policy-buffered/a%62?q=1');
    CheckEqual(client.HeaderGetValue('X-RESPONSE-URI'), '/policy-buffered/a%62?q=1');
    CheckEqual(client.HeaderGetValue('X-POLICY-REPLACE'), 'new');
    CheckEqual(client.HeaderGetValue('X-POLICY-REMOVE'), '');
    CheckEqual(client.HeaderGetValue('X-LEAKED-REFERER'), '');
    CheckEqual(client.HeaderGetValue('SERVER'), '');
    CheckEqual(client.HeaderGetValue('X-EDITED'), 'yes');
    CheckEqual(client.Get('/buffered/get', 5000), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-ORIGIN-ROUTE'), 'injected');
    CheckEqual(client.HeaderGetValue('X-EDITED'), 'yes');
    CheckEqual(client.Get('/api/get?key=one', 5000, 'X-Route: forwarded'), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-EDITED'), 'yes', 'response hook');
    CheckEqual(client.Content, '', 'routed GET empty body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'GET /base/get?key=one', 'routed request line');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-ROUTE'), 'forwarded',
      'routed end-to-end header');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-HOST'),
      '127.0.0.1:' + env.Second.Async.Server.Port, 'upstream Host');
    CheckEqual(client.Get('/M%6FUNTED/get?key=one', 5000), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'GET /base/get?key=one', 'strip decoded prefix but keep original query');
    CheckEqual(client.Get('/preserved/g%65t?key=two', 5000), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'GET /base/preserved/g%65t?key=two', 'preserve encoded path and query');
    CheckEqual(client.Get('/api/range', 5000, 'Range: bytes=1-3'), HTTP_PARTIALCONTENT);
    CheckEqual(client.HeaderGetValue('CONTENT-RANGE'), 'bytes 1-3/7');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-RANGE'), 'bytes=1-3');
    CheckEqual(client.Content, 'abc');
    payload := RandomWinAnsi(128 shl 10) + #0;
    CheckEqual(client.Post('/api/post?q=two', payload, BINARY_CONTENT_TYPE, 5000),
      HTTP_SUCCESS);
    CheckEqual(client.Content, payload, 'routed POST binary body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'POST /base/post?q=two', 'routed POST method/path');
    CheckEqual(client.Request('/api/put?q=three', 'PUT', 5000, '', payload,
      BINARY_CONTENT_TYPE), HTTP_SUCCESS);
    CheckEqual(client.Content, payload, 'routed PUT binary body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'PUT /base/put?q=three', 'routed PUT method/path');
    CheckEqual(client.Request('/api/patch?q=patch', 'PATCH', 5000, '', payload,
      BINARY_CONTENT_TYPE), HTTP_SUCCESS);
    CheckEqual(client.Content, payload, 'routed PATCH binary body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'PATCH /base/patch?q=patch', 'routed PATCH method/path');
    CheckEqual(client.Request('/api/delete?q=four', 'DELETE', 5000, '', '', ''),
      HTTP_SUCCESS);
    CheckEqual(client.Content, '', 'routed DELETE empty body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'DELETE /base/delete?q=four', 'routed DELETE method/path');
    CheckEqual(client.Request('/api/options?q=five', 'OPTIONS', 5000, '', '', ''),
      HTTP_SUCCESS);
    CheckEqual(client.Content, '', 'routed OPTIONS empty body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'OPTIONS /base/options?q=five', 'routed OPTIONS method/path');
    CheckEqual(client.Head('/api/head?q=six', 5000), HTTP_SUCCESS);
    CheckEqual(client.Content, '', 'routed HEAD has no body');
    CheckEqual(client.HeaderGetValue('X-ORIGIN-REQUEST'),
      'HEAD /base/head?q=six', 'routed HEAD method/path');
    CheckEqual(proxy.Server.Async.Accepted, 1, 'one frontend keep-alive connection');
    CheckEqual(client.Get('/remote-ip/remote-ip', 5000,
      'X-Remote-IP: 192.0.2.7'#13#10'X-Forwarded-For: 192.0.2.8'), HTTP_SUCCESS);
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckEqual(client.HeaderGetValue('X-EDITED'), 'yes', 'other callback headers kept');
    CheckEqual(client.HeaderGetValue('X-REMOTE-IP-NOTE'), 'kept');
    CheckEqual(client.Post('/remote-ip/remote-ip', 'streamed', BINARY_CONTENT_TYPE, 5000),
      HTTP_SUCCESS);
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckEqual(client.Content, 'streamed');
    CheckEqual(client.Post('/remote-ip-buffered/remote-ip', 'buffered',
      BINARY_CONTENT_TYPE, 5000), HTTP_SUCCESS);
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckEqual(client.Content, 'buffered');
    CheckEqual(client.Post('/local-remote-ip/x', 'local', BINARY_CONTENT_TYPE, 5000),
      HTTP_SUCCESS);
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckEqual(client.Get('/api/get', 5000), HTTP_SUCCESS);
    CheckRemoteIPHeader(client.Headers, ''); // no leak to route with default false
    CheckEqual(client.Get('/api/remote-ip', 5000), HTTP_SUCCESS);
    CheckEqual(client.HeaderGetValue('X-REMOTE-IP'), '192.0.2.1',
      'default false preserves origin field');
    CheckEqual(client.HeaderGetValue('X-REMOTE-IP-NOTE'), 'kept');
    CheckEqual(proxy.Server.Async.Accepted, 1, 'same frontend socket across policies');
    CheckEqual(client.Get('/down-buffered/failure', 5000), HTTP_BADGATEWAY);
    CheckEqual(client.HeaderGetValue('X-POLICY-ERROR'), '/down-buffered/failure');
    CheckRemoteIPHeader(client.Headers, '127.0.0.1');
    CheckHeaderPolicies('/policy-buffered');
    CheckRequestLimits;
    CheckPeerAddressCache;
    CheckTrustedProxyChains;
    CheckForwardHeaders('/buffered/get', 'public.example:8443', '/buffered');
    CheckForwardHeaders('/mounted/get', 'public.example:8443', '/mounted');
    CheckForwardHeaders('/api/get', '127.0.0.1:' + env.Second.Async.Server.Port, '/api');
    CheckEqual(client.Get('/buffered/big-in', 5000), HTTP_BADREQUEST);
    CheckEqual(client.Get('/api/big-out', 5000), HTTP_BADGATEWAY);
    CheckEqual(client.Get('/api/large', 5000), HTTP_SUCCESS);
    CheckEqual(length(client.Content), 9 shl 20, 'above old buffered response limit');
    CheckEqual(client.Content, RawUtf8OfChar('l', 9 shl 20), 'large streamed response');
    payload := RandomWinAnsi(2 shl 20);
    Append(payload, #0);
    CheckEqual(client.Post('/api/upload', payload, BINARY_CONTENT_TYPE, 5000), HTTP_SUCCESS);
    CheckEqual(client.Content, payload, 'request larger than the pipe');
    CheckStreamedRequest(false, false, 0);
    CheckStreamedRequest(true, false, 0);
    // #947: even invalid gzip must reach the origin as opaque bytes, before EOF.
    CheckStreamedRequest(false, false, 0, true, 'gzip');
    CheckStreamedRequest(true, false, 0, true, 'gzip');
    CheckStreamedRequest(false, true, 0);
    CheckStreamedRequest(true, true, 0);
    CheckStreamedRequest(false, false, 103);
    CheckStreamedRequest(true, false, 103);
    CheckStreamedRequest(false, false, HTTP_PAYLOADTOOLARGE);
    CheckStreamedRequest(true, false, HTTP_PAYLOADTOOLARGE);
    CheckStreamedRequest(false, false, HTTP_SUCCESS);
    CheckStreamedRequest(true, false, HTTP_NOCONTENT);
    CheckFailedUpload;
    CheckAffinity(0);
    CheckAffinity(0, true); // chunked upload on a reused upstream connection
    CheckAffinity(1);
    CheckAffinity(2);
    CheckAffinity(3);
    CheckAffinity(4);
    if not fOwner.MultiThread then
      CheckAffinityIdle;
    CheckWebSocket(0, nil, false, true); // authorized route + header callback
    CheckWebSocket(1);
    CheckWebSocket(2);
    CheckWebSocket(3);
    CheckWebSocket(4);
    CheckWebSocket(5, nil, false, true); // denied before dialing the origin
    CheckWebSocket(6); // native per-route upgrade policy
    CheckRejectedRange; // native per-route range policy; no 100 Continue
    CheckWebSocket(0, nil, true);
    CheckRejectedStream;
    CheckPipeline;
    CheckFragmentedPipeline(false, false);
    CheckFragmentedPipeline(true, false);
    CheckFragmentedPipeline(false, true);
    CheckFragmentedPipeline(true, true);
    raw := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      if not Check(raw <> nil) then
        exit;
      raw.CreateSockIn;
      raw.SndLow('GET /buffered/slow HTTP/1.1'#13#10'Host: localhost'#13#10#13#10);
      raw.SockRecvLn(line);
      if Check(PosEx(' 200 ', line) > 0) and Check(raw.GetHeader(true)) then
      begin
        // another response should complete while this consumer is slow
        CheckEqual(client.Get('/api/parallel', 5000), HTTP_SUCCESS);
        raw.GetBody;
        CheckEqual(length(raw.Http.Content), 4 shl 20, 'streamed slow consumer resumed');
      end;
    finally
      raw.Free;
    end;
    raw := THttpSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port, nlTcp, 5000);
    try
      raw.CreateSockIn;
      // malformed framing must be rejected before starting a backend request
      raw.SndLow('POST /api/invalid HTTP/1.1'#13#10'Host: localhost'#13#10 +
        'Content-Length: 0'#13#10'Transfer-Encoding: chunked'#13#10#13#10);
      line := '';
      raw.SockRecvLn(line);
      Check(PosEx(' 400 ', line) > 0, 'ambiguous framing rejected');
    finally
      raw.Free;
    end;
    {$ifdef USE_OPENSSL}
    if OpenSslIsAvailable then
    begin
      FreeAndNil(client);
      FreeAndNil(proxy);
      settings.Server.Options := settings.Server.Options + [psoHttpsSelfSigned];
      settings.Server.ReadBatchKB := 0;
      settings.Server.StreamBufferKB := 0;
      proxy := THttpProxyServer.Create(settings);
      proxy.Start;
      CheckEqual(proxy.Server.Async.Sockets.ReadMaxBytes, 32 shl 10);
      CheckEqual(proxy.Server.Async.Sockets.WriteMaxBytes, 32 shl 10);
      CheckEqual(settings.Server.ReadBatchKB, 0);
      CheckEqual(settings.Server.StreamBufferKB, 0);
      InitNetTlsContext(tls);
      tls.IgnoreCertificateErrors := true;
      client := THttpClientSocket.Open('127.0.0.1', proxy.Server.Async.Server.Port,
        nlTcp, 5000, true, @tls);
      payload := RandomWinAnsi(128 shl 10) + #0;
      CheckEqual(client.Post('/api/tls', payload, BINARY_CONTENT_TYPE, 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, payload, 'multiple TLS records');
      CheckTlsUploadBatch(false);
      CheckTlsUploadBatch(true);
      CheckWebSocket(0, @tls);
      CheckWebSocket(0, @tls, true);
    end;
    {$endif USE_OPENSSL}
  finally
    client.Free;
    proxy.Free;
    settings.Free;
    env.Front.Free;
    env.Second.Free;
    env.First.Free;
    listener.Free;
    refused.Close;
    env.Free;
  end;
end;

type
  THttpProxyAclTest = class
    LocalCertificate: RawByteString;
    LocalCertHash: RawUtf8;
    function Reject(Ctxt: THttpServerRequestAbstract): cardinal;
    function Origin(Ctxt: THttpServerRequestAbstract): cardinal;
    procedure ForwardIdentity(Ctxt: THttpServerRequest; var Headers: RawUtf8);
  end;

function THttpProxyAclTest.Reject(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := HTTP_FORBIDDEN;
end;

function THttpProxyAclTest.Origin(Ctxt: THttpServerRequestAbstract): cardinal;
var
  value: RawUtf8;
begin
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  if GetHeader(Ctxt.InHeaders, 'X-FORWARDED-FOR', value) then
    Ctxt.OutCustomHeaders := 'X-Origin-IP: ' + value;
  if GetHeader(Ctxt.InHeaders, 'X-FORWARDED-PROTO', value) then
    Ctxt.AddOutHeader(['X-Origin-Proto: ', value]);
  if GetHeader(Ctxt.InHeaders, 'X-SSL-CLIENT-DN', value) then
    Ctxt.AddOutHeader(['X-Origin-Dn: ', value]);
  if GetHeader(Ctxt.InHeaders, 'X-SSL-AUTHENTICATED', value) then
    Ctxt.AddOutHeader(['X-Origin-Verify: ', value]);
  if GetHeader(Ctxt.InHeaders, 'SSL-CLIENT-I-DN', value) then
    Ctxt.AddOutHeader(['X-Origin-Issuer: ', value]);
  if GetHeader(Ctxt.InHeaders, 'SSL-CLIENT-SERIAL', value) then
    Ctxt.AddOutHeader(['X-Origin-Serial: ', value]);
  if GetHeader(Ctxt.InHeaders, 'SSL_CLIENT_S_DN', value) or
     GetHeader(Ctxt.InHeaders, 'X_SSL-AUTHENTICATED', value) or
     GetHeader(Ctxt.InHeaders, 'SSL_CLIENT_SERIAL', value) or
     GetHeader(Ctxt.InHeaders, 'X-REMOTE-IP', value) or
     GetHeader(Ctxt.InHeaders, 'CLIENT-CERT', value) then
    Ctxt.OutContent := 'untrusted identity reached the backend'
  else if GetHeader(Ctxt.InHeaders, 'X-SSL-CLIENT-SHA1', value) then
    Ctxt.OutContent := value
  else
    Ctxt.OutContent := 'anonymous';
  result := HTTP_SUCCESS;
end;

procedure THttpProxyAclTest.ForwardIdentity(Ctxt: THttpServerRequest;
  var Headers: RawUtf8);
var
  cert: TNetTlsClientCertificate;
  tls: INetTls;
begin
  tls := THttpAsyncServerConnection(Ctxt.Connection).Secure;
  if tls <> nil then
    LocalCertificate := tls.GetRawLocal(@LocalCertHash);
  if not THttpAsyncServerConnection(Ctxt.Connection).VerifiedClientCertificate(@cert) then
    exit;
  if Headers <> '' then
    Append(Headers, #13#10);
  Append(Headers, ['X-Ssl-Client-Sha1: ', Sha1(cert.Der),
             #13#10'X-Ssl-Client-Dn: ', cert.Subject]);
end;

procedure TNetworkProtocols.DoHttpProxyAcl(Sender: TObject);
const
  FORGED = 'X-Forwarded-For: 192.0.2.1'#13#10 +
           'X-Ssl-Client-Sha1: forged'#13#10'X_SSL-AUTHENTICATED: SUCCESS'#13#10 +
           'X-Ssl-Client-Dn: forged'#13#10 +
           'SSL_CLIENT_S_DN: forged'#13#10'X-Remote-IP: forged'#13#10 +
           'X-Ssl-Authenticated: SUCCESS'#13#10'SSL-Client-I-Dn: forged'#13#10 +
           'SSL_Client_Serial: forged'#13#10'Client-Cert: :Zm9yZ2Vk:';
  SERIAL_BE: array[0..3] of byte = (0, $12, $AB, $CD);
  SERIAL_LE: array[0..3] of byte = ($CD, $AB, $12, 0);
  TLS_POLICY = '{"X-Ssl-Authenticated":"$ssl_client_verify",' +
    '"X-Ssl-Client-Dn":"${ssl_client_s_dn}",' +
    '"X-Ssl-Client-Sha1":"$ssl_client_fingerprint",' +
    '"SSL-Client-I-Dn":"$ssl_client_i_dn","SSL-Client-Serial":"$ssl_client_serial"}';
var
  env: THttpProxyAclTest;
  settings: THttpProxyServerSettings;
  origin: THttpAsyncServer;
  proxy: THttpProxyServer;
  c: THttpClientSocket;
  raw: THttpSocket;
  port, target, status: RawUtf8;
  folder, fileName: TFileName;
  {$ifdef USE_OPENSSL}
  algo: TCryptCertAlgo;
  ca, serverCert, clientCert, otherCA, untrusted: ICryptCert;
  parsedCert: TX509;
  tls: TNetTlsContext;
  caFile, serverFile, serverKey, clientKey: TFileName;
  code: integer;

  function OpenTls(const peer: ICryptCert): THttpClientSocket;
  begin
    InitNetTlsContext(tls);
    tls.IgnoreCertificateErrors := true;
    if peer <> nil then
    begin
      Check(FileFromString(peer.Save(cccPrivateKeyOnly, '', ccfPem), clientKey));
      tls.CertificateBin := peer.Save(cccCertOnly, '', ccfPem);
      tls.PrivateKeyFile := StringToUtf8(clientKey);
    end;
    result := THttpClientSocket.Open('127.0.0.1', port, nlTcp, 5000, true, @tls);
  end;
  {$endif USE_OPENSSL}

begin
  env := nil;
  settings := nil;
  origin := nil;
  proxy := nil;
  c := nil;
  raw := nil;
  CheckEqual(XNameAsRfc2253(HexToBin('3010310E300C06035504030C05416C696365')),
    'CN=Alice');
  CheckEqual(XNameAsRfc2253(HexToBin('3010310E300C06035504030C05416C69636500')), '');
  CheckEqual(XNameAsRfc2253(HexToBin('300B3109300706035504030C00')), 'CN=');
  CheckEqual(AsnSerialToHex(@SERIAL_BE, SizeOf(SERIAL_BE)), '12ABCD');
  CheckEqual(AsnSerialToHex(@SERIAL_LE, SizeOf(SERIAL_LE), true), '12ABCD');
  CheckEqual(AsnSerialToHex(@SERIAL_BE, 1), '00');
  CheckEqual(AsnSerialToHex(nil, 0), '');
  folder := EnsureDirectoryExists(TempDir + 'proxy-acl' + PathDelim);
  fileName := folder + 'package.txt';
  try
    env := THttpProxyAclTest.Create;
    settings := THttpProxyServerSettings.Create;
    origin := THttpAsyncServer.Create('127.0.0.1:0', nil, nil, 'acl-origin', 2);
    origin.OnRequest := env.Origin;
    origin.WaitStarted;
    target := 'http://127.0.0.1:' + origin.Async.Server.Port;
    settings.Server.Port := '127.0.0.1:0';
    settings.Server.ThreadCount := 2;
    with settings.AddAsyncProxy(target, '/local') do
      AllowedIPs := '192.0.2.0/24, 127.0.0.1/32, ::1';
    with settings.AddAsyncProxy(target, '/denied') do
    begin
      AllowedIPs := '192.0.2.1';
      ResponseHeaders := _Json('{"X-Denied-Peer":"$realip_remote_addr","X-Denied-URI":"$request_uri"}');
    end;
    with settings.AddAsyncProxy(target, '/blocked') do
      OnAuthorize := env.Reject;
    with settings.AddAsyncProxy(target, '/public') do
      OnUpstreamRequest := env.ForwardIdentity;
    with settings.AddAsyncProxy(target, '/tls-template') do
      RequestHeaders := _Json(TLS_POLICY);
    with settings.AddAsyncProxy(target, '/protected') do
    begin
      SetOptions([hpoRequireClientCertificate, hpoSendRemoteIPResponseHeader]);
      OnUpstreamRequest := env.ForwardIdentity;
    end;
    Check(FileFromString('protected package', fileName));
    with settings.AddFolder(folder, '/files') do
    begin
      SetOptions([hpoRequireClientCertificate, hpoSendRemoteIPResponseHeader]);
    end;
    settings.AddAsyncProxy(target); // public fallback must not receive /files POST
    proxy := THttpProxyServer.Create(settings);
    proxy.Start;
    proxy.Server.RemoteIPHeader := 'X-Forwarded-For';
    port := proxy.Server.Async.Server.Port;
    // A denied route must respond before the client sends its body.
    raw := THttpSocket.Open('127.0.0.1', port, nlTcp, 5000);
    if not Check(raw <> nil) then
      exit;
    raw.CreateSockIn;
    raw.SndLow('POST /denied/upload HTTP/1.1'#13#10'Host: localhost'#13#10 +
      'Content-Length: 100'#13#10'Expect: 100-continue'#13#10 + FORGED + #13#10#13#10);
    raw.SockRecvLn(status);
    Check(PosEx(' 403 ', status) > 0, 'ACL rejects before 100 Continue');
    if Check(raw.GetHeader(true)) then
    begin
      CheckEqual(raw.Http.HeaderGetValue('X-DENIED-PEER'), '127.0.0.1');
      CheckEqual(raw.Http.HeaderGetValue('X-DENIED-URI'), '/denied/upload');
    end;
    CheckEqual(origin.Async.Accepted, 0, 'denied before upstream dial');
    FreeAndNil(raw);
    c := THttpClientSocket.Open('127.0.0.1', port);
    if not Check(c <> nil) then
      exit;
    CheckEqual(c.Get('/local/test', 5000), HTTP_SUCCESS, 'CIDR allows actual peer');
    CheckEqual(c.Get('/public/test', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.Content, 'anonymous', 'client identity aliases are stripped');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-IP'), '192.0.2.1',
      'honor explicitly configured RemoteIPHeader');
    CheckEqual(c.Get('/tls-template/test', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.Content, 'anonymous', 'cleartext has no TLS identity');
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-VERIFY:') = nil);
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-DN:') = nil);
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-ISSUER:') = nil);
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-SERIAL:') = nil);
    CheckEqual(c.Get('/blocked/test', 5000), HTTP_FORBIDDEN, 'callback ACL');
    CheckEqual(c.Get('/protected/test', 5000, FORGED), HTTP_UNAUTHORIZED);
    CheckEqual(c.HeaderGetValue('X-REMOTE-IP'), '', 'no response IP on certificate denial');
    CheckEqual(c.Get('/files/package.txt', 5000, FORGED), HTTP_UNAUTHORIZED);
    CheckEqual(c.HeaderGetValue('X-REMOTE-IP'), '', 'no response IP on local certificate denial');
    CheckEqual(c.Post('/files/package.txt', 'x', TEXT_CONTENT_TYPE, 5000),
      HTTP_NOTALLOWED, 'protected route reserves unlisted methods');
    {$ifdef USE_OPENSSL}
    if not OpenSslIsAvailable or
       (@NewNetTls <> @NewOpenSslNetTls) then
      exit;
    FreeAndNil(c);
    FreeAndNil(proxy);
    algo := CryptCertOpenSsl[caaES256];
    if not Check(algo <> nil) then
      exit;
    ca := algo.Generate([cuCA, cuKeyCertSign], 'proxy ACL CA');
    otherCA := algo.Generate([cuCA, cuKeyCertSign], 'untrusted proxy ACL CA');
    serverCert := algo.Generate([cuTlsServer], 'localhost', ca);
    clientCert := algo.Generate([cuTlsClient], 'proxy ACL agent', ca);
    untrusted := algo.Generate([cuTlsClient], 'untrusted agent', otherCA);
    caFile := WorkDir + 'proxy-acl-ca.pem';
    serverFile := WorkDir + 'proxy-acl-server.pem';
    serverKey := WorkDir + 'proxy-acl-server-key.pem';
    clientKey := WorkDir + 'proxy-acl-client-key.pem';
    if not Check(FileFromString(ca.Save(cccCertOnly, '', ccfPem), caFile)) or
       not Check(FileFromString(serverCert.Save(cccCertOnly, '', ccfPem), serverFile)) or
       not Check(FileFromString(serverCert.Save(cccPrivateKeyOnly, '', ccfPem), serverKey)) then
      exit;
    settings.Server.CertificateFile := serverFile;
    settings.Server.PrivateKeyFile := serverKey;
    settings.Server.CACertificatesFile := caFile;
    settings.Server.OptionalClientCertificates := true;
    proxy := THttpProxyServer.Create(settings);
    proxy.Start;
    port := proxy.Server.Async.Server.Port;
    c := OpenTls(nil);
    if not Check(c <> nil, 'optional TLS handshake without a certificate') then
      exit;
    CheckEqual(c.Get('/public/ping', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.Content, 'anonymous');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-DN'), '');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-IP'), '127.0.0.1');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-PROTO'), 'https');
    CheckEqual(c.Get('/tls-template/test', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.Content, 'anonymous', 'no fingerprint on anonymous TLS');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-VERIFY'), 'NONE');
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-DN:') = nil);
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-ISSUER:') = nil);
    Check(FindNameValue(pointer(c.Headers), 'X-ORIGIN-SERIAL:') = nil);
    CheckEqual(c.Get('/protected/socket.io', 5000,
      'Connection: Upgrade'#13#10'Upgrade: websocket'#13#10 + FORGED),
      HTTP_UNAUTHORIZED, 'anonymous WebSocket upgrade is denied');
    FreeAndNil(c);
    c := OpenTls(clientCert);
    if not Check(c <> nil, 'verified TLS connection') then
      exit;
    CheckEqual(c.Get('/protected/test', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.Content, Sha1(clientCert.Save(cccCertOnly, '', ccfBinary)),
       'exact certificate identity on protected route');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-DN'), 'CN=proxy ACL agent');
    CheckEqual(c.HeaderGetValue('X-REMOTE-IP'), '127.0.0.1', 'verified TLS response IP');
    Check(env.LocalCertificate = serverCert.Save(cccCertOnly, '', ccfBinary),
      'local server certificate must not be the authenticated client leaf');
    CheckEqual(env.LocalCertHash, 'SHA256');
    Check(c.Secure.GetRawLocal = clientCert.Save(cccCertOnly, '', ccfBinary),
      'local TLS client certificate');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-IP'), '127.0.0.1');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-PROTO'), 'https');
    CheckEqual(c.Get('/public/test', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.Content, Sha1(clientCert.Save(cccCertOnly, '', ccfBinary)),
      'exact certificate identity on buffered route');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-DN'), 'CN=proxy ACL agent');
    CheckEqual(c.Get('/tls-template/test', 5000, FORGED), HTTP_SUCCESS);
    CheckEqual(c.HeaderGetValue('X-ORIGIN-VERIFY'), 'SUCCESS');
    CheckEqual(c.HeaderGetValue('X-ORIGIN-DN'), 'CN=proxy ACL agent');
    CheckEqual(c.Content, Sha1(clientCert.Save(cccCertOnly, '', ccfBinary)));
    parsedCert := TX509.Create;
    try
      Check(parsedCert.LoadFromDer(clientCert.Save(cccCertOnly, '', ccfBinary)));
      CheckEqual(c.HeaderGetValue('X-ORIGIN-ISSUER'), 'CN=proxy ACL CA');
      CheckEqual(c.HeaderGetValue('X-ORIGIN-SERIAL'),
        AsnSerialToHex(pointer(parsedCert.Signed.SerialNumber),
          length(parsedCert.Signed.SerialNumber)));
    finally
      parsedCert.Free;
    end;
    CheckEqual(c.Post('/tls-template/test', 'streamed', BINARY_CONTENT_TYPE, 5000),
      HTTP_SUCCESS);
    CheckEqual(c.HeaderGetValue('X-ORIGIN-VERIFY'), 'SUCCESS');
    CheckEqual(c.Content, Sha1(clientCert.Save(cccCertOnly, '', ccfBinary)));
    CheckEqual(c.Get('/files/package.txt', 5000), HTTP_SUCCESS);
    CheckEqual(c.Content, 'protected package');
    CheckEqual(c.HeaderGetValue('X-REMOTE-IP'), '127.0.0.1', 'local TLS response IP');
    FreeAndNil(c);
    code := 0;
    try
      c := OpenTls(untrusted);
      if c <> nil then
        code := c.Get('/tls-template/test', 5000);
    except
      on Exception do
        code := 0; // the TLS alert can be read after the TLS 1.3 handshake
    end;
    Check(code <> HTTP_SUCCESS, 'invalid certificate denied even on a public route');
    {$endif USE_OPENSSL}
  finally
    c.Free;
    raw.Free;
    proxy.Free;
    origin.Free;
    settings.Free;
    env.Free;
    DeleteFile(fileName);
    RemoveDir(folder);
    {$ifdef USE_OPENSSL}
    if clientKey <> '' then
      DeleteFile(clientKey);
    if serverKey <> '' then
      DeleteFile(serverKey);
    if serverFile <> '' then
      DeleteFile(serverFile);
    if caFile <> '' then
      DeleteFile(caFile);
    {$endif USE_OPENSSL}
  end;
end;

type
  THttpAsyncClientPipeTest = class(TAsyncPipeReadStream)
  public
    Waiting: TSynEvent;
    Detached: boolean;
    constructor Create;
    destructor Destroy; override;
    function Read(var Buffer; Count: Longint): Longint; override;
    function StateChanged(Sender: TObject; State: TOnHttpClientState;
      Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
  end;

constructor THttpAsyncClientPipeTest.Create;
begin
  inherited Create;
  Waiting := TSynEvent.Create;
end;

destructor THttpAsyncClientPipeTest.Destroy;
begin
  Pipe.Free;
  Waiting.Free;
  inherited Destroy;
end;

function THttpAsyncClientPipeTest.Read(var Buffer; Count: Longint): Longint;
begin
  result := inherited Read(Buffer, Count);
  if result = 0 then
    Waiting.SetEvent;
end;

function THttpAsyncClientPipeTest.StateChanged(Sender: TObject;
  State: TOnHttpClientState;
  Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
begin
  if State = hcsBeforeSendHeaders then
    Pipe := TAsyncPipeStream.Create(Connection.Owner, Connection.Handle, 0, 512)
  else if State in [hcsAfterSendHeaders, hcsHeadersReceived] then
    Detached := (Connection.Http.ContentStream = nil) and
                (Connection.Http.ContentStreamOptions = []);
  result := TNetworkProtocols(Sender).DoHttpAsyncClientState(
    Sender, State, Connection);
end;


procedure TNetworkProtocols.DoHttpAsyncClient(Sender: TObject);
var
  origin: THttpServer;
  async: THttpAsyncServer;
  client: THttpClientSocket;
  uri: TUri;
  i: integer;
  st: TOnHttpClientStates;

  procedure ResetSt;
  begin
    safe.Lock;
    asyncstates := [];
    asyncstatus := 0;
    asyncfinished := 0;
    asyncfailed := 0;
    asyncbody := '';
    safe.UnLock;
    st := [];
  end;

  function SetSt(KeepAlive: boolean = false): boolean;
  var
    endtix: Int64;
  begin
    endtix := GetTickCount64 + 5000;
    if KeepAlive then
    begin
      repeat
        safe.Lock;
        st := asyncstates;
        safe.UnLock;
        if st * [hcsFinished, hcsFailed] <> [] then
          break;
        SleepHiRes(1);
      until GetTickCount64 >= endtix;
      result := Check(hcsFinished in st, 'client finished') and
                Check(async.Async.ConnectionCount = 1, 'client retained');
    end
    else
    begin
      while (async.Async.ConnectionCount <> 0) and
            (GetTickCount64 < endtix) do
        SleepHiRes(1);
      safe.Lock;
      st := asyncstates;
      safe.UnLock;
      result := CheckUtf8(async.Async.ConnectionCount = 0,
        'client closed: count=% status=% finished=% failed=%',
        [async.Async.ConnectionCount, asyncstatus,
         asyncfinished, asyncfailed]);
    end;
  end;

  function CheckReuse: boolean;
  var
    raw: TCrtSocket;
    peer: TNetSocket;
    addr: TNetAddr;
    c: THttpAsyncClientConnection;
    handle: TConnectionAsyncHandle;
    req, part, reply, expected, body: RawByteString;
    met, ctype: RawUtf8;
    res: TNetResult;
    j: integer;
    n: PtrInt;
    deadline: Int64;
  begin
    result := false;
    handle := 0;
    peer := nil;
    raw := TCrtSocket.Bind('127.0.0.1:0');
    try
      if not Check(raw <> nil) then
        exit;
      for j := 0 to 2 do
      begin
        ResetSt;
        CheckUtf8(uri.From('http://127.0.0.1:' + raw.Port + '/x' +
          UInt32ToUtf8(j)), 'reuse uri');
        met := 'GET';
        body := '';
        ctype := '';
        if j = 1 then
        begin
          met := 'POST';
          body := 'reuse'#0'body';
          ctype := BINARY_CONTENT_TYPE;
        end;
        deadline := GetTickCount64 + 5000;
        repeat
          res := async.Clients.StartRequest(self, uri, met, '', '', nil,
            DoHttpAsyncClientState, @c, [low(TOnHttpClientState) ..
            high(TOnHttpClientState)], body, ctype, false, '', nil, -1,
            [hosNonBlocking], '', true, handle);
          if (handle = 0) or
             (res <> nrRetry) then
            break;
          SleepHiRes(1); // only the test waits for the terminal callback to unlock
        until GetTickCount64 >= deadline;
        if not Check(res = nrOk, 'start or reuse client') then
          exit;
        if handle = 0 then
        begin
          handle := c.Handle;
          if not Check(neRead in raw.Sock.WaitFor(5000, [neRead]), 'origin ready') or
             not Check(raw.Sock.Accept(peer, addr, false) = nrOk, 'origin accept') then
            exit;
        end
        else
          CheckEqual(c.Handle, handle, 'same connection handle');
        req := '';
        deadline := GetTickCount64 + 5000;
        repeat
          if not Check(peer.RecvWait(5000, part) = nrOk, 'request on original socket') then
            exit;
          Append(req, part);
          n := PosEx(#13#10#13#10, req);
          if (n <> 0) and
             (length(req) >= n + 3 + length(body)) then
            break;
          if not Check((length(req) < 65536) and
                       (GetTickCount64 < deadline), 'complete request') then
            exit;
        until false;
        Check(PosEx(met + ' /x' + UInt32ToUtf8(j) + ' HTTP/1.1', req) = 1);
        CheckEqual(copy(req, n + 4, MaxInt), body, 'exact reused request body');
        Check(not (neRead in raw.Sock.WaitFor(0, [neRead])), 'no second dial');
        case j of
          0:
            begin
              expected := 'one';
              reply := 'HTTP/1.1 200 OK'#13#10'Content-Length: 3'#13#10#13#10'one';
            end;
          1:
            begin
              expected := 'two';
              reply := 'HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10 +
                '3'#13#10'two'#13#10'0'#13#10#13#10;
            end;
        else
          expected := 'end';
          reply := 'HTTP/1.1 200 OK'#13#10'Connection: close'#13#10 +
            'Content-Length: 3'#13#10#13#10'end';
        end;
        if not Check(peer.SendAll(pointer(reply), length(reply)) = nrOk) or
           not SetSt(j < 2) then
          exit;
        CheckEqual(asyncstatus, HTTP_SUCCESS);
        CheckEqual(asyncbody, expected, 'reused response body');
        CheckEqual(asyncfinished, 1, 'one completion per request');
        CheckEqual(asyncfailed, 0, 'no spurious failure');
      end;
      if not Check(peer.RecvWait(5000, part) = nrClosed, 'connection close honored') then
        exit;
      deadline := GetTickCount64 + 5000;
      repeat
        res := async.Clients.StartRequest(self, uri, 'GET', '', '', nil,
          DoHttpAsyncClientState, nil, [low(TOnHttpClientState) ..
          high(TOnHttpClientState)], '', '', false, '', nil, -1,
          [hosNonBlocking], '', true, handle);
        if res <> nrRetry then
          break;
        SleepHiRes(1);
      until GetTickCount64 >= deadline;
      Check(res = nrClosed, 'no replacement after close');
      Check(not (neRead in raw.Sock.WaitFor(0, [neRead])), 'no silent redial');
      result := true;
    finally
      if handle <> 0 then
        async.Async.ConnectionRemove(handle);
      if peer <> nil then
        peer.ShutdownAndClose(true);
      raw.Free;
    end;
  end;

  function CheckOriginClose(const Reply: RawByteString): boolean;
  var
    raw: TCrtSocket;
    peer: TNetSocket;
    addr: TNetAddr;
    req: RawByteString;
  begin
    result := false;
    ResetSt;
    raw := TCrtSocket.Bind('127.0.0.1:0');
    try
      CheckUtf8(uri.From('http://127.0.0.1:' + raw.Port + '/x'), 'uri');
      if not Check(async.Clients.StartRequest(self, uri, 'GET', '', '', nil,
          DoHttpAsyncClientState) = nrOk, 'start raw origin') or
         not Check(neRead in raw.Sock.WaitFor(5000, [neRead]), 'origin ready') or
         not Check(raw.Sock.Accept(peer, addr, {async=}false) = nrOk,
           'origin accept') then
        exit;
      try
        if not Check(peer.RecvWait(5000, req) = nrOk, 'origin request') then
          exit;
        if Reply <> '' then
          Check(peer.SendAll(pointer(Reply), length(Reply)) = nrOk, 'origin reply');
      finally
        peer.ShutdownAndClose({rdwr=}true);
      end;
      if not SetSt then
        exit;
      if Reply <> '' then
        Check(hcsHeadersReceived in st, 'origin headers received');
      Check(hcsFailed in st, 'origin closed before completion');
      Check(not (hcsFinished in st), 'not completed');
      CheckEqual(asyncfailed, 1, 'one failure');
      CheckEqual(asyncfinished, 0, 'no success');
      result := true;
    finally
      raw.Free;
    end;
  end;

  function CheckRawDial: boolean;
  const
    BANNER: RawByteString = 'dial'#0#13#10'data';
  var
    raw: TCrtSocket;
    c: TAsyncConnection;
    addr: TNetAddr;
    sock, peer: TNetSocket;
    received: RawByteString;
  begin
    result := false;
    raw := TCrtSocket.Bind('127.0.0.1:0');
    try
      if not Check(addr.SetFrom('127.0.0.1', raw.Port, nlTcp) = nrOk,
          'raw address') then
        exit;
      c := TAsyncDialTestConnection.Create(async.Async, addr);
      sock := nil;
      try
        sock := addr.NewSocket(nlTcp);
        if not Check(sock <> nil, 'raw socket') or
           not Check(sock.MakeAsync = nrOk, 'raw nonblocking') or
           not Check(TAsyncDialTestOwner(async.Async).ConnectionNew(sock, c),
             'raw register') then
          exit;
        sock := nil; // transferred to c
        if not Check(TAsyncDialTestSockets(async.Async.Sockets).StartConnect(
             c, addr) = nrOk, 'raw dial') then
          exit;
        c := nil; // now owned by the shared pool
      finally
        if c <> nil then
          TAsyncDialTestOwner(async.Async).ConnectionAbortAndNil(c, sock);
        sock.ShutdownAndClose({rdwr=}false);
      end;
      if not Check(neRead in raw.Sock.WaitFor(5000, [neRead]), 'raw ready') or
         not Check(raw.Sock.Accept(peer, addr, {async=}false) = nrOk,
           'raw accept') then
        exit;
      try
        // origin speaks first, before any application request
        if not Check(peer.SendAll(pointer(BANNER), length(BANNER)) = nrOk,
             'raw send') then
          exit;
        SetLength(received, length(BANNER));
        if not Check(peer.RecvAll(5000, pointer(received), length(received)) = nrOk,
             'raw echo') then
          exit;
        CheckEqual(received, BANNER, 'raw binary bytes');
      finally
        peer.ShutdownAndClose({rdwr=}true);
      end;
      result := SetSt;
    finally
      raw.Free;
    end;
  end;

  function CheckStream(Mode: integer): boolean;
  var
    reader: THttpAsyncClientPipeTest;
    other: THttpClientSocket;
    body: RawByteString;
    len: Int64;
    pos, n: integer;
    deadline: Int64;
  begin
    result := false;
    ResetSt;
    reader := THttpAsyncClientPipeTest.Create;
    try
      body := RandomIdentifier(4095) + #0;
      len := length(body);
      case Mode of
        1, 4:
          len := -1;
        5:
          len := 0;
      end;
      if not Check(uri.From('http://127.0.0.1:8876/x')) or
         not Check(async.Clients.StartRequest(self, uri, 'POST', '', '', nil,
           reader.StateChanged, nil,
           [low(TOnHttpClientState) .. high(TOnHttpClientState)],
           '', BINARY_CONTENT_TYPE, false, '', reader, len) = nrOk,
           'start streamed request') then
        exit;
      if Mode <> 5 then
      begin
        if not Check(reader.Waiting.WaitFor(5000), 'empty source waits') then
          exit;
        if Mode = 0 then
        begin
          other := THttpClientSocket.Open('127.0.0.1', '8877');
          try
            if not Check(other <> nil) then
              exit;
            CheckEqual(other.Get('/x', 5000), HTTP_SUCCESS, 'parallel request');
            CheckEqual(other.Content, 'async client');
          finally
            other.Free;
          end;
        end;
        if Mode <= 1 then
        begin
          pos := 0;
          deadline := GetTickCount64 + 5000;
          repeat
            n := reader.Pipe.Write(body[pos + 1], length(body) - pos);
            if n < 0 then
              break;
            inc(pos, n);
            if n = 0 then
              SleepHiRes(1);
          until (pos = length(body)) or
                (GetTickCount64 >= deadline);
          if not CheckEqual(pos, length(body), 'request pipe produced') then
            exit;
          if Mode = 1 then
            reader.Pipe.Finish;
        end
        else if Mode = 2 then
          reader.Pipe.Abort
        else
          reader.Pipe.Finish;
      end;
      if not SetSt then
        exit;
      if Mode in [2, 3] then
      begin
        CheckEqual(asyncfailed, 1, 'one upload failure');
        CheckEqual(asyncfinished, 0, 'no successful response');
        Check(not (hcsAfterSendHeaders in st), 'upload not completed');
      end
      else
      begin
        Check(reader.Detached, 'request stream detached before response');
        CheckEqual(asyncfinished, 1, 'one upload success');
        CheckEqual(asyncfailed, 0, 'no upload failure');
        CheckEqual(asyncstatus, HTTP_SUCCESS, 'streamed request status');
        if Mode <= 1 then
          CheckEqual(asyncbody, body, 'streamed request payload')
        else
          CheckEqual(asyncbody, '', 'empty streamed request');
      end;
      result := true;
    finally
      if async.Async.ConnectionCount <> 0 then
      begin
        async.Shutdown;
        async.Async.Shutdown;
      end;
      reader.Free;
    end;
  end;

begin
  // THttpAsyncServer.Clients.StartRequest() to a THttpServer on the same host
  origin := THttpServer.Create('8876', nil, nil, 'origin', 2);
  async := THttpAsyncServer.Create('8877', nil, nil, 'async', 2);
  try
    origin.OnRequest := DoHttpAsyncClientOrigin;
    origin.WaitStarted;
    async.OnRequest := DoHttpAsyncClientOrigin;
    async.WaitStarted;
    asyncfirstread := 0;
    async.Async.Sockets.OnFirstRead := DoHttpAsyncClientFirstRead;
    for i := 1 to 3 do
    begin
      ResetSt;
      CheckUtf8(uri.From('http://127.0.0.1:8876/x'), 'uri');
      if i = 3 then // force short writes and fragmented response
        Check(async.Clients.StartRequest(nil, uri, 'POST', '', '', nil,
          DoHttpAsyncClientState, nil,
          [low(TOnHttpClientState)..high(TOnHttpClientState)],
          'short'#0'write', BINARY_CONTENT_TYPE) = nrOk, 'start POST')
      else
        Check(async.Clients.StartRequest(self, uri, 'GET', '', '', nil,
          DoHttpAsyncClientState) = nrOk, 'start');
      if not SetSt then
        exit;
      Check(hcsBeforeSendHeaders in st, 'request sent');
      Check(hcsHeadersReceived in st, 'headers received');
      Check(hcsFinished in st, 'finished');
      Check(not (hcsFailed in st), 'not failed');
      CheckEqual(asyncstatus, HTTP_SUCCESS, 'status');
      if i = 3 then
        CheckEqual(asyncbody, 'short'#0'write', 'POST after short header write')
      else
        CheckEqual(asyncbody, 'async client', 'response body');
      CheckEqual(asyncfinished, 1, 'one success');
      CheckEqual(asyncfailed, 0, 'no failure on successful close');
    end;
    // nobody listens on this port: the request should be notified as failed
    ResetSt;
    CheckUtf8(uri.From('http://127.0.0.1:8875/x'), 'uri');
    async.Clients.StartRequest(self, uri, 'GET', '', '', nil, DoHttpAsyncClientState);
    if not SetSt then // both synchronous and asynchronous refusal
      exit;
    Check(hcsFailed in st, 'refused is failed');
    Check(not (hcsBeforeSendHeaders in st), 'refused before request headers');
    Check(not (hcsFinished in st), 'refused is not finished');
    CheckEqual(asyncfailed, 1, 'one refusal');
    CheckEqual(asyncfinished, 0, 'no success');
    if not CheckOriginClose('') then
      exit;
    if not CheckOriginClose('HTTP/1.1 200 OK'#13#10 +
         'Content-Length: 12'#13#10#13#10'abc') then
      exit;
    if not CheckReuse then
      exit;
    if not CheckRawDial then
      exit;
    CheckEqual(asyncfirstread, 0, 'outbound bypasses listener first read');
    client := THttpClientSocket.Open('127.0.0.1', '8877');
    try
      CheckEqual(client.Get('/x'), HTTP_SUCCESS, 'native HTTP still works');
      CheckEqual(client.Content, 'async client', 'native response');
      CheckEqual(asyncfirstread, 1, 'incoming first read still called');
    finally
      client.Free;
    end;
    if not SetSt then
      exit;
    for i := 0 to 5 do
      if not CheckStream(i) then
        exit;
  finally
    async.Free;
    origin.Free;
  end;
end;

procedure TNetworkProtocols.DoHttpReadMaxBytes(Sender: TObject);
const
  BODYMB = 16; // well above ReadMaxBytes
var
  srv: THttpAsyncServer;
  raw: TCrtSocket;
  block: RawByteString;
  cmd, answer, left, right: RawUtf8;
  clen, i, maxbytes: integer;
  size, maxwrite: Int64;
begin
  srv := THttpAsyncServer.Create('8884', nil, nil, 'readmax', 2);
  try
    srv.OnBodyDownload := DoReadMaxBytesDownload;
    srv.OnRequest := DoReadMaxBytesRequest;
    srv.WaitStarted(10);
    maxbytes := srv.Async.Sockets.ReadMaxBytes;
    Check(maxbytes > 0, 'ReadMaxBytes');
    raw := TCrtSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 5000);
    try
      raw.CreateSockIn; // needed for proper SockRecvLn() below
      raw.SockSend('POST /readmax HTTP/1.1');
      raw.SockSend(['Host: 127.0.0.1:', srv.SockPort]);
      raw.SockSend(['Content-Length: ', BODYMB shl 20]);
      raw.SockSendCRLF; // void line: end of headers
      raw.SockSendFlush;
      // send the body as fast as possible: the server should not retrieve
      // more than ReadMaxBytes before streaming it to TMaxWriteStream
      block := RawUtf8OfChar('x', 1 shl 20);
      for i := 1 to BODYMB do
        raw.SndLow(block);
      cmd := '';
      raw.SockRecvLn(cmd);
      CheckUtf8(PosEx(' 200 ', cmd) > 0, 'readmax %', [cmd]);
      clen := 0;
      repeat
        cmd := '';
        raw.SockRecvLn(cmd);
        if IdemPChar(pointer(cmd), 'CONTENT-LENGTH:') then
          clen := Utf8ToInteger(TrimU(copy(cmd, 16, 20)), 0);
      until cmd = '';
      answer := raw.SockInRead(clen);
      Split(answer, ' ', left, right);
      size := GetInt64(pointer(left));
      maxwrite := GetInt64(pointer(right));
      CheckEqual(size, BODYMB shl 20, 'readmax size');
      CheckUtf8((maxwrite > 0) and
                (maxwrite <= maxbytes), 'readmax max=% > %', [maxwrite, maxbytes]);
    finally
      raw.Free;
    end;
  finally
    srv.Free;
  end;
end;

procedure TNetworkProtocols.DoHttpBodyFraming(Sender: TObject);
const
  FIRST = 'POST /first HTTP/1.1'#13#10'Host: localhost'#13#10;
  HEAD = FIRST + 'Content-Length:7'#13#10'Content-Encoding: gzip'#13#10#13#10;
  BODY = #31#8#0'abc'#127; // opaque representation bytes, not a decoded entity
  NEXT = 'GET /next HTTP/1.1'#13#10'Host: localhost'#13#10#13#10;
  BAD: array[0..13] of RawUtf8 = (
    'Content-Length:'#13#10,
    'Content-Length: +7'#13#10,
    'Content-Length: -1'#13#10,
    'Content-Length: 7x'#13#10,
    'Content-Length: 7, 7'#13#10,
    'Content-Length: 9223372036854775808'#13#10,
    'Content-Length: 7'#13#10'Content-Length: 8'#13#10,
    'Content-Length: 7'#13#10'Content-Length: 7'#13#10,
    'Content-Length: 7'#13#10'Transfer-Encoding: chunked'#13#10,
    'Transfer-Encoding: chunked'#13#10'Content-Length: 7'#13#10,
    'Transfer-Encoding: gzip, chunked'#13#10,
    'Transfer-Encoding: chunked'#13#10'Transfer-Encoding: chunked'#13#10,
    'Content-Length : 7'#13#10,
    'X-Invalid: '#0'abc'#13#10);
var
  ctx: THttpRequestContext;
  st: TProcessParseLine;
  input: RawUtf8;
  split, extra, i: PtrInt;
  status: integer;
  stream: TMemoryStream;

  procedure Init(const data: RawUtf8; strict: boolean);
  begin
    ctx.Reset;
    ctx.State := hrsGetCommand;
    if strict then
      ctx.Options := [hroHeadersUnfiltered, hroStrictFramingHeaders];
    input := data;
    st.P := UniqueRawUtf8(input);
    st.Len := length(input);
  end;

begin
  FillCharFast(ctx, SizeOf(ctx), 0);
  ctx.ResetZero;
  try
    // vary the split across both the headers and body (and the next message)
    for split := 0 to length(HEAD + BODY + NEXT) do
    begin
      Init(HEAD + BODY + NEXT, true);
      extra := st.Len - split;
      st.Len := split;
      if not ctx.ProcessRead(st, false) then
      begin
        inc(st.Len, extra);
        extra := 0;
        Check(ctx.ProcessRead(st, false), 'fragmented headers');
      end;
      if not Check(ctx.State = hrsGetBodyContentLengthFirst, 'body state') then
        continue;
      ctx.ParseHeaderFinalize;
      CheckEqual(ctx.ContentLength, length(BODY));
      CheckEqual(ctx.HeaderGetValue('CONTENT-ENCODING'), 'gzip');
      if not ctx.ProcessRead(st, false) then
      begin
        inc(st.Len, extra);
        extra := 0;
        Check(ctx.ProcessRead(st, false), 'fragmented body');
      end;
      CheckEqual(RawUtf8(ctx.Content), BODY, 'opaque bytes');
      inc(st.Len, extra);
      CheckEqual(st.Len, length(NEXT), 'next message length');
      if st.Len = length(NEXT) then
        CheckEqual(CompareBuf(NEXT, st.P, st.Len), 0, 'next message bytes');
      Check(ctx.State = hrsWaitProcessing);
    end;
    for i := 0 to high(BAD) do
    begin
      Init(FIRST + BAD[i] + #13#10, true);
      Check(ctx.ProcessRead(st, false), 'reject header');
      Check(ctx.State = hrsErrorRejected, 'invalid framing');
    end;
    Init(FIRST + 'cOnTeNt-LeNgTh:'#9' 0007 '#9#13#10#13#10, true);
    Check(ctx.ProcessRead(st, false));
    CheckEqual(ctx.ContentLength, 7, 'case and OWS');
    Init(FIRST + 'Content-Length: 0'#13#10#13#10 + NEXT, true);
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing));
    ctx.ParseHeaderFinalize;
    CheckEqual(st.Len, length(NEXT));
    Init(FIRST + 'Content-Length: 9223372036854775807'#13#10#13#10 + BODY, true);
    Check(ctx.ProcessRead(st, false));
    CheckEqual(ctx.ContentLength, High(Int64), 'large declared body');
    ctx.ParseHeaderFinalize;
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsErrorPayloadTooLarge),
      'large declared body cannot be allocated in memory');
    Check(ctx.Content = '');
    Init('HTTP/1.1 206 Partial Content'#13#10'Content-Length: 7'#13#10 +
      'Content-Encoding: br'#13#10#13#10 + BODY + NEXT, true);
    Check(ctx.ProcessRead(st, false));
    Check(ctx.ParseResponse(status));
    CheckEqual(status, HTTP_PARTIALCONTENT);
    ctx.ParseHeaderFinalize;
    CheckEqual(ctx.HeaderGetValue('CONTENT-ENCODING'), 'br');
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing));
    CheckEqual(RawUtf8(ctx.Content), BODY);
    CheckEqual(st.Len, length(NEXT));
    Init(FIRST + 'Transfer-Encoding:'#9'ChUnKeD'#13#10#13#10 +
      '3;ext=ok'#13#10'abc'#13#10'0'#13#10'X-End: yes'#13#10#13#10 + NEXT, true);
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsGetBodyChunkedHexFirst));
    ctx.ParseHeaderFinalize;
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing),
      'chunked body complete');
    CheckEqual(RawUtf8(ctx.Content), 'abc', 'decoded chunk payload');
    CheckEqual(st.Len, length(NEXT), 'chunk trailers and pipelined suffix');
    if st.Len = length(NEXT) then
      CheckEqual(CompareBuf(NEXT, st.P, st.Len), 0);
    // An overflowing hexadecimal size must exceed the chunk limit.
    Init(FIRST + 'Transfer-Encoding: chunked'#13#10#13#10 +
      '100000000'#13#10, true);
    Check(ctx.ProcessRead(st, false));
    ctx.ParseHeaderFinalize;
    Check(ctx.ProcessRead(st, false), 'oversized chunk');
    Check(ctx.State = hrsErrorPayloadTooLarge, 'chunk size overflow');
    // normal memory and stream paths receive the same bytes and suffix
    Init(FIRST + 'Content-Length: 7'#13#10#13#10 + BODY + NEXT, false);
    Check(ctx.ProcessRead(st, false));
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing));
    CheckEqual(RawUtf8(ctx.Content), BODY);
    CheckEqual(st.Len, length(NEXT));
    Init(FIRST + 'Content-Length: 7'#13#10#13#10 + BODY + NEXT, false);
    Check(ctx.ProcessRead(st, false));
    stream := TMemoryStream.Create;
    try
      ctx.ContentStream := stream;
      Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing));
      CheckEqual(stream.Size, length(BODY));
      if stream.Size = length(BODY) then
        CheckEqual(CompareBuf(BODY, stream.Memory, length(BODY)), 0);
      CheckEqual(st.Len, length(NEXT));
    finally
      ctx.ContentStream := nil;
      stream.Free;
    end;
  finally
    ctx.Reset;
  end;
end;

type
  THttpInputStreamTest = class
  public
    Pipe: TAsyncPipeStream; // borrowed by HTTP
    Writer: TConnectionAsyncHandle;
    Ready, Done: TSynEvent;
    Terminal: TOnHttpClientState;
    constructor Create;
    destructor Destroy; override;
    function Install(Connection: THttpAsyncConnection): boolean;
    function Early(Ctxt: THttpServerRequestAbstract): cardinal;
    function Request(Ctxt: THttpServerRequestAbstract): cardinal;
    function ClientState(Sender: TObject; State: TOnHttpClientState;
      Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
  end;

constructor THttpInputStreamTest.Create;
begin
  inherited Create;
  Ready := TSynEvent.Create;
  Done := TSynEvent.Create;
end;

destructor THttpInputStreamTest.Destroy;
begin
  Pipe.Free;
  Done.Free;
  Ready.Free;
  inherited Destroy;
end;

function THttpInputStreamTest.Install(Connection: THttpAsyncConnection): boolean;
begin
  result := false;
  if Pipe <> nil then
    exit;
  Writer := Connection.Handle;
  Pipe := TAsyncPipeStream.Create(Connection.Owner, 0, Writer, 512);
  result := Connection.SetInStream(Pipe, [hosNonBlocking]);
  if result then
    Ready.SetEvent;
end;

function THttpInputStreamTest.Early(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := 0;
  if Ctxt.Url = '/pipe' then
    if not Install(Ctxt.Connection as THttpAsyncConnection) then
      result := HTTP_SERVERERROR;
end;

function THttpInputStreamTest.Request(Ctxt: THttpServerRequestAbstract): cardinal;
var
  c: THttpAsyncConnection;
begin
  c := Ctxt.Connection as THttpAsyncConnection;
  if (c.Http.ContentStream <> nil) or
     (c.Http.ContentStreamOptions <> []) then
  begin
    result := HTTP_SERVERERROR; // input must be detached before the response
    exit;
  end;
  Ctxt.OutContent := Ctxt.Url;
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

function THttpInputStreamTest.ClientState(Sender: TObject; State: TOnHttpClientState;
  Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
begin
  result := soContinue;
  if State = hcsHeadersReceived then
  begin
    if not Install(Connection) then
      result := soClose;
  end
  else if State in [hcsFinished, hcsFailed] then
  begin
    Terminal := State;
    Done.SetEvent;
    result := soClose;
  end;
end;

procedure TNetworkProtocols.DoHttpAsyncInputStream(Sender: TObject);
const
  FIRST = 'POST /pipe HTTP/1.1'#13#10'Host: localhost'#13#10;
  NEXT = 'GET /after HTTP/1.1'#13#10'Host: localhost'#13#10#13#10;
  SMALL = 'ab'#0'cdef';
var
  env: THttpInputStreamTest;
  srv: THttpAsyncServer;
  raw: THttpSocket;
  other: THttpClientSocket;
  origin: TCrtSocket;
  peer: TNetSocket;
  addr: TNetAddr;
  uri: TUri;
  mode: integer;
  body, frame, reply: RawUtf8;
  request: RawByteString;

  procedure CheckParser(chunked: boolean);
  var
    ctx: THttpRequestContext;
    st: TProcessParseLine;
    pipe: TAsyncPipeStream;
    input, data: RawUtf8;
    saved: PUtf8Char;
    remaining: PtrInt;
  begin
    FillCharFast(ctx, SizeOf(ctx), 0);
    ctx.ResetZero;
    pipe := TAsyncPipeStream.Create(nil, 0, 0, 4);
    try
      ctx.State := hrsGetCommand;
      if chunked then
        input := FIRST + 'Transfer-Encoding: chunked'#13#10#13#10'7'#13#10 +
          SMALL + #13#10'0'#13#10'X-End: yes'#13#10#13#10 + NEXT
      else
        input := FIRST + 'Content-Length: 7'#13#10#13#10 + SMALL + NEXT;
      st.P := UniqueRawUtf8(input);
      st.Len := length(input);
      if not Check(ctx.ProcessRead(st, false), 'stream headers') then
        exit;
      ctx.ParseHeaderFinalize;
      ctx.ContentStream := pipe;
      ctx.ContentStreamOptions := [hosNonBlocking];
      if not Check(not ctx.ProcessRead(st, false) and
                   (ctx.State = hrsGetBodyStreamWait), 'stream wait state') then
        exit;
      Check(CompareBuf('def', st.P, 3) = 0, 'only accepted bytes removed');
      saved := st.P;
      remaining := st.Len;
      Check(not ctx.ProcessRead(st, false) and (ctx.State = hrsGetBodyStreamWait));
      Check((st.P = saved) and (st.Len = remaining), 'zero write retains input');
      SetLength(data, length(SMALL));
      if not CheckEqual(pipe.Read(data[1], 4), 4, 'drain before resume') then
        exit;
      Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing));
      CheckEqual(pipe.Read(data[5], 3), 3);
      CheckEqual(data, SMALL, 'HTTP body bytes');
      CheckEqual(st.Len, length(NEXT), 'pipelined suffix length');
      if st.Len = length(NEXT) then
        CheckEqual(CompareBuf(NEXT, st.P, st.Len), 0, 'pipelined suffix bytes');
      ctx.ContentInputDone;
      Check((ctx.ContentStream = nil) and (ctx.ContentStreamOptions = []));
    finally
      ctx.Reset;
      pipe.Free;
    end;
  end;

  function WaitPaused: boolean;
  var
    c: THttpAsyncConnection;
    deadline: Int64;
    paused: boolean;
  begin
    result := false;
    if not Check(env.Ready.WaitFor(5000), 'input stream installed') then
      exit;
    deadline := GetTickCount64 + 5000;
    repeat
      paused := false;
      c := THttpAsyncConnection(srv.Async.ConnectionFindAndWaitLock(env.Writer, false, 50));
      if c <> nil then
        try
          paused := c.Http.State = hrsGetBodyStreamWait;
        finally
          c.UnLock(false);
        end;
      if paused then
        break;
      SleepHiRes(1);
    until GetTickCount64 >= deadline;
    result := Check(paused, 'HTTP reader suspended on stream readiness');
  end;

  function Drain: boolean;
  var
    received: RawUtf8;
    pos, n: integer;
    deadline: Int64;
  begin
    SetLength(received, length(body));
    pos := 0;
    deadline := GetTickCount64 + 5000;
    repeat
      n := env.Pipe.Read(received[pos + 1], length(body) - pos);
      if n < 0 then
        break;
      inc(pos, n);
      if n = 0 then
        SleepHiRes(1);
    until (pos = length(body)) or (GetTickCount64 >= deadline);
    result := CheckEqual(pos, length(body), 'body resumed without another peer send');
    if result then
      result := CheckEqual(received, body, 'received body bytes');
  end;

  procedure ReadReply(const expected: RawUtf8);
  var
    line: RawUtf8;
  begin
    raw.SockRecvLn(line);
    if Check(PosEx(' 200 ', line) > 0) and Check(raw.GetHeader(true)) then
    begin
      raw.GetBody;
      CheckEqual(raw.Http.Content, expected);
    end;
  end;

begin
  CheckParser(false);
  CheckParser(true);
  body := RandomIdentifier(4095) + #0;
  // fixed/chunked request, fixed/chunked response, then aborted response sink
  for mode := 0 to 4 do
  begin
    env := THttpInputStreamTest.Create;
    srv := nil;
    raw := nil;
    other := nil;
    origin := nil;
    peer := nil;
    try
      srv := THttpAsyncServer.Create('127.0.0.1:0', nil, nil, 'inputstream', 2);
      srv.OnEarlyRequest := env.Early;
      srv.OnRequest := env.Request;
      srv.WaitStarted;
      if (mode and 1) = 0 then
        frame := 'Content-Length: 4096'#13#10#13#10 + body
      else
        frame := 'Transfer-Encoding: chunked'#13#10#13#10'1000'#13#10 +
          body + #13#10'0'#13#10'X-End: yes'#13#10#13#10;
      if mode < 2 then
      begin
        raw := THttpSocket.Open('127.0.0.1', srv.Async.Server.Port, nlTcp, 5000);
        if not Check(raw <> nil) then
          exit;
        raw.CreateSockIn;
        raw.SndLow(FIRST + frame + NEXT);
        if not WaitPaused then
          exit;
        other := THttpClientSocket.Open('127.0.0.1', srv.Async.Server.Port);
        if not Check(other <> nil) then
          exit;
        CheckEqual(other.Get('/parallel', 5000), HTTP_SUCCESS);
        CheckEqual(other.Content, '/parallel');
        if not Drain then
          exit;
        ReadReply('/pipe');
        ReadReply('/after');
      end
      else
      begin
        origin := TCrtSocket.Bind('127.0.0.1:0');
        if not Check(origin <> nil) or
           not Check(uri.From('http://127.0.0.1:' + origin.Port + '/x')) or
           not Check(srv.Clients.StartRequest(env, uri, 'GET', '', '', nil,
             env.ClientState) = nrOk) or
           not Check(neRead in origin.Sock.WaitFor(5000, [neRead])) or
           not Check(origin.Sock.Accept(peer, addr, false) = nrOk) or
           not Check(peer.RecvWait(5000, request) = nrOk) then
          exit;
        reply := 'HTTP/1.1 200 OK'#13#10 + frame;
        if not Check(peer.SendAll(pointer(reply), length(reply)) = nrOk) or
           not WaitPaused then
          exit;
        if mode = 4 then
          env.Pipe.Abort // a negative Write() must fail through normal HTTP state
        else
        begin
          if mode = 3 then // complete response followed by EOF while paused
          begin
            peer.ShutdownAndClose(true);
            peer := nil;
          end;
          if not Drain then
            exit;
        end;
        if not Check(env.Done.WaitFor(5000), 'async client completion') then
          exit;
        if mode = 4 then
          Check(env.Terminal = hcsFailed, 'aborted sink failed')
        else
          Check(env.Terminal = hcsFinished, 'streamed response completed');
      end;
    finally
      if peer <> nil then
        peer.ShutdownAndClose(true);
      origin.Free;
      other.Free;
      raw.Free;
      if srv <> nil then
      begin
        srv.Shutdown;
        srv.Async.Shutdown; // no callbacks can access the borrowed pipe now
        if env.Pipe <> nil then
          env.Pipe.Abort; // notification owner is still alive
        srv.Free;
      end;
      env.Free;
    end;
  end;
end;

procedure TNetworkProtocols.DoHttpChunkTrailers(Sender: TObject);
const
  FIRST = 'POST /first HTTP/1.1'#13#10'Host: localhost'#13#10 +
          'Transfer-Encoding: chunked'#13#10#13#10'3'#13#10'abc';
  LAST = #13#10'0'#13#10;
  SECOND = 'GET /second HTTP/1.1'#13#10'Host: localhost'#13#10#13#10;
  FIELD = 'X-One: 1'#13#10;
  SERVERS: array[0..2] of THttpServerSocketGenericClass =
    (THttpServer, THttpAsyncServer, THttpAsyncServer);
var
  ctx: THttpRequestContext;
  st: TProcessParseLine;
  srv: THttpServerSocketGeneric;
  sock: THttpSocket;
  mode, sample, reply: integer;
  options: THttpServerOptions;
  input, line, expected: RawUtf8;
begin
  FillCharFast(ctx, SizeOf(ctx), 0);
  ctx.ResetZero;
  ctx.State := hrsGetCommand;
  input := FIRST + LAST + FIELD + #13#10 + SECOND;
  st.P := UniqueRawUtf8(input); // ProcessRead replaces each consumed CR in place.
  st.Len := length(input) - length(SECOND) - 1;
  Check(ctx.ProcessRead(st, false) and (ctx.State = hrsGetBodyChunkedHexFirst),
    'trailer headers');
  if Check(not ctx.ProcessRead(st, false) and
           (ctx.State = hrsGetBodyChunkedDataLastLine) and (st.Len = 1),
           'trailer waits for LF') then
  begin
    inc(st.Len, length(SECOND) + 1);
    Check(ctx.ProcessRead(st, false) and (ctx.State = hrsWaitProcessing),
      'trailer complete');
    CheckEqual(CompareBuf(SECOND, st.P, st.Len), 0, 'trailer remainder');
    ctx.ParseHeaderFinalize;
    Check(not ctx.HeaderHasValue('X-ONE:'), 'trailer not in headers');
  end;
  for mode := 0 to high(SERVERS) do
  begin
    options := [];
    if mode = 2 then
      include(options, hsoEnablePipelining);
    srv := SERVERS[mode].Create('19281', nil, nil, 'trailers', 2, 30000, options);
    try
      srv.OnRequest := DoExpectRequest;
      srv.WaitStarted(10);
      for sample := 0 to 5 do
      begin
        if (mode = 2) and (sample <> 2) then
          continue;
        input := FIRST + LAST;
        case sample of
          1: input := input + FIELD;
          2: input := input + FIELD + 'X-Two: 2'#13#10;
          3: input := FIRST + 'bad' + LAST;
          4, 5:
            begin
              line := 'X: ' + RawUtf8OfChar('a', MaxHttpHeaderLineSize div 2 - 5);
              input := input + line + #13#10 + line;
              if sample = 5 then
                input := input + 'a';
              input := input + #13#10;
            end;
        end;
        input := input + #13#10;
        if mode = 2 then
          input := input + SECOND;
        sock := THttpSocket.Open('127.0.0.1', srv.SockPort, nlTcp, 2000);
        try
          sock.CreateSockIn;
          sock.SndLow(input);
          for reply := 1 to 2 do
          begin
            if reply = 1 then
              expected := Make(['ok 3 ', CardinalToHexShort(crc32cHash('abc'))])
            else
              expected := 'ok 0 00000000';
            if sample = 3 then
              expected := '400'
            else if sample = 5 then
              expected := '413';
            try
              if (reply = 2) and (mode <> 2) then
                sock.SndLow(SECOND);
              sock.SockRecvLn(line);
              line := copy(line, 10, 3);
              if (line = '200') and sock.GetHeader then
              begin
                sock.GetBody;
                line := sock.Http.Content;
              end;
            except
              on E: ENetSock do
                line := StringToUtf8(E.Message);
            end;
            if not CheckUtf8(line = expected, 'trailer reply %/%/%: % <> %',
                [mode, sample, reply, line, expected]) or (sample in [3, 5]) then
              break;
          end;
        finally
          sock.Free;
        end;
      end;
    finally
      srv.Free;
    end;
  end;
end;

procedure TNetworkProtocols.DoHttpBodyDownload(Sender: TObject);
var
  srv: THttpServerSocketGeneric;
  clt: THttpClientSocket;
  raw: TCrtSocket;
  fam, status, prev, n, endsec: cardinal;
  body8mb: RawByteString;
  mp, ok, hosthead, mpct, mptext, mptrunc, cmd: RawUtf8;
  keepfile: TFileName;
  mpa: TMultiPartDynArray;
  mps: THttpMultiPartStream;
  mpssize: Int64;
begin
  TSynLog.Family.ExceptionIgnore.Add(EWriteError);
  try
    body8mb := RandomWinAnsi(8 shl 20); // 8MB of data, way above any socket buf
    CheckEqual(length(body8mb), 8 shl 20);
    mptext := RandomIdentifier(20000);  // 20000 bytes of content
    CheckEqual(length(mptext), 20000);
    Check(MultiPartFormDataAddField('field', mptext, mpa), 'mp add');
    Check(MultiPartFormDataEncode(mpa, mpct, mp), 'mp encode');
    for fam := 0 to 1 do
    begin
      // validate both socket server families with the very same steps
      if fam = 0 then
        srv := THttpServer.Create('8891', nil, nil, 'bodydl', 2)
      else
        srv := THttpAsyncServer.Create('8892', nil, nil, 'bodydl', 2);
      try
        Join(['Host: 127.0.0.1:', srv.SockPort], hosthead);
        srv.OnBodyDownload := DoBodyDownload;
        srv.OnRequest := DoBodyRequest;
        srv.RegisterCompress(CompressGZip); // detect Content-Encoding: gzip
        srv.WaitStarted(10);
        if fam <> 0 then
          THttpAsyncServer(srv).Async.ConnectionClass := THttpBodyDownloadConnection;
        clt := THttpClientSocket.Open('127.0.0.1', srv.SockPort);
        try
          // spool a huge 8MB body into a temporary file
          prev := bodystreamed;
          bodytype := 'application/dummy';
          bodyhash := crc32cHash(body8mb);
          Make(['ok ', CardinalToHexShort(bodyhash)], ok);
          status := clt.Post('/big', body8mb, bodytype);
          CheckEqual(status, HTTP_SUCCESS, 'big status');
          CheckEqual(clt.Content, ok, 'big resp');
          CheckEqual(bodystreamed, prev + 1, 'big streamed');
          CheckEqual(bodyeventlen, length(body8mb), 'big event len');
          // the spool file should be deleted just after the request processing
          WaitDeleted(bodyfile, 'big file deletion');
          // in-memory fallback when the event returns nil - the next /del
          // request on this connection checks that the previous body was freed
          if fam = 0 then
            status := clt.Post('/mem', body8mb, bodytype)
          else
            status := clt.Post('/mem', body8mb, bodytype, {keepalive=}30000);
          CheckEqual(status, HTTP_SUCCESS, 'mem status');
          CheckEqual(clt.Content, ok, 'mem resp');
          CheckEqual(bodystreamed, prev + 1, 'mem not streamed');
          // a TFileStreamEventuallyDelete spool removes its own file, so the
          // server does not set rfContentFileNameNeedDelete for it
          prev := bodystreamed;
          status := clt.Post('/del', body8mb, bodytype);
          CheckEqual(status, HTTP_SUCCESS, 'del status');
          CheckEqual(clt.Content, ok, 'del resp');
          CheckEqual(bodystreamed, prev + 1, 'del streamed');
          WaitDeleted(bodyfile, 'del');
          // with DeleteFileOnDestroy=false, the spool file should survive the
          // request - neither the stream nor the server should remove it
          prev := bodystreamed;
          status := clt.Post('/keep', body8mb, bodytype);
          CheckEqual(status, HTTP_SUCCESS, 'keep status');
          CheckEqual(clt.Content, ok, 'keep resp');
          CheckEqual(bodystreamed, prev + 1, 'keep streamed');
          keepfile := bodyfile; // checked after srv.Free below
          // a stream which is not a file has no InContent name at all: it is
          // only reachable from the request as InContentStream
          prev := bodystreamed;
          status := clt.Post('/ram', body8mb, bodytype);
          CheckEqual(status, HTTP_SUCCESS, 'ram status');
          CheckEqual(clt.Content, ok, 'ram resp');
          CheckEqual(bodystreamed, prev + 1, 'ram streamed');
          // a TPipeStream body: 8MB through a 64KB pipe, i.e. the server does
          // block on Write() until the consumer thread drains it (this needs
          // the TSynEvent.WaitFor fix of #543 to be reliable)
          prev := bodystreamed;
          status := clt.Post('/pipe', body8mb, bodytype);
          CheckUtf8(status = HTTP_SUCCESS,
            'pipe status: fam=% status=% context=%',
            [fam, status, clt.RequestContext]);
          CheckEqual(clt.Content, ok, 'pipe resp');
          CheckEqual(bodystreamed, prev + 1, 'pipe streamed');
          // a spooled JSON body should keep its Content-Type: in InHeaders
          // (this is the single content type not stored as header text)
          bodytype := JSON_CONTENT_TYPE;
          bodyhash := crc32cHash(mptext);
          status := clt.Post('/big', mptext, bodytype);
          CheckEqual(status, HTTP_SUCCESS, 'json status');
          CheckEqual(clt.Content,
            Make(['ok ', CardinalToHexShort(bodyhash)]), 'json resp');
          WaitDeleted(bodyfile, 'json');
          // decode a multipart body directly from the spooled file
          bodytype := mpct;
          bodyhash := crc32cHash(mptext);
          status := clt.Post('/mp', mp, mpct);
          CheckEqual(status, HTTP_SUCCESS, 'mp status');
          CheckEqual(clt.Content,
            Make(['ok ', CardinalToHexShort(bodyhash)]), 'mp resp');
          WaitDeleted(bodyfile, 'mp');
          // two THttpMultiPartStream POST over the same keep-alive connection:
          // the client should send exactly Content-Length bytes, so that no
          // duplicated closing boundary is left on the socket, to be parsed
          // by the server as an invalid next request line - see #565
          mps := THttpMultiPartStream.Create;
          try
            mps.AddContent('field', mptext);
            mps.Flush; // explicit call before Post(), as documented
            mpssize := mps.Size;
            Check(mpssize > length(mptext), 'mps flushed');
            bodytype := mps.MultipartContentType;
            for n := 1 to 2 do
            begin
              status := clt.Post('/mp', mps, bodytype, {keepalive=}30000);
              CheckEqual(status, HTTP_SUCCESS, 'mps status');
              CheckEqual(clt.Content,
                Make(['ok ', CardinalToHexShort(bodyhash)]), 'mps resp');
              CheckEqual(mps.Size, mpssize, 'mps size unchanged');
              CheckEqual(mps.Position, mpssize, 'mps sent whole body');
              if n = 2 then // the first POST reopens the previously closed socket
                CheckUtf8(PosEx('DoRetry', clt.RequestContext) = 0,
                  'mps keep-alive %', [clt.RequestContext]);
              WaitDeleted(bodyfile, 'mps');
            end;
          finally
            mps.Free;
          end;
          // a stream which was never explicitly flushed should work as well,
          // since the client rewinds (and therefore flushes) it before the
          // Content-Length: header is computed from its Size
          mps := THttpMultiPartStream.Create;
          try
            mps.AddContent('field', mptext);
            CheckEqual(mps.Size, 0, 'mps2 not flushed yet');
            bodytype := mps.MultipartContentType;
            status := clt.Post('/mp', mps, bodytype, {keepalive=}30000);
            CheckEqual(status, HTTP_SUCCESS, 'mps2 status');
            CheckEqual(clt.Content,
              Make(['ok ', CardinalToHexShort(bodyhash)]), 'mps2 resp');
            CheckEqual(mps.Size, mpssize, 'mps2 flushed once');
            CheckEqual(mps.Position, mpssize, 'mps2 sent whole body');
            WaitDeleted(bodyfile, 'mps2');
          finally
            mps.Free;
          end;
          // spool a chunked body, i.e. with no Content-Length
          bodytype := 'application/dummy';
          bodyhash := crc32cHash(mptext);
          raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
          try
            raw.CreateSockIn; // needed for proper SockRecvLn() below
            raw.SockSend('POST /big HTTP/1.1');
            raw.SockSend(hosthead);
            raw.SockSend('Transfer-Encoding: chunked');
            raw.SockSend('Content-Type: application/dummy');
            raw.SockSend('Connection: close');
            raw.SockSendCRLF; // void line: end of headers
            raw.SockSend('4e20'); // = length(mptext) as an hexadecimal chunk
            raw.SockSend(mptext);
            raw.SockSend('0');
            raw.SockSendCRLF; // final void line
            raw.SockSendFlush;
            raw.SockRecvLn(cmd);
            CheckUtf8(PosEx(' 200 ', cmd) > 0, 'chunked %', [cmd]);
          finally
            raw.Free;
          end;
          CheckEqual(bodyeventlen, -1, 'chunked event len');
          WaitDeleted(bodyfile, 'chunked');
          // an in-memory chunked body, sent as several chunks: the Content
          // buffer is reallocated then appended for each chunk
          prev := bodystreamed;
          raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
          try
            raw.CreateSockIn; // needed for proper SockRecvLn() below
            raw.SockSend('POST /mem HTTP/1.1');
            raw.SockSend(hosthead);
            raw.SockSend('Transfer-Encoding: chunked');
            raw.SockSend('Content-Type: application/dummy');
            raw.SockSend('Connection: close');
            raw.SockSendCRLF; // void line: end of headers
            n := 1;
            repeat // send mptext as 4 chunks of 5000 = $1388 bytes each
              raw.SockSend('1388');
              raw.SockSendFlush; // force sockets sending
              raw.SockSend(copy(mptext, n, 5000));
              inc(n, 5000);
            until PtrInt(n) > length(mptext);
            raw.SockSend('0');
            raw.SockSendCRLF; // final void line
            raw.SockSendFlush;
            cmd := '';
            raw.SockRecvLn(cmd);
            CheckUtf8(PosEx(' 200 ', cmd) > 0, 'chunked mem %', [cmd]);
          finally
            raw.Free;
          end;
          CheckEqual(bodystreamed, prev, 'chunked mem not streamed');
        finally
          clt.Free;
        end;
        // a compressed body can not be streamed -> rejected as 415 (before any
        // body byte is sent, so use a raw socket and no actual body here)
        raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
        try
          raw.CreateSockIn; // needed for proper SockRecvLn() below
          raw.SockSend('POST /big HTTP/1.1');
          raw.SockSend(hosthead);
          raw.SockSend('Content-Length: 100000');
          raw.SockSend('Content-Type: application/dummy');
          raw.SockSend('Content-Encoding: gzip');
          raw.SockSendCRLF; // void line: end of headers
          raw.SockSendFlush;
          cmd := '';
          raw.SockRecvLn(cmd);
          CheckUtf8(PosEx(' 415 ', cmd) > 0, '415 %', [cmd]);
          status := 0;
          repeat
            cmd := '';
            raw.SockRecvLn(cmd);
            if cmd = 'Accept-Encoding: identity' then
              inc(status);
          until cmd = ''; // end of input headers
          CheckEqual(status, 1, '415 identity');
        finally
          raw.Free;
        end;
        // simulate a full disk while spooling: EStreamError -> 507 + close
        prev := bodystreamed;
        raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
        try
          raw.CreateSockIn; // needed for proper SockRecvLn() below
          raw.SockSend('POST /fail HTTP/1.1');
          raw.SockSend(hosthead);
          raw.SockSend('Content-Length: 200000');
          raw.SockSend('Content-Type: application/dummy');
          raw.SockSendCRLF; // void line: end of headers
          raw.SockSendFlush; // SndLow() will bypass the buffer and send all
          cmd := '';
          try
            for status := 1 to 10 do
              raw.SndLow(mptext); // direct send announced all 200000 bytes
            // both the send and the response read may fail with a connection
            // reset, since the server closes as soon as the write did fail
            if fam = 0 then
              // the blocking server reads the whole body before the failing
              // write, so it usually could send back its 507 response
              raw.SockRecvLn(cmd);
          except
            on ENetSock do
              cmd := ''; // the reset did win the race: nothing to check
          end;
          if cmd <> '' then
            CheckUtf8(PosEx(' 507 ', cmd) > 0, 'enospc %', [cmd]);
        finally
          raw.Free;
        end;
        endsec := GetTickSec + 5;
        while (bodystreamed = prev) and
              (GetTickSec < endsec) do
          SleepHiRes(5); // the event fires in a server thread
        CheckEqual(bodystreamed, prev + 1, 'enospc streamed');
        // a chunked body over MaximumAllowedContentLength should get a 413
        // on both families (its cumulated size is only known while receiving)
        // - first check the exact boundary: 2 x 20000 bytes = 40000, so a
        // 39999 limit should reject it, and a 40000 limit should accept it
        bodyhash := crc32cHash(mptext, crc32cHash(mptext)); // the two chunks
        for status := 0 to 1 do
        begin
          srv.MaximumAllowedContentLength := 39999 + status;
          raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
          try
            raw.CreateSockIn; // needed for proper SockRecvLn() below
            raw.SndLow('POST /bi'); // validate partial command cmd
            SleepHiRes(5);          // ensure server state machine is triggered
            raw.SockSend('g HTTP/1.1');
            raw.SockSend(hosthead);
            raw.SockSendFlush; // validate partial headers server handling
            raw.SockSend('Transfer-Encoding: chunked');
            raw.SockSend('Content-Type: application/dummy'#13#10); // last header
            raw.SockSend('4e20');
            raw.SockSendFlush; // validate server state machine
            raw.SockSend(mptext);
            raw.SockSend('4e20');
            raw.SockSend(mptext);
            raw.SockSend('0');
            raw.SockSendCRLF; // final void line
            cmd := '';
            try
              raw.SockSendFlush;
              raw.SockRecvLn(cmd);
            except
              on ENetSock do
                cmd := ''; // rejected and closed before we did send it all
            end;
            if status = 0 then
            begin
              if cmd <> '' then
                CheckUtf8(PosEx(' 413 ', cmd) > 0, 'chunked limit %', [cmd]);
            end
            else
              CheckUtf8(PosEx(' 200 ', cmd) > 0, 'chunked in limit %', [cmd]);
          finally
            raw.Free;
          end;
          if status <> 0 then
            WaitDeleted(bodyfile, 'chunked limit');
        end;
        // the same limit should apply to a chunked body buffered in memory,
        // i.e. when OnBodyDownload returns nil (/mem) or is not set at all:
        // ContentMaxSize was only set for a stream, so the body grew up to
        // MaxHttpInMemSize whatever MaximumAllowedContentLength said
        bodytype := 'application/dummy';
        for n := 0 to 3 do
        begin
          if n = 2 then
            srv.OnBodyDownload := nil; // no event at all
          status := n and 1; // 0 = 39999 = over the limit, 1 = 40000 = within
          srv.MaximumAllowedContentLength := 39999 + status;
          raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
          try
            raw.CreateSockIn; // needed for proper SockRecvLn() below
            raw.SockSend('POST /mem HTTP/1.1');
            raw.SockSend(hosthead);
            raw.SockSend('Transfer-Encoding: chunked');
            raw.SockSend('Content-Type: application/dummy'#13#10); // last header
            raw.SockSend('4e20');
            raw.SockSend(mptext);
            raw.SockSend('4e20');
            raw.SockSend(mptext);
            raw.SockSend('0');
            raw.SockSendCRLF; // final void line
            cmd := '';
            try
              raw.SockSendFlush;
              raw.SockRecvLn(cmd);
            except
              on ENetSock do
                cmd := ''; // rejected and closed before we did send it all
            end;
            if status = 0 then
            begin
              // without the limit, the body was accepted and answered 200
              CheckUtf8(PosEx(' 200 ', cmd) = 0, 'mem chunked limit % %', [n, cmd]);
              if cmd <> '' then
                CheckUtf8(PosEx(' 413 ', cmd) > 0, 'mem chunked 413 % %', [n, cmd]);
            end
            else
              CheckUtf8(PosEx(' 200 ', cmd) > 0, 'mem chunked in limit % %', [n, cmd]);
          finally
            raw.Free;
          end;
        end;
        srv.OnBodyDownload := DoBodyDownload;
        srv.MaximumAllowedContentLength := 100000;
        raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
        try
          raw.CreateSockIn; // needed for proper SockRecvLn() below
          raw.SockSend('POST /big HTTP/1.1');
          raw.SockSend(hosthead);
          raw.SockSend('Transfer-Encoding: chunked');
          raw.SockSend('Content-Type: application/dummy');
          raw.SockSendCRLF; // void line: end of headers
          for status := 1 to 6 do // 6 x 20000 = 120000 > 100000
          begin
            raw.SockSend('4e20');
            raw.SockSend(mptext);
          end;
          raw.SockSend(['0']);
          raw.SockSendCRLF; // final void line
          cmd := '';
          try
            raw.SockSendFlush; // as above: the server may reject and close
            raw.SockRecvLn(cmd);
          except
            on ENetSock do
              cmd := '';
          end;
          if cmd <> '' then
            CheckUtf8(PosEx(' 413 ', cmd) > 0, 'chunked 413 %', [cmd]);
        finally
          raw.Free;
          srv.MaximumAllowedContentLength := 0; // restore no limit
        end;
        // the server must still serve further requests after those rejections,
        // with no stale body state left from the aborted requests (e.g. on a
        // recycled THttpAsyncServer connection instance)
        bodytype := 'application/dummy';
        for status := 1 to 3 do
        begin
          clt := THttpClientSocket.Open('127.0.0.1', srv.SockPort);
          try
            mptrunc := copy(mptext, 1, status * 5000);
            bodyhash := crc32cHash(mptrunc);
            CheckEqual(clt.Post('/big', mptrunc, bodytype),
              HTTP_SUCCESS, 'alive after reject');
            CheckEqual(clt.Content, Make(['ok ', CardinalToHexShort(bodyhash)]),
              'resp after reject');
            WaitDeleted(bodyfile, 'after reject');
          finally
            clt.Free;
          end;
        end;
        // on abort, the server should delete the truncated spool file
        prev := bodystreamed;
        raw := TCrtSocket.Open('127.0.0.1', srv.SockPort);
        try
          raw.SockSend('POST /big HTTP/1.1');
          raw.SockSend(hosthead);
          raw.SockSend('Content-Length: 100000');
          raw.SockSend('Content-Type: application/dummy');
          raw.SockSendCRLF; // void line: end of headers
          raw.SockSendFlush;
          raw.SndLow('truncated body in its own packet');
          endsec := GetTickSec + 5;
          while (bodystreamed = prev) and
                (GetTickSec < endsec) do
            SleepHiRes(5); // wait until OnBodyDownload created the spool file
          CheckEqual(bodystreamed, prev + 1, 'abort streamed');
        finally
          raw.Free; // close the socket in the middle of the body
        end;
      finally
        srv.Free;
      end;
      // the server shutdown should have deleted the truncated spool file
      // (maybe with a delay on THttpAsyncServer due to its connections GC)
      WaitDeleted(bodyfile, 'abort');
      // by now, the /keep spool file should still be there, untouched
      Check(FileExists(keepfile), 'keep kept');
      Check(DeleteFile(keepfile), 'keep deleted');
    end;
  finally
    TSynLog.Family.ExceptionIgnore.Remove(EWriteError);
  end;
end;

function TNetworkProtocols.DoProxyOriginRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
begin
  // a minimal origin server, publishing resources with their own validator
  if IsHead(Ctxt.Method) then
    LockedInc32(@proxyhead)
  else
    LockedInc32(@proxyget);
  result := HTTP_SUCCESS;
  Ctxt.OutContentType := BINARY_CONTENT_TYPE;
  if Ctxt.Url = '/files/small.txt' then
  begin
    Ctxt.OutContent := proxysmall;
    Ctxt.OutCustomHeaders := 'Last-Modified: Wed, 21 Oct 2015 07:28:00 GMT';
  end
  else if Ctxt.Url = '/files/big.bin' then
  begin
    Ctxt.OutContent := proxybig;
    Ctxt.OutCustomHeaders := 'ETag: "big-1"';
  end
  else if Ctxt.Url = '/files/fresh.txt' then
  begin
    Ctxt.OutContent := proxyfresh;
    Ctxt.OutCustomHeaders := proxyfreshmod;
  end
  else if Ctxt.Url = '/files/error' then
    result := HTTP_SERVERERROR
  else
    result := HTTP_NOTFOUND;
end;

function TNetworkProtocols.DoProxyEventRequest(Ctxt: THttpServerRequestAbstract;
  const Uri: TUriMatchName; Met: TUriRouterMethod;
  ProxyUrl: THttpProxyUrl): cardinal;
var
  path: RawUtf8;
begin
  LockedInc32(@proxyevent);
  FastSetString(path, Uri.Path.Text, Uri.Path.Len);
  Ctxt.OutContent := Join([Ctxt.Method, ' ', path]);
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

type
  TTestRouteAuthServer = class(TBasicAuthServer)
  public
    function CheckCredential(const aUser: RawUtf8;
      const aPassword: SpiUtf8): TAuthServerResult; override;
  end;

  TTestRouteAuthSettings = class(THttpAuthRealmSettings)
  public
    function NewServer: IHttpAuthServer; override;
  end;

  TTestProxyUrlSettings = class(THttpProxyUrlSettings)
  protected
    fCustomValue: integer;
    fCustomJson: RawJson;
    fCustomFlag: boolean;
  published
    property CustomValue: integer
      read fCustomValue write fCustomValue;
    property CustomJson: RawJson
      read fCustomJson write fCustomJson;
    property CustomFlag: boolean
      read fCustomFlag write fCustomFlag;
  end;

  TTestProxySettings = class(THttpProxyServerSettings)
  protected
    function CreateUrlSettings: THttpProxyUrlSettings; override;
    function NormalizeUrlSettings(const Json: RawUtf8): RawUtf8; override;
  public
    Created, Normalized: integer;
    DefaultOptions: THttpProxyUrlOptions;
    MalformedNormalization: boolean;
    constructor Create; override;
    function ShowLocation(Ctxt: THttpServerRequestAbstract; const Uri: TUriMatchName;
      Met: TUriRouterMethod; Route: THttpProxyUrl): cardinal;
  end;

  TTestProxyHttpServer = class(THttpAsyncServer);

  TTestProxyServer = class(THttpProxyServer)
  protected
    procedure SetServer(var aOptions: THttpServerOptions); override;
  public
    FactoryResult: THttpAsyncServer;
    FactoryAssignedServer: boolean;
    constructor Create(aSettings: THttpProxyServerSettings); override;
  end;

var
  TestRouteAuthCalls: integer;

function TTestRouteAuthServer.CheckCredential(const aUser: RawUtf8;
  const aPassword: SpiUtf8): TAuthServerResult;
begin
  LockedInc32(@TestRouteAuthCalls);
  result := asrIncorrectPassword;
  if (aUser = 'reader') and (aPassword = 'secret') then
    result := asrMatch;
end;

function TTestRouteAuthSettings.NewServer: IHttpAuthServer;
begin
  CheckRealm;
  result := TTestRouteAuthServer.Create(fRealm);
end;

constructor TTestProxySettings.Create;
begin
  fUrlSettingsClass := TTestProxyUrlSettings;
  inherited Create;
end;

function TTestProxySettings.CreateUrlSettings: THttpProxyUrlSettings;
begin
  inc(Created);
  result := inherited CreateUrlSettings;
  result.SetOptions(DefaultOptions);
end;

function TTestProxySettings.NormalizeUrlSettings(const Json: RawUtf8): RawUtf8;
begin
  inc(Normalized);
  // test a local alias without changing process-wide RTTI names
  result := StringReplaceAll(inherited NormalizeUrlSettings(Json),
    '"TestAlias":', '"CustomValue":');
  if MalformedNormalization then
    result := result + ']'; // a valid-looking route followed by an invalid suffix
end;

function TTestProxySettings.ShowLocation(Ctxt: THttpServerRequestAbstract;
  const Uri: TUriMatchName; Met: TUriRouterMethod; Route: THttpProxyUrl): cardinal;
var
  path: RawUtf8;
begin
  if Route.Settings.StripPrefix <> '' then
  begin
    FastSetString(path, Uri.Path.Text, Uri.Path.Len);
    Ctxt.OutContent := path;
  end
  else
    Ctxt.OutContent := Route.Settings.Path;
  if Route.Settings.Path = '/api/exact' then
    Ctxt.OutCustomHeaders := 'X-Local-Policy: old'#13#10'X-Local-Remove: old'#13#10 +
      'Set-Cookie: old=1'#13#10'X-Local-Default: '#13#10'X-Local-Append: first';
  Ctxt.AddOutHeader(['X-Test-Connection: ', Ctxt.ConnectionID]);
  Ctxt.OutContentType := TEXT_CONTENT_TYPE;
  result := HTTP_SUCCESS;
end;

constructor TTestProxyServer.Create(aSettings: THttpProxyServerSettings);
begin
  fHttpServerClass := TTestProxyHttpServer;
  inherited Create(aSettings);
end;

procedure TTestProxyServer.SetServer(var aOptions: THttpServerOptions);
begin
  exclude(aOptions, hsoIncludeDateHeader);
  inherited SetServer(aOptions);
  FactoryResult := fServer;
  FactoryAssignedServer := fServer <> nil;
end;

procedure TNetworkProtocols.DoHttpProxyServer(Sender: TObject);
const
  HELLO: RawUtf8 = 'hello proxy';
  INNER: RawUtf8 = 'inner file';
  ORIGIN = 'http://127.0.0.1:8882/files/';
var
  srv: THttpServer; // the origin server
  settings: TTestProxySettings;
  url: THttpProxyUrlSettings;
  proxy: TTestProxyServer;
  clt: THttpClientSocket;
  raw: TCrtSocket;
  root, cache, cachefresh, cacheslow, fn: TFileName;
  local, first: RawByteString;
  validator, line: RawUtf8;
  len: integer;
  files: TFindFilesDynArray;
  gets, i: integer;
  endtix: Int64;
  found: boolean;

  procedure CheckLocations;
  var
    rules: TTestProxySettings;
    route: THttpProxyUrlSettings;
    server: THttpProxyServer;
    client: THttpClientSocket;
    raw: THttpSocket;
    reply: RawUtf8;

    function AddReturn(const Path, Host, Redirect: RawUtf8;
      Status: integer): THttpProxyUrlSettings;
    begin
      result := TTestProxyUrlSettings.Create;
      result.Path := Path;
      result.Host := Host;
      result.Redirect := Redirect;
      result.ReturnStatus := Status;
      result := rules.AddUrl(result);
      Check(result <> nil, 'native source-less route');
    end;

    procedure ExpectHost(const Target, Header: RawUtf8; Status: integer;
      const Location: RawUtf8 = ''; const Method: RawUtf8 = 'GET';
      const Version: RawUtf8 = '1.1');
    var
      sock: THttpSocket;
      line, expected: RawUtf8;
    begin
      sock := THttpSocket.Open('127.0.0.1', server.Server.Async.Server.Port, nlTcp, 5000);
      if not Check(sock <> nil) then
        exit;
      try
        sock.CreateSockIn;
        sock.SndLow(Method + ' ' + Target + ' HTTP/' + Version + #13#10 +
          Header + 'Connection: close'#13#10#13#10);
        sock.SockRecvLn(line);
        FormatUtf8(' % ', [Status], expected);
        CheckUtf8(PosEx(expected, line) > 0, 'virtual host status: ' + line);
        if Check(sock.GetHeader(true)) then
          CheckEqual(sock.Http.HeaderGetValue('LOCATION'), Location);
      finally
        sock.Free;
      end;
    end;

  begin
    rules := TTestProxySettings.Create;
    server := nil;
    client := nil;
    raw := nil;
    try
      rules.Server.Port := '127.0.0.1:0';
      rules.Server.ThreadCount := 2;
      route := rules.AddEvent(rules.ShowLocation);
      route.Path := '/api/exact';
      route.ResponseHeaders := _Json('{"X-Local-URI":"$request_uri","X-Local-Policy":"new",' +
        '"X-Local-Remove":[],"Set-Cookie":["one=1","two=2"],' +
        '"X-Local-Empty":"","?X-Local-Empty-Default":"",' +
        '"X-Local-Empty-Array":["","value"],' +
        '"?X-Local-Default":"not-if-empty","+X-Local-Append":"second",' +
        '"X-Local-Input":"$http_x_local_test","Server":null}');
      route := rules.AddEvent(rules.ShowLocation);
      route.Path := '/api/safe/*';
      route.ResponseHeaders := _Json('{"X-Static-Policy":"constant"}');
      rules.AddEvent(rules.ShowLocation).Path := '(?i)/api/*.json';
      rules.AddEvent(rules.ShowLocation).Path := '/api/*';
      route := rules.AddEvent(rules.ShowLocation);
      route.Path := '(?i)/prefix/*';
      route.StripPrefix := '/prefix';
      AddReturn('/vhost/*', 'a.test', '/console/', 0).ResponseHeaders :=
        _Json('{"X-Redirect-Policy":"$request_uri"}');
      AddReturn('/vhost/*', 'b.test', 'https://fixed.example$request_uri', 308);
      AddReturn('/vhost/*', '*.example.test', '/wild', 307);
      AddReturn('/vhost/*', '[::1]', '/ipv6', 301);
      AddReturn('/vhost/*', 'denied.test', '/no', 302).AllowedIPs := '192.0.2.1';
      AddReturn('/vhost/*', '', '', 403);
      AddReturn('/dynamic', 'a.test', '/$http_x_destination', 302);
      route := rules.AddEvent(rules.ShowLocation);
      route.Path := '/*';
      route.Methods := [urmGet, urmPost];
      route.MaxRequestBytes := 4;
      server := THttpProxyServer.Create(rules);
      server.Start;
      client := THttpClientSocket.Open('127.0.0.1', server.Server.Async.Server.Port);
      if not Check(client <> nil, 'location test connection') then
        exit;
      CheckEqual(client.Get('/api/%65xact?x=1', 5000,
        'X-Local-Test: test'), HTTP_SUCCESS);
      CheckEqual(client.Content, '/api/exact', 'exact path and query excluded');
      CheckEqual(client.HeaderGetValue('X-LOCAL-URI'), '/api/%65xact?x=1');
      CheckEqual(client.HeaderGetValue('X-LOCAL-POLICY'), 'new');
      CheckEqual(client.HeaderGetValue('X-LOCAL-REMOVE'), '');
      Check(PosEx('X-Local-Empty:', client.Headers) > 0, 'empty literal header');
      Check(PosEx('X-Local-Empty-Default:', client.Headers) > 0, 'empty default header');
      Check(PosEx('X-Local-Empty-Array: value', client.Headers) > 0);
      Check(PosEx('X-Local-Empty-Array:', client.Headers,
        PosEx('X-Local-Empty-Array:', client.Headers) + 1) > 0, 'two header lines');
      CheckEqual(client.HeaderGetValue('X-LOCAL-INPUT'), 'test');
      CheckEqual(client.HeaderGetValue('X-LOCAL-DEFAULT'), '');
      Check(PosEx('X-Local-Default: not-if-empty', client.Headers) = 0);
      Check(PosEx('X-Local-Append: first', client.Headers) > 0);
      Check(PosEx('X-Local-Append: second', client.Headers) > 0);
      Check(PosEx('Set-Cookie: old=1', client.Headers) = 0);
      Check(PosEx('Set-Cookie: one=1', client.Headers) > 0);
      Check(PosEx('Set-Cookie: two=2', client.Headers) > 0);
      CheckEqual(client.HeaderGetValue('SERVER'), '');
      CheckEqual(client.Get('/api/exact/child', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/api/*', 'exact does not match descendants');
      CheckEqual(client.HeaderGetValue('X-LOCAL-URI'), '', 'no route policy leak');
      CheckEqual(client.Get('/api/safe/a.JSON', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/api/safe/*', 'first matching rule wins');
      CheckEqual(client.HeaderGetValue('X-STATIC-POLICY'), 'constant');
      CheckEqual(client.Get('/api/safe/deeper/a.JSON', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/api/safe/*', 'protected prefix wins in file order');
      CheckEqual(client.Get('/API/other.JSON', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '(?i)/api/*.json', 'case-insensitive glob');
      CheckEqual(client.HeaderGetValue('X-STATIC-POLICY'), '', 'no static policy leak');
      CheckEqual(client.Get('/API/other%2EJSON', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '(?i)/api/*.json', 'glob sees decoded dot');
      CheckEqual(client.Get('/api/other', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/api/*', 'ordinary prefix glob');
      CheckEqual(client.Get('/api', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/*', 'prefix glob needs slash boundary');
      CheckEqual(client.Get('/apiv2', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/*', 'prefix glob does not match sibling');
      CheckEqual(client.Get('/Pr%65fix/file?x=1', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, 'file', 'strip encoded case-insensitive mount');
      CheckEqual(client.Get('/', 5000), HTTP_SUCCESS);
      CheckEqual(client.Content, '/*', 'catch-all includes root');
      CheckEqual(client.Get('/api/%2e%2e/exact', 5000), HTTP_FORBIDDEN);
      CheckEqual(client.Get('/api/a%2fb', 5000), HTTP_FORBIDDEN);
      CheckEqual(client.Get('/api/a%00b', 5000), HTTP_FORBIDDEN);
      CheckEqual(client.Get('/api/a%ZZb', 5000), HTTP_BADREQUEST);
      ExpectHost('/vhost/x', 'Host: A.Test:8443'#13#10, 302, '/console/');
      ExpectHost('/vhost/x?x=1', 'Host: b.test'#13#10, 308,
        'https://fixed.example/vhost/x?x=1');
      ExpectHost('/vhost/x', 'Host: deep.sub.example.test'#13#10, 307, '/wild');
      ExpectHost('/vhost/x', 'Host: [::1]:8443'#13#10, 301, '/ipv6');
      ExpectHost('/vhost/x', 'Host: denied.test'#13#10, 403);
      ExpectHost('/vhost/x', 'Host: unknown.test'#13#10, 403);
      ExpectHost('/vhost/x', 'Host: a.test'#13#10'Host: b.test'#13#10, 400);
      ExpectHost('/vhost/x', 'Host: a.test'#13#10'Host: a.test'#13#10, 400);
      ExpectHost('/vhost/x', 'Host: a.test:abc'#13#10, 400);
      ExpectHost('/vhost/x', 'Host: [::1]evil'#13#10, 400);
      ExpectHost('/vhost/x', 'Host: '#13#10, 400);
      ExpectHost('/vhost/x', '', 400);
      ExpectHost('/vhost/x', '', 403, '', 'GET', '1.0');
      ExpectHost('/vhost/x', 'Host: a.test'#13#10, 302, '/console/', 'HEAD');
      ExpectHost('/vhost/x', 'Host: a.test'#13#10, 405, '', 'POST');
      ExpectHost('http://b.test/vhost/x', 'Host: a.test'#13#10, 400);
      ExpectHost('/dynamic', 'Host: a.test'#13#10'X-Destination: /evil.test'#13#10, 400);
      // A second request with no Host must not reuse a previous authority.
      raw := THttpSocket.Open('127.0.0.1', server.Server.Async.Server.Port, nlTcp, 5000);
      if Check(raw <> nil) then
      begin
        raw.CreateSockIn;
        raw.SndLow('GET /vhost/x HTTP/1.1'#13#10'Host: a.test'#13#10#13#10);
        raw.SockRecvLn(reply);
        Check(PosEx(' 302 ', reply) > 0);
        if Check(raw.GetHeader(true)) then
        begin
          CheckEqual(raw.Http.HeaderGetValue('X-REDIRECT-POLICY'), '/vhost/x');
          CheckEqual(raw.Http.ContentLength, 0);
          raw.SndLow('GET /vhost/x HTTP/1.1'#13#10'Connection: close'#13#10#13#10);
          raw.SockRecvLn(reply);
          Check(PosEx(' 400 ', reply) > 0, 'no keep-alive Host leakage');
        end;
      end;
      FreeAndNil(raw);
      // A native non-reverse route also rejects before 100 Continue.
      raw := THttpSocket.Open('127.0.0.1', server.Server.Async.Server.Port);
      if Check(raw <> nil) then
      begin
        raw.CreateSockIn;
        raw.SndLow('POST /limited HTTP/1.1'#13#10'Host: localhost'#13#10 +
          'Content-Length: 5'#13#10'Expect: 100-continue'#13#10#13#10);
        raw.SockRecvLn(reply);
        Check(PosEx(' 413 ', reply) > 0, 'local route body limit before 100 Continue');
      end;
      FreeAndNil(raw);
      // The selected exact rule must reject POST before acknowledging its body.
      raw := THttpSocket.Open('127.0.0.1', server.Server.Async.Server.Port);
      if Check(raw <> nil) then
      begin
        raw.CreateSockIn;
        raw.SndLow('POST /api/exact HTTP/1.1'#13#10'Host: localhost'#13#10 +
          'Content-Length: 42'#13#10'Expect: 100-continue'#13#10#13#10);
        raw.SockRecvLn(reply);
        Check(PosEx(' 405 ', reply) > 0, 'location method denial before 100 Continue');
      end;
    finally
      raw.Free;
      client.Free;
      server.Free;
      rules.Free;
    end;
  end;

  procedure CheckRouteAuthentication;
  const
    BASIC_AUTH: RawUtf8 = 'Authorization: Basic cmVhZGVyOnNlY3JldA==';
    BAD_AUTH: RawUtf8 = 'Authorization: Basic cmVhZGVyOmJhZA==';
    BAD_CONFIG: array[0..17] of RawUtf8 = (
      '{}', '[]', '[null]', '{"mode":"unknown"}',
      '{"mode":"kerberos","allowed-realms":[""]}',
      '{"mode":"kerberos","service-principal":"invalid"}',
      '{"mode":"basic","realm":"r","users":{}}',
      '{"mode":"basic","realm":"r","users":{"u":"p"},"typo":1}',
      '{"mode":"basic","realm":"r","users":{"u":1}}',
      '{"mode":"basic","realm":"r","users":{"u":"p"},"algo":"bad"}',
      '{"mode":"basic","realm":"r","users":{"u":"p"},"request-exp-sec":0}',
      '{"mode":"basic-ldap","realm":"r"}',
      '{"mode":"basic-ldap","realm":"r","ldap-uri":"ldap://ad.example.org"}',
      '{"mode":"basic-ldap","realm":"r","ldap-uri":"ldaps://u:p@ad.example.org"}',
      '{"mode":"basic-ldap","realm":"r","ldap-uri":"ldaps://ad.example.org","cache-timeout-sec":0}',
      '{"mode":"basic-kerberos","realm":"r","service-principal":"invalid"}',
      '[{"mode":"basic-ldap","realm":"r","ldap-uri":"ldaps://ad.example.org"},' +
       '{"mode":"basic-kerberos","realm":"r","service-principal":"LDAP/ad.example.org@EXAMPLE.ORG"}]',
      '[{"mode":"basic","realm":"r","users":{"u":"p"}},' +
       '{"mode":"basic","realm":"s","users":{"u":"p"}}]');
  var
    rules: TTestProxySettings;
    route: THttpProxyUrlSettings;
    server: THttpProxyServer;
    client: THttpClientSocket;
    raw: THttpSocket;
    fileauth: IDigestAuthServer;
    bindings: THttpAuthBindings;
    req: THttpAuthRequest;
    challenge, user, response, digest, line, filejson, connection: RawUtf8;
    cred1, cred2: TFileName;
    i, calls: integer;
    failed: boolean;
    bak: boolean;

    function Add(const Path, Authentication: RawUtf8): THttpProxyUrlSettings;
    begin
      result := rules.AddEvent(rules.ShowLocation);
      result.Path := Path;
      result.Methods := [urmGet, urmHead, urmPost];
      result.Authentication := JsonToVariant(Authentication);
      result.SetOptions([hpoAllowInsecureBasic]);
      result.ResponseHeaders := _Json('{"X-Test-User":"$remote_user",' +
        '"X-Test-Scheme":"$auth_scheme","X-Test-Cred":"$http_authorization",' +
        '"X-Test-Identity":"$http_x_remote_user"}');
    end;

    procedure ExpectVhost(const Host: RawUtf8; Status: integer);
    var
      sock: THttpSocket;
      reply, expected: RawUtf8;
    begin
      sock := THttpSocket.Open('127.0.0.1', server.Server.Async.Server.Port, nlTcp, 5000);
      if not Check(sock <> nil) then
        exit;
      try
        sock.CreateSockIn;
        sock.SndLow('GET /vhost HTTP/1.1'#13#10'Host: ' + Host + #13#10 +
          'Connection: close'#13#10#13#10);
        sock.SockRecvLn(reply);
        FormatUtf8(' % ', [Status], expected);
        Check(PosEx(expected, reply) > 0, 'authentication virtual host isolation');
      finally
        sock.Free;
      end;
    end;

  begin
    TTestRouteAuthSettings.Register('basic-test-db', 'Basic');
    HttpAuthCompile(Null, bindings);
    Check(bindings = nil);
    for i := low(BAD_CONFIG) to high(BAD_CONFIG) do
    begin
      failed := false;
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          HttpAuthCompile(_Json(BAD_CONFIG[i]), bindings);
        except
          on E: EDigest do
            failed := true;
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      Check(failed, 'invalid route authentication configuration');
      Check(bindings = nil, 'no partial provider list');
    end;
    HttpAuthCompile(_Json('{"mode":"basic-ldap","realm":"r",' +
      '"ldap-uri":"ldap+tls://ad.example.org/example.org","timeout-ms":1000}'), bindings);
    if Check(length(bindings) = 1) then
    begin
      CheckEqual(bindings[0].Scheme, 'Basic');
      Check(bindings[0].Server.Instance is TBasicAuthServerLdap);
      Check(PosEx('Basic realm="r"', bindings[0].Runtime.Challenge('Basic', 0)) > 0);
      req.Token := 'dTo='; // u: with an empty password, no LDAP connection
      Check(bindings[0].Runtime.Authenticate('Basic', req, user, response) <> asrMatch);
    end;
    // The low-level generic API verifies Digest against the original URI.
    HttpAuthCompile(_Json('{"Mode":"digest-memory","Realm":"r",' +
      '"Users":{"reader":"secret"},"RequestExpSec":60}'), bindings);
    if Check(length(bindings) = 1) then
    begin
      req.Method := 'GET';
      req.Uri := '/original?x=1';
      req.Opaque := 12345;
      challenge := bindings[0].Runtime.Challenge('Digest', req.Opaque);
      delete(challenge, 1, length('WWW-Authenticate: Digest '));
      req.Token := DigestClient(daSHA256, TrimU(challenge), req.Method,
        req.Uri, 'reader', 'secret');
      Check(bindings[0].Runtime.Authenticate('Digest', req, user, response) = asrMatch);
      CheckEqual(user, 'reader');
      req.Uri := '/rewritten';
      Check(bindings[0].Runtime.Authenticate('Digest', req, user, response) = asrRejected);
      CheckEqual(user, '');
    end;
    bindings := nil;
    cred1 := TempDir + 'proxy-auth-one.htdigest';
    cred2 := TempDir + 'proxy-auth-two.htdigest';
    DeleteFile(cred1);
    DeleteFile(cred2);
    rules := TTestProxySettings.Create;
    server := nil;
    client := nil;
    raw := nil;
    try
      fileauth := TDigestAuthServerFile.Create('one', cred1, '', daSHA256);
      TDigestAuthServerFile(fileauth.Instance).SetCredential('reader', 'secret');
      fileauth := nil; // destructor persists credentials
      fileauth := TDigestAuthServerFile.Create('two', cred2, '', daSHA256);
      TDigestAuthServerFile(fileauth.Instance).SetCredential('reader', 'other');
      fileauth := nil;
      rules.Server.Port := '127.0.0.1:0';
      rules.Server.ThreadCount := 2;
      Add('/private', '{"mode":"basic","realm":"private",' +
        '"users":{"reader":"secret"}}');
      Add('/other', '{"mode":"basic","realm":"other",' +
        '"users":{"reader":"other"}}');
      route := Add('/tls-only', '{"mode":"basic","realm":"tls",' +
        '"users":{"reader":"secret"}}');
      route.UnsetOptions([hpoAllowInsecureBasic]);
      Add('/custom', '{"mode":"basic-test-db","realm":"custom"}');
      route := Add('/denied', '{"mode":"basic-test-db","realm":"denied"}');
      route.AllowedIPs := '192.0.2.1';
      route := Add('/cert', '{"mode":"basic-test-db","realm":"cert"}');
      route.SetOptions([hpoRequireClientCertificate]);
      // JSON serialization handles platform-dependent file names.
      filejson := VariantSaveJson(_Obj(['mode', 'digest', 'realm', 'one',
        'file-name', StringToUtf8(cred1), 'algo', 'sha256']));
      Add('/digest-one', filejson);
      Add('/basic-file', VariantSaveJson(_Obj(['mode', 'basic-file',
        'realm', 'one', 'file-name', StringToUtf8(cred1), 'algo', 'sha256'])));
      Add('/both', '[{"mode":"basic","realm":"both",' +
        '"users":{"reader":"secret"}},' + filejson + ']');
      filejson := VariantSaveJson(_Obj(['mode', 'digest', 'realm', 'two',
        'file-name', StringToUtf8(cred2), 'algo', 'sha256']));
      Add('/digest-two', filejson);
      route := Add('/vhost', '{"mode":"basic","realm":"vhost-a",' +
        '"users":{"reader":"secret"}}');
      route.Host := 'a.test';
      route := Add('/vhost', 'null');
      route.Host := 'b.test';
      Add('/*', 'null');
      server := THttpProxyServer.Create(rules);
      server.Start;
      client := THttpClientSocket.Open('127.0.0.1', server.Server.Async.Server.Port);
      if not Check(client <> nil) then
        exit;
      ExpectVhost('a.test', HTTP_UNAUTHORIZED);
      ExpectVhost('b.test', HTTP_SUCCESS);
      CheckEqual(client.Get('/private', 5000), HTTP_UNAUTHORIZED);
      CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), 'Basic realm="private"');
      CheckEqual(client.Get('/private', 5000, BAD_AUTH), HTTP_UNAUTHORIZED);
      CheckEqual(client.Get('/private', 5000, 'Authorization: Basic ???'), HTTP_UNAUTHORIZED);
      CheckEqual(client.Get('/private', 5000, BASIC_AUTH), HTTP_SUCCESS);
      CheckEqual(client.HeaderGetValue('X-TEST-USER'), 'reader');
      CheckEqual(client.HeaderGetValue('X-TEST-SCHEME'), 'Basic');
      CheckEqual(client.HeaderGetValue('X-TEST-CRED'), '');
      CheckEqual(client.Get('/basic-file', 5000, BASIC_AUTH), HTTP_SUCCESS);
      CheckEqual(client.Get('/other', 5000, BASIC_AUTH), HTTP_UNAUTHORIZED);
      CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), 'Basic realm="other"');
      CheckEqual(client.Get('/tls-only', 5000, BASIC_AUTH), HTTP_FORBIDDEN);
      CheckEqual(client.HeaderGetValue('WWW-AUTHENTICATE'), '');
      calls := TestRouteAuthCalls;
      CheckEqual(client.Get('/custom', 5000, BASIC_AUTH), HTTP_SUCCESS);
      CheckEqual(TestRouteAuthCalls, calls + 1, 'no early/buffered double auth');
      connection := client.HeaderGetValue('X-TEST-CONNECTION');
      Check(connection <> '', 'connection id of verified request');
      CheckEqual(client.Get('/public', 5000, 'Authorization: Bearer application'#13#10 +
        'X_Remote-User: forged'#13#10'X-Remote-User: forged'), HTTP_SUCCESS);
      CheckEqual(client.HeaderGetValue('X-TEST-CONNECTION'), connection,
        'same keep-alive connection after authentication');
      CheckEqual(client.HeaderGetValue('X-TEST-USER'), '', 'no keep-alive identity leak');
      CheckEqual(client.HeaderGetValue('X-TEST-SCHEME'), '');
      CheckEqual(client.HeaderGetValue('X-TEST-CRED'), 'Bearer application');
      CheckEqual(client.HeaderGetValue('X-TEST-IDENTITY'), '');
      CheckEqual(client.Get('/custom', 5000), HTTP_UNAUTHORIZED,
        'next protected request requires its own credentials');
      CheckEqual(TestRouteAuthCalls, calls + 1, 'missing credentials not verified');
      CheckEqual(client.Get('/denied', 5000, BASIC_AUTH), HTTP_FORBIDDEN);
      CheckEqual(client.Get('/cert', 5000, BASIC_AUTH), HTTP_UNAUTHORIZED);
      CheckEqual(TestRouteAuthCalls, calls + 1, 'cheap ACL before credential check');
      CheckEqual(client.Get('/both', 5000), HTTP_UNAUTHORIZED);
      Check(PosEx('WWW-Authenticate: Basic realm="both"', client.Headers) > 0);
      Check(PosEx('WWW-Authenticate: Digest ', client.Headers) >
        PosEx('WWW-Authenticate: Basic ', client.Headers));
      CheckEqual(client.Get('/both', 5000, BASIC_AUTH), HTTP_SUCCESS);
      CheckEqual(client.Get('/digest-one?x=1', 5000), HTTP_UNAUTHORIZED);
      challenge := client.HeaderGetValue('WWW-AUTHENTICATE');
      delete(challenge, 1, length('Digest '));
      digest := DigestClient(daSHA256, challenge, 'GET', '/digest-one?x=1',
        'reader', 'secret');
      Check(digest <> '');
      CheckEqual(client.Get('/digest-one?x=1', 5000,
        'Authorization: Digest ' + digest), HTTP_SUCCESS);
      CheckEqual(client.HeaderGetValue('X-TEST-SCHEME'), 'Digest');
      CheckEqual(client.Get('/digest-two', 5000, 'Authorization: Digest ' + digest),
        HTTP_UNAUTHORIZED, 'separate Digest provider');
      // Early authentication rejects without 100 Continue or reading the body.
      raw := THttpSocket.Open('127.0.0.1', server.Server.Async.Server.Port, nlTcp, 5000);
      if Check(raw <> nil) then
      begin
        raw.CreateSockIn;
        raw.SndLow('POST /private HTTP/1.1'#13#10'Host: localhost'#13#10 +
          'Content-Length: 42'#13#10'Expect: 100-continue'#13#10#13#10);
        raw.SockRecvLn(line);
        Check(PosEx(' 401 ', line) > 0, 'authentication before request body');
        if Check(raw.GetHeader(true)) then
          CheckEqual(raw.Http.HeaderGetValue('WWW-AUTHENTICATE'), 'Basic realm="private"');
      end;
    finally
      raw.Free;
      client.Free;
      server.Free;
      rules.Free;
      fileauth := nil;
      DeleteFile(cred1);
      DeleteFile(cred2);
    end;
  end;

  procedure NewProxyFile(const Content: RawUtf8; var Name: TFileName;
    const Ext: TFileName = 'json');
  begin
    if Name <> '' then
      DeleteFile(Name);
    // on Windows 11, accessing the same file in a loop fails sometimes with
    // ERROR_SHARING_VIOLATION - ensure transient genuine file for each test
    Name := TemporaryFileName(TempDir, 'proxy', Ext);
    Check(FileFromString(Content, Name), Name);
  end;

  procedure CheckRouteNormalization;
  var
    parsed: TTestProxySettings;
    legacy: TTestProxyUrlSettings;
    name: TFileName;
    bak: boolean;
  begin
    parsed := TTestProxySettings.Create;
    try
      NewProxyFile('{Path: "/normalized", Source: "' + ORIGIN +
        '", TestAlias: 42, CustomJson: {nested: {value: 7}}}', name);
      CheckEqual(parsed.AddFromFile(name), 1);
      CheckEqual(parsed.AddFromFiles(TempDir, ExtractFileName(name)), 1);
      CheckEqual(parsed.Normalized, 2, 'one normalization per route');
      if Check(length(parsed.Url) = 2) then
      begin
        CheckEqual(TTestProxyUrlSettings(parsed.Url[0]).CustomValue, 42);
        CheckEqual(TTestProxyUrlSettings(parsed.Url[1]).CustomValue, 42);
        // RawJson must retain the old JsonFileToObject() representation.
        legacy := TTestProxyUrlSettings.Create;
        try
          Check(JsonFileToObject(name, legacy, nil, JSONPARSER_TOLERANTOPTIONS));
          CheckEqual(RawUtf8(legacy.CustomJson), '{nested:{value:7}}');
          CheckEqual(RawUtf8(TTestProxyUrlSettings(parsed.Url[1]).CustomJson),
            RawUtf8(legacy.CustomJson), 'legacy RawJson format');
        finally
          legacy.Free;
        end;
      end;
      parsed.MalformedNormalization := true;
      CheckEqual(parsed.AddFromFiles(TempDir, ExtractFileName(name)), 0,
        'invalid normalized suffix');
      CheckEqual(length(parsed.Url), 2, 'no partial route');
      parsed.MalformedNormalization := false;
      // Directory loading must still accept pathless routes and unknown fields.
      NewProxyFile('{"Source":"' + ORIGIN +
        '","TestAlias":43,"UnknownProperty":true}', name);
      CheckEqual(parsed.AddFromFiles(TempDir, ExtractFileName(name)), 1);
      if Check(length(parsed.Url) = 3) then
      begin
        CheckEqual(parsed.Url[2].Path, '');
        CheckEqual(TTestProxyUrlSettings(parsed.Url[2]).CustomValue, 43);
      end;
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          parsed.AddFromFile(name);
          Check(false, 'strict loading must reject the tolerant route');
        except
          on E: EHttpProxyServer do
            Check(PosEx('entry 1', StringToUtf8(E.Message)) > 0);
        end;
        // Opt-in preprocessing must also work in the directory loader.
        parsed.EnableConfigPreprocessing(nil);
        NewProxyFile('$$'#10'v=44'#10'$$'#10'{Source:"' + ORIGIN +
          '",TestAlias:$(v)}', name);
        CheckEqual(parsed.AddFromFiles(TempDir, ExtractFileName(name)), 1);
        if Check(length(parsed.Url) = 4) then
          CheckEqual(TTestProxyUrlSettings(parsed.Url[3]).CustomValue, 44);
        NewProxyFile('{Source:$(missing)}', name);
        CheckEqual(parsed.AddFromFiles(TempDir, ExtractFileName(name)), 0);
        CheckEqual(length(parsed.Url), 4, 'keep previously loaded routes');
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
    finally
      parsed.Free;
      DeleteFile(name);
    end;
  end;

  procedure CheckRouteOptions(NewCase: TSetCase);
  const
    DEFAULTS: THttpProxyUrlOptions = [hpoRequireClientCertificate, hpoConnectionAffinity];
  var
    parsed: TTestProxySettings;
    route: THttpProxyUrlSettings;
    proxy, cert, cache, rew, prefix, arrayvalue, custom, customflag, raw: RawUtf8;
    bak: boolean;

    function NewFile(const Extra: RawUtf8): TFileName;
    var
      content: RawUtf8;
    begin
      Join([prefix, Extra, '}'], content);
      result := '';
      NewProxyFile(content, result, 'tmp');
      CheckEqual(StringFromFile(result), content, Extra);
    end;

    procedure Add(const Extra: RawUtf8; const Expected: THttpProxyUrlOptions);
    var
      name: TFileName;
    begin
      name := NewFile(Extra);
      try
        CheckEqual(parsed.AddFromFile(name), 1);
      except
        on E: EHttpProxyServer do
          EHttpProxyServer.RaiseUtf8('Case % - %: %',
            [ord(NewCase), Extra, E.Message]);
      end;
      route := parsed.Url[high(parsed.Url)];
      Check(route.Options = Expected, 'route option overlay');
      DeleteFile(name);
    end;

    procedure Invalid(const Extra: RawUtf8);
    var
      count: integer;
      name: TFileName;
    begin
      count := length(parsed.Url);
      name := NewFile(Extra);
      try
        parsed.AddFromFile(name);
        CheckUtf8(false, 'invalid route options % should raise', [Extra]);
      except
        on E: EHttpProxyServer do
          Check(Pos('entry 1', E.Message) > 0, 'file entry context');
      end;
      CheckEqual(length(parsed.Url), count, 'invalid options never add routes');
      DeleteFile(name);
    end;

  begin
    parsed := TTestProxySettings.Create;
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    try
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      Rtti.ByClass[TTestProxyUrlSettings].Props.NameChangeCase(NewCase, true, true);
      case NewCase of
        scKebabCase:
          begin
            proxy := 'reverse-proxy';
            cert := 'require-client-certificate';
            cache := 'no-xcache';
            rew := 'rewrite-host';
            arrayvalue := 'reverse-proxy';
            custom := 'custom-json';
            customflag := 'custom-flag';
          end;
        scLowerCaseFirst:
          begin
            proxy := 'reverseProxy';
            cert := 'requireClientCertificate';
            cache := 'noXCache';
            rew := 'rewriteHost';
            arrayvalue := 'reverseProxy';
            custom := 'customJson';
            customflag := 'customFlag';
          end;
      else
        begin
          proxy := 'ReverseProxy';
          cert := 'RequireClientCertificate';
          cache := 'NoXCache';
          rew := 'RewriteHost';
          arrayvalue := 'hpoReverseProxy';
          custom := 'CustomJson';
          customflag := 'CustomFlag';
        end;
      end;
      prefix := '{"path":"/options","source":"' + ORIGIN + '"';
      parsed.DefaultOptions := DEFAULTS; // model TWaptRouteSettings constructor
      Add(',"options":["' + arrayvalue + '"]', DEFAULTS + [hpoReverseProxy]);
      Add(',"' + proxy + '":true', DEFAULTS + [hpoReverseProxy]);
      Add(',"options":[]', DEFAULTS);
      Add(',"disabled":true', DEFAULTS + [hpoDisabled]);
      // a JSON alias must not round-trip unrelated descendant values via variant
      Add(',"' + custom + '":{"precise":1.234567890123456789}', DEFAULTS);
      raw := RawUtf8(TTestProxyUrlSettings(route).CustomJson);
      Add(',"' + proxy + '":true,"' + custom +
        '":{"precise":1.234567890123456789},"' + customflag + '":true',
        DEFAULTS + [hpoReverseProxy]);
      CheckEqual(RawUtf8(TTestProxyUrlSettings(route).CustomJson), raw, 'preserve RawJson');
      Check(TTestProxyUrlSettings(route).CustomFlag, 'preserve descendant boolean');
      Add(',"' + cert + '":false,"options":["' + arrayvalue + '"],"' +
        cache + '":true', [hpoConnectionAffinity, hpoReverseProxy, hpoNoXCache]);
      Add(',"options":["' + arrayvalue + '"],"' + proxy + '":false,"' +
        rew + '":true', DEFAULTS + [hpoRewriteHost]);
      Add(',"' + proxy + '":false,"' + rew + '":true,"options":["' +
        arrayvalue + '"]', DEFAULTS + [hpoRewriteHost]);
      Check(route.SetOptions([hpoNoSubFolder]) = route);
      Check(route.UnsetOptions([hpoRewriteHost]) = route);
      Check(route.Options = DEFAULTS + [hpoNoSubFolder]);
      Invalid(',"' + cert + '":"false"');
      Invalid(',"' + cert + '":null');
      Invalid(',"' + cert + '":0');
      Invalid(',"' + cert + '":false,"hpoRequireClientCertificate":true');
      Invalid(',"requestCallbacksHeadersOnly":true');
      Invalid(',"unknown-option":true');
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      Rtti.ByClass[TTestProxyUrlSettings].Props.NameChangeCase(scNoTrim, true, true);
      parsed.Free;
    end;
  end;

  procedure CheckRouteFile(KebabCase: boolean);
  const
    BAD_POLICY: array[0..31] of RawUtf8 = (
      '{"X_Forwarded_For":"spoof"}', '{"Content-Length":null}',
      '{"Sec-WebSocket-Key":"bad"}', '{"X-A":["ok",1]}',
      '{"X-A":"$unknown"}', '{"X-A":"a\r\nX-B: bad"}',
      '{"X-A":"one","x-a":"two"}', '{"X-A":42}', '["not-object"]',
      '{"+X-A":"one","?x-a":"two"}', '{"X-A":"one","+x-a":"two"}',
      '{"+X-A":null}', '{"?X-A":[]}', '{"++X-A":"bad"}',
      '{"+X_Forwarded_For":"bad"}', '{"?Content-Encoding":"bad"}',
      '{"X-A":"${request_uri"}', '{"X-A":"$http_"}', '{"X-A":"$"}',
      '{"X-A":"${request_uri!}"}', '{"X-A":"$9"}', '{"X-A":"\u007f"}',
      '{"X-Ssl-Authenticated":"SUCCESS"}',
      '{"X-Ssl-Authenticated":"$http_x_ssl_authenticated"}',
      '{"X-Ssl-Authenticated":"$ssl_client_s_dn"}',
      '{"X_SSL-Authenticated":"$ssl_client_verify"}',
      '{"+X-Ssl-Authenticated":"$ssl_client_verify"}',
      '{"?X-Ssl-Authenticated":"$ssl_client_verify"}',
      '{"X-Ssl-Authenticated":["$ssl_client_verify","$ssl_client_verify"]}',
      '{"X-Ssl-Authenticated:bad":"$ssl_client_verify"}',
      '{"X-Ssl-Authenticated-Extra":"$ssl_client_verify"}',
      '{"X-Unrecognized":"$ssl_client_unknown"}');
  var
    parsed: TTestProxySettings;
    route: THttpProxyUrlSettings;
    name: TFileName;
    json: RawUtf8;
    j: integer;
    bak: boolean;
  begin
    parsed := nil;
    try
      // Opt in for this test only: the native proxy must not change shared RTTI.
      if KebabCase then
        Rtti.ByClass[TTestProxyUrlSettings].Props.NameChangeCase(scKebabCase, true, true)
      else
      begin
        Check(Rtti[TypeInfo(THttpProxyUrlOptions)].Cache.EnumCustomText = nil,
          'native option RTTI');
        Check(Rtti[TypeInfo(TUriRouterMethods)].Cache.EnumCustomText = nil,
          'native method RTTI');
      end;
      parsed := TTestProxySettings.Create;
      NewProxyFile('{"path":"/single","source":"' + ORIGIN + '"}', name);
      CheckEqual(parsed.AddFromFile(name), 1, 'single route object');
      route := parsed.Url[0];
      if KebabCase then
        json := '[{"path":"/async/*","source":"' + ORIGIN +
          '","reverse-proxy":true,"custom-value":42,"strip-prefix":"/async",' +
          '"max-request-bytes":4294967296,' +
          '"disable-web-socket":true,"reject-range":true,"send-remote-ip-response-header":true,' +
          '"methods":["get","post"],"options":["no-folder-html-index","publish-sha-256"],' +
          '"mem-cache":{"max-size-kb":64,"timeout-sec":30}},' +
          '{"path":"/other","source":"' + ORIGIN + '"}]'
      else
        json := '[{"Path":"/async/*","Source":"' + ORIGIN +
          '","ReverseProxy":true,"CustomValue":42,"StripPrefix":"/async",' +
          '"MaxRequestBytes":4294967296,' +
          '"DisableWebSocket":true,"RejectRange":true,"SendRemoteIPResponseHeader":true,' +
          '"Methods":["urmGet","urmPost"],"Options":["hpoNoFolderHtmlIndex","hpoPublishSha256"],' +
          '"MemCache":{"MaxSizeKB":64,"TimeoutSec":30}},' +
          '{"Path":"/other","Source":"' + ORIGIN + '"}]';
      NewProxyFile(json, name);
      CheckEqual(parsed.AddFromFile(name), 2, 'route array');
      if Check(length(parsed.Url) = 3) then
      begin
        Check(hpoReverseProxy in parsed.Url[1].Options, 'native JSON reverse proxy flag');
        Check([hpoDisableWebSocket, hpoRejectRange, hpoSendRemoteIPResponseHeader] <=
          parsed.Url[1].Options, 'native JSON boolean policies');
        Check(parsed.Url[2].Options = [], 'backward-compatible defaults');
        CheckEqual(parsed.Url[1].MaxRequestBytes, Int64(1) shl 32);
        CheckEqual(parsed.Url[2].MaxRequestBytes, 0);
        Check(parsed.Url[1].Methods = [urmGet, urmPost], 'HTTP method names');
        Check(parsed.Url[1].Options = [hpoNoFolderHtmlIndex, hpoPublishSha256,
          hpoReverseProxy, hpoDisableWebSocket, hpoRejectRange, hpoSendRemoteIPResponseHeader],
          'option names');
        if KebabCase then
          Check(PosEx('"options":["no-folder-html-index","publish-sha-256","reverse-proxy",' +
            '"disable-web-socket","reject-range","send-remote-ip-response-header"]',
            ObjectToJson(parsed.Url[1])) > 0, 'kebab-case set serialization');
        CheckEqual(parsed.Url[1].StripPrefix, '/async');
        CheckEqual(parsed.Url[1].MemCache.MaxSizeKB, 64, 'nested property name');
        CheckEqual(parsed.Url[1].MemCache.TimeoutSec, 30);
        if Check(parsed.Url[1] is TTestProxyUrlSettings) then
          CheckEqual(TTestProxyUrlSettings(parsed.Url[1]).CustomValue, 42,
            'route subclass loaded through factory');
      end;
      NewProxyFile('[{"path":"/rollback","source":"' + ORIGIN +
        '"},{"path":"/invalid","unknown-setting":1}]', name);
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          parsed.AddFromFile(name);
          Check(false, 'invalid route should raise');
        except
          on E: EHttpProxyServer do
            Check(PosEx('entry 2', StringToUtf8(E.Message)) > 0, 'file entry context');
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      CheckEqual(length(parsed.Url), 3, 'rollback only routes from failed file');
      Check(parsed.Url[0] = route, 'keep previously loaded route');
      NewProxyFile('{"path":"/invalid","source":"' + ORIGIN +
        '","methods":["gett"]}', name);
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          parsed.AddFromFile(name);
          Check(false, 'unknown method should raise');
        except
          on E: EHttpProxyServer do
            Check(PosEx('gett', StringToUtf8(E.Message)) > 0);
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      NewProxyFile('{"path":"/invalid","source":"' + ORIGIN +
        '","options":["no-folder-index"]}', name);
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          parsed.AddFromFile(name);
          Check(false, 'unknown option should raise');
        except
          on E: EHttpProxyServer do
            Check(PosEx('no-folder-index', StringToUtf8(E.Message)) > 0);
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
      CheckEqual(length(parsed.Url), 3, 'bad sets never create routes');
      if KebabCase then
      begin
        NewProxyFile('# human-edited route file'#10'['#10'{'#10 +
          'path: /hjson/*'#10'source: ' + ORIGIN + #10 +
          'reverse-proxy: true'#10'rewrite-host: true'#10 +
          'methods: [get, post]'#10 +
          'options: ['#10'no-folder-html-index'#10']'#10 +
          'request-headers: {'#10'X-Policy-URI: $request_uri'#10'Referer: null'#10 +
          'X-Policy-Copy: $http_user_agent'#10'}'#10 +
          'response-headers: {'#10'+Set-Cookie: ["a=1", "b=2"]'#10 +
          '?X-Policy-Default: yes'#10'Server: null'#10'}'#10 +
          '}'#10']', name, 'hjson');
        CheckEqual(parsed.AddFromFile(name), 1, 'HJson route with comments');
        if Check(length(parsed.Url) = 4) then
        begin
          CheckEqual(parsed.Url[3].Path, '/hjson/*');
          CheckEqual(parsed.Url[3].Source, ORIGIN);
          Check(parsed.Url[3].Methods = [urmGet, urmPost]);
          Check(parsed.Url[3].Options = [hpoNoFolderHtmlIndex, hpoReverseProxy, hpoRewriteHost]);
          Check(PosEx('"X-Policy-URI":"$request_uri"', ObjectToJson(parsed.Url[3])) > 0);
          Check(PosEx('"+Set-Cookie":["a=1","b=2"]', ObjectToJson(parsed.Url[3])) > 0);
          Check(PosEx('"?X-Policy-Default":"yes"', ObjectToJson(parsed.Url[3])) > 0);
          Check(PosEx('"X-Policy-Copy":"$http_user_agent"', ObjectToJson(parsed.Url[3])) > 0);
        end;
        for j := 0 to high(BAD_POLICY) do
        begin
          NewProxyFile('{"path":"/invalid","source":"' + ORIGIN +
            '","reverse-proxy":true,"request-headers":' + BAD_POLICY[j] + '}', name, 'hjson');
          bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
          TSynLog.Family.ExceptionIgnoreCurrentThread := true;
          try
            try
              parsed.AddFromFile(name);
              CheckUtf8(false, 'invalid header policy % should raise', [BAD_POLICY[j]]);
            except
              on E: EHttpProxyServer do
                Check(PosEx('entry 1', StringToUtf8(E.Message)) > 0);
            end;
          finally
            TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
          end;
          CheckEqual(length(parsed.Url), 4, 'invalid header policy leaves routes unchanged');
        end;
        NewProxyFile('{"path":"/invalid","source":"' + ORIGIN +
          '","reverse-proxy":true,"response-headers":' +
          '{"X-Ssl-Authenticated":"$ssl_client_verify"}}', name, 'hjson');
        bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
        TSynLog.Family.ExceptionIgnoreCurrentThread := true;
        try
          try
            parsed.AddFromFile(name);
            Check(false, 'TLS identity response header must remain reserved');
          except
            on E: EHttpProxyServer do
              Check(PosEx('entry 1', StringToUtf8(E.Message)) > 0);
          end;
        finally
          TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
        end;
        CheckEqual(length(parsed.Url), 4, 'invalid TLS response policy rolled back');
        NewProxyFile('['#10'{'#10'path: "/rollback"'#10 +
          'source: "' + ORIGIN + '"'#10'}'#10'{'#10 +
          'path: "/invalid"'#10'source: "' + ORIGIN + '"'#10 +
          'options: ["no-folder-index"]'#10'}'#10']', name, 'hjson');
        bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
        TSynLog.Family.ExceptionIgnoreCurrentThread := true;
        try
          try
            parsed.AddFromFile(name);
            Check(false, 'invalid HJson route should raise');
          except
            on E: EHttpProxyServer do
              Check(PosEx('entry 2', StringToUtf8(E.Message)) > 0);
          end;
        finally
          TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
        end;
        CheckEqual(length(parsed.Url), 4, 'HJson route rollback');
        // A failed normalization must not load a valid-looking partial prefix.
        NewProxyFile('{path: /invalid'#10'source: ' + ORIGIN + #10'}]', name, 'hjson');
        bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
        TSynLog.Family.ExceptionIgnoreCurrentThread := true;
        try
          try
            parsed.AddFromFile(name);
            Check(false, 'malformed HJson suffix should raise');
          except
            on E: EHttpProxyServer do
              CheckEqual(length(parsed.Url), 4, 'no partial normalized route');
          end;
        finally
          TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
        end;
      end;
      if KebabCase then
      begin
        NewProxyFile('{path: /redirect'#10'host: EXAMPLE.test'#10 +
          'redirect: "https://fixed.example$request_uri"'#10'return-status: 308'#10'}', name, 'hjson');
        CheckEqual(parsed.AddFromFile(name), 1, 'source-less HJson redirect');
        route := parsed.Url[high(parsed.Url)];
        CheckEqual(route.Host, 'EXAMPLE.test');
        CheckEqual(route.Redirect, 'https://fixed.example$request_uri');
        CheckEqual(route.ReturnStatus, 308);
        for j := 0 to 4 do
        begin
          case j of
            0: json := '{"path":"/invalid","host":"bad.test:443","return-status":403}';
            1: json := '{"path":"/invalid","redirect":"https://$http_host/a"}';
            2: json := '{"path":"/invalid","redirect":"/a","return-status":200}';
            3: json := '{"path":"/invalid","redirect":"/a","source":"http://localhost"}';
            4: json := '{"path":"/invalid","redirect":"/a","response-headers":{"Location":"/b"}}';
          end;
          NewProxyFile(json, name, 'hjson');
          bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
          TSynLog.Family.ExceptionIgnoreCurrentThread := true;
          try
            try
              parsed.AddFromFile(name);
              Check(false, 'invalid return route should raise');
            except
              on E: EHttpProxyServer do
                Check(PosEx('entry 1', StringToUtf8(E.Message)) > 0);
            end;
          finally
            TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
          end;
          CheckEqual(length(parsed.Url), 5, 'invalid return route rollback');
        end;
      end;
    finally
      parsed.Free;
      DeleteFile(name);
      if KebabCase then
        Rtti.ByClass[TTestProxyUrlSettings].Props.NameChangeCase(scNoTrim, true, true);
    end;
  end;

  procedure Expect(const method, uri: RawUtf8; expected: integer;
    const header: RawUtf8 = ''; const body: RawByteString = '');
  var
    status: integer;
    mime: RawUtf8;
  begin
    if body <> '' then
      mime := TEXT_CONTENT_TYPE;
    status := clt.Request(uri, method, 10000, header, body, mime);
    CheckUtf8(status = expected, '% % returned % but expected %',
      [method, uri, status, expected]);
  end;

begin
  // prepare the origin resources and the local folder to be served
  proxysmall := RandomWinAnsi(1000);      // below HttpDirectGetKB = blocking GET
  proxybig := RandomWinAnsi(300 shl 10);  // above = progressive background GET
  proxyfresh := 'version one';
  proxyfreshmod := 'Last-Modified: Wed, 21 Oct 2015 07:28:00 GMT';
  proxyget := 0;
  proxyhead := 0;
  proxyevent := 0;
  check(DirectoryExists(TempDir), 'tempdir proxy');
  root := EnsureDirectoryExists(TempDir + 'proxyroot');
  cache := TempDir + 'proxycache';
  cachefresh := TempDir + 'proxyfresh';
  cacheslow := TempDir + 'proxyslow';
  DirectoryDeleteAll(cache);      // from any previous run
  DirectoryDeleteAll(cachefresh);
  DirectoryDeleteAll(cacheslow);
  local := RandomWinAnsi(100 shl 10);     // above MemCache.MaxSizeKB
  Check(FileFromString('outside', TempDir + 'proxyoutside.txt'), 'outside file');
  Check(FileFromString(HELLO, root + 'hello.txt'), 'hello file');
  Check(FileFromString(local, root + 'local.bin'), 'local file');
  Check(FileFromString('secret', root + 'hidden.secret'), 'secret file');
  Check(FileFromString(INNER,
    EnsureDirectoryExists(root + 'sub') + 'inner.txt'), 'inner file');
  proxy := nil;
  clt := nil;
  srv := THttpServer.Create('8882', nil, nil, 'proxyorigin', 2);
  settings := TTestProxySettings.Create;
  try
    srv.OnRequest := DoProxyOriginRequest;
    srv.WaitStarted(10);
    // define one URI of each kind of source
    settings.Server.Port := '8883';
    settings.Server.ThreadCount := 2;
    settings.Server.ServerName := 'proxyfactory';
    settings.DiskCache.Path := cache;
    url := settings.AddFolder(root, 'static');
    // hpoRejectRange does not change local-file range handling
    url.Options := [hpoSendRemoteIPResponseHeader, hpoRejectRange,
                    hpoPublishMd5, hpoPublishSha256];
    url.RejectCsv := '*.secret';
    url := settings.AddFolder(root, 'flat');
    url.Options := [hpoNoSubFolder, hpoNoFolderHtmlIndex];
    settings.AddProxy(ORIGIN, 'remote').SetOptions([hpoSendRemoteIPResponseHeader]);
    settings.AddProxy('http://127.0.0.1:8882/files', 'noslash');
    url := settings.AddProxy(ORIGIN, 'slow');
    if fOwner.MultiThread then
      url.HttpLimitPerSecond := 1024 shl 10 // big.bin download at 1MB/s
    else
      url.HttpLimitPerSecond := 200 shl 10; // big.bin download takes 1.5 second
    url.DiskCache.Path := cacheslow;
    url := settings.AddProxy(ORIGIN, 'fresh');
    url.HttpHeadCacheSec := 0; // always ask the origin for its validator
    url.DiskCache.Path := cachefresh;
    url := settings.AddEvent(DoProxyEventRequest, 'event');
    url.Methods := [urmGet, urmPost];
    // #837: all URL helpers should call the virtual factory
    url := settings.AddFastCgi('fcgi://127.0.0.1:1/var/www', 'unused');
    url.SetOptions([hpoDisabled]); // no FastCGI application needed here
    fn := TempDir + 'proxyfactory.json';
    try
      if not CheckFailed(FileFromString(JsonEncode(['Path', '/json/*',
        'StripPrefix', '/json', 'Source', StringToUtf8(root), 'CustomValue', 42]), fn)) then
        CheckEqual(settings.AddFromFiles(TempDir, 'proxyfactory.json'), 1);
    finally
      DeleteFile(fn);
    end;
    CheckEqual(length(settings.Url), 9);
    CheckEqual(settings.Created, length(settings.Url));
    for i := 0 to high(settings.Url) do
      Check(settings.Url[i].ClassType = TTestProxyUrlSettings);
    url := settings.Url[high(settings.Url)];
    CheckEqual(url.Path, '/json/*');
    if not CheckFailed(url is TTestProxyUrlSettings) then
      CheckEqual(TTestProxyUrlSettings(url).CustomValue, 42);
    CheckEqual(url.HttpKeepAlive, 30); // inherited default
    CheckRouteNormalization;
    CheckRouteFile(false); // native RTTI defaults
    CheckRouteFile(true);  // application-selected kebab-case
    CheckRouteFile(false); // verify restoration of native names
    CheckRouteOptions(scNoTrim);
    CheckRouteOptions(scLowerCaseFirst);
    CheckRouteOptions(scKebabCase);
    CheckLocations;
    CheckRouteAuthentication;
    proxy := TTestProxyServer.Create(settings);
    Check(not proxy.FactoryAssignedServer, 'before Start');
    proxy.Start;
    Check(proxy.Server.ClassType = TTestProxyHttpServer, 'ClassType');
    Check(proxy.FactoryResult = proxy.Server, 'FactoryServer');
    Check(proxy.FactoryAssignedServer, 'after Start');
    Check(hsoNoXPoweredHeader in proxy.Server.Options);
    Check(not (hsoIncludeDateHeader in proxy.Server.Options));
    CheckEqual(proxy.Server.ServerName, 'proxyfactory');
    //settings.Server.Options := settings.Server.Options + [psoLogVerbose];
    clt := THttpClientSocket.Open('127.0.0.1', '8883');
    Expect('GET', '/json/hello.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'JSON route');
    // local folder: a small file is returned, then from the memory cache
    Expect('GET', '/static/hello.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'static');
    Expect('GET', '/static/hello.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'static again');
    CheckEqual(clt.HeaderGetValue('X-REMOTE-IP'), '127.0.0.1');
    validator := clt.HeaderGetValue('ETAG');
    if validator <> '' then
      validator := 'If-None-Match: ' + validator
    else
    begin
      validator := clt.HeaderGetValue('LAST-MODIFIED');
      if validator <> '' then
        validator := 'If-Modified-Since: ' + validator;
    end;
    if not CheckFailed(validator <> '', 'static has no validator') then
    begin
      Expect('GET', '/static/hello.txt', HTTP_NOTMODIFIED, validator);
      CheckEqual(clt.Content, '', 'static 304 has no body');
    end;
    Expect('HEAD', '/static/hello.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, '', 'static head has no body');
    CheckEqual(clt.ContentLength, length(HELLO), 'static head length');
    // local folder: a file above MemCache.MaxSizeKB, and a file in a sub-folder
    Expect('GET', '/static/local.bin', HTTP_SUCCESS);
    CheckEqual(length(clt.Content), length(local), 'static big length');
    CheckEqual(crc32cHash(clt.Content), crc32cHash(local), 'static big');
    Expect('GET', '/static/sub/inner.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, INNER, 'static sub');
    // local folder: HTML index, unknown, rejected and unsafe resources
    Expect('GET', '/static/', HTTP_SUCCESS);
    Check(PosEx('hello.txt', clt.Content) > 0, 'static index file');
    Check(PosEx('sub', clt.Content) > 0, 'static index folder');
    Expect('GET', '/static/missing.txt', HTTP_NOTFOUND);
    Expect('GET', '/static/hidden.secret', HTTP_FORBIDDEN);
    Check(PosEx('secret', clt.Content) = 0, 'static rejected content');
    // local folder: a query string is ignored, as with a remote URI
    Expect('GET', '/static/hello.txt?v=2', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'static query');
    Expect('GET', '/static/sub/inner.txt?v=2', HTTP_SUCCESS);
    CheckEqual(clt.Content, INNER, 'static sub query');
    Expect('GET', '/static/hidden.secret?v=2', HTTP_FORBIDDEN);
    // local folder: RejectCsv applies to the URI-decoded resource name
    Expect('GET', '/static/hell%6F.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'static encoded');
    Expect('GET', '/static/hello%2Etxt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'static encoded dot');
    Expect('GET', '/static/hidden%2Esecret', HTTP_FORBIDDEN);
    Check(PosEx('secret', clt.Content) = 0, 'static rejected %2E');
    Expect('GET', '/static/hidden.secre%74', HTTP_FORBIDDEN);
    Check(PosEx('secret', clt.Content) = 0, 'static rejected %74');
    Expect('GET', '/static/hidden.secret%00.txt', HTTP_FORBIDDEN);
    Check(PosEx('secret', clt.Content) = 0, 'static rejected %00');
    Expect('GET', '/static/..%2Fproxyoutside.txt', HTTP_FORBIDDEN);
    Check(PosEx('outside', clt.Content) = 0, 'static outside content');
    Expect('GET', '/static/sub/..%2F..%2Fproxyoutside.txt', HTTP_FORBIDDEN);
    Check(PosEx('outside', clt.Content) = 0, 'static sub outside content');
    // local folder: published hashes
    Expect('GET', '/static/hello.txt.sha256', HTTP_SUCCESS);
    CheckEqual(LowerCase(TrimU(clt.Content)), Sha256(HELLO), 'static sha256');
    Expect('GET', '/static/hello.txt.md5', HTTP_SUCCESS);
    CheckEqual(LowerCase(TrimU(clt.Content)), Md5(HELLO), 'static md5');
    Expect('GET', '/flat/hello.txt.sha256', HTTP_NOTFOUND); // not published
    // local folder: hpoNoSubFolder and hpoNoFolderHtmlIndex
    Expect('GET', '/flat/hello.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'flat');
    CheckEqual(clt.HeaderGetValue('X-REMOTE-IP'), '', 'no route IP leak');
    Expect('GET', '/flat/sub/inner.txt', HTTP_FORBIDDEN);
    Expect('GET', '/flat/', HTTP_NOTFOUND);
    // remote URI: a small resource is retrieved once, then served from cache
    gets := proxyget;
    Expect('GET', '/remote/small.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, proxysmall, 'remote small');
    Check(clt.HeaderGetValue('X-PROXY-NAME') <> '', 'remote proxy name');
    CheckEqual(proxyget, gets + 1, 'remote small get');
    Expect('GET', '/remote/small.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, proxysmall, 'remote small again');
    CheckEqual(clt.HeaderGetValue('X-REMOTE-IP'), '127.0.0.1');
    CheckEqual(proxyget, gets + 1, 'remote small cached');
    Expect('HEAD', '/remote/small.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, '', 'remote head has no body');
    CheckEqual(clt.ContentLength, length(proxysmall), 'remote head length');
    CheckEqual(proxyget, gets + 1, 'remote head cached');
    // remote URI: a big resource is progressively returned during its download
    gets := proxyget;
    Expect('HEAD', '/remote/big.bin', HTTP_SUCCESS);
    CheckEqual(clt.Content, '', 'remote big head has no body');
    CheckEqual(clt.ContentLength, length(proxybig), 'remote big head length');
    CheckEqual(proxyget, gets, 'remote big head makes no get');
    Expect('GET', '/remote/big.bin', HTTP_SUCCESS);
    CheckEqual(length(clt.Content), length(proxybig), 'remote big length');
    CheckEqual(crc32cHash(clt.Content), crc32cHash(proxybig), 'remote big');
    CheckEqual(proxyget, gets + 1, 'remote big get');
    endtix := GetTickCount64 + 5000;
    repeat
      found := false;
      files := FindFiles(cache);
      for i := 0 to high(files) do
        if files[i].Size = length(proxybig) then
          found := true;
      if found then
        break;
      SleepHiRes(10);
    until GetTickCount64 > endtix;
    Check(found, 'remote big in disk cache');
    Expect('GET', '/remote/big.bin', HTTP_SUCCESS);
    CheckEqual(crc32cHash(clt.Content), crc32cHash(proxybig), 'remote big again');
    CheckEqual(proxyget, gets + 1, 'remote big cached');
    // remote URI: the origin ETag is validated when it has no Last-Modified
    validator := clt.HeaderGetValue('ETAG');
    CheckEqual(validator, '"big-1"', 'remote big etag');
    Expect('GET', '/remote/big.bin', HTTP_NOTMODIFIED,
      'If-None-Match: ' + validator);
    CheckEqual(proxyget, gets + 1, 'remote big 304 from cache');
    // remote URI: origin errors are returned to the client
    Expect('GET', '/remote/missing', HTTP_NOTFOUND);
    Expect('GET', '/remote/error', HTTP_SERVERERROR);
    // remote URI: a Source with no trailing / is the very same origin folder
    Expect('GET', '/noslash/small.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, proxysmall, 'remote source with no trailing /');
    // remote URI: two clients share a single download of the same resource
    gets := proxyget;
    raw := TCrtSocket.Open('127.0.0.1', '8883', nlTcp, 10000);
    try
      raw.CreateSockIn; // needed for proper SockRecvLn() below
      raw.SockSend('GET /slow/big.bin HTTP/1.1');
      raw.SockSend('Host: 127.0.0.1:8883');
      raw.SockSendCRLF; // void line: end of headers
      raw.SockSendFlush;
      // wait for the background download of this first client to be started
      endtix := GetTickCount64 + 5000;
      while (proxyget = gets) and
            (GetTickCount64 < endtix) do
        SleepHiRes(1);
      CheckEqual(proxyget, gets + 1, 'slow first get');
      // the second client is served from the very same partial file
      Expect('GET', '/slow/big.bin', HTTP_SUCCESS);
      CheckEqual(length(clt.Content), length(proxybig), 'slow second length');
      CheckEqual(crc32cHash(clt.Content), crc32cHash(proxybig), 'slow second');
      CheckEqual(proxyget, gets + 1, 'slow single get');
      // the first client has received the whole content
      raw.SockRecvLn(line);
      CheckUtf8(PosEx(' 200 ', line) > 0, 'slow first status %', [line]);
      len := -1;
      repeat
        line := '';
        raw.SockRecvLn(line);
        if IdemPChar(pointer(line), 'CONTENT-LENGTH: ') then
          len := GetInteger(PUtf8Char(pointer(line)) + 16);
      until line = ''; // end of response headers
      CheckEqual(len, length(proxybig), 'slow first length');
      if len = length(proxybig) then
      begin
        first := raw.SockInRead(len);
        CheckEqual(crc32cHash(first), crc32cHash(proxybig), 'slow first');
      end;
    finally
      raw.Free;
    end;
    // remote URI: with no HEAD cache, a new validator means a new content
    Expect('GET', '/fresh/fresh.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'version one', 'fresh one');
    gets := proxyget;
    Expect('GET', '/fresh/fresh.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'version one', 'fresh one again');
    CheckEqual(proxyget, gets, 'fresh one cached');
    proxyfresh := 'version two';
    proxyfreshmod := 'Last-Modified: Thu, 22 Oct 2015 07:28:00 GMT';
    Expect('GET', '/fresh/fresh.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'version two', 'fresh two');
    // local folder: URI-encoded name, folder with no ending '/', and range
    Check(FileFromString('with space', root + 'hello world.txt'), 'space file');
    Expect('GET', '/static/hello%20world.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'with space', 'static encoded name');
    Expect('GET', '/static', HTTP_SUCCESS);
    Check(PosEx('hello.txt', clt.Content) > 0, 'static index with no slash');
    Expect('GET', '/static/local.bin', HTTP_PARTIALCONTENT, 'Range: bytes=10-109');
    Check(EqualBuf(clt.Content, copy(local, 11, 100)), 'static range');
    CheckEqual(clt.HeaderGetValue('X-REMOTE-IP'), '127.0.0.1');
    // remote URI: range and conditional requests on a cached resource
    Expect('GET', '/remote/big.bin', HTTP_PARTIALCONTENT, 'Range: bytes=10-109');
    Check(EqualBuf(clt.Content, copy(proxybig, 11, 100)), 'remote range');
    Expect('GET', '/remote/small.txt', HTTP_SUCCESS);
    validator := clt.HeaderGetValue('LAST-MODIFIED');
    if not CheckFailed(validator <> '', 'remote has no last-modified') then
      Expect('GET', '/remote/small.txt', HTTP_NOTMODIFIED,
        'If-Modified-Since: ' + validator);
    // event: the callback receives the path below its URI prefix
    Expect('GET', '/event/some/path', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'GET some/path', 'event get');
    Expect('POST', '/event/post', HTTP_SUCCESS, '', 'body');
    CheckEqual(clt.Content, 'POST post', 'event post');
    CheckEqual(proxyevent, 2, 'event calls');
    // methods which are not part of Settings.Methods are never executed
    Expect('PUT', '/event/put', HTTP_NOTFOUND, '', 'body');
    Expect('POST', '/static/hello.txt', HTTP_NOTFOUND, '', 'body');
    Expect('POST', '/remote/small.txt', HTTP_NOTFOUND, '', 'body');
    CheckEqual(proxyevent, 2, 'event not called');
    // shutdown while a throttled progressive download is still active
    FreeAndNil(clt);
    proxy.Stop; // complete existing workers before clearing disk cache
    DirectoryDeleteAll(cacheslow); // force a fresh /slow/big.bin download
    EnsureDirectoryExists(cacheslow);
    proxy.Start;
    gets := proxyget;
    raw := TCrtSocket.Open('127.0.0.1', '8883', nlTcp, 10000);
    try
      raw.SockSend('GET /slow/big.bin HTTP/1.1');
      raw.SockSend('Host: 127.0.0.1:8883');
      raw.SockSendCRLF;
      raw.SockSendFlush;
      endtix := GetTickCount64 + 5000;
      while (proxyget = gets) and
            (GetTickCount64 < endtix) do
        SleepHiRes(1);
      CheckEqual(proxyget, gets + 1, 'slow get before stop');
      proxy.Stop; // must join BackgroundGet before freeing fUrl/fPartials
    finally
      raw.Free;
    end;
    // restart with the same settings, without leaks or dangling workers
    proxy.Start;
    Check(proxy.Server.ClassType = TTestProxyHttpServer);
    Check(proxy.FactoryResult = proxy.Server);
    clt := THttpClientSocket.Open('127.0.0.1', '8883');
    Expect('GET', '/static/hello.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, HELLO, 'restarted static');
    // a cached resource is still served when its origin is not reachable
    Expect('GET', '/remote/big.bin', HTTP_SUCCESS); // refresh the HEAD cache
    FreeAndNil(srv);
    Expect('GET', '/remote/big.bin', HTTP_SUCCESS);
    CheckEqual(crc32cHash(clt.Content), crc32cHash(proxybig), 'origin down');
  finally
    clt.Free;
    proxy.Free;
    settings.Free;
    srv.Free;
  end;
end;

procedure TNetworkProtocols.DoFastCgiApp(Sender: TObject);
var
  srv, cli, slow: TCrtSocket;
  h: TFastCgiHeader;
  content, params, stdin: RawByteString;
  script, text: RawUtf8;
  resp: TSynTempAdder;
  len, stdinrecs, appstatus, protstatus: integer;
  pad: TByteToByte;
  endreq: array[0..15] of byte;
  log: TSynLog;
  ilog: ISynLog;

  function Param(const name: RawUtf8): RawUtf8;
  var
    p, e: PAnsiChar;
    nl, vl: cardinal;

    function NextLen: cardinal;
    begin
      if ord(p^) < 128 then
      begin
        result := ord(p^);
        inc(p);
      end
      else
      begin
        result := bswap32(PCardinal(p)^) and $7fffffff;
        inc(p, 4);
      end;
    end;

  begin
    result := '<none>';
    p := pointer(params);
    e := p + length(params);
    while p < e do
    begin
      nl := NextLen;
      vl := NextLen;
      if (nl = cardinal(length(name))) and
         CompareMem(p, pointer(name), nl) then
      begin
        FastSetString(result, p + nl, vl);
        exit;
      end;
      inc(p, nl + vl);
    end;
  end;

begin
  // a minimal FastCGI responder application, with one request per connection
  srv := Sender as TCrtSocket;
  slow := nil;
  try
    log := TSynLogTestLog.EnterLocal(ilog, self, 'DoFastCgiApp');
    repeat
      log.Log(sllTrace, 'before AcceptIncoming', self);
      cli := srv.AcceptIncoming(nil, {async=}false);
      if cli = nil then
        break; // the listening socket has been closed
      cli.Sock.SetLinger(-1); // disable blocking SO_LINGER especially on Windows
      resp.Init;
      try
        log.Log(sllTrace, 'AcceptIncoming=%', [cli], self);
        try
          // read the whole request
          params := '';
          stdin := '';
          stdinrecs := 0;
          repeat
            cli.SockRecv(@h, SizeOf(h));
            len := bswap16(h.ContentLen);
            FastNewRawByteString(content, len);
            if len <> 0 then
              cli.SockRecv(pointer(content), len);
            if h.PaddingLen <> 0 then
              cli.SockRecv(@pad, h.PaddingLen);
            case h.RecType of
              frtParams:
                Append(params, content);
              frtStdIn:
                if len = 0 then
                  break // a void record ends the request
                else
                begin
                  Append(stdin, content);
                  inc(stdinrecs);
                end;
            end;
          until false;
          LockedInc32(@fcgirequests);
          // compute the response from the script name
          script := Param('SCRIPT_NAME');
          appstatus := 0;
          protstatus := 0;
          if script = '/slow/x.php' then
          begin
            slow.Free;
            slow := cli; // never answer: closed when this application ends
            cli := nil;
            continue;
          end
          else if script = '/app/close.php' then
            continue // close with no response at all
          else if script = '/app/proto.php' then
            protstatus := 1 // FCGI_CANT_MPX_CONN with no output
          else if script = '/app/lf.php' then
            text := 'Status: 201 Created'#10'Content-Type: text/x-lf'#10 +
                    'X-Lf: yes'#10#10'lf body'
          else if script = '/app/redir.php' then
            text := 'Location: /other'#13#10#13#10
          else if script = '/app/internal.php' then
            text := 'Content-Type: ' + STATICFILE_CONTENT_TYPE + #10#10'not-a-file'
          else if script = '/app/status.php' then
            text := 'Status: invalid'#10#10
          else if script = '/app/info.php' then
            text := 'Status: 103 Early Hints'#10#10
          else if script = '/app/badheader.php' then
            text := 'X-Test: a'#13'b'#10#10
          else if script = '/app/hop.php' then
            text := 'Content-Type: text/plain'#10'X-Drop: hidden'#10 +
                    'Connection: x-drop'#10'X-Keep: yes'#10 +
                    'Keep-Alive: timeout=42'#10#10'ok'
          else if script = '/app/transfer.php' then
            text := 'Transfer-Encoding: chunked'#10#10'0'#13#10#13#10
          else if script = '/app/nohead.php' then
            text := 'no header at all'
          else if script = '/app/eof.php' then
          begin
            // the whole FastCGI stream is ?total bytes: 28 bytes of headers,
            // then the body, one stdout record and the void one (2 x 8 bytes)
            // and the end request record (16 bytes)
            text := 'Content-Type: text/plain'#13#10#13#10;
            Append(text, RawUtf8OfChar('x',
              GetInteger(pointer(Param('QUERY_STRING'))) - 28 - 32));
          end
          else if script = '/app/big.php' then
          begin
            text := 'Content-Type: application/octet-stream'#13#10#13#10;
            Append(text, pointer(fcgibig), length(fcgibig)); // no conversion
          end
          else
          begin
            if script = '/app/exit.php' then
              appstatus := 3
            else if script = '/app/stderr.php' then
              FastCgiAppendStream(resp, frtStdErr, 'warning', 7);
            Join(['Status: 200 OK'#13#10'Content-Type: text/plain'#13#10 +
                  'X-App: one'#13#10'Set-Cookie: a=b'#13#10#13#10,
                  Param('REQUEST_METHOD'), '|', Param('SCRIPT_FILENAME'), '|',
                  Param('PATH_INFO'), '|', Param('QUERY_STRING'), '|',
                  Param('HTTP_X_TEST'), '|', Param('HTTP_PROXY'), '|',
                  Param('HTTP_BAD_NAME'), '|', Param('CONTENT_LENGTH'), '|',
                  Param('CONTENT_TYPE'), '|',
                  UInt32ToUtf8(stdinrecs), '|',
                  CardinalToHexShort(crc32cHash(stdin)), '|',
                  UInt32ToUtf8(length(Param('HTTP_X_LONG'))), '|',
                  Param('DOCUMENT_ROOT'), '|', Param('REQUEST_URI'), '|',
                  Param('SERVER_PORT'), '|', Param('GATEWAY_INTERFACE'), '|',
                  Param('HTTP_HOST'), '|', Param('HTTP_USER_AGENT'), '|',
                  Param('HTTP_X_TEST_2'), '|', Param('SCRIPT_NAME')], text);
          end;
          if protstatus = 0 then
            FastCgiAppendStream(resp, frtStdOut, pointer(text), length(text));
          FillCharFast(endreq, SizeOf(endreq), 0);
          endreq[0] := FCGI_VERSION_1;
          endreq[1] := ord(frtEndRequest);
          endreq[3] := 1;  // RequestID = 1
          endreq[5] := 8;  // ContentLen = 8
          endreq[11] := appstatus;
          endreq[12] := protstatus;
          resp.Add(@endreq, SizeOf(endreq));
          log.Log(sllTrace, 'SendLow=%', [resp.Size], self);
          cli.SndLow(resp.Buffer, resp.Size);
        except
          // e.g. on connection closed by the client: accept the next one
        end;
      finally
        resp.Store.Done;
        cli.Free;
        log.Log(sllTrace, 'after cli.Free', self);
      end;
    until false;
  finally
    slow.Free;
  end;
end;

procedure TNetworkProtocols.DoHttpFastCgi(Sender: TObject);
var
  app, raw, peer: TCrtSocket;
  th: TLoggedWorkThread;
  settings, settings2: THttpProxyServerSettings;
  url: THttpProxyUrlSettings;
  proxy, proxy2: THttpProxyServer;
  clt, clt2: THttpClientSocket;
  buf, par: TSynTempAdder;
  resp: TFastCgiResponse;
  fcgi: TFastCgiAsyncConnections;
  fcgiuri: TUri;
  front: TFileName;
  s, ctype, headers, frontroot, frontsrc: RawUtf8;
  body, bin: RawByteString;
  status, i, n: integer;
  start: Int64;

  procedure Expect(const method, uri: RawUtf8; expected: integer;
    const header: RawUtf8 = ''; const content: RawByteString = '');
  var
    status: integer;
    mime: RawUtf8;
  begin
    if content <> '' then
      mime := 'application/x-test';
    status := clt.Request(uri, method, 10000, header, content, mime);
    CheckUtf8(status = expected, '% % returned % but expected %',
      [method, uri, status, expected]);
  end;

  function Field(index: integer): RawUtf8;
  begin
    result := GetCsvItem(pointer(clt.Content), index, '|');
  end;

  procedure ParseOutput(const output: RawUtf8; expected: boolean);
  begin
    ctype := '';
    FastSetRawByteString(body, pointer(output), length(output));
    CheckUtf8(FastCgiParseOutput(body, status, ctype, headers) = expected,
      'output %', [output]);
  end;

begin
  // FastCGI name/value pairs: lengths up to 127 use a single byte
  CheckEqual(SizeOf(TFastCgiHeader), 8, 'header');
  buf.Init;
  s := RawUtf8OfChar('n', 127);
  FastCgiAppendParam(buf, s, s);
  CheckEqual(buf.Size, 2 + 127 * 2, '127');
  Check(PWord(buf.Buffer)^ = $7f7f, '127 as bytes');
  buf.Size := 0;
  s := RawUtf8OfChar('n', 128);
  FastCgiAppendParam(buf, s, s);
  CheckEqual(buf.Size, 8 + 128 * 2, '128');
  Check(PCardinal(buf.Buffer)^ = $80000080, '128 name as 31-bit');
  Check(PCardinalArray(buf.Buffer)^[1] = $80000080, '128 value as 31-bit');
  // FastCGI streams: records of 65535 bytes at most, then a void record
  buf.Size := 0;
  FastCgiAppendStream(buf, frtStdIn, nil, 0);
  CheckEqual(buf.Size, 8, 'void stream');
  bin := RandomWinAnsi(65536);
  buf.Size := 0;
  FastCgiAppendStream(buf, frtStdIn, pointer(bin), 65535);
  CheckEqual(buf.Size, 8 + 65535 + 8, '65535 as one record');
  Check(PFastCgiHeader(buf.Buffer)^.ContentLen = $ffff, '65535 len');
  buf.Size := 0;
  FastCgiAppendStream(buf, frtStdIn, pointer(bin), 65536);
  CheckEqual(buf.Size, 8 + 65535 + 8 + 1 + 8, '65536 as two records');
  // a whole request: begin, params stream, stdin stream
  par.Init;
  FastCgiAppendParam(par, 'A', 'b');
  buf.Size := 0;
  FastCgiAppendRequest(buf, par.Buffer, par.Size, 'body');
  par.Store.Done;
  CheckEqual(buf.Size, (8 + 8) + (8 + 4 + 8) + (8 + 4 + 8), 'request');
  Check(PFastCgiHeader(buf.Buffer)^.RecType = frtBeginRequest, 'begin');
  Check(PFastCgiHeader(buf.Buffer)^.RequestID = $0100, 'request id 1');
  Check(CompareMem(PAnsiChar(buf.Buffer) + 8, PAnsiChar(#0#1#0#0#0#0#0#0), 8),
    'responder role with no flag');
  // decode a response sent byte by byte, with padding and an unknown record
  buf.Size := 0;
  buf.AddHex('010600010005030068656C6C6F000000'); // stdout 'hello' + padding
  buf.AddHex('010B0001000200003F3F');             // unknowntype '??'
  buf.AddHex('0107000100030000657272');           // stderr 'err'
  buf.AddHex('0106000100000000');                 // endofstdout
  buf.AddHex('01030001000800000102030400000000'); // endrequest
  buf.AddShort('trailing');                       // never consumed
  resp.Init;
  s := '';
  n := 0;
  for i := 0 to buf.Size - 1 do
  begin
    Append(s, PAnsiChar(buf.Buffer) + i, 1);
    status := resp.Parse(pointer(s), length(s));
    if not CheckFailed(status >= 0, 'parse') then
    begin
      delete(s, 1, status);
      inc(n, status);
    end;
  end;
  Check(resp.Done, 'done');
  CheckEqual(n, buf.Size - 8, 'whole records consumed');
  buf.Store.Done;
  CheckEqual(resp.Output, 'hello', 'stdout');
  CheckEqual(resp.Error, 'err', 'stderr');
  Check(resp.AppStatus = $01020304, 'app status');
  CheckEqual(resp.ProtocolStatus, 0, 'protocol status');
  resp.Init;
  CheckEqual(resp.Parse(#2#6#0#1#0#0#0#0, 8), -1, 'unknown version');
  resp.Init;
  CheckEqual(resp.Parse(#1#3#0#1#0#4#0#0#0#0#0#0, 12), -1, 'short end request');
  resp.Init;
  CheckEqual(resp.Parse(#1#6#0#1#0#5#0#0'hel', 11), 0, 'incomplete record');
  Check(not resp.Done, 'not done');
  // CGI output: headers ended by LF or CRLF, then the body
  ParseOutput('Content-Type: text/plain'#13#10'X-One: 1'#13#10#13#10'body', true);
  CheckEqual(status, HTTP_SUCCESS, 'default status');
  CheckEqual(ctype, 'text/plain', 'crlf type');
  CheckEqual(headers, 'X-One: 1', 'crlf headers');
  CheckEqual(body, 'body', 'crlf body');
  ParseOutput('Status: 404 Not Found'#10'content-type:text/html'#10 +
    'X-One: 1'#10'X-Two: 2'#10'Content-Length: 99'#10#10'b'#10#10'c', true);
  CheckEqual(status, HTTP_NOTFOUND, 'lf status');
  CheckEqual(ctype, 'text/html', 'lf type');
  CheckEqual(headers, 'X-One: 1'#13#10'X-Two: 2', 'lf headers');
  CheckEqual(body, 'b'#10#10'c', 'lf body');
  ParseOutput('Location: /other'#13#10#13#10, true);
  CheckEqual(status, HTTP_FOUND, 'location status');
  CheckEqual(headers, 'Location: /other', 'location header');
  CheckEqual(body, '', 'location body');
  ParseOutput('Status: 301'#10'Location: /moved'#10#10, true);
  CheckEqual(status, HTTP_MOVEDPERMANENTLY, 'explicit status');
  ParseOutput(#10'only a body', true);
  CheckEqual(body, 'only a body', 'no header');
  ParseOutput('', false);
  ParseOutput('Content-Type: text/plain'#13#10'body', false); // no void line
  ParseOutput('not a header'#10#10'body', false);
  ParseOutput(': no name'#10#10'body', false);
  ParseOutput('Status: 99'#10#10'body', false);
  ParseOutput('Status: 600'#10#10'body', false);
  ParseOutput('Content-Type: ' + STATICFILE_CONTENT_TYPE + #10#10'not-a-file', false);
  ParseOutput('Content-Type: ' + NORESPONSE_CONTENT_TYPE + #10#10, false);
  ParseOutput('Content-Type: !other'#10#10, false);
  ParseOutput('content-type:'#9 + STATICFILE_CONTENT_TYPE + #10#10, false);
  ParseOutput('Status: '#10#10, false);
  ParseOutput('Status: invalid'#10#10, false);
  ParseOutput('Status: invalid'#10'Location: /other'#10#10, false);
  ParseOutput('Status: 0200'#10#10, false);
  ParseOutput('Status: 2000'#10#10, false);
  ParseOutput('Status: 200OK'#10#10, false);
  ParseOutput('Status: 2x0'#10#10, false);
  ParseOutput('Status: 103 Early Hints'#10#10, false);
  ParseOutput('Status: 199'#10#10, false);
  ParseOutput('Status: 200'#10#10, true);
  CheckEqual(status, HTTP_SUCCESS);
  ParseOutput('Status:'#9'201 Created'#10#10, true);
  CheckEqual(status, HTTP_CREATED);
  ParseOutput('Status: 599'#10#10, true);
  CheckEqual(status, 599);
  ParseOutput('!#$%&''*+-.^_`|~0123456789ABCabc: yes'#10#10, true);
  CheckEqual(headers, '!#$%&''*+-.^_`|~0123456789ABCabc: yes');
  ParseOutput('Bad/Name: value'#10#10, false);
  ParseOutput('Bad Name: value'#10#10, false);
  ParseOutput('X-Test : value'#10#10, false);
  ParseOutput('X-Test: a'#0'b'#10#10, false);
  ParseOutput('X-Test: a'#13'b'#10#10, false);
  ParseOutput('X-Test: a'#127'b'#10#10, false);
  ParseOutput('X-Test: a'#9'b'#10#10, true);
  CheckEqual(headers, 'X-Test: a'#9'b');
  ParseOutput('Status: 200'#10'status: 201'#10#10, false);
  ParseOutput('Content-Type: text/plain'#10'content-type: text/html'#10#10, false);
  ParseOutput('Content-Length: 1'#10'Content-Length: 1'#10#10'x', false);
  ParseOutput('Location: /one'#10'Location: /two'#10#10, false);
  ParseOutput('Set-Cookie: a=1'#10'Set-Cookie: b=2'#10#10, true);
  CheckEqual(headers, 'Set-Cookie: a=1'#13#10'Set-Cookie: b=2');
  // hop-by-hop response fields, including extension fields named by Connection
  ParseOutput('X-Drop: first'#10'Connection: close, x-drop , '#9'X-Other'#10 +
    'X-DROP: second'#10'connection: , X-Late, , X-Drop'#10 +
    'x-other: hidden'#10'X-LATE: hidden'#10'X-Drop-Extra: kept'#10 +
    'Set-Cookie: a=1'#10'Set-Cookie: b=2'#10#10'body', true);
  CheckEqual(status, HTTP_SUCCESS);
  CheckEqual(headers, 'X-Drop-Extra: kept'#13#10 +
    'Set-Cookie: a=1'#13#10'Set-Cookie: b=2');
  CheckEqual(body, 'body');
  ParseOutput('Connection: keep-alive'#10'Keep-Alive: timeout=5'#10 +
    'Proxy-Connection: keep-alive'#10'TE: trailers'#10'T trailer: bad'#10#10,
    false); // even discarded fields must have valid syntax
  ParseOutput('Connection: keep-alive'#10'Keep-Alive: timeout=5'#10 +
    'Proxy-Connection: keep-alive'#10'TE: trailers'#10'Trailer: X-Sum'#10 +
    'Upgrade: websocket'#10'Proxy-Authenticate: Basic realm="proxy"'#10 +
    'Proxy-Authorization: Basic abc'#10#10'body', true);
  CheckEqual(headers, '');
  CheckEqual(body, 'body');
  ParseOutput('Connection: bad name'#10#10, false);
  ParseOutput('Connection: x/y'#10#10, false);
  ParseOutput('Connection: Status'#10'Status: 200'#10#10, false);
  ParseOutput('Connection: Content-Type'#10'Content-Type: text/plain'#10#10, false);
  ParseOutput('Connection: Content-Length'#10'Content-Length: 1'#10#10'x', false);
  ParseOutput('Location: /other'#10'Connection: Location'#10#10, false);
  ParseOutput('Connection: Content-Encoding'#10'Content-Encoding: gzip'#10#10, false);
  ParseOutput('Transfer-Encoding: chunked'#10#10'0'#13#10#13#10, false);
  ParseOutput('Content-Encoding: gzip'#10#10'body', true);
  CheckEqual(headers, 'Content-Encoding: gzip');
  ParseOutput('X-Test: ' + RawUtf8OfChar('x', (64 shl 10) - 10) + #10#10, true);
  ParseOutput('X-Test: ' + RawUtf8OfChar('x', (64 shl 10) - 9) + #10#10, false);
  ParseOutput('Content-Type: text/plain'#10#10 +
    RawUtf8OfChar('x', 64 shl 10), true);
  CheckEqual(length(body), 64 shl 10, 'header limit excludes body');
  // end-to-end: a FastCGI application behind a THttpProxyServer
  fcgibig := RandomWinAnsi(200 shl 10); // sent back as several records
  fcgirequests := 0;
  clt := nil;
  proxy := nil;
  th := nil;
  app := nil;
  settings := THttpProxyServerSettings.Create;
  try
    app := TCrtSocket.Bind('127.0.0.1:8880');
    th := TLoggedWorkThread.Create(TSynLog, 'fcgiapp', app,
      DoFastCgiApp, {suspended=}false, {ManualWaitForAndFree=}true);
    settings.Server.Port := '8881';
    settings.Server.ThreadCount := 2;
    settings.AddFastCgi('fcgi://127.0.0.1:8880/var/www', 'app');
    url := settings.AddFastCgi('fcgi://127.0.0.1:8880/var/www', 'slow');
    url.FastCgiTimeoutSec := 1;
    url := settings.AddFastCgi('fcgi://127.0.0.1:8880/var/www', 'getonly');
    url.Methods := [urmGet];
    // WSGI uses the same FastCGI backend, with virtual SCRIPT_NAME/PATH_INFO.
    url := settings.AddFastCgi('fcgi://127.0.0.1:8880', 'api');
    url.SetOptions([hpoFastCgiWsgi]);
    // front controller: a real folder, with static files and index scripts
    front := EnsureDirectoryExists(TempDir + 'fcgifront');
    frontroot := StringReplaceChars(
      StringToUtf8(ExcludeTrailingPathDelimiter(front)), '\', '/');
    if frontroot[1] = '/' then
      frontsrc := 'fcgi://127.0.0.1:8880' + frontroot
    else
      frontsrc := 'fcgi://127.0.0.1:8880/' + frontroot; // e.g. 'c:/...'
    Check(FileFromString('robots', front + 'robots.txt'), 'robots');
    Check(FileFromString('icon', front + 'favicon.ico'), 'favicon');
    Check(FileFromString('<?php', front + 'index.php'), 'index');
    Check(FileFromString('js',
      EnsureDirectoryExists(front + 'assets') + 'app.js'), 'js');
    Check(FileFromString('<?php',
      EnsureDirectoryExists(front + 'blog') + 'index.php'), 'blog index');
    EnsureDirectoryExists(front + 'sub'); // a folder with no index script
    settings.AddFastCgi(frontsrc, 'front').FastCgiIndex := 'index.php';
    proxy := THttpProxyServer.Create(settings);
    proxy.Start;
    clt := THttpClientSocket.Open('127.0.0.1', '8881');
    clt.OnLog := TSynLogTestLog.DoLog;
    // the CGI variables, with the script located before the PATH_INFO
    Expect('GET', '/app/echo.php/extra/info?x=1&y=2', HTTP_SUCCESS,
      'X-Test: hello'#13#10'Proxy: evil'#13#10'Bad_Name: v'#13#10'x-test-2:two');
    CheckEqual(Field(0), 'GET', 'method');
    CheckEqual(Field(1), '/var/www/echo.php', 'script filename');
    CheckEqual(Field(2), '/extra/info', 'path info');
    CheckEqual(Field(3), 'x=1&y=2', 'query string');
    CheckEqual(Field(4), 'hello', 'header');
    CheckEqual(Field(5), '<none>', 'no HTTP_PROXY');
    CheckEqual(Field(6), '<none>', 'no header with underscore');
    CheckEqual(Field(7), '<none>', 'no content length');
    CheckEqual(Field(9), '0', 'no stdin record');
    CheckEqual(Field(12), '/var/www', 'document root');
    CheckEqual(Field(13), '/app/echo.php/extra/info?x=1&y=2', 'request uri');
    CheckEqual(Field(14), '8881', 'server port');
    CheckEqual(Field(15), 'CGI/1.1', 'gateway');
    CheckEqual(Field(16), '127.0.0.1:8881', 'host header');
    Check(Field(17) <> '<none>', 'user agent');
    CheckEqual(Field(18), 'two', 'header name in upper case with no space');
    CheckEqual(Field(19), '/app/echo.php', 'script name');
    CheckEqual(clt.ContentType, 'text/plain', 'content type');
    CheckEqual(clt.HeaderGetValue('X-APP'), 'one', 'custom header');
    CheckEqual(clt.HeaderGetValue('SET-COOKIE'), 'a=b', 'cookie');
    Expect('GET', '/app/sub/echo.php', HTTP_SUCCESS);
    CheckEqual(Field(1), '/var/www/sub/echo.php', 'sub folder');
    CheckEqual(Field(2), '<none>', 'no path info');
    CheckEqual(Field(3), '', 'void query string');
    Expect('HEAD', '/app/echo.php', HTTP_SUCCESS);
    CheckEqual(clt.Content, '', 'head has no body');
    // header value lengths around the 127 / 128 encoding limit
    Expect('GET', '/app/echo.php', HTTP_SUCCESS,
      'X-Long: ' + RawUtf8OfChar('v', 127));
    CheckEqual(Field(11), '127', '127 bytes value');
    Expect('GET', '/app/echo.php', HTTP_SUCCESS,
      'X-Long: ' + RawUtf8OfChar('v', 128));
    CheckEqual(Field(11), '128', '128 bytes value');
    // request body: void, then around the 65535 bytes record limit
    Expect('POST', '/app/echo.php', HTTP_SUCCESS);
    CheckEqual(Field(0), 'POST', 'post');
    CheckEqual(Field(7), '<none>', 'void body length');
    CheckEqual(Field(9), '0', 'void body record');
    SetLength(bin, 65535);
    Expect('POST', '/app/echo.php', HTTP_SUCCESS, '', bin);
    CheckEqual(Field(7), '65535', '65535 length');
    CheckEqual(Field(8), 'application/x-test', 'body type');
    CheckEqual(Field(9), '1', '65535 as one record');
    CheckEqual(Field(10), CardinalToHexShort(crc32cHash(bin)), '65535 body');
    bin := RandomWinAnsi(65536);
    Expect('PUT', '/app/echo.php', HTTP_SUCCESS, '', bin);
    CheckEqual(Field(0), 'PUT', 'put');
    CheckEqual(Field(7), '65536', '65536 length');
    CheckEqual(Field(9), '2', '65536 as two records');
    CheckEqual(Field(10), CardinalToHexShort(crc32cHash(bin)), '65536 body');
    // CGI headers ended by LF, explicit status, redirection
    Expect('GET', '/app/lf.php', HTTP_CREATED);
    CheckEqual(clt.Content, 'lf body', 'lf body');
    CheckEqual(clt.ContentType, 'text/x-lf', 'lf type');
    CheckEqual(clt.HeaderGetValue('X-LF'), 'yes', 'lf header');
    Expect('GET', '/app/redir.php', HTTP_FOUND);
    CheckEqual(clt.HeaderGetValue('LOCATION'), '/other', 'location');
    // a response sent as several records
    Expect('GET', '/app/big.php', HTTP_SUCCESS);
    CheckEqual(length(clt.Content), length(fcgibig), 'big length');
    CheckEqual(crc32cHash(clt.Content), crc32cHash(fcgibig), 'big');
    // a response which fills exactly the 32KB reading buffer of the proxy
    // just before the application closes the connection - see #804
    for i := 1 to 3 do
    begin
      Expect('GET', '/app/eof.php?32768', HTTP_SUCCESS);
      CheckEqual(length(clt.Content), 32768 - 28 - 32, 'eof 32KB');
      Expect('GET', '/app/eof.php?65536', HTTP_SUCCESS);
      CheckEqual(length(clt.Content), 65536 - 28 - 32, 'eof 64KB');
    end;
    // the output is sent back whatever the application exit code or stderr is
    Expect('GET', '/app/exit.php', HTTP_SUCCESS);
    CheckEqual(Field(0), 'GET', 'exit code');
    Expect('GET', '/app/stderr.php', HTTP_SUCCESS);
    CheckEqual(Field(0), 'GET', 'stderr');
    Expect('GET', '/app/hop.php', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'ok');
    CheckEqual(clt.HeaderGetValue('X-DROP'), '');
    CheckEqual(clt.HeaderGetValue('X-KEEP'), 'yes');
    // invalid responses from the application
    Expect('GET', '/app/transfer.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/proto.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/internal.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/status.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/info.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/badheader.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/nohead.php', HTTP_BADGATEWAY);
    Expect('GET', '/app/close.php', HTTP_BADGATEWAY);
    // new incoming connections, once the closed FastCGI connections reached
    // the second generation of their GC: should be answered as usual
    for i := 1 to 3 do
      Expect('GET', '/app/echo.php', HTTP_SUCCESS);
    // create a recyclable incoming HTTP connection to trigger GC2Ready
    clt2 := THttpClientSocket.Open('127.0.0.1', '8881');
    try
      CheckEqual(clt2.Get('/app/echo.php', 0), HTTP_SUCCESS);
    finally
      clt2.Free;
    end;
    // the server main thread may idle up to 500ms, then its GC keeps the closed
    // instances 100ms in the first generation
    Check(proxy.Server.Async.GC2Ready({EndTix=}GetTickSec + 3), 'gcready');
    for i := 1 to 5 do
    begin
      raw := TCrtSocket.Open('127.0.0.1', '8881', nlTcp, 5000);
      try
        raw.SockSend('GET /app/echo.php HTTP/1.0');
        raw.SockSendCRLF;
        raw.SockSendFlush;
        s := '';
        try
          raw.CreateSockIn;
          raw.SockRecvLn(s);
        except
          s := ''; // closed with no response
        end;
        CheckUtf8(PosEx(' 200 ', s) > 0, 'new connection %: %', [i, s]);
      finally
        raw.Free;
      end;
    end;
    // no script or unsafe path: the application is not even called
    n := fcgirequests;
    Expect('GET', '/app/noscript', HTTP_NOTFOUND);
    Expect('GET', '/app/', HTTP_NOTFOUND);
    Expect('GET', '/app/a%2F..%2F..%2Fecho.php', HTTP_NOTFOUND);
    Expect('GET', '/app/..%2Fecho.php', HTTP_NOTFOUND);
    Expect('GET', '/app/echo.php/..', HTTP_NOTFOUND);
    Expect('GET', '/app/echo.php/a%3Ab', HTTP_NOTFOUND);
    Expect('GET', '/app/sub%5Cecho.php', HTTP_NOTFOUND);
    Expect('GET', '/app/%2Fecho.php', HTTP_NOTFOUND);
    Expect('GET', '/app/echo.php%00.txt', HTTP_NOTFOUND);
    Expect('POST', '/getonly/echo.php', HTTP_NOTFOUND, '', 'body');
    CheckEqual(fcgirequests, n, 'application not called');
    Expect('GET', '/getonly/echo.php', HTTP_SUCCESS);
    CheckEqual(Field(1), '/var/www/echo.php', 'get only');
    // dots are fine within a name, and the path is URI-decoded
    Expect('GET', '/app/a..b/..c.php/d', HTTP_SUCCESS);
    CheckEqual(Field(1), '/var/www/a..b', 'dots in name');
    CheckEqual(Field(2), '/..c.php/d', 'dots in path info');
    Expect('GET', '/app/my%20echo.php/x%2By+z', HTTP_SUCCESS);
    CheckEqual(Field(1), '/var/www/my echo.php', 'decoded script');
    CheckEqual(Field(2), '/x+y+z', 'decoded path info');
    // WSGI mapping: no physical script is needed and PHP mode is unchanged
    Expect('GET', '/api', HTTP_SUCCESS);
    CheckEqual(Field(19), '/api', 'wsgi root script name');
    CheckEqual(Field(2), '', 'wsgi root path info');
    CheckEqual(Field(1), '<none>', 'wsgi no script filename');
    CheckEqual(Field(12), '<none>', 'wsgi no document root');
    Expect('GET', '/api/', HTTP_SUCCESS);
    CheckEqual(Field(19), '/api', 'wsgi slash script name');
    CheckEqual(Field(2), '/', 'wsgi slash path info');
    Expect('GET', '/api/users/42?full=1&active=1', HTTP_SUCCESS,
      'X-Test: wsgi');
    CheckEqual(Field(0), 'GET', 'wsgi method');
    CheckEqual(Field(1), '<none>', 'wsgi no physical script');
    CheckEqual(Field(2), '/users/42', 'wsgi route path info');
    CheckEqual(Field(3), 'full=1&active=1', 'wsgi query');
    CheckEqual(Field(4), 'wsgi', 'wsgi custom header');
    CheckEqual(Field(13), '/api/users/42?full=1&active=1', 'wsgi request uri');
    CheckEqual(Field(19), '/api', 'wsgi mounted script name');
    Expect('GET', '/api/route.py/next', HTTP_SUCCESS);
    CheckEqual(Field(1), '<none>', 'wsgi route is not a file');
    CheckEqual(Field(2), '/route.py/next', 'wsgi dot in route');
    Expect('GET', '/api/a%20b/x%2By+z', HTTP_SUCCESS);
    CheckEqual(Field(2), '/a b/x+y+z', 'wsgi decoded path');
    bin := 'hello wsgi';
    Expect('POST', '/api/submit?mode=json', HTTP_SUCCESS, '', bin);
    CheckEqual(Field(0), 'POST', 'wsgi post method');
    CheckEqual(Field(2), '/submit', 'wsgi post path');
    CheckEqual(Field(3), 'mode=json', 'wsgi post query');
    CheckEqual(Field(7), '10', 'wsgi post length');
    CheckEqual(Field(8), 'application/x-test', 'wsgi post content type');
    CheckEqual(Field(9), '1', 'wsgi post stdin records');
    CheckEqual(Field(10), CardinalToHexShort(crc32cHash(bin)),
      'wsgi post stdin content');
    n := fcgirequests;
    Expect('GET', '/api/a%00b', HTTP_NOTFOUND);
    CheckEqual(fcgirequests, n, 'wsgi NUL must not reach the application');
    Expect('GET', '/app/echo.php', HTTP_SUCCESS);
    CheckEqual(Field(1), '/var/www/echo.php', 'php script mapping unchanged');
    // front controller: existing files are returned with no application call
    n := fcgirequests;
    Expect('GET', '/front/robots.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'robots', 'static file');
    Expect('HEAD', '/front/robots.txt', HTTP_SUCCESS);
    CheckEqual(clt.Content, '', 'static head');
    Expect('GET', '/front/assets/app.js', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'js', 'static file in a sub folder');
    Expect('POST', '/front/robots.txt', HTTP_NOTALLOWED, '', 'body');
    Expect('GET', '/front/%2e%2e/fcgifront/robots.txt', HTTP_NOTFOUND);
    Expect('GET', '/front/a%2F..%2F..%2Findex.php', HTTP_NOTFOUND);
    Expect('GET', '/front/index.php%00.txt', HTTP_NOTFOUND);
    CheckEqual(fcgirequests, n, 'static or unsafe: application not called');
    // front controller: a script path is sent as usual, never as a file
    Expect('GET', '/front/index.php', HTTP_SUCCESS);
    CheckEqual(Field(0), 'GET', 'script is not returned as a file');
    CheckEqual(Field(19), '/front/index.php', 'front index script');
    Expect('GET', '/front/info.php/extra', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/info.php', 'front script');
    CheckEqual(Field(2), '/extra', 'front script path info');
    Expect('GET', '/front/lib.v2/x.php', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/lib.v2/x.php', 'script in a dotted folder');
    Expect('GET', '/front/INDEX.PHP', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/INDEX.PHP', 'case insensitive extension');
    // front controller: any other path is sent to the index script
    Expect('GET', '/front/page?x=1', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/index.php', 'front script name');
    CheckEqual(Field(1), frontroot + '/index.php', 'front script filename');
    CheckEqual(Field(2), '<none>', 'front no path info');
    CheckEqual(Field(3), 'x=1', 'front query string');
    CheckEqual(Field(13), '/front/page?x=1', 'front request uri');
    Expect('GET', '/front/user/john.doe', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/index.php', 'dot in a route');
    Expect('POST', '/front/form', HTTP_SUCCESS, '', 'posted');
    CheckEqual(Field(0), 'POST', 'front post');
    CheckEqual(Field(19), '/front/index.php', 'front post script');
    Expect('GET', '/front/blog/', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/blog/index.php', 'folder index script');
    Expect('GET', '/front/sub/', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/index.php', 'folder with no index script');
    Expect('GET', '/front/sub', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/index.php', 'folder name as a route');
    Expect('GET', '/front/', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/index.php', 'front root');
    Expect('GET', '/front', HTTP_SUCCESS);
    CheckEqual(Field(19), '/front/index.php', 'front root with no slash');
    // front controller at the root: the application has its own favicon.ico
    settings2 := THttpProxyServerSettings.Create;
    try
      settings2.Server.Port := '8879'; // not used by any other test
      settings2.Server.ThreadCount := 2;
      settings2.AddFastCgi(frontsrc, '').FastCgiIndex := 'index.php';
      proxy2 := THttpProxyServer.Create(settings2);
      try
        proxy2.Start;
        FreeAndNil(clt);
        clt := THttpClientSocket.Open('127.0.0.1', '8879');
        n := fcgirequests;
        Expect('GET', '/favicon.ico', HTTP_SUCCESS);
        CheckEqual(clt.Content, 'icon', 'application favicon');
        Expect('GET', '/robots.txt', HTTP_SUCCESS);
        CheckEqual(clt.Content, 'robots', 'static file at the root');
        CheckEqual(fcgirequests, n, 'root static files');
        Expect('GET', '/', HTTP_SUCCESS);
        CheckEqual(Field(19), '/index.php', 'root index script');
        Expect('GET', '/page?id=3', HTTP_SUCCESS);
        CheckEqual(Field(19), '/index.php', 'root front controller');
        CheckEqual(Field(13), '/page?id=3', 'root request uri');
        FreeAndNil(clt);
      finally
        proxy2.Free;
      end;
    finally
      settings2.Free;
    end;
    // a request sent just after Idle() got its timestamp has not expired
    Check(fcgiuri.From('fcgi://127.0.0.1:8871'), 'idle uri');
    raw := TCrtSocket.Bind('127.0.0.1:8871'); // an application with no answer
    fcgi := TFastCgiAsyncConnections.Create(
      proxy.Server, fcgiuri, {timeoutsec=}1, nil);
    peer := nil;
    try
      start := GetTickCount64;
      Check(fcgi.Send({http=}0, @start, SizeOf(start)), 'idle send');
      peer := raw.AcceptIncoming(nil, {async=}false);
      peer.SockRecv(@start, SizeOf(start));
      fcgi.Idle(start - 100);
      Check(peer.SockReceivePending(20) = cspNoData, 'idle before send');
      fcgi.Idle(start + 5000);
      Check(peer.SockReceivePending(5000) <> cspNoData, 'idle timeout');
    finally
      peer.Free;
      fcgi.Free;
      raw.Free;
    end;
    clt := THttpClientSocket.Open('127.0.0.1', '8881');
    if not fOwner.MultiThread then
    begin
      // an application which never answers (not validated in --multithread path)
      start := GetTickCount64;
      Expect('GET', '/slow/x.php', HTTP_GATEWAYTIMEOUT);
      Check(GetTickCount64 - start >= 900, 'timeout delay');
      Expect('GET', '/app/echo.php', HTTP_SUCCESS); // the other requests still work
      CheckEqual(Field(0), 'GET', 'after timeout');
      // stop the proxy while a request is still waiting for its application
      FreeAndNil(clt);
      n := fcgirequests;
      raw := TCrtSocket.Open('127.0.0.1', '8881', nlTcp, 10000);
      try
        raw.SockSend('GET /slow/x.php HTTP/1.1');
        raw.SockSend('Host: 127.0.0.1:8881');
        raw.SockSendCRLF;
        raw.SockSendFlush;
        start := GetTickCount64 + 5000;
        while (fcgirequests = n) and
              (GetTickCount64 < start) do
          SleepHiRes(1);
        CheckEqual(fcgirequests, n + 1, 'pending request');
        proxy.Stop;
      finally
        raw.Free;
      end;
    end
    else
    begin
      FreeAndNil(clt);
      proxy.Stop;
    end;
    // restart with the same settings
    proxy.Start;
    clt := THttpClientSocket.Open('127.0.0.1', '8881');
    Expect('GET', '/app/echo.php', HTTP_SUCCESS);
    CheckEqual(Field(0), 'GET', 'restarted');
    // an application which is not reachable any more
    app.Close;
    th.WaitFor;
    Expect('GET', '/app/echo.php', HTTP_BADGATEWAY);
  finally
    clt.Free;
    proxy.Free;
    settings.Free;
    if app <> nil then
      app.Close;
    if th <> nil then
    begin
      th.WaitFor;
      th.Free;
    end;
    app.Free;
  end;
end;

type
  TTestCgiProxyServer = class(THttpProxyServer)
  public
    procedure ReapCgi;
  end;

procedure TTestCgiProxyServer.ReapCgi;
begin
  CgiReap(false);
end;

procedure TNetworkProtocols.DoHttpCgi(Sender: TObject);
const
  PORT = '18879';
  POSIX_PYTHON = '/usr/bin/python3';
  APP = '/cgi/test.py';
  SCRIPT =
    '#!' + POSIX_PYTHON + #10 +
    'import hashlib, os, subprocess, sys, time'#10 +
    'if len(sys.argv) == 2:'#10 +
    '    parent = int(sys.argv[1])'#10 +
    '    if os.name == "nt":'#10 +
    '        import ctypes as c'#10 +
    '        k = c.windll.kernel32'#10 +
    '        k.OpenJobObjectW.restype = c.c_void_p'#10 +
    '        job = c.c_void_p(k.OpenJobObjectW(4, 0, "AutoCloseChild%d" % parent))'#10 +
    '        member = c.c_int()'#10 +
    '        assert job and k.IsProcessInJob(c.c_void_p(-1), job, c.byref(member))'#10 +
    '        k.CloseHandle(job)'#10 +
    '        assert member.value'#10 +
    '        try:'#10 +
    '            flags = getattr(subprocess, "CREATE_BREAKAWAY_FROM_JOB", 0x01000000)'#10 +
    '            escaped = subprocess.Popen([sys.executable, "-c", "pass"],'#10 +
    '                                       creationflags=flags)'#10 +
    '        except OSError as exc:'#10 +
    '            assert exc.winerror == 5'#10 +
    '        else:'#10 +
    '            escaped.wait()'#10 +
    '            raise AssertionError("unexpected job breakaway")'#10 +
    '    else:'#10 +
    '        assert os.getpgrp() == parent'#10 +
    '    with open("child", "w") as f: f.write(str(os.getpid()))'#10 +
    '    time.sleep(30)'#10 +
    '    sys.exit()'#10 +
    'env = os.environ'#10 +
    'mode = env.get("PATH_INFO", "")'#10 +
    'out = sys.stdout.buffer'#10 +
    'if mode == "/body":'#10 +
    '    out.write(b"Content-Type: application/octet-stream\n\n")'#10 +
    '    out.write(sys.stdin.buffer.read())'#10 +
    'elif mode == "/status":'#10 +
    '    out.write(b"Status: 201 Created\nContent-Type: text/plain\n\nok")'#10 +
    '    sys.exit(3)'#10 +
    'elif mode == "/redirect":'#10 +
    '    out.write(b"Location: https://example.org/next\n\n")'#10 +
    'elif mode == "/bad":'#10 +
    '    out.write(b"invalid response")'#10 +
    'elif mode == "/internal":'#10 +
    '    out.write(b"Content-Type: !STATICFILE\n\nnot-a-file")'#10 +
    'elif mode == "/badstatus":'#10 +
    '    out.write(b"Status: 103 Early Hints\n\n")'#10 +
    'elif mode == "/badheader":'#10 +
    '    out.write(b"X-Test: a\rb\n\n")'#10 +
    'elif mode == "/hop":'#10 +
    '    out.write(b"Content-Type: text/plain\nX-Drop: hidden\n"'#10 +
    '              b"Connection: x-drop\nX-Keep: yes\nKeep-Alive: timeout=42\n\nok")'#10 +
    'elif mode == "/transfer":'#10 +
    '    out.write(b"Transfer-Encoding: chunked\n\n0\r\n\r\n")'#10 +
    'elif mode == "/duplex":'#10 +
    '    size = int(env["CONTENT_LENGTH"])'#10 +
    '    out.write(b"Content-Type: text/plain\n\n" + b"x" * size)'#10 +
    '    out.flush()'#10 +
    '    out.write(hashlib.sha256(sys.stdin.buffer.read()).hexdigest().encode())'#10 +
    'elif mode in ("/flood", "/closed", "/badclosed", "/tree"):'#10 +
    '    with open("leader", "w") as f: f.write(str(os.getpid()))'#10 +
    '    if mode == "/tree":'#10 +
    '        subprocess.Popen([sys.executable, __file__, str(os.getpid())],'#10 +
    '                         stdout=out)'#10 +
    '        sys.exit()'#10 +
    '    if mode == "/badclosed": out.write(b"invalid response")'#10 +
    '    else: out.write(b"Content-Type: text/plain\n\nok")'#10 +
    '    out.flush()'#10 +
    '    if mode in ("/closed", "/badclosed"): os.close(1)'#10 +
    '    else:'#10 +
    '        for i in range(32): out.write(b"x" * 8192)'#10 +
    '    time.sleep(30)'#10 +
    'elif mode == "/slow":'#10 +
    '    open("started%d" % os.getpid(), "w").close()'#10 +
    '    time.sleep(30)'#10 +
    'else:'#10 +
    '    sys.stdin.buffer.read()'#10 +
    '    out.write(b"Content-Type: text/plain\r\nX-App: one\r\n\r\n")'#10 +
    '    keys = ("GATEWAY_INTERFACE", "REQUEST_METHOD", "SCRIPT_NAME",'#10 +
    '            "PATH_INFO", "QUERY_STRING", "SERVER_PORT", "HTTP_X_TEST",'#10 +
    '            "CONTENT_LENGTH", "CONTENT_TYPE", "HTTP_PROXY")'#10 +
    '    vals = [env.get(k, "") for k in keys]'#10 +
    '    vals.append(str(os.path.samefile(env["SCRIPT_FILENAME"], __file__)))'#10 +
    '    vals.append(str(os.path.samefile(".", os.path.dirname(__file__))))'#10 +
    '    out.write("|".join(vals).encode())'#10;
var
  settings: THttpProxyServerSettings;
  proxy: TTestCgiProxyServer;
  clt: THttpClientSocket;
  raw: TCrtSocket;
  pending: array[0 .. 2] of TCrtSocket;
  line: RawUtf8;
  dir, scriptfile, python: TFileName;
  body, unread: RawByteString;
  i: PtrInt;
  actual: integer;
  tix, start: Int64;

  procedure Expect(const method, uri: RawUtf8; expected: integer;
    const headers: RawUtf8 = ''; const data: RawByteString = '');
  var
    status: integer;
  begin
    status := clt.Request(uri, method, 10000, headers, data,
      'application/octet-stream');
    CheckUtf8(status = expected, '% % returned % (expected %)',
      [method, uri, status, expected]);
  end;

  procedure Timing(const what: RawUtf8; since: Int64; lo, hi: integer);
  var
    ms: Int64;
  begin
    ms := GetTickCount64 - since;
    CheckUtf8((ms >= lo) and (ms < hi), '% took % ms', [what, ms]);
  end;

  procedure WaitFile(const name: TFileName; size: integer);
  var
    untiltix: Int64;
  begin
    untiltix := GetTickCount64 + 5000;
    while (FileSize(dir + name) < size) and (GetTickCount64 < untiltix) do
      SleepHiRes(5);
    Check(FileSize(dir + name) >= size, 'script ready');
  end;

  procedure WaitStarted(count: integer);
  var
    started: integer;
    untiltix: Int64;
  begin
    // one file per script, since concurrent appends may be lost on Windows
    untiltix := GetTickCount64 + 5000;
    repeat
      started := length(FindFiles(dir, 'started*'));
      if (started >= count) or
         (GetTickCount64 >= untiltix) then
        break;
      SleepHiRes(5);
    until false;
    Check(started >= count, 'scripts ready');
  end;

  procedure CheckEnded(const name: TFileName);
  var
    pid: integer;
    untiltix: Int64;
  begin
    pid := GetInteger(pointer(StringFromFile(dir + name)));
    if not Check(pid > 0, 'recorded pid') then
      exit;
    untiltix := GetTickCount64 + 5000;
    repeat
      proxy.ReapCgi; // do not wait for the periodic idle callback
      {$ifdef OSPOSIX}
      if (name = 'leader') and (pid > 0) then
      begin
        if not PosixProcessGroupExists(pid) then
          break; // the whole CGI process group is gone
      end
      else
      {$endif OSPOSIX}
      if EnumProcessName(pid) = '' then
        break;
      SleepHiRes(10);
    until GetTickCount64 >= untiltix;
    Check(GetTickCount64 < untiltix, 'process ended');
    DeleteFile(dir + name);
  end;

  function Send(const uri: RawUtf8; const data: RawByteString): TCrtSocket;
  begin
    result := TCrtSocket.Open('127.0.0.1', PORT, nlTcp, 10000);
    result.CreateSockIn;
    result.SockSend(['POST ', uri, ' HTTP/1.1']);
    result.SockSend('Host: localhost');
    result.SockSend(['Content-Length: ', length(data)]);
    result.SockSendCRLF;
    result.SockSendFlush(data);
  end;

begin
  {$ifdef OSWINDOWS}
  python := FileSearch('python.exe', GetSystemEnvString('PATH'));
  if FileSize(python) <= 0 then
    python := ''; // ignore Microsoft Store alias stubs
  {$else}
  python := POSIX_PYTHON;
  {$endif OSWINDOWS}
  if not FileIsExecutable(python) or
     (TrimU(RunRedirect(MakeString(['"', python, '" -I -S -c "print(1234567)"']),
       @exitcode, nil, 3000)) <> '1234567') or
     (exitcode <> 0) then
  begin
    AddConsole('HttpCgi skipped: no working Python 3 interpreter');
    exit;
  end;
  dir := EnsureDirectoryExists(TempDir + 'cgi-scripts');
  scriptfile := dir + 'test.py';
  FileFromString(SCRIPT, scriptfile);
  Check(FileFromString(SCRIPT, scriptfile));
  {$ifdef OSPOSIX}
  Check(PosixFileSetMode(scriptfile, $1a4), 'chmod 644');
  {$endif OSPOSIX}
  settings := THttpProxyServerSettings.Create;
  proxy := nil;
  clt := nil;
  try
    settings.Server.Port := PORT;
    settings.Server.ThreadCount := 2;
    settings.AddCgi(dir, 'cgi', python).CgiExtensions := 'cgi,py';
    settings.AddCgi(dir, 'small', python).CgiMaxOutputKB := 64;
    settings.AddCgi(dir, 'timeout', python).CgiTimeoutSec := 1;
    settings.AddCgi(dir, 'limited', python).CgiMaxProcesses := 1;
    settings.AddCgi(dir, 'direct');
    proxy := TTestCgiProxyServer.Create(settings);
    proxy.Start;
    clt := THttpClientSocket.Open('127.0.0.1', PORT);
    Expect('POST', APP + '/info?x=1&y=2', HTTP_SUCCESS,
      'X-Test: hello'#13#10'Proxy: ignored', 'abc');
    CheckEqual(clt.Content, 'CGI/1.1|POST|' + APP +
      '|/info|x=1&y=2|' + PORT + '|hello|3|application/octet-stream||True|True',
      'request variables');
    CheckEqual(clt.ContentType, 'text/plain');
    CheckEqual(clt.HeaderGetValue('X-APP'), 'one');
    // includes NUL bytes and exceeds a typical pipe buffer in either mode
    if fOwner.MultiThread then
      SetLength(body, 256 shl 10)
    else
      SetLength(body, 1 shl 20);
    for i := 1 to length(body) do
      body[i] := AnsiChar(byte(i));
    // intentional unread stdin can deliver SIGPIPE even if the RTL ignores it
    if not fOwner.MultiThread
       {$ifdef OSPOSIX} and not IsDebuggerPresent {$endif} then
      unread := body;
    Expect('PUT', APP + '/body', HTTP_SUCCESS, '', body);
    CheckEqual(length(clt.Content), length(body), 'body length');
    CheckEqual(crc32cHash(clt.Content), crc32cHash(body), 'binary stdin');
    Expect('GET', APP + '/status', HTTP_CREATED);
    CheckEqual(clt.Content, 'ok', 'valid stdout even after a nonzero exit');
    Expect('GET', APP + '/redirect', HTTP_FOUND);
    CheckEqual(clt.HeaderGetValue('LOCATION'), 'https://example.org/next');
    Expect('GET', APP + '/hop', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'ok');
    CheckEqual(clt.HeaderGetValue('X-DROP'), '');
    CheckEqual(clt.HeaderGetValue('X-KEEP'), 'yes');
    Expect('GET', APP + '/transfer', HTTP_BADGATEWAY);
    Expect('GET', APP + '/bad', HTTP_BADGATEWAY);
    Expect('GET', APP + '/internal', HTTP_BADGATEWAY);
    Expect('GET', APP + '/badstatus', HTTP_BADGATEWAY);
    Expect('GET', APP + '/badheader', HTTP_BADGATEWAY);
    Expect('GET', '/cgi/missing.py', HTTP_NOTFOUND);
    Expect('GET', '/cgi/', HTTP_NOTFOUND);
    FileFromString(SCRIPT, dir + 'other.txt');
    Expect('GET', '/cgi/other.txt', HTTP_NOTFOUND);
    Expect('GET', '/direct/test.py', HTTP_FORBIDDEN);
    {$ifdef OSPOSIX}
    Check(PosixFileSetMode(scriptfile, $1ed), 'chmod');
    Expect('GET', '/direct/test.py/status', HTTP_CREATED);
    {$endif OSPOSIX}
    tix := GetTickCount64;
    Expect('POST', APP + '/duplex', HTTP_SUCCESS, '', body);
    Check(clt.Content = RawUtf8OfChar('x', length(body)) + Sha256(body), 'duplex');
    Timing('duplex', tix, 0, 10000);
    tix := GetTickCount64;
    Expect('GET', '/small/test.py/flood', HTTP_BADGATEWAY);
    Timing('output limit', tix, 0, 5000);
    CheckEnded('leader');
    tix := GetTickCount64;
    Expect('GET', APP + '/closed', HTTP_SUCCESS);
    CheckEqual(clt.Content, 'ok', 'stdout closed');
    Timing('stdout EOF', tix, 0, 5000);
    CheckEnded('leader');
    tix := GetTickCount64;
    Expect('POST', APP + '/badclosed', HTTP_BADGATEWAY, '', unread);
    Timing('invalid stdout EOF', tix, 0, 5000);
    CheckEnded('leader');
    if not fOwner.MultiThread then
    begin
      tix := GetTickCount64;
      Expect('GET', '/timeout/test.py/tree', HTTP_GATEWAYTIMEOUT);
      Timing('inherited stdout', tix, 850, 5000);
      CheckEnded('child');
      CheckEnded('leader');
      start := GetTickCount64;
      FillCharFast(pending, SizeOf(pending), 0);
      DirectoryDelete(dir, 'started*', {onlyfiles=}true);
      try
        Check(length(pending) > proxy.Server.Async.ThreadPoolCount, 'worker count');
        for i := 0 to high(pending) do
          pending[i] := Send('/timeout/test.py/slow', unread);
        WaitStarted(length(pending));
        tix := GetTickCount64;
        Expect('GET', APP + '/status', HTTP_CREATED);
        Timing('concurrent request', tix, 0, 3000);
        Check(pending[0].SockReceivePending(1) = cspNoData, 'still pending');
        for i := 0 to high(pending) do
        begin
          pending[i].SockRecvLn(line);
          CheckUtf8(PosEx(' 504 ', line) > 0, 'timeout status %', [line]);
        end;
        Timing('pending CGI requests', start, 850, 6000);
      finally
        for i := 0 to high(pending) do
          pending[i].Free;
      end;
      raw := Send('/limited/test.py/tree', '');
      try
        WaitFile('child', 1);
        Expect('GET', '/limited/test.py/status', HTTP_UNAVAILABLE);
        FreeAndNil(clt);
        tix := GetTickCount64;
        proxy.Stop;
        Timing('stop with inherited stdout', tix, 0, 10000);
        CheckEnded('child');
        CheckEnded('leader');
      finally
        raw.Free;
      end;
      settings.CgiMaxProcesses := 2;
      proxy.Start;
      clt := THttpClientSocket.Open('127.0.0.1', PORT);
      for i := 1 to 8 do // ended processes are released once a limit is reached
        Expect('GET', APP + '/redirect', HTTP_FOUND);
      DirectoryDelete(dir, 'started*', {onlyfiles=}true);
      raw := Send(APP + '/slow', '');
      try
        pending[0] := Send('/small/test.py/slow', '');
        try
          WaitStarted(2);
          Expect('GET', APP + '/status', HTTP_UNAVAILABLE);
          FreeAndNil(clt);
          proxy.Stop; // cancel before closing the waiting clients
        finally
          pending[0].Free;
        end;
      finally
        raw.Free;
      end;
      proxy.Start;
      clt := THttpClientSocket.Open('127.0.0.1', PORT);
      Expect('GET', APP + '/status', HTTP_CREATED);
      Expect('POST', '/timeout/test.py/slow', HTTP_GATEWAYTIMEOUT, '', unread);
    end;
    // a default route and the 64 KiB route fit, including one read each
    FreeAndNil(clt);
    proxy.Stop;
    settings.CgiMaxProcesses := 64;
    settings.CgiMaxBufferedKB := 16384 + 64 + 2 * 64;
    settings.AddCgi(dir, 'broken', dir + 'missing-interpreter');
    proxy.Start;
    clt := THttpClientSocket.Open('127.0.0.1', PORT);
    DirectoryDelete(dir, 'started*', {onlyfiles=}true);
    raw := Send(APP + '/slow', '');
    try
      WaitStarted(1);
      Expect('GET', '/timeout/test.py/status', HTTP_UNAVAILABLE);
      Expect('GET', '/small/test.py/status', HTTP_CREATED);
      Expect('POST', '/small/test.py/status', HTTP_UNAVAILABLE, '', body);
      // shutdown must also release reservations for cancelled scripts
      FreeAndNil(clt);
      proxy.Stop;
    finally
      raw.Free;
    end;
    proxy.Start;
    clt := THttpClientSocket.Open('127.0.0.1', PORT);
    // the body itself can make a single request exceed the budget
    Expect('POST', APP + '/status', HTTP_UNAVAILABLE, '', body);
    // failed startup must not consume a reservation
    Expect('GET', '/broken/test.py/status', HTTP_BADGATEWAY);
    Expect('GET', APP + '/closed', HTTP_SUCCESS);
    CheckEnded('leader');
    // finished processes release their reservation (also on Windows, where
    // process exit may be observed before the background thread ends)
    tix := GetTickCount64 + 5000;
    repeat
      actual := clt.Request(APP + '/status', 'GET', 10000, '', '',
        'application/octet-stream');
      if actual <> HTTP_UNAVAILABLE then
        break;
      SleepHiRes(10);
    until GetTickCount64 >= tix;
    CheckEqual(actual, HTTP_CREATED, 'CGI reservation released');
  finally
    clt.Free;
    proxy.Free;
    settings.Free;
    DirectoryDeleteAll(dir);
  end;
end;

{$ifdef USE_OPENSSL}
type
  TVirtualHostTestSocket = class(THttpSocket)
  public
    procedure StartTls(const Port, Name: RawUtf8);
  end;

procedure TVirtualHostTestSocket.StartTls(const Port, Name: RawUtf8);
begin
  OpenBind('127.0.0.1', Port, false);
  InitNetTlsContext(TLS);
  TLS.IgnoreCertificateErrors := true;
  fSecure := NewOpenSslNetTls;
  fSecure.AfterConnection(Sock, TLS, Name);
  TLS.Enabled := true;
  CreateSockIn;
end;

procedure TNetworkProtocols.DoVirtualHosts(Sender: TObject);
var
  algo: TCryptCertAlgo;
  ca, first, second, replacement: ICryptCert;
  previous: TNewNetTls;
  settings: THttpProxyServerSettings;
  proxy: THttpProxyServer;
  old, fresh: TVirtualHostTestSocket;
  folder, config, cert1, cert2, routes1, routes2: TFileName;
  port: RawUtf8;
  rejected: boolean;

  function SavePfx(const Cert: ICryptCert; const FileName: TFileName): boolean;
  begin
    result := FileFromString(Cert.Save(cccCertWithPrivateKey,
      '3des=vhost-test', ccfBinary), FileName);
  end;

  function Connect(const Name: RawUtf8): TVirtualHostTestSocket;
  begin
    result := TVirtualHostTestSocket.Create(5000);
    try
      result.StartTls(port, Name);
    except
      result.Free;
      raise;
    end;
  end;

  procedure Expect(Sock: TVirtualHostTestSocket; const Host: RawUtf8;
    Status: integer);
  var
    line, expected: RawUtf8;
  begin
    Sock.SndLow('GET /probe HTTP/1.1'#13#10'Host: ' + Host + #13#10#13#10);
    Sock.SockRecvLn(line);
    FormatUtf8(' % ', [Status], expected);
    CheckUtf8(PosEx(expected, line) > 0, 'virtual host response: ' + line);
    if Check(Sock.GetHeader(true)) then
    begin
      if Status = HTTP_MISDIRECTED_REQUEST then
        CheckEqual(Sock.Http.HeaderGetValue('CONNECTION'), 'close');
      Sock.GetBody;
    end;
  end;

  procedure RejectName(const Name: RawUtf8);
  var
    c: TVirtualHostTestSocket;
  begin
    c := nil;
    rejected := false;
    try
      try
        c := Connect(Name);
      except
        on Exception do
          rejected := true;
      end;
      Check(rejected, 'missing or unknown SNI rejected');
    finally
      c.Free;
    end;
  end;

  procedure CheckAsyncAccept;
  const
    REQUEST: RawByteString = 'GET /probe HTTP/1.1'#13#10 +
      'Host: a.example.org'#13#10'Connection: close'#13#10#13#10;
  var
    stalled: array[0..3] of TNetSocket;
    ctx: PSSL_CTX;
    ssl: PSSL;
    rbio, wbio, bio: PBIO;
    hello, reply: RawByteString;
    c: TVirtualHostTestSocket;
    i, n, res: integer;
    deadline, endtix, nowtix: Int64;
    savedtimeout: cardinal;
    net: TNetResult;
    firstHandle: TConnectionAsyncHandle;
    padding: integer;

    function Pending(var FirstDeadline: Int64): integer;
    var
      handles: TConnectionAsyncHandleDynArray;
      conn: TAsyncConnection;
      d: Int64;
      j: PtrInt;
    begin
      result := 0;
      FirstDeadline := High(Int64);
      handles := proxy.Server.Async.GetConnectionHandles;
      for j := 0 to high(handles) do
      begin
        conn := proxy.Server.Async.ConnectionFindAndWaitLock(handles[j], false, 20);
        if conn = nil then
          continue;
        try
          if (conn.Secure <> nil) and
             (conn.Secure.GetAcceptState(@d) in [tasWantRead, tasWantWrite]) and
             (d <> 0) then
          begin
            inc(result);
            if firstHandle = 0 then
              firstHandle := conn.Handle;
            if d < FirstDeadline then
              FirstDeadline := d;
          end;
        finally
          conn.UnLock(false);
        end;
      end;
    end;

    function ResumeAfterWantWrite: boolean;
    var
      conn: TAsyncConnection;
      sent, chunk, pos: integer;
      stop: Int64;
      state: TNetTlsAcceptState;
      r: TNetResult;
      buf: array[0..8191] of byte;
    begin
      result := false;
      conn := proxy.Server.Async.ConnectionFindAndWaitLock(firstHandle, false, 500);
      if not Check(conn <> nil) then
        exit;
      try
        // Fill only the server-to-client direction. Discard these counted
        // test bytes before handing this same stream back to the TLS client.
        conn.Socket.SendBufferSize := SizeOf(buf);
        FillCharFast(buf, SizeOf(buf), 0);
        padding := 0;
        chunk := SizeOf(buf);
        pos := 5;
        stop := mormot.core.os.GetTickCount64 + {$ifdef OSDARWIN} 5000 {$else} 1500 {$endif};
        repeat
          sent := chunk;
          r := conn.Socket.Send(@buf, sent);
          if r = nrOK then
            inc(padding, sent)
          else if not Check(r = nrRetry, 'fill TLS socket') then
            exit;
          if (r = nrRetry) and
             not (neWrite in conn.Socket.WaitFor(
               {$ifdef OSDARWIN} 150 {$else} 50 {$endif}, [neWrite])) then
          {$ifdef OSDARWIN}
          begin
            chunk := chunk shr 6; // a small TLS flight should not fit either
            if chunk <> 0 then
              continue;
            if pos <> 5 then
              break;
            // on macOS, receiving client data makes room in a full socket:
            // fill it again before the last ClientHello byte
            pos := length(hello) - 1;
            if not Check(stalled[0].SendAll(
                @PByteArray(hello)[5], pos - 5) = nrOK) then
              exit;
            chunk := SizeOf(buf);
          end;
          {$else}
            break;
          {$endif OSDARWIN}
          if not Check((padding < 4 shl 20) and
               (mormot.core.os.GetTickCount64 < stop), 'bounded TLS socket fill') then
            exit;
        until false;
        if not Check(stalled[0].SendAll(@PByteArray(hello)[pos], length(hello) - pos) = nrOK) then
          exit;
      finally
        conn.UnLock(false);
      end;
      stop := mormot.core.os.GetTickCount64 + 1500;
      repeat
        conn := proxy.Server.Async.ConnectionFindAndWaitLock(firstHandle, false, 20);
        if conn <> nil then
        try
          state := conn.Secure.GetAcceptState;
          if state = tasWantWrite then
            break;
        finally
          conn.UnLock(false);
        end;
        if not Check(mormot.core.os.GetTickCount64 < stop, 'observed TLS WANT_WRITE') then
          exit;
        SleepHiRes(1);
      until false;
      SetLength(reply, padding);
      result := Check(stalled[0].RecvAll(2000, pointer(reply), padding) = nrOK,
        'restore server writability');
    end;

  begin
    // Generate a genuine TLS 1.2 ClientHello without talking to the socket.
    // All built-in pollers (epoll, poll, select and IOCP) must release the
    // four-thread virtual-host server's workers while waiting for TLS data.
    FillCharFast(stalled, SizeOf(stalled), 0);
    ctx := SSL_CTX_new(TLS_client_method);
    if not Check(ctx <> nil) then
      exit;
    ssl := nil;
    rbio := nil;
    wbio := nil;
    try
      if not CheckEqual(SSL_CTX_set_max_proto_version(ctx, TLS1_2_VERSION),
           OPENSSLSUCCESS) then
        exit;
      ssl := SSL_new(ctx);
      if not Check(ssl <> nil) then
        exit;
      SSL_set_verify(ssl, SSL_VERIFY_NONE, nil);
      rbio := BIO_new(BIO_s_mem);
      wbio := BIO_new(BIO_s_mem);
      if not Check((rbio <> nil) and (wbio <> nil)) then
        exit;
      SSL_set_bio(ssl, rbio, wbio); // SSL owns both from now on
      bio := wbio;
      rbio := nil;
      wbio := nil;
      if not CheckEqual(SSL_set_tlsext_host_name(ssl, 'a.example.org'),
           OPENSSLSUCCESS) then
        exit;
      ERR_clear_error;
      res := SSL_connect(ssl);
      if not Check(SSL_get_error(ssl, res) = SSL_ERROR_WANT_READ) then
        exit;
      SetLength(hello, 65536);
      n := BIO_read(bio, pointer(hello), length(hello));
      if not Check(n > 5, 'ClientHello record') or
         not Check(BIO_ctrl(bio, _BIO_CTRL_PENDING, 0, nil) = 0) then
        exit;
      SetLength(hello, n);
      // All four clients deliver just a TLS record header: do not sleep or
      // start any additional client until their pending states are observed.
      firstHandle := 0;
      for i := 0 to high(stalled) do
      begin
        if not Check(NewTcpClientSocket('127.0.0.1', port, 5000,
                 stalled[i]) = nrOK) then
          exit;
        if i = 0 then
          stalled[i].RecvBufferSize := 32768;
        if not Check(stalled[i].SendAll(pointer(hello), 5) = nrOK) then
          exit;
        if i = 0 then
        begin
          endtix := mormot.core.os.GetTickCount64 + 2000;
          while (Pending(deadline) = 0) and
                (mormot.core.os.GetTickCount64 < endtix) do
            SleepHiRes(1);
          if not Check(firstHandle <> 0, 'first TLS connection') then
            exit;
        end;
      end;
      endtix := mormot.core.os.GetTickCount64 + 2000;
      repeat
        n := Pending(deadline);
        if n = length(stalled) then
          break;
        SleepHiRes(1);
      until mormot.core.os.GetTickCount64 >= endtix;
      if not CheckEqual(n, length(stalled), 'all TLS accepts are pending') then
        exit;
      // Complete the first fragmented ClientHello but suspend the client
      // between TLS flights, after the server has sent a response.
      if not ResumeAfterWantWrite or
         not Check(neRead in stalled[0].WaitFor(2000, [neRead, neError]),
           'fragmented ClientHello resumed') or
         not Check(stalled[0].HasData > 0, 'server TLS flight') then
        exit;
      Expect(old, 'a.example.org', HTTP_FORBIDDEN); // established HTTPS
      for i := 1 to 4 do
      begin
        c := Connect('b.example.org'); // first attempt, no HTTP retry
        try
          Expect(c, 'b.example.org', HTTP_NOTFOUND);
        finally
          c.Free;
        end;
      end;
      if not CheckEqual(Pending(nowtix), length(stalled),
           'healthy clients did not consume pending accepts') or
         not CheckEqual(nowtix, deadline, 'absolute handshake deadline') or
         not Check(mormot.core.os.GetTickCount64 < deadline, 'healthy HTTPS before TLS timeout') then
        exit;
      // The memory BIO has no remaining output: attach the same SSL object
      // to the original socket and finish, without sending another ClientHello.
      stalled[0].SetReceiveTimeout(2000);
      stalled[0].SetSendTimeout(2000);
      if not CheckEqual(SSL_set_fd(ssl, integer(stalled[0].Socket)),
           OPENSSLSUCCESS) then
        exit;
      ERR_clear_error;
      if not CheckEqual(SSL_connect(ssl), OPENSSLSUCCESS, 'resume TLS accept') or
         not CheckEqual(SSL_write(ssl, pointer(REQUEST), length(REQUEST)),
           length(REQUEST), 'resumed HTTPS request') then
        exit;
      SetLength(reply, length('HTTP/1.1 403'));
      n := 0;
      repeat
        res := SSL_read(ssl, @PByteArray(reply)[n], length(reply) - n);
        if not Check(res > 0, 'resumed HTTPS response') then
          exit;
        inc(n, res);
      until n = length(reply);
      CheckEqual(reply, 'HTTP/1.1 403', 'resumed SNI routing');
      // Keep the normal deadline for the concurrency/resumption checks above.
      for i := 1 to high(stalled) do
      begin
        stalled[i].Close;
        stalled[i] := nil;
      end;
      // A separate stalled connection uses a short deadline on this listener
      // only. No more bytes are sent: the normal idle sweep must close it.
      savedtimeout := proxy.Server.Async.Server.TLS.AcceptTimeoutMS;
      proxy.Server.Async.Server.TLS.AcceptTimeoutMS := 100;
      try
        nowtix := mormot.core.os.GetTickCount64;
        if not Check(NewTcpClientSocket('127.0.0.1', port, 5000,
                 stalled[1]) = nrOK) or
           not Check(stalled[1].SendAll(pointer(hello), 5) = nrOK) then
          exit;
        net := stalled[1].RecvWait(2500, reply); // allow for poll/sweep latency
        CheckUtf8(net in [nrClosed, nrFatalError], 'stalled TLS timeout: %', [_NR[net]]);
        Check(mormot.core.os.GetTickCount64 >= nowtix + 100,
          'TLS not closed before its deadline');
      finally
        proxy.Server.Async.Server.TLS.AcceptTimeoutMS := savedtimeout;
      end;
    finally
      if rbio <> nil then
        BIO_free(rbio);
      if wbio <> nil then
        BIO_free(wbio);
      if ssl <> nil then
        SSL_free(ssl);
      SSL_CTX_free(ctx);
      for i := 0 to high(stalled) do
        if stalled[i] <> nil then
          stalled[i].Close;
    end;
  end;

  procedure RunBackend(SilentOnly: boolean = false);
  var
    silent: TNetSocket;
    reply: RawByteString;
    net: TNetResult;
    started: Int64;
  begin
    settings := THttpProxyServerSettings.Create;
    proxy := nil;
    old := nil;
    fresh := nil;
    try
      Check(SavePfx(first, cert1));
      Check(SavePfx(second, cert2));
      settings.LoadVirtualHosts(config);
      if SilentOnly then
        settings.Server.ThreadCount := 1;
      proxy := THttpProxyServer.Create(settings);
      proxy.Start;
      port := proxy.Server.Async.Server.Port;
      if SilentOnly then
      begin
        proxy.Server.Async.Server.TLS.AcceptTimeoutMS := 100;
        started := mormot.core.os.GetTickCount64;
        if Check(NewTcpClientSocket('127.0.0.1', port, 2500, silent) = nrOK) then
        try
          net := silent.RecvWait(2500, reply); // no ClientHello or other input
          CheckUtf8(net in [nrClosed, nrFatalError], 'silent TLS timeout: %', [_NR[net]]);
          Check(mormot.core.os.GetTickCount64 >= started + 100, 'early silent TLS timeout');
        finally
          silent.Close;
        end;
        exit;
      end;
      old := Connect('a.example.org');
      Check(old.Secure.GetRawCert = first.Save(cccCertOnly, '', ccfBinary),
        'first host certificate');
      Expect(old, 'a.example.org', HTTP_FORBIDDEN);
      Expect(old, 'A.EXAMPLE.ORG:' + port, HTTP_FORBIDDEN);
      CheckAsyncAccept;
      fresh := Connect('b.example.org');
      Check(fresh.Secure.GetRawCert = second.Save(cccCertOnly, '', ccfBinary),
        'second host certificate');
      Expect(fresh, 'b.example.org', 404);
      FreeAndNil(fresh);
      RejectName('unknown.example.org');
      RejectName('');
      // A replacement is fully prepared before publication. Keep the old
      // connection alive across a successful and a failed replacement.
      Check(SavePfx(replacement, cert1));
      proxy.ReloadHostCertificate(0);
      Expect(old, 'a.example.org', HTTP_FORBIDDEN);
      Check(old.Secure.GetRawCert = first.Save(cccCertOnly, '', ccfBinary));
      fresh := Connect('a.example.org');
      Check(fresh.Secure.GetRawCert = replacement.Save(cccCertOnly, '', ccfBinary),
        'replacement selected for new TLS connection');
      Expect(fresh, 'a.example.org', HTTP_FORBIDDEN);
      FreeAndNil(fresh);
      Check(FileFromString('invalid certificate', cert1));
      rejected := false;
      try
        proxy.ReloadHostCertificate(0);
      except
        on Exception do
          rejected := true;
      end;
      Check(rejected, 'invalid certificate replacement rejected');
      fresh := Connect('a.example.org');
      Check(fresh.Secure.GetRawCert = replacement.Save(cccCertOnly, '', ccfBinary),
        'failed replacement preserves published credential');
      // first request mismatch
      Expect(fresh, 'b.example.org', HTTP_MISDIRECTED_REQUEST);
      // same route group is still mismatch
      Expect(old, 'alias.example.org', HTTP_MISDIRECTED_REQUEST);
      FreeAndNil(fresh);
      fresh := Connect('alias.example.org');
      Expect(fresh, 'alias.example.org', HTTP_FORBIDDEN);
      // mismatch after a valid request
      Expect(fresh, 'b.example.org', HTTP_MISDIRECTED_REQUEST);
    finally
      fresh.Free;
      old.Free;
      proxy.Free;
      settings.Free;
    end;
  end;

begin
  if not OpenSslIsAvailable then
    exit;
  algo := CryptCertOpenSsl[caaES256];
  if not Check(algo <> nil) then
    exit;
  ca := algo.Generate([cuCA, cuKeyCertSign], 'virtual host test CA');
  first := algo.Generate([cuTlsServer], 'a.example.org', ca);
  second := algo.Generate([cuTlsServer], 'b.example.org', ca);
  replacement := algo.Generate([cuTlsServer], 'a.example.org', ca);
  if not Check((first <> nil) and (second <> nil) and (replacement <> nil)) then
    exit;
  folder := EnsureDirectoryExists(WorkDir + 'virtual-hosts' + PathDelim);
  config := folder + 'server.json';
  cert1 := folder + 'a.pfx';
  cert2 := folder + 'b.pfx';
  routes1 := folder + 'a.json';
  routes2 := folder + 'b.json';
  previous := NewNetTls;
  try
    Check(FileFromString('[{"Path":"/probe","ReturnStatus":403}]', routes1));
    Check(FileFromString('[{"Path":"/probe","ReturnStatus":404}]', routes2));
    Check(FileFromString('{"Server":{"Port":"127.0.0.1:0","ThreadCount":4},"Hosts":[' +
      '{"Names":["a.example.org","alias.example.org"],"CertificateFile":"a.pfx",' +
      '"PrivateKeyPassword":"vhost-test","RoutesFile":"a.json"},' +
      '{"Names":["b.example.org"],"CertificateFile":"b.pfx",' +
      '"PrivateKeyPassword":"vhost-test","RoutesFile":"b.json"}]}', config));
    NewNetTls := NewOpenSslNetTls;
    RunBackend(true);
    RunBackend;
    {$ifdef SCHANNEL_VERIFY}
    if OSVersion >= wSeven then
    begin
      NewNetTls := NewSChannelNetTls;
      RunBackend(true);
      RunBackend;
    end;
    {$endif SCHANNEL_VERIFY}
  finally
    NewNetTls := previous;
    DeleteFile(config);
    DeleteFile(cert1);
    DeleteFile(cert2);
    DeleteFile(routes1);
    DeleteFile(routes2);
    RemoveDir(folder);
  end;
end;
{$endif USE_OPENSSL}

procedure TNetworkProtocols._THttpProxyCache;

  procedure TryOne(const force, ignore: RawUtf8;
    const v: array of RawUtf8; const k: array of THttpProxyCacheKind);
  var
    m: THttpProxyMem;
    n: TUriMatchName;
    i: PtrInt;
    r: THttpProxyCacheKind;
  begin
    m := THttpProxyMem.Create;
    try
      m.ForceCsv := force;
      m.IgnoreCsv := ignore;
      for i := 0 to high(v) do
      begin
        n.Path.Text := pointer(v[i]);
        n.Path.Len := length(v[i]);
        n.ParsePath;
        r := [];
        if i <= high(k) then
          r := k[i];
        Check(m.FromUri(n) = r);
      end;
    finally
      m.Free;
    end;
  end;

begin
  TryOne('', '', ['', 'p', 'p/2', '/2'], []);
  TryOne('*', '', ['', 'p', 'p/2', '/2'], [[], [pckForce], [pckForce], [pckForce]]);
  TryOne('*2', '', ['', 'p', 'p/2', '/2'], [[], [], [pckForce], [pckForce]]);
  TryOne('p*', '', ['', 'p', 'p/2', '/2'], [[], [pckForce]]);
  TryOne('*', '', ['', 'pas', 'pas/12', '/12'], [[], [pckForce], [pckForce], [pckForce]]);
  TryOne('*2', '', ['', 'pas', 'pas/12', '/12'], [[], [], [pckForce], [pckForce]]);
  TryOne('p*', '', ['', 'pas', 'pas/12', '/12'], [[], [pckForce]]);
  TryOne('', '*', ['', 'p', 'p/2', '/2'], [[], [pckIgnore], [pckIgnore], [pckIgnore]]);
  TryOne('', '*2', ['', 'p', 'p/2', '/2'], [[], [], [pckIgnore], [pckIgnore]]);
  TryOne('', 'p*', ['', 'p', 'p/2', '/2'], [[], [pckIgnore]]);
  TryOne('', '*', ['', 'pas', 'pas/12', '/12'], [[], [pckIgnore], [pckIgnore], [pckIgnore]]);
  TryOne('', '*2', ['', 'pas', 'pas/12', '/12'], [[], [], [pckIgnore], [pckIgnore]]);
  TryOne('', 'p*', ['', 'pas', 'pas/12', '/12'], [[], [pckIgnore]]);
  TryOne('*', '*', ['', 'p', 'p/2', '/2'], [[],
    [pckForce, pckIgnore], [pckForce, pckIgnore], [pckForce, pckIgnore]]);
  TryOne('*2', '*2', ['', 'p', 'p/2', '/2'],
    [[], [], [pckForce, pckIgnore], [pckForce, pckIgnore]]);
  TryOne('p*', 'p*', ['', 'p', 'p/2', '/2'],
    [[], [pckForce, pckIgnore]]);
  TryOne('*', '*', ['', 'pas', 'pas/12', '/12'],
    [[], [pckForce, pckIgnore], [pckForce, pckIgnore], [pckForce, pckIgnore]]);
  TryOne('*2', '*2', ['', 'pas', 'pas/12', '/12'],
    [[], [], [pckForce, pckIgnore], [pckForce, pckIgnore]]);
  TryOne('p*', 'p*', ['', 'pas', 'pas/12', '/12'],
    [[], [pckForce, pckIgnore]]);
end;

{$ifdef OSPOSIX}
procedure TNetworkProtocols.DoUnixDomainSocket(Sender: TObject);
var
  fn: TFileName;
  un: RawUtf8;
  sock, client: TCrtSocket;
begin
  // regression test for Unix domain socket server bind and stale file cleanup
  // - on Delphi POSIX, the FpUnlink() called to remove a stale .socket file
  // was a UTF-16 shim fed an UTF-8 RawUtf8, so it silently did nothing: stale
  // socket files were left behind, and any server re-bind failed with
  // EADDRINUSE - see UnixSocketFileDelete() in mormot.net.sock
  check(DirectoryExists(TempDir), 'tempdir6');
  fn := TempDir + 'test-unixdomain.socket';
  DeleteFile(fn);
  Check(not FileExists(fn), 'no leftover .socket file');
  FormatUtf8('unix:%', [fn], un);
  // 1. a plain server bind should create the .socket file, and close remove it
  sock := TCrtSocket.Bind(un);
  try
    Check(sock.SockIsDefined, 'unix bind');
    Check(sock.SocketLayer = nlUnix, 'nlUnix');
    Check(FileExists(fn), 'socket file created');
  finally
    sock.Free; // closing the socket should delete its .socket file
  end;
  Check(not FileExists(fn), 'socket file removed on close');
  // 2. a stale .socket file (e.g. after a killed process) must not block bind
  FileFromString('stale', fn);
  Check(FileExists(fn), 'stale file created');
  sock := TCrtSocket.Bind(un); // raises ENetSock if the stale file is not purged
  try
    Check(sock.SockIsDefined, 'unix bind over stale file');
  finally
    sock.Free;
  end;
  Check(not FileExists(fn), 'stale file cleaned on close');
  // 3. a client closing its connection must not delete the server .socket file
  sock := TCrtSocket.Bind(un);
  try
    // a plain path with explicit nlUnix, so that Close sees the actual file
    client := TCrtSocket.Open(StringToUtf8(fn), '', nlUnix);
    try
      Check(client.SockIsDefined, 'unix client');
      Check(client.SocketLayer = nlUnix, 'client nlUnix');
    finally
      client.Free;
    end;
    Check(FileExists(fn), 'client close kept the server socket file');
  finally
    sock.Free;
  end;
  Check(not FileExists(fn), 'server close removed its socket file');
end;

procedure TNetworkProtocols.DoTFTPServer(Sender: TObject);
var
  i: integer;
  srv: TTftpServerThread;
  http: THttpServer;
  res: TCurlResult;
  fn: TFileName;
  uri, httpuri, tftpuri, s: RawUtf8;
  timer: TPrecisionTimer;
  orig, rd: RawByteString;
begin
  DoTFTPShutdown; // this test needs no TFTP client
  {$ifdef OSDARWINARM}
  if true then // mac M1 libcurl seems not tftp compatible
  {$else}
  if not CurlIsAvailable then
  {$endif OSDARWINARM}
  begin
    AddConsole('libcurl is not available on this system -> skip test');
    exit;
  end;
  // create a 256KB temporary file to serve via TFTP
  orig := RandomAnsi7(256 shl 10 + Random32(100));
  for i := 1 to 50 do
  begin
    fn := MakeString([WorkDir, 'tftp-', NowToFileShort, '.tmp']); // not TempDir
    if not FileExists(fn) then
      break;
    Sleep(200);
  end;
  if CheckFailed(FileFromString(orig, fn), 'fn file') then
    exit;
  // start an ephemeral HTTP server to validate HTTP over TFTP proxy
  http := EphemeralHttpServer(TSynLogTestLog, orig);
  try
    CheckEqual(StringFromFile(fn), orig);
    // start the TFTP server
    srv := TTftpServerThread.Create(ExtractFilePath(fn),
      [ttoRrq {, ttoLowLevelLog}, ttoHttpVerboseLog,
       ttoCaseInsensitiveFileName, ttoAllowSubFolders],
      TSynLogTestLog, '127.0.0.1', '6969', '');
    try
      // request the temporary file using the libcurl client
      timer.Start;
      StringToUtf8(ExtractFileName(fn), uri); // 'tftp-260908064151.tmp'
      rd := '';
      res := CurlPerform('tftp://127.0.0.1:6969/' + uri, rd);
      CheckUtf8(res = crOK, 'tftp exact case %', [ToText(res)^]);
      if res <> crOk then
        exit;
      CheckEqual(length(rd), length(orig), 'tftp1a');
      CheckEqual(rd, orig, 'tftp1b');
      // validate case-insensitive URI as e.g. 'TFTP-260908064151.TMP'
      UpperCaseSelf(uri);
      rd := '';
      res := CurlPerform('tftp://127.0.0.1:6969/' + uri, rd, 5000, nil,
        {tftpblocksize=}1468);
      Check(res = crOK, 'tftp uppercase and custom blocksize');
      if res = crOk then
        CheckEqual(rd, orig, 'tftp2');
      // alternate HTTP over TFTP proxy validation
      http.WaitStarted;
      Join(['http://127.0.0.1:', http.Sock.Port], httpuri); // ephemeral port
      Check(not EndWith(httpuri, ':'), 'ephemeral port');
      s := HttpGet(httpuri);
      CheckEqual(s, orig, 'validate ephemeral http server');
      CheckEqual(srv.RedirectUri('http/cache', httpuri), 0);
      Check(srv.RedirectUri('http/cache', httpuri) < 0, 'dup1');
      Check(srv.RedirectUri('http/cache/two', httpuri) < 0, 'dup2');
      CheckEqual(srv.RedirectUri('http/backgrd', httpuri, 4096), 1);
      Check(srv.RedirectUri('http/cache/new', httpuri) < 0, 'dup3');
      Check(srv.RedirectUri('http/backgrd/new', httpuri) < 0, 'dup4');
      // curl < 8.17 has known TFTP issues with retransmitted RRQ/server TID
      // which araise especially on ARM64 + KVM
      {$ifdef CPUX64}
      if curl.info.version_num >= $080000 then
      {$else}
      if curl.info.version_num >= $081100 then
      {$endif CPUX64}
      begin
        tftpuri := Join(['tftp://127.0.0.1:6969/http/cache/', uri]);
        rd := '';
        res := CurlPerform(tftpuri, rd);
        if CheckUtf8(res = crOK, 'http cached over tftp %', [ToText(res)^]) then
          CheckEqual(rd, orig, 'http cache');
        tftpuri := Join(['tftp://127.0.0.1:6969/http/backgrd/sub/', uri]);
        rd := '';
        res := CurlPerform(tftpuri, rd);
        if CheckUtf8(res = crOK, 'http background over tftp %', [ToText(res)^]) then
          CheckEqual(rd, orig, 'http background');
        // wrong resource location with no RedirectUri() confusion
        tftpuri := Join(['tftp://127.0.0.1:6969/http/cachewrong/uri']);
        rd := '';
        res := CurlPerform(tftpuri, rd, {timeout=}5000);
        Check(res = crTFtpNotFound, 'tftp not found');
        // redirect root to HTTP
        rd := '';
        res := CurlPerform('tftp://127.0.0.1:6969/pxelinux.0', rd, 100000);
        Check(res = crTFtpNotFound, 'http background over tftp');
        CheckEqual(srv.RedirectUri('/', httpuri), 2);
        rd := '';
        res := CurlPerform('tftp://127.0.0.1:6969/pxelinux.0', rd, 100000);
        Check(res = crOK, 'http background over tftp');
        if res = crOk then
          CheckEqual(rd, orig, 'http root');
        // final checks and global performance benchmark
        CheckUtf8(srv.ConnectionTotal >= 5, // additional RRQs/retries happen
          'srv.ConnectionTotal=%', [srv.ConnectionTotal]);
        NotifyTestSpeed('TFTP %', [curl.info.version],
          srv.ConnectionTotal, length(orig) * 5, @timer);
      end;
      srv.TerminateAndWaitFinished(1000);
    finally
      srv.Free;
    end;
  finally
    // remove the temporary local file served via TFTP
    Check(DeleteFile(fn), 'delete tmp');
    http.Free;
  end;
end;
{$else}
procedure TNetworkProtocols.DoTFTPServer(Sender: TObject);
begin
  DoTFTPShutdown; // no real TFTP client is needed
end;
{$endif OSPOSIX}

{$ifdef SCHANNEL_VERIFY}

type
  TSChannelTestTrust = (
    sttFile, sttRaw, sttDefault, sttSystem);

  TSChannelTestFlags = set of (
   stfExpected, stfCallbacks, stfRejectEach, stfDisableTls13, stfOneWayTls,
   stfOpenSslServer, stfEachInvalid, stfHugeContent, stfKeyUpdate,
   stfSchannelClient, stfPemServer, stfPemEncrypted, stfRequireTls13);

  TRunCase = class
  public
    Test: TSynTestCase;
    Port: RawUtf8;
    Trust: TSChannelTestTrust;
    Server, Authority, Client, Intermediate: ICryptCert;
    Flags: TSChannelTestFlags;
    fEachCount: integer;
    fEachUseful: integer;
    fEachInvalid: integer;
    fAfterCount: integer;
    fAfterUseful: integer;
    fHugeHash: cardinal;
    fHugeLength: integer;
    fClientError: RawUtf8;
    fClientKeyReady: boolean;
    fLocalCertMatches: boolean;
    Body: RawByteString;
    ExpectedHash: cardinal;
    class procedure DoRunCase(Sender: TObject);
    procedure Execute;
    function OnEachCertificate(Socket: TNetSocket;
      Context: PNetTlsContext; WasOk: boolean; TLS, Peer: pointer): boolean;
    procedure OnAfterCertificate(Socket: TNetSocket;
      Context: PNetTlsContext; TLS, Peer: pointer);
    function DoHugeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    function TlsClient(const Port: RawUtf8;
      const Certificate: ICryptCert): boolean;
  end;

function TRunCase.OnEachCertificate(Socket: TNetSocket;
  Context: PNetTlsContext; WasOk: boolean; TLS, Peer: pointer): boolean;
begin
  LockedInc32(@fEachCount);
  if not WasOk then
    LockedInc32(@fEachInvalid);
  if (Socket <> nil) and
     (Context <> nil) and
     (TLS <> nil) and
     (Peer <> nil) and
     (Context^.PeerCert = Peer) and
     (Context^.PeerIssuer <> '') and
     (Context^.PeerSubject <> '') and
     (Context^.PeerInfo <> '') then
    LockedInc32(@fEachUseful);
  result := not (stfRejectEach in Flags);
end;

procedure TRunCase.OnAfterCertificate(Socket: TNetSocket;
  Context: PNetTlsContext; TLS, Peer: pointer);
begin
  LockedInc32(@fAfterCount);
  if (Socket <> nil) and
     (Context <> nil) and
     (TLS <> nil) and
     (Peer <> nil) and
     (Context^.PeerCert = Peer) and
     (Context^.PeerIssuer <> '') and
     (Context^.PeerSubject <> '') and
     (Context^.PeerInfo <> '') and
     (Context^.CipherName <> '') then
    LockedInc32(@fAfterUseful);
end;

function TRunCase.DoHugeRequest(Ctxt: THttpServerRequestAbstract): cardinal;
var
  tls: INetTls;
  identity: TNetTlsClientCertificate;
  hash, serial: RawUtf8;
  verified: boolean;
  digest: THash512Rec;
  deadline: Int64;
begin
  result := HTTP_SUCCESS;
  tls := (Ctxt.Connection as THttpAsyncServerConnection).Secure;
  if tls <> nil then
  begin
    Test.Check(tls.GetAcceptState(@deadline) = tasReady,
      'TLS accepted before HTTP dispatch');
    Test.CheckEqual(deadline, 0, 'TLS accept deadline cleared');
    identity.Der := tls.GetRawLocal(@hash);
    fLocalCertMatches :=
      (identity.Der = Server.Save(cccCertOnly, '', ccfBinary)) and
      (HashForChannelBinding(identity.Der, hash, digest) = 32);
    // Exercise both server providers, including the TLS 1.3 key-update case.
    identity.Der := 'stale';
    identity.Subject := 'stale';
    identity.Issuer := 'stale';
    identity.Serial := 'stale';
    verified := tls.VerifiedClientCertificate(@identity);
    if (Client = nil) or (stfOneWayTls in Flags) or (stfEachInvalid in Flags) then
    begin
      Test.Check(not verified, 'no verified client');
      Test.Check(identity.Der = '', 'no verified client DER');
      Test.CheckEqual(identity.Subject, '', 'no verified client subject');
      Test.CheckEqual(identity.Issuer, '', 'no verified client issuer');
      Test.CheckEqual(identity.Serial, '', 'no verified client serial');
    end
    else if stfExpected in Flags then
    begin
      Test.Check(verified, 'verified client');
      Test.Check(identity.Der = Client.Save(cccCertOnly, '', ccfBinary), 'verified client DER');
      Test.CheckEqual(identity.Subject, XNameAsRfc2253(Client.GetSubject('DER')),
        'cached verified client subject DN');
      Test.CheckEqual(identity.Issuer, XNameAsRfc2253(Client.GetIssuer('DER')),
        'cached verified client issuer DN');
      serial := HumanHexToBin(Client.GetSerial);
      Test.CheckEqual(identity.Serial, AsnSerialToHex(pointer(serial), length(serial)),
        'cached verified client serial');
      Test.Check(identity.Subject <> '', 'verified client subject was not formatted');
      Test.Check(identity.Issuer <> '', 'verified client issuer was not formatted');
      Test.Check(identity.Serial <> '', 'verified client serial was not formatted');
    end;
  end;
  if Ctxt.Url <> '/huge' then
  begin
    Ctxt.OutContent := 'ok';
    exit;
  end;
  fHugeLength := length(Ctxt.InContent);
  fHugeHash := crc32cHash(Ctxt.InContent);
  Ctxt.OutContent := Make(['ok ', fHugeLength, ' ', CardinalToHexShort(fHugeHash)]);
end;

function TRunCase.TlsClient(const Port: RawUtf8;
  const Certificate: ICryptCert): boolean;
var
  socket: TNetSocket;
  secure: INetTls;
  tls: TNetTlsContext;
  clientCng: ICryptCertCng;
  provider: TWinCertKeyProviderInfo;
  providerHandle: NCRYPT_PROV_HANDLE;
  importedKey: NCRYPT_KEY_HANDLE;
  providerName, keyName: SynUnicode;
  keyfile: TFileName;
  request, reply: RawByteString;
  len, pos: integer;
  updated: boolean;
  ssl: PSSL;
  chain: PX509DynArray;
  found: boolean;
  net: TNetResult;
  log: ISynLog;
begin
  TSynLog.EnterLocal(log, 'TlsClient %', [Port], self);
  result := false;
  fClientError := '';
  fClientKeyReady := false;
  socket := nil;
  keyfile := '';
  try
    if NewTcpClientSocket('127.0.0.1', Port, 5000, socket) <> nrOK then
      raise ESynException.Create('unable to connect the focused mTLS client');
    InitNetTlsContext(tls);
    tls.IgnoreCertificateErrors := true; // the test server identity is private
    tls.DisableTls13 := stfDisableTls13 in Flags;
    if stfSchannelClient in Flags then
    begin
      if Certificate <> nil then
      begin
        // Use the production ICryptCertCng factory, not a test-only KSP owner.
        clientCng := TCryptCertCng.LoadPkcs12(
          Certificate.Save(cccCertWithPrivateKey, '3des=mtls-test', ccfBinary),
          'mtls-test', TSynLog, {ForSchannel=}true);
        if clientCng = nil then
          raise ESynException.Create('Schannel client CNG PFX import failed');
        if not WinCertCtxtKeyProvider(clientCng.WinContext, provider) or
           (provider.ProviderType <> 0) or // LoadPKCS12() is CNG-only
           (provider.Provider = '') or
           (provider.Container = '') then
          raise ESynException.Create('Schannel client needs a persisted CNG key');
        fClientKeyReady := true;
        tls.CertificateRaw := clientCng.WinContext;
      end;
      secure := NewSChannelNetTls;
    end
    else
    begin
      if Certificate <> nil then
      begin
        tls.CertificateBin := Certificate.Save(cccCertOnly, '', ccfPem);
        keyfile := MakeString([Test.WorkDir, 'schannel-mtls-client-', Port, '.pem']);
        if not FileFromString(
            Certificate.Save(cccPrivateKeyOnly, '', ccfPem), keyfile) then
          raise ESynException.Create('unable to save the focused mTLS client key');
        tls.PrivateKeyFile := StringToUtf8(keyfile);
      end;
      secure := NewOpenSslNetTls;
    end;
    secure.AfterConnection(socket, tls, 'localhost');
    if stfRequireTls13 in Flags then
      Test.CheckUtf8(PosEx('TLSv1.3', tls.CipherName) <> 0,
        'expected TLS 1.3, negotiated %', [tls.CipherName]);
    if Intermediate <> nil then
    begin
      // Inspect the actual TLS Certificate message: the OpenSSL client did
      // not install the issuing CA or intermediate in its own trust store.
      ssl := secure.GetRawTls;
      if ssl = nil then
        raise ESynException.Create('missing OpenSSL client context');
      chain := ssl^.PeerCertificates; // borrowed certificates
      found := false;
      for pos := 0 to high(chain) do
        if chain[pos]^.ToBinary = Intermediate.Save(cccCertOnly, '', ccfBinary) then
          found := true;
      Test.Check(found, 'intermediate missing from TLS peer chain');
    end;
    if stfHugeContent in Flags then
      request := Make([
        'POST /huge HTTP/1.1'#13#10 +
        'Host: localhost'#13#10 +
        'Content-Type: application/octet-stream'#13#10 +
        'Content-Length: ', length(Body), #13#10 +
        'Connection: close'#13#10#13#10])
    else
      request := 'GET / HTTP/1.0'#13#10'Host: localhost'#13#10#13#10;
    if Assigned(log) then
      log.Log(sllDebug, 'TlsClient: Afterconnection cipher=% request=%',
        [tls.CipherName, request], self);
    len := length(request);
    net := secure.Send(pointer(request), len);
    if (net <> nrOK) or
       (len <> length(request)) then
      raise ESynException.Create('mTLS client could not send HTTP headers');
    if stfHugeContent in Flags then
    begin
      updated := false;
      pos := 1;
      while pos <= length(Body) do
      begin
        len := MinPtrInt(32749, length(Body) - pos + 1);     // per 32KB chunk
        net := secure.Send(@PByteArray(Body)[pos - 1], len);
        if net = nrRetry then
          continue;
        if net <> nrOK then
          raise ESynException.CreateUtf8(
            'huge TLS send failed % at %', [ToText(net)^, pos]);
        if len <= 0 then // typical Send() len = 16384
          raise ESynException.Create('huge TLS send made no progress');
        inc(pos, len);
        if (stfKeyUpdate in Flags) and
           not updated and
           (pos > length(body) shr 1) then
        begin
          ssl := secure.GetRawTls;
          if Test.Check(ssl <> nil, 'OpenSSL raw TLS') then
            Test.CheckEqual(
              SSL_key_update(ssl, SSL_KEY_UPDATE_REQUESTED), OPENSSLSUCCESS,
              'SSL_key_update');
          updated := true;
        end;
      end;
      Test.Check((stfKeyUpdate in Flags) = updated, 'missing SSL_key_update');
    end;
    if [stfExpected, stfSchannelClient, stfOpenSslServer,
        stfDisableTls13] <= Flags then
    begin
      Test.CheckUtf8(PosEx('TLSv1.2', tls.CipherName) <> 0,
        'expected TLS 1.2, negotiated %', [tls.CipherName]);
      Test.Check(SChannelTestReceivePending(ObjectFromInterface(secure)),
        'SChannel pending encrypted TLS record');
    end;
    SetLength(reply, 4096);
    len := length(reply);
    net := secure.Receive(pointer(reply), len);
    SetLength(reply, len);
    result := (net = nrOK) and
              (PosEx('HTTP/', reply) = 1);
    if result and (stfExpected in Flags) then
    begin
      if Certificate = nil then
        Test.Check(secure.GetRawLocal = '', 'no TLS client certificate')
      else
        Test.Check(secure.GetRawLocal =
          Certificate.Save(cccCertOnly, '', ccfBinary), 'local TLS client leaf');
      Test.Check(secure.GetRawCert = Server.Save(cccCertOnly, '', ccfBinary),
        'remote TLS server leaf');
    end;
    if Assigned(log) then
      log.Log(sllDebug, 'TlsClient Receive: reply=%', [reply], self);
    if not result then
      fClientError := FormatUtf8('mTLS server closed the connection (% %)',
        [ToText(net)^, tls.LastError])
    else if stfHugeContent in Flags then
    begin
      Test.CheckEqual(fHugeLength, length(Body), 'SChannel huge length');
      Test.CheckEqual(fHugeHash, ExpectedHash, 'SChannel huge hash');
    end;
  except
    on E: Exception do
      Make([E, ': ', E.Message], fClientError);
  end;
  secure := nil; // release Schannel credentials before deleting CNG keys
  tls.CertificateRaw := nil;
  clientCng := nil; // deletes test-owned persisted CNG keys
  if fClientKeyReady then
  begin
    // Verify that releasing ICryptCertCng removed its temporary named key.
    providerName := Utf8ToSynUnicode(provider.Provider);
    keyName := Utf8ToSynUnicode(provider.Container);
    providerHandle := nil;
    if Test.Check(NCrypt.OpenStorageProvider(providerHandle,
         pointer(providerName), 0) = NO_ERROR, 'open CNG cleanup provider') then
    try
      importedKey := nil;
      if NCrypt.OpenKey(providerHandle, importedKey, pointer(keyName), 0,
           provider.Flags and NCRYPT_MACHINE_KEY_FLAG) = NO_ERROR then
      begin
        NCrypt.FreeObject(NCRYPT_HANDLE(importedKey));
        Test.Check(false, 'Schannel client PFX key was not deleted');
      end;
    finally
      NCrypt.FreeObject(NCRYPT_HANDLE(providerHandle));
    end;
  end;
  if socket <> nil then
    socket.ShutdownAndClose(false);
  if keyfile <> '' then
    DeleteFile(keyfile);
end;

class procedure TRunCase.DoRunCase(Sender: TObject);
var
  runcase: TRunCase;
begin
  try
    runcase := nil;
    try
      runcase := Sender as TRunCase;
      runcase.Execute;
    except
      on E: Exception do
      begin
        TSynLog.Add.Log(sllDebug, 'Execute raised %', [E.ClassType]);
        if Assigned(runcase) then
          runcase.Test.CheckUtf8(PClass(E)^ = ENetSock, 'Raised %', [E]);
      end;
    end;
  finally
    Sender.Free;
  end;
end;

procedure TRunCase.Execute;
var
  http: THttpServerSocketGeneric;
  tls: TNetTlsContext;
  cafile, keyfile: TFileName;
  der: RawByteString;
  raw: PCCERT_CONTEXT;
  connected: boolean;
  log: ISynLog;
  chain: Pstack_st_X509;
  castore: TWinCertStore;
  cacert: mormot.core.os.security.PCCERT_CONTEXT;
  found: boolean;
begin
  TSynLog.EnterLocal(log, 'Execute %', [Port], self);
  cafile := '';
  keyfile := '';
  raw := nil;
  InitNetTlsContext(tls);
  if not (stfOpenSslServer in Flags) and not (stfPemServer in Flags) then
  begin
    tls.PrivatePassword := 'mtls-test';
    if Intermediate = nil then
      tls.CertificateBin := Server.Save(
        cccCertWithPrivateKey, '3des=mtls-test', ccfBinary)
    else
    begin
      // include the issuer in the PFX, preserving the legacy Windows format
      chain := NewOpenSslStack;
      if chain = nil then
        raise ESynException.Create('unable to allocate PFX certificate stack');
      try
        if chain^.Add(Intermediate.Handle) <> 1 then
          raise ESynException.Create('unable to add PFX intermediate');
        tls.CertificateBin := PX509(Server.Handle)^.ToPkcs12(
          PEVP_PKEY(Server.PrivateKeyHandle), tls.PrivatePassword, chain,
          NID_pbe_WithSHA1And3_Key_TripleDES_CBC,
          NID_pbe_WithSHA1And3_Key_TripleDES_CBC, 0, 1, EVP_sha1);
        if tls.CertificateBin = '' then
          raise ESynException.Create('unable to build PFX certificate chain');
      finally
        chain^.Free; // certificates are owned by the ICryptCert instances
      end;
    end;
  end
  else
  begin
    tls.CertificateBin := Server.Save(cccCertOnly, '', ccfPem);
    if Intermediate <> nil then
      tls.CertificateBin := tls.CertificateBin + Intermediate.Save(cccCertOnly, '', ccfPem);
    keyfile := MakeString([Test.WorkDir, 'pem-mtls-server-', Port, '.pem']);
    if stfPemEncrypted in Flags then
      tls.PrivatePassword := 'mtls-test';
    Test.Check(FileFromString(
      Server.Save(cccPrivateKeyOnly, tls.PrivatePassword, ccfPem), keyfile));
    tls.PrivateKeyFile := StringToUtf8(keyfile);
  end;
  tls.ClientCertificateAuthentication := not (stfOneWayTls in Flags);
  tls.IgnoreCertificateErrors := true; // must not disable server mTLS checks
  tls.DisableTls13 := stfDisableTls13 in Flags;
  tls.WithPeerInfo := true;
  if stfCallbacks in Flags then
  begin
    tls.OnEachPeerVerify    := OnEachCertificate;
    tls.OnAfterPeerValidate := OnAfterCertificate;
  end;
  case Trust of
    sttDefault:
      ; // no explicit CA to use normal Windows trust
    sttFile:
      begin
        cafile := MakeString([Test.WorkDir, 'schannel-mtls-ca-', Port, '.pem']);
        Test.Check(FileFromString(
          Authority.Save(cccCertOnly, '', ccfPem), cafile));
        tls.CACertificatesFile := StringToUtf8(cafile);
      end;
    sttRaw:
      begin
        der := Authority.Save(cccCertOnly, '', ccfBinary);
        raw := CertCreateCertificateContext(X509_ASN_ENCODING,
          pointer(der), length(der));
        Test.Check(raw <> nil);
        SetLength(tls.CACertificatesRaw, 1);
        tls.CACertificatesRaw[0] := raw;
      end;
    sttSystem:
      tls.CASystemStores := [scsRoot];
  end;
  http := THttpAsyncServer.Create(Port, nil, nil, Join(['mtls-', Port]),
    {threads=}1, 5000, [hsoEnableTls], TSynLog);
  try
    if Trust = sttRaw then
    begin
      Test.CheckEqual(length(tls.CACertificatesRaw), 1,
        'CACertificatesRaw length before WaitStarted');
      Test.Check(tls.CACertificatesRaw[0] = raw,
        'CACertificatesRaw pointer before WaitStarted');
      Test.Check(tls.CACertificatesFile = '',
        'unexpected CACertificatesFile');
      Test.Check(tls.CASystemStores = [],
        'unexpected CASystemStores');
    end;
    // also verify local certificate retrieval for ordinary GET/mTLS requests
    http.OnRequest := DoHugeRequest;
    if stfHugeContent in Flags then
      // otherwise the default maximum body size may interfere
      http.MaximumAllowedContentLength := length(Body) * 2;
    http.WaitStarted(10, @tls);
    // AfterBind owns independent references/copies of all custom trust input.
    if raw <> nil then
    begin
      CertFreeCertificateContext(raw);
      raw := nil;
    end;
    if cafile <> '' then
      DeleteFile(cafile);
    if keyfile <> '' then
      DeleteFile(keyfile);
    connected := TlsClient(Port, Client);
    // Reject a false-positive negative test caused by client setup failure.
    if (stfSchannelClient in Flags) and
       (Client <> nil) then
    begin
      Test.Check(fClientKeyReady, 'Schannel client PFX was not imported');
      Test.CheckUtf8(PosEx('SEC_E_NO_CREDENTIALS', fClientError) = 0,
        'Schannel rejected the imported CNG key: %', [fClientError]);
    end;
    if Assigned(log) then
      log.Log(sllDebug, 'Execute: connected=% fEachCount=% fAfterCount=% ' +
        'fAfterUseful=% fEachCount=% fEachInvalid=%',
        [ord(connected), fEachCount, fAfterCount,
         fAfterUseful, fEachCount, fEachInvalid], self);
    Test.CheckUtf8(connected = (stfExpected in Flags), 'connected=% expected=% [%]',
      [ord(connected), ord(stfExpected in Flags), fClientError]);
    if connected and (stfExpected in Flags) then
      Test.Check(fLocalCertMatches, 'actual local TLS server certificate and hash');
    if (stfCallbacks in Flags) and
       not (stfRejectEach in Flags) then
    begin
      Test.Check(fEachCount > 0, 'eachcount1');
      Test.CheckEqual(fEachUseful, fEachCount);
      Test.CheckEqual(fAfterCount, 1);
      Test.CheckEqual(fAfterUseful, 1);
    end
    else if stfRejectEach in Flags then
    begin
      Test.Check(fEachCount > 0, 'eachcount2');
      Test.CheckEqual(fAfterCount, 0);
    end;
    if stfEachInvalid in Flags then
      Test.Check(fEachInvalid > 0, 'EachInvalid');
  finally
    http.Free;
    if SChannelWow64TempCA and
       (wsWow64 in WindowsSpecs) and
       (Intermediate <> nil) and
       not (stfOpenSslServer in Flags) then
    begin
      // freshly generated intermediate must be gone after credential release
      der := Intermediate.Save(cccCertOnly, '', ccfBinary);
      castore := TWinCertStore.Create(scsCA);
      try
        Test.Check(castore.Handle <> nil, 'open CurrentUser CA after shutdown');
        found := false;
        while castore.Next do
        begin
          cacert := castore.Context;
          if (cacert^.cbCertEncoded = cardinal(length(der))) and
             mormot.core.base.CompareMem(cacert^.pbCertEncoded,
               pointer(der), length(der)) then
          begin
            found := true;
            break;
          end;
        end;
        Test.Check(not found, 'temporary intermediate left in CA');
      finally
        castore.Free;
      end;
    end;
    if raw <> nil then
      CertFreeCertificateContext(raw);
    if cafile <> '' then
      DeleteFile(cafile);
    if keyfile <> '' then
      DeleteFile(keyfile);
  end;
end;

{$endif SCHANNEL_VERIFY}

{$ifdef OSWINDOWS}

procedure TNetworkProtocols._SChannel;
{$ifdef SCHANNEL_VERIFY}
var
  body: RawByteString; // reuse the same 16MB random content
  expectedHash: cardinal;

  procedure RunCase(const Port: RawUtf8; Trust: TSChannelTestTrust;
    const Server, Authority, Client: ICryptCert; Flags: TSChannelTestFlags = [];
    const Intermediate: ICryptCert = nil);
  var
    c: TRunCase;
  begin
    c := TRunCase.Create;
    c.Test := self;
    c.Port := Port;
    c.Trust := Trust;
    c.Server := Server;
    c.Authority := Authority;
    c.Client := Client;
    c.Intermediate := Intermediate;
    c.Flags := Flags;
    c.Body := body;
    c.ExpectedHash := expectedHash;
    Run(TRunCase.DoRunCase, c, Port);
  end;

var
  previous: TNewNetTls;
  previousTempCA: boolean;
  algo: TCryptCertAlgo;
  store: TWinCertStore;
  ca, unknownca, intermediate, chained, intermediate13, chained13: ICryptCert;
  server, valid, unknown, expired, wrongusage: ICryptCert;
  {$endif SCHANNEL_VERIFY}
begin
  _SChannelPem;
  {$ifdef SCHANNEL_VERIFY}
  if OSVersion < wSeven then // no TLS 1.2 available before Windows Seven
  begin
    AddConsole('Deprecated system: skipping SChannel mTLS');
    exit;
  end;
  if not OpenSslIsAvailable then
  begin
    AddConsole('OpenSSL unavailable: skipping SChannel mTLS integration test');
    exit;
  end;
  // P-256 key generation is much faster than RSA-2048 and is supported by
  // both the OpenSSL test client and the CNG-backed SChannel server
  algo := CryptCertOpenSsl[caaES256]; // CryptCertX509[] makes error
  if algo = nil then
  begin
    Check(false, 'OpenSSL X.509 ECDSA P-256 support unavailable');
    exit;
  end;
  ca := algo.Generate([cuCA, cuKeyCertSign], 'mORMot SChannel test CA');
  unknownca  := algo.Generate([cuCA, cuKeyCertSign], 'mORMot unknown test CA');
  server     := algo.Generate([cuTlsServer], 'localhost', ca);
  intermediate := algo.Generate([cuCA, cuKeyCertSign], 'mORMot PEM intermediate', ca);
  chained := algo.Generate([cuTlsServer], 'localhost', intermediate);
  valid      := algo.Generate([cuTlsClient], 'valid client', ca);
  unknown    := algo.Generate([cuTlsClient], 'unknown client', unknownca);
  expired    := algo.Generate([cuTlsClient], 'expired client', ca, -2, -10);
  wrongusage := algo.Generate([cuTlsServer], 'wrong usage client', ca);
  Check(ca <> nil, 'ca');
  Check(unknownca <> nil, 'unknownca');
  Check(server <> nil, 'server');
  Check(valid <> nil, 'valid');
  Check(unknown <> nil, 'unknown');
  Check(expired <> nil, 'expired');
  Check(wrongusage <> nil, 'wrongusage');
  RandomByteString(16 shl 20 + 7777, body); // 16 MB seems fair enough
  expectedHash := crc32cHash(body);
  // -------- first pass using SChannel on server side
  previous := NewNetTls;
  previousTempCA := SChannelWow64TempCA;
  SChannelWow64TempCA := wsWow64 in WindowsSpecs;
  NewNetTls := NewSChannelNetTls; // server under test; client is explicit OpenSSL
  try
    // accept a valid client certificate from the configured CA
    RunCase('18991', sttFile, server, ca, valid,
      [stfExpected, stfCallbacks]);
    // reject a client providing no certificate
    RunCase('18992', sttFile, server, ca, nil);
    // reject a client certificate issued by an unknown CA
    RunCase('18993', sttFile, server, ca, unknown);
    // reject an expired client certificate
    RunCase('18994', sttFile, server, ca, expired);
    // reject a certificate without the TLS client usage
    RunCase('18995', sttFile, server, ca, wrongusage);
    // accept a valid client using a raw PCCERT_CONTEXT trust anchor
    RunCase('18996', sttRaw, server, ca, valid,
      [stfExpected]);
    // reject the private CA when using default Windows trust
    RunCase('18997', sttDefault, server, ca, valid);
    // let OnEachPeerVerify reject an otherwise valid client
    RunCase('18998', sttFile, server, ca, valid,
      [stfCallbacks, stfRejectEach]);
    // let OnEachPeerVerify override an expired-certificate error
    RunCase('18999', sttFile, server, ca, expired,
      [stfExpected, stfCallbacks, stfEachInvalid]);
    // accept a valid client over TLS 1.2 with TLS 1.3 disabled
    RunCase('19000', sttFile, server, ca, valid,
      [stfExpected, stfDisableTls13]);
    // prove that the unknown client is valid when its issuing CA is trusted
    RunCase('19001', sttFile, server, unknownca, unknown,
      [stfExpected]);
    // existing one-way SChannel HTTPS behavior must remain unchanged
    RunCase('19002', sttFile, server, ca, nil,
      [stfExpected, stfOneWayTls]);
    // same mTLS policy and wire handshake with native PEM server credentials
    RunCase('19021', sttFile, server, ca, valid,
      [stfExpected, stfPemServer, stfDisableTls13]);
    RunCase('19022', sttFile, server, ca, valid,
      [stfExpected, stfPemServer, stfPemEncrypted, stfDisableTls13]);
    RunCase('19023', sttFile, server, ca, unknown,
      [stfPemServer, stfDisableTls13]);
    // issue #964: wire chain from the private store, with the legacy API
    RunCase('19024', sttFile, chained, ca, valid,
      [stfExpected, stfPemServer, stfDisableTls13], intermediate);
    if SChannelEnableTls13 and
       (wsTls13 in WindowsSpecs) and
       (OpenSslVersion >= $10101000) then
    begin
      // use a fresh chain to avoid sharing any issuer cache with 19024
      intermediate13 := algo.Generate([cuCA, cuKeyCertSign],
        'mORMot PEM TLS 1.3 intermediate', ca);
      Check(intermediate13 <> nil, 'intermediate13');
      chained13 := algo.Generate([cuTlsServer], 'localhost', intermediate13);
      Check(chained13 <> nil, 'chained13');
      RunCase('19025', sttFile, chained13, ca, valid,
        [stfExpected, stfPemServer, stfRequireTls13], intermediate13);
    end;
    // issue #964: PFX import uses its own memory store too (fresh issuers)
    intermediate := algo.Generate([cuCA, cuKeyCertSign],
      'mORMot PFX TLS 1.2 intermediate', ca);
    Check(intermediate <> nil, 'PFX intermediate');
    chained := algo.Generate([cuTlsServer], 'localhost', intermediate);
    Check(chained <> nil, 'PFX server');
    RunCase('19026', sttFile, chained, ca, valid,
      [stfExpected, stfDisableTls13], intermediate);
    if SChannelEnableTls13 and
       (wsTls13 in WindowsSpecs) and
       (OpenSslVersion >= $10101000) then
    begin
      intermediate13 := algo.Generate([cuCA, cuKeyCertSign],
        'mORMot PFX TLS 1.3 intermediate', ca);
      Check(intermediate13 <> nil, 'PFX intermediate13');
      chained13 := algo.Generate([cuTlsServer], 'localhost', intermediate13);
      Check(chained13 <> nil, 'PFX server13');
      RunCase('19027', sttFile, chained13, ca, valid,
        [stfExpected, stfRequireTls13], intermediate13);
    end;
    // validate many TLS records (huge POST) over TLS 1.2
    RunCase('19003', sttFile, server, ca, valid,
      [stfExpected, stfHugeContent, stfDisableTls13]);
    // Schannel client using a persisted, automatically cleaned-up PFX key
    RunCase('19006', sttFile, server, ca, valid,
      [stfExpected, stfSchannelClient, stfDisableTls13]);
    // no client certificate: server must reject the request
    RunCase('19007', sttFile, server, ca, nil,
      [stfSchannelClient, stfDisableTls13]);
    // an unknown client CA must not be accepted
    RunCase('19008', sttFile, server, ca, unknown,
      [stfSchannelClient, stfDisableTls13]);
    // same with TLS 1.3 where supported
    if OSVersion >= wEleven then
    begin
      // validate huge POST over SChannel TLS 1.3
      RunCase('19004', sttFile, server, ca, valid,
        [stfExpected, stfHugeContent]);
      // trigger TLS 1.3 renegotiation from client side
      RunCase('19005', sttFile, server, ca, valid,
        [stfExpected, stfHugeContent, stfKeyUpdate]);
    end;
    RunWait;
    // -------- second pass using OpenSSL on server side
    NewNetTls := NewOpenSslNetTls;
    // accept a valid client certificate from the configured CA
    RunCase('19010', sttFile, server, ca, valid,
      [stfExpected, stfCallbacks, stfOpenSslServer]);
    // CASystemStores integration test with OpenSSL
    store := TWinCertStore.Create(scsRoot);
    try
      if store.Next then
        RunCase('19011', sttSystem, server, ca, valid,
          [stfOpenSslServer])
      else
        AddConsole('empty current-user ROOT store: skip 19011');
    finally
      store.Free;
    end;
    // missing client certificate must be rejected by OpenSSL
    RunCase('19012', sttFile, server, ca, nil,
      [stfOpenSslServer]);
    // an OpenSSL callback must be able to reject an otherwise valid certificate
    RunCase('19013', sttFile, server, ca, valid,
      [stfCallbacks, stfRejectEach, stfOpenSslServer]);
    // an OpenSSL callback may override an expired-certificate error
    RunCase('19014', sttFile, server, ca, expired,
      [stfExpected, stfCallbacks, stfOpenSslServer, stfEachInvalid]);
    // existing one-way OpenSSL HTTPS behavior must remain unchanged
    RunCase('19015', sttFile, server, ca, nil,
      [stfExpected, stfOneWayTls, stfOpenSslServer]);
    // validate huge POST over OpenSSL
    RunCase('19016', sttFile, server, ca, valid,
      [stfExpected, stfHugeContent]);
    // trigger TLS 1.3 renegotiation from client side
    RunCase('19017', sttFile, server, ca, valid,
      [stfExpected, stfHugeContent, stfKeyUpdate]);
    // Schannel client interoperability with an OpenSSL mTLS server
    RunCase('19018', sttFile, server, ca, valid,
      [stfExpected, stfOpenSslServer, stfSchannelClient, stfDisableTls13]);
    RunCase('19019', sttFile, server, ca, nil,
      [stfOpenSslServer, stfSchannelClient, stfDisableTls13]);
    RunCase('19020', sttFile, server, ca, unknown,
      [stfOpenSslServer, stfSchannelClient, stfDisableTls13]);
    RunWait;
  finally
    NewNetTls := previous;
    SChannelWow64TempCA := previousTempCA;
  end;
  {$endif SCHANNEL_VERIFY}
end;

procedure TNetworkProtocols._SChannelPem;
const
  PWD = 'mormot-pem-test';
var
  cert, other: ICryptCert;
  leaf, key, wrong, encrypted: RawByteString;
  identity: TWinCertIdentity;
  provider: TWinCertKeyProviderInfo;
  prov: NCRYPT_PROV_HANDLE;
  imported: NCRYPT_KEY_HANDLE;
  providerName, containerName: SynUnicode;
  tls: TNetTlsContext;
  secure: INetTls;
  keyfile, certfile: TFileName;
  rejected: boolean;
  algo: TCryptAsymAlgo;

  procedure Reject(const CertPem, KeyPem: RawByteString; const Password: SpiUtf8);
  var
    bad: TWinCertIdentity;
  begin
    rejected := false;
    try
      bad := TWinCertIdentity.CreatePem(CertPem, KeyPem, Password);
      bad.Free;
    except
      on E: EOSSecurity do
        rejected := true;
    end;
    Check(rejected, 'invalid PEM identity was accepted');
  end;

  procedure ImportAndRelease(const Pem: RawByteString; const Password: SpiUtf8);
  begin
    identity := TWinCertIdentity.CreatePem(leaf, Pem, Password);
    try
      Check(WinCertCtxtKeyProvider(identity.Certificate, provider));
      Check(provider.ProviderType = 0);
      Check(provider.Container <> '');
      providerName := SynUnicode(provider.Provider);
      containerName := SynUnicode(provider.Container);
      prov := nil;
      CheckEqual(NCrypt.OpenStorageProvider(prov, pointer(providerName), 0), 0);
      if prov <> nil then
      try
        imported := nil;
        CheckEqual(NCrypt.OpenKey(prov, imported, pointer(containerName), 0, 0), 0);
        if imported <> nil then
          NCrypt.FreeObject(imported);
      finally
        NCrypt.FreeObject(prov);
      end;
    finally
      identity.Free;
    end;
    prov := nil;
    CheckEqual(NCrypt.OpenStorageProvider(prov, pointer(providerName), 0), 0);
    if prov <> nil then
    try
      imported := nil;
      Check(NCrypt.OpenKey(prov, imported, pointer(containerName), 0, 0) <> 0,
        'owned PEM CNG key survived destruction');
      if imported <> nil then
        NCrypt.FreeObject(imported);
    finally
      NCrypt.FreeObject(prov);
    end;
  end;

begin
  if (OSVersion < wSeven) or
     (wsWeakCng in WindowsSpecs) then
    exit;
  for algo := low(TCryptAsymAlgo) to high(TCryptAsymAlgo) do
    if algo in [caaES256, caaRS256] then
    begin
      cert := CryptCertX509[algo].Generate([cuTlsServer], 'localhost');
      other := CryptCertX509[algo].Generate([cuTlsServer], 'localhost');
      leaf := cert.Save(cccCertOnly, '', ccfPem);
      key := cert.Save(cccPrivateKeyOnly, '', ccfPem);
      wrong := other.Save(cccPrivateKeyOnly, '', ccfPem);
      encrypted := cert.Save(cccPrivateKeyOnly, PWD, ccfPem);
      keyfile := MakeString([WorkDir, 'schannel-native-key-', ord(algo), '.pem']);
      certfile := MakeString([WorkDir, 'schannel-native-cert-', ord(algo), '.pem']);
      try
        ImportAndRelease(key, '');
        ImportAndRelease(encrypted, PWD);
        Reject(leaf, wrong, '');
        Reject(leaf, encrypted, 'wrong-password');
        Reject(leaf, key + key, '');
        Reject(leaf + other.Save(cccCertOnly, '', ccfPem), key, '');
        // Exercise the real low-level TLS entry point, without OpenSSL TLS.
        Check(FileFromString(encrypted, keyfile));
        InitNetTlsContext(tls);
        tls.CertificateBin := leaf;
        tls.PrivateKeyFile := StringToUtf8(keyfile);
        tls.PrivatePassword := PWD;
        secure := NewSChannelNetTls;
        secure.AfterBind(nil, tls, 'localhost');
        Check(tls.AcceptCert <> nil);
        secure := nil;
        Check(FileFromString(leaf, certfile));
        InitNetTlsContext(tls, true, certfile, keyfile, PWD);
        secure := NewSChannelNetTls;
        secure.AfterBind(nil, tls, 'localhost');
        Check(tls.AcceptCert <> nil);
        secure := nil;
      finally
        secure := nil;
        DeleteFile(keyfile);
        DeleteFile(certfile);
        FillZero(key);
        FillZero(wrong);
        FillZero(encrypted);
      end;
    end;
end;

{$endif OSWINDOWS}

end.

