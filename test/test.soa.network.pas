/// regression tests for RESTful SOA over Http or WebSockets
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.soa.network;

interface

{$I ..\src\mormot.defines.inc}

uses
  sysutils,
  contnrs,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.threads,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.crypt.core,
  mormot.core.data,
  mormot.core.variants,
  mormot.core.json,
  mormot.core.log,
  mormot.core.perf,
  mormot.core.search,
  mormot.core.mustache,
  mormot.core.test,
  mormot.core.interfaces,
  mormot.crypt.jwt,
  mormot.net.client,
  mormot.net.server,
  mormot.net.relay,
  mormot.net.http,
  mormot.net.ws.core,
  mormot.net.ws.client,
  mormot.net.ws.server,
  mormot.db.core,
  mormot.db.nosql.bson,
  mormot.orm.core,
  mormot.orm.rest,
  mormot.orm.storage,
  mormot.orm.sqlite3,
  mormot.orm.client,
  mormot.orm.server,
  mormot.soa.core,
  mormot.soa.server,
  mormot.rest.core,
  mormot.rest.client,
  mormot.rest.server,
  mormot.rest.memserver,
  mormot.rest.sqlite3,
  mormot.rest.http.client,
  mormot.rest.http.server,
  mormot.db.raw.sqlite3,
  mormot.db.raw.sqlite3.static,
  test.core.data,
  test.core.base,
  test.orm.core;


type
  /// SOA callback definition as expected by TTestBidirectionalRemoteConnection
  IBidirCallback = interface(IInvokable)
    ['{5C5818CC-FFBA-445C-82C1-39F45B84520C}']
    procedure AsyncEvent(a: integer);
    function Value: Integer;
  end;

  /// SOA service definition as expected by TTestBidirectionalRemoteConnection
  IBidirService = interface(IServiceWithCallbackReleased)
    ['{0984A2DA-FD1F-49D6-ACFE-4D45CF08CA1B}']
    function TestRest(a, b: integer; out c: RawUtf8): variant;
    function TestRestCustom(a: integer): TServiceCustomAnswer;
    function TestRestStatus(a: integer): TServiceCustomStatus;
    function TestCallback(d: Integer; const callback: IBidirCallback): boolean;
    procedure LaunchAsyncCallback(a: integer);
    procedure RemoveCallback;
  end;

  TBidirServer = class(TInterfacedObject, IBidirService)
  protected
    fCallback: IBidirCallback;
    fRegistered, fReleased: integer;
    procedure CallbackReleased(const callback: IInvokable;
      const interfaceName: RawUtf8);
    // IBidirService implementation methods
    function TestRest(a, b: integer; out c: RawUtf8): variant;
    function TestRestCustom(a: integer): TServiceCustomAnswer;
    function TestRestStatus(a: integer): TServiceCustomStatus;
    function TestCallback(d: Integer; const callback: IBidirCallback): boolean;
    procedure LaunchAsyncCallback(a: integer);
    procedure RemoveCallback;
  public
    function LaunchSynchCallback: integer;
  end;

  /// a test case for all bidirectional remote access, e.g. WebSockets
  TTestBidirectionalRemoteConnection = class(TSynTestCase)
  protected
    fHttpServer: TRestHttpServer;
    fServer: TRestServerFullMemory;
    fBidirServer: TBidirServer;
    fPublicRelayClientsPort, fPublicRelayPort: RawUtf8;
    fPublicRelay: TPublicRelay;
    fPrivateRelay: TPrivateRelay;
    fClosed, fDisconnected, fUpgraded, fAttempts: integer;
    fMoves, fRestored, fMoved: integer;
    fFrom: Int64;
    fCut: THttpClientWebSockets;
    fOther: array[0..1] of TLoggedWorkThread;
    fOtherDone: TSynEvent;
    fOtherState: TWebSocketProcessState;
    fOtherCount, fOtherStatus, fUnregisterUnlocked: integer;
    procedure DoIdle(Sender: TSynBackgroundThreadAbstract; ElapsedMS: integer);
    procedure OtherUpgrade(Sender: TRestClientUri);
    procedure OtherSocket(Sender: TObject);
    procedure OtherRequest(Sender: TObject);
    function OtherBeforeCall(Sender: TRestClientUri;
      var Call: TRestUriParams): boolean;
    function CloseBeforeRestore(Sender: TRestClientUri;
      var Call: TRestUriParams): boolean;
    procedure AfterMove(Ctxt: TRestServerUriContext);
    function BeforeMove(Ctxt: TRestServerUriContext): boolean;
    procedure ClientClosed(Sender: TObject);
    procedure ServerDisconnected(Sender: TObject);
    procedure BeforeUpgrade(Sender: TRestClientUri);
    procedure AfterUpgrade(Sender: TRestClientUri);
    procedure CleanUp; override;
    function NewClient(const port: RawUtf8): TRestHttpClientWebsockets;
    procedure WebsocketsLowLevel(protocol: TWebSocketProtocol;
      opcode: TWebSocketFrameOpCode; const name: RawUtf8);
    procedure TestRest(Rest: TRest);
    procedure TestCallback(Rest: TRest; TryReconnect: boolean);
    procedure SoaCallbackViaWebsockets(Ajax, Relay: boolean);
    /// idle REST client, failed upgrades, retained callbacks and shutdown
    procedure DoWebSocketsReconnect(Sender: TObject);
  public
    property HttpServer: TRestHttpServer
      read fHttpServer;
  published
    /// low-level test of our 'synopsejson' and 'synopsebinary' protocols
    procedure WebsocketsProtocols;
    /// launch the WebSockets-ready HTTP server
    procedure RunHttpServer;
    /// test the callback mechanism via interface-based services on server side
    procedure SoaCallbackOnServerSide;
    /// test callbacks via interface-based services over JSON WebSockets
    procedure SoaCallbackViaJsonWebsockets;
    /// test callbacks via interface-based services over binary WebSockets
    procedure SoaCallbackViaBinaryWebsockets;
    /// initialize SynProtoRelay tunnelling
    procedure RelayStart;
    /// test SynProtoRelay tunnelling over JSON WebSockets
    procedure RelaySoaCallbackViaJsonWebsockets;
    /// verify ability to reconect from Private Relay to Public Relay
    procedure RelayConnectionRecreate;
    /// test SynProtoRelay tunnelling over binary WebSockets
    procedure RelaySoaCallbackViaBinaryWebsockets;
    /// finalize SynProtoRelay tunnelling
    procedure RelayShutdown;
    /// test Master/Slave replication using TRecordVersion field over WebSockets
    procedure _TRecordVersion;
  end;


implementation

uses
  test.orm.sqlite3;

type
  TBidirCallbackInterfacedObject = class(TInterfacedObject, IBidirCallback)
  protected
    fValue: Integer;
  public
    function Value: Integer;
    procedure AsyncEvent(a: integer);
  end;

  TBidirCallback = class(TInterfacedCallback, IBidirCallback)
  protected
    fValue: Integer;
  public
    function Value: Integer;
    procedure AsyncEvent(a: integer);
  end;


{ TBidirServer }

function TBidirServer.TestRest(a, b: integer; out c: RawUtf8): variant;
begin
  c := Int32ToUtf8(a + b);
  result := _ObjFast(['a', a, 'b', b, 'c', c]);
end;

function TBidirServer.TestRestCustom(a: integer): TServiceCustomAnswer;
begin
  result.Header := BINARY_CONTENT_TYPE_HEADER;
  result.Content := Int32ToUtf8(a) + #0#1;
  result.Status := HTTP_SUCCESS;
end;

function TBidirServer.TestRestStatus(a: integer): TServiceCustomStatus;
begin
  result := a;
end;

function TBidirServer.TestCallback(d: Integer;
  const callback: IBidirCallback): boolean;
begin
  fCallback := callback;
  InterlockedIncrement(fRegistered);
  result := d <> 0;
end;

procedure TBidirServer.CallbackReleased(const callback: IInvokable;
  const interfaceName: RawUtf8);
begin
  if pointer(fCallback) = pointer(callback) then
  begin
    fCallback := nil;
    InterlockedIncrement(fReleased);
  end;
end;

procedure TBidirServer.LaunchAsyncCallback(a: integer);
begin
  if Assigned(fCallback) then
    fCallback.AsyncEvent(a);
end;

function TBidirServer.LaunchSynchCallback: integer;
begin
  if Assigned(fCallback) then
    result := fCallback.Value
  else
    result := 0;
end;

procedure TBidirServer.RemoveCallback;
begin
  fCallback := nil;
end;


{ TBidirCallbackInterfacedObject }

procedure TBidirCallbackInterfacedObject.AsyncEvent(a: integer);
begin
  inc(fValue, a);
end;

function TBidirCallbackInterfacedObject.Value: integer;
begin
  result := fValue;
end;


{ TBidirCallback }

procedure TBidirCallback.AsyncEvent(a: integer);
begin
  inc(fValue, a);
end;

function TBidirCallback.Value: integer;
begin
  result := fValue;
end;


{ TTestBidirectionalRemoteConnection }

const
  WEBSOCKETS_KEY = 'key';

procedure TTestBidirectionalRemoteConnection.WebsocketsProtocols;
var
  Settings: TWebSocketProcessSettings;
begin
  // start slow background tests first
  Run(DoWebSocketsReconnect, self, 'WebSocketsReconnect', true, false);
  // validate our low-level WS protocols
  Settings.SetDefaults;
  WebsocketsLowLevel(
    TWebSocketProtocolJson.Create(''), focText, '');
  WebsocketsLowLevel(
    TWebSocketProtocolBinary.Create('', false, '', @Settings, []),
    focBinary, '');
  WebsocketsLowLevel(
    TWebSocketProtocolBinary.Create('', false, 'pass', @Settings, []),
    focBinary, ' encrypted');
  WebsocketsLowLevel(
    TWebSocketProtocolBinary.Create('', false, '', @Settings, [pboSynLzCompress]),
    focBinary, ' compressed');
  WebsocketsLowLevel(
    TWebSocketProtocolBinary.Create('', false, 'pass', @Settings, [pboSynLzCompress]),
      focBinary, ' encrypted compressed');
end;


type // to access protected low-level frame methods
  TWebSocketProtocolRestHook = class(TWebSocketProtocolRest);

procedure TTestBidirectionalRemoteConnection.WebsocketsLowLevel(
  protocol: TWebSocketProtocol; opcode: TWebSocketFrameOpCode;
  const name: RawUtf8);

  procedure TestOne(const content, contentType: RawByteString);
  var
    C1, C2: THttpServerRequest;
    P2: TWebSocketProtocol;
    frame: TWebSocketFrame;
    head: RawUtf8;
    noAnswer1, noAnswer2: boolean;
    i: integer;
  begin
    C1 := THttpServerRequest.Create(nil, 0, nil, 0, [], nil);
    C2 := THttpServerRequest.Create(nil, 0, nil, 0, [], nil);
    P2 := protocol.Clone('');
    try
      for i := 1 to 100 do
      begin
        C1.PrepareDirect('url', 'POST', 'headers', content, contentType, '');
        noAnswer1 := opcode = focBinary;
        noAnswer2 := not noAnswer1;
        TWebSocketProtocolRestHook(protocol).InputToFrame(C1, noAnswer1, frame, head);
        check(frame.opcode = opcode);
        TWebSocketProtocolRestHook(P2).FrameToInput(frame, noAnswer2, C2);
        check(noAnswer1 = noAnswer2);
        check(C2.URL = 'url');
        check(C2.Method = 'POST');
        check(IsPost(C2.Method));
        check(C2.InHeaders = 'headers');
        check(C2.InContentType = contentType);
        check(C2.InContent = content);
        C1.OutContent := content;
        C1.OutContentType := contentType;
        C1.OutCustomHeaders := 'outheaders';
        frame.opcode := focContinuation;
        head := 'answer';
        UniqueRawUtf8(head);
        TWebSocketProtocolRestHook(protocol).OutputToFrame(C1, 200, head, frame);
        check(frame.opcode = opcode);
        check(TWebSocketProtocolRestHook(P2).FrameToOutput(frame, C2) = 200);
        check(C2.OutContent = content);
        check(C2.OutContentType = contentType);
        check(C2.OutCustomHeaders = 'outheaders');
      end;
    finally
      P2.Free;
      C2.Free;
      C1.Free;
    end;
  end;

var
  timer: TPrecisionTimer;
begin
  timer.Start;
  try
    TestOne('content', TEXT_CONTENT_TYPE);
    TestOne('{"content":1234}', JSON_CONTENT_TYPE);
    TestOne('"content"', JSON_CONTENT_TYPE);
    TestOne('["json",2]', JSON_CONTENT_TYPE);
    TestOne('binary'#0'data', BINARY_CONTENT_TYPE);
    // NotifyTestSpeed('%%', [protocol.Name, name], 100 * 5, 0, @timer);
  finally
    protocol.Free;
  end;
end;

procedure TTestBidirectionalRemoteConnection.RunHttpServer;
var
  port: integer;
begin
  WebSocketLog := TSynLog; // for very detailed log
  TInterfaceFactory.RegisterInterfaces([
    TypeInfo(IBidirService), TypeInfo(IBidirCallback)]);
  // sicClientDriven services expect authentication for sessions
  fServer := TRestServerFullMemory.CreateWithOwnModel([], {withauth=}true);
  fServer.Server.CreateMissingTables;
  fBidirServer := TBidirServer.Create;
  check(fServer.ServiceDefine(fBidirServer, [IBidirService]) <> nil);
  fHttpServer := TRestHttpServer.Create(
    HTTP_DEFAULTPORT, [], '+', WEBSOCKETS_DEFAULT_MODE);
  check(fHttpServer.AddServer(fServer));
  fHttpServer.WebSocketsEnable(fServer, WEBSOCKETS_KEY, true)^.SetFullLog;
  //(fHttpServer.HttpServer as TWebSocketServer).HeartbeatDelay := 5000;
  port := Utf8ToInteger(HTTP_DEFAULTPORT);
  fPublicRelayClientsPort := ToUtf8(port + 1);
  fPublicRelayPort := ToUtf8(port + 2);
end;

procedure TTestBidirectionalRemoteConnection.TestRest(Rest: TRest);
var
  I: IBidirService;
  a, b: integer;
  c: RawUtf8;
  v: variant;
  res: TServiceCustomAnswer;
begin
  {$ifdef HASGENERICS}
  if CheckFailed(Rest.Services.Resolve<IBidirService>(I)) then
  {$else}
  Rest.Services.Resolve(IBidirService, I);
  if CheckFailed(Assigned(I), 'Rest IBidirService') then
  {$endif HASGENERICS}
    exit;
  for a := -10 to 10 do
    for b := -10 to 10 do
    begin
      v := I.TestRest(a, b, c);
      CheckEqual(GetInteger(pointer(c)), a + b, 'TestRest');
      if CheckFailed(DocVariantType.IsOfType(v)) then
        continue;
      check(v.a = a);
      check(v.b = b);
      check(v.c = c);
    end;
  for a := -10 to 10 do
  begin
    res := I.TestRestCustom(a);
    check(res.Status = HTTP_SUCCESS, 'TestRestCustom');
    check(GetInteger(pointer(res.Content)) = a);
    check(res.Content[Length(res.Content)] = #1);
  end;
  for a := 0 to 10 do
  begin
    b := a * 35 + 200;
    check(b >= 200, '>= http range');
    check(b <= 599, '<= http range');
    CheckEqual(I.TestRestStatus(b), b, 'TestRestStatus');
  end;
end;

procedure TTestBidirectionalRemoteConnection.TestCallback(
  Rest: TRest; TryReconnect: boolean);
var
  I: IBidirService;
  d: integer;
  subscribed: IBidirCallback;
  resp: RawUtf8;
  client: TRestHttpClientWebsockets;
  previous, untilms: Int64;
  count, expected: integer;

  procedure WaitUntilNotified(value: integer = 6);
  var
    timeout: cardinal;
  begin
    timeout := GetTickSec + 5; // never wait forever
    while (subscribed.value <> value) and
          (GetTickSec < timeout) do
      sleep(1);
    CheckEqual(subscribed.value, value, 'timeout');
  end;

begin
  {$ifdef HASGENERICS}
  if CheckFailed(Rest.Services.Resolve<IBidirService>(I)) then
  {$else}
  Rest.Services.Resolve(IBidirService, I);
  if CheckFailed(Assigned(I), 'Callback IBidirService') then
  {$endif HASGENERICS}
    exit;
  subscribed := TBidirCallbackInterfacedObject.Create;
  for d := -5 to 6 do
  begin
    check(I.TestCallback(d, subscribed) = (d <> 0));
    I.LaunchAsyncCallback(d);
  end;
  WaitUntilNotified;
  check(fBidirServer.LaunchSynchCallback = 6);
  Rest.Services.CallBackUnRegister(subscribed); // manual callback release notify
  subscribed := TBidirCallback.Create(Rest, IBidirCallback); // auto notification
  for d := -5 to 6 do
  begin
    check(I.TestCallback(d, subscribed) = (d <> 0));
    I.LaunchAsyncCallback(d);
  end;
  WaitUntilNotified;
  subscribed := TBidirCallback.Create(Rest, IBidirCallback);
  expected := 0;
  for d := -5 to 6 do
  begin
    check(I.TestCallback(d, subscribed) = (d <> 0));
    if TryReconnect and
       (d and 3 = 0) then
      if fPublicRelay <> nil then
        CheckEqual(TRestClientUri(Rest).CallBackGet('timestamp', [], resp), 200)
      else
      begin
        // Do not drop notifications still queued on the old connection.
        WaitUntilNotified(expected);
        client := Rest as TRestHttpClientWebsockets;
        previous := client.WebSockets.WebSockets.ConnectionID;
        count := client.UpgradeCount;
        client.WebSockets.Close; // drop the TCP socket without a close frame
        untilms := GetTickCount64 + 3000;
        while client.WebSocketsConnected and
              (GetTickCount64 < untilms) do
          SleepHiRes(1);
        Check(not client.WebSocketsConnected);
        CheckEqual(client.UpgradeCount, count);
        CheckEqual(client.CallBackGet('timestamp', [], resp), HTTP_SUCCESS);
        CheckEqual(client.UpgradeCount, count + 1);
        Check(client.WebSockets.WebSockets.ConnectionID <> previous);
        if not (hsrSecured in client.WebSockets.WebSockets.Protocol.ConnectionFlags) then
        begin
          // Plain synopsejson has no secure session continuity.
          CheckEqual(client.RestoredCallbacks, -1);
          Check(I.TestCallback(d, subscribed) = (d <> 0));
        end;
        CheckEqual(fBidirServer.LaunchSynchCallback, expected);
      end;
    inc(expected, d);
    I.LaunchAsyncCallback(d);
    I.RemoveCallback;
  end;
  WaitUntilNotified;
  check(fBidirServer.LaunchSynchCallback = 0);
end; // here TBidirCallback.Free will notify Rest.Services.CallBackUnRegister()

procedure TTestBidirectionalRemoteConnection.SoaCallbackOnServerSide;
begin
  TestRest(fServer);
  TestCallback(fServer, {tryreconnect=}false);
  TestRest(fServer);
end;

function TTestBidirectionalRemoteConnection.NewClient(
  const port: RawUtf8): TRestHttpClientWebsockets;
begin
  result := TRestHttpClientWebsockets.Create(
    '127.0.0.1', port, TOrmModel.Create(fServer.Model));
  result.Model.Owner := result;
  result.Settings.SetFullLog.ClientAutoReconnect := false; // on demand
end;

procedure TTestBidirectionalRemoteConnection.SoaCallbackViaWebsockets(
  Ajax, Relay: boolean);

  procedure ServiceDefine(c: TRestHttpClientWebsockets; const msg: string);
  begin
    check(c.SetUser('User', 'synopse'), 'setuser' + msg);
    check(c.ServiceDefine(IBidirService, sicShared) <> nil, 'IBidirService' + msg);
  end;

var
  c1, c2: TRestHttpClientWebsockets;
  port: RawUtf8;
  stats: RawUtf8;
begin
  if Relay then
    port := fPublicRelayClientsPort
  else
    port := HTTP_DEFAULTPORT;
  c1 := NewClient(port);
  try
    // check plain HTTP REST calls
    check(c1.ServerTimestampSynchronize, 'ServerTimestampSynchronize');
    ServiceDefine(c1, '1');
    TestRest(c1);
    // check WebSockets communication
    CheckEqual(c1.WebSocketsUpgrade(WEBSOCKETS_KEY, Ajax, [pboSynLzCompress]), '',
      'WebSocketsUpgrade1');
    TestCallback(c1, {tryreconnect=}false);
    c2 := NewClient(port);
    try
      CheckEqual(c2.WebSocketsUpgrade(WEBSOCKETS_KEY, Ajax, [pboSynLzCompress]), '',
        'WebSocketsUpgrade2');
      ServiceDefine(c2, '2');
      TestCallback(c2, {tryreconnect=}true);
      if Relay then // try TPublicRelay.GetStats
      begin
        stats := OpenHttpGet('127.0.0.1', fPublicRelayPort, '/stats', '');
        check(PosEx('"version"', stats) > 0, 'stats');
      end;
      TestRest(c1);
      TestRest(c2);
    finally
      c2.Free;
    end;
  finally
    c1.Free;
  end;
end;

procedure TTestBidirectionalRemoteConnection.SoaCallbackViaJsonWebsockets;
begin
  SoaCallbackViaWebsockets({ajax=}true, {relay=}false);
end;

procedure TTestBidirectionalRemoteConnection.SoaCallbackViaBinaryWebsockets;
begin
  SoaCallbackViaWebsockets({ajax=}false, {relay=}false);
end;

procedure TTestBidirectionalRemoteConnection.ClientClosed(Sender: TObject);
begin
  InterlockedIncrement(fClosed);
end;

procedure TTestBidirectionalRemoteConnection.ServerDisconnected(Sender: TObject);
begin
  InterlockedIncrement(fDisconnected);
end;

procedure TTestBidirectionalRemoteConnection.BeforeUpgrade(Sender: TRestClientUri);
var
  attempt: integer;
begin
  // Reject two upgrades, reconnect, then lose the first reply to the next move.
  attempt := InterlockedIncrement(fAttempts);
  if attempt = 5 then
    fCut := TRestHttpClientWebsockets(Sender).WebSockets;
  case attempt of
    1, 4..6:
      TRestHttpClientWebsockets(Sender).WebSocketsUrl := '';
  else
    TRestHttpClientWebsockets(Sender).WebSocketsUrl := 'offline';
  end;
end;

function TTestBidirectionalRemoteConnection.BeforeMove(
  Ctxt: TRestServerUriContext): boolean;
begin
  result := true;
  if PosEx('_replaceconn_', Ctxt.Call^.Url) = 0 then
    exit;
  fFrom := GetInt64(pointer(Ctxt.Call^.InBody));
  if InterlockedIncrement(fMoves) = 1 then
  begin
    Ctxt.Error('retry later', HTTP_UNAVAILABLE);
    result := false;
  end;
end;

procedure TTestBidirectionalRemoteConnection.AfterMove(Ctxt: TRestServerUriContext);
begin
  if (fMoves = 3) and
     (PosEx('_replaceconn_', Ctxt.Call^.Url) <> 0) then
  begin
    // The server has moved the callback, but its reply is lost.
    fMoved := Utf8ToInteger(JsonDecode(Ctxt.Call^.OutBody, 'n'));
    fCut.Close; // after dispatch, before sending the response
  end;
end;

procedure TTestBidirectionalRemoteConnection.AfterUpgrade(Sender: TRestClientUri);
begin
  fRestored := TRestHttpClientWebsockets(Sender).RestoredCallbacks;
  InterlockedIncrement(fUpgraded);
end;

procedure TTestBidirectionalRemoteConnection.DoIdle(
  Sender: TSynBackgroundThreadAbstract; ElapsedMS: integer);
begin
  // just to run the requests of this client in its background thread
end;

procedure TTestBidirectionalRemoteConnection.OtherUpgrade(
  Sender: TRestClientUri);
begin
  TRestHttpClientWebsockets(Sender).OnWebSocketsUpgrade := nil; // only once
  // two other threads need this connection just before its upgrade
  fOther[0] := TLoggedWorkThread.Create(TSynLog, 'other socket', Sender,
    OtherSocket, {suspended=}false, {ManualWaitForAndFree=}true);
  fOther[1] := TLoggedWorkThread.Create(TSynLog, 'other request', Sender,
    OtherRequest, {suspended=}false, {ManualWaitForAndFree=}true);
  Check(fOtherDone.WaitFor(1000), 'local registration/release during upgrade');
  Check(not fOtherDone.WaitFor(50), 'upgrade still pending');
end;

procedure TTestBidirectionalRemoteConnection.OtherSocket(Sender: TObject);
var
  client: TRestHttpClientWebsockets absolute Sender;
  factory: TServiceFactory;
  method: PInterfaceMethod;
  callback: IBidirCallback;
  n, generation, g, n2: integer;
  id1, id2: TRestClientCallbackID;
  session: cardinal;
  released: boolean;
begin
  // register and remove two local IDs without waiting for the pending upgrade
  factory := client.Services.Info(TypeInfo(IBidirService));
  method := factory.InterfaceFactory.FindMethod('TestCallback');
  if client.FakeCallbackRegister(factory, method^,
      method^.Args[method^.ArgsInLast], nil) <> 0 then
    exit;
  n := client.FakeCallbacks.RegistrationSnapshot(session, generation);
  callback := TBidirCallbackInterfacedObject.Create;
  id1 := client.FakeCallbackRegister(factory, method^,
    method^.Args[method^.ArgsInLast], pointer(callback));
  id2 := client.FakeCallbackRegister(factory, method^,
    method^.Args[method^.ArgsInLast], pointer(callback));
  n2 := client.FakeCallbacks.RegistrationSnapshot(session, g);
  released := client.FakeCallbacks.UnRegister(pointer(callback));
  if (id1 > 0) and
     (id2 > id1) and
     (n2 = n + 2) and
     (g = generation) and
     released and
     (client.FakeCallbacks.RegistrationSnapshot(session, g) = n) and
     (g = generation) then
    fOtherDone.SetEvent;
  if client.IsOpen then
    fOtherState := client.WebSockets.WebSockets.State;
  fOtherDone.SetEvent;
end;

procedure TTestBidirectionalRemoteConnection.OtherRequest(Sender: TObject);
var
  resp: RawUtf8;
begin
  fOtherStatus := TRestHttpClientWebsockets(Sender).CallBackGet(
    'timestamp', [], resp);
end;

function TTestBidirectionalRemoteConnection.OtherBeforeCall(
  Sender: TRestClientUri; var Call: TRestUriParams): boolean;
begin
  result := true;
  if PosEx('_callback_', Call.Url) <> 0 then
  begin
    // check the lock on the OnIdle worker without risking a regression deadlock
    result := Sender.FakeCallbacks.Safe.TryLock;
    if result then
    begin
      Sender.FakeCallbacks.Safe.UnLock;
      InterlockedIncrement(fUnregisterUnlocked);
    end;
  end
  else
    fOtherCount := TRestHttpClientWebsockets(Sender).UpgradeCount;
end;

function TTestBidirectionalRemoteConnection.CloseBeforeRestore(
  Sender: TRestClientUri; var Call: TRestUriParams): boolean;
begin
  result := PosEx('_replaceconn_', Call.Url) = 0;
  if not result then
  begin
    with TRestHttpClientWebsockets(Sender) do
      KeepAliveMS := KeepAliveMS; // lose the socket before sending the move
    Call.OutStatus := HTTP_CLIENTERROR;
  end;
end;

type
  TRestServerForReconnect = class(TRestServerFullMemory);

procedure TTestBidirectionalRemoteConnection.DoWebSocketsReconnect(Sender: TObject);

  procedure Run(mode: TRestHttpServerUse; const port: RawUtf8; proactive: boolean);
  var
    server: TRestServerFullMemory;
    http: TRestHttpServer;
    service: TBidirServer;
    client: TRestHttpClientWebsockets;
    intf: IBidirService;
    cb: IBidirCallback;
    frame: TWebSocketFrame;
    previous, untilms: Int64;
    resp: RawUtf8;

    procedure CheckOtherSession;
    var
      other: TRestHttpClientWebsockets;
      body: RawUtf8;
    begin
      // The same user logged in twice, with two independent sessions.
      other := TRestHttpClientWebsockets.Create('127.0.0.1', port,
        TOrmModel.Create(server.Model));
      try
        other.Model.Owner := other;
        CheckEqual(other.WebSocketsUpgrade(WEBSOCKETS_KEY), '');
        Check(other.SetUser('User', 'synopse'));
        Check(other.SessionID <> client.SessionID);
        CheckEqual(other.CallBack(mPOST, 'CacheFlush/_replaceconn_',
          Int64ToUtf8(previous), body), HTTP_SUCCESS);
        CheckEqual(Utf8ToInteger(JsonDecode(body, 'n'), -1), 0);
      finally
        other.Free;
      end;
    end;

    procedure CheckOtherThreads;
    var
      i: PtrInt;
    begin
      fOtherState := wpsCreate;
      fOtherCount := 0;
      fOtherStatus := 0;
      fOtherDone := TSynEvent.Create;
      try
        client.OnIdle := DoIdle;
        client.OnBeforeCall := OtherBeforeCall;
        client.OnWebSocketsUpgrade := OtherUpgrade;
        client.KeepAliveMS := client.KeepAliveMS; // close this connection
        Check(client.IsOpen);
      finally
        for i := 0 to high(fOther) do
          if fOther[i] <> nil then
          begin
            fOther[i].WaitFor;
            FreeAndNil(fOther[i]);
          end;
        FreeAndNil(fOtherDone);
      end;
      Check(fOtherState = wpsRun, 'other socket');
      CheckEqual(fOtherStatus, HTTP_SUCCESS, 'other request status');
      CheckEqual(fOtherCount, 3, 'other request');
      CheckEqual(client.UpgradeCount, 3, 'upgraded once');
      CheckEqual(fRestored, 1, 'nested request');
      CheckEqual(service.LaunchSynchCallback, 944);
    end;

  begin
    fClosed := 0;
    fDisconnected := 0;
    fAttempts := 0;
    fUpgraded := 0;
    fMoves := 0;
    fMoved := 0;
    fFrom := 0;
    fCut := nil;
    fRestored := -1;
    server := TRestServerForReconnect.CreateWithOwnModel([], true);
    try
      server.Server.CreateMissingTables;
      if proactive then
      begin
        server.OnBeforeUri := BeforeMove;
        server.OnAfterUri := AfterMove;
      end;
      service := TBidirServer.Create;
      Check(server.ServiceDefine(service, [IBidirService]) <> nil);
      http := TRestHttpServer.Create('127.0.0.1:' + port, [], '127.0.0.1', mode);
      try
        Check(http.AddServer(server));
        with http.WebSocketsEnable(server, WEBSOCKETS_KEY, true)^ do
        begin
          LoopDelay := 10;
          OnClientDisconnected := ServerDisconnected;
        end;
        client := TRestHttpClientWebsockets.Create('127.0.0.1', port,
          TOrmModel.Create(server.Model));
        try
          client.Model.Owner := client;
          if proactive then
            client.OnWebSocketsUpgrade := BeforeUpgrade;
          client.OnWebSocketsUpgraded := AfterUpgrade;
          client.OnWebSocketsClosed := ClientClosed;
          Check(client.Settings^.ClientAutoReconnect);
          Check(client.Settings^.ClientRestoreCallbacks);
          if proactive then
            client.Settings^.ClientAutoUpgrade := false
          else
            client.Settings^.ClientAutoReconnect := false;
          client.Settings^.LoopDelay := 10;
          CheckEqual(client.WebSocketsUpgrade(WEBSOCKETS_KEY), '');
          CheckEqual(fRestored, 0);
          Check(client.SetUser('User', 'synopse'));
          Check(client.ServiceDefine(IBidirService, sicShared) <> nil);
          client.Services.Resolve(IBidirService, intf);
          cb := TBidirCallbackInterfacedObject.Create;
          cb.AsyncEvent(944);
          Check(intf.TestCallback(1, cb));
          CheckEqual(service.LaunchSynchCallback, 944);
          previous := client.WebSockets.WebSockets.ConnectionID;
          client.WebSockets.Close;
          untilms := GetTickCount64 + 5000;
          if not proactive then
          begin
            while ((fClosed = 0) or
                   (fDisconnected = 0)) and
                  (GetTickCount64 < untilms) do
              SleepHiRes(1);
            CheckEqual(fDisconnected, 1);
            CheckEqual(service.fReleased, 0, 'temporary disconnect');
            CheckOtherSession;
            CheckEqual(client.UpgradeCount, 1);
            CheckEqual(client.CallBackGet('timestamp', [], resp), HTTP_SUCCESS);
          end;
          while ((client.UpgradeCount < 2) or
                 (fDisconnected = 0)) and
                (GetTickCount64 < untilms) do
            SleepHiRes(1); // no application request in the proactive case
          if proactive then
          begin
            CheckEqual(fAttempts, 4);
            CheckEqual(fDisconnected, 1);
            CheckEqual(fMoves, 2, 'retry on the same socket');
          end;
          CheckEqual(fClosed, 1);
          CheckEqual(service.fReleased, 0, 'subscription preserved');
          CheckEqual(fUpgraded, 2);
          CheckEqual(client.UpgradeCount, 2);
          CheckEqual(fRestored, 1, 'visible during OnWebSocketsUpgraded');
          if CheckFailed(client.WebSocketsConnected) then
            exit;
          Check(client.WebSockets.WebSockets.ConnectionID <> previous);
          CheckEqual(service.LaunchSynchCallback, 944);
          if not proactive then
          begin
            CheckOtherThreads;
            // a connection lost while restoring callbacks is a failed upgrade
            client.OnBeforeCall := CloseBeforeRestore;
            try
              client.KeepAliveMS := client.KeepAliveMS;
              try
                client.IsOpen;
                Check(false, 'lost during callback restoration');
              except
                on E: ERestHttpClient do
                  CheckUtf8(PosEx('WebSocket closed during callback restoration',
                    StringToUtf8(E.Message)) <> 0, StringToUtf8(E.Message));
              end;
            finally
              client.OnBeforeCall := nil;
            end;
            Check(not client.WebSocketsConnected);
            // a refused upgrade should not leave a plain HTTP connection
            client.WebSocketsUrl := 'offline';
            client.KeepAliveMS := client.KeepAliveMS; // close this connection
            CheckEqual(client.CallBackGet('timestamp', [], resp),
              HTTP_CLIENTERROR);
            client.WebSocketsUrl := '';
            CheckEqual(client.CallBackGet('timestamp', [], resp), HTTP_SUCCESS);
            Check(client.WebSocketsConnected, 'upgraded again');
            CheckEqual(service.LaunchSynchCallback, 944);
            fUnregisterUnlocked := 0;
            client.OnBeforeCall := OtherBeforeCall;
            Check(client.Services.CallBackUnRegister(cb));
            CheckEqual(fUnregisterUnlocked, 1, 'registry unlocked on worker');
            client.OnBeforeCall := nil;
            client.SessionClose;
            CheckEqual(service.fReleased, 1, 'session closed');
            exit;
          end;
          previous := client.WebSockets.WebSockets.ConnectionID;
          client.WebSockets.Close;
          untilms := GetTickCount64 + 5000;
          while (client.UpgradeCount < 3) and
                (GetTickCount64 < untilms) do
            SleepHiRes(1);
          CheckEqual(client.UpgradeCount, 3);
          CheckEqual(fMoved, 1, 'server applied the interrupted move');
          CheckEqual(fMoves, 4, 'retry interrupted move');
          CheckEqual(fFrom, previous, 'retry from last confirmed connection');
          CheckEqual(fRestored, 1);
          CheckEqual(service.fReleased, 0);
          CheckEqual(service.fRegistered, 1, 'original subscription');
          CheckEqual(service.LaunchSynchCallback, 944);
          // Graceful close, followed by permanent upgrade failure.
          frame.opcode := focConnectionClose;
          frame.content := [];
          frame.tix := 0;
          Check(client.WebSockets.WebSockets.SendFrame(frame));
          untilms := GetTickCount64 + 5000;
          while (fAttempts < 8) and
                (GetTickCount64 < untilms) do
            SleepHiRes(1);
          Check(fAttempts >= 8);
          CheckEqual(fClosed, 4);
          CheckEqual(fDisconnected, 4);
          CheckEqual(fUpgraded, 3);
          CheckEqual(service.fReleased, 0);
          CheckEqual(TRestServerForReconnect(server).SessionDeleteAll, 1);
          CheckEqual(service.fReleased, 1, 'expired while disconnected');
          untilms := GetTickCount64 + 2000;
        finally
          intf := nil;
          cb := nil;
          client.Free;
        end;
        Check(GetTickCount64 < untilms, 'shutdown during retry');
      finally
        http.Free;
      end;
    finally
      server.Free;
    end;
  end;

var
  port: integer;
begin
  TInterfaceFactory.RegisterInterfaces([
    TypeInfo(IBidirService), TypeInfo(IBidirCallback)]);
  port := Utf8ToInteger(HTTP_DEFAULTPORT);
  Check(port <> 0);
  TSynLog.Family.ExceptionIgnore.Add(ERestHttpClient);
  try
    Run(useBidirSocket, ToUtf8(port + 3), false);
    Run(useBidirAsync,  ToUtf8(port + 4), false);
    Run(useBidirSocket, ToUtf8(port + 5), true);
    Run(useBidirAsync,  ToUtf8(port + 6), true);
  finally
    TSynLog.Family.ExceptionIgnore.Remove(ERestHttpClient);
  end;
end;

procedure TTestBidirectionalRemoteConnection.RelayStart;
const
  RELAYKEY = 'aes256secret';
var
  stats: RawUtf8;
begin
  fPublicRelay := TPublicRelay.Create(nil, fPublicRelayClientsPort,
    fPublicRelayPort, RELAYKEY, TJwtHS256.Create('jwtsecret', 100, [], []));
  fPrivateRelay := TPrivateRelay.Create(nil, '127.0.0.1', fPublicRelayPort,
    RELAYKEY, fPublicRelay.ServerJwt.Compute([]), '127.0.0.1', HTTP_DEFAULTPORT,
    'X-Real-IP');
  check(not fPrivateRelay.Connected);
  check(fPrivateRelay.TryConnect);
  checkEqual(OpenHttpGet(
    '127.0.0.1', fPublicRelayPort, '/invalid', ''), '', 'wrong URI');
  stats := OpenHttpGet('127.0.0.1', fPublicRelayPort, '/stats', '');
  check(PosEx('version', stats) > 0, 'stats'); // = TPublicRelay.GetStats
  Check(not (rsoPerConnectionNonce in fServer.Options), 'default check connection');
end;

procedure TTestBidirectionalRemoteConnection.RelaySoaCallbackViaJsonWebsockets;
begin
  SoaCallbackViaWebsockets({ajax=}true, {relay=}true);
  SleepHiRes(10);
end;

procedure TTestBidirectionalRemoteConnection.RelayConnectionRecreate;
begin
  check(fPrivateRelay.TryConnect);
end;

procedure TTestBidirectionalRemoteConnection.RelaySoaCallbackViaBinaryWebsockets;
begin
  SoaCallbackViaWebsockets({ajax=}false, {relay=}true);
end;

procedure TTestBidirectionalRemoteConnection.RelayShutdown;
var
  stats: RawUtf8;
begin
  stats := OpenHttpGet('127.0.0.1', fPublicRelayPort, '/stats', '');
  check(PosEx('"version"', stats) > 0, 'stats'); // = TPublicRelay.GetStats
  fPrivateRelay.Free;
  SleepHiRes(100);
  stats := OpenHttpGet('127.0.0.1', fPublicRelayPort, '/stats', '');
  check(PosEx('"version"', stats) > 0, 'stats');
  fPublicRelay.Free;
  SleepHiRes(10);
end;

procedure TTestBidirectionalRemoteConnection._TRecordVersion;
begin
  exclude(RestServerOptionsDefault, rsoNoTableURI); // requires remote ORM
  TestMasterSlaveRecordVersion(Self, 'ws.db3');
end;

procedure TTestBidirectionalRemoteConnection.CleanUp;
begin
  FreeAndNil(fHttpServer);
  FreeAndNil(fServer);
end;



end.

