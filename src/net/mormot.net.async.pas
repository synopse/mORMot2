/// Asynchronous Network Layer for Event-Driven Clients or Servers
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.net.async;

{
  *****************************************************************************

   Event-Driven Network Classes and Functions
   - Low-Level Non-blocking Connections
   - Client or Server Asynchronous Process
   - THttpAsyncServer Event-Driven HTTP Server

  *****************************************************************************

}

interface

{$I ..\mormot.defines.inc}

{$ifdef NO_ASYNC_WINIOCP}
  {$undef USE_WINIOCP}
{$endif NO_ASYNC_WINIOCP}
// you may define NO_ASYNC_WINIOCP conditional to force regular select() instead
// of TWinIocp - but the later seems faster and should scale much better

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.os.security,
  mormot.core.data,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.datetime,
  mormot.core.threads,
  mormot.core.search,
  mormot.core.log,
  mormot.core.rtti,
  mormot.core.json,
  mormot.core.zip,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.net.sock,
  mormot.net.http,
  mormot.net.client,
  mormot.net.server; // for multi-threaded process


{ ******************** Low-Level Non-blocking Connections }

type
  {$M+}
  TPollAsyncSockets = class;
  {$M-}

  /// define the TPollAsyncSockets.OnRead/AfterWrite method result
  // - soContinue should continue reading/writing content from/to the socket
  // - soDone should unsubscribe for the current read/write phase, but should
  // not shutdown the socket yet
  // - soWaitWrite (for AfterWrite) should wait a little then retry writing
  // - soClose would shutdown the socket
  TPollAsyncSocketOnReadWrite = (
    soContinue,
    soWaitWrite,
    soDone,
    soClose
  );

  /// low-level flags used by the state machine about one TPollAsyncConnection
  // - fWasActive is set by TryLock and consumed by IdleEverySecond to purge
  // unused rd/wr buffers without calling GetTickCount64 for every activity
  // - fClosed is set by OnClose virtual method
  // - fFirstRead is set once OnFirstRead is called, or after an outbound connect
  // - fSubRead/fSubWrite flags are set when Subscribe() has been called
  // - fRegistered indicates that the connection is owned by TAsyncConnections,
  // but does not indicate socket subscription or pending processing
  // - fReadPending states that there is a pending event for this connection
  // - fMemClean is set after TPollAsyncConnection.ReleaseMemoryOnIdle success
  // - fWriteWait is set before initiating an outbound non-blocking connect
  // - fFromGC identifies a recycled instance
  // - fInGC prevents duplicate insertion into the delayed GC queue
  // - fSeparateWLock enables independent receive/send locking (WebSockets)
  // - fProcessing owns one unit of the HTTP server's fCurrentProcess count
  // - fRelayUnlock route unlock through relay wake handling until recycle
  // - fRelayWriting marks that destination fWr holds this relay slot
  // - fRelayActive dispatches readiness to the attached paired-work owner
  // - fRelayDial identifies the outbound relay dial connection class
  // - fRelayAttached owns protocol output, independently of unlock bookkeeping
  // - fHttpExchange selects HTTP-aware paired work instead of raw TCP relay
  // - fHttpReadOnce preserves one-shot read interest after an HTTP exchange
  // - fHttpReadArmed owns one ordinary HTTP read notification after an exchange
  // - fHttpResumeRead records consumed readiness deferred by lock contention
  // - fHttpResumeOnUnlock and fHttpResumeQueued publish buffered input work
  // - fHttp10Port is set for TOnHttpAsyncSimpleRequest (ACME port 80) callbacks
  // - all flags share an aligned cardinal; keep the number of items <= 32
  TPollAsyncConnectionFlag = (
    fWasActive,
    fClosed,
    fFirstRead,
    {$ifdef USE_WINIOCP}
    fTlsWriteWait, // no I/O outstanding; accept owner checks writability
    {$else}
    fSubRead,
    fSubWrite,
    {$endif USE_WINIOCP}
    fRegistered,
    fReadPending,
    fMemClean,
    fWriteWait,
    fFromGC,
    fInGC,
    fSeparateWLock,
    fProcessing,
    fRelayUnlock,
    fRelayWriting,
    fRelayActive,
    fRelayDial,
    fRelayAttached,
    fHttpExchange,
    fHttpReadOnce,
    fHttpProbe,
    fHttpParsing,
    fHttpReadArmed,
    fHttpResumeRead,
    fHttpResumeOnUnlock,
    fHttpResumeQueued,
    fHttp10Port,
    fTlsPending); // initial TLS negotiation owns the reader readiness mask
  TPollAsyncConnectionFlags = set of TPollAsyncConnectionFlag;
  PPollAsyncConnectionFlags = ^TPollAsyncConnectionFlags;

  /// abstract parent to store information about one TPollAsyncSockets connection
  TPollAsyncConnection = class(TSynPersistent)
  protected
    /// the associated TCP connection
    // - equals nil after TPollAsyncSockets.Stop
    fSocket: TNetSocket;
    /// the associated 32-bit sequence number
    // - equals 0 after TPollAsyncSockets.Stop
    fHandle: TConnectionAsyncHandle;
    // all state flags as 32-bit CAS: never write directly except before publication
    fFlags: cardinal;
    /// the current (reusable) receiving data buffer of this connection
    fRd: TRawByteStringBuffer;
    /// the current (reusable) sending data buffer of this connection
    fWr: TRawByteStringBuffer;
    /// re-entrant TryLock/Unlock R/W thread acquisition
    // - by default, a single lock is used for all connection access, but
    // fSeparateWLock may be set to separate Recv() and Send()
    fRWSafe: array[0..1] of TMultiLightLock;
    /// low-level TLS context
    fSecure: INetTls;
    fTlsServerName: RawUtf8;
    fTlsHostIndex: integer;
    fTlsDeadline: Int64; // immutable from accept until recycle
    /// the thread currently set by ProcessRead - maybe nil e.g. on write
    fReadThread: TSynThread;
    // how many bytes have been transmitted via Send() and Recv() methods
    fBytesRecv, fBytesSend: Int64;
    {$ifdef USE_WINIOCP}
    // opaque Windows IOCP instances returned by TWinIocp.Subscribe()
    fIocpSub: PWinIocpSubscription; // from the main fIocpRecvSend IOCP queue
    function IocpPrepareNextWrite(queue: TWinIocp): boolean;
    {$endif USE_WINIOCP}
    /// read one flag from the atomic state word, using CAS when necessary
    function HasFlag(const aFlag: TPollAsyncConnectionFlag): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// check if any of the supplied flags is set in one state snapshot
    // - follows HasFlag() ordering for flags that need a CAS on ARM
    function HasAnyFlag(const aFlags: TPollAsyncConnectionFlags): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// fast read one flag from the atomic state word (optimistic no CAS on ARM)
    function HasFlagFast(const aFlag: TPollAsyncConnectionFlag): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// atomically set a flag, returning whether it was already set
    function SetFlag(aFlag: TPollAsyncConnectionFlag): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// atomically clear a flag, returning whether it was previously set
    function ClearFlag(aFlag: TPollAsyncConnectionFlag): boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// clear activity and memory-clean flags only if activity was set
    // - both returned booleans are from the same atomic snapshot
    function ConsumeActivity(out aMemClean: boolean): boolean;
    /// called when the instance is connected to a poll, after Create or Recycle
    // - i.e. at the end of TAsyncConnections.ConnectionNew(), when Handle is set
    // - overriding this method is cheaper than its plain Create constructor
    // - default implementation does nothing
    procedure AfterCreate; virtual;
    /// called when the instance is about to be deleted from a poll
    // - overriding this method is cheaper than the plain Destroy destructor
    // - default implementation does nothing
    procedure BeforeDestroy; virtual;
    /// called when fFirstRead flag is set, i.e. once just after connection
    // - should return true on success, or false to close the connection
    // - this default implementation will just call aOwner.fOnFirstRead()
    // and return false on any exception (typically a TLS error)
    function OnFirstRead(aOwner: TPollAsyncSockets): boolean; virtual;
    /// called just before ProcessRead/OnRead are done
    // - is overriden e.g. in THttpAsyncConnection to wait for background Write
    procedure BeforeProcessRead; virtual;
    /// this method is called when the some input data is pending on the socket
    // - should extract frames or requests from Connection.rd, and handle them
    // - this is where the input should be parsed and extracted according to
    // the implemented procotol; Connection.rd could be kept as temporary
    // buffer during the parsing, and rd.Reset called once processed
    // - Sender.Write() could be used for asynchronous answer sending
    // - Sender.LogVerbose() allows logging of escaped data
    // - could return sorClose to shutdown the socket, e.g. on parsing error
    function OnRead: TPollAsyncSocketOnReadWrite; virtual; abstract;
    /// called by TPollAsyncSockets.SubscribeConnection([pseWrite]
    // just after fWrite.Subscribe()
    procedure OnAfterWriteSubscribe; virtual;
    /// this method is called when some data has been written to the socket
    // - default implementation will do nothing - see e.g. TRtspConnection
    // - you may send data asynchronously using Connection.wr.Append()
    function AfterWrite: TPollAsyncSocketOnReadWrite; virtual;
    /// this method is called when the sockets is closing
    // - overriden e.g. by TWebSocketAsyncConnection to notify the closing
    procedure OnClose; virtual;
    /// called by ReleaseMemoryOnIdle within the read lock: clean fRd here
    function ReleaseReadMemoryOnIdle: PtrInt; virtual;
    function ReleaseWriteMemoryOnIdle: PtrInt; virtual;
  public
    /// inherited classes should never call it, but reintroduce their own Create
    // and override AfterCreate if needed
    constructor Create; override;
    /// finalize the instance
    destructor Destroy; override;
    /// quick check if this instance seems still active, i.e. its Handle <> 0
    function IsDangling: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// quick check if this instance is still open
    function IsClosed: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// acquire an exclusive R/W access to this connection
    // - returns true if connection has been acquired, setting the wasactive flag
    // - returns false if it is used by another thread
    function TryLock(writer: boolean): boolean;
    /// try to acquire an exclusive R/W access to this connection
    // - returns true if connection has been acquired
    // - returns false if it is used by another thread, after the timeoutMS period
    // - only with writer=true after a locked read + process, so unlikely to sleep
    function WaitLock(writer: boolean; timeoutMS: cardinal): boolean;
    /// release exclusive R/W access to this connection
    procedure UnLock(writer: boolean);
      {$ifdef HASINLINE} inline; {$endif}
    /// called after TAsyncConnections.LastOperationReleaseMemorySeconds
    function ReleaseMemoryOnIdle: PtrInt;
    /// send some buffer to the connection, using TLS if possible
    // - you should have acquired the instance lock via TryLock/WaitLock(true)
    function Send(buf: pointer; var len: integer): TNetResult;
    /// receive some buffer from the connection, using TLS if possible
    // - you should have acquired the instance lock via TryLock/WaitLock(false)
    function Recv(buf: pointer; var len: integer): TNetResult;
    /// read-only access to the socket number associated with this connection
    property Socket: TNetSocket
      read fSocket;
    /// selected virtual host group (0 for a non-virtual listener)
    property TlsHostIndex: integer
      read fTlsHostIndex;
    /// read-only access to the low-level TLS context
    property Secure: INetTls
      read fSecure;
  published
    /// read-only access to the handle number associated with this connection
    property Handle: TConnectionAsyncHandle
      read fHandle;
    /// how many incoming bytes are currently pending in this connection memory buffer
    property PendingRead: PtrInt
      read fRd.Len;
    /// how many outgoing bytes are currently pending in this connection memory buffer
    property PendingWrite: PtrInt
      read fWr.Len;
  end;

  /// thread-safe storage of several connections
  // - use e.g. by TPollAsyncSockets.ProcessWaitingWrite or to implement
  // generational garbage collector of TAsyncConnection instances
  TPollAsyncConnections = record
    Safe: TLightLock;
    Count: integer; // should be integer, not PtrInt
    Items: array of TPollAsyncConnection;
  end;
  PPollAsyncConnections = ^TPollAsyncConnections;

  /// possible options for low-level TPollAsyncSockets process
  // - as translated from homonymous high-level acoWritePollOnly/acoWriteNoLoop
  // TAsyncConnectionsOptions items
  // - paoWritePollOnly will delay TPollAsyncSockets.Write() sending to the
  // poll/epoll/iocp subscription pool
  // - paoWriteNoLoop will disable socket send() loop until short-write occurs
  // - paoRelayWork enables the wake channel needed by queued relay work
  // - paoWriteDirect will let TPollAsyncSockets.Write() continue to send what
  // AfterWrite() supplies as long as no read is pending, on poll/epoll
  TPollAsyncSocketsOptions = set of (
    paoWritePollOnly,
    paoWriteNoLoop,
    paoRelayWork,
    paoWriteDirect
  );

  /// callback prototype for TPollAsyncSockets.OnStart events
  // - should return true if Start() should not subscribe for this connection
  TOnPollAsyncFunc = function(Sender: TPollAsyncConnection): boolean of object;

  /// callback prototype for TPollAsyncSockets.OnStop events
  TOnPollAsyncProc = procedure(Sender: TPollAsyncConnection) of object;

  {$ifndef USE_WINIOCP}
  TPollReadSockets = class(TPollSockets)
  protected
    function EnsurePending(tag: TPollSocketTag): boolean; override;
    procedure SetPending(tag: TPollSocketTag); override;
    function UnsetPending(tag: TPollSocketTag): boolean; override;
  end;
  TPollWriteSockets = TPollSockets;
  {$endif USE_WINIOCP}

  {$M+}
  /// read/write buffer-oriented process of multiple non-blocking connections
  // - to be used e.g. for stream protocols (e.g. WebSockets or IoT communication)
  // - assigned sockets will be set in non-blocking mode, so that polling will
  // work as expected: you should then never use direclty the socket (e.g. via
  // blocking TCrtSocket), but rely on this class for asynchronous process:
  // TPollAsyncConnection.OnRead() overriden method will receive all incoming
  // data from input buffer, and Write() should be called to add send some data,
  // potentially asynchronous with an internal buffer
  // - ProcessRead/ProcessWrite methods are to be run for actual communication:
  // either you call those methods from multiple threads, or you run them in
  // loop from a single thread, then define a TSynThreadPool for running any
  // blocking process (e.g. computing requests answers) from OnRead callbacks
  TPollAsyncSockets = class
  protected
    {$ifdef USE_WINIOCP}
    fIocpRecvSend: TWinIocp; // process both wieRecv and wieSend notifications
    {$else}
    fRead: TPollReadSockets;
    fWrite: TPollWriteSockets; // separated fWrite
    {$endif USE_WINIOCP}
    fProcessingRead, fProcessingWrite: integer;
    fReadCount: Int64;
    fWriteCount: Int64;
    fReadBytes: Int64;
    fWriteBytes: Int64;
    fDebugLog: TSynLogClass;
    fOptions: TPollAsyncSocketsOptions;
    fTerminated: boolean;
    fSendBufferSize: integer; // retrieved at first connection Start()
    fReadWaitMs: integer;
    fReadMaxBytes: integer;
    fOnStart: TOnPollAsyncFunc;
    fOnFirstRead, fOnStop: TOnPollAsyncProc;
    fOnTlsAccepted: TOnPollAsyncProc;
    fTlsPendingCount: integer;
    {$ifdef USE_WINIOCP}
    fTlsWriteCount: integer;
    {$endif USE_WINIOCP}
    fWaitingWrite: TPollAsyncConnections; // to implement soWaitWrite
    function GetCount: integer;
    procedure DoLog(TextFmt: PUtf8Char; const TextArgs: array of const;
      Level: TSynLogLevel = sllTrace);
    // pseError: return false to close socket and connection
    function OnError(connection: TPollAsyncConnection;
      events: TPollSocketEvents): boolean; virtual; abstract;
    procedure OnClosed(connection: TPollAsyncConnection); virtual; abstract;
    procedure RegisterConnection(connection: TPollAsyncConnection); virtual; abstract;
    {$ifndef USE_WINIOCP}
    procedure ClosePendingRead;
    {$endif USE_WINIOCP}
    // change read interest without removing the connection or its socket
    // - relay callers serialize with Stop and consume any outstanding readiness
    // before changing mode; IOCP grants one zero-byte receive per post:
    // pausing means leaving the completed receive unposted
    function SetReadInterest(const caller: ShortString;
      connection: TPollAsyncConnection; mode: TPollSocketsSubscribeMode): boolean;
    function SubscribeConnection(const caller: ShortString;
      connection: TPollAsyncConnection; sub: TPollSocketEvent): boolean;
    // initial TLS owns the reader registration, even when waiting for a write
    function SetTlsInterest(connection: TPollAsyncConnection;
      events: TPollSocketEvents): boolean;
    // start a non-blocking connect on a new, registered and non-blocking socket
    // - initialize all protocol state before calling: AfterWrite may be called
    // as soon as the connection is published to the poller
    // - on failure, the caller should abort the connection
    function StartConnect(connection: TPollAsyncConnection;
      var addr: TNetAddr): TNetResult;
    // called once from AfterWrite after StartConnect signaled completion
    function FinishConnect(connection: TPollAsyncConnection): boolean;
    procedure CloseConnection(var connection: TPollAsyncConnection;
      const caller: ShortString); // set connection:=nil and close+GC
    function RawWrite(connection: TPollAsyncConnection;
      var data: PByte; var datalen: integer): boolean;
    function WriteCore(connection: TPollAsyncConnection;
      data: pointer; datalen: integer; timeout: integer;
      closeOnFailure: boolean): boolean;
    // refill fWr after a drained write, with the ordinary direct-write loop
    function WriteAfterDrain(connection: TPollAsyncConnection): TPollAsyncSocketOnReadWrite;
    // caller owns the connection lock; a pending socket write keeps ownership
    function ResumeWrite(connection: TPollAsyncConnection): boolean;
    function DoAfterWrite(const caller: ShortString;
      connection: TPollAsyncConnection): TPollAsyncSocketOnReadWrite;
    procedure ProcessWaitingWrite; // pending soWaitWrite
  public
    /// initialize the read/write sockets polling
    // - fRead and fWrite TPollSocketsBuffer instances will track pseRead or
    // pseWrite events, and maintain input and output data buffers
    constructor Create(aOptions: TPollAsyncSocketsOptions; aThreadCount: integer); virtual;
    /// finalize buffer-oriented sockets polling, and release all used memory
    destructor Destroy; override;
    /// assign a new connection to the internal reading poll
    // - the TSocket handle will be set in non-blocking mode from now on - it
    // is not recommended to access it directly any more, but use Write() and
    // handle OnRead() callback
    // - fRead will poll incoming packets, then call OnRead to handle them,
    // or Unsubscribe and delete the socket when pseClosed is notified
    // - fWrite will poll for outgoing packets as specified by Write(), then
    // send any pending data once the socket is ready
    // - any manual call of Start() should ensure the connection is non-blocking
    function Start(connection: TPollAsyncConnection): boolean; virtual;
    /// remove a connection from the internal poll, and shutdown its socket
    // - most of the time, the connection is released by OnClosed when the other
    // end shutdown the socket; but you can explicitly call this method when
    // the connection (and its socket) is to be shutdown
    // - this method won't call OnClosed, since it is initiated by the class
    function Stop(connection: TPollAsyncConnection;
      const caller: ShortString): boolean; virtual;
    /// add some data to the asynchronous output buffer of a given connection
    // - this method may block if the connection is currently writing from
    // another thread (which is not possible from TPollAsyncSockets.Write),
    // up to timeout milliseconds
    function Write(connection: TPollAsyncConnection;
      data: pointer; datalen: integer; timeout: integer = 5000): boolean; virtual;
    /// add some data to the asynchronous output buffer of a given connection
    function WriteString(connection: TPollAsyncConnection;
      const data: RawByteString; timeout: integer = 5000): boolean;
    /// one or several threads should execute this method
    // - thread-safe handle of any notified incoming packet
    // - return true if something has been read or closed, false to retry later
    function ProcessRead(Sender: TSynThread;
      const notif: TPollSocketResult
      {$ifdef USE_WINIOCP}; IocpSub: PWinIocpSubscription = nil{$endif}): boolean;
    /// one or several threads could execute this method with the pseWrite notif
    // - thread-safe handle of any outgoing packets using the writer lock
    // - sent  is the number of bytes already sent from connection.fWr buffer,
    // e.g. via TWinIocp.PrepareNext(wieSend)
    // - iocpwaitms is used on Windows when called from the worker pool
    procedure ProcessWrite(const notif: TPollSocketResult; sent: integer
      {$ifdef USE_WINIOCP} ; iocpwaitms: integer = 20 {$endif});
    /// notify internal socket polls to stop their polling loop ASAP
    procedure Terminate(waitforMS: integer);
    /// some processing options
    property Options: TPollAsyncSocketsOptions
      read fOptions write fOptions;
    /// event called on Start() method success
    // - warning: this callback should be very quick because it is blocking
    property OnStart: TOnPollAsyncFunc
      read fOnStart write fOnStart;
    /// event called on first ProcessRead() on a given connection
    // - is assigned e.g. to TAsyncServer.OnFirstReadDoTls to setup the TLS
    // in one sub-thread of the thread pool
    property OnFirstRead: TOnPollAsyncProc
      read fOnFirstRead write fOnFirstRead;
    /// event called on Stop() method success
    // - warning: this callback should be very quick because it is blocking
    property OnStop: TOnPollAsyncProc
      read fOnStop write fOnStop;
  published
    /// how many connections are currently managed by this instance
    property Count: integer
      read GetCount;
    /// how many times data has been received by this instance
    property ReadCount: Int64
      read fReadCount;
    /// how many times data has been sent by this instance
    property WriteCount: Int64
      read fWriteCount;
    /// how many data bytes have been received by this instance
    property ReadBytes: Int64
      read fReadBytes;
    /// how many data bytes have been sent by this instance
    property WriteBytes: Int64
      read fWriteBytes;
    // enable WaitFor() during recv() in ProcessRead
    // - may enhance responsiveness especially on HTTP/1.0 connections
    // - equals 0 ms by default, but could be tuned e.g. to 50 or 100 if needed
    // - use with care: performance degrades with highly concurrent HTTP/1.1
    property ReadWaitMs: integer
      read fReadWaitMs write fReadWaitMs;
    /// how many bytes ProcessRead() may receive before calling OnRead()
    // - i.e. the maximum fRd input buffered per connection between two OnRead()
    // calls, so that e.g. a big request body is streamed by blocks of this size
    // instead of being retrieved as a whole when the client sends faster than
    // the server reads it, e.g. on the loopback or a loaded server
    // - equals 1MB by default - but at least one recv() of up to 32KB is made
    property ReadMaxBytes: integer
      read fReadMaxBytes write fReadMaxBytes;
    {$ifdef USE_WINIOCP}
    /// low-level access to the IOCP polling class used for all events
    property IocpRecvSend: TWinIocp
      read fIocpRecvSend;
    {$else}
    /// low-level access to the polling class used for recv() data
    property PollRead: TPollReadSockets
      read fRead;
    /// low-level access to the polling class used for send() data
    property PollWrite: TPollWriteSockets
      read fWrite;
    {$endif USE_WINIOCP}
  end;

  {$M-}

{$ifndef CPUINTEL}
const // should be defined in public section for proper inlining on Delphi
  ASYNC_CAS_FLAGS = [fRegistered, fInGC, fWriteWait, fClosed
    {$ifndef USE_WINIOCP} , fSubRead, fSubWrite {$endif USE_WINIOCP}];
{$endif CPUINTEL}

function ToText(so: TPollAsyncSocketOnReadWrite): PShortString; overload;


{ ******************** Client or Server Asynchronous Process }

type
  /// exception associated with TAsyncConnection / TAsyncConnections process
  EAsyncConnections = class(ESynException);

  TAsyncConnection = class;
  TAsyncConnections = class;

  /// 32-bit type used to store GetTickCount64 div 1000 values
  // - as used e.g. by TAsyncConnection.fLastOperation
  TAsyncConnectionSec = type cardinal;

  /// the two independent byte flows of one transport relay
  TAsyncRelayDirection = (
    ardForward,
    ardReverse);

  /// state of a single bounded payload slot, including its directional EOF
  TAsyncRelaySlotState = (
    arsEmpty,
    arsReading,
    arsReady,
    arsWriting,
    arsEof,
    arsFinishing,
    arsFinished);

  /// internal state of one direction of TAsyncConnectionRelay
  TAsyncRelaySlot = record
    Data: TRawByteStringBuffer;
    Offset: integer;
    State: TAsyncRelaySlotState;
  end;

  /// coalesced relay actions, scheduled on the existing writer
  TAsyncRelayWork = set of (arwForwardRead, arwReverseRead,
    arwForwardWrite, arwReverseWrite, arwForwardArm, arwReverseArm, arwClose);

  /// bounded payload ownership for two connected asynchronous endpoints
  // - no socket or connection pointer is owned here: the caller must keep both
  // the relay and the relevant endpoint alive throughout each borrowed span
  // - all transitions are protected by a short pair lock; no I/O, callback or
  // endpoint locking is done under this lock
  // - one immutable segment per direction: never receive into a pending send
  // - queue/attachment ownership is tracked by an explicit reference count
  // - connection attachment and actual I/O remain separate
  TAsyncConnectionRelay = class
  protected
    fSafe: TLightLock;
    fRefCount: integer; // creator, queued work and attached endpoints own refs
    fSlot: array[TAsyncRelayDirection] of TAsyncRelaySlot;
    // immutable after attachment; resolve through the owner's registry
    fEndpoint: array[TAsyncRelayDirection] of TConnectionAsyncHandle;
    fWorkOwner: TAsyncConnections;    // identity only, not a retained owner
    fWorkNext: TAsyncConnectionRelay; // linked list of pending relay actions
    fWork: TAsyncRelayWork;           // 8-bit
    fWorkQueued: boolean;             // 8-bit
    fAborted: boolean;                // 8-bit
    procedure Retain;
    procedure Release;
    // called by the existing writer, without pair or registry locks
    // - bounded and non-blocking; must not call owner.Shutdown()
    procedure ProcessWork(aOwner: TAsyncConnections;
      aWork: TAsyncRelayWork); virtual;
    procedure SendPending(aOwner: TAsyncConnections;
      aDirection: TAsyncRelayDirection);
    function SendDrained(aConnection: TAsyncConnection): boolean;
    // notify the pair before retiring its endpoint reference
    function EndpointClosed(aConnection: TAsyncConnection): boolean; virtual;
    procedure ReceivePending(aOwner: TAsyncConnections;
      aDirection: TAsyncRelayDirection; aReadReady: boolean);
    procedure CloseEndpoints(aOwner: TAsyncConnections);
    // reserve the empty slot before arming/performing a real receive
    // - result=0 means no credit; a nonzero result owns a writable span
    // - match every successful claim with ReadEnd, even after Abort
    function ReadBegin(aDirection: TAsyncRelayDirection;
      out aData: pointer): integer;
    // aCount is the actual Recv() count, including -1 on socket error
    // - only nrClosed with aCount=0 means orderly EOF (not RST)
    procedure ReadEnd(aDirection: TAsyncRelayDirection;
      aResult: TNetResult; aCount: integer);
    // claim the unsent suffix; keep it unchanged until WriteEnd
    function WriteBegin(aDirection: TAsyncRelayDirection;
      out aData: pointer): integer;
    // aSent is the non-negative count actually accepted, not the requested
    // length; nrRetry may also report progress made by RawWrite()
    procedure WriteEnd(aDirection: TAsyncRelayDirection;
      aResult: TNetResult; aSent: integer);
    // claim a send-side shutdown after all payload was accepted
    function FinBegin(aDirection: TAsyncRelayDirection): boolean;
    procedure FinEnd(aDirection: TAsyncRelayDirection; aResult: TNetResult);
    // copy a prefix of bytes already read by the protocol into one slot
    // - caller owns the source span and advances it by the returned byte count
    // - zero means nothing was consumed; drain the slot before retrying
    // - hand off all buffered input before enabling further socket reads
    function ReadBuffered(aDirection: TAsyncRelayDirection; aData: pointer;
      aCount: PtrInt): integer;
    // perform one non-blocking connection I/O operation using the slot
    // - caller keeps the connection and relay alive and holds its endpoint lock
    // - false means no operation claimed; aResult is then nrRetry
    function ReadSocket(aDirection: TAsyncRelayDirection; aConnection: TAsyncConnection;
      out aResult: TNetResult; out aRead: integer): boolean;
    // aLimit caps one send; a positive aSent is actual accepted bytes
    // - a drained EOF is forwarded by ShutdownSend, with aSent = 0
    function WriteSocket(aDirection: TAsyncRelayDirection; aConnection: TAsyncConnection;
      aLimit: integer; out aResult: TNetResult; out aSent: integer): boolean;
    // no new operation may be claimed, but outstanding borrows stay valid
    procedure Abort;
    function Aborted: boolean;
    // true when both FINs were sent, or Abort and all borrows acknowledged
    // - the owner must still retire its endpoint and queued-work references
    function CanRelease: boolean;
  public
    /// allocate exactly two fixed-capacity slots, only for an active relay
    constructor Create;
  end;

  /// abstract class to store one TAsyncConnections connection
  // - may implement e.g. WebSockets frames, or IoT binary protocol
  // - each connection will be identified by a TConnectionAsyncHandle integer
  // - idea is to minimize the resources used per connection, and allow full
  // customization of the process by overriding the OnRead virtual method (and,
  // if needed, AfterCreate/AfterWrite/BeforeDestroy/OnLastOperationIdle)
  TAsyncConnection = class(TPollAsyncConnection)
  protected
    fLastOperation: TAsyncConnectionSec; // as 32-bit monotonic seconds
    fRemoteIP4: cardinal; // may contain cLocalhost32 = 127.0.0.1
    fRemoteIP: RawUtf8;   // follow RemoteIPLocalHostAsVoidInServers
    fOwner: TAsyncConnections;
    fRelay: TAsyncConnectionRelay; // retained, guarded by fOwner.fRelayWorkSafe
    fRelayOnUnlock: TAsyncRelayWork; // guarded by the same lock
    // called during owner-controlled setup with both endpoint locks held
    // - both endpoints must be live, tracked plain TCP connections
    // - this only binds lifetime; dispatch must be installed before takeover
    function AttachRelay(aPeer: TAsyncConnection): boolean;
    // start a relay on two connected sockets registered with ConnectionNew
    // but not yet passed to Start or otherwise published to the socket polls
    // - caller holds both endpoint locks and owns initial socket setup
    // - aPeerDialed permits the connect subscription from FinishConnect
    function StartRelay(aPeer: TAsyncConnection;
      aPeerDialed: boolean = false): boolean;
    function QueueRelayRead(events: TPollSocketEvents): boolean;
    function QueueRelayClose: boolean;
    // caller releases the returned reference after using it
    function AcquireRelay: TAsyncConnectionRelay;
    procedure DetachRelay(NotifyPair: boolean = true);
    procedure UnlockRelay;
    procedure DeferHttpRead(events: TPollSocketEvents);
    // enable handle-based continuations before publishing a pipe to its peer
    // - caller owns the (non-separate) connection lock
    function EnableResume: boolean;
    // executed in the existing worker pool, with the connection locked
    // - return false to close; a notification may be redundant
    function ProcessResume(Sender: TSynThread): boolean; virtual;
    // called after TAsyncConnections.GetLastOperationIdleSeconds of no activity
    // - Sender.Write() could be used to send e.g. a hearbeat frame
    // - should finish quickly and be non-blocking
    // - returns true to log notified events, false if nothing happened
    function OnLastOperationIdle(nowsec: TAsyncConnectionSec): boolean; virtual;
  public
    /// initialize this instance
    constructor Create(aOwner: TAsyncConnections;
      const aRemoteIP: TNetAddr); reintroduce; virtual;
    /// finalize this instance
    destructor Destroy; override;
    /// reuse this instance for a new incoming connection
    procedure Recycle(const aRemoteIP: TNetAddr); virtual;
    /// read-only access to the associated connections list
    property Owner: TAsyncConnections
      read fOwner;
  published
    /// the associated remote IPv4/IPv6, as text
    property RemoteIP: RawUtf8
      read fRemoteIP;
  end;
  PAsyncConnection = ^TAsyncConnection;

  /// meta-class of one TAsyncConnections connection
  TAsyncConnectionClass = class of TAsyncConnection;

  /// used to store a dynamic array of TAsyncConnection
  TAsyncConnectionDynArray = array of TAsyncConnection;

  /// handle multiple non-blocking connections using TAsyncConnection instances
  TAsyncConnectionsSockets = class(TPollAsyncSockets)
  protected
    fOwner: TAsyncConnections;
    function GetTotal: integer;
      {$ifdef HASINLINE} inline; {$endif}
    procedure RegisterConnection(connection: TPollAsyncConnection); override;
    function SubscribeClientRead(connection: TPollAsyncConnection): boolean;
    // just log the error, and close connection if acoOnErrorContinue is not set
    function OnError(connection: TPollAsyncConnection;
      events: TPollSocketEvents): boolean; override;
    procedure OnClosed(connection: TPollAsyncConnection); override;
  public
    /// overriden method to call DetachRelay when needed
    function Stop(connection: TPollAsyncConnection;
      const caller: ShortString): boolean; override;
    /// add some data to the asynchronous output buffer of a given connection
    // - this overriden method will also log the write operation if needed
    // - can be executed from an TAsyncConnection.OnRead method
    function Write(connection: TPollAsyncConnection;
      data: pointer; datalen: integer; timeout: integer = 5000): boolean; override;
    /// add some data to the asynchronous output buffer of a given connection
    // - won't close the connection on failure, unlike Write(): the caller owns
    // closing, e.g. from the OnRead method of another connection
    // - acquires the connection write lock, and may call AfterWrite() within
    // this lock if all data could be sent immediately
    // - returns true if the data was sent or queued
    function WriteNoClose(connection: TPollAsyncConnection;
      data: pointer; datalen: integer; timeout: integer): boolean;
  published
    /// how many connections have been handled by the poll, from the beginning
    property Total: integer
      read GetTotal;
  end;

  {$ifdef USE_WINIOCP}
  /// TAsyncConnectionsThread.Execute will directly call TWinIocp.GetNext()
  TAsyncConnectionsThreadProcess = (
    atpReadPending);
  {$else}
  /// define what TAsyncConnectionsThread.Execute should actually do
  TAsyncConnectionsThreadProcess = (
    atpReadSingle,
    atpReadPoll,
    atpReadPending
  );
  TAsyncConnectionsThreadProcesses = set of TAsyncConnectionsThreadProcess;
  {$endif USE_WINIOCP}

  /// used to implement a thread poll to process TAsyncConnection instances
  TAsyncConnectionsThread = class(TLoggedThread)
  protected
    fOwner: TAsyncConnections;
    fProcess: TAsyncConnectionsThreadProcess;
    fExecuteState: THttpServerExecuteState;
    fWakeUp: set of (wuPossible, wuFromSlowProcess); // for atpReadPending
    fIndex: integer;
    fCustomObject: TObject;
    {$ifndef USE_WINIOCP}
    fEvent: TSynEvent;
    fThreadPollingLastWakeUpTix: integer;
    fThreadPollingLastWakeUpEvents: integer;
    function GetNextRead(out notif: TPollSocketResult): boolean;
    {$endif USE_WINIOCP}
    procedure DoExecute; override;
  public
    /// initialize the thread
    constructor Create(aOwner: TAsyncConnections;
      aProcess: TAsyncConnectionsThreadProcess; aIndex: integer); reintroduce;
    /// finalize the thread resources
    destructor Destroy; override;
    /// a TObject instance which will be owned by this thread once assigned
    // - Destroy will delete it when needed
    // - could be used to maintain some thread-speficic resource, e.g. a raw
    // DB connection or a (set of) COM object(s)
    property CustomObject: TObject
      read fCustomObject write fCustomObject;
  published
    /// which kind of ProcessRead or ProcessWrite this thread is doing
    property Process: TAsyncConnectionsThreadProcess
      read fProcess;
    /// when used as a thread pool, the number of this thread
    property Index: integer
      read fIndex;
  end;
  PAsyncConnectionsThread = ^TAsyncConnectionsThread;

  /// low-level options for TAsyncConnections processing
  // - TAsyncConnectionsSockets.OnError will shutdown the connection on any error,
  // unless acoOnErrorContinue is defined
  // - acoNoLogRead and acoNoLogWrite could reduce the log verbosity
  // - acoVerboseLog will log transmitted frames content, for debugging purposes
  // - acoAuditLog enables security decision logging via DoAuditLog() at sllUserAuth
  // - acoWritePollOnly and acoWriteNoLoop will be translated into
  // paoWritePollOnly/paoWriteNoLoop raw async TPollAsyncSockets options
  // - acoDebugReadWriteLog would make low-level send/receive logging
  // - acoNoConnectionTrack would force to by-pass the internal Connections list
  // if it is not needed - not used by now
  // - acoEnableTls flag for TLS support, via Windows SChannel or OpenSSL 1.1/3.x
  // - either acoThreadCpuAffinity or acoThreadSocketAffinity could be set: the
  // first for thread affinity to one CPU logic core, the 2nd for affinity to
  // all logical cores of each CPU HW socket (both exclusive)
  // - acoReusePort will set SO_REUSEPORT on POSIX, allowing to bind several
  // TAsyncConnections on the same port, either within the same process, or as
  // separated processes (e.g. to set process affinity to one CPU HW socket)
  // - acoThreadSmooting will change the ThreadPollingWakeup() algorithm to
  // focus the process on the first threads of the pool - by design, this
  // setting will disable both acoThreadCpuAffinity and acoThreadSocketAffinity
  // - acoWriteDirect try sending data in the thread pool instead of the
  // THttpAsyncConnections writing thread - may help serving files on Windows;
  // on POSIX, the next chunks of a big response are sent as long as no read is
  // pending - may help with several GB/s of output (needs several threads)
  // - acoCreateSuspended makes TAsyncConnections thread start suspended
  // - acoRelayWork enables queued relay actions on the existing writer
  TAsyncConnectionsOptions = set of (
    acoOnErrorContinue,
    acoNoLogRead,
    acoNoLogWrite,
    acoVerboseLog,
    acoAuditLog,
    acoWritePollOnly,
    acoDebugReadWriteLog,
    acoNoConnectionTrack,
    acoEnableTls,
    acoThreadCpuAffinity,
    acoThreadSocketAffinity,
    acoReusePort,
    acoThreadSmooting,
    acoWriteNoLoop,
    acoWriteDirect,
    acoCreateSuspended,
    acoRelayWork
  );

  /// dynamic array of TAsyncConnectionsThread instances
  TAsyncConnectionsThreads = array of TAsyncConnectionsThread;

  /// implements an abstract thread-pooled high-performance TCP clients or server
  // - internal TAsyncConnectionsSockets will handle high-performance process
  // of a high number of long-living simultaneous connections
  // - will use a TAsyncConnection inherited class to maintain connection state
  // - don't use this abstract class but either TAsyncServer or TAsyncClient
  // - under Linux/POSIX, check your "ulimit -H -n" value: one socket consumes
  // two file descriptors: you may better add the following line to your
  // /etc/limits.conf or /etc/security/limits.conf system file:
  // $ * hard nofile 65535
  TAsyncConnections = class(TLoggedThread)
  protected
    fConnectionClass: TAsyncConnectionClass;
    fConnection: TAsyncConnectionDynArray; // sorted by TAsyncConnection.Handle
    fSockets: TAsyncConnectionsSockets;
    fThreads: TAsyncConnectionsThreads;
    fConnectionLock: TRWLock;  // write lock/block only on connection add/remove
    fConnectionCount: integer; // only subscribed - not just after accept()
    fConnectionHigh: integer;
    fWakeupSafe: TLightLock;   // protect ThreadPollingWakeupLocked
    fWakeupOne, fWakeupEvents: cardinal; // CAS counters to wakeup threads
    fThreadPoolCount: integer;
    fLastConnectionFind: integer;
    fLastHandle: integer;
    fOptions: TAsyncConnectionsOptions;
    fLastOperationSec: TAsyncConnectionSec;
    fLastOperationReleaseMemorySeconds: cardinal;
    fKeepConnectionInstanceMS: cardinal;
    fTlsStarting: cardinal;  // handle being handed from the TLS listener to the poller
    fLastOperationMS: Int64; // = GetTickCount64 as set by ProcessIdleTix()
    fTlsSweepTix: Int64;     // owned by reader poll, or IOCP accept thread
    {$ifdef USE_WINIOCP}
    fTlsWriteSweepTix: Int64; // accept owner, only when fTlsWriteCount > 0
    {$endif USE_WINIOCP}
    fRelayWorkSafe: TLightLock;
    fRelayWorkClosed: boolean;
    fRelayWorkHead, fRelayWorkTail: TAsyncConnectionRelay;
    // finite HTTP continuation queue: handles, not borrowed connection pointers
    // - guarded by fRelayWorkSafe; allocated only after a finite exchange
    fHttpResumeQueue: TConnectionAsyncHandleDynArray;
    fHttpResumeIndex, fHttpResumeCount: integer;
    {$ifdef USE_WINIOCP}
    // in IOCP mode, Execute does wieSend (and wieAccept for TAsyncServer)
    fIocpAccept: TWinIocp; // wieAccept in their own IOCP queue
    fIocpAcceptSub: PWinIocpSubscription;
    {$else}
    fThreadReadPoll: TAsyncConnectionsThread;
    fThreadPollingWakeupLoad: integer;
    fThreadPollingLastWakeUpTix: integer;
    fThreadPollingAwakeCount: integer;
    fSocketsEpoll: boolean; // = PollSocketClass.FollowEpoll
    {$endif USE_WINIOCP}
    /// implement generational garbage collector of TAsyncConnection instances
    // - we define two generations: GC #1 has a TTL of KeepConnectionInstanceMS
    // (100ms) and are used to avoid GPF or confusion on still active connections;
    // GC #2 has a TTL of 10 seconds and will be used by ConnectionCreate to
    // recycle e.g. THttpAsyncConnection instances between HTTP/1.0 calls
    fGC1, fGC2: TPollAsyncConnections;
    fGCLast, fGCTix1, fGCTix2: integer;
    fOnIdle: array of TOnPollSocketsIdle;
    fThreadClients: record // used by TAsyncClient
      Count: integer;         // how many clients should be created at startup
      Address, Port: RawUtf8; // the remote server to connect to
    end;
    function AllThreadsStarted: boolean; virtual;
    procedure AddGC(aConnection: TPollAsyncConnection; const aContext: ShortString;
      aUnregister: boolean = false);
    procedure DoGC;
    procedure FreeGC(var conn: TPollAsyncConnections);
    function ConnectionCreate(aSocket: TNetSocket; const aRemoteIp: TNetAddr;
      out aConnection: TAsyncConnection): boolean; virtual;
    function ConnectionNew(aSocket: TNetSocket; aConnection: TAsyncConnection;
      aAddAndSubscribe: boolean = true): boolean; virtual;
    procedure ConnectionAbortAndNil(var aConnection: TAsyncConnection;
      aCallerSocket: TNetSocket = nil);
    function ConnectionDelete(
      aConnection: TPollAsyncConnection): boolean; overload; virtual;
    function LockedConnectionDelete(
      aConnection: TAsyncConnection; aIndex: integer): boolean;
    procedure ConnectionAdd(conn: TAsyncConnection);
    procedure DoLog(Level: TSynLogLevel; TextFmt: PUtf8Char;
      const TextArgs: array of const; Instance: TObject);
    procedure ProcessIdleTix(Sender: TObject; NowTix: Int64); virtual;
    procedure CheckTlsTimeouts;
    // caller owns a relay reference; queued work acquires its own reference
    function QueueRelayWork(relay: TAsyncConnectionRelay;
      work: TAsyncRelayWork): boolean;
    // resolve a live endpoint and try its execution lock once
    // - nil with deferred=true means its unlock will publish work again
    // - non-nil result must be released with UnLock(false)
    function TryLockRelayEndpoint(relay: TAsyncConnectionRelay;
      endpoint: TAsyncRelayDirection; work: TAsyncRelayWork;
      out deferred: boolean): TAsyncConnection;
    function WakeupRelayWork: boolean;
    procedure ProcessRelayWork(run: boolean = true);
    procedure StopRelayWork;
    // caller owns fRelayWorkSafe; wake only after releasing this lock
    function QueueHttpResumeLocked(c: TAsyncConnection): boolean;
    procedure WakeupHttpResume;
    function ProcessHttpResume(Sender: TSynThread): boolean;
    function ProcessClientStart(Sender: TPollAsyncConnection): boolean;
    procedure IdleEverySecond; virtual;
    {$ifndef USE_WINIOCP}
    procedure ThreadPollingWakeupOne; {$ifdef HASINLINE} inline; {$endif}
    procedure ThreadPollingWakeupEvents(Events: integer);
    procedure ThreadPollingWakeupLocked;
    {$endif USE_WINIOCP}
  public
    /// initialize the multiple connections
    // - don't use this constructor but inherited client/server classes
    constructor Create(const OnStart, OnStop: TOnNotifyThread;
      aConnectionClass: TAsyncConnectionClass; const ProcessName: RawUtf8;
      aLog: TSynLogClass; aOptions: TAsyncConnectionsOptions;
      aThreadPoolCount: integer); reintroduce; virtual;
    /// shut down the instance, releasing all associated threads and sockets
    procedure Shutdown; virtual;
    /// shut down and finalize the instance, calling Shutdown
    destructor Destroy; override;
    /// ensure all threads of the pool is bound to a given CPU core
    // - may lower performance, but reduce global consumption
    procedure SetCpuAffinity(CpuIndex: integer);
    /// ensure all threads of the pool is bound to a given CPU HW socket
    // - may enhance performance on multi-socket systems
    procedure SetSocketAffinity(SocketIndex: integer);
    /// add or remove a callback run from ProcessIdleTix() internal method
    // - all callbacks will be triggered once with Sender=nil at shutdown
    procedure SetOnIdle(const aOnIdle: TOnPollSocketsIdle; Remove: boolean = false);
    /// allow to execute TAsyncConnection.OnLastOperationIdle after an idle period
    // - returns 0 (i.e. disabled) by default but TWebSocketAsyncConnection
    // will return its heartbeat delay in seconds
    function GetLastOperationIdleSeconds: cardinal; virtual;
    /// high-level access to a connection instance, from its handle
    // - use efficient O(log(n)) binary search
    // - could be executed e.g. from a TAsyncConnection.OnRead method
    // - raise an exception if acoNoConnectionTrack option was defined
    // - returns nil if the handle was not found
    // - returns the maching instance, and caller should release the main lock as:
    // ! try ... finally UnLock(aLock); end;
    // - never Write() within a cReadOnly lock: it may need ConnectionDelete()
    function ConnectionFindAndLock(aHandle: TConnectionAsyncHandle;
      aLock: TRWLockContext; aIndex: PInteger = nil): TAsyncConnection;
    /// schedule a continuation of an enabled connection on the reader pool
    // - no socket readiness is fabricated, and no endpoint lock is waited for
    // - repeated or stale notifications are harmless; the worker checks state
    procedure ResumeConnection(Handle: TConnectionAsyncHandle);
    /// high-level access to a connection instance, from its handle
    // - use efficient O(log(n)) binary search
    // - this method won't keep the main Lock, but this class will ensure that
    // the returned pointer will last for at least 100ms until Free is called
    function ConnectionFind(Handle: TConnectionAsyncHandle): TAsyncConnection;
    /// high-level access to a connection instance, from its handle
    // - use efficient O(log(n)) binary search of a TAsyncConnection instance
    // - will also thread-safely attempt to acquire one of the connection's lock
    // - returns nil if the handle was not found and acquired within WaitTimeoutMS
    function ConnectionFindAndWaitLock(Handle: TConnectionAsyncHandle;
      LockWriter: boolean = false; WaitTimeoutMS: cardinal = 0): pointer;
    /// low-level access to a connection instance, from its handle
    // - use efficient O(log(n)) binary search, since handles are increasing
    // - caller should have called Lock before this method is done
    function LockedConnectionSearch(Handle: TConnectionAsyncHandle): TAsyncConnection;
    /// remove an handle from the internal list, and close its connection
    // - raise an exception if acoNoConnectionTrack option was defined
    // - could be executed e.g. from a TAsyncConnection.OnRead method
    function ConnectionRemove(Handle: TConnectionAsyncHandle): boolean;
    /// call ConnectionRemove unless acoNoConnectionTrack is set
    procedure EndConnection(connection: TAsyncConnection);
    /// create a copy of all live TAsyncConnection.Handle (i.e. not IsClosed)
    // - to be resolved using ConnectionFind() methods just before usage
    function GetConnectionHandles: TConnectionAsyncHandleDynArray;
    /// create a copy of all TAsyncConnection live instances (i.e. not IsClosed)
    // - don't use for any potentially blocking operation: returned instances
    // are protected from recycling only for KeepConnectionInstanceMS
    function GetConnectionInstances: TAsyncConnectionDynArray;
    /// add some data to the asynchronous output buffer of a given connection
    // - could be executed e.g. from a TAsyncConnection.OnRead method
    function Write(connection: TAsyncConnection; data: pointer; datalen: integer;
      timeout: integer = 5000): boolean;
    /// add some data to the asynchronous output buffer of a given connection
    // - could be executed e.g. from a TAsyncConnection.OnRead method
    function WriteString(connection: TAsyncConnection; const data: RawByteString;
      timeout: integer = 5000): boolean;
    /// start a relay from two connected plain TCP sockets owned by the caller
    // - sockets must not be registered with any poller
    // - validation failures leave them with the caller; once accepted both
    // arguments are nil and this method owns cleanup, including on failure
    // - use on a running relay-enabled owner, serialized with owner shutdown
    // - can copy up to ASYNC_RELAY_SLOT_SIZE bytes from aFrontData before returning
    function StartTcpRelay(var aFront, aBack: TNetSocket;
      aFrontData: pointer = nil; aFrontLen: PtrInt = 0): TNetResult;
    /// dial a resolved TCP address, then relay it to an unregistered frontend
    // - nrOk means the non-blocking dial was initiated
    // - validation failures leave aFront with the caller; once accepted
    // aFront is nil, and the owner closes it if dialing or attachment fails
    // - use on a running relay-enabled owner, serialized with owner shutdown
    function DialTcpRelay(var aFront: TNetSocket;
      const aUpstream: TNetAddr): TNetResult;
    /// low-level method to connect a client to this server
    // - is called e.g. from fThreadClients
    function ThreadClientsConnect: TAsyncConnection;
    /// low-level method to check the current GC #2 state (mostly for testing)
    // - true if at least one HTTP connection is available for recycling
    function GC2Ready(EndTix: cardinal = 0): boolean;
    /// log some binary data with proper escape as sllTrace
    // - can be executed e.g. from an TAsyncConnection.OnRead method as such:
    // $ if acoVerboseLog in fOwner.Options then
    // $   fOwner.LogVerbose(self, ..., fRd);
    procedure LogVerbose(connection: TPollAsyncConnection; const ident: RawUtf8;
      const identargs: array of const; const data: TRawByteStringBuffer);
    /// emit a security audit event at sllUserAuth
    // - callers should check acoAuditLog in Options before preparing arguments
    // - overrides must be thread-safe and handle metadata only
    procedure DoAuditLog(const TextFmt: RawUtf8; const TextArgs: array of const;
      Instance: TObject); virtual;
    /// the current monotonic time elapsed, evaluated in seconds
    // - GetTickSecs value set at most every 500ms by ProcessIdleTix()
    property LastOperationSec: TAsyncConnectionSec
      read fLastOperationSec;
    /// the current monotonic time elapsed, evaluated in milliseconds
    // - GetTickCount64 value set at most every 500ms by ProcessIdleTix()
    property LastOperationMS: Int64
      read fLastOperationMS;
    /// allow idle connection to release its internal Connection.rd/wr buffers
    // - default is 60 seconds, which is pretty conservative
    // - could be tuned in case of high numbers of concurrent connections and
    // constrained memory, e.g. with a lower value like 2 seconds
    property LastOperationReleaseMemorySeconds: cardinal
      read fLastOperationReleaseMemorySeconds write fLastOperationReleaseMemorySeconds;
    /// how many milliseconds a TAsyncConnection instance is kept alive after closing
    // - default is 100 ms before the internal GC calls Free on this instance
    property KeepConnectionInstanceMS: cardinal
      read fKeepConnectionInstanceMS write fKeepConnectionInstanceMS;
    /// allow to customize low-level options for processing
    property Options: TAsyncConnectionsOptions
      read fOptions write fOptions;
    {$ifndef USE_WINIOCP}
    // how many events a fast active thread is supposed to handle in its loop
    // for the acoThreadSmooting option in ThreadPollingWakeup()
    // - will wake up the threads only if the previous seem to be somewhat idle
    // - default value is (ThreadPoolCount/CpuCount)*8, with a minimum of 4
    property ThreadPollingWakeupLoad: integer
      read fThreadPollingWakeupLoad write fThreadPollingWakeupLoad;
    {$endif USE_WINIOCP}
    /// low-level unsafe direct access to the connection instances
    // - ensure this property is used in a thread-safe manner, i.e. calling
    // ConnectionFindAndLock() high-level function, or via manual
    // ! ConnectionLock.ReadOnlyLock;
    // ! try ... finally ConnectionLock.ReadOnlyUnLock; end;
    // - never Write() within ReadOnlyLock: it may need ConnectionDelete()
    property Connection: TAsyncConnectionDynArray
      read fConnection;
    /// access to the R/W lock protecting the Connection[] array
    // - will WriteLock/block only on connection add/remove
    property ConnectionLock: TRWLock
      read fConnectionLock;
    /// direct access to the class instantiated for each connection
    // - as supplied to the constructor, but may be overriden just after startup
    property ConnectionClass: TAsyncConnectionClass
      read fConnectionClass write fConnectionClass;
    /// direct access to the internal AsyncConnectionsThread's
    property Threads: TAsyncConnectionsThreads
      read fThreads;
  published
    /// how many read threads there are in this thread pool
    property ThreadPoolCount: integer
      read fThreadPoolCount;
    /// current HTTP/1.1 / WebSockets connections count
    // - this is the number of long-living connections - may not appear just
    // after accept, so never for a HTTP/1.0 short-living request
    property ConnectionCount: integer
      read fConnectionCount;
    /// maximum number of concurrent long-living connections since started
    property ConnectionHigh: integer
      read fConnectionHigh;
    /// access to the TCP client sockets poll
    // - TAsyncConnection.OnRead should rather use Write() and LogVerbose()
    // methods of this TAsyncConnections class instead of using Clients
    property Sockets: TAsyncConnectionsSockets
      read fSockets;
  end;

  /// implements a thread-pooled high-performance TCP server
  // - will use a TAsyncConnection inherited class to maintain connection
  // state for server process
  TAsyncServer = class(TAsyncConnections)
  protected
    fServer: TCrtSocket; // for proper complex binding (including TLS)
    fMaxPending: integer;
    fMaxConnections: integer;
    fSelectCredential: TOnNetTlsSelectCredential;
    fTlsHandshakeCount: integer;
    fTlsHandshakeLimit: integer; // synchronous provider fallback only
    fMaxTlsPending: integer; // independent of worker count
    fAccepted: Int64;
    fExecuteState: THttpServerExecuteState;
    fExecuteAcceptOnly: boolean; // W in other thread (POSIX THttpAsyncServer)
    fExecuteMessage: RawUtf8;
    fSockPort: RawUtf8;
    fBanned: THttpAcceptBan;  // for hsoBan40xIP or BlackList
    fRelayUpstream: TNetAddr; // immutable after construction
    procedure OnFirstReadDoTls(Sender: TPollAsyncConnection);
    procedure OnTlsAccepted(Sender: TPollAsyncConnection);
    procedure SetExecuteState(State: THttpServerExecuteState); virtual;
    /// apply common admission checks and dispatch an accepted socket
    // - consumes client (sets it to nil), whether accepted or rejected
    function ProcessAcceptedConnection(var client: TNetSocket;
      const remote: TNetAddr; aHttp10Port: boolean;
      var aStart: Int64): boolean; virtual;
    procedure DoExecute; override;
  public
    /// run the TCP server, listening on a supplied IP port
    // - aThreadPoolCount = 1 is fine if the process is almost non-blocking,
    // like our mormot.net.rtsphttp relay - but not e.g. for a REST/SOA server
    // - with aThreadPoolCount > 1, a thread will do atpReadPoll, and all other
    // threads will do atpReadPending for socket reading and processing the data
    // - there will always be two other threads, one for Accept() and another
    // for asynchronous data writing (i.e. sending to the socket)
    // - warning: should call WaitStarted() to let Execute bind and run
    // - for TLS support, set acoEnableTls, and once WaitStarted() returned,
    // set Server.TLS.CertificateFile/PrivateKeyFile/PrivatePassword properties
    // and call Server.DoTlsAfter(cstaBind)
    constructor Create(const aPort: RawUtf8; const OnStart, OnStop: TOnNotifyThread;
      aConnectionClass: TAsyncConnectionClass; const ProcessName: RawUtf8;
      aLog: TSynLogClass; aOptions: TAsyncConnectionsOptions;
      aThreadPoolCount: integer); reintroduce; virtual;
    /// listen for plain TCP and asynchronously relay to a resolved TCP address
    // - call WaitStarted() before reading Server.Port or connecting clients
    // - each accepted socket is relayed with DialTcpRelay before protocol reads
    constructor CreateRelay(const aPort: RawUtf8; const aUpstream: TNetAddr;
      const aProcessName: RawUtf8 = 'tcp-relay'; aLog: TSynLogClass = nil;
      aThreadPoolCount: integer = 1);
    /// to be called just after Create to wait for Execute to Bind
    // - will raise an exception on timeout, or if the binding failed
    // - needed only for raw protocol implementation: THttpServerGeneric will
    // have its own WaitStarted method
    procedure WaitStarted(seconds: integer);
    /// prepare the server finalization
    procedure Shutdown; override;
    /// shut down the server, releasing all associated threads and sockets
    destructor Destroy; override;
  published
    /// access to the TCP server socket
    property Server: TCrtSocket
      read fServer;
    /// how many connections have been accepted since server startup
    // - ConnectionCount is the number of long-living connections, this
    // counter is the absolute number of successful accept() calls,
    // including short-living (e.g. HTTP/1.0) connections
    property Accepted: Int64
      read fAccepted;
    /// above how many active connections accept() would reject
    // - MaxPending applies to the actual thread-pool processing activity,
    // whereas MaxConnections tracks the number of connections even in idle state
    property MaxConnections: integer
      read fMaxConnections write fMaxConnections;
    /// above how many fSockets.fRead.PendingCount accept() would reject
    // - is mapped by the high-level THttpAsyncServer.HttpQueueLength property
    // - default is 10000, but could be a lower value e.g. for a load-balancer
    // - MaxConnections regulates the absolute number of (idle) connections,
    // whereas this property tracks the actual REST/HTTP requests pending for
    // the internal thread pool
    property MaxPending: integer
      read fMaxPending write fMaxPending;
    /// maximum tracked TLS connections from admission to negotiation (0 = unlimited)
    // - independent of thread count; synchronous providers keep their guard
    property MaxTlsPending: integer
      read fMaxTlsPending write fMaxTlsPending;
  end;

  /// thread-pooled high-performance multiple TCP clients to a single server
  // - e.g. to run some load stress tests with optimized resource use, or to
  // connect to a FastCgi server on localhost (as TFastCgiAsyncConnections)
  // - will use a TAsyncConnection inherited class to maintain connection state
  // of each connected client
  TAsyncClient = class(TAsyncConnections)
  protected
    procedure DoExecute; override;
  public
    /// start the TCP client connections, connecting to the supplied IP server
    constructor Create(const aServer, aPort: RawUtf8; aClientsCount: integer;
      const OnStart, OnStop: TOnNotifyThread; aConnectionClass: TAsyncConnectionClass;
      const ProcessName: RawUtf8; aLog: TSynLogClass; aOptions: TAsyncConnectionsOptions;
      aThreadPoolCount: integer = 1); reintroduce; virtual;
  published
    /// server IP address
    property Server: RawUtf8
      read fThreadClients.Address;
    /// server IP port
    property Port: RawUtf8
      read fThreadClients.Port;
  end;


const
  /// deprecated name of acoWriteDirect, which is now cross-platform
  acoIocpWriteDirect = acoWriteDirect;

  /// maximum payload borrowed by one direction of a raw TCP relay (32 KB)
  ASYNC_RELAY_SLOT_SIZE = 32 shl 10;

  /// the TAsyncConnectionsOptions for THttpAsyncServer running on production
  // - with low verbosity of the logs - similar to a plain THttpServer
  ASYNC_OPTION_PROD = [
    acoNoLogRead,
    acoNoLogWrite];

  /// the TAsyncConnectionsOptions for debugging THttpAsyncServer
  // - with high-level receive/send block information
  ASYNC_OPTION_DEBUG = [
    ];

  /// the TAsyncConnectionsOptions for fully detailed debug of THttpAsyncServer
  // - with all possible - and very verbose - log information
  // - could be used to track performance or heisenbug issues
  ASYNC_OPTION_VERBOSE = [
    acoVerboseLog,
    acoDebugReadWriteLog];


{ ******************** THttpAsyncServer Event-Driven HTTP Server }

type
  /// exception associated with Event-Driven HTTP Server process
  EHttpAsyncConnections = class(EAsyncConnections);

  THttpAsyncClientConnection = class;
  THttpAsyncServer = class;
  THttpAsyncConnections = class;
  THttpAsyncServerConnection = class;
  THttpAsyncPortListener = class;
  THttpAsyncExchange = class;

  /// a non-blocking pipe notifying connections of the existing async pool
  // - a zero handle denotes an endpoint managed by the caller
  // - the reader can be used as a known-length SetOutStream() response
  // with hosNonBlocking and the matching reader handle and owner
  // - keep the non-blocking options and abort on premature producer failure
  // - if ExpectedSize is set, it must agree with the announced body length
  // and Position must track bytes read, not bytes written
  // - an async writer endpoint must enable and implement ProcessResume()
  // - the caller owns this pipe and must keep it alive until both endpoints
  // are done; call Abort before releasing its TAsyncConnections owner
  TAsyncPipeStream = class(TPipeStreamAbstract)
  protected
    fOwner: TAsyncConnections;
    fEndpoint: array[boolean] of TConnectionAsyncHandle;
    procedure Notify(wr: boolean); override;
  public
    constructor Create(aOwner: TAsyncConnections;
      aReader, aWriter: TConnectionAsyncHandle;
      aBufSize: cardinal = 65536); reintroduce;
  end;

  /// abstract HTTP server or client connection to our non-blocking THttpAsyncServer
  THttpAsyncConnection = class(TAsyncConnection)
  protected
    fHttp: THttpRequestContext; // non-blocking HTTP state machine
    fServer: THttpAsyncServer;
    function ReleaseReadMemoryOnIdle: PtrInt; override;
    procedure OnAfterWriteSubscribe; override;
  public
    /// low-level access to the associated HTTP async server instance
    property Server: THttpAsyncServer
      read fServer;
  end;

  /// define the TOnHttpClientAsync callback state machine steps
  // - hcsBeforeTlsHandshake allows to change connection.Tls parameters
  // - hcsAfterTlsHandshake can validate the connection.Tls information
  // - hcsBeforeSendHeaders allows to change emitted connection.Http.Head
  // - hcsAfterSendHeaders is called just before read subscription
  // - hcsReadStateChanged is called by connection.OnRead when Http.State changed
  // - hcsHeadersReceived is called when response has set connection.ResponseStatus
  // and connection.Http.Headers have been set
  // - hcsFinished is called when a response was received, maybe with a body
  // - hcsFailed is set on eventual error
  TOnHttpClientState = (
    hcsBeforeTlsHandshake,
    hcsAfterTlsHandshake,
    hcsBeforeSendHeaders,
    hcsAfterSendHeaders,
    hcsReadStateChanged,
    hcsHeadersReceived,
    hcsFinished,
    hcsFailed);
  /// define when the TOnHttpClientAsync callback is to be executed
  TOnHttpClientStates = set of TOnHttpClientState;

  /// callback used e.g. by THttpAsyncClientConnection.OnStateChanged
  // - should return soContinue on success, or anything else to abort/close
  // - eventually hrsResponseDone or one hrsError* will mark the end of process
  TOnHttpClientAsync = function(Sender: TObject; State: TOnHttpClientState;
    Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite of object;

  /// handle one HTTP client connection handled by our non-blocking THttpAsyncServer
  // - used e.g. for efficient reverse proxy support with another server
  THttpAsyncClientConnection = class(THttpAsyncConnection)
  protected
    fOnStateChanged: TOnHttpClientAsync;
    fResponseStatus: integer;
    fOnStateChange: TOnHttpClientStates; // 8-bit
    fTerminal: boolean;     // hcsFinished or hcsFailed, even if not subscribed
    fStartFailed: boolean;  // hcsFailed reported inline by StartRequest
    fProxyHeaders: boolean; // already filtered end-to-end request headers
    fTls: TNetTlsContext;
    fSecureHost: RawUtf8;
    fRequestBody: RawByteString;
    fSender: TObject;
    procedure AfterCreate; override;
    procedure OnClose; override;
    procedure BeforeDestroy; override;
    function OnRead: TPollAsyncSocketOnReadWrite; override;
    function AfterWrite: TPollAsyncSocketOnReadWrite; override;
    function PrepareRequestHeaders(
      exchange: THttpAsyncExchange): TPollAsyncSocketOnReadWrite;
    function NotifyStateChange(state: TOnHttpClientState;
      aStartFailed: boolean = false): TPollAsyncSocketOnReadWrite;
      {$ifdef HASINLINE} inline; {$endif}
  public
    /// access the request/response parser from within a state callback
    property Http: THttpRequestContext
      read fHttp;
    /// access to the associated progress event callback
    property OnStateChanged: TOnHttpClientAsync
      read fOnStateChanged;
    /// server response HTTP status code (e.g. 200)
    property ResponseStatus: integer
      read fResponseStatus;
    /// true for hcsFailed reported inline during StartRequest setup
    // - the caller should handle the returned TNetResult, not complete an
    // asynchronous response from within this callback
    property StartFailed: boolean
      read fStartFailed;
    /// associated TLS options and informations
    property Tls: TNetTlsContext
      read fTls write fTls;
  end;
  PHttpAsyncClientConnection = ^THttpAsyncClientConnection;

  /// result of trying to append a chunk to an asynchronous HTTP response
  THttpAsyncChunkResult = (
    acrClosed,       // no matching open response
    acrAccepted,     // sent or queued: caller may release its data
    acrBackpressure, // not queued: retry later (busy or output queue full)
    acrInvalid);     // invalid pointer or length

  /// optional request-time remote address resolution, from the actual peer
  // - called with the cached TCP peer and original headers before dispatch
  // - RemoteIP starts with the original connection address (legacy local convention)
  // - the callback must be non-blocking; ForwardedFor is initially empty
  TOnHttpResolveRemoteIP = procedure(Connection: THttpAsyncServerConnection;
    const Headers: RawUtf8; var RemoteIP, ForwardedFor: RawUtf8) of object;

  /// callback for a short plain-HTTP request handled from parsed headers
  // - set the whole HTTP/1.0 response (command, header and body) in Http.Content
  // - the connection is closed after send
  // - the callback runs synchronously and must not wait for another service
  TOnHttpAsyncSimpleRequest = procedure(var Http: THttpRequestContext) of object;

  /// handle one HTTP server connection to our non-blocking THttpAsyncServer
  THttpAsyncServerConnection = class(THttpAsyncConnection)
  protected
    fKeepAliveMaxSec: TAsyncConnectionSec; // 0 for no keep-alive (force close)
    fHeadersSec: TAsyncConnectionSec;
    fRequestFlags: THttpServerRequestFlags;
    fPipelineState: set of (pEnabled, pWrite);
    fRespStatus: cardinal;
    fRequest: THttpServerRequest;   // recycled between calls
    fConnectionOpaque: THttpServerConnectionOpaque; // two PtrUInt tags
    fConnectionID: THttpServerConnectionID; // may be <> fHandle behind nginx
    fAfterResponseStart: Int64;
    fAuthRejectSec: cardinal;
    fAuthUser: RawUtf8;             // transient copy during Recycle()
    fOriginalRemoteIP: RawUtf8;     // initial RemoteIP with legacy local convention
    fResolvedForwardedFor: RawUtf8; // optional verified per-request chain
    fProxyIdle: THttpAsyncExchange; // owned reference; protected by fRelayWorkSafe
    fPeer: TIpAddr;                 // immutable until Recycle()
    function AcquireProxyIdle(Take: boolean = false): THttpAsyncExchange;
    procedure DropProxyIdle;
    procedure CheckProxyIdle;
    procedure SavePeerAddress(const aRemoteIP: TNetAddr);
    function GetPeerIP: RawUtf8;
    procedure AfterCreate; override;
    procedure BeforeDestroy; override;
    procedure HttpInit;
      {$ifdef HASINLINE} inline; {$endif}
    // overriden to wait for background Write to finish
    procedure BeforeProcessRead; override;
    // redirect to fHttp.ProcessRead()
    function OnRead: TPollAsyncSocketOnReadWrite; override;
    function ProcessHttpInput: TPollAsyncSocketOnReadWrite;
    // caller owns the endpoint lock, and no new ordinary read is pending
    function ResumeHttpRead(Buffered: boolean; CheckTls: boolean = true): boolean;
    function ProcessResume(Sender: TSynThread): boolean; override;
    function DoEarlyRequest: integer;
    function PrepareExchange: boolean;
    // redirect to fHttp.ProcessWrite()
    function AfterWrite: TPollAsyncSocketOnReadWrite; override;
    // DoRequest gathered all output in fWr buffer to be sent at once
    function FlushPipelinedWrite: TPollAsyncSocketOnReadWrite;
    // handle fProcessing flag
    procedure OnClose; override;
    // quickly reject incorrect requests (payload/timeout/OnBeforeBody)
    function DoReject(status: integer; const ExtraHeader: RawUtf8 = '';
      E: Exception = nil): TPollAsyncSocketOnReadWrite;
    // implement fServer.OnBodyDownload event - may reject as 415
    function DoBodyDownload: TPollAsyncSocketOnReadWrite; virtual;
    function DecodeHeaders: integer; virtual; // e.g. hfConnectionUpgrade override
    function DoHeaders: TPollAsyncSocketOnReadWrite;
    function DoRequest: TPollAsyncSocketOnReadWrite;
    function DoResponse(res: TPollAsyncSocketOnReadWrite): TPollAsyncSocketOnReadWrite;
    function WriteChunk(Data: pointer; Len: integer): boolean;
    procedure DoAfterResponse;
  public
    /// true while this frontend owns a dedicated idle origin connection
    function HasProxyAffinity: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// verified TLS client leaf certificate in DER, or empty
    // - optionally return the cached RFC 2253 subject DN, not a re-parsed DER
    function VerifiedClientCertificate(Subject: PRawUtf8 = nil): RawByteString;
    /// binary address returned by accept(), never modified by HTTP headers
    property Peer: TIpAddr
      read fPeer;
    /// original numeric TCP peer text, including ::1, or empty for non-IP
    // - reuses the saved connection string without reformatting the address
    property PeerIP: RawUtf8
      read GetPeerIP;
    /// verified forwarding chain supplied by OnResolveRemoteIP for this request
    property ResolvedForwardedFor: RawUtf8
      read fResolvedForwardedFor;
    /// access the parsed headers during the opt-in early request callback
    property Http: THttpRequestContext
      read fHttp;
    /// initialize this instance from the peer address returned by accept()
    constructor Create(aOwner: TAsyncConnections;
      const aRemoteIP: TNetAddr); override;
    /// reuse this instance for a new incoming connection
    procedure Recycle(const aRemoteIP: TNetAddr); override;
    /// access to the internal two PtrUInt tags of this connection
    // - may return nil e.g. behind a nginx proxy
    function GetConnectionOpaque: PHttpServerConnectionOpaque;
      {$ifdef HASINLINE} inline; {$endif}
  end;

  /// event-driven process of HTTP/WebSockets connections
  THttpAsyncConnections = class(TAsyncServer)
  protected
    fAsyncServer: THttpAsyncServer;
    procedure IdleEverySecond; override;
    procedure SetExecuteState(State: THttpServerExecuteState); override;
  public
    /// run the HTTP server, listening on a supplied IP port
    constructor Create(const aPort: RawUtf8; const OnStart, OnStop: TOnNotifyThread;
      aConnectionClass: TAsyncConnectionClass; const ProcessName: RawUtf8;
      aLog: TSynLogClass; aOptions: TAsyncConnectionsOptions;
      aThreadPoolCount: integer); override;
    /// let an outbound connection be processed by the threads of this server
    // - aConnection is a new instance of a client class, e.g. for FastCGI
    // - aSocket should be connected, and in non-blocking mode
    // - aRequest is sent, then OnRead will receive the response
    // - returns false on error: aSocket is released, and aConnection is freed
    // or closed with its OnClose method
    function StartClient(aConnection: TAsyncConnection; aSocket: TNetSocket;
      aRequest: pointer; aRequestLen: PtrInt): boolean;
    /// release the THttpAsyncServer main thread, e.g. for pending writes
    // - as called by TAsyncConnection.OnAfterWriteSubscribe overriden methods
    procedure WakeupServerMainThread;
  published
    /// used for hsoBan40xIP has been defined or via Banned.BlackList
    // - indicates e.g. how many accept() have been rejected from their IP
    // - you can customize its behavior once the server is started by resetting
    // its Seconds/Max/WhiteIP properties, before any connections are made
    property Banned: THttpAcceptBan
      read fBanned;
  end;

  /// extra plain-HTTP accept loop feeding the owning THttpAsyncServer pool
  THttpAsyncPortListener = class(TLoggedThread)
  protected
    fHttpServer: THttpAsyncServer;
    fListener: TCrtSocket;
    fOnIdle: TOnPollSocketsIdle;
    procedure DoExecute; override;
  public
    constructor Create(aHttpServer: THttpAsyncServer; const aPort: RawUtf8;
      aLog: TSynLogClass; const aOnIdle: TOnPollSocketsIdle = nil); reintroduce;
    destructor Destroy; override;
  end;

  /// implement HTTP async client requests
  // - reusing the threads pool and sockets polling of an associated
  // TAsyncConnections instance (typically a THttpAsyncServer)
  THttpAsyncClientConnections = class(TObjectLightLock)
  protected
    fOwner: TAsyncConnections;
    fConnectionTimeoutMS: integer;
    fUserAgent: RawUtf8;
  public
    /// initialize the instance for a given TAsyncConnections
    // - connections will be kept alive up to aConnectionTimeoutSec seconds,
    // ready to be reused
    constructor Create(aOwner: TAsyncConnections;
      aConnectionTimeoutSec: integer); reintroduce;
    /// start an async connection to a remote HTTP server using a callback
    // - aBody is retained until sent; supply aContentType for an empty entity
    // - the aOnStateChanged event will be called after each http.State change
    // - aProxyHeaders (implicit for aExchange) accepts already validated headers:
    //   no PurgeHeaders or default User-Agent
    // - aHost overrides the generated HTTP authority (not the dial address/SNI)
    function StartRequest(aSender: TObject; var aUrl: TUri;
      const aMethod, aHeaders: RawUtf8; const aDestFileName: TFileName;
      aTls: PNetTlsContext = nil; const aOnStateChanged: TOnHttpClientAsync = nil;
      aConnection: PHttpAsyncClientConnection = nil;
      aOnStateChange: TOnHttpClientStates =
        [low(TOnHttpClientState) .. high(TOnHttpClientState)];
      const aBody: RawByteString = ''; const aContentType: RawUtf8 = '';
      aExchange: THttpAsyncExchange = nil; aAddress: PNetAddr = nil;
      aProxyHeaders: boolean = false; const aHost: RawUtf8 = ''): TNetResult;
    /// called to notify that the main process is about to finish
    procedure Shutdown;
    /// allow to customize the User-Agent used by each client connection
    property UserAgent: RawUtf8
      read fUserAgent write fUserAgent;
  end;

  /// meta-class of THttpAsyncConnections type
  THttpAsyncConnectionsClass = class of THttpAsyncConnections;

  /// HTTP server using non-blocking sockets
  THttpAsyncServer = class(THttpServerSocketGeneric)
  protected
    fAsync: THttpAsyncConnections;
    fHeadersDefaultBufferSize: integer;
    fHeadersMaximumSize: integer;
    fConnectionClass: TAsyncConnectionClass;
    fConnectionsClass: THttpAsyncConnectionsClass;
    fRequestClass: THttpServerRequestClass;
    fInterning: PRawUtf8InterningSlot;
    fInterningTix: cardinal;
    fHttpDateNowUtcSafe: TLightLock;
    fExecuteEvent: TSynEvent;
    fClientSockets: THttpAsyncClientConnections; // allocated when needed
    fOnEarlyRequest: TOnHttpServerRequest;       // only installed by a streaming consumer
    fOnResolveRemoteIP: TOnHttpResolveRemoteIP;
    fSelectCredential: TOnNetTlsSelectCredential;
    fHttp10Listener: THttpAsyncPortListener;
    fOnHttp10Request: TOnHttpAsyncSimpleRequest;
    fHttp10Owner: TObject;
    fHttpDateNowUtc: THttpDateNowUtc;            // set by IdleEverySecond
    function GetHttpQueueLength: cardinal; override;
    procedure SetHttpQueueLength(aValue: cardinal); override;
    function GetConnectionsActive: cardinal; override;
    function GetExecuteState: THttpServerExecuteState; override;
    function GetBanned: THttpAcceptBan; override;
    function LockChunkConnection(Handle: TConnectionAsyncHandle;
      State: THttpRequestState; out Conn: THttpAsyncServerConnection): THttpAsyncChunkResult;
    procedure AppendHttpDate(var Dest: TRawByteStringBuffer); override;
    procedure AsyncHandleRetrieved(Request: THttpServerRequest); override;
    // the main thread will Send output packets in the background
    procedure DoExecute; override;
    {$ifdef OSWINDOWS}
    function GetApiVersion: RawUtf8; override; // 'WinIocp'
    {$endif OSWINDOWS}
  public
    /// install credential selection before the listener starts accepting
    constructor CreateVirtualHosts(const Port: RawUtf8; Threads: integer;
      Options: THttpServerOptions; Log: TSynLogClass; const Select: TOnNetTlsSelectCredential);
    /// create an event-driven HTTP Server
    constructor Create(const aPort: RawUtf8; const OnStart, OnStop: TOnNotifyThread;
      const ProcessName: RawUtf8; ServerThreadPoolCount: integer = 32;
      KeepAliveTimeOut: integer = 30000; ProcessOptions: THttpServerOptions = [];
      aLog: TSynLogClass = nil); override;
    /// finalize the HTTP Server
    destructor Destroy; override;
    /// add one plain HTTP port for short callback responses (e.g. ACME/redirects)
    // - call (once) just after Create; accepted requests use this server's existing
    // async connection pool, parse headers into THttpRequestContext, then
    // send the returned HTTP/1.0 response and close the connection
    // - the listener starts immediately; call before publishing the server
    // - OnIdle runs on the accept thread, at most once per second
    // - after a successful call, aOwner is freed by this server after all
    // listener and HTTP workers have stopped
    procedure AddHttpPort(const Port: RawUtf8;
      const OnRequest: TOnHttpAsyncSimpleRequest;
      const OnIdle: TOnPollSocketsIdle = nil; aOwner: TObject = nil);
    /// send an asynchronous response to the client, e.g. after slow DB process
    // - may be called before Request() returned HTTP_ASYNCRESPONSE (once
    // Ctxt.AsyncHandle was retrieved): will wait for it, but raise an
    // EHttpAsyncConnections after 5 seconds
    procedure AsyncResponse(Handle: TConnectionAsyncHandle;
      const Content, ContentType: RawUtf8; Status: cardinal = HTTP_SUCCESS;
      const CustomHeaders: RawUtf8 = ''); override;
    /// start a streamed response after Request() returned HTTP_ASYNCRESPONSE
    // - call from a producer outside Request(), using the request's AsyncHandle
    // - HTTP/1.1 uses chunked encoding; HTTP/1.0 uses connection close
    // - the connection is always closed at the end; no automatic compression
    // - acrBackpressure if busy or interim output is pending: retry later
    // - acrClosed if not waiting for a response or sending failed
    // - acrBackpressure if called before Request() returned HTTP_ASYNCRESPONSE
    // (once Ctxt.AsyncHandle was retrieved): retry later
    // - acrInvalid for an incompatible status, content type or CONNECT request
    function AsyncResponseStart(Handle: TConnectionAsyncHandle;
      Status: cardinal; const ContentType: RawUtf8;
      const CustomHeaders: RawUtf8 = ''): THttpAsyncChunkResult;
    /// send or queue one chunk without waiting for the client
    // - acrBackpressure means nothing was queued: retry later with the same data
    // - at most one frame may be pending, also safe with IOCP overlapped writes
    // - chunks must be no larger than ASYNC_CHUNK_MAXPENDING - 16 bytes
    // - use a single logical producer per response, or serialize its events
    function AsyncResponseChunk(Handle: TConnectionAsyncHandle;
      Data: pointer; Len: PtrInt): THttpAsyncChunkResult;
    /// finish an open stream, or close immediately without the terminating chunk
    // - acrAccepted if end/abort was accepted; acrBackpressure if busy
    // - acrClosed if not streaming or sending failed
    function AsyncResponseEnd(Handle: TConnectionAsyncHandle;
      Aborted: boolean = false): THttpAsyncChunkResult;
    /// number of bytes in the user-space output queue of an open stream
    // - returns -1 if not streaming/closed, -2 if the connection lock is busy
    function AsyncResponsePending(Handle: TConnectionAsyncHandle): PtrInt;
    /// access async connections to any remote HTTP server
    // - will reuse the threads pool and sockets polling of this instance
    function Clients: THttpAsyncClientConnections;
    /// refresh the background process of this server
    // - is called once per second from the main thread of this server
    // - for internal use e.g. in mormot.net.proxy
    procedure IdleEverySecond; virtual;
    /// opt-in header-time request claim; return 0 to use the usual HTTP path
    // - set before serving; claiming an exchange also requires hsoRelayWork
    // - HTTP_ASYNCRESPONSE means an exchange owns the connection, other nonzero
    // values reject the request; this callback must never wait for the backend
    property OnEarlyRequest: TOnHttpServerRequest
      read fOnEarlyRequest write fOnEarlyRequest;
    /// optional peer-aware client address resolution before request callbacks
    // - set before serving, together with hsoHeadersUnfiltered
    // - takes precedence over the legacy RemoteIPHeader setting
    property OnResolveRemoteIP: TOnHttpResolveRemoteIP
      read fOnResolveRemoteIP write fOnResolveRemoteIP;
    /// the class used for each THttpServerRequest instances
    property RequestClass: THttpServerRequestClass
      read fRequestClass write fRequestClass;
  published
    /// initial capacity of internal per-connection Headers buffer
    // - the 2KB default is within the mormot.core.fpcx64mm SMALL blocks limit
    // so will try up to 3 locks before contention
    property HeadersDefaultBufferSize: integer
      read fHeadersDefaultBufferSize write fHeadersDefaultBufferSize;
    /// maximum allowed size in bytes of incoming headers
    // - is set to 64KB by default, which seems conservative enough
    property HeadersMaximumSize: integer
      read fHeadersMaximumSize write fHeadersMaximumSize;
    /// direct access to the internal high-performance TCP server
    // - you could set e.g. Async.MaxConnections or Async.Banned properties
    property Async: THttpAsyncConnections
      read fAsync;
  end;

  /// meta-class of THttpAsyncServer type
  THttpAsyncServerClass = class of THttpAsyncServer;


  /// HTTP-aware, bounded, fixed-length exchange on two existing async endpoints
  // - reuses the paired-work queue, endpoint lifetime and one slot per direction
  // - never calls the raw relay read or FIN path; proxy policy is in a subclass
  // - one fresh plain upstream per exchange; frontend TLS remains on its owner
  THttpAsyncExchange = class(TAsyncConnectionRelay)
  protected
    fProgressSec, fTimeoutSec: cardinal; // guarded by fSafe after attachment
    fRequestLength: Int64;
    fSharedFlags: set of (fConnected, fBackendClosed, fTimedOut); // under fSafe
    // writer-owned state after attachment: never mix with fSharedFlags
    fFlags: set of (fRequestDone, fResponseDone, fFinalStarted, fCloseFront,
      fChunkedResponse, fHttp10, fStopUpload, fFrontFinished, fBackFinished,
      fUpgraded, fBackParked);
    fAffinity, fKeepBackend, fChunkedRequest: boolean; // immutable after Start
    fWaitingReuse: boolean; // writer-owned after publication
    fOriginKey, fReuseUri, fReuseHeaders, fReuseHost: RawUtf8;
    fArmed: set of TAsyncRelayDirection;
    fHead: RawUtf8;
    fUpgrade: RawUtf8; // immutable after Start
    fHeadOffset: PtrInt;
    fStatus: integer;
    procedure CheckIdle(nowsec: cardinal);
    procedure Progress;
    function BindEndpoint(c: TAsyncConnection;
      d: TAsyncRelayDirection): boolean;
    function EndpointClosed(aConnection: TAsyncConnection): boolean; override;
    function ClientHeadersSent(c: THttpAsyncClientConnection): boolean;
    function SlotEmpty(d: TAsyncRelayDirection): boolean;
    function Arm(c: TAsyncConnection; d: TAsyncRelayDirection): boolean;
    function ReadHeaders(c: THttpAsyncClientConnection; out Yielded: boolean): boolean;
    function ReadBody(c: THttpAsyncConnection; d: TAsyncRelayDirection): boolean;
    procedure MakeHead(Status: integer; Length: Int64; const Headers: RawUtf8;
      Interim: boolean = false);
    procedure GatewayError(Status: integer = HTTP_BADGATEWAY);
    procedure PumpRead(d: TAsyncRelayDirection; ReadReady: boolean);
    procedure PumpHead;
    procedure FinishFront;
    function ReuseBackend: TNetResult;
    function FinishBackend(AllowPark: boolean): boolean;
    procedure ProcessParked(aWork: TAsyncRelayWork);
    procedure WakeReuse;
    procedure CloseParkedFront;
    procedure OnParked; virtual;
    procedure ProcessWork(aOwner: TAsyncConnections;
      aWork: TAsyncRelayWork); override;
    // policy callback: validate the upstream status and filter its headers
    function ResponseHeaders(var Http: THttpRequestContext; out Status: integer;
      var Headers: RawUtf8): boolean; virtual; abstract;
    // optional already validated custom headers on locally generated errors
    function ErrorHeaders: RawUtf8; virtual;
  public
    /// called only from the header-time callback with the frontend locked
    // - Start retains references for the endpoints and queue; creator calls Free
    // only through Release, via Start's finally block
    function Start(Front: THttpAsyncServerConnection; var Url: TUri;
      const Addr: TNetAddr; const Headers: RawUtf8;
      const Upgrade: RawUtf8 = ''; const Host: RawUtf8 = '';
      Affinity: boolean = false): cardinal;
  end;

const
  /// maximum pending frame size of an asynchronous chunked HTTP response (bytes)
  ASYNC_CHUNK_MAXPENDING = 256 shl 10;

implementation


{ ******************** Low-Level Non-blocking Connections }

{ TPollAsyncConnection }

type
  TAsyncRelayConnection = class(TAsyncConnection)
  protected
    function OnRead: TPollAsyncSocketOnReadWrite; override;
  end;

  // the pending dial owns the frontend until connect completion: it is never
  // recycled as a native connection by the owner's connection class pool
  TAsyncRelayDialConnection = class(TAsyncRelayConnection)
  protected
    fFrontSocket: TNetSocket; // published and claimed under fRelayWorkSafe
    fFrontAddr: TNetAddr;
    function TakeFrontend: TNetSocket;
    procedure CloseFrontend;
    function AfterWrite: TPollAsyncSocketOnReadWrite; override;
    procedure OnClose; override;
  end;

function TPollAsyncConnection.HasFlag(const aFlag: TPollAsyncConnectionFlag): boolean;
begin
  {$ifndef CPUINTEL} // CAS only when HasFlagFast() is not enough
  if aFlag in ASYNC_CAS_FLAGS then
    result := LockedHas32(fFlags, cardinal(1) shl ord(aFlag)) // need atomic CAS
  else
  {$endif CPUINTEL}
    result := (fFlags and (cardinal(1) shl ord(aFlag))) <> 0; // = HasFlagFast()
end;

function TPollAsyncConnection.HasAnyFlag(
  const aFlags: TPollAsyncConnectionFlags): boolean;
var
  snapshot: cardinal;
begin
  {$ifndef CPUINTEL}
  if aFlags * ASYNC_CAS_FLAGS <> [] then
    snapshot := LockedSet32(fFlags, 0, 0) // atomic snapshot without changing bits
  else
  {$endif CPUINTEL}
    snapshot := fFlags;
  result := PPollAsyncConnectionFlags(@snapshot)^ * aFlags <> [];
end;

function TPollAsyncConnection.HasFlagFast(const aFlag: TPollAsyncConnectionFlag): boolean;
begin
  result := (fFlags and (cardinal(1) shl ord(aFlag))) <> 0; // relaxed access
end;

function TPollAsyncConnection.SetFlag(aFlag: TPollAsyncConnectionFlag): boolean;
var
  mask: cardinal;
begin
  mask := cardinal(1) shl ord(aFlag);
  result := (LockedSet32(fFlags, mask, 0) and mask) <> 0;
end;

function TPollAsyncConnection.ClearFlag(aFlag: TPollAsyncConnectionFlag): boolean;
var
  mask: cardinal;
begin
  mask := cardinal(1) shl ord(aFlag);
  result := (LockedSet32(fFlags, 0, mask) and mask) <> 0;
end;

function TPollAsyncConnection.ConsumeActivity(out aMemClean: boolean): boolean;
const
  ACTIVE = cardinal(1) shl ord(fWasActive);
  CLEAN  = cardinal(1) shl ord(fMemClean);
var
  old: cardinal;
begin
  old := fFlags;
  if old and ACTIVE <> 0 then
    old := LockedSet32(fFlags, 0, ACTIVE or CLEAN, ACTIVE);
  result := (old and ACTIVE) <> 0;
  aMemClean := (old and CLEAN) <> 0;
end;

constructor TPollAsyncConnection.Create;
begin
  EAsyncConnections.RaiseUtf8('Unexpected %.Create: use AfterCreate', [self]);
end;

destructor TPollAsyncConnection.Destroy;
var
  sock: TNetSocket;
begin
  // note: our light locks do not need any specific release
  try
    if not HasFlag(fClosed) then
      try
        OnClose;
      except
      end;
    BeforeDestroy;
    // release the socket if Stop() did not, e.g. at shutdown
    sock := fSocket;
    if {$ifdef USE_WINIOCP} (fIocpSub = nil) and {$endif}
       // TWinIocp.Destroy did already close its subscribed sockets
       (sock <> nil) then
    begin
      fSocket := nil;
      try
        fSecure := nil;          // perform TLS shutdown
      except
        pointer(fSecure) := nil; // leak better than propagated GPF
      end;
      if fWr.Len = 0 then
        sock.SetLinger(-1)       // normal close: don't wait for peer
      else
        sock.SetLinger(0);       // unfinished write: RST + discard pending data
      sock.ShutdownAndClose({rdwr=}false);
    end;
    // finalize the instance
    fHandle := 0; // to detect any dangling pointer
  except
    // ignore any exception at this stage
  end;
  inherited Destroy;
end;

procedure TPollAsyncConnection.AfterCreate;
begin // default implementation does nothing
end;

procedure TPollAsyncConnection.BeforeDestroy;
begin // default implementation does nothing
end;

function TPollAsyncConnection.OnFirstRead(aOwner: TPollAsyncSockets): boolean;
begin
  result := true; // continue
  if Assigned(aOwner) and
     Assigned(aOwner.fOnFirstRead) then
    try
      aOwner.fOnFirstRead(self); // typically TAsyncServer.OnFirstReadDoTls
    except
      result := false; // notify error within callback
      // e.g. self-signed 'alert bad certificate' from client with no exception
    end;
end;

procedure TPollAsyncConnection.BeforeProcessRead;
begin // default implementation does nothing
end;

procedure TPollAsyncConnection.OnAfterWriteSubscribe;
begin // default implementation does nothing
end;

function TPollAsyncConnection.AfterWrite: TPollAsyncSocketOnReadWrite;
begin // default implementation does nothing
  result := soContinue;
end;

function TPollAsyncConnection.IsDangling: boolean;
begin
  result := (self = nil) or
            (fHandle = 0) or
            not InheritsFrom(TPollAsyncConnection); // detect reused mem block
end;

function TPollAsyncConnection.IsClosed: boolean;
begin
  result := (self = nil) or
            (fHandle = 0) or
            (fSocket = nil) or
            HasFlagFast(fClosed);
end;

function TPollAsyncConnection.TryLock(writer: boolean): boolean;
begin
  if (fSocket <> nil) and
     fRWSafe[ord(writer and HasFlagFast(fSeparateWLock))].TryLock then
  begin
    if not HasFlagFast(fWasActive) then // CAS update only if needed
      SetFlag(fWasActive);
    result := true;
  end
  else
    result := false;
end;

procedure TPollAsyncConnection.UnLock(writer: boolean);
begin
  if self <> nil then
    if HasFlagFast(fRelayUnlock) and
       not (writer and HasFlagFast(fSeparateWLock)) then
      TAsyncConnection(self).UnlockRelay
    else
      fRWSafe[ord(writer and HasFlagFast(fSeparateWLock))].UnLock;
end;

procedure TPollAsyncConnection.OnClose;
begin
  SetFlag(fClosed);
end;

function TPollAsyncConnection.ReleaseReadMemoryOnIdle: PtrInt;
begin
  // caller made fRWSafe[0].TryLock
  if fRd.Len <> 0 then
    result := 0
  else
    result := fRd.Clear; // returns number of bytes released
end;

function TPollAsyncConnection.ReleaseWriteMemoryOnIdle: PtrInt;
begin
  // caller made fRWSafe[0/1].TryLock
  if fWr.Len <> 0 then
    result := 0 // the buffer is still in use - wait until fWr.Reset
  else
    result := fWr.Clear;
end;

function TPollAsyncConnection.ReleaseMemoryOnIdle: PtrInt;

  procedure ReleaseWriteSecure;
  begin
    if fWr.Len <> 0 then
      exit;
    inc(result, ReleaseWriteMemoryOnIdle);
    if fSecure <> nil then
      inc(result, fSecure.ReleaseBuffers);
    SetFlag(fMemClean); // no need to call this method anymore
  end;

begin
  result := 0;
  if (fRd.Len = 0) and
     (fWr.Len = 0) and
     fRWSafe[0].TryLock then // thread-safe memory release
  try
    if fRd.Len <> 0 then
      exit;
    inc(result, ReleaseReadMemoryOnIdle);
    if HasFlagFast(fSeparateWLock) then
      if fRWSafe[1].TryLock then
      try
        ReleaseWriteSecure;
      finally
        fRWSafe[1].UnLock;
      end
    else
      ReleaseWriteSecure;
  finally
    UnLock(false);
  end;
end;

function TPollAsyncConnection.WaitLock(writer: boolean; timeoutMS: cardinal): boolean;
var
  endtix: Int64;
  ms: integer;
begin
  result := false;
  if IsClosed then
    exit;
  result := TryLock(writer);
  if result or
     (timeoutMS = 0) then
    // we acquired the Connection for this direction, or we don't want to wait
    exit;
  // loop to wait for the lock release
  endtix := mormot.core.os.GetTickCount64 + timeoutMS; // never wait forever
  ms := 0;
  repeat
    SleepHiRes(ms);
    ms := ms xor 1; // 0,1,0,1,0,1,0,1,
    if IsClosed  then
      break; // no socket to lock any more
    result := TryLock(writer);
    if result then
    begin
      // the lock has been acquired
      result := not IsClosed; // check it again
      if not result then
        UnLock(writer);
      break; // acquired or socket closed
    end;
  until mormot.core.os.GetTickCount64 >= endtix;
end;

function TPollAsyncConnection.Send(buf: pointer; var len: integer): TNetResult;
begin
  if fSecure <> nil then
    result := fSecure.Send(buf, len)
  else
    result := fSocket.Send(buf, len);
  if result = nrOK then
    inc(fBytesSend, len);
end;

function TPollAsyncConnection.Recv(buf: pointer; var len: integer): TNetResult;
begin
  if fSecure <> nil then
    result := fSecure.Receive(buf, len)
  else
    result := fSocket.Recv(buf, len);
  if result = nrOK then
    inc(fBytesRecv, len);
end;

{$ifdef USE_WINIOCP}

function TPollAsyncConnection.IocpPrepareNextWrite(queue: TWinIocp): boolean;
begin
  if fWr.Len = 0 then
    // nothing more to send
    result := true
  else if fSecure = nil then
    // the OS may still own this payload when fWr grows or the connection is
    // recycled: copy only a bounded prefix for the delayed IOCP send
    result := queue.PrepareNext('next', fIocpSub, wieSend, fWr.Buffer,
      MinPtrInt(fWr.Len, 32 shl 10), nil, {copySend=}true)
  else
    // on TLS, don't send any plain buffer but let INetTls handle the socket
    result := queue.PrepareNext('tls', fIocpSub, wieSend);
end;

{$else}

{ TPollReadSockets }

function TPollReadSockets.EnsurePending(tag: TPollSocketTag): boolean;
begin
  // fast O(1) flag access
  if tag = 0 then // tag = 0 at shutdown
    result := false
  else if TPollAsyncConnection(tag).HasFlagFast(fReadPending) then
    result := true
  else
    result := TPollAsyncConnection(tag).SetFlag(fReadPending); // old state
end;

procedure TPollReadSockets.SetPending(tag: TPollSocketTag);
begin
  if tag <> 0 then // tag = 0 at shutdown
    TPollAsyncConnection(tag).SetFlag(fReadPending);
end;

function TPollReadSockets.UnsetPending(tag: TPollSocketTag): boolean;
var
  c: TPollAsyncConnection;
begin
  result := false;
  c := pointer(tag);
  if (c = nil) or
     (c.fHandle = 0) then
    exit;
  // the queue entry is consumed even if the notification is discarded
  // - AddOnePending may have queued it without setting fReadPending
  if c.HasFlagFast(fReadPending) then
    c.ClearFlag(fReadPending);
  // continuous reads may be polled again, but relay reads are one-shot
  // - the actual execution lock is acquired by ProcessRead/relay work
  result := c.HasFlagFast(fRelayActive) or
            c.HasFlagFast(fHttpReadOnce) or
            not c.fRWSafe[0].IsLocked;
end;

{$endif USE_WINIOCP}


{ TPollAsyncSockets }

constructor TPollAsyncSockets.Create(aOptions: TPollAsyncSocketsOptions;
  aThreadCount: integer);
begin
  fOptions := aOptions;
  fReadMaxBytes := 1 shl 20; // trigger OnRead() after 1MB by default
  inherited Create;
  {$ifdef USE_WINIOCP}
  fIocpRecvSend := TWinIocp.Create(aThreadCount,
    [wioUnsubscribeShutdownSocket {, wioLockEvent} ]);
  {$else}
  // relay credit can be returned by the writer while the reader is polling
  // - queued read interest changes will interrupt poll/select on relay owners
  fRead := TPollReadSockets.Create(nil, paoRelayWork in aOptions);
  fRead.UnsubscribeShouldShutdownSocket := true;
  fWrite := TPollWriteSockets.Create(nil, paoRelayWork in aOptions);
  {$endif USE_WINIOCP}
end;

destructor TPollAsyncSockets.Destroy;
begin
  if not fTerminated then
    Terminate(5000);
  {$ifdef USE_WINIOCP}
  fIocpRecvSend.Free;
  {$else}
  fRead.Free;
  fWrite.Free;
  {$endif USE_WINIOCP}
  inherited Destroy;
end;

const
  // maximum/optimum socket output buffer is 128KB on 32-bit and 256KB on 64-bit
  SENDBUF_MEM = (256 shl 10) {$ifdef CPU32} shr 1 {$endif CPU32};

function TPollAsyncSockets.Start(connection: TPollAsyncConnection): boolean;
begin
  result := false;
  if fTerminated or
     connection.IsDangling then
    exit;
  LockedInc32(@fProcessingRead);
  try
    {if fDebugLog <> nil then
      DoLog('Start sock=% handle=%',
        [pointer(connection.fSocket), connection.Handle]);}
    // get sending buffer size from OS (once - if not already retrieved)
    if fSendBufferSize = 0 then
    begin
      {$ifdef OSWINDOWS}
      // on Windows, default buffer is reported as 8KB by fSocket.SendBufferSize
      // but the actual value is much bigger and modified at runtime
      fSendBufferSize := SENDBUF_MEM; // just assume optimal 128/256KB on Windows
      // if direct Write() doesn't succeed, it will subscribe to ProcessWrite
      {$else}
      // on Linux/POSIX, typical values are 2MB for TCP, 200KB on Unix Sockets
      fSendBufferSize := connection.fSocket.SendBufferSize;
      if fSendBufferSize > SENDBUF_MEM then
         fSendBufferSize := SENDBUF_MEM; // no benefit with anything bigger
      {$endif OSWINDOWS}
    end;
    // subscribe for incoming data (async for select/poll, immediate for epoll)
    if Assigned(fOnStart) then
      result := fOnStart(connection); // e.g. TAsyncConnections.ProcessClientStart
    // result=true here means that fRead.Subscribe() is delayed in atpReadPending
    // warning: result=true may actually make connection.Free before it returns
    // result=false is returned e.g. to call TWinIocp.Subscribe()
    if not result then
      // let ProcessRead handle pseRead+pseError/pseClosed on this socket
      result := SubscribeConnection('start', connection, pseRead);
  finally
    LockedDec32(@fProcessingRead);
  end;
end;

{$ifndef USE_WINIOCP}
const
  _SUB: array[boolean] of AnsiChar = '-+';
{$endif USE_WINIOCP}

function TPollAsyncSockets.Stop(connection: TPollAsyncConnection;
  const caller: ShortString): boolean;
var
  sock: TNetSocket;
  tlsPending: boolean;
begin
  result := false;
  if fTerminated or
     connection.IsDangling then
    exit;
  LockedInc32(@fProcessingRead);
  try
    // retrieve the raw information of this abstract connection
    sock := connection.fSocket;
    if fDebugLog <> nil then
      {$ifdef USE_WINIOCP}
      fDebugLog.Add.Log(sllDebug, 'Stop(%) sock=% handle=% r=% w=%',
        [caller, pointer(sock), connection.Handle,
         connection.fRWSafe[0].IsLocked, connection.fRWSafe[1].IsLocked], self);
      {$else}
      fDebugLog.Add.Log(sllDebug, 'Stop(%) sock=% handle=% r=%% w=%%',
        [caller, pointer(sock), connection.Handle,
         connection.fRWSafe[0].IsLocked, _SUB[connection.HasFlagFast(fSubRead)],
         connection.fRWSafe[1].IsLocked, _SUB[connection.HasFlagFast(fSubWrite)]], self);
      {$endif USE_WINIOCP}
    if sock <> nil then
    begin
      // notify ProcessRead/ProcessWrite to abort
      connection.fSocket := nil;
      // a partially negotiated TLS context must never send close_notify
      tlsPending := connection.ClearFlag(fTlsPending);
      if tlsPending then
        LockedDec32(@fTlsPendingCount);
      {$ifdef USE_WINIOCP}
      if connection.ClearFlag(fTlsWriteWait) then
        LockedDec32(@fTlsWriteCount);
      {$endif USE_WINIOCP}
      // clean the TLS state
      if connection.fSecure <> nil then
        try
          if tlsPending then
            connection.fSecure.SocketClosed;
          connection.fSecure := nil; // perform TLS shutdown and release context
        except
          pointer(connection.fSecure) := nil; // leak better than propagated GPF
        end;
      // unsubscribe and close the socket
      {$ifdef USE_WINIOCP}
      if connection.fIocpSub <> nil then
        fIocpRecvSend.Unsubscribe(connection.fIocpSub,
          {Abort=}tlsPending or
                 (caller = 'ProcessRead OnFirstRead'))
        // incomplete TLS must close immediately, not await a silent peer
      else if tlsPending then
        sock.Close
      else
        // close the socket even if not subscribed (e.g. HTTP/1.0)
        sock.ShutdownAndClose({rdwr=}true, {waitms=}100); // ensure sent
      {$else}
      if connection.HasFlag(fSubWrite) then
        // write first because of fRead.UnsubscribeShouldShutdownSocket=true
        fWrite.Unsubscribe(sock, TPollSocketTag(connection));
      if connection.HasFlag(fSubRead) then
        // note: fRead.UnsubscribeShouldShutdownSocket=true, so ShutdownAndClose
        // is done now on Epoll/TWinIocp, or at next PollForPendingEvents()
        fRead.Unsubscribe(sock, TPollSocketTag(connection))
      else
      begin
        // the admission timer can beat the pool's synthetic first read
        if tlsPending and
           not connection.HasFlagFast(fFirstRead) then
          fRead.DeleteOnePending(TPollSocketTag(connection));
        sock.ShutdownAndClose({rdwr=}false);
      end;
      {$endif USE_WINIOCP}
      result := true;
    end
    {$ifdef USE_WINIOCP}
    else if connection.fIocpSub <> nil then
      fIocpRecvSend.Unsubscribe(connection.fIocpSub); // paranoid
    {$endif USE_WINIOCP}
  finally
    LockedDec32(@fProcessingRead);
  end;
  if result and
     Assigned(fOnStop) then
    fOnStop(connection);
end;

function TPollAsyncSockets.GetCount: integer;
begin
  if self = nil then
    result := 0
  else
    result := {$ifdef USE_WINIOCP} fIocpRecvSend {$else} fRead {$endif}.Count;
end;

procedure TPollAsyncSockets.DoLog(TextFmt: PUtf8Char;
  const TextArgs: array of const; Level: TSynLogLevel);
begin
  fDebugLog.Add.Log(Level, TextFmt, TextArgs, self);
end;

procedure TPollAsyncSockets.Terminate(waitforMS: integer);
var
  start, elapsed: Int64;
begin
  if fDebugLog <> nil then
    DoLog('Terminate(%) processing fRd=% fWr=%',
      [waitforMS, fProcessingRead, fProcessingWrite], sllDebug);
  fTerminated := true;
  // abort receive/send polling engines
  {$ifdef USE_WINIOCP}
  fIocpRecvSend.Terminate; // will notify all pending threads
  {$else}
  fRead.Terminate;
  fWrite.Terminate;
  {$endif USE_WINIOCP}
  // wait for actual termination
  if (waitforMS <= 0) or
     ((fProcessingRead = 0) and
      (fProcessingWrite = 0)) then
    exit;
  start := mormot.core.os.GetTickCount64;
  repeat
    SleepHiRes(1);
    elapsed := mormot.core.os.GetTickCount64 - start;
  until ((fProcessingRead = 0) and
         (fProcessingWrite = 0)) or
         (elapsed > waitforMS);
  if fDebugLog <> nil then
    DoLog('Terminate processing fRd=% fWr=% after %ms',
      [fProcessingRead, fProcessingWrite, elapsed], sllDebug);
end;

function TPollAsyncSockets.WriteString(connection: TPollAsyncConnection;
  const data: RawByteString; timeout: integer): boolean;
begin
  if self = nil then
    result := false
  else
    result := Write(connection, pointer(data), length(data), timeout);
end;

function TPollAsyncSockets.RawWrite(connection: TPollAsyncConnection;
  var data: PByte; var datalen: integer): boolean;
var
  res: TNetResult;
  sent: integer;
begin
  result := false; // closed or failed
  repeat
    if fTerminated or
       (connection.fSocket = nil) then
      exit;
    sent := datalen;
    res := connection.Send(data, sent);
    if connection.fSocket = nil then
      exit;  // Stop() called
    if res = nrRetry then
      break; // fails now -> return true and retry later in ProcessWrite
    if res <> nrOK then
    begin
      if fDebugLog <> nil then
        DoLog('Write: connection.Send(%)=% len=% handle=%',
          [pointer(connection.Socket), _NR[res],
           sent, connection.Handle], sllLastError);
      exit;  // connection closed or broken -> abort
    end;
    inc(data, sent);
    inc(fWriteCount);
    inc(fWriteBytes, sent);
    dec(datalen, sent);
  until datalen = 0;
  result := true; // retry later (perhaps with pending data/datalen)
end;

function TPollAsyncSockets.Write(connection: TPollAsyncConnection;
  data: pointer; datalen: integer; timeout: integer): boolean;
begin
  result := WriteCore(connection, data, datalen, timeout, {closeOnFailure=}true);
end;

function TPollAsyncSockets.WriteCore(connection: TPollAsyncConnection;
  data: pointer; datalen: integer; timeout: integer;
  closeOnFailure: boolean): boolean;
var // warning: datalen parameter should be defined as integer, not PtrInt
  P: PByte;
  previous: integer;
  res: TPollAsyncSocketOnReadWrite;
begin
  result := false;
  if (datalen <= 0) or
     fTerminated or
     connection.IsClosed then
    exit;
  if connection.HasAnyFlag([fRelayAttached, fRelayDial, fTlsPending]) then
    exit; // relay output or unfinished TLS is not application-writable
  // try and wait for another ProcessWrite
  LockedInc32(@fProcessingWrite);
  if connection.WaitLock({writer=}true, timeout) then
  try
    if connection.HasAnyFlag([fRelayAttached, fRelayDial, fTlsPending]) then
    begin
      closeOnFailure := false; // ownership changed while acquiring the lock
      exit;
    end;
    // we acquired the write lock: immediate or delayed/buffered sending
    //DoLog('Write: WaitLock fProcessingWrite=%', [fProcessingWrite]);
    P := data;
    // try to send now in non-blocking mode (works most of the time)
    previous := connection.fWr.Len;
    if (previous = 0) and
       not (paoWritePollOnly in fOptions) then
      if not RawWrite(connection, P, datalen) then // use OS buffers
        exit; // aborted
    if connection.fSocket = nil then
      exit;
    if datalen <> 0 then
    begin
      // use fWrite output polling for the remaining data in ProcessWrite
      connection.fWr.Append(P, datalen);
      res := soContinue;
    end
    else
      // notify everything written and use the same path as a pipe continuation
      res := WriteAfterDrain(connection);
    result := true; // soContinue or soWaitWrite
    case res of
      soContinue:
        if connection.fWr.Len > 0 then
         // there is still some pending output bytes
         if previous = 0 then
           // register for ProcessWrite() if not already
           result := SubscribeConnection('write', connection, pseWrite);
      soDone:
        result := true;  // continue with no subscribe
      soClose:
        result := false; // abort
    end;
  finally
    //DoLog('Write: finally fProcessingWrite=%', [fProcessingWrite]);
    if result or
       not closeOnFailure then
      connection.UnLock({writer=}true)
    else
      // ordinary Write() still closes, nested HTTP response writes do not
      CloseConnection(connection, 'Write() failure');
    LockedDec32(@fProcessingWrite);
  end
  else
  begin
    // WaitLock() should always work - unless the connection is closing or
    // several write operations collide (e.g. websockets broadcast + process)
    if fDebugLog <> nil then
      DoLog('Write: WaitLock failed %', [pointer(connection)]);
    LockedDec32(@fProcessingWrite);
  end;
  //DoLog('Write: done fProcessingWrite=%', [fProcessingWrite]);
end;

function TPollAsyncSockets.WriteAfterDrain(
  connection: TPollAsyncConnection): TPollAsyncSocketOnReadWrite;
{$ifndef USE_WINIOCP}
var
  P: PByte;
  datalen: integer;
{$endif USE_WINIOCP}
begin
  result := DoAfterWrite('Write', connection);
  {$ifndef USE_WINIOCP}
  // refill and send from this worker, unless another read needs processing
  if (paoWriteDirect in fOptions) and
     not (paoWritePollOnly in fOptions) then
    while (result = soContinue) and
          (connection.fWr.Len <> 0) and
          (fRead.fPending.Count = 0) do
    begin
      P := connection.fWr.Buffer;
      datalen := connection.fWr.Len;
      if not RawWrite(connection, P, datalen) or
         (connection.fSocket = nil) then
      begin
        result := soClose;
        exit;
      end;
      connection.fWr.Remove(connection.fWr.Len - datalen);
      if datalen <> 0 then
        break;
      result := DoAfterWrite('Write', connection);
    end;
  {$endif USE_WINIOCP}
end;

function TPollAsyncSockets.ResumeWrite(connection: TPollAsyncConnection): boolean;
var
  res: TPollAsyncSocketOnReadWrite;
begin
  result := false;
  if fTerminated or connection.IsClosed then
    exit;
  result := true;
  if connection.fWr.Len <> 0 then
    exit; // an outstanding poll/IOCP write already owns the continuation
  LockedInc32(@fProcessingWrite);
  try
    res := WriteAfterDrain(connection);
    result := res <> soClose;
    if (res = soContinue) and
       (connection.fWr.Len <> 0) then
      result := SubscribeConnection('resume write', connection, pseWrite);
  finally
    LockedDec32(@fProcessingWrite);
  end;
end;

function TPollAsyncSockets.SetReadInterest(const caller: ShortString;
  connection: TPollAsyncConnection; mode: TPollSocketsSubscribeMode): boolean;
var
  tag: TPollSocketTag absolute connection;
begin
  result := false;
  if fTerminated or
     (connection.fSocket = nil) then
    exit;
  {$ifdef USE_WINIOCP}
  if connection.fIocpSub = nil then
  begin
    if mode in [psmReadRearm, psmReadPause] then
      exit;
    connection.fIocpSub := fIocpRecvSend.Subscribe(connection.fSocket, tag);
    if connection.fIocpSub = nil then
      exit;
  end;
  if mode = psmReadPause then
    result := true // previous readiness already consumed; leave it dormant
  else
    result := fIocpRecvSend.PrepareNext(caller, connection.fIocpSub, wieRecv);
  {$else}
  case mode of
    psmContinuous, psmReadOnce:
      begin
        // claim before publishing the socket: epoll can report it immediately
        if connection.SetFlag(fSubRead) then
          exit;
        try
          if mode = psmContinuous then
            result := fRead.Subscribe(connection.fSocket, [pseRead], tag)
          else
            result := fRead.ArmRead(connection.fSocket, tag, mode);
        finally
          if not result then
            connection.ClearFlag(fSubRead);
        end;
      end;
    psmReadRearm, psmReadPause:
      if connection.HasFlag(fSubRead) then
        result := fRead.ArmRead(connection.fSocket, tag, mode);
  end;
  {$endif USE_WINIOCP}
end;

function TPollAsyncSockets.SubscribeConnection(const caller: ShortString;
  connection: TPollAsyncConnection; sub: TPollSocketEvent): boolean;
var
  tag: TPollSocketTag absolute connection;
begin
  if not connection.HasFlagFast(fRegistered) then
    RegisterConnection(connection); // ConnectionAdd claims the flag atomically
  result := false;
  case sub of
    pseRead:
      result := SetReadInterest('sub', connection, psmContinuous);
    pseWrite:
      begin
        {$ifdef USE_WINIOCP}
        if connection.fIocpSub = nil then
          connection.fIocpSub := fIocpRecvSend.Subscribe(connection.fSocket, tag);
        if connection.fIocpSub <> nil then
          result := fIocpRecvSend.PrepareNext('sub', connection.fIocpSub, wieSend);
        {$else}
        if connection.SetFlag(fSubWrite) then
          exit;
        try
          result := fWrite.Subscribe(connection.fSocket, [pseWrite], tag);
        finally
          if not result then
            connection.ClearFlag(fSubWrite);
        end;
        if result and
           not connection.HasFlagFast(fRelayActive) then
          connection.OnAfterWriteSubscribe; // native protocol writer wake
        {$endif USE_WINIOCP}
      end;
  else
    exit;
  end;
  if fDebugLog <> nil then
    fDebugLog.Add.Log(sllDebug, 'Subscribe(%,%)=% % handle=%',
      [pointer(connection.fSocket), POLL_SOCKET_EVENT[sub], BOOL_STR[result],
       caller, connection.Handle], self);
end;

function TPollAsyncSockets.SetTlsInterest(connection: TPollAsyncConnection;
  events: TPollSocketEvents): boolean;
begin
  result := false;
  if fTerminated or
     (connection.fSocket = nil) then
    exit;
  {$ifdef USE_WINIOCP}
  if connection.fIocpSub = nil then
    exit;
  if events = [pseRead] then
    // the previous zero-byte receive was consumed by the current worker
    result := SetReadInterest('tls read', connection, psmReadRearm)
  else if events = [pseWrite] then
  begin
    // a zero-byte WSASend may complete even when send() would block:
    // leave the socket dormant until the accept owner's zero-time probe
    // sees writability, then post a custom event to the reader pool
    if not connection.SetFlag(fTlsWriteWait) then
      InterlockedIncrement(fTlsWriteCount);
    result := true;
  end;
  {$else}
  // epoll, poll and select are level-triggered: a stale notification or
  // failed TryLock cannot consume the next readiness notification
  if connection.HasFlag(fSubRead) then
    result := fRead.UpdateInterest(connection.fSocket, events,
      TPollSocketTag(connection))
  else
  begin
    if not connection.HasFlag(fRegistered) then
      RegisterConnection(connection);
    if connection.SetFlag(fSubRead) then
      exit;
    try
      result := fRead.Subscribe(connection.fSocket, events,
        TPollSocketTag(connection));
    finally
      if not result then
        connection.ClearFlag(fSubRead);
    end;
  end;
  {$endif USE_WINIOCP}
end;

function TPollAsyncSockets.StartConnect(connection: TPollAsyncConnection;
  var addr: TNetAddr): TNetResult;
{$ifdef USE_WINIOCP}
var
  tag: TPollSocketTag absolute connection;
{$endif USE_WINIOCP}
begin
  result := nrNoSocket;
  if (self = nil) or
     fTerminated or
     connection.IsClosed or
     not connection.TryLock({writer=}true) then
    exit;
  try
    if connection.IsClosed then
      exit;
    if not connection.HasFlag(fRegistered) or
       (connection.fWr.Len <> 0) or
       connection.SetFlag(fWriteWait) then
    begin
      result := nrInvalidParameter;
      exit;
    end;
    // keep the endpoint locked until its write subscription is published
    {$ifdef USE_WINIOCP}
    if connection.fIocpSub = nil then
      connection.fIocpSub := fIocpRecvSend.Subscribe(connection.fSocket, tag);
    if fIocpRecvSend.PrepareNext('client', connection.fIocpSub,
         wieConnect, @addr, addr.Size, connection.fSocket) then
      result := nrOk;
    {$else}
    result := addr.SocketConnect(connection.fSocket, -1);
    if result <> nrOk then
      exit;
    result := nrNoSocket;
    if SubscribeConnection('client', connection, pseWrite) then
      result := nrOk;
    {$endif USE_WINIOCP}
  finally
    connection.UnLock({writer=}true);
  end;
end;

function TPollAsyncSockets.FinishConnect(connection: TPollAsyncConnection): boolean;
begin
  result := false;
  if not connection.ClearFlag(fWriteWait) then
    exit; // duplicate/unexpected completion
  {$ifdef USE_WINIOCP}
  result := fIocpRecvSend.GetNextConnect(connection.fIocpSub);
  {$else}
  result := connection.fSocket.GetRawSocketError = nrOk;
  {$endif USE_WINIOCP}
  if result then
    connection.SetFlag(fFirstRead); // outbound: no listener TLS accept/setup
end;

{$ifndef USE_WINIOCP}
procedure TPollAsyncSockets.ClosePendingRead;
var
  i: PtrInt;
  res: TPollSocketResult;
  c: TPollAsyncConnection;
begin
  // called by TAsyncConnections.Shutdown after all producers/consumers stopped
  for i := fRead.fPendingIndex to fRead.fPending.Count - 1 do
  begin
    // release work still owned by the queue
    res := fRead.fPending.Events[i];
    if byte(ResToEvents(res)) = 0 then
      continue;
    c := TPollAsyncConnection(ResToTag(res));
    if (c <> nil) and
       not c.HasFlag(fInGC) then
      CloseConnection(c, 'ClosePendingRead');
  end;
  fRead.fPending.Count := 0;
  fRead.fPendingIndex := 0;
end;
{$endif USE_WINIOCP}

procedure TPollAsyncSockets.CloseConnection(
  var connection: TPollAsyncConnection; const caller: ShortString);
var
  c: TPollAsyncConnection;
begin
  try
    // wipe supplied instance reference ASAP to own it from now on
    c := connection;
    connection := nil;
    // check for wrong reference (paranoid)
    if c.IsDangling then
      exit;
    // final acquisition of connection's read+write locks for this thread
    if (not c.WaitLock({writer=}false, 500)) or
       (c.HasFlagFast(fSeparateWLock) and
        (not c.WaitLock({writer=}true, 500))) then
    begin
      c.fRWSafe[0].ForceLock; // locks should be available within 0.5 second
      c.fRWSafe[1].ForceLock;
    end;
    // call OnClose virtual method once
    if not c.HasFlag(fClosed) then
      // before slot/socket closing: needed for TWebSocketAsyncConnection
      c.OnClose; // set fClosed flag
    // set socket := nil and async unsubscribe for next PollForPendingEvents()
    Stop(c, caller);
    // now safe to perform fOwner.ConnectionDelete() for async instance GC
    OnClosed(c);
  except
    // just ignore any exception here (may leak memory at the cost of stability)
  end;
end;

function TPollAsyncSockets.ProcessRead(Sender: TSynThread;
  const notif: TPollSocketResult
  {$ifdef USE_WINIOCP}; IocpSub: PWinIocpSubscription{$endif}): boolean;
var
  connection: TPollAsyncConnection;
  recved: integer; // should be integer
  added, retryms: integer;
  pse: TPollSocketEvents;
  res: TNetResult;
  start: Int64;
  wf: TShort3;
  tlsState, tlsNext: TNetTlsAcceptState;
  tlsEvents: TPollSocketEvents;
  tlsCompleted: boolean;
  {$ifdef USE_WINIOCP}
  repost: TWinIocpEvent;
  {$endif USE_WINIOCP}
  temp: array[0..$7fff] of byte; // up to 32KB moved to small reusable fRd.Buffer
begin
  result := true; // if closed or properly read: don't retry
  connection := TPollAsyncConnection(ResToTag(notif));
  if (self = nil) or
     connection.IsClosed then
    exit;
  {$ifdef USE_WINIOCP}
  if (IocpSub <> nil) and
     (connection.fIocpSub <> IocpSub) then
    exit; // stale callback from an already retired subscription
  {$endif USE_WINIOCP}
  if connection.HasFlagFast(fRelayActive) and
     not fTerminated then
    if TAsyncConnection(connection).QueueRelayRead(ResToEvents(notif)) then
      exit; // detach may have won the race: dispatch normally in that case
  if fTerminated then // avoid paranoid leak
  begin
    CloseConnection(connection, 'ProcessRead terminated');
    exit;
  end;
  LockedInc32(@fProcessingRead);
  try
    pse := ResToEvents(notif);
    if (pseClosed in pse) and
       not (pseRead in pse) then
    begin
      // - properly triggered from EPOLLRDHUP on Linux in ET mode
      // - on Windows, select() doesn't return any "close" flag
      // and checking for pending bytes for closed connection is not correct
      // on multi-thread -> Recv() below will properly detect disconnection
      CloseConnection(connection, 'ProcessRead pseClosed');
      exit;
    end;
    if pseError in pse then
      // check for pseError after pseClosed, because closing is no fatal error
      if not OnError(connection, pse) then
      begin
        CloseConnection(connection, 'ProcessRead pseError');
        exit;
      end;
    if (pseRead in pse) or
       ((pseWrite in pse) and connection.HasFlagFast(fTlsPending)) then
    begin
      // TLS negotiation may need write readiness on the reader poll
      added := 0;
      retryms := fReadWaitMs;
      if connection.TryLock({writer=}false) then
      // GetOnePending may be from several threads -> ensure locked
      begin
        {$ifdef USE_WINIOCP}
        if connection.IsClosed or
           ((IocpSub <> nil) and
            (connection.fIocpSub <> IocpSub)) then
        begin
          connection.UnLock(false);
          exit;
        end;
        {$endif USE_WINIOCP}
        // the header-time claim may have happened after the initial flag test
        if connection.HasFlagFast(fRelayActive) then
        begin
          TAsyncConnection(connection).QueueRelayRead(pse);
          connection.UnLock(false);
          exit;
        end;
        // post-exchange ordinary one-shot event has exactly one owner:
        // stale notifications must not read while another response is pending
        if connection.HasFlagFast(fHttpReadOnce) and
           not connection.ClearFlag(fHttpReadArmed) then
        begin
          connection.UnLock(false);
          exit;
        end;
        // a stale TLS write notification must not run normal HTTP reads
        if not (pseRead in pse) and
           not connection.HasFlagFast(fTlsPending) then
        begin
          connection.UnLock(false);
          exit;
        end;
        connection.fReadThread := Sender; // only the actual read owner
        // implement TLS handshake at socket level before any user-level process
        if (not connection.HasFlagFast(fFirstRead)) and
           (not connection.SetFlag(fFirstRead)) then
        begin
          if connection.HasFlagFast(fTlsPending) and
             (mormot.core.os.GetTickCount64 >= connection.fTlsDeadline) then
          begin
            CloseConnection(connection, 'TLS accept timeout');
            exit;
          end;
          // calls e.g. TAsyncServer.OnFirstReadDoTls
          if not connection.OnFirstRead(self) then
          begin
            // TLS error -> abort
            CloseConnection(connection, 'ProcessRead OnFirstRead');
            exit;
          end;
          // waiting a little just after accept() helps a idle server to respond
          if (retryms = 0) and
             (fProcessingRead < 4) then // < 4 for "wrk -c 10000" not fail
            retryms := 50;
        end;
        tlsCompleted := false;
        {$ifndef USE_WINIOCP}
        tlsState := tasReady; // may be used to restore continuous read interest
        {$endif USE_WINIOCP}
        if connection.HasFlagFast(fTlsPending) then
        begin
          retryms := 0; // never wait in a worker for a pending TLS handshake
          tlsState := connection.fSecure.GetAcceptState;
          if ((tlsState = tasWantRead) and
              not (pseRead in pse)) or
             ((tlsState = tasWantWrite) and
              not (pseWrite in pse)) then
          begin
            connection.UnLock(false); // obsolete notification
            exit;
          end;
        end;
        // receive up to fReadMaxBytes of pending data into connection.fRd
        // - any remaining input is left in the socket buffer and will be
        // notified again (level-triggered poll or IOCP re-subscription), as
        // already after any recv() < SizeOf(temp): so a fast client won't
        // make fRd grow without limit before OnRead can consume it
        repeat
          if fTerminated or
             (connection.fSocket = nil) then
            exit;
          if fDebugLog <> nil then
            QueryPerformanceMicroSeconds(start);
          recved := SizeOf(temp);
          res := connection.Recv(@temp, recved); // no need of RecvPending()
          if (res = nrRetry) and
             (retryms <> 0) then
          begin
            // seen after accept() or from ab -> leverage this thread
            recved := SizeOf(temp);
            if neRead in connection.fSocket.WaitFor(retryms, [neRead, neError]) then
              res := connection.Recv(@temp, recved);
            wf := 'wf ';
          end
          else
            wf[0] := #0;
          if fDebugLog <> nil then
            fDebugLog.Add.Log(LOG_TRACEWARNING[not (res in [nrOk, nrRetry, nrClosed])],
              'ProcessRead recv(%)=% len=% %in %',
              [pointer(connection.Socket), _NR[res], recved, wf,
               MicroSecFrom(start)], self);
          if connection.fSocket = nil then
            exit; // Stop() called
          if connection.HasFlagFast(fTlsPending) then
          begin
            if res = nrTimeout then
            begin
              CloseConnection(connection, 'TLS accept timeout');
              exit;
            end;
            if not (res in [nrOK, nrRetry]) then
            begin
              CloseConnection(connection, 'TLS accept failure');
              exit;
            end;
            tlsNext := connection.fSecure.GetAcceptState;
            case tlsNext of
              tasWantRead, tasWantWrite:
                begin
                  // continuous polls need an update only on a direction change
                  // or the first registration; IOCP must rearm every read
                  {$ifndef USE_WINIOCP}
                  if (tlsNext <> tlsState) or
                     not connection.HasFlag(fSubRead) then
                  {$endif USE_WINIOCP}
                  begin
                    if tlsNext = tasWantRead then
                      tlsEvents := [pseRead]
                    else
                      tlsEvents := [pseWrite];
                    if not SetTlsInterest(connection, tlsEvents) then
                    begin
                      CloseConnection(connection, 'TLS accept subscribe');
                      exit;
                    end;
                  end;
                  connection.UnLock(false);
                  exit; // no HTTP parsing and no wait: return to the pool
                end;
              tasReady:
                begin
                  {$ifndef USE_WINIOCP}
                  // restore normal continuous reader interest
                  if (tlsState = tasWantWrite) and
                     not SetTlsInterest(connection, [pseRead]) then
                  begin
                    CloseConnection(connection, 'TLS accept restore read');
                    exit;
                  end;
                  {$endif USE_WINIOCP}
                  // IOCP rearms just once, below, after draining plaintext
                  try
                    if Assigned(fOnTlsAccepted) then
                      fOnTlsAccepted(connection);
                  except
                    CloseConnection(connection, 'TLS accept validation');
                    exit;
                  end;
                  if connection.ClearFlag(fTlsPending) then
                    LockedDec32(@fTlsPendingCount);
                  tlsCompleted := true;
                end;
            else
              CloseConnection(connection, 'TLS accept unexpected state');
              exit;
            end;
          end;
          if res = nrRetry then
            break; // may block, try later
          if res <> nrOk then
            if (res = nrClosed) and
               (added <> 0) then
              break // first return received bytes before closing the peer
            else
            begin
              // socket closed gracefully or unrecoverable error -> abort
              CloseConnection(connection, _NR[res]);
              exit;
            end;
          if (recved < 1024) and
             (connection.fRd.Len = 0) then
            connection.fRd.Reserve(1024); // minimal reusable fRd.Buffer
          connection.fRd.Append(@temp, recved);
          inc(added, recved);
        until ((recved < SizeOf(temp)) and
               not tlsCompleted) or
              connection.HasFlagFast(fHttpProbe) or
              (added + SizeOf(temp) > fReadMaxBytes);
        // process the received data by calling connection.OnRead
        if added > 0 then
        begin
          inc(fReadCount); // no lock since informative only
          inc(fReadBytes, added);
          try
            // process connection.fRd incoming data (outside of the lock)
            if connection.OnRead = soClose then
              CloseConnection(connection, 'ProcessRead OnRead');
          except
            CloseConnection(connection, 'ProcessRead Exception');
          end;
        end
        else
          result := false; // retry later
        if (connection <> nil) and
           connection.HasFlagFast(fRelayActive) then
        begin
          // the exchange consumed this readiness notification - owns rearm
          if res = nrClosed then
            TAsyncConnection(connection).QueueRelayRead([pseClosed]);
          connection.UnLock(false);
          exit;
        end;
        if (res = nrClosed) and
           (connection <> nil) then
          // the peer closed the socket once its data was processed above
          CloseConnection(connection, _NR[res]);
        // ensure this connection will be tracked for next recv()
        if connection <> nil then // CloseConnection() set connection := nil
        begin
          if connection.HasFlagFast(fHttpReadOnce) then
          begin
            // do not rearm while an ordinary asynchronous/large response owns
            // the parser: its final write will publish the continuation
            if not THttpAsyncServerConnection(connection).ResumeHttpRead(
                false, res <> nrRetry) then
              CloseConnection(connection, 'http read resume');
            connection.UnLock(false);
            exit;
          end;
          {$ifdef USE_WINIOCP}
          // IOCP requires per-notification subscription
          if not SetReadInterest('next', connection, psmReadRearm) then
          {$else}
          if not connection.HasFlagFast(fSubRead)
             {$ifndef CPUINTEL} and not connection.HasFlag(fSubRead) {$endif} then
            // it is time to subscribe for any future read on this connection
            if not SubscribeConnection('read', connection, pseRead) then
          {$endif USE_WINIOCP}
          begin
            if fDebugLog <> nil then
              DoLog('ProcessRead: Subscribe failed %', [connection]);
            CloseConnection(connection, 'ProcessRead Subscribe failure');
          end;
          connection.UnLock({writer=}false); // eventual lock release
        end;
      end
      else // TryLock(read) failed
      begin
        if connection.HasFlagFast(fHttpReadOnce) then
        begin
          TAsyncConnection(connection).DeferHttpRead(pse);
          exit; // no speculative rearm, especially on IOCP
        end;
        if connection.HasFlagFast(fRelayActive) then
          if TAsyncConnection(connection).QueueRelayRead(pse) then
            exit;
        if fDebugLog <> nil then
          // happens on thread contention
          DoLog('ProcessRead: TryLock failed %', [connection]);
        SleepHiRes(0); // avoid switch threads for nothing
        {$ifdef USE_WINIOCP}
        if connection.IsClosed or
           ((IocpSub <> nil) and
            (connection.fIocpSub <> IocpSub)) then
          exit;
        if (IocpSub <> nil) and
           (connection.HasFlagFast(fTlsPending) or
            (pseWrite in pse)) then
        begin
          // a real notification has already been consumed. Transfer its
          // ownership without posting another WSARecv or zero-byte WSASend:
          // this retry is only for short connection-lock contention
          if pseWrite in pse then
            repost := wieCustom1
          else
            repost := wieRecv;
          if not fIocpRecvSend.Enqueue(IocpSub, repost) and
             not connection.IsClosed and
             (connection.fIocpSub = IocpSub) then
            CloseConnection(connection, 'TLS accept repost');
          exit;
        end;
        // IOCP requires per-notification subscription
        if not SetReadInterest('next', connection, psmReadRearm) then
          CloseConnection(connection, 'ProcessRead waitlock iocp');
        {$endif USE_WINIOCP}
        result := false; // retry later
      end;
    end;
  finally
    if fTerminated and // avoid paranoid leak
       (connection <> nil) and
       not connection.HasFlag(fInGC) then
      CloseConnection(connection, 'ProcessRead shutdown');
    LockedDec32(@fProcessingRead);
  end;
end;

procedure TPollAsyncSockets.ProcessWrite(const notif: TPollSocketResult;
  sent {$ifdef USE_WINIOCP} , iocpwaitms {$endif}: integer);
var
  connection: TPollAsyncConnection;
  buf: PByte;
  buflen, w: integer; // warning: buflen should be integer, not PtrInt
  res: TPollAsyncSocketOnReadWrite;
  start: Int64;
begin
  connection := TPollAsyncConnection(ResToTag(notif));
  if (self = nil) or
     fTerminated or
     connection.IsClosed then
    exit;
  if (ResToEvents(notif) <> [pseWrite]) and
     not connection.HasFlag(fWriteWait) then
  begin
    if connection.HasFlagFast(fRelayActive) then
      TAsyncConnection(connection).QueueRelayClose;
    exit;
  end;
  // we are now sure that the socket is writable and safe
  //DoLog('ProcessWrite: fProcessingWrite=%', [fProcessingWrite]);
  LockedInc32(@fProcessingWrite);
  try
    res := soContinue;
    {$ifdef USE_WINIOCP}
    if ((connection.fSecure = nil) or // ensure TLS won't actually block
        connection.HasFlag(fWriteWait) or
        (neWrite in connection.Socket.WaitFor(0, [neWrite, neError]))) and
       connection.WaitLock({writer=}true, iocpwaitms) then
       // iocpwaitms allows to wait a little from the main W thread
    {$else}
    if connection.TryLock({writer=}true) then // no need to wait
    {$endif USE_WINIOCP}
    try
      repeat
        buflen := connection.fWr.Len;
        if buflen = 0 then
          if connection.HasFlagFast(fWriteWait) then
          begin
            // connect() of an outbound connection did complete: let its
            // AfterWrite() send the request, e.g. THttpAsyncClientConnection
            res := DoAfterWrite('ProcessWrite', connection);
            if (res <> soContinue) or
               (connection.fWr.Len = 0) then
              break;
            continue; // send what AfterWrite() did append to fWr
          end
          else
            exit;
        buf := connection.fWr.Buffer;
        if sent > 0 then // e.g. after IOCP wieSend
        begin
          inc(connection.fBytesSend, sent);
          inc(buf, sent);
          dec(buflen, sent);
        end;
        if buflen > 0 then
        begin
          w := buflen;
          if fDebugLog <> nil then
            QueryPerformanceMicroSeconds(start);
          if not RawWrite(connection, buf, buflen) then
          begin
            {$ifndef USE_WINIOCP} // no TWinIocp.PrepareNext() call is enough
            fWrite.Unsubscribe(connection.fSocket, TPollSocketTag(connection));
            connection.ClearFlag(fSubWrite);
            {$endif USE_WINIOCP}
            res := soClose;
            exit; // socket closed gracefully or unrecoverable error -> abort
          end;
          dec(w, buflen); // buflen = remaining data to send
          inc(sent, w);   // beforewrite = actually sent by RawWrite()
          if fDebugLog <> nil then
            fDebugLog.Add.Log(sllTrace,
              'ProcessWrite RawWrite(%)=% sent=% remain=% in % pw=%',
              [pointer(connection.fSocket), w, sent, buflen,
               MicroSecFrom(start), fProcessingWrite], self);
        end
        else if fDebugLog <> nil then
          fDebugLog.Add.Log(sllTrace, 'ProcessWrite sent(%)=% pw=%',
            [pointer(connection.fSocket), sent, fProcessingWrite], self);
        if (sent > 0) and
           connection.HasFlagFast(fHttpExchange) then
          THttpAsyncExchange(TAsyncConnection(connection).fRelay).Progress;
        connection.fWr.Remove(sent); // is very likely to just set fWr.Len := 0
        if connection.fWr.Len <> 0 then
          break; // still some data in the output buffer - subscribe for writes
        sent := 0;
        res := DoAfterWrite('ProcessWrite', connection); // refill fWr
      until (paoWriteNoLoop in fOptions) or
            (res <> soContinue) or
            (connection.fWr.Len = 0);
      {$ifdef USE_WINIOCP}
      if res = soContinue then
        if not connection.IocpPrepareNextWrite(fIocpRecvSend) then
          res := soClose;
      {$else}
      if connection.fWr.Len = 0 then
      begin
        // no further ProcessWrite unless slot.fWr contains pending data
        fWrite.Unsubscribe(connection.fSocket, TPollSocketTag(connection));
        connection.ClearFlag(fSubWrite);
        if fDebugLog <> nil then
          fDebugLog.Add.Log(sllTrace, 'ProcessWrite Unsubscribe(sock=%,handle=%)=%',
           [pointer(connection.fSocket), connection.Handle], self);
      end;
      {$endif USE_WINIOCP}
    finally
      if res = soClose then // sending error or AfterWrite abort
        CloseConnection(connection, 'ProcessWrite')
      else
        connection.UnLock({writer=}true);
    end
    else
    begin
      // if already locked (unlikely) -> retry later
      if fDebugLog <> nil then
        DoLog('ProcessWrite: WaitLock failed % -> will retry later',
          [pointer(connection)]);
      {$ifdef USE_WINIOCP} // back to main IOCP queue, but no PrepareNextWrite
      fIocpRecvSend.Enqueue(connection.fIocpSub, wieSend, sent);
      // retry later without blocking any wieRecv notifications
      {$endif USE_WINIOCP}
    end;
  finally
    LockedDec32(@fProcessingWrite);
  end;
end;

function TPollAsyncSockets.DoAfterWrite(const caller: ShortString;
  connection: TPollAsyncConnection): TPollAsyncSocketOnReadWrite;
var
  relay: TAsyncConnectionRelay;
begin
  try
    if connection.HasFlagFast(fRelayWriting) and
       connection.ClearFlag(fRelayWriting) then
    begin
      result := soClose;
      relay := TAsyncConnection(connection).AcquireRelay;
      if relay <> nil then
        try
          if relay.SendDrained(TAsyncConnection(connection)) then
            result := soContinue;
        finally
          relay.Release;
        end;
      exit;
    end;
    result := connection.AfterWrite;
    case result of
      soContinue,
      soDone:
        ; // just send connection.fWr content
      soClose:
        begin
          if fDebugLog <> nil then
            fDebugLog.Add.Log(sllTrace, '% % closed by AfterWrite handle=%',
              [caller, pointer(connection.fSocket), connection.Handle], self);
          // keep drained storage for the existing connection instance GC
          if connection.fWr.Len <> 0 then
            connection.fWr.Clear;
        end;
      soWaitWrite:
        ObjArrayAdd(fWaitingWrite.Items, connection,
          fWaitingWrite.Safe, @fWaitingWrite.Count);
    end;
  except
    connection.fWr.Clear;
    result := soClose; // intercept any exception in AfterWrite overriden method
  end;
end;

procedure TPollAsyncSockets.ProcessWaitingWrite;
var
  queue: array of TPollAsyncConnection;
  connection: TPollAsyncConnection;
  res: TPollAsyncSocketOnReadWrite;
  i, n: PtrInt;
  {%H-}log: ISynLog;
begin
  if fWaitingWrite.Count = 0 then
    exit; // no connection in pending rfProgressiveStatic mode
  fDebugLog.EnterLocal(log, 'ProcessWaitingWrite %', [fWaitingWrite.Count], self);
  with fWaitingWrite do
  begin
    Safe.Lock;
    n := Count;
    Count := 0;
    pointer(queue) := pointer(Items); // no refcount
    pointer(Items) := nil;
    Safe.UnLock;
  end;
  for i := 0 to n - 1 do
  begin
    if fTerminated then
      exit;
    connection := queue[i];
    res := soClose;
    if not connection.IsClosed then
      if connection.WaitLock({writer=}true, 0) then
      try
        res := DoAfterWrite('ProcessWaitingWrite', connection);
        if (res = soContinue) and
           (connection.fWr.Len > 0) then // async sending of the new data
          SubscribeConnection('waitwrite', connection, pseWrite);
      finally
        if res = soClose then
          CloseConnection(connection, 'ProcessWaitingWrite')
        else
          connection.UnLock({writer=}true);
      end
      else // retry if locked (unlikely)
        ObjArrayAdd(fWaitingWrite.Items, connection,
          fWaitingWrite.Safe, @fWaitingWrite.Count);
  end;
end;


function ToText(so: TPollAsyncSocketOnReadWrite): PShortString;
begin
  result := GetEnumName(TypeInfo(TPollAsyncSocketOnReadWrite), ord(so));
end;


{ ******************** Client or Server Asynchronous Process }

{ TAsyncConnectionRelay }

constructor TAsyncConnectionRelay.Create;
var
  d: TAsyncRelayDirection;
begin
  inherited Create;
  fRefCount := 1; // initial creator reference
  // TRawByteStringBuffer.Reserve allocates exact capacity and resets Len
  // - both slots are regular managed class fields, not TLockedList raw memory
  for d := low(TAsyncRelayDirection) to high(TAsyncRelayDirection) do
    fSlot[d].Data.Reserve(ASYNC_RELAY_SLOT_SIZE);
end;

procedure TAsyncConnectionRelay.Retain;
begin
  InterlockedIncrement(fRefCount);
end;

procedure TAsyncConnectionRelay.Release;
begin
  if InterlockedDecrement(fRefCount) = 0 then
    Free;
end;

function TAsyncConnectionRelay.EndpointClosed(aConnection: TAsyncConnection): boolean;
begin
  Abort;
  result := aConnection.fOwner.QueueRelayWork(self, [arwClose]);
end;

const
  RELAY_READ_WORK: array[TAsyncRelayDirection] of TAsyncRelayWork =
    ([arwForwardRead], [arwReverseRead]);
  RELAY_WRITE_WORK: array[TAsyncRelayDirection] of TAsyncRelayWork =
    ([arwForwardWrite], [arwReverseWrite]);
  RELAY_ARM_WORK: array[TAsyncRelayDirection] of TAsyncRelayWork =
    ([arwForwardArm], [arwReverseArm]);

procedure TAsyncConnectionRelay.ProcessWork(aOwner: TAsyncConnections;
  aWork: TAsyncRelayWork);
begin
  if arwClose in aWork then
    Abort;
  if arwForwardRead in aWork then
    ReceivePending(aOwner, ardForward, true)
  else if arwForwardArm in aWork then
    ReceivePending(aOwner, ardForward, false);
  if arwReverseRead in aWork then
    ReceivePending(aOwner, ardReverse, true)
  else if arwReverseArm in aWork then
    ReceivePending(aOwner, ardReverse, false);
  if arwForwardWrite in aWork then
    SendPending(aOwner, ardForward);
  if arwReverseWrite in aWork then
    SendPending(aOwner, ardReverse);
  if Aborted or CanRelease then
    CloseEndpoints(aOwner);
end;

procedure TAsyncConnectionRelay.ReceivePending(aOwner: TAsyncConnections;
  aDirection: TAsyncRelayDirection; aReadReady: boolean);
var
  source: TAsyncConnection;
  sockets: TAsyncConnectionsSockets;
  work: TAsyncRelayWork;
  mode: TPollSocketsSubscribeMode;
  deferred: boolean;
  res: TNetResult;
  count: integer;
begin
  if Aborted then
    exit;
  if aReadReady then
    work := RELAY_READ_WORK[aDirection]
  else
    work := RELAY_ARM_WORK[aDirection];
  source := aOwner.TryLockRelayEndpoint(self, aDirection, work, deferred);
  if source = nil then
  begin
    if not deferred then
      Abort;
    exit;
  end;
  try
    sockets := aOwner.fSockets;
    if aReadReady then
    begin
      if not ReadSocket(aDirection, source, res, count) then
        exit; // credit is already held by a pending send
      if count <> 0 then
      begin
        // TAsyncConnection.Recv() already updates fBytesRecv, including TLS
        // accounting; only the poller-wide counters are updated here
        inc(sockets.fReadCount);
        inc(sockets.fReadBytes, count);
      end;
      case res of
        nrOk, nrClosed:
          begin
            if not Aborted and
               not aOwner.QueueRelayWork(self, RELAY_WRITE_WORK[aDirection]) then
              Abort;
            exit;
          end;
        nrRetry:
          ; // readiness consumed without copying bytes: arm again
      else
        Abort;
        exit;
      end;
    end
    else if source.fRd.Len <> 0 then
    begin
      count := ReadBuffered(aDirection, source.fRd.Buffer, source.fRd.Len);
      if count <> 0 then
      begin
        source.fRd.Remove(count);
        if not aOwner.QueueRelayWork(self, RELAY_WRITE_WORK[aDirection]) then
          Abort;
      end;
      exit;
    end;
    mode := psmReadOnce;
    {$ifdef USE_WINIOCP}
    if source.fIocpSub <> nil then
    {$else}
    if source.HasFlagFast(fSubRead) then
    {$endif USE_WINIOCP}
      mode := psmReadRearm;
    if not sockets.SetReadInterest('relay read', source, mode) then
      Abort;
  finally
    source.UnLock(false);
  end;
end;

procedure TAsyncConnectionRelay.CloseEndpoints(aOwner: TAsyncConnections);
var
  direction: TAsyncRelayDirection;
  endpoint: TAsyncConnection;
  connection: TPollAsyncConnection;
  deferred: boolean;
begin
  for direction := low(direction) to high(direction) do
  begin
    endpoint := aOwner.TryLockRelayEndpoint(self, direction, [arwClose], deferred);
    if endpoint <> nil then
      try
      // this thread already owns the endpoint's single execution lock
      connection := endpoint;
        aOwner.fSockets.CloseConnection(connection, 'relay');
      finally
        endpoint.UnLock(false);
      end;
  end;
end;

procedure TAsyncConnectionRelay.SendPending(aOwner: TAsyncConnections;
  aDirection: TAsyncRelayDirection);
var
  endpoint: TAsyncConnection;
  sockets: TAsyncConnectionsSockets;
  deferred, posted: boolean;
  data: pointer;
  count: integer;
  res: TNetResult;
begin
  if Aborted then
    exit;
  endpoint := aOwner.TryLockRelayEndpoint(self,
    TAsyncRelayDirection(1 - ord(aDirection)), RELAY_WRITE_WORK[aDirection],
    deferred);
  if endpoint = nil then
  begin
    if not deferred then
      Abort;
    exit;
  end;
  try
    if endpoint.IsClosed then
    begin
      Abort;
      exit;
    end;
    // the existing writer resumes this send on short writes or IOCP completion
    if endpoint.HasFlagFast(fRelayWriting) then
      exit;
    if endpoint.fWr.Len <> 0 then
    begin
      Abort;
      exit;
    end;
    count := WriteBegin(aDirection, data);
    if count <> 0 then
    begin
      posted := false;
      try
        // reserve never shrinks: append needs 32 bytes of extra capacity
        endpoint.fWr.Reserve(ASYNC_RELAY_SLOT_SIZE + 32);
        endpoint.fWr.Append(data, count);
        endpoint.SetFlag(fRelayWriting);
        sockets := aOwner.fSockets;
        posted := sockets.SubscribeConnection('relay write', endpoint, pseWrite);
      finally
        if not posted then
        begin
          endpoint.ClearFlag(fRelayWriting);
          endpoint.fWr.Reset;
          WriteEnd(aDirection, nrFatalError, 0);
        end;
      end;
    end
    else if FinBegin(aDirection) then
    begin
      res := nrFatalError;
      try
        res := endpoint.fSocket.ShutdownSend;
      finally
        FinEnd(aDirection, res);
      end;
    end;
  finally
    endpoint.UnLock(false);
  end;
end;

function TAsyncConnectionRelay.SendDrained(aConnection: TAsyncConnection): boolean;
var
  direction: TAsyncRelayDirection;
  count: integer;
begin
  // the destination is the opposite endpoint of this slot's byte flow
  direction := ardForward;
  if aConnection.Handle = fEndpoint[ardForward] then
    direction := ardReverse;
  fSafe.Lock;
  count := fSlot[direction].Data.Len - fSlot[direction].Offset;
  fSafe.UnLock;
  WriteEnd(direction, nrOk, count);
  result := not Aborted and
            aConnection.fOwner.QueueRelayWork(self, RELAY_ARM_WORK[direction]);
  if not result then
    Abort;
end;

function TAsyncConnectionRelay.ReadBegin(aDirection: TAsyncRelayDirection;
  out aData: pointer): integer;
begin
  result := 0;
  aData := nil;
  fSafe.Lock;
  try
    with fSlot[aDirection] do
      if not fAborted and
         (State = arsEmpty) then
      begin
        State := arsReading;
        aData := Data.Buffer;
        result := ASYNC_RELAY_SLOT_SIZE;
      end;
  finally
    fSafe.UnLock;
  end;
end;

procedure TAsyncConnectionRelay.ReadEnd(aDirection: TAsyncRelayDirection;
  aResult: TNetResult; aCount: integer);
begin
  fSafe.Lock;
  try
    with fSlot[aDirection] do
    begin
      if State <> arsReading then
      begin
        fAborted := true; // invalid completion; don't release another borrow
        exit;
      end;
      State := arsEmpty; // acknowledge the borrow, including on cancellation
      if fAborted then
        exit;
      case aResult of
        nrOk:
          if (aCount > 0) and
             (aCount <= ASYNC_RELAY_SLOT_SIZE) then
          begin
            Data.Len := aCount;
            Offset := 0;
            State := arsReady; // publish the immutable payload
          end
          else
            fAborted := true;
        nrRetry:
          if aCount > 0 then
            fAborted := true; // socket Recv() returned no bytes
        nrClosed:
          if aCount = 0 then
            State := arsEof // never infer FIN from nrClosed alone
          else
            fAborted := true;
      else
        fAborted := true;
      end;
    end;
  finally
    fSafe.UnLock;
  end;
end;

function TAsyncConnectionRelay.WriteBegin(aDirection: TAsyncRelayDirection;
  out aData: pointer): integer;
begin
  result := 0;
  aData := nil;
  fSafe.Lock;
  try
    with fSlot[aDirection] do
      if not fAborted and
         (State = arsReady) then
      begin
        State := arsWriting;
        aData := @PByteArray(Data.Buffer)[Offset];
        result := Data.Len - Offset;
      end;
  finally
    fSafe.UnLock;
  end;
end;

procedure TAsyncConnectionRelay.WriteEnd(aDirection: TAsyncRelayDirection;
  aResult: TNetResult; aSent: integer);
begin
  fSafe.Lock;
  try
    with fSlot[aDirection] do
    begin
      if State <> arsWriting then
      begin
        fAborted := true;
        exit;
      end;
      State := arsReady; // release the writer's borrow, retain any unsent bytes
      if not fAborted then
        if (aResult in [nrOk, nrRetry]) and
           (aSent >= 0) and
           (aSent <= Data.Len - Offset) and
           ((aSent <> 0) or
            (aResult = nrRetry)) then
          inc(Offset, aSent)
        else
          fAborted := true;
      if fAborted or
         (Offset = Data.Len) then
      begin
        Offset := 0;
        Data.Reset; // keep the allocated capacity and never move the suffix
        State := arsEmpty;
      end;
    end;
  finally
    fSafe.UnLock;
  end;
end;

function TAsyncConnectionRelay.FinBegin(aDirection: TAsyncRelayDirection): boolean;
begin
  fSafe.Lock;
  try
    with fSlot[aDirection] do
    begin
      result := not fAborted and
                (State = arsEof);
      if result then
        State := arsFinishing;
    end;
  finally
    fSafe.UnLock;
  end;
end;

procedure TAsyncConnectionRelay.FinEnd(aDirection: TAsyncRelayDirection;
  aResult: TNetResult);
begin
  fSafe.Lock;
  try
    with fSlot[aDirection] do
      if State <> arsFinishing then
        fAborted := true
      else
      begin
        State := arsFinished;
        if aResult <> nrOk then
          fAborted := true;
      end;
  finally
    fSafe.UnLock;
  end;
end;

function TAsyncConnectionRelay.ReadBuffered(aDirection: TAsyncRelayDirection;
  aData: pointer; aCount: PtrInt): integer;
var
  data: pointer;
begin
  result := 0;
  if (aData = nil) or
     (aCount <= 0) then
    exit;
  result := ReadBegin(aDirection, data);
  if result = 0 then
    exit;
  if aCount < result then
    result := aCount;
  MoveFast(aData^, data^, result);
  ReadEnd(aDirection, nrOk, result);
end;

function TAsyncConnectionRelay.ReadSocket(aDirection: TAsyncRelayDirection;
  aConnection: TAsyncConnection; out aResult: TNetResult; out aRead: integer): boolean;
var
  data: pointer;
  count: integer;
begin
  count := ReadBegin(aDirection, data);
  result := count <> 0;
  aRead := 0;
  aResult := nrRetry;
  if not result then
    exit;
  aResult := nrFatalError;
  try
    aResult := aConnection.Recv(data, count);
    if aResult = nrOk then
      aRead := count;
  finally
    ReadEnd(aDirection, aResult, count);
  end;
end;

function TAsyncConnectionRelay.WriteSocket(aDirection: TAsyncRelayDirection;
  aConnection: TAsyncConnection; aLimit: integer;
  out aResult: TNetResult; out aSent: integer): boolean;
var
  data: pointer;
  count: integer;
begin
  aSent := 0;
  aResult := nrRetry;
  result := false;
  if aLimit <= 0 then
    exit;
  count := WriteBegin(aDirection, data);
  if count <> 0 then
  begin
    result := true;
    count := MinPtrInt(count, aLimit);
    aResult := nrFatalError;
    try
      aResult := aConnection.Send(data, count);
      if aResult = nrOk then
        aSent := count;
    finally
      WriteEnd(aDirection, aResult, aSent);
    end;
  end
  else if FinBegin(aDirection) then
  begin
    result := true;
    aResult := nrFatalError;
    try
      // TLS relays are still rejected by AttachRelay(): INetTls has no
      // send-side close_notify operation for forwarding a half-close
      aResult := aConnection.fSocket.ShutdownSend;
    finally
      FinEnd(aDirection, aResult);
    end;
  end;
end;

procedure TAsyncConnectionRelay.Abort;
begin
  fSafe.Lock;
  fAborted := true;
  fSafe.UnLock;
end;

function TAsyncConnectionRelay.Aborted: boolean;
begin
  fSafe.Lock;
  result := fAborted;
  fSafe.UnLock;
end;

function TAsyncConnectionRelay.CanRelease: boolean;
const
  BORROWED = [arsReading, arsWriting, arsFinishing];
begin
  fSafe.Lock;
  if fAborted then
    result := not (fSlot[ardForward].State in BORROWED) and
              not (fSlot[ardReverse].State in BORROWED)
  else
    result := (fSlot[ardForward].State = arsFinished) and
              (fSlot[ardReverse].State = arsFinished);
  fSafe.UnLock;
end;


{ TAsyncConnection }

constructor TAsyncConnection.Create(aOwner: TAsyncConnections;
  const aRemoteIP: TNetAddr);
begin
  fOwner := aOwner;
  // inherited Create; use AfterCreate instead
  fFlags := (cardinal(1) shl ord(fWasActive));
  fRemoteIP4 := aRemoteIP.IP4;
  aRemoteIP.IP(fRemoteIP, RemoteIPLocalHostAsVoidInServers);
end;

destructor TAsyncConnection.Destroy;
begin
  DetachRelay;
  inherited Destroy;
end;

function TAsyncConnection.AttachRelay(aPeer: TAsyncConnection): boolean;
var
  relay: TAsyncConnectionRelay;
begin
  result := false;
  if (aPeer = nil) or
     (aPeer = self) or
     (fOwner = nil) or
     (aPeer.fOwner <> fOwner) or
     not (acoRelayWork in fOwner.fOptions) or
     (acoNoConnectionTrack in fOwner.fOptions) then
    exit;
  relay := TAsyncConnectionRelay.Create;
  try
    fOwner.fRelayWorkSafe.Lock;
    try
      if fOwner.Terminated or fOwner.fRelayWorkClosed or
         (fSocket = nil) or
         (aPeer.fSocket = nil) or
         (fHandle <= 0) or
         (aPeer.fHandle <= 0) or
         (not HasFlag(fRegistered) or
          not aPeer.HasFlag(fRegistered)) or
         HasAnyFlag([fClosed, fWriteWait, fSeparateWLock]) or
         aPeer.HasAnyFlag([fClosed, fWriteWait, fSeparateWLock]) or
         // TLS half-close/close_notify is not implemented by INetTls yet
         (fSecure <> nil) or
         (aPeer.fSecure <> nil) or
         (fWr.Len <> 0) or
         (aPeer.fWr.Len <> 0) or
         (fRelay <> nil) or
         (aPeer.fRelay <> nil) then
        exit;
      relay.fEndpoint[ardForward] := fHandle;
      relay.fEndpoint[ardReverse] := aPeer.fHandle;
      relay.fWorkOwner := fOwner;
      relay.Retain;
      relay.Retain;
      fRelay := relay;
      aPeer.fRelay := relay;
      SetFlag(fRelayUnlock);
      aPeer.SetFlag(fRelayUnlock);
      SetFlag(fRelayAttached);
      aPeer.SetFlag(fRelayAttached);
      result := true;
    finally
      fOwner.fRelayWorkSafe.UnLock;
    end;
  finally
    relay.Release; // hand off the creator reference
  end;
end;

function TAsyncConnection.StartRelay(aPeer: TAsyncConnection;
  aPeerDialed: boolean): boolean;
var
  relay: TAsyncConnectionRelay;
begin
  result := false;
  if (aPeer = nil) or
     (aPeerDialed and
      not aPeer.HasFlagFast(fFirstRead)) or
     {$ifdef USE_WINIOCP}
     (fIocpSub <> nil) or
     ((aPeer.fIocpSub <> nil) and
      not aPeerDialed) or
     {$else}
     HasAnyFlag([fSubRead, fSubWrite, fReadPending]) or
     aPeer.HasAnyFlag([fSubRead, fReadPending]) or
     (not aPeerDialed and aPeer.HasFlag(fSubWrite)) or
     {$endif USE_WINIOCP}
     not AttachRelay(aPeer) then
    exit;
  SetFlag(fRelayActive);
  aPeer.SetFlag(fRelayActive);
  relay := AcquireRelay;
  if relay <> nil then
    try
      result := fOwner.QueueRelayWork(relay, [arwForwardArm, arwReverseArm]);
    finally
      relay.Release;
    end;
  if not result then
  begin
    ClearFlag(fRelayActive);
    aPeer.ClearFlag(fRelayActive);
    DetachRelay;
    aPeer.DetachRelay;
    ClearFlag(fRelayUnlock);
    aPeer.ClearFlag(fRelayUnlock);
  end;
end;

function TAsyncConnection.QueueRelayRead(events: TPollSocketEvents): boolean;
var
  relay: TAsyncConnectionRelay;
  direction: TAsyncRelayDirection;
begin
  if pseError in events then
  begin
    result := QueueRelayClose;
    exit;
  end;
  result := false;
  relay := AcquireRelay;
  if relay <> nil then
    try
      direction := ardForward;
      if fHandle = relay.fEndpoint[ardReverse] then
        direction := ardReverse;
      result := fOwner.QueueRelayWork(relay, RELAY_READ_WORK[direction]);
      if not result then
        relay.Abort;
    finally
      relay.Release;
    end;
end;

function TAsyncConnection.QueueRelayClose: boolean;
var
  relay: TAsyncConnectionRelay;
begin
  result := false;
  relay := AcquireRelay;
  if relay <> nil then
    try
      result := relay.EndpointClosed(self);
    finally
      relay.Release;
    end;
end;

function TAsyncConnection.AcquireRelay: TAsyncConnectionRelay;
begin
  result := nil;
  if (fOwner = nil) or
     not (acoRelayWork in fOwner.fOptions) then
    exit;
  fOwner.fRelayWorkSafe.Lock;
  result := fRelay;
  if result <> nil then
    result.Retain;
  fOwner.fRelayWorkSafe.UnLock;
end;

procedure TAsyncConnection.DetachRelay(NotifyPair: boolean);
var
  relay: TAsyncConnectionRelay;
  active: boolean;
begin
  if (fOwner = nil) or
     not (acoRelayWork in fOwner.fOptions) then
    exit;
  fOwner.fRelayWorkSafe.Lock;
  relay := fRelay;
  active := false;
  if relay <> nil then
  begin
    fRelay := nil;
    fRelayOnUnlock := [];
    active := ClearFlag(fRelayActive);
    ClearFlag(fHttpExchange);
    ClearFlag(fRelayAttached); // native writes are allowed again after detach
  end;
  fOwner.fRelayWorkSafe.UnLock;
  if relay <> nil then
    try
      if NotifyPair then
        if active then
          relay.EndpointClosed(self)
        else
          relay.Abort;
    finally
      relay.Release;
    end;
end;

procedure TAsyncConnection.UnlockRelay;
var
  owner: TAsyncConnections;
  relay: TAsyncConnectionRelay;
  work: TAsyncRelayWork;
  wake: boolean;
begin
  owner := fOwner;
  relay := nil;
  wake := false;
  owner.fRelayWorkSafe.Lock;
  try
    fRWSafe[0].UnLock;
    if not fRWSafe[0].IsLocked then
    begin
      if fRelayOnUnlock <> [] then
      begin
        work := fRelayOnUnlock;
        fRelayOnUnlock := [];
        relay := fRelay;
        relay.Retain;
      end;
      if ClearFlag(fHttpResumeOnUnlock) then
        wake := owner.QueueHttpResumeLocked(self);
    end;
  finally
    owner.fRelayWorkSafe.UnLock;
  end;
  if wake then
    owner.WakeupHttpResume;
  if relay <> nil then
    try
      if not owner.QueueRelayWork(relay, work) then
        relay.Abort;
    finally
      relay.Release;
    end;
end;

procedure TAsyncConnection.DeferHttpRead(events: TPollSocketEvents);
var
  owner: TAsyncConnections;
  relay: TAsyncConnectionRelay;
  wake: boolean;
begin
  // called only for a post-exchange HTTP frontend, after a failed TryLock:
  // the actual notification has been consumed - transfer its ownership either
  // to the current pair or to the next reader, never post a second IOCP read
  owner := fOwner;
  relay := nil;
  wake := false;
  owner.fRelayWorkSafe.Lock;
  try
    if HasFlagFast(fRelayActive) then
    begin
      relay := fRelay;
      if relay <> nil then
        relay.Retain;
    end
    else if not IsClosed and ClearFlag(fHttpReadArmed) then
    begin
      SetFlag(fHttpResumeRead);
      if fRWSafe[0].IsLocked then
        SetFlag(fHttpResumeOnUnlock)
      else
        wake := owner.QueueHttpResumeLocked(self);
    end;
  finally
    owner.fRelayWorkSafe.UnLock;
  end;
  if wake then
    owner.WakeupHttpResume;
  if relay <> nil then
    try
      if pseError in events then
        relay.EndpointClosed(self)
      else if not owner.QueueRelayWork(relay, [arwForwardRead]) then
        relay.Abort;
    finally
      relay.Release;
    end;
end;

procedure TAsyncConnection.Recycle(const aRemoteIP: TNetAddr);
begin
  DetachRelay;
  fFlags := (cardinal(1) shl ord(fWasActive)) or
            (cardinal(1) shl ord(fFromGC));
  fRd.Reset;
  fWr.Reset;
  fRWSafe[0].Init;
  fRWSafe[1].Init;
  fSecure := nil;
  fTlsDeadline := 0;
  fTlsHostIndex := 0;
  fTlsServerName := '';
  fLastOperation := 0;
  {$ifdef USE_WINIOCP}
  fIocpSub := nil;
  {$endif USE_WINIOCP}
  fRemoteIP4 := aRemoteIP.IP4;
  aRemoteIP.IP(fRemoteIP, RemoteIPLocalHostAsVoidInServers);
end;

function TAsyncConnection.EnableResume: boolean;
begin
  result := false;
  if IsClosed or fOwner.Terminated or
     (acoNoConnectionTrack in fOwner.fOptions) or
     HasAnyFlag([fSeparateWLock, fRelayActive]) then
    exit;
  // set while owning the endpoint lock, before a peer may notify us
  SetFlag(fRelayUnlock);
  if not HasFlagFast(fRegistered) then
    fOwner.ConnectionAdd(self);
  result := true;
end;

function TAsyncConnection.ProcessResume(Sender: TSynThread): boolean;
begin
  result := true; // no continuation by default
end;

function TAsyncConnection.OnLastOperationIdle(nowsec: TAsyncConnectionSec): boolean;
begin
  result := false; // nothing happened
end;


{ TAsyncConnectionsSockets }

function TAsyncConnectionsSockets.Stop(connection: TPollAsyncConnection;
  const caller: ShortString): boolean;
var
  tlsPending: boolean;
begin
  tlsPending := (connection <> nil) and connection.HasFlagFast(fTlsPending);
  try
    result := inherited Stop(connection, caller);
    if result and
       tlsPending and
       (acoAuditLog in fOwner.fOptions) then
      if caller = 'TLS accept timeout' then
        fOwner.DoAuditLog('AfterAccept conn=% check=tls result=timeout',
          [connection.fHandle], connection)
      else
        fOwner.DoAuditLog('AfterAccept conn=% check=tls result=fail reason=%',
          [connection.fHandle, caller], connection);
  finally
    if (connection <> nil) and
       (connection.fSocket = nil) then
    begin
      if connection.HasFlagFast(fRelayDial) then
        TAsyncRelayDialConnection(connection).CloseFrontend;
      if connection is THttpAsyncServerConnection then
        THttpAsyncServerConnection(connection).DropProxyIdle;
      TAsyncConnection(connection).DetachRelay;
    end;
  end;
end;

procedure TAsyncConnectionsSockets.OnClosed(connection: TPollAsyncConnection);
begin
  if connection.IsDangling then
    exit;
  // caller did call Stop() before calling OnClose (socket=0)
  {if acoVerboseLog in fOwner.fOptions then
    fOwner.DoLog(sllTrace, 'OnClose %', [connection], self);}
  // unregister from fOwner list and do connection.Free
  fOwner.EndConnection(connection as TAsyncConnection);
end;

function TAsyncConnectionsSockets.OnError(connection: TPollAsyncConnection;
  events: TPollSocketEvents): boolean;
var
  err: ShortString;
begin
  GetSetNameShort(TypeInfo(TPollSocketEvents), events, err);
  fOwner.DoLog(sllDebug, 'OnError% events=[%] -> free socket and instance',
    [connection, err], self);
  result := acoOnErrorContinue in fOwner.Options; // false=close by default
end;

function TAsyncConnectionsSockets.Write(connection: TPollAsyncConnection;
  data: pointer; datalen: integer; timeout: integer): boolean;
begin
  if fOwner.Options * [acoVerboseLog, acoNoLogWrite] = [acoVerboseLog] then
    fOwner.fLogClass.Add.LogEscape(sllTrace, 'Write', [], data, datalen, connection);
  result := inherited Write(connection, data, datalen, timeout);
end;

function TAsyncConnectionsSockets.WriteNoClose(connection: TPollAsyncConnection;
  data: pointer; datalen: integer; timeout: integer): boolean;
begin
  if fOwner.options * [acoVerboseLog, acoNoLogWrite] = [acoVerboseLog] then
    fOwner.fLogClass.Add.LogEscape(sllTrace, 'Write', [], data, datalen, connection);
  result := WriteCore(connection, data, datalen, timeout, false);
end;

function TAsyncConnectionsSockets.GetTotal: integer;
begin
  result := fOwner.fLastHandle; // handles are a plain integer sequence
end;

procedure TAsyncConnectionsSockets.RegisterConnection(connection: TPollAsyncConnection);
begin
  fOwner.ConnectionAdd(TAsyncConnection(connection));
end;

function TAsyncConnectionsSockets.SubscribeClientRead(
  connection: TPollAsyncConnection): boolean;
begin
  result := SubscribeConnection('client', connection, pseRead);
  {$ifndef USE_WINIOCP}
  if result and
     (fOwner.fThreadReadPoll <> nil) then
    fOwner.fThreadReadPoll.fEvent.SetEvent;
  {$endif USE_WINIOCP}
end;


{ TAsyncConnectionsThread }

constructor TAsyncConnectionsThread.Create(aOwner: TAsyncConnections;
  aProcess: TAsyncConnectionsThreadProcess; aIndex: integer);
begin
  fOwner := aOwner;
  fProcess := aProcess;
  fIndex := aIndex;
  {$ifndef USE_WINIOCP}
  fEvent := TSynEvent.Create;
  {$endif USE_WINIOCP}
  fOnThreadTerminate := fOwner.fOnThreadTerminate;
  inherited Create({suspended=}false, fOwner.fOnThreadStart,
    fOwner.fOnThreadTerminate, fOwner.fLogClass, FormatUtf8('R%:%',
    [fIndex, SplitRight(fOwner.fProcessName, '=')]));
end;

destructor TAsyncConnectionsThread.Destroy;
begin
  inherited Destroy;
  {$ifndef USE_WINIOCP}
  fEvent.Free;
  {$endif USE_WINIOCP}
  FreeAndNil(fCustomObject);
end;

{$ifndef USE_WINIOCP}

procedure TAsyncConnections.ThreadPollingWakeupOne; // here for inlining
begin
  // wake up one thread after accept() on idle server or on slow REST process
  if acoThreadSmooting in fOptions then
    fThreadPollingLastWakeUpTix := mormot.core.os.GetTickCount64; // 16ms / 4ms
  LockedExc32(fWakeupOne, 1, 0); // notify (idempotent if already notified)
  // always try to do the wakeup ourselves, even if fWakeupOne was already
  // set: a previous notification may have been left pending by a caller
  // which failed its TryLock, and a TryLock is cheap - otherwise a stuck
  // fWakeupOne=1 would silently disable any further accept() wakeup
  if fWakeupSafe.TryLock then
    ThreadPollingWakeupLocked; // only a single thread does the wakeup
end;

procedure TAsyncConnections.ThreadPollingWakeupEvents(Events: integer);
begin
  // after poll/epoll pending events
  if acoThreadSmooting in fOptions then
  begin
    fThreadPollingLastWakeUpTix := mormot.core.os.GetTickCount64; // 16ms / 4ms
    LockedAdd32(fWakeupEvents, Events); // up to ThreadPollingWakeupLoad events
  end
  else
    LockedAdd32(fWakeupOne, Events); // default/legacy is one thread per event
  if fWakeupSafe.TryLock then
    ThreadPollingWakeupLocked;
end;

function TAsyncConnectionsThread.GetNextRead(
  out notif: TPollSocketResult): boolean;
begin
  result := false;
  if Terminated or
     not fOwner.fSockets.fRead.GetOnePending(notif, fProcessName) then
    exit;
  result := true;
  if (acoThreadSmooting in fOwner.Options) and
     (fThreadPollingLastWakeUpTix <> fOwner.fThreadPollingLastWakeUpTix) and
     not (wuFromSlowProcess in fWakeUp) then
  begin
    // ProcessRead() did take some time: wake up another thread
    // - slow down a little bit the wrk RPS
    // - but seems to reduce the wrk max latency
    include(fWakeUp, wuFromSlowProcess); // do it once per Execute loop
    fOwner.ThreadPollingWakeupOne;       // one thread is enough
  end;
end;

{$endif USE_WINIOCP}

procedure TAsyncConnectionsThread.DoExecute;
var
  {$ifdef USE_WINIOCP}
  e: TWinIocpEvent;
  sub: PWinIocpSubscription;
  bytes: cardinal;
  wakeup: boolean;
  {$else}
  new, ms, waitms: integer;
  resumed: boolean;
  read: TPollReadSockets; // cleaner code
  {$endif USE_WINIOCP}
  notif: TPollSocketResult;
begin
  try
    fExecuteState := esRunning;
    // implement parallel client connections for TAsyncClient
    while not Terminated and
          (fOwner.fThreadClients.Count > 0) and
          (InterlockedDecrement(fOwner.fThreadClients.Count) >= 0) do
      fOwner.ThreadClientsConnect;
    {$ifdef USE_WINIOCP} // TWinIocp needs only atpReadPending threads
    while not Terminated and
          (fOwner.fSockets <> nil) and
          (fOwner.fSockets.fIocpRecvSend <> nil) do
    begin
      sub := fOwner.fSockets.fIocpRecvSend.GetNext(INFINITE, e, bytes, @wakeup);
      if sub = nil then
      begin
        if not wakeup then
          break; // Terminated
        fOwner.ProcessHttpResume(self); // distinct control wake, not socket I/O
        continue;
      end;
      try
        case e of
          wieRecv:
            begin
              if (sub^.Tag <> 0) and
                 not TPollAsyncConnection(sub^.Tag).HasAnyFlag([
                   fRelayActive, fHttpReadOnce, fTlsPending]) then
                TPollAsyncConnection(sub^.Tag).BeforeProcessRead;
              SetRes(notif, sub^.Tag, [pseRead]);
              fOwner.fSockets.ProcessRead(self, notif, sub);
            end;
          wieCustom1: // TLS write readiness from the accept owner, not WSASend
            begin
              SetRes(notif, sub^.Tag, [pseWrite]);
              fOwner.fSockets.ProcessRead(self, notif, sub);
            end;
          wieSend:
            if acoWriteDirect in fOwner.fOptions then
            begin
              // use this thread of the poll to try to lock and send with no delay
              SetRes(notif, sub^.Tag, [pseWrite]);
              fOwner.fSockets.ProcessWrite(notif, bytes, {waitms=}0);
            end
            else
              // writes are done in the single (and main) fOwner.Execute thread
              // -> just relay this event to the IOCP queue handling acceptex()
              // process, i.e. TAsyncServer.DoExecute
              fOwner.fIocpAccept.Enqueue(sub, e, bytes);
          wieConnect: // from THttpAsyncClientConnections.StartRequest
            begin
              SetRes(notif, sub^.Tag, [pseWrite]);
              fOwner.fSockets.ProcessWrite(notif, {sent=}0, {waitms=}0);
            end;
        end;
      finally
        fOwner.fSockets.fIocpRecvSend.FinishNext(sub);
      end;
    end;
    {$else}
    // compute the best delay depending on the socket layer
    ms := 1000; // epoll is asynchronous
    case fProcess of
      atpReadSingle:
        if fOwner.fSocketsEpoll then
          ms := 100; // for quick shutdown
      atpReadPoll:
        if not fOwner.fSocketsEpoll then
          ms := 10; // let WaitForModified(ms) quickly react to subscriptions
    end;
    // main TAsyncConnections read/write process
    while not Terminated and
          (fOwner.fSockets <> nil) do
    begin
      read := fOwner.fSockets.fRead;
      if read = nil then
        break;
      waitms := ms;
      if fProcess in [atpReadSingle, atpReadPoll] then
      begin
        fOwner.CheckTlsTimeouts;
        // do not defer short configured TLS deadlines behind a long idle poll
        if fOwner.fSockets.fTlsPendingCount <> 0 then
          waitms := MinPtrInt(ms, 100);
      end;
      case fProcess of
        atpReadSingle:
          // a single thread to rule them all: polling, reading and processing
          begin
            if fOwner.ProcessHttpResume(self) then
              resumed := read.GetOne(0, fProcessName, notif)
            else
              resumed := read.GetOne(waitms, fProcessName, notif);
            if resumed then
              fOwner.fSockets.ProcessRead(self, notif);
          end;
        atpReadPoll:
          // main thread will just fill pending events from socket polls
          // (no process because a faulty service would delay all reading)
          begin
            new := read.PollForPendingEvents(waitms);
            if Terminated then
              break;
            fEvent.ResetEvent;
            if new <> 0 then
              fOwner.ThreadPollingWakeupEvents(new) // distribute those events
            else if (read.fPending.Count <> 0) or
                    (fOwner.fHttpResumeCount <> 0) then
              fOwner.ThreadPollingWakeupOne; // scale up by waking a new thread
            // wait for the sub-threads to wake up this one
            if Terminated then
              break;
            if not (acoRelayWork in fOwner.fOptions) and
               (fOwner.fSockets.fTlsPendingCount = 0) and
               (read.fPending.Count = 0) and
               (read.SubscribeCount = 0) and
               (read.Count = 0) then
              // wait for the next accept; relay owners stay on the poller's
              // wake channel, which also handles the first one-shot read
              fEvent.WaitForEver
            else
              // always release current thread to avoid CPU burning
              // (any condition makes stability and performance worse)
              fEvent.WaitFor(1);
          end;
        atpReadPending:
          // secondary threads wait, then read and process pending events
          begin
            // atomically switch from queue consumer to idle worker
            fEvent.ResetEvent;
            if read.fPendingSafe.TryLock then
              if (read.fPending.Count = 0) and
                 (fOwner.fHttpResumeCount = 0) then
              begin
                include(fWakeUp, wuPossible); // set before WaitForEver
                read.fPendingSafe.UnLock;
                // ResetEvent may have cleared the shutdown signal
                if not Terminated then
                  fEvent.WaitForEver;
              end
              else
                read.fPendingSafe.UnLock;
            if Terminated then
              break;
            LockedInc32(@fOwner.fThreadPollingAwakeCount);
            exclude(fWakeUp, wuFromSlowProcess);
            while not Terminated do
            begin
              resumed := fOwner.ProcessHttpResume(self);
              if GetNextRead(notif) then
                fOwner.fSockets.ProcessRead(self, notif)
              else if not resumed then
                break;
            end;
            fThreadPollingLastWakeUpTix := 0; // will now need to wakeup
            LockedDec32(@fOwner.fThreadPollingAwakeCount);
            fOwner.fThreadReadPoll.fEvent.SetEvent; // atpReadPoll lock above
          end;
      else
        EAsyncConnections.RaiseUtf8('%.Execute: unexpected fProcess=%',
          [self, ord(fProcess)]);
      end;
    end;
    {$endif USE_WINIOCP}
    fOwner.DoLog(sllInfo, 'Execute: done %', [fProcessName], self);
  except
    on E: Exception do
      if fOwner <> nil then
        fOwner.DoLog(sllWarning, 'Execute raised a % -> terminate % thread %',
          [PClass(E)^, fOwner.fConnectionClass, fProcessName], self);
  end;
  fExecuteState := esFinished;
end;


{ TAsyncConnections }

constructor TAsyncConnections.Create(const OnStart, OnStop: TOnNotifyThread;
  aConnectionClass: TAsyncConnectionClass; const ProcessName: RawUtf8;
  aLog: TSynLogClass; aOptions: TAsyncConnectionsOptions; aThreadPoolCount: integer);
var
  i: PtrInt;
  tix32: cardinal;
  opt: TPollAsyncSocketsOptions;
  {%H-}log: ISynLog;
begin
  fStartAfterConstruction := not (acoCreateSuspended in aOptions);
  exclude(aOptions, acoCreateSuspended); // should not appear any more
  aLog.EnterLocal(log, 'Create(%,%,%)',
    [aConnectionClass, ProcessName, aThreadPoolCount], self);
  // setup connection class
  if (aConnectionClass = TAsyncConnection) or
     (aConnectionClass = nil) then
    EAsyncConnections.RaiseUtf8('Unexpected %.Create(%)',
      [self, aConnectionClass]);
  fConnectionClass := aConnectionClass;
  // setup thread pool parameters
  if aThreadPoolCount <= 0 then
    aThreadPoolCount := 1;
  ThreadCountAdjust(aThreadPoolCount); // e.g. WinARM PRISM
  {$ifndef USE_WINIOCP}
  fThreadPollingWakeupLoad := (cardinal(aThreadPoolCount) div CpuThreads) * 8;
  if fThreadPollingWakeupLoad < 4 then
    fThreadPollingWakeupLoad := 4; // below 4, this algorithm seems pointless
  {$endif USE_WINIOCP}
  // setup internal variables
  fLastOperationReleaseMemorySeconds := 60;
  fLastOperationMS := mormot.core.os.GetTickCount64;
  fLastOperationSec := Qword(fLastOperationMS) div 1000; // ASAP
  fKeepConnectionInstanceMS := 100;
  SetLength(fGC1.Items, 512);
  SetLength(fGC2.Items, 512);
  // setup associated event-driven sockets polling
  opt := [];
  if acoRelayWork in aOptions then
    include(opt, paoRelayWork);
  if acoWritePollOnly in aOptions then
    include(opt, paoWritePollOnly);
  if acoWriteNoLoop in aOptions then
    include(opt, paoWriteNoLoop);
  {$ifndef USE_WINIOCP}
  if (acoWriteDirect in aOptions) and
     (aThreadPoolCount > 1) then // needs atpReadPoll to notify pending reads
    include(opt, paoWriteDirect);
  {$endif USE_WINIOCP}
  fSockets := TAsyncConnectionsSockets.Create(opt, aThreadPoolCount);
  fSockets.fOwner := self;
  fSockets.OnStart := ProcessClientStart;
  // setup logs
  if acoVerboseLog in aOptions then
    if (aLog = nil) or
       not (sllTrace in aLog.Family.Level) then
      exclude(aOptions, acoVerboseLog); // no need to check verbose
  if acoAuditLog in aOptions then
    if (aLog = nil) or
       not (sllUserAuth in aLog.Family.Level) then
      exclude(aOptions, acoAuditLog);
  if Assigned(aLog) and
     (acoDebugReadWriteLog in aOptions) then
  begin
    fSockets.fDebugLog := aLog;
  {$ifdef USE_WINIOCP}
    fSockets.fIocpRecvSend.OnLog := aLog.DoLog;
  end;
  {$else}
    fSockets.fRead.OnLog := aLog.DoLog;
    fSockets.fWrite.OnLog := aLog.DoLog;
  end;
  fSockets.fWrite.OnGetOneIdle := ProcessIdleTix;
  {$endif USE_WINIOCP}
  // prepare this main thread: fThreads[] requires proper fOwner.OnStart/OnStop
  fOptions := aOptions;
  inherited Create({suspended=}true, OnStart, OnStop, aLog, ProcessName);
  // initiate the read/receive thread(s)
  fThreadPoolCount := aThreadPoolCount;
  SetLength(fThreads, fThreadPoolCount);
  {$ifdef USE_WINIOCP}
  for i := 0 to aThreadPoolCount - 1 do
    fThreads[i] := TAsyncConnectionsThread.Create(self, atpReadPending, i);
  // prepare an IOCP queue only for wieAccept of fServer.Sock
  fIocpAccept := TWinIocp.Create({processing=}1);
  fIocpAccept.OnLog := fSockets.fIocpRecvSend.OnLog;
  {$else}
  fSocketsEpoll := fSockets.fRead.PollClass.FollowEpoll;
  if aThreadPoolCount = 1 then
    fThreads[0] := TAsyncConnectionsThread.Create(self, atpReadSingle, 0)
  else
  begin
    fThreadReadPoll := TAsyncConnectionsThread.Create(self, atpReadPoll, 0);
    fThreads[0] := fThreadReadPoll;
    for i := 1 to aThreadPoolCount - 1 do
      fThreads[i] := TAsyncConnectionsThread.Create(self, atpReadPending, i);
  end;
  {$endif USE_WINIOCP}
  // wait for all threads to be started
  tix32 := GetTickSec + 7;
  repeat
     if AllThreadsStarted then
       break;
     SleepHiRes(1);
  until GetTickSec > tix32;
  // setup custom threads affinity
  if acoThreadCpuAffinity in aOptions then
    SetServerThreadsAffinityPerCpu(log, TThreadDynArray(fThreads))
  else if acoThreadSocketAffinity in aOptions then
    SetServerThreadsAffinityPerSocket(log, TThreadDynArray(fThreads));
  if Assigned(log) then
    log.Log(sllTrace, 'Create: started % threads', [fThreadPoolCount + 1], self);
end;

function TAsyncConnections.AllThreadsStarted: boolean;
var
  i: PtrInt;
begin
  result := false;
  for i := 0 to high(fThreads) do
    if fThreads[i].fExecuteState = esNotStarted then
      exit;
  result := true;
end;

{.$define GCVERBOSE} // help debugging

procedure TAsyncConnections.AddGC(aConnection: TPollAsyncConnection;
  const aContext: ShortString; aUnregister: boolean);
begin
  if (aConnection = nil) or // no Terminated check here to avoid leaks
     aConnection.SetFlag(fInGC) then // atomic claim: queue at most once
    exit;
  // for acoNoConnectionTrack, only the GC owner releases the count
  // and only if ConnectionNew had actually registered this instance
  if aUnregister then
    if aConnection.ClearFlag(fRegistered) then
      LockedDec32(@fConnectionCount); // before publication to GC
  {$ifdef GCVERBOSE}
  if Assigned(fLogClass) then
    fLogClass.Add.Log(sllTrace, 'AddGC %', [aContext], aConnection);
  {$endif GCVERBOSE}
  (aConnection as TAsyncConnection).fLastOperation := fLastOperationMS; // in ms
  with fSockets.fWaitingWrite do
    if Count <> 0 then
      PtrArrayDelete(Items, aConnection, Safe, @Count);
  ObjArrayAdd(fGC1.Items, aConnection, fGC1.Safe, @fGC1.Count); // to 1st gen
end;

function OneGC(var gen, dst: TPollAsyncConnections; lastms, delayms: cardinal;
  recycled: TClass = nil; tofree: PPollAsyncConnections = nil): PtrInt;
var
  c: PAsyncConnection;
  p: PPollAsyncConnections;
  ms, n: cardinal;
  d: PtrInt;
begin
  result := 0;
  n := gen.Count;
  if n = 0 then
    exit;
  if delayms < 50 then
    delayms := 50; // bare minimum for GC#1
  c := pointer(gen.Items);
  repeat
    ms := c^.fLastOperation;
    if ms > lastms then
    begin
      // 32-bit (49 days) rollover, or timestamp newer than our lastms snapshot
      c^.fLastOperation := lastms;
      ms := lastms;
    end;
    if lastms - ms >= delayms then
    begin
      // move to next generation list after timeout
      p := @dst;
      if (tofree <> nil) and
         (PClass(c^)^ <> recycled) then
        p := tofree; // never recycled by ConnectionCreate(): no need to keep it
      d := p^.Count;
      if d = length(p^.Items) then
        SetLength(p^.Items, NextGrow(d));
      p^.Items[d] := c^;
      p^.Count := d + 1;
    end
    else
    begin
      gen.Items[result] := c^; // keep
      inc(result);
    end;
    inc(c);
    dec(n);
  until n = 0;
  gen.Count := result; // don't resize gen.Items[] to avoid realloc
end;

procedure TAsyncConnections.DoGC;
var
  tofree: TPollAsyncConnections;
  n1, n2, h, tix1, tix2: integer;
  lastms: cardinal;
begin
  // refresh ticks markers
  tix1 := fLastOperationMS shr 5; // ProcessIdleTix() to call every 32 ms
  tix2 := tix1 shr 5;             // check GC#2 only every second
  lastms := fLastOperationMS;     // to force 32-bit unsigned value
  tofree.Count := 0;
  n2 := -1; // GC#2 not checked
  // retrieve the connection instances to be released
  if fGC2.Safe.TryLock then
  try
    n1 := 0;
    if fGC1.Count <> 0 then
      if fGC1.Safe.TryLock then
        // if we reached here, both GC#1 and GC#2 have been acquired
        try
          // keep just-closed-connections in GC#1 list for 100 ms by default
          // - other classes (e.g. from THttpAsyncConnections.StartClient)
          // are never recycled by ConnectionCreate(): release them now
          n1 := OneGC(fGC1, fGC2, lastms, fKeepConnectionInstanceMS,
            fConnectionClass, @tofree);
        finally
          fGC1.Safe.UnLock;
        end
      else
        exit; // won't block and retry if another thread is accessing GC#1
    fGCTix1 := tix1;
    if (fGCTix2 <> tix2) and
       (fGC2.Count <> 0) then
    begin
      fGCTix2 := tix2;
      // keep instances 10 seconds in GC#2 until no pending accept() needs them
      n2 := OneGC(fGC2, tofree, lastms, 10000);
    end;
  finally
    fGC2.Safe.UnLock;
  end
  else
    exit; // won't block if another thread is accessing GC#2
  // notify the result of GC#1 and GC#2 collection
  if n2 >= 0 then
  begin
    h := n1 xor (n2 shl 16); // compute the current state of both GC
    if (h <> fGCLast) or
       (tofree.Count <> 0) then
    begin
      fGCLast := h;
      if Assigned(fLogClass) then
        fLogClass.Add.Log(sllTrace, 'DoGC #1=% #2=% free=% client=%',
          [n1, n2, tofree.Count, fSockets.Count], self);
    end;
  end;
  // actually release the deprecated connection instances
  if tofree.Count <> 0 then
    FreeGC(tofree);
end;

procedure TAsyncConnections.FreeGC(var conn: TPollAsyncConnections);
var
  i: PtrInt;
  c: TPollAsyncConnection;
begin
  c := nil; // make compiler happy
  i := conn.Count - 1;
  while i >= 0 do // don't use ObjArrayClear() to have verbose debug logging
    try
      while i >= 0 do
      begin
        c := conn.Items[i];
        {$ifdef GCVERBOSE}
        if Assigned(fLogClass) then
          fLogClass.Add.Log(sllTrace, 'DoGC #% %', [i, pointer(c)], self);
        {$endif GCVERBOSE}
        c.Free;
        dec(i);
      end;
    except
      on E: Exception do
      begin
        if Assigned(fLogClass) then
          fLogClass.Add.Log(sllWarning, 'FreeGC: %.Free failed as %',
            [pointer(c), PClass(E)^], self);
        dec(i); // just ignore this entry
      end;
    end;
  conn.Count := 0;
  conn.Items := nil;
end;

function TAsyncConnections.QueueRelayWork(relay: TAsyncConnectionRelay;
  work: TAsyncRelayWork): boolean;
var
  wake: boolean;
begin
  result := false;
  if (self = nil) or
     (relay = nil) or
     (work = []) or
     not (acoRelayWork in fOptions) then
    exit;
  fRelayWorkSafe.Lock;
  try
    if Terminated or fRelayWorkClosed then
      exit;
    relay.fSafe.Lock;
    try
      if (relay.fWorkOwner <> nil) and
         (relay.fWorkOwner <> self) then
        exit;
      relay.fWork := relay.fWork + work;
      if relay.fWorkQueued then
      begin
        result := true;
        exit;
      end;
      wake := fRelayWorkHead = nil;
      relay.Retain; // the queue owns this reference until dispatch or shutdown
      relay.fWorkQueued := true;
      relay.fWorkNext := nil;
      relay.fWorkOwner := self;
      if fRelayWorkTail = nil then
        fRelayWorkHead := relay
      else
        fRelayWorkTail.fWorkNext := relay;
      fRelayWorkTail := relay;
      result := true;
    finally
      relay.fSafe.UnLock;
    end;
    if wake and
       not WakeupRelayWork then
    begin
      // the writer cannot pop while the queue lock is held
      fRelayWorkHead := nil;
      fRelayWorkTail := nil;
      relay.fSafe.Lock;
      relay.fWork := [];
      relay.fWorkQueued := false;
      relay.fWorkNext := nil;
      relay.fSafe.UnLock;
      relay.Release;
      result := false;
    end;
  finally
    fRelayWorkSafe.UnLock;
  end;
end;

function TAsyncConnections.TryLockRelayEndpoint(relay: TAsyncConnectionRelay;
  endpoint: TAsyncRelayDirection; work: TAsyncRelayWork;
  out deferred: boolean): TAsyncConnection;
var
  conn: TAsyncConnection;
begin
  result := nil;
  deferred := false;
  if (relay = nil) or
     (relay.fWorkOwner <> self) or
     Terminated then
    exit;
  fConnectionLock.ReadOnlyLock;
  try
    conn := LockedConnectionSearch(relay.fEndpoint[endpoint]);
    if conn = nil then
      exit;
    // Unlock takes this same lock before releasing the endpoint, so it
    // cannot miss a waiter installed after a failed TryLock
    fRelayWorkSafe.Lock;
    try
      if fRelayWorkClosed or
         (conn.fRelay <> relay) then
        exit;
      if conn.TryLock(false) then
        result := conn
      else if (work <> []) and
              not conn.IsClosed then
      begin
        conn.fRelayOnUnlock := conn.fRelayOnUnlock + work;
        deferred := true;
      end;
    finally
      fRelayWorkSafe.UnLock;
    end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
end;

function TAsyncConnections.WakeupRelayWork: boolean;
begin
  {$ifdef USE_WINIOCP}
  result := fIocpAccept.WakeUp;
  {$else}
  result := fSockets.fWrite.WakeUp;
  if InheritsFrom(THttpAsyncConnections) then
    // HTTP may be waiting on its own event, rather than fWrite.GetOne()
    THttpAsyncConnections(self).WakeupServerMainThread;
  {$endif USE_WINIOCP}
end;

procedure TAsyncConnections.ProcessRelayWork(run: boolean);
const
  MAX_BATCH = 32;
var
  processed: integer;
  relay: TAsyncConnectionRelay;
  work: TAsyncRelayWork;
begin
  if not (acoRelayWork in fOptions) then
    exit;
  processed := 0;
  repeat
    fRelayWorkSafe.Lock;
    relay := fRelayWorkHead;
    if (relay = nil) or
       (run and fRelayWorkClosed) then
    begin
      fRelayWorkSafe.UnLock;
      exit;
    end;
    fRelayWorkHead := relay.fWorkNext;
    if fRelayWorkHead = nil then
      fRelayWorkTail := nil;
    relay.fSafe.Lock;
    relay.fWorkNext := nil;
    work := relay.fWork;
    relay.fWork := [];
    relay.fWorkQueued := false;
    relay.fSafe.UnLock;
    fRelayWorkSafe.UnLock;
    try
      if run and
         not Terminated then
        try
          relay.ProcessWork(self, work);
        except
          relay.Abort;
          DoLog(sllWarning, 'ProcessRelayWork: % failed', [relay], self);
        end
      else
        relay.Abort;
    finally
      relay.Release;
    end;
    inc(processed);
  until run and
        (processed = MAX_BATCH);
  // return to the writer loop so it can service socket events: producers only
  // wake on an empty-to-nonempty transition, so signal any remaining work here
  fRelayWorkSafe.Lock;
  try
    if (fRelayWorkHead <> nil) and
       not fRelayWorkClosed and
       not Terminated then
      WakeupRelayWork;
  finally
    fRelayWorkSafe.UnLock;
  end;
end;

function TAsyncConnections.QueueHttpResumeLocked(c: TAsyncConnection): boolean;
var
  n: integer;
begin
  result := false;
  if fRelayWorkClosed or Terminated or c.IsClosed or
     c.HasAnyFlag([fRelayActive, fHttpReadArmed, fHttpResumeQueued]) then
    exit;
  n := fHttpResumeCount;
  if n = length(fHttpResumeQueue) then
    if fHttpResumeIndex <= n shr 1 then
      SetLength(fHttpResumeQueue, NextGrow(n))
    else
    begin
      dec(n, fHttpResumeIndex);
      MoveFast(fHttpResumeQueue[fHttpResumeIndex], fHttpResumeQueue[0],
        n * SizeOf(TConnectionAsyncHandle));
      fHttpResumeIndex := 0;
    end;
  fHttpResumeQueue[n] := c.Handle;
  c.SetFlag(fHttpResumeQueued);
  fHttpResumeCount := n + 1;
  result := true;
end;

procedure TAsyncConnections.ResumeConnection(Handle: TConnectionAsyncHandle);
var
  c: TAsyncConnection;
  wake: boolean;
begin
  if (Handle <= 0) or (self = nil) or Terminated or
     (acoNoConnectionTrack in fOptions) then
    exit;
  wake := false;
  fConnectionLock.ReadOnlyLock;
  try
    c := LockedConnectionSearch(Handle);
    if c = nil then
      exit;
    fRelayWorkSafe.Lock;
    try
      if fRelayWorkClosed or
         not c.HasFlagFast(fRelayUnlock) or
         c.HasAnyFlag([fRelayActive, fSeparateWLock, fHttpReadArmed]) then
        exit;
      // UnlockRelay serializes this check with releasing the endpoint lock
      if c.fRWSafe[0].IsLocked then
        c.SetFlag(fHttpResumeOnUnlock)
      else
        wake := QueueHttpResumeLocked(c);
    finally
      fRelayWorkSafe.UnLock;
    end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
  if wake then
    WakeupHttpResume;
end;

procedure TAsyncConnections.WakeupHttpResume;
begin
  if Terminated or
     (fSockets = nil) then
    exit;
  {$ifdef USE_WINIOCP}
  fSockets.fIocpRecvSend.WakeUp;
  {$else}
  if fThreadReadPoll <> nil then
  begin
    // synchronize with a worker publishing wuPossible before WaitForEver:
    // never hold fRelayWorkSafe while acquiring the pending notification lock
    fSockets.fRead.fPendingSafe.Lock;
    fSockets.fRead.fPendingSafe.UnLock;
    ThreadPollingWakeupOne;
  end;
  fSockets.fRead.WakeUp; // also interrupts atpReadSingle.GetOne
  {$endif USE_WINIOCP}
end;

function TAsyncConnections.ProcessHttpResume(Sender: TSynThread): boolean;
var
  handle: TConnectionAsyncHandle;
  c: TAsyncConnection;
  pc: TPollAsyncConnection;
begin
  result := false;
  if (fHttpResumeCount = 0) or Terminated then
    exit; // ordinary HTTP has no queue and takes only this branch
  fRelayWorkSafe.Lock;
  try
    if fRelayWorkClosed or
       (fHttpResumeCount = 0) then
      exit;
    handle := fHttpResumeQueue[fHttpResumeIndex];
    inc(fHttpResumeIndex);
    if fHttpResumeIndex = fHttpResumeCount then
    begin
      fHttpResumeIndex := 0;
      fHttpResumeCount := 0;
    end;
  finally
    fRelayWorkSafe.UnLock;
  end;
  result := true; // consumed one control entry, even if its endpoint closed
  fConnectionLock.ReadOnlyLock;
  try
    c := LockedConnectionSearch(handle);
    if c = nil then
      exit;
    fRelayWorkSafe.Lock;
    try
      if (not c.ClearFlag(fHttpResumeQueued)) or
         fRelayWorkClosed or
         c.HasAnyFlag([fRelayActive, fHttpReadArmed]) then
        exit;
      if not c.TryLock(false) then
      begin
        // UnlockRelay serializes releasing the lock with installing this waiter
        if not c.IsClosed then
          c.SetFlag(fHttpResumeOnUnlock);
        exit;
      end;
    finally
      fRelayWorkSafe.UnLock;
    end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
  pc := c;
  LockedInc32(@fSockets.fProcessingRead);
  try
    try
      if not c.ProcessResume(Sender) then
        fSockets.CloseConnection(pc, 'http resume');
    except
      fSockets.CloseConnection(pc, 'http resume exception');
    end;
  finally
    c.UnLock(false);
    LockedDec32(@fSockets.fProcessingRead);
  end;
end;

procedure TAsyncConnections.StopRelayWork;
{$ifndef USE_WINIOCP}
var
  writer: THttpAsyncServer;
{$endif USE_WINIOCP}
begin
  fRelayWorkSafe.Lock;
  fRelayWorkClosed := true;
  fHttpResumeIndex := 0;
  fHttpResumeCount := 0; // only handles, no connection or pair references
  fHttpResumeQueue := nil;
  fRelayWorkSafe.UnLock;
  {$ifndef USE_WINIOCP}
  if InheritsFrom(THttpAsyncConnections) then
  begin
    writer := THttpAsyncConnections(self).fAsyncServer;
    if (writer <> nil) and
       (not writer.Suspended) and
       (GetCurrentThreadId <> writer.ThreadID) then
    begin
      WakeupRelayWork; // Terminated is visible in both HTTP writer wait paths
      writer.WaitFor;
    end;
  end;
  {$endif USE_WINIOCP}
end;

procedure TAsyncConnections.Shutdown;
var
  i, n: PtrInt;
  endtix: Int64;
begin
  if fFlag1 <> 0 then // fFlag2 used by TAsyncServer.Shutdown
    exit;             // use this counter to avoid duplicated calls
  inc(fFlag1);
  Terminate; // mark the accept thread as terminating BEFORE waking its IOCP
  if acoRelayWork in fOptions then
    StopRelayWork;
  {$ifdef USE_WINIOCP}
  fIocpAccept.Terminate;  // notify the IOCP queue - no Unsubscribe(fIocpAcceptSub)
  {$endif USE_WINIOCP}
  if fSockets <> nil then
    fSockets.fTerminated := true; // shutdown ASAP
  // terminate the main clients asynchronous logic
  if fSockets <> nil then
  begin
    DoLog(sllDebug,
      'Shutdown threads=% total=% reads=%/% writes=%/% now=% hi=% pending=%',
      [length(fThreads), fSockets.Total,
       fSockets.ReadCount,  KB(fSockets.ReadBytes),
       fSockets.WriteCount, KB(fSockets.WriteBytes),
       fConnectionCount, fConnectionHigh, fSockets.Count], self);
    fSockets.Terminate(5000);
  end;
  // notify the SetOnIdle() registered events
  endtix := mormot.core.os.GetTickCount64;
  for i := 0 to high(fOnIdle) do
    fOnIdle[i]({Sender=}nil, endtix);
  // terminate and unlock background ProcessRead/ProcessWrite polling threads
  if fThreads <> nil then
  begin
    for i := 0 to high(fThreads) do
    begin
      fThreads[i].Terminate; // set the Terminated flag
      {$ifndef USE_WINIOCP}
      if fThreads[i].fEvent <> nil then
        fThreads[i].fEvent.SetEvent; // release any lock (e.g. atpReadPoll)
      {$endif USE_WINIOCP}
    end;
    endtix := endtix + 10000; // wait up to 10 seconds
    repeat
      SleepHiRes(1);
      n := 0;
      for i := 0 to high(fThreads) do
        with fThreads[i] do
          if fExecuteState = esRunning then
          begin
            DoLog(sllTrace, 'Shutdown unfinished=%', [fProcessName], self);
            inc(n);
          end;
    until (n = 0) or
          (mormot.core.os.GetTickCount64 > endtix);
    for i := 0 to high(fThreads) do
      fThreads[i].WaitFor; // require explicit WaitFor for each thread
    ObjArrayClear(fThreads, {continueonexception=}true); // release instances
  end;
  // the accept/client-connect thread can still be rolling back ConnectionNew
  if (GetCurrentThreadId <> ThreadID) and
     not Suspended then
    WaitFor;                   // eventual end of main accept/connect loop
  {$ifdef USE_WINIOCP}
  // fIocpAccept may still contain Enqueue() events owning references into
  // fSockets.fIocpRecvSend: drain it while their original owner is alive
  FreeAndNil(fIocpAccept);
  {$else}
  if fSockets <> nil then
    fSockets.ClosePendingRead; // purge fRead.fPending[]
  {$endif USE_WINIOCP}
  if acoRelayWork in fOptions then
    ProcessRelayWork(false); // writers joined; retire remaining queue references
  FreeAndNilSafe(fSockets);    // release main TAsyncConnectionsSockets
  // there may be some trailing connection instances to be released
  if not (acoNoConnectionTrack in fOptions) then // we own them
    ObjArrayClear(fConnection, {continueonexception=}true, @fConnectionCount);
  FreeGC(fGC1);
  FreeGC(fGC2);
end;

destructor TAsyncConnections.Destroy;
begin
  Shutdown;
  inherited Destroy;
  // fIocpAccept was already drained and freed during Shutdown,
  // before the forwarded-event owner fSockets.fIocpRecvSend
  if (acoNoConnectionTrack in fOptions) or
     (fConnectionCount = 0) then
    exit;
  // they are normally no working connection anymore: time to free memory
  if Assigned(fLogClass) then
    fLogClass.Add.Log(sllTrace, 'Destroy: connections=%', [fConnectionCount], self);
  ObjArrayClear(fConnection, {continueonexception=}true, @fConnectionCount);
end;

procedure TAsyncConnections.SetCpuAffinity(CpuIndex: integer);
var
  i: PtrInt;
begin
  SetThreadCpuAffinity(self, CpuIndex);
  for i := 0 to high(Threads) do
    SetThreadCpuAffinity(Threads[i], CpuIndex);
end;

procedure TAsyncConnections.SetSocketAffinity(SocketIndex: integer);
var
  i: PtrInt;
begin
  SetThreadSocketAffinity(self, SocketIndex);
  for i := 0 to high(Threads) do
    SetThreadSocketAffinity(Threads[i], SocketIndex);
end;

function TAsyncConnections.ThreadClientsConnect: TAsyncConnection;
var
  client: TNetSocket;
  res: TNetResult;
  addr: TNetAddr;
begin
  result := nil;
  if Terminated then
    exit;
  with fThreadClients do
    // connect to the server with no timeout specified
    res := NewTcpClientSocket(Address, Port, {timeout=}0, client, @addr);
  if res = nrOk then
    res := client.MakeAsync;
  if res <> nrOK then
    EAsyncConnections.RaiseUtf8('%: %:% connection failure (%)',
      [self, fThreadClients.Address, fThreadClients.Port, _NR[res]]);
  // create and register the async connection as in TAsyncServer.Execute
  if not ConnectionCreate(client, addr, result) then
    client.ShutdownAndClose({rdwr=}false)
  else if not fSockets.Start(result) then
    ConnectionAbortAndNil(result);
end;

function TAsyncConnections.GC2Ready(EndTix: cardinal): boolean;
begin
  repeat
    fGC2.Safe.Lock;
    try
      result := fGC2.Count > 0;
    finally
      fGC2.Safe.UnLock;
    end;
    if result or
       (EndTix = 0) then
      exit;
    SleepHiRes(10);
  until Terminated or
        (GetTickSec > EndTix);
end;

procedure TAsyncConnections.DoLog(Level: TSynLogLevel; TextFmt: PUtf8Char;
  const TextArgs: array of const; Instance: TObject);
begin
  if (self <> nil) and
     Assigned(fLogClass) then
    fLogClass.Add.Log(Level, TextFmt, TextArgs, Instance);
end;

procedure TAsyncConnections.DoAuditLog(const TextFmt: RawUtf8;
  const TextArgs: array of const; Instance: TObject);
begin
  if fLogClass <> nil then
    fLogClass.Add.Log(sllUserAuth, TextFmt, TextArgs, Instance);
end;

function TAsyncConnections.ConnectionCreate(aSocket: TNetSocket;
  const aRemoteIp: TNetAddr; out aConnection: TAsyncConnection): boolean;
var
  pool: PPollAsyncConnections;
begin
  // you can override this class then call ConnectionNew
  result := false;
  aConnection := nil;
  if Terminated then
    exit;
  // first try to recycle 2nd gen instances e.g. for short-living HTTP/1.0
  pool := @fGC2;
  if (pool^.Count > 0) and
     pool^.Safe.TryLock then
  begin
    if pool^.Count > 0 then
    begin
      dec(pool^.Count);
      aConnection := TAsyncConnection(pool^.Items[pool^.Count]);
    end;
    pool^.Safe.UnLock; // GC#2 only contains fConnectionClass - see DoGC
  end;
  if aConnection = nil then
    // need to allocate and initialize a new instance
    aConnection := fConnectionClass.Create(self, aRemoteIp)
  else
    // reuse the existing instance of a closed connection
    aConnection.Recycle(aRemoteIP);
  try
    result := ConnectionNew(aSocket, aConnection, {add=}false);
    // with aAddAndSubscribe=false, an initial read belongs to its pending queue
    // or worker until it closes, or SubscribeConnection registers further I/O
  except
    on E: Exception do
      DoLog(sllWarning, 'ConnectionCreate failed as %', [E], self);
  end;
  if not result then
    ConnectionAbortAndNil(aConnection, aSocket); //
end;

function TAsyncConnections.ConnectionNew(aSocket: TNetSocket;
  aConnection: TAsyncConnection; aAddAndSubscribe: boolean): boolean;
begin
  result := false; // caller should release aSocket
  if Terminated then
    exit;
  aConnection.fSocket := aSocket;
  aConnection.fHandle := InterlockedIncrement(fLastHandle);
  while aConnection.fHandle < 0 do
  begin
    // paranoid sequence overflow (may appear after 4 years at 1000 conn/sec)
    LockedAdd32(PCardinal(@fLastHandle)^, $80000000); // thread-safe reset to 0
    aConnection.fHandle := InterlockedIncrement(fLastHandle);
  end;
  if acoNoConnectionTrack in fOptions then
  begin
    if not aConnection.SetFlag(fRegistered) then // owned by TAsyncConnections
      LockedInc32(@fConnectionCount);
  end
  else if {$ifndef USE_WINIOCP} (fThreadReadPoll = nil) or {$endif}
          (acoEnableTls in fOptions) or // ensures TLS connections are registered
          aAddAndSubscribe then
    // ProcessClientStart() won't delay SuscribeConnection + RegisterConnection
    ConnectionAdd(aConnection);
  aConnection.AfterCreate; // Handle has been computed
  if acoVerboseLog in fOptions then
    DoLog(sllTrace, 'ConnectionNew % sock=% count=% gc=%',
      [aConnection, pointer(aSocket), fConnectionCount,
       aConnection.HasFlagFast(fFromGC)], self);
  result := true;
  // aConnection owns aSocket; caller must call Start or ConnectionAbortAndNil
end;

function TAsyncConnections.StartTcpRelay(var aFront, aBack: TNetSocket;
  aFrontData: pointer; aFrontLen: PtrInt): TNetResult;
var
  front, back: TAsyncConnection;
  frontSocket, backSocket: TNetSocket;
  frontAddr, backAddr: TNetAddr;

  function RegisterEndpoint(var sock: TNetSocket; const addr: TNetAddr;
    out conn: TAsyncConnection): boolean;
  begin
    conn := fConnectionClass.Create(self, addr);
    // transfer ownership even if ConnectionNew fails before publication
    conn.fSocket := sock;
    sock := nil;
    result := ConnectionNew(conn.fSocket, conn);
  end;

begin
  result := nrNotImplemented;
  if (acoNoConnectionTrack in fOptions) or
     not (acoRelayWork in fOptions) then
    exit;
  result := nrNoSocket;
  if Terminated then
    exit;
  result := nrInvalidParameter;
  if (aFront = nil) or
     (aBack = nil) or
     (aFront = aBack) or
     (PtrUInt(aFrontLen) > PtrUInt(ASYNC_RELAY_SLOT_SIZE)) or
     ((aFrontLen <> 0) and
      (aFrontData = nil)) then
    exit;
  result := aFront.GetTcpPeer(frontAddr);
  if result <> nrOk then
    exit;
  result := aBack.GetTcpPeer(backAddr);
  if result <> nrOk then
    exit;
  front := nil;
  back := nil;
  frontSocket := aFront;
  backSocket := aBack;
  aFront := nil;
  aBack := nil;
  try
    result := frontSocket.MakeAsync;
    if result <> nrOk then
      exit;
    result := backSocket.MakeAsync;
    if result <> nrOk then
      exit;
    result := nrNoSocket;
    if not RegisterEndpoint(frontSocket, frontAddr, front) or
       not RegisterEndpoint(backSocket, backAddr, back) or
       not front.TryLock(false) then
      exit;
    try
      if not back.TryLock(false) then
        exit;
      try
        if aFrontLen <> 0 then
          front.fRd.Append(aFrontData, aFrontLen);
        if front.StartRelay(back) then
          result := nrOk;
      finally
        back.UnLock(false);
      end;
    finally
      front.UnLock(false);
    end;
  finally
    if result <> nrOk then
    begin
      ConnectionAbortAndNil(back);
      ConnectionAbortAndNil(front);
      if backSocket <> nil then
        backSocket.Close;
      if frontSocket <> nil then
        frontSocket.Close;
    end;
  end;
end;

function TAsyncRelayConnection.OnRead: TPollAsyncSocketOnReadWrite;
begin
  result := soClose; // reads are enabled only by the relay
end;

function TAsyncRelayDialConnection.TakeFrontend: TNetSocket;
begin
  fOwner.fRelayWorkSafe.Lock;
  result := fFrontSocket;
  fFrontSocket := nil;
  fOwner.fRelayWorkSafe.UnLock;
end;

procedure TAsyncRelayDialConnection.CloseFrontend;
var
  sock: TNetSocket;
begin
  sock := TakeFrontend;
  if sock <> nil then
    sock.Close;
end;

procedure TAsyncRelayDialConnection.OnClose;
begin
  inherited OnClose;
  CloseFrontend;
end;

function TAsyncRelayDialConnection.AfterWrite: TPollAsyncSocketOnReadWrite;
var
  front: TAsyncConnection;
  sock: TNetSocket;
begin
  result := soClose;
  if not fOwner.fSockets.FinishConnect(self) then
    exit;
  sock := TakeFrontend;
  if sock = nil then
    exit; // stopped while connect was completing
  front := nil;
  try
    front := fOwner.fConnectionClass.Create(fOwner, fFrontAddr);
    front.fSocket := sock;
    sock := nil;
    if not fOwner.ConnectionNew(front.fSocket, front) or
       not front.TryLock(false) then
      exit;
    try
      // POSIX: ProcessWrite retires the connect write subscription as it returns
      // IOCP: existing association is reused for recv/send
      if front.StartRelay(self, {aPeerDialed=}true) then
        result := soContinue;
    finally
      front.UnLock(false);
    end;
  finally
    if result = soClose then
    begin
      fOwner.ConnectionAbortAndNil(front);
      if sock <> nil then
        sock.Close;
    end;
  end;
end;

function TAsyncConnections.DialTcpRelay(var aFront: TNetSocket;
  const aUpstream: TNetAddr): TNetResult;
var
  dial: TAsyncRelayDialConnection;
  frontAddr, upstream: TNetAddr;
  sock: TNetSocket;
begin
  result := nrNotImplemented;
  if (not (acoRelayWork in fOptions)) or
     (acoNoConnectionTrack in fOptions) then
    exit;
  result := nrNoSocket;
  if Terminated then
    exit;
  result := nrInvalidParameter;
  if (not (aUpstream.Family in [nfIP4, nfIP6])) or
     (aUpstream.Port = 0) then
    exit;
  result := aFront.GetTcpPeer(frontAddr);
  if result <> nrOk then
    exit;
  upstream := aUpstream;
  sock := upstream.NewSocket(nlTcp);
  result := nrNoSocket;
  if sock = nil then
    exit;
  dial := nil;
  try
    dial := TAsyncRelayDialConnection.Create(self, upstream);
    dial.fSocket := sock;
    sock := nil;
    dial.fFrontAddr := frontAddr;
    dial.fFrontSocket := aFront;
    dial.SetFlag(fRelayDial);
    aFront := nil;
    result := dial.fFrontSocket.MakeAsync;
    if result <> nrOk then
      exit;
    result := dial.fSocket.MakeAsync;
    if result <> nrOk then
      exit;
    result := nrNoSocket;
    if not ConnectionNew(dial.fSocket, dial) then
      exit;
    // completion may run immediately: all state is published before posting
    result := fSockets.StartConnect(dial, upstream);
  finally
    if result <> nrOk then
    begin
      ConnectionAbortAndNil(TAsyncConnection(dial));
      if sock <> nil then
        sock.Close;
    end;
  end;
end;

function TAsyncConnections.LockedConnectionDelete(aConnection: TAsyncConnection;
  aIndex: integer): boolean;
var
  n: PtrInt;
  start: Int64;
begin
  // caller should have done fConnectionLock.WriteLock
  try
    if acoVerboseLog in fOptions then
      QueryPerformanceMicroSeconds(start);
    PtrArrayDelete(fConnection, aIndex, @fConnectionCount);
    n := fConnectionCount;
    if (n > 256) and
       (length(fConnection) > n shl 1) then
      SetLength(fConnection, n + n shr 3); // reduce 50% free into 12.5%
    if acoVerboseLog in fOptions then
      DoLog(sllTrace, 'ConnectionDelete % ndx=% count=% %',
        [aConnection, aIndex, n, MicroSecFrom(start)], self);
    aConnection.ClearFlag(fRegistered); // only after actual registry removal
    AddGC(aConnection, 'LockedConnectionDelete'); // delayed released
    result := true;
  except
    result := false;
  end;
end;

procedure TAsyncConnections.ConnectionAdd(conn: TAsyncConnection);
var
  c: ^TPollAsyncConnection;
  i, n: PtrInt;
begin
  if conn.SetFlag(fRegistered) then // already registered or being added
    exit; // don't insert the same instance twice
  fConnectionLock.WriteLock;
  try
    n := fConnectionCount;
    if n = length(fConnection) then
      SetLength(fConnection, NextGrow(n));
    i := n - 1;
    c := @fConnection[i];
    while (i >= 0) and
          (c^.Handle >= conn.Handle) do
    begin
      dec(i); // not sorted Handle (on rare thread contention)
      dec(c); // the order problem is always at the end (no binary search need)
    end;
    inc(i);   // the index where to insert
    inc(c);
    if i < n then
      MoveFast(c^, PAnsiChar(c)[SizeOf(conn)], (n - i) * SizeOf(conn));
    c^ := conn;
    inc(n);
    if n > fConnectionHigh then
      fConnectionHigh := n;
    fConnectionCount := n;
  finally
    fConnectionLock.WriteUnLock;
  end;
end;

function TAsyncConnections.ConnectionDelete(
  aConnection: TPollAsyncConnection): boolean;
var
  i: integer; // integer, not PtrInt for ConnectionFindAndLock(@i)
  conn: TAsyncConnection;
begin
  // don't call fSockets.Stop() here - see ConnectionRemove()
  result := false;
  if (aConnection = nil) or // Terminated not here to avoid leaks
     (aConnection.Handle <= 0) then
    exit;
  if not aConnection.HasFlag(fRegistered) then // not yet owned
  begin
    // this connection was not part of fConnection[] list nor subscribed
    // e.g. HTTP/1.0 short request
    // -> explicit GC - Free is unstable here
    AddGC(aConnection, 'ConnectionDelete');
    result := true;
    exit;
  end;
  if Terminated then
    exit; // registered entries remain owned by fConnection until shutdown
  conn := ConnectionFindAndLock(aConnection.Handle, cWrite, @i);
  if conn <> nil then
    try
      result := LockedConnectionDelete(conn, i);
    finally
      fConnectionLock.WriteUnLock;
    end;
  if not result then
    DoLog(sllWarning, 'ConnectionDelete(%)=false count=%',
      [aConnection.Handle, fConnectionCount], self); // should never happen
end;

function FastFindConnection(Conn: PPointerArray; R: PtrInt; H: integer): PtrInt;
var
  L, RR: PtrInt;
  C: integer;
begin
  // fast O(log(n)) binary search
  L := 0;
  if R >= 0 then
    repeat
      {$ifdef CPUX64}
      result := L + R;
      result := result shr 1;
      {$else}
      result := (L + R) shr 1;
      {$endif CPUX64}
      C := TPollAsyncConnection(Conn[result]).Handle;
      if C = H then
        exit;
      RR := result + 1; // compile as 2 branchless cmovg/cmovle on x86_64 FPC
      dec(result);
      if C < H then
        L := RR
      else
        R := result;
    until L > R;
  result := -1
end;

function SlowFindConnection(Conn: PPointerArray; R, H: integer): PtrInt;
begin
  // brute force variant to debug ConnectionDelete()=false
  if R >= 0 then
  begin
    inc(R);
    result := 0;
    repeat
      if TPollAsyncConnection(Conn[result]).Handle = H then
        exit;
      inc(result);
      dec(R);
    until R = 0;
  end;
  result := -1;
end;

function TAsyncConnections.ConnectionFindAndLock(
  aHandle: TConnectionAsyncHandle; aLock: TRWLockContext;
  aIndex: PInteger): TAsyncConnection;
var
  i: PtrInt;
begin
  result := nil;
  if (self = nil) or
     Terminated or
     (aHandle <= 0) then
    exit;
  if acoNoConnectionTrack in fOptions then
    EAsyncConnections.RaiseUtf8(
      'Unexpected %.ConnectionFindAndLock(%)', [self, aHandle]);
  fConnectionLock.Lock(aLock);
  {$ifdef HASFASTTRYFINALLY}
  try
  {$else}
  begin
  {$endif HASFASTTRYFINALLY}
    i := fConnectionCount - 1;
    if i >= 0 then
    begin
      if fConnection[i].Handle <> aHandle then // very short-living connection
      begin
        i := FastFindConnection(pointer(fConnection), i, aHandle); // O(log(n))
        {if i < 0 then
        begin
          i := SlowFindConnection(pointer(fConnection), i, aHandle); // O(n)
          if i >= 0 then
            DoLog(sllError, 'ConnectionFindAndLock(%) Slow<>Fast count=%',
              [aHandle, fConnectionCount], self); // should never happen
        end;}
      end;
      if i >= 0 then
      begin
        result := fConnection[i];
        if aIndex <> nil then
          aIndex^ := i;
      end;
      {if acoVerboseLog in fOptions then
        DoLog(sllTrace, 'ConnectionFindAndLock(%)=%', [aHandle, result], self);}
    end;
  {$ifdef HASFASTTRYFINALLY}
  finally
  {$endif HASFASTTRYFINALLY}
    if result = nil then
      fConnectionLock.UnLock(aLock);
  end;
end;

function TAsyncConnections.LockedConnectionSearch(
  Handle: TConnectionAsyncHandle): TAsyncConnection;
var
  i, n: PtrInt;
begin
  // caller should have made fConnectionLock.Lock()
  result := nil;
  if Handle <= 0 then
    exit;
  i := fLastConnectionFind;
  n := fConnectionCount;
  if (i >= n) or
     (fConnection[i].Handle <> Handle) then
    i := FastFindConnection(pointer(fConnection), n - 1, Handle); // O(log(n))
  if i >= 0 then
  begin
    fLastConnectionFind := i;
    result := fConnection[i];
    if result.IsClosed then
      result := nil; // too late
  end;
end;

function TAsyncConnections.ConnectionFind(
  Handle: TConnectionAsyncHandle): TAsyncConnection;
begin
  result := nil;
  if (self = nil) or
     Terminated or
     (Handle <= 0) or
     (acoNoConnectionTrack in fOptions) then
    exit;
  fConnectionLock.ReadOnlyLock;
  {$ifdef HASFASTTRYFINALLY}
  try
  {$else}
  begin
  {$endif HASFASTTRYFINALLY}
    result := LockedConnectionSearch(Handle); // O(log(n)) binary search
  {$ifdef HASFASTTRYFINALLY}
  finally
  {$endif HASFASTTRYFINALLY}
    fConnectionLock.ReadOnlyUnLock;
  end;
end;

function TAsyncConnections.ConnectionFindAndWaitLock(Handle: TConnectionAsyncHandle;
  LockWriter: boolean; WaitTimeoutMS: cardinal): pointer;
var
  endtix, tix: Int64;
  ms: integer;
begin
  result := nil;
  if (self = nil) or
     (Handle <= 0) or
     (acoNoConnectionTrack in fOptions) then
    exit;
  ms := 0;
  endtix := 0;
  while not Terminated do
  begin
    fConnectionLock.ReadOnlyLock;
    try
      result := LockedConnectionSearch(Handle); // O(log(n)) binary search
      if result = nil then
        exit; // too late, or invalid handle
      if TAsyncConnection(result).TryLock(LockWriter) then
        exit; // found and locked within main ReadOnlyLock
    finally
      fConnectionLock.ReadOnlyUnLock;
    end;
    // impossible to lock this connection: retry ASAP (same algo than WaitLock)
    result := nil;
    if WaitTimeoutMS = 0 then
      exit;
    tix := mormot.core.os.GetTickCount64;
    if endtix = 0 then
      endtix := tix + WaitTimeoutMS // never wait forever
    else if tix >= endtix then
      exit;
    SleepHiRes(ms);
    ms := ms xor 1; // 0,1,0,1,0,1,0,1,0,1,
  end;
end;

function TAsyncConnections.ConnectionRemove(
  Handle: TConnectionAsyncHandle): boolean;
var
  i: integer; // integer, not PtrInt for ConnectionFindAndLock(@i)
  conn: TAsyncConnection;
begin
  result := false;
  if (self = nil) or
     Terminated or
     (Handle <= 0) then
    exit;
  conn := ConnectionFindAndLock(Handle, cWrite, @i);
  if conn <> nil then
    try
      if conn.HasFlagFast(fRelayActive) then
      begin
        // closing on the relay owner keeps pending socket I/O serialized
        result := conn.QueueRelayClose;
        exit;
      end;
      if not fSockets.Stop(conn, 'ConnectionRemove') then
        DoLog(sllDebug, 'ConnectionRemove: Stop=false for %', [conn], self);
      result := LockedConnectionDelete(conn, i);
    finally
      fConnectionLock.WriteUnLock;
    end;
  if not result then
    DoLog(sllTrace, 'ConnectionRemove(%)=false', [Handle], self);
end;

procedure TAsyncConnections.ConnectionAbortAndNil(var aConnection: TAsyncConnection;
  aCallerSocket: TNetSocket);
var
  c: TAsyncConnection;
begin
  c := aConnection;
  aConnection := nil;
  if (c = nil) or
     c.HasFlag(fInGC) then
    exit;
  if c.fSocket = aCallerSocket then
    c.fSocket := nil; // the accept caller will close its rejected socket
  if c.HasFlag(fRegistered) then // owned connection
    fSockets.CloseConnection(TPollAsyncConnection(c), 'ConnectionAbortAndNil')
  else
    c.Free; // ConnectionNew never registered this instance
end;

procedure TAsyncConnections.EndConnection(connection: TAsyncConnection);
begin
  if acoNoConnectionTrack in fOptions then
    AddGC(connection, 'EndConnection', {aUnregister=}true) // also at shutdown
  else
    ConnectionDelete(connection);
end;

function TAsyncConnections.GetConnectionHandles: TConnectionAsyncHandleDynArray;
var
  i, n: PtrInt;
  c: TAsyncConnection;
begin
  n := 0;
  fConnectionLock.ReadOnlyLock;
  try
    SetLength(result, fConnectionCount);
    for i := 0 to fConnectionCount - 1 do
    begin
      c := fConnection[i];
      if c.IsClosed then
        continue;
      result[n] := c.Handle;
      inc(n);
    end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
  if n <> length(result) then
    SetLength(result, n);
end;

function TAsyncConnections.GetConnectionInstances: TAsyncConnectionDynArray;
var
  i, n: PtrInt;
  c: TAsyncConnection;
begin
  n := 0;
  fConnectionLock.ReadOnlyLock;
  try
    SetLength(result, fConnectionCount);
    for i := 0 to fConnectionCount - 1 do
    begin
      c := fConnection[i];
      if c.IsClosed then
        continue;
      result[n] := c;
      inc(n);
    end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
  if n <> length(result) then
    SetLength(result, n);
end;

function TAsyncConnections.Write(connection: TAsyncConnection; data: pointer;
  datalen: integer; timeout: integer): boolean;
begin
  if Terminated then
    result := false
  else
    result := fSockets.Write(connection, data, datalen, timeout);
end;

function TAsyncConnections.WriteString(connection: TAsyncConnection;
  const data: RawByteString; timeout: integer): boolean;
begin
  if Terminated then
    result := false
  else
    result := fSockets.WriteString(connection, data, timeout);
end;

procedure TAsyncConnections.LogVerbose(connection: TPollAsyncConnection;
  const ident: RawUtf8; const identargs: array of const;
  const data: TRawByteStringBuffer);
begin
  if acoVerboseLog in Options then
    fLogClass.Add.LogEscape(
      sllTrace, ident, identargs, data.Buffer, data.Len, connection);
end;

function TAsyncConnections.GetLastOperationIdleSeconds: cardinal;
begin
  result := 0; // TAsyncConnection.OnLastOperationIdle disabled in this class
end;

procedure TAsyncConnections.CheckTlsTimeouts;
var
  nowtix: Int64;
  handles: TConnectionAsyncHandleDynArray;
  c: TPollAsyncConnection;
  i, n: PtrInt;
  timeDue: boolean;
  {$ifdef USE_WINIOCP}
  writeDue: boolean;
  ready: TNetEvents;
  {$endif USE_WINIOCP}
begin
  // one poll owner only, including during sustained read/write traffic
  if Terminated or
     (fSockets = nil) or
     (fSockets.fTlsPendingCount = 0) then
    exit;
  nowtix := mormot.core.os.GetTickCount64;
  timeDue := nowtix >= fTlsSweepTix;
  {$ifdef USE_WINIOCP}
  writeDue := (fSockets.fTlsWriteCount <> 0) and
              (nowtix >= fTlsWriteSweepTix);
  if writeDue then
    fTlsWriteSweepTix := nowtix + 50;
  if not (timeDue or writeDue) then
    exit;
  {$else}
  if not timeDue then
    exit;
  {$endif USE_WINIOCP}
  if timeDue then
    fTlsSweepTix := nowtix + 500;
  n := 0;
  fConnectionLock.ReadOnlyLock;
  try
    for i := 0 to fConnectionCount - 1 do
      if (timeDue and fConnection[i].HasFlagFast(fTlsPending))
         {$ifdef USE_WINIOCP}
         or (writeDue and fConnection[i].HasFlagFast(fTlsWriteWait))
         {$endif USE_WINIOCP} then
      begin
        if n = length(handles) then
          SetLength(handles, NextGrow(n));
        handles[n] := fConnection[i].Handle;
        inc(n);
      end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
  // resolve handles again; never close under the registry read lock or wait
  // for a worker which is currently advancing a TLS negotiation
  for i := 0 to n - 1 do
  begin
    c := ConnectionFindAndWaitLock(handles[i]);
    if c = nil then
      continue;
    try
      if c.HasFlagFast(fTlsPending) then
      begin
        if (nowtix >= c.fTlsDeadline) and
           (cardinal(c.fHandle) <> LockedSet32(fTlsStarting, 0, 0)) then
          fSockets.CloseConnection(c, 'TLS accept timeout')
        {$ifdef USE_WINIOCP}
        else if writeDue and c.HasFlagFast(fTlsWriteWait) then
        begin
          // zero timeout, and only on sockets with unsent TLS wire data:
          // do not execute TLS or application handlers on the accept owner
          ready := c.fSocket.WaitFor(0, [neWrite, neError]);
          if neError in ready then
            fSockets.CloseConnection(c, 'TLS accept write error')
          else if neWrite in ready then
          begin
            if c.ClearFlag(fTlsWriteWait) then
              LockedDec32(@fSockets.fTlsWriteCount);
            if not fSockets.fIocpRecvSend.Enqueue(c.fIocpSub, wieCustom1) then
              fSockets.CloseConnection(c, 'TLS accept enqueue');
          end;
        end
        {$endif USE_WINIOCP};
      end;
    finally
      if c <> nil then
        c.UnLock(false);
    end;
  end;
end;

procedure TAsyncConnections.IdleEverySecond;
var
  i, notified, gced: PtrInt;
  idle: array of TAsyncConnection;
  idles: integer;
  sec, allowed, gc: cardinal;
  pair: TAsyncConnectionRelay;
  c: TAsyncConnection;
  memclean: boolean;
  start: Int64;
begin
  if Terminated or
     (fConnectionCount = 0) or
     (acoNoConnectionTrack in fOptions) then
    exit;
  // update TAsyncConnection.fLastOperation according to fWasActive flag
  // call TAsyncConnection.ReleaseMemoryOnIdle and OnLastOperationIdle events
  if acoVerboseLog in fOptions then
    QueryPerformanceMicroSeconds(start);
  idles := 0;
  notified := 0;
  gced := 0;
  sec := fLastOperationSec; // 32-bit second resolution is fine
  gc := fLastOperationReleaseMemorySeconds;
  if gc <> 0 then
    if sec < gc then
      gc := 0
    else
      gc := sec - gc;
  allowed := GetLastOperationIdleSeconds; // e.g. WebSockets HeartbeatDelay
  if allowed <> 0 then
    if sec < allowed then
      allowed := 0
    else
      allowed := sec - allowed;
  fConnectionLock.ReadOnlyLock; // non-blocking quick process
  try
    for i := 0 to fConnectionCount - 1 do
    begin
      c := fConnection[i];
      if c is THttpAsyncServerConnection then
        THttpAsyncServerConnection(c).CheckProxyIdle;
      if c.HasFlagFast(fHttpExchange) then
      begin
        pair := c.AcquireRelay;
        if pair <> nil then
          try
            if (pair is THttpAsyncExchange) and
               (pair.fEndpoint[ardForward] = c.Handle) then
              THttpAsyncExchange(pair).CheckIdle(sec);
          finally
            pair.Release;
          end;
      end;
      if c.ConsumeActivity(memclean) then
        // update activity flags once per second on each connection
        c.fLastOperation := sec
      else // inactive connection
      begin
        // check if some working memory could be released
        if (gc <> 0) and
           (c.fLastOperation < gc) and
           not memclean then
          inc(gced, c.ReleaseMemoryOnIdle);
        // check if OnLastOperationIdle events should be triggerred
        if (allowed <> 0) and
           (c.fLastOperation <= allowed) then
          ObjArrayAddCount(idle, c, idles); // calls below, outside the lock
      end;
      if Terminated then
        break;
    end;
  finally
    fConnectionLock.ReadOnlyUnLock;
  end;
  // OnLastOperationIdle should be called outside of fConnectionLock because if
  // Write() fails, it calls ConnectionDelete() and its WriteLock
  for i := 0 to idles - 1 do
    try
      if Terminated then
        break;
      c := idle[i];
      if c.OnLastOperationIdle(sec) then
        inc(notified); // e.g. a TWebSocketAsyncConnection ping was sent
    except
      // this overriden method should fail silently
    end;
  if (acoVerboseLog in fOptions) and
     ((notified <> 0) or
      (gced <> 0)) then
    DoLog(sllTrace, 'IdleEverySecond % idle=% notif=% gc=% %',
      [fConnectionClass, idles, notified, KBNoSpace(gced),
       MicroSecFrom(start)], self);
end;

procedure TAsyncConnections.ProcessIdleTix(Sender: TObject; NowTix: Int64);
var
  ms32: integer; // change at most every 32ms
  sec: TAsyncConnectionSec;
  i: PtrInt;
begin
  // called from fSockets.fWrite.OnGetOneIdle callback at most every 500ms
  if Terminated or
     (fLastOperationMS = NowTix) then
    exit;
  try
    ms32 := NowTix shr 5;
    // process pending soWaitWrite
    if (fSockets <> nil) and
       (fSockets.fWaitingWrite.Count <> 0) and
       (fLastOperationMS shr 5 <> ms32) then
    begin
      fLastOperationMS := NowTix;
      fSockets.ProcessWaitingWrite;
      if Terminated then
        exit;
      NowTix := mormot.core.os.GetTickCount64; // may have changed
    end;
    // update internal cache to avoid GetTickCount64 syscall
    fLastOperationMS := NowTix;
    // perform connection GC
    if (fGCTix1 <> ms32) and
       (fGC1.Count + fGC2.Count <> 0) then
      DoGC;
    if Terminated then
      exit;
    // notify IdleEverySecond
    sec := Qword(NowTix) div 1000; // when 32-bit second resolution is fine
    if sec <> fLastOperationSec then
    begin
      if sec < fLastOperationSec then // should append once every 136 years :)
        DoLog(sllError, 'ProcessIdleTix 32-bit overflow: %<%',
          [sec, fLastOperationSec], self);
      fLastOperationSec := sec;
      IdleEverySecond;
    end;
    // notify the SetOnIdle() registered events
    if fOnIdle <> nil then
      for i := 0 to length(fOnIdle) - 1 do
        if Terminated then
          exit
        else
          fOnIdle[i](Sender, NowTix); // any exception is cathed below
  except // any exception from here is fatal for the whole server process
    on E: Exception do
      DoLog(sllWarning, 'ProcessIdleTix catched %', [E], self);
  end;
  // note: this method should be non-blocking and return quickly
  // e.g. overriden in TWebSocketAsyncConnections to send pending frames, or
  // start a TLoggedWorkThread in THttpServerSocketGeneric.RefreshBlackListUri
end;

procedure TAsyncConnections.SetOnIdle(
  const aOnIdle: TOnPollSocketsIdle; Remove: boolean);
begin
  MultiEventSet(fOnIdle, TMethod(aOnIdle), Remove);
end;

{$ifdef USE_WINIOCP}

function TAsyncConnections.ProcessClientStart(Sender: TPollAsyncConnection): boolean;
begin
  result := false; // Subscribe() is done by TPollAsyncSockets.Start caller
end;

{$else}

function TAsyncConnections.ProcessClientStart(Sender: TPollAsyncConnection): boolean;
begin
  if fThreadReadPoll <> nil then
  begin
    // initial accept() will be directly redirected to atpReadPending threads
    // with no initial fRead.SubScribe() to speed up e.g. HTTP/1.0
    fSockets.fRead.AddOnePending(TPollSocketTag(Sender), [pseRead],
      {aSearchExisting=} false{Sender.HasFlagFast(fFromGC)});
    ThreadPollingWakeupOne;
    result := true; // no Subscribe() -> delayed in atpReadPending if needed
  end
  else
    result := false; // Subscribe() is done by TPollAsyncSockets.Start caller
end;

// NOTICE on the acoThreadSmooting scheduling algorithm (genuine AFAICT)
// - in TAsyncConnectionsThread.Execute, the R0/atpReadPoll main thread calls
// PollForPendingEvents (e.g. the epoll API on Linux) then ThreadPollingWakeup()
// to process the socket reads in the R1..Rn/atpReadPending threads of the pool
// - the naive/standard/well-used algorithm of waking up the threads on need
// does not perform well, especially with a high number of threads: the
// global CPU usage remains idle, because most of the time is spent between
// the threads, and not processing actual data
// - acoThreadSmooting wake up the sub-threads only if it did not become idle
// within GetTickCount64 resolution (i.e. 16ms on Windows, 4ms on Linux)
// - on small load or quick response, only the R1 thread is involved
// - on slow process (e.g. DB access) or in case of high traffic, R1 is
// identified as blocking, and R2..Rmax threads are awaken in order
// - it seems to leverage the CPU performance especially when the number of
// threads is higher than the number of cores
// - this algorithm seems efficient, and simple enough to implement and debug,
// in respect to what I have seen in high-performance thread pools (e.g. in
// MariaDB), which have much bigger complexity (like a dynamic thread pool)
// - ThreadPollingWakeupLoad property defines how many fast processing events a
// thread is supposed to handle in its loop - default value is computed as
// (ThreadPoolCount / CpuCount) * 8 so should scale depending on the actual HW
// - on POSIX waking up threads is done via our efficient TSynEvent.SetEvent
// - on Windows, TWinIocp will directly handle atpReadPending thread wakening

procedure TAsyncConnections.ThreadPollingWakeupLocked;
var
  e, i, n, prev: PtrInt;
  t: TAsyncConnectionsThread;
  c, tix: integer;  // 32-bit is enough to check for
  ndx: TByteToByte; // wake up to 256 threads at once
begin
  try // caller made a successful fWakeupSafe.TryLock
    tix := 0; // default is one thread per event (legacy algorithm)
    if acoThreadSmooting in fOptions then
      tix := fThreadPollingLastWakeUpTix;
    n := 0;
    repeat
      prev := n;
      // wake up one thread per event after accept/idle or on legacy mode
      e := LockedReset32(@fWakeupOne);
      if e > 0 then
        for i := 1 to length(fThreads) - 1 do
        begin
          t := fThreads[i];
          if not (wuPossible in t.fWakeUp) then
            continue;
          // this thread is currently idle and can be activated
          t.fThreadPollingLastWakeUpEvents := 0;
          t.fThreadPollingLastWakeUpTix := 0;
          exclude(t.fWakeUp, wuPossible); // acquire this thread
          ndx[n] := i; // notify outside of fWakeupSafe lock
          inc(n);
          dec(e);
          if (e = 0) or
             (n > high(ndx)) then
            break;
        end;
      // acoThreadSmooting up to ThreadPollingWakeupLoad events per thread
      e := LockedReset32(@fWakeupEvents);
      if e > 0 then
      begin
        // first pass to identify any spare events in running threads
        for i := 1 to length(fThreads) - 1 do
        begin
          t := fThreads[i];
          if (wuPossible in t.fWakeUp) or                 // not running
             (t.fThreadPollingLastWakeUpEvents <= 0) or   // no spare process
             (t.fThreadPollingLastWakeUpTix <> tix) then  // slow process
            continue;
          // this thread is likely to be available very soon: consider it done
          c := t.fThreadPollingLastWakeUpEvents;
          dec(t.fThreadPollingLastWakeUpEvents, e);
          dec(e, c);
          if e <= 0 then
            break;
        end;
        if e > 0 then
          // we need to wake up some thread(s), since some slow work is going on
          for i := 1 to length(fThreads) - 1 do
          begin
            t := fThreads[i];
            if not (wuPossible in t.fWakeUp) then
             continue;
            t.fThreadPollingLastWakeUpTix := tix;
            t.fThreadPollingLastWakeUpEvents := fThreadPollingWakeupLoad - e;
            exclude(t.fWakeUp, wuPossible);
            ndx[n] := i;
            inc(n);
            dec(e, fThreadPollingWakeupLoad);
            if (e <= 0) or
               (n > high(ndx)) then
              break;
          end;
      end;
    until n = prev; // no more threads need to be woken
  finally
    fWakeupSafe.UnLock;
  end;
  // notify threads outside fWakeupSafe
  for i := 0 to n - 1 do
    fThreads[ndx[i]].fEvent.SetEvent;
  // a concurrent ThreadPollingWakeupOne/Events may have incremented a counter
  // just after our LockedReset32() above, then failed its TryLock because we
  // were still holding fWakeupSafe: its request would be lost (e.g. fWakeupOne
  // stuck to 1 with no thread notified) until the next epoll event - which
  // never comes on an idle server with R0 in WaitForEver, so the server would
  // accept() new connections but never process them
  if ((fWakeupOne <> 0) or
      (fWakeupEvents <> 0)) and
     fWakeupSafe.TryLock then
    ThreadPollingWakeupLocked; // process the request(s) we may have missed
end;

{$endif USE_WINIOCP}


{ TAsyncServer }

constructor TAsyncServer.Create(const aPort: RawUtf8;
  const OnStart, OnStop: TOnNotifyThread; aConnectionClass: TAsyncConnectionClass;
  const ProcessName: RawUtf8; aLog: TSynLogClass;
  aOptions: TAsyncConnectionsOptions; aThreadPoolCount: integer);
begin
  fSockPort := aPort;
  fMaxConnections := 7777777; // huge number for sure
  fMaxPending := 10000;       // fair enough for pending requests
  fMaxTlsPending := 10000;    // unfinished TLS sessions, not worker slots
  fProcessName := Join(['=AW:', ProcessName]); // for DoExecute main thread
  inherited Create(OnStart, OnStop, aConnectionClass, ProcessName, aLog,
    aOptions, aThreadPoolCount);
  fTlsHandshakeLimit := fThreadPoolCount;
  {$ifndef USE_WINIOCP}
  if fThreadReadPoll <> nil then
    dec(fTlsHandshakeLimit); // polling thread is not a processing thread
  {$endif USE_WINIOCP}
  fTlsHandshakeLimit := fTlsHandshakeLimit shr 1;
  if fTlsHandshakeLimit = 0 then
    fTlsHandshakeLimit := 1;
  // binding will be done in Execute
end;

constructor TAsyncServer.CreateRelay(const aPort: RawUtf8;
  const aUpstream: TNetAddr; const aProcessName: RawUtf8; aLog: TSynLogClass;
  aThreadPoolCount: integer);
begin
  if not (aUpstream.Family in [nfIP4, nfIP6]) or
     (aUpstream.Port = 0) then
    EAsyncConnections.RaiseUtf8('%.CreateRelay: invalid upstream address', [self]);
  fRelayUpstream := aUpstream;
  Create(aPort, nil, nil, TAsyncRelayConnection, aProcessName, aLog,
    [acoRelayWork], aThreadPoolCount);
end;

procedure TAsyncServer.WaitStarted(seconds: integer);
var
  tix: Int64;
begin
  if self = nil then
    EAsyncConnections.RaiseUtf8(
      'TAsyncServer.WaitStarted(%) with self=nil', [seconds]);
  tix := mormot.core.os.GetTickCount64 + seconds * 1000; // never wait forever
  repeat
    if Terminated then
      exit;
    case fExecuteState of
      esRunning:
        exit;
      esFinished:
        EAsyncConnections.RaiseUtf8('%.Execute aborted as %',
          [self, fExecuteMessage]);
    end; // loop during esNotStarted / esBinding states
    SleepHiRes(1); // warning: waits typically 1-15 ms on Windows
    if mormot.core.os.GetTickCount64 > tix then
      EAsyncConnections.RaiseUtf8(
        '%.WaitStarted % timeout after % seconds',
          [self, ToText(fExecuteState)^, seconds]);
  until false;
end;

{$ifdef USE_WINIOCP}
procedure TAsyncServer.Shutdown;
begin
  if fFlag2 <> 0 then
    exit; // use this counter to avoid duplicated calls
  inc(fFlag2);
  Terminate; // prevent rearming AcceptEx
  if fServer <> nil then
    fServer.Close; // shutdown the socket to unlock Accept() in Execute
  inherited Shutdown; // eventually release all associated threads and sockets
end;
{$else}
procedure TAsyncServer.Shutdown;
var
  i: PtrInt;
  ev: TNetEvents;
  touchandgo: TNetSocket; // paranoid ensure Accept() is released
begin
  if fFlag2 <> 0 then // fFlag1 used by TAsyncConnections.Shutdown
    exit;             // use this counter to avoid duplicated calls
  inc(fFlag2);
  if fSockets <> nil then
    fSockets.fTerminated := true; // shutdown ASAP
  Terminate;
  for i := 0 to high(fThreads) do
    with fThreads[i] do
      if not Terminated then
      begin
        Terminate;
        if fEvent <> nil then
          fEvent.SetEvent;
      end;
  if fServer.SockIsDefined then
  begin
    touchandgo := fServer.ReleaseSocket; // unlock Accept() in DoExecute
    if Assigned(touchandgo) then
    begin
      if fSocketsEpoll then
      begin
        // subscribe this writable socket to release epoll_wait() in all threads
        fSockets.fRead.Subscribe(touchandgo, [pseWrite], {tag=}0);
        fSockets.fWrite.Subscribe(touchandgo, [pseWrite], {tag=}0);
        ev := touchandgo.WaitFor(100, [neRead, neError]);
        DoLog(sllTrace, 'Shutdown epoll WaitFor=%', [byte(ev)], self);
        SleepHiRes(1);
      end;
      touchandgo.ShutdownAndClose(false);  // release the AW thread
    end;
    fServer.Close;    // shutdown the socket after epoll is notified
  end;
  inherited Shutdown; // eventually release all associated threads and sockets
end;
{$endif USE_WINIOCP}

destructor TAsyncServer.Destroy;
var
  endtix: Int64;
begin
  endtix := mormot.core.os.GetTickCount64 + 10000; // never wait forever
  Shutdown;
  //DoLog(sllTrace, 'Destroy before inherited', [], self);
  inherited Destroy;
  if fExecuteState = esRunning then
  begin
    DoLog(sllTrace, 'Destroy before sleep', [], self);
    repeat
      SleepHiRes(1); // wait for Execute to be finalized (unlikely)
    until (fExecuteState <> esRunning) or
          (mormot.core.os.GetTickCount64 > endtix);
    DoLog(sllTrace, 'Destroy waited until %', [ToText(fExecuteState)^], self);
  end;
  FreeAndNilSafe(fServer);
  FreeAndNil(fBanned);
  DoLog(sllTrace, 'Destroy finished', [], self);
end;

procedure TAsyncServer.OnTlsAccepted(Sender: TPollAsyncConnection);
begin
  if Assigned(fServer.TLS.OnSelectCredential) then
  begin
    Sender.fTlsHostIndex := Sender.fSecure.GetServerName(Sender.fTlsServerName);
    if (Sender.fTlsServerName = '') or
       (Sender.fTlsHostIndex <= 0) then
      EAsyncConnections.RaiseUtf8('%.Missing negotiated virtual host', [self]);
  end;
  if acoAuditLog in fOptions then
    DoAuditLog('AfterAccept conn=% check=tls result=ok host=%',
      [Sender.fHandle, Sender.fTlsHostIndex], Sender);
  if acoVerboseLog in fOptions then
    DoLog(sllTrace, 'AfterAccept % %',
      [Sender.fSocket, Sender.fSecure.GetCipherName], Sender);
end;

procedure TAsyncServer.OnFirstReadDoTls(Sender: TPollAsyncConnection);
begin
  // the added HTTP port shares this poller but is always plain TCP
  if Sender.HasFlag(fHttp10Port) then
    exit;
  try
    if (fServer = nil) or
       (Sender.fSecure <> nil) then
      EAsyncConnections.RaiseUtf8('Unexpected %.OnFirstReadDoTls', [self]);
    if not fServer.TLS.Enabled then
    begin
      fGC1.Safe.Lock; // load certificates once from first connected thread
      try
        if not fServer.TLS.Enabled then
          fServer.DoTlsAfter(cstaBind);
      finally
        fGC1.Safe.UnLock;
      end;
    end;
    Sender.fSecure := NewNetTls;
    if Sender.fSecure = nil then
      EAsyncConnections.RaiseUtf8('%.Missing TLS provider', [self]);
    if Sender.HasFlagFast(fTlsPending) and
       (Sender.fSecure.GetAcceptState <> tasUnsupported) then
    begin
      Sender.fSecure.AfterAccept(Sender.fSocket, fServer.TLS, nil, nil, true,
        Sender.fTlsDeadline);
      exit; // the immediately following Receive() advances the handshake
    end;
    // retain the old blocking-provider protection until its backend is async
    if InterlockedIncrement(fTlsHandshakeCount) > fTlsHandshakeLimit then
    begin
      InterlockedDecrement(fTlsHandshakeCount);
      EAsyncConnections.RaiseUtf8('%.Too many TLS handshakes', [self]);
    end;
    try
      Sender.fSecure.AfterAccept(Sender.fSocket, fServer.TLS, nil, nil, false,
        Sender.fTlsDeadline);
      OnTlsAccepted(Sender);
      if Sender.ClearFlag(fTlsPending) then
        LockedDec32(@fSockets.fTlsPendingCount);
    finally
      InterlockedDecrement(fTlsHandshakeCount);
    end;
  except
    if not Sender.HasFlagFast(fTlsPending) and
       (acoAuditLog in fOptions) then
      DoAuditLog('AfterAccept conn=% check=tls result=fail',
        [Sender.fHandle], Sender);
    if Sender.fSecure <> nil then
      Sender.fSecure.SocketClosed;
    Sender.fSocket.SetLinger(-1);
    raise;
  end;
end;

procedure TAsyncServer.SetExecuteState(State: THttpServerExecuteState);
begin
  fExecuteState := State;
  DoLog(sllInfo, 'Execute: State=%', [ToText(State)^], self);
end;

{$ifdef USE_WINIOCP}
  {.$define IOCP_ACCEPT_PREALLOCATE_SOCKETS}
  // was reported to be more stable/scaling by some experts, but not our tests
{$endif USE_WINIOCP}

function TAsyncServer.ProcessAcceptedConnection(var client: TNetSocket;
  const remote: TNetAddr; aHttp10Port: boolean; var aStart: Int64): boolean;
var
  connection: TAsyncConnection;
  len: integer; // should be integer
  res: TNetResult;
  deadline: Int64;
begin
  deadline := 0;
  if not aHttp10Port and
     (acoEnableTls in fOptions) then
    deadline := NetTlsAcceptDeadline(fServer.TLS.AcceptTimeoutMS);
  result := false; // = continue to next accept() in TAsyncServer.DoExecute
  // ensure we could accept this IP address
  if fBanned.IsBanned(remote) then
  begin
    if acoVerboseLog in fOptions then
      DoLog(sllTrace, 'Execute: ban=%', [remote.IP4Short], self);
    len := ord(HTTP_BANIP_RESPONSE[0]);
    client.Send(@HTTP_BANIP_RESPONSE[1], len);
    client.ShutdownAndClose({rdwr=}false);
    client := nil;
    exit;
  end;
  // check tracked connections before admitting secondary HTTP, TLS and relay sockets
  if ((aHttp10Port or
       (fRelayUpstream.Family <> nfUnknown) or
       (acoEnableTls in fOptions)) and
      (fConnectionCount >= fMaxConnections)) or
     {$ifdef USE_WINIOCP}
     (fSockets.fIocpRecvSend.Count > fMaxConnections) then
     {$else}
     (fSockets.fRead.Count > fMaxConnections) or
     (fSockets.fRead.Pending > fMaxPending) then
     {$endif USE_WINIOCP}
  begin
    client.ShutdownAndClose({rdwr=}false);
    client := nil;
    DoLog(sllDebug, 'Execute: Accept() failed as too many connections', [], self);
    SleepStep(aStart);
    exit;
  end;
  inc(fAccepted);
  aStart := 0; // reset sleep pace if no error
  if fRelayUpstream.Family = nfUnknown then
  begin
    // actually create a new TAsyncConnection instance
    if not ConnectionCreate(client, remote, connection) then
    begin
      client.ShutdownAndClose({rdwr=}false);
      client := nil;
      exit;
    end;
    client := nil; // ConnectionCreate transferred ownership
    if connection = nil then
      exit; // e.g. from TRtspOverHttpServer.ConnectionCreate
    if aHttp10Port then
      connection.SetFlag(fHttp10Port);
    connection.fTlsDeadline := deadline;
    if (deadline = 0) or
       (acoNoConnectionTrack in fOptions) then
      result := fSockets.Start(connection)
    else if (fMaxTlsPending > 0) and
            (fSockets.fTlsPendingCount >= fMaxTlsPending) then
    begin
      // only the TLS listener admits sessions; workers may release them
      if acoAuditLog in fOptions then
        DoAuditLog('AfterAccept conn=% check=tls result=capacity',
          [connection.fHandle], connection);
    end
    else
    begin
      // start may hand ownership to a worker before it returns:keep the
      // sweep from retiring its handle during the handoff, without holding
      // the connection registry lock across OnStart or socket registration
      LockedReset32(@fTlsStarting, connection.fHandle);
      try
        LockedInc32(@fSockets.fTlsPendingCount);
        connection.SetFlag(fTlsPending); // stop or successful accept releases it
        result := fSockets.Start(connection);
      finally
        if not result then
          ConnectionAbortAndNil(connection);
        LockedReset32(@fTlsStarting);
      end;
    end;
    if not result and
       (connection <> nil) then
      ConnectionAbortAndNil(connection);
  end
  else
    try
      res := DialTcpRelay(client, fRelayUpstream);
      if res <> nrOk then
        DoLog(sllDebug, 'Execute: relay dial failed as %', [_NR[res]], self);
    finally
      client.Close; // still owned here if dial rejected it before transfer
      client := nil;
    end;
end;

procedure TAsyncServer.DoExecute;
var
  {$ifdef USE_WINIOCP}
  waitms: cardinal;
  sub: PWinIocpSubscription;
  s: TNetSocket;
  e: TWinIocpEvent;
  wakeup: boolean;
  {$ifdef IOCP_ACCEPT_PREALLOCATE_SOCKETS}
  sockets: TNetSocketDynArray;
  socketsalloc: PtrInt;
  {$endif IOCP_ACCEPT_PREALLOCATE_SOCKETS}
  {$else}
  // in select/poll/epoll mode, this thread may do accept or accept+write
  err: integer;
  async: boolean;
  {$endif USE_WINIOCP}
  res: TNetResult;
  relay: boolean;
  bytes: cardinal;
  notif: TPollSocketResult;
  start: Int64;
  client: TNetSocket;
  sin: TNetAddr;
begin
  relay := fRelayUpstream.Family <> nfUnknown;
  {$ifdef USE_WINIOCP}
  waitms := INFINITE;
  if acoEnableTls in fOptions then
    waitms := 50 // pending TLS write readiness and absolute deadline sweep
  else if relay then
    waitms := 500; // raw relay listeners have no separate HTTP idle thread
  {$endif USE_WINIOCP}
  // Accept() incoming connections
  // and Send() output packets in the background if fExecuteAcceptOnly=false
  try
    // create and bind fServer to the expected TCP port
    SetExecuteState(esBinding);
    if acoEnableTls in fOptions then
    begin
      fSockets.OnFirstRead := OnFirstReadDoTls;
      fSockets.fOnTlsAccepted := OnTlsAccepted;
    end;
    // BIND + LISTEN (TLS is done later)
    fServer := TCrtSocket.Create(5000);
    if fLogClass <> nil  then
      fServer.OnLog := fLogClass.DoLog; // bind + TLS process
    fServer.BindPort(fSockPort, nlTcp, acoReusePort in fOptions);
    if not fServer.SockIsDefined then // paranoid check
      EAsyncConnections.RaiseUtf8('%.Execute: bind % failed', [self, fSockPort]);
    // the SO_LINGER=5 of BindPort() is inherited by accepted sockets on Linux:
    // close() could block its caller (e.g. AsyncResponseEnd) up to 5 seconds
    // with unacknowledged data - ask for a normal asynchronous close instead
    // (a client completing its handshake before this line still inherits it)
    fServer.Sock.SetLinger(-1);
    if Assigned(fSelectCredential) then
    begin
      fServer.TLS.OnSelectCredential := fSelectCredential;
      fServer.DoTlsAfter(cstaBind); // prepare TLS before accepting any connection
    end;
    {$ifdef USE_WINIOCP}
    fIocpAcceptSub := fIocpAccept.Subscribe(fServer.Sock, 0);
    if not fIocpAccept.PrepareNext('first', fIocpAcceptSub, wieAccept) then
      RaiseLastError('TAsyncServer.Execute: acceptex', EWinIocp);
    {$ifdef IOCP_ACCEPT_PREALLOCATE_SOCKETS}
    sockets := NewRawSockets(fServer.SocketFamily, nlTcp, 10000);
    socketsalloc := 0; // we have pre-allocated 10000 sockets
    {$endif IOCP_ACCEPT_PREALLOCATE_SOCKETS}
    {$else}
    async := (acoRelayWork in fOptions) and
             not fExecuteAcceptOnly;
    if not fExecuteAcceptOnly then
    begin
      // the owner must be wakeable even before the first incoming connection
      if async and
         (fServer.Sock.MakeAsync <> nrOk) then
        EAsyncConnections.RaiseUtf8('%.Execute: accept nonblocking', [self]);
      if fSockets.fWrite.Subscribe(fServer.Sock, [pseRead], {tag=}0) then
        fSockets.fWrite.PollForPendingEvents(0)
      else
        EAsyncConnections.RaiseUtf8('%.Execute: accept subscribe', [self]);
    end;
    {$endif USE_WINIOCP}
    // main socket accept/send processing loop
    SetExecuteState(esRunning);
    start := 0;
    while not Terminated do
    begin
      PQWord(@notif)^ := 0; // direct blocking accept() by default
      {$ifdef USE_WINIOCP}
      ProcessRelayWork;
      if acoEnableTls in fOptions then
        CheckTlsTimeouts;
      if relay then
        ProcessIdleTix(self, mormot.core.os.GetTickCount64);
      wakeup := false;
      sub := fIocpAccept.GetNext(waitms, e, bytes, @wakeup);
      if sub = nil then
        if wakeup or
           ((waitms <> INFINITE) and
            (not Terminated) and
            (not fIocpAccept.Terminated)) then
          continue // owner work or periodic TLS/relay sweep
        else
          break; // terminated
      try
      res := nrFatalError;
      case e of
        wieAccept:
          begin
            client := nil;
            // retrieve the completed accept
            if fIocpAccept.GetNextAccept(sub, client, sin) then
              res := nrOk;
            // do not re-arm if shutdown started after GetNext() returned
            if not Terminated then
            begin
              if fIocpAccept.Terminated then
              begin
                if client <> nil then
                  client.Close;
                break; // outer finally releases sub via FinishNext()
              end;
              // always re-arm AcceptEx after consuming its completion
              s := nil; // allocate in PrepareNext()
              {$ifdef IOCP_ACCEPT_PREALLOCATE_SOCKETS}
              if socketsalloc <= high(sockets) then
              begin
                s := sockets[socketsalloc];
                inc(socketsalloc);
              end;
              {$endif IOCP_ACCEPT_PREALLOCATE_SOCKETS}
              try
                if not fIocpAccept.PrepareNext(
                         'next', sub, wieAccept, nil, 0, s) then
                  if Terminated or
                     fIocpAccept.Terminated then
                  begin
                    // a rejected re-arm during shutdown is not an I/O error
                    if client <> nil then
                      client.Close;
                    break; // outer finally releases sub via FinishNext()
                  end
                  else
                    raise EWinIocp.Create(
                      'TAsyncServer.Execute: rearming AcceptEx failed');
              except
                // cannot continue accepting: release any client socket
                if client <> nil then
                begin
                  client.Close;
                  client := nil;
                end;
                raise;
              end;
            end;
            // prepare the accepted client only if initialization succeeded
            if res = nrOk then
            begin
              res := client.MakeAsync;
              if res <> nrOk then
              begin
                client.Close;
                client := nil;
              end;
            end;
          end;
        wieSend:
          begin
            // not from a socket, but relayed from TAsyncConnectionsThread.Execute
            SetRes(notif, sub^.Tag, [pseWrite]); // ProcessWrite() in this thread
            res := nrOk;
          end;
      end;
      if e = wieAccept then
      begin
      {$else}
      bytes := 0; // only set with IOCP (wieSend)
      if async then
      begin
        ProcessRelayWork;
        if not fSockets.fWrite.GetOne(1000, 'AW', notif) then
          continue;
      end;
      if ResToTag(notif) = 0 then // no tag = main accept()
      begin
        // could we Accept one or several incoming connection(s)?
        {DoLog(sllCustom1, 'Execute: before accepted=%', [fAccepted], self);}
        res := fServer.Sock.Accept(client, sin, {async=}true, @err);
        // = accept4() on Linux
      {$endif USE_WINIOCP}
        {DoLog(sllTrace, 'Execute: Accept(%)=% sock=% #% hi=%', [fServer.Port,
          _NR[res], pointer(client), fAccepted, fConnectionHigh], self);}
        // first check if the server was shut down
        if Terminated then
        begin
          if res = nrOk then
            client.ShutdownAndClose({rdwr=}false);
          break;
        end;
        // check if fServer.Sock.Accept() did return with a socket, or a timeout
        {if res = nrRetry then
          DoLog(sllCustom1, 'Execute: Accept(%) retry', [fServer.Port], self);}
        if res = nrRetry then // timeout
          continue;
        // handle any socket error in fServer.Sock.Accept()
        if res <> nrOK then
        begin
          // failure (too many clients?) -> wait and retry
          DoLog(sllDebug, 'Execute: Accept(%) failed as % %',
            [fServer.Port, _NR[res]
            {$ifndef USE_WINIOCP}, SystemErrorShort(err){$endif}], self);
          // progressive wait on socket error, including nrTooManyConnections
          SleepStep(start);
          continue;
        end;
        if not ProcessAcceptedConnection(client, sin, false, start) then
          continue;
        {$ifndef USE_WINIOCP}
        if (not async) and
           not fExecuteAcceptOnly then
        begin
          fServer.Sock.MakeAsync; // share thread with Writes
          async := true;
        end;
        {$endif USE_WINIOCP}
      end
      else
        // this was a pseWrite (wieSend) notification -> try send pending data
        // here connection = TObject(notif.tag)
        // - never executed if fExecuteAcceptOnly=true (POSIX THttpAsyncServer)
        fSockets.ProcessWrite(notif, bytes);
      {$ifdef USE_WINIOCP}
      finally
        fIocpAccept.FinishNext(sub);
      end;
      {$endif USE_WINIOCP}
    end;
  except
    on E: Exception do
    begin
      // callback exceptions should all be catched: so we assume that any
      // exception in mORMot code should be considered as fatal
      FormatUtf8('% [%]', [E, E.Message], fExecuteMessage);
      DoLog(sllWarning, 'Execute raised uncatched % -> terminate %',
        [PClass(E)^, fProcessName], self);
    end;
  end;
  DoLog(sllInfo, 'Execute: done AW %', [fProcessName], self);
  SetExecuteState(esFinished);
end;


{ TAsyncClient }

constructor TAsyncClient.Create(const aServer, aPort: RawUtf8; aClientsCount: integer;
  const OnStart, OnStop: TOnNotifyThread; aConnectionClass: TAsyncConnectionClass;
  const ProcessName: RawUtf8; aLog: TSynLogClass;
  aOptions: TAsyncConnectionsOptions; aThreadPoolCount: integer);
begin
  fThreadClients.Count := aClientsCount;
  fThreadClients.Address := aServer;
  fThreadClients.Port := aPort;
  fProcessName := Join(['=W:', ProcessName]); // for DoExecute main thread
  inherited Create(OnStart, OnStop, aConnectionClass, ProcessName,
    aLog, aOptions, aThreadPoolCount);
end;

procedure TAsyncClient.DoExecute;
var
  notif: TPollSocketResult;
  bytes: cardinal;
  {$ifdef USE_WINIOCP}
  e: TWinIocpEvent;
  sub: PWinIocpSubscription;
  wakeup: boolean;
  {$endif USE_WINIOCP}
begin
  try
    if fThreadClients.Count > 0 then
      while InterlockedDecrement(fThreadClients.Count) >= 0 do
        // will first connect some clients in this main thread
        ThreadClientsConnect;
    while not Terminated do
    begin
      ProcessRelayWork;
      {$ifdef USE_WINIOCP}
      wakeup := false;
      sub := fIocpAccept.GetNext(INFINITE, e, bytes, @wakeup);
      if sub = nil then
        if wakeup then
          continue
        else
          break; // terminated
      try
        if e <> wieSend then
          continue;
        SetRes(notif, sub^.Tag, [pseWrite]);
        fSockets.ProcessWrite(notif, bytes);
      finally
        fIocpAccept.FinishNext(sub);
      end;
      {$else}
      bytes := 0;
      if fSockets.fWrite.GetOne(1000, 'W', notif) and
         not Terminated then
        fSockets.ProcessWrite(notif, bytes);
      {$endif USE_WINIOCP}
    end;
    DoLog(sllInfo, 'Execute: done % C', [fProcessName], self);
  except
    on E: Exception do
      DoLog(sllWarning, 'Execute raised % -> terminate %',
        [PClass(E)^, fProcessName], self);
  end;
end;


{ ******************** THttpAsyncServer Event-Driven HTTP Server }

{ TAsyncPipeStream }

constructor TAsyncPipeStream.Create(aOwner: TAsyncConnections;
  aReader, aWriter: TConnectionAsyncHandle; aBufSize: cardinal);
begin
  inherited Create(aBufSize);
  fOwner := aOwner;
  fEndpoint[false] := aReader;
  fEndpoint[true] := aWriter;
  fOptions := [psoReadNonBlocking, psoWriteNonBlocking];
end;

procedure TAsyncPipeStream.Notify(wr: boolean);
begin
  if (fOwner <> nil) and (fEndpoint[wr] <> 0) then
    fOwner.ResumeConnection(fEndpoint[wr]);
end;

{ THttpAsyncConnection }

function THttpAsyncConnection.ReleaseReadMemoryOnIdle: PtrInt;
begin
  // caller made fRWSafe[0].TryLock
  result := inherited ReleaseReadMemoryOnIdle + // clean fRd memory
            fHttp.Head.Clear +
            fHttp.Process.Clear;
end;

procedure THttpAsyncConnection.OnAfterWriteSubscribe;
begin
  {$ifndef USE_WINIOCP}
  if fServer <> nil then
    if fOwner.fSockets.fWrite.SubscribeCount +
       fOwner.fSockets.fWrite.Count <= 1  then
     // release fExecuteEvent.WaitFor(msidle) in THttpAsyncServer
     fServer.fExecuteEvent.SetEvent;
  {$endif USE_WINIOCP}
end;


{ THttpAsyncClientConnection }

procedure THttpAsyncClientConnection.AfterCreate;
begin
  if fOwner.InheritsFrom(THttpAsyncConnections) then
    fServer := THttpAsyncConnections(fOwner).fAsyncServer;
  if (fServer <> nil) and
     (fServer.fCompressList.Algo <> nil) then
    fHttp.CompressList := @fServer.fCompressList;
  fHttp.ResetZero; // ready to process this HTTP request
  fHttp.State := hrsConnect;
  // inherited AfterCreate; // void parent method
end;

procedure THttpAsyncClientConnection.OnClose;
begin
  inherited OnClose;
  NotifyStateChange(hcsFailed); // ignored after any terminal state
end;

procedure THttpAsyncClientConnection.BeforeDestroy;
begin
  fHttp.ProcessDone; // ContentStream.Free
  // inherited BeforeDestroy; // void parent method
end;

function THttpAsyncClientConnection.OnRead: TPollAsyncSocketOnReadWrite;
var
  st: TProcessParseLine;
  previous: THttpRequestState;
begin
  // cut-down version of THttpAsyncServerConnection.OnRead
  if fTerminal then
  begin
    result := soClose; // no further HTTP response expected on this socket
    exit;
  end;
  if fOwner.options * [acoVerboseLog, acoNoLogRead] = [acoVerboseLog] then
    fOwner.fLogClass.Add.LogEscape(sllTrace,
      'OnRead %', [HTTP_STATE[fHttp.State]], fRd.Buffer, fRd.Len, self);
  result := soContinue;
  st.P := fRd.Buffer;
  st.Len := fRd.Len;
  repeat
    previous := fHttp.State;
    if not fHttp.ProcessRead(st, {returnOnStateChange=}true) then
      break; // not enough input
    if previous <> fHttp.State then
    begin
      result := NotifyStateChange(hcsReadStateChanged);
      if result <> soContinue then
        break;
    end;
    case fHttp.State of
      hrsGetBodyChunkedHexFirst,
      hrsGetBodyContentLengthFirst,
      hrsWaitProcessing:
        if not (nfHeadersParsed in fHttp.HeaderFlags) then
        begin
          // we just received command + all headers
          result := soClose;
          if not fHttp.ParseResponse(fResponseStatus) then
            break;
          fHttp.ParseHeaderFinalize;
          result := NotifyStateChange(hcsHeadersReceived);
          if result <> soContinue then
            break;
          if fHttp.State = hrsWaitProcessing then
            break;
          if IsHead(fHttp.CommandMethod) then
          begin
            // no body to wait for HEAD request (but OPTIONS may have one)
            fHttp.State := hrsWaitProcessing;
            break;
          end;
        end;
    end;
  until (fHttp.State = hrsWaitProcessing) or
        (fHttp.State >= hrsErrorPayloadTooLarge);
  fRd.Remove(fRd.Len - st.Len); // retain only the unconsumed suffix
  if result = soContinue then
    if fHttp.State = hrsWaitProcessing then
    begin
      result := NotifyStateChange(hcsFinished);
      if result <> soContinue then
        result := soClose;
      exit; // the consumer may close a successfully completed request
    end
    else if fHttp.State < hrsErrorPayloadTooLarge then
      exit
    else
      result := soClose;
  fOwner.DoLog(sllWarning, 'OnRead=%: state=%',
    [ToText(result)^, HTTP_STATE[fHttp.State]], self);
  NotifyStateChange(hcsFailed);
  result := soClose;
end;

function THttpAsyncClientConnection.PrepareRequestHeaders(
  exchange: THttpAsyncExchange): TPollAsyncSocketOnReadWrite;
begin
  // compute the request command and headers
  fHttp.Head.Reset;
  fHttp.Head.Append([
    fHttp.CommandMethod, ' /', fHttp.CommandUri, ' HTTP/1.1'#13#10 +
    'Host: ', fHttp.Host, #13#10]);
  if exchange = nil then
    fHttp.Head.AppendShort('Connection: Keep-Alive'#13#10)
  else if exchange.fUpgrade <> '' then
    fHttp.Head.Append(['Connection: Upgrade'#13#10'Upgrade: ',
      exchange.fUpgrade, #13#10])
  else if exchange.fKeepBackend then
    fHttp.Head.AppendShort('Connection: Keep-Alive'#13#10)
  else
    fHttp.Head.AppendShort('Connection: close'#13#10);
  if fHttp.Headers <> '' then
    fHttp.Head.Append([fHttp.Headers, #13#10]);
  if exchange <> nil then
  begin
    if exchange.fChunkedRequest then
      fHttp.Head.AppendShort('Transfer-Encoding: chunked'#13#10)
    else if exchange.fRequestLength >= 0 then
    begin
      fHttp.Head.AppendShort('Content-Length: ');
      fHttp.Head.Append(exchange.fRequestLength);
      fHttp.Head.AppendCRLF;
    end;
  end
  else if not fProxyHeaders then
    fHttp.Head.Append(['User-Agent: ', fHttp.UserAgent, #13#10]);
  if (exchange = nil) and
     ((fRequestBody <> '') or
      (fHttp.ContentType <> '')) then
  begin
    fHttp.Head.AppendShort('Content-Length: ');
    fHttp.Head.Append(length(fRequestBody));
    fHttp.Head.AppendCRLF;
  end;
  if fHttp.ContentType <> '' then
  begin
    fHttp.Head.Append(['Content-Type: ', fHttp.ContentType, #13#10]);
    fHttp.ContentType := ''; // next use belongs to the upstream response
  end;
  fHttp.Head.AppendCRLF; // end of header
  // allow customization
  fHttp.State := hrsSendHeaders;
  result := NotifyStateChange(hcsBeforeSendHeaders);
end;

function THttpAsyncClientConnection.AfterWrite: TPollAsyncSocketOnReadWrite;
var
  data: PByte;
  datalen: integer; // warning: datalen should be defined as integer, not PtrInt
  exchange: THttpAsyncExchange;
begin
  exchange := nil;
  if HasFlagFast(fHttpExchange) then
    exchange := THttpAsyncExchange(fRelay); // endpoint lock owns attachment
  repeat // just to avoid a goto
    result := soClose; // e.g. unexpected state
    case fHttp.State of
      hrsConnect:
        begin
          if not fOwner.fSockets.FinishConnect(self) then
            break; // report a refused connection before sending any HTTP header
          // setup any TLS communication once connected (if needed)
          if Assigned(fSecure) then
            try
              result := NotifyStateChange(hcsBeforeTlsHandshake);
              if result <> soContinue then
                break;
              fSocket.MakeBlocking;
              fSecure.AfterConnection(fSocket, fTls, fSecureHost);
              fSocket.MakeAsync;
              result := NotifyStateChange(hcsAfterTlsHandshake);
              if result <> soContinue then
                break;
            except
              break; // e.g. TLS handshake failure
            end;
          result := PrepareRequestHeaders(exchange);
          if result <> soContinue then
            break;
          // synchronous sending of headers
          data := fHttp.Head.Buffer;
          datalen := fHttp.Head.Len;
          fHttp.Head.Reset;
          if not fOwner.fSockets.RawWrite(self, data, datalen) then
            break;
          if datalen <> 0 then
          begin
            fWr.Append(data, datalen); // ProcessWrite owns the remaining bytes
            result := soContinue;
            exit;
          end;
        end;
      hrsSendHeaders:
        ; // ProcessWrite drained the pending request header
    else
      break;
    end;
    if exchange <> nil then
    begin
      fHttp.Headers := '';
      fHttp.Options := [hroHeadersUnfiltered, hroStrictFramingHeaders];
      fHttp.State := hrsGetCommand;
      if exchange.ClientHeadersSent(self) then
        result := soContinue
      else
        result := soClose;
      exit;
    end;
    if fRequestBody <> '' then
    begin
      // only after every header byte was accepted, including short IOCP sends
      data := pointer(fRequestBody);
      datalen := length(fRequestBody);
      if not fOwner.fSockets.RawWrite(self, data, datalen) then
        break;
      if datalen <> 0 then
        fWr.Append(data, datalen);
      fRequestBody := '';
      if datalen <> 0 then
      begin
        result := soContinue; // ProcessWrite will drain the unsent suffix
        exit;
      end;
    end;
    fHttp.Headers := '';
    fHttp.Options := [hroHeadersUnfiltered];
    fHttp.State := hrsGetCommand;
    result := NotifyStateChange(hcsAfterSendHeaders);
    if (result = soContinue) and
       fOwner.fSockets.SubscribeClientRead(self) then
    begin
      result := soDone;
      exit;
    end;
    break;
  until true;
  fOwner.DoLog(sllWarning, 'AfterWrite=%: state=%',
    [ToText(result)^, HTTP_STATE[fHttp.State]], self);
  NotifyStateChange(hcsFailed);
  result := soClose; // mandatory: let ProcessWrite close the connection
end;

function THttpAsyncClientConnection.NotifyStateChange(
  state: TOnHttpClientState; aStartFailed: boolean): TPollAsyncSocketOnReadWrite;
begin
  result := soContinue;
  if fTerminal then
    exit;
  if state in [hcsFinished, hcsFailed] then
  begin
    fTerminal := true; // before calling user code, even if not subscribed
    fStartFailed := aStartFailed;
  end;
  if Assigned(fOnStateChanged) and
     (state in fOnStateChange) then
    try
      result := fOnStateChanged(fSender, state, self);
    except
      result := soClose;
    end;
end;


{ THttpAsyncClientConnections }

constructor THttpAsyncClientConnections.Create(aOwner: TAsyncConnections;
  aConnectionTimeoutSec: integer);
begin
  fOwner := aOwner;
  fConnectionTimeoutMS := aConnectionTimeoutSec * 1000;
  fUserAgent := DefaultUserAgent(self);
end;

function THttpAsyncClientConnections.StartRequest(aSender: TObject;
  var aUrl: TUri; const aMethod, aHeaders: RawUtf8;
  const aDestFileName: TFileName; aTls: PNetTlsContext;
  const aOnStateChanged: TOnHttpClientAsync;
  aConnection: PHttpAsyncClientConnection;
  aOnStateChange: TOnHttpClientStates; const aBody: RawByteString;
  const aContentType: RawUtf8; aExchange: THttpAsyncExchange;
  aAddress: PNetAddr; aProxyHeaders: boolean; const aHost: RawUtf8): TNetResult;
var
  addr: TNetAddr;
  sock: TNetSocket;
  h: THandle;
  c: THttpAsyncClientConnection;
  tls: boolean;

  procedure HandleCleanup; // sub-function for FPC Win64-aarch64 compilation
  begin
    try
      c.NotifyStateChange(hcsFailed, {aStartFailed=}true);
      fOwner.DoLog(sllDebug, 'StartRequest(% %/%)=%',
        [aMethod, aUrl.Server, aUrl.Address, ToText(result)^], self);
    finally
      fOwner.ConnectionAbortAndNil(TAsyncConnection(c), sock);
      sock.ShutdownAndClose({rdwr=}false); // not transferred by ConnectionNew
      if (aDestFileName <> '') and
         not DeleteFile(aDestFileName) then
        fOwner.DoLog(sllLastError, 'StartRequest: DeleteFile(%) failed',
          [aDestFileName], self);
    end;
  end;

begin
  if aConnection <> nil then
    aConnection^ := nil;
  if (length(aBody) > MaxHttpInMemSize) or
     HasControlChars(pointer(aContentType), length(aContentType)) or
     HasControlChars(pointer(aHost), length(aHost)) or
     (PosExChar(' ', aHost) <> 0) then
  begin
    result := nrInvalidParameter;
    exit;
  end;
  // validate the input parameters
  if (fOwner = nil) or
     ((aOnStateChange <> []) and
      not Assigned(aOnStateChanged)) then
    result := nrNotImplemented
  else if (aMethod = '') or
          (aUrl.Server = '') then
    result := nrNotFound
  else if aExchange <> nil then
    if (aAddress = nil) or
       aUrl.Https or
       (aTls <> nil) or
       not (aUrl.Layer in [nlTcp, nlUnix]) then
      result := nrInvalidParameter
    else
    begin
      addr := aAddress^; // immutable, resolved during proxy configuration
      result := nrOk;
    end
  else
    result := addr.SetFrom(aUrl.Server, aUrl.Port, nlTcp);
  if result <> nrOk then
  begin
    fOwner.DoLog(sllDebug, 'StartRequest(% %/%)=%',
      [aMethod, aUrl.Server, aUrl.Address, ToText(result)^], self);
    exit;
  end;
  // create a new HttpAsyncClientConnection instance (and its socket)
  c := THttpAsyncClientConnection.Create(fOwner, addr){%H-};
  try
    c.fSender := aSender;
    c.fOnStateChange := aOnStateChange;
    c.fOnStateChanged := aOnStateChanged;
    result := nrNoSocket;
    if aExchange <> nil then
      sock := addr.NewSocket(aUrl.Layer)
    else
      sock := addr.NewSocket(nlTcp);
    if sock = nil then
      exit;
    result := sock.MakeAsync;
    if result <> nrOk then
      exit;
    result := nrRefused;
    if not fOwner.ConnectionNew(sock, c) then
      exit;
    sock := nil; // now owned by c; failure cleanup uses ConnectionAbort
    if aDestFileName <> '' then
    begin
      fOwner.DoLog(sllTrace, 'StartRequest(% %/%) %',
        [aMethod, aUrl.Server, aUrl.Address, aDestFileName], self);
      h := FileCreate(aDestFileName);
      if not ValidHandle(h) then
      begin
        result := nrInvalidParameter;
        exit;
      end;
      c.fHttp.ContentStream := // raise EOSException on invalid h
        TFileStreamEx.CreateFromHandle(h, aDestFileName);
      include(c.fHttp.ResponseFlags, rfContentStreamNeedFree);
    end;
    c.fRequestBody := aBody;
    c.fHttp.ContentType := aContentType;
    c.fHttp.CommandMethod := aMethod;
    c.fHttp.CommandUri := aUrl.Address;
    c.fHttp.UserAgent := fUserAgent;
    c.fProxyHeaders := aProxyHeaders or
                       (aExchange <> nil);
    if c.fProxyHeaders then
      c.fHttp.Headers := aHeaders // already filtered by the proxy, no lossy purge
    else if aHeaders <> '' then
      c.fHttp.Headers := PurgeHeaders(aHeaders, {trim=}true);
    c.fHttp.Head.Reserve(2048); // prepare for 2KB headers
    tls := (aTls <> nil) or aUrl.Https;
    if aHost <> '' then
      c.fHttp.Host := aHost // already parsed and validated by the caller
    else if (aExchange <> nil) and
            (aUrl.Layer = nlUnix) then
      c.fHttp.Host := 'localhost'
    else if aUrl.Port = DEFAULT_PORT[tls] then
      c.fHttp.Host := aUrl.Server
    else
      Join([aUrl.Server, ':', aUrl.Port], c.fHttp.Host);
    // optionally prepare for TLS
    result := nrNotImplemented;
    if tls then
    begin
      if aTls <> nil then
        c.fTls := aTls^;
      c.fSecure := NewNetTls;
      if c.fSecure = nil then
        exit;
      c.fSecureHost := aUrl.Server; // no port involved in SNI
    end;
    if aExchange <> nil then
    begin
      result := nrInvalidParameter;
      if not aExchange.BindEndpoint(c, ardReverse) then
        exit;
    end;
    // publish only after the request and its callbacks are initialized
    result := fOwner.fSockets.StartConnect(c, addr);
  finally
    if result <> nrOk then
      HandleCleanup
    else if aConnection <> nil then
      aConnection^ := c;
  end;
end;

procedure THttpAsyncClientConnections.Shutdown;
begin
end;


{ THttpAsyncServerConnection }

procedure THttpAsyncServerConnection.HttpInit;
begin
  if fRequest <> nil then
    fRequest.ClearVerifiedAuthentication;
  fResolvedForwardedFor := '';
  fHttp.ResetZero; // ready to process a new HTTP request
  fHttp.Host := ''; // request authority must never survive keep-alive reuse
  fHttp.State := hrsGetCommand; // just like fHttp.Reset: not hrsNoStateMachine
  // fHttp.Reset did clear the options of the previous request on this
  // kept-alive connection, e.g. hroHeadersUnfiltered from hsoHeadersUnfiltered
  fHttp.Options := fServer.fDefaultRequestOptions;
  if Assigned(fServer.fOnEarlyRequest) then
  begin
    SetFlag(fHttpProbe);
    fHttp.Options := fHttp.Options + [hroHeadersUnfiltered, hroStrictFramingHeaders];
  end;
  fHeadersSec := 0;
  fAfterResponseStart := 0;
  fBytesRecv := 0; // reset stats
  fBytesSend := 0;
end;

constructor THttpAsyncServerConnection.Create(aOwner: TAsyncConnections;
  const aRemoteIP: TNetAddr);
begin
  inherited Create(aOwner, aRemoteIP);
  SavePeerAddress(aRemoteIP);
end;

procedure THttpAsyncServerConnection.SavePeerAddress(const aRemoteIP: TNetAddr);
begin
  // accept()/AcceptEx() already supplied the address: reuse the text
  // formatted by inherited Create()/Recycle(), with no additional syscall
  fOriginalRemoteIP := fRemoteIP;
  FillChar(fPeer, SizeOf(fPeer), 0);
  fPeer.Family := aRemoteIP.Family;
  case fPeer.Family of
    nfIP4:
      fPeer.Ip4 := fRemoteIP4;
    nfIP6:
      if not aRemoteIP.IP6(fPeer.Ip6) then
        fPeer.Family := nfUnknown;
  end;
end;

function THttpAsyncServerConnection.GetPeerIP: RawUtf8;
begin
  result := fOriginalRemoteIP;
  case fPeer.Family of
    nfIP4:
      if result = '' then
        if fPeer.Ip4 = cLocalhost32 then
          result := IP4local
        else
          result := '0.0.0.0';
    nfIP6:
      // IP6Text() aliases ::1 to IPv4 loopback, and :: to empty
      if (result = '') or
         (pointer(result) = pointer(IP4local)) then
        if IpAddrIsLoopback(fPeer) then
          result := '::1'
        else
          result := '::';
  else
    result := '';
  end;
end;

procedure THttpAsyncServerConnection.AfterCreate;
begin
  fServer := (fOwner as THttpAsyncConnections).fAsyncServer;
  fHttp.Interning := fServer.fInterning;
  if fServer.fCompressList.Algo <> nil then
    fHttp.CompressList := @fServer.fCompressList;
  if fServer.fServerKeepAliveTimeOutSec <> 0 then // 0 = no keep alive
    fKeepAliveMaxSec := fServer.Async.fLastOperationSec +
                        fServer.fServerKeepAliveTimeOutSec;
  if hsoEnablePipelining in fServer.Options then
    fPipelineState := [pEnabled];
  HttpInit;
  // inherited AfterCreate; // void parent method
end;

function THttpAsyncServerConnection.HasProxyAffinity: boolean;
begin
  result := fProxyIdle <> nil; // caller owns the frontend endpoint lock
end;

function THttpAsyncServerConnection.AcquireProxyIdle(Take: boolean): THttpAsyncExchange;
begin
  result := nil;
  if fProxyIdle = nil then
    exit;
  fOwner.fRelayWorkSafe.Lock;
  result := fProxyIdle;
  if Take then
    fProxyIdle := nil // transfer the frontend's reference
  else if result <> nil then
    result.Retain;
  fOwner.fRelayWorkSafe.UnLock;
end;

procedure THttpAsyncServerConnection.DropProxyIdle;
var
  pair: THttpAsyncExchange;
begin
  pair := AcquireProxyIdle({Take=}true);
  if pair <> nil then
    try
      pair.Abort;
      fOwner.QueueRelayWork(pair, [arwClose]);
    finally
      pair.Release;
    end;
end;

procedure THttpAsyncServerConnection.CheckProxyIdle;
var
  pair: THttpAsyncExchange;
begin
  // called under the registry read lock: no endpoint lock or socket I/O here
  pair := AcquireProxyIdle;
  if pair <> nil then
    try
      fOwner.QueueRelayWork(pair, [arwReverseArm]);
    finally
      pair.Release;
    end;
end;

procedure THttpAsyncServerConnection.Recycle(const aRemoteIP: TNetAddr);
begin
  DropProxyIdle;
  inherited Recycle(aRemoteIP);
  SavePeerAddress(aRemoteIP); // the instance now belongs to a different socket
  if fRequest <> nil then
    fRequest.ClearVerifiedAuthentication;
  fResolvedForwardedFor := '';
  fAfterResponseStart := 0;
  fHttp.Reset;
  if fServer <> nil then
  begin
    if fServer.fServerKeepAliveTimeOutSec <> 0 then
      fKeepAliveMaxSec := fServer.Async.fLastOperationSec +
                          fServer.fServerKeepAliveTimeOutSec;
    fPipelineState := fPipelineState * [pEnabled];
  end;
end;

function THttpAsyncServerConnection.VerifiedClientCertificate(Subject: PRawUtf8): RawByteString;
begin
  if fSecure = nil then
  begin
    result := '';
    if Subject <> nil then
      Subject^ := '';
  end
  else
    result := fSecure.VerifiedClientCertificate(Subject);
end;

function THttpAsyncServerConnection.GetConnectionOpaque: PHttpServerConnectionOpaque;
begin
  if fConnectionID = fHandle then
    result := @fConnectionOpaque
  else
    result := nil; // local fConnectionOpaque is clearly invalid
end;

procedure THttpAsyncServerConnection.BeforeDestroy;
begin
  DropProxyIdle;
  fHttp.ProcessDone; // ContentStream.Free - before THttpPartials.Remove()
  if Assigned(fServer) and
     Assigned(fServer.fProgressiveRequests) and
     (rfProgressiveStatic in fHttp.ResponseFlags) then
    fServer.DoProgressiveRequestFree(fHttp);
  FreeAndNil(fRequest);
  // inherited BeforeDestroy; // void parent method
end;

function THttpAsyncServerConnection.FlushPipelinedWrite: TPollAsyncSocketOnReadWrite;
var
  P: PByte;
  PLen: integer; // warning: PLen should be defined as integer, not PtrInt
begin
  result := soContinue;
  exclude(fPipelineState, pWrite);
  PLen := fWr.Len;
  if PLen = 0 then
    exit;
  P := fWr.Buffer;
  if not fOwner.fSockets.RawWrite(self, P, PLen) or
     (PLen <> 0) then // PLen<>0 if OS sending buffer is full
  begin
    fOwner.DoLog(sllWarning, 'OnRead: pipelined send error', [], self);
    result := soClose;
  end;
  fWr.Reset; // we could reuse the buffer
end;

procedure THttpAsyncServerConnection.OnClose;
begin
  inherited OnClose; // set fClosed flag
  DropProxyIdle;
  if ClearFlag(fProcessing) then // if not properly done in AfterWrite
    if Assigned(fServer) then
      LockedDec32(@fServer.fCurrentProcess);
end;

procedure THttpAsyncServerConnection.BeforeProcessRead;
var
  endtix: Int64;
begin
  // ensure any previous request is actually finished (possible with IOCP only)
  if fHttp.State <> hrsSendBody then
    exit;
  // possible race condition of ProcessWrite() in a background thread
  // - when the client is making a lot of requests on the loopback (i.e. only
  // tests, not production) - should not appear with normal network latency
  endtix := mormot.core.os.GetTickCount64 + 50; // on Windows Sleep() maybe too quick
  repeat
    fOwner.DoLog(sllWarning, 'OnRead(%): wait for background W', [Socket], self);
    SleepHiRes(5); // may wait any time < 16ms
  until (fHttp.State <> hrsSendBody) or
        (mormot.core.os.GetTickCount64 > endtix);
end;

function THttpAsyncServerConnection.OnRead: TPollAsyncSocketOnReadWrite;
var
  before: PtrInt;
begin
  if not HasFlagFast(fHttpReadOnce) then
  begin
    result := ProcessHttpInput;
    // a first pipe response may have switched to one-shot reads and already
    // completed synchronously: don't lose the buffered pipelined input
    if (result <> soContinue) or
       not HasFlagFast(fHttpReadOnce) or
       (fHttp.State <> hrsGetCommand) or
       (fRd.Len = 0) then
      exit;
  end;
  SetFlag(fHttpParsing);
  try
    repeat
      before := fRd.Len;
      result := ProcessHttpInput;
    until (result <> soContinue) or HasFlagFast(fHttpExchange) or
          (fHttp.State <> hrsGetCommand) or
          (fRd.Len = 0) or
          (fRd.Len >= before);
  finally
    ClearFlag(fHttpParsing);
  end;
end;

function THttpAsyncServerConnection.ResumeHttpRead(Buffered, CheckTls: boolean): boolean;
var
  mode: TPollSocketsSubscribeMode;
begin
  result := true;
  if HasAnyFlag([fRelayActive, fHttpReadArmed]) or
     (fHttp.State in [hrsWaitAsyncProcessing .. hrsResponseDone]) then
    exit; // response completion (or the next pair) owns continuation
  if (Buffered and
      (fRd.Len <> 0)) or
     HasFlagFast(fHttpResumeRead) or
     (CheckTls and
      (fSecure <> nil) and
      (fSecure.ReceivePending > 0)) then
  begin
    // the outermost UnlockRelay publishes a handle on the existing reader pool:
    // never run an unrelated ordinary handler recursively on the writer
    SetFlag(fHttpResumeOnUnlock);
    exit;
  end;
  ClearFlag(fHttpResumeOnUnlock);
  mode := psmReadOnce;
  {$ifdef USE_WINIOCP}
  if fIocpSub <> nil then
  {$else}
  if HasFlagFast(fSubRead) then
  {$endif USE_WINIOCP}
    mode := psmReadRearm;
  SetFlag(fHttpReadArmed); // publish ownership before an immediate completion
  result := fOwner.fSockets.SetReadInterest('http resume', self, mode);
  if not result then
    ClearFlag(fHttpReadArmed);
  {$ifndef USE_WINIOCP}
  if result and
     (mode = psmReadOnce) and
     (fOwner.fThreadReadPoll <> nil) then
    // AfterWrite may add the first read subscription from the writer while
    // R0 is in its idle WaitForEver (no read sockets). epoll_ctl alone won't
    // wake that event; publish the subscription before waking R0, just as
    // TAsyncConnectionsSockets.SubscribeClientRead does.
    fOwner.fThreadReadPoll.fEvent.SetEvent;
  {$endif USE_WINIOCP}
end;

function ReadHttpInput(c: TAsyncConnection; ReadReady: boolean): TNetResult;
var
  temp: array[0..ASYNC_RELAY_SLOT_SIZE - 1] of byte;
  n: integer;
begin
  n := SizeOf(temp);
  if not ReadReady then
  begin
    result := nrRetry;
    if c.fSecure = nil then
      exit;
    n := c.fSecure.ReceivePending;
    if n <= 0 then
    begin
      if n < 0 then
        result := nrClosed;
      exit;
    end;
    if n > SizeOf(temp) then
      n := SizeOf(temp);
  end;
  result := c.Recv(@temp, n);
  if result <> nrOk then
    exit;
  if n <= 0 then
    result := nrClosed
  else
  begin
    c.fRd.Append(@temp, n);
    inc(c.fOwner.fSockets.fReadCount);
    inc(c.fOwner.fSockets.fReadBytes, n);
  end;
end;

function THttpAsyncServerConnection.ProcessResume(Sender: TSynThread): boolean;
begin
  result := true;
  if HasFlagFast(fRelayActive) then
    exit;
  if (fHttp.State = hrsSendBody) and
     (hosNonBlocking in fHttp.ContentStreamOptions) then
  begin
    result := fOwner.fSockets.ResumeWrite(self);
    exit;
  end;
  if fHttp.State in [hrsWaitAsyncProcessing .. hrsResponseDone] then
    exit;
  fReadThread := Sender;
  if fRd.Len <> 0 then
  begin
    result := OnRead = soContinue;
    if not result or HasFlagFast(fRelayActive) or
       (fHttp.State in [hrsWaitAsyncProcessing .. hrsResponseDone]) then
      exit;
  end;
  case ReadHttpInput(self, ClearFlag(fHttpResumeRead)) of
    nrOk:
      begin
        result := OnRead = soContinue;
        if result then
          result := ResumeHttpRead(false);
      end;
    nrRetry:
      result := ResumeHttpRead(false, false);
  else
    result := false;
  end;
end;

function THttpAsyncServerConnection.ProcessHttpInput: TPollAsyncSocketOnReadWrite;
var
  st: TProcessParseLine;
  previous: THttpRequestState;
begin
  if fOwner.options * [acoVerboseLog, acoNoLogRead] = [acoVerboseLog] then
    fOwner.fLogClass.Add.LogEscape(sllTrace,
      'OnRead %', [HTTP_STATE[fHttp.State]], fRd.Buffer, fRd.Len, self);
  result := soClose;
  if (fServer = nil) or
     (fOwner.fSockets = nil) then
    fHttp.State := hrsErrorMisuse
  else if fServer.fShutdownInProgress then
    fHttp.State := hrsErrorShutdownInProgress
  else if (hroDiscardBody in fHttp.Options) and
          (fServer.Async.fLastOperationSec > fHeadersSec) then
  begin
    // do not let an unauthenticated peer slowly trickle an unwanted body
    fServer.IncStat(grTimeout);
    result := DoReject(HTTP_TIMEOUT);
  end
  else
  begin
    previous := fHttp.State;
    // use the HTTP state machine to asynchronously parse fRd input
    result := soContinue;
    if fHttp.Head.Buffer = nil then
     fHttp.Head.Reserve(fServer.HeadersDefaultBufferSize); // preallocate once
    st.P := fRd.Buffer;
    st.Len := fRd.Len;
    // process one request (or several in case of pipelined input/output)
    while fHttp.ProcessRead(st, {returnOnStateChange=}false) do
    begin
      // handle main steps change
      case fHttp.State of
        hrsGetBodyChunkedHexFirst,
        hrsGetBodyContentLengthFirst:
          // received command + all headers
          if not (nfHeadersParsed in fHttp.HeaderFlags) then
            result := DoHeaders;
        hrsWaitProcessing:
          // received command + all headers + body (if any)
          begin
            // detect pipelined GET input
            if st.Len <> 0 then // there are still data in the input read buffer
              if (fPipelineState = [pEnabled]) and // no pWrite yet
                 not HasFlagFast(fHttpReadOnce) and // serialize resumed requests
                 (fKeepAliveMaxSec > 0) and
                 not (hfConnectionClose in fHttp.HeaderFlags) then
                // DoRequest should gather output in fWr
                include(fPipelineState, pWrite);
                // note: if hsoEnablePipelining is not set, will continue
            // = DoHeader (if needed) + call fServer.DoRequest() callback
            result := DoRequest;
          end
      else
        begin
          fOwner.DoLog(sllWarning, 'OnRead: close connection after % (before=%)',
            [HTTP_STATE[fHttp.State], HTTP_STATE[previous]], self);
          if (rfAsynchronous in fHttp.ResponseFlags) and
             (previous in [hrsSendChunked, hrsSendChunkedEnd, hrsResponseDone]) then
            result := soClose // don't send another HTTP response within the stream
          else
            case fHttp.State of
              hrsErrorPayloadTooLarge:
                if (hroDiscardBody in fHttp.Options) and
                   (fHttp.ContentMaxSize <> fServer.MaximumAllowedContentLength) then
                  // internal drain budget exhausted: close, but don't ban
                  result := DoReject(HTTP_UNAUTHORIZED, fHttp.BearerToken)
                else
                  result := DoReject(HTTP_PAYLOADTOOLARGE);
              hrsErrorContentStreamWrite: // e.g. ENOSPC on spool file
                result := DoReject(HTTP_INSUFFICIENTSTORAGE);
            else
              result := DoReject(HTTP_BADREQUEST);
            end;
        end;
      end;
      if HasFlagFast(fHttpExchange) then
        break; // the paired-work owner consumes the remaining parser tail
      if HasFlagFast(fHttpReadOnce) and
         (fHttp.State in [hrsWaitAsyncProcessing .. hrsResponseDone]) then
        break; // retained input is not part of this outstanding response
      if pWrite in fPipelineState then
      begin
        if fWr.Len > 128 shl 10 then
          // flush when got more than 128KB of pending output
          if FlushPipelinedWrite <> soContinue then
            result := soClose;
        if (result <> soContinue) or
           (fHttp.State in [hrsWaitAsyncProcessing, hrsUpgraded]) then
          break; // rejected, async or upgraded
      end
      else if (result <> soContinue) or
              (fHttp.State in [hrsGetCommand, hrsWaitAsyncProcessing, hrsUpgraded]) then
        break; // rejected, authenticated, async or upgraded
      previous := fHttp.State;
    end;
    // no more available input
    if pWrite in fPipelineState then // time to flush the pipelined responses
       if FlushPipelinedWrite <> soContinue then
         result := soClose;
    if fHttp.State = hrsGetHeaders then
      if HasFlagFast(fHttpProbe) and
         (fHttp.Head.Len + st.Len > fServer.HeadersMaximumSize) then
        result := DoReject(HTTP_PAYLOADTOOLARGE)
      else if (fHeadersSec = 0) and
         (fServer.HeaderRetrieveAbortDelay >= 1000) then
        // start measuring time for receiving the headers
        fHeadersSec := fServer.Async.fLastOperationSec +
                       fServer.HeaderRetrieveAbortDelay div 1000
      else if (fHeadersSec > 0) and
              (fServer.Async.fLastOperationSec > fHeadersSec) then
      begin
        // 408 HTTP error after Server.HeaderRetrieveAbortDelay ms
        fOwner.DoLog(sllWarning, 'OnRead: Header TimeOut', [], self);
        fServer.IncStat(grTimeout);
        result := DoReject(HTTP_TIMEOUT);
      end
      else if fHttp.Head.Len > fServer.HeadersMaximumSize then
      begin
        // 413 HTTP error when headers > Server.HeadersMaximumSize
        fOwner.DoLog(sllWarning, 'OnRead: Head.Len=%', [fHttp.Head.Len], self);
        result := DoReject(HTTP_PAYLOADTOOLARGE);
      end;
    {fOwner.DoLog(sllCustom2, 'OnRead % result=%', [HTTP_STATE[fHttp.State], ord(result)], self);}
    // finalize the memory buffers
    if (st.Len = 0) or
       (result = soClose) then
      fRd.Reset // all input processed (usual and nominal case)
    else
      fRd.Remove(st.P - fRd.Buffer);  // keep remaining input for next time
  end;
end;

function THttpAsyncServerConnection.AfterWrite: TPollAsyncSocketOnReadWrite;
var
  hrp: THttpRequestProcessBody;
begin
  result := soClose; // on error, shutdown and clear the connection
  if HasFlag(fHttp10Port) then
    exit; // single HTTP/1.0 callback response: always close after write
  if fOwner.fSockets = nil then
    fHttp.State := hrsErrorMisuse;
  if fHttp.State in [hrsGetBodyChunkedHexFirst .. hrsSendChunkedEnd] then
  begin
    // interim "100 Continue", delayed response or an open chunked response
    result := soContinue;
    if fHttp.State <> hrsSendChunkedEnd then
      exit; // more data may be supplied by the producer
    // end was requested while a frame was pending: the output is now drained
    fHttp.State := hrsResponseDone;
    if not (rfHttp10 in fHttp.ResponseFlags) and
       (PCardinal(fHttp.CommandMethod)^ <> HEAD_32) then
    begin
      fWr.Append(@LAST_CHUNK, SizeOf(LAST_CHUNK));
      exit; // send the terminator, then AfterWrite will finalize the response
    end;
    result := soClose; // HTTP/1.0 or HEAD: no terminating chunk
  end;
  // compute next step
  if fHttp.State = hrsSendBody then
  begin
    // use the HTTP state machine to fill fWr with outgoing body chunk
    hrp := fServer.DoProcessBody(fHttp, fWr, fOwner.fSockets.fSendBufferSize);
    if acoVerboseLog in fOwner.fOptions then
      fOwner.DoLog(sllTrace, 'AfterWrite ProcessBody=% ContentLength=% Wr=%',
        [ToText(hrp)^, fHttp.ContentLength, fWr.Len], self);
    case hrp of
      hrpSend: // background sending
        begin
          result := soContinue;
          exit;
        end;
      hrpWait: // not yet available
        begin
          if hosNonBlocking in fHttp.ContentStreamOptions then
            result := soDone // producer resumes this connection, no timer
          else
          begin
            fServer.fExecuteEvent.SetEvent; // progressive file retry
            result := soWaitWrite;
          end;
          exit;
        end;
    end; // hrpAbort, hrpDone will check hrsResponseDone
  end;
  // if we reached here, we are either finished or failed
  if Assigned(fServer.fProgressiveRequests) and
     (rfProgressiveStatic in fHttp.ResponseFlags) then
    fServer.DoProgressiveRequestFree(fHttp);
  fHttp.ProcessDone;   // ContentStream.Free
  fHttp.Process.Reset; // keep storage until reuse or ReleaseReadMemoryOnIdle
  if ClearFlag(fProcessing) then
    LockedDec32(@fServer.fCurrentProcess);
  if Assigned(fServer.fOnAfterResponse) then
    DoAfterResponse;
  if fHttp.State <> hrsResponseDone then
  begin
    fOwner.DoLog(sllWarning, 'AfterWrite: unexpected %',
      [HTTP_STATE[fHttp.State]], self);
    exit; // return soClose
  end;
  // state = hrsResponseDone: whole headers (+ body) outgoing content were sent
  if fRequest <> nil then
    fRequest.InContent := ''; // don't keep the completed input body on keep-alive
  if acoVerboseLog in fOwner.fOptions then
    fOwner.DoLog(sllTrace, 'AfterWrite Done=% ContentLength=% Wr=% Flags=%',
      [fRespStatus, fHttp.ContentLength, fWr.Len, ToText(fHttp.HeaderFlags)], self);
  if hfConnectionClose in fHttp.HeaderFlags then
    exit; // return soClose
  // kept alive connection -> reset the HTTP parser and continue
  fHttp.Reset;
  HttpInit;
  result := soContinue;
  if HasFlagFast(fHttpReadOnce) and
     not HasFlagFast(fHttpParsing) then
    if not ResumeHttpRead(true) then
      result := soClose;
end;

function THttpAsyncServerConnection.DecodeHeaders: integer;
begin
  // support optional Basic/Digest authentication
  if (hfHasAuthorization in fHttp.HeaderFlags) and
     (fServer.Authorize <> hraNone) then
  begin
    if fServer.Authorization(fHttp, fConnectionID) = asrMatch then
      include(fRequestFlags, hsrAuthorized)
    else if fServer.Async.fLastOperationSec shr 2 = fAuthRejectSec then
    begin
      // 403 HTTP error (and close connection) on wrong attemps within 4 seconds
      result := HTTP_FORBIDDEN;
      exit;
    end
    else
      // 401 HTTP_UNAUTHORIZED to ask for credentials and renew after 4 seconds
      // (ConnectionID may have changed in-between)
      fAuthRejectSec := fServer.Async.fLastOperationSec shr 2;
  end;
  // by default, continue the request process
  result := HTTP_SUCCESS;
  if (fServer.MaximumAllowedContentLength > 0) and
     (fHttp.ContentLength > fServer.MaximumAllowedContentLength) then
    // 413 HTTP error if requested payload is too big (default is 0 = no limit)
    result := HTTP_PAYLOADTOOLARGE
  else if (hsoRejectBotUserAgent in fServer.Options) and
          (fHttp.UserAgent <> '') and
          IsHttpUserAgentBot(fHttp.UserAgent) then
    // implement early hsoRejectBotUserAgent detection as 418 I'm a teapot
    result := HTTP_TEAPOT
  else if Assigned(fServer.OnBeforeBody) then
    // custom validation (e.g. missing/invalid URL or BearerToken)
    result := fServer.OnBeforeBody(
      fHttp.CommandUri, fHttp.CommandMethod, fHttp.Headers, fHttp.ContentType,
      fRemoteIP, fHttp.BearerToken, fHttp.ContentLength, fRequestFlags);
end;

function THttpAsyncServerConnection.DoReject(status: integer;
  const ExtraHeader: RawUtf8; E: Exception): TPollAsyncSocketOnReadWrite;
var
  len, sent: integer; // should not be PtrInt
  www, keepalive, sentok: boolean;
  headers: RawUtf8;
begin
  result := soClose;
  if acoAuditLog in fOwner.fOptions then
    fOwner.DoAuditLog('DoReject conn=% status=%',
      [fHandle, status], self);
  if status = HTTP_TEAPOT then // from hsoRejectBotUserAgent
  begin
    len := ord(HTTP_BANIP_RESPONSE[0]);
    if pWrite in fPipelineState then
      fWr.Append(@HTTP_BANIP_RESPONSE[1], len)
    else
      Send(@HTTP_BANIP_RESPONSE[1], len); // 418 I'm a teapot
  end
  else
  begin
    // an authentication challenge does not imply a complete HTTP request
    keepalive := (fHttp.State = hrsWaitProcessing) and
                 not (hfConnectionClose in fHttp.HeaderFlags) and
                 (fKeepAliveMaxSec <> 0) and
                 (fServer.Async.fLastOperationSec <= fKeepAliveMaxSec);
    headers := ExtraHeader;
    if (status = HTTP_UNAUTHORIZED) and
       not keepalive then
      headers := headers + 'Connection: close'#13#10;
    www := fServer.ComputeRejectBody(fHttp.Content, fConnectionID, status, headers, E);
    len := length(fHttp.Content);
    if www and // www=true for grWwwAuthenticate / 401
       (fHttp.CommandMethod = 'HEAD') then
    begin
      // HEAD has no response body, even for an authentication challenge
      sent := PosEx(#13#10#13#10, RawUtf8(fHttp.Content), 1);
      if sent <> 0 then
        len := sent + 3
      else
        keepalive := false;
    end;
    sentok := true;
    if pWrite in fPipelineState then
      fWr.Append(pointer(fHttp.Content), len) // preserve response order
    else
    begin
      sent := len;
      sentok := (Send(pointer(fHttp.Content), sent) = nrOK) and
                (sent = len);
      if not sentok then
        keepalive := false; // never reuse after a truncated response
    end;
    fRespStatus := status;
    if www then
    begin
      fServer.IncStat(grWwwAuthenticate);
      if not keepalive then
        include(fHttp.HeaderFlags, hfConnectionClose);
      if not sentok then
        fAfterResponseStart := 0;
      fHttp.State := hrsResponseDone;
      result := AfterWrite;
      exit;
    end;
    // these are complete HTTP responses even though the socket will close:
    // log while the parsed request is still available, as in pipelined DoResponse
    if sentok and
       ((status = HTTP_UNAUTHORIZED) or
        (status = HTTP_NOTFOUND) or
        (status = HTTP_MISDIRECTED_REQUEST)) and
       Assigned(fServer.fOnAfterResponse) then
    begin
      fHttp.State := hrsResponseDone;
      DoAfterResponse;
    end;
  end;
  fServer.IncStat(grRejected);
  fHttp.State := hrsErrorRejected;
  if (hsoBan40xIP in fServer.Options) and
     not IsUrlFavIcon(pointer(fHttp.CommandUri)) and
     fServer.Async.Banned.ShouldBan(status, fRemoteIP4) then
  begin
    if acoVerboseLog in fOwner.fOptions then
      fOwner.DoLog(sllTrace, 'DoReject(%): BanIP(%) %',
        [status, fRemoteIP, fServer.Async.Banned], self);
    fServer.IncStat(grBanned);
  end;
end;

function THttpAsyncServerConnection.DoBodyDownload: TPollAsyncSocketOnReadWrite;
var
  strm: TStream;
  fn: TFileName; // managed local variables are on purpose in this sub-method
  len: Int64;
begin
  result := soContinue;
  len := fHttp.ContentLength;
  if hfTransferChunked in fHttp.HeaderFlags then
    len := -1; // a chunked body size is not known in advance
  strm := fServer.fOnBodyDownload(fHttp.CommandUri, fHttp.CommandMethod,
    fHttp.Headers, fHttp.ContentType, fRemoteIP, len);
  if strm = nil then
    exit; // in-memory Content buffering
  if fHttp.ContentEncoding <> nil then
  begin
    // a streamed body does not support Content-Encoding: compression
    fn := '';
    if strm.InheritsFrom(TFileStreamEx) then
      fn := TFileStreamEx(strm).FileName;
    strm.Free;
    if fn <> '' then
      DeleteFile(fn); // remove the (void) spool file
    result := DoReject(HTTP_UNSUPPORTEDMEDIATYPE,
      'Accept-Encoding: identity'#13#10);
  end
  else
  begin
    // ProcessRead will download the body into this stream
    fHttp.ContentStream := strm; // freed by ProcessDone/Reset on abort
    include(fHttp.ResponseFlags, rfContentStreamNeedFree);
    if strm.InheritsFrom(TFileStreamEx) then
      fHttp.SetContentInputName(TFileStreamEx(strm));
  end;
end;

const
  HTTP_CONTINUE_RESPONSE: TShort31 = 'HTTP/1.1 100 Continue'#13#10#13#10;
  // keep authentication handshakes, but never drain an arbitrarily large body
  HTTP_AUTH_DRAIN_MAX = 1 shl 20;
  HTTP_AUTH_DRAIN_SECONDS = 5;

function THttpAsyncServerConnection.PrepareExchange: boolean;
begin
  if pWrite in fPipelineState then
    result := FlushPipelinedWrite = soContinue
  else
    result := fWr.Len = 0; // never overwrite an outstanding IOCP write
end;

function THttpAsyncServerConnection.DoEarlyRequest: integer;
var
  op: PHttpServerConnectionOpaque;
begin
  // Keep the normal body/Prepare path intact for a declined route. fixme
  op := GetConnectionOpaque;
  if fRequest = nil then
  begin
    fRequest := fServer.fRequestClass.Create(fServer,
      fConnectionID, fReadThread, fHandle, fRequestFlags, op);
    fRequest.Connection := self;
  end
  else
    fRequest.Recycle(fConnectionID, fReadThread, fHandle, fRequestFlags, op);
  fRequest.PrepareDirect(fHttp.CommandUri, fHttp.CommandMethod, fHttp.Headers,
    '', fHttp.ContentType, fRemoteIP);
  result := fServer.fOnEarlyRequest(fRequest);
end;

function HttpParseHostAuthorityFailed(const host, expected: RawUtf8): boolean;
var
  name, port: RawUtf8; // sub-function with local variables
begin
  // SNI is immutable for this connection: compare every request, including
  // pipelined and kept-alive requests, before any route or body is processed
  result := not (HttpParseHostAuthority(host, name, port) and
                 IdemPropNameU(name, expected));
end;

function THttpAsyncServerConnection.DoHeaders: TPollAsyncSocketOnReadWrite;
var
  status: integer;
  len: integer; // warning: len should be defined as integer, not PtrInt
  p: PByte;
begin
  // finalize and validate the headers
  result := soClose;
  if nfHeadersParsed in fHttp.HeaderFlags then
    exit;
  if not fHttp.ParseCommand then
  begin
    if hroStrictRequestHost in fHttp.Options then
      result := DoReject(HTTP_BADREQUEST);
    exit;
  end;
  if Assigned(fServer.fOnAfterResponse) then
    QueryPerformanceMicroSeconds(fAfterResponseStart);
  fConnectionID := fHandle; // ID is local socket handle by default
  fRequestFlags := HTTP_TLS_FLAGS[Assigned(fSecure)] +
                   HTTP_UPG_FLAGS[hfConnectionUpgrade in fHttp.HeaderFlags] +
                   HTTP_10_FLAGS[rfHttp10 in fHttp.ResponseFlags];
  // never inherit a resolved address from a previous keep-alive request
  if pointer(fRemoteIP) <> pointer(fOriginalRemoteIP) then
    fRemoteIP := fOriginalRemoteIP;
  if fTlsHostIndex <> 0 then
    if HttpParseHostAuthorityFailed(fHttp.Host, fTlsServerName) then
    begin
      fKeepAliveMaxSec := 0;
      if acoAuditLog in fOwner.fOptions then
        fOwner.DoAuditLog('DoHeaders conn=% check=host-sni result=fail',
          [fHandle], self);
      result := DoReject(HTTP_MISDIRECTED_REQUEST, 'Connection: close'#13#10);
      exit;
    end;
  if (hroStrictRequestHost in fHttp.Options) and
     not (rfHttp10 in fHttp.ResponseFlags) and
     (fHttp.Host = '') then
  begin
    result := DoReject(HTTP_BADREQUEST); // HTTP/1.1 requires Host
    exit;
  end;
  if HasFlagFast(fHttpProbe) and
     (fHttp.Head.Len > fServer.HeadersMaximumSize) then
  begin
    result := DoReject(HTTP_PAYLOADTOOLARGE);
    exit; // reject before any route callback or upstream connect
  end;
  fHttp.ParseHeaderFinalize;
  if HasFlagFast(fHttp10Port) and
     Assigned(fServer.fOnHttp10Request) then
  begin
    // answer after parsing headers, without a request object or body read
    fServer.IncStat(grHeaderReceived);
    FastAssignNew(fHttp.Content);
    fServer.fOnHttp10Request(fHttp); // set response in fHttp.Content
    if fHttp.Content = '' then
      fHttp.Content := 'HTTP/1.0 404 Not Found'#13#10'Connection: close'#13#10 +
                       'Content-Length: 0'#13#10#13#10;
    // the writer owns this single response, even if input was pipelined
    exclude(fPipelineState, pWrite);
    fHttp.State := hrsWaitAsyncProcessing;
    SetFlag(fHttpReadOnce); // pause reads until the writer closes the connection
    if fOwner.fSockets.WriteNoClose(self,
         pointer(fHttp.Content), length(fHttp.Content), 1000) then
      result := soContinue; // AfterWrite closes once all output is sent
    exit;
  end;
  fServer.ParseRemoteIPConnID(fHttp.Headers, fRemoteIP, fConnectionID,
    {ResolveIP=}not Assigned(fServer.fOnResolveRemoteIP));
  if Assigned(fServer.fOnResolveRemoteIP) then
    fServer.fOnResolveRemoteIP(self, fHttp.Headers, fRemoteIP,
      fResolvedForwardedFor);
  // immediate reject of clearly invalid requests
  status := DecodeHeaders; // may handle hfConnectionUpgrade when overriden
  if status <> HTTP_SUCCESS then
  begin
    fHttp.SetBearerTokenAsHeaderOnReject(status);
    if (status <> HTTP_UNAUTHORIZED) or
       ((fHttp.BearerToken = '') and
        (fServer.Authorize = hraNone)) or
       not (fHttp.State in [hrsGetBodyChunkedHexFirst, hrsGetBodyContentLengthFirst]) or
       (hfConnectionClose in fHttp.HeaderFlags) or
       (hfExpect100 in fHttp.HeaderFlags) or
       (fKeepAliveMaxSec = 0) or
       (fServer.Async.fLastOperationSec > fKeepAliveMaxSec) or
       (fHttp.ContentLength > HTTP_AUTH_DRAIN_MAX) then
    begin
      // immediate rejection, also for authentication with no safe drain
      result := DoReject(status, {extraHeader=}fHttp.BearerToken);
      exit;
    end;
    // drain the framed body without allocating, copying or decompressing it
    fHttp.ContentStream := TFakeWriterStream.Create;
    include(fHttp.ResponseFlags, rfContentStreamNeedFree);
    include(fHttp.Options, hroDiscardBody);
    fHeadersSec := fServer.Async.fLastOperationSec + HTTP_AUTH_DRAIN_SECONDS;
  end;
  // initialize the per-request budget before OnEarlyRequest: a route may
  // lower it for both fixed-length and cumulative chunked request bodies
  fHttp.ContentMaxSize := fServer.MaximumAllowedContentLength;
  // now THttpAsyncServerConnection.OnRead can get the body
  fServer.IncStat(grHeaderReceived);
  result := soContinue;
  if (status = HTTP_SUCCESS) and
     Assigned(fServer.fOnEarlyRequest) and
     (fHttp.State <> hrsUpgraded) then
  begin
    ClearFlag(fHttpProbe);
    status := DoEarlyRequest;
    if status <> 0 then
    begin
      if status <> HTTP_ASYNCRESPONSE then
      begin
        // preserve the actual early callback headers, notably route challenges
        fRequest.RespStatus := status;
        if Assigned(fServer.OnPrepareResponseHeaders) and
           not fServer.OnPrepareResponseHeaders(fRequest, fHttp) then
        begin
          status := HTTP_SERVERERROR;
          fRequest.OutCustomHeaders := '';
        end;
        if (status <> HTTP_SERVERERROR) and
           (fRequest.AuthenticationOpaque <> nil) and
           (fHttp.ResponseHeaders <> '') then
          fRequest.SetOutCustomHeader([fHttp.ResponseHeaders]);
        fHttp.ResponseHeaders := fRequest.OutCustomHeaders;
        AppendHeaderCRLF(fHttp.ResponseHeaders);
        if (status = HTTP_UNAUTHORIZED) and
           (fHttp.ResponseHeaders <> '') and
           IdemPChar(pointer(fHttp.ResponseHeaders), WWW_AUTHENTICATE) and
           (fHttp.State in [hrsGetBodyChunkedHexFirst, hrsGetBodyContentLengthFirst]) and
           not (hfConnectionClose in fHttp.HeaderFlags) and
           not (hfExpect100 in fHttp.HeaderFlags) and
           (fKeepAliveMaxSec <> 0) and
           (fServer.Async.fLastOperationSec <= fKeepAliveMaxSec) and
           (fHttp.ContentLength <= HTTP_AUTH_DRAIN_MAX) then
        begin
          // same bounded drain as a listener-wide authentication challenge
          fHttp.BearerToken := fHttp.ResponseHeaders;
          fHttp.ContentStream := TFakeWriterStream.Create;
          include(fHttp.ResponseFlags, rfContentStreamNeedFree);
          include(fHttp.Options, hroDiscardBody);
          fHeadersSec := fServer.Async.fLastOperationSec + HTTP_AUTH_DRAIN_SECONDS;
          if (fHttp.ContentMaxSize <= 0) or
             (fHttp.ContentMaxSize > HTTP_AUTH_DRAIN_MAX) then
            fHttp.ContentMaxSize := HTTP_AUTH_DRAIN_MAX;
          exit;
        end;
        result := DoReject(status, fHttp.ResponseHeaders);
      end
      else if not HasFlagFast(fHttpExchange) then
        result := soClose; // callback must have installed a real owner
      exit;
    end;
    status := HTTP_SUCCESS; // no early route: unchanged normal body path
  end;
  if not (fHttp.State in [hrsGetBodyChunkedHexFirst, hrsGetBodyContentLengthFirst]) then
    exit;
  // implement Expect: 100-Continue for a framed request body
  if hfExpect100 in fHttp.HeaderFlags then
  begin
    if (pWrite in fPipelineState) and
       (FlushPipelinedWrite <> soContinue) then
    begin
      result := soClose;
      exit;
    end;
    // client waits for the server to parse the headers and return 100
    // before sending the request body: send this interim response at once
    // from this thread, as DoResponse() does for the final response, so that
    // it is never pending behind the final response (e.g. with acoWritePollOnly
    // when the client sends the body without waiting), and AfterWrite() is
    // not called for it
    p := @HTTP_CONTINUE_RESPONSE[1];
    len := ord(HTTP_CONTINUE_RESPONSE[0]);
    if not fServer.fAsync.fSockets.RawWrite(self, p, len) then
    begin
      result := soClose; // socket closed or broken
      exit;
    end;
    if (len <> 0) and // OS buffer was full (paranoid): finish in ProcessWrite
       not fServer.fAsync.fSockets.WriteNoClose(self, p, len, {timeout=}1000) then
    begin
      result := soClose; // let outer OnRead() close the connection
      exit;
    end;
  end;
  // keep the budget selected by OnEarlyRequest for the body parser
  if status <> HTTP_SUCCESS then
  begin
    if (fHttp.ContentMaxSize <= 0) or
       (fHttp.ContentMaxSize > HTTP_AUTH_DRAIN_MAX) then
      fHttp.ContentMaxSize := HTTP_AUTH_DRAIN_MAX;
    exit; // never call OnBodyDownload for rejected content
  end;
  // OnBodyDownload callback can supply a stream for the body - even for HEAD
  if not (hfConnectionUpgrade in fHttp.HeaderFlags) and
     Assigned(fServer.fOnBodyDownload) then
    result := DoBodyDownload;
end;


{ THttpAsyncExchange }

function THttpAsyncExchange.BindEndpoint(c: TAsyncConnection;
  d: TAsyncRelayDirection): boolean;
var
  owner: TAsyncConnections;
begin
  result := false;
  owner := c.fOwner;
  if (owner = nil) or owner.Terminated or
     not (acoRelayWork in owner.fOptions) or
     (acoNoConnectionTrack in owner.fOptions) then
    exit;
  if not c.HasFlag(fRegistered) then
    owner.ConnectionAdd(c); // first POSIX read may precede registration
  owner.fRelayWorkSafe.Lock;
  try
    if owner.Terminated or owner.fRelayWorkClosed or
       (c.fSocket = nil) or c.HasAnyFlag([fClosed, fSeparateWLock]) or
       (c.fWr.Len <> 0) or
       (c.fRelay <> nil) or
       (fEndpoint[d] <> 0) or
       ((fWorkOwner <> nil) and
        (fWorkOwner <> owner)) then
      exit;
    fWorkOwner := owner;
    fEndpoint[d] := c.Handle;
    Retain;
    c.fRelay := self;
    c.SetFlag(fRelayUnlock);
    c.SetFlag(fRelayAttached);
    c.ClearFlag(fHttpReadArmed);
    c.ClearFlag(fHttpResumeRead);
    c.ClearFlag(fHttpResumeOnUnlock);
    c.SetFlag(fHttpExchange);
    c.SetFlag(fRelayActive); // readiness dispatch only, not raw relay I/O
    result := true;
  finally
    owner.fRelayWorkSafe.UnLock;
  end;
end;

function THttpAsyncExchange.Start(Front: THttpAsyncServerConnection;
  var Url: TUri; const Addr: TNetAddr; const Headers, Upgrade, Host: RawUtf8;
  Affinity: boolean): cardinal;
var
  res: TNetResult;
begin
  result := HTTP_BADGATEWAY;
  try
    if (Front = nil) or
       not (Front.fHttp.State in [hrsGetBodyContentLengthFirst,
         hrsGetBodyChunkedHexFirst, hrsWaitProcessing]) or
       ((hfTransferChunked in Front.fHttp.HeaderFlags) and
        (not Affinity or
         (Upgrade <> '') or
         (rfHttp10 in Front.fHttp.ResponseFlags))) or
       (Affinity and
        (Url.Https or
         (Url.Layer <> nlTcp))) or
       ((Upgrade = '') and
        (hfConnectionUpgrade in Front.fHttp.HeaderFlags)) or
       ((Upgrade <> '') and
        (not HttpTokenValid(pointer(Upgrade), length(Upgrade)) or
         (Front.fHttp.ContentLength > 0) or
         (rfHttp10 in Front.fHttp.ResponseFlags) or
         (hfExpect100 in Front.fHttp.HeaderFlags))) or
       not (nfHeadersParsed in Front.fHttp.HeaderFlags) or
       not (hroStrictFramingHeaders in Front.fHttp.Options) then
    begin
      result := HTTP_BADREQUEST;
      exit;
    end;
    fTimeoutSec := Front.fServer.fServerKeepAliveTimeOutSec;
    if fTimeoutSec = 0 then
      fTimeoutSec := 30;
    fProgressSec := Front.fOwner.fLastOperationSec;
    fUpgrade := Upgrade;
    fAffinity := Affinity;
    fWaitingReuse := Front.HasProxyAffinity;
    fChunkedRequest := hfTransferChunked in Front.fHttp.HeaderFlags;
    fRequestLength := Front.fHttp.ContentLength;
    fFlags := []; // initialize before publishing the exchange
    if not fChunkedRequest and
       (fRequestLength <= 0) then
      include(fFlags, fRequestDone);
    if rfHttp10 in Front.fHttp.ResponseFlags then
      fFlags := fFlags + [fHttp10, fCloseFront]
    else if (Upgrade <> '') or
            (hfConnectionClose in Front.fHttp.HeaderFlags) or
            (Front.fKeepAliveMaxSec = 0) or
            (Front.fOwner.fLastOperationSec > Front.fKeepAliveMaxSec) then
      include(fFlags, fCloseFront);
    fKeepBackend := Affinity and
                    not (fCloseFront in fFlags);
    if Affinity then
    begin
      fReuseHost := Host;
      if fReuseHost = '' then
        if Url.Port = DEFAULT_PORT[false] then
          fReuseHost := Url.Server
        else
          Join([Url.Server, ':', Url.Port], fReuseHost);
      // a route path is not part of the origin identity: never cross an
      // authority, resolved address or virtual Host boundary when reusing
      fOriginKey := Join([Url.Server, #0, Url.Port, #0, Addr.IPWithPort, #0, fReuseHost]);
      if fWaitingReuse then
      begin
        fReuseUri := Url.Address;
        fReuseHeaders := Headers;
      end;
    end;
    if (hfExpect100 in Front.fHttp.HeaderFlags) and
       not (fRequestDone in fFlags) then
      fHead := HTTP_CONTINUE_RESPONSE;
    // any earlier response must precede the claimed request
    if not Front.PrepareExchange then
    begin
      result := HTTP_ASYNCRESPONSE; // DoHeaders will close, not send a new status
      exit;
    end;
    if not BindEndpoint(Front, ardForward) then
      exit;
    result := HTTP_ASYNCRESPONSE;
    Front.SetFlag(fHttpReadOnce);
    {$ifndef USE_WINIOCP}
    if Front.HasFlagFast(fSubRead) and
       not Front.fOwner.fSockets.SetReadInterest('http exchange', Front, psmReadPause) then
    begin
      Abort;
      Front.fOwner.QueueRelayWork(self, [arwClose]);
      exit;
    end;
    {$endif USE_WINIOCP}
    // IOCP: the current read notification has already been consumed - normal
    // ProcessRead exit skips its rearm when the endpoint has been claimed
    if not Front.SetFlag(fProcessing) then
      LockedInc32(@Front.fServer.fCurrentProcess);
    if fWaitingReuse then
    begin
      // only the writer transfers the old endpoint to this fresh exchange
      if not Front.fOwner.QueueRelayWork(self, [arwForwardArm]) then
        Abort;
      exit;
    end;
    res := Front.fServer.Clients.StartRequest(nil, Url, Front.fHttp.CommandMethod,
      Headers, '', nil, nil, nil, [], '', '', self, @Addr, {aProxyHeaders=}true, Host);
    if res <> nrOk then
    begin
      fSafe.Lock;
      include(fSharedFlags, fBackendClosed);
      fSafe.UnLock;
      if not Front.fOwner.QueueRelayWork(self, [arwClose]) then
        Abort;
    end
    else if not Front.fOwner.QueueRelayWork(self, [arwForwardArm]) then
      Abort; // also wake the writer for the newly published connect
  finally
    Release; // consume the creator reference; attachments/work retain the pair
  end;
end;

procedure THttpAsyncExchange.Progress;
begin
  fSafe.Lock;
  fProgressSec := fWorkOwner.fLastOperationSec;
  fSafe.UnLock;
end;

procedure THttpAsyncExchange.CheckIdle(nowsec: cardinal);
var
  expired: boolean;
begin
  fSafe.Lock;
  expired := (not fAborted) and
             (not (fTimedOut in fSharedFlags)) and
             (integer(nowsec - fProgressSec) >= integer(fTimeoutSec));
  if expired then
    include(fSharedFlags, fTimedOut); // writer decides whether a final HTTP status is still safe
  fSafe.UnLock;
  if expired and
     not fWorkOwner.QueueRelayWork(self, [arwClose]) then
    Abort;
end;

function THttpAsyncExchange.EndpointClosed(aConnection: TAsyncConnection): boolean;
begin
  if aConnection.Handle = fEndpoint[ardForward] then
    Abort
  else
  begin
    fSafe.Lock;
    include(fSharedFlags, fBackendClosed);
    fSafe.UnLock;
  end;
  result := aConnection.fOwner.QueueRelayWork(self, [arwClose]);
  if not result then
    Abort;
end;

function THttpAsyncExchange.ClientHeadersSent(c: THttpAsyncClientConnection): boolean;
begin
  fSafe.Lock;
  include(fSharedFlags, fConnected);
  fProgressSec := fWorkOwner.fLastOperationSec;
  fSafe.UnLock;
  result := c.fOwner.QueueRelayWork(self, [arwForwardArm, arwReverseArm]);
  if not result then
    Abort;
end;

function THttpAsyncExchange.SlotEmpty(d: TAsyncRelayDirection): boolean;
begin
  fSafe.Lock;
  result := fSlot[d].State = arsEmpty;
  fSafe.UnLock;
end;

function THttpAsyncExchange.Arm(c: TAsyncConnection;
  d: TAsyncRelayDirection): boolean;
var
  mode: TPollSocketsSubscribeMode;
begin
  result := true;
  if d in fArmed then
    exit;
  mode := psmReadOnce;
  {$ifdef USE_WINIOCP}
  if c.fIocpSub <> nil then
  {$else}
  if c.HasFlagFast(fSubRead) then
  {$endif USE_WINIOCP}
    mode := psmReadRearm;
  include(fArmed, d);
  result := c.fOwner.fSockets.SetReadInterest('http exchange', c, mode);
  if not result then
  begin
    exclude(fArmed, d);
    EndpointClosed(c);
  end;
end;

procedure THttpAsyncExchange.MakeHead(Status: integer; Length: Int64;
  const Headers: RawUtf8; Interim: boolean);
var
  head: TRawByteStringBuffer;
begin
  head.Reset;
  if fHttp10 in fFlags then
    head.AppendShort('HTTP/1.0 ')
  else
    head.AppendShort('HTTP/1.1 ');
  head.Append999(Status);
  head.Append(' ');
  if Status = 101 then
    head.AppendShort('Switching Protocols')
  else
    head.Append(mormot.core.text.StatusCodeToText(Status)^);
  head.AppendCRLF;
  if Headers <> '' then
  begin
    head.Append(Headers);
    head.AppendCRLF;
  end;
  if not Interim then
  begin
    fStatus := Status;
    if fFlags * [fChunkedResponse, fHttp10] = [fChunkedResponse] then
      head.AppendShort('Transfer-Encoding: chunked'#13#10)
    else if (Length >= 0) and
            not (fChunkedResponse in fFlags) then
    begin
      head.AppendShort('Content-Length: ');
      head.Append(Length);
      head.AppendCRLF;
    end;
    if fUpgraded in fFlags then
      head.Append(['Connection: Upgrade'#13#10'Upgrade: ', fUpgrade, #13#10])
    else if fCloseFront in fFlags then
      head.AppendShort('Connection: close'#13#10);
    include(fFlags, fFinalStarted); // do not emit a second final status after queuing this
  end;
  head.AppendCRLF;
  head.AsText(fHead);
  fHeadOffset := 0;
end;

function THttpAsyncExchange.ErrorHeaders: RawUtf8;
begin
  result := '';
end;

procedure THttpAsyncExchange.GatewayError(Status: integer);
begin
  if (fFinalStarted in fFlags) or
     (fHeadOffset <> 0) then
  begin
    Abort; // never insert a new status within a final or partial interim header
    exit;
  end;
  fFlags := fFlags + [fStopUpload, fCloseFront, fResponseDone];
  MakeHead(Status, 0, ErrorHeaders);
end;

function THttpAsyncExchange.ReadHeaders(c: THttpAsyncClientConnection;
  out Yielded: boolean): boolean;
var
  len: Int64;
  status: integer;
  noBody: boolean;
  st: TProcessParseLine;
  headers, method: RawUtf8;
begin
  Yielded := false;
  result := false;
  st.P := c.fRd.Buffer;
  st.Len := c.fRd.Len;
  if st.Len = 0 then
  begin
    result := true;
    exit;
  end;
  // the shared HTTP state machine stops at the body boundary; no second parser
  c.fHttp.ProcessRead(st, false);
  c.fRd.Remove(c.fRd.Len - st.Len);
  if (c.fHttp.State >= hrsErrorPayloadTooLarge) or
     (c.fHttp.Head.Len > c.fServer.HeadersMaximumSize) or
     ((c.fHttp.State in [hrsGetCommand, hrsGetHeaders]) and
      (c.fRd.Len + c.fHttp.Head.Len > c.fServer.HeadersMaximumSize)) then
    exit;
  if c.fHttp.State in [hrsGetCommand, hrsGetHeaders] then
  begin
    result := true; // need more header input
    exit;
  end;
  if not (c.fHttp.State in [hrsGetBodyContentLengthFirst,
       hrsGetBodyChunkedHexFirst, hrsWaitProcessing]) then
    exit;
  // the proxy class owns status/Upgrade/header policy. ParseResponse is generic
  if not ResponseHeaders(c.fHttp, status, headers) then
    exit;
  c.fResponseStatus := status;
  if status = 101 then
  begin
    if (fUpgrade = '') or
       (c.fHttp.ContentLength >= 0) or
       (hfTransferChunked in c.fHttp.HeaderFlags) then
      exit;
    include(fFlags, fUpgraded);
    MakeHead(status, -1, headers);
    Yielded := true;
    result := fWorkOwner.QueueRelayWork(self, [arwForwardArm, arwReverseArm]);
    exit;
  end;
  if status < HTTP_SUCCESS then
  begin
    // 100 is handled locally; 103 may be forwarded without a body
    if not (status in [100, 103]) or
       (c.fHttp.ContentLength >= 0) or
       (hfTransferChunked in c.fHttp.HeaderFlags) then
      exit;
    if status = 103 then
      MakeHead(status, -1, headers, true);
    method := c.fHttp.CommandMethod;
    c.fHttp.Reset;
    c.fHttp.CommandMethod := method;
    c.fHttp.Options := [hroHeadersUnfiltered, hroStrictFramingHeaders];
    c.fHttp.State := hrsGetCommand;
    Yielded := true;
    result := fWorkOwner.QueueRelayWork(self, [arwReverseArm]);
    exit;
  end;
  if fAffinity and
     ((hfConnectionClose in c.fHttp.HeaderFlags) or
      not IdemPChar(pointer(c.fHttp.CommandUri), 'HTTP/1.1 ')) then
    include(fFlags, fCloseFront); // never replace a lost connection-bound session
  len := c.fHttp.ContentLength;
  noBody := IsHead(c.fHttp.CommandMethod) or
    (status = HTTP_NOCONTENT) or
    (status = HTTP_NOTMODIFIED) or
    (status = HTTP_RESETCONTENT);
  if noBody and
     (hfTransferChunked in c.fHttp.HeaderFlags) then
    len := -1; // the parser uses zero while decoding chunks; no length was declared
  if (status = HTTP_NOCONTENT) or
     (status = HTTP_RESETCONTENT) then
  begin
    if (len > 0) or
       (hfTransferChunked in c.fHttp.HeaderFlags) then
      exit;
    if status = HTTP_NOCONTENT then
      len := -1 // 204 must not carry a length
    else
      len := 0; // 205 has no payload
  end;
  if (not noBody) and
     (hfTransferChunked in c.fHttp.HeaderFlags) then
  begin
    include(fFlags, fChunkedResponse);
    if fHttp10 in fFlags then
      include(fFlags, fCloseFront); // decoded payload is delimited by close
  end
  else
  begin
    exclude(fFlags, fChunkedResponse);
    if (not noBody) and
       (len < 0) then
      exit;
  end;
  if not (fRequestDone in fFlags) or
     not SlotEmpty(ardForward) then
  begin
    // - upstream may finish before the upload. Stop granting source credit
    // - closing this frontend prevents any unsent entity bytes becoming a request
    fFlags := fFlags + [fStopUpload, fCloseFront];
  end;
  if noBody or
     ((len = 0) and
      not (fChunkedResponse in fFlags)) then
    include(fFlags, fResponseDone)
  else
    exclude(fFlags, fResponseDone);
  MakeHead(status, len, headers);
  result := fWorkOwner.QueueRelayWork(self, [arwReverseArm]);
end;

function THttpAsyncExchange.ReadBody(c: THttpAsyncConnection;
  d: TAsyncRelayDirection): boolean;
var
  st: TProcessParseLine;
  data: pointer;
  credit, n: PtrInt;
  p: PAnsiChar;
  progress: THttpBodyReadResult;
  rechunk: boolean;
begin
  result := false;
  credit := ReadBegin(d, data);
  if credit = 0 then
  begin
    result := not Aborted;
    exit;
  end;
  st.P := c.fRd.Buffer;
  st.Len := c.fRd.Len;
  rechunk := ((d = ardForward) and fChunkedRequest) or
             ((d = ardReverse) and
              (fFlags * [fChunkedResponse, fHttp10] = [fChunkedResponse]));
  if rechunk then
    dec(credit, 8); // four hex digits and two CRLFs
  progress := c.fHttp.ProcessReadBodySpan(st, credit);
  n := st.LineLen;
  if progress = hbrInvalid then
    n := 0
  else if rechunk then
  begin
    p := data;
    if n > 0 then
    begin
      PWord(p)^ := TwoDigitsHexLower[n shr 8]; // encode n as four hex digits
      PWord(p + 2)^ := TwoDigitsHexLower[byte(n and 255)];
      p[4] := #13;
      p[5] := #10;
      MoveFast(st.Line^, p[6], n);
      p[n + 6] := #13;
      p[n + 7] := #10;
      inc(n, 8);
    end
    else if progress = hbrComplete then
    begin
      p[0] := '0';
      PCardinal(p + 1)^ := EOLW + EOLW shl 16;
      n := 5;
    end;
  end
  else if n > 0 then
    MoveFast(st.Line^, data^, n);
  c.fRd.Remove(c.fRd.Len - st.Len);
  if n > 0 then
    ReadEnd(d, nrOk, n)
  else
    ReadEnd(d, nrRetry, 0);
  if progress = hbrInvalid then
    exit;
  if progress = hbrComplete then
    if d = ardForward then
      include(fFlags, fRequestDone)
    else
      include(fFlags, fResponseDone);
  result := true;
  if n > 0 then
    result := fWorkOwner.QueueRelayWork(self, RELAY_WRITE_WORK[d]);
end;

procedure THttpAsyncExchange.PumpHead;
var
  n: integer;
begin
  if fHead = '' then
    exit;
  n := ReadBuffered(ardReverse, @PByteArray(pointer(fHead))[fHeadOffset],
    length(fHead) - fHeadOffset);
  if n = 0 then
    exit;
  inc(fHeadOffset, n);
  if fHeadOffset = length(fHead) then
  begin
    fHead := '';
    fHeadOffset := 0;
  end;
  if not fWorkOwner.QueueRelayWork(self, [arwReverseWrite]) then
    Abort;
end;

procedure THttpAsyncExchange.PumpRead(d: TAsyncRelayDirection; ReadReady: boolean);
var
  c: TAsyncConnection;
  h: THttpAsyncConnection;
  deferred, connected, yielded: boolean;
  received: TNetResult;
  work: TAsyncRelayWork;

  function Parse: boolean;
  var
    n: PtrInt;
  begin
    yielded := false;
    if fUpgraded in fFlags then
    begin
      n := ReadBuffered(d, h.fRd.Buffer, h.fRd.Len);
      result := not Aborted;
      if n <> 0 then
      begin
        h.fRd.Remove(n);
        result := fWorkOwner.QueueRelayWork(self, RELAY_WRITE_WORK[d]);
      end;
    end
    else if (d = ardReverse) and
            not (nfHeadersParsed in h.fHttp.HeaderFlags) then
      result := ReadHeaders(THttpAsyncClientConnection(h), yielded)
    else
      result := ReadBody(h, d);
    if not result then
    begin
      if d = ardReverse then
        GatewayError
      else if h.fHttp.State = hrsErrorPayloadTooLarge then
      begin
        GatewayError(HTTP_PAYLOADTOOLARGE);
        fWorkOwner.QueueRelayWork(self, [arwReverseArm]);
      end
      else
        Abort;
    end;
  end;

  function NeedInput: boolean;
  begin
    result := not Aborted and
              SlotEmpty(d) and
              (((d = ardForward) and
                ((fUpgraded in fFlags) or
                 (fFlags * [fRequestDone, fStopUpload] = []))) or
               ((d = ardReverse) and
                not (fResponseDone in fFlags) and
                (fHead = '')));
  end;

begin
  if ReadReady then
    exclude(fArmed, d); // consume the actual one-shot readiness
  if not NeedInput then
    exit;
  fSafe.Lock;
  connected := fSharedFlags * [fConnected, fBackendClosed] = [fConnected];
  fSafe.UnLock;
  if not connected then
    exit;
  work := RELAY_ARM_WORK[d];
  if ReadReady then
    work := RELAY_READ_WORK[d];
  c := fWorkOwner.TryLockRelayEndpoint(self, d, work, deferred);
  if c = nil then
  begin
    if not deferred then
      if d = ardForward then
        Abort
      else
        GatewayError;
    exit;
  end;
  try
    h := THttpAsyncConnection(c);
    if not Parse then
      exit;
    if yielded or
       not NeedInput then
      exit;
    if (not ReadReady) and
       (d in fArmed) then
      exit; // the outstanding notification owns the next read
    received := ReadHttpInput(c, ReadReady);
    case received of
      nrOk:
        Progress;
      nrRetry:
        ;
    else
      EndpointClosed(c);
      exit;
    end;
    if (received = nrOk) and
       not Parse then
      exit;
    if not yielded and NeedInput then
      Arm(c, d);
  finally
    c.UnLock(false);
  end;
end;

function THttpAsyncExchange.ReuseBackend: TNetResult;
var
  front: THttpAsyncServerConnection;
  old, taken: THttpAsyncExchange;
  c: THttpAsyncClientConnection;
  pc: TPollAsyncConnection;
  deferred: boolean;
begin
  result := nrClosed;
  front := THttpAsyncServerConnection(fWorkOwner.TryLockRelayEndpoint(
    self, ardForward, [arwForwardArm], deferred));
  if front = nil then
  begin
    if deferred then
      result := nrRetry;
    exit;
  end;
  try
    old := front.AcquireProxyIdle;
    if old = nil then
      exit;
    try
      if old.Aborted then
        exit;
      if not fAffinity or
         (old.fOriginKey <> fOriginKey) then
      begin
        result := nrInvalidParameter;
        exit;
      end;
      c := THttpAsyncClientConnection(fWorkOwner.TryLockRelayEndpoint(
        old, ardReverse, [arwForwardArm], deferred));
      if c = nil then
      begin
        if deferred then
          result := nrRetry; // old.WakeReuse will resume us on unlock
        exit;
      end;
      try
        // a parked backend has no receive posted. Reject EOF, socket error
        // or unsolicited bytes before sending another request - never replay
        if old.Aborted or
           c.IsClosed or
           (c.fRd.Len <> 0) or
           (c.fWr.Len <> 0) or
           (c.fSocket.WaitFor(0, [neRead, neError]) <> []) then
          exit;
        taken := front.AcquireProxyIdle({Take=}true);
        if taken = nil then
          exit; // frontend closed concurrently
        taken.Release; // old's separately retained reference remains valid
        include(old.fFlags, fBackFinished);
        c.DetachRelay(false);
        try
          if front.IsClosed or
             not BindEndpoint(c, ardReverse) then
            exit;
          c.fHttp.CommandMethod := front.fHttp.CommandMethod;
          c.fHttp.CommandUri := fReuseUri;
          c.fHttp.Host := fReuseHost;
          c.fHttp.Headers := fReuseHeaders;
          c.fResponseStatus := 0;
          c.fTerminal := false;
          c.fStartFailed := false;
          if c.PrepareRequestHeaders(self) <> soContinue then
            exit;
          // ordinary write completion, not a second TCP FinishConnect()
          c.fWr.Append(c.fHttp.Head.Buffer, c.fHttp.Head.Len);
          c.fHttp.Head.Reset;
          if fWorkOwner.fSockets.SubscribeConnection('http reuse', c, pseWrite) then
            result := nrOk;
        finally
          if result <> nrOk then
          begin
            pc := c;
            fWorkOwner.fSockets.CloseConnection(pc, 'http reuse failed');
          end;
        end;
      finally
        c.UnLock(false);
      end;
    finally
      old.Release;
    end;
  finally
    front.UnLock(false);
  end;
end;

procedure THttpAsyncExchange.WakeReuse;
var
  c: TAsyncConnection;
  pair: TAsyncConnectionRelay;
begin
  // a contended parked endpoint deferred work on the OLD relay. Resolve
  // the new frontend attachment rather than keeping a cross-relay reference
  pair := nil;
  fWorkOwner.fConnectionLock.ReadOnlyLock;
  try
    c := fWorkOwner.LockedConnectionSearch(fEndpoint[ardForward]);
    if c <> nil then
      pair := c.AcquireRelay;
  finally
    fWorkOwner.fConnectionLock.ReadOnlyUnLock;
  end;
  if pair <> nil then
    try
      if pair <> self then
        fWorkOwner.QueueRelayWork(pair, [arwForwardArm]);
    finally
      pair.Release;
    end;
end;

procedure THttpAsyncExchange.CloseParkedFront;
var
  front: THttpAsyncServerConnection;
  pc: TPollAsyncConnection;
begin
  // the old relay is no longer attached to the frontend - check identity
  // under its lock: never close a frontend that has already reused the socket
  front := fWorkOwner.ConnectionFindAndWaitLock(fEndpoint[ardForward], false, 0);
  if front <> nil then
    try
      if front.fProxyIdle = self then
      begin
        pc := front;
        fWorkOwner.fSockets.CloseConnection(pc, 'http affinity origin closed');
      end;
    finally
      front.UnLock(false);
    end;
  // on contention the frontend's next idle sweep will queue us again
end;

procedure THttpAsyncExchange.ProcessParked(aWork: TAsyncRelayWork);
var
  c: TAsyncConnection;
  deferred, lost: boolean;
begin
  if arwForwardArm in aWork then
    WakeReuse;
  if not Aborted and
     (aWork * [arwReverseArm, arwReverseRead, arwClose] = []) then
    exit;
  if not (fBackFinished in fFlags) then
  begin
    fSafe.Lock;
    lost := fAborted or
            (fBackendClosed in fSharedFlags);
    fSafe.UnLock;
    if not lost then
    begin
      c := fWorkOwner.TryLockRelayEndpoint(self, ardReverse, [arwReverseArm], deferred);
      if c = nil then
        lost := not deferred
      else
        try
          lost := c.IsClosed or
                  (c.fSocket.WaitFor(0, [neRead, neError]) <> []);
        finally
          c.UnLock(false);
        end;
    end;
    if lost then
      FinishBackend({AllowPark=}false);
  end;
  if fBackFinished in fFlags then
    CloseParkedFront;
end;

procedure THttpAsyncExchange.OnParked;
begin
  // descendants may discard per-request response policy/captured values here
end;

function THttpAsyncExchange.FinishBackend(AllowPark: boolean): boolean;
var
  c: THttpAsyncClientConnection;
  pc: TPollAsyncConnection;
  deferred, keep: boolean;
begin
  result := true;
  if (fBackFinished in fFlags) or
     (AllowPark and
      (fBackParked in fFlags)) then
    exit;
  c := THttpAsyncClientConnection(fWorkOwner.TryLockRelayEndpoint(
    self, ardReverse, [arwClose], deferred));
  if c = nil then
  begin
    result := not deferred;
    if result then
    begin
      include(fFlags, fBackFinished);
      if AllowPark and fAffinity then
        include(fFlags, fCloseFront);
    end;
    exit;
  end;
  try
    keep := AllowPark and fKeepBackend and
            (fFlags * [fCloseFront, fStopUpload, fUpgraded] = []) and
            (fRequestDone in fFlags) and
            SlotEmpty(ardForward) and
            not (ardReverse in fArmed) and
            not c.IsClosed and
            (c.fRd.Len = 0) and
            (c.fWr.Len = 0) and
            not c.HasFlagFast(fRelayWriting);
    if keep then
    begin
      fSafe.Lock;
      keep := not fAborted and
              not (fBackendClosed in fSharedFlags);
      fSafe.UnLock;
    end;
    if keep then
    begin
      // the final read notification is consumed and there is no receive
      // outstanding: leave the old attachment dormant until reuse
      c.fHttp.Reset;
      c.fHttp.CommandUri := '';
      c.fHttp.CommandMethod := '';
      c.fHttp.Host := '';
      c.fHttp.Head.Clear;
      c.fRd.Clear;
      c.fWr.Clear;
      fSafe.Lock;
      fSlot[ardForward].Data.Clear;
      fSlot[ardReverse].Data.Clear;
      fSafe.UnLock;
      fReuseUri := '';
      fReuseHeaders := '';
      fReuseHost := '';
      OnParked;
      include(fFlags, fBackParked);
    end
    else
    begin
      if AllowPark and fAffinity then
        include(fFlags, fCloseFront);
      include(fFlags, fBackFinished);
      c.DetachRelay(false);
      pc := c;
      fWorkOwner.fSockets.CloseConnection(pc, 'http upstream complete');
    end;
  finally
    c.UnLock(false);
  end;
end;

procedure THttpAsyncExchange.FinishFront;
var
  c: TAsyncConnection;
  front: THttpAsyncServerConnection absolute c;
  pc: TPollAsyncConnection;
  deferred: boolean;
begin
  if fFrontFinished in fFlags then
    exit;
  c := fWorkOwner.TryLockRelayEndpoint(self, ardForward, [arwReverseArm], deferred);
  if c = nil then
  begin
    if not deferred then
    begin
      include(fFlags, fFrontFinished);
      if fBackParked in fFlags then
      begin
        Abort;
        FinishBackend({AllowPark=}false);
      end;
    end;
    exit;
  end;
  try
    include(fFlags, fFrontFinished);
    front.fRespStatus := fStatus;
    front.fHttp.State := hrsResponseDone;
    if front.ClearFlag(fProcessing) then
      LockedDec32(@front.fServer.fCurrentProcess);
    if Assigned(front.fServer.OnAfterResponse) then
      front.DoAfterResponse;
    c.DetachRelay(false);
    if fBackParked in fFlags then
    begin
      fWorkOwner.fRelayWorkSafe.Lock;
      if not c.IsClosed and
         (front.fProxyIdle = nil) then
      begin
        Retain; // frontend owns the dormant pair until reuse or disconnect
        front.fProxyIdle := self;
      end
      else
        include(fFlags, fCloseFront);
      fWorkOwner.fRelayWorkSafe.UnLock;
      if fCloseFront in fFlags then
      begin
        Abort;
        fWorkOwner.QueueRelayWork(self, [arwClose]);
      end;
    end;
    if not (fCloseFront in fFlags) and
       not c.IsClosed then
    begin
      front.fHttp.Reset;
      front.HttpInit;
      // retained requests belong on the existing reader pool, after the final
      // write subscription/endpoint lock is retired, not inside paired work
      if front.ResumeHttpRead(true) then
        exit;
    end;
    pc := front;
    fWorkOwner.fSockets.CloseConnection(pc, 'http exchange complete');
  finally
    c.UnLock(false);
  end;
end;

procedure THttpAsyncExchange.ProcessWork(aOwner: TAsyncConnections;
  aWork: TAsyncRelayWork);
var
  connected, backendClosed, timedOut: boolean;
  reuse: TNetResult;
begin
  try
    if fFrontFinished in fFlags then
    begin
      if fBackParked in fFlags then
        ProcessParked(aWork)
      else
        FinishBackend({AllowPark=}false);
      exit;
    end;
    if not Aborted then
    begin
      fSafe.Lock;
      connected := fConnected in fSharedFlags;
      backendClosed := fBackendClosed in fSharedFlags;
      timedOut := (fTimedOut in fSharedFlags) and
        (integer(aOwner.fLastOperationSec - fProgressSec) >= integer(fTimeoutSec));
      exclude(fSharedFlags, fTimedOut);
      if timedOut then
        // give a generated 504 its own bounded write-drain interval
        fProgressSec := aOwner.fLastOperationSec;
      fSafe.UnLock;
      if fWaitingReuse then
        if timedOut then
          fWaitingReuse := false
        else
        begin
          reuse := ReuseBackend;
          if reuse = nrRetry then
            exit;
          fWaitingReuse := false;
          if reuse = nrOk then
            exit; // ClientHeadersSent queues the normal exchange continuation
          if reuse = nrInvalidParameter then
            GatewayError(HTTP_MISDIRECTED_REQUEST)
          else
            GatewayError;
          backendClosed := true;
          fSafe.Lock;
          include(fSharedFlags, fBackendClosed);
          fSafe.UnLock;
        end;
      if timedOut then
        if not (fFinalStarted in fFlags) and
           (fHeadOffset = 0) and
           (not connected or
            (fRequestDone in fFlags) or
            not SlotEmpty(ardForward)) then
        begin
          // upstream connect/header/write inactivity before final commitment
          GatewayError(HTTP_GATEWAYTIMEOUT);
          backendClosed := true;
          fSafe.Lock;
          include(fSharedFlags, fBackendClosed);
          fSafe.UnLock;
          FinishBackend({AllowPark=}false);
        end
        else
          Abort; // downstream/upload inactivity, or a committed final response
      if backendClosed and
         not (fResponseDone in fFlags) and
         (fHeadOffset = 0) then
        GatewayError;
      if (not Aborted) and
         (connected or backendClosed) then
      begin
        // read response before granting more upload credit (early final reply)
        if arwReverseRead in aWork then
          exclude(fArmed, ardReverse);
        if fHead <> '' then
          PumpHead
        else if not (fResponseDone in fFlags) and
           (aWork * [arwReverseRead, arwReverseArm] <> []) then
          PumpRead(ardReverse, arwReverseRead in aWork);
        if fHead <> '' then
          PumpHead;
        if not (fStopUpload in fFlags) and
           (aWork * [arwForwardRead, arwForwardArm] <> []) then
          PumpRead(ardForward, arwForwardRead in aWork);
        if not Aborted then
        begin
          if arwReverseWrite in aWork then
            SendPending(aOwner, ardReverse);
          if not (fStopUpload in fFlags) and
             (arwForwardWrite in aWork) then
            SendPending(aOwner, ardForward);
          if (fResponseDone in fFlags) and
             (fHead = '') and
             SlotEmpty(ardReverse) then
          begin
            if FinishBackend({AllowPark=}true) then
              FinishFront;
          end;
        end;
      end;
    end;
  except
    Abort;
  end;
  if Aborted then
    CloseEndpoints(aOwner);
end;


function THttpAsyncServerConnection.DoRequest: TPollAsyncSocketOnReadWrite;
var
  op: PHttpServerConnectionOpaque;
  auth: pointer;
  authstatus: THttpServerRequestAuthentication;
  parsing: boolean;
begin
  // check the status
  if nfHeadersParsed in fHttp.HeaderFlags then
    fServer.IncStat(grBodyReceived)
  else
    begin
      // content-length was 0, so hrsGetBody* and DoHeaders() were not called
      result := DoHeaders;
      if (result <> soContinue) or
         HasFlagFast(fHttpExchange) or
         (fHttp.State in [hrsGetCommand, hrsWaitAsyncProcessing, hrsUpgraded]) then
        exit; // handled by DoHeaders, or upgraded to WebSockets
    end;
  // move any body stream supplied by OnBodyDownload aside, before the response
  // process could reuse the ContentStream field - it remains available to the
  // request as InContentStream, and is released by ProcessDone afterwards
  if fHttp.ContentStream <> nil then
    if hroDiscardBody in fHttp.Options then
    begin
      // the parser reached hrsWaitProcessing: the entire body is consumed
      fHttp.ProcessDone; // release the server-owned TFakeWriterStream
      if fServer.Async.fLastOperationSec > fHeadersSec then
      begin
        fServer.IncStat(grTimeout);
        result := DoReject(HTTP_TIMEOUT);
      end
      else
        result := DoReject(HTTP_UNAUTHORIZED, {extraHeader=}fHttp.BearerToken);
      exit; // never decompress or dispatch a rejected request
    end
    else
      fHttp.ContentInputDone;
  // optionaly uncompress content
  if fHttp.ContentEncoding <> nil then
    try
      fHttp.UncompressData;
    except
      on E: Exception do // decompression error
      begin
        result := DoReject(HTTP_BADREQUEST, '', E);
        exit;
      end;
    end;
  // prepare the HTTP/REST process reusing the THttpServerRequest instance
  op := GetConnectionOpaque;
  auth := nil;
  authstatus := hraNone;
  if fRequest = nil then
    // created once, if not rejected by OnBeforeBody
  begin
    fRequest := fServer.fRequestClass.Create(fServer,
      fConnectionID, fReadThread, fHandle, fRequestFlags, op);
    fRequest.Connection := self;
  end
  else
  begin
    // Recycle() clears routing/output state: preserve only authentication
    // explicitly verified during early dispatch of this same HTTP request
    auth := fRequest.AuthenticationOpaque;
    if auth <> nil then
    begin
      fAuthUser := fRequest.AuthenticatedUser;
      authstatus := fRequest.AuthenticationStatus;
    end;
    fRequest.Recycle(fConnectionID, fReadThread, fHandle, fRequestFlags, op);
  end;
  if not SetFlag(fProcessing) then // one outstanding request per connection
    LockedInc32(@fServer.fCurrentProcess);
  fRequest.Prepare(fHttp, fRemoteIP, fServer.fAuthorize);
  if auth <> nil then
  begin
    fRequest.SetVerifiedAuthentication(auth, fAuthUser, authstatus);
    FastAssignNew(fAuthUser);
  end;
  // let the associated THttpAsyncServer execute the request
  result := soClose;
  if fServer.DoRequest(fRequest) then
  begin
    result := soContinue;
    if fRequest.RespStatus = HTTP_ASYNCRESPONSE then
    begin
      // delayed response using fServer.AsyncResponse()
      include(fHttp.ResponseFlags, rfAsynchronous);
      fHttp.State := hrsWaitAsyncProcessing;
      exit;
    end;
  end;
  // handle HTTP/1.1 keep alive timeout
  if not (hfConnectionClose in fHttp.HeaderFlags) then
    if fKeepAliveMaxSec = 0 then // fServer.ServerKeepAliveTimeOut = 0
      include(fHttp.HeaderFlags, hfConnectionClose) // disable Keep-Alive
    else if fServer.Async.fLastOperationSec > fKeepAliveMaxSec then
    begin
      if acoVerboseLog in fOwner.fOptions then
        fOwner.DoLog(sllTrace, 'DoRequest KeepAlive=%ms timeout: close connnection',
          [fServer.ServerKeepAliveTimeOut], self);
      include(fHttp.HeaderFlags, hfConnectionClose); // before SetupResponse
    end;
  // trigger optional hsoBan40xIP temporary IP4 bans on unexpected request
  if (hsoBan40xIP in fServer.Options) and
     fServer.fAsync.Banned.ShouldBan(fRequest.RespStatus, fRemoteIP4) then
  begin
    fOwner.DoLog(sllTrace, 'DoRequest=%: BanIP(%) %',
      [fRequest.RespStatus, fRemoteIP, fServer.fAsync.Banned], self);
    fServer.IncStat(grBanned);
    include(fHttp.HeaderFlags, hfConnectionClose); // before SetupResponse
  end;
  // finalize the response and send it back to the client
  if hosNonBlocking in fRequest.OutContentStreamOptions then
  begin
    if not EnableResume then
    begin
      result := soClose;
      exit;
    end;
    // the response can temporarily have no pending output: preserve input
    // and suspend socket reads until its ordinary AfterWrite completion
    {$ifdef USE_WINIOCP}
    SetFlag(fHttpReadOnce); // current receive completion owns read interest
    {$else}
    if not SetFlag(fHttpReadOnce) then
      if HasFlagFast(fSubRead) and
         not fOwner.fSockets.SetReadInterest('non-blocking response', self, psmReadPause) then
      begin
        result := soClose;
        exit;
      end;
    {$endif USE_WINIOCP}
    parsing := SetFlag(fHttpParsing);
    try
      result := DoResponse(result);
    finally
      if not parsing then
        ClearFlag(fHttpParsing);
    end;
  end
  else
    result := DoResponse(result);
end;

function THttpAsyncServerConnection.DoResponse(
  res: TPollAsyncSocketOnReadWrite): TPollAsyncSocketOnReadWrite;
var
  output: PRawByteStringBuffer;
  sent: integer; // warning: sent should be defined as integer, not PtrInt
  p: PByte;
begin
  result := res;
  // compute the response for the HTTP state machine
  output := fRequest.SetupResponse(fHttp, fServer.fCompressGz,
    fServer.fAsync.fSockets.fSendBufferSize);
  // SetupResponse() set fHttp.State as hrsSendBody or hrsResponseDone
  fRespStatus := fRequest.RespStatus;
  if pWrite in fPipelineState then
    // we are in HTTP pipelined mode: input stream had several requests
    if fHttp.State <> hrsResponseDone then
    begin
      fOwner.DoLog(sllWarning, 'DoRequest: pipelining with % streaming',
        [fHttp.CommandUri], self);
      if FlushPipelinedWrite = soContinue then // back to regular process
      begin
        if not fServer.fAsync.fSockets.WriteNoClose(
            self, output.Buffer, output.Len, 1000) then
          result := soClose;
      end
      else
        result := soClose;
    end
    else
    begin
      fWr.Append(output.Buffer, output.Len);
      result := AfterWrite; // be ready for the next pipelined request
    end
  else // regular non-pipelined mode
    // now try socket send() with headers (and small body if hrsResponseDone)
    if fHttp.State = hrsResponseDone then
    begin
      // we can send the response in a single syscall
      p := output.Buffer;
      sent := output.Len;
      if not fServer.fAsync.fSockets.RawWrite(self, p, sent) then
        result := soClose
      else if sent <> 0 then // OS buffer was not big enough (paranoid)
      begin
        output.Remove(output.Len - sent);
        if not fServer.fAsync.fSockets.WriteNoClose(
            self, output.Buffer, output.Len, 1000) then
          result := soClose;
      end
      else
        result := AfterWrite; // be ready for the next request
    end
    else
      // let TPollAsyncSockets.ProcessWrite/subscribe process hrsSendBody
      // in the background, then call AfterWrite once finished
      if not fServer.fAsync.fSockets.WriteNoClose(
          self, output.Buffer, output.Len, {timeout=}1000) then
        result := soClose;
      // see THttpServer.Process() for the blocking equivalency of this async code
end;

function THttpAsyncServerConnection.WriteChunk(Data: pointer; Len: integer): boolean;
var
  tmp: PRawByteStringBuffer;
  hex: TShort15;
begin // caller acquired the lock and checked Data, Len, HEAD and fWr.Len
  if not (rfHttp10 in fHttp.ResponseFlags) then
  begin
    // same reusable buffer and framing as THttpServerRequest.SendChunk()
    tmp := @fHttp.Process;
    tmp^.Reserve(Len + 64);
    hex[0] := #0;
    AppendShortIntHex(Len, hex);
    tmp^.AppendShort(hex);
    tmp^.AppendCRLF;
    tmp^.Append(Data, Len);
    tmp^.AppendCRLF;
    Data := tmp^.Buffer;
    Len := tmp^.Len;
  end;
  result := fOwner.fSockets.WriteNoClose(self, Data, Len, 0);
end;

procedure THttpAsyncServerConnection.DoAfterResponse;
var
  ctx: TOnHttpServerAfterResponseContext;
begin
  if fAfterResponseStart = 0 then
    exit;
  QueryPerformanceMicroSeconds(ctx.ElapsedMicroSec);
  dec(ctx.ElapsedMicroSec, fAfterResponseStart);
  fAfterResponseStart := 0;
  ctx.Connection := fConnectionID;
  ctx.Method     := pointer(fHttp.CommandMethod);
  ctx.Host       := pointer(fHttp.Host);
  ctx.Url        := pointer(fHttp.CommandUri);
  ctx.User       := nil;
  ctx.Flags      := fRequestFlags;
  if (fRequest <> nil) and
     (fRequest.AuthenticationOpaque <> nil) then
  begin
    ctx.User     := pointer(fRequest.AuthenticatedUser);
    include(ctx.Flags, hsrAuthorized);
  end
  else if hsrAuthorized in fRequestFlags then
    ctx.User     := pointer(fHttp.BearerToken); // see fServer.Authorization()
  ctx.Referer    := pointer(fHttp.Referer);
  ctx.UserAgent  := pointer(fHttp.UserAgent);
  ctx.RemoteIP   := pointer(fRemoteIP);
  ctx.State      := fHttp.State;
  ctx.StatusCode := fRespStatus;
  ctx.Received   := fBytesRecv;
  ctx.Sent       := fBytesSend;
  ctx.Tix64      := fServer.fAsync.fLastOperationMS; // from ProcessIdleTix()
  try
    fServer.fOnAfterResponse(ctx); // e.g. THttpLogger or THttpAnalyzer
  except
    on E: Exception do // paranoid
    begin
      fServer.fOnAfterResponse := nil; // won't try again
      fOwner.DoLog(sllWarning,
        'AfterWrite: OnAfterResponse raised % -> disabled', [PClass(E)^], self);
    end;
  end;
end;


{ THttpAsyncPortListener }

constructor THttpAsyncPortListener.Create(aHttpServer: THttpAsyncServer;
  const aPort: RawUtf8; aLog: TSynLogClass; const aOnIdle: TOnPollSocketsIdle);
begin
  inherited Create({suspended=}true, nil, nil, aLog, 'HTTP callback accept');
  fHttpServer := aHttpServer;
  fOnIdle := aOnIdle;
  fListener := TCrtSocket.Create(5000);
  fListener.BindPort(aPort, nlTcp, false);
  fListener.Sock.SetLinger(-1);
  if fListener.Sock.MakeAsync <> nrOk then
    EHttpAsyncConnections.RaiseUtf8('%.Create: listener non-blocking failed', [self]);
  fStartAfterConstruction := true; // eventually start dispatching
end;

destructor THttpAsyncPortListener.Destroy;
var
  touchandgo: TNetSocket; // paranoid ensure Accept() is released
begin
  Terminate;
  if fListener <> nil then
  begin
    touchandgo := fListener.ReleaseSocket;
    if Assigned(touchandgo) then
      touchandgo.ShutdownAndClose(false);  // release DoExecute
    fListener.Close;
    if not Suspended then
      WaitFor;
    FreeAndNil(fListener);
  end;
  inherited Destroy;
end;

procedure THttpAsyncPortListener.DoExecute;
var
  ev: TNetEvents;
  res: TNetResult;
  client: TNetSocket;
  remote: TNetAddr;
  err: integer;
  start, now, nextidle: Int64;
begin
  start := 0;
  nextidle := 0;
  while not Terminated and
        not fHttpServer.fShutdownInProgress do
    try
      if (fListener = nil) or
         not fListener.SockIsDefined then
        break;
      if Assigned(fOnIdle) then
      begin
        now := mormot.core.os.GetTickCount64;
        if now >= nextidle then
        begin
          nextidle := now + 1000;
          fOnIdle(self, now);
        end;
      end;
      ev := fListener.Sock.WaitFor(1000, [neRead, neError]);
      if Terminated then
        break;
      if not (neRead in ev) then
        continue;
      client := nil;
      res := fListener.Sock.Accept(client, remote, {async=}true, @err);
      if res = nrRetry then
        continue;
      if res <> nrOk then
      begin
        fHttpServer.fAsync.DoLog(sllDebug, 'HTTP callback accept failed as % %',
          [_NR[res], SystemErrorShort(err)], self);
        SleepStep(start);
        continue;
      end;
      start := 0;
      try
        fHttpServer.fAsync.ProcessAcceptedConnection(
          client, remote, {fHttp10Port=}true, start);
      finally
        if client <> nil then
          client.ShutdownAndClose({rdwr=}false);
      end;
    except
      on E: Exception do
      begin
        if Terminated or
           fHttpServer.fShutdownInProgress then
          break;
        fHttpServer.fAsync.DoLog(sllWarning,
          'HTTP callback accept raised %', [E], self);
        SleepStep(start);
      end;
    end;
end;


{ THttpAsyncConnections }

constructor THttpAsyncConnections.Create(const aPort: RawUtf8;
  const OnStart, OnStop: TOnNotifyThread;
  aConnectionClass: TAsyncConnectionClass; const ProcessName: RawUtf8;
  aLog: TSynLogClass; aOptions: TAsyncConnectionsOptions;
  aThreadPoolCount: integer);
begin
  fExecuteAcceptOnly := true;
  inherited Create(aPort, OnStart, OnStop,
    aConnectionClass, ProcessName, aLog, aOptions, aThreadPoolCount);
end;

procedure THttpAsyncConnections.WakeupServerMainThread;
begin // e.g. from TWebSocketAsyncConnections.NotifyOutgoing with SendDelay = 0
  if fAsyncServer <> nil then
    fAsyncServer.fExecuteEvent.SetEvent;
end;

function THttpAsyncConnections.StartClient(aConnection: TAsyncConnection;
  aSocket: TNetSocket; aRequest: pointer; aRequestLen: PtrInt): boolean;
begin
  result := false;
  if not ConnectionNew(aSocket, aConnection) then // with ConnectionAdd()
  begin
    aSocket.ShutdownAndClose({rdwr=}false);
    aConnection.Free; // was not registered
    exit;
  end;
  if fSockets.SubscribeClientRead(aConnection) then
    result := fSockets.Write(aConnection, aRequest, aRequestLen); // closes on error
  if not result then
    ConnectionAbortAndNil(aConnection); // calls OnClose, unless already closed
end;

procedure THttpAsyncConnections.IdleEverySecond;
begin
  {ConsoleWrite('conn=% pending=% awake=%', [
    fConnectionCount, fSockets.fRead.fPending.Count, fThreadPollingAwakeCount]);}
  // GC of connection memory
  inherited IdleEverySecond;
  // high-level THttpAsyncServer process
  if fAsyncServer <> nil then
    fAsyncServer.IdleEverySecond;
  // reset the hsoBan40xIP items of the oldest list
  if (fBanned <> nil) and
     (fBanned.Count <> 0) then
    fBanned.DoRotate;
end;

procedure THttpAsyncConnections.SetExecuteState(State: THttpServerExecuteState);
begin
  if (State = esRunning) and
     (fAsyncServer <> nil) then
    if fServer = nil then // paranoid check
      EHttpAsyncConnections.RaiseUtf8(
        '%.SetExecuteState(esRunning) with fServer=nil', [self])
    else
      fAsyncServer.fSock := fServer; // publish now the main bound socket
  inherited SetExecuteState(State);
end;


{ THttpAsyncServer }

constructor THttpAsyncServer.CreateVirtualHosts(const Port: RawUtf8;
  Threads: integer; Options: THttpServerOptions; Log: TSynLogClass;
  const Select: TOnNetTlsSelectCredential);
begin
  fSelectCredential := Select;
  Create(Port, nil, nil, '', Threads, 30000,
    Options + [hsoEnableTls, hsoStrictRequestHost], Log);
end;

constructor THttpAsyncServer.Create(const aPort: RawUtf8;
  const OnStart, OnStop: TOnNotifyThread; const ProcessName: RawUtf8;
  ServerThreadPoolCount: integer; KeepAliveTimeOut: integer;
  ProcessOptions: THttpServerOptions; aLog: TSynLogClass);
var
  aco: TAsyncConnectionsOptions;
begin
  fProcessName := ProcessName;
  if fProcessName = '' then
    fProcessName := aPort;
  fExecuteEvent := TSynEvent.Create;
  // initialize HTTP parsing
  fHeadersDefaultBufferSize := 2048; // one fpcx64mm small block
  fHeadersMaximumSize := 65535;
  // setup connections
  if hsoLogVerbose in ProcessOptions then
    aco := ASYNC_OPTION_VERBOSE // for server debugging
  else
    aco := ASYNC_OPTION_PROD;   // default is to log only errors/warnings
  if hsoAuditLog in ProcessOptions then
    include(aco, acoAuditLog);
  if hsoRelayWork in ProcessOptions then
    include(aco, acoRelayWork);
  if hsoHeadersInterning in ProcessOptions then
  begin
    fInterning := AllocMem(SizeOf(fInterning^));
    fInterning.Init;
  end;
  //include(aco, acoNoConnectionTrack);
  //include(aco, acoWritePollOnly);
  if hsoEnableTls in ProcessOptions then
    include(aco, acoEnableTls);
  if hsoThreadSmooting in ProcessOptions then
    include(aco, acoThreadSmooting)
  else // our thread smooting algorithm excludes CPU affinity
  begin
    if hsoThreadCpuAffinity in ProcessOptions then
      include(aco, acoThreadCpuAffinity);
    if hsoThreadSocketAffinity in ProcessOptions then
      include(aco, acoThreadSocketAffinity);
  end;
  if hsoReusePort in ProcessOptions then
    include(aco, acoReusePort);
  if hsoWriteDirect in ProcessOptions then
    include(aco, acoWriteDirect);
  if fConnectionClass = nil then
    fConnectionClass := THttpAsyncServerConnection;
  if fConnectionsClass = nil then
    fConnectionsClass := THttpAsyncConnections;
  if fRequestClass = nil then
    fRequestClass := THttpServerRequest; // may be overriden later
  // prepare this TThread instance as suspended
  inherited Create(aPort, OnStart, OnStop, fProcessName, ServerThreadPoolCount,
    KeepAliveTimeOut, ProcessOptions, aLog);
  // bind and prepare the actual thread-pooled connections async server
  include(aco, acoCreateSuspended);
  if aLog = nil then
    aLog := TSynLog; // default async log family
  fAsync := fConnectionsClass.Create(aPort, OnStart, OnStop,
    fConnectionClass, fProcessName, aLog, aco, ServerThreadPoolCount);
  // publish every relationship needed by fAsync.DoExecute and Start + Bind
  fAsync.fAsyncServer := self;
  fAsync.fSelectCredential := fSelectCredential;
  fAsync.fBanned := THttpAcceptBan.Create; // for hsoBan40xIP and BlackList
  fAsync.Start;                            // eventually launch fAsync.DoExecute
  fAsync.WaitStarted(10);                  // wait for actual port binding
  if fSock <> fAsync.fServer then // paranoid
    EHttpAsyncConnections.RaiseUtf8(
      '%.Create: inconsistent server socket publication', [self]);
end;

destructor THttpAsyncServer.Destroy;
begin
  // no more incoming request
  Shutdown;
  FreeAndNil(fHttp10Listener);
  // abort pending async processes
  if fAsync <> nil then
    fAsync.Shutdown;
  if fClientSockets<> nil then
    fClientSockets.Shutdown;
  // terminate the Execute thread
  if fExecuteEvent <> nil then
    fExecuteEvent.SetEvent; // release DoExecute
  inherited Destroy;
  // finalize all thread-pooled connections
  FreeAndNilSafe(fAsync);
  FreeAndNilSafe(fClientSockets);
  FreeAndNil(fHttp10Owner);
  // release associated context
  if fInterning <> nil then
  begin
    Dispose(fInterning);
    fInterning := nil;
  end;
  FreeAndNil(fExecuteEvent);
end;

procedure THttpAsyncServer.AddHttpPort(const Port: RawUtf8;
  const OnRequest: TOnHttpAsyncSimpleRequest; const OnIdle: TOnPollSocketsIdle;
  aOwner: TObject);
var
  listener: THttpAsyncPortListener;
begin
  if fHttp10Listener <> nil then
    EHttpAsyncConnections.RaiseUtf8('%.AddHttpPort: already added', [self]);
  if (Port = '') or
     not Assigned(OnRequest) then
    EHttpAsyncConnections.RaiseUtf8('%.AddHttpPort: invalid port or callback', [self]);
  fOnHttp10Request := OnRequest;
  try
    // a dedicated accept loop feeds the existing fAsync poller/thread pool
    listener := THttpAsyncPortListener.Create(self, Port, nil, OnIdle);
    fHttp10Listener := listener;
    fHttp10Owner := aOwner;
  except
    fOnHttp10Request := nil;
    raise;
  end;
end;

procedure THttpAsyncServer.AsyncResponse(Handle: TConnectionAsyncHandle;
  const Content, ContentType: RawUtf8; Status: cardinal;
  const CustomHeaders: RawUtf8);
var
  c: THttpAsyncServerConnection;
  tix, endtix: cardinal;
begin
  // thread-safe locate the connection using O(log(n)) Handle binary search
  endtix := 0;
  repeat
    c := fAsync.ConnectionFindAndWaitLock(Handle, {LockWrite=}false, {ms=}40);
    if c <> nil then
      break;
    if acoVerboseLog in fAsync.fOptions then
      fAsync.DoLog(sllTrace, 'AsyncResponse on locked #%', [Handle], self);
    if fAsync.ConnectionFind(Handle) = nil then
    begin
      fAsync.DoLog(sllWarning, 'AsyncResponse on closed #%', [Handle], self);
      exit;
    end;
    tix := GetTickSec;
    if endtix = 0 then
      endtix := tix + 5 // never retry forever
    else if tix > endtix then
      EHttpAsyncConnections.RaiseUtf8('%.AsyncResponse lock timeout', [self]);
  until false;
  // process within the read lock, since may respond before state is set
  try
    // verify expected connection state
    if (c.fHttp.State <> hrsWaitAsyncProcessing) or
       not (rfAsynchronous in c.fHttp.ResponseFlags) then // paranoid
    begin
      fAsync.DoLog(sllWarning, 'AsyncResponse(#%) failed state=%',
        [Handle, ToText(c.fHttp.State)^], self);
      exit; // will call c.UnLock()
    end;
    // finalize and send the response back to the client
    c.fRequest.RespStatus := Status;
    c.fRequest.OutContentStreamDiscard; // delayed Content replace any OutStream
    c.fRequest.OutContent := Content;
    c.fRequest.OutContentType := ContentType;
    if CustomHeaders <> '' then
      c.fRequest.OutCustomHeaders := CustomHeaders;
    if c.DoResponse(soContinue) = soClose then // don't involve hfConnectionClose
    begin
      if acoVerboseLog in fAsync.fOptions then
        fAsync.DoLog(sllTrace, 'final AsyncResponse: closing #%', [Handle], self);
      fAsync.fSockets.CloseConnection(TPollAsyncConnection(c), 'AsyncResponse');
    end;
  finally
    c.UnLock({LockWrite=}false); // unless CloseConnection set c := nil
  end;
end;

procedure THttpAsyncServer.AsyncHandleRetrieved(Request: THttpServerRequest);
var
  c: THttpAsyncServerConnection;
begin
  // AsyncResponse*() may be called from another thread before Request()
  // returned HTTP_ASYNCRESPONSE, so the connection must be found by its Handle,
  // but ProcessClientStart() delays its registration until the subscription
  // after Request() (with several threads): register it now - other requests,
  // e.g. HTTP/1.0 fast requests, are still not registered
  c := Request.Connection as THttpAsyncServerConnection;
  if (c <> nil) and
     not c.HasAnyFlag([fRegistered, fClosed, fInGC]) then // never a closed one
    fAsync.ConnectionAdd(c);
end;

function THttpAsyncServer.LockChunkConnection(Handle: TConnectionAsyncHandle;
  State: THttpRequestState; out Conn: THttpAsyncServerConnection): THttpAsyncChunkResult;
begin
  result := acrClosed;
  Conn := nil;
  if (fAsync = nil) or
     fShutdownInProgress then
    exit;
  // same read lock as AsyncResponse(): serializes HTTP processing and writes
  Conn := fAsync.ConnectionFindAndWaitLock(Handle);
  if Conn = nil then
  begin
    if fAsync.ConnectionFind(Handle) <> nil then
      result := acrBackpressure; // busy, not necessarily closed
    exit;
  end;
  // outbound HTTP connections may also be tracked by fAsync
  if not Conn.InheritsFrom(THttpAsyncServerConnection) or
     Conn.IsClosed or
     Conn.HasFlagFast(fSeparateWLock) or
     (Conn.fHttp.State <> State) or
     not (rfAsynchronous in Conn.fHttp.ResponseFlags) then
  begin
    Conn.UnLock(false);
    Conn := nil;
    exit;
  end;
  result := acrAccepted;
end;

function THttpAsyncServer.AsyncResponseStart(Handle: TConnectionAsyncHandle;
  Status: cardinal; const ContentType, CustomHeaders: RawUtf8): THttpAsyncChunkResult;
var
  c: THttpAsyncServerConnection;
  pc: TPollAsyncConnection absolute c;
  output: PRawByteStringBuffer;
begin
  result := acrInvalid;
  if (Status < HTTP_SUCCESS) or
     (Status > 599) or
     (Status = HTTP_NOCONTENT) or
     (Status = HTTP_RESETCONTENT) or
     (Status = HTTP_PARTIALCONTENT) or
     (Status = HTTP_NOTMODIFIED) or
     ((ContentType <> '') and
      (ContentType[1] = '!')) then
    exit;
  result := LockChunkConnection(Handle, hrsWaitAsyncProcessing, c);
  if result = acrAccepted then
  try
    result := acrInvalid;
    if c.fHttp.CommandMethod = 'CONNECT' then
      exit;
    result := acrBackpressure;
    if c.fWr.Len <> 0 then
      exit; // interim output may still be owned by IOCP
    try
      c.fRequest.RespStatus := Status;
      c.fRequest.OutContentStreamDiscard;
      c.fRequest.OutContent := '';
      c.fRequest.ErrorMessage := '';
      c.fRequest.OutContentType := ContentType;
      if CustomHeaders <> '' then
        c.fRequest.OutCustomHeaders := CustomHeaders;
      c.fHttp.ResponseFlags := c.fHttp.ResponseFlags -
        [rfAcceptRange, rfWantRange, rfRange];
      // one stream per TCP connection: no stale producer can address a new stream
      include(c.fHttp.HeaderFlags, hfConnectionClose);
      c.fRd.Reset; // discard any already received pipelined input
      output := c.fRequest.SetupResponse(c.fHttp, {compressgz=}-1,
        fAsync.fSockets.fSendBufferSize, {chunked=}true);
      c.fRespStatus := Status;
      // WriteNoClose may call AfterWrite immediately: don't finalize yet
      c.fHttp.State := hrsSendChunked;
      result := acrAccepted;
      if (output^.Len > ASYNC_CHUNK_MAXPENDING) or
         not fAsync.fSockets.WriteNoClose(pc, output^.Buffer, output^.Len, 0) then
        result := acrClosed;
    except
      fAsync.fSockets.CloseConnection(pc, 'AsyncResponseStart raised');
      raise;
    end;
    if result = acrClosed then
      fAsync.fSockets.CloseConnection(pc, 'AsyncResponseStart failed');
  finally
    c.UnLock(false); // CloseConnection may have set c := nil
  end;
end;

function THttpAsyncServer.AsyncResponseChunk(Handle: TConnectionAsyncHandle;
  Data: pointer; Len: PtrInt): THttpAsyncChunkResult;
var
  c: THttpAsyncServerConnection;
  pc: TPollAsyncConnection absolute c;
begin
  result := acrInvalid;
  if (Len < 0) or
     (Len > ASYNC_CHUNK_MAXPENDING - 16) or
     ((Len <> 0) and
      (Data = nil)) then
    exit;
  result := LockChunkConnection(Handle, hrsSendChunked, c);
  if result <> acrAccepted then
    exit;
  try
    if (Len = 0) or
       (PCardinal(c.fHttp.CommandMethod)^ = HEAD_32) then
      exit;
    // IOCP may still own fWr.Buffer: don't append/reallocate pending output
    if c.fWr.Len <> 0 then
      result := acrBackpressure
    else
      try
        if not c.WriteChunk(Data, Len) then
        begin
          result := acrClosed;
          fAsync.fSockets.CloseConnection(pc, 'AsyncResponseChunk failed');
        end;
      except
        fAsync.fSockets.CloseConnection(pc, 'AsyncResponseChunk raised');
        raise;
      end;
  finally
    c.UnLock(false);
  end;
end;

function THttpAsyncServer.AsyncResponseEnd(Handle: TConnectionAsyncHandle;
  Aborted: boolean): THttpAsyncChunkResult;
var
  c: THttpAsyncServerConnection;
  pc: TPollAsyncConnection absolute c;
begin
  result := LockChunkConnection(Handle, hrsSendChunked, c);
  if result = acrAccepted then
  try
    try
      if Aborted then
      begin
        fAsync.fSockets.CloseConnection(pc, 'AsyncResponseEnd aborted');
        exit;
      end;
      if c.fWr.Len <> 0 then
      begin
        // AfterWrite will send the terminator once the current frame drains
        c.fHttp.State := hrsSendChunkedEnd;
        exit;
      end;
      // send the last chunk while AfterWrite still sees an open stream
      if not (rfHttp10 in c.fHttp.ResponseFlags) and
         (PCardinal(c.fHttp.CommandMethod)^ <> HEAD_32) then
        if not fAsync.fSockets.WriteNoClose(c, @LAST_CHUNK, SizeOf(LAST_CHUNK), 0) then
        begin
          result := acrClosed;
          fAsync.fSockets.CloseConnection(pc, 'AsyncResponseEnd failed');
          exit;
        end;
      c.fHttp.State := hrsResponseDone;
      if c.fWr.Len = 0 then
      begin
        // direct send already drained: perform the usual completion once
        fAsync.fSockets.DoAfterWrite('AsyncResponseEnd', c);
        fAsync.fSockets.CloseConnection(pc, 'AsyncResponseEnd ended');
      end; // otherwise ProcessWrite will finalize and close after draining fWr
    except
      if c <> nil then
        fAsync.fSockets.CloseConnection(pc, 'AsyncResponseEnd raised');
      raise;
    end;
  finally
    c.UnLock(false);
  end;
end;

function THttpAsyncServer.AsyncResponsePending(Handle: TConnectionAsyncHandle): PtrInt;
var
  c: THttpAsyncServerConnection;
begin
  result := -1;
  case LockChunkConnection(Handle, hrsSendChunked, c) of
    acrBackpressure:
      result := -2;
    acrAccepted:
      try
        result := c.fWr.Len;
      finally
        c.UnLock(false);
      end;
  end;
end;

function THttpAsyncServer.Clients: THttpAsyncClientConnections;
begin
  result := fClientSockets;
  if result <> nil then
    exit;
  fSafe.Lock;
  if fClientSockets = nil then
    fClientSockets := THttpAsyncClientConnections.Create(fAsync, {timeoutsec=}0);
  fSafe.UnLock;
  result := fClientSockets;
end;

function THttpAsyncServer.GetExecuteState: THttpServerExecuteState;
begin
  result := fAsync.fExecuteState; // state comes from THttpAsyncConnections
  fExecuteMessage := fAsync.fExecuteMessage; // copy message
end;

function THttpAsyncServer.GetBanned: THttpAcceptBan;
begin
  result := fAsync.fBanned;
end;

{$ifdef OSWINDOWS}
function THttpAsyncServer.GetApiVersion: RawUtf8;
begin
  {$ifdef USE_WINIOCP}
  result := 'WinIocp';
  {$else}
  result := 'WinSock';
  {$endif USE_WINIOCP}
end;
{$endif OSWINDOWS}

procedure THttpAsyncServer.IdleEverySecond;
var
  tix, cleaned: cardinal;
  T: TSynSystemTime;
begin
  // no need to use the global HttpDateNowUtc and its GetTickCount64 API call
  if hsoIncludeDateHeader in fOptions then
  begin
    FromGlobalTime(T, {local=}false);
    fHttpDateNowUtcSafe.Lock;
    T.ToHttpDateShort(fHttpDateNowUtc, 'GMT'#13#10, 'Date: ');
    fHttpDateNowUtcSafe.UnLock;
  end;
  // ensure log file(s) are flushed/consolidated if needed
  DoIdle(fAsync.fLastOperationMS, fAsync.fLastOperationSec);
  // clean interned HTTP headers at least every 16 secs
  if (fInterning <> nil) and
     (fAsync <> nil) then
  begin
    tix := fAsync.LastOperationSec shr 4;
    if (fInterning^.Count > 1000) or // is the slot highly used (DDos?)
       (fInterningTix <> tix) then
    begin
      cleaned := fInterning^.Clean(1);
      if (cleaned > 500) or
         ((cleaned <> 0) and
          (hsoLogVerbose in Options)) then
        fAsync.DoLog(sllTrace,
          'IdleEverySecond: cleaned % interned headers', [cleaned], self);
      fInterningTix := tix;
    end;
  end;
end;

procedure THttpAsyncServer.AppendHttpDate(var Dest: TRawByteStringBuffer);
begin
  fHttpDateNowUtcSafe.Lock;          // paranoid lock
  Dest.AppendShort(fHttpDateNowUtc); // set by IdleEverySecond
  fHttpDateNowUtcSafe.UnLock;
end;

function THttpAsyncServer.GetHttpQueueLength: cardinal;
begin
  result := fAsync.fMaxPending;
end;

procedure THttpAsyncServer.SetHttpQueueLength(aValue: cardinal);
begin
  fAsync.fMaxPending := aValue;
end;

function THttpAsyncServer.GetConnectionsActive: cardinal;
begin
  result := fAsync.ConnectionCount;
end;

procedure THttpAsyncServer.DoExecute;
var
  {$ifndef USE_WINIOCP}
  notif: TPollSocketResult;
  ms: integer;
  {$endif USE_WINIOCP}
  tix64: Int64;
  tix, lasttix, idle, lastidle: cardinal;
  msidle, mscallbacks: integer;
  pname: RawUtf8;
begin
  // call ProcessIdleTix - and POSIX Send() output packets in the background
  try
    if fAsync = nil then // paranoid
      EHttpAsyncConnections.RaiseUtf8('%.Execute with no Async', [self]);
    pname := fAsync.ProcessName;
    fAsync.DoLog(sllTrace, 'Execute: main % loop over %', [pname, fSock], self);
    IdleEverySecond; // initialize idle process (e.g. fHttpDateNowUtc)
    tix := GetTickSec shr 6; // delay=500 after 64 seconds idle
    lasttix := tix;
    lastidle := 0;
    mscallbacks := 0;
    if fCallbackSendDelay <> nil then
      mscallbacks := fCallbackSendDelay^;
    {$ifndef USE_WINIOCP}
    ms := 1000; // fine if OnGetOneIdle is called in-between
    if fAsync.fSocketsEpoll then
      if mscallbacks <> 0 then
        ms := mscallbacks; // for WebSockets frame gathering
    {$endif USE_WINIOCP}
    while not (fShutdownInProgress or
               Terminated or
               fAsync.Terminated) do
    begin
      {$ifndef USE_WINIOCP}
      fAsync.ProcessRelayWork;
      if fAsync.Terminated or fShutdownInProgress then
        break;
      if fAsync.fSockets.fWrite.SubscribeCount +
         fAsync.fSockets.fWrite.Count = 0  then
      {$endif USE_WINIOCP}
      begin
        // no socket/poll/epoll API nedeed (most common case)
        idle := mormot.core.os.GetTickCount64 shr 6;
        if lastidle = idle then
          msidle := 10                 // WaitFor(10) up to 64ms
        else if (mscallbacks <> 0) and // typically = 10ms
                (tix = lasttix) then
          msidle := mscallbacks        // delayed SendFrames gathering
        else if (fAsync.fGC1.Count = 0) or
                (fAsync.fKeepConnectionInstanceMS > 500 * 2) then
          msidle := 500                // idle server
        else         // default fKeepConnectionInstanceMS = 100ms
          msidle := fAsync.fKeepConnectionInstanceMS shr 1; // follow GC pace
        lastidle := idle;
        fExecuteEvent.WaitFor(msidle);
        if fShutdownInProgress or
           Terminated or
           fAsync.Terminated then
          break;
        // periodic trigger of IdleEverySecond and ProcessIdleTixSendFrames
        tix64 := mormot.core.os.GetTickCount64;
        tix := tix64 shr 16; // check SendFrame idle after 1 minute (64K ms)
        fAsync.ProcessIdleTix(self, tix64);
        if (mscallbacks <> 0) and
           //TODO: set and check fCallbackOutgoingCount>0 instead?
           (fAsync.fConnectionCount <> 0) then
          lasttix := tix; // need mscallbacks for upgraded connections
      {$ifndef USE_WINIOCP}
      end
      else
      begin
        // some huge packets queued for async sending (less common)
        // note: fWrite.GetOne() calls ProcessIdleTix() while looping
        if fAsync.fSockets.fWrite.GetOne(ms, 'W', notif) then
          fAsync.fSockets.ProcessWrite(notif, 0);
        if mscallbacks <> 0 then
        begin
          tix := mormot.core.os.GetTickCount64 shr 16; // see above
          lasttix := tix;
        end;
      {$endif USE_WINIOCP}
      end;
    end;
  except
    on E: Exception do
      // callback exceptions should all be catched: so we assume that any
      // exception in mORMot code should be considered as fatal
      fAsync.DoLog(sllWarning, 'Execute raised uncatched % -> terminate %',
        [PClass(E)^, pname], self);
  end;
  fAsync.DoLog(sllInfo, 'Execute: done W %', [pname], self);
end;


end.
