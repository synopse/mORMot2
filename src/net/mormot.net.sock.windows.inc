{
  This file is a part of the Open Source Synopse mORMot framework 2,
  licensed under a MPL/GPL/LGPL three license - see LICENSE.md

  Implements WinSock2 API calls, as used by mormot.net.sock.pas on Windows.
  Using our own unit makes code easier to maintain between Delphi/FPC versions,
  and allow to increase FD_SETSIZE for better TPollSocketSelect performance.
  Oldest Delphis didn't even include WinSock2.pas, so we redefined everything.
}

uses
  Windows,
  mormot.lib.sspi; // for Low-Level SSPI/SChannel Functions


{ ******** WinSock2 Type Definitions }

const
  ws2 = 'ws2_32.dll';
  host_file = 'c:\windows\system32\drivers\etc\hosts';

const
  // default on Windows is 64, but we grow it to 512 for TPollSocketSelect
  // as stated by Raymond Chen: "you can make FD_SETSIZE bigger if you need to"
  // https://devblogs.microsoft.com/oldnewthing/20161221-00/?p=94985
  // -> Xitami uses 1024 since 1996
  // -> safe since our TFDSet is INTERNAL to this unit, and never published :)
  // -> not too big, since TFDSet is allocated on stack
  FD_SETSIZE = 512;

type
  /// a socket is always pointer-sized on Windows
  // - we also use PtrInt on POSIX to cast it as TNetSocket = ^PNetSocketWrap
  TSocket = PtrInt;

  TSockLen = integer;

  PFDSet = ^TFDSet;
  TFDSet = record
    fd_count: integer;
    fd_array: array[0 .. FD_SETSIZE - 1] of TSocket;
  end;

const
  FIONREAD = $4004667f;
  FIONBIO  = $8004667e;
  FIOASYNC = $8004667d;

type
  PTimeVal = ^TTimeVal;
  TTimeVal = record
    tv_sec: integer;
    tv_usec: integer;
  end;

const
  IPPROTO_IP     =   0;	   // Abstract
  IPPROTO_ICMP   =   1;	   // Internet Control Message Protocol
  IPPROTO_IGMP   =   2;	   // Internet Group Management Protocol
  IPPROTO_TCP    =   6;	   // TCP
  IPPROTO_UDP    =   17;   // User Datagram Protocol
  IPPROTO_IPV6   =   41;
  IPPROTO_ICMPV6 =   58;

const
  SIO_GET_EXTENSION_FUNCTION_POINTER = $c8000006;
  WSAID_ACCEPTEX: TGuid =
    (D1: $b5367df1; D2: $cbac; D3: $11cf;
     D4: ($95, $ca, $00, $80, $5f, $48, $a1, $92));
  WSAID_GETACCEPTEXSOCKADDRS: TGuid =
    (D1: $b5367df2; D2: $cbac; D3: $11cf;
     D4: ($95, $ca, $00, $80, $5f, $48, $a1, $92));
  WSAID_CONNECTEX: TGuid = (
    D1: $25a207b9; D2:$ddf3; D3:$4660;
    D4: ($8e, $e9, $76, $e5, $8c, $74, $06, $3e));
  {
  WSAID_TRANSMITFILE: TGuid =
    (D1: $b5367df0; D2: $cbac; D3: $11cf;
     D4: ($95, $ca, $00, $80, $5f, $48, $a1, $92));
  }

type
  TSockAddrIn = packed record
    case integer of
      0: (sin_family: word;
          sin_port:   word;
          sin_addr:   TNetIP4;
          sin_zero:   Int64);
      1: (sa_family:  word;
          sa_data:    array[0..13] of AnsiChar)
  end;
  PSockAddrIn = ^TSockAddrIn;

  TSockAddrIn6 = packed record
    sin6_family:   word;     // AF_INET6
    sin6_port:     word;     // Transport level port number
    sin6_flowinfo: cardinal; // IPv6 flow information
    sin6_addr:     TNetIP6; // IPv6 address
    sin6_scope_id: cardinal; // IF number for link-local, SITE id for site-local
  end;
  PSockAddrIn6 = ^TSockAddrIn6;

  // structure used by kernel to store most addresses
  TSockAddr = TSockAddrIn;
  PSockAddr = ^TSockAddr;

const
  INADDR_ANY       = $00000000;
  INADDR_LOOPBACK  = $7f000001;
  INADDR_BROADCAST = $ffffffff;
  INADDR_NONE      = $ffffffff;
  ADDR_ANY	   = INADDR_ANY;
  INVALID_SOCKET   = TSocket(NOT(0));
  SOCKET_ERROR	   = -1;

const
  IP_OPTIONS          = 1;
  IP_HDRINCL          = 2;
  IP_TOS              = 3;          // set/get IP Type Of Service
  IP_TTL              = 4;          // set/get IP Time To Live
  IP_MULTICAST_IF     = 9;          // set/get IP multicast interface
  IP_MULTICAST_TTL    = 10;         // set/get IP multicast timetolive
  IP_MULTICAST_LOOP   = 11;         // set/get IP multicast loopback
  IP_ADD_MEMBERSHIP   = 12;         // add  an IP group membership
  IP_DROP_MEMBERSHIP  = 13;         // drop an IP group membership
  IP_DONTFRAGMENT     = 14;         // set/get IP Don't Fragment flag

  IP_DEFAULT_MULTICAST_TTL   = 1;   // normally limit m'casts to 1 hop
  IP_DEFAULT_MULTICAST_LOOP  = 1;   // normally hear sends if a member
  IP_MAX_MEMBERSHIPS         = 20;  // per socket; must fit in one mbuf

  SOL_SOCKET      = $ffff;          // options for socket level

  // Option flags per-socket
  SO_DEBUG        = $0001;          // turn on debugging info recording
  SO_ACCEPTCONN   = $0002;          // socket has had listen()
  SO_REUSEADDR    = $0004;          // allow local address reuse
  SO_KEEPALIVE    = $0008;          // keep connections alive
  SO_DONTROUTE    = $0010;          // just use interface addresses
  SO_BROADCAST    = $0020;          // permit sending of broadcast msgs
  SO_USELOOPBACK  = $0040;          // bypass hardware when possible
  SO_LINGER       = $0080;          // linger on close if data present
  SO_OOBINLINE    = $0100;          // leave received OOB data in line
  SO_DONTLINGER   = $ff7f;
  // Additional options
  SO_SNDBUF       = $1001;          // send buffer size
  SO_RCVBUF       = $1002;          // receive buffer size
  SO_SNDLOWAT     = $1003;          // send low-water mark
  SO_RCVLOWAT     = $1004;          // receive low-water mark
  SO_SNDTIMEO     = $1005;          // send timeout
  SO_RCVTIMEO     = $1006;          // receive timeout
  SO_ERROR        = $1007;          // get error status and clear
  SO_TYPE         = $1008;          // get socket type
  // WinSock 2 extension -- new options
  SO_GROUP_ID       = $2001;        // ID of a socket group}
  SO_GROUP_PRIORITY = $2002;        // the relative priority within a group}
  SO_MAX_MSG_SIZE   = $2003;        // maximum message size
  SO_PROTOCOL_INFOA = $2004;        // WSAPROTOCOL_INFOA structure
  SO_PROTOCOL_INFOW = $2005;        // WSAPROTOCOL_INFOW structure
  SO_PROTOCOL_INFO  = SO_PROTOCOL_INFOA;
  PVD_CONFIG        = $3001;        // configuration info for service provider
  // Option for opening sockets for synchronous access
  SO_SYNCHRONOUS_ALERT    = $10;
  SO_SYNCHRONOUS_NONALERT = $20;
  // Other NT-specific options
  SO_OPENTYPE              = $7008;
  SO_MAXDG                 = $7009;
  SO_MAXPATHDG             = $700a;
  SO_UPDATE_ACCEPT_CONTEXT = $700b;
  SO_UPDATE_CONNECT_CONTEXT = $7010;
  SO_CONNECT_TIME          = $700c;

  SOMAXCONN       = $7fffffff;

  IPV6_UNICAST_HOPS      = 8;  // ???
  IPV6_MULTICAST_IF      = 9;  // set/get IP multicast i/f
  IPV6_MULTICAST_HOPS    = 10; // set/get IP multicast ttl
  IPV6_MULTICAST_LOOP    = 11; // set/get IP multicast loopback
  IPV6_JOIN_GROUP        = 12; // add an IP group membership
  IPV6_LEAVE_GROUP       = 13; // drop an IP group membership

  // getnameinfo constants
  NI_MAXHOST	   = 1025;
  NI_MAXSERV	   = 32;
  NI_NOFQDN 	   = $1;
  NI_NUMERICHOST   = $2;
  NI_NAMEREQD	   = $4;
  NI_NUMERICSERV   = $8;
  NI_DGRAM         = $10;

const
  SOCK_STREAM     = 1;         // stream socket
  SOCK_DGRAM      = 2;         // datagram socket
  SOCK_RAW        = 3;         // raw-protocol interface
  SOCK_RDM        = 4;         // reliably-delivered message
  SOCK_SEQPACKET  = 5;         // sequenced packet stream

  // TCP options
  TCP_NODELAY     = $0001;

  // Address families
  AF_UNSPEC       = 0;         // unspecified
  AF_INET         = 2;         // internetwork: UDP, TCP, etc
  AF_INET6        = 23;        // Internetwork Version 6
  AF_MAX          = 24;

  // Protocol families, same as address families for now
  PF_UNSPEC       = AF_UNSPEC;
  PF_INET         = AF_INET;
  PF_INET6        = AF_INET6;
  PF_MAX          = AF_MAX;

type
  PAddrInfo = ^TAddrInfo;
  TAddrInfo = record
    ai_flags: integer;       // AI_PASSIVE, AI_CANONNAME, AI_NUMERICHOST
    ai_family: integer;      // PF_xxx
    ai_socktype: integer;    // SOCK_xxx
    ai_protocol: integer;    // 0 or IPPROTO_xxx for IPv4 and IPv6
    ai_addrlen: integer;     // Length of ai_addr
    ai_canonname: PAnsiChar; // Canonical name for nodename
    ai_addr: PSockAddr;      // Binary address
    ai_next: PAddrInfo;      // Next structure in linked list
  end;

const
  // Flags used in "hints" argument to getaddrinfo()
  AI_PASSIVE     = $1;  // Socket address will be used in bind() call
  AI_CANONNAME   = $2;  // Return canonical name in first ai_canonname
  AI_NUMERICHOST = $4;  // Nodename must be a numeric address AnsiString

type
  // Structure used for manipulating the linger option
  PLinger = ^TLinger;
  TLinger = packed record
    l_onoff: word;
    l_linger: word;
  end;

const
  MSG_NOSIGNAL  = $00;  // do not generate SIGPIPE (not defined on Windows)
  MSG_OOB       = $01;  // Process out-of-band data
  MSG_PEEK      = $02;  // Peek at incoming messages

const
  // All Windows Sockets error constants are biased by WSABASEERR offset
  WSABASEERR              = 10000;

  // Windows Sockets definitions of regular Microsoft C error constants
  WSAEINTR                = WSABASEERR + 4;  // legacy flag
  WSAEBADF                = WSABASEERR + 9;
  WSAEACCES               = WSABASEERR + 13;
  WSAEFAULT               = WSABASEERR + 14;
  WSAEINVAL               = WSABASEERR + 22;
  WSAEMFILE               = WSABASEERR + 24;

  // Windows Sockets definitions of regular Berkeley error constants
  WSAEWOULDBLOCK          = WSABASEERR + 35;
  WSAEINPROGRESS          = WSABASEERR + 36;
  WSAEALREADY             = WSABASEERR + 37;
  WSAENOTSOCK             = WSABASEERR + 38;
  WSAEDESTADDRREQ         = WSABASEERR + 39;
  WSAEMSGSIZE             = WSABASEERR + 40;
  WSAEPROTOTYPE           = WSABASEERR + 41;
  WSAENOPROTOOPT          = WSABASEERR + 42;
  WSAEPROTONOSUPPORT      = WSABASEERR + 43;
  WSAESOCKTNOSUPPORT      = WSABASEERR + 44;
  WSAEOPNOTSUPP           = WSABASEERR + 45;
  WSAEPFNOSUPPORT         = WSABASEERR + 46;
  WSAEAFNOSUPPORT         = WSABASEERR + 47;
  WSAEADDRINUSE           = WSABASEERR + 48;
  WSAEADDRNOTAVAIL        = WSABASEERR + 49;
  WSAENETDOWN             = WSABASEERR + 50;
  WSAENETUNREACH          = WSABASEERR + 51;
  WSAENETRESET            = WSABASEERR + 52;
  WSAECONNABORTED         = WSABASEERR + 53;
  WSAECONNRESET           = WSABASEERR + 54;
  WSAENOBUFS              = WSABASEERR + 55;
  WSAEISCONN              = WSABASEERR + 56;
  WSAENOTCONN             = WSABASEERR + 57;
  WSAESHUTDOWN            = WSABASEERR + 58;
  WSAETOOMANYREFS         = WSABASEERR + 59;
  WSAETIMEDOUT            = WSABASEERR + 60;
  WSAECONNREFUSED         = WSABASEERR + 61;
  WSAELOOP                = WSABASEERR + 62;
  WSAENAMETOOLONG         = WSABASEERR + 63;
  WSAEHOSTDOWN            = WSABASEERR + 64;
  WSAEHOSTUNREACH         = WSABASEERR + 65;
  WSAENOTEMPTY            = WSABASEERR + 66;
  WSAEPROCLIM             = WSABASEERR + 67;
  WSAEUSERS               = WSABASEERR + 68;
  WSAEDQUOT               = WSABASEERR + 69;
  WSAESTALE               = WSABASEERR + 70;
  WSAEREMOTE              = WSABASEERR + 71;

  // Extended Windows Sockets error constant definitions
  WSASYSNOTREADY          = WSABASEERR + 91;
  WSAVERNOTSUPPORTED      = WSABASEERR + 92;
  WSANOTINITIALISED       = WSABASEERR + 93;
  WSAEDISCON              = WSABASEERR + 101;
  WSAENOMORE              = WSABASEERR + 102;
  WSAECANCELLED           = WSABASEERR + 103;
  WSAEEINVALIDPROCTABLE   = WSABASEERR + 104;
  WSAEINVALIDPROVIDER     = WSABASEERR + 105;
  WSAEPROVIDERFAILEDINIT  = WSABASEERR + 106;
  WSASYSCALLFAILURE       = WSABASEERR + 107;
  WSASERVICE_NOT_FOUND    = WSABASEERR + 108;
  WSATYPE_NOT_FOUND       = WSABASEERR + 109;
  WSA_E_NO_MORE           = WSABASEERR + 110;
  WSA_E_CANCELLED         = WSABASEERR + 111;
  WSAEREFUSED             = WSABASEERR + 112;

  // Error return codes from gethostbyname and gethostbyaddr
  // Authoritative Answer: Host not found
  WSAHOST_NOT_FOUND   = WSABASEERR + 1001;
  // Non-Authoritative: Host not found, or SERVERFAIL
  WSATRY_AGAIN        = WSABASEERR + 1002;
  // Non recoverable errors, FORMERR, REFUSED, NOTIMP
  WSANO_RECOVERY      = WSABASEERR + 1003;
  // Valid name, no data record of requested type
  WSANO_DATA          = WSABASEERR + 1004;
  // no address, look for MX record
  WSANO_ADDRESS       = WSANO_DATA;

  // regular error codes as returned by the WinSock 2 extension
  WSAIOPENDING        = ERROR_IO_PENDING;
  WSAIOINCOMPLETE     = ERROR_IO_INCOMPLETE;
  WSAINVALIDHANDLE    = ERROR_INVALID_HANDLE;
  WSAINVALIDPARAMETER = ERROR_INVALID_PARAMETER;
  WSANOTENOUGHMEMORY  = ERROR_NOT_ENOUGH_MEMORY;
  WSAOPERATIONABORTED = ERROR_OPERATION_ABORTED;

const
  WSADESCRIPTION_LEN  =   256;
  WSASYS_STATUS_LEN   =   128;

  SHUT_RD   = 0;  // = SD_RECEIVE
  SHUT_WR   = 1;  // = SD_SEND
  SHUT_RDWR = 2;  // = SD_BOTH

type
  PWSAData = ^TWSAData;
  TWSAData = record
    wVersion: word;
    wHighVersion: word;
    {$ifdef WIN64}
    iMaxSockets: word;
    iMaxUdpDg: word;
    lpVendorInfo: PAnsiChar;
    szDescription:  array[0..WSADESCRIPTION_LEN] of AnsiChar;
    szSystemStatus: array[0..WSASYS_STATUS_LEN] of AnsiChar;
    {$else}
    szDescription:  array[0..WSADESCRIPTION_LEN] of AnsiChar;
    szSystemStatus: array[0..WSASYS_STATUS_LEN] of AnsiChar;
    iMaxSockets: word;
    iMaxUdpDg: word;
    lpVendorInfo: PAnsiChar;
    {$endif WIN64}
  end;
  WSAData = TWSAData;

  PTransmitFileBuffers = ^TTransmitFileBuffers;
  TTransmitFileBuffers = record
    Head: pointer;
    HeadLength: cardinal;
    Tail: pointer;
    TailLength: cardinal;
 end;

const
  _ST: array[TNetLayer] of integer = (
    SOCK_STREAM,
    SOCK_DGRAM,
    0);
  _IP: array[TNetLayer] of integer = (
    IPPROTO_TCP,
    IPPROTO_UDP,
    0);
  _SF: array[TNetFamily] of integer = (
    0,
    AF_INET,
    AF_INET6,
    0);


{ ******** WinSock2 API calls }

function WSAStartup(wVersionRequired: word; var WSData: TWSAData): integer; stdcall;
  external ws2 name 'WSAStartup';

function WSACleanup: integer; stdcall;
  external ws2 name 'WSACleanup';

function RawSocketErrNo: integer; stdcall;
  external ws2 name 'WSAGetLastError';

function getaddrinfo(NodeName, ServName: PAnsiChar; Hints: PAddrInfo;
   var Addrinfo: PAddrInfo): integer; stdcall;
  external ws2 name 'getaddrinfo';

procedure freeaddrinfo(ai: PAddrInfo); stdcall;
  external ws2 name 'freeaddrinfo';

function socket(af, struct, protocol: integer): TSocket; stdcall;
  external ws2 name 'socket';

function setsockopt(s: TSocket; level, optname: integer;
   optval: pointer; optlen: integer): integer; stdcall;
  external ws2 name 'setsockopt';

function getsockopt(s: TSocket; level, optname: integer;
   optval: pointer; optlen: PInteger): integer; stdcall;
  external ws2 name 'getsockopt';

function ioctlsocket(s: TSocket; cmd: cardinal; arg: PCardinal): integer; stdcall;
  external ws2 name 'ioctlsocket';

function shutdown(s: TSocket; how: integer): integer; stdcall;
  external ws2 name 'shutdown';

function closesocket(s: TSocket): integer; stdcall;
  external ws2 name 'closesocket';

function getnameinfo(addr: PSockAddr; namelen: integer; host: PAnsiChar;
   hostlen: cardinal; serv: PAnsiChar; servlen: cardinal; flags: integer): integer; stdcall;
  external ws2 name 'getnameinfo';

function bind(s: TSocket; addr: PSockAddr; namelen: integer): integer; stdcall;
  external ws2 name 'bind';

function listen(s: TSocket; backlog: integer): integer; stdcall;
  external ws2 name 'listen';

function accept(s: TSocket; addr: PSockAddr; var addrlen: integer): TSocket; stdcall;
  external ws2 name 'accept';

function connect(s: TSocket; name: PSockAddr; namelen: integer): integer; stdcall;
  external ws2 name 'connect';

function select(nfds: integer; readfds, writefds, exceptfds: PFDSet;
   timeout: PTimeVal): integer; stdcall;
  external ws2 name 'select';

function recv(s: TSocket; Buf: pointer; len, flags: integer): integer; stdcall;
  external ws2 name 'recv';

type
  TWsaBuf = record
    cLength: cardinal;
    pBuffer: pointer;
  end;
  PWsaBuf = ^TWsaBuf;

function WSAConnect(s: TSocket; name: PSockAddr; namelen: integer;
   caller, callee, sqos, gqos: pointer): integer; stdcall;
  external ws2 name 'WSAConnect';

function WSARecv(s: TSocket; var lpBuffers: TWsaBuf; dwBufferCount: cardinal;
   var lpNumberOfBytesRecvd: cardinal; var lpFlags: cardinal;
   lpOverlapped: POverlapped; lpCompletionRoutine: pointer = nil): integer; stdcall;
  external ws2 name 'WSARecv';

function WSASend(s: TSocket; var lpBuffers: TWsaBuf; dwBufferCount: cardinal;
   var lpNumberOfBytesRecvd: cardinal; dwFlags: cardinal;
   lpOverlapped: POverlapped; lpCompletionRoutine: pointer = nil): integer; stdcall;
  external ws2 name 'WSASend';

function WSAIoctl(s: TSocket; dwIoControlCode: cardinal; lpvInBuffer: pointer;
   cbInBuffer: cardinal; lpvOutBuffer: pointer; cbOutBuffer: cardinal;
   lpcbBytesReturned: PCardinal; lpOverlapped: POverlapped;
   lpCompletionRoutine: pointer): integer; stdcall;
  external ws2 name 'WSAIoctl';

function WSAGetOverlappedResult(s: TSocket; lpOverlapped: POverlapped;
   var lpcbTransfer: cardinal; fWait: cardinal; var lpdwFlags: cardinal): cardinal;
  stdcall; external ws2 name 'WSAGetOverlappedResult';

function recvfrom(s: TSocket; Buf: pointer; len, flags: integer;
   from: PSockAddr; fromlen: Pinteger): integer; stdcall;
  external ws2 name 'recvfrom';

function send(s: TSocket; Buf: pointer; len, flags: integer): integer; stdcall;
  external ws2 name 'send';

function sendto(s: TSocket; Buf: pointer; len, flags: integer;
   addrto: PSockAddr; tolen: integer): integer; stdcall;
  external ws2 name 'sendto';

function getsockname(s: TSocket; name: PSockAddr; var namelen: integer): integer; stdcall;
  external ws2 name 'getsockname';

function getpeername(s: TSocket; name: PSockAddr; var namelen: integer): integer; stdcall;
  external ws2 name 'getpeername';

function doaccept(s: TSocket; addr: PSockAddr; var async: boolean): TSocket;
var
  len: integer;
begin
  len := SOCKADDR_SIZE;
  result  := accept(s, addr, len);
  // no accept4() on Windows -> async will be done later
end;

var
  // Vista+ API - nil on Windows XP
  IocpCancelIoEx: function(hFile: THandle;
    lpOverlapped: POverlapped): BOOL; stdcall;
  // some extended WinSock functions resolved in InitializeUnit below
  acceptex: function(ListenSocket, AcceptSocket: TSocket; pOutBuff: pointer;
    ReceiveDataLen, LocalAddrLen, RemoteAddrLen: DWord; var BytesReceived: DWord;
    pOverlapped: POverlapped): BOOL; stdcall;
  getacceptexsockaddrs: procedure(lpOutputBuffer: pointer;
    dwReceiveDataLength, dwLocalAddressLength, dwRemoteAddressLength: DWord;
    var LocalSockaddr: PSockAddr; var LocalSockaddrLength: integer;
    var RemoteSockaddr: PSockAddr; var RemoteSockaddrLength: integer); stdcall;
  connectex: function(Sock: TSocket; Name: PSockAddr; NameLen: integer;
    SendBuf: pointer; SendLen: DWord; var BytesSent: DWord;
    Overlapped: POverlapped): BOOL; stdcall;
  {
  transmitfile: function(s: TSocket; hFile: THandle;
    NumberOfBytesToWrite, NumberOfBytesPerSend: DWord; pOvp: POverlapped;
    pTransmitBuffers: PTransmitFileBuffers; dwFlags: DWord): BOOL; stdcall;
  }


{ ******** TNetSocket Cross-Platform Wrapper }

{ TNetAddr }

function SetWinAddr(const host, port: RawUtf8; family: cardinal; layer: TNetLayer;
  var addr): boolean;
var
  h: TAddrInfo;
  res: PAddrInfo;
begin
  // use regular WinAPI resolution for known addresses or host names
  FillCharFast(h, SizeOf(h), 0);
  h.ai_family := family;
  h.ai_socktype := _ST[layer];
  h.ai_protocol := _IP[layer];
  res := nil;
  result := getaddrinfo(pointer(host), pointer(port), @h, res) = NO_ERROR;
  if result then
    // return the first result - fill the whole TSockAddr structure
    MoveFast(res^.ai_addr^, addr, res^.ai_addrlen);
  if res <> nil then
    freeaddrinfo(res);
end;

function TNetAddr.SetFrom(const address, addrport: RawUtf8; layer: TNetLayer): TNetResult;
begin
  Clear;
  if layer = nlUnix then
    result := nrNotImplemented
  else if address = '' then
    result := nrNotFound
  else if not ParsePort(addrport) then
    result := nrInvalidParameter
  else
    // first check most simple IPv4/IPv6 resolution (maybe using mormot.net.dns)
    if SetFromIP4(address, false) or
       SetFromIP6(address) or // Inet6Pton() OS API is faster than getaddrinfo
       // fallback to OS getaddrinfo() resolution, first try as IPv4, then IPv6
       SetWinAddr(address, addrport, AF_INET,  layer, Addr) or
       SetWinAddr(address, addrport, AF_INET6, layer, Addr) then
    result := nrOk
  else
    result := nrNotFound;
end;


{ TNetSocketWrap }

procedure TNetSocketWrap.SetSendTimeout(ms: integer);
begin
  // WinAPI expects the time out directly as ms integer
  SetOpt(SOL_SOCKET, SO_SNDTIMEO, @ms, SizeOf(ms));
end;

procedure TNetSocketWrap.SetReceiveTimeout(ms: integer);
begin
  SetOpt(SOL_SOCKET, SO_RCVTIMEO, @ms, SizeOf(ms));
end;

procedure TNetSocketWrap.SetReuseAddrPort;
begin
  // do nothing on Windows
end;

procedure TNetSocketWrap.ReusePort;
var
  v: integer;
begin
  v := ord(true);
  SetOpt(SOL_SOCKET, SO_REUSEADDR, @v, SizeOf(v));
end;

procedure TNetSocketWrap.SetLinger(linger: integer);
var
  v: TLinger;
begin
  v.l_onoff := ord(linger >= 0);
  v.l_linger := MinPtrInt(high(word), MaxPtrInt(0, linger)); // 16-bit field
  // best effort (no exception): may be called during socket shutdown
  setsockopt(TSocket(@self), SOL_SOCKET, SO_LINGER, @v, SizeOf(v));
end;

procedure TNetSocketWrap.SetCork(cork: boolean);
begin
  // do nothing on Windows
end;

type
  TTCPKeepAlive = record
    onoff: cardinal;
    keepalivetime: cardinal;
    keepaliveinterval: cardinal;
  end;
const
  IOC_IN             = DWORD($80000000);
  IOC_VENDOR         = DWORD($18000000);
  SIO_KEEPALIVE_VALS = IOC_IN or IOC_VENDOR or 4;

  TCP_KEEPIDLE  = 3;
  TCP_KEEPINTVL = 17;
  TCP_KEEPCNT   = 16;

procedure TNetSocketWrap.SetKeepAliveTcp(idle, intvl, cnt: cardinal);
var
  ka: TTCPKeepAlive;
  ret: DWORD;
  s: TSocket;
begin
  s := TSocket(@self);
  // first try the newest API available
  if (OSVersion32.win >= wEleven) or // Windows 11 or Windows Server 2019
     ((OSVersion32.win in [wTen, wTen_64]) and // Windows 10 1709 (16299)
      (OSVersion32.winbuild >= 16299)) then
    if setsockopt(s, IPPROTO_TCP, TCP_KEEPIDLE, @idle, SizeOf(idle)) = NO_ERROR then
    begin
      setsockopt(s, IPPROTO_TCP, TCP_KEEPINTVL, @intvl, SizeOf(intvl));
      setsockopt(s, IPPROTO_TCP, TCP_KEEPCNT,   @cnt, SizeOf(cnt));
      exit;
    end;
  // fallback to SIO_KEEPALIVE_VALS for Windows 7/8/2016 - cnt not handled
  ka.onoff := 1;
  ka.keepalivetime := idle * 1000;
  ka.keepaliveinterval := intvl * 1000;
  WSAIoctl(s, SIO_KEEPALIVE_VALS, @ka, SizeOf(ka), nil, 0, @ret, nil, nil);
end;

const
  // https://techcommunity.microsoft.com/t5/networking-blog/ledbat-background-data-transfer-for-windows/ba-p/3639278
  SIO_PRIORITY_HINT = integer($98000018); // _WSAIOW(IOC_VENDOR,$18)
  SocketPriorityHintVeryLow = 0;
  SocketPriorityHintLow = 1;
  SocketPriorityHintNormal = 2;
  SocketMaximumPriorityHintType = 3;

procedure TNetSocketWrap.SetLowPriority;
var
  v: integer;
begin
  v := SocketPriorityHintVeryLow;
  setsockopt(TSocket(@self), SOL_SOCKET, SIO_PRIORITY_HINT, @v, SizeOf(v));
  // don't call SetOpt() which raise ENetSock on oldest Windows
end;

function TNetSocketWrap.HasLowPriority: boolean;
var
  v, l: integer;
begin
  v := -1;
  l := SizeOf(v);
  result :=
    (getsockopt(TSocket(@self), SOL_SOCKET, SIO_PRIORITY_HINT, @v, @l) = NO_ERROR) and
    (v = SocketPriorityHintVeryLow);
end;

// no POSIX signals interception needed for Send/Recv/SendTo/RecvFrom on WinAPI

function TNetSocketWrap.Send(Buf: pointer; var len: integer;
  rawError: PNetErrorInt): TNetResult;
begin
  if @self = nil then
    result := nrNoSocket
  else
  begin
    len := mormot.net.sock.send(TSocket(@self), Buf, len, MSG_NOSIGNAL);
    // man send: Upon success, send() returns the number of bytes sent
    // - otherwise, -1 is returned and errno set to indicate the error
    if len < 0 then
      result := NetLastError(NO_ERROR, rawError)
    else
      result := nrOK;
  end;
end;

function TNetSocketWrap.Recv(Buf: pointer; var len: integer;
  rawError: PNetErrorInt): TNetResult;
begin
  if @self = nil then
    result := nrNoSocket
  else
  begin
    len := mormot.net.sock.recv(TSocket(@self), Buf, len, 0);
    // man recv: Upon successful completion, recv() shall return the length of
    // the message in bytes. If no messages are available to be received and the
    // peer has performed an orderly shutdown, recv() shall return 0
    // - otherwise, -1 shall be returned and errno set to indicate the error,
    // which may be nrRetry if no data is available
    if len <= 0 then
      if len = 0 then
        result := nrClosed
      else
        result := NetLastError(NO_ERROR, rawError)
    else
      result := nrOK;
  end;
end;

function TNetSocketWrap.SendTo(Buf: pointer; len: integer;
  const addr: TNetAddr): TNetResult;
begin
  if @self = nil then
    result := nrNoSocket
  else if mormot.net.sock.sendto(TSocket(@self), Buf, len, 0, @addr, addr.Size) < 0 then
    result := NetLastError
  else
    result := nrOk;
end;

function TNetSocketWrap.RecvFrom(Buf: pointer; len: integer;
  out addr: TNetAddr): integer;
var
  addrlen: integer;
begin
  if @self = nil then
    result := -1
  else
  begin
    addrlen := SizeOf(addr);
    result := mormot.net.sock.recvfrom(TSocket(@self), Buf, len, 0, @addr, @addrlen);
  end;
end;

procedure SetTimeVal(ms: cardinal; out tv: TTimeVal);
  {$ifdef HASINLINE} inline; {$endif}
begin
  if ms = 0 then
  begin
    tv.tv_sec := 0;
    tv.tv_usec := 0;
  end
  else
  begin
    tv.tv_sec := ms div 1000;
    tv.tv_usec := (ms - (cardinal(tv.tv_sec) * 1000)) * 1000;
  end;
end;

function TNetSocketWrap.WaitFor(ms: integer; scope: TNetEvents;
  loerr: PNetErrorInt): TNetEvents;
var
  sock: TSocket;
  rd, wr, er: record
    fd_count: integer;
    fd_array: array[0..0] of TSocket; // no need of the 512 entries of TFDSet
  end;
  rdp, wrp, erp: PFDSet;
  tv: TTimeVal;
  ptv: pointer;
  res: integer;
  pending: cardinal;
begin
  if loerr <> nil then
    loerr^ := 0;
  result := [neError];
  if @self = nil then
    exit;
  rdp := nil;
  wrp := nil;
  erp := nil;
  ptv := nil; // infinite timeout
  sock := TSocket(@self);
  if neWrite in scope then
  begin
    wr.fd_array[0] := sock;
    wr.fd_count := 1;
    wrp := @wr;
  end;
  if neError in scope then
  begin
    er.fd_array[0] := sock;
    er.fd_count := 1;
    erp := @er;
  end;
  if (neRead in scope) or
     ((wrp = nil) and
      (erp = nil)) then // select() needs at least one descriptor
  begin
    rd.fd_array[0] := sock;
    rd.fd_count := 1;
    rdp := @rd;
  end;
  if ms >= 0 then
  begin
    SetTimeVal(ms, tv);
    ptv := @tv;
  end;
  res := select({ignored=}0, rdp, wrp, erp, ptv);
  if res < 0 then
  begin
    if loerr <> nil then
      loerr^ := RawSocketErrNo;
    exit; // returning [neError]
  end;
  result := [];
  if res = 0 then
    // nothing new detected
    exit;
  if (rdp <> nil) and
     ({%H-}rd.fd_count = 1) and
     (rd.fd_array[0] = sock) then
    if ioctlsocket(sock, FIONREAD, @pending) <> NO_ERROR then
      include(result, neError)
    else 
      // FIONREAD is not enough on Windows for graceful disconnection
      // -> recv() should be called: https://stackoverflow.com/a/1586817/458259
      // -> return neRead and not neClosed if pending=0
      include(result, neRead);
  if (wrp <> nil) and
     ({%H-}wr.fd_count = 1) and
     (wr.fd_array[0] = sock) then
    include(result, neWrite);
  if (erp <> nil) and
     ({%H-}er.fd_count = 1) and
     (er.fd_array[0] = sock) then
    include(result, neError);
end;

function TNetSocketWrap.Available(loerr: PNetErrorInt; nowait: boolean): boolean;
var
  events: TNetEvents;
  dummy: integer;
begin
  result := true;
  if loerr <> nil then
    loerr^ := 0;
  if nowait then
    events := [neRead] // just MSG_PEEK
  else
    events := WaitFor(0, [neRead, neError], loerr); // select() or poll()
  if events = [] then
    exit; // the socket seems stable with no pending input
  if neRead in events then
    // - on Windows, may be WSACONNRESET (nrClosed), with recv() returning 0
    // - no need to MakeAsync: recv() should not block after neRead
    // - may be [neRead, neClosed] on gracefully closed HTTP/1.0 response
    // - expected recv() result: -1=error, 0=closed, 1=success
    if (mormot.net.sock.recv(TSocket(@self), @dummy, 1, MSG_PEEK) = 1) or
       (NetLastError(NO_ERROR, loerr) = nrRetry) then
      exit;
  result := false; // e.g. neError or neClosed with no neRead
end;

function TNetSocketWrap.Close: TNetResult;
var
  sock: TSocket;
  err: integer;
  v: TLinger;
begin
  result := nrNoSocket;
  sock := TSocket(@self);
  if sock = 0 then
    exit;
  result := nrOk;
  if closesocket(sock) = NO_ERROR then
    exit;
  err := RawSocketErrNo;
  if err = WSAEWOULDBLOCK then
  begin
    // non-blocking socket with positive SO_LINGER:
    // disable linger and retry an asynchronous graceful close
    v.l_onoff := 0;
    v.l_linger := 0;
    if setsockopt(sock, SOL_SOCKET, SO_LINGER, @v, SizeOf(v)) = NO_ERROR then
      if closesocket(sock) = NO_ERROR then
        exit;
    err := RawSocketErrNo;
  end;
  result := NetErrorFromSystem(err, NO_ERROR);
end;


{ ******************** IP Addresses Support }

type
  PMIB_IPADDRTABLE = ^MIB_IPADDRTABLE;
  MIB_IPADDRTABLE = record
    dwNumEntries: DWord;
    ip: array[byte] of record
      dwAddr: DWord;
      dwIndex: DWord;
      dwMask: DWord;
      dwBCastAddr: DWord;
      dwReasmSize: DWord;
      unused1: Word;
      wType: Word;
    end;
  end;

const
  iphlpapi = 'iphlpapi.dll';
var
  iphlp: THandle;
  // some iphlpapi.dll late-binded API via DelayedProc()
  GetIpAddrTable: function (pIpAddrTable: PMIB_IPADDRTABLE;
    var pdwSize: DWord; bOrder: BOOL): DWord; stdcall;

function GetIPAddresses(Kind: TIPAddress): TRawUtf8DynArray;
var
  Table: MIB_IPADDRTABLE;
  Size: DWord;
  i: PtrInt;
  n: PtrUInt;
begin
  result := nil;
  if Kind = tiaIPv6 then
    exit; // GetIpAddrTable() is an IPv4 only API
  Size := SizeOf(Table);
  if not DelayedProc(GetIpAddrTable, iphlp, iphlpapi, 'GetIpAddrTable') or
     (GetIpAddrTable(@Table, Size, false) <> NO_ERROR) then
    exit;
  SetLength(result, Table.dwNumEntries);
  n := 0;
  for i := 0 to Table.dwNumEntries - 1 do
    with Table.ip[i] do
      if IP4Filter(dwAddr, Kind) then
      begin
        IP4Text(@dwAddr, result[n]);
        inc(n);
      end;
  if n <> Table.dwNumEntries then
    SetLength(result, n);
end;

function Inet6Pton(text: PUtf8Char; value: PByte): boolean;
var
  term: PUtf8Char;
begin
  term := nil;
  result := Assigned(RtlIpv6StringToAddress) and // resolved in mormot.core.os
            (RtlIpv6StringToAddress(text, term, value) = NO_ERROR) and
            (term <> nil) and
            (term^ = #0); // requires full string match just like inet_pton()
end;


{ ******************** MAC and DNS Addresses Support }

const
  GAA_FLAG_SKIP_UNICAST       = $1;
  GAA_FLAG_SKIP_ANYCAST       = $2;
  GAA_FLAG_SKIP_MULTICAST     = $4;
  GAA_FLAG_SKIP_DNS_SERVER    = $8;
  GAA_FLAG_INCLUDE_PREFIX     = $10;
  GAA_FLAG_SKIP_FRIENDLY_NAME = $20;
  // below flags are only available on Windows Vista and later
  GAA_FLAG_INCLUDE_WINS_INFO  = $40;
  GAA_FLAG_INCLUDE_GATEWAYS   = $80;
  GAA_FLAG_INCLUDE_ALL_INTERFACES = $100;

  IfOperStatusUp = 1;
  IfOperStatusDown = 2;

  IF_TYPE_ETHERNET_CSMACD   = 6;
  IF_TYPE_PPP               = 23;
  IF_TYPE_SOFTWARE_LOOPBACK = 24;
  IF_TYPE_IEEE80211         = 71; // Vista+
  IF_TYPE_TUNNEL            = 131;

  MAX_HOSTNAME_LEN        = 128;
  MAX_DOMAIN_NAME_LEN     = 128;
  MAX_SCOPE_ID_LEN        = 256;
  MAX_ADAPTER_ADDRESS_LEN = 8;

type
  SOCKET_ADDRESS = record
    lpSockaddr: PSOCKADDR;
    iSockaddrLength: integer;
  end;

  IP_PREFIX_ORIGIN = DWord;
  IP_SUFFIX_ORIGIN = DWord;
  IP_DAD_STATE = DWord;

  IP_ADAPTER_UNION = record
    case integer of
      0: (
        Alignment: QWord);
      1: (
        Length: ULONG;
        FlagsOrIfIndex: DWord);
  end;

  PIP_ADAPTER_UNICAST_ADDRESS = ^IP_ADAPTER_UNICAST_ADDRESS;
  IP_ADAPTER_UNICAST_ADDRESS = record
    Union: IP_ADAPTER_UNION;
    Next: PIP_ADAPTER_UNICAST_ADDRESS;
    Address: SOCKET_ADDRESS;
    PrefixOrigin: IP_PREFIX_ORIGIN;
    SuffixOrigin: IP_SUFFIX_ORIGIN;
    DadState: IP_DAD_STATE;
    ValidLifetime: ULONG;
    PreferredLifetime: ULONG;
    LeaseLifetime: ULONG;
    // below fields are only available on Windows Vista and later
    OnLinkPrefixLength: Byte;
  end;

  PIP_ADAPTER = ^IP_ADAPTER;
  // used for IP_ADAPTER_PREFIX, IP_ADAPTER_DNS_SERVER_ADDRESS,
  // IP_ADAPTER_GATEWAY_ADDRESS and IP_ADAPTER_WINS_SERVER_ADDRESS
  IP_ADAPTER = record
    Union: IP_ADAPTER_UNION;
    Next: PIP_ADAPTER;
    Address: SOCKET_ADDRESS;
    PrefixLength: ULONG; // used for IP_ADAPTER_PREFIX only
  end;

  PIP_ADAPTER_PREFIX = PIP_ADAPTER;
  PIP_ADAPTER_ANYCAST_ADDRESS = PIP_ADAPTER;
  PIP_ADAPTER_DNS_SERVER_ADDRESS = PIP_ADAPTER;
  PIP_ADAPTER_MULTICAST_ADDRESS = PIP_ADAPTER;
  PIP_ADAPTER_WINS_SERVER_ADDRESS = PIP_ADAPTER;
  PIP_ADAPTER_GATEWAY_ADDRESS = PIP_ADAPTER;

  PIP_ADAPTER_ADDRESSES = ^IP_ADAPTER_ADDRESSES;
  IP_ADAPTER_ADDRESSES = record
    Union: IP_ADAPTER_UNION;
    Next: PIP_ADAPTER_ADDRESSES;
    AdapterName: PAnsiChar;
    FirstUnicastAddress: PIP_ADAPTER_UNICAST_ADDRESS;
    FirstAnycastAddress: PIP_ADAPTER_ANYCAST_ADDRESS;
    FirstMulticastAddress: PIP_ADAPTER_MULTICAST_ADDRESS;
    FirstDnsServerAddress: PIP_ADAPTER_DNS_SERVER_ADDRESS;
    DnsSuffix: PWCHAR;
    Description: PWCHAR;
    FriendlyName: PWCHAR;
    PhysicalAddress: array[0 .. MAX_ADAPTER_ADDRESS_LEN - 1] of byte;
    PhysicalAddressLength: DWord;
    Flags: DWord;
    Mtu: DWord;
    IfType: ULONG;
    OperStatus: DWord;
    // below fields are only available on Windows XP with SP1 and later
    Ipv6IfIndex: DWord;
    ZoneIndices: array[0..15] of DWord;
    FirstPrefix: PIP_ADAPTER_PREFIX;
    // below fields are only available on Windows Vista and later
    TransmitLinkSpeed: Int64;
    ReceiveLinkSpeed: Int64;
    FirstWinsServerAddress: PIP_ADAPTER_WINS_SERVER_ADDRESS;
    FirstGatewayAddress: PIP_ADAPTER_GATEWAY_ADDRESS;
    Ipv4Metric: ULONG;
    Ipv6Metric: ULONG;
    Luid: Int64;
    Dhcpv4Server: SOCKET_ADDRESS;
    CompartmentId: DWord;
    NetworkGuid: TGuid;
    ConnectionType: DWord;
    TunnelType: DWord;
    // DHCP v6 Info following (not used by our code)
  end;

  IP_ADDRESS_STRING = TTemp16;
  IP_ADDR_IP4 = TNetIP4;

  IP_ADDR_STRING = packed record
    IpAddress: IP_ADDRESS_STRING;
    IpMask: IP_ADDRESS_STRING;
    Context: IP_ADDR_IP4;
  end;
  PIP_ADDR_STRING = ^IP_ADDR_STRING;

  PIP_ADDR_STRING_LINKED_LIST = ^IP_ADDR_STRING_LINKED_LIST;
  IP_ADDR_STRING_LINKED_LIST = packed record
    Next: PIP_ADDR_STRING_LINKED_LIST;
    Current: IP_ADDR_STRING;
  end;

  FIXED_INFO = packed record
    HostName: array[0..MAX_HOSTNAME_LEN + 3] of AnsiChar;
    DomainName: array[0..MAX_DOMAIN_NAME_LEN + 3] of AnsiChar;
    CurrentDnsServer: PIP_ADDR_STRING;
    DnsServerList: IP_ADDR_STRING_LINKED_LIST;
    NodeType: DWord;
    ScopeId: array[0 .. MAX_SCOPE_ID_LEN + 3] of AnsiChar;
    EnableRouting: DWord;
    EnableProxy: DWord;
    EnableDns: DWord;
  end;
  PFIXED_INFO = ^FIXED_INFO;

var
  // some other iphlpapi.dll late-binded API via DelayedProc()
  GetAdaptersAddresses: function(Family: ULONG; Flags: DWord; Reserved: pointer;
    pAdapterAddresses: PIP_ADAPTER_ADDRESSES; pOutBufLen: PULONG): DWord; stdcall;
  SendARP: function(DestIp: DWord; srcIP: DWord; pMacAddr: pointer;
    PhyAddrLen: pointer): DWord; stdcall;
  GetNetworkParams: function(pFixedInfo: PFIXED_INFO;
    pOutBufLen: PULONG): DWord; stdcall;
  GetBestInterface: function(dwDestAddrIPv4: cardinal;
    var pdwBestIfIndex: DWord): DWord; stdcall;

procedure _GetDnsAddresses(usePosixEnv, getAD: boolean; var result: TRawUtf8DynArray);
var
  n, l: PtrInt;
  siz: ULONG;
  p: PIP_ADDR_STRING_LINKED_LIST;
  dom: RawUtf8;
  tmp: RawByteString;
begin
  result := nil;
  if getAD then
  begin
    dom := WinPrimaryAdDomainName;
    if dom <> '' then
    begin
      SetLength(result, 1);
      result[0] := dom;
      exit;
    end;
  end;
  siz := 0;
  if not DelayedProc(GetNetworkParams, iphlp, iphlpapi, 'GetNetworkParams') or
     (GetNetworkParams(nil, @siz) <> ERROR_BUFFER_OVERFLOW) then
    exit;
  SetLength(tmp, siz);
  if GetNetworkParams(pointer(tmp), @siz) <> ERROR_SUCCESS then
    exit;
  if getAD then
  begin
    l := StrLen(@PFIXED_INFO(tmp)^.DomainName);
    if l <> 0 then
      FastSetString(dom, @PFIXED_INFO(tmp)^.DomainName, l)
    else
      GetSystemEnv('USERDNSDOMAIN', dom);
    if dom <> '' then
    begin
      SetLength(result, 1);
      result[0] := dom;
    end;
    exit;
  end;
  n := 0;
  p := @PFIXED_INFO(tmp)^.DnsServerList;
  repeat
    l := StrLen(@p^.Current.IpAddress);
    if l <> 0 then
    begin
      SetLength(result, n + 1);
      FastSetString(result[n], @p^.Current.IpAddress, l);
      inc(n);
    end;
    p := p^.Next;
  until p = nil;
end;

function RetrieveMacAddresses(UpAndDown: boolean): TMacAddressDynArray;
var
  n: PtrInt;
  siz, b, flags: ULONG;
  p: PIP_ADAPTER_ADDRESSES;
  a: PIP_ADAPTER_UNICAST_ADDRESS;
  r: PIP_ADAPTER;
  m: PMacAddress;
  tmp: RawByteString;
  one: RawUtf8;
begin
  // see https://github.com/zeromq/czmq/blob/899f81985961513c/src/ziflist.c#L340
  result := nil;
  siz := 0;
  flags := GAA_FLAG_SKIP_ANYCAST or
           GAA_FLAG_SKIP_MULTICAST or
           GAA_FLAG_INCLUDE_PREFIX;
  if OsVersion >= wVista then
    flags := flags or GAA_FLAG_INCLUDE_GATEWAYS;
  if not DelayedProc(GetAdaptersAddresses, iphlp, iphlpapi, 'GetAdaptersAddresses') or
     (GetAdaptersAddresses(AF_INET, flags, nil, nil, @siz) <> ERROR_BUFFER_OVERFLOW) or
     (siz = 0) then
    exit;
  SetLength(tmp, siz); // around 600 bytes per interface
  p := pointer(tmp);
  if GetAdaptersAddresses(AF_INET, flags, nil, p, @siz) <> ERROR_SUCCESS then
    exit;
  n := 0;
  repeat
    if (p^.Flags <> 0) and
       (p^.IfType <> IF_TYPE_SOFTWARE_LOOPBACK) and
       (p^.OperStatus in [IfOperStatusUp, IfOperStatusDown]) and
       (UpAndDown or
        (p^.OperStatus = IfOperStatusUp)) and
       (p^.PhysicalAddressLength = 6) then
    begin
      if n = length(result) then
        SetLength(result, NextGrow(n));
      m := @result[n];
      Win32PWideCharToUtf8(p^.Description, m^.Name);
      Win32PWideCharToUtf8(p^.FriendlyName, m^.FriendlyName);
      FastSetString(m^.AdapterName, p^.AdapterName, StrLen(p^.AdapterName));
      Win32PWideCharToUtf8(p^.DnsSuffix, m^.DnsSuffix);
      m^.Address := MacToText(@p^.PhysicalAddress);
      m^.Mtu := p^.Mtu;
      m^.IfIndex := p^.Union.FlagsOrIfIndex;
      case p^.IfType of
        IF_TYPE_ETHERNET_CSMACD:
          m^.Kind := makEthernet;
        IF_TYPE_IEEE80211:
          m^.Kind := makWifi;
        IF_TYPE_TUNNEL:
          m^.Kind := makTunnel;
        IF_TYPE_PPP:
          m^.Kind := makPpp;
      end;
      a := p^.FirstUnicastAddress;
      while a <> nil do
      begin
        case a^.Address.lpSockaddr^.sa_family of
          AF_INET: // retrieve first IPv4 address and masks
            begin
              IP4Text(@a^.Address.lpSockaddr^.sin_addr, m^.IP);
              if OsVersion >= wVista then
                b := a^.OnLinkPrefixLength
              else if (p^.FirstPrefix <> nil) and
                      (p^.FirstPrefix^.Address.lpSockaddr^.sin_family = AF_INET) and
                      (p^.FirstPrefix^.PrefixLength <= 32) then
                      b := p^.FirstPrefix^.PrefixLength
                    else
                      b := 255; // fallback to IP4Mask()
              if b <= 32 then
                b := IP4Netmask(b)
              else
                b := IP4Mask(a^.Address.lpSockaddr^.sin_addr);
              IP4Text(@b, m^.NetMask);
              b := a^.Address.lpSockaddr^.sin_addr or (not b);
              IP4Text(@b, m^.Broadcast);
              break; // we found the first IPv4 network information
            end;
          AF_INET6: // IPv6 address but no mask - happen
            IP6Text(@PSockAddrIn6(a^.Address.lpSockaddr)^.sin6_addr, m^.IP);
        end;
        a := a^.Next; // IPv4 may be the second
      end;
      r := p^.FirstDnsServerAddress;
      while r <> nil do
      begin
        if r.Address.lpSockaddr^.sa_family = AF_INET then
        begin // retrieve all IPv4 DNS addresses as CSV (Windows-specific)
          IP4Text(@r^.Address.lpSockaddr^.sin_addr, one);
          if m^.Dns = '' then
            m^.Dns := one
          else
            m^.Dns := Join([m^.Dns, ',', one]);
        end;
        r := r^.Next;
      end;
      if OsVersion >= wVista then
      begin
        // some fields are not available on XP
        r := p^.FirstGatewayAddress;
        while r <> nil do
          if r.Address.lpSockaddr^.sa_family = AF_INET then
          begin
            IP4Text(@r^.Address.lpSockaddr^.sin_addr, m^.Gateway);
            break; // a single Gateway is enough
          end
          else
            r := r^.Next;
        m^.Speed := p^.TransmitLinkSpeed shr 20; // stored as Mbits/s
        if p^.ReceiveLinkSpeed < m^.Speed then
          m^.Speed := p^.ReceiveLinkSpeed; // unlikely
        if p^.Dhcpv4Server.lpSockaddr <> nil then
          IP4Text(@p^.Dhcpv4Server.lpSockaddr^.sin_addr, m^.Dhcp);
      end;
      inc(n);
    end;
    p := p^.Next;
  until p = nil;
  if n <> 0 then
    DynArrayFakeLength(result, n);
end;

function GetLocalMacAddress(const Remote: RawUtf8;
  var Mac: TMacAddress): boolean;
var
  addr: TNetAddr;
  dwRemoteIP, ifIndex: DWord;
  all: TMacAddressDynArray;
  i: PtrInt;
begin
  result := false;
  if not addr.SetFromIP4(Remote, {nolookup=}false) then
    exit;
  dwRemoteIP := addr.IP4;
  if (dwRemoteIP <> 0) and
     DelayedProc(GetBestInterface, iphlp, iphlpapi, 'GetBestInterface') and
     (GetBestInterface(dwRemoteIP, ifIndex) = NO_ERROR) then
  begin
    all := GetMacAddresses;
    for i := 0 to high(all) do
      if DWord(all[i].IfIndex) = ifIndex then
      begin
        Mac := all[i];
        result := true;
        exit;
      end;
  end;
end;

function GetRemoteMacAddress(const IP: RawUtf8): RawUtf8;
// implements http://msdn.microsoft.com/en-us/library/aa366358
var
  dwRemoteIP: DWord;
  PhyAddrLen: Longword;
  pMacAddr: array[0..7] of byte;
begin
  FastAssignNew(result);
  if NetIsIP4(pointer(IP), @dwRemoteIP) and
     DelayedProc(SendARP, iphlp, iphlpapi, 'SendARP') then
  begin
    PhyAddrLen := 8;
    if SendARP(dwremoteIP, 0, @pMacAddr, @PhyAddrLen) = NO_ERROR then
      if PhyAddrLen = 6 then
        result := MacToText(@pMacAddr);
  end;
end;



{ ******************** Efficient Multiple Sockets Polling }

function FD_ISSET(Socket: TNetSocket; const FDSet: TFDSet): boolean;
  {$ifdef HASINLINE}inline;{$endif}
begin
  result := PtrUIntScanExists(@FDSet.fd_array, FDSet.fd_count, PtrUInt(Socket));
end;

procedure FD_CLR(Socket: TNetSocket; var FDSet: TFDSet);
var
  i, n: PtrInt;
begin
  i := PtrUIntScanIndex(@FDSet.fd_array, FDSet.fd_count, PtrUInt(Socket));
  if i < 0 then
    exit;
  dec(FDSet.fd_count);
  n := FDSet.fd_count - i;
  if n > 0 then
    MoveFast(FDSet.fd_array[i + 1], FDSet.fd_array[i], n * SizeOf(TSocket));
end;

procedure FD_SET(Socket: TNetSocket; var FDSet: TFDSet);
  {$ifdef HASINLINE}inline;{$endif}
begin
  // caller should ensure that the Socket is not already part of fd_array[]
  FDSet.fd_array[FDSet.fd_count] := TSocket(Socket);
  inc(FDSet.fd_count);
end;

type
  /// socket polling via Windows' Select() API
  // - under Windows, Select() handles up to 64 TSocket by default, but we
  // grow FD_SETSIZE up to 512 for the purpose of this class
  // - under POSIX, select() is very limited, so poll/epoll APIs are to be used
  // - in practice, TPollSocketSelect is FASTER than TPollSocketPoll + WSAPoll()
  // because the new WSAPoll API is just an emulator using select() internally
  TPollSocketSelect = class(TPollSocketAbstract)
  protected
    fTagSocket: array of TNetSocket;
    fTagTag: array of TPollSocketTag;
    // reference values prepared for Select() call
    fRead: TFDSet;
    fWrite: TFDSet;
    function ArmRead(socket: TNetSocket; tag: TPollSocketTag;
      mode: TPollSocketsSubscribeMode): boolean; override;
    function UpdateInterest(socket: TNetSocket; events: TPollSocketEvents;
      tag: TPollSocketTag): boolean; override;
  public
    constructor Create(aOwner: TPollSockets); override;
    function Subscribe(socket: TNetSocket; events: TPollSocketEvents;
      tag: TPollSocketTag): boolean; override;
    function Unsubscribe(socket: TNetSocket): boolean; override;
    function WaitForModified(var results: TPollSocketResults;
      timeoutMS: integer): boolean; override;
  end;

function NewPollWakePair(out rd, wr: TNetSocket): boolean;
var
  listener: TNetSocket;
  addr, peer: TNetAddr;
  port: RawUtf8;
begin
  result := false;
  rd := nil;
  wr := nil;
  if NewSocket('127.0.0.1', '0', nlTcp, true, 0, 0, 0, 0, listener) <> nrOk then
    exit;
  try
    if listener.GetName(addr) <> nrOk then
      exit;
    addr.PortText(port);
    if NewSocket('127.0.0.1', port, nlTcp, false, 1000, 0, 0, 0, wr) <> nrOk then
      exit;
    if (listener.MakeAsync <> nrOk) or
       (listener.Accept(rd, peer, true) <> nrOk) or
       (wr.GetName(addr) <> nrOk) or
       (peer.Port <> addr.Port) or
       not peer.IPEqual(addr) or
       (wr.MakeAsync <> nrOk) then
      exit;
    wr.SetNoDelay(true);
    result := true;
  finally
    listener.Close;
    if not result then
    begin
      if rd <> nil then
        rd.Close;
      if wr <> nil then
        wr.Close;
      rd := nil;
      wr := nil;
    end;
  end;
end;

constructor TPollSocketSelect.Create(aOwner: TPollSockets);
begin
  inherited Create(aOwner);
  fMaxSockets := FD_SETSIZE; // 512 in our unit!
  SetLength(fTagSocket, FD_SETSIZE);
  SetLength(fTagTag, FD_SETSIZE);
  if (aOwner <> nil) and
     (aOwner.fWakeRead <> nil) then
    Subscribe(aOwner.fWakeRead, [pseRead], 0); // reserve one slot in each group
end;

function TPollSocketSelect.Subscribe(socket: TNetSocket;
  events: TPollSocketEvents; tag: TPollSocketTag): boolean;
begin
  result := false;
  if (self = nil) or
     (socket = nil) or
     (byte(events) = 0) or
     fTerminated or
     (fCount = fMaxSockets) or
     PtrUIntScanExists(pointer(fTagSocket), fCount, PtrUInt(socket)) then
    exit;
  if pseRead in events then
    FD_SET(socket, fRead); // if not in fTagSocket[] -> not in fRead/fWrite
  if pseWrite in events then
    FD_SET(socket, fWrite);
  fTagSocket[fCount] := socket;
  fTagTag[fCount] := tag;
  if fReadOnce <> nil then
    fReadOnce[fCount] := 0;
  inc(fCount);
  result := true;
end;

function TPollSocketSelect.UpdateInterest(socket: TNetSocket;
  events: TPollSocketEvents; tag: TPollSocketTag): boolean;
var
  i: PtrInt;
begin
  result := false;
  if (self = nil) or fTerminated or (socket = nil) or (events = []) then
    exit;
  i := PtrUIntScanIndex(pointer(fTagSocket), fCount, PtrUInt(socket));
  if (i < 0) or (fTagTag[i] <> tag) or
     ((fReadOnce <> nil) and (fReadOnce[i] <> 0)) then
    exit; // do not interfere with a one-shot registration
  FD_CLR(socket, fRead);
  FD_CLR(socket, fWrite);
  if pseRead in events then
    FD_SET(socket, fRead);
  if pseWrite in events then
    FD_SET(socket, fWrite);
  result := true;
end;

function TPollSocketSelect.ArmRead(socket: TNetSocket; tag: TPollSocketTag;
  mode: TPollSocketsSubscribeMode): boolean;
var
  i: PtrInt;
begin
  result := false;
  if (self = nil) or
     (socket = nil) or
     fTerminated then
    exit;
  if fReadOnce = nil then
    SetLength(fReadOnce, fMaxSockets);
  if (mode = psmReadOnce) and
     not Subscribe(socket, [pseRead], tag) then
    exit;
  i := PtrUIntScanIndex(pointer(fTagSocket), fCount, PtrUInt(socket));
  if (i < 0) or
     (fTagTag[i] <> tag) or
     FD_ISSET(socket, fWrite) then
    exit;
  fReadOnce[i] := 1;
  if mode = psmReadPause then
    FD_CLR(socket, fRead)
  else if not FD_ISSET(socket, fRead) then
    FD_SET(socket, fRead);
  result := true;
end;

function TPollSocketSelect.Unsubscribe(socket: TNetSocket): boolean;
var
  i, n: PtrInt;
begin
  result := false;
  if (self <> nil) and
     (socket <> nil) then
  begin
    i := PtrUIntScanIndex(pointer(fTagSocket), fCount, PtrUInt(socket));
    if i < 0 then
      exit;
    FD_CLR(socket, fRead);
    FD_CLR(socket, fWrite);
    dec(fCount);
    n := fCount - i;
    if n > 0 then
    begin
      MoveFast(fTagSocket[i + 1], fTagSocket[i], n * SizeOf(fTagSocket[i]));
      MoveFast(fTagTag[i + 1], fTagTag[i], n * SizeOf(fTagTag[i]));
      if fReadOnce <> nil then
        MoveFast(fReadOnce[i + 1], fReadOnce[i], n);
    end;
    result := true;
  end;
end;

function TPollSocketSelect.WaitForModified(var results: TPollSocketResults;
  timeoutMS: integer): boolean;
var
  tv: TTimeVal;
  rdp, wrp: PFDSet;
  ev: TPollSocketEvents;
  i, n: PtrInt;
  sock: TNetSocket;
  rd, wr: TFDSet; // modified by select() -> local copy on stack
begin
  result := false; // error
  results.Count := 0;
  if (self = nil) or
     fTerminated or
     (fCount = 0) then
    exit;
  n := fRead.fd_count; // fill local rd before select()
  if n > 0 then
  begin
    rd.fd_count := n;
    MoveFast(fRead.fd_array, rd.fd_array, n * SizeOf(rd.fd_array[0]));
    rdp := @rd;
  end
  else
    rdp := nil;
  n := fWrite.fd_count; // fill local wr
  if n > 0 then
  begin
    wr.fd_count := n;
    MoveFast(fWrite.fd_array, wr.fd_array, n * SizeOf(wr.fd_array[0]));
    wrp := @wr;
  end
  else
    wrp := nil;
  if (rdp = nil) and
     (wrp = nil) then
  begin
    // all registered reads consumed: select() with no fd would fail instantly
    if timeoutMS > 0 then
      SleepHiRes(timeoutMS);
    exit;
  end;
  SetTimeVal(timeoutMS, tv);
  if select({ignored=}0, rdp, wrp, nil, @tv) <= 0 then
    exit;
  if length(results.Events) < fCount then
    SetLength(results.Events, FD_SETSIZE);
  for i := 0 to fCount - 1 do
  begin
    byte(ev) := 0;
    sock := fTagSocket[i];
    if (rdp <> nil) and
      FD_ISSET(sock, rd{%H-}) then
  (*
    // on heavily multi-threaded process, select() may be triggerred but
    // currently reading in another thread, so here IoctlSocket() would return
    // pending=0 whereas the socket is actually NOT closed (seen on Windows 7)
    // -> return pseRead now and let a single thread check for pending bytes and
    // detect gracefully closed sockets e.g. in TPollAsyncSockets.ProcessRead
    if (IoctlSocket(TSocket(sock), FIONREAD, @pending) = NO_ERROR) and
       ({%H-}pending = 0) then
      // socket closed gracefully - see TCrtSocket.SockReceivePending
      include(ev, pseClosed)
    else
  *)
    begin
      if (fOwner <> nil) and
         (sock = fOwner.fWakeRead) then
      begin
        fOwner.DrainWake;
        result := true;
        continue;
      end;
      include(ev, pseRead);
      if (fReadOnce <> nil) and
         (fReadOnce[i] <> 0) then
        FD_CLR(sock, fRead); // keep fTagSocket/fTagTag for rearm or unsubscribe
    end;
    if (wrp <> nil) and
       FD_ISSET(sock, wr{%H-}) then
      include(ev, pseWrite);
    if byte(ev) <> 0 then
    begin
      SetRes(results.Events[results.Count], fTagTag[i], ev);
      result := true;
      inc(results.Count);
    end;
  end;
end;


function PollSocketClass: TPollSocketClass;
begin
  result := TPollSocketSelect;
end;

function PollFewSockets: TPollSocketAbstract;
begin
  result := TPollSocketSelect.Create(nil);
end;

function WaitForSeveral(const Sockets: TPollSocketsSubscribeDynArray;
  var results: TPollSocketResults; timeoutMS: integer): boolean;
var
  n: integer;
  s: PPollSocketsSubscribe;
  p: ^TSocket;
  r: PPollSocketResult;
  tv: TTimeVal;
  fd: TFDSet;
begin
  result := false;
  results.Count := 0;
  n := length(Sockets);
  if n = 0 then
    exit;
  fd.fd_count := 0;
  s := pointer(Sockets);
  p := @fd.fd_array;
  repeat
    if pseRead in s^.events then
    begin
      p^ := TSocket(s^.socket);
      inc(p);
      inc(fd.fd_count);
      if fd.fd_count = FD_SETSIZE then
        break;
    end;
    inc(s);
    dec(n);
  until n = 0;
  if fd.fd_count = 0 then
    exit; // no pseRead to check
  SetTimeVal(timeoutMS, tv);
  n := select({ignored=}0, @fd, nil, nil, @tv);
  if n <= 0 then
    exit;
  results.Count := n;
  SetLength(results.Events, n);
  r := pointer(results.Events);
  s := pointer(Sockets);
  repeat
    if FD_ISSET(s^.socket, fd) then
    begin
      SetRes(r^, s^.tag, [pseRead]);
      inc(r);
      dec(n);
      if n = 0 then
        break;
    end;
    inc(s);
  until false;
  result := true;
end;


{ *************************** Windows IOCP sockets support }

// good IOCP reference litterature and code is available at
// https://www.winsocketdotnetworkprogramming.com/winsock2programming/winsock2advancedscalableapp6chap.html

type
  // one overlapped structure for each TWinIocpEvent
  TOverlappedEvent = record // should NOT be packed
    prepared: TLightLock;   // used if wioLockEvent is set in fOptions
    overlapped: TOverlapped;
    event: TWinIocpEvent;   // should appear just after the TOverlapped struct
    buf: TWsaBuf;
  end;
  POverlappedEvent = ^TOverlappedEvent;

  // data structure returned by TWinIocp.Subscribe as PWinIocpSubscription
  PIocpSubscription = ^TIocpSubscription;
  TIocpSubscription = packed record
    head: TLockedListOne; // first field - as required by TLockedList
    over: array[wieRecv .. wieConnect] of TOverlappedEvent;
    tag: TPollSocketTag;
    socket: TSocket;
    owner: TWinIocp;  // owns fOne, including events forwarded to another IOCP
    sendbuf: pointer; // manually allocated immutable WSASend storage
    pending: integer; // active I/O, posting calls and dispatched callbacks
    recvclosing: boolean;
    retired: boolean; // Unsubscribe() accepted; don't dispatch new callbacks
    closed: boolean;  // closesocket() already done in Unsubscribe()
  end;


{ TWinIocpSubscription }

const
  STATUS_LOCAL_DISCONNECT  = $C000013B;
  STATUS_REMOTE_DISCONNECT = $C000013C;

function TWinIocpSubscription.Tag: TPollSocketTag;
begin
  if @self = nil then
    result := 0
  else
    result := PIocpSubscription(@self)^.tag;
end;

function TWinIocpSubscription.Socket: TNetSocket;
begin
  if @self = nil then
    result := nil
  else
    result := TNetSocket(PIocpSubscription(@self)^.socket);
end;

function TWinIocpSubscription.CurrentStatus(event: TWinIocpEvent): TPollSocketEvents;
var
  o: PIocpSubscription;
begin
  result := [];
  o := @self;
  if (o = nil) or
     (event > high(o^.over)) then
    exit;
  case cardinal(PtrUInt(o^.over[event].overlapped.Internal)) of
    STATUS_WAIT_0:
      ; // most common case
    STATUS_PENDING:
      if event in [wieRecv, wieAccept] then // as select() / poll()
        include(result, pseRead)
      else
        include(result, pseWrite);
    STATUS_LOCAL_DISCONNECT,
    STATUS_REMOTE_DISCONNECT:
      include(result, pseClosed);
  end;
end;


{ TWinIocp }

procedure IocpFreeSub(one: PIocpSubscription);
begin
  if (one = nil) or
     not Assigned(one^.sendbuf) then
    exit;
 FreeMem(one^.sendbuf); // actual I/O, not a forwarded event
 one^.sendbuf := nil;
end;

// discard an IOCP completion without invoking the application callback
// - used when GetNext() races Terminate
// - for Enqueue(), ov is directly the subscription. For Winsock completions,
// ov points to an embedded TOverlapped, as decoded in GetNext()
function IocpFinishDiscarded(ov, completionkey: pointer): boolean;
var
  one: PIocpSubscription;
  event: TWinIocpEvent;
begin
  result := false;
  if (ov = nil) or
     (completionkey = nil) then
    exit; // timeout or Terminate() notification: no owned reference
  one := ov;
  if (PtrUInt(completionkey) - 1) > PtrUInt(high(TWinIocpEvent)) then
  begin
    inc(POverlapped(one));
    event := wieRecv;
    PByte(@event)^ := PByte(one)^;
    if event > wieConnect then
      exit; // corrupt overlapped structure: never release an unknown slot
    dec(PByte(one), PtrUInt(@PIocpSubscription(nil)^.over[event].event));
    if pointer(one^.head.sequence) <> completionkey then
      exit; // stale completion: do not release a recycled slot
    if event = wieSend then
      IocpFreeSub(one); // actual I/O, not a forwarded event
  end;
  one^.owner.FinishNext(pointer(one)); // may be forwarded to another IOCP
  result := true;
end;

constructor TWinIocp.Create(processing: integer; options: TWinIocpOptions);
begin
  if processing = 0 then
    processing := SystemInfo.dwNumberOfProcessors; // = CpuThreads
  fIocp := IocpCreate(INVALID_HANDLE_VALUE, 0, nil, processing);
  if fIocp <= 0 then
    RaiseLastError('TWinIocp: CreateIoCompletionPort', EWinIocp);
  fMaxWait := processing;
  fOptions := options;
  fOne.Init(SizeOf(TIocpSubscription), FreeSubscription);
  if Assigned(fOnLog) then
    fOnLog(sllDebug, 'Create maxwait=%', [fMaxWait], self);
end;

procedure TWinIocp.FreeSubscription(one: PLockedListOne);
begin
  // TLockedList reuses untyped zero-filled memory, so finalize managed fields
  IocpFreeSub(pointer(one));
end;

function TWinIocp.WakeUp: boolean;
begin
  // non-nil key + nil OVERLAPPED: no subscription and no fPosted ownership
  result := (self <> nil) and not fTerminated and
            IocpPostQueuedStatus(fIocp, 0, pointer(1), nil);
end;

procedure TWinIocp.Terminate;
var
  i: integer;
begin
  if self = nil then
    exit;
  fTerminated := true; // set the flag
  for i := 1 to fMaxWait do
    IocpPostQueuedStatus(fIocp, 0, nil, nil); // notify threads/queue
end;

destructor TWinIocp.Destroy;
var
  tix, endtix, bytes, err: cardinal;
  res: TNetResult;
  sub: PIocpSubscription;
  ov, completionkey: pointer;
  deadline: Int64;
begin
  if Assigned(fOnLog) then
    fOnLog(sllDebug, 'Destroy count=% posted=%', [fOne.Count, fPosted], self);
  // notify the queue we are about to close
  if not fTerminated then
    Terminate;
  // wait for all pending GetNext() termination
  endtix := 0;
  if fWaiting <> 0 then
    repeat
      if Assigned(fOnLog) then
        fOnLog(sllDebug, 'Destroy waiting=%', [fWaiting], self);
      IocpPostQueuedStatus(fIocp, 0, nil, nil); // notify again (paranoid)
      SleepHiRes(10);
      tix := GetTickSec;
      if endtix = 0 then
        endtix := tix + 5
      else if tix > endtix then
        break; // never wait forever
    until fWaiting = 0;
  // close owned sockets BEFORE closing the completion port: Winsock can
  // still access the OVERLAPPED storage until the canceled I/O completes
  if wioUnsubscribeShutdownSocket in fOptions then
  begin
    sub := fOne.Head;
    while sub <> nil do
    begin
      if not sub^.closed then
      begin
        // closesocket() alone may not promptly cancel a blocked WSASend/WSARecv
        // - explicit cancellation is best effort, and not available on XP
        if (sub^.pending <> 0) and
           Assigned(IocpCancelIoEx) then
          if not IocpCancelIoEx(THandle(sub^.socket), nil) then
          begin
            err := GetLastError;
            // a completed I/O may still have its notification queued
            if (err <> ERROR_NOT_FOUND) and
               Assigned(fOnLog) then
              fOnLog(sllWarning, 'Destroy: CancelIoEx(%) failed as %',
                [pointer(sub^.socket), err], self);
          end;
        sub^.closed := true; // FinishNext must not close a reused handle
        res := TNetSocket(sub^.socket).Close;
        if Assigned(fOnLog) and
           (res <> nrOk) then
          fOnLog(sllWarning, 'Destroy: Close(%) failed as %',
            [pointer(sub^.socket), _NR[res]], self);
      end;
      sub := sub.head.next;
    end;
  end;
  if fAcceptSocket <> nil then
  begin
    fAcceptSocket^.Close;
    fAcceptSocket := nil;
  end;
  // GetNext() stops dispatching on Terminate(), but the queued completions
  // still own references (including Enqueue() from the recv/send port)
  deadline := GetTickCount64 + 5000;
  while (fIocp <> 0) and
        (fPosted > 0) and
        (GetTickCount64 < deadline) do
  begin
    ov := nil;
    completionkey := nil;
    IocpGetQueuedStatus(fIocp, bytes, completionkey, ov, 50);
    // failed/canceled I/O also returns its OVERLAPPED and completion key
    // Terminate() wake-ups have neither and own no reference
    if (ov = nil) or
       (completionkey = nil) then
      continue;
    LockedDec32(@fPosted);
    if not IocpFinishDiscarded(ov, completionkey) and
       Assigned(fOnLog) then
      fOnLog(sllWarning, 'Destroy: invalid completion % %',
        [ov, completionkey], self);
  end;
  if fIocp <> 0 then
    CloseHandle(fIocp);
  // active subscriptions need not have been Unsubscribe()'d, but no
  // posting, kernel I/O, or forwarded callback may still own their storage
  sub := fOne.Head;
  while (sub <> nil) and
        (sub^.pending = 0) do
    sub := sub.head.next;
  if (fPosted = 0) and
     (sub = nil) then
    fOne.Done
  else
  begin
    // exceptional shutdown timeout: do not free an OVERLAPPED still owned
    // by Winsock. Retain the active slots and AcceptEx buffer rather than
    // risking a use-after-free; recycled slots have no outstanding I/O
    if Assigned(fOnLog) then
      fOnLog(sllError, 'Destroy: incomplete I/O drain posted=% count=%',
        [fPosted, fOne.Count], self);
    fOne.EmptyBin;
    pointer(fAcceptExBuf) := nil;
  end;
  inherited Destroy;
end;

function TWinIocp.Subscribe(socket: TNetSocket;
  tag: TPollSocketTag): PWinIocpSubscription;
var
  o: PIocpSubscription;
  e: TWinIocpEvent;
  sll: TSynLogLevel;
  lg: TLinger;
begin
  result := nil;
  if (self = nil) or
     fTerminated then
    exit;
  if socket = nil then
    raise EWinIocp.Create('Unexpected TWinIocp.Subscribe(nil)');
  // closesocket() may fail with WSAEWOULDBLOCK with SO_LINGER from AcceptEx()
  lg.l_onoff := 0;
  lg.l_linger := 0;
  if setsockopt(TSocket(socket), SOL_SOCKET, SO_LINGER, @lg, SizeOf(lg)) <> NO_ERROR then
    raise EWinIocp.Create('TWinIocp.Subscribe: SO_LINGER reset failed');
  o := fOne.New; // returned o^ is filled with zeros
  o^.owner := self; // Enqueue() can forward between different IOCP queues
  o^.tag := tag;
  o^.socket := TSocket(socket);
  for e := low(o^.over) to high(o^.over) do
    o^.over[e].event := e; // marker to convert POverlapped to PIocpSubscription
  sll := sllTrace;
  if IocpCreate(o^.socket, fIocp, {completionkey=}pointer(o^.head.sequence), 0) = 0 then
    sll := sllLastError;
  if Assigned(fOnLog) then
    fOnLog(sll, 'Subscribe(socket=% seq=%) cnt=%',
      [socket, pointer(o^.head.sequence), Count], self);
  if sll = sllTrace then
    result := pointer(o) // success
  else
    fOne.Free(o);
end;

const
  IOCP_EVENT: array[TWinIocpEvent] of AnsiChar = 'RWAC1234';
  ACCEPTEX_SIZE = SOCKADDR_SIZE + 16;

function TWinIocp.PrepareNext(const ctxt: ShortString; one: PWinIocpSubscription;
  event: TWinIocpEvent; buf: pointer; buflen: integer; netsock: TNetSocket;
  copySend: boolean): boolean;
var
  local: TNetAddr;
  bytes, flags, err: cardinal;
  o: PIocpSubscription absolute one;
  oe: POverlappedEvent;
  fatal: PUtf8Char;

  procedure DoCheck(noerror: boolean);
  begin
    if noerror then
      result := true // the operation has completed immediately
    else
    begin
      err := RawSocketErrNo;
      result := err = WSAIOPENDING; // if operation was sucessfully initiated
    end;
  end;

begin
  result := false;
  if (self = nil) or
     (one = nil) or
     fTerminated then
    exit;
  LockedInc32(@o^.pending); // keep the slot alive through the posting call
  try
    if o^.retired and
       (ctxt <> 'unsub') then
      exit; // prevent a new user I/O from being posted after Unsubscribe()
    if event > high(o^.over) then
      raise EWinIocp.CreateFmt('TWinIocp.PrepareNext: unexpected %s on %x',
        [IOCP_EVENT[event], integer(o^.socket)]); // fatal logic error
    oe := @o^.over[event]; // each event has its own TOverlappedEvent buffer
    if (event = wieSend) and
       (o^.sendbuf <> nil) then
      raise EWinIocp.Create('TWinIocp.PrepareNext: send still pending');
    if (wioLockEvent in fOptions) and
       not oe^.prepared.TryLock then
      raise EWinIocp.CreateFmt('TWinIocp.PrepareNext: concurrent %s on %x',
        [IOCP_EVENT[event], integer(o^.socket)]);
    err := NO_ERROR;
    fatal := nil;
    bytes := 0;
    flags := 0;
    if buflen <= 0 then
    begin
      buf := nil; // ensure consistent TWsaBuf
      buflen := 0;
    end;
    if copySend and
       (event = wieSend) and
       (buflen > 0) then
      try
        if buf = nil then
          raise EWinIocp.Create('TWinIocp.PrepareNext: no send buffer');
        // allocate a copy before WSASend can complete on another thread
        GetMem(o^.sendbuf, buflen);
        MoveFast(buf^, o^.sendbuf^, buflen);
        buf := o^.sendbuf; // use sendbuf from now on
      except
        if wioLockEvent in fOptions then
          oe^.prepared.UnLock;
        raise;
      end;
    oe^.buf.pBuffer := buf;
    oe^.buf.cLength := buflen;
    LockedInc32(@o^.pending); // before the call - may complete at once
    case event of
      wieRecv:
        // from mormot.net.async: overlapped read with buflen=0 to avoid WSAENOBUFS
        // and work with regular sockets recv() calls like TPollSocketAbstract
        DoCheck(WSARecv(o^.socket, oe^.buf, 1, bytes, flags, @oe^.overlapped) = NO_ERROR);
      wieSend:
        // from mormot.net.async: overlapped write with buf/buflen = connection.fWr
        // to avoid GetNext returning with no delay (and save a syscall)
        DoCheck(WSASend(o^.socket, oe^.buf, 1, bytes, 0, @oe^.overlapped) = NO_ERROR);
      wieAccept:
        // overlapped AcceptEx() to be followed by GetNextAcceptAndPrepare()
        // from mormot.net.async: not used, unless IOCP_ACCEPTEX is defined
        if Assigned(acceptex) and
           Assigned(getacceptexsockaddrs) then
          if (fAcceptSocket = nil) and
             fAcceptExUsed.TryLock then // a single AcceptEx() at a time
          begin
            if fAcceptExBuf = nil then
              SetLength(fAcceptExBuf, ACCEPTEX_SIZE * 2);
            if netsock = nil then
              netsock := TNetSocket(socket(AF_INET, SOCK_STREAM, IPPROTO_IP));
            fAcceptSocket := netsock;
            DoCheck(acceptex(o^.Socket, TSocket(netsock), pointer(fAcceptExBuf),
              0, ACCEPTEX_SIZE, ACCEPTEX_SIZE, bytes, @oe^.overlapped));
            if not result then
              AcceptSocketCloseAndUnlock; // release AcceptEx() lock on failure
          end
          else
            fatal := 'concurrent wieAccept'
        else
           fatal := 'no acceptex() API';
      wieConnect:
        // overlapped ConnextEx()
        // from mormot.net.async: used by THttpAsyncClientConnections.StartRequest
        if Assigned(connectex) then
          if Assigned(buf) and
             (PNetAddr(buf)^.Size = buflen) then
            if Assigned(netsock) then
            begin
              // bind a wildcard local address of the remote address family
              FillCharFast(local, SizeOf(local), 0);
              PSockAddr(@local)^.sa_family := PSockAddr(buf)^.sa_family;
              DoCheck((bind(TSocket(netsock), @local, buflen) = NO_ERROR) and
                       connectex(TSocket(netsock), PSockAddr(buf), buflen,
                         nil, 0, bytes, @oe^.overlapped));
            end
            else
              fatal := 'no supplied netsock'
          else
            fatal := 'no supplied netaddr/buf'
        else
           fatal := 'no connectex() API';
      else
         fatal := 'unexpected event';
      end;
    if result then
      LockedInc32(@fPosted)
    else
    begin
      LockedDec32(@o^.pending); // no completion will come
      if event = wieSend then
        IocpFreeSub(o);
      if wioLockEvent in fOptions then // release lock on failure
        oe^.prepared.UnLock;
    end;
    if fatal <> nil then // logic error: need to fix the code -> raise EWinIocp
      raise EWinIocp.CreateFmt('TWinIocp.PrepareNext(%s) %s: %s on %x',
        [IOCP_EVENT[event], ctxt, fatal, integer(o^.socket)]);
    if Assigned(fOnLog) then
      if result then
        fOnLog(sllTrace, 'PrepareNext(%%,%) %',
          [IOCP_EVENT[event], pointer(o^.socket), buflen, ctxt], self)
      else
        fOnLog(sllDebug, 'PrepareNext(%%) %: error % %', [IOCP_EVENT[event],
          pointer(o^.socket), ctxt, err, WinErrorConstant(err)^], self);
  finally
    FinishNext(one); // posting itself may outlive a completed I/O
  end;
end;

function TWinIocp.Enqueue(one: PWinIocpSubscription; event: TWinIocpEvent;
  bytes: cardinal): boolean;
var
  seq: pointer;
  o: PIocpSubscription;
  owner: TWinIocp;
begin
  result := false;
  if (self = nil) or
     fTerminated or
     (one = nil) then
    exit;
  o := pointer(one);
  owner := o^.owner;
  // an Enqueue event (possibly on another IOCP queue) owns a reference until
  // the receiving worker invokes FinishNext(), just like a real I/O event
  LockedInc32(@o^.pending);
  if o^.retired then
  begin
    owner.FinishNext(one);
    exit;
  end;
  // 65535 < seq < MaxInt from PrepareNext(), seq=nil from Terminate
  seq := pointer(ord(event) + 1);
  result := IocpPostQueuedStatus(fIocp, bytes, seq, {overlap=}pointer(one));
  if result then
    LockedInc32(@fPosted);
  if Assigned(fOnLog) then
    fOnLog(sllTrace, 'Enqueue(one=% % %)=%',
      [one, IOCP_EVENT[event], bytes, result], self);
  if not result then
    owner.FinishNext(one);
end;

procedure TWinIocp.FinishNext(one: PWinIocpSubscription);
var
  o: PIocpSubscription;
  owner: TWinIocp;
  res: TNetResult;
  sll: TSynLogLevel;
begin
  if one = nil then
    exit;
  o := pointer(one);
  owner := o^.owner;
  if owner <> self then
  begin
    owner.FinishNext(one); // forwarded event: release on the original owner
    exit;
  end;
  if InterlockedDecrement(o^.pending) <> 0 then
    exit; // other I/O, posting or callback still owns the subscription
  if not o^.retired then
    exit; // active Subscribe() may submit future operations
  // we are the last owner, and Unsubscribe() prevented new operations
  if o^.recvclosing and
     not o^.closed then
  begin
    res := nrOk;
    sll := sllTrace;
    if closesocket(o^.socket) <> NOERROR then
    begin
      sll := sllError;
      res := NetLastError;
    end;
    if Assigned(fOnLog) then
      fOnLog(sll, 'FinishNext unsub closesocket=%', [_NR[res]], self);
  end;
  fOne.Free(o);
end;

function TWinIocp.GetNext(timeoutms: cardinal;
  out event: TWinIocpEvent; out bytes: cardinal;
  wakeup: PTerminated): PWinIocpSubscription;
var
  ov, completionkey, sock, seq: pointer;
  e: PtrUInt;
  sll: TSynLogLevel;
  err, flags: cardinal;
  one: PIocpSubscription;
  oe: POverlappedEvent;
begin
  result := nil;
  if wakeup <> nil then
    wakeup^ := false;
  if (self = nil) or
     fTerminated then
    exit;
  repeat
    bytes := 0;
    ov := nil;
    completionkey := nil;
    sll := sllTrace;
    // retrieve the next pending event from the IOCP queue
    LockedInc32(@fWaiting);
    err := NO_ERROR;
    if not IocpGetQueuedStatus(fIocp, bytes, completionkey, ov, timeoutms) then
      if ov = nil then
        completionkey := nil // unspecified on timeout or port closure
      else
        err := GetLastError; // decoded by WSAGetOverlappedResult() below
    LockedDec32(@fWaiting);
    if ov = nil then // timeout, Terminate() or WakeUp()
    begin
      if (completionkey = pointer(1)) and not fTerminated then
      begin
        if wakeup = nil then
          continue; // legacy consumer ignores owner-control notifications
        wakeup^ := true;
      end;
      exit;
    end;
    if completionkey = nil then
      exit;
    LockedDec32(@fPosted);
    if fTerminated then
    begin
      // a real completion may win the race against Terminate(): its
      // reference belongs to this worker and must not be lost at shutdown
      if not IocpFinishDiscarded(ov, completionkey) and
         Assigned(fOnLog) then
        fOnLog(sllWarning, 'GetNext: invalid shutdown completion % %',
          [ov, completionkey], self);
      exit;
    end;
    // check first if was not a direct event from Enqueue()
    e := PtrUInt(completionkey) - 1;
    if e <= PtrUInt(ord(high(event))) then
    begin
      // completionkey was pointer(ord(event) + 1) from Enqueue()
      PByte(@event)^ := e;
      one := ov; // Enqueue() owns its own reference, even across IOCP queues
      sock := pointer(one^.socket);
      if Assigned(fOnLog) then
        if bytes = 0 then
          fOnLog(sllTrace, 'GetNext=Enqueue %%', [IOCP_EVENT[event], sock], self)
        else
          fOnLog(sllTrace, 'GetNext=Enqueue %% bytes=%',
            [IOCP_EVENT[event], sock, bytes], self);
      if one^.retired then
      begin
        one^.owner.FinishNext(pointer(one)); // suppress stale forwarded event
        continue;
      end;
      result := pointer(one); // reference now belongs to caller
      exit;
    end;
    // O(1) decode overlapped socket notification from PrepareNext()
    one := ov;
    inc(POverlapped(one));
    PByte(@event)^ := PByte(one)^; // TOverlappedEvent.event just after overlapped
    if event > high(one^.over) then
      raise EWinIocp.Create('TWinIocp.GetNext: corrupted overlapped structure');
    dec(PByte(one), PtrUInt(@PIocpSubscription(nil)^.over[event].event));
    // now one^ points to PWinIocpSubscription/PIocpSubscription
    sock := pointer(one^.socket);
    seq := pointer(one^.head.sequence);
    if seq <> completionkey then
      sll := sllWarning // detect and ignore ABA race condition
    else
    begin
      if (err <> NO_ERROR) and
         Assigned(fOnLog) then
      begin
        // try to translate the overlapped status to the Winsock error code
        if WSAGetOverlappedResult(one^.socket, ov, bytes, {wait=}0, flags) = 0 then
          err := RawSocketErrNo;
        // log error for debugging, but let recv() or send() intercept the state
        fOnLog(sllWarning, 'GetNext: %% returned % % bytes=%',
          [IOCP_EVENT[event], sock, err, WinErrorConstant(err)^, bytes], self);
      end;
      if event = wieSend then
        IocpFreeSub(one); // Winsock has finished with the payload
      if wioLockEvent in fOptions then
      begin
        oe := @one^.over[event];
        if oe^.prepared.IsLocked then
          oe^.prepared.UnLock
        else
          sll := sllError; // this TOverlappedEvent should be locked/prepared
      end;
      // do not release this completion here if it will be returned to the caller
      if one^.retired then
      begin
        if Assigned(fOnLog) then
          fOnLog(sllTrace, 'GetNext=%% unsub pending=%',
            [IOCP_EVENT[event], sock, one^.pending], self);
        one^.owner.FinishNext(pointer(one));
        continue;
      end;
      if sll = sllTrace then
        result := pointer(one); // transfer I/O ref to caller
    end;
    if Assigned(fOnLog) then
      if sll = sllTrace then
        if bytes = 0 then
          fOnLog(sllTrace, 'GetNext=%%', [IOCP_EVENT[event], sock], self)
        else
          fOnLog(sllTrace, 'GetNext=%% bytes=%',
            [IOCP_EVENT[event], sock, bytes], self)
      else
        fOnLog(sll, 'GetNext=%% %=%', [IOCP_EVENT[event],
          sock, seq, completionkey], self);
    if (seq = completionkey) and
       (result = nil) then
      one^.owner.FinishNext(pointer(one)); // discarded completion
  until result <> nil;
end;

procedure TWinIocp.AcceptSocketCloseAndUnlock;
begin
  // release the accept socket and lock on failure
  if fAcceptSocket <> nil then
  begin
    fAcceptSocket.Close;
    fAcceptSocket := nil;
  end;
  fAcceptExUsed.UnLock;
end;

function TWinIocp.GetNextConnect(one: PWinIocpSubscription): boolean;
var
  o: PIocpSubscription absolute one;
  bytes, flags: cardinal;
begin
  result := false;
  if one = nil then
    exit;
  flags := 0;
  if WSAGetOverlappedResult(o^.socket, @o^.over[wieConnect].overlapped,
       bytes, {wait=}0, flags) <> 0 then
    result := setsockopt(o^.socket, SOL_SOCKET, SO_UPDATE_CONNECT_CONTEXT,
                nil, 0) = NO_ERROR;
end;

function TWinIocp.GetNextAccept(one: PWinIocpSubscription;
  out Socket: TNetSocket; out Remote: TNetAddr): boolean;
var
  l, r: PSockAddr;
  llen, rlen: integer;
  lsock: TSocket;
begin
  result := false;
  Socket := nil;
  if (self = nil) or
     (one = nil) or
     fTerminated then
    exit;
  Remote.Clear;
  if (fAcceptExBuf = nil) or
     (fAcceptSocket = nil) or
     not fAcceptExUsed.IsLocked or
     not Assigned(getacceptexsockaddrs) then
  begin
    if Assigned(fOnLog) then
      fOnLog(sllWarning, 'GetNextAccept(%)=false', [pointer(one^.socket)], self);
    if fAcceptExUsed.IsLocked then
      AcceptSocketCloseAndUnlock;
    exit;
  end;
  l := nil;
  r := nil;
  llen := 0;
  rlen := 0;
  getacceptexsockaddrs(pointer(fAcceptExBuf),
    0, ACCEPTEX_SIZE, ACCEPTEX_SIZE, l, llen, r, rlen);
  if (r = nil) or
     (rlen = 0) or
     (rlen > SizeOf(Remote)) then
  begin
    if Assigned(fOnLog) then
      fOnLog(sllWarning, 'GetNextAccept: getacceptexsockaddrs rlen=%',
        [rlen], self);
    AcceptSocketCloseAndUnlock;
    exit;
  end;
  MoveFast(r^, Remote, rlen);
  // AcceptEx() sockets need SO_UPDATE_ACCEPT_CONTEXT to inherit the listening
  // socket properties, and before shutdown() getsockname() getpeername() are
  // used - otherwise shutdown(SD_SEND) in Unsubscribe() fails with WSAENOTCONN
  // and no FIN is ever sent to the client on a server-side close
  lsock := TSocket(one^.socket);
  if setsockopt(TSocket(fAcceptSocket), SOL_SOCKET, SO_UPDATE_ACCEPT_CONTEXT,
        @lsock, SizeOf(lsock)) <> NO_ERROR then
  begin
    if Assigned(fOnLog) then
      fOnLog(sllWarning, 'GetNextAccept(%): SO_UPDATE_ACCEPT_CONTEXT failed as %',
        [pointer(one^.socket), WinErrorShort(RawSocketErrNo)], self);
    AcceptSocketCloseAndUnlock;
    exit;
  end;
  fAcceptSocket.SetLinger(-1); // disable inherited timed linger
  Socket := fAcceptSocket;
  fAcceptSocket := nil;
  fAcceptExUsed.UnLock;
  result := true;
  if Assigned(fOnLog) then
    fOnLog(sllTrace, 'GetNextAccept(%)=%',
      [pointer(one^.socket), Remote.IPShort], self);
end;

function TWinIocp.Unsubscribe(var one: PWinIocpSubscription;
  Abort: boolean): boolean;
var
  res: TNetResult;
  o: PIocpSubscription;
begin
  result := false;
  o := pointer(one); // local copy
  if (self = nil) or
     fTerminated or
     (o = nil) or
     not LockedExc(PPtrUInt(@one)^, 0, PtrUInt(o)) then // CAS one := nil
    exit;
  // o^.pending CAS protects both shutdown and posting the last WSARecv()
  LockedInc32(@o^.pending);
  try
    if Abort then
    begin
      // no new WSARecv on an unfinished handshake: closing cancels any
      // outstanding I/O, and FinishNext keeps the subscription alive
      o^.retired := true;
      if closesocket(o^.socket) = NO_ERROR then
        o^.closed := true
      else
        o^.recvclosing := true; // last FinishNext retries the close
      result := true;
      exit;
    end;
    if wioUnsubscribeShutdownSocket in fOptions then
    begin
      // preserve graceful shutdown: FIN first, then drain pending receive I/O
      TNetSocket(o^.socket).ShutdownSend;
      o^.recvclosing := true;
    end;
    o^.retired := true; // no new completion may be dispatched to a caller
    res := nrOK;
    if Assigned(fOnLog) then
      fOnLog(sllTrace, 'UnSubscribe(socket=% seq=%) cnt=% %',
        [pointer(o^.socket), pointer(o^.head.sequence), Count - 1, _NR[res]], self);
    if o^.recvclosing then
    begin
      try
        if not PrepareNext('unsub', pointer(o), wieRecv) then
        begin
          // no graceful receive: abort and let pending completions drain
          closesocket(o^.socket);
          o^.closed := true;
        end;
      except
        // even when PrepareNext() raises (e.g. wioLockEvent), do not leak
        // the subscription or leave outstanding I/O waiting indefinitely
        closesocket(o^.socket);
        o^.closed := true;
        raise;
      end;
    end;
    result := true;
  finally
    // the last FinishNext() closes and recycles the slot, never earlier
    FinishNext(pointer(o));
  end;
end;


{ ******************** TLS / HTTPS Encryption Abstract Layer }

procedure CredInit(var cred: TSChannelCred; const ctx: TNetTlsContext;
  dwFlags: cardinal; paServCred: pointer; RootStore: HCERTSTORE);
begin
  FillCharFast(cred, SizeOf(cred), 0);
  // request Schannel to reject known weak ciphers whenever possible
  if not ctx.AllowDeprecatedTls and
     (OSVersion >= wSeven) then
    dwFlags := dwFlags or SCH_USE_STRONG_CRYPTO;
  if SChannelEnableTls13 and
     (wsTls13 in WindowsSpecs) and // Windows 11 or Server 2022
     not ctx.DisableTls13 then
  begin
    // new SCH_CREDENTIALS structure is required in order to enable TLS 1.3
    cred.New.dwVersion := SCH_CREDENTIALS_VERSION;
    if not ctx.AllowDeprecatedTLS then
    begin
      cred.New.cTlsParameters := 1;
      cred.New.pTlsParameters := @cred.Tls;
      // disable SSL/TLS versions older than TLS 1.2
      cred.Tls.grbitDisabledProtocols := SP_PROT_TLS_UNSAFE;
    end;
    cred.New.dwFlags := dwFlags;
    cred.New.hRootStore := RootStore;
    if paServCred <> nil then
    begin
      cred.New.cCreds := 1;
      cred.New.paCred := paServCred;
    end;
  end
  else
  begin
    // legacy SCHANNEL_CRED path: never enable TLS 1.3 here
    cred.Old.dwVersion := SCHANNEL_CRED_VERSION;
    cred.Old.dwFlags := dwFlags;
    cred.Old.hRootStore := RootStore;
    if OSVersion < wSeven then
      // TLS 1.0 is the only realistic choice on these old systems
      cred.Old.grbitEnabledProtocols := SP_PROT_TLS1_0
    else
    begin
      // TLS 1.2 only unless deprecated protocols were explicitly requested
      cred.Old.grbitEnabledProtocols := SP_PROT_TLS1_2;
      if ctx.AllowDeprecatedTLS then
        cred.Old.grbitEnabledProtocols := cred.Old.grbitEnabledProtocols or
          SP_PROT_TLS1_0 or SP_PROT_TLS1_1;
    end;
    if paServCred <> nil then
    begin
      cred.Old.cCreds := 1;
      cred.Old.paCred := paServCred;
    end;
  end;
end;

type
  ESChannel = class(ExceptionWithProps);

  // one lease per temporary intermediate added by this process
  TSChannelCaCert = mormot.core.os.security.PCCERT_CONTEXT;
  TSChannelCaLease = record
    Cert: TSChannelCaCert;
    Store: mormot.core.os.security.HCERTSTORE;
    RefCount: integer;
  end;

  // reference-counted management of shared credentials for the HTTPS server
  // - SSPI requires all CtxtHandles to be deleted before freeing their CredHandle
  TSChannelServerContext = class(TInterfacedObject)
  private
    fCertificate: pointer; // PCCERT_CONTEXT from RTL Windows or mormot.core
    fStore: HCERTSTORE;
    fPemIdentity: TWinCertIdentity;
    fClientRootStore: HCERTSTORE;
    fChainEngine: HCERTCHAINENGINE;
    fCred: TCredHandle;
    fCredAcquired: boolean;
    fPfxImported: boolean;
    fClientCACount: integer;
    fWow64Ca: array of TSChannelCaCert;
    fParameters: TSChannelCred;
    function AcquireWow64Ca(Cert: TSChannelCaCert;
      var Context: TNetTlsContext): TSChannelCaCert;
    procedure LoadWow64Ca(var Context: TNetTlsContext);
    procedure ReleaseWow64Ca;
    procedure CheckRes(const api: ShortString; res: integer;
      var Context: TNetTlsContext);
    procedure CheckBool(const api: ShortString; success: BOOL;
      var Context: TNetTlsContext);
    procedure AcceptError(const msg: RawUtf8; var context: TNetTlsContext);
    procedure LoadCertificate(Socket: TNetSocket; var Context: TNetTlsContext);
    procedure LoadClientTrust(const Context: TNetTlsContext);
    procedure AddClientCa(const Encoded: RawByteString); overload;
    procedure AddClientCa(Cert: pointer; const Origin: ShortString); overload;
    procedure ValidateClientCertificate(Socket: TNetSocket;
      var Context: TNetTlsContext; Ctxt: PSecHandle; CallAfter: boolean;
      var Verified: TNetTlsClientCertificate);
  public
    constructor Create(Socket: TNetSocket; var Context: TNetTlsContext);
    destructor Destroy; override;
  end;

  TSChannelNetTls = class(TInterfacedObject, INetTls)
  private
    fSspiSafe: TOSLightLock; // protect Recv() SEC_I_RENEGOTIATE vs Send()
    fSocket: TNetSocket;
    fCipherName: RawUtf8;
    fServerAddressW: SynUnicode;
    fCred: TCredHandle;
    fCtxt: TCtxtHandle;
    fFlags: cardinal;
    fSizeMaxRecord: integer;
    fSizes: TSecPkgContext_StreamSizes;
    fInput: RawByteString;  // encrypted TLS input records
    fOutput: RawByteString; // encrypted TLS output records
    fData: RawByteString;   // decrypted application bytes
    fInputCount, fDataPos, fDataCount: integer;
    fOutputPos, fOutputCount, fOutputPlainCount: integer;
    fSessionClosed: boolean;
    fAccept: boolean;
    fAcceptFirst: boolean;
    fCredAcquired: boolean; // an outbound SSPI credential is owned by this client
    fHandshakeDeadline: Int64;
    fHandshakeStatus: cardinal;
    fAcceptState: TNetTlsAcceptState;
    fHandshakeNeedRecv: boolean;
    // SNI reassembly state: keep completed records across would-block returns
    fHelloBuf: RawByteString;
    fHelloOffset, fHelloUsed, fHelloSize: integer;
    fClientCertificate: mormot.core.os.security.PCCERT_CONTEXT; // owned duplicate for outbound mTLS
    fServerContext: TSChannelServerContext;
    fServerContextRef: IInterface; // thread-safe shared sever-side credentials
    fAcceptContext: TNetTlsContext; // private mTLS policy for SEC_I_RENEGOTIATE
    fTlsServerName: RawUtf8;
    fTlsHostIndex: integer;
    fPeerInfo: TWinCertInfo;
    fVerifiedIdentitySafe: TLightLock;
    fVerifiedClient: TNetTlsClientCertificate;
    procedure ValidateClientCertificate(CallAfter: boolean);
    procedure ESChannelRaiseError(const ctx: ShortString; res: cardinal);
    procedure CheckOK(const ctx: ShortString; res: integer);
      {$ifdef HASINLINE} inline; {$endif}
    procedure ResetState(Socket: TNetSocket);
    procedure CheckHandshakeDeadline;
    procedure WaitRawRetry(const ctx: ShortString; events: TNetEvents;
      var endtix: Int64; timeout: integer);
    function SendOutput: TNetResult;
    function SendRawAll(const ctx: ShortString; buf: PByte;
      len, timeout: integer): TNetResult;
    function RecvRaw(const ctx: ShortString; buf: PByte; len: integer;
      Async: boolean = false): integer;
    function ReadClientHello(Async: boolean): boolean;
    function PrepareAccept(Async: boolean): boolean;
    procedure FinishAccept(NeedCipher: boolean);
    function ContinueAccept: TNetResult;
    procedure StartHandshake(NeedRecv: boolean);
    function ContinueHandshake(Async: boolean): TNetResult;
    function HandshakeStep(buf: PByteArray; var len: integer): cardinal;
    procedure HandshakeLoop(NeedRecv: boolean = true);
    function CompleteHandshakeToken(const ctx: ShortString;
      res: cardinal; output: PSecBufferDesc): cardinal;
    procedure FinalizeCredCtxt;
    procedure CleanShutdown;
  public
    destructor Destroy; override;
    // INetTls methods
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
    function Receive(Buffer: pointer; var Length: integer): TNetResult;
    function ReceivePending: integer;
    function Send(Buffer: pointer; var Length: integer): TNetResult;
    function ReleaseBuffers: PtrInt;
    procedure SocketClosed;
  end;


{ TSChannelServerContext }

var
  SChannelCaSafe: TOSLightLock;
  SChannelCaLeases: array of TSChannelCaLease;

function SChannelDeleteCertificateFromStore(Cert: TSChannelCaCert): BOOL;
  stdcall; external 'crypt32.dll' name 'CertDeleteCertificateFromStore';

function SChannelSameCert(A, B: TSChannelCaCert): boolean;
begin
  result := (A^.cbCertEncoded = B^.cbCertEncoded) and
    mormot.core.base.CompareMem(A^.pbCertEncoded, B^.pbCertEncoded,
      A^.cbCertEncoded);
end;

function TSChannelServerContext.AcquireWow64Ca(Cert: TSChannelCaCert;
  var Context: TNetTlsContext): TSChannelCaCert;
const
  CERT_STORE_ADD_NEW = 1;
  CRYPT_E_EXISTS = cardinal($80092005);
var
  i, n: integer;
  store: mormot.core.os.security.HCERTSTORE;
  err: cardinal;
begin
  result := nil;
  SChannelCaSafe.Lock;
  try
    n := length(SChannelCaLeases);
    for i := 0 to n - 1 do
      if SChannelSameCert(SChannelCaLeases[i].Cert, Cert) then
      begin
        inc(SChannelCaLeases[i].RefCount);
        result := SChannelCaLeases[i].Cert;
        exit;
      end;
    store := mormot.core.os.security.CertOpenStore(
      PAnsiChar(PtrUInt(CERT_STORE_PROV_SYSTEM_W)), 0, nil,
      CERT_SYSTEM_STORE_CURRENT_USER or CERT_STORE_OPEN_EXISTING_FLAG,
      PWideChar(SynUnicode('CA')));
    CheckBool('AfterBind: open CurrentUser CA', store <> nil, Context);
    try
      SetLength(SChannelCaLeases, n + 1);
      // DER only: do not copy any key provider properties from the PFX store
      if mormot.core.os.security.CertAddEncodedCertificateToStore(
           store, X509_ASN_ENCODING, Cert^.pbCertEncoded, Cert^.cbCertEncoded,
           CERT_STORE_ADD_NEW, @result) then
      begin
        SChannelCaLeases[n].Cert := result;
        SChannelCaLeases[n].Store := store;
        SChannelCaLeases[n].RefCount := 1;
        store := nil; // lease owns the store handle
      end
      else
      begin
        err := GetLastError;
        result := nil;
        SetLength(SChannelCaLeases, n);
        if err <> CRYPT_E_EXISTS then
          CheckRes('AfterBind: add CurrentUser CA', err, Context);
        // an existing entry belongs to Windows/the user: never delete it
      end;
    finally
      if store <> nil then
        mormot.core.os.security.CertCloseStore(store, 0);
    end;
  finally
    SChannelCaSafe.UnLock;
  end;
end;

procedure TSChannelServerContext.LoadWow64Ca(var Context: TNetTlsContext);
const
  CERT_CHAIN_CACHE_ONLY_URL_RETRIEVAL = 4;
  CERT_TRUST_IS_SELF_SIGNED = 8;
  CERT_FIND_EXISTING = 13 shl 16;
var
  leaf, cert, supplied: TSChannelCaCert;
  para: CERT_CHAIN_PARA;
  chain: PCERT_CHAIN_CONTEXT;
  simple: PCERT_SIMPLE_CHAIN;
  element: PCERT_CHAIN_ELEMENT;
  i: integer;
begin
  leaf := TSChannelCaCert(fCertificate);
  if leaf^.hCertStore = nil then
    exit;
  FillCharFast(para, SizeOf(para), 0);
  para.cbSize := SizeOf(para);
  chain := nil;
  // select the actual outgoing chain, without downloading further issuers
  CheckBool('AfterBind: CertGetCertificateChain',
    CertGetCertificateChain(nil, leaf, nil, leaf^.hCertStore, para,
      CERT_CHAIN_CACHE_ONLY_URL_RETRIEVAL, nil, chain), Context);
  try
    if (chain = nil) or (chain^.cChain = 0) then
      exit;
    simple := chain^.rgpChain^[0];
    SetLength(fWow64Ca, simple^.cElement);
    for i := 1 to integer(simple^.cElement) - 1 do // no leaf
    begin
      element := simple^.rgpElement^[i];
      if (element^.TrustStatus.dwInfoStatus and CERT_TRUST_IS_SELF_SIGNED) <> 0 then
        continue; // no self-signed root
      cert := element^.pCertContext;
      // only publish certificates actually supplied in the PEM/PFX store
      supplied := mormot.lib.sspi.CertFindCertificateInStore(
        leaf^.hCertStore, X509_ASN_ENCODING, 0, CERT_FIND_EXISTING, cert, nil);
      if supplied = nil then
        continue;
      try
        if SChannelSameCert(supplied, cert) then
          fWow64Ca[i] := AcquireWow64Ca(supplied, Context);
      finally
        mormot.core.os.security.CertFreeCertificateContext(supplied);
      end;
    end;
  finally
    if chain <> nil then
      CertFreeCertificateChain(chain);
  end;
end;

procedure TSChannelServerContext.ReleaseWow64Ca;
var
  i, j, last: integer;
begin
  if fWow64Ca = nil then
    exit;
  SChannelCaSafe.Lock;
  try
    for i := 0 to high(fWow64Ca) do
      if fWow64Ca[i] <> nil then
        for j := 0 to high(SChannelCaLeases) do
          if SChannelCaLeases[j].Cert = fWow64Ca[i] then
          begin
            dec(SChannelCaLeases[j].RefCount);
            if SChannelCaLeases[j].RefCount = 0 then
            begin
              // deletion also frees the certificate context, even on failure
              if not SChannelDeleteCertificateFromStore(SChannelCaLeases[j].Cert) then
                OutputDebugString('SChannel: failed to remove temporary CurrentUser CA');
              mormot.core.os.security.CertCloseStore(SChannelCaLeases[j].Store, 0);
              last := high(SChannelCaLeases);
              SChannelCaLeases[j] := SChannelCaLeases[last];
              SetLength(SChannelCaLeases, last);
            end;
            break;
          end;
    fWow64Ca := nil;
  finally
    SChannelCaSafe.UnLock;
  end;
end;

procedure TSChannelServerContext.CheckRes(const api: ShortString; res: integer;
  var Context: TNetTlsContext);
begin
  if res = NO_ERROR then
    exit;
  Context.LastError := GetErrorText(res);
  raise ESChannel.CreateFmt('%s returned %s', [api, Context.LastError]);
end;

procedure TSChannelServerContext.CheckBool(const api: ShortString; success: BOOL;
  var Context: TNetTlsContext);
begin
  if not success then
    CheckRes(api, GetLastError, Context);
end;

procedure TSChannelServerContext.LoadCertificate(Socket: TNetSocket;
  var Context: TNetTlsContext);
var
  pfx, key: RawByteString;
  password: RawUtf8;
  err, flags, keyspec: cardinal;
  prov: HCRYPTPROV;
  freeprov: BOOL;
begin
  if Context.CertificateRaw <> nil then
  begin
    // retain a reference independent of the caller's certificate lifetime
    fCertificate := CertDuplicateCertificateContext(Context.CertificateRaw);
    if fCertificate = nil then
      RaiseLastError('AfterBind: CertDuplicateCertificateContext', ESChannel);
  end;
  pfx := '';
  if Context.CertificateRaw = nil then
    pfx := Context.CertificateBin;
  if (Context.CertificateRaw = nil) and
     (pfx = '') and
     (Context.CertificateFile <> '') then
    // CertificateBin overrides the certificate file, for either PEM or PFX
    pfx := StringFromFile(TFileName(Context.CertificateFile));
  if (Context.CertificateRaw = nil) and
     (Context.PrivateKeyFile <> '') then
  begin
    // PEM identity: all key import/chain handling stays in mormot.core.os.security
    // - an explicitly configured but missing file must never select MY instead
    if pfx = '' then
      raise ESChannel.Create('AfterBind: missing PEM certificate chain');
    key := StringFromFile(TFileName(Context.PrivateKeyFile));
    try
      if key = '' then
        raise ESChannel.Create('AfterBind: missing PEM private key');
      password := Context.PrivatePassword;
      if Assigned(Context.OnPrivatePassword) then
        password := Context.OnPrivatePassword(Socket, @Context, nil);
      fPemIdentity := TWinCertIdentity.CreatePem(pfx, key, password);
      // retain a separate reference so the existing destructor is unchanged
      fCertificate := CertDuplicateCertificateContext(fPemIdentity.Certificate);
      if fCertificate = nil then
        RaiseLastError('AfterBind: CertDuplicateCertificateContext', ESChannel);
    finally
      FillZero(key);
      FillZero(RawByteString(password));
    end;
    exit; // CreatePem already checked certificate/private key correspondence
  end;
  if (pfx = '') and
     (fCertificate = nil) then
  begin
    // fallback to first certificate and private key from personal Windows store
    fStore := CertOpenSystemStoreW(nil, 'MY');
    if fStore = nil then
      RaiseLastError('AfterBind: CertOpenSystemStoreW', ESChannel);
  end
  else if pfx <> '' then
  begin
    // expecting e.g. a Let's Encrypt certificate, converted to PFX:
    //   openssl pkcs12 -inkey privkey.pem -in cert.pem -export -out mycert.pfx
    // or using mormot.crypt.openssl:
    //   c := Cert('x509-rs256');
    //   c.Generate([cuTlsServer], 'toto.com', nil, 3650);
    //   FileFromString(c.Save('3des=pass', ccfBinary), WorkDir + 'privkeycert.pfx');
    password := Context.PrivatePassword;
    if Assigned(Context.OnPrivatePassword) then
      password := Context.OnPrivatePassword(Socket, @Context, nil);
    flags := PKCS12_INCLUDE_EXTENDED_PROPERTIES;
    if (OSVersion < wVista) or
       (wsWine in WindowsSpecs) then
      flags := 0;
    err := WinCertStoreImportPfx(pfx, password, fStore, flags);
    FillZero(RawByteString(password)); // wipe UTF-8
    CheckRes('AfterBind: PFXImportCertStore', err, Context);
    fPfxImported := true;
  end;
  // find first certificate in store with private key
  flags := 0;
  if OSVersion >= wVista then
    flags := flags or CRYPT_ACQUIRE_ALLOW_NCRYPT_KEY_FLAG; // enable CNG
  if fCertificate = nil then
    repeat
      fCertificate := mormot.lib.sspi.CertFindCertificateInStore(
        fStore, 0, 0, CERT_FIND_ANY, nil, fCertificate);
      if fCertificate = nil then
        RaiseLastError('AfterBind: CertFindCertificateInStore', ESChannel);
      freeprov := false;
      keyspec := 0;
    until CryptAcquireCertificatePrivateKey(
           fCertificate, flags, nil, prov, keyspec, freeprov)
  else
  begin
    // a native certificate must have an accessible CAPI/CNG private key
    freeprov := false;
    keyspec := 0;
    if not CryptAcquireCertificatePrivateKey(
             fCertificate, flags, nil, prov, keyspec, freeprov) then
      RaiseLastError('AfterBind: CertificateRaw private key', ESChannel);
  end;
  if freeprov then
    if keyspec = CERT_NCRYPT_KEY_SPEC then
      NCrypt.FreeSafe(prov)              // CNG API
    else if CryptoApi.Available then
      CryptoApi.ReleaseContext(prov, 0); // old API
end;


procedure TSChannelServerContext.AddClientCa(const Encoded: RawByteString);
begin
  if Encoded = '' then
    raise ESChannel.Create('AfterBind: empty client CA certificate');
  if not CertAddEncodedCertificateToStore(fClientRootStore,
       X509_ASN_ENCODING or PKCS_7_ASN_ENCODING,
       pointer(Encoded), length(Encoded), CERT_STORE_ADD_USE_EXISTING, nil) then
    RaiseLastError('AfterBind: add client CA certificate', ESChannel);
  inc(fClientCACount);
end;

procedure TSChannelServerContext.AddClientCa(Cert: pointer; const Origin: ShortString);
begin
  if not CertAddCertificateContextToStore(fClientRootStore,
       Cert, CERT_STORE_ADD_USE_EXISTING, nil) then
    RaiseLastError(Origin, ESChannel);
  inc(fClientCACount);
end;

procedure TSChannelServerContext.LoadClientTrust(
  const Context: TNetTlsContext);
const
  PEM_BEGIN = '-----BEGIN CERTIFICATE-----';
  PEM_END   = '-----END CERTIFICATE-----';
var
  content, der: RawByteString;
  pem: RawUtf8;
  config: CERT_CHAIN_ENGINE_CONFIG;
  store: TWinCertStore;
  kind: TSystemCertificateStore;
  i, first, last: PtrInt;
begin
  // nil chain engine means the normal Windows trust defaults, any explicit
  // CA source below creates an immutable exclusive-root engine shared by all
  // accepted connections; CryptoAPI chain engines support concurrent builds
  if (Context.CACertificatesFile = '') and
     (Context.CASystemStores = []) and
     (Context.CACertificatesRaw = nil) then
    exit;
  fClientRootStore := CertOpenStore(PAnsiChar(CERT_STORE_PROV_MEMORY),
    X509_ASN_ENCODING or PKCS_7_ASN_ENCODING, nil, 0, nil);
  if fClientRootStore = nil then
    RaiseLastError('AfterBind: client CA memory store', ESChannel);
  fClientCACount := 0;
  if Context.CACertificatesFile <> '' then
  begin
    content := StringFromFile(TFileName(Context.CACertificatesFile));
    if content = '' then
      raise ESChannel.CreateFmt('AfterBind: empty client CA file %s',
        [Context.CACertificatesFile]);
    first := PosEx(PEM_BEGIN, content);
    if first = 0 then
      AddClientCa(content) // expects a single DER X.509 certificate
    else
      repeat
        last := PosEx(PEM_END, content, first + length(PEM_BEGIN));
        if last = 0 then
          raise ESChannel.CreateFmt('AfterBind: invalid PEM client CA file %s',
            [Context.CACertificatesFile]);
        pem := copy(content, first, last + length(PEM_END) - first);
        der := WinCryptTextToBinary(pem);
        if der = '' then
          raise ESChannel.Create('AfterBind: error decoding PEM client CA');
        AddClientCa(der);
        first := PosEx(PEM_BEGIN, content, last + length(PEM_END));
      until first = 0;
  end
  else if Context.CASystemStores <> [] then
  begin
    for kind := low(kind) to high(kind) do
      if kind in Context.CASystemStores then
      begin
        store := TWinCertStore.Create(kind);
        try
          if store.Handle = nil then
            RaiseLastError('AfterBind: open client CA system store', ESChannel);
          while store.Next do
            AddClientCa(store.Context, 'AfterBind: copy client CA system store');
        finally
          store.Free;
        end;
      end
  end
  else
    for i := 0 to high(Context.CACertificatesRaw) do
      if Context.CACertificatesRaw[i] <> nil then
        AddClientCa(pointer(Context.CACertificatesRaw[i]),
          'AfterBind: copy client supplied CACertificatesRaw');
  if fClientCACount = 0 then
    raise ESChannel.Create('AfterBind: no client CA certificate available');
  FillCharFast(config, SizeOf(config), 0);
  if OSVersion < wEight then
    // Windows 7 / Server 2008 R2 structure ends before dwExclusiveFlags
    config.cbSize := PtrUInt(@config.dwExclusiveFlags) - PtrUInt(@config)
  else
  begin
    config.cbSize := SizeOf(config);
    // Windows 8+ may also use a non-self-signed CA as the trust anchor
    config.dwExclusiveFlags := CERT_CHAIN_EXCLUSIVE_ENABLE_CA_FLAG;
  end;
  config.hExclusiveRoot := fClientRootStore;
  if not CertCreateCertificateChainEngine(config, fChainEngine) then
    RaiseLastError('AfterBind: CertCreateCertificateChainEngine', ESChannel);
end;

procedure TSChannelServerContext.AcceptError(const msg: RawUtf8;
  var context: TNetTlsContext);
begin
  context.LastError := msg;
  raise ESChannel.CreateFmt('AfterAccept: %s', [msg]);
end;

procedure TSChannelServerContext.ValidateClientCertificate(Socket: TNetSocket;
  var Context: TNetTlsContext; Ctxt: PSecHandle; CallAfter: boolean;
  var Verified: TNetTlsClientCertificate);
var
  res: cardinal;
  peer: mormot.core.os.security.PCCERT_CONTEXT;
  chain: PCERT_CHAIN_CONTEXT;
  para: CERT_CHAIN_PARA;
  policypara: CERT_CHAIN_POLICY_PARA;
  policy: CERT_CHAIN_POLICY_STATUS;
  ssl: SSL_EXTRA_CERT_CHAIN_POLICY_PARA;
  usage: array[0..0] of PAnsiChar;
  simple: PCERT_SIMPLE_CHAIN;
  element: PCERT_CHAIN_ELEMENT;
  info: TWinCertInfo;
  i, j: PtrInt;
  wasok, accepted: boolean;
  callback: TNetTlsContext;

  function FormatName( // not Windows.CERT_NAME_BLOB on newer Delphi
    const Blob: mormot.core.os.security.CERT_NAME_BLOB): RawUtf8;
  var
    name: TAsnObject;
  begin
    FastSetRawByteString(name, Blob.pbData, Blob.cbData);
    result := XNameAsRfc2253(name);
  end;

begin
  Finalize(Verified); // all managed strings reset to ''
  peer := nil;
  chain := nil;
  res := QueryContextAttributesW(Ctxt, SECPKG_ATTR_REMOTE_CERT_CONTEXT, @peer);
  if (res = SEC_E_NO_CREDENTIALS) or
     ((res = SEC_E_OK) and
      (peer = nil)) then
  begin
    if Context.ClientCertificateAuthentication then
      AcceptError('Missing required client certificate', Context);
    exit;
  end;
  if res <> SEC_E_OK then
    CheckRes('AfterAccept: QueryContextAttributesW', res, Context);
  try
    FillCharFast(para, SizeOf(para), 0);
    para.cbSize := SizeOf(para);
    usage[0] := szOID_PKIX_KP_CLIENT_AUTH;
    para.RequestedUsage.dwType := USAGE_MATCH_TYPE_AND;
    para.RequestedUsage.Usage.cUsageIdentifier := 1;
    para.RequestedUsage.Usage.rgpszUsageIdentifier := @usage;
    CheckBool('AfterAccept: CertGetCertificateChain',
      CertGetCertificateChain(fChainEngine, peer, nil, peer^.hCertStore, para,
      CERT_CHAIN_REVOCATION_CHECK_CHAIN_EXCLUDE_ROOT, nil, chain), Context);
    FillCharFast(ssl, SizeOf(ssl), 0);
    ssl.cbSize := SizeOf(ssl);
    ssl.dwAuthType := AUTHTYPE_CLIENT;
    FillCharFast(policypara, SizeOf(policypara), 0);
    policypara.cbSize := SizeOf(policypara);
    // server-side policy: check revocation when available, but do not fail
    // solely because an issuer publishes no reachable CRL/OCSP
    policypara.dwFlags := CERT_CHAIN_POLICY_IGNORE_ALL_REV_UNKNOWN_FLAGS;
    policypara.pvExtraPolicyPara := @ssl;
    FillCharFast(policy, SizeOf(policy), 0);
    policy.cbSize := SizeOf(policy);
    CheckBool('AfterAccept: CertVerifyCertificateChainPolicy',
      CertVerifyCertificateChainPolicy(PAnsiChar(CERT_CHAIN_POLICY_SSL),
        chain, policypara, policy), Context);
    if policy.dwError <> 0 then
      Context.LastError := GetErrorText(policy.dwError);
    if (chain = nil) or
       (chain^.cChain = 0) or
       (chain^.rgpChain = nil) then
      AcceptError('Windows returned an empty client certificate chain', Context);
    if WinCertCtxtDecode(peer, info) then
    begin
      Context.PeerIssuer := info.IssuerName;
      Context.PeerSubject := info.SubjectName;
      if (Context.WithPeerInfo or
          (policy.dwError <> 0)) and
         Assigned(WinCertInfoToText) then
        Context.PeerInfo := WinCertInfoToText(info);
    end;
    accepted := true;
    if Assigned(Context.OnEachPeerVerify) then
      // Windows supplies the selected chain after validation: report its
      // elements deterministically from leaf to root, callback result
      // overriding any Windows error, matching OpenSSL's verification path
      for i := 0 to chain^.cChain - 1 do
      if accepted then
      begin
        simple := chain^.rgpChain^[i];
        if (simple = nil) or
           (simple^.cElement = 0) or
           (simple^.rgpElement = nil) then
        begin
          accepted := false;
          Context.LastError :=
            'Windows returned an invalid client certificate chain';
          break;
        end;
        for j := 0 to PtrInt(simple^.cElement) - 1 do
        begin
          element := simple^.rgpElement^[j];
          if (element = nil) or
             (element^.pCertContext = nil) then
          begin
            accepted := false;
            Context.LastError :=
              'Windows returned an invalid client certificate element';
            break;
          end;
          wasok := element^.TrustStatus.dwErrorStatus = 0;
          if (policy.dwError <> 0) and
             ((policy.lChainIndex < 0) or
              (policy.lElementIndex < 0) or
              ((policy.lChainIndex = i) and
               (policy.lElementIndex = j))) then
            wasok := false;
          callback := Context; // transient, like OpenSSL server callbacks
          ResetNetTlsContext(callback);
          if WinCertCtxtDecode(element^.pCertContext, info) then
          begin
            callback.PeerIssuer := info.IssuerName;
            callback.PeerSubject := info.SubjectName;
            if (callback.WithPeerInfo or
                (policy.dwError <> 0)) and
               Assigned(WinCertInfoToText) then
              callback.PeerInfo := WinCertInfoToText(info);
          end;
          callback.PeerCert := element^.pCertContext;
          try
            try
              accepted := callback.OnEachPeerVerify(Socket, @callback,
                wasok, Ctxt, element^.pCertContext);
            except
              accepted := false;
            end;
          finally
            callback.PeerCert := nil;
          end;
          if not accepted then
            break;
        end;
      end;
    if not accepted then
    begin
      if Context.LastError = '' then
        Context.LastError := 'client certificate rejected by OnEachPeerVerify';
      raise ESChannel.Create('AfterAccept: client certificate callback rejected');
    end;
    if (policy.dwError <> 0) and
       not Assigned(Context.OnEachPeerVerify) then
      raise ESChannel.CreateFmt('AfterAccept: invalid client certificate (%s)',
        [Context.LastError]);
    if CallAfter and
       Assigned(Context.OnAfterPeerValidate) then
    begin
      callback := Context; // keep callback state transient
      callback.PeerCert := peer;
      try
        callback.OnAfterPeerValidate(Socket, @callback, Ctxt, peer);
      finally
        callback.PeerCert := nil;
      end;
    end;
    if policy.dwError = 0 then
    begin
      FastSetRawByteString(Verified.Der, peer^.pbCertEncoded, peer^.cbCertEncoded);
      // the Windows certificate instance already exposes both DER Names
      if (Verified.Der <> '') and
         (peer^.pCertInfo <> nil) then
        with peer^.pCertInfo^ do
        begin
          Verified.Subject := FormatName(Subject);
          Verified.Issuer := FormatName(Issuer);
          Verified.Serial := AsnSerialToHex(pointer(SerialNumber.pbData),
            SerialNumber.cbData, {Reverse=}true);
        end;
    end;
  finally
    if chain <> nil then
      CertFreeCertificateChain(chain);
    CertFreeCertificateContext(peer); // returned by QueryContextAttributesW
    Context.PeerCert := nil;
  end;
end;

constructor TSChannelServerContext.Create(Socket: TNetSocket;
  var Context: TNetTlsContext);
var
  flags: cardinal;
  clientauth: boolean;
begin
  inherited Create;
  clientauth := Context.ClientCertificateAuthentication or
                Context.ClientCertificateOptional;
  if clientauth and
     (OSVersion < wSeven) then // no TLS 1.2 available before Windows Seven
  begin
    Context.LastError := 'SChannel mTLS requires Windows 7 or later';
    raise ESChannel.CreateFmt('AfterBind: %s', [Context.LastError]);
  end;
  LoadCertificate(Socket, Context);
  // keep both credential layouts and their referenced TLS_PARAMETERS stable
  if clientauth then
    LoadClientTrust(Context);
  flags := SCH_CRED_CACHE_ONLY_URL_RETRIEVAL_ON_CREATE; // no blocking OS calls
  if (fPemIdentity <> nil) or
     fPfxImported then
  begin
    // issue #964: send the PEM/PFX memory store chain with either credential API
    flags := flags or SCH_CRED_MEMORY_STORE_CERT;
    if SChannelWow64TempCA and
       (wsWow64 in WindowsSpecs) then
      LoadWow64Ca(Context);
  end;
  if Context.VirtualHostCredential then
    flags := flags or SCH_CRED_DISABLE_RECONNECTS; // no stale host credentials
  if clientauth then
    flags := flags or SCH_CRED_NO_SYSTEM_MAPPER;
  CredInit(fParameters, Context, flags, @fCertificate, fClientRootStore);
  CheckRes('AfterBind: AcquireCredentialsHandleW',
    AcquireCredentialsHandleW(nil, UNISP_NAME, SECPKG_CRED_INBOUND,
      nil, @fParameters, nil, nil, @fCred, nil), Context);
  fCredAcquired := true;
end;

destructor TSChannelServerContext.Destroy;
begin
  // all accepted CtxtHandles have already been deleted by their owners
  if fCredAcquired then
    FreeCredentialsHandle(@fCred);
  ReleaseWow64Ca;
  if fChainEngine <> nil then
    CertFreeCertificateChainEngine(fChainEngine);
  if fClientRootStore <> nil then
    CertCloseStore(fClientRootStore, CERT_CLOSE_STORE_DEFAULT);
  if fCertificate <> nil then
    CertFreeCertificateContext(fCertificate);
  if fStore <> nil then
    CertCloseStore(fStore, CERT_CLOSE_STORE_DEFAULT);
  fPemIdentity.Free; // after FreeCredentialsHandle and certificate release
  inherited Destroy;
end;


{ TSChannelNetTls }

procedure TSChannelNetTls.ESChannelRaiseError(const ctx: ShortString;
  res: cardinal);
begin
  raise ESChannel.CreateFmt('<%s>: %s returned %s',
    [fServerAddressW, ctx, OsErrorShort(res)]);
end;

procedure TSChannelNetTls.CheckOK(const ctx: ShortString; res: integer);
begin
  // SSPI does not use GetLastError but directly returns the error code
  if res <> SEC_E_OK then
    ESChannelRaiseError(ctx, res);
end;

procedure TSChannelNetTls.CheckHandshakeDeadline;
begin
  if (fHandshakeDeadline <> 0) and
     (GetTickCount64 >= fHandshakeDeadline) then
    raise ESChannel.Create('TLS handshake timeout');
end;

procedure TSChannelNetTls.WaitRawRetry(const ctx: ShortString;
  events: TNetEvents; var endtix: Int64; timeout: integer);
var
  tix: Int64;
begin
  tix := GetTickCount64;
  if fHandshakeDeadline <> 0 then
    endtix := fHandshakeDeadline
  else if endtix = 0 then
    endtix := tix + timeout; // never loop forever
  if tix >= endtix then
    raise ESChannel.CreateFmt('%s timeout', [ctx]);
  if endtix - tix < 100 then
    fSocket.WaitFor(integer(endtix - tix), events)
  else
    fSocket.WaitFor(100, events);
end;

function TSChannelNetTls.SendOutput: TNetResult;
var
  sent, err: integer;
begin
  result := nrOK;
  while fOutputCount > 0 do
  begin
    sent := mormot.net.sock.Send(fSocket.Socket,
      @PByteArray(fOutput)[fOutputPos], fOutputCount, MSG_NOSIGNAL);
    if sent > 0 then
    begin
      inc(fOutputPos, sent);
      dec(fOutputCount, sent);
      continue; // another immediate send() is harmless
    end;
    if sent = 0 then
    begin
      result := nrClosed;
      exit;
    end;
    result := NetLastError(NO_ERROR, @err);
    if result = nrOK then
      result := nrUnknownError;
    exit; // especially nrRetry: no WaitFor() loop here
  end;
  fOutputPos := 0;
end;

function TSChannelNetTls.SendRawAll(const ctx: ShortString;
  buf: PByte; len, timeout: integer): TNetResult;
var
  sent, err: integer;
  endtix: Int64;
begin
  result := nrInvalidParameter;
  if buf = nil then
    exit;
  endtix := 0;
  while len > 0 do
  begin
    CheckHandshakeDeadline;
    sent := mormot.net.sock.Send(fSocket.Socket, buf, len, MSG_NOSIGNAL);
    if sent > 0 then
    begin
      inc(buf, sent);
      dec(len, sent);
      continue;
    end;
    result := nrClosed;
    if sent = 0 then // graceful disconnection
      exit;
    result := NetLastError(NO_ERROR, @err);
    case result of
      nrRetry:
        WaitRawRetry(ctx, [neWrite, neError], endtix, timeout); // asynch socket
      nrClosed:
        exit;
    else
      raise ESChannel.CreateFmt('%s: %s %s', [ctx, _NR[result], WinErrorShort(err)]);
    end;
  end;
  result := nrOk;
end;

function TSChannelNetTls.RecvRaw(const ctx: ShortString;
  buf: PByte; len: integer; Async: boolean): integer;
var
  res: TNetResult;
  err: integer;
  endtix: Int64;
begin
  endtix := 0;
  repeat
    CheckHandshakeDeadline;
    result := mormot.net.sock.recv(fSocket.Socket, buf, len, 0);
    if result > 0 then
      exit;
    if result = 0 then
      raise ESChannel.CreateFmt('%s: connection closed', [ctx]);
    res := NetLastError(NO_ERROR, @err);
    if res <> nrRetry then
      raise ESChannel.CreateFmt('%s: %s %s', [ctx, _NR[res], WinErrorShort(err)]);
    if Async then
    begin
      result := 0; // would block, not EOF (which raises above)
      exit;
    end;
    WaitRawRetry(ctx, [neRead, neError], endtix, 5000); // synchronous caller
  until false;
end;

procedure TSChannelNetTls.FinalizeCredCtxt;
begin
  DeleteSecurityContext(@fCtxt); // should be called first
  if fCredAcquired then // clients own their per-connection credential instance
  begin
    FreeCredentialsHandle(@fCred);
    fCredAcquired := false;
  end;
  // Keep the certificate alive until after the credential is released
  // and also release it if AcquireCredentialsHandleW/handshake failed
  if fClientCertificate <> nil then
  begin
    CertFreeCertificateContext(fClientCertificate);
    fClientCertificate := nil;
  end;
  fServerContext := nil;
  fServerContextRef := nil;      // thread-safe shared sever-side credentials
  FillCharFast(fCtxt, SizeOf(fCtxt), 0);
  FillCharFast(fCred, SizeOf(fCred), 0);
end;

const
  // automatic adaptation of TSChannelNetTls.Receive/Send buffers size
  TLS_IN_MIN  = 4096;
  TLS_OUT_MIN = 2048;

procedure EnsureLength(var buf: RawByteString; need, min, max: PtrInt);
  {$ifdef HASINLINE} inline; {$endif}
var
  cap: PtrInt;
begin // reserve 25% more space up to max
  cap := length(buf);
  if need < cap then
    exit;
  need := MaxPtrInt(min, need + (need shr 2));
  if (max <> 0) and // max = 0 means no cap (void branch when inlined)
     (need > max) then
    if max <= cap then
      exit
    else
      need := max;
  SetLength(buf, need);
end;

type
  THandshakeBuf = record
    buf: array[0..4] of TSecBuffer;
    input, output: TSecBufferDesc;
  end;

procedure HandshakeBufInit(var buf: THandshakeBuf);
begin
  FillCharFast(buf, SizeOf(buf), 0);
  buf.input.ulVersion := SECBUFFER_VERSION;
  buf.input.cBuffers := 2;
  buf.input.pBuffers := @buf.buf[0];
  buf.buf[0].BufferType := SECBUFFER_TOKEN;
  buf.buf[1].BufferType := SECBUFFER_EMPTY;
  buf.output.ulVersion := SECBUFFER_VERSION;
  buf.output.cBuffers := 3;
  buf.output.pBuffers := @buf.buf[2];
  buf.buf[2].BufferType := SECBUFFER_TOKEN;
  buf.buf[3].BufferType := SECBUFFER_ALERT;
  buf.buf[4].BufferType := SECBUFFER_EMPTY;
end;

procedure HandshakeBufFree(var buf: THandshakeBuf);
var
  i: integer;
  b: PSecBuffer;
begin
  b := @buf.buf[2];
  for i := 2 to 4 do
  begin
    if b^.pvBuffer <> nil then
    begin
      FreeContextBuffer(b^.pvBuffer); // no exception here
      b^.pvBuffer := nil;
    end;
    inc(b);
  end;
end;

procedure TSChannelNetTls.ResetState(Socket: TNetSocket);
begin
  fSocket := Socket;
  fSessionClosed := false;
  fAcceptFirst := true;
  fAcceptState := tasReady;
  fHandshakeDeadline := 0;
  fHelloBuf := '';
  fHelloOffset := 0;
  fHelloUsed := 0;
  fHelloSize := 0;
  fSizeMaxRecord := 0;
  fCipherName := '';
  Finalize(fVerifiedClient);
  fInputCount := 0;
  fOutputPos := 0;
  fOutputCount := 0;
  fOutputPlainCount := 0;
  fDataPos := 0;
  fDataCount := 0;
  fSspiSafe.Init; // on Windows, just reset flags to 0
end;

procedure TSChannelNetTls.AfterConnection(Socket: TNetSocket;
  var Context: TNetTlsContext; const ServerAddress: RawUtf8);
var
  cred: TSChannelCred;
  b: THandshakeBuf;
  res, f: cardinal;
begin
  // reset output information
  ResetNetTlsContext(Context);
  // method called once to attach the socket from the client side
  ResetState(Socket);
  fServerAddressW := SynUnicode(ServerAddress);
  fAccept := false;
  // CertificateRaw is a borrowed PCCERT_CONTEXT (e.g. ICryptCertCng.WinContext):
  // we retain an independent reference for the entire SSPI credential lifetime
  if Context.CertificateRaw <> nil then
  begin
    fClientCertificate := CertDuplicateCertificateContext(Context.CertificateRaw);
    if fClientCertificate = nil then
      RaiseLastError('AfterConnection: CertDuplicateCertificateContext', ESChannel);
  end;
  // prepare execution context
  f := SCH_CRED_NO_DEFAULT_CREDS;
  if Context.IgnoreCertificateErrors then
    f := f or SCH_CRED_MANUAL_CRED_VALIDATION
  else
  begin
    f := f or SCH_CRED_REVOCATION_CHECK_CHAIN or
              SCH_CRED_IGNORE_REVOCATION_OFFLINE;
    if Context.IgnoreNoRevocationCheck then
      f := f or SCH_CRED_IGNORE_NO_REVOCATION_CHECK;
  end;
  // paCred is an array of PCCERT_CONTEXT, not the context itself
  if fClientCertificate = nil then
    CredInit(cred, Context, f, nil, nil)
  else
    CredInit(cred, Context, f, @fClientCertificate, nil);
  CheckOK('AfterConnection AcquireCredentialsHandleW',
    AcquireCredentialsHandleW(nil, UNISP_NAME, SECPKG_CRED_OUTBOUND,
      nil, @cred, nil, nil, @fCred, nil));
  fCredAcquired := true;
  fFlags := ISC_REQ_FLAGS;
  // initiate a ClientHello TLS message and a new fCtxt
  HandshakeBufInit(b);
  try
    res := InitializeSecurityContextW(
      @fCred, nil, pointer(fServerAddressW), fFlags, 0, 0,
      nil, 0, @fCtxt, @b.output, f, nil);
    res := CompleteHandshakeToken(
      'AfterConnection CompleteAuthToken', res, @b.output);
    if res <> SEC_I_CONTINUE_NEEDED then
      ESChannelRaiseError('InitializeSecurityContextW', res);
    if (b.buf[2].cbBuffer = 0) or // SECBUFFER_TOKEN
       (b.buf[2].pvBuffer = nil) then
      raise ESChannel.CreateFmt(
        'AfterConnection: void Hello answer for %s', [ServerAddress]);
    if SendRawAll('AfterConnection send',
         b.buf[2].pvBuffer, b.buf[2].cbBuffer, {timeoutms=}5000) <> nrOk then
      raise ESChannel.Create('AfterConnection: connection closed');
  finally
    HandshakeBufFree(b);
  end;
  // make initial TLS handshake and prepare for process
  HandshakeLoop;
  Context.CipherName := GetCipherName;
  if TlsCertInfo(fCtxt, fPeerInfo) then
  begin
    Context.PeerIssuer := fPeerInfo.IssuerName;
    Context.PeerSubject := fPeerInfo.SubjectName;
    Context.PeerCert := @fPeerInfo;
    if Context.WithPeerInfo and
       Assigned(WinCertInfoToText) then
      Context.PeerInfo := WinCertInfoToText(fPeerInfo);
  end;
end;

procedure TSChannelNetTls.AfterBind(Socket: TNetSocket;
  var Context: TNetTlsContext; const ServerAddress: RawUtf8);
begin
  Context.AcceptCert := nil;
  fServerAddressW := SynUnicode(ServerAddress);
  if Assigned(Context.OnSelectCredential) then
    exit; // the per-host credentials have already been prepared
  fServerContext := TSChannelServerContext.Create(Socket, Context);
  fServerContextRef := fServerContext; // initiate ref-counting lifetime
  // this TSChannelServerContext instance will be shared for all connections
  Context.AcceptCert := fServerContext;
end;

// collect the complete first handshake message across TLS records: the record
// and handshake lengths are independent, including for TLS 1.3 (legacy version):
// keep fInput/fInputCount unchanged for the first AcceptSecurityContext call
function TSChannelNetTls.ReadClientHello(Async: boolean): boolean;
const
  MAX_HELLO = 256 shl 10;
  MAX_WIRE = MAX_HELLO * 6 + 16384; // allow even one-byte record fragments
var
  hello: RawByteString;
  size, posi, limit, extEnd, namesEnd, typ, n: integer;
  seenSni: boolean;

  procedure Invalid;
  begin
    raise ESChannel.Create('Invalid TLS ClientHello');
  end;

  function Need(count: integer): boolean;
  var
    available, got: integer;
  begin
    result := false;
    if count > MAX_WIRE then
      Invalid;
    while fInputCount < count do
    begin
      CheckHandshakeDeadline;
      EnsureLength(fInput, fInputCount, TLS_IN_MIN, MAX_WIRE);
      available := length(fInput) - fInputCount;
      if available > MAX_WIRE - fInputCount then
        available := MAX_WIRE - fInputCount;
      got := RecvRaw('ClientHello', @PByteArray(fInput)[fInputCount],
        available, Async);
      if got = 0 then
        exit; // fInput and all completed records remain owned by this TLS
      inc(fInputCount, got);
    end;
    result := true;
  end;

  function Take(bytes: integer): integer;
  begin
    if bytes > limit - posi + 1 then
      Invalid;
    result := posi;
    inc(posi, bytes);
  end;

  function Number(bytes: integer): integer;
  var
    i, start: integer;
  begin
    result := 0;
    start := Take(bytes);
    for i := start to start + bytes - 1 do
      result := (result shl 8) or ord(hello[i]);
  end;

begin
  result := false;
  if fHelloSize = 0 then
    fHelloSize := MAX_HELLO;
  repeat
    if not Need(fHelloOffset + 5) then
      exit;
    // TLS 1.0..1.3 use the same handshake framing: TLS 1.3's outer record
    // version is deliberately a legacy version, not the negotiated version
    if (fInput[fHelloOffset + 1] <> #22) or
       (fInput[fHelloOffset + 2] <> #3) or
       not (fInput[fHelloOffset + 3] in [#1, #2, #3]) then
      Invalid;
    n := (ord(fInput[fHelloOffset + 4]) shl 8) +
          ord(fInput[fHelloOffset + 5]);
    if (n = 0) or
       (n > 16384) then
      Invalid;
    if not Need(fHelloOffset + 5 + n) then
      exit; // do not advance the record offset before its payload is present
    if fHelloUsed + n > MAX_HELLO + 16384 then
      Invalid;
    EnsureLength(fHelloBuf, fHelloUsed + n, TLS_IN_MIN, MAX_HELLO + 16384);
    MoveFast(fInput[fHelloOffset + 6], fHelloBuf[fHelloUsed + 1], n);
    inc(fHelloOffset, 5 + n);
    inc(fHelloUsed, n);
    if fHelloUsed >= 4 then
    begin
      if fHelloBuf[1] <> #1 then
        Invalid;
      fHelloSize := 4 + (ord(fHelloBuf[2]) shl 16) +
        (ord(fHelloBuf[3]) shl 8) + ord(fHelloBuf[4]);
      if fHelloSize > MAX_HELLO then
        Invalid;
    end;
  until fHelloUsed >= fHelloSize;
  hello := fHelloBuf;
  fHelloBuf := ''; // retain fInput for AcceptSecurityContext
  size := fHelloSize;
  // SslGetServerIdentity (Windows 8/Server 2012+) does not document how to
  // reassemble fragmented records. Use the same bounded parser on every OS
  posi := 5;
  limit := size;
  if Number(1) <> 3 then
    Invalid;
  Take(33); // legacy minor version and random
  n := Number(1);
  if n > 32 then
    Invalid;
  Take(n); // session id
  n := Number(2);
  if (n = 0) or
     odd(n) then
    Invalid;
  Take(n); // cipher suites
  n := Number(1);
  if n = 0 then
    Invalid;
  Take(n); // compression methods
  if posi > limit then
    Invalid; // missing SNI
  n := Number(2);
  if n <> limit - posi + 1 then
    Invalid;
  seenSni := false;
  while posi <= limit do
  begin
    typ := Number(2);
    n := Number(2);
    extEnd := posi + n - 1;
    if typ <> 0 then
    begin
      Take(n);
      continue;
    end;
    if seenSni or
       (extEnd > limit) then
      Invalid;
    seenSni := true;
    limit := extEnd;
    n := Number(2);
    namesEnd := posi + n - 1;
    if namesEnd <> limit then
      Invalid;
    while posi <= namesEnd do
    begin
      typ := Number(1);
      n := Number(2);
      if typ = 0 then
      begin
        if (fTlsServerName <> '') or
           (n = 0) or
           (n > 253) then
          Invalid;
        fTlsServerName := copy(hello, Take(n), n);
        if (length(fTlsServerName) <> StrLen(pointer(fTlsServerName))) or
           not IsDnsHostName(pointer(fTlsServerName)) then
          Invalid;
      end
      else
        Take(n);
    end;
    limit := size;
  end;
  if fTlsServerName = '' then
    Invalid;
  result := true;
end;

function TSChannelNetTls.GetAcceptState(Deadline: PInt64): TNetTlsAcceptState;
begin
  result := fAcceptState;
  if Deadline <> nil then
    if result in [tasWantRead, tasWantWrite] then
      Deadline^ := fHandshakeDeadline
    else
      Deadline^ := 0;
end;

function TSChannelNetTls.PrepareAccept(Async: boolean): boolean;
var
  ctx: TObject;
  bound: INetTls;
  onselect: TOnNetTlsSelectCredential;
begin
  result := false;
  onselect := fAcceptContext.OnSelectCredential;
  if Assigned(onselect) then
  begin
    if not ReadClientHello(Async) then
      exit;
    fTlsHostIndex := onselect(fTlsServerName, @fAcceptContext, bound);
    if (bound = nil) or
       (fTlsHostIndex <= 0) then
      raise ESChannel.Create('Unrecognized TLS server name');
  end;
  // pin the chosen credential before the callback's provider reference drops
  ctx := fAcceptContext.AcceptCert;
  if ctx = nil then
    raise ESChannel.Create('AfterAccept: missing AfterBind');
  fServerContext := ctx as TSChannelServerContext;
  fServerContextRef := fServerContext;
  ResetNetTlsContext(fAcceptContext);
  fFlags := ASC_REQ_FLAGS;
  if fAcceptContext.ClientCertificateAuthentication or
     fAcceptContext.ClientCertificateOptional then
    fFlags := fFlags or ASC_REQ_MUTUAL_AUTH;
  result := true;
end;

procedure TSChannelNetTls.FinishAccept(NeedCipher: boolean);
begin
  if NeedCipher or
     ((fFlags and ASC_REQ_MUTUAL_AUTH) <> 0) then
    fAcceptContext.CipherName := GetCipherName;
  if (fFlags and ASC_REQ_MUTUAL_AUTH) <> 0 then
  begin
    ValidateClientCertificate({callafter=}true);
    if fAcceptContext.ClientVerifyOnce then
      fFlags := fFlags and not ASC_REQ_MUTUAL_AUTH;
  end;
end;

procedure TSChannelNetTls.AfterAccept(Socket: TNetSocket;
  const BoundContext: TNetTlsContext; LastError, CipherName: PRawUtf8;
  Async: boolean; Deadline: Int64);
begin
  ResetState(Socket);
  fAccept := true;
  fTlsServerName := '';
  fTlsHostIndex := 0;
  fAcceptContext := BoundContext;
  if Deadline = 0 then
    Deadline := NetTlsAcceptDeadline(BoundContext.AcceptTimeoutMS);
  fHandshakeDeadline := Deadline;
  if Async then
  begin
    fAcceptState := tasWantRead;
    exit; // Receive/Send own all subsequent TLS work, not the caller's pointers
  end;
  try
    PrepareAccept(false);
    HandshakeLoop(fInputCount = 0); // submit ALL buffered wire bytes to SSPI
    FinishAccept(CipherName <> nil);
  finally
    fHandshakeDeadline := 0;
    if (LastError <> nil) and
       (fAcceptContext.LastError <> '') then
      LastError^ := fAcceptContext.LastError;
    if (CipherName <> nil) and
       (fAcceptContext.CipherName <> '') then
      CipherName^ := fAcceptContext.CipherName;
  end;
end;

function TSChannelNetTls.ContinueAccept: TNetResult;
begin
  // caller serializes access with fSspiSafe (and the async connection lock)
  result := nrOK;
  if fAcceptState = tasReady then
    exit;
  if fSessionClosed then
  begin
    result := nrFatalError;
    exit;
  end;
  try
    CheckHandshakeDeadline;
    if fServerContext = nil then
    begin
      if not PrepareAccept(true) then
      begin
        fAcceptState := tasWantRead;
        result := nrRetry;
        exit;
      end;
      StartHandshake(fInputCount = 0);
    end;
    result := ContinueHandshake(true);
    if result = nrOK then
    begin
      FinishAccept(false); // verify mTLS before any application data
      CheckHandshakeDeadline;
      fHandshakeDeadline := 0;
      fAcceptState := tasReady;
    end;
  except
    fSessionClosed := true;
    if GetTickCount64 >= fHandshakeDeadline then
      result := nrTimeout
    else
      result := nrFatalError;
  end;
end;

function TSChannelNetTls.GetServerName(var HostName: RawUtf8): integer;
begin
  HostName := fTlsServerName;
  result := fTlsHostIndex;
end;

function TSChannelNetTls.GetCipherName: RawUtf8;
begin
  if fCipherName = '' then
    fCipherName := TlsConnectionInfo(fCtxt);
  result := fCipherName;
end;

function TSChannelNetTls.GetRawTls: pointer;
begin
  result := @fCtxt; // return as PCtxtHandle
end;

function TSChannelNetTls.GetRawCert(SignHashName: PRawUtf8): RawByteString;
var
  oid: RawUtf8;
begin
  result := TlsCertRaw(fCtxt, @oid);
  if SignHashName <> nil then
    SignHashName^ := CertAlgoHash(oid);
end;

function TSChannelNetTls.GetRawLocal(SignHashName: PRawUtf8): RawByteString;
var
  oid: RawUtf8;
begin
  result := TlsCertRaw(fCtxt, @oid, {Local=}true);
  if SignHashName <> nil then
    SignHashName^ := CertAlgoHash(oid);
end;

procedure TSChannelNetTls.ValidateClientCertificate(CallAfter: boolean);
var
  cert: TNetTlsClientCertificate;
begin
  // a new validation round invalidates the previously exposed identity
  fVerifiedIdentitySafe.Lock;
  try
    Finalize(fVerifiedClient);
  finally
    fVerifiedIdentitySafe.UnLock;
  end;
  // callbacks must run outside the identity lock (they may inspect the peer)
  fServerContext.ValidateClientCertificate(fSocket, fAcceptContext, @fCtxt,
    CallAfter, cert);
  fVerifiedIdentitySafe.Lock;
  try
    fVerifiedClient := cert;
  finally
    fVerifiedIdentitySafe.UnLock;
  end;
end;

function TSChannelNetTls.VerifiedClientCertificate(Cert: PNetTlsClientCertificate): boolean;
begin
  // never mix metadata from different validation rounds
  fVerifiedIdentitySafe.Lock;
  try
    result := fVerifiedClient.Der <> '';
    if Cert <> nil then
      Cert^ := fVerifiedClient; // fast by-reference copy
  finally
    fVerifiedIdentitySafe.UnLock;
  end;
end;

function TSChannelNetTls.HandshakeStep(buf: PByteArray; var len: integer): cardinal;
var
  f: cardinal;
  b: THandshakeBuf;
  LInCtxPtr: PSecHandle;
begin
  HandshakeBufInit(b);
  try
    // initialize the proper security context
    b.buf[0].pvBuffer := buf; // SECBUFFER_TOKEN
    b.buf[0].cbBuffer := len;
    f := 0;
    if fAccept then // server side
    begin
      if fAcceptFirst then
        LInCtxPtr := nil
      else
        LInCtxPtr := @fCtxt;
      result := AcceptSecurityContext(@fServerContext.fCred, LInCtxPtr,
        @b.input, fFlags, 0, @fCtxt, @b.output, f, nil);
    end
    else // client side
      result := InitializeSecurityContextW(
        @fCred, @fCtxt, pointer(fServerAddressW), fFlags, 0, 0,
        @b.input, 0, @fCtxt, @b.output, f, nil);
    // SSPI may ask the caller to finalize the generated token
    result := CompleteHandshakeToken(
      'HandshakeStep CompleteAuthToken', result, @b.output);
    if fAccept and
       fAcceptFirst and
       ((result = SEC_E_OK) or
        (result = SEC_I_CONTINUE_NEEDED)) then
      fAcceptFirst := false;
    // leep an owned copy before releasing the SSPI token: even SEC_E_OK
    // may generate output: ContinueHandshake must flush it before completion
    if (b.buf[2].pvBuffer <> nil) and
       (b.buf[2].cbBuffer <> 0) then
    begin
      if (fOutputCount <> 0) or
         (fOutputPlainCount <> 0) then
        raise ESChannel.Create('HandshakeStep: pending TLS output');
      EnsureLength(fOutput, b.buf[2].cbBuffer, TLS_OUT_MIN, 0);
      MoveFast(b.buf[2].pvBuffer^, pointer(fOutput)^, b.buf[2].cbBuffer);
      fOutputPos := 0;
      fOutputCount := b.buf[2].cbBuffer;
    end;
  finally
    HandshakeBufFree(b);
  end;
  if (b.buf[1].BufferType = SECBUFFER_EXTRA) and
     (b.buf[1].cbBuffer <> 0) then
  begin
    // reuse pending bytes - avoid unexpected SEC_E_INVALID_TOKEN
    MoveFast(buf[cardinal(len) - b.buf[1].cbBuffer], buf[0], b.buf[1].cbBuffer);
    len := b.buf[1].cbBuffer;
  end
  else if result <> SEC_E_INCOMPLETE_MESSAGE then
    len := 0;
end;

procedure TSChannelNetTls.StartHandshake(NeedRecv: boolean);
begin
  // NeedRecv=false for SEC_I_RENEGOTIATE/post-handshake processing or
  // a ClientHello already reassembled for SNI
  fHandshakeStatus := SEC_I_CONTINUE_NEEDED;
  fHandshakeNeedRecv := NeedRecv;
end;

function TSChannelNetTls.ContinueHandshake(Async: boolean): TNetResult;
var
  got: integer;
  endtix: Int64;
begin
  repeat
    CheckHandshakeDeadline;
    // never call SSPI again until all of its previous token has been sent:
    // the status (including SEC_E_OK) and ciphertext survive any nrRetry
    if fOutputCount <> 0 then
    begin
      endtix := 0;
      repeat
        CheckHandshakeDeadline;
        result := SendOutput;
        if result = nrOK then
          break;
        if result <> nrRetry then
          raise ESChannel.CreateFmt('HandshakeStep send: %s', [_NR[result]]);
        if Async then
        begin
          fAcceptState := tasWantWrite;
          exit;
        end;
        WaitRawRetry('HandshakeStep send', [neWrite, neError], endtix, 5000);
      until false;
    end;
    case fHandshakeStatus of
      SEC_E_OK:
        break;
      SEC_I_CONTINUE_NEEDED, SEC_E_INCOMPLETE_MESSAGE:
        ; // fHandshakeNeedRecv was set by the previous step
      SEC_I_INCOMPLETE_CREDENTIALS:
        begin
          if fAccept or ((fFlags and ISC_REQ_USE_SUPPLIED_CREDS) <> 0) then
            CheckOK('HandshakeStep', fHandshakeStatus);
          if fClientCertificate <> nil then
            ESChannelRaiseError(
              'HandshakeLoop: explicit client certificate not accepted',
              fHandshakeStatus);
          fFlags := fFlags or ISC_REQ_USE_SUPPLIED_CREDS;
          fHandshakeNeedRecv := false;
        end;
    else
      CheckOK('HandshakeStep', fHandshakeStatus);
    end;
    if fHandshakeNeedRecv then
    begin
      EnsureLength(fInput, fInputCount, TLS_IN_MIN, 0);
      got := RecvRaw('recv', @PByteArray(fInput)[fInputCount],
        length(fInput) - fInputCount, Async);
      if got = 0 then
      begin
        fAcceptState := tasWantRead;
        result := nrRetry;
        exit;
      end;
      inc(fInputCount, got);
    end;
    fHandshakeStatus := HandshakeStep(pointer(fInput), fInputCount);
    case fHandshakeStatus of
      SEC_E_INCOMPLETE_MESSAGE:
        fHandshakeNeedRecv := true; // keep incomplete input bytes
      SEC_I_CONTINUE_NEEDED:
        fHandshakeNeedRecv := fInputCount = 0; // consume SECBUFFER_EXTRA first
    else
      fHandshakeNeedRecv := false;
    end;
  until false;
  CheckHandshakeDeadline;
  // SEC_E_OK is now fully flushed. fInputCount may contain application data
  fCipherName := '';
  CheckOK('QueryContextAttributesW',
    QueryContextAttributesW(
      @fCtxt, SECPKG_ATTR_STREAM_SIZES, @fSizes));
  fSizeMaxRecord := fSizes.cbHeader + fSizes.cbMaximumMessage +  fSizes.cbTrailer;
  if fSizeMaxRecord <= 0 then
    raise ESChannel.CreateFmt('Invalid TLS record size %d', [fSizeMaxRecord]);
  result := nrOK;
end;

procedure TSChannelNetTls.HandshakeLoop(NeedRecv: boolean);
begin
  StartHandshake(NeedRecv);
  // synchronous clients, server accepts and existing SEC_I_RENEGOTIATE all
  // use the same token/record engine, with waiting allowed only here
  ContinueHandshake(false);
end;

function TSChannelNetTls.CompleteHandshakeToken(const ctx: ShortString;
  res: cardinal; output: PSecBufferDesc): cardinal;
begin
  result := res;
  case res of
    SEC_I_COMPLETE_NEEDED:
      begin
        CheckOK(ctx, CompleteAuthToken(@fCtxt, output));
        result := SEC_E_OK;
      end;
    SEC_I_COMPLETE_AND_CONTINUE:
      begin
        CheckOK(ctx, CompleteAuthToken(@fCtxt, output));
        result := SEC_I_CONTINUE_NEEDED;
      end;
  end;
end;

procedure TSChannelNetTls.CleanShutdown;
var
  desc: TSecBufferDesc;
  buf: TSecBuffer;
  dt, f: cardinal;
begin
  try
    // flush pending EncryptMessage() pending buffer
    if fOutputCount <> 0 then
      if SendOutput <> nrOK then
        exit; // can't preserve TLS record ordering: just close the TCP socket
    // Generate the TLS close_notify alert
    desc.ulVersion := SECBUFFER_VERSION;
    desc.cBuffers := 1;
    desc.pBuffers := @buf;
    dt := SCHANNEL_SHUTDOWN;
    buf.cbBuffer := SizeOf(dt);
    buf.BufferType := SECBUFFER_TOKEN;
    buf.pvBuffer := @dt;
    if ApplyControlToken(@fCtxt, @desc) = SEC_E_OK then
    begin
      buf.cbBuffer := 0;
      buf.BufferType := SECBUFFER_TOKEN;
      buf.pvBuffer := nil;
      f := 0;
      if fAccept then
        AcceptSecurityContext(@fServerContext.fCred, @fCtxt, nil, fFlags, 0,
          @fCtxt, @desc, f, nil)
      else
        InitializeSecurityContextW(@fCred, @fCtxt,
          pointer(fServerAddressW), fFlags, 0, 0, nil, 0, @fCtxt, @desc, f, nil);
      // best effort: any generated token is worth sending even if
      // SChannel reports an informational/final shutdown status
      if buf.pvBuffer <> nil then
      try
        SendRawAll('shutdown', buf.pvBuffer, buf.cbBuffer, {timeoutms=}500);
      finally
        FreeContextBuffer(buf.pvBuffer);
      end;
      // no CheckOK(res): shutdown from a destructor is best effort
    end;
  except
    // absorb any failed close_notify
  end;
end;

destructor TSChannelNetTls.Destroy;
begin
  // never send close_notify on a partially negotiated security context
  if (fAcceptState = tasReady) and
     ({%H-}PtrInt(fSocket.Socket) > 0) then
    CleanShutdown;
  // finalize TLS context for this connection
  FinalizeCredCtxt;
  fSspiSafe.Done; // do nothing on Windows - for API clarity
  inherited Destroy;
end; // will finalize fServerContextRef field to decrement its RefCount

function TSChannelNetTls.ReceivePending: integer;
begin
  if fDataCount <> 0 then
    result := fDataCount
  else if fSessionClosed then
    result := -1
  else
  begin
    result := 0;
    // a handshake or DecryptMessage() may have left some SECBUFFER_EXTRA
    if (fAcceptState = tasReady) and
       (fInputCount >= 5) then
      // check for a complete TLS record before reporting pending input
      if fInputCount >= integer(5 + (ord(fInput[4]) shl 8) + ord(fInput[5])) then
        result := fInputCount;
  end;
end;

function TSChannelNetTls.Receive(Buffer: pointer; var Length: integer): TNetResult;
var
  desc: TSecBufferDesc;
  buf: array[0..3] of TSecBuffer;
  res: cardinal;
  read: integer;
  needrecv: boolean;

  function DecryptInput: cardinal;
  var
    qop: cardinal;
  begin
    buf[0].cbBuffer := fInputCount;
    buf[0].BufferType := SECBUFFER_DATA;
    buf[0].pvBuffer := pointer(fInput);
    buf[1].cbBuffer := 0;
    buf[1].BufferType := SECBUFFER_EMPTY;
    buf[1].pvBuffer := nil;
    buf[2].cbBuffer := 0;
    buf[2].BufferType := SECBUFFER_EMPTY;
    buf[2].pvBuffer := nil;
    buf[3].cbBuffer := 0;
    buf[3].BufferType := SECBUFFER_EMPTY;
    buf[3].pvBuffer := nil;
    fSspiSafe.Lock; // protect with concurrent Send() - paranoid
    result := DecryptMessage(@fCtxt, @desc, 0, qop);
    if result <> SEC_I_RENEGOTIATE then
      fSspiSafe.UnLock; // delayed unlock until handshake is done
  end;

  procedure ProcessBuffers;
  var
    i: integer;
    b: PSecBuffer;
  begin
    fInputCount := 0;
    b := @buf[1]; // buf[0] = SECBUFFER_DATA input
    for i := 1 to 3 do
    begin
      case b^.BufferType of
        SECBUFFER_DATA:
          begin
            EnsureLength(fData, fDataCount + integer(b^.cbBuffer), TLS_OUT_MIN, 0);
            MoveFast(b^.pvBuffer^, PByteArray(fData)[fDataCount], b^.cbBuffer);
            inc(fDataCount, b^.cbBuffer);
          end;
        SECBUFFER_EXTRA:
          begin
            MoveFast(b^.pvBuffer^, pointer(fInput)^, b^.cbBuffer);
            fInputCount := b^.cbBuffer;
          end;
      end;
      inc(b);
    end;
  end;

begin
  if fSessionClosed and
     (fDataCount = 0) then
  begin
    result := nrClosed;
    exit;
  end;
  if fAcceptState in [tasWantRead, tasWantWrite] then
  begin
    result := nrRetry;
    if fSspiSafe.TryLock then
    try
      result := ContinueAccept;
    finally
      fSspiSafe.UnLock;
    end;
    if result <> nrOK then
    begin
      Length := 0;
      exit;
    end;
  end;
  result := nrFatalError; // default to error on exit
  while fDataCount = 0 do
  try
    fDataPos := 0;
    desc.ulVersion := SECBUFFER_VERSION;
    desc.cBuffers := 4;
    desc.pBuffers := @buf[0];
    // There may already be encrypted input left by the handshake,
    // or SECBUFFER_EXTRA left by a previous DecryptMessage()
    needrecv := fInputCount = 0;
    repeat
      if needrecv then
      begin
        EnsureLength(fInput, fInputCount, TLS_IN_MIN, fSizeMaxRecord);
        read := recv(fSocket.Socket, @PByteArray(fInput)[fInputCount],
                  system.length(fInput) - fInputCount, 0);
        if read <= 0 then
        begin
          if read = 0 then
            result := nrClosed
          else
          begin
            result := NetLastError; // may be nrRetry for WSATRY_AGAIN
            if result = nrOK then
              result := nrUnknownError;
          end;
          exit;
        end;
        inc(fInputCount, read);
      end;
      res := DecryptInput;
      if res = SEC_E_INCOMPLETE_MESSAGE then
      begin
        if (buf[1].BufferType = SECBUFFER_MISSING) and
           (buf[1].cbBuffer <> 0) then
          EnsureLength(fInput, fSizeMaxRecord, TLS_IN_MIN, fSizeMaxRecord);
        needrecv := true;
      end
      else
        needrecv := false;
    until not needrecv;
    repeat
      case res of
        SEC_E_OK:
          // nominal case
          ProcessBuffers;
        SEC_E_INCOMPLETE_MESSAGE:
          // will call back Receive() again with new data from the socket
          break;
        SEC_I_RENEGOTIATE: // within fSspiSafe.Lock
          try
            // TLS 1.3 uses SEC_I_RENEGOTIATE for post-handshake messages
            ProcessBuffers;
            if fOutputCount <> 0 then
              // there is some pending output data from Send(): would require
              // more state logic for little gain so is not supported yet
              exit; // return nrFatalError
            HandshakeLoop({NeedRecv=}false);
            if fAccept and
               ((fFlags and ASC_REQ_MUTUAL_AUTH) <> 0) then
            begin
              ResetNetTlsContext(fAcceptContext); // new validation round
              fAcceptContext.CipherName := GetCipherName;
              ValidateClientCertificate({CallAfter=}false);
            end;
          finally
            fSspiSafe.UnLock; // Lock was done in DecryptInput
          end;
        SEC_I_CONTEXT_EXPIRED:
          begin
            fSessionClosed := true;
            ProcessBuffers;
            // close_notify terminated the TLS input stream
            fInputCount := 0;
            if fDataCount = 0 then
            begin
              Length := 0;
              result := nrClosed;
              exit;
            end;
            break;
          end;
      else
        ESChannelRaiseError('Receive: DecryptInput', res);
      end;
      if fInputCount = 0 then
        break;
      res := DecryptInput;
    until false;
  except
    // catch any socket/SChannel exception for the caller to shutdown the socket
    exit; // return nrFatalError
  end;
  read := fDataCount;
  if Length < read then
    read := Length;
  MoveFast(PByteArray(fData)[fDataPos], Buffer^, read);
  inc(fDataPos, read);
  dec(fDataCount, read);
  Length := read;
  result := nrOK;
end;

function TSChannelNetTls.Send(Buffer: pointer; var Length: integer): TNetResult;
var
  desc: TSecBufferDesc;
  buf: array[0..3] of TSecBuffer;
  plain, trailer, encrypted: integer;
begin
  plain := Length;
  Length := 0; // nothing consumed unless we explicitly return it below
  if fSessionClosed then
  begin
    result := nrClosed;
    exit;
  end;
  if plain <= 0 then
  begin
    result := nrOK;
    exit;
  end;
  if fSspiSafe.TryLock then // protect SEC_I_RENEGOTIATE in Recv() - paranoid
  try
    if fAcceptState in [tasWantRead, tasWantWrite] then
    begin
      result := ContinueAccept;
      if result <> nrOK then
        exit; // Length is still zero, no application bytes consumed
    end;
    // a previous call already encrypted this same plaintext record but could
    // not completely write its ciphertext: flush it before doing anything else
    if fOutputCount <> 0 then
    begin
      result := SendOutput;
      if result <> nrOK then
        exit; // nrRetry -> caller retries the same plaintext
      // the buffered TLS record is now completely on the socket
      Length := fOutputPlainCount;
      fOutputPlainCount := 0;
      exit;
    end;
    if plain > integer(fSizes.cbMaximumMessage) then
      plain := fSizes.cbMaximumMessage;
    encrypted := integer(fSizes.cbHeader) + plain + integer(fSizes.cbTrailer);
    EnsureLength(fOutput, encrypted, TLS_OUT_MIN, fSizeMaxRecord);
    MoveFast(Buffer^, PByteArray(fOutput)[fSizes.cbHeader], plain);
    desc.ulVersion := SECBUFFER_VERSION;
    desc.cBuffers := 4;
    desc.pBuffers := @buf[0];
    buf[0].cbBuffer := fSizes.cbHeader;
    buf[0].BufferType := SECBUFFER_STREAM_HEADER;
    buf[0].pvBuffer := pointer(fOutput);
    buf[1].cbBuffer := plain;
    buf[1].BufferType := SECBUFFER_DATA;
    buf[1].pvBuffer := @PByteArray(fOutput)[fSizes.cbHeader];
    trailer := integer(fSizes.cbHeader) + plain;
    buf[2].cbBuffer := fSizes.cbTrailer;
    buf[2].BufferType := SECBUFFER_STREAM_TRAILER;
    buf[2].pvBuffer := @PByteArray(fOutput)[trailer];
    buf[3].cbBuffer := 0;
    buf[3].BufferType := SECBUFFER_EMPTY;
    buf[3].pvBuffer := nil;
    result := nrFatalError;
    if EncryptMessage(@fCtxt, 0, @desc, 0) <> SEC_E_OK then
      exit;
    encrypted := buf[0].cbBuffer + buf[1].cbBuffer + buf[2].cbBuffer;
    fOutputPos := 0;
    fOutputCount := encrypted;
    fOutputPlainCount := plain;
    result := SendOutput; // nrOk means fOutputCount = 0
    if result <> nrOK then
      // on nrRetry (or error), Length = zero and fOutput keeps partial record
      exit;
    // ciphertext was completely accepted by the socket
    Length := fOutputPlainCount;
    fOutputPlainCount := 0;
  finally
    fSspiSafe.UnLock;
  end
  else
    result := nrRetry; // Recv() is handling SEC_I_RENEGOTIATE
end;

function TSChannelNetTls.ReleaseBuffers: PtrInt;
begin
  result := 0;
  if (fAcceptState <> tasReady) or
     (fInputCount <> 0) or
     (fDataCount <> 0) or
     (fOutputCount <> 0) or
     (fOutputPlainCount <> 0) then
    exit; // still some pending data in buffers
  result := length(fInput) + length(fData) + length(fOutput);
  fInput := '';
  fData := '';
  fOutput := '';
  fDataPos := 0;
  fOutputPos := 0;
end;

procedure TSChannelNetTls.SocketClosed;
begin
  fSocket := nil; // Destroy won't call CleanShutdown on a closed handle
end;


function GetExtensionFunc(sock: TSocket; const id: TGuid): pointer;
var
  ret: cardinal;
  res: pointer; // safer with an explicit local variable
begin
  if WSAIoctl(sock, SIO_GET_EXTENSION_FUNCTION_POINTER, @id, sizeof(id),
      @res, SizeOf(res), @ret, nil, nil) = 0 then
    result := res
  else
    result := nil;
end;

function NewSChannelNetTls: INetTls;
begin
  result := TSChannelNetTls.Create;
end;

function SChannelTestReceivePending(Tls: TObject): boolean;
var
  s: TSChannelNetTls;
  hdr: array[0..4] of byte;
  n: integer;
  partial: boolean;
begin
  result := false;
  if not (Tls is TSChannelNetTls) then
    exit;
  s := TSChannelNetTls(Tls);
  if (s.fAcceptState <> tasReady) or
     (s.fInputCount <> 0) or (s.fDataCount <> 0) then
    exit;
  // emulate SECBUFFER_EXTRA with the next genuine TLS application record
  if (s.fSocket.RecvAll(1000, @hdr[0], SizeOf(hdr)) <> nrOK) or
     (hdr[0] <> 23) then
    exit;
  n := (integer(hdr[3]) shl 8) + hdr[4];
  if n = 0 then
    exit;
  EnsureLength(s.fInput, n + 5, TLS_IN_MIN, 0);
  MoveFast(hdr, pointer(s.fInput)^, 5);
  if s.fSocket.RecvAll(1000, @PByteArray(s.fInput)[5], n) <> nrOK then
    exit;
  // test a partial header, partial payload, then the complete wire record
  s.fInputCount := 4;
  partial := s.ReceivePending = 0;
  s.fInputCount := n + 4;
  partial := (s.ReceivePending = 0) and partial;
  s.fInputCount := n + 5;
  result := (s.ReceivePending > 0) and partial;
end;

var
  WsaDataOnce: TWSADATA;

procedure InitializeUnit;
var
  sock: TSocket;
begin
  // the Windows Sockets API (WSA) needs explicit initialization
  WSAStartup($0202, WsaDataOnce);
  _fmt('%s.%d', [WsaDataOnce.szDescription, WsaDataOnce.wVersion], SocketAPIVersion);
  // get some low-level extended functions for IOCP
  IocpCancelIoEx := LibraryResolve(kernelHandle, 'CancelIoEx'); // Vista+
  sock := socket(AF_INET, SOCK_STREAM, IPPROTO_IP);
  acceptex := GetExtensionFunc(sock, WSAID_ACCEPTEX);
  getacceptexsockaddrs := GetExtensionFunc(sock, WSAID_GETACCEPTEXSOCKADDRS);
  connectex := GetExtensionFunc(sock, WSAID_CONNECTEX);
  //transmitfile := GetExtensionFunc(sock, WSAID_TRANSMITFILE);
  closesocket(sock);
  SChannelCaSafe.Init;
  // we can use SChannel for TLS support (including TLS 1.3 on Windows 11)
  NewNetTls := NewSChannelNetTls;
end;

procedure FinalizeUnit;
var
  i: integer;
begin
  // best effort if an application did not release all server credentials
  for i := 0 to high(SChannelCaLeases) do
  begin
    SChannelDeleteCertificateFromStore(SChannelCaLeases[i].Cert);
    mormot.core.os.security.CertCloseStore(SChannelCaLeases[i].Store, 0);
  end;
  SChannelCaLeases := nil;
  SChannelCaSafe.Done;
  // the Windows Sockets API (WSA) needs explicit finalization
  WSACleanup;
end;

