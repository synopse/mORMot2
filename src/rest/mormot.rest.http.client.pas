/// REpresentation State Tranfer (REST) HTTP Client
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.rest.http.client;

{
  *****************************************************************************

   Client-Side REST Process over HTTP/WebSockets
    - TRestHttpClientGeneric and TRestHttpClientRequest Parent Classes
    - TRestHttpClientSocket REST Client Class over Sockets
    - TRestHttpClientWebsockets REST Client Class over WebSockets
    - TRestHttpClientWinINet TRestHttpClientWinHttp Windows REST Client Classes
    - TRestHttpClientCurl REST Client Class over LibCurl
    - TRestHttpClientDelphiNet REST Client Class over Delphi System.Net.HttpClient
    - TRestHttpClient/TRestHttpClients Main Usable Classes

  *****************************************************************************
}

interface

{.$define NOHTTPCLIENTWEBSOCKETS}
{ if defined, TRestHttpClientWebSockets won't be declared
  - will avoid to link mormot.net.ws.* units }

{.$define VERBOSECLIENTLOG}
// if defined, TRestHttpClientSocket will log low-level THttpClientSocket info

{.$define CLIENTUSEWININET}
// force HTTP/1.1 RESTful JSON default mORMot Client class to use WinHttp
// - e.g. to try Windows built-in proxy settings
// - but is slower and less stable in some context (e.g. useHttpAsync) 


{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  variants,
  mormot.core.base,
  mormot.core.os,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.datetime,
  mormot.core.variants,
  mormot.core.data,
  mormot.core.rtti,
  mormot.crypt.core,
  mormot.core.zip,
  mormot.core.json,
  mormot.core.threads,
  mormot.core.perf,
  mormot.crypt.secure,
  mormot.core.log,
  mormot.core.interfaces,
  mormot.orm.base,
  mormot.orm.core,
  mormot.orm.rest,
  mormot.orm.client,
  mormot.soa.core,
  mormot.soa.client,
  mormot.db.core,
  mormot.rest.core,
  mormot.rest.client,
  mormot.net.sock,
  mormot.net.http,
  {$ifndef NOHTTPCLIENTWEBSOCKETS}
  mormot.net.ws.core,
  mormot.net.ws.client,
  {$endif NOHTTPCLIENTWEBSOCKETS}
  mormot.net.client;


{ ************ TRestHttpClientGeneric and TRestHttpClientRequest Parent Classes }

type
  ERestHttpClient = class(ERestException);

  /// available compression algorithms for transmission
  // - SynLZ is faster then Deflate, but not standard: use hcSynLZ for Delphi
  // clients, but hcDeflate for AJAX or any HTTP clients
  // - with hcSynLZ, the 440 KB JSON for TTestClientServerAccess._TRestHttpClient
  // is compressed into 106 KB with no speed penalty (it's even a bit faster)
  // whereas hcDeflate with its level set to 1 (fastest), is 25 % slower
  // - here hcDeflate will use in fact gzip content encoding, since deflate
  // is inconsistent between browsers: http://stackoverflow.com/a/9186091
  // - TRestHttpClientGeneric.Compression default property is [hcSynLZ]
  // - deprecated hcSynShaAes used SHA-256/AES-256-CFB to encrypt the content
  // (after SynLZ compression), but has been audited as weak so standard HTTPS
  // is to be used instead
  TRestHttpCompression = (
    hcSynLZ,
    hcDeflate
    {$ifndef PUREMORMOT2}
    , hcSynShaAes
    {$endif PUREMORMOT2}
    );

  /// set of available compressions schemes
  TRestHttpCompressions = set of TRestHttpCompression;

  /// abstract HTTP/1.1 RESTful JSON mORMot Client class
  // - this class, and other inherited classes defined in this unit, are
  // thread-safe, since each of their Uri() method is protected by a giant lock
  // - do NOT use this abstract class, but one of its fully implemented child
  TRestHttpClientGeneric = class(TRestClientUri)
  protected
    fKeepAliveMS: cardinal;
    fCompression: TRestHttpCompressions;
    fUriPrefix: RawUtf8;
    fCustomHeader: RawUtf8;
    /// connection parameters as set by Create()
    fServer, fPort: RawUtf8;
    fHttps: boolean;
    fExtendedOptions: THttpRequestExtendedOptions;
    procedure SetCompression(Value: TRestHttpCompressions);
    procedure SetKeepAliveMS(Value: cardinal);
    procedure SetRequestOptions(Value: THttpClientOptions);
    function InternalRequestOptions: THttpClientOptions; virtual;
    function CanRetryOnClientError(const Call: TRestUriParams): boolean; override;
    /// process low-level HTTP/1.1 request
    // - called by InternalUri(), therefore by Uri() public method
    // - returns 200,202,204 if OK, http status error otherwise in result.Lo
    // - returns Server-InternalState in result.Hi
    function InternalRequest(const url, method: RawUtf8;
      var Header, Data, DataType: RawUtf8): Int64Rec; virtual; abstract;
    /// method calling the RESTful server fServer via HTTP/1.1
    // - calls the InternalRequest() protected method
    procedure InternalUri(var Call: TRestUriParams); override;
  public
    /// connect to TRestHttpServer on aServer:aPort
    // - optional aProxyName may contain the name of the proxy server to use,
    // and aProxyByPass an optional semicolon delimited list of host names or
    // IP addresses, or both, that should not be routed through the proxy
    // - you can customize the default client timeouts by setting appropriate
    // ConnectTimeout, SendTimeout and ReceiveTimeout parameters (in ms) - if
    // you left the 0 default parameters, it would use global
    // HTTP_DEFAULT_CONNECTTIMEOUT, HTTP_DEFAULT_SENDTIMEOUT and
    // HTTP_DEFAULT_RECEIVETIMEOUT variable values
    // - TRestHttpClientSocket handles aServer='unix:/run/mormotapp.sock' on POSIX
    constructor Create(const aServer, aPort: RawUtf8; aModel: TOrmModel;
      aHttps: boolean = false; const aProxyName: RawUtf8 = '';
      const aProxyByPass: RawUtf8 = ''; aSendTimeout: cardinal = 0;
      aReceiveTimeout: cardinal = 0; aConnectTimeout: cardinal = 0);
       reintroduce; overload; virtual;
    /// connect to TRestHttpServer on aServer:aPort creating a void own model
    constructor CreateWithOwnModel(const aServer, aPort, aRoot: RawUtf8;
      aHttps: boolean = false; const aProxyName: RawUtf8 = '';
      const aProxyByPass: RawUtf8 = ''; aSendTimeout: cardinal = 0;
      aReceiveTimeout: cardinal = 0; aConnectTimeout: cardinal = 0);
    /// connect to TRestHttpServer via 'address:port/root' URI format
    // - if port is not specified, aDefaultPort is used
    // - if root is not specified, aModel.Root is used
    constructor Create(const aServer: TRestServerUriString; aModel: TOrmModel;
      aDefaultPort: integer; aHttps: boolean = false); reintroduce; overload;
    /// initialize REST server instance from a TSynConnectionDefinition
    constructor RegisteredClassCreateFrom(aModel: TOrmModel;
      aDefinition: TSynConnectionDefinition;
      aServerHandleAuthentication: boolean); override;
    /// connnect to a LogView HTTP Server for remote logging
    // - will associate the EchoCustom callback of the log class to this server
    // - the aLogClass.Family will manage this TRestHttpClientGeneric instance
    // life time, until application is closed or Family.EchoRemoteStop is called
    constructor CreateForRemoteLogging(const aServer: RawUtf8;
      aLogClass: TSynLogClass; aPort: integer = 8091;
      const aRoot: RawUtf8 = 'LogService');
    /// save the TRestHttpClientGeneric properties into a persistent storage object
    // - CreateFrom() will expect Definition.ServerName to store the URI as
    // 'server:port' or 'https://server:port', Definition.User/Password to store
    // the TRestClientUri.SetUser() information, and Definition.DatabaseName
    // to store the extended options as an URL-encoded string
    procedure DefinitionTo(Definition: TSynConnectionDefinition); override;

    /// returns 'Server:Port' current value
    function HostName: RawUtf8;
    /// low-level access to the HTTP request TLS options
    function TLS: PNetTlsContext;
    /// optional custom HTTP "User Agent:" header value
    property UserAgent: RawUtf8
      read fExtendedOptions.UserAgent write fExtendedOptions.UserAgent;
    /// allows to ignore untrusted TLS certificates
    // - similar to adding a security exception for a domain in the browser
    property IgnoreTlsCertificateErrors: boolean
      read fExtendedOptions.TLS.IgnoreCertificateErrors
      write fExtendedOptions.TLS.IgnoreCertificateErrors;
    {$ifndef PUREMORMOT2}
    property IgnoreSslCertificateErrors: boolean
      read fExtendedOptions.TLS.IgnoreCertificateErrors
      write fExtendedOptions.TLS.IgnoreCertificateErrors;
    {$endif PUREMORMOT2}
  published
    /// the Server IP address
    property Server: RawUtf8
      read fServer;
    /// optional URI prefix appended to the REST computed URI
    // - is set from the Server parameter to the Create constructor, e.g.
    // 'hostname/sub/proxy/uri/' will set Server='hostname' and UriPrefix=
    // 'sub/proxy/uri/' which will make 'sub/proxy/uri/root/table/1' call e.g.
    // - could be used e.g. when a reverse proxy is setup with no DNS sub-domain
    // but a per-URI redirection to the actual mormot server
    property UriPrefix: RawUtf8
      read fUriPrefix write fUriPrefix;
    /// optional header transmitted with each REST client request
    // - can be used e.g. to add "Authentication: Bearer xxxxxxxxxx" token
    // using AuthorizationBearer() from mormot.net.http.pas
    property CustomHeader: RawUtf8
      read fCustomHeader write fCustomHeader;
    /// the Server IP port
    property Port: RawUtf8
      read fPort;
    /// the time (in milliseconds) to keep the connection alive with the
    // TRestHttpServer
    // - default is 20000, i.e. 20 seconds
    property KeepAliveMS: cardinal
      read fKeepAliveMS write SetKeepAliveMS;
    /// the compression algorithms usable with this client
    // - equals [hcSynLZ] by default, since our SynLZ algorithm provides a good
    // compression, with very low CPU use on server side
    // - you may include hcDeflate, which will have a better compression ratio,
    // be recognized by all browsers and libraries, but would consume much
    // more CPU resources than hcSynLZ
    // - hcSynShaAes is weak and deprecated, so should not be used on production
    // - for fast and safe communication between stable mORMot nodes, consider
    // using TRestHttpClientWebSockets, leaving hcDeflate for AJAX or non mORMot
    // clients, and hcSynLZ if you expect to have mORMot client(s)
    property Compression: TRestHttpCompressions
      read fCompression write SetCompression;
    /// optional HTTP request execution policies, retained across reconnections
    // - [] preserves the legacy automatic transport retries
    // - the hcoNoRetry* options also restrict REST-level transport retries
    // - low-level request options are currently implemented by THttpClientSocket
    // - assigning this property recreates the connection on the next request
    property RequestOptions: THttpClientOptions
      read fExtendedOptions.RequestOptions write SetRequestOptions;
  end;

  TRestHttpClientGenericClass = class of TRestHttpClientGeneric;

  {$ifdef USEHTTPREQUEST}

  /// HTTP/1.1 RESTful JSON mORMot Client abstract class using either WinINet,
  // WinHttp or libcurl API
  // - do NOT use this abstract class, but one of its fully implemented children
  TRestHttpClientRequest = class(TRestHttpClientGeneric)
  protected
    fRequest: THttpRequest;
    fRequestClass: THttpRequestClass;
    /// call fWinAPI.Request()
    function InternalRequest(const url, method: RawUtf8;
      var Header, Data, DataType: RawUtf8): Int64Rec; override;
    /// overridden protected method to handle HTTP connection
    function InternalIsOpen: boolean; override;
    procedure InternalOpen; override;
    procedure InternalClose; override;
    /// set the fWinAPI class
    // - the overridden implementation should set the expected fWinAPIClass
    procedure InternalSetClass; virtual;
  public
    /// internal class instance used for the connection
    // - contains one TWinINet, TWinHttp, TCurlHttp or TDelphiNetHttp instance
    property Request: THttpRequest
      read fRequest;
    /// optional Authentication Scheme
    property AuthScheme: THttpRequestAuthentication
      read fExtendedOptions.Auth.Scheme
      write fExtendedOptions.Auth.Scheme;
    /// optional User Name for Authentication
    property AuthUserName: RawUtf8
      read fExtendedOptions.Auth.UserName
      write fExtendedOptions.Auth.UserName;
    /// optional Password for Authentication
    property AuthPassword: SpiUtf8
      read fExtendedOptions.Auth.Password
      write fExtendedOptions.Auth.Password;
  end;

  /// meta-class of TRestHttpClientRequest types
  TRestHttpClientRequestClass = class of TRestHttpClientRequest;

  {$endif USEHTTPREQUEST}


{ ************ TRestHttpClientSocket REST Client Class over Sockets }

  /// HTTP/1.1 RESTful JSON mORMot Client class using mormot.net.client socket
  // - can use regular HTTP/HTTPS connection, or Unix Domain Sockets supplying
  // aServer='unix:/run/mormotapp.sock' to is Create() constructor
  // - concurrent Uri() calls share a single connection and access it one at a
  // time: use one instance per thread for parallel requests
  TRestHttpClientSocket = class(TRestHttpClientGeneric)
  protected
    /// internal HTTP/1.1 compatible client
    fSocketClass: THttpClientSocketClass;
    /// either THttpClientSocket or THttpClientWebSockets
    fSocket: THttpClientSocket;
    /// call fSocket.Request()
    function InternalRequest(const url, method: RawUtf8;
      var Header, Data, DataType: RawUtf8): Int64Rec; override;
    /// overridden protected method to handle HTTP connection
    function InternalIsOpen: boolean; override;
    procedure InternalOpen; override;
    procedure InternalClose; override;
    function InternalRequestOptions: THttpClientOptions; override;
  published
    /// internal HTTP/1.1 compatible client
    // - exposes ConnectTimeout, SendTimeout and ReceiveTimeout properties
    // - call first IsOpen e.g. to initialize this Socket property before any
    // REST command like ClientSetUser(), e.g. to call Socket.AuthorizeBasic()
    // - use the REST client RequestOptions property for persistent settings
    property Socket: THttpClientSocket
      read fSocket;
  end;



{ ************ TRestHttpClientWebsockets REST Client Class over WebSockets }

{$ifndef NOHTTPCLIENTWEBSOCKETS}

  /// HTTP/1.1 RESTful JSON mORMot Client able to upgrade to WebSockets
  // - in addition to TRestHttpClientSocket, this client class is able
  // to upgrade its HTTP connection to the WebSockets protocol, so that the
  // server may be able to notify the client via a callback
  // - the internal Socket class will be in fact a THttpClientWebSockets
  // instance, as defined in the mormot.net.ws.client unit
  TRestHttpClientWebsockets = class(TRestHttpClientSocket)
  protected
    fOnWebSocketsUpgrade, fOnWebSocketsUpgraded: TOnClientNotify;
    fOnWebSocketsClosed: TNotifyEvent;
    fReconnectThread: TSynBackgroundThreadProcess;
    fWebSocketProcessSettings: TWebSocketProcessSettings;
    fWebSocketLoopDelay: integer;
    fUpgradeCount: integer;
    fRestoredCallbacks: integer;
    fCallbackSession: cardinal;
    fCallbackGeneration: integer;
    fCallbackConnectionID: THttpServerConnectionID;
    fWebSocketUp: boolean;
    fWebSocketAutoUpgradeParams: record
      AutoUpgrade: boolean;
      Ajax: boolean;
      BinaryOptions: TWebSocketProtocolBinaryOptions;
      Key: RawUtf8;
    end;
    fWebSocketsUrl, fWebSocketsBearer: RawUtf8;
    function GetUpgradeCount: integer;
    procedure WebSocketsClosed(Sender: TObject);
    procedure RestoreCallbacks(sockets: THttpClientWebSockets);
    procedure Reconnect(Sender: TSynBackgroundThreadProcess);
    function CallbackRequest(
      Ctxt: THttpServerRequestAbstract): cardinal; virtual;
    procedure InternalOpen; override;
    procedure InternalClose; override;
    function InternalIsOpen: boolean; override;
    function InternalRequest(const url, method: RawUtf8;
      var Header, Data, DataType: RawUtf8): Int64Rec; override;
  public
    /// connect to TRestHttpServer on aServer:aPort
    // - this overriden method will handle properly WebSockets settings
    constructor Create(const aServer, aPort: RawUtf8; aModel: TOrmModel;
      aHttps: boolean = false; const aProxyName: RawUtf8 = '';
      const aProxyByPass: RawUtf8 = ''; aSendTimeout: cardinal = 0;
      aReceiveTimeout: cardinal = 0; aConnectTimeout: cardinal = 0); override;
    /// stop any pending background reconnection before closing the session
    destructor Destroy; override;
    /// overriden method which will auto-upgrade the WebSockets if needed
    /// - first check if connected to the server, or try to (re)connect
    function IsOpen: boolean; override;
    /// upgrade the HTTP client connection to a specified WebSockets protocol
    // - the Model.Root URI will be used for upgrade, or WebSocketsUrl value
    // - if aWebSocketsAjax equals default FALSE, it will use 'synopsebinary'
    // i.e. TWebSocketProtocolBinaryprotocol, with AES-CFB 256 bits encryption
    // if the encryption key text is not '' and optional SynLZ compression
    // - if aWebSocketsAjax is TRUE, it will register the slower and less secure
    // 'synopsejson' mode, i.e. TWebSocketProtocolJson (to be used for AJAX
    // debugging/test purposes only) and aWebSocketsEncryptionKey /
    // aWebSocketsBinaryOptions parameters will be ignored
    // - once upgraded, the client would automatically re-upgrade any new
    // HTTP client link on automatic reconnection, so that use of this class
    // should be not tied to a particular TCP/IP socket - use OnWebsocketsUpgraded
    // event to initialize the connection and check RestoredCallbacks
    // - by default, reconnect in the background and try to restore callbacks
    // within the same authenticated session over WSS or encrypted synopsebin
    // - set Settings^.ClientAutoReconnect and/or ClientRestoreCallbacks to
    // false before the first upgrade to disable these features
    // - will return '' on success, or an error message on failure
    function WebSocketsUpgrade(const aWebSocketsEncryptionKey: RawUtf8;
      aWebSocketsAjax: boolean = false;
      aWebSocketsBinaryOptions: TWebSocketProtocolBinaryOptions =
        [pboSynLzCompress]; aRaiseExceptionOnFailure: ESynExceptionClass = nil): RawUtf8;
    /// connect using a specified WebSockets protocol
    // - this method would call WebSocketsUpgrade, then ServerTimestampSynchronize
    // - it therefore expects SetUser() to have been previously called
    function WebSocketsConnect(const aWebSocketsEncryptionKey: RawUtf8;
      aWebSocketsAjax: boolean = false;
      aWebSocketsBinaryOptions: TWebSocketProtocolBinaryOptions =
        [pboSynLzCompress]): RawUtf8;
    /// number of callbacks confirmed on this WebSocket at the last upgrade
    // - 0 if none, or -1 for an unconfirmed move (e.g. a 2.4 server),
    // a lost session or an unsecured transport
    // - available in OnWebSocketsUpgraded to register callbacks if needed
    property RestoredCallbacks: integer
      read fRestoredCallbacks;
    /// optional safe URI for WebSockets upgrade
    // - by default, WebSocketsUpgrade() uses Model.Root as URI
    // - token could be supplied here as URI parameter - e.g. '/root?token', as
    // retrieved from TRestHttpServer.WebSocketsUrl(), if rsoWebSocketsUpgradeSigned
    // option was set on the server
    property WebSocketsUrl: RawUtf8
      read fWebSocketsUrl write fWebSocketsUrl;
    /// optional safe HTTP authorization bearer for WebSockets upgrade for a given TRestServer
    // - token could be supplied here as hidden HTTP header, retrieved from
    // TRestHttpServer.WebSocketsBearer(), if rsoWebSocketsUpgradeSigned was
    // set on the server
    // - WebSocketsUpgrade() will still use Model.Root as URI
    property WebSocketsBearer: RawUtf8
      read fWebSocketsBearer write fWebSocketsBearer;
    /// internal HTTP/1.1 and WebSockets compatible client
    // - will call IsOpen to ensure the connection is actually established
    // - you could use its properties after upgrading the connection to WebSockets
    function WebSockets: THttpClientWebSockets;
    /// returns true if the connection is a running WebSockets
    // - may be false even if fSocket<>nil, e.g. when gracefully disconnected
    function WebSocketsConnected: boolean;
    /// will set the HTTP header as expected by THttpClientWebSockets.Request to
    // perform the Callback() query in wscNonBlockWithoutAnswer mode
    procedure CallbackModeSetHeader(Mode: TWebSocketProcessNotifyCallback;
      var Header: RawUtf8); override;
    /// used to handle an interface parameter as SOA callback
    function FakeCallbackRegister(Sender: TServiceFactory;
      const Method: TInterfaceMethod; const ParamInfo: TInterfaceMethodArgument;
      ParamValue: pointer): TRestClientCallbackID; override;
    /// used to finalize an interface parameter as SOA callback
    function FakeCallbackUnregister(Factory: TInterfaceFactory;
      FakeCallbackID: TRestClientCallbackID; Instance: pointer): boolean; override;
    /// this event will be executed just before the HTTP client will try to
    // upgrade to the expected WebSockets protocol
    // - supplied Sender parameter will be this TRestHttpClientWebsockets instance
    // - it may be the right time e.g. to set more context in the HTTP headers
    // if WebSocketsBearer is not enough
    property OnWebSocketsUpgrade: TOnClientNotify
      read fOnWebSocketsUpgrade write fOnWebSocketsUpgrade;
    /// this event will be executed just after the HTTP client has been
    // upgraded to the expected WebSockets protocol
    // - supplied Sender parameter will be this TRestHttpClientWebsockets instance
    // - it will be executed the first time, and also on each reconnection
    // occurring when the HTTP-TCP/IP link is re-created
    // - with ClientAutoReconnect, this handler may run on a background thread
    // - may use this client, but should not wait for another thread using it
    // - this event handler is the right place to setup link-driven connection,
    // e.g. SOA real-time callbacks registration (using Sender.Services)
    property OnWebSocketsUpgraded: TOnClientNotify
      read fOnWebSocketsUpgraded write fOnWebSocketsUpgraded;
    /// this event handler will be executed when the WebSocket link is destroyed
    // - may happen e.g. after graceful close from the server side, or
    // after DisconnectAfterInvalidHeartbeatCount is reached
    // - Sender is a TWebSocketProcessClientThread running the reader loop
    // - do not issue blocking requests or destroy this client from the reader
    property OnWebSocketsClosed: TNotifyEvent
      read fOnWebSocketsClosed write fOnWebSocketsClosed;
    /// customize the internal REST loop delay
    // - to be defined before WebSocketsUpdate/WebSocketsConnect
    // - will set TWebSocketProcessSettings.LoopDelay value at WebSocketsUpgrade
    // - will override LoopDelay from DefaultWebSocketProcessSettings
    property WebSocketLoopDelay: integer
      read fWebSocketLoopDelay write fWebSocketLoopDelay;
    /// allow to customize the WebSockets processing
    // - apply to all protocols on this client instance
    function Settings: PWebSocketProcessSettings;
      {$ifdef HASINLINE}inline;{$endif}
  published
    /// how many times the connection has been upgraded
    // - reconnections may occur on a weak link - see Settings^.ClientAutoUpgrade
    property UpgradeCount: integer
      read GetUpgradeCount;
  end;

{$endif NOHTTPCLIENTWEBSOCKETS}


{ ************ TRestHttpClientWinINet TRestHttpClientWinHttp Windows REST Client Classes }

{$ifdef USEWININET}

  /// HTTP/1.1 RESTful JSON mORMot Client class using WinINet API
  // - this class is 15/20 times slower than TRestHttpClient using
  // mormot.net.client socket on a local machine
  // - this class is able to connect via the secure HTTPS protocol
  // - it will retrieve by default the Internet Explorer proxy settings, and
  // display some error messages or authentification dialog on screen
  // - you can optionaly specify manual Proxy settings at constructor level
  // - by design, the WinINet API should not be used from a service
  // - is implemented by creating a TWinINet internal class instance
  TRestHttpClientWinINet = class(TRestHttpClientRequest)
  protected
    procedure InternalSetClass; override;
  end;

  /// HTTP/1.1 RESTful JSON Client class using WinHttp API
  // - has a common behavior as THttpClientSocket() but is sometimes faster over
  // a real network and is able to retrieve the current proxy settings
  // (if available) and handle secure HTTPS connection - so it seems to be used
  // in your client programs: TRestHttpClient will therefore map to this class
  // - WinHttp does not share directly any proxy settings with Internet Explorer.
  // The default WinHttp proxy configuration is set by either
  // proxycfg.exe on Windows XP and Windows Server 2003 or earlier, either
  // netsh.exe on Windows Vista and Windows Server 2008 or later; for instance,
  // you can run "proxycfg -u" or "netsh winhttp import proxy source=ie" to use
  // the current user's proxy settings for Internet Explorer (under 64 bit
  // Vista/Seven, to configure applications using the 32 bit WinHttp settings,
  // call netsh or proxycfg bits from %SystemRoot%\SysWOW64 folder explicitly)
  // - you can optionaly specify manual Proxy settings at constructor level
  // - by design, the WinHttp API can be used from a service or a server
  // - is implemented by creating a TWinHttp internal class instance
  TRestHttpClientWinHttp = class(TRestHttpClientRequest)
  protected
    procedure InternalSetClass; override;
  end;

{$endif USEWININET}


{ ************ TRestHttpClientCurl REST Client Class over LibCurl }

  {$ifdef USELIBCURL}
  /// HTTP/1.1 RESTful JSON Client class using libcurl
  // - will handle HTTP and HTTPS, if OpenSSL or similar libray is available
  TRestHttpClientCurl = class(TRestHttpClientRequest)
  protected
    procedure InternalSetClass; override;
  end;
  {$endif USELIBCURL}


{ ************ TRestHttpClientDelphiNet REST Client over Delphi HttpClient }

  {$ifdef USEDELPHINETHTTP}
  /// HTTP/1.1 RESTful JSON Client class using Delphi RTL System.Net.HttpClient
  // - will handle HTTP and HTTPS, using the proper Operating System TLS layer
  TRestHttpClientDelphiNet = class(TRestHttpClientRequest)
  protected
    procedure InternalSetClass; override;
  end;
  {$endif USEDELPHINETHTTP}


{ ************ TRestHttpClient/TRestHttpClients Main Usable Classes }

type
  {$ifndef OSWINDOWS}
    {$undef CLIENTUSEWININET}
  {$endif OSWINDOWS}
  
  {$ifdef CLIENTUSEWININET}

  /// force HTTP/1.1 RESTful JSON default mORMot Client class as WinHttp
  // - for support of Windows built-in proxy settings for instance
  TRestHttpClient = TRestHttpClientWinHttp;

  /// HTTP/HTTPS RESTful JSON default mORMot Client class is WinHttp on Windows
  TRestHttpsClient = TRestHttpClientWinHttp;

  {$else}

  /// HTTP/1.1 RESTful JSON default mORMot Client class using plain sockets API
  TRestHttpClient = TRestHttpClientSocket;

  {$ifdef USELIBCURL}
  /// HTTP/HTTPS RESTful JSON default mORMot Client class with libcurl
  TRestHttpsClient = TRestHttpClientCurl;   
  {$else}
  {$ifdef USEDELPHINETHTTP} { the socket layer has no TLS on those targets }
  /// HTTP/HTTPS RESTful JSON default mORMot Client class with Delphi System.Net
  TRestHttpsClient = TRestHttpClientDelphiNet;
  {$else}
  /// HTTP/HTTPS RESTful JSON default mORMot Client with our socket layer
  // - includes direct SChannel/OpenSSL TLS support on almost all platforms
  TRestHttpsClient = TRestHttpClientSocket;
  {$endif USEDELPHINETHTTP}
  {$endif USELIBCURL}

  {$endif CLIENTUSEWININET}

var
  /// a global hook variable, able to set WebSockets logging to full verbose
  // - checked by TRestHttpClientWebsockets.WebSocketsConnect()
  HttpClientFullWebSocketsLog: boolean;


// backward compatibility types redirections
{$ifndef PUREMORMOT2}

type
  TSqlRestHttpClientWinSock    = TRestHttpClientSocket;
  {$ifndef NOHTTPCLIENTWEBSOCKETS}
  TSqlRestHttpClientWebsockets = TRestHttpClientWebsockets;
  {$endif NOHTTPCLIENTWEBSOCKETS}
  {$ifdef USEWININET}
  TSqlRestHttpClientWinINet    = TRestHttpClientWinINet;
  TSqlRestHttpClientWinHttp    = TRestHttpClientWinHttp;
  {$endif USEWININET}
  {$ifdef USELIBCURL}
  TSqlRestHttpClientCurl       = TRestHttpClientCurl;
  {$endif USELIBCURL}

{$endif PUREMORMOT2}


implementation


{ ************ TRestHttpClientGeneric and TRestHttpClientRequest Parent Classes }

{ TRestHttpClientGeneric }

constructor TRestHttpClientGeneric.Create(const aServer, aPort: RawUtf8;
  aModel: TOrmModel; aHttps: boolean; const aProxyName, aProxyByPass: RawUtf8;
  aSendTimeout, aReceiveTimeout, aConnectTimeout: cardinal);
begin
  inherited Create(aModel);
  if IdemPChar(pointer(aServer), 'UNIX:/') then
    fServer := aServer
  else
    Split(aServer, '/', fServer, fUriPrefix);
  fPort := aPort;
  fHttps := aHttps;
  fKeepAliveMS := 20000; // 20 seconds connection keep alive by default
  fCompression := []; // may add hcSynLZ or hcDeflate for AJAX clients
  fExtendedOptions.ConnectTimeoutMS := aConnectTimeout;
  fExtendedOptions.SendTimeoutMS    := aSendTimeout;
  fExtendedOptions.ReceiveTimeoutMS := aReceiveTimeout;
  fExtendedOptions.ComputeTimeouts; // may use HTTP_DEFAULT_*TIMEOUT constants
  fExtendedOptions.Proxy := aProxyName;
  fExtendedOptions.ProxyByPass := aProxyByPass;
end;

constructor TRestHttpClientGeneric.CreateWithOwnModel(
  const aServer, aPort, aRoot: RawUtf8; aHttps: boolean;
  const aProxyName, aProxyByPass: RawUtf8; aSendTimeout: cardinal;
  aReceiveTimeout: cardinal; aConnectTimeout: cardinal);
var
  model: TOrmModel;
begin
  model := TOrmModel.Create([], aRoot);
  Create(aServer, aPort, model, aHttps, aProxyName, aProxyByPass,
    aSendTimeout, aReceiveTimeout, aConnectTimeout);
  model.Owner := self;
end;

constructor TRestHttpClientGeneric.CreateForRemoteLogging(const aServer: RawUtf8;
  aLogClass: TSynLogClass; aPort: integer; const aRoot: RawUtf8);
var
  aModel: TOrmModel;
begin
  if not Assigned(aLogClass) then
    ERestHttpClient.RaiseUtf8('%.CreateForRemoteLogging(LogClass=nil)', [self]);
  aModel := TOrmModel.Create([], aRoot);
  Create(aServer, UInt32ToUtf8(aPort), aModel, aPort = 443);
  aModel.Owner := self;
  ServerRemoteLogStart(aLogClass, true);
  fRemoteLogClass.Log(sllTrace,
    'Echoing to remote server http://%/%/RemoteLog:%', [aServer, aRoot, aPort]);
end;

procedure TRestHttpClientGeneric.DefinitionTo(
  Definition: TSynConnectionDefinition);
begin
  if Definition = nil then
    exit;
  inherited DefinitionTo(Definition); // save Kind + User/Password
  if fHttps then
    Definition.ServerName := 'https://';
  Definition.ServerName := FormatUtf8('%%:%',
    [Definition.ServerName, fServer, fPort]);
  Definition.DatabaseName := UrlEncode([
    'IgnoreTlsCertificateErrors', ord(fExtendedOptions.TLS.IgnoreCertificateErrors),
    'ConnectTimeout',             fExtendedOptions.ConnectTimeoutMS,
    'SendTimeout',                fExtendedOptions.SendTimeoutMS,
    'ReceiveTimeout',             fExtendedOptions.ReceiveTimeoutMS,
    'ProxyName',                  fExtendedOptions.Proxy,
    'ProxyByPass',                fExtendedOptions.ProxyByPass],
    [ueTrimLeadingQuestionMark]);
end;

constructor TRestHttpClientGeneric.RegisteredClassCreateFrom(aModel: TOrmModel;
  aDefinition: TSynConnectionDefinition; aServerHandleAuthentication: boolean);
var
  URI: TUri;
  P: PUtf8Char;
  n, v: RawUtf8;
begin
  URI.From(aDefinition.ServerName);
  Create(URI.Server, URI.Port, aModel, URI.Https);
  P := pointer(aDefinition.DataBaseName);
  while P <> nil do
  begin
    P := UrlDecodeNextNameValue(P, n, v);
    case FindPropName(['IgnoreTlsCertificateErrors', // 0
                       'IgnoreSslCertificateErrors', // 1
                       'ConnectTimeout',             // 2
                       'SendTimeout',                // 3
                       'ReceiveTimeout',             // 4
                       'ProxyName',                  // 5
                       'ProxyByPass'], n) of         // 6
      0, 1:
        fExtendedOptions.TLS.IgnoreCertificateErrors := GetBoolean(v);
      2:
        fExtendedOptions.ConnectTimeoutMS := GetCardinal(pointer(v));
      3:
        fExtendedOptions.SendTimeoutMS := GetCardinal(pointer(v));
      4:
        fExtendedOptions.ReceiveTimeoutMS := GetCardinal(pointer(v));
      5:
        fExtendedOptions.Proxy := v;
      6:
        fExtendedOptions.ProxyByPass := v;
    end;
  end;
  fExtendedOptions.ComputeTimeouts;
  inherited RegisteredClassCreateFrom(aModel, aDefinition, false); // call SetUser()
end;

constructor TRestHttpClientGeneric.Create(const aServer: TRestServerUriString;
  aModel: TOrmModel; aDefaultPort: integer; aHttps: boolean);
var
  uri: TRestServerUri;
begin
  uri.Uri := aServer;
  if uri.Root <> '' then
    aModel.Root := uri.Root;
  if (uri.Port = '') and
     (aDefaultPort <> 0) then
    uri.Port := Int32ToUtf8(aDefaultPort);
  Create(uri.Address, uri.Port, aModel, aHttps);
end;

procedure TRestHttpClientGeneric.InternalUri(var Call: TRestUriParams);
var
  Head, Content, ContentType: RawUtf8;
  P, PBeg, bak: PUtf8Char;
  mime: TMimeType;
  res: Int64Rec;
  log: ISynLog;
begin
  fLogClass.EnterLocal(log, 'InternalUri %', [Call.Method], self);
  if IsOpen then
  begin
    Head := Call.InHead;
    Content := Call.InBody;
    ContentType := JSON_CONTENT_TYPE_VAR; // consider JSON by default
    P := pointer(Head);
    if P <> nil then
      repeat
        PBeg := P;
        if IdemPChar(PBeg, 'CONTENT-TYPE:') then
        begin
          ContentType := GetNextLine(PBeg + 14, P); // retrieve customized type
          if P = nil then
            // last entry in header
            SetLength(Head, PBeg - pointer(Head))
          else
            system.delete(Head, PBeg - pointer(Head) + 1, P - PBeg);
          TrimSelf(Head);
          break;
        end;
        P := GotoNextLineSmall(P);
      until P^ = #0;
    if Content <> '' then
    begin
      mime := GetMimeContentTypeFromMemory(pointer(Content), length(Content));
      // a RawBlob holding a JSON file is not a JSON argument list
      if (mime <> mtUnknown) and
         ((mime <> mtJson) or
          not IdemPropNameU(ContentType, BINARY_CONTENT_TYPE)) then
        ContentType := MIME_TYPE[mime];
    end;
    if fUriPrefix <> '' then
      Call.Url := fUriPrefix + Call.Url;
    fSafe.Enter;
    try
      if IsOpen then // check again within lock
      begin
        if fCustomHeader <> '' then // may have been changed by OnConnected
          AppendLine(Head, [fCustomHeader]);
        res := InternalRequest(
          Call.Url, Call.Method, Head, Content, ContentType);
        Call.OutStatus := res.Lo;
        Call.OutInternalState := res.Hi;
        Call.OutHead := Head;
        Call.OutBody := Content;
      end
      else
        Call.OutStatus := HTTP_CLIENTERROR;
    finally
      fSafe.Leave;
    end;
  end
  else
    Call.OutStatus := HTTP_CLIENTERROR; // indicates no socket
  if log <> nil  then
  begin
    bak := PosCharU(call.Url, '?'); // use fast SSE2 asm on x86_64
    if bak <> nil then
      bak^ := #0;  // truncate URI before query parameters
    log.Log(sllClient, '% % status=% len=% state=%', [call.Method, call.Url,
      call.OutStatus, length(call.OutBody), call.OutInternalState], self);
    if bak <> nil then
      bak^ := '?';
  end;
end;

procedure TRestHttpClientGeneric.SetCompression(Value: TRestHttpCompressions);
begin
  fCompression := Value;
  SafeClose; // force re-create connection at next request
end;

procedure TRestHttpClientGeneric.SetKeepAliveMS(Value: cardinal);
begin
  fKeepAliveMS := Value;
  SafeClose; // force re-create connection at next request
end;

procedure TRestHttpClientGeneric.SetRequestOptions(Value: THttpClientOptions);
begin
  fExtendedOptions.RequestOptions := Value;
  SafeClose; // force re-create connection at next request
end;

function TRestHttpClientGeneric.InternalRequestOptions: THttpClientOptions;
begin
  result := fExtendedOptions.RequestOptions;
end;

function TRestHttpClientGeneric.CanRetryOnClientError(
  const Call: TRestUriParams): boolean;
var
  opt: THttpClientOptions;
begin
  opt := InternalRequestOptions;
  // HTTP_CLIENTERROR does not tell whether the request was already sent:
  // leave safe before-send retries to the transport layer
  result := not (hcoNoRetry in opt) and
            not (hcoNoRetryAfterSend in opt) and
            not ((hcoNoRetryNonIdempotent in opt) and
                 not IsIdempotent(Call.Method));
end;

function TRestHttpClientGeneric.HostName: RawUtf8;
begin
  if fServer <> '' then
    if fPort <> '' then
      Join([fServer, ':', fPort], result)
    else
      result := fServer
  else
    FastAssignNew(result);
end;

function TRestHttpClientGeneric.TLS: PNetTlsContext;
begin
  result := @fExtendedOptions.TLS;
end;


{ ************ TRestHttpClientSocket REST Client Class over Sockets }

{ TRestHttpClientSocket }

function TRestHttpClientSocket.InternalRequestOptions: THttpClientOptions;
begin
  result := inherited InternalRequestOptions;
  // also honor options set directly on the live Socket for this request
  if fSocket <> nil then
    result := result + fSocket.RequestOptions;
end;

function TRestHttpClientSocket.InternalIsOpen: boolean;
begin
  result := fSocket <> nil;
end;

procedure TRestHttpClientSocket.InternalOpen;
var
  uri: TUri;
  opt: THttpRequestExtendedOptions;
begin
  if fSocketClass = nil then
    fSocketClass := THttpClientSocket;
  uri.Clear;
  uri.Server := fServer;
  uri.Port := fPort;
  uri.Https := fHttps;
  opt := fExtendedOptions;
  if opt.Proxy = '' then
    opt.Proxy := 'none'; // backward compatible with old REST sockets code
  if opt.CreateTimeoutMS = 0 then
    opt.CreateTimeoutMS := opt.ReceiveTimeoutMS; // preserve legacy TimeOut
  fSocket := fSocketClass.OpenOptions(uri, opt);
  fExtendedOptions.TLS := opt.TLS; // copy back Peer information
  {$ifdef VERBOSECLIENTLOG}
  if LogClass <> nil then
    fSocket.OnLog := LogClass.DoLog; // verbose log
  {$endif VERBOSECLIENTLOG}
  // note that first registered algo will be the preferred one
  {$ifndef PUREMORMOT2}
  if hcSynShaAes in Compression then
    // global SHA-256 / AES-256-CFB encryption + SynLZ compression
    fSocket.RegisterCompress(CompressShaAes, {CompressMinSize=}0);
  {$endif PUREMORMOT2}
  if hcSynLz in Compression then
    // SynLZ is very fast and efficient, perfect for a Delphi Client
    fSocket.RegisterCompress(CompressSynLZ);
  if hcDeflate in Compression then
    // standard (slower) AJAX/HTTP gzip compression
    fSocket.RegisterCompress(CompressGZip);
end;

procedure TRestHttpClientSocket.InternalClose;
begin
  if fSocket = nil then
    exit;
  InternalLog('InternalClose: fSocket.Free', sllTrace);
  FreeAndNilSafe(fSocket);
end;

function TRestHttpClientSocket.InternalRequest(const url, method: RawUtf8;
  var Header, Data, DataType: RawUtf8): Int64Rec;
begin
  fLogFamily.Add.Log(sllTrace, 'InternalRequest % calling %(%).Request',
    [method, PClass(fSocket)^, pointer(fSocket)], self);
  result.Lo := fSocket.Request(
    url, method, KeepAliveMS, Header, RawByteString(Data), DataType);
  result.Hi := fSocket.Http.ServerInternalState;
  Header := fSocket.Http.Headers;
  Data := fSocket.Http.Content;
  fSocket.Http.Content := ''; // ensure RefCnt=1 to avoid body alloc+copy
end;


{$ifdef USEHTTPREQUEST}

{ TRestHttpClientRequest }

function TRestHttpClientRequest.InternalIsOpen: boolean;
begin
  result := fRequest <> nil;
end;

procedure TRestHttpClientRequest.InternalSetClass;
begin
  ERestHttpClient.RaiseUtf8('Abstract %: use inherited class', [self]);
end;

procedure TRestHttpClientRequest.InternalOpen;
var
  t: TUri;
begin
  InternalSetClass;
  if fRequestClass = nil then
    ERestHttpClient.RaiseUtf8('Unsupported %.InternalOpen', [self]);
  t.Clear;
  t.Server := fServer;
  t.Port := fPort;
  t.Https := fHttps;
  fRequest := fRequestClass.Create(t, @fExtendedOptions);
  // note that first registered algo will be the preferred one
  {$ifndef PUREMORMOT2}
  if hcSynShaAes in Compression then
    // global SHA-256 / AES-256-CFB encryption + SynLZ compression
    fRequest.RegisterCompress(CompressShaAes, 0); // CompressMinSize=0
  {$endif PUREMORMOT2}
  if hcSynLz in Compression then
    // SynLZ is very fast and efficient, perfect for a Delphi Client
    fRequest.RegisterCompress(CompressSynLZ);
  if hcDeflate in Compression then
    // standard (slower) AJAX/HTTP zip/deflate compression
    fRequest.RegisterCompress(CompressGZip);
end;

procedure TRestHttpClientRequest.InternalClose;
begin
  FreeAndNilSafe(fRequest);
end;

function TRestHttpClientRequest.InternalRequest(const url, method: RawUtf8;
  var Header, Data, DataType: RawUtf8): Int64Rec;
var
  OutHeader: RawUtf8;
  OutData: RawByteString;
begin
  if fRequest = nil then
    result.Lo := HTTP_CLIENTERROR // better than 501 NOT IMPLEMENTED
  else
  begin
    result.Lo := fRequest.Request(url, method, KeepAliveMS, Header,
      RawByteString(Data), DataType, OutHeader, OutData);
    result.Hi := GetCardinal(
      FindNameValue(pointer(OutHeader), 'SERVER-INTERNALSTATE:'));
    Header := OutHeader;
    Data := OutData;
  end;
end;

{$endif USEHTTPREQUEST}


{ ************ TRestHttpClientWebsockets REST Client Class over WebSockets }

{$ifndef NOHTTPCLIENTWEBSOCKETS}

{ TRestHttpClientWebsockets }

procedure TRestHttpClientWebsockets.InternalOpen;
begin
  if fSocketClass = nil then
    fSocketClass := THttpClientWebSockets;
  fWebSocketUp := false; // until AfterUpgrade
  inherited InternalOpen;
end;

procedure TRestHttpClientWebsockets.InternalClose;
begin
  fWebSocketUp := false; // before waiting for the reader/close notification
  inherited InternalClose;
end;

function TRestHttpClientWebsockets.InternalIsOpen: boolean;
begin
  // let IsOpen wait for any connection still pending in another thread
  result := inherited InternalIsOpen and
            (fWebSocketUp or
             (fConnectThreadID = TThreadID(0)) or
             (fConnectThreadID = GetCurrentThreadId));
end;

function TRestHttpClientWebsockets.InternalRequest(const url, method: RawUtf8;
  var Header, Data, DataType: RawUtf8): Int64Rec;
var
  generation: integer;
  session: cardinal;
begin
  if (fSocket is THttpClientWebSockets) and
     (THttpClientWebSockets(fSocket).WebSockets <> nil) then
  begin
    // fSafe is held here, unlike during SOA argument serialization
    if (fFakeCallbacks <> nil) and
       (fFakeCallbacks.RegistrationSnapshot(session, generation) <> 0) and
       (session = fSession.ID) and
       (generation <> fCallbackGeneration) then
    begin
      fCallbackGeneration := generation;
      fCallbackSession := session;
      fCallbackConnectionID :=
        THttpClientWebSockets(fSocket).WebSockets.ConnectionID;
    end;
    // carry this REST/SOA preference inside the request, not the WS handshake
    if fWebSocketProcessSettings.ClientRestoreCallbacks then
      AppendLine(Header, [REST_HEADER_RESTORE_CALLBACKS, ': 1']);
  end;
  result := inherited InternalRequest(url, method, Header, Data, DataType);
end;

function TRestHttpClientWebsockets.IsOpen: boolean;

  function ConnectAndUpgrade: boolean;
  var
    err: RawUtf8;
    bak: TThreadID;
  begin
    // serialize the whole process, including the events, as in Reconnect()
    fSafe.Enter;
    bak := fConnectThreadID; // <> 0 if nested, i.e. from one of the events
    fConnectThreadID := GetCurrentThreadId;
    try
      result := InternalIsOpen; // check again within lock
      if result then
        exit;
      result := inherited IsOpen; // connect and call OnConnected
      if not result then
        exit;
      with fWebSocketAutoUpgradeParams do
        err := WebSocketsUpgrade(Key, Ajax, BinaryOptions);
      if err = '' then
        exit;
      InternalClose; // the next request should not use it as plain HTTP
      if Assigned(fOnConnectionFailed) then
        fOnConnectionFailed(self, nil, nil);
      ERestHttpClient.RaiseUtf8(
        '%.InternalOpen: WebSocketsUpgrade failed - %', [self, err]);
    finally
      fConnectThreadID := bak;
      fSafe.Leave;
    end;
  end;

begin
  result := InternalIsOpen;
  if not result then
    if fWebSocketAutoUpgradeParams.AutoUpgrade or
       (fReconnectThread <> nil) then
      result := ConnectAndUpgrade
    else
      result := inherited IsOpen; // connect and call OnConnected
end;

function TRestHttpClientWebsockets.FakeCallbackRegister(Sender: TServiceFactory;
  const Method: TInterfaceMethod; const ParamInfo: TInterfaceMethodArgument;
  ParamValue: pointer): TRestClientCallbackID;
begin
  // register locally: Uri() will reconnect on the OnIdle worker if needed
  if not fSafeProcess then // WebSocketsUpgrade() has never succeeded
    EServiceException.RaiseUtf8('Missing %.WebSocketsUpgrade() call ' +
      'to enable interface parameter callbacks for %.%(%: %)',
      [self, Sender.InterfaceTypeInfo^.RawName, Method.Uri,
       ParamInfo.ParamName^, ParamInfo.ArgTypeName^]);
  if ParamValue = nil then
    result := 0
  else
    result := fFakeCallbacks.DoRegister(ParamValue,
      TInterfaceFactory.Get(ParamInfo.ArgRtti.Info));
end;

function TRestHttpClientWebsockets.FakeCallbackUnregister(
  Factory: TInterfaceFactory; FakeCallbackID: TRestClientCallbackID;
  Instance: pointer): boolean;
var
  body, head, resp: RawUtf8;
begin
  if (FakeCallbackID = 0) or
     not WebSocketsConnected then
  begin
    result := true; // nothing to notify
    exit;
  end;
  // do not touch the socket here: Uri() uses the request thread
  FormatUtf8('{"%":%}', [Factory.InterfaceRtti.Name, FakeCallbackID], body);
  CallbackModeSetHeader(wscNonBlockWithoutAnswer, head); // frames gathering + no wait
  result := CallBack(
    mPOST, 'CacheFlush/_callback_', body, resp, nil, 0, @head) = HTTP_SUCCESS;
end;

function TRestHttpClientWebsockets.CallbackRequest(
  Ctxt: THttpServerRequestAbstract): cardinal;
var
  params: TRestUriParams;
begin
  if (Ctxt = nil) or
     ((Ctxt.InContentType <> '') and
      not IsContentTypeJsonU(Ctxt.InContentType)) then
  begin
    result := HTTP_BADREQUEST;
    exit;
  end;
  params.Init(Ctxt.Url, Ctxt.Method, Ctxt.InHeaders, Ctxt.InContent);
  InternalNotificationMethodExecute(params);
  Ctxt.OutContent := params.OutBody;
  Ctxt.OutCustomHeaders := params.OutHead;
  Ctxt.OutContentType := params.OutBodyType;
  result := params.OutStatus;
end;

constructor TRestHttpClientWebsockets.Create(const aServer, aPort: RawUtf8;
  aModel: TOrmModel; aHttps: boolean; const aProxyName, aProxyByPass: RawUtf8;
  aSendTimeout, aReceiveTimeout, aConnectTimeout: cardinal);
begin
  inherited;
  fWebSocketProcessSettings.SetDefaults;
  // set REST convenient defaults to auto-restore any broken connection and its callbacks
  fWebSocketProcessSettings.ClientAutoReconnect := true;
  fWebSocketProcessSettings.ClientRestoreCallbacks := true;
end;

destructor TRestHttpClientWebsockets.Destroy;
begin
  if fReconnectThread <> nil then
  begin
    include(fInternalState, isDestroying);
    fReconnectThread.Terminate;
    fReconnectThread.WaitFor;
  end;
  try
    inherited Destroy; // wait for the last WebSocketsClosed notification
  finally
    fReconnectThread.Free;
  end;
end;

function TRestHttpClientWebsockets.GetUpgradeCount: integer;
begin
  result := integer(LockedSet32(PCardinal(@fUpgradeCount)^, 0, 0));
end;

procedure TRestHttpClientWebsockets.WebSocketsClosed(Sender: TObject);
begin
  fWebSocketUp := false;
  try
    if Assigned(fOnWebSocketsClosed) then
      fOnWebSocketsClosed(Sender);
  finally
    if (fReconnectThread <> nil) and
       not fReconnectThread.Terminated then
      fReconnectThread.ProcessEvent.SetEvent;
  end;
end;

procedure TRestHttpClientWebsockets.Reconnect(Sender: TSynBackgroundThreadProcess);
var
  waitms, maxwaitms: integer;
begin
  // The WebSocket reader cannot issue a blocking _replaceconn_ request.
  waitms := 0;
  repeat
    TWebSocketProcessClientThread.ReconnectDelay(waitms, maxwaitms);
    if Sender.SleepOrTerminated(waitms) then
      exit;
    fSafe.Enter;
    try
      if Sender.Terminated or
         WebSocketsConnected then // already reconnected on demand
        exit;
      InternalClose;
      try
        if IsOpen and
           WebSocketsConnected then
          exit;
      except
        on E: Exception do
          fLogClass.Add.Log(sllDebug, 'Reconnect: %', [E], self);
      end;
      InternalClose;
    finally
      fSafe.Leave;
    end;
  until Sender.Terminated;
end;

function TRestHttpClientWebsockets.Settings: PWebSocketProcessSettings;
begin
  if self = nil then
    result := nil
  else
    result := @fWebSocketProcessSettings;
end;

function TRestHttpClientWebsockets.WebSocketsConnected: boolean;
begin
  // never dereference a socket which another thread may be freeing
  result := (self <> nil) and fWebSocketUp;
end;

procedure TRestHttpClientWebsockets.CallbackModeSetHeader(
  Mode: TWebSocketProcessNotifyCallback; var Header: RawUtf8);
begin
  // see THttpClientWebSockets.Request
  case Mode of
    wscNonBlockWithoutAnswer: // frames gathering + no wait
      AppendLine(Header, ['Sec-WebSocket-REST: NonBlocking']);
    wscBlockWithoutAnswer:    // no wait
      AppendLine(Header, ['Sec-WebSocket-REST: WithoutAnswer']);
  end; // default wscBlockWithAnswer HTTP-like request needs no specific Header
end;

function TRestHttpClientWebsockets.WebSockets: THttpClientWebSockets;
begin
  if fSocket = nil then
    if not IsOpen then
    begin
      result := nil;
      exit;
    end;
  result := fSocket as THttpClientWebSockets;
  if not Assigned(result.OnCallbackRequestProcess) then
    result.OnCallbackRequestProcess := CallbackRequest;
  // maintain fWebSocketUp even without a background reconnect thread
  result.OnWebSocketsClosed := WebSocketsClosed;
  result.Settings^ := fWebSocketProcessSettings;
end;

procedure TRestHttpClientWebsockets.RestoreCallbacks(sockets: THttpClientWebSockets);
var
  current: THttpServerConnectionID;
  status, generation: integer;
  session: cardinal;
  body, response: RawUtf8;
  values: array[0..1] of TValuePUtf8Char;
begin
  fRestoredCallbacks := 0;
  if (fCallbackConnectionID = 0) or
     not fWebSocketProcessSettings.ClientRestoreCallbacks or
     (fSession.ID <= CONST_AUTHENTICATION_NOT_USED) or
     (fFakeCallbacks = nil) or
     (fFakeCallbacks.RegistrationSnapshot(session, generation) = 0) or
     (generation <> fCallbackGeneration) then
    exit;
  // keep the last confirmed ID if this connection drops during the move
  fRestoredCallbacks := -1;
  if (session <> fCallbackSession) or
     (fCallbackSession <> fSession.ID) or
     (not fHttps and
      not (hsrSecured in sockets.WebSockets.Protocol.ConnectionFlags)) then
    exit;
  current := sockets.WebSockets.ConnectionID;
  // the REST authentication and error handlers still apply to this request
  body := Int64ToUtf8(fCallbackConnectionID);
  status := CallBack(mPOST, 'CacheFlush/_replaceconn_', body, response);
  if (status = HTTP_UNAVAILABLE) and
     not Assigned(fOnError) and
     WebSocketsConnected and
     (InternalRequestOptions * [hcoNoRetry, hcoNoRetryAfterSend,
       hcoNoRetryNonIdempotent] = []) then
    // retry a refused move once on the same socket with the original ID
    status := CallBack(mPOST, 'CacheFlush/_replaceconn_', body, response);
  if (status <> HTTP_SUCCESS) or
     (response = '') or
     (sockets <> fSocket) then
    exit;
  // 2.4 returned a positive count even for callbacks left in the released state
  JsonDecode(response, ['n', 'conn'], @values);
  if (values[0].Text <> nil) and
     (values[1].Text <> nil) and
     (values[1].ToInt64 = current) then
  begin
    fRestoredCallbacks := values[0].ToInteger;
    fCallbackConnectionID := current;
  end;
end;

function TRestHttpClientWebsockets.WebSocketsUpgrade(
  const aWebSocketsEncryptionKey: RawUtf8; aWebSocketsAjax: boolean;
  aWebSocketsBinaryOptions: TWebSocketProtocolBinaryOptions;
  aRaiseExceptionOnFailure: ESynExceptionClass): RawUtf8;
var
  sockets: THttpClientWebSockets;

  procedure AfterUpgrade;
  begin
    with fWebSocketAutoUpgradeParams do
    begin
      AutoUpgrade := sockets.Settings^.ClientAutoUpgrade;
      Key := aWebSocketsEncryptionKey;
      BinaryOptions := aWebSocketsBinaryOptions;
      Ajax := aWebSocketsAjax;
    end;
    fSafeProcess := true;
    if sockets.Settings^.ClientAutoReconnect and
       (fReconnectThread = nil) then
      fReconnectThread := TSynBackgroundThreadProcess.Create(
        'WebSockets reconnect', Reconnect, 0);
    fWebSocketUp := true;
    if sockets.WebSockets.State <> wpsRun then
    begin
      // reader may have seen a close before the worker was created
      fWebSocketUp := false;
      result := 'WebSocket closed during upgrade';
      if fReconnectThread <> nil then
        fReconnectThread.ProcessEvent.SetEvent;
      exit;
    end;
    RestoreCallbacks(sockets);
    if (fSocket = nil) or
       (THttpClientWebSockets(fSocket).WebSockets = nil) or
       (THttpClientWebSockets(fSocket).WebSockets.State <> wpsRun) then
    begin
      fWebSocketUp := false;
      result := 'WebSocket closed during callback restoration';
      exit;
    end;
    if sockets <> fSocket then
      exit; // a nested retry already upgraded the replacement socket
    if Assigned(fOnWebSocketsUpgraded) then
      fOnWebSocketsUpgraded(self);
    InterlockedIncrement(fUpgradeCount);
  end;

var
  uri, bakhdr: RawUtf8;
  log: ISynLog;
begin
  fLogClass.EnterLocal(log, self, 'WebSocketsUpgrade');
  sockets := WebSockets; // call IsOpen if necessary
  if sockets = nil then
    result := 'Impossible to connect to the Server'
  else
  begin
    if fWebSocketLoopDelay > 0 then
      sockets.Settings^.LoopDelay := fWebSocketLoopDelay;
    if Assigned(fOnWebSocketsUpgrade) then
      fOnWebSocketsUpgrade(self); // e.g. to set a JWT in fCustomHeader
    uri := fWebSocketsUrl;
    if uri = '' then
      uri := fModel.Root;
    if fWebSocketsBearer <> '' then // supply the token just during the upgrade
    begin
      bakhdr := fCustomHeader;
      AppendLine(fCustomHeader, [AuthorizationBearer(fWebSocketsBearer)]);
    end;
    try
      result := sockets.WebSocketsUpgrade(uri, aWebSocketsEncryptionKey,
        aWebSocketsAjax, aWebSocketsBinaryOptions, nil, fCustomHeader);
    finally
      if fWebSocketsBearer <> '' then
        fCustomHeader := bakhdr; // restore
    end;
    if result = '' then
      AfterUpgrade;
  end;
  if result <> '' then
    fLogClass.Add.Log(sllWarning, '[%] error upgrading %', [result, fSocket], self)
  else if log <> nil then
    log.Log(sllHTTP, 'HTTP link upgraded to WebSockets using %',
      [fSocket], self);
  if (aRaiseExceptionOnFailure <> nil) and
     (result <> '') then
    aRaiseExceptionOnFailure.RaiseUtf8('%.WebSocketsUpgrade failed: [%]',
      [self, result]);
end;

function TRestHttpClientWebsockets.WebSocketsConnect(
  const aWebSocketsEncryptionKey: RawUtf8; aWebSocketsAjax: boolean;
  aWebSocketsBinaryOptions: TWebSocketProtocolBinaryOptions): RawUtf8;
begin
  if WebSockets = nil then
    result := 'WebSockets=nil'
  else
  begin
    if HttpClientFullWebSocketsLog then
      WebSockets.Settings.SetFullLog;
    result := WebSocketsUpgrade(
      aWebSocketsEncryptionKey, aWebSocketsAjax, aWebSocketsBinaryOptions);
    if result = '' then
      if not ServerTimestampSynchronize then
        result := 'ServerTimestampSynchronize';
  end;
  if result <> '' then
    ERestHttpClient.RaiseUtf8('%.WebSocketsConnect failed on %:%/% -> %',
      [self, Server, Port, Model.Root, result]);
end;

{$endif NOHTTPCLIENTWEBSOCKETS}



{ ************ TRestHttpClientWinINet TRestHttpClientWinHttp Windows REST Client Classes }

{$ifdef USEWININET}

{ TRestHttpClientWinINet }

procedure TRestHttpClientWinINet.InternalSetClass;
begin
  fRequestClass := TWinINet;
end;


{ TRestHttpClientWinHttp }

procedure TRestHttpClientWinHttp.InternalSetClass;
begin
  fRequestClass := TWinHttp;
end;

{$endif USEWININET}



{ ************ TRestHttpClientCurl REST Client Class over LibCurl }

{$ifdef USELIBCURL}

{ TRestHttpClientCurl}

procedure TRestHttpClientCurl.InternalSetClass;
begin
  fRequestClass := TCurlHttp;
end;

{$endif USELIBCURL}


{ ************ TRestHttpClientDelphiNet REST Client over Delphi HttpClient }

{$ifdef USEDELPHINETHTTP}

{ TRestHttpClientDelphiNet }

procedure TRestHttpClientDelphiNet.InternalSetClass;
begin
  fRequestClass := TDelphiNetHttp;
end;

{$endif USEDELPHINETHTTP}

initialization
  TRestHttpClientSocket.RegisterClassNameForDefinition;
  {$ifndef NOHTTPCLIENTWEBSOCKETS}
  TRestHttpClientWebsockets.RegisterClassNameForDefinition;
  {$endif NOHTTPCLIENTWEBSOCKETS}
  {$ifdef USEWININET}
  TRestHttpClientWinINet.RegisterClassNameForDefinition;
  TRestHttpClientWinHttp.RegisterClassNameForDefinition;
  {$endif USEWININET}
  {$ifdef USELIBCURL}
  TRestHttpClientCurl.RegisterClassNameForDefinition;
  {$endif USELIBCURL}
  {$ifdef USEDELPHINETHTTP}
  TRestHttpClientDelphiNet.RegisterClassNameForDefinition;
  {$endif USEDELPHINETHTTP}

end.

