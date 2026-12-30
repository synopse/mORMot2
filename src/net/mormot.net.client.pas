/// HTTP/HTTPS Client Classes
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.net.client;

{
  *****************************************************************************

   HTTP Client Classes
   - THttpMultiPartStream for multipart/formdata HTTP POST
   - THttpMultiPartDecoder Processing multipart/formdata Input
   - THttpClientSocket Implementing HTTP client over plain sockets
   - Additional Client Protocols Support
   - THttpRequest Abstract HTTP client class
   - TWinHttp TWinINet TCurlHttp TDelphiNetHttp classes
   - IHttpClient / TSimpleHttpClient Wrappers
   - TJsonClient JSON requests over HTTP
   - Cached HTTP Connection to a Remote Server
   - Send Email using the SMTP Protocol
   - DNS Resolution Cache for mormot.net.sock NewSocket()

  *****************************************************************************

}

interface

{$I ..\mormot.defines.inc}

uses
  sysutils,
  classes,
  {$ifdef USEDELPHINETHTTP} // as set in mormot.defines.inc
  System.Net.URLClient,     // first, so that mORMot's TUri takes precedence
  System.Net.HttpClient,
  {$endif USEDELPHINETHTTP}
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.data,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.core.json, // TSynDictionary for THttpRequestCached
  mormot.core.variants,
  mormot.net.sock,
  mormot.net.http,
  {$ifdef USEWININET}  // as set in mormot.defines.inc
  wininet,
  mormot.lib.winhttp,
  {$ifdef FORCE_OPENSSL}
  mormot.lib.openssl11, // ensure bypass SChannel for a given project
  {$endif FORCE_OPENSSL}
  {$endif USEWININET}
  {$ifdef USELIBCURL}  // as set in mormot.defines.inc
  mormot.lib.curl,
  {$endif USELIBCURL}
  {$ifndef NOKERBEROSCLIENT}
  mormot.lib.sspi,   // void unit on POSIX
  mormot.lib.gssapi, // void unit on Windows
  {$endif NOKERBEROSCLIENT}
  mormot.crypt.core,
  mormot.crypt.secure;


{ ******************** THttpMultiPartStream for multipart/formdata HTTP POST }

type
  /// low-level section information as stored by THttpMultiPartStream
  THttpMultiPartStreamSection =  record
    Name: RawUtf8;
    FileName: RawUtf8;
    Content: RawByteString;
    ContentType: RawUtf8;
    ContentFile: TFileName;
  end;
  PHttpMultiPartStreamSection = ^THttpMultiPartStreamSection;
  THttpMultiPartStreamSections = array of THttpMultiPartStreamSection;

  /// a TStream descendant implementing client multipart/formdata HTTP POST
  // - AddContent/AddFileContent/AddFile will append name/contents sections
  // to this instance, then after Flush, send Read() data via TCP to include the
  // proper multipart formatting as defined by RFC 2488 / RFC 1341
  // - AddFile() won't load the file content into memory so it is more
  // efficient than MultiPartFormDataEncode() from mormot.core.buffers
  // - THttpClientSocket.Post() will call Flush and rewind the stream itself,
  // so the very same instance can be sent several times, e.g. on retry
  THttpMultiPartStream = class(TNestedStreamReader)
  protected
    fSections: THttpMultiPartStreamSections;
    fBounds: TRawUtf8DynArray;
    fBound: RawUtf8;
    fMultipartContentType: RawUtf8;
    fFilesCount: integer;
    fRfc2388NestedFiles: boolean;
    fFlushed: boolean;
    function Add(const name, content, contenttype,
      filename, encoding: RawUtf8): PHttpMultiPartStreamSection;
  public
    /// append a content section from a binary/text buffer
    // - warning: should be called before AddFile/AddFileContent
    procedure AddContent(const name: RawUtf8; const content: RawByteString;
      const contenttype: RawUtf8 = ''; const encoding: RawUtf8 = '');
    /// append a file upload section from a binary/text buffer
    // - warning: should be called after AddContent
    procedure AddFileContent(const name, filename: RawUtf8;
      const content: RawByteString; const contenttype: RawUtf8 = '';
      const encoding: RawUtf8 = '');
    /// append a file upload section from a local file
    // - the supplied file won't be loaded into memory, but created as an
    // internal TFileStreamEx to be retrieved by successive Read() calls
    // - warning: should be called after AddContent
    procedure AddFile(const name: RawUtf8; const filename: TFileName;
      const contenttype: RawUtf8 = '');
    /// call this method before any Read() call to sent data to HTTP server
    // - it is called also when Seek(0, soBeginning) is called
    // - the closing boundaries are appended once, so it is safe to call this
    // method several times, e.g. on every THttpClientSocket.Post() retry
    // - no Add*() method should be called after Flush
    procedure Flush; override;
    /// the content-type header value for this multipart content
    // - equals '' if no section has been added
    // - includes a random boundary field
    property MultipartContentType: RawUtf8
      read fMultipartContentType;
    /// will force the deprecated nested "multipart/mixed" format
    property Rfc2388NestedFiles: boolean
      read fRfc2388NestedFiles write fRfc2388NestedFiles;
    /// high-level sections parameters as provided to Add* methods
    // - can be used e.g. by libcurl which makes its own encoding
    property Sections: THttpMultiPartStreamSections
      read fSections;
    /// how many AddFile/AddFileContent have been appended
    property FilesCount: integer
      read fFilesCount;
  end;


{ ******************** THttpMultiPartDecoder Processing multipart/formdata Input }

type
  /// exception class raised by THttpMultiPartDecoder
  EHttpMultiPart = class(ESynException);

  THttpMultiPartDecoder = class;

  /// TStream to retrieve the current THttpMultiPartDecoder section content
  // - as returned by THttpMultiPartDecoder.Current.Content
  // - Read() will return 0 at the end of the current section: the data is
  // decoded incrementally from the input stream, so Seek() is not supported,
  // and the section size is not known in advance - Size does not return the
  // section length, but the number of bytes read so far
  // - warning: as a consequence, don't use Delphi's TStream.CopyFrom(src, 0)
  // which would read Size (i.e. 0) and silently copy nothing: consume this
  // stream with StreamCopyUntilEnd() or an explicit Read() loop instead
  // - Read() will raise EHttpMultiPart on malformed or truncated input, so
  // that a partially received file section is never mistaken for a complete
  // one - see also THttpMultiPartDecoder.Close for final validation
  // - this instance is owned and reused by its THttpMultiPartDecoder: it is
  // valid only until the next NextPart call, and should not outlive it
  THttpMultiPartDecoderStream = class(TStreamWithNoSeek)
  protected
    fOwner: THttpMultiPartDecoder;
    procedure Rewind; // reset Position/Size before a new section
      {$ifdef HASINLINE}inline;{$endif}
  public
    /// read up to Count bytes of the current section content
    // - returns 0 once the section has been fully consumed
    // - raise EHttpMultiPart on malformed or truncated multipart input
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

  /// decoded information about one multipart/formdata section, as made
  // available by THttpMultiPartDecoder.NextPart in Current
  // - maps the TMultiPart fields from mormot.core.buffers, but with a
  // Content stream to be consumed incrementally, not an in-memory buffer
  THttpMultiPartDecoderSection = record
    /// the "name" parameter of this section
    Name: RawUtf8;
    /// the "filename" parameter of this section, '' for a plain form field
    // - warning: this value comes straight from untrusted client input -
    // never use it directly to build a local file name without strict
    // sanitization (e.g. reject path delimiters, reserved names and '..')
    FileName: RawUtf8;
    /// the Content-Type header of this section
    ContentType: RawUtf8;
    /// the Content-Transfer-Encoding header of this section
    // - is only reported, and never applied: Content below always returns the
    // raw section bytes, so it is up to the caller to e.g. call Base64ToBin()
    // on a 'base64' encoded section - as MultiPartFormDataAddFile() generates
    Encoding: RawUtf8;
    /// incremental access to this section content
    // - read it until Read() returns 0, before the next NextPart call - any
    // unread content will be drained and discarded by the next NextPart
    // - use StreamCopyUntilEnd() or a Read() loop, not TStream.CopyFrom(x, 0)
    Content: TStream;
  end;

  /// the internal processing state of THttpMultiPartDecoder
  THttpMultiPartDecoderState = (
    mpdsPreamble,
    mpdsHeaders,
    mpdsContent,
    mpdsFinished,
    mpdsError);

  /// server-side incremental decoder of multipart/formdata content
  // - decoding counterpart of the client-side THttpMultiPartStream encoder,
  // e.g. to implement server-side handling of huge file uploads - see
  // https://github.com/synopse/mORMot2/issues/292
  // - input is any TStream, e.g. a spooled temporary file, or a TPipeStream
  // filled from the incoming HTTP request body: the source Read() should
  // block until some data is available, and return 0 only once the whole
  // body has been supplied, since a first Read()=0 is taken as a definitive
  // end of input - so don't supply a TPipeStream with a read timeout or the
  // psoReadNonBlocking option, which both may return 0 while still active
  // - this class is not thread-safe: a single consumer should drive NextPart
  // and the Current.Content stream, e.g. from one request processing thread
  // - mimics the pull API of the Go mime/multipart.Reader type: repeatedly
  // call NextPart, consume the Current.Content stream (e.g. into one target
  // file per section), then eventually call Close to check the final boundary
  // - a single small work buffer is used, so content of any size can be
  // processed (e.g. much bigger than 2GB), with no memory allocation while
  // decoding the section content itself
  THttpMultiPartDecoder = class
  protected
    fSource: TStream;
    fState: THttpMultiPartDecoderState;
    fSourceEof: boolean;
    fCurrent: THttpMultiPartDecoderSection;
    fDelimiter: RawUtf8;    // #13#10'--' + boundary
    fBuffer: RawByteString; // sliding window over fSource content
    fBufPos, fBufLen: PtrInt;
    fScanned: PtrInt;        // ReadLine watermark to avoid re-scanning
    fContentPending: PtrInt; // known section content bytes not yet consumed
    function Refill: boolean;
    function EnsureBytes(Count: PtrInt): boolean;
    function FindDelimiter(MaxLen: PtrInt; out SafeLen: PtrInt): PtrInt;
    function CheckTail(Offset: PtrInt; out Consumed: PtrInt;
      out Final: boolean): integer;
    function SkipPreamble: boolean;
    function ReadLine(out Line: RawUtf8): boolean;
    function ParseHeaders: boolean;
    function PartRead(var Dest; Count: PtrInt): PtrInt;
    procedure DrainPart;
  public
    /// initialize the decoder over a given input stream and boundary
    // - aBoundary is the raw boundary value, as extracted from the
    // 'multipart/form-data; boundary=xxx' header - see also
    // CreateFromContentType and MultiPartFormDataBoundary()
    // - raise EHttpMultiPart if aBoundary is void or unreasonably long
    // (RFC 2046 limits boundaries to 70 characters)
    // - aSource ownership stays with the caller: it is not freed by Destroy,
    // and should remain available during the whole decoding loop
    constructor Create(aSource: TStream; const aBoundary: RawUtf8;
      aBufferSize: PtrInt = 65536); reintroduce;
    /// initialize the decoder from a full Content-Type header value
    // - raise EHttpMultiPart if aContentType has no valid boundary parameter
    constructor CreateFromContentType(aSource: TStream;
      const aContentType: RawUtf8; aBufferSize: PtrInt = 65536;
      aContext: PUtf8Char = nil);
    /// finalize this decoder instance
    destructor Destroy; override;
    /// move to the next section of the multipart content
    // - returns true if a new section is available in Current - then caller
    // should consume Current.Content until Read() returns 0
    // - any unread content of the previous section is drained and discarded
    // - returns false at the end of the multipart content, or on malformed
    // input (check State = mpdsFinished for graceful termination)
    function NextPart: boolean;
    /// can be called after the NextPart loop to validate the input
    // - drain any pending section, then returns true if the multipart
    // content did properly end with a final --boundary-- delimiter
    // - a caller should trust the received sections only after this method
    // returned true, e.g. before moving uploaded files to their final place
    // - any epilogue after the final delimiter is not read from the source:
    // with a piped input, the caller should drain or close it afterwards
    function Close: boolean;
    /// the current section information, as decoded by NextPart
    // - note: reading this property copies the whole record - the Name /
    // FileName / ContentType / Encoding / Content properties below give
    // direct access to the individual fields with no copy
    property Current: THttpMultiPartDecoderSection
      read fCurrent;
    /// the "name" parameter of the current section, as decoded by NextPart
    property Name: RawUtf8
      read fCurrent.Name;
    /// the "filename" parameter of the current section - '' for plain fields
    // - this value comes straight from the client, so should be considered
    // untrusted user input, exactly as Current.FileName
    property FileName: RawUtf8
      read fCurrent.FileName;
    /// the Content-Type header value of the current section
    property ContentType: RawUtf8
      read fCurrent.ContentType;
    /// the Content-Transfer-Encoding header value of the current section
    // - only reported, never applied - see Current.Encoding for details
    property Encoding: RawUtf8
      read fCurrent.Encoding;
    /// the raw content of the current section, to be read until 0 is returned
    property Content: TStream
      read fCurrent.Content;
    /// the internal decoding state machine position
    property State: THttpMultiPartDecoderState
      read fState;
  end;

/// extract the boundary=xxx parameter of a multipart/formdata content type
// - parameter name matching is case-insensitive and anchored, as RFC 2045;
// quoted values are unquoted, rejecting an unbalanced trailing quote
// - returns false if MimeType has no valid boundary= parameter
function MultiPartFormDataBoundary(const MimeType: RawUtf8;
  out Boundary: RawUtf8): boolean;


{ ************** THttpClientSocket Implementing HTTP client over plain sockets }

{ high-level definitions, shared with both THttpRequest and THttpClientSocket }

type
  /// the supported authentication schemes which may be used by HTTP clients
  // - not supported by all classes (e.g. TWinINet won't support all schemes)
  // - by design, wraNegotiatePasswordKeytab* modes only exist on POSIX/GSSAPI
  // - serialized as its ordinal/integer value: do not change the order below
  THttpRequestAuthentication = (
    wraNone,
    wraBasic,
    wraDigest,
    wraNegotiate,
    wraNegotiateChannelBinding,
    wraBearer,
    wraNegotiatePasswordKeytab,
    wraNegotiatePasswordKeytabChannelBinding);

  /// pointer to some extended options for HTTP clients
  PHttpRequestExtendedOptions = ^THttpRequestExtendedOptions;

  /// define THttpRequestExtendedOptions.Auth fields for HTTP clients
  THttpRequestAuthOptions = record
    /// the used authentication scheme
    Scheme: THttpRequestAuthentication;
    /// the credential user logon
    UserName: RawUtf8;
    /// the credential password
    // - may be '' to use the current logged user for wraNegotiate
    // - may be a local keytab/ccache file name for wraNegotiatePasswordKeytab*
    Password: SpiUtf8;
    /// the private header token value for wraBearer
    Token: SpiUtf8;
  end;

  /// define optional behaviors when following HTTP redirections
  // - hroPurgeAuthorization won't forward origin Authorization credentials
  // after a cross-origin redirection
  // - hroPurgeCookie won't forward an explicit Cookie: header after a
  // cross-origin redirection
  // - hroPurgeReferer won't forward Referer information after a cross-origin
  // redirection
  // - hroRejectDowngrade won't follow a HTTPS to HTTP redirection
  // - hroRejectCrossOrigin won't follow a redirection changing scheme, server
  // name or port
  // - hroRejectUserInfo won't follow a redirection whose URI contains explicit
  // user authentication information like https://user:pass@server/
  // - hroForceReconnect close and reopen the underlying connection on any
  // redirection, including same-origin - circumvent e.g. HEAD E2Guardian bug
  // - rejected redirections are returned as their original 3xx response,
  // including the Location: header
  THttpRedirectOption = (
    hroPurgeAuthorization,
    hroPurgeCookie,
    hroPurgeReferer,
    hroRejectDowngrade,
    hroRejectCrossOrigin,
    hroRejectUserInfo,
    hroForceReconnect);

  /// set of optional behaviors and restrictions when following HTTP redirections
  // - default [] keeps an unrestricted behavior for backward compatibility
  THttpRedirectOptions = set of THttpRedirectOption;

  /// optional behaviors of the HTTP client request execution
  // - hcoNoRetry disables automatic transport retries, even before sending
  // - hcoNoRetryAfterSend keeps retries before sending, but not after the
  // request may have been transmitted to the server
  // - hcoNoRetryNonIdempotent applies the latter restriction only to methods
  // other than GET, HEAD, PUT, DELETE, OPTIONS and TRACE (RFC 9110 9.2.2)
  // - hcoExpect100Continue sends Expect: 100-continue for non-empty bodies
  // and waits briefly before sending them (RFC 9110 10.1.1); a 417 is returned
  // to the caller, not automatically replayed
  // - hcoNoAuthRetry returns 401/407 instead of invoking challenge callbacks
  // (preemptive Basic/Bearer credentials are still sent if configured)
  // - hcoHeadersUnfiltered keeps all parsed response headers in Http.Headers
  // - hcoHeadersSanitize rejects embedded #0 in response header lines
  // - authentication challenges and HTTP redirections are not transport retries
  THttpClientOption = (
    hcoNoRetry,
    hcoNoRetryAfterSend,
    hcoNoRetryNonIdempotent,
    hcoExpect100Continue,
    hcoNoAuthRetry,
    hcoHeadersUnfiltered,
    hcoHeadersSanitize);

  /// optional HTTP client request behaviors
  // - default [] preserves the legacy automatic retry on transport errors
  THttpClientOptions = set of THttpClientOption;

  /// a record to set some extended options for HTTP clients
  // - allow easy propagation e.g. from a TRestHttpClient* wrapper class to
  // the actual mormot.net.http's THttpRequest implementation class
  {$ifdef USERECORDWITHMETHODS}
  THttpRequestExtendedOptions = record
  {$else}
  THttpRequestExtendedOptions = object
  {$endif USERECORDWITHMETHODS}
  private
    procedure AuthorizeUserPassword(const UserName, Password: RawUtf8;
      Scheme: THttpRequestAuthentication);
  public
    /// allow to customize the HTTPS process
    // - used only during initial connection
    TLS: TNetTlsContext;
    /// optional Proxy URI
    // - if kept to its default '', will try to use the system PROXY
    // - if set to 'none', won't use any proxy
    // - otherwise, will use this value as explicit proxy server name
    // - used only during initial connection
    Proxy: RawUtf8;
    /// optional Proxy by-pass list - as defined by Windows WinINet/WinHttp API
    ProxyByPass: RawUtf8;
    /// legacy common timeout in milliseconds, as supplied to Create()
    // - fallback for unspecified ConnectTimeoutMS/SendTimeoutMS/ReceiveTimeoutMS
    // - 0 keeps the backend defaults; this is not a total request deadline
    CreateTimeoutMS: integer;
    /// allow HTTP/HTTPS authentication to take place at server request
    Auth: THttpRequestAuthOptions;
    /// how many times THttpClientSocket/TWinHttp should redirect 30x responses
    // - TCurlHttp would only check for RedirectMax > 0 with no exact count
    // - TWinINet won't support this parameter
    RedirectMax: integer;
    /// optional restrictions when following HTTP redirections
    // - currently implemented by THttpClientSocket
    // - defaults to [] to preserve existing non-restricted/unsafe behavior
    RedirectOptions: THttpRedirectOptions;
    /// optional request execution policies - currently THttpClientSocket only
    // - default [] preserves the legacy behavior
    RequestOptions: THttpClientOptions;
    /// initial wait for 100 Continue before sending the request body
    // - 0 or negative means 1000 ms, capped by a positive ReceiveTimeout
    // - also used for an explicit Expect: 100-continue request header
    ExpectContinueTimeoutMS: integer;
    /// force THttpClientSocket to close and reopen its socket on idle connection
    RecreateConnectionAfterSecs: cardinal;
    /// allow to customize the User-Agent header
    // - for TWinHttp, should be set at constructor level
    UserAgent: RawUtf8;
    /// connection setup timeout in milliseconds, used when creating the client
    // - a positive value overrides CreateTimeoutMS for this phase
    // - 0 (or a negative value) uses CreateTimeoutMS, then the backend default
    // - changing these options does not change an already open connection:
    // use the live socket properties, or create a new client from these options
    ConnectTimeoutMS: integer;
    /// send timeout in milliseconds, with the same fallback as ConnectTimeoutMS
    SendTimeoutMS: integer;
    /// receive timeout in milliseconds, with the same fallback as ConnectTimeoutMS
    ReceiveTimeoutMS: integer;
    /// may be used to initialize this record on stack with zeroed values
    procedure Init;
    /// may be used to initialize this record on stack with HTTP client values
    procedure InitDefault;
    /// use CreateTimeoutMS to compute missing Connect/Send/ReceiveTimeoutMS
    procedure ComputeTimeouts;
    /// reset this record, calling FillZero() on Password/Token SpiUtf8 values
    procedure Clear;
    /// setup web authentication using the Basic access algorithm
    procedure AuthorizeBasic(const UserName: RawUtf8; const Password: SpiUtf8);
    /// setup web authentication using the Digest access algorithm
    procedure AuthorizeDigest(const UserName: RawUtf8; const Password: SpiUtf8);
    /// setup web authentication using Kerberos via SSPI/GSSAPI and credentials
    // - if you want to authenticate with the current logged user, just set
    // ! Auth.Scheme := wraNegotiate;
    // - wraNegotiate*ChannelBinding modes enable channel binding at TLS level
    // - wraNegotiatePasswordKeytab* modes would expect Password to be
    // StringToUtf8() of a local keytab/ccache full file name for authentication
    procedure AuthorizeSspiUser(const UserName: RawUtf8; const Password: SpiUtf8;
      NegotiateMode: THttpRequestAuthentication = wraNegotiate);
    /// setup web authentication using a given Bearer in the request headers
    procedure AuthorizeBearer(const Value: SpiUtf8);
    /// compare the Auth fields, depending on their scheme
    function SameAuth(Another: PHttpRequestExtendedOptions): boolean;
    /// persist TLS, proxy, authentication and timeout settings as a TDocVariant
    // - timeout keys are tm (legacy), tc (connect), ts (send), tr (receive)
    // - returns e.g. {"ti":1,"as":3} for TLS.IgnoreCertificateErrors = true
    // and Auth.Scheme = wraNegotiate
    function ToDocVariant(const Secret: RawByteString = ''): variant;
    /// persist ToDocVariant() settings as a URI-encoded TDocVariant
    // - returns e.g. '/root?ti=1&as=3' for TLS.IgnoreCertificateErrors = true
    // and Auth.Scheme = wraNegotiate and UriRoot = '/root'
    function ToUrlEncode(const UriRoot: RawUtf8;
      const Secret: RawByteString = ''): RawUtf8;
    /// reset this record, then set all fields from a ToDocVariant() value
    function InitFromDocVariant(const Value: variant;
      const Secret: RawByteString = ''): boolean;
    /// reset this record, then set all fields from a URI-encoded ToDocVariant()
    // - expects UrlParams to be just after the '?', e.g.  'ti=1&as=3' for
    // TLS.IgnoreCertificateErrors = true and Auth.Scheme = wraNegotiate
    function InitFromUrl(const UrlParams: RawUtf8;
      const Secret: RawByteString = ''): boolean;
  end;

const
  /// all NEGOTIATE / Kerberos authentication modes
  wraNegotiates =
    [wraNegotiate,
     wraNegotiateChannelBinding,
     wraNegotiatePasswordKeytab,
     wraNegotiatePasswordKeytabChannelBinding];

function ToText(wra: THttpRequestAuthentication): PShortString; overload;

/// persist main TNetTlsContext input fields into a TDocVariant
function SaveNetTlsContext(const TLS: TNetTlsContext;
  const Secret: RawByteString = ''): variant;

/// fill TNetTlsContext input fields from a SaveNetTlsContext() TDocVariant
procedure LoadNetTlsContext(var TLS: TNetTlsContext; const V: TDocVariantData;
  const Secret: RawByteString = '');


var
  /// THttpRequest timeout default value for DNS resolution
  // - only used by TWinHttp class - other clients will ignore it
  // - leaving to 0 will let system default value be used
  HTTP_DEFAULT_RESOLVETIMEOUT: integer = 0;
  /// THttpRequest timeout default value for remote connection
  // - default is 30 seconds
  // - used e.g. by THttpClientSocket, THttpRequest, TRestHttpClientRequest and
  // TRestHttpClientGeneric
  HTTP_DEFAULT_CONNECTTIMEOUT: integer = 30000;
  /// THttpRequest timeout default value for data sending
  // - default is 30 seconds
  // - used e.g. by THttpClientSocket, THttpRequest, TRestHttpClientRequest and
  // TRestHttpClientGeneric
  // - you can override this value by setting the corresponding parameter in
  // the class constructor
  HTTP_DEFAULT_SENDTIMEOUT: integer = 30000;
  /// THttpRequest timeout default value for data receiving
  // - default is 30 seconds
  // - used e.g. by THttpClientSocket, THttpRequest, TRestHttpClientRequest and
  // TRestHttpClientGeneric
  // - you can override this value by setting the corresponding parameter in
  // the class constructor
  HTTP_DEFAULT_RECEIVETIMEOUT: integer = 30000;

const
  /// standard text used to identify the WebSockets protocol
  HTTP_WEBSOCKET_PROTOCOL: RawUtf8 = 'SEC-WEBSOCKET-PROTOCOL';

type
  /// maintain one partial download for THttpPartials
  THttpPartial = record
    /// genuine 31-bit positive number, 0 if empty/recyclable after ReleaseSlot
    ID: THttpPartialID;
    /// the internal state of this partial download
    Flags: set of (pFinished, pHash);
    /// the expected full size of this download
    FullSize: Int64;
    /// the timestamp to be affected to the file, when it is fully downloaded
    EventualTime: TUnixTime;
    /// the partial file name currently downloaded
    PartFile: TFileName;
    /// background HTTP requests which are waiting for data on this download
    HttpContext: array of PHttpRequestContext;
    /// up to 512-bit of raw binary hash, prefixed by THashAlgo identifier
    // - actual file hash for THttpPeerCache, but URI hash for THttpProxyServer
    Digest: THashDigest;
  end;
  PHttpPartial = ^THttpPartial;

  /// maintain a list of partial downloads
  // - used e.g. during progressive download in THttpPeerCache
  THttpPartials = class
  protected
    /// 31-bit monotonic counter sequence to populate THttpPartial.ID
    fLastID: cardinal;
    /// how many fDownload[] are actually non void (ID <> 0)
    fUsed: cardinal;
    /// store (a few) partial download states
    fDownload: array of THttpPartial;
    procedure ReleaseSlot(p: PHttpPartial);
    procedure DoLog(const Fmt: RawUtf8; const Args: array of const);
    /// retrieve a Partial[] for a given sequence ID, hash or filename
    function FromID(aID: THttpPartialID): PHttpPartial;
    function FromFile(const FileName: TFileName): PHttpPartial;
  public
    /// thread-safe access to the list of partial downloads
    // - concurrent ReadLock is used during background rfProgressiveStatic process
    // - blocking WriteLock is for Add/Associate/ChangeFile/Abort/Remove methods
    Safe: TRWLightLock;
    /// can be assigned to TSynLog.DoLog class method for low-level logging
    OnLog: TSynLogProc;
    /// return true if self is nil or fDownload is void
    function IsVoid: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    /// thread-safe register a new partial download and its associated HTTP request
    function Add(const Partial: TFileName; ExpectedFullSize: Int64;
      Hash: PHashDigest = nil; Http: PHttpRequestContext = nil;
      EventualTime: TUnixTime = 0): THttpPartialID;
    /// search for given partial file name and size, from its hash
    function Find(const Hash: THashDigest; out Size: Int64; aID: PHttpPartialID = nil;
      Http: PHttpRequestContext = nil): TFileName; overload;
    /// search for a given partial file name
    // - and optionally return the expected final file size, and/or associate
    // this partial with a given HTTP connection
    function Find(const FileName: TFileName; FileExpectedSize: PInt64 = nil;
      Http: PHttpRequestContext = nil): boolean; overload;
    /// search for given partial file name from its ID, returning its file name
    // - caller should eventually run Safe.ReadUnLock
    function FindReadLocked(ID: THttpPartialID): TFileName;
    /// register a HTTP request to an existing partial
    function Associate(const Hash: THashDigest; Http: PHttpRequestContext): boolean;
    /// fill Dest buffer from up to MaxSize bytes from Ctxt.ProgressiveID
    // - this method is one of the two called from THttpServerSocketGeneric
    function ProcessBody(var Ctxt: THttpRequestContext;
      var Dest: TRawByteStringBuffer; MaxSize: PtrInt): THttpRequestProcessBody;
    /// notify a partial file name change, when download is complete
    // - should be nested by caller within Safe.WriteLock / Safe.WriteUnLock
    function DoneLocked(const OldFile, NewFile: TFileName): boolean; overload;
    /// notify a partial file download finalization from its ID
    // - should be nested by caller within Safe.WriteLock / Safe.WriteUnLock
    function DoneLocked(ID: THttpPartialID): boolean; overload;
    /// notify a partial file download failure, e.g. on invalid hash
    // - returns the number of removed HTTP requests
    function Abort(ID: THttpPartialID): integer;
    /// unregister a HTTP request to a given partial
    // - this method is one of the two called from THttpServerSocketGeneric,
    // when the request is finished
    procedure Remove(Sender: PHttpRequestContext);
  end;

type
  THttpClientSocket = class;
  IWGetAlternate = interface;

  /// available THttpClientSocketWGet.Alternate file operations
  // - by default, cached file is temporary but could be kept forever on disk
  // if waoPermanentCache is defined
  // - waoNoHeadFirst will call OnDownload() first then fallback to GET so
  // may be preferred e.g. if the main server has a huge latency
  // - waoNoMinimalSize should let OnDownload() accept even the smallest files
  // - waoTryLastPeer/waoTryAllPeers/waoBroadcastNotAlone will force homonymous
  // pcoTryLastPeer/pcoTryAllPeers/pcoBroadcastNotAlone THttpPeerCacheOption
  // - waoNoProgressiveDownloading will disable pcfResponsePartial requests
  TWGetAlternateOption = (
    waoPermanentCache,
    waoNoHeadFirst,
    waoNoMinimalSize,
    waoTryLastPeer,
    waoTryAllPeers,
    waoBroadcastNotAlone,
    waoNoProgressiveDownloading);

  /// define how THttpClientSocketWGet.Alternate should operate this file
  TWGetAlternateOptions = set of TWGetAlternateOption;

  /// the various steps of THttpClientSocket.WGet() process
  TWGetStep = (
    wgsUrlFile,
    wgsFileName,
    wgsHashed,
    wgsAlreadExisting,
    wgsFromCache,
    wgsResume,
    wgsHead,
    wgsAbortResume,
    wgsFromScratch,
    wgsNewStream,
    wgsDeleteFile,
    wgsAlternateFromCache,
    wgsAlternateLastPeer,
    wgsAlternateBroadcast,
    wgsAlternateGet,
    wgsAlternateGetNext,
    wgsAlternateSuccess,
    wgsAlternateFailed,
    wgsAlternateReset,
    wgsAlternateAlreadyInCache,
    wgsAlternateWrongSizeInCache,
    wgsAlternateCopiedInCache,
    wgsProgressive,
    wgsProgressiveFailed,
    wgsGet,
    wgsLastMod,
    wgsAlternateRename,
    wgsAlternateFailedRename,
    wgsAlternateFailedCopyInCache,
    wgsLastModFailed);
  /// which steps have been performed during THttpClientSocket.WGet() process
  TWGetSteps = set of TWGetStep;

  /// callback event for THttpClientSocket.WGet() process
  // - as set to THttpClientSocketWGet.OnStep
  // - an additional text information, depending on each step, is supplied
  TOnWGetStep = procedure(Step: TWGetStep; const Context: RawUtf8) of object;

  /// parameters set for THttpClientSocket.WGet() process
  // - some parameters are optional, and you should call Clear by default
  // - you could call redirectly the WGet method after having called Clear
  // and set the appropriated variables
  {$ifdef USERECORDWITHMETHODS}
  THttpClientSocketWGet = record
  {$else}
  THttpClientSocketWGet = object
  {$endif USERECORDWITHMETHODS}
    /// optional callback event called during download process
    // - typical usage is to assign e.g. TStreamRedirect.ProgressStreamToConsole
    // - note that by default, THttpClientSocket.OnLog will always be called
    OnProgress: TOnStreamProgress;
    /// optional callback if TFileStreamEx.Create(FileName, Mode) is not good enough
    OnStreamCreate: TOnStreamCreate;
    /// optional callback event raised during WGet() process
    // - if OutSteps: TWGetSteps field is not enough
    // - alternative for business logic tracking: the OnProgress callback is
    // more about periodic human interaction in GUI or console
    OnStep: TOnWGetStep;
    /// optional callback to allow an alternate download method
    // - can be used for a local peer-to-peer download cache via THttpPeerCache
    // - if defined, it will make a HEAD on the server to ensure the file still
    // exist (and that the client has the right to access it), then try to call
    // OnDownload() to get it from THttpPeerCache instances in the vicinity,
    // with a fallback to a plain GET if this file is not known by the peers
    // - OnDownloaded() will be called once a file has been received
    Alternate: IWGetAlternate;
    /// how Alternate should operate this file
    AlternateOptions: TWGetAlternateOptions;
    /// how much milliseconds time this connection should be kept alive
    // - as redirected to the internal Request() parameter
    KeepAlive: cardinal;
    /// allow to continue an existing .part file download
    // - during the download phase, url + '.part' is used locally to avoid
    // confusion in case of process shutdown - you can use this parameter to
    // continue the download from the existing content (useful for huge files)
    Resume: boolean;
    /// try to download the Hash value from the server, e.g. from url + '.md5'
    // - the hash URI extension is retrieved from TStreamRedirect.GetHashFileExt
    HashFromServer: boolean;
    /// allow custom hashing of the content
    // - if not set, a plain TStreamRedirect with no hashing instance will be
    // used for correct streaming to the destination file
    // - typical classes are TStreamRedirectMd5 or TStreamRedirectSha256 from
    // mormot.crypt.secure - you may use e.g. HASH_STREAMREDIRECT[] constants
    Hasher: TStreamRedirectClass;
    /// the expected hash value, to be compared with Hasher.GetHash return
    // - if supplied, the downloaded content will be checked against this value
    // - see also HashFromServer and HashCacheDir parameters
    Hash: RawUtf8;
    /// an optional folder to lookup for existing content
    // - the Hash parameter will be used to validate the content
    HashCacheDir: TFileName;
    /// allow to customize request headers, e.g. a cookie or Auth-Bearer
    Header: RawUtf8;
    /// can be used to reduce the download speed into supplied bytes per second
    LimitBandwidth: integer;
    /// will raise ESynException after TimeOutSec seconds are elapsed
    // - WGet(sockettimeout) is the TCP connect/receive/send raw timeout for
    // each packet, whereas this property is about the global time elapsed
    // during the whole download process
    TimeOutSec: integer;
    /// when WGet() has been called, contains all the steps involved
    OutSteps: TWGetSteps;
    /// to optionally log all SetStep() content during process
    LogSteps: TSynLogProc;
    /// optional context for StreamRedirect instance in the OnProgress call
    // - if empty, context is set to the UrlFile of the wget
    Context: RawUtf8;
    /// initialize the default parameters - reset all fields to 0 / nil / ''
    procedure Clear;
    /// method used internally during process to notify Steps and OnStep()
    procedure SetStep(Step: TWGetStep; const ContextArgs: array of const);
    /// after Clear, instantiate and wrap THttpClientSocket.WGet
    // - would return the downloaded file name on success
    function WGet(const url: RawUtf8; const destfile: TFileName;
      const tunnel: RawUtf8 = ''; tls: PNetTlsContext = nil;
      sockettimeout: cardinal = 10000; redirectmax: integer = 0): TFileName;
  end;

  /// the flags as returned by IWGetAlternate.State
  // - gasProcessing will be set e.g. if THttpServer.CurrentProcess > 0
  // - gasPartials will be set e.g. if THttpPartials.IsVoid = false
  TWGetAlternateState = set of (
    gasProcessing,
    gasPartials);

  /// interface called by THttpClientSocket.WGet() for alternate download
  // - THttpPeerCache implements e.g. a local peer-to-peer download cache
  // - as set to THttpClientSocketWGet.Alternate optional parameter
  IWGetAlternate = interface
    /// try to download a resource from the alternative source
    // - e.g. THttpPeerCache will broadcast and retrieve the file from its peers
    // - this method is called after a HEAD on the server to retrieve the file
    // size and ensure the client is authorized to get the resource
    // - Params.Hasher/Hash are expected to be populated
    // - should behave the same (including RangeStart/RangeEnd support) as
    // ! Sender.Request(Url, 'GET', Params^.KeepAlive, Params^.Header, '', '',
    // !      {retry=}false, {instream=}nil, OutStream)
    // - OutStream.LimitPerSecond may be overriden during the call, e.g. if
    // operating on a local network
    // - should return HTTP_SUCCESS or HTTP_PARTIALCONTENT on success
    // - should return 0 if hash was not found, to fallback to a regular GET
    function OnDownload(Sender: THttpClientSocket;
      var Params: THttpClientSocketWGet; const Url: RawUtf8;
      ExpectedFullSize: Int64; OutStream: TStreamRedirect): integer;
    /// notify the alternate download implementation that there is a file
    // currently downloading into a .partial local file content
    // - e.g. THttpPeerCache will make this file available as pcfResponsePartial
    // - Params.Hasher/Hash are expected to be populated
    // - returns an integer OnDownloadingID > 0 sequence to be eventually
    // supplied to OnDownloaded() or OnDownloadingFailed()
    function OnDownloading(const Params: THttpClientSocketWGet;
      const Partial: TFileName; ExpectedFullSize: Int64): THttpPartialID;
    /// put a downloaded file into the alternative source cache
    // - e.g. THttpPeerCache will add this file to its cache, and resume any
    // pcfResponsePartial with the new file name
    // - this method is called after any file has been successfully downloaded
    // - Params.Hasher/Hash are expected to be populated
    // - can Rename(Partial, ToRename) with proper progressive support
    procedure OnDownloaded(var Params: THttpClientSocketWGet;
      const Partial, ToRename: TFileName; OnDownloadingID: THttpPartialID);
    /// notify the alternate download implementation that the data supplied
    // by OnDownload() was incorrect
    // - e.g. THttpPeerCache will delete this file from its cache
    // - mainly if the resulting hash does not match
    procedure OnDownloadFailed(const Params: THttpClientSocketWGet);
    /// notify the alternate download implementation that OnDownloading() failed
    // - e.g. THttpPeerCache will abort publishing this partial file
    procedure OnDownloadingFailed(OnDownloadingID: THttpPartialID);
    /// check if the network interface defined in Settings did actually change
    // - you may want to recreate the alternate downloading instance
    function NetworkInterfaceChanged: boolean;
    /// returns the current state of this instance
    function State: TWGetAlternateState;
  end;

  /// internal low-level execution context for THttpClientSocket.Request
  THttpClientRequest = record
    Url, Method, Header: RawUtf8;
    Data: RawByteString;
    DataMimeType: RawUtf8;
    Status, Redirected: integer;
    InStream, OutStream: TStream;
    KeepAliveSec: cardinal;
    Retry: set of (rMain, rAuth, rAuthProxy); // auth + retry state machine
    RedirectOptions: THttpRedirectOptions;    // for OnRedirect customization
    OutStreamInitialPos: Int64;
  end;

  /// callback used by THttpClientSocket.Request on HTTP_UNAUTHORIZED (401)
  // or HTTP_PROXYAUTHREQUIRED (407) errors
  // - as set to OnAuthorize/OnProxyAuthorize event properties
  // - Authenticate contains the "WWW-Authenticate" response header value
  // - could e.g. set Sender.AuthBearer/BasicAuthUserPassword then return
  // true to let the caller try again with the new headers
  // - if you return false, nothing happens and the 401 is reported back
  // - more complex schemes (like SSPI/Kerberos) could be implemented within the
  // callback - see e.g. THttpClientSocket.OnAuthorizeSspi class method
  TOnHttpClientSocketAuthorize = function(Sender: THttpClientSocket;
    var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean of object;

  /// callback used by THttpClientSocket.Request before/after every request
  // - return true to continue execution, false to abort normal process
  TOnHttpClientSocketRequest = function(Sender: THttpClientSocket;
    var Context: THttpClientRequest): boolean of object;

  /// callback used e.g. by THttpClientSocket.Request to process any custom protocol
  // - http.CommandResp contains the full URI, e.g. 'file:///C:/folder/file.txt'
  TOnHttpClientRequest = function(
    var http: THttpRequestContext): integer of object;

  /// Socket API based REST and HTTP/1.1 compatible client class
  // - this component is HTTP/1.1 compatible, according to RFC 2068 document
  // - the REST commands (GET/POST/PUT/DELETE) are directly available
  // - open connection with the server with inherited Open(server,port) function
  // - if KeepAlive>0, the connection is not broken: a further request (within
  // KeepAlive milliseconds) will use the existing connection if available,
  // or recreate a new one if the former is outdated or reset by server
  // (will retry only once); this is faster, uses less resources (especialy
  // under Windows), and is the recommended way to implement a HTTP/1.1 server
  // - on transport errors (timeout, connection closed) will retry once by default
  // - use RequestOptions to restrict retries, e.g. for non-idempotent methods
  // - note that this client is not thread-safe: either use a critical section
  // (as we do in TRestClientUri), or create one instance per thread
  // - don't forget to use the Free method when you are finished, or consider
  // using IJsonClient/TJsonClient for a higher level REST client
  THttpClientSocket = class(THttpSocket)
  protected
    fExtendedOptions: THttpRequestExtendedOptions;
    fLastRequestTix: cardinal; // GetTickSec for RecreateConnectionAfterSecs
    fAuthDigestAlgo: TDigestAlgo;
    fAuthPurge: set of (apReferer, apAuthorization);
    fRangeRestart: boolean; // set by WGet() if RangeStart could be ignored
    fReferer: RawUtf8;
    fAccept: RawUtf8;
    fProcessName: RawUtf8;
    fRedirected: RawUtf8;
    fProxyAuthHeader: RawUtf8;
    fRequestContext: RawUtf8;
    fRangeStart, fRangeEnd: Int64;
    fOnAuthorize, fOnProxyAuthorize: TOnHttpClientSocketAuthorize;
    fOnBeforeRequest: TOnHttpClientSocketRequest;
    fOnProtocolRequest: TOnHttpClientRequest;
    fOnAfterRequest: TOnHttpClientSocketRequest;
    fOnRedirect: TOnHttpClientSocketRequest;
    {$ifndef NOKERBEROSCLIENT}
    fAuthorizeSspiSpn: RawUtf8;
    {$endif NOKERBEROSCLIENT}
    procedure SetTunnelForUri(const uri: TUri);
    function SameTunnelForUri(const uri: TUri; opt: PHttpRequestExtendedOptions): boolean;
    procedure SetAuthBearer(const Value: SpiUtf8);
    procedure DoCreate(aTimeOut: integer); override;
    procedure DoOpenOptions(const aUri: TUri; var aOptions: THttpRequestExtendedOptions;
      const aOnLog: TSynLogProc; aClient: TCrtSocket);
    procedure RequestSendHeader(const url, method: RawUtf8); virtual;
    procedure RequestClear; virtual;
    function OnAuthorizeDigest(Sender: THttpClientSocket;
      var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
  public
    /// finalize this instance
    destructor Destroy; override;
    /// constructor to create a client connection to a given URI
    // - returns TUri.Address as parsed from aUri
    // - overriden to support custom RegisterNetClientProtocol()
    constructor OpenUri(const aUri: TUri; const aUriFull, aTunnel: RawUtf8;
      aTimeOut: cardinal; aTLSContext: PNetTlsContext); override;
    /// constructor to create a client connection to a given TUri and options
    // - will use specified options, including TLS and Auth members, just like
    // the overloaded THttpRequest.Create(TUri,PHttpRequestExtendedOptions)
    // - raise an exception on connection error
    // - as used e.g. by TSimpleHttpClient
    constructor OpenOptions(const aUri: TUri;
      var aOptions: THttpRequestExtendedOptions; const aOnLog: TSynLogProc = nil);
    /// after Create(), open or bind to a given server port
    // - overriden to support HTTP proxy without CONNECT
    procedure OpenBind(const aServer, aPort: RawUtf8; doBind: boolean;
      aTLS: boolean = false; aLayer: TNetLayer = nlTcp;
      aSock: TNetSocket = NO_SOCKET; aReusePort: boolean = false); override;
    /// after Create(), open a client by cloning existing TCrtSocket parameters
    // - here aClient is expected to be a THttpClientSocket instance, so that
    // OpenOptions() could be called with all THttpRequestExtendedOptions
    constructor OpenFrom(aClient: TCrtSocket); override;
    /// compare TUri and its options with the actual connection
    // - returns true if no new instance - i.e. Free + OpenOptions() - is needed
    // - only supports HTTP/HTTPS, not any custom RegisterNetClientProtocol()
    function SameOpenOptions(const aUri: TUri;
      const aOptions: THttpRequestExtendedOptions): boolean; virtual;
    /// will register a compression algorithm
    // - used e.g. to compress on the fly the data, with standard gzip/deflate
    // or custom (synlz) protocols
    // - returns true on success, false if this function or this
    // ACCEPT-ENCODING: header was already registered
    // - you can specify a minimal size (in bytes) before which the content won't
    // be compressed (1024 by default, corresponding to a MTU of 1500 bytes)
    // - the first registered algorithm will be the preferred one for compression
    // within each priority level (the lower aPriority first)
    function RegisterCompress(aFunction: THttpSocketCompress;
      aCompressMinSize: integer = 1024; aPriority: integer = 10): boolean;
    /// low-level HTTP/1.1 request
    // - called by all Get/Head/Post/Put/Delete REST methods
    // - after an Open(server,port), return 200,202,204 if OK, or an http
    // status error otherwise
    // - AsRetry is to be kept as false, because this method already retries by
    // itself - but could be recursively recalled as true on very specific cases
    // - RequestOptions may restrict automatic transport retries; after sending,
    // a transport error does not imply the request was not applied by the server
    // - use either Data or InStream for sending its body request (with its MIME
    // content type as DataMimeType e.g. JSON_CONTENT_TYPE)
    // - response body will be either in Content or in OutStream
    // - wrapper around RequestInternal() with OnBeforeRequest/OnAfterRequest
    // and RedirectMax handling
    function Request(const url, method: RawUtf8; KeepAlive: cardinal;
      const Header: RawUtf8; const Data: RawByteString = '';
      const DataMimeType: RawUtf8 = ''; AsRetry: boolean = false;
      InStream: TStream = nil; OutStream: TStream = nil): integer; virtual;
    /// low-level processing method called from Request()
    // - can be used e.g. when implementing callbacks like OnAuthorize or
    // OnBeforeRequest/OnAfterRequest
    procedure RequestInternal(var ctxt: THttpClientRequest); virtual;
    /// after an Open(server,port), return 200 if OK, http status error otherwise
    // - get the page data in Content
    function Get(const url: RawUtf8; KeepAlive: cardinal = 0;
      const header: RawUtf8 = ''): integer;
    /// after an Open(server,port), return 200 if OK, http status error otherwise
    // - get the page data in Content
    // - if AuthToken<>'', will add an header with 'Authorization: Bearer '+AuthToken
    function GetAuth(const url, AuthToken: RawUtf8; KeepAlive: cardinal = 0): integer;
    /// download a (huge) file with proper resume and optional caching
    // - DestFile is the file name to use to put the downloaded content - if
    // left void, will compute and return a file name from the url value
    // - fine tuning of the process could be done using params
    function WGet(const url: RawUtf8; const destfile: TFileName;
      var params: THttpClientSocketWGet): TFileName;
    /// after an Open(server,port), return 200 if OK, http status error otherwise - only
    // header is read from server: Content is always '', but Headers are set
    function Head(const url: RawUtf8; KeepAlive: cardinal = 0;
      const header: RawUtf8 = ''): integer;
    /// after an Open(server,port), return 200,201,204 if OK, http status error otherwise
    function Post(const url: RawUtf8; const Data: RawByteString;
      const DataMimeType: RawUtf8; KeepAlive: cardinal = 0;
      const header: RawUtf8 = ''): integer; overload;
    /// after an Open(server,port), return 200,201,204 if OK, http status error otherwise
    // - this overloaded method accepts a TStream for its output body content
    // - you could use a THttpMultiPartStream for multipart/formdata HTTP POST
    function Post(const url: RawUtf8; Data: TStream;
      const DataMimeType: RawUtf8; KeepAlive: cardinal = 0;
      const header: RawUtf8 = ''): integer; overload;
    /// after an Open(server,port), return 200,201,204 if OK, http status error otherwise
    function Put(const url: RawUtf8; const Data: RawByteString;
      const DataMimeType: RawUtf8; KeepAlive: cardinal = 0;
      const header: RawUtf8 = ''): integer;
    /// after an Open(server,port), return 200,202,204 if OK, http status error otherwise
    function Delete(const url: RawUtf8; KeepAlive: cardinal = 0;
      const header: RawUtf8 = ''): integer;
    /// low-level method which could be used after Close to reset options
    procedure ResetExtendedOptions;
    /// setup web authentication using the Basic access algorithm
    procedure AuthorizeBasic(const UserName: RawUtf8; const Password: SpiUtf8);
    /// setup web authentication using the Digest access algorithm
    procedure AuthorizeDigest(const UserName: RawUtf8; const Password: SpiUtf8;
      Algo: TDigestAlgo = daMD5_Sess);
    {$ifndef NOKERBEROSCLIENT}
    /// setup web authentication using Kerberos via SSPI/GSSAPI for this instance
    // - will store the user/paswword credentials, and set OnAuthorizeSspi callback
    // - if Password is '', will search for an existing Kerberos token on UserName
    // - wraNegotiate*ChannelBinding modes enable channel binding at TLS level
    // - wraNegotiatePasswordKeytab* modes would expect Password to be
    // StringToUtf8() of a local keytab/ccache full file name for authentication
    // - KerberosSpn could be only a 'MYDOMAIN.TLD' domain name - this method
    // will compute the full 'HTTP/server@MYDOMAIN.TLD' SPN
    // - if KerberosSpn is not set, 'HTTP/server@MYDOMAIN.TLD' will be used,
    // trying to extract MYDOMAIN.TLD either from UserName of Password's keytab
    // - WARNING: on MacOS, the default system GSSAPI stack seems to create a
    // session-wide token (like kinit), not a transient token in memory - you
    // may prefer to load a proper libgssapi_krb5.dylib instead
    procedure AuthorizeSspiUser(const UserName: RawUtf8; const Password: SpiUtf8;
      const KerberosSpn: RawUtf8 = '';
      NegotiateMode: THttpRequestAuthentication = wraNegotiate);
    /// web authentication callback of the current logged user using Kerberos
    // - calling the Security Support Provider Interface (SSPI) API on Windows,
    // or GSSAPI on Linux (only Kerboros)
    // - match the OnAuthorize: TOnHttpClientSocketAuthorize callback signature
    // - see also ClientForceSpn() and AuthorizeSspiSpn property
    class function OnAuthorizeSspi(Sender: THttpClientSocket;
      var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
    /// proxy authentication callback of the current logged user using Kerberos
    // - calling the Security Support Provider Interface (SSPI) API on Windows,
    // or GSSAPI on Linux (only Kerboros)
    // - match the OnProxyAuthorize: TOnHttpClientSocketAuthorize signature
    // - see also ClientForceSpn() and AuthorizeSspiSpn property
    class function OnProxyAuthorizeSspi(Sender: THttpClientSocket;
      var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
    /// the Kerberos Service Principal Name, as registered in domain
    // - e.g. 'mymormotservice/myserver.mydomain.tld@MYDOMAIN.TLD'
    // - used by class procedure OnAuthorizeSspi/OnProxyAuthorizeSspi callbacks
    // - on Linux/GSSAPI either this property or ClientForceSpn() is mandatory,
    // unless you use a user@TLD or a keytab and the domain is extracted from it
    property AuthorizeSspiSpn: RawUtf8
      read fAuthorizeSspiSpn write fAuthorizeSspiSpn;
    {$endif NOKERBEROSCLIENT}

    /// the optional 'Accept: ' header value
    property Accept: RawUtf8
      read fAccept write fAccept;
    /// the optional 'Referer: ' header value
    property Referer: RawUtf8
      read fReferer write fReferer;
    /// the associated process name, to be set and used by the external context
    property ProcessName: RawUtf8
      read fProcessName write fProcessName;
    /// optional beginning position of a request
    // - is reset once the Request has been sent
    property RangeStart: Int64
      read fRangeStart write fRangeStart;
    /// optional ending position of a request
    // - is reset once the Request has been sent
    property RangeEnd: Int64
      read fRangeEnd write fRangeEnd;
    /// how many 3xx status code redirections are allowed
    // - default is 0 - i.e. no redirection
    property RedirectMax: integer
      read fExtendedOptions.RedirectMax write fExtendedOptions.RedirectMax;
    /// optional behaviors of HTTP client request execution
    // - can be changed between requests, without reconnecting
    property RequestOptions: THttpClientOptions
      read fExtendedOptions.RequestOptions write fExtendedOptions.RequestOptions;
    /// maximum initial wait for 100 Continue (0 = default 1000 ms)
    property ExpectContinueTimeoutMS: integer
      read fExtendedOptions.ExpectContinueTimeoutMS
      write fExtendedOptions.ExpectContinueTimeoutMS;
    /// the effective 'Location:' URI after 3xx redirection(s) of Request()
    property Redirected: RawUtf8
      read fRedirected;
    /// optional Authentication Scheme
    // - may still be wraNone if OnAuthorize has been manually set
    property AuthScheme: THttpRequestAuthentication
      read fExtendedOptions.Auth.Scheme;
    /// optional Authorization: Bearer header value
    property AuthBearer: SpiUtf8
      read fExtendedOptions.Auth.Token write SetAuthBearer;
    /// contain the body data retrieved from the server - from inherited Http
    property Content: RawByteString
      read Http.Content;
    /// contain the response headers retrieved from the server - from inherited Http
    property Headers: RawUtf8
      read Http.Headers;
    /// optional authorization callback
    // - is triggered by Request() on HTTP_UNAUTHORIZED (401) status
    // - as set by AuthorizeDigest() AuthorizeSspiUser()
    // - as reset by AuthorizeBasic()
    // - see e.g. THttpClientSocket.OnAuthorizeSspi class method for SSPI auth
    property OnAuthorize: TOnHttpClientSocketAuthorize
      read fOnAuthorize write fOnAuthorize;
    /// optional proxy authorization callback
    // - is triggered by Request() on HTTP_PROXYAUTHREQUIRED (407) status
    // - see e.g. THttpClientSocket.OnProxyAuthorizeSspi class method for SSPI auth
    property OnProxyAuthorize: TOnHttpClientSocketAuthorize
      read fOnProxyAuthorize write fOnProxyAuthorize;
    /// optional callback called before each Request()
    property OnBeforeRequest: TOnHttpClientSocketRequest
      read fOnBeforeRequest write fOnBeforeRequest;
    /// optional callback called after each Request()
    property OnAfterRequest: TOnHttpClientSocketRequest
      read fOnAfterRequest write fOnAfterRequest;
    /// optional callback called before a Request() internal redirection
    // - ctxt.Status contains e.g. 301 (HTTP_MOVEDPERMANENTLY)
    // - ctxt.Url contains the redirected URI retrieved from 'Location:' header
    property OnRedirect: TOnHttpClientSocketRequest
      read fOnRedirect write fOnRedirect;
  published
    /// by default, the client is identified as IE 5.5, which is very
    // friendly welcome by most servers :(
    // - you can specify a custom value here
    property UserAgent: RawUtf8
      read fExtendedOptions.UserAgent write fExtendedOptions.UserAgent;
    /// contain the body data length retrieved from the server
    property ContentLength: Int64
      read Http.ContentLength;
    /// contain the body type retrieved from the server
    property ContentType: RawUtf8
      read Http.ContentType;
    /// human-readable text information filled during the last HTTP request
    // - typically one or several lines of 'DoRetry ...' context and/or
    // some redirection / exception information
    property RequestContext: RawUtf8
      read fRequestContext;
  end;

  /// class-reference type (metaclass) of a HTTP client socket access
  // - may be either THttpClientSocket or THttpClientWebSockets (from
  // mormot.net.websock unit)
  THttpClientSocketClass = class of THttpClientSocket;

/// returns the HTTP User-Agent header value of a mORMot client including
// the Instance class name in its minified/uppercase-only translation
// - typical value is "Mozilla/5.0 (Linux x64; mORMot) HCS/3 Tests/1" for
// THttpClientSocket 2.3 from a Tests.exe application in version 1.x
// - framework branch is identified as '/3' with no build number, for security
// - note: the framework would identify the 'mORMot' pattern in the user-agent
// header to enable advanced behavior e.g. about JSON transmission
function DefaultUserAgent(Instance: TObject): RawUtf8;

/// create a THttpClientSocket, returning nil on error
// - useful to easily catch socket error exception ENetSock
function OpenHttp(const aServer, aPort: RawUtf8; aTLS: boolean = false;
  aLayer: TNetLayer = nlTcp; const aUrlForProxy: RawUtf8 = '';
  aTimeout: integer = 0; aTLSContext: PNetTlsContext = nil): THttpClientSocket; overload;

/// create a THttpClientSocket, returning nil on error
// - useful to easily catch socket error exception ENetSock
function OpenHttp(const aUri: RawUtf8;
  aAddress: PRawUtf8 = nil): THttpClientSocket; overload;

/// retrieve the content of a web page, using the HTTP/1.1 protocol and GET method
// - this method will use a low-level THttpClientSock socket: if you want
// something able to use your computer proxy, take a look at TWinINet.Get()
// and the overloaded HttpGet() functions
function OpenHttpGet(const server, port, url, inHeaders: RawUtf8;
  outHeaders: PRawUtf8 = nil; aLayer: TNetLayer = nlTcp;
  aTLS: boolean = false; outStatus: PInteger = nil;
  aTimeout: integer = 0; ignoreTlsCertError: boolean = false): RawByteString; overload;

/// download some potentially huge file, with proper resume
// - is a wrapper around THttpClientSocket.WGet() method
// - returns '' on success, or an error message otherwise
function WGet(const url: RawUtf8; const destfile: TFileName;
  const tunnel: RawUtf8 = ''; hasher: TStreamRedirectClass = nil;
  const hash: RawUtf8 = ''; tls: PNetTlsContext = nil;
  sockettimeout: cardinal = 10000; redirectmax: integer = 0;
  consoledisplay: boolean = false): string;

function ToText(wgs: TWGetStep): PShortString; overload;
function ToText(wgs: TWGetSteps; trimmed: boolean = true): RawUtf8; overload;
function ToText(st: TWGetAlternateState; trimmed: boolean = true): RawUtf8; overload;

var
  /// global overriden value for the GetSystemProxyUri() function
  // - as used by OpenHttp/OpenHttpGet and TSimpleHttpClient
  // - can be set manually to a forced global value
  DefaultHttpClientSocketProxy: TUri;

  /// the fromSystem parameter used within GetSystemProxyUri() function
  // - warning: WinHTTP proxy usage is not set by default
  DefaultHttpClientSocketProxyAuto: boolean;

  /// disable proxy for any IPv4 '1.2.3.4' address in GetSystemProxyUri() function
  DefaultHttpClientSocketProxyNotForIp4: boolean;

  /// global debug hook for all THttpClientSocket instances - assign TSynLog.DoLog
  // - see also the more global OnCrtSocketLog hook in mormot.net.sock
  OnHttpClientSocketLog: TSynLogProc;


/// ask the Operating System to return the Tunnel/Proxy settings for a given URI
// - as used internally by OpenHttp/OpenHttpGet and TSimpleHttpClient to call
// THttpClientSocket.Open() constructor
// - if proxy is set, will return its value from @temp, otherwise return
// @DefaultHttpClientSocketProxy or call GetProxyForUri() to fill and return @temp
// - optional bypass is a Windows-style proxy bypass list
// - return nil if no proxy is to be used for this URI
function GetSystemProxyUri(const uri: TUri; const proxy, bypass: RawUtf8;
  var temp: TUri): PUri; overload;

/// compatibility wrapper to the homonymous GetSystemProxyUri(TUri) function
function GetSystemProxyUri(const uri, proxy: RawUtf8; var temp: TUri;
  const bypass: RawUtf8 = ''): PUri; overload;

/// ask the Operating System to return the Tunnel/Proxy settings for a given URI
// - return DefaultHttpClientSocketProxy.URI or call GetProxyForUri()
// - return '' if no proxy is to be used for this URI
function GetSystemProxy(const uri: RawUtf8): RawUtf8;

/// ask the Operating System to return the Tunnel/Proxy setting for a given URI
// - will always use or HTTP_PROXY/HTTPS_PROXY environment variables
// - if no environment variable is set, on Windows fromSystem=true will call
// WinHttpGetProxyInfo from mormot.lib.winhttp to use the Internet Explorer
// settings or system PAC file
// - return '' if no proxy is defined
function GetProxyForUri(const uri: TUri; fromSystem: boolean = true): RawUtf8;

{$ifdef USEWININET}
/// wrapper to WinHttpGetProxyInfo() as used by GetProxyForUri()
procedure GetWinProxyForUri(const uri: TUri; var proxy: RawUtf8);
{$endif USEWININET}

/// check if a host matches a Windows-style proxy bypass list
// - ByPass is a semicolon-delimited list of case-insensitive host masks
// - '*' is recognized as wildcard; '<local>' matches host names with no dot
function ProxyByPassMatch(const Host, ByPass: RawUtf8): boolean;

/// check if a host matches a NO_PROXY environment variable value
// - NoProxy is a comma-delimited list of case-insensitive host/domain names
// - a domain name matches itself and all its sub-domains
// - an optional leading '.' before a domain name is ignored
// - '*' as a single item matches any host
function NoProxyMatch(const Host, NoProxy: RawUtf8): boolean;

/// parse a URI into its final resource name
// - optionally sanitize the output to be filename-compatible
// - note that it returns an UTF-8 string as resource URI, not TFileName
function ExtractResourceName(const uri: RawUtf8; sanitize: boolean = true): RawUtf8;

{$ifndef NOKERBEROSCLIENT}
/// setup Kerberos tls-server-end-point channel binding on a given TLS connection
procedure KerberosChannelBinding(const Tls: INetTls; var SecContext: TSecContext;
  var Temp: THash512Rec);

/// parse HTTP input headers and perform Negotiate/Kerberos Server authentication
// - is a cross-platform wrapper over SSPI on Windows and GSSAPI on POSIX
// - validate InputAuth or 'Authorization: Negotiate <base64>' in InputHeaders
// - assumes a simple single-roundtrip Negotiate/Kerberos handshake
// - NTLM is explicitly rejected - requires Kerberos from Negotiate on Windows
// - on POSIX, the caller may call TServerSspiKeyTab.PrepareKeyTab beforehand to
// select a specific keytab; otherwise the default GSSAPI credentials are used
// - returns '' if no valid authentication could be completed, otherwise the
// 'WWW-Authenticate: Negotiate ...' response header without trailing CRLF
// - SSPI/GSSAPI processing errors may raise ESynSspi/EGssApi
// - can optionally return the authenticated user name
// - CbtHash is the raw tls-server-end-point certificate digest (32/48/64
// bytes), as returned by HashForChannelBinding(); when set, matching channel
// bindings are mandatory and authentication fails if they are absent
// - defined in this unit to avoid a dependency to mormot.net.server.pas
function KerberosServerAuthHeader(const InputHeaders: RawUtf8;
  InputAuth: PUtf8Char = nil; AuthUser: PRawUtf8 = nil;
  const CbtHash: RawByteString = ''): RawUtf8;

type
  /// per-route Kerberos over HTTP Negotiate, using SSPI or GSSAPI
  // - Windows uses the current service account; POSIX may select a keytab/SPN
  THttpAuthKerberosSettings = class(THttpAuthServerSettings)
  protected
    {$ifdef OSPOSIX}
    fKeytab: TFileName;
    fServicePrincipal: RawUtf8;
    {$endif OSPOSIX}
    fAllowedRealms: TRawUtf8DynArray;
    fRequireChannelBinding: boolean;
  public
    function NewServer: IHttpAuthServer; override;
  published
    {$ifdef OSPOSIX}
    /// optional explicit keytab; otherwise use system GSSAPI acceptor credentials
    property Keytab: TFileName
      read fKeytab write fKeytab;
    /// optional full service principal; otherwise accept services in the keytab
    property ServicePrincipal: RawUtf8
      read fServicePrincipal write fServicePrincipal;
    {$endif OSPOSIX}
    /// optional exact, case-sensitive filter on the authenticated native realm
    // - an SSPI name without an explicit realm cannot match this filter
    property AllowedRealms: TRawUtf8DynArray
      read fAllowedRealms write fAllowedRealms;
    /// require the tls-server-end-point hash of the actual server leaf
    property RequireChannelBinding: boolean
      read fRequireChannelBinding write fRequireChannelBinding;
  end;
{$endif NOKERBEROSCLIENT}


{ ******************** Additional Client Protocols Support }

var
  /// raw thread-safe access to <Name:RawUtf8,TOnHttpClientRequest> pairs
  NetClientProtocols: TSynDictionary;

/// register a INetClientProtocol
// - you can unregister a protocol by setting OnRequest = nil
// - note that the class instance used by OnRequest will be owned by thit unit
procedure RegisterNetClientProtocol(
  const Name: RawUtf8; const OnRequest: TOnHttpClientRequest);


{ ******************** THttpRequest Abstract HTTP client class }

{$ifdef USEHTTPREQUEST} // as set in mormot.defines.inc

type
  {$M+} // to have existing RTTI for published properties
  THttpRequest = class;
  {$M-}

  /// event callback to track up/download process
  TOnHttpRequest = procedure(Sender: THttpRequest; Done: Boolean) of object;
  /// event callback to track up/download progress
  TOnHttpRequestProgress = procedure(Sender: THttpRequest;
    Current, Total: Int64) of object;

  {$M+} // to have existing RTTI for published properties
  /// abstract class to handle HTTP/1.1 request
  // - never instantiate this class, but inherited TWinHttp, TWinINet,
  // TCurlHttp or TDelphiNetHttp with their actual implementation
  THttpRequest = class
  protected
    fServer: RawUtf8;
    fPort: TNetPort;
    fLayer: TNetLayer;
    fKeepAlive: cardinal;
    fHttps: boolean;
    fCompressList: THttpSocketCompressList; // used by RegisterCompress method
    /// set index of protocol in fCompress[], from ACCEPT-ENCODING: header
    fCompressAcceptHeader: THttpSocketCompressSet;
    fExtendedOptions: THttpRequestExtendedOptions;
    fTag: PtrInt;
    fOnUpload: TOnHttpRequest;
    fOnUploadProgress: TOnHttpRequestProgress;
    fOnDownload: TOnHttpRequest;
    fOnDownloadProgress: TOnHttpRequestProgress;
    class function InternalREST(const url, method: RawUtf8;
      const data: RawByteString; const header: RawUtf8;
      aIgnoreTlsCertificateErrors: boolean; timeout: integer; outHeaders: PRawUtf8;
      outStatus: PInteger; outError: PString = nil): RawByteString;
    procedure DoInternalConnect(const aServer, aPort: RawUtf8;
      aHttps: boolean; aLayer: TNetLayer);
    // inherited class should override those abstract methods
    procedure InternalConnect; virtual; abstract;
    procedure InternalCreateRequest(const aMethod, aUrl: RawUtf8); virtual; abstract;
    procedure InternalSendRequest(const aMethod: RawUtf8; const aData:
      RawByteString); virtual; abstract;
    function InternalRetrieveAnswer(var Header, Encoding, AcceptEncoding: RawUtf8;
      var Data: RawByteString): integer; virtual; abstract;
    procedure InternalCloseRequest; virtual; abstract;
    procedure InternalAddHeader(const hdr: RawUtf8); virtual; abstract;
  public
    /// returns TRUE if the class is actually supported on this system
    class function IsAvailable: boolean; virtual; abstract;
    /// connect to http://aServer:aPort or https://aServer:aPort
    // - optional aProxyName may contain the name of the proxy server to use,
    // and aProxyByPass an optional semicolon delimited list of host names or
    // IP addresses, or both, that should not be routed through the proxy:
    // aProxyName/aProxyByPass will be recognized by TWinHttp and TWinINet,
    // and aProxyName will set the CURLOPT_PROXY option to TCurlHttp
    // (see https://curl.haxx.se/libcurl/c/CURLOPT_PROXY.html as reference)
    // - you can customize the default client timeouts by setting appropriate
    // SendTimeout and ReceiveTimeout parameters (in ms) - note that after
    // creation of this instance, the connection is tied to the initial
    // parameters, so we won't publish any properties to change those
    // initial values once created - if you left the 0 default parameters, it
    // would use global HTTP_DEFAULT_CONNECTTIMEOUT, HTTP_DEFAULT_SENDTIMEOUT
    // and HTTP_DEFAULT_RECEIVETIMEOUT variable values
    // - *TimeOut parameters are currently ignored by TCurlHttp
    // - aUserAgent is needed for TWinHttp, which requires this info at connection 
    constructor Create(const aServer, aPort: RawUtf8; aHttps: boolean;
      const aProxyName: RawUtf8 = ''; const aProxyByPass: RawUtf8 = '';
      ConnectionTimeOut: cardinal = 0; SendTimeout: cardinal = 0;
      ReceiveTimeout: cardinal = 0; aLayer: TNetLayer = nlTcp;
      const aUserAgent: RawUtf8 = ''); overload; virtual;
    /// connect to the supplied URI, supplied as TUri
    // - overloaded constructor to accept optional THttpRequestExtendedOptions
    constructor Create(const aUri: TUri;
      aOptions: PHttpRequestExtendedOptions = nil); overload;
    /// connect to the supplied URI
    // - is just a wrapper around TUri and the overloaded Create() constructor
    constructor Create(const aUri: RawUtf8; const aProxyName: RawUtf8 = '';
      const aProxyByPass: RawUtf8 = ''; ConnectionTimeOut: cardinal = 0;
      SendTimeout: cardinal = 0; ReceiveTimeout: cardinal = 0;
      aIgnoreTlsCertificateErrors: boolean = false); overload;
    /// finalize this instance
    destructor Destroy; override;

    /// low-level HTTP/1.1 request
    // - after an Create(server,port), return 200,202,204 if OK,
    // http status error otherwise
    // - KeepAlive is in milliseconds, 0 for "Connection: Close" HTTP/1.0 requests
    function Request(const url, method: RawUtf8; KeepAlive: cardinal;
      const InHeader: RawUtf8; const InData: RawByteString; const InDataType: RawUtf8;
      out OutHeader: RawUtf8; out OutData: RawByteString): integer; virtual;

    /// wrapper method to retrieve a resource via an HTTP GET
    // - will parse the supplied URI to check for the http protocol (HTTP/HTTPS),
    // server name and port, and resource name
    // - aIgnoreTlsCertificateErrors will ignore the error when using untrusted certificates
    // - it will internally create a THttpRequest inherited instance: do not use
    // THttpRequest.Get() but either TWinHttp.Get(), TWinINet.Get() or
    // TCurlHttp.Get() methods
    class function Get(const aUri: RawUtf8; const aHeader: RawUtf8 = '';
      aIgnoreTlsCertificateErrors: boolean = false; outHeaders: PRawUtf8 = nil;
      outStatus: PInteger = nil; timeout: integer = 0): RawByteString;
    /// wrapper method to create a resource via an HTTP POST
    // - will parse the supplied URI to check for the http protocol (HTTP/HTTPS),
    // server name and port, and resource name
    // - aIgnoreTlsCertificateErrors will ignore the error when using untrusted certificates
    // - the supplied aData content is POSTed to the server, with an optional
    // aHeader content
    // - it will internally create a THttpRequest inherited instance: do not use
    // THttpRequest.Post() but either TWinHttp.Post(), TWinINet.Post() or
    // TCurlHttp.Post() methods
    class function Post(const aUri: RawUtf8; const aData: RawByteString;
      const aHeader: RawUtf8 = ''; aIgnoreTlsCertificateErrors: boolean = false;
      outHeaders: PRawUtf8 = nil; outStatus: PInteger = nil;
      timeout: integer = 0): RawByteString;
    /// wrapper method to update a resource via an HTTP PUT
    // - will parse the supplied URI to check for the http protocol (HTTP/HTTPS),
    // server name and port, and resource name
    // - aIgnoreTlsCertificateErrors will ignore the error when using untrusted certificates
    // - the supplied aData content is PUT to the server, with an optional
    // aHeader content
    // - it will internally create a THttpRequest inherited instance: do not use
    // THttpRequest.Put() but either TWinHttp.Put(), TWinINet.Put() or
    // TCurlHttp.Put() methods
    class function Put(const aUri: RawUtf8; const aData: RawByteString;
      const aHeader: RawUtf8 = ''; aIgnoreTlsCertificateErrors: boolean = false;
      outHeaders: PRawUtf8 = nil; outStatus: PInteger = nil;
      timeout: integer = 0): RawByteString;
    /// wrapper method to delete a resource via an HTTP DELETE
    // - will parse the supplied URI to check for the http protocol (HTTP/HTTPS),
    // server name and port, and resource name
    // - aIgnoreTlsCertificateErrors will ignore the error when using untrusted certificates
    // - it will internally create a THttpRequest inherited instance: do not use
    // THttpRequest.Delete() but either TWinHttp.Delete(), TWinINet.Delete() or
    // TCurlHttp.Delete() methods
    class function Delete(const aUri: RawUtf8; const aHeader: RawUtf8 = '';
      aIgnoreTlsCertificateErrors: boolean = false; outHeaders: PRawUtf8 = nil;
      outStatus: PInteger = nil; timeout: integer = 0): RawByteString;

    /// will register a compression algorithm
    // - used e.g. to compress on the fly the data, with standard gzip/deflate
    // or custom (synlz) protocols
    // - returns true on success, false if this function or this
    // ACCEPT-ENCODING: header was already registered
    // - you can specify a minimal size (in bytes) below which the content won't
    // be compressed (1024 by default, corresponding to a MTU of 1500 bytes)
    // - the first registered algorithm will be the preferred one for compression
    // within each priority level (the lower aPriority first)
    function RegisterCompress(aFunction: THttpSocketCompress;
      aCompressMinSize: integer = 1024; aPriority: integer = 10): boolean;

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
    /// optional Token for TCurlHttp Authentication
    property AuthToken: SpiUtf8
      read fExtendedOptions.Auth.Token
      write fExtendedOptions.Auth.Token;
    /// custom HTTP "User Agent:" header value
    property UserAgent: RawUtf8
      read fExtendedOptions.UserAgent
      write fExtendedOptions.UserAgent;
    /// how many 3xx status code redirections are allowed
    // - default is 0 - i.e. no redirection
    // - recognized by TWinHttp and TCurlHttp, but not by TWinINet
    property RedirectMax: integer
      read fExtendedOptions.RedirectMax write fExtendedOptions.RedirectMax;
    /// internal structure used to store extended options
    // - will be replicated by TLS.IgnoreCertificateErrors and Auth* properties
    property ExtendedOptions: THttpRequestExtendedOptions
      read fExtendedOptions
      write fExtendedOptions;
    /// some internal field, which may be used by end-user code
    property Tag: PtrInt
      read fTag write fTag;
  published
    /// the remote server host name, as stated specified to the class constructor
    property Server: RawUtf8
      read fServer;
    /// the remote server port number, as specified to the class constructor
    property Port: TNetPort
      read fPort;
    /// if the remote server uses HTTPS, as specified to the class constructor
    property Https: boolean
      read fHttps;
    /// the remote server optional proxy, as specified to the class constructor
    // - you may set 'none' to disable any Proxy, or keep '' to use the OS proxy
    property ProxyName: RawUtf8
      read fExtendedOptions.Proxy;
    /// the remote server optional proxy by-pass list, as specified to the class
    // constructor
    property ProxyByPass: RawUtf8
      read fExtendedOptions.ProxyByPass;
    /// called before and after Upload process
    property OnUpload: TOnHttpRequest
      read fOnUpload write fOnUpload;
    /// called during Upload progression
    // - only implemented by TCurlHttp yet
    property OnUploadProgress: TOnHttpRequestProgress
      read fOnUploadProgress write fOnUploadProgress;
    /// called before and after Download process
    property OnDownload: TOnHttpRequest
      read fOnDownload write fOnDownload;
    /// called during Download progression
    // - only implemented by TCurlHttp yet
    property OnDownloadProgress: TOnHttpRequestProgress
      read fOnDownloadProgress write fOnDownloadProgress;
  end;
  {$M-}

  /// store the actual class of a HTTP/1.1 client instance
  // - may be used to define at runtime which API to be used (e.g. WinHttp,
  // WinINet or LibCurl), following the Liskov substitution principle

  THttpRequestClass = class of THttpRequest;

/// returns the best THttpRequest class, depending on the system it runs on
// - i.e. TWinHttp or TCurlHttp, or raise an EHttpSocket exception
// - consider using TSimpleHttpClient if you just need a simple connection
function MainHttpClass: THttpRequestClass;

/// low-level forcing of another THttpRequest class
// - could be used if we found out that the current MainHttpClass failed (which
// could easily happen with TCurlHttp if the library is missing or deprecated)
procedure ReplaceMainHttpClass(aClass: THttpRequestClass);

{$endif USEHTTPREQUEST}


{ ******************** TWinHttp TWinINet classes }

{$ifdef USEWININET}

type
  TWinHttpApi = class;

  /// event callback to track download progress, e.g. in the UI
  // - used in TWinHttpApi.OnProgress property
  // - CurrentSize is the current total number of downloaded bytes
  // - ContentLength is retrieved from HTTP headers, but may be 0 if not set
  TOnWinHttpProgress = procedure(Sender: TWinHttpApi;
    CurrentSize, ContentLength: cardinal) of object;

  /// event callback to process the download by chunks, not in memory
  // - used in TWinHttpApi.OnDownload property
  // - CurrentSize is the current total number of downloaded bytes
  // - ContentLength is retrieved from HTTP headers, but may be 0 if not set
  // - ChunkSize is the size of the latest downloaded chunk, available in
  // the untyped ChunkData memory buffer
  // - implementation should return TRUE to continue the download, or FALSE
  // to abort the download process
  TWinHttpDownload = function(Sender: TWinHttpApi; CurrentSize, ContentLength,
    ChunkSize: cardinal; const ChunkData): boolean of object;

  /// event callback to track upload progress, e.g. in the UI
  // - used in TWinHttpApi.OnUpload property
  // - CurrentSize is the current total number of uploaded bytes
  // - ContentLength is the size of content
  // - implementation should return TRUE to continue the upload, or FALSE
  // to abort the upload process
  TWinHttpUpload = function(Sender: TWinHttpApi;
    CurrentSize, ContentLength: cardinal): boolean of object;

  /// a class to handle HTTP/1.1 request using either WinINet or WinHttp API
  // - both APIs have a common logic, which is encapsulated by this parent class
  // - this abstract class defined some abstract methods which will be
  // implemented by TWinINet or TWinHttp with the proper API calls
  TWinHttpApi = class(THttpRequest)
  protected
    fOnProgress: TOnWinHttpProgress;
    fOnDownload: TWinHttpDownload;
    fOnUpload: TWinHttpUpload;
    fOnDownloadChunkSize: cardinal;
    /// do not add "Accept: */*" HTTP header by default
    fNoAllAccept: boolean;
    /// used for internal connection
    fSession, fConnection, fRequest: HINTERNET;
    function InternalGetInfo(Info: cardinal): RawUtf8; virtual; abstract;
    function InternalGetInfo32(Info: cardinal): cardinal; virtual; abstract;
    function InternalQueryDataAvailable: cardinal; virtual; abstract;
    function InternalReadData(var Data: RawByteString;
      Read: PtrInt; Size: cardinal): cardinal; virtual; abstract;
    function InternalRetrieveAnswer(var Header, Encoding, AcceptEncoding: RawUtf8;
      var Data: RawByteString): integer; override;
  public
    /// returns TRUE if the class is actually supported on this system
    class function IsAvailable: boolean; override;
    /// do not add "Accept: */*" HTTP header by default
    property NoAllAccept: boolean
      read fNoAllAccept write fNoAllAccept;
    /// download would call this method to notify progress of incoming data
    property OnProgress: TOnWinHttpProgress
      read fOnProgress write fOnProgress;
    /// download would call this method instead of filling Data: RawByteString value
    // - may be used e.g. when downloading huge content, and saving directly
    // the incoming data on disk or database
    // - if this property is set, raw TCP/IP incoming data would be supplied:
    // compression and encoding won't be handled by the class
    property OnDownload: TWinHttpDownload
      read fOnDownload write fOnDownload;
    /// upload would call this method to notify progress of outgoing data
    // - and optionally abort sending the data by returning FALSE
    property OnUpload: TWinHttpUpload
      read fOnUpload write fOnUpload;
    /// how many bytes should be retrieved for each OnDownload event chunk
    // - if default 0 value is left, would use 65536, i.e. 64KB
    property OnDownloadChunkSize: cardinal
      read fOnDownloadChunkSize
      write fOnDownloadChunkSize;
  end;

  /// a class to handle HTTP/1.1 request using the WinINet API
  // - The Microsoft Windows Internet (WinINet) application programming interface
  // (API) enables applications to access standard Internet protocols, such as
  // FTP and HTTP/HTTPS, similar to what IE offers
  // - by design, the WinINet API should not be used from a service, since this
  // API may require end-user GUI interaction
  // - note: WinINet is MUCH slower than THttpClientSocket or TWinHttp: do not
  // use this, only if you find some configuration benefit on some old networks
  // (e.g. to diaplay the dialup popup window for a GUI client application)
  TWinINet = class(TWinHttpApi)
  protected
    // those internal methods will raise an EWinINet exception on error
    procedure RaiseFromLastError(const ctxt: ShortString);
    procedure InternalConnect; override;
    procedure InternalCreateRequest(const aMethod, aUrl: RawUtf8); override;
    procedure InternalCloseRequest; override;
    procedure InternalAddHeader(const hdr: RawUtf8); override;
    procedure InternalSendRequest(const aMethod: RawUtf8;
      const aData: RawByteString); override;
    function InternalGetInfo(Info: cardinal): RawUtf8; override;
    function InternalGetInfo32(Info: cardinal): cardinal; override;
    function InternalQueryDataAvailable: cardinal; override;
    function InternalReadData(var Data: RawByteString;
      Read: PtrInt; Size: cardinal): cardinal; override;
  public
    /// relase the connection
    destructor Destroy; override;
  end;

  /// WinINet exception type
  EWinINet = class(EHttpSocket)
  protected
    fLastError: integer;
  published
    /// the associated WSAGetLastError value
    property LastError: integer
      read fLastError;
  end;

  /// a class to handle HTTP/1.1 request using the WinHttp API
  // - has a common behavior as THttpClientSocket() but seems to be faster
  // over a network and is able to retrieve the current proxy settings
  // (if available) and handle secure https connection - so it seems to be the
  // class to use in your client programs
  // - WinHttp does not share any proxy settings with Internet Explorer.
  // The WinHttp proxy configuration is set by either
  // $ proxycfg.exe
  // on Windows XP and Windows Server 2003 or earlier, either
  // $ netsh.exe
  // on Windows Vista and Windows Server 2008 or later; for instance,
  // you can run either:
  // $ proxycfg -u
  // $ netsh winhttp import proxy source=ie
  // to use the current user's proxy settings for Internet Explorer (under 64-bit
  // Vista/Seven, to configure applications using the 32 bit WinHttp settings,
  // call netsh or proxycfg bits from %SystemRoot%\SysWOW64 folder explicitly)
  // - Microsoft Windows HTTP Services (WinHttp) is targeted at middle-tier and
  // back-end server applications that require access to an HTTP client stack
  TWinHttp = class(TWinHttpApi)
  protected
    // you can override this method e.g. to disable/enable some protocols
    function InternalGetProtocols: cardinal; virtual;
    // those internal methods will raise an EWinHttp exception on error
    procedure InternalConnect; override;
    procedure InternalCreateRequest(const aMethod, aUrl: RawUtf8); override;
    procedure InternalCloseRequest; override;
    procedure InternalAddHeader(const hdr: RawUtf8); override;
    procedure InternalSendRequest(const aMethod: RawUtf8;
      const aData: RawByteString); override;
    function InternalGetInfo(Info: cardinal): RawUtf8; override;
    function InternalGetInfo32(Info: cardinal): cardinal; override;
    function InternalQueryDataAvailable: cardinal; override;
    function InternalReadData(var Data: RawByteString;
      Read: PtrInt; Size: cardinal): cardinal; override;
    procedure RaiseFromLastError(const ctxt: ShortString);
  public
    /// relase the connection
    destructor Destroy; override;
  end;

  /// WinHttp exception type
  EWinHttp = class(ESynException);

var
  /// global flag to enable HTTP proxy detection at OS level for TWinHttp
  // - as if Windows 8.1 and newer is detected
  // - may be useful if {$R Vista.res} manifest is not available in the project,
  // so only Windows 7 is detected by the executable
  WinHttpForceProxyDetection: boolean;

{$endif USEWININET}

{$ifdef USELIBCURL}

type
  /// TCurlHttp exception type
  ECurlHttp = class(ExceptionWithProps)
  protected
    fError: TCurlResult;
  public
    constructor Create(error: TCurlResult; const Msg: string;
      const Args: array of const); overload;
  published
    property Error: TCurlResult
      read fError;
  end;

  /// a class to handle HTTP/1.1 request using the libcurl library
  // - libcurl is a free and easy-to-use cross-platform URL transfer library,
  // able to directly connect via HTTP or HTTPS on most Linux systems
  // - under a 32 bit Linux system, the libcurl library (and its dependencies,
  // like OpenSSL) may not be installed - you can add it via your package
  // manager, e.g. on Ubuntu:
  // $ sudo apt-get install libcurl3
  // - under a 64-bit Linux system, if compiled into linux-i386 target, you
  // should install the 32-bit flavor of libcurl, e.g. on Ubuntu:
  // $ sudo apt-get install libcurl3:i386
  // - will use in fact libcurl.so, so either libcurl.so.3 or libcurl.so.4,
  // depending on the default version available on the system
  TCurlHttp = class(THttpRequest)
  protected
    fHandle: pointer;
    fRootURL: RawUtf8;
    fIn: record
      Headers: pointer;
      DataOffset: integer;
      URL, Method: RawUtf8;
      Data: RawByteString;
    end;
    fOut: record
      Header, Encoding, AcceptEncoding: RawUtf8;
      Data: RawByteString;
    end;
    fTls: record
      CertFile, CACertFile, KeyName, PassPhrase: RawUtf8;
    end;
    fLast: record
      dlTotal, dlNow, ulTotal, ulNow: Int64;
    end;
    procedure InternalConnect; override;
    procedure InternalCreateRequest(const aMethod, aUrl: RawUtf8); override;
    procedure InternalSendRequest(const aMethod: RawUtf8;
      const aData: RawByteString); override;
    function InternalRetrieveAnswer(var Header, Encoding, AcceptEncoding: RawUtf8;
      var Data: RawByteString): integer; override;
    procedure InternalCloseRequest; override;
    procedure InternalAddHeader(const hdr: RawUtf8); override;
    function GetCACertFile: RawUtf8;
    procedure SetCACertFile(const aCertFile: RawUtf8);
  public
    /// returns TRUE if the class is actually supported on this system
    class function IsAvailable: boolean; override;
    /// release the connection
    destructor Destroy; override;
    /// allow to set a CA certification file without touching the client certification
    property CACertFile: RawUtf8
      read GetCACertFile write SetCACertFile;
    /// set the client TLS certification details
    // - see CACertFile if you don't want to change the whole client cert info
    // - used e.g. as
    // ! UseClientCertificate('testcert.pem','cacert.pem','testkey.pem','pass');
    procedure UseClientCertificate(
      const aCertFile, aCACertFile, aKeyName, aPassPhrase: RawUtf8);
  end;

{$endif USELIBCURL}

{$ifdef USEDELPHINETHTTP}

type
  /// a class to handle HTTP/1.1 request using the Delphi RTL
  // System.Net.HttpClient, i.e. the TLS stack of the Operating System
  // - used as MainHttpClass on Delphi Android/iOS, which have neither
  // OpenSSL nor libcurl available
  // - OnUploadProgress/OnDownloadProgress are not implemented
  TDelphiNetHttp = class(THttpRequest)
  protected
    fClient: THTTPClient;
    fRequest: IHTTPRequest;
    fRootUrl: RawUtf8;
    fOut: record
      Status: integer;
      Header, Encoding, AcceptEncoding: RawUtf8;
      Data: RawByteString;
    end;
    procedure DoValidateServerCertificate(const Sender: TObject;
      const ARequest: TURLRequest; const Certificate: TCertificate;
      var Accepted: boolean);
    procedure InternalConnect; override;
    procedure InternalCreateRequest(const aMethod, aUrl: RawUtf8); override;
    procedure InternalSendRequest(const aMethod: RawUtf8;
      const aData: RawByteString); override;
    function InternalRetrieveAnswer(var Header, Encoding, AcceptEncoding: RawUtf8;
      var Data: RawByteString): integer; override;
    procedure InternalCloseRequest; override;
    procedure InternalAddHeader(const hdr: RawUtf8); override;
  public
    /// returns TRUE: the RTL is always available
    class function IsAvailable: boolean; override;
    /// release the connection
    destructor Destroy; override;
  end;

{$endif USEDELPHINETHTTP}


const
  /// true if neither TWinHttp nor TCurlHttp are not available on this system
  // - i.e. if MainHttpClass would raise an EHttpSocket
  ONLY_CLIENT_SOCKET = {$ifdef USEHTTPREQUEST} false {$else} true {$endif};


{ ******************** IHttpClient / TSimpleHttpClient Wrappers }

type
  /// an interface to make HTTP client requests
  // - is implemented e.g. by our TSimpleHttpClient class in this unit
  // - may eventually be implemented by any class, even non-mORMot classes from
  // the RTL or Indy
  // - instances of this interface could be used to make HTTP requests on one
  // or several servers
  IHttpClient = interface
    /// simple-to-use entry point of this instance
    // - will adapt to the full Uri (e.g. 'https://synopse.info/forum') and
    // (re)open the proper connection if needed
    // - use Body and Headers properties to retrieve the HTTP body and headers
    function Request(const Uri: RawUtf8; const Method: RawUtf8 = 'GET';
      const Header: RawUtf8 = ''; const Data: RawByteString = '';
      const DataMimeType: RawUtf8 = ''; keepalive: cardinal = 10000): integer; overload;
    /// main entry point of this instance
    // - the overloaded Request() method will call TUri.From() then this method
    function Request(const Uri: TUri; const Method, Header: RawUtf8;
      const Data: RawByteString; const DataMimeType: RawUtf8;
      KeepAlive: cardinal): integer; overload;
    /// quickly check if we can connect to the corresponding server
    // - Server.Address is not used by this method
    // - return '' on success, or any raised Exception error message
    function Connected(const Server: TUri): string;
    /// finalize any existing HTTP/HTTPS connection
    // - the connection will be reestablished on the next Request()
    procedure Close;
    /// access to the raw connection options
    // - we define a pointer to the record and not directly a record property
    // to allow direct modification of any property of the record, e.g. as
    // ! client.connectOptions^.UserAgent := 'MyOwnClient 1.2';
    // ! client.connectOptions^.Tls.IgnoreTlsCertificateErrors := false;
    function Options: PHttpRequestExtendedOptions;
    /// access to the raw TLS settings, i.e. @Options^.TLS
    // - we define a pointer to the record and not directly a record property
    // to allow direct modification of any property of the record, e.g. as:
    // ! client.Tls^.IgnoreTlsCertificateErrors := false
    function Tls: PNetTlsContext;
    /// returns the HTTP body as returned by a previous call to Request()
    function Body: RawByteString;
    /// returns the HTTP status code after the last Request() call
    function Status: integer;
    /// returns an additional error message after the last Request() call
    // - is '' on success, or is typically an exception text with its message
    function LastError: string;
    /// returns the last server URI from Connected() or Request()
    function LastServer: TUri;
    /// returns the HTTP headers as returned by a previous call to Request()
    function Headers: RawUtf8;
    /// retrieve a HTTP header text value after the last Request() call
    function Header(const Name: RawUtf8; out Value: RawUtf8): boolean; overload;
    /// retrieve a HTTP header 64-bit integer value after the last Request() call
    function Header(const Name: RawUtf8; out Value: Int64): boolean; overload;
  end;

  /// abstract implementation class of IHttpClient
  THttpClientAbstract = class(TInterfacedObject, IHttpClient)
  protected
    // the options to be used for connection and authentication
    fConnectOptions: THttpRequestExtendedOptions;
    // last request values
    fUri, fHeaders, fLastContext: RawUtf8;
    fBody: RawByteString;
    fLastError: string;
    fStatus: integer;
    fLastServer: TUri;
  public
    /// finalize the connection
    destructor Destroy; override;
    /// abstract low-level connection method of this class, using an TUri as input
    // - should raise an Exception on issue
    procedure RawConnect(const Server: TUri); virtual; abstract;
    // IHttpClient methods, redirecting to the internal properties or methods
    function Request(const Uri: TUri; const Method, Header: RawUtf8;
      const Data: RawByteString; const DataMimeType: RawUtf8;
      KeepAlive: cardinal): integer; overload; virtual; abstract;
    function Request(const Uri: RawUtf8; const Method: RawUtf8 = 'GET';
      const Header: RawUtf8 = ''; const Data: RawByteString = '';
      const DataMimeType: RawUtf8 = ''; keepalive: cardinal = 10000): integer; overload;
    function Connected(const Server: TUri): string; virtual;
    procedure Close; virtual; abstract;
    function Options: PHttpRequestExtendedOptions; virtual; abstract;
    function Tls: PNetTlsContext;
    function Body: RawByteString;
    function Status: integer;
    function Headers: RawUtf8;
    function LastError: string;
    function LastServer: TUri;
    function Header(const Name: RawUtf8; out Value: RawUtf8): boolean; overload;
    function Header(const Name: RawUtf8; out Value: Int64): boolean; overload;
  end;

  /// simple wrapper around THttpClientSocket/THttpRequest instances
  // - this class will reuse the previous connection if possible, and select the
  // best connection class available on this platform for a given URI
  TSimpleHttpClient = class(THttpClientAbstract)
  protected
    fHttp: THttpClientSocket;
    {$ifdef USEHTTPREQUEST}
    fHttps: THttpRequest;
    fOnlyUseClientSocket: boolean;
    {$endif USEHTTPREQUEST}
    fOnLog: TSynLogProc;
  public
    /// initialize the instance
    // - aOnlyUseClientSocket=true will use THttpClientSocket even for HTTPS
    constructor Create(aOnlyUseClientSocket: boolean = ONLY_CLIENT_SOCKET); reintroduce;
    /// finalize this instance
    destructor Destroy; override;
    /// low-level entry point of this instance, using an TUri as input
    // - rather use the Request() more usable method
    function Request(const Uri: TUri; const Method, Header: RawUtf8;
      const Data: RawByteString; const DataMimeType: RawUtf8;
      KeepAlive: cardinal): integer; override;
    /// low-level connection point of this instance, using an TUri as input
    // - rather use the Connected() more usable method
    procedure RawConnect(const Server: TUri); override;
    /// optional verbose log output, transmitted to THttpClientSocket
    property OnLog: TSynLogProc
      read fOnLog write fOnLog;
    // IHttpClient methods
    procedure Close; override;
    function Options: PHttpRequestExtendedOptions; override;
  end;


{ ******************** TJsonClient JSON requests over HTTP }

type
  /// transient structure used to store a raw IJsonClient response
  // - using such a structure allow the response to be thread-safe processed
  {$ifdef USERECORDWITHMETHODS}
  TJsonResponse = record
  {$else}
  TJsonResponse = object
  {$endif USERECORDWITHMETHODS}
    /// the raw HTTP response status code
    Status: integer;
    /// the queried HTTP verb, e.g. 'GET' or 'POST'
    Method: RawUtf8;
    /// the queried URL, e.g. '/api/hypervisors'
    // - i.e. without its server part, and excluding any ?parameters=...
    Url: RawUtf8;
    /// the raw HTTP response headers (if any)
    Headers: RawUtf8;
    /// the raw HTTP response body
    Content: RawByteString;
    /// reset the content of this response structure
    procedure Init;
    /// set the content of this response structure from previous aClient.Request
    procedure InitFrom(const aMethod, aUrl: RawUtf8; const aClient: IHttpClient);
    /// retrieve a HTTP header text value
    function Header(const Name: RawUtf8; out Value: RawUtf8): boolean; overload;
    /// retrieve a HTTP header 64-bit integer value
    function Header(const Name: RawUtf8; out Value: Int64): boolean; overload;
  end;
  PJsonResponse = ^TJsonResponse;

  /// exception class raised by TJsonClient instances
  EJsonClient = class(EHttpSocket)
  protected
    fResponse: TJsonResponse;
  public
    /// dedicated constructor, setting the associated TJsonResponse
    constructor CreateResp(const Format: RawUtf8; const Args: array of const;
      const Resp: TJsonResponse); virtual;
    /// low-level access to the raw response context
    property Response: TJsonResponse
      read fResponse;
  end;
  /// meta-class of the exceptions raised by TJsonClient instances
  EJsonClientClass = class of EJsonClient;

  IJsonClient = interface;

  /// customize how IJsonClient handle its process, e.g. its parsing
  TJsonClientOptions = set of (
    jcoLogFullRequest,
    jcoResultNoClear,
    jcoHttpExceptionIntercept,
    jcoHttpErrorRaise,
    jcoPayloadWithoutVoid,
    jcoPayloadDateTimeWithZ,
    jcoParseTolerant,
    jcoParseErrorClear,
    jcoParseErrorRaise);

  /// event signature for error callbacks during IJsonClient.Request()
  TOnJsonClientError = procedure(const Sender: IJsonClient;
    const Response: TJsonResponse; const ErrorMsg: ShortString) of object;

  /// event signature for a callback run before each IJsonClient.Request()
  TOnJsonClientBefore = procedure(const Sender: IJsonClient;
    const Method, Action, Body: RawUtf8) of object;

  /// event signature for a callback run after each IJsonClient.Request()
  TOnJsonClientAfter = procedure(const Sender: IJsonClient;
    const Response: TJsonResponse) of object;

  /// an interface to make thread-safe JSON client requests
  // - is implemented e.g. by our TJsonClient class in this unit
  // - don't know anything about the HTTP connection itself but it is connected,
  // so could be actually not using HTTP at all (even run in-process)
  // - can use RTTI for automated input/output JSON serialization of records
  // or dynamic arrays - Request() methods are just wrapper to RttiRequest()
  // - errors are handled as TOnJsonClientError callbacks, either for each
  // Request(), or globally via the OnError property
  // - all those methods are thread-safe, protected by an OS mutex/lock
  IJsonClient = interface
    // some property helpers
    function GetOnError: TOnJsonClientError;
    procedure SetOnError(const Event: TOnJsonClientError);
    function GetOnBefore: TOnJsonClientBefore;
    procedure SetOnBefore(const Event: TOnJsonClientBefore);
    function GetOnAfter: TOnJsonClientAfter;
    procedure SetOnAfter(const Event: TOnJsonClientAfter);
    function GetOptions: TJsonClientOptions;
    procedure SetOptions(Value: TJsonClientOptions);
    function GetUrlEncoder: TUrlEncoder;
    procedure SetUrlEncoder(Value: TUrlEncoder);
    function GetCookies: RawUtf8;
    procedure SetCookies(const Value: RawUtf8);
    function GetDefaultHeaders: RawUtf8;
    procedure SetDefaultHeaders(const Value: RawUtf8);
    /// raw access to the HTTP client itself
    // - Http.Options^ could be used e.g. to tune the connection (proxy or TLS),
    // or to change the authentication method
    // - direct access to this interface methods is not thread-safe
    function Http: IHttpClient;
    /// check if the client is actually connected to the server
    // - return '' on success, or a text error (typically an Exception.Message)
    function Connected: string;
    /// set Http.Options^.Auth.Token/Scheme with a given wraBearer token
    // - will disable authentication if Token = ''
    procedure SetBearer(const Token: SpiUtf8);
    /// can specify an additional default header to the HTTP request
    // - could be used e.g. as
    // ! Client.AddDefaultHeader('Authorization', 'Wawi '+ GetApiKey);
    procedure AddDefaultHeader(const Name, Value: RawUtf8);
    /// Request execution, with no JSON parsing using RTTI
    procedure Request(const Method, Action: RawUtf8;
      const CustomError: TOnJsonClientError = nil); overload;
    /// Request execution, with output only JSON parsing using RTTI
    procedure Request(const Method, Action: RawUtf8;
      var Res; ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError = nil); overload;
    /// parameterized Request execution, with no JSON parsing using RTTI
    procedure Request(const Method, ActionFmt: RawUtf8;
      const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
      const CustomError: TOnJsonClientError = nil); overload;
    /// parameterized Request execution, with output only JSON parsing using RTTI
    procedure Request(const Method, ActionFmt: RawUtf8;
      const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
      var Res; ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError = nil); overload;
    /// parameterized Request execution, with input/output JSON parsing using RTTI
    procedure Request(const Method, ActionFmt: RawUtf8;
      const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
      const Payload; var Res; PayloadInfo, ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError = nil); overload;
    /// main Request execution, with optional input/output JSON parsing using RTTI
    // - if Payload/PayloadInfo or Res/ResInfo is nil, corresponding input
    // Payload or output Res variable will be ignored
    // - will optionally call CustomError, to thread-safely handle errors
    // dedicated to this actual request - with fallback to OnError global property
    procedure RttiRequest(const Method, Action, Headers: RawUtf8;
      Payload, Res: pointer; PayloadInfo, ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError);
    /// low-level HTTP request execution
    // - won't raise any exception on HTTP error, nor do any parsing - so could
    // be used manually if you need to send a raw request to the server
    // - is called by RttiRequest(), and implemented e.g. in TJsonClient
    procedure RawRequest(const Method, Action, InType, InBody, InHeaders: RawUtf8;
      var Response: TJsonResponse);
    /// can specify a cookie value to the HTTP request
    // - is void by default
    // - specify a fully constructed 'cookiename: cookievalue; path=...' content
    property Cookies: RawUtf8
      read GetCookies write SetCookies;
    /// can specify a default header to the HTTP request
    // - contains 'Accept: application/json' by default
    property DefaultHeaders: RawUtf8
      read GetDefaultHeaders write SetDefaultHeaders;
    /// event optionally called before any HTTP request
    property OnBefore: TOnJsonClientBefore
      read GetOnBefore write SetOnBefore;
    /// event optionally called after any HTTP request
    // - is called even in case of error, i.e. just before OnError
    property OnAfter: TOnJsonClientAfter
      read GetOnAfter write SetOnAfter;
    /// allow to customize globally any HTTP error
    // - used if CustomError parameter is not set in Request() overloads
    // - if no event is set, TJsonResponse.RaiseForStatus will be called
    property OnError: TOnJsonClientError
      read GetOnError write SetOnError;
    /// allow to customize the process
    // - by default, contains [jcoParseTolerant, jcoHttpErrorRaise]
    property Options: TJsonClientOptions
      read GetOptions write SetOptions;
    /// allow to customize the URL encoding of parameters
    // - by default, contains [ueEncodeNames, ueSkipVoidString]
    property UrlEncoder: TUrlEncoder
      read GetUrlEncoder write SetUrlEncoder;
  end;

  /// abstract thread-safe generic JSON client class, implementing IJsonClient
  // - will implement all JSON and RTTI featured methods, without any actual
  // HTTP connection, which is abstracted to Connected and RawRequest() methods
  TJsonClientAbstract = class(TInterfacedObjectLocked, IJsonClient)
  protected
    fUrlEncoder: TUrlEncoder;
    fOptions: TJsonClientOptions;
    fOnError: TOnJsonClientError;
    fOnBefore: TOnJsonClientBefore;
    fOnAfter: TOnJsonClientAfter;
    fOnLog: TSynLogProc;
    function CheckRequestError(const Response: TJsonResponse;
      const CustomError: TOnJsonClientError): boolean;
  public
    // IJsonClient methods
    function GetOnError: TOnJsonClientError;
    procedure SetOnError(const Event: TOnJsonClientError); virtual;
    function GetOnBefore: TOnJsonClientBefore;
    procedure SetOnBefore(const Event: TOnJsonClientBefore); virtual;
    function GetOnAfter: TOnJsonClientAfter;
    procedure SetOnAfter(const Event: TOnJsonClientAfter); virtual;
    function GetOptions: TJsonClientOptions;
    procedure SetOptions(Value: TJsonClientOptions);
    function GetUrlEncoder: TUrlEncoder;
    procedure SetUrlEncoder(Value: TUrlEncoder);
    function GetCookies: RawUtf8; virtual; abstract;
    procedure SetCookies(const Value: RawUtf8); virtual; abstract;
    function GetDefaultHeaders: RawUtf8; virtual; abstract;
    procedure SetDefaultHeaders(const Value: RawUtf8); virtual; abstract;
    function Http: IHttpClient; virtual; abstract;
    procedure SetBearer(const Token: SpiUtf8); virtual;
    procedure AddDefaultHeader(const Name, Value: RawUtf8); virtual; abstract;
    function Connected: string; virtual; abstract;
    procedure RawRequest(const Method, Action, InType, InBody, InHeaders: RawUtf8;
      var Response: TJsonResponse); virtual; abstract;
    procedure RttiRequest(const Method, Action, Headers: RawUtf8;
      Payload, Res: pointer; PayloadInfo, ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError); overload;
    procedure Request(const Method, Action: RawUtf8;
      const CustomError: TOnJsonClientError = nil); overload;
    procedure Request(const Method, ActionFmt: RawUtf8;
      const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
      const CustomError: TOnJsonClientError = nil); overload;
    procedure Request(const Method, Action: RawUtf8;
      var Res; ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError = nil); overload;
    procedure Request(const Method, ActionFmt: RawUtf8;
      const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
      var Res; ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError = nil); overload;
    procedure Request(const Method, ActionFmt: RawUtf8;
      const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
      const Payload; var Res; PayloadInfo, ResInfo: PRttiInfo;
      const CustomError: TOnJsonClientError = nil); overload;
    /// event optionally called before any HTTP request
    property OnBefore: TOnJsonClientBefore
      read GetOnBefore write SetOnBefore;
    /// event optionally called after any HTTP request
    property OnAfter: TOnJsonClientAfter
      read GetOnAfter write SetOnAfter;
    /// allow to globally customize any HTTP error
    // - used if CustomError parameter is not set in Request() overloads
    // - if no event is set, TJsonResponse.RaiseForStatus will be called
    property OnError: TOnJsonClientError
      read GetOnError write SetOnError;
    /// allow to customize the process
    // - by default, contains [jcoParseTolerant, jcoHttpErrorRaise]
    property Options: TJsonClientOptions
      read GetOptions write SetOptions;
    /// allow to customize the URL encoding of parameters
    // - by default, contains [ueEncodeNames, ueSkipVoidString]
    property UrlEncoder: TUrlEncoder
      read GetUrlEncoder write SetUrlEncoder;
    /// optional log of the client side process
    // - could be assigned to the TSynLog.DoLog class method
    property OnLog: TSynLogProc
      read fOnLog write fOnLog;
  end;

  /// thread-safe generic JSON client class over HTTP, implementing IJsonClient
  TJsonClient = class(TJsonClientAbstract)
  protected
    fHttp: IHttpClient;
    fServerUri: TUri;
    fBaseUri, fDefaultHeaders, fCookies, fInHeaders: RawUtf8;
    fKeepAlive: integer;
    procedure SetInHeaders;
  public
    /// initialize the instance, over a HTTP server
    // - you can then set the needed HttpOptions^, then call the Connected method
    // to check if it is actually connected
    constructor Create(const aServerAddress: RawUtf8; const aBaseUri: RawUtf8 = '';
      aKeepAlive: integer = 5000; aOnlyUseSocket: boolean = ONLY_CLIENT_SOCKET);
      reintroduce; virtual;
    /// finalize the instance, and its associated lock
    destructor Destroy; override;
    /// raw access to the HTTP options for the connection, e.g. TLS or Auth
    function HttpOptions: PHttpRequestExtendedOptions;
    // IJsonClient methods
    function GetCookies: RawUtf8; override;
    procedure SetCookies(const Value: RawUtf8); override;
    function GetDefaultHeaders: RawUtf8; override;
    procedure SetDefaultHeaders(const Value: RawUtf8); override;
    procedure AddDefaultHeader(const Name, Value: RawUtf8); override;
    function Http: IHttpClient; override;
    function Connected: string; override;
    procedure RawRequest(const Method, Action, InType, InBody, InHeaders: RawUtf8;
      var Response: TJsonResponse); override;
    /// raw access to the base URI text prepended to each request
    property BaseUri: RawUtf8
      read fBaseUri write fBaseUri;
  end;

var
  /// default options for mormot.net.openapi client class constructors
  OPENAPI_OPTIONS: TJsonClientOptions =
    [jcoParseTolerant, jcoHttpErrorRaise];
  /// default encoding for mormot.net.openapi client class constructors
  OPENAPI_URLENCODER: TUrlEncoder =
    [ueEncodeNames, ueSkipVoidString, ueSkipVoidValue,
     ueStarNameIsCsv, ueEqualNameIsDirect];


/// a simple wrapper to FindRawUtf8() which converts -1 into 0
// - so could be used for the enums as generated by mormot.net.openapi,
// which have the first item always being ##None as '', e.g. defined as
// ! TEnum1 = (e1None, e1, e2);
// ! const ENUM1_TXT: array[TEnum1] of RawUtf8 = ('', 'one', 'and 2');
function FindCustomEnum(const CustomText: array of RawUtf8;
  const Value: RawUtf8): integer;

/// convert a record using RTTI into URI-encoded mormot.net.openapi "deepObject"
function DeepObjectEncode(Value: pointer; Info: PRttiInfo; const Prefix: RawUtf8): RawUtf8;

/// convert name/value pairs into 'Name: Value'#13#10 HTTP headers
// - as used by IJsonClient.Request() for its HeaderNameValueParams
// - any pair with a void name or value is skipped
function HeadersEncode(const NameValuePairs: array of const): RawUtf8;


{ ************** Cached HTTP Connection to a Remote Server }

type
  /// in-memory storage of one THttpRequestCached entry
  THttpRequestCache = record
    Tag: RawUtf8;
    Content: RawByteString;
  end;
  /// in-memory storage of all THttpRequestCached entries
  THttpRequestCacheDynArray = array of THttpRequestCache;

  /// handles cached HTTP connection to a remote server
  // - use in-memory cached content when HTTP_NOTMODIFIED (304) is returned
  // for an already known ETAG header value
  THttpRequestCached = class(TSynPersistent)
  protected
    fUri: TUri;
    fClient: TSimpleHttpClient;
    fKeepAlive: integer;
    fOnlyUseClientSocket: boolean;
    fCache: TSynDictionary;
  public
    /// initialize the cache for a given server
    // - will call LoadFromUri(aUri, aToken) if aUri <> ''
    // - aKeepAliveSeconds = 0 will force "Connection: Close" HTTP/1.0 requests
    // - an internal cache will be maintained, and entries will be flushed after
    // aTimeoutSeconds - i.e. 15 minutes per default - setting 0 will disable
    // the client-side cache content
    constructor Create(const aUri: RawUtf8; aKeepAliveSeconds: integer = 30;
      aTimeoutSeconds: integer = 15 * 60; const aToken: RawUtf8 = '';
      aOnlyUseClientSocket: boolean = ONLY_CLIENT_SOCKET); reintroduce;
    /// finalize the current connnection and flush its in-memory cache
    // - you may use LoadFromUri() to connect to a new server
    procedure Clear;
    /// specify a new server and an optional authentication token
    // - won't actually connect until Get() is called
    // - aToken is an optional token which will be transmitted as HTTP header:
    // $ Authorization: Bearer <aToken>
    function LoadFromUri(const aUri: RawUtf8; const aToken: RawUtf8 = ''): boolean;
    /// finalize the cache
    destructor Destroy; override;
    /// retrieve a resource from the server, or internal cache
    // - aModified^ = true if server returned a HTTP_SUCCESS (200) with some new
    // content, or aModified^ = false if HTTP_NOTMODIFIED (304) was returned
    function Get(const aAddress: RawUtf8; aModified: PBoolean = nil;
      aStatus: PInteger = nil): RawByteString;
    /// erase one resource from internal cache
    function Flush(const aAddress: RawUtf8): boolean;
    /// read-only access to the connected server
    property URI: TUri
      read fUri;
    /// access to the underlying HTTP client connection class
    // - you can change e.g. Client.Options^ or Client.Tls^ members before Get()
    // - warning: don't assign this instance to a IHttpClient because it is NOT
    // reference counted, and is local to this THttpRequestCached
    property Client: TSimpleHttpClient
      read fClient;
  end;


/// retrieve the content of a web page, using the HTTP/1.1 protocol and GET method
// - this method will use a low-level THttpClientSock socket for plain http URI,
// or TWinHttp/TCurlHttp for any https URI, or if forceNotSocket is set to true
// - see also OpenHttpGet() for direct THttpClientSock call
// - try INetClientProtocol if aUri does not start with http:// or https://
function HttpGet(const aUri: RawUtf8; outHeaders: PRawUtf8 = nil;
  forceNotSocket: boolean = false; outStatus: PInteger = nil;
  timeout: integer = 0; forceSocket: boolean = false;
  ignoreTlsCertError: boolean = false): RawByteString; overload;

/// retrieve the content of a web page, using the HTTP/1.1 protocol and GET method
// - this method will use a low-level THttpClientSock socket for plain http URI,
// or TWinHttp/TCurlHttp for any https URI
// - try INetClientProtocol if aUri does not start with http:// or https://
function HttpGet(const aUri: RawUtf8; const inHeaders: RawUtf8;
  outHeaders: PRawUtf8 = nil; forceNotSocket: boolean = false;
  outStatus: PInteger = nil; timeout: integer = 0; forceSocket: boolean = false;
  ignoreTlsCertError: boolean = false): RawByteString; overload;

/// retrieve the content of a web page, with ignoreTlsCertError=true for https
// - typically used to retrieve reference material online for testing
// - can optionally use a local file as convenient offline cache
// - try INetClientProtocol if aUri does not start with http:// or https://
function HttpGetWeak(const aUri: RawUtf8; const aLocalFile: TFileName = '';
  outStatus: PInteger = nil): RawByteString;


{ ************** Send Email using the SMTP Protocol }

const
  /// the layout of TSmtpConnection.FromText method
  SMTP_DEFAULT = 'user:password@smtpserver:port';

type
  /// may be used to store a connection to a SMTP server
  // - see SendEmail() overloaded function
  {$ifdef USERECORDWITHMETHODS}
  TSmtpConnection = record
  {$else}
  TSmtpConnection = object
  {$endif USERECORDWITHMETHODS}
  public
    /// the SMTP server IP or host name
    Host: RawUtf8;
    /// the SMTP server port (25 by default)
    Port: RawUtf8;
    /// the SMTP user login (if any)
    User: RawUtf8;
    /// the SMTP user password (if any)
    Pass: RawUtf8;
    /// fill the STMP server information from a single text field
    // - expects 'user:password@smtpserver:port' format
    // - if aText equals SMTP_DEFAULT ('user:password@smtpserver:port'),
    // does nothing
    function FromText(const aText: RawUtf8): boolean;
  end;

  /// exception class raised by SendEmail() on raw SMTP process
  ESendEmail = class(ESynException);

  /// how TLS should be applied when sending an email via SendEmail()
  // - stlsNone: plain text connection (typically port 25)
  // - stlsImplicit: TLS from the first byte of the connection (typically port 465)
  // - stlsStartTls: plain connection upgraded to TLS via the STARTTLS command
  // after EHLO (typically the submission port 587, as expected by most providers)
  TSmtpTls = (
    stlsNone,
    stlsImplicit,
    stlsStartTls);

/// send an email using the SMTP protocol
// - retry true on success
// - the Subject is expected to be in plain 7-bit ASCII, so you could use
// SendEmailSubject() to encode it as Unicode, if needed
// - by default, the text body is expected to be in ISO-8859-1, i.e. Utf8ToWinAnsi
// - you can optionally set another encoding charset or force TextCharSet='' to
// expect the 'Content-Type:' to be set in Headers and Text to be the raw body
// (e.g. a multi-part encoded message)
// - set Tls to stlsImplicit for TLS-from-start (port 465) or stlsStartTls to
// upgrade a plain connection via the STARTTLS command (port 587)
// - optional TlsCtx could supply a TNetTlsContext to customize the TLS handshake
// (e.g. TlsCtx^.IgnoreCertificateErrors), used for stlsImplicit and stlsStartTls
function SendEmail(const Server, From, CsvDest, Subject: RawUtf8;
  const Text: RawByteString; const Headers: RawUtf8 = ''; const User: RawUtf8 = '';
  const Pass: RawUtf8 = ''; const Port: RawUtf8 = '25';
  const TextCharSet: RawUtf8  =  'ISO-8859-1'; Tls: TSmtpTls = stlsNone;
  TlsCtx: PNetTlsContext = nil): boolean; overload;

/// send an email using the SMTP protocol via a TSmtpConnection definition
// - retry true on success
// - the Subject is expected to be in plain 7-bit ASCII, so you could use
// SendEmailSubject() to encode it as Unicode, if needed
// - by default, the text body is expected to be in ISO-8859-1, i.e. Utf8ToWinAnsi
// - you can optionally set another encoding charset or force TextCharSet='' to
// expect the 'Content-Type:' to be set in Headers and Text to be the raw body
// (e.g. a multi-part encoded message)
// - if Tls is left to stlsNone, it will be guessed from the port number:
// stlsImplicit for port 465, or stlsStartTls for port 587
function SendEmail(const Server: TSmtpConnection;
  const From, CsvDest, Subject: RawUtf8; const Text: RawByteString;
  const Headers: RawUtf8 = ''; const TextCharSet: RawUtf8  = 'ISO-8859-1';
  Tls: TSmtpTls = stlsNone; TlsCtx: PNetTlsContext = nil): boolean; overload;

/// convert a supplied subject text into an Unicode encoding
// - will convert the text into UTF-8 and append '=?UTF-8?B?'
// - for pre-Unicode versions of Delphi, Text is expected to be already UTF-8
// encoded - since Delphi 2010, it will be converted from UnicodeString
function SendEmailSubject(const Text: string): RawUtf8;



implementation

{$ifdef FPC} // already part of mormot.defines.inc but seems needed with -O2
  {$WARN 5093 off} // function result variable of a managed uninitialized 1
{$endif FPC}


{ ******************** THttpMultiPartStream for multipart/formdata HTTP POST }

{ THttpMultiPartStream }

function THttpMultiPartStream.Add(const name, content, contenttype,
  filename, encoding: RawUtf8): PHttpMultiPartStreamSection;
var
  ns: PtrInt;
  s: RawUtf8;
begin
  if fFlushed then
    EHttpSocket.RaiseUtf8('%.Add(%) after Flush', [self, name]);
  // same logic than MultiPartFormDataEncode() from mormot.core.buffers
  ns := length(fSections);
  SetLength(fSections, ns + 1);
  result := @fSections[ns];
  if name = '' then
    if filename = '' then
      FormatUtf8('field%', [ns], result^.Name)
    else
      FormatUtf8('file%', [fFilesCount], result^.Name)
  else
    result^.Name := MimeHeaderEncode(name);
  result^.Content := content;
  result^.ContentType := contenttype;
  if result^.ContentType = '' then
    result^.ContentType := GetMimeContentType(content, Ansi7ToString(filename));
  if result^.ContentType = '' then
    if filename = '' then
      if (content <> '') and
         (GotoNextNotSpace(pointer(content))^ in ['{', '[', '"']) and
         IsValidJson(content) then
        result^.ContentType := JSON_CONTENT_TYPE_VAR
      else
        result^.ContentType := TEXT_CONTENT_TYPE
    else
      result^.ContentType := BINARY_CONTENT_TYPE;
  result^.FileName := filename;
  if fNested = nil then
  begin
    // compute multipart content type with the main random boundary
    fBound := MultiPartFormDataNewBound(fBounds);
    Join(['multipart/form-data; boundary=', fBound], fMultipartContentType);
  end;
  if filename = '' then
    // simple form field
    FormatUtf8('--%'#13#10 +
      'Content-Disposition: form-data; name="%"'#13#10 +
      'Content-Type: %'#13#10#13#10'%'#13#10,
      [fBound, result^.Name, result^.ContentType, content], s)
  else
  begin
    // file field
    if fRfc2388NestedFiles and
       (fFilesCount = 0) then
    begin
      // if this is the first file, create the RFC 2388 nested "files"
      FormatUtf8('--%'#13#10, [fBound], s);
      fBound := MultiPartFormDataNewBound(fBounds);
      s := FormatUtf8(
        '%Content-Disposition: form-data; name="files"'#13#10 +
        'Content-Type: multipart/mixed; boundary=%'#13#10#13#10'--%'#13#10 +
        'Content-Disposition: file; name="%"; filename="%"'#13#10 +
        'Content-Type: %'#13#10, [{%H-}s, fBound, fBound,
         result^.Name, MimeHeaderEncode(filename), result^.ContentType]);
    end
    else
      // see https://tools.ietf.org/html/rfc7578#appendix-A
      FormatUtf8('--%'#13#10 +
        'Content-Disposition: form-data; name="%"; filename="%"'#13#10 +
        'Content-Type: %'#13#10,
        [fBound, result^.Name, filename, result^.ContentType], s);
    if encoding <> '' then
      s := FormatUtf8('%Content-Transfer-Encoding: %'#13#10, [s, encoding]);
    if content <> '' then
      s := s + #13#10 + content + #13#10
    else
      s := s + #13#10; // a TFileStreamEx content will be appended
    inc(fFilesCount);
  end;
  Append(s);
end;

procedure THttpMultiPartStream.AddContent(const name: RawUtf8;
  const content: RawByteString; const contenttype: RawUtf8;
  const encoding: RawUtf8);
begin
  Add(name, content, contenttype, '', encoding);
end;

procedure THttpMultiPartStream.AddFileContent(const name, filename: RawUtf8;
  const content: RawByteString; const contenttype: RawUtf8;
  const encoding: RawUtf8);
begin
  Add(name, content, contenttype, filename, encoding);
  if (content = '') and
     (filename <> '') then
    Append(#13#10); // AddFile would append this CRLF after the file stream
end;

procedure THttpMultiPartStream.AddFile(const name: RawUtf8;
  const filename: TFileName; const contenttype: RawUtf8);
var
  fs: TStream;
  fn: RawUtf8;
begin
  if fFlushed then // check before opening the file, as Add() would do
    EHttpSocket.RaiseUtf8('%.AddFile(%) after Flush', [self, filename]);
  fs := TFileStreamEx.Create(filename, fmOpenReadShared);
  // an exception is raised in above line if filename is incorrect
  StringToUtf8(ExtractFileName(filename), fn);
  Add(name, '', contenttype, fn, 'binary')^.ContentFile := filename;
  NewStream(fs);
  Append(#13#10);
end;

procedure THttpMultiPartStream.Flush;
var
  i: PtrInt;
  s: RawUtf8;
begin
  if fBounds = nil then
    exit;
  if not fFlushed then
  begin
    // append the closing boundaries only once: Flush is called again by any
    // Seek(0, soBeginning), e.g. from THttpClientSocket.RequestInternal after
    // an explicit Flush, or on retry - the duplicated boundaries exceeded the
    // Content-Length: header and broke the keep-alive connection - see #565
    for i := length(fBounds) - 1 downto 0 do
      s := Join([{%H-}s, '--', fBounds[i], '--'#13#10]);
    Append(s);
    fFlushed := true;
  end;
  inherited Flush; // rewind nested streams and compute fSize
end;


{ ******************** THttpMultiPartDecoder Processing multipart/formdata Input }

function GetQuotedParamValue(var P: PUtf8Char; out Value: RawUtf8): boolean;
var
  b, d: PUtf8Char;
  needescape: boolean;
  tmp: TSynTempBuffer;
begin
  // decode a "quoted-string" parameter value, unescaping any \x quoted-pair
  result := false;
  b := P;
  needescape := false;
  while not (P^ in ['"', #0]) do
  begin
    if P^ = '\' then
      if P[1] <> #0 then
      begin
        inc(P); // an escaped char is part of the value
        needescape := true;
      end;
    inc(P);
  end;
  if P^ <> '"' then
    exit; // unbalanced quote: caller will stop parsing this line
  if needescape then
  begin
    d := tmp.Init(P - b); // unescape into a transient buffer
    while b < P do
    begin
      if (b^ = '\') and
         (b + 1 < P) then
        inc(b);
      d^ := b^;
      inc(d);
      inc(b);
    end;
    tmp.Done(d, Value);
  end
  else
    FastSetString(Value, b, P - b); // no quoted-pair: just copy the value
  inc(P); // ignore the ending quote
  result := true;
end;

function MultiPartFormDataBoundary(const MimeType: RawUtf8;
  out Boundary: RawUtf8): boolean;
var
  p, b: PUtf8Char;
begin
  result := false;
  p := pointer(MimeType);
  if p = nil then
    exit;
  // search for an anchored, case-insensitive boundary= parameter
  repeat
    while not (p^ in [';', '"', #0]) do
      inc(p);
    if p^ = '"' then
    begin
      // skip a quoted parameter value, which may contain ';' - and handle
      // \" quoted-pair escapes as of RFC 9110
      inc(p);
      while not (p^ in ['"', #0]) do
        if (p^ = '\') and
           (p[1] <> #0) then
          inc(p, 2)
        else
          inc(p);
      if p^ = #0 then
        exit; // unbalanced quotes
      inc(p);
      continue;
    end;
    if p^ = #0 then
      exit; // no boundary= parameter
    inc(p); // p^ = ';'
    while p^ in [' ', #9] do
      inc(p);
    if IdemPChar(p, 'BOUNDARY=') then
      break;
  until false;
  inc(p, 9);
  if p^ = '"' then
  begin
    inc(p);
    if not GetQuotedParamValue(p, Boundary) then
      exit; // unbalanced trailing quote
  end
  else
  begin
    b := p;
    while not (p^ in [';', ' ', #9, #0]) do
      inc(p);
    FastSetString(Boundary, b, p - b);
  end;
  result := Boundary <> '';
end;


{ THttpMultiPartDecoderStream }

procedure THttpMultiPartDecoderStream.Rewind;
begin
  fPosition := 0;
  fSize := 0;
end;

function THttpMultiPartDecoderStream.Read(var Buffer; Count: Longint): Longint;
begin
  result := fOwner.PartRead(Buffer, Count);
  if result > 0 then
  begin
    inc(fPosition, result);
    inc(fSize, result); // Size = content length seen so far
  end
  else if fOwner.fState = mpdsError then
    // never mistake a truncated section for a complete one
    EHttpMultiPart.RaiseUtf8(
      '%.Read: malformed or truncated multipart content', [self]);
end;


{ THttpMultiPartDecoder }

constructor THttpMultiPartDecoder.Create(aSource: TStream;
  const aBoundary: RawUtf8; aBufferSize: PtrInt);
var
  i: PtrInt;
begin
  inherited Create;
  if (aBoundary = '') or
     (length(aBoundary) > 256) then
    // RFC 2046 limits boundaries to 70 chars - be lenient, but bounded, so
    // that the minimal work buffer below always holds a full delimiter
    EHttpMultiPart.RaiseUtf8('%.Create: invalid boundary length = %',
      [self, length(aBoundary)]);
  for i := 1 to length(aBoundary) do
    if aBoundary[i] < ' ' then // e.g. CR/LF would corrupt the delimiter
      EHttpMultiPart.RaiseUtf8(
        '%.Create: control char #% in boundary', [self, ord(aBoundary[i])]);
  fSource := aSource;
  Join([#13#10'--', aBoundary], fDelimiter);
  if aBufferSize < 4096 then
    aBufferSize := 4096; // enough for any delimiter (checked above)
  SetLength(fBuffer, aBufferSize);
  fCurrent.Content := THttpMultiPartDecoderStream.Create;
  THttpMultiPartDecoderStream(fCurrent.Content).fOwner := self;
  fState := mpdsPreamble;
end;

constructor THttpMultiPartDecoder.CreateFromContentType(aSource: TStream;
  const aContentType: RawUtf8; aBufferSize: PtrInt; aContext: PUtf8Char);
var
  b: RawUtf8;
begin // aContext is also used to make the constructor unique for C++ binding
  if not MultiPartFormDataBoundary(aContentType, b) then
    EHttpMultiPart.RaiseUtf8(
      '%.CreateFromContentType(%): no boundary in [%]',
      [aContext, self, aContentType]);
  Create(aSource, b, aBufferSize);
end;

destructor THttpMultiPartDecoder.Destroy;
begin
  fCurrent.Content.Free;
  inherited Destroy;
end;

function THttpMultiPartDecoder.Refill: boolean;
var
  n: PtrInt;
begin
  result := false;
  if fBufPos = fBufLen then
  begin
    fBufPos := 0; // void window: just reset, no need to move anything
    fBufLen := 0;
  end
  else if (fBufPos > 0) and
          (fBufLen = length(fBuffer)) then
  begin
    // compact the buffer only once its tail space is exhausted
    n := fBufLen - fBufPos;
    MoveFast(PByteArray(fBuffer)[fBufPos], pointer(fBuffer)^, n);
    fBufLen := n;
    fBufPos := 0;
  end;
  n := length(fBuffer) - fBufLen;
  if (n = 0) or
     fSourceEof then
    exit;
  n := fSource.Read(PByteArray(fBuffer)[fBufLen], n); // may block (pipe)
  if n <= 0 then
    // end of spooled file or closed TPipeStream: the source is expected to
    // block until data is available, and return 0 only at the body end
    fSourceEof := true
  else
  begin
    inc(fBufLen, n);
    result := true;
  end;
end;

function THttpMultiPartDecoder.EnsureBytes(Count: PtrInt): boolean;
begin
  result := true;
  while fBufLen - fBufPos < Count do
    if not Refill then
    begin
      result := false;
      exit;
    end;
end;

const
  MPD_MAXPADDING = 64;      // cap RFC 2046 transport padding after a boundary
  MPD_MAXHEADERLINES = 100; // paranoid limit of header lines per section

function THttpMultiPartDecoder.FindDelimiter(MaxLen: PtrInt;
  out SafeLen: PtrInt): PtrInt;
var
  p: PAnsiChar;
  win, dlen, i, j: PtrInt;
begin
  // search the window for #13#10--boundary, returning its 0-based offset
  // - scan at most MaxLen bytes, so that a small Read() request does not
  // pay for scanning the whole window again and again
  // - if not found, returns -1 and SafeLen = leading bytes which can not
  // be part of a delimiter (i.e. safe to consume as section content)
  result := -1;
  p := PAnsiChar(pointer(fBuffer)) + fBufPos;
  win := fBufLen - fBufPos;
  if win > MaxLen then
    win := MaxLen;
  dlen := length(fDelimiter);
  i := 0;
  while i + dlen <= win do
  begin
    j := ByteScanIndex(pointer(p + i), win - i, 13); // fast SSE2 asm on Intel
    if j < 0 then
    begin
      i := win; // no CR at all -> whole window is content
      break;
    end;
    inc(i, j);
    if i + dlen > win then
      break; // this CR may start a delimiter -> keep in buffer
    if CompareMem(p + i, pointer(fDelimiter), dlen) then
    begin
      SafeLen := i;
      result := i;
      exit;
    end;
    inc(i); // not a delimiter: skip this CR
  end;
  SafeLen := i;
end;

function THttpMultiPartDecoder.CheckTail(Offset: PtrInt;
  out Consumed: PtrInt; out Final: boolean): integer;
var
  p: PAnsiChar;
  avail, i: PtrInt;
begin
  // classify the bytes right after a '--boundary' match at window Offset
  // - returns 1 = genuine boundary, with Consumed tail bytes and Final set
  // for the '--' closing delimiter, 0 = false positive (i.e. the matched
  // bytes are plain section content), -1 = more input needed to decide
  // - a genuine delimiter ends with '--', or LWSP padding and CRLF
  Consumed := 0;
  Final := false;
  result := -1;
  p := PAnsiChar(pointer(fBuffer)) + fBufPos + Offset;
  avail := fBufLen - fBufPos - Offset;
  if avail = 0 then
    exit; // need more input
  if p[0] = '-' then
  begin
    if avail = 1 then
      exit; // need more input
    if p[1] = '-' then
    begin
      Consumed := 2; // final --boundary-- reached: ignore any epilogue
      Final := true;
      result := 1;
    end
    else
      result := 0; // single '-' is content, not a closing delimiter
    exit;
  end;
  i := 0;
  repeat
    if i >= avail then
      exit; // need more input
    case p[i] of
      #13:
        begin
          if i + 1 >= avail then
            exit; // need more input
          if p[i + 1] = #10 then
          begin
            Consumed := i + 2; // padding + CRLF: a new section follows
            result := 1;
          end
          else
            result := 0; // CR not followed by LF is content
          exit;
        end;
      ' ', #9:
        begin
          inc(i); // skip optional transport padding (RFC 2046)
          if i > MPD_MAXPADDING then
          begin
            result := 0; // unreasonable padding is handled as content
            exit;
          end;
        end;
    else
      begin
        result := 0; // unexpected char: not a delimiter, but content
        exit;
      end;
    end;
  until false;
end;

function THttpMultiPartDecoder.SkipPreamble: boolean;
var
  d, dlen, safe, tail: PtrInt;
  final: boolean;
begin
  result := false;
  dlen := length(fDelimiter);
  // the first delimiter may appear at the very start with no leading CRLF
  repeat
    if not EnsureBytes(dlen) then
      exit;
    if not CompareMem(PAnsiChar(pointer(fBuffer)) + fBufPos,
             PAnsiChar(pointer(fDelimiter)) + 2, dlen - 2) then
      break;
    case CheckTail(dlen - 2, tail, final) of
      1:
        begin
          inc(fBufPos, dlen - 2 + tail);
          if final then
            fState := mpdsFinished // void multipart content
          else
            fState := mpdsHeaders;
          result := true;
          exit;
        end;
      0:
        break; // fake first delimiter: handle as preamble below
    else
      if not Refill then
        exit; // truncated right after the first delimiter
    end;
  until false;
  // there is some preamble: discard it up to the first genuine delimiter
  repeat
    d := FindDelimiter(MaxInt, safe); // no scan limit in the preamble
    if d >= 0 then
      case CheckTail(d + dlen, tail, final) of
        1:
          begin
            inc(fBufPos, d + dlen + tail);
            if final then
              fState := mpdsFinished
            else
              fState := mpdsHeaders;
            result := true;
            exit;
          end;
        0:
          begin
            inc(fBufPos, d + 1); // false positive: skip this CR and rescan
            continue;
          end;
      else
        begin
          inc(fBufPos, d); // discard preamble, but keep the pending delimiter
          if not Refill then
            exit; // truncated within a delimiter
          continue;
        end;
      end;
    inc(fBufPos, safe);
    if not Refill then
      exit; // no genuine delimiter in the whole input
  until false;
end;

function THttpMultiPartDecoder.ReadLine(out Line: RawUtf8): boolean;
var
  p: PAnsiChar;
  win, i, j: PtrInt;
begin
  result := false;
  repeat
    p := PAnsiChar(pointer(fBuffer)) + fBufPos;
    win := fBufLen - fBufPos;
    i := fScanned; // don't re-scan bytes already checked before a Refill
    repeat
      j := ByteScanIndex(pointer(p + i), win - i, 13);
      if (j < 0) or
         (i + j + 2 > win) then
      begin
        if j < 0 then
          fScanned := win // no CR in the whole window
        else
          fScanned := i + j; // resume at this pending CR
        break; // no CRLF in the current window
      end;
      inc(i, j);
      if p[i + 1] = #10 then
      begin
        FastSetString(Line, p, i);
        inc(fBufPos, i + 2);
        fScanned := 0;
        result := true;
        exit;
      end;
      inc(i);
    until false;
    if not Refill then
    begin
      fScanned := 0;
      exit; // premature end, or header line bigger than the work buffer
    end;
  until false;
end;

function THttpMultiPartDecoder.ParseHeaders: boolean;
var
  line: RawUtf8;
  P, s: PUtf8Char;
  v: PRawUtf8;
  n: PtrInt;
begin
  result := false;
  fCurrent.Name := '';
  fCurrent.FileName := '';
  fCurrent.ContentType := '';
  fCurrent.Encoding := '';
  n := 0;
  repeat
    if not ReadLine(line) then
      exit; // malformed input
    if line = '' then
      break; // void line = end of this section headers
    inc(n);
    if n > MPD_MAXHEADERLINES then
      exit; // paranoid: don't let a hostile input spin here forever
    // note: matching tolerates any spacing after ':' - more lenient than
    // MultiPartFormDataDecode from mormot.core.buffers, as needed for a
    // server-side decoder receiving requests from any client stack
    P := pointer(line);
    case IdemPCharSep(P,
        'CONTENT-DISPOSITION:|CONTENT-TYPE:|CONTENT-TRANSFER-ENCODING:|') of
      0: // Content-Disposition
        begin
          inc(P, 20);
          // parse name=.. and filename=.. in any order, quoted or as plain token
          repeat
            while P^ in [' ', #9, ';'] do
              inc(P);
            if P^ = #0 then
              break;
            v := nil;
            case IdemPCharSep(P, 'FILENAME=|NAME=|') of
              0:
                begin
                  inc(P, 9);
                  v := @fCurrent.FileName;
                end;
              1:
                begin
                  inc(P, 5);
                  v := @fCurrent.Name;
                end;
            end;
            if v = nil then
            begin
              while not (P^ in [';', #0]) do
                inc(P); // e.g. skip the form-data token itself
              continue;
            end;
            if P^ = '"' then
            begin
              inc(P);
              if not GetQuotedParamValue(P, v^) then
                break; // unbalanced quote: don't parse this line any further
            end
            else
            begin
              s := P;
              while not (P^ in [';', ' ', #9, #0]) do
                inc(P);
              FastSetString(v^, s, P - s);
            end;
          until false;
        end;
      1: // Content-Type
        begin
          inc(P, 13);
          while P^ in [' ', #9] do
            inc(P);
          FastSetString(fCurrent.ContentType, P, StrLen(P));
        end;
      2: // Content-Transfer-Encoding
        begin
          inc(P, 26);
          while P^ in [' ', #9] do
            inc(P);
          FastSetString(fCurrent.Encoding, P, StrLen(P));
        end;
    end;
  until false;
  THttpMultiPartDecoderStream(fCurrent.Content).Rewind;
  fState := mpdsContent;
  result := true;
end;

function THttpMultiPartDecoder.PartRead(var Dest; Count: PtrInt): PtrInt;
var
  dlen, d, safe, tail: PtrInt;
  final: boolean;
begin
  result := 0;
  if (fState <> mpdsContent) or
     (Count <= 0) then
    exit;
  if Count > length(fBuffer) then
    Count := length(fBuffer); // keeps all computations below overflow-free
  dlen := length(fDelimiter);
  while fContentPending = 0 do
  begin
    // scan for the next delimiter, tracking known content in fContentPending
    // so that consecutive small Read() calls don't re-scan the same bytes
    d := FindDelimiter(Count + dlen + MPD_MAXPADDING + 2, safe);
    if d >= 0 then
      case CheckTail(d + dlen, tail, final) of
        1:
          if d = 0 then
          begin
            // we reached this section ending delimiter
            inc(fBufPos, dlen + tail);
            if final then
              fState := mpdsFinished
            else
              fState := mpdsHeaders;
            exit; // returns 0 = end of this section content
          end
          else
            safe := d; // all bytes up to the delimiter are section content
        0:
          safe := d + 1; // false positive: the CR is plain section content
      else
        if fSourceEof then
        begin
          fState := mpdsError; // truncated within a delimiter tail
          exit;
        end
        else
          safe := d; // emit the content before the pending delimiter
      end;
    if safe > 0 then
    begin
      fContentPending := safe;
      break;
    end;
    // not enough content in the window yet
    if not Refill then
    begin
      fState := mpdsError; // premature end: final boundary is missing
      exit;
    end;
  end;
  result := fContentPending;
  if Count < result then
    result := Count;
  MoveFast(PByteArray(fBuffer)[fBufPos], Dest, result);
  inc(fBufPos, result);
  dec(fContentPending, result);
end;

procedure THttpMultiPartDecoder.DrainPart;
var
  tmp: TBuffer64K; // transient stack buffer, as e.g. StreamCopyUntilEnd()
begin
  while PartRead(tmp, SizeOf(tmp)) > 0 do
    ;
end;

function THttpMultiPartDecoder.NextPart: boolean;
begin
  result := false;
  case fState of
    mpdsPreamble:
      if not SkipPreamble then
      begin
        fState := mpdsError;
        exit;
      end;
    mpdsContent:
      DrainPart; // discard any unread content of the previous section
    mpdsHeaders:
      ; // previous section was fully consumed: ready for the next one
  else
    exit; // mpdsFinished, mpdsError
  end;
  if fState <> mpdsHeaders then
    exit;
  result := ParseHeaders;
  if not result then
    fState := mpdsError;
end;

function THttpMultiPartDecoder.Close: boolean;
begin
  while NextPart do
    ; // drain any remaining section
  result := fState = mpdsFinished;
end;


{ ******************** Additional Client Protocols Support }

procedure RegisterNetClientProtocol(
  const Name: RawUtf8; const OnRequest: TOnHttpClientRequest);
var
  m: TMethod;
begin
  if NetClientProtocols.FindAndExtract(Name, m) then // remove any existing
    TObject(m.Data).Free; // was owned by this unit
  if Assigned(OnRequest) then
    NetClientProtocols.Add(Name, OnRequest);
end;


{ TNetClientProtocolFile }

type
  TNetClientProtocolFile = class
  public
    function OnRequest(var http: THttpRequestContext): integer;
  end;

function TNetClientProtocolFile.OnRequest(var http: THttpRequestContext): integer;
var
  fn: TFileName;
begin
  // try PathCreateFromUrl() API on Windows, or parse using TUri on POSIX
  fn := GetFileNameFromUrl(http.CommandResp);
  result := http.ContentFromFile(fn, -1); // into http.Content/ContentStream
  http.Headers := ''; // no custom headers
end;


{ ************** THttpClientSocket Implementing HTTP client over plain sockets }

function DefaultUserAgent(Instance: TObject): RawUtf8;
var
  i: PtrInt;
  P: PShortString;
  name, vers: TShort16;
begin
  // instance class name reduced to uppercase e.g. THttpClientSocket into 'HCS'
  name[0] := #0;
  P := ClassNameShort(Instance);
  for i := 2 to ord(P^[0]) do
    if P^[i] in ['A'..'Z'] then // append uppercase alphabetic chars
      begin
        inc(name[0]);
        name[ord(name[0])] := P^[i];
        if name[0] = #16 then
          break;
      end;
  // note: the framework would identify 'mORMot' pattern in the user-agent
  // header to enable advanced behavior e.g. about JSON transmission
  vers[0] := #0;
  if Executable.Version.Major <> 0 then
    FormatShort('/%', [Executable.Version.Major], vers);
  FormatUtf8('Mozilla/5.0 (' + OS_TEXT + ' ' + CPU_ARCH_TEXT + '; mORMot) %/' +
    SYNOPSE_FRAMEWORK_BRANCH + ' %%',
    [name, Executable.ProgramName, vers], result);
  // 'Mozilla/5.0 (Linux x64; mORMot) HCS/4 Tests/1' for THttpClientSocket 2.4
end;


{ THttpPartials }

function THttpPartials.FromID(aID: THttpPartialID): PHttpPartial;
var
  i: PtrInt;
begin
  result := pointer(fDownload);
  if cardinal(aID) <= fLastID then // aID may be 0 to search for empty slog
    for i := 1 to length(fDownload) do
      if result^.ID = aID then     // fast enough with a few slots
        exit
      else
        inc(result);
  result := nil;
end;

function THttpPartials.FromFile(const FileName: TFileName): PHttpPartial;
var
  n, l: PtrInt;
  p: PAnsiChar;
begin // very ugly but very efficient code
  result := pointer(fDownload);
  if result = nil then
    exit;
  if FileName <> '' then
  begin
    l := PStrLen(PAnsiChar(pointer(FileName)) - _STRLEN)^;
    n := PDALen(PAnsiChar(result) - _DALEN)^ + _DAOFF;
    repeat
      if result^.ID <> 0 then // not a recycled slot
      begin // inlined EqualFileNameNotNull() - comparing backwards
        p := pointer(result^.PartFile);
        if PStrLen(p - _STRLEN)^ = l then
        begin
          l := l * SizeOf(Char); // from WideChar to bytes (no-op for AnsiChar)
          repeat
            dec(l, SizeOf(TStrLen)); // may compare Length header bytes
            if PStrLen(p + l)^ <> PStrLen(@PByteArray(FileName)[l])^ then
              break;
            if l <= 0 then
              exit; // found exact filename
          until false;
        end;
      end;
      inc(result);
      dec(n);
    until n = 0;
  end;
  result := nil;
end;

function THttpPartials.IsVoid: boolean;
begin
  result := (self = nil) or
            (fUsed = 0);
end;

procedure THttpPartials.DoLog(const Fmt: RawUtf8; const Args: array of const);
var
  txt: ShortString;
begin
  FormatShort(Fmt, Args, txt);
  OnLog(sllTrace, '% used=%/%', [txt, fUsed, length(fDownload)], self);
end;

function RawAssociate(http: PHttpRequestContext; partial: PHttpPartial): integer;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := 0;
  if http = nil then
    exit;
  http^.ProgressiveID := partial^.ID;
  PtrArrayAdd(partial^.HttpContext, http);
  result := length(partial^.HttpContext);
end;

function THttpPartials.Add(const Partial: TFileName; ExpectedFullSize: Int64;
  Hash: PHashDigest; Http: PHttpRequestContext; EventualTime: TUnixTime): THttpPartialID;
var
  n: PtrInt;
  p: PHttpPartial;
begin
  result := 0; // unsupported
  if (self = nil) or
     (ExpectedFullSize = 0) then
    exit;
  Safe.WriteLock;
  try
    inc(fLastID);
    result := fLastID; // returns 1,2,3... THttpPartialID (process specific)
    inc(fUsed);
    p := FromID(0); // try to reuse an empty slot
    if p = nil then
    begin
      n := length(fDownload);
      SetLength(fDownload, NextGrow(n)); // need new slots (seldom called)
      p := @fDownload[n];
    end;
    p^.ID := result;
    p^.FullSize := ExpectedFullSize;
    p^.EventualTime := EventualTime;
    p^.PartFile := Partial;
    if Hash <> nil then
    begin
      MoveFast(Hash^, p^.Digest, HASH_SIZE[Hash^.Algo] + 1);
      include(p^.Flags, pHash);
    end;
    n := RawAssociate(Http, p);
  finally
    Safe.WriteUnLock;
  end;
  if Assigned(OnLog) then
    DoLog('Add(%,size=%)=% n=%', [Partial, ExpectedFullSize, result, n]);
end;

function FromHash(p: PHttpPartial; h: PPtrIntArray): PHttpPartial;
var
  l, n: PtrInt;
  d: PPtrIntArray;
begin // optimized O(n) loop with aggressively inlined HashDigestEqual()
  result := p;
  if result = nil then
    exit;
  n := PDALen(PAnsiChar(result) - _DALEN)^ + _DAOFF;
  l := HASH_SIZE[PHashAlgo(h)^] - (SizeOf(PtrInt) - SizeOf(THashAlgo));
  repeat
    if (result^.ID <> 0) and // not a recycled slot
       (pHash in result^.Flags) then
    begin
      d := @result^.Digest;
      if (d^[0] = h^[0]) and
         (MemCmp(@d^[1], @h^[1], l) = 0) then
        exit;
    end;
    inc(result);
    dec(n);
  until n = 0;
  result := nil;
end;

function THttpPartials.Find(const Hash: THashDigest; out Size: Int64;
  aID: PHttpPartialID; Http: PHttpRequestContext): TFileName;
var
  p: PHttpPartial;
  n: integer;
  id: THttpPartialID; // local copy for logging
begin
  Size := 0;
  result := '';
  if aID <> nil then
    aID^ := 0;
  if IsVoid then
    exit;
  Safe.ReadLock;
  try
    p := FromHash(pointer(fDownload), @Hash);
    if p = nil then
      exit;
    Size := p^.FullSize;
    result := p^.PartFile;
    if aID <> nil then
      aID^ := p^.ID;
    id := p^.ID;
    n := RawAssociate(Http, p);
  finally
    Safe.ReadUnLock;
  end;
  if (n <> 0) and
     Assigned(OnLog) then
    DoLog('Find(%)=% added n=%', [result, id, n]);
end;

function THttpPartials.Find(const FileName: TFileName;
  FileExpectedSize: PInt64; Http: PHttpRequestContext): boolean;
var
  p: PHttpPartial;
  n: integer;
  id: THttpPartialID;
begin
  result := false;
  if IsVoid or
     (FileName = '') then
    exit;
  Safe.ReadLock;
  try
    p := FromFile(FileName);
    if p = nil then
      exit;
    result := true;
    if FileExpectedSize <> nil then
      FileExpectedSize^ := p^.FullSize;
    id := p^.ID;
    n := RawAssociate(Http, p);
  finally
    Safe.ReadUnLock; // won't keep ReadLock even if a file name was found
  end;
  if (n <> 0) and
     Assigned(OnLog) then
    DoLog('Find(%)=% added n=%', [FileName, id, n]);
end;

function THttpPartials.FindReadLocked(ID: THttpPartialID): TFileName;
var
  p: PHttpPartial;
begin
  result := '';
  if IsVoid or
     (ID = 0) then
    exit;
  Safe.ReadLock;
  try
    p := FromID(ID);
    if p <> nil then
      result := p^.PartFile;
  finally
    if result = '' then
      Safe.ReadUnLock; // keep ReadLock if a file name was found
  end;
end;

function THttpPartials.Associate(const Hash: THashDigest; Http: PHttpRequestContext): boolean;
var
  p: PHttpPartial;
  n: integer;
  id: THttpPartialID;
  fn: TFileName;
begin
  result := false;
  if IsVoid or
     (Http = nil) then
    exit;
  Safe.WriteLock;
  try
    p := FromHash(pointer(fDownload), @Hash);
    if p = nil then
      exit;
    result := true;
    id := p^.ID; // set always to make Delpĥi compiler happy
    if Assigned(OnLog) then
      fn := p^.PartFile;
    n := RawAssociate(Http, p);
  finally
    Safe.WriteUnLock;
  end;
  if Assigned(OnLog) then
    DoLog('Associate(%)=% n=%', [fn, id, n]);
end;

function THttpPartials.ProcessBody(var Ctxt: THttpRequestContext;
  var Dest: TRawByteStringBuffer; MaxSize: PtrInt): THttpRequestProcessBody;
var
  tix: cardinal;
  fn: TFileName;
  src: THandle;
begin
  result := hrpAbort;
  if IsVoid or
     (Ctxt.ProgressiveID = 0) or // e.g. after Abort()
     not (rfProgressiveStatic in Ctxt.ResponseFlags) then
    exit;
  // prepare to wait for the data to be available
  tix := GetTickSec;
  if Ctxt.ProgressiveTix = 0 then
    Ctxt.ProgressiveTix := tix + STATICFILE_PROGTIMEOUTSEC; // first seen
  // retrieve the file name to be processed
  fn := FindReadLocked(Ctxt.ProgressiveID);
  if fn <> '' then // e.g. after THttpPartials.DoneLocked()
  try
    // process this file within the read lock
    src := FileOpen(fn, fmOpenReadShared); // partial file access
    if ValidHandle(src) then
    try
      // fill up to MaxSize bytes of src file into Dest buffer
      result := Ctxt.ProcessBody(src, Dest, MaxSize);
      case result of
        hrpSend:
          Ctxt.ProgressiveTix := tix + STATICFILE_PROGTIMEOUTSEC; // reset
        hrpWait:
          if tix > Ctxt.ProgressiveTix then
          begin
            if Assigned(OnLog) then
              OnLog(sllWarning, 'ProcessBody: ProgressiveID=% timeout % at %/%',
                [Ctxt.ProgressiveID, fn, FileSize(src), Ctxt.ContentLength], self);
            result := hrpAbort; // never wait forever: abort after 10 seconds
          end;
      else // hrpAbort (hrpDone in THttpServerSocketGeneric.DoProcessBody)
        if Assigned(OnLog) then
          OnLog(sllTrace, 'ProcessBody=% id=% fn=%',
            [ToText(result)^, Ctxt.ProgressiveID], self);
      end;
    finally
      FileClose(src); // the lock protects the file itself
    end
    else if Assigned(OnLog) then
      OnLog(sllLastError, 'ProcessBody: ProgressiveID=% FileOpen % failed',
        [Ctxt.ProgressiveID, fn], self);
  finally
    Safe.ReadUnLock;
  end;
end;

procedure THttpPartials.ReleaseSlot(p: PHttpPartial);
begin
  RecordZero(p, TypeInfo(THttpPartial));
  dec(fUsed);
  if (fUsed = 0) and
     (length(fDownload) > 16) then
    fDownload := nil; // worth releasing the memory
end;

function THttpPartials.DoneLocked(const OldFile, NewFile: TFileName): boolean;
var
  p: PHttpPartial;
  n: integer;
begin
  result := false;
  if IsVoid or
     (OldFile = '') then
    exit;
  n := 0;
  p := FromFile(OldFile);
  if p <> nil then
  begin
    result := true;
    if p^.HttpContext = nil then
      ReleaseSlot(p)
    else
    begin
      p^.PartFile := NewFile; // notify any pending background process
      n := length(p^.HttpContext);
    end;
  end;
  if Assigned(OnLog) then
    DoLog('Done(%,%)=% n=%', [OldFile, NewFile, result, n]);
end;

function THttpPartials.DoneLocked(ID: THttpPartialID): boolean;
var
  p: PHttpPartial;
  n: integer;
begin
  result := false;
  if IsVoid or
     (ID = 0) or
     (cardinal(ID) > fLastID) then
    exit;
  n := 0;
  p := FromID(ID);
  if p <> nil then
  begin
    result := true;
    if p^.HttpContext = nil then
      ReleaseSlot(p) // associated to no background download
    else
      // keep p^.PartFile which may still be available
      n := length(p^.HttpContext);
  end;
  if Assigned(OnLog) then
    DoLog('Done(%)=% n=%', [ID, result, n]);
end;

function THttpPartials.Abort(ID: THttpPartialID): integer;
var
  i: PtrInt;
  p: PHttpPartial;
begin
  // called on aborted partial retrieval
  result := 0; // returns the number of changed entries
  if IsVoid or
     (ID = 0) or
     (cardinal(ID) > fLastID) then
    exit;
  Safe.WriteLock;
  try
    p := FromID(ID);
    if p <> nil then
    begin
      if p^.HttpContext <> nil then
      begin
        for i := 0 to length(p^.HttpContext) - 1 do
          try
            p^.HttpContext[i].ProgressiveID := 0; // abort THttpServer.Process
            inc(result);
          except
            on E: Exception do // paranoid
              if Assigned(OnLog) then
                OnLog(sllWarning, 'Abort: HttpContext[%] raised %', [i, E], self);
          end;
        p^.HttpContext := nil;
      end;
      ReleaseSlot(p);
    end;
  finally
    Safe.WriteUnLock;
  end;
  if Assigned(OnLog) then
    DoLog('Abort(%)=%', [ID, result]);
end;

procedure THttpPartials.Remove(Sender: PHttpRequestContext);
var
  p: PHttpPartial;
  err: TShort23;
  n: integer;
begin
  // nominal case, when the partial retrieval has eventually successed
  if IsVoid or
     (Sender = nil) or
     (Sender.ProgressiveID = 0) then // e.g. for HEAD with no actual download
    exit;
  n := 0;
  err[0] := #0;
  Safe.WriteLock;
  try
    p := FromID(Sender.ProgressiveID);
    if p <> nil then
    begin
      if (Sender^.State = hrsResponseDone) and // not called from client abort
         not (pFinished in p^.Flags) then // file has just been fully downloaded
      begin
        include(p^.Flags, pFinished);     // mark file as fully available
        if p^.EventualTime <> 0 then      // not used yet by proxy/peer servers
          if FileSetDateFromUnixUtc(p^.PartFile, p^.EventualTime) then
            err := ' FileSetDate'
          else
            err := ' FileSetDate failed';
      end;
      PtrArrayDelete(p^.HttpContext, Sender);
      if p^.HttpContext = nil then
        ReleaseSlot(p) // release this partial for the last http usage
      else
        n := length(p^.HttpContext);
    end;
  finally
    Safe.WriteUnLock;
  end;
  if Assigned(OnLog) then
    DoLog('Remove(%)=% n=%%', [Sender.ProgressiveID, BOOL_STR[p <> nil], n, err]);
end;


{ THttpClientSocketWGet }

procedure THttpClientSocketWGet.Clear;
begin
  RecordZero(@self, TypeInfo(THttpClientSocketWGet));
end;

function THttpClientSocketWGet.WGet(const url: RawUtf8;
  const destfile: TFileName; const tunnel: RawUtf8; tls: PNetTlsContext;
  sockettimeout: cardinal; redirectmax: integer): TFileName;
var
  s: THttpClientSocket;
  u: RawUtf8;
begin
  s := THttpClientSocket.OpenUri(url, u, tunnel, sockettimeout, tls);
  try
    s.RedirectMax := redirectmax;
    result := s.WGet(u, destfile, self);
    if tls <> nil then
      tls^ := s.TLS; // copy peer info to the TLS context (may be redirected)
  finally
    s.Free;
  end;
end;

procedure THttpClientSocketWGet.SetStep(Step: TWGetStep;
  const ContextArgs: array of const);
var
  txt: RawUtf8;
begin
  include(OutSteps, Step);
  if Assigned(OnStep) or
     Assigned(LogSteps) then
  begin
    txt := Make(ContextArgs);
    if Assigned(OnStep) then
      OnStep(Step, txt);
    if Assigned(LogSteps) then
      LogSteps(sllCustom1, 'WGet %: %', [ToText(Step)^, txt]);
  end;
end;


function WGet(const url: RawUtf8; const destfile: TFileName;
  const tunnel: RawUtf8; hasher: TStreamRedirectClass; const hash: RawUtf8;
  tls: PNetTlsContext; sockettimeout: cardinal; redirectmax: integer;
  consoledisplay: boolean): string;
var
  params: THttpClientSocketWGet;
begin
  try
    if destfile = '' then
      EHttpSocket.RaiseUtf8('WGet(destfile='''') for %', [url]);
    params.Clear;
    params.Resume := true;
    params.Hasher := hasher;
    params.Hash := hash;
    if consoledisplay then
      params.OnProgress := TStreamRedirect.ProgressStreamToConsole;
    if params.WGet(url, destfile,
         tunnel, tls, sockettimeout, redirectmax) = destfile then
      result := ''
    else
      result := 'WGet: unexpected destfile'; // paranoid
  except
    on E: Exception do
      FormatString('[%] %', [E, E.Message], result);
  end;
end;

function ToText(wgs: TWGetStep): PShortString;
begin
  result := GetEnumName(TypeInfo(TWGetStep), ord(wgs));
end;

function ToText(wgs: TWGetSteps; trimmed: boolean): RawUtf8;
begin
  result := GetSetName(TypeInfo(TWGetSteps), wgs, trimmed);
end;

function ToText(st: TWGetAlternateState; trimmed: boolean): RawUtf8;
begin
  result := GetSetName(TypeInfo(TWGetAlternateState), st, trimmed);
end;

{$ifdef USEWININET}
procedure GetWinProxyForUri(const uri: TUri; var proxy: RawUtf8);
var
  pi: TProxyInfo;
begin
  if WinHttpGetProxyInfo(Utf8ToSynUnicode(uri.URI({norm=}true)), pi) <> 0 then
    exit;
  proxy := SynUnicodeToUtf8(pi.URL);
  if (pi.Bypass <> '') and
     ProxyByPassMatch(uri.Server,
       StringReplaceChars(SynUnicodeToUtf8(pi.Bypass), ' ', ';')) then
    proxy := '';
end;
{$endif USEWININET}

function GetProxyForUri(const uri: TUri; fromSystem: boolean): RawUtf8;
var
  noproxy: RawUtf8;
begin
  result := '';
  if not (uri.UriScheme in HTTP_SCHEME) then
    exit;
  if not uri.Https or
     not GetSystemEnv('HTTPS_PROXY', result{%H-}) then // from cache
    result := GetSystemEnv('HTTP_PROXY');
  if (result <> '') and
     GetSystemEnv('NO_PROXY', noproxy) then
  begin
    if NoProxyMatch(uri.Server, noproxy) then
      result := '';
    exit;
  end;
  {$ifdef USEWININET}
  if (result = '') and
     fromSystem then
    // no environment variable was set -> try using mormot.lib.winhttp
    GetWinProxyForUri(uri, result);
  {$endif USEWININET}
end;

function GetSystemProxyUri(const uri: TUri; const proxy, bypass: RawUtf8;
  var temp: TUri): PUri;
begin
  if IsNone(proxy) or
     (uri.Server = '') or
     (not (uri.UriScheme in HTTP_SCHEME)) or
     IsLocalHost(pointer(uri.Server)) or   // no proxy for "127.x.x.x"
     ((bypass <> '') and
      ProxyByPassMatch(uri.Server, bypass)) or
     (DefaultHttpClientSocketProxyNotForIp4 and
      NetIsIP4(pointer(uri.Server))) then  // plain "1.2.3.4" IP has no proxy
    result := nil
  else if (proxy <> '') and
          temp.From(proxy) then
    result := @temp
  else if DefaultHttpClientSocketProxy.Server <> '' then
    result := @DefaultHttpClientSocketProxy
  else if temp.From(GetProxyForUri(uri, DefaultHttpClientSocketProxyAuto)) then
    result := @temp
  else
    result := nil;
end;

function GetSystemProxyUri(const uri, proxy: RawUtf8; var temp: TUri;
  const bypass: RawUtf8): PUri;
var
  u: TUri;
begin
  if u.From(uri) then
    result := GetSystemProxyUri(u, proxy, bypass, temp)
  else
    result := nil;
end;

function GetSystemProxy(const uri: RawUtf8): RawUtf8;
var
  u: TUri;
begin
  if DefaultHttpClientSocketProxy.Server <> '' then
    result := DefaultHttpClientSocketProxy.URI
  else if u.From(uri) then
    result := GetProxyForUri(u, DefaultHttpClientSocketProxyAuto)
  else
    result := '';
end;

function ProxyMatch(const Text: RawUtf8; Rule: PUtf8Char; RuleLen: PtrInt): boolean;
var
  t, r, star, retry: PtrInt;
begin
  result := false;
  t := 1;    // Text[] is 1-indexed
  r := 0;    // Rule[] is 0-indexed
  star := 0; // follow r = Rule[] index
  retry := 0;
  while t <= length(Text) do
    if (r < RuleLen) and
       (Rule[r] = '*') then
    begin
      inc(r);
      star := r;
      retry := t;
    end
    else if (r < RuleLen) and
            (NormToUpperAnsi7[Text[t]] = NormToUpperAnsi7[Rule[r]]) then
    begin
      inc(t);
      inc(r);
    end
    else if star <> 0 then
    begin
      r := star;
      inc(retry);
      t := retry;
    end
    else
      exit;
  while (r < RuleLen) and
        (Rule[r] = '*') do
    inc(r);
  result := r >= RuleLen;
end;

function ProxyByPassMatch(const Host, ByPass: RawUtf8): boolean;
var
  rule, p: PUtf8Char;
  rulelen: PtrInt;
begin
  if Host <> '' then
  begin
    result := true;
    p := pointer(ByPass);
    while p <> nil do
    begin
      rulelen := GetNextItemTrimedBuffer(p, ';', rule);
      if rulelen <> 0 then
        if PropNameEquals('<local>', pointer(rule), rulelen) then
        begin
          if PosExChar('.', Host) = 0 then
            exit;
        end
        else if ProxyMatch(Host, rule, rulelen) then
          exit;
    end;
  end;
  result := false;
end;

function NoProxyMatch(const Host, NoProxy: RawUtf8): boolean;
var
  rule, p, h: PUtf8Char;
  rulelen, hostlen: PtrInt;
  isip: boolean;
begin
  hostlen := length(Host);
  if (hostlen <> 0) and
     (NoProxy <> '') then
  begin
    result := true;
    h := pointer(Host);
    isip := NetIsIP4(h) or
            NetIsIP6(h);
    p := pointer(NoProxy);
    while p <> nil do
    begin
      rulelen := GetNextItemTrimedBuffer(p, ',', rule);
      if rulelen = 0 then
        continue;
      // '*' means no proxy for anything
      if (rulelen = 1) and
         (rule^ = '*') then
        exit;
      // '.example.com' is the same as 'example.com'
      if rule^ = '.' then
      begin
        inc(rule);
        dec(rulelen);
        if rulelen = 0 then
          continue;
      end;
      if rulelen <= hostlen then
        if IdemPropNameUSameLenNotNull(h + hostlen - rulelen, rule, rulelen) then
          if hostlen = rulelen then
            exit
          else if not isip and
                  (Host[hostlen - rulelen] = '.') then
            exit;
    end;
  end;
  result := false;
end;

function ExtractResourceName(const uri: RawUtf8; sanitize: boolean): RawUtf8;
var
  u: TUri;
begin
  FastAssignNew(result);
  if (uri = '') or
     not u.From(uri) then
    exit;
  result := UrlDecode(u.ResourceName);
  if sanitize and
     not SafeFileNameU(result) then
    result := OnlyChar(result, ['0'..'9', 'A'..'Z', 'a'..'z', '_', '.', '-']);
end;


{ THttpClientSocket }

destructor THttpClientSocket.Destroy;
begin
  fExtendedOptions.Clear;
  inherited Destroy;
end;

procedure THttpClientSocket.DoCreate(aTimeOut: integer);
begin
  if aTimeOut = 0 then
    aTimeOut := HTTP_DEFAULT_RECEIVETIMEOUT;
  if Assigned(OnHttpClientSocketLog) and
     not Assigned(OnLog) then
    OnLog := OnHttpClientSocketLog;
  inherited DoCreate(aTimeOut);
  if fExtendedOptions.UserAgent = '' then
    fExtendedOptions.UserAgent := DefaultUserAgent(self);
  fAccept := '*/*';
end;

constructor THttpClientSocket.OpenUri(const aUri: TUri; const aUriFull,
  aTunnel: RawUtf8; aTimeOut: cardinal; aTLSContext: PNetTlsContext);
begin
  if not (aUri.UriScheme in [usHttp .. usUdp]) and
     NetClientProtocols.FindAndCopy(aUri.Scheme, fOnProtocolRequest) then
  begin
    DoCreate(aTimeOut); // no socket involved - but keep Request() logic
    fOpenUriFull := aUriFull;  // e.g. to call PatchCreateFromUrl() WinAPI
  end
  else
    inherited OpenUri(aUri, aUriFull, aTunnel, aTimeOut, aTLSContext);
end;

constructor THttpClientSocket.OpenOptions(const aUri: TUri;
  var aOptions: THttpRequestExtendedOptions; const aOnLog: TSynLogProc);
begin
  DoOpenOptions(aUri, aOptions, aOnLog, nil);
end;

procedure THttpClientSocket.DoOpenOptions(const aUri: TUri;
  var aOptions: THttpRequestExtendedOptions; const aOnLog: TSynLogProc;
  aClient: TCrtSocket);
begin
  // setup the proper options before any connection
  fExtendedOptions := aOptions;
  DoCreate(fExtendedOptions.CreateTimeoutMS);
  if aClient <> nil then
    SetTimeoutsFrom(aClient)
  else
  begin
    fExtendedOptions.ComputeTimeouts;
    SetTimeouts(fExtendedOptions.ConnectTimeoutMS,
      fExtendedOptions.SendTimeoutMS, fExtendedOptions.ReceiveTimeoutMS);
  end;
  if Assigned(aOnLog) then
    OnLog := aOnLog; // allow to debug ASAP
  if fExtendedOptions.Auth.Scheme = wraDigest then
  begin
    fOnAuthorize := OnAuthorizeDigest; // as AuthorizeDigest()
    fAuthDigestAlgo := daMD5_Sess;
  end
  else if fExtendedOptions.Auth.Scheme in wraNegotiates then
    {$ifdef NOKERBEROSCLIENT}
    EHttpSocket.RaiseUtf8('%.Open: unsupported AuthScheme=%',
      [self, ToText(fExtendedOptions.Auth.Scheme)^]);
    {$else}
    fOnAuthorize := OnAuthorizeSspi;     // as AuthorizeSspiUser()
    {$endif NOKERBEROSCLIENT}
  TLS := fExtendedOptions.TLS;
  SetTunnelForUri(aUri);
  // actually connect to the server (inlined TCrtSock.Open)
  OpenBind(aUri.Server, aUri.Port, {bind=}false, aUri.Https, aUri.Layer);
  aOptions.TLS := TLS; // copy back Peer information after connection
end;

constructor THttpClientSocket.OpenFrom(aClient: TCrtSocket);
var
  u: TUri;
  o: THttpRequestExtendedOptions; // options are copied back with new Peer info
begin
  o := (aClient as THttpClientSocket).fExtendedOptions;
  u.Clear;
  u.Server := aClient.Server;
  u.Port:= aClient.Port;
  u.Https := aClient.ServerTls;
  DoOpenOptions(u, o, aClient.OnLog, aClient);
end;

procedure THttpClientSocket.SetTunnelForUri(const uri: TUri);
var
  temp: TUri;
  proxy: PUri;
begin
  Tunnel.Clear;
  proxy := GetSystemProxyUri(uri, fExtendedOptions.Proxy,
    fExtendedOptions.ProxyByPass, temp);
  if proxy <> nil then
    Tunnel := proxy^;
end;

function THttpClientSocket.SameTunnelForUri(const uri: TUri;
  opt: PHttpRequestExtendedOptions): boolean;
var
  temp: TUri;
  proxy: PUri;
begin
  proxy := GetSystemProxyUri(uri, opt^.Proxy, opt^.ProxyByPass, temp);
  if proxy = nil then
    result := Tunnel.Server = ''
  else
    result := proxy^.Same(Tunnel.Server, Tunnel.Port, Tunnel.Https) and
              (proxy^.User = Tunnel.User) and // proxy credential matters
              (proxy^.Password = Tunnel.Password);
end;

function THttpClientSocket.SameOpenOptions(const aUri: TUri;
  const aOptions: THttpRequestExtendedOptions): boolean;
begin
  result := (aUri.UriScheme in HTTP_SCHEME) and
            aUri.Same(Server, Port, ServerTls) and
            SameNetTlsContext(TLS, aOptions.TLS) and
            fExtendedOptions.SameAuth(@aOptions) and
            (fExtendedOptions.RequestOptions = aOptions.RequestOptions) and
            (fExtendedOptions.ExpectContinueTimeoutMS = aOptions.ExpectContinueTimeoutMS) and
            SameTunnelForUri(aUri, @aOptions);
end;

procedure THttpClientSocket.OpenBind(const aServer, aPort: RawUtf8; doBind,
  aTLS: boolean; aLayer: TNetLayer; aSock: TNetSocket; aReusePort: boolean);
var
  bak: TUri;
  server, port: RawUtf8;
begin
  if doBind then
    EHttpSocket.RaiseUtf8('%.OpenBind with doBind=true', [self]);
  fProxyAuthHeader := '';
  port := aPort;
  if (port = '') and
     (aLayer <> nlUnix) then
    port := DEFAULT_PORT[aTLS];
  if (not aTLS) and // proxy to https:// destination requires CONNECT
     (Tunnel.Server <> '') and
     not Tunnel.Same(aServer, port, Tunnel.Https) then
  begin
    // plain http:// proxy is implemented in RequestSendHeader not via CONNECT
    bak := Tunnel;
    server := aServer; // local copy since OpenBind() overwrites fServer/fPort
    port := aPort;
    try
      Tunnel.Clear; // no CONNECT
      inherited OpenBind(bak.Server, bak.Port, false, bak.Https, bak.Layer);
      fProxyUrl := bak.URI;
      if bak.User <> '' then
        Join(['Proxy-Authorization: Basic ', bak.UserPasswordBase64], fProxyAuthHeader);
      fSocketLayer := aLayer;
      include(fFlags, fProxyHttp);
      if Assigned(OnLog) then
        OnLog(sllTrace, 'Open(%:%) via proxy %', [server, port, fProxyUrl], self);
    finally
      // always restore server and tunnel params for proper retry
      fServer := server;
      fPort := port; // good enough to keep '' for default port 80
      exclude(fFlags, fServerTlsEnabled); // any TLS was about the proxy
      Tunnel := bak;
    end;
  end
  else
    // regular socket creation if no proxy or toward https://
    inherited OpenBind(aServer, aPort, {doBind=}false, aTLS, aLayer);
end;

function THttpClientSocket.RegisterCompress(aFunction: THttpSocketCompress;
  aCompressMinSize, aPriority: integer): boolean;
begin
  result := fCompressList.RegisterFunc(aFunction, aCompressMinSize, aPriority) <> nil;
  if (fCompressList.Algo <> nil) and
     (Http.CompressList = nil) then
    Http.CompressList := @fCompressList; // enable compression for the requests
end;

procedure THttpClientSocket.RequestInternal(var ctxt: THttpClientRequest);
var
  parseropts, savedopts: THttpRequestOptions;
  mustclose: boolean;
  informational: integer;

  procedure DoRetry(const Fmt: RawUtf8; const Args: array of const;
    FatalErrorCode: integer = HTTP_CLIENTERROR; BeforeSend: boolean = false);
  var
    msg: ShortString;
  begin
    FormatShort(Fmt, Args, msg);
    AppendLine(fRequestContext, ['DoRetry ',  msg]);
    //writeln('DoRetry ',byte(ctxt.Retry), ' ', FatalErrorCode, ' / ', msg);
    if Assigned(OnLog) then
       OnLog(sllTrace, 'DoRetry % socket=% fatal=% twice=%',
         [msg, fSock.Socket, FatalErrorCode, BOOL_STR[rMain in ctxt.Retry]], self);
    if Aborted then
      ctxt.Status := HTTP_CLIENTERROR
    else if (ctxt.OutStream <> nil) and
            (ctxt.OutStream.Position <> ctxt.OutStreamInitialPos) then
    begin
      // partial response already written: retry would corrupt the stream
      Close;
      ctxt.Status := FatalErrorCode;
    end
    else if (hcoNoRetry in fExtendedOptions.RequestOptions) or
            (not BeforeSend and
             ((hcoNoRetryAfterSend in fExtendedOptions.RequestOptions) or
              ((hcoNoRetryNonIdempotent in fExtendedOptions.RequestOptions) and
               not IsIdempotent(ctxt.Method)))) then
    begin
      // the server may already have applied this request
      AppendLine(fRequestContext, ['Retry suppressed by RequestOptions']);
      Close; // never reuse a socket with an outstanding/partial response
      ctxt.Status := FatalErrorCode;
    end
    else if rMain in ctxt.Retry then
    begin
      // the second attempt failed: never reuse an incomplete exchange
      Close;
      ctxt.Status := FatalErrorCode;
    end
    else
      try
        // recreate the connection and try again - like TCrtSocket.ReOpen()
        Close;
        OpenBind(fServer, fPort, {bind=}false, ServerTls, fSocketLayer);
        HttpStateReset;
        Http.Options := savedopts;
        include(ctxt.Retry, rMain);
        fLastRequestTix := 0;
        RequestInternal(ctxt); // retry once
      except
        on E: Exception do
        begin
          AppendLine(fRequestContext, [E, ':', E.Message]);
          ctxt.Status := FatalErrorCode;
        end;
      end;
  end;

  procedure ProtocolError(const msg: RawUtf8;
    status: integer = HTTP_CLIENTERROR);
  begin
    AppendLine(fRequestContext, [msg]);
    Close;
    ctxt.Status := status;
  end;

  // return 1 for one complete header block, 0 for an allowed idle timeout,
  // -1 for a transport/protocol failure (DoRetry may already have run)
  function ReadResponse(waitms: integer; allowtimeout: boolean): integer;
  var
    cmd: PUtf8Char;
    pending: TCrtSocketPending;
    loerr, status: integer;
    http10: boolean;
  begin
    loerr := 0;
    result := -1;
    if SockInPending(-1) > 0 then
      pending := cspDataAvailable // the next response may be buffered already
    else
      pending := SockReceivePending(waitms, @loerr);
    case pending of
      cspDataAvailable:
        ;
      cspDataAvailableOnClosedSocket:
        mustclose := true;
      cspNoData:
        begin
          if allowtimeout then
          begin
            result := 0;
            exit;
          end;
          DoRetry('NoData waiting %ms for headers', [waitms]);
          exit;
        end;
    else
      DoRetry('% % waiting %ms for headers',
        [ToText(pending)^, NetErrorText(loerr), waitms]);
      exit;
    end;
    HttpStateReset;
    Http.Options := parseropts;
    Http.CommandResp := '';
    SockRecvLn(Http.CommandResp);
    cmd := pointer(Http.CommandResp);
    if Http.CommandResp = '' then
    begin
      DoRetry('Broken Link - timeout=%ms', [waitms]);
      exit;
    end;
    if (length(Http.CommandResp) < 12) or
       not IdemPChar(cmd, 'HTTP/1.') or
       not (cmd[7] in ['0', '1']) then
    begin
      ProtocolError(Http.CommandResp, HTTP_HTTPVERSIONNONSUPPORTED);
      exit;
    end;
    if (cmd[8] <> ' ') or
       not (cmd[9] in ['1' .. '5']) or
       not (cmd[10] in ['0' .. '9']) or
       not (cmd[11] in ['0' .. '9']) or
       not (cmd[12] in [#0, ' ']) then
    begin
      ProtocolError('Invalid HTTP status line');
      exit;
    end;
    http10 := cmd[7] = '0';
    status := (ord(cmd[9]) - 48) * 100 + (ord(cmd[10]) - 48) * 10 +
              ord(cmd[11]) - 48;
    if not GetHeader((hroHeadersUnfiltered in parseropts) or
                     IsHead(ctxt.Method), {NoHttpReset=}true) then
    begin
      ProtocolError('Invalid HTTP response headers');
      exit;
    end;
    if http10 then
      include(Http.ResponseFlags, rfHttp10);
    if (status = 101) then // the WebSocket client has its own upgrade handshake
    begin
      ProtocolError('Unexpected HTTP protocol switch');
      exit;
    end;
    if status < 200 then
    begin
      inc(informational);
      if (informational > 32) or
         (Http.ContentLength >= 0) or
         (hfTransferChunked in Http.HeaderFlags) then
      begin
        ProtocolError('Invalid or excessive informational HTTP response');
        exit;
      end;
    end;
    if mustclose then
      include(Http.HeaderFlags, hfConnectionClose);
    ctxt.Status := status;
    result := 1;
  end;

var
  res: TNetResult;
  bodystream: TStream;
  loerr, buflen, rd, rr, waitms: integer;
  tix, idle: cardinal;
  dat, chunk: RawByteString;
  expectvalue: RawUtf8;
  expectcontinue, hasbody, gotfinal, sent: boolean;
  start, deadline, remaining: Int64;
begin
  savedopts := Http.Options;
  parseropts := savedopts;
  if hcoHeadersUnfiltered in fExtendedOptions.RequestOptions then
    include(parseropts, hroHeadersUnfiltered);
  if hcoHeadersSanitize in fExtendedOptions.RequestOptions then
    include(parseropts, hroHeadersSanitize);
  mustclose := false;
  informational := 0;
  idle := 0;
  tix := fExtendedOptions.RecreateConnectionAfterSecs;
  if tix <> 0 then
  begin
    tix := GetTickSec;
    if fLastRequestTix <> 0 then
      idle := tix - fLastRequestTix;
  end;
  if Assigned(OnLog) then
  begin
    QueryPerformanceMicroSeconds(start);
    OnLog(sllTrace, 'RequestInternal % %:%/% flags=% idle=% retry=%',
      [ctxt.Method, fServer, fPort, ctxt.Url, ToText(Http.HeaderFlags),
       idle, byte(ctxt.Retry)], self);
  end;
  Http.Content := '';
  if Aborted then
    ctxt.Status := HTTP_CLIENTERROR
  else if (hfConnectionClose in Http.HeaderFlags) or
          not SockIsDefined then
    DoRetry('connection closed', [], HTTP_CLIENTERROR, {BeforeSend=}true)
  else if (idle <> 0) and
          (idle > fExtendedOptions.RecreateConnectionAfterSecs) then
    DoRetry('connection %s idle', [idle], HTTP_CLIENTERROR, {BeforeSend=}true)
  else if not fSock.Available(@loerr, {nowait=}false) then // from TCP keepalive
    DoRetry('connection broken (socketerror=%)', [NetErrorText(loerr)],
      HTTP_CLIENTERROR, {BeforeSend=}true)
  else if not SockConnected then
    DoRetry('getpeername() failed', [], HTTP_CLIENTERROR, {BeforeSend=}true)
  else
  try
    // send request - we use SockSend because writeln() is calling flush()
    try
      // prepare headers
      RequestSendHeader(ctxt.Url, ctxt.Method);
      buflen := fSndBufLen;
      if ctxt.KeepAliveSec = 0 then
        SockSend('Connection: Close')
      else if fProxyHttp in fFlags then
        SockSend('Proxy-Connection: Keep-Alive') // as curl does
      else
        SockSend(['Connection: Keep-Alive'#13#10 +
                  'Keep-Alive: timeout=', ctxt.KeepAliveSec]);
      dat := ctxt.Data; // local var copy for Data to be compressed in-place
      if ctxt.InStream <> nil then
        // InStream may be a THttpMultiPartStream -> Seek(0) calls Flush, so
        // that its Size is known when Content-Length: is computed below
        ctxt.InStream.Seek(0, soBeginning); // rewind
      if (dat <> '') or
         (ctxt.InStream <> nil) or
         (not IsGet(ctxt.Method) and // no message body len/type for GET/HEAD
          not IsHead(ctxt.Method)) then
        CompressDataAndWriteHeaders(ctxt.DataMimeType, dat, ctxt.InStream);
      hasbody := dat <> '';
      if ctxt.InStream <> nil then
        hasbody := hasbody or (ctxt.InStream.Size > 0);
      expectcontinue := false;
      if hasbody then
        if mormot.net.http.GetHeader(ctxt.Header, 'Expect', expectvalue) then
          expectcontinue := PropNameEquals(TrimU(expectvalue), '100-continue')
        else if hcoExpect100Continue in fExtendedOptions.RequestOptions then
        begin
          SockSend('Expect: 100-continue');
          expectcontinue := true;
        end;
      if ctxt.Header <> '' then
        SockSendHeaders(ctxt.Header); // normalizing CRLF
      if Http.CompressList <> nil then
        SockSendHeaders(Http.CompressList^.AcceptEncodingClient); // advertise
      SockSendCRLF;
      // preserve the usual single-send fast path without Expect
      if expectcontinue then
        SockSendFlush // headers only
      else
        SockSendFlush(dat);
      if fExtendedOptions.Auth.Scheme in [wraBasic, wraBearer] then
        FillCharFast(pointer(fSndBuf)^, buflen, 0); // hide SPI bearer
      gotfinal := false;
      if expectcontinue then
      begin
        waitms := fExtendedOptions.ExpectContinueTimeoutMS;
        if waitms <= 0 then
          waitms := 1000;
        if (ReceiveTimeout > 0) and
           (waitms > ReceiveTimeout) then
          waitms := ReceiveTimeout;
        deadline := mormot.core.os.GetTickCount64 + waitms;
        repeat
          remaining := deadline - mormot.core.os.GetTickCount64;
          if remaining <= 0 then
            break; // an older server/proxy may not send a 100 at all
          rr := ReadResponse(integer(remaining), {allowtimeout=}true);
          if rr < 0 then
            exit;
          if rr = 0 then
            break;
          if ctxt.Status >= HTTP_SUCCESS then
          begin
            // final rejection/redirect/authentication before the body
            gotfinal := true;
            mustclose := true; // no body was sent despite Content-Length
            include(Http.HeaderFlags, hfConnectionClose);
            break;
          end;
        until ctxt.Status = 100;
        if not gotfinal then
          SockSendFlush(dat);
      end;
      if not gotfinal and (ctxt.InStream <> nil) then
      begin
        // a 100/103 can arrive during an upload, not just before it: do not
        // stop sending a stream on an informational response; if sending a
        // chunk failed, never resume from its (possibly advanced) position
        SetLength(chunk, 1 shl 20);
        repeat
          rd := ctxt.InStream.Read(pointer(chunk)^, length(chunk));
          if rd <= 0 then
            break;
          sent := TrySndLow(pointer(chunk), rd, @res, @loerr);
          repeat
            if (SockInPending(-1) <= 0) and
               (SockReceiveHasData <= 0) then
              break;
            rr := ReadResponse(0, {allowtimeout=}true);
            if rr < 0 then
              exit;
            if rr = 0 then
              break;
            if ctxt.Status >= HTTP_SUCCESS then
            begin
              gotfinal := true;
              mustclose := true;
              include(Http.HeaderFlags, hfConnectionClose);
              break;
            end;
          until false;
          if gotfinal then
            break;
          if not sent then
          begin
            DoRetry('Stream send failed: % %', [_NR[res], NetErrorText(loerr)]);
            exit;
          end;
        until Aborted;
      end;
      // informational responses (including unsolicited 100/103) have no body
      if not gotfinal then
        repeat
          if ReadResponse(ReceiveTimeout, {allowtimeout=}false) <> 1 then
            exit;
        until ctxt.Status >= HTTP_SUCCESS;
      if (rfHttp10 in Http.ResponseFlags) and // implicit keepalive in HTTP/1.1
         not (hfConnectionKeepAlive in Http.HeaderFlags) then
        include(Http.HeaderFlags, hfConnectionClose);
      // RFC 9112 6.3: HEAD, 204 and 304 are terminated by their headers
      if (ctxt.Status = HTTP_NOCONTENT) and
         ((Http.ContentLength > 0) or
          (hfTransferChunked in Http.HeaderFlags)) then
        include(Http.HeaderFlags, hfConnectionClose); // malformed 204
      if (ctxt.Status <> HTTP_NOCONTENT) and
         (ctxt.Status <> HTTP_NOTMODIFIED) and
         not IsHead(ctxt.Method) then
      begin
        if (Http.ContentLength < 0) and
           not (hfTransferChunked in Http.HeaderFlags) then
          include(Http.HeaderFlags, hfConnectionClose); // close-delimited body
        // specific TStreamRedirect expectations
        bodystream := ctxt.OutStream;
        if (bodystream <> nil) and
           bodystream.InheritsFrom(TStreamRedirect) then
          if ctxt.Status in [HTTP_SUCCESS, HTTP_PARTIALCONTENT] then
          begin
            if fRangeRestart and
               (ctxt.Status = HTTP_SUCCESS) then
            begin
              // WGet() resume with no Range: support -> get the whole content
              TStreamRedirect(bodystream).Restart;
              ctxt.OutStreamInitialPos := 0; // as checked by DoRetry
              RequestClear; // no Range: in any retry
            end;
            if Http.ContentLength > 0 then
              TStreamRedirect(bodystream).ExpectedSize :=
                fRangeStart + Http.ContentLength // we know the size
          end
          else
            bodystream := nil; // don't append any HTML server error message
        if bodystream <> nil then
          AppendLine(fRequestContext, [ctxt.Status, ' over ', bodystream]);
        // retrieve whole response body
        GetBody(bodystream);
      end;
      // successfully sent -> reset some fields for the next request
      if ctxt.Status in HTTP_GET_OK then
        RequestClear;
      // reset the RecreateConnectionAfterSecs TTL flag
      if tix <> 0 then
        fLastRequestTix  := GetTickSec;
    except
      on E: Exception do
        if E.InheritsFrom(ENetSock) then
          DoRetry('% raised after % [%]',
            [E, ToText(ENetSock(E).LastError)^, E.Message])
        else if E.InheritsFrom(EHttpSocket) then
          DoRetry('% raised [%]', [E, E.Message])
        else
        begin
          // propagate custom exceptions to the caller (e.g. from progression)
          AppendLine(fRequestContext, [E, ':', E.Message]);
          raise;
        end;
    end;
  finally
    if Assigned(OnLog) then
       OnLog(sllTrace, 'RequestInternal status=% flags=% in %',
         [ctxt.Status, ToText(Http.HeaderFlags), MicroSecFrom(start)], self);
    Http.Options := savedopts; // do not leak derived parser flags
    if hfConnectionClose in Http.HeaderFlags then
      Close;
  end;
end;

procedure THttpClientSocket.RequestSendHeader(const url, method: RawUtf8);
var
  secret: SpiUtf8;
  noport: boolean;
begin
  if not SockIsDefined then
    exit;
  if SockIn = nil then
    CreateSockIn; // use SockIn by default if not already initialized: 2x faster
  // append command line
  noport := (fPort = '') or // = '' for fProxyHttp on port 80
            (fPort = DEFAULT_PORT[ServerTls]);
  fSndBufLen := 0;
  SockSendRaw([method, ' ']);
  if fProxyHttp in fFlags then
  begin
    // absolute-URI 'GET http://www.example.org/pub/TheProject.html HTTP/1.1'
    // see https://datatracker.ietf.org/doc/html/rfc7230#section-5.3.2
    SockSendRaw(['http://', fServer]);
    if not noport then
      SockSendRaw([':', fPort]);
  end;
  if (url = '') or
     (url[1] <> '/') then
    EnsureSockSend(1)^ := '/'; // should always start with /
  SockSendLine([url, ' HTTP/1.1']);
  // append main headers
  {$ifdef OSPOSIX}
  if SocketLayer = nlUnix then
    SockSend('Host: unix') // not part of the HTTP standard anyway
  else
  {$endif OSPOSIX}
  if noport then
    SockSendLine(['Host: ', fServer])
  else
    SockSendLine(['Host: ', fServer, ':', fPort]);
  if fProxyAuthHeader <> '' then
    SockSend(fProxyAuthHeader);
  if (fRangeStart > 0) or
     (fRangeEnd > 0) then
    if fRangeEnd > fRangeStart then
      SockSend(['Range: bytes=', fRangeStart, '-', fRangeEnd])
    else
      SockSend(['Range: bytes=', fRangeStart, '-']);
  if not (apAuthorization in fAuthPurge) then
    with fExtendedOptions.Auth do
      case Scheme of
        wraBasic:
          begin
            BasicClient(UserName, Password, secret);
            SockSend(secret);
            FillZero(secret);
          end;
        wraBearer:
          SockSendLine(['Authorization: Bearer ', Token]);
      end; // other Scheme values would have set OnAuthorize
  if (fReferer <> '') and
     not (apReferer in fAuthPurge) then
    SockSendLine(['Referer: ', fReferer]);
  if fAccept <> '' then
    SockSendLine(['Accept: ', fAccept]);
  SockSendLine(['User-Agent: ', fExtendedOptions.UserAgent]);
end;

procedure THttpClientSocket.RequestClear;
begin
  fRangeStart := 0;
  fRangeEnd := 0;
  fRangeRestart := false;
end;

function THttpClientSocket.Request(const url, method: RawUtf8;
  KeepAlive: cardinal; const Header: RawUtf8; const Data: RawByteString;
  const DataMimeType: RawUtf8; AsRetry: boolean; InStream, OutStream: TStream): integer;
var
  ctxt: THttpClientRequest;
  newuri: TUri;
  u: RawUtf8;
  crossorigin: boolean;
begin
  // prepare the execution
  fRequestContext := '';
  fAuthPurge := [];
  ctxt.Url := url;
  if (url = '') or
     (url[1] <> '/') then
    insert('/', ctxt.Url, 1); // normalize URI as in RFC (e.g. for Digest auth)
  ctxt.Method := method;
  if KeepAlive = 0 then
    ctxt.KeepAliveSec := 0
  else if KeepAlive <= 1000 then
    ctxt.KeepAliveSec := 1 // "Keep-Alive: timeout=xx" header unit is in seconds
  else
    ctxt.KeepAliveSec := KeepAlive div 1000;
  ctxt.Header := TrimU(header);
  ctxt.Data := Data;
  ctxt.DataMimeType := DataMimeType;
  ctxt.InStream := InStream;
  ctxt.OutStream := OutStream;
  if OutStream <> nil then
    ctxt.OutStreamInitialPos := OutStream.Position;
  ctxt.Status := 0;
  ctxt.Redirected := 0;
  if AsRetry then
    ctxt.Retry := [rMain]
  else
    ctxt.Retry := [];
  // execute the request
  if (not Assigned(fOnBeforeRequest)) or
     fOnBeforeRequest(self, ctxt) then
  begin
    fRedirected := '';
    if Assigned(fOnProtocolRequest) then
    begin
      // emulate a custom protocol (e.g. 'file://') into a HTTP request
      if Http.ParseAll(ctxt.InStream, ctxt.Data,
        Join([method, ' ', ctxt.Url, ' HTTP/1.0']), ctxt.Header) then
      begin
        Http.CommandResp := fOpenUriFull; // e.g. 'file:///C:/folder/file.txt'
        ctxt.Status := fOnProtocolRequest(Http);
        if StatusCodeIsSuccess(ctxt.Status) then
          ctxt.Status := Http.ContentToOutput(ctxt.Status, ctxt.OutStream);
        if Assigned(OnLog) then
          OnLog(sllTrace, 'Request(%)=% via %.OnRequest',
            [fOpenUriFull, ctxt.Status,
             TObject(TMethod(fOnProtocolRequest).Data)], self);
      end;
    end
    else
    repeat
      // sub-method to handle the actual request, with proper retry
      RequestInternal(ctxt);
      if Aborted then
        break;
      // handle optional (proxy) authentication callbacks
      if (ctxt.Status = HTTP_UNAUTHORIZED) and
          not (hcoNoAuthRetry in fExtendedOptions.RequestOptions) and
          Assigned(fOnAuthorize) and
          not (apAuthorization in fAuthPurge) then
      begin
        if Assigned(OnLog) then
          OnLog(sllTrace, 'Request(% %)=%', [ctxt.Method, url, ctxt.Status], self);
        AppendLine(fRequestContext, [ctxt.Status]);
        if rAuth in ctxt.Retry then
          break; // avoid infinite recursion
        include(ctxt.Retry, rAuth);
        if fOnAuthorize(self, ctxt, Http.HeaderGetValue('WWW-AUTHENTICATE')) then
          continue;
      end
      else if (ctxt.Status = HTTP_PROXYAUTHREQUIRED) and
          not (hcoNoAuthRetry in fExtendedOptions.RequestOptions) and
          Assigned(fOnProxyAuthorize) then
      begin
        if Assigned(OnLog) then
          OnLog(sllTrace, 'Request(% %)=%', [ctxt.Method, url, ctxt.Status], self);
        AppendLine(fRequestContext, [ctxt.Status]);
        if rAuthProxy in ctxt.Retry then
          break;
        include(ctxt.Retry, rAuthProxy);
        if fOnProxyAuthorize(self, ctxt, Http.HeaderGetValue('PROXY-AUTHENTICATE')) then
          continue;
      end;
      // handle redirection from returned headers
      if (ctxt.Status < 300) or              // 300..399 are redirections
         (ctxt.Status = HTTP_NOTMODIFIED) or // but 304 is not
         (ctxt.Status > 399) or              // 400.. are errors
         (ctxt.Redirected >= fExtendedOptions.RedirectMax) then
        break;
      if AsRetry then
        ctxt.Retry := [rMain]
      else
        ctxt.Retry := [];
      u := ctxt.Url;
      ctxt.Url := Http.HeaderGetValue('LOCATION');
      AppendLine(fRequestContext, [ctxt.Status, ' into ', ctxt.Url]);
      if ((ctxt.Status = HTTP_MOVEDPERMANENTLY) and
          IsPost(ctxt.Method)) or
          // historically allowed POST -> GET conversion for 301
         ((ctxt.Status = HTTP_SEEOTHER) and
          not IsHead(ctxt.Method)) then
          // 303 redirects to a GET request, but keep HEAD
      begin
        ctxt.Method := 'GET'; // with no body
        ctxt.Data := '';
        ctxt.DataMimeType := '';
        ctxt.InStream := nil;
        ctxt.Header := DeleteHeader(ctxt.Header, 'Expect');
        // HTTP_TEMPORARYREDIRECT and HTTP_PERMANENTREDIRECT preserve the method
      end;
      if (OutStream <> nil) and
         // TStreamRedirect would have set bodystream := nil in RequestInternal
         not OutStream.InheritsFrom(TStreamRedirect) and
         (OutStream.Position <> ctxt.OutStreamInitialPos) then
      begin
        OutStream.Size := ctxt.OutStreamInitialPos;     // truncate
        OutStream.Position := ctxt.OutStreamInitialPos; // reset position
      end;
      if Assigned(OnLog) then
        OnLog(sllTrace, 'Request % % redirected to %',
          [ctxt.Method, u, ctxt.Url], self);
      ctxt.RedirectOptions := fExtendedOptions.RedirectOptions;
      if Assigned(fOnRedirect) then
        if not fOnRedirect(self, ctxt) then // may change ctxt.Url = Location
          break;                            // callback asked to abort
      // apply all RFC 3986 Location: relative/absolute changes
      if not newUri.FromLocation(u, Server, Port, ServerTls, ctxt.Url) then
        break;                              // invalid Location: header
      if not (newUri.UriScheme in HTTP_SCHEME) then
      begin
        AppendLine(fRequestContext,
          ['Reject redirect into ', newuri.Scheme]);
        break; // preserve original 3xx status and Location:
      end;
      if (hroRejectUserInfo in ctxt.RedirectOptions) and
         ((newuri.User <> '') or
          (newuri.Password <> '')) then
      begin
        AppendLine(fRequestContext,
          ['Reject redirect with userinfo into ', newuri.URI]);
        break; // preserve original 3xx status and Location:
      end;
      crossorigin := not newuri.Same(Server, Port, ServerTls);
      if crossorigin then
      begin
        if ServerTls and
           not newuri.Https and
           (hroRejectDowngrade in ctxt.RedirectOptions) then
        begin
          AppendLine(fRequestContext,
            ['Reject HTTPS downgrade into ', newuri.URI]);
          break;
        end;
        if hroRejectCrossOrigin in ctxt.RedirectOptions then
        begin
          AppendLine(fRequestContext,
            ['Reject cross-origin redirect into ', newuri.URI]);
          break; // keep original 3xx response + Location:
        end;
        if hroPurgeCookie in ctxt.RedirectOptions then
        begin
          ctxt.Header := DeleteHeader(ctxt.Header, 'Cookie');
          AppendLine(fRequestContext, ['Purge cookie']);
        end;
        if hroPurgeReferer in ctxt.RedirectOptions then
        begin
          ctxt.Header := DeleteHeader(ctxt.Header, 'Referer');
          AppendLine(fRequestContext, ['Purge referer']);
          include(fAuthPurge, apReferer);
        end;
        if hroPurgeAuthorization in ctxt.RedirectOptions then
        begin
          ctxt.Header := DeleteHeader(ctxt.Header, 'Authorization');
          AppendLine(fRequestContext, ['Purge authorization']);
          include(fAuthPurge, apAuthorization);
        end;
      end;
      // u as returned by newUri.FromLocation() passed all validation checks
      ctxt.Url := u;
      fRedirected := u;
      inc(ctxt.Redirected);
      if crossorigin or
         (not SameTunnelForUri(newuri, @fExtendedOptions)) or
         (hfConnectionClose in Http.HeaderFlags) or
         (hroForceReconnect in ctxt.RedirectOptions) then
      begin
        try
          // relocated to another server -> reset the TCP connection
          Close;
          AppendLine(fRequestContext, ['ReOpen ', newuri.URI]);
          // will proper reuse the timeouts and the proxy of this new URI 
          SetTunnelForUri(newuri);
          OpenBind(newuri.Server, newuri.Port, {bind=}false, newuri.Https);
          // ignore newuri.Layer(=nlTcp after HTTP_SCHEME check above)
        except
          on E: Exception do
          begin
            AppendLine(fRequestContext, [E, ': ', E.Message]);
            ctxt.Status := HTTP_CLIENTERROR; // more explicit than 404 or 501
            HttpStateReset;
            break;
          end;
        end;
        HttpStateReset;
      end;
    until Aborted;
    if Assigned(fOnAfterRequest) then
      fOnAfterRequest(self, ctxt);
  end;
  result := ctxt.Status;
end;

function THttpClientSocket.Get(const url: RawUtf8; KeepAlive: cardinal;
  const header: RawUtf8): integer;
begin
  result := Request(url, 'GET', KeepAlive, header);
end;

function THttpClientSocket.GetAuth(const url, AuthToken: RawUtf8;
  KeepAlive: cardinal): integer;
begin
  result := Get(url, KeepAlive, AuthorizationBearer(AuthToken));
end;

function THttpClientSocket.WGet(const url: RawUtf8; const destfile: TFileName;
  var params: THttpClientSocketWGet): TFileName;
var
  size, expsize, start: Int64;
  res, altdownloading: integer;
  cached, part: TFileName;
  requrl, parthash, urlfile: RawUtf8;
  stream: TStreamRedirect;
  resumed, altdownload: boolean;

  function GetExpectedSizeAndRedirection: boolean;
  begin
    // try to get expected target size with a HEAD request
    res := Head(requrl, params.KeepAlive, params.Header);
    params.SetStep(wgsHead, [requrl, '=', res]);
    if not (res in HTTP_GET_OK) then
      EHttpSocket.RaiseUtf8('%.WGet: HEAD %:%/% failed as %',
        [self, fServer, fPort, requrl, StatusCodeToShort(res)]);
    expsize := Http.ContentLength;
    result := expsize > 0;
    if result and
       (fRedirected <> '') then
      // don't perform 3xx again - especially needed if server:port did change
      requrl := fRedirected;
  end;

  procedure NewStream(Mode: cardinal);
  var
    redirected: TStream;
  begin
    Mode := Mode or fmShareRead; // e.g. to allow partial PeerCache reading
    if Assigned(params.OnStreamCreate) then
      redirected := params.OnStreamCreate(part, Mode)
    else
      redirected := TFileStreamEx.Create(part, Mode);
    stream := params.Hasher.Create(redirected);
    params.SetStep(wgsNewStream, [redirected]);
  end;

  procedure RttiRequestAndFreeStream;
  begin
    // prepare TStreamRedirect context
    if params.Context <> '' then
      stream.Context := params.Context // use custom context
    else
      stream.Context := urlfile;
    stream.OnProgress := params.OnProgress;
    stream.OnLog := OnLog;
    stream.TimeOut := params.TimeOutSec * 1000;
    stream.LimitPerSecond := params.LimitBandwidth;
    // perform the actual request
    res := 0;
    if Assigned(params.Alternate) and
       (params.Hasher <> nil) and
       (params.Hash <> '') and
       ((waoNoHeadFirst in params.AlternateOptions) or
        (expsize <> 0) or // ensure we made HEAD once for auth and size
        GetExpectedSizeAndRedirection) then
    begin
      // alternate download (e.g. local peer-to-peer cache) from file hash
      res := params.Alternate.OnDownload(self, params, requrl, expsize, stream);
      altdownload := res <> 0; // to notify OnDownloadFailed
      if altdownload then
        params.SetStep(wgsAlternateSuccess, [res])
      else
        params.SetStep(wgsAlternateFailed, []);
    end;
    if res = 0 then
    begin
      // notify that parallel rfProgressiveStatic mode is possible on this file
      if Assigned(params.Alternate) and
         (params.Hasher <> nil) and
         (params.Hash <> '') and
         not (waoNoProgressiveDownloading in params.AlternateOptions) and
         ((expsize <> 0) or
          GetExpectedSizeAndRedirection) then
      begin
        altdownloading := params.Alternate.OnDownloading(params, part, expsize);
        params.SetStep(wgsProgressive, [altdownloading]);
      end;
      // regular direct GET, if not done via Alternate.OnDownload()
      res := Request(requrl, 'GET', params.KeepAlive, params.Header, '', '',
        {retry=}false, {instream=}nil, stream);
      params.SetStep(wgsGet, [res]);
    end;
    // verify (partial) response
    if not (res in HTTP_GET_OK) then
      EHttpSocket.RaiseUtf8('%.WGet: %:%/% failed as %',
        [self, fServer, fPort, requrl, StatusCodeToShort(res)]);
    // finalize the successful request
    stream.Ended; // notify finished
    parthash := stream.GetHash; // hash updated on each stream.Write()
    FreeAndNil(stream);
    if Http.ContentLastModified > 0 then
      if FileSetDateFromUnixUtc(part, Http.ContentLastModified) then
        params.SetStep(wgsLastMod, [Http.ContentLastModified])
      else
        params.SetStep(wgsLastModFailed,
          [Http.ContentLastModified, ' ', OsErrorShort]);
  end;

  procedure AbortAlternateDownloading;
  begin
    try
      params.Alternate.OnDownloadingFailed(altdownloading);
    except
      // ignore any fatal error in callbacks
    end;
    params.SetStep(wgsProgressiveFailed, [altdownloading]);
    altdownloading := 0;
  end;

  procedure DeletePartAndResetDownload(const Context: RawUtf8);
  begin
    if altdownload then // something went wrong with OnDownload()
    try
      params.SetStep(wgsAlternateReset, [Context]);
      params.Alternate.OnDownloadFailed(params); // notify
    except
      // intercept any fatal error in callbacks
    end;
    altdownload := false;
    if altdownloading <> 0 then
      AbortAlternateDownloading;
    params.SetStep(wgsDeleteFile, [Context]);
    DeleteFile(part); // this .part was clearly incorrect
  end;

begin
  QueryPerformanceMicroSeconds(start); // for NotifyEnded() from cache
  expsize := 0;
  altdownload := false;
  altdownloading := 0;
  // check requested url and result file name
  requrl := url;
  urlfile := ExtractResourceName(url); // TUri + UrlDecode() + sanitize filename
  if urlfile = '' then
    urlfile := 'index';
  params.SetStep(wgsUrlFile, [urlfile]);
  result := destfile;
  if result = '' then
    result := GetSystemPath(spTemp) + Utf8ToString(urlfile)
  else if DirectoryExists(result) then // not a file, but a folder
    result := MakePath([result, urlfile]);
  params.SetStep(wgsFileName, [result]);
  // retrieve the .hash of this file
  TrimSelf(params.Hash);
  if params.HashFromServer and
     Assigned(params.Hasher) then
  begin
    // try to retrieve the hash from the HTTP server
    parthash := params.Hasher.GetHashFileExt;
    if parthash <> '' then
    begin
      parthash := Join([url, parthash]); // e.g. 'files/somefile.zip.md5'
      if Get(parthash, 5000) = 200 then
        // handle 'c7d8e61e82a14404169af3fa5a72be85 *file.name' format
        params.Hash := Split(TrimU(Http.Content), ' ');
      if Assigned(OnLog) then
        OnLog(sllTrace, 'WGet: hash from % = %', [parthash, params.Hash], self);
    end;
    params.SetStep(wgsHashed, [params.Hash]);
  end;
  // try to get from local HashCacheDir
  if (params.HashCacheDir <> '') and
     DirectoryExists(params.HashCacheDir) then
    MakePath([params.HashCacheDir, ExtractFileName(result)], cached);
  if (destfile <> '') and
     Assigned(params.Hasher) and
     (params.Hash <> '') then
  begin
    // check if we already got the file from its md5/sha* hash
    size := FileSize(destfile);
    if (size <> 0) and
       PropNameEquals(params.Hasher.HashFile(result), params.Hash) then
    begin
      if Assigned(OnLog) then
        OnLog(sllTrace, 'WGet %: % already available size=%',
          [url, result, size], self);
      if Assigned(params.OnProgress) then
        TStreamRedirect.NotifyEnded(params.OnProgress, nil,
          '% already available - % of',
          [urlfile, params.Hasher.GetHashName], size, start);
      params.SetStep(wgsAlreadExisting, [result]);
      exit;
    end
    else if cached <> '' then
    begin
      // check from local cache folder
      size := FileSize(cached);
      if (size <> 0) and
         PropNameEquals(params.Hasher.HashFile(cached), params.Hash) then
      begin
        if Assigned(OnLog) then
          OnLog(sllTrace, 'WGet %: copy from cached %', [url, cached], self);
        if not CopyFile(cached, result, {failexists=}false) then
          EHttpSocket.RaiseUtf8('%.WGet: copy from % cache failed',
            [self, cached]);
        if Assigned(params.OnProgress) then
          TStreamRedirect.NotifyEnded(params.OnProgress, nil,
            '% from local cache - % and copy of',
            [urlfile, params.Hasher.GetHashName], size, start);
        params.SetStep(wgsFromCache, [cached]);
        exit;
      end;
    end;
  end;
  // we need to download the file
  if not Assigned(params.Hasher) then
    params.Hasher := TStreamRedirect; // no hash by default
  if FileExists(result) then
    if not DeleteFile(result) then
      EHttpSocket.RaiseUtf8('%.WGet: impossible to delete deprecated % [%]',
        [self, result, OsErrorShort])
    else if FileExists(result) then
      EHttpSocket.RaiseUtf8('%.WGet: Delete(%) failed', [self, result]);
  part := result + '.part';
  size := FileSize(part);
  RequestClear; // reset Range from any previous failed request
  resumed := params.Resume;
  if (size > 0) and
     resumed then
  begin
    if Assigned(OnLog) then
      OnLog(sllTrace, 'WGet %: resume % (%)', [url, part, KB(size)], self);
    params.SetStep(wgsResume, [url]);
    // try to get expected target size with a HEAD request
    if GetExpectedSizeAndRedirection and
       (size < expsize) and
       not Assigned(fOnProtocolRequest) then // e.g. file:// has no Range:
    begin // seems good enough
      NewStream(fmOpenReadWrite);
      stream.Append; // hash partial content
      fRangeStart := size;
      fRangeRestart := true; // call stream.Restart if Range: is ignored
    end
    else
    begin
      resumed := false;
      params.SetStep(wgsAbortResume, [part]);
      DeleteFile(part); // reject this .part if unknown or too big
      if Assigned(OnLog) then
        OnLog(sllTrace, 'WGet %: size=% expected=% -> reset %',
          [url, size, expsize, part], self);
      NewStream(fmCreate);
    end;
  end
  else
  begin
    resumed := false;
    if Assigned(OnLog) then
      OnLog(sllTrace, 'WGet %: start downloading %', [url, part], self);
    params.SetStep(wgsFromScratch, [part]);
    NewStream(fmCreate);
  end;
  // actual file retrieval
  try
    RttiRequestAndFreeStream;
    if (params.Hash <> '') and
       (parthash <> '') then
    begin
      // check the hash after resume
      if resumed and
         not PropNameEquals(parthash, params.Hash) then
      begin
        if Assigned(OnLog) then
          OnLog(sllDebug,
            'WGet %: wrong hash after resume -> reset and retry', [url], self);
        DeletePartAndResetDownload('resume'); // get rid of wrong file
        NewStream(fmCreate);                  // setup a new output stream
        requrl := url;                        // reset any redirection
        RttiRequestAndFreeStream;             // try again without any resume
      end;
      // now the hash should be correct
      if not PropNameEquals(parthash, params.Hash) then
      begin
        DeletePartAndResetDownload('hash');
        EHttpSocket.RaiseUtf8('%.WGet: %:%/% hash failure (% vs %)',
          [self, fServer, fPort, url, parthash, params.Hash]);
      end;
    end;
    // update local HashCacheDir
    if cached <> '' then
    begin
      if Assigned(OnLog) then
        OnLog(sllTrace, 'WGet %: copy into cached %', [url, cached], self);
      CopyFile(part, cached, {failsexist=}false);
    end;
    // notify e.g. THttpPeerCache of the newly downloaded file
    if Assigned(params.Alternate) and // alternate is not relevant here
       (params.Hasher <> nil) and
       (params.Hash <> '') then
      try
        // notify peercache and also make RenameFile(part, result)
        params.Alternate.OnDownloaded(params, part, result, altdownloading);
        altdownloading := 0;
      except
        // ignore any fatal error in callbacks
      end;
    // valid .part file can now be converted into the result file
    if FileExists(part) then // if not already done in Alternate.OnDownloaded()
      if not RenameFile(part, result) then
        EHttpSocket.RaiseUtf8('%.WGet: impossible to rename % as % [%]',
          [self, part, result, OsErrorShort]);
    // set part='' to notify fully downloaded into result file name
    part := '';
  finally
    RequestClear; // no Range: in the next request, even on error
    stream.Free;  // close .part file on unexpected error (if not already)
    if altdownloading <> 0 then
      AbortAlternateDownloading;
    if part <> '' then // is there still some interuppted .part content?
      if (FileSize(part) < 32768) or // not worth it, and maybe HTML error msg
         not params.Resume then      // resume is not enabled
        DeleteFile(part); // force next attempt from scratch
    if Assigned(OnLog) and
       (params.OutSteps <> []) then
      OnLog(sllTrace, 'WGet %: %', [url, ToText(params.OutSteps)], self);
  end;
end;

function THttpClientSocket.Head(const url: RawUtf8; KeepAlive: cardinal;
  const header: RawUtf8): integer;
begin
  result := Request(url, 'HEAD', KeepAlive, header);
end;

function THttpClientSocket.Post(const url: RawUtf8; const Data: RawByteString;
  const DataMimeType: RawUtf8; KeepAlive: cardinal; const header: RawUtf8): integer;
begin
  result := Request(url, 'POST', KeepAlive, header, Data, DataMimeType);
end;

function THttpClientSocket.Post(const url: RawUtf8; Data: TStream;
  const DataMimeType: RawUtf8; KeepAlive: cardinal; const header: RawUtf8): integer;
begin
  result := Request(url, 'POST', KeepAlive, header, '', DataMimeType, false, Data);
end;

function THttpClientSocket.Put(const url: RawUtf8; const Data: RawByteString;
  const DataMimeType: RawUtf8; KeepAlive: cardinal; const header: RawUtf8): integer;
begin
  result := Request(url, 'PUT', KeepAlive, header, Data, DataMimeType);
end;

function THttpClientSocket.Delete(const url: RawUtf8; KeepAlive: cardinal;
  const header: RawUtf8): integer;
begin
  result := Request(url, 'DELETE', KeepAlive, header);
end;

procedure THttpClientSocket.ResetExtendedOptions;
begin
  fExtendedOptions.Init;
end;

procedure THttpClientSocket.SetAuthBearer(const Value: SpiUtf8);
begin
  fOnAuthorize := nil;
  fExtendedOptions.AuthorizeBearer(Value);
end;

procedure THttpClientSocket.AuthorizeBasic(const UserName: RawUtf8;
  const Password: SpiUtf8);
begin
  fOnAuthorize := nil;
  fExtendedOptions.AuthorizeBasic(UserName, Password);
end;

procedure THttpClientSocket.AuthorizeDigest(const UserName: RawUtf8;
  const Password: SpiUtf8; Algo: TDigestAlgo);
begin
  fOnAuthorize := nil;
  fExtendedOptions.AuthorizeDigest(UserName, Password);
  if UserName = '' then
    exit;
  fOnAuthorize := OnAuthorizeDigest;
  fAuthDigestAlgo := Algo;
end;

function THttpClientSocket.OnAuthorizeDigest(Sender: THttpClientSocket;
  var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
var
  auth: RawUtf8;
  p: PUtf8Char;
begin
  p := pointer(Authenticate);
  if IdemPChar(p, 'DIGEST ') then
  begin
    auth := DigestClient(fAuthDigestAlgo, p + 7, Context.method, Context.url,
      fExtendedOptions.Auth.UserName, fExtendedOptions.Auth.Password);
    if auth <> '' then
      AppendLine(Context.header, ['Authorization: Digest ', auth]);
  end;
  result := true;
end;

{$ifndef NOKERBEROSCLIENT}

procedure KerberosChannelBinding(const Tls: INetTls; var SecContext: TSecContext;
  var Temp: THash512Rec);
var
  hasher: RawUtf8;
  cert: RawUtf8;
begin
  if not Assigned(Tls) then
    exit;
  cert := Tls.GetRawCert(@hasher);
  if cert = '' then
    exit;
  SecContext.ChannelBindingsHashLen := HashForChannelBinding(cert, hasher, Temp);
  if SecContext.ChannelBindingsHashLen <> 0 then
    SecContext.ChannelBindingsHash := @Temp;
end;

// shared by the existing listener-wide wrapper and explicit route acceptors:
// Credential is borrowed: a PSecHandle on Windows, a GSS handle on POSIX;
// the legacy wrapper supplies nil and retains the existing identity format
function KerberosServerAuthToken(Token: PUtf8Char; TokenLen: PtrInt;
  AuthUser: PRawUtf8; const CbtHash: RawByteString; Credential: pointer;
  const ExpectedService: RawUtf8): RawUtf8;
var
  bin, bout: RawByteString;
  ctx: TSecContext;
  len {$ifdef OSPOSIX}, major, minor, flags {$endif OSPOSIX}: cardinal;
  {$ifdef OSPOSIX}
  mech: gss_OID;
  target: RawUtf8;
  {$endif OSPOSIX}
begin
  FastAssignNew(result);
  if AuthUser <> nil then
    AuthUser^ := '';
  // reject invalid hashes and systems on which SetBind() skips channel binding
  len := length(CbtHash);
  if len <> 0 then
  begin
    if len > SizeOf(THash512) then
      exit;
    {$ifdef OSWINDOWS}
    if OSVersion < wSeven then
      exit;
    {$endif OSWINDOWS}
  end;
  if (Token = nil) or
     (TokenLen <= 0) or
     not InitializeDomainAuth or
     not Base64ToBin(PAnsiChar(Token), TokenLen, bin) or
     ServerSspiDataNtlm(bin) then
    exit;
  InvalidateSecContext(ctx);
  try
    if CbtHash <> '' then
    begin
      ctx.ChannelBindingsHash    := pointer(CbtHash);
      ctx.ChannelBindingsHashLen := length(CbtHash);
    end;
    if Credential <> nil then
    begin
      if ServerSspiAuthWithCredential(ctx, bin, bout,
           {$ifdef OSWINDOWS}PSecHandle(Credential){$else}Credential{$endif}) then
        exit; // only a single roundtrip is supported yet
    end
    else if ServerSspiAuth(ctx, bin, bout) then
      exit;
    {$ifdef OSWINDOWS}
    if not PropNameEquals(SecPackageName(ctx), 'Kerberos') then
      exit;
    {$else}
    if (Credential <> nil) or
       (CbtHash <> '') then
    begin
      // verify the actual negotiated mechanism and any required CBT
      flags := 0;
      mech := nil;
      major := GssApi.gss_inquire_context(minor, ctx.CtxHandle,
                 nil, nil, nil, @mech, @flags, nil, nil);
      GssCheck(major, minor, 'KerberosServerAuthToken: inquire context');
      if (Credential <> nil) and not gss_compare_oid(mech, GSS_C_MECH_KRB5) then
        exit; // reject NTLM even when hidden within SPNEGO
      if (CbtHash <> '') and
         ((flags and GSS_C_CHANNEL_BOUND_FLAG) = 0) then
        exit;
      if (Credential <> nil) and
         (ExpectedService <> '') then
      begin
        ServerSspiAuthPrincipal(ctx, target, true);
        if target <> ExpectedService then
          exit; // do not accept a ticket for another configured service
      end;
    end;
    {$endif OSWINDOWS}
    if AuthUser <> nil then
      if Credential <> nil then
      begin
        ServerSspiAuthPrincipal(ctx, AuthUser^);
        {$ifdef OSWINDOWS}
        if (PosExChar('@', AuthUser^) = 0) and
           (PosExChar('\', AuthUser^) = 0) then
        begin
          ServerSspiAuthUser(ctx, AuthUser^);
          // fallback is only a domain-qualified Windows name, never a realm
          if PosExChar('\', AuthUser^) = 0 then
            AuthUser^ := '';
        end;
        {$endif OSWINDOWS}
      end
      else
        ServerSspiAuthUser(ctx, AuthUser^);
    if (bout = '') and
       (Credential <> nil) then
      result := 'WWW-Authenticate: Negotiate'
    else
      result := BinToBase64(bout, SECPKGNAMEHTTPWWWAUTHENTICATE, '', false);
  finally
    FreeSecContext(ctx);
  end;
end;

function KerberosServerAuthHeader(const InputHeaders: RawUtf8;
  InputAuth: PUtf8Char; AuthUser: PRawUtf8; const CbtHash: RawByteString): RawUtf8;
var
  authend: PUtf8Char;
begin
  FastAssignNew(result);
  if AuthUser <> nil then
    AuthUser^ := '';
  if InputAuth = nil then
    InputAuth := FindNameValuePrefix(pointer(InputHeaders),
      'AUTHORIZATION:', 'NEGOTIATE ');
  if InputAuth = nil then
    exit;
  authend := PosChar(InputAuth, #13);
  if authend <> nil then
    result := KerberosServerAuthToken(InputAuth, authend - InputAuth,
      AuthUser, CbtHash, nil, '');
end;

type
  THttpNegotiateServer = class(THttpAuthServer)
  protected
    {$ifdef OSWINDOWS}
    fCredential: TSecHandle;
    fCredentialReady: boolean;
    {$else}
    fSafe: TRWLightLock;
    fCredential: gss_cred_id_t;
    fKeytab: TFileName;
    fPrincipal: RawUtf8;
    fKeytabSize: Int64;
    fKeytabTime: TUnixMSTime;
    {$endif OSWINDOWS}
    fAllowedRealms: TRawUtf8DynArray;
    fRequireChannelBinding: boolean;
  public
    constructor Create(Settings: THttpAuthKerberosSettings); reintroduce;
    destructor Destroy; override;
    function Realm: RawUtf8; override;
    function Challenge(const Scheme: RawUtf8; Opaque: Int64): RawUtf8; override;
    function Authenticate(const Scheme: RawUtf8; const Request: THttpAuthRequest;
      out User, Response: RawUtf8): TAuthServerResult; override;
    function RequiresChannelBinding: boolean; override;
    {$ifdef OSPOSIX}
    procedure Refresh; override;
    {$endif OSPOSIX}
  end;

constructor THttpNegotiateServer.Create(Settings: THttpAuthKerberosSettings);
begin
  inherited Create;
  fAllowedRealms := Settings.fAllowedRealms;
  fRequireChannelBinding := Settings.fRequireChannelBinding;
  {$ifdef OSWINDOWS}
  try
    ServerSspiAcquireAcceptor(fCredential);
    fCredentialReady := true;
  except
    EDigest.RaiseU('Cannot acquire Windows Negotiate acceptor');
  end;
  {$else}
  if Settings.fKeytab <> '' then
    fKeytab := ExpandFileName(Settings.fKeytab);
  fPrincipal := Settings.fServicePrincipal;
  Refresh; // startup must fail if acceptor credentials cannot be acquired
  {$endif OSWINDOWS}
end;

destructor THttpNegotiateServer.Destroy;
begin
  {$ifdef OSWINDOWS}
  if fCredentialReady then
    ServerSspiReleaseAcceptor(fCredential);
  {$else}
  ServerSspiReleaseAcceptor(fCredential);
  {$endif OSWINDOWS}
  inherited Destroy;
end;

function THttpNegotiateServer.Realm: RawUtf8;
begin
  result := ''; // Negotiate has no HTTP realm parameter
end;

function THttpNegotiateServer.Challenge(const Scheme: RawUtf8;
  Opaque: Int64): RawUtf8;
begin
  result := '';
  if PropNameEquals(Scheme, 'Negotiate') then
    result := 'WWW-Authenticate: Negotiate'#13#10;
end;

function THttpNegotiateServer.RequiresChannelBinding: boolean;
begin
  result := fRequireChannelBinding;
end;

{$ifdef OSPOSIX}
procedure THttpNegotiateServer.Refresh;
var
  fs: Int64;
  ft: TUnixMSTime;
  cred: gss_cred_id_t;
begin
  fSafe.WriteLock;
  try
    if fKeytab = '' then
    begin
      // the OS manages default credentials: no explicit file to watch
      if fCredential <> nil then
        exit;
      fs := 0;
      ft := 0;
    end
    else
    begin
      if not FileInfoByName(fKeytab, fs, ft) or
         (fs <= 0) then
      begin
        ServerSspiReleaseAcceptor(fCredential);
        EDigest.RaiseU('Kerberos keytab missing');
      end;
      if (fCredential <> nil) and
         (fs = fKeytabSize) and
         (ft = fKeytabTime) then
        exit;
    end;
    try
      cred := ServerSspiAcquireAcceptor(fKeytab, fPrincipal);
    except
      // do not keep accepting with a removed/invalid replacement keytab
      ServerSspiReleaseAcceptor(fCredential);
      EDigest.RaiseU('Cannot acquire Kerberos acceptor credentials');
    end;
    ServerSspiReleaseAcceptor(fCredential);
    fCredential := cred;
    fKeytabSize := fs;
    fKeytabTime := ft;
  finally
    fSafe.WriteUnLock;
  end;
end;
{$endif OSPOSIX}

function KerberosRealmPos(const Principal: RawUtf8): PtrInt;
begin
  // gss_display_name escapes literal @ and backslash in a principal
  result := 1;
  while result <= length(Principal) do
    case Principal[result] of
      '@':
        exit;
      '\':
        inc(result, 2);
    else
      inc(result);
    end;
  result := 0;
end;

function THttpNegotiateServer.Authenticate(const Scheme: RawUtf8;
  const Request: THttpAuthRequest; out User, Response: RawUtf8): TAuthServerResult;
var
  principal, reply, realmname: RawUtf8;
  i {$ifdef OSWINDOWS}, j{$endif}: PtrInt;
begin
  User := '';
  Response := '';
  result := asrRejected;
  if not PropNameEquals(Scheme, 'Negotiate') or
     (Request.Token = '') or
     (fRequireChannelBinding and
      (Request.ChannelBinding = '')) then
    exit;
  {$ifdef OSWINDOWS}
  if not fCredentialReady then
    exit;
  reply := KerberosServerAuthToken(pointer(Request.Token), length(Request.Token),
    @principal, Request.ChannelBinding, @fCredential, '');
  {$else}
  fSafe.ReadLock;
  try
    if fCredential = nil then
      exit;
    reply := KerberosServerAuthToken(pointer(Request.Token), length(Request.Token),
      @principal, Request.ChannelBinding, fCredential, fPrincipal);
  finally
    fSafe.ReadUnLock;
  end;
  {$endif OSWINDOWS}
  if (principal = '') or
     (reply = '') then
    exit;
  {$ifdef OSWINDOWS}
  j := PosExChar('\', principal);
  if j <> 0 then
    i := 0 // a SAM-compatible name is not a native Kerberos realm assertion
  else
    i := KerberosRealmPos(principal);
  {$else}
  i := KerberosRealmPos(principal);
  {$endif OSWINDOWS}
  if (i <= 1) or
     (i >= length(principal)) then
  begin
    {$ifdef OSWINDOWS}
    // a native DOMAIN\user identity is usable, but not a DNS realm assertion
    if (fAllowedRealms <> nil) or
       (j <= 1) or
       (j = length(principal)) then
      exit;
    {$else}
    exit; // retain the authenticated realm, including cross-realm users
    {$endif OSWINDOWS}
  end;
  if fAllowedRealms <> nil then
  begin
    realmname := copy(principal, i + 1, MaxInt);
    i := 0;
    while (i < length(fAllowedRealms)) and
          (fAllowedRealms[i] <> realmname) do
      inc(i);
    if i = length(fAllowedRealms) then
      exit;
  end;
  User := principal;
  if reply <> 'WWW-Authenticate: Negotiate' then
  begin
    Response := reply;
    AppendHeaderCRLF(Response);
  end;
  result := asrMatch;
end;

function THttpAuthKerberosSettings.NewServer: IHttpAuthServer;
var
  i: PtrInt;
  {$ifdef OSPOSIX}
  p: PtrInt;
  {$endif OSPOSIX}
begin
  result := nil;
  {$ifdef OSPOSIX}
  if fServicePrincipal <> '' then
  begin
    p := KerberosRealmPos(fServicePrincipal);
    if (p <= 1) or
       (p = length(fServicePrincipal)) or
       HasControlChars(pointer(fServicePrincipal), length(fServicePrincipal)) then
      EDigest.RaiseUtf8('Invalid Kerberos ServicePrincipal % (expected full principal)',
        [fServicePrincipal]);
  end;
  {$endif OSPOSIX}
  {$ifdef OSWINDOWS}
  if fRequireChannelBinding and
     (OSVersion < wSeven) then
    EDigest.RaiseU('Kerberos channel binding requires Windows 7 or later');
  {$endif OSWINDOWS}
  for i := 0 to high(fAllowedRealms) do
    if (fAllowedRealms[i] = '') or
       HasControlChars(pointer(fAllowedRealms[i]), length(fAllowedRealms[i])) or
       (PosExChar('@', fAllowedRealms[i]) <> 0) then
      EDigest.RaiseU('Invalid Kerberos AllowedRealms entry');
  result := THttpNegotiateServer.Create(self);
end;

// see https://developer.mozilla.org/en-US/docs/Web/HTTP/Authentication

procedure DoSspi(Sender: THttpClientSocket; var Context: THttpClientRequest;
  const Authenticate, InHeaderUp, OutHeader: RawUtf8);
var
  sc: TSecContext;
  bak: RawUtf8;
  unauthstatus: integer;
  a: ^THttpRequestAuthOptions;
  bin, bout: RawByteString;
  channelbindingtemp: THash512Rec;
  p: PUtf8Char;
begin
  if (Sender = nil) or
     not IdemPChar(pointer(Authenticate), SECPKGNAMEHTTP_UPPER) then
    exit;
  unauthstatus := Context.status; // either 401 (http auth) or 407 (proxy auth)
  bak := Context.header;
  InvalidateSecContext(sc);
  try
    // Kerberos + TLS may require tls-server-end-point channel binding
    if Assigned(Sender.Secure) and
       (Sender.AuthScheme in [wraNegotiateChannelBinding,
                              wraNegotiatePasswordKeytabChannelBinding]) then
      KerberosChannelBinding(Sender.Secure, sc, channelbindingtemp);
    // main Kerberos loop
    repeat
      p := FindNameValuePrefix(pointer(Sender.Http.Headers),
        pointer(InHeaderUp), SECPKGNAMEHTTP_UPPER + ' ');
      bin := Base64ToBin(TrimU(GetNextLine(p, p, {andtrim=}true)));
      a := @Sender.fExtendedOptions.Auth;
      if a^.Password <> '' then
        // from AuthorizeSspiUser()
        {$ifdef OSPOSIX}
        if Sender.AuthScheme in [wraNegotiatePasswordKeytab,
                                 wraNegotiatePasswordKeytabChannelBinding] then
          ClientSspiAuthWithPassword(sc, bin, a^.UserName, '',
            Sender.AuthorizeSspiSpn, bout, nil, {local=}Utf8ToString(a^.Password))
        else
        {$endif OSPOSIX}
          ClientSspiAuthWithPassword(sc, bin, a^.UserName, a^.Password,
            Sender.AuthorizeSspiSpn, bout)
      else
        // no password supplied: try current logged user
        ClientSspiAuth(sc, bin, Sender.AuthorizeSspiSpn, bout);
      if bout = '' then
        break;
      Context.header := OutHeader + BinToBase64(bout);
      if bak <> '' then
        Append(Context.header, #13#10, bak);
      Sender.RequestInternal(Context);
    until Context.status <> unauthstatus;
    // here Context is the final answer (success or auth error) from the server
  finally
    FreeSecContext(sc);
    if Assigned(Sender.OnLog) then
      Sender.OnLog(sllDebug, 'DoSspi %%', [OutHeader, Context.status], Sender);
    Context.header := bak;
  end;
end;

class function THttpClientSocket.OnAuthorizeSspi(Sender: THttpClientSocket;
  var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
begin
  if InitializeDomainAuth then
    // try to setup sspi/gssapi -> SECPKGNAMEHTTP
    DoSspi(Sender, Context, Authenticate,
      'WWW-AUTHENTICATE:',
      'Authorization: ' + SECPKGNAMEHTTP + ' ');
  result := false; // final RequestInternal() was done within DoSspi()
end;

procedure THttpClientSocket.AuthorizeSspiUser(const UserName: RawUtf8;
  const Password: SpiUtf8; const KerberosSpn: RawUtf8;
  NegotiateMode: THttpRequestAuthentication);
begin
  if not InitializeDomainAuth then
    EHttpSocket.RaiseUtf8('%.AuthorizeSspiUser: no % available on this system',
      [self, SECPKGNAMEAPI]);
  fOnAuthorize := nil;
  fExtendedOptions.AuthorizeSspiUser(UserName, Password, NegotiateMode);
  fOnAuthorize := OnAuthorizeSspi;
  // prepare a Service Principal Name (SPN) - maybe partial
  if KerberosSpn <> '' then
    if (PosExChar('@', KerberosSpn) <> 0) or
       (PosExChar('/', KerberosSpn) <> 0) then
      // full 'HTTP/server@TLD' form - 'HTTP/server' is enough on Windows/SSPI
      fAuthorizeSspiSpn := KerberosSpn
    else
      // here KerberosSpn is likely to be only the TLD
      Join(['HTTP/', LowerCase(fServer), '@', UpperCase(KerberosSpn)], fAuthorizeSspiSpn)
  else
  begin
    fAuthorizeSspiSpn := ClientForcedSpn;
    if fAuthorizeSspiSpn = '' then
      // set at least service name - @TLD extracted later from UserName or keytab
      Join(['HTTP/', LowerCase(fServer)], fAuthorizeSspiSpn);
  end;
end;

class function THttpClientSocket.OnProxyAuthorizeSspi(Sender: THttpClientSocket;
  var Context: THttpClientRequest; const Authenticate: RawUtf8): boolean;
begin
  if InitializeDomainAuth then
    // try to setup sspi/gssapi -> SECPKGNAMEHTTP
    DoSspi(Sender, Context, Authenticate,
      'PROXY-AUTHENTICATE:',
      'Proxy-Authorization: ' + SECPKGNAMEHTTP + ' ');
  result := false; // final RequestInternal() was done within DoSspi()
end;

{$endif NOKERBEROSCLIENT}

function OpenHttp(const aServer, aPort: RawUtf8; aTLS: boolean;
  aLayer: TNetLayer; const aUrlForProxy: RawUtf8; aTimeout: integer;
  aTLSContext: PNetTlsContext): THttpClientSocket;
var
  temp: TUri;
begin
  try
    result := THttpClientSocket.Open(aServer, aPort, aLayer, aTimeout,
      aTLS, aTLSContext, GetSystemProxyUri(aUrlForProxy, '', temp));
  except
    on ENetSock do
      result := nil;
  end;
end;

function OpenHttp(const aUri: RawUtf8; aAddress: PRawUtf8): THttpClientSocket;
var
  u: TUri;
begin
  result := nil;
  if not u.From(aUri) then
    exit;
  result := OpenHttp(u.Server, u.Port, u.Https, u.Layer, aUri);
  if aAddress <> nil then
    aAddress^ := u.Address;
end;

function DoHttpGet(http: THttpClientSocket; const url, inHeaders: RawUtf8;
  outHeaders: PRawUtf8; outStatus: PInteger): RawByteString;
var
  status: integer;
begin
  if Http <> nil then
  try
    Http.RedirectMax := 5; // fair enough
    status := Http.Get(url, 0, inHeaders);
    if outStatus <> nil then
      outStatus^ := status;
    if status in [HTTP_SUCCESS .. HTTP_PARTIALCONTENT] then
    begin
      result := Http.Http.Content;
      if outHeaders <> nil then
        outHeaders^ := Http.Http.Headers;
    end;
  finally
    Http.Free;
  end;
end;

function OpenHttpGet(const server, port, url, inHeaders: RawUtf8;
  outHeaders: PRawUtf8; aLayer: TNetLayer; aTLS: boolean;
  outStatus: PInteger; aTimeout: integer; ignoreTlsCertError: boolean): RawByteString;
var
  tmp: TNetTlsContext;
begin
  result := DoHttpGet(OpenHttp(server, port, aTLS, aLayer, '', aTimeout,
                        GetTlsContext(aTLS, ignoreTlsCertError, tmp)),
              url, inHeaders, outHeaders, outStatus);
end;


{ ******************** THttpRequest Abstract HTTP client class }

{ THttpRequestExtendedOptions }

procedure THttpRequestExtendedOptions.Init;
begin
  RecordZero(@self, TypeInfo(THttpRequestExtendedOptions));
end;

procedure THttpRequestExtendedOptions.InitDefault;
begin
  Init;
  RedirectMax := 4; // seems fair enough
  RecreateConnectionAfterSecs := 30; // 30 secs idle -> reopen
end;

procedure THttpRequestExtendedOptions.Clear;
begin
  FillZero(Auth.Password);
  FillZero(Auth.Token);
  Init;
end;

procedure THttpRequestExtendedOptions.ComputeTimeouts;
var
  def: integer;
begin
  def := CreateTimeoutMS;
  if ConnectTimeoutMS <= 0 then
    if def = 0 then
      ConnectTimeoutMS := HTTP_DEFAULT_CONNECTTIMEOUT
    else
      ConnectTimeoutMS := def;
  if SendTimeoutMS <= 0 then
    if def = 0 then
      SendTimeoutMS := HTTP_DEFAULT_SENDTIMEOUT
    else
      SendTimeoutMS := def;
  if ReceiveTimeoutMS <= 0 then
    if def = 0 then
      ReceiveTimeoutMS := HTTP_DEFAULT_RECEIVETIMEOUT
    else
      ReceiveTimeoutMS := def;
end;

procedure THttpRequestExtendedOptions.AuthorizeUserPassword(
  const UserName, Password: RawUtf8; Scheme: THttpRequestAuthentication);
begin
  Auth.UserName := UserName;
  Auth.Password := Password;
  Auth.Token := '';
  if (UserName = '') and
     not (Scheme in wraNegotiates) then
    Scheme := wraNone;
  Auth.Scheme := Scheme;
end;

procedure THttpRequestExtendedOptions.AuthorizeBasic(const UserName: RawUtf8;
  const Password: SpiUtf8);
begin
  AuthorizeUserPassword(UserName, Password, wraBasic);
end;

procedure THttpRequestExtendedOptions.AuthorizeDigest(const UserName: RawUtf8;
  const Password: SpiUtf8);
begin
  AuthorizeUserPassword(UserName, Password, wraDigest);
end;

procedure THttpRequestExtendedOptions.AuthorizeSspiUser(
  const UserName: RawUtf8; const Password: SpiUtf8; NegotiateMode: THttpRequestAuthentication);
begin
  if NegotiateMode in wraNegotiates then
    AuthorizeUserPassword(UserName, Password, NegotiateMode);
end;

procedure THttpRequestExtendedOptions.AuthorizeBearer(const Value: SpiUtf8);
begin
  Auth.UserName := '';
  Auth.Password := '';
  Auth.Token := Value;
  if Value = '' then
    Auth.Scheme := wraNone
  else
    Auth.Scheme := wraBearer;
end;

function THttpRequestExtendedOptions.SameAuth(
  Another: PHttpRequestExtendedOptions): boolean;
begin
  result := (Another <> nil) and
            (Auth.Scheme = Another^.Auth.Scheme);
  if result then
    case Auth.Scheme of
      wraNone:
        ;
      wraBearer:
        result := (Auth.Token = Another^.Auth.Token);
    else
      result := (Auth.UserName = Another^.Auth.UserName) and
                (Auth.Password = Another^.Auth.Password);
    end;
end;

function THttpRequestExtendedOptions.ToDocVariant(const Secret: RawByteString): variant;
var
  v: TDocVariantData absolute result;
begin
  result := SaveNetTlsContext(TLS, Secret);
  v.AddNameValuesToObject([
    'p',  Proxy,
    'pb', ProxyByPass,
    'as', ord(Auth.Scheme),
    'au', Auth.UserName,
    'ap', Auth.Password,
    'at', Auth.Token,
    'tm', CreateTimeoutMS,
    'tc', ConnectTimeoutMS,
    'ts', SendTimeoutMS,
    'tr', ReceiveTimeoutMS], {dontAddDefault=}true);
  // other fields (e.g. about Retry) are request-specific not per connection
  if v.Count = 0 then
    v.Clear;
end;

function THttpRequestExtendedOptions.ToUrlEncode(const UriRoot: RawUtf8;
  const Secret: RawByteString): RawUtf8;
begin
  result := _Safe(ToDocVariant(Secret))^.ToUrlEncode(UriRoot);
end;

function THttpRequestExtendedOptions.InitFromDocVariant(const Value: variant;
  const Secret: RawByteString): boolean;
var
  v: PDocVariantData;
  s: integer;
begin
  Init;
  result := _SafeObject(Value, v);
  if not result or
     (v^.Count = 0) then
    exit;
  LoadNetTlsContext(TLS, v^, Secret);
  v^.GetAsRawUtf8('p', Proxy);
  v^.GetAsRawUtf8('pb', ProxyByPass);
  if v^.GetAsInteger('as', s) and
     (cardinal(s) <= cardinal(high(Auth.Scheme))) then
    Auth.Scheme := THttpRequestAuthentication(s);
  v^.GetAsRawUtf8('au', Auth.UserName);
  v^.GetAsRawUtf8('ap', RawUtf8(Auth.Password));
  v^.GetAsRawUtf8('at', RawUtf8(Auth.Token));
  v^.GetAsInteger('tm', CreateTimeoutMS);
  v^.GetAsInteger('tc', ConnectTimeoutMS);
  v^.GetAsInteger('ts', SendTimeoutMS);
  v^.GetAsInteger('tr', ReceiveTimeoutMS);
end;

function THttpRequestExtendedOptions.InitFromUrl(const UrlParams: RawUtf8;
  const Secret: RawByteString): boolean;
var
  v: TDocVariantData;
begin
  v.InitFromUrl(pointer(UrlParams), JSON_FAST);
  result := InitFromDocVariant(variant(v), Secret);
end;


function ToText(wra: THttpRequestAuthentication): PShortString;
begin
  result := GetEnumName(TypeInfo(THttpRequestAuthentication), ord(wra));
end;

const
  TLS_ROUNDS = 1000;
  TLS_SALT = 'a41c0c2447821c01afdcdc75f7ab8a0a';
  // existing JSON/URI option names; '' means not persisted
  TLS_OPTION_NAME: array[TNetTlsOption] of RawUtf8 = (
    'ti', '', 'ta', 'td', '', '', '', 'tu', '', 'tn');

function SaveNetTlsContext(const TLS: TNetTlsContext;
  const Secret: RawByteString): variant;
var
  o: TNetTlsOption;
  options: TNetTlsOptions;
begin
  VarClear(result{%H-});
  TDocVariantData(result).InitObject(['te', TLS.Enabled],
    JSON_FAST, {dontAddDefault=}true);
  options := TLS.Options;
  for o := low(o) to high(o) do
    if (o in options) and
       (TLS_OPTION_NAME[o] <> '') then
      TDocVariantData(result).AddValue(TLS_OPTION_NAME[o], true);
  TDocVariantData(result).AddNameValuesToObject([
    'cf', TLS.CertificateFile,
    'ca', TLS.CACertificatesFile,
    'pf', TLS.PrivateKeyFile], {dontAddDefault=}true);
  if (TLS.PrivateKeyFile <> '') and
     (TLS.PrivatePassword <> '') then
    TDocVariantData(result).AddValueText('pp',
      BinToBase64uri(CryptDataWithSecret(TLS.PrivatePassword,
        [TLS.PrivateKeyFile, TLS.CertificateFile, Secret], TLS_ROUNDS, TLS_SALT)));
end;

procedure LoadNetTlsContext(var TLS: TNetTlsContext; const V: TDocVariantData;
  const Secret: RawByteString);
var
  o: TNetTlsOption;
  options: TNetTlsOptions;
  b: boolean;
begin
  V.GetAsBoolean('te', TLS.Enabled);
  options := TLS.Options;
  for o := low(o) to high(o) do
    if (TLS_OPTION_NAME[o] <> '') and
       V.GetAsBoolean(TLS_OPTION_NAME[o], b) then
      if b then
        include(options, o)
      else
        exclude(options, o);
  TLS.Options := options;
  V.GetAsRawUtf8('cf', TLS.CertificateFile);
  V.GetAsRawUtf8('ca', TLS.CACertificatesFile);
  V.GetAsRawUtf8('pf', TLS.PrivateKeyFile);
  if (TLS.PrivateKeyFile <> '') and
     V.GetAsRawUtf8('pp', TLS.PrivatePassword) then
    TLS.PrivatePassword := CryptDataWithSecret(Base64uriToBin(TLS.PrivatePassword),
      [TLS.PrivateKeyFile, TLS.CertificateFile, Secret], TLS_ROUNDS, TLS_SALT);
end;


{$ifdef USEHTTPREQUEST}

{ THttpRequest }

class function THttpRequest.InternalREST(const url, method: RawUtf8;
  const data: RawByteString; const header: RawUtf8; aIgnoreTlsCertificateErrors: boolean;
  timeout: integer; outHeaders: PRawUtf8; outStatus: PInteger; outError: PString): RawByteString;
var
  uri: TUri;
  outh: RawUtf8;
  status: integer;
begin
  FastAssignNew(result);
  with uri do
    if From(url) then
    try
      with self.Create(
        Server, Port, Https, '', '', timeout, timeout, timeout, Layer) do
      try
        IgnoreTlsCertificateErrors := aIgnoreTlsCertificateErrors;
        status := Request(Address, method, 0, header, data, '', outh, result);
        if outStatus <> nil then
          outStatus^ := status;
        if outHeaders <> nil then
          outHeaders^ := outh;
      finally
        Free;
      end;
    except
      on E: Exception do
      begin
        if outError <> nil then
          outError^ := E.Message;
        FastAssignNew(result);
      end;
    end;
end;

procedure THttpRequest.DoInternalConnect(const aServer, aPort: RawUtf8;
  aHttps: boolean; aLayer: TNetLayer);
begin
  fLayer := aLayer;
  fServer := aServer;
  fHttps := aHttps;
  fPort := GetCardinal(pointer(aPort));
  if fLayer <> nlUnix then
    if fPort = 0 then
      if fHttps then
        fPort := 443
      else
        fPort := 80;
  if fExtendedOptions.UserAgent = '' then
    fExtendedOptions.UserAgent := DefaultUserAgent(self);
  fExtendedOptions.ComputeTimeouts;
  InternalConnect;
end;

constructor THttpRequest.Create(const aServer, aPort: RawUtf8; aHttps: boolean;
  const aProxyName, aProxyByPass: RawUtf8;
  ConnectionTimeOut, SendTimeout, ReceiveTimeout: cardinal;
  aLayer: TNetLayer; const aUserAgent: RawUtf8);
begin
  fExtendedOptions.Proxy := aProxyName;
  fExtendedOptions.ProxyByPass := aProxyByPass;
  fExtendedOptions.ConnectTimeoutMS := ConnectionTimeOut;
  fExtendedOptions.SendTimeoutMS    := SendTimeout;
  fExtendedOptions.ReceiveTimeoutMS := ReceiveTimeout;
  fExtendedOptions.UserAgent := aUserAgent;
  DoInternalConnect(aServer, aPort, aHttps, aLayer); // raise exception on error
end;

constructor THttpRequest.Create(const aUri, aProxyName, aProxyByPass: RawUtf8;
  ConnectionTimeOut, SendTimeout, ReceiveTimeout: cardinal;
  aIgnoreTlsCertificateErrors: boolean);
var
  uri: TUri;
begin
  if not uri.From(aUri) then
    EHttpSocket.RaiseUtf8('%.Create: invalid url=%', [self, aUri]);
  fExtendedOptions.Tls.IgnoreCertificateErrors := aIgnoreTlsCertificateErrors;
  Create(uri.Server, uri.Port, uri.Https, aProxyName, aProxyByPass,
    ConnectionTimeOut, SendTimeout, ReceiveTimeout, uri.Layer);
end;

constructor THttpRequest.Create(
  const aUri: TUri; aOptions: PHttpRequestExtendedOptions);
begin
  if aOptions <> nil then
    fExtendedOptions := aOptions^; // to be set before Create=InternalConnect
  DoInternalConnect(aUri.Server, aUri.Port, aUri.Https, aUri.Layer);
end;

destructor THttpRequest.Destroy;
begin
  inherited Destroy;
  fExtendedOptions.Clear;
end;

function THttpRequest.Request(const url, method: RawUtf8; KeepAlive: cardinal;
  const InHeader: RawUtf8; const InData: RawByteString; const InDataType: RawUtf8;
  out OutHeader: RawUtf8; out OutData: RawByteString): integer;
var
  data: RawByteString;
  acceptEnc, contentEnc, u: RawUtf8;
  comp: PHttpSocketCompressRec;
  upload: boolean;
begin
  if (url = '') or
     (url[1] <> '/') then
    u := Join(['/', url])
  else // need valid url according to the HTTP/1.1 RFC
    u := url;
  fKeepAlive := KeepAlive;
  InternalCreateRequest(method, u); // should raise an exception on error
  try
    // common headers
    InternalAddHeader(InHeader);
    if InDataType <> '' then
      InternalAddHeader(Join(['Content-Type: ', InDataType]));
    // handle custom compression
    data := InData;
    if integer(fCompressAcceptHeader) <> 0 then
    begin
      comp := fCompressList.CompressContent(
        fCompressAcceptHeader, InDataType, data);
      if comp <> nil then
        InternalAddHeader(Join(['Content-Encoding: ', comp^.Name]));
    end;
    if fCompressList.AcceptEncodingClient <> '' then
      InternalAddHeader(fCompressList.AcceptEncodingClient);
    upload:= IsPost(method) or IsPut(method);
    // send request to remote server
    if Assigned(fOnUpload) and
       upload then
      fOnUpload(self, false)
    else if Assigned(fOnDownload) and
            not upload then
      fOnDownload(self, false);
    InternalSendRequest(method, data);
    // retrieve status and headers
    result := InternalRetrieveAnswer(OutHeader, contentEnc, acceptEnc, OutData);
    if Assigned(fOnUpload) and
       upload then
      fOnUpload(self, true)
    else if Assigned(fOnDownload) and
            not upload then
      fOnDownload(self, true);
    // handle incoming answer compression
    if OutData <> '' then
    begin
      if contentEnc <> '' then
        if fCompressList.UncompressContent(contentEnc, OutData) = nil then
          EHttpSocket.RaiseUtf8('%.Request: % uncompress error', [self, contentEnc]);
      if acceptEnc <> '' then
        fCompressList.DecodeAcceptEncoding(pointer(acceptEnc), fCompressAcceptHeader);
    end;
  finally
    InternalCloseRequest;
  end;
end;

class function THttpRequest.Get(const aUri: RawUtf8; const aHeader: RawUtf8;
  aIgnoreTlsCertificateErrors: boolean; outHeaders: PRawUtf8; outStatus: PInteger;
  timeout: integer): RawByteString;
begin
  result := InternalREST(aUri, 'GET', '', aHeader, aIgnoreTlsCertificateErrors,
    timeout, outHeaders, outStatus);
end;

class function THttpRequest.Post(const aUri: RawUtf8; const aData: RawByteString;
  const aHeader: RawUtf8; aIgnoreTlsCertificateErrors: boolean; outHeaders: PRawUtf8;
  outStatus: PInteger; timeout: integer): RawByteString;
begin
  result := InternalREST(aUri, 'POST', aData, aHeader,
    aIgnoreTlsCertificateErrors, timeout, outHeaders, outStatus);
end;

class function THttpRequest.Put(const aUri: RawUtf8; const aData: RawByteString;
  const aHeader: RawUtf8; aIgnoreTlsCertificateErrors: boolean;
  outHeaders: PRawUtf8; outStatus: PInteger; timeout: integer): RawByteString;
begin
  result := InternalREST(aUri, 'PUT', aData, aHeader,
    aIgnoreTlsCertificateErrors, timeout, outHeaders, outStatus);
end;

class function THttpRequest.Delete(const aUri: RawUtf8; const aHeader: RawUtf8;
  aIgnoreTlsCertificateErrors: boolean; outHeaders: PRawUtf8;
  outStatus: PInteger; timeout: integer): RawByteString;
begin
  result := InternalREST(aUri, 'DELETE', '', aHeader,
    aIgnoreTlsCertificateErrors, timeout, outHeaders, outStatus);
end;

function THttpRequest.RegisterCompress(aFunction: THttpSocketCompress;
  aCompressMinSize, aPriority: integer): boolean;
begin
  result := fCompressList.RegisterFunc(aFunction, aCompressMinSize, aPriority) <> nil;
end;


var
  _MainHttpClass: THttpRequestClass;

function MainHttpClass: THttpRequestClass;
begin
  if _MainHttpClass = nil then
  begin
    {$ifdef USEWININET}
    _MainHttpClass := TWinHttp;
    {$else}
    {$ifdef USELIBCURL}
    _MainHttpClass := TCurlHttp;
    {$endif USELIBCURL}
    {$ifdef USEDELPHINETHTTP}
    _MainHttpClass := TDelphiNetHttp;
    {$endif USEDELPHINETHTTP}
    {$endif USEWININET}
    if _MainHttpClass = nil then
      EHttpSocket.RaiseU('MainHttpClass: No THttpRequest class known!');
  end;
  result := _MainHttpClass;
end;

procedure ReplaceMainHttpClass(aClass: THttpRequestClass);
begin
  _MainHttpClass := aClass;
end;

{$endif USEHTTPREQUEST}


{ ******************** TWinHttp TWinINet classes }

procedure RemoveHeadInHeaders(var Header: RawUtf8);
var
  i: PtrInt;
begin
  // trim leading 'HTTP/1.1 200 OK'#$D#$A - needed for WinINet/WinHttp + curl
  TrimSelf(Header);
  if not IdemPChar(pointer(Header), 'HTTP/') then
    exit;
  i := PosEx(#13#10, Header); // end of line
  if i = 0 then
    Header := ''
  else
    Delete(Header, 1, i + 1);
end;


{$ifdef USEWININET}

{ TWinHttpApi }

function TWinHttpApi.InternalRetrieveAnswer(var Header, Encoding,
  AcceptEncoding: RawUtf8; var Data: RawByteString): integer;
var
  ChunkSize, Bytes, ContentLength, Read: cardinal;
  tmp: RawByteString;
begin
  // HTTP_QUERY* and WINHTTP_QUERY* do match -> common to TWinINet + TWinHttp
  result         := InternalGetInfo32(HTTP_QUERY_STATUS_CODE);
  Header         := InternalGetInfo(HTTP_QUERY_RAW_HEADERS_CRLF);
  RemoveHeadInHeaders(Header); // trim 'HTTP/1.1 200 OK' first line
  Encoding       := InternalGetInfo(HTTP_QUERY_CONTENT_ENCODING);
  AcceptEncoding := InternalGetInfo(HTTP_QUERY_ACCEPT_ENCODING);
  // retrieve received content (if any)
  Read := 0;
  ContentLength := InternalGetInfo32(HTTP_QUERY_CONTENT_LENGTH);
  if Assigned(fOnProgress) then
    fOnProgress(self, 0, ContentLength); // initial notification
  if Assigned(fOnDownload) then
    // download per-chunk using callback event
    repeat
      Bytes := InternalQueryDataAvailable;
      if Bytes = 0 then
        break;
      if integer(Bytes) > Length({%H-}tmp) then
      begin
        ChunkSize := fOnDownloadChunkSize;
        if ChunkSize <= 0 then
          ChunkSize := 65536; // 64KB seems fair enough by default
        if Bytes > ChunkSize then
          ChunkSize := Bytes;
        SetLength(tmp, ChunkSize);
      end;
      Bytes := InternalReadData(tmp, 0, Bytes);
      if Bytes = 0 then
        break;
      inc(Read, Bytes);
      if not fOnDownload(self, Read, ContentLength, Bytes, pointer(tmp)^) then
        break; // returned false = aborted
      if Assigned(fOnProgress) then
        fOnProgress(self, Read, ContentLength);
    until false
  else if ContentLength <> 0 then
  begin
    // optimized version reading "Content-Length: xxx" bytes
    SetLength(Data, ContentLength);
    repeat
      Bytes := InternalQueryDataAvailable;
      if Bytes = 0 then
      begin
        SetLength(Data, Read); // truncated content
        break;
      end;
      Bytes := InternalReadData(Data, Read, Bytes);
      if Bytes = 0 then
      begin
        SetLength(Data, Read); // truncated content
        break;
      end;
      inc(Read, Bytes);
      if Assigned(fOnProgress) then
        fOnProgress(self, Read, ContentLength);
    until Read = ContentLength;
  end
  else
  begin
    // Content-Length not set: read response in blocks of HTTP_RESP_BLOCK_SIZE
    repeat
      Bytes := InternalQueryDataAvailable;
      if Bytes = 0 then
        break;
      SetLength(Data, Read + Bytes{HTTP_RESP_BLOCK_SIZE});
      Bytes := InternalReadData(Data, Read, Bytes);
      if Bytes = 0 then
        break;
      inc(Read, Bytes);
      if Assigned(fOnProgress) then
        fOnProgress(self, Read, ContentLength);
    until false;
    SetLength(Data, Read);
  end;
  if Assigned(fOnProgress) then
    fOnProgress(self, Read, Read); // final notification
end;

class function TWinHttpApi.IsAvailable: boolean;
begin
  result := true; // both WinINet and WinHttp are statically linked
end;




{ TWinHttp }

function TWinHttp.InternalGetProtocols: cardinal;
begin
  // WINHTTP_FLAG_SECURE_PROTOCOL_SSL2 and WINHTTP_FLAG_SECURE_PROTOCOL_SSL3
  // are unsafe, disabled at Windows level, therefore never supplied
  result := WINHTTP_FLAG_SECURE_PROTOCOL_TLS1;
  if OSVersion >= wSeven then // Windows 7 and newer support TLS 1.1 & 1.2
    result := result or
              WINHTTP_FLAG_SECURE_PROTOCOL_TLS1_1 or
              WINHTTP_FLAG_SECURE_PROTOCOL_TLS1_2;
  if wsTls13 in WindowsSpecs then // Windows 11 or Server 2022
    result := result or
              WINHTTP_FLAG_SECURE_PROTOCOL_TLS1_3;
end;

procedure TWinHttp.InternalConnect;
var
  Callback: WINHTTP_STATUS_CALLBACK;
  CallbackRes: PtrInt absolute Callback; // for FPC compatibility
  access, protocols: cardinal;
  ua, pn, pb: SynUnicode;
begin
  WinHttpApiInitialize;
  Utf8ToSynUnicode(fExtendedOptions.UserAgent, ua);
  if IsNone(fExtendedOptions.Proxy) then
    access := WINHTTP_ACCESS_TYPE_NO_PROXY
  else if fExtendedOptions.Proxy = '' then
    if (OSVersion >= wEightOne) or
       WinHttpForceProxyDetection then
      access := WINHTTP_ACCESS_TYPE_AUTOMATIC_PROXY // Windows 8.1 and newer
    else
      access := WINHTTP_ACCESS_TYPE_NO_PROXY
  else
    access := WINHTTP_ACCESS_TYPE_NAMED_PROXY;
  if access <> WINHTTP_ACCESS_TYPE_NO_PROXY then
  begin
    Utf8ToSynUnicode(fExtendedOptions.Proxy, pn);
    Utf8ToSynUnicode(fExtendedOptions.ProxyByPass, pb);
  end;
  fSession := WinHttpApi.Open(pointer(ua), access, pointer(pn), pointer(pb), 0);
  if (fSession = nil) and
     WinHttpForceProxyDetection and
     (access = WINHTTP_ACCESS_TYPE_AUTOMATIC_PROXY) and
     (OSVersion < wEightOne) then
  begin
    // WinHttpForceProxyDetection flag may be too optimistic: try without it
    access := WINHTTP_ACCESS_TYPE_NO_PROXY;
    fSession := WinHttpApi.Open(pointer(ua), access, pointer(pn), pointer(pb), 0);
    if fSession <> nil then
      WinHttpForceProxyDetection := false; // flag was the culprit
  end;
  if fSession = nil then
    RaiseFromLastError('Open');
  // cf. http://msdn.microsoft.com/en-us/library/windows/desktop/aa384116
  if not WinHttpApi.SetTimeouts(fSession, HTTP_DEFAULT_RESOLVETIMEOUT,
     fExtendedOptions.ConnectTimeoutMS, fExtendedOptions.SendTimeoutMS,
     fExtendedOptions.ReceiveTimeoutMS) then
    RaiseFromLastError('SetTimeouts');
  if fHttps or
     (fExtendedOptions.RedirectMax > 0) then // may redirect from http to https
  begin
    protocols := InternalGetProtocols;
    if not WinHttpApi.SetOption(fSession, WINHTTP_OPTION_SECURE_PROTOCOLS,
        @protocols, SizeOf(protocols)) then
      RaiseFromLastError('SetOption(tls)');
    Callback := WinHttpApi.SetStatusCallback(fSession,
      WinHttpSecurityErrorCallback, WINHTTP_CALLBACK_FLAG_SECURE_FAILURE, nil);
    if CallbackRes = WINHTTP_INVALID_STATUS_CALLBACK then
      RaiseFromLastError('SetStatusCallback');
  end;
  fConnection := WinHttpApi.Connect(
    fSession, pointer(Utf8ToSynUnicode(fServer)), fPort, 0);
  if fConnection = nil then
    RaiseFromLastError('Connect');
end;

procedure TWinHttp.InternalCreateRequest(const aMethod, aUrl: RawUtf8);
const
  ALL_ACCEPT: array[0..1] of PWideChar = (
    '*/*', nil);
  ACCEPT_TYPES: array[boolean] of pointer = (
    @ALL_ACCEPT, nil);
var
  Flags: cardinal;
begin
  Flags := WINHTTP_FLAG_REFRESH; // options for a true RESTful request
  if fHttps then
    Flags := Flags or WINHTTP_FLAG_SECURE;
  fRequest := WinHttpApi.OpenRequest(fConnection, pointer(Utf8ToSynUnicode(aMethod)),
    pointer(Utf8ToSynUnicode(aUrl)), nil, nil, ACCEPT_TYPES[fNoAllAccept], Flags);
  if fRequest = nil then
    RaiseFromLastError('OpenRequest');
  if fKeepAlive = 0 then
  begin
    Flags := WINHTTP_DISABLE_KEEP_ALIVE;
    if not WinHttpApi.SetOption(
       fRequest, WINHTTP_OPTION_DISABLE_FEATURE, @Flags, SizeOf(Flags)) then
      RaiseFromLastError('SetOption(keepalive)');
  end;
end;

procedure TWinHttp.InternalCloseRequest;
begin
  if fRequest <> nil then
  begin
    WinHttpApi.CloseHandle(fRequest);
    FRequest := nil;
  end;
end;

procedure TWinHttp.InternalAddHeader(const hdr: RawUtf8);
var
  w: SynUnicode;
begin
  if hdr = '' then
    exit;
  Utf8ToSynUnicode(hdr, w);
  if not WinHttpApi.AddRequestHeaders(FRequest,
     pointer(w), length(w), WINHTTP_ADDREQ_FLAG_COALESCE) then
    RaiseFromLastError('AddRequestHeaders');
end;

procedure TWinHttp.InternalSendRequest(const aMethod: RawUtf8;
  const aData: RawByteString);

  function _SendRequest(L: cardinal): boolean;
  var
    Bytes, Current, Max, BytesWritten: cardinal;
  begin
    if Assigned(fOnUpload) and
       (IsPost(aMethod) or
        IsPut(aMethod)) then
    begin
      result := WinHttpApi.SendRequest(
        fRequest, nil, 0, nil, 0, L, 0);
      if result then
      begin
        Current := 0;
        while Current < L do
        begin
          Bytes := fOnDownloadChunkSize;
          if Bytes <= 0 then
            Bytes := 65536; // 64KB seems fair enough by default
          Max := L - Current;
          if Bytes > Max then
            Bytes := Max;
          if not WinHttpApi.WriteData(fRequest, @PByteArray(aData)[Current],
             Bytes, BytesWritten) then
            RaiseFromLastError('WriteData');
          inc(Current, BytesWritten);
          if not fOnUpload(Self, Current, L) then
            EWinHttp.RaiseUtf8('%: OnUpload cancel % on %:%',
              [self, aMethod, fServer, fPort]);
        end;
      end;
    end
    else
      result := WinHttpApi.SendRequest(
        fRequest, nil, 0, pointer(aData), L, L, 0);
  end;

var
  L: integer;
  policy, winAuth: cardinal;
  usr, pwd: SynUnicode;
begin
  if AuthScheme <> wraNone then
    if AuthScheme = wraBearer then
      InternalAddHeader(AuthorizationBearer(AuthToken))
    else
    begin
      case AuthScheme of
        wraBasic:
          winAuth := WINHTTP_AUTH_SCHEME_BASIC;
        wraDigest:
          winAuth := WINHTTP_AUTH_SCHEME_DIGEST;
        wraNegotiate,
        wraNegotiateChannelBinding:
          winAuth := WINHTTP_AUTH_SCHEME_NEGOTIATE;
      else // no RaiseUtf8 to avoid "winAuth not initialized" error on Delphi
        raise EWinHttp.CreateUtf8('%: unsupported AuthScheme=% on % %:%',
          [self, ToText(AuthScheme)^, aMethod, fServer, fPort]);
      end;
      Utf8ToSynUnicode(AuthUserName, usr);
      Utf8ToSynUnicode(AuthPassword, pwd);
      try
        if not WinHttpApi.SetCredentials(fRequest, WINHTTP_AUTH_TARGET_SERVER,
           winAuth, pointer(usr), pointer(pwd), nil) then
          RaiseFromLastError('SetCredentials');
      finally
        FillZero(pwd);
      end;
    end;
  if IgnoreTlsCertificateErrors then
    if fHttps or
       (fExtendedOptions.RedirectMax > 0) then // may redirect from http to https
      if not WinHttpApi.SetOption(fRequest, WINHTTP_OPTION_SECURITY_FLAGS,
         @SECURITY_FLAG_IGNORE_CERTIFICATES, SizeOf(cardinal)) then
        RaiseFromLastError('SetOption(ignorecert)');
  if fExtendedOptions.RedirectMax > 0 then
    policy := WINHTTP_OPTION_REDIRECT_POLICY_DISALLOW_HTTPS_TO_HTTP
  else
    policy := WINHTTP_OPTION_REDIRECT_POLICY_NEVER;
  if not WinHttpApi.SetOption(fRequest, WINHTTP_OPTION_REDIRECT_POLICY,
      @policy, SizeOf(policy)) then
    RaiseFromLastError('SetOption(redirectpolicy)');
  if fExtendedOptions.RedirectMax > 0 then
    if not WinHttpApi.SetOption(fRequest,
        WINHTTP_OPTION_MAX_HTTP_AUTOMATIC_REDIRECTS,
        @fExtendedOptions.RedirectMax, SizeOf(fExtendedOptions.RedirectMax)) then
      RaiseFromLastError('SetOption(redirectmax)');
  L := length(aData);
  if _SendRequest(L) and
     WinHttpApi.ReceiveResponse(fRequest, nil) then
    exit; // success
  if (fHttps or
      (fExtendedOptions.RedirectMax > 0)) and
     (GetLastError = ERROR_WINHTTP_CLIENT_AUTH_CERT_NEEDED) and
     IgnoreTlsCertificateErrors and
     WinHttpApi.SetOption(fRequest, WINHTTP_OPTION_SECURITY_FLAGS,
       @SECURITY_FLAG_IGNORE_CERTIFICATES, SizeOf(cardinal)) and
     WinHttpApi.SetOption(fRequest, WINHTTP_OPTION_CLIENT_CERT_CONTEXT,
       pointer(WINHTTP_NO_CLIENT_CERT_CONTEXT), 0) and
     _SendRequest(L) and // retry
     WinHttpApi.ReceiveResponse(fRequest, nil) then
    exit; // success with no certificate validation
  // if we reached here, an error occurred
  RaiseFromLastError('SendRequest');
end;

function TWinHttp.InternalGetInfo(Info: cardinal): RawUtf8;
var
  dwSize, dwIndex: cardinal;
  tmp: TSynTempBuffer;
begin
  FastAssignNew(result);
  dwIndex := 0;
  dwSize := tmp.Init; // first try with stack buffer (in bytes)
  try
    if not WinHttpApi.QueryHeaders(fRequest, Info, nil, tmp.buf, dwSize, dwIndex) then
    begin
      if GetLastError <> ERROR_INSUFFICIENT_BUFFER then
        exit;
      dwIndex := 0;
      tmp.Init(dwSize); // need more space (seldom needed)
      if not WinHttpApi.QueryHeaders(fRequest, Info, nil, tmp.buf, dwSize, dwIndex) then
        exit;
    end;
    Unicode_ToUtf8(tmp.buf, dwSize shr 1, result);
  finally
    tmp.Done;
  end;
end;

function TWinHttp.InternalGetInfo32(Info: cardinal): cardinal;
var
  dwSize, dwIndex, res: cardinal;
begin
  dwSize := SizeOf(res);
  dwIndex := 0;
  Info := Info or WINHTTP_QUERY_FLAG_NUMBER;
  if WinHttpApi.QueryHeaders(fRequest, Info, nil, @res, dwSize, dwIndex) then
    result := res
  else
    result := 0;
end;

function TWinHttp.InternalQueryDataAvailable: cardinal;
begin
  if not WinHttpApi.QueryDataAvailable(fRequest, result) then
    if GetLastError = ERROR_WINHTTP_OPERATION_CANCELLED then
      result := 0 // connection may be closed by the server e.g. on 30x redirect
    else
      RaiseFromLastError('QueryDataAvailable');
end;

function TWinHttp.InternalReadData(var Data: RawByteString;
  Read: PtrInt; Size: cardinal): cardinal;
begin
  if not WinHttpApi.ReadData(fRequest, @PByteArray(Data)[Read], Size, result) then
    RaiseFromLastError('ReadData');
end;

destructor TWinHttp.Destroy;
begin
  if fConnection <> nil then
    WinHttpApi.CloseHandle(fConnection);
  if fSession <> nil then
    WinHttpApi.CloseHandle(fSession);
  inherited Destroy;
end;

procedure TWinHttp.RaiseFromLastError(const ctxt: ShortString);
var
  err: integer;
begin
  err := GetLastError;
  EWinHttp.RaiseUtf8('%: % error [%] (%) on %:%',
    [self, ctxt, WinApiErrorShort(err, WinHttpApi.LibraryHandle),
     err, fServer, fPort]);
end;


{ TWinINet }

procedure TWinINet.RaiseFromLastError(const ctxt: ShortString);
var
  err: integer;
  E: EWinINet;
begin
  // see http://msdn.microsoft.com/en-us/library/windows/desktop/aa383884
  err := GetLastError;
  E := EWinINet.CreateUtf8('%: % error [%] (%) on %:%',
    [self, ctxt, SysErrorMessageWinInet(err), err, fServer, fPort]);
  E.fLastError := err;
  raise E;
end;

procedure TWinINet.InternalConnect;
var
  OpenType: integer;
  ua, pn, pb: SynUnicode;
begin
  if IsNone(fExtendedOptions.Proxy) then
    OpenType := INTERNET_OPEN_TYPE_DIRECT
  else if fExtendedOptions.Proxy = '' then
    OpenType := INTERNET_OPEN_TYPE_PRECONFIG
  else
    OpenType := INTERNET_OPEN_TYPE_PROXY;
  Utf8ToSynUnicode(fExtendedOptions.UserAgent, ua);
  Utf8ToSynUnicode(fExtendedOptions.Proxy, pn);
  Utf8ToSynUnicode(fExtendedOptions.ProxyByPass, pb);
  fSession := InternetOpenW(pointer(ua), OpenType, pointer(pn), pointer(pb), 0);
  if fSession = nil then
    RaiseFromLastError('Open');
  if not InternetSetOption(fSession, INTERNET_OPTION_CONNECT_TIMEOUT,
     @fExtendedOptions.ConnectTimeoutMS, SizeOf(fExtendedOptions.ConnectTimeoutMS)) then
    RaiseFromLastError('SetConnectTimeout');
  if not InternetSetOption(fSession, INTERNET_OPTION_SEND_TIMEOUT,
     @fExtendedOptions.SendTimeoutMS, SizeOf(fExtendedOptions.SendTimeoutMS)) then
    RaiseFromLastError('SetSendTimeout');
  if not InternetSetOption(fSession, INTERNET_OPTION_RECEIVE_TIMEOUT,
     @fExtendedOptions.ReceiveTimeoutMS, SizeOf(fExtendedOptions.ReceiveTimeoutMS)) then
    RaiseFromLastError('SetReceiveTimeout');
  fConnection := InternetConnectA(fSession, pointer(fServer), fPort,
    nil, nil, INTERNET_SERVICE_HTTP, 0, 0);
  if fConnection = nil then
    RaiseFromLastError('Connect');
end;

procedure TWinINet.InternalCreateRequest(const aMethod, aUrl: RawUtf8);
const
  ALL_ACCEPT: array[0..1] of PAnsiChar = (
    '*/*', nil);
  ACCEPT_TYPES: array[boolean] of pointer = (
    @ALL_ACCEPT, nil);
var
  Flags: cardinal;
begin
  Flags := INTERNET_FLAG_HYPERLINK or INTERNET_FLAG_PRAGMA_NOCACHE or
    INTERNET_FLAG_RESYNCHRONIZE; // options for a true RESTful request
  if fKeepAlive <> 0 then
    Flags := Flags or INTERNET_FLAG_KEEP_CONNECTION;
  if fHttps then
    Flags := Flags or INTERNET_FLAG_SECURE;
  FRequest := HttpOpenRequestA(FConnection, pointer(aMethod), pointer(aUrl),
    nil, nil, ACCEPT_TYPES[fNoAllAccept], Flags, 0);
  if FRequest = nil then
    RaiseFromLastError('OpenRequest');
end;

procedure TWinINet.InternalCloseRequest;
begin
  if fRequest <> nil then
  begin
    InternetCloseHandle(fRequest);
    fRequest := nil;
  end;
end;

procedure TWinINet.InternalAddHeader(const hdr: RawUtf8);
begin
  if (hdr <> '') and
     not HttpAddRequestHeadersA(fRequest, pointer(hdr), length(hdr),
       HTTP_ADDREQ_FLAG_COALESCE) then
    RaiseFromLastError('AddHeader');
end;

procedure TWinINet.InternalSendRequest(const aMethod: RawUtf8; const aData:
  RawByteString);
var
  buff: TInternetBuffersA;
  datapos, datalen, max, Bytes, BytesWritten: cardinal;
begin
  datalen := length(aData);
  if (datalen > 0) and
     Assigned(fOnUpload) then
  begin
    FillCharFast(buff, SizeOf(buff), 0);
    buff.dwStructSize := SizeOf(buff);
    buff.dwBufferTotal := Length(aData);
    if not HttpSendRequestExA(fRequest, @buff, nil, 0, 0) then
      RaiseFromLastError('SendRequest');
    datapos := 0;
    while datapos < datalen do
    begin
      Bytes := fOnDownloadChunkSize;
      if Bytes <= 0 then
        Bytes := 65536; // 64KB seems fair enough by default
      max := datalen - datapos;
      if Bytes > max then
        Bytes := max;
      if not InternetWriteFile(fRequest,
         @PByteArray(aData)[datapos], Bytes, BytesWritten) then
        RaiseFromLastError('WriteFile');
      inc(datapos, BytesWritten);
      if not fOnUpload(Self, datapos, datalen) then
        raise EWinINet.CreateFmt('OnUpload Canceled %s', [aMethod]);
    end;
    if not HttpEndRequest(fRequest, nil, 0, 0) then
      RaiseFromLastError('EndRequest');
  end
  else
    // blocking send with no callback
    if not HttpSendRequestA(fRequest, nil, 0, pointer(aData), length(aData)) then
      RaiseFromLastError('SendRequest');
end;

function TWinINet.InternalGetInfo(Info: cardinal): RawUtf8;
var
  dwSize, dwIndex: cardinal;
  tmp: TSynTempBuffer;
begin
  FastAssignNew(result);
  dwIndex := 0;
  dwSize := tmp.Init; // first try with stack buffer (in bytes)
  try
    if not HttpQueryInfoW(fRequest, Info, tmp.buf, dwSize, dwIndex) then
    begin
      if GetLastError <> ERROR_INSUFFICIENT_BUFFER then
        exit;
      dwIndex := 0;
      tmp.Init(dwSize); // need more space (seldom needed)
      if not HttpQueryInfoW(fRequest, Info, tmp.buf, dwSize, dwIndex) then
        exit;
    end;
    Unicode_ToUtf8(tmp.buf, dwSize shr 1, result);
  finally
    tmp.Done;
  end;
end;

function TWinINet.InternalGetInfo32(Info: cardinal): cardinal;
var
  dwSize, dwIndex, res: cardinal;
begin
  dwSize := SizeOf(res);
  dwIndex := 0;
  Info := Info or HTTP_QUERY_FLAG_NUMBER;
  if HttpQueryInfoA(fRequest, Info, @res, dwSize, dwIndex) then
    result := res
  else
    result := 0;
end;

function TWinINet.InternalQueryDataAvailable: cardinal;
begin
  if not InternetQueryDataAvailable(fRequest, result, 0, 0) then
    RaiseFromLastError('QueryDataAvailable');
end;

function TWinINet.InternalReadData(var Data: RawByteString;
  Read: PtrInt; Size: cardinal): cardinal;
begin
  if not InternetReadFile(fRequest, @PByteArray(Data)[Read], Size, result) then
    RaiseFromLastError('ReadData');
end;

destructor TWinINet.Destroy;
begin
  if fConnection <> nil then
    InternetCloseHandle(FConnection);
  if fSession <> nil then
    InternetCloseHandle(FSession);
  inherited Destroy;
end;

{$endif USEWININET}


{$ifdef USELIBCURL}

{ ECurlHttp }

constructor ECurlHttp.Create(error: TCurlResult;
  const Msg: string; const Args: array of const);
begin
  inherited CreateFmt(Msg, Args);
  fError:= error;
end;


{ TCurlHttp }

procedure TCurlHttp.InternalConnect;
var
  ms: integer;
begin
  if not IsAvailable then
    raise ECurlHttp.CreateFmt('No available %s', [LIBCURL_DLL]);
  fHandle := curl.easy_init;
  if curl.globalShare <> nil then
    curl.easy_setopt(fHandle, coShare, curl.globalShare);
  curl.easy_setopt(fHandle, coConnectTimeoutMs,
    fExtendedOptions.ConnectTimeOutMS); // default=300 !
  ms := MaxPtrInt(fExtendedOptions.ReceiveTimeoutMS, fExtendedOptions.SendTimeoutMS);
  if ms <> 0 then // prevent send+receive forever
    curl.easy_setopt(fHandle, coTimeoutMs, ms);
  // coTimeout=CURLOPT_TIMEOUT is global for the transfer, so shouldn't be used
  if fLayer = nlUnix then
    // see CURLOPT_UNIX_SOCKET_PATH doc
    fRootURL := 'http://localhost'
  else
    FormatUtf8('http%://%:%', [TLS_TEXT[fHttps], fServer, fPort], fRootURL);
end;

destructor TCurlHttp.Destroy;
begin
  if fHandle <> nil then
    curl.easy_cleanup(fHandle);
  inherited;
end;

function TCurlHttp.GetCACertFile: RawUtf8;
begin
  result := fTls.CACertFile;
end;

procedure TCurlHttp.SetCACertFile(const aCertFile: RawUtf8);
begin
  fTls.CACertFile := aCertFile;
end;

procedure TCurlHttp.UseClientCertificate(const aCertFile, aCACertFile, aKeyName,
  aPassPhrase: RawUtf8);
begin
  fTls.CertFile := aCertFile;
  fTls.CACertFile := aCACertFile;
  fTls.KeyName := aKeyName;
  fTls.PassPhrase := aPassPhrase;
end;

function CurlWriteLastResponseHeader(buffer: PAnsiChar; size, nitems: PtrUInt;
  opaque: pointer): PtrUInt; cdecl;
var
  headers: PRawByteString absolute opaque;
begin
  if (headers <> nil) and
     (size * nitems >= 5) then
    if IdemPChar(pointer(buffer), 'HTTP/') then
      // a new HTTP response starts (e.g. redirect): discard previous headers
      headers^ := '';
  result := CurlWriteRawByteString(buffer, size, nitems, opaque);
end;

procedure TCurlHttp.InternalCreateRequest(const aMethod, aUrl: RawUtf8);
const
  CERT_PEM: RawUtf8 = 'PEM';
  NO_PROXY: AnsiChar = #0; // non-nil pointer to an empty C string
begin
  fIn.URL := Join([fRootURL, aUrl]);
  curl.easy_setopt(fHandle, coFollowLocation,
    ord(fExtendedOptions.RedirectMax > 0));
  if fExtendedOptions.RedirectMax > 0 then
    curl.easy_setopt(fHandle, coMaxRedirs, fExtendedOptions.RedirectMax);
  //curl.easy_setopt(fHandle,coTCPNoDelay,0); // disable Nagle
  if fLayer = nlUnix then
    curl.easy_setopt(fHandle, coUnixSocketPath, pointer(fServer));
  curl.easy_setopt(fHandle, coURL, pointer(fIn.URL));
  if fExtendedOptions.Proxy <> '' then              // '' will use default proxy
    if IsNone(fExtendedOptions.Proxy) then
      curl.easy_setopt(fHandle, coProxy, @NO_PROXY) // disable proxies
    else
      curl.easy_setopt(fHandle, coProxy, pointer(fExtendedOptions.Proxy));
  if fHttps or
     (fExtendedOptions.RedirectMax > 0) then // may redirect from http to https
    // see https://curl.haxx.se/libcurl/c/simplessl.html
    if IgnoreTlsCertificateErrors then
    begin
      curl.easy_setopt(fHandle, coSSLVerifyPeer, 0);
      curl.easy_setopt(fHandle, coSSLVerifyHost, 0);
      //curl.easy_setopt(fHandle,coProxySSLVerifyPeer,0);
      //curl.easy_setopt(fHandle,coProxySSLVerifyHost,0);
    end
    else
    begin
      curl.easy_setopt(fHandle, coSSLVerifyPeer, 1);
      curl.easy_setopt(fHandle, coSSLVerifyHost, 2);
      if fTls.CertFile <> '' then
      begin
        curl.easy_setopt(fHandle, coSSLCertType, pointer(CERT_PEM));
        curl.easy_setopt(fHandle, coSSLCert, pointer(fTls.CertFile));
        if fTls.PassPhrase <> '' then
          curl.easy_setopt(fHandle, coSSLCertPasswd, pointer(fTls.PassPhrase));
        curl.easy_setopt(fHandle, coSSLKeyType, nil);
        curl.easy_setopt(fHandle, coSSLKey, pointer(fTls.KeyName));
        curl.easy_setopt(fHandle, coCAInfo, pointer(fTls.CACertFile));
        curl.easy_setopt(fHandle, coSSLVerifyPeer, 1);
      end
      else if fTls.CACertFile <> '' then
        curl.easy_setopt(fHandle, coCAInfo, pointer(fTls.CACertFile));
    end;
  curl.easy_setopt(fHandle, coUserAgent, pointer(fExtendedOptions.UserAgent));
  curl.easy_setopt(fHandle, coWriteFunction, @CurlWriteRawByteString);
  curl.easy_setopt(fHandle, coHeaderFunction, @CurlWriteLastResponseHeader);
  fIn.Method := UpperCase(aMethod);
  if fIn.Method = '' then
    fIn.Method := 'GET';
  if fIn.Method = 'GET' then
    fIn.Headers := nil
  else // disable Expect 100 continue in libcurl
    fIn.Headers := curl.slist_append(nil, 'Expect:');
  Finalize(fOut);
end;

procedure TCurlHttp.InternalAddHeader(const hdr: RawUtf8);
var
  P: PUtf8Char;
  s: RawUtf8;
begin
  P := pointer(hdr);
  while P <> nil do
  begin
    s := GetNextLine(P, P);
    if s <> '' then // nil would reset the whole list
      fIn.Headers := curl.slist_append(fIn.Headers, pointer(s));
  end;
end;

class function TCurlHttp.IsAvailable: boolean;
begin
  result := CurlIsAvailable;
end;

const
  WRA2CAU: array[THttpRequestAuthentication] of TCurlAuths = (
    [],             // wraNone
    [cauBasic],     // wraBasic
    [cauDigest],    // wraDigest
    [cauNegotiate], // wraNegotiate
    [cauNegotiate], // wraNegotiateChannelBinding
    [cauNegotiate], // wraNegotiatePasswordKeytab
    [cauNegotiate], // wraNegotiatePasswordKeytabChannelBinding
    [cauBearer]);   // wraBearer

procedure TCurlHttp.InternalSendRequest(const aMethod: RawUtf8;
  const aData: RawByteString);
begin
  // 1. handle authentication
  curl.easy_setopt(fHandle, coUserName, pointer(AuthUserName));
  curl.easy_setopt(fHandle, coPassword, pointer(AuthPassword));
  curl.easy_setopt(fHandle, coXOAuth2Bearer, pointer(AuthToken));
  curl.easy_setopt(fHandle, coHttpAuth, WRA2CAU[AuthScheme]);
  // 2. main request options
  // the only verb which do not expect body in answer is HEAD - OPTIONS could
  curl.easy_setopt(fHandle, coNoBody, ord(IsHead(fIn.Method)));
  // see http://curl.haxx.se/libcurl/c/CURLOPT_CUSTOMREQUEST.html
  curl.easy_setopt(fHandle, coCustomRequest, pointer(fIn.Method));
  if aData <> '' then
  begin
    // libcurl sets Content-Type: application/x-www-form-urlencoded by default
    // when CURLOPT_POSTFIELDS option is used
    curl.easy_setopt(fHandle, coPostFields, pointer(aData));
    curl.easy_setopt(fHandle, coPostFieldSize, length(aData));
  end
  else
    // resets the request type to the default to disable the POST with no body
    curl.easy_setopt(fHandle, coPost, 0);
  curl.easy_setopt(fHandle, coHttpHeader, fIn.Headers);
  curl.easy_setopt(fHandle, coWriteData, @fOut.Data);
  curl.easy_setopt(fHandle, coWriteHeader, @fOut.Header);
end;

function xfer_info(clientp: pointer;
  dltotal, dlnow, ultotal, ulnow: Int64): integer; cdecl;
// should be a separated function for FPC
var
  s: TCurlHttp;
begin
  s := TCurlHttp(clientp);
  if Assigned(s.OnUploadProgress) and
     ((ulnow <> s.fLast.ulNow) or
      (ultotal <> s.fLast.ulTotal)) then
  begin
    s.OnUploadProgress(s, ulnow, ultotal);
    s.fLast.ulTotal := ultotal;
    s.fLast.ulNow := ulnow;
  end;
  if Assigned(s.OnDownloadProgress) and
     ((dlnow <> s.fLast.dlNow) or
      (dltotal <> s.fLast.dlTotal)) then
  begin
    s.OnDownloadProgress(s, dlnow, dltotal);
    s.fLast.dlTotal := dltotal;
    s.fLast.dlNow := dlnow;
  end;
  result := 0;
end;

function TCurlHttp.InternalRetrieveAnswer(
  var Header, Encoding, AcceptEncoding: RawUtf8; var Data: RawByteString): integer;
var
  res: TCurlResult;
  P: PUtf8Char;
  s: RawUtf8;
  i: integer;
  rc: TCurlLong; // CURLINFO_RESPONSE_CODE writes C long
begin
  if Assigned(OnUploadProgress) or
     Assigned(OnDownloadProgress) then
  begin
    fLast.dlTotal := -1;
    fLast.dlNow := -1;
    fLast.ulTotal := -1;
    fLast.ulNow := -1;
    curl.easy_setopt(fHandle, coXferInfoData, pointer(self));
    curl.easy_setopt(fHandle, coXferInfoFunction, @xfer_info);
    curl.easy_setopt(fHandle, coNoProgress, 0);
  end
  else
    curl.easy_setopt(fHandle, coNoProgress, 1);
  res := curl.easy_perform(fHandle);
  curl.easy_setopt(fHandle, coNoProgress, 1);
  curl.easy_setopt(fHandle, coXferInfoFunction, nil);
  curl.easy_setopt(fHandle, coXferInfoData, nil);
  if res <> crOK then
    raise ECurlHttp.Create(res, 'libcurl error %d (%s) on %s %s',
      [ord(res), curl.easy_strerror(res), fIn.Method, fIn.URL]);
  rc := 0;
  curl.easy_getinfo_long(fHandle, ciResponseCode, rc);
  result := rc;
  Header := fOut.Header;
  RemoveHeadInHeaders(Header); // trim 'HTTP/1.1 200 OK' first line
  P := pointer(Header);
  while P <> nil do
  begin
    s := GetNextLine(P, P);
    case IdemPCharSep(pointer(s),
        'ACCEPT-ENCODING:|CONTENT-ENCODING:|') of
      0:
        TrimCopy(s, 17, 100, AcceptEncoding);
      1:
        TrimCopy(s, 18, 100, Encoding);
    end;
  end;
  Data := fOut.Data;
end;

procedure TCurlHttp.InternalCloseRequest;
begin
  if fIn.Headers <> nil then
  begin
    curl.slist_free_all(fIn.Headers);
    fIn.Headers := nil;
  end;
  Finalize(fIn);
  fIn.DataOffset := 0;
  Finalize(fOut);
end;

{$endif USELIBCURL}

{$ifdef USEDELPHINETHTTP}

{ TDelphiNetHttp }

procedure TDelphiNetHttp.InternalConnect;
begin
  if fLayer <> nlTcp then
    EHttpSocket.RaiseUtf8('%: unsupported layer %', [self, ord(fLayer)]);
  fClient := THTTPClient.Create;
  if fExtendedOptions.ConnectTimeOutMS > 0 then
    fClient.ConnectionTimeout := fExtendedOptions.ConnectTimeOutMS;
  if fExtendedOptions.SendTimeoutMS > 0 then
    fClient.SendTimeout := fExtendedOptions.SendTimeoutMS;
  if fExtendedOptions.ReceiveTimeoutMS > 0 then
    fClient.ResponseTimeout := fExtendedOptions.ReceiveTimeoutMS;
  fClient.AllowCookies := false; // as the other THttpRequest classes
  if (fExtendedOptions.Proxy <> '') and
     not IsNone(fExtendedOptions.Proxy) then
    fClient.ProxySettings := TProxySettings.Create(
      Utf8ToString(fExtendedOptions.Proxy));
  fClient.OnValidateServerCertificate := DoValidateServerCertificate;
  FormatUtf8('http%://%:%', [TLS_TEXT[fHttps], fServer, fPort], fRootUrl);
end;

procedure TDelphiNetHttp.DoValidateServerCertificate(const Sender: TObject;
  const ARequest: TURLRequest; const Certificate: TCertificate;
  var Accepted: boolean);
begin
  // Accepted is already true if the OS trusted the certificate
  if IgnoreTlsCertificateErrors then
    Accepted := true;
end;

destructor TDelphiNetHttp.Destroy;
begin
  fRequest := nil;
  fClient.Free;
  inherited Destroy;
end;

class function TDelphiNetHttp.IsAvailable: boolean;
begin
  result := true;
end;

procedure TDelphiNetHttp.InternalCreateRequest(const aMethod, aUrl: RawUtf8);
var
  m: RawUtf8;
begin
  m := UpperCase(aMethod);
  if m = '' then
    m := 'GET';
  fRequest := fClient.GetRequest(Utf8ToString(m), Utf8ToString(Join([fRootUrl, aUrl])));
  if fExtendedOptions.UserAgent <> '' then
    fRequest.UserAgent := Utf8ToString(fExtendedOptions.UserAgent);
  Finalize(fOut);
end;

procedure TDelphiNetHttp.InternalAddHeader(const hdr: RawUtf8);
var
  P: PUtf8Char;
  s, n, v: RawUtf8;
  i: PtrInt;
begin
  P := pointer(hdr);
  while P <> nil do
  begin
    s := GetNextLine(P, P);
    i := PosExChar(':', s);
    if i > 1 then
    begin
      TrimCopy(s, 1, i - 1, n);
      TrimCopy(s, i + 1, maxInt, v);
      fRequest.AddHeader(Utf8ToString(n), Utf8ToString(v));
    end;
  end;
end;

function StillPacked(const aEncoding: RawUtf8; const aBody: RawByteString): boolean;
begin
  // under iOS, NSURLSession unpacks gzip/deflate itself but keeps
  // reporting Content-Encoding - unpacking it a second time then fails with
  // "gzip uncompress error". So we decide by the content, not by the header
  result := false;
  if (aEncoding = '') or
     (length(aBody) < 2) then
    exit;
  if IdemPropNameU(aEncoding, 'gzip') then
    result := (PByteArray(aBody)[0] = $1f) and  // gzip magic
              (PByteArray(aBody)[1] = $8b)
  else if IdemPropNameU(aEncoding, 'deflate') then
    result := PByteArray(aBody)[0] = $78        // zlib header
  else
    result := true; // e.g. mORMot's own synlz, which no OS ever touches
end;

procedure TDelphiNetHttp.InternalSendRequest(const aMethod: RawUtf8;
  const aData: RawByteString);
var
  src, dst: TRawByteStringStream;
  resp: IHTTPResponse;
  h: TNetHeaders;
  n, v: RawUtf8;
  i: PtrInt;
begin
  if AuthScheme = wraBearer then
    InternalAddHeader(Join(['Authorization: Bearer ', AuthToken]))
  else if AuthScheme = wraBasic then
    InternalAddHeader(Join(['Authorization: Basic ',
      BinToBase64(Join([AuthUserName, ':', AuthPassword]))]));
  fClient.HandleRedirects := fExtendedOptions.RedirectMax > 0;
  if fExtendedOptions.RedirectMax > 0 then
    fClient.MaxRedirects := fExtendedOptions.RedirectMax;
  src := nil;
  dst := TRawByteStringStream.Create;
  try
    if aData <> '' then
    begin
      src := TRawByteStringStream.Create(aData);
      fRequest.SourceStream := src;
    end;
    resp := fClient.Execute(fRequest, dst);
    fOut.Status := resp.StatusCode;
    h := resp.Headers;
    for i := 0 to high(h) do
    begin
      StringToUtf8(h[i].Name, n);
      if n = '' then
        continue; // e.g. the status line on Android
      StringToUtf8(h[i].Value, v);
      Append(fOut.Header, [n, ': ', v, #13#10]);
      if IdemPropNameU(n, 'Content-Encoding') then
        fOut.Encoding := v
      else if IdemPropNameU(n, 'Accept-Encoding') then
        fOut.AcceptEncoding := v;
    end;
    fOut.Data := dst.DataString;
    if not StillPacked(fOut.Encoding, fOut.Data) then
      fOut.Encoding := ''; // the OS did unpack it for us
  finally
    fRequest.SourceStream := nil;
    dst.Free;
    src.Free;
  end;
end;

function TDelphiNetHttp.InternalRetrieveAnswer(
  var Header, Encoding, AcceptEncoding: RawUtf8; var Data: RawByteString): integer;
begin
  result := fOut.Status;
  Header := fOut.Header;
  Encoding := fOut.Encoding;
  AcceptEncoding := fOut.AcceptEncoding;
  Data := fOut.Data;
end;

procedure TDelphiNetHttp.InternalCloseRequest;
begin
  fRequest := nil;
  Finalize(fOut);
end;

{$endif USEDELPHINETHTTP}


{ ******************** IHttpClient / TSimpleHttpClient Wrappers }

{ THttpClientAbstract }

destructor THttpClientAbstract.Destroy;
begin
  Close;
  inherited Destroy;
end;

function THttpClientAbstract.Body: RawByteString;
begin
  result := fBody;
end;

function THttpClientAbstract.Status: integer;
begin
  result := fStatus;
end;

function THttpClientAbstract.LastError: string;
begin
  result := fLastError;
end;

function THttpClientAbstract.LastServer: TUri;
begin
  result := fLastServer;
end;

function THttpClientAbstract.Headers: RawUtf8;
begin
  result := fHeaders;
end;

function THttpClientAbstract.Header(
  const Name: RawUtf8; out Value: RawUtf8): boolean;
begin
  result := GetHeader(fHeaders, Name, Value);
end;

function THttpClientAbstract.Header(
  const Name: RawUtf8; out Value: Int64): boolean;
begin
  result := GetHeader(fHeaders, Name, Value);
end;

function THttpClientAbstract.Tls: PNetTlsContext;
begin
  result := @fConnectOptions.TLS;
end;

function THttpClientAbstract.Request(const Uri, Method, Header: RawUtf8;
  const Data: RawByteString; const DataMimeType: RawUtf8;
  KeepAlive: cardinal): integer;
var
  u: TUri;
begin
  fUri := Uri;
  if u.From(Uri) then
    result := Request(u, Method, Header, Data, DataMimeType, KeepAlive)
  else
    result := HTTP_CLIENTERROR; // not 404 because no server was involved
  fStatus := result;
end;

function THttpClientAbstract.Connected(const Server: TUri): string;
begin
  try
    RawConnect(Server);
    result := ''; // success
  except
    on E: Exception do
    begin
      result := E.Message;
      Close;
    end;
  end;
end;


{ TSimpleHttpClient }

constructor TSimpleHttpClient.Create(aOnlyUseClientSocket: boolean);
begin
  fConnectOptions.InitDefault;
  {$ifdef USEHTTPREQUEST}
  fOnlyUseClientSocket := aOnlyUseClientSocket or
                          not MainHttpClass.IsAvailable;
  {$endif USEHTTPREQUEST}
  inherited Create;
end;

destructor TSimpleHttpClient.Destroy;
begin
  fConnectOptions.Clear;
  inherited Destroy;
end;

procedure TSimpleHttpClient.RawConnect(const Server: TUri);
begin
  fLastServer := Server;
  {$ifdef USEHTTPREQUEST}
  if (Server.Https or
      (fConnectOptions.Proxy <> '')) and
     not fOnlyUseClientSocket then
  begin
    if (fHttps = nil) or
       (fHttps.Server <> Server.Server) or
       (fHttps.Port <> Server.PortInt) then
    begin
      if Assigned(fOnLog) then
        fOnLog(sllDebug, 'RawConnect(%:%)', [Server.Server, Server.Port], self);
      Close; // need a new https connection
      fHttps := MainHttpClass.Create(Server, @fConnectOptions); // connect
    end;
  end
  else
  {$endif USEHTTPREQUEST}
  // if we reached here, plain http or fOnlyUseClientSocket or fHttps failed
  if (fHttp = nil) or
     (fHttp.Server <> Server.Server) or
     (fHttp.Port <> Server.Port) or
     not fHttp.SockConnected then
  begin
    if Assigned(fOnLog) then
      fOnLog(sllDebug, 'RawConnect(%:%)', [Server.Server, Server.Port], self);
    Close;
    fHttp := THttpClientSocket.OpenOptions(
      Server, fConnectOptions, fOnLog); // connect
    include(fHttp.Http.Options, hroHeadersUnfiltered); // least astonishment
  end;
end;

procedure TSimpleHttpClient.Close;
begin
  if fHttp <> nil then
    fConnectOptions := fHttp.fExtendedOptions; // for the next RawConnect()
  FreeAndNil(fHttp);
  {$ifdef USEHTTPREQUEST}
  if fHttps <> nil then
    fConnectOptions := fHttps.fExtendedOptions;
  FreeAndNil(fHttps);
  {$endif USEHTTPREQUEST}
end;

function TSimpleHttpClient.Options: PHttpRequestExtendedOptions;
begin
  {$ifdef USEHTTPREQUEST}
  if fHttps <> nil then
    result := @fHttps.fExtendedOptions
  else
  {$endif USEHTTPREQUEST}
  if fHttp <> nil then
    result := @fHttp.fExtendedOptions
  else
    result := @fConnectOptions; // used outside an actual connection
end;

function TSimpleHttpClient.Request(const Uri: TUri;
  const Method, Header: RawUtf8; const Data: RawByteString;
  const DataMimeType: RawUtf8; KeepAlive: cardinal): integer;
begin
  // reset status
  fLastError := '';
  fLastContext := '';
  fStatus := 0;
  // do the request
  result := 0;
  try
    RawConnect(Uri); // raise an exception on connection issue
    {$ifdef USEHTTPREQUEST}
    if fHttps <> nil then
      result := fHttps.Request(
        Uri.Address, Method, KeepAlive, Header, Data, DataMimeType, fHeaders, fBody)
    else
    {$endif USEHTTPREQUEST}
    if fHttp <> nil then // paranoid
    begin
      // if we reached here, plain http or fOnlyUseClientSocket or fHttps failed
      result := fHttp.Request(
        Uri.Address, Method, KeepAlive, Header, Data, DataMimeType);
      fBody := fHttp.Http.Content;
      fHeaders := fHttp.Http.Headers;
      fLastContext := fHttp.RequestContext;
    end;
    if KeepAlive = 0 then
      Close; // force HTTP/1.0 scheme
  except
    on E: Exception do
    begin
      FormatString('% % raised % [%] %',
        [Method, Uri.URI, E, E.Message, fLastContext], fLastError);
      Close; // keeping result = 0
    end;
  end;
  fStatus := result;
end;


{ ******************** TJsonClient JSON requests over HTTP }

function FindCustomEnum(const CustomText: array of RawUtf8;
  const Value: RawUtf8): integer;
begin
  if (Value <> '') and
     (high(CustomText) > 0) then
    // we can just ignore CustomText[0] which is supposed to be ''
    result := FindRawUtf8(@CustomText[1], Value, high(CustomText), {casesens=}true) + 1
  else
    result := 0;
end;

function DeepObjectEncode(Value: pointer; Info: PRttiInfo; const Prefix: RawUtf8): RawUtf8;
var
  json: RawUtf8;
begin
  FastAssignNew(result);
  if IsRecordDefaultOrVoid(Value, Info) then
    exit;
  SaveJson(Value^, Info, [twoForceJsonExtended, twoIgnoreDefaultInRecord], json);
  result := UrlEncodeJsonObjectBuffer('', pointer(json), [], {include?=}false,
    {deepObjectName=}Prefix);
end;


{ EJsonClient }

constructor EJsonClient.CreateResp(const Format: RawUtf8;
  const Args: array of const; const Resp: TJsonResponse);
begin
  CreateUtf8(Format, Args);
  fResponse := Resp;
end;


{ TJsonResponse }

procedure TJsonResponse.Init;
begin
  RecordZero(@self, TypeInfo(TJsonResponse));
end;

procedure TJsonResponse.InitFrom(const aMethod, aUrl: RawUtf8;
  const aClient: IHttpClient);
begin
  Url := aUrl;
  Method := aMethod;
  Status := aClient.Status;
  Headers := aClient.Headers;
  Content := aClient.Body;
end;

function TJsonResponse.Header(const Name: RawUtf8; out Value: RawUtf8): boolean;
begin
  result := GetHeader(Headers, Name, Value);
end;

function TJsonResponse.Header(const Name: RawUtf8; out Value: Int64): boolean;
begin
  result := GetHeader(Headers, Name, Value);
end;


{ TJsonClientAbstract }

function TJsonClientAbstract.CheckRequestError(const Response: TJsonResponse;
  const CustomError: TOnJsonClientError): boolean;
var
  err: ShortString;
begin
  result := (Response.Status <> 0) and
            not StatusCodeIsSuccess(Response.Status);
  if not result then
    exit;
  // HTTP error
  FormatShort('Request: % on % % - %', [StatusCodeToShort(Response.Status),
    Response.Method, Response.Url, ContentToShort(Response.Content)], err);
  if Assigned(fOnLog) then
    fOnLog(sllHTTP, '%', [err], self);
  if Assigned(CustomError) then
    CustomError(self, Response, err)
  else if Assigned(fOnError) then
    fOnError(self, Response, err)
  else if jcoHttpErrorRaise in fOptions then
    raise EJsonClient.CreateResp('%.%', [self, err], Response);
end;

function TJsonClientAbstract.GetOnError: TOnJsonClientError;
begin
  result := fOnError;
end;

procedure TJsonClientAbstract.SetOnError(const Event: TOnJsonClientError);
begin
  fOnError := Event;
end;

function TJsonClientAbstract.GetOnBefore: TOnJsonClientBefore;
begin
  result := fOnBefore;
end;

procedure TJsonClientAbstract.SetOnBefore(const Event: TOnJsonClientBefore);
begin
  fOnBefore := Event;
end;

function TJsonClientAbstract.GetOnAfter: TOnJsonClientAfter;
begin
  result := fOnAfter;
end;

procedure TJsonClientAbstract.SetOnAfter(const Event: TOnJsonClientAfter);
begin
  fOnAfter := Event;
end;

function TJsonClientAbstract.GetOptions: TJsonClientOptions;
begin
  result := fOptions;
end;

procedure TJsonClientAbstract.SetOptions(Value: TJsonClientOptions);
begin
  fOptions := Value;
end;

function TJsonClientAbstract.GetUrlEncoder: TUrlEncoder;
begin
  result := fUrlEncoder;
end;

procedure TJsonClientAbstract.SetUrlEncoder(Value: TUrlEncoder);
begin
  fUrlEncoder := Value;
end;

procedure TJsonClientAbstract.SetBearer(const Token: SpiUtf8);
var
  h: IHttpClient;
  o: PHttpRequestExtendedOptions;
begin
  h := Http;
  if not Assigned(h) then
    exit;
  o := h.Options;
  if not Assigned(o) then
    exit;
  o^.Auth.Scheme := wraBearer;
  if Token = '' then
    o^.Auth.Scheme := wraNone; // disable any previous token
  o^.Auth.Token := Token;
end;

const
  FMT_REQ: array[{full=}boolean] of PUtf8Char = (
    'Request % %', 'Request % % %');

procedure TJsonClientAbstract.RttiRequest(const Method, Action, Headers: RawUtf8;
  Payload, Res: pointer; PayloadInfo, ResInfo: PRttiInfo;
  const CustomError: TOnJsonClientError);
var
  r: TJsonResponse;
  b: RawUtf8;
  j: TRttiJson;
  u: PUtf8Char;
  two: TTextWriterOptions;
  err: ShortString;
begin
  if (Payload <> nil) and
     (PayloadInfo <> nil) then
  begin
    two := [];
    if jcoPayloadWithoutVoid in fOptions then
      include(two, twoIgnoreDefaultInRecord);
    if jcoPayloadDateTimeWithZ in fOptions then
      include(two, twoDateTimeWithZ);
    SaveJson(Payload^, PayloadInfo, two, b);
  end;
  if Assigned(fOnLog) then
    fOnLog(sllServiceCall,
      FMT_REQ[((jcoLogFullRequest in fOptions) or
               (length(b) < 1024))],
      [Method, Action, b], self);
  if Assigned(fOnBefore) then
    fOnBefore(self, Method, Action, b);
  j := nil;
  if Res <> nil then
    j := pointer(Rtti.RegisterType(ResInfo));
  if (j <> nil) and
     not (jcoResultNoClear in fOptions) then
    j.ValueFinalizeAndClear(Res); // void result before request or parsing
  try
    RawRequest(Method, Action, '', b, Headers, r); // blocking thread-safe request
  except
    on E: Exception do
    begin
      if Assigned(fOnLog) then
        fOnLog(sllFail, FMT_REQ[true], [Method, Action, E], self);
      if not (jcoHttpExceptionIntercept in fOptions) then
        raise; // propagate HTTP low-level exception
      r.Status := HTTP_CLIENTERROR; // 666 = fake error
      r.Content := ObjectToJsonDebug(E);
    end;
  end;
  if Assigned(fOnAfter) then
    fOnAfter(self, r);
  if CheckRequestError(r, CustomError) or // HTTP status error
     (j = nil) then                       // no JSON response to parse
    exit;
  u := pointer(r.Content); // parse in-place the returned body
  j.ValueLoadJson(Res, u, nil,
    JSONPARSER_DEFAULTORTOLERANTOPTIONS[jcoParseTolerant in fOptions],
    @JSON_[mFastFloat], nil, nil);
  if u <> nil then
    exit; // JSON parsing success
  FormatShort('Request: % % failure parsing %', [Method, r.Url, j.Name], err);
  if Assigned(fOnLog) then
    fOnLog(sllServiceReturn, '%', [err], self);
  if jcoParseErrorClear in fOptions then
    j.ValueFinalizeAndClear(Res);
  if jcoParseErrorRaise in fOptions then
    EJsonClient.RaiseUtf8('%.%', [self, err]);
end;

procedure TJsonClientAbstract.Request(const Method, Action: RawUtf8;
  const CustomError: TOnJsonClientError);
begin
  RttiRequest(Method, Action, {Headers=}'',
    nil, nil, nil, nil, CustomError); // nil = no RTTI
end;

procedure TJsonClientAbstract.Request(const Method, Action: RawUtf8;
  var Res; ResInfo: PRttiInfo; const CustomError: TOnJsonClientError);
begin
  RttiRequest(Method, Action, {Headers=}'',
    {Payload=}nil, @Res, {PayloadInfo=}nil, ResInfo, CustomError);
end;

procedure DoHeadersEncode(const NameValuePairs: array of const;
  var OutHeaders: RawUtf8);
var
  a: PtrInt;
  name, value: RawUtf8;
  p: PVarRec;
  tmp: TSynTempAdder;
begin
  {%H-}tmp.Init;
  p := @NameValuePairs[0];
  for a := 0 to high(NameValuePairs) shr 1 do
  begin
    VarRecToUtf8(p, name);
    inc(p);
    VarRecToUtf8(p, value);
    inc(p);
    if (name = '') or
       (value = '') then
      continue;
    // append name='X-MyHeader'/value='5' as 'X-MyHeader: 5'#13#10
    tmp.Add(name);
    if PosExChar(':', name) = 0 then // if name is e.g. 'Cookie: id='
      tmp.AddDirect(':', ' ');
    tmp.Add(value); // OpenAPI "simple" style is just a CSV
    tmp.AddDirect(#13, #10); // use CR+LF in HTTP headers
  end;
  if tmp.Size <> 0 then
    tmp.Done(OutHeaders);
end;

function HeadersEncode(const NameValuePairs: array of const): RawUtf8;
begin
  FastAssignNew(result);
  if (high(NameValuePairs) >= 0) and
     (high(NameValuePairs) and 1 = 1) then // n should be = 1,3,5,7,..
    DoHeadersEncode(NameValuePairs, result);
end;

procedure TJsonClientAbstract.Request(const Method, ActionFmt: RawUtf8;
  const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
  const CustomError: TOnJsonClientError);
begin
  RttiRequest(Method,
    UrlEncodeFull(ActionFmt, ActionArgs, QueryNameValueParams, fUrlEncoder),
    HeadersEncode(HeaderNameValueParams),
    nil, nil, nil, nil, CustomError);
end;

procedure TJsonClientAbstract.Request(const Method, ActionFmt: RawUtf8;
  const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
  var Res; ResInfo: PRttiInfo; const CustomError: TOnJsonClientError);
begin
  RttiRequest(Method,
    UrlEncodeFull(ActionFmt, ActionArgs, QueryNameValueParams, fUrlEncoder),
    HeadersEncode(HeaderNameValueParams),
    nil, @Res, nil, ResInfo, CustomError);
end;

procedure TJsonClientAbstract.Request(const Method, ActionFmt: RawUtf8;
  const ActionArgs, QueryNameValueParams, HeaderNameValueParams: array of const;
  const Payload; var Res; PayloadInfo, ResInfo: PRttiInfo;
  const CustomError: TOnJsonClientError);
begin
  RttiRequest(Method,
    UrlEncodeFull(ActionFmt, ActionArgs, QueryNameValueParams, fUrlEncoder),
    HeadersEncode(HeaderNameValueParams),
    @Payload, @Res, PayloadInfo, ResInfo, CustomError);
end;


{ TJsonClient }

constructor TJsonClient.Create(const aServerAddress, aBaseUri: RawUtf8;
  aKeepAlive: integer; aOnlyUseSocket: boolean);
begin
  inherited Create;
  if not fServerUri.From(aServerAddress) then
    EJsonClient.RaiseUtf8('Unexpected %.Create(%)', [self, aServerAddress]);
  fBaseUri := aBaseUri;
  if aBaseUri = '' then
    fBaseUri := fServerUri.Root;
  fBaseUri := IncludeTrailingUriDelimiter(fBaseUri);
  fKeepAlive := aKeepAlive;
  fHttp := TSimpleHttpClient.Create(aOnlyUseSocket);
  fDefaultHeaders := ('Accept: ' + JSON_CONTENT_TYPE);
  fOptions := [jcoParseTolerant, jcoHttpErrorRaise];
  fUrlEncoder := [ueEncodeNames, ueSkipVoidString];
end;

destructor TJsonClient.Destroy;
begin
  inherited Destroy;
end;

procedure TJsonClient.SetInHeaders;
begin
  fInHeaders := fDefaultHeaders;
  AppendLine(fInHeaders, ['Cookie: ', fCookies]);
end;

function TJsonClient.GetCookies: RawUtf8;
begin
  result := fCookies;
end;

procedure TJsonClient.SetCookies(const Value: RawUtf8);
begin
  fCookies := Value;
  SetInHeaders;
end;

procedure TJsonClient.SetDefaultHeaders(const Value: RawUtf8);
begin
  fDefaultHeaders := Value;
  SetInHeaders;
end;

function TJsonClient.GetDefaultHeaders: RawUtf8;
begin
  result := fDefaultHeaders;
end;

procedure TJsonClient.AddDefaultHeader(const Name, Value: RawUtf8);
begin
  AppendLine(fDefaultHeaders, [Name, ': ', Value]);
  SetInHeaders;
end;

function TJsonClient.HttpOptions: PHttpRequestExtendedOptions;
begin
  result := fHttp.Options;
end;

function TJsonClient.Http: IHttpClient;
begin
  result := fHttp;
end;

function TJsonClient.Connected: string;
begin
  fSafe.Lock;
  try
    result := fHttp.Connected(fServerUri);
  finally
    fSafe.UnLock;
  end;
end;

procedure TJsonClient.RawRequest(const Method, Action,
  InType, InBody, InHeaders: RawUtf8; var Response: TJsonResponse);
var
  a, t, b, h: RawUtf8;
begin
  // prepare input paramteters
  h := fInHeaders; // pre-computed from Cookies and DefaultHeaders properties
  if InHeaders <> '' then
    AppendLine(h, [InHeaders]);
  if InBody <> '' then
  begin
    b := InBody;
    t := InType;
    if t = '' then
      t := JSON_CONTENT_TYPE_VAR;
  end;
  a := Action;
  while (a <> '') and
        (a[1] = '/') do
    delete(a, 1, 1); // avoid dual 'base//action' URI
  Response.Init;
  Response.Method := Method;
  fSafe.Lock; // blocking thread-safe HTTP request
  try
    fServerUri.Address := Join([fBaseUri, a]);
    Response.Url := fServerUri.Root; // excluding ?parameters=...
    fHttp.Request(fServerUri, Method, h, b, t, fKeepAlive);
    Response.Status := fHttp.Status;
    Response.Content := fHttp.Body;
  finally
    fServerUri.Address := ''; // reset
    fSafe.UnLock;
  end;
end;


{ ************** Cached HTTP Connection to a Remote Server }

{ THttpRequestCached }

constructor THttpRequestCached.Create(const aUri: RawUtf8; aKeepAliveSeconds,
  aTimeOutSeconds: integer; const aToken: RawUtf8; aOnlyUseClientSocket: boolean);
begin
  inherited Create; // may have been overriden
  fKeepAlive := aKeepAliveSeconds * 1000;
  fOnlyUseClientSocket := aOnlyUseClientSocket;
  if aTimeOutSeconds > 0 then // 0 means no cache
    fCache := TSynDictionary.Create(TypeInfo(TRawUtf8DynArray),
      TypeInfo(THttpRequestCacheDynArray), true, aTimeOutSeconds);
  fClient := TSimpleHttpClient.Create(fOnlyUseClientSocket);
  if aUri <> '' then
    if not LoadFromUri(aUri, aToken) then
      ESynException.RaiseUtf8('%.Create: invalid aUri=%', [self, aUri]);
end;

procedure THttpRequestCached.Clear;
begin
  fClient.Close;
  if fCache <> nil then
    fCache.DeleteAll;
  fUri.Clear;
end;

destructor THttpRequestCached.Destroy;
begin
  fCache.Free;
  fClient.Free;
  inherited Destroy;
end;

function THttpRequestCached.Get(const aAddress: RawUtf8; aModified: PBoolean;
  aStatus: PInteger): RawByteString;
var
  cache: THttpRequestCache;
  headin: RawUtf8;
  status: integer;
  modified: boolean;
begin
  FastAssignNew(result);
  if (fCache <> nil) and
     fCache.FindAndCopy(aAddress, cache) then
    FormatUtf8('If-None-Match: %', [cache.Tag], headin);
  fUri.Address := aAddress;
  status := fClient.Request(fUri, 'GET', headin{%H-}, '', '', fKeepAlive);
  modified := true;
  case status of
    HTTP_SUCCESS:
      if (fCache <> nil) and
         FindNameValue(fClient.Headers, 'ETAG:', cache.Tag) and
         (cache.Tag <> '')  then
      begin
        cache.Content := result;
        fCache.AddOrUpdate(aAddress, cache);
      end;
    HTTP_NOTMODIFIED:
      begin
        result := cache.Content;
        modified := false;
      end;
  end;
  if aModified <> nil then
    aModified^ := modified;
  if aStatus <> nil then
    aStatus^ := status;
end;

function THttpRequestCached.LoadFromUri(const aUri, aToken: RawUtf8): boolean;
begin
  result := false;
  if (self = nil) or
     not fUri.From(aUri) then
    exit;
  Clear;
  if aToken <> '' then
    fClient.Options^.AuthorizeBearer(aToken);
  result := true;
end;

function THttpRequestCached.Flush(const aAddress: RawUtf8): boolean;
begin
  if fCache <> nil then
    result := fCache.Delete(aAddress) >= 0
  else
    result := true;
end;



function HttpGet(const aUri: RawUtf8; outHeaders: PRawUtf8;
  forceNotSocket: boolean; outStatus: PInteger; timeout: integer;
  forceSocket, ignoreTlsCertError: boolean): RawByteString;
begin
  result := HttpGet(aUri, '', outHeaders,
    forceNotSocket, outStatus, timeout, forceSocket, ignoreTlsCertError);
end;

function HttpGet(const aUri: RawUtf8; const inHeaders: RawUtf8;
  outHeaders: PRawUtf8; forceNotSocket: boolean; outStatus: PInteger;
  timeout: integer; forceSocket, ignoreTlsCertError: boolean): RawByteString;
var
  uri: TUri;
begin
  if uri.From(aUri) and // has a valid uri.Server field
     (uri.UriScheme in HTTP_SCHEME) then
    if (uri.Https or
        forceNotSocket) and
       not forceSocket then
      {$ifdef USEWININET}
      result := TWinHttp.Get(
        aUri, inHeaders, ignoreTlsCertError, outHeaders, outStatus, timeout)
      {$else}
      {$ifdef USELIBCURL}
      if TCurlHttp.IsAvailable then
        result := TCurlHttp.Get(
          aUri, inHeaders, ignoreTlsCertError, outHeaders, outStatus)
      else
      {$endif USELIBCURL}
      {$ifdef USEDELPHINETHTTP} // the socket layer has no TLS on those targets
      if uri.Https then
        result := TDelphiNetHttp.Get(
          aUri, inHeaders, ignoreTlsCertError, outHeaders, outStatus, timeout)
      else
      {$endif USEDELPHINETHTTP}
        // fallback to SChannel/OpenSSL if libcurl is not installed
        result := OpenHttpGet(uri.Server, uri.Port, uri.Address,
          inHeaders, outHeaders, uri.Layer, uri.Https, outStatus,
          timeout, ignoreTlsCertError)
      {$endif USEWININET}
    else
      result := OpenHttpGet(uri.Server, uri.Port, uri.Address,
        inHeaders, outHeaders, uri.Layer, uri.Https, outStatus,
        timeout, ignoreTlsCertError)
  else if uri.Scheme = '' then
    FastAssignNew(result) // a clearly invalid URI
  else // try custom RegisterNetClientProtocol()
    result := DoHttpGet(THttpClientSocket.OpenUri(uri, aUri, '', timeout, nil),
      uri.Address, inHeaders, outHeaders, outStatus);
  {$ifdef LINUX_RAWDEBUGVOIDHTTPGET}
  if result = '' then
    writeln('HttpGet returned VOID for ',uri.server,':',uri.Port,' ',uri.Address);
  {$endif LINUX_RAWDEBUGVOIDHTTPGET}
end;

function HttpGetWeak(const aUri: RawUtf8; const aLocalFile: TFileName;
  outStatus: PInteger): RawByteString;
var
  status: integer;
begin
  status := 0; // HttpGet() may not set it, e.g. on connection error
  if aLocalFile <> '' then // try from local cache
  begin
    result := StringFromFile(aLocalFile); // useful e.g. during regression tests
    if result <> '' then
    begin
      if outStatus <> nil then
        outStatus^ := HTTP_SUCCESS; // emulates proper download
      exit;
    end;
  end;
  result := HttpGet(aUri, {inhead=}'', {outhead=}nil, {notsock=}false,
    @status, {timeout=}0, {forcesocket=}false, {ignorecerterror=}true);
  if outStatus <> nil then
    outStatus^ := status;
  if (status = HTTP_SUCCESS) and
     (aLocalFile <> '') and
     (result <> '') then
    FileFromString(result, aLocalFile);
end;


{ ************** Send Email using the SMTP Protocol }

function TSmtpConnection.FromText(const aText: RawUtf8): boolean;
var
  u, h: RawUtf8;
begin
  if aText = SMTP_DEFAULT then
  begin
    result := false;
    exit;
  end;
  h := SplitRight(aText, '@', @u);
  if (u <> '') and
     not Split(u, ':', User, Pass) then
    User := u;
  if not Split(h, ':', Host, Port) then
  begin
    Host := h;
    Port := '25';
  end;
  if (Host <> '') and
     (Host[1] = '?') then
    Host := '';
  result := Host <> '';
end;

function SendEmail(const Server: TSmtpConnection;
  const From, CsvDest, Subject: RawUtf8; const Text: RawByteString;
  const Headers, TextCharSet: RawUtf8; Tls: TSmtpTls; TlsCtx: PNetTlsContext): boolean;
begin
  if Tls = stlsNone then // guess the TLS mode from the well-known port numbers
    if Server.Port = '465' then
      Tls := stlsImplicit
    else if Server.Port = '587' then
      Tls := stlsStartTls;
  result := SendEmail(
    Server.Host, From, CsvDest, Subject, Text, Headers,
    Server.User, Server.Pass, Server.Port, TextCharSet, Tls, TlsCtx);
end;

function SendEmail(const Server, From, CsvDest, Subject: RawUtf8;
  const Text: RawByteString; const Headers, User, Pass, Port, TextCharSet: RawUtf8;
  Tls: TSmtpTls; TlsCtx: PNetTlsContext): boolean;
var
  sock: TCrtSocket;

  // send the optional Command, read the whole (multi-line) answer, check the
  // reply code, raise ESendEmail on mismatch, and return the full answer text
  // - Command = '' is used to read the initial greeting or a previous send
  function Exec(const Command, Answer: RawUtf8): RawUtf8;
  var
    res: RawUtf8;
  begin
    if Command <> '' then
    begin
      sock.SockSend(Command);
      sock.SockSendFlush;
    end;
    result := '';
    repeat
      sock.SockRecvLn(res);
      Append(result, res, #13#10);
    until (Length(res) < 4) or
          (res[4] <> '-'); // '-' indicates there are other lines following
    if IdemPChar(pointer(res), pointer(Answer)) then
      exit;
    if res = '' then
      res := 'Undefined Error';
    ESendEmail.RaiseUtf8('Command failed for % at %:% [%]',
      [User, Server, Port, res]);
  end;

var
  P: PUtf8Char;
  rec, ToList, head, caps, subj, frm: RawUtf8;
begin
  result := false;
  P := pointer(CsvDest);
  if P = nil then
    exit;
  sock := SocketOpen(Server, Port, {tls=}Tls = stlsImplicit, TlsCtx, nil);
  if sock <> nil then
  try
    sock.CreateSockIn; // we need SockIn for buffered SockRecvLn() in Exec()
    Exec('', '220');
    // EHLO is always sent first: needed for STARTTLS and AUTH capabilities
    caps := Exec(Join(['EHLO ', Server]), '250');
    if Tls = stlsStartTls then
    begin
      // upgrade the plain connection to TLS via the STARTTLS command
      Exec('STARTTLS', '220');
      if TlsCtx <> nil then
        sock.TLS := TlsCtx^; // apply the caller TLS options before the handshake
      sock.DoTlsAfter(cstaConnect); // perform the TLS handshake on this socket
      caps := Exec(Join(['EHLO ',  Server]), '250'); // re-issue EHLO over TLS
    end;
    if (User <> '') and
       (Pass <> '') then
      if PosI('LOGIN', caps) <> 0 then
      begin
        Exec('AUTH LOGIN', '334');
        Exec(BinToBase64(User), '334');
        Exec(BinToBase64(Pass), '235');
      end
      else // AUTH PLAIN fallback: base64(#0 user #0 pass)
        Exec(Join(['AUTH PLAIN ', BinToBase64(Join([#0, User, #0, Pass]))]), '235');
    sock.SockSendLine(['MAIL FROM:<', From, '>']);
    sock.SockSendFlush;
    Exec('', '250');
    repeat
      GetNextItem(P, ',', rec);
      TrimSelf(rec);
      if rec = '' then
        continue;
      if PosExChar('<', rec) = 0 then
        rec := Join(['<', rec, '>']);
      Exec(Join(['RCPT TO:', rec]), '25');
      if {%H-}ToList = '' then
        Join([#13#10'To: ', rec], ToList)
      else
        Append(ToList, ', ', rec);
    until P = nil;
    Exec('DATA', '354');
    // merge the From/Subject parameters with any matching lines in Headers:
    // a non-empty parameter wins (its header duplicate is removed), an empty
    // parameter is filled from the corresponding header value
    head := trimU(Headers);
    subj := Subject;
    frm := From;
    if subj = '' then
      GetHeader(head, 'Subject', subj);
    if frm = '' then
      GetHeader(head, 'From', frm);
    head := DeleteHeader(head, 'Subject');
    head := DeleteHeader(head, 'From');
    sock.SockSendLine(['Subject: ', subj, (#13#10 +
                       'From: '), frm, ToList]);
    if (TextCharSet <> '') or
       (head = '') then
      sock.SockSend([
        'Content-Type: text/plain;charset=', TextCharSet, (#13#10 +
        'Content-Transfer-Encoding: 8bit')]);
    if head <> '' then
      sock.SockSendHeaders(head); // normalizing CRLF
    sock.SockSendCRLF;            // end of headers
    sock.SockSend(Text);
    Exec('.', '25');
    result := true; // the message is accepted once the final '.' returns 250
    try
      Exec('QUIT', '221'); // polite session close (best effort)
    except
      on Exception do
        ; // some servers close right after '.', so ignore any QUIT error
    end;
  finally
    sock.Free;
  end;
end;

function SendEmailSubject(const Text: string): RawUtf8;
begin
  StringToUtf8(Text, result{%H-});
  result := MimeHeaderEncode(result);
end;


{ ************** DNS Resolution Cache for mormot.net.sock NewSocket() }

{ TNewSocketAddressCache }

type
  /// thread-safe TSynDictionary-based cache of DNS names for NewSocket()
  TNewSocketAddressCache = class(TInterfacedObject, INewSocketAddressCache)
  protected
    fData: TSynDictionary; // RawUtf8/TNetAddr pairs
  public
    constructor Create(aTimeOutSeconds: integer);
    destructor Destroy; override;
    // INewSocketAddressCache methods
    function Search(const Host: RawUtf8; out NetAddr: TNetAddr): boolean;
    procedure Add(const Host: RawUtf8; const NetAddr: TNetAddr);
    procedure Force(const Host, IP: RawUtf8);
    procedure Flush(const Host: RawUtf8);
    procedure SetTimeOut(aSeconds: integer);
  end;

constructor TNewSocketAddressCache.Create(aTimeOutSeconds: integer);
begin
  fData := TSynDictionary.Create(
    TypeInfo(TRawUtf8DynArray), TypeInfo(TNetAddrDynArray),
    {caseinsens=}true, aTimeOutSeconds);
end;

destructor TNewSocketAddressCache.Destroy;
begin
  fData.Free;
  inherited Destroy;
end;

function TNewSocketAddressCache.Search(const Host: RawUtf8;
  out NetAddr: TNetAddr): boolean;
begin
  result := IsHostName(pointer(Host)) and
            fData.FindAndCopy(Host, NetAddr);
end;

procedure TNewSocketAddressCache.Add(const Host: RawUtf8;
  const NetAddr: TNetAddr);
begin
  if not IsHostName(pointer(Host)) then
    exit;
  fData.DeleteDeprecated;   // flush cache only when we may need some new space
  fData.Add(Host, NetAddr); // do nothing if already added in another thread
end;

procedure TNewSocketAddressCache.Force(const Host, IP: RawUtf8);
var
  addr: TNetAddr;
begin
  if not IsHostName(pointer(Host)) or
     not NetIsIP4(pointer(IP)) or
     not addr.SetFromIP4(IP, true) then
    exit;
  fData.DeleteDeprecated;   // flush cache only when we may need some new space
  fData.AddOrUpdate(Host, addr); // force change
end;

procedure TNewSocketAddressCache.Flush(const Host: RawUtf8);
begin
  if IsHostName(pointer(Host)) then
    fData.Delete(Host);
end;

procedure TNewSocketAddressCache.SetTimeOut(aSeconds: integer);
begin
  fData.TimeOutSeconds := aSeconds; // warning: will clear the cache
end;


var
  __RemoteResource: function(const Uri: RawUtf8; var Res: RawByteString): boolean;

function _CryptRemoteResource(const Uri: RawUtf8; var Res: RawByteString): boolean;
var
  status: integer;
begin
  if IsHttp(Uri) then
  begin
    Res := HttpGet(Uri, {inhead=}'', {outhead=}nil, {notsock=}false,
      @status, {timeout=}0, {forcesocket=}false, {ignorecerterror=}true);
    result := StatusCodeIsSuccess(status);
  end
  else
    result := Assigned(__RemoteResource) and
              __RemoteResource(Uri, Res); // try next protocol
end;


procedure InitializeUnit;
begin
  NewSocketAddressCache := TNewSocketAddressCache.Create(600); // 10 min timeout
  NetClientProtocols := TSynDictionary.Create(TypeInfo(TRawUtf8DynArray),
    TypeInfo(TMethodDynArray), {caseinsensitive=}true);
  RegisterNetClientProtocol('file', TNetClientProtocolFile.Create.OnRequest);
  __RemoteResource := CryptRemoteResource; // cascaded calls
  CryptRemoteResource := _CryptRemoteResource;
end;

procedure FinalizeUnit;
var
  i: integer;
  m: PMethod;
begin
  NewSocketAddressCache := nil;
  m := NetClientProtocols.Values.Value^;
  for i := 1 to NetClientProtocols.Values.Count do
  begin
    TObject(m^.Data).Free; // was owned by this unit
    inc(m);
  end;
  NetClientProtocols.Free;
end;


initialization
  InitializeUnit;

finalization
  FinalizeUnit;

end.


