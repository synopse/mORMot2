/// HTTP Server With Proxy and Cache
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.net.proxy;

{
  *****************************************************************************

   HTTP Server With Proxy and Cache
   - FastCGI Asynchronous Client Connections
   - High Level Web Server Definitions
   - THttpProxyServer HTTP Server With Proxy and Cache

  *****************************************************************************

}

interface

{$I ..\mormot.defines.inc}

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
  mormot.core.fmt,
  mormot.core.variants,
  mormot.core.zip,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.net.sock,
  mormot.net.http,
  mormot.net.client,
  mormot.net.server,
  mormot.net.async;


{ ******************** FastCGI Asynchronous Client Connections }

const
  /// the only FastCGI protocol version, as stored in TFastCgiHeader.Version
  FCGI_VERSION_1 = 1;
  /// the maximum content length of a single FastCGI record
  FCGI_MAXCONTENT = 65535;

type
  /// the FastCGI record types, as stored in TFastCgiHeader.RecType
  TFastCgiRecordType = (
    frtNone,
    frtBeginRequest,
    frtAbortRequest,
    frtEndRequest,
    frtParams,
    frtStdIn,
    frtStdOut,
    frtStdErr,
    frtData,
    frtGetValues,
    frtGetValuesResult,
    frtUnknownType);

  /// the 8 bytes header of each FastCGI record
  // - RequestID and ContentLen are stored in network (big-endian) order
  TFastCgiHeader = packed record
    Version: byte;
    RecType: TFastCgiRecordType;
    RequestID: word;
    ContentLen: word;
    PaddingLen: byte;
    Reserved: byte;
  end;
  PFastCgiHeader = ^TFastCgiHeader;

  /// decode the FastCGI records sent back by a responder application
  {$ifdef USERECORDWITHMETHODS}
  TFastCgiResponse = record
  {$else}
  TFastCgiResponse = object
  {$endif USERECORDWITHMETHODS}
  public
    /// the frtStdOut content received so far, i.e. CGI headers and body
    // - is appended by each record, as THttpRequestContext does for chunks,
    // then FastCgiParseOutput() makes it the HTTP response body with no copy
    Output: RawByteString;
    /// the frtStdErr content received so far
    Error: RawUtf8;
    /// the application exit code, as received with frtEndRequest
    AppStatus: cardinal;
    /// the protocol status, as received with frtEndRequest
    // - 0 means FCGI_REQUEST_COMPLETE
    ProtocolStatus: byte;
    /// true once frtEndRequest has been received
    Done: boolean;
    /// reset all fields, before a new request
    procedure Init;
    /// decode some received data
    // - returns the number of bytes consumed, as whole records only: the
    // caller should keep any remaining bytes for the next call
    // - returns -1 on protocol error
    function Parse(P: PAnsiChar; Len: PtrInt): PtrInt;
  end;

/// append one name/value pair to a FastCGI frtParams content
procedure FastCgiAppendParam(var Dest: TSynTempAdder;
  Name: PUtf8Char; NameLen: PtrInt; Value: PUtf8Char; ValueLen: PtrInt); overload;

/// append one name/value pair to a FastCGI frtParams content
procedure FastCgiAppendParam(var Dest: TSynTempAdder;
  const Name, Value: RawUtf8); overload;

/// append a whole FastCGI stream, i.e. frtParams or frtStdIn
// - the content is split into records of FCGI_MAXCONTENT bytes at most,
// and is always followed by the void record which ends the stream
procedure FastCgiAppendStream(var Dest: TSynTempAdder;
  RecType: TFastCgiRecordType; Content: PAnsiChar; ContentLen: PtrInt);

/// append a whole FastCGI responder request
// - as frtBeginRequest, then the frtParams and frtStdIn streams
// - with RequestID = 1 and no FCGI_KEEP_CONN flag, i.e. the application
// should close the connection once it has sent its response
procedure FastCgiAppendRequest(var Dest: TSynTempAdder;
  Params: PAnsiChar; ParamsLen: PtrInt; const Body: RawByteString);

/// append the CGI/1.1 variables of a HTTP request to a FastCGI frtParams content
// - Path/PathLen is the URI path below the UriPrefix route, with no ?query
// - the script is located as the Path up to its first segment with a dot -
// or ending with ScriptExt, e.g. '.php', if supplied - then set as
// SCRIPT_NAME below UriPrefix and as SCRIPT_FILENAME below Root: any
// following segment is the PATH_INFO
// - returns false if Path has no script, or is unsafe, i.e. is absolute or
// contains a '..' segment, a ':' or a '\'
// - with Wsgi=true, SCRIPT_NAME is UriPrefix and PATH_INFO is the
// decoded path under that prefix; no physical script is required
// - a "Proxy:" header is never transmitted as HTTP_PROXY, and any header
// with an underscore in its name is ignored
function FastCgiAppendParams(var Dest: TSynTempAdder;
  Ctxt: THttpServerRequestAbstract; const Root, UriPrefix, ServerPort: RawUtf8;
  Path: PUtf8Char; PathLen: PtrInt; Wsgi: boolean = false;
  const ScriptExt: RawUtf8 = ''): boolean;

/// parse the CGI headers of a FastCGI frtStdOut content
// - header lines could end with LF or CRLF
// - Status is set from any "Status:" header, or as 302 with a "Location:"
// header, or as 200
// - "Content-Type:" is returned as ContentType, "Content-Length:" is ignored,
// and all other headers are returned CRLF separated as Headers
// - on success, the headers are removed from Output, which becomes the body
// - returns false if the headers are not terminated by a void line, or if
// a header line is invalid or declares an unsupported transfer-coding
// - hop-by-hop response fields and fields named by Connection are removed
function FastCgiParseOutput(var Output: RawByteString; out Status: integer;
  var ContentType, Headers: RawUtf8): boolean;

type
  TFastCgiAsyncConnections = class;

  /// one asynchronous connection to a FastCGI responder application
  // - handles a single request, then is closed by the application
  // - is owned and processed by the threads of the HTTP server itself
  TFastCgiAsyncConnection = class(TAsyncConnection)
  protected
    fClient: TFastCgiAsyncConnections;
    fHttpHandle: PtrUInt; // = TConnectionAsyncHandle = 0 once answered
    fStartThread: TThreadID; // <> 0 while TFastCgiAsyncConnections.Send() runs
    fLastRead: cardinal; // 32-bit GetTickCount64 of the last application data
    fResponse: TFastCgiResponse;
    function OnFirstRead(aOwner: TPollAsyncSockets): boolean; override;
    function OnRead: TPollAsyncSocketOnReadWrite; override;
    procedure OnAfterWriteSubscribe; override;
    procedure OnClose; override;
    procedure HttpResponse(Status: integer);
  end;

  /// the requests to a FastCGI responder application, e.g. php-fpm
  // - each HTTP request has its own connection, which shares the threads and
  // the I/O events of the THttpAsyncServer, and is answered via its
  // AsyncResponse() method
  TFastCgiAsyncConnections = class(TSynPersistent)
  protected
    fHttpServer: THttpAsyncServer;
    fLog: TSynLogClass;
    fAddrRes: TNetResult;
    fLayer: TNetLayer;
    fTerminated: boolean;
    fTimeoutSec: integer;
    fServer, fPort: RawUtf8;
    fSafe: TLightLock; // protect fPending[]
    fPendingCount: integer;
    fPending: TConnectionAsyncHandleDynArray; // to check for timeouts
    fAddr: TNetAddr;
    procedure DoLog(Level: TSynLogLevel; Fmt: PUtf8Char;
      const Args: array of const; Instance: TObject);
  public
    /// initialize the access to a FastCGI application
    // - aUri is e.g. 'fcgi://127.0.0.1:9000' or 'fcgi://unix:/run/php-fpm.sock:'
    // - aTimeoutSec is how long an application may take with no data sent back
    constructor Create(aHttpServer: THttpAsyncServer; const aUri: TUri;
      aTimeoutSec: integer; aLog: TSynLogClass); reintroduce;
    /// connect to the application, then asynchronously send a request
    // - the response will be sent back to aHttpHandle via AsyncResponse()
    // - returns false if the connection could not be started: the caller
    // should then answer to the HTTP client by itself
    function Send(aHttpHandle: TConnectionAsyncHandle;
      aRequest: pointer; aRequestLen: PtrInt): boolean;
    /// should be called every second, e.g. from the HTTP server idle process
    // - answer 504 for the applications which sent no data in time
    procedure Idle(NowTix: Int64);
    /// no response will be sent any more to the HTTP server
    procedure Shutdown;
    /// true after Shutdown
    property Terminated: boolean
      read fTerminated;
  end;

/// forward a buffered HTTP request from an existing THttpAsyncServer handler
// - return this status from OnRequest; Upstream is the complete routed URI
// - hsoHeadersUnfiltered allows forwarding end-to-end request fields; otherwise
// only explicit UpstreamHeaders are sent. Non-empty UpstreamHeaders override them
// - uses the server's existing I/O threads and replies through Ctxt.AsyncHandle
// - MaxBytes bounds each buffered body; stream uploads and upgrades are unsupported
function HttpAsyncProxyRequest(Ctxt: THttpServerRequest; var Upstream: TUri;
  const UpstreamHeaders: RawUtf8 = ''; MaxBytes: integer = 8 shl 20): cardinal;


{ ******************** High Level Web Server Definitions }

type
  /// most used tuning options for a modern and safe HTTP/HTTPS Server
  // - over the years, a lot of expectations where added to the basic behavior
  // of a HTTP server, e.g. for better security or interoperability: we define
  // a set of well-known behaviors
  // - flags used e.g. by TWebServerLocal, or mORMot 2 Boilerplate project
  TWebServerBehavior = (

    /// Allow cross-origin requests
    // - see https://enable-cors.org https://www.w3.org/TR/cors
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Access_control_CORS
    // - Warning: Do not use this without understanding the consequences.
    // This will permit access from any other website.
    // Instead of using this file, consider using a specific rule such as
    // allowing access based on (sub)domain: "subdomain.example.com"
    wsbAllowCrossOrigin,

    /// Send the CORS header for images when browsers request it
    // - see
    // https://developer.mozilla.org/en-US/docs/Web/HTML/CORS_enabled_image
    // https://blog.chromium.org/2011/07/using-cross-domain-images-in-webgl-and.html
    // - use TWebServerLocal.FileTypesImage to specify the actual file types
    wsbAllowCrossOriginImages,

    /// Allow cross-origin access to web fonts
    // - see https://developers.google.com/fonts/docs/troubleshooting
    // - use TWebServerLocal.FileTypesFont to specify file types
    wsbAllowCrossOriginFonts,

    /// Allow cross-origin access to the timing information for all resources
    // - If a resource isn't served with a 'Timing-Allow-Origin' header that would
    // allow its timing information to be shared with the document, some of the
    // attributes of the 'PerformanceResourceTiming' object will be set to zero.
    // - see https://www.w3.org/TR/resource-timing/
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Timing-Allow-Origin
    // https://www.stevesouders.com/blog/2014/08/21/resource-timing-practical-tips/
    wsbAllowCrossOriginTiming,

    /// Set content for HTTP 400 "Bad Request" response code equals to '/404'
    wsbDelegateBadRequestTo404,

    /// Set content for HTTP 401 "Unauthorized" response code equals to '/404'
    wsbDelegateUnauthorizedTo404,

    /// Set content for HTTP 403 "Forbidden" response code equals to '/404'
    wsbDelegateForbiddenTo404,

    /// Set content for HTTP 404 "Not Found" response code equals to '/404'
    wsbDelegateNotFoundTo404,

    /// Set content for HTTP 405 "Not Allowed" response code equals to '/404'
    wsbDelegateNotAllowedTo404,

    /// Set content for HTTP 406 "Not Acceptable" response code equals to '/404'
    wsbDelegateNotAcceptableTo404,

    /// Set Internet Explorer XUA Document mode
    // - Force Internet Explorer 8/9/10 to render pages in the highest mode
    // available in various cases when it may not.
    // - Warning: since Internet Explorer 11, document modes are deprecated.
    // If your business still relies on older web apps and services that were
    // designed for older versions of Internet Explorer, you might want to
    // consider enabling 'Enterprise Mode' throughout your company.
    // - see https://hsivonen.fi/doctype/#ie8
    // https://msdn.microsoft.com/en-us/library/ie/bg182625.aspx#docmode
    // https://blogs.msdn.microsoft.com/ie/2014/04/02/stay-up-to-date-with-enterprise-mode-for-internet-explorer-11/
    // https://msdn.microsoft.com/en-us/library/ff955275.aspx
    wsbSetXuaCompatible,

    // Serve resources with the proper media types (f.k.a. MIME types)
    // - use TWebServerGlobal.ForceMimeTypes/ForceMimeTypesExt to set the MIME types
    // - see http://www.iana.org/assignments/media-types
    // https://svn.apache.org/repos/asf/httpd/httpd/trunk/docs/conf/mime.types
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Basics_of_HTTP/MIME_types
    wsbForceMimeType,

    // Serve all resources labeled as 'text/html' or 'text/plain'
    // with the media type 'charset' parameter set to 'UTF-8'
    wsbForceTextUtf8Charset,

    /// Serve the specified file types with the media type 'charset' parameter
    // set to 'UTF-8'
    // - use TWebServerLocal.FileTypesRequiredCharSet to setup file types
    wsbForceUtf8Charset,

    /// Redirect from 'http://' to the 'https://' version of the URL
    wsbForceHttps,

    /// Forcing 'https://' in the context of Let's Encrypt (ACME)
    // - If you're using cPanel AutoSSL or the Let's Encrypt webroot method it
    // will fail to validate the certificate if validation requests are
    // redirected to HTTPS. Turn on the condition(s) you need.
    // - see https://www.iana.org/assignments/well-known-uris/well-known-uris.xhtml
    //  https://tools.ietf.org/html/draft-ietf-acme-acme-12
    // $ /.well-known/acme-challenge/
    // $ /.well-known/cpanel-dcv/[\w-]+$
    // $ /.well-known/pki-validation/[A-F0-9]{32}\.txt(?:\ Comodo\ DCV)?$
    // - The next simplified patterns are used:
    // $ /.well-known/acme-challenge/*
    // $ /.well-known/cpanel-dcv/*
    // $ /.well-known/pki-validation/*
    wsbForceHttpsExceptLetsEncrypt,

    /// Protect website against clickjacking
    // - The example below sends the 'X-Frame-Options' response header with the
    // value 'DENY', informing browsers not to display the content of the web
    // page in any frame.
    // - This might not be the best setting for everyone. You should read about
    // the other two possible values the 'X-Frame-Options' header field can
    // have: 'SAMEORIGIN' and 'ALLOW-FROM'.
    // https://tools.ietf.org/html/rfc7034#section-2.1.
    // - Keep in mind that while you could send the 'X-Frame-Options' header for
    // all of your website's pages, this has the potential downside that it
    // forbids even non-malicious framing of your content (e.g.: when users
    // visit your website using a Google Image Search results page).
    // - Nonetheless, you should ensure that you send the 'X-Frame-Options' header
    // for all pages that allow a user to make a state-changing operation
    // (e.g: pages that contain one-click purchase links, checkout or
    // bank-transfer confirmation pages, pages that make permanent configuration
    // changes, etc.).
    // - Sending the 'X-Frame-Options' header can also protect your website
    // against more than just clickjacking attacks.
    // - see https://cure53.de/xfo-clickjacking.pdf.
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/X-Frame-Options
    // https://tools.ietf.org/html/rfc7034
    // https://blogs.msdn.microsoft.com/ieinternals/2010/03/30/combating-clickjacking-with-x-frame-options/
    // https://www.owasp.org/index.php/Clickjacking
    wsbSetXFrameOptions,

    /// Block access to all hidden files and directories except for the
    // visible content from within the '/.well-known/' hidden directory
    // - These types of files usually contain user preferences or the preserved
    // state of a utility, and can include rather private places like, for
    // example, the '.git' or '.svn' directories.
    // - The '/.well-known/' directory represents the standard (RFC 5785) path
    // prefix for "well-known locations" (e.g.: '/.well-known/manifest.json',
    // '/.well-known/keybase.txt'), and therefore, access to its visible content
    // should not be blocked.
    // - see https://www.mnot.net/blog/2010/04/07/well-known
    // https://tools.ietf.org/html/rfc5785
    wsbDelegateHidden,

    /// Block access to files that can expose sensitive information
    // - By default, block access to backup and source files that may be left by
    // some text editors and can pose a security risk when anyone has access to
    // them. see https://feross.org/cmsploit/
    //  - Use TWebServerLocal.FileTypesBlocked to specify file types
    // that might end up on your production server and can expose sensitive
    // information about your website. These files may include:
    // configuration files, files that contain metadata about the project
    // (e.g.: project dependencies, build scripts, etc.).
    // - use TWebServerLocal.FileTypesBlocked to specify file types
    // - this option also blocks any URL paths ended with '~' or '#'
    wsbDelegateBlocked,

    /// Prevent some browsers from MIME-sniffing the response
    // - This reduces exposure to drive-by download attacks and cross-origin data
    // leaks, and should be left uncommented, especially if the server is
    // serving user-uploaded content or content that could potentially be
    // treated as executable by the browser.
    // - see https://mimesniff.spec.whatwg.org/
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/X-Content-Type-Options
    // https://blogs.msdn.microsoft.com/ie/2008/07/02/ie8-security-part-v-comprehensive-protection/
    wsbPreventMimeSniffing,

    /// Protect website reflected Cross-Site Scripting (XSS) attacks
    // - Try to re-enable the cross-site scripting (XSS) filter built into
    // most web browsers.
    // - The filter is usually enabled by default, but in some cases, it may
    // be disabled by the user. However, in Internet Explorer, for example,
    // it can be re-enabled just by sending the  'X-XSS-Protection' header
    // with the value of '1'.
    // - Prevent web browsers from rendering the web page if a potential
    // reflected (a.k.a non-persistent) XSS attack is detected by the filter.
    // - By default, if the filter is enabled and browsers detect a reflected
    // XSS attack, they will attempt to block the attack by making the
    // smallest possible modifications to the returned web page.
    // - Unfortunately, in some browsers (e.g.: Internet Explorer), this
    // default behavior may allow the XSS filter to be exploited. Therefore,
    // it's better to inform browsers to prevent the rendering of the page
    // altogether, instead of attempting to modify it.
    // - warning: Do not rely on the XSS filter to prevent XSS attacks! Ensure that you
    // are taking all possible measures to prevent XSS attacks, the most
    // obvious being: validating and sanitizing your website's inputs.
    // - see https://hackademix.net/2009/11/21/ies-xss-filter-creates-xss-vulnerabilities
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/X-XSS-Protection
    // https://blogs.msdn.microsoft.com/ie/2008/07/02/ie8-security-part-iv-the-xss-filter/
    // https://blogs.msdn.microsoft.com/ieinternals/2011/01/31/controlling-the-xss-filter/
    // https://www.owasp.org/index.php/Cross-site_Scripting_%28XSS%29
    // - use TWebServerLocal.FileTypesAsset to exclude some file types
    wsbEnableXssFilter,

    /// Set a strict Referrer Policy to mitigate information leakage.
    // - The 'Referrer-Policy' header is included in responses for resources
    // that are able to request (or navigate to) other resources.
    // - This includes the commonly used resource types:
    // HTML, CSS, XML/SVG, PDF documents, scripts and workers.
    // - To prevent referrer leakage entirely, specify the 'no-referrer' value
    // instead. Note that the effect could impact analytics metrics negatively.
    // - // To check your Referrer Policy, you can use an online service, such as:
    // https://securityheaders.com/
    // https://observatory.mozilla.org/
    // https://scotthelme.co.uk/a-new-security-header-referrer-policy/
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Referrer-Policy
    // - use TWebServerLocal.ReferrerPolicy and
    // TWebServerLocal.ReferrerPolicyContentTypes properties
    wsbEnableReferrerPolicy,

    /// Prevent the HTTP Server from responding to 'TRACE' HTTP requests
    // - The TRACE method, while seemingly harmless, can be successfully leveraged
    // in some scenarios to steal legitimate users' credentials.
    // - Modern browsers now prevent TRACE requests being made via JavaScript,
    // however, other ways of sending TRACE requests with browsers have been
    // discovered, such as using Java.
    // - see https://tools.ietf.org/html/rfc7231#section-4.3.8
    // https://www.owasp.org/index.php/Cross_Site_Tracing
    // https://www.owasp.org/index.php/Test_HTTP_Methods_(OTG-CONFIG-006)
    // https://httpd.apache.org/docs/current/mod/core.html#traceenable
    wsbDisableTraceMethod,

    /// Remove the 'X-Powered-By' response header that:
    // - is set by some frameworks and server-side languages (e.g.: ASP.NET, PHP),
    // and its value contains information about them (e.g.: their name, version
    // number)
    // - doesn't provide any value to users, contributes to header bloat, and in
    // some cases, the information it provides can expose vulnerabilities
    // - If you can, you should disable the 'X-Powered-By' header from the
    //     language/framework level (e.g.: for PHP, you can do that by setting
    //     'expose_php = off' in 'php.ini').
    // - see https://php.net/manual/en/ini.core.php#ini.expose-php
    wsbDeleteXPoweredBy,

    /// Force compression for mangled 'Accept-Encoding' request headers
    // - see https://calendar.perfplanet.com/2010/pushing-beyond-gzipping
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Accept-Encoding
    // - use TWebServerLocal.MangledEncodingHeaders and
    // TWebServerLocal.MangledEncodingHeaderValues properties
    wsbFixMangledAcceptEncoding,

    /// Map the specified filename extensions to the GZip encoding type
    // - to let the HTTP Server serve the file types with the appropriate
    // 'Content-Encoding' response header (do note that this will NOT make
    // HTTP Server compress them!).
    // - If these files types would be served without an appropriate
    // 'Content-Encoding' response header, client applications (e.g.: browsers)
    // wouldn't know that they first need to uncompress the response, and thus,
    // wouldn't be able to understand the content.
    // - see https://httpd.apache.org/docs/current/mod/mod_mime.html#addencoding
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Content-Encoding
    // - use TWebServerLocal.FileTypesForceGZipHeader to setup file types
    wsbForceGZipHeader,

    /// Allow static assets to be cached by proxy servers
    wsbSetCachePublic,

    /// Allow static assets to be cached only by browser,
    // but not by intermediate proxy servers
    wsbSetCachePrivate,

    /// disable Content transformation
    // - Prevent intermediate caches or proxies (such as those used by mobile
    // network providers) and browsers data-saving features from modifying
    // the website's content using the 'cache-control: no-transform' directive.
    // - see https://tools.ietf.org/html/rfc7234#section-5.2.2.4
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Cache-Control
    // - warning: Carefully consider the impact on your visitors before disabling
    // content transformation. These transformations are performed to
    // improve the experience for data- and cost-constrained users
    // (e.g. users on a 2G connection).
    // - You can test the effects of content transformation applied by
    // Google's Lite Mode by visiting:
    // https://googleweblight.com/i?u=https://www.example.com
    // https://support.google.com/webmasters/answer/6211428
    // https://developers.google.com/speed/pagespeed/module/configuration#notransform
    wsbSetCacheNoTransform,

    /// Allow static assets to be validated with server before return cached copy
    wsbSetCacheNoCache,

    /// Allow static assets not to be cached
    wsbSetCacheNoStore,

    /// Allow static assets to be cached strictly following the server rules
    wsbSetCacheMustRevalidate,

    /// Add 'max-age' value based on content-type/expires mapping
    // - i.e. serve resources with a far-future expiration date.
    // - warning: If you don't control versioning with filename-based cache
    // busting, you should consider lowering the cache times to something like
    // one week.
    // - see https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Expires
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Cache-Control
    // - use TWebServerLocal.Expires options to control expirations
    wsbSetCacheMaxAge,

    /// Use ETag / If-None-Match caching
    // - see https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/ETag
    // https://developer.yahoo.com/performance/rules.html#etags
    // https://tools.ietf.org/html/rfc7232#section-2.3
    wsbEnableCacheByETag,

    /// Use Last-Modified/If-Modified-Since caching
    // - see https://developer.yahoo.com/performance/rules.html#etags
    // https://tools.ietf.org/html/rfc7232#section-2.3
    wsbEnableCacheByLastModified,

    /// Serve resources with a far-future expiration date
    // - If you don't control versioning with filename-based cache busting, you
    // should consider lowering the cache times to something like one week.
    // - see https://httpd.apache.org/docs/current/mod/mod_expires.html
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Cache-Control
    // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Expires
    // - use TWebServerLocal.Expires property
    wsbSetExpires,

    /// Enables filename-based cache busting
    // - i.e. removes all query path of the URL '/style.css?v231' to '/style.css'
    wsbEnableCacheBusting,

    /// Filename-based cache busting
    // - i.e. removes infix query path of the URL '/style.123456.css' to '/style.css'
    // - if you're not using a build process to manage your filename version
    // revving, you might want to consider enabling the following directives.
    // - to understand why this is important and even a better solution than
    // using something like '*.css?v231', please see:
    // https://www.stevesouders.com/blog/2008/08/23/revving-filenames-dont-use-querystring/
    wsbEnableCacheBustingBeforeExt,

    /// Remove 'Server-InternalState' HTTP header
    wsbDeleteServerInternalState,

    // Delete content generation for '' and '/' URLs to '/index.html'
    wsbDelegateRootToIndex,

    /// Instead of index.html rendering the inherited "/Default" URL will be called
    // - allows to inject custom IMVCApplication.Default() interface method
    wsbDelegateIndexToInheritedDefault,

    /// Instead of 404.html rendering the inherited "/404" URL will be called
    // - allows to inject custom IMVCApplication._404() interface method
    wsbDelegate404ToInherited_404,

    /// Add 'Vary: Accept-Encoding' header for assets with GZip/Brotli encoding
    wsbVaryAcceptEncoding
  );

  /// set of tuning options for a modern and safe HTTP/HTTPS Web Server
  // - flags used e.g. by TWebServerLocal, or the mORMot 2 Boilerplate project
  TWebServerBehaviors = set of TWebServerBehavior;

  /// Suppressing or forcing the 'www.' host prefix at the beginning of URLs
  // - The same content should never be available under two different URLs,
  // especially not with and without 'www.' at the beginning.
  // This can cause SEO problems (duplicate content), and therefore, you should
  // choose one of the alternatives and redirect the other one.
  // - The rule assumes by default that both HTTP and HTTPS environments are
  // available for redirection. If your SSL certificate could not handle one
  // of the domains used during redirection, you should turn the condition on.
  // - wsrOff: won't suppress or force 'www.' at the beginning of URLs
  // - wsrSuppress: suppress the 'www.' at the beginning of URLs,
  // redirecting e.g. www.example.com into example.com
  // - wsrForce: forces the 'www.' at the beginning of URLs,
  // redirecting e.g. example.com into www.example.com
  // - Be aware that wsrForce might not be a good idea if you use "real"
  // subdomains for certain parts of your website
  TWebServerRewrite = (
    wsrOff,
    wsrSuppress,
    wsrForce);

  /// how to implement HTTP Strict Transport Security (HSTS) redirection
  // - If a user types 'example.com' in their browser, even if the server redirects
  // them to the secure version of the website, that still leaves a window of
  // opportunity (the initial HTTP connection) for an attacker to downgrade or
  // redirect the request.
  // - The HSTS header ensures that a browser only connects to your server
  // via HTTPS, regardless of what the users type in the browser's address bar.
  // - Be aware that Strict Transport Security is not revokable and you must
  // ensure being able to serve the site over HTTPS for the duration you've
  // specified in the 'max-age' directive. When you don't have a valid TLS
  // connection anymore (e.g. due to an expired TLS certificate) your visitors
  // will see a nasty error message even when attempting to connect over HTTP.
  // - wshOff: do not provide any HSTS header
  // - wshOn: add regular 'max-age=31536000' HSTS header value
  // - wshIncludeSubDomains: add 'max-age=31536000; includeSubDomains' HSTS header
  // - wshIncludeSubDomainsPreload: add
  // 'max-age=31536000; includeSubDomains; preload' HSTS header
  // - see https://tools.ietf.org/html/rfc6797#section-6.1
  // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Strict-Transport-Security
  // https://www.html5rocks.com/en/tutorials/security/transport-layer-security/
  // https://blogs.msdn.microsoft.com/ieinternals/2014/08/18/strict-transport-security/
  // https://hstspreload.org/
  TWebServerHsts = (
    wshOff,
    wshOn,
    wshIncludeSubDomains,
    wshIncludeSubDomainsPreload);

  /// how to implement DNS Prefetch Control
  // - DNS prefetching is a feature by which browsers proactively perform
  // domain name resolution on both links that the user may choose to follow
  // as well as URLs for items referenced by the document, including images,
  // CSS, JavaScript, and so forth.
  // - This prefetching is performed in the background, so that the DNS is
  // likely to have been resolved by the time the referenced items are needed.
  // This reduces latency when the user clicks a link.
  // - wsdPrefetchNone: do not add 'X-DNS-Prefetch-Control' header
  // - wsdPrefetchOff: turn off DNS Prefetch
  // - wsdPrefetchOn: turn on DNS Prefetch (default)
  // - see https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/X-DNS-Prefetch-Control
  TWebServerDpc = (
    wsdPrefetchNone,
    wsdPrefetchOff,
    wsdPrefetchOn);

  /// the known encoding/compression schemes for a Web Server
  // - THttpServerGeneric.RegisterCompress can support any kind of compression
  // using a callback function; but we define here the most used encodings in
  // current browsers, e.g. to be able to cache content or hashes at runtime
  // - wseIdentity means no compression
  // - wseGZip will use the well-known GZip encoding (via libdeflate if available)
  // - wseBrotli is reserved for future use (e.g. mORMot 2 Boilerplate project)
  TWebServerEncoding = (
    wseIdentity,
    wseGZip,
    wseBrotli);
  /// the known encoding/compression schemes for a Web Server
  TWebServerEncodings = set of TWebServerEncoding;

  /// define the security parameters for a Web Server for a given route
  // - is defined as a record so that it could be assigned and processed per URI
  // - values will be assigned by reference, so with minimal memory consumption
  // - FileTypes*[] are ordered TWordDynArray indexes to TWebServerGlobal.MimeType[]
  TWebServerLocal = record
    /// most used tuning options for a modern and safe HTTP/HTTPS Server
    Behaviors: TWebServerBehaviors;
    /// how to handle the 'www.' host prefix at the beginning of URLs
    Rewrite: TWebServerRewrite;
    /// how to implement HTTP Strict Transport Security (HSTS) redirection
    Hsts: TWebServerHsts;
    /// how to implement DNS Prefetch Control
    Dpc: TWebServerDpc;
    /// file extension ordered indexes for wsbAllowCrossOriginImages behavior
    FileTypesImage: TWordDynArray;
    /// file extension ordered indexes for wsbAllowCrossOriginFonts behavior
    FileTypesFont: TWordDynArray;
    /// file extension ordered indexes for wsbForceUtf8Charset behavior
    FileTypesRequiredCharSet: TWordDynArray;
    /// file extension ordered indexes for wsbDelegateBlocked behavior
    FileTypesBlocked: TWordDynArray;
    /// file extension ordered indexes for wsbForceGZipHeader behavior
    FileTypesForceGZipHeader: TWordDynArray;
    /// supported Referrer Policy for wsbEnableReferrerPolicy behavior
    ReferrerPolicy: RawUtf8;
    /// content types for wsbEnableReferrerPolicy behavior
    ReferrerPolicyContentTypes: TWordDynArray;
    /// headers for wsbFixMangledAcceptEncoding behavior
    MangledEncodingHeaders: TRawUtf8DynArray;
    /// values for wsbFixMangledAcceptEncoding behavior
    MangledEncodingHeaderValues: TRawUtf8DynArray;
    /// expiration for wsbSetCacheMaxAge and wsbSetExpires behaviors
    ExpiresDefault: integer;
    /// content-types for wsbSetCacheMaxAge and wsbSetExpires behaviors
    ExpiresContentTypes: TRawUtf8DynArray;
    /// values for wsbSetCacheMaxAge and wsbSetExpires behaviors
    ExpiresValues: TCardinalDynArray;
  end;

  /// information about a given file extension of a supported mime type
  // - as stored in TWebServerGlobal.MimeType[]
  TWebServerMimeType = record
    /// file extensions of supported mime types, excluding initial '.' character
    Extension: RawUtf8;
    /// specific mime type for wsbForceMimeType behavior
    ForceMimeType: RawUtf8;
  end;
  /// information about all known file extensions of supported mime types
  // - as stored in TWebServerGlobal.MimeType[]
  TWebServerMimeTypeDynArray = array of TWebServerMimeType;

  /// define the security parameters common to all Web Servers
  TWebServerGlobal = class(TSynPersistent)
  protected
    fMimeType: TWebServerMimeTypeDynArray;
    fMimeTypeCount: integer;
    fMimeTypes: TDynArrayHashed;
  public
    /// initialize this instance
    constructor Create; override;
    /// quickly returns the index of a MimeType[] entry from this file extension
    function FindMimeType(Extension: PUtf8Char): PtrInt;
      {$ifdef HASINLINE} inline; {$endif}
    /// search then add if not existing of a file extension
    // - returns the index of the matching MimeType[] entry
    function AddIfNeeded(const Extension: RawUtf8): PtrInt;
    /// search (or add) a file extension, then insert its index in a
    // TWordDynArray sorted array
    // - used e.g. to fill TWebServerLocal behavior-enabled properties
    function AddToIndexes(var Indexes: TSortedWordArray;
      const Extension: RawUtf8): PtrInt;
    /// process a request using the specified local parameters
    // - should return 0 to continue processing, or a result code to stop any
    // further response computation, and return the current output state
    function Request(Context: THttpServerRequestAbstract;
      const Local: TWebServerLocal): cardinal;
    /// file extensions of supported mime types for wsbForceMimeType behavior
    // - see also https://github.com/jshttp/mime-db/blob/master/db.json
    // - TWebServerLocal.FileTypes*[] TWordDynArray contains indexes to this
    // - warning: length(MimeType) is the capacity - use MimeTypeCount
    property MimeType: TWebServerMimeTypeDynArray
      read fMimeType;
    /// how many file extensions are currently known
    property MimeTypeCount: integer
      read fMimeTypeCount;
  end;




{ ******************** THttpProxyServer HTTP Server With Proxy and Cache }

type
  /// the result of THttpProxyMem.FromUri
  THttpProxyCacheKind = set of (
    pckIgnore,
    pckForce);

  /// define the caching settings of content for THttpProxyServer
  // - set the memory cache settings if used as exact THttpProxyMem class
  THttpProxyMem = class(TSynPersistent)
  protected
    fMaxSizeKB: integer;
    fTimeoutSec: integer;
    fIgnoreCsv, fForceCsv: RawUtf8;
    fIgnore, fForce: TUriMatch; // parsed fIgnoreCsv, fForceCsv
  public
    /// setup the default values of this cache
    constructor Create; override;
    /// check the IgnoreCsv and ForceCSv properties against a given URI
    function FromUri(const uri: TUriMatchName): THttpProxyCacheKind;
  published
    /// size (in kilobytes) below which the file should be included in this cache
    // - default -1 will use the main THttpProxyServerSettings value
    property MaxSizeKB: integer
      read fMaxSizeKB write fMaxSizeKB default -1;
    /// how many seconds this file should remain in this cache
    // - default -1 will use the main THttpProxyServerSettings value
    property TimeoutSec: integer
      read fTimeoutSec write fTimeoutSec default -1;
    /// CSV list of GLOB file names to be excluded to this cache
    // - e.g. '*.changelog,*.tmp'
    property IgnoreCsv: RawUtf8
      read fIgnoreCsv write fIgnoreCsv;
    /// CSV list of GLOB file names to be included in this cache even if
    // its size does not match MaxSize
    // - e.g. '*.xml'
    property ForceCsv: RawUtf8
      read fForceCsv write fForceCsv;
  end;

  /// define disk cache settings of content for THttpProxyServer
  THttpProxyDisk = class(THttpProxyMem)
  protected
    fPath: TFileName;
  published
    /// default '' will use the main THttpProxyServerSettings value
    property Path: TFileName
      read fPath write fPath;
  end;

  THttpProxyUrl = class;

  /// THttpProxyUrl.OnRemoteClient callback signature
  // - could be used e.g. for interaction, or to customize TLS or proxy options
  TOnHttpProxyUrlClient = procedure(Sender: THttpProxyUrl; const Uri: TUri;
    var Options: THttpRequestExtendedOptions) of object;

  /// set of THttpProxyUrl.Settings.Options items, to customize a specific URI
  // - hpoNoSubFolder disable access to any sub-folder within this URI
  // - hpoNoFolderHtmlIndex disable the HTML index generation at folder level
  // - hpoPublishMd5/psoPublishSha1/psoPublishSha256 enable hash content
  // generation on server side with .md5/.sha1/.sha256 extension on a resource
  // - hpoDisable304 disable "if-none-match:" / "if-modified-since:" headers
  // default support as efficient 304 HTTP_NOTMODIFIED response
  // - hpoClientCacheSubFolder could be used with a lot of cached files, to
  // generate sub-folders following the first hash nibble (0..9/a..z)
  // - hpoClientHeadNoRefresh won't refresh the HEAD timeout when a resource
  // is accessed, so that the cache is always flushed after HttpHeadCacheSec
  // - hpoClientIgnoreTlsError will ignore any HTTPS issue
  // - hpoClientAllowWinApi will be used for THttpProxyUrl.RemoteClientHead()
  // - hpoClientAllowRedirect enable 30x HTTP redirections (disabled by default)
  // - hpoClientNoCacheDirect disable caching of dynamic pages < HttpDirectGetKB
  // - hpoClientLowerCaseUri will force remote http://... to be in lowercase
  // - hpoClientNormalizeCaseHash to compute the local hash from uppercase URI
  // - hpoNoXProxyName will disable our custom 'X-Proxy-Name: xxxx' header
  // - hpoNoXCache will purge any X-Cache: X-Served-By: Via: Age: headers
  // - hpoFastCgiWsgi makes fcgi:// sources pass SCRIPT_NAME/PATH_INFO for
  // a WSGI application instead of locating a physical script file
  // - hpoDisabled disables processing of this route
  // - hpoReverseProxy selects the async HTTP reverse proxy for an HTTP(S) source
  // - hpoRewriteHost replaces the original Host with the origin authority (not TLS SNI)
  // - hpoConnectionAffinity dedicates a plain HTTP/1.1 origin socket per frontend, never reconnecting
  // - hpoRequireClientCertificate requires a verified TLS client certificate
  // - hpoAllowInsecureBasic allows cleartext Basic authentication (trusted development only)
  // - hpoDisableWebSocket rejects HTTP upgrades on reverse proxy routes with 400
  // - hpoRejectRange rejects Range headers on reverse proxy routes with 501
  // - hpoSendRemoteIPResponseHeader replaces upstream X-Remote-IP (including
  // underscore aliases) with the trusted resolved address on admitted responses
  THttpProxyUrlOption = (
    hpoNoSubFolder,
    hpoNoFolderHtmlIndex,
    hpoDisableFolderHtmlIndexCache,
    hpoPublishMd5,
    hpoPublishSha1,
    hpoPublishSha256,
    hpoDisable304,
    hpoClientCacheSubFolder,
    hpoClientHeadNoRefresh,
    hpoClientIgnoreTlsError,
    hpoClientAllowWinApi,
    hpoClientAllowRedirect,
    hpoClientNoCacheDirect,
    hpoClientLowerCaseUri,
    hpoClientNormalizeCaseHash,
    hpoNoXProxyName,
    hpoNoXCache,
    hpoFastCgiWsgi,
    hpoDisabled,
    hpoReverseProxy,
    hpoRewriteHost,
    hpoConnectionAffinity,
    hpoRequireClientCertificate,
    hpoAllowInsecureBasic,
    hpoDisableWebSocket,
    hpoRejectRange,
    hpoSendRemoteIPResponseHeader);
  /// store THttpProxyUrl.Settings options for a given URI
  THttpProxyUrlOptions = set of THttpProxyUrlOption;

  THttpProxyVirtualHost = class;
  THttpProxyUrlSettings = class;

  /// callback function prototype for THttpProxyServerSettings.AddEvent()
  TOnHttpProxyServerRequest = function(Ctxt: THttpServerRequestAbstract;
    const Uri: TUriMatchName; Met: TUriRouterMethod;
    ProxyUrl: THttpProxyUrl): cardinal of object;

  /// edit filtered header lines, separated by CRLF with no trailing CRLF
  // - Status is zero for a request; callbacks may run concurrently
  // - set before Start and keep the callback target alive until server shutdown
  TOnHttpProxyHeaders = procedure(const Method, Url: RawUtf8;
    Status: integer; var Headers: RawUtf8) of object;

  /// edit filtered upstream headers with access to the frontend request
  // - Ctxt.Connection is a THttpAsyncServerConnection: use its
  // VerifiedClientCertificate and PeerIP for trusted identity
  // - called synchronously, before connecting; Ctxt must not be retained
  // - Ctxt input strings may be shared by the response policy: use normal
  // managed string assignments, never mutate shared buffers via raw pointers
  TOnHttpProxyRequestHeaders = procedure(Ctxt: THttpServerRequest;
    var Headers: RawUtf8) of object;

  /// define one URL content / THttpProxyUrl setting for THttpProxyServer
  THttpProxyUrlSettings = class(TSynAutoCreateFields)
  protected
    fOptions: THttpProxyUrlOptions;
    fMethods: TUriRouterMethods;
    fRequestCallbacksHeadersOnly: boolean;
    fReturnStatus, fCacheControlMaxAgeSec: integer;
    fUrl, fSource, fPath, fStripPrefix, fAllowedIPs, fHost, fRedirect: RawUtf8;
    fMaxRequestBytes: Int64;
    fHttpKeepAlive, fHttpHeadCacheSec, fHttpDirectGetKB, fHttpLimitPerSecond: integer;
    fFastCgiTimeoutSec, fCgiTimeoutSec, fCgiMaxProcesses, fCgiMaxOutputKB: integer;
    fFastCgiIndex: RawUtf8;
    fCgiInterpreter, fCgiExtensions: TFileName;
    fMemCache: THttpProxyMem; // owned as TSynAutoCreateFields
    fDiskCache: THttpProxyDisk;
    fRejectCsv: RawUtf8;
    fLocalFolder: TFileName;
    fVirtualHost: THttpProxyVirtualHost;
    fOnRemoteClient: TOnHttpProxyUrlClient;
    fOnRequest: TOnHttpProxyServerRequest;
    fRequestHeaders, fResponseHeaders, fAuthentication: variant;
    fOnUpstreamRequestHeaders, fOnDownstreamResponseHeaders: TOnHttpProxyHeaders;
    fOnAuthorize: TOnHttpServerRequest;
    fOnUpstreamRequest: TOnHttpProxyRequestHeaders;
    function HasAccessPolicy: boolean;
  public
    /// setup the default values of this URL
    constructor Create; override;
    /// enable processing options without replacing existing ones (fluent API)
    function SetOptions(aOptions: THttpProxyUrlOptions): THttpProxyUrlSettings;
    /// disable processing options without replacing existing ones (fluent API)
    function UnsetOptions(aOptions: THttpProxyUrlOptions): THttpProxyUrlSettings;
    /// optional event handler when a remote URI connection is instantiated
    property OnRemoteClient: TOnHttpProxyUrlClient
      read fOnRemoteClient write fOnRemoteClient;
    /// optional event handler when a callback is to be called
    property OnRequest: TOnHttpProxyServerRequest
      read fOnRequest write fOnRequest;
    /// optional per-route ACL after AllowedIPs and hpoRequireClientCertificate
    // - return HTTP_SUCCESS to allow or an HTTP error to reject
    // - a buffered request can be checked again at dispatch; keep it side-effect free
    property OnAuthorize: TOnHttpServerRequest
      read fOnAuthorize write fOnAuthorize;
    /// opt in to streaming with OnAuthorize and OnUpstreamRequest callbacks
    // - both callbacks must only inspect headers and connection metadata, not the body
    // - set before Start; false preserves buffered dispatch for existing callbacks
    property RequestCallbacksHeadersOnly: boolean
      read fRequestCallbacksHeadersOnly write fRequestCallbacksHeadersOnly;
    /// optional trusted upstream header customization using the frontend request
    property OnUpstreamRequest: TOnHttpProxyRequestHeaders
      read fOnUpstreamRequest write fOnUpstreamRequest;
    /// optional event handler to customize incoming HTTP proxy headers
    property OnUpstreamRequestHeaders: TOnHttpProxyHeaders
      read fOnUpstreamRequestHeaders write fOnUpstreamRequestHeaders;
    /// optional event handler to customize outgoing HTTP proxy headers
    property OnDownstreamResponseHeaders: TOnHttpProxyHeaders
      read fOnDownstreamResponseHeaders write fOnDownstreamResponseHeaders;
  published
    /// segment mount used by the Pascal AddFolder/AddProxy/... helpers
    // - legacy field - not part of the JSON route syntax; use Path and StripPrefix there
    property Url: RawUtf8
      read fUrl write fUrl;
    /// frontend authentication object or nonempty array of alternative schemes
    property Authentication: variant
      read fAuthentication write fAuthentication;
    /// TDocVariant to modify upstream end-to-end headers on reverse proxy routes
    // - string or string array replaces all lines, null or [] removes them
    // - +Name appends, ?Name sets only when absent (string or nonempty string array)
    // - $request_uri, $remote_addr, $http_*, $ssl_client_* etc. are compiled at startup
    // - reserved TLS identity fields can only be removed or set from their
    // matching verified client certificate variable
    // - applied after native forwarding, before existing Pascal callbacks
    property RequestHeaders: variant
      read fRequestHeaders write fRequestHeaders;
    /// TDocVariant to modify downstream headers on native routes
    // - same syntax as RequestHeaders; transport and identity fields are reserved
    property ResponseHeaders: variant
      read fResponseHeaders write fResponseHeaders;
    /// maximum accepted request body size, in bytes, for this route
    // - <= 0 disables the route limit, but not listener or transport limits
    // - applies before 100 Continue or upstream connect, including chunked
    // - this is not a response limit, nor a WebSocket message size limit
    property MaxRequestBytes: Int64
      read fMaxRequestBytes write fMaxRequestBytes;
    /// optional literal mount to remove from a matched path before dispatch
    // - e.g. '/static' for Path='/static/*'; otherwise keep the entire path
    // - must be a complete leading segment of the configured pattern
    property StripPrefix: RawUtf8
      read fStripPrefix write fStripPrefix;
    /// comma-separated IPv4 addresses/CIDRs or ::1; empty allows all peers
    // - evaluated against the actual TCP peer, independently of HTTP headers
    // - ACL routes reserve the location for all methods; Methods still limits dispatch
    property AllowedIps: RawUtf8
      read fAllowedIPs write fAllowedIPs;
    /// which methods are applied to the local Source folder or relayed to
    // the Remote server
    // - equals by default [urmGet, urmHead]
    property Methods: TUriRouterMethods
      read fMethods write fMethods;
    /// customize this URI; assigning Options replaces the whole set
    // - use SetOptions/UnsetOptions to enable/disable individual options
    // - AddFromFile accepts both named options and individual boolean properties
    property Options: THttpProxyUrlOptions
      read fOptions write fOptions;
    /// optional case-insensitive hostname glob, without port; requires Path
    // - an empty pattern matches any authority; bracketed IPv6 is literal
    property Host: RawUtf8
      read fHost write fHost;
    /// return a local HTTP error (400..599) or a redirect status
    // - no Source or callback; with Redirect defaults to 302 when zero
    property ReturnStatus: integer
      read fReturnStatus write fReturnStatus;
    /// local redirect to an absolute path or a fixed HTTP(S) authority
    // - supports compiled header variables in the target path/query
    property Redirect: RawUtf8
      read fRedirect write fRedirect;
    /// path pattern, excluding the query string, e.g. '/ping', '/api/*', '/*'
    // - TMatch syntax: '*' matches any sequence, '?' matches one byte;
    // prefix with '(?i)' for case-insensitive matching
    // - first matching pattern in declaration order wins, before ACL/methods
    // - cannot be combined with the Pascal Url mount
    property Path: RawUtf8
      read fPath write fPath;
    /// a local folder name or remote origin URL to ask
    // - if Source is a local folder (e.g. 'd:/mysite' or '/var/www/mysite'),
    // the StripPrefix (or Pascal Url mount) is removed from the request, then used
    // to locate the file to be served within this local folder
    // - if Source is a remote URI (like http://....), the resulting relative
    // path is appended to this remote URI for
    // remote proxy with caching, which is e.g. 'http://ftp.debian.org/debian'
    // 'or http://security.debian.org/debian-security' matching Local 'debian' or
    // 'debian-security' prefixes, to compute a source remote URI
    // - if Source is a FastCGI application (like fcgi://127.0.0.1:9000/var/www
    // or fcgi://unix:/run/php-fpm.sock:/var/www), the request is transmitted
    // to this application, e.g. php-fpm, locating the script from the Url
    // within the folder of the application host set after the address
    // - hpoFastCgiWsgi instead maps Url to WSGI SCRIPT_NAME, and the
    // remaining request path to PATH_INFO (no SCRIPT_FILENAME is sent)
    // - a cgi:// source follows links and runs scripts as the HTTP server
    // operating system user from a trusted executable folder
    // - keep this folder and its parents writable only by trusted users
    // and keep documents and uploads outside the executable folder
    property Source: RawUtf8
      read fSource write fSource;
    /// optional bandwidth limitation of Source http:// remote URIs download
    // - would trigger a TStreamRedirect.LimitPerSecond additional process
    property HttpLimitPerSecond: integer
      read fHttpLimitPerSecond write fHttpLimitPerSecond;
    /// how many seconds a Source fcgi:// application may take with no data
    // - the client then receives a 504 HTTP_GATEWAYTIMEOUT response
    // - default is 60 seconds
    property FastCgiTimeoutSec: integer
      read fFastCgiTimeoutSec write fFastCgiTimeoutSec;
    /// enable front controller support for a fcgi:// Source, e.g. 'index.php'
    // - as nginx "try_files $uri $uri/ /index.php?$query_string" does: a path
    // up to its first segment with the FastCgiIndex extension (e.g. '.php') is
    // a script, sent to the application as usual; any other existing file is
    // returned as from a local folder (GET and HEAD only); a folder path
    // ending with '/' is sent to its FastCgiIndex script, if any; and any
    // other path is sent to the root FastCgiIndex script, with no PATH_INFO
    // and REQUEST_URI unchanged
    // - the Source folder should be accessible from this server with the same
    // path, as for nginx
    // - if this Source is published at the root, the built-in /favicon.ico is
    // disabled, unless THttpProxyServerMainSettings.FaviconFile is set
    property FastCgiIndex: RawUtf8
      read fFastCgiIndex write fFastCgiIndex;
    /// this executable receives the script file name as its only argument
    // - an empty value runs the script directly
    property CgiInterpreter: TFileName
      read fCgiInterpreter write fCgiInterpreter;
    /// optional comma-separated script extensions, e.g. 'py,cgi'
    // - an empty value accepts any extension and matching ignores case
    property CgiExtensions: TFileName
      read fCgiExtensions write fCgiExtensions;
    /// how many seconds a cgi:// script may run before being killed with a 504
    // - the default is 60 seconds and nonpositive values disable the timeout
    // - stdout EOF completes the response and terminates the process group
    // so scripts cannot continue background work after closing stdout
    property CgiTimeoutSec: integer
      read fCgiTimeoutSec write fCgiTimeoutSec;
    /// how many cgi:// scripts may run at once, before answering 503
    // - the default is 32 and replaces nonpositive values at startup
    property CgiMaxProcesses: integer
      read fCgiMaxProcesses write fCgiMaxProcesses;
    /// limit the buffered CGI response, including its headers, in KiB
    // - the default is 16384 and replaces nonpositive values at startup
    property CgiMaxOutputKB: integer
      read fCgiMaxOutputKB write fCgiMaxOutputKB;
    /// how many seconds HEAD requests could be cached in memory
    // - 0 would disable head caching
    // - default is 60, i.e. cache HEAD response for 1 minute
    property HttpHeadCacheSec: integer
      read fHttpHeadCacheSec write fHttpHeadCacheSec;
    /// seconds of HTTP keep alive source - default to 30
    property HttpKeepAlive: integer
      read fHttpKeepAlive write fHttpKeepAlive;
    /// below this KB size, will make a blocking GET and no background proxy
    // - default is 16 KB
    property HttpDirectGetKB: integer
      read fHttpDirectGetKB write fHttpDirectGetKB;
    /// CSV list of GLOB file or directly names to be rejected as not found
    // - e.g. '*.secret'
    property RejectCsv: RawUtf8
      read fRejectCsv write fRejectCsv;
    /// support optional "Cache-Control: max-age=..." header timeout value
    // - default 0 value will disable this header transmission
    // - to be used in conjunction with the hpoIfModifiedSince option
    property CacheControlMaxAgeSec: integer
      read fCacheControlMaxAgeSec write fCacheControlMaxAgeSec;
    /// overwrite the main MemCache setting to tune in-memory caching
    // - can be used for both local file or remote URI lookups
    property MemCache: THttpProxyMem
      read fMemCache write fMemCache;
    /// overwrite the main DiskCache setting to tune on-disk caching
    // - disk cache is available only for remote URI lookups, i.e. if Source
    // is defined as 'http://...' and not as a local file
    property DiskCache: THttpProxyDisk
      read fDiskCache write fDiskCache;
  end;
  /// store a dynamic array of THttpProxyUrlSettings instances
  THttpProxyUrlSettingsObjArray = array of THttpProxyUrlSettings;

  /// meta-class of THttpProxyUrlSettings type
  THttpProxyUrlSettingsClass = class of THttpProxyUrlSettings;

  /// the available high-level options for THttpProxyServerMainSettings
  // - psoLogVerbose could be used to debug a server in production
  // - psoAuditLog enables security decision logging as sllUserAuth
  // - psoExcludeDateHeader won't include the default "Date: ..." HTTP header
  // - psoHttpsSelfSigned will enable HTTPS with a self-signed certificate
  // - psoReusePort will set SO_REUSEPORT on POSIX, to bind several servers
  // - psoEnableLogging enable an associated THttpServerGeneric.Logger instance
  // - psoRejectBotUserAgent identifies and rejects Bots via IsHttpUserAgentBot()
  // - psoBan40xIP will reject any IP for a few seconds after a 4xx error code
  // - psoDisableMemCache will globally disable all MemCache settings
  // - psoDisableGzip won't use runtime gzip content compression
  THttpProxyServerOption = (
    psoLogVerbose,
    psoAuditLog,
    psoExcludeDateHeader,
    psoHttpsSelfSigned,
    psoReusePort,
    psoEnableLogging,
    psoRejectBotUserAgent,
    psoBan40xIP,
    psoDisableMemCache,
    psoDisableGzip);

  /// a set of available options for THttpProxyServerMainSettings
  THttpProxyServerOptions = set of THttpProxyServerOption;

  /// store settings about a given TLS host certificates
  THttpProxyTlsSettings = class(TSynAutoCreateFields)
  protected
    fOptionalClientCertificates, fRequireClientCertificates: boolean;
    fCertificateFile: TFileName;
    fCACertificatesFile: TFileName;
    fPrivateKeyFile: TFileName;
    fPrivateKeyPassword: SpiUtf8;
  public
    /// assign the HTTPS/TLS settings to a context
    function SetupTls(var tls: TNetTlsContext): boolean;
  published
    /// optional HTTPS certificate file name
    // - should also set PrivateKeyFile and PrivateKeyPassword
    property CertificateFile: TFileName
      read fCertificateFile write fCertificateFile;
    /// optional HTTPS private key file name
    property PrivateKeyFile: TFileName
      read fPrivateKeyFile write fPrivateKeyFile;
    /// optional HTTPS private key file password
    property PrivateKeyPassword: SpiUtf8
      read fPrivateKeyPassword write fPrivateKeyPassword;
    /// optional HTTPS certificates authorities file
    property CACertificatesFile: TFileName
      read fCACertificatesFile write fCACertificatesFile;
    /// require a verified client certificate during the handshake
    property RequireClientCertificates: boolean
      read fRequireClientCertificates write fRequireClientCertificates;
    /// request a client certificate on HTTPS; routes choose whether to require it
    // - requires a configured server certificate and client CA file
    property OptionalClientCertificates: boolean
      read fOptionalClientCertificates write fOptionalClientCertificates;
  end;

  THttpProxyVirtualHost = class(THttpProxyTlsSettings)
  protected
    fRouteGroup: integer;
    fNames: TRawUtf8DynArray;
    fRoutesFile: TFileName;
  published
    property Names: TRawUtf8DynArray
      read fNames write fNames;
    property RoutesFile: TFileName
      read fRoutesFile write fRoutesFile;
  end;

  THttpProxyVirtualHostObjArray = array of THttpProxyVirtualHost;

  /// define the THttpProxyServer HTTP(S) server settings
  THttpProxyServerMainSettings = class(THttpProxyTlsSettings)
  protected
    fPort: RawUtf8;
    fOptions: THttpProxyServerOptions;
    fThreadCount: integer;
    fReadBatchKB, fStreamBufferKB: integer;
    fBan40xSeconds, fBan40xMaxPerSecond: cardinal;
    fBlackListUriReloadMin: integer;
    fBlackListUri: RawUtf8;
    fServerName: RawUtf8;
    fLog: THttpLoggerSettings;
    fFaviconFile: TFileName;
    fTrustedProxies: TRawUtf8DynArray;
  public
    /// initialize the default settings
    constructor Create; override;
    /// resolve and validate buffer sizes in bytes, without modifying settings
    procedure ResolveBufferSizes(UseTls: boolean; out ReadBytes, StreamBytes: integer);
  published
    /// the local port used for HTTP/HTTPS content delivery
    // - is '8098' by default (THttpPeerCache uses 8099), unassigned by IANA
    // - you can bind to a specific 'IP:port' if needed
    property Port: RawUtf8
      read fPort write fPort;
    /// customize this proxy cache HTTP/HTTPS process
    property Options: THttpProxyServerOptions
      read fOptions write fOptions;
    /// the number of threads of the HTTP/HTTPS content delivery
    // - default value is the number of CPU cores + 1, which is enough to scale
    // well if no content is to be generated
    property ThreadCount: integer
      read fThreadCount write fThreadCount;
    /// receive batch before HTTP processing, in KiB
    // - 0 uses the resolved StreamBufferKB; otherwise a multiple of 32, up to 1024
    property ReadBatchKB: integer
      read fReadBatchKB write fReadBatchKB default 0;
    /// request/response pipe capacity and HTTP output batch, in KiB
    // - 0 selects 32 for TLS, CPU32 or <= 1 GiB/unknown RAM, else 64
    // - explicit values must be powers of two from 32 to 1024
    property StreamBufferKB: integer
      read fStreamBufferKB write fStreamBufferKB default 0;
    /// custom log settings for the psoEnableLogging option
    // - e.g. to override default LOGFORMAT_COMBINED output, or rotation settings
    property Log: THttpLoggerSettings
      read fLog write fLog;
    /// optional alternate favicon.ico file name
    property FaviconFile: TFileName
      read fFaviconFile write fFaviconFile;
    /// optional Server name for HTTP/HTTPS
    // - to overwrite the default value set by the framework e.g. 'mORMot2 (Linux)'
    property ServerName: RawUtf8
      read fServerName write fServerName;
    /// trusted ingress IPv4/IPv6 addresses or CIDRs, empty by default
    // - resolve X-Forwarded-For from the actual peer, right to left
    // - does not alter TCP peer ACLs, TLS identity or original Host routing
    property TrustedProxies: TRawUtf8DynArray
      read fTrustedProxies write fTrustedProxies;
    /// temporary IPv4 ban duration with psoBan40xIP (rounded to a power of two)
    property Ban40xSeconds: cardinal
      read fBan40xSeconds write fBan40xSeconds default 4;
    /// maximum IPv4 bans remembered per second (0 disables temporary bans)
    property Ban40xMaxPerSecond: cardinal
      read fBan40xMaxPerSecond write fBan40xMaxPerSecond default 1024;
    /// optional HTTP(S) URI of a text IPv4/CIDR blacklist
    // - independent of psoBan40xIP
    property BlackListUri: RawUtf8
      read fBlackListUri write fBlackListUri;
    /// blacklist refresh interval in minutes (0 loads only once)
    property BlackListUriReloadMin: integer
      read fBlackListUriReloadMin write fBlackListUriReloadMin default 1440;
  end;

  /// hold one or several remote content source(s) process for THttpProxyServer
  THttpProxyUrlObjArray = array of THttpProxyUrl;

  THttpProxyServer = class;

  /// define the THttpProxyServer forward proxy process
  THttpProxyServerSettings = class(TSynAutoCreateFields)
  protected
    fHosts: THttpProxyVirtualHostObjArray;
    fServer: THttpProxyServerMainSettings;
    fMemCache: THttpProxyMem;
    fDiskCache: THttpProxyDisk;
    fUrl: THttpProxyUrlSettingsObjArray;
    fUrlSettingsClass: THttpProxyUrlSettingsClass;
    fCgiMaxProcesses, fCgiMaxBufferedKB: integer;
    fConfigPreprocess: boolean;
    fConfigPreproc: TPreprocSettings;
    // common input path for both the main configuration and route files
    function LoadConfigFile(const FileName: TFileName): RawUtf8; virtual;
    // return a new non-nil URL settings instance, owned once added
    function CreateUrlSettings: THttpProxyUrlSettings; virtual;
    // normalize one JSON route object before either strict or tolerant decoding
    // - return a valid JSON object (unchanged by default), or an empty string
    // on normalization failure; override for application-specific syntax
    function NormalizeUrlSettings(const Json: RawUtf8): RawUtf8; virtual;
    // decode one strict JSON object into a newly created route
    // - return false to skip the entry, raise on invalid configuration
    function LoadUrlSettings(One: THttpProxyUrlSettings;
      const Json: RawUtf8): boolean; virtual;
  public
    /// initialize the default settings
    constructor Create; override;
    /// opt in to strict JSON/Hjson preprocessing for all configuration files
    // - call before loading settings; each file gets an independent
    // context rooted at its directory, seeded with the same literal definitions
    procedure EnableConfigPreprocessing(const Defines: TRawUtf8DynArray);
    /// main parsing method of all settings from a host-oriented file
    procedure LoadVirtualHosts(const FileName: TFileName); virtual;
    /// append and own a given THttpProxyUrlSettings definition at runtime
    // - this instance will be stored and owned in Url[].Settings array
    function AddUrl(one: THttpProxyUrlSettings): THttpProxyUrlSettings;
    /// create a THttpProxyUrlSettings definition to serve a local static folder
    // - if optional ExceptionClass is supplied, the local folder should exist
    // - this instance will be stored and owned in Url[].Settings array
    function AddFolder(const folder: TFileName; const uri: RawUtf8 = '';
      RaiseExceptionOnNonExistingFolder: ESynExceptionClass = nil): THttpProxyUrlSettings;
    /// create a THttpProxyUrlSettings definition as remote URI proxy
    function AddProxy(const remoteuri: RawUtf8; const localuri: RawUtf8 = ''): THttpProxyUrlSettings;
    /// route HTTP requests to a remote server through the main async server
    // - reuses THttpAsyncServer.Clients and its existing sockets/thread pool
    // - streams framed request and response bodies when possible
    // - request bodies and buffered responses are limited to 8 MiB
    // - supports bodyless WebSocket upgrades through the existing relay
    function AddAsyncProxy(const remoteuri: RawUtf8;
      const localuri: RawUtf8 = ''): THttpProxyUrlSettings;
    /// create a THttpProxyUrlSettings definition as FastCGI application
    // - fcgiuri is e.g. 'fcgi://127.0.0.1:9000/var/www' for php-fpm
    // - set hpoFastCgiWsgi for Flask/WSGI (no script path is needed)
    // - all methods are transmitted by default, not only GET and HEAD
    function AddFastCgi(const fcgiuri: RawUtf8; const localuri: RawUtf8 = ''): THttpProxyUrlSettings;
    /// mount a trusted folder of CGI programs under the given URI
    // - programs run as the HTTP server operating system user and follow
    // symbolic links, so only trusted users may write the folder or its
    // parents and it must be separate from document and upload folders
    function AddCgi(const folder: TFileName; const localuri: RawUtf8 = '';
      const interpreter: TFileName = ''): THttpProxyUrlSettings;
    /// create a THttpProxyUrlSettings definition for using a callback
    function AddEvent(const request: TOnHttpProxyServerRequest;
      const uri: RawUtf8 = ''): THttpProxyUrlSettings;
    /// append route definitions from a JSON object or array of objects
    // - uses the current RTTI property names, named method/option arrays and Path patterns
    // - options add to constructor defaults; individual option names may also
    // be used as boolean properties, overriding the array/defaults regardless
    // of JSON field order (e.g. "reverseProxy":true, "rewriteHost":false)
    // - option names are reserved for these aliases, including in descendants
    // - explicitly use false to disable a constructor default; a saved set
    // alone may not restore a disabled default when reloaded via AddFromFile
    // - applications may opt into human-friendly names at startup, e.g.
    // ! Rtti.ByClass[THttpProxyUrlSettings].Props.NameChangeCase(scKebabCase, true, true);
    // - nested class and enum/set RTTI is shared process-wide: choose the
    // naming convention in your application, not in this generic unit
    // - creates each route through CreateUrlSettings; JSON/HJson/JSON5/JSONC
    //   files are normalized and then validated using the same route schema
    // - on error, any routes added from this file are removed
    function AddFromFile(const FileName: TFileName): integer;
    /// load URI definitions from local *.json files (also supports JSON5 or HJson)
    // - one route per file, using tolerant RTTI decoding; skip unreadable or
    // invalid files, without rolling back earlier additions
    // - returns the number of added THttpProxyUrl instances into Url[]
    function AddFromFiles(const settingsfolder: TFileName;
      const mask: TFileName = '*.json'): integer;
  published
    /// limit the number of CGI processes across all routes
    // - the default is 64 and replaces nonpositive values at startup
    property CgiMaxProcesses: integer
      read fCgiMaxProcesses write fCgiMaxProcesses;
    /// limit the reserved CGI buffer capacity across all routes, in KiB
    // - the default is 262144 (256 MiB) and replaces nonpositive values at startup
    // - each CGI reserves its CgiMaxOutputKB, the request body size and 64 KiB
    // for the final pipe read; the reservation is released when it is reaped
    // - requests exceeding the available capacity receive 503 before spawning
    // - this is an admission budget, not a limit on process RSS, allocator
    // overhead, temporary copies or responses already handed to the HTTP server
    property CgiMaxBufferedKB: integer
      read fCgiMaxBufferedKB write fCgiMaxBufferedKB;
    /// define all Hosts supported by this server, and their options (e.g. TLS)
    property Hosts: THttpProxyVirtualHostObjArray
      read fHosts write fHosts;
    /// define the HTTP/HTTPS server configuration
    property Server: THttpProxyServerMainSettings
      read fServer write fServer;
    /// default in-memory cache settings
    // - is set to MaxSize = 4KB and TimeoutSec = 5 minutes
    // - can be overriden by Url[].MemCache property
    property MemCache: THttpProxyMem
      read fMemCache write fMemCache;
    /// default on-disk local cache settings
    // - can be overriden by Url[].DiskCache property
    property DiskCache: THttpProxyDisk
      read fDiskCache write fDiskCache;
    /// access the remote content sources settings
    // - owned as a TSynAutoCreateFields dynarray
    property Url: THttpProxyUrlSettingsObjArray
      read fUrl;
  end;

  /// define how a THttpProxyUrl definition is implemented
  THttpProxySource = (
    hpsUndefined,
    hpsLocalFolder,
    hpsRemoteUri,
    hpsAsyncProxy,
    hpsEvent,
    hpsFastCgi,
    hpsCgi,
    hpsReturn);
  THttpProxySources = set of THttpProxySource;

  /// internal HEAD request cache entry for a given resource (80-bytes on CPU64)
  THeadCache = packed record
    /// origin headers ready to be sent back to the client with the file content
    PurgedHeaders: RawUtf8;
    /// resource full size, e.g. from headers Content-Length
    Size: Int64;
    /// resource remote timestamp, e.g. from headers Last-Modified
    TimeMS: TUnixMSTime;
    /// HTTP code number from remote server, e.g. 200, 206, 301 or 404
    Status: word;
    /// Base-32 encoded URI + etag/lastmod from Headers
    HashB32: TShort32;
    /// THashDigest-compatible 20-bytes truncated SHA-256(Uri+etag/lastmod)
    HashDigest: THashAlgo;
    Hash160: THash160;
  end;
  THeadCaches = array of THeadCache;

  /// one CGI process handles the request body and the asynchronous response
  TCgiProcess = class(TExternalProcess)
  protected
    fRoute: THttpProxyUrl;
    fHttpHandle: TConnectionAsyncHandle;
    fDeadline: Int64;
    fOutputLimit, fReservedBytes: Int64;
    procedure Pump; override;
    procedure Cancel;
    property ThreadDone: integer
      read fThreadDone;
  end;
  TCgiProcessDynArray = array of TCgiProcess;

  // compiled route header templates (immutable after route initialization)
  TProxyHeaderVariable = (
    phvLiteral, phvClientIP, phvRemoteIP, phvHost, phvScheme,
    phvUri, phvPath, phvMethod, phvStripPrefix, phvRemoteUser, phvAuthScheme,
    phvSslClientVerify, phvSslClientSubject, phvSslClientIssuer,
    phvSslClientFingerprint, phvSslClientSerial, phvHttpHeader);
  TProxyHeaderOperation = (
    phoSet, phoAppend, phoDefault);
  TProxyHeaderPart = record
    ValueIndex: PtrInt; // -1 = literal, otherwise index into the capture plan
    Text: RawUtf8;      // only used for literals
  end;
  TProxyHeaderTemplate = array of TProxyHeaderPart;
  PProxyHeaderTemplate = ^TProxyHeaderTemplate;
  TProxyHeaderRule = record
    Name: RawUtf8;
    Operation: TProxyHeaderOperation;
    Values: array of TProxyHeaderTemplate; // zero values with phoSet = remove
  end;
  PProxyHeaderRule = ^TProxyHeaderRule;
  TProxyHeaderPolicy = array of TProxyHeaderRule;
  TProxyHeaderCapture = record
    Kind: TProxyHeaderVariable;
    UpperName: RawUtf8; // $http_* field name including ':' for FindNameValue()
  end;
  TProxyHeaderCapturePlan = array of TProxyHeaderCapture;
  TProxyHeaderValue = record
    Text: PUtf8Char;
    Len: PtrInt;
    Ref: RawUtf8; // owner for a built-in value, nil for a borrowed header slice
    OmitEmpty: boolean; // unavailable TLS identity must not produce an empty field
  end;
  TProxyHeaderValues = record
    Headers: RawUtf8; // shared owner of all $http_* slices (no buffer copy)
    Items: array of TProxyHeaderValue; // immutable once captured
  end;

  /// process one remote content source for THttpProxyServer
  THttpProxyUrl = class(TSynPersistent)
  protected
    fSettings: THttpProxyUrlSettings;
    fOwner: THttpProxyServer;
    fSource: THttpProxySource;
    fAllowedIP6Loopback: boolean;
    fAlgos: THashAlgos; // may be in [hfMD5, hfSha1, hfSha256] range
    fAllowedIP4: TIp4SubNetDynArray;
    fRemoteUri: TUri;
    fFastCgi: TFastCgiAsyncConnections; // for hpsFastCgi
    fFastCgiRoot, fFastCgiPrefix: RawUtf8;
    fFastCgiExt: RawUtf8;       // e.g. '.php' from Settings.FastCgiIndex
    fFastCgiFolder: TFileName;  // fFastCgiRoot as local folder for FastCgiIndex
    fCgiCount: integer; // guarded by the proxy server CGI lock
    fCgiEnv: RawUtf8;
    fHeadCache: TSynDictionary; // THash160 / THeadCache
    fMemCache: TSynDictionary;  // THash160 / Content:RawByteString
    fHashCache: TSynDictionary; // name:RawUtf8 / hash[fAlgos]:TRawUtf8DynArray
    fReject: TUriMatch;
    fRemoteClient: IHttpClient;
    fOsSafe: TOSLightLock; // non-reentrant lock for fRemoteClient + file access
    fRequestPolicy, fResponsePolicy: TProxyHeaderPolicy;
    fAuthentication: THttpAuthBindings;
    fRequestCapture, fResponseCapture: TProxyHeaderCapturePlan;
    fRedirectTemplate: TProxyHeaderTemplate;
    fRedirectCapture: TProxyHeaderCapturePlan;
    function ReturnResponse(Ctxt: THttpServerRequest): cardinal;
    procedure ParseAllowedIPs;
    function IsAllowedPeer(Ctxt: THttpServerRequest): boolean;
    function Authorize(Ctxt: THttpServerRequest): cardinal;
    function AuthenticatedBinding(Ctxt: THttpServerRequest): PtrInt;
    function Authenticate(Ctxt: THttpServerRequest; Http: PHttpRequestContext;
      Early: boolean): cardinal;
    procedure SetRemoteClient;
    procedure BackgroundGet(Sender: TObject);
    function Rejected(const uri: TUriMatchName): boolean;
  public
    /// initialize this instance
    constructor Create(aSettings: THttpProxyUrlSettings;
      aOwner: THttpProxyServer); reintroduce;
    /// finalize this instance and its associated Settings
    destructor Destroy; override;
    /// return a local file content with proper fMemCache support
    function ReturnFile(ctxt: THttpServerRequestAbstract; const hash: THash160;
      const filename: TFileName; const uri: TUriMatchName; var size: Int64;
      lastmod: TUnixMSTime; var loginfo: PUtf8Char; canbecached: boolean = true): cardinal;
    /// return a file of the local folder of this Source, from its relative name
    // - name is decoded, safe and ending with #0: its SHA-256 is the cache key
    function ReturnLocalFile(ctxt: THttpServerRequestAbstract;
      const uri: TUriMatchName; name: PUtf8Char; namelen: PtrInt;
      var filename: TFileName; var hash: THash256Rec; var size: Int64;
      var loginfo: PUtf8Char): cardinal;
    /// compute the (probably cached) hash of a given URI resource
    function ReturnHash(ctxt: THttpServerRequestAbstract;
      const name: RawUtf8; var fn: TFileName): integer;
    /// perform a HTTP HEAD on the remote proxy URI using a shared connection
    procedure RemoteClientHead(const uri: TUri; const hash: THash160;
      var cache: THeadCache);
    /// perform a HTTP GET on the remote proxy URI using a shared connection
    function RemoteClientGet(const uri: TUri): RawByteString;
  published
    /// how this URI is implemented
    property Source: THttpProxySource
      read fSource;
    /// access to the associated (and owned) settings for this URI
    property Settings: THttpProxyUrlSettings
      read fSettings;
  end;

  THttpProxyServerFlag = (
    fUrlSet,
    fSettingsOwned,
    fHasLog,
    fHasCacheClean,
    fLocationRouting,
    fVirtualHosts);
  THttpProxyServerFlags = set of THttpProxyServerFlag;

  /// Exception class raised by THttpProxyServer
  EHttpProxyServer = class(ESynException);

  /// implements a HTTP server with forward proxy and caching
  THttpProxyServer = class(TSynPersistent)
  protected
    fSettings: THttpProxyServerSettings;
    fUrl: THttpProxyUrlObjArray;
    fLog: TSynLogClass;
    fFlags: THttpProxyServerFlags;
    fSources: THttpProxySources;
    fUrlOptions: THttpProxyUrlOptions; // consolidated from all fUrl[].Options
    fTempFilesTix: cardinal;
    fServer: THttpAsyncServer;
    fGC: TObjectDynArray;
    fPartials: THttpPartials;
    fHttpServerClass: THttpAsyncServerClass;
    fCredentialLock: TLightLock;
    fStreamBufferBytes: integer; // resolved once before route publication
    fCredentials: TNetTlsCredentials;
    fCgi: TCgiProcessDynArray;
    fCgiReservedBytes: Int64;
    fBackgroundCount: integer; // detached workers still referencing this proxy
    fCgiStopping: boolean;
    fCgiSafe: TOSLightLock; // guards registration, counts, budget and shutdown
    fTrustedNetworks: TIpSubNets; // immutable while serving
    function SelectCredential(const Name: RawUtf8; Context: PNetTlsContext;
      var Tls: INetTls): integer;
    procedure PrepareVirtualHosts;
    // load the credential before listening: an override may leave this slot
    // empty until it can publish a credential with ReloadHostCertificate
    procedure LoadHostCertificate(HostIndex: integer); virtual;
    // build a complete credential from staged files, with the host's mTLS policy
    procedure PrepareHostCredential(HostIndex: integer;
      const CertFile, KeyFile: TFileName; out Credential: TNetTlsCredential);
    // atomically swap the prepared generation; retain previous until unlocked
    procedure PublishHostCredential(HostIndex: integer;
      const Credential: TNetTlsCredential);
    procedure CompileTrustedProxies;
    function IsTrustedProxy(const Ip: TIpAddr): boolean;
    procedure ResolveRemoteIP(Connection: THttpAsyncServerConnection;
      const Headers: RawUtf8; var RemoteIP, ForwardedFor: RawUtf8);
    procedure CgiReap(Stop: boolean);
    procedure BackgroundFinished(Sender: TObject);
    function SetupTls(var tls: TNetTlsContext): boolean; virtual;
    procedure AfterServerStarted; virtual;
    function PrepareRoutes(CheckOnly: boolean): TUriRouter;
    procedure CheckListenAddress(const Address: RawUtf8);
    /// register initialized routes before publishing the replacement router
    procedure BuildRoutes(Router: TUriRouter); virtual;
    procedure OnIdle(Sender: TObject; NowTix: Int64);
    function PrepareResponseHeaders(Ctxt: THttpServerRequest;
      var Http: THttpRequestContext): boolean;
    /// execute a selected route on the regular request path
    function OnExecute(Ctxt: THttpServerRequestAbstract): cardinal; virtual;
    function OnAsyncRoute(Ctxt: THttpServerRequestAbstract): cardinal;
    function OnEarlyRequest(Ctxt: THttpServerRequestAbstract): cardinal; virtual;
    function OnEarlyExecute(Ctxt: THttpServerRequestAbstract): cardinal;
    function ExecuteRoute(Ctxt: THttpServerRequestAbstract; Early: boolean): cardinal;
    function OnGetHeadLocalFolder(Ctxt: THttpServerRequest; const Uri: TUriMatchName): cardinal;
    function OnGetHeadRemoteUri(Ctxt: THttpServerRequest; var Uri: TUriMatchName): cardinal;
    function OnAsyncProxy(Ctxt: THttpServerRequest; One: THttpProxyUrl;
      aFront: THttpAsyncServerConnection = nil): cardinal;
    function OnFastCgi(Ctxt: THttpServerRequest; const Uri: TUriMatchName): cardinal;
    function OnFastCgiIndex(Ctxt: THttpServerRequest; const Uri: TUriMatchName;
      One: THttpProxyUrl; var Path: TSynTempAdder): cardinal;
    function OnCgi(Ctxt: THttpServerRequest; const Uri: TUriMatchName): cardinal;
    procedure OnBackgroundDeleteDeprecated(Sender: TObject);
    procedure SetServer(var aOptions: THttpServerOptions); virtual;
  public
    /// initialize this forward proxy instance
    // - the supplied aSettings should be owned by the caller (e.g from a main
    // settings class instance) - if nil is supplied, this instance will setup
    // and own its own instance
    constructor Create(aSettings: THttpProxyServerSettings); reintroduce; virtual;
    /// finalize this class instance
    destructor Destroy; override;
    /// rebuild a configured host credential, then publish to future handshakes
    // - settings and the process-wide NewNetTls factory must remain stable
    // - serialize reload workers with each other and with server Start/Stop
    procedure ReloadHostCertificate(HostIndex: integer);
    /// validate the listener address, host credentials and route table
    // - only on a stopped proxy; opens no listener or upstream connection
    procedure CheckConfig; virtual;
    /// actually start the HTTP/HTTPS server
    // - you can specify a private key password if not already in Settings
    // - may raise some exceptions if the HTTP server cannot be started
    procedure Start(const aPrivateKeyPassword: SpiUtf8 = '');
    /// finalize the HTTP/HTTPS server
    procedure Stop;
    /// the local HTTP(S) asynchronous server
    property Server: THttpAsyncServer
      read fServer;
    /// the kind of definitions stored in Settings.Uri[]
    property Sources: THttpProxySources
      read fSources;
    /// access to the used settings
    property Settings: THttpProxyServerSettings
      read fSettings;
    /// access to the defined source URIs process, set between Start/Stop calls
    property Url: THttpProxyUrlObjArray
      read fUrl;
  end;

function ToText(hps: THttpProxySource): PShortString; overload;


implementation
uses
  mormot.net.ws.core;


{ ******************** FastCGI Asynchronous Client Connections }

procedure FastCgiAppendHeader(var Dest: TSynTempAdder;
  RecType: TFastCgiRecordType; ContentLen: PtrInt);
var
  h: PFastCgiHeader;
begin
  h := Dest.Add(SizeOf(h^));
  h^.Version := FCGI_VERSION_1;
  h^.RecType := RecType;
  h^.RequestID := $0100; // = 1 in network order: a single request per connection
  h^.ContentLen := bswap16(ContentLen);
  PWord(@h^.PaddingLen)^ := 0; // PaddingLen = Reserved = 0
end;

procedure FastCgiAppendLen(var Dest: TSynTempAdder; Len: PtrInt);
begin
  if Len < 128 then
    Dest.Add(AnsiChar(Len)) // lengths up to 127 are stored as a single byte
  else
    Dest.Add32BigEndian(cardinal(Len) or $80000000); // or as 31-bit
end;

procedure FastCgiAppendName(var Dest: TSynTempAdder;
  Name: PUtf8Char; NameLen, ValueLen: PtrInt);
begin // the caller should then append ValueLen bytes of value
  FastCgiAppendLen(Dest, NameLen);
  FastCgiAppendLen(Dest, ValueLen);
  Dest.Add(Name, NameLen);
end;

procedure FastCgiAppendParam(var Dest: TSynTempAdder;
  Name: PUtf8Char; NameLen: PtrInt; Value: PUtf8Char; ValueLen: PtrInt);
begin
  FastCgiAppendName(Dest, Name, NameLen, ValueLen);
  Dest.Add(Value, ValueLen);
end;

procedure FastCgiAppendParam(var Dest: TSynTempAdder;
  const Name, Value: RawUtf8);
begin
  FastCgiAppendName(Dest, pointer(Name), length(Name), length(Value));
  Dest.Add(Value);
end;

type
  {$ifdef USERECORDWITHMETHODS}
  TCgiParams = record
  {$else}
  TCgiParams = object
  {$endif USERECORDWITHMETHODS}
  public
    Dest: ^TSynTempAdder;
    Env: boolean;
    procedure AddName(Name: PUtf8Char; NameLen, ValueLen: PtrInt);
    procedure Add(Name: PUtf8Char; NameLen: PtrInt; Value: PUtf8Char;
      ValueLen: PtrInt); overload;
    procedure Add(const Name, Value: RawUtf8); overload;
    procedure AddPath(const Name, Folder: RawUtf8; Path: PUtf8Char;
      PathLen: PtrInt; Script: PFileName = nil);
    procedure AddHeaders(P, PEnd: PUtf8Char);
  end;

procedure TCgiParams.AddName(Name: PUtf8Char; NameLen, ValueLen: PtrInt);
begin
  if Env then
  begin
    Dest^.Add(Name, NameLen);
    Dest^.AddDirect('=');
  end
  else
    FastCgiAppendName(Dest^, Name, NameLen, ValueLen);
end;

procedure TCgiParams.Add(Name: PUtf8Char; NameLen: PtrInt; Value: PUtf8Char;
  ValueLen: PtrInt);
var
  nul: PUtf8Char;
begin
  AddName(Name, NameLen, ValueLen);
  if Env then
  begin
    nul := PosChar(Value, ValueLen, #0);
    if nul <> nil then
      ValueLen := nul - Value; // a value cannot start another environment entry
  end;
  Dest^.Add(Value, ValueLen);
  if Env then
    Dest^.Add(#0);
end;

procedure TCgiParams.Add(const Name, Value: RawUtf8);
begin
  Add(pointer(Name), length(Name), pointer(Value), length(Value));
end;

procedure TCgiParams.AddPath(const Name, Folder: RawUtf8; Path: PUtf8Char;
  PathLen: PtrInt; Script: PFileName);
var
  start: PtrInt;
begin
  AddName(pointer(Name), length(Name), length(Folder) + 1 + PathLen);
  start := Dest^.Size;
  Dest^.Add(Folder);
  Dest^.AddDirect('/');
  Dest^.Add(Path, PathLen);
  if Script <> nil then
    Script^ := NormalizeFileName(Utf8DecodeToString(
      PUtf8Char(Dest^.Buffer) + start, Dest^.Size - start));
  if Env then
    Dest^.Add(#0);
end;

procedure FastCgiAppendStream(var Dest: TSynTempAdder;
  RecType: TFastCgiRecordType; Content: PAnsiChar; ContentLen: PtrInt);
var
  n: PtrInt;
begin
  while ContentLen > 0 do
  begin
    n := ContentLen;
    if n > FCGI_MAXCONTENT then
      n := FCGI_MAXCONTENT;
    FastCgiAppendHeader(Dest, RecType, n);
    Dest.Add(Content, n);
    inc(Content, n);
    dec(ContentLen, n);
  end;
  FastCgiAppendHeader(Dest, RecType, 0); // a void record ends the stream
end;

procedure FastCgiAppendRequest(var Dest: TSynTempAdder;
  Params: PAnsiChar; ParamsLen: PtrInt; const Body: RawByteString);
var
  n: PtrInt;
begin
  // a single memory allocation, if any: each record has a 8 bytes header
  n := ParamsLen + length(Body);
  Dest.Prepare(n + (n div FCGI_MAXCONTENT + 6) * SizeOf(TFastCgiHeader));
  // frtBeginRequest
  FastCgiAppendHeader(Dest, frtBeginRequest, 8);
  Dest.Add16BigEndian(1); // role = FCGI_RESPONDER
  Dest.AddChars(#0, 6);   // flags = 0 i.e. no FCGI_KEEP_CONN, then 5 reserved
  // frtParams and frtStdIn streams
  FastCgiAppendStream(Dest, frtParams, Params, ParamsLen);
  FastCgiAppendStream(Dest, frtStdIn, pointer(Body), length(Body));
end;

const
  // special CGI/FastCGI and connection-specific HTTP response headers
  FCGI_NOHEADER =
    'CONTENT-LENGTH:|CONTENT-TYPE:|USER-AGENT:|PROXY:|';
  FCGI_CGIHEADER =
    'STATUS:|CONTENT-TYPE:|CONTENT-LENGTH:|LOCATION:|CONNECTION:|' +
    'TRANSFER-ENCODING:|KEEP-ALIVE:|PROXY-CONNECTION:|TE:|TRAILER:|' +
    'UPGRADE:|PROXY-AUTHENTICATE:|PROXY-AUTHORIZATION:|';
  PROXY_CGIHEADER = FCGI_CGIHEADER +
    'HOST:|USER-AGENT:|EXPECT:|REMOTEIP:|' +
    'FORWARDED:|X-FORWARDED-|X-REAL-IP:|X-CLIENT-IP:|' +
    'TRUE-CLIENT-IP:|CF-CONNECTING-IP:|CONTENT-ENCODING:|' +
    'X-REMOTE-IP:|X-SSL-|SSL-CLIENT-|CLIENT-CERT:|CLIENT-CERT-CHAIN:|';

procedure TCgiParams.AddHeaders(P, PEnd: PUtf8Char);
var
  len, n: PtrInt;
  c: AnsiChar;
  v: PUtf8Char;
  name: TByteToAnsiChar; // 'HTTP_' + the header name in upper case
begin // caller ensured P <> nil
  PCardinal(@name)^ := HTTP_32;
  name[4] := '_';
  repeat
    while P^ <= ' ' do
      if P^ <> #0 then
        inc(P) // ignore any kind of line feed or void line
      else
        exit;  // end of input
    len := BufferLineLength(P, PEnd);
    // check the HTTP headers which should not be sent as HTTP_* variables
    if IdemPCharSep(P, FCGI_NOHEADER) < 0 then
    begin
      // "Name-Two: value" is sent as HTTP_NAME_TWO = value
      n := 0;
      repeat
        c := NormToUpperAnsi7[P[n]];
        case c of
          'A' .. 'Z',
          '0' .. '9':
            ;
          '-':
            c := '_';
        else
          break; // ':' ends the name - '_' could be confused with '-'
        end;
        name[n + 5] := c;
        inc(n);
      until n = SizeOf(name) - 5;
      if (n <> 0) and
         (P[n] = ':') then
      begin
        v := P + n + 1;
        while v^ = ' ' do
          inc(v);
        Add(@name, n + 5, v, P + len - v);
      end;
    end;
    inc(P, len);
  until false;
end;

function FastCgiScriptLen(P: PUtf8Char; Len: PtrInt; const Ext: RawUtf8): PtrInt;
var
  s, e: PUtf8Char;
  script, extlen: PtrInt;
  dot: boolean;
begin
  // the script is the path up to its first segment with a dot, or ending with
  // Ext if supplied: returns 0 if there is no script, -1 if the path is unsafe
  result := -1;
  if P^ = '/' then
    exit; // should be below the root folder
  extlen := length(Ext);
  script := 0;
  dot := false;
  s := P; // start of the current segment
  e := P;
  repeat
    case e^ of
      '.':
        dot := true;
      ':',
      '\':
        exit; // no drive, stream or Windows path delimiter
      #0,
      '/':
        begin
          if (e - s = 2) and
             (PWord(s)^ = ord('.') + ord('.') shl 8) then
            exit; // no parent folder
          if dot and
             (script = 0) and
             ((extlen = 0) or
              ((e - s > extlen) and
               IdemPropNameU(Ext, e - extlen, extlen))) then
            script := e - P; // but continue to validate the PATH_INFO
          if e^ = #0 then
            break;
          s := e + 1;
        end;
    end;
    inc(e);
  until false;
  if e - P = Len then // no #0 within the path
    result := script;
end;

function CgiAppendParams(var Dest: TSynTempAdder;
  Ctxt: THttpServerRequestAbstract; const Root, UriPrefix, ServerPort: RawUtf8;
  Path: PUtf8Char; PathLen: PtrInt; Wsgi: boolean; const ScriptExt: RawUtf8;
  Script: PFileName): boolean;
var
  name, p: PUtf8Char;
  namelen, scriptlen, i: PtrInt;
  num: TTemp24;
  params: TCgiParams;
  tmp: TSynTempBuffer; // no heap allocation for a path up to 4KB
begin
  result := false;
  if (PathLen < 0) or
     ((PathLen = 0) and
      not Wsgi) then
    exit;
  // decode the path once, with no temporary RawUtf8 allocation
  name := nil;
  namelen := 0;
  scriptlen := 0;
  if PathLen <> 0 then
  begin
    tmp.Init(Path, PathLen);
    name := tmp.buf;
    namelen := DoUrlDecode(tmp.buf, tmp.buf, '+') - name;
    name[namelen] := #0;
    if Wsgi then
    begin
      // no filesystem lookup; still reject an encoded NUL in PATH_INFO
      if StrLen(name) <> namelen then
      begin
        tmp.Done;
        exit;
      end;
    end
    else
      scriptlen := FastCgiScriptLen(name, namelen, ScriptExt);
  end;
  if Wsgi or
     (scriptlen > 0) then
  begin
    params.Dest := @Dest;
    params.Env := Script <> nil;
    // the standard CGI/1.1 variables
    params.Add('GATEWAY_INTERFACE', 'CGI/1.1');
    params.Add('SERVER_SOFTWARE',   'mORMot2');
    params.Add('SERVER_PROTOCOL',   'HTTP/1.1');
    params.Add('REQUEST_METHOD',    Ctxt.Method);
    params.Add('REQUEST_URI',       Ctxt.Url);
    i := PosExChar('?', Ctxt.Url);
    if i = 0 then
      i := length(Ctxt.Url);
    params.Add('QUERY_STRING', 12,
      PUtf8Char(pointer(Ctxt.Url)) + i, length(Ctxt.Url) - i);
    if Wsgi then
    begin
      params.Add('SCRIPT_NAME', UriPrefix);
      if namelen <> 0 then
        params.AddPath('PATH_INFO', '', name, namelen)
      else if (length(Ctxt.Url) > length(UriPrefix)) and
              (Ctxt.Url[length(UriPrefix) + 1] = '/') then
        params.Add('PATH_INFO', '/')
      else
        params.Add('PATH_INFO', '');
    end
    else
    begin
      params.AddPath('SCRIPT_NAME',     UriPrefix, name, scriptlen);
      params.AddPath('SCRIPT_FILENAME', Root, name, scriptlen, Script);
      params.Add('DOCUMENT_ROOT', Root);
      if scriptlen < namelen then
        params.Add('PATH_INFO', 9,
          name + scriptlen, namelen - scriptlen);
    end;
    if Ctxt.RemoteIP = '' then // see RemoteIPLocalHostAsVoidInServers
      params.Add('REMOTE_ADDR', '127.0.0.1')
    else
      params.Add('REMOTE_ADDR', Ctxt.RemoteIP);
    i := length(Ctxt.Host);
    while (i > 0) and
          (Ctxt.Host[i] in ['0' .. '9']) do
      dec(i);
    if (i > 0) and
       (Ctxt.Host[i] = ':') then
      dec(i) // trim any :port
    else
      i := length(Ctxt.Host);
    params.Add('SERVER_NAME', 11, pointer(Ctxt.Host), i);
    params.Add('SERVER_PORT', ServerPort);
    if hsrHttps in Ctxt.ConnectionFlags then
      params.Add('HTTPS', 'on');
    if Ctxt.InContentType <> '' then
      params.Add('CONTENT_TYPE', Ctxt.InContentType);
    if Ctxt.InContent <> '' then
    begin
      p := pointer(StrUInt32(@num[23], length(Ctxt.InContent)));
      params.Add('CONTENT_LENGTH', 14, p, PUtf8Char(@num[23]) - p);
    end;
    if Ctxt.UserAgent <> '' then
      params.Add('HTTP_USER_AGENT', Ctxt.UserAgent);
    // each other request header as HTTP_NAME
    p := pointer(Ctxt.InHeaders);
    if p <> nil then
      params.AddHeaders(p, p + length(Ctxt.InHeaders));
    result := true;
  end;
  if PathLen <> 0 then
    tmp.Done;
end;

function FastCgiAppendParams(var Dest: TSynTempAdder;
  Ctxt: THttpServerRequestAbstract; const Root, UriPrefix, ServerPort: RawUtf8;
  Path: PUtf8Char; PathLen: PtrInt; Wsgi: boolean; const ScriptExt: RawUtf8): boolean;
begin
  result := CgiAppendParams(Dest, Ctxt, Root, UriPrefix, ServerPort, Path,
    PathLen, Wsgi, ScriptExt, nil);
end;

type
  // shared scratch state for CGI and proxy Connection header processing
  {$ifdef USERECORDWITHMETHODS}
  TCgiConnectionHeaders = record
  {$else}
  TCgiConnectionHeaders = object
  {$endif USERECORDWITHMETHODS}
  public
    Headers: TSynTempAdder; // uppercase NAME: entries separated by #10
    procedure Init;
    procedure Done;
    function Parse(P: PUtf8Char; Len: PtrInt): boolean;
    procedure Remove(var H: TSynTempAdder);
  end;
  PCgiConnectionHeaders = ^TCgiConnectionHeaders;

procedure TCgiConnectionHeaders.Init;
begin
  Headers.Store.Init;
end;

procedure TCgiConnectionHeaders.Done;
begin
  Headers.Store.Done;
end;

// parse a bounded, comma-separated list from an already validated field value
// - nil State only validates and rejects an X-Forwarded-For nomination
function ParseConnectionHeader(P: PUtf8Char; Len: PtrInt;
  State: PCgiConnectionHeaders): boolean;
var
  item, test, dest: PUtf8Char;
  n: PtrInt;
begin
  result := false;
  while (P <> nil) and
        (Len > 0) do
  begin
    n := GetNextItemBufferLen(P, Len, ',', item, {TrimValue=}true);
    if n = 0 then
      continue; // RFC 9110 list recipients ignore empty elements
    if not HttpTokenValid(item, n) then
      exit;
    // filter CGI metadata or necessary body metadata
    test := nil;
    case n of // fast per-length O(1) lookup
      6:
        test := 'Status';
      8:
        test := 'Location';
      12:
        test := 'Content-Type';
      14:
        test := 'Content-Length';
      16:
        test := 'Content-Encoding';
    end;
    if (test <> nil) and
        IdemPropNameUSameLenNotNull(test, item, n) then
      exit; // those are never connection options: reject
    if State = nil then
    begin
      if (n = 15) and
         IdemPChar(item, 'X-FORWARDED-FOR') then
        exit;
      continue; // resolution needs no scratch list of nominated names
    end;
    // store the uppercase name with its colon and a non-token separator
    dest := State^.Headers.Add(n + 2);
    UpperCopyBuffer(pointer(dest), pointer(item), n);
    dest[n] := ':'; // always at least two chars as expected by IdemPCharSep()
    dest[n + 1] := #10;
  end;
  result := true;
end;

function TCgiConnectionHeaders.Parse(P: PUtf8Char; Len: PtrInt): boolean;
begin
  result := ParseConnectionHeader(P, Len, @self);
end;

// all lines in H were validated and end in CRLF: compact in place only if needed
procedure TCgiConnectionHeaders.Remove(var H: TSynTempAdder);
var
  p, e, next, dest: PUtf8Char;
begin
  if (Headers.Size = 0) or
     (H.Size = 0) then
    exit;
  PAnsiChar(Headers.Prepare(1))^ := #0; // terminator for IdemPCharSep
  p := H.Buffer;
  e := p + H.Size;
  dest := p;
  while p < e do
  begin
    next := PosChar(p, e - p, #13) + 2; // each stored line ends in CRLF
    if IdemPCharSep(p, Headers.Buffer, #10) < 0 then
    begin
      if dest <> p then
        MoveFast(p^, dest^, next - p);
      inc(dest, next - p);
    end;
    p := next;
  end;
  H.Size := dest - PUtf8Char(H.Buffer);
end;

function FastCgiParseOutput(var Output: RawByteString; out Status: integer;
  var ContentType, Headers: RawUtf8): boolean;
var
  p, e, next, v, q, headerend: PUtf8Char;
  len, body, known: PtrInt;
  location: boolean;
  seen: set of 0..3;
  connection: TCgiConnectionHeaders;
  h: TSynTempAdder; // no heap allocation up to 4KB of headers
begin
  result := false;
  Status := 0;
  location := false;
  seen := [];
  body := -1;
  p := pointer(Output);
  e := p + length(Output);
  // limit the headers including the void line, but not the body
  headerend := p + MinPtrInt(length(Output), 64 shl 10);
  connection.Init;
  h.Init;
  try
    repeat
      if p >= headerend then
        break;
      // each line could end with LF or CRLF
      next := PosChar(p, headerend - p, #10);
      if next = nil then
        break; // missing void line or headers exceed 64KB
      len := next - p;
      inc(next);
      if (len <> 0) and
         (p[len - 1] = #13) then
        dec(len);
      if len = 0 then
      begin
        body := next - PUtf8Char(pointer(Output)); // void line = end of headers
        break;
      end;
      // parse this "Name: value" line
      v := PosChar(p, len, ':');
      // RFC 9110 field-name = token (no whitespace before the colon)
      if (v = nil) or
         not HttpTokenValid(p, v - p) then
        break;
      inc(v);
      while (v < p + len) and
            (v^ in [' ', #9]) do
        inc(v);
      // allow HTAB and obs-text, but not NUL, CR or other control characters
      q := v;
      while q < p + len do
      begin
        if ((q^ < ' ') and
            (q^ <> #9)) or
           (q^ = #127) then
          break;
        inc(q);
      end;
      if q <> p + len then
        break;
      known := IdemPCharSep(p, FCGI_CGIHEADER);
      if (known >= 0) and
         (known <= 3) then
      begin
        if byte(known) in seen then
          break; // duplicate singleton CGI header
        include(seen, known);
      end;
      case known of
        0: // STATUS:
          begin
            if (p + len - v < 3) or
               ((v + 3 < p + len) and
                not (v[3] in [' ', #9])) then
              break;
            Status := GetCardinal(v, v + 3);
            if (Status < 200) or
               (Status > 599) then
              break;
          end;
        1: // CONTENT-TYPE:
          begin
            if (v < p + len) and
               (v^ = '!') then
              break; // reserved for internal HTTP server responses
            FastSetString(ContentType, v, p + len - v);
          end;
        2: // CONTENT-LENGTH:
          ; // ignored: computed by the HTTP server from the actual body
        4: // CONNECTION:
          if not connection.Parse(v, p + len - v) then
            break;
        5: // TRANSFER-ENCODING:
          break; // CGI stdout is an entity body: we do not decode transfer-codings
        6..12: // remaining hop-by-hop headers
          ; // the front-end HTTP server owns these fields
      else
        begin
          if known = 3 then      // LOCATION:
            location := true;    // but still sent back to the HTTP client
          h.Add(p, len);         // whole header content
          h.AddDirect(#13, #10); // HTTP headers require CRLF
        end;
      end;
      p := next;
    until false;
    if Status = 0 then
      if location then
        Status := HTTP_FOUND
      else
        Status := HTTP_SUCCESS;
    if body < 0 then
      exit;
    // connection can nominate a field before or after its own header line
    connection.Remove(h);
    if h.Store.added <> 0 then // = h.Size
      dec(h.Store.added, 2);   // no CRLF after the last header
    FastSetString(Headers, h.Buffer, h.Size);
    if GetRefCount(Output) <> 1 then
      delete(Output, 1, body) // should never happen - but safe
    else
    begin
      next := PUtf8Char(pointer(Output)) + body; // Delphi W1036 false positive
      body := e - next;
      if body = 0 then
        FastAssignNew(Output)
      else
      begin
        MoveFast(next^, pointer(Output)^, body);
        FakeLength(Output, body); // truncate in Output with no allocation
      end;
    end;
    result := true;
  finally
    h.Store.Done;
    connection.Done;
  end;
end;

function IdemHeaderSep(h, up: PUtf8Char; l: PtrInt; append: AnsiChar;
  Normalize: boolean = true): PtrInt;
var
  c: AnsiChar;
  tmp: array[0..31] of AnsiChar; // need only the beginning of each header
begin
  result := -1;
  if l < 2 then
    exit;
  if l > high(tmp) - 1 then
  begin
    if not Normalize then
      exit; // exact matching, not prefix matching
    l := high(tmp) - 1;
  end;
  PWord(@tmp[l])^ := ord(append); // reserve two bytes for delimiter and #0
  repeat
    dec(l);
    c := h[l];
    if Normalize and
       (c = '_') then
      c := '-';
    tmp[l] := c;
  until l = 0;
  result := IdemPCharSep(@tmp, up);
end;

function ProxyHeaderNameEqual(const A, B: RawUtf8): boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := (length(A) = length(B)) and
            StrIEqual(pointer(A), pointer(B));
end;

// only end-to-end fields whose representation is the same on both HTTP
// transports can be configured. Reserve underscore aliases too: some upstream
// applications map both spellings to the same CGI environment variable
function ProxyHeaderNameAllowed(const Name: RawUtf8; Request: boolean): boolean;
var
  l: PtrInt;
begin
  result := false;
  l := length(Name); // already validated by CompileProxyHeaderPolicy
  if IdemHeaderSep(pointer(Name),
       'STATUS:|CONTENT-LENGTH:|CONTENT-TYPE:|CONTENT-ENCODING:|' +
       'ACCEPT-ENCODING:|CONNECTION:|TRANSFER-ENCODING:|KEEP-ALIVE:|' +
       'PROXY-CONNECTION:|TE:|TRAILER:|UPGRADE:|PROXY-AUTHENTICATE:|' +
       'PROXY-AUTHORIZATION:|PROXY:|HOST:|EXPECT:|REMOTEIP:|' +
       'FORWARDED:|X-FORWARDED-|X-REAL-IP:|X-CLIENT-IP:|' +
       'TRUE-CLIENT-IP:|CF-CONNECTING-IP:|X-REMOTE-IP:|X-SSL-|' +
       'SSL-CLIENT-|CLIENT-CERT:|CLIENT-CERT-CHAIN:|SEC-WEBSOCKET-|' +
       'DATE:|X-POWERED-BY:|CONTENT-RANGE:|ACCEPT-RANGES:|' +
       'LAST-MODIFIED:|WWW-AUTHENTICATE:|', l, ':') >= 0 then
    exit;
  result := (not Request) or
            (not ProxyHeaderNameEqual(Name, 'Server'));
end;

// only canonical names and their matching verified variable are allowed;
// no underscore aliases, arbitrary values, append or default operations
function ProxyTlsIdentityVariable(const Name: RawUtf8): TProxyHeaderVariable;
begin
  case IdemHeaderSep(pointer(Name),
         'X-SSL-AUTHENTICATED:|SSL-CLIENT-VERIFY:|X-SSL-CLIENT-VERIFY:|' +
         'X-SSL-CLIENT-DN:|SSL-CLIENT-S-DN:|X-SSL-CLIENT-S-DN:|' +
         'SSL-CLIENT-I-DN:|X-SSL-CLIENT-I-DN:|' +
         'X-SSL-CLIENT-SHA1:|SSL-CLIENT-FINGERPRINT:|X-SSL-CLIENT-FINGERPRINT:|' +
         'SSL-CLIENT-SERIAL:|X-SSL-CLIENT-SERIAL:|',
         length(Name), ':', {Normalize=}false) of
    0..2:
      result := phvSslClientVerify;
    3..5:
      result := phvSslClientSubject;
    6..7:
      result := phvSslClientIssuer;
    8..10:
      result := phvSslClientFingerprint;
    11..12:
      result := phvSslClientSerial;
  else
    result := phvLiteral;
  end;
end;

// remove all spellings which a downstream consumer might map to X-Remote-IP
procedure ProxyStripRemoteIP(var Headers: RawUtf8);
var
  p, e, next, kept, last: PUtf8Char;
  h: TSynTempAdder;
begin
  p := pointer(Headers);
  if p = nil then
    exit;
  e := p + length(Headers);
  kept := p;
  last := nil;
  h.Init;
  while p < e do
  begin
    next := PosChar(p, e - p, #10);
    if next = nil then
      next := e
    else
      inc(next);
    if (next - p >= 12) and
       (p[0] in ['x', 'X']) and
       (p[1] in ['-', '_']) and
       (IdemPCharSep(p + 2, 'REMOTE-IP:|REMOTE_IP:|') >= 0) then
    begin
      if p > kept then
      begin
        h.Add(kept, p - kept);
        last := p;
      end;
      kept := next;
    end;
    p := next;
  end;
  if kept <> pointer(Headers) then
  begin
    if e > kept then
      h.Add(kept, e - kept)
    else if (last <> nil) and
            (e[-1] <> #10) then
    begin
      dec(h.Store.added); // strip LF before the removed final field(s)
      if (h.Store.added > 0) and
         (last[-2] = #13) then
        dec(h.Store.added);
    end;
    h.Done(Headers);
  end
  else
    h.Store.Done; // keep Headers untouched
end;

const
  PROXY_HEADER_VARIABLE: array[TProxyHeaderVariable] of RawUtf8 = (
    '', 'remote_addr', 'realip_remote_addr', 'http_host', 'scheme',
    'request_uri', 'request_path', 'request_method', 'strip_prefix',
    'remote_user', 'auth_scheme', 'ssl_client_verify', 'ssl_client_s_dn',
    'ssl_client_i_dn', 'ssl_client_fingerprint', 'ssl_client_serial', '');

procedure CompileProxyHeaderTemplate(const Value, Name: RawUtf8;
  var Capture: TProxyHeaderCapturePlan; out Parts: TProxyHeaderTemplate);
var
  i, j, k, n: PtrInt;
  v: TProxyHeaderVariable;
  literal, token, field: RawUtf8;
  braced: boolean;

  procedure Add(Kind: TProxyHeaderVariable; const Text: RawUtf8);
  var
    count, slot: PtrInt;
  begin
    count := length(Parts);
    SetLength(Parts, count + 1);
    if Kind = phvLiteral then
    begin
      Parts[count].ValueIndex := -1;
      Parts[count].Text := Text;
      exit;
    end;
    // deduplicate all references within this policy at startup, including
    // differently cased $http_* names which have been uppercased already
    slot := 0;
    while slot < length(Capture) do
      if (Capture[slot].Kind = Kind) and
         (Capture[slot].UpperName = Text) then
        break
      else
        inc(slot);
    if slot = length(Capture) then
    begin
      SetLength(Capture, slot + 1);
      Capture[slot].Kind := Kind;
      Capture[slot].UpperName := Text;
    end;
    Parts[count].ValueIndex := slot;
  end;

begin
  Parts := nil;
  if HasControlChars(pointer(Value), length(Value)) or
     (PosExChar(#127, Value) <> 0) then
    EHttpProxyServer.RaiseUtf8('Control character in header %', [Name]);
  i := 1;
  k := length(Value);
  while i <= k do
  begin
    if Value[i] <> '$' then
    begin
      j := i;
      repeat
        inc(i);
      until (i > k) or
            (Value[i] = '$');
      Append(literal, copy(Value, j, i - j));
      continue;
    end;
    inc(i); // skip the dollar
    if (i <= k) and
       (Value[i] = '$') then
    begin
      Append(literal, copy(Value, i, 1));
      inc(i);
      continue;
    end;
    if literal <> '' then
    begin
      Add(phvLiteral, literal);
      literal := '';
    end;
    braced := (i <= k) and
              (Value[i] = '{');
    if braced then
      inc(i);
    j := i;
    if (i > k) or
       not (Value[i] in ['A'..'Z', 'a'..'z', '_']) then
      EHttpProxyServer.RaiseUtf8('Invalid header variable in %', [Name]);
    repeat
      inc(i);
    until (i > k) or
          not (Value[i] in ['A'..'Z', 'a'..'z', '0'..'9', '_']);
    token := copy(Value, j, i - j);
    if braced then
    begin
      if (i > k) or
         (Value[i] <> '}') then
        EHttpProxyServer.RaiseUtf8('Invalid braced header variable in %', [Name]);
      inc(i);
    end;
    v := phvClientIP;
    while (v < phvHttpHeader) and
          (PROXY_HEADER_VARIABLE[v] <> token) do
      inc(v);
    if v <> phvHttpHeader then
      Add(v, '')
    else if (length(token) > 5) and
            StartWithExact(token, 'http_') then
    begin
      // nginx-style $http_user_agent -> precompiled USER-AGENT:
      field := StringReplaceChars(copy(token, 6, MaxInt), '_', '-');
      n := length(field);
      if (n > 248) or
         // keep the same accepted name lengths as GetHeader()
         not HttpTokenValid(pointer(field), n) then
        EHttpProxyServer.RaiseUtf8(
          'Invalid HTTP header variable % in %', [token, Name]);
      Add(phvHttpHeader, UpperCaseU(field) + ':');
    end
    else
      EHttpProxyServer.RaiseUtf8('Unknown header variable % in %', [token, Name]);
  end;
  if literal <> '' then
    Add(phvLiteral, literal);
end;

procedure CompileProxyHeaderPolicy(const Value: variant; Request: boolean;
  const Path: RawUtf8; out Policy: TProxyHeaderPolicy;
  out Capture: TProxyHeaderCapturePlan);
var
  fields, values: PDocVariantData;
  i, j: PtrInt;
  name, str: RawUtf8;
  rule: PProxyHeaderRule;
  identity: TProxyHeaderVariable;
begin
  Policy := nil;
  Capture := nil;
  if VarIsEmptyOrNull(Value) then
    exit;
  if not _SafeObject(Value, fields) then
    EHttpProxyServer.RaiseUtf8('Expected header policy object for %', [Path]);
  if fields^.Count > 256 then // static max size of seenindexes: set of byte
    EHttpProxyServer.RaiseUtf8('Too many header rules for %', [Path]);
  SetLength(Policy, fields^.Count);
  rule := pointer(Policy);
  for i := 0 to fields^.Count - 1 do
  begin
    name := fields^.Names[i];
    rule.Operation := phoSet;
    if name <> '' then
      case name[1] of
        '+':
          rule.Operation := phoAppend;
        '?':
          rule.Operation := phoDefault;
      end;
    if rule.Operation <> phoSet then
      delete(name, 1, 1);
    if (name = '') or
       (name[1] in ['+', '?']) or
       not HttpTokenValid(pointer(name), length(name)) then
      EHttpProxyServer.RaiseUtf8('Invalid header % for %', [name, Path]);
    identity := phvLiteral;
    if not ProxyHeaderNameAllowed(name, Request) then
    begin
      if Request and
         (rule.Operation = phoSet) then
        identity := ProxyTlsIdentityVariable(name);
      if identity = phvLiteral then
        EHttpProxyServer.RaiseUtf8('Reserved header % for %', [name, Path]);
    end;
    for j := 0 to i - 1 do
      if ProxyHeaderNameEqual(name, Policy[j].Name) then
        EHttpProxyServer.RaiseUtf8('Duplicate header % for %', [name, Path]);
    rule.Name := name;
    // server has a transport-generated fallback; only set/remove are defined
    // for it; never synthesize duplicate or order-dependent Server fields
    if (rule.Operation <> phoSet) and
       ProxyHeaderNameEqual(name, 'Server') then
      EHttpProxyServer.RaiseUtf8('Server only supports set or remove for %', [Path]);
    if VarIsEmptyOrNull(fields^.Values[i]) then
    begin
      if rule.Operation <> phoSet then
        EHttpProxyServer.RaiseUtf8('Append/default requires a value for header %', [name]);
      inc(rule);
      continue;
    end;
    if VariantToUtf8(fields^.Values[i], str) then
    begin
      SetLength(rule.Values, 1);
      CompileProxyHeaderTemplate(str, name, Capture, rule.Values[0]);
    end
    else if _SafeArray(fields^.Values[i], values) then
    begin
      if (values^.Count = 0) and
         (rule.Operation <> phoSet) then
        EHttpProxyServer.RaiseUtf8('Append/default requires a value for header %', [name]);
      SetLength(rule.Values, values^.Count);
      for j := 0 to values^.Count - 1 do
        if not VariantToUtf8(values^.Values[j], str) then
          EHttpProxyServer.RaiseUtf8('Expected string array for header %', [name])
        else
          CompileProxyHeaderTemplate(str, name, Capture, rule.Values[j]);
    end
    else
      EHttpProxyServer.RaiseUtf8(
        'Expected string, null or string array for header %', [name]);
    if (identity <> phvLiteral) and
       (length(rule.Values) <> 0) then
      if (length(rule.Values) <> 1) or
         (length(rule.Values[0]) <> 1) or
         (rule.Values[0][0].ValueIndex < 0) or
         (Capture[rule.Values[0][0].ValueIndex].Kind <> identity) then
        EHttpProxyServer.RaiseUtf8('Expected $% or null for header %',
          [PROXY_HEADER_VARIABLE[identity], name]);
    inc(rule);
  end;
end;

procedure CaptureProxyHeaderValues(Ctxt: THttpServerRequest;
  const Capture: TProxyHeaderCapturePlan; var Values: TProxyHeaderValues);
var
  route: THttpProxyUrl;
  front: THttpAsyncServerConnection;
  item: ^TProxyHeaderCapture;
  dest: ^TProxyHeaderValue;
  i, q, n: PtrInt;
  state: set of (certloaded, verified);
  cert: TNetTlsClientCertificate; // for phvSslClientVerify..phvSslClientSerial
begin
  // fresh managed record: the compiler knows the exact number of distinct
  // values; no template traversal or incremental allocation on the hot path
  if Capture = nil then
    exit;
  state := [];
  n := length(Capture);
  SetLength(Values.Items, n);
  item := pointer(Capture);
  dest := pointer(Values.Items);
  for i := 0 to n - 1 do
  begin
    case item^.Kind of
      phvClientIP:
        begin
          dest^.Ref := Ctxt.RemoteIP;
          if dest^.Ref = '' then
            dest^.Ref := IP4local;
        end;
      phvRemoteIP,
      phvHost:
        if Ctxt.Connection is THttpAsyncServerConnection then
        begin
          front := THttpAsyncServerConnection(Ctxt.Connection);
          if item^.Kind = phvHost then
            dest^.Ref := front.Http.Host
          else
            front.GetPeerIP(dest^.Ref);
        end;
      phvScheme:
        if hsrSecured in Ctxt.ConnectionFlags then
          dest^.Ref := 'https'
        else
          dest^.Ref := 'http';
      phvUri,
      phvPath:
        dest^.Ref := Ctxt.Url;
      phvMethod:
        dest^.Ref := Ctxt.Method;
      phvStripPrefix:
        begin
          route := Ctxt.RouteOpaque;
          if route <> nil then
            dest^.Ref := route.fFastCgiPrefix;
        end;
      phvRemoteUser,
      phvAuthScheme:
        begin
          route := Ctxt.RouteOpaque;
          if route <> nil then
          begin
            q := route.AuthenticatedBinding(Ctxt);
            if q >= 0 then
              if item^.Kind = phvRemoteUser then
                dest^.Ref := Ctxt.AuthenticatedUser
              else
                dest^.Ref := route.fAuthentication[q].Scheme;
          end;
        end;
      phvSslClientVerify .. phvSslClientSerial:
        begin
          dest^.OmitEmpty := true;
          if (hsrSecured in Ctxt.ConnectionFlags) and
             (Ctxt.Connection is THttpAsyncServerConnection) then
          begin
            if not (certloaded in state) then
            begin
              include(state, certloaded); // fill cert once
              front := THttpAsyncServerConnection(Ctxt.Connection);
              if front.VerifiedClientCertificate(@cert) then
                include(state, verified);
            end;
            if not (verified in state) then
            begin
              if item^.Kind = phvSslClientVerify then
                dest^.Ref := 'NONE';
            end
            else
              case item^.Kind of
                phvSslClientVerify:
                  dest^.Ref := 'SUCCESS';
                phvSslClientSubject:
                  if not HasControlChars(pointer(cert.Subject), length(cert.Subject)) then
                    dest^.Ref := cert.Subject;
                phvSslClientFingerprint:
                  dest^.Ref := Sha1(cert.Der);
                phvSslClientIssuer:
                  if not HasControlChars(pointer(cert.Issuer), length(cert.Issuer)) then
                    dest^.Ref := cert.Issuer;
                phvSslClientSerial:
                  dest^.Ref := cert.Serial;
              end;
          end;
        end;
      phvHttpHeader:
        begin
          // look up the original field without allocating a separate string:
          // Ctxt owns the source during capture; retain the shared buffer
          // before returning any non-empty slice to the async exchange
          dest^.Text := FindNameValuePointer(pointer(Ctxt.InHeaders),
            pointer(item^.UpperName), dest^.Len);
          if dest^.Text = nil then
            dest^.Len := 0 // FindNameValuePointer leaves length undefined
          else if dest^.Len = 0 then
            dest^.Text := nil // no reference required for an empty value
          else if Values.Headers = '' then
            Values.Headers := Ctxt.InHeaders;
        end;
    end;
    if item^.Kind <> phvHttpHeader then
    begin
      dest^.Text := pointer(dest^.Ref);
      dest^.Len := length(dest^.Ref);
      if item^.Kind = phvPath then
      begin
        q := PosExChar('?', dest^.Ref);
        if q <> 0 then
          dest^.Len := q - 1; // slice the retained URI; no copy-on-write
      end;
    end;
    inc(dest);
    inc(item);
  end;
end;

function ProxyPolicyFind(const Policy: TProxyHeaderPolicy;
  Name: PUtf8Char; Len: PtrInt): PtrInt;
var
  rule: PProxyHeaderRule;
begin
  rule := pointer(Policy);
  if Len > 0 then
    for result := 0 to length(Policy) - 1 do
      if (length(rule^.Name) = Len) and
         (StrILNotNil(Name, pointer(rule^.Name), @NormToUpperAnsi7, Len) = Len) then
        exit
      else
        inc(rule);
  result := -1;
end;

// expand the same immutable template for a header value or a redirect target
function ExpandProxyHeaderTemplate(const Template: TProxyHeaderTemplate;
  const Values: TProxyHeaderValues; Rule: PProxyHeaderRule;
  var Headers: TSynTempAdder): boolean;
var
  k, n: PtrInt;
  part: ^TProxyHeaderPart;
  src: ^TProxyHeaderValue;
begin
  result := false;
  // a nil template is an empty value, not a removed header
  if Rule <> nil then
  begin
    if (length(Template) = 1) and
       (Template[0].ValueIndex >= 0) then
    begin
      src := @Values.Items[Template[0].ValueIndex];
      if src^.OmitEmpty and
         (src^.Len = 0) then
      begin
        result := true;
        exit; // do not send an unavailable certificate identity field
      end;
    end;
    Headers.Add(Rule^.Name);
    Headers.AddDirect(':', ' ');
  end;
  part := pointer(Template);
  for k := 1 to length(Template) do
  begin
    n := part^.ValueIndex;
    if n < 0 then
      Headers.Add(part^.Text)
    else
    begin
      src := @Values.Items[n];
      if HasControlChars(src.Text, src.Len) or
         (ByteScanIndex(pointer(src.Text), src.Len, 127) >= 0) then
        exit;
      Headers.Add(src.Text, src.Len);
    end;
    inc(part);
  end;
  if Rule <> nil then
    Headers.AddDirect(#13, #10);
  result := true;
end;

function ProxyHostPattern(const Host: RawUtf8): RawUtf8;
var
  i: PtrInt;
  name, port: RawUtf8;
begin
  result := UpperCaseU(Host);
  if Host = '' then
    exit;
  if Host[1] = '[' then
  begin
    if not HttpParseHostAuthority(Host, name, port) or
       (port <> '') then
      EHttpProxyServer.RaiseUtf8('Invalid host pattern %', [Host]);
  end
  else
    for i := 1 to length(Host) do
      if not (Host[i] in ['a'..'z', 'A'..'Z', '0'..'9', '.', '-', '_', '*', '?']) then
        EHttpProxyServer.RaiseUtf8('Invalid host pattern %', [Host]);
end;

// keep the redirect authority fixed by configuration: a template may start
// its path directly with $request_uri or $request_path after that authority
function ProxyRedirectValid(const Value: RawUtf8; IsTemplate: boolean): boolean;
var
  i, first, n: PtrInt;
  tail, host, port: RawUtf8;
begin
  result := false;
  n := length(Value);
  if n = 0 then
    exit;
  for i := 1 to n do
    if (Value[i] <= ' ') or
       (Value[i] >= #127) or
       (Value[i] = '\') then
      exit;
  if Value[1] = '/' then
  begin
    result := (n = 1) or
              (Value[2] <> '/'); // never a network-path reference
    exit;
  end;
  if IdemPChar(pointer(Value), 'HTTPS://') then
    first := 9
  else if IdemPChar(pointer(Value), 'HTTP://') then
    first := 8
  else
    exit;
  i := first;
  while (i <= n) and not (Value[i] in ['/', '?', '#', '$']) do
    inc(i);
  if (i <= n) and
     (Value[i] = '$') then
  begin
    if not IsTemplate then
      exit;
    tail := copy(Value, i, MaxInt);
    if not (StartWithExact(tail, '$request_uri') or
            StartWithExact(tail, '${request_uri}') or
            StartWithExact(tail, '$request_path') or
            StartWithExact(tail, '${request_path}')) then
      exit;
  end;
  result := HttpParseHostAuthority(copy(Value, first, i - first), host, port);
end;

procedure CompileProxyReturn(Settings: THttpProxyUrlSettings;
  const ResponsePolicy: TProxyHeaderPolicy; out Template: TProxyHeaderTemplate;
  out Capture: TProxyHeaderCapturePlan);
begin
  Template := nil;
  Capture := nil;
  if (Settings.ReturnStatus = 0) and
     (Settings.Redirect = '') then
    exit;
  if (Settings.Source <> '') or
     (hpoReverseProxy in Settings.Options) or
     Assigned(Settings.OnRequest) then
    EHttpProxyServer.RaiseUtf8('Return/redirect cannot use a source for %',
      [Settings.Path]);
  if Settings.Redirect = '' then
  begin
    if (Settings.ReturnStatus < 400) or
       (Settings.ReturnStatus > 599) then
      EHttpProxyServer.RaiseUtf8('Invalid return-status for %', [Settings.Path]);
  end
  else
  begin
    case Settings.ReturnStatus of
      0, 301, 302, 303, 307, 308: ;
    else
      EHttpProxyServer.RaiseUtf8('Invalid redirect status for %', [Settings.Path]);
    end;
    if not ProxyRedirectValid(Settings.Redirect, true) then
      EHttpProxyServer.RaiseUtf8('Invalid redirect target for %', [Settings.Path]);
    if ProxyPolicyFind(ResponsePolicy, 'Location', 8) >= 0 then
      EHttpProxyServer.RaiseUtf8('Redirect owns Location for %', [Settings.Path]);
    CompileProxyHeaderTemplate(Settings.Redirect, 'Location', Capture, Template);
  end;
end;

// set/remove, append or default, preserving the order of retained lines:
// - a default tests field presence, even if its value is empty
// - result is transactional: a failed expansion cannot leak a partial header block
function ApplyProxyHeaderPolicy(const Policy: TProxyHeaderPolicy;
  const Values: TProxyHeaderValues; MaxBytes: integer; var Headers: RawUtf8): boolean;
var
  p, e, next, colon, v: PUtf8Char;
  n, i, j: PtrInt;
  rule: PProxyHeaderRule;
  template: PProxyHeaderTemplate;
  seen: boolean;
  edited: TSynTempAdder;
  seenindexes: set of byte; // per request, never mutate the compiled policy
label
  bad;
begin
  result := true;
  if Policy = nil then
    exit;
  result := false;
  if length(Headers) > MaxBytes then
    exit;
  inc(MaxBytes, 2); // final CRLF is trimmed below
  seen := false;
  edited.Init;
  p := pointer(Headers);
  e := p + length(Headers);
  while p < e do
  begin
    next := PosChar(p, e - p, #10);
    if next = nil then
      next := e;
    n := next - p;
    if (n > 0) and
       (p[n - 1] = #13) then
      dec(n);
    // local custom headers can have a trailing CRLF. Ignore empty lines
    if n > 0 then
    begin
      colon := PosChar(p, n, ':');
      if (colon = nil) or
         not HttpTokenValid(p, colon - p) then
        goto bad;
      v := colon + 1;
      while v < p + n do
      begin
        if ((v^ < ' ') and
            (v^ <> #9)) or
           (v^ = #127) then
          goto bad;
        inc(v);
      end;
      i := ProxyPolicyFind(Policy, p, colon - p);
      if (i >= 0) and
         (Policy[i].Operation = phoDefault)  then
      begin
        if not seen then
        begin
          FillCharFast(seenindexes, SizeOf(seenindexes), 0); // 32 bytes once
          seen := true;
        end;
        include(seenindexes, byte(i));
      end;
      if (i < 0) or
         (Policy[i].Operation <> phoSet) then
      begin
        edited.Add(p, n);
        edited.AddDirect(#13, #10);
        if edited.Size > MaxBytes then
          goto bad;
      end;
    end;
    p := next;
    if p < e then
      inc(p);
  end;
  rule := pointer(Policy);
  for i := 0 to length(Policy) - 1 do
  begin
    if not ((rule^.Operation = phoDefault) and
            seen and
            (byte(i) in seenindexes)) then
    begin
      template := pointer(rule^.Values);
      for j := 1 to length(rule^.Values) do
        if (not ExpandProxyHeaderTemplate(template^, Values, rule, edited)) or
           (edited.Size > MaxBytes) then
          goto bad
        else
          inc(template)
    end;
    inc(rule);
  end;
  if edited.Store.added > 2 then
    dec(edited.Store.added, 2); // trim the ending #13#10
  edited.Done(headers); // replace on success
  result := true;
  exit;
bad:
  edited.Store.Done;
end;

type
  TProxyHeaderFlags = set of (
    phRequest, phStripIdentity, phEncoding);

  // one header processing context: filter, optionally edit, then validate again
  // - kept by an exchange for its response policy, or on the stack for startup
  {$ifdef USERECORDWITHMETHODS}
  TProxyHeaderContext = record
  {$else}
  TProxyHeaderContext = object
  {$endif USERECORDWITHMETHODS}
  private
    fEdited, fEncoding, fBeforeEncoding: RawUtf8;
    fPolicy: TProxyHeaderPolicy;
    fValues: TProxyHeaderValues;
    function Filter(const Source: RawUtf8; var Dest: RawUtf8;
      Flags: TProxyHeaderFlags): boolean;
  public
    Method, Url, Headers, UpstreamHost: RawUtf8;
    MaxHeaderBytes, Status: integer;
    Event: TOnHttpProxyHeaders;
    procedure InitEvent(Ctxt: THttpServerRequest; const aEvent: TOnHttpProxyHeaders;
      const aPolicy: TProxyHeaderPolicy; const aValues: TProxyHeaderValues);
    function ErrorHeaders: RawUtf8;
    function Parse(const Source: RawUtf8; Flags: TProxyHeaderFlags): boolean;
    function Route(const Source: RawUtf8; Flags: TProxyHeaderFlags;
      Ctxt: THttpServerRequest = nil;
      const OnRequest: TOnHttpProxyRequestHeaders = nil): boolean;
  end;

  // owned by the physical frontend, not by an individual request
  THttpProxyAffinity = class
    Owner: TAsyncConnections;
    Handle: TConnectionAsyncHandle;
    Origin: RawUtf8;
    function OnIdle(Connection: TAsyncConnection;
      nowsec: TAsyncConnectionSec): boolean;
    destructor Destroy; override;
  end;

  THttpProxyUpstream = class
  public
    Policy: TProxyHeaderContext;
    Server: THttpAsyncServer;
    Handle: TConnectionAsyncHandle;
    Limit, BufferSize: integer;
    StreamResponse, Affinity, SendRemoteIPResponseHeader: boolean;
    RequestPipe, Pipe: TAsyncPipeStream;
    PendingUri: TUri;
    PendingMethod, PendingHeaders, PendingHost, PendingType, PendingUpgrade: RawUtf8;
    PendingBody: RawByteString;
    PendingLength: Int64;
    WebSocketAccept: TShort31;
    Progress: Int64;
    ProgressSec: TAsyncConnectionSec;
    function OnIdle(Connection: TAsyncConnection;
      nowsec: TAsyncConnectionSec): boolean;
    procedure Reuse(Connection: THttpAsyncClientConnection);
    procedure SendResponse(const Content, ContentType: RawUtf8;
      Status: cardinal; const Headers: RawUtf8; Close: boolean);
    function StartUpgrade(Connection: THttpAsyncClientConnection): boolean;
    destructor Destroy; override;
    function StartResponse(Connection: THttpAsyncClientConnection): boolean;
    function OnState(Sender: TObject; State: TOnHttpClientState;
      Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
  end;

  // synchronous preparation only: no request or route pointer survives Start
  {$ifdef USERECORDWITHMETHODS}
  TAsyncProxyRequest = record
  {$else}
  TAsyncProxyRequest = object
  {$endif USERECORDWITHMETHODS}
  public
    Ctxt: THttpServerRequest;
    Settings: THttpProxyUrlSettings;
    Route: THttpProxyUrl; // used only during synchronous Start
    RequestValues, ResponseValues: TProxyHeaderValues;
    Server: THttpAsyncServer;
    Limit: integer;
    Remote: TUri;
    Head: TProxyHeaderContext;
    function Start(var Upstream: TUri; const UpstreamHeaders: RawUtf8;
      Front: THttpAsyncServerConnection = nil): cardinal;
    function StartRoute(One: THttpProxyUrl;
      Front: THttpAsyncServerConnection): cardinal;
  end;


{ TProxyHeaderContext }

procedure TProxyHeaderContext.InitEvent(Ctxt: THttpServerRequest;
  const aEvent: TOnHttpProxyHeaders; const aPolicy: TProxyHeaderPolicy;
  const aValues: TProxyHeaderValues);
begin
  Event := aEvent;
  fPolicy := aPolicy; // ref-counted immutable array, no route pointer retained
  if fPolicy <> nil then
    fValues := aValues; // immutable managed strings/arrays, not a request pointer
  if Assigned(Event) then
  begin
    Method := Ctxt.Method;
    Url := Ctxt.Url;
  end
  else
  begin
    Method := '';
    Url := '';
  end;
end;

function TProxyHeaderContext.ErrorHeaders: RawUtf8;
begin
  result := '';
  // gateway failures have no upstream headers or callback to edit: an invalid
  // expansion must not prevent the original safe error from being sent
  ApplyProxyHeaderPolicy(fPolicy, fValues, MaxHeaderBytes, result);
end;

function TProxyHeaderContext.Filter(const Source: RawUtf8; var Dest: RawUtf8;
  Flags: TProxyHeaderFlags): boolean;
var
  p, e, next, colon, v: PUtf8Char;
  len, kind: PtrInt;
  name: RawUtf8;
  connection: TCgiConnectionHeaders; // stack-local options buffer
  f: set of (keep, hostseen, encoded);
  h: TSynTempAdder;
begin
  result := false;
  f := [];
  Dest := '';
  fEncoding := '';
  p := pointer(Source);
  e := p + length(Source);
  connection.Init;
  h.Init;
  try
    while p < e do
    begin
      next := PosChar(p, e - p, #10);
      if next = nil then
        next := e;
      len := next - p;
      if next < e then
        inc(next);
      if (len <> 0) and
         (p[len - 1] = #13) then
        dec(len);
      colon := PosChar(p, len, ':');
      if (colon = nil) or
         not HttpTokenValid(p, colon - p) then
        exit;
      v := colon + 1;
      while v < p + len do
      begin
        if ((v^ < ' ') and
            (v^ <> #9)) or
           (v^ = #127) then
          exit;
        inc(v);
      end;
      exclude(f, keep);
      kind := IdemPCharSep(p, PROXY_CGIHEADER);
      if ([phRequest, phStripIdentity] <= Flags) and
         (PosChar(p, colon - p, '_') <> nil) then
      begin
        // CGI applications can see both underscores and hyphens as underscores
        FastSetString(name, p, colon - p + 1);
        name := StringReplaceChars(name, '_', '-');
        case IdemPCharSep(pointer(name), PROXY_CGIHEADER) of
          16..22,
          24..28:
            kind := 17; // strip incoming identity aliases too
        end;
      end;
      case kind of
        0:
          include(f, keep); // CGI Status
        1..2, // content type and length are handled separately
        5..12:
          ; // framing/hop-by-hop fields are generated per hop
        4:
          if not connection.Parse(colon + 1, p + len - colon - 1) then
            exit;
        13:
          if phRequest in Flags then
          begin
            if hostseen in f then
              exit; // do not forward ambiguous client authorities
            include(f, hostseen);
          end
          else
            include(f, keep); // upstream Host is handled separately
        14:
          include(f, keep); // preserve User-Agent
        15, 16:
          if phRequest in Flags then // Expect, RemoteIP
            exclude(f, keep)
          else
            include(f, keep);
        17..22,
        24..28:
          // never forward client-supplied identity assertions if phStripIdentity
          if [phRequest, phStripIdentity] * Flags = [phRequest, phStripIdentity] then
            exclude(f, keep)
          else
            include(f, keep);
        23: // Content-Encoding
          begin
            f := f + [keep, encoded];
            if phEncoding in Flags then
            begin
              Append(fEncoding, p, len);
              Append(fEncoding, #13#10);
            end;
          end;
      else
        include(f, keep); // Location and any other end-to-end header
      end;
      if keep in f then
      begin
        h.Add(p, len);
        h.AddDirect(#13, #10);
      end;
      p := next;
    end;
    connection.Remove(h);
    if h.Size > 0 then
      FastSetString(Dest, h.Buffer, h.Size - 2);
    // never detach an encoding from its body via a Connection option
    result := not (encoded in f) or
              (FindNameValue(pointer(Dest), 'CONTENT-ENCODING:') <> nil);
  finally
    connection.Done;
    h.Store.Done;
  end;
end;

function TProxyHeaderContext.Parse(const Source: RawUtf8;
  Flags: TProxyHeaderFlags): boolean;
begin
  result := Filter(Source, Headers, Flags);
end;

// use the resolved async metadata, never the incoming forwarding headers:
// an opt-in verified chain is computed before either request dispatch path
function ProxyForwardHeaders(Ctxt: THttpServerRequest;
  var Headers, Host: RawUtf8): boolean;
var
  one: THttpProxyUrl;
  front: THttpAsyncServerConnection;
  i: PtrInt;
  port: cardinal;
  ip, chain, scheme: RawUtf8;
  authority: TUri;
begin
  result := false;
  one := Ctxt.RouteOpaque;
  if (one = nil) or
     not (Ctxt.Connection is THttpAsyncServerConnection) then
    exit;
  front := THttpAsyncServerConnection(Ctxt.Connection);
  ip := Ctxt.RemoteIP;
  if ip = '' then // see RemoteIPLocalHostAsVoidInServers
    ip := IP4local;
  chain := front.ResolvedForwardedFor;
  if chain = '' then
    chain := ip;
  if hsrSecured in Ctxt.ConnectionFlags then
    scheme := 'https'
  else
    scheme := 'http';
  AppendLine(Headers, ['X-Real-IP: ', ip, #13#10 +
                       'X-Forwarded-For: ', chain, #13#10 +
                       'X-Forwarded-Proto: ', scheme]);
  Host := front.Http.Host;
  if Host <> '' then
  begin
    // the parsed HTTP authority may include a port or bracketed IPv6:
    // reject delimiters, whitespace and non-numeric ports before reuse
    for i := 1 to length(Host) do
      if not (Host[i] in ['a'..'z', 'A'..'Z', '0'..'9', '.', '-', '_',
                          ':', '[', ']']) then
        exit;
    if not authority.From(scheme + '://' + Host) or
       (authority.Layer <> nlTcp) or
       (authority.Port = '') or
       (length(authority.Port) > 5) then
      exit;
    if authority.Server[1] = '[' then
    begin
      if not NetIsIP6(pointer(authority.Server)) then
        exit;
    end
    else if (PosExChar('[', authority.Server) <> 0) or
            (PosExChar(']', authority.Server) <> 0) then
      exit;
    for i := 1 to length(authority.Port) do
      if not (authority.Port[i] in ['0'..'9']) then
        exit;
    port := GetCardinal(pointer(authority.Port));
    if (port = 0) or
       (port > 65535) then
      exit;
    AppendLine(Headers, ['X-Forwarded-Host: ', Host, #13#10 +
                         'X-Forwarded-Port: ', authority.Port]);
  end;
  if one.fFastCgiPrefix <> '' then
    AppendLine(Headers, ['X-Forwarded-Prefix: ', one.fFastCgiPrefix]);
  if hpoRewriteHost in one.Settings.Options then
    Host := '';
  result := true;
end;

function TProxyHeaderContext.Route(const Source: RawUtf8; Flags: TProxyHeaderFlags;
  Ctxt: THttpServerRequest; const OnRequest: TOnHttpProxyRequestHeaders): boolean;
begin
  result := false;
  Headers := '';
  UpstreamHost := '';
  if length(Source) > MaxHeaderBytes then
    exit;
  if (Ctxt = nil) and
     (fPolicy = nil) and
     not Assigned(Event) and
     not Assigned(OnRequest) then
  begin
    result := Parse(Source, Flags + [phStripIdentity]);
    exit;
  end;
  try
    if not Filter(Source, fEdited, Flags + [phStripIdentity, phEncoding]) then
      exit;
    fBeforeEncoding := fEncoding;
    if (Ctxt <> nil) and
       (phRequest in Flags) and
       not ProxyForwardHeaders(Ctxt, fEdited, UpstreamHost) then
      exit;
    if not ApplyProxyHeaderPolicy(fPolicy, fValues, MaxHeaderBytes, fEdited) then
      exit;
    try
      if Assigned(Event) then
        Event(Method, Url, Status, fEdited);
      if Assigned(OnRequest) then
        OnRequest(Ctxt, fEdited);
    except
      exit;
    end;
    // validate again after edits: reject reserved fields and representation changes
    result := (length(fEdited) <= MaxHeaderBytes) and
              Filter(fEdited, Headers, Flags + [phEncoding]) and
              (Headers = fEdited) and
              (fBeforeEncoding = fEncoding);
  finally
    fEdited := '';
    fBeforeEncoding := '';
    fEncoding := '';
  end;
end;


{ THttpProxyAffinity }

function THttpProxyAffinity.OnIdle(Connection: TAsyncConnection;
  nowsec: TAsyncConnectionSec): boolean;
var
  front: THttpAsyncServerConnection absolute Connection;
  client: THttpAsyncClientConnection;
begin
  result := false;
  if (Handle = 0) or
     (front.Http.State <> hrsGetCommand) or
     (front.PendingWrite <> 0) then
    exit;
  case Owner.ConnectionFindAndTryLock(Handle, TAsyncConnection(client), false, false) of
    nrOk:
      try
        result := client.IsClosed or
                  ((client.Http.State = hrsResponseDone) and
                   (client.Socket.WaitFor(0, [neRead, neError]) <> []));
      finally
        client.UnLock(false);
      end;
    nrNotFound:
      result := true; // and close
  end; // nrRetry: leave the busy endpoint alone until the next idle check
  if result then
    Owner.RequestClose(front.Handle);
end;

destructor THttpProxyAffinity.Destroy;
begin
  if Handle <> 0 then
    Owner.RequestClose(Handle);
  inherited Destroy;
end;



{ THttpProxyUpstream }

function THttpProxyUpstream.OnIdle(Connection: TAsyncConnection;
  nowsec: TAsyncConnectionSec): boolean;
var
  front: TAsyncConnection;
  bytes: Int64;
  timeout: cardinal;
begin
  result := false;
  case Connection.Owner.ConnectionFindAndTryLock(Handle, front, false, false) of
    nrOk:
      try
        bytes := front.TransferredBytes + Connection.TransferredBytes;
      finally
        front.UnLock(false);
      end;
    nrNotFound:
      begin
        Connection.Owner.RequestClose(Connection.Handle);
        result := true;
        exit;
      end;
  else
    exit; // busy: never wait for the other endpoint while holding this one
  end;
  if Progress <> bytes then
  begin
    Progress := bytes;
    ProgressSec := nowsec;
    exit;
  end;
  timeout := Server.ServerKeepAliveTimeOut;
  if timeout = 0 then
    timeout := 30
  else
    timeout := MaxPtrUInt(1, timeout div 1000);
  if cardinal(nowsec - ProgressSec) >= timeout then
    result := THttpAsyncClientConnection(Connection).RequestTimeout;
end;

destructor THttpProxyUpstream.Destroy;
begin
  if RequestPipe <> nil then
    RequestPipe.Release;
  if Pipe <> nil then
    Pipe.Release;
  inherited Destroy;
end;

procedure THttpProxyUpstream.SendResponse(const Content, ContentType: RawUtf8;
  Status: cardinal; const Headers: RawUtf8; Close: boolean);
begin
  if Close then
    Server.AsyncResponseClose(Handle, Content, ContentType, Status, Headers)
  else
    Server.AsyncResponse(Handle, Content, ContentType, Status, Headers);
end;

const
  HCS_PROXY = [
    hcsBeforeSendHeaders, hcsAfterSendHeaders, hcsHeadersReceived, hcsFinished, hcsFailed];

procedure THttpProxyUpstream.Reuse(Connection: THttpAsyncClientConnection);
var
  accepted: boolean;
begin
  accepted := false;
  try
    try
      if (Connection <> nil) and
         not Server.Async.Terminated then
        accepted := Server.Clients.StartRequest(nil, PendingUri, PendingMethod,
          PendingHeaders, '', nil, OnState, nil, HCS_PROXY,
          PendingBody, PendingType, true, PendingHost, RequestPipe,
          PendingLength, [hosNonBlocking], PendingUpgrade,
          true, Connection.Handle, OnIdle) = nrOk;
      if accepted then
      begin
        PendingBody := '';
        PendingHeaders := '';
        exit; // the terminal callback now owns this exchange
      end;
      if Connection <> nil then
        Connection.Owner.RequestClose(Connection.Handle);
      if not Server.Async.Terminated then
        SendResponse('Upstream connection closed', TEXT_CONTENT_TYPE,
          HTTP_BADGATEWAY, Policy.ErrorHeaders, true);
    except
      if not Server.Async.Terminated then
        Server.Async.RequestClose(Handle);
    end;
  finally
    if not accepted then
    begin
      if RequestPipe <> nil then
        RequestPipe.Abort;
      Free;
    end;
  end;
end;


// validate the key and version without copying header values
function ProxyWebSocketKey(const Headers: RawUtf8; out KeyLen: PtrInt): PUtf8Char;
var
  version: PUtf8Char;
  len: PtrInt;
begin
  result := FindNameValuePointerUnique(pointer(Headers), 'SEC-WEBSOCKET-KEY:', KeyLen);
  if result = nil then
    exit;
  version := FindNameValuePointerUnique(pointer(Headers), 'SEC-WEBSOCKET-VERSION:', len);
  if (Base64ToBinLengthSafe(pointer(result), KeyLen) <> 16) or
     (len <> 2) or
     not IdemPChar(version, '13') then
  begin
    result := nil;
    KeyLen := 0;
  end;
end;

function THttpProxyUpstream.StartUpgrade(
  Connection: THttpAsyncClientConnection): boolean;
var
  p: PUtf8Char;
  len: PtrInt;
begin
  result := false;
  if WebSocketAccept = '' then
    exit;
  p := FindNameValuePointerUnique(pointer(Connection.Http.Headers), 'UPGRADE:', len);
  if (len <> 9) or
     not IdemPChar(p, 'WEBSOCKET') then
    exit;
  p := FindNameValuePointerUnique(pointer(Connection.Http.Headers),
    'SEC-WEBSOCKET-ACCEPT:', len);
  if (len <> length(WebSocketAccept)) or
     not CompareMem(p, @WebSocketAccept[1], len) then
    exit;
  Policy.Status := 101;
  Policy.MaxHeaderBytes := Server.HeadersMaximumSize;
  if not Policy.Route(Connection.Http.Headers, []) then
    exit;
  p := FindNameValuePointerUnique(pointer(Policy.Headers), 'SEC-WEBSOCKET-ACCEPT:', len);
  if (len <> length(WebSocketAccept)) or
     not CompareMem(p, @WebSocketAccept[1], len) then
    exit;
  if SendRemoteIPResponseHeader then // HTTP 101 bypasses PrepareResponseHeaders
    ProxyStripRemoteIP(Policy.Headers);
  result := Server.AsyncUpgrade(Handle, Connection, Policy.Headers);
end;


function THttpProxyUpstream.StartResponse(
  Connection: THttpAsyncClientConnection): boolean;
var
  http: PHttpRequestContext;
  len: Int64;
  p: TAsyncPipeStream;
begin
  result := false;
  http := @Connection.Http;
  Policy.Status := Connection.ResponseStatus;
  Policy.MaxHeaderBytes := Server.HeadersMaximumSize;
  if (Policy.Status < HTTP_SUCCESS) or
     ((http^.ContentType <> '') and
      (http^.ContentType[1] = '!')) or
     not Policy.Route(http^.Headers, []) then
    exit;
  len := http^.ContentLength;
  if hfTransferChunked in http^.HeaderFlags then
    len := -1;
  p := TAsyncPipeStream.Create(Connection.Owner, Handle, Connection.Handle, BufferSize);
  try
    p.ExpectedSize := len;
    if not Connection.SetInStream(p, [hosNonBlocking]) then
      exit;
    Pipe := p;
    p := nil;
    http^.ContentMaxSize := 0; // the response no longer needs a memory limit
    Pipe.Retain; // the http reader releases its reference even on rejection
    result := Server.AsyncResponseStream(Handle, Pipe, http^.ContentType,
      len, Policy.Status, Policy.Headers, [hosNonBlocking], Pipe.ReaderDone,
      Affinity and
      (not Connection.KeepAlive or
       (hfConnectionClose in http^.HeaderFlags) or
       (rfHttp10 in http^.ResponseFlags)));
  finally
    p.Free; // not installed
  end;
end;

function THttpProxyUpstream.OnState(Sender: TObject; State: TOnHttpClientState;
  Connection: THttpAsyncClientConnection): TPollAsyncSocketOnReadWrite;
var
  http: PHttpRequestContext;
begin
  http := @Connection.Http;
  result := soContinue;
  case State of
    hcsBeforeSendHeaders:
      begin
        http^.ContentMaxSize := Limit;
        if RequestPipe <> nil then
          RequestPipe.SetReader(Connection.Handle);
      end;
    hcsAfterSendHeaders:
      if RequestPipe <> nil then
      begin
        RequestPipe.ReaderDone(true);
        RequestPipe := nil;
      end;
    hcsHeadersReceived:
      begin
        if Connection.ResponseStatus = 101 then
        begin
          if not StartUpgrade(Connection) then
            result := soClose;
          exit;
        end;
        if RequestPipe <> nil then
          RequestPipe.SetReader(0); // the final response detached the upload reader
        if (Connection.ResponseStatus = HTTP_NOCONTENT) or
           (Connection.ResponseStatus = HTTP_NOTMODIFIED) then
          http^.State := hrsWaitProcessing // no payload, even with a length on 304
        else if StreamResponse and
                not IsHead(http^.CommandMethod) and
                (Connection.ResponseStatus <> HTTP_RESETCONTENT) and
                (http^.State in [hrsGetBodyChunkedHexFirst,
                                 hrsGetBodyContentLengthFirst]) then
        begin
          if not StartResponse(Connection) then
            result := soClose;
        end
        else if (http^.ContentLength > Limit) or
                ((http^.ContentLength < 0) and
                 not (hfTransferChunked in http^.HeaderFlags) and
                 (Connection.ResponseStatus <> HTTP_RESETCONTENT)) then
          result := soClose; // oversized or EOF-delimited upstream response
      end;
    hcsFinished,
    hcsFailed:
      begin
        result := soClose;
        if Connection.StartFailed then
          exit; // the synchronous caller owns setup failure and the exchange
        try
          if http^.State = hrsUpgraded then
          begin
            result := soContinue; // the relay now owns both endpoints
            exit;
          end;
          if (RequestPipe <> nil) and
             (http^.ContentStream = RequestPipe) then
          begin
            http^.ContentStream := nil;
            http^.ContentStreamOptions := [];
          end;
          if Pipe <> nil then
          begin
            http^.ContentStream := nil;
            http^.ContentStreamOptions := [];
            if State = hcsFinished then
            begin
              if Affinity and
                 Connection.KeepAlive then
                result := soContinue;
              Pipe.Finish;
            end
            else
              Pipe.Abort;
            exit; // the response headers have already been handed over
          end;
          if Server.Async.Terminated then
            exit; // the frontend registry is being released
          Policy.Status := Connection.ResponseStatus;
          Policy.MaxHeaderBytes := Server.HeadersMaximumSize;
          if (State = hcsFinished) and
             (Connection.ResponseStatus >= 200) and
             (length(http^.Content) <= Limit) and
             ((http^.ContentType = '') or
              (http^.ContentType[1] <> '!')) and
             Policy.Route(http^.Headers, []) then
           begin
             SendResponse(RawUtf8(http^.Content), http^.ContentType,
               Connection.ResponseStatus, Policy.Headers,
               Affinity and not Connection.KeepAlive);
             if Affinity and
                Connection.KeepAlive then
               result := soContinue;
           end
           else if Connection.TimedOut then
             SendResponse('Upstream timeout', TEXT_CONTENT_TYPE,
               HTTP_GATEWAYTIMEOUT, Policy.ErrorHeaders, true)
           else
             SendResponse('Upstream request failed', TEXT_CONTENT_TYPE,
               HTTP_BADGATEWAY, Policy.ErrorHeaders, Affinity);
        finally
          // let the normal error response detach an incomplete frontend body
          if (State = hcsFailed) and
             (RequestPipe <> nil) then
            RequestPipe.Abort;
          Free;
        end;
      end;
  end;
end;

{ TAsyncProxyRequest }

function TAsyncProxyRequest.Start(var Upstream: TUri;
  const UpstreamHeaders: RawUtf8; Front: THttpAsyncServerConnection): cardinal;
var
  exchange: THttpProxyUpstream;
  affinity: THttpProxyAffinity;
  conn: THttpAsyncServerConnection;
  client: THttpAsyncClientConnection;
  keep, started: boolean;
  http: PHttpRequestContext;
  bodylen: Int64;
  origin, host, upgrade, requestheaders, contenttype: RawUtf8;
  key, p: PUtf8Char;
  keylen, len: PtrInt;
  digest: TSha1Digest;
begin
  result := HTTP_BADREQUEST;
  if (Ctxt = nil) or
     (not (Ctxt.Server is THttpAsyncServer)) or
     (Limit <= 0) or
     HasControlChars(pointer(Upstream.Address), length(Upstream.Address)) or
     HasControlChars(pointer(Upstream.Server), length(Upstream.Server)) or
     (PosExChar(' ', Upstream.Address) <> 0) then
    exit;
  result := HTTP_NOTIMPLEMENTED;
  http := Ctxt.ConnectionHttp;
  if Front <> nil then
    http := @Front.Http;
  if http = nil then
    exit;
  keep := (Settings <> nil) and
          (hpoConnectionAffinity in Settings.Options);
  conn := THttpAsyncServerConnection(Ctxt.Connection);
  affinity := nil;
  if conn <> nil then
    if conn.ConnectionObject is THttpProxyAffinity then
      affinity := THttpProxyAffinity(conn.ConnectionObject);
  if (affinity <> nil) and
     not keep then
  begin
    result := HTTP_MISDIRECTED_REQUEST;
    include(http^.HeaderFlags, hfConnectionClose);
    exit;
  end;
  if keep and
     ((conn = nil) or
      ((conn.ConnectionObject <> nil) and
       (affinity = nil))) then
    exit;
  key := nil;
  keylen := 0;
  if (hfConnectionUpgrade in http^.HeaderFlags) or
     (http^.Upgrade <> '') then
  begin
    if (Settings = nil) or
       not (acoRelayWork in THttpAsyncServer(Ctxt.Server).Async.Options) then
      exit;
    result := HTTP_BADREQUEST;
    if (Front <> nil) or
       not IsGet(Ctxt.Method) or
       (http^.ContentLength > 0) or
       (hfTransferChunked in http^.HeaderFlags) or
       (rfHttp10 in http^.ResponseFlags) or
       (hfConnectionClose in http^.HeaderFlags) or
       not (hfConnectionUpgrade in http^.HeaderFlags) then
      exit;
    requestheaders := Ctxt.InHeaders; // retain the key across header callbacks
    p := FindNameValuePointerUnique(pointer(requestheaders), 'UPGRADE:', len);
    if (len <> 9) or
       not IdemPChar(p, 'WEBSOCKET') then
      exit;
    key := ProxyWebSocketKey(requestheaders, keylen);
    if key = nil then
      exit;
    upgrade := 'websocket';
    // an unsuccessful handshake must not reuse retained protocol bytes as http
    include(http^.HeaderFlags, hfConnectionClose);
  end;
  result := HTTP_UNSUPPORTEDMEDIATYPE;
  if ((Settings = nil) or
      not (hroProxyContent in http^.Options)) and
     (FindNameValue(pointer(Ctxt.InHeaders), 'CONTENT-ENCODING:') <> nil) then
    exit; // a late application callback may already have decoded the content
  if Settings <> nil then
    include(http^.Options, hroProxyContent);
  result := HTTP_PAYLOADTOOLARGE;
  if (Ctxt.InContentStream <> nil) or
     (length(Ctxt.InContent) > Limit) then
    exit;
  result := HTTP_BADREQUEST;
  Server := THttpAsyncServer(Ctxt.Server);
  Head.Headers := '';
  Head.UpstreamHost := '';
  if Settings <> nil then
  begin
    Head.MaxHeaderBytes := Server.HeadersMaximumSize;
    Head.Status := 0;
    Head.InitEvent(Ctxt, Settings.OnUpstreamRequestHeaders,
      Route.fRequestPolicy, RequestValues);
    if not Head.Route(Ctxt.InHeaders, [phRequest], Ctxt,
         Settings.OnUpstreamRequest) then
      exit;
  end
  else if UpstreamHeaders <> '' then
  begin
    if not Head.Parse(UpstreamHeaders, [phRequest]) then
      exit;
  end
  else if hroHeadersUnfiltered in http^.Options then
    if not Head.Parse(Ctxt.InHeaders, [phRequest, phStripIdentity]) then
      exit;
  contenttype := Ctxt.InContentType;
  if upgrade <> '' then
  begin
    p := ProxyWebSocketKey(Head.Headers, len);
    if (p = nil) or
       (len <> keylen) or
       not CompareMem(p, key, len) then
      exit;
    contenttype := '';
  end;
  if keep then
  begin
    host := Head.UpstreamHost;
    if host = '' then
      if Upstream.Port = DEFAULT_PORT[false] then
        host := Upstream.Server
      else
        Join([Upstream.Server, ':', Upstream.Port], host);
    origin := Join([Upstream.Server, #0, Upstream.Port, #0, host]);
    if affinity = nil then
    begin
      affinity := THttpProxyAffinity.Create;
      affinity.Owner := Server.Async;
      affinity.Origin := origin;
      conn.ConnectionObject := affinity;
      conn.OnIdle := affinity.OnIdle;
    end
    else if affinity.Origin <> origin then
    begin
      result := HTTP_MISDIRECTED_REQUEST;
      include(http^.HeaderFlags, hfConnectionClose);
      exit;
    end;
  end;
  exchange := THttpProxyUpstream.Create;
  try
    if Settings <> nil then
    begin
      exchange.Policy.InitEvent(Ctxt, Settings.OnDownstreamResponseHeaders,
        Route.fResponsePolicy, ResponseValues);
      exchange.BufferSize := Route.fOwner.fStreamBufferBytes;
      exchange.SendRemoteIPResponseHeader :=
        hpoSendRemoteIPResponseHeader in Settings.Options;
    end;
    exchange.Server := Server;
    exchange.Handle := Ctxt.AsyncHandle;
    exchange.Limit := Limit;
    exchange.StreamResponse := Settings <> nil;
    exchange.Affinity := keep;
    exchange.Progress := -1;
    if upgrade <> '' then
    begin
      ComputeChallenge(key, keylen, digest);
      exchange.WebSocketAccept := BinToBase64Short(@digest, SizeOf(digest));
    end;
    bodylen := -1;
    if Front <> nil then
    begin
      if not (hfTransferChunked in http^.HeaderFlags) then
        bodylen := http^.ContentLength;
      exchange.RequestPipe := TAsyncPipeStream.Create(
        Server.Async, 0, exchange.Handle, exchange.BufferSize);
      exchange.RequestPipe.ExpectedSize := bodylen;
      result := HTTP_SERVERERROR;
      if not Front.SetAsyncRequestStream(exchange.RequestPipe,
          exchange.RequestPipe.WriterDone) then
        exit;
      exchange.RequestPipe.Retain; // still under the frontend lock
    end;
    result := HTTP_BADGATEWAY;
    if keep and
       (affinity.Handle <> 0) then
    begin
      exchange.PendingUri     := Upstream;
      exchange.PendingMethod  := Ctxt.Method;
      exchange.PendingHeaders := Head.Headers;
      exchange.PendingHost    := Head.UpstreamHost;
      exchange.PendingBody    := Ctxt.InContent;
      exchange.PendingType    := contenttype;
      exchange.PendingLength  := bodylen;
      exchange.PendingUpgrade := upgrade;
      started := Server.Clients.QueueReuse(affinity.Handle, exchange.Reuse);
    end
    else
    begin
      started := Server.Clients.StartRequest(nil, Upstream, Ctxt.Method,
        Head.Headers, '', nil, exchange.OnState, @client, HCS_PROXY,
        Ctxt.InContent, contenttype, true, Head.UpstreamHost,
        exchange.RequestPipe, bodylen, [hosNonBlocking], upgrade, keep,
        0, exchange.OnIdle) = nrOk;
      if started and
         keep then
        affinity.Handle := client.Handle;
    end;
    if started then
    begin
      exchange := nil; // terminal callback owns the exchange, possibly already freed
      result := HTTP_ASYNCRESPONSE;
    end
    else if keep then
      include(http^.HeaderFlags, hfConnectionClose);
  finally
    exchange.Free;
  end;
end;

// count raw bytes corresponding to a validated, decoded ASCII mount prefix
// - never strip decoded-length bytes from an encoded request target
function ProxyRawPrefixLength(Target: PUtf8Char; Length, DecodedLength: PtrInt): PtrInt;
begin
  result := 0;
  while DecodedLength > 0 do
  begin
    if (result >= Length) or
       (Target[result] = '?') then
    begin
      result := -1;
      exit;
    end;
    if Target[result] = '%' then
      inc(result, 3)
    else
      inc(result);
    dec(DecodedLength);
  end;
  if result > Length then
    result := -1;
end;

const
  PROXY_BUFFERED_MAX = 8 shl 20; // per buffered request or response body

function TAsyncProxyRequest.StartRoute(One: THttpProxyUrl;
  Front: THttpAsyncServerConnection): cardinal;
var
  p, q, e: PUtf8Char;
  prefixlen: PtrInt;
begin
  result := HTTP_BADREQUEST;
  if (Ctxt = nil) or
     (One = nil) then
    exit;
  // remove the local route prefix while keeping the original encoded path and
  // query string: router validation in OnExecute already matched this prefix
  Remote := One.fRemoteUri;
  prefixlen := length(One.fFastCgiPrefix);
  if One.Settings.Path <> '' then
    prefixlen := ProxyRawPrefixLength(pointer(Ctxt.Url), length(Ctxt.Url), prefixlen);
  if prefixlen < 0 then
    exit;
  if prefixlen < length(Ctxt.Url) then
  begin
    p := PUtf8Char(pointer(Ctxt.Url)) + prefixlen;
    e := PUtf8Char(pointer(Ctxt.Url)) + length(Ctxt.Url);
    q := PosChar(p, '?');
    if q = nil then
      q := e;
    if (p < q) and
       (p^ = '/') then
      inc(p);
    if p < q then
    begin
      if Remote.Address <> '' then
        AppendIfNone(Remote.Address, '/');
      Append(Remote.Address, p, q - p);
    end;
    Append(Remote.Address, q, e - q);
  end;
  Settings := One.Settings;
  Route := One;
  if One.fRequestCapture <> nil then
    CaptureProxyHeaderValues(Ctxt, One.fRequestCapture, RequestValues);
  if One.fResponseCapture <> nil then
    CaptureProxyHeaderValues(Ctxt, One.fResponseCapture, ResponseValues);
  Limit := PROXY_BUFFERED_MAX;
  result := Start(Remote, '', Front);
end;


function HttpAsyncProxyRequest(Ctxt: THttpServerRequest; var Upstream: TUri;
  const UpstreamHeaders: RawUtf8; MaxBytes: integer): cardinal;
var
  req: TAsyncProxyRequest;
begin
  req.Ctxt := Ctxt;
  req.Settings := nil;
  req.Limit := MaxBytes;
  result := req.Start(Upstream, UpstreamHeaders);
end;


{ TFastCgiResponse }

procedure TFastCgiResponse.Init;
begin
  Output := '';
  Error := '';
  AppStatus := 0;
  ProtocolStatus := 0;
  Done := false;
end;

function TFastCgiResponse.Parse(P: PAnsiChar; Len: PtrInt): PtrInt;
var
  h: PFastCgiHeader;
  clen, total: PtrInt;
begin
  result := 0;
  while (Len >= SizeOf(TFastCgiHeader)) and
        not Done do
  begin
    h := pointer(P);
    if h^.Version <> FCGI_VERSION_1 then
    begin
      result := -1;
      exit;
    end;
    clen := bswap16(h^.ContentLen);
    total := SizeOf(TFastCgiHeader) + clen + h^.PaddingLen;
    if Len < total then
      break; // wait for the whole record
    inc(P, SizeOf(TFastCgiHeader));
    case h^.RecType of
      frtStdOut:
        Append(Output, P, clen);
      frtStdErr:
        Append(Error, P, clen);
      frtEndRequest:
        begin
          if clen < 8 then
          begin
            result := -1;
            exit;
          end;
          AppStatus := bswap32(PCardinal(P)^);
          ProtocolStatus := ord(P[4]);
          Done := true;
        end;
    end; // any other record type is ignored
    inc(P, total - SizeOf(TFastCgiHeader));
    dec(Len, total);
    inc(result, total);
  end;
end;


{ TFastCgiAsyncConnection }

function TFastCgiAsyncConnection.OnFirstRead(aOwner: TPollAsyncSockets): boolean;
begin
  result := true; // no TLS handshake, as for the incoming HTTPS connections
end;

procedure TFastCgiAsyncConnection.HttpResponse(Status: integer);
var
  h: PtrUInt;
  o: TFastCgiAsyncConnections;
  server: THttpAsyncServer;
  ctype, headers: RawUtf8;
begin
  o := fClient;
  // the HTTP client should be answered only once, but this method is called
  // from several threads: by OnRead from the threads polling the sockets, by
  // Idle from the idle thread, and by OnClose from any thread closing this
  // connection: so a compare-and-swap is needed to let a single caller continue
  h := fHttpHandle;
  if (h = 0) or
     not LockedExc(fHttpHandle, 0, h) or
     o.fTerminated then // HTTP server may be gone
    exit;
  server := o.fHttpServer;
  if fResponse.Error <> '' then
    o.DoLog(sllDebug, 'HttpResponse(%) stderr=%',
      [Status, EscapeToShort(fResponse.Error)], self);
  if Status = HTTP_SUCCESS then
    if (fResponse.ProtocolStatus = 0) and
       FastCgiParseOutput(fResponse.Output, Status, ctype, headers) then
    begin
      // Output is now the body, and is sent with no copy
      server.AsyncResponse(h, RawUtf8(fResponse.Output), ctype, Status,
        headers);
      fResponse.Output := ''; // now owned by the HTTP server
      exit;
    end
    else
      Status := HTTP_BADGATEWAY; // invalid response from the application
  server.AsyncResponseError(h, 'FastCGI application failure', Status);
end;

function TFastCgiAsyncConnection.OnRead: TPollAsyncSocketOnReadWrite;
var
  n: PtrInt;
begin
  result := soClose;
  fLastRead := cardinal(GetTickCount64); // see TFastCgiAsyncConnections.Idle
  n := fResponse.Parse(fRd.Buffer, fRd.Len);
  if n < 0 then
    exit; // protocol error: OnClose will answer 502
  fRd.Remove(n);
  if fResponse.Done then
    HttpResponse(HTTP_SUCCESS) // then close, since FCGI_KEEP_CONN was not set
  else
    result := soContinue;
end;

procedure TFastCgiAsyncConnection.OnAfterWriteSubscribe;
begin
  // e.g. a big request body: let THttpAsyncServer.DoExecute send it
  THttpAsyncConnections(fOwner).WakeupServerMainThread;
end;

procedure TFastCgiAsyncConnection.OnClose;
begin
  inherited OnClose; // set fClosed flag
  // within Send(), its thread answers by itself if the connection failed
  if fStartThread <> GetCurrentThreadId then
    HttpResponse(HTTP_BADGATEWAY); // closed with no frtEndRequest
  fRd.Clear; // one request per connection: don't keep this buffer in the GC
  fResponse.Init;
end;


{ TFastCgiAsyncConnections }

constructor TFastCgiAsyncConnections.Create(aHttpServer: THttpAsyncServer;
  const aUri: TUri; aTimeoutSec: integer; aLog: TSynLogClass);
begin
  inherited Create;
  fHttpServer := aHttpServer;
  fLog := aLog;
  fLayer := aUri.Layer;
  fTimeoutSec := aTimeoutSec;
  fServer := aUri.Server;
  fPort := aUri.Port;
  fAddrRes := fAddr.SetFrom(fServer, fPort, fLayer);
  {$ifndef USE_WINIOCP}
  // each request adds a FastCGI read event to the threads of the HTTP server,
  // which is no fast process: wake up another thread after fewer events, since
  // with the default (ThreadPoolCount/CpuCount)*8, e.g. 32 for 16 threads on
  // 4 cores, responses were up to 20% slower
  with aHttpServer.Async do
    if ThreadPollingWakeupLoad > 4 then
      ThreadPollingWakeupLoad := 4; // the minimum of TAsyncConnections.Create
  {$endif USE_WINIOCP}
end;

procedure TFastCgiAsyncConnections.DoLog(Level: TSynLogLevel; Fmt: PUtf8Char;
  const Args: array of const; Instance: TObject);
begin
  if fLog <> nil then
    fLog.Add.Log(Level, Fmt, Args, Instance);
end;

procedure TFastCgiAsyncConnections.Shutdown;
begin
  fTerminated := true;
end;

procedure TFastCgiAsyncConnections.Idle(NowTix: Int64);
var
  i, n, e: PtrInt;
  h: TConnectionAsyncHandle;
  c: TFastCgiAsyncConnection;
  async: THttpAsyncConnections;
  expired: array[0..63] of TConnectionAsyncHandle; // no heap allocation
begin
  if (fPendingCount = 0) or
     fTerminated then
    exit;
  async := fHttpServer.Async;
  e := 0;
  // within the lock: purge the closed connections, and extract the expired
  fSafe.Lock;
  try
    n := 0;
    for i := 0 to fPendingCount - 1 do
    begin
      h := fPending[i];
      c := pointer(async.ConnectionFind(h)); // all fPending[] are FastCGI
      if c = nil then
        continue; // this connection has been closed
      // signed comparison, since fLastRead may be set after NowTix was read
      if (e <= high(expired)) and
         // signed 32-bit difference to handle concurrent updates
         // and GetTickCount64 low 32-bit rollover
         (integer(cardinal(NowTix) - c.fLastRead) {%H-}>= fTimeoutSec * 1000) then
      begin
        expired[e] := h;
        inc(e);
        continue;
      end;
      fPending[n] := h;
      inc(n);
    end;
    fPendingCount := n;
  finally
    fSafe.UnLock;
  end;
  // outside of the lock: answer and close the connections with no data
  for i := 0 to e - 1 do
  begin
    c := pointer(async.ConnectionFind(expired[i]));
    if c = nil then
      continue;
    c.HttpResponse(HTTP_GATEWAYTIMEOUT); // no data from the application
    async.ConnectionRemove(expired[i]);
  end;
end;

function TFastCgiAsyncConnections.Send(aHttpHandle: TConnectionAsyncHandle;
  aRequest: pointer; aRequestLen: PtrInt): boolean;
var
  sock: TNetSocket;
  c: TFastCgiAsyncConnection;
begin
  result := false;
  if fTerminated or
     (fAddrRes <> nrOk) then
    exit;
  // blocking connect() with no timeout, since the application is likely local:
  // a non-blocking connect() would wait for the single THttpAsyncServer writing
  // thread to send the request, which is slower for small responses - and IOCP
  // has no ConnectEx() support yet anyway
  if NewSocket(fServer, fPort, fLayer, {dobind=}false, {timeout=}0, 0, 0,
       {retry=}0, sock) <> nrOk then
    exit;
  if sock.MakeAsync <> nrOk then
  begin
    sock.ShutdownAndClose({rdwr=}false);
    exit;
  end;
  c := TFastCgiAsyncConnection.Create(fHttpServer.Async, fAddr);
  c.fClient := self;
  c.fLastRead := cardinal(GetTickCount64);
  // the response may come before StartClient() returns: set the handle first,
  // but OnClose() from this thread within StartClient() won't answer
  c.fHttpHandle := aHttpHandle;
  c.fStartThread := GetCurrentThreadId;
  if not fHttpServer.Async.StartClient(c, sock, aRequest, aRequestLen) then
    exit; // c may have been freed: the caller answers
  c.fStartThread := TThreadID(0); // from now on, OnClose() from any thread answers
  result := true;
  if fTimeoutSec <= 0 then
    exit; // no timeout
  fSafe.Lock;
  try
    AddInteger(TIntegerDynArray(fPending), fPendingCount, c.Handle);
  finally
    fSafe.UnLock;
  end;
end;


{ ******************** High Level Web Server Definitions }

{ TWebServerGlobal }

constructor TWebServerGlobal.Create;
begin
  inherited Create;
  fMimeTypes.InitSpecific(TypeInfo(TWebServerMimeTypeDynArray), fMimeType,
    ptPUtf8Char, @fMimeTypeCount, {caseinsensitive=}true);
  // index TWebServerMimeType.Extension as ptPUtf8Char for FindMimeType()
end;

function TWebServerGlobal.FindMimeType(Extension: PUtf8Char): PtrInt;
begin
  result := fMimeTypes.FindHashed(Extension); // search as PUtf8Char
end;

function TWebServerGlobal.AddIfNeeded(const Extension: RawUtf8): PtrInt;
var
  added: boolean;
begin
  result := -1;
  if Extension = '' then
    exit;
  result := fMimeTypes.FindHashedForAdding(Extension, added);
  if added then
    fMimeType[result].Extension := Extension;
end;

function TWebServerGlobal.AddToIndexes(var Indexes: TSortedWordArray;
  const Extension: RawUtf8): PtrInt;
begin
  result := AddIfNeeded(Extension);
  if (result >= 0) and
     (result <= high(word)) then
    Indexes.Add(result);
end;

function TWebServerGlobal.Request(Context: THttpServerRequestAbstract;
  const Local: TWebServerLocal): cardinal;
begin
  result := 0; // should continue the process
  // to be continued
end;


{ ******************** THttpProxyServer HTTP Proxy with Cache }

{ THttpProxyMem }

constructor THttpProxyMem.Create;
begin
  inherited Create;
  fMaxSizeKB := -1; // use main THttpProxyServerSettings value
  fTimeoutSec := -1;
end;

function THttpProxyMem.FromUri(const uri: TUriMatchName): THttpProxyCacheKind;
begin
  result := [];
  if (fForceCsv <> '') and
     fForce.Check(fForceCsv, uri, PathCaseInsensitive) then
    include(result, pckForce);
  if (fIgnoreCsv <> '') and
     fIgnore.Check(fIgnoreCsv, uri, PathCaseInsensitive) then
    include(result, pckIgnore);
end;


{ TCgiProcess }

procedure TCgiProcess.Pump;
var
  n, status: integer;
  mime, headers: RawUtf8;
  error: PAnsiChar;
begin
  error := nil;
  try
    try
      repeat
        if IsSet(fTerminated) then
          exit;
        n := DoPump(100);
        if length(fOutput) > fOutputLimit then
        begin
          error := 'CGI output limit exceeded';
          status := HTTP_BADGATEWAY;
          break;
        end;
        if (fDeadline <> 0) and
           (GetTickCount64 >= fDeadline) then
        begin
          error := 'CGI script timed out';
          status := HTTP_GATEWAYTIMEOUT;
          break;
        end;
        if n < 0 then
          break;
      until false;
    finally
      // signal the owned group before reaping its leader or sending a response
      DoSignal({hard=}true);
      if fStdinPosition <> 0 then
        EndStdinContent; // release any unsent request body on timeout/cancel
    end;
    if IsSet(fTerminated) then
      exit;
    if error <> nil then
    begin
      fOutput := ''; // release the failed response before waiting on HTTP
      fRoute.fOwner.fLog.Add.Log(sllWarning, '% pid=%', [error, fPid], self);
      fRoute.fOwner.fServer.AsyncResponseError(fHttpHandle, error, status);
    end
    else if FastCgiParseOutput(RawByteString(fOutput), status, mime, headers) then
      fRoute.fOwner.fServer.AsyncResponse(fHttpHandle, fOutput, mime,
        status, headers)
    else
    begin
      fOutput := '';
      fRoute.fOwner.fServer.AsyncResponseError(fHttpHandle,
        'Invalid CGI response', HTTP_BADGATEWAY);
    end;
  finally
    fOutput := '';
  end;
end;

procedure TCgiProcess.Cancel;
begin
  SetFlag(fTerminated);
  DoWakeUp;
  DoSignal({hard=}true);
end;


{ THttpProxyUrlSettings }

constructor THttpProxyUrlSettings.Create;
begin
  inherited Create;
  fMethods := [urmGet, urmHead];
  fOptions := [];
  fHttpKeepAlive := 30;      // 30 seconds
  fHttpHeadCacheSec := 60;   // 1 minute
  fHttpDirectGetKB := 16;    // 16 KB
  fFastCgiTimeoutSec := 60;  // 1 minute
  fCgiTimeoutSec := 60;
  fCgiMaxProcesses := 32;
  fCgiMaxOutputKB := 16384;
end;

function THttpProxyUrlSettings.HasAccessPolicy: boolean;
begin
  result := (fAllowedIPs <> '') or
            (hpoRequireClientCertificate in fOptions) or
            not VarIsEmptyOrNull(fAuthentication) or
            Assigned(fOnAuthorize);
end;

function THttpProxyUrlSettings.SetOptions(aOptions: THttpProxyUrlOptions): THttpProxyUrlSettings;
begin
  result := self;
  if result <> nil then
    fOptions := fOptions + aOptions;
end;

function THttpProxyUrlSettings.UnsetOptions(aOptions: THttpProxyUrlOptions): THttpProxyUrlSettings;
begin
  result := self;
  if result <> nil then
    fOptions := fOptions - aOptions;
end;


{ THttpProxyUrl }

constructor THttpProxyUrl.Create(aSettings: THttpProxyUrlSettings;
  aOwner: THttpProxyServer);
begin
  inherited Create;
  fOsSafe.Init;
  fSettings := aSettings;
  fOwner := aOwner;
  HttpAuthCompile(aSettings.Authentication, fAuthentication);
  CompileProxyHeaderPolicy(aSettings.RequestHeaders, true, aSettings.Path,
    fRequestPolicy, fRequestCapture);
  CompileProxyHeaderPolicy(aSettings.ResponseHeaders, false, aSettings.Path,
    fResponsePolicy, fResponseCapture);
  CompileProxyReturn(aSettings, fResponsePolicy, fRedirectTemplate, fRedirectCapture);
  if (fRequestPolicy <> nil) and
     not (hpoReverseProxy in aSettings.Options) then
    EHttpProxyServer.RaiseUtf8('request-headers requires reverse-proxy for %',
      [aSettings.Path]);
end;

destructor THttpProxyUrl.Destroy;
begin
  inherited Destroy;
  FreeAndNil(fFastCgi);
  FreeAndNil(fMemCache);
  FreeAndNil(fHashCache);
  FreeAndNil(fHeadCache);
  // fSettings are owned by THttpProxyServerSettings.Url[]
  fOsSafe.Done; // mandatory for TOSLightLock
end;

function THttpProxyUrl.ReturnResponse(Ctxt: THttpServerRequest): cardinal;
var
  values: TProxyHeaderValues;
  location: RawUtf8;
  tmp: TSynTempAdder;
begin
  result := fSettings.ReturnStatus;
  if fSettings.Redirect = '' then
    exit;
  CaptureProxyHeaderValues(Ctxt, fRedirectCapture, values);
  tmp.Init;
  if ExpandProxyHeaderTemplate(fRedirectTemplate, values, nil, tmp) and
     (tmp.Size < fOwner.Server.HeadersMaximumSize) then
  begin
    tmp.Done(location);
    if ProxyRedirectValid(location, false) then
    begin
      Ctxt.OutCustomHeaders := 'Location: ' + location;
      if result = 0 then
        result := HTTP_FOUND;
      exit;
    end;
  end
  else
    tmp.Store.Done;
  result := HTTP_BADREQUEST;
end;

procedure THttpProxyUrl.ParseAllowedIPs;
var
  p, digit, slash: PUtf8Char;
  item: RawUtf8;
  net: TIp4SubNet;
  n: PtrInt;
begin
  p := pointer(fSettings.AllowedIPs);
  if PosChar(p, length(fSettings.AllowedIPs), #0) <> nil then
    EHttpProxyServer.RaiseUtf8('Invalid AllowedIPs for %', [fSettings.Url]);
  while p <> nil do
  begin
    item := TrimU(GetNextItem(p));
    if item = '::1' then
      fAllowedIP6Loopback := true
    else
    begin
      // TIp4SubNet.From also accepts addresses inside token lists
      digit := pointer(item);
      if digit <> nil then
        while digit^ in ['0' .. '9', '.', '/'] do
          inc(digit);
      slash := PosChar(pointer(item), '/');
      if (digit = nil) or
         (digit^ <> #0) or
         ((slash <> nil) and
          (PosChar(slash + 1, '/') <> nil)) or
         not net.From(item) then
        EHttpProxyServer.RaiseUtf8('Invalid AllowedIPs entry "%" for %',
          [item, fSettings.Url]);
      n := length(fAllowedIP4);
      SetLength(fAllowedIP4, n + 1);
      fAllowedIP4[n] := net;
    end;
  end;
end;

function THttpProxyUrl.IsAllowedPeer(Ctxt: THttpServerRequest): boolean;
var
  i: PtrInt;
  peer: ^TIpAddr;
begin
  result := false;
  if not (Ctxt.Connection is THttpAsyncServerConnection) then
    exit;
  peer := @THttpAsyncServerConnection(Ctxt.Connection).Peer;
  case peer^.Family of
    nfIP4:
      for i := 0 to length(fAllowedIP4) - 1 do
        if fAllowedIP4[i].Match(peer^.Ip4) then
        begin
          result := true;
          exit;
        end;
    nfIP6:
      result := fAllowedIP6Loopback and
                IpAddrIsLoopback(peer^);
  end;
end;

function THttpProxyUrl.Authorize(Ctxt: THttpServerRequest): cardinal;
var
  conn: THttpAsyncServerConnection;
  async: THttpAsyncConnections;
  allowed: boolean;
begin
  async := fOwner.fServer.Async;
  result := HTTP_FORBIDDEN;
  if (fAllowedIP4 <> nil) or fAllowedIP6Loopback then
  begin
    allowed := IsAllowedPeer(Ctxt);
    if acoAuditLog in async.Options then
      async.DoAuditLog('Authorize conn=% check=peer result=%',
        [Ctxt.ConnectionID, BOOL_STR[allowed]], self);
    if not allowed then
      exit;
  end;
  if hpoRequireClientCertificate in fSettings.Options then
  begin
    conn := THttpAsyncServerConnection(Ctxt.Connection);
    allowed := (conn <> nil) and
               conn.VerifiedClientCertificate;
    if acoAuditLog in async.Options then
      async.DoAuditLog('Authorize conn=% check=client-cert result=%',
        [Ctxt.ConnectionID, BOOL_STR[allowed]], self);
    if not allowed then
    begin
      result := HTTP_UNAUTHORIZED;
      exit;
    end;
  end;
  result := HTTP_SUCCESS;
  if Assigned(fSettings.OnAuthorize) then
  begin
    result := fSettings.OnAuthorize(Ctxt);
    if (result <> HTTP_SUCCESS) and
       ((result < 400) or
        (result > 599)) then
      result := HTTP_FORBIDDEN;
  end;
end;

// remove frontend-only fields before any header templates, CGI or upstream
// callbacks can inspect them. Also reject ambiguous Authorization fields:
// scans raw header lines rather than relying on a first-match lookup
function ProxyFrontendHeaders(var Headers: RawUtf8; ConsumeAuth: boolean;
  var Authorization: RawUtf8): boolean;
const
  IDENTITY = 'X-REMOTE-USER:|X_REMOTE_USER:|X-AUTH-SCHEME:|X_AUTH_SCHEME:|' +
             'REMOTE-USER:|REMOTE_USER:|AUTH-SCHEME:|AUTH_SCHEME:|' +
             'X_REMOTE-USER:|X-REMOTE_USER:|X_AUTH-SCHEME:|X-AUTH_SCHEME:|';
var
  i, e, n: PtrInt;
  p: PUtf8Char;
  seen, valid: boolean;
begin
  Authorization := '';
  seen := false;
  valid := true;
  i := 1;
  while i <= length(Headers) do
  begin
    e := PosEx(#10, Headers, i);
    if e = 0 then
      e := length(Headers) + 1;
    n := e - i;
    p := @Headers[i];
    if ConsumeAuth and
       IdemPChar(p, 'AUTHORIZATION:') then
    begin
      if seen then
        valid := false
      else
        Authorization := TrimU(copy(Headers, i + 14, n - 14));
      seen := true;
    end
    else if IdemPCharSep(p, IDENTITY) < 0 then
    begin
      i := e + 1;
      continue;
    end;
    delete(Headers, i, n + ord(e <= length(Headers)));
  end;
  result := valid;
end;

function THttpProxyUrl.AuthenticatedBinding(Ctxt: THttpServerRequest): PtrInt;
var
  i: PtrInt;
begin
  result := -1;
  if (Ctxt.AuthenticationOpaque = nil) or
     (Ctxt.AuthenticatedUser = '') or
     not (hsrAuthorized in Ctxt.ConnectionFlags) then
    exit;
  for i := 0 to length(fAuthentication) - 1 do
    if Ctxt.AuthenticationOpaque = pointer(@fAuthentication[i]) then
    begin
      result := i;
      exit;
    end;
end;

// tls-server-end-point is the LOCAL certificate digest, never the client leaf
function ProxyChannelBinding(Ctxt: THttpServerRequest; out Hash: RawByteString): boolean;
var
  tls: INetTls;
  cert: RawByteString;
  algo: RawUtf8;
  temp: THash512Rec;
  n: integer;
begin
  Hash := '';
  result := false;
  if not (hsrHttps in Ctxt.ConnectionFlags) or
     not (Ctxt.Connection is THttpAsyncServerConnection) then
    exit;
  tls := THttpAsyncServerConnection(Ctxt.Connection).Secure;
  if tls = nil then
    exit;
  cert := tls.GetRawLocal(@algo);
  n := HashForChannelBinding(cert, algo, temp);
  if n <= 0 then
    exit;
  FastSetRawByteString(Hash, @temp, n);
  result := true;
end;

function THttpProxyUrl.Authenticate(Ctxt: THttpServerRequest;
  Http: PHttpRequestContext; Early: boolean): cardinal;
var
  req: THttpAuthRequest;
  headers, auth, scheme, user, response, challenge: RawUtf8;
  i, selected: PtrInt;
  authstatus: THttpServerRequestAuthentication;
  tls, valid: boolean;
  verdict: TAuthServerResult;
  async: THttpAsyncConnections;
begin
  result := HTTP_FORBIDDEN;
  if Ctxt.AuthenticationOpaque <> nil then
  begin
    // buffered dispatch must select the very same compiled provider
    if AuthenticatedBinding(Ctxt) < 0 then
      exit;
    result := HTTP_SUCCESS;
    exit;
  end;
  headers := Ctxt.InHeaders;
  valid := ProxyFrontendHeaders(headers, fAuthentication <> nil, auth);
  Ctxt.InHeaders := headers;
  if Early and
     (Http <> nil) then
    Http^.Headers := headers;
  if not valid then
  begin
    result := HTTP_BADREQUEST;
    exit;
  end;
  if fAuthentication = nil then
  begin
    result := HTTP_SUCCESS;
    exit;
  end;
  // protected routes require a live async request context: never bypass auth
  if Http = nil then
    exit;
  tls := (hsrHttps in Ctxt.ConnectionFlags) or
         (hpoAllowInsecureBasic in fSettings.Options);
  req.Method := Ctxt.Method;
  req.Uri := Http^.CommandUri; // original, before any upstream URI rewriting
  req.Opaque := Ctxt.ConnectionID;
  Split(auth, ' ', scheme, req.Token);
  req.Token := TrimU(req.Token);
  async := fOwner.fServer.Async;
  selected := -1;
  for i := 0 to length(fAuthentication) - 1 do
    if PropNameEquals(scheme, fAuthentication[i].Scheme) then
    begin
      selected := i;
      break;
    end;
  if selected < 0 then
  begin
    if acoAuditLog in async.Options then
      async.DoAuditLog('Authenticate conn=% check=credential result=skipped',
        [Ctxt.ConnectionID], self);
  end
  else
  begin
    if not tls and PropNameEquals(fAuthentication[selected].Scheme, 'Basic') then
    begin
      if acoAuditLog in async.Options then
        async.DoAuditLog('Authenticate conn=% check=basic-tls result=fail',
          [Ctxt.ConnectionID], self);
      exit; // do not solicit or validate Basic passwords over cleartext HTTP
    end;
    try
      if fAuthentication[selected].Runtime.RequiresChannelBinding then
      begin
        valid := ProxyChannelBinding(Ctxt, req.ChannelBinding);
        if acoAuditLog in async.Options then
          async.DoAuditLog(
            'Authenticate conn=% check=channel-binding result=%',
            [Ctxt.ConnectionID, BOOL_STR[valid]], self);
        if not valid then
          exit;
      end;
      verdict := asrUnknownUser;
      if req.Token <> '' then
      begin
        verdict := fAuthentication[selected].Runtime.Authenticate(
          fAuthentication[selected].Scheme, req, user, response);
        if acoAuditLog in async.Options then
          async.DoAuditLog(
            'Authenticate conn=% check=credential provider=% result=%',
            [Ctxt.ConnectionID, selected + 1, ToText(verdict)^], self);
      end
      else if acoAuditLog in async.Options then
        async.DoAuditLog('Authenticate conn=% check=credential result=skipped',
          [Ctxt.ConnectionID], self);
      if (verdict = asrMatch) and
         (user <> '') and
         (PosExChar(#127, user) = 0) and
         not HasControlChars(pointer(user), length(user)) then
      begin
        if PropNameEquals(fAuthentication[selected].Scheme, 'Basic') then
          authstatus := hraBasic
        else if PropNameEquals(fAuthentication[selected].Scheme, 'Digest') then
          authstatus := hraDigest
        else if PropNameEquals(fAuthentication[selected].Scheme, 'Negotiate') then
          authstatus := hraNegotiate
        else
          authstatus := hraNone; // custom wire scheme: proof still verified
        if response <> '' then
        begin
          if length(Http^.ResponseHeaders) + length(response) + 2 >
             fOwner.Server.HeadersMaximumSize then
            exit;
          AppendLine(Http^.ResponseHeaders, [response]);
        end;
        Ctxt.SetVerifiedAuthentication(@fAuthentication[selected], user, authstatus);
        result := HTTP_SUCCESS;
        exit;
      end;
    except
      // provider exceptions must fail closed; never log a credential/token
      if acoAuditLog in async.Options then
        async.DoAuditLog(
          'Authenticate conn=% check=credential provider=% result=error',
          [Ctxt.ConnectionID, selected + 1], self);
      Ctxt.ClearVerifiedAuthentication;
      result := HTTP_FORBIDDEN;
    end;
  end;
  challenge := '';
  for i := 0 to length(fAuthentication) - 1 do
    if tls or not PropNameEquals(fAuthentication[i].Scheme, 'Basic') then
      Append(challenge, fAuthentication[i].Runtime.Challenge(
        fAuthentication[i].Scheme, req.Opaque));
  if challenge <> '' then
  begin
    Ctxt.OutCustomHeaders := challenge;
    result := HTTP_UNAUTHORIZED;
  end;
end;

function THttpProxyUrl.ReturnHash(ctxt: THttpServerRequestAbstract;
  const name: RawUtf8; var fn: TFileName): integer;
var
  i: PtrInt;
  a, hf: THashAlgo;
  hashes: TRawUtf8DynArray;
  ext: PUtf8Char;
begin
  result := HTTP_NOTFOUND;
  ext := ExtractExtP(name, {withoutdot:}true);
  if ext = nil then
    exit;
  case PCardinal(ext)^ of
    MD5_LO:
      hf := hfMd5;
    SHA_LO + ord('1') shl 24:
      hf := hfSHA1;
    SHA_LO + ord('2') shl 24:
      hf := hfSHA256;
  else
    exit;
  end;
  if not (hf in fAlgos) then
    exit;
  if not fHashCache.FindAndCopy(name, hashes) then
  begin
    // first time this hash is requested: try to load and compute now
    i := length(fn);
    while i > 0 do
      if fn[i] = '.' then
        break // remove the .md5/.sha1/.sha256 file extension
      else
        dec(i);
    if i = 0 then
      exit;
    SetLength(fn, i - 1); // xxx.ext.md5 -> xxx.ext
    hashes := HashFileRaw(fn, fAlgos);
    if hashes = nil then
      exit; // no such file
    fHashCache.Add(name, hashes); // first insertion wins on contention
  end;
  // return the pre-computed hash of this file
  i := 0;
  for a := low(a) to high(a) do
    if a in fAlgos then
      if a = hf then
      begin
        ctxt.OutContent := hashes[i];
        ctxt.OutContentType := TEXT_CONTENT_TYPE;
        result := HTTP_SUCCESS;
        exit;
      end
      else
        inc(i);
end;

procedure THttpProxyUrl.SetRemoteClient;
var
  client: TSimpleHttpClient;
begin
  fOwner.fLog.Add.Log(sllTrace, 'RemoteClientHead: connect to %:%',
    [fRemoteUri.Server, fRemoteUri.Port], self);
  client := TSimpleHttpClient.Create(
    not (hpoClientAllowWinApi in fSettings.Options));
  fRemoteClient := client;
  if not (hpoClientAllowRedirect in fSettings.Options) then
    client.Options^.RedirectMax := 0; // no automatic redirection by default
  if hpoClientIgnoreTlsError in fSettings.Options then
    client.Options^.TLS.IgnoreCertificateErrors := true;
  if Assigned(fSettings.OnRemoteClient) then
    fSettings.OnRemoteClient(self, fRemoteUri, client.Options^);
  if psoLogVerbose in fOwner.fSettings.Server.Options then
    client.OnLog := TSynLog.DoLog;
  // TODO: on scaling issue, maintain a pool of client connections
end;

const
  PURGED_PROXY =
    'CONTENT-LENGTH:|CONTENT-RANGE:|CONTENT-ENCODING:|CONNECTION:|' +
    'KEEP-ALIVE:|DATE:|TE:|TRAILER:|X-TIMER:|';
  PURGED: array[{=hpNoXCache}boolean] of PUtf8Char = (
    PURGED_PROXY,
    PURGED_PROXY + 'VIA:|X-CACHE|X-SERVED-BY:|X-CLACKS-|AGE:|');

procedure THttpProxyUrl.RemoteClientHead(const uri: TUri; const hash: THash160;
  var cache: THeadCache);
var
  keepalive, status: integer;
  d: TUnixTime; // converted to cache.TimeMS: TUnixMSTime
begin // this method is protected by fOsSafe.Lock
  // initialize the shared connection for HEAD and smallest GET
  if fRemoteClient = nil then
    SetRemoteClient;
  // always first try with a clean HEAD request
  keepalive := fSettings.HttpKeepAlive * MilliSecsPerSec;
  status := fRemoteClient.Request(uri, 'HEAD', '', '', '', keepalive);
  if StatusCodeIsSuccess(status) then // 2xx..3xx range
    if HttpRequestLength(pointer(fRemoteClient.Headers)) = nil then
      // server has no length: try range GET trick for a 200 response
      if status = HTTP_SUCCESS then // but return 204 NoContent or 3xx Redirect
      begin
        // Apache+Varnish may return 'Content-Range: bytes 0-0/*' for text/html
        status := fRemoteClient.Request(uri, 'GET',
          'Range: bytes=0-0', '', '', keepalive);
        if status = HTTP_PARTIALCONTENT then // 'Range:' triggers 206
          status := HTTP_SUCCESS;            // but we emulate a regular 200
      end;
  // set Headers and extract Size + TimeMS fields and base-32 encoded filename
  cache.Status := status;
  cache.Size := 0;
  d := 0;
  if StatusCodeIsSuccess(status) then // 2xx..3xx range
    GetHeaderInfo(fRemoteClient.Headers, cache.Size, d);
  cache.TimeMS := d * MilliSecsPerSec;
  cache.HashDigest := hfSHA256_160; // SHA-256 truncated to 160-bit
  HttpRequestHashBase32(Uri, @cache.HashB32, pointer(fRemoteClient.Headers),
    @cache.Hash160, hpoClientNormalizeCaseHash in fSettings.Options);
  cache.PurgedHeaders := PurgeHeaders(fRemoteClient.Headers, false,
    PURGED[hpoNoXCache in fSettings.Options]);
  // optionnaly cache the headers and its decoded fields
  if Assigned(fHeadCache) and
     (status < HTTP_SERVERERROR) and  // retry on pure 5xx or 666 (client)
     (cache.Size >= 0) then           // only store if the size was known
    fHeadCache.Add(hash, cache);
  fOwner.fLog.Add.Log(sllTrace, 'RemoteClientHead(%)=% size=% lastmod=% as % %',
    [uri.Address, status, cache.Size, d, cache.HashB32,
     fRemoteClient.LastError], self);
end;

function THttpProxyUrl.RemoteClientGet(const uri: TUri): RawByteString;
var
  status: integer;
begin // this method is protected by fOsSafe.Lock
  FastAssignNew(result);
  status := fRemoteClient.Request(uri, 'GET', '', '', '',
       fSettings.HttpKeepAlive * MilliSecsPerSec);
  if status in HTTP_GET_OK then // 200/204/206
    result := fRemoteClient.Body;
  fOwner.fLog.Add.Log(sllTrace, 'RemoteClientGet(%)=% size=%',
    [uri.Address, status, length(result)], self);
end;

type
  // state machine for HEAD + GET request methods to the remote server
  {$ifdef USERECORDWITHMETHODS}
  TStartProxyRequest = record
  {$else}
  TStartProxyRequest = object
  {$endif USERECORDWITHMETHODS}
  public
    ctxt: THttpServerRequestAbstract;
    proxy: THttpProxyUrl;       // server proxy definition
    filename: TFileName;        // full file name, including path
    localsize: Int64;           // local file size
    loginfo: PUtf8Char;         // optional error message / log context
    head: THeadCache;           // remote headers retrieved via HEAD
    remote: TUri;               // URI members of the remote resource
    remotehash: THash160;       // remote TUri hash without etag/lastmod
    function MakeHeadAndComputeFilename: cardinal;
    function MakeGet(const path: TUriMatchName): cardinal;
  end;
  TStartProxyRequestClient = class(THttpClientSocket)
  public
    // some additional internal parameters and methods for proper threading
    uri: RawUtf8;
    filestream: TFileStreamEx;
    writestream: TStream;
    partialid: THttpPartialID;
    expectedsize: Int64;
  end;

function TStartProxyRequest.MakeHeadAndComputeFilename: cardinal;
begin // this method is protected by proxy.fOsSafe.Lock
  // always perform a HEAD request to the original server
  if not Assigned(proxy.fHeadCache) or // see HttpHeadCacheSec for this URI
     not proxy.fHeadCache.FindAndCopy(remotehash, head,
       {updatetimeout=}not (hpoClientHeadNoRefresh in proxy.fSettings.Options)) then
    proxy.RemoteClientHead(remote, remotehash, head);
  result := head.Status;
  localsize := head.Size; // for proper logging
  if not StatusCodeIsSuccess(result) then // 4xx.. range
    exit;
  if (head.Size < 0) and
     (result in [HTTP_SUCCESS, HTTP_PARTIALCONTENT]) then // not 204 or 3xx
    // note: progressive download needs an eventual size (by now), but Apache
    // may not provide Content-Length/Range on dynamic content (text/html)
    if FindNameValuePrefix(pointer(head.PurgedHeaders),
         HEADER_CONTENT_TYPE_NAME_UPPER, 'TEXT/HTM') = nil then
    begin
      result := HTTP_BADGATEWAY; // 502
      loginfo := 'nosize';
      exit;
    end;
  // compute the local file name from the base-32 hash of these headers
  if head.HashB32[0] <> #0 then // '' if no etag/lastmod
    if hpoClientCacheSubFolder in proxy.Settings.Options then
      MakePath([ // hash partitioning into subfolders
        proxy.Settings.DiskCache.Path, head.HashB32[1], head.HashB32], filename)
    else
      MakePath([proxy.Settings.DiskCache.Path, head.HashB32], filename);
end;

function TStartProxyRequest.MakeGet(const path: TUriMatchName): cardinal;
var
  direct: RawByteString;
  background: TStartProxyRequestClient;
  log: TSynLogClass;
  id: THttpPartialID;
  stream: TFileStreamEx;
  opt: THttpRequestExtendedOptions; // local copy since is modified by Open()
begin // this method is protected by proxy.fOsSafe.Lock
  result := HTTP_BADREQUEST;
  log := proxy.fOwner.fLog;
  // no matching local file: need to download to return the GET body
  localsize := head.Size; // reset to the expected final size from HEAD
  if (filename = '') or
     (localsize <= 0) or
     (localsize < proxy.fSettings.HttpDirectGetKB shl 10) then
  begin
    // use the blocking connection for smallest files < 16KB (or without size)
    if localsize <> 0 then
      if (filename = '') and // e.g. dynamic HTML folder index from Apache
         not (hpoClientNoCacheDirect in proxy.fSettings.Options) then
      begin
        if proxy.fMemCache.FindAndCopy(remotehash, direct) then
          loginfo := 'smallmem'
        else
        begin
          direct := proxy.RemoteClientGet(remote);
          proxy.fMemCache.Add(remotehash, direct);
        end;
      end else
        direct := proxy.RemoteClientGet(remote); // eventually written as file
    if (localsize = 0) or
       (direct <> '') then
      if ((localsize < 0) or // no length/range = retrieve full dynamic content
          (length(direct) = localsize)) and
         ((filename = '') or
          FileFromString(direct, filename)) then
      begin
        if localsize < 0 then
          localsize := length(direct);
        if loginfo = nil then
          loginfo := 'small';
        result := ctxt.SetOutContent(direct,
                    not (hpoDisable304 in proxy.fSettings.Options));
      end
      else
      begin
        loginfo := 'geterror';
        result := HTTP_BADGATEWAY; // 502
      end;
    exit;
  end;
  // big files need an asynchronous GET to the uri server
  stream := TFileStreamEx.Create(filename, fmCreate or fmShareRead);
  id := proxy.fOwner.fPartials.Add(filename, {expected=}localsize,
    PHashDigest(@head.HashDigest), Ctxt.ConnectionHttp, {eventualtime=}0);
  if id = 0 then
  begin
    stream.Free;
    loginfo := 'part'; // paranoid
    result := HTTP_SERVERERROR; // 500
    exit;
  end;
  // connect and start background downloading (unlocked)
  opt := proxy.fRemoteClient.Options^; // local copy for this instance
  ctxt.SetOutProgressiveFile(filename, localsize);
  try
    background := TStartProxyRequestClient.OpenOptions(remote, opt);
    background.filestream := stream;
    background.partialid := id;
    background.expectedsize := localsize;
    if proxy.fSettings.HttpLimitPerSecond > 0 then
    begin
      background.writestream := TStreamRedirect.Create(stream);
      (background.writestream as TStreamRedirect).LimitPerSecond :=
        proxy.fSettings.HttpLimitPerSecond;
    end
    else
      background.writestream := stream;
    background.uri := remote.Address;
    Make(['get-', id], head.PurgedHeaders); // already set to OutCustomHeaders
    LockedInc32(@proxy.fOwner.fBackgroundCount);
    try
      TLoggedWorkThread.Create(log, head.PurgedHeaders,
        background, proxy.BackgroundGet, proxy.fOwner.BackgroundFinished);
    except
      LockedDec32(@proxy.fOwner.fBackgroundCount);
      raise;
    end;
    loginfo := pointer(head.PurgedHeaders);
    result := HTTP_SUCCESS;
  except
    // handle main exception from TStartProxyRequestClient.OpenOptions
    stream.Free;
    // abort all progressive clients associated with this failed download
    proxy.fOwner.fPartials.Abort(id);
    if FileExists(filename) and
       not DeleteFile(filename) then
      log.Add.Log(sllLastError, 'MakeGet: delete failed %', [filename], proxy);
    loginfo := 'connect';
    result := HTTP_BADGATEWAY;
  end;
end;

procedure THttpProxyUrl.BackgroundGet(Sender: TObject);
var
  back: TStartProxyRequestClient absolute Sender;
  status: integer;
  msg: RawUtf8;
  fn: TFileName; // local copy
  id: THttpPartialID;
  expected, actual: Int64;
  ok: boolean;
begin
  status := 0;
  actual := -1;
  msg := 'exception';
  ok := false;
  fn := back.filestream.FileName;
  id := back.partialid;
  expected := back.expectedsize;
  try
    // make the actual HTTP/HTTPS blocking huge GET in this thread
    status := back.Request(back.uri, 'GET',
      fSettings.HttpKeepAlive * MilliSecsPerSec, '', '', '',
      {AsRetry=}false, nil, back.writestream);
    actual := back.filestream.Size;
    if status in HTTP_GET_OK then
      if actual = expected then
      begin
        msg := 'ok';
        ok := true;
      end
      else
        msg := 'size mismatch'
    else
      msg := 'unexpected status';
  finally
    // stop writing before notifying progressive readers of a failure
    if back.writestream <> back.filestream then
      back.writestream.Free // TStreamRedirect.Destroy releases filestream
    else
      back.filestream.Free;
    back.Free;
    fOwner.fLog.Add.Log(sllInfo, 'BackgroundGet=%: % [%] size=% expected=%',
      [status, fn, msg, actual, expected], self);
    if not ok then
    begin
      // abort all progressive clients associated with this download
      fOwner.fPartials.Abort(id);
      fOsSafe.Lock; // as in OnGetHeadRemoteUri / MakeGet (non-rentrant lock)
      try
        if FileExists(fn) and
           not DeleteFile(fn) then
          fOwner.fLog.Add.Log(sllLastError,
            'BackgroundGet: delete failed %', [fn], self);
      finally
        fOsSafe.UnLock;
      end;
    end;
  end;
end;

function THttpProxyUrl.Rejected(const uri: TUriMatchName): boolean;
var
  dec: TUriMatchName;
  len: PtrInt;
  tmp: array[0 .. 512] of AnsiChar; // OnExecute ensured uri.Path.Len <= 512
begin
  // match the URI-decoded path, i.e. the resource which would be accessed
  MoveFast(uri.Path.Text^, tmp, uri.Path.Len);
  tmp[uri.Path.Len] := #0; // as expected by DoUrlDecode()
  len := DoUrlDecode(@tmp, @tmp, '+') - PUtf8Char(@tmp);
  tmp[len] := #0;
  dec.Path.Text := @tmp;
  dec.Path.Len := len;
  dec.ParsePath;
  result := (StrLen(@tmp) <> len) or // a decoded #0 would truncate the name
            fReject.Check(fSettings.RejectCsv, dec, PathCaseInsensitive);
end;

function THttpProxyUrl.ReturnFile(ctxt: THttpServerRequestAbstract;
  const hash: THash160; const filename: TFileName;
  const uri: TUriMatchName; var size: Int64; lastmod: TUnixMSTime;
  var loginfo: PUtf8Char; canbecached: boolean): cardinal;

  procedure FromCache;
  var
    cached: RawByteString;
  begin
    if fMemCache.FindAndCopy(hash, cached) then
      loginfo := 'memcache'
    else
    begin
      cached := StringFromFile(filename);
      if canbecached then
        fMemCache.Add(hash, cached);
    end;
    ctxt.ExtractOutContentType; // reverse ctxt.SetOutFile(fn)
    ctxt.OutContent := cached;
  end;

var
  pck: THttpProxyCacheKind;
  with304: boolean;
begin
  // prepare file streaming as response
  with304 := not (hpoDisable304 in fSettings.Options);
  if fSource <> hpsRemoteUri then
    // from hpsLocalFolder: check local file size+date attributes
    result := ctxt.SetOutFile(filename, with304, '',
      fSettings.CacheControlMaxAgeSec, @size)
  else
  begin
    // from hpsRemoteUri: we have the resource size+date/etag attributes
    result := ctxt.SetOutFile(filename, with304,
      size, lastmod, fSettings.CacheControlMaxAgeSec);
    if (result = HTTP_SUCCESS) or
       (result = HTTP_NOTMODIFIED) then
      FileSetDateFromUnixUtc(filename, UnixTimeUtc); // touch file timestamp
  end;
  loginfo := 'direct';
  // try to use the memory cache content (for GET, not HEAD)
  if (result <> HTTP_SUCCESS) or
     IsHead(ctxt.Method) or
     not Assigned(fMemCache) then
    exit;
  pck := fSettings.MemCache.FromUri(uri);
  if not (pckIgnore in pck) then
    if (pckForce in pck) or
       (size <= Int64(fSettings.MemCache.MaxSizeKB) shl 10) then
      FromCache;
end;

function THttpProxyUrl.ReturnLocalFile(ctxt: THttpServerRequestAbstract;
  const uri: TUriMatchName; name: PUtf8Char; namelen: PtrInt;
  var filename: TFileName; var hash: THash256Rec; var size: Int64;
  var loginfo: PUtf8Char): cardinal;
var
  sha: TSha256;
begin
  if fSource = hpsFastCgi then // front controller static files
    MakePath([fFastCgiFolder, name], filename)
  else
    MakePath([fSettings.fLocalFolder, name], filename);
  sha.Full(name, namelen, hash.b);
  result := ReturnFile(ctxt, hash.sha1, filename, uri, size, {lastmod=}0, loginfo);
end;


{ THttpProxyServerMainSettings }

constructor THttpProxyServerMainSettings.Create;
begin
  inherited Create;
  fThreadCount := SystemInfo.dwNumberOfProcessors + 1;
  fPort := '8098';
  fBan40xSeconds := 4;
  fBan40xMaxPerSecond := 1024;
  fBlackListUriReloadMin := 1440;
end;

procedure THttpProxyServerMainSettings.ResolveBufferSizes(UseTls: boolean;
  out ReadBytes, StreamBytes: integer);
var
  streamkb, readkb: integer;
begin
  streamkb := fStreamBufferKB;
  if streamkb = 0 then
  begin
    streamkb := 32;
    {$ifndef CPU32}
    if not UseTls and
       (SystemMemorySize > 1 shl 30) then
      streamkb := 64;
    {$endif CPU32}
  end
  else if (streamkb < 32) or
          (streamkb > 1024) or
          (NextPowerOfTwo(streamkb) <> cardinal(streamkb)) then
    EHttpProxyServer.RaiseUtf8(
      'StreamBufferKB=% must be 0 or a power of two from 32 to 1024', [streamkb]);
  readkb := fReadBatchKB;
  if readkb = 0 then
    readkb := streamkb
  else if (readkb < 32) or
          (readkb > 1024) or
          ((readkb and 31) <> 0) then
    EHttpProxyServer.RaiseUtf8(
      'ReadBatchKB must be 0 or a multiple of 32 from 32 to 1024', [readkb]);
  ReadBytes := readkb shl 10;
  StreamBytes := streamkb shl 10;
end;

function THttpProxyTlsSettings.SetupTls(var tls: TNetTlsContext): boolean;
var
  password: RawUtf8;
begin
  if (self <> nil) and
     fRequireClientCertificates and
     fOptionalClientCertificates then
    EHttpProxyServer.RaiseU('Conflicting client certificate settings');
  if (self <> nil) and
     (fOptionalClientCertificates or
      fRequireClientCertificates) and
     ((fCertificateFile = '') or
      (fCACertificatesFile = '')) then
    EHttpProxyServer.RaiseU(
      'Client authentication requires a server certificate and client CA file');
  result := (self <> nil) and
            ((fCertificateFile <> '') or
             (fCACertificatesFile <> ''));
  if not result then
    exit;
  password := tls.PrivatePassword;
  if password = '' then
    password := fPrivateKeyPassword;
  InitNetTlsContext(tls, {server=}true, fCertificateFile,
    fPrivateKeyFile, password, fCACertificatesFile);
  tls.ClientCertificateOptional := fOptionalClientCertificates;
  tls.ClientCertificateAuthentication := fRequireClientCertificates;
end;


{ THttpProxyServerSettings }

constructor THttpProxyServerSettings.Create;
begin
  // redirect to AutoCreateFields(self);
  inherited Create;
  // set default values in this main instance
  fCgiMaxProcesses := 64;
  fCgiMaxBufferedKB := 256 shl 10;
  fDiskCache.Path := Executable.ProgramFilePath + 'proxycache';
  fDiskCache.TimeoutSec := 4 * SecsPerHour; // TTL on disk = 4 hours
  fMemCache.MaxSizeKB := 4;
  fMemCache.TimeoutSec := 15 * SecsPerMin;  // TTL in memory = 15 minutes
  if fUrlSettingsClass = nil then
    fUrlSettingsClass := THttpProxyUrlSettings;
end;

procedure THttpProxyServerSettings.EnableConfigPreprocessing(
  const Defines: TRawUtf8DynArray);
begin
  fConfigPreproc.Flags := [jppStrictInclude, jppStrictVariables,
    jppValidateUtf8, jppJsonImplicitObject, jppNoComments];
  fConfigPreproc.Defines := copy(Defines, 0, length(Defines));
  fConfigPreprocess := true;
end;

function THttpProxyServerSettings.LoadConfigFile(
  const FileName: TFileName): RawUtf8;
begin
  if fConfigPreprocess then
    result := JsonPreprocessFromFile(FileName, fConfigPreproc)
  else
    result := JsonNormalizeFromFile(FileName);
end;

procedure THttpProxyServerSettings.LoadVirtualHosts(const FileName: TFileName);
var
  i, j, first: integer;
  routes: TFileName;
  settings: THttpProxyServerSettings;
  json: RawUtf8;

  procedure ResolveFile(var fn: TFileName);
  begin
    if not IsExpandedPath(fn) then
      fn := ExtractPath(FileName) + fn;
  end;

begin
  if (fUrl <> nil) or
     (fHosts <> nil) then
    EHttpProxyServer.RaiseU('LoadVirtualHosts requires empty settings');
  settings := self; // ObjectLoadJson takes a var parameter, not Self
  json := LoadConfigFile(FileName);
  if (json = '') or
     (GotoNextNotSpace(pointer(json))^ <> '{') or
     not IsValidJson(json, {strict=}true) or
     not ObjectLoadJson(settings, json, nil, [jpoHandleCustomVariants]) or
     (fHosts = nil) or
     (fUrl <> nil) then
    EHttpProxyServer.RaiseUtf8('Invalid virtual host configuration %', [FileName]);
  for i := 0 to length(fHosts) - 1 do
  begin
    if fHosts[i] = nil then
      EHttpProxyServer.RaiseUtf8('Empty virtual host in %', [FileName]);
    ResolveFile(fHosts[i].fCertificateFile);
    ResolveFile(fHosts[i].fPrivateKeyFile);
    ResolveFile(fHosts[i].fCACertificatesFile);
    routes := fHosts[i].RoutesFile;
    ResolveFile(routes);
    first := length(fUrl);
    if AddFromFile(routes) = 0 then
      EHttpProxyServer.RaiseUtf8('Missing virtual host routes in %', [routes]);
    for j := first to length(fUrl) - 1 do
      fUrl[j].fVirtualHost := fHosts[i];
  end;
end;

function THttpProxyServerSettings.AddUrl(
  one: THttpProxyUrlSettings): THttpProxyUrlSettings;
begin
  result := one;
  if result <> nil then
    if (result.Source = '') and
       (not Assigned(result.OnRequest)) and
       (result.ReturnStatus = 0) and
       (result.Redirect = '') then
      FreeAndNil(result)
    else
      // will be owned as a new TSynAutoCreateFields fUri[] instance
      PtrArrayAdd(fUrl, result);
end;

function THttpProxyServerSettings.CreateUrlSettings: THttpProxyUrlSettings;
begin
  result := fUrlSettingsClass.Create;
end;

function THttpProxyServerSettings.AddFolder(const folder: TFileName;
  const uri: RawUtf8; RaiseExceptionOnNonExistingFolder: ESynExceptionClass): THttpProxyUrlSettings;
begin
  if RaiseExceptionOnNonExistingFolder <> nil then
    if not DirectoryExists(folder) then
      RaiseExceptionOnNonExistingFolder.RaiseUtf8(
        '%.AddFolder: % does not exist', [self, folder]);
  result := CreateUrlSettings; // virtual method
  result.Url := uri;
  if RaiseExceptionOnNonExistingFolder = nil then
    RaiseExceptionOnNonExistingFolder := EHttpProxyServer;
  result.Source := StringToUtf8(EnsureDirectoryExists(
    folder, RaiseExceptionOnNonExistingFolder));
  result := AddUrl(result);
end;

function THttpProxyServerSettings.AddProxy(
  const remoteuri, localuri: RawUtf8): THttpProxyUrlSettings;
begin
  if not IsHttp(remoteuri) then
    EHttpProxyServer.RaiseUtf8('%.AddRemote(%)', [self, remoteuri]);
  result := CreateUrlSettings;
  result.Url := localuri;
  result.Source := remoteuri;
  result := AddUrl(result);
end;

function THttpProxyServerSettings.AddAsyncProxy(
  const remoteuri, localuri: RawUtf8): THttpProxyUrlSettings;
begin
  if not IsHttp(remoteuri) then
    EHttpProxyServer.RaiseUtf8('%.AddAsyncProxy(%)', [self, remoteuri]);
  result := CreateUrlSettings;
  result.Url := localuri;
  result.Source := remoteuri;
  result.SetOptions([hpoReverseProxy]);
  result.Methods := [urmGet, urmHead, urmPost, urmPut, urmDelete,
    urmOptions, urmPatch];
  result := AddUrl(result);
end;

function THttpProxyServerSettings.AddFastCgi(
  const fcgiuri, localuri: RawUtf8): THttpProxyUrlSettings;
begin
  if not IdemPChar(pointer(fcgiuri), 'FCGI://') then
    EHttpProxyServer.RaiseUtf8('%.AddFastCgi(%)', [self, fcgiuri]);
  result := CreateUrlSettings;
  result.Url := localuri;
  result.Source := fcgiuri;
  result.Methods := [urmGet, urmHead, urmPost, urmPut, urmDelete,
    urmOptions, urmPatch];
  result := AddUrl(result);
end;

function THttpProxyServerSettings.AddCgi(const folder: TFileName;
  const localuri: RawUtf8; const interpreter: TFileName): THttpProxyUrlSettings;
begin
  result := THttpProxyUrlSettings.Create;
  result.Url := localuri;
  FormatUtf8('cgi://%', [folder], result.fSource);
  result.CgiInterpreter := interpreter;
  result.Methods := [urmGet, urmHead, urmPost, urmPut, urmDelete,
    urmOptions, urmPatch];
  result := AddUrl(result);
end;

function THttpProxyServerSettings.AddEvent(
  const request: TOnHttpProxyServerRequest; const uri: RawUtf8): THttpProxyUrlSettings;
begin
  if not Assigned(request) then
    EHttpProxyServer.RaiseUtf8('%.AddEvent(nil)', [self]);
  result := CreateUrlSettings;
  result.Url := uri;
  result.OnRequest := request;
  result := AddUrl(result);
end;

procedure ValidateProxySet(const Fields: TDocVariantData; const Name: RawUtf8;
  Info: PRttiInfo);
var
  i, j: PtrInt;
  values: PDocVariantData;
  value: RawUtf8;
  r: TRttiCustom;
begin
  i := Fields.GetValueIndex(Name);
  if i < 0 then
    exit;
  if not _SafeArray(Fields.Values[i], values) then
    EHttpProxyServer.RaiseUtf8('Expected an array for "%"', [Name]);
  r := Rtti.RegisterType(Info);
  for j := 0 to values^.Count - 1 do
    if (not VariantToUtf8(values^.Values[j], value)) or
       // RTTI set parser ignores unknown names; fail closed here
       (r.GetEnumFromText(pointer(value), length(value)) < 0) then
      EHttpProxyServer.RaiseUtf8('Unknown "%" value "%"', [Name, value]);
end;

// skip the already validated option aliases, preserving the original JSON of
// unrelated properties (e.g. RawJson or numeric values on descendant classes)
function ProxyJsonWithoutOptionBooleans(const Json: RawUtf8;
  const Fields: TDocVariantData): RawUtf8;
var
  r: TRttiCustom;
  parser: TJsonParser;
  p, e: PUtf8Char;
  i: PtrInt;
  w: TTextWriter;
  temp: TTextWriterStackBuffer;
begin
  r := Rtti.RegisterType(TypeInfo(THttpProxyUrlOptions));
  parser.Init({strict=}true, nil);
  p := GotoNextNotSpace(pointer(Json)) + 1; // skip initial '{'
  w := TTextWriter.CreateOwnedStream(temp);
  try
    w.AddDirect('{');
    for i := 0 to Fields.Count - 1 do
    begin
      parser.State := stPropName;
      e := parser.GotoEnd(p);
      if (e = nil) or
         (e^ <> ':') then
        EHttpProxyServer.RaiseU('Invalid proxy route settings');
      parser.State := stValue;
      e := parser.GotoEnd(e + 1);
      if (e = nil) or
         not (e^ in [',', '}']) or
         ((e^ = '}') <> (i = Fields.Count - 1)) then
        EHttpProxyServer.RaiseU('Invalid proxy route settings');
      if r.GetEnumFromText(pointer(Fields.Names[i]), length(Fields.Names[i])) < 0 then
      begin
        w.AddNoJsonEscape(p, e - p);
        w.AddComma;
      end;
      p := e + 1;
    end;
    w.CancelLastComma;
    w.AddDirect('}');
    w.SetText(result);
  finally
    w.Free;
  end;
end;

function THttpProxyServerSettings.NormalizeUrlSettings(const Json: RawUtf8): RawUtf8;
begin
  result := Json; // do nothing by default
end;

function THttpProxyServerSettings.LoadUrlSettings(One: THttpProxyUrlSettings;
  const Json: RawUtf8): boolean;
var
  fields: TDocVariantData;
  policy: TProxyHeaderPolicy;
  capture: TProxyHeaderCapturePlan;
  template: TProxyHeaderTemplate;
  authentication: THttpAuthBindings;
  defaults, enabled, disabled: THttpProxyUrlOptions;
  input: RawUtf8;
begin
  // validate the exact expected JSON input format (less tolerant than RTTI)
  if not fields.InitJson(Json, JSON_FAST) or
     not fields.IsObject then
    EHttpProxyServer.RaiseU('Missing proxy route settings');
  if fields.Exists('url') then
    EHttpProxyServer.RaiseU(
      'Legacy Url is not supported in JSON routes: use Path and StripPrefix');
  ValidateProxySet(fields, 'methods', TypeInfo(TUriRouterMethods));
  ValidateProxySet(fields, 'options', TypeInfo(THttpProxyUrlOptions));
  // preserve constructor defaults (e.g. WAPT client-certificate policies)
  defaults := One.Options;
  try
    if fields.GetSetFromBooleans(TypeInfo(THttpProxyUrlOptions),
         enabled, disabled) <> 0 then
      input := ProxyJsonWithoutOptionBooleans(Json, fields)
    else
      input := Json;
  except
    on E: EDocVariant do
      EHttpProxyServer.RaiseUtf8('Invalid proxy route options: %', [E.Message]);
  end;
  // RTTI JSON decoding and compiling
  if not ObjectLoadJson(One, input, nil, [jpoHandleCustomVariants]) then
    EHttpProxyServer.RaiseU('Invalid proxy route settings');
  One.Options := (defaults + One.Options + enabled) - disabled;
  if not (hpoDisabled in One.Options) then
  begin
    if One.Path = '' then
      EHttpProxyServer.RaiseUtf8('Missing proxy path pattern in %', [One]);
    // report bad file entries here; compile the immutable runtime copy at Start
    try
      HttpAuthCompile(One.Authentication, authentication);
    except
      on E: EDigest do
        EHttpProxyServer.RaiseUtf8('Invalid authentication for %: %',
          [One.Path, E.Message]);
    end;
    CompileProxyHeaderPolicy(One.RequestHeaders, true, One.Path, policy, capture);
    if (policy <> nil) and
       not (hpoReverseProxy in One.Options) then
      EHttpProxyServer.RaiseUtf8('request-headers requires reverse-proxy for %', [One.Path]);
    CompileProxyHeaderPolicy(One.ResponseHeaders, false, One.Path, policy, capture);
    ProxyHostPattern(One.Host); // validate at file load, even before Start
    CompileProxyReturn(One, policy, template, capture);
  end;
  result := true;
end;

function THttpProxyServerSettings.AddFromFile(const FileName: TFileName): integer;
var
  json, item: RawUtf8;
  p, e: PUtf8Char;
  saved, i, entry: PtrInt;

  procedure AddObject(const Definition: RawUtf8);
  var
    one: THttpProxyUrlSettings;
    normalized: RawUtf8;
  begin
    one := CreateUrlSettings;
    try
      try
        normalized := NormalizeUrlSettings(Definition);
        if (normalized <> Definition) and
           ((normalized = '') or
            (GotoNextNotSpace(pointer(normalized))^ <> '{') or
            not IsValidJson(normalized, {strict=}true)) then
          EHttpProxyServer.RaiseU('Invalid normalized proxy route settings');
        if not LoadUrlSettings(one, normalized) then
          exit;
        one := AddUrl(one);
        if one = nil then
          EHttpProxyServer.RaiseU('Missing proxy source or request handler');
        one := nil; // now owned by fUrl[]
      except
        on E: EHttpProxyServer do
          EHttpProxyServer.RaiseUtf8('% at entry %: %', [FileName, entry, E.Message]);
      end;
    finally
      one.Free;
    end;
  end;

begin
  json := LoadConfigFile(FileName); // support also e.g. JSONC or HJSON
  p := pointer(json);
  if p <> nil then
    p := GotoNextNotSpace(p);
  if (p = nil) or
     not (p^ in ['{', '[']) or
     not IsValidJson(json, true) then
    EHttpProxyServer.RaiseUtf8('Expected a JSON route object or array in %',
      [FileName]);
  saved := length(fUrl);
  entry := 1;
  try
    if p^ = '{' then
      AddObject(json)
    else
    begin
      p := GotoNextNotSpace(p + 1);
      while p^ <> ']' do
      begin
        if p^ <> '{' then
          EHttpProxyServer.RaiseUtf8('Expected a route object in % at entry %',
            [FileName, entry]);
        e := GotoEndJsonItemStrict(p);
        if e = nil then
          EHttpProxyServer.RaiseUtf8('Invalid route object in % at entry %',
            [FileName, entry]);
        FastSetString(item, p, e);
        AddObject(item);
        p := e; // strict parser stopped at the comma or array terminator
        if p^ <> ']' then
          p := GotoNextNotSpace(p + 1);
        inc(entry);
      end;
    end;
  except
    for i := saved to length(fUrl) - 1 do
      fUrl[i].Free;
    SetLength(fUrl, saved);
    raise;
  end;
  result := length(fUrl) - saved;
end;

function THttpProxyServerSettings.AddFromFiles(
  const settingsfolder, mask: TFileName): integer;
var
  F: TSearchRec;
  fn: TFileName;
  json: RawUtf8;
  one: THttpProxyUrlSettings;
begin
  result := 0;
  if (settingsfolder = '') or
     (FindFirst(MakePath([settingsfolder, mask]), faAnyFile - faDirectory, F) <> 0) then
    exit;
  try
    repeat
      if SearchRecValidFile(F) then
      begin
        MakePath([settingsfolder, F.Name], fn);
        one := CreateUrlSettings;
        try
          try
            json := LoadConfigFile(fn);
          except
            on E: EPreprocException do
              json := ''; // skip this file, as on a normalization failure
          end;
          // normalize route objects; let the legacy decoder handle other roots
          // (e.g. a custom RTTI reader installed by an application)
          if (json <> '') and
             (GotoNextNotSpace(pointer(json))^ = '{') then
            json := NormalizeUrlSettings(json);
          // keep the legacy unquoted-name format, including for RawJson fields,
          // and check the reformatting success after the normalization hook
          if (json <> '') and
             JsonNormalizeToObject(one, json, nil,
               JSONPARSER_TOLERANTOPTIONS) then
          begin
            one := AddUrl(one);
            if one <> nil then
              inc(result);
            one := nil; // AddUrl owns or has freed the instance
          end;
        finally
          one.Free;
        end;
      end;
    until FindNext(F) <> 0;
  finally
    FindClose(F);
  end;
end;

{ location selection for THttpProxyServer }

// distinguish invalid request syntax from a well-formed but forbidden path
function NormalizeProxyLocationPath(const Target: RawUtf8; var Path: RawUtf8): cardinal;
var
  p, e: PUtf8Char;
  decoded: AnsiChar;
  escaped: boolean;
  len: PtrInt;
begin
  result := HTTP_BADREQUEST;
  if (Target = '') or
     (Target[1] <> '/') or
     HasControlChars(pointer(Target), length(Target)) or
     (PosExChar(' ', Target) <> 0) or
     (PosExChar('#', Target) <> 0) or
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
        begin
          result := HTTP_FORBIDDEN;
          exit;
        end;
      '%':
        begin
          if (e - p < 3) or
             not HexToChar(@p[1], @decoded) then
            exit;
          // an encoded dot is valid within a filename: check for traversal
          // segments after decoding, but never accept encoded separators,
          // controls or another percent escape
          if decoded in [#0..#31, #127, '/', '\', '%', '?', '#', ';'] then
          begin
            result := HTTP_FORBIDDEN;
            exit;
          end;
          escaped := true;
          inc(p, 2);
        end;
    end;
    inc(p);
  end;
  if len = length(Target) then
    Path := Target
  else
    FastSetString(Path, pointer(Target), len);
  if escaped then
    Path := UrlDecodeName(Path); // decode only the terminated path, never the query
  len := length(Path);
  if (PosEx('//', Path) <> 0) or
     (PosEx('/./', Path) <> 0) or
     (PosEx('/../', Path) <> 0) or
     (copy(Path, len - 1, 2) = '/.') or
     (copy(Path, len - 2, 3) = '/..') then
    result := HTTP_FORBIDDEN
  else
    result := HTTP_SUCCESS;
end;

type
  THttpProxyLocation = class
  public
    Settings: THttpProxyUrlSettings;
    Path: RawUtf8;        // literal segment mount for Pascal helpers only
    HostPattern: RawUtf8; // uppercased, empty = any host
    Matcher, HostMatcher: TMatchs;
    Router: TUriRouter; // supplies RouteOpaque and RouteAt for the selected route
    constructor Create(Route: THttpProxyUrl; const OnExecute: TOnHttpServerRequest);
    destructor Destroy; override;
  end;
  THttpProxyLocationObjArray = array of THttpProxyLocation;

  THttpProxyLocationRouter = class(TUriRouter)
  protected
    fOwner: THttpProxyServer;
    fLocations: array of THttpProxyLocationObjArray; // group zero for legacy routes
    function SelectLocation(Group: integer; const Path, Host: RawUtf8;
      Met: TUriRouterMethod): THttpProxyLocation;
    function DoDispatch(Ctxt: THttpServerRequestAbstract; Early: boolean): cardinal;
  public
    constructor Create(Owner: THttpProxyServer); reintroduce;
    destructor Destroy; override;
    procedure Build(const Routes: THttpProxyUrlObjArray);
    function DispatchRequest(Ctxt: THttpServerRequestAbstract): cardinal;
    function DispatchEarly(Ctxt: THttpServerRequestAbstract): cardinal;
  end;

{ THttpProxyLocation }

const
  LOCATION_METHODS: TUriRouterMethods = [low(TUriRouterMethod)..high(TUriRouterMethod)];

constructor THttpProxyLocation.Create(Route: THttpProxyUrl;
  const OnExecute: TOnHttpServerRequest);
var
  pattern, prefix, capture: RawUtf8;
  i, n: PtrInt;
  ignorecase: boolean;
begin
  inherited Create;
  Settings := Route.Settings;
  HostPattern := ProxyHostPattern(Settings.Host);
  if (HostPattern <> '') and
     (HostPattern[1] <> '[') and
     ((PosExChar('*', HostPattern) <> 0) or
      (PosExChar('?', HostPattern) <> 0)) then
    HostMatcher := TMatchs.Create(TRawUtf8DynArrayFrom([HostPattern]), true);
  if Route.Source = hpsUndefined then
    EHttpProxyServer.RaiseUtf8('Unusable source % for location %',
      [Settings.Source, Settings.Path]);
  if Settings.Path <> '' then
  begin
    if Settings.Url <> '' then
      EHttpProxyServer.RaiseUtf8('Path cannot be combined with Url: %',
        [Settings.Path]);
    pattern := Settings.Path;
    ignorecase := copy(pattern, 1, 4) = '(?i)';
    if ignorecase then
      delete(pattern, 1, 4);
    if (pattern = '') or
       (pattern[1] <> '/') or
       (PosEx('//', pattern) <> 0) or
       (PosEx('/./', pattern) <> 0) or
       (PosEx('/../', pattern) <> 0) or
       (copy(pattern, length(pattern) - 1, 2) = '/.') or
       (copy(pattern, length(pattern) - 2, 3) = '/..') then
      EHttpProxyServer.RaiseUtf8('Invalid path pattern %', [Settings.Path]);
    for i := 1 to length(pattern) do
      if not (pattern[i] in ['a'..'z', 'A'..'Z', '0'..'9', '/', '.', '_', '-',
                             '~', '*', '?']) then
        EHttpProxyServer.RaiseUtf8('Invalid path pattern %', [Settings.Path]);
    prefix := Settings.StripPrefix;
    n := length(prefix);
    if n <> 0 then
      if (prefix[1] <> '/') or
         (prefix[n] = '/') or
         (PosExChar('*', prefix) <> 0) or
         (PosExChar('?', prefix) <> 0) or
         (copy(pattern, 1, n) <> prefix) or
         ((length(pattern) > n) and
          (pattern[n + 1] <> '/')) then
        EHttpProxyServer.RaiseUtf8('Invalid strip-prefix % for %',
          [prefix, Settings.Path]);
    Matcher := TMatchs.Create(TRawUtf8DynArrayFrom([pattern]), ignorecase);
    // match on the normalized path, but dispatch from the original target
    capture := '';
  end
  else
  begin
    capture := Route.fFastCgiPrefix;
    Path := capture;
    if Path = '' then
      Path := '/';
  end;
  Router := TUriRouter.Create(TUriTreeNode);
  if capture <> '' then
    Router.Run(LOCATION_METHODS, capture, OnExecute, Route);
  Router.Run(LOCATION_METHODS, capture + '/', OnExecute, Route);
  Router.Run(LOCATION_METHODS, capture + '/*', OnExecute, Route);
end;

destructor THttpProxyLocation.Destroy;
begin
  Router.Free;
  Matcher.Free;
  HostMatcher.Free;
  inherited Destroy;
end;

{ THttpProxyLocationRouter }

constructor THttpProxyLocationRouter.Create(Owner: THttpProxyServer);
begin
  inherited Create(TUriTreeNode);
  fOwner := Owner;
end;

destructor THttpProxyLocationRouter.Destroy;
var
  i: PtrInt;
begin
  for i := 0 to length(fLocations) - 1 do
    ObjArrayClear(fLocations[i]);
  inherited Destroy;
end;

procedure THttpProxyLocationRouter.Build(const Routes: THttpProxyUrlObjArray);
var
  loc, other: THttpProxyLocation;
  i, j, group: PtrInt;
begin
  SetLength(fLocations, length(fOwner.Settings.Hosts) + 1);
  for i := 0 to length(Routes) - 1 do
  begin
    loc := THttpProxyLocation.Create(Routes[i], fOwner.OnExecute);
    try
      group := 0;
      if loc.Settings.fVirtualHost <> nil then
        group := loc.Settings.fVirtualHost.fRouteGroup;
      if PtrUInt(group) >= PtrUInt(length(fLocations)) then
        EHttpProxyServer.RaiseUtf8('Invalid virtual host route group=%', [group]);
      for j := 0 to length(fLocations[group]) - 1 do
      begin
        other := fLocations[group][j];
        if (loc.HostPattern = other.HostPattern) and
           (((loc.Matcher <> nil) and
             (other.Matcher <> nil) and
             (loc.Settings.Path = other.Settings.Path)) or
            ((loc.Matcher = nil) and
             (other.Matcher = nil) and
             (loc.Path = other.Path))) then
          EHttpProxyServer.RaiseUtf8('Duplicate location % %',
            [loc.Settings.Host, loc.Settings.Path + loc.Settings.Url]);
      end;
      PtrArrayAdd(fLocations[group], loc); // preserve rule declaration order
      loc := nil;
    finally
      loc.Free;
    end;
  end;
  Run(LOCATION_METHODS, '/', DispatchRequest);
  Run(LOCATION_METHODS, '/*', DispatchRequest);
end;

function THttpProxyLocationRouter.SelectLocation(Group: integer; const Path, Host: RawUtf8;
  Met: TUriRouterMethod): THttpProxyLocation;
var
  loc: THttpProxyLocation;
  i, n, prefixlen: PtrInt;
begin
  result := nil;
  prefixlen := -1;
  if cardinal(Group) >= cardinal(length(fLocations)) then
    exit;
  for i := 0 to length(fLocations[Group]) - 1 do
  begin
    loc := fLocations[Group][i];
    if loc.HostPattern <> '' then
      if Host = '' then
        continue
      else if loc.HostMatcher <> nil then
      begin
        if loc.HostMatcher.Match(Host) < 0 then
          continue;
      end
      else if loc.HostPattern <> Host then
        continue;
    if loc.Matcher <> nil then
    begin
      if loc.Matcher.Match(Path) >= 0 then
      begin
        result := loc;
        exit; // explicit rules always win in declaration order
      end;
      continue;
    end;
    // keep segment mounts from the Pascal helpers as a fallback
    n := length(loc.Path);
    if (n > prefixlen) and
       (length(Path) >= n) and
       CompareMem(pointer(Path), pointer(loc.Path), n) and
       ((loc.Path = '/') or
        (length(Path) = n) or
        (Path[n + 1] = '/')) and
       ((Met in loc.Settings.Methods) or
        loc.Settings.HasAccessPolicy) then
    begin
      prefixlen := n;
      result := loc;
    end;
  end;
end;

function THttpProxyLocationRouter.DoDispatch(Ctxt: THttpServerRequestAbstract;
  Early: boolean): cardinal;
var
  path, host, port, authority: RawUtf8;
  group: integer;
  front: THttpAsyncServerConnection;
  met: TUriRouterMethod;
  loc: THttpProxyLocation;
begin
  result := NormalizeProxyLocationPath(Ctxt.Url, path);
  if result <> HTTP_SUCCESS then
    exit;
  result := HTTP_NOTALLOWED;
  if not UriMethod(Ctxt.Method, met) then
    exit;
  group := 0;
  if fVirtualHosts in fOwner.fFlags then
  begin
    result := HTTP_BADREQUEST;
    if not Ctxt.InheritsFrom(THttpServerRequest) or
       not Ctxt.Connection.InheritsFrom(THttpAsyncServerConnection) then
      exit;
    front := THttpAsyncServerConnection(Ctxt.Connection);
    group := front.TlsHostIndex;
    if (fOwner.Settings.Hosts <> nil) and
       ((group <= 0) or
        (group >= length(fLocations))) then
    begin
      result := HTTP_MISDIRECTED_REQUEST;
      exit;
    end;
    authority := front.Http.Host;
    if authority <> '' then
    begin
      if not HttpParseHostAuthority(authority, host, port) then
        exit;
      host := UpperCaseU(host);
    end;
  end;
  result := HTTP_NOTFOUND;
  loc := SelectLocation(group, path, host, met);
  if loc = nil then
    exit;
  result := HTTP_NOTALLOWED;
  if not (met in loc.Settings.Methods) then
    exit;
  if Early then
    result := loc.Router.Process(Ctxt, fOwner.OnExecute, fOwner.OnEarlyExecute)
  else
  begin
    result := loc.Router.Process(Ctxt);
    if result = 0 then
      result := HTTP_NOTFOUND;
  end;
end;

function THttpProxyLocationRouter.DispatchEarly(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := DoDispatch(Ctxt, true);
end;

function THttpProxyLocationRouter.DispatchRequest(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := DoDispatch(Ctxt, false);
end;


{ THttpProxyServer }

// resolve directly from the header buffer, without allocating any hop list
// - RemoteIP and ForwardedFor initially hold the actual trusted TCP peer
// - validate the entire field before changing either output, including any
// discarded prefix, duplicate field or hop-by-hop nomination
function ParseProxyForwardedFor(Proxy: THttpProxyServer;
  const Headers: RawUtf8; var RemoteIP, ForwardedFor: RawUtf8): boolean;
const
  MAX_HOPS = 32;
  MAX_CHAIN_BYTES = 2048;
  XFF = 'X-FORWARDED-FOR:';
  CONN = 'CONNECTION:';
var
  p, q, limit, value, valueend, first, last, resolved, dest: PUtf8Char;
  n, count, resolvedlen, chainlen, peerlen: PtrInt;
  ip: TIpAddr;
  trusted: boolean;
begin
  result := false;
  value := nil;
  valueend := nil;
  p := pointer(Headers);
  limit := p + length(Headers);
  while p < limit do
  begin
    q := PosChar(p, limit - p, #10);
    if q = nil then
      q := limit;
    n := q - p;
    if (n > 0) and
       (p[n - 1] = #13) then
      dec(n);
    if (n >= length(XFF)) and
       IdemPChar(p, XFF) then
    begin
      if (value <> nil) or
         (n - length(XFF) > MAX_CHAIN_BYTES) then
        exit;
      value := p + length(XFF);
      valueend := p + n;
    end
    else if (n > length(CONN)) and
            IdemPChar(p, CONN) then
      if not ParseConnectionHeader(p + length(CONN), n - length(CONN), nil) then
        exit;
    if q = limit then
      break;
    p := q + 1;
  end;
  if value = nil then
    exit;
  // traverse from the trusted peer towards the client, retaining only the
  // suffix up to and including the first untrusted address; continue checking
  // syntax and bounds to the left, but no more subnet lookups are needed
  p := valueend;
  count := 0;
  chainlen := 0;
  resolved := nil;
  resolvedlen := 0;
  trusted := true;
  repeat
    q := p;
    while (q > value) and
          (q[-1] <> ',') do
      dec(q);
    first := q;
    last := p;
    while (first < last) and
          (first^ in [' ', #9]) do
      inc(first);
    while (last > first) and
          (last[-1] in [' ', #9]) do
      dec(last);
    n := last - first;
    if (count = MAX_HOPS) or
       not IpAddrFromBuffer(first, n, ip) then
      exit;
    inc(count);
    if trusted then
    begin
      resolved := first;
      resolvedlen := n;
      inc(chainlen, n + 2); // normalized comma+space after each retained hop
      trusted := Proxy.IsTrustedProxy(ip);
    end;
    if q = value then
      break;
    p := q - 1;
  until false;
  // the retained suffix is now entirely validated: copy it once, normalizing
  // optional whitespace, then append the original peer - no IP reparsing
  peerlen := length(RemoteIP);
  dest := FastSetString(ForwardedFor, chainlen + peerlen);
  p := resolved;
  n := valueend - p;
  repeat
    count := GetNextItemBufferLen(p, n, ',', first, {TrimValue=}true);
    MoveFast(first^, dest^, count);
    inc(dest, count);
    dest[0] := ',';
    dest[1] := ' ';
    inc(dest, 2);
  until p = nil;
  MoveFast(pointer(RemoteIP)^, dest^, peerlen);
  FastSetString(RemoteIP, resolved, resolvedlen);
  result := true;
end;

procedure THttpProxyServer.CompileTrustedProxies;
var
  i: PtrInt;
begin
  SetLength(fTrustedNetworks, length(fSettings.Server.TrustedProxies));
  for i := 0 to length(fTrustedNetworks) - 1 do
    if not IpSubNetFromText(fSettings.Server.TrustedProxies[i], fTrustedNetworks[i]) or
       (fTrustedNetworks[i].Prefix = 0) then // never trust the whole Internet
      EHttpProxyServer.RaiseUtf8('Invalid TrustedProxies entry "%"',
        [fSettings.Server.TrustedProxies[i]]);
end;

function THttpProxyServer.IsTrustedProxy(const Ip: TIpAddr): boolean;
var
  i: PtrInt;
  p: PIpSubNet;
begin
  result := true;
  p := pointer(fTrustedNetworks);
  for i := 1 to length(fTrustedNetworks) do
    if IpSubNetMatch(p^, Ip) then
      exit
    else
      inc(p);
  result := false;
end;

procedure THttpProxyServer.ResolveRemoteIP(Connection: THttpAsyncServerConnection;
  const Headers: RawUtf8; var RemoteIP, ForwardedFor: RawUtf8);
var
  peer: PIpAddr;
begin
  // RemoteIP is initially the original address; Unix peers are never trusted
  ForwardedFor := '';
  peer := @Connection.Peer;
  if not (peer.Family in [nfIP4, nfIP6]) then
    exit;
  Connection.GetPeerIP(RemoteIP);
  ForwardedFor := RemoteIP;
  if IsTrustedProxy(peer^) then
    ParseProxyForwardedFor(self, Headers, RemoteIP, ForwardedFor);
end;

constructor THttpProxyServer.Create(aSettings: THttpProxyServerSettings);
begin
  inherited Create; // call TSynAutoCreateFields
  fCgiSafe.Init;
  fLog := TSynLog;
  if aSettings = nil then
  begin
    fSettings := THttpProxyServerSettings.Create;
    include(fFlags, fSettingsOwned);
  end
  else
    fSettings := aSettings;
  if fHttpServerClass = nil then
    fHttpServerClass := THttpAsyncServer;
end;

destructor THttpProxyServer.Destroy;
begin
  if fServer <> nil then
    fServer.Shutdown; // set flag ASAP
  Stop;
  if fSettingsOwned in fFlags then
    fSettings.Free;
  fSettings := nil;
  ObjArrayClear(fGC);
  fCgiSafe.Done;
  inherited Destroy;
end;

procedure THttpProxyServer.PrepareHostCredential(HostIndex: integer;
  const CertFile, KeyFile: TFileName; out Credential: TNetTlsCredential);
var
  host: THttpProxyVirtualHost;
  tls: TNetTlsContext;
begin
  if cardinal(HostIndex) >= cardinal(length(fCredentials)) then
    EHttpProxyServer.RaiseUtf8('Invalid virtual host index %', [HostIndex]);
  host := fSettings.Hosts[HostIndex];
  InitNetTlsContext(tls);
  if (CertFile = '') or
     not host.SetupTls(tls) then
    EHttpProxyServer.RaiseUtf8('Missing certificate for %', [host.Names[0]]);
  // read once: an empty PFX must never select the default Windows store
  tls.CertificateBin := StringFromFile(CertFile);
  if tls.CertificateBin = '' then
    EHttpProxyServer.RaiseUtf8('Empty or unreadable certificate for %', [host.Names[0]]);
  StringToUtf8(CertFile, tls.CertificateFile);
  StringToUtf8(KeyFile, tls.PrivateKeyFile);
  PrepareNetTlsCredential(tls, host.Names[0], Credential);
end;

procedure THttpProxyServer.PublishHostCredential(HostIndex: integer;
  const Credential: TNetTlsCredential);
var
  previous: INetTls;
begin
  if (cardinal(HostIndex) >= cardinal(length(fCredentials))) or
     (Credential.Provider = nil) or
     (Credential.Context.AcceptCert = nil) then
    EHttpProxyServer.RaiseUtf8('Invalid prepared credential for host %', [HostIndex]);
  fCredentialLock.Lock;
  try
    previous := fCredentials[HostIndex].Provider;
    fCredentials[HostIndex] := Credential;
  finally
    fCredentialLock.UnLock;
  end;
  previous := nil;
end;

procedure THttpProxyServer.ReloadHostCertificate(HostIndex: integer);
var
  host: THttpProxyVirtualHost;
  credential: TNetTlsCredential;
begin
  if cardinal(HostIndex) >= cardinal(length(fCredentials)) then
    EHttpProxyServer.RaiseUtf8('Invalid virtual host index %', [HostIndex]);
  host := fSettings.Hosts[HostIndex];
  PrepareHostCredential(HostIndex, host.CertificateFile, host.PrivateKeyFile,
    credential);
  PublishHostCredential(HostIndex, credential);
end;

procedure THttpProxyServer.LoadHostCertificate(HostIndex: integer);
begin
  ReloadHostCertificate(HostIndex);
end;

function THttpProxyServer.SelectCredential(const Name: RawUtf8;
  Context: PNetTlsContext; var Tls: INetTls): integer;
var
  i: PtrInt;
begin
  result := 0;
  Tls := nil;
  if IsDnsHostName(pointer(Name)) and
     (StrLen(pointer(Name)) = length(Name)) then
    for i := 0 to length(fSettings.Hosts) - 1 do
      if FindPropName(pointer(fSettings.Hosts[i].Names), Name,
                      length(fSettings.Hosts[i].Names)) >= 0 then
      begin
        fCredentialLock.Lock;
        try
          Tls := fCredentials[i].Provider;
          if Tls <> nil then
          begin
            Context^ := fCredentials[i].Context;
            result := i + 1;
          end;
        finally
          fCredentialLock.UnLock;
        end;
        exit;
      end;
end;

procedure THttpProxyServer.PrepareVirtualHosts;
var
  i, j: PtrInt;
  names: TRawUtf8DynArray;
  name: RawUtf8;
begin
  if fSettings.Hosts = nil then
    exit;
  if (psoHttpsSelfSigned in fSettings.Server.Options) or
     (fSettings.Server.CertificateFile <> '') or
     (fSettings.Server.PrivateKeyFile <> '') or
     (fSettings.Server.PrivateKeyPassword <> '') or
     (fSettings.Server.CACertificatesFile <> '') or
     fSettings.Server.OptionalClientCertificates or
     fSettings.Server.RequireClientCertificates then
    EHttpProxyServer.RaiseU('Specify certificates on each virtual host');
  for i := 0 to high(fSettings.Url) do
    if (fSettings.Url[i].fVirtualHost = nil) or
       (fSettings.Url[i].Host <> '') then
      EHttpProxyServer.RaiseUtf8('Ambiguous virtual host route %', [fSettings.Url[i].Path])
    else if (hpoRequireClientCertificate in fSettings.Url[i].Options) and
            not (fSettings.Url[i].fVirtualHost.OptionalClientCertificates or
                 fSettings.Url[i].fVirtualHost.RequireClientCertificates) then
      EHttpProxyServer.RaiseUtf8('Client authentication disabled for %', [fSettings.Url[i].Path]);
  SetLength(fCredentials, length(fSettings.Hosts));
  for i := 0 to high(fCredentials) do
  begin
    if (fSettings.Hosts[i] = nil) or
       (fSettings.Hosts[i].Names = nil) then
      EHttpProxyServer.RaiseU('Missing virtual host names');
    fSettings.Hosts[i].fRouteGroup := i + 1;
    for j := 0 to high(fSettings.Hosts[i].Names) do
    begin
      name := fSettings.Hosts[i].Names[j];
      if not IsDnsHostName(pointer(name)) or
         (StrLen(pointer(name)) <> length(name)) or
         (FindPropName(pointer(names), name, length(names)) >= 0) then
        EHttpProxyServer.RaiseUtf8('Invalid or duplicate virtual host %', [name]);
      SetLength(names, length(names) + 1);
      names[high(names)] := name;
    end;
    LoadHostCertificate(i);
  end;
end;

procedure  THttpProxyServer.SetServer(var aOptions: THttpServerOptions);
begin
  if fCredentials <> nil then
    fServer := fHttpServerClass.CreateVirtualHosts(fSettings.Server.Port,
      fSettings.Server.ThreadCount, aOptions, fLog, SelectCredential)
  else
    fServer := fHttpServerClass.Create(fSettings.Server.Port, nil, nil, '',
    fSettings.Server.ThreadCount, 30000, aOptions, fLog);
  if fSettings.Server.ServerName <> '' then
    fServer.ServerName := fSettings.Server.ServerName; // override 'mORMot (OS)'
  if fServer.Logger <> nil then
    fServer.Logger.Settings := fSettings.Server.Log;   // override default
end;

procedure THttpProxyServer.Start(const aPrivateKeyPassword: SpiUtf8);
var
  {%H-}log: ISynLog;
  hso: THttpServerOptions;
  early, responsepolicies, authroutes: boolean;
  readbytes: integer;
  tls: TNetTlsContext;
  fav: RawByteString;
  i: PtrInt;
  s: THttpProxyUrlSettings;
begin
  // settings may contain inline credentials and file decryption passwords
  fLog.EnterLocal(log, 'Start', [], self);
  if Assigned(log) then
    include(fFlags, fHasLog);
  if fServer <> nil then
    EHttpProxyServer.RaiseUtf8('Duplicated %.Start', [self]);
  fCredentials := nil; // no listener or handshakes yet
  try
    PrepareVirtualHosts;
  except
    fCredentials := nil;
    raise;
  end;
  CompileTrustedProxies; // validate before opening the listener
  fCgiStopping := false;
  if fSettings.CgiMaxProcesses <= 0 then
    fSettings.CgiMaxProcesses := 64;
  if fSettings.CgiMaxBufferedKB <= 0 then
    fSettings.CgiMaxBufferedKB := 256 shl 10;
  // compute THttpAsyncServer options from settings
  hso := [hsoNoXPoweredHeader,  // we better hide ourself
          hsoIncludeDateHeader, // as most proxies do
          // hsoThreadSmooting, // REST-oriented
          hsoWriteDirect];      // much better socket scaling
  if Assigned(log) and
     (psoLogVerbose in fSettings.Server.Options) then
    include(hso, hsoLogVerbose);
  if psoAuditLog in fSettings.Server.Options then
    include(hso, hsoAuditLog);
  if psoExcludeDateHeader in fSettings.Server.Options then
    exclude(hso, hsoIncludeDateHeader);
  if psoReusePort in fSettings.Server.Options then
    include(hso, hsoReusePort);
  if psoEnableLogging in fSettings.Server.Options then
    include(hso, hsoEnableLogging);
  if psoRejectBotUserAgent in fSettings.Server.Options then
    include(hso, hsoRejectBotUserAgent);
  if psoBan40xIP in fSettings.Server.Options then
    include(hso, hsoBan40xIP);
  if fTrustedNetworks <> nil then
    include(hso, hsoHeadersUnfiltered);
  // async proxy routes need the original end-to-end request headers
  fFlags := fFlags - [fLocationRouting, fVirtualHosts];
  if fCredentials <> nil then
    fFlags := fFlags + [fLocationRouting, fVirtualHosts];
  early := false;
  responsepolicies := false;
  authroutes := false;
  for i := 0 to length(fSettings.Url) - 1 do
  begin
    s := fSettings.Url[i];
    if hpoDisabled in s.Options then
      continue;
    if hpoSendRemoteIPResponseHeader in s.Options then
      responsepolicies := true;
    if not VarIsEmptyOrNull(s.ResponseHeaders) then
    begin
      responsepolicies := true;
      include(hso, hsoHeadersUnfiltered); // $http_* on local routes too
    end;
    if s.Path <> '' then
      include(fFlags, fLocationRouting)
    else if s.StripPrefix <> '' then
      EHttpProxyServer.RaiseUtf8(
        'StripPrefix=% requires a Path pattern', [s.StripPrefix]);
    if (s.fVirtualHost <> nil) or
       (s.Host <> '') then
    begin
      if s.Path = '' then
        EHttpProxyServer.RaiseU('Host requires a Path pattern');
      include(fFlags, fVirtualHosts);
      include(hso, hsoStrictRequestHost);
    end;
    if s.Redirect <> '' then
      include(hso, hsoHeadersUnfiltered); // redirect variables use original headers
    if s.HasAccessPolicy or
       (s.MaxRequestBytes > 0) then
      early := true;
    if not VarIsEmptyOrNull(s.Authentication) then
    begin
      authroutes := true;
      include(hso, hsoHeadersUnfiltered);
    end;
    if hpoReverseProxy in s.fOptions then
    begin
      hso := hso + [hsoHeadersUnfiltered, hsoRelayWork];
      early := true; // also bound the buffered request before reading its body
    end;
  end;
  if (fSettings.Server.OptionalClientCertificates or
      fSettings.Server.RequireClientCertificates) and
     (psoHttpsSelfSigned in fSettings.Server.Options) then
    EHttpProxyServer.RaiseU(
      'OptionalClientCertificates requires a configured TLS certificate');
  tls.PrivatePassword := aPrivateKeyPassword; // if not in fSettings
  if (fCredentials <> nil) or
     (psoHttpsSelfSigned in fSettings.Server.Options) or
     SetupTls(tls) then
    include(hso, hsoEnableTls);
  fSettings.Server.ResolveBufferSizes(hsoEnableTls in hso, readbytes,
    fStreamBufferBytes);
  // launch the HTTP(S) server and tune its shared frontend/upstream socket pool
  SetServer(hso); // virtual method to initialize and set fServer instance
  if psoBan40xIP in fSettings.Server.Options then
  begin
    fServer.Banned.Seconds := fSettings.Server.Ban40xSeconds;
    fServer.Banned.Max := fSettings.Server.Ban40xMaxPerSecond;
  end;
  if fSettings.Server.BlackListUri <> '' then
  begin
    fServer.BlaclListUriReloadMin := fSettings.Server.BlackListUriReloadMin;
    fServer.BlackListUri := fSettings.Server.BlackListUri;
  end;
  fServer.Async.Sockets.ReadMaxBytes := readbytes;
  fServer.Async.Sockets.WriteMaxBytes := fStreamBufferBytes;
  if fTrustedNetworks <> nil then
    fServer.OnResolveRemoteIP := ResolveRemoteIP;
  if responsepolicies then
    fServer.OnPrepareResponseHeaders := PrepareResponseHeaders;
  if early or
     (fLocationRouting in fFlags) then
    fServer.OnEarlyRequest := OnEarlyRequest;
  fav := StringFromFile(fSettings.Server.FaviconFile);
  if fav = '' then
  begin
    fav := 'default';
    // a front controller at the root has its own /favicon.ico file
    for i := 0 to length(fSettings.Url) - 1 do
      with fSettings.Url[i] do
        if not (hpoDisabled in Options) and
           (FastCgiIndex <> '') and
           ((Url = '') or
            (Url = '/')) then
          fav := '';
  end;
  // a global exact favicon route would bypass virtual-host selection and ACLs
  if (fav <> '') and not authroutes and
     not (fVirtualHosts in fFlags) then
    fServer.SetFavIcon(fav); // do once
  fServer.IdleEverySecond;   // initial setup of background processing
  fServer.OnIdle := OnIdle;
  if not (psoDisableGzip in fSettings.Server.Options) then
    fServer.RegisterCompress(CompressGZip);
  // setup the URI routes; do not leave a listener active on invalid config
  try
    AfterServerStarted;
  except
    Stop;
    raise;
  end;
  if hpsRemoteUri in fSources then
  begin
    fPartials := THttpPartials.Create;
    if hsoLogVerbose in hso then
      fPartials.OnLog := fLog.DoLog;
    fServer.SetProgressiveRequests(fPartials);
  end;
  // wait for actual server availability
  if hsoEnableTls in hso then
    if psoHttpsSelfSigned in fSettings.Server.Options then
      fServer.WaitStartedHttps
    else
      fServer.WaitStarted(30, @tls)
  else
    fServer.WaitStarted;
  if Assigned(log) then
    log.Log(sllDebug, 'Start: %', [fServer], self);
  include(fFlags, fUrlSet); // now fUrl[] should remain stable
end;

procedure THttpProxyServer.CgiReap(Stop: boolean);
var
  i: PtrInt;
  done: TCgiProcessDynArray;
begin
  fCgiSafe.Lock;
  try
    if Stop then
    begin
      fCgiStopping := true;
      done := fCgi;
      fCgi := nil;
    end
    else
      for i := high(fCgi) downto 0 do
        if fCgi[i].ThreadDone <> 0 then
        begin
          PtrArrayAdd(done, fCgi[i]);
          PtrArrayDelete(fCgi, i);
        end;
    for i := 0 to length(done) - 1 do
    begin
      dec(done[i].fRoute.fCgiCount);
      dec(fCgiReservedBytes, done[i].fReservedBytes);
    end;
  finally
    fCgiSafe.UnLock;
  end;
  if Stop then
    for i := 0 to length(done) - 1 do
      done[i].Cancel;
  ObjArrayClear(done);
end;

procedure THttpProxyServer.Stop;
var
  i: PtrInt;
begin
  if fServer <> nil then
    with fLog.Enter('Stop %', [fServer], self) do
    begin
      fServer.Shutdown;
      // stop both kinds of responders before freeing their HTTP server
      CgiReap({stop=}true);
      for i := 0 to length(fUrl) - 1 do
        if fUrl[i].fFastCgi <> nil then
          fUrl[i].fFastCgi.Shutdown;
      FreeAndNil(fServer);
    end;
  // FreeAndNil(fServer) joined the request/idle threads, so the count
  // cannot grow any more - detached workers may still use fUrl/fPartials
  while fBackgroundCount <> 0 do
    SleepHiRes(10);
  FreeAndNil(fPartials);
  exclude(fFlags, fUrlSet);
  ObjArrayClear(fUrl);
  fCredentialLock.Lock;
  try
    fCredentials := nil; // listener and its handshakes have been joined
  finally
    fCredentialLock.UnLock;
  end;
end;

procedure THttpProxyServer.BackgroundFinished(Sender: TObject);
begin
  LockedDec32(@fBackgroundCount); // called from background GET
end;

function THttpProxyServer.SetupTls(var tls: TNetTlsContext): boolean;
begin
  result := fSettings.Server.SetupTls(tls); // can be overriden if needed
end;

procedure THttpProxyServer.CheckListenAddress(const Address: RawUtf8);
var
  host, port: RawUtf8;
  addr: TNetAddr;
begin
  if Address = '' then
    exit;
  {$ifdef OSPOSIX}
  if IsUnix(pointer(Address)) then
  begin
    if addr.SetFrom(Address, '', nlUnix) <> nrOk then
      EHttpProxyServer.RaiseUtf8('Invalid listener address %', [Address]);
    exit;
  end;
  {$endif OSPOSIX}
  port := SplitRight(Address, ':', @host);
  if host = '' then
    host := '0.0.0.0';
  if (port = '') or
     (addr.SetFrom(host, port, nlTcp) <> nrOk) then
    EHttpProxyServer.RaiseUtf8('Invalid listener address %', [Address]);
end;

procedure THttpProxyServer.CheckConfig;
var
  route: THttpProxyUrlSettings;
  router: TUriRouter;
  i: PtrInt;
  readbytes, streambytes: integer;
begin
  if fServer <> nil then
    EHttpProxyServer.RaiseU('CheckConfig requires a stopped proxy');
  // validate explicit sizes; the TLS-dependent defaults are resolved at Start
  fSettings.Server.ResolveBufferSizes(false, readbytes, streambytes);
  CheckListenAddress(fSettings.Server.Port);
  try
    PrepareVirtualHosts;
    CompileTrustedProxies;
    if fSettings.Hosts <> nil then
      include(fFlags, fLocationRouting);
    for i := 0 to high(fSettings.Url) do
    begin
      route := fSettings.Url[i];
      if hpoDisabled in route.Options then
        continue;
      if route.Path <> '' then
        include(fFlags, fLocationRouting)
      else if (route.StripPrefix <> '') or
              (route.Host <> '') then
        EHttpProxyServer.RaiseU('StripPrefix and Host require a Path pattern');
    end;
    router := PrepareRoutes({CheckOnly=}true);
    router.Free;
  finally
    Stop;
  end;
end;

procedure THttpProxyServer.AfterServerStarted;
var
  new, old: TUriRouter;
begin
  new := PrepareRoutes({CheckOnly=}false);
  try
    old := fServer.ReplaceRoute(new); // thread-safe
    new := nil; // is owned by fServer from now on
    if old <> nil then
      PtrArrayAdd(fGC, old); // delayed release at shutdown
  finally
    new.Free;
  end;
end;

function THttpProxyServer.PrepareRoutes(CheckOnly: boolean): TUriRouter;
var
  uri, nfo: RawUtf8;
  new: TUriRouter;
  one: THttpProxyUrl;
  s: THttpProxyUrlSettings;
  hps: THttpProxySource;
  i: PtrInt;
begin
  fSources := [];
  fUrlOptions := [];
  fFlags := fFlags - [fHasCacheClean, fUrlSet];
  ObjArrayClear(fUrl);
  if fLocationRouting in fFlags then
    new := THttpProxyLocationRouter.Create(self)
  else
    new := TUriRouter.Create(TUriTreeNode);
  try
    // 1. compute all routes from Settings[]
    for i := 0 to length(fSettings.Url) - 1 do
    begin
      s := fSettings.Url[i];
      if hpoDisabled in s.Options then
        continue;
      one := THttpProxyUrl.Create(s, self);
      PtrArrayAdd(fUrl, one);
      one.ParseAllowedIPs;
      // validate source as local file folder or remote http(s) server
      hps := hpsUndefined;
      if (s.ReturnStatus <> 0) or
         (s.Redirect <> '') then
        hps := hpsReturn
      else if Assigned(s.OnRequest) then
        // execute a callback event
        hps := hpsEvent
      else if s.Source <> '' then
        if IdemPChar(pointer(s.Source), 'FCGI://') then
        begin
          // FastCGI application as 'fcgi://server:port/folder'
          if one.fRemoteUri.From(s.Source) and
             (one.fRemoteUri.Layer in [nlTcp, nlUnix]) then
          begin
            hps := hpsFastCgi;
            one.fFastCgiRoot := one.fRemoteUri.Address;
            if (length(one.fFastCgiRoot) < 2) or
               (one.fFastCgiRoot[2] <> ':') then // 'c:/www' on Windows
              insert('/', one.fFastCgiRoot, 1);
            while (length(one.fFastCgiRoot) > 1) and
                  (one.fFastCgiRoot[length(one.fFastCgiRoot)] = '/') do
              SetLength(one.fFastCgiRoot, length(one.fFastCgiRoot) - 1);
            if not CheckOnly then
              one.fFastCgi := TFastCgiAsyncConnections.Create(fServer,
                one.fRemoteUri, s.FastCgiTimeoutSec, fLog);
            if (s.FastCgiIndex <> '') and
               not (hpoFastCgiWsgi in s.Options) then
            begin
              // front controller: the root is also a local folder
              one.fFastCgiExt := ExtractExtU(s.FastCgiIndex); // e.g. '.php'
              Utf8ToFileName(one.fFastCgiRoot, one.fFastCgiFolder);
              one.fFastCgiFolder := IncludeTrailingPathDelimiter(
                NormalizeFileName(one.fFastCgiFolder));
            end;
          end;
        end
        else if IdemPChar(pointer(s.Source), 'CGI://') then
        begin
          Utf8ToFileName(copy(s.Source, 7, maxInt), s.fLocalFolder);
          if DirectoryExists(s.fLocalFolder) then
          begin
            hps := hpsCgi;
            if s.CgiMaxProcesses <= 0 then
              s.CgiMaxProcesses := 32;
            if s.CgiMaxOutputKB <= 0 then
              s.CgiMaxOutputKB := 16384;
            s.fLocalFolder := ExpandFileName(s.fLocalFolder);
            StringToUtf8(ExcludeTrailingPathDelimiter(s.fLocalFolder),
              one.fFastCgiRoot);
            one.fCgiEnv := 'PATH=' + GetSystemEnv('PATH') + #0;
            {$ifdef OSWINDOWS}
            Append(one.fCgiEnv, ['SystemRoot=', GetSystemEnv('SystemRoot'), #0]);
            {$endif OSWINDOWS}
          end;
        end
        else if IsHttp(s.Source) then
        begin
          // detects also 'http://unix:/path/to/socket.sock:/url/path'
          if one.fRemoteUri.From(s.Source) then
            if hpoReverseProxy in s.fOptions then
            begin
              // the ordinary asynchronous client currently supports TCP only
              if one.fRemoteUri.Layer = nlTcp then
                hps := hpsAsyncProxy;
            end
            else
              hps := hpsRemoteUri;
        end
        else
        begin
          // should be a local existing folder name
          Utf8ToFileName(s.Source, s.fLocalFolder);
          if DirectoryExists(s.fLocalFolder) then
          begin
            s.fLocalFolder := IncludeTrailingPathDelimiter(s.fLocalFolder);
            hps := hpsLocalFolder;
          end;
        end;
      one.fSource := hps;
      if (hpoConnectionAffinity in s.Options) and
         ((hps <> hpsAsyncProxy) or
          one.fRemoteUri.Https or
          (one.fRemoteUri.Layer <> nlTcp)) then
        EHttpProxyServer.RaiseUtf8(
          'ConnectionAffinity requires a plain HTTP TCP reverse proxy for %', [s.Path]);
      if hps = hpsUndefined then
      begin
        if CheckOnly then
          EHttpProxyServer.RaiseUtf8('Invalid source for route %', [s.Path]);
        fLog.Add.Log(sllWarning, 'AfterServerStarted: unexpected route %',
          [s.Path], self);
        continue;
      end;
      include(fSources, hps);
      fUrlOptions := fUrlOptions + s.fOptions;
      // normalize cache settings
      nfo := '';
      if not CheckOnly and
         ((not (hps in [hpsEvent, hpsFastCgi, hpsCgi, hpsAsyncProxy, hpsReturn])) or
          (one.fFastCgiFolder <> '')) then // front controller static files
      begin
        if not (psoDisableMemCache in fSettings.Server.Options) then
        begin
          if s.MemCache.MaxSizeKB < 0 then
            s.MemCache.MaxSizeKB := fSettings.MemCache.MaxSizeKB;
          if s.MemCache.TimeoutSec < 0 then
            s.MemCache.TimeoutSec := fSettings.MemCache.TimeoutSec;
          if (s.MemCache.MaxSizeKB > 0) and
             (s.MemCache.TimeoutSec > 0) then
            one.fMemCache := TSynDictionary.Create(TypeInfo(THash160DynArray),
              TypeInfo(TRawByteStringDynArray), PathCaseInsensitive,
              s.MemCache.TimeoutSec);
        end;
        if hps = hpsRemoteUri then
        begin
          if s.DiskCache.MaxSizeKB < 0 then
            s.DiskCache.MaxSizeKB := fSettings.DiskCache.MaxSizeKB;
          if s.DiskCache.Path = '' then
            s.DiskCache.Path := fSettings.DiskCache.Path;
          s.DiskCache.Path := EnsureDirectoryExists(s.DiskCache.Path);
          if s.DiskCache.TimeoutSec <= 0 then
            s.DiskCache.TimeoutSec := fSettings.DiskCache.TimeoutSec;
          if s.HttpHeadCacheSec > 0 then
            one.fHeadCache := TSynDictionary.Create(TypeInfo(THash160DynArray),
              TypeInfo(THeadCaches), {caseins=}false, s.HttpHeadCacheSec);
          if (s.DiskCache.Path <> '') and
             (s.DiskCache.TimeoutSec > 0) then
            include(fFlags, fHasCacheClean);
          Make([' in ', s.DiskCache.Path], nfo);
        end;
      end;
      // prepare optional hash cache
      one.fAlgos := [];
      if (hps = hpsLocalFolder) and not CheckOnly then
      begin
        if hpoPublishMd5 in s.Options then
          include(one.fAlgos, hfMd5);
        if hpoPublishSha1 in s.Options then
          include(one.fAlgos, hfSha1);
        if hpoPublishSha256 in s.Options then
          include(one.fAlgos, hfSha256);
        if one.fAlgos <> [] then
          one.fHashCache := TSynDictionary.Create(TypeInfo(TRawUtf8DynArray),
            TypeInfo(TRawUtf8DynArrayDynArray), PathCaseInsensitive, SecsPerHour);
      end;
      // compute and register this URI
      if s.Path <> '' then
        uri := s.StripPrefix
      else
      begin
        uri := s.fUrl;
        while (uri <> '') and
              (uri[length(uri)] = '/') do
          SetLength(uri, length(uri) - 1);
        if (uri <> '') and
           (uri[1] <> '/') then
          insert('/', uri, 1);
      end;
      one.fFastCgiPrefix := uri;
      if not CheckOnly then
        fLog.Add.Log(sllDebug, 'PrepareRoutes: register % URI as % from %%%',
          [uri, ToText(hps)^, s.fLocalFolder, one.fRemoteUri.URI, nfo], self);
    end;
    BuildRoutes(new);
    result := new;
    new := nil;
  finally
    new.Free;
  end;
end;

procedure THttpProxyServer.BuildRoutes(Router: TUriRouter);
var
  one: THttpProxyUrl;
  settings: THttpProxyUrlSettings;
  uri: RawUtf8;
  methods: TUriRouterMethods;
  i: PtrInt;
begin
  if Router is THttpProxyLocationRouter then
    THttpProxyLocationRouter(Router).Build(fUrl)
  else
    for i := 0 to length(fUrl) - 1 do
    begin
      one := fUrl[i];
      if one.Source <> hpsUndefined then
      begin
        settings := one.Settings;
        uri := one.fFastCgiPrefix;
        if (one.Source = hpsAsyncProxy) or
           settings.HasAccessPolicy or
           (settings.MaxRequestBytes > 0) then
        begin
          methods := settings.Methods;
          if settings.HasAccessPolicy then
            // do not fall ino to a less specific route for an unlisted method
            methods := [low(TUriRouterMethod) .. high(TUriRouterMethod)];
          if uri <> '' then
            Router.Run(methods, uri, OnAsyncRoute, one);
          Router.Run(methods, uri + '/', OnAsyncRoute, one);
          Router.Run(methods, uri + '/*', OnAsyncRoute, one);
        end
        else
        begin
          if uri <> '' then
            Router.Run(settings.Methods, uri, OnExecute, one);
          Router.Run(settings.Methods, uri + '/', OnExecute, one);
          Router.Run(settings.Methods, uri + '/*', OnExecute, one);
        end;
      end;
    end;
end;

procedure THttpProxyServer.OnIdle(Sender: TObject; NowTix: Int64);
var
  i, j, mem, hash, head: integer;
  tixmin: cardinal;
  one: ^THttpProxyUrl;
  tmp: TSynLogClass; // for Delphi 7 compilation
begin
  // delete any deprecated in-memory cached content - called every second
  if not (fUrlSet in fFlags) then
    exit; // called too early to access fUrl[] safely
  mem := 0;
  hash := 0;
  head := 0;
  if hpsCgi in fSources then
    CgiReap({stop=}false);
  one := pointer(fUrl);
  for i := 1 to length(fUrl) do
  begin
    inc(mem,  one^.fMemCache.DeleteDeprecated(NowTix));
    inc(hash, one^.fHashCache.DeleteDeprecated(NowTix));
    inc(head, one^.fHeadCache.DeleteDeprecated(NowTix));
    for j := 0 to length(one^.fAuthentication) - 1 do
      try
        one^.fAuthentication[j].Runtime.Refresh;
      except
        // avoid including provider data or credential file content in logs
        fLog.Add.Log(sllWarning, 'HTTP authentication refresh failed', [], self);
      end;
    if one^.fFastCgi <> nil then
      one^.fFastCgi.Idle(NowTix);
    inc(one);
  end;
  if mem + hash + head <> 0 then
    fLog.Add.Log(sllTrace, 'OnIdle: gc mem=% hash=% head=%',
      [mem, hash, head], self);
  // delete deprecated file content in background thread - every 17 minutes
  if not (fHasCacheClean in fFlags) then
    exit;
  tixmin := (NowTix shr 20) + 1; // check folder every 2048 seconds
  if fTempFilesTix = tixmin then
    exit;
  fTempFilesTix := tixmin;
  tmp := nil;
  LockedInc32(@fBackgroundCount);
  try
    TLoggedWorkThread.Create(tmp, 'cacheclean', nil,
      OnBackgroundDeleteDeprecated, BackgroundFinished);
  except
    LockedDec32(@fBackgroundCount);
    raise;
  end;
end;

procedure THttpProxyServer.OnBackgroundDeleteDeprecated(Sender: TObject);
var
  size: Int64;
  one: ^THttpProxyUrl;
  cache: THttpProxyDisk;
  i, n: integer;
  ok: boolean;
begin // folder timestamp check is called every 17 minutes, and may be slow
  if not (fUrlSet in fFlags) then
    exit; // called too early to access fUrl[] safely
  one := pointer(fUrl);
  for i := 1 to length(fUrl) do
  begin
    cache := one^.fSettings.DiskCache;
    if (one^.fSource = hpsRemoteUri) and
       (cache.Path <> '') and
       (cache.TimeoutSec > 0) then
    begin
      n := 0;
      size := 0;
      ok := DirectoryDeleteOlderFiles(cache.Path,
        cache.TimeoutSec * SecsPerDate, FILES_ALL,
        {recursive=}hpoClientCacheSubFolder in one^.fSettings.Options, @size);
      if not (fUrlSet in fFlags) then
        exit; // paranoid abort at Shutdown
      if (n <> 0) or
         not ok then // something changed on disk
        fLog.Add.Log(sllTrace, 'OnIdle: remote=% delete=% old=%=%',
          [one^.fRemoteUri.Server, BOOL_STR[ok], n, KBNoSpace(size)], self);
    end;
    inc(one);
  end;
end;

function THttpProxyServer.OnGetHeadLocalFolder(Ctxt: THttpServerRequest;
  const Uri: TUriMatchName): cardinal;
var
  fn: TFileName;
  path, name, html: RawUtf8;
  siz: Int64;
  one: THttpProxyUrl;
  opt: THttpProxyUrlOptions;
  loginfo: PUtf8Char;
  dig: THash256Rec; // 160-bit truncated SHA-256 hash of resource name
begin
  // supplied URI should be a safe resource reference
  result := HTTP_FORBIDDEN; // 403
  one := Ctxt.RouteOpaque;
  opt := one.Settings.Options;
  // try to assign a local file to the output Ctxt
  FastSetString(path, Uri.Path.Text, Uri.Path.Len); // with no ?query
  UrlDecodeVar(pointer(path), length(path), name, {space=}'+'); // needs #0
  NormalizeFileNameU(name);
  if not SafePathNameU(name) then
    exit;
  if hpoNoSubFolder in opt then
    if PosExChar(PathDelim, name) <> 0 then
      exit;
  // stream the content from local file
  result := one.ReturnLocalFile(Ctxt, Uri, pointer(name), length(name),
    fn, dig, siz, loginfo);
  // additional response types
  case result of
    HTTP_NOTFOUND:
      // this URI is no file, but may be a folder
      if (siz < 0) and // siz=-1 for folder
         not (hpoNoFolderHtmlIndex in opt) then
      begin
        // return the folder files info as cached HTML
        if (hpoDisableFolderHtmlIndexCache in opt) or
           not one.fMemCache.FindAndCopy(dig.sha1, html) then
        begin
          FolderHtmlIndex(fn, Ctxt.Url, StringReplaceChars(name, PathDelim, '/'),
            html, hpoNoSubFolder in opt);
          if Assigned(one.fMemCache) and
             not (hpoDisableFolderHtmlIndexCache in opt) then
            one.fMemCache.Add(dig.sha1, html); // first inserted wins
        end;
        loginfo := 'html';
        result := Ctxt.SetOutContent(
                    html, not (hpoDisable304 in opt), HTML_CONTENT_TYPE);
      end
      else if siz = 0 then
        // check URI for any .md5/.sha1/.sha256 hash extension
        if Assigned(one.fHashCache) then
          result := one.ReturnHash(Ctxt, name, fn);
  end; // may be e.g. HTTP_SUCCESS (200) or HTTP_NOTMODIFIED (304)
  if not StatusCodeIsSuccess(result) then // in 4xx.. range
    Ctxt.SetErrorMessage('serving %', [name]);
  if fHasLog in fFlags then
    fLog.Add.Log(sllDebug, 'OnExecute: % % fn=% status=% size=% %',
      [Ctxt.Method, Ctxt.Url, fn, result, siz, loginfo], self);
end;

function THttpProxyServer.OnGetHeadRemoteUri(Ctxt: THttpServerRequest;
  var Uri: TUriMatchName): cardinal;
var
  req: TStartProxyRequest;
  start: Int64;
  pid: THttpPartialID;
  localdate: TUnixMSTime;
  instance: TObject;
begin
  if fHasLog in fFlags then
    QueryPerformanceMicroSeconds(start);
  // supplied URI should be a safe resource reference
  result := HTTP_FORBIDDEN; // 403
  req.ctxt := Ctxt;
  req.proxy := Ctxt.RouteOpaque;
  req.loginfo := nil;
  // compute the remote URI and its hash corresponding to the original server
  if hpoNoSubFolder in req.proxy.Settings.Options then
    if ByteScanIndex(pointer(Uri.Path.Text), Uri.Path.Len, ord('/')) <> 0 then
      exit;
  req.remote := req.proxy.fRemoteUri;
  if hpoClientLowerCaseUri in req.proxy.Settings.Options then
    CaseBuffer(Uri.Path.Text, Uri.Path.Len, @NormToLowerAnsi7); // normalize
  if (Uri.Path.Len <> 0) and
     (req.remote.Address <> '') then
    AppendIfNone(req.remote.Address, '/'); // Source may have no trailing /
  Append(req.remote.Address, Uri.Path.Text, Uri.Path.Len);
  if not HttpRequestHashBase32(req.remote, nil, nil, @req.remotehash,
           hpoClientNormalizeCaseHash in req.proxy.Settings.Options) then
    exit; // paranoid
  // blocking to ensure file consistency and remote connection sharing
  req.proxy.fOsSafe.Lock;
  try
    // retrieve the headers, from cache or HEAD, and compute the local file name
    // from hashed URI + header etag/lastmod
    result := req.MakeHeadAndComputeFilename;
    Ctxt.OutCustomHeaders := req.head.PurgedHeaders;
    if IsHead(Ctxt.Method) then
    begin
      // no actual file is needed to implement a HEAD request
      if req.loginfo = nil then
        req.loginfo := 'head';
      if result in [HTTP_SUCCESS, HTTP_PARTIALCONTENT] then // regular response
        Ctxt.SetOutProgressiveFile(req.filename, req.head.Size)
      else if (result <> HTTP_NOCONTENT) and
              (req.head.Size >= 0) then
        Ctxt.AddOutHeader(['Content-Length: ', req.head.Size]);
    end
    else if result in HTTP_GET_OK then // 2xx
    begin
      result := HTTP_NOTFOUND; // default to trigger req.MakeGet(Uri)
      // check any local file
      if (req.filename <> '') and
         FileInfoByName(req.filename, req.localsize, localdate) and
         (req.localsize >= 0) then
        // we have a local cached file
        if (req.head.Size >= 0) and
           (req.localsize = req.head.Size) then
          // it is safe to assume a complete local file is correct (as 200/304)
          result := req.proxy.ReturnFile(Ctxt, req.head.Hash160, req.filename,
            Uri, req.localsize, req.head.TimeMS, req.loginfo)
        else if fPartials.Find(PHashDigest(@req.head.HashDigest)^,
                  req.localsize, @pid, Ctxt.ConnectionHttp) = req.filename then
        begin
          // there is progressive/partial match
          Ctxt.SetOutProgressiveFile(req.filename, req.localsize);
          Make(['part-', pid], req.head.PurgedHeaders); // temp
          req.loginfo := pointer(req.head.PurgedHeaders);
          result := HTTP_SUCCESS;
        end
        else
        begin
          // delete aborted/invalid file on disk and retry from scratch
          fLog.Add.Log(sllWarning, 'OnExecute: delete=% disk=% expected=%',
            [req.head.HashB32, req.localsize, req.head.Size], self);
          if not DeleteFile(req.filename) then
            fLog.Add.Log(sllLastError, 'OnExecute: delete=%', [req.filename], self);
          result := HTTP_NOTFOUND;
        end;
      // check if no matching local file
      if not StatusCodeIsSuccess(result) then // in 4xx.. range
        result := req.MakeGet(Uri); // initiate a GET proxy request
    end;
  finally
    req.proxy.fOsSafe.UnLock;
  end;
  if (req.loginfo <> nil) and
     not StatusCodeIsSuccess(result) then // in 4xx.. range
    Ctxt.SetErrorMessage('proxy %', [req.loginfo])
  else if (req.head.HashB32[0] <> #0) and
          not (hpoNoXProxyName in req.proxy.Settings.Options) then
    Ctxt.AddOutHeader(['X-Proxy-Name: ', req.head.HashB32]);
  if not (fHasLog in fFlags) then
    exit;
  instance := nil;
  if fLog.HasLevel([sllTrace, sllDebug]) then
    instance := self; // include THttpProxyServer context in verbose logs
  fLog.Add.Log(sllInfo, 'OnExecute: % % ip=% fn=% status=% size=% info=% in %',
    [Ctxt.Method, Ctxt.Url, Ctxt.RemoteIP, req.head.HashB32, result,
     req.localsize, req.loginfo, MicroSecFrom(start)], instance);
end;

function THttpProxyServer.OnFastCgiIndex(Ctxt: THttpServerRequest;
  const Uri: TUriMatchName; One: THttpProxyUrl; var Path: TSynTempAdder): cardinal;
var
  name: PUtf8Char;
  namelen, scriptlen: PtrInt;
  fn: TFileName; // as needed by the file system API
  siz: Int64;
  ts: TUnixMSTime;
  dig: THash256Rec;
  loginfo: PUtf8Char;
begin
  // returns 0 to send Path (or Uri.Path if Path.Size = 0) to the application
  result := 0;
  if Uri.Path.Len = 0 then
  begin
    Path.Add(One.Settings.FastCgiIndex); // the root index script
    exit;
  end;
  // URI-decode the path within Path itself, ending with #0 as expected
  Path.Add(Uri.Path.Text, Uri.Path.Len);
  Path.AddDirect(#0);
  name := Path.Buffer;
  namelen := DoUrlDecode(pointer(name), pointer(name), '+') - name;
  name[namelen] := #0;
  scriptlen := FastCgiScriptLen(name, namelen, One.fFastCgiExt);
  if scriptlen = 0 then // not a script path
    if name[namelen - 1] = '/' then
    begin
      // a folder: is sent to its own index script, if any
      Path.Size := namelen;
      Path.Add(One.Settings.FastCgiIndex);
      Path.AddDirect(#0);
      MakePath([One.fFastCgiFolder, PUtf8Char(Path.Buffer)], fn); // may realloc
      Path.Size := 0;
      if FileExists(fn) then
        Path.Add(Uri.Path.Text, Uri.Path.Len); // still URI-encoded
      Path.Add(One.Settings.FastCgiIndex); // or the root index script
    end
    else
    begin
      // an existing file is returned as from a local folder
      if IsGet(Ctxt.Method) or
         IsHead(Ctxt.Method) then
      begin
        result := One.ReturnLocalFile(Ctxt, Uri, name, namelen,
          fn, dig, siz, loginfo);
        if result = HTTP_NOTFOUND then // 200 or 304, or 404 if no such file
          result := 0;
      end
      else
      begin
        MakePath([One.fFastCgiFolder, name], fn);
        if FileInfoByName(fn, siz, ts) and
           (siz >= 0) then
          result := HTTP_NOTALLOWED; // not a folder: static file only for GET
      end;
      if result = 0 then
      begin
        Path.Size := 0;
        Path.Add(One.Settings.FastCgiIndex); // the root index script
      end;
    end
  else if scriptlen < 0 then
    result := HTTP_NOTFOUND // unsafe path
  else
    Path.Size := 0; // a script: Uri.Path is sent as it is
end;

function THttpProxyServer.OnFastCgi(Ctxt: THttpServerRequest;
  const Uri: TUriMatchName): cardinal;
var
  one: THttpProxyUrl;
  start: Int64;
  p: PUtf8Char;
  len, plen: PtrInt;
  path, params, request: TSynTempAdder; // no heap allocation for most requests
begin
  QueryPerformanceMicroSeconds(start);
  len := 0;
  one := Ctxt.RouteOpaque;
  p := Uri.Path.Text;
  plen := Uri.Path.Len;
  // optional front controller: static files and index scripts
  result := 0;
  path.Init;
  if one.fFastCgiFolder <> '' then
  begin
    result := OnFastCgiIndex(Ctxt, Uri, one, path);
    if path.Size <> 0 then
    begin
      p := path.Buffer;
      plen := path.Size;
    end;
  end;
  if result = 0 then
  begin
    // compute the CGI variables from this request
    result := HTTP_NOTFOUND; // unsafe path or no script
    params.Init;
    if FastCgiAppendParams(params, Ctxt, one.fFastCgiRoot, one.fFastCgiPrefix,
         fServer.SockPort, p, plen, hpoFastCgiWsgi in one.Settings.Options,
         one.fFastCgiExt) then
    begin
      // send to the application: its response will come via fServer.AsyncResponse
      request.Init;
      FastCgiAppendRequest(request, params.Buffer, params.Size, Ctxt.InContent);
      len := request.Size;
      if one.fFastCgi.Send(Ctxt.AsyncHandle, request.Buffer, len) then
        result := HTTP_ASYNCRESPONSE
      else
        result := HTTP_BADGATEWAY; // the application could not be reached
      request.Store.Done;
    end;
    params.Store.Done;
  end;
  path.Store.Done;
  if fHasLog in fFlags then
    fLog.Add.Log(sllDebug, 'OnFastCgi: % % status=% len=% in %',
      [Ctxt.Method, Ctxt.Url, result, len, MicroSecFrom(start)], self);
end;

function THttpProxyServer.OnCgi(Ctxt: THttpServerRequest;
  const Uri: TUriMatchName): cardinal;
var
  one: THttpProxyUrl;
  p: TCgiProcess;
  script: TFileName;
  arg, interpreter, block: TRunArg;
  opt: TRunOptions;
  started: boolean;
  slot: PtrInt;
  outputlimit, reserved: Int64;
  env: TSynTempAdder;

  function AtLimit: boolean;
  begin
    result := (length(fCgi) >= fSettings.CgiMaxProcesses) or
              (one.fCgiCount >= one.Settings.CgiMaxProcesses) or
              (fCgiReservedBytes + reserved >
                Int64(fSettings.CgiMaxBufferedKB) shl 10);
  end;

begin
  result := HTTP_NOTFOUND;
  one := Ctxt.RouteOpaque;
  env.Init;
  try
    if not CgiAppendParams(env, Ctxt, one.fFastCgiRoot, one.fFastCgiPrefix,
         THttpAsyncServer(Ctxt.Server).SockPort, Uri.Path.Text, Uri.Path.Len,
         false, '', @script) or
       ((one.Settings.CgiExtensions <> '') and
        (GetFileNameExtIndex(script, one.Settings.CgiExtensions) < 0)) or
       not FileExists(script) then
      exit;
    if (one.Settings.CgiInterpreter = '') and
       not FileIsExecutable(script) then
    begin
      result := HTTP_FORBIDDEN;
      exit;
    end;
    env.Add(one.fCgiEnv);
    {$ifdef OSWINDOWS}
    block := Utf8DecodeToString(env.Buffer, env.Size);
    arg := script;
    interpreter := one.Settings.CgiInterpreter;
    {$else}
    FastSetString(block, env.Buffer, env.Size);
    StringToUtf8(script, arg);
    StringToUtf8(one.Settings.CgiInterpreter, interpreter);
    {$endif OSWINDOWS}
  finally
    env.Store.Done;
  end;
  opt := [roWinNoProcessDetach, roCloseChildren, roStdinNull, roStderrNull];
  if Ctxt.InContent <> '' then
    opt := opt - [roStdinNull] + [roStdinPipe];
  // snapshot the route limit for both the reservation and the output pump
  outputlimit := Int64(one.Settings.CgiMaxOutputKB) shl 10;
  if outputlimit <= 0 then
    outputlimit := Int64(16384) shl 10;
  // DoPump() can append one 64 KiB stdout read before checking fOutputLimit
  reserved := outputlimit + SizeOf(TBuffer64K) + length(Ctxt.InContent);
  result := HTTP_BADGATEWAY;
  p := nil;
  fCgiSafe.Lock;
  if AtLimit then
  begin
    fCgiSafe.UnLock;
    CgiReap({stop=}false); // free completed slots before refusing a request
    fCgiSafe.Lock;
  end;
  try
    if fCgiStopping then
      exit;
    if AtLimit then
    begin
      fLog.Add.Log(sllWarning, 'OnCgi: process or buffer limit for %', [script], self);
      result := HTTP_UNAVAILABLE;
      exit;
    end;
    p := TCgiProcess.Create;
    p.fRoute := one;
    p.fHttpHandle := Ctxt.AsyncHandle;
    p.fOutputLimit := outputlimit;
    p.fReservedBytes := reserved;
    if one.Settings.CgiTimeoutSec > 0 then
      p.fDeadline := GetTickCount64 + Int64(one.Settings.CgiTimeoutSec) * 1000;
    if roStdinPipe in opt then
      p.StdinContent := Ctxt.InContent;
    slot := PtrArrayAdd(fCgi, p);
    try
      if interpreter = '' then
        started := p.Start([arg], block, ExtractFilePath(script), opt)
      else
        started := p.Start([interpreter, arg], block, ExtractFilePath(script), opt);
      if not started then
      begin
        fLog.Add.Log(sllLastError, 'OnCgi: could not start % using %',
          [script, interpreter], self);
        exit;
      end;
      inc(one.fCgiCount);
      inc(fCgiReservedBytes, reserved);
      p := nil; // ownership and reservation pass to CgiReap
      result := HTTP_ASYNCRESPONSE;
    finally
      if p <> nil then
        PtrArrayDelete(fCgi, slot);
    end;
  finally
    fCgiSafe.UnLock;
    p.Free;
  end;
end;

function THttpProxyServer.OnAsyncProxy(Ctxt: THttpServerRequest;
  One: THttpProxyUrl; aFront: THttpAsyncServerConnection): cardinal;
var
  req: TAsyncProxyRequest;
begin
  req.Ctxt := Ctxt;
  req.Server := fServer;
  result := req.StartRoute(One, aFront);
  if (acoAuditLog in fServer.Async.Options) and
     (result >= 400) and
     (result <= 599) then
    fServer.Async.DoAuditLog('OnAsyncProxy conn=% status=%',
      [Ctxt.ConnectionID, result], self);
end;

function THttpProxyServer.PrepareResponseHeaders(Ctxt: THttpServerRequest;
  var Http: THttpRequestContext): boolean;
var
  one: THttpProxyUrl;
  values: TProxyHeaderValues;
  headers: RawUtf8;
  remoteip: boolean;
begin
  result := true;
  // this virtual method is called for all routes or the favicon
  one := Ctxt.RouteOpaque;
  if (one = nil) or
     (PtrArrayFind(fUrl, one) < 0) then // ensure is a true THttpProxyUrl
    exit;
  remoteip := hpoSendRemoteIPResponseHeader in one.Settings.Options;
  if (one.fResponsePolicy = nil) and
     not remoteip then
    exit;
  headers := Ctxt.OutCustomHeaders;
  if remoteip then
    ProxyStripRemoteIP(headers); // origin, cache or callback cannot assert it
  if ProxyPolicyFind(one.fResponsePolicy, 'Server', 6) >= 0 then
    include(Http.HeadCustom, hhServer); // don't reinsert Server after removal
  // the upstream callback already applied its response policy
  if (one.Source = hpsAsyncProxy) and
     (rfAsynchronous in Http.ResponseFlags) then
  begin
    if remoteip then
    begin
      result := length(headers) + length(Http.ResponseHeaders) + 2 <=
        fServer.HeadersMaximumSize;
      if result then
        Ctxt.OutCustomHeaders := headers;
    end;
    exit;
  end;
  if one.fResponseCapture <> nil then
    CaptureProxyHeaderValues(Ctxt, one.fResponseCapture, values);
  // SetupResponse appends verified request-local headers; for a response
  // without an authenticated binding, merge them before applying the policy
  if (Ctxt.AuthenticationOpaque = nil) and
     (Http.ResponseHeaders <> '') then
    AppendLine(headers, [Http.ResponseHeaders]);
  result := ApplyProxyHeaderPolicy(one.fResponsePolicy, values,
    fServer.HeadersMaximumSize, headers);
  if not result then
    exit;
  if Ctxt.AuthenticationOpaque = nil then
    Http.ResponseHeaders := '';
  if remoteip or
     (Ctxt.AuthenticationOpaque <> nil) then
    result := length(headers) + length(Http.ResponseHeaders) + 2 <= fServer.HeadersMaximumSize;
  if result then
    Ctxt.OutCustomHeaders := headers;
end;

function THttpProxyServer.OnExecute(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := ExecuteRoute(Ctxt, false);
end;

function THttpProxyServer.OnAsyncRoute(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := ExecuteRoute(Ctxt, false); // buffered compatibility for declined route
end;

function THttpProxyServer.OnEarlyRequest(Ctxt: THttpServerRequestAbstract): cardinal;
var
  router: TUriRouter;
begin
  result := 0;
  if not (Ctxt is THttpServerRequest) then
    exit;
  router := fServer.Router;
  if router is THttpProxyLocationRouter then
    with THttpProxyLocationRouter(router) do
      result := Process(Ctxt, DispatchRequest, DispatchEarly)
  else
    result := router.Process(Ctxt, OnAsyncRoute, OnEarlyExecute);
end;

function THttpProxyServer.OnEarlyExecute(Ctxt: THttpServerRequestAbstract): cardinal;
begin
  result := ExecuteRoute(Ctxt, true);
end;

function ComputeResponseHeader(http: PHttpRequestContext; ip: RawUtf8): boolean;
begin
  result := false;
  if http = nil then
    exit;
  if ip = '' then
    ip := IP4local
  else if HasControlChars(pointer(ip), length(ip)) then
    exit;
  ProxyStripRemoteIP(http^.ResponseHeaders);
  AppendLine(http^.ResponseHeaders, ['X-Remote-IP: ', ip]);
  result := true;
end;

function THttpProxyServer.ExecuteRoute(Ctxt: THttpServerRequestAbstract;
  Early: boolean): cardinal;
var
  one: THttpProxyUrl;
  uri: TUriMatchName;
  met: TUriRouterMethod;
  stream: boolean;
  http: PHttpRequestContext;
  limit: Int64;
  p, e: PUtf8Char;
  n: PtrInt;
begin
  // retrieve O(1) execution context
  result := HTTP_NOTFOUND; // 404 by default
  one := Ctxt.RouteOpaque;
  if (one = nil) or
     (hpoDisabled in one.Settings.Options) or
     (one.Source = hpsUndefined) then
    exit;
  // validate the request method
  result := HTTP_NOTALLOWED; // 405 Method Not Allowed
  if not (UriMethod(Ctxt.Method, met) and
          (met in one.Settings.Methods)) then
    exit;
  // retrieve the resource path, keeping its original encoding
  if one.Settings.Path = '' then
    Ctxt.RouteAt(0, uri.Path)
  else
  begin
    result := HTTP_BADREQUEST;
    p := pointer(Ctxt.Url);
    e := PosChar(p, '?');
    if e = nil then
      e := p + length(Ctxt.Url);
    n := ProxyRawPrefixLength(pointer(Ctxt.Url), length(Ctxt.Url), length(one.fFastCgiPrefix));
    if (n < 0) or
       (n > e - p) then
      exit;
    inc(p, n);
    if (p < e) and
       (p^ = '/') then
      inc(p);
    uri.Path.Text := p;
    uri.Path.Len := e - p;
  end;
  if uri.Path.Len > 512 then // obviously invalid
    exit;
  uri.ParsePath; // compute uri.Name for file-level TUriMatch
  // ensure was not marked as rejected
  result := HTTP_FORBIDDEN; // 403
  if (one.Settings.RejectCsv <> '') and
     one.Rejected(uri) then // check the URI-decoded path
    exit;
  result := one.Authorize(THttpServerRequest(Ctxt));
  if result <> HTTP_SUCCESS then
    exit;
  // PrepareDirect has no ConnectionHttp during early dispatch
  http := nil;
  if Ctxt.Connection is THttpAsyncServerConnection then
    http := @THttpAsyncServerConnection(Ctxt.Connection).Http;
  result := one.Authenticate(THttpServerRequest(Ctxt), http, Early);
  if result <> HTTP_SUCCESS then
    exit;
  // reverse proxy route policies: reject before 100 Continue, body reception
  // or upstream connect: native handshake validation still applies when enabled
  if (one.Source = hpsAsyncProxy) and
     (http <> nil) then
  begin
    if (hpoDisableWebSocket in one.Settings.Options) and
       ((hfConnectionUpgrade in http^.HeaderFlags) or
        (http^.Upgrade <> '')) then
    begin
      result := HTTP_BADREQUEST;
      exit;
    end;
    if (hpoRejectRange in one.Settings.Options) and
       (FindNameValuePointer(pointer(http^.Headers), 'RANGE:', n) <> nil) then
    begin
      result := HTTP_NOTIMPLEMENTED;
      exit;
    end;
  end;
  // select opaque content before either streaming or buffered body reception
  if Early and
     (one.Source = hpsAsyncProxy) and
     (http <> nil) then
  begin
    include(http^.Options, hroProxyContent);
    http^.ContentEncoding := nil; // retain the actual header, skip decoding
  end;
  // preserve buffered dispatch for callbacks which may inspect the body
  stream := Early and
            (one.Source = hpsAsyncProxy) and
            (http <> nil) and
            (http^.State in [hrsGetBodyChunkedHexFirst, hrsGetBodyContentLengthFirst]) and
            not (hfConnectionUpgrade in http^.HeaderFlags) and
            (http^.Upgrade = '') and
            not PropNameEquals(Ctxt.InContentType, STATICFILE_CONTENT_TYPE) and
            (one.Settings.RequestCallbacksHeadersOnly or
             (not Assigned(one.Settings.OnAuthorize) and
              not Assigned(one.Settings.OnUpstreamRequest))) and
            not Assigned(fServer.OnBodyDownload);
  limit := one.Settings.MaxRequestBytes;
  if http <> nil then
  begin
    // the listener initializes ContentMaxSize before early route dispatch;
    // only lower it, keeping the parser's accumulated chunk size check
    if (one.Source = hpsAsyncProxy) and
       not stream and
       ((limit <= 0) or
        (limit > PROXY_BUFFERED_MAX)) then
      limit := PROXY_BUFFERED_MAX;
    if (http^.ContentMaxSize > 0) and
       ((limit <= 0) or
        (limit > http^.ContentMaxSize)) then
      limit := http^.ContentMaxSize;
    if limit > 0 then
    begin
      result := HTTP_PAYLOADTOOLARGE;
      if http^.ContentLength > limit then
        exit; // before 100 Continue, body allocation or upstream dial
      if Early then
        http^.ContentMaxSize := limit;
    end;
  end;
  // defense in depth after buffering / optional decompression
  if (limit > 0) and
     (Ctxt.InContentStream = nil) and // a spooled body has its byte count above
     (length(Ctxt.InContent) > limit) then
  begin
    result := HTTP_PAYLOADTOOLARGE;
    exit;
  end;
  // gets exactly one trusted response identity
  if (hpoSendRemoteIPResponseHeader in one.Settings.Options) and
     (not Early or stream) then
    if not ComputeResponseHeader(http,
             THttpAsyncServerConnection(Ctxt.Connection).RemoteIP) or
       (length(http^.ResponseHeaders) > fServer.HeadersMaximumSize) then
    begin
      result := HTTP_SERVERERROR;
      exit;
    end;
  if Early then
  begin
    if (one.Source = hpsAsyncProxy) and
       (http <> nil) and
       (http^.State in [hrsGetBodyChunkedHexFirst, hrsGetBodyContentLengthFirst]) and
       ((hfConnectionUpgrade in http^.HeaderFlags) or
        (http^.Upgrade <> '')) then
    begin
      result := HTTP_BADREQUEST;
      exit;
    end;
    if stream then
      result := OnAsyncProxy(THttpServerRequest(Ctxt), one,
        THttpAsyncServerConnection(Ctxt.Connection))
    else
      result := 0; // let the normal path receive the body and dispatch
    exit;
  end;
  // actual request processing
  result := HTTP_NOTALLOWED; // 405 Method Not Allowed
  case one.Source of
    hpsReturn:
      result := one.ReturnResponse(THttpServerRequest(Ctxt));
    hpsEvent:
      result := one.Settings.OnRequest(Ctxt, uri, met, one);
      // no cache nor method filtering for callback (by design)
    hpsFastCgi:
      result := OnFastCgi(THttpServerRequest(Ctxt), uri);
    hpsCgi:
      result := OnCgi(THttpServerRequest(Ctxt), uri);
    hpsAsyncProxy:
      result := OnAsyncProxy(THttpServerRequest(Ctxt), one);
  else
    case met of
      urmGet,
      urmHead:
        case one.Source of
          hpsLocalFolder:
            result := OnGetHeadLocalFolder(THttpServerRequest(Ctxt), uri);
          hpsRemoteUri:
            result := OnGetHeadRemoteUri(THttpServerRequest(Ctxt), uri);
        end;
      urmPost,
      urmPut,
      urmDelete:
          ; { TODO: implement proxy with POST/PUT/DELETE }
    end;
  end;
end;

function ToText(hps: THttpProxySource): PShortString;
begin
  result := GetEnumName(TypeInfo(THttpProxySource), ord(hps));
end;


initialization
  {$ifndef HASDYNARRAYTYPE}
  Rtti.RegisterObjArray(
    TypeInfo(THttpProxyVirtualHostObjArray), THttpProxyVirtualHost);
  Rtti.RegisterObjArray(
    TypeInfo(THttpProxyUrlObjArray), THttpProxyUrl);
  Rtti.RegisterObjArray(
    TypeInfo(THttpProxyUrlSettingsObjArray), THttpProxyUrlSettings);
  {$endif HASDYNARRAYTYPE}
  // register mormot.crypt.secure Basic/Digest authenticators
  THttpAuthMemorySettings.Register('basic', 'Basic');
  THttpAuthMemorySettings.Register('digest-memory', 'Digest');
  THttpAuthFileSettings.Register('basic-file', 'Basic');
  THttpAuthFileSettings.Register('digest', 'Digest');
  {$ifndef NOKERBEROSCLIENT}
  THttpAuthKerberosSettings.Register('kerberos', 'Negotiate');
  {$endif NOKERBEROSCLIENT}

end.
