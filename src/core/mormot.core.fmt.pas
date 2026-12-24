/// Framework Core High-Level Content Processing
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit mormot.core.fmt;

{
  *****************************************************************************

   Binary, JSON, XML and Text Advanced Formatting Functions
    - HTML Text Conversions
    - XML Processing with Escape/Unescape and TXmlParser
    - YAML 1.2 core-schema to JSON or TDocVariant Support
    - TOML 1.1 to JSON or TDocVariant Support
    - CSV Input to JSON
    - Relational Markdown and CSV Tables from JSON or TDocVariant
    - Markup (e.g. Markdown or Emoji) Process
    - INI Files In-memory Access
    - TSynJsonFileSettings parent class
    - JSON and Text Preprocessor
    - Source Code Generation Functions

  *****************************************************************************
}

interface

{$I ..\mormot.defines.inc}

uses
  classes,
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.core.buffers,
  mormot.core.data,
  mormot.core.json,
  mormot.core.variants;


{ ************* HTML Text Conversions }

/// append some UTF-8 chars, escaping all HTML special chars as expected
procedure AddHtmlEscapeUtf8(W: TTextWriter; const Text: RawUtf8;
  Fmt: TTextWriterHtmlFormat = hfAnyWhere);

/// low-level function removing all &lt; &gt; &amp; &quot; HTML entities
procedure AddHtmlUnescape(W: TTextWriter; p, amp: PUtf8Char; plen: PtrUInt);

/// low-level function removing all HTML <tag> and &entities;
procedure AddHtmlAsText(W: TTextWriter; p, tag: PUtf8Char; plen: PtrUInt);

/// check if some UTF-8 text would need HTML escaping
function NeedsHtmlEscape(text: PUtf8Char; fmt: TTextWriterHtmlFormat): boolean;

/// low-level conversion of an &amp; HTML entity into 32-bit Unicode Code Point
function EntityToUcs4(entity: PUtf8Char; len: byte): Ucs4CodePoint;

/// low-level decoding of a '#integer' or '#xhexa' numeric character reference
// - entity should point at the '#' char, len being the reference length
// (excluding any trailing ';')
// - returns 0 on invalid input - as used by AddHtmlUnescape/AddXmlUnescape
function NumCharToUcs4(entity: PUtf8Char; len: PtrUInt): Ucs4CodePoint;

/// escape some UTF-8 text into HTML
// - just a wrapper around TTextWriter.AddHtmlEscape() process,
// replacing < > & " chars depending on the HTML layer
function HtmlEscape(const text: RawUtf8;
  fmt: TTextWriterHtmlFormat = hfAnyWhere): RawUtf8;

/// escape some RTL string text into UTF-8 HTML
// - just a wrapper around TTextWriter.AddHtmlEscapeString() process,
// replacing < > & " chars depending on the HTML layer
function HtmlEscapeString(const text: string;
  fmt: TTextWriterHtmlFormat = hfAnyWhere): RawUtf8; overload;
  {$ifdef HASINLINE} inline; {$endif}

/// escape some UTF-8 text into a HTML ShortString
// - just a wrapper around TTextWriter.AddHtmlEscape() process,
// replacing < > & " chars depending on the HTML layer
function HtmlEscapeShort(const text: RawUtf8;
  fmt: TTextWriterHtmlFormat = hfAnyWhere): ShortString;

/// escape some UTF-8 text into a HTML ShortString
procedure HtmlEscapeShortVar(const text: RawUtf8; var short: ShortString;
  fmt: TTextWriterHtmlFormat = hfAnyWhere);

/// escape some RTL string text into UTF-8 HTML
// - just a wrapper around TTextWriter.AddHtmlEscapeString() process,
// replacing < > & " chars depending on the HTML layer
procedure HtmlEscapeString(const text: string; var result: RawUtf8;
  fmt: TTextWriterHtmlFormat); overload;

/// convert all &lt; &gt; &amp; &quot; HTML entities into their UTF-8 equivalency
function HtmlUnescape(const text: RawUtf8): RawUtf8;

/// minimal HTML-to-text conversion function
// - trim all HTML <tag></tag> and &entities; - with minimal CRLF formatting
function HtmlToText(const text: RawUtf8): RawUtf8;

/// quickly detect <p> <div> <br> <li> <h#> HTML tags
function HtmlTagNeedsCRLF(tag: PUtf8Char): boolean;


{ ************* XML Processing with Escape/Unescape and TXmlParser }

const
  /// standard header for an UTF-8 encoded XML file
  XMLUTF8_HEADER = '<?xml version="1.0" encoding="UTF-8"?>'#13#10;

  /// standard namespace for a generic XML File
  XMLUTF8_NAMESPACE = '<contents xmlns="http://www.w3.org/2001/XMLSchema-instance">';

/// check if some UTF-8 text would need XML escaping
function NeedsXmlEscape(text: PUtf8Char): boolean;

/// escape some UTF-8 text into XML
// - just a wrapper around the AddXmlEscape() function
function XmlEscape(const text: RawUtf8): RawUtf8;

type
  /// how AddJsonToXml() and its wrappers handle the XML naming conventions
  // - default [] is to write any JSON field name as a XML element name, for
  // backward compatibility - even '@name' or '#text', which are not valid XML
  // element names
  // - jxoAttribute will write a '@name' field holding a scalar value as a
  // name="value" attribute of its enclosing element
  // - jxoText will write a '#text' field as the element text content
  // - so [jxoAttribute, jxoText] will reverse the XmlToVariant() conventions,
  // i.e. JsonToXml(XmlToJson(x)) would return the original XML content
  // - note that '@name' fields should appear before any content field of their
  // object, which is how XmlToVariant() does generate them
  // - jxoSelfClosed will write an element with no text and no sub-element using
  // the self-closing short form, i.e. '<name/>' and '<name attr="v"/>' instead
  // of '<name></name>' and '<name attr="v"></name>' - both forms are equivalent
  // for any XML reader, and XmlToVariant() does generate the very same content
  // from either of them, so this option is only about the emitted layout
  TJsonToXmlOption = (
    jxoAttribute,
    jxoText,
    jxoSelfClosed);

  /// set of options for AddJsonToXml() and its wrappers
  TJsonToXmlOptions = set of TJsonToXmlOption;

const
  /// the TJsonToXmlOptions reversing the XmlToVariant() naming conventions
  // - i.e. write '@name' fields as XML attributes, and '#text' as text content
  // - jxoSelfClosed is not part of it, to generate the most explicit content
  JXO_ENABLED = [jxoAttribute, jxoText];
  /// shorter alternative to JXO_ENABLED, including jxoSelfClosed
  JXO_SHORT = [jxoAttribute, jxoText, jxoSelfClosed];

/// convert a JSON array or document into a simple XML content
// - just a wrapper around AddJsonToXml() function, with an optional
// header before the XML converted data (e.g. XMLUTF8_HEADER), and an optional
// name space content node which will nest the generated XML data (e.g.
// '<contents xmlns="http://www.w3.org/2001/XMLSchema-instance">') - the
// corresponding ending token will be appended after (e.g. '</contents>')
// - returns empty content on conversion failure (e.g. excessive nesting)
// - WARNING: the JSON buffer is decoded in-place, so P^ WILL BE modified
procedure JsonBufferToXml(P: PUtf8Char; const Header, NameSpace: RawUtf8;
  out result: RawUtf8; Options: TJsonToXmlOptions = []);

/// convert a JSON array or document into a simple XML content
// - just a wrapper around AddJsonToXml() function, making a private copy
// of the supplied JSON buffer using TSynTempBuffer (so that JSON content
// would stay untouched)
// - the optional header is added at the beginning of the resulting string
// - an optional name space content node could be added around the generated XML,
// e.g. '<content>'
// - set [jxoAttribute, jxoText] options to write '@name' and '#text' fields as
// attributes and text content, i.e. to reverse the XmlToVariant() conventions
// - returns empty content on conversion failure (e.g. excessive nesting)
function JsonToXml(const Json: RawUtf8; const Header: RawUtf8 = XMLUTF8_HEADER;
  const NameSpace: RawUtf8 = ''; Options: TJsonToXmlOptions = []): RawUtf8;

/// append some #0 ended chars, escaping all XML special chars as expected
// - i.e.   < > & " '  as   &lt; &gt; &amp; &quot; &apos;
// - TAB, LF and CR are escaped as &#x09; &#x0a; &#x0d;
// - the other control chars are just ignored, since #1..#8 #11 #12 #14..#31
// are not allowed in any XML 1.0 document
// - see @http://www.w3.org/TR/xml/#syntax
procedure AddXmlEscape(W: TTextWriter; Text: PUtf8Char);

/// append a JSON value, array or document as simple XML content
// - as called by JsonBufferToXml() and JsonToXml() wrappers
// - recursive conversion is limited to 501 nested JSON containers
// - if jxoAttribute/jxoText are set, follows the XmlToVariant() conventions:
// a '@name' field with a scalar value is written as a XML attribute of its
// enclosing element, and a '#text' field as the element text content - note
// that '@name' fields should appear before any content field of their object,
// which is how XmlToVariant() does generate them
// - WARNING: the JSON buffer is decoded in-place, so will be changed
// - Pending is an internal flag which should be usually ignored: it tells that
// the caller did write '<name' but not its ending '>' yet, and is set back to
// false as soon as this level does write some content - so that a still set
// Pending^ means that jxoSelfClosed may emit '/>' instead of '></name>'
// - returns the end of the current JSON converted level, or nil if the
// supplied content was invalid or exceeded the recursion limit; the writer
// may already contain partial XML in this case
function AddJsonToXml(W: TTextWriter; Json: PUtf8Char; ArrayName: PUtf8Char = nil;
  EndOfObject: PUtf8Char = nil; Options: TJsonToXmlOptions = [];
  Pending: PBoolean = nil; Depth: integer = 0): PUtf8Char;

/// unescape some XML text into a TTextWriter instance
// - decode the five XML predefined entities and numeric character references,
// i.e.   &lt; &gt; &amp; &apos; &quot;   and   &#nnn; &#xhh;   patterns
// - as AddHtmlUnescape(), the first '&' position could be supplied in amp,
// if the caller did already search for it
// - returns false on any other (i.e. undefined) entity - true on success
function AddXmlUnescape(W: TTextWriter; p, amp: PUtf8Char; plen: PtrUInt): boolean;

/// decode the five XML predefined entities and numeric character references
// - just a wrapper around AddXmlUnescape(), with no allocation if no '&'
// entity appears in the input text
// - as used by TXmlParser.ValueToUtf8, or to be called directly
// - returns false on any other (i.e. undefined) entity - true on success
function XmlUnescape(Text: PUtf8Char; TextLen: PtrInt; var Dest: RawUtf8;
  amp: PUtf8Char = nil): boolean;

const
  /// TDocVariant options used by default for XmlToVariant()
  // - XML names are case-sensitive, and xpoVariantGuessType could be doubles
  // - you may also set dvoInternNames for huge content, to reduce the memory usage
  JSON_XML = [dvoReturnNullForUnknownProperty,
              dvoValueCopiedByReference,
              dvoNameCaseSensitive,
              dvoAllowDoubleValue];

type
  /// exception raised by TXmlParser on invalid or unsupported XML input
  EXmlException = class(ESynException);

  /// the kind of tokens returned by TXmlParser.Next
  // - xtEof is set once the end of the input buffer has been reached
  // - xtError is returned on parsing error when xpoNoException option is set
  // - xtElementStart is returned for each opening <name> or <name ...> tag,
  // with the parser Name filled - any attribute following as xtAttribute
  // - xtElementEnd is returned for each </name> or self-closing '/>' mark,
  // with the parser Name filled
  // - xtAttribute is returned for each name="value" pair, Name/Value filled
  // - xtText is returned for any text content between markup, Value filled
  // with the raw (possibly escaped) text - see ValueToUtf8 to unescape it
  // - xtCData is returned for each <![CDATA[...]]> section, Value filled
  // with the verbatim content
  // - xtComment is returned for each <!--...--> section, if xpoKeepComments
  // option was defined at Init - silently skipped otherwise
  // - xtPI is returned for each <?name ...?> processing instruction, if the
  // xpoKeepPI option was defined at Init - silently skipped otherwise
  TXmlToken = (
    xtNotStarted,
    xtEof,
    xtError,
    xtElementStart,
    xtAttribute,
    xtElementEnd,
    xtText,
    xtCData,
    xtComment,
    xtPI);

  /// parsing errors as recognized during TXmlParser process
  // - see XML_ERROR[] constant to retrieve the corresponding text description
  TXmlParserError = (
    xpeNone,
    xpeEofInTag,
    xpeSlashInTag,
    xpeUnexpectedTagEnd,
    xpeInvalidAttrName,
    xpeMissingAttrValue,
    xpeMissingAttrQuote,
    xpeEofInAttribute,
    xpeEofElement,
    xpeEofToken,
    xpeVoidEndTag,
    xpeEofEndTag,
    xpeUnexpectedEndTag,
    xpeWrongEndTag,
    xpeEofInComment,
    xpeEofInCdata,
    xpeUnsupportedMarkup,
    xpeVoidPiName,
    xpeEofInPi,
    xpeVoidTagName,
    xpeTagNameTooLong,
    xpeTooMuchNesting,
    xpeXmlUnescapeFailed);

  /// option to refine TXmlParser process
  // - xpoNoException would disable raising EXmlException and return xtError
  // - xpoStripNamespacePrefix would remove any 'ns:' prefix from the reported
  // element and attribute names - the prefix is part of the name otherwise
  // (this "basic" parser does no URI namespace binding by design)
  // - xpoDontCheckEndTagName won't call CompareMem() on </tag> against <tag>
  // - xpoKeepComments and xpoKeepPI would return xtComment / xtPI tokens,
  // which are silently skipped by default
  // - xpoKeepWhiteSpace would return xtText tokens made only of whitespace,
  // which are silently skipped by default
  // - xpoVariantGuessType let XmlToVariant() recognize booleans and numbers
  // - xpoRejectDocType rejects any <!DOCTYPE ...> declaration, whereas simple
  // DOCTYPE declarations are ignored by default without any DTD processing
  TXmlParserOption = (
    xpoNoException,
    xpoStripNamespacePrefix,
    xpoDontCheckEndTagName,
    xpoKeepComments,
    xpoKeepPI,
    xpoKeepWhiteSpace,
    xpoVariantGuessType,
    xpoRejectDocType);

  /// options to refine TXmlParser process
  TXmlParserOptions = set of TXmlParserOption;

  /// a pointer to TXmlParser instance, used mainly for the fluent interface
  PXmlParser = ^TXmlParser;

  /// zero-allocation SAX-like parser over an XML UTF-8 memory buffer
  // - first usage is as full DOM via the XmlToVariant() wrapper function
  // - then we recommend TXmlParser use in high level SAX/DOM hybrid mode:
  // ! var x: TXmlParser;
  // !     header, doc: TDocVariantData;
  // !     footer: RawUtf8;
  // ! begin
  // ! x.Init(xml);
  // ! if x.Find('/root/header') and
  // !    x.Consume(header) then
  // !      ... use header.U['version'] ...
  // ! if x.Find('/root/catalog') then
  // !   while x.Consume('book', book) do
  // !     ... use book.U['title'] or book.I['@id'] ...
  // ! if x.Find('/root/footer') and
  // !    x.ConsumeText(footer) then
  // !      ... footer = text in <footer>text</footer> ...
  // - if you really want to Consume() only what is needed, consider ForEach():
  // ! if x.Rewind.Find('root/catalog') then
  // !   while x.ForEach('book', 0) do
  // !     if x.Find('title') and
  // !       x.ConsumeText(title) then
  // !         ... title = text in each <book><title>text</title></book> ...
  // - for raw SAX/pull usage, call Init() then ParseNext in a loop, e.g. as
  // ! x.Init(pointer(xml), length(xml));
  // ! while true do
  // !   case x.ParseNext of
  // !     ...
  // - as show above, methods are FORWARD-ONLY: use properly Save/Restore or
  // Rewind otherwise you may get a "Missing TXmlParser.Save/Rewind" exception
  // - this is a "basic" parser, from actual simple needs: no DTD support but
  // basic <!DOCTYPE ...> (which makes it immune to entity expansion attacks by
  // design), no URI namespace binding, only the most useful XPath lookup syntax
  // - well-formedness of the tags nesting is verified, and any syntax or
  // nesting error would raise an EXmlException with the faulty line number,
  // unless xpoNoException option was set and ParseNext returns xtError and
  // more information is available in LastError/LastErrorLine
  // - this static structure consumes less than 2KB on stack; to reduce the
  // memory footprint, this parser has some limitations: Depth should be < 255,
  // Names should be < 255 UTF-8 bytes, any root element should be < 4GB of
  // UTF-8 text, and up to 32 Save/Restore levels are allowed
  {$ifdef USERECORDWITHMETHODS}
  TXmlParser = record
  {$else}
  TXmlParser = object
  {$endif USERECORDWITHMETHODS}
  private
    procedure SetOrRaiseLastError;
    procedure SetOrRaiseError(reason: TXmlParserError);
      {$ifdef HASINLINE} inline; {$endif}
    function ParseName(p, e: PUtf8Char): PUtf8Char;
      {$ifdef HASINLINE} inline; {$endif}
    function ParseDocType(p: PUtf8Char): PUtf8Char;
    /// append the current Name/Value attribute into a TDocVariant object
    procedure AttributeToDocVariant(Dest: PDocVariantData);
    /// raw recursive conversion of the current level into a TDocVariant object
    // - fill from attributes and content, until the matching xtElementEnd
    // - the supplied Dest^ should have been just allocated or ZeroClear()
    procedure ToVariant(Dest: PDocVariantData);
  public
    /// the current token kind, as set by the last ParseNext call
    Kind: TXmlToken;
    /// how many elements are currently opened via ParseNext
    // - incremented after a xtElementStart, decremented after a xtElementEnd
    // - by internal design, is limited to 255 as highest allowed value
    Depth: byte;
    /// options to refine TXmlParser process
    Options: TXmlParserOptions;
    /// xpeNone if no error, or the xtError associated context - see XML_ERROR[]
    LastError: TXmlParserError;
    /// 0 if LastError=xpeNone, or xtError line number (starting at 1)
    LastErrorLine: cardinal;
    /// the current token UTF-8 name, pointing within the input buffer
    // - set for xtElementStart, xtElementEnd, xtAttribute and xtPI tokens
    Name: TValuePUtf8Char;
    /// the current token raw value, pointing within the input buffer
    // - set for xtAttribute, xtText, xtCData, xtComment and xtPI tokens
    // - may still contain XML entities: use ValueToUtf8 to decode them
    Value: TValuePointer;
    /// prepare the parsing of a given XML UTF-8 buffer
    // - any UTF-8 BOM would be ignored
    // - the buffer is expected to remain available during the whole parsing
    procedure Init(Text: PUtf8Char; TextLen: PtrInt;
      ParserOptions: TXmlParserOptions = []); overload;
    /// prepare the parsing of a given XML UTF-8 string content
    // - returns @self for a fluent interface
    function Init(const Text: RawUtf8;
      ParserOptions: TXmlParserOptions = []): PXmlParser; overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// reset the current position to the beginning of the XML supplied to Init()
    // - on real data, parsing is done at 2GB/s so Rewind is a common/fair task
    function Rewind: PXmlParser;
    /// locate an element using a simplified XPath-like syntax
    // - with Consume(name,TDocVariant) is the recommended API for TXmlParser
    // - '/root/catalog' calls Rewind to search from the document root
    // - 'catalog/book' search nested <catalog><book> from the current position
    // - '//book' path will find <book> anywhere from the current position
    // - no XPath //book/title, predicates, wildcards, attributes or namespaces
    function Find(Path: PUtf8Char; Sep: AnsiChar = '/'): boolean;
    /// iterate in document order and extract the next match as TDocVariant
    // - together with Find(path) is the recommended API for TXmlParser
    // - just a wrapper around Next(ElementName) + Consume(Doc)
    function Consume(const ElementName: RawUtf8; var Doc: TDocVariantData;
      DocOptions: TDocVariantOptions = JSON_XML): boolean; overload;
      {$ifdef HASINLINE} inline; {$endif}
    /// iterate over the direct child elements matching a given name
    // - preserves the outer parser position so Find(), Consume() or nested
    // ForEach() calls may safely be used inside the loop
    // - each nested loop should use its own slot identifier in the 0..31 range:
    // ! if x.Rewind.Find('datasets') then
    // !   while x.ForEach('dataset', 0) do
    // !     if x.Find('tableHead/fields') then
    // !       while x.ForEach('field', 1) do
    // !         if x.Find('units') and
    // !            x.ConsumeText(s) and
    // !            (s = 'arcsec') then
    // !           inc(n);
    function ForEach(const ElementName: RawUtf8; LoopSlot: cardinal): boolean;
    /// iterate to the next token of the input, returning xtEof when done
    // - may raise EXmlException or returns xtError if xpoNoException was set
    // - so for the following XML:
    // $ <book id="1">
    // $   <title>mORMot</title>
    // $   <price>42</price>
    // $ </book>
    // the raw decoded stream is
    // $  ParseNext/Kind   Name    Value
    // $  xtElementStart   book
    // $  xtAttribute      id      1
    // $  xtElementStart   title
    // $  xtText                   mORMot
    // $  xtElementEnd     title
    // $  xtElementStart   price
    // $  xtText                   42
    // $  xtElementEnd     price
    // $  xtElementEnd     book
    // $  xtEof
    function ParseNext: TXmlToken;
    /// returns the current Name as an allocated UTF-8 string
    procedure NameToUtf8(var result: RawUtf8);
      {$ifdef HASINLINE}inline;{$endif}
    /// decode the current Value as an allocated UTF-8 string
    // - decoding any XML entity, unless the current token is a verbatim
    // xtCData/xtComment section
    // - on decoding error, raise EXmlException or returns false if xpoNoException
    function ValueToUtf8(var Dest: RawUtf8): boolean;
      {$ifdef HASINLINE}inline;{$endif}
    /// decode and append the current Value to an existing UTF-8 string
    // - on decoding error, raise EXmlException or returns false if xpoNoException
    function ValueAppendToUtf8(var Dest: RawUtf8): boolean;
    /// iterate over the direct child elements matching a given name
    // - expects the current position to define the parent element
    // - returns true and leaves Kind=xtElementStart on success
    // - returns false when no matching child is found in the current subtree
    function Next(const ElementName: RawUtf8): boolean; overload;
      {$ifdef HASINLINE}inline;{$endif}
    /// iterate over the direct child elements matching a given name
    function Next(ElementName: PUtf8Char; ElementLen: PtrInt): boolean; overload;
    /// consume/skip the current element subtree
    // - expects to be on xtElementStart, and goes to the matching xtElementEnd
    function Skip: boolean;
    /// consume the current element subtree into a TDocVariant
    // - expects to be on xtElementStart, and goes to the matching xtElementEnd
    // - any attribute would be included as '@name' TDocVariant fields
    function Consume(var Doc: TDocVariantData;
      DocOptions: TDocVariantOptions = JSON_XML): boolean; overload;
    /// consume the current element subtree as text
    // - expects to be on xtElementStart, and goes to the matching xtElementEnd
    // - ignores any attributes and nested elements
    function ConsumeText(var Dest: RawUtf8): boolean;
    /// iterate until a given element name is reached anywhere in the content
    // - used e.g. to implement Find('//book')
    function FindAny(ElementName: PUtf8Char; ElementLen: PtrInt): boolean;
    /// retrieve a text sub-value
    // - relative and '//...' paths preserve the current parser position
    // - an absolute '/...' path rewinds from the document root and leaves the
    // parser at the resulting position
    function GetU(Path: PUtf8Char; var V: RawUtf8): boolean;
    /// retrieve an integer sub-value wrapping a GetU() transient call
    function GetI(Path: PUtf8Char; var V: Int64): boolean;
    /// save the current state of the parser (Position, Kind and Depth)
    // - up to 32 Save/Restore nested levels are allowed
    procedure Save;
    /// restore the previous state of the parser (Position, Kind and Depth)
    procedure Restore;
    /// continue after the element from a previously saved level
    // - skips its remaining subtree without rewinding the current position
    // - faster than Restore + Skip when the subtree was already partly consumed
    // - as used e.g. by the ForEach() method
    function RestoreAndSkip: boolean;
    /// the offset of the current token in the input buffer
    function Position: PtrInt;
      {$ifdef HASINLINE}inline;{$endif}
    /// raise the EXmlException corresponding to LastError/LastErrorLine
    // - do nothing if LastError = xpeNone
    procedure RaiseException;
  private
    {$ifndef FPCX86NOTPIC}
    fTab: PAnsiCharToByte; // = XML_KIND[] lookup table (inlined on FPC only)
    {$endif FPCX86NOTPIC}
    fBegin, fCur, fToken, fAfter: PUtf8Char;
    fStackLen: TByteToByte;           // 255-byte names
    fStackPos: TByteToCardinal;       // 32-bit offsets from fBegin
    fSave: array[0..31] of TQwordRec; // for Save/Restore (len=fStackLen[255])
  end;

const
  /// text description of all TXmlParser process errors
  XML_ERROR: array[TXmlParserError] of RawUtf8 = (
    '',
    'unexpected end of input within a tag',      // xpeEofInTag
    'invalid "/" within a tag',                  // xpeSlashInTag
    'unexpected tag ending',                     // xpeUnexpectedTagEnd
    'void or invalid attribute name',            // xpeInvalidAttrName
    'attribute expects "="',                     // xpeMissingAttrValue
    'attribute value expects quotes',            // xpeMissingAttrQuote
    'unfinished attribute value',                // xpeEofInAttribute
    'unexpected end of input: unclosed element', // xpeEofElement
    'unexpected end of input after "<"',         // xpeEofToken
    'void or invalid end tag name',              // xpeVoidEndTag
    'end tag expects ">"',                       // xpeEofTagName
    'unexpected end tag',                        // xpeUnexpectedEndTag
    'mismatched end tag',                        // xpeWrongEndTag
    'unfinished comment',                        // xpeEofInComment
    'unfinished CDATA',                          // xpeEofInCdata
    'unsupported DTD or <!..> markup',           // xpeUnsupportedMarkup
    'void or invalid PI name',                   // xpeVoidPiName
    'unfinished processing instruction',         // xpeEofInPi
    'void or invalid name',                      // xpeVoidTagName
    'unexpectedly long name (max 255)',          // xpeTagNameTooLong
    'too much nesting',                          // xpeTooMuchNesting
    'XmlUnescape decoding failed');              // xpeXmlUnescapeFailed

/// parse XML UTF-8 content into a TDocVariant document
// - a late-binding-friendly mapping, following common XML-to-JSON conventions:
// each element becomes an object field named after it; repeated sibling
// elements of the same name are gathered into an array; attributes appear as
// fields with a '@' prefix; an element with no attribute and only text becomes
// a plain string value; mixed content stores its text as a '#text' field;
// CDATA sections are handled as text; comments and PI are ignored
// - all values are stored as strings - XML is untyped text by nature
// - only xpoStripNamespacePrefix is used from ParseOptions
// - raises EXmlException on any malformed or unsupported input (e.g. DTD)
procedure XmlToVariant(const Xml: RawUtf8; var Doc: variant;
  ParseOptions: TXmlParserOptions = []; Options: TDocVariantOptions = JSON_XML);

/// convenient wrapper around XmlToVariant() with no EXmlException
// - return xpeNone on success, or the corresponding matching error
function TryXmlToVariant(const Xml: RawUtf8; var Doc: variant;
  ParseOptions: TXmlParserOptions = [];
  Options: TDocVariantOptions = JSON_XML): TXmlParserError;

/// convert XML UTF-8 content into a JSON object
// - just a wrapper around XmlToVariant() + TDocVariantData.ToJson
// - see JsonToXml() for the reverse process
function XmlToJson(const Xml: RawUtf8; ParseOptions: TXmlParserOptions = [];
  Options: TDocVariantOptions = JSON_XML): RawUtf8;

/// append a TDocVariant document as XML content into a TTextWriter
// - this is the reverse of XmlToVariant(), processing the TDocVariantData
// Names[] and Values[] directly: '@name' fields are written as XML attributes
// of their enclosing element, and a '#text' field as its text content
// - unlike AddJsonToXml(), the whole object is available at once, so the
// '@name' fields don't need to appear before its content fields
// - as called by the VariantToXml() wrapper
procedure AddVariantToXml(W: TTextWriter; const Doc: variant;
  Options: TJsonToXmlOptions = JXO_ENABLED);

/// convert a TDocVariant document into XML UTF-8 content
// - just a wrapper around AddVariantToXml(), with an optional header (e.g.
// XMLUTF8_HEADER) and an optional name space content node nesting the data,
// as JsonToXml() does
// - VariantToXml(XmlToVariant(x)) would return the original XML content
function VariantToXml(const Doc: variant; const Header: RawUtf8 = XMLUTF8_HEADER;
  const NameSpace: RawUtf8 = ''; Options: TJsonToXmlOptions = JXO_ENABLED): RawUtf8;


{ ************* YAML 1.2 core-schema to JSON or TDocVariant Support }

{ main high-level YAML conversion functions }

type
  /// exception raised by YAML parser on unsupported or invalid input
  EYamlException = class(ESynException);

  /// customize YAML serialization output - NOT IMPLEMENTED YET
  // - ywoFlowCompact: emit flow style ([] / {}) for short / leaf containers
  // - ywoNoComments: placeholder; this parser does not preserve comments
  TYamlWriterOption = (
    ywoFlowCompact,
    ywoNoComments);
  TYamlWriterOptions = set of TYamlWriterOption;

const
  /// TDocVariant flavor for YAML, enabling floating numbers
  // - we don't enable name interning by default because it is actually slower
  // for typical YAML small content
  JSON_YAML = JSON_FAST_FLOAT;

/// parse YAML UTF-8 text into a TDocVariantData
// - accepts YAML 1.2 core-schema subset (see unit header)
// - raises EYamlException on unsupported constructs or syntactic errors
// - Options defaults to mormot.net.openapi-compatible values when empty
procedure YamlToVariant(const Yaml: RawUtf8; out Doc: TDocVariantData;
  Options: TDocVariantOptions = JSON_YAML);

/// convenient wrapper called e.g. by TOpenApiParser.ParseYaml()
// - will catch internally any EYamlException and return false on failure
function TryYamlToVariant(const Yaml: RawUtf8;
  out Doc: TDocVariantData; Options: TDocVariantOptions = JSON_YAML): boolean;

/// parse a YAML file into a TDocVariantData
// - file is expected to be UTF-8 (BOM tolerated); see YamlToVariant
// - will catch internally any EYamlException and return false on failure
function TryYamlFileToVariant(const FileName: TFileName; out Doc: TDocVariantData;
  Options: TDocVariantOptions = JSON_YAML): boolean;

/// serialize a TDocVariant as YAML 1.2 UTF-8 text
function VariantToYaml(const Doc: variant;
  Options: TYamlWriterOptions = []): RawUtf8;

/// save a TDocVariant as a YAML file (UTF-8, no BOM, LF line endings)
procedure SaveVariantToYamlFile(const Doc: variant; const FileName: TFileName;
  Options: TYamlWriterOptions = []);

/// recognize *.yaml and *.yml file patterns
function IsYamlFileName(const FileName: TFileName): boolean;

/// convert YAML 1.2 UTF-8 text directly into a JSON RawUtf8
// - convenience wrapper around the internal parser's JSON buffer, useful for
// pipelines that feed further JSON-based processing (e.g. RTTI settings,
// JsonToObject, LoadJson) without going through TDocVariantData
// - returns '' on parse failure (inspect EYamlException for details)
function YamlToJson(const Yaml: RawUtf8): RawUtf8;

/// convert YAML 1.2 UTF-8 text directly into a JSON RawUtf8
// - will catch internally any EYamlException and return false on failure
function TryYamlToJson(const Yaml: RawUtf8; out Json: RawUtf8): boolean;

/// convert JSON UTF-8 text into YAML 1.2 UTF-8 text
// - pipes the JSON through TDocVariantData then VariantToYaml
// - useful for converting existing JSON settings files or API payloads to YAML
function JsonToYaml(const Json: RawUtf8; Options: TYamlWriterOptions = [];
  DocOptions: TDocVariantOptions = JSON_YAML): RawUtf8;

var
  /// maximum YAML nesting depth before the parser raises EYamlException
  // - default 512 is ample for real-world OpenAPI specs; raise for
  // pathologically deep inputs
  // - converts would-be EStackOverflow into a clean EYamlException with
  // line info; guards both block and flow recursive descent
  YamlMaxDepth: integer = 512;


{ low-level functions which may be handy in some scenarios }

/// YAML 1.2 core-schema decimal/hexa/octal integer with safe overflow detection
// - return false on signed 64-bit overflow so caller falls back to string
function TryYamlInt(p: PUtf8Char; out V: Int64): boolean;

/// YAML 1.2 core-schema decimal/hexa/octal number detection
function IsYamlNumber(P: PUtf8Char): boolean;

/// strip an unquoted trailing "# ..." YAML comment from a scalar fragment
// - accounts for single/double quoted spans where # is literal
procedure YamlStripLineComment(var S: RawUtf8);

/// emit some text as YAML string, with JSON-escaped double-quotes if needed
procedure WriteYamlString(W: TJsonWriter; P: PUtf8Char; L: PtrInt);

/// emit some variant as YAML string, with JSON-escaped double-quotes if needed
procedure WriteYamlVariant(W: TJsonWriter; const V: variant);


{ ************* TOML 1.1 to JSON or TDocVariant Support }

type
  /// exception raised by TomlToVariant() and VariantToToml() on failure
  ETomlException = class(ESynException);

const
  /// TDocVariant flavor for TOML, with case-sensitive names, as JSON_XML
  JSON_TOML = JSON_FAST_FLOAT + [dvoNameCaseSensitive];

  /// maximum nesting of tables and arrays in TOML input and output
  // - the root table is at level 0, and any table or array is one level
  // deeper than its parent, so an [[array of tables]] uses two levels
  TOML_MAX_DEPTH = 255;

/// parse TOML 1.1 UTF-8 text into a TDocVariant document
// - tables are objects, and arrays of tables are arrays of objects
// - integers (decimal, 0x hexadecimal, 0o octal or 0b binary) are stored as
// varInteger/varInt64, and floats as varCurrency/varDouble as with JSON, so a
// float with more than 4 decimals is stored as text if dvoAllowDoubleValue is
// not in Options - inf and nan are always stored as varDouble
// - the four date/time types are stored as text, as written, with no check of
// their values: use e.g. Iso8601ToDateTime() to decode them
// - comments are ignored, and key names are case-sensitive
// - a void "" key is refused, since TDocVariant does not support such a name
// - a \u0000 escape is decoded as '?', as our JSON parser does
// - raises ETomlException with the line number on any error
procedure TomlToVariant(const Toml: RawUtf8; out Doc: TDocVariantData;
  Options: TDocVariantOptions = JSON_TOML);

/// parse TOML 1.1 UTF-8 text into a TDocVariant document, with no exception
// - return false on error, leaving Doc void, and ErrorMsg^ with the text of
// the ETomlException raised by TomlToVariant(), if ErrorMsg is not nil
function TryTomlToVariant(const Toml: RawUtf8; out Doc: TDocVariantData;
  Options: TDocVariantOptions = JSON_TOML; ErrorMsg: PRawUtf8 = nil): boolean;

/// convert TOML 1.1 UTF-8 text into JSON
// - just a wrapper around TryTomlToVariant() + TDocVariantData.ToJson
// - inf and nan are written as JSON_NAN[] strings, since JSON has no such value
// - returns '' on any error
function TomlToJson(const Toml: RawUtf8): RawUtf8;

/// serialize a TDocVariant object as TOML 1.1 UTF-8 text
// - each object is written with its values first, then its nested objects as
// [tables], and its arrays of objects as [[arrays of tables]] - other arrays
// are written inline, with their objects as { inline tables }
// - a null member is skipped, since TOML has no null
// - raises ETomlException if Doc is not an object, if an array contains null,
// if an unsigned integer is above High(Int64), or if TOML_MAX_DEPTH is exceeded
function VariantToToml(const Doc: variant): RawUtf8;

/// convert JSON UTF-8 text into TOML 1.1 UTF-8 text
// - just a wrapper around TDocVariantData.InitJson + VariantToToml()
// - returns '' on invalid JSON - and also for a void {} object
function JsonToToml(const Json: RawUtf8;
  DocOptions: TDocVariantOptions = JSON_TOML): RawUtf8;

/// recognize the *.toml file pattern
function IsTomlFileName(const FileName: TFileName): boolean;


{ ************* CSV Input to JSON }

type
  /// result of parsing a CSV document with a header row
  TCsvError = (
    ceNone,
    ceNoInput,
    ceInvalidDelimiter,
    ceInvalidHeader,
    ceInvalidQuote,
    ceColumnCount,
    ceEmbeddedNul);

const
  /// static descriptions of CSV parsing results
  CSV_ERROR: array[TCsvError] of RawUtf8 = (
    '',
    'CSV requires a header row',
    'Invalid CSV delimiter',
    'CSV headers must be nonempty and unique',
    'Invalid CSV quoting',
    'CSV row does not match its header width',
    'Embedded NUL in CSV input');

/// append a CSV document as a compact JSON array of objects
// - Csv is read-only zero-terminated 8-bit text, with no UTF-8 validation
// - the first row defines nonempty, case-sensitive unique property names
// - all cells remain strings, preserving leading zeros, spaces and empty cells
// - quoted cells support doubled quotes and embedded CR/LF; row endings may
// be CR, LF or CRLF, and every data row must match the header column count
// - Separator must be a printable ASCII character or tab, except double quote
// - W must be a valid writer; it is not flushed or freed by this function
// - returns ceNone on success; failure may have appended partial JSON to W
// - pointer input cannot detect embedded NUL: use the RawUtf8 overload to do so
// - writer and allocation exceptions are propagated to the caller
function CsvToJson(Csv: PUtf8Char; W: TJsonWriter;
  Separator: AnsiChar = ','): TCsvError; overload;

/// convert CSV into compact JSON, clearing Json on any parsing error
// - rejects physical embedded NUL before calling the pointer overload
// - Csv and Json must be distinct variables; no encoding conversion is done
function CsvToJson(const Csv: RawUtf8; out Json: RawUtf8;
  Separator: AnsiChar = ','): TCsvError; overload;


{ ************* Relational Markdown and CSV Tables from JSON or TDocVariant }

type
  /// tune JSON/Variant conversion into relational tables
  // - by default, collect all fields in first appearance order, write missing
  // values as empty cells, and report non-uniform fields as remarks
  // - tboFirstRowFields ignores fields not present in the first object at each
  // path; tboStrictFields takes precedence and rejects missing or new fields
  // - tboStrictTypes rejects different non-null scalar types; all numeric
  // variants share one type, and null does not constrain a field type
  // - tboMixedAsJson writes mixed object/scalar arrays and arrays of arrays as
  // one 'value' column, serializing container items as compact JSON; scalar
  // items retain their usual text; tboStrictTypes takes precedence
  // - tboNullAsText writes explicit scalar null as 'null'; missing fields
  // always remain empty, including fields below a null object
  // - tboKeepArrayIndex adds a zero-based '__index' data column for array rows;
  // the index restarts for each parent array, unlike the per-table row ID
  TTableOption = (
    tboFirstRowFields,
    tboStrictFields,
    tboStrictTypes,
    tboMixedAsJson,
    tboNullAsText,
    tboKeepArrayIndex);
  TTableOptions = set of TTableOption;

  /// overall result of a relational table conversion
  // - the first two values indicate complete output; Info is empty on plain
  // success, otherwise contains bounded LF-separated remarks or an error
  // - normal data errors do not raise an exception; memory allocation errors
  // are not intercepted
  TTableResult = (
    tbrSuccess,
    tbrSuccessWithRemarks,
    tbrInvalidJson,
    tbrInvalidData,
    tbrTooDeep,
    tbrOutputError);

  /// schema shared by every row of one table
  // - Name is RootName followed by dotted property paths for child arrays
  // - Path is the source path, starting with '$', with '[]' for array items
  // - ParentName is empty at the root, otherwise the exact parent table Name
  // - Columns contains data fields only, without '__rowid' or '__parentid'
  // - names are case-sensitive; literal dots, brackets and backslashes are
  // backslash-escaped, control characters use \u00XX, and reserved field names
  // '__rowid', '__parentid' and '__index' receive a leading backslash
  TTableInfo = record
    Name: RawUtf8;
    Path: RawUtf8;
    ParentName: RawUtf8;
    Columns: TRawUtf8DynArray;
  end;

  /// one row passed to a relational table writer
  // - ID starts at 1 and increases within its table; ParentID identifies the
  // owning row in Table.ParentName, or is 0 for the root table
  // - Values is aligned with Table.Columns and contains unescaped UTF-8 text
  // - the callback must copy any data it wants to retain after returning
  TTableRow = record
    ID: TID;
    ParentID: TID;
    Values: TRawUtf8DynArray;
  end;
  PTableRow = ^TTableRow;

  /// events sent once per table, in parent-before-child depth-first order
  TTableWriteEvent = (
    tweBegin,
    tweRow,
    tweEnd);

  /// callback receiving a complete schema, its rows, then its end event
  // - Row is nil for tweBegin/tweEnd, and is only valid during tweRow
  // - called after schema discovery; scalar conversion occurs during output
  // - must not modify Doc or its referenced data; an exception stops further
  // events and returns tbrOutputError, but earlier callback effects remain
  TOnTableWrite = procedure(Event: TTableWriteEvent;
    const Table: TTableInfo; Row: PTableRow) of object;

  /// the supported output text formats for our relational table writer
  TTableTextFormat = (
    ttfCsv,
    ttfMarkdownCsv,
    ttfMarkdownPipe);

const
  /// union of fields, with native scalar conversion and no type checking
  TABLE_DEFAULT = [];
  /// require the same fields and compatible scalar types in every row
  TABLE_STRICT = [tboStrictFields, tboStrictTypes];
  /// maximum exported object/table nesting, including the root container
  TableMaxDepth = 32;

  /// TDocVariant options to be used by TableLoadJson() wrapper
  JSON_TABLE: TDocVariantOptions = JSON_FAST_FLOAT + [dvoNameCaseSensitive,
    dvoJsonParseDoNotGuessCount, dvoJsonParseDoNotTryCustomVariants];

/// normalize a TDocVariant or scalar into relational tables
// - apply its reconstructed data schema to a TOnTableWrite callback in a SAX way
// - an object becomes one row, an array becomes consecutive rows, and a scalar
// becomes one row with a 'value' column; an empty array has headers but no rows
// - nested objects flatten into dotted columns, and each array becomes a
// child table linked by '__parentid', without any Cartesian product
// - sibling arrays and repeated arrays under different parents share schemas
// at the same path, with independent per-table row ID sequences
// - field order follows first appearance at each object level; empty nested
// objects have no leaf columns; null containers produce no child rows
// - object/array/scalar changes at one field path are rejected; the mixed
// array option only applies to array items, not to conflicting field shapes
// - scalar values use VariantToUtf8, with textual booleans and optional null
// text; dates, native variant arrays and custom variants follow core conversion
// - caller-supplied variants are trusted, with no scalar-content or UTF-8
// validation; scalar types are compared only when tboStrictTypes is specified
// - duplicate object names follow native lookup and keep the first occurrence
// - skipped fields are not traversed; JSON fallback uses the native serializer
// without another validation pass; TableMaxDepth bounds exported table nesting
// - retains source row references, so Doc and its aliases must remain unchanged;
// conversion errors during output return tbrOutputError
function VariantToTables(const Doc: variant; const OnWrite: TOnTableWrite;
  out Info: RawUtf8; Options: TTableOptions = TABLE_DEFAULT;
  const RootName: RawUtf8 = 'root'): TTableResult;

/// decode JSON then normalize its value into relational tables
// - accepts an optional UTF-8 BOM, but no comments or extended JSON syntax
// - uses IsValidJson and JsonToAnyVariant, with case-sensitive names and
// JSON_FAST_FLOAT numeric precision/formatting
// - syntax and string escapes follow native mORMot rules; this is not a full
// RFC 8259 validator
// - as with TDocVariant, empty JSON property names are ignored and \u0000 is
// decoded as '?'; raw embedded NUL and invalid UTF-8 input are rejected
// - checks UTF-8 once at the JSON boundary, then trusts the decoded variants
// - input is never modified; invalid JSON produces a nonempty Info diagnostic
function JsonToTables(const Json: RawUtf8; const OnWrite: TOnTableWrite;
  out Info: RawUtf8; Options: TTableOptions = TABLE_DEFAULT;
  const RootName: RawUtf8 = 'root'): TTableResult;

/// convert a document into relational Markdown
// - ttfMarkdownCsv (default) emits one '### table.csv' fenced CSV section per table
// - ttfMarkdownPipe emits regular pipe tables with escaped cell content
// - emits UTF-8 with LF record endings and a final blank line; fenced CSV
// preserves the original cell content, including embedded CR/LF
// - '__rowid' is always first, followed by '__parentid' for child tables
// - Md is cleared on failure, including a failure after partial generation
function VariantToMd(const Doc: variant; out Md, Info: RawUtf8;
  Options: TTableOptions = TABLE_DEFAULT; const RootName: RawUtf8 = 'root';
  Format: TTableTextFormat = ttfMarkdownCsv): TTableResult;

/// decode JSON as JsonToTables then convert its value into relational Markdown
function JsonToMd(const Json: RawUtf8; out Md, Info: RawUtf8;
  Options: TTableOptions = TABLE_DEFAULT; const RootName: RawUtf8 = 'root';
  Format: TTableTextFormat = ttfMarkdownCsv): TTableResult;

/// convert a document into one CSV text per relational table
// - this format is very convenient to feed a LLM with some CSV instead of JSON
// - emits UTF-8 without BOM, comma separators and LF record endings
// - fields containing comma, quote, CR or LF are quoted, doubling inner quotes
// - field contents, including embedded CR/LF, are preserved without trimming
// - '__rowid' is always first, followed by '__parentid' for child tables
// - Csv is nil on failure; this function does not create any physical file
function VariantToCsv(const Doc: variant; out Csv: TTextPairs;
  out Info: RawUtf8; Options: TTableOptions = TABLE_DEFAULT;
  const RootName: RawUtf8 = 'root'): TTableResult;

/// decode JSON as JsonToTables then convert its value into relational CSV texts
function JsonToCsv(const Json: RawUtf8; out Csv: TTextPairs;
  out Info: RawUtf8; Options: TTableOptions = TABLE_DEFAULT;
  const RootName: RawUtf8 = 'root'): TTableResult;



{ ************* Markup (e.g. Markdown or Emoji) process }

type
  /// tune AddHtmlEscapeWiki/AddHtmlEscapeMarkdown wrapper functions process
  // - heHtmlEscape will escape any HTML special chars, e.g. & into &amp;
  // - heEmojiToUtf8 will convert any Emoji text into UTF-8 Unicode character,
  // recognizing e.g. :joy: or :) in the text
  TTextWriterHtmlEscape = set of (
    heHtmlEscape,
    heEmojiToUtf8);

/// convert some wiki-like text into proper HTML
// - convert all #13#10 into <p>...</p>, *..* into <em>..</em>, +..+ into
// <strong>..</strong>, `..` into <code>..</code>, and http://... as
// <a href=http://...>
// - escape any HTML special chars, and Emoji tags as specified with esc
procedure AddHtmlEscapeWiki(W: TTextWriter; P: PUtf8Char;
  esc: TTextWriterHtmlEscape = [heHtmlEscape, heEmojiToUtf8]);

/// convert minimal Markdown text into proper HTML
// - see https://enterprise.github.com/downloads/en/markdown-cheatsheet.pdf
// - convert all #13#10 into <p>...</p>, *..* into <em>..</em>, **..** into
// <strong>..</strong>, `...` into <code>...</code>, backslash espaces \\
// \* \_ and so on, [title](http://...) and detect plain http:// as
// <a href=...>
// - create unordered lists from trailing * + - chars, blockquotes from
// trailing > char, and code line from 4 initial spaces
// - as with default Markdown, won't escape HTML special chars (i.e. you can
// write plain HTML in the supplied text) unless esc is set otherwise
// - only inline-style links and images are supported yet (not reference-style);
// tables aren't supported either
procedure AddHtmlEscapeMarkdown(W: TTextWriter; P: PUtf8Char;
  esc: TTextWriterHtmlEscape = [heEmojiToUtf8]);

/// escape some wiki-marked text into HTML
// - just a wrapper around AddHtmlEscapeWiki() process
function HtmlEscapeWiki(const wiki: RawUtf8;
  esc: TTextWriterHtmlEscape = [heHtmlEscape, heEmojiToUtf8]): RawUtf8;

/// escape some Markdown-marked text into HTML
// - just a wrapper around AddHtmlEscapeMarkdown() process
function HtmlEscapeMarkdown(const md: RawUtf8;
  esc: TTextWriterHtmlEscape = [heEmojiToUtf8]): RawUtf8;

type
  /// map the first Unicode page of Emojis, from U+1F600 to U+1F64F
  // - naming comes from github/Markdown :identifiers: and copied in EMOJI_RTTI[]
  TEmoji = (
    eNone,
    eGrinning,
    eGrin,
    eJoy,
    eSmiley,
    eSmile,
    eSweat_smile,
    eLaughing,
    eInnocent,
    eSmiling_imp,
    eWink,
    eBlush,
    eYum,
    eRelieved,
    eHeart_eyes,
    eSunglasses,
    eSmirk,
    eNeutral_face,
    eExpressionless,
    eUnamused,
    eSweat,
    ePensive,
    eConfused,
    eConfounded,
    eKissing,
    eKissing_heart,
    eKissing_smiling_eyes,
    eKissing_closed_eyes,
    eStuck_out_tongue,
    eStuck_out_tongue_winking_eye,
    eStuck_out_tongue_closed_eyes,
    eDisappointed,
    eWorried,
    eAngry,
    ePout,
    eCry,
    ePersevere,
    eTriumph,
    eDisappointed_relieved,
    eFrowning,
    eAnguished,
    eFearful,
    eWeary,
    eSleepy,
    eTired_face,
    eGrimacing,
    eSob,
    eOpen_mouth,
    eHushed,
    eCold_sweat,
    eScream,
    eAstonished,
    eFlushed,
    eSleeping,
    eDizzy_face,
    eNo_mouth,
    eMask,
    eSmile_cat,
    eJoy_cat,
    eSmiley_cat,
    eHeart_eyes_cat,
    eSmirk_cat,
    eKissing_cat,
    ePouting_cat,
    eCrying_cat_face,
    eScream_cat,
    eSlightly_frowning_face,
    eSlightly_smiling_face,
    eUpside_down_face,
    eRoll_eyes,
    eNo_good,
    oOk_woman,
    eBow,
    eSee_no_evil,
    eHear_no_evil,
    eSpeak_no_evil,
    eRaising_hand,
    eRaised_hands,
    eFrowning_woman,
    ePerson_with_pouting_face,
    ePray);

var
  /// github/Markdown compatible text of Emojis
  // - e.g. 'grinning' or 'person_with_pouting_face'
  EMOJI_TEXT: array[TEmoji] of RawUtf8;

  /// github/Markdown compatible tag of Emojis, including trailing and ending :
  // - e.g. ':grinning:' or ':person_with_pouting_face:'
  EMOJI_TAG: array[TEmoji] of RawUtf8;

  /// the Unicode character matching a given Emoji, after UTF-8 encoding
  EMOJI_UTF8: array[TEmoji] of RawUtf8;

  /// low-level access to TEmoji RTTI - used when inlining EmojiFromText()
  EMOJI_RTTI: PShortString;

  /// to recognize simple :) :( :| :/ :D :o :p :s characters as smilleys
  EMOJI_AFTERDOTS: array['('..'|'] of TEmoji;

/// setup the Emoji internal structures, e.g. all EMOJI_*[] global variables
// - delayed to reduce process startup time for this seldom-used feature
procedure EmojiInit;

/// recognize github/Markdown compatible text of Emojis
// - for instance 'sunglasses' text buffer will return eSunglasses
// - returns eNone if no case-insensitive match was found
function EmojiFromText(P: PUtf8Char; len: PtrInt): TEmoji;
  {$ifdef HASINLINE}inline;{$endif}

/// low-level parser of github/Markdown compatible text of Emojis
// - supplied P^ should point to ':'
// - will append the recognized UTF-8 Emoji if P contains e.g. :joy: or :)
// - will append ':' if no Emoji text is recognized, and return eNone
// - will try both EMOJI_AFTERDOTS[] and EMOJI_RTTI[] reference set
// - if W is nil, won't append anything, but just return the recognized TEmoji
function EmojiParseDots(var P: PUtf8Char; W: TTextWriter = nil): TEmoji;

/// low-level conversion of UTF-8 Emoji sequences into github/Markdown :identifiers:
procedure EmojiToDots(P: PUtf8Char; W: TTextWriter); overload;

/// conversion of UTF-8 Emoji sequences into github/Markdown :identifiers:
function EmojiToDots(const text: RawUtf8): RawUtf8; overload;

/// low-level conversion of github/Markdown :identifiers: into UTF-8 Emoji sequences
procedure EmojiFromDots(P: PUtf8Char; W: TTextWriter); overload;

/// conversion of github/Markdown :identifiers: into UTF-8 Emoji sequences
function EmojiFromDots(const text: RawUtf8): RawUtf8; overload;


{ ************ INI Files In-memory Access }

/// find a Name= Value in a [Section] of a INI RawUtf8 Content
// - this function scans the Content memory buffer, and is
// therefore very fast (no temporary TMemIniFile is created)
// - if Section equals '', find the Name= value before any [Section]
// - will follow INI relaxed expectations, i.e. ignore spaces/tabs around
// the '=' or ':' sign, and at the end of each input text line
function FindIniEntry(const Content, Section, Name: RawUtf8;
  const DefaultValue: RawUtf8 = ''): RawUtf8;

/// find a Name= Value in a [Section] of a INI WinAnsi Content
// - same as FindIniEntry(), but the value is converted from WinAnsi into UTF-8
function FindWinAnsiIniEntry(const Content, Section, Name: RawUtf8): RawUtf8;

/// find a Name= numeric Value in a [Section] of a INI RawUtf8 Content and
// return it as an integer, or 0 if not found
// - this function scans the Content memory buffer, and is
// therefore very fast (no temporary TMemIniFile is created)
// - if Section equals '', find the Name= value before any [Section]
function FindIniEntryInteger(const Content, Section, Name: RawUtf8): integer;
  {$ifdef HASINLINE}inline;{$endif}

/// find a Name= Value in a [Section] of a .INI file
// - if Section equals '', find the Name= value before any [Section]
// - use internally fast FindIniEntry() function above
function FindIniEntryFile(const FileName: TFileName;
  const Section, Name: RawUtf8; const DefaultValue: RawUtf8 = ''): RawUtf8;

/// update a Name= Value in a [Section] of a INI RawUtf8 Content
// - this function scans and update the Content memory buffer, and is
// therefore very fast (no temporary TMemIniFile is created)
// - if Section equals '', update the Name= value before any [Section]
procedure UpdateIniEntry(var Content: RawUtf8; const Section, Name, Value: RawUtf8);

/// update a Name= Value in a [Section] of a .INI file
// - if Section equals '', update the Name= value before any [Section]
// - use internally fast UpdateIniEntry() function above
procedure UpdateIniEntryFile(const FileName: TFileName; const Section, Name, Value: RawUtf8);

/// find the position of the [SEARCH] section in source
// - return true if [SEARCH] was found, and store pointer to the line after it in source
function FindSectionFirstLine(var source: PUtf8Char; search: PAnsiChar;
  sourceend: PPUtf8Char = nil): boolean;

/// find the position of the [SEARCH] section in source
// - return true if [SEARCH] was found, and store pointer to the line after it in source
// - this version expects source^ to point to an Unicode char array
function FindSectionFirstLineW(var source: PWideChar; search: PUtf8Char): boolean;

/// retrieve the whole content of a section as a string
function GetSectionContent(const Content, SectionName: RawUtf8): RawUtf8;

/// delete a whole [Section]
// - if EraseSectionHeader is TRUE (default), then the [Section] line is also
// deleted together with its content lines
// - return TRUE if something was changed in Content
// - return FALSE if [Section] doesn't exist, or is void with its header kept
function DeleteSection(var Content: RawUtf8; const SectionName: RawUtf8;
  EraseSectionHeader: boolean = true): boolean; overload;

/// delete a whole [Section]
// - if EraseSectionHeader is TRUE (default), then the [Section] line is also
// deleted together with its content lines
// - return TRUE if something was changed in Content
// - return FALSE if [Section] doesn't exist, or is void with its header kept
// - SectionFirstLine may have been obtained by FindSectionFirstLine() function above
function DeleteSection(SectionFirstLine: PUtf8Char; var Content: RawUtf8;
  EraseSectionHeader: boolean = true): boolean; overload;

/// replace a whole [Section] content by a new content
// - create a new [Section] if none was existing
procedure ReplaceSection(var Content: RawUtf8; const SectionName,
  NewSectionContent: RawUtf8); overload;

/// replace a whole [Section] content by a new content
// - create a new [Section] if none was existing
// - SectionFirstLine may have been obtained by FindSectionFirstLine() function above
procedure ReplaceSection(SectionFirstLine: PUtf8Char;
  var Content: RawUtf8; const NewSectionContent: RawUtf8); overload;

/// return TRUE if Value of UpperName does exist in P, till end of current section
// - expects UpperName as 'NAME=' or 'HTTPHEADERNAME:'
// - will follow INI relaxed expectations, i.e. ignore spaces/tabs around '='/':'
function ExistsIniName(P: PUtf8Char; UpperName: PAnsiChar): boolean;
  {$ifdef HASINLINE} inline; {$endif}

/// find the Value of UpperName in P, till end of current INI section
// - expect UpperName already as 'NAME=' for efficient INI key=value lookup
// - will follow INI relaxed expectations, i.e. ignore spaces/tabs around
// the '=' or ':' sign, and at the end of each input text line
function FindIniNameValue(P: PUtf8Char; UpperName: PAnsiChar;
  const DefaultValue: RawUtf8 = ''; PEnd: PUtf8Char = nil): RawUtf8;

/// raw internal function used by FindIniNameValue() with no result allocation
// - Value=nil if not found, or Value<>nil and return length (may be 0 for '')
function FindIniNameValueP(P, PEnd: PUtf8Char; UpperName: PAnsiChar;
  out Value: PUtf8Char): PtrInt;

/// find the Value of UpperName in Content, wrapping FindIniNameValue()
// - will follow INI relaxed expectations, i.e. ignore spaces/tabs around
// the '=' or ':' sign, and at the end of each input text line
function FindIniNameValueU(const Content: RawUtf8; UpperName: PAnsiChar): RawUtf8;
  {$ifdef HASINLINE} inline; {$endif}

/// return TRUE if one of the leftmost Value of UpperName exists in P
// - expect UpperName e.g. as 'CONTENT-TYPE: ' (i.e. HEADER_CONTENT_TYPE_UPPER)
// - expect UpperValues to be an array of upper values with left side matching,
// and ending with nil - as expected by IdemPPChar(), i.e. with at least 2 chars
// - note: won't ignore spaces/tabs around the '=' sign
function ExistsIniNameValue(P: PUtf8Char; const UpperName: RawUtf8;
  UpperValues: PPAnsiChar): boolean;

/// find the integer Value of UpperName in P, till end of current section
// - expect UpperName as 'NAME=' or 'CONTENT-LENGTH:'
// - return 0 if no NAME= entry was found
// - will follow INI relaxed expectations, i.e. ignore spaces/tabs around '='/':'
function FindIniNameValueInteger(P: PUtf8Char; const UpperName: RawUtf8): PtrInt;

/// replace a value from a given set of name=value lines
// - expect UpperName as 'UPPERNAME=', otherwise returns false
// - if no UPPERNAME= entry was found, then Name+NewValue is added to Content
// - a typical use may be:
// ! UpdateNameValue(headers,HEADER_CONTENT_TYPE,HEADER_CONTENT_TYPE_UPPER,contenttype);
// - note: won't ignore spaces/tabs around the '=' sign
function UpdateNameValue(var Content: RawUtf8;
  const Name, UpperName, NewValue: RawUtf8): boolean;

/// returns TRUE if the supplied HTML Headers contains 'Content-Type: text/...',
// 'Content-Type: application/json' or 'Content-Type: application/xml'
function IsHttpHeadersContentTypeText(Headers: PUtf8Char): boolean;
  {$ifdef HASINLINE}inline;{$endif}

/// search if the WebSocketUpgrade() header is present
// - consider checking the hsrConnectionUpgrade flag instead
function IsHttpHeadersTextWebSocketUpgrade(headers: PUtf8Char): boolean;

type
  /// define IniToObject() and ObjectToIni() extended features
  // - nested objects and multi-line text (if ifMultiLineSections is set) are
  // stored in their own section, named from their section level and property
  // (e.g. [mainprop.nested]) with ifClassSection feature, and/or as
  // mainprop.nested.field = value with ifClassValue
  // - nested arrays (with ifArraySection) are stored as inlined JSON or within
  // prefixed sections like [nested-xxx] with any not azAZ_09 as xxx separator -
  // ObjectToIni() would write them as [nested#0] [nested#1] ...
  // - ifMultiLineJsonArray would parse multi-line field=[val1,... JSON arrays
  // - ifClearValues will let IniToObject() call TRttiCustomProp.ClearValue()
  // on each property
  TIniFeatures = set of (
    ifClassSection, ifClassValue, ifMultiLineSections, ifArraySection,
    ifMultiLineJsonArray, ifClearValues);

/// fill a class Instance properties from an .ini content
// - the class property fields are searched in the supplied main SectionName
// (if SectionName='' then nested objects or arrays will be parsed from their
// own section)
// - returns true if at least one property has been identified
function IniToObject(const Ini: RawUtf8; Instance: TObject;
  const SectionName: RawUtf8 = 'Main'; DocVariantOptions: PDocVariantOptions = nil;
  Level: integer = 0; Features: TIniFeatures =
    [ifClassSection, ifClassValue, ifMultiLineSections, ifArraySection]): boolean;

/// serialize a class Instance properties into an .ini content
// - the class property fields are written in the supplied main SectionName
// - nested objects and multi-line text values are written in their own section,
// named from their section level and property (e.g. [mainprop.nested1.nested2])
function ObjectToIni(const Instance: TObject; const SectionName: RawUtf8 = 'Main';
  Options: TTextWriterWriteObjectOptions =
    [woEnumSetsAsText, woRawBlobAsBase64, woHumanReadableEnumSetAsComment];
    Level: integer = 0; Features: TIniFeatures =
      [ifClassSection, ifMultiLineSections, ifArraySection]): RawUtf8;


{ ************* TSynJsonFileSettings parent class }

type
  /// customize TSynJsonFileSettings process
  // - fsoDisableSaveIfNeeded will disable SaveIfNeeded method process
  // - fsoReadIni will disable JSON loading, and expect INI file format
  // - fsoWriteIni/fsoWriteHjson will force SaveIfNeeded to use INI/HJson format
  // - fsoWriteYaml will force SaveIfNeeded to use YAML encoding; there is no
  // fsoReadYaml since our YAML parser raise exceptions so explicit LoadFromYaml
  // LoadFromFile methods are cleaner for this new feature
  // - fsoNoEnumsComment will customize SaveIfNeeded output
  // - fsoWriteToml will force SaveIfNeeded to use TOML encoding; as for YAML,
  // TOML is read by LoadFromTomlText or LoadFromFile with a .toml extension
  TSynJsonFileSettingsOption = (
    fsoDisableSaveIfNeeded,
    fsoReadIni,
    fsoWriteIni,
    fsoWriteYaml,
    fsoWriteHjson,
    fsoNoEnumsComment,
    fsoWriteToml);
  TSynJsonFileSettingsOptions = set of TSynJsonFileSettingsOption;

  /// abstract parent class able to store settings as JSON/INI/YAML/TOML file
  // - supports standard JSON, but also JSON5, JSONC or HJson variations
  // - fallback and try to read as INI or YAML file if no valid JSON is found
  TSynJsonFileSettings = class(TSynAutoCreateFields)
  protected
    fCurrentContent, fSectionName: RawUtf8;
    fFileName: TFileName;
    fLoadedAsIni: boolean;
    fFileLoadFailed: boolean; // do not overwrite a file which failed to load
    fSettingsOptions: TSynJsonFileSettingsOptions;
    fIniOptions: TIniFeatures;
    fCurrentHash: cardinal;
    // could be overriden to validate the content coherency and/or clean fields
    function AfterLoad(const aText: RawUtf8): boolean; virtual;
  public
    /// initialize this instance and all its published fields
    constructor Create; override;
    /// read existing settings from a JSON or INI (not YAML/TOML) content
    // - if the input is no JSON object, then .INI structure is tried
    // - if fsoReadIni options are set, only .INI format is tried, and no JSON
    // - since our YAML parser raise exceptions, we don't try YAML by default:
    // call explicitly the new LoadFromYaml() method or use .yaml/.yml explicit
    // extension for LoadFromFile() - and LoadFromTomlText() or .toml for TOML
    function LoadFromText(const aContent: RawUtf8;
      const aSectionName: RawUtf8 = 'Main'): boolean;
    {$ifndef PUREMORMOT2}
    /// read existing settings from a JSON or INI (not YAML) content
    // - backward compatibility method - do not use any more but LoadFromText()
    // or the explicit LoadFromJsonText/LoadFromIniText/LoadFromYamlText methods
    function LoadFromJson(const aContent: RawUtf8;
      const aSectionName: RawUtf8 = 'Main'): boolean;
    {$endif PUREMORMOT2}
    /// read existing settings from a JSON content
    // - misleading LoadFromJson() is kept for backward compatibility purposes
    function LoadFromJsonText(const aJson: RawUtf8): boolean;
    /// read existing settings from a INI content
    function LoadFromIniText(const aIni, aSectionName: RawUtf8): boolean;
    /// read existing settings from a YAML content
    // - since YAML
    function LoadFromYamlText(const aYaml: RawUtf8): boolean;
    /// read existing settings from a TOML content
    function LoadFromTomlText(const aToml: RawUtf8): boolean;
    /// read existing settings from a JSON or INI or YAML or TOML file
    // - will guess the format for the .json .ini .yaml .toml file extension, or
    // fallback to LoadFromText() to recognize JSON variants and INI format
    // - failed loading of an existing non-empty file disables SaveIfNeeded()
    // until the next LoadFromFile(); missing/empty files remain writable,
    // as does a readable INI file with other sections but no requested section
    function LoadFromFile(const aFileName: TFileName;
      const aSectionName: RawUtf8 = 'Main'): boolean; virtual;
    /// just a wrapper around ExtractFilePath(FileName);
    function FolderName: TFileName;
    /// persist the settings as a JSON file, named from LoadFromFile() parameter
    // - will use the INI format if it was used at loading, or fsoWriteIni is
    // set; with a non-empty section name, only serialized sections are updated
    // - standalone comments and unknown keys are kept in simple INI sections
    // - [nested-xxx] array sections are updated in their loading order, or
    // replaced by [nested#0] [nested#1] ... if the number of items did change
    // - will use the YAML format if it was used at loading, or fsoWriteYaml is set
    // - will use TOML if it was used at loading, or if fsoWriteToml is set
    // - writing format options should be mutually exclusive; loading TOML
    // selects TOML over previous INI/YAML/Hjson output options
    // - will not overwrite a file which failed to load
    // - return TRUE if file has been modified, FALSE if was not needed or failed
    function SaveIfNeeded: boolean; virtual;
    /// optional persistence file name, as set by LoadFromFile()
    property FileName: TFileName
      read fFileName write fFileName;
    /// allow to customize the storing process
    property SettingsOptions: TSynJsonFileSettingsOptions
      read fSettingsOptions write fSettingsOptions;
    /// allow to customize fsoReadIni/fsoWriteIni storing process
    property IniOptions: TIniFeatures
      read fIniOptions write fIniOptions;
    /// can be used to compare two instances original file content
    // - will use DefaultHashTrim() so value could change after process restart
    property InitialFileHash: cardinal
      read fCurrentHash write fCurrentHash;
  end;
  /// meta-class definition of TSynJsonFileSettings
  TSynJsonFileSettingsClass = class of TSynJsonFileSettings;


{ ********** JSON and Text Preprocessor }

type
  /// tune JsonPreprocess() and TextPreprocess() features
  // - jppIncludeAbsolute enables "include <file>" outside the root folder
  // - jppDebugComment emits debugging comments into the generated content
  // - jppNoNamespaces disables the GlobalInfoFind() fallback for unknown names
  // - jppStrictInclude raises EPreprocException for rejected or failed includes
  // - jppAllowMissingInclude skips files not found by FileExists(); empty or
  // unreadable files, forbidden paths and excessive nesting still fail
  // - jppValidateUtf8 explicitly checks input, definitions and included content
  // - jppJsonImplicitObject enables Hjson root objects without braces in the
  // new JsonPreprocessToWriter() API; other entry points retain their defaults
  // - jppNoExpand makes the writer APIs bypass definitions/includes/expansion
  // - jppNoComments strips comments in JsonPreprocessToWriter() output
  // - jppStrictVariables rejects unresolved required expansions after defaults;
  // existence tests and unused fallback values are still allowed
  TPreprocFlags = set of (
    jppIncludeAbsolute,
    jppDebugComment,
    jppNoNamespaces,
    jppStrictInclude,
    jppAllowMissingInclude,
    jppValidateUtf8,
    jppJsonImplicitObject,
    jppNoExpand,
    jppNoComments,
    jppStrictVariables);

  /// failure reported by the configurable pre-processor entry points
  EPreprocException = class(ESynException);

  /// optional counters accumulated by one or several pre-processor calls
  // - nonempty reads are counted, including repeated includes
  // - IncludeBytes counts included/inserted bytes after BOM decoding
  TPreprocStatistics = record
    IncludeFiles: Int64;
    InsertFiles: Int64;
    IncludeBytes: Int64;
  end;
  PPreprocStatistics = ^TPreprocStatistics;

  /// optional settings for JsonPreprocessToWriter/TextPreprocessToWriter
  // - initialize with Default(TPreprocSettings), or a zeroed local record
  // - Defines contains literal name=value pairs, evaluated before the source
  // - names are case-sensitive [A-Za-z_][A-Za-z0-9_.-]* identifiers
  // - values are not expanded or parsed as DSL; JSON constants/numbers keep
  // their type, and all other values are registered as plain strings
  // - repeated definitions use the last value; source definitions may override
  // - IncludeRoot is shared by all nested includes, as with the older APIs
  // - includes use RawUtf8FromFile(): BOM decoding, or unchanged 8-bit bytes
  // - Statistics may be nil, otherwise counters are accumulated, never reset
  TPreprocSettings = record
    Flags: TPreprocFlags;
    IncludeRoot: TFileName;
    Defines: TRawUtf8DynArray;
    Statistics: PPreprocStatistics;
  end;

/// pre-process a zero-terminated JSON buffer directly into a caller-owned writer
// - leaves P unchanged and does not flush or release W
// - caller must reject embedded #0 bytes using its known input length
// - supports scalar roots; use jppJsonImplicitObject for implicit Hjson objects
// - returns false on parser failure, but does not perform full JSON validation
// - may raise EPreprocException for bad settings, strict include or variable failures
// - already written output is not rolled back
function JsonPreprocessToWriter(P: PUtf8Char; W: TJsonWriter;
  Format: TTextWriterJsonFormat; const Settings: TPreprocSettings): boolean;

/// read and pre-process a JSON/Hjson file into validated compact JSON
// - when Settings.IncludeRoot is empty, use the absolute source directory
// - BOM decoding, embedded #0 rejection and strict JSON output validation
// - raises EPreprocException with the source file name on failure; never
// returns partial output or includes the expanded document in the error
function JsonPreprocessFromFile(const FileName: TFileName;
  const Settings: TPreprocSettings): RawUtf8;

/// pre-process zero-terminated text directly into a caller-owned writer
// - same settings, ownership and partial-output contract as JsonPreprocessToWriter
function TextPreprocessToWriter(P: PUtf8Char; W: TTextWriter;
  const Settings: TPreprocSettings): boolean;

/// pre-process and format JSON with $".." and $(ident) expansion
function JsonPreprocess(const Json: RawUtf8;
  Format: TTextWriterJsonFormat = jsonHumanReadable;
  Flags: TPreprocFlags = []; const IncludeRoot: TFileName = ''): RawUtf8;

/// pre-process and format JSON with $".." and $(ident) expansion into a file
function JsonPreprocessToFile(const Json: RawUtf8; const Dest: TFileName;
  Format: TTextWriterJsonFormat = jsonHumanReadable;
  Flags: TPreprocFlags = []; const IncludeRoot: TFileName = ''): boolean;

/// pre-process and format JSON with $".." and $(ident) expansion into a stream
function JsonPreprocessToStream(const Json: RawUtf8; Dest: TStream;
  Format: TTextWriterJsonFormat = jsonHumanReadable;
  Flags: TPreprocFlags = []; const IncludeRoot: TFileName = ''): boolean;

/// pre-process any text with $".." and $(ident) expansion
function TextPreprocess(const Text: RawUtf8;
  Flags: TPreprocFlags = []; const IncludeRoot: TFileName = ''): RawUtf8;

/// pre-process any text with $".." and $(ident) expansion into a file
function TextPreprocessToFile(const Text: RawUtf8; const Dest: TFileName;
  Flags: TPreprocFlags = []; const IncludeRoot: TFileName = ''): boolean;

/// pre-process any text with $".." and $(ident) expansion into a stream
function TextPreprocessToStream(const Text: RawUtf8; Dest: TStream;
  Flags: TPreprocFlags = []; const IncludeRoot: TFileName = ''): boolean;


{ ********** Source Code Generation Functions }

const
  // published for unit testing in TNetworkProtocols.OpenAPI (e.g. if sorted)
  RESERVED_KEYWORDS: array[0..91] of RawUtf8 = (
    'ABSOLUTE', 'ABSTRACT', 'ALIAS', 'AND', 'ARRAY', 'AS', 'ASM', 'ASSEMBLER',
    'BEGIN', 'CASE', 'CLASS', 'CONST', 'CONSTREF', 'CONSTRUCTOR', 'DESTRUCTOR',
    'DIV', 'DO', 'DOWNTO', 'ELSE', 'END', 'EXCEPT', 'EXPORT', 'EXTERNAL',
    'FALSE', 'FAR', 'FILE', 'FINALIZATION', 'FINALLY', 'FOR', 'FORWARD',
    'FUNCTION', 'GENERIC', 'GOTO', 'IF', 'IMPLEMENTATION', 'IN', 'INHERITED',
    'INITIALIZATION', 'INLINE', 'INTERFACE', 'IS', 'LABEL', 'LIBRARY', 'MOD',
    'NEAR', 'NEW', 'NIL', 'NOT', 'OBJECT', 'OF', 'ON', 'OPERATOR', 'OR', 'OUT',
    'OVERRIDE', 'PACKED', 'PRIVATE', 'PROCEDURE', 'PROGRAM', 'PROPERTY',
    'PROTECTED', 'PUBLIC', 'PUBLISHED', 'RAISE', 'READ', 'RECORD',
    'REINTRODUCE', 'REPEAT', 'RESOURCESTRING', 'SELF', 'SET', 'SHL', 'SHR',
    'STATIC', 'STRING', 'THEN', 'THREADVAR', 'TO', 'TRUE', 'TRY', 'TYPE',
    'UNIT', 'UNTIL', 'USES', 'VAR', 'VARIANT', 'VIRTUAL', 'WHILE', 'WITH',
    'WRITE', 'WRITELN', 'XOR');

/// quickly check if a text is a case-insensitive pascal code keyword
function IsReservedKeyWord(const aName: RawUtf8): boolean;

/// wrap CamelCase() and IsReservedKeyWord() to generate a valid pascal identifier
// - if aName is void after camel-casing, will raise an ESynUnicode
function SanitizePascalName(const aName: RawUtf8; KeyWordCheck: boolean): RawUtf8;

/// generate some pascal source code holding some data binary as constant
// - can store sensitive information (e.g. certificates) within the executable
// - generates a source code snippet of the following format:
// ! const
// !   // Comment
// !   ConstName: array[0..2] of byte = (
// !     $01, $02, $03);
function BinToSource(const ConstName, Comment: RawUtf8; Data: pointer;
  Len: PtrInt; PerLine: PtrInt = 16; const Suffix: RawUtf8 = '';
  LF: TLineFeed = lfSystem): RawUtf8; overload;

/// generate some pascal source code holding some data binary as constant
function BinToSource(const ConstName, Comment: RawUtf8; const Data: RawByteString;
  PerLine: PtrInt = 16; const Suffix: RawUtf8 = '';
  LF: TLineFeed = lfSystem): RawUtf8; overload;

/// generate some pascal source code holding some data binary as constant
procedure BinToSource(Dest: TTextWriter; const ConstName, Comment: RawUtf8;
  Data: pointer; Len, PerLine: PtrInt; const LF: ShortString); overload;

/// generate some pascal source code string constant from UTF-8 text buffer
procedure TextToSource(Dest: TTextWriter; P: PUtf8Char; const LF: ShortString); overload;

/// generate some pascal source code string constant from UTF-8 text
function TextToSource(const Text: RawUtf8; LF: TLineFeed = lfSystem): RawUtf8; overload;

/// generate some pascal source code string constant from UTF-8 text
function TextToSourceShort(const Text: RawUtf8; LF: TLineFeed = lfSystem): ShortString; overload;


implementation


{ ************* HTML Text Conversions }

var
  HTML_ESC: array[hfAnyWhere..hfWithinAttributes] of TAnsiCharToByte;
const
  HTML_ESCAPED: array[1 .. 4] of TShort7 = (
    '&lt;', '&gt;', '&amp;', '&quot;');

procedure __AddHtmlEscape(W: TTextWriter; Text: PUtf8Char; TextLen: PtrInt;
  Fmt: TTextWriterHtmlFormat);
var
  beg: PUtf8Char;
  esc: PAnsiCharToByte;
begin
  if Text <> nil then
    if Fmt <> hfNone then
    begin
      if TextLen > 0 then
        inc(TextLen, PtrUInt(Text)) // PtrUInt(TextLen) = PtrUInt(TextEnd)
      else
        TextLen := 0;
      esc := @HTML_ESC[Fmt];
      beg := Text;
      repeat
        if TextLen = 0 then // slightly faster without TextLen check
          while true do
            if esc[Text^] = 0 then
              inc(Text)
            else
              break
        else
          while (PtrUInt(Text) < PtrUInt(TextLen)) and
                (esc[Text^] = 0) do
            inc(Text);
        W.AddNoJsonEscape(beg, Text - beg);
        if (Text^ = #0) or
           ((TextLen <> 0) and
            (PtrUInt(Text) >= PtrUInt(TextLen))) then
          exit;
        W.AddShorter(HTML_ESCAPED[esc[Text^]]);
        inc(Text);
        beg := Text;
      until (Text^ = #0) or
            ((TextLen <> 0) and
             (PtrUInt(Text) >= PtrUInt(TextLen)));
    end
    else
    begin
      if TextLen <= 0 then
        TextLen := StrLen(Text);
      W.AddNoJsonEscape(Text, TextLen); // hfNone
    end;
end;

procedure AddHtmlEscapeUtf8(W: TTextWriter; const Text: RawUtf8;
  Fmt: TTextWriterHtmlFormat);
var
  p: PUtf8Char;
begin
  p := pointer(Text);
  if p <> nil then
    if Fmt <> hfNone then
      __AddHtmlEscape(W, p, {TextLen=}0, Fmt) // faster with no TextLen
    else
      W.AddNoJsonEscapeBig(p, PStrLen(p - _STRLEN)^) // seldom called
end;

procedure AddHtmlUnescape(W: TTextWriter; p, amp: PUtf8Char; plen: PtrUInt);
var
  l: PtrUInt;
  c: Ucs4CodePoint;
begin
  repeat
    if amp = nil then
    begin
      amp := PosChar(p, plen, '&'); // use fast SSE2 asm on x86_64
      if amp = nil then
      begin
        W.AddNoJsonEscape(p, plen); // no more content to escape
        exit;
      end;
    end;
    l := amp - p;
    if l <> 0 then
    begin
      W.AddNoJsonEscape(p, l);
      dec(plen, l);
      if plen = 0 then
        exit;
      p := amp;
    end;
    amp := nil; // call PosChar() on next iteration
    inc(p); // ignore '&'
    dec(plen);
    l := 0;
    if (plen <> 0) and
       (p^ = '#') then // numeric character reference, e.g. &#233; or &#xE9;
      inc(l);
    while (l < plen) and
          (tcWord in TEXT_CHARS[p[l]]) do // 0..9 A..Z a..z
      inc(l);
    if p[l] = ';' then
      if p^ = '#' then
      begin
        c := NumCharToUcs4(p, l);
        if c <> 0 then
        begin
          W.AddUcs4(c);
          inc(l); // consume ending ;
          inc(p, l);
          dec(plen, l);
          continue;
        end;
      end
      else
      begin
        c := EntityToUcs4(p, l); // &lt; -> ord('<')
        if c <> 0 then
        begin
          if c = $00a0 then             // &nbsp;
            c := ord(' ');
          if c <= $7f then              // &amp;
            W.Add(AnsiChar(c))
          else if c = $2026 then
            W.AddShort4(DOT_24, 3)      // &hellip;
          else
            W.AddWideChar(WideChar(c)); // &Eacute; or any code point
          inc(l); // consume ending ;
          inc(p, l);
          dec(plen, l);
          continue;
        end;
      end;
    W.AddDirect('&');
  until plen = 0;
end;

function NeedsHtmlEscape(Text: PUtf8Char; Fmt: TTextWriterHtmlFormat): boolean;
var
  esc: PAnsiCharToByte;
begin
  if (Text <> nil) and
     (Fmt <> hfNone) then
  begin
    result := true;
    esc := @HTML_ESC[Fmt];
    while true do
      if esc[Text^] = 0 then
        inc(Text) // fast process of unescaped plain text
      else if Text^ = #0 then
        break     // no escape needed
      else
        exit;     // needs XML escape
  end;
  result := false;
end;

function HtmlEscape(const text: RawUtf8; fmt: TTextWriterHtmlFormat): RawUtf8;
var
  temp: TTextWriterStackBuffer;
  W: TTextWriter;
begin
  if NeedsHtmlEscape(pointer(text), fmt) then
  begin
    W := TTextWriter.CreateOwnedStream(temp);
    try
      __AddHtmlEscape(W, pointer(text), {TextLen=}0, fmt);
      W.SetText(result);
    finally
      W.Free;
    end;
  end
  else
    result := text;
end;

function HtmlEscapeShort(const text: RawUtf8; fmt: TTextWriterHtmlFormat): ShortString;
begin
  HtmlEscapeShortVar(text, result, fmt);
end;

procedure HtmlEscapeShortVar(const text: RawUtf8; var short: ShortString;
  fmt: TTextWriterHtmlFormat);
var
  temp: TLocalWriter;
begin
  if NeedsHtmlEscape(pointer(text), fmt) then
  begin
    __AddHtmlEscape(temp.Init(short), pointer(text), {TextLen=}0, fmt);
    temp.Done;
  end
  else
    Ansi7StringToShortString(text, short);
end;

function HtmlEscapeString(const text: string; fmt: TTextWriterHtmlFormat): RawUtf8;
begin
  HtmlEscapeString(text, result, fmt);
end;

procedure HtmlEscapeString(const text: string; var result: RawUtf8;
  fmt: TTextWriterHtmlFormat);
var
  temp: TTextWriterStackBuffer;
  W: TTextWriter;
begin
  {$ifdef UNICODE}
  if fmt = hfNone then
  begin
    StringToUtf8(text, result);
    exit;
  end;
  {$else}
  if not NeedsHtmlEscape(pointer(text), fmt) then // work for any AnsiString
  begin
    if IsAnsiCompatible(text) then
      result := text
    else
      StringToUtf8(text, result);
    exit;
  end;
  {$endif UNICODE}
  W := TTextWriter.CreateOwnedStream(temp);
  try
    W.AddHtmlEscapeString(text, fmt);
    W.SetText(result);
  finally
    W.Free;
  end;
end;

const // rough but efficient storage of all &xxx; entities for fast SSE2 search
  HTML_UNESCAPE: array[1 .. 100] of array[0 .. 3] of AnsiChar = (
    'amp',  'quot', 'rsqu', {4=}'ndas', {5=}'trad', {6=}'hell',
    'nbsp', 'iexc', 'cent', 'poun', 'curr', 'yen',  'brvb', 'sect', 'uml',
    'copy', 'ordf', 'laqu', 'not',  'shy',  'reg',  'macr', 'deg',  'plus',
    'sup2', 'sup3', 'acut', 'micr', 'para', 'midd', 'cedi', 'sup1', 'ordm',
    'raqu',  {35=}'frac',   'ique', 'Agra', 'Aacu', 'Acir', 'Atil',
    'Auml', 'Arin', 'AEli', 'Cced', 'Egra', 'Eacu', 'Ecir', 'Euml', 'Igra',
    'Iacu', 'Icir', 'Iuml', 'ETH',  'Ntil', 'Ogra', 'Oacu', 'Ocir', 'Otil',
    'Ouml', 'time', 'Osla', 'Ugra', 'Uacu', 'Ucir', 'Uuml', 'Yacu', 'THOR',
    'szli', 'agra', 'aacu', 'acir', 'atil', 'auml', 'arin', 'aeli', 'cced',
    'egra', 'eacu', 'ecir', 'euml', 'igra', 'iacu', 'icir', 'iuml', 'eth',
    'ntil', 'ogra', 'oacu', 'ocir', 'otil', 'ouml', 'divi', 'osla', 'ugra',
    'uacu', 'ucir', 'uuml', 'yacu', 'thor', 'yuml');
  HTML_UNESCAPED: array[1 .. 6] of word = (
    ord('&'), ord('"'), ord(''''), ord('-'), 153, $2026);

function EntityToUcs4(entity: PUtf8Char; len: byte): Ucs4CodePoint;
var
  by4: cardinal;
  ndx: PtrInt;
begin
  result := 0;
  case len of
    2:
      begin
        case cardinal(PWord(entity)^) of
          ord('l') + ord('t') shl 8:
            result := ord('<');
          ord('g') + ord('t') shl 8:
            result := ord('>');
        end;
        exit;
      end;
    3:
      by4 := PCardinal(entity)^ and $ffffff;
    4 .. 6:
      by4 := PCardinal(entity)^;
  else
    exit;
  end;
  ndx := IntegerScanIndex(@HTML_UNESCAPE, length(HTML_UNESCAPE), by4) + 1;
  if ndx >= 35 then // adjust 'frac' as frac14', 'frac12' or 'frac34'
    if ndx > 35 then
      inc(ndx, 2)
    else
      case cardinal(PWord(entity + 4)^) of
        ord('1') + ord('4') shl 8:
          ;
        ord('1') + ord('2') shl 8:
          inc(ndx);
        ord('3') + ord('4') shl 8:
          inc(ndx, 2);
      else
        exit;
      end;
  if ndx <> 0 then
    if ndx <= high(HTML_UNESCAPED) then
      ndx := HTML_UNESCAPED[ndx] // non linear entities
     else
       inc(ndx, $00a0 - 7); // &nbsp; = U+00A0, &iexcl; = U+00A1, ...
  result := ndx;
end;

function NumCharToUcs4(entity: PUtf8Char; len: PtrUInt): Ucs4CodePoint;
var
  c, v: Ucs4CodePoint;
begin
  result := 0; // 0 = invalid
  inc(entity); // ignore leading '#'
  dec(len);
  if len = 0 then
    exit;
  c := 0;
  if entity^ in ['x', 'X'] then // '#xhexa'
  begin
    inc(entity); // skip x/X char
    dec(len);
    if len = 0 then
      exit;
    repeat
      v := ConvertHexToBin[entity^];
      if v > 15 then
        exit;
      c := c shl 4 + v;
      if c > UNICODE_MAX then
        exit;
      inc(entity);
      dec(len);
    until len = 0;
  end
  else
    repeat
      v := ord(entity^) - ord('0'); // '#integer'
      if v > 9 then
        exit;
      c := c * 10 + v;
      if c > UNICODE_MAX then
        exit;
      inc(entity);
      dec(len);
    until len = 0;
  if (c < UTF16_HISURROGATE_MIN) or // reject UTF-16 surrogates or out of range
     (c > UTF16_LOSURROGATE_MAX) then
    result := c;
end;

function HtmlUnescape(const text: RawUtf8): RawUtf8;
var
  W: TTextWriter;
  amp: PUtf8CHar;
  temp: TTextWriterStackBuffer;
begin
  amp := PosCharU(text, '&'); // use fast SSE2 asm on x86_64
  if amp = nil then
  begin
    result := text; // nothing to change
    exit;
  end;
  W := TTextWriter.CreateOwnedStream(temp);
  try
    AddHtmlUnescape(W, pointer(text), amp, length(text));
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function HtmlToText(const text: RawUtf8): RawUtf8;
var
  W: TTextWriter;
  tag: PUtf8CHar;
  temp: TTextWriterStackBuffer;
begin
  tag := PosCharU(text, '<'); // use fast SSE2 asm on x86_64
  if tag = nil then
  begin
    result := HtmlUnescape(text); // no tag, but there may be some &entity;
    exit;
  end;
  W := TTextWriter.CreateOwnedStream(temp);
  try
    AddHtmlAsText(W, pointer(text), tag, length(text));
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function HtmlTagNeedsCRLF(tag: PUtf8Char): boolean;
var
  taglen: PtrUInt;
begin
  result := false;
  if tag^ = '/' then
    inc(tag); // identify </p> just like <p>
  taglen := 0;
  if tag[taglen] in ['a'..'z', 'A'..'Z'] then
    repeat
      inc(taglen);
    until (taglen > 3) or
          not (tag[taglen] in ['a'..'z', 'A'..'Z', '1'..'9']);
  case taglen of
    1:
      result := tag^ in ['p', 'P'];
    2:
      case cardinal(PWord(tag)^) and $dfdf of
        ord('B') + ord('R') shl 8,
        ord('L') + ord('I') shl 8,
        ord('H') + (ord('1') and $df) shl 8,
        ord('H') + (ord('2') and $df) shl 8,
        ord('H') + (ord('3') and $df) shl 8,
        ord('H') + (ord('4') and $df) shl 8,
        ord('H') + (ord('5') and $df) shl 8,
        ord('H') + (ord('6') and $df) shl 8:
          result := true;
      end;
    3:
      result := PCardinal(tag)^ and $00dfdfdf =
                  ord('D') + ord('I') shl 8 + ord('V') shl 16;
  end;
end;

procedure AddHtmlAsText(W: TTextWriter; p, tag: PUtf8Char; plen: PtrUInt);
var
  l: PtrInt;
begin
  repeat
    if tag = nil then
    begin
      tag := PosChar(p, plen, '<'); // use fast SSE2 asm on x86_64
      if tag = nil then
      begin
        AddHtmlUnescape(W, p, nil, plen);
        exit;
      end;
    end;
    l := tag - p;
    if l <> 0 then
    begin
      AddHtmlUnescape(W, p, nil, l);
      dec(plen, l);
      if plen = 0 then
        exit;
      p := tag;
    end;
    inc(p); // ignore '<'
    dec(plen);
    tag := PosChar(p, plen, '>');
    if tag = nil then
      W.Add('<') // not a real tag
    else
    begin
      if HtmlTagNeedsCRLF(p) then
        if W.LastChar >= ' ' then // <p> <h1> append once a line feed
          W.AddDirect(#13, #10);
      l := tag - p + 1;
      inc(p, l);
      dec(plen, l);
    end;
    tag := nil; // call PosChar() on next iteration
  until plen = 0;
end;


{ ************* XML Processing with Escape/Unescape and TXmlParser }

var
  XML_ESC: TAnsiCharToByte;
const
  XML_ESCAPED: array[1..9] of TShort7 = (
    '&#x09;', '&#x0a;', '&#x0d;', '&lt;', '&gt;', '&amp;', '&quot;', '&apos;', '');

procedure AddXmlEscape(W: TTextWriter; Text: PUtf8Char);
var
  beg: PUtf8Char;
  esc: PAnsiCharToByte;
begin
  if (W = nil) or
     (Text = nil) or
     (Text^ = #0) then
    exit;
  esc := @XML_ESC;
  repeat
    beg := Text;
    while esc[Text^] = 0 do
      inc(Text);
    W.AddNoJsonEscape(beg, Text - beg);
    if Text^ = #0 then
      exit;
    W.AddShorter(XML_ESCAPED[esc[Text^]]);
    inc(Text);
  until Text^ = #0;
end;

const
  JSONTOXML_MAXDEPTH = 501; // as TJsonParser.Stack[0..500]

function AddJsonToXml(W: TTextWriter; Json, ArrayName, EndOfObject: PUtf8Char;
  Options: TJsonToXmlOptions; Pending: PBoolean; Depth: integer): PUtf8Char;
var
  Name: PUtf8Char;
  n, c: cardinal;
  pend, sub: boolean; // pend is our own Pending^ state, sub the nested level
  info: TGetJsonField;

  procedure ClosePending; {$ifdef FPC} inline; {$endif}
  begin // our caller did write '<name' but not its ending '>' yet
    if not pend then
      exit;
    W.AddDirect('>');
    pend := false; // notify our caller that some content was written
  end;

begin
  result := nil;
  if Json = nil then
    exit;
  inc(Depth); // for nested AddJsonToXml() calls
  pend := (Pending <> nil) and
          Pending^;
  Json := GotoNextNotSpace(Json);
  if Json^ = '/' then
    Json := GotoEndOfSlashComment(Json);
  case Json^ of
  '[':
    begin
      if Depth > JSONTOXML_MAXDEPTH then
        exit; // too many open containers (a scalar at this depth is fine)
      ClosePending;
      Json := IgnoreAndGotoNextNotSpace(Json);
      if Json^ = ']' then
        Json := GotoNextNotSpace(Json + 1)
      else
      begin
        n := 0;
        repeat
          W.Add('<');
          if ArrayName = nil then
            W.AddU(n)
          else
            AddXmlEscape(W, ArrayName);
          // no '>' here: the item may start with some '@name' attributes
          sub := true;
          Json := AddJsonToXml(W, Json, nil, @info.EndOfObject, Options, @sub, Depth);
          if Json = nil then
            exit;
          if sub then
            W.AddDirect('/', '>') // no content at all: jxoSelfClosed short form
          else
          begin
            W.AddDirect('<', '/');
            if ArrayName = nil then
              W.AddU(n)
            else
              AddXmlEscape(W, ArrayName);
            W.AddDirect('>');
          end;
          inc(n);
        until info.EndOfObject = ']';
      end;
    end;
  '{':
    begin
      if Depth > JSONTOXML_MAXDEPTH then
        exit; // too many open containers (a scalar at this depth is fine)
      Json := IgnoreAndGotoNextNotSpace(Json);
      if Json^ = '}' then
        Json := GotoNextNotSpace(Json + 1)
      else
        repeat
          Name := GetJsonPropName(Json);
          if Name = nil then // invalid JSON input
            exit;
          Json := GotoNextNotSpace(Json);
          if (Name^ = '@') and
             (jxoAttribute in Options) then
          begin
            if pend and
               (Name[1] <> #0) and
               not (Json^ in ['{', '[']) then
            begin // '@name':value -> name="value" within the pending start tag
              W.AddDirect(' ');
              AddXmlEscape(W, Name + 1); // trim the '@' prefix
              W.AddDirect('=', '"');
              // AddXmlEscape() below escapes " as &quot; as expected
              Json := AddJsonToXml(W, Json, nil, @info.EndOfObject, Options, nil, Depth);
              if Json = nil then
                exit;
              W.AddDirect('"');
            end
            else // after some content, or not a scalar: no valid attribute
            begin
              Json := GotoNextJsonItem(Json, info.EndOfObject); // just ignore
              if Json = nil then
                exit;
            end;
          end
          else if (Name^ = '#') and
                  (jxoText in Options) and
                  (PCardinal(Name + 1)^ = TEXT32) and
                  (Name[5] = #0) then
          begin // '#text':value -> value as the element text content
            if Json^ in ['{', '['] then
              ClosePending; // not a scalar: no short form for this element
            sub := pend;
            Json := AddJsonToXml(W, Json, nil, @info.EndOfObject, Options, @sub, Depth);
            if Json = nil then
              exit;
            if pend and
               not sub then
            begin // the nested level did write our pending '>' - a void
              pend := false; // '#text' would have left the start tag pending
              Pending^ := false;
            end;
          end
          else
          begin
            ClosePending;
            if Json^ = '[' then // arrays are written as list of items, without root
            begin
              Json := AddJsonToXml(W, Json, Name, @info.EndOfObject, Options, nil, Depth);
              if Json = nil then
                exit;
            end
            else
            begin
              W.Add('<');
              AddXmlEscape(W, Name);
              // no '>' here: the value may start with some '@name' attributes
              sub := true;
              Json := AddJsonToXml(W, Json, nil, @info.EndOfObject, Options, @sub, Depth);
              if Json = nil then
                exit;
              if sub then
                W.AddDirect('/', '>') // no content: jxoSelfClosed short form
              else
              begin
                W.AddDirect('<', '/');
                AddXmlEscape(W, Name);
                W.AddDirect('>');
              end;
            end;
          end;
        until info.EndOfObject = '}';
      if not (jxoSelfClosed in Options) then
        ClosePending; // e.g. '{}' or an object made of attributes only
    end;
  else
    begin // unescape the JSON content and write as UTF-8 escaped XML
      info.Json := Json;
      info.GetJsonField;
      if (info.Value <> nil) and    // null or "" would store a void entry
         (info.Value^ <> #0) then
      begin
        ClosePending;
        c := PCardinal(info.Value)^ and $ffffff;
        if (c = JSON_BASE64_MAGIC_C) or
           (c = JSON_SQLDATE_MAGIC_C) then
          inc(info.Value, 3); // ignore the Magic codepoint encoded as UTF-8
        AddXmlEscape(W, info.Value);
      end
      else if not (jxoSelfClosed in Options) then
        ClosePending;
      if EndOfObject <> nil then
        EndOfObject^ := info.EndOfObject;
      if Pending <> nil then
        Pending^ := pend;
      result := info.Json;
      exit;
    end;
  end;
  if Json <> nil then
  begin
    Json := GotoNextNotSpace(Json);
    if EndOfObject <> nil then
      EndOfObject^ := Json^;
    if Json^ <> #0 then
      Json := IgnoreAndGotoNextNotSpace(Json);
  end;
  if Pending <> nil then
    Pending^ := pend;
  result := Json;
end;

function XmlEscape(const text: RawUtf8): RawUtf8;
var
  temp: TTextWriterStackBuffer;
  W: TTextWriter;
begin
  if NeedsXmlEscape(pointer(text)) then
  begin
    W := TTextWriter.CreateOwnedStream(temp);
    try
      AddXmlEscape(W, pointer(text));
      W.SetText(result);
    finally
      W.Free;
    end;
  end
  else
    result := text;
end;

function NeedsXmlEscape(text: PUtf8Char): boolean;
var
  esc: PAnsiCharToByte;
begin
  result := true;
  esc := @XML_ESC;
  if Text <> nil then
    while true do
      if esc[Text^] = 0 then
        inc(Text) // fast process of unescaped plain text
      else if Text^ = #0 then
        break     // no escape needed
      else
        exit;     // needs XML escape
  result := false;
end;

procedure AddXmlNameSpaceEnd(W: TTextWriter; const NameSpace: RawUtf8);
var
  i, j, namespaceLen: PtrInt;
begin // append e.g. '</contents>' for '<contents xmlns="...">'
  namespaceLen := length(NameSpace);
  for i := 1 to namespaceLen do
    if NameSpace[i] = '<' then
    begin
      for j := i + 1 to namespaceLen do
        if NameSpace[j] in [' ', '>'] then
        begin
          W.AddDirect('<', '/');
          W.AddStringCopy(NameSpace, i + 1, j - i - 1);
          W.AddDirect('>');
          break;
        end;
      break;
    end;
end;

procedure JsonBufferToXml(P: PUtf8Char; const Header, NameSpace: RawUtf8;
  out result: RawUtf8; Options: TJsonToXmlOptions);
var
  W: TTextWriter;
  temp: TTextWriterStackBuffer;
begin
  if P = nil then
    result := Header
  else
  begin
    W := TTextWriter.CreateOwnedStream(temp);
    try
      W.AddString(Header);
      W.AddString(NameSpace);
      if AddJsonToXml(W, P, nil, nil, Options, nil, 0) = nil then
      begin
        result := ''; // don't return partially generated XML
        exit;
      end;
      AddXmlNameSpaceEnd(W, NameSpace);
      W.SetText(result);
    finally
      W.Free;
    end;
  end;
end;

function JsonToXml(const Json, Header, NameSpace: RawUtf8;
  Options: TJsonToXmlOptions): RawUtf8;
var
  tmp: TSynTempBuffer;
begin
  tmp.Init(Json);
  try
    JsonBufferToXml(tmp.buf, Header, NameSpace, result, Options);
  finally
    tmp.Done;
  end;
end;

procedure AddAttributesToXmlNode(W: TTextWriter; n: PRawUtf8; v: PVariant; c: integer);
var
  tmp: TTempUtf8;
begin
  // first pass: the '@name' fields are attributes of this start tag - and
  // since we have the whole object at hand, they may appear anywhere in it
  while c > 0 do
  begin
    if (PPUtf8Char(n)^ <> nil) and
       (PPUtf8Char(n)^^ = '@') and
       (TVarData(v^).VType <> DocVariantVType) then
    begin // attribute values are text only
      W.AddDirect(' ');
      AddXmlEscape(W, PUtf8Char(pointer(n^)) + 1); // trim the '@' prefix
      W.AddDirect('=', '"');
      // AddXmlEscape() below escapes " as &quot; as expected
      VariantToTempUtf8(v^, tmp, [vfNullAsVoid]);
      AddXmlEscape(W, tmp.Text);
      TempUtf8Done(tmp);
      W.AddDirect('"');
    end;
    inc(n);
    inc(v);
    dec(c);
  end;
end;

function AddVariantToXmlText(W: TTextWriter; const Value: variant;
  var Pending: boolean): boolean;
  {$ifdef HASINLINE} inline; {$endif}
var
  tmp: TTempUtf8;
begin // retrieve the text content - false if this value has none at all
  VariantToTempUtf8(Value, tmp, [vfNullAsVoid]);
  result := tmp.Len <> 0;
  if not result then
    exit;
  if Pending then
    W.AddDirect('>');
  Pending := false;
  AddXmlEscape(W, tmp.Text);
  TempUtf8Done(tmp);
end;

procedure AddVariantToXmlNode(W: TTextWriter; n: PRawUtf8; v: PVariant;
  c: integer; o: TJsonToXmlOptions; var Pending: boolean); forward;

procedure AddVariantToXmlValue(W: TTextWriter; const Name: RawUtf8;
  const Value: variant; Options: TJsonToXmlOptions);
var
  i: PtrInt;
  d: PDocVariantData;
  pend: boolean;
begin
  d := _Safe(Value);
  if d^.IsArray then
  begin // arrays are written as a list of items, without any root
    for i := 0 to d^.Count - 1 do
      AddVariantToXmlValue(W, Name, d^.Values[i], Options);
    exit; // a void array writes no element at all, as AddJsonToXml() does
  end;
  W.Add('<');
  AddXmlEscape(W, pointer(Name));
  // no '>' here: the element may have some attributes, or no content at all
  pend := true;
  if d^.IsObject then
  begin // a document is never written as text, even if it is void
    if (d^.Count <> 0) and
       (jxoAttribute in Options) then
      AddAttributesToXmlNode(W, pointer(d^.Names), pointer(d^.Values), d^.Count);
    if not (jxoSelfClosed in Options) then
    begin
      W.AddDirect('>');
      pend := false;
    end;
    if d^.Count <> 0 then // AddVariantToXmlNode() expects some field
      AddVariantToXmlNode(W, pointer(d^.Names), pointer(d^.Values), d^.Count,
        Options, pend);
  end
  else if not AddVariantToXmlText(W, Value, pend) then
    if not (jxoSelfClosed in Options) then
    begin
      W.AddDirect('>');
      pend := false;
    end;
  if pend then
  begin // no content at all: jxoSelfClosed short form
    W.AddDirect('/', '>');
    exit;
  end;
  W.AddDirect('<', '/');
  AddXmlEscape(W, pointer(Name));
  W.AddDirect('>');
end;

procedure AddVariantToXmlNode(W: TTextWriter; n: PRawUtf8; v: PVariant;
  c: integer; o: TJsonToXmlOptions; var Pending: boolean);
begin
  // append non-attributes fields and the text content - caller checked c > 0
  repeat
    if not (jxoAttribute in o) or // ensure has not been written above
       (PPUtf8Char(n)^ = nil) or
       (PPUtf8Char(n)^^ <> '@') then // not representable as an attribute
      if (jxoText in o) and
         (n^ = '#text') then // a void '#text' leaves the start tag pending
        AddVariantToXmlText(W, v^, Pending)
      else
      begin
        if Pending then  // a sub-element is content: the start tag ends here
          W.AddDirect('>');
        Pending := false; // notify our caller that some content was written
        AddVariantToXmlValue(W, n^, v^, o);
      end;
    inc(n);
    inc(v);
    dec(c);
  until c = 0;
end;

procedure AddVariantToXml(W: TTextWriter; const Doc: variant;
  Options: TJsonToXmlOptions);
var
  i: PtrINt;
  d: PDocVariantData;
  pend: boolean;
begin
  d := _Safe(Doc);
  if d^.Count > 0 then
    if d^.IsArray then
      for i := 0 to d^.Count - 1 do // no name: use the index, as AddJsonToXml()
        AddVariantToXmlValue(W, UInt32ToUtf8(i), d^.Values[i], Options)
    else
    begin
      pend := false; // no pending start tag at this level
      AddVariantToXmlNode(W, pointer(d^.Names), pointer(d^.Values), d^.Count,
        Options, pend);
    end;
end;

function VariantToXml(const Doc: variant; const Header, NameSpace: RawUtf8;
  Options: TJsonToXmlOptions): RawUtf8;
var
  W: TTextWriter;
  temp: TTextWriterStackBuffer;
begin
  W := TTextWriter.CreateOwnedStream(temp);
  try
    W.AddString(Header);
    W.AddString(NameSpace);
    AddVariantToXml(W, Doc, Options);
    AddXmlNameSpaceEnd(W, NameSpace);
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function AddXmlUnescape(W: TTextWriter; p, amp: PUtf8Char; plen: PtrUInt): boolean;
var
  l: PtrUInt;
  c: Ucs4CodePoint;
begin
  repeat
    if amp = nil then
    begin
      amp := PosChar(p, plen, '&');
      if amp = nil then
      begin
        W.AddNoJsonEscape(p, plen); // no more entity to decode
        break;
      end;
    end;
    l := amp - p;
    if l <> 0 then
    begin
      W.AddNoJsonEscape(p, l);
      dec(plen, l);
      p := amp;
    end;
    amp := nil; // call PosChar() on next iteration
    inc(p);     // ignore '&'
    dec(plen);
    // scan up to ';' (references are short - cap the search)
    l := 0;
    while (l < plen) and
          (p[l] <> ';') do
      inc(l);   // don't call PosChar() for a few char
    c := 0;
    if (l < plen) and
       (l < 12) and
       (p[l] = ';') then
      // cascaded case of the five predefined entities + numeric references
      case p^ of
        '#':
          c := NumCharToUcs4(p, l);
        'l':
          if (l = 2) and
             (p[1] = 't') then
            c := ord('<');
        'g':
          if (l = 2) and
             (p[1] = 't') then
            c := ord('>');
        'a':
          if (l = 3) and
             (PCardinal(p)^ and $00ffffff =
              ord('a') + ord('m') shl 8 + ord('p') shl 16) then
            c := ord('&')
          else if (l = 4) and
             (PCardinal(p)^ =
              ord('a') + ord('p') shl 8 + ord('o') shl 16 + ord('s') shl 24) then
            c := ord('''');
        'q':
          if (l = 4) and
             (PCardinal(p)^ =
              ord('q') + ord('u') shl 8 + ord('o') shl 16 + ord('t') shl 24) then
            c := ord('"');
      end;
    if c = 0 then
    begin
      result := false; // invalid entity
      exit;
    end;
    if c <= $7f then
      W.AddDirect(AnsiChar(c))
    else
      W.AddUcs4(c);
    inc(l); // consume ending ';'
    inc(p, l);
    dec(plen, l);
  until plen = 0;
  result := true;
end;

function XmlUnescape(Text: PUtf8Char; TextLen: PtrInt; var Dest: RawUtf8;
  amp: PUtf8Char): boolean;
var
  W: TTextWriter;
  tmp: TTextWriterStackBuffer;
begin
  if (amp = nil) and
     (TextLen > 0) then
    amp := PosChar(Text, TextLen, '&');
  if amp = nil then
  begin
    FastSetString(Dest, Text, TextLen); // direct allocation if no entity
    result := true;
    exit;
  end;
  W := TTextWriter.CreateOwnedStream(tmp);
  try
    result := AddXmlUnescape(W, Text, amp, TextLen);
    W.SetText(Dest);
  finally
    W.Free;
  end;
end;


{ TXmlParser }

procedure TXmlParser.RaiseException;
var
  tmp: TShort23;
begin
  if LastError = xpeNone then
    exit;
  tmp[0] := AnsiChar(MaxPtrInt(0, MinPtrInt(high(tmp), fAfter - fToken)));
  MoveFast(fToken^, tmp[1], ord(tmp[0])); // safe truncate to 23 chars
  EXmlException.RaiseUtf8('XML error at line %: % [%]',
    [LastErrorLine, XML_ERROR[LastError], tmp]);
end;

procedure TXmlParser.SetOrRaiseLastError;
var
  p: PUtf8Char;
begin // caller should have set LastError
  Kind := xtError;
  LastErrorLine := 1;
  p := fBegin;
  if p <> nil then
    repeat
      p := PosChar(p, fToken - p, #10);
      if p = nil then
        break;
      inc(LastErrorLine);
      inc(p);
    until false;
  if not (xpoNoException in Options) then
    RaiseException;
end;

procedure TXmlParser.SetOrRaiseError(reason: TXmlParserError);
begin
  LastError := reason;
  SetOrRaiseLastError;
end;

var
  XML_KIND: TAnsiCharToByte; // = 1 for #0..#32 " ' / < > = ?

function TXmlParser.ParseName(p, e: PUtf8Char): PUtf8Char;
begin
  Name.Text := p;
  if xpoStripNamespacePrefix in Options then
    while (p < e) and
          ({$ifdef FPCX86NOTPIC} XML_KIND {$else} fTab^ {$endif}[p^] = 0) do
    begin
      if p^ = ':' then
        Name.Text := p + 1;
      inc(p);
    end
  else
    while (p < e) and
          ({$ifdef FPCX86NOTPIC} XML_KIND {$else} fTab^ {$endif}[p^] = 0) do
      inc(p);
  Name.Len := p - Name.Text;
  while (p < e) and
        (p^ <= ' ') do
    inc(p);
  result := p;
end;

procedure TXmlParser.Init(Text: PUtf8Char; TextLen: PtrInt;
  ParserOptions: TXmlParserOptions);
begin
  {$ifdef CPU64}
  if TextLen shr 32 <> 0 then // we store 32-bit offsets in fStackPos[}
    EXmlException.RaiseUtf8('TXmlParser cannot parse % bytes', [TextLen]);
  {$endif CPU64}
  if (Text = nil) or
     (TextLen <= 0) then // normalize void input
  begin
    Text := nil;
    TextLen := 0;
  end;
  Kind := xtNotStarted;
  Depth := 0;
  Options := ParserOptions;
  LastError := xpeNone;
  LastErrorLine := 0;
  Name.Text := nil;
  Name.Len := 0;
  Value.Buffer := nil;
  Value.Len := 0;
  fBegin := Text;
  if (TextLen >= 3) and
     (PWord(Text)^ = BOM_UTF8 and $ffff) and       // no PCardinal 4-bytes read
     (PByteArray(Text)[2] = BOM_UTF8 shr 16) then  // on a 3-bytes-only buffer
  begin
    inc(Text, 3); // ignore any UTF-8 BOM
    dec(TextLen, 3);
  end;
  fCur := Text;
  fToken := Text;
  fAfter := Text + TextLen;
  {$ifndef FPCX86NOTPIC}
  fTab := @XML_KIND;
  {$endif FPCX86NOTPIC}
  fStackLen[0] := 0;               // no document element yet
  fStackLen[high(fStackLen)] := 0; // 8-bit Save/Restore count
  fStackPos[high(fStackPos)] := 0; // 32-bit ForEach() flags
end;

function TXmlParser.Init(const Text: RawUtf8; ParserOptions: TXmlParserOptions): PXmlParser;
begin
  Init(pointer(Text), length(Text), ParserOptions);
  result := @self;
end;

function TXmlParser.Rewind: PXmlParser;
begin
  if fCur <> fBegin then
  begin
    if Kind = xtEof then
      include(Options, xpoDontCheckEndTagName); // validate it once seems enough
    Init(fBegin, fAfter - fBegin, Options);
  end;
  result := @self;
end;

function TXmlParser.Position: PtrInt;
begin
  result := fToken - fBegin;
end;

procedure TXmlParser.Save;
var
  i: PtrInt;
  s: PQwordRec;
begin
  i := fStackLen[high(fStackLen)]; // unused slot for fSave[] count
  if i = high(fSave) then
    EXmlException.RaiseU('Too many TXmlParser.Save');
  s := @fSave[i];
  inc(i);
  fStackLen[high(fStackLen)] := i;
  s^.L := PCardinal(@Kind)^; // B[0]=Kind B[1]=Depth B[2]=fStackLen[0]
  s^.B[2] := fStackLen[0];   // preserve root/prolog state for DOCTYPE
  s^.H := fCur - fBegin;
end;

procedure TXmlParser.Restore;
var
  p: PUtf8Char;
  i: PtrInt;
  s: PQwordRec;
begin
  i := fStackLen[high(fStackLen)]; // fSave[] count
  if i = 0 then
    EXmlException.RaiseU('Missing TXmlParser.Save/Rewind');
  dec(i);
  fStackLen[high(fStackLen)] := i;
  s := @fSave[i];
  PWord(@Kind)^ := s^.L; // B[0]=Kind B[1]=Depth B[2]=fStackLen[0]
  fStackLen[0] := s^.B[2];
  p := fBegin + s^.H;
  if p <= fCur then
    fCur := p
  else
    EXmlException.RaiseU('TXmlParser.Restore: no forward possible');
end;

function TXmlParser.RestoreAndSkip: boolean;
var
  i: PtrInt;
  level: byte;
begin
  result := false;
  i := fStackLen[high(fStackLen)]; // fSave[] count
  if i = 0 then
    exit;
  dec(i);
  level := fSave[i].B[1]; // Skip logic from current back to the Saved level
  fStackLen[high(fStackLen)] := i;
  while Depth >= level do
    if ParseNext in [xtEof, xtError] then
      exit;
  result := true;
end;

function TXmlParser.ForEach(const ElementName: RawUtf8; LoopSlot: cardinal): boolean;
var
  flags: PBits32;
begin
  result := false;
  flags := @fStackPos[high(fStackPos)]; // unused 32-bit slot
  if LoopSlot in flags^ then
    if not RestoreAndSkip then
      exit;
  if Next(ElementName) then
  begin
    include(flags^, LoopSlot);
    Save;
    result := true;
  end
  else
    exclude(flags^, LoopSlot);
end;

function TXmlParser.ParseNext: TXmlToken;
var
  p, e: PUtf8Char;
begin
  Name.Text := nil;
  Name.Len := 0;
  Value.Buffer := nil;
  Value.Len := 0;
  p := fCur;
  e := fAfter;
  if Kind <> xtError then
  repeat
    if (Kind = xtElementStart) or
       (Kind = xtAttribute) then
    begin
      // within <name ... : expect attributes until '>' or '/>'
      while (p < e) and
            (p^ <= ' ') do
        inc(p);
      if p < e then
      begin
        fToken := p;
        case p^ of
          '>':
            begin
              inc(p);
              Kind := xtElementEnd;
              continue; // parse the following content
            end;
          '/':
            begin
              inc(p);
              if (p < e) and
                 (p^ = '>') then
                if Depth <> 0 then
                begin
                  inc(p);
                  dec(Depth);
                  Name.Text := fBegin + fStackPos[Depth];
                  Name.Len := fStackLen[Depth];
                  Kind := xtElementEnd;
                  break;
                end
              else
                LastError := xpeUnexpectedTagEnd
              else
                LastError := xpeSlashInTag;
            end;
        else
          begin
            // name="value" attribute pair
            p := ParseName(p, e);
            if Name.Len <> 0 then
              if (p < e) and
                 (p^ = '=') then
              begin
                repeat
                  inc(p);
                until (p = e) or
                      (p^ > ' ');
                if (p <> e) and
                   (p^ in ['"', '''']) then
                begin
                  inc(p);
                  Value.Buffer := p;
                  Value.Len := ByteScanIndex(pointer(p), e - p, ord(p[-1]));
                  if Value.Len >= 0 then
                  begin
                    inc(p, Value.Len + 1);
                    Kind := xtAttribute;
                    break;
                  end;
                  LastError := xpeEofInAttribute;
                end
                else
                  LastError := xpeMissingAttrQuote
              end
              else
                LastError := xpeMissingAttrValue
            else
              LastError := xpeInvalidAttrName;
          end;
        end;
      end
      else
        LastError := xpeEofInTag;
    end
    else if p < e then
      if p^ = '<' then
      begin
        fToken := p;
        inc(p);
        if p < e then
          case p^ of
            '/':
              begin
                // </name> end tag
                inc(p);
                if Depth <> 0 then
                begin
                  Name.Len := fStackLen[Depth - 1]; // retrieve once
                  if (e - p > Name.Len) and
                     CompareMemSmall(fBegin + fStackPos[Depth - 1], p, Name.Len) then
                  begin
                    // most end tags close the current element: no ParseName()
                    Name.Text := p;
                    inc(p, Name.Len);
                    while (p < e) and
                          (p^ <= ' ') do
                      inc(p);
                    if (p < e) and
                       (p^ = '>') then
                    begin
                      inc(p);
                      dec(Depth);
                      Kind := xtElementEnd;
                      break;
                    end;
                    p := Name.Text; // the regular path below will set LastError
                  end;
                end;
                p := ParseName(p, e);
                if Name.Len <> 0 then
                  if (p < e) and
                     (p^ = '>') then
                    if Depth <> 0 then
                    begin
                      inc(p);
                      dec(Depth);
                      if (fStackLen[Depth] = Name.Len) and
                         ((xpoDontCheckEndTagName in Options) or
                          CompareMemSmall(fBegin + fStackPos[Depth],
                            Name.Text, Name.Len)) then
                      begin
                        Kind := xtElementEnd;
                        break;
                      end;
                      LastError := xpeWrongEndTag;
                    end
                    else
                      LastError := xpeUnexpectedEndTag
                  else
                    LastError := xpeEofEndTag
                else
                  LastError := xpeVoidEndTag;
              end;
            '!':
              begin
                inc(p);
                if (e - p >= 2) and
                   (PWord(p)^ = ord('-') + ord('-') shl 8) then
                begin
                  // <!-- comment -->
                  inc(p, 2);
                  fCur := p;
                  while (e - p >= 3) and
                        ((p^ <> '-') or
                         (p[1] <> '-') or
                         (p[2] <> '>')) do
                    inc(p);
                  if e - p < 3 then
                  begin
                    SetOrRaiseError(xpeEofInComment);
                    break;
                  end;
                  if xpoKeepComments in Options then
                  begin
                    Value.Buffer := fCur;
                    Value.Len := p - fCur;
                    inc(p, 3);
                    Kind := xtComment;
                    break;
                  end;
                  inc(p, 3);
                  continue;
                end
                else if (e - p >= 7) and
                        (PCardinal(p)^ = ord('[') + ord('C') shl 8 +
                                         ord('D') shl 16 + ord('A') shl 24) and
                        (PCardinal(p + 3)^ = ord('A') + ord('T') shl 8 +
                                         ord('A') shl 16 + ord('[') shl 24) then
                begin
                  // <![CDATA[ ... ]]> verbatim section
                  inc(p, 7);
                  Value.Buffer := p;
                  dec(e, 3);
                  while (p <= e) and
                        ((p^ <> ']') or
                         (p[1] <> ']') or
                         (p[2] <> '>')) do
                    inc(p);
                  if p <= e  then
                  begin
                    Value.Len := p - Value.Buffer;
                    inc(p, 3);
                    Kind := xtCData;
                    break;
                  end;
                  LastError := xpeEofInCdata;
                end
                else if (e - p >= 7) and
                        (PCardinal(p)^ = ord('D') + ord('O') shl 8 +
                                         ord('C') shl 16 + ord('T') shl 24) and
                        (PCardinal(p + 3)^ = ord('T') + ord('Y') shl 8 +
                                         ord('P') shl 16 + ord('E') shl 24) then
                // <!DOCTYPE name ...> with no internal subset or nested markup
                begin
                  p := ParseDocType(p + 7);
                  if p <> nil then
                    continue;
                  LastError := xpeUnsupportedMarkup;
                end
                else
                  LastError := xpeUnsupportedMarkup;
              end;
            '?':
              begin
                // <?name ...?> processing instruction
                inc(p);
                p := ParseName(p, e);
                if Name.Len <> 0 then
                begin
                  fCur := p; // just after the name and its trailing blanks
                  dec(e, 2);
                  while (p <= e) and
                        ((p^ <> '?') or
                         (p[1] <> '>')) do
                    inc(p);
                  if p <= e then
                  begin
                    if not (xpoKeepPI in Options) then
                    begin
                      inc(e, 2);
                      inc(p, 2);
                      continue;
                    end;
                    Value.Buffer := fCur;
                    while (p > fCur) and
                          (p[-1] <= ' ') do
                      dec(p); // trim trailing blanks, but never before the value
                    Value.Len := p - Value.Buffer;
                    while p^ <= ' ' do
                      inc(p); // reach back the '?>' ending
                    inc(p, 2);
                    Kind := xtPI;
                    break;
                  end;
                  LastError := xpeEofInPi;
                end
                else
                  LastError := xpeVoidPiName;
              end;
          else // not </ <! <?
            begin
              // <name> element start
              p := ParseName(p, e);
              if Name.Len <> 0 then
                if Name.Len shr 8 = 0 then
                  if Depth < high(fStackPos) then
                  begin
                    fStackPos[Depth] := Name.Text - fBegin;
                    fStackLen[Depth] := Name.Len;
                    inc(Depth);
                    Kind := xtElementStart;
                    break;
                  end
                  else
                    LastError := xpeTooMuchNesting
                else
                  LastError := xpeTagNameTooLong
              else
                LastError := xpeVoidTagName;
            end;
          end
          else
            LastError := xpeEofToken;
      end
      else // p^ <> '<'
      begin
        // text content until the next markup
        fToken := p;
        if (p^ <= ' ') and
           not (xpoKeepWhiteSpace in Options) then
        begin
          while (p < e) and
                (p^ <= ' ') do
            inc(p);
          if (p = e) or
             (p^ = '<') then
            continue; // ignore any pure-whitespace text, also at the end
          p := fToken;
        end;
        Value.Buffer := p;
        Value.Len := ByteScanIndex(pointer(p), e - p, ord('<'));
        if Value.Len < 0 then
          Value.Len := e - p;
        inc(p, Value.Len);
        Kind := xtText;
        break;
      end
    else
    begin
      // end of input
      fToken := p;
      Kind := xtEof;
      if Depth = 0 then
        break;
      LastError := xpeEofElement;
    end;
    // if we reached here, LastError has been set to a particular item
    SetOrRaiseLastError;
    break;
  until false;
  fCur := p;
  result := Kind;
end;

function TXmlParser.ParseDocType(p: PUtf8Char): PUtf8Char;
var
  quote: AnsiChar;
begin
  result := nil; // caller will make LastError := xpeUnsupportedMarkup
  if (fStackLen[0] <> 0) or // accepted only as first element
     (xpoRejectDocType in Options) or
     (p >= fAfter) or
     (p^ > ' ') then // expects <!DOCTYPE name
    exit;
  repeat
    inc(p);
    if p = fAfter then
      exit;
  until p^ > ' ';
  if {$ifdef FPCX86NOTPIC} XML_KIND {$else} fTab^ {$endif}[p^] <> 0 then
    exit;
  repeat
    inc(p);
    if p = fAfter then
      exit;
  until {$ifdef FPCX86NOTPIC} XML_KIND {$else} fTab^ {$endif}[p^] <> 0;
  quote := #0;
  repeat // Scan up to the final '>' ignoring quotes
    if quote = #0 then
      case p^ of
        '"', '''':
          quote := p^;
        '[', ']', '<':
          exit; // internal subsets and nested DTD markup are not allowed
        '>':
          begin
            result := p + 1; // valid simple <!DOCTYPE name> node
            exit;
          end;
      end
    else if p^ = quote then
      quote := #0;
    inc(p);
  until p = fAfter;
end;

procedure TXmlParser.NameToUtf8(var result: RawUtf8);
begin
  FastSetString(result, Name.Text, Name.Len);
end;

function TXmlParser.ValueToUtf8(var Dest: RawUtf8): boolean;
begin
  FastAssignNew(Dest);
  result := ValueAppendToUtf8(Dest);
end;

function TXmlParser.ValueAppendToUtf8(var Dest: RawUtf8): boolean;
var
  amp: PUtf8Char;
  W: TTextWriter;
  tmp: TTextWriterStackBuffer;
begin
  if Kind in [xtCData, xtComment] then
    amp := nil
  else
    amp := PosChar(Value.Buffer, Value.Len, '&');
  if amp = nil then
  begin
    Append(Dest, Value.Buffer, Value.Len); // verbatim sections
    result := true;
    exit;
  end;
  W := TTextWriter.CreateOwnedStream(tmp, Dest); // append to result
  try
    result := AddXmlUnescape(W, Value.Buffer, amp, Value.Len);
    W.SetText(Dest);
  finally
    W.Free;
  end;
  if not result then // decoding error: raise EXmlException or set Kind=xtError
    SetOrRaiseError(xpeXmlUnescapeFailed);
end;

procedure TXmlParser.AttributeToDocVariant(Dest: PDocVariantData);
var
  v: PSynVarData;
  n: array[0.. 257] of AnsiChar; // local stack copy for Dest^ interning
begin
  n[0] := '@'; // note: Dest^ interning may append an ending #0 -> high>255
  MoveFast(Name.Text^, n[1], Name.Len); // we know Name.Len <= 255
  inc(Name.Len);
  n[Name.Len] := #0; // no copy needed in TRawUtf8InterningSlot.UniqueFromBuffer
  v := pointer(Dest^.NewItem(@n, Name.Len));
  v^.VType := varString;
  ValueAppendToUtf8(RawUtf8(v^.VAny));
end;

procedure TXmlParser.ToVariant(Dest: PDocVariantData);
var
  txt, v: pointer;
begin
  txt := nil; // = RawUtf8 pointer for no hidden try..finally
  while true do
    case ParseNext of
      xtEof,
      xtElementEnd:
        break;
      xtError:  // we forced xpoNoException mode for efficient txt process
        begin
          FastAssignNew(txt); // manual release of any pending txt
          exit;
        end;
      xtAttribute:
        AttributeToDocVariant(Dest);
      xtElementStart:
        begin
          v := Dest^.NewSibling(Name.Text, Name.Len);
          PCardinal(v)^ := PCardinal(Dest)^; // same VType + VOptions
          ToVariant(v);
        end;
      xtText,
      xtCData:
        ValueAppendToUtf8(RawUtf8(txt));
    end;
  if Dest^.Count <> 0 then
    if txt = nil then
      exit
    else
      Dest := pointer(Dest^.NewItem('#text'));
  if (xpoVariantGuessType in Options) and
     GetVariantFromNotStringJson(txt, PVarData(Dest)^,
       dvoAllowDoubleValue in Dest^.Options) then
  begin
    FastAssignNew(txt); // release any heap memory
    exit;
  end;
  PSynVarData(Dest)^.VType := varString;
  PSynVarData(Dest)^.VAny := txt;
end;

function TXmlParser.Skip: boolean;
var
  level: byte;
begin
  result := false;
  if Kind <> xtElementStart then
    exit;
  level := Depth;
  while true do
    case ParseNext of
      xtEof,
      xtError:
        exit;
      xtElementEnd:
        if Depth < level then
          break;
    end;
  result := true;
end;

function TXmlParser.Next(const ElementName: RawUtf8): boolean;
var
  p: PUtf8Char;
begin
  p := pointer(ElementName);
  result := (p <> nil) and
            Next(p, PStrLen(p - _STRLEN)^);
end;

function TXmlParser.Next(ElementName: PUtf8Char; ElementLen: PtrInt): boolean;
var
  level: byte;
begin
  result := false;
  if ElementLen <= 0 then
    exit;
  level := Depth;
  while true do
    case ParseNext of
      xtEof,
      xtError:
        exit;  // abort searching
      xtElementStart:
        if (Name.Len = ElementLen) and
           (Depth = level + 1) and
           CompareMemSmall(ElementName, Name.Text, ElementLen) then // inlined
          break; // found the right name
      xtElementEnd:
        if Depth < level then
          exit;  // reached end of this level
    end;
  result := true;
end;

function TXmlParser.FindAny(ElementName: PUtf8Char; ElementLen: PtrInt): boolean;
begin
  result := false;
  if ElementLen <= 0 then
    exit;
  while true do
    case ParseNext of
      xtEof,
      xtError:
        exit;
      xtElementStart:
        if (Name.Len = ElementLen) and
           CompareMemSmall(ElementName, Name.Text, ElementLen) then // inlined
          break;
    end;
  result := true;
end;

function TXmlParser.Find(Path: PUtf8Char; Sep: AnsiChar): boolean;
var
  l: PtrInt;
begin
  result := false;
  if Path = nil then
    exit;
  result := true;
  if Path^ = Sep then
    if Path[1] = Sep then
    begin
      inc(Path, 2); // find <book> anywhere from '//book' input Path
      l := StrLen(Path);
      if PosChar(Path, l, Sep) = nil then // no '//book/title' support
        if FindAny(Path, l) then
          exit;
      result := false;
      exit;
    end
    else
    begin
      Rewind; // '/root/catalog'
      inc(Path);
    end;
  repeat // search relative 'root/catalog'
    l := PosChar0(Path, Sep) - Path; // use fast SSE2 asm on x86_64
    if not Next(Path, l) then
      break;
    inc(Path, l);
    if Path^ = #0 then
      exit; // reached the end of suplied Path
    inc(Path);
  until false;
  result := false;
end;

function TXmlParser.Consume(var Doc: TDocVariantData;
  DocOptions: TDocVariantOptions): boolean;
var
  tmp: TSynVarData;
begin
  TSynVarData(Doc).VType := _VType(DocOptions, dvObject); // fast Init()
  Doc.Void; // as required by ToDocVariant and to allow several Consume() calls
  result := false;
  if Kind <> xtElementStart then
    exit;
  ToVariant(@Doc); // recursively fill Doc with the nested content
  if Doc.VarType = varString then
  begin
    tmp := TSynVarData(Doc);
    Doc.Init(DocOptions);                // this method should set a TDocVariant
    Doc.AddValue('#text', variant(tmp)); // return {"#text":".."}
    FastAssignNew(tmp.VAny);             // manual tmp memory management
  end;
  result := Kind in [xtEof, xtElementEnd];
end;

function TXmlParser.ConsumeText(var Dest: RawUtf8): boolean;
begin
  FastAssignNew(Dest);
  result := false;
  while true do
    case ParseNext of
      xtEof,
      xtError:
        exit;
      xtElementStart:
        Skip;
      xtElementEnd:
        break;
      xtText,
      xtCData:
        ValueAppendToUtf8(Dest);
    end;
  result := true;
end;

function TXmlParser.Consume(const ElementName: RawUtf8; var Doc: TDocVariantData;
   DocOptions: TDocVariantOptions): boolean;
begin
  result := Find(pointer(ElementName)) and
            Consume(Doc, DocOptions);
end;

function TXmlParser.GetU(Path: PUtf8Char; var V: RawUtf8): boolean;
var
  keeppos: boolean;
begin
  result := false;
  if Path = nil then
    exit;
  keeppos := (Path[0] <> '/') or
             (Path[1] = '/');
  if keeppos then
    Save;
  result := Find(Path) and
            ConsumeText(V);
  if keeppos then
    Restore;
end;

function TXmlParser.GetI(Path: PUtf8Char; var V: Int64): boolean;
var
  u: RawUtf8;
begin
  result := GetU(Path, u) and
            ToInt64(u, V);
end;


function ConvertToVariant(var x: TXmlParser; const Xml: RawUtf8; var Doc: variant;
  ParseOptions: TXmlParserOptions; DocOptions: TDocVariantOptions): TXmlParserError;
begin
  x.Init(pointer(Xml), length(Xml), ParseOptions + [xpoNoException]);
  ZeroClear(@Doc); // as required by ToDocVariant
  PCardinal(@Doc)^ := _VType(DocOptions, dvObject); // fast Init() of root
  x.ToVariant(@Doc);
  result := x.LastError;
end;

procedure XmlToVariant(const Xml: RawUtf8; var Doc: variant;
  ParseOptions: TXmlParserOptions; Options: TDocVariantOptions);
var
  x: TXmlParser;
begin
  if ConvertToVariant(x, Xml, Doc, ParseOptions, Options) <> xpeNone then
    x.RaiseException;
end;

function TryXmlToVariant(const Xml: RawUtf8; var Doc: variant;
  ParseOptions: TXmlParserOptions; Options: TDocVariantOptions): TXmlParserError;
var
  x: TXmlParser;
begin
  result := ConvertToVariant(x, Xml, Doc, ParseOptions, Options);
  if result <> xpeNone then
    TDocVariantData(Doc).Clear;
end;

function XmlToJson(const Xml: RawUtf8; ParseOptions: TXmlParserOptions;
  Options: TDocVariantOptions): RawUtf8;
var
  doc: variant;
begin
  XmlToVariant(Xml, doc, ParseOptions, Options);
  VariantSaveJson(doc, twJsonEscape, result);
end;


{ ************* YAML 1.2 core-schema to JSON or TDocVariant Support

  - plain / double-quoted / single-quoted scalars with core-schema type
    inference (null / bool / int / float / string)
  - block and flow mappings and sequences
  - literal (|) and folded (>) block scalars with strip/clip/keep chomping
  - comments (# to end of line) outside quoted scalars
  - raises EYamlException on unsupported constructs (&anchor, *alias,
    !!tag, multi-document ---) or on syntactic errors, with 1-based line
    information attached

   Parser strategy: YAML tokens are re-encoded into a JSON buffer, then passed
   to TDocVariantData.InitJson. This sidesteps building a second in-memory DOM
   and reuses the existing JSON scalar handling.

   Writer strategy: walk the TDocVariantData via TTextWriter and emit
   block-style YAML (flow-style when ywoFlowCompact is set).

   This code was initialy proposed by zen010101, using Claude AI, with manual
   refactoring for integration into mORMot: best performance is not the goal
   here, even if we reach more than 100MB/s which seems fast enough for YAML.
}

type
  TYamlLine = record
    Indent: PtrInt;   // count of leading space characters
    Content: RawUtf8; // trimmed of leading spaces and trailing \r
  end;
  TYamlLines = array of TYamlLine;
  PYamlLine = ^TYamlLine;

procedure YamlStripLineComment(var S: RawUtf8);
var
  p: PUtf8Char;
  cut: PtrInt;
begin
  if S = '' then
    exit;
  p := pointer(S);
  cut := -1;
  repeat
    case p^ of
      #0:
        break;
      '''':
        begin
          p := GotoEndOfQuotedString(p);
          if p^ <> '''' then
            exit;
        end;
      '"':
        begin
          p := GotoEndOfJsonString(p);
          if p^ <> '"' then
            exit;
        end;
      '#':
        if (p = pointer(S)) or
           ((p - 1)^ in [' ', #9]) then
        begin
          cut := p - PUtf8Char(pointer(S));
          break;
        end;
    end;
    inc(p);
  until false;
  if cut < 0 then
    exit;
  while (cut > 0) and
        (S[cut] <= ' ') do
    dec(cut);
  SetLength(S, cut);
end;

function IsYamlNull(p: PUtf8Char): boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin
  // YAML 1.2 core schema: null has three case-insensitive spellings,
  // the '~' shortcut, or the empty string
  result := (PWord(p)^ = ord('~')) or
            ((PInteger(p)^ and $DFDFDFDF = NULL_HI) and
             (p[4] = #0));
end;

function IsYamlNumber(P: PUtf8Char): boolean;
var
  tab: PAnsiCharToByte;
begin
  result := false;
  if P = nil then
    exit;
  if P^ in ['+', '-'] then
    inc(P);
  if P^ = '0' then
    if P[1] in ['x', 'X', 'o'] then // octal/hexadecimal format
    begin
      if P[1] = 'o' then
      begin
        inc(P, 2);
        if not (P^ in ['0' .. '7']) then
          exit;
        repeat
          inc(P);
        until not (P^ in ['0' .. '7']);
      end
      else
      begin
        inc(P, 2);
        tab := @ConvertHexToBin;
        if tab^[P^] = 255 then
          exit;
        repeat
          inc(P);
        until tab^[P^] = 255;
      end;
      result := P^ = #0;
      exit;
    end;
  if P^ in ['0' .. '9'] then
    result := GotoEndRawNumber(P)^ = #0; //
end;

function TryYamlInt(p: PUtf8Char; out V: Int64): boolean;
var
  neg: boolean;
  b: byte;
  u, prev: QWord;
begin
  result := false;
  if p = nil then
    exit;
  neg := false;
  if p^ in ['-', '+'] then
  begin
    neg := p^ = '-';
    inc(p);
  end;
  u := 0;
  if (p[0] = '0') and
     (p[1] in ['x', 'X']) then
  begin
    // hex (YAML 1.2 core schema: 0x[0-9a-fA-F]+)
    inc(p, 2);
    if p^ = #0 then
      exit;
    repeat
      b := ConvertHexToBin[p^];
      if b = 255 then
        if p^ = #0 then
          break
        else
          exit;
      prev := u;
      u := (u shl 4) or b;
      if Int64(u) < Int64(prev) then
        exit; // Delphi 7 compatible 63-bit overflow
      inc(p);
    until false;
  end
  else if (p[0] = '0') and
          (p[1] = 'o') then
  begin
    // octal 0o... (YAML 1.2)
    inc(p, 2);
    if p^ = #0 then
      exit;
    repeat
      if not (p^ in ['0'..'7']) then
        if p^ = #0 then
          break
        else
          exit;
      prev := u;
      u := (u shl 3) or QWord(ord(p^) - ord('0'));
      if Int64(u) < Int64(prev) then
        exit; // 63-bit overflow
      inc(p);
    until false;
  end
  else
  begin
    // decimal - 0123 is valid YAML even if not in JSON standard
    if p^ = #0 then
      exit;
    repeat
      if not (p^ in ['0'..'9']) then
        if p^ = #0 then
          break
        else
          exit;
      prev := u;
      u := u {$ifdef HASSLOWMUL64} shl 3 + u + u {$else} * 10 {$endif};
      inc(u, QWord(ord(p^) - ord('0')));
      if Int64(u) < Int64(prev) then
        exit; // 63-bit overflow
      inc(p);
    until false;
  end;
  if neg then
    u := -u;
  V := u;
  result := true;
end;

function YamlLineKeyEnd(const S: RawUtf8): PtrInt;
// returns the 0-based index of the ':' that ends the key (followed by space or
// EOL), or -1 if not a mapping line; the key itself may be quoted
var
  p: PUtf8Char;
begin
  p := pointer(S);
  if p <> nil then
    repeat
      case p^ of
        #0:
          break;
        '''':
          begin
            p := GotoEndOfQuotedString(p);
            if p^ = #0 then
              break;
          end;
        '"':
          begin
            p := GotoEndOfJsonString(p);
            if p^ = #0 then
              break;
          end;
        '#':
          if (p = pointer(S)) or
             ((p - 1)^ in [' ', #9]) then
            break; // comment - no colon before it
        ':':
          if p[1] <= ' ' then
          begin
            result := p - PUtf8Char(pointer(S));
            exit;
          end;
      end;
      inc(p);
    until false;
  result := -1;
end;

function YamlLineIsDashItem(const S: RawUtf8; out afterDash: RawUtf8): boolean;
var
  i: PtrInt;
begin
  result := false;
  if (S = '') or
     (S[1] <> '-') then
    exit;
  if length(S) <> 1 then
  begin
    i := 2;
    if S[i] > ' ' then // YAML requires '- '
      exit;
    repeat
      inc(i);
    until not (S[i] in [' ', #9]);
    afterDash := copy(S, i, MaxInt);
  end;
  result := true;
end;

function YamlDashLine(p: PUtf8Char): boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin // fast check, no afterDash extraction
  result := (p <> nil) and
            (p[0] = '-') and
            (p[1] <= ' ');
end;

function YamlSpecialChars(p: PUtf8Char): boolean;
begin
  result := true;
  repeat
    case p^ of
      #0:
        break;
      #1 .. #31, // but ' ' in texts are allowed
      '"',
      '\':
        exit; // special char requires quotes
      ':':
        if p[1] in [' ' , #9] then
          exit; // avoid YAML "key: value" confusion
      '#':
        if p[-1] in [' ' , #9] then
          exit; // avoid YAML "# comment" confusion
    end;
    inc(p);
  until false;
  result := false;
end;

function YamlMultiDocument(p: PUtf8Char): boolean;
  {$ifdef HASINLINE} inline; {$endif}
var
  c: cardinal;
begin // caller should have ensured length=3
  c := PCardinal(p)^ and $ffffff;
  result := (c = ord('-') + ord('-') shl 8 + ord('-') shl 16) or
            (c = ord('.') + ord('.') shl 8 + ord('.') shl 16);
end;



{ ----- YAML -> JSON converter --------------------------------------------- }

type
  TYamlToJson = class
  protected
    fLines: TYamlLines;
    fCount: integer;
    fIdx: integer;
    fDepth, fMaxDepth: integer;
    fOut: TJsonWriter;
    procedure Error(LineIdx: integer; const Msg: ShortString);
    procedure ErrorFmt(LineIdx: integer; const Fmt: RawUtf8;
      const Args: array of const);
    procedure FillLines(const Yaml: RawUtf8);
    function SkipBlankLines: PYamlLine;
    function SkipQuoted(LineIdx: integer; p: PUtf8Char): PUtf8Char;
    function AtEnd: boolean;
      {$ifdef HASINLINE} inline; {$endif}
    procedure CheckUnsupportedScalar(LineIdx: integer; p: PUtf8Char);
    procedure MergeMultilineQuoted(var rest: RawUtf8; firstLineIdx: integer);
    procedure FoldPlainScalar(var rest: RawUtf8; MapIndent: integer);
    procedure ParseValue(MinIndent: integer);
    procedure ParseBlockMap(Indent: integer);
    procedure ParseBlockSeq(Indent: integer);
    procedure ParseImplicitMapFromDash(MapIndent: integer;
      const firstEntry: RawUtf8; firstLineIdx: integer);
    procedure ParseFlow(var p: PUtf8Char; LineIdx: integer);
    procedure ParseFlowMap(var p: PUtf8Char; LineIdx: integer);
    procedure ParseFlowSeq(var p: PUtf8Char; LineIdx: integer);
    function ParseFlowExtract(p: PUtf8Char; EndChar: AnsiChar;
      LineIdx: integer; var Text: RawUtf8): PUtf8Char;
    procedure EmitFlowScalar(const Frag: RawUtf8; LineIdx: integer);
    procedure EmitScalarFragment(const Frag: RawUtf8; LineIdx: integer);
    procedure EmitKey(const K: RawUtf8; LineIdx: integer);
    procedure EmitCollectBlockScalar(MinIndent, ExplicitIndent: integer;
      Folded, Chomp: AnsiChar);
    procedure EmitBlockScalar(const rest: RawUtf8; BaseIndent: integer);
  public
    constructor Create;
    destructor Destroy; override;
    function Run(const Yaml: RawUtf8): RawUtf8;
  end;


constructor TYamlToJson.Create;
begin
  inherited Create;
  fOut := TJsonWriter.CreateOwnedStream;
  fMaxDepth := YamlMaxDepth;
  if fMaxDepth < 4 then
    fMaxDepth := 4; // sanity floor: allow at least a few nested structures
end;

destructor TYamlToJson.Destroy;
begin
  fOut.Free;
  inherited Destroy;
end;

procedure TYamlToJson.Error(LineIdx: integer; const Msg: ShortString);
begin
  EYamlException.RaiseUtf8('YAML line %: %', [LineIdx + 1, Msg]);
end;

procedure TYamlToJson.ErrorFmt(LineIdx: integer; const Fmt: RawUtf8;
  const Args: array of const);
var
  msg: ShortString;
begin
  FormatShort(Fmt, Args, msg);
  Error(LineIdx, msg);
end;

function TYamlToJson.AtEnd: boolean;
begin
  result := fIdx >= fCount;
end;

function TYamlToJson.SkipBlankLines: PYamlLine;
begin
  result := @fLines[fIdx];
  while fIdx < fCount do
    if (result^.Content = '') or
       (result^.Content[1] = '#') then
    begin
      inc(fIdx);
      inc(result);
    end
    else
      break;
end;

function TYamlToJson.SkipQuoted(LineIdx: integer; p: PUtf8Char): PUtf8Char;
begin
  if p^ = '''' then // p^ = " or ' at calling
    result := GotoEndOfQuotedString(p)  // escaped as ''
  else
    result := GotoEndOfJsonString(p);   // escaped as \"
  if result^ <> p^ then
    ErrorFmt(LineIdx, 'missing ending % quote', [p^]);
  inc(result); // return the position after ending quote
end;

procedure TYamlToJson.CheckUnsupportedScalar(LineIdx: integer; p: PUtf8Char);
begin
  if p = nil then
    exit;
  // per YAML 1.2 §5.3, anchor/alias/tag indicators are only meaningful
  // at the start of a NODE fragment (which is what CheckUnsupportedScalar
  // is called with - a key's rest or a dash item's afterDash):
  // mid-fragment occurrences are literal text in plain scalars; this avoids
  // firing on real-world OpenAPI descriptions: URL query "?a=1&b=2"
  // (27 hits in GitHub REST), markdown "**bold**" (182 hits) and
  // markdown inline images "![img](url)" (215 hits)
  case p^ of
    '&':
      Error(LineIdx, 'YAML anchors (&name) are not supported');
    '*':
      Error(LineIdx, 'YAML aliases (*name) are not supported');
    '!':
      Error(LineIdx, 'explicit YAML tags (!...) are not supported');
  end;
  if (PStrLen(p - _STRLEN)^ = 3) and
     YamlMultiDocument(p) then
    Error(LineIdx, 'multi-document streams are not supported');
end;

procedure TYamlToJson.EmitKey(const K: RawUtf8; LineIdx: integer);
begin
  if K <> '' then
    case K[1] of
      '"',
      '''':
        begin
          // a quoted YAML scalar must be entirely consumed before JSON output
          if SkipQuoted(LineIdx, pointer(K)) - PUtf8Char(pointer(K)) <> length(K) then
            ErrorFmt(LineIdx, 'unexpected text after quoted scalar %', [K]);
          if K[1] = '"' then
            fOut.AddString(K)             // already JSON-escaped
          else
            fOut.AddQuotedStringAsJson(K);
        end;
    else
      fOut.AddJsonString(K);            // JSON-escape
    end
  else
    fOut.AddShort4(ord('"') + ord('"') shl 8, 2);
end;

procedure TYamlToJson.EmitScalarFragment(const Frag: RawUtf8; LineIdx: integer);
var
  s: RawUtf8;
  ival: Int64;
begin
  s := Frag;
  YamlStripLineComment(s);
  if (s <> '') and
     (s[1] = ' ') then
    s := TrimLeft(s);
  if s = '' then
  begin
    fOut.AddNull;
    exit;
  end;
  if s[1] in ['"', ''''] then
  begin
    EmitKey(s, LineIdx);
    exit;
  end;
  CheckUnsupportedScalar(LineIdx, pointer(s));
  if IsYamlNull(pointer(s)) then
    fOut.AddNull
  else if TryYamlInt(pointer(s), ival) then
    fOut.Add(ival)                          // normalized 0x 0o integers
  else if IsBooleanJson(pointer(s)) or
          IsNumberJson(pointer(s)) then
    fOut.AddString(s)                       // valid JSON number or boolean
  else
    fOut.AddJsonString(s);                  // as JSON "string"
end;

procedure TYamlToJson.EmitFlowScalar(const Frag: RawUtf8; LineIdx: integer);
var
  s: RawUtf8;
begin
  // inside flow, no trailing "# comment" stripping (flow uses , and close-brace
  // as terminators; comments after flow close belong to the line)
  s := TrimU(Frag);
  if s = '' then
    Error(LineIdx, 'empty value in flow collection');
  EmitScalarFragment(s, LineIdx);
end;

procedure TYamlToJson.EmitCollectBlockScalar(MinIndent, ExplicitIndent: integer;
  Folded, Chomp: AnsiChar);
var
  blockIndent, blankRun: integer;
  prevWasContent: boolean;
  c: PYamlLine;
  buf: TSynTempAdder;
begin
  // skip leading blank lines; stop at the first non-blank line
  c := SkipBlankLines;
  if ExplicitIndent > 0 then
  begin
    // YAML 1.2 §8.1.1.1 explicit indent indicator: the content indent is
    // fixed at parent_indent + ExplicitIndent, NOT auto-detected. MinIndent
    // equals parent_indent + 1 at this point, so parent_indent = MinIndent-1
    blockIndent := MinIndent - 1 + ExplicitIndent;
    // if the first non-blank line is shallower than blockIndent, the block is
    // empty (blockIndent reset to -1 so the existing "empty block" path below
    // takes over)
    if (fIdx >= fCount) or
       (c^.Indent < blockIndent) then
      blockIndent := -1;
  end
  else
  begin
    // detect block indent from the first non-blank line whose indent >= MinIndent
    blockIndent := -1;
    if c^.Indent >= MinIndent then
      blockIndent := c^.Indent;
  end;
  if blockIndent < 0 then
    // empty block no chomping needed
    exit;
  buf.Init;
  try
    blankRun := 0;
    prevWasContent := false;
    while fIdx < fCount do
    begin
      if c^.Content = '' then
      begin
        inc(blankRun);
        inc(fIdx);
        inc(c);
        continue;
      end;
      if c^.Indent < blockIndent then
        break;
      // block content line: strip blockIndent prefix
      if prevWasContent then
        if blankRun = 0 then
          buf.AddDirect(folded)
        else
          // preserve blank-line runs literally as \n * blankRun
          buf.AddChars(#10, blankRun)
      else
        // leading blanks before first content: keep them
        buf.AddChars(#10, blankRun);
      buf.AddChars(' ', c^.Indent - blockIndent);
      buf.Add(c^.Content);
      prevWasContent := true;
      blankRun := 0;
      inc(fIdx);
      inc(c);
    end;
    // apply chomping to the trailing content
    case Chomp of
      '-':
        // strip all trailing newlines
        while (buf.Store.added > 0) and
              (PUtf8Char(buf.Buffer)[buf.Store.added - 1] in [#13, #10]) do
          dec(buf.Store.added);
      '+':
        // keep trailing newlines exactly; ensure at least one
        if (buf.Store.added = 0) or
           not (PUtf8Char(buf.Buffer)[buf.Store.added - 1] in [#13, #10]) then
        begin
          PUtf8Char(buf.Buffer)[buf.Store.added] := #10; // append
          inc(buf.Store.added);
        end;
      else
        // clip: collapse trailing newlines to a single one
        while (buf.Store.added >= 2) and
              (PUtf8Char(buf.Buffer)[buf.Store.added - 1] = #10) and
              (PUtf8Char(buf.Buffer)[buf.Store.added - 2] = #10) do
          dec(buf.Store.added);
        if (buf.Store.added <= 0) or
           (PUtf8Char(buf.Buffer)[buf.Store.added - 1] <> #10) then
         begin
           PUtf8Char(buf.Buffer)[buf.Store.added] := #10; // append
           inc(buf.Store.added);
         end;
    end;
    fOut.AddJsonStringBuffer(buf.Buffer, buf.Store.added);
  finally
    buf.Store.Done; // almost never any allocation
  end;
end;

procedure TYamlToJson.EmitBlockScalar(const rest: RawUtf8; BaseIndent: integer);
var
  folded, chomp: AnsiChar;
  explicitIndent: integer;
  i: PtrInt;
begin
  // rest starts with '|' or '>' optionally followed by chomp ('-' or '+')
  // and/or an explicit indent indicator (single digit 1..9, YAML 1.2 §8.1.1.1)
  if rest[1] = '>' then
    folded := ' '
  else
    folded := #10;
  chomp := ' '; // 'clip' default (no chomp indicator)
  explicitIndent := 0;
  for i := 2 to length(rest) do
    case rest[i] of
      '-',
      '+':
        chomp := rest[i];
      '0':
        // YAML 1.2 §8.1.1.1 forbids 0 as an explicit indent indicator
        Error(fIdx, 'block-scalar indent indicator must be 1..9');
      '1' .. '9':
        // first digit captured; a second digit is malformed (spec caps at 1..9)
        if explicitIndent = 0 then
          explicitIndent := ord(rest[i]) - ord('0')
        else
          Error(fIdx, 'malformed block-scalar header (double indent indicator)');
    else
      break; // #32 #9 '#' or unexpected
    end;
  inc(fIdx); // advance past the key-line marker
  EmitCollectBlockScalar(BaseIndent + 1, explicitIndent, folded, chomp);
end;

procedure TYamlToJson.MergeMultilineQuoted(var rest: RawUtf8;
  firstLineIdx: integer);
// YAML 1.2 §7.5: a " or ' scalar may span multiple physical lines
// - double-quoted: a trailing '\' absorbs the line break and leading ws of the
//   next line (escaped line break); otherwise the line break folds to a space
// - single-quoted: '' is the only escape; line break folds to a space
// When invoked, rest must start with the opening quote and fIdx must point at
// the first line of the scalar. On return, rest contains the full quoted span
// (still wrapped in quotes, ready for EmitKey), and fIdx has been
// advanced past any consumed continuation lines. The first (key) line is NOT
// consumed here - callers are responsible for their own fIdx advance on the
// first line, just as before the merge was introduced
var
  quote: AnsiChar;
  trailingEscape: boolean;

  function ScanQuoteClosed(p: PUtf8Char; skipOpeningQuote: boolean): boolean;
  var
    esc: boolean;
  begin
    trailingEscape := false;
    result := p <> nil;
    if not result then
      exit;
    if skipOpeningQuote and
       (p^ = quote) then
      inc(p);
    esc := false;
    while p^ <> #0 do
    begin
      if quote = '"' then
      begin
        if esc then
          esc := false
        else if p^ = '\' then
          esc := true
        else if p^ = '"' then
          exit;
      end
      else
      begin
        // single-quoted: '' is an escape; otherwise '' closes
        if p^ = '''' then
          if p[1] = '''' then
            inc(p) // consume the first of the '' escape
          else
            exit;
      end;
      inc(p);
    end;
    // unterminated: remember if double-quoted ended with a trailing '\'
    trailingEscape := (quote = '"') and esc;
    result := false;
  end;

var
  cur: PRawUtf8; // we need a temp value since = rest first
  buf: TSynTempAdder;
begin
  if rest = '' then
    exit;
  quote := rest[1];
  if not (quote in ['"', '''']) then
    exit;
  if ScanQuoteClosed(pointer(rest), {skipOpeningQuote=}true) then
    exit; // single-line, already closed
  // multi-line merge
  buf.Init;
  try
    cur := @rest;
    repeat
      // absorbed line break: drop the trailing '\' and emit no separator
      buf.Add(pointer(cur^), length(cur^) - ord(trailingEscape));
      if not trailingEscape then
        // folded line break -> single space (per YAML 1.2 §7.5)
        buf.AddDirect(' ');
      inc(fIdx);
      if AtEnd then
        Error(firstLineIdx, 'unterminated multi-line quoted scalar');
      // Content is already left-trimmed by SplitYamlLines via Indent metadata,
      // which is exactly the §7.5 requirement that leading ws is ignored
      cur := @fLines[fIdx].Content;
      if cur^ = '' then
        continue;
      if ScanQuoteClosed(pointer(cur^), {skipOpeningQuote=}false) then
      begin
        // last line closes the scalar; include everything up to and past the
        // closing quote (any trailing content is ignored - quoted scalars end
        // at the closing quote)
        buf.Add(cur^);
        // leave fIdx pointing at this closing line; callers advance it
        break;
      end;
    until false;
  finally
    buf.Done(rest);
  end;
end;

procedure TYamlToJson.FoldPlainScalar(var rest: RawUtf8; MapIndent: integer);
// YAML 1.2 §6.5 plain scalar folding: a plain scalar value may continue
// across lines that are indented strictly deeper than the map key. Each
// line break folds to a single space. When invoked, fIdx must already point
// at the first potential continuation line (the caller consumed the key
// line). Advances fIdx past each folded line. A line break is NOT consumed
// when the next line opens a nested structure (dash, flow, block-scalar
// indicator, quoted scalar, or another "key: value" entry)
var
  c: PYamlLine;
begin
  c := @fLines[fIdx];
  while fIdx < fCount do
  begin
    // blank line terminates folding (paragraph break in plain scalars)
    if (c^.Content = '') or
    // sibling or outer-scope line is not part of the folded scalar
       (c^.Indent <= MapIndent) or
    // a real "- " dash item at the continuation indent starts a new seq entry
       YamlDashLine(pointer(c^.Content)) or
    // a new "key:" line (quoted or plain) is a nested map, not continuation;
    // LineKeyEnd handles both "foo:" and '"foo":' forms
       (YamlLineKeyEnd(c^.Content) >= 0) then
      exit;
    // otherwise it's plain-scalar text; fold with a single space per §6.5
    // - once we are continuing a plain scalar, indicator chars at line start
    // (", ', {, [, |, >) are just literal text - the GitHub REST spec embeds
    // markdown ("[List selected ...](https://...)") and quoted phrases (e.g.
    // "My TEam Name") mid-description
    Append(rest, ' ', c^.Content);
    inc(fIdx);
    inc(c);
  end;
end;

procedure TYamlToJson.ParseBlockMap(Indent: integer);
var
  first: boolean;
  lineIdx: integer;
  keyEnd: PtrInt;
  keyText, rest: RawUtf8;
  c: PYamlLine;
begin
  fOut.Add('{');
  first := true;
  repeat
    c := SkipBlankLines;
    if AtEnd then
      break;
    if c^.Indent <> Indent then
      break;
    keyEnd := YamlLineKeyEnd(c^.Content);
    if keyEnd < 0 then
      break;
    TrimRightCopy(c^.Content, 1, keyEnd, keyText);
    rest := '';
    if keyEnd + 1 < length(c^.Content) then
      TrimLeftCopy(c^.Content, keyEnd + 2, MaxInt, rest);
    if not first then
      fOut.AddDirect(',');
    EmitKey(keyText, fIdx);
    fOut.AddDirect(':');
    lineIdx := fIdx;
    if (rest = '') or
       (rest[1] = '#') then
    begin
      inc(fIdx);
      c := SkipBlankLines;
      if (not AtEnd) and
         (c^.Indent > Indent) then
        ParseValue(c^.Indent)
      else if (not AtEnd) and
              (c^.Indent = Indent) and
              YamlDashLine(pointer(c^.Content)) then
        // YAML 1.2 compact block seq: "key:" followed by "- item" at the
        // same indent as the key (common in real-world OpenAPI specs)
        ParseBlockSeq(c^.Indent)
      else
        fOut.AddNull;
    end
    else if rest[1] in ['|', '>'] then
      EmitBlockScalar(rest, Indent)
    else
    begin
      // YAML 1.2 §7.5: a quoted scalar may span multiple lines
      if rest[1] in ['"', ''''] then
        MergeMultilineQuoted(rest, lineIdx);
      CheckUnsupportedScalar(lineIdx, pointer(rest));
      if rest[1] in ['{', '['] then
      begin
        // inline flow collection as the value - rewrite Content so ParseValue
        // sees the flow fragment alone, not the full "key: {..}"/"key: [..]"
        // line (otherwise ParseValue would dispatch back to ParseBlockMap):
        // mirrors the same pattern in ParseImplicitMapFromDash
        c^.Content := rest;
        ParseValue(Indent);
      end
      else
      begin
        inc(fIdx); // consume the key line (or the quoted-scalar close line)
        // YAML 1.2 §6.5: plain scalar may fold across indented lines
        if not (rest[1] in ['"', '''']) then
          FoldPlainScalar(rest, Indent);
        EmitScalarFragment(rest, lineIdx);
      end;
    end;
    first := false;
  until false;
  fOut.AddDirect('}');
end;

procedure TYamlToJson.ParseBlockSeq(Indent: integer);
var
  first: boolean;
  afterDash: RawUtf8;
  lineIdx, implicitIndent: integer;
  c: PYamlLine;
begin
  fOut.Add('[');
  first := true;
  repeat
    c := SkipBlankLines;
    if AtEnd then
      break;
    if c^.Indent <> Indent then
      break;
    if not YamlLineIsDashItem(c^.Content, afterDash) then
      break;
    lineIdx := fIdx;
    if not first then
      fOut.AddDirect(',');
    first := false;
    implicitIndent := Indent + 2;
    if afterDash = '' then
    begin
      inc(fIdx);
      c := SkipBlankLines;
      if (not AtEnd) and
         (c^.Indent > Indent) then
        ParseValue(c^.Indent)
      else
        fOut.AddNull;
    end
    else if afterDash[1] in ['|', '>'] then
      EmitBlockScalar(afterDash, Indent)
    else if YamlDashLine(pointer(afterDash)) then
    begin
      // YAML 1.2 compact nested block-seq: "- - X" on one physical line:
      // the inner "- X" starts a nested seq at (outer Indent + 2); rewrite
      // the current line to look like it starts at that indent and recurse
      c^.Content := afterDash;
      c^.Indent := implicitIndent;
      if fDepth >= fMaxDepth then
        ErrorFmt(lineIdx, 'YAML nesting depth exceeds YamlMaxDepth (%)',
          [fMaxDepth]);
      inc(fDepth);
      ParseBlockSeq(implicitIndent);
      dec(fDepth);
    end
    else if afterDash[1] in ['{', '['] then
    begin
      // flow collection inline
      CheckUnsupportedScalar(lineIdx, pointer(afterDash));
      // use flow parser directly on afterDash content
      // simplest: treat the rest of the line as a flow value
      // ParseValue at current indent will see the `- ` already consumed;
      // instead, parse the flow value now by replacing the line content
      // temporarily
      c^.Content := afterDash;
      c^.Indent := implicitIndent;
      ParseValue(implicitIndent);
    end
    else if YamlLineKeyEnd(afterDash) >= 0 then
    begin
      // implicit mapping item: "- key: value" [, "   key2: v2"]
      if fDepth >= fMaxDepth then
        ErrorFmt(lineIdx, 'YAML nesting depth exceeds YamlMaxDepth (%)', [fMaxDepth]);
      inc(fDepth);
      ParseImplicitMapFromDash(implicitIndent, afterDash, lineIdx);
      dec(fDepth);
    end
    else
    begin
      if afterDash[1] in ['"', ''''] then
        MergeMultilineQuoted(afterDash, lineIdx);
      CheckUnsupportedScalar(lineIdx, pointer(afterDash));
      inc(fIdx);
      if not (afterDash[1] in ['"', '''']) then
        FoldPlainScalar(afterDash, Indent);
      EmitScalarFragment(afterDash, lineIdx);
    end;
  until false;
  fOut.AddDirect(']');
end;

procedure TYamlToJson.ParseImplicitMapFromDash(MapIndent: integer;
  const firstEntry: RawUtf8; firstLineIdx: integer);
var
  keyEnd: PtrInt;
  lineContent, keyText, rest: RawUtf8;
  curIdx: integer;
  c: PYamlLine;
begin
  fOut.Add('{');
  // emit the first entry from afterDash
  keyEnd := YamlLineKeyEnd(firstEntry);
  if keyEnd < 0 then
    Error(firstLineIdx, 'missing mapping entry after "- "');
  TrimRightCopy(firstEntry, 1, keyEnd, keyText);
  rest := '';
  if keyEnd + 1 < length(firstEntry) then
    TrimLeftCopy(firstEntry, keyEnd + 2, MaxInt, rest);
  EmitKey(keyText, firstLineIdx);
  fOut.AddDirect(':');
  if (rest = '') or
     (rest[1] = '#') then
  begin
    inc(fIdx);
    c := SkipBlankLines;
    if (not AtEnd) and
       (c^.Indent > MapIndent) then
      ParseValue(c^.Indent)
    else if (not AtEnd) and
            (c^.Indent = MapIndent) and
            YamlDashLine(pointer(c^.Content)) then
      ParseBlockSeq(c^.Indent)
    else
      fOut.AddNull;
  end
  else if rest[1] in ['|', '>'] then
    // block-scalar min-indent must exceed the parent-key indent (MapIndent), so
    // the EmitBlockScalar base = MapIndent matches ParseBlockMap/continuation
    EmitBlockScalar(rest, MapIndent)
  else
  begin
    if rest[1] in ['"', ''''] then
      MergeMultilineQuoted(rest, firstLineIdx);
    CheckUnsupportedScalar(firstLineIdx, pointer(rest));
    if rest[1] in ['{', '['] then
    begin
      c := @fLines[fIdx];
      c^.Content := rest;
      c^.Indent := MapIndent;
      ParseValue(MapIndent);
    end
    else
    begin
      inc(fIdx);
      if not (rest[1] in ['"', '''']) then
        FoldPlainScalar(rest, MapIndent);
      EmitScalarFragment(rest, firstLineIdx);
    end;
  end;
  // continuation: subsequent lines at MapIndent with key-colon
  repeat
    c := SkipBlankLines;
    if AtEnd or
       (c^.Indent <> MapIndent) then
      break;
    lineContent := c^.Content;
    keyEnd := YamlLineKeyEnd(lineContent);
    if keyEnd < 0 then
      break;
    TrimRightCopy(lineContent, 1, keyEnd, keyText);
    rest := '';
    if keyEnd + 1 < length(lineContent) then
      TrimLeftCopy(lineContent, keyEnd + 2, MaxInt, rest);
    fOut.AddDirect(',');
    EmitKey(keyText, fIdx);
    fOut.AddDirect(':');
    curIdx := fIdx;
    if (rest = '') or
       (rest[1] = '#') then
    begin
      inc(fIdx);
      c := SkipBlankLines;
      if (not AtEnd) and
         (c^.Indent > MapIndent) then
        ParseValue(c^.Indent)
      else if (not AtEnd) and
              (c^.Indent = MapIndent) and
              YamlDashLine(pointer(c^.Content)) then
        ParseBlockSeq(c^.Indent)
      else
        fOut.AddNull;
    end
    else if rest[1] in ['|', '>'] then
      EmitBlockScalar(rest, MapIndent)
    else
    begin
      if rest[1] in ['"', ''''] then
        MergeMultilineQuoted(rest, curIdx);
      CheckUnsupportedScalar(curIdx, pointer(rest));
      if rest[1] in ['{', '['] then
      begin
        fLines[fIdx].Content := rest;
        ParseValue(MapIndent);
      end
      else
      begin
        inc(fIdx);
        if not (rest[1] in ['"', '''']) then
          FoldPlainScalar(rest, MapIndent);
        EmitScalarFragment(rest, curIdx);
      end;
    end;
  until false;
  fOut.AddDirect('}');
end;

procedure TYamlToJson.ParseFlow(var p: PUtf8Char; LineIdx: integer);
begin
  inc(fDepth);
  try
    if fDepth > fMaxDepth then
      ErrorFmt(LineIdx,
        'YAML nesting depth exceeds YamlMaxDepth (%)', [fMaxDepth]);
    // p points at '{' or '['
    if p^ = '{' then
      ParseFlowMap(p, LineIdx)
    else if p^ = '[' then
      ParseFlowSeq(p, LineIdx)
    else
      Error(LineIdx, 'expected "{" or "[" in flow value');
  finally
    dec(fDepth);
  end;
end;

function TYamlToJson.ParseFlowExtract(p: PUtf8Char; EndChar: AnsiChar;
  LineIdx: integer; var Text: RawUtf8): PUtf8Char;
var
  depth: integer;
begin
  result := p;
  depth := 0;
  repeat
    case result^ of
      #0:
        break;
      '''',
      '"':
        if result = p then
          result := SkipQuoted(LineIdx, result) - 1;
      '{',
      '[':
        inc(depth);
      '}':
        if depth = 0 then
          if EndChar = '}' then
            Error(LineIdx, 'unbalanced "}" in flow-seq value')
          else
            break
        else
          dec(depth);
      ']':
        if depth = 0 then
          if EndChar = ']' then
            Error(LineIdx, 'unbalanced "]" in flow-seq value')
          else
            break
        else
          dec(depth);
      ',':
        if depth = 0 then
          break;
    end;
    inc(result);
  until false;
  FastSetString(Text, p, result);
end;

procedure TYamlToJson.ParseFlowMap(var p: PUtf8Char; LineIdx: integer);
var
  first: boolean;
  keyStart, keyEnd: PUtf8Char;
  keyText, valText: RawUtf8;
begin
  if p^ <> '{' then
    Error(LineIdx, 'expected "{"');
  inc(p);
  fOut.Add('{');
  first := true;
  while p^ <> #0 do
  begin
    // skip whitespace
    while p^ in [' ', #9] do
      inc(p);
    if p^ = #0 then
      Error(LineIdx, 'unterminated flow mapping');
    if p^ = '}' then
    begin
      inc(p);
      fOut.AddDirect('}');
      exit;
    end;
    if (p^ = ',') and
       not first then
    begin
      inc(p);
      continue;
    end;
    // read key: unquoted, quoted, or flow-collection key (rare)
    keyStart := p;
    if p^ in ['"', ''''] then
    begin
      p := SkipQuoted(LineIdx, p);
      keyEnd := p;
      while p^ in [' ', #9] do
        inc(p);
      if p^ <> ':' then
        Error(LineIdx, 'expected ":" after flow key');
      inc(p);
    end
    else
    begin
      while not (p^ in [':', ',', '}', #0, #10]) do
        inc(p);
      if p^ <> ':' then
        Error(LineIdx, 'expected ":" after flow key');
      keyEnd := p;
      inc(p);
    end;
    FastSetString(keyText, keyStart, keyEnd);
    TrimSelf(keyText);
    CheckUnsupportedScalar(LineIdx, pointer(keyText));
    if not first then
      fOut.Add(',');
    EmitKey(keyText, LineIdx);
    fOut.AddDirect(':');
    first := false;
    // skip whitespace before value
    while p^ in [' ', #9] do
      inc(p);
    if p^ = #0 then
      Error(LineIdx, 'unterminated flow mapping (expected value)');
    if p^ in ['{', '['] then
      ParseFlow(p, LineIdx)
    else
    begin
      p := ParseFlowExtract(p, ']', LineIdx, valText);
      EmitFlowScalar(valText, LineIdx);
    end;
  end;
  Error(LineIdx, 'unterminated flow mapping');
end;

procedure TYamlToJson.ParseFlowSeq(var p: PUtf8Char; LineIdx: integer);
var
  first: boolean;
  valText: RawUtf8;
begin
  if p^ <> '[' then
    Error(LineIdx, 'expected "["');
  inc(p);
  fOut.Add('[');
  first := true;
  while p^ <> #0 do
  begin
    while p^ in [' ', #9] do
      inc(p);
    if p^ = #0 then
      Error(LineIdx, 'unterminated flow sequence');
    if p^ = ']' then
    begin
      inc(p);
      fOut.AddDirect(']');
      exit;
    end;
    if (p^ = ',') and
       not first then
    begin
      inc(p);
      continue;
    end;
    if p^ in ['{', '['] then
    begin
      if not first then
        fOut.AddDirect(',');
      ParseFlow(p, LineIdx);
      first := false;
      continue;
    end;
    p := ParseFlowExtract(p, '}', LineIdx, valText);
    if not first then
      fOut.AddDirect(',');
    EmitFlowScalar(valText, LineIdx);
    first := false;
  end;
  Error(LineIdx, 'unterminated flow sequence');
end;

procedure TYamlToJson.ParseValue(MinIndent: integer);
var
  p: PUtf8Char;
  lineIdx: integer;
  c: PYamlLine;
begin
  inc(fDepth);
  try
    if fDepth > fMaxDepth then
      ErrorFmt(fIdx,
        'YAML nesting depth exceeds YamlMaxDepth (%)', [fMaxDepth]);
    c := SkipBlankLines;
    if AtEnd then
    begin
      fOut.AddNull;
      exit;
    end;
    if c^.Indent < MinIndent then
    begin
      fOut.AddNull;
      exit;
    end;
    lineIdx := fIdx;
    CheckUnsupportedScalar(lineIdx, pointer(c^.Content));
    if c^.Content[1] in ['{', '['] then
    begin
      // single-line flow at this indent
      p := pointer(c^.Content);
      ParseFlow(p, lineIdx);
      inc(fIdx);
    end
    else if YamlDashLine(pointer(c^.Content)) then
      ParseBlockSeq(c^.Indent)
    else if YamlLineKeyEnd(c^.Content) >= 0 then
      ParseBlockMap(c^.Indent)
    else
    begin
      // plain top-level scalar line
      if c^.Content[1] in ['|', '>'] then
        EmitBlockScalar(c^.Content, fLines[fIdx].Indent)
      else if c^.Content[1] in ['"', ''''] then
      begin
        inc(fIdx);
        MergeMultilineQuoted(c^.Content, lineIdx); // merge in-place
        EmitScalarFragment(c^.Content, lineIdx);
      end
      else
      begin
        EmitScalarFragment(c^.Content, lineIdx);
        inc(fIdx);
      end;
    end;
  finally
    dec(fDepth);
  end;
end;

// split Yaml into fLines[] with indent metadata
// - accepts both LF and CRLF terminators; trailing \r is stripped
procedure TYamlToJson.FillLines(const Yaml: RawUtf8);
var
  lineStart, lineEnd, lineNext: PUtf8Char;
  len, indent: PtrInt;
  c: PYamlLine;
begin
  fCount := 0;
  fLines := nil;
  c := nil; // for Delphi compiler
  lineStart := pointer(Yaml);
  if lineStart = nil then
    exit;
  lineEnd := lineStart + length(Yaml);
  repeat
    // detect line ending (using SSE2 asm if available)
    len := BufferLineLength(lineStart, lineEnd); // both CRLF or LF
    if PosChar(lineStart, len, #0) <> nil then
       Error(fCount, '#0 not allowed inside input buffer');
    lineNext := lineStart + len;
    // prepare a new entry in fLines[]
    if fCount >= length(fLines) then
    begin
      SetLength(fLines, NextGrow(fCount));
      c := @fLines[fCount];
    end
    else
      inc(c);
    // compute indentation count
    indent := 0; // direct c^.Indent use trigger invalid code on FPC arm32
    while lineStart[indent] = ' ' do
      inc(indent);
    inc(lineStart, indent); // trim left
    dec(len, indent);
    c^.Indent := indent;
    // upfront scan: reject multi-doc separators and YAML directives
    if lineStart^ = #9 then
      Error(fCount, 'tab characters are not allowed for indentation')
    else if c^.Indent = 0 then
      // per YAML 1.2 spec, --- and ... markers are only structural when at
      // col 0; inside indented content (block scalars, etc.) they're literal
      if lineStart^ = '%' then
        Error(fCount, 'YAML directives (%YAML / %TAG ...) are not supported')
      else if len = 3 then
        if YamlMultiDocument(lineStart) then
           if fCount = 0 then
             len := 0 // tolerate a single leading "---" marker
           else
             Error(fCount, 'multi-document streams are not supported');
    // store trimmed content
    while (len > 0) and
          (lineStart[len - 1] = ' ') do
      dec(len); // trim right
    FastSetString(c^.Content, lineStart, len);
    inc(fCount);
    // ignore a single CRLF/LF and go to next line
    lineStart := lineNext;
    if lineStart^ = #13 then
      inc(lineStart);
    if lineStart^ = #10 then
      inc(lineStart);
  until lineStart >= lineEnd;
  if length(fLines) <> fCount then
    DynArrayFakeLength(fLines, fCount);
end;

function TYamlToJson.Run(const Yaml: RawUtf8): RawUtf8;
var
  c: PYamlLine;
begin
  FillLines(Yaml);
  fIdx := 0;
  c := SkipBlankLines;
  if AtEnd then
  begin
    result := '{}';
    exit;
  end;
  ParseValue(c^.Indent);
  // after parsing the top-level value, any non-blank line with indent <=
  // topIndent that was not consumed indicates an inconsistent-indent error
  SkipBlankLines;
  if not AtEnd then
    ErrorFmt(fIdx, 'unexpected line at this indentation (idx=% count=%)',
      [fIdx, fCount]);
  fOut.SetText(result);
end;

function IsYamlFileName(const FileName: TFileName): boolean;
begin
  result := SameExt(FileName, ['yaml', 'yml'], {withoutdot=}true) >= 0;
end;

function YamlToJson(const Yaml: RawUtf8): RawUtf8;
var
  conv: TYamlToJson;
begin
  conv := TYamlToJson.Create;
  try
    result := conv.Run(Yaml);
  finally
    conv.Free;
  end;
end;

function TryYamlToJson(const Yaml: RawUtf8; out Json: RawUtf8): boolean;
begin
  try
    Json := YamlToJson(Yaml); // may raise EYamlException
    result := true;
  except
    result := false;
  end;
end;

function JsonToYaml(const Json: RawUtf8; Options: TYamlWriterOptions;
  DocOptions: TDocVariantOptions): RawUtf8;
var
  doc: TDocVariantData;
begin
  if doc.InitJson(Json, DocOptions) then
    result := VariantToYaml(variant(doc), Options)
  else
    FastAssignNew(result);
end;

procedure YamlToVariant(const Yaml: RawUtf8; out Doc: TDocVariantData;
  Options: TDocVariantOptions);
var
  json: RawUtf8; // in two steps for FPC arm32
begin
  json := YamlToJson(Yaml);
  if Doc.InitJsonInPlace(pointer(json), Options) = nil then
    EYamlException.RaiseU('YamlToVariant: JSON output error');
end;

function TryYamlToVariant(const Yaml: RawUtf8;
  out Doc: TDocVariantData; Options: TDocVariantOptions): boolean;
// convenience alias preserving mormot.net.openapi's exact options set
begin
  try
    YamlToVariant(Yaml, Doc, Options);
    result := true;
  except
    result := false;
  end;
end;

function TryYamlFileToVariant(const FileName: TFileName; out Doc: TDocVariantData;
  Options: TDocVariantOptions): boolean;
var
  yaml: RawUtf8;
begin
  yaml := RawUtf8FromFile(FileName); // BOM stripping
  if yaml = '' then
    EYamlException.RaiseUtf8('TryYamlFileToVariant: file not found: %',
      [FileName]);
  result := TryYamlToVariant(yaml, Doc, Options);
end;


{ ----- TDocVariant -> YAML writer ----------------------------------------- }

type
  TVariantToYaml = class
  private
    fOut: TJsonWriter;
    fOptions: TYamlWriterOptions; // not used yet
    procedure WriteVarData(vd: PVarData; Indent: PtrInt);
    procedure WriteBlockMap(const dv: TDocVariantData; Indent: PtrInt);
    procedure WriteBlockSeq(const dv: TDocVariantData; Indent: PtrInt);
    procedure WriteKey(const K: RawUtf8);
      {$ifdef HASINLINE} inline; {$endif}
    procedure WriteIndent(N: PtrInt);
      {$ifdef HASINLINE} inline; {$endif}
  public
    constructor Create(Options: TYamlWriterOptions);
    destructor Destroy; override;
    function Run(const Doc: variant): RawUtf8;
  end;

constructor TVariantToYaml.Create(Options: TYamlWriterOptions);
begin
  inherited Create;
  fOut := TJsonWriter.CreateOwnedStream;
  fOptions := Options;
end;

destructor TVariantToYaml.Destroy;
begin
  fOut.Free;
  inherited Destroy;
end;

procedure TVariantToYaml.WriteIndent(N: PtrInt);
begin
  fOut.AddChars(' ', N);
end;

procedure TVariantToYaml.WriteKey(const K: RawUtf8);
begin
  WriteYamlString(fOut, pointer(K), length(K));
end;

procedure TVariantToYaml.WriteBlockMap(const dv: TDocVariantData; Indent: PtrInt);
var
  i: PtrInt;
  v: PVariant;
  cd: PDocVariantData;
begin
  if dv.Count = 0 then
  begin
    fOut.AddShort4(ord('{') + ord('}') shl 8, 2);
    exit;
  end;
  i := 0;
  v := pointer(dv.Values);
  repeat
    WriteKey(dv.Names[i]);
    fOut.AddDirect(':');
    if _Safe(v^, cd) and
       (cd^.Count > 0) then
    begin
      fOut.Add(#10);
      WriteIndent(Indent + 2);
      WriteVarData(PVarData(cd), Indent + 2);
    end
    else
    begin
      fOut.Add(' ');
      WriteVarData(PVarData(v), Indent + 2);
    end;
    inc(i);
    if i = dv.Count then
      break;
    inc(v);
    fOut.AddDirect(#10);
    WriteIndent(Indent);
  until false;
end;

procedure TVariantToYaml.WriteBlockSeq(const dv: TDocVariantData; Indent: PtrInt);
var
  i: PtrInt;
  v: PVariant;
  cd: PDocVariantData;
begin
  if dv.Count = 0 then
  begin
    fOut.AddShort4(ord('[') + ord(']') shl 8, 2);
    exit;
  end;
  i := 0;
  v := pointer(dv.Values);
  repeat
    fOut.AddShort4(ord('-') + ord(' ') shl 8, 2);
    if _Safe(v^, cd) and
       (cd^.Count > 0) then
    begin
      // put child map/seq inline after the dash
      if cd^.Kind = dvObject then
        WriteBlockMap(cd^, Indent + 2)
      else
      begin
        fOut.AddDirect(#10);
        WriteIndent(Indent + 2);
        WriteBlockSeq(cd^, Indent + 2);
      end;
    end
    else
      WriteVarData(PVarData(v), Indent + 2);
    inc(i);
    if i = dv.Count then
      break;
    inc(v);
    fOut.AddDirect(#10);
    WriteIndent(Indent);
  until false;
end;

procedure TVariantToYaml.WriteVarData(vd: PVarData; Indent: PtrInt);
var
  vt: cardinal;
begin
  repeat
    vt := vd^.VType;
    if vt <> varVariantByRef then
      break;
    vd := vd^.VPointer;
  until false;
  if (vt <= varOleUInt) and
     (vt <> varOleStr) then
    // simple and numeric types share the same text form in JSON and YAML, so
    // let TJsonWriter.AddVariant emit them directly without any escaping
    fOut.AddVariant(PVariant(vd)^, twNone)
  else if vt = varString then
    // in a TDocVariant, varString are usually normalized as RawUtf8
    WriteYamlString(fOut, vd^.VAny, length(RawUtf8(vd^.VAny)))
  else if vt = DocVariantVType then
    // nested object or array
    if PDocVariantData(vd)^.IsObject then
      WriteBlockMap(PDocVariantData(vd)^, Indent)
    else if PDocVariantData(vd)^.IsArray then
      WriteBlockSeq(PDocVariantData(vd)^, Indent)
    else
      fOut.AddNull
  else
    // string-like or unknown: coerce to UTF-8 and apply YAML quoting rules
    WriteYamlVariant(fOut, PVariant(vd)^);
end;

function TVariantToYaml.Run(const Doc: variant): RawUtf8;
begin
  WriteVarData(@Doc, {indent=}0);
  fOut.AddDirect(#10);
  fOut.SetText(result);
end;


function VariantToYaml(const Doc: variant; Options: TYamlWriterOptions): RawUtf8;
var
  conv: TVariantToYaml;
begin
  conv := TVariantToYaml.Create(Options);
  try
    result := conv.Run(Doc);
  finally
    conv.Free;
  end;
end;

procedure SaveVariantToYamlFile(const Doc: variant; const FileName: TFileName;
  Options: TYamlWriterOptions);
begin
  FileFromString(VariantToYaml(Doc, Options), FileName);
end;

procedure WriteYamlString(W: TJsonWriter; P: PUtf8Char; L: PtrInt);
begin
  if L <= 0 then
    W.AddShort4(ord('"') + ord('"') shl 8, 2)
  else if
      // leading chars that need quoting
      (P^ in [' ', #9, '!', '&', '*', '>', '|', '%', '@', '`', '"', '''',
              '#', '-', '?', ':', '{', '[', '}', ']', ',']) or
      // trailing whitespace triggers quotes
      (P[L - 1] in [' ', #9]) or
      // reserved plain-scalar forms: null, bool, numbers - must be quoted
      // to preserve string type on round-trip
      IsYamlNull(P) or
      IsBooleanJson(P) or
      IsYamlNumber(P) or
      // quick scan for chars that require escape
      YamlSpecialChars(P) then
    // emit as JSON-escaped double-quoted string - valid YAML 1.2 §5.7
    // since the JSON escape set is a subset of YAML's flow-scalar escapes
    W.AddJsonStringBuffer(P, L)
  else
    // we can directly output this text without quotes
    W.AddNoJsonEscape(P, L);
end;

procedure WriteYamlVariant(W: TJsonWriter; const V: variant);
var
  tmp: TTempUtf8;
begin
  if VariantToTempUtf8(V, tmp) then
    // wasString: apply YAML quoting rules
    WriteYamlString(W, tmp.Text, tmp.Len)
  else
    // direct output of e.g. BSON content as JSON
    W.AddNoJsonEscape(tmp.Text, tmp.Len);
  TempUtf8Done(tmp);
end;


{ ************* TOML 1.1 to JSON or TDocVariant Support }

type
  // how TTomlParser and TTomlWriter classify each input or output char
  TTomlChar = (
    tcBare,        // A-Z a-z 0-9 - _ as in a bare key
    tcBasicEnd,    // " \ and any control char refused by a "basic" string
    tcLiteralEnd,  // ' and any control char refused by a 'literal' string
    tcCommentEnd); // any control char refused by a # comment
  TTomlChars = set of TTomlChar;
  TTomlCharsLookup = array[AnsiChar] of TTomlChars;
  PTomlCharsLookup = ^TTomlCharsLookup;

  // errors as detected by TTomlParser
  TTomlError = (
    teNone,
    teInvalidUtf8,
    teInvalidChar,
    teInvalidKey,
    teVoidKey,
    teMissingEqual,
    teDuplicateKey,
    teDuplicateTable,
    teInvalidTable,
    teInvalidValue,
    teInvalidString,
    teInvalidEscape,
    teInvalidNumber,
    teIntegerOverflow,
    teInvalidArray,
    teInvalidInlineTable,
    teExpectEol,
    teTooMuchNesting);

  // how a table of the TTomlParser pool was created
  TTomlTableKind = (
    ttkImplicit, // as parent of a [header]: can still have its own [header]
    ttkDotted,   // by a dotted key: can't have its own [header] any more
    ttkHeader,   // by its own [header] - also for the root and an inline table
    ttkArray);   // array of tables: each [[header]] appends one of them

  // one table of the TTomlParser pool
  TTomlTable = record
    // the object, or the array of objects for ttkArray
    Doc: TDocVariantData;
    // where Doc should be eventually stored: Tables[Parent].Doc.Values[Slot]
    Parent, Slot: integer;
    // the nesting level of Doc, from 0 for the root up to TOML_MAX_DEPTH
    Depth: integer;
    Kind: TTomlTableKind;
  end;
  PTomlTable = ^TTomlTable;
  TTomlTableDynArray = array of TTomlTable;

  // TOML 1.1 parser, filling some TDocVariantData with no JSON in between
  // - a table can be reopened from anywhere in the document, with rules which
  // depend on how it was created: so tables are kept in a flat pool, and are
  // identified by their index, until the end of the parsing; meanwhile, their
  // slot in the parent holds a TOML_LINK to this index, which makes it differ
  // from a plain value, an inline table or a static array, which are frozen
  {$ifdef USERECORDWITHMETHODS}
  TTomlParser = record
  {$else}
  TTomlParser = object
  {$endif USERECORDWITHMETHODS}
  private
    P, Start: PUtf8Char;
    Tables: TTomlTableDynArray;
    TableCount: integer;
    Current: integer; // Tables[] index of the last [header]
    DocType: array[boolean] of cardinal; // false = object, true = array
    AllowDouble: boolean;
    Error: TTomlError; // teNone, or the first error, as found at P position
    Temp: TSynTempAdder; // unescaped content of the last "basic" string
    function NewTable(Kind: TTomlTableKind; Depth: integer): PtrInt;
    function NewChild(Parent: PtrInt; Name: PUtf8Char; Len: PtrInt;
      Kind: TTomlTableKind): PtrInt;
    procedure Resolve(First: PtrInt);
    function SkipComment: boolean;
    function SkipLines: boolean;
    function ParseEol: boolean;
    function ParseEscape(Multi: boolean): boolean;
    function ParseString(AllowMulti: boolean; out Text: PUtf8Char;
      out Len: PtrInt): boolean;
    function ParseKey(out Text: PUtf8Char; out Len: PtrInt): boolean;
    function Enter(var Tab: PtrInt; Name: PUtf8Char; Len: PtrInt;
      Header: boolean): boolean;
    function ParseKeyPath(var Tab: PtrInt; Header: boolean;
      out Text: PUtf8Char; out Len: PtrInt): boolean;
    function ParseKeyValue(Tab: PtrInt): boolean;
    function ParseHeader: boolean;
    function ParseRadix(Dest: PVarData): boolean;
    function ParseDateTime(Dest: PVarData): boolean;
    function ParseNumber(Dest: PVarData): boolean;
    function ParseArray(Dest: PVarData; Depth: integer): boolean;
    function ParseInlineTable(Dest: PVarData; Depth: integer): boolean;
    function ParseValue(Dest: PVarData; Depth: integer): boolean;
  public
    // parse the whole Toml document into Doc, which should be zeroed
    function Parse(const Toml: RawUtf8; var Doc: TDocVariantData;
      Options: TDocVariantOptions): boolean;
    // the error message, with the text of Error and its line number
    procedure ErrorMessage(var Msg: RawUtf8);
  end;

const
  TOML_ERROR: array[TTomlError] of RawUtf8 = (
    '',
    'invalid UTF-8 or #0 in input',           // teInvalidUtf8
    'unexpected control character',           // teInvalidChar
    'invalid key',                            // teInvalidKey
    'void "" key is not supported',           // teVoidKey
    'key expects "="',                        // teMissingEqual
    'duplicate key',                          // teDuplicateKey
    'table is already defined',               // teDuplicateTable
    'table header expects "]"',               // teInvalidTable
    'invalid value',                          // teInvalidValue
    'invalid or unfinished string',           // teInvalidString
    'invalid string escape',                  // teInvalidEscape
    'invalid number',                         // teInvalidNumber
    'integer does not fit in 64-bit',         // teIntegerOverflow
    'array expects "," or "]"',               // teInvalidArray
    'inline table expects "," or "}"',        // teInvalidInlineTable
    'unexpected text before end of line',     // teExpectEol
    'too much nesting');                      // teTooMuchNesting

  // TVarData.VType of a parent slot, with the Tables[] index as VInteger
  // - is a simple type, with nothing to release, never set by the parser
  TOML_LINK = varLongWord;

var
  // filled by InitializeUnit
  TOML_CHARS: TTomlCharsLookup;


{ TTomlParser }

function TTomlParser.NewTable(Kind: TTomlTableKind; Depth: integer): PtrInt;
var
  t: PTomlTable;
begin
  result := TableCount;
  if result = length(Tables) then
    SetLength(Tables, NextGrow(result));
  inc(TableCount);
  t := @Tables[result]; // was zeroed by SetLength() or Resolve()
  PCardinal(@t^.Doc)^ := DocType[Kind = ttkArray]; // fast Init()
  t^.Depth := Depth;
  t^.Kind := Kind;
end;

function TTomlParser.NewChild(Parent: PtrInt; Name: PUtf8Char; Len: PtrInt;
  Kind: TTomlTableKind): PtrInt;
var
  t: PTomlTable;
  d: PDocVariantData;
  v: PVarData;
  depth: integer;
begin
  depth := Tables[Parent].Depth + 1;
  if depth > TOML_MAX_DEPTH then
  begin
    Error := teTooMuchNesting;
    result := -1;
    exit;
  end;
  result := NewTable(Kind, depth); // may reallocate Tables[]
  t := @Tables[result];
  t^.Parent := Parent;
  d := @Tables[Parent].Doc;
  if Name = nil then
    v := pointer(d^.NewItem()) // append to a ttkArray
  else
    v := pointer(d^.NewItem(Name, Len));
  t^.Slot := d^.Count - 1;
  v^.VType := TOML_LINK;
  v^.VInteger := result;
end;

procedure TTomlParser.Resolve(First: PtrInt);
var
  t: PTomlTable;
  i: PtrInt;
begin
  // a table is always after its parent in Tables[], so is moved before it
  for i := TableCount - 1 downto First do
  begin
    t := @Tables[i];
    PVarData(@Tables[t^.Parent].Doc.Values[t^.Slot])^ := PVarData(@t^.Doc)^;
    ZeroFill(@t^.Doc); // is now owned by its parent
  end;
  TableCount := First;
end;

function TTomlParser.SkipComment: boolean;
var
  s: PUtf8Char;
begin
  s := P; // s^ = '#'
  repeat
    inc(s);
  until tcCommentEnd in TOML_CHARS[s^];
  P := s;
  result := (s^ = #0) or
            (s^ = #10) or
            ((s^ = #13) and
             (s[1] = #10));
  if not result then
    Error := teInvalidChar;
end;

function TTomlParser.SkipLines: boolean;
begin
  result := false;
  repeat // spaces, line feeds and comments within an array or an inline table
    case P^ of
      ' ',
      #9,
      #10:
        inc(P);
      #13:
        if P[1] = #10 then
          inc(P, 2)
        else
        begin
          Error := teInvalidChar;
          exit;
        end;
      '#':
        if not SkipComment then
          exit;
    else
      break;
    end;
  until false;
  result := true;
end;

function TTomlParser.ParseEol: boolean;
begin
  result := false;
  while (P^ = ' ') or
        (P^ = #9) do
    inc(P);
  if (P^ = '#') and
     not SkipComment then
    exit;
  case P^ of
    #0:
      ; // end of input
    #10:
      inc(P);
  else
    if (P^ = #13) and
       (P[1] = #10) then
      inc(P, 2)
    else
    begin
      Error := teExpectEol;
      exit;
    end;
  end;
  result := true;
end;

function TTomlParser.ParseEscape(Multi: boolean): boolean;
var
  s: PUtf8Char;
  c: AnsiChar;
  n, h, u: cardinal;
begin
  result := false;
  Error := teInvalidEscape; // reset to teNone on success
  s := P + 1; // P^ = '\'
  c := s^;
  n := 0;
  case c of
    'b':
      c := #8;
    't':
      c := #9;
    'n':
      c := #10;
    'f':
      c := #12;
    'r':
      c := #13;
    'e':
      c := #27;
    '"',
    '\':
      ;
    'x':
      n := 2;
    'u':
      n := 4;
    'U':
      n := 8;
    ' ',
    #9,
    #10,
    #13:
      begin
        // a line ending backslash trims all following spaces and line feeds
        if not Multi then
          exit;
        while (s^ = ' ') or
              (s^ = #9) do
          inc(s);
        if s^ = #13 then
          inc(s);
        if s^ <> #10 then
          exit;
        repeat
          inc(s);
          if (s^ = #13) and
             (s[1] = #10) then
            inc(s);
        until (s^ <> ' ') and
              (s^ <> #9) and
              (s^ <> #10);
        P := s;
        Error := teNone;
        result := true;
        exit;
      end;
  else
    exit;
  end;
  inc(s);
  if n = 0 then
    Temp.Add(c)
  else
  begin
    u := 0;
    repeat
      h := ConvertHexToBin[s^];
      if h > 15 then
        exit;
      u := (u shl 4) or h;
      inc(s);
      dec(n);
    until n = 0;
    if u = 0 then
      u := ord('?') // \u0000 is not supported, as with our JSON parser
    else if (u > $10ffff) or
            ((u >= $d800) and
             (u <= $dfff)) then
      exit; // not a Unicode scalar value
    Temp.Size := Temp.Size + Ucs4ToUtf8(u, Temp.Prepare(4));
  end;
  P := s;
  Error := teNone;
  result := true;
end;

function TTomlParser.ParseString(AllowMulti: boolean; out Text: PUtf8Char;
  out Len: PtrInt): boolean;
var
  s, txt: PUtf8Char;
  tab: PTomlCharsLookup;
  quote, c: AnsiChar;
  stop: TTomlChar;
  multi, unescaped: boolean;
  n: PtrInt;
begin
  result := false;
  s := P;
  quote := s^; // " or '
  stop := tcLiteralEnd;
  if quote = '"' then
    stop := tcBasicEnd;
  multi := (s[1] = quote) and
           (s[2] = quote);
  if multi then
  begin
    if not AllowMulti then
    begin
      Error := teInvalidKey;
      exit;
    end;
    inc(s, 3);
    if s^ = #10 then // a line feed just after the opening quotes is trimmed
      inc(s)
    else if (s^ = #13) and
            (s[1] = #10) then
      inc(s, 2);
  end
  else
    inc(s);
  txt := s;
  unescaped := false;
  tab := @TOML_CHARS;
  repeat
    while not (stop in tab[s^]) do
      inc(s);
    c := s^;
    if c = quote then
    begin
      if not multi then
        break;
      n := 1;
      while s[n] = quote do
        inc(n);
      if n < 3 then
      begin
        inc(s, n); // one or two quotes are plain text
        continue;
      end;
      if n <= 5 then
      begin
        inc(s, n - 3); // up to two quotes just before the closing quotes
        break;
      end;
    end
    else if c = '\' then
    begin
      // need to unescape into Temp: the input buffer is read-only
      if not unescaped then
      begin
        unescaped := true;
        Temp.Size := 0;
      end;
      Temp.Add(txt, s - txt);
      P := s;
      if not ParseEscape(multi) then
        exit;
      s := P;
      txt := s;
      continue;
    end
    else if multi then
      if c = #10 then
      begin
        inc(s);
        continue;
      end
      else if (c = #13) and
              (s[1] = #10) then
      begin
        inc(s, 2);
        continue;
      end;
    P := s; // control char, end of input, or too many quotes
    Error := teInvalidString;
    exit;
  until false;
  if unescaped then
  begin
    Temp.Add(txt, s - txt);
    Text := Temp.Buffer;
    Len := Temp.Size;
  end
  else
  begin
    Text := txt; // most common case: no escape, so no copy
    Len := s - txt;
  end;
  if multi then
    inc(s, 3)
  else
    inc(s);
  P := s;
  result := true;
end;

function TTomlParser.ParseKey(out Text: PUtf8Char; out Len: PtrInt): boolean;
var
  s: PUtf8Char;
begin
  result := false;
  s := P;
  if tcBare in TOML_CHARS[s^] then
  begin
    repeat
      inc(s);
    until not (tcBare in TOML_CHARS[s^]);
    Text := P;
    Len := s - P;
    P := s;
  end
  else if (s^ = '"') or
          (s^ = '''') then
  begin
    if not ParseString({multi=}false, Text, Len) then
      exit;
    if Len = 0 then
    begin
      Error := teVoidKey; // "" = 1 is valid TOML, but not for a TDocVariant
      exit;
    end;
  end
  else
  begin
    Error := teInvalidKey;
    exit;
  end;
  result := true;
end;

function TTomlParser.Enter(var Tab: PtrInt; Name: PUtf8Char; Len: PtrInt;
  Header: boolean): boolean;
const
  KIND: array[boolean] of TTomlTableKind = (ttkDotted, ttkImplicit);
var
  ndx: PtrInt;
  v: PVarData;
  t: PTomlTable;
begin
  ndx := Tables[Tab].Doc.GetValueIndex(Name, Len, {casesensitive=}true);
  if ndx < 0 then
  begin
    Tab := NewChild(Tab, Name, Len, KIND[Header]);
    result := Tab >= 0;
    exit;
  end;
  result := false;
  v := @Tables[Tab].Doc.Values[ndx];
  if v^.VType <> TOML_LINK then
  begin
    Error := teDuplicateKey; // a value, an inline table or a static array
    exit;
  end;
  ndx := v^.VInteger;
  t := @Tables[ndx];
  if Header then
  begin
    // [a.b.c] can go through any kind of table
    if t^.Kind = ttkArray then // within the last table of this array
      ndx := PVarData(@t^.Doc.Values[t^.Doc.Count - 1])^.VInteger;
  end
  // a.b.c = can only go through a table without any [header] of its own
  else if t^.Kind = ttkImplicit then
    t^.Kind := ttkDotted
  else if t^.Kind <> ttkDotted then
  begin
    Error := teDuplicateTable;
    exit;
  end;
  Tab := ndx;
  result := true;
end;

function TTomlParser.ParseKeyPath(var Tab: PtrInt; Header: boolean;
  out Text: PUtf8Char; out Len: PtrInt): boolean;
begin
  result := false;
  repeat
    if not ParseKey(Text, Len) then
      exit;
    while (P^ = ' ') or
          (P^ = #9) do
      inc(P);
    if P^ <> '.' then
      break;
    repeat
      inc(P);
    until (P^ <> ' ') and
          (P^ <> #9);
    // Text/Len may be in Temp: use it before parsing the next key
    if not Enter(Tab, Text, Len, Header) then
      exit;
  until false;
  result := true;
end;

function TTomlParser.ParseKeyValue(Tab: PtrInt): boolean;
var
  name: PUtf8Char;
  len: PtrInt;
  d: PDocVariantData;
  v: PVariant;
begin
  result := false;
  if not ParseKeyPath(Tab, {header=}false, name, len) then
    exit;
  if P^ <> '=' then
  begin
    Error := teMissingEqual;
    exit;
  end;
  d := @Tables[Tab].Doc;
  if d^.GetValueIndex(name, len, {casesensitive=}true) >= 0 then
  begin
    Error := teDuplicateKey;
    exit;
  end;
  v := d^.NewItem(name, len); // set before the value may overwrite Temp
  repeat
    inc(P);
  until (P^ <> ' ') and
        (P^ <> #9);
  // v^ is stable: its table won't change, even if Tables[] is reallocated
  result := ParseValue(pointer(v), Tables[Tab].Depth);
end;

function TTomlParser.ParseHeader: boolean;
const
  KIND: array[boolean] of TTomlTableKind = (ttkHeader, ttkArray);
var
  name: PUtf8Char;
  len, tab, ndx: PtrInt;
  arr: boolean;
  v: PVarData;
  t: PTomlTable;
begin
  result := false;
  inc(P); // P^ = '['
  arr := P^ = '[';
  if arr then
    inc(P);
  while (P^ = ' ') or
        (P^ = #9) do
    inc(P);
  tab := 0; // from root
  if not ParseKeyPath(tab, {header=}true, name, len) then
    exit;
  if (P^ <> ']') or
     (arr and
      (P[1] <> ']')) then
  begin
    Error := teInvalidTable;
    exit;
  end;
  inc(P, 1 + ord(arr));
  ndx := Tables[tab].Doc.GetValueIndex(name, len, {casesensitive=}true);
  if ndx < 0 then
    ndx := NewChild(tab, name, len, KIND[arr])
  else
  begin
    v := @Tables[tab].Doc.Values[ndx];
    if v^.VType <> TOML_LINK then
    begin
      Error := teDuplicateKey; // a value, an inline table or a static array
      exit;
    end;
    ndx := v^.VInteger;
    t := @Tables[ndx];
    if arr then
    begin
      if t^.Kind <> ttkArray then
      begin
        Error := teDuplicateTable;
        exit;
      end;
    end
    else if t^.Kind = ttkImplicit then
      t^.Kind := ttkHeader // only once
    else
    begin
      Error := teDuplicateTable;
      exit;
    end;
  end;
  if arr and
     (ndx >= 0) then
    ndx := NewChild(ndx, nil, 0, ttkHeader); // append a new table
  if ndx < 0 then
    exit; // too much nesting
  Current := ndx;
  result := true;
end;

function TTomlParser.ParseRadix(Dest: PVarData): boolean;
var
  s: PUtf8Char;
  bits, max, h: cardinal;
  v: Int64;
begin
  result := false;
  case P[1] of
    'x':
      bits := 4;
    'o':
      bits := 3;
  else
    bits := 1; // 'b'
  end;
  max := 1 shl bits;
  s := P + 2;
  v := 0;
  repeat // digit *( digit / "_" digit )
    h := ConvertHexToBin[s^];
    if h >= max then
    begin
      Error := teInvalidNumber;
      exit;
    end;
    if v shr (63 - bits) <> 0 then
    begin
      Error := teIntegerOverflow; // 0x 0o 0b have no sign: up to 2^63 - 1
      exit;
    end;
    v := (v shl bits) or h;
    inc(s);
    if s^ = '_' then
      inc(s)
    else if ConvertHexToBin[s^] >= max then
      break;
  until false;
  P := s;
  if v <= 999999999 then
  begin
    Dest^.VType := varInteger; // same as GetNumericVariantFromJson()
    Dest^.VInteger := v;
  end
  else
  begin
    Dest^.VType := varInt64;
    Dest^.VInt64 := v;
  end;
  result := true;
end;

function TTomlParser.ParseDateTime(Dest: PVarData): boolean;
var
  s: PUtf8Char;
begin
  // JSON has no date/time: keep the text, as written, with no validation
  s := P;
  repeat
    inc(s);
    if (s^ = ' ') and
       (s - P = 10) and // a full-date may be followed by a space and a time
       (s[1] in ['0' .. '9']) and
       (s[2] in ['0' .. '9']) and
       (s[3] = ':') then
      inc(s);
  until not (s^ in ['0' .. '9', '-', ':', '.', '+', 'T', 't', 'Z', 'z']);
  Dest^.VType := varString;
  FastSetString(RawUtf8(Dest^.VAny), P, s - P);
  P := s;
  result := true;
end;

// copy DIGIT *( DIGIT / "_" DIGIT ) with no underscore
function TomlDigits(var s, d: PUtf8Char; dmax: PUtf8Char): boolean;
var
  c: AnsiChar;
begin
  result := false;
  repeat
    c := s^;
    if (c < '0') or
       (c > '9') or
       (d >= dmax) then
      exit;
    d^ := c;
    inc(d);
    inc(s);
    c := s^;
    if c = '_' then
      inc(s) // should be followed by a digit
    else if (c < '0') or
            (c > '9') then
      break;
  until false;
  result := true;
end;

function TTomlParser.ParseNumber(Dest: PVarData): boolean;
var
  s, d, dmax: PUtf8Char;
  c: AnsiChar;
  neg, float: boolean;
  tmp: TByteToAnsiChar;
begin
  s := P;
  c := s^;
  if c in ['0' .. '9'] then
    if (s[1] in ['0' .. '9']) and
       ((s[2] = ':') or
        ((s[2] in ['0' .. '9']) and
         (s[3] in ['0' .. '9']) and
         (s[4] = '-'))) then
    begin
      result := ParseDateTime(Dest); // DD: or DDDD-
      exit;
    end
    else if (c = '0') and
            (s[1] in ['x', 'o', 'b']) then
    begin
      result := ParseRadix(Dest);
      exit;
    end;
  result := false;
  neg := c = '-';
  if neg or
     (c = '+') then
  begin
    inc(s);
    c := s^;
  end;
  if (c = 'i') or
     (c = 'n') then
  begin
    // special-float = [ minus / plus ] ( inf / nan )
    if (c = 'i') and
       (s[1] = 'n') and
       (s[2] = 'f') then
      if neg then
        Dest^.VDouble := NegInfinity
      else
        Dest^.VDouble := Infinity
    else if (c = 'n') and
            (s[1] = 'a') and
            (s[2] = 'n') then
      Dest^.VDouble := NaN
    else
    begin
      Error := teInvalidValue;
      exit;
    end;
    Dest^.VType := varDouble;
    P := s + 3;
    result := true;
    exit;
  end;
  if not (c in ['0' .. '9']) then
  begin
    Error := teInvalidValue; // not a value at all
    exit;
  end;
  // validate the TOML syntax, and copy it as JSON: no + nor _
  Error := teInvalidNumber; // reset to teNone on success
  if (c = '0') and
     (s[1] in ['0' .. '9', '_']) then
    exit; // no leading zero
  d := @tmp;
  dmax := @tmp[high(tmp) - 4];
  if neg then
  begin
    d^ := '-';
    inc(d);
  end;
  if not TomlDigits(s, d, dmax) then
    exit;
  float := false;
  if s^ = '.' then
  begin
    float := true;
    d^ := '.';
    inc(d);
    inc(s);
    if not TomlDigits(s, d, dmax) then
      exit;
  end;
  if (s^ = 'e') or
     (s^ = 'E') then
  begin
    float := true;
    d^ := 'E';
    inc(d);
    inc(s);
    if (s^ = '+') or
       (s^ = '-') then
    begin
      d^ := s^;
      inc(d);
      inc(s);
    end;
    if not TomlDigits(s, d, dmax) then
      exit;
  end;
  d^ := #0;
  P := s;
  // convert as the JSON parser does
  s := GetNumericVariantFromJson(@tmp, Dest^, AllowDouble);
  if (s <> nil) and
     ((Dest^.VType = varInteger) or
      (Dest^.VType = varInt64)) then
  begin
    if float then
      // e.g. 0.0 or 1e2: a TOML float should stay a float
      if AllowDouble then
      begin
        if Dest^.VType = varInteger then
          Dest^.VDouble := Dest^.VInteger
        else
          Dest^.VDouble := Dest^.VInt64;
        Dest^.VType := varDouble;
      end
      else
        s := nil; // as text
  end
  else if not float then
  begin
    Error := teIntegerOverflow;
    exit;
  end
  else if (s = nil) and
          AllowDouble then
    exit; // out of the double range
  if s = nil then
  begin
    // without dvoAllowDoubleValue, a double is stored as text, as with JSON
    Dest^.VInt64 := 0;
    Dest^.VType := varString;
    FastSetString(RawUtf8(Dest^.VAny), @tmp, d - PUtf8Char(@tmp));
  end;
  Error := teNone;
  result := true;
end;

function TTomlParser.ParseArray(Dest: PVarData; Depth: integer): boolean;
begin
  result := false;
  if Depth = TOML_MAX_DEPTH then
  begin
    Error := teTooMuchNesting;
    exit;
  end;
  inc(Depth); // of this array
  inc(P); // P^ = '['
  PCardinal(Dest)^ := DocType[true]; // fast Init() of this static array
  repeat
    if not SkipLines then
      exit;
    if P^ = ']' then
      break;
    // Dest^ is stable: its own table or array won't change until we finish
    if not ParseValue(pointer(PDocVariantData(Dest)^.NewItem()), Depth) or
       not SkipLines then
      exit;
    if P^ = ',' then
      inc(P)
    else if P^ <> ']' then
    begin
      Error := teInvalidArray;
      exit;
    end;
  until false;
  inc(P);
  result := true;
end;

function TTomlParser.ParseInlineTable(Dest: PVarData; Depth: integer): boolean;
var
  first: PtrInt;
begin
  result := false;
  if Depth = TOML_MAX_DEPTH then
  begin
    Error := teTooMuchNesting;
    exit;
  end;
  inc(P); // P^ = '{'
  // use Tables[] during the parsing, to track the tables of any dotted key
  first := NewTable(ttkHeader, Depth + 1);
  repeat
    if not SkipLines then
      exit;
    if P^ = '}' then
      break;
    if not ParseKeyValue(first) or
       not SkipLines then
      exit;
    if P^ = ',' then
      inc(P)
    else if P^ <> '}' then
    begin
      Error := teInvalidInlineTable;
      exit;
    end;
  until false;
  inc(P);
  // an inline table is complete and frozen once closed: no need of Tables[]
  Resolve(first + 1);
  Dest^ := PVarData(@Tables[first].Doc)^;
  ZeroFill(@Tables[first].Doc);
  TableCount := first;
  result := true;
end;

function TTomlParser.ParseValue(Dest: PVarData; Depth: integer): boolean;
var
  text: PUtf8Char;
  len: PtrInt;
begin
  // Dest^ is a new slot, so is filled with zeros, within a Depth container
  result := false;
  case P^ of
    '"',
    '''':
      if ParseString({multi=}true, text, len) then
      begin
        Dest^.VType := varString;
        FastSetString(RawUtf8(Dest^.VAny), text, len);
        result := true;
      end;
    '[':
      result := ParseArray(Dest, Depth);
    '{':
      result := ParseInlineTable(Dest, Depth);
    't':
      if (P[1] = 'r') and
         (P[2] = 'u') and
         (P[3] = 'e') then
      begin
        Dest^.VType := varBoolean;
        Dest^.VInteger := ord(true);
        inc(P, 4);
        result := true;
      end
      else
        Error := teInvalidValue;
    'f':
      if (P[1] = 'a') and
         (P[2] = 'l') and
         (P[3] = 's') and
         (P[4] = 'e') then
      begin
        Dest^.VType := varBoolean;
        inc(P, 5);
        result := true;
      end
      else
        Error := teInvalidValue;
  else
    result := ParseNumber(Dest); // integer, float, date or time
  end;
end;

function TTomlParser.Parse(const Toml: RawUtf8; var Doc: TDocVariantData;
  Options: TDocVariantOptions): boolean;
begin
  P := pointer(Toml);
  Start := P;
  TableCount := 0;
  Current := 0;
  DocType[false] := _VType(Options, dvObject);
  DocType[true] := _VType(Options, dvArray);
  AllowDouble := dvoAllowDoubleValue in Options;
  Error := teNone;
  NewTable(ttkHeader, 0); // Tables[0] is the root
  if P <> nil then
    if not IsValidUtf8NotVoid(P, length(Toml)) then
      // so that #0 is always the end of input, and no parser check is needed
      Error := teInvalidUtf8
    else
    begin
      if (PByteArray(P)[0] = $ef) and
         (PByteArray(P)[1] = $bb) and
         (PByteArray(P)[2] = $bf) then
        inc(P, 3); // ignore any UTF-8 BOM
      Temp.Init;
      repeat
        while (P^ = ' ') or
              (P^ = #9) do
          inc(P);
        case P^ of
          #0:
            break;
          #10,
          #13,
          '#':
            ; // void line or comment
          '[':
            if not ParseHeader then
              break;
        else
          if not ParseKeyValue(Current) then
            break;
        end;
      until not ParseEol;
      Temp.Store.Done;
    end;
  result := Error = teNone;
  if not result then
    exit; // Tables[] will be released with this parser instance
  Resolve(1);
  PVarData(@Doc)^ := PVarData(@Tables[0].Doc)^;
  ZeroFill(@Tables[0].Doc);
end;

procedure TTomlParser.ErrorMessage(var Msg: RawUtf8);
var
  s: PUtf8Char;
  line: integer;
begin
  line := 1;
  s := Start;
  while s < P do
  begin
    if s^ = #10 then
      inc(line);
    inc(s);
  end;
  FormatUtf8('TOML error at line %: %', [line, TOML_ERROR[Error]], Msg);
end;


{ TTomlWriter }

type
  // TDocVariant to TOML 1.1 serializer
  {$ifdef USERECORDWITHMETHODS}
  TTomlWriter = record
  {$else}
  TTomlWriter = object
  {$endif USERECORDWITHMETHODS}
  private
    W: TJsonWriter;
    Level: integer; // nesting of the current table, or of nested inline values
    Keys: integer;  // number of names in Path[]
    Path: array[0 .. TOML_MAX_DEPTH - 1] of PRawUtf8;
    procedure AddString(Text: PUtf8Char; Len: PtrInt);
    procedure AddKey(const Name: RawUtf8);
    procedure AddHeader(TableArray: boolean);
    procedure AddFloat(v: PVarData);
    procedure AddValue(v: PVarData);
    procedure AddTable(const dv: TDocVariantData);
  end;

// follow any varVariantByRef, and return nil for null or a void TDocVariant
function TomlValue(v: PVarData): PVarData;
var
  vt: cardinal;
begin
  result := v;
  while result <> nil do
  begin
    vt := result^.VType;
    if vt <> varVariantByRef then
    begin
      if vt <= varNull then
        result := nil
      else if vt = DocVariantVType then
        if PDocVariantData(result)^.Kind = dvUndefined then
          result := nil;
      exit;
    end;
    result := result^.VPointer;
  end;
end;

// true if v, as returned by TomlValue(), is to be written as [table] or
// [[array of tables]], i.e. is an object, or a non-void array of objects only
function TomlIsTable(v: PVarData): boolean;
var
  dv: PDocVariantData;
  item: PVariant;
  n: integer;
begin
  result := false;
  if cardinal(v^.VType) <> DocVariantVType then
    exit;
  if not PDocVariantData(v)^.IsArray then
  begin
    result := true;
    exit;
  end;
  n := PDocVariantData(v)^.Count;
  if n = 0 then
    exit;
  item := pointer(PDocVariantData(v)^.Values);
  repeat
    v := TomlValue(pointer(item));
    if v = nil then
      exit; // AddValue will reject a null array item
    if cardinal(v^.VType) <> DocVariantVType then
      exit;
    dv := pointer(v);
    if not dv^.IsObject then
      exit;
    inc(item);
    dec(n);
  until n = 0;
  result := true;
end;

procedure TTomlWriter.AddString(Text: PUtf8Char; Len: PtrInt);
var
  del: PUtf8Char;
begin
  // JSON escapes are valid in a TOML "basic" string - but for DEL
  W.Add('"');
  while Len > 0 do
  begin
    del := PosChar(Text, Len, #127);
    if del = nil then
    begin
      W.AddJsonEscape(Text, Len);
      break;
    end;
    if del <> Text then
      W.AddJsonEscape(Text, del - Text);
    W.AddShorter('\u007F');
    inc(del);
    dec(Len, del - Text);
    Text := del;
  end;
  W.Add('"');
end;

procedure TTomlWriter.AddKey(const Name: RawUtf8);
var
  s: PUtf8Char;
begin
  s := pointer(Name);
  if s <> nil then
    while tcBare in TOML_CHARS[s^] do
      inc(s);
  if (s <> nil) and
     (s - PUtf8Char(pointer(Name)) = length(Name)) then
    W.AddNoJsonEscape(pointer(Name), length(Name)) // bare key
  else
    AddString(pointer(Name), length(Name));
end;

procedure TTomlWriter.AddHeader(TableArray: boolean);
var
  i: PtrInt;
begin
  if W.TextLength <> 0 then
    W.Add(#10); // void line before each [path] or [[path]]
  W.Add('[');
  if TableArray then
    W.Add('[');
  for i := 0 to Keys - 1 do
  begin
    if i <> 0 then
      W.Add('.');
    AddKey(Path[i]^);
  end;
  if TableArray then
    W.Add(']');
  W.Add(']', #10);
end;

const
  TOML_NAN: array[TFloatNan] of TShort8 = (
    '', 'nan', 'inf', '-inf');

procedure TTomlWriter.AddFloat(v: PVarData);
var
  tmp: ShortString;
  d: double;
  fn: TFloatNan;
  i: PtrInt;
begin
  if v^.VType = varCurrency then
  begin
    W.AddCurr64(@v^.VInt64);
    if v^.VInt64 mod 10000 = 0 then
      W.AddShorter('.0'); // a TOML float has a fraction or an exponent
    exit;
  end;
  if v^.VType = varSingle then
    d := v^.VSingle
  else
    d := v^.VDouble;
  DoubleToShort(@tmp, d);
  fn := ShortToFloatNan(tmp); // comparing d may raise EInvalidOp on nan
  if fn <> fnNumber then
  begin
    W.AddShorter(TOML_NAN[fn]);
    exit;
  end;
  W.AddShort(tmp);
  for i := 1 to ord(tmp[0]) do
    if tmp[i] in ['.', 'e', 'E'] then
      exit;
  W.AddShorter('.0'); // a TOML float has a fraction or an exponent
end;

procedure TTomlWriter.AddValue(v: PVarData);
var
  dv: PDocVariantData;
  item, value: PVarData;
  i: PtrInt;
  n: integer;
  vt: cardinal;
  tmp: TTempUtf8;
begin
  v := TomlValue(v);
  if v = nil then
    ETomlException.RaiseU(
      'VariantToToml: TOML has no null to store in an array');
  vt := v^.VType;
  if vt <> DocVariantVType then
  begin
    case vt of
      varBoolean:
        if v^.VBoolean then
          W.AddShorter('true')
        else
          W.AddShorter('false');
      varSmallint,
      varInteger,
      varShortInt,
      varByte,
      varWord,
      varLongWord,
      varInt64:
        W.AddVariant(PVariant(v)^, twNone);
      varWord64:
        if v^.VInt64 >= 0 then
          W.Add(v^.VInt64)
        else // a TOML integer is a signed 64-bit value
          ETomlException.RaiseU(
            'VariantToToml: integer does not fit in signed 64-bit');
      varSingle,
      varDouble,
      varCurrency:
        AddFloat(v);
      varString: // in a TDocVariant, varString are usually RawUtf8
        AddString(v^.VAny, length(RawUtf8(v^.VAny)));
    else
      begin // e.g. varOleStr or varDate as text
        VariantToTempUtf8(PVariant(v)^, tmp);
        AddString(tmp.Text, tmp.Len);
        TempUtf8Done(tmp);
      end;
    end;
    exit;
  end;
  if Level = TOML_MAX_DEPTH then
    ETomlException.RaiseU('VariantToToml: too much nesting');
  inc(Level);
  dv := pointer(v);
  item := pointer(dv^.Values);
  n := 0;
  if dv^.IsArray then
  begin
    // static array = [v1, v2]
    W.Add('[');
    for i := 1 to dv^.Count do
    begin
      if n <> 0 then
        W.AddShorter(', ');
      inc(n);
      AddValue(item);
      inc(PVariant(item));
    end;
    W.Add(']');
  end
  else
  begin
    // inline table = { k1 = v1, k2 = v2 }
    W.Add('{');
    for i := 0 to dv^.Count - 1 do
    begin
      value := TomlValue(item);
      if value <> nil then // a null member is just skipped
      begin
        if n <> 0 then
          W.Add(',');
        inc(n);
        W.Add(' ');
        AddKey(dv^.Names[i]);
        W.AddShorter(' = ');
        AddValue(value);
      end;
      inc(PVariant(item));
    end;
    if n <> 0 then
      W.Add(' ');
    W.Add('}');
  end;
  dec(Level);
end;

procedure TTomlWriter.AddTable(const dv: TDocVariantData);
var
  v: PVarData;
  sub: PDocVariantData;
  item: PVariant;
  i, j, n: PtrInt;
  tables: boolean;
begin
  // 1. key = value lines, with their arrays and inline tables
  tables := false;
  for i := 0 to dv.Count - 1 do
  begin
    v := TomlValue(@dv.Values[i]);
    if v = nil then
      continue; // a null member is just skipped
    if TomlIsTable(v) then
    begin
      tables := true; // should be written after all values
      continue;
    end;
    AddKey(dv.Names[i]);
    W.AddShorter(' = ');
    AddValue(v);
    W.Add(#10);
  end;
  if not tables then
    exit;
  // 2. nested objects as [path], and arrays of objects as [[path]]
  for i := 0 to dv.Count - 1 do
  begin
    v := TomlValue(@dv.Values[i]);
    if (v = nil) or
       not TomlIsTable(v) then
      continue;
    sub := pointer(v);
    n := 1 + ord(sub^.IsArray); // an array of tables, then each of its tables
    inc(Level, n);
    if Level > TOML_MAX_DEPTH then
      ETomlException.RaiseU('VariantToToml: too much nesting');
    Path[Keys] := @dv.Names[i];
    inc(Keys);
    if n = 1 then
    begin
      AddHeader({array=}false);
      AddTable(sub^);
    end
    else
    begin
      item := pointer(sub^.Values);
      for j := 1 to sub^.Count do
      begin
        AddHeader({array=}true);
        AddTable(PDocVariantData(TomlValue(pointer(item)))^);
        inc(item);
      end;
    end;
    dec(Keys);
    dec(Level, n);
  end;
end;


function TryTomlToVariant(const Toml: RawUtf8; out Doc: TDocVariantData;
  Options: TDocVariantOptions; ErrorMsg: PRawUtf8): boolean;
var
  parser: TTomlParser;
begin
  ZeroFill(@Doc); // "out Doc" did release it
  result := parser.Parse(Toml, Doc, Options);
  if not result and
     (ErrorMsg <> nil) then
    parser.ErrorMessage(ErrorMsg^);
end;

procedure TomlToVariant(const Toml: RawUtf8; out Doc: TDocVariantData;
  Options: TDocVariantOptions);
var
  msg: RawUtf8;
begin
  if not TryTomlToVariant(Toml, Doc, Options, @msg) then
    ETomlException.RaiseU(msg);
end;

function TomlToJson(const Toml: RawUtf8): RawUtf8;
var
  doc: TDocVariantData;
begin
  if TryTomlToVariant(Toml, doc) then
    result := doc.ToJson
  else
    FastAssignNew(result);
end;

function VariantToToml(const Doc: variant): RawUtf8;
var
  writer: TTomlWriter;
  dv: PDocVariantData;
  tmp: TTextWriterStackBuffer;
begin
  if not _Safe(Doc, dv) or
     not dv^.IsObject then
    ETomlException.RaiseU('VariantToToml: TOML root should be an object');
  writer.Level := 0;
  writer.Keys := 0;
  writer.W := TJsonWriter.CreateOwnedStream(tmp);
  try
    writer.AddTable(dv^);
    writer.W.SetText(result);
  finally
    writer.W.Free;
  end;
end;

function JsonToToml(const Json: RawUtf8;
  DocOptions: TDocVariantOptions): RawUtf8;
var
  doc: TDocVariantData;
begin
  if doc.InitJson(Json, DocOptions) then
    result := VariantToToml(variant(doc))
  else
    FastAssignNew(result);
end;

function IsTomlFileName(const FileName: TFileName): boolean;
begin
  result := SameExt(FileName, ['toml'], {withoutdot=}true) >= 0;
end;


{ ************* CSV Input to JSON }

type
  TCsvFieldEnd = (
    cfeColumn,
    cfeRow,
    cfeEnd,
    cfeInvalid);

function CsvReadField(var P: PUtf8Char; Separator: AnsiChar;
  var Field: TSynTempAdder): TCsvFieldEnd;
var
  first: PUtf8Char;
begin
  result := cfeInvalid;
  Field.Size := 0;
  if P^ = '"' then
  begin
    inc(P);
    repeat
      first := P;
      while not (P^ in [#0, '"']) do
        inc(P);
      Field.Add(first, P - first);
      if P^ = #0 then
        exit;
      inc(P);
      if P^ <> '"' then
        break;
      Field.Add('"');
      inc(P);
    until false;
    if (P^ <> Separator) and
       not (P^ in [#0, #10, #13]) then
      exit;
  end
  else
  begin
    first := P;
    while (P^ <> Separator) and
          not (P^ in [#0, #10, #13]) do
    begin
      if P^ = '"' then
        exit;
      inc(P);
    end;
    Field.Add(first, P - first);
  end;
  if P^ = Separator then
  begin
    inc(P);
    result := cfeColumn;
  end
  else if P^ = #0 then
    result := cfeEnd
  else
  begin
    if P^ = #13 then
    begin
      inc(P);
      if P^ = #10 then
        inc(P);
    end
    else
      inc(P);
    result := cfeRow;
  end;
end;

function CsvToJson(Csv: PUtf8Char; W: TJsonWriter;
  Separator: AnsiChar): TCsvError;
var
  names: TRawUtf8DynArray;
  field: TSynTempAdder;
  ending: TCsvFieldEnd;
  n, i, j: PtrInt;
  first: boolean;
begin
  result := ceInvalidDelimiter;
  if (Separator <> #9) and
     ((Separator < ' ') or
      (Separator >= #127) or
      (Separator = '"')) then
    exit;
  result := ceNoInput;
  if (Csv = nil) or
     (Csv^ = #0) then
    exit;
  n := 0;
  names := nil;
  field.Init;
  try
    // retain the header only; every data cell reuses the temporary buffer
    repeat
      result := ceInvalidQuote;
      ending := CsvReadField(Csv, Separator, field);
      if ending = cfeInvalid then
        exit;
      result := ceInvalidHeader;
      if field.Size = 0 then
        exit;
      for i := 0 to n - 1 do
        if (length(names[i]) = field.Size) and
           CompareMem(pointer(names[i]), field.Buffer, field.Size) then
          exit;
      if n = length(names) then
        SetLength(names, NextGrow(n));
      FastSetString(names[n], field.Buffer, field.Size);
      inc(n);
    until ending <> cfeColumn;
    W.AddDirect('[');
    first := true;
    while Csv^ <> #0 do
    begin
      if not first then
        W.AddDirect(',');
      first := false;
      W.AddDirect('{');
      j := 0;
      repeat
        result := ceInvalidQuote;
        ending := CsvReadField(Csv, Separator, field);
        if ending = cfeInvalid then
          exit;
        result := ceColumnCount;
        if j >= n then
          exit;
        if j <> 0 then
          W.AddDirect(',');
        W.AddJsonString(names[j]);
        W.AddDirect(':', '"');
        if field.Size <> 0 then
          W.AddJsonEscape(field.Buffer, field.Size);
        W.AddDirect('"');
        inc(j);
      until ending <> cfeColumn;
      if j <> n then
        exit;
      W.AddDirect('}');
    end;
    W.AddDirect(']');
    result := ceNone;
  finally
    field.Store.Done;
  end;
end;

function CsvToJson(const Csv: RawUtf8; out Json: RawUtf8;
  Separator: AnsiChar): TCsvError;
var
  W: TJsonWriter;
  temp: TTextWriterStackBuffer;
begin
  Json := '';
  result := ceEmbeddedNul;
  if ByteScanIndex(pointer(Csv), length(Csv), 0) >= 0 then
    exit;
  W := TJsonWriter.CreateOwnedStream(temp);
  try
    result := CsvToJson(pointer(Csv), W, Separator);
    if result = ceNone then
      W.SetText(Json);
  finally
    W.Free;
  end;
end;


{ ************* Relational Markdown and CSV Tables from JSON or TDocVariant }

type
  TTableRowKind = (
    trkScalar,
    trkObject,
    trkJson);

  TTableSchema = class;
  TTableData = class;

  TTableField = record
    ColumnName: RawUtf8;
    Kind: TDocVariantKind;
    ValueType: TVarType;
    Column: integer;
    Seen: integer;
    Objects: TTableSchema;
    Child: TTableData;
  end;
  PTableField = ^TTableField;

  // scalar field metadata shares arrays; only nested objects need a schema
  TTableSchema = class
  public
    Names: TRawUtf8DynArray;
    Fields: array of TTableField;
    Count: integer;
    Samples: integer;
    destructor Destroy; override;
    function Find(const Name: RawUtf8): PTableField;
    function Add(const Name, Prefix: RawUtf8): PTableField;
  end;

  TTableSourceRow = record
    Value: PVarData; // borrowed until VariantToTables returns
    ParentID: TID;
    ArrayIndex: integer;
  end;
  PTableSourceRow = ^TTableSourceRow;

  TTableData = class
  public
    Info: TTableInfo;
    Next: TTableData; // non-owning, parent-before-child emission order
    Field: TTableField;
    Rows: array of TTableSourceRow;
    Count: integer;
    ColumnCount: integer;
    Depth: integer;
    Kind: TTableRowKind;
    ArrayRows: boolean;
    constructor Create(aParent: TTableData; const Name: RawUtf8;
      aDepth: integer; aArrayRows: boolean);
    destructor Destroy; override;
    procedure AddRow(Value: PVarData; ParentID: TID; ArrayIndex: integer);
    procedure AddArray(Value: PDocVariantData; ParentID: TID);
  end;

  TTableExport = class
  protected
    fRoot: TTableData;
    fLast: TTableData;
    fOptions: TTableOptions;
    fResult: TTableResult;
    fHasJson: boolean;
    fRemarks: integer;
    fInfo: RawUtf8;
    fOnWrite: TOnTableWrite;
    fJson: TJsonWriter;
    fTable: TTableData;
    function Message(const Text, Field: RawUtf8): RawUtf8;
    function Fail(Code: TTableResult; const Text: RawUtf8;
      const Field: RawUtf8 = ''): boolean;
    procedure FailTable(Code: TTableResult; const Text, TablePrefix, TableName: RawUtf8);
    procedure Remark(const Text: RawUtf8; const Field: RawUtf8 = '');
    function MergeField(var Field: TTableField; Value: PVarData;
      Kind: TDocVariantKind = dvUndefined): boolean;
    function DiscoverObject(Table: TTableData; var Field: TTableField;
      Value: PDocVariantData; ID: TID; Depth: integer): boolean;
    procedure Columns(Table: TTableData; var Field: TTableField);
    function DiscoverChildren(var Field: TTableField): boolean;
    function Discover(Table: TTableData): boolean;
    procedure FillRow(var Field: TTableField; Value: PVarData;
      var Values: TRawUtf8DynArray);
    procedure WriteTable(Table: TTableData);
  public
    destructor Destroy; override;
    function Run(const Doc: variant; const OnWrite: TOnTableWrite;
      Options: TTableOptions; const RootName: RawUtf8;
      out Info: RawUtf8): TTableResult;
  end;

const
  TABLE_MAX_REMARKS = 16;

function TableEscapeName(const Name: RawUtf8): RawUtf8;
var
  tmp: TSynTempAdder;
  p, first, last: PUtf8Char;
begin
  tmp.Init;
  try
    p := pointer(Name);
    last := p + length(Name);
    while p < last do
    begin
      first := p;
      while (p < last) and
            not (p^ in [#0..#31, #127, '.', '\', '[', ']']) do
        inc(p);
      tmp.Add(first, p - first);
      if p = last then
        break;
      if p^ in [#0..#31, #127] then
      begin
        tmp.AddShort('\u00');
        tmp.AddByteHex(ord(p^));
      end
      else
        tmp.AddDirect('\', p^);
      inc(p);
    end;
    FastSetString(result, tmp.Buffer, tmp.Size);
  finally
    tmp.Store.Done;
  end;
end;

procedure TableNameVar(const Prefix, Name: RawUtf8; var result: RawUtf8);
begin
  result := Name;
  if PosExChar(#0, Name) <> 0 then
    result := TableEscapeName(Name)
  else if NeedsEscape(pointer(Name), [#1..#31, #127, '.', '\', '[', ']']) then
    if NeedsEscape(pointer(Name), [#1..#31, #127]) then
      result := TableEscapeName(Name) // printable control characters
    else
      result := EscapeChar(Name, ['.', '\', '[', ']']);
  if (Name = '__rowid') or
     (Name = '__parentid') or
     (Name = '__index') then
    result := Join(['\', result]);
  if Prefix <> '' then
    result := Join([Prefix, '.', result]);
end;

function TableName(const Prefix, Name: RawUtf8): RawUtf8;
  {$ifdef HASINLINE} inline; {$endif}
begin
  TableNameVar(Prefix, Name, result);
end;

function TableScalarType(ValueType: PtrUInt): PtrUInt;
begin
  // used only for the explicit tboStrictTypes option
  case ValueType of
    varSmallInt .. varCurrency,
    varShortInt .. varOleUInt:
      result := varDouble;
    varDate,
    varOleStr,
    {$ifdef HASVARUSTRING} varUString, {$endif}
    varString:
      result := varString;
  else
    result := ValueType;
  end;
end;

procedure TableText(Value: PVarData; Options: TTableOptions;
  var Text: RawUtf8);
var
  tmp: TVarData;
begin
  if Value^.VType and varByRef <> 0 then
    Value := pointer(SetVarDataUnRef(Value^.VType, Value, tmp));
  if Value^.VType <= varNull then
    if tboNullAsText in Options then
      Text := NULL_STR_VAR
    else
      FastAssignNew(Text)
  else if Value^.VType = varBoolean then
    Text := BOOL_UTF8[ord(Value^.VBoolean) <> 0]
  else
    VariantToUtf8(PVariant(Value)^, Text);
end;


{ TTableSchema }

destructor TTableSchema.Destroy;
var
  i: integer;
  f: PTableField;
begin
  f := pointer(Fields);
  for i := 1 to Count do
  begin
    f^.Objects.Free;
    f^.Child.Free;
    inc(f);
  end;
  inherited Destroy;
end;

function TTableSchema.Find(const Name: RawUtf8): PTableField;
var
  i: PtrInt;
begin
  i := FindRawUtf8(pointer(Names), Name, Count, {casesensitive=}true);
  if i < 0 then
    result := nil
  else
    result := @Fields[i];
end;

function TTableSchema.Add(const Name, Prefix: RawUtf8): PTableField;
var
  i: PtrInt;
begin
  if Count = length(Fields) then
    SetLength(Fields, NextGrow(Count));
  i := AddRawUtf8(Names, Count, Name);
  result := @Fields[i];
  result^.Column := -1;
  TableNameVar(Prefix, Name, result^.ColumnName);
end;


{ TTableData }

constructor TTableData.Create(aParent: TTableData; const Name: RawUtf8;
  aDepth: integer; aArrayRows: boolean);
begin
  inherited Create;
  Depth := aDepth;
  ArrayRows := aArrayRows;
  Field.Column := -1;
  if aParent = nil then
  begin
    Info.Name := Name;
    Info.Path := '$';
  end
  else
  begin
    Join([aParent.Info.Name, '.', Name], Info.Name);
    Info.Path := aParent.Info.Path;
    if aParent.ArrayRows then
      Append(Info.Path, '[]');
    Append(Info.Path, '.', Name);
    Info.ParentName := aParent.Info.Name;
  end;
end;

destructor TTableData.Destroy;
begin
  Field.Objects.Free;
  inherited Destroy;
end;

procedure TTableData.AddRow(Value: PVarData; ParentID: TID;
  ArrayIndex: integer);
var
  r: PTableSourceRow;
begin
  if Count = length(Rows) then
    SetLength(Rows, NextGrow(Count));
  r := @Rows[Count];
  r^.Value := VarDataFromVariant(PVariant(Value)^);
  r^.ParentID := ParentID;
  r^.ArrayIndex := ArrayIndex;
  inc(Count);
end;

procedure TTableData.AddArray(Value: PDocVariantData; ParentID: TID);
var
  n, i: PtrInt;
begin
  n := Count + Value^.Count;
  if n > length(Rows) then
    SetLength(Rows, NextGrow(n)); // pre-allocate
  for i := 0 to Value^.Count - 1 do
    AddRow(pointer(@Value^.Values[i]), ParentID, i);
end;


{ TTableExport }

destructor TTableExport.Destroy;
begin
  fRoot.Free;
  inherited Destroy;
end;

function TTableExport.Message(const Text, Field: RawUtf8): RawUtf8;
var
  path, msg: RawUtf8;
begin
  if fTable = nil then
    path := '$'
  else
    path := fTable.Info.Path;
  if Field <> '' then
    Append(path, '.', Field);
  msg := Text;
  if Utf8TruncateToLength(path, 256) then
    Append(path, '...');
  if Utf8TruncateToLength(msg, 256) then
    Append(msg, '...');
  Join([path, ': ', msg], result);
end;

function TTableExport.Fail(Code: TTableResult; const Text, Field: RawUtf8): boolean;
begin
  fResult := Code;
  fInfo := Message(Text, Field);
  result := false;
end;

procedure TTableExport.FailTable(Code: TTableResult;
  const Text, TablePrefix, TableName: RawUtf8);
var
  field: RawUtf8;
begin
  fResult := Code;
  TableNameVar(TablePrefix, TableName, field);
  fInfo := Message(Text, field);
end;

procedure TTableExport.Remark(const Text, Field: RawUtf8);
begin
  fResult := tbrSuccessWithRemarks;
  inc(fRemarks);
  if fRemarks > TABLE_MAX_REMARKS then
    exit;
  if fInfo <> '' then
    Append(fInfo, #10);
  Append(fInfo, Message(Text, Field));
end;

function TTableExport.MergeField(var Field: TTableField;
  Value: PVarData; Kind: TDocVariantKind): boolean;
var
  vt: TVarType;
begin
  result := true;
  vt := Value^.VType and not varByRef;
  if vt <= varNull then
    exit;
  if Field.ValueType = varEmpty then
  begin
    Field.ValueType := vt;
    Field.Kind := kind;
  end
  else if Field.Kind <> kind then
    result := Fail(tbrInvalidData, 'conflicting scalar/object/array shapes',
      Field.ColumnName)
  else if (kind = dvUndefined) and
          (tboStrictTypes in fOptions) and
          (TableScalarType(Field.ValueType) <> TableScalarType(vt)) then
    result := Fail(tbrInvalidData, 'conflicting non-null scalar types',
      Field.ColumnName);
end;

function TTableExport.DiscoverObject(Table: TTableData;
  var Field: TTableField; Value: PDocVariantData; ID: TID;
  Depth: integer): boolean;
var
  i: PtrInt;
  schema: TTableSchema;
  item: PTableField;
  valueitem: PVarData;
  kind: TDocVariantKind;
begin
  result := false;
  if Depth >= TableMaxDepth then
  begin
    Fail(tbrTooDeep, 'maximum table nesting exceeded', Field.ColumnName);
    exit;
  end;
  inc(Depth);
  if Field.Objects = nil then
    Field.Objects := TTableSchema.Create;
  schema := Field.Objects;
  inc(schema.Samples);
  for i := 0 to Value^.Count - 1 do
  begin
    // most JSON objects keep the same property order in every row
    if (i < schema.Count) and
       (schema.Names[i] = Value^.Names[i]) then
      item := @schema.Fields[i]
    else
      item := schema.Find(Value^.Names[i]);
    if item = nil then
    begin
      if schema.Samples > 1 then
      begin
        if tboStrictFields in fOptions then
        begin
          FailTable(tbrInvalidData, 'new field after the first row',
            Field.ColumnName, Value^.Names[i]);
          exit;
        end;
        if tboFirstRowFields in fOptions then
        begin
          Remark('new field ignored by tboFirstRowFields', Field.ColumnName);
          continue;
        end;
      end;
      item := schema.Add(Value^.Names[i], Field.ColumnName);
      if schema.Samples > 1 then
        Remark('new field; earlier rows have empty cells', item^.ColumnName);
    end;
    if item^.Seen = schema.Samples then
      continue; // native name lookup uses the first occurrence
    item^.Seen := schema.Samples;
    valueitem := VarDataFromVariant(Value^.Values[i]);
    kind := _Safe(PVariant(valueitem)^)^.Kind;
    if not MergeField(item^, valueitem, kind) then
      exit;
    case kind of
      dvObject:
        if not DiscoverObject(Table, item^, pointer(valueitem), ID, Depth) then
          exit;
      dvArray:
        begin
          if Depth >= TableMaxDepth then
          begin
            Fail(tbrTooDeep, 'maximum table nesting exceeded', item^.ColumnName);
            exit;
          end;
          if item^.Child = nil then
            item^.Child := TTableData.Create(Table, item^.ColumnName,
              Depth + 1, {arrayrows=}true);
          item^.Child.AddArray(pointer(valueitem), ID);
        end;
    end;
  end;
  for i := 0 to schema.Count - 1 do
    if schema.Fields[i].Seen <> schema.Samples then
    begin
      if tboStrictFields in fOptions then
      begin
        Fail(tbrInvalidData, 'missing field', schema.Fields[i].ColumnName);
        exit;
      end;
      Remark('missing field; emitted empty cells', schema.Fields[i].ColumnName);
    end;
  result := true;
end;

procedure TTableExport.Columns(Table: TTableData; var Field: TTableField);
var
  i: PtrInt;
begin
  case Field.Kind of
    dvObject:
      for i := 0 to Field.Objects.Count - 1 do
        Columns(Table, Field.Objects.Fields[i]);
    dvArray:
      exit;
  else
    Field.Column := AddRawUtf8(Table.Info.Columns, Table.ColumnCount,
                      Field.ColumnName);
  end;
end;

function TTableExport.DiscoverChildren(var Field: TTableField): boolean;
var
  i: PtrInt;
begin
  result := false;
  if Field.Child <> nil then
    if not Discover(Field.Child) then
      exit;
  if Field.Objects <> nil then
    for i := 0 to Field.Objects.Count - 1 do
      if not DiscoverChildren(Field.Objects.Fields[i]) then
        exit;
  result := true;
end;

function TTableExport.Discover(Table: TTableData): boolean;
var
  i: PtrInt;
  rowkind: TTableRowKind;
begin
  result := false;
  fTable := Table;
  // select the row layout before expanding any child arrays
  for i := 0 to Table.Count - 1 do
  begin
    case _Safe(PVariant(Table.Rows[i].Value)^)^.Kind of
      dvObject:
        rowkind := trkObject;
      dvArray:
        rowkind := trkJson;
    else
      rowkind := trkScalar;
    end;
    if i = 0 then
      Table.Kind := rowkind
    else if rowkind <> Table.Kind then
      Table.Kind := trkJson;
  end;
  if Table.Kind = trkJson then
  begin
    if not (tboMixedAsJson in fOptions) or
       (tboStrictTypes in fOptions) then
    begin
      Fail(tbrInvalidData,
        'mixed array items require tboMixedAsJson without tboStrictTypes');
      exit;
    end;
    Remark('mixed array container items emitted as JSON');
    fHasJson := true;
  end;
  if Table.Kind = trkObject then
  begin
    Table.Field.Kind := dvObject;
    for i := 0 to Table.Count - 1 do
      if not DiscoverObject(Table, Table.Field, pointer(Table.Rows[i].Value),
        TID(i) + 1, Table.Depth) then
        exit;
  end
  else
  begin
    Table.Field.ColumnName := 'value';
    if (Table.Kind = trkScalar) and
       (tboStrictTypes in fOptions) then
      for i := 0 to Table.Count - 1 do
        if not MergeField(Table.Field, Table.Rows[i].Value) then
          exit;
  end;
  if Table.ArrayRows and
     (tboKeepArrayIndex in fOptions) then
    AddRawUtf8(Table.Info.Columns, Table.ColumnCount, '__index');
  Columns(Table, Table.Field);
  SetLength(Table.Info.Columns, Table.ColumnCount);
  if fLast <> nil then
    fLast.Next := Table;
  fLast := Table;
  result := DiscoverChildren(Table.Field);
end;

procedure TTableExport.FillRow(var Field: TTableField; Value: PVarData;
  var Values: TRawUtf8DynArray);
var
  doc: PDocVariantData;
  i, j: PtrInt;
  ordered: boolean;
begin
  Value := VarDataFromVariant(PVariant(Value)^);
  if Field.Column >= 0 then
    TableText(Value, fOptions, Values[Field.Column])
  else if (Field.Kind = dvObject) and
          (_Safe(PVariant(Value)^)^.Kind = dvObject) then
  begin
    doc := pointer(Value);
    // use direct positions only when the complete name sequence matches
    ordered := doc^.Count = Field.Objects.Count;
    if ordered then
      for i := 0 to Field.Objects.Count - 1 do
        if doc^.Names[i] <> Field.Objects.Names[i] then
        begin
          ordered := false;
          break;
        end;
    for i := 0 to Field.Objects.Count - 1 do
    begin
      if ordered then
        j := i
      else
        j := doc^.GetValueIndex(pointer(Field.Objects.Names[i]),
          length(Field.Objects.Names[i]), {casesensitive=}true);
      if j >= 0 then
        FillRow(Field.Objects.Fields[i], pointer(@doc^.Values[j]), Values);
    end;
  end;
end;

procedure TTableExport.WriteTable(Table: TTableData);
var
  i: PtrInt;
  row: TTableRow;
  value: PVarData;
begin
  fOnWrite(tweBegin, Table.Info, nil);
  if Table.Count <> 0 then
    SetLength(row.Values, length(Table.Info.Columns));
  for i := 0 to Table.Count - 1 do
  begin
    row.ID := succ(i);
    row.ParentID := Table.Rows[i].ParentID;
    // reuse storage unless a callback retained a managed copy of the row
    EnsureUnique(row.Values);
    if row.Values <> nil then
      StringClearSeveral(pointer(row.Values), length(row.Values));
    if Table.ArrayRows and
       (tboKeepArrayIndex in fOptions) then
      UInt32ToUtf8(Table.Rows[i].ArrayIndex, row.Values[0]);
    value := Table.Rows[i].Value;
    if (Table.Kind = trkJson) and
       (_Safe(PVariant(value)^)^.Kind <> dvUndefined) then
    begin
      fJson.CancelAll;
      fJson.AddVariant(PVariant(value)^);
      fJson.SetText(row.Values[Table.Field.Column]);
    end
    else
      FillRow(Table.Field, value, row.Values);
    fOnWrite(tweRow, Table.Info, @row);
  end;
  fOnWrite(tweEnd, Table.Info, nil);
end;

function TTableExport.Run(const Doc: variant; const OnWrite: TOnTableWrite;
  Options: TTableOptions; const RootName: RawUtf8;
  out Info: RawUtf8): TTableResult;
var
  table: TTableData;
  value: PVarData;
  arrayroot: boolean;
  tmp: TTextWriterStackBuffer;
begin
  fOptions := Options;
  fOnWrite := OnWrite;
  if not Assigned(OnWrite) then
    Fail(tbrOutputError, 'no table writer callback')
  else if RootName = '' then
    Fail(tbrInvalidData, 'empty root name')
  else
  try
    value := VarDataFromVariant(Doc);
    arrayroot := _Safe(PVariant(value)^)^.Kind = dvArray;
    fRoot := TTableData.Create(nil, TableName('', RootName),
      ord(arrayroot), arrayroot);
    if arrayroot then
      fRoot.AddArray(pointer(value), 0)
    else
      fRoot.AddRow(value, 0, -1);
    if Discover(fRoot) then
    begin
      fTable := nil;
      try
        if fHasJson then
        begin
          fJson := TJsonWriter.CreateOwnedStream(tmp);
          fJson.CustomOptions := [twoForceJsonStandard];
        end;
        try
          table := fRoot;
          repeat
            WriteTable(table);
            table := table.Next;
          until table = nil;
        finally
          FreeAndNil(fJson);
        end;
      except
        on E: EOutOfMemory do // paranoid check - expected by tests
          raise;
        on E: Exception do
          Fail(tbrOutputError, StringToUtf8(E.Message));
      end;
    end;
  except
    on E: EOutOfMemory do
      raise;
    on E: Exception do
      Fail(tbrInvalidData, StringToUtf8(E.Message));
  end;
  if (fResult = tbrSuccessWithRemarks) and
     (fRemarks > TABLE_MAX_REMARKS) then
    Append(fInfo, [#10, fRemarks - TABLE_MAX_REMARKS,
      ' additional remarks omitted']);
  Info := fInfo;
  result := fResult;
end;


type
  TTableTextWriter = class(TTextWriter)
  protected
    fFormat: TTableTextFormat;
    fCsv: TTextPairs;
    fCount: integer;
    fMarkdownTemp: TTextWriterStackBuffer;
    fMarkdown: TTextWriter;
    procedure AddText(const Text: RawUtf8); virtual;
    procedure AddCell(const Text: RawUtf8);
    procedure AddID(ID: TID);
    procedure EndRow;
  public
    constructor Create(Format: TTableTextFormat;
      var Temp: TTextWriterStackBuffer);
    destructor Destroy; override;
    procedure WriteTable(Event: TTableWriteEvent;
      const Table: TTableInfo; Row: PTableRow); virtual;
  end;

function TableFenceLength(const Csv: RawUtf8): integer;
var
  i, run: PtrInt;
begin
  result := 3;
  run := 0;
  for i := 1 to length(Csv) do
    if Csv[i] = '`' then
    begin
      inc(run);
      if run >= result then
        result := run + 1;
    end
    else
      run := 0;
end;

constructor TTableTextWriter.Create(Format: TTableTextFormat;
  var Temp: TTextWriterStackBuffer);
begin
  inherited CreateOwnedStream(Temp);
  fFormat := Format;
  if Format = ttfMarkdownCsv then
    fMarkdown := TTextWriter.CreateOwnedStream(fMarkdownTemp);
end;

destructor TTableTextWriter.Destroy;
begin
  fMarkdown.Free;
  inherited Destroy;
end;

procedure TTableTextWriter.AddText(const Text: RawUtf8);
var
  p, beg, last: PUtf8Char;
begin
  if Text = '' then
    exit;
  case fFormat of
    ttfCsv,
    ttfMarkdownCsv:
      begin
        if (PosExChar(',', Text) <> 0) or
           (PosExChar('"', Text) <> 0) or
           (PosExChar(#13, Text) <> 0) or
           (PosExChar(#10, Text) <> 0) then
          AddQuotedStr(pointer(Text), length(Text), '"')
        else
          AddString(Text);
      end;
    ttfMarkdownPipe:
      begin
        p := pointer(Text);
        last := p + length(Text);
        repeat
          beg := p;
          while (p < last) and
                not (p^ in [#0 .. #31, #127, '!' .. '/', ':' .. '@',
                            '[' .. '`', '{' .. '~']) do
            inc(p);
          AddNoJsonEscape(beg, p - beg);
          if p = last then
            break;
          case p^ of
            #13, #10:
              begin
                if (p^ = #13) and
                   (p[1] = #10) then
                  inc(p);
                AddShorter('<br>');
              end;
            #0 .. #9, #11, #12, #14 .. #31, #127:
              begin
                Add('&', '#');
                Add(PtrInt(ord(p^)));
                Add(';');
              end;
            '&', '<', '>', '"':
              AddShorter(HTML_ESCAPED[HTML_ESC[hfAnyWhere][p^]]);
          else
            Add('\', p^);
          end;
          inc(p);
        until p = last;
      end;
  end;
end;

const
  TABLE_SEPARATOR: array[TTableTextFormat] of TShort3 =
    (',', ',', ' | ');

procedure TTableTextWriter.AddCell(const Text: RawUtf8);
begin
  AddShorter(TABLE_SEPARATOR[fFormat]);
  AddText(Text);
end;

procedure TTableTextWriter.AddID(ID: TID);
begin
  AddShorter(TABLE_SEPARATOR[fFormat]);
  Add(Int64(ID));
end;

procedure TTableTextWriter.EndRow;
begin
  if fFormat = ttfMarkdownPipe then
    Add(' ', '|');
  Add(#10);
end;

procedure TTableTextWriter.WriteTable(Event: TTableWriteEvent;
  const Table: TTableInfo; Row: PTableRow);
var
  i, n: PtrInt;
  csv: RawUtf8;
begin
  case Event of
    tweBegin:
      begin
        case fFormat of
          ttfCsv:
            begin
              CancelAll;
              if fCount = length(fCsv) then
                SetLength(fCsv, NextGrow(fCount));
              fCsv[fCount].Name := Table.Name;
              inc(fCount);
            end;
          ttfMarkdownCsv:
            CancelAll; // one CSV table, later appended to fMarkdown
          ttfMarkdownPipe:
            begin
              AddShorter('## ');
              AddText(Table.Name);
              AddShorter(#10#10'| ');
            end;
        end;
        AddShorter('__rowid');
        if Table.ParentName <> '' then
        begin
          AddShorter(TABLE_SEPARATOR[fFormat]);
          AddShort('__parentid');
        end;
        for i := 0 to high(Table.Columns) do
          if (fFormat = ttfMarkdownPipe) and
             (Table.Columns[i] = '__index') then
            AddShort(' | __index')
          else
            AddCell(Table.Columns[i]);
        EndRow;
        if fFormat = ttfMarkdownPipe then
        begin
          n := length(Table.Columns) + ord(Table.ParentName <> '');
          AddShorter('| ---');
          for i := 1 to n do
            AddShorter(' | ---');
          EndRow;
        end;
      end;
    tweRow:
      begin
        if fFormat = ttfMarkdownPipe then
          Add('|', ' ');
        Add(Int64(Row^.ID));
        if Table.ParentName <> '' then
          AddID(Row^.ParentID);
        for i := 0 to high(Row^.Values) do
          AddCell(Row^.Values[i]);
        EndRow;
      end;
    tweEnd:
      case fFormat of
        ttfCsv:
          SetText(fCsv[fCount - 1].Value);
        ttfMarkdownCsv:
          begin
            SetText(csv);
            fMarkdown.AddShorter('### ');
            fMarkdown.AddString(Table.Name);
            fMarkdown.AddShorter('.csv'#10);
            n := TableFenceLength(csv);
            fMarkdown.AddChars('`', n);
            fMarkdown.AddShorter('csv'#10);
            fMarkdown.AddString(csv);
            if (csv = '') or
               (csv[length(csv)] <> #10) then
              fMarkdown.AddDirect(#10);
            fMarkdown.AddChars('`', n);
            fMarkdown.AddDirect(#10, #10);
          end;
        ttfMarkdownPipe:
          Add(#10);
      end;
  end;
end;


function VariantToTables(const Doc: variant; const OnWrite: TOnTableWrite;
  out Info: RawUtf8; Options: TTableOptions;
  const RootName: RawUtf8): TTableResult;
var
  tables: TTableExport;
begin
  tables := TTableExport.Create;
  try
    result := tables.Run(Doc, OnWrite, Options, RootName, Info);
  finally
    tables.Free;
  end;
end;

function TableLoadJson(const Json: RawUtf8; out Doc: variant;
  out Info: RawUtf8): TTableResult;
var
  p: pointer;
  len: PtrInt;
  parser: TGetJsonField;
  tmp: TSynTempBuffer;
begin
  VarClear(Doc);
  result := tbrInvalidJson;
  Info := 'JSON should be UTF-8';
  p := pointer(Json);
  len := length(Json);
  if (BomFile(p, len) in [bomUtf16LE, bomUtf16BE]) or
     not IsValidUtf8NotVoid(p, len) then
    exit;
  // JsonToAnyVariant() stops without complaining: check the whole input once
  Info := 'Invalid JSON';
  if not IsValidJson(p, len, {strict=}true) then
    exit;
  tmp.Init(p, len); // one temporary copy before in-place decoding
  try
    parser.Json := tmp.buf;
    JsonToAnyVariant(Doc, parser, @JSON_TABLE, {double=}true);
    if (parser.Json = nil) or
       (parser.EndOfObject <> #0) then
      VarClear(Doc)
    else
    begin
      result := tbrSuccess;
      FastAssignNew(Info);
    end;
  finally
    tmp.Done;
  end;
end;

function JsonToTables(const Json: RawUtf8; const OnWrite: TOnTableWrite;
  out Info: RawUtf8; Options: TTableOptions;
  const RootName: RawUtf8): TTableResult;
var
  doc: variant;
begin
  result := TableLoadJson(Json, doc, Info);
  if result = tbrSuccess then
    result := VariantToTables(doc, OnWrite, Info, Options, RootName);
end;

function TableToText(const Doc: variant; Format: TTableTextFormat;
  var Md: RawUtf8; var Csv: TTextPairs; var Info: RawUtf8;
  Options: TTableOptions; const RootName: RawUtf8): TTableResult;
var
  writer: TTableTextWriter;
  temp: TTextWriterStackBuffer;
begin
  FastAssignNew(Md);
  Csv := nil;
  writer := TTableTextWriter.Create(Format, temp);
  try
    result := VariantToTables(Doc, writer.WriteTable, Info, Options, RootName);
    if result in [tbrSuccess, tbrSuccessWithRemarks] then
      // publish output only after every table has been written
      case Format of
        ttfCsv:
          Csv := copy(writer.fCsv, 0, writer.fCount);
        ttfMarkdownCsv:
          writer.fMarkdown.SetText(Md);
        ttfMarkdownPipe:
          writer.SetText(Md);
      end;
  finally
    writer.Free;
  end;
end;

function VariantToMd(const Doc: variant; out Md, Info: RawUtf8;
  Options: TTableOptions; const RootName: RawUtf8;
  Format: TTableTextFormat): TTableResult;
var
  csv: TTextPairs;
begin
  if Format = ttfCsv then
  begin
    Info := 'Use VariantToCsv for CSV output';
    result := tbrInvalidData;
    exit;
  end;
  result := TableToText(Doc, Format, Md, csv, Info, Options, RootName);
end;

function JsonToMd(const Json: RawUtf8; out Md, Info: RawUtf8;
  Options: TTableOptions; const RootName: RawUtf8;
  Format: TTableTextFormat): TTableResult;
var
  doc: variant;
begin
  if Format = ttfCsv then
  begin
    Info := 'Use JsonToCsv for CSV output';
    result := tbrInvalidData;
    exit;
  end;
  result := TableLoadJson(Json, doc, Info);
  if result = tbrSuccess then
    result := VariantToMd(doc, Md, Info, Options, RootName, Format);
end;

function VariantToCsv(const Doc: variant; out Csv: TTextPairs;
  out Info: RawUtf8; Options: TTableOptions;
  const RootName: RawUtf8): TTableResult;
var
  md: RawUtf8;
begin
  result := TableToText(Doc, ttfCsv, md, Csv, Info, Options, RootName);
end;

function JsonToCsv(const Json: RawUtf8; out Csv: TTextPairs;
  out Info: RawUtf8; Options: TTableOptions;
  const RootName: RawUtf8): TTableResult;
var
  doc: variant;
begin
  Csv := nil;
  result := TableLoadJson(Json, doc, Info);
  if result = tbrSuccess then
    result := VariantToCsv(doc, Csv, Info, Options, RootName);
end;



{ ************* Markup (e.g. Markdown or Emoji) process }

var
  _EMOJISET: boolean;
  _EMOJI_UTF8: array[TEmoji] of TStrRecConst;

procedure EmojiInit;
var
  e: TEmoji;
begin
  if _EMOJISET then
    exit;
  GlobalLock;
  if not _EMOJISET then
  begin
    // Emoji Efficient Parsing
    Assert(ord(high(TEmoji)) = $4f + 1);
    EMOJI_RTTI := GetEnumName(TypeInfo(TEmoji), 1); // ignore eNone=0
    GetEnumTrimmedNames(TypeInfo(TEmoji), @EMOJI_TEXT, scLowerCase);
    FastAssignNew(EMOJI_TEXT[eNone]);
    for e := succ(low(e)) to high(e) do
    begin
      Join([':', EMOJI_TEXT[e], ':'], EMOJI_TAG[e]);
      // order matches U+1F600 to U+1F64F codepoints
      Ucs4ToUtf8(ord(e) + $1f5ff, FastSetConst(EMOJI_UTF8[e], _EMOJI_UTF8[e], nil, 4));
    end;
    EMOJI_AFTERDOTS[')'] := eSmiley;
    EMOJI_AFTERDOTS['('] := eFrowning;
    EMOJI_AFTERDOTS['|'] := eExpressionless;
    EMOJI_AFTERDOTS['/'] := eConfused;
    EMOJI_AFTERDOTS['D'] := eLaughing;
    EMOJI_AFTERDOTS['o'] := eOpen_mouth;
    EMOJI_AFTERDOTS['O'] := eOpen_mouth;
    EMOJI_AFTERDOTS['p'] := eYum;
    EMOJI_AFTERDOTS['P'] := eYum;
    EMOJI_AFTERDOTS['s'] := eScream;
    EMOJI_AFTERDOTS['S'] := eScream;
    _EMOJISET := true;
  end;
  GlobalUnLock;
end;

{ internal TTextWriterEscape class }

type
  TTextWriterEscapeStyle = (
    tweBold,
    tweItalic,
    tweCode);

  TTextWriterEscapeLineStyle = (
    twlNone,
    twlParagraph,
    twlOrderedList,
    twlUnorderedList,
    twlBlockquote,
    twlCode4,
    twlCode3);

  {$ifdef USERECORDWITHMETHODS}
  TTextWriterEscape = record
  {$else}
  TTextWriterEscape = object
  {$endif USERECORDWITHMETHODS}
  public
    P, B, P2, B2: PUtf8Char;
    W: TTextWriter;
    st: set of TTextWriterEscapeStyle;
    fmt: TTextWriterHtmlFormat;
    esc: TTextWriterHtmlEscape;
    lst: TTextWriterEscapeLineStyle;
    procedure Start(dest: TTextWriter; src: PUtf8Char; escape: TTextWriterHtmlEscape);
      {$ifdef HASINLINE}inline;{$endif}
    function ProcessText(const stopchars: TSynByteSet): AnsiChar;
    procedure ProcessHRef;
    function ProcessLink: boolean;
    procedure ProcessEmoji;
      {$ifdef HASINLINE}inline;{$endif}
    procedure Toggle(style: TTextWriterEscapeStyle);
    procedure SetLine(style: TTextWriterEscapeLineStyle);
    procedure EndOfParagraph;
    procedure NewMarkdownLine;
    procedure AddHtmlEscapeWiki(dest: TTextWriter; src: PUtf8Char;
      escape: TTextWriterHtmlEscape);
    procedure AddHtmlEscapeMarkdown(dest: TTextWriter; src: PUtf8Char;
      escape: TTextWriterHtmlEscape);
  end;

procedure TTextWriterEscape.Start(dest: TTextWriter; src: PUtf8Char;
  escape: TTextWriterHtmlEscape);
begin
  P := src;
  W := dest;
  st := [];
  if heHtmlEscape in escape then
    fmt := hfOutsideAttributes
  else
    fmt := hfNone;
  esc := escape;
  lst := twlNone;
  if not _EMOJISET then
    EmojiInit;
end;

function IsHttpOrHttps(P: PUtf8Char): boolean;
  {$ifdef HASINLINE}inline;{$endif}
begin
  result := (PCardinal(P)^ = HTTP__32) and
            ((PCardinal(P + 3)^ = ord('p') + HTTP__24 shl 8) or
             (PCardinal(P + 4)^ =
             ord('s') + ord(':') shl 8 + ord('/') shl 16 + ord('/') shl 24));
end;

function TTextWriterEscape.ProcessText(const stopchars: TSynByteSet): AnsiChar;
begin
  if P = nil then
  begin
    result := #0;
    exit;
  end;
  B := P;
  while not (ord(P^) in stopchars) and
        not IsHttpOrHttps(P) do
    inc(P);
  W.AddHtmlEscape(B, P - B, fmt);
  result := P^;
end;

procedure TTextWriterEscape.ProcessHRef;
begin
  B := P;
  while P^ > ' ' do
    inc(P);
  W.AddShort('<a href="');
  W.AddHtmlEscape(B, P - B, hfWithinAttributes);
  W.AddShort('" rel="nofollow">');
  W.AddHtmlEscape(B, P - B);
  W.AddDirect('<', '/', 'a', '>');
end;

function TTextWriterEscape.ProcessLink: boolean;
begin
  inc(P);
  B2 := P;
  while not (P^ in [#0, ']']) do
    inc(P);
  P2 := P;
  if PWord(P)^ = ord(']') + ord('(') shl 8 then
  begin
    inc(P, 2);
    B := P;
    while not (P^ in [#0, ')']) do
      inc(P);
    if P^ = ')' then
    begin
      // [GitHub](https://github.com)
      result := true;
      exit;
    end;
  end;
  P := B2; // rollback
  result := false;
end;

procedure TTextWriterEscape.ProcessEmoji;
begin
  if heEmojiToUtf8 in esc then
    EmojiParseDots(P, W)
  else
  begin
    W.Add(':');
    inc(P);
  end;
end;

procedure TTextWriterEscape.Toggle(style: TTextWriterEscapeStyle);
const
  HTML: array[tweBold..tweCode] of TShort7 = (
    'strong>', 'em>', 'code>');
begin
  W.Add('<');
  if style in st then
  begin
    W.Add('/');
    exclude(st, style);
  end
  else
    include(st, style);
  W.AddShorter(HTML[style]);
end;

procedure TTextWriterEscape.EndOfParagraph;
begin
  if tweBold in st then
    Toggle(tweBold);
  if tweItalic in st then
    Toggle(tweItalic);
  if P <> nil then
    if PWord(P)^ = EOLW then
      inc(P, 2)
    else
      inc(P);
end;

procedure TTextWriterEscape.SetLine(style: TTextWriterEscapeLineStyle);
const
  HTML: array[twlParagraph..twlCode3] of TShort7 = (
    'p>', 'li>', 'li>', 'p>', 'code>', 'code>');
  HTML2: array[twlOrderedList..twlCode3] of TShort15 = (
    'ol>', 'ul>', 'blockquote>', 'pre>', 'pre>');
begin
  if lst >= low(HTML) then
  begin
    if (lst < twlCode4) or
       (lst <> style) then
    begin
      W.Add('<', '/');
      W.AddShorter(HTML[lst]);
    end;
    if (lst >= low(HTML2)) and
       (lst <> style) then
    begin
      W.Add('<', '/');
      W.AddShort(HTML2[lst]);
    end;
  end;
  if style >= low(HTML) then
  begin
    if (style >= low(HTML2)) and
       (lst <> style) then
    begin
      W.Add('<');
      W.AddShort(HTML2[style]);
    end;
    if (style < twlCode4) or
       (lst <> style) then
    begin
      W.Add('<');
      W.AddShorter(HTML[style]);
    end;
  end;
  lst := style;
end;

procedure TTextWriterEscape.NewMarkdownLine;
label
  none;
var
  c: cardinal;
begin
  if P = nil then
    exit;
  c := PCardinal(P)^;
  if c and $ffffff = ord('`') + ord('`') shl 8 + ord('`') shl 16 then
  begin
    inc(P, 3);
    if lst = twlCode3 then
    begin
      lst := twlCode4; // to close </code></pre>
      NewMarkdownLine;
      exit;
    end;
    SetLine(twlCode3);
  end;
  if lst = twlCode3 then
    exit; // no prefix process within ``` code blocks
  if c = $20202020 then
  begin
    SetLine(twlCode4);
    inc(P, 4);
    exit;
  end;
  P := GotoNextNotSpaceSameLine(P); // don't implement nested levels yet
  case P^ of
    '*',
    '+',
    '-':
      if P[1] = ' ' then
        SetLine(twlUnorderedList)
      else
        goto none;
    '1'..'9':
      begin
        // first should be 1. then any ##. number to continue
        B := P;
        repeat
          inc(P)
        until not (P^ in ['0'..'9']);
        if (P^ = '.') and
           ((lst = twlOrderedList) or
            (PWord(B)^ = ord('1') + ord('.') shl 8)) then
          SetLine(twlOrderedList)
        else
        begin
          P := B;
none:     if lst = twlParagraph then
          begin
            c := PWord(P)^; // detect blank line to separate paragraphs
            if c = EOLW then
              inc(P, 2)
            else if c and $ff = $0a then
              inc(P)
            else
            begin
              W.AddOnce(' ');
              exit;
            end;
          end;
          SetLine(twlParagraph);
          exit;
        end;
      end;
    '>':
      if P[1] = ' ' then
        SetLine(twlBlockquote)
      else
        goto none;
  else
    goto none;
  end;
  P := GotoNextNotSpaceSameLine(P + 1);
end;

procedure TTextWriterEscape.AddHtmlEscapeWiki(dest: TTextWriter;
  src: PUtf8Char; escape: TTextWriterHtmlEscape);
begin
  Start(dest, src, escape);
  SetLine(twlParagraph);
  repeat
    case ProcessText([0, 10, 13,
                      ord('*'), ord('+'), ord('`'), ord('\'), ord(':')]) of
      #0:
        break;
      #10,
      #13:
        begin
          EndOfParagraph;
          SetLine(twlParagraph);
          continue;
        end;
      '\':
        if P[1] in ['\', '`', '*', '+'] then
        begin
          inc(P);
          W.Add(P^);
        end
        else
          W.Add('\');
      '*':
        Toggle(tweItalic);
      '+':
        Toggle(tweBold);
      '`':
        Toggle(tweCode);
      'h':
        begin
          ProcessHRef;
          continue;
        end;
      ':':
        begin
          ProcessEmoji;
          continue;
        end;
    end;
    inc(P);
  until false;
  EndOfParagraph;
  SetLine(twlNone);
end;

procedure TTextWriterEscape.AddHtmlEscapeMarkdown(dest: TTextWriter;
  src: PUtf8Char; escape: TTextWriterHtmlEscape);
begin
  Start(dest, src, escape);
  NewMarkDownLine;
  repeat
    if lst >= twlCode4 then // no Markdown tags within code blocks
      if ProcessText([0, 10, 13]) = #0 then
        break
      else
      begin
        if PWord(P)^ = EOLW then
          inc(P, 2)
        else
          inc(P);
        W.AddCR; // keep LF within <pre>
        NewMarkdownLine;
        continue;
      end
    else
      case ProcessText([0, 10, 13, ord('*'), ord('_'), ord('`'),
                        ord('\'), ord('['), ord('!'), ord(':')]) of
        #0:
          break;
        #10,
        #13:
          begin
            EndOfParagraph;
            NewMarkdownLine;
            continue;
          end;
        '\':
          if P[1] in ['\', '`', '*', '_', '[', ']', '{', '}',
                      '(', ')', '#', '+', '-', '.', '!'] then
          begin
            // backslash escape
            inc(P);
            W.Add(P^);
          end
          else
            W.Add('\');
        '*',
        '_':
          if P[1] = P[0] then
          begin
            // **This text will be bold** or __This text will be bold__
            inc(P);
            Toggle(tweBold);
          end
          else
            // *This text will be italic* or _This text will be italic_
            Toggle(tweItalic);
        '`':
          // `This text will be code`
          Toggle(tweCode);
        '[':
          if ProcessLink then
          begin
            // [GitHub](https://github.com)
            W.AddShort('<a href="');
            W.AddHtmlEscape(B, P - B, hfWithinAttributes);
            if IsHttpOrHttps(B) then
              W.AddShort('" rel="nofollow">')
            else
              W.Add('"', '>');
            W.AddHtmlEscape(B2, P2 - B2, fmt);
            W.AddDirect('<', '/', 'a', '>'); // no inc(P) needed here
          end
          else
            // not a true link -> just append
            W.Add('[');
        '!':
          begin
            if P[1] = '[' then
            begin
              inc(P);
              if ProcessLink then
              begin
                W.AddShort('<img alt="');
                W.AddHtmlEscape(B2, P2 - B2, hfWithinAttributes);
                W.AddShorter('" src="');
                W.AddNoJsonEscape(B, P - B);
                W.AddDirect('"', '>');
                inc(P);
                continue;
              end;
              dec(P);
            end;
            W.Add('!'); // not a true image
          end;
        'h':
          begin
            ProcessHRef;
            continue;
          end;
        ':':
          begin
            ProcessEmoji;
            continue;
          end;
      end;
    inc(P);
  until false;
  EndOfParagraph;
  SetLine(twlNone);
end;

function HtmlEscapeWiki(const wiki: RawUtf8; esc: TTextWriterHtmlEscape): RawUtf8;
var
  W: TTextWriter;
  doesc: TTextWriterEscape;
  temp: TTextWriterStackBuffer; // 8KB work buffer on stack
begin
  W := TTextWriter.CreateOwnedStream(temp);
  try
    doesc.AddHtmlEscapeWiki(W, pointer(wiki), esc);
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function HtmlEscapeMarkdown(const md: RawUtf8; esc: TTextWriterHtmlEscape): RawUtf8;
var
  W: TTextWriter;
  doesc: TTextWriterEscape;
  temp: TTextWriterStackBuffer;
begin
  W := TTextWriter.CreateOwnedStream(temp);
  try
    doesc.AddHtmlEscapeMarkdown(W, pointer(md), esc);
    W.SetText(result);
  finally
    W.Free;
  end;
end;

procedure AddHtmlEscapeWiki(W: TTextWriter; P: PUtf8Char; esc: TTextWriterHtmlEscape);
var
  doesc: TTextWriterEscape;
begin
  doesc.AddHtmlEscapeWiki(W, P, esc);
end;

procedure AddHtmlEscapeMarkdown(W: TTextWriter; P: PUtf8Char; esc: TTextWriterHtmlEscape);
var
  doesc: TTextWriterEscape;
begin
  doesc.AddHtmlEscapeMarkdown(W, P, esc);
end;

function EmojiFromText(P: PUtf8Char; len: PtrInt): TEmoji;
begin
  // RTTI has shortstrings in adjacent L1 cache lines -> faster than EMOJI_TEXT[]
  result := TEmoji(FindShortStringListTrimLowerCase(
                     EMOJI_RTTI, ord(high(TEmoji)) - 1, P, len) + 1);
  // note: we may enhance performance by using FastFindPUtf8CharSorted()
end;

function EmojiParseDots(var P: PUtf8Char; W: TTextWriter): TEmoji;
var
  c: PUtf8Char;
begin
  if not _EMOJISET then
    EmojiInit;
  result := eNone;
  inc(P); // ignore trailing ':'
  c := P;
  if c[-2] <= ' ' then
  begin
    if (c[1] <= ' ') and
       (c^ in ['(' .. '|']) then
      result := EMOJI_AFTERDOTS[c^]; // e.g. :)
    if result = eNone then
    begin
      while c^ in ['a'..'z', 'A'..'Z', '_'] do
        inc(c);
      if (c^ = ':') and
         (c[1] <= ' ') then // try e.g. :joy_cat:
        result := EmojiFromText(P, c - P);
    end;
    if result <> eNone then
    begin
      P := c + 1; // continue parsing after the Emoji text
      if W <> nil then
        W.AddShort4(_EMOJI_UTF8[result].TextLo);
      exit;
    end;
  end;
  if W <> nil then
    W.Add(':');
end;

procedure EmojiToDots(P: PUtf8Char; W: TTextWriter);
var
  B: PUtf8Char;
  c: cardinal;
begin
  if not _EMOJISET then
    EmojiInit;
  if (P <> nil) and
     (W <> nil) then
    repeat
      B := P;
      while (P^ <> #0) and
            (PWord(P)^ <> $9ff0) do
        inc(P);
      W.AddNoJsonEscape(B, P - B);
      if P^ = #0 then
        break;
      B := P;
      c := NextUtf8Ucs4(P) - $1f5ff;
      if c <= cardinal(high(TEmoji)) then
        W.AddString(EMOJI_TAG[TEmoji(c)])
      else
        W.AddNoJsonEscape(B, P - B);
    until P^ = #0;
end;

function EmojiToDots(const text: RawUtf8): RawUtf8;
var
  W: TTextWriter;
  tmp: TTextWriterStackBuffer;
begin
  if PosExChar(#$f0, text) = 0 then
  begin
    result := text; // no UTF-8 smiley for sure
    exit;
  end;
  W := TTextWriter.CreateOwnedStream(tmp);
  try
    EmojiToDots(pointer(text), W);
    W.SetText(result);
  finally
    W.Free;
  end;
end;

procedure EmojiFromDots(P: PUtf8Char; W: TTextWriter);
var
  B: PUtf8Char;
begin
  if (P <> nil) and
     (W <> nil) then
    repeat
      B := P;
      while not (P^ in [#0, ':']) do
        inc(P);
      W.AddNoJsonEscape(B, P - B);
      if P^ = #0 then
        break;
      EmojiParseDots(P, W);
    until P^ = #0;
end;

function EmojiFromDots(const text: RawUtf8): RawUtf8;
var
  W: TTextWriter;
  tmp: TTextWriterStackBuffer;
begin
  W := TTextWriter.CreateOwnedStream(tmp);
  try
    EmojiFromDots(pointer(text), W);
    W.SetText(result);
  finally
    W.Free;
  end;
end;


{ ************ INI Files In-memory Access }

function IdemPChar2(table: PNormTable; p: PUtf8Char; up: PAnsiChar): boolean;
  {$ifdef HASINLINE}inline;{$endif}
begin
  // in this local IdemPChar() version, p and up are expected to be <> nil
  dec(PtrUInt(p), PtrUInt(up));
  while true do
    if up^ = #0 then
      break
    else if table[up[PtrUInt(p)]] = up^ then
      inc(up)
    else
    begin
      result := false;
      exit;
    end;
  result := true;
end;

function FindSectionFirstLine(var source: PUtf8Char; search: PAnsiChar;
  sourceend: PPUtf8Char): boolean;
var
  p: PUtf8Char;
  table: PNormTable;
  charset: PTextCharSet;
begin
  result := false;
  p := source;
  if (p = nil) or
     (search = nil) then
    exit;
  table := @NormToUpperAnsi7;
  charset := @TEXT_CHARS;
  repeat
    if p^ = '[' then
    begin
      inc(p);
      result := IdemPChar2(table, p, search);
    end;
    while tcNot01013 in charset[p^] do
      inc(p);
    while tc1013 in charset[p^] do
      inc(p);
    if result then
    begin
      source := p;
      if sourceend <> nil then
      begin
        while not (p^ in [#0, '[']) do
        begin
          while tcNot01013 in charset[p^] do
            inc(p);
          while tc1013 in charset[p^] do
            inc(p);
        end;
        sourceend^ := p;
      end;
      exit;
    end;
  until p^ = #0;
  source := nil;
end;

function FindSectionFirstLineW(var source: PWideChar; search: PUtf8Char): boolean;
begin
  result := false;
  if source = nil then
    exit;
  repeat
    if source^ = '[' then
    begin
      inc(source);
      result := IdemPCharW(source, search);
    end;
    while not (cardinal(source^) in [0, 10, 13]) do
      inc(source);
    while cardinal(source^) in [10, 13] do
      inc(source);
    if result then
      exit; // found
  until source^ = #0;
  source := nil;
end;

function FindIniNameValueU(const Content: RawUtf8; UpperName: PAnsiChar): RawUtf8;
var
  p: PUtf8Char absolute Content;
begin
  result := FindIniNameValue(p, UpperName, '', p + length(Content));
end;

function FindIniNameValueP(P, PEnd: PUtf8Char; UpperName: PAnsiChar;
  out Value: PUtf8Char): PtrInt;
var // note: won't use "out Len: PtrInt" which is confusing with integer vars
  u, PBeg: PUtf8Char;
  first: AnsiChar;
  {$ifdef CPUX86NOTPIC}
  table: TNormTable absolute NormToUpperAnsi7;
  {$else}
  table: PNormTable;
  {$endif CPUX86NOTPIC}
label
  fnd;
begin // expects UpperName as 'NAME=' and P^ at the beginning of section content
  u := P;
  if (u <> nil) and
     (u^ <> '[') and
     (UpperName <> nil) then
  begin
    first := UpperName[0];
    {$ifndef CPUX86NOTPIC}
    table := @NormToUpperAnsi7;
    {$endif CPUX86NOTPIC}
    PBeg := nil;
    repeat
      while u^ in [#9, ' '] do
        inc(u); // trim left ' '
      if u^ = #0 then
        break;
      if table[u^] = first then
        PBeg := u; // check for UpperName=... line below - ignore ; comment
      {$ifdef ASMX64}
      if PEnd <> nil then
        inc(u, BufferLineLength(u, PEnd)) // we can use SSE2
      else
      {$endif ASMX64}
        while true do
          if u^ > #13 then
            inc(u)
          else if u^ in [#0, #10, #13] then
            break
          else
            inc(u);
      if PBeg <> nil then
      begin
        inc(PBeg);
        P := u;
        u := pointer(UpperName + 1);
        repeat
          if u^ <> #0 then
            if table[PBeg^] = u^ then
            begin
              inc(u);
              inc(PBeg);
            end
            else
            begin
              if u^ <> '=' then
                break;
              if not (PBeg^ in [#9, ' ']) then
                if PBeg^ = ':' then // allow ':' within INI (as WinAPI)
                  goto fnd
                else
                  break;
              repeat // ignore spaces/tabs around the '=' or ':' separator
                inc(PBeg);
                case PBeg^ of
                  #9, ' ':
                    continue;
                  '=', ':':
                    goto fnd;
                else
                  break;
                end;
              until false;
              break;
            end
          else
          begin
            if PBeg^ in [#9, ' '] then
              repeat
fnd:            inc(PBeg); // should ignore spaces/tabs after the '=' sign
              until not (PBeg^ in [#9, ' ']);
            result := P - PBeg;
            while (result > 0) and
                  (PBeg[result - 1] in [#9, ' ']) do
              dec(result); // should trim spaces/tabs at the end of the line
            Value := PBeg; // <> nil but maybe with result=len=0
            exit;
          end;
        until false;
        PBeg := nil;
        u := P;
      end;
      while u^ in [#10, #13] do
        inc(u);
    until u^ in [#0, '['];
  end;
  Value := nil; // not found
  result := 0;  // value length
end;

function FindIniNameValue(P: PUtf8Char; UpperName: PAnsiChar;
  const DefaultValue: RawUtf8; PEnd: PUtf8Char): RawUtf8;
var
  v: PUtf8Char;
  l: PtrInt;
begin // expects UpperName as 'NAME=' and P^ at the beginning of section content
  l := FindIniNameValueP(P, PEnd, UpperName, v);
  if v = nil then
    result := DefaultValue
  else
    FastSetString(result, v, l); // return '' for l=0 (existing void value)
end;

function ExistsIniName(P: PUtf8Char; UpperName: PAnsiChar): boolean;
var
  v: PUtf8Char;
begin
  FindIniNameValueP(P, {PEnd=}nil, pointer(UpperName), v);
  result := v <> nil; // found, but maybe with result length = 0
end;

function ExistsIniNameValue(P: PUtf8Char; const UpperName: RawUtf8;
  UpperValues: PPAnsiChar): boolean;
var
  table: PNormTable;
begin
  if (UpperValues <> nil) and
     (UpperValues^ <> nil) and
     (UpperName <> '') then
  begin
    result := true;
    table := @NormToUpperAnsi7;
    while (P <> nil) and
          (P^ <> '[') do
    begin
      if P^ = ' ' then
        repeat
          inc(P)
        until P^ <> ' '; // trim left ' '
      if IdemPChar2(table, P, pointer(UpperName)) then
        if IdemPPChar(GotoNextNotSpace(P + length(UpperName)), UpperValues) >= 0 then
          exit // found one value
        else
          break;
      P := GotoNextLine(P);
    end;
  end;
  result := false;
end;

function GetSectionContent(const Content, SectionName: RawUtf8): RawUtf8;
var
  P, PEnd: PUtf8Char;
  up: TByteToAnsiChar;
begin
  P := pointer(Content);
  PWord(UpperCopy255(@up, SectionName))^ := ord(']');
  if FindSectionFirstLine(P, @up, @PEnd) then
    FastSetString(result, P, PEnd)
  else
    FastAssignNew(result);
end;

function DeleteSection(var Content: RawUtf8; const SectionName: RawUtf8;
  EraseSectionHeader: boolean): boolean;
var
  P: PUtf8Char;
  up: TByteToAnsiChar;
begin
  result := false; // no modification
  P := pointer(Content);
  PWord(UpperCopy255(@up, SectionName))^ := ord(']');
  if FindSectionFirstLine(P, @up) then
    result := DeleteSection(P, Content, EraseSectionHeader);
end;

function DeleteSection(SectionFirstLine: PUtf8Char; var Content: RawUtf8;
  EraseSectionHeader: boolean): boolean;
var
  PEnd: PUtf8Char;
  IndexBegin: PtrInt;
begin
  result := false;
  PEnd := SectionFirstLine;
  if EraseSectionHeader then // erase [Section] header line
    while PtrUInt(SectionFirstLine) > PtrUInt(Content) do
    begin
      dec(SectionFirstLine); // the next [Section] may be just after the header
      if SectionFirstLine^ = '[' then
        break;
    end;
  while (PEnd <> nil) and
        (PEnd^ <> '[') do
    PEnd := GotoNextLine(PEnd);
  if PEnd = SectionFirstLine then
    exit; // no modification
  IndexBegin := SectionFirstLine - pointer(Content);
  if PEnd = nil then
    SetLength(Content, IndexBegin)
  else
    delete(Content, IndexBegin + 1, PEnd - SectionFirstLine);
  result := true; // Content was modified
end;

procedure ReplaceSection(SectionFirstLine: PUtf8Char; var Content: RawUtf8;
  const NewSectionContent: RawUtf8);
var
  PEnd: PUtf8Char;
  IndexBegin: PtrInt;
begin
  if SectionFirstLine = nil then
    exit;
  // delete existing [Section] content
  PEnd := SectionFirstLine;
  while (PEnd <> nil) and
        (PEnd^ <> '[') do
    PEnd := GotoNextLine(PEnd);
  IndexBegin := SectionFirstLine - pointer(Content);
  if PEnd = nil then
    SetLength(Content, IndexBegin)
  else
    delete(Content, IndexBegin + 1, PEnd - SectionFirstLine);
  // insert section content
  insert(NewSectionContent, Content, IndexBegin + 1);
end;

procedure ReplaceSection(var Content: RawUtf8; const SectionName, NewSectionContent: RawUtf8);
var
  up: TByteToAnsiChar;
  P: PUtf8Char;
begin
  P := pointer(Content);
  PWord(UpperCopy255(@up, SectionName))^ := ord(']');
  if FindSectionFirstLine(P, @up) then
    ReplaceSection(P, Content, NewSectionContent)
  else
    Append(Content, ['[', SectionName, ']'#13#10, NewSectionContent]);
end;

function FindIniNameValueInteger(P: PUtf8Char; const UpperName: RawUtf8): PtrInt;
var
  v: PUtf8Char;
begin
  FindIniNameValueP(P, {PEnd=}nil, pointer(UpperName), v);
  result := GetInteger(v);
end;

function FindIniEntry(const Content, Section, Name, DefaultValue: RawUtf8): RawUtf8;
var
  P, PEnd: PUtf8Char;
  n, s: TByteToAnsiChar;
begin
  result := DefaultValue;
  P := pointer(Content);
  if P = nil then
    exit;
  // fast n := UpperCase(Name)+'='
  PWord(UpperCopy255(@n, Name))^ := ord('=');
  if Section = '' then
    // find the Name= entry before any [Section]
    result := FindIniNameValue(P, @n, DefaultValue, P + length(Content))
  else
  begin
    // find the Name= entry in the specified [Section]
    PWord(UpperCopy255(@s, Section))^ := ord(']');
    if FindSectionFirstLine(P, @s, @PEnd) then
      result := FindIniNameValue(P, @n, DefaultValue, PEnd);
  end;
end;

function FindWinAnsiIniEntry(const Content, Section, Name: RawUtf8): RawUtf8;
begin
  result := WinAnsiToUtf8(WinAnsiString(FindIniEntry(Content, Section, Name)));
end;

function FindIniEntryInteger(const Content, Section, Name: RawUtf8): integer;
begin
  result := GetInteger(pointer(FindIniEntry(Content, Section, Name)));
end;

function FindIniEntryFile(const FileName: TFileName;
  const Section, Name, DefaultValue: RawUtf8): RawUtf8;
var
  Content: RawUtf8;
begin
  Content := StringFromFile(FileName);
  if Content = '' then
    result := DefaultValue
  else
    result := FindIniEntry(Content, Section, Name, DefaultValue);
end;

function UpdateNameValueInternal(var Content: RawUtf8;
  const NewValue, NewValueCRLF: RawUtf8;
  var P: PUtf8Char; UpperName: PAnsiChar; UpperNameLength: integer): boolean;
var
  next: PUtf8Char;
  i: PtrInt;
begin
  if UpperName <> nil then
    while (P <> nil) and
          (P^ <> '[') do
    begin
      while P^ = ' ' do
        inc(P);   // trim left ' '
      next := GotoNextLine(P);
      if IdemPChar2(@NormToUpperAnsi7, P, UpperName) then
      begin // update Name=Value entry
        result := true;
        inc(P, UpperNameLength);
        i := (P - pointer(Content)) + 1;
        if (i = length(NewValue)) and
           mormot.core.base.CompareMem(P, pointer(NewValue), i) then
          exit; // new Value is identical to the old one -> no change
        if next = nil then // avoid last line (P-PBeg) calculation error
          SetLength(Content, i - 1)
        else
          delete(Content, i, next - P);   // delete old Value
        insert(NewValueCRLF, Content, i); // set new value
        exit;
      end;
      P := next;
    end;
  result := false;
end;

function UpdateNameValue(var Content: RawUtf8;
  const Name, UpperName, NewValue: RawUtf8): boolean;
var
  P: PUtf8Char;
begin
  result := false;
  if UpperName = '' then
    exit;
  P := pointer(Content);
  result := UpdateNameValueInternal(Content, NewValue, NewValue + #13#10,
    P, pointer(UpperName), length(UpperName));
  if result or
     (Name = '') then
    exit;
  AppendLine(Content, [Name, NewValue]);
  result := true;
end;

procedure UpdateIniEntry(var Content: RawUtf8; const Section, Name, Value: RawUtf8);
var
  P, PEnd, old: PUtf8Char;
  SectionFound: boolean;
  i, len: PtrInt;
  V: RawUtf8;
  up: TByteToAnsiChar;
begin
  P := pointer(Content);
  PEnd := nil;
  // 1. find Section, and try update within it
  if Section = '' then
    SectionFound := true // find the Name= entry before any [Section]
  else
  begin
    PWord(UpperCopy255(@up, Section))^ := ord(']');
    SectionFound := FindSectionFirstLine(P, @up, @PEnd);
  end;
  PWord(UpperCopy255(@up, Name))^ := ord('=');
  if SectionFound then
  begin
    len := FindIniNameValueP(P, nil, @up, old);
    if old <> nil then
    begin
      FastSetString(V, old, len);
      if V <> TrimU(Value) then
      begin
        i := old - pointer(Content) + 1;
        delete(Content, i, len);
        insert(Value, Content, i); // keep existing separator and line ending
      end;
      exit;
    end;
    if Section <> '' then
      P := PEnd
    else
      while (P <> nil) and
            (P^ <> '[') do
        P := GotoNextLine(P);
  end;
  // 2. section or Name= entry not found: add Name=Value
  V := Join([Name, '=', Value, EOL]);
  if not SectionFound then
    // create not existing [Section]
    V := Join(['[', Section, (']' + EOL), V]);
  // insert Name=Value at P^ (end of file or end of [Section])
  if (P = nil) or
     (P^ = #0) then
  begin
    if (Content <> '') and
       not (Content[length(Content)] in [#10, #13]) then
      Append(Content, #10);
    Append(Content, V);
  end
  else
  begin
    // insert at end of [Section]
    i := (P - pointer(Content)) + 1;
    insert(V, Content, i);
  end;
end;

procedure UpdateIniEntryFile(const FileName: TFileName; const Section, Name, Value: RawUtf8);
var
  Content: RawUtf8;
begin
  Content := StringFromFile(FileName);
  UpdateIniEntry(Content, Section, Name, Value);
  FileFromString(Content, FileName);
end;

function IsHttpHeadersContentTypeText(Headers: PUtf8Char): boolean;
var
  ct: PUtf8Char;
  len: PtrInt;
begin
  ct := FindNameValuePointer(Headers, HEADER_CONTENT_TYPE_NAME_UPPER, len);
  result := (ct <> nil) and
            IsContentTypeCompressible(ct, len, {onlytext=}true);
end;

const
  WS_UPGRADE: array[0..2] of PAnsiChar = (
    'UPGRADE',
    'KEEP-ALIVE, UPGRADE',
    nil);

function IsHttpHeadersTextWebSocketUpgrade(headers: PUtf8Char): boolean;
var
  p: PUtf8Char;
begin
  result := false;
  p := FindNameValue(headers, 'CONNECTION:');
  if p = nil then
    exit;
  p := GotoNextNotSpaceSameLine(p);
  result := IdemPPChar(p, @WS_UPGRADE) >= 0;
  if not result and
     IdemPChar(p, 'KEEP-ALIVE,') then
    result := IdemPChar(GotoNextNotSpaceSameLine(p + 11), 'UPGRADE');
end;

// recognize e.g. [name#0.sub#1] as an item of the sub[] array of [name#0]
function IsIniSubArray(P, PEnd: PUtf8Char; Item: TRttiCustom): boolean;
var
  sub: PRttiCustomProp;
  len: PtrInt;
begin
  result := true;
  repeat
    P := PosChar(P, PEnd - P, '.');
    if P = nil then
      break;
    inc(P);
    len := 0;
    while tcIdentifier in TEXT_CHARS[P[len]] do
      inc(len);
    sub := Item.Props.Find(P, len);
    if (sub <> nil) and
       (rcfObjArray in sub^.Value.Flags) then
      exit;
  until false;
  result := false;
end;

// create the next array item from its [name-xxx] or [name xxx] section
// - returns nil once P has reached the end of Ini
function IniToNextItem(const Ini: RawUtf8; var P: PUtf8Char;
  UpperName: PAnsiChar; Item: TRttiCustom; Options: PDocVariantOptions;
  Level: integer; Features: TIniFeatures; out Section: RawUtf8): TObject;
var
  start, sep, stop: PUtf8Char;
  len: PtrInt;
begin
  len := StrLen(UpperName);
  while P <> nil do
  begin
    start := P + 1;
    sep := start + len;
    if (P^ = '[') and
       IdemPChar2(@NormToUpperAnsi7, start, UpperName) and
       not (tcIdentifier in TEXT_CHARS[sep^]) then // not azAZ_09
    begin
      stop := PosChar(sep, ']');
      if (stop <> nil) and
         not IsIniSubArray(sep, stop, Item) then
      begin
        FastSetString(Section, start, stop);
        result := Item.ClassNewInstance;
        if IniToObject(Ini, result, Section, Options, Level,
             Features - [ifClassSection] + [ifClassValue]) then
        begin
          P := GotoNextLine(P);
          exit;
        end;
        result.Free;
      end;
    end;
    P := GotoNextLine(P);
  end;
  result := nil;
end;

function IniToObject(const Ini: RawUtf8; Instance: TObject;
  const SectionName: RawUtf8; DocVariantOptions: PDocVariantOptions;
  Level: integer; Features: TIniFeatures): boolean;
var
  r: TRttiCustom;
  i: PtrInt;
  p: PRttiCustomProp;
  section, sectionend, nested, nestedend: PUtf8Char;
  obj: TObject;
  n: RawUtf8;
  up: TByteToAnsiChar;

  function FillUp(p: PRttiCustomProp): PAnsiChar;
  begin
    result := @up;
    if Level <> 0 then
    begin
      result := UpperCopy255(result, SectionName); // recursive name
      result^ := '.';
      inc(result);
    end;
    result := UpperCopy255(result, p^.Name);
    nested := pointer(Ini);
  end;

  function FillProp(obj: TObject; p: PRttiCustomProp): boolean;
  var
    v: RawUtf8;
    json: PUtf8Char;
    item: TObject;
  begin
    result := false;
    v := FindIniNameValue(section, @up, #0, sectionend);
    if (v = #0) and
       (obj <> Instance) and
       (ifClassSection in Features) and
       (r.Props.Find(p^.Name) <> nil) then
      exit; // [p.Name] sections belong to the property of Instance itself
    if (ifMultiLineSections in Features) and
       (v = #0) and
       (rcfMultiLineStrings in p^.Value.Flags) then // strings or array of RawUtf8
    begin
      PWord(FillUp(p))^ := ord(']');
      if FindSectionFirstLine(nested, @up, @nestedend) then
      begin
        // multi-line text value has been stored in its own section
        FastSetString(v, nested, nestedend);
        if p^.Prop^.SetValueText(obj, v) then
          result := true;
      end;
    end
    else if v <> #0 then // we found this propname=value in section..sectionend
      if (p^.OffsetSet <= 0) or // setter does not support JSON
         (rcfBoolean in p^.Value.Cache.Flags) or // simple value from text
         (p^.Value.Kind in (rkIntegerPropTypes + rkStringTypes +
                            [rkEnumeration, rkSet, rkFloat])) then
      begin
        if p^.Prop^.SetValueText(obj, v) then // RTTI conversion from JSON/CSV
          result := true;
      end
      else // e.g. rkVariant, rkDynArray complex values from JSON array/object
      begin
        json := pointer(v);
        GetDataFromJson(@PByteArray(obj)[p^.OffsetSet], json,
          nil, p^.Value, DocVariantOptions, true, nil);
        if (json = nil) and
           (v <> '') and
           (ifMultiLineJsonArray in Features) and // try multi line JSON
           (v[1] = '[') and
           (PosExChar(']', v) = 0) and
           (FindIniNameValueP(section, sectionend, @up, json) <> 0) then
          GetDataFromJson(@PByteArray(obj)[p^.OffsetSet], json,
            nil, p^.Value, DocVariantOptions, true, nil);
        if json <> nil then
          result := true;
      end
    else // v=#0 i.e. no propname=value in this section
    if (rcfObjArray in p^.Value.Flags) and
       (p^.OffsetSet >= 0) and
       (ifArraySection in Features) then // recognize e.g. [name-xxx] or [name xxx]
    begin
      FillUp(p)^ := #0;
      repeat
        item := IniToNextItem(Ini, nested, @up, p^.Value.ArrayRtti,
          DocVariantOptions, Level + 1, Features, n);
        if item = nil then
          break;
        PtrArrayAdd(PPointer(@PByteArray(obj)[p^.OffsetSet])^, item);
        result := true;
      until false;
    end;
  end;

  function FillObj: boolean;
  var
    i: integer;
    pp: PRttiCustomProp;
    r: TRttiCustom;
    u: PAnsiChar;
  begin
    result := false;
    r := Rtti.RegisterClass(obj);
    pp := pointer(r.Props.List);
    for i := 1 to r.Props.Count do
    begin
      if pp^.Prop <> nil then
      begin
        u := UpperCopy255(@up, p^.Name);
        u^ := '.';
        inc(u);
        PWord(UpperCopy255(u, pp^.Name))^ := ord('='); // [p.Name].[pp.Field]=
        if FillProp(obj, pp) then
          result := true;
      end;
      inc(pp);
    end;
  end;

begin
  result := false; // true when at least one property has been read
  if (Ini = '') or
     (Instance = nil) then
    exit;
  section := nil; // SectionName='' if only nested rkClass/rkDynArray
  if SectionName <> '' then
  begin
    PWord(UpperCopy255(@up, SectionName))^ := ord(']');
    section := pointer(Ini);
    if not FindSectionFirstLine(section, @up, @sectionend) then
      exit; // section not found
  end;
  r := Rtti.RegisterClass(Instance);
  p := pointer(r.Props.List);
  for i := 1 to r.Props.Count do
  begin
    if p^.Prop <> nil then
    begin
      if ifClearValues in Features then
        p^.ClearValue(Instance, {freeandnil=}false);
      if p^.Value.Kind = rkClass then
      begin
        obj := p^.Prop^.GetObjProp(Instance);
        if obj <> nil then
          if (ifClassValue in Features) and // check PropName.Field= entries
             FillObj then
            result := true
          else if ifClassSection in Features then
          begin // recursive load from another per-property section
            if Level = 0 then
              n := p^.Name
            else
              Join([SectionName, '.', p^.Name], n);
            if IniToObject(Ini, obj, n, DocVariantOptions, Level + 1, Features) then
              result := true;
          end;
      end
      else
      begin
        PWord(UpperCopy255(@up, p^.Name))^ := ord('=');
        if FillProp(Instance, p) then
          result := true;
      end;
    end;
    inc(p);
  end;
end;

function TrimAndIsMultiLine(var U: RawUtf8): boolean;
var
  L: PtrInt;
  P: PUtf8Char absolute U;
begin
  result := false;
  L := length(U);
  if L = 0 then
    exit;
  while P[L - 1] in [#13, #10] do
  begin
    dec(L);
    if L = 0 then
    begin
      FastAssignNew(U); // no meaningful text
      exit;
    end;
  end;
  if L <> length(U) then
    SetLength(U, L); // trim right
  if BufferLineLength(P, P + L) = L then // may use x86_64 SSE2 asm
    exit; // no line feed
  result := true; // there are line feeds within this text
  U := TrimChar(U, [#13]); // normalize #13#10 into #10 as ObjectToIni()
end;

// Loaded is the INI content which filled Instance, or '' if none
// - MergeSections/DeleteSections are the sections to be updated/removed from it
function ObjectToIniInternal(const Instance: TObject; const SectionName: RawUtf8;
  Options: TTextWriterWriteObjectOptions; Level: integer; Features: TIniFeatures;
  Loaded: RawUtf8; MergeSections, DeleteSections: PRawUtf8DynArray): RawUtf8;
var
  W: TTextWriter;
  tmp: TTextWriterStackBuffer; // 8KB work buffer on stack
  nested: TRawUtf8DynArray;
  nestedcount, i: integer;
  merge: boolean;
  old: PUtf8Char;
  up: TByteToAnsiChar;

  procedure WriteClassInMainSection(obj: TObject; feat: TIniFeatures;
    const prefix: RawUtf8);
  var
    i, a, count: PtrInt;
    v64: Int64;
    arr: PPointer;
    o: TObject;
    r: TRttiCustom;
    p: PRttiCustomProp;
    s: RawUtf8;
    names: TRawUtf8DynArray;
    namescount: integer;

    function FullSectionName: RawUtf8;
    begin
      if Level = 0 then
        result := p^.Name
      else
        Join([SectionName, '.', p^.Name], result);
    end;

    procedure WriteNameEqual;
    begin
      if prefix <> '' then
        W.AddString(prefix);
      W.AddString(p^.Name);
      W.Add('=');
    end;

  begin
    r := Rtti.RegisterClass(obj);
    p := pointer(r.Props.List);
    for i := 1 to r.Props.Count do
    begin
      if p^.Prop <> nil then
        case p^.Value.Kind of
          rkClass:
            begin
              o := p^.Prop^.GetObjProp(obj);
              if o <> nil then
                if ((Level = 0) and
                    (prefix = '')) or
                   (ifClassSection in feat) then // priority over ifClassValue
                begin
                  merge := false; // old inline fields may shadow the nested section
                  s := ObjectToIniInternal(o, FullSectionName, Options, Level + 1,
                    feat, Loaded, MergeSections, DeleteSections);
                  if s <> '' then
                    AddRawUtf8(nested, nestedcount, s);
                end
                else
                  WriteClassInMainSection(o, feat, Join([prefix, p^.Name, '.']));
            end;
          rkEnumeration, rkSet:
            begin
              if woHumanReadableEnumSetAsComment in Options then
              begin
                p^.Value.Cache.EnumInfo^.GetEnumNameAll(
                  s, '; values=', #10, {quoted=}false, {trimmed=}true, {sep=}'/');
                W.AddString(s);
              end;
              // AddValueJson() would have written "quotes" or ["a","b"]
              WriteNameEqual;
              v64 := p^.Prop^.GetOrdProp(obj);
              if p^.Value.Kind = rkEnumeration then
                W.AddTrimLeftLowerCase(p^.Value.Cache.EnumInfo^.GetEnumNameOrd(v64))
              else
                p^.Value.Cache.EnumInfo^.GetSetNameJsonArray(
                  W, v64, ',', {quote=}#0, {star=}true, {trim=}true);
              W.Add(#10);
            end;
          else
            if (ifMultiLineSections in feat) and
               (rcfMultiLineStrings in p^.Value.Flags) then
            begin
              p^.Prop^.GetAsString(obj, s); // strings or array of RawUtf8
              if TrimAndIsMultiLine(s) then
              begin
                merge := false; // remove any old inline value
                // store multi-line text values in their own section
                AddRawUtf8(nested, nestedcount,
                  FormatUtf8('[%]'#10'%'#10#10, [FullSectionName, s]));
              end
              else
              begin
                WriteNameEqual;
                W.AddString(s); // single line text
                W.Add(#10);
              end;
            end
            else if (rcfObjArray in p^.Value.Flags) and
                    (ifArraySection in feat) and
                    (p^.OffsetGet >= 0) then
            begin
              merge := false; // remove any old inline array value
              arr := PPointer(PAnsiChar(obj) + p^.OffsetGet)^;
              count := 0;
              if arr <> nil then
                count := PDALen(PAnsiChar(arr) - _DALEN)^ + _DAOFF;
              // retrieve the sections used by IniToObject() for this array
              namescount := 0;
              old := pointer(Loaded);
              UpperCopy255(@up, FullSectionName)^ := #0;
              repeat
                o := IniToNextItem(Loaded, old, @up, p^.Value.ArrayRtti,
                  nil, Level + 1, feat, s);
                if o = nil then
                  break;
                o.Free;
                AddRawUtf8(names, namescount, s);
              until false;
              if namescount <> count then
              begin
                for a := 0 to namescount - 1 do
                  AddRawUtf8(DeleteSections^, names[a]);
                SetLength(names, count);
                for a := 0 to count - 1 do
                  Make([FullSectionName, '#', a], names[a]); // [propname#0]
              end;
              for a := 0 to count - 1 do
              begin
                s := ObjectToIniInternal(arr^, names[a],
                  Options - [woHumanReadableEnumSetAsComment], Level + 1,
                  feat - [ifClassSection] + [ifClassValue],
                  Loaded, MergeSections, DeleteSections);
                if s <> '' then
                  AddRawUtf8(nested, nestedcount, s);
                inc(arr);
              end;
            end
            else
            begin
              WriteNameEqual;
              p^.AddValueJson(W, obj, // simple and complex types
                Options - [woHumanReadableEnumSetAsComment, woInt64AsHex],
                twOnSameLine);
              W.Add(#10);
            end;
        end;
      inc(p);
    end;
  end;

begin
  FastAssignNew(result);
  if Instance = nil then
    exit;
  if (Loaded <> '') and
     (SectionName <> '') then
  begin
    old := pointer(Loaded);
    PWord(UpperCopy255(@up, SectionName))^ := ord(']');
    if not FindSectionFirstLine(old, @up) then
      Loaded := ''; // IniToObject() did not read anything from this section
  end;
  nestedcount := 0;
  merge := true;
  W := DefaultJsonWriter.CreateOwnedStream(tmp);
  try
    W.CustomOptions := [twoTrimLeftEnumSets];
    if SectionName <> '' then
      W.Add('[%]'#10, [SectionName]);
    WriteClassInMainSection(Instance, Features, '');
    if merge and
       (MergeSections <> nil) and
       (SectionName <> '') then
      AddRawUtf8(MergeSections^, SectionName);
    W.Add(#10);
    for i := 0 to nestedcount - 1 do
      W.AddString(nested[i]); // eventually write other sections
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function ObjectToIni(const Instance: TObject; const SectionName: RawUtf8;
  Options: TTextWriterWriteObjectOptions; Level: integer; Features: TIniFeatures): RawUtf8;
begin
  result := ObjectToIniInternal(
    Instance, SectionName, Options, Level, Features, '', nil, nil);
end;


{ ************* TSynJsonFileSettings parent class }

{ TSynJsonFileSettings }

constructor TSynJsonFileSettings.Create;
begin
  inherited Create;
  fIniOptions := [ifClassSection, ifClassValue, ifMultiLineSections, ifArraySection];
end;

function TSynJsonFileSettings.AfterLoad(const aText: RawUtf8): boolean;
begin
  fCurrentContent := aText;
  fCurrentHash := DefaultHashTrim(aText);
  result := true; // success
end;

function TSynJsonFileSettings.LoadFromJsonText(const aJson: RawUtf8): boolean;
begin
  result := JsonSettingsToObject(aJson, self) and // recognize HJson/JSON5
            AfterLoad(aJson);
end;

function TSynJsonFileSettings.LoadFromIniText(const aIni, aSectionName: RawUtf8): boolean;
var
  p, pend: PUtf8Char;
  up: TByteToAnsiChar;
begin
  fSectionName := aSectionName; // to be used when writing
  result := IniToObject(aIni, self, aSectionName, @JSON_[mFastFloat], 0, fIniOptions);
  if not result then
  begin
    // a void section is also valid, e.g. as saved from arrays with no item
    p := pointer(aIni);
    PWord(UpperCopy255(@up, aSectionName))^ := ord(']');
    result := FindSectionFirstLine(p, @up, @pend) and
              (p = pend);
  end;
  if not result then
    exit;
  include(fSettingsOptions, fsoWriteIni); // save back as INI
  result := AfterLoad(aIni);
end;

function TSynJsonFileSettings.LoadFromYamlText(const aYaml: RawUtf8): boolean;
var
  json: RawUtf8;
begin
  result := TryYamlToJson(aYaml, json) and
            JsonSettingsToObject(json, self);
  if not result then
    exit;
  include(fSettingsOptions, fsoWriteYaml); // save back as YAML
  result := AfterLoad(aYaml);
end;

function TSynJsonFileSettings.LoadFromTomlText(const aToml: RawUtf8): boolean;
begin
  result := JsonSettingsToObject(TomlToJson(aToml), self); // '' on error
  if not result then
    exit;
  fSettingsOptions := fSettingsOptions -
    [fsoWriteIni, fsoWriteYaml, fsoWriteHjson] + [fsoWriteToml];
  result := AfterLoad(aToml);
end;

function TSynJsonFileSettings.LoadFromText(const aContent: RawUtf8;
  const aSectionName: RawUtf8): boolean;
begin
  if fsoReadIni in fSettingsOptions then
  begin
    result := LoadFromIniText(aContent, aSectionName); // only INI
    include(fSettingsOptions, fsoWriteIni); // save back as INI
  end
  else
    result := LoadFromJsonText(aContent) or
              LoadFromIniText(aContent, aSectionName); // fallback to INI
end;

{$ifndef PUREMORMOT2}
function TSynJsonFileSettings.LoadFromJson(const aContent: RawUtf8;
  const aSectionName: RawUtf8): boolean;
begin
  result := LoadFromText(aContent, aSectionName);
end;
{$endif PUREMORMOT2}

// IniToObject returns false both for a missing section and for a failed load:
// only allow the former when the file contains recognizable section headers
function IniMissingSection(const Text, SectionName: RawUtf8): boolean;
var
  p: PUtf8Char;
  up: TByteToAnsiChar;
  line: RawUtf8;
begin
  result := false;
  if (Text = '') or
     (SectionName = '') then
    exit;
  p := pointer(Text);
  PWord(UpperCopy255(@up, SectionName))^ := ord(']');
  if FindSectionFirstLine(p, @up) then
    exit; // present section, possibly rejected by AfterLoad
  p := pointer(Text);
  while p <> nil do
  begin
    line := GetNextLine(p, p);
    if (line = '') or
       (line[1] <> '[') then
      continue;
    if PosExChar(']', line) <= 2 then
    begin
      result := false;
      exit; // malformed section header
    end;
    result := true;
  end;
end;

function TSynJsonFileSettings.LoadFromFile(const aFileName: TFileName;
  const aSectionName: RawUtf8): boolean;
var
  text: RawUtf8;
  ext: integer;
begin
  fCurrentContent := '';
  fCurrentHash := 0;
  fFileName := aFileName;
  fFileLoadFailed := true; // also protect against read/parser/AfterLoad exceptions
  ext := SameExt(aFileName,
    ['yaml', 'yml', 'ini', 'json', 'jsonc', 'json5', 'hjson', 'toml'], true);
  if ext = 2 then
  begin
    fSectionName := aSectionName;
    include(fSettingsOptions, fsoWriteIni);
  end
  else if ext = 7 then
    fSettingsOptions := fSettingsOptions -
      [fsoWriteIni, fsoWriteYaml, fsoWriteHjson] + [fsoWriteToml];
  text := RawUtf8FromFile(aFileName); // may detect BOM
  if text = '' then
  begin
    result := false;
    // the native reader returns '' on both empty input and read failure
    if FileSize(aFileName) > 0 then
      exit; // do not overwrite non-empty unreadable/BOM-only content
    if not FileExists(aFileName) then
    begin
      fFileLoadFailed := false; // allow creating a missing file
      exit;
    end;
    if not FileIsReadable(aFileName) then
      exit;
    if ext <> 7 then
    begin
      fFileLoadFailed := false; // keep the existing empty-file behavior
      exit;
    end;
    // a readable zero-byte TOML file is a valid object: parse and validate it
  end;
  case ext of
    0, 1:
      result := LoadFromYamlText(text);
    2:
      result := LoadFromIniText(text, aSectionName);
    3 .. 6:
      result := LoadFromJsonText(text); // JsonSettingsToObject supports those
    7:
      result := LoadFromTomlText(text);
  else
    result := LoadFromText(text, aSectionName); // detect JSON or INI
  end;
  fFileLoadFailed := not result;
  if fFileLoadFailed and
     ((ext = 2) or
      ((ext < 0) and
       (fsoReadIni in fSettingsOptions))) then
    if IniMissingSection(text, aSectionName) then
      fFileLoadFailed := false; // SaveIfNeeded merges the missing INI section
end;

function TSynJsonFileSettings.FolderName: TFileName;
begin
  if self = nil then
    result := ''
  else
    result := ExtractFilePath(fFileName);
end;

// Values is a section body generated by ObjectToIni(), without its [header]
procedure MergeIniEntries(var Content: RawUtf8; const Section, Values: RawUtf8);
var
  p: PUtf8Char;
  line: RawUtf8;
  i: PtrInt;
begin
  p := pointer(Values);
  while p <> nil do
  begin // slow naive code, but updating INI settings is not performance sensitive
    line := GetNextLine(p, p);
    i := PosExChar('=', line);
    if i > 1 then
      UpdateIniEntry(Content, Section, copy(line, 1, i - 1),
        copy(line, i + 1, MaxInt));
  end;
end;

function TSynJsonFileSettings.SaveIfNeeded: boolean;
var
  saved, current, merged, line, section, values, own: RawUtf8;
  mergeSections, deleteSections: TRawUtf8DynArray;
  i: PtrInt;
  p: PUtf8Char;
  up: TByteToAnsiChar;
  opt: TTextWriterWriteObjectOptions;
begin
  result := false;
  if (self = nil) or
     (fFileName = '') or
     fFileLoadFailed or
     (fsoDisableSaveIfNeeded in fSettingsOptions) then
    exit;
  opt := SETTINGS_WRITEOPTIONS;
  if fSettingsOptions *
       [fsoNoEnumsComment, fsoWriteYaml, fsoWriteIni, fsoWriteToml] <> [] then
    exclude(opt, woHumanReadableEnumSetAsComment);
  if fsoWriteIni in fSettingsOptions then
    saved := ObjectToIniInternal(self, fSectionName, opt, 0, fIniOptions,
      fCurrentContent, @mergeSections, @deleteSections)
  else
  begin
    saved := ObjectToJson(self, opt);
    if fsoWriteYaml in fSettingsOptions then
      saved := JsonToYaml(saved)
    else if fsoWriteToml in fSettingsOptions then
      saved := JsonToToml(saved)
    else if fsoWriteHjson in fSettingsOptions then
      saved := JsonReformat(saved, jsonH); // very human friendly
  end;
  own := saved; // without the other INI sections of the file
  if (fsoWriteIni in fSettingsOptions) and
     (fSectionName <> '') then
  begin
    current := RawUtf8FromFile(fFileName);
    if current <> '' then
    begin
      merged := current;
      for i := 0 to high(deleteSections) do
      begin
        DeleteSection(merged, deleteSections[i]);
        PWord(UpperCopy255(@up, deleteSections[i]))^ := ord('.');
        repeat // delete also [name.sub] and [name.sub#0]
          p := pointer(merged);
        until not FindSectionFirstLine(p, @up) or
              not DeleteSection(p, merged);
      end;
      p := pointer(saved);
      while p <> nil do
      begin
        line := GetNextLine(p, p);
        if (length(line) > 2) and
           (line[1] = '[') and
           (line[length(line)] = ']') then
        begin
          section := copy(line, 2, length(line) - 2);
          values := GetSectionContent(saved, section);
          if (FindRawUtf8(mergeSections, section, {CaseSensitive=}false) >= 0) and
             (GetSectionContent(merged, section) <> '') then
            MergeIniEntries(merged, section, values)
          else
          begin
            if (merged <> '') and
               not (merged[length(merged)] in [#10, #13]) then
              Append(merged, #10);
            ReplaceSection(merged, section, values);
          end;
        end;
      end;
      saved := merged;
    end
    else if FileSize(fFileName) > 0 then
      exit; // do not overwrite a non-empty file on read error
    if saved = current then
      exit;
  end
  else if saved = fCurrentContent then
    exit; // don't rewrite the same content on disk
  result := FileFromString(saved, fFileName);
  if not result then
    exit;
  fCurrentContent := own;
  fCurrentHash := DefaultHashTrim(saved);
end;


{ ********** JSON and Text Preprocessor }

const
  DSL_INCLUDE_DEPTH = 4; // avoid infinite include <filename>

{ TPreProc }

type
  TPreprocIfLevel = 0 .. 31; // 0 = outer level, 1..31 = nested levels
  TPreprocIf = (
    piNone,
    piIf,
    piIfDef,
    piElse,
    piEnd);

  /// implement pre-processing to JSON or text input
  TPreproc = class(TPreprocAbstract)
  protected
    Vars: TBinDictionary;
    IfLevel: TPreprocIfLevel;       // 8-bit
    IncludeDepth: byte;             // 8-bit
    Options: TPreprocFlags;         // 16-bit
    IfSkip: set of TPreprocIfLevel; // 32-bit
    IncludeFolder: TFileName;
    Statistics: PPreprocStatistics;
    JsonParser: ^TJsonParser; // assigned only by the JSON writer API
    procedure JsonVerbatim(P: PUtf8Char; Len: PtrInt);
    procedure ApplySettings(const Settings: TPreprocSettings);
    procedure CheckText(P: PUtf8Char; Len: PtrInt; const Context: ShortString);
    procedure IncludeError(const FileName: TFileName; const Reason: ShortString);
    procedure DoSkip(var P: PUtf8Char);
    function DoFind(Key: pointer; KeyLen: PtrInt; var ValueLen: PtrInt): pointer;
    procedure MissingVariable(P: PUtf8Char); virtual;
    function DoIf(P: PUtf8Char): PUtf8Char;
    procedure DoEndif(var P: PUtf8Char);
      {$ifdef HASINLINE} inline; {$endif}
    procedure DoRegister(m: TPreprocMarker; k, v, ve: PUtf8Char; kl: PtrInt);
    procedure DoInclude(P: PUtf8Char; Verbatim: boolean);
  public
    /// initialize this pre-processor engine
    constructor Create(flags: TPreprocFlags; const folder: TFileName); reintroduce;
    /// finalize this engine and all transient variables
    destructor Destroy; override;
    /// called with P^=$$ to integrate DSL sections
    function ParseSection(P: PUtf8Char): PUtf8Char; override;
    /// called with P^=$ for conditional process
    function WasIf(var P: PUtf8Char): boolean; override;
    /// called with P^=$ to recognize $(ident) into Value/Len
    function Expand(P: PUtf8Char; var Value: PUtf8Char; var Len: PtrInt;
      KeepMarker: boolean; Required: boolean = true): PUtf8Char; override;
    /// called with P^=$ to recognize $(ident) and append as plain unescaped text
    function ExpandTo(P: PUtf8Char; W: TTextWriter): PUtf8Char; override;
  end;

constructor TPreproc.Create(flags: TPreprocFlags; const folder: TFileName);
begin
  inherited Create;
  Options := flags;
  if DirectoryExists(folder) then
    IncludeFolder := IncludeTrailingPathDelimiter(folder);
  Vars := TBinDictionary.Create;
end;

destructor TPreproc.Destroy;
begin
  inherited Destroy;
  Vars.Free;
end;

procedure TPreproc.CheckText(P: PUtf8Char; Len: PtrInt;
  const Context: ShortString);
begin
  if Len = 0 then
    exit;
  if (jppStrictInclude in Options) and
     (PosChar(P, Len, #0) <> nil) then
    EPreprocException.RaiseUtf8('% contains a zero byte', [Context]);
  if (jppValidateUtf8 in Options) and
     not IsValidUtf8NotVoid(P, Len) then
    EPreprocException.RaiseUtf8('% is not valid UTF-8', [Context]);
end;

procedure TPreproc.ApplySettings(const Settings: TPreprocSettings);
var
  i, n, k, l: PtrInt;
  p: PUtf8Char;
  m: TPreprocMarker;
  tmp: TSynTempAdder;
begin
  Statistics := Settings.Statistics;
  if (Settings.IncludeRoot <> '') and
     (IncludeFolder = '') and
     (jppStrictInclude in Options) then
    EPreprocException.RaiseUtf8('Include root does not exist: %',
      [Settings.IncludeRoot]);
  tmp.Init;
  try
    for i := 0 to high(Settings.Defines) do
    begin
      p := pointer(Settings.Defines[i]);
      n := length(Settings.Defines[i]);
      CheckText(p, n, 'definition');
      k := PosExChar('=', Settings.Defines[i]);
      if k <= 1 then
        EPreprocException.RaiseUtf8('Definition % expects name=value', [i + 1]);
      dec(k); // name length, excluding '='
      if not (p^ in ['A'..'Z', 'a'..'z', '_']) then
        EPreprocException.RaiseUtf8('Invalid name in definition %', [i + 1]);
      for l := 1 to k - 1 do
        if not (p[l] in ['A'..'Z', 'a'..'z', '0'..'9', '_', '.', '-']) then
          EPreprocException.RaiseUtf8('Invalid name in definition %', [i + 1]);
      l := n - k - 1;
      if (l <> 0) and
         IsConstantOrNumberJson(p + k + 1, l) then
        m := pmConstNum
      else
        m := pmPlainString;
      tmp.Size := 0;
      tmp.AddDirect(AnsiChar(m));
      tmp.Add(p + k + 1, l); // literal, no DSL injection or macro expansion
      Vars.Update(p, tmp.Buffer, k, tmp.Size);
    end;
  finally
    tmp.Store.Done;
  end;
end;

procedure TPreproc.IncludeError(const FileName: TFileName;
  const Reason: ShortString);
begin
  if jppStrictInclude in Options then
    EPreprocException.RaiseUtf8('Include %: %', [FileName, Reason]);
  if (jppDebugComment in Options) and
     Assigned(OnAddDebugComment) then
    OnAddDebugComment(Reason);
end;

function TPreproc.DoFind(Key: pointer; KeyLen: PtrInt; var ValueLen: PtrInt): pointer;
begin
  result := Vars.Find(Key, KeyLen, @ValueLen); // from known variables/templates
  if (result = nil) and
     not (jppNoNamespaces in Options) then
    result := GlobalInfoFind(Key, KeyLen, ValueLen); // global macros
end;

procedure TPreproc.MissingVariable(P: PUtf8Char);
var
  key: PUtf8Char;
  ending: AnsiChar;
  name: RawUtf8;
begin
  // only called on a strict lookup failure, never on the expansion hot path
  inc(P); // skip '$'
  ending := '$';
  if P^ in ['(', '{'] then
  begin
    if P^ = '(' then
      ending := ')'
    else
      ending := '}';
    inc(P);
  end;
  key := P;
  while (P^ <> ending) and
        not (P^ in [#0 .. ' ', '|']) do
    inc(P);
  FastSetString(name, key, P - key);
  EPreprocException.RaiseUtf8('Missing variable %', [name]);
end;

function TPreproc.Expand(P: PUtf8Char; var Value: PUtf8Char;
  var Len: PtrInt; KeepMarker, Required: boolean): PUtf8Char;
var
  key: PUtf8Char;
  keylen: PtrInt;
  ending: AnsiChar;
label
  trimmarker;
begin
  result := P;
  inc(result); // called with P^ = '$'
  ending := '$';
  if result^ in ['(', '{'] then // $(ident) ${ident} format, not $ident$
  begin
    if result^ = '(' then
      ending := ')'
    else
      ending := '}';
    inc(result);
  end;
  key := result;
  while (result^ <> ending) and
        not (result^ in [#0 .. ' ', '|']) do
    inc(result);
  Value := nil;
  if result^ <= ' ' then
    exit;
  Value := DoFind(key, result - key, Len); // resolve
  if result^ = '|' then   // $(ident|default) or $ident|default$
  begin
    inc(result);
    if result^ = '$' then // $ident|$default$$ or $(ident|$(def1)|$(def2))}
    begin
      // use cascaded defaults
      result := Expand(result, key, keylen, {KeepMarker=}true, {Required=}false);
      if Value = nil then // fallback to the nested $default$
      begin
        Value := key;
        Len := keylen;
      end;
      while (result^ <> ending) and
            (result^ > ' ') do
        inc(result);
      if result^ = ending then
        inc(result);   // skip trailing $ or }
      goto trimmarker; // strip the selected value marker exactly once
    end;
    key := result;
    while (result^ <> ending) and
          not (result^ in [#0 .. #31, '|']) do
      inc(result);
    if result^ < ' ' then
      exit;
    if Value = nil then // fallback to the specified default
    begin
      Value := key;
      Len := result - key;
    end;
  end;
  inc(result); // skip trailing $ } )
trimmarker:
  if Value = nil then
  begin
    if Required and
       (jppStrictVariables in Options) and
       not (IfLevel in IfSkip) then
      MissingVariable(P);
    exit;
  end;
  if KeepMarker or
     (TPreprocMarker(Value^) > high(TPreprocMarker)) then
    exit;
  inc(Value); // trim marker
  dec(Len);
end;

function TPreproc.ExpandTo(P: PUtf8Char; W: TTextWriter): PUtf8Char;
var
  v: PUtf8Char;
  l: PtrInt;
  m: TPreprocMarker;
begin
  result := Expand(P, v, l, {KeepMarker=}true);
  if (v = nil) or
     (L <= 0) then // this $(ident) was not found - or void
    exit;
  m := TPreprocMarker(v^);
  if m = pmTemplate then
    exit; // { } [] not expanded in "string"
  if byte(m) <= byte(high(m)) then
  begin
    inc(v);
    dec(l);
    if m <> pmPlainString then
    begin
      W.AddNoJsonEscape(v, l); // no escape for pmConstNum or pmEscapedString
      exit;
    end;
  end; // out of range m would fallback to pmPlainString
  TJsonWriter(W).AddJsonEscape(v, l); // raw text needs some escape
end;

procedure TPreproc.DoEndif(var P: PUtf8Char);
begin
  if IfLevel <> 0 then
  begin
    exclude(IfSkip, IfLevel); // cleanup for debugging
    dec(IfLevel);
    if (IfLevel <> 0) and
       (IfLevel in IfSkip) then
      DoSkip(P); // continue skip as in DoIf()
  end
  else if (jppDebugComment in Options) and
          Assigned(OnAddDebugComment) then
    OnAddDebugComment('$endif$ with no prior $if')
end;

function ParseIfDollar(var P: PUtf8Char): TPreprocIf; // caller ensured P^='$'
begin
  result := piNone;
  case PCardinal(P)^ of
    ord('$') + ord('i') shl 8 + ord('f') shl 16 + ord(' ') shl 24:  // '$if '
      begin
        result := piIf;
        inc(P, 4);
      end;
    ord('$') + ord('i') shl 8 + ord('f') shl 16 + ord('d') shl 24:  // '$ifdef '
      if PCardinal(P + 3)^ = ord('d') + ord('e') shl 8 + ord('f') shl 16 +
                             ord(' ') shl 24 then
      begin
        inc(P, 7);
        result := piIfDef;
      end;
    ord('$') + ord('e') shl 8 + ord('l') shl 16 + ord('s') shl 24:  // '$else$'
      if cardinal(PWord(P + 4)^) = ord('e') + ord('$') shl 8 then
      begin
        inc(P, 6);
        result := piElse;
      end;
    ord('$') + ord('e') shl 8 + ord('n') shl 16 + ord('d') shl 24:  // '$endif$'
      if PCardinal(P + 3)^ = ord('d') + ord('i') shl 8 + ord('f') shl 16 +
                             ord('$') shl 24 then
      begin
        inc(P, 7);
        result := piEnd;
      end;
  end;
end;

procedure TPreproc.DoSkip(var P: PUtf8Char);
begin
  repeat
    P := PosChar(P, '$'); // use SSE2 on x86_64
    if P <> nil then
      case ParseIfDollar(P) of
        piNone:
          inc(P);
        piIf:
          begin
            dec(P, 4); // caller should detect and execute DslIf()
            exit;
          end;
        piIfDef:
          begin
            dec(P, 7);
            exit;
          end;
        piEnd:
          begin
            DoEndif(P);
            exit;
          end;
        piElse:
          if IfLevel = 0 then // paranoid
            exit
          else if IfLevel in IfSkip then
          begin
            exclude(IfSkip, IfLevel); // include until $end$
            exit;
          end
          else
            include(IfSkip, IfLevel);  // and continue skip loop
      end
      else
      begin
        P := @NULCHAR; // missing ending $
        break;
      end;
  until false;
end;

function TPreproc.DoIf(P: PUtf8Char): PUtf8Char;
var
  exp: TTextExpression;
  len, level: PtrInt;
  match: boolean;
begin // P^ = 'id$' or 'id = val$' from '$ifdef id$' or '$if id = val$'
  result := ParseTextExpression(P, exp, {altstopchar=}'$');
  if result = nil then
  begin
    result := @NULCHAR; // force <> nil but #0
    exit;
  end;
  while (exp.ValueLen > 0) and
        (exp.ValueStart[exp.ValueLen - 1] = ' ') do
    dec(exp.ValueLen);
  if exp.ValueLen = 0 then
    if result^ = '$' then // resolve $val$
    begin
      result := Expand(result, exp.ValueStart, len, {keepmarker=}false);
      if exp.ValueStart <> nil then
        exp.ValueLen := len;
      result := GotoNextNotSpace(result);
      if result^ <> '$' then
        exit;
    end
    else
      exit; // '$if id =$' is invalid syntax (ValueLen=-1 for $ifdef id$)
  if IfLevel < high(IfLevel) then
    if (IfLevel > 0) and
       (IfLevel in IfSkip) then // quickly skip all nested $if$ $endif$
    begin
      level := 0;
      while true do
        if result^ = #0 then
          exit
        else if result^ <> '$' then
          inc(result)
        else
          case ParseIfDollar(result) of
            piNone:
              inc(result);
            piIf,
            piIfDef:
              inc(level);
            piEnd:
              if level = 0 then
                break
              else
                dec(level);
          end;
      DoSkip(result);
      exit; // no inc(result) after DslSkip()
    end
    else
    begin
      len := 0; // need a PtrInt, not an integer
      exp.NameStart := DoFind(exp.NameStart, exp.NameLen, len);
      exp.NameLen := len;
      if (exp.NameStart <> nil) and
         (TPreprocMarker(exp.NameStart^) <= high(TPreprocMarker)) then
      begin
       inc(exp.NameStart); // trim marker after raw DoFind()
       dec(exp.NameLen);
      end;
      if exp.ValueLen < 0 then // $ifdef id$ just need DoFind() <> nil
        match := (exp.NameStart <> nil) and
                 (exp.NameLen > 0)
      else if (exp.ValueStart = nil) or
              (exp.ValueLen = 0) then
        match := (exp.NameStart = nil) or
                 (exp.NameLen = 0) // both void
      else
        match := EvaluateTextExpression(exp); // non-void = < > <= >= ~ ~~ * **
      inc(IfLevel);
      if match then // $if$ include [$else$ skip] $endif$
        exclude(IfSkip, IfLevel)
      else
      begin
        include(IfSkip, IfLevel);
        DoSkip(result);
        exit; // no inc(result) after DslSkip()
      end;
    end
  else if (jppDebugComment in Options) and
          Assigned(OnAddDebugComment) then
    OnAddDebugComment('too many nested $if$ (15 allowed)');
  if result^ = '$' then
    inc(result);
end;

function TPreproc.WasIf(var P: PUtf8Char): boolean;
begin
  result := true;
  case ParseIfDollar(P) of // called with P^ = '$'
    piIf,
    piIfDef: // complex $if $ifdef evaluation
      P := DoIf(P);
    piElse:        // $else$ just toggles skip flag
      if IfLevel > 0 then
        if IfLevel in IfSkip then
          exclude(IfSkip, IfLevel) // include until $end$
        else
        begin
          include(IfSkip, IfLevel); // skip until $end$
          DoSkip(P);
        end
      else if (jppDebugComment in Options) and
              Assigned(OnAddDebugComment) then
        OnAddDebugComment('$else$ with no prior $if');
    piEnd:         // $endif$
      DoEndif(P);
  else
    result := false;
  end;
end;

function IsTemplateLineComment(P: PUtf8Char): boolean;
  {$ifdef HASINLINE} inline; {$endif}
begin
  result := ((P^ = '#') or
             ((P^ = '/') and
              (P[1] = '/'))) and
            ((P[-1] <= ' ') or
             (P[-1] in ['{', '[', ',']));
end;

function GotoTemplateEnding(P: PUtf8Char): PUtf8Char;
var
  level: integer;
begin
  result := P + 1; // skip { [
  level := 0;
  repeat
    case result^ of
      #0:
        exit;
      '{',
      '[':
        inc(level);
      '}',
      ']':
        if level = 0 then
          break
        else
          dec(level);
      '"':
        result := GotoEndOfJsonString(result);
      '''':
        result := GotoEndOfQuotedString(result);
      '#',
      '/':
        if IsTemplateLineComment(result) then
        begin
          result := GotoNextLineSmall(result);
          continue;
        end;
    end;
    if result^ = #0 then
      exit; // unterminated quoted string
    inc(result);
  until false;
end;

procedure TPreproc.DoRegister(m: TPreprocMarker; k, v, ve: PUtf8Char; kl: PtrInt);
var
  beg, val: PUtf8Char;
  vm: TPreprocMarker;
  quote: AnsiChar;   // within a "string" or 'string' of a template
  l, vallen: PtrInt; // @vallen = PPtrInt
  comment: PShortString;
  tmp: TSynTempAdder;
begin
  tmp.Init;
  try
    tmp.AddDirect(AnsiChar(m)); // type: #0=template #1="string" #2=const/num
    quote := #0;
    repeat
      beg := v;
      while (v < ve) and
            (v^ <> '$') do
      begin
        if m = pmTemplate then
          if quote <> #0 then
          begin
            if v^ = quote then
              quote := #0
            else if (v^ = '\') and
                    (quote = '"') and
                    (v + 1 < ve) then
              inc(v); // ignore \" within "string" (not within 'string')
          end
          else if v^ in ['"', ''''] then
            quote := v^
          else if IsTemplateLineComment(v) then
            break; // # comment or // comment
        inc(v);
      end;
      tmp.Add(beg, v - beg);
      if v >= ve then
        break;
      if v^ = '$' then
        if (m = pmTemplate) and
           WasIf(v) then // $if$ $endif$
          continue
        else if (m = pmTemplate) and
                (quote = #0) and
                (v[1] = '"') then
          inc(v) // $".." is an ordinary ".." string within a template
        else
        begin
          // $ident$ ${ident} $env:NAME$ ${env:NAME} ExpandTo() into tmp
          v := Expand(v, val, vallen, {KeepMarker=}true);
          if val <> nil then
          begin
            vm := TPreprocMarker(val^);
            if (vallen > 0) and
               (byte(vm) <= byte(high(vm))) then
            begin
              inc(val);
              dec(vallen);
            end
            else
              vm := pmPlainString;
            if (vm = pmTemplate) and
               ((m = pmEscapedString) or
                (quote <> #0)) then
              continue; // same as ExpandTo(): no template inside a string
            if quote = '''' then
              for l := 0 to vallen - 1 do
                if (val[l] = '''') or
                   (val[l] < ' ') then
                begin
                  EPreprocException.RaiseU(
                    'Use double quotes for this template string expansion');
                end;
            if ((m = pmEscapedString) or
                (quote = '"')) and
               (vm = pmPlainString) then
              AdderJsonEscape(tmp, val, val + vallen)
            else
              tmp.Add(val, vallen);
          end;
        end
      else
      begin
        // # comment or // comment
        l := v - beg;
        while (l <> 0) and
              (beg[l - 1] = ' ') do
          dec(l); // trim right
        dec(tmp.Store.added, v - beg - l);
        tmp.AddDirect(#10); // preserve separator even just after a substitution
        v := GotoNextLineSmall(v);
      end;
    until v >= ve;
    Vars.Update(k, tmp.Buffer, kl, tmp.Size);
    if (jppDebugComment in Options) and
       Assigned(OnAddDebugComment) then
    begin
      comment := tmp.Buffer;
      if tmp.Size > 100 then
      begin
        comment^[0] := #100; // truncate to 100 chars seems enough for a comment
        AppendShort('... size=', comment^);
        AppendShortCardinal(tmp.Size, comment^);
      end
      else
        comment^[0] := AnsiChar(tmp.Size - 1); // we can append a small value
      AppendShort(' as $(', comment^);
      AppendShortBuffer(pointer(k), kl, high(comment^), pointer(comment));
      AppendShortCharSafe(')', comment^);
      OnAddDebugComment(comment^);
    end;
  finally
    tmp.Store.Done; // free memory - unlikely from heap
  end;
end;

function TPreproc.ParseSection(P: PUtf8Char): PUtf8Char;
var
  key, value: PUtf8Char;
  keylen: PtrInt;
  marker: TPreprocMarker;
label
  ok;
begin // called with P^ = '$$'
  result := P + 2; // allow '$$' or '$$ some text' markers
  if result^ = '$' then
  begin
    result := GotoNextLineSmall(result + 1);
    P := result; // P^ = line just after '$$$' = verbatim start
    repeat
      result := GotoNextNotSpace(GotoNextLineSmall(result));
      if result^ = #0 then
        exit; // unterminated $$$ block
    until (result^ = '$') and
          (cardinal(PWord(result + 1)^) = DOLLAR_16);
    if Assigned(OnVerbatim) then
      OnVerbatim(P, result - P);
    result := GotoNextLineSmall(result); // ignore trailing '$$$' line
    exit;
  end;
  repeat
    result := GotoNextLineSmall(result);
ok: result := GotoNextNotSpace(result);
    case result^ of
      #0:
        exit;
      '$':
        begin
          if result[1] = '$' then
            break;    // end of DSL section
          P := result;
          if not WasIf(P) then
            continue; // $ is not allowed in identifiers anyway
          result := P;
          goto ok;    // $if$ $else$ $endif$ conditional logic
        end;
      '#',
      '/':
        continue;     // comment line
      'i',
      'I':
        if ((IncludeFolder <> '') or
            (jppIncludeAbsolute in Options) or
            (jppStrictInclude in Options)) and
           (result[1] in ['n', 'N']) then
          case IdemPCharSep(result + 2, 'CLUDE |SERT |') of
            0:
              begin
                DoInclude(GotoNextNotSpace(result + 8), {verbatim=}false);
                continue; // this is a reserved keyword, never an identifier
              end;
            1:
              begin
                DoInclude(GotoNextNotSpace(result + 7), {verbatim=}true);
                continue; // this is a reserved keyword, never an identifier
              end;
          end;
    end;
    key := result;
    repeat
      inc(result);
    until result^ in [#0 .. ' ', '=', ':', '$', '|'];
    keylen := result - key;
    result := GotoNextNotSpace(result);
    if not (result^ in ['=', ':']) then
      continue;       // $ and | are not allowed in identifiers
    while result^ in ['=', ':', ' '] do
      inc(result);    // allow := or == syntax
    marker := pmEscapedString;
    value := result + 1; // early to make Delphi happy - exclude starting { [ "
    case result^ of
      #0:
        exit;
      '{',
      '[': // value = whole {..}/[..] text block
        begin
          result := GotoTemplateEnding(result);
          DoRegister(pmTemplate, key, value, result, keylen);
          continue; // has been expanded and processed for any nested $if$
        end;
      '"':
        result := GotoEndOfJsonString(result);   // handles \" the JSON way
      '''':
        result := GotoEndOfQuotedString(result); // ignore double quotes within
    else
      begin
        value := result;
        while not (result^ in [#0 .. #31]) do
        begin
          // detect real // comments but keep valid http://... content
          if ((result^ = '#') or
              ((result^ = '/') and
               (result[1] = '/'))) and
             ((result = value) or
              (result[-1] <= ' ')) then
            break;
          // unquoted value in $$ DSL section = till end of line or comment
          if result^ in ['\', '"'] then
            marker := pmPlainString; // would need W.AddJsonEscape()
          inc(result);
        end;
        while (result > value) and
              (result[-1] = ' ') do
          dec(result); // trim right
        if IsConstantOrNumberJson(value, result - value) then
          marker := pmConstNum;
      end;
    end;
    DoRegister(marker, key, value, result, keylen);
  until false;
  result := GotoNextLineSmall(result); // ignore ending '$$...' marker line
end;

procedure TPreproc.DoInclude(P: PUtf8Char; Verbatim: boolean);
var
  tmp: ShortString; // bounded expanded name, never silently truncated
  v: PUtf8Char;
  vlen: PtrInt;     // @vlen = PPtrInt
  c, quote: AnsiChar;
  txt: RawUtf8;     // UTF-8 file name or content
  fn: TFileName;    // RTL file name
begin
  tmp[0] := #0;
  quote := P^;
  if quote in ['"', ''''] then
    inc(P)
  else
    quote := #0;
  while not (P^ in [#0, '"', '''', #13, #10]) do
  begin
    if (quote = #0) and
       ((P^ = '#') or
        ((P^ = '/') and
         (P[1] = '/') and
         (P[-1] <= ' '))) then
      break;
    if P^ = '$' then
    begin
      P := Expand(P, v, vlen, {KeepMarker=}false);
      if v <> nil then
      begin
        if vlen > high(tmp) - ord(tmp[0]) then
        begin
          IncludeError('', 'expanded file name exceeds 255 bytes');
          exit;
        end;
        AppendShortBuffer(pointer(v), vlen, high(tmp), @tmp);
      end;
    end
    else
    begin
      if ord(tmp[0]) = high(tmp) then
      begin
        IncludeError('', 'expanded file name exceeds 255 bytes');
        exit;
      end;
      c := P^;
      if c = InvertedPathDelim then
        c := PathDelim;
      AppendShortCharSafe(c, tmp);
      inc(P);
    end;
  end;
  if (quote <> #0) and
     (P^ <> quote) then
  begin
    IncludeError('', 'unterminated quoted file name');
    exit;
  end;
  while (tmp[0] <> #0) and
        (tmp[ord(tmp[0])] <= ' ') do
    dec(tmp[0]);
  if tmp[0] = #0 then
  begin
    IncludeError('', 'empty file name');
    exit;
  end;
  if IncludeDepth >= DSL_INCLUDE_DEPTH then
  begin
    IncludeError('', 'include nesting exceeds 4 levels');
    exit;
  end;
  fn := NormalizeFileName(Utf8DecodeToString(@tmp[1], ord(tmp[0])));
  if IsExpandedPath(fn) then
  begin
    if not (jppIncludeAbsolute in Options) then
    begin
      IncludeError(fn, 'absolute paths are disabled');
      exit;
    end;
  end
  else if (IncludeFolder <> '') and
          SafePathName(fn) then
    fn := IncludeFolder + fn
  else
  begin
    IncludeError(fn, 'relative path is unsafe or no include root was supplied');
    exit;
  end;
  if not FileExists(fn) then
  begin
    if not (jppAllowMissingInclude in Options) then
      IncludeError(fn, 'file not found');
    exit;
  end;
  txt := RawUtf8FromFile(fn); // supports BOM and UTF-16 encoding
  if txt = '' then
  begin
    IncludeError(fn, 'empty or unreadable include file');
    exit;
  end;
  CheckText(pointer(txt), length(txt), 'included file');
  if Statistics <> nil then
  begin
    if Verbatim then
      inc(Statistics^.InsertFiles)
    else
      inc(Statistics^.IncludeFiles);
    inc(Statistics^.IncludeBytes, length(txt));
  end;
  inc(IncludeDepth);
  try
    if Verbatim then
      OnVerbatim(pointer(txt), length(txt))
    else if not OnAppend(pointer(txt)) then
      IncludeError(fn, 'included content could not be parsed');
  finally
    dec(IncludeDepth);
  end;
end;

procedure TPreproc.JsonVerbatim(P: PUtf8Char; Len: PtrInt);
var
  tmp: TSynTempBuffer;
  bak: TPreprocAbstract;
begin
  if P[Len] <> #0 then
  begin
    tmp.Init(P, Len); // $$$ blocks are not necessarily zero-terminated
    P := tmp.buf;
  end
  else
    tmp.buf := nil;
  bak := JsonParser^.FmtPreproc;
  try
    JsonParser^.FmtPreproc := nil; // insert is parsed, but never expanded
    if not JsonParser^.Reformat(P) then
      IncludeError('', 'inserted or verbatim content could not be parsed');
  finally
    JsonParser^.FmtPreproc := bak;
    tmp.Done;
  end;
end;

function PreprocJsonStart(P: PUtf8Char): PUtf8Char;
begin
  // same look-ahead as AddJsonReformat(), before enclosing an implicit object
  result := P;
  repeat
    result := GotoNextNotSpace(result);
    if result^ = '#' then
      result := GotoNextLineSmall(result + 1)
    else if (result^ = '/') and
            (result[1] in ['/', '*']) then
    begin
      P := GotoEndOfSlashComment(result);
      if P = result then
        exit; // preserve an incomplete comment for the parser
      result := P;
    end
    else if cardinal(PWord(result)^) = DOLLAR_16 then
    begin
      repeat
        inc(result);
        if result^ = #0 then
          exit;
      until cardinal(PWord(result)^) = DOLLAR_16;
      result := GotoNextLineSmall(result + 2);
    end
    else
      break;
  until result^ = #0;
end;

function JsonPreprocessToWriter(P: PUtf8Char; W: TJsonWriter;
  Format: TTextWriterJsonFormat; const Settings: TPreprocSettings): boolean;
var
  preproc: TPreproc;
  parser: TJsonParser;
  opt: TTextWriterOptions;
  start, stop: PUtf8Char;
  level: integer;
  implicit: boolean;
begin
  result := false;
  if (P = nil) or
     (W = nil) then
    exit;
  P := GotoNextNotSpace(P);
  if P^ = #0 then
    exit;
  preproc := nil;
  opt := W.CustomOptions;
  level := W.HumanReadableLevel;
  try
    if (jppValidateUtf8 in Settings.Flags) and
       not IsValidUtf8NotVoid(P, StrLen(P)) then
      EPreprocException.RaiseU('Input is not valid UTF-8');
    if not (jppNoExpand in Settings.Flags) then
    begin
      preproc := TPreproc.Create(Settings.Flags, Settings.IncludeRoot);
      preproc.ApplySettings(Settings);
    end;
    if Format <> jsonHumanReadable then
      W.CustomOptions := opt + [twoIndentSpaces];
    implicit := jppJsonImplicitObject in Settings.Flags;
    if implicit then
    begin
      start := PreprocJsonStart(P);
      implicit := not (start^ in ['{', '[']);
      if implicit and
         (start^ <> #0) then
      begin
        parser.Init({strict=}true, nil);
        stop := parser.GotoEnd(start);
        if (stop <> nil) and
           (PreprocJsonStart(stop)^ = #0) then
          implicit := false; // a scalar may have leading/trailing comments
      end;
    end;
    parser.InitReformat(Format, W, preproc);
    if jppNoComments in Settings.Flags then
      exclude(parser.Fmt, jrfComments);
    if preproc <> nil then
    begin
      preproc.JsonParser := @parser;
      preproc.OnVerbatim := preproc.JsonVerbatim; // propagate insert failures
    end;
    if implicit then
    begin
      W.AddDirect('{');
      W.HumanReadableLevel := level + 1;
      parser.Stack[0] := parser.State;
      parser.StackCount := 1; // the implicit object remains open until below
      parser.State := stObjectNameFirst;
    end;
    result := parser.Reformat(P) and
              (parser.StackCount = ord(implicit));
    if implicit and
       result then
    begin
      if (jrfTrailingComma in parser.Fmt) and
         not (parser.State in [stObjectNameFirst, stValueFirst]) then
        W.AddDirect(',');
      W.HumanReadableLevel := level;
      if jrfIndent in parser.Fmt then
        W.AddCRAndIndent;
      W.AddDirect('}');
    end;
  finally
    W.HumanReadableLevel := level;
    W.CustomOptions := opt;
    preproc.Free;
  end;
end;

function JsonPreprocessFromFile(const FileName: TFileName;
  const Settings: TPreprocSettings): RawUtf8;
var
  source: RawUtf8;
  config: TPreprocSettings;
  fn: TFileName;
  temp: TTextWriterStackBuffer;
  w: TJsonWriter;
begin
  fn := ExpandFileName(FileName);
  config := Settings;
  if config.IncludeRoot = '' then
    config.IncludeRoot := ExtractFilePath(fn);
  try
    source := RawUtf8FromFile(fn);
    if source = '' then
      EPreprocException.RaiseU('Empty or unreadable configuration');
    if PosChar(pointer(source), length(source), #0) <> nil then
      EPreprocException.RaiseU('Input contains a zero byte');
    w := TJsonWriter.CreateOwnedStream(temp);
    try
      if not JsonPreprocessToWriter(pointer(source), w, jsonCompact, config) then
        EPreprocException.RaiseU('Invalid preprocessed JSON');
      w.SetText(result);
    finally
      w.Free;
    end;
    if not IsValidJson(result, {strict=}true) then
      EPreprocException.RaiseU('Invalid preprocessed JSON');
  except
    on E: EPreprocException do
      EPreprocException.RaiseUtf8('%: %', [fn, E.Message]);
  end;
end;

function JsonPreprocess(const Json: RawUtf8; Format: TTextWriterJsonFormat;
  Flags: TPreprocFlags; const IncludeRoot: TFileName): RawUtf8;
var
  preproc: TPreproc;
begin
  preproc := TPreProc.Create(Flags, IncludeRoot);
  try
    preproc.CheckText(pointer(Json), length(Json), 'input');
    if not JsonBufferReformat(pointer(Json), result, Format, preproc) then
      FastAssignNew(result);
  finally
    preproc.Free;
  end;
end;

function JsonPreprocessToFile(const Json: RawUtf8; const Dest: TFileName;
  Format: TTextWriterJsonFormat; Flags: TPreprocFlags; const IncludeRoot: TFileName): boolean;
var
  preproc: TPreproc;
begin
  preproc := TPreProc.Create(Flags, IncludeRoot);
  try
    preproc.CheckText(pointer(Json), length(Json), 'input');
    result := JsonBufferReformatToFile(pointer(Json), Dest, Format, preproc);
  finally
    preproc.Free;
  end;
end;

function JsonPreprocessToStream(const Json: RawUtf8; Dest: TStream;
  Format: TTextWriterJsonFormat; Flags: TPreprocFlags; const IncludeRoot: TFileName): boolean;
var
  preproc: TPreproc;
begin
  preproc := TPreProc.Create(Flags, IncludeRoot);
  try
    preproc.CheckText(pointer(Json), length(Json), 'input');
    result := JsonBufferReformatToStream(pointer(Json), Dest, Format, preproc);
  finally
    preproc.Free;
  end;
end;


{ TPreprocText }

type
  /// called from TextPreprocess/TextPreprocessToFile
  TPreprocText = class(TPreproc)
  protected
    W: TTextWriter;
    LineFeed: cardinal;    // e.g. #13#10 encoded as 32-bit constant
    LineFeedLen: cardinal; // e.g. 2
    // TPreprocAbstract OnAppend/OnVerbatim/OnAddDebugComment callbacks
    function TextAppend(P: PUtf8Char): boolean;
    procedure TextVerbatim(P: PUtf8Char; Len: PtrInt);
    procedure TextComment(const info: ShortString);
  public
    function TextPreprocessToWriter(P: PUtf8Char; Dest: TTextWriter): boolean;
  end;

procedure TPreprocText.TextVerbatim(P: PUtf8Char; Len: PtrInt);
begin
  W.AddNoJsonEscape(P, Len);
end;

procedure TPreprocText.TextComment(const info: ShortString);
begin
  W.AddShort4(LineFeed, LineFeedLen);
  W.AddShort('# debug: ');
  W.AddShort(info);
  PCardinal(W.B + 1)^ := LineFeed;
  inc(W.B, LineFeedLen);
end;

function TPreprocText.TextAppend(P: PUtf8Char): boolean;
var
  B, v: PUtf8Char;
  l: PtrInt;
begin
  result := false;
  if (P = nil) or
     (W = nil) then
    exit;
  repeat
    // copy all literal text preceding the next '$'
    B := P;
    while (P^ <> #0) and
          (P^ <> '$') do
      inc(P);
    if P > B then
      W.AddNoJsonEscape(B, P - B);
    if P^ = #0 then
      break;
    if P[1] = '$' then
      // $$ ... $$ or $$$ ... $$$
      P := ParseSection(P)
    else if WasIf(P) then
      // $if$ / $else$ / $endif$ - WasIf updates P, potentially skipping content
      continue
    else if P[1] in ['(', '{'] then
    begin
      // $(ident) or ${ident}
      P := Expand(P, v, l, {KeepMarker=}false);
      if v <> nil then
        W.AddNoJsonEscape(v, l);
    end
     else
    begin
      // '$' is kept verbatim (e.g. $ident$ is not expanded in text mode)
      W.AddDirect('$');
      inc(P);
    end;
  until false;
  result := true;
end;

function TPreprocText.TextPreprocessToWriter(P: PUtf8Char; Dest: TTextWriter): boolean;
var
  B: PUtf8Char;
begin
  result := false;
  if (P = nil) or
     (Dest = nil) then
    exit;
  // setup the callbacks
  W := Dest;
  OnAppend := TextAppend;
  OnVerbatim := TextVerbatim;
  if jppDebugComment in Options then
  begin
    OnAddDebugComment := TextComment;
    // detect the first source line feed for proper TextComment() mimics
    B := P;
    while not (P ^ in [#0, #10, #13]) do
      inc(P);
    if P^ = #13 then
    begin
      LineFeed := EOLW;
      LineFeedLen := 2;
    end
    else
    begin
      LineFeed := 10;
      LineFeedLen := 1;
    end;
    P := B;
  end;
  result := TextAppend(P);
end;


function TextPreprocessToWriter(P: PUtf8Char; W: TTextWriter;
  const Settings: TPreprocSettings): boolean;
var
  preproc: TPreprocText;
  len: PtrInt;
begin
  result := false;
  if (P = nil) or
     (W = nil) then
    exit;
  len := 0;
  if Settings.Flags * [jppNoExpand, jppValidateUtf8] <> [] then
    len := StrLen(P);
  if (jppValidateUtf8 in Settings.Flags) and
     (len <> 0) and
     not IsValidUtf8NotVoid(P, len) then
    EPreprocException.RaiseU('Input is not valid UTF-8');
  if jppNoExpand in Settings.Flags then
  begin
    W.AddNoJsonEscape(P, len);
    result := true;
    exit;
  end;
  preproc := TPreprocText.Create(Settings.Flags, Settings.IncludeRoot);
  try
    preproc.ApplySettings(Settings);
    result := preproc.TextPreprocessToWriter(P, W);
  finally
    preproc.Free;
  end;
end;


function TextPreprocessToStream(const Text: RawUtf8; Dest: TStream;
  Flags: TPreprocFlags; const IncludeRoot: TFileName): boolean;
var
  preproc: TPreprocText;
  W: TTextWriter;
  temp: TBuffer128K;
begin
  result := false;
  if (Text = '') or
     (Dest = nil) then
    exit;
  preproc := TPreprocText.Create(Flags, IncludeRoot);
  try
    preproc.CheckText(pointer(Text), length(Text), 'input');
    W := TTextWriter.Create(Dest, @temp, SizeOf(temp));
    try
      result := preproc.TextPreprocessToWriter(pointer(Text), W);
      W.FlushFinal;
    finally
      W.Free;
    end;
  finally
    preproc.Free;
  end;
end;

function TextPreprocess(const Text: RawUtf8; Flags: TPreprocFlags;
  const IncludeRoot: TFileName): RawUtf8;
var
  S: TRawByteStringStream;
begin
  S := TRawByteStringStream.Create;
  try
    TextPreprocessToStream(Text, S, Flags, IncludeRoot);
    result := S.DataString;
  finally
    S.Free;
  end;
end;

function TextPreprocessToFile(const Text: RawUtf8; const Dest: TFileName;
  Flags: TPreprocFlags; const IncludeRoot: TFileName): boolean;
var
  F: TStream;
begin
  try
    F := TFileStreamEx.Create(Dest, fmCreate);
    try
      result := TextPreprocessToStream(Text, F, Flags, IncludeRoot);
    finally
      F.Free;
    end;
  except
    on Exception do
      result := false;
  end;
end;


{ ********** Source Code Generation Functions }

function IsReservedKeyWord(const aName: RawUtf8): boolean;
var
  up: TByteToAnsiChar;
begin
  UpperCopy255Buf(@up, pointer(aName), length(aName))^ := #0;
  result := FastFindPUtf8CharSorted(
    @RESERVED_KEYWORDS, high(RESERVED_KEYWORDS), @up) >= 0; // O(log(n)) search
end;

function SanitizePascalName(const aName: RawUtf8; KeyWordCheck: boolean): RawUtf8;
begin
  CamelCase(aName, result);
  if result = '' then
    ESynUnicode.RaiseFmt(nil, 'Unexpected SanitizePascalName(%s)', [aName]);
  result[1] := NormToUpperAnsi7[result[1]]; // ensure PascalCase
  if KeyWordCheck and
     IsReservedKeyWord(result) then
    result := '_' + result; // avoid identifier name collision
end;

function BinToSource(const ConstName, Comment: RawUtf8; Data: pointer;
  Len, PerLine: PtrInt; const Suffix: RawUtf8; LF: TLineFeed): RawUtf8;
var
  W: TTextWriter;
  temp: TTextWriterStackBuffer;
begin
  FastAssignNew(result);
  if (Data = nil) or
     (Len <= 0) or
     (PerLine <= 0) then
    exit;
  W := TTextWriter.CreateOwnedStream(temp);
  try
    BinToSource(W, ConstName, Comment, Data, Len, PerLine, LINE_FEED[LF]);
    if Suffix <> '' then
    begin
      W.AddString(Suffix);
      W.AddShort(LINE_FEED[LF]);
    end;
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function BinToSource(const ConstName, Comment: RawUtf8;
  const Data: RawByteString; PerLine: PtrInt; const Suffix: RawUtf8;
  LF: TLineFeed): RawUtf8;
begin
  result := BinToSource(ConstName, Comment, pointer(Data), length(Data),
    PerLine, Suffix, LF);
end;

procedure BinToSource(Dest: TTextWriter; const ConstName, Comment: RawUtf8;
  Data: pointer; Len, PerLine: PtrInt; const LF: ShortString);
var
  line, i: PtrInt;
  P: PByte;
begin
  if (Dest = nil) or
     (Data = nil) or
     (Len <= 0) or
     (PerLine <= 0) then
    exit;
  Dest.AddShorter('const');
  if Comment <> '' then
    Dest.Add('%  // %', [LF, Comment]);
  Dest.Add('%  %: array[0..%] of byte = (', [LF, ConstName, Len - 1]);
  P := pointer(Data);
  repeat
    Dest.AddShorter(LF);
    Dest.AddDirect(' ', ' ', ' ');
    line := MinPtrInt(Len, PerLine);
    for i := 1 to line do
    begin
      Dest.AddDirect(' ', '$');
      Dest.AddByteToHexLower(P^);
      inc(P);
      Dest.AddComma;
    end;
    dec(Len,line);
  until Len = 0;
  Dest.CancelLastComma;
  Dest.Add(');%  %_LEN = SizeOf(%);%', [LF, ConstName, ConstName, LF]);
end;

procedure TextToSource(Dest: TTextWriter; P: PUtf8Char; const LF: ShortString);
var
  line: string[87];
  inquote: boolean;
begin
  if P = nil then
    exit;
  inquote := false;
  line[0] := #0;
  while P^ <> #0 do
  begin
    if line[0] = #0 then
      PCardinal(@line)^ := $202002
    else if line[0] > #75 then
    begin
      if inquote then
        AppendShortChar('''', @line);
      inquote := false;
      AppendShortTwoChars(ord(' ') + ord('+') shl 8, @line);
      AppendShort(LF, line);
      Dest.AddShort(line);
      PCardinal(@line)^ := $202002;
    end;
    if (P^ < ' ') = inquote then
    begin
      AppendShortChar('''', @line);
      inquote := not inquote;
    end;
    if P^ in [#32 .. #126] then
      if P^ = '''' then
        AppendShortTwoChars(ord('''') + ord('''') shl 8, @line)
      else
        AppendShortChar(P^, @line)
    else
    begin // control chars or 8-bit high values (may not be true UTF-8)
      AppendShortChar('#', @line);
      AppendShortByte(ord(P^), @line);
    end;
    inc(P);
  end;
  if line[0] = #0 then
    exit;
  if inquote then
    AppendShortChar('''', @line);
  AppendShort(LF, line);
  Dest.AddShort(line);
end;

function TextToSource(const Text: RawUtf8; LF: TLineFeed): RawUtf8;
var
  W: TTextWriter;
  temp: TTextWriterStackBuffer;
begin
  FastAssignNew(result);
  if Text = '' then
    exit;
  W := TTextWriter.CreateOwnedStream(temp);
  try
    TextToSource(W, pointer(Text), LINE_FEED[LF]);
    W.SetText(result);
  finally
    W.Free;
  end;
end;

function TextToSourceShort(const Text: RawUtf8; LF: TLineFeed): ShortString;
var
  temp: TLocalWriter;
begin
  TextToSource(temp.Init(result), pointer(Text), LINE_FEED[LF]);
  temp.Done;
end;


procedure InitializeUnit;
var
  esc: PAnsiCharToByte;
  c: AnsiChar;
begin
  // HTML Efficient Parsing
  esc := @HTML_ESC[hfAnyWhere]; // HTML_ESCAPED[1..4] = &lt; &gt; &amp; &quot;
  esc[#0]  := 1;
  esc['<'] := 1;
  esc['>'] := 2;
  esc['&'] := 3;
  esc['"'] := 4;
  esc := @HTML_ESC[hfOutsideAttributes];
  esc[#0]  := 1;
  esc['<'] := 1;
  esc['>'] := 2;
  esc['&'] := 3;
  esc := @HTML_ESC[hfWithinAttributes];
  esc[#0]  := 1;
  esc['&'] := 3;
  esc['"'] := 4;
  _AddHtmlEscape := __AddHtmlEscape;
  // XML Efficient Parsing
  FillCharFast(XML_ESC, 32, 9); // ignore the invalid #0 .. #31 control chars
  esc := @XML_ESC; // XML_ESCAPED[] = &#x09 &#x0a &#x0d &lt &gt &amp &quot &apos
  esc[#0]   := 1;   // go out of loop to abort
  esc[#9]   := 1;
  esc[#10]  := 2;
  esc[#13]  := 3;
  esc['<']  := 4;
  esc['>']  := 5;
  esc['&']  := 6;
  esc['"']  := 7;
  esc[''''] := 8;
  FillCharFast(XML_KIND, 33, 1); // #0..#32 " ' / < > = ?
  esc := @XML_KIND;
  esc['"']  := 1;
  esc[''''] := 1;
  esc['/']  := 1;
  esc['<']  := 1;
  esc['>']  := 1;
  esc['=']  := 1;
  esc['?']  := 1;
  // TOML Efficient Parsing
  for c := #0 to #31 do // control chars are refused but in """ or '''
    TOML_CHARS[c] := [tcBasicEnd, tcLiteralEnd, tcCommentEnd];
  TOML_CHARS[#9] := [];
  TOML_CHARS[#127] := TOML_CHARS[#0];
  include(TOML_CHARS['"'], tcBasicEnd);
  include(TOML_CHARS['\'], tcBasicEnd);
  include(TOML_CHARS[''''], tcLiteralEnd);
  for c := #0 to #127 do
    if c in ['A'..'Z', 'a'..'z', '0'..'9', '-', '_'] then
      include(TOML_CHARS[c], tcBare);
end; // EMOJI_*[] constants are delayed via explicit EmojiInit

initialization
  InitializeUnit;

end.
