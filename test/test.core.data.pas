/// regression tests for high-level mormot.core.* units
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.core.data;

interface

{$I ..\src\mormot.defines.inc}

// if defined, uses fmtbcd and include TTestCoreProcess._TBcd
{.$define TEST_DBRAD}

{$ifdef FPC}
  {$define TEST_DBRAD} // assume we have this unit on FPC
{$endif FPC}


// if defined, TTestCoreProcess.JSONBenchmark will include some other libraries

// on my Laptop, parsing the 1MB People.json expanded array on Win32:
  // TOrmTableJson    = 507 MB/s    (the parser dedicated to ORM resultset)
  // TDocVariantData  = 169 MB/s    (custom variant time with late binding)
  // DynArrayLoadJson = 332 MB/s    (dynamic array of records via cached RTTI)

{$define JSONBENCHMARK_FPJSON}         // fpjson = 24 MB/s
{.$define JSONBENCHMARK_JSONTOOLS}     // jsontools = 38 MB /s
{.$define JSONBENCHMARK_LGENERICS}     // lgenerics = 48 MB /s

{.$define JSONBENCHMARK_DELPHIJSON}    // Delphi system.json = 5.8 MB/s on XE8
{.$define JSONBENCHMARK_JDO}           // JsonDataObjects = 103 MB/s
{.$define JSONBENCHMARK_SO} // SuperObject = 35 MB/s on Delphi, 10.5 MB/s on FPC
{.$define JSONBENCHMARK_XSO}           // X-SuperObject = 1.5 MB/s
{.$define JSONBENCHMARK_GRIJJY}        // Grijjy = 54 MB/s
{.$define JSONBENCHMARK_DWS}           // dwsJSON = 97 MB/s
{.$define JSONBENCHMARK_WSFT}          // WinSoft JSON = 27 MB/s


uses
  sysutils,
  classes,
  variants,
  {$ifdef FPC}
  {$undef JSONBENCHMARK_DELPHIJSON} // system.json is not available on FPC
  {$ifdef JSONBENCHMARK_FPJSON}
  fpjson,
  jsonparser,
  {$endif JSONBENCHMARK_FPJSON}
  {$ifdef JSONBENCHMARK_JSONTOOLS}
  jsontools,
  {$endif JSONBENCHMARK_JSONTOOLS}
  {$else}
  typinfo, // for proper Delphi inlining
  {$undef JSONBENCHMARK_FPJSON} // fpjson is not available on Delphi
  {$ifdef JSONBENCHMARK_DELPHIJSON}
  system.json,
  {$endif JSONBENCHMARK_DELPHIJSON}
  {$ifdef JSONBENCHMARK_JDO}
  JsonDataObjects,
  {$endif JSONBENCHMARK_JDO}
  {$endif FPC}
  {$ifdef JSONBENCHMARK_SO}
  SuperObject,
  SuperTypes,
  {$endif JSONBENCHMARK_SO}
  {$ifdef JSONBENCHMARK_XSO}
  XSuperObject,
  {$endif JSONBENCHMARK_XSO}
  {$ifdef JSONBENCHMARK_GRIJJY}
  Grijjy.Bson,
  {$endif JSONBENCHMARK_GRIJJY}
  {$ifdef JSONBENCHMARK_DWS}
  dwsJson,
  {$endif JSONBENCHMARK_DWS}
  {$ifdef JSONBENCHMARK_WSFT}
  WinJson,
  {$endif JSONBENCHMARK_WSFT}
  {$ifdef JSONBENCHMARK_LGENERICS}
  lgUtils,
  lgJson,
  {$endif JSONBENCHMARK_LGENERICS}
  mormot.core.base,
  mormot.core.os,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.datetime,
  mormot.core.data,
  mormot.core.rtti,
  mormot.core.json,
  mormot.core.fmt,
  mormot.core.i18n,
  mormot.core.variants,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.core.perf,
  mormot.core.search,
  mormot.core.mustache,
  mormot.core.threads,
  mormot.core.log,
  mormot.core.zip,
  mormot.crypt.zip,
  mormot.core.test,
  mormot.lib.z,
  mormot.lib.lizard,
  mormot.lib.bzip2,
  {$ifdef OSWINDOWS}
  mormot.lib.win7zip,
  {$endif OSWINDOWS}
  mormot.net.sock,
  mormot.db.core,
  mormot.db.nosql.bson,
  {$ifndef MONGO_OLDPROTOCOL}
  mormot.db.nosql.mongodb,
  {$endif MONGO_OLDPROTOCOL}
  {$ifdef TEST_DBRAD}
  fmtbcd,
  mormot.db.rad,
  mormot.db.rad.ui,
  mormot.db.rad.ui.orm,
  {$endif TEST_DBRAD}
  mormot.orm.base,
  mormot.orm.core,
  mormot.rest.client,
  mormot.rest.server,
  mormot.net.client,
  mormot.net.server,
  mormot.net.proxy,
  mormot.net.ldap,
  test.core.base;

{$ifdef FPC_EXTRECORDRTTI}
  {$rtti explicit fields([vcPublic])} // mantadory :(
{$endif FPC_EXTRECORDRTTI}

type
  /// this test case will test most high-level functions, classes and types
  // defined and implemented in the mormot.core.*.pas units
  TTestCoreProcess = class(TSynTestCase)
  protected
    procedure Setup; override;
    procedure TDocVariantDepth;
    function CompareRow(const V1, V2: variant): PtrInt;
    procedure MustacheTranslate(var English: string);
    procedure MustacheHelper(const Value: variant; out Result: variant);
    procedure XmlWalk(var p: TXmlParser; kind: TXmlToken;
      const name: RawUtf8 = ''; const value: RawUtf8 = '');
    procedure XmlExpectRaise(Expected: TXmlParserError; const Context: string;
      const Xml: RawUtf8; Options: TXmlParserOptions = []);
    procedure RunGolden(const Name, Yaml, ExpectedJson: RawUtf8);
    procedure RunYaml(const Yaml: array of const);
    procedure RunFile(const Yaml: array of const);
    procedure YamlExpectRaise(const Name, Yaml: RawUtf8);
    procedure TomlExpectError(const Toml, Expected: RawUtf8; Line: integer);
    /// TLanguageFile table load and translation with fallback
    procedure I18nLanguageTable;
    /// TLanguageFiles registry, thread language and Mustache wiring
    procedure I18nLanguagesRegistry;
    /// global hooks: captions and date/time rendering
    procedure I18nGlobalHooks;
    /// GNU gettext .po parsing into a TLanguageFile table
    procedure I18nPoFormat;
    /// GNU gettext .mo binary parsing into a TLanguageFile table
    procedure I18nMoFormat;
    /// INI and YAML parsing, and the per-extension file loaders
    procedure I18nIniAndFiles;
    /// the FPC resourcestring table rewriting channel
    procedure I18nResourceStrings;
    /// validate JOP like processing
    procedure TestJopProcess;
  public
    /// SAX-level tokens over elements, attributes, text and CData
    procedure XmlSaxTokens;
    /// the five predefined entities and numeric character references
    procedure XmlSaxEntities;
    /// xpoStripNamespacePrefix/xpoKeepComments/xpoKeepPI/xpoKeepWhiteSpace
    procedure XmlSaxOptions;
    /// malformed input and the "basic profile" rejection set (e.g. DTD)
    procedure XmlSaxErrors;
    /// buffer/nesting/entity boundaries which no other test does cover
    // - markup ending at the very last byte of the input, oversized numeric
    // references, the 255 nesting levels limit, 127-bytes names, and input
    // buffers with no #0 terminator nor any readable byte after their end
    procedure XmlSaxBoundaries;
    /// XmlToVariant/TryXmlToVariant/XmlToJson/JsonToXml/VariantToXml conversions
    procedure XmlToVariant;
    /// Find/Next/Consume* methods
    procedure XmlParserConsume;
    /// parse YAML happy paths and compare TDocVariantData.ToJson
    procedure YamlParseGoldenReferences;
    /// parse then serialize then parse, compare equivalence
    procedure YamlRoundtrip;
    /// unsupported constructs must raise EYamlException with line info
    procedure YamlErrorCases;
    /// YamlFileToVariant reads via OS file I/O
    procedure YamlFileApi;
    /// pathological deep nesting must raise EYamlException, not EStackOverflow
    // - covers the Stripe 6 MB spec3 public stress-test failure mode
    procedure YamlRecursionDepth;
    /// an OpenAPI-shaped spec in YAML must yield the same TDocVariantData
    // as its JSON counterpart - this is the invariant mopenapi relies on
    procedure YamlOpenapiEquivalence;
    /// TOML documents compared with their expected JSON
    procedure TomlGolden;
    /// TOML values stored with the expected TDocVariant types
    procedure TomlTypes;
    /// invalid TOML returns the expected error message and line number
    procedure TomlErrors;
    /// TDocVariant or JSON written as TOML, then parsed back
    procedure TomlWriter;
    /// TSynJsonFileSettings loaded from and saved as a TOML file
    procedure TomlSettings;
    /// run the valid and invalid TOML 1.1 cases of toml-lang/toml-test
    // - is skipped if its archive is not available and can not be downloaded
    procedure TomlConformance;
  published
    /// some low-level RTTI access
    // - especially the field type retrieval from published properties
    procedure _RTTI;
    /// validate some internal data structures like TLockedList
    procedure DataStructures;
    /// some low-level Url encoding from parameters
    procedure UrlEncoding;
    /// some low-level JSON encoding/decoding
    procedure EncodeDecodeJSON;
    /// some performance numbers about JSON parsing and generating
    procedure JSONBenchmark;
    /// HTML generation from Wiki Or Markdown syntax
    procedure WikiMarkdownToHtml;
    /// some low-level variant process
    procedure Variants;
    /// test the Mustache template rendering unit
    procedure MustacheRenderer;
    /// variant-based JSON/BSON document process
    // - note: we can't run this in a background thread due to interning tests
    procedure _TDocVariant;
    /// IDocList / IDocDict wrappers
    procedure _IDocAny;
    {$ifdef TEST_DBRAD}
    /// our TBcd wrapper functions
    procedure _TBcd;
    /// read-only TDataSet over ragged and reordered TDocVariant rows
    procedure _TDocVariantArrayDataSet;
    {$endif TEST_DBRAD}
    /// low-level TDecimal128 decimal value process (as used in BSON)
    procedure _TDecimal128;
    /// BSON process (using TDocVariant)
    procedure _BSON;
    /// test SELECT statement parsing
    procedure _TSelectStatement;
    /// test advanced statistics monitoring
    procedure _TSynMonitorUsage;
    /// validate some folder-level functions
    procedure Folders;
    /// regression tests for the mormot.core.fmt XML parser
    procedure _XML;
    /// regression tests for the mormot.core.fmt YAML parser
    procedure _YAML;
    /// regression tests for mormot.core.fmt settings file
    procedure SettingsFiles;
    /// regression tests for the mormot.core.fmt TOML parser and writer
    procedure _TOML;
    /// regression tests for the mormot.core.fmt relational table exporters
    procedure _Tables;
    /// regression tests for the mormot.core.i18n unit
    procedure _i18n;
  end;

  /// this test case will test most functions, classes and types defined and
  // implemented e.g. in the mormot.core.zip / mormot.lib.lizard units
  TTestCoreCompression = class(TSynTestCase)
  protected
    Data: RawByteString; // contains the first 1MB of mormot2tests executable
    DataFile: TFileName; // (may be truncated) mormot2tests executable copy
    Raw10K: RawByteString; // https://github.com/ebiggers/libdeflate/issues/323
    M: TMemoryStream;
    crc0, crc1: cardinal; // crc0=plain crc1=deflated
    ZipFile: TFileName;
    {$ifdef OSWINDOWS}
    Tot7z: Int64;
    function Callback7z(const sender: I7zArchive; current, total: Int64): HRESULT;
    procedure Run7zExtract(const Params: array of const);
    procedure Run7zUpdate(const Params: array of const);
    {$endif OSWINDOWS}
    /// direct deflate/inflate/synlz functions
    procedure InMemoryCompression(Sender: TObject);
    procedure DoSynLZ;
    /// .zip archive handling
    procedure ZipFormat(Sender: TObject);
    procedure ZipEncryption(Sender: TObject);
    /// TAlgoCompress classes
    procedure _TAlgoCompress(Sender: TObject);
    /// mormot.lib.bzip2 decompression and compression
    procedure Bzip2(Sender: TObject);
  public
    procedure Setup; override;
    procedure CleanUp; override;
  published
    /// validate all supported formats and archives
    procedure Algorithms;
    {$ifdef OSWINDOWS}
    /// validate the 7z.dll wrapper in mormot.lib.win7zip
    procedure _7Zip;
    {$endif OSWINDOWS}
  end;

type
  /// a record used e.g. by IComplexCalculator.EchoRecord
  TConsultaNav = packed record
    MaxRows, Row0, RowCount: int64;
    IsSqlUpdateBack, EOF: boolean;
  end;

  TOrmTest = class(TOrm)
  private
    fTest: RawUtf8;
    fValfloat: double;
    fValWord: word;
    fNext: TOrmTest;
    fInt: int64;
    fValDate: TDateTime;
    fData: RawBlob;
    fAnsi: WinAnsiString;
    fUnicode: SynUnicode;
    fVariant: variant;
    procedure SetInt(const Value: int64);
  public
    procedure FillWith(i: Integer);
    procedure CheckWith(test: TSynTestCase; i: Integer; offset: integer = 0;
      checkblob: boolean = true);
  published
    property Int: int64
      read fInt write SetInt default 12;
    property Test: RawUtf8
      read fTest write fTest;
    property Unicode: SynUnicode
      read fUnicode write fUnicode;
    property Ansi: WinAnsiString
      read fAnsi write fAnsi;
    property ValFloat: double
      read fValfloat write fValFloat;
    property ValWord: word
      read fValWord write fValWord;
    property ValDate: tdatetime
      read fValDate write fValDate;
    property Next: TOrmTest
      read fNext write fNext;
    property Data: RawBlob
      read fData write fData;
    property ValVariant: variant
      read fVariant write fVariant;
  end;

type
  TCollTest = class(TCollectionItem)
  private
    FLength: Integer;
    FColor: Integer;
    FName: RawUtf8;
  published
    property Color: Integer
      read FColor write FColor;
    property Length: Integer
      read FLength write FLength;
    property Name: RawUtf8
      read FName write FName;
  end;
  TCollTest2 = class(TCollTest)
  private
    FNew: TObject;
  published
    property New: TObject
      read FNew write FNew;
  end;

  TCollTestsI = class(TInterfacedCollection)
  public
    class function GetClass: TCollectionItemClass; override;
  end;

  TCollTests = class(TInterfacedCollection)
  private
    function GetCollItem(Index: Integer): TCollTest;
  public
    class function GetClass: TCollectionItemClass; override;
    function Add: TCollTest;
    property Item[Index: Integer]: TCollTest
      read GetCollItem; default;
  end;

  TMyCollection = class(TCollection);

  TCollTst = class(TPersistent)
  private
    fColl: TCollTests;
    fTCollTest: TCollTest;
    fStr: TStringList;
    function GetColl: TCollTests;
    procedure SetColl(const Value: TCollTests); // validate Setter
  public
    constructor Create;
    destructor Destroy; override;
  published
    property One: TCollTest
      read fTCollTest write fTCollTest;
    property Coll: TCollTests
      read GetColl write SetColl;
    property Str: TStringList
      read fStr write fStr;
  end;

  TCollTstDynArray = class(TCollTst)
  private
    fInts: TIntegerDynArray;
    fTimeLog: TTimeLogDynArray;
    fFileVersions: TFVs;
    class procedure FVReader(var Context: TJsonParserContext; Data: pointer);
    class procedure FVWriter(W: TJsonWriter; Data: pointer;
      Options: TTextWriterWriteObjectOptions);
    class procedure FVReader2(var Context: TJsonParserContext; Data: pointer);
    class procedure FVWriter2(W: TJsonWriter; Data: pointer;
      Options: TTextWriterWriteObjectOptions);
    class procedure FVClassReader(var Context: TJsonParserContext;
       Value: TObject);
    class procedure FVClassWriter(W: TJsonWriter; Value: TObject;
      Options: TTextWriterWriteObjectOptions);
  published
    property Ints: TIntegerDynArray
      read fInts write fInts;
    property TimeLog: TTimeLogDynArray
      read fTimeLog write fTimeLog;
    property FileVersion: TFVs
      read fFileVersions write fFileVersions;
  end;

  TEntry = packed record
    ID: TID;
    Timestamp512: cardinal;
    Tag: cardinal;
    Json: RawUtf8;
  end;
  PEntry = ^TEntry;


const
  // convention may be to use __ or _ before the type name
  // put in interface section of the unit to be reused if needed
  __TTestCustomJsonRecord: RawUtf8 =
      'A,B,C integer D RawUtf8 E{E1,E2 double} F TDateTime';
  __TTestCustomJsonArray: RawUtf8 =
      'A,B,C byte D RawByteString E[E1 double E2 string] F TDateTime';
  __TTestCustomJsonArraySimple =
      'A,B Int64 C array of TGuid D RawUtf8 E [F RawUtf8 G TRawUtf8DynArray] H RawUtf8';
  __TTestCustomJsonArrayVariant =
      'A,B Int64 C array of variant D RawUtf8';
  __TTestCustomJsonGitHub =
      'name RawUtf8 id cardinal description RawUtf8 ' +
     'fork boolean owner{login RawUtf8 id currency}';
  __TTestCustomJsonMixed =
     'status: RawUtf8; results: variant; price: double;';
  __TTestCustomJson2Title =
      'TITYPE,TIID,TICID,TIDSC30,TIORDER,TIDEL RawUtf8';
  __TTestCustomJson2 =
    'Transactions [TRTYPE RawUtf8 TRDATE TDateTime TRAA RawUtf8 ' +
    'TRCAT1,TRCAT2,TRCAT3,TRACID TTestCustomJson2Title ' +
    'TRRMK RawUtf8]';
  __TTestCustomDiscogs =
    'pagination{per_page,items,page Integer}' +
    'releases[status,title,format,label,artist RawUtf8 year,id integer]';
  __TEntry =
    'ID: Int64; Timestamp512,Tag: cardinal; Json: RawUtf8';
  __TSubAB =
    'a : RawUtf8; b : integer;';
  __TSubCD =
    'c : byte; d : RawUtf8;';
  __TAggregate =
    'abArr : array of TSubAB; cdArr : TSubCDDynArray;';

  zendframeworkFileName = 'zendframework.json';
  discogsFileName = 'discogs.json';


implementation

{ TOrmTest }

procedure TOrmTest.SetInt(const Value: int64);
begin
  fInt := Value;
end;

procedure TOrmTest.FillWith(i: Integer);
begin
  Int := i;
  Test := Int32ToUtf8(i);
  Ansi := WinAnsiString(Test);
  Unicode := WinAnsiToSynUnicode(Ansi);
  ValFloat := i * 2.5;
  ValWord := i;
  ValDate := i + 30000;
  Data := Test;
{$ifndef NOVARIANTS}
  ValVariant := _ObjFast(['id', i]);
{$endif}
end;

procedure TOrmTest.CheckWith(test: TSynTestCase; i: Integer; offset: integer;
  checkblob: boolean);
begin
  test.Check(i <> 0);
  test.CheckUtf8(ID = i, 'id=%=%', [ID, i]);
  test.Check(Int = i);
  test.Check(GetInteger(pointer(self.Test)) = i);
  test.Check(Ansi = WinAnsiString(self.Test));
  test.Check(Unicode = WinAnsiToSynUnicode(Ansi));
  test.Check(ValFloat = i * 2.5);
  test.Check(ValWord = (i + offset) and $ffff);
  test.Check(ValDate = i + 30000);
  if checkblob then
    test.Check(Data = self.Test);
{$ifndef NOVARIANTS}
  test.Check(DocVariantType.IsOfType(ValVariant), 'var1');
  test.Check(VariantSaveJson(ValVariant) = '{"id":' + self.Test + '}', 'var2');
{$endif}
end;


{ TTestCoreProcess }

procedure TTestCoreProcess.Setup;
var
  refzip: RawByteString;
begin
  // one url to rule them all: avoid github https calls for Mustache + JSON
  if FileExists(WorkDir + discogsFileName) then
    exit;
  refzip := DownloadFile('https://synopse.info/files/process-ref.zip');
  if Check(refzip <> '', 'process-ref') then
    Check(UnZipMemAll(refzip, WorkDir), 'process-unzip');
end;

procedure TTestCoreProcess.Variants;
var
  v: Variant;
  c: currency;
  u: SynUnicode;
  i64: Int64;
  d: double;
  vd: TVarData absolute v;
  info: TGetJsonField;
  t: pointer;
  s: RawUtf8;
  r: RawByteString;
  rc: integer;
  dt: TDateTime;
  ni: TNullableInteger;
  nt: TNullableUtf8Text;
begin
  CheckEqual(vd.VType, varEmpty);
  TextToVariant('1E629839-D230-4EEE-BA04-BE1258EB3AF6', {allowdouble=}true, v);
  Check(VarIsStr(v));
  Check(VarIsString(v));
  Check(VariantTypeName(v)^ = 'String');
  TextToVariant('261E306F', true, v);
  Check(VarIsStr(v));
  Check(VarIsString(v));
  TextToVariant('1e-324', true, v);
  Check(VarIsStr(v));
  Check(VarIsString(v));
  TextToVariant('1e308', true, v);
  Check(VarIsStr(v));
  Check(VarIsString(v));
  FormatUtf8('value-%', [123], s); // ensure a regular ref-counted string
  TextToVariant(s, true, v);
  VariantToRawByteString(v, r);
  rc := GetRefCount(r);
  Check(rc > 1);
  t := nil; // makes the compiler happy
  ValueVarToVariant(nil, 0, oftBoolean, vd, false, t);
  CheckEqual(TVarData(v).VType, varNull);
  CheckEqual(GetRefCount(r), rc - 1);
  r := '';
  ValueVarToVariant('0', 1, oftBoolean, vd, false, t);
  Check(not boolean(v));
  Check(VariantTypeName(v)^ = 'Boolean');
  ValueVarToVariant('false', 5, oftBoolean, vd, false, t);
  Check(not boolean(v));
  Check(VariantTypeName(v)^ = 'Boolean');
  ValueVarToVariant('1', 1, oftBoolean, vd, false, t);
  Check(boolean(v));
  Check(VariantTypeName(v)^ = 'Boolean');
  ValueVarToVariant('true', 4, oftBoolean, vd, false, t);
  Check(boolean(v));
  Check(VariantTypeName(v)^ = 'Boolean');
  GetVariantFromJsonField('0', False, v, nil);
  CheckEqual(vd.VType, varInteger);
  Check(VariantTypeName(v)^ = 'Integer');
  Check(v = 0);
  GetVariantFromJsonField('123', False, v, nil);
  CheckEqual(vd.VType, varInteger);
  Check(v = 123);
  GetVariantFromJsonField('0123', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(VariantTypeName(v)^ = 'String');
  GetVariantFromJsonField('-', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '-');
  GetVariantFromJsonField('-e', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '-e');
  GetVariantFromJsonField('-0', False, v, nil);
  CheckEqual(vd.VType, varInteger);
  Check(VariantTypeName(@vd)^ = 'Integer');
  Check(v = 0);
  GetVariantFromJsonField('-123', False, v, nil);
  CheckEqual(vd.VType, varInteger);
  Check(v = -123);
  GetVariantFromJsonField('-0123', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(VariantTypeName(v)^ = 'String');
  GetVariantFromJsonField('123456789', False, v, nil);
  CheckEqual(vd.VType, varInteger);
  Check(VariantTypeName(v)^ = 'Integer');
  Check(v = 123456789);
  GetVariantFromJsonField('9876543210', False, v, nil);
  CheckEqual(vd.VType, varInt64);
  Check(VariantTypeName(v)^ = 'Int64');
  Check(v = 9876543210);
  GetVariantFromJsonField('12345678901', False, v, nil);
  CheckEqual(vd.VType, varInt64);
  Check(v = 12345678901);
  GetVariantFromJsonField('12345678901234567', False, v, nil);
  CheckEqual(vd.VType, varInt64);
  GetVariantFromJsonField('123456789012345678', False, v, nil);
  CheckEqual(vd.VType, varInt64);
  Check(v = 123456789012345678);
  GetVariantFromJsonField('1234567890123456789', False, v, nil);
  CheckEqual(vd.VType, varInt64);
  Check(v = 1234567890123456789);
  GetVariantFromJsonField('12345678901234567890', False, v, nil, true);
  CheckEqual(vd.VType, varDouble);
  Check(VariantTypeName(v)^ = 'Double');
  CheckSame(vd.VDouble, 12345678901234567890.0, 0);
  GetVariantFromJsonField('12345678901234567890', False, v, nil, false);
  CheckEqual(vd.VType, varString);
  GetVariantFromJsonField('0.123', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(VariantTypeName(v)^ = 'Currency');
  Check(v = 0.123);
  GetVariantFromJsonField('-0.123', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(v = -0.123);
  GetVariantFromJsonField('-123.1', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(v = -123.1);
  GetVariantFromJsonField('-123.12', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(v = -123.12);
  GetVariantFromJsonField('-123.123', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(v = -123.123);
  GetVariantFromJsonField('123.1234', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(v = 123.1234);
  GetVariantFromJsonField('-123.1234', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  Check(v = -123.1234);
  GetVariantFromJsonField('0123.1234', False, v, nil);
  CheckEqual(vd.VType, varString);
  GetVariantFromJsonField('-0123.1234', False, v, nil);
  CheckEqual(vd.VType, varString);
  GetVariantFromJsonField('-123.1234', False, v, nil);
  CheckEqual(vd.VType, varCurrency);
  GetVariantFromJsonField('123.12345', False, v, nil);
  CheckEqual(vd.VType, varString);
  GetVariantFromJsonField('123.12345', False, v, nil, {double=}true);
  CheckEqual(vd.VType, varDouble);
  CheckSame(v, 123.12345);
  GetVariantFromJsonField('-123.12345', False, v, nil, true);
  CheckEqual(vd.VType, varDouble);
  CheckSame(v, -123.12345);
  GetVariantFromJsonField('-1.123e12', False, v, nil, true);
  CheckEqual(vd.VType, varDouble);
  CheckSame(v, -1.123e12);
  GetVariantFromJsonField('-123.123e-2', False, v, nil, true);
  CheckEqual(vd.VType, varDouble);
  Check(VariantTypeName(v)^ = 'Double');
  CheckSame(v, -123.123e-2);
  GetVariantFromJsonField('-123.123ee2', False, v, nil, true);
  CheckEqual(vd.VType, varString);
  Check(VariantTypeName(v)^ = 'String');
  Check(v = '-123.123ee2');
  GetVariantFromJsonField('1e', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '1e');
  GetVariantFromJsonField('1e0', False, v, nil);
  CheckEqual(vd.VType, varInteger);
  Check(VariantTypeName(v)^ = 'Integer');
  Check(v = 1);
  GetVariantFromJsonField('1-123.12', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '1-123.12');
  GetVariantFromJsonField('123.', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '123.');
  GetVariantFromJsonField('123.abc', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '123.abc');
  GetVariantFromJsonField('123.1abc', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '123.1abc');
  GetVariantFromJsonField('123.12a', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '123.12a');
  GetVariantFromJsonField('123.123a', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '123.123a');
  GetVariantFromJsonField('123.1234a', False, v, nil);
  CheckEqual(vd.VType, varString);
  Check(v = '123.1234a');
  Check(VariantToDateTime('2016', dt));
  CheckSame(dt, 42370);
  Check(VariantToDateTime(2016, dt));
  CheckSame(dt, 42370);
  Check(VariantToDateTime('1982/10/30', dt));
  CheckSame(dt, 30254);
  Check(not VariantToDateTime('201a', dt));
  ni := NullableIntegerNull;
  Check(NullableIntegerIsEmptyOrNull(ni));
  ni := NullableInteger(10);
  Check(not NullableIntegerIsEmptyOrNull(ni));
  Check(NullableIntegerToValue(ni) = 10);
  nt := NullableUtf8TextNull;
  Check(NullableUtf8TextIsEmptyOrNull(nt));
  nt := NullableUtf8Text('toto');
  Check(not NullableUtf8TextIsEmptyOrNull(nt));
  Check(NullableUtf8TextToValue(nt) = 'toto');
  {$ifndef FPC} // FPC does not allow to mix variant derivated types
  Check(ni = 10);
  Check(nt = 'toto');
  {$endif FPC}
  info.Json := nil;
  JsonToAnyVariant(v, info, nil, false);
  CheckEqual(vd.VType, varEmpty);
  Check(VariantTypeName(v)^ = 'Empty');
  v := VariantLoadJson('');
  CheckEqual(vd.VType, varEmpty);
  v := VariantLoadJson('null');
  CheckEqual(vd.VType, varNull);
  Check(VariantTypeName(v)^ = 'Null');
  v := VariantLoadJson('false');
  Check(not boolean(v));
  Check(VariantTypeName(v)^ = 'Boolean');
  v := VariantLoadJson('true');
  Check(VariantTypeName(v)^ = 'Boolean');
  Check(boolean(v));
  v := VariantLoadJson('invalid');
  CheckEqual(vd.VType, varEmpty);
  Check(VariantTypeName(v)^ = 'Empty');
  Check(VariantLoadJson(v, 'true'));
  Check(boolean(v));
  Check(not VariantLoadJson(v, 'invalid'));
  CheckEqual(vd.VType, varEmpty);
  Check(VariantTypeName(v)^ = 'Empty');
  v := VariantLoadJson('0');
  CheckEqual(vd.VType, varInteger);
  Check(VariantTypeName(v)^ = 'Integer');
  v := VariantLoadJson('123456789012345678');
  CheckEqual(vd.VType, varInt64);
  Check(VariantTypeName(v)^ = 'Int64');
  Check(v = 123456789012345678);
  v := VariantLoadJson('123.1234');
  CheckEqual(vd.VType, varCurrency);
  Check(VariantTypeName(v)^ = 'Currency');
  CheckSame(v, 123.1234);
  v := VariantLoadJson('1E300', nil, true);
  CheckEqual(vd.VType, varDouble);
  Check(VariantTypeName(v)^ = 'Double');
  CheckSame(v, 1e300);
  v := VariantLoadJson('-1E300', nil, true);
  CheckEqual(vd.VType, varDouble);
  CheckSame(v, -1e300);
  v := VariantLoadJson('-1E-300', nil, true);
  CheckEqual(vd.VType, varDouble);
  CheckSame(v, -1e-300);
  v := VariantLoadJson('1E-300', nil, true);
  CheckEqual(vd.VType, varDouble);
  CheckSame(v, 1e-300);
  v := VariantLoadJson('[]', @JSON_[mFast]);
  Check(VariantTypeName(v)^ = 'DocVariant');
  Check(v._kind = ord(dvArray));
  Check(v._count = 0);
  v := VariantLoadJson('[ ]', @JSON_[mFast]);
  Check(v._kind = ord(dvArray));
  Check(v._count = 0);
  v := VariantLoadJson('{  }', @JSON_[mFast]);
  Check(VariantTypeName(v)^ = 'DocVariant');
  Check(v._kind = ord(dvObject));
  Check(v._count = 0);
  v := VariantLoadJson('[1,2,3]', @JSON_[mFast]);
  Check(not AnyVariantToInteger(v, i64));
  CheckEqual(AnyVariantToIntegerDef(v), 0);
  Check(v._kind = ord(dvArray));
  Check(v._count = 3);
  v := VariantLoadJson(' {"a":10,b:20}', @JSON_[mFast]);
  Check(v._kind = ord(dvObject));
  Check(v._count = 2);
  Check(VariantTypeName(v)^ = 'DocVariant');
  v := VariantLoadJson('{"invalid":', @JSON_[mFast]);
  CheckEqual(vd.VType, varEmpty);
  Check(VariantTypeName(v)^ = 'Empty');
  v := VariantLoadJson(' "toto\r\ntoto"');
  CheckEqual(vd.VType, varString);
  Check(VariantTypeName(v)^ = 'String');
  Check(v = 'toto'#13#10'toto');
  Check(not AnyVariantToInteger(v, i64));
  Check(not AnyVariantToDouble(v, d));
  CheckEqual(AnyVariantToIntegerDef(v), 0);
  CheckEqual(AnyVariantToIntegerDef(v, -1), -1);
  v := '123';
  i64 := 0;
  Check(AnyVariantToInteger(v, i64));
  CheckEqual(i64, 123);
  d := 0;
  Check(AnyVariantToDouble(v, d));
  Check(d = 123.0, '123a');
  CheckEqual(AnyVariantToIntegerDef(v), 123);
  Check(AnyVariantToInteger(Null, i64));
  CheckEqual(i64, 0);
  CheckEqual(AnyVariantToIntegerDef(Null), 0);
  CheckEqual(AnyVariantToIntegerDef(Null, 1), 1);
  Check(not AnyVariantToDouble(Null, d));
  Check(d = 123.0, '123b');
  u := '1234';
  v := u; // as SynUnicode
  CheckEqual(AnyVariantToIntegerDef(v), 1234);
  Check(AnyVariantToInteger(v, i64));
  CheckEqual(i64, 1234);
  Check(AnyVariantToDouble(v, d));
  Check(d = 1234, '1234');
  v := 12.0;
  CheckEqual(AnyVariantToIntegerDef(v), 12);
  Check(AnyVariantToInteger(v, i64));
  CheckEqual(i64, 12);
  Check(AnyVariantToDouble(v, d));
  Check(d = 12.0, '12');
  // VariantSaveJson: Boolean and TDateTime regression (#766)
  v := true;
  CheckEqual(vd.VType, varBoolean);
  CheckEqual(VariantSaveJson(v), 'true');
  CheckEqual(VariantSaveJson(v, twNone), 'true');
  v := false;
  CheckEqual(vd.VType, varBoolean);
  CheckEqual(VariantSaveJson(v), 'false');
  CheckEqual(VariantSaveJson(v, twNone), 'false');
  // Date and time
  dt := EncodeDate(2030, 1, 1) + EncodeTime(8, 30, 45, 0);
  v := VarAsType(dt, varDate);
  CheckEqual(vd.VType, varDate);
  CheckEqual(VariantSaveJson(v), '"2030-01-01T08:30:45"');
  CheckEqual(VariantSaveJson(v, twNone), '2030-01-01T08:30:45');
  // Date only
  v := VarAsType(EncodeDate(2030, 1, 1), varDate);
  CheckEqual(VariantSaveJson(v), '"2030-01-01"');
  CheckEqual(VariantSaveJson(v, twNone), '2030-01-01');
  // Time only
  v := VarAsType(EncodeTime(8, 30, 45, 0), varDate);
  CheckEqual(VariantSaveJson(v), '"T08:30:45"');
  CheckEqual(VariantSaveJson(v, twNone), 'T08:30:45');
  // Milliseconds are not serialized
  dt := EncodeDate(2030, 1, 1) + EncodeTime(8, 30, 45, 123);
  v := VarAsType(dt, varDate);
  CheckEqual(VariantSaveJson(v), '"2030-01-01T08:30:45"');
  // Zero TDateTime
  v := VarAsType(0, varDate);
  CheckEqual(vd.VType, varDate);
  CheckEqual(VariantSaveJson(v), 'null');
  CheckEqual(VariantSaveJson(v, twNone), 'null');
  // Reusing the same destination RawUtf8
  s := 'previous value';
  v := true;
  VariantSaveJson(v, twJsonEscape, s);
  CheckEqual(s, 'true');
  v := false;
  VariantSaveJson(v, twJsonEscape, s);
  CheckEqual(s, 'false');
  v := VarAsType(EncodeDate(2030, 1, 1), varDate);
  VariantSaveJson(v, twJsonEscape, s);
  CheckEqual(s, '"2030-01-01"');
  v := VarAsType(0, varDate);
  VariantSaveJson(v, twJsonEscape, s);
  CheckEqual(s, 'null');
  // Currency serialization remains unchanged
  c := 1.5;
  v := c;
  CheckEqual(vd.VType, varCurrency);
  CheckEqual(VariantSaveJson(v), '1.50');
end;

type
  TMustacheTest = packed record
    desc, template, expected: RawUtf8;
    data, partials: variant;
  end;
  TMustacheTests = packed record
    tests: array of TMustacheTest;
  end;

  TMustacheColors = packed record
    header: RawUtf8;
    items: array of packed record
      name, url: RawUtf8;
      first, link: boolean;
    end;
    empty: boolean;
  end;
  TMustacheLOR = packed record
    users: array of packed record
      rowid, resto: integer;
      login, firstname, name, alias: RawUtf8;
      connected: boolean;
    end;
  end;

  TMustacheObject = class(TPersistent)
  private
    fName: RawUtf8;
  published
    property Name: RawUtf8
      read fName write fName;
  end;
  TMustacheObjectChild = class(TMustacheObject);
  TMustacheObjectArray = array of TMustacheObject;

  TMustacheObjectGetter = class(TMustacheObject)
  private
    function GetComputed: RawUtf8;
  published
    property Computed: RawUtf8
      read GetComputed;
  end;
  TMustacheObjectGetterArray = array of TMustacheObjectGetter;

const
  __TMustacheTest = 'desc,template,expected RawUtf8 data,partials variant';
  __TMustacheTests = 'tests TArray<TMustacheTest>';
  __TMustacheColors = 'header:RawUtf8 items:[name,url:RawUtf8 first,link:boolean] empty:boolean';
  __TMustacheLOR = 'users:[rowid,resto:integer login,firstname,name,alias:RawUtf8 connected:boolean]';
  MUSTACHE_SPECS: array[0..4] of TFileName = (
    'interpolation', 'comments', 'sections', 'inverted', 'partials');
  JSON_COLORS: RawUtf8 =
    '{"header":"Colors","items":[{"name":"red","first":true,"url":"#Red"},' +
    '{"name":"green","link":true,"url":"#Green"},{"name":"blue","first":true,' +
    '"link":true,"url":"#Blue"}],"empty":true}';
  RES_COLORS = '<h1>Colors</h1>'#13#10'<li><strong>red</strong></li>'#13#10 +
    '<li><a href="#Green">green</a></li>'#13#10'<li><strong>blue</strong></li>'#13#10 +
    '<li><a href="#Blue">blue</a></li>'#13#10#13#10'<p>The list is empty.</p>';
  JSON_LOR: RawUtf8 = '{"users":[' +
    '{"RowID":1,"Login":"safr","Firstname":"Frodon","Name":"Sacquet",' +
      '"Alias":"safr","Connected":true,"Resto":0},'#13#10 +
    '{"RowID":2,"Login":"saga","Firstname":"Samsagace","Name":"Gamegie",' +
      '"Alias":"saga","Connected":false,"Resto":0},'#13#10 +
    '{"RowID":3,"Login":"peto","Firstname":"Peregrin","Name":"Touque",' +
      '"Alias":"peto","Connected":false,"Resto":0},'#13#10 +
    '{"RowID":4,"Login":"mebr","Firstname":"Meriadoc","Name":"Brandebouc",' +
      '"Alias":"mebr","Connected":true,"Resto":0}]}';
  RES_LOR = '- Gamegie Samsagace (false)<BR>'#13#10'- Touque Peregrin (false)<BR>'#13#10;

function TMustacheObjectGetter.GetComputed: RawUtf8;
begin
  result := Name;
end;

procedure TTestCoreProcess.MustacheRenderer;
var
  mustacheJson: RawByteString;
  mus: TMustacheTests;
  mustache: TSynMustache;
  doc: variant;
  html: RawUtf8;
  helpers: TSynMustacheHelpers;
  colors: TMustacheColors;
  lor: TMustacheLOR;
  objects: TMustacheObjectArray;
  getters: TMustacheObjectGetterArray;
  guid: TGuid;
  spec, i: integer;
begin
  // manual tests
  mustache := TSynMustache.Parse(
    'Hello {{name}}'#13#10'You have just won {{value}} dollars!');
  CheckEqual(mustache.SectionMaxCount, 0);
  {$ifdef POSIXDELPHI} exit; {$endif} // variant late binding seems unstable
  TDocVariant.NewFast(doc);
  {$ifdef DISPINVOKE_NO_OLESTR}
  _Safe(doc)^.AddValue('name', 'Chris');
  {$else}
  doc.name := 'Chris';
  {$endif DISPINVOKE_NO_OLESTR}
  doc.value := 10000;
  html := mustache.Render(doc);
  CheckEqual(html, 'Hello Chris'#13#10'You have just won 10000 dollars!');
  mustache := TSynMustache.Parse(
    '{{=<% %>=}}Hello <%name%><%={{ }}=%>'#13#10'You have just won {{& value }} dollars!');
  CheckEqual(mustache.SectionMaxCount, 0);
  doc := _ObjFast(['name', 'Chris', 'value', 1000]);
  html := mustache.Render(doc);
  CheckEqual(html, 'Hello Chris'#13#10'You have just won 1000 dollars!');
  mustache := TSynMustache.Parse(
    'Hello {{value.name}}'#13#10'You have just won {{value.value}} dollars!');
  CheckEqual(mustache.SectionMaxCount, 0);
  html := mustache.RenderJson(
    '{value:{name:"Chris",value:10000}}');
  CheckEqual(html, 'Hello Chris'#13#10'You have just won 10000 dollars!');
  mustache := TSynMustache.Parse(
    '* {{name}}'#13#10'* {{age}}'#13#10'* {{company}}'#13#10'* {{{company}}}');
  CheckEqual(mustache.SectionMaxCount, 0);
  html := mustache.RenderJson(
    '{name:"Chris",company:"<b>Synopse</b>"}');
  CheckEqual(html,
    '* Chris'#13#10'* '#13#10'* &lt;b&gt;Synopse&lt;/b&gt;'#13#10'* <b>Synopse</b>');
  mustache := TSynMustache.Parse(
    '* {{name}}'#13#10'* {{age}}'#13#10'* {{company}}'#13#10'* {{&company}}');
  CheckEqual(mustache.SectionMaxCount, 0);
  html := mustache.RenderJson(
    '{name:"Chris",company:"<b>Synopse</b>"}');
  CheckEqual(html,
    '* Chris'#13#10'* '#13#10'* &lt;b&gt;Synopse&lt;/b&gt;'#13#10'* <b>Synopse</b>');
  mustache := TSynMustache.Parse(
    'Shown.{{#person}}Never shown!{{/person}}end');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person:false}');
  CheckEqual(html, 'Shown.end');
  mustache := TSynMustache.Parse(
    'Shown.{{#person}}Also shown!{{/person}}end');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person:true}');
  CheckEqual(html, 'Shown.Also shown!end');
  html := mustache.RenderJson('{person:"toto"}');
  CheckEqual(html, 'Shown.Also shown!end');
  html := mustache.RenderJson('{person:false}');
  CheckEqual(html, 'Shown.end');
  mustache := TSynMustache.Parse(
    'Shown.{{#person}}As {{name}}!{{/person}}end{{name}}');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person:{age:10,name:"toto"}}');
  CheckEqual(html, 'Shown.As toto!end');
  mustache := TSynMustache.Parse(
    'Shown.{{#person}}As {{name}}!{{/}}end{{name}}');
  CheckEqual(mustache.SectionMaxCount, 1, 'nonempty1');
  html := mustache.RenderJson('{person:{age:10,name:"toto"}}');
  CheckEqual(html, 'Shown.As toto!end');
  mustache := TSynMustache.Parse(
    'Shown.{{^person}}Never shown!{{/person}}end');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person:true}');
  CheckEqual(html, 'Shown.end');
  mustache := TSynMustache.Parse(
    'Shown.{{^person}}Never shown!{{/}}end');
  CheckEqual(mustache.SectionMaxCount, 1, 'nonemptyinv');
  html := mustache.RenderJson('{person:true}');
  CheckEqual(html, 'Shown.end');
  mustache := TSynMustache.Parse(
    'Shown.{{^person}}Never shown!{{/person}}end');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person:{age:10,name:"toto"}}');
  CheckEqual(html, 'Shown.end');
  mustache := TSynMustache.Parse(
    'Shown.{{^person}}Also shown!{{/person}}end');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person:false}');
  CheckEqual(html, 'Shown.Also shown!end');
  mustache := TSynMustache.Parse(
    'Shown.{{^person}}Also shown!{{/person}}end');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson('{person2:2}');
  CheckEqual(html, 'Shown.Also shown!end');
  Check({%H-}helpers = nil, 'compiler initialized');
  mustache.HelperAdd(helpers, 'jsonhelper', MustacheHelper);
  mustache := TSynMustache.Parse(
    '{{jsonhelper {a:"a",b:10}}}');
  html := mustache.RenderJson('', nil, helpers);
  CheckEqual(html, 'a=a,b=10');
  mustache := TSynMustache.Parse(
    '{{jsonhelper {a:"b",b:10} }}');
  html := mustache.RenderJson('', nil, helpers);
  CheckEqual(html, 'a=b,b=10');
  mustache := TSynMustache.Parse(
    '{{{jsonhelper {a:"a",b:1}}}}');
  html := mustache.RenderJson('', nil, helpers);
  CheckEqual(html, 'a=a,b=1');
  mustache := TSynMustache.Parse(
    '{{jsonhelper {a:1,b:2} }},titi');
  html := mustache.RenderJson('', nil, helpers);
  CheckEqual(html, 'a=1,b=2,titi');
  mustache := TSynMustache.Parse(
    '{{jsonhelper {a:1,nested:{c:{d:[1,2]}},b:10}}}}toto');
  html := mustache.RenderJson('', nil, helpers);
  CheckEqual(html, 'a=1,b=10}toto');
  mustache := TSynMustache.Parse(
    '{{#a}}'#10'{{one}}'#10'{{/a}}'#10);
  html := mustache.RenderJson('{a:{one:1}}');
  CheckEqual(html, '1'#10);
  mustache := TSynMustache.Parse(
    '{{#a}}{{one}}{{#b}}{{one}}{{two}}{{/b}}{{/a}}');
  html := mustache.RenderJson('{a:{one:1},b:{two:2}}');
  CheckEqual(html, '112');
  mustache := TSynMustache.Parse(
    '{{>partial}}'#10'3');
  html := mustache.RenderJson('{}', TSynMustachePartials.CreateOwned(['partial',
    '1'#10'2']));
  CheckEqual(html, '1'#10'23', 'external partials');
  mustache := TSynMustache.Parse(
    '{{<partial}}1'#10'2{{name}}{{/partial}}{{>partial}}4');
  html := mustache.RenderJson('{name:3}');
  CheckEqual(html, '1'#10'234', 'internal partials');
  mustache := TSynMustache.Parse(
    'My favorite things:'#10'{{#things}}{{-index}}. {{.}}'#10'{{/things}}');
  CheckEqual(mustache.SectionMaxCount, 1);
  html := mustache.RenderJson(
    '{things:["Peanut butter", "Pen spinning", "Handstands"]}');
  CheckEqual(html, 'My favorite things:'#10'1. Peanut butter'#10'2. Pen spinning'#10
    + '3. Handstands'#10, '-index pseudo variable');
  mustache := TSynMustache.Parse('{{#things}}{{.}}{{/things}}');
  html := mustache.RenderJson('{things:["one", "two", "three"]}');
  CheckEqual(html, 'onetwothree');
  mustache := TSynMustache.Parse('{{#things}}{{.}}{{/}}');
  html := mustache.RenderJson('{things:["one", "two", "three"]}');
  CheckEqual(html, 'onetwothree', 'empty');
  mustache := TSynMustache.Parse(
    '{{#things}}{{#-first}}{{.}}{{/-first}}{{/things}} {{pi}}');
  html := mustache.RenderJson('{things:["one", "two", "three"],pi:3.1415}');
  CheckEqual(html, 'one 3.1415');
  mustache := TSynMustache.Parse(
    '{{#things}}{{^-first}}, {{/-first}}{{.}}{{/things}}');
  html := mustache.RenderJson('{things:["one", "two", "three"]}');
  CheckEqual(html, 'one, two, three');
  mustache := TSynMustache.Parse(
    '{{#things}}{{.}}{{^-last}}, {{/-last}}{{/things}}');
  html := mustache.RenderJson('{things:["one", "two", "three"]}');
  CheckEqual(html, 'one, two, three');
  mustache := TSynMustache.Parse(
    '{{#things}}{{#-last}}{{.}}{{/-last}}{{/things}}');
  html := mustache.RenderJson('{things:["one", "two", "three"]}');
  CheckEqual(html, 'three');
  mustache := TSynMustache.Parse(
    '{{#things}}{{#-odd}}{{.}}{{/-odd}}{{/things}}');
  html := mustache.RenderJson('{things:["one", "two", "three"]}');
  CheckEqual(html, 'onethree');
  mustache := TSynMustache.Parse(
    '{{"Hello}} {{name}}'#13#10'{{"You have just won}} {{value}} {{"dollars}}!');
  CheckEqual(mustache.SectionMaxCount, 0);
  html := mustache.RenderJson('{name:?,value:?}', [], ['Chris', 10000], nil, nil,
    MustacheTranslate);
  CheckEqual(html, 'Bonjour Chris'#13#10'Vous venez de gagner 10000 dollars!');
  mustache := TSynMustache.Parse(
    '1+3={{tval}} - is it 4?{{#if tval=4}} yes!{{/if}}');
  html := mustache.RenderJson('{tval:4}', nil, TSynMustache.HelpersGetStandardList);
  CheckEqual(html, '1+3=4 - is it 4? yes!');
  html := mustache.RenderJson('{tval:5}', nil, TSynMustache.HelpersGetStandardList);
  CheckEqual(html, '1+3=5 - is it 4?');
  mustache := TSynMustache.Parse(
    '{{get customer,"name","Guest"}}/{{get customer,"address.city","?"}}/' +
    '{{get customer,"rebate",5}}');
  html := mustache.RenderJson(
    '{customer:{name:"Ravi",address:{city:"Pune"},rebate:0}}',
    nil, TSynMustache.HelpersGetStandardList);
  CheckEqual(html, 'Ravi/Pune/0');
  html := mustache.RenderJson('{customer:{id:27}}',
    nil, TSynMustache.HelpersGetStandardList);
  CheckEqual(html, 'Guest/?/5');
  mustache := TSynMustache.Parse(
    '{{newguid}}');
  html := mustache.RenderJson('{}', nil, TSynMustache.HelpersGetStandardList);
  check((html <> '') and
        (TextToGuid(@html[2], @Guid) <> nil));
  mustache := TSynMustache.Parse(
    '{{joinvalues route}} {{joinvalues route,"/"}} ' +
    '{{joinvalues legs,"/","km"}}');
  html := mustache.RenderJson(
    '{route:{from:"Bath",to:"Leeds"},legs:[{km:120},{km:215}]}',
    nil, TSynMustache.HelpersGetStandardList);
  CheckEqual(html, 'Bath,Leeds Bath/Leeds 120/215');
  CheckEqual(TSynMustache.Parse('{{Upper name}} {{Lower name}}').
    Render(_ObjFast(['name', 'Test']), nil, TSynMustache.HelpersGetStandardList),
    'TEST test');
  CheckEqual(TSynMustache.Parse('{{Upper Lower name}}').
    Render(_ObjFast(['name', 'Test']), nil, TSynMustache.HelpersGetStandardList),
    'TEST');
  CheckEqual(TSynMustache.Parse('{{Upper name}} {{Lower name}} {{Upper name}}').
    Render(_ObjFast(['name', 'Test']), nil, TSynMustache.HelpersGetStandardList),
    'TEST test TEST');
  Rtti.RegisterFromText([
    TypeInfo(TMustacheColors), __TMustacheColors,
    TypeInfo(TMustacheLOR), __TMustacheLOR]);
  mustache := TSynMustache.Parse(
    '<h1>{{header}}</h1>'#13#10'{{#items}}'#13#10'{{#first}}'#13#10 +
    '<li><strong>{{name}}</strong></li>'#13#10'{{/first}}'#13#10 +
    '{{#link}}'#13#10'<li><a href="{{url}}">{{name}}</a></li>'#13#10'{{/link}}'#13#10 +
    '{{/items}}'#13#10#13#10'{{#empty}}'#13#10'<p>The list is empty.</p>'#13#10'{{/empty}}');
  CheckEqual(mustache.SectionMaxCount, 2);
  html := mustache.RenderJson(JSON_COLORS);
  CheckEqual(TrimU(html), RES_COLORS, 'RenderJson');
  Check(LoadJson(colors, JSON_COLORS, TypeInfo(TMustacheColors)));
  html := mustache.RenderData(colors, TypeInfo(TMustacheColors));
  CheckEqual(TrimU(html), RES_COLORS, 'RenderData1');
  mustache := TSynMustache.Parse('{{#items}}{{name}}[{{missing}}]{{/items}}');
  CheckEqual(mustache.RenderData(colors, TypeInfo(TMustacheColors)),
    'red[]green[]blue[]');
  mustache := TSynMustache.Parse(
    '<h1>{{header}}</h1>'#13#10'{{#items}}'#13#10'{{#first}}'#13#10 +
    '<li><strong>{{name}}</strong></li>'#13#10'{{/}}'#13#10 +
    '{{#link}}'#13#10'<li><a href="{{url}}">{{name}}</a></li>'#13#10'{{/}}'#13#10 +
    '{{/}}'#13#10#13#10'{{#empty}}'#13#10'<p>The list is empty.</p>'#13#10'{{/}}');
  CheckEqual(mustache.SectionMaxCount, 2, 'empty');
  html := mustache.RenderJson(JSON_COLORS);
  CheckEqual(TrimU(html), RES_COLORS, 'RenderJson1Empty');
  html := mustache.RenderData(colors, TypeInfo(TMustacheColors));
  CheckEqual(TrimU(html), RES_COLORS, 'RenderData1Empty');
  mustache := TSynMustache.Parse(
    '{{#users}}'#13#10'{{^Connected}}'#13#10 +
    '- {{Name}} {{Firstname}} ({{Connected}})<BR>'#13#10'{{/Connected}}'#13#10'{{/users}}');
  CheckEqual(mustache.SectionMaxCount, 2);
  html := mustache.RenderJson(JSON_LOR);
  checkEqual(html, RES_LOR);
  Check(LoadJson(lor, JSON_LOR, TypeInfo(TMustacheLOR)));
  html := mustache.RenderData(lor, TypeInfo(TMustacheLOR));
  checkEqual(html, RES_LOR, 'RenderData2');
  mustache := TSynMustache.Parse(
    '{{#users}}'#13#10'{{^Connected}}'#13#10 +
    '- {{Name}} {{Firstname}} ({{Connected}})<BR>'#13#10'{{/}}'#13#10'{{/}}');
  CheckEqual(mustache.SectionMaxCount, 2, 'empty');
  html := mustache.RenderJson(JSON_LOR);
  checkEqual(html, RES_LOR, 'RenderJson2Empty');
  html := mustache.RenderData(lor, TypeInfo(TMustacheLOR));
  checkEqual(html, RES_LOR, 'RenderData2Empty');

  // direct record fields, escaping and fallback to the enclosing context
  colors.items[0].name := '<red>';
  mustache := TSynMustache.Parse(
    '{{#items}}{{Name}}/{{{name}}}/{{&name}};{{/items}}');
  CheckEqual(mustache.RenderData(colors, TypeInfo(TMustacheColors)),
    '&lt;red&gt;/<red>/<red>;green/green/green;blue/blue/blue;');
  CheckEqual(mustache.RenderData(colors, TypeInfo(TMustacheColors),
    nil, nil, nil, nil, {EscapeInvert=}true),
    '<red>/&lt;red&gt;/&lt;red&gt;;green/green/green;blue/blue/blue;');
  mustache := TSynMustache.Parse(
    '{{#items}}{{url}}{{header}}{{missing}};{{/items}}');
  CheckEqual(mustache.RenderData(colors, TypeInfo(TMustacheColors)),
    '#RedColors;#GreenColors;#BlueColors;');

  // direct class properties, including inherited properties and nil items
  Rtti.RegisterObjArray(TypeInfo(TMustacheObjectArray), TMustacheObject);
  Check(rcfHasOffsetGetProperties in Rtti.RegisterClass(TMustacheObject).Flags);
  SetLength(objects, 3);
  try
    objects[0] := TMustacheObject.Create;
    objects[0].Name := '<red>';
    objects[2] := TMustacheObjectChild.Create;
    objects[2].Name := 'blue';
    mustache := TSynMustache.Parse('{{#.}}{{Name}}/{{{Name}}};{{/.}}');
    CheckEqual(mustache.RenderData(objects, TypeInfo(TMustacheObjectArray)),
      '&lt;red&gt;/<red>;/;blue/blue;');
    CheckEqual(mustache.RenderData(objects, TypeInfo(TMustacheObjectArray),
      nil, nil, nil, nil, {EscapeInvert=}true),
      '<red>/&lt;red&gt;;/;blue/blue;');
    mustache := TSynMustache.Parse('{{#.}}{{Name}}{{missing}};{{/.}}');
    CheckEqual(mustache.RenderData(objects, TypeInfo(TMustacheObjectArray)),
      '&lt;red&gt;;;blue;');
  finally
    ObjArrayClear(objects);
  end;

  // a getter makes the RTTI ineligible for direct rendering
  Rtti.RegisterObjArray(TypeInfo(TMustacheObjectGetterArray), TMustacheObjectGetter);
  Check(not (rcfHasOffsetGetProperties in
    Rtti.RegisterClass(TMustacheObjectGetter).Flags));
  SetLength(getters, 1);
  try
    getters[0] := TMustacheObjectGetter.Create;
    getters[0].Name := 'green';
    mustache := TSynMustache.Parse('{{#.}}{{Name}};{{/.}}');
    CheckEqual(mustache.RenderData(getters, TypeInfo(TMustacheObjectGetterArray)),
      'green;');
  finally
    ObjArrayClear(getters);
  end;

  // run official {{mustache}} regression tests suite
  TRttiJson.RegisterFromText(TypeInfo(TMustacheTest), __TMustacheTest,
    JSONPARSER_TOLERANTOPTIONS, []);
  TRttiJson.RegisterFromText(TypeInfo(TMustacheTests), __TMustacheTests,
    JSONPARSER_TOLERANTOPTIONS, []);
  for spec := 0 to High(MUSTACHE_SPECS) do
  begin
    // may have been downloaded+unzipped from process-ref.zip in Setup
    mustacheJson := DownloadFile(
      'https://raw.githubusercontent.com/mustache/spec/' +
      'master/specs/' + StringToAnsi7(MUSTACHE_SPECS[spec]) + '.json',
      MUSTACHE_SPECS[spec] + '.json');
    RecordLoadJsonInPlace(mus, pointer(mustacheJson), TypeInfo(TMustacheTests));
    Check(length(mus.tests) > 5, 'mustacheJson load');
    for i := 0 to high(mus.tests) do
      with mus.Tests[i] do
      begin
        if desc = 'Dotted names should be resolved against former resolutions.' then
          continue; // we don't handle a":{"b":{}} context (yet)
        if PosEx(' {{>partial}}', template) > 0 then
          continue; // we don't indent each line of the expanded partials (yet)
        mustache := TSynMustache.Parse(template);
        html := mustache.Render(data, TSynMustachePartials.CreateOwned(partials));
        CheckEqual(html, expected, desc);
      end;
  end;
  Rtti.RegisterFromText(TypeInfo(TMustacheTest), '');
  Rtti.RegisterFromText(TypeInfo(TMustacheTests), '');
end;

procedure TTestCoreProcess.MustacheTranslate(var English: string);
begin
  if English = 'Hello' then
    English := 'Bonjour'
  else if English = 'You have just won' then
    English := 'Vous venez de gagner';
end;

procedure TTestCoreProcess.MustacheHelper(const Value: variant; out Result: variant);
begin
  with _Safe(Value)^ do
    Result := FormatVariant('a=%,b=%', [U['a'], i['b']]);
end;

procedure TTestCoreProcess.TestJopProcess;

  procedure TestJop(const src, exp: RawUtf8; nest: boolean = true);
  var
    j, k: RawUtf8;
    s: TTextWriterJsonFormat;
  begin
    j := JsonPreprocess(src, jsonUnquotedPropNameCompact);
    Check(j <> '');
    CheckEqual(j, exp, src);
    if nest then
      for s := low(s) to high(s) do
      begin
        k := JsonPreprocess(src, s);
        if s = jsonCompact then
          Check(IsValidJson(k, {strict=}true), 'valid');
        if s = jsonUnquotedPropNameCompact then
          CheckEqual(k, j)
        else
          CheckEqual(JsonReformat(k, jsonUnquotedPropNameCompact), j);
      end;
  end;

  procedure TestJopText;
  var
    mainFile, outerFile, innerFile: TFileName;
    insertFile, rawFile: TFileName;
    src: RawUtf8;
  begin
    // P0 #1: basic text processing and pointer handling
    CheckEqual(TextPreprocess('hello world'), 'hello world');
    CheckEqual(JsonPreprocess('{a:"unterminated', jsonCompact), '');
    CheckEqual(TextPreprocess('a$b'), 'a$b');
    CheckEqual(TextPreprocess('a$ident$b'), 'a$ident$b');
    CheckEqual(TextPreprocess('a$(missing)b'), 'ab');
    CheckEqual(TextPreprocess(
      '$$'#10 +
      'name = world'#10 +
      '$$'#10 +
      'Hello $(name)!'),
      'Hello world!');
    CheckEqual(TextPreprocess(
      '$$'#10 +
      'value = 42'#10 +
      '$$'#10 +
      'before $(value) middle $(value) after'),
      'before 42 middle 42 after');
    CheckEqual(TextPreprocess(
      '$$'#10 +
      'enabled = true'#10 +
      '$$'#10 +
      'A$if enabled$B$else$C$endif$D'),
      'ABD');
    // Verbatim $$$ ... $$$ sections
    CheckEqual(TextPreprocess(
      '$$'#10 +
      'answer = 42'#10 +
      '$$'#10 +
      '$$$'#10 +
      'raw $(answer)'#10 +
      '$$$'#10 +
      'done=$(answer)'),
      'raw $(answer)'#10 +
      'done=42');
    // Missing $endif$ must not cause an access violation
    CheckEqual(TextPreprocess(
      'before $if missing$skipped'),
      'before ');
    // Normal conditional skipping remains unchanged
    CheckEqual(TextPreprocess(
      'before $if missing$skipped$else$kept$endif$ after'),
      'before kept after');
    // Valid nested fallback
    CheckEqual(TextPreprocess(
      'before $(missing|$(also|yes))'),
      'before yes');
    // Missing outer closing parenthesis: no out-of-bounds scan
    CheckEqual(TextPreprocess(
      'before $(missing|$(also)'),
      'before ');
    // # and // inside quoted DSL values are not treated as comments
    TestJop(
      '$$'#10 +
      'message = "hello # world"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"hello # world"}');
    TestJop(
      '$$'#10 +
      'message = "hello // world"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"hello // world"}');
    TestJop(
      '$$'#10 +
      'name = "hello"'#10 +
      'message = "$(name)#tag"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"hello#tag"}');
    // } or ] inside single-quoted template strings
    TestJop(
      '$$'#10 +
      'obj = {text:''a}b'', count:2}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{text:"a}b",count:2}}');
    // Unterminated strings inside a template must not read past #0
    CheckEqual(TextPreprocess(
      '$$'#10 +
      'obj = {text:"unterminated'),
      '');
    CheckEqual(TextPreprocess(
      '$$'#10 +
      'obj = {text:''unterminated'),
      '');
    // P0 #2: recursive includes
    mainFile   := WorkDir + 'jop-test-main.jop';
    outerFile  := WorkDir + 'jop-test-outer.jop';
    innerFile  := WorkDir + 'jop-test-inner.jop';
    insertFile := WorkDir + 'jop-test-insert.jop';
    rawFile    := WorkDir + 'jop-test-raw.jop';
    try
      // inner.jop: defines a variable, then uses it
      Check(FileFromString(
        '$$'#10 +
        'answer = 42'#10 +
        '$$'#10 +
        '$if answer = 42$inner=$(answer)$endif$'#10,
        innerFile));
      // outer.jop: recursively includes inner.jop
      Check(FileFromString(
        '$$'#10 +
        'include "jop-test-inner.jop"'#10 +
        '$$'#10 +
        'outer=$(answer)'#10,
        outerFile));
      // main.jop: recursively includes outer.jop
      Check(FileFromString(
        '$$'#10 +
        'include "jop-test-outer.jop"'#10 +
        '$$'#10 +
        'result=$(answer)',
        mainFile));
      src := RawUtf8FromFile(mainFile);
      CheckEqual(
        TextPreprocess(src, [], WorkDir),
        'inner=42'#10 +
        'outer=42'#10 +
        'result=42',
        'recursive include');
      // insert: file contents must NOT be preprocessed
      Check(FileFromString(
        'raw=$(answer)'#10 +
        '$if answer$verbatim$endif$'#10,
        rawFile));
      Check(FileFromString(
        '$$'#10 +
        'answer = 42'#10 +
        'insert "jop-test-raw.jop"'#10 +
        '$$'#10 +
        'after=$(answer)',
        insertFile));
      src := RawUtf8FromFile(insertFile);
      CheckEqual(
        TextPreprocess(src, [], WorkDir),
        'raw=$(answer)'#10 +
        '$if answer$verbatim$endif$'#10 +
        'after=42',
        'verbatim insert');
    finally
      DeleteFile(mainFile);
      DeleteFile(outerFile);
      DeleteFile(innerFile);
      DeleteFile(insertFile);
      DeleteFile(rawFile);
    end;
    Check(not TextPreprocessToFile('', mainFile));
  end;

  procedure TestJopP1;
  var
    tmp: TSynTempAdder;
    src, actual: RawUtf8;
    fn: TFileName;
  begin
    TestJop(
      '$$'#10 +
      'message = "a\"b"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"a\"b"}');
    TestJop(
      '$$'#10 +
      'message = "a\"b"'#10 +
      '$$'#10 +
      '{value:$"$(message)"}',
      '{value:"a\"b"}');
    // P1.2: remove comments without duplicating preceding content
    TestJop(
      '$$'#10 +
      'obj = {'#10 +
      '  a: 1  # comment'#10 +
      '  b: 2'#10 +
      '}'#10 +
      '$$'#10 +
      '{data: {$(obj)}}',
      '{data:{a:1,b:2}}');
    // P1.3: debug comments should be explicitly enabled
    src := '$$'#10'a=1'#10'$$'#10'{a:$(a)}';
    Check(PosEx('debug:', JsonPreprocess(src, json5)) = 0);
    Check(PosEx('debug:', JsonPreprocess(src, json5, [jppDebugComment])) > 0);
    // P1.4A: raw fallback content must be JSON-escaped
    TestJop('{value:$"$(missing|a"b\c)"}', '{value:"a\"b\\c"}');
    // P1.4A: numeric constants must not be modified
    TestJop(
      '$$'#10 +
      'number = 42'#10 +
      '$$'#10 +
      '{value:$"$(number)"}',
      '{value:"42"}');
    // P1.4A: already-escaped strings must not be escaped twice
    TestJop(
      '$$'#10 +
      'message = "a\"b"'#10 +
      '$$'#10 +
      '{value:$"$(message)"}',
      '{value:"a\"b"}');
    // P1.4B: escape raw values when registering a quoted definition
    TestJop(
      '$$'#10 +
      'name = He said "hello"'#10 +
      'message = "User: $(name)"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"User: He said \"hello\""}');
    // P1.4B: escape backslashes during early expansion
    TestJop(
      '$$'#10 +
      'path = C:\work\test'#10 +
      'message = "Path: $(path)"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"Path: C:\\work\\test"}');
    // P1.4B: constant values inside quoted definitions
    TestJop(
      '$$'#10 +
      'number = 42'#10 +
      'message = "number=$(number)"'#10 +
      '$$'#10 +
      '{value:$(message)}',
      '{value:"number=42"}');
    // Direct unit test for AdderJsonEscape()
    // Covers quotes, backslashes, LF, TAB, #1 and embedded #0.
    src := 'a'#0'"\'#10#9#1;
    tmp.Init;
    tmp.Add('[');
    AdderJsonEscape(tmp, pointer(src), PUtf8Char(pointer(src)) + length(src));
    tmp.Add(']');
    tmp.Done(actual);
    CheckEqual(actual, '[a\u0000\"\\\n\t\u0001]',
      'AdderJsonEscape');
    // Fast path: content without escaping
    tmp.Init;
    src := 'hello';
    AdderJsonEscape(tmp, pointer(src), PUtf8Char(pointer(src)) + 5);
    tmp.Done(actual);
    CheckEqual(actual, 'hello', 'AdderJsonEscape plain');
    // P1.1 / P1.5: include filename parsing and absolute paths
    fn := ExpandFileName(WorkDir + 'jop-p1-include.txt');
    Check(FileFromString('included'#10, fn));
    try
      // P1.1: unquoted filename followed by spaces and comment
      CheckEqual(TextPreprocess(
        '$$'#10 +
        'include jop-p1-include.txt   # comment'#10 +
        '$$'#10 +
        'done', [], WorkDir),
        'included'#10'done',
        'include with comment');
      // P1.1: trim trailing whitespace without a comment
      CheckEqual(TextPreprocess(
        '$$'#10 +
        'include jop-p1-include.txt   '#10 +
        '$$'#10 +
        'done', [], WorkDir),
        'included'#10'done',
        'include trailing spaces');
      // P1.5: absolute include without an IncludeRoot
      src := '$$'#10 +
        'include "' + StringToUtf8(fn) + '"'#10 +
        '$$'#10 +
        'done';
      CheckEqual(TextPreprocess(src, [jppIncludeAbsolute]),
        'included'#10'done',
        'absolute include');
      // P1.5: absolute include rejected without its flag
      CheckEqual(TextPreprocess(src),
        'done',
        'absolute include rejected');
      // Recognize // comments after unquoted include filenames
      CheckEqual(TextPreprocess(
        '$$'#10 +
        'include jop-p1-include.txt // comment'#10 +
        '$$'#10 +
        'done', [], WorkDir),
        'included'#10'done',
        'include with // comment');
    finally
      DeleteFile(fn);
    end;
    // Quoted include filenames containing #
    fn := WorkDir + 'jop#config.txt';
    Check(FileFromString('included'#10, fn));
    try
      CheckEqual(TextPreprocess(
        '$$'#10 +
        'include "jop#config.txt"'#10 +
        '$$'#10 +
        'done', [], WorkDir),
        'included'#10'done');
    finally
      DeleteFile(fn);
    end;
    // Comment markers immediately after macro expansion
    TestJop(
      '$$'#10 +
      'name = hello'#10 +
      'obj = {text:"$(name)#tag"}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{text:"hello#tag"}}');
    TestJop(
      '$$'#10 +
      'name = hello'#10 +
      'obj = {text:"$(name)//tag"}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{text:"hello//tag"}}');
    // URL should not be truncated at //
    TestJop(
      '$$'#10 +
      'url = https://example.org/api'#10 +
      '$$'#10 +
      '{url:$(url)}',
      '{url:"https://example.org/api"}');
    // A real trailing // comment must still be ignored
    TestJop(
      '$$'#10 +
      'url = https://example.org/api // comment'#10 +
      '$$'#10 +
      '{url:$(url)}',
      '{url:"https://example.org/api"}');
    // Preserve # and // inside quoted definitions
    TestJop(
      '$$'#10 +
      'url = "https://example.org/api#section"'#10 +
      '$$'#10 +
      '{url:$(url)}',
      '{url:"https://example.org/api#section"}');
    // Preserve URLs inside object templates
    TestJop(
      '$$'#10 +
      'obj = {url:"https://example.org/api"}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{url:"https://example.org/api"}}');
    // an unquoted value may end a template
    TestJop(
      '$$'#10 +
      'obj = {a:1, b:hello}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{a:1,b:"hello"}}');
    TestJop(
      '$$'#10 +
      'arr = [one, two]'#10 +
      '$$'#10 +
      '[$(arr)]',
      '["one","two"]');
    CheckEqual(JsonPreprocess(
      '$$'#10 +
      'bad = {a:1, b}'#10 +
      '$$'#10 +
      '{$(bad)}', jsonCompact), '', 'malformed template');
    // a missing value must not take the next member as its value
    CheckEqual(JsonPreprocess(
      '$$'#10 +
      'bad = {a:1, b:, c:2}'#10 +
      '$$'#10 +
      '{$(bad)}', jsonCompact), '', 'missing value in template');
    CheckEqual(JsonPreprocess(
      '$$'#10 +
      'key = b'#10 +
      '$$'#10 +
      '{a:1,$(key),c:2}', jsonCompact), '', 'missing value after variable');
    TestJop(
      '$$'#10 +
      'url = https://example.org/api#section'#10 +
      '$$'#10 +
      '{url:$(url)}',
      '{url:"https://example.org/api#section"}');
    TestJop(
      '$$'#10 +
      'url = https://example.org/api # comment'#10 +
      '$$'#10 +
      '{url:$(url)}',
      '{url:"https://example.org/api"}');
    TestJop(
      '$$'#10 +
      'obj = {a:123}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{a:123}}');
    // comments must not affect template boundaries or merge adjacent tokens
    TestJop(
      '$$'#10 +
      'name = hello'#10 +
      'obj = {a:$(name) # comment with } and "'#10 +
      'b:2}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{a:"hello",b:2}}');
    // nested templates are not substituted into strings, as in ExpandTo()
    TestJop(
      '$$'#10 +
      'inner = {x:"hello"}'#10 +
      'obj = {text:"a$(inner)b", empty:'''', single:''$(inner)''}'#10 +
      '$$'#10 +
      '{direct:$"a$(inner)b",data:{$(obj)}}',
      '{direct:"ab",data:{text:"ab",empty:"",single:""}}');
    // within template strings, # and // are no comments, plain values are
    // JSON-escaped, and $".." is expanded as an ordinary ".." string
    TestJop(
      '$$'#10 +
      'obj = {a:"room #1 // b", b:''c #2''}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{a:"room #1 // b",b:"c #2"}}');
    TestJop(
      '$$'#10 +
      'path = C:\work\test'#10 +
      'name = say "hi"'#10 +
      'obj = {d:''C:\'', a:"$(path)", b:"$(name)", c:$"in $(path)"}'#10 +
      '$$'#10 +
      '{data:{$(obj)}}',
      '{data:{d:"C:\\",a:"C:\\work\\test",b:"say \"hi\"",' +
        'c:"in C:\\work\\test"}}');
    TestJop(
      '$$'#10'empty=""'#10'$$'#10 +
      '[ $if empty$ 1 $else$ 2 $endif$ ]',
      '[2]');
    TestJop(
      '$$'#10'empty=""'#10'$$'#10 +
      '[ $ifdef empty$ 1 $else$ 2 $endif$ ]',
      '[2]');
    TestJop(
      '$$'#10'filled="yes"'#10'$$'#10 +
      '[ $ifdef filled$ 1 $else$ 2 $endif$ ]',
      '[1]');
  end;

var
  J: RawUtf8;
begin
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$a$}',
    '{a:1}');
  TestJop(
    '$$'#10'a= 1'#10'$$'#10'{a:$(a)}',
    '{a:1}');
  TestJop(
    '$$'#10'a =1'#10'$$'#10'{a:$a$}',
    '{a:1}');
  TestJop(
    '$$'#10' a = 1 '#10'$$'#10'{a:$a$}',
    '{a:1}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$(os:name)}',
    Join(['{a:"', OSVersionShort,'"}']));
  J := GlobalInfoFind('net:mac');
  if J <> '' then
    TestJop(
      '$$'#10'a=1'#10'$$'#10'{a:$net:mac$}',
      Join(['{a:"', J,'"}']));
  TestJop(
    '$$'#10'a=b'#10'$$'#10'{a:$a$,b:$net:none$,c:$"$a$ ${os:nope|$a$}+"}',
    '{a:"b",b:null,c:"b b+"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$a|0$,b:$b|2$}',
    '{a:1,b:2}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$(a|b),b:$b|a$}',
    '{a:1,b:"a"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$(a|b),b:$b|$(a)$}',
    '{a:1,b:1}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$(a|b),b:$b|$(c|a)$}',
    '{a:1,b:"a"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$(a|b),b:$(b|$(c|a))}',
    '{a:1,b:"a"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$a$,b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$a$,b:"$a$",c{d:$(a)}}',
    '{a:1,b:"$a$",c:{d:1}}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$none|$a$$,b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$none|"1"$,b:$"$a$"}',
    '{a:"1",b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:$no|$ne|$a$$$,b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{a:${no|${ne|${a}}},b:$"$a$"}',
    '{a:1,b:"1"}');
  J := '# comment'#10'$$'#10'# comment'#10'var=1'#10'a=number $var$'#10'$$'#10;
  TestJop(
    J + '[ 1 2 ]',
    '[1,2]');
  TestJop(
    J + '[ $if a$ 1 $endif$ 2 ]',
    '[1,2]');
  TestJop(
    J + '[ $if a$ 1 $if var$ 2 $endif$ $endif$ 3 ]',
    '[1,2,3]');
  TestJop(
    J + '[ $if a$ 1 $if var$ 2 $else$ 3 $endif$ $else$ 4 $endif$5]',
    '[1,2,5]');
  TestJop(
    J + '[ $if a$ 1 $if no$ 2 $else$ 3 $endif$ $else$ 4 $endif$ 5 ]',
    '[1,3,5]');
  TestJop(
    J + '[ $if b$ 1 $if var$ 2 $else$ 3 $endif$ $else$ 4 $endif$ 5 ]',
    '[4,5]');
  J := '$$'#10'var=1'#10'a="number $var$" '#10'$$'#10;
  TestJop(
    J + '{a:$a$,b:$"$a$",c:$var$,d: $"$var$" ,e:"$var$",f:$"5432$var$0"}',
    '{a:"number 1",b:"number 1",c:1,d:"1",e:"$var$",f:"543210"}');
  TestJop(
    J + '{$a$:0,b:$exe:arch$,c:$"http://toto/$exe:arch$",d:$os:none$,e:$"a$os:no$s"}',
    '{"number 1":0,b:"' + CPU_ARCH_TEXT + '",c:"http://toto/' + CPU_ARCH_TEXT +
     '",d:null,e:"as"}');
  TestJop(
    J + '# comment 2'#10'$$ section 2'#10'$ifdef a$ b=10'#10'$endif$'#10'$$'#10 +
    '[$ifdef b$ 99 $else$ 0 $endif$ $(b) $(a) 100]',
    '[99,10,"number 1",100]');
  TestJop(
    J + '$$ section 2'#10'$ifdef a$ b=1'#10'a=2'#10'$endif$'#10'$$'#10 +
    '[$ifdef b$ $(b) $else$ 0 $endif$ $(b) $(a) 10]',
    '[1,1,2,10]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{ $if a$ a:$a$ $endif$, b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{$if b$a:$a$$endif$b:$"$a$"}',
    '{b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{$ifdef a$ $else$ a:$a$ $endif$, b:$"$a$"}',
    '{b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{$ifdef a$$else$a:$a$$endif$b:$"$a$"}',
    '{b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{ $if a = 1$ a:$a$ $endif$, b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{ $if a = x$ a:$a$ $endif$, b:$"$a$"}',
    '{b:"1"}');
  TestJop(
    '$$'#10'a=x'#10'$$'#10'{ $if a = x$ a:$a$ $endif$, b:$"$a$"}',
    '{a:"x",b:"x"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{ $if a = $a$$ a:$a$ $endif$, b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=xy'#10'$$'#10'{ $if a = $a$ $ a:$a$ $endif$, $a$:$"$a$"}',
    '{a:"xy","xy":"xy"}', {nest=}false);
  TestJop(
    '$$'#10'a=xy'#10'$$'#10'{ $if yz > $a$ $ a:$a$ $endif$, $a$:$"$a$"}',
    '{"xy":"xy"}', {nest=}false);
  TestJop(
    '$$'#10'a=xy'#10'$$'#10'{ $if a < yz $ a:$a$ $endif$, $a$:$"$a$"}',
    '{a:"xy","xy":"xy"}', {nest=}false);
  TestJop(
    '$$'#10'a =1'#10'$$'#10'{ $if a <> 0 $ a:$a$ $endif$, b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=10'#10'$$'#10'{ $if a > 5 $ a:$a$ $endif$, b:$"$a$"}',
    '{a:10,b:"10"}');
  TestJop(
    '$$'#10'a=10'#10'five=5'#10'$$'#10'{ $if a > $five$ $ a:$a$ $endif$, b:$"$a$"}',
    '{a:10,b:"10"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{$if a=1$a:$a$$endif$b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{ $if a = 0$ a:$a$ $endif$, b:$"$a$"}',
    '{b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'{ $if a = 10$ a:$a$ $endif$, b:$"$a$"}',
    '{b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'b=$a$'#10'$$'#10'{ $if a = $b$$ a:$a$ $endif$, b:$"$a$"}',
    '{a:1,b:"1"}');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $ifdef a$ 1 $else$ 2 $endif$ ]', '[1]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if a>0$ 1 $else$ 2 $endif$ ]', '[1]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if a<10$ 1 $else$ 2 $endif$ ]', '[1]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if a > 01 $ 1 $else$ 2 $endif$ ]', '[2]');
  TestJop(
    '$$'#10'a=10'#10'$$'#10'[ $if a > 9 $ 1 $else$ 2 $endif$ ]', '[1]');
  TestJop(
    '$$'#10'a=10'#10'$$'#10'[ $if a > 9 $ $else$ 2 $endif$ ]', '[]');
  TestJop(
    '[ $if cpu:threads > 0 $ 1 $else$ 2 $endif$ ]', '[1]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $ifdef a$ 1 $else$ 2 $endif$ ]', '[1]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if a$ 1 $if no$ 2 $endif$ 4 $else$ 5 $endif$ 6 ]',
    '[1,4,6]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if a$ 1 $if no$ 2 $else$ 3 $endif$ 4 $else$ 5 $endif$ 6 ]',
    '[1,3,4,6]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if no$ 1 $if a$ 2 $else$ 3 $endif$ 4 $else$ 5 $endif$ 6 ]',
    '[5,6]');
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if no$ 1 $if a$ 2 $else$ 3 $endif$ 4 $else$ 5 $else$ 6 $else$ 7 $endif$ 8 ]',
    '[5,7,8]'); // $else$ is just a non-recursive toggle ;)
  TestJop(
    '$$'#10'a=1'#10'$$'#10'[ $if a$ 1 $if no$ 2 $endif$ 4 $else$ 5 $else$ 6 $endif$ 7 ]',
    '[1,4,6,7]');
  TestJop(
    '[ $if no$ 1 $if no$ 2 $else$ 3 $endif$ 4 $else$ 5 $endif$ 6 ]',
    '[5,6]');
  TestJopText;
  TestJopP1;
end;


{ TCollTestsI }

class function TCollTestsI.GetClass: TCollectionItemClass;
begin
  result := TCollTest;
end;


{ TCollTstDynArray}

class procedure TCollTstDynArray.FVReader(
  var Context: TJsonParserContext; Data: pointer);
var
  P: PUtf8Char;
begin
  // '[1,2001,3001,4001,"1","1001"],[2,2002,3002,4002,"2","1002"],...'
  if Context.ParseArray then
    with PFV(Data)^ do
    begin
      P := Context.Json;
      Major := GetNextItemCardinal(P);
      Minor := GetNextItemCardinal(P);
      Release := GetNextItemCardinal(P);
      Build := GetNextItemCardinal(P);
      Context.Json := P;
      Main := Context.ParseString;
      Detailed := Context.ParseString;
      Context.ParseEndOfObject;
    end;
end;

class procedure TCollTstDynArray.FVWriter(W: TJsonWriter; Data: pointer;
  Options: TTextWriterWriteObjectOptions);
begin
  with PFV(Data)^ do
    W.Add('[%,%,%,%,"%","%"]', [Major, Minor, Release, Build, Main, Detailed],
      twJsonEscape);
end;

class procedure TCollTstDynArray.FVReader2(var Context: TJsonParserContext;
  Data: pointer);
var
  Values: array[0..5] of TValuePUtf8Char;
begin
  // '{"Major":1,"Minor":2001,"Release":3001,"Build":4001,"Main":"1","Detailed":"1001"},..
  if Context.ParseObject([
     'Major', 'Minor', 'Release', 'Build', 'Main', 'Detailed'], @Values) then
    with PFV(Data)^ do
    begin
      Major   := Values[0].ToInteger;
      Minor   := Values[1].ToInteger;
      Release := Values[2].ToInteger;
      Build   := Values[3].ToInteger;
      Main    := Values[4].ToString;
      Detailed := Values[5].ToString;
    end;
end;

class procedure TCollTstDynArray.FVWriter2(W: TJsonWriter; Data: pointer;
  Options: TTextWriterWriteObjectOptions);
begin
  with PFV(Data)^ do
    W.AddJsonEscape(['Major', Major,
                     'Minor', Minor,
                     'Release', Release,
                     'Build', Build,
                     'Main', Main,
                     'Detailed', Detailed]);
end;

class procedure TCollTstDynArray.FVClassReader(var Context: TJsonParserContext;
  Value: TObject);
var
  Values: array[0..5] of TValuePUtf8Char;
begin
  // '{"Major":2,"Minor":2002,"Release":3002,"Build":4002,"Main":"2","BuildDateTime":"1911-03-15"}'
  if Context.ParseObject([
     'Major', 'Minor', 'Release', 'Build', 'Main', 'BuildDateTime'], @Values) then
    with TFileVersion(Value) do
    begin
      Major   := Values[0].ToInteger;
      Minor   := Values[1].ToInteger;
      Release := Values[2].ToInteger;
      Build   := Values[3].ToInteger;
      Main    := Values[4].ToString;
      BuildDateTime := Values[5].Iso8601ToDateTime;
    end;
end;

class procedure TCollTstDynArray.FVClassWriter(W: TJsonWriter; Value: TObject;
  Options: TTextWriterWriteObjectOptions);
begin
  with TFileVersion(Value) do
    W.AddJsonEscape(['Major',   Major,
                     'Minor',   Minor,
                     'Release', Release,
                     'Build',   Build,
                     'Main',    Main,
                     'BuildDateTime', DateTimeToIso8601Text(BuildDateTime)]);
end;


{ TCollTests }

function TCollTests.Add: TCollTest;
begin
  result := inherited Add as TCollTest;
end;

class function TCollTests.GetClass: TCollectionItemClass;
begin
  result := TCollTest;
end;

function TCollTests.GetCollItem(Index: Integer): TCollTest;
begin
  result := Items[Index] as TCollTest;
end;


{ TCollTst }

constructor TCollTst.Create;
begin
  inherited;
  fColl := TCollTests.Create;
  fTCollTest := TCollTest.Create(nil);
end;

destructor TCollTst.Destroy;
begin
  fColl.Free;
  fTCollTest.Free;
  fStr.Free;
  inherited;
end;

function TCollTst.GetColl: TCollTests;
begin
  result := fColl;
end;

procedure TCollTst.SetColl(const Value: TCollTests);
begin
  fColl.Free;
  fColl := Value;
end;

type
  TPersistentToJson = class(TPersistent)
  protected
    fName: RawUtf8;
    fEnum: TSynBackgroundThreadProcessStep;
    fSets: TSynBackgroundThreadProcessSteps;
  published
    property Name: RawUtf8
      read fName write fName;
    property Enum: TSynBackgroundThreadProcessStep
      read fEnum write fEnum default flagIdle;
    property Sets: TSynBackgroundThreadProcessSteps
      read fSets write fSets default [];
  end;

  TRange = record
    Min, Max: Integer;
  end;

  TOffense = record
    Damage, AttackSpeed: TRange;
  end;

  TEnemy = class(TSynPersistent)
  private
    fEnabled: Boolean;
    fName: string;
    function GetOffense: RawJson;
    procedure SetOffense(Value: RawJson);
  public
    Off: TOffense;
  published
    property Enabled: Boolean
      read fEnabled write fEnabled;
    property Name: string
      read fName write fName;
    property Offense: RawJson
      read GetOffense write SetOffense;
  end;

function TEnemy.GetOffense: RawJson;
begin
  result := JsonEncode([
    'damage',
      '{', 'min', Off.Damage.Min,
           'max', Off.Damage.Max,
      '}',
    'attackspeed',
      '{', 'min', Off.AttackSpeed.Min,
           'max', Off.AttackSpeed.Max,
      '}']);
end;

procedure RangeFromJson(out Range: TRange; Json: PUtf8Char);
var
  V: array[0..1] of TValuePUtf8Char;
begin
  JsonDecode(Json, ['min', 'max'], @V);
  Range.Min := V[0].ToInteger;
  Range.Max := V[1].ToInteger;
end;

procedure TEnemy.SetOffense(Value: RawJson);
var
  V: array[0..1] of TValuePUtf8Char;
begin
  JsonDecode(Value, ['damage', 'attackspeed'], @V, true);
  RangeFromJson(Off.Damage, V[0].Text);
  RangeFromJson(Off.AttackSpeed, V[1].Text);
end;

type
  TTestCustomJsonRecord = packed record
    A, B, C: integer;
    D: RawUtf8;
    E: record
      E1, E2: double;
    end;
    F: TDateTime;
  end;

  TTestCustomJsonArray = packed record
    A, B, C: byte;
    D: RawByteString;
    E: array of record
      E1: double;
      E2: string;
    end;
    F: TDateTime;
  end;

  TTestCustomJsonArrayWithoutF = packed record
    A, B, C: byte;
    D: RawByteString;
    E: array of record
      E1: double;
      E2: string;
    end;
  end;

  TTestCustomJsonArraySimpleArray = packed record
    F: RawUtf8;
    G: array of RawUtf8;
  end;

  TTestCustomJsonArraySimple = packed record
    A, B: Int64;
    C: array of TGuid;
    D: RawUtf8;
    E: array of TTestCustomJsonArraySimpleArray;
    H: RawUtf8;
  end;

  TTestCustomJsonArrayVariant = packed record
    A, B: Int64;
    C: array of variant;
    D: RawUtf8;
  end;

  TTestCustomJsonGitHub = packed record
    name: RawUtf8;
    id: cardinal;
    description: RawUtf8;
    fork: boolean;
    owner: record
      login: RawUtf8;
      id: currency;
    end;
  end;
  TTestCustomJsonGitHubs = array of TTestCustomJsonGitHub;

  TTestCustomJsonMixed = packed record
    status: RawUtf8;
    results: variant;
    price: double;
  end;

  TTestCustomJson2Title = packed record
    TITYPE, TIID, TICID, TIDSC30, TIORDER, TIDEL: RawUtf8;
  end;

  TTestCustomJson2Trans = packed record
    TRTYPE: RawUtf8;
    TRDATE: TDateTime;
    TRAA: RawUtf8;
    TRCAT1, TRCAT2, TRCAT3, TRACID: TTestCustomJson2Title;
    TRRMK: RawUtf8;
  end;

  TTestCustomJson2 = packed record
    Transactions: array of TTestCustomJson2Trans;
  end;

  TTestCustomDiscogs = packed record
    pagination: record
      per_page, items, page: Integer;
    end;
    releases: array of record
      status, title, format, _label, artist: RawUtf8; // label is a keyword
      year, id: Integer;
    end;
  end;

  TSubAB = packed record
    a: RawUtf8;
    b: integer;
  end;
  TSubABs = array of TSubAB;

  TSubCD = packed record
    c: byte;
    d: RawUtf8;
  end;
  TSubCDs = array of TSubCD;

  TAggregate = packed record
    abArr: TSubABs;
    cdArr: TSubCDs;
  end;

  TNestedDtoObject = class(TSynAutoCreateFields)
  private
    FFieldString: RawUtf8;
    FFieldInteger: integer;
    FFieldVariant: variant;
  published
    property FieldString: RawUtf8
      read FFieldString write FFieldString;
    property FieldInteger: integer
      read FFieldInteger write FFieldInteger;
    property FieldVariant: variant
      read FFieldVariant write FFieldVariant;
  end;

  TDtoObject = class(TSynAutoCreateFields)
  private
    FNestedObject: TNestedDtoObject;
    FSomeField: RawUtf8;
  published
    property NestedObject: TNestedDtoObject
      read FNestedObject;
    property SomeField: RawUtf8
      read FSomeField write FSomeField;
  end;

  TDtoObject2 = class(TDtoObject)
  private
    fLevel: TSynLogLevel;
  published
    property Level: TSynLogLevel
      read fLevel;
  end;

  TNestedDtoObject2 = class(TNestedDtoObject)
  private
    FNestedObject: TNestedDtoObject;
  published
    property NestedObject: TNestedDtoObject
      read FNestedObject;
  end;

  TDtoObject3 = class(TDtoObject)
  private
    FNestedObject2: TNestedDtoObject2;
  published
    property NestedObject2: TNestedDtoObject2
      read FNestedObject2;
  end;

  TObjectWithVariant = class(TSynPersistent)
  protected
    fValue: variant;
  published
    property Value: variant
      read fValue write fValue;
  end;

{$ifdef HASEXTRECORDRTTI}
  TStaticArrayOfInt = packed array[1..5] of Integer;

  TNewRtti = record
    Number: integer;
    StaticArray: array[1..2] of record
      Name: string;
      Single: Single;
      Double: Double;
    end;
    Int: TStaticArrayOfInt;
  end;

  TBookRecord = packed record
    name: string;
    author: record
      first_name: string;
      last_name: string;
    end;
  end;
{$endif HASEXTRECORDRTTI}

  TSimpleEnum = (enTest, enTest2);
  TEnumSet = set of TSimpleEnum;

  TEnumJsonTest = packed record
    Kind: TSimpleEnum;
    Count: integer;
  end;

  // validate enums and sets with setter methods
  TSimpleExample = class(TSynPersistent)
  private
    fFullName: string;
    fEnumSet: TEnumSet;
    fEnum: TSimpleEnum;
    procedure SetEnumSet(const Value: TEnumSet);
    procedure SetFullName(const Value: string);
    procedure SetEnum(const Value: TSimpleEnum);
  published
    property FullName: string
      read fFullName write SetFullName;
    property EnumSet: TEnumSet
      read fEnumSet write SetEnumSet;
    property Enum: TSimpleEnum
      read fEnum write SetEnum;
  end;
  TSimpleExampleObjArray = array of TSimpleExample;

procedure TSimpleExample.SetEnumSet(const Value: TEnumSet);
begin
  fEnumSet := Value;
end;

procedure TSimpleExample.SetFullName(const Value: string);
begin
  fFullName := Value;
end;

procedure TSimpleExample.SetEnum(const Value: TSimpleEnum);
begin
  fEnum := Value;
end;

type
  TPropTest = class(TSynJsonFileSettings)
  private
    fProp1: RawUtf8;
    fProp2: RawUtf8;
    fSimple: TSimpleExampleObjArray;
    procedure Setprop1(AValue: RawUtf8);
    procedure Setprop2(AValue: RawUtf8);
  published
    property prop1: RawUtf8
      read fProp1 write Setprop1;
    property prop2: RawUtf8
      read fProp2 write Setprop2;
    property simple: TSimpleExampleObjArray
      read fSimple;
  end;

procedure TPropTest.Setprop1(AValue: rawUtf8);
begin
  if fprop1 = AValue then 
    exit;
  fprop1 := AValue;
end;

procedure TPropTest.Setprop2(AValue: rawUtf8);
begin
  if fprop2 = AValue then 
    exit;
  fprop2 := AValue;
end;

type
  TMySettings = class(THttpProxyServerSettings)
  protected
    fLines: TRawUtf8DynArray;
  published
    // validate custom text lines (e.g. 'name=value') in its own section
    property Lines: TRawUtf8DynArray
      read fLines;
  end;

const
  SIMPLEENUM2TXT: array[TSimpleEnum] of RawUtf8 = (
    'un', 'd\eux');

type
  TDirectJsonRecord = packed record
    I: integer;
    S: SpiUtf8;
  end;
  TDirectJsonRecords = array of TDirectJsonRecord;

procedure TTestCoreProcess.EncodeDecodeJSON;
var
  J, J2, K, U, U2, y: RawUtf8;
  info: TGetJsonField;
  P: PUtf8Char;
  vv: variant;
  binary, zendframeworkJson, discogsJson: RawByteString;
  V: array[0..4] of TValuePUtf8Char;
  i, a, n, err: integer;
  r: Double;
  Parser: TRttiCustom;
  JR, JR2: TTestCustomJsonRecord;
  JA, JA2: TTestCustomJsonArray;
  JAS: TTestCustomJsonArraySimple;
  JAV: TTestCustomJsonArrayVariant;
  Trans: TTestCustomJson2;
  Disco, Disco2: TTestCustomDiscogs;
  Cache: TEntry;
  peop: TOrmPeople;
  strict, Valid: boolean;
  RB: RawBlob;
  Enemy: TEnemy;
  Instance: TRttiCustom;
  Coll, C2: TCollTst;
  MyItem: TCollTest;
  Comp: TComplexNumber;
  t: TPropTest;
  DA: TDynArray;
  F: TFV;
  TLNow: TTimeLog;

  procedure TestSQL;
  var
    Decoder: TJsonObjectDecoder;
    Params: TExtractInlineParameters;
    J, J2, U, U2: RawUtf8;
  begin
    J := '{"a":"\uFFF0not base64","b":"\uFFF1not date",' +
         '"c":"\uFFF0YWJj","d":"\uFFF12026-12-29"}';
    U := Copy(BinToBase64WithMagic('abc'), 1, 3);
    U2 := U;
    U2[3] := #$b1;
    U := U + 'not base64';
    U2 := U2 + 'not date';
    // direct JSON to SQL decoding
    J2 := J;
    P := UniqueRawUtf8(J2);
    inc(P);
    Decoder.DecodeInPlace(P, nil, pNonQuoted);
    CheckEqual(Decoder.FieldCount, 4);
    CheckEqual(Decoder.FieldValues[0], U);
    CheckEqual(Decoder.FieldValues[1], U2);
    CheckEqual(Decoder.FieldValues[2], 'abc');
    CheckEqual(Decoder.FieldValues[3], '2026-12-29');
    Check(Decoder.FieldTypeApproximation[0] = ftaString);
    Check(Decoder.FieldTypeApproximation[1] = ftaString);
    Check(Decoder.FieldTypeApproximation[2] = ftaBlob);
    Check(Decoder.FieldTypeApproximation[3] = ftaDate);
    // inlined SQL parameter decoding
    Params.Parse(GetJsonObjectAsSql(J, false, true));
    CheckEqual(Params.Count, 4);
    CheckEqual(Params.Values[0], U);
    CheckEqual(Params.Values[1], U2);
    CheckEqual(Params.Values[2], 'abc');
    CheckEqual(Params.Values[3], '2026-12-29');
    Check(Params.Types[0] = sptText);
    Check(Params.Types[1] = sptText);
    Check(Params.Types[2] = sptBlob);
  end;

  procedure TestDirectProperties;
  var
    rec: TDirectJsonRecords;
    rc: TRttiCustom;
    obj: TMustacheObjectArray;
    getters: TMustacheObjectGetterArray;
    json: RawUtf8;
    i: integer;
    spi: TRttiCustom;
    pt: TRttiParserType;
  begin
    // validate type registration from name
    spi := Rtti.RegisterType(TypeInfo(SpiUtf8));
    Check(rcfSpi in spi.Flags);
    Check(spi <> PT_RTTI[ptRawUtf8], 'not spi');
    Check(Rtti.RegisterTypeFromName('SpiUtf8', @pt) = spi, 'spi');
    Check(pt = ptRawUtf8);
    Check(Rtti.RegisterTypeFromName('mormot.core.base.spiutf8') = spi);
    Check(Rtti.RegisterTypeFromName('RawUtf8') = PT_RTTI[ptRawUtf8]);
    rc := Rtti.RegisterTypeFromName('RawBlob');
    Check(rc = Rtti.RegisterType(TypeInfo(RawBlob)));
    Check(rcfIsRawBlob in rc.Cache.Flags);
    CheckEqual(rc.Cache.CodePage, CP_RAWBYTESTRING);     // = type RawByteString
    CheckEqual(rc.Info^.AnsiStringCodePage, CP_RAWBLOB); // internal usage
    rc := Rtti.RegisterTypeFromName('RawByteString');
    Check(not (rcfIsRawBlob in rc.Cache.Flags));
    Check(rc.Cache.CodePage = CP_RAWBYTESTRING);
    Check(Rtti.RegisterTypeFromName('TFileName') = PT_RTTI[ptString], 'TFileName');
    // validate TDirectJsonRecord serialization
    Rtti.RegisterFromText(TypeInfo(TDirectJsonRecord), 'I integer S SpiUtf8');
    rc := Rtti.RegisterFromText(TypeInfo(TDirectJsonRecords), 'I integer S SpiUtf8');
    Check(rcfHasOffsetGetProperties in rc.Flags);
    Check(rc.Props.Find('S')^.Value = spi);
    SetLength(rec, 2);
    Check(IsRecordDefaultOrVoid(@rec[0], TypeInfo(TDirectJsonRecord)));
    rec[0].I := 1;
    rec[0].S := 'alpha';
    rec[1].I := 2;
    rec[1].S := 'beta';
    Check(not IsRecordDefaultOrVoid(@rec[0], TypeInfo(TDirectJsonRecord)));
    SaveJson(rec, TypeInfo(TDirectJsonRecords), [twoNonExpandedArrays], json);
    CheckEqual(json,
      '{"fieldCount":2,"rowCount":2,"values":["I","S",1,"alpha",2,"beta"]}');
    // SPI masking must still use the generic path
    SaveJson(rec, TypeInfo(TDirectJsonRecords), [twoNonExpandedArrays], json,
      [woHideSensitivePersonalInformation]);
    CheckEqual(json,
      '{"fieldCount":2,"rowCount":2,"values":["I","S",1,"***",2,"***"]}');
    SaveJson(rec, TypeInfo(TDirectJsonRecords), [], json,
      [woHideSensitivePersonalInformation]);
    CheckEqual(json, '[{"I":1,"S":"***"},{"I":2,"S":"***"}]');
    // hidden property names also require the generic path
    rc.Props.NameChange('S', '');
    try
      SaveJson(rec, TypeInfo(TDirectJsonRecords), [twoNonExpandedArrays], json);
      CheckEqual(json, '{"fieldCount":1,"rowCount":2,"values":["I",1,2]}');
    finally
      rc.Props.NameChanges([], []);
    end;
    Rtti.RegisterObjArray(TypeInfo(TMustacheObjectArray), TMustacheObject);
    SetLength(obj, 2);
    try
      for i := 0 to high(obj) do
        obj[i] := TMustacheObject.Create;
      Check(IsObjectDefaultOrVoid(obj[0]));
      obj[0].Name := 'one';
      obj[1].Name := 'two';
      Check(not IsObjectDefaultOrVoid(obj[0]));
      SaveJson(obj, TypeInfo(TMustacheObjectArray), [twoNonExpandedArrays], json);
      CheckEqual(json, '{"fieldCount":1,"rowCount":2,"values":["Name","one","two"]}');
    finally
      ObjArrayClear(obj);
    end;
    Rtti.RegisterObjArray(TypeInfo(TMustacheObjectGetterArray), TMustacheObjectGetter);
    SetLength(getters, 2);
    try
      for i := 0 to high(getters) do
        getters[i] := TMustacheObjectGetter.Create;
      Check(IsObjectDefaultOrVoid(getters[0]));
      getters[0].Name := 'one';
      getters[1].Name := 'two';
      Check(not IsObjectDefaultOrVoid(getters[0]));
      SaveJson(getters, TypeInfo(TMustacheObjectGetterArray), [twoNonExpandedArrays],
        json);
      CheckEqual(json, '{"fieldCount":2,"rowCount":2,"values":' +
        '["Name","Computed","one","one","two","two"]}');
    finally
      ObjArrayClear(getters);
    end;
  end;

  procedure JsonConstants;
  var
    c: AnsiChar;
    jc: TJsonChar;
    bak, json, abc, def, void: RawUtf8;
    // _JSONCHARS: array[0 .. 127] of byte; if needs recompute
  begin
    // validate JSON_CHARS[] pre-computed table
    for c := #0 to '}' do
    begin
      jc := [];
      if c in [#0, ',', ']', '}', ':'] then
        include(jc, jcEndOfJsonFieldOr0);        // #0,]}:
      if c in [#0, ',', ']', '}'] then
        include(jc, jcEndOfJsonFieldNotName);    // #0,]}
      if c in [#0, #9, #10, #13, ' ',  ',', '}', ']'] then
        include(jc, jcEndOfJsonValueField);      // #0#9#10#13 ,}]
      if c in [#0, '"', '\'] then
        include(jc, jcJsonStringMarker);         // #0"\
      if c in ['-', '0'..'9'] then
      begin
        include(jc, jcDigitFirstChar);           // -0123456789
        JSON_TOKENS[c] := jtFirstDigit;
      end;
      if c in ['-', '+', '0'..'9', '.', 'E', 'e'] then
        include(jc, jcDigitFloatChar);           // -+.eE0123456789
      if c in ['_', '0'..'9', 'a'..'z', 'A'..'Z', '$'] then
        include(jc, jcJsonIdentifierFirstChar);  // _$0..9a..zA..Z
      if c in ['_', '-', '0'..'9', 'a'..'z', 'A'..'Z', '.', '[', ']', '$'] then
        include(jc, jcJsonIdentifier);           // _-.[]$0..9a..zA..Z
      Check(JSON_CHARS[c] = jc, 'JSON_CHARS');
    end;
    // validate RemoveMagicFromJson()
    abc  := BinToBase64WithMagic('abc');
    def  := BinToBase64WithMagic('def');
    void := BinToBase64WithMagic('');
    json := '{"a":"normal","b":123}'; // no magic
    bak := json;
    RemoveMagicFromJson(json);
    CheckEqual(json, bak);
    Check(pointer(json) = pointer(bak), 'idem1');
    json := '["' + abc + '"]'; // single magic
    RemoveMagicFromJson(json);
    CheckEqual(json, '["YWJj"]');
    json := '["' + abc + '","' + def + '"]'; // consecutive magic
    RemoveMagicFromJson(json);
    CheckEqual(json, '["YWJj","ZGVm"]');
    json := '["' + abc + '","one","two",3,"' + def + '","three"]';
    RemoveMagicFromJson(json); // normal strings between magic strings
    CheckEqual(json, '["YWJj","one","two",3,"ZGVm","three"]');
    json := '{"text":"one\"two","blob":"' + abc + '"}'; // escaped quote
    RemoveMagicFromJson(json);
    CheckEqual(json, '{"text":"one\"two","blob":"YWJj"}');
    json := '{"blob":"' + abc + '"}';
    bak := json; // shared instance
    RemoveMagicFromJson(json);
    CheckEqual(json, '{"blob":"YWJj"}');
    Check(pointer(json) <> pointer(bak), 'idem2');
    CheckEqual(bak, '{"blob":"' + abc + '"}');
    bak := json;
    RemoveMagicFromJson(json); // idempotent
    CheckEqual(json, bak);
    json := ''; // empty input
    RemoveMagicFromJson(json);
    CheckEqual(json, '');
    json := '[1,2,3,true,false,null]'; // no JSON strings at all
    bak := json;
    RemoveMagicFromJson(json);
    CheckEqual(json, bak);
    Check(pointer(json) = pointer(bak), 'idem3');
    json := '"' + abc + '"'; // top-level string
    RemoveMagicFromJson(json);
    CheckEqual(json, '"YWJj"');
    // empty BLOB - assuming BinToBase64WithMagic('') emits the magic prefix
    json := '["' + void + '"]';
    RemoveMagicFromJson(json);
    CheckEqual(json, '[""]');
    // magic occurs inside a string, but not as its prefix: must stay untouched
    json := '["prefix' + abc + '"]';
    bak := json;
    RemoveMagicFromJson(json);
    CheckEqual(json, bak);
    // textual "\uFFF0" JSON escape is not the actual UTF-8 magic marker
    json := '["\uFFF0YWJj"]';
    bak := json;
    RemoveMagicFromJson(json);
    CheckEqual(json, bak);
    // magic in a property name
    json := '{"' + abc + '":"value"}';
    RemoveMagicFromJson(json);
    CheckEqual(json, '{"YWJj":"value"}');
    // magic in both property name and value
    json := '{"' + abc + '":"' + def + '"}';
    RemoveMagicFromJson(json);
    CheckEqual(json, '{"YWJj":"ZGVm"}');
    // escaped backslash just before the closing quote
    json := '{"text":"one\\","blob":"' + abc + '"}';
    RemoveMagicFromJson(json);
    CheckEqual(json, '{"text":"one\\","blob":"YWJj"}');
    // several escaped quotes/backslashes before the magic string
    json := '{"text":"a\"b\\c\"d","blob":"' + abc + '"}';
    RemoveMagicFromJson(json);
    CheckEqual(json, '{"text":"a\"b\\c\"d","blob":"YWJj"}');
    // unique string should really be compacted in place
    json := '["' + abc + '","tail"]';
    p := UniqueRawUtf8(json);
    RemoveMagicFromJson(json);
    Check(pointer(json) = p, 'inplace');
    CheckEqual(json, '["YWJj","tail"]');
    // several consecutive empty/non-empty BLOBs
    json := '["' + void + '","' + abc + '","' + void + '","' + def + '"]';
    RemoveMagicFromJson(json);
    CheckEqual(json, '["","YWJj","","ZGVm"]');
    json := '["' + abc + ',"unfinished';
    RemoveMagicFromJson(json);
    CheckEqual(json, '["YWJj,"unfinished');
  end;

  procedure TestMyColl(MyColl: TMyCollection);
  begin
    if CheckFailed(MyColl <> nil) then
      exit;
    MyItem := MyColl.Add as TCollTest;
    Check(MyItem.ClassType = TCollTest);
    MyItem.Length := 10;
    MyItem.Color := 20;
    MyItem.Name := 'ABC';
    U := ObjectToJson(MyColl);
    CheckEqual(U, '[{"Color":20,"Length":10,"Name":"ABC"}]');
    MyColl.Free;
  end;

  procedure TCollTstDynArrayTest;
  var
    CA: TCollTstDynArray;
    i: integer;
    tmp: RawUtf8;
    pu: PUtf8Char;
  begin
    CA := TCollTstDynArray.Create;
    try
      CA.Str := TStringList.Create;
      FastSetString(tmp, pointer(J), length(J));
      Check(JsonToObject(CA, pointer(tmp), Valid)^ = #0);
      Check(Valid);
      Check(CA.One.Color = 2);
      Check(CA.One.Name = 'test2');
      if Check(CA.Coll.Count = 1) then
        Check(CA.Coll[0].Name = 'test');
      Check(CA.One.Length = 10);
      Check(CA.Str.Count = 10000);
      for i := 1 to CA.Str.Count do
        Check(StrToInt(CA.Str[i - 1]) = i);
      SetLength(CA.fInts, 20000);
      for i := 0 to high(CA.Ints) do
        CA.Ints[i] := i;
      U := ObjectToJson(CA);
      check(IsValidJson(U));
    finally
      CA.Free;
    end;
    //FileFromString(U, WorkDir + 'testca1.json');
    CA := TCollTstDynArray.Create;
    try
      CA.Str := TStringList.Create;
      Check(JsonToObject(CA, pointer(U), Valid)^ = #0);
      Check(Valid, 'cavalue1');
      Check(CA.Str.Count = 10000);
      for i := 1 to CA.Str.Count do
        Check(StrToInt(CA.Str[i - 1]) = i);
      CheckEqual(length(CA.Ints), 20000, 'calen1');
      for i := 0 to high(CA.Ints) do
        CheckEqual(CA.Ints[i], i, 'caints1');
      SetLength(CA.fTimeLog, CA.Str.Count);
      TLNow := TimeLogNow and (not 63);
      for i := 0 to high(CA.TimeLog) do
        CA.TimeLog[i] := TLNow + i and 31; // and 31 to avoid min:sec rounding
      U := ObjectToJson(CA);
      //FileFromString(U, WorkDir + 'testca2.json');
      SetLength(CA.fInts, 2);
      SetLength(CA.fTimeLog, 2);
      Check(JsonToObject(CA, pointer(U), Valid)^ = #0);
      Check(Valid, 'cavalue2');
      CheckEqual(Length(CA.Ints), 20000, 'calen2');
      CheckEqual(Length(CA.TimeLog), CA.Str.Count, 'cacount');
      for i := 0 to high(CA.Ints) do
        if CheckFailed(CA.Ints[i] = i, 'caints2') then
          break; // do not put too many errors in the log
      for i := 0 to high(CA.TimeLog) do
        CheckEqual(CA.TimeLog[i], TLNow + i and 31, 'catl');
      DA.Init(TypeInfo(TFVs), CA.fFileVersions);
      for i := 1 to 1000 do
      begin
        F.Major := i;
        F.Minor := i + 2000;
        F.Release := i + 3000;
        F.Build := i + 4000;
        F.Main := IntToStr(i);
        F.Detailed := IntToStr(i + 1000);
        DA.Add(F);
      end;
      U := ObjectToJson(CA);
      check(IsValidJson(U), 'ivj');
      DA.Clear;
      CheckEqual(Length(CA.FileVersion), 0, 'fv');
      pu := JsonToObject(CA, pointer(U), Valid);
      Check((pu <> nil) and
            (pu^ = #0));
      Check(Valid, 'cavalid');
      Check(Length(CA.Ints) = 20000);
      Check(Length(CA.TimeLog) = CA.Str.Count);
      Check(Length(CA.FileVersion) = 1000);
      for i := 1 to 1000 do
        with CA.FileVersion[i - 1] do
        begin
          Check(Major = i);
          Check(Minor = i + 2000);
          Check(Release = i + 3000);
          Check(Build = i + 4000);
          Check(StrToInt(Main) = i);
          Check(StrToInt(Detailed) = i + 1000);
        end;
    finally
      CA.Free;
    end;
  end;

  procedure TFileVersionTest(Full: boolean);
  var
    V, F: TFileVersion;
    J: RawUtf8;
    i: integer;
    Valid: boolean;
  begin
    V := TFileVersion.Create('');
    F := TFileVersion.Create('');
    try
      for i := 1 to 1000 do
      begin
        if Full then
        begin
          V.Major := i;
          V.Minor := i + 2000;
          V.Release := i + 3000;
          V.Build := i + 4000;
          V.Main := IntToStr(i);
        end;
        V.BuildDateTime := 4090.0 + i;
        J := ObjectToJson(V);
        check(IsValidJson(J));
        JsonToObject(F, pointer(J), Valid);
        if CheckFailed(Valid) then
          continue;
        if Full then
        begin
          Check(F.Major = i);
          Check(F.Minor = V.Minor);
          Check(F.Release = V.Release);
          Check(F.Build = V.Build);
          Check(F.Main = V.Main);
        end;
        CheckSame(V.BuildDateTime, F.BuildDateTime);
      end;
    finally
      F.Free;
      V.Free;
    end;
  end;

  procedure ABCD;
  begin
    Check(Parser.Props.List[0].Name = 'A');
    Check(Parser.Props.List[0].Value.Parser = ptInteger);
    Check(Parser.Props.List[1].Name = 'B');
    Check(Parser.Props.List[1].Value.Parser = ptInteger);
    Check(Parser.Props.List[2].Name = 'C');
    Check(Parser.Props.List[2].Value.Parser = ptInteger);
    Check(Parser.Props.List[3].Name = 'D');
    Check(Parser.Props.List[3].Value.Parser = ptRawUtf8);
  end;

  procedure ABCDE(pt: TRttiParserType);
  var
    p: PRttiCustomProp;
    v: TRttiCustom;
  begin
    ABCD;
    p := @Parser.Props.List[4];
    Check(p^.Name = 'E');
    Check(p^.Value.Parser = pt);
    if pt = ptDynArray then
      v := p^.Value.ArrayRtti
    else
      v := p^.Value;
    Check(v.Props.Count = 2);
    Check(v.Props.List[0].Name = 'E1');
    Check(v.Props.List[0].Value.Parser = ptDouble);
    Check(v.Props.List[1].Name = 'E2');
    Check(v.Props.List[1].Value.Parser = ptDouble);
  end;

  procedure TestGit(ro: TJsonParserOptions; wo: TTextWriterWriteObjectOptions);
  var
    i: PtrInt;
    U, y: RawUtf8;
    s: RawJson;
    git, git2: TTestCustomJsonGitHubs;
    item, value: PUtf8Char;
  begin
    if zendframeworkJson = '' then
      exit; // avoid GPF e.g. on Windows XP where https is broken
    TRttiJson.RegisterFromText(TypeInfo(TTestCustomJsonGitHub),
      __TTestCustomJsonGitHub, ro, wo);
    FillCharFast(git, SizeOf(git), 0);
    FillCharFast(git2, SizeOf(git2), 0);
    U := zendframeworkJson; // need unique string for procedure re-entrance
    check(IsValidJson(U));
    Check(DynArrayLoadJsonInPlace(
      git, UniqueRawUtf8(U), TypeInfo(TTestCustomJsonGitHubs)) <> nil);
    U := DynArraySaveJson(git, TypeInfo(TTestCustomJsonGitHubs));
    check(IsValidJson(U));
    if woHumanReadable in wo then
      FileFromString(U, WorkDir + 'zendframeworkSaved.json');
    Check(length(git) >= 30);
    Check(length(U) > 3000);
    if git[0].id = 8079771 then
    begin
      Check(git[0].name = 'Component_ZendAuthentication');
      Check(git[0].description = 'Authentication component from Zend Framework 2');
      Check(git[0].owner.login = 'zendframework');
      Check(git[0].owner.id = 296074);
    end;
    for i := 0 to high(git) do
      with git[i] do
      begin
        item := JsonArrayItem(Pointer(U), i);
        Check(item <> nil);
        value := JsonObjectItem(item, 'name');
        check(value <> nil);
        GetJsonItemAsRawJson(value, s);
        check(IsValidJson(s));
        check(TrimU(s) = '"' + name + '"');
        check(GetInteger(JsonObjectByPath(item, 'owner.id')) = owner.id);
        check(GetInteger(JsonObjectByPath(item, 'owner.i*')) = owner.id);
        check(JsonObjectByPath(item, 'owner.name') = nil);
        check(JsonObjectsByPath(item, 'toto') = '');
        check(JsonObjectsByPath(item, 'toto,titi') = '');
        check(JsonObjectsByPath(item, 'toto,name') = '{"name":"' + name + '"}');
        check(JsonObjectsByPath(item, 'toto,n*') = '{"name":"' + name + '"}');
        check(JsonObjectsByPath(item, 'fork,toto,owner.id,name') =
          FormatUtf8('{"fork":%,"owner.id":%,"name":"%"}',
            [BOOL_STR[fork], owner.id, name]));
        check(JsonObjectsByPath(item, 'owner.i*') =
          FormatUtf8('{"owner.id":%}', [owner.id]));
        check(JsonObjectsByPath(item, 'owner.*') =
          FormatUtf8('{"owner.login":"%","owner.id":%}',
            [owner.login, owner.id]));
        value := JsonObjectByPath(item, 'owner');
        GetJsonItemAsRawJson(value, s);
        check(IsValidJson(s));
        check(JsonReformat(s, jsonCompact) =
          FormatUtf8('{"login":"%","id":%}', [owner.login, owner.id]));
      end;
    y := JsonToYaml(U);
    Check(y <> '', 'JsonToYaml zend');
    CheckEqual(JsonReformat(U, jsonCompact), YamlToJson(y), 'YamlToJson zend');
    Check(DynArrayLoadJsonInPlace(
      git2, pointer(U), TypeInfo(TTestCustomJsonGitHubs)) <> nil);
    if Check(length(git) = Length(git2)) then
      for i := 0 to high(git) do
      begin
        Check(git[i].name = git2[i].name);
        Check(git[i].id = git2[i].id);
        Check(git[i].description = git2[i].description);
        Check(git[i].fork = git2[i].fork);
        Check(git[i].owner.login = git2[i].owner.login);
        Check(git[i].owner.id = git2[i].owner.id);
      end;
    Rtti.RegisterFromText(TypeInfo(TTestCustomJsonGitHub), '');
  end;

  procedure TestTrans;
  begin
    Check(IsValidJson(U));
    RecordZero(@Trans, TypeInfo(TTestCustomJson2));
    Check(length(Trans.Transactions) = 0);
    RecordLoadJsonInPlace(Trans, UniqueRawUtf8(U), TypeInfo(TTestCustomJson2));
    Check(length(Trans.Transactions) = 1);
    Check(Trans.Transactions[0].TRTYPE = 'INCOME');
    Check(Trans.Transactions[0].TRACID.TIDEL = 'false');
    Check(Trans.Transactions[0].TRRMK = 'Remark');
  end;

  procedure TestSimpleEnum;
  var
    x1, x2: TSimpleExample;
    j: RawUtf8;
    rec: TEnumJsonTest;
    doc: TDocVariantData;
    kind: PDocVariantData;
    ok: boolean;
  begin
    Rtti.RegisterType(TypeInfo(TSimpleEnum));
    Rtti.RegisterFromText(TypeInfo(TEnumJsonTest), 'Kind:TSimpleEnum Count:integer');
    rec.Kind := enTest2;
    rec.Count := 7;
    SaveJson(rec, TypeInfo(TEnumJsonTest), TEXTWRITEROPTIONS_MUSTACHE, j);
    CheckEqual(j, '{Kind:{"Test2":true},Count:7}', 'issue #1076');
    if Check(doc.InitJsonInPlace(pointer(j), JSON_FAST_FLOAT) <> nil) then
    begin
      CheckEqual(doc.Count, 2);
      if Check(doc.GetValueIndex('Count') >= 0) then
        CheckEqual(doc.I['Count'], 7);
      if Check(doc.GetDocVariantByPath('Kind', kind)) then
        Check(kind^.B['Test2']);
    end;
    Rtti.RegisterFromText(TypeInfo(TEnumJsonTest), '');
    x1 := TSimpleExample.Create;
    x2 := TSimpleExample.Create;
    try
      Check(ObjectEquals(x1, x2));
      x1.FullName := 'ABC';
      Check(not ObjectEquals(x1, x2));
      x1.EnumSet := [enTest2];
      x1.Enum := enTest2;
      Check(not ObjectEquals(x1, x2));
      j := ObjectToJson(x1, [woEnumSetsAsText]);
      CheckEqual(j, '{"FullName":"ABC","EnumSet":["enTest2"],"Enum":"enTest2"}');
      ok := false;
      JsonToObject(x2, pointer(j), ok);
      Check(ok);
      Check(x2.FullName = 'ABC', 'FullName');
      Check(x2.Enum = enTest2, 'Enum');
      Check(x2.EnumSet = [enTest2], 'EnumSet');
      Check(ObjectEquals(x1, x2));
      x2.EnumSet := [enTest, enTest2];
      Check(not ObjectEquals(x1, x2));
      ClearObject(x2);
      Check(not ObjectEquals(x1, x2));
      j := ObjectToJson(x1, []);
      CheckEqual(j, '{"FullName":"ABC","EnumSet":2,"Enum":1}');
      ok := false;
      JsonToObject(x2, pointer(j), ok);
      Check(ok);
      Check(ObjectEquals(x1, x2));
      TRttiJson.RegisterCustomEnumValues(TypeInfo(TSimpleEnum),
        TypeInfo(TEnumSet), @SIMPLEENUM2TXT);
      j := ObjectToJson(x1, []);
      Check(IsValidJson(j));
      CheckEqual(j, '{"FullName":"ABC","EnumSet":["d\\eux"],"Enum":"d\\eux"}');
      x1.Enum := enTest;
      x1.EnumSet := [enTest, enTest2];
      CheckEqual(ObjectToJson(x1, []),
        '{"FullName":"ABC","EnumSet":["un","d\\eux"],"Enum":"un"}');
      ClearObject(x2);
      CheckEqual(ObjectToJson(x2, []),
        '{"FullName":"","EnumSet":[],"Enum":"un"}');
      ok := false;
      JsonToObject(x2, pointer(j), ok);
      Check(ok);
      Check(x2.FullName = 'ABC', 'FullName');
      Check(x2.Enum = enTest2, 'Enum');
      Check(x2.EnumSet = [enTest2], 'EnumSet');
      Check(not ObjectEquals(x1, x2));
      TRttiJson.UnRegisterCustomSerializer(TypeInfo(TSimpleEnum));
      TRttiJson.UnRegisterCustomSerializer(TypeInfo(TEnumSet));
      CheckEqual(ObjectToJson(x1, []), '{"FullName":"ABC","EnumSet":3,"Enum":0}');
      CheckEqual(ObjectToJson(x2, []), '{"FullName":"ABC","EnumSet":2,"Enum":1}');
    finally
      x2.Free;
      x1.Free;
    end;
  end;

  function uct(const s: RawUtf8): TOrmFieldType;
  begin
    result := Utf8ContentNumberType(pointer(s));
  end;

var
  O, O2: TPersistentToJson;
  E: TSynBackgroundThreadProcessStep;
  EndOfObject: AnsiChar;
  Va, Vb: Variant;
  c: currency;

  procedure TestJSONSerialization;
  var
    ab0, ab1: TSubAB;
    cd0, cd1, cd2: TSubCD;
    agg, agg2: TAggregate;
    X, U, J, J2: RawUtf8;
    AA, AB: TRawUtf8DynArrayDynArray;
    i, a, v: PtrInt;
    mix1: TTestCustomJsonMixed;
    ps: TMySettings;
    GDtoObject, G2, G3: TDtoObject;
    GNest: TDtoObject3;
    owv: TObjectWithVariant;
    {$ifdef HASEXTRECORDRTTI}
    nav, nav2: TConsultaNav;
    nrtti, nrtti2: TNewRtti;
    book: TBookRecord;
    {$endif HASEXTRECORDRTTI}
  begin
    Finalize(JR);
    Finalize(JR2);
    Finalize(JA);
    Finalize(JA2);
    FillCharFast(JR, SizeOf(JR), 0);
    FillCharFast(JR2, SizeOf(JR2), 0);
    FillCharFast(JA, SizeOf(JA), 0);
    FillCharFast(JA2, SizeOf(JA2), 0);
    U := RecordSaveJson(JR, TypeInfo(TTestCustomJsonRecord));
    CheckEqual(U, '{"A":0,"B":0,"C":0,"D":"","E":{"E1":0,"E2":0},"F":null}');
    check(IsValidJson(U));
    X := JsonToXML(U, '');
    Check(X = '<A>0</A><B>0</B><C>0</C><D></D><E><E1>0</E1><E2>0</E2></E><F></F>');
    J := JsonToXML(U, '', XMLUTF8_NAMESPACE);
    CheckEqual(J, XMLUTF8_NAMESPACE + X + '</contents>');
    J := RecordSaveJson(JA, TypeInfo(TTestCustomJsonArray));
    CheckEqual(J, '{"A":0,"B":0,"C":0,"D":null,"E":[],"F":null}');
    check(IsValidJson(J));
    X := JsonToXML(J, '');
    CheckEqual(X, '<A>0</A><B>0</B><C>0</C><D></D><F></F>');
    JR2.A := 10;
    JR2.D := '**';
    JR2.F := 1;
    JR := JR2;
    RecordLoadJsonInPlace(JR2, pointer(U), TypeInfo(TTestCustomJsonRecord));
    Check(JR2.A = 0);
    Check(JR2.D = '');
    Check(JR2.F = 0);
    U := RecordSaveJson(JR2, TypeInfo(TTestCustomJsonRecord));
    CheckEqual(U, '{"A":0,"B":0,"C":0,"D":"","E":{"E1":0,"E2":0},"F":null}');
    check(IsValidJson(U));
    U := RecordSaveJson(JR, TypeInfo(TTestCustomJsonRecord));
    CheckEqual(U, '{"A":10,"B":0,"C":0,"D":"**","E":{"E1":0,"E2":0},"F":"1899-12-31"}');
    check(IsValidJson(U));
    JA2.A := 10;
    JA2.D := '**';
    SetLength(JA2.E, 2);
    JA2.F := 1;
    RecordLoadJsonInPlace(JA2, pointer(J), TypeInfo(TTestCustomJsonArray));
    Check(JA2.A = 0);
    Check(JA2.D = '');
    check(Length(JA2.E) = 0);
    Check(JA2.F = 0);
    J := RecordSaveJson(JA2, TypeInfo(TTestCustomJsonArray));
    CheckEqual(J, '{"A":0,"B":0,"C":0,"D":null,"E":[],"F":null}');
    check(IsValidJson(J));
    JA2.A := 100;
    JA2.F := 1;
    J := RecordSaveJson(JA2, TypeInfo(TTestCustomJsonArray));
    CheckEqual(J, '{"A":100,"B":0,"C":0,"D":null,"E":[],"F":"1899-12-31"}');
    check(IsValidJson(J));
    SetLength(JA2.E, 2);
    JA2.E[0].E1 := 1;
    JA2.E[0].E2 := '2';
    JA2.E[1].E1 := 3;
    JA2.E[1].E2 := '4';
    J := RecordSaveJson(JA2, TypeInfo(TTestCustomJsonArray));
    CheckEqual(J,
      '{"A":100,"B":0,"C":0,"D":null,"E":[{"E1":1,"E2":"2"},{"E1":3,"E2":"4"}],"F":"1899-12-31"}');
    check(IsValidJson(J));
    X := JsonToXML(J, '');
    CheckEqual(X,
      '<A>100</A><B>0</B><C>0</C><D></D><E><E1>1</E1><E2>2</E2></E><E><E1>3</E1><E2>4</E2></E><F>1899-12-31</F>');
    RecordLoadJsonInPlace(JA, pointer(J), TypeInfo(TTestCustomJsonArray));
    Check(RecordSave(JA, TypeInfo(TTestCustomJsonArray)) =
          RecordSave(JA2, TypeInfo(TTestCustomJsonArray)));
    J := '{"A":0,"B":0,"C":0,"D":null,"E":[{"E1":2,"E2":"3"}],"F":""}';
    check(IsValidJson(J));
    RecordLoadJsonInPlace(JA, UniqueRawUtf8(J), TypeInfo(TTestCustomJsonArray));
    U := RecordSaveJson(JA, TypeInfo(TTestCustomJsonArray));
    Check(length(JA.E) = 1);
    CheckEqual(U, '{"A":0,"B":0,"C":0,"D":null,"E":[{"E1":2,"E2":"3"}],"F":null}');
    check(IsValidJson(U));
    X := JsonToXML(U, '');
    Check(X = '<A>0</A><B>0</B><C>0</C><D></D><E><E1>2</E1><E2>3</E2></E><F></F>');
    X := JsonToXML('[1,2,"three"]');
    CheckEqual(X,
      '<?xml version="1.0" encoding="UTF-8"?>'#13#10'<0>1</0><1>2</1><2>three</2>');

    SetLength(AA, 100);
    for i := 0 to high(AA) do
    begin
      SetLength(AA[i], Random32(100));
      for a := 0 to high(AA[i]) do
      begin
        UInt32ToUtf8(i + a, AA[i, a]);
        check(IsValidJson(AA[i, a]));
        check(IsValidJson('    ' + AA[i, a]));
        check(IsValidJson(AA[i, a] + '  '));
        Prepend(RawByteString(AA[i, a]), 'a'); // ["a0","a1",..]
        check(not IsValidJson(AA[i, a]));
      end;
      if AA[i] <> nil then
        Make(['192.168.0.', i, '/24'], AA[i, Random32(length(AA[i]))]);
    end;
    binary := DynArraySave(AA, TypeInfo(TRawUtf8DynArrayDynArray));
    Check(DynArrayLoad(AB, pointer(binary), TypeInfo(TRawUtf8DynArrayDynArray),
      nil, PAnsiChar(binary) + length(binary)) <> nil);
    Check(length(AA) = length(AB));
    for i := 0 to high(AA) do
    begin
      Check(length(AA[i]) = length(AB[i]));
      for a := 0 to high(AA[i]) do
        Check(AA[i, a] = AB[i, a]);
    end;
    J := DynArraySaveJson(AA, TypeInfo(TRawUtf8DynArrayDynArray));
    {$ifdef HASCODEPAGE}
    CheckEqual(GetCodePage(J), CP_UTF8);
    {$endif HASCODEPAGE}
    check(IsValidJson(J));
    J2 := StringReplaceAll(J, '"', '');
    Finalize(AB);
    Check(DynArrayLoadJsonInPlace(AB, pointer(J),
      TypeInfo(TRawUtf8DynArrayDynArray)) <> nil, '["a0","a1",..]');
    Check(length(AA) = length(AB));
    for i := 0 to high(AA) do
    begin
      Check(length(AA[i]) = length(AB[i]));
      for a := 0 to high(AA[i]) do
        Check(AA[i, a] = AB[i, a]);
    end;
    Finalize(AB);
    Check(DynArrayLoadJsonInPlace(AB, pointer(J2),
      TypeInfo(TRawUtf8DynArrayDynArray)) <> nil, 'extended [a0,a1,..] format');
    Check(length(AA) = length(AB));
    for i := 0 to high(AA) do
    begin
      Check(length(AA[i]) = length(AB[i]));
      for a := 0 to high(AA[i]) do
        Check(AA[i, a] = AB[i, a]);
    end;

    ab0.a := 'AB0';
    ab0.b := 0;
    ab1.a := 'AB1';
    ab1.b := 1;
    cd0.c := 0;
    cd0.d := 'CD0';
    cd1.c := 1;
    cd1.d := 'CD1';
    cd2.c := 2;
    cd2.d := 'CD2';
    SetLength(agg.abArr, 2);
    agg.abArr[0] := ab0;
    agg.abArr[1] := ab1;
    SetLength(agg.cdArr, 3);
    agg.cdArr[0] := cd0;
    agg.cdArr[1] := cd1;
    agg.cdArr[2] := cd2;
    U :=  '{"abArr":[{"a":"AB0","b":0},{"a":"AB1","b":1}],' +
           '"cdArr":[{"c":0,"d":"CD0"},{"c":1,"d":"CD1"},{"c":2,"d":"CD2"}]}';
    CheckHash(U, $E3AC9C44);
    check(IsValidJson(U));
    check(IsValidJson(U, {strict=}true), 'strict1');
    J := RecordSaveJson(agg, TypeInfo(TAggregate));
    CheckEqual(J, U);
    for i := 1 to length(U) - 1 do
      Check(not RecordLoadJson(agg2, copy(U, 1, i), TypeInfo(TAggregate)),
        'truncated');
    Finalize(agg2);
    Check(RecordLoadJsonInPlace(agg2, UniqueRawUtf8(U), TypeInfo(TAggregate)) <> nil);
    J := RecordSaveJson(agg2, TypeInfo(TAggregate));
    CheckHash(J, $E3AC9C44);
    check(IsValidJson(J));
    Finalize(agg2);
    U := '{abArr: [{a:AB0,b:0},{a:AB1,b:1}],' +
          'cdArr: [{c:0,d:CD0},{c:1,d:CD1},{c:2,d:CD2}]}';
    check(IsValidJson(U), 'relaxed JSON');
    check(not IsValidJson(U, {strict=}true), 'strict2');
    Check(RecordLoadJson(agg2, U, TypeInfo(TAggregate)));
    CheckEqual(RecordSaveJson(agg2, TypeInfo(TAggregate)), J);
    Finalize(agg2);
    U := '{abArr: [{a:AB0,b:0,},{a:AB1,b:1,},],' +
          'cdArr: [{c:0,d:CD0,},{c:1,d:CD1,},{c:2,d:CD2,},],}';
    check(IsValidJson(U), 'json5 comma valid');
    check(not IsValidJson(U, {strict=}true), 'strict3');
    Check(not RecordLoadJson(agg2, U, TypeInfo(TAggregate)), 'no json5 comma');
    U := RemoveCommentsFromJson(U);
    Check(RecordLoadJson(agg2, U, TypeInfo(TAggregate)), 'json5 removecomments');
    CheckEqual(RecordSaveJson(agg2, TypeInfo(TAggregate)), J);
    Finalize(agg2); 
    U := '{abArr = [ { a = AB0, b = 0 }, { a = AB1, b = 1 }],' +
      'cdArr = [ { c = 0, d = CD0 },  { c = 1, d = CD1 }, { c = 2, d = CD2 }]}';
    check(IsValidJson(U), '= relaxed JSON');
    check(not IsValidJson(U, {strict=}true), 'strict4');
    Check(RecordLoadJson(agg2, U, TypeInfo(TAggregate)), 'relaxed =');
    CheckEqual(RecordSaveJson(agg2, TypeInfo(TAggregate)), J);
    Finalize(agg);
    CheckEqual(length(agg.abArr), 0);
    Check(not DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 0);
    U := 'a'#13#10'0'#13#10'1'#13#10;
    Check(DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 2);
    CheckEqual(agg.abArr[0].a, '0');
    CheckEqual(agg.abArr[0].b, 0);
    CheckEqual(agg.abArr[1].a, '1');
    CheckEqual(agg.abArr[1].b, 0);
    Finalize(agg);
    CheckEqual(length(agg.abArr), 0);
    U := 'a,b'#13#10'"0,1",2'#13#10'"1",3'#13#10;
    Check(DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 2);
    CheckEqual(agg.abArr[0].a, '0,1');
    CheckEqual(agg.abArr[0].b, 2);
    CheckEqual(agg.abArr[1].a, '1');
    CheckEqual(agg.abArr[1].b, 3);
    U := 'c,b,a'#13#10'5,1,"2,3"'#13#10'6,7,3'#13#10;
    Check(DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 2);
    CheckEqual(agg.abArr[0].a, '2,3');
    CheckEqual(agg.abArr[0].b, 1);
    CheckEqual(agg.abArr[1].a, '3');
    CheckEqual(agg.abArr[1].b, 7);
    Finalize(agg);
    U := 'c;b;a'#13#10'5;1;"2;3"'#13#10'6;7;3'#13#10;
    Check(DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs), nil, ';'));
    CheckEqual(length(agg.abArr), 2);
    CheckEqual(agg.abArr[0].a, '2;3');
    CheckEqual(agg.abArr[0].b, 1);
    CheckEqual(agg.abArr[1].a, '3');
    CheckEqual(agg.abArr[1].b, 7);
    Finalize(agg);
    CheckEqual(length(agg.abArr), 0);
    U := 'b'#13#10'1'#13#10'2'#13#10#13#10;
    Check(DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 2);
    CheckEqual(agg.abArr[0].a, '');
    CheckEqual(agg.abArr[0].b, 1);
    CheckEqual(agg.abArr[1].a, '');
    CheckEqual(agg.abArr[1].b, 2);
    U := 'a'#13#10#13#10;
    Check(DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 0);
    U := 'c'#13#10'0'#13#10'1'#13#10;
    Check(not DynArrayLoadCsv(agg.abArr, U, TypeInfo(TSubABs)));
    CheckEqual(length(agg.abArr), 0);

    Finalize(JAS);
    FillCharFast(JAS, SizeOf(JAS), 0);
    U := RecordSaveJson(JAS, TypeInfo(TTestCustomJsonArraySimple));
    CheckEqual(U, '{"A":0,"B":0,"C":[],"D":"","E":[],"H":""}');
    check(IsValidJson(U));
    check(IsValidJson(U, {strict=}true), 'strictA');
    U := '{"a":1,"b":2,"c":["C9A646D3-9C61-4CB7-BFCD-EE2522C8F633",' +
      '"3F2504E0-4F89-11D3-9A0C-0305E82C3301"],"d":"4","e":[{"f":"f","g":["g1","g2"]}],"h":"h"}';
    J := U;
    Check(RecordLoadJsonInPlace(JAS, UniqueRawUtf8(U), TypeInfo(TTestCustomJsonArraySimple)) <> nil);
    Check(JAS.A = 1);
    Check(JAS.B = 2);
    Check(length(JAS.C) = 2);
    Check(GuidToRawUtf8(JAS.C[0]) = '{C9A646D3-9C61-4CB7-BFCD-EE2522C8F633}');
    Check(GuidToRawUtf8(JAS.C[1]) = '{3F2504E0-4F89-11D3-9A0C-0305E82C3301}');
    Check(JAS.D = '4');
    Check(length(JAS.E) = 1);
    Check(JAS.E[0].F = 'f');
    Check(Length(JAS.E[0].G) = 2);
    Check(JAS.E[0].G[0] = 'g1');
    Check(JAS.E[0].G[1] = 'g2');
    Check(JAS.H = 'h');
    U := RecordSaveJson(JAS, TypeInfo(TTestCustomJsonArraySimple));
    Check(SameTextU(J, U));
    check(IsValidJson(U));

    Finalize(JAV);
    FillCharFast(JAV, SizeOf(JAV), 0);
    U := RecordSaveJson(JAV, TypeInfo(TTestCustomJsonArrayVariant));
    CheckEqual(U, '{"A":0,"B":0,"C":[],"D":""}');
    check(IsValidJson(U));
    assert(DocVariantType <> nil);
    U := '{"a":1,"b":2,"c":["one",2,2.5,{four:[1,2,3,4]}],"d":"4"}';
    check(IsValidJson(U));
    RecordLoadJsonInPlace(JAV, UniqueRawUtf8(U), TypeInfo(TTestCustomJsonArrayVariant));
    Check(JAV.A = 1);
    Check(JAV.B = 2);
    if Check(length(JAV.C) = 4) then
    begin
      Check(JAV.C[0] = 'one');
      Check(JAV.C[1] = 2);
      CheckSame(JAV.C[2], 2.5);
      Check(JAV.C[3]._Kind = ord(dvObject));
      n := JAV.C[3]._Count;
      CheckEqual(n, 1, 'JAV.C[3]._Count');
      {$ifndef POSIXDELPHI}
      vv := JAV.C[3].Name(0);
      Check(vv = 'four');
      {$endif POSIXDELPHI}
      U := VariantSaveJson(JAV.C[3].four);
      {$ifdef HASCODEPAGE}
      CheckEqual(GetCodePage(U), CP_UTF8);
      {$endif HASCODEPAGE}
      CheckEqual(U, '[1,2,3,4]');
      with DocVariantData(JAV.C[3])^ do
      begin
        Check(Kind = dvObject);
        Check(IsObject);
        Check(not IsArray);
        Check(Count = 1);
        Check(Names[0] = 'four');
        Check(Values[0]._Kind = ord(dvArray));
        Check(Values[0]._Count = 4);
        with DocVariantData(Values[0])^ do
        begin
          Check(Kind = dvArray);
          Check(IsArray);
          Check(Count = 4);
          for v := 0 to Count - 1 do
            Check(Values[v] = v + 1);
        end;
      end;
    end;
    Check(JAV.D = '4');

    GDtoObject := TDtoObject.Create;
    G2 := TDtoObject.Create;
    Check(IsObjectDefaultOrVoid(GDtoObject));
    Check(IsObjectDefaultOrVoid(G2));
    Check(ObjectEquals(G2, GDtoObject));
    J := ObjectToJson(GDtoObject);
    CheckEqual(J, '{"NestedObject":{"FieldString":"","FieldInteger":0,' +
      '"FieldVariant":null},"SomeField":""}');
    Check(ObjectLoadJson(G2, J), 'void obj');
    Check(ObjectEquals(G2, GDtoObject));
    U := '{"SomeField":"Test"}';
    Check(ObjectLoadJson(GDtoObject, U, nil, []), 'nestedvariant1');
    Check(not ObjectEquals(G2, GDtoObject));
    Check(not IsObjectDefaultOrVoid(GDtoObject));
    Check(IsObjectDefaultOrVoid(G2));
    RawUtf8ToVariant('Test', va);
    Check(SetValueObject(G2, 'SomeField', va));
    Check(not SetValueObject(G2, 'SomeNonExistingField', va));
    Check(ObjectEquals(G2, GDtoObject));
    Check(not IsObjectDefaultOrVoid(G2));
    J := ObjectToJson(GDtoObject, []);
    CheckEqual(J, '{"NestedObject":{"FieldString":"","FieldInteger":0,' +
      '"FieldVariant":null},"SomeField":"Test"}');
    J := ObjectToJson(GDtoObject, [woDontStoreVoid]);
    CheckEqual(J, U);
    U := '{"NestedObject":{"FieldVariant":{"a":1,"b":2}},"SomeField":"Test"}';
    Check(ObjectLoadJson(GDtoObject, U, nil, [jpoHandleCustomVariants]),
      'nestedvariant2');
    J := ObjectToJson(GDtoObject, [woDontStoreVoid]);
    CheckEqual(J, U);
    Check(G2.NestedObject.FieldInteger = 0);
    Check(GetValueObject(G2, 'nestedobject.fieldinteger', vv));
    Check(vv = 0);
    Check(SetValueObject(G2, 'nestedobject.fieldinteger', 10));
    Check(G2.NestedObject.FieldInteger = 10);
    Check(GetValueObject(G2, 'nestedobject.fieldinteger', vv));
    Check(vv = 10);
    Check(not GetValueObject(G2, 'nestedobject.wrongfield', vv));

    ClearObject(G2);
    U := ObjectToIni(G2);
    CheckEqual(U, '[Main]'#10'SomeField='#10#10'[NestedObject]'#10 +
      'FieldString='#10'FieldInteger=0'#10'FieldVariant=null'#10#10);
    CheckHash(U, $79F2E094);
    Check(not IniToObject('[main2]'#10'somefield=toto', G2));
    CheckEqual(G2.SomeField, '');
    CheckEqual(G2.NestedObject.FieldInteger, 0);
    Check(IniToObject('[main]'#10'somefield=toto', G2));
    CheckEqual(G2.SomeField, 'toto');
    CheckEqual(G2.NestedObject.FieldInteger, 0);
    Check(IniToObject('[main]'#10'somefield = titi '#10'[nestedobject]'#10' fieldinteger = 7', G2));
    CheckEqual(G2.SomeField, 'titi');
    CheckEqual(G2.NestedObject.FieldInteger, 7);
    Check(IniToObject('[main]'#13#10'[nestedobject]'#13#10'fieldstring=c:\abc'#13, G2));
    CheckEqual(G2.SomeField, 'titi');
    CheckEqual(G2.NestedObject.FieldInteger, 7);
    CheckEqual(G2.NestedObject.FieldString, 'c:\abc');
    U := ObjectToIni(G2);
    CheckEqual(U, '[Main]'#10'SomeField=titi'#10#10'[NestedObject]'#10 +
      'FieldString=c:\abc'#10'FieldInteger=7'#10'FieldVariant=null'#10#10);
    G2.NestedObject.FieldString := 'line1'#13#10'line2'#10'line3'#13#10#10#10;
    U := ObjectToIni(G2);
    CheckEqual(U, '[Main]'#10'SomeField=titi'#10#10'[NestedObject]'#10 +
      'FieldInteger=7'#10'FieldVariant=null'#10#10 +
      '[NestedObject.FieldString]'#10'line1'#10'line2'#10'line3'#10#10);
    CheckHash(U, $B16E54F1);
    ClearObject(G2);
    Check(IsObjectDefaultOrVoid(G2));
    CheckHash(ObjectToIni(G2), $79F2E094);
    CheckEqual(G2.SomeField, '');
    CheckEqual(G2.NestedObject.FieldInteger, 0);
    CheckEqual(G2.NestedObject.FieldString, '');
    Check(IniToObject(U, G2));
    Check(not IsObjectDefaultOrVoid(G2));
    CheckEqual(G2.SomeField, 'titi');
    CheckEqual(G2.NestedObject.FieldInteger, 7);
    CheckEqual(G2.NestedObject.FieldString, 'line1'#10'line2'#10'line3'#10#10);
    CheckHash(ObjectToIni(G2), $B16E54F1);
    GNest := TDtoObject3.Create;
    U := ObjectToIni(GNest);
    CheckEqual(U, '[Main]'#10'SomeField='#10#10'[NestedObject]'#10 +
      'FieldString='#10'FieldInteger=0'#10'FieldVariant=null'#10#10 +
      '[NestedObject2]'#10 +
      'FieldString='#10'FieldInteger=0'#10'FieldVariant=null'#10#10 +
      '[NestedObject2.NestedObject]'#10 +
      'FieldString='#10'FieldInteger=0'#10'FieldVariant=null'#10#10);
    CheckHash(U, $9AFB5BD6);
    GNest.SomeField := 'toto';
    GNest.NestedObject2.FieldString := 'nested1';
    GNest.NestedObject2.NestedObject.FieldString := 'nested2';
    U := ObjectToIni(GNest);
    CheckHash(U, $68286617);
    Check(not IsObjectDefaultOrVoid(GNest));
    ClearObject(GNest);
    Check(IsObjectDefaultOrVoid(GNest));
    CheckHash(ObjectToIni(GNest), $9AFB5BD6);
    Check(IniToObject(U, GNest));
    CheckEqual(GNest.SomeField, 'toto');
    CheckEqual(GNest.NestedObject2.FieldString, 'nested1');
    CheckEqual(GNest.NestedObject2.NestedObject.FieldString, 'nested2');
    U := ObjectToJson(GNest);
    Check(ObjectLoadJson(GNest, U));
    for i := 1 to length(U) - 1 do
      Check(not ObjectLoadJson(GNest, copy(U, 1, i)), 'truncated');
    GNest.Free;
    G3 := TDtoObject2.Create;
    U := ObjectToIni(G3);
    CheckHash(U, $CDC5999F);
    TDtoObject2(G3).fLevel := sllTrace;
    U := ObjectToIni(G3);
    CheckHash(U, $2D2D5D9A);
    G3.Free;
    ClearObject(G2);
    ClearObject(GDtoObject);
    Check(IsObjectDefaultOrVoid(GDtoObject));
    Check(IsObjectDefaultOrVoid(G2));
    Check(ObjectEquals(G2, GDtoObject));
    U := ObjectToIni(G2);
    CheckHash(U, $79F2E094);
    U := '[Main]'#10'[NestedObject]'#10'FIeldVariant : [ 1, 2, 3 ]';
    Check(IniToObject(U, G2));
    CheckEqual(VariantSaveJson(G2.NestedObject.FieldVariant), '[1,2,3]');
    U := '[Main]'#10'[NestedObject]'#10'FIeldVariant : [ 1,2, '#10'3]'#10'[dummy]'#10;
    Check(not IniToObject(U, G2));
    CheckEqual(VariantSaveJson(G2.NestedObject.FieldVariant), 'null');
    Check(IniToObject(U, G2, 'Main', nil, 0, [ifClassSection, ifMultiLineJsonArray]));
    CheckEqual(VariantSaveJson(G2.NestedObject.FieldVariant), '[1,2,3]');
    G2.Free;
    GDtoObject.Free;
    t := TPropTest.Create;
    try
      CheckEqual(t.prop1, '');
      CheckEqual(t.prop2, '');
      Check(t.simple = nil);
      u := '[global]'#13#10'prop1=test'#13#10#13#10 +
           '[other]'#13#10'prop2=other'#13#10;
      Check(t.LoadFromText(u, 'Global')); // should fallback and try INI format
      CheckEqual(t.prop1, 'test');
      CheckEqual(t.prop2, '');
      Check(t.simple = nil);
      ClearObject(t);
      CheckEqual(t.prop1, '');
      CheckEqual(t.prop2, '');
      Check(t.simple = nil);
      Append(u, '[simple 1]'#13#10'FullName = fn1'#13#10 +
                '[simples]'#13#10'FullName=fn'#13#10 + // ignored
                '[simple.two]'#13#10'FullName = fn 2'#13#10);
      Check(t.LoadFromText(u, 'Global'));
      CheckEqual(t.prop1, 'test');
      CheckEqual(t.prop2, '');
      if CheckEqual(length(t.simple), 2, 't.simple') then
      begin
        Check(t.simple[0].FullName = 'fn1');
        Check(t.simple[1].FullName = 'fn 2');
      end;
    finally
      t.Free;
    end;
    u := '[MemCache]'#13#10 +
         'MaxSizeKB = 2'#13#10 +
         'TimeoutSec = 300'#13#10 +
         #13#10 +
         '[DiskCache]'#13#10 +
         'Path = /home/proxycache'#13#10 +
         #13#10 +
         '[Url-Debian]'#13#10 +
         'Methods = get,head'#13#10 +
         'Source = http://ftp.debian.org'#13#10 +
         'HttpHeadCacheSec = 61'#13#10 +
         'HttpKeepAlive = 31'#13#10 +
         'HttpDirectGetKB = 17'#13#10 +
         'MemCache.ForceCsv = csv'#13#10 +
         #13#10 +
         '[Url-Ubuntu]'#13#10 +
         'Methods = get, post, "head" '#13#10 +
         'Source = http://ftp.ubuntu.org'#13#10 +
         'HttpHeadCacheSec = 160'#13#10 +
         'HttpKeepAlive = 130'#13#10 +
         'HttpDirectGetKB = 161'#13#10 +
         #13#10 +
         '[UrlIgnored]'#13#10 +
         'Methods = post'#13#10 +
         'Source = http://neverused.org'#13#10 +
         #13#10 +
         '[Lines]'#13#10 +
         ''#13#10 +
         'one=1'#13#10 +
         ''#13#10 +
         'two=2'#13#10 +
         #13#10 +
         '[Server]'#13#10 +
         'Port = 809'#13#10 +
         'ThreadCount = 7'#13#10;
    for i := 1 to 7 do
    begin
      ps := TMySettings.Create;
      try
        CheckEqual(ps.Server.Port, '8098');
        Check(ps.Server.Log.DestMainFile = 'access.log');
        Check(ps.Server.Log.DestErrorFile = 'error.log');
        CheckEqual(ps.Server.Log.DefaultRotateFiles, 9);
        CheckEqual(ps.MemCache.MaxSizeKB, 4);
        Check(ps.DiskCache.Path = Executable.ProgramFilePath + 'proxycache');
        CheckEqual(length(ps.Url), 0);
        CheckEqual(length(ps.Lines), 0);
        case i of
          1:
            j := u +
              #13#10 +
              '[Server.Log]'#13#10 +
              'DestMainFile = access1.log'#13#10 +
              'DestErrorFile = error1.log'#13#10 +
              'DefaultRotate = After10MB'#13#10 +
              'DefaultRotateFiles = 5'#13#10 +
              #13#10;
          2:
            j := u +
              'Log.DestMainFile = access1.log'#13#10 +
              'Log.DestErrorFile = error1.log'#13#10 +
              'Log.DefaultRotate = After10MB'#13#10 +
              'Log.DefaultRotateFiles = 5';
        //else writeln(i,'='#10,j);
        end;
        if i >= 5 then
          Check(IniToObject(j, ps, 'Main')) // we need [Main] for URL=[...]
        else
          Check(IniToObject(j, ps, ''));
        CheckEqual(ps.Server.Port, '809');
        CheckEqual(ps.Server.ThreadCount, 7);
        Check(ps.Server.Log.DestMainFile = 'access1.log');
        Check(ps.Server.Log.DestErrorFile = 'error1.log');
        CheckEqual(ps.Server.Log.DefaultRotateFiles, 5);
        CheckEqual(ps.MemCache.MaxSizeKB, 2);
        CheckEqual(ps.MemCache.TimeoutSec, 300);
        Check(ps.DiskCache.Path = '/home/proxycache');
        CheckEqual(length(ps.Lines), 2);
        CheckEqual(RawUtf8ArrayToCsv(ps.Lines), 'one=1,two=2');
        if CheckEqual(length(ps.Url), 2) then
        begin
          Check(ps.Url[0].Methods = [urmGet, urmHead]);
          CheckEqual(ps.Url[0].Source, 'http://ftp.debian.org');
          CheckEqual(ps.Url[0].HttpHeadCacheSec, 61);
          CheckEqual(ps.Url[0].HttpKeepAlive, 31);
          CheckEqual(ps.Url[0].HttpDirectGetKB, 17);
          CheckEqual(ps.Url[0].MemCache.ForceCsv, 'csv');
          Check(ps.Url[1].Methods = [urmGet, urmHead, urmPost]);
          CheckEqual(ps.Url[1].Source, 'http://ftp.ubuntu.org');
          CheckEqual(ps.Url[1].HttpHeadCacheSec, 160);
          CheckEqual(ps.Url[1].HttpKeepAlive, 130);
          CheckEqual(ps.Url[1].HttpDirectGetKB, 161);
          CheckEqual(ps.Url[1].MemCache.ForceCsv, '');
        end;
        case i of // validate all possible combination of INI generation
          2:
            j := ObjectToIni(ps, '');
          3:
            j := ObjectToIni(ps, '', [], 0,
              [ifClassValue, ifArraySection, ifMultiLineSections]);
          4:
            j := ObjectToIni(ps, 'Main', [], 0,
              [ifClassSection, ifMultiLineSections]);
          5:
            j := ObjectToIni(ps, 'Main', [], 0,
              [ifClassValue, ifMultiLineSections]);
          6:
            j := ObjectToIni(ps); // [Main] with default [Url#0] [Url#1]
        end;
      finally
        ps.Free;
      end;
    end;

    owv := TObjectWithVariant.Create;
    J := ObjectToJson(owv);
    CheckEqual(J, '{"Value":null}');
    owv.Value := 10;
    J := ObjectToJson(owv);
    CheckEqual(J, '{"Value":10}');
    owv.Value := '{"a":10}';
    J := ObjectToJson(owv);
    CheckEqual(J, '{"Value":"{\"a\":10}"}');
    owv.Value := _JsonFast('{"a":10}');
    J := ObjectToJson(owv);
    CheckEqual(J, '{"Value":{"a":10}}');
    ClearObject(owv);
    J := ObjectToJson(owv);
    CheckEqual(J, '{"Value":null}');
    J := '{ "RowID": 1, "Value": {"SegmentID": "1976-113", "From":"LEXINGTON ' +
      'AV/72 ST","To":"LEXINGTON AV/57 ST"} }';
    Check(ObjectLoadJson(owv, J, nil, JSONPARSER_TOLERANTOPTIONS));
    CheckEqual(_safe(owv.value)^.Count, 3);
    CheckEqual(_safe(owv.value)^.ToJson, '{"SegmentID":"1976-113","From":' +
      '"LEXINGTON AV/72 ST","To":"LEXINGTON AV/57 ST"}');
    owv.Free;

    Finalize(Cache);
    FillCharFast(Cache, SizeOf(Cache), 0);
    U := RecordSaveJson(Cache, TypeInfo(TEntry));
    CheckEqual(U, '{"ID":0,"Timestamp512":0,"Tag":0,"Json":""}');
    check(IsValidJson(U));
    Cache.ID := 10;
    Cache.Timestamp512 := 200;
    Cache.Json := 'test';
    Cache.Tag := 12;
    U := RecordSaveJson(Cache, TypeInfo(TEntry));
    {$ifdef HASCODEPAGE}
    CheckEqual(GetCodePage(U), CP_UTF8);
    {$endif HASCODEPAGE}
    CheckEqual(U, '{"ID":10,"Timestamp512":200,"Tag":12,"Json":"test"}');
    check(IsValidJson(U));
    U := '{"ID":210,"Timestamp512":2200,"Json":"test2"}';
    check(IsValidJson(U));
    RecordLoadJsonInPlace(Cache, UniqueRawUtf8(U), TypeInfo(TEntry));
    Check(Cache.ID = 210);
    Check(Cache.Timestamp512 = 2200);
    Check(Cache.Json = 'test2');
    Check(Cache.Tag = 12);
    U := '{ID:220,Json:"test3",Timestamp512:2300}';
    check(IsValidJson(U));
    RecordLoadJsonInPlace(Cache, UniqueRawUtf8(U), TypeInfo(TEntry));
    Check(Cache.ID = 220);
    Check(Cache.Timestamp512 = 2300);
    Check(Cache.Json = 'test3');
    Check(Cache.Tag = 12);

    mix1.price := 10;
    CheckEqual(mix1.status, '');
    Check(VarIsEmpty(mix1.results));
    CheckEqual(RecordSaveJson(mix1, TypeInfo(TTestCustomJsonMixed)),
      '{"status":"","results":null,"price":10}');
    Check(RecordLoadJson(mix1, '{status:"toto",results:1}',
      TypeInfo(TTestCustomJsonMixed)));
    CheckEqual(mix1.status, 'toto');
    Check(mix1.results = 1);
    CheckSame(mix1.price, 10);
    Finalize(mix1);
    CheckEqual(mix1.status, '');
    Check(VarIsEmpty(mix1.results));
    CheckEqual(RecordSaveJson(mix1, TypeInfo(TTestCustomJsonMixed)),
      '{"status":"","results":null,"price":10}');
    Check(RecordLoadJson(mix1, '{status:"toto",results:{a:10,b:[{c:"cee"}]}}',
      TypeInfo(TTestCustomJsonMixed)));
    CheckEqual(mix1.status, 'toto');
    CheckSame(mix1.price, 10);
    CheckEqual(RecordSaveJson(mix1, TypeInfo(TTestCustomJsonMixed)),
      '{"status":"toto","results":{"a":10,"b":[{"c":"cee"}]},"price":10}');
    Check(RecordLoadJson(mix1, '{status:"titi",price:3,results:[1]}',
      TypeInfo(TTestCustomJsonMixed)));
    CheckEqual(mix1.status, 'titi');
    CheckSame(mix1.price, 3);
    CheckEqual(RecordSaveJson(mix1, TypeInfo(TTestCustomJsonMixed)),
      '{"status":"titi","results":[1],"price":3}');

    {$ifdef HASEXTRECORDRTTI}
    FillCharFast(nav, SizeOf(nav), 0);
    FillCharFast(nav2, SizeOf(nav2), 1);
    Check(not CompareMem(@nav, @nav2, SizeOf(nav)));
    Check(nav2.MaxRows <> 0);
    check(nav2.EOF);
    U := RecordSaveJson(nav, TypeInfo(TConsultaNav));
    J := RecordSaveJson(nav2, TypeInfo(TConsultaNav));
    Check(U <> J);
    RecordLoadJsonInPlace(nav2, UniqueRawUtf8(U), TypeInfo(TConsultaNav));
    Check(nav2.MaxRows = 0);
    check(not nav2.EOF);
    J := RecordSaveJson(nav2, TypeInfo(TConsultaNav));
    CheckEqual(J, RecordSaveJson(nav, TypeInfo(TConsultaNav)));
    Check(CompareMem(@nav, @nav2, SizeOf(nav)));
    Finalize(nrtti);
    FillCharFast(nrtti, SizeOf(nrtti), 0);
    U := RecordSaveJson(nrtti, TypeInfo(TNewRtti));
    CheckEqual(U,
      '{"Number":0,"StaticArray":[{"Name":"","Single":0,"Double":0},' +
      '{"Name":"","Single":0,"Double":0}],"Int":[0,0,0,0,0]}');
    Finalize(nrtti2);
    FillCharFast(nrtti2, SizeOf(nrtti2), 0);
    Check(RecordLoadJsonInPlace(nrtti2, pointer(U), TypeInfo(TNewRtti)) <> nil);
    J := RecordSaveJson(nrtti2, TypeInfo(TNewRtti));
    CheckEqual(GetCodePage(J), CP_UTF8);
    CheckEqual(J, RecordSaveJson(nrtti, TypeInfo(TNewRtti)));
    nrtti.Number := 1;
    nrtti.StaticArray[1].Name := 'one';
    nrtti.StaticArray[1].Single := 1.5;
    nrtti.StaticArray[1].Double := 1.7;
    nrtti.StaticArray[2].Name := 'two';
    nrtti.StaticArray[2].Single := 2.5;
    nrtti.StaticArray[2].Double := 2.7;
    nrtti.Int[1] := 1;
    nrtti.Int[2] := 2;
    nrtti.Int[3] := 3;
    nrtti.Int[4] := 4;
    nrtti.Int[5] := 5;
    U := RecordSaveJson(nrtti, TypeInfo(TNewRtti));
    CheckEqual(U,
      '{"Number":1,"StaticArray":[{"Name":"one","Single":1.5,"Double":1.7},' +
      '{"Name":"two","Single":2.5,"Double":2.7}],"Int":[1,2,3,4,5]}');
    Finalize(nrtti2);
    FillCharFast(nrtti2, SizeOf(nrtti2), 0);
    Check(RecordLoadJsonInPlace(nrtti2, pointer(U), TypeInfo(TNewRtti)) <> nil);
    J := RecordSaveJson(nrtti2, TypeInfo(TNewRtti));
    CheckEqual(J, RecordSaveJson(nrtti, TypeInfo(TNewRtti)));
    U :=
      '{ "name": "Book the First", "author": { "first_name": "Bob", "last_name": "White" } }';
    RecordLoadJsonInPlace(book, UniqueRawUtf8(U), TypeInfo(TBookRecord));
    check(book.name = 'Book the First');
    check(book.author.first_name = 'Bob');
    Check(book.author.last_name = 'White');
    {$endif HASEXTRECORDRTTI}
  end;

  procedure TestGetJsonField(const s, v: RawUtf8; str, error: boolean;
    eof, next: AnsiChar);
  var
    s2: RawUtf8;
    info: TGetJsonField;
  begin
    s2 := s;
    info.Json := UniqueRawUtf8(s2);
    info.GetJsonField;
    check(error = (info.Json = nil));
    if info.Json = nil then
      exit;
    check(info.WasString = str);
    check(info.EndOfObject = eof);
    check(info.Json^ = next);
    check(info.ValueLen = length(v));
    check(CompareBuf(v, info.Value, info.ValueLen) = 0);
  end;

  procedure TestGetJsonCodePoint(const s: RawUtf8; cp: cardinal);
  var
    v: RawUtf8;
    buf: array[0..7] of AnsiChar;
  begin
    FastSetString(v, @buf, Ucs4ToUtf8(cp, @buf));
    TestGetJsonField(s, v, true, false, ',', 'x');
  end;

  procedure TestSingleNumber(var Value; const Json: RawUtf8; Info: PRttiInfo);
  begin
    Check(LoadJson(Value, Json, Info), 'LoadJson');
    CheckEqual(SaveJson(Value, Info), Json, 'SaveJson');
  end;

  procedure SingleNumbers;
  var
    i32: integer;
    i64: Int64;
    dbl: double;
    cur: currency;
    enum: TSimpleEnum;
    flags: TEnumSet;
    ints: TIntegerDynArray;
  begin
    // a number alone is a valid JSON text, e.g. the body of a HTTP response
    TestGetJsonField('12', '12', false, false, #0, #0);
    TestGetJsonField(' -1.2e3', '-1.2e3', false, false, #0, #0);
    TestGetJsonField('192.168.0.1', '', false, true, #0, #0); // not a number
    i32 := 0;
    TestSingleNumber(i32, '42', TypeInfo(integer));
    i64 := 0;
    TestSingleNumber(i64, '-9007199254740993', TypeInfo(Int64));
    dbl := 0;
    TestSingleNumber(dbl, '19.5', TypeInfo(double));
    cur := 0;
    TestSingleNumber(cur, '19.99', TypeInfo(currency));
    enum := low(enum);
    TestSingleNumber(enum, '1', TypeInfo(TSimpleEnum));
    flags := [];
    TestSingleNumber(flags, '3', TypeInfo(TEnumSet));
    // those truncated contents are still refused
    Check(not DynArrayLoadJson(ints, '[1,2,3', TypeInfo(TIntegerDynArray)));
    CheckEqual(length(ints), 0);
    Check(not RecordLoadJson(Cache, '{"ID":1', TypeInfo(TEntry)));
    U := '{"one":1';
    Check(JsonDecode(UniqueRawUtf8(U), ['one'], @V) = nil);
  end;

  procedure TestJsonArrayAsCsv(const json, expected: RawUtf8);
  var
    tmp: RawUtf8;
    len: PtrInt;
  begin
    FastSetString(tmp, pointer(json), length(json));
    len := JsonArrayAsCsv(pointer(tmp));
    if len = 0 then
    begin
      Check(expected = '');
      exit;
    end;
    Check(len < length(tmp));
    FakeLength(tmp, len);
    CheckEqual(tmp, expected);
  end;

  procedure TestReformat(const src, exp: RawUtf8;
    f: TTextWriterJsonFormat = jsonUnquotedPropNameCompact);
  var
    j, k: RawUtf8;
    s, d: TTextWriterJsonFormat;
  begin
    for s := low(s) to high(s) do
    begin
      j := JsonReformat(src, s);
      if not (s in [json5, jsonH, jsonMorml]) then // too much relaxed
        Check(IsValidJson(j));
      //if s in [jsonCompact, jsonH] then ConsoleWrite(j);
      if s = f then
        CheckEqual(j, exp, 'expected reformat');
      for d := low(d) to high(d) do
      begin
        k := JsonReformat(j, d);
        CheckEqual(JsonReformat(k, d), k);
        CheckEqual(JsonReformat(k, s), j);
        CheckEqual(JsonReformat(src, d), k);
      end;
      if s = json5 then // validate JSON5 variant without jrfTrailingComma
      begin
        j := StringReplaceAll(j, ','#10, #10); // no trailing ',' at all
        for d := low(d) to high(d) do
        begin
          k := JsonReformat(j, d);
          CheckEqual(JsonReformat(k, d), k);
          CheckEqual(JsonReformat(src, d), k);
        end;
      end;
    end;
  end;

  function Reformatted(const src: RawUtf8): boolean;
  var
    dest: RawUtf8;
  begin
    result := JsonBufferReformat(pointer(src), dest, jsonCompact);
  end;

begin
  JsonConstants;
  TestDirectProperties;
  TestSimpleEnum;
  TestJopProcess;
  TestSQL;
  TestJsonArrayAsCsv('', '');
  TestJsonArrayAsCsv('123', '');
  TestJsonArrayAsCsv('[1]', '1');
  TestJsonArrayAsCsv('[ "1" ]', '1');
  TestJsonArrayAsCsv('[ "1 " ]  ', '1 ');
  TestJsonArrayAsCsv('[1 , 2  ]', '1,2');
  TestJsonArrayAsCsv('["1 "," 2  "]', '1 , 2  ');
  TestJsonArrayAsCsv('["1 "," 2  "', '');
  TestJsonArrayAsCsv('["1 ":" 2  "]', '');
  TestJsonArrayAsCsv('["ip:1.2.3.4", "1.2.3.5"]', 'ip:1.2.3.4,1.2.3.5');
  FillcharFast(F, SizeOf(F), 0); // initialize all fields before DA.Add(F)
  TestGetJsonField('', '', false, true, #0, #0);
  TestGetJsonField('true,false', 'true', false, false, ',', 'f');
  TestGetJsonField('false,1', 'false', false, false, ',', '1');
  TestGetJsonField('"true",false', 'true', true, false, ',', 'f');
  TestGetJsonField('"",false', '', true, false, ',', 'f');
  TestGetJsonField('12,false', '12', false, false, ',', 'f');
  TestGetJsonField('12]', '12', false, false, ']', #0);
  TestGetJsonField('12],', '12', false, false, ']', ',');
  TestGetJsonField('1.2],', '1.2', false, false, ']', ',');
  TestGetJsonField('1.2  ],', '1.2', false, false, ']', ',');
  SingleNumbers;
  TestGetJsonField('"123"},false', '123', true, false, '}', ',');
  TestGetJsonField('"1\\3"},false', '1\3', true, false, '}', ',');
  TestGetJsonField('"1\r\n"},false', '1'#13#10, true, false, '}', ',');
  TestGetJsonField('"\"3"},false', '"3', true, false, '}', ',');
  TestGetJsonField('"\u00013"},false', #1'3', true, false, '}', ',');
  TestGetJsonField('"\u0020"},false', ' ', true, false, '}', ',');
  // preserve existing \u0000 substitution
  TestGetJsonField('"\u0000",x', '?', true, false, ',', 'x');
  // UTF-8 encoding boundaries
  TestGetJsonCodePoint('"\u0001",x', $0001);
  TestGetJsonCodePoint('"\u0041",x', $0041);
  TestGetJsonCodePoint('"\u007f",x', $007f);
  TestGetJsonCodePoint('"\u0080",x', $0080);
  TestGetJsonCodePoint('"\u00e9",x', $00e9);
  TestGetJsonCodePoint('"\u00E9",x', $00e9);
  TestGetJsonCodePoint('"\u07ff",x', $07ff);
  TestGetJsonCodePoint('"\u0800",x', $0800);
  TestGetJsonCodePoint('"\u20ac",x', $20ac);
  TestGetJsonCodePoint('"\ud7ff",x', $d7ff);
  TestGetJsonCodePoint('"\ue000",x', $e000);
  TestGetJsonCodePoint('"\uffff",x', $ffff);
  // UTF-16 surrogate pairs
  TestGetJsonCodePoint('"\ud800\udc00",x', $10000);
  TestGetJsonCodePoint('"\ud83d\ude00",x', $1f600);
  TestGetJsonCodePoint('"\uDBFF\uDFFF",x', $10ffff);
  // preserve existing reversed surrogate pair support
  TestGetJsonCodePoint('"\ude00\ud83d",x', $1f600);
  // unpaired UTF-16 surrogates - regression for #861
  TestGetJsonField('"\ud800x",x', '?x', true, false, ',', 'x');
  TestGetJsonField('"\udc00x",x', '?x', true, false, ',', 'x');
  TestGetJsonField('"\ud800",x', '?', true, false, ',', 'x');
  TestGetJsonField('"\udc00",x', '?', true, false, ',', 'x');
  TestGetJsonField('"\ud800"}', '?', true, false, '}', #0);
  TestGetJsonField('"\ud800\n",x', '?'#10, true, false, ',', 'x');
  TestGetJsonField('"\ud800\"x",x', '?"x', true, false, ',', 'x');
  // invalid surrogate pairs should be decoded independently
  TestGetJsonField('"\ud800\u0041",x', '?A', true, false, ',', 'x');
  TestGetJsonField('"\udc00\u0041",x', '?A', true, false, ',', 'x');
  TestGetJsonField('"\ud800\ud800x",x', '??x', true, false, ',', 'x');
  TestGetJsonField('"\udc00\udc00",x', '??', true, false, ',', 'x');
  TestGetJsonField('"\ud800\u0000",x', '??', true, false, ',', 'x');
  // resume normal parsing after an escape
  TestGetJsonField('"a\u0042c\u0044e",x', 'aBcDe', true, false, ',', 'x');
  // invalid or truncated UTF-16 escape sequences
  TestGetJsonField('"\u', '', true, true, #0, #0);
  TestGetJsonField('"\u0', '', true, true, #0, #0);
  TestGetJsonField('"\u00', '', true, true, #0, #0);
  TestGetJsonField('"\u000', '', true, true, #0, #0);
  TestGetJsonField('"\ug000"', '', true, true, #0, #0);
  TestGetJsonField('"\u0g00"', '', true, true, #0, #0);
  TestGetJsonField('"\u00g0"', '', true, true, #0, #0);
  TestGetJsonField('"\u000g"', '', true, true, #0, #0);
  TestGetJsonField('"\u123"', '', true, true, #0, #0);
  // truncated or invalid surrogate pair
  TestGetJsonField('"\ud800', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\u', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\ud', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\udc', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\udc0', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\ugc00"', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\udg00"', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\udcg0"', '', true, true, #0, #0);
  TestGetJsonField('"\ud800\udc0g"', '', true, true, #0, #0);
  // decoded JSON structural characters
  TestGetJsonField('"\u0022",x', '"', true, false, ',', 'x');
  TestGetJsonField('"\u005c",x', '\', true, false, ',', 'x');
  TestGetJsonField('"\u002c",x', ',', true, false, ',', 'x');
  TestGetJsonField('"\u007d",x', '}', true, false, ',', 'x');
  TestGetJsonField('"\u005d",x', ']', true, false, ',', 'x');
  TestGetJsonField('"\u003a",x', ':', true, false, ',', 'x');
  // no recursive unescaping
  TestGetJsonField('"\u005cu0041",x', '\u0041', true, false, ',', 'x');
  TestGetJsonField('"\\u0041",x', '\u0041', true, false, ',', 'x');
  // exactly four hexadecimal digits consumed
  TestGetJsonField('"\u0041abcdef",x', 'Aabcdef', true, false, ',', 'x');
  TestGetJsonField('"\u00411234",x', 'A1234', true, false, ',', 'x');
  // mixed regular and Unicode escapes
  TestGetJsonField('"a\n\u0042\t\u0043\\d",x', 'a'#10'B'#9'C\d', true, false, ',', 'x');
  TestGetJsonField('"\u0022\u005c\u000a",x', '"\'#10, true, false, ',', 'x');
  // mixed-case hexadecimal digits within a single escape
  TestGetJsonField('"\uAbCd\uaBcD",x',
    mormot.core.text.HexToBin('eaaf8deaaf8d'), true, false, ',', 'x');
  // Unicode zero surrounded by regular characters
  TestGetJsonField('"a\u0000b\u0000c",x', 'a?b?c', true, false, ',', 'x');
  // jsonNoEscapeUnicode should keep \u0022 and \u005c escaped
  J := '{"size\u0022":"12\u0022 x","path":"C:\u005ctemp\u005Cnotes"}';
  U := JsonReformat(J, jsonNoEscapeUnicode);
  Check(IsValidJson(U, {strict=}true));
  CheckEqual(U, '{"size\"":"12\" x","path":"C:\\temp\\notes"}');
  CheckEqual(JsonReformat(U, jsonNoEscapeUnicode), U);
  CheckEqual(JsonReformat('["\u005cu0041","\\u0041","\u0041\u000a"]',
    jsonNoEscapeUnicode), '["\\u0041","\\u0041","A\u000a"]');
  CheckEqual(JsonUnicodeUnEscape('12\u0022 C:\u005c'), '12" C:\', 'raw text');
  // Validate high-level JSON functions
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"toto"'))) = '"');
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"toto",'))) = '",');
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"to'#0'to",')))^ = #0);
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"to\'#0'to",')))^ = '\');
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"to\"to",'))) = '",');
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"to\\"to",'))) = '"to",');
  Check(GotoEndOfJsonString(PUtf8Char(PAnsiChar('"to\\\\to",'))) = '",');
  Check(IsString(nil));
  Check(IsString('abc'));
  Check(IsString('NULL'));
  Check(IsString('null'));
  Check(IsString('false'));
  Check(IsString('FALSE'));
  Check(IsString('true'));
  Check(IsString('TRUE'));
  Check(not IsString('123'));
  Check(not IsString('0123'));
  Check(not IsString('0.123'));
  Check(not IsString('1E19'));
  Check(not IsString('1.23E1'));
  Check(not IsString('+0'));
  Check(not IsString('-123'));
  Check(not IsString('+123'));
  Check(IsString('+ 123'));
  Check(IsString('123 '));
  Check(IsString(' 123'));
  Check(IsString('123E'));
  Check(IsString('1.23E'));
  Check(IsString('+'));
  Check(IsString('-'));
  Check(IsStringJson(nil));
  Check(IsStringJson('abc'));
  Check(IsStringJson('NULL'));
  Check(not IsStringJson('null'));
  Check(not IsStringJson('false'));
  Check(IsStringJson('FALSE'));
  Check(not IsStringJson('true'));
  Check(IsStringJson('TRUE'));
  Check(not IsStringJson('123'));
  Check(IsStringJson('0123'));
  Check(IsStringJson('123 '));
  Check(not IsStringJson('-123'));
  Check(IsStringJson('-0123'));
  Check(not IsStringJson('0.123'));
  Check(not IsStringJson('1E19'));
  Check(not IsStringJson('1.23E1'));
  Check(not IsStringJson('0'));
  Check(not IsStringJson('0.1'));
  Check(not IsStringJson('-0'));
  Check(not IsStringJson('-0.1'));
  Check(IsStringJson('+0'));
  Check(IsStringJson('1.23E'));
  Check(IsStringJson('1.23 '));
  Check(IsStringJson('+1.23'));
  Check(IsStringJson('+1'));
  Check(IsStringJson('+'));
  Check(IsStringJson('-'));
  Check(not JsonUnquotedValueValid('a', 0));
  Check(JsonUnquotedValueValid('a', 1));
  Check(not JsonUnquotedValueValid(' ', 1));
  Check(JsonUnquotedValueValid('ab', 2));
  Check(not JsonUnquotedValueValid(' ab', 2));
  Check(not JsonUnquotedValueValid('2', 1));
  Check(not JsonUnquotedValueValid('12', 2));
  Check(JsonUnquotedValueValid('12.', 3));
  Check(not JsonUnquotedValueValid('12.3', 4));
  Check(JsonUnquotedValueValid('192.168.0.1', 11));
  Check(JsonUnquotedValueValid('192.168.0.1/24', 14));
  Check(not JsonUnquotedValueValid('192.168.0.1 ', 12));
  Check(not JsonUnquotedValueValid('192.168.0.1/24 ', 15));
  Check(not JsonUnquotedValueValid(' 192.168.0.1', 12));
  Check(not JsonUnquotedValueValid(' 192.168.0.1/24', 15));
  Check(not NeedsJsonEscape(''));
  Check(not NeedsJsonEscape('a'));
  Check(not NeedsJsonEscape('ab cd'));
  Check(not NeedsJsonEscape('13456 ds0'));
  Check(NeedsJsonEscape('"123'));
  Check(NeedsJsonEscape('123"567'));
  Check(NeedsJsonEscape('123"'));
  Check(NeedsJsonEscape('123\"'));
  Check(NeedsJsonEscape('123'#1));
  Check(NeedsJsonEscape(#10'123'));
  CheckEqual(QuotedStrJson(''), '""');
  CheckEqual(QuotedStrJson('a'), '"a"');
  CheckEqual(QuotedStrJson(#30), '"\u001E"');
  CheckEqual(QuotedStrJson('ab'), '"ab"');
  CheckEqual(QuotedStrJson(' a'), '" a"');
  CheckEqual(QuotedStrJson('a"'), '"a\""');
  CheckEqual(QuotedStrJson('a""'), '"a\"\""');
  CheckEqual(QuotedStrJson('""'), '"\"\""');
  CheckEqual(QuotedStrJson('a"b"c'), '"a\"b\"c"');
  CheckEqual(QuotedStrJson('a"b\c'), '"a\"b\\c"');
  CheckEqual(QuotedStrJson('a"b'#10'c'), '"a\"b\nc"');
  CheckEqual(QuotedStrJson('a'#13'b'#8'c'), '"a\rb\bc"');
  CheckEqual(QuotedStrJson('a'#13'b'#1'c'), '"a\rb\u0001c"');
  CheckEqual(QuotedStrJson('a'#13'b'#31'c'), '"a\rb\u001Fc"');
  CheckEqual(QuotedStrJson('a'#13'b'#31), '"a\rb\u001F"');
  Check(Utf8ContentType('null') = oftUnknown);
  Check(Utf8ContentType('0') = oftInteger);
  Check(Utf8ContentType('123') = oftInteger);
  Check(Utf8ContentType('0123') = oftUtf8Text);
  Check(Utf8ContentType('-123') = oftInteger);
  Check(Utf8ContentType('123.1') = oftCurrency);
  Check(Utf8ContentType('123.12') = oftCurrency);
  Check(Utf8ContentType('123.1234') = oftCurrency);
  Check(Utf8ContentType('123.12345678') = oftFloat);
  Check(Utf8ContentType('1.13e+12') = oftFloat);
  Check(Utf8ContentType('1.13e12') = oftFloat);
  Check(Utf8ContentType('-1.13e-12') = oftFloat);
  Check(Utf8ContentType('1.13e+120') = oftFloat);
  Check(Utf8ContentType('1.13E120') = oftFloat);
  Check(Utf8ContentType('1.13E-120') = oftFloat);
  Check(Utf8ContentType('1.13E307') = oftFloat);
  Check(Utf8ContentType('1.13E-323') = oftFloat);
  Check(Utf8ContentType('1.13e+a3') = oftUtf8Text);
  Check(Utf8ContentType('1.13e+3a') = oftUtf8Text);
  Check(Utf8ContentType('1.13e+330') = oftUtf8Text);
  Check(Utf8ContentType('1.13e330') = oftUtf8Text);
  Check(Utf8ContentType('1.13e-330') = oftUtf8Text);
  Check(Utf8ContentType('420014165100E335') = oftUtf8Text);
  Check(Utf8ContentType('123.') = oftUtf8Text);
  Check(Utf8ContentType('123.a') = oftUtf8Text);
  Check(Utf8ContentType('123.1a') = oftUtf8Text);
  Check(Utf8ContentType('123.1234a') = oftUtf8Text);
  Check(Utf8ContentType('123-2') = oftUtf8Text);
  Check(uct('null') = oftUnknown);
  Check(uct('0') = oftInteger);
  Check(uct('123') = oftInteger);
  Check(uct('0123') = oftUtf8Text);
  Check(uct('-123') = oftInteger);
  Check(uct('123.1') = oftCurrency);
  Check(uct('123.12') = oftCurrency);
  Check(uct('123.12345678') = oftFloat);
  Check(uct('1.13e+12') = oftFloat);
  Check(uct('-1.13e-12') = oftFloat);
  Check(uct('123.') = oftUtf8Text);
  Check(uct('123.a') = oftUtf8Text);
  Check(uct('123.1a') = oftUtf8Text);
  Check(uct('123.1234a') = oftUtf8Text);
  Check(uct('123-2') = oftUtf8Text);
  J := JsonEncode([]);
  CheckEqual(J, '{}');
  check(IsValidJson(J));
  J := JsonEncode(['name', 'john', 'year', 1982, 'pi', 3.14159]);
  CheckEqual(J, '{"name":"john","year":1982,"pi":3.14159}');
  check(IsValidJson(J));
  JsonDecode(J, ['year', 'pi', 'john', 'name'], @V);
  Check(V[0].Text = '1982');
  Check(V[1].Text = '3.14159');
  Check(V[2].Text = nil);
  Check(V[3].Text = 'john');
  J := '{surrogate:"\uD801\uDC00"}'; // see https://en.wikipedia.org/wiki/CESU-8
  check(IsValidJson(J));
  JsonDecode(J, ['surrogate'], @V);
  Check(V[0].Len = 4);
  Check(V[0].Text[0] = #$F0);
  Check(V[0].Text[1] = #$90);
  Check(V[0].Text[2] = #$90);
  Check(V[0].Text[3] = #$80);
  J := JsonEncode(['name', 'john', 'ab', '[', 'a', 'b', ']']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john","ab":["a","b"]}');
  J := JsonEncode(['name', 'john', 'ab', '[', 'a', 'b']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john","ab":["a","b"]}');
  J := JsonEncode(['name', 'john', 'ab', '[']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john","ab":[]}');
  J := JsonEncode(['name', 'john', 'ab', '{']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john","ab":{}}');
  J := JsonEncode(['name', 'john', 'ab', nil]);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john","ab":null}');
  J := JsonEncode(['name', 'john', 'ab']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john"}');
  J := JsonEncode(['name', 'john', '{']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john"}');
  J := JsonEncode(['name', 'john', '[']);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john"}');
  J := JsonEncode(['name', 'john', 'ab', '[', 'a', 'b', ']', 'pi', 3.14159]);
  check(IsValidJson(J));
  CheckEqual(J, '{"name":"john","ab":["a","b"],"pi":3.14159}');
  J := JsonEncode(['doc', '{', 'name', 'John', 'year', 1982, '}', 'id', 123]);
  check(IsValidJson(J));
  CheckEqual(J, '{"doc":{"name":"John","year":1982},"id":123}');
  J := JsonEncode(['doc', '{', 'name', 'John', 'abc', '[', 'a', 'b', 'c', ']',
    '}', 'id', 123]);
  check(IsValidJson(J));
  CheckEqual(J, '{"doc":{"name":"John","abc":["a","b","c"]},"id":123}');
  J := JsonEncode('{%:{$in:[?,?]}}', ['type'], ['food', 'snack']);
  check(IsValidJson(J));
  CheckEqual(J, '{"type":{"$in":["food","snack"]}}');
  Check(JsonEncode('{type:{$in:?}}', [], [_Arr(['food', 'snack'])]) = J);
  check(IsValidJson(J));
  J := JsonEncode('{name:"John",field:{ "$regex": "acme.*corp", $options: "i" }}',
    [], []);
  CheckEqual(J, '{"name":"John","field":{"$regex":"acme.*corp","$options":"i"}}');
  // below line only works if unit mormot.db.nosql.bson is included in uses
  CheckEqual(JsonEncode('{name:?,field:/%/i}', ['acme.*corp'], ['John']), J);
  peop := TOrmPeople.Create;
  try
    peop.IDValue := 1234;
    peop.FirstName := 'FN';
    peop.LastName := 'LN';
    peop.YearOfBirth := 1000;
    peop.Data := #1#2#3#4;
    J := ObjectToJson(peop, [woRawBlobAsBase64]);
    check(IsValidJson(J));
    check(J[56] = #$EF);
    check(J[57] = #$BF);
    check(J[58] = #$B0);
    J2 := ObjectToJson(peop); // TOrm.RttiJsonWrite always include RawBlob
    check(IsValidJson(J2));
    CheckEqual(J, J2);
    J[56] := '1';
    J[57] := '2';
    J[58] := '3';
    check(IsValidJson(J));
    CheckEqual(J, '{"RowID":1234,"FirstName":"FN","LastName":"LN",' +
      '"Data":"123AQIDBA==","YearOfBirth":1000,"YearOfDeath":0}');
    ClearObject(peop);
    J := ObjectToJson(peop);
    check(IsValidJson(J));
    CheckEqual(J, '{"RowID":0,"FirstName":"","LastName":"",' +
      '"Data":null,"YearOfBirth":0,"YearOfDeath":0}');
    peop.IDValue := -1234;
    J := ObjectToJson(peop);
    check(IsValidJson(J));
    CheckEqual(J, '{"RowID":-1234,"FirstName":"","LastName":"",' +
      '"Data":null,"YearOfBirth":0,"YearOfDeath":0}');
    peop.YearOfDeath := 10;
    peop.LastName := 'john';
    J := ObjectToJson(peop);
    check(IsValidJson(J));
    CheckEqual(J, '{"RowID":-1234,"FirstName":"","LastName":"john","Data":null,' +
      '"YearOfBirth":0,"YearOfDeath":10}');
  finally
    peop.Free;
  end;
  for i := 1 to 100 do
  begin
    a := Random32(maxInt);
    r := RandomDouble;
    U := RandomUtf8(i);
    Check(length(U) >= i);
    J := JsonEncode(['a', a, 'r', r, 'u', U]);
    check(IsValidJson(J));
    P := nil;
    Check(GetNextJsonToken(P) = jtNone);
    P := pointer(J);
    n := -1;
    Check(GetNextJsonToken(P, false, @n) = jtObjectStart);
    CheckEqual(n, 3);
    Check(P <> nil);
    Check(GetNextJsonToken(P, false, @n) = jtNone);
    Check(P = nil);
    CheckEqual(n, 0);
    P := pointer(J);
    Check(GetNextJsonToken(P, true, @n) = jtObjectStart);
    CheckEqual(n, 3);
    Check(P <> nil);
    Check(GetNextJsonToken(P, true, @n) = jtNone);
    Check(P = nil);
    CheckEqual(n, 0);
    check(JsonObjectPropCount(@J[2]) = 3);
    check(JsonObjectPropCount(@J[2], PUtf8Char(pointer(J)) + length(J)) = 3);
    JsonDecode(J, ['U', 'R', 'A', 'FOO'], @V);
    V[0].ToUtf8(U2);
    Check(U2 = U);
    Check(SameValue(GetExtended(V[1].Text, err), r));
    Check(not IsString(V[2].Text));
    Check(not IsStringJson(V[2].Text));
    Check(V[2].ToInteger = a);
    Check(V[3].Text = nil);
    J := BinToBase64WithMagic(U);
    check(PInteger(J)^ and $00ffffff = JSON_BASE64_MAGIC_C);
    RB := BlobToRawBlob(pointer(J));
    check(length(RB) = length(U)); // RB=U is buggy under FPC :(
    check(EqualBuf(RB, U));
    Base64MagicToBlob(@J[4], K);
    RB := BlobToRawBlob(pointer(K));
    check(length(RB) = length(U));
    check(EqualBuf(RB, U));
    BlobToRawBlob(pointer(K), RB, length(K));
    check(length(RB) = length(U));
    check(EqualBuf(RB, U));
    RB := BlobToRawBlob(K);
    check(length(RB) = length(U));
    check(EqualBuf(RB, U));
{    J := TRestServer.JsonEncodeResult([r]);
    Check(SameValue(GetExtended(pointer(JsonDecode(J)),err),r)); }
    with TJsonWriter.CreateOwnedStream do
    try
      AddVariant(a);
      AddComma;
      AddVariant(r);
      AddComma;
      PInt64(@c)^ := a;
      AddVariant(c);
      AddComma;
      U := Int32ToUtf8(a);
      AddVariant(U);
      J := Text;
      CheckEqual(J, U + ',' + DoubleToStr(r) + ',' + DoubleToStr(c) + ',"' + U + '"');
      info.Json := UniqueRawUtf8(J);
      JsonToAnyVariant(Va, info, nil, false);
      Check(info.Json <> nil);
      Check(Va = a);
      JsonToAnyVariant(Va, info, nil, true);
      Check(info.Json <> nil);
      CheckSame(VariantToDoubleDef(Va), r);
      JsonToAnyVariant(Va, info, nil, false);
      Check(info.Json <> nil);
      Check(Va = c);
      JsonToAnyVariant(Va, info, nil, false);
      Check((info.Json <> nil) and
            (info.Json^ = #0));
      Check(Va = U);
      binary := VariantSave(Va);
      Vb := VariantLoad(binary, @JSON_[mFast]);
      Check(Vb = U);
    finally
      Free;
    end;
  end;
  J := GetJsonObjectAsSql('{"ID":  1 ,"Name":"Alice","Role":"User","Last Login":null,'+
    '"First Login" :   null  ,  "Department"  :  ' +
    '"{\"relPath\":\"317\\\\\",\"revision\":1}" } ]', false, true);
  U := ' (ID,Name,Role,Last Login,First Login,Department) values ' +
    '(:(1):,:(''Alice''):,:(''User''):,:(null):,:(null):,' +
    ':(''{"relPath":"317\\","revision":1}''):)';
  CheckEqual(J, U);
  J := GetJsonObjectAsSql('{ "Name":"Alice","Role":"User","Last Login":null,' +
    '"First Login" :   null  ,  "Department"  :  ' +
    '"{\"relPath\":\"317\\\\\",\"revision\":1}" } ]', false, true, 1, true);
  CheckEqual(J, U);
  J := GetJsonObjectAsSql('{ "Name":"Alice","Role":"User","Last Login":null,' +
    '"First Login" :   null  ,  "Department"  :  ' +
    '"{\"relPath\":\"317\\\\\",\"revision\":1}" } ]', false, true, 1, false);
  Insert('Row', U, 3);
  CheckEqual(J, U);
  Delete(U, 3, 3);
  J :=
    '{"ID":  1 ,"Name":"Alice","Role":"User","Last Login":null, // comment'#13#10 +
    '"First Login" : /* to be ignored */  null  ,  "Department"  : ' +
    ' "{\"relPath\":\"317\\\\\",\"revision\":1}" } ]';
  check(not IsValidJson(J, {strict=}false));
  check(not IsValidJson(J, {strict=}true));
  J2 := '[' + J;
  check(IsValidJson(J2, {strict=}false));
  check(not IsValidJson(J2, {strict=}true));
  RemoveCommentsFromJson(UniqueRawUtf8(J));
  check(not IsValidJson(J, {strict=}false));
  check(not IsValidJson(J, {strict=}true));
  J2 := '[' + J;
  check(IsValidJson(J2, {strict=}false));
  check(IsValidJson(J2, {strict=}true));
  J := GetJsonObjectAsSql(J, false, true);
  CheckEqual(J, U);
  J := '{'#10'"httpServer": {'#10'"host": "*",'#10'"port": "8881",'#10 +
    '"serverType": "Socket",'#10'/*"reverseProxy": {'#10'"kind": "nginx",'#10 +
    '"sendFileLocationRoot": "snake-ukrpatent-local"'#10'}*/'#10'} //eol'#10'}';
  check(IsValidJson(J, {strict=}false));
  check(not IsValidJson(J, {strict=}true));
  RemoveCommentsFromJson(UniqueRawUtf8(J));
  check(IsValidJson(J, {strict=}false));
  check(IsValidJson(J, {strict=}true));
  TestReformat(J,
    '{"httpServer":{"host":"*","port":"8881","serverType":"Socket"}}',
    jsonCompact);
  J := JsonReformat(J, jsonUnquotedPropNameCompact);
  CheckEqual(J,'{httpServer:{host:"*",port:"8881",serverType:"Socket"}}');
  TestReformat(
    '{httpServer:{host:"*",port:"8881",serverType:"Socket"}}', J);
  TestReformat(
    '{ httpServer = { host = "*", port = "8881", serverType = "Socket" } }', J);
  TestReformat(
    '{httpServer:{host:"*",port:"8881",serverType:"Socket",},}', J);
  TestReformat(
    '{one:{a:1,b:2,},two:2,}',
    '{one:{a:1,b:2},two:2}');
  TestReformat(
    '{httpServer:[ a ]}',
    '{httpServer:["a"]}');
  TestReformat(
    '{httpServer:[ one, two ]}',
    '{httpServer:["one","two"]}');
  TestReformat(
   '{httpServer:["one", "two" ] }',
   '{httpServer:["one","two"]}');
  TestReformat(
   '{httpServer:["one", "two" ], }',
   '{httpServer:["one","two"]}');
  TestReformat(
   '{httpServer:["one", "two", ] }',
   '{httpServer:["one","two"]}');
  TestReformat(
   '{a = [ "one", "two", ], b = 2, }',
   '{a:["one","two"],b:2}');
  TestReformat(
   '{a = [ ''one'', ''two'', ], b = 2, }',
   '{a:["one","two"],b:2}');
  TestReformat(
   '{a = [ '' one'', ''two'', ], b = 2, }',
   '{a:[" one","two"],b:2}');
  TestReformat(
   '{a = [ one , ''two '', ], b = 2, }',
   '{a:["one","two "],b:2}');
  TestReformat(J,
    '{'#10'  httpServer: {'#10'    host: "*",' +
    #10'    port: "8881",'#10'    serverType: "Socket",' +
    #10'  },'#10'}', json5);
  TestReformat(
   '{"one":{true:"true",b:be,c:true,d:"null",null:null,e:nulle},two:2}',
   '{'#10'  one: {'#10'    true: "true"'#10 +
   '    b: be'#10'    c: true'#10'    d: "null"' +
   #10'    null: null'#10'    e: nulle'#10 +
   '  }'#10'  two: 2'#10'}', jsonH);
  TestReformat(
    '{ip:[192.168.0.1/24,192.168.0.254]}',
    '{'#10'  ip: ['#10'    192.168.0.1/24'#10 +
    '    192.168.0.254'#10'  ]'#10'}', jsonH);
  TestReformat(
    '{a = [o n e , " t w o ", ], b = 2, }',
    '{a:["o n e"," t w o "],b:2}');
  TestReformat(
    '{a = [ x=1,y=2 ], b = 2, }',
    '{a:["x=1","y=2"],b:2}');
  TestReformat(
    '{a : [ x:1 ,y:2], b : 2, }',
    '{a:["x:1","y:2"],b:2}');
  TestReformat(
    '{a = [ x = 1, y = 2 ], b = 2, }',
    '{a:["x = 1","y = 2"],b:2}');
  TestReformat(
    '{ a = [ 9b:75:b6:05:27:6f = 192.168.0.34 , ' +
    '34E5A73D-DBDB-4172-93E4-D7C0D5A98D9C = 192.168.0.36 ], b = 2, }',
    '{a:["9b:75:b6:05:27:6f = 192.168.0.34","' +
    '34E5A73D-DBDB-4172-93E4-D7C0D5A98D9C = 192.168.0.36"],b:2}');
  TestReformat(
    '{"folder":"c:\\program files\\toto"}',
    '{folder:"c:\\program files\\toto"}');
  TestReformat(
    '{folder:c:\program files\toto}',
    '{folder:"c:\\program files\\toto"}');
  TestReformat(
    '{id:ObjectId("1234"),name:"John",date:ISODate("20261225")}',
    '{id:"ObjectId(\"1234\")",name:"John",date:"ISODate(\"20261225\")"}');
  TestReformat(
    'one:{a:1,b:2}'#10'two:2',
    '{one:{a:1,b:2},two:2}');
  // an unquoted value may end the input, e.g. with no final line feed
  TestReformat(
    'one:{a:1,b:2}'#10'two:two',
    '{one:{a:1,b:2},two:"two"}');
  U2 := 'one:1'#10'two';
  Check(not JsonBufferReformat(pointer(U2), J2, jsonCompact), 'no value');
  U2 := '{a:hello';
  Check(not JsonBufferReformat(pointer(U2), J2, jsonCompact), 'open object');
  U2 := '[hello';
  Check(not JsonBufferReformat(pointer(U2), J2, jsonCompact), 'open array');
  // a name with no value should not take the next member as its value
  Check(not Reformatted('{a:1,b,c:2}'), 'shifted value');
  Check(not Reformatted('{"a":1,"b","c":2}'), 'shifted quoted value');
  Check(not Reformatted('{''a'':1,''b'',''c'':2}'), 'shifted single quoted value');
  Check(not Reformatted('{a:1,2,c:3}'), 'shifted number name');
  Check(not Reformatted('{a:1,true,c:3}'), 'shifted constant name');
  Check(not Reformatted('{a:1,b:,c:2}'), 'shifted value after colon');
  Check(not Reformatted('{a:1,b=,c:2}'), 'shifted value after equal');
  Check(not Reformatted('{a:1,"b" /* c */,c:2}'), 'shifted value after comment');
  Check(not Reformatted('a:1'#10'b'#10'c:2'#10), 'shifted Hjson value');
  Check(not Reformatted('a:1'#13#10'b'#13#10'c:2'), 'shifted Hjson value');
  Check(not Reformatted('a:1'#10'"b" # c'#10'c:2'), 'shifted Hjson value #');
  Check(not Reformatted('a:1'#10'"b" // c'#10'c:2'), 'shifted Hjson value //');
  Check(not Reformatted('a:1'#10'"b" /* c */'#10'c:2'), 'shifted Hjson value /*');
  Check(not Reformatted('a:1'#10'b'#10'# c'#10'c:2'), 'shifted Hjson value line');
  Check(not Reformatted('a:1'#10'b'#10), 'missing last Hjson value');
  Check(not Reformatted('a:1'#10'b:'#10), 'missing last Hjson value after colon');
  Check(not Reformatted('a:1'#10'"b" # c'), 'missing last Hjson value before comment');
  Check(not Reformatted('{a:1,b}'), 'missing last value');
  Check(not Reformatted('{a:1,b:}'), 'missing last value after colon');
  Check(not Reformatted('{a:{"b"}}'), 'missing nested value');
  Check(not Reformatted('[{a}]'), 'missing value within array');
  Check(not Reformatted('[{a:}]'), 'missing value after colon within array');
  TestReformat('{"a"'#10':1}', '{"a":1}', jsonCompact);
  TestReformat('{a'#9'= 1}', '{"a":1}', jsonCompact);
  TestReformat('a:'#10'  1'#10'b:2', '{"a":1,"b":2}', jsonCompact);
  Check(Reformatted('{"a" /* c */ :1}'), 'comment before colon');
  Check(Reformatted('{"a" # c'#10':1}'), 'comment and line feed before colon');
  Check(Reformatted('{"a" "b"}'), 'missing colon is still tolerated');
  TestReformat('[hello]', '["hello"]', jsonCompact);
  // content bigger than the TTextWriterStackBuffer (was a stack overflow)
  U2 := RawUtf8OfChar('1', 70000);
  TestReformat('[' + U2 + ']', '[' + U2 + ']', jsonCompact);
  U2 := StringReplaceAll(RawUtf8OfChar('x', 5000), 'x', '[],');
  TestReformat('[' + U2 + '1]', '[' + U2 + '1]', jsonCompact);
  U2 := StringReplaceAll(RawUtf8OfChar('x', 5000), 'x', '{},');
  TestReformat('[' + U2 + '{}]', '[' + U2 + '{}]', jsonCompact);
  K := RawUtf8OfChar('k', 20000);
  J2 := '{"' + K + '":1,"b":2}';
  CheckEqual(JsonObjectAsJsonArrays(pointer(J2), y, U2), 2);
  CheckEqual(y, '["' + K + '","b"]');
  CheckEqual(U2, '[1,2]');
  CheckEqual(JsonReformat(
    #10' // test'#10' # ignored'#10'one: 1'#10'"two": 2'#10, jsonCompact),
    '{"one":1,"two":2}');
  J := '{"RowID":  210 ,"Name":"Alice","Role":"User","Last Login":null, ' +
    '// comment'#13#10'"First Login" : /* to be ignored */  null  ,  "Department"' +
    ' :    "{\"relPath\":\"317\\\\\",\"revision\":1}" } ]';
  check(not IsValidJson(J, {strict=}false));
  check(not IsValidJson(J, {strict=}true));
  J2 := '[' + J;
  check(IsValidJson(J2, {strict=}false));
  check(not IsValidJson(J2, {strict=}true));
  RemoveCommentsFromJson(UniqueRawUtf8(J));
  check(not IsValidJson(J, {strict=}false));
  check(not IsValidJson(J, {strict=}true));
  J2 := '[' + J;
  check(IsValidJson(J2, {strict=}false));
  check(IsValidJson(J2, {strict=}true));
  J := GetJsonObjectAsSql(J, false, true, 1, True);
  CheckEqual(J, U);
  O := TPersistentToJson.Create;
  O2 := TPersistentToJson.Create;
  try
    J := ObjectToJson(O, []);
    check(IsValidJson(J));
    CheckEqual(J, '{"Name":"","Enum":0,"Sets":0}');
    J := ObjectToJson(O, [woDontStoreDefault]);
    check(IsValidJson(J));
    CheckEqual(J, '{"Name":""}');
    J := ObjectToJson(O, [woStoreClassName]);
    check(IsValidJson(J));
    CheckEqual(J, '{"ClassName":"TPersistentToJson","Name":"","Enum":0,"Sets":0}');
    J := ObjectToJson(O, [woHumanReadable]);
    check(IsValidJson(J));
    CheckEqual(J,
      #10'{'#10#9'"Name": "",'#10#9'"Enum": "flagIdle",'#10#9'"Sets": []'#10'}');
    with PRttiInfo(TypeInfo(TSynBackgroundThreadProcessStep))^.EnumBaseType^ do
      for E := low(E) to high(E) do
      begin
        O.fName := Int32ToUtf8(ord(E));
        O.fEnum := E;
        include(O.fSets, E);
        J := ObjectToJson(O, []);
        check(IsValidJson(J));
        CheckEqual(J, FormatUtf8('{"Name":"%","Enum":%,"Sets":%}',
          [ord(E), ord(E), byte(O.fSets)]));
        JsonToObject(O2, pointer(J), Valid);
        Check(Valid);
        Check(O.Name = O2.Name);
        Check(O.Enum = O2.Enum);
        Check(O.Sets = O2.Sets);
        J := ObjectToJson(O, [woHumanReadable]);
        check(IsValidJson(J));
        U := FormatUtf8(
          #10'{'#10#9'"NAME": "%",'#10#9'"ENUM": "%",'#10#9'"SETS": ["FLAGIDLE"',
          [ord(E), UpperCaseU(RawUtf8(GetEnumName(E)^))]);
        Check(IdemPChar(pointer(J), pointer(U)));
        JsonToObject(O2, pointer(J), Valid);
        Check(Valid);
        Check(O.Name = O2.Name);
        Check(O.Enum = O2.Enum);
        Check(O.Sets = O2.Sets);
        Check(ObjectEquals(O, O2));
      end;
    with PRttiInfo(TypeInfo(WordBool))^.EnumBaseType^ do
      Check(SizeInStorageAsEnum = 2);
    J := ObjectToJson(O, [woHumanReadable, woHumanReadableFullSetsAsStar]);
    check(IsValidJson(J));
    CheckEqual(J,
      #10'{'#10#9'"Name": "3",'#10#9'"Enum": "flagDestroying",' +
      #10#9'"Sets": ["*"]'#10'}');
    J := ObjectToJson(O, [woHumanReadable, woHumanReadableFullSetsAsStar,
      woHumanReadableEnumSetAsComment]);
    CheckEqual(J,
      #10'{'#10#9'"Name": "3",'#10#9'"Enum": "flagDestroying", // ' +
      'flagIdle/flagStarted/flagFinished/flagDestroying'#10#9'"Sets": ' +
      '["*"] // */flagIdle/flagStarted/flagFinished/flagDestroying'#10'}');
    O2.fName := '';
    O2.fEnum := low(E);
    O2.fSets := [];
    check(IsValidJson(J, {strict=}false));
    check(not IsValidJson(J, {strict=}true));
    RemoveCommentsFromJson(UniqueRawUtf8(J));
    check(IsValidJson(J, {strict=}false));
    check(IsValidJson(J, {strict=}true));
    JsonToObject(O2, pointer(J), Valid);
    Check(Valid);
    Check(O.Name = O2.Name);
    Check(O.Enum = O2.Enum);
    Check(O.Sets = O2.Sets);
    Check(ObjectEquals(O, O2));
  finally
    O2.Free;
    O.Free;
  end;
  U := '"filters":[{"name":"name1","value":"value1","comparetype":">"},' +
    '{"name":"name2","value":"value2","comparetype":"="}], "Limit":100}';
  check(not IsValidJson(U));
  check(IsValidJson('{' + U));
  P := UniqueRawUtf8(U);
  Check(GetJsonPropName(P) = 'filters');
  Check((P <> nil) and
        (P^ = '['));
  P := GotoNextJsonItem(P, 1, @EndOfObject);
  Check(EndOfObject = ',');
  Check(GetJsonPropName(P) = 'Limit');
  Check((P <> nil) and
        (P^ = '1'));
  P := GotoNextJsonItem(P, 1, @EndOfObject);
  Check(P <> nil);
  Check(EndOfObject = '}');
  U := '"filters":[{"name":"name1","value":"value1","comparetype":">"},' +
    '{"name":"name2","value":"value2","comparetype":"="}], "Limit":100}';
  P := UniqueRawUtf8(U);
  Check(GetJsonPropName(P) = 'filters');
  Check((P <> nil) and
        (P^ = '['));
  P := GotoNextJsonItem(P, EndOfObject);
  Check(EndOfObject = ',');
  Check(GetJsonPropName(P) = 'Limit');
  Check((P <> nil) and
        (P^ = '1'));
  P := GotoNextJsonItem(P, EndOfObject);
  Check(P <> nil);
  Check(EndOfObject = '}');
  for strict := false to true do
  begin
    check(IsValidJson('null', strict));
    check(IsValidJson('true', strict));
    check(not IsValidJson('true,', strict)); // expects a single value
    check(IsValidJson('false', strict));
    check(IsValidJson(' null', strict));
    check(IsValidJson(' true', strict));
    check(IsValidJson(' false', strict));
    check(IsValidJson('null  ', strict));
    check(IsValidJson('true  ', strict));
    check(IsValidJson('false  ', strict));
    check(IsValidJson('[]', strict));
    check(IsValidJson(' [] ', strict));
    check(IsValidJson(' []', strict));
    check(IsValidJson('[1]', strict));
    check(IsValidJson(' [2] ', strict));
    check(IsValidJson(' [3]', strict));
    check(IsValidJson(' [ [ ] ] ', strict));
    check(IsValidJson('[[]]', strict));
    check(IsValidJson('{}', strict));
    check(IsValidJson(' {} ', strict));
    check(IsValidJson(' {}', strict));
    check(IsValidJson('{"123":123.4e1}', strict));
    check(IsValidJson('{"a":1,b:2}', strict) = not strict);
    check(IsValidJson('{a:[{ }]}', strict) = not strict);
    check(IsValidJson('{123:123}', strict) = not strict);
    check(IsValidJson('{true:123}', strict) = not strict);
    // strict object member validation - issue #908
    check(IsValidJson('{"y":}', strict) = not strict);
    check(IsValidJson('{"y":,"z":1}', strict) = not strict);
    check(IsValidJson('[{"a":}]', strict) = not strict);
    check(IsValidJson('{"y"}', strict) = not strict);
    check(IsValidJson('{"a" "b"}', strict) = not strict);
    check(IsValidJson('{"a"  }', strict) = not strict);
    check(IsValidJson('{"a":  }', strict) = not strict);
    check(IsValidJson('{"a" : '#9#10#13', "b":1}', strict) = not strict);
    check(IsValidJson('{"a":{"b" : }}', strict) = not strict);
    check(IsValidJson('{:1}', strict) = not strict);
    check(IsValidJson('{"a":1,:2}', strict) = not strict);
    check(IsValidJson('{"a":1,:{}}', strict) = not strict);
    check(IsValidJson('{true :1}', strict) = not strict);
    check(IsValidJson('{false :2}', strict) = not strict);
    check(IsValidJson('{null :3}', strict) = not strict);
    check(IsValidJson('{true}', strict) = not strict);
    check(IsValidJson('{false}', strict) = not strict);
    check(IsValidJson('{null}', strict) = not strict);
    check(not IsValidJson('{"a":', strict));
    check(not IsValidJson('{"a" '#9#10#13, strict));
    check(IsValidJson('{"a":{},"b":[],"c":null,"d":false,"e":""}', strict));
    check(IsValidJson('{"":0,"a" '#9#10#13': '#9#10#13' true}', strict));
    check(IsValidJson('{"a" :[{"b":1}]}', strict));
    check(IsValidJson('{"a": {"b":2}}', strict));
    check(IsValidJson('{"a"' + RawUtf8OfChar(' ', 128) + ':' +
      RawUtf8OfChar(' ', 128) + '1}', strict));
    check(IsValidJson('{"a"' + RawUtf8OfChar(' ', 128) + '}',
      strict) = not strict);
    check(IsValidJson('{"a":' + RawUtf8OfChar(' ', 128) + '}',
      strict) = not strict);
    // keep the intentional tolerance of numbers and commas
    check(IsValidJson('{"a":1,}', strict));
    check(IsValidJson('{"a":1 2}', strict));
    check(IsValidJson('[1,]', strict));
    check(not IsValidJson(' { ', strict));
    check(not IsValidJson(' [ ', strict));
    check(not IsValidJson(' } ', strict));
    check(not IsValidJson(' ] ', strict));
    check(not IsValidJson(' {a:1},{b,2} ', strict));
    check(not IsValidJson('{ { [}}', strict));
    check(not IsValidJson('{ { []}', strict));
    check(not IsValidJson('{ [{ ]}}', strict));
    check(not IsValidJson('{ { []}}', strict));
    check(not IsValidJson('{ { }}', strict));
    check(not IsValidJson('nulle', strict));
    check(not IsValidJson('trye', strict));
    check(not IsValidJson(RawUtf8OfChar('[', 2000), strict));
    // some false positive content (fast but not perfect)
    check(IsValidJson('{"123":123.4e1.0}', strict)); 
    check(IsValidJson('[ -01001, ,- , , ,42.e]', strict));
  end;
  C2 := TCollTst.Create;
  Coll := TCollTst.Create;
  try
    U := ObjectToJson(Coll);
    check(IsValidJson(U));
    CheckEqual(U,
      '{"One":{"Color":0,"Length":0,"Name":""},"Coll":[],"Str":null}');
    Check(ObjectToJson(C2) = U);
    Coll.One.Name := 'test"\2';
    Coll.One.Color := 1;
    U := ObjectToJson(Coll);
    check(IsValidJson(U));
    CheckEqual(U,
      '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":[],"Str":null}');
    Check(JsonToObject(C2, pointer(U), Valid)^ = #0);
    Check(Valid);
    U := ObjectToJson(C2);
    check(IsValidJson(U));
    CheckEqual(U,
      '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":[],"Str":null}');
    Coll.Coll.Add.Color := 10;
    Coll.Coll.Add.Name := 'name';
    Check(Coll.Coll.Count = 2);
    U := ObjectToJson(Coll);
    check(IsValidJson(U));
    CheckEqual(U, '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":' +
      '[{"Color":10,"Length":0,"Name":""},{"Color":0,"Length":0,"Name":"name"}],"Str":null}');
    Check(JsonToObject(C2, pointer(U), Valid)^ = #0);
    Check(Valid);
    Check(C2.Coll.Count = 2);
    U := ObjectToJson(C2);
    check(IsValidJson(U));
    CheckEqual(U, '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":' +
      '[{"Color":10,"Length":0,"Name":""},{"Color":0,"Length":0,"Name":"name"}],"Str":null}');
    J := ObjectToJson(Coll, [woHumanReadable]);
    check(IsValidJson(U));
    CheckHash(J, $0AF4D135);
    CheckEqual(JsonReformat(J, jsonCompact), U);
    CheckEqual(JsonReformat(J, json5),
      '{'#10'  One: {'#10'    Color: 1,'#10'    Length: 0,'#10 +
      '    Name: "test\"\\2",'#10'  },'#10'  Coll: ['#10'    {'#10 +
      '      Color: 10,'#10'      Length: 0,'#10'      Name: "",'#10 +
      '    },'#10'    {'#10'      Color: 0,'#10'      Length: 0,'#10 +
      '      Name: "name",'#10'    },'#10'  ],'#10'  Str: null,'#10'}');
    CheckEqual(JsonReformat('{ "empty": {} }'),
      '{'#10#9'"empty": {'#10#9'}'#10'}');
    CheckEqual(JsonReformat('{ "empty": {} }', json5),
      '{'#10'  empty: {'#10'  },'#10'}');
    CheckEqual(JsonReformat('{ "empty": [] }', json5),
      '{'#10'  empty: ['#10'  ],'#10'}');
    U := ObjectToJson(Coll, [woStoreClassName]);
    check(IsValidJson(U));
    CheckEqual(U,
      '{"ClassName":"TCollTst","One":{"ClassName":"TCollTest","Color":1,' +
      '"Length":0,"Name":"test\"\\2"},"Coll":[{"ClassName":"TCollTest","Color":10,' +
      '"Length":0,"Name":""},{"ClassName":"TCollTest","Color":0,"Length":0,"Name":"name"}],"Str":null}');
    C2.Coll.Clear;
    Check(C2.Coll.Count = 0);
    Check(JsonToObject(C2, pointer(U), Valid)^ = #0);
    Check(Valid);
    Check(C2.Coll.Count = 2);
    U := ObjectToJson(C2);
    CheckEqual(U, '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":' +
      '[{"Color":10,"Length":0,"Name":""},{"Color":0,"Length":0,"Name":"name"}],"Str":null}');
    Rtti.RegisterClasses([TComplexNumber, TCollTst]);
    J := '{"ClassName":"TComplexNumber", "Real": 10.3, "Imaginary": 7.92 }';
    P := UniqueRawUtf8(J); // make local copy of source constant
    Comp := TComplexNumber(JsonToNewObject(P, Valid));
    if Check(Comp <> nil) then
    begin
      Check(Valid);
      Check(Comp.ClassType = TComplexNumber);
      CheckSame(Comp.Real, 10.3);
      CheckSame(Comp.Imaginary, 7.92);
      U := ObjectToJson(Comp, [woStoreClassName]);
      check(IsValidJson(U));
      CheckEqual(U, '{"ClassName":"TComplexNumber","Real":10.3,"Imaginary":7.92}');
      U := ObjectToJson(Comp, [woStoreClassName]);
      check(IsValidJson(U));
      CheckEqual(U, '{"ClassName":"TComplexNumber","Real":10.3,"Imaginary":7.92}');
      Comp.Free;
    end;
    Instance := Rtti.RegisterCollection(TMyCollection, TCollTest);
    TestMyColl(TMyCollection.Create(TCollTest));
    TestMyColl(TObject(Instance.ClassNewInstance) as TMyCollection);
    C2.Coll.Clear;
    U := ObjectToJson(C2);
    check(IsValidJson(U));
    CheckEqual(U,
      '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":[],"Str":null}');
    Coll.Coll.BeginUpdate;
    for i := 1 to 10000 do
      with Coll.Coll.Add do
      begin
        Color := i * 3;
        Length := i * 5;
        Name := Int32ToUtf8(i);
      end;
    Coll.Coll.EndUpdate;
    U := ObjectToJson(Coll.Coll);
    check(IsValidJson(U));
    CheckHash(U, $DB782098);
    C2.Coll.Clear;
    Check(JsonToObject(C2.fColl, pointer(U), Valid)^ = #0);
    Check(Valid);
    Check(C2.Coll.Count = Coll.Coll.Count);
    for i := 1 to C2.Coll.Count - 2 do
      with C2.Coll[i + 1] do
      begin
        Check(Color = i * 3);
        Check(Length = i * 5);
        Check(GetInteger(pointer(Name)) = i);
      end;
    U := ObjectToJson(Coll);
    check(IsValidJson(U));
    Check(length(U) = 443114);
    CheckHash(U, $B1BD5123);
    C2.One.Name := '';
    C2.Coll.Clear;
    Check(JsonToObject(C2, pointer(U), Valid)^ = #0);
    Check(Valid);
    Check(C2.Coll.Count = Coll.Coll.Count);
    U := ObjectToJson(C2);
    check(IsValidJson(U));
    Check(length(U) = 443114);
    CheckHash(U, $B1BD5123);
    for i := 1 to C2.Coll.Count - 2 do
      with C2.Coll[i + 1] do
      begin
        Check(Color = i * 3);
        Check(Length = i * 5);
        Check(GetInteger(pointer(Name)) = i);
      end;
    Coll.Coll.Clear;
    Coll.Str := TStringList.Create;
    Coll.Str.BeginUpdate;
    for i := 1 to 10000 do
      Check(Coll.Str.Add(IntToStr(i)) = i - 1);
    Coll.Str.EndUpdate;
    U := ObjectToJson(Coll);
    check(IsValidJson(U));
    CheckHash(U, $85926050);
    J := ObjectToJson(Coll, [woHumanReadable]);
    check(IsValidJson(J));
    U2 := JsonReformat(J, jsonCompact);
    check(IsValidJson(U2));
    Check(U2 = U);
    C2.Str := TStringList.Create;
    Check(JsonToObject(C2, pointer(U), Valid)^ = #0);
    Check(Valid);
    Check(C2.Str.Count = Coll.Str.Count);
    for i := 1 to C2.Str.Count do
      Check(StrToInt(C2.Str[i - 1]) = i);
    J := ObjectToJson(C2);
    check(IsValidJson(J));
    CheckHash(J, $85926050);
    C2.One.Color := 0;
    C2.One.Name := '';
    U := '{"One":{"Color":1,"Length":0,"Name":"test","Unknown":123},"Coll":[]}';
    Check(JsonToObject(C2, UniqueRawUtf8(U),
      Valid, nil, [jpoIgnoreUnknownProperty])^ = #0, 'Ignore unknown');
    Check(Valid);
    Check(C2.One.Color = 1);
    Check(C2.One.Name = 'test');
    C2.One.Color := 0;
    C2.One.Name := '';
    U := '{"One":{"Color":1,"Length":0,"wtf":{"one":1},"Name":"test",' +
      '"Unknown":123},"dummy":null,"Coll":[]}';
    check(IsValidJson(U));
    Check(JsonToObject(C2, UniqueRawUtf8(U), Valid, nil,
      [jpoIgnoreUnknownProperty])^ = #0, 'Ignore unknown');
    Check(Valid);
    Check(C2.One.Color = 1);
    Check(C2.One.Name = 'test');
    U := '{"One":{"Color":1,"Length":0,"Name":"test\"\\2},"Coll":[]}';
    P := JsonToObject(C2, UniqueRawUtf8(U), Valid);
    Check(IdemPChar(P, '}'), 'invalid JSON');
    Check(not Valid);
    U := '{"One":{"Color":1,"Length":0,"Name":"test\"\\2"},"Coll":[]';
    P := JsonToObject(C2, UniqueRawUtf8(U), Valid);
    Check(P = nil);
    Check(not Valid);
    U := '{"One":{"Color":,"Length":0,"Name":"test\"\\2"},"Coll":[]';
    Check(JsonToObject(C2, UniqueRawUtf8(U), Valid) = nil, 'invalid JSON');
    Check(not Valid);
    U := '{"Coll":[{"Color":1,"Length":0,"Name":"test"}],' +
      '"One":{"Color":2,"Length":0,"Name":"test2"}}';
    Check(JsonToObject(C2, UniqueRawUtf8(U), Valid, nil,
      [jpoIgnoreUnknownProperty])^ = #0, 'Ignore unknown');
    Check(Valid);
    Check(C2.One.Color = 2);
    Check(C2.One.Name = 'test2');
    Check(C2.Coll.Count = 1);
    Check(C2.Coll[0].Name = 'test');
    C2.One.Length := 10;
    J := ObjectToJson(C2);
    check(IsValidJson(J));
    CheckHash(J, $41281936);
    // (custom) dynamic array serialization
    TCollTstDynArrayTest; // first TFVs prop is serialized as binary+base64
    TRttiJson.RegisterCustomSerializer(TypeInfo(TFVs),
      TCollTstDynArray.FVReader, TCollTstDynArray.FVWriter);
    TCollTstDynArrayTest; // TFVs serialized with FVReader/FVWriter
    TRttiJson.RegisterCustomSerializer(TypeInfo(TFVs),
      TCollTstDynArray.FVReader2, TCollTstDynArray.FVWriter2);
    TCollTstDynArrayTest; // TFVs serialized with FVReader2/FVWriter2
    // (custom) class serialization
    TFileVersionTest(false);
    TRttiJson.RegisterCustomSerializerClass(TFileVersion,
      TCollTstDynArray.FVClassReader, TCollTstDynArray.FVClassWriter);
    TFileVersionTest(true);
    TRttiJson.UnRegisterCustomSerializerClass(TFileVersion);
    TFileVersionTest(false);
    MyItem := TCollTest.Create(nil);
    try
      MyItem.Length := 10;
      MyItem.Color := 20;
      MyItem.Name := 'ABC';
      J := ObjectToJson(MyItem);
      Check(IsValidJson(J));
      CheckEqual(J, '{"Color":20,"Length":10,"Name":"ABC"}');
      Rtti.ByClass[TCollTest].Props.NameChanges(['name', 'length'], ['n', 'len']);
      J := ObjectToJson(MyItem);
      Check(IsValidJson(J));
      CheckEqual(J, '{"Color":20,"len":10,"n":"ABC"}');
      J := ObjectToJson(C2);
      Check(IsValidJson(J));
      CheckHash(J, $FFBC77A, 'RegisterCustomSerializerFieldNames');
      TCollTstDynArrayTest;
      Rtti.ByClass[TCollTest].Props.NameChanges([], []);
      J := ObjectToJson(MyItem);
      CheckEqual(J, '{"Color":20,"Length":10,"Name":"ABC"}');
      J := ObjectToJson(C2);
      Check(IsValidJson(J));
      CheckHash(J, $41281936, 'unRegisterCustomSerializerFieldNames');
      TCollTstDynArrayTest;
      Rtti.ByClass[TCollTest].Props.NameChanges(['length'], ['']);
      J := ObjectToJson(MyItem);
      Check(IsValidJson(J));
      CheckEqual(J, '{"Color":20,"Name":"ABC"}', 'remove field');
      Rtti.ByClass[TCollTest].Props.NameChanges([], []);
      J := ObjectToJson(MyItem);
      Check(IsValidJson(J));
      CheckEqual(J, '{"Color":20,"Length":10,"Name":"ABC"}', 'back to default');
    finally
      MyItem.Free;
    end;
  finally
    C2.Free;
    Coll.Free;
  end;
  MyItem := TCollTest2.Create(nil);
  try
    J := ObjectToJson(MyItem);
    Check(IsValidJson(J));
    CheckEqual(J, '{"Color":0,"Length":0,"Name":"","New":null}', 'inherited');
    MyItem.Length := 10;
    MyItem.Color := 20;
    MyItem.Name := 'ABC';
    J := ObjectToJson(MyItem);
    Check(IsValidJson(J));
    CheckEqual(J, '{"Color":20,"Length":10,"Name":"ABC","New":null}');
    TCollTest2(MyItem).New := TCollTest.Create(nil);
    J := ObjectToJson(MyItem);
    Check(IsValidJson(J));
    CheckEqual(J, '{"Color":20,"Length":10,"Name":"ABC",' +
      '"New":{"Color":0,"Length":0,"Name":""}}');
    TCollTest2(MyItem).New.Free; // manual memory management
  finally
    MyItem.Free;
  end;
  // test RTTI definition from text
  Parser := TRttiCustom.CreateFromText('Int: double');
  Check(Parser.Props.Count = 1);
  Check(Parser.Props.List[0].Name = 'Int');
  Check(Parser.Props.List[0].Value.Parser = ptDouble);
  Parser.Free; // should be released by caller (not registered in Rtti list)
  Parser := TRttiCustom.CreateFromText(
    'A , B,C  : integer; D: RawUtf8');
  Check(Parser.Props.Count = 4);
  ABCD;
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B,C: integer; D: RawUtf8; E: record E1,E2: double; end;');
  Check(Parser.Props.Count = 5);
  ABCDE(ptRecord);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B: integer; C: integer; D: RawUtf8; E: array of record E1,E2: double; end;');
  Check(Parser.Props.Count = 5);
  ABCDE(ptDynArray);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B,C integer D RawUtf8 E{E1,E2 double}');
  Check(Parser.Props.Count = 5);
  ABCDE(ptRecord);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B,C: integer, D: RawUtf8, E{E1: double, E2: double}');
  Check(Parser.Props.Count = 5);
  ABCDE(ptRecord);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B,C integer D:RawUtf8 E[E1,E2:double]');
  Check(Parser.Props.Count = 5);
  ABCDE(ptDynArray);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B,C integer D RawUtf8 E[E1,E2 double] F: string');
  Check(Parser.Props.Count = 6);
  ABCDE(ptDynArray);
  Check(Parser.Props.List[5].Name = 'F');
  Check(Parser.Props.List[5].Value.Parser = ptString);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText(
    'A,B,C integer D RawUtf8 E[E1,E2 double] F: array of string');
  Check(Parser.Props.Count = 6);
  ABCDE(ptDynArray);
  Check(Parser.Props.List[5].Name = 'F');
  Check(Parser.Props.List[5].Value.Parser = ptDynArray);
  Check(Parser.Props.List[5].Value.ArrayRtti.Props.Count = 0);
  Check(Parser.Props.List[5].Value.ArrayRtti.Parser = ptString);
  Parser.Free;
  Parser := TRttiCustom.CreateFromText('A,B,C integer D RawUtf8 ' +
    'E[E1:{E1A:integer E1B:tdatetime E1C TDatetimeMS}E2 double]');
  Check(Parser.Props.Count = 5);
  ABCD;
  with Parser.Props.List[4] do
  begin
    Check(Name = 'E');
    Check(Value.Parser = ptDynArray);
    Check(Value.ArrayRtti.Props.Count = 2);
    Check(Value.ArrayRtti.Props.List[0].Name = 'E1');
    Check(Value.ArrayRtti.Props.List[0].Value.Parser = ptRecord);
    with Value.ArrayRtti.Props.List[0].Value.Props do
    begin
      Check(Count = 3);
      Check(List[0].Name = 'E1A');
      Check(List[0].Value.Parser = ptInteger);
      Check(List[1].Name = 'E1B');
      Check(List[1].Value.Parser = ptDateTime);
      Check(List[2].Name = 'E1C');
      Check(List[2].Value.Parser = ptDateTimeMS);
    end;
    Check(Value.ArrayRtti.Props.List[1].Name = 'E2');
    Check(Value.ArrayRtti.Props.List[1].Value.Parser = ptDouble);
  end;
  Parser.Free;

  {$ifdef HASEXTRECORDRTTI}
  // test JSON serialization defined by Enhanced RTTI available since Delphi 2010
  TestJSONSerialization;
  {$endif HASEXTRECORDRTTI}
  // test TJsonRecordTextDefinition JSON serialization
  Rtti.RegisterFromText([
    TypeInfo(TSubAB),                      __TSubAB,
    TypeInfo(TSubCD),                      __TSubCD,
    TypeInfo(TAggregate),                  __TAggregate,
    TypeInfo(TTestCustomJsonRecord),       __TTestCustomJsonRecord,
    TypeInfo(TTestCustomJsonMixed),        __TTestCustomJsonMixed,
    TypeInfo(TTestCustomJsonArray),        __TTestCustomJsonArray,
    TypeInfo(TTestCustomJsonArraySimple),  __TTestCustomJsonArraySimple,
    TypeInfo(TTestCustomJsonArrayVariant), __TTestCustomJsonArrayVariant,
    TypeInfo(TEntry),                      __TEntry]);
  TestJSONSerialization;
  TestJSONSerialization; // test twice for safety
  Rtti.RegisterFromText(TypeInfo(TEntry), '');
  Rtti.RegisterFromText(TypeInfo(TSubAB), '');
  Rtti.RegisterFromText(TypeInfo(TSubCD), '');
  Rtti.RegisterFromText(TypeInfo(TAggregate), '');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonRecord), '');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonMixed), '');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonArray), '');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonArrayVariant), '');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonArraySimple), '');

  {$ifdef HASEXTRECORDRTTI}
  // test JSON serialization defined by Enhanced RTTI
  TestJSONSerialization;
  {$endif HASEXTRECORDRTTI}

  // tests parsing options
  Parser := Rtti.RegisterFromText(
    TypeInfo(TTestCustomJsonRecord), __TTestCustomJsonRecord);
  U := RecordSaveJson(JR2, TypeInfo(TTestCustomJsonRecord));
  Check(IsValidJson(U));
  CheckEqual(U, '{"A":0,"B":0,"C":0,"D":"","E":{"E1":0,"E2":0},"F":null}');
  U := RecordSaveJson(JR, TypeInfo(TTestCustomJsonRecord));
  Check(IsValidJson(U));
  CheckEqual(U, '{"A":10,"B":0,"C":0,"D":"**","E":{"E1":0,"E2":0},"F":"1899-12-31"}');
  U := '{"B":0,"C":0,"A":10,"D":"**","E":{"E1":0,"E2":20}}';
  JR2.A := 100;
  JR2.F := 10;
  RecordLoadJsonInPlace(JR2, UniqueRawUtf8(U), TypeInfo(TTestCustomJsonRecord));
  Check(JR2.A = 10);
  Check(JR2.D = '**');
  Check(JR2.E.E2 = 20);
  Check(JR2.F = 10);
  TRttiJson(Parser).IncludeReadOptions := JSONPARSER_TOLERANTOPTIONS;
  U := '{ "A" : 1 , "B" : 2 , "C" : 3 , "D" : "A" , "tobeignored":null,"E": '#13#10 +
       '{ "E1" : 4, "E2" : 5 } , "tbi" : { "b" : 0 } }';
  RecordLoadJsonInPlace(JR2, UniqueRawUtf8(U), TypeInfo(TTestCustomJsonRecord));
  Check(JR2.A = 1);
  Check(JR2.D = 'A');
  Check(JR2.E.E1 = 4);
  Check(JR2.E.E2 = 5);
  Check(JR2.F = 10);
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonRecord), '');

  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonArrayWithoutF),
    copy(__TTestCustomJsonArray, 1, PosEx(']', __TTestCustomJsonArray)));
  U := RecordSaveJson(JA2, TypeInfo(TTestCustomJsonArrayWithoutF));
  Check(IsValidJson(U));
  CheckEqual(U,
    '{"A":100,"B":0,"C":0,"D":null,"E":[{"E1":1,"E2":"2"},{"E1":3,"E2":"4"}]}');
  Finalize(JA);
  FillCharFast(JA, SizeOf(JA), 0);
  RecordLoadJsonInPlace(JA, pointer(U), TypeInfo(TTestCustomJsonArrayWithoutF));
  Check(JA.A = 100);
  Check(JA.D = '');
  U := RecordSaveJson(JA, TypeInfo(TTestCustomJsonArrayWithoutF));
  Check(IsValidJson(U));
  Check(length(JA.E) = 2);
  CheckEqual(U,
    '{"A":100,"B":0,"C":0,"D":null,"E":[{"E1":1,"E2":"2"},{"E1":3,"E2":"4"}]}');
  JA.D := '1234';
  U := RecordSaveJson(JA, TypeInfo(TTestCustomJsonArrayWithoutF));
  Check(IsValidJson(U));
  Check(length(JA.E) = 2);
  Finalize(JA);
  FillCharFast(JA, SizeOf(JA), 0);
  RecordLoadJsonInPlace(JA, pointer(U), TypeInfo(TTestCustomJsonArrayWithoutF));
  Check(length(JA.E) = 2);
  Check(JA.D = '1234');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJsonArrayWithoutF), '');

  // may have been downloaded+unzipped from process-ref.zip in Setup
  discogsJson := DownloadFile(
    'https://api.discogs.com/artists/45/releases?page=1&per_page=100',
    discogsFileName);
  Check(IsValidJson(discogsJson), 'discogsJson');

  // may have been downloaded+unzipped from process-ref.zip in Setup
  zendframeworkJson := DownloadFile(
    'https://api.github.com/users/zendframework/repos',
    zendframeworkFileName);
  Check(IsValidJson(zendframeworkJson), 'zendJson');

  TestGit([jpoIgnoreUnknownProperty], []);
  TestGit([jpoIgnoreUnknownProperty], [woHumanReadable]);

  U := RecordSaveJson(Trans, TypeInfo(TTestCustomJson2));
  Check(IsStringJson(pointer(U)), 'bin rec1');
  TRttiJson.RegisterFromText(TypeInfo(TTestCustomJson2Title),
    __TTestCustomJson2Title, [], [woHumanReadable]);
  TRttiJson.RegisterFromText(TypeInfo(TTestCustomJson2), __TTestCustomJson2, [],
    [woHumanReadable]);
  FillCharFast(Trans, SizeOf(Trans), 0);
  U := RecordSaveJson(Trans, TypeInfo(TTestCustomJson2));
  Check(IsValidJson(U));
  CheckEqual(U, #10'{'#10#9'"Transactions": '#10#9'['#10#9']'#10'}');
  for i := 1 to 10 do
  begin
    U :=
      '{"transactions":[{"TRTYPE":"INCOME","TRDATE":"2013-12-09 02:30:04","TRAA":"1.23",' +
      '"TRCAT1":{"TITYPE":"C1","TIID":"1","TICID":"","TIDSC30":"description1","TIORDER":"0","TIDEL":"false"},' +
      '"TRCAT2":{"TITYPE":"C2","TIID":"2","TICID":"","TIDSC30":"description2","TIORDER":"0","TIDEL":"false"},' +
      '"TRCAT3":{"TITYPE":"C3","TIID":"3","TICID":"","TIDSC30":"description3","TIORDER":"0","TIDEL":"false"},' +
      '"TRRMK":"Remark",' +
      '"TRACID":{"TITYPE":"AC","TIID":"4","TICID":"","TIDSC30":"account1","TIORDER":"0","TIDEL":"false"}}]}';
    TestTrans;
    U := RecordSaveJson(Trans, TypeInfo(TTestCustomJson2));
    TestTrans;
  end;
  U := RecordSaveJson(Trans, TypeInfo(TTestCustomJson2));
  {$ifdef HASCODEPAGE}
  CheckEqual(GetCodePage(U), CP_UTF8);
  {$endif HASCODEPAGE}
  FileFromString(U, WorkDir + 'transactions.json');
  SaveJson(Trans, TypeInfo(TTestCustomJson2), [twoNonExpandedArrays], U);
  {$ifdef HASCODEPAGE}
  CheckEqual(GetCodePage(U), CP_UTF8);
  {$endif HASCODEPAGE}
  TestTrans;
  Rtti.RegisterFromText(TypeInfo(TTestCustomJson2Title), '');
  Rtti.RegisterFromText(TypeInfo(TTestCustomJson2), '');
  U := RecordSaveJson(Trans, TypeInfo(TTestCustomJson2));
  Check(IsStringJson(pointer(U)), 'bin rec2');
  TestTrans;

  Parser := TRttiJson.RegisterFromText(TypeInfo(TTestCustomDiscogs),
    __TTestCustomDiscogs, [jpoIgnoreUnknownProperty], []);
  FillCharFast(Disco, SizeOf(Disco), 0);
  CheckEqual(PtrUInt(@Disco.releases) - PtrUInt(@Disco), 3 * SizeOf(integer));
  Check(SizeOf(Disco.releases[0]) = 5 * SizeOf(Pointer) + 2 * SizeOf(integer));
  Check(SizeOf(Disco) = SizeOf(Pointer) + 3 * SizeOf(integer));
  U := RecordSaveJson(Disco, TypeInfo(TTestCustomDiscogs));
  CheckEqual(U, '{"pagination":{"per_page":0,"items":0,"page":0},"releases":[]}');
  U := JsonReformat(discogsJson, jsonCompact);
  Check(IsValidJson(U));
  Check(JsonReformat(JsonReformat(discogsJson, jsonHumanReadable), jsonCompact) = U);
  Check(JsonReformat(JsonReformat(discogsJson, jsonUnquotedPropName), jsonCompact) = U);
  Check(JsonReformat(JsonReformat(U, jsonUnquotedPropName), jsonCompact) = U);
  U := JsonReformat(discogsJson, jsonNoEscapeUnicode); // YAML normalizes as UTF-8
  y := JsonToYaml(U);
  FileFromString(y, WorkDir + 'discogs.yaml');
  CheckEqual(YamlToJson(y), U, 'discogs.yaml');
  RecordLoadJsonInPlace(Disco, pointer(discogsJson), TypeInfo(TTestCustomDiscogs));
  Check(length(Disco.releases) <= Disco.pagination.items);
  for i := 0 to high(Disco.Releases) do
    Check(Disco.Releases[i].id > 0);
  TRttiJson(Parser).IncludeWriteOptions := [woHumanReadable];
  U := RecordSaveJson(Disco, TypeInfo(TTestCustomDiscogs));
  {$ifdef HASCODEPAGE}
  CheckEqual(GetCodePage(U), CP_UTF8);
  {$endif HASCODEPAGE}
  Check(IsValidJson(U));
  Check(IsValidUtf8(U));
  Check(IsValidUtf8Small(U));
  FileFromString(U, WorkDir + 'discoExtract.json');
  TRttiJson(Parser).IncludeWriteOptions := [];
  SaveJson(Disco, TypeInfo(TTestCustomDiscogs), [twoNonExpandedArrays], U);
  {$ifdef HASCODEPAGE}
  CheckEqual(GetCodePage(U), CP_UTF8);
  {$endif HASCODEPAGE}
  Check(IsValidJson(U));
  Check(IsValidUtf8(U)); 
  Check(IsValidUtf8Small(U));
  FileFromString(U, WorkDir + 'discoExtractNonExp.json');
  FillCharFast(Disco2, SizeOf(Disco), 0);
  RecordLoadJsonInPlace(Disco2, pointer(U), TypeInfo(TTestCustomDiscogs));
  Check(RecordEquals(Disco, Disco2, TypeInfo(TTestCustomDiscogs)), 'disco2');
  Finalize(Disco2);
  Finalize(Disco);
  FillCharFast(Disco, SizeOf(Disco), 0);
  U := '{"pagination":{"per_page":1},"releases":[{"title":"TEST","id":10}]}';
  Check(IsValidJson(U));
  RecordLoadJsonInPlace(Disco, UniqueRawUtf8(U), TypeInfo(TTestCustomDiscogs));
  Check(Disco.pagination.per_page = 1);
  Check(Disco.pagination.page = 0);
  if Check(length(Disco.releases) = 1) then
  begin
    Check(Disco.releases[0].title = 'TEST');
    Check(Disco.releases[0].id = 10);
  end;
  Finalize(Disco);
  FillCharFast(Disco, SizeOf(Disco), 0);
  U := '{"pagination":{},"releases":[{"Id":10},{"TITle":"blabla"}]}';
  Check(IsValidJson(U));
  RecordLoadJsonInPlace(Disco, UniqueRawUtf8(U), TypeInfo(TTestCustomDiscogs));
  Check(Disco.pagination.per_page = 0);
  Check(Disco.pagination.page = 0);
  if Check(length(Disco.releases) = 2) then
  begin
    Check(Disco.releases[0].title = '');
    Check(Disco.releases[0].id = 10);
    Check(Disco.releases[1].title = 'blabla');
    Check(Disco.releases[1].id = 0);
  end;
  U := '{"pagination":{"page":1},"releases":[{"title":"abc","id":2}]}';
  Check(IsValidJson(U));
  RecordLoadJsonInPlace(Disco, UniqueRawUtf8(U), TypeInfo(TTestCustomDiscogs));
  Check(Disco.pagination.per_page = 0);
  Check(Disco.pagination.page = 1);
  if Check(length(Disco.releases) = 1) then
  begin
    Check(Disco.releases[0].title = 'abc');
    Check(Disco.releases[0].id = 2);
  end;
  Rtti.RegisterFromText(TypeInfo(TTestCustomDiscogs), '');
  SetString(U, PAnsiChar('true'#0'footer,'), 12);
  info.Json := pointer(U);
  info.GetJsonField;
  Check(IdemPChar(info.Value, 'TRUE'));
  Check((info.Json <> nil) and
        (info.Json^ = #0));
  CheckEqual(U, 'true'#0'footer,', '3cce80e8df');
  // validates RawJson (custom) serialization
  Enemy := TEnemy.Create;
  try
    U := ObjectToJson(Enemy);
    Check(IsValidJson(U));
    CheckEqual(U,
      '{"Enabled":false,"Name":"","Offense":{"damage":{"min":0,"max":0},' +
      '"attackspeed":{"min":0,"max":0}}}', 'RawJson');
    Enemy.Off.Damage.Min := 10;
    Enemy.Off.AttackSpeed.Max := 100;
    U := ObjectToJson(Enemy);
    Check(IsValidJson(U));
    CheckEqual(U,
      '{"Enabled":false,"Name":"","Offense":{"damage":{"min":10,"max":0},' +
      '"attackspeed":{"min":0,"max":100}}}');
    FillcharFast(Enemy.Off, SizeOf(Enemy.Off), 0);
    check(Enemy.Off.Damage.Min = 0);
    check(Enemy.Off.AttackSpeed.Max = 0);
    JsonToObject(Enemy, pointer(U), Valid);
    check(Valid);
    check(Enemy.Off.Damage.Min = 10);
    check(Enemy.Off.AttackSpeed.Max = 100);
  finally
    Enemy.Free;
  end;
end;

{
  Some numbers on Delphi XE8 + Windows 7 32-bit - taken with mORMot 2 at 7/27/21

   - JSON benchmark: 100,369 assertions passed  3.04s
      StrLen() in 883us, 21.6 GB/s
      IsValidUtf8(RawUtf8) in 8.88ms, 2.1 GB/s
      IsValidUtf8(PUtf8Char) in 9.85ms, 1.9 GB/s
      IsValidJson(RawUtf8) in 28.91ms, 678 MB/s
      IsValidJson(PUtf8Char) in 27.04ms, 725 MB/s
      JsonArrayCount(P) in 26.61ms, 736.6 MB/s
      JsonArrayCount(P,PMax) in 21.94ms, 893.6 MB/s
      JsonObjectPropCount() in 10.54ms, 1 GB/s
      TDocVariant in 117.44ms, 166.9 MB/s
      TDocVariant dvoInternNames in 175.67ms, 111.6 MB/s
      TOrmTableJson GetJsonValues in 23.78ms, 362.6 MB/s (write)
      TOrmTableJson expanded in 39.49ms, 496.4 MB/s
      TOrmTableJson not expanded in 24.52ms, 351.6 MB/s
      DynArrayLoadJson in 59ms, 332.3 MB/s
      Delphi JSON in 338.73ms, 5.7 MB/s
      JsonDataObjects in 190.11ms, 103.1 MB/s
      SuperObject in 55.49ms, 35.3 MB/s
      X-SuperObject in 627.30ms, 1.5 MB/s
      Grijjy in 35.85ms, 54.6 MB/s
      dwsJSON in 20.21ms, 97 MB/s
      WinSoft WinJson in 70.88ms, 27.6 MB/s

  Some numbers on FPC 3.2 + Linux x86_64:

  - JSON benchmark: 100,299 assertions passed  810.30ms
     StrLen() in 820us, 23.3 GB/s
     IsValidUtf8(RawUtf8) in 1.46ms, 13 GB/s
     IsValidUtf8(PUtf8Char) in 2.23ms, 8.5 GB/s
     IsValidJson(RawUtf8) in 27.23ms, 719.8 MB/s
     IsValidJson(PUtf8Char) in 25.87ms, 757.6 MB/s
     JsonArrayCount(P) in 25.26ms, 775.9 MB/s
     JsonArrayCount(P,PMax) in 25.04ms, 783 MB/s
     JsonObjectPropCount() in 8.40ms, 1.3 GB/s
     TDocVariant in 118.81ms, 165 MB/s
     TDocVariant dvoInternNames in 145.08ms, 135.1 MB/s
     TOrmTableJson GetJsonValues in 22.88ms, 376.8 MB/s (write)
     TOrmTableJson expanded in 36.56ms, 536.1 MB/s
     TOrmTableJson not expanded in 19.57ms, 440.4 MB/s
     DynArrayLoadJson in 59.14ms, 331.4 MB/s
     fpjson in 79.36ms, 24.7 MB/s
     jsontools in 51.41ms, 38.1 MB/s
     SuperObject in 187.79ms, 10.4 MB/s

  - Test is to parse our 1 MB People.json array of 8227 TOrmPeople objects,
    so jpoDynArrayGuessCount is actually slightly slower.
  - IsValidUtf8() has very efficient AVX2 asm on FPC + x86_64.
  - TDocVariant dvoInternNames will recognize and intern the nested object
    field names, so memory consumption is likely to be reduced and unfragmented.
  - DynArrayLoadJson() parses the JSON directly into a dynamic array of records
    using our cached RTTI, so memory consumption will be as low as possible,
    and performance is 100 times faster than the Delphi RTL library.
  - Most libraries claim they are "fast" but actually they are just faster than
    Delphi JSON which is (dead) slow. So only JsonDataObject and dwsJSON could
    claim to be optimized. fpjson is not so bad. And mORMot 2 flies for sure.
}

procedure TTestCoreProcess.JSONBenchmark;
const
  ITER = 20;
  ONLYLOG = false;
var
  people, sample, notexpanded, j0, j1, j2, j3, y: RawUtf8;
  peoples: string;
  peoplehash: cardinal;
  P: PUtf8Char;
  count, len, lenw, lennexp, i, c, interned: integer;
  dv: TDocVariantData;
  table: TOrmTableJson;
  timer: TPrecisionTimer;
  rec: TRecordPeopleDynArray;
  objarr: TOrmPeopleObjArray;
  {$ifdef JSONBENCHMARK_FPJSON}
  fpjson: TJSONData;
  {$endif JSONBENCHMARK_FPJSON}
  {$ifdef JSONBENCHMARK_JSONTOOLS}
  jt: TJsonNode;
  {$endif JSONBENCHMARK_JSONTOOLS}
  {$ifdef JSONBENCHMARK_DELPHIJSON}
  djson: system.json.TJSONValue;
  {$endif JSONBENCHMARK_DELPHIJSON}
  {$ifdef JSONBENCHMARK_JDO}
  jdo: JsonDataObjects.TJsonBaseObject;
  {$endif JSONBENCHMARK_JDO}
  {$ifdef JSONBENCHMARK_SO}
  so: superobject.ISuperObject;
  s: supertypes.SOString;
  {$endif JSONBENCHMARK_SO}
  {$ifdef JSONBENCHMARK_XSO}
  xso: xsuperobject.ISuperArray;
  {$endif JSONBENCHMARK_XSO}
  {$ifdef JSONBENCHMARK_GRIJJY}
  g: TgoBsonArray;
  {$endif JSONBENCHMARK_GRIJJY}
  {$ifdef JSONBENCHMARK_DWS}
  dws: TdwsJSONValue;
  {$endif JSONBENCHMARK_DWS}
  {$ifdef JSONBENCHMARK_WSFT}
  ws: WinJson.TJson;
  {$endif JSONBENCHMARK_WSFT}
  {$ifdef JSONBENCHMARK_LGENERICS}
  lg: lgJson.TJsonNode;
  {$endif JSONBENCHMARK_LGENERICS}
begin
  people := StringFromFile(WorkDir + 'People.json');
  if people = '' then
    exit; // need to run at least once the ORM tests
  len := length(people);
  check(len > 800000, 'unexpected people.json');
  Utf8ToStringVar(people, peoples); // convert to UTF-8 once
  timer.Start;
  for i := 1 to ITER do
    Check(StrLen(pointer(people)) = len);
  len := len * ITER;
  NotifyTestSpeed('StrLen()', 0, len, @timer, ONLYLOG);
  lenw := 0;
  while PWordArray(pointer(people))[lenw] <> 0 do
    inc(lenw);
  timer.Start;
  for i := 1 to ITER do
    CheckEqual(StrLenW(pointer(people)), lenw);
  NotifyTestSpeed('StrLenW()', 0, len, @timer, ONLYLOG);
  timer.Start;
  for i := 1 to ITER do
    Check(IsValidUtf8(people));
  NotifyTestSpeed('IsValidUtf8(RawUtf8)', 0, len, @timer, ONLYLOG);
  timer.Start;
  for i := 1 to ITER do
    Check(IsValidUtf8Ptr(pointer(people)));
  NotifyTestSpeed('IsValidUtf8(PUtf8Char)', 0, len, @timer, ONLYLOG);
  {$ifdef ASMX64AVX1}
  if cpuHaswell in X64CpuFeatures then
  begin
    timer.Start;
    for i := 1 to ITER do
      Check(IsValidUtf8Pas(pointer(people), length(people)));
    NotifyTestSpeed('IsValidUtf8Pas(RawUtf8)', 0, len, @timer, ONLYLOG);
  end;
  {$endif ASMX64AVX1}
  timer.Start;
  for i := 1 to ITER do
    Check(IsValidJson(people));
  NotifyTestSpeed('IsValidJson(RawUtf8)', 0, len, @timer, ONLYLOG);
  timer.Start;
  for i := 1 to ITER do
    Check(IsValidJsonBuffer(pointer(people)));
  NotifyTestSpeed('IsValidJson(PUtf8Char)', 0, len, @timer, ONLYLOG);
  P := @people[2]; // point just after initial '[' for JsonArrayCount
  count := JsonArrayCount(P);
  check(count > 8200); // = 8227 in current People.json ORM tests file
  c := -(count * ITER); // -c to hide the trailing count number
  i := JsonArrayCount(P, P + 10000);
  check(i < 0);
  check(abs(i) < count);
  timer.Start;
  for i := 1 to ITER do
    CheckEqual(JsonArrayCount(P), count);
  NotifyTestSpeed('JsonArrayCount(P)', c, len, @timer, ONLYLOG);
  timer.Start;
  for i := 1 to ITER do
    CheckEqual(JsonArrayCount(P, P + length(people)), count);
  NotifyTestSpeed('JsonArrayCount(P,PMax)', c, len, @timer, ONLYLOG);
  timer.Start;
  for i := 1 to ITER * 5000 do
    CheckEqual(JsonObjectPropCount(P + 3), 6, 'first TOrmPeople object');
  NotifyTestSpeed('JsonObjectPropCount()', 0, ITER * 5000 * 119, @timer, ONLYLOG);
  timer.Start;
  for i := 1 to ITER do
    j0 := JsonReformat(people, jsonUnquotedPropNameCompact);
  NotifyTestSpeed('Reformat jsonUnquotedPropNameCompact', 0, len, @timer, ONLYLOG);
  Check(length(j0) <> 0);
  timer.Start;
  for i := 1 to ITER do
    j0 := JsonReformat(people, jsonHumanReadable);
  NotifyTestSpeed('Reformat jsonHumanReadable', 0, len, @timer, ONLYLOG);
  Check(length(j0) > length(people));
  timer.Start;
  for i := 1 to ITER do
    j0 := JsonReformat(people, json5);
  NotifyTestSpeed('Reformat JSON5', 0, len, @timer, ONLYLOG);
  Check(length(j0) > length(people));
  timer.Start;
  for i := 1 to ITER do
    j0 := JsonReformat(people, jsonH);
  NotifyTestSpeed('Reformat Hjson', 0, len, @timer, ONLYLOG);
  Check(length(j0) > length(people));
  timer.Start;
  for i := 1 to ITER do
    j0 := JsonReformat(people, jsonMorml);
  NotifyTestSpeed('Reformat morml', 0, len, @timer, ONLYLOG);
  Check(length(j0) < length(people));
  y := JsonToYaml(people);
  Check(y <> '', 'json2yaml');
  timer.Start;
  for i := 1 to 5 do
    j1 := YamlToJson(y);
  NotifyTestSpeed('Yaml to Json', 0, length(y) * 5, @timer, ONLYLOG);
  Check(length(j1) < length(people));
  CheckEqual(JsonToYaml(j1), y);
  dv.InitJson(people);
  peoplehash := Hash32(dv.ToJson);
  dv.Clear; // to reuse dv
  interned := DocVariantType.InternNames.Count;
  timer.Start;
  for i := 1 to ITER do
  begin
    dv.InitJson(people, JSON_FAST);
    CheckEqual(dv.count, count);
    dv.Clear; // to reuse dv
  end;
  NotifyTestSpeed('TDocVariant', c, len, @timer, ONLYLOG);
  // TDocVariant in 726.51ms i.e. 2.1M/s, 269.8 MB/s (Core i5 13400 FPC x86_64)
  timer.Start;
  for i := 1 to ITER do
  begin
    dv.InitJson(people, JSON_FAST + [dvoJsonParseDoNotGuessCount]);
    CheckEqual(dv.count, count);
    dv.Clear; // to reuse dv
  end;
  NotifyTestSpeed('TDocVariant no guess', c, len, @timer, ONLYLOG);
  // TDocVariant no guess in 691.16ms i.e. 2.2M/s, 283.6 MB/s
  CheckEqual(DocVariantType.InternNames.Count, interned, 'no intern');
  DocVariantType.InternNames.Clean;
  CheckEqual(DocVariantType.InternNames.Count, 0, 'clean');
  timer.Start;
  for i := 1 to ITER do
  begin
    dv.InitJson(people, JSON_FAST + [dvoInternNames]);
    Check(dv.count = count);
    dv.Clear; // to reuse dv
  end;
  NotifyTestSpeed('TDocVariant dvoIntern', c, len, @timer, ONLYLOG);
  // TDocVariant dvoIntern in 695.79ms i.e. 2.2M/s, 281.8 MB/s
  CheckEqual(DocVariantType.InternNames.Count - interned, 6, 'intern');
  CheckEqual(DocVariantType.InternNames.Clean, 6, 'clean');
  CheckEqual(DocVariantType.InternNames.Count, interned, 'cleaned');
  table := TOrmTableJson.Create('', people);
  try
    CheckEqual(table.RowCount, count);
    timer.Start;
    for i := 1 to ITER do
    begin
      notexpanded := table.GetJsonValues({expand=}false, 0, 65536);
      lennexp := length(notexpanded);
      Check(lennexp < length(people), 'notexpanded');
    end;
    NotifyTestSpeed('TOrmTableJson save', c, lennexp * ITER, @timer, ONLYLOG);
    {$ifdef HASCODEPAGE}
    CheckEqual(GetCodePage(notexpanded), CP_UTF8);
    {$endif HASCODEPAGE}
    // TOrmTableJson save in 104.15ms i.e. 15M/s, 828.1 MB/s
  finally
    table.Free;
  end;
  timer.Start;
  for i := 1 to ITER do
  begin
    table := TOrmTableJson.Create('', people);
    try
      CheckEqual(table.RowCount, count);
    finally
      table.Free;
    end;
  end;
  NotifyTestSpeed('TOrmTableJson exp', c, len, @timer, ONLYLOG);
  // TOrmTableJson exp in 164.82ms i.e. 9.5M/s, 1.1 GB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    table := TOrmTableJson.Create('', notexpanded);
    try
      CheckEqual(table.RowCount, count);
    finally
      table.Free;
    end;
  end;
  NotifyTestSpeed('TOrmTableJson not exp', c, lennexp * ITER, @timer, ONLYLOG);
  // TOrmTableJson not exp in 89.90ms i.e. 17.4M/s, 0.9 GB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(dv.InitArrayFromResults(people));
    CheckEqual(dv.count, count);
    dv.Clear; // to reuse dv
  end;
  NotifyTestSpeed('TDocVariant FromResults exp', c, len, @timer, ONLYLOG);
  // TDocVariant FromResults exp in 311.52ms i.e. 5M/s, 629.4 MB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(dv.InitArrayFromResults(notexpanded));
    CheckEqual(dv.count, count);
    dv.Clear; // to reuse dv
  end;
  NotifyTestSpeed('TDocVariant FromResults not exp', c, lennexp * ITER, @timer, ONLYLOG);
  // TDocVariant FromResults not exp in 242.29ms i.e. 6.4M/s, 355.9 MB/s
  Check(dv.InitArrayFromResults(people));
  CheckHash(dv.ToJson, peoplehash, 'dv.ToJson1');
  dv.Clear; // to reuse dv
  Check(dv.InitArrayFromResults(notexpanded));
  CheckHash(dv.ToJson, peoplehash, 'dv.ToJson2');
  dv.Clear; // to reuse dv
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(DynArrayLoadJson(rec, people, TypeInfo(TRecordPeopleDynArray)));
    CheckEqual(length(rec), count);
  end;
  NotifyTestSpeed('DynArrayLoadJson exp no guess', c, len, @timer, ONLYLOG);
  // DynArrayLoadJson exp no guess in 303.41ms i.e. 5.1M/s, 646.2 MB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(DynArrayLoadJson(rec, people, TypeInfo(TRecordPeopleDynArray),
      {opt=}nil, {tolerant=}true, {int=}nil, {guess=}true));
    CheckEqual(length(rec), count);
  end;
  NotifyTestSpeed('DynArrayLoadJson exp guess', c, len, @timer, ONLYLOG);
  // DynArrayLoadJson exp guess in 313.06ms i.e. 5M/s, 626.3 MB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(DynArrayLoadJson(rec, notexpanded, TypeInfo(TRecordPeopleDynArray)));
    CheckEqual(length(rec), count);
  end;
  NotifyTestSpeed('DynArrayLoadJson non exp', c, lennexp * ITER, @timer, ONLYLOG);
  // DynArrayLoadJson non exp in 221.33ms i.e. 7M/s, 389.6 MB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(DynArrayLoadJson(objarr, people, TypeInfo(TOrmPeopleObjArray)));
    Check(length(objarr) = count);
    //FileFromString(DynArraySaveJson(objarr, TypeInfo(TOrmPeopleObjArray)), WorkDir + 'objarray.json');
    ObjArrayClear(objarr);
  end;
  NotifyTestSpeed('TOrmPeopleObjArray exp', c, len, @timer, ONLYLOG);
  // TOrmPeopleObjArray exp in 421.65ms i.e. 3.7M/s, 465 MB/s
  timer.Start;
  for i := 1 to ITER do
  begin
    Check(DynArrayLoadJson(objarr, notexpanded, TypeInfo(TOrmPeopleObjArray)));
    Check(length(objarr) = count);
    ObjArrayClear(objarr);
  end;
  NotifyTestSpeed('TOrmPeopleObjArray non exp', c, lennexp * ITER, @timer, ONLYLOG);
  // TOrmPeopleObjArray non exp in 266.61ms i.e. 5.8M/s, 323.5 MB/s
  {$ifdef JSONBENCHMARK_FPJSON}
  timer.Start;
  for i := 1 to ITER div 10 do // div 10 since fpjson is slower
  begin
    fpjson := GetJSON(people, {utf8=}true);
    if Check(fpjson <> nil) then
      try
        if Check(fpjson.JSONType = jtArray) then
          Check((fpjson as TJSONArray).Count = count);
      finally
        fpjson.Free;
      end;
  end;
  NotifyTestSpeed('fpjson', c div 10, len div 10, @timer, ONLYLOG);
  // fpjson in 385.54ms i.e. 416.7K/s, 50.8 MB/s
  {$endif JSONBENCHMARK_FPJSON}
  {$ifdef JSONBENCHMARK_JSONTOOLS}
  timer.Start;
  for i := 1 to ITER div 10 do // div 10 since jsontools is slower
  begin
    jt := TJsonNode.Create;
    try // note: on i386, jsontools raises a parsing EJsonException :(
      //if Check(jt.TryParse('["XS\"\"\"."]')) then
      begin
        Check(jt.TryParse(peoples), 'jtparse');
        Check(jt.Kind = nkArray, 'jtarray');
        Check(jt.Count = count, 'jtcount');
      end;
    finally
      jt.Free;
    end;
  end;
  NotifyTestSpeed('jsontools', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_JSONTOOLS}
  {$ifdef JSONBENCHMARK_DELPHIJSON}
  timer.Start;
  for i := 1 to ITER div 10 do // div 10 since Delphi json is dead slow
  begin
    djson := system.json.TJSONObject.ParseJSONValue(people);
    if Check(djson <> nil) then
      try
        if Check(djson is system.json.TJSONArray) then
          Check((djson as system.json.TJSONArray).Count = count);
      finally
        djson.Free;
      end;
  end;
  NotifyTestSpeed('Delphi JSON', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_DELPHIJSON}
  {$ifdef JSONBENCHMARK_JDO}
  timer.Start;
  for i := 1 to ITER do // JsonDataObjects speed is 40 MB/s ;)
  begin
    jdo := TJsonBaseObject.ParseUtf8(people);
    if Check(jdo <> nil) then
      try
        if Check(jdo is JsonDataObjects.TJsonArray) then
          Check((jdo as JsonDataObjects.TJsonArray).Count = count);
      finally
        jdo.Free;
      end;
  end;
  NotifyTestSpeed('JsonDataObjects', c, len, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_JDO}
  {$ifdef JSONBENCHMARK_SO}
  s := supertypes.SOString(people); // convert to UTF-8 once
  timer.Start;
  for i := 1 to ITER div 10 do
  begin
    so := superobject.SO(s);
    if Check(so <> nil) then
      if Check(so.IsType(stArray)) then
        Check(so.AsArray.Length = count);
    so := nil;
  end;
  NotifyTestSpeed('SuperObject', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_SO}
  {$ifdef JSONBENCHMARK_XSO}
  timer.Start;
  for i := 1 to 1 do // X-SuperObject is 1.5 MB/s 8(
  begin
    xso := xsuperobject.SA(peoples);
    if Check(xso <> nil) then
      Check(xso.Length = count);
    xso := nil;
  end;
  NotifyTestSpeed('X-SuperObject', count, len div ITER, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_SO}
  {$ifdef JSONBENCHMARK_GRIJJY}
  timer.Start;
  for i := 1 to ITER div 10 do
  begin
    g := TgoBsonArray.Parse(peoples);
    Check(g.Count = count);
  end;
  NotifyTestSpeed('Grijjy', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_GRIJJY}
  {$ifdef JSONBENCHMARK_DWS}
  timer.Start;
  for i := 1 to ITER div 10 do
  begin
    dws := TdwsJSONValue.ParseString(peoples);
    try
      Check((dws as TdwsJSONArray).ElementCount = count);
    finally
      dws.Free;
    end;
  end;
  NotifyTestSpeed('dwsJSON', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_DWS}
  {$ifdef JSONBENCHMARK_WSFT}
  WinJson.TJsonParser.Create.Free; // run it once for the trial popup to show
  timer.Start;
  for i := 1 to ITER div 10 do
  begin
    with WinJson.TJsonParser.Create do
      try
        ws := Parse(peoples);
        try
          if Check(ws.IsArray) then
            Check((ws as WinJson.TJsonArray).ElementCount = Count);
        finally
          ws.Free;
        end;
      finally
        Free;
      end;
  end;
  NotifyTestSpeed('WinSoft WinJson', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_WSFT}
  {$ifdef JSONBENCHMARK_LGENERICS}
  timer.Start;
  for i := 1 to ITER div 10 do
  begin
    if CheckFailed(lgJson.TJsonNode.TryParse(peoples, lg)) then
      continue;
    CheckEqual(lg.Count, Count);
    lg.Free;
  end;
  NotifyTestSpeed('LGenerics', c div 10, len div 10, @timer, ONLYLOG);
  {$endif JSONBENCHMARK_LGENERICS}

  sample := StringFromFile(WorkDir + 'sample.json');
  if sample <> '' then
    begin
      timer.Start;
      for i := 1 to ITER do
        j0 := JsonReformat(sample, jsonCompact);
      NotifyTestSpeed('JsonReformat sample.json', 0,
        length(sample) * ITER, @timer, ONLYLOG);
      j1 := JsonReformat(sample, jsonEscapeUnicode);
      j2 := JsonReformat(j1, jsonNoEscapeUnicode);
      j3 := JsonReformat(sample, jsonNoEscapeUnicode);
      {$ifdef HASCODEPAGE}
      CheckEqual(GetCodePage(j1), CP_UTF8);
      CheckEqual(GetCodePage(j2), CP_UTF8);
      CheckEqual(GetCodePage(j3), CP_UTF8);
      {$endif HASCODEPAGE}
      //FileFromString(j0, WorkDir + 'sample0.json');
      //FileFromString(j1, WorkDir + 'sample1.json');
      //FileFromString(j2, WorkDir + 'sample2.json');
      //FileFromString(j3, WorkDir + 'sample3.json');
      Check(IsValidUtf8(sample), 'sample.json utf8');
      Check(IsValidUtf8Small(sample), 'sample.json utf8small');
      Check(IsValidUtf8(j0), 'sample0.json utf8');
      Check(IsValidUtf8(j1), 'sample1.json utf8');
      Check(IsValidUtf8(j2), 'sample2.json utf8');
      Check(IsValidUtf8(j3), 'sample3.json utf8');
      Check(j2 = j3, 'reformat sample.json');
      timer.Start;
      for i := 1 to ITER do
      begin
        dv.InitJson(sample, JSON_FAST_FLOAT);
        Check(dv.count = 3);
        dv.Clear; // to reuse dv
      end;
      NotifyTestSpeed('TDocVariant sample.json', 0,
        length(sample) * ITER, @timer, ONLYLOG);
      timer.Start;
      for i := 1 to ITER do
      begin
        dv.InitJson(sample, JSON_FAST +
          [dvoAllowDoubleValue, dvoJsonParseDoNotGuessCount]);
        Check(dv.count = 3);
        dv.Clear; // to reuse dv
      end;
      NotifyTestSpeed('TDocVariant sample.json no guess', 0,
        length(sample) * ITER, @timer, ONLYLOG);
    end;
  {$ifdef JSONBENCHMARK_FPJSON}
  if sample <> '' then
  begin
    timer.Start;
    for i := 1 to ITER div 10 do // div 10 since fpjson is slower
    begin
      fpjson := GetJSON(sample, {utf8=}true);
      if Check(fpjson <> nil) then
        try
          if Check(fpjson.JSONType = jtObject) then
            Check((fpjson as TJSONObject).Count = 3);
        finally
          fpjson.Free;
        end;
    end;
    NotifyTestSpeed('fpjson sample.json', 0,
      length(sample) * (ITER div 10), @timer, ONLYLOG);
  end;
  {$endif JSONBENCHMARK_FPJSON}
end;

const
  HTML_UNESCAPE: array[1 .. 104] of string[6] = (
    'amp', 'lt', 'gt', 'quot', 'rsquo', {6=}'ndash', {7=}'trade', {8=}'hellip',
    'nbsp', 'iexcl', 'cent', 'pound', 'curren', 'yen', 'brvbar', 'sect', 'uml',
    'copy', 'ordf', 'laquo', 'not', 'shy', 'reg', 'macr', 'deg', 'plusmn',
    'sup2', 'sup3', 'acute', 'micro', 'para', 'middot', 'cedil', 'sup1', 'ordm',
    'raquo', 'frac14', 'frac12', 'frac34', 'iquest', 'Agrave', 'Aacute', 'Acirc',
    'Atilde', 'Auml', 'Aring', 'AElig', 'Ccedil', 'Egrave', 'Eacute', 'Ecirc',
    'Euml', 'Igrave', 'Iacute', 'Icirc', 'Iuml', 'ETH', 'Ntilde', 'Ograve',
    'Oacute', 'Ocirc', 'Otilde', 'Ouml', 'times', 'Oslash', 'Ugrave', 'Uacute',
    'Ucirc', 'Uuml', 'Yacute', 'THORN', 'szlig', 'agrave', 'aacute', 'acirc',
    'atilde', 'auml', 'aring', 'aelig', 'ccedil', 'egrave', 'eacute', 'ecirc',
    'euml', 'igrave', 'iacute', 'icirc', 'iuml', 'eth', 'ntilde', 'ograve',
    'oacute', 'ocirc', 'otilde', 'ouml', 'divide', 'oslash', 'ugrave',
    'uacute', 'ucirc', 'uuml', 'yacute', 'thorn', 'yuml');
  HTML_UNESCAPED: array[1 .. 6] of RawUtf8 = (
    '&', '<', '>', '"', '''', '-');

procedure TTestCoreProcess.WikiMarkdownToHtml;
var
  i: PtrInt;
  c: cardinal;
  s, exp: RawUtf8;
begin
  // validate source code generation
  CheckEqual(TextToSource(''), '');
  CheckEqual(TextToSource('ab', lfLF), '  ''ab'''#10);
  CheckEqual(TextToSource('ab'#7, lfLF), '  ''ab''#7'#10);
  CheckEqual(TextToSource('ab'#7'cd', lfLF), '  ''ab''#7''cd'''#10);
  CheckEqual(TextToSource('ab'#7'cd'#1, lfLF), '  ''ab''#7''cd''#1'#10);
  CheckEqual(TextToSource('ab'#7'cd'#1'e''f'#13#10, lfLF),
    '  ''ab''#7''cd''#1''e''''f''#13#10'#10);
  CheckEqualShort(TextToSourceShort(''), '');
  CheckEqualShort(TextToSourceShort('ab', lfLF), '  ''ab'''#10);
  CheckEqualShort(TextToSourceShort('ab'#7, lfLF), '  ''ab''#7'#10);
  CheckEqualShort(TextToSourceShort('ab'#7'cd', lfLF), '  ''ab''#7''cd'''#10);
  CheckEqualShort(TextToSourceShort('ab'#7'cd'#1, lfLF), '  ''ab''#7''cd''#1'#10);
  CheckEqualShort(TextToSourceShort('ab'#7'cd'#1'e''f'#13#10, lfLF),
    '  ''ab''#7''cd''#1''e''''f''#13#10'#10);
  s := RawUtf8OfChar('a', 211);
  s := Join(['ab'#7, s, #1'cd'#2, s, '.']);
  CheckHash(TextToSource(s, lfLF), $429F0213);
  Append(s, '1');
  CheckHash(TextToSource(s, lfLF), $CE600C30);
  Append(s, '2');
  CheckHash(TextToSource(s, lfLF), $AE154C77);
  Append(s, '3');
  CheckHash(TextToSource(s, lfLF), $CD2B6983);
  CheckHash(BinToSource('DATA', '', 'data', 16, '', lfLF), $2FEE1DC5);
  CheckHash(BinToSource('DATA', 'some comment', s, 16, '', lfLF), $9F4563CE);
  // html escape and parsing
  CheckEqual(HtmlUnescape(''), '');
  CheckEqual(HtmlUnescape('test'), 'test');
  CheckEqual(HtmlUnescape('test&'), 'test&');
  CheckEqual(HtmlUnescape('&test'), '&test');
  CheckEqual(HtmlUnescape('te&st'), 'te&st');
  for i := 1 to high(HTML_UNESCAPE) do
  begin
    if i <= high(HTML_UNESCAPED) then
      exp := HTML_UNESCAPED[i]
    else if i = 8 then
      exp := '...'
    else
    begin
      if i = 7 then
        c := 153
      else if i = 9 then
        c := 32
      else
        c := i + ($00a0 - 9);
      RawUcs4ToUtf8(@c, 1, exp);
    end;
    Make(['&', HTML_UNESCAPE[i], ';'], s);
    CheckEqual(HtmlUnescape(s), exp);
    CheckEqual(HtmlUnescape(Join(['abc', s])),       Join(['abc', exp]));
    CheckEqual(HtmlUnescape(Join([s, 'abc'])),       Join([exp, 'abc']));
    CheckEqual(HtmlUnescape(Join(['a&bc', s])),      Join(['a&bc', exp]));
    CheckEqual(HtmlUnescape(Join(['ab&amp;c', s])),  Join(['ab&c', exp]));
    CheckEqual(HtmlUnescape(Join(['ab&none;c', s])), Join(['ab&none;c', exp]));
    CheckEqual(HtmlToText(s), exp);
  end;
  CheckEqual(HtmlToText('abc'), 'abc');
  CheckEqual(HtmlToText('abc'#13#10'def'), 'abc'#13#10'def');
  CheckEqual(HtmlToText('abc<p>def'), 'abc'#13#10'def');
  CheckEqual(HtmlToText('abc<P>def'), 'abc'#13#10'def');
  CheckEqual(HtmlToText('abc<P>def<br>gh'), 'abc'#13#10'def'#13#10'gh');
  CheckEqual(HtmlToText('abc<h1>def</h1>title'), 'abc'#13#10'def'#13#10'title');
  CheckEqual(HtmlToText('abc<H3>def</h4>title'), 'abc'#13#10'def'#13#10'title');
  CheckEqual(HtmlToText('abc<H3>d&amp;f</h4>title'), 'abc'#13#10'd&f'#13#10'title');
  CheckEqual(HtmlToText('&amp;bc<H3>d&amp;f</h4>titl&amp;'), '&bc'#13#10'd&f'#13#10'titl&');
  s := '<div><h1>Welcome</h1><p>This is a <strong>sample</strong> paragraph.</p><ul>' +
    '<li>Item 1</li><li>Item 2</li></ul><p>Another paragraph<br>with a line break.</p></div>';
  s := HtmlToText(s);
  CheckEqual(s, 'Welcome'#13#10'This is a sample paragraph.'#13#10'Item 1'#13#10 +
    'Item 2'#13#10'Another paragraph'#13#10'with a line break.'#13#10);
  // wiki
  CheckEqual(HtmlEscapeWiki('test'), '<p>test</p>');
  CheckEqual(HtmlEscapeWiki('te<b>st'), '<p>te&lt;b&gt;st</p>');
  CheckEqual(HtmlEscapeWiki('t *e* st'), '<p>t <em>e</em> st</p>');
  CheckEqual(HtmlEscapeWiki('t*e*st'), '<p>t<em>e</em>st</p>');
  CheckEqual(HtmlEscapeWiki('t\*e\*st'), '<p>t*e*st</p>');
  CheckEqual(HtmlEscapeWiki('t\*e*st'), '<p>t*e<em>st</em></p>');
  CheckEqual(HtmlEscapeWiki('t +e+ st'), '<p>t <strong>e</strong> st</p>');
  CheckEqual(HtmlEscapeWiki('t+e+st'), '<p>t<strong>e</strong>st</p>');
  CheckEqual(HtmlEscapeWiki('t `e` st'), '<p>t <code>e</code> st</p>');
  CheckEqual(HtmlEscapeWiki('t`e`st'), '<p>t<code>e</code>st</p>');
  CheckEqual(HtmlEscapeWiki('https://test'),
    '<p><a href="https://test" rel="nofollow">https://test</a></p>');
  CheckEqual(HtmlEscapeWiki('test'#13#10'click on http://coucouc.net toto'),
    '<p>test</p><p>click on <a href="http://coucouc.net" rel="nofollow">http://coucouc.net</a> toto</p>');
  CheckEqual(HtmlEscapeWiki(':)'), Join(['<p>', EMOJI_UTF8[eSmiley], '</p>']));
  CheckEqual(HtmlEscapeWiki(':test: :) joy:'),
    '<p>:test: ' + EMOJI_UTF8[eSmiley] + ' joy:</p>');
  CheckEqual(HtmlEscapeWiki(':innocent: smile'),
    '<p>' + EMOJI_UTF8[eInnocent] + ' smile</p>');
  CheckEqual(HtmlEscapeWiki(':test: :) a:joy:'),
    '<p>:test: ' + EMOJI_UTF8[eSmiley] + ' a:joy:</p>');
  CheckEqual(HtmlEscapeWiki(':test: :)'),
    '<p>:test: ' + EMOJI_UTF8[eSmiley] + '</p>');
  CheckEqual(HtmlEscapeWiki(':test: (:)'), '<p>:test: (:)</p>');
  CheckEqual(HtmlEscapeWiki(':test: :))'), '<p>:test: :))</p>');
  // Markdown
  CheckEqual(HtmlEscapeMarkdown('test'), '<p>test</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#13#10'toto'), '<p>test toto</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#13#10#13#10'toto'), '<p>test</p><p>toto</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#10#10'toto'), '<p>test</p><p>toto</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#10#10#10'toto'), '<p>test</p><p> toto</p>');
  CheckEqual(HtmlEscapeMarkdown('te<b>st'), '<p>te<b>st</p>');
  CheckEqual(HtmlEscapeMarkdown('te<b>st', [heHtmlEscape]), '<p>te&lt;b&gt;st</p>');
  CheckEqual(HtmlEscapeMarkdown('t *e* st'), '<p>t <em>e</em> st</p>');
  CheckEqual(HtmlEscapeMarkdown('t*e*st'), '<p>t<em>e</em>st</p>');
  CheckEqual(HtmlEscapeMarkdown('t\*e\*st'), '<p>t*e*st</p>');
  CheckEqual(HtmlEscapeMarkdown('t\*e*st'), '<p>t*e<em>st</em></p>');
  CheckEqual(HtmlEscapeMarkdown('t **e** st'), '<p>t <strong>e</strong> st</p>');
  CheckEqual(HtmlEscapeMarkdown('t**e**st'), '<p>t<strong>e</strong>st</p>');
  CheckEqual(HtmlEscapeMarkdown('t _e_ st'), '<p>t <em>e</em> st</p>');
  CheckEqual(HtmlEscapeMarkdown('t_e_st'), '<p>t<em>e</em>st</p>');
  CheckEqual(HtmlEscapeMarkdown('t\_e\_st'), '<p>t_e_st</p>');
  CheckEqual(HtmlEscapeMarkdown('t\_e_st'), '<p>t_e<em>st</em></p>');
  CheckEqual(HtmlEscapeMarkdown('t __e__ st'), '<p>t <strong>e</strong> st</p>');
  CheckEqual(HtmlEscapeMarkdown('t__e__st'), '<p>t<strong>e</strong>st</p>');
  CheckEqual(HtmlEscapeMarkdown('t `e` st'), '<p>t <code>e</code> st</p>');
  CheckEqual(HtmlEscapeMarkdown('t`e`st'), '<p>t<code>e</code>st</p>');
  CheckEqual(HtmlEscapeMarkdown('t***e***st'), '<p>t<strong><em>e</strong></em>st</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#13#10'click on http://coucouc.net toto'),
    '<p>test click on <a href="http://coucouc.net" rel="nofollow">http://coucouc.net</a> toto</p>');
  CheckEqual(HtmlEscapeMarkdown('[toto](http://coucou.net) titi'),
    '<p><a href="http://coucou.net" rel="nofollow">toto</a> titi</p>');
  CheckEqual(HtmlEscapeMarkdown('blabla ![img](static/img.jpg) blibli'),
    '<p>blabla <img alt="img" src="static/img.jpg"> blibli</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#13#10'    a*=10*2'#10'    b=20'#13#10'ended'),
    '<p>test</p><pre><code>a*=10*2'#13#10'b=20'#13#10'</code></pre><p>ended</p>');
  CheckEqual(HtmlEscapeMarkdown('test'#13#10'``` a*=10*2'#10'  b=20'#13#10'```ended'),
    '<p>test</p><pre><code> a*=10*2'#13#10'  b=20'#13#10'</code></pre><p>ended</p>');
  CheckEqual(HtmlEscapeMarkdown('*te*st'#13#10'* one'#13#10'* two'#13#10'end'),
    '<p><em>te</em>st</p><ul><li>one</li><li>two</li></ul><p>end</p>');
  CheckEqual(HtmlEscapeMarkdown('+test'#13#10'+ one'#13#10'- two'#13#10'end'),
    '<p>+test</p><ul><li>one</li><li>two</li></ul><p>end</p>');
  CheckEqual(HtmlEscapeMarkdown('1test'#13#10'1. one'#13#10'2. two'#13#10'end'),
    '<p>1test</p><ol><li>one</li><li>two</li></ol><p>end</p>');
  CheckEqual(HtmlEscapeMarkdown('1test'#13#10'1. one'#13#10'7. two'#13#10'3. three'#13#10'4end'),
    '<p>1test</p><ol><li>one</li><li>two</li><li>three</li></ol><p>4end</p>');
  CheckEqual(HtmlEscapeMarkdown('1test'#13#10'1. one'#13#10'2. two'#13#10'+ one'#13#10'- two'#13#10'end'),
    '<p>1test</p><ol><li>one</li><li>two</li></ol><ul><li>one</li><li>two</li></ul><p>end</p>');
  CheckEqual(HtmlEscapeMarkdown('>test'#13#10'> quote'),
    '<p>>test</p><blockquote><p>quote</p></blockquote>');
  CheckEqual(HtmlEscapeMarkdown('>test'#13#10'> quote1'#10'> quote2'#13#10'end'),
    '<p>>test</p><blockquote><p>quote1</p><p>quote2</p></blockquote><p>end</p>');
  CheckEqual(HtmlEscapeMarkdown(':test: :) joy:'),
    '<p>:test: ' + EMOJI_UTF8[eSmiley] + ' joy:</p>');
  CheckEqual(HtmlEscapeMarkdown(':innocent: :joy'),
    '<p>' + EMOJI_UTF8[eInnocent] + ' :joy</p>');
  CheckEqual(HtmlEscapeMarkdown(':test: :)'),
    '<p>:test: ' + EMOJI_UTF8[eSmiley] + '</p>');
  CheckEqual(HtmlEscapeMarkdown(':test: (:)'), '<p>:test: (:)</p>');
end;

type
  TDocAnyTest = class(TSynAutoCreateFields) // validate such magic fields
  protected
    fList: IDocList;
    fDict: IDocDict;
  published
    property List: IDocList
      read fList write fList;
    property Dict: IDocDict
      read fDict write fDict;
  end;

  TDocTest = class;
  IDocTest = interface(ISerializable)
    ['{C9AB0B6F-0418-4CE8-914A-F75521F36E33}']
    function Data: TDocTest;
  end;
  IDocTests = array of IDocTest;

  TDocTest = class(TSerializableAutoCreateFields, IDocTest)
  protected
    fAny: TDocAnyTest;
    fName: RawUtf8;
    fList: IDocList;
    fInfo: variant;
    function Data: TDocTest;
  published
    property Any: TDocAnyTest
      read fAny;
    property Name: RawUtf8
      read fName write fName;
    property List: IDocList
      read fList;
    property Info: variant
      read fInfo write fInfo;
  end;

function TDocTest.Data: TDocTest;
begin
  result := self;
end;

procedure TTestCoreProcess._IDocAny;
var
  l, l2, l3, l4: IDocList;
  i, n, num: integer;
  d, d2, d3: IDocDict;
  darr: IDocDicts;
  json, json2, json3, key: RawUtf8;
  one: variant;
  any: TDocAnyTest;
  dt, dt2: IDocTest;
  dts: IDocTests;
  {$ifdef HASIMPLICITOPERATOR}
  f: TDocDictFields;
  v: TDocValue;
  s: string;
  u: RawUtf8;
  {$endif HASIMPLICITOPERATOR}
begin
  // validate basic IDocList features
  Check(l = nil);
  l := DocList('[1,2, 3,"4",5,"6", 1.0594631]');
  Check(l <> nil);
  CheckEqual(l.Len, 7);
  Check(l.Capacity >= l.Len);
  CheckEqual(l.Capacity, l.Value^.Capacity);
  Check(l[0] = 1);
  CheckSame(l[6], 1.0594631);
  CheckEqual(l.Json, '[1,2,3,"4",5,"6",1.0594631]');
  Check(VarIsFloat(l.Pop));
  CheckEqual(l.Len, 6);
  Check(l[0] = 1);
  Check(l[1] = 2);
  Check(l[2] = 3);
  Check(l[3] = '4');
  Check(l[4] = 5);
  Check(l[5] = '6');
  CheckEqual(l.I[0], 1);
  CheckEqual(l.I[1], 2);
  CheckEqual(l.I[2], 3);
  CheckEqual(l.I[4], 5);
  CheckEqual(l.U[0], '1');
  CheckEqual(l.U[1], '2');
  CheckEqual(l.U[2], '3');
  CheckEqual(l.U[3], '4');
  CheckEqual(l.U[4], '5');
  CheckEqual(l.U[5], '6');
  {$ifdef HASIMPLICITOPERATOR}
  CheckEqual(l.V[0], 1);
  CheckEqual(l.V[1], 2);
  CheckEqual(l.V[2], 3);
  CheckEqual(RawUtf8(l.V[3]), '4');
  CheckEqual(l.V[4], 5);
  CheckEqual(RawUtf8(l.V[5]), '6');
  {$endif HASIMPLICITOPERATOR}
  CheckEqual(l.Json, '[1,2,3,"4",5,"6"]');
  Check(l.Exists(1));
  Check(l.Exists('6'));
  for i := 0 to l.Len - 1 do
    Check(l.Exists(l[i]));
  l.Sort;
  CheckEqual(l.Json, '[1,2,3,"4",5,"6"]');
  CheckEqual(l.Copy.Json, '[1,2,3,"4",5,"6"]');
  CheckEqual(l.Copy(1).Json, '[2,3,"4",5,"6"]');
  CheckEqual(l.Copy(1, 1).Json, '[]');
  CheckEqual(l.Copy(1, 2).Json, '[2]');
  CheckEqual(l.Copy(1, 3).Json, '[2,3]');
  Check(l.Copy(1, -2).ToString = '[2,3,"4"]');
  l3 := DocList('[0,1,2,3,4,5]');
  CheckEqual(l3.DeleteRange(1, 3), 3);
  CheckEqual(l3.Json, '[0,4,5]');
  CheckEqual(l3.DeleteRange(1, MaxInt), 0);
  CheckEqual(l3.Json, '[0,4,5]');
  l3 := DocList('[0,1,2,3,4,5]');
  CheckEqual(l3.DeleteSeveral([1, 3, 5]), 3);
  CheckEqual(l3.Json, '[0,2,4]');
  CheckEqual(l3.DeleteSeveral([]), 0);
  CheckEqual(l3.DeleteSeveral([1, 1]), 0);
  CheckEqual(l3.Json, '[0,2,4]');
  l3 := DocList('[1,2,1,"ONE","one",1]');
  CheckEqual(l3.RemoveAll(1), 3);
  CheckEqual(l3.Json, '[2,"ONE","one"]');
  CheckEqual(l3.RemoveAll('one', true), 2);
  CheckEqual(l3.Json, '[2]');
  {$ifdef HASIMPLICITOPERATOR}
  // validate IDocList enumerators
  for f in DocList('[{"a":0,"b":20},{"a":2,"b":22}]').D[0] do
    if f.Key.Equals('a') then
    begin
      CheckEqual(f.Value, 0);
      CheckEqual(f.KeyValue, 'a=0');
    end
    else if f.Key.Equals('b') then
    begin
      CheckEqual(f.Value, 20);
      CheckEqual(f.KeyValue, 'b=20');
    end
    else
      Check(false, 'f.ab');
  d := DocDict('{a:1,b:2}');
  Check(d.Capacity >= d.Len);
  n := 0;
  for f in d.Items do
  begin
    if f.Key.Equals('a') then
      CheckEqual(f.Value, 1)
    else if f.Key.Equals('b') then
      CheckEqual(f.Value, 2)
    else
      Check(false, 'd.items');
    inc(n);
  end;
  CheckEqual(n, 2);
  n := 0;
  for v in l do
  begin
    Check(v.Kind = dvUndefined);
    one := v;
    Check(l.Exists(one), 'implicit variant');
    CheckEqual(l.Index(one), n, 'indexof');
    u := v;
    Check(l.Exists(u), 'implicit RawUtf8');
    CheckEqual(l.Index(u), n, 'indexof RawUtf8');
    s := v;
    Check(l.Exists(s), 'implicit string');
    inc(n);
    num := v;
    if v.IsString then
      CheckEqual(num, 0, 'implicit not integer')
    else
      CheckEqual(num, n, 'implicit integer');
  end;
  CheckEqual(n, l.len);
  l2 := DocList;
  CheckEqual(l2.Len, 0);
  CheckEqual(l2.Json, '[]');
  for v in l.Range do
    l2.Append(variant(v));
  CheckEqual(l2.Len, l.len);
  CheckEqual(l2.Json, l.Json);
  l2.Clear;
  CheckEqual(l2.Json, '[]');
  n := 0;
  for v in l2 do
    inc(n);
  CheckEqual(n, 0);
  CheckEqual(l2.Len, 0);
  for v in l.Range(1, 3) do
    l2.Append(variant(v));
  CheckEqual(l2.Len, 2);
  CheckEqual(l2.Json, '[2,3]');
  l2.Clear;
  CheckEqual(l2.Len, 0);
  for v in l.Range(1, -2) do
    l2.Append(variant(v));
  CheckEqual(l2.Len, 3);
  CheckEqual(l2.Json, '[2,3,"4"]');
  n := 0;
  for num in l.Range(0, -1) do // [1,2,3,"4",5]
  begin
    inc(n);
    if n = 4 then
       CheckEqual(num, 0)
    else
      CheckEqual(num, n);
  end;
  CheckEqual(n, 5);
  n := 0;
  for one in l do
  begin
    Check(l.Exists(one), 'variant as iterator');
    CheckEqual(l.Index(one), n, 'indexof variant iterator');
    inc(n);
  end;
  CheckEqual(n, l.len);
  n := 0;
  for u in l do
  begin
    Check(l.Exists(u), 'RawUtf8 as iterator');
    CheckEqual(l.Index(u), n, 'indexof RawUtf8 iterator');
    inc(n);
  end;
  CheckEqual(n, l.len);
  n := 0;
  for num in l do
  begin
    inc(n);
    if num <> 0 then // 0 for "4" and "6"
      CheckEqual(num, n, 'integer iterator');
  end;
  CheckEqual(n, l.len);
  n := 0;
  for l2 in l do
  begin
    Check(l2 = nil, 'IDocList iterator');
    inc(n);
  end;
  CheckEqual(n, l.len);
  l2 := DocList('[{a:1},{a:2},"oups",{a:3}]');
  CheckEqual(l2.len, 4);
  n := 0;
  for d in l2.Objects do
  begin
    Check(d <> nil, 'l2.Objects');
    Check(d.Kind = dvObject);
    Check(d.Exists('a'), 'l2.a');
    if n <= 1 then
      CheckEqual(d.Compare(l2.D[n]), 0, 'compare');
    inc(n);
    CheckEqual(d['a'], n, 'd.a=n');
    CheckEqual(d.I['a'], n, 'di.a=n');
    Check(not d.Exists('b'), 'di.b');
    d['b'] := n * 2;
    Check(d.Exists('b'), 'di.b!');
    CheckEqual(d.I['b'], n * 2, 'dib');
  end;
  CheckEqual(n, 3);
  CheckEqual(l2.ToJson(jsonUnquotedPropNameCompact),
    '[{a:1,b:2},{a:2,b:4},"oups",{a:3,b:6}]');
  for num := 0 to 6 do
  begin
    n := 0;
    for d in l2.Objects('a=', num) do
    begin
      Check(d <> nil, 'l2.A');
      Check(d.Kind = dvObject);
      Check(d.Exists('a'), 'd.A');
      CheckEqual(d.I['a'], num, 'di.a=j');
      inc(n);
    end;
    if num in [1..3] then
      CheckEqual(n, 1)
    else
      CheckEqual(n, 0);
  end;
  n := 0;
  for d in l2.Objects('b', 3, coEqualTo, nil) do
    inc(n);
  CheckEqual(n, 0);
  for d in l2.Objects('b >= 3') do
    inc(n);
  CheckEqual(n, 2);
  n := 0;
  for d in l2.Objects('b', 3, coGreaterThan, nil) do
  begin
    Check(d <> nil, 'l2.B');
    Check(d.Kind = dvObject);
    Check(d.Exists('a'), 'd.Ba');
    Check(d.Exists('b'), 'd.Bb');
    Check(d.I['b'] > 2);
    inc(n);
  end;
  CheckEqual(n, 2);
  n := 0;
  for d in l2.Objects('b', 3, coLessThan, nil) do
    inc(n);
  CheckEqual(n, 1);
  n := 0;
  for d in l2.Objects('b<3') do
    inc(n);
  CheckEqual(n, 1);
  n := 0;
  for d in l2.Objects('b>=', 3) do
    inc(n);
  CheckEqual(n, 2);
  d := DocDictFromKeys(['A', 'B', 'C'], 7);
  CheckEqual(d.Json, '{"A":7,"B":7,"C":7}');
  d.PathDelim := '.';
  d.S['D.E.F'] := 'ff';
  CheckEqual(d.Json, '{"A":7,"B":7,"C":7,"D":{"E":{"F":"ff"}}}');
  l2.Insert(0, d.AsVariant);
  CheckEqual(l2.ToJson(jsonUnquotedPropNameCompact),
    '[{A:7,B:7,C:7,D:{E:{F:"ff"}}},{a:1,b:2},{a:2,b:4},"oups",{a:3,b:6}]');
  n := 0;
  for d in l2.Objects('D.E.F=ff') do
  begin
    CheckEqual(d.Json, '{"A":7,"B":7,"C":7,"D":{"E":{"F":"ff"}}}');
    inc(n);
  end;
  CheckEqual(n, 1);
  l3 := DocList(l2.Json);
  for d in l3.Objects('D.E.F=ff') do
  begin
    CheckEqual(d.Json, '{"A":7,"B":7,"C":7,"D":{"E":{"F":"ff"}}}');
    dec(n);
  end;
  CheckEqual(n, 0);
  n := 0;
  for d in l2.Objects('D.E.F=fe') do
    inc(n);
  CheckEqual(n, 0);
  for d in l2.Objects('D.E.F=Ff') do
    inc(n);
  CheckEqual(n, 0);
  for d in l2.Objects('D.E.F=~Ff') do
    inc(n);
  CheckEqual(n, 1);
  for d in l2.Objects('D.E.F~f') do
    dec(n);
  CheckEqual(n, 0);
  for d in l2.Objects('D.E.F~F') do
    inc(n);
  CheckEqual(n, 0);
  for d in l2.Objects('D.E.F~~F') do
    inc(n);
  CheckEqual(n, 1);
  for d in l2.Objects('D.E.F~fF') do
    dec(n);
  CheckEqual(n, 1);
  for d in l2.Objects('D.E.F~ff') do
    dec(n);
  CheckEqual(n, 0);
  for d in l2.Objects('D.E.F~~Ff') do
    inc(n);
  CheckEqual(n, 1);
  for d in l2.Objects('same(D.E.F,Ff)') do
    dec(n);
  CheckEqual(n, 0);
  for d in l2.Objects('same(D.E.F, Ff)') do
    inc(n);
  CheckEqual(n, 1);
  for d in l2.Objects('iglob(D.E.F,F?)') do
    dec(n);
  CheckEqual(n, 0);
  l2.Del(0);
  CheckEqual(l2.ToJson(jsonUnquotedPropNameCompact),
    '[{a:1,b:2},{a:2,b:4},"oups",{a:3,b:6}]');
  n := 0;
  for d in l2.Objects('D.E.F=ff') do
    inc(n);
  CheckEqual(n, 0);
  d := l2.V[0];
  {$else}
  l2 := DocList('[{a:1,b:2},{a:2,b:4},"oups",{a:3,b:6}]');
  d := l2.D[0];
  l3 := DocList('[{"A":7,"B":7,"C":7,"D":{"E":{"F":"ff"}}},{"a":1,"b":2},' +
    '{"a":2,"b":4},"oups",{"a":3,"b":6}]'); // as with Delphi 2010+
  {$endif HASIMPLICITOPERATOR}
  // validate IDocDict process
  d2 := DocDict('{"FloatVal": 24.4}');
  one := d2['FloatVal'];
  CheckEqual(TVarData(one).VType, varCurrency, 'floatVal');
  CheckEqual(d2.ToJson(jsonCompact), '{"FloatVal":24.4}');
  d.I['b'] := 7;
  d.Del('a');
  l2.Del(2);
  CheckEqual(l2.ToJson(jsonUnquotedPropNameCompact),
    '[{b:7},{a:2,b:4},{a:3,b:6}]');
  l2.SortByKeyValue('b');
  CheckEqual(l2.Json, '[{"a":2,"b":4},{"a":3,"b":6},{"b":7}]');
  CheckEqual(d.Json, '{"a":2,"b":4}');
  // warning: without Copy, d would be undefined because l2 will be replaced
  d := d.Copy;
  CheckEqual(d.Json, '{"a":2,"b":4}');
  l2 := DocList('[{b:1},{b:2},{b:3}]');
  CheckEqual(d.Json, '{"a":2,"b":4}');
  CheckEqual(l2.len, 3);
  darr := l2.ObjectsDicts;
  CheckEqual(length(darr), 3, 'darr');
  n := 0;
  for i := 0 to high(darr) do
  begin
    d := darr[i];
    Check(d <> nil, 'l2.darr');
    Check(d.Kind = dvObject);
    Check(d.Exists('b'), 'darr.b');
    CheckEqual(n, i);
    inc(n);
    CheckEqual(integer(d['b']), n, 'darr.b=n');
    CheckEqual(d.I['b'], n, 'darri.b=n');
  end;
  CheckEqual(n, 3);
  l2.SortByKeyValue('b');
  CheckEqual(l2.Json, '[{"b":1},{"b":2},{"b":3}]');
  l2.SortByKeyValue('b', {reverse=}true);
  CheckEqual(l2.Json, '[{"b":3},{"b":2},{"b":1}]');
  CheckEqual(l2.Compare(l3), 1, 'l2l3compa');
  l3 := l2.Copy;
  CheckEqual(l3.len, 3);
  CheckEqual(l3.Json, '[{"b":3},{"b":2},{"b":1}]');
  CheckEqual(l2.Compare(l3), 0, 'l2l3compb');
  l2.SortByKeyValue(['b']);
  CheckEqual(l2.Json, '[{"b":1},{"b":2},{"b":3}]');
  CheckEqual(l3.len, 3);
  CheckEqual(l3.Json, '[{"b":3},{"b":2},{"b":1}]', 'l2.copy');
  CheckEqual(l2.Compare(l3), -1, 'l2l3compc');
  l2.O[0]['abc'] := 4;
  CheckEqual(l2.Json, '[{"b":1,"abc":4},{"b":2},{"b":3}]');
  l2.Clear;
  CheckEqual(l2.len, 0);
  l2 := DocList('[{"a":10,"b":20},{"a":1,"b":21},{"a":11,"b":20}]');
  l2.SortByKeyValue(['b', 'a']);
  CheckEqual(l2.Json, '[{"a":10,"b":20},{"a":11,"b":20},{"a":1,"b":21}]');
  {$ifdef HASIMPLICITOPERATOR}
  for d in l2.Objects('b<21') do
    check(d.I['b'] < 21);
  {$endif HASIMPLICITOPERATOR}
  darr := DocDictDynArray('[{a:0},{a:1},{a:2}]');
  CheckEqual(length(darr), 3, 'darr');
  l2 := DocListFrom(darr);
  CheckEqual(l2.Json, '[{"a":0},{"a":1},{"a":2}]');
  for i := 0 to high(darr) do
  begin
    d := darr[i];
    Check(d <> nil, 'darr0');
    Check(d.Kind = dvObject);
    Check(d.Exists('a'), 'darr1');
    Check(d['a'] = i, 'darr2');
    CheckEqual(d.I['a'], i, 'darr3');
    Check(not d.Exists('b'), 'darr4');
    Check(VarIsEmptyOrNull(d['b']), 'darr5');
    CheckEqual(d.I['b'], 0, 'darr6');
    d.Sort;
    Check(d.Exists('a'), 'darr7');
    Check(not d.Exists('b'), 'darr8');
    d['b'] := i + 20;
    Check(d.Exists('b'), 'darr9');
    CheckEqual(d.I['b'], i + 20, 'darr10');
    if d.Get('b', num) then
      checkEqual(num, i + 20, 'darr11');
    CheckEqual(SaveJson(d, TypeInfo(IDocDict)), d.Json);
    CheckEqual(SaveJson(d, TypeInfo(ISerializable)), d.Json);
  end;
  l2 := DocListFrom(darr);
  json2 := '[{"a":0,"b":20},{"a":1,"b":21},{"a":2,"b":22}]';
  CheckEqual(l2.Json, json2);
  darr := nil;
  Check(LoadJson(darr, json2, TypeInfo(IDocDicts)), 'enough RTTI');
  CheckEqual(length(darr), 3);
  CheckEqual(SaveJson(darr, TypeInfo(IDocDicts)), json2);
  CheckEqual(SaveJson(darr, TypeInfo(ISerializables)), json2);
  d := l2.D[1];
  d.PathDelim := '.';
  d.U['c'] := 'C';
  CheckEqual(d.Json, '{"a":1,"b":21,"c":"C"}');
  CheckEqual(d.Value^.Count, 3);
  d.U['d.e.f'] := 'FF';
  CheckEqual(d.Json, '{"a":1,"b":21,"c":"C","d":{"e":{"f":"FF"}}}');
  CheckEqual(d.Len, 4);
  CheckHash(l2.Json, $78EDCAEE, 'l2def');
  l3 := DocList('[{ab:1,cd:{ef:"two"}}]');
  Check(l3[0].ab = 1, 'latebinding a');
  Check(l3[0].cd.ef = 'two', 'latebinding a');
  l3 := l2.Filter('d.e.f=FF');
  CheckEqual(l3.Json, '[{"a":1,"b":21,"c":"C","d":{"e":{"f":"FF"}}}]', 'defFF');
  Check(l3.D[0].Compare(d) = 0, 'l3Dcomp');
  Check(l3.D[0].Compare(d, ['b']) = 0, 'l3Dcompb');
  Check(l3.D[0].Compare(d, ['b', 'c']) = 0, 'l3Dcompbc');
  Check(l3.D[0].Compare(d, ['b', 'c', 'a']) = 0, 'l3Dcompbca');
  Check(l3.D[0].Compare(d, ['b', 'c', 'd', 'a']) = 0, 'l3Dcompbcda');
  Check(l3.D[0].Compare(d, ['b', 'c', 'd', 'a', 'f']) = 0, 'l3Dcompbcdaf');
  d.Clear;
  CheckEqual(d.Len, 0);
  CheckEqual(d.Json, '{}');
  CheckEqual(l2.Json, '[{"a":0,"b":20},{},{"a":2,"b":22}]', 'd by ref');
  d := l2.D[1].Copy;
  d.Update('c', 1);
  CheckEqual(d.Json, '{"c":1}');
  d.Update(['d', 'D', 'b', 7]);
  CheckEqual(d.Json, '{"c":1,"d":"D","b":7}');
  d.B['d'] := true;
  CheckEqual(d.Json, '{"c":1,"d":true,"b":7}');
  d['c'] := 12;
  CheckEqual(d.Json, '{"c":12,"d":true,"b":7}');
  one := d.Pop('d');
  Check(one = true);
  CheckEqual(d.Json, '{"c":12,"b":7}');
  Check(d.PopItem(key, one));
  CheckEqual(key, 'b');
  Check(one = 7);
  CheckEqual(d.Json, '{"c":12}');
  d.Update(['a', 1, 'c', 2]);
  CheckEqual(d.Json, '{"c":2,"a":1}');
  d.Sort;
  CheckEqual(d.Json, '{"a":1,"c":2}');
  d.Update(DocDict(['a', 1, 'b', 3]));
  CheckEqual(d.Json, '{"a":1,"c":2,"b":3}');
  d.Update(DocDict(['d', 10, 'b', 4, 'c', 5]), {onlymissing=}true);
  CheckEqual(d.Json, '{"a":1,"c":2,"b":3,"d":10}');
  d.SetDefault('new');
  CheckEqual(d.Json, '{"a":1,"c":2,"b":3,"d":10,"new":null}');
  d.SetDefault('new', 10);
  CheckEqual(d.Json, '{"a":1,"c":2,"b":3,"d":10,"new":null}');
  d := DocDict(['one', 1, 'two', 2, 'three', _ArrFast([5, 6, 7, 'huit'])]);
  CheckEqual(d.Len, 3); // one dictionary with 3 elements
  CheckEqual(d.Json, '{"one":1,"two":2,"three":[5,6,7,"huit"]}');
  d.Sort; // sort by key names
  CheckEqual(d.Json, '{"one":1,"three":[5,6,7,"huit"],"two":2}');
  CheckEqual(d.I['two'], 2); // faster O(log(n)) lookup after Sort
  d.Update(DocDict(['four', 4]));
  Check(d.Exists('four'), 'update dict');
  d.Sort;
  d.Update(['five', 5]);
  Check(d.Exists('five'), 'update array');
  d.Sort;
  d.Merge(DocDict(['six', 6]));
  Check(d.Exists('six'), 'merge');
  d.Sort;
  d.Json := '{"z":1,"a":2}';
  Check(d.Exists('a'), 'json');
  CheckEqual(l2.Json, '[{"a":0,"b":20},{},{"a":2,"b":22}]', 'd copy');
  l3 := l2.Reduce(['a', 'b']);
  CheckEqual(l3.Json, '[{"a":0,"b":20},{"a":2,"b":22}]');
  l3 := l2.Filter('a=0');
  CheckEqual(l3.Json, '[{"a":0,"b":20}]', 'filter0');
  l3 := l2.Filter('a<10');
  CheckEqual(l3.Json, '[{"a":0,"b":20},{"a":2,"b":22}]', 'filter10');
  l3 := l2.Filter('a=', 1);
  CheckEqual(l3.Json, '[]', 'filter1');
  l3 := l2.Filter('b =', 22);
  CheckEqual(l3.Json, '[{"a":2,"b":22}]', 'filter22');
  l3 := l2.Filter('b <=', 21);
  CheckEqual(l3.Json, '[{"a":0,"b":20}]', 'filter21');
  l3 := l2.Reduce(['b']);
  CheckEqual(l3.Json, '[{"b":20},{"b":22}]');
  CheckEqual(l2.Json, '[{"a":0,"b":20},{},{"a":2,"b":22}]');
  l2.Extend(l3);
  CheckEqual(l2.Json, '[{"a":0,"b":20},{},{"a":2,"b":22},{"b":20},{"b":22}]');
  l2.Del(1);
  l3 := l2.Copy(-2);
  CheckEqual(l3.Len, l2.Len - 2);
  l3.Extend(['tobeignored']);
  CheckEqual(l3.Json, '[{"b":20},{"b":22},"tobeignored"]');
  CheckEqual(l2.Json, '[{"a":0,"b":20},{"a":2,"b":22},{"b":20},{"b":22}]');
  l4 := DocList;
  l4.Extend(l3); // should not share its values, even if void
  l4.Reverse;
  CheckEqual(l4.Json, '["tobeignored",{"b":22},{"b":20}]');
  CheckEqual(l3.Json, '[{"b":20},{"b":22},"tobeignored"]');
  CheckEqual(DocDict('{a:3,b:1,c:4}').Reduce(['b']).Json, '{"b":1}');
  CheckEqual(DocDict('{a:3,b:1,c:4}').Reduce(['c', 'b']).Json, '{"c":4,"b":1}');
  CheckEqual(DocDict('{a:3,b:1,c:4}').Reduce(['d', 'a']).Json, '{"a":3}');
  l.Sort({reverse}true);
  CheckEqual(l.Json, '["6",5,"4",3,2,1]');
  one := l.Pop(-3);
  Check(one = 3);
  CheckEqual(l.Json, '["6",5,"4",2,1]');
  one := l.Pop;
  Check(one = 1);
  CheckEqual(l.Json, '["6",5,"4",2]');
  l.Insert(3, 3);
  CheckEqual(l.Json, '["6",5,"4",3,2]');
  CheckEqual(l.Count('one'), 0);
  l.Append('one');
  CheckEqual(l.Json, '["6",5,"4",3,2,"one"]');
  CheckEqual(l.Count('one'), 1);
  for n := 0 to l.Len - 1 do
    CheckEqual(l.Count(l[n]), 1, 'l.Count');
  CheckEqual(l.Compare(l), 0, 'comp1');
  l2 := l.Copy;
  CheckEqual(l.Compare(l2), 0, 'comp2');
  n := l.Len;
  CheckEqual(n, 6);
  Check(d <> nil);
  Check(not l.PopItem(d), 'noobject1');
  Check(d = nil, 'afterpop');
  while l.PopItem(one) do
  begin
    Check(not l.PopItem(d), 'noobject2');
    CheckEqual(l.Count(one), 0);
    Check(not VarIsEmptyOrNull(one), 'popitem');
    dec(n);
  end;
  CheckEqual(n, 0);
  CheckEqual(l.Len, 0);
  CheckEqual(l.Json, '[]');
  CheckEqual(l3.Json, '[{"b":20},{"b":22},"tobeignored"]');
  l3.Reverse;
  CheckEqual(l3.Json, '["tobeignored",{"b":22},{"b":20}]');
  n := l3.Len;
  while l3.PopItem(d) do
  begin
    Check(d.Exists('b'));
    Check(d['b'] >= 20);
    Check(d.I['b'] >= 20);
    dec(n);
  end;
  CheckEqual(n, 1, 'stop@tobeignored');
  Check(l3.PopItem(one), 'popitem');
  Check(one = 'tobeignored', 'lastitem');
  Check(DocList('[{ab:1,cd:{ef:"two"}}]')[0].cd.ef = 'two', '1lin1');
  Check(DocList('[{ab:1,cd:{ef:"two"}}]').First('ab<>0').cd.ef = 'two', '1lin2');
  l := DocList('[{ab:1,cd:{ef:"two"}}]');
  one := l.First('ab<>0');
  l := nil;
  Check(one.cd.ef = 'two', 'early release of the IDocList instance');
  l := nil;
  Check(LoadJson(l, ' [5,6]', TypeInfo(IDocList)), 'loadjsonlist1');
  Check(l <> nil);
  CheckEqual(l.Len, 2);
  CheckEqual(l.Json, '[5,6]');
  Check(LoadJson(l, ' ["sept"]', TypeInfo(IDocList)), 'loadjsonlist1');
  Check(l <> nil);
  CheckEqual(l.Len, 1);
  CheckEqual(l.Json, '["sept"]');
  d := nil;
  Check(LoadJson(d, ' { z:"zz"}', TypeInfo(IDocDict)), 'loadjsondict1');
  Check(d <> nil);
  CheckEqual(d.Len, 1);
  CheckEqual(d.ToJson(jsonEscapeUnicode), '{"z":"zz"}');
  Check(LoadJson(d, ' { a:3, b : 4}', TypeInfo(IDocDict)), 'loadjsondict2');
  Check(d <> nil);
  CheckEqual(d.Len, 2);
  CheckEqual(d.ToJson(jsonEscapeUnicode), '{"a":3,"b":4}');
  d := DocDict('{name:"Mustermann",address:{city:"Musterstadt",street:"Lindenallee"}}');
  d3 := d.Copy;
  d2 := DocDict('{"surname": "Max", "address": { "postal_code": "12345" } }');
  d.Update(d2);
  CheckEqual(d.Json,
    '{"name":"Mustermann","address":{"postal_code":"12345"},"surname":"Max"}');
  d := d3.Copy;
  d.Update(d2, {onlymissing=}true);
  CheckEqual(d.Json, '{"name":"Mustermann","address":{"city":"Musterstadt",' +
    '"street":"Lindenallee"},"surname":"Max"}');
  d := d3.Copy;
  d.Value^.AddOrUpdateFrom(d2.AsVariant, {onlymissing=}true);
  CheckEqual(d.Json, '{"name":"Mustermann","address":{"city":"Musterstadt",' +
    '"street":"Lindenallee"},"surname":"Max"}');
  d := DocDict;
  d.Update(d2); // should not share its values, even if void
  d.U['surname'] := 'Tom';
  d.Sort;
  CheckEqual(d.Json, '{"address":{"postal_code":"12345"},"surname":"Tom"}');
  CheckEqual(d2.Json, '{"surname":"Max","address":{"postal_code":"12345"}}');
  one := _Json('{postal_code:"12345"}');
  d := d3.Copy;
  d.Update('address', one);
  CheckEqual(d.Json, '{"name":"Mustermann","address":{"postal_code":"12345"}}');
  d := d3.Copy;
  d.Merge('address', one);
  CheckEqual(d.Json, '{"name":"Mustermann","address":' +
    '{"city":"Musterstadt","street":"Lindenallee","postal_code":"12345"}}');
  d := d3.Copy;
  d.Merge(d2);
  CheckEqual(d.Json, '{"name":"Mustermann","address":{"city":"Musterstadt",' +
    '"street":"Lindenallee","postal_code":"12345"},"surname":"Max"}');
  l := DocList([1, 2, 3, DocDict(['a', '1', 'b', 2]), '5']);
  Check(l <> nil);
  CheckEqual(l.Len, 5);
  CheckEqual(l.Json, '[1,2,3,{"a":"1","b":2},"5"]');
  l := DocList([1, _ObjFast(['a', '1', 'b', 2]), '3']);
  Check(l <> nil);
  CheckEqual(l.Len, 3);
  CheckEqual(l.Json, '[1,{"a":"1","b":2},"3"]');
  l := DocList([1, 2, 3, '{', 'a', '1', 'b', 2, '}', '5']);
  Check(l <> nil);
  CheckEqual(l.Len, 5);
  CheckEqual(l.Json, '[1,2,3,{"a":"1","b":2},"5"]');
  l := DocList([1, 2, '{', 'a', '[', ']', '}', '5']);
  Check(l <> nil);
  CheckEqual(l.Len, 4);
  CheckEqual(l.Json, '[1,2,{"a":[]},"5"]');
  // validate IDocList/IDocDict as published properties
  any := TDocAnyTest.Create;
  try
    Check(any.List <> nil);
    CheckEqual(any.List.Len, 0);
    Check(any.Dict <> nil);
    CheckEqual(any.Dict.Len, 0);
    CheckEqual(ObjectToJson(any), '{"List":[],"Dict":{}}');
    Check(ObjectLoadJson(any, '{"List":[],"Dict":{}}'), 'olj1');
    Check(any.List <> nil);
    CheckEqual(any.List.Len, 0);
    Check(any.Dict <> nil);
    CheckEqual(any.Dict.Len, 0);
    Check(ObjectLoadJson(any, '{list:[1,2,3],dict:{a:1,b:2}}'), 'olj2');
    Check(any.List <> nil);
    CheckEqual(any.List.Len, 3);
    CheckEqual(any.List.Json, '[1,2,3]');
    Check(any.Dict <> nil);
    CheckEqual(any.Dict.Len, 2);
    CheckEqual(any.Dict.Json, '{"a":1,"b":2}');
    Check(ObjectLoadJson(any, '{"List":[],"Dict":{}}'), 'olj3');
    Check(any.List <> nil);
    CheckEqual(any.List.Len, 0);
    Check(any.Dict <> nil);
    CheckEqual(any.Dict.Len, 0);
    Check(ObjectLoadJson(any, '{list:[1,2,3],dict:{a:1,b:2}}'), 'olj2');
    CheckEqual(any.List.Len, 3);
    CheckEqual(any.Dict.Len, 2);
    Check(ObjectLoadJson(any, '{"List":null,"Dict":null}'), 'olj3');
    CheckEqual(any.List.Len, 0);
    CheckEqual(any.Dict.Len, 0);
  finally
    any.Free;
  end;
  // validate TSerializableAutoCreateFields
  TDocTest.RegisterToRtti(TypeInfo(IDocTest));
  Check(IsEqualGuid(TDocTest.Guid^, IDocTest));
  Check(dt = nil);
  CheckEqual(SaveJson(dt, TypeInfo(IDocTest)), 'null');
  Check(LoadJson(dt, '{name:"abc",list:[1,2,3],info:123}', TypeInfo(IDocTest)));
  dt2 := dt;
  Check(dt <> nil);
  Check(dt.Data.Any <> nil);
  CheckEqual(dt.Data.Any.List.Json, '[]');
  CheckEqual(dt.Data.Any.Dict.Json, '{}');
  CheckEqual(dt.Data.Name, 'abc');
  CheckEqual(dt.Data.List.Json, '[1,2,3]');
  Check(dt.Data.Info = 123);
  json := dt.Json;
  json2 := json;
  CheckEqual(json,
    '{"Any":{"List":[],"Dict":{}},"Name":"abc","List":[1,2,3],"Info":123}');
  CheckEqual(SaveJson(dt, TypeInfo(IDocTest)), json);
  CheckEqual(SaveJson(dt, TypeInfo(ISerializable)), json);
  TDocTest.NewInterface(dt);
  CheckEqual(SaveJson(dt, TypeInfo(IDocTest)),
    '{"Any":{"List":[],"Dict":{}},"Name":"","List":[],"Info":null}');
  dt.Data.Any.List.Extend([1, 2, 3]);
  dt.Data.Any.Dict['a'] := 4;
  dt.Data.Name := 'doe';
  dt.Data.List.Append('zero');
  dt.Data.Info := dt.Data.List.AsVariant;
  json := dt.Json;
  CheckEqual(json, '{"Any":{"List":[1,2,3],"Dict":{"a":4}},' +
    '"Name":"doe","List":["zero"],"Info":["zero"]}');
  CheckEqual(SaveJson(dt, TypeInfo(IDocTest)), json);
  // validate InterfaceArray*() wrapper functions with plain ISerializables
  Check(dts = nil);
  CheckEqual(length(dts), 0);
  InterfaceArrayAdd(dts, dt);
  CheckEqual(length(dts), 1);
  CheckEqual(SaveJson(dts, TypeInfo(ISerializables)), '[' + json + ']');
  InterfaceArrayAdd(dts, dt2);
  CheckEqual(length(dts), 2);
  CheckEqual(SaveJson(dts, TypeInfo(ISerializables)), '[' + json + ',' +  json2 + ']');
  InterfaceArrayAdd(dts, dt);
  CheckEqual(length(dts), 3);
  json3 := '[' + json + ',' +  json2 + ',' + json + ']';
  CheckEqual(SaveJson(dts, TypeInfo(ISerializables)), json3);
  InterfaceArrayDelete(dts, 0);
  CheckEqual(length(dts), 2);
  CheckEqual(SaveJson(dts, TypeInfo(ISerializables)), '[' + json2 + ',' + json + ']');
  InterfaceArrayDelete(dts, 1);
  CheckEqual(length(dts), 1);
  CheckEqual(SaveJson(dts, TypeInfo(ISerializables)), '[' + json2 + ']');
  InterfaceArrayDelete(dts, 0);
  CheckEqual(length(dts), 0);
  CheckEqual(SaveJson(dts, TypeInfo(ISerializables)), '[]');
  Check(dts = nil);
  Check(not LoadJson(dts, json3, TypeInfo(ISerializables)), 'not enough RTTI');
  CheckEqual(length(dts), 0);
  // validate InterfaceArray*() and JSON serialization with IDocTests
  Check(dts = nil);
  CheckEqual(length(dts), 0);
  InterfaceArrayAdd(dts, dt);
  CheckEqual(length(dts), 1);
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), '[' + json + ']');
  InterfaceArrayAdd(dts, dt2);
  CheckEqual(length(dts), 2);
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), '[' + json + ',' +  json2 + ']');
  InterfaceArrayAdd(dts, dt);
  CheckEqual(length(dts), 3);
  json3 := '[' + json + ',' +  json2 + ',' + json + ']';
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), json3);
  InterfaceArrayDelete(dts, 0);
  CheckEqual(length(dts), 2);
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), '[' + json2 + ',' + json + ']');
  InterfaceArrayDelete(dts, 1);
  CheckEqual(length(dts), 1);
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), '[' + json2 + ']');
  InterfaceArrayDelete(dts, 0);
  CheckEqual(length(dts), 0);
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), '[]');
  Check(dts = nil);
  Check(LoadJson(dts, json3, TypeInfo(IDocTests)), 'enough RTTI');
  CheckEqual(length(dts), 3);
  CheckEqual(SaveJson(dts, TypeInfo(IDocTests)), json3);
  // validate some user-reported issues
  {$ifdef HASIMPLICITOPERATOR}
  l := DocList('[{"id":"f7518487-6e95-4c90-8438-a6b48d6a8b5f",' +
     '"name":"user","phones":[{"type":"mobile","number":"123-456-789"}]}]');
  for d in l do
  begin
    l2 := d.L['phones'];
    for d2 in l2 do
      CheckEqual(d2.U['number'], '123-456-789');
    {$ifndef FPC} // FPC has a bug and seems to release d.L['phones'] too early
    for d2 in d.L['phones'] do
      CheckEqual(d2.U['number'], '123-456-789');
    {$endif FPC}
  end;
  {$endif HASIMPLICITOPERATOR}
  // regression test for PR #838: limit matches, not scanned items
  l := DocList('[{id:1,name:"John"},' +
    '{id:2,name:"Jane"},' +
    '{id:3,name:"Bob"},' +
    '{id:4,name:"Jane"},' +
    '{id:5,name:"Jane"}]');
  // first match is not the first item
  one := l.First('name=', 'Jane');
  CheckEqual(VariantSaveJson(one), '{"id":2,"name":"Jane"}');
  // same with an inline expression
  one := l.First('id=4');
  CheckEqual(VariantSaveJson(one), '{"id":4,"name":"Jane"}');
  // first matching item only
  l3 := l.Filter('name=', 'Jane', 1);
  CheckEqual(l3.Json, '[{"id":2,"name":"Jane"}]');
  // two matches, skipping non-matching items
  l3 := l.Filter('name=', 'Jane', 2);
  CheckEqual(l3.Json,
    '[{"id":2,"name":"Jane"},{"id":4,"name":"Jane"}]');
  // limit greater than the number of matches
  l3 := l.Filter('name=', 'Jane', 4);
  CheckEqual(l3.Len, 3);
  // unlimited filtering
  CheckEqual(l.Filter('name=', 'Jane', 0).Len, 3);
  // no matching item
  Check(VarIsEmpty(l.First('name=', 'Alice')));
  CheckEqual(l.Filter('name=', 'Alice', 2).Json, '[]');
end;

{$ifdef TEST_DBRAD}
procedure TTestCoreProcess._TBcd;
var
  i, l: PtrInt;
  u, u2: RawUtf8;
  b, b2: TBcd;

  procedure CheckOne(const msg: RawUtf8);
  begin
    Check(u <> '', 'void');
    Check(TryUtf8ToBcd(u, b));
    BcdToUtf8(b, u2);
    Check(u2 <> '');
    CheckEqual(u, u2, msg);
  end;

begin
  Check(not TryUtf8ToBcd('', b));
  Check(not TryUtf8ToBcd(' ', b));
  Check(not TryUtf8ToBcd('a', b));
  Check(not TryUtf8ToBcd('a ', b));
  u := '1059.4631';
  CheckOne(u);
  {$ifndef HASNOSTATICRTTI} // need to be able to use TypeInfo(TBcd)
  // mORMot 2 new "1059.4631" format
  u2 := RecordSaveJson(b, TypeInfo(TBcd));
  CheckEqual(u2, QuotedStrJson(u));
  FillCharFast(b2, SizeOf(b2), 0);
  Check(not CompareMem(@b, @b2, SizeOf(b)));
  Check(RecordLoadJson(b2, u2, TypeInfo(TBcd)));
  Check(CompareMem(@b, @b2, SizeOf(b)));
  FillCharFast(b2, SizeOf(b2), 0);
  // mORMot 1 serialization with Delphi extended RTTI
  u2 := '{"Precision":1,"SignSpecialPlaces":0,"Fraction":' +
        '"5000000000000000000000000000000000000000000000000000000000000000"}';
  Check(RecordLoadJson(b2, u2, TypeInfo(TBcd)));
  BcdToUtf8(b2, u2);
  CheckEqual(u2, '5');
  {$endif HASNOSTATICRTTI}
  for i := -1000 to 1000 do
  begin
    Int32ToUtf8(i, u);
    CheckOne('-1000...+1000');
    Int64ToUtf8(Int64(Random64), u);
    CheckOne('64-bit signed content');
    if (u[1] <> '-') and
       (i <> 0) then
    begin
      u := u + u + u;
      CheckOne('54-57 digits integer');
      insert('.', u, Random32(30) + 2);
      l := length(u);
      while u[l] = '0' do
      begin
        dec(l);
        FakeLength(u, l);
      end;
      CheckOne('54-57 digits floating point');
    end;
    DoubleToStr(RandomDouble * i, u);
    CheckOne('fixed decimals floating point number');
    Check(TryUtf8ToBcd(' ' + u + ' ', b2), 'with spaces');
    BcdToUtf8(b2, u2);
    Check(u2 <> '');
    CheckEqual(u, u2, 'with spaces');
  end;
end;

procedure TTestCoreProcess._TDocVariantArrayDataSet;
const
  FLOATS = '[{"f":12.625},{"f":0.25},{"f":-120.75},{"f":3.1415926},{"f":null}]';
  FLOATS6 = '[{"f":12.625},{"f":0.25},{"f":-120.75},{"f":3.14159},{"f":null}]';
var
  rows: TVariantDynArray;
  ds: TDocVariantArrayDataSet;
  ft: TSqlDBFieldType;
  id: Int64;

  procedure CheckMovedField(moved: TVirtualDataSet);
  begin
    try
      moved.Fields[0].Index := 1; // e.g. from a column moved in a TDBGrid
      CheckEqual(moved.FieldByName('id').Index, 1);
      CheckEqual(moved.FieldByName('id').FieldNo, 1);
      CheckEqual(moved.FieldByName('name').Index, 0);
      CheckEqual(moved.FieldByName('name').FieldNo, 2);
      CheckEqual(moved.Fields[1].AsInteger, 1);
      Check(moved.Fields[0].AsString = 'a');
      CheckEqual(DataSetToJson(moved), '[{"name":"a","id":1}]');
    finally
      moved.Free;
    end;
  end;

  procedure CheckInvalidCount(count: integer);
  var
    bad: TDocVariantArrayDataSet;
    rejected: boolean;
  begin
    bad := nil;
    rejected := false;
    try
      try
        bad := TDocVariantArrayDataSet.Create(nil, rows, count, ['id'],
          [mormot.db.core.ftInt64]);
      except
        on E: EVirtualDataSet do
          rejected := true;
      end;
      Check(rejected, 'invalid logical row count');
    finally
      bad.Free;
    end;
  end;

begin
  SetLength(rows, 7);
  rows[0] := _JsonFast('{"id":9007199254740993,"name":"a","n":10,"late":null,"d":1}');
  rows[1] := _JsonFast('{"id":2}'); // missing trailing properties
  rows[2] := _JsonFast('{"late":123,"n":30,"name":"c","id":3,"d":3}');
  rows[3] := _JsonFast('{}');
  rows[4] := _JsonFast('{"id":null,"n":null,"late":456}');
  rows[5] := _JsonFast('{"name":"f","n":6.5,"id":6}'); // late currency
  rows[6] := _JsonFastFloat('{"d":7.1256789,"id":7}'); // late double
  ds := VariantsToDataSet(nil, rows);
  try
    CheckEqual(ds.RecordCount, 7);
    CheckEqual(ds.Fields.Count, 5);
    ds.First;
    CheckEqual(VarType(ds.Fields[0].Value), varInt64, 'null does not widen');
    if Check(VariantToInt64(ds.Fields[0].Value, id)) then
      CheckEqual(id, Int64(9007199254740993), 'no integer precision loss');
    CheckEqual(VarType(ds.Fields[2].Value), varDouble, 'late currency');
    CheckEqual(VarType(ds.Fields[4].Value), varDouble, 'late double');
    Check(ds.Fields[3].IsNull);
    ds.Next;
    CheckEqual(ds.Fields[0].AsInteger, 2);
    Check(ds.Fields[1].IsNull);
    Check(ds.Fields[2].IsNull);
    Check(ds.Fields[3].IsNull);
    Check(ds.Fields[4].IsNull);
    ds.Next;
    Check(ds.Fields[1].AsString = 'c');
    CheckEqual(ds.Fields[2].AsInteger, 30);
    CheckEqual(VarType(ds.Fields[3].Value), varInt64);
    CheckEqual(ds.Fields[3].AsInteger, 123, 'first null, then integer');
    ds.Next;
    Check(ds.Fields[0].IsNull);
    Check(ds.Fields[1].IsNull);
    ds.Next;
    Check(ds.Fields[0].IsNull);
    Check(ds.Fields[2].IsNull);
    CheckEqual(ds.Fields[3].AsInteger, 456);
    ds.Next;
    CheckSame(ds.Fields[2].AsFloat, 6.5);
    ds.Next;
    CheckSame(ds.Fields[4].AsFloat, 7.1256789);
    Check(ds.Locate('id', 6, []));
    CheckEqual(ds.Fields[0].AsInteger, 6);
    Check(ds.Locate('id;name', VarArrayOf([3, 'c']), []));
    CheckEqual(ds.RecNo, 3);
    Check(not ds.Locate('id;name', VarArrayOf([3, 'f']), []));
    CheckEqual(ds.RecNo, 3);
  finally
    ds.Free;
  end;
  // the backing array may have more elements than the logical row count
  ds := VariantsToDataSet(nil, rows, 5, [], []);
  try
    CheckEqual(ds.RecordCount, 5);
    ds.First;
    CheckEqual(VarType(ds.Fields[2].Value), varInt64);
    CheckEqual(VarType(ds.Fields[4].Value), varInt64);
  finally
    ds.Free;
  end;
  // explicit column names/order/types must bypass inference
  ds := VariantsToDataSet(nil, rows, length(rows), ['n', 'late'],
    [mormot.db.core.ftInt64, mormot.db.core.ftInt64]);
  try
    ds.First;
    CheckEqual(VarType(ds.Fields[0].Value), varInt64);
    CheckEqual(ds.Fields[0].AsInteger, 10);
    Check(ds.Fields[1].IsNull);
    ds.Next;
    ds.Next;
    CheckEqual(ds.Fields[1].AsInteger, 123);
  finally
    ds.Free;
  end;
  rows[1] := _JsonFast('{"id":2,"n":"none"}');  // not a number
  rows[3] := _JsonFast('{"n":""}'); // empty text
  rows[6] := _JsonFast('{"n":3.14159,"id":7}'); // stored as text
  for ft := mormot.db.core.ftDouble to mormot.db.core.ftCurrency do
  begin
    ds := VariantsToDataSet(nil, rows, length(rows), ['n'], [ft]);
    try
      ds.First;
      CheckSame(ds.Fields[0].AsFloat, 10);
      ds.Next;
      Check(ds.Fields[0].IsNull);
      Check(ds.Locate('id', 6, []));
      CheckSame(ds.Fields[0].AsFloat, 6.5);
      ds.Next;
      CheckSame(ds.Fields[0].AsFloat, 3.14159);
      CheckEqual(DataSetToJson(ds),
        '[{"n":10},{"n":null},{"n":30},{"n":null},{"n":null},' +
        '{"n":6.5},{"n":3.14159}]');
    finally
      ds.Free;
    end;
  end;
  // the positional hint and name fallback must agree on case sensitivity
  rows[0] := _Json('{"Id":1,"name":"a"}', JSON_FAST + [dvoNameCaseSensitive]);
  rows[1] := _Json('{"id":2,"name":"b"}', JSON_FAST + [dvoNameCaseSensitive]);
  rows[2] := _Json('{"name":"c","Id":3}', JSON_FAST + [dvoNameCaseSensitive]);
  rows[3] := 17; // non-object row
  ds := VariantsToDataSet(nil, rows, 4, [], []);
  try
    ds.First;
    CheckEqual(ds.Fields[0].AsInteger, 1);
    ds.Next;
    Check(ds.Fields[0].IsNull);
    ds.Next;
    CheckEqual(ds.Fields[0].AsInteger, 3);
    ds.Next;
    Check(ds.Fields[0].IsNull);
    Check(ds.Locate('Id', 3, []));
    CheckEqual(ds.Fields[0].AsInteger, 3);
  finally
    ds.Free;
  end;
  ds := DocVariantToDataSet(nil, _JsonFastFloat(FLOATS));
  try
    CheckEqual(DataSetToJson(ds), FLOATS);
    Check(SetValueObject(ds.Fields[0], 'Precision', 6));
    CheckEqual(DataSetToJson(ds), FLOATS6, 'precision');
  finally
    ds.Free;
  end;
  rows[0] := 17; // allocated but no logical row
  ds := TDocVariantArrayDataSet.Create(nil, rows, 0, [], []);
  try
    CheckEqual(ds.RecordCount, 0);
  finally
    ds.Free;
  end;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    CheckInvalidCount(-1);
    CheckInvalidCount(length(rows) + 1);
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
  CheckMovedField(DocVariantToDataSet(nil, _JsonFast('[{"id":1,"name":"a"}]')));
  CheckMovedField(
    TOrmTableDataSet.CreateFromJson(nil, '[{"id":1,"name":"a"}]'));
end;
{$endif TEST_DBRAD}

procedure TTestCoreProcess._TDecimal128;

  procedure test(const hi, lo: QWord; const expected: RawUtf8;
    special: TDecimal128SpecialValue = dsvValue);
  var
    v, v2: TDecimal128;
  begin
    v.Bits.hi := hi;
    v.Bits.lo := lo;
    CheckEqual(v.ToText, expected);
    v2.SetZero;
    Check(v2.FromText(expected) = special);
    if special <> dsvValue then
      exit;
    Check(v2.Equals(v));
    CheckEqual(v2.ToText, expected);
    v2.SetZero;
    if expected[1] <> '-' then
      Check(v2.FromText('000' + LowerCase(expected)) = dsvValue)
    else
      Check(v2.FromText(LowerCase(expected)) = dsvValue);
    Check(v2.Equals(v));
  end;

  procedure Test2(const fromvalue, expected: RawUtf8;
    h: QWord = 0; l: QWord = 0);
  var
    v: TDecimal128;
  begin
    Check(v.FromText(fromvalue) = dsvValue);
    Check(v.ToText = expected);
    if (h = 0) and
       (l = 0) then
      exit;
    Check(v.Bits.lo = l);
    Check(v.Bits.hi = h);
  end;

var
  v, v2: TDecimal128;
  s: TDecimal128SpecialValue;
  str: RawUtf8;
  i: integer;
  o: variant;
begin
  // see https://github.com/mongodb/libbson/blob/master/tests/test-decimal128.c
  Check(v.FromText('') = dsvError);
  Check(v.FromText('.') = dsvError);
  Check(v.FromText('.e') = dsvError);
  Check(v.FromText('i') = dsvError);
  Check(v.FromText('invalid') = dsvError);
  Check(v.FromText('1invalid') = dsvError);
  Check(v.FromText('E02') = dsvError);
  Check(v.FromText('E+02') = dsvError);
  Check(v.FromText('e+02') = dsvError);
  Check(v.FromText('1E02') = dsvValue);
  Check(v.FromText('1invalidE02') = dsvError);
  Check(v.FromText('..1') = dsvError);
  Check(v.FromText('0') = dsvZero);
  Check(v.ToText = '0');
  for s := dsvNan to high(s) do
  begin
    v.SetSpecial(s);
    CheckEqual(v.ToText, DECIMAL128_SPECIAL_TEXT[s], ToText(s)^);
    CheckEqual(ord(v.IsSpecial), ord(s));
    if s < dsvMin then
    begin
      v.SetZero;
      Check(v.FromText(LowerCase(DECIMAL128_SPECIAL_TEXT[s])) = s);
      Check(v.IsSpecial = s);
    end;
  end;
  v.SetZero;
  Check(v.ToText = '0');
  test(0, 0, '0', dsvZero);
  test($3040000000000000, 0, '0', dsvZero);
  test($3040000000000000, 1, '1');
  test($3040000000000000, 2, '2');
  test(QWord($b040000000000000), 2, '-2');
  test(QWord($b040000000000000), 1, '-1');
  test(QWord($b040000000000000), 0, '-0');
  test($303e000000000000, 1, '0.1');
  test($3034000000000000, $4d2, '0.001234');
  test($3040000000000000, $1cbe991a14, '123456789012');
  test($302a000000000000, $75aef40, '0.00123400000');
  test($2ffc3cde6fff9732, QWord($de825cd07e96aff2),
    '0.1234567890123456789012345678901234');
  test($3040ffffffffffff, QWord($ffffffffffffffff),
    '5192296858534827628530496329220095');
  test($5ffe314dc6448d93, $38c15b0a00000000,
    '1.000000000000000000000000000000000E+6144');
  test($000, $001, '1E-6176');
  test(QWord($8000000000000000), $001, '-1E-6176');
  test($3108000000000000, $000009184db63eb1, '9.999987654321E+112');
  test($5fffed09bead87c0, $378d8e63ffffffff,
    DECIMAL128_SPECIAL_TEXT[dsvMax]);
  test($0001ed09bead87c0, $378d8e63ffffffff,
    '9.999999999999999999999999999999999E-6143');
  test(QWord($dfffed09bead87c0), $378d8e63ffffffff,
    DECIMAL128_SPECIAL_TEXT[dsvMin]);
  test($304c000000000000, $41a, '1.050E+9');
  test($3042000000000000, $41a, '1.050E+4');
  test($3040000000000000, $069, '105');
  test($3042000000000000, $069, '1.05E+3');
  test($3046000000000000, $001, '1E+3');
  test($3298000000000000, $000, '0E+300');
  test($2b90000000000000, $000, '0E-600');
  Test2('10e0', '10');
  Test2('1e1', '1E+1');
  Test2('10e-1', '1.0');
  Test2('1000000000000000000000000000000000000000',
    '1.000000000000000000000000000000000E+39',
    $304c314dc6448d93, $38c15b0a00000000);
  Test2('10000000000000000000000000000000000',
    '1.000000000000000000000000000000000E+34',
    $3042314dc6448d93, $38c15b0a00000000);
  Test2('1000000000000000000000000000000000',
    '1000000000000000000000000000000000',
    $3040314dc6448d93, $38c15b0a00000000);
  Test2('12345678901234567e6111', '1.2345678901234567E+6127',
    $5ffe000000000000, 12345678901234567);
  Test2('-100E-10', '-1.00E-8', QWord($b02c000000000000), 100);
  v.SetZero;
  for i := 0 to 4000 do
  begin
    if i > 1000 then
      inc(v.Bits.c[0], i * 7)
    else
      v.Bits.c[0] := i;
    str := v.ToText;
    Check(GetCardinal(pointer(str)) = v.Bits.c[0]);
    if i = 0 then
      continue;
    Check(v2.FromText(str) = dsvValue);
    Check(v2.Equals(v));
  end;
  for i := -1000 to 100 do
  begin
    v.FromInt32(i);
    str := v.ToText;
    Check(GetInteger(pointer(str)) = i);
    if i = 0 then
      continue;
    Check(v2.FromText(str) = dsvValue);
    Check(v2.Equals(v));
  end;
  v.FromCurr(0);
  Check(v.ToText = '0.0000');
  Check(v.ToCurr = 0);
  v.FromCurr(3.14);
  Check(v.ToText = '3.1400');
  for i := -160 to 160 do
  begin
    v.FromFloat(i / 4);
    v.ToText(str);
    Check(GetExtended(pointer(str)) * 4 = i);
    Check(v.ToFloat * 4 = i);
    v.FromCurr(i / 16);
    v.ToText(str);
    Check(StrToCurr64(pointer(str)) = i * 625);
    Check(v.ToCurr * 16 = i);
    o := NumberDecimal(i / 8);
    Check(v.FromVariant(o));
    Check(v.ToCurr * 8 = i);
  end;
end;

procedure TTestCoreProcess._BSON;
const
  BSONAWESOME = '{"BSON":["awesome",5.05,1986]}';
  BSONAWESOMEHEX = // BSONAWESOME as BSON binary, in hexadecimal for Delphi
    '310000000442534f4e002600000002300008000000617765736f6d6500' +
    '0131003333333333331440103200c20700000000';
  BSONID = '507F191E810C19729DE860EA';
  REGEX = '{"$regex":"acme.*corp","$options":"i"}';
  REGEX2 = '{name:"John",field:/acme.*corp/i}';

  procedure CheckRegEx(o: variant);
  var
    u, u2: RawUtf8;
  begin
    u := VariantSaveMongoJson(o, modMongoStrict);
    CheckEqual(u, '{"name":"John","field":' + REGEX + '}');
    u2 := VariantSaveMongoJson(o, modMongoStrict);
    CheckEqual(u, u2, 'call twice');
    u2 := VariantSaveJson(o);
    CheckEqual(u, u2);
    u := VariantSaveMongoJson(o, modMongoShell);
    CheckEqual(u, REGEX2);
  end;

var
  o, od, o2, value: variant;
  d, d2: TDateTime;
  oid, oid2: TBsonObjectID;
  oids: array of TBsonObjectID;
  bsonDat, temp, bin, awesomeBin: RawByteString;
  i, j: integer;
  b: PByte;
  elem, item: TBsonElement;
  iter: TBsonIterator;
  name, u, u1, u2, u3, json: RawUtf8;
  arr: TRawUtf8DynArray;
  st: string;
  timer: TPrecisionTimer;
  dec: TDecimal128;
  {$ifndef MONGO_OLDPROTOCOL}
  cursor: TMongoReplyCursor;

  procedure ReadMongoBatch(const body: RawUtf8);
  var
    reply: TMongoReply;
  begin
    // OP_MSG consists of the wire header, flags, section kind and BSON body.
    SetLength(reply, SizeOf(TMongoWireHeader) + 5);
    FillCharFast(pointer(reply)^, length(reply), 0);
    reply := reply + Bson(body);
    PMongoWireHeader(reply)^.MessageLength := length(reply);
    PMongoWireHeader(reply)^.OpCode := 2013;
    cursor.Init(nil, reply, 0);
    cursor.ExtractBatch;
  end;
  {$endif MONGO_OLDPROTOCOL}

  procedure CheckElemIsBsonArray;
  var
    b: PByte;
  begin
    Check(elem.Kind = betArray);
    Check(elem.Name = 'BSON');
    item.Index := -1;
    b := elem.Element;
    BsonParseLength(b, 38);
    Check(b = elem.Data.DocList);
    while item.FromNext(b) do
    begin
      case item.Index of
        0:
          Check(item.ToVariant = 'awesome');
        1:
          CheckSame(item.ToVariant, 5.05);
        2:
          Check(item.ToVariant = 1986);
      else
        Check(false);
      end;
    end;
  end;

begin
  awesomeBin := HexToBin(BSONAWESOMEHEX);
  if CheckFailed(BsonVariantType <> nil, 'no BsonVariantType') then
    exit;
  if CheckFailed(BsonVariantVType <> 0, 'no BsonVariantVType') then
    exit;
  CheckEqual(SizeOf(TDecimal128), 16);
  CheckEqual(ord(betEof), $00);
  CheckEqual(ord(betInt64), $12);
  CheckEqual(ord(betDecimal128), $13);
  CheckEqual(ord(bbtGeneric), $00);
  CheckEqual(ord(bbtMD5), $05);
  CheckEqual(ord(bbtEncryptedBsonValue), $06);
  CheckEqual(ord(bbtCompressedBsonColumn), $07);
  CheckEqual(ord(bbtUser), $80);
  {$ifndef MONGO_OLDPROTOCOL}
  ReadMongoBatch('{ok:1}');
  Check(cursor.Document[0].ok = 1, 'no batch');
  ReadMongoBatch('{cursor:{id:5200000123,firstBatch:[{qty:2}]},ok:1}');
  CheckEqual(cursor.DocumentCount, 1);
  CheckEqual(cursor.CursorID, Int64(5200000123), 'getMore required');
  Check(cursor.Next(bsonDat));
  CheckEqualHex(bsonDat, '0e00000010717479000200000000', 'next bson');
  ReadMongoBatch('{cursor:{id:0,nextBatch:[{qty:3}]},ok:1}');
  CheckEqual(cursor.CursorID, 0, 'last batch');
  ReadMongoBatch('{cursor:{id:0,firstBatch:[{qty:7},{qty:12}]},ok:1}');
  Check(cursor.Document[1].qty = 12);
  Check(cursor.Document[0].qty = 7);
  {$endif MONGO_OLDPROTOCOL}
  CheckEqual(SizeOf(TBsonObjectID), 12);
  CheckEqual(SizeOf(TBsonVariantData), SizeOf(variant));
  Check(@PBsonVariantData(nil)^.VBlob = @PVarData(nil)^.VAny);
  Check(@PBsonVariantData(nil)^.VText = @PVarData(nil)^.VAny);
  // see http://docs.mongodb.org/manual/reference/object-id
  oid.FromText('507f191e810c19729de860ea');
  CheckEqual(oid.UnixCreateTime, bswap32($507f191e));
  u := oid.ToText;
  CheckEqual(u, BSONID);
  o := ObjectID('507f191e810c19729de860ea');
  CheckEqual(TVarData(o).VType, BsonVariantVType);
  CheckEqual(BsonVariantVType, BsonVariantType.VarType);
  u := ToUtf8(string(o));
  Check(u = BSONID, 'variant bsonid to string');
  d2 := Iso8601ToDateTime('2012-10-17T20:46:22');
  od := d2;
  Check(TVarData(od).VType = varDate);
  {$ifdef FPC} // FPC doesn't allow direct cast from varDate to double :(
  CheckSame(TVarData(od).VDate, d2);
  d := double(o);
  {$else}
  CheckSame(od, d2);
  d := o;
  {$endif FPC}
  DateTimeToIso8601StringVar(d, 'T', st);
  CheckSame(d, d2, 1E-4, st);
  CheckSame(o, d2, 1E-4, st);
  CheckSame(TBsonVariantData(o).VObjectID.CreateDateTime, d2, 1E-4);
  o2 := o;
  Check(double(o) = double(o2));
  o := ObjectID;
  Check(Abs(NowUtc - double(o)) < 0.1);
  oid.FromTextU(ToUtf8(string(o)));
  Check(Abs(NowUtc - oid.CreateDateTime) < 0.1);
  oid2.ComputeNew;
  Check(oid.MachineID.b1 = oid2.MachineID.b1);
  Check(oid.MachineID.b2 = oid2.MachineID.b2);
  Check(oid.MachineID.b3 = oid2.MachineID.b3);
  Check(oid.ProcessID = oid2.ProcessID);
  o2 := ObjectID;
  {$ifdef FPC} // FPC bug: sysvartotdatetime doesn't handle custom variants :(
  Check(double(o2) >= double(o), o);
  {$else}
  Check(TDateTime(o2) >= TDateTime(o), o);
  {$endif FPC}
  oid2.ComputeNew;
  j := 100000;
  timer.Start;
  for i := 1 to j do
  begin
    oid.ComputeNew;
    Check(not oid.Equal(oid2));
    oid2 := oid;
    Check(oid.Equal(oid2));
  end;
  NotifyTestSpeed('TBsonObjectID.ComputeNew', j, 0, @timer);
  SetLength(oids, 300);
  for i := 0 to high(oids) do
  begin
    oids[i].ComputeNew;
    for j := 0 to i - 1 do
      Check(not oids[i].Equal(oids[j]), '24 bit collision');
  end;
  //Check(GetCurrentProcessId<>oid.ProcessID,'Expected overflow');
  o := _Json('{"double_params":[-12.12345678,-9.9E-15,-9.88E-15,-9E-15]}',
    [dvoReturnNullForUnknownProperty, dvoAllowDoubleValue]);
  json := TDocVariantData(o).ToJson;
  {$ifndef EXTENDEDTOSHORT_USESTR}
  check(json = '{"double_params":[-12.12345678,-9.9E-15,-9.88E-15,-9E-15]}');
  {$endif EXTENDEDTOSHORT_USESTR}
  CheckSame(double(TDocVariantData(o).A['double_params'].value[1]), -9.9E-15);
  // floats are stored as varCurrency by default in _Json()
  o := _Json('{"value":99.99}');
  d := _Safe(o)^.D['value'];
  CheckSame(d, 99.99, DOUBLE_SAME, '99.99');
  CheckEqual(DoubleToStr(d), '99.99');
  // see http://bsonspec.org/#/specification
  o := _Json('{"hello": "world"}');
  bsonDat := Bson(TDocVariantData(o));
  Check(bsonDat = mormot.core.text.HexToBin('160000000268656C6C6F0006000000776F726C640000'));
  b := pointer(bsonDat);
  Check(BsonParseLength(b, $16) = length(bsonDat));
  Check(elem.FromNext(b));
  Check(elem.Kind = betString);
  Check(elem.Name = 'hello');
  Check(elem.Data.Text = 'world');
  Check(not elem.FromNext(b));
  Check(elem.Kind = betEof);
  u := BsonToJson(pointer(bsonDat), betDoc, length(bsonDat));
  CheckEqual(u, '{"hello":"world"}');
  elem.FromDocument(bsonDat);
  Check(elem.Kind = betDoc);
  Check(elem.DocItemToVariant('hello', value));
  check(value = 'world');
  Check(not elem.DocItemToVariant('hello2', value));
  Check(elem.DocItemToRawUtf8('hello') = 'world');
  Check(elem.DocItemToRawUtf8('hello2') = '');
  Check(elem.DocItemToInteger('hello', 1234) = 1234);
  Check(iter.Init(bsonDat));
  Check(iter.Next);
  Check(iter.Item.Kind = betString);
  Check(iter.Item.Name = 'hello');
  Check(iter.Item.Data.Text = 'world');
  Check(not iter.Next);
  b := pointer(bsonDat);
  BsonParseLength(b);
  Check(BsonParseNextElement(b, name, value));
  Check(name = 'hello');
  Check(value = 'world');
  Check(not BsonParseNextElement(b, name, value));
  o := _Json('{"BSON": ["awesome", 5.05, 1986]}');
  bsonDat := Bson(TDocVariantData(o));
  Check(length(bsonDat) = $31);
  Check(bsonDat = awesomeBin);
  b := pointer(bsonDat);
  Check(BsonParseLength(b, $31) = length(bsonDat));
  Check(elem.FromNext(b));
  CheckElemIsBsonArray;
  Check(not elem.FromNext(b));
  Check(elem.Kind = betEof);
  u := BsonToJson(pointer(bsonDat), betDoc, length(bsonDat));
  CheckEqual(u, BSONAWESOME);
  u := VariantSaveMongoJson(o, modMongoStrict);
  CheckEqual(u, BSONAWESOME);
  u := VariantSaveJson(o);
  CheckEqual(u, BSONAWESOME);
  Check(Bson(['BSON', _Arr(['awesome', 5.05, 1986])]) = bsonDat);
  o2 := BsonVariantType[bsonDat];
  Check(VariantSaveJson(o2) = u);
  o2 := BsonVariant('{"BSON": ["awesome", 5.05, 1986]}');
  u := VariantSaveMongoJson(o2, modMongoStrict);
  CheckEqual(u, BSONAWESOME);
  o2 := BsonVariant(['BSON', _Arr(['awesome', 5.05, 1986])]);
  CheckEqual(VariantSaveMongoJson(o2, modMongoStrict), BSONAWESOME);
  o2 := BsonVariant(TDocVariantData(o));
  CheckEqual(VariantSaveMongoJson(o2, modMongoStrict), BSONAWESOME);
  o2 := BsonVariant('{%:[?,?,?]}', ['BSON'], ['awesome', 5.05, 1986]);
  CheckEqual(VariantSaveMongoJson(o2, modMongoStrict), BSONAWESOME);
  b := pointer(bsonDat);
  u := ToUtf8(string(o2));
  CheckEqual(u, '{BSON:["awesome",5.05,1986]}', 'TBsonVariant: mongoShell syntax');
  BsonParseLength(b);
  Check(BsonParseNextElement(b, name, value, asDocVariantPerReference));
  Check(name = 'BSON');
  elem.FromVariant(name, value, temp);
  CheckElemIsBsonArray;
  Check(not BsonParseNextElement(b, name, value));
  o := BsonDocumentToDoc(bsonDat);
  CheckEqual(TVarData(o).VType, DocVariantVType);
  CheckEqual(DocVariantVType, DocVariantType.VarType);
  Check(DocVariantType.IsOfType(o));
  Check(o.Name(0) = 'BSON');
  Check(o._(0)._Kind = ord(dvArray));
  Check(o.bson._Kind = ord(dvArray));
  Check(o.bson._count = 3);
  Check(o.bson._(0) = 'awesome');
  CheckSame(double(o.bson._(1)), 5.05);
  Check(o.bson._(2) = 1986);
  Check(o.dummy = null);
  {$ifndef DISPINVOKE_NO_OLESTR} // 'bson' 'dummy' invalid OleStr constants
  Check(o.Exists('bson'), 'exists');
  Check(not o.Exists('dummy'));
  Check(o.NameIndex('bson') = 0, 'nameindex');
  Check(o.NameIndex('dummy') < 0);
  {$endif DISPINVOKE_NO_OLESTR}
  DocVariantData(o.bson).ToRawUtf8DynArray(arr);
  Check(length(arr) = 3);
  Check(RawUtf8ArrayToCsv(arr) = 'awesome,5.05,1986');
  Check(DocVariantData(o.bson).ToJson = '["awesome",5.05,1986]');
  u := '{"BSON":["awesome",5.05,1986],"name":"John","one":1.2}';
  _Json(u, o);
  Check(VariantSaveJson(BsonVariant(u)) = u);
  bsonDat := Bson(TDocVariantData(o));
  b := pointer(bsonDat);
  BsonParseLength(b);
  Check(BsonParseNextElement(b, name, value));
  Check(name = 'BSON');
  elem.FromVariant(name, value, temp);
  CheckElemIsBsonArray;
  Check(BsonParseNextElement(b, name, value));
  Check(name = 'name');
  Check(value = 'John');
  elem.FromVariant(name, value, temp);
  Check(elem.name = 'name');
  Check(elem.Data.Text = 'John');
  Check(BsonParseNextElement(b, name, value));
  Check(name = 'one');
  CheckSame(value, 1.2);
  elem.FromVariant(name, value, temp);
  Check(elem.name = 'one');
  CheckSame(unaligned(PDouble(elem.Element)^), 1.2);
  Check(not BsonParseNextElement(b, name, value));
  Check(BsonToJson(pointer(bsonDat), betDoc, length(bsonDat)) = u);
  elem.FromVariant('test', o, temp);
  Check(elem.Name = 'test');
  Check(elem.Kind = betDoc);
  Check(VariantSaveMongoJson(o, modMongoStrict) = u);
  Check(VariantSaveMongoJson('test', modMongoStrict) = '"test"');
  Check(VariantSaveMongoJson(1.5, modMongoStrict) = '1.5');
  Check(VariantSaveMongoJson(_Json('{BSON:["awesome",5.05,1986]}'),
    modMongoStrict) = BSONAWESOME);
  Check(VariantSaveMongoJson(_JsonFast('{ BSON : ["awesome", 5.05, 1986] }'),
    modMongoStrict) = BSONAWESOME);
  Check(VariantSaveMongoJson(_JsonFast('{ ''BSON'' : ["awesome", 5.05, 1986] } '),
    modMongoStrict) = BSONAWESOME);
  Check(VariantSaveJson(o) = u);
  Check(VariantSaveJson('test') = '"test"');
  u1 := VariantSaveJson(1.12345);
  CheckEqual(u1, '1.12345');
  Check(VariantSaveJson(_Json('{BSON:["awesome",5.05,1986]}')) = BSONAWESOME);
  Check(VariantSaveJson(_JsonFast('{ BSON : ["awesome", 5.05, 1986] }')) = BSONAWESOME);
  Check(VariantSaveJson(_JsonFast('{ ''BSON'' : ["awesome", 5.05, 1986] } ')) = BSONAWESOME);
  Check(Bson('{BSON:["awesome",5.05,1986]}', [], []) = awesomeBin);
  Check(Bson('{ BSON : ["awesome", 5.05, 1986] }', [], []) = awesomeBin);
  Check(Bson('{ ''BSON'' : ["awesome", 5.05, 1986] } ', [], []) = awesomeBin);
  Check(Bson('{%:[?,?,?]}', ['BSON'], ['awesome', 5.05, 1986]) = awesomeBin);
  Check(Bson('{%:?}', ['BSON'], [_Arr(['awesome', 5.05, 1986])]) = awesomeBin);
  Check(Bson(['BSON', '[', 'awesome', 5.05, 1986, ']']) = awesomeBin);
  temp := Bson(['BSON', '[', 'awesome', 5.05, 1986]);
  Check(temp = awesomeBin);
  temp := Bson(['BSON', '[', 'awesome', 5.05, 1986]);
  Check(temp = awesomeBin);
  o2 := BsonVariantType[bsonDat];
  Check(VariantSaveJson(o2) = u);
  _Json('{BSON: ["test", 5.05, 1986]}', o);
  Check(VariantSaveMongoJson(o, modMongoStrict) = '{"BSON":["test",5.05,1986]}');
  u := VariantSaveMongoJson(_Obj(['name', 'John', 'doc', _Obj(['one', 1, 'two',
    _Arr(['one', 2])])]), modMongoStrict);
  CheckEqual(u, '{"name":"John","doc":{"one":1,"two":["one",2]}}');
  Check(VariantSaveJson(BsonVariant(u)) = u);
  Check(BsonDocumentToJson(BsonFieldSelector(['a', 'b', 'c'])) = '{"a":1,"b":1,"c":1}');
  Check(BsonDocumentToJson(BsonFieldSelector('a,b,c')) = '{"a":1,"b":1,"c":1}');
  Check(VariantSaveMongoJson(BsonVariantFieldSelector(['a', 'b', 'c']),
    modMongoShell) = '{a:1,b:1,c:1}');
  Check(VariantSaveMongoJson(BsonVariantFieldSelector('a,b,c'), modMongoShell) =
    '{a:1,b:1,c:1}');
  o := _Obj(['id', ObjectID(BSONID), 'name', 'John', 'date', variant(d2)]);
  u := VariantSaveMongoJson(o, modNoMongo);
  u2 := FormatUtf8('{"id":"%","name":"John","date":"%"}', [BSONID, st]);
  CheckEqual(u, u2);
  u3 := VariantSaveJson(BsonVariant(u));
  Check(u3 = FormatUtf8('{"id":"%","name":"John","date":{"$date":"%"}}',
    [BSONID, st]));
  u3 := VariantSaveMongoJson(BsonVariant(u), modNoMongo);
  Check(u3 = u);
  u := VariantSaveMongoJson(o, modMongoShell);
  CheckEqual(u, FormatUtf8('{id:ObjectId("%"),name:"John",date:ISODate("%")}',
    [BSONID, st]));
  u3 := VariantSaveJson(BsonVariant(u));
  u := VariantSaveJson(o);
  CheckEqual(u, FormatUtf8('{"id":{"$oid":"%"},"name":"John","date":"%"}',
    [BSONID, st]));
  u := VariantSaveMongoJson(o, modMongoStrict);
  CheckEqual(u, FormatUtf8('{"id":{"$oid":"%"},"name":"John","date":{"$date":"%"}}',
    [BSONID, st]));
  CheckEqual(u3, u);
  _Json(u, o2);
  u := VariantSaveMongoJson(o2, modMongoShell);
  CheckEqual(u, FormatUtf8('{id:ObjectId("%"),name:"John",date:ISODate("%")}',
    [BSONID, st]));
  _Json(u, o2);
  u := VariantSaveMongoJson(o2, modNoMongo);
  CheckEqual(u, u2);
  o2 := _JsonFmt('{ id: objectID( "%" ) , name: "John", date: new date( "%" ) }',
    [BSONID, st], []);
  u := VariantSaveMongoJson(o2, modNoMongo);
  CheckEqual(u, u2);
  o2 := _JsonFmt('{id:objectID(?),name:?,date:ISODate(?)}', [],
    [BSONID, 'John', st]);
  u := VariantSaveMongoJson(o2, modNoMongo);
  CheckEqual(u, u2);
  u := VariantSaveMongoJson(o2, modMongoShell);
  CheckEqual(u, FormatUtf8('{id:ObjectId("%"),name:"John",date:ISODate("%")}',
    [BSONID, st]));
  _Json(u, o2);
  u := VariantSaveMongoJson(o2, modNoMongo);
  CheckEqual(u, u2);
  bin := VariantSave(o2);
  u := VariantSaveMongoJson(VariantLoad(bin, @JSON_[mFast]), modNoMongo);
  CheckEqual(u, u2);
  check(VariantSaveMongoJson(VariantLoad(bin, @JSON_[mFast]), modNoMongo)
    = u2, 'twice to ensure bin is untouched');
  u := VariantSaveMongoJson(_Json('{id:ObjectId(),name:"John"}'), modNoMongo);
  Check(IdemPChar(Pointer(u), '{"ID":"'), 'ObjectId() constructor ');
  Check(PosEx('","name":"John"}', u) = 32);
  u2 := VariantSaveMongoJson(_Json('{id:ObjectId(),name:"John"}'), modNoMongo);
  Check(u2 <> u, 'should be genuine');
  o := _JsonFmt('{type:{$in:?}}', [], [_Arr(['food', 'snack'])]);
  u := VariantSaveJson(o);
  CheckEqual(u, '{"type":{"$in":["food","snack"]}}');
  u := VariantSaveMongoJson(o, modMongoShell);
  CheckEqual(u, '{type:{$in:["food","snack"]}}');
  o := _Json('{"hello": null}');
  Check(TVarData(o).VType = DocVariantVType);
  check(string(o) = '{"hello":null}');
  o := _Json('{ hello : true }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"hello":true}', 'boolean not relaxed');
  o := _Json('{ hello : ''true'' }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"hello":"true"}', 'boolean not relaxed');
  o := _Json('{"hello": world }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"hello":"world"}', 'relaxed json object');
  o := _Json('{ hello = [ one country , one nation ] }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"hello":["one country","one nation"]}', 'relaxed json array');
  o := _Json('{ hello = [ one = 1 , two = 10 ] }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"hello":["one = 1","two = 10"]}', 'relaxed json = array');
  o := _Json('{ static = [ 192168, 192169 ] }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"static":[192168,192169]}', 'numbers');
  o := _Json('{ static = [ 192.168.0.1, 192.168.0.20 ] }');
  u := VariantSaveJson(o);
  CheckEqual(u, '{"static":["192.168.0.1","192.168.0.20"]}', 'relaxed ip');
  CheckRegEx(_Json(
    '{name:"John",field:{ "$regex": "acme.*corp", $options: "i" }}'));
  CheckRegEx(_Json(
    '{name:"John",field:{ "$regex": "acme.*corp", "$options": "i" }}'));
  CheckRegEx(_Json(REGEX2));
  CheckRegEx(_JsonFast(
    '{name = "John", field = { "$regex": "acme.*corp", $options: "i" }}'));
  CheckRegEx(_JsonFast(REGEX2));
  temp := Bson(REGEX2);
  b := pointer(temp);
  u := BsonToJson(b, betDoc, 0, modMongoStrict);
  CheckEqual(u, '{"name":"John","field":' + REGEX + '}');
  o2 := BsonVariant(REGEX2);
  Check(string(o2) = '{name:"John",field:/acme.*corp/i}', 'MongoShell in string cast');
  Check(VariantSaveJson(o2) = u);
  temp := Bson('{name:?,field:/%/i}', ['acme.*corp'], ['John']);
  b := pointer(temp);
  u2 := BsonToJson(b, betDoc, 0, modMongoStrict);
  CheckEqual(u, u2);
  u := VariantSaveMongoJson(_Json(
    '{name:"John",date: new date() , field: /acme.*corp/i}'), modMongoStrict);
  u2 := VariantSaveMongoJson(_Json(
    '{name:"John",date:new date(),field:/acme.*corp/i}'), modMongoStrict);
  o := _Json(u);
  o2 := _Json(u2);
  Check(o.name = o2.name);
  d := TDateTime(o.date);
  d2 := TDateTime(o2.date);
  Check(d > NowUtc - 1);
  Check(d2 - d < 0.1);
  u := VariantSaveMongoJson(o.Field, modMongoStrict);
  u2 := VariantSaveMongoJson(o2.Field, modMongoStrict);
  CheckEqual(u, u2);
  CheckEqual(u, REGEX);
  u := VariantSaveMongoJson(o.Field, modMongoShell);
  u2 := VariantSaveMongoJson(o2.Field, modMongoShell);
  CheckEqual(u, u2);
  CheckEqual(u, '/acme.*corp/i');
  u := VariantSaveMongoJson(o.Field, modMongoStrict);
  u2 := VariantSaveMongoJson(o2.Field, modMongoStrict);
  CheckEqual(u, u2);
  CheckEqual(u, REGEX);
  u := VariantSaveJson(o.Field);
  u2 := VariantSaveJson(o2.Field);
  CheckEqual(u, u2);
  CheckEqual(u, REGEX);
  o := _Json('{ tags: { $in: [ /^be/, /^st/ ] } }');
  u := VariantSaveMongoJson(o, modMongoStrict);
  CheckEqual(u,
    '{"tags":{"$in":[{"$regex":"^be","$options":""},{"$regex":"^st","$options":""}]}}');
  temp := Bson(u, [], []);
  b := pointer(temp);
  u2 := VariantSaveMongoJson(o, modMongoShell);
  Check(u2 = '{tags:{$in:[/^be/,/^st/]}}');
  u := VariantSaveMongoJson(_Json(u), modMongoShell);
  CheckEqual(u, u2);
  u2 := BsonToJson(b, betDoc, 0, modMongoShell);
  CheckEqual(u, u2);
  temp := Bson('{id:ObjectId(),doc:{name:?,date:ISODate(?)}}', [],
    ['John', NowUtc]);
  b := pointer(temp);
  u := BsonToJson(b, betDoc, 0, modMongoShell);
  Check(IdemPChar(pointer(u), '{ID:OBJECTID("'));
  Check(PosEx('"),doc:{name:"John",date:ISODate("', u) > 10);
  u := BsonDocumentToJson(Bson(['doc', '{', 'name', 'John', 'year', 1982, '}',
    'id', 123]));
  CheckEqual(u, '{"doc":{"name":"John","year":1982},"id":123}');
  u := BsonDocumentToJson(Bson(['doc', '{', 'name', 'John', 'abc', '[', 'a', 'b',
    'c', ']', '}', 'id', 123]));
  CheckEqual(u, '{"doc":{"name":"John","abc":["a","b","c"]},"id":123}');
  o2 := NumberDecimal('123.5600');
  u := VariantSaveJson(o2);
  CheckEqual(u, '{"$numberDecimal":"123.5600"}');
  o := _Json('{ num: ' + u + '}');
  u := VariantSaveMongoJson(o, modMongoStrict);
  CheckEqual(u, '{"num":{"$numberDecimal":"123.5600"}}');
  u := VariantSaveMongoJson(o, modMongoShell);
  CheckEqual(u, '{num:NumberDecimal("123.5600")}');
  o := BsonVariant(['num', o2]);
  u := VariantSaveMongoJson(o, modMongoStrict);
  CheckEqual(u, '{"num":{"$numberDecimal":"123.5600"}}');
  u := VariantSaveMongoJson(o, modMongoShell);
  CheckEqual(u, '{num:NumberDecimal("123.5600")}');
  o := _ObjFast(['num', o2]);
  u := VariantSaveMongoJson(o, modMongoStrict);
  CheckEqual(u, '{"num":{"$numberDecimal":"123.5600"}}');
  o2 := _JsonFast(u);
  {$ifdef FPC} // TCustomVariantType.CompareOp not yet supported :(
  check(string(o) = string(o2), 'o=o2');
  {$else}
  check(o = o2, 'o=o2');
  {$endif FPC}
  u := VariantSaveMongoJson(o, modMongoShell);
  CheckEqual(u, '{num:NumberDecimal("123.5600")}');
  o2 := _JsonFast(u);
  {$ifdef FPC} // TCustomVariantType.CompareOp not yet supported :(
  check(string(o) = string(o2), 'o=o2');
  {$else}
  check(o = o2, 'o=o2');
  {$endif FPC}
  temp := Bson(u, [], []);
  b := pointer(temp);
  u2 := BsonToJson(b, betDoc, 0, modMongoShell);
  CheckEqual(u, u2);
  u2 := BsonToJson(b, betDoc, 0, modMongoStrict);
  check(u2 = '{"num":{"$numberDecimal":"123.5600"}}');
  check(dec.FromVariant(o2.num));
  check(dec.ToText = '123.5600');
  o2 := dec.ToVariant;
  u := VariantSaveJson(o2);
  CheckEqual(u, '{"$numberDecimal":"123.5600"}');
end;

procedure TTestCoreProcess.TDocVariantDepth;
const
  MAX_DEPTH = 501;
  NO_GUESS = JSON_FAST + [dvoJsonParseDoNotGuessCount];
  EMBEDDED = NO_GUESS + [dvoJsonObjectParseWithinString];
var
  a, o, m, e, prefix, deep: RawUtf8;
  depth, i, mode: integer;
  opt: TDocVariantOptions;
  v: variant;

  procedure CheckTree(Value: PVariant; Levels, RootIndex: integer;
    EmptyLeaf: boolean);
  var
    d: PDocVariantData;
    i: integer;
  begin
    // inspect the parsed tree without invoking the recursive JSON serializer
    for i := 1 to Levels do
    begin
      d := pointer(Value);
      if CheckFailed(d^.VarType = DocVariantVType, 'nested document') then
        exit;
      if EmptyLeaf and (i = Levels) then
      begin
        CheckEqual(d^.Count, 0, 'empty leaf');
        exit;
      end;
      if CheckFailed(d^.Count > RootIndex, 'nested value') then
        exit;
      if i <> 1 then
        CheckEqual(d^.Count, 1);
      Value := pointer(d^.Values);
      inc(Value, RootIndex);
      RootIndex := 0;
    end;
    Check(Value^ = 1, 'scalar leaf');
  end;

  procedure CheckDepth(const Json: RawUtf8; Levels: integer;
    Options: TDocVariantOptions; RootCapacity: integer = 0;
    RootIndex: integer = 0; EmptyLeaf: boolean = false);
  var
    doc: TDocVariantData;
    tmp: TSynTempBuffer;
    info: TGetJsonField;
    value: variant;
    ok, parsed: boolean;
    context: string;
  begin
    context := Format('depth=%d cap=%d index=%d no-guess=%d embedded=%d',
      [Levels, RootCapacity, RootIndex, ord(dvoJsonParseDoNotGuessCount in Options),
       ord(dvoJsonObjectParseWithinString in Options)]);
    ok := Levels <= MAX_DEPTH;
    if RootCapacity = 0 then
      parsed := doc.InitJson(Json, Options)
    else
    begin
      tmp.Init(Json);
      try
        parsed := doc.InitJsonInPlace(tmp.buf, Options, nil, RootCapacity) <> nil;
      finally
        tmp.Done;
      end;
    end;
    try
      Check(parsed = ok, 'InitJson / InitJsonInPlace: ' + context);
      if parsed and ok then
      begin
        CheckTree(pointer(@doc), Levels, RootIndex, EmptyLeaf);
        if RootIndex <> 0 then // large first property aborted the root guess
          Check(dvoJsonParseDoNotGuessCount in doc.Options, 'prefetch aborted');
      end
      else if not parsed then
      begin
        CheckEqual(doc.Count, 0, 'failed parse count');
        CheckEqual(doc.Capacity, 0, 'failed parse capacity');
        Check(doc.Names = nil, 'failed parse names');
      end;
    finally
      doc.Clear;
    end;
    // other public entry point: verify the caller's cursor and delimiter, too
    tmp.Init(Json + ',42');
    try
      info.Json := tmp.buf;
      info.EndOfObject := '}'; // stale object delimiter must not hide an error
      JsonToAnyVariant(value, info, @Options);
      Check((info.Json <> nil) = ok, 'JsonToAnyVariant: ' + context);
      if info.Json <> nil then
      begin
        Check(info.EndOfObject = ',', 'outer delimiter');
        Check(info.Json^ = '4', 'outer cursor');
        if ok then
          CheckTree(@value, Levels, RootIndex, EmptyLeaf);
      end
      else
      begin
        Check(info.EndOfObject = ' ', 'failed parse delimiter');
        Check(TVarData(value).VType = varEmpty, 'failed parse variant');
      end;
    finally
      VarClear(value);
      tmp.Done;
    end;
  end;

begin
  Join(['{"a":"', RawUtf8OfChar('x', 70000), '","b":'], prefix);
  for depth := MAX_DEPTH - 1 to MAX_DEPTH + 1 do
  begin
    Join([RawUtf8OfChar('[', depth), '1',  RawUtf8OfChar(']', depth)], a);
    Join([RawUtf8OfChar('[', depth), RawUtf8OfChar(']', depth)], e);
    o := '1';
    m := '1';
    for i := 1 to depth do
    begin
      o := Join(['{"a":', o, '}']);
      if odd(i) then
        m := Join(['[', m, ']'])
      else
        m := Join(['{"a":', m, '}']);
    end;
    for mode := 0 to 1 do
    begin
      opt := JSON_FAST;
      if mode <> 0 then
        include(opt, dvoJsonParseDoNotGuessCount);
      CheckDepth(a, depth, opt);
      CheckDepth(o, depth, opt);
      CheckDepth(m, depth, opt);
      CheckDepth(e, depth, opt, 0, 0, true);
    end;
    // an explicit root capacity skips the first capacity guess
    CheckDepth(a, depth, JSON_FAST, 1);
    CheckDepth(o, depth, JSON_FAST, 1);
    // issue #841: the 64KB prefetch abort must not disable the depth limit
    deep := RawUtf8OfChar('[', depth - 1) + '1' + RawUtf8OfChar(']', depth - 1);
    CheckDepth(prefix + deep + '}', depth, JSON_FAST, 0, 1);
    // a JSON document decoded from a string shares the outer depth budget
    CheckDepth('{"a":"' + deep + '"}', depth, EMBEDDED);
    CheckDepth('["' + deep + '"]', depth, EMBEDDED);
    // top-level quoted JSON starts its own budget
    opt := EMBEDDED;
    Check(VariantLoadJson(v, '"' + a + '"', @opt) = (depth <= MAX_DEPTH),
      'quoted root depth');
    if depth <= MAX_DEPTH then
      CheckTree(@v, depth, 0, false)
    else
      Check(TVarData(v).VType = varEmpty);
    VarClear(v);
  end;
  // the exact reported reproducer (including the outer object = 601 levels)
  CheckDepth(prefix + RawUtf8OfChar('[', 600) + RawUtf8OfChar(']', 600) + '}',
    601, JSON_FAST, 0, 1, true);
  // depth counts open containers, not the total number of containers visited
  deep := RawUtf8OfChar('[', 500) + '1' + RawUtf8OfChar(']', 500);
  CheckDepth('[' + deep + ',' + deep + ']', MAX_DEPTH, NO_GUESS);
  // restore the enclosing cursor after parsing a deeply nested quoted document
  CheckDepth('{"a":"' + deep + '","b":2}', MAX_DEPTH, EMBEDDED);
end;

type
  TDocFlag = (dfFirstFlag, dfSecondFlag, dfThirdFlag);
  TDocFlags = set of TDocFlag;
  TDocWideFlag = (
    df00, df01, df02, df03, df04, df05, df06, df07,
    df08, df09, df10, df11, df12, df13, df14, df15,
    df16, df17, df18, df19, df20, df21, df22, df23,
    df24, df25, df26, df27, df28, df29, df30, df31,
    df32, df33, df34, df35, df36, df37, df38, df39,
    df40, df41, df42, df43, df44, df45, df46, df47,
    df48, df49, df50, df51, df52, df53, df54, df55,
    df56, df57, df58, df59, df60, df61, df62, df63);
  TDocWideFlags = set of TDocWideFlag;

function TTestCoreProcess.CompareRow(const V1, V2: variant): PtrInt;
begin
  result := VariantCompare(V1, V2);
end;

procedure TTestCoreProcess._TDocVariant;

  procedure CheckBulkDelete;
  var
    doc, copydoc: TDocVariantData;
    ndx: array[0..2] of integer;
    i: PtrInt;
    json: RawUtf8;
  begin
    try
      Check(doc.InitJson('["head",null,{"a":"b"},[1,2],"tail",null]', JSON_FAST));
      doc.Capacity := 32;
      copydoc := doc;
      json := doc.ToJson;
      ndx[0] := 1;
      ndx[1] := 1;
      CheckEqual(doc.DeleteSeveral(pointer(@ndx[0]), 2), 0); // duplicate
      ndx[0] := 3;
      CheckEqual(doc.DeleteSeveral(pointer(@ndx[0]), 2), 0); // unsorted
      ndx[0] := -1;
      CheckEqual(doc.DeleteSeveral(pointer(@ndx[0]), 2), 0);
      ndx[0] := 1;
      ndx[1] := doc.Count;
      CheckEqual(doc.DeleteSeveral(pointer(@ndx[0]), 2), 0);
      CheckEqual(doc.DeleteSeveral(nil, 0), 0);
      CheckEqual(doc.DeleteRange(1, MaxInt), 0);
      CheckEqual(doc.ToJson, json);
      ndx[0] := 0;
      ndx[1] := 2;
      ndx[2] := 5;
      CheckEqual(doc.DeleteSeveral(pointer(@ndx[0]), 3), 3);
      CheckEqual(doc.ToJson, '[null,[1,2],"tail"]');
      CheckEqual(doc.Capacity, 32);
      CheckEqual(copydoc.ToJson, json);
      for i := doc.Count to doc.Capacity - 1 do
        Check(VarIsEmpty(doc.Values[i]));
      CheckEqual(doc.DeleteRange(1, 2), 2); // tail range
      CheckEqual(doc.ToJson, '[null]');
      CheckEqual(doc.DeleteRange(0, 1), 1);
      CheckEqual(doc.ToJson, '[]');
      CheckEqual(doc.Capacity, 0);
      doc.AddItem(42);
      CheckEqual(doc.ToJson, '[42]');
      doc.Clear;
      Check(doc.InitJson('[0,1,2,3,4]', JSON_FAST));
      ndx[0] := 1;
      ndx[1] := 2;
      CheckEqual(doc.DeleteSeveral(pointer(@ndx[0]), 2), 2);
      CheckEqual(doc.ToJson, '[0,3,4]');
      copydoc.Clear;
      copydoc := doc;
      CheckEqual(doc.DeleteRange(0, 3), 3);
      CheckEqual(doc.Capacity, 0);
      CheckEqual(copydoc.ToJson, '[0,3,4]');
      doc.Clear;
      copydoc.Clear;
      Check(doc.InitJson('{"dropA":"x","keep":{"x":1},"DROPb":[2],"tail":3}',
        JSON_FAST));
      doc.Capacity := 32;
      copydoc := doc;
      json := doc.ToJson;
      CheckEqual(doc.DeleteByStartName('missing', 0), 0);
      CheckEqual(doc.DeleteByStartName('drop', 0), 2);
      CheckEqual(doc.ToJson, '{"keep":{"x":1},"tail":3}');
      CheckEqual(doc.Capacity, 32);
      CheckEqual(copydoc.ToJson, json);
      for i := doc.Count to doc.Capacity - 1 do
      begin
        CheckEqual(doc.Names[i], '');
        Check(VarIsEmpty(doc.Values[i]));
      end;
      CheckEqual(doc.DeleteRange(0, 2), 2);
      CheckEqual(doc.ToJson, '{}');
      CheckEqual(doc.Capacity, 0);
      doc.AddValue('new', 42);
      CheckEqual(doc.ToJson, '{"new":42}');
      doc.Clear;
      Check(doc.InitJson('[1,2,1,3,1]', JSON_FAST));
      CheckEqual(doc.DeleteByValue(1), 3);
      CheckEqual(doc.ToJson, '[2,3]');
      CheckEqual(doc.DeleteByValue(1), 0);
      doc.Clear;
      Check(doc.InitJson('["a","B","A","b"]', JSON_FAST));
      CheckEqual(doc.DeleteByValue('a', false), 1);
      CheckEqual(doc.ToJson, '["B","A","b"]');
      CheckEqual(doc.DeleteByValue('b', true), 2);
      CheckEqual(doc.ToJson, '["A"]');
      doc.Clear;
      Check(doc.InitJson('[null,1,null,2,null]', JSON_FAST));
      CheckEqual(doc.DeleteByValue(Null), 3);
      CheckEqual(doc.ToJson, '[1,2]');
      CheckEqual(doc.DeleteByValue(Null), 0);
      doc.Clear;
      Check(doc.InitJson('{"a":null,"b":1,"c":null}', JSON_FAST));
      CheckEqual(doc.DeleteByValue(Null), 2);
      CheckEqual(doc.ToJson, '{"b":1}');
      doc.Clear;
      Check(doc.InitJson('[null,null]', JSON_FAST));
      CheckEqual(doc.DeleteByValue(Null), 2);
      CheckEqual(doc.Capacity, 0);
    finally
      doc.Clear;
      copydoc.Clear;
    end;
  end;

  procedure CheckSharedNames;
  var
    doc: TDocVariantData;
    v1, v2: variant;
    i: PtrInt;

    procedure CheckCopy(const Expected: RawUtf8);
    begin
      CheckEqual(_Safe(v2)^.ToJson, Expected);
      CheckEqual(_Safe(v1)^.ToJson, '{"p.c":3,"p.a":1,"p.b":2}', 'source');
      v2 := v1;
    end;

    procedure CheckInPlace(const Expected: RawUtf8);
    begin
      CheckEqual(_Safe(v1)^.ToJson, Expected);
      CheckEqual(_Safe(v2)^.ToJson, Expected);
      Check(pointer(_Safe(v1)^.Names) = pointer(_Safe(v2)^.Names), 'names');
      Check(pointer(_Safe(v1)^.Values) = pointer(_Safe(v2)^.Values), 'values');
    end;

  begin
    // a copy by value shares Names[] with its source, but not Values[]
    v1 := _Json('{"p.c":3,"p.a":1,"p.b":2}');
    v2 := v1;
    _Safe(v2)^.SortByName;
    CheckCopy('{"p.a":1,"p.b":2,"p.c":3}');
    _Safe(v2)^.SortByValue(nil, {reversed=}true);
    CheckCopy('{"p.c":3,"p.b":2,"p.a":1}');
    _Safe(v2)^.SortByRow(CompareRow);
    CheckCopy('{"p.a":1,"p.b":2,"p.c":3}');
    _Safe(v2)^.Reverse;
    CheckCopy('{"p.b":2,"p.a":1,"p.c":3}');
    CheckEqual(_Safe(v2)^.Rename(TRawUtf8DynArrayFrom(['p.a']),
      TRawUtf8DynArrayFrom(['p.d'])), 1);
    CheckCopy('{"p.c":3,"p.d":1,"p.b":2}');
    Check(_Safe(v2)^.FlattenAsNestedObject('p'));
    CheckCopy('{"p":{"c":3,"a":1,"b":2}}');
    // Values[] may also be shared, but not with the source
    doc.InitArrayFromObjectValues(v2);
    _Safe(v2)^.SortByName;
    CheckCopy('{"p.a":1,"p.b":2,"p.c":3}');
    doc.Clear;
    // copies by reference share both, so are modified in-place
    v1 := _JsonFast('{"p.c":3,"p.a":1,"p.b":2}');
    v2 := v1;
    _Safe(v2)^.SortByName;
    CheckInPlace('{"p.a":1,"p.b":2,"p.c":3}');
    _Safe(v2)^.SortByValue(nil, {reversed=}true);
    CheckInPlace('{"p.c":3,"p.b":2,"p.a":1}');
    _Safe(v2)^.Reverse;
    CheckInPlace('{"p.a":1,"p.b":2,"p.c":3}');
    CheckEqual(_Safe(v2)^.Rename(TRawUtf8DynArrayFrom(['p.a']),
      TRawUtf8DynArrayFrom(['p.d'])), 1);
    CheckInPlace('{"p.d":1,"p.b":2,"p.c":3}');
    Check(_Safe(v2)^.FlattenAsNestedObject('p'));
    CheckEqual(_Safe(v2)^.ToJson, '{"p":{"d":1,"b":2,"c":3}}');
    CheckEqual(_Safe(v1)^.ToJson, '{"p.d":1,"p.b":2,"p.c":3}');
    // Names[] are also shared between all rows of a resultset
    Check(doc.InitArrayFromResults(
      '[{"b":2,"a":1},{"b":4,"a":3},{"b":6,"a":5}]', JSON_FAST));
    v2 := doc.Values[1]; // by reference
    _Safe(v2)^.SortByName;
    CheckEqual(_Safe(v2)^.ToJson, '{"a":3,"b":4}');
    CheckEqual(doc.ToJson, '[{"b":2,"a":1},{"b":4,"a":3},{"b":6,"a":5}]');
    for i := 0 to doc.Count - 1 do
      _Safe(doc.Values[i])^.SortByName;
    CheckEqual(doc.ToJson, '[{"a":1,"b":2},{"a":3,"b":4},{"a":5,"b":6}]');
    // insert into a copy, with enough capacity in Names[]
    doc.Clear;
    doc.Init(JSON_[mDefault], dvObject);
    for i := 1 to 5 do
      doc.AddValue(SmallUInt32Utf8[i], i);
    Check(doc.Delete('5'));
    v1 := variant(doc);
    v2 := v1;
    CheckEqual(_Safe(v2)^.AddValue('0', 0, {owned=}false, {index=}0), 0);
    CheckEqual(_Safe(v2)^.ToJson, '{"0":0,"1":1,"2":2,"3":3,"4":4}');
    CheckEqual(_Safe(v1)^.ToJson, '{"1":1,"2":2,"3":3,"4":4}');
    // GetNames from a copy should not truncate the Names[] of its source
    v2 := variant(doc);
    CheckEqual(RawUtf8ArrayToCsv(_Safe(v2)^.GetNames), '1,2,3,4');
    if CheckEqual(length(doc.Names), doc.Capacity) then
      doc.NewItem(pointer(SmallUInt32Utf8[6]), 1)^ := 6;
    CheckEqual(doc.ToJson, '{"1":1,"2":2,"3":3,"4":4,"6":6}');
    CheckEqual(_Safe(v2)^.ToJson, '{"1":1,"2":2,"3":3,"4":4}');
  end;

  procedure CheckSetFromBooleans;
  var
    doc: TDocVariantData;
    inf: PRttiInfo;
    r: TRttiCustom;
    enabled, disabled: TDocFlags;
    wideenabled, widedisabled: TDocWideFlags;
    json: RawUtf8;
    bak: boolean;

    procedure ExpectInvalid(const Input: RawUtf8);
    begin
      doc.Clear;
      Check(doc.InitJson(Input, JSON_FAST));
      json := doc.ToJson;
      try
        doc.GetSetFromBooleans(inf, enabled, disabled, true);
        CheckUtf8(false, 'invalid boolean aliases %', [Input]);
      except
        on E: EDocVariant do
          CheckEqual(doc.ToJson, json, 'validation before deletion');
      end;
    end;

  begin
    inf := TypeInfo(TDocFlags);
    r := Rtti[inf];
    Check(r = Rtti.RegisterType(inf), 'Rtti[]');
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    try
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      Check(doc.InitJson('{"dfFirstFlag":true,"other":12,"SecondFlag":false}', JSON_FAST));
      CheckEqual(doc.GetSetFromBooleans(inf, enabled, disabled), 2);
      Check(enabled = [dfFirstFlag]);
      Check(disabled = [dfSecondFlag]);
      CheckEqual(doc.Count, 3);
      CheckEqual(doc.GetSetFromBooleans(inf, enabled, disabled, true), 2);
      CheckEqual(doc.ToJson, '{"other":12}');
      CheckEqual(doc.GetSetFromBooleans(inf, enabled, disabled, true), 0);
      Check((enabled = []) and (disabled = []));
      doc.Clear;
      r.EnumSetNameChangeCase(scLowerCaseFirst);
      Check(doc.InitJson('{"firstFlag":false,"thirdFlag":true}', JSON_FAST));
      CheckEqual(doc.GetSetFromBooleans(inf, enabled, disabled, true), 2);
      Check(enabled = [dfThirdFlag]);
      Check(disabled = [dfFirstFlag]);
      CheckEqual(doc.ToJson, '{}');
      doc.Clear;
      r.EnumSetNameChangeCase(scKebabCase);
      Check(doc.InitJson('{"first-flag":true,"second-flag":false}', JSON_FAST));
      CheckEqual(doc.GetSetFromBooleans(inf, enabled, disabled, true), 2);
      Check(enabled = [dfFirstFlag]);
      Check(disabled = [dfSecondFlag]);
      ExpectInvalid('{"first-flag":true,"second-flag":"false"}');
      ExpectInvalid('{"first-flag":true,"second-flag":0}');
      ExpectInvalid('{"first-flag":true,"second-flag":null}');
      ExpectInvalid('{"first-flag":true,"dfFirstFlag":false}');
      ExpectInvalid('{"first-flag":true,"first-flag":false}');
      doc.Clear;
      Check(doc.InitJson('{"df00":false,"df63":true}', JSON_FAST));
      CheckEqual(doc.GetSetFromBooleans(TypeInfo(TDocWideFlags),
        wideenabled, widedisabled, true), 2);
      Check(wideenabled = [df63]);
      Check(widedisabled = [df00]);
      CheckEqual(doc.ToJson, '{}');
    finally
      r.EnumSetNameChangeCase(scNoTrim);
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      doc.Clear;
    end;
  end;

  procedure CheckDoc(var Doc: TDocVariantData; ExpectedYear: integer = 1972);
  var
    json: RawUtf8;
  begin
    if CheckFailed(Doc.VarType = DocVariantVType) then
      exit;
    Check(Doc.Kind = dvObject);
    Check(Doc.IsObject);
    Check(not Doc.IsArray);
    Check(Doc.Count = 2);
    Check(Doc.Names[0] = 'name');
    Check(Doc.Values[0] = 'John');
    CheckEqual(Doc.Compare('name', 'John'), 0);
    Check(Doc.Equals('name', 'John'));
    Check(Doc.Compare('name', 'john') < 0, 'compare<0');
    Check(not Doc.Equals('name', 'john'));
    CheckEqual(Doc.Compare('name', 'john', true), 0);
    Check(Doc.Equals('name', 'john', true));
    Check(variant(Doc)._kind = ord(dvObject));
    Check(variant(Doc).name = 'John');
    Check(variant(Doc).name = Doc.Value['name']);
    Check(variant(Doc).birthYear = ExpectedYear);
    Check(variant(Doc).birthYEAR = Doc.Value['birthYear']);
    Check(variant(Doc)._Count = 2);
    Check(variant(Doc).name(0) = 'name');
    Check(variant(Doc).name(1) = 'birthyear');
    Check(variant(Doc)._(0) = 'John');
    Check(variant(Doc)._(1) = ExpectedYear);
    Check(variant(Doc).Value(0) = 'John');
    Check(variant(Doc).Value(1) = ExpectedYear);
    json := '{"name":"John","birthyear":' + Int32ToUtf8(ExpectedYear) + '}';
    Check(Doc.ToJson = json);
    Check(variant(Doc)._Json = json);
    Check(variant(Doc)._Json__ = json, 'pseudo methods use IdemPChar');
    Check(VariantSaveMongoJson(variant(Doc), modMongoStrict) = json);
    Check(VariantToUtf8(variant(Doc)) = json);
    Check(Doc.U['name'] = 'John');
    Check(Doc.I['birthyear'] = ExpectedYear);
  end;

  procedure CheckOle(const json: RawUtf8; expected: cardinal);
  var
    d: TDocVariantData;
    v: variant;
  begin
    Check(d.InitJson(json, JSON_FAST_FLOAT));
    CheckEqual(d.ToJson, json);
    v := d.ToOleVariant;
    CheckEqual(PVarData(@v)^.VType, expected);
    d.Clear;
    d.InitFromVariant(v, JSON_FAST_FLOAT);
    CheckEqual(d.ToJson, json);
  end;

var
  discogs: RawUtf8;

  procedure CheckNestedDoc(aOptions: TDocVariantOptions = []);
  var
    json, json2: RawUtf8;
    Doc, Doc2: TDocVariantData;
    Doc2Doc, V, Disco: variant;
    i: Integer;
  begin
    V := _Json('["one",2,3]', aOptions);
    Check(V._Json = '["one",2,3]');
    Doc.InitObject(['name', 'John', 'birthyear', 1972],
      aOptions + [dvoReturnNullForUnknownProperty]);
    CheckDoc(Doc);
    Check(Doc.Value['toto'] = null);
    Check(variant(Doc).toto = null);
    Check(Doc.Value[10] = null);
    Doc2.InitObject(['id', 10, 'doc', _Obj(['name', 'John', 'birthyear', 1972],
      aOptions)]);
    Check(Doc2.Kind = dvObject);
    Check(Doc2.IsObject);
    Check(not Doc2.IsArray);
    Check(variant(Doc2)._kind = ord(dvObject));
    Check(Doc2.Count = 2);
    Check(Doc2.Value['id'] = 10);
    Check(variant(Doc2).id = 10);
    Check(variant(Doc2).Doc._kind = ord(dvObject));
    Doc2Doc := variant(Doc2).Doc;
    CheckDoc(DocVariantData(Doc2Doc)^);
    CheckDoc(DocVariantData(variant(Doc2).Doc)^);
    Doc2Doc := Doc2.GetValueOrRaiseException('doc');
    json := '{"id":10,"doc":{"name":"John","birthyear":1972}}';
    Check(Doc2.ToJson = json);
    Check(Doc2.I['id'] = 10);
    Check(Doc2.O['doc'].U['name'] = 'John');
    Check(Doc2.O['doc'].I['birthyear'] = 1972);
  //Doc2Doc.birthyear := 1980;
    variant(DocVariantData(Doc2Doc)^).birthyear := 1980;
    json2 := Doc2.ToJson;
    if dvoValueCopiedByReference in aOptions then
    begin
      Check(json2 = '{"id":10,"doc":{"name":"John","birthyear":1980}}');
      Check(Doc2.O['doc'].I['birthyear'] = 1980);
    end
    else
    begin
      Check(json2 = json);
      Check(Doc2.O['doc'].I['birthyear'] = 1972);
    end;
    _Json(json, V, aOptions);
    Check(V._count = 2);
    Check(V.id = 10);
    Check(V.doc._kind = ord(dvObject));
    Check(V.doc.name = 'John');
    Check(V.doc.birthYear = 1972);
    if discogs <> '' then
    begin
      FileFromString(JsonReformat(discogs),
        WorkDir + ChangeFileExt(discogsFileName, '2.json'));
      Disco := _Json(discogs, aOptions);
      Check(Disco.releases._count <= Disco.pagination.items);
      for i := 0 to Disco.Releases._count - 1 do
      begin
        Check(Disco.Releases._(i).id > 0);
        V := Disco.Releases._(i);
        Check(V._count > 0);
        Check(V.title <> '');
      end;
//    if aOptions=[] then
//      FileFromString(TDocVariantData(Disco).ToJson,'discoVariant.json');
    end;
    _Json('[]', V, aOptions);
    Check(V._kind = ord(dvArray));
    Check(V._count = 0);
    _Json('null', V, aOptions);
    Check(V._kind = ord(dvObject));
    Check(V._count = 0);
  end;

  procedure DoChange(var oSeasons: variant);
  var
    i: integer;
    oSeason: variant;
  begin
    for i := 0 to oSeasons._Count - 1 do
    begin
      oSeason := oSeasons._(i);
      {$ifdef DISPINVOKE_NO_OLESTR}
      _Safe(oSeason)^['Name'] := 'CHANGED !';
      _Safe(oSeason)^['Extra'] := 'blabla';
      {$else}
      oSeason.Name := 'CHANGED !';
      oSeason.Extra := 'blabla';
      {$endif DISPINVOKE_NO_OLESTR}
    end;
  end;

  {$ifdef HASSAFEITERATORS}
  procedure DoEnumerators;
  var
    vd, v2: TDocVariantData;
    v: PVariant;
    d: PDocVariantData;
    f: TDocVariantFields;
    j, j2: RawUtf8;
    n: integer;
  begin
    vd.InitArray([1, 2, 3, 4]);
    Check(vd.IsArray);
    Check(not vd.IsObject);
    CheckEqual(vd.Count, 4);
    for f in vd do
    begin
      Check(f.Name = nil);
      Check(integer(f.Value^) in [1..4]);
    end;
    for v in vd.Items do
      Check(integer(v^) in [1..4]);
    vd.Clear;
    for f in vd do
      Check(f.Name = pointer(1)); // should not iterate
    for v in vd.Items do
      Check(v = nil); // should not iterate
    Check(vd.InitJson('{a:[{a:1,b:1}, 1, "no object", {a:2,b:2}]}'));
    Check(not vd.IsArray);
    Check(vd.IsObject);
    CheckEqual(vd.Count, 1);
    for f in vd do
      CheckEqual(f.Name^, 'a');
    for v in vd.Items('a') do
      Check(not VarIsEmptyOrNull(v^));
    n := 0;
    for d in vd.Objects('a') do
    begin
      Check(not VarDataIsEmptyOrNull(d));
      Check(DocVariantType.IsOfType(variant(d^)));
      Check(d^.Exists('a'), 'a');
      Check(d^.Exists('b'), 'a');
      inc(n);
      CheckEqual(d^.I['a'], n);
      CheckEqual(d^.I['b'], n);
    end;
    CheckEqual(n, 2);
    vd.Clear;
    Check(vd.InitJson('[{a:1,b:1}, 1, "no object", {a:2,b:2}]'));
    v2.InitFast;
    for f in vd do
    begin
      Check(f.Name = nil);
      v2.AddItem(f.Value^);
    end;
    CheckEqual(vd.ToJson, v2.ToJson);
    Check(vd.Equals(v2));
    v2.Clear;
    v2.InitFast;
    for v in vd.Items do
      v2.AddItem(v^);
    j := vd.ToJson;
    j2 := v2.ToJson;
    CheckEqual(j, j2);
    Check(vd.Equals(v2));
    v2.Clear;
    v2.InitFast;
    for d in vd.Objects do
    begin
      Check(DocVariantType.IsOfType(variant(d^)));
      v2.AddItem(variant(d^));
    end;
    j2 := v2.ToJson;
    CheckEqual(j2, '[{"a":1,"b":1},{"a":2,"b":2}]');
    vd.Clear;
    vd.InitJson('{a:1,b:2,c:3}');
    v2.Clear;
    v2.InitFast;
    for f in vd do
    begin
      Check(f.Name <> nil);
      v2.AddValue(f.Name^, f.Value^);
    end;
    CheckEqual(vd.ToJson, v2.ToJson);
    Check(vd.Equals(v2));
    n := 1;
    for v in vd.Items do
    begin
      Check(v <> nil); // should iterate over values (1, 2, 3)
      CheckEqual(VariantToIntegerDef(v^, 0), n);
      inc(n);
    end;
    CheckEqual(n, 4);
    for f in vd.Fields do
    begin
      CheckEqual(f.Name^, v2.Names[0]);
      Check(f.Value^ = v2.Values[0]);
      v2.Delete(0);
    end;
    Check(v2.Count = 0);
  end;

  procedure OneProduct(const Json, Context: RawUtf8; Expected: integer;
    Path: PUtf8Char; const Last: RawUtf8);
  var
    doc: TDocVariantData;
    e: PDocVariantData;
    n: integer;
  begin
    doc.InitJson(Json, JSON_XML);
    CheckNotEqual(doc.Count, 0, 'count');
    Check(doc.IsObject, 'obj');
    n := 0;
    for e in doc.Product(Path) do
    begin
      inc(n);
      CheckEqual(e^.I[Last], n, Context);
    end;
    CheckEqual(n, Expected);
  end;

  procedure DoProduct;
  var
    doc, a: TDocVariantData;
    v: PVariant;
    e: PDocVariantData;
    s: RawUtf8;
    i, n: integer;
    timer: TPrecisionTimer;
    vi: TSynVarData;
begin
    OneProduct('{"a":{"b":{"c":{"id":1}}}}', 'no array', 1, 'a.b.c', 'id');
    OneProduct(
      '{"a":{"b":[' +
        '{"c":{"id":1}},' +
        '{"c":{"id":2}},' +
        '{"c":{"id":3}}]}}', 'one array', 3, 'a.b.c', 'id');
    OneProduct(
      '{"a":[' +
        '{"b":[{"c":{"id":1}},{"c":{"id":2}}]},' +
        '{"b":[{"c":{"id":3}},{"c":{"id":4}}]}' +
      ']}', 'two arrays', 4, 'a.b.c', 'id');
    OneProduct(
      '{"a":[' +
        '{"b":{"c":1,"x":0}},' +
        '{"b":[{"x":0,"c":2},{"c":3},{"x":0,"c":4}]}' +
      ']}', 'object after array', 4, 'a.b', 'c');
    OneProduct(
      '{"a":{"b":[' +
        '{"c":1},{"c":2},{"c":3}]}}',
      'array after object', 3, 'a.b', 'c');
    OneProduct('{"a":[{"b":[{"c":1}]},{"b":{"c":2}},{"b":[{"c":3}]}]}',
       'object/array siblings', 3, 'a.b', 'c');
    OneProduct('{"a":[{"b":{"c":1}},{},{"b":{"c":2}}]}',
      'missing prop 0', 2, 'a.b', 'c');
    OneProduct('{"a":[{"b":{"c":1}},{"d":{"c":0}},{"b":{"b":7,"c":2}},{}]}',
      'missing prop 1', 2, 'a.b', 'c');
    OneProduct('{"a":[{},{"b":{"c":1}},{"b":{"c":2}}]}',
      'missing prop 2', 2, 'a.b', 'c');
    OneProduct('{"a":[{},{"b":{"c":1}},{"b":{"c":2}},{}]}',
      'missing prop 3', 2, 'a.b', 'c');
    OneProduct('{"a":[{"b":[{},{"d":0}]},{"b":[{"c":{"id":1}}]}]}',
      'backward init', 1, 'a.b.c', 'id');
    OneProduct(
      '{"a":[{"b":[{},{}]},{"b":[{"c":{"id":1}},{"c":{"id":2}}]}]}',
      'nested arrays with missing c', 2, 'a.b.c', 'id');
    doc.InitJson(
      '{"tableHead":{"fields":{"field":[' +
        '{"units":"deg"},' +
        '{"units":"arcsec"},' +
        '{"units":"arcsec"}]}}}', JSON_XML);
    n := 0;
    for e in doc.Product('tableHead.fields.field') do
      if e^.U['units'] = 'arcsec' then
        inc(n);
    CheckEqual(n, 2, 'xml-like-pdocvariant');
    n := 0;
    for v in doc.ProductValue('tableHead.fields.field.units') do
      if v^ = 'arcsec' then
        inc(n);
    CheckEqual(n, 2, 'xml-like-variant 1');
    n := 0;
    for v in doc.ProductValue('tableHead.fields.field.units') do
      if VariantEquals(v^, 'arcsec') then
        inc(n);
    CheckEqual(n, 2, 'xml-like-variant 2');
    n := 0;
    for s in doc.ProductU('tableHead.fields.field.units') do
      if s = 'arcsec' then
        inc(n);
    CheckEqual(n, 2, 'xml-like-u');
    doc.Clear;
    doc.InitJson('{"a":{"b":1}}', JSON_XML);
    n := 0;
    for e in doc.Product('a.c.d') do
      if Check(e <> nil) then // to make the compiler happy
        inc(n);
    CheckEqual(n, 0, 'missing path');
    doc.Clear;
    doc.InitJson('{"a":{"b":[]}}', JSON_XML);
    n := 0;
    for e in doc.Product('a.b') do
      if Check(e <> nil) then // to make the compiler happy
        inc(n);
    CheckEqual(n, 0, 'empty array');
    // stress test - 100000 Product(a.b) in 1.87ms i.e. 51M/s, aver. 18ns
    n := 1000;
    a.InitFast(n, dvArray);
    for i := 1 to n do
      a.AddItem(_ObjFast(['b', _ObjFast(['rnd', Random32(100), 'c', i])]));
    doc.Clear;
    doc.InitObject(['a', variant(a)]);
    timer.Start;
    i := 0;
    for e in doc.Product('a.b') do
    begin
      inc(i);
      CheckEqual(e^.I['c'], i);
    end;
    CheckEqual(i, n);
    NotifyTestSpeed('Product(a.b)', n, 0, @timer, {onlylog=}true);
    timer.Start;
    i := 0;
    for v in doc.ProductValue('a.b.c') do
    begin
      inc(i);
      Check(v^ = i, 'varcomp rtl');
    end;
    CheckEqual(i, n);
    NotifyTestSpeed('ProductValue(a.b.c) rtl', n, 0, @timer, {onlylog=}true);
    timer.Start;
    vi.VType := varInteger;
    vi.VInteger := 0;
    for v in doc.ProductValue('a.b.c') do
    begin
      inc(vi.VInteger);
      CheckEqual(VariantCompare(v^, variant(vi)), 0);
    end;
    CheckEqual(i, n);
    NotifyTestSpeed('ProductValue(a.b.c) mormot', n, 0, @timer, {onlylog=}true);
  end;
  {$endif HASSAFEITERATORS}

const
  MAX = 20000;
  TEST_DATA_1 = '[' +
    '{"REC_ID":1,"CHANNEL":117,"PHONE":"5004392222,12345678","RELATION_ID":10,' +
    '"TIMESTAMP_CALL":"2017-10-26T04:48:14"},{"REC_ID":2,"CHANNEL":null,"PHONE":' +
    '"1234","RELATION_ID":11,"TIMESTAMP_CALL":"2017-10-26T04:48:14"},' +
    '{"REC_ID":3,"CHANNEL":174,"PHONE":"9149556917","RELATION_ID":12,' +
    '"TIMESTAMP_CALL":"2017-10-26T04:48:14"}]';
  TEST_DATA_2 = '{"ID":1,"licence_nr":"95c583ef-95f6-4825-9690-6e17b1ddb88a",' +
    '"password":"random","licenced_to":"test","contact_email":"mail","count":' +
    '200,"valid_from":"2021-12-07T00:00:0","valid_until":"2021-12-07T23:59:0"' +
    ',"archived":0,"try_licence":0,"billing":0,"support":0,"support_create_pa' +
    'quet":0,"note":"","order_id":-1,"raw_licence":"{\"licence_nr\":\"95c583e' +
    'f-95f6-4825-9690-6e17b1ddb88a\",\"count\":200,\"valid_from\":\"2021-12-0' +
    '7T00:00:0\",\"valid_until\":\"2021-12-07T23:59:0\",\"product\":\"WAPT En' +
    'terprise\",\"licenced_to\":\"test\",\"contact_email\":\"mail\",\"domain\' +
    '":\"\",\"renewal_url\":\"\",\"features\":[\"full\"],\"signature_date\":\' +
    '"2021-12-07T12:30:41\",\"signer\":\"\",\"signer_certificate\":\"-----BEG' +
    'IN RSA PRIVATE KEY-----\\r\\nProc-Type: 4,ENCRYPTED\\r\\nDEK-Info: AES-2' +
    '56-CBC,284BCA8E252D2C16EA2B59EB2BA9B4C1\\r\\n\\r\\npSZEZrApSb/1ToccFnyun' +
    'B\\r\\nrdAxopYaIYbiG/IgQ019iE4ptqYkbTTeSlvBYMURGJydUaIHdB4x8MqZcya9hWac\' +
    '\r\\n50X4KB7lGEFOiM1TPwpBuxzSHlCRv1HfDFIn3cL3YdL/QsZVmpG4sR2n4g7Mal/j\\r' +
    '\\n0U200IXnv8pS7ICntgwtFMOPm8GDp3ZMtDYoc77wAm16M/O8KHMzJMk3RTrLb7w9\\r\\' +
    'n-----END RSA PRIVATE KEY-----\",\"signed_attributes\":[\"licence_nr\",\' +
    '"count\",\"valid_from\",\"valid_until\",\"product\",\"licenced_to\",\"co' +
    'ntact_email\",\"domain\",\"renewal_url\",\"features\",\"signature_date\"' +
    ',\"signer\",\"signer_certificate\",\"signed_attributes\"],\"signature\":' +
    '\"UKjRMatlLmig3FsQESZ4iAH0kV2lD1mj3HbHp1dgmvFLz0AE2+VJ/pW+hAywkBrO0n2zOv' +
    'GeHy7v7AIjMYB3s7/ORaQ4tfGL7BGLpjqWTquXaXIUiosUYelh1LIlEoZlyyOvhBX5QPc55b' +
    'k+tfEp/Rig1M2l0Day6GOFz9PXpWPV+9aOkVVnNtBmvmzvH94kKPAtgk3L9T3ooor9nS5av/' +
    'LCYwN8kzuRagxRfDCqVLWZHFFUIb1GMhaKz1jq2oZriTqIByEBSLcbkE+V1fecalJYI6rkaE' +
    'hQ0BLF3X83x91dqC0kKEyvG1HnKIj/c0oe7CauRIKgbwFo0mT00MRTog==\"}"}]';
var
  Doc, Doc2: TDocVariantData;
  model, m2: TDocVariantModel;
  vr: TTVarRecDynArray;
  dv: PDocVariantData;
  pv: PVariant;
  i, ndx: PtrInt;
  x: TIntegerDynArray;
  V, V1, V2: variant;
  s, j: RawUtf8;
  p: PUtf8Char;
  d, a: TDocVariantData;
  vd: double;
  vs: single;
  lTable: TOrmTableJson;
  lRefreshed: boolean;
  uu: TRawUtf8DynArray;
begin
  CheckSetFromBooleans;
  CheckBulkDelete;
  CheckSharedNames;
  Check(GetBoolean('true'));
  Check(GetBoolean('TRue'));
  Check(GetBoolean('yes'));
  Check(GetBoolean('YeS'));
  Check(not GetBoolean(nil));
  Check(not GetBoolean('false'));
  Check(GetBooleanW('true'));
  Check(GetBooleanW('TRue'));
  Check(not GetBooleanW('yes'));
  Check(not GetBooleanW('tru'));
  Check(not GetBooleanW('trues'));
  Check(not GetBooleanW(nil));
  Check(not GetBooleanW('false'));
  Check(GetTrue('true') = 1);
  Check(GetTrue('TRue') = 1);
  Check(GetTrue('yes') = 1);
  Check(GetTrue('Yes') = 1);
  Check(GetTrue('tru') = 0);
  Check(GetTrue('trues') = 1);
  Check(GetTrue('false') = 0);
  Check(pointer(uu) = nil);
  a.InitArrayFrom(uu, JSON_FAST); // ensure no GPF
  CheckEqual(a.Count, 0);
  uu := CsvToRawUtf8DynArray('0,1,2,3');
  a.InitArrayFrom(uu, TypeInfo(TRawUtf8DynArray), JSON_FAST);
  CheckEqual(a.Count, 4);
  CheckEqual(a.ToJson, '["0","1","2","3"]');
  for i := 0 to a.Count - 1 do
  begin
    CheckEqual(GetInteger(pointer(a.GetItemAsText(i))), i);
    CheckEqual(a.GetValueIndex(SmallUInt32Utf8[i]), i, 'text indexes');
  end;
  for i := 1 to a.Count do
    CheckEqual(a.GetValueIndex(ToUtf8(-i)), a.Count - i, 'negative indexes');
  a.Clear;
  a.InitObject(['a', 1, 'obj', '{', 'o', 2, '}']);
  CheckEqual(a.ToJson, '{"a":1,"obj":{"o":2}}');
  a.Clear;
  a.InitObject(['a', 1, 'obj', '{', 'b', 2, 'c', 'cest', '}', 'd', 0]);
  CheckEqual(a.ToJson, '{"a":1,"obj":{"b":2,"c":"cest"},"d":0}');
  a.Clear;
  a.InitObject(['a', 1, 'obj', '{', 'arr', '[', 0, 1, 2, ']', '}']);
  CheckEqual(a.ToJson, '{"a":1,"obj":{"arr":[0,1,2]}}');
  a.Clear;
  a.InitArray(['a', '{', 'arr', '[', 0, 1, 2, ']', '}', 2]);
  CheckEqual(a.ToJson, '["a",{"arr":[0,1,2]},2]');
  a.Clear;
  a.InitArray(['a', '{', 'arr', '[', 0, 1, ']', '}']);
  CheckEqual(a.ToJson, '["a",{"arr":[0,1]}]');
  a.Clear;
  a.Init;
  a.AddObject(['source', 'source0', // not same order as in for loop below
               'id',     0,
               'dummy',  'toto',
               'target', 'target0']);
  for i := 1 to 2 do
  begin
    d.Init;
    d.I['id'] := i;
    d.U['source'] := 'source' + SmallUInt32Utf8[i];
    d.U['target'] := 'target' + SmallUInt32Utf8[i];
    a.AddItem(Variant(d));
    s := _Safe(d.Reduce(['id','TARGet'], {casesens=}false))^.ToJson;
    CheckEqual(s, '{"id":' + SmallUInt32Utf8[i] +
      ',"target":"target' + SmallUInt32Utf8[i] + '"}');
    s := _Safe(d.Reduce(['id','TARGet'], {casesens=}true))^.ToJson;
    CheckEqual(s, '{"id":' + SmallUInt32Utf8[i] + '}');
    d.Clear;
  end;
  s := _Safe(a.ReduceAsArray('source'))^.ToCsv;
  CheckEqual(s, 'source0,source1,source2', 'ReduceAsArray');
  CheckEqual(a.ReduceAsCsv('source'), s, 'ReduceAsCsv');
  CheckEqual(RawUtf8ArrayToCsv(a.ReduceAsRawUtf8Array('source')), s,
    'ReduceAsRawUtf8Array');
  s := _Safe(a.Reduce(['source', 'target'], False))^.ToCsv;
  CheckEqual(s, '{"source":"source0","target":"target0"},' +
                '{"source":"source1","target":"target1"},' +
                '{"source":"source2","target":"target2"}', 'Reduce');
  a.Clear;
  j := '{"id": 10, "name": Tom}'; // invalid JSON - but extended unquoted value
  Check(IsValidJson(j, {strict=}false));
  Check(not IsValidJson(j, {strict=}true));
  Check(d.InitJson(j));
  CheckEqual(d.Count, 2);
  CheckEqual(d.I['ID'], 10);
  CheckEqual(d.U['NAME'], 'Tom');
  d.Clear;
  j := '{ id : 1 , name : ''To''''m'' , another : true }'; // extended 'value'
  Check(IsValidJson(j, {strict=}false));
  Check(not IsValidJson(j, {strict=}true));
  Check(d.InitJson(j));
  CheckEqual(d.Count, 3);
  CheckEqual(d.I['ID'], 1);
  CheckEqual(d.U['NAME'], 'To''m');
  Check(d.B['another']);
  V := _Json('[{"id":0}');
  Check(VarIsEmpty(V));
  Doc.InitFast;
  Doc.AddItem(_Json('[{"id":0}'));
  s := Doc.ToJson;
  CheckEqual(s, '[null]');
  Doc.Clear;
  Doc.InitFast;
  Doc.S['a'] := 'A';
  s := Doc.U['b'];
  CheckEqual(s, '');
  Check(Doc.S['c'] = '');
  s := Doc.ToJson;
  CheckEqual(s, '{"a":"A"}');
  Doc.Clear;
  for ndx := 1 to 10 do
  begin
    Doc.InitFast;
    Doc.I['sc'] := 1;
    Doc.I['sd'] := 2;
    Doc.I['hh'] := 3;
    Doc.I['dnh'] := 4;
    dv := Doc.A_['col'];
    for i := 1 to 9 do
      dv^.AddItem(_ObjFast(['a','a','b',i]));
    j := dv^.ToJson;
    CheckEqual(j, '[{"a":"a","b":1},' +
      '{"a":"a","b":2},{"a":"a","b":3},{"a":"a","b":4},{"a":"a","b":5},' +
      '{"a":"a","b":6},{"a":"a","b":7},{"a":"a","b":8},{"a":"a","b":9}]');
    s := Doc.ToJson;
    CheckEqual(s , '{"sc":1,"sd":2,"hh":3,"dnh":4,"col":' + j + '}');
    Doc.Clear;
    Doc.Init;
  end;
  Check(Doc.Kind = dvUndefined);
  Check(not Doc.IsObject);
  Check(not Doc.IsArray);
  Check(variant(Doc)._kind = ord(dvUndefined));
  Check(Doc.GetModel(model));
  Check(model = mVoid);
  Doc.AddValue('name', 'Jonas');
  Doc.AddValue('birthyear', 1972);
  Check(Doc.Value['name'] = 'Jonas');
  Check(Doc.Value['birthyear'] = 1972);
  Check(Doc.U['name'] = 'Jonas');
  Check(Doc.I['birthyear'] = 1972);
  Doc.Value['name'] := 'John';
  Check(Doc.Value['name'] = 'John');
  CheckDoc(Doc);
  Doc.Clear;
  Doc.InitFast;
  Check(Doc.Kind = dvUndefined);
  Check(not Doc.IsObject);
  Check(not Doc.IsArray);
  Check(variant(Doc)._kind = ord(dvUndefined));
  Check(Doc.GetModel(model));
  Check(model = mFast);
  Doc.AddValue('name', 'Jonas');
  Doc.AddValue('birthyear', 1972);
  Check(Doc.Value['name'] = 'Jonas');
  Check(Doc.Value['birthyear'] = 1972);
  Check(Doc.U['name'] = 'Jonas');
  Check(Doc.I['birthyear'] = 1972);
  Doc.Value['name'] := 'John';
  Check(Doc.Value['name'] = 'John');
  Check(Doc.U['name'] = 'John');
  CheckDoc(Doc);
  Doc2.InitJson(Doc.ToJson);
  Check(Doc2.Equals(Doc));
  CheckDoc(Doc2);
  Check(Doc2.GetModel(model));
  Check(model = mVoid);
  for m2 := low(m2) to high(m2) do
  begin
    Doc2.Clear;
    Doc2.InitJson(Doc.ToJson, m2);
    Check(Doc2.Equals(Doc));
    Check(Doc2.GetModel(model));
    Check(model = m2);
  end;
  Doc.Clear;
  Doc.InitArray(['one', 2, 3.0]);
  Check(variant(Doc)._kind = ord(dvArray));
  Check(variant(Doc)._count = 3);
  Check(Doc.GetModel(model));
  Check(model = mVoid);
  if Check(Doc.Count = 3) then
  begin
    Check(Doc.Values[0] = 'one');
    Check(Doc.Values[1] = 2);
    Check(Doc.Values[2] = 3.0);
    Check(Doc.Value[0] = 'one');
    Check(Doc.Value[1] = 2);
    Check(Doc.Value[2] = 3.0);
    Check(Doc.Value[-3] = 'one', 'negative indexes');
    Check(Doc.Value[-2] = 2);
    Check(Doc.Value[-1] = 3.0);
    for i := 0 to Doc.Count - 1 do
      Check(VariantCompare(Doc.Values[i], Doc.Value[i]) = 0);
  end;
  CheckEqual(Doc.ToJson, '["one",2,3]');
  Check(Variant(Doc)._Json = '["one",2,3]');
  Doc.ToArrayOfConst(vr);
  s := FormatJson('[?,?,?]', [], vr);
  CheckEqual(s, '["one",2,3]');
  s := FormatUtf8('[%,%,%]', vr);
  CheckEqual(s, '[one,2,3]');
  s := FormatJson('[%,%,%]', vr, []);
  CheckEqual(s, '[one,2,3]');
  s := FormatJson('[?,?,?]', [], Doc.ToArrayOfConst);
  CheckEqual(s, '["one",2,3]');
  s := FormatJson('[%,%,%]', Doc.ToArrayOfConst, []);
  CheckEqual(s, '[one,2,3]');
  V := _Json(' [ "one" ,2,3 ]   ');
  Check(V._count = 3);
  with TDocVariantData(V) do
  begin
    Check(Count = 3);
    Check(Values[0] = 'one');
    Check(Values[1] = 2);
    Check(Values[2] = 3.0);
  end;
  for i := 0 to V._count - 1 do
    Check(V._(i) = Doc.Values[i]);
  V.Add(4);
  Check(V._count = 4);
  for i := 0 to 2 do
    Check(V._(i) = Doc.Values[i]);
  Check(V._(3) = 4);
  {$ifdef DISPINVOKE_NO_OLESTR}
  _Safe(V)^.AddItemText('a5');
  {$else}
  V._ := 'a5';
  {$endif DISPINVOKE_NO_OLESTR}
  Check(V._count = 5, 'v_a5');
  for i := 0 to 2 do
    Check(V._(i) = Doc.Values[i]);
  Check(V._(3) = 4, '(3)=4');
  Check(V._(4) = 'a5', '(4)=a5');
  Check(V._Json = '["one",2,3,4,"a5"]', 'json_a5');
  uu := nil;
  CheckEqual(length(uu), 0);
  _Safe(V)^.ToRawUtf8DynArray(uu);
  CheckEqual(length(uu), 5, 'ToRawUtf8DynArray');
  CheckEqual(RawUtf8ArrayToCsv(uu), 'one,2,3,4,a5');
  uu := nil;
  CheckEqual(length(uu), 0);
  Check(_Safe(V)^.ToRtti(uu, TypeInfo(TRawUtf8DynArray)), 'ToRtti');
  CheckEqual(length(uu), 5);
  CheckEqual(RawUtf8ArrayToCsv(uu), 'one,2,3,4,a5');
  discogs := StringFromFile(WorkDir + discogsFileName);
  CheckNestedDoc([]);
  CheckNestedDoc([dvoValueCopiedByReference]);
  CheckNestedDoc([dvoJsonObjectParseWithinString]);
  CheckNestedDoc([dvoJsonObjectParseWithinString, dvoValueCopiedByReference]);
  V1 := _Obj(['name', 'John', 'year', 1972], [dvoValueCopiedByReference]);
  Check(V1.name = 'John', 'V1.name0');
  CheckEqual(integer(V1.year), 1972, 'V1.year0');
  V2 := V1;             // creates a reference to the V1 instance
  Check(V2.name = 'John', 'V2.name0');
  CheckEqual(integer(V2.year), 1972, 'V1.year0');
  {$ifdef DISPINVOKE_NO_OLESTR}
  _Safe(V2)^['name'] := 'James'; // modifies V2.name, but also V1.name
  {$else}
  V2.name := 'James';   // modifies V2.name, but also V1.name
  {$endif DISPINVOKE_NO_OLESTR}
  Check(VariantEquals(V1.Name, 'James'), 'V1.name1e');
  Check(VariantEquals(V2.Name, 'James'), 'V2.name1e');
  Check(V1.name = 'James', 'V1.name1');
  Check(V2.name = 'James', 'V2.name1');
  {$ifdef FPC}
  Check(V1._Json = '{"name":"James","year":1972}', 'V1._Json');
  {$else}
  Check(V1 = '{"name":"James","year":1972}');
  {$endif FPC}
  _Unique(V1);          // change options of V1 to be by-value
  V2 := V1;             // creates a full copy of the V1 instance
  {$ifdef DISPINVOKE_NO_OLESTR}
  _Safe(V2)^['name'] := 'John'; // modifies V2.name, but not V1.name
  {$else}
  V2.name := 'John';    // modifies V2.name, but not V1.name
  {$endif DISPINVOKE_NO_OLESTR}
  Check(VariantEquals(V1.Name, 'James'), 'V1.name2');
  Check(VariantEquals(V2.Name, 'John'), 'V2.name2');
  Check(V1.name = 'James', 'V1.name2');
  Check(V2.name = 'John', 'V2.name2');
  V1 := _Arr(['root', V2]); // created as by-value by default, as V2 was
  Check(V1._Count = 2, 'count');
  _UniqueFast(V1);      // change options of V1 to be by-reference
  V2 := V1;
  Check(V1._(1)._Json = '{"name":"John","year":1972}', 'json_');
  {$ifdef FPC}
  _Safe(TDocVariantData(V1).Values[1])^['name'] := 'Jim';
  Check(V1._Json = '["root",{"name":"Jim","year":1972}]', 'V1._Json');
  Check(V2._Json = '["root",{"name":"Jim","year":1972}]', 'V2._Json');
  {$else}
  V1._(1).name := 'Jim';
  Check(V1 = '["root",{"name":"Jim","year":1972}]');
  Check(V2 = '["root",{"name":"Jim","year":1972}]');
  {$endif FPC}
  _UniqueFast(V2); // now V1 modifications should not affect V2
  Doc.Clear;
  Doc.Init;
  for i := 0 to MAX do
  begin
    UInt32ToUtf8(i, s);
    Check(Doc.AddValue(s, s) = i);
  end;
  Check(Doc.Count = MAX + 1);
  for i := 0 to MAX do
    Check(GetInteger(Pointer(Doc.Names[i])) = i);
  for i := 0 to MAX do
    Check(Doc.Values[i] = i);
  Doc2.Clear;
  check(Doc2.Count = 0);
  s := Doc.ToJson;
  CheckHash(s, 2110959969, 'bigjson');
  Doc2.InitJson(s);
  Check(Doc2.Equals(Doc));
  check(Doc2.Count = MAX + 1);
  for i := 0 to MAX do
    Check(Doc2.Values[i] = Doc.Values[i]);
  for i := MAX downto 0 do
    if i and 1 = 0 then
      Doc.Delete(i);
  Check(Doc.Count = MAX div 2);
  check(Doc2.Count = MAX + 1);
  for i := 0 to Doc.Count - 1 do
    Check(Doc.Names[i] = Doc.Values[i]);
  s := Doc2.ToJson;
  CheckHash(s, 2110959969, 'bigjson2');
  Check(TDocVariantData(V1)._[1].U['name'] = 'Jim');
  Check(TDocVariantData(V1)._[1].I['year'] = 1972);
  {$ifdef FPC}
  _Safe(V1)^.AddItem(3.1415);
  Check(V1._Json = '["root",{"name":"Jim","year":1972},3.1415]');
  TDocVariantData(V1)._[1].Delete('year');
  Check(V1._Json = '["root",{"name":"Jim"},3.1415]');
  TDocVariantData(V1).Delete(1);
  Check(V1._Json = '["root",3.1415]');
  TDocVariantData(V2).DeleteByProp('name', 'JIM', true);
  Check(V2._Json = '["root",{"name":"Jim","year":1972}]');
  TDocVariantData(V2).DeleteByProp('name', 'JIM', false);
  Check(V2._Json = '["root"]');
  {$else}
  V1.Add(3.1415);
  Check(V1 = '["root",{"name":"Jim","year":1972},3.1415]');
  V1._(1).Delete('year');
  Check(V1 = '["root",{"name":"Jim"},3.1415]');
  V1.Delete(1);
  Check(V1 = '["root",3.1415]');
  TDocVariantData(V2).DeleteByProp('name', 'JIM', true);
  Check(V2 = '["root",{"name":"Jim","year":1972}]');
  TDocVariantData(V2).DeleteByProp('name', 'JIM', false);
  Check(V2 = '["root"]');
  {$endif FPC}
  V1 := _ObjFast(['n1', 'v1']);
  Check(V1._JSON = '{"n1":"v1"}');
  {$ifdef DISPINVOKE_NO_OLESTR}
  _Safe(V1)^.AddValue('n2', 'v2');
  {$else}
  V1.Add('n2', 'v2')
  {$endif DISPINVOKE_NO_OLESTR};
  Check(V1._JSON = '{"n1":"v1","n2":"v2"}', 'FPC 3.2+ inverted order');
  s := '{"Url":"argentina","Seasons":[{"Name":"2011/2012","Url":"2011-2012",' +
    '"Competitions":[{"Name":"Ligue1","Url":"ligue-1"},{"Name":"Ligue2","Url":"ligue-2"}]},' +
    '{"Name":"2010/2011","Url":"2010-2011","Competitions":[{"Name":"Ligue1","Url":"ligue-1"},' +
    '{"Name":"Ligue2","Url":"ligue-2"}]}]}';
  CheckHash(s, $BF60E202);
  V1 := _Json(s);
  V2 := V1.seasons;
  DoChange(V2);
  j := VariantSaveJson(V1);
  CheckNotEqual(j, s);
  CheckHash(j, $6998B225, 'changed');
  CheckHash(VariantSaveJson(V2), $92FEB37B);
  V1 := _Json(s);
  V2 := V1.seasons;
  _Unique(V2);
  DoChange(V2);
  CheckEqual(VariantSaveJson(V1), s);
  CheckHash(VariantSaveJson(V2), $92FEB37B);
  V2 := TDocVariant.NewUnique(V1.Seasons);
  DoChange(V2);
  CheckEqual(VariantSaveJson(V1), s);
  CheckHash(VariantSaveJson(V2), $92FEB37B);
  V2 := _copy(V1.Seasons);
  DoChange(V2);
  CheckEqual(VariantSaveJson(V1), s);
  CheckHash(VariantSaveJson(V2), $92FEB37B);
  s := _Safe(V1.Seasons)^.ToNonExpandedJson;
  CheckEqual(s,
    '{"fieldCount":3,"rowCount":2,"values":["Name","Url","Competitions",' + '"2011/2012","2011-2012",[{"Name":"Ligue1","Url":"ligue-1"},{"Name":"Ligue2"' +
    ',"Url":"ligue-2"}],"2010/2011","2010-2011",[{"Name":"Ligue1","Url":"ligue-1"}' +
    ',{"Name":"Ligue2","Url":"ligue-2"}]]}');
  V := _Json('{result:{data:{"1000":"D1", "1001":"D2"}}}');
  Check(V.result._Json = '{"data":{"1000":"D1","1001":"D2"}}', 'D1D2');
  {$ifndef DISPINVOKE_NO_OLESTR} // '100x' constants are generated wrong
  Check(V.result.data.Exists('1000'), '1000');
  Check(V.result.data.Exists('1001'), '1001');
  Check(not V.result.data.Exists('1002'), '1002');
  Check(V.result.data.Value('1000') = 'D1', 'ValueD1');
  Check(V.result.data.Value('1001') = 'D2', 'ValueD2');
  {$endif DISPINVOKE_NO_OLESTR}
  Check(DocVariantData(V.result.data).Value['1000'] = 'D1');
  Check(V.result.data.Value(0) = 'D1', 'Value0');
  V := _Obj(['Z', 10, 'name', 'John', 'year', 1972, 'a', 1], []);
  j := VariantSaveJson(V);
  CheckEqual(j, '{"Z":10,"name":"John","year":1972,"a":1}');
  TDocVariantData(V).SortByName;
  j := VariantSaveJson(V);
  CheckEqual(j, '{"a":1,"name":"John","year":1972,"Z":10}');
  TDocVariantData(V).SortByName(@StrComp);
  j := VariantSaveJson(V);
  CheckEqual(j, '{"Z":10,"a":1,"name":"John","year":1972}');
  V := _JsonFast('{"Database":"\u201d\u00c9\u00c3\u00b6\u00b1\u00a2\u00a7\u00ad\u00a5\u00a4"}');
  j := VariantToUtf8(V.Database);
  Check((j <> '') and
        (j[1] = #$E2) and
        (j[2] = #$80) and
        (j[3] = #$9D), 'e2809d');
  vd := _JsonFast('{"price": 0.156}').price;
  CheckSame(vd, 0.156);
  vd := _JsonFastFloat('{"price": 0.156}').price; // 0.156 is a varCurrency here
  CheckSame(vd, 0.156);
  V1 := _Arr([]);
  vs := 1;
  _Safe(V1)^.AddItem(vs);
  CheckEqual(VariantSaveJson(V1), '[1]', 'VariantSaveJson');
  vd := 1.7;
  _Safe(V1)^.AddItem(vd);
  CheckEqual(VariantSaveJson(V1), '[1,1.7]');
  _Safe(V1)^.SetValueByPath('0', 2);
  CheckEqual(VariantSaveJson(V1), '[2,1.7]');
  _Safe(V1)^.SetValueByPath('-2', 1.5);
  CheckEqual(VariantSaveJson(V1), '[1.5,1.7]');
  V2 := _obj(['id', 0]);
  CheckEqual(VariantSaveJson(V2), '{"id":0}');
  Check(_Safe(V2)^.SetValueByPath('id', 1) <> nil);
  CheckEqual(VariantSaveJson(V2), '{"id":1}');
  Check(_Safe(V2)^.SetValueByPath('id.name', 'toto') = nil);
  V1.Add(V2);
  CheckEqual(VariantSaveJson(V1), '[1.5,1.7,{"id":1}]');
  s := 'abc';
  V1.Add(s);
  CheckEqual(VariantSaveJson(V1), '[1.5,1.7,{"id":1},"abc"]');
  RawUtf8ToVariant('def', V2);
  _Safe(V1)^.AddItem(V2);
  CheckEqual(VariantSaveJson(V1), '[1.5,1.7,{"id":1},"abc","def"]');
  Doc.Clear;
  Doc.InitObjectFromPath('name', 'toto');
  CheckEqual(Doc.ToJson, '{"name":"toto"}');
  CheckEqual(Doc.ToUrlEncode('/root'), '/root?name=toto');
  Doc.Clear;
  Doc.InitObjectFromPath('people.age', 30);
  CheckEqual(Doc.ToJson, '{"people":{"age":30}}');
  Check(Doc.SetValueByPath('people.age', 31) <> nil);
  Check(Doc.SetValueByPath('people2.name', 'toto') = nil);
  CheckEqual(Doc.ToJson, '{"people":{"age":31}}');
  Check(Doc.SetValueByPath('people2.name', 'toto', {create=}true) <> nil);
  CheckEqual(Doc.ToJson, '{"people":{"age":31},"people2":{"name":"toto"}}');
  check(not Doc.GetDocVariantByPath('Peopl2', dv));
  check(Doc.GetDocVariantByPath('People2', dv));
  checkEqual(dv^.ToJson, '{"name":"toto"}');
  pv := Doc.GetPVariantByPath('people2.NAME');
  check(pv <> nil);
  check(pv^ = 'toto', 'toto');
  Check(Doc.DeleteByPath('people2.Name'));
  checkEqual(Doc.ToJson, '{"people":{"age":31},"people2":{}}');
  Check(not Doc.DeleteByPath('people22'));
  Check(Doc.DeleteByPath('people2'));
  checkEqual(Doc.ToJson, '{"people":{"age":31}}');
  check(Doc.O['people'].ToJson = '{"age":31}');
  check(Doc.O['people2'].ToJson = 'null');
  Doc.O_['people2'].AddValue('name', 'titi');
  CheckEqual(Doc.ToJson, '{"people":{"age":31},"people2":{"name":"titi"}}');
  Check(Doc.SetValueByPath('people2.name', 'toto') <> nil);
  CheckEqual(Doc.ToJson, '{"people":{"age":31},"people2":{"name":"toto"}}');
  check(Doc.A['arr'].ToJson = 'null');
  Doc.A_['arr'].AddItems([1, 2.2, '3']);
  CheckEqual(Doc.ToJson, '{"people":{"age":31},"people2":{"name":"toto"},"arr":[1,2.2,"3"]}');
  Check(Doc.Equals(_Safe(Doc.GetValuesByStartName(''))^));
  CheckEqual(_Safe(Doc.GetValuesByStartName('xxx'))^.Count, 0);
  CheckEqual(_Safe(Doc.GetValuesByStartName('people'))^.Count, 2);
  v := Doc.GetValuesByStartName('people2');
  CheckEqual(_Safe(v)^.Count, 1);
  CheckEqual(_Safe(v).ToJson, '{"people2":{"name":"toto"}}');
  CheckEqual(_Safe(Doc.GetValuesByStartName('arr'))^.Count, 1);
  Doc.Clear;
  check(Doc.A['test'].ToJson = 'null');
  Doc.A_['test']^.AddItems([1, 2]);
  j := Doc.ToJson;
  checkEqual(j, '{"test":[1,2]}');
  check(Doc.A['test'].ToJson = '[1,2]');
  Doc.A_['test']^.AddItems([3, 4]);
  CheckEqual(Doc.ToJson, '{"test":[1,2,3,4]}');
  check(Doc.A['test'].ToJson = '[1,2,3,4]');
  Doc.Clear;
  check(not Doc.FlattenAsNestedObject('wrong'));
  Doc.InitJson('{"p.a1":5,"p.a2":"dfasdfa"}');
  check(not Doc.FlattenAsNestedObject('wrong'));
  CheckEqual(Doc.ToJson, '{"p.a1":5,"p.a2":"dfasdfa"}');
  check(Doc.FlattenAsNestedObject('p'));
  check(Doc.Exists('p'));
  CheckEqual(Doc.ToJson, '{"p":{"a1":5,"a2":"dfasdfa"}}');
  check(not Doc.FlattenAsNestedObject('p'));
  Doc.Clear;
  Doc.InitJson('{"pa1":5,"pa2":"dfasdfa"}');
  check(not Doc.FlattenAsNestedObject('p'));
  check(Doc.FlattenAsNestedObject('p', #0));
  CheckEqual(Doc.ToJson, '{"p":{"a1":5,"a2":"dfasdfa"}}');
  Doc.Clear;
  Doc.InitJson('{"a":{"b":1,"c":1},d:3}');
  Check(Doc.FlattenFromNestedObjects);
  CheckEqual(Doc.ToJson, '{"a.b":1,"a.c":1,"d":3}');
  Doc.Clear;
  Doc.InitJson('{a:{b:1,b:10},d:3}');
  Check(Doc.FlattenFromNestedObjects('.'));
  CheckEqual(Doc.ToJson, '{"a.b":1,"a.b2":10,"d":3}');
  Doc.Clear;
  Doc.InitJson('{"arr":["a","b","c"]}');
  Check(not Doc.FlattenFromNestedObjects('.'));
  CheckEqual(Doc.ToJson, '{"arr":["a","b","c"]}');
  Doc.Clear;
  Doc.InitJson('{"arr":["a","b","c"]}');
  Check(Doc.FlattenFromNestedObjects('.', {nestedarray=}0));
  CheckEqual(Doc.ToJson, '{"arr.0":"a","arr.1":"b","arr.2":"c"}');
  Doc.Clear;
  Doc.InitJson('{"arr":["a","b","c"]}');
  Check(Doc.FlattenFromNestedObjects('.', {nestedarray=}1));
  CheckEqual(Doc.ToJson, '{"arr.1":"a","arr.2":"b","arr.3":"c"}');
  Doc.Clear;
  Doc.InitJson('{a:{b:1,b:10},d:3}');
  Check(Doc.FlattenFromNestedObjects(#0));
  CheckEqual(Doc.ToJson, '{"ab":1,"ab2":10,"d":3}');
  s := Doc.ToUrlEncode('/root');
  CheckEqual(s, '/root?ab=1&ab2=10&d=3');
  Doc.Clear;
  CheckEqual(Doc.Count, 0);
  p := PosCharU(s, '?');
  if Check(p <> nil) then
    Doc.InitFromUrl(p + 1, JSON_FAST);
  CheckEqual(Doc.Count, 3);
  CheckEqual(Doc.ToJson, '{"ab":1,"ab2":10,"d":3}');
  s := 'ab=1&ab2=10&ab=3';
  Doc.Clear;
  Doc.InitFromUrl(pointer(s), JSON_FAST);
  CheckEqual(Doc.Count, 2);
  CheckEqual(Doc.ToJson, '{"ab":3,"ab2":10}');
  Doc.Clear;
  Doc.InitFromUrlArray(pointer(s), JSON_FAST);
  CheckEqual(Doc.Count, 2);
  CheckEqual(Doc.ToJson, '{"ab":[1,3],"ab2":10}');
  s := '[{"Val1":"blabla","Val2":"bleble"},{"Val1":"blibli","Val2":"bloblo"}]';
  V := _Json(s);
  V1 := _Copy(V._(0)); // expect a true instance for v1.Val1 := ... below
  check(V1.val1 = 'blabla');
  V2 := _Obj([]); // or TDocVariant.New(v2);
  {$ifdef DISPINVOKE_NO_OLESTR}
  _Safe(V2)^['Val1'] := 'blublu';
  _Safe(V2)^['Val2'] := 'blybly';
  {$else}
  V2.Val1 := 'blublu';
  V2.Val2 := 'blybly';
  {$endif DISPINVOKE_NO_OLESTR}
  V1.Val1 := V2.Val1;
  V1.Val2 := V2.Val2;
  CheckEqual(VariantSaveJson(V1), VariantSaveJson(V2));
  Doc.Clear;
  V := _Json('{"ID": 1,"Notation": "ABC", "Price": 10.1, "CustomNotation": "XYZ"}');
  Doc.InitCopy(V, []);
  Doc.I['ID'] := 2;
  Doc.Delete('CustomNotation');
  s := Doc.ToJson;
  CheckEqual(s, '{"ID":2,"Notation":"ABC","Price":10.1}');
  s := VariantSaveJson(V);
  {$ifdef HASCODEPAGE}
  CheckEqual(GetCodePage(s), CP_UTF8);
  {$endif HASCODEPAGE}
  CheckEqual(s, '{"ID":1,"Notation":"ABC","Price":10.1,"CustomNotation":"XYZ"}');
  {$ifdef HASSAFEITERATORS}
  DoEnumerators;
  DoProduct;
  {$endif HASSAFEITERATORS}
  Doc.Clear;
  s := '[{a:1,b:2,c:0},{a:2,b:1,c:2},{b:3,c:1,a:1}]';
  Doc.InitJson(s);
  Check(Doc.Count = 3);
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact), s, 'd');
  Doc.SortByValue;
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact),
    '[{a:1,b:2,c:0},{a:2,b:1,c:2},{b:3,c:1,a:1}]', 'SortByValue');
  Doc.SortArrayByField('c');
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact),
    '[{a:1,b:2,c:0},{b:3,c:1,a:1},{a:2,b:1,c:2}]', 'SortArrayByField c');
  CheckEqual(Doc.SearchSortedArrayByField('c', 0), 0);
  CheckEqual(Doc.SearchSortedArrayByField('c', 1), 1);
  CheckEqual(Doc.SearchSortedArrayByField('c', 2), 2);
  CheckEqual(Doc.SearchSortedArrayByField('c', 3), -1);
  Doc.SortArrayByField('b');
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact),
    '[{a:2,b:1,c:2},{a:1,b:2,c:0},{b:3,c:1,a:1}]', 'SortArrayByField b');
  CheckEqual(Doc.SearchSortedArrayByField('b', 0), -1);
  CheckEqual(Doc.SearchSortedArrayByField('b', 1), 0);
  CheckEqual(Doc.SearchSortedArrayByField('b', 2), 1);
  CheckEqual(Doc.SearchSortedArrayByField('b', 3), 2);
  Check(x = nil);
  Doc.SortArrayByFields(['a', 'b'], nil, nil, false, nil, @x);
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact),
    '[{a:1,b:2,c:0},{b:3,c:1,a:1},{a:2,b:1,c:2}]', 'SortArrayByField ab');
  CheckEqual(Doc.SearchSortedArrayByField('a', 0), -1);
  CheckEqual(Doc.SearchSortedArrayByField('a', 1), 0);
  CheckEqual(Doc.SearchSortedArrayByField('a', 2), 2);
  CheckEqual(length(x), 2);
  CheckEqual(x[0], 0);
  CheckEqual(x[1], 2);
  Doc.Clear;
  s := '{un:{a:1},dos:{a:2},tres:{a:1},quatro:{a:1}}';
  Doc.InitJson(s);
  Doc.SortByValue;
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact),
    '{tres:{a:1},quatro:{a:1},un:{a:1},dos:{a:2}}', 'SortByValue2');
  Doc.SortByValue(nil, false, {SortFallbackName=}@StrIComp);
  s := Doc.ToJson('', '', jsonUnquotedPropNameCompact);
  CheckEqual(s, '{quatro:{a:1},tres:{a:1},un:{a:1},dos:{a:2}}', 'SortByValue3');
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact), s, 'SortByValue4');
  Doc.SortByValue(nil, false, {SortFallbackName=}@StrIComp);
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact), s, 'SortByValue5');
  Doc.Clear;
  Doc.InitJson(s);
  Doc.SortByValue(nil, false, {SortFallbackName=}@StrIComp);
  CheckEqual(Doc.ToJson('', '', jsonUnquotedPropNameCompact), s, 'SortByValue6');
  // some tests to avoid regression about bugs reported by users on forum
  lTable := TOrmTableJson.Create('');
  try
    lTable.UpdateFrom(TEST_DATA_1, lRefreshed, nil);
    ndx := lTable.FieldIndex('RELATION_ID');
    Check(ndx = 3);
    lTable.SortFields(ndx);
    Doc.Clear;
    i := lTable.SearchFieldSorted('10', {RELATION_ID}ndx);
    lTable.ToDocVariant(i, variant(Doc));
    Doc.Delete('REC_ID');
    Doc.Clear;
    i := lTable.SearchFieldSorted('11', {RELATION_ID}ndx);
    lTable.ToDocVariant(i, variant(Doc));
    V := Doc.Value['PHONE'];
    check(V = '1234');
  finally
    lTable.Free;
  end;
  Doc.Clear;
  Check(Doc.InitJson(TEST_DATA_2));
  s := Doc.U['raw_licence'];
  Check(s <> '');
  Check(IsValidJson(s, {strict=}true));
  Doc.Clear;
  Doc.InitJson('{"order_id": -1}');
  CheckEqual(Doc.I['order_id'], -1);
  Doc2.Clear;
  Doc2.InitJson('{"order_id": -1}');
  Check(Doc.Equals(Doc2));
  Doc.Clear;
  Doc.InitJson('[{"order_id": -1}]');
  Check(Doc.IsArray);
  Check(Doc._[0]^.Count = 1);
  Doc2.Clear;
  Doc2.InitArrayFromResults('[{"order_id": -1}]');
  Check(Doc.Equals(Doc2), 'InitArrayFromResults1');
  Doc.Clear;
  Doc.InitJson(
   '{' + #13#10 +
   '	"CostCenter": {' + #13#10 +
   '		"ContactData": [{' + #13#10 +
   '			"ContactID": 1637001,' + #13#10 +
   '			"ContactTypeID": 0,' + #13#10 +
   '			"ContactType": "Adresse",' + #13#10 +
   '			"PropertyValueID": 572326,' + #13#10 +
   '			"PropertyID": 175,' + #13#10 +
   '			"DoubleValue": 6.92616701126099,' + #13#10 +
   '			"ShortStringValue": "6.92617",' + #13#10 +
   '			"PropertyType": 7,' + #13#10 +
   '			"PropertyName": "Longitude",' + #13#10 +
   '			"PropertyNotation": "Longitude",' + #13#10 +
   '			"IsRequired": false' + #13#10 +
   '		}, {' + #13#10 +
   '			"PropertyValueID": 572327,' + #13#10 +
   '			"PropertyID": 174,' + #13#10 +
   '			"DoubleValue": 51.5208320617676,' + #13#10 +
   '			"ShortStringValue": "51.5208",' + #13#10 +
   '			"PropertyType": 7,' + #13#10 +
   '			"PropertyName": "Latitude",' + #13#10 +
   '			"PropertyNotation": "Latitude",' + #13#10 +
   '			"IsRequired": false' + #13#10 +
   '		}]' + #13#10 +
   '	}' + #13#10 +
   '}', JSON_FAST_FLOAT);
  Check(Doc.Count = 1);
  Check(Doc.Kind = dvObject);
  Check(Doc.IsObject);
  Check(not Doc.IsArray);
  J := Doc.ToJson('', '', jsonUnquotedPropNameCompact);
  CheckEqual(J, '{CostCenter:{ContactData:[{ContactID:1637001,ContactTypeID:0,' +
    'ContactType:"Adresse",PropertyValueID:572326,PropertyID:175,DoubleValue:' +
    '6.92616701126099,ShortStringValue:"6.92617",PropertyType:7,PropertyName:' +
    '"Longitude",PropertyNotation:"Longitude",IsRequired:false},{PropertyValueID:' +
    '572327,PropertyID:174,DoubleValue:51.5208320617676,ShortStringValue:"51.5208",' +
    'PropertyType:7,PropertyName:"Latitude",PropertyNotation:"Latitude",' +
    'IsRequired:false}]}}');
  Doc2.Clear;
  Doc2.InitJson(J, JSON_FAST_FLOAT);
  Check(Doc2.Equals(Doc));
  J := StringFromFile(WorkDir + 'm1.json');
  if J <> '' then
  begin
    check(IsValidUtf8(J));
    check(IsValidUtf8NotVoid(J));
    check(IsValidUtf8Small(J));
    check(IsValidJson(J));
    _Json(J, v, [dvoReturnNullForUnknownProperty,
      dvoAllowDoubleValue, dvoValueCopiedByReference]);
    CheckEqual(_Safe(v)^.Count, 1);
    _Safe(v)^.SaveToJsonFile(WorkDir + 'm1-saved0.json');
    VarClear(v); // release memory ASAP
    Doc.Clear;
    Doc.InitJson(J, JSON_FAST_FLOAT + [dvoSerializeAsExtendedJson]);
    CheckEqual(Doc.Count, 1);
    Doc.SaveToJsonFile(WorkDir + 'm1-saved1.json');
    Doc.Clear;
    Doc.InitJsonInPlace(pointer(J), JSON_FAST_FLOAT);
    CheckEqual(Doc.Count, 1);
    Doc.SaveToJsonFile(WorkDir + 'm1-saved2.json');
    Doc.Clear;
  end;
  CheckOle('[]', varArray or varVariant);
  CheckOle('[1]', varArray or varInt64);
  CheckOle('[1,2,3]', varArray or varInt64);
  CheckOle('[-1,0,2147483647]', varArray or varInt64);
  CheckOle('[-1,0,9223372036854775807]', varArray or varInt64);
  CheckOle('[1.5]', varArray or varDouble);
  CheckOle('[1.5,-2.75,3.1415926535]', varArray or varDouble);
  CheckOle('[1,2.5,3]', varArray or varDouble);
  CheckOle('[1.5,2,3]', varArray or varDouble);
  CheckOle('[true]', varArray or varBoolean);
  CheckOle('[true,false,true]', varArray or varBoolean);
  CheckOle('[""]', varArray or varOleStr);
  CheckOle('["one","two","th\"ee"]', varArray or varOleStr);
  CheckOle('[null]', varArray or varVariant);
  CheckOle('[null,null]', varArray or varVariant);
  CheckOle('[1,null,2]', varArray or varVariant);
  CheckOle('[1,"2",3.14]', varArray or varVariant);
  CheckOle('[1,true,"abc",null]', varArray or varVariant);
  CheckOle('["abc",null]', varArray or varVariant);
  CheckOle('[true,null,false]', varArray or varVariant);
  CheckOle('{}', varOleStr);
  CheckOle('{"a":1}', varOleStr);
  CheckOle('{"a":1,"b":"text","c":true}', varOleStr);
  CheckOle('[[1,2],[3,4]]', varOleStr);
  CheckOle('[1,[2,3],4]', varOleStr);
  CheckOle('{"a":[1,2,3]}', varOleStr);
  CheckOle('{"a":{"b":1}}', varOleStr);
  // validate some other TDocVariant features
  TDocVariantDepth;
end;

// wrapper used to test GetPublishedMethods()
function GetPublishedMethodAddr(aClass: TClass; const aName: RawUtf8): pointer;
var
  methods: TPublishedMethodInfoDynArray;
  m: PtrInt;
begin
  if (aClass <> nil) and
     (aName <> '') then
    for m := 0 to GetPublishedMethods(nil, methods, aClass) - 1 do
      if IdemPropNameU(methods[m].Name, aName) then
      begin
        result := methods[m].Method.Code;
        exit;
      end;
  result := nil;
end;

type
  TMyEnum = (enFirst, enTwo, enThree, enFour, enFive);
  TMyEnumPart = enTwo .. enFour;
  TSetMyEnum = set of TMyEnum;
  TSetMyEnumPart = set of TMyEnumPart; // validate partial sets
  TEnumPetStore1 = (
    epsNone, epsAvailable, epsPending, epsSold);
  TEnumPetStore1Set = set of TEnumPetStore1;

  TComplexClass = class(TPersistent) // also validate RTL TPersistent support
  private
    csv: RawUtf8;
    function GetArray: TRawUtf8DynArray;
    procedure SetArray(const AValue: TRawUtf8DynArray);
  published
    property arr: TRawUtf8DynArray
      read GetArray write SetArray;
  end;
  TLocalClass = class(TInterfacedPersistent)
  protected
    fValue: RawUtf8;
  published
    property Value: RawUtf8
      read fValue;
  end;
  TInheritedClass = class(TLocalClass)
  protected
    fAnother: integer;
  published
    property Another: integer
      read fAnother;
  end;

const
  ENUMPETSTORE1_TXT: array[TEnumPetStore1] of RawUtf8 = (
    '', 'available', 'pending', 'sold');

function TComplexClass.GetArray: TRawUtf8DynArray;
begin
  result := nil;
  CsvToRawUtf8DynArray(pointer(csv), result);
end;

procedure TComplexClass.SetArray(const AValue: TRawUtf8DynArray);
begin
  csv := RawUtf8ArrayToCsv(AValue);
end;

{$ifdef HASEXTRECORDRTTI} // Delphi 2010+ enhanced RTTI
type
  TTest = packed record
    d: TDate;
  end;
  TCat = packed record
    Name: RawUtf8
  end;
  TCatDynArray = array of TCat;
  TPeople = packed record
    Cat: TCat;
    CatNested: packed record
      Name: RawUtf8;
    end;
    Cats: TCatDynArray;
    CatsNested: array of TCat;
  end;
{$endif HASEXTRECORDRTTI}

procedure TTestCoreProcess._RTTI;
var
  i: Integer;
  tmp, u, json: RawUtf8;
  auto: TPersistentAutoCreateFieldsTest;
  local: TLocalClass;
  inh: TInheritedClass;
  i64: Int64;
  int: IUnknown;
  s: TSynLogLevels;
  ps: TEnumPetStore1;
  pss, pss2: TEnumPetStore1Set;
  psa: array of TEnumPetStore1;
  P: PUtf8Char;
  astext: boolean;
  k: TRttiKind;
  t: TRttiParserType;
  eoo: AnsiChar;
  e: TEmoji;
  ep: TSetMyEnumPart;
  cc: TComplexClass;
  v: variant;
  {$ifdef HASEXTRECORDRTTI}
  r: TRttiCustom;
  d: TTest;
  {$endif HASEXTRECORDRTTI}
begin
  // some paranoid checks
  for k := low(k) to high(k) do
  begin
    Check(Assigned(RTTI_FINALIZE[k]) = (k in rkManagedTypes + [rkClass]));
    Check(Assigned(RTTI_MANAGEDCOPY[k]) = (k in rkManagedTypes));
  end;
  CheckEqual(SizeOf(TRttiVarData), SizeOf(TVarData));
  CheckEqual(SizeOf(TSynVarData), SizeOf(TVarData));
  Check(@PRttiVarData(nil)^.PropValue = @PVarData(nil)^.VAny);
  for t := succ(low(t)) to high(t) do
    Check(Assigned(PT_INFO[t]) <> (t in (ptComplexTypes - [ptOrm, ptTimeLog])));
  {$ifdef HASEXTRECORDRTTI}
  // quickly validate Delphi 2010+ exxtended RTTI
  r := Rtti.RegisterType(TypeInfo(TPeople));
  check(r <> nil);
  checkEqual(r.Props.Count, 4);
  checkEqual(r.Props.List[0].Name, 'Cat');
  checkEqual(r.Props.List[1].Name, 'CatNested');
  checkEqual(r.Props.List[2].Name, 'Cats');
  checkEqual(r.Props.List[3].Name, 'CatsNested');
  u := '{D:"2025-01-01"}';
  d.d := 0;
  Check(RecordLoadJson(d, u, TypeInfo(TTest)));
  check(d.d <> 0);
  {$endif HASEXTRECORDRTTI}
  // CSV (or JSON array) to set
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), ''), 0, 'TSetMyEnum0');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), 'none'), 0, 'TSetMyEnum?');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), 'enFirst'), 1, 'TSetMyEnum1');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), 'entwo'), 2, 'TSetMyEnum2');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), 'two,first'), 3, 'TSetMyEnum3');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), '"two","first"'), 3, 'TSetMyEnum4');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), '["two","first"]'), 3, 'TSetMyEnum5');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), '[ "FIRST" ]'), 1, 'TSetMyEnum6');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), 'two,"first"'), 3, 'TSetMyEnum7');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), '"two" , first'), 3, 'TSetMyEnum8');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), '*'), 31, 'TSetMyEnum*1');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), '["*"]'), 31, 'TSetMyEnum*2');
  checkEqual(GetSetCsvValue(TypeInfo(TSetMyEnum), ' ONE , *'), 31, 'TSetMyEnum*3');
  // JSON array to set
  ep := [enTwo];
  CheckEqual(byte(ep), 2);
  tmp := '["enTwo"]';
  p := UniqueRawUtf8(tmp);
  i := GetSetNameValue(TypeInfo(TSetMyEnum), p, eoo);
  checkEqual(i, 2, 'TSetMyEnum');
  Check(p = nil); // as in mORMot 1
  // JSON to set with a partial enum (MinValue/MaxValue)
  tmp := '["enTwo"]';
  p := UniqueRawUtf8(tmp);
  i := GetSetNameValue(TypeInfo(TSetMyEnumPart), p, eoo);
  checkEqual(i, 2, 'TSetMyEnumPart1');
  Check(p = nil);
  tmp := '["enFirst", "entwo"  ]';
  p := UniqueRawUtf8(tmp);
  i := GetSetNameValue(TypeInfo(TSetMyEnumPart), p, eoo);
  checkEqual(i, 2, 'TSetMyEnumPart2');
  Check(p = nil);
  tmp := '"five,first,two"';
  p := UniqueRawUtf8(tmp);
  i := GetSetNameValue(TypeInfo(TSetMyEnumPart), p, eoo);
  checkEqual(i, 2, 'TSetMyEnumPart3');
  tmp := '"four,first,two"';
  p := UniqueRawUtf8(tmp);
  i := GetSetNameValue(TypeInfo(TSetMyEnumPart), p, eoo);
  checkEqual(i, 10, 'TSetMyEnumPart3');
  // emoji testing
  EmojiInit; // setup global variables
  check(EMOJI_UTF8[eNone] = '');
  checkEqualHex(EMOJI_UTF8[eGrinning], 'F09F9880');
  checkEqualHex(EMOJI_UTF8[ePray], 'F09F998F');
  check(EmojiFromText(Pointer(EMOJI_UTF8[eGrinning]), 4) = eNone);
  check(EmojiFromText(nil, 0) = eNone);
  checkEqual(EmojiToDots('toto'), 'toto');
  for e := low(e) to high(e) do
  begin
    check(EmojiFromText(pointer(EMOJI_TEXT[e]), length(EMOJI_TEXT[e])) = e);
    if e = eNone then
      continue;
    check(length(EMOJI_UTF8[e]) = 4);
    P := Pointer(EMOJI_UTF8[e]);
    checkEqual(NextUtf8Ucs4(P), $1f5ff + ord(e));
    FormatUtf8(':smile % ok', [EMOJI_TAG[e]], tmp);
    P := pointer(tmp);
    check(EmojiParseDots(P) = eNone);
    check(IdemPChar(P, 'SMILE :'));
    inc(P, 6);
    check(P^ = ':');
    check(EmojiParseDots(P) = e);
    check(IdemPChar(P, ' OK'));
    checkEqual(EmojiToDots(EMOJI_UTF8[e]), EMOJI_TAG[e]);
    checkEqual(EmojiToDots(' ' + EMOJI_UTF8[e] + ' '), ' ' + EMOJI_TAG[e] + ' ');
    checkEqual(EmojiToDots(EmojiFromDots(tmp)), tmp);
  end;
  tmp := ':) :( :JoY: :o :|';
  P := pointer(tmp);
  check(EmojiParseDots(P) = eSmiley);
  check(P^ = ' ');
  inc(P);
  check(EmojiParseDots(P) = eFrowning);
  check(IdemPChar(P, ' :JOY:'));
  inc(P);
  check(EmojiParseDots(P) = eJoy);
  check(P^ = ' ');
  inc(P);
  check(EmojiParseDots(P) = eOpen_mouth);
  check(P^ = ' ');
  inc(P);
  check(EmojiParseDots(P) = eExpressionless);
  check(P^ = #0);
  // enumerates
  with PRttiInfo(TypeInfo(TSynLogLevel))^.EnumBaseType^ do
    for i := 0 to integer(high(TSynLogLevel)) do
    begin
      {$ifdef VERBOSE}
      writeln(i, ' ', GetEnumName(i)^, ' ', GetEnumNameTrimed(i));
      {$endif VERBOSE}
      tmp := GetEnumNameTrimed(i);
      Check(GetEnumNameValue(GetEnumName(i)^) = i);
      Check(GetEnumNameTrimedValue(tmp) = i);
      Check(GetEnumNameTrimedValue(pointer(tmp)) = i);
      Check(GetEnumNameValue(tmp) = i);
      Check(GetEnumNameValue(QuotedStrJson(tmp)) = i);
      Check(GetEnumNameValue(pointer(tmp)) = i);
      Check(GetEnumNameValue(
        mormot.core.rtti.GetEnumName(TypeInfo(TSynLogLevel), i)^) = i);
      Check(mormot.core.rtti.GetEnumNameValue(
        TypeInfo(TSynLogLevel), pointer(tmp), length(tmp), true) = i);
      tmp := GetEnumName(i)^;
      Check(mormot.core.rtti.GetEnumNameValue(
        TypeInfo(TSynLogLevel), pointer(tmp), length(tmp)) = i);
    end;
  // set to JSON
  for astext := false to true do
  begin
    integer(s) := 0;
    for i := -1 to ord(high(TSynLogLevel)) do
    begin
      if i >= 0 then
        SetBit(s, i);
      tmp := SaveJson(s, TypeInfo(TSynLogLevels), astext);
      {$ifdef HASCODEPAGE}
      CheckEqual(GetCodePage(tmp), CP_UTF8);
      {$endif HASCODEPAGE}
      if astext then
        case i of
          -1:
            Check(tmp = '[]');
          0:
            Check(tmp = '["sllNone"]');
        else
          if i = ord(high(TSynLogLevel)) then
            Check(tmp = '["*"]');
        end
      else
        Check(GetCardinal(pointer(tmp)) = cardinal(s));
      tmp := tmp + ','; // mimics GetJsonField layout
      P := pointer(tmp);
      eoo := ' ';
      Check(mormot.core.json.GetSetNameValue(TypeInfo(TSynLogLevels), P, eoo) =
        cardinal(s));
      Check(eoo = ',');
    end;
  end;
  Check(PRttiInfo(TypeInfo(TSynLogLevels))^.SetEnumType =
    PRttiInfo(TypeInfo(TSynLogLevel))^.EnumBaseType);
  // custom enumerates/sets
  SetLength(psa, 1);
  pss2 := [];
  for ps := low(ps) to high(ps) do
  begin
    pss := [];
    include(pss, ps);
    include(pss2, ps);
    CheckEqual(GetSetNameCustom(TypeInfo(TEnumPetStore1Set),
      pss, @ENUMPETSTORE1_TXT), ENUMPETSTORE1_TXT[ps]);
    psa[0] := ps;
    CheckEqual(GetEnumArrayNameCustom(psa, length(ENUMPETSTORE1_TXT),
      @ENUMPETSTORE1_TXT), ENUMPETSTORE1_TXT[ps]);
  end;
  u := GetSetNameCustom(TypeInfo(TEnumPetStore1Set), pss2, @ENUMPETSTORE1_TXT);
  CheckEqual(u, ',available,pending,sold');
  u := GetSetName(TypeInfo(TEnumPetStore1Set), pss2, {trimmed=}false);
  CheckEqual(u, 'epsNone,epsAvailable,epsPending,epsSold');
  u := GetSetName(TypeInfo(TEnumPetStore1Set), pss2, {trimmed=}true);
  CheckEqual(u, 'None,Available,Pending,Sold');
  u := SaveJson(pss2, TypeInfo(TEnumPetStore1Set));
  {$ifdef HASCODEPAGE}
  CheckEqual(GetCodePage(u), CP_UTF8);
  {$endif HASCODEPAGE}
  CheckEqual(u, '15');
  u := SaveJson(pss2, TypeInfo(TEnumPetStore1Set), {enumastext=}true);
  CheckEqual(u, '["*"]');
  TRttiJson.RegisterCustomEnumValues([
    TypeInfo(TEnumPetStore1), TypeInfo(TEnumPetStore1Set), @ENUMPETSTORE1_TXT]);
  u := SaveJson(pss2, TypeInfo(TEnumPetStore1Set));
  CheckEqual(u, '["available","pending","sold"]');
  TRttiJson.UnRegisterCustomSerializer(TypeInfo(TEnumPetStore1Set));
  json := SaveJson(pss2, TypeInfo(TEnumPetStore1Set));
  CheckEqual(json, '15');
  // class RTTI
  with PRttiInfo(TypeInfo(TOrmTest))^ do
  begin
    Check(InheritsFrom(TOrmTest));
    Check(InheritsFrom(TOrm));
    Check(not InheritsFrom(TOrmPeople));
  end;
  Check(GetDisplayNameFromClass(nil) = '');
  Check(GetDisplayNameFromClass(TOrm) = 'Orm');
  Check(GetDisplayNameFromClass(TOrmPeople) = 'People');
  Check(GetDisplayNameFromClass(TObject) = 'Object');
  Check(GetDisplayNameFromClass(TOrmTable) = 'Table');
  Check(GetDisplayNameFromClass(TSynValidateRest) = 'ValidateRest');
  Check(GetPublishedMethodAddr(TOrm, 'ABC') = nil);
  Check(GetPublishedMethodAddr(TRestServer, 'ABC') = nil);
  Check(GetPublishedMethodAddr(TRestServer, 'STAT') =
    TRestServer.MethodAddress('STAT'));
  Check(GetPublishedMethodAddr(TRestServer, 'timestamp') =
    TRestServer.MethodAddress('TIMEstamp'));
  Check(not SeemsRealObject(nil));
  auto := TPersistentAutoCreateFieldsTest.CreateFake;
  try
    Check(SeemsRealObject(auto));
    Check(auto.Value1 <> nil);
    Check(auto.Value2 <> nil);
    tmp := ObjectToJson(auto);
    CheckEqual(tmp, '{"Text":"text","Value1":{"Real":1.5,"Imaginary":2.5},' +
      '"Value2":{"Real":1.7,"Imaginary":2.7}}');
    Check(SeemsRealObject(auto));
    {$ifdef FPC}
    u := 'TPersistentAutoCreateFieldsTest';
    JsonForDebug(@auto, u, json);
    CheckEqual(json, tmp);
    u := '';
    JsonForDebug(@auto, u, json);
    CheckEqual(json, '');
    u := 'TUnknown'; // wrong name
    JsonForDebug(@auto, u, json);
    CheckEqual(json, '');
    u := 'TLocalClass'; // wrong name but same fields
    JsonForDebug(@auto, u, json);
    CheckEqual(json, '');
    {$endif FPC}
  finally
    auto.Free;
  end;
  CheckEqual(ClassFieldCountWithParents(TPersistent), 0);
  CheckEqual(ClassFieldCountWithParents(TSynPersistent), 0);
  CheckEqual(ClassFieldCountWithParents(TInterfacedPersistent), 0);
  CheckEqual(ClassFieldCountWithParents(TLocalClass), 1);
  CheckEqual(ClassFieldCountWithParents(TInheritedClass), 2);
  Check(ClassFieldPropWithParents(TLocalClass, 'value')^.Name^ = 'Value');
  Check(ClassFieldPropWithParents(TLocalClass, 'Value', true)^.Name^ = 'Value');
  Check(ClassFieldPropWithParents(TLocalClass, 'value', true) = nil);
  Check(ClassFieldPropWithParents(TInheritedClass, 'VALUE')^.Name^ = 'Value');
  Check(ClassFieldPropWithParents(TInheritedClass, 'Value', true)^.Name^ = 'Value');
  Check(ClassFieldPropWithParents(TInheritedClass, 'VALUE', true) = nil);
  Check(ClassFieldPropWithParentsU(TLocalClass, 'value')^.Name^ = 'Value');
  Check(ClassFieldPropWithParentsU(TLocalClass, 'Value', true)^.Name^ = 'Value');
  Check(ClassFieldPropWithParentsU(TLocalClass, 'value', true) = nil);
  Check(ClassFieldPropWithParentsU(TInheritedClass, 'VALUE')^.Name^ = 'Value');
  Check(ClassFieldPropWithParentsU(TInheritedClass, 'Value', true)^.Name^ = 'Value');
  Check(ClassFieldPropWithParentsU(TInheritedClass, 'VALUE', true) = nil);
  Check(ClassInheritsFromName(TLocalClass, 'TLocalClass'));
  Check(ClassInheritsFromName(TLocalClass, 'TInterfacedPersistent'));
  Check(ClassInheritsFromName(TLocalClass, 'TInterfacedObject'));
  Check(ClassInheritsFromName(TLocalClass, 'TObject'));
  Check(ClassInheritsFromName(TInheritedClass, 'TInheritedClass'));
  Check(ClassInheritsFromName(TInheritedClass, 'TLocalClass'));
  Check(ClassInheritsFromName(TInheritedClass, 'TObject'));
  Check(ClassInheritsFromName(TLocalClass, 'TLOCALCLASS'));
  Check(ClassInheritsFromName(TLocalClass, 'TINTERFACEDPERSISTENT'));
  Check(ClassInheritsFromName(TLocalClass, 'TINTERFACEDOBJECT'));
  Check(ClassInheritsFromName(TLocalClass, 'TOBJECT'));
  Check(ClassInheritsFromName(TInheritedClass, 'TINHERitedClass'));
  Check(ClassInheritsFromName(TInheritedClass, 'TLOCALClass'));
  Check(ClassInheritsFromName(TInheritedClass, 'TOBJECt'));
  Check(not ClassInheritsFromName(TLocalClass, 'TSynPersistent'));
  Check(not ClassInheritsFromName(TLocalClass, 'TPersistent'));
  Check(not ClassInheritsFromName(TLocalClass, 'TInheritedClass'));
  CheckEqual(ClassFieldNamesAllPropsAsText(TPersistent), '');
  CheckEqual(ClassFieldNamesAllPropsAsText(TLocalClass), 'Value');
  CheckEqual(ClassFieldNamesAllPropsAsText(TInheritedClass), 'Another,Value');
  CheckEqual(ClassFieldNamesAllPropsAsText(TPersistent, true), '');
  CheckEqual(ClassFieldNamesAllPropsAsText(TLocalClass, true), 'Value: RawUtf8');
  CheckEqual(ClassFieldNamesAllPropsAsText(TInheritedClass, true),
    'Another: Integer; Value: RawUtf8');
  local := TLocalClass.Create;
  int := local; // will do local.Free
  local.fValue := 'test';
  tmp := '{"Value":"test"}';
  Check(Rtti.FindClass(TLocalClass) = nil, 'check before registered to the Rtti');
  {$ifdef FPC}
  u := 'TLocalClass';
  JsonForDebug(@local, u, json);
  CheckEqual(json, tmp);
  u := '';
  JsonForDebug(@local, u, json);
  CheckEqual(json, '');
  u := 'TUnknown'; // wrong name
  JsonForDebug(@local, u, json);
  CheckEqual(json, '');
  {$endif FPC}
  CheckEqual(ObjectToJson(local), tmp);
  Check(Rtti.FindClass(TLocalClass) <> nil, 'check after registered to the Rtti');
  {$ifdef FPC}
  u := 'TLocalClass';
  JsonForDebug(@local, u, json);
  CheckEqual(json, tmp, 'exact class');
  u := 'TObject';
  JsonForDebug(@local, u, json);
  CheckEqual(json, tmp, 'sub-class');
  u := 'IUnknown';
  JsonForDebug(@int, u, json);
  CheckEqual(json, tmp, 'as IUnknown');
  {$endif FPC}
  Check(not ClassFieldInt64(local, 'another', i64));
  Check(not ClassFieldText(local, 'another', u));
  CheckNotEqual(u, 'test');
  Check(ClassFieldText(local, 'value', u));
  CheckEqual(u, 'test');
  inh := TInheritedClass.Create;
  i64 := 1;
  Check(ClassFieldInt64(inh, 'another', i64));
  CheckEqual(i64, 0);
  int := inh;
  inh.fAnother := 10;
  Check(ClassFieldInt64(inh, 'another', i64));
  CheckEqual(i64, 10);
  CheckEqual(u, 'test');
  Check(ClassFieldText(inh, 'value', u));
  CheckEqual(u, '');
  inh.fValue := 'toto';
  Check(ClassFieldText(inh, 'value', u));
  CheckEqual(u, 'toto');
  cc := TComplexClass.Create;
  try
    CheckEqual(RawUtf8ArrayToCsv(cc.arr), '');
    Check(GetValueObject(cc, 'arr', v));
    CheckEqual(_Safe(v)^.ToJson, '[]');
    cc.arr := TRawUtf8DynArrayFrom(['win32', 'win64']);
    CheckEqual(RawUtf8ArrayToCsv(cc.arr), 'win32,win64');
    Check(GetValueObject(cc, 'arr', v));
    CheckEqual(_Safe(v)^.ToJson, '["win32","win64"]');
    Check(SeemsRealObject(cc));
  finally
    cc.Free;
  end;
end;

type
  TOne = record
    head: TLockedListOne; // first field - as required by TLockedList
    data1, data2: integer;
  end;
  POne = ^TOne;

procedure TTestCoreProcess.DataStructures;
const
  N = 1000000;
var
  list: TLockedList;
  i, j: integer;
  o, next: POne;
begin
  list.Init(SizeOf(TOne));
  CheckEqual(list.Count, 0);
  for i := 1 to N do
  begin
    o := list.New;
    CheckEqual(list.Count, i);
    o^.data1 := i;
    o^.data2 := i * 3;
  end;
  CheckEqual(list.Count, N);
  o := list.Head;
  for i := N downto 1 do
  begin
    Check(o <> nil);
    CheckEqual(o^.data1, i, 'new0');
    CheckEqual(o^.data2, i * 3, 'new1');
    o := o^.head.next;
  end;
  j := 0;
  o := list.Head;
  for i := N downto 1 do
  begin
    Check(o <> nil);
    next := o^.head.next;
    if i and 255 = 0 then
      list.Free(o)
    else
      inc(j);
    o := next;
  end;
  CheckEqual(list.Count, j);
  o := list.Head;
  for i := N downto 1 do
    if i and 255 <> 0 then
    begin
      Check(o <> nil);
      CheckEqual(o^.data1, i, 'del');
      CheckEqual(o^.data2, i * 3);
      o := o^.head.next;
    end;
  for i := 1 to 3 do
    list.Free(list.Head);
  CheckEqual(list.Count, j - 3, 'del from head');
  o := list.Head;
  for i := N - 3 downto 1 do
    if i and 255 <> 0 then
    begin
      Check(o <> nil);
      CheckEqual(o^.data1, i);
      CheckEqual(o^.data2, i * 3);
      o := o^.head.next;
    end;
  for i := N - 2 to N do
  begin
    o := list.New; // from recycled slot
    o^.data1 := i;
    o^.data2 := i * 3;
  end;
  CheckEqual(list.Count, j);
  for i := N downto 1 do
    if i and 255 <> 0 then
    begin
      Check(o <> nil);
      CheckEqual(o^.data1, i, 'new2');
      CheckEqual(o^.data2, i * 3);
      o := o^.head.next;
    end;
  list.Clear;
  CheckEqual(list.Count, 0);
  list.Done;
  CheckEqual(list.Count, 0);
end;

procedure TTestCoreProcess.UrlEncoding;
var
  i, j: integer;
  s, t, d: RawUtf8;
  hf: TTextWriterHtmlFormat;
  w: TTextWriter;
  name, value, utf: RawUtf8;
  str: string;
  P: PUtf8Char;
  Guid2: TGuid;
  rec: TSubAB;
  tmp: TTextWriterStackBuffer;
const
  guid: TGuid = '{c9a646d3-9c61-4cb7-bfcd-ee2522c8f633}';

  procedure DoOne(const value, expected: RawUtf8);
  var
    p: PUtf8Char;
  begin
    w.CancelAll;
    w.AddUrlNameNormalize(pointer(value), length(value));
    CheckEqual(w.TextLength, length(expected), 'before');
    p := w.GetTextAsBuffer; // validate this method insteas of SetText()
    Check(p <> nil);
    Check(p[length(expected)] = #0, 'end with #0');
    if expected <> '' then
      Check(CompareMem(p, pointer(expected), length(expected)));
    CheckEqual(w.TextLength, length(expected), 'after');
  end;

  procedure Test(decoded, encoded: RawUtf8);
  begin
    CheckEqual(UrlEncode(decoded), encoded);
    Check(UrlDecode(encoded) = decoded);
    Check(UrlDecode(PUtf8Char(encoded)) = decoded);
    if decoded[1] <> '/' then
      insert('/', decoded, 1); // as AddUrlNameNormalize() does
    DoOne(StringReplaceChars(encoded, '+', ' '), decoded); // + only after ?
  end;

begin
  w := TTextWriter.CreateOwnedStream(tmp);
  try
    DoOne('', '/');
    DoOne('a', '/a');
    DoOne('ab', '/ab');
    DoOne('a%20b', '/a b');
    DoOne('a% b', '/a% b');
    DoOne('/', '/');
    DoOne('//', '/');
    DoOne('a/b', '/a/b');
    DoOne('a//b', '/a/b');
    DoOne('a///b', '/a/b');
    DoOne('/ab', '/ab');
    DoOne('//ab', '/ab');
    DoOne('///ab', '/ab');
    DoOne('ab/', '/ab/');
    DoOne('ab//', '/ab/');
    DoOne('ab///', '/ab/');
    DoOne('a/b/', '/a/b/');
    DoOne('/ab//', '/ab/');
    DoOne('//ab///', '/ab/');
    DoOne('ab'#0, '/ab');
    DoOne('ab'#0'c', '/ab');
    DoOne('/ab'#0'c', '/ab');
    DoOne('/ab//'#0'c', '/ab/');
    DoOne(#0'c', '/');
    Test('abcdef', 'abcdef');
    Test('where=name like :(''Arnaud%'')', 'where%3Dname+like+%3A%28%27Arnaud%25%27%29');
    Test('"Aardvarks lurk, OK?"', '%22Aardvarks+lurk%2C+OK%3F%22');
    Test('"Aardvarks lurk, OK%"', '%22Aardvarks+lurk%2C+OK%25%22');
    Test('abcdefyzABCDYZ01239_-.~ ', 'abcdefyzABCDYZ01239_-.%7E+');
  finally
    FreeAndNil(w);
  end;
  str := Utf8ToString(UrlEncode(StringToUtf8('https://test3.diavgeia.gov.gr/doc/')));
  check(str = 'https%3A%2F%2Ftest3.diavgeia.gov.gr%2Fdoc%2F');
  CheckEqual(UrlDecode('where=name%20like%20:(%27Arnaud%%27):'),
    'where=name like :(''Arnaud%''):', 'URI from browser');
  P := UrlDecodeNextNameValue('where=name+like+%3A%28%27Arnaud%25%27%29%3A', name, value);
  Check(P <> nil);
  Check(P^ = #0);
  Check(name = 'where');
  Check(value = 'name like :(''Arnaud%''):');
  P := UrlDecodeNextNameValue('where%3Dname+like+%3A%28%27Arnaud%25%27%29%3A',
    name, value);
  Check(P <> nil);
  Check(P^ = #0);
  Check(name = 'where');
  Check(value = 'name like :(''Arnaud%''):');
  P := UrlDecodeNextNameValue('where%3Dname+like+%3A%28%27Arnaud%%27%29%3A', name, value);
  Check(P <> nil);
  Check(P^ = #0);
  Check(name = 'where');
  Check(value = 'name like :(''Arnaud%''):', 'URI from browser');
  P := UrlDecodeNextNameValue('name%2Ccom+plex=value', name, value);
  Check(P <> nil);
  Check(P^ = #0);
  CheckEqual(name, 'name,com plex');
  CheckEqual(value, 'value');
  P := UrlDecodeNextNameValue('name%2Ccomplex%3Dvalue', name, value);
  Check(P <> nil);
  Check(P^ = #0);
  CheckEqual(name, 'name,complex');
  CheckEqual(value, 'value');
  for i := 0 to 100 do
  begin
    j := i * 5; // circumvent weird FPC code generation bug in -O2 mode
    s := RandomUtf8(j);
    Check(length(s) >= j);
    CheckEqual(UrlDecode(UrlEncode(s)), s, s);
  end;
  utf := BinToBase64Uri(@Guid, SizeOf(Guid));
  Check(utf = '00amyWGct0y_ze4lIsj2Mw');
  utf := BinToBase64Uri(PHash128(@Guid)^);
  Check(utf = '00amyWGct0y_ze4lIsj2Mw');
  FillCharFast(Guid2, SizeOf(Guid2), 0);
  Check(Base64uriToBin(utf, @Guid2, SizeOf(Guid2)));
  Check(IsEqualGuid(Guid2, Guid));
  Check(IsEqualGuid(@Guid2, @Guid));
  CheckEqual(UrlEncode(''), '');
  CheckEqual(UrlDecode(''), '');
  CheckEqual(UrlEncodeName(''), '');
  CheckEqual(UrlDecodeName(''), '');
  CheckEqual(UrlEncode('abc'), 'abc');
  CheckEqual(UrlEncode('ab0c'), 'ab0c');
  CheckEqual(UrlEncode('ab c'), 'ab+c');
  CheckEqual(UrlEncode('ab+c'), 'ab%2Bc');
  CheckEqual(UrlEncodeName('abc'), 'abc');
  CheckEqual(UrlEncodeName('ab0c'), 'ab0c');
  CheckEqual(UrlEncodeName('ab c'), 'ab%20c');
  CheckEqual(UrlEncodeName('ab+c'), 'ab%2Bc');
  CheckEqual(UnescapeHex(''), '');
  CheckEqual(UnescapeHex('\'), '');
  CheckEqual(UnescapeHex('\3'), '3');
  CheckEqual(UnescapeHex('\31'), '1');
  CheckEqual(UnescapeHex('\3123456'), '123456');
  CheckEqual(UnescapeHex('123\3456'), '123456');
  CheckEqual(UnescapeHex('123\\56'), '123\56');
  CheckEqual(UnescapeHex('12345\36'), '123456');
  CheckEqual(UnescapeHex('12345\6'), '123456');
  CheckEqual(UnescapeHex('123\'#10'456'), '123456');
  CheckEqual(UnescapeHex('12\'#13#10#13#10'3456'), '123456');
  CheckEqual(UrlEncode(['select', 'int', 'where', 0]), '?select=int&where=0');
  CheckEqual(UrlEncode(['select', 'int', 'where', 0],
    [ueEncodeNames, ueSkipVoidValue]), '?select=int');
  CheckEqual(UrlEncode(['select', 'int', 'where', 0],
    [ueEncodeNames]), '?select=int&where=0');
  CheckEqual(UrlEncode(['select', '', 'where', 0],
    [ueEncodeNames]), '?select=&where=0');
  CheckEqual(UrlEncode(['select', '', 'where', 0],
    [ueEncodeNames, ueSkipVoidString]), '?where=0');
  CheckEqual(UrlEncode(['select', '', 'wh ere', 0],
    [ueEncodeNames, ueSkipVoidString]), '?wh%20ere=0');
  CheckEqual(UrlEncode(['select', '', 'where', 0],
    [ueEncodeNames, ueSkipVoidValue]), '');
  CheckEqual(UrlEncodeFull('prefix%', [0], ['select', '', 'where', 0],
    [ueEncodeNames, ueSkipVoidValue]), 'prefix0');
  CheckEqual(UrlEncodeFull(
    '/api/templates/%/vms/', ['uuid'],
    ['owner', 'own', 'name', 'aname', 'os', 'mos', 'os_version', 123,
     'os_pretty_name', '', 'architecture', 'arch64'],
    [ueSkipVoidString]), '/api/templates/uuid/vms/?owner=own&name=aname&os=mos' +
    '&os_version=123&architecture=arch64');
  CheckEqual(UrlEncodeFull('', [], ['select', '', '*where', '1,"2",and three'],
    [ueStarNameIsCsv]), '?select=&where=1&where=2&where=and+three');
  CheckEqual(UrlEncodeFull('', [], ['select', '', '*where', ''],
    [ueStarNameIsCsv, ueSkipVoidString]), '');
  value := '123';
  CheckEqual(UrlEncodeFull('', [], ['one', value, 'another', 'toto'],
    OPENAPI_URLENCODER), '?one=123&another=toto');
  Rtti.RegisterFromText(TypeInfo(TSubAB), __TSubAB);
  rec.a := 'A';
  rec.b := 1;
  value := DeepObjectEncode(@rec, TypeInfo(TSubAB), 'fields[');
  CheckEqual(value, 'fields[a]=A&fields[b]=1');
  CheckEqual(UrlEncodeFull('', [], ['num', 10, '=fields', value],
    OPENAPI_URLENCODER), '?num=10&fields[a]=A&fields[b]=1');
  rec.a := 'Hello world & test';
  value := DeepObjectEncode(@rec, TypeInfo(TSubAB), 'fields[');
  CheckEqual(value, 'fields[a]=Hello+world+%26+test&fields[b]=1');
  rec.a := '';
  value := DeepObjectEncode(@rec, TypeInfo(TSubAB), 'fields[');
  CheckEqual(value, 'fields[b]=1');
  CheckEqual(UrlEncodeFull('', [], ['=fields', value],
    OPENAPI_URLENCODER), '?fields[b]=1');
  CheckEqual(UrlEncodeFull('', [], ['=fields', value, 'another', 'toto',
    'three', 3], OPENAPI_URLENCODER), '?fields[b]=1&another=toto&three=3');
  rec.b := 0;
  value := DeepObjectEncode(@rec, TypeInfo(TSubAB), 'fields[');
  CheckEqual(value, '');
  CheckEqual(UrlEncodeFull('', [], ['=fields', value], OPENAPI_URLENCODER), '');
  CheckEqual(HeadersEncode([]), '');
  CheckEqual(HeadersEncode(['a']), '');
  CheckEqual(HeadersEncode(['a', '1', 'b']), '');
  CheckEqual(HeadersEncode(['Cookie: id=', '42']), 'Cookie: id=42'#13#10);
  CheckEqual(HeadersEncode(['a', '1', 'b', 2]), 'a: 1'#13#10'b: 2'#13#10);
  CheckEqual(HeadersEncode(['a', '', 'b', '2', 'c', '3']), 'b: 2'#13#10'c: 3'#13#10);
  CheckEqual(HeadersEncode(['a', '1', '', '2', 'c', '3']), 'a: 1'#13#10'c: 3'#13#10);
  CheckEqual(HeadersEncode(['a', '1', 'b', '', 'c', '3']), 'a: 1'#13#10'c: 3'#13#10);
  CheckEqual(HeadersEncode(['a', '', 'b', '']), '');
  for i := 1 to 100 do
  begin
    s := RandomIdentifier(i);
    Check(not NeedsHtmlEscape(pointer(s), hfAnyWhere));
    Check(not NeedsXmlEscape(pointer(s)));
    t := UrlEncode(s);
    Check(t <> '');
    CheckEqual(UrlDecode(t), s);
    CheckEqual(t, s, 'plain');
    t := UrlEncodeName(s);
    Check(t <> '');
    CheckEqual(UrlDecodeName(t), s);
    CheckEqual(t, s, 'plainname');
    s := RandomUtf8(i);
    Check(length(s) >= i);
    Check(not NeedsHtmlEscape(pointer(s), hfNone));
    t := UrlEncode(s);
    Check(t <> '');
    Check(PosExChar(' ', t) = 0, 'nospace');
    Check((PosExChar('+', t) <> 0) = (PosExChar(' ', s) <> 0), 'noplus');
    CheckEqual(UrlDecode(t), s);
    d := 'seleCT=' + t + '&where=' + Int32ToUtf8(i);
    CheckEqual(UrlEncode(['seleCT', s, 'where', i]), '?' + d);
    CheckEqual(UrlEncode(['seleCT', s, 'where', i], [ueTrimLeadingQuestionMark]), d);
    CheckEqual(UrlEncode(['seleCT', s, 'where', i],
      [ueTrimLeadingQuestionMark, ueEncodeNames]), d);
    CheckEqual(UrlEncode(['seleCT', s, 'where', i],
      [ueTrimLeadingQuestionMark, ueEncodeNames, ueSkipVoidValue]), d);
    CheckEqual(UrlEncode(['seleCT', s, 'where', i],
      [ueTrimLeadingQuestionMark, ueEncodeNames, ueSkipVoidString]), d);
    t := EscapeHex(s, LDAP_ESC[true]);
    Check(t <> '');
    if length(t) = length(s) then
      CheckEqual(t, s)
    else
      Check(PosExChar('\', t) <> 0);
    CheckEqual(UnescapeHex(t), s, 'UnescapeHex');
    t := UrlEncodeName(s);
    Check(t <> '');
    Check(PosExChar(' ', t) = 0, 'nospacename');
    Check(PosExChar('+', t) = 0, 'noplusname');
    CheckEqual(UrlDecodeName(t), s);
  end;
  for hf := low(hf) to high(hf) do
  begin
    for i := 1 to 10 do
    begin
      s := RandomIdentifier(i);
      Check(not NeedsHtmlEscape(pointer(s), hf));
      CheckEqual(HtmlEscape(s, hf), s, 'HtmlEscape');
      CheckEqual(ShortStringToUtf8(HtmlEscapeShort(s, hf)), s);
      Check(not NeedsXmlEscape(pointer(s)));
      CheckEqual(XmlEscape(s), s, 'XmlEscape');
    end;
    s := 'some &';
    Check((hf = hfNone) or NeedsHtmlEscape(pointer(s), hf));
    Check(NeedsXmlEscape(pointer(s)));
    s := '&';
    Check((hf = hfNone) or NeedsHtmlEscape(pointer(s), hf));
    Check(NeedsXmlEscape(pointer(s)));
    s := '& some';
    Check((hf = hfNone) or NeedsHtmlEscape(pointer(s), hf));
    Check(NeedsXmlEscape(pointer(s)));
    t := HtmlEscape(s, hf);
    Check((t = s) <> (hf <> hfNone));
    if hf <> hfNone then
      CheckEqual(t, '&amp; some');
    CheckEqual(ShortStringToUtf8(HtmlEscapeShort(s, hf)), t);
  end;
  CheckEqual(XmlEscape('&'), '&amp;');
  CheckEqual(XmlEscape(' &'), ' &amp;');
  CheckEqual(XmlEscape('& '), '&amp; ');
  CheckEqual(XmlEscape('& some'), '&amp; some');
  CheckEqual(XmlEscape('<&>'), '&lt;&amp;&gt;');
  CheckEqual(XmlEscape('a<b&c>d'), 'a&lt;b&amp;c&gt;d');
  CheckEqual(XmlEscape('"'), '&quot;');
  CheckEqual(XmlEscape(''''), '&apos;');
  CheckEqual(XmlEscape('a"b''c'), 'a&quot;b&apos;c');
  CheckEqual(XmlEscape(#9), '&#x09;');
  CheckEqual(XmlEscape(#10), '&#x0a;');
  CheckEqual(XmlEscape(#13), '&#x0d;');
  CheckEqual(XmlEscape('a'#9'b'#10'c'#13'd'), 'a&#x09;b&#x0a;c&#x0d;d');
  for i := 1 to 31 do
    if not (i in [9, 10, 13]) then
    begin
      FastSetString(s, PAnsiChar('a b'), 3); // allocated, so writable below
      PByteArray(s)[1] := i; // #1..#31 are not allowed in any XML 1.0 document
      CheckEqual(XmlEscape(s), 'ab', 'ignored control char');
    end;
end;

procedure TTestCoreProcess._TSelectStatement;
var
  Stmt: TSelectStatement;
  Props: TOrmProperties;
  bits: TFieldBits;
  withID: boolean;

  procedure NewStmt(const SQL: RawUtf8);
  begin
    Stmt.Free;
    Stmt := TSelectStatement.Create(SQL,
      Props.Fields.IndexByName, Props.SimpleFieldSelect);
    Check(Stmt.SqlStatement = SQL, 'Statement should be valid');
  end;

  procedure CheckIdData(limit, offset: integer);
  begin
    Check(Stmt.TableName = 'tab');
    Check(Stmt.Where = nil, 'no WHERE clause');
    Check((length(Stmt.Select) = 2) and
          (Stmt.Select[0].Field = 0) and
          (Props.Fields.List[Stmt.Select[1].Field - 1].name = 'Data'));
    Check(Stmt.Limit = limit);
    Check(Stmt.Offset = offset);
  end;

  procedure CheckWhere(isOR: Boolean);
  begin
    Check(Stmt.TableName = 'tab');
    Check(length(Stmt.Where) = 2);
    Check(Stmt.Where[0].Field = 0);
    Check(Stmt.Where[0].Operation = opGreaterThanOrEqualTo);
    Check(Stmt.Where[0].ValueInteger = 10);
    Check(Stmt.Where[1].JoinedOR = isOR);
    Check(Props.Fields.List[Stmt.Where[1].Field - 1].name = 'YearOfBirth');
    Check(Stmt.Where[1].Operation = opGreaterThan);
    Check(Stmt.Where[1].ValueInteger = 1600);
    Check(Stmt.Limit = 10);
    Check(Stmt.Offset = 20);
    Check((length(Stmt.Select) = 2) and
          (Stmt.Select[1].Field = 0) and
          (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'Data'));
    Check(Stmt.OrderByField = nil);
  end;

begin
  CheckEqual(GetDbError, '');
  SetDbError('test1');
  CheckEqual(GetDbError, 'test1');
  SetDbError('test2');
  CheckEqual(GetDbError, 'test2');
  ClearDbError;
  CheckEqual(GetDbError, '');
  SetDbError('test3');
  CheckEqual(GetDbError, 'test3');
  ClearDbError;
  CheckEqual(GetDbError, '');
  Stmt := nil;
  Props := TOrmPeople.OrmProps;
  Check(Props <> nil);
  NewStmt('select * from atable');
  Check(Stmt <> nil);
  Check(Stmt.TableName = 'atable');
  Check(Stmt.Where = nil);
  Stmt.SelectFieldBits(bits, withID);
  Check(withID);
  Check(IsEqual(bits, Props.SimpleFieldsBits[ooSelect]));
  Check(Stmt.OrderByField = nil);
  NewStmt('select iD,Data from tab');
  CheckIdData(0, 0);
  Check(Stmt.OrderByField = nil);
  NewStmt('select iD,Data from tab order by firstname');
  CheckIdData(0, 0);
  Check((length(Stmt.OrderByField) = 1) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName'));
  Check(Stmt.OrderByFieldDesc = []);
  NewStmt('select iD,Data from tab order by firstname desc');
  CheckIdData(0, 0);
  Check((length(Stmt.OrderByField) = 1) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName'));
  Check(Stmt.OrderByFieldDesc = [0]);
  NewStmt('select rowid , Data from tab order by firstname , lastname desc');
  CheckIdData(0, 0);
  Check((length(Stmt.OrderByField) = 2) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName') and
        (Props.Fields.List[Stmt.OrderByField[1] - 1].name = 'LastName'));
  Check(Stmt.OrderByFieldDesc = [1]);
  NewStmt('select rowid,Data from tab order by firstname,lastname limit 10');
  CheckIdData(10, 0);
  Check((length(Stmt.OrderByField) = 2) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName') and
        (Props.Fields.List[Stmt.OrderByField[1] - 1].name = 'LastName'));
  Check(Stmt.OrderByFieldDesc = []);
  NewStmt('select rowid,Data from tab order by firstname desc,lastname limit 10');
  CheckIdData(10, 0);
  Check((length(Stmt.OrderByField) = 2) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName') and
        (Props.Fields.List[Stmt.OrderByField[1] - 1].name = 'LastName'));
  Check(Stmt.OrderByFieldDesc = [0]);
  NewStmt('select rowid,Data from tab group by firstname order by firstname,lastname');
  CheckIdData(0, 0);
  Check((length(Stmt.GroupByField) = 1) and
        (Props.Fields.List[Stmt.GroupByField[0] - 1].name = 'FirstName'));
  Check((length(Stmt.OrderByField) = 2) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName') and
        (Props.Fields.List[Stmt.OrderByField[1] - 1].name = 'LastName'));
  NewStmt('select rowid,Data from tab group by firstname,lastname limit 10');
  CheckIdData(10, 0);
  Check((length(Stmt.GroupByField) = 2) and
        (Props.Fields.List[Stmt.GroupByField[0] - 1].name = 'FirstName') and
        (Props.Fields.List[Stmt.GroupByField[1] - 1].name = 'LastName'));
  Check(Stmt.OrderByFieldDesc = []);
  NewStmt('select iD,Data from tab limit   20');
  CheckIdData(20, 0);
  Check(Stmt.OrderByField = nil);
  Check(Stmt.OrderByFieldDesc = []);
  NewStmt('select iD,Data from tab  offset   20');
  CheckIdData(0, 20);
  Check(Stmt.OrderByField = nil);
  Check(Stmt.OrderByFieldDesc = []);
  NewStmt(
    'select data,iD from tab where id >= 10 limit 10 offset 20 order by firstname desc');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 1);
  Check(Stmt.Where[0].Field = 0);
  Check(Stmt.Where[0].Operation = opGreaterThanOrEqualTo);
  Check(Stmt.Where[0].ValueInteger = 10);
  Check(Stmt.Limit = 10);
  Check(Stmt.Offset = 20);
  Check((length(Stmt.Select) = 2) and
        (Stmt.Select[1].Field = 0) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'Data'));
  Check((length(Stmt.OrderByField) = 1) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName'));
  Check(Stmt.OrderByFieldDesc = [0]);
  NewStmt('select iD,Data from tab where id in (1, 2, 3)');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 1);
  Check(Stmt.Where[0].Field = 0);
  Check(Stmt.Where[0].Operation = opIn);
  Check(Stmt.Where[0].Value = '[1,2,3]');
  Check(Stmt.OrderByField = nil);
  NewStmt('select iD,Data from tab where firstname in ( ''a'' ,  ''b'', ''3''  ) order by id desc');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 1);
  Check(Props.Fields.List[Stmt.Where[0].Field - 1].name = 'FirstName');
  Check(Stmt.Where[0].Operation = opIn);
  Check(Stmt.Where[0].Value = '["a","b","3"]');
  Check((length(Stmt.OrderByField) = 1) and
        (Stmt.OrderByField[0] = 0));
  Check(Stmt.OrderByFieldDesc = [0]);
  NewStmt('select data,iD from tab where id >= 10 and YearOfBirth > 1600 limit 10 offset 20');
  CheckWhere(false);
  NewStmt('select data,iD from tab where rowid>=10 or YearOfBirth>1600 offset 20 limit 10');
  CheckWhere(true);
  NewStmt('select data,iD from tab where id <> 100 or data is not null limit 20 offset 10');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 2);
  Check(Stmt.Where[0].Field = 0);
  Check(Stmt.Where[0].Operation = opNotEqualTo);
  Check(Stmt.Where[0].ValueInteger = 100);
  Check(Stmt.Where[1].JoinedOR);
  Check(Props.Fields.List[Stmt.Where[1].Field - 1].name = 'Data');
  Check(Stmt.Where[1].Operation = opIsNotNull);
  Check(Stmt.Limit = 20);
  Check(Stmt.Offset = 10);
  Check((length(Stmt.Select) = 2) and
        (Stmt.Select[1].Field = 0) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'Data'));
  Check(Stmt.OrderByField = nil);
  NewStmt('select data,iD from tab where firstname like "monet" or data is null limit 20 offset 10');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 2);
  Check(Props.Fields.List[Stmt.Where[0].Field - 1].name = 'FirstName');
  Check(Stmt.Where[0].Operation = opLike);
  Check(Stmt.Where[0].Value = 'monet');
  Check(Stmt.Where[1].JoinedOR);
  Check(Props.Fields.List[Stmt.Where[1].Field - 1].name = 'Data');
  Check(Stmt.Where[1].Operation = opIsNull);
  Check(Stmt.Limit = 20);
  Check(Stmt.Offset = 10);
  Check((length(Stmt.Select) = 2) and
        (Stmt.Select[1].Field = 0) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'Data'));
  Check(Stmt.OrderByField = nil);
  NewStmt('select count(*) from tab');
  Check(Stmt.TableName = 'tab');
  Check(Stmt.Where = nil);
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].Field = 0));
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].FunctionName = 'count'));
  Check(Stmt.Limit = 0);
  NewStmt('select count(*) from tab limit 10');
  Check(Stmt.TableName = 'tab');
  Check(Stmt.Where = nil);
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].Field = 0));
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].FunctionName = 'count'));
  Check(Stmt.Limit = 10);
  NewStmt('select count(*) from tab where yearofbirth>1000 limit 10');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 1);
  Check(Props.Fields.List[Stmt.Where[0].Field - 1].name = 'YearOfBirth');
  Check(Stmt.Where[0].Operation = opGreaterThan);
  Check(Stmt.Where[0].ValueInteger = 1000);
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].Field = 0));
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].FunctionName = 'count'));
  Check(Stmt.Limit = 10);
  NewStmt('select distinct ( yearofdeath )  from  tab where yearofbirth > :(1000): limit 20');
  Check(Stmt.TableName = 'tab');
  Check(length(Stmt.Where) = 1);
  Check(Props.Fields.List[Stmt.Where[0].Field - 1].name = 'YearOfBirth');
  Check(Stmt.Where[0].Operation = opGreaterThan);
  Check(Stmt.Where[0].ValueInteger = 1000);
  Check((length(Stmt.Select) = 1) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'YearOfDeath'));
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].FunctionName = 'distinct'));
  Check(Stmt.Limit = 20);
  NewStmt(
    'select id from tab where id>:(1): and integerdynarraycontains ( yearofbirth , :(10): ) ' +
    'order by firstname desc limit 20');
  Check(Stmt.TableName = 'tab');
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].Field = 0) and
        (Stmt.Select[0].Alias = ''));
  Check(length(Stmt.Where) = 2);
  Check(Stmt.Where[0].Field = 0);
  Check(Stmt.Where[0].Operation = opGreaterThan);
  Check(Stmt.Where[0].ValueInteger = 1);
  Check(Props.Fields.List[Stmt.Where[1].Field - 1].name = 'YearOfBirth');
  Check(Stmt.Where[1].FunctionName = 'INTEGERDYNARRAYCONTAINS');
  Check(Stmt.Where[1].ValueInteger = 10);
  Check(Stmt.Where[1].Operation = opContains);
  Check((length(Stmt.OrderByField) = 1) and
        (Props.Fields.List[Stmt.OrderByField[0] - 1].name = 'FirstName'));
  Check(Stmt.OrderByFieldDesc = [0]);
  Check(Stmt.Limit = 20);
  NewStmt('select max(yearofdeath) as maxYOD from tab where yearofbirth > :(1000):');
  Check(Stmt.TableName = 'tab');
  Check((length(Stmt.Select) = 1) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'YearOfDeath') and
        (Stmt.Select[0].Alias = 'maxYOD') and
        (Stmt.Select[0].ToBeAdded = 0));
  Check(length(Stmt.Where) = 1);
  Check(Props.Fields.List[Stmt.Where[0].Field - 1].name = 'YearOfBirth');
  Check(Stmt.Where[0].Operation = opGreaterThan);
  Check(Stmt.Where[0].ValueInteger = 1000);
  Check((length(Stmt.Select) = 1) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'YearOfDeath'));
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].FunctionName = 'max'));
  Check(Stmt.Limit = 0);
  NewStmt('select max(yearofdeath)+115 as maxYOD from tab where yearofbirth > :(1000):');
  Check(Stmt.TableName = 'tab');
  Check((length(Stmt.Select) = 1) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'YearOfDeath') and
        (Stmt.Select[0].Alias = 'maxYOD') and
        (Stmt.Select[0].ToBeAdded = 115));
  Check(length(Stmt.Where) = 1);
  Check(Props.Fields.List[Stmt.Where[0].Field - 1].name = 'YearOfBirth');
  Check(Stmt.Where[0].Operation = opGreaterThan);
  Check(Stmt.Where[0].ValueInteger = 1000);
  Check((length(Stmt.Select) = 1) and
        (Props.Fields.List[Stmt.Select[0].Field - 1].name = 'YearOfDeath'));
  Check((length(Stmt.Select) = 1) and
        (Stmt.Select[0].FunctionName = 'max'));
  Check(Stmt.Limit = 0);
  Stmt.Free;
end;

type
  TTestMonitorUsage = class(TSynMonitorUsage)
  protected
    function SaveDB(ID: integer; const Track: variant;
      Gran: TSynMonitorUsageGranularity): boolean; override;
    function LoadDB(ID: integer; Gran: TSynMonitorUsageGranularity;
      out Track: variant): boolean; override;
  public
    Db: PDocVariantData; // store the records as JSON, by ID
  end;

function TTestMonitorUsage.SaveDB(ID: integer; const Track: variant;
  Gran: TSynMonitorUsageGranularity): boolean;
begin
  Db^.U[Int32ToUtf8(ID)] := VariantSaveJson(Track);
  result := true;
end;

function TTestMonitorUsage.LoadDB(ID: integer;
  Gran: TSynMonitorUsageGranularity; out Track: variant): boolean;
begin
  Track := _JsonFast(Db^.U[Int32ToUtf8(ID)]);
  result := not VarIsVoid(Track);
end;

procedure TTestCoreProcess._TSynMonitorUsage;
var
  id: TSynMonitorUsageID;
  now, id2: TTimelog;
  n: TTimeLogBits absolute now;
  i: integer;
  s, s2: RawUtf8;

  procedure CheckTruncate(gran: TSynMonitorUsageGranularity);
  var
    trunc: TSynMonitorUsageID;
  begin
    Check(id.Granularity = gran);
    trunc.FromTimeLog(now);
    trunc.Truncate(gran);
    CheckEqual(trunc.Value, id.Value, 'truncate');
  end;

  procedure CheckRestart;
  var
    db: TDocVariantData;
    usage: TTestMonitorUsage;
    a, b: TSynMonitor;

    procedure OneTask(mon: TSynMonitor; month, day: integer);
    var
      t: TTimeLogBits;
    begin
      mon.ProcessDoTask;
      t.From(2026, month, day, 12, 0, 0);
      usage.Modified(mon, [], t.Value);
    end;

    procedure CheckTasks(aID: integer; const name: RawUtf8; expected: Int64);
    var
      rec: variant;
      v: PDocVariantData;
      n: Int64;
      i: PtrInt;
    begin
      rec := _JsonFast(db.U[Int32ToUtf8(aID)]);
      v := _Safe(rec)^.O[name]^.A['TaskCount'];
      n := 0;
      for i := 0 to v^.Count - 1 do
        inc(n, VariantToInt64Def(v^.Values[i], 0));
      CheckEqual(n, expected, name);
    end;

  begin
    db.InitFast(dvObject);
    a := TSynMonitor.Create('a');
    b := TSynMonitor.Create('b');
    try
      usage := TTestMonitorUsage.Create;
      try
        usage.Db := @db;
        usage.Track([a, b]);
        OneTask(a, 1, 30);
        OneTask(b, 1, 30);
      finally
        usage.Free;
      end;
      // restart on another day, with b tracked only during the next month
      usage := TTestMonitorUsage.Create;
      try
        usage.Db := @db;
        usage.Track([a]);
        OneTask(a, 1, 31);
        OneTask(a, 2, 1);
        usage.Track([b]);
        OneTask(b, 2, 1);
      finally
        usage.Free;
      end;
      id.From(2026, 1);
      CheckTasks(id.Value, 'a', 2);
      CheckTasks(id.Value, 'b', 1);
      id.From(2026, 2);
      CheckTasks(id.Value, 'a', 1);
      CheckTasks(id.Value, 'b', 1);
      id.From(2026);
      CheckTasks(id.Value, 'a', 3);
      CheckTasks(id.Value, 'b', 2);
    finally
      b.Free;
      a.Free;
    end;
  end;

begin
  CheckRestart;
  id.Value := 0;
  now := TimeLogNowUtc and not pred(1 shl 12); // truncate to hour resolution
  id.FromNowUtc;
  Check((id.ToTimeLog = now) or
        (id.ToTimeLog = TimeLogNowUtc and not pred(1 shl 12)), 'FromNowUtc');
  id.FromTimeLog(now);
  s := n.Text(true);
  id2 := id.ToTimeLog;
  s2 := id.Text(true);
  CheckEqual(id2, now, 'id');
  CheckEqual(s2, s, 's');
  for i := 1 to 200 do
  begin
    n.From(n.ToDateTime + RandomDouble * 50);
    now := now and not pred(1 shl 12);
    s := n.Text(true);
    id.SetTime(mugYear, n.Year);
    id.SetTime(mugMonth, n.Month);
    id.SetTime(mugDay, n.Day);
    id.SetTime(mugHour, n.Hour);
    id2 := id.ToTimeLog;
    s2 := id.Text(true);
    CheckEqual(id2, now, 'id#');
    CheckEqual(s2, s, 's#');
    Check(id.Granularity = mugHour);
    id.From(n.Year, n.Month, n.Day);
    CheckTruncate(mugDay);
    id.From(n.Year, n.Month);
    CheckTruncate(mugMonth);
    id.From(n.Year);
    CheckTruncate(mugYear);
  end;
end;

procedure TTestCoreProcess.Folders;
var
  folder, subfolder, basefolder: TFileName;

  procedure DoOne(opt: TFindFilesOptions; const mask: TFileName);
  var
    f1: TFindFilesDynArray;
    {$ifdef OSPOSIX}
    f2: TFindFilesDynArray;
    p1, p2: PFindFiles;
    siz: Int64;
    {$endif OSPOSIX}
    n1, n2: TFileNameDynArray;
    i: PtrInt;
  begin
    f1 := FindFiles(folder, mask, '', opt);
    {$ifdef OSPOSIX} // not needed on Windows where FindFiles=FindFilesRtl
    siz := FindFilesSize(f1);
    FindFilesRtl(folder, mask, '', opt, f2); // use TSearchRec on POSIX
    CheckEqual(length(f1), length(f2));
    CheckEqual(FindFilesSize(f2), siz);
    p1 := pointer(f1);
    p2 := pointer(f2);
    for i := 1 to length(f1) do
    begin
      Check(p1 <> p2);
      if not (ffoSortByDate in opt) then // only dates are identical after sort
      begin
        Check(p1^.Name = p2^.Name);
        CheckEqual(p1^.Size, p2^.Size, 'size');
        CheckEqual(p1^.Attr, p2^.Attr, 'attr');
      end;
      CheckSameTime(p1^.Timestamp, p2^.Timestamp);
      if p1^.Size > 0 then
        dec(siz, p1^.Size);
      inc(p1);
      inc(p2);
    end;
    CheckEqual(siz, 0);
    Check(RunUntilSigTerminatedPidFile = MakeString([
      Executable.ProgramFilePath, '.', Executable.ProgramName, '.pid']));
    {$endif OSPOSIX}
    if ffoSortByDate in opt then
      exit; // FileNames() knows no date
    n1 := FileNames(folder, mask, opt);
    CheckEqual(length(f1), length(n1));
    for i := 0 to high(f1) do
      Check(f1[i].Name = n1[i]);
    n2 := FindFilesDynArrayToFileNames(f1);
    CheckEqual(length(n1), length(n2));
    for i := 0 to high(n1) do
      Check(n1[i] = n2[i]);
  end;

  procedure DoOptions(opt: TFindFilesOptions);
  begin
    DoOne(opt + [ffoExcludesDir], FILES_ALL);
    DoOne(opt, FILES_ALL);
    DoOne(opt + [ffoExcludesDir], '*.txt');
    DoOne(opt, '*.txt');
  end;

  procedure DoFolder(const one: TFileName);
  begin
    folder := one;
    DoOptions([]);
    DoOptions([ffoIncludeHiddenFiles]);
    DoOptions([ffoSortByName]); // "human" sort by extension then name
    DoOptions([ffoSortByFullName]); // name-only sort
    DoOptions([ffoSortByDate]);
    DoOptions([ffoIncludeFolder]);
    DoOptions([ffoIncludeFolder, ffoSortByName]);
    DoOptions([ffoIncludeFolder, ffoSortByFullName]);
    DoOptions([ffoSubFolder]);
    DoOptions([ffoSubFolder, ffoSortByName]);
    DoOptions([ffoSubFolder, ffoSortByFullName]);
    DoOne([ffoSubFolder, ffoSortByName], '*.txt;*.json');
    DoOne([ffoSubFolder, ffoSortByName, ffoExcludesDir], '*.txt;*.json');
    DoOne([ffoSubFolder, ffoSortByFullName], '*.txt;*.json');
    DoOne([ffoSubFolder, ffoSortByDate], '*.txt;*.json');
  end;

begin
  // create at least two sub-folder levels to validate proper recursive process
  {$ifdef OSANDROID}
  basefolder := WorkDir; // the APK native library directory is read-only
  {$else}
  basefolder := Executable.ProgramFilePath;
  {$endif OSANDROID}
  subfolder := EnsureDirectoryExists([
    basefolder, 'data', 'synecc', 'level2']);
  Check(subfolder <> '', 'subfolder');
  Check(FileFromString('non void folder', subfolder + 'test.txt'));
  // exercise SQLite shard discovery on all platforms
  Check(FileFromString('shard', subfolder + 'test0000.dbs'));
  folder := subfolder;
  DoOne([ffoSortByName], 'test0*.dbs'); // actual InitShards mask
  CheckEqual(length(FindFiles(folder, 'test0*.dbs')), 1, 'shard scan');
  Check(DeleteFile(subfolder + 'test0000.dbs'));
  // we can't use Executable.ProgramFilePath because of its live mormot*.log
  DoFolder(basefolder + 'data');
  DoFolder(basefolder + 'log');
  Check(DirectoryDelete(subfolder), subfolder);
end;


procedure TTestCoreProcess._YAML;
begin
  YamlParseGoldenReferences;
  YamlRoundtrip;
  YamlErrorCases;
  YamlFileApi;
  YamlRecursionDepth;
  YamlOpenapiEquivalence;
end;

type
  TYamlGoldenCase = record
    Name: RawUtf8;
    Yaml: RawUtf8;
    ExpectedJson: RawUtf8;
  end;

const
  // golden cases, covering the I/O matrix of spec-yaml-support.md
  GOLDEN: array[0..46] of TYamlGoldenCase = (
    (Name: 'empty-flow-map';
     Yaml: '{}';
     ExpectedJson: '{}'),
    (Name: 'empty-flow-seq';
     Yaml: '[]';
     ExpectedJson: '[]'),
    (Name: 'block-map-simple';
     Yaml: 'a: 1'#10'b: two';
     ExpectedJson: '{"a":1,"b":"two"}'),
    (Name: 'block-seq-simple';
     Yaml: '- x'#10'- y';
     ExpectedJson: '["x","y"]'),
    (Name: 'nested-seq-of-map';
     Yaml: 'list:'#10'  - a: 1';
     ExpectedJson: '{"list":[{"a":1}]}'),
    (Name: 'compact-seq-same-indent';
     // YAML 1.2 allows "- item" at same indent as parent key (common in OpenAPI)
     Yaml: 'servers:'#10'- url: /api'#10'tags:'#10'- name: pet'#10'  description: dogs';
     ExpectedJson: '{"servers":[{"url":"/api"}],"tags":[{"name":"pet","description":"dogs"}]}'),
    (Name: 'leading-doc-marker';
     // single "---" at file start is a directives-end marker (not multi-doc);
     // commonly emitted by yq/jq/Kubernetes/GitHub specs
     Yaml: '---'#10'a: 1'#10'b: 2';
     ExpectedJson: '{"a":1,"b":2}'),
    (Name: 'dash3-in-block-scalar';
     // indented "---" inside a literal block must be treated as literal
     // content, not as a multi-doc marker (seen in github REST API spec)
     Yaml: 'k: |'#10'  line1'#10'  ---'#10'  line3';
     ExpectedJson: '{"k":"line1\n---\nline3\n"}'),
    (Name: 'nested-map-of-seq';
     Yaml: 'outer:'#10'  inner:'#10'    - 1'#10'    - 2';
     ExpectedJson: '{"outer":{"inner":[1,2]}}'),
    (Name: 'flow-inline-mixed';
     Yaml: '{a: [1, 2], b: {c: d}}';
     ExpectedJson: '{"a":[1,2],"b":{"c":"d"}}'),
    (Name: 'scalar-types';
     Yaml: 'n: null'#10'b: true'#10'i: 42'#10'f: 3.14'#10's: hi';
     ExpectedJson: '{"n":null,"b":true,"i":42,"f":3.14,"s":"hi"}'),
    (Name: 'scalar-null-variants';
     Yaml: 'a: ~'#10'b:'#10'c: Null';
     ExpectedJson: '{"a":null,"b":null,"c":null}'),
    (Name: 'quoted-keeps-string';
     Yaml: 'a: "1"'#10'b: ''true''';
     ExpectedJson: '{"a":"1","b":"true"}'),
    (Name: 'literal-block';
     Yaml: 'k: |'#10'  line1'#10'  line2';
     ExpectedJson: '{"k":"line1\nline2\n"}'),
    (Name: 'folded-block';
     Yaml: 'k: >'#10'  line1'#10'  line2';
     ExpectedJson: '{"k":"line1 line2\n"}'),
    (Name: 'literal-strip-chomp';
     Yaml: 'k: |-'#10'  line1'#10'  line2';
     ExpectedJson: '{"k":"line1\nline2"}'),
    (Name: 'trailing-comment';
     Yaml: 'a: 1 # ignore'#10'b: 2';
     ExpectedJson: '{"a":1,"b":2}'),
    (Name: 'negative-and-float';
     Yaml: 'a: -7'#10'b: -0.5'#10'c: 1e3'#10'd: 0x10';
     ExpectedJson: '{"a":-7,"b":-0.5,"c":1000,"d":16}'),
    (Name: 'multiline-quoted-backslash';
     // YAML 1.2 §7.5 double-quoted line-continuation via trailing backslash;
     // discovered via Swagger petstore3.yaml line 167
     Yaml: 'description: "Use\'#10'    \ tag1, tag2 for testing."';
     ExpectedJson: '{"description":"Use tag1, tag2 for testing."}'),
    (Name: 'multiline-quoted-folding';
     // YAML 1.2 §7.5 quoted multi-line without trailing \: line-break folds to space
     Yaml: 'k: "line one'#10'  line two"';
     ExpectedJson: '{"k":"line one line two"}'),
    (Name: 'block-key-inline-empty-flow-seq';
     // "key: []" on the RHS of a block-map entry is legal YAML (and common in
     // OpenAPI, e.g. "parameters: []"); regressed against a latent infinite-
     // recursion path in ParseBlockMap previously masked by the 3 fixes above
     Yaml: 'parameters: []'#10'responses: {}';
     ExpectedJson: '{"parameters":[],"responses":{}}'),
    (Name: 'block-key-inline-flow-seq-nonempty';
     Yaml: 'tags: [a, b, c]'#10'name: x';
     ExpectedJson: '{"tags":["a","b","c"],"name":"x"}'),
    (Name: 'markdown-bold-not-alias';
     // "**text**" inside a plain scalar must NOT be rejected as a YAML alias;
     // 182 hits in the GitHub REST API spec once plain-scalar folding is on
     Yaml: 'description: foo **Required** bar';
     ExpectedJson: '{"description":"foo **Required** bar"}'),
    (Name: 'plain-scalar-folded';
     // YAML 1.2 §6.5 plain scalar folding: continuation indented > key indent;
     // discovered via GitHub REST api.github.com.yaml line 156
     Yaml: 'description: If specified, only advisories with this'#10 +
           '  GHSA identifier will be returned.';
     ExpectedJson:
       '{"description":"If specified, only advisories with this GHSA ' +
       'identifier will be returned."}'),
    (Name: 'plain-scalar-folded-with-quotes';
     // GitHub REST spec §3541 continuation line starts with "; that is
     // literal text in a folded plain scalar, not a new quoted scalar
     Yaml: 'description: slug example, such as'#10 +
           '  "My TEam" would become team.';
     ExpectedJson:
       '{"description":"slug example, such as \"My TEam\" would become team."}'),
    (Name: 'ampersand-in-url-is-not-anchor';
     // mid-scalar '&' in query strings is literal text, not an anchor;
     // 27 hits in the GitHub REST spec once plain-scalar folding is on
     Yaml: 'example: https://x.test/?a=1&b=2&c=3';
     ExpectedJson: '{"example":"https://x.test/?a=1&b=2&c=3"}'),
    (Name: 'markdown-image-not-tag';
     // "![alt](url)" in plain-scalar text is markdown, not a YAML tag;
     // 215 hits in the GitHub REST spec
     Yaml: 'description: see ![icon](https://x.test/a.png) inline.';
     ExpectedJson:
       '{"description":"see ![icon](https://x.test/a.png) inline."}'),
    (Name: 'plain-scalar-folded-with-brackets';
     // GitHub REST spec §9656 - a folded plain scalar embeds markdown links
     // like "[text](url)", so a continuation line starting with '[' is text
     Yaml: 'description: uses the'#10 +
           '  [List endpoint](https://example.test) for details.';
     ExpectedJson:
       '{"description":"uses the [List endpoint](https://example.test) ' +
       'for details."}'),
    (Name: 'literal-explicit-indent';
     // YAML 1.2 §8.1.1.1 explicit-indent block scalar: "|2" forces
     // content indent = parent+2, overriding auto-detection. First content
     // line is deeper than parent+2, so auto-detect would mis-compute and
     // break out on the shallower second line.
     Yaml: 'k: |2'#10'      line1'#10'    line2';
     ExpectedJson: '{"k":"    line1\n  line2\n"}'),
    (Name: 'folded-explicit-indent';
     // ">2" sibling of "|2" for folded style: same indent rule applies. After
     // stripping blockIndent=2, both lines still start with a space, so their
     // line break is not folded (YAML 1.2 section 8.1.3)
     Yaml: 'k: >2'#10'      one'#10'    two';
     ExpectedJson: '{"k":"    one\n  two\n"}'),
    (Name: 'explicit-indent-varying-depth';
     // real GitHub REST octocat shape: content lines vary from deeper
     // to shallower but all >= parent+2; auto-detect would truncate at
     // the second line because its indent is less than the first line.
     Yaml: 'v: |2'#10'       A'#10'      B'#10'       C';
     ExpectedJson: '{"v":"     A\n    B\n     C\n"}'),
    (Name: 'literal-blank-lines';
     // n blank lines are n+1 line feeds: only a folded block drops the first
     Yaml: 'k: |'#10'  a'#10#10'  b'#10#10#10'  c'#10#10'j: 1';
     ExpectedJson: '{"k":"a\n\nb\n\n\nc\n","j":1}'),
    (Name: 'block-trailing-spaces';
     // e.g. two trailing spaces are a line break in Markdown
     Yaml: 'k: |'#10'  a  '#10'  b '#10'j: >-  '#10'  c '#10'  d  '#10'i: 1  ';
     ExpectedJson: '{"k":"a  \nb \n","j":"c  d  ","i":1}'),
    (Name: 'literal-leading-blank-line';
     Yaml: 'k: |'#10' '#10'  a'#10'j: 1';
     ExpectedJson: '{"k":"\na\n","j":1}'),
    (Name: 'literal-leading-hash';
     // inside a block scalar, a # line is some content and not a comment
     Yaml: 'run: |'#10'  #!/bin/sh'#10'  # first step'#10'  make'#10 +
           '# comment'#10'text: >-'#10'  # Title'#10#10'  body';
     ExpectedJson: '{"run":"#!/bin/sh\n# first step\nmake\n",' +
       '"text":"# Title\nbody"}'),
    (Name: 'literal-keep-chomp';
     Yaml: 'k: |+'#10'  a'#10#10#10'j: |+'#10#10'i: 1';
     ExpectedJson: '{"k":"a\n\n\n","j":"\n","i":1}'),
    (Name: 'block-spaces-only-line';
     // spaces after the block indentation are some content
     Yaml: 'k: |'#10'  a'#10'    '#10'  b'#10' '#10 +
           'j: >'#10'  c'#10'   '#10'  d';
     ExpectedJson: '{"k":"a\n  \nb\n","j":"c\n \nd\n"}'),
    (Name: 'folded-more-indented';
     Yaml: 'k: >'#10'  usage:'#10'    get'#10'    set'#10'  see'#10'  below';
     ExpectedJson: '{"k":"usage:\n  get\n  set\nsee below\n"}'),
    (Name: 'folded-specification';
     // YAML 1.2 examples 8.10 to 8.12
     Yaml: 'k: >'#10#10' folded'#10' line'#10#10' next'#10' line'#10 +
           '   * bullet'#10#10'   * list'#10'   * lines'#10#10 +
           ' last'#10' line'#10#10'# Comment';
     ExpectedJson: '{"k":"\nfolded line\nnext line\n  * bullet\n\n' +
       '  * list\n  * lines\n\nlast line\n"}'),
    (Name: 'empty-block';
     Yaml: 'a: | # void'#10'b: >-'#10'c:'#10'  - |'#10'  - 1';
     ExpectedJson: '{"a":"","b":"","c":["",1]}'),
    (Name: 'empty-block-at-end';
     Yaml: 'a: 1'#10'b: |';
     ExpectedJson: '{"a":1,"b":""}'),
    (Name: 'nested-compact-seq-of-seq';
     // YAML 1.2 compact nested block-seq: "- - X" on one physical line
     // starts a new inner seq at (outer Indent + 2); following lines at
     // that depth continue the inner seq. Discovered via GitHub REST spec
     // line 223996 (sort_by: [[123, asc], [456, desc]]).
     Yaml: 'k:'#10'- - 1'#10'  - 2'#10'- - 3'#10'  - 4';
     ExpectedJson: '{"k":[[1,2],[3,4]]}'),
    (Name: 'flow-quoted-double-seq';
     // regression: SkipQuoted() already advances past the ending quote
     Yaml: 'k: ["a", "b"]';
     ExpectedJson: '{"k":["a","b"]}'),
    (Name: 'flow-quoted-map-value';
     Yaml: '{k: "a", j: 1}';
     ExpectedJson: '{"k":"a","j":1}'),
    (Name: 'flow-quoted-embedded-comma';
     // commas within quotes must not split a flow value
     Yaml: 'k: [''a,b'', "c,d"]';
     ExpectedJson: '{"k":["a,b","c,d"]}'),
    (Name: 'flow-quoted-nested-map';
     Yaml: 'k: ["a", {j: "b"}, ''c'']';
     ExpectedJson: '{"k":["a",{"j":"b"},"c"]}'),
    (Name: 'flow-plain-mid-scalar-quotes';
     // quotes inside a plain scalar are literal characters
     Yaml: 'k: [it''s, x"y]';
     ExpectedJson: '{"k":["it''s","x\"y"]}')
  );

  ERRORS: array[0..22] of TYamlGoldenCase = (
    (Name: 'quoted-double-json-injection';
     Yaml: 'user: "x","admin":true,"y":"z"';
     ExpectedJson: ''),
    (Name: 'quoted-single-json-injection';
     Yaml: 'user: ''x'',"admin":true';
     ExpectedJson: ''),
    (Name: 'anchor';
     Yaml: 'a: &ref 1'#10'b: *ref';
     ExpectedJson: ''),
    (Name: 'alias-only';
     Yaml: 'a: *missing';
     ExpectedJson: ''),
    (Name: 'explicit-tag';
     Yaml: 'a: !!str 1';
     ExpectedJson: ''),
    (Name: 'multi-doc-separator';
     Yaml: '---'#10'a: 1'#10'---'#10'b: 2';
     ExpectedJson: ''),
    (Name: 'bad-indent';
     Yaml: 'a:'#10'  b: 1'#10' c: 2';
     ExpectedJson: ''),
    (Name: 'tab-indent';
     Yaml: 'a:'#10#9'b: 1';
     ExpectedJson: ''),
    (Name: 'yaml-directive';
     Yaml: '%YAML 1.2'#10'a: 1';
     ExpectedJson: ''),
    (Name: 'tag-directive';
     Yaml: '%TAG ! tag:example.com,2024:'#10'a: 1';
     ExpectedJson: ''),
    (Name: 'explicit-indent-zero';
     // YAML 1.2 §8.1.1.1 forbids 0 as an explicit indent indicator
     Yaml: 'k: |0'#10'  x';
     ExpectedJson: ''),
    (Name: 'block-scalar-unexpected-text';
     Yaml: 'python: >=3.8'#10'os: linux';
     ExpectedJson: ''),
    // Embedded #0 is forbidden anywhere in the YAML input buffer
    (Name: 'nul-float';
     Yaml: 'a: 1.2'#0'.3'#10'b: 2';
     ExpectedJson: ''),
    (Name: 'nul-boolean';
     Yaml: 'b: true'#0#10'i: 3';
     ExpectedJson: ''),
    (Name: 'nul-exponent';
     Yaml: 'c: 1e3'#0#10'admin: false';
     ExpectedJson: ''),
    (Name: 'nul-after-newline';
     // regression: old FillLines() stopped at lineStart^ = #0
     Yaml: 'a: 1'#10#0'admin: true';
     ExpectedJson: ''),
    (Name: 'nul-trailing-byte';
     // #0 is within length(Yaml), not the implicit terminator
     Yaml: 'a: 1'#0;
     ExpectedJson: ''),
    (Name: 'nul-inside-quoted-scalar';
     Yaml: 'a: "ab'#0'cd"';
     ExpectedJson: ''),
    (Name: 'nul-inside-literal-block';
     Yaml: 'k: |'#10'  ab'#0'cd';
     ExpectedJson: ''),
    (Name: 'nul-after-crlf';
     Yaml: 'a: 1'#13#10#0'b: 2';
     ExpectedJson: ''),
     // Quoted flow scalars must have a valid separator afterwards
    (Name: 'flow-quoted-missing-comma';
     Yaml: 'k: ["a" "b"]';
     ExpectedJson: ''),
    (Name: 'flow-map-quoted-missing-comma';
     Yaml: '{k: "a" j: 1}';
     ExpectedJson: ''),
    (Name: 'flow-quoted-trailing-text';
     Yaml: 'k: ["a"junk, "b"]';
     ExpectedJson: '')
  );

procedure TTestCoreProcess.RunGolden(const Name, Yaml, ExpectedJson: RawUtf8);
var
  doc: TDocVariantData;
  actual: RawUtf8;
begin
  YamlToVariant(Yaml, doc);
  actual := doc.ToJson;
  CheckEqual(actual, ExpectedJson, FormatUtf8('golden "%"', [Name]));
end;

procedure TTestCoreProcess.RunYaml(const Yaml: array of const);
var
  doc: TDocVariantData;
  tmp: RawUtf8;
begin
  Check(VarRecToUtf8IsString(Yaml[0], tmp));
  YamlToVariant(tmp, doc);
end;

procedure TTestCoreProcess.RunFile(const Yaml: array of const);
var
  doc: TDocVariantData;
  tmp: RawUtf8;
  fn: TFileName;
begin
  Check(VarRecToUtf8IsString(Yaml[0], tmp));
  Utf8ToFileName(tmp, fn);
  Check(TryYamlFileToVariant(fn, doc));
end;

procedure TTestCoreProcess.YamlExpectRaise(const Name, Yaml: RawUtf8);
begin
  CheckRaised(RunYaml, [Yaml], EYamlException, Name);
end;

procedure TTestCoreProcess.YamlParseGoldenReferences;
var
  i: PtrInt;
begin
  for i := low(GOLDEN) to high(GOLDEN) do
    RunGolden(GOLDEN[i].Name, GOLDEN[i].Yaml, GOLDEN[i].ExpectedJson);
end;

procedure TTestCoreProcess.YamlRoundtrip;

  procedure PlainScalars;
  const
    // plain scalars as YAML, and their expected JSON
    PLAIN: array[0..8, boolean] of RawUtf8 = (
      ('a: True'#10'b: FALSE'#10'c: [TRUE, False, Trueman, Falsely]',
       '{"a":true,"b":false,"c":[true,false,"Trueman","Falsely"]}'),
      ('What''s new: 3 # it''s new'#10'19" rack: don''t # "do"',
       '{"What''s new":3,"19\" rack":"don''t"}'),
      ('- user''s name: it''s me'#10'- "a: b" : ''c # d'' # e',
       '[{"user''s name":"it''s me"},{"a: b":"c # d"}]'),
      ('- say "hello: world"', '[{"say \"hello":"world\""}]'),
      ('--- # comment'#10'a: ...'#10'b:'#10'  - ---'#10'  - ...',
       '{"a":"...","b":["---","..."]}'),
      // the text may start below its key
      ('a:'#10'  one'#10'  two'#10'b: 1', '{"a":"one two","b":1}'),
      ('a:'#10'  "one'#10'  two'#10'  three"'#10'b: 1',
       '{"a":"one two three","b":1}'),
      ('- a:'#10'    one, isn''t'#10'    it?'#10'-'#10'  two'#10'  three',
       '[{"a":"one, isn''t it?"},"two three"]'),
      ('one'#10'two', '"one two"'));
    // texts which should be read back as such
    TEXT: array[0..8] of RawUtf8 = (
      'True', 'FALSE', 'C:', '^docs:', '...', '---', 'What''s up?', '19" rack',
      'it''s # not');
  var
    i: PtrInt;
    doc: TDocVariantData;
    json, yaml: RawUtf8;
  begin
    for i := 0 to high(PLAIN) do
    begin
      CheckUtf8(TryYamlToJson(PLAIN[i, false], json), PLAIN[i, false]);
      CheckEqual(json, PLAIN[i, true], PLAIN[i, false]);
    end;
    YamlExpectRaise(' for a second document', 'a: 1'#10'--- # next'#10'b: 2');
    yaml := ' "a # b"  # c';
    YamlStripLineComment(yaml);
    CheckEqual(yaml, ' "a # b"');
    for i := 0 to high(TEXT) do
    begin
      doc.InitObject([
        TEXT[i], TEXT[i],
        'list',  _ArrFast([TEXT[i], i])], JSON_FAST);
      yaml := VariantToYaml(variant(doc));
      CheckUtf8(TryYamlToJson(yaml, json), yaml);
      CheckEqual(json, doc.ToJson, yaml);
      doc.Clear;
    end;
  end;

var
  i: PtrInt;
  doc1, doc2: TDocVariantData;
  yaml: RawUtf8;
begin
  doc1.Init;
  doc2.Init;
  for i := low(GOLDEN) to high(GOLDEN) do
  begin
    // first parse MUST succeed for every golden case; silently skipping would
    // let real regressions pass this test - that is the anti-pattern
    YamlToVariant(GOLDEN[i].Yaml, doc1);
    CheckUtf8(doc1.Kind <> dvUndefined,
      'roundtrip initial parse failed for %', [GOLDEN[i].Name]);
    yaml := VariantToYaml(variant(doc1));
    YamlToVariant(yaml, doc2);
    CheckUtf8(doc2.Kind <> dvUndefined,
      'roundtrip parse-2 failed for %', [GOLDEN[i].Name]);
    CheckEqual(doc2.ToJson, doc1.ToJson,
      FormatUtf8('roundtrip "%"', [GOLDEN[i].Name]));
    doc1.Clear;
    doc2.Clear;
  end;
  PlainScalars;
end;

procedure TTestCoreProcess.YamlErrorCases;
var
  i: PtrInt;
  json: RawUtf8;
begin
  for i := low(ERRORS) to high(ERRORS) do
  with ERRORS[i] do
  begin
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      YamlExpectRaise(Join([' for ', Name]), Yaml);
      if not IdemPChar(pointer(Name), 'NUL-') then
        continue;
      CheckNotEqual(StrLen(pointer(Yaml)), length(Yaml), Name);
      json := SmallUInt32Utf8[i];
      CheckUtf8(not TryYamlToJson(Yaml, json), // specific call to detect #0
        'YamlToJson should reject %', [Name]);
      CheckEqual(json, '');
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := false;
    end;
  end;
end;

procedure TTestCoreProcess.YamlFileApi;
var
  fn: TFileName;
  doc: TDocVariantData;
  yamlBom: RawUtf8;
begin
  fn := WorkDir + 'test.core.yaml.tmp.yaml';
  Check(FileFromString('a: 1'#10'b: 2'#10, fn));
  try
    Check(TryYamlFileToVariant(fn, doc), 'TryYamlFileToVariant ');
    CheckEqual(doc.ToJson, '{"a":1,"b":2}', 'file api');
  finally
    DeleteFile(fn);
  end;
  // file-not-found must raise EYamlException (patch P10)
  CheckRaised(RunFile, [WorkDir + 'does.not.exist.yaml'], EYamlException,
    'file-not-found must raise EYamlException');
  // BOM must be stripped from file content
  Join([BOM_UTF8_CHARS, 'a: 1'#10#10], yamlBom);
  Check(PCardinal(yamlBom)^ and $ffffff = BOM_UTF8, 'bom');
  Check(FileFromString(yamlBom, fn));
  try
    doc.Clear;
    Check(TryYamlFileToVariant(fn, doc), 'TryYamlFileToVariant bom');
    CheckEqual(doc.ToJson, '{"a":1}', 'file api bom');
  finally
    DeleteFile(fn);
  end;
end;

procedure TTestCoreProcess.YamlRecursionDepth;
var
  i: PtrInt;
  yaml, indent: RawUtf8;
  saved: integer;
  doc: TDocVariantData;
begin
  saved := YamlMaxDepth;
  try
    // build a nested block-map of depth 20: "a:\n  a:\n    a: ... a: 1"
    for i := 0 to 18 do
    begin
      Append(yaml, indent, 'a:'#10);
      Append(indent, ' ');
    end;
    Append(yaml, indent, 'a: 1'#10);
    // deep input beyond the cap must raise EYamlException (not EStackOverflow)
    YamlMaxDepth := 8;
    YamlExpectRaise(' depth 20 must raise EYamlException when YamlMaxDepth=8', yaml);
    // same input parses cleanly when the cap is high enough
    YamlMaxDepth := 100;
    YamlToVariant(yaml, doc);
    Check(doc.Count <> 0,  'depth 20 must parse when YamlMaxDepth=100');
    // Compact one-line nested sequences must use the same depth limit.
    yaml := '';
    for i := 1 to 100 do
      Append(yaml, '- ');
    Append(yaml, 'x');
    YamlMaxDepth := 8;
    YamlExpectRaise('compact nested sequence must respect YamlMaxDepth', yaml);
  finally
    YamlMaxDepth := saved;
  end;
end;

procedure TTestCoreProcess.YamlOpenapiEquivalence;
const
  // a compact OpenAPI 3.0 slice exercising: nested maps, arrays, $ref,
  // numeric-looking keys (the "200" response code) and boolean properties
  OPENAPI_YAML: RawUtf8 =
    'openapi: 3.0.0'#10 +
    'info:'#10 +
    '  title: Petstore'#10 +
    '  version: 1.0.0'#10 +
    'paths:'#10 +
    '  /pets:'#10 +
    '    get:'#10 +
    '      operationId: listPets'#10 +
    '      parameters:'#10 +
    '        - name: limit'#10 +
    '          in: query'#10 +
    '          required: false'#10 +
    '          schema:'#10 +
    '            type: integer'#10 +
    '      responses:'#10 +
    '        "200":'#10 +
    '          description: OK'#10 +
    '          content:'#10 +
    '            application/json:'#10 +
    '              schema:'#10 +
    '                $ref: "#/components/schemas/Pet"'#10 +
    'components:'#10 +
    '  schemas:'#10 +
    '    Pet:'#10 +
    '      type: object'#10 +
    '      required:'#10 +
    '        - id'#10 +
    '        - name'#10 +
    '      properties:'#10 +
    '        id:'#10 +
    '          type: integer'#10 +
    '        name:'#10 +
    '          type: string'#10;
  OPENAPI_JSON: RawUtf8 =
    '{"openapi":"3.0.0",' +
    '"info":{"title":"Petstore","version":"1.0.0"},' +
    '"paths":{"/pets":{"get":{"operationId":"listPets",' +
    '"parameters":[{"name":"limit","in":"query","required":false,' +
    '"schema":{"type":"integer"}}],' +
    '"responses":{"200":{"description":"OK",' +
    '"content":{"application/json":{"schema":{' +
    '"$ref":"#/components/schemas/Pet"}}}}}}}},' +
    '"components":{"schemas":{"Pet":{"type":"object",' +
    '"required":["id","name"],' +
    '"properties":{"id":{"type":"integer"},"name":{"type":"string"}}}}}}';
const
  // must match YamlToVariant's default so the two sides are compared apples-
  // to-apples; otherwise dvoAllowDoubleValue and friends could produce
  // divergent ToJson output
  OPENAPI_OPT: TDocVariantOptions =
    [dvoReturnNullForUnknownProperty, dvoValueCopiedByReference,
     dvoInternNames, dvoAllowDoubleValue];
var
  fromYaml, fromJson: TDocVariantData;
begin
  YamlToVariant(OPENAPI_YAML, fromYaml, OPENAPI_OPT);
  Check(fromYaml.Count <> 0, 'YamlToVariant');
  Check(fromJson.InitJson(OPENAPI_JSON, OPENAPI_OPT), 'InitJson');
  CheckEqual(fromYaml.ToJson, fromJson.ToJson,
    'OpenAPI-shaped YAML must match JSON equivalent');
end;

procedure TTestCoreProcess._TOML;
begin
  TomlGolden;
  TomlTypes;
  TomlErrors;
  TomlWriter;
  TomlSettings;
  TomlConformance;
end;

type
  TTomlGoldenCase = record
    Name: RawUtf8;
    Toml: RawUtf8;
    ExpectedJson: RawUtf8;
  end;

  TTomlErrorCase = record
    Toml: RawUtf8;
    Error: RawUtf8;
    Line: integer;
  end;

const
  // the error texts expected in 'TOML error at line %: %' messages
  TE_UTF8    = 'invalid UTF-8 or #0 in input';
  TE_CHAR    = 'unexpected control character';
  TE_KEY     = 'invalid key';
  TE_VOIDKEY = 'void "" key is not supported';
  TE_EQUAL   = 'key expects "="';
  TE_DUPKEY  = 'duplicate key';
  TE_DUPTAB  = 'table is already defined';
  TE_TABLE   = 'table header expects "]"';
  TE_VALUE   = 'invalid value';
  TE_STRING  = 'invalid or unfinished string';
  TE_ESCAPE  = 'invalid string escape';
  TE_NUMBER  = 'invalid number';
  TE_INT64   = 'integer does not fit in 64-bit';
  TE_ARRAY   = 'array expects "," or "]"';
  TE_INLINE  = 'inline table expects "," or "}"';
  TE_EOL     = 'unexpected text before end of line';
  TE_NESTING = 'too much nesting';

  // TOML documents, and the JSON of their expected TDocVariant
  TOML_GOLDEN: array[0..21] of TTomlGoldenCase = (
    (Name: 'empty';
     Toml: '';
     ExpectedJson: '{}'),
    (Name: 'comments';
     Toml: '# only a comment'#10#10'   # and another'#9'one';
     ExpectedJson: '{}'),
    (Name: 'scalars';
     Toml: 'title = "TOML"'#10'n = 42'#10'neg = -17'#10'pos = +5'#10 +
           'ok = true'#10'no = false'#10;
     ExpectedJson: '{"title":"TOML","n":42,"neg":-17,"pos":5,"ok":true,' +
       '"no":false}'),
    (Name: 'integers';
     Toml: 'hex = 0xDEADbeef'#10'oct = 0o755'#10'bin = 0b1101'#10 +
           'sep = 1_000_000'#10'zero = -0'#10'max = 9223372036854775807'#10 +
           'min = -9223372036854775808'#10'hmax = 0x7fff_ffff_ffff_ffff';
     ExpectedJson: '{"hex":3735928559,"oct":493,"bin":13,"sep":1000000,' +
       '"zero":0,"max":9223372036854775807,"min":-9223372036854775808,' +
       '"hmax":9223372036854775807}'),
    (Name: 'floats';
     Toml: 'pi = 3.14159'#10'neg = -0.01'#10'one = 1.0'#10'money = 12.5'#10 +
           'sep = 224_617.445_991_228'#10'exp = 1e3'#10'small = 6.25E-2';
     ExpectedJson: '{"pi":3.14159,"neg":-0.01,"one":1,"money":12.5,' +
       '"sep":224617.445991228,"exp":1000,"small":0.0625}'),
    (Name: 'special-floats';
     Toml: 'a = inf'#10'b = -inf'#10'c = nan'#10'd = +inf'#10'e = -nan';
     ExpectedJson: '{"a":"Infinity","b":"-Infinity","c":"NaN",' +
       '"d":"Infinity","e":"NaN"}'),
    (Name: 'strings';
     Toml: 'a = "tab\there"'#10'b = ''C:\Users\x'''#10'c = "q\"q\\"'#10 +
           'd = "\u0041\x42\U00000043"'#10'e = ""'#10'f = ''''';
     ExpectedJson: '{"a":"tab\there","b":"C:\\Users\\x","c":"q\"q\\",' +
       '"d":"ABC","e":"","f":""}'),
    (Name: 'multiline-strings';
     Toml: 'a = """'#10'Roses are red'#10'Violets are blue"""'#10 +
           'b = """\'#10'  The quick \   '#10#10'  brown fox."""'#10 +
           'c = '''''''#10'no \escape'#10'here'''''''#10 +
           'd = """two ""quotes"" in"""'#10'e = """"quoted""""'#10 +
           'f = ''''''''it''s'''''''''#10'g = """'#13#10'cr'#13#10'lf"""';
     ExpectedJson: '{"a":"Roses are red\nViolets are blue",' +
       '"b":"The quick brown fox.","c":"no \\escape\nhere",' +
       '"d":"two \"\"quotes\"\" in","e":"\"quoted\"","f":"''it''s''",' +
       '"g":"cr\r\nlf"}'),
    (Name: 'datetimes';
     Toml: 'odt = 1979-05-27T07:32:00Z'#10 +
           'off = 1979-05-27 07:32:00.5-07:00'#10'ldt = 1979-05-27t07:32'#10 +
           'ld = 1979-05-27'#10'lt = 07:32:00.999'#10'ns = 07:32'#10 +
           'leap = 2024-02-29 # then a comment';
     ExpectedJson: '{"odt":"1979-05-27T07:32:00Z",' +
       '"off":"1979-05-27 07:32:00.5-07:00","ldt":"1979-05-27t07:32",' +
       '"ld":"1979-05-27","lt":"07:32:00.999","ns":"07:32",' +
       '"leap":"2024-02-29"}'),
    (Name: 'arrays';
     Toml: 'a = [1, 2, 3]'#10'b = ["x", ''y'']'#10'c = [[1, 2], ["a"]]'#10 +
           'd = ['#10'  1, # one'#10'  2,'#10']'#10'e = []'#10 +
           'f = [1, "mixed", 2.5, 1979-05-27]';
     ExpectedJson: '{"a":[1,2,3],"b":["x","y"],"c":[[1,2],["a"]],' +
       '"d":[1,2],"e":[],"f":[1,"mixed",2.5,"1979-05-27"]}'),
    (Name: 'inline-tables';
     Toml: 'p = { x = 1, y = 2 }'#10'q = { a.b = 1, a.c = 2 }'#10'r = {}'#10 +
           's = {'#10'  k = "v", # comment'#10'  n = [ { z = 1 }, {} ],'#10'}';
     ExpectedJson: '{"p":{"x":1,"y":2},"q":{"a":{"b":1,"c":2}},"r":{},' +
       '"s":{"k":"v","n":[{"z":1},{}]}}'),
    (Name: 'tables';
     Toml: '[server]'#10'host = "a"'#10#10'[server.tls]'#10'on = true'#10 +
           '[client]';
     ExpectedJson: '{"server":{"host":"a","tls":{"on":true}},"client":{}}'),
    (Name: 'dotted-keys';
     Toml: 'a.b.c = 1'#10'a.b.d = 2'#10'a.e = 3'#10'"q.k" . ''x y'' = 4'#10 +
           '1234 = "n"'#10'-_ = 5'#10'"\u0041" = 6';
     ExpectedJson: '{"a":{"b":{"c":1,"d":2},"e":3},"q.k":{"x y":4},' +
       '"1234":"n","-_":5,"A":6}'),
    (Name: 'super-table-after';
     Toml: '[a.b.c]'#10'x = 1'#10'[a]'#10'y = 2'#10'[a.b]'#10'z = 3';
     ExpectedJson: '{"a":{"b":{"c":{"x":1},"z":3},"y":2}}'),
    (Name: 'dotted-then-sub-table';
     Toml: '[fruit]'#10'apple.color = "red"'#10'apple.taste.sweet = true'#10 +
           '[fruit.apple.texture]'#10'smooth = true';
     ExpectedJson: '{"fruit":{"apple":{"color":"red","taste":{"sweet":true},' +
       '"texture":{"smooth":true}}}}'),
    (Name: 'implicit-then-dotted';
     Toml: '[a.b.c]'#10'[a]'#10'b.d = 1';
     ExpectedJson: '{"a":{"b":{"c":{},"d":1}}}'),
    (Name: 'array-of-tables';
     Toml: '[[fruit]]'#10'name = "apple"'#10'[fruit.physical]'#10 +
           'color = "red"'#10'[[fruit.variety]]'#10'name = "red delicious"'#10 +
           '[[fruit.variety]]'#10'name = "granny smith"'#10'[[fruit]]'#10 +
           'name = "banana"'#10'[[fruit.variety]]'#10'name = "plantain"';
     ExpectedJson: '{"fruit":[{"name":"apple","physical":{"color":"red"},' +
       '"variety":[{"name":"red delicious"},{"name":"granny smith"}]},' +
       '{"name":"banana","variety":[{"name":"plantain"}]}]}'),
    (Name: 'void-array-of-tables';
     Toml: '[[a]]'#10'[[a]]'#10'[[a.b]]'#10'[a.b.c]';
     ExpectedJson: '{"a":[{},{"b":[{"c":{}}]}]}'),
    (Name: 'crlf-and-spaces';
     Toml: '  [ a . "b" ]  # c'#13#10#9'k   =   1   # c'#13#10#13#10'j=2';
     ExpectedJson: '{"a":{"b":{"k":1,"j":2}}}'),
    (Name: 'case-sensitive-keys';
     Toml: 'a = 1'#10'A = 2'#10'[t]'#10'[T]';
     ExpectedJson: '{"a":1,"A":2,"t":{},"T":{}}'),
    (Name: 'values-as-keys';
     Toml: 'true = 1'#10'inf = 2'#10'1979-05-27 = 3'#10'[false]'#10'nan = 4';
     ExpectedJson: '{"true":1,"inf":2,"1979-05-27":3,"false":{"nan":4}}'),
    // for simplicity, a date/time is not checked
    (Name: 'not-validated';
     Toml: 'd = 2024-02-30'#10't = 24:60';
     ExpectedJson: '{"d":"2024-02-30","t":"24:60"}'));

  // invalid TOML documents, with their expected error and its line number
  TOML_ERRORS: array[0..69] of TTomlErrorCase = (
    (Toml: 'a = 1'#10'a = 2';                Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = 1'#10'a.b = 2';              Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = 1'#10'[a]';                  Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = 1'#10'[a.b]';                Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = {b = 1, b = 2}';             Error: TE_DUPKEY;  Line: 1),
    (Toml: 'a = {b = 1, b.c = 2}';           Error: TE_DUPKEY;  Line: 1),
    // an inline table or a static array can't be extended
    (Toml: 'a = {}'#10'[a]';                 Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = {b = 1}'#10'[a.c]';          Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = {b = 1}'#10'a.c = 2';        Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = {b.c = 1}'#10'a.b.d = 2';    Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = {b = {c = 1}, b.d = 2}';     Error: TE_DUPKEY;  Line: 1),
    (Toml: 'a = [1]'#10'[a.b]';              Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = []'#10'[[a]]';               Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = [{}]'#10'[[a]]';             Error: TE_DUPKEY;  Line: 2),
    (Toml: 'a = [{}]'#10'[a.b]';             Error: TE_DUPKEY;  Line: 2),
    // a table is defined once, by its [header] or by dotted keys
    (Toml: '[a]'#10'[a]';                    Error: TE_DUPTAB;  Line: 2),
    (Toml: '[a]'#10'x = 1'#10'[b]'#10'[a]';  Error: TE_DUPTAB;  Line: 4),
    (Toml: '[a.b]'#10'[a]'#10'[a.b]';        Error: TE_DUPTAB;  Line: 3),
    (Toml: 'a.b = 1'#10'[a]';                Error: TE_DUPTAB;  Line: 2),
    (Toml: '[a]'#10'b.c = 1'#10'[a.b]';      Error: TE_DUPTAB;  Line: 3),
    (Toml: '[a.b]'#10'[a]'#10'b.c = 1';      Error: TE_DUPTAB;  Line: 3),
    (Toml: '[a.b.c]'#10'[a]'#10'b.d = 1'#10'[a.b]'; Error: TE_DUPTAB; Line: 4),
    (Toml: '[[a]]'#10'[a]';                  Error: TE_DUPTAB;  Line: 2),
    (Toml: '[a]'#10'[[a]]';                  Error: TE_DUPTAB;  Line: 2),
    (Toml: '[[a.b]]'#10'[a]'#10'b.c = 1';    Error: TE_DUPTAB;  Line: 3),
    (Toml: 'a = ';                           Error: TE_VALUE;   Line: 1),
    (Toml: 'a = x';                          Error: TE_VALUE;   Line: 1),
    (Toml: 'a = True';                       Error: TE_VALUE;   Line: 1),
    (Toml: 'a = tru';                        Error: TE_VALUE;   Line: 1),
    (Toml: 'a = +';                          Error: TE_VALUE;   Line: 1),
    (Toml: 'a = Inf';                        Error: TE_VALUE;   Line: 1),
    (Toml: 'a = [1,,2]';                     Error: TE_VALUE;   Line: 1),
    (Toml: 'a = 01';                         Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 1__0';                       Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 1_';                         Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 1.';                         Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 1.e2';                       Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 1e';                         Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 0x';                         Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 0b_1';                       Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 0o8';                        Error: TE_NUMBER;  Line: 1),
    (Toml: 'a = 9223372036854775808';        Error: TE_INT64;   Line: 1),
    (Toml: 'a = -9223372036854775809';       Error: TE_INT64;   Line: 1),
    (Toml: 'a = 0x8000000000000000';         Error: TE_INT64;   Line: 1),
    (Toml: 'a = 0o1000000000000000000000';   Error: TE_INT64;   Line: 1),
    (Toml: 'a = "x';                         Error: TE_STRING;  Line: 1),
    (Toml: 'a = "x'#10'"';                   Error: TE_STRING;  Line: 1),
    (Toml: 'a = ''x';                        Error: TE_STRING;  Line: 1),
    (Toml: 'a = """x""';                     Error: TE_STRING;  Line: 1),
    (Toml: 'a = """x"""""""';                Error: TE_STRING;  Line: 1),
    (Toml: 'a = "x'#127'"';                  Error: TE_STRING;  Line: 1),
    (Toml: 'a = """'#10'x'#13'y"""';         Error: TE_STRING;  Line: 2),
    (Toml: 'a = "\q"';                       Error: TE_ESCAPE;  Line: 1),
    (Toml: 'a = "\x4"';                      Error: TE_ESCAPE;  Line: 1),
    (Toml: 'a = "\uD800"';                   Error: TE_ESCAPE;  Line: 1),
    (Toml: 'a = "\U00110000"';               Error: TE_ESCAPE;  Line: 1),
    (Toml: 'a = "x \'#10'y"';                Error: TE_ESCAPE;  Line: 1),
    (Toml: 'a = """x \ y"""';                Error: TE_ESCAPE;  Line: 1),
    (Toml: 'a = [1 2]';                      Error: TE_ARRAY;   Line: 1),
    (Toml: 'a = [1'#10;                      Error: TE_ARRAY;   Line: 2),
    (Toml: 'a = {b = 1';                     Error: TE_INLINE;  Line: 1),
    (Toml: 'a = {b = 1 c = 2}';              Error: TE_INLINE;  Line: 1),
    (Toml: 'a = 1 b = 2';                    Error: TE_EOL;     Line: 1),
    (Toml: 'a = "x"y';                       Error: TE_EOL;     Line: 1),
    (Toml: 'a = 1'#13'b = 2';                Error: TE_EOL;     Line: 1),
    (Toml: 'a = +0x1';                       Error: TE_EOL;     Line: 1),
    (Toml: 'a = 1979-05-27 x';               Error: TE_EOL;     Line: 1),
    (Toml: 'x = 1'#10'[a]]';                 Error: TE_EOL;     Line: 2),
    (Toml: 'a = 1 # x'#127;                  Error: TE_CHAR;    Line: 1),
    (Toml: 'a = [1, # x'#13']';              Error: TE_CHAR;    Line: 1));

  // each key or header is checked on its own, for its error and line number
  TOML_KEY_ERRORS: array[0..13] of TTomlErrorCase = (
    (Toml: '= 1';                            Error: TE_KEY;     Line: 1),
    (Toml: 'a..b = 1';                       Error: TE_KEY;     Line: 1),
    (Toml: 'a. = 1';                         Error: TE_KEY;     Line: 1),
    (Toml: '"""k""" = 1';                    Error: TE_KEY;     Line: 1),
    (Toml: '[]';                             Error: TE_KEY;     Line: 1),
    (Toml: 'a = {,}';                        Error: TE_KEY;     Line: 1),
    (Toml: '"" = 1';                         Error: TE_VOIDKEY; Line: 1),
    (Toml: 'a.''''.b = 1';                   Error: TE_VOIDKEY; Line: 1),
    (Toml: '[a.""]';                         Error: TE_VOIDKEY; Line: 1),
    (Toml: 'a 1';                            Error: TE_EQUAL;   Line: 1),
    (Toml: 'a'#10'= 1';                      Error: TE_EQUAL;   Line: 1),
    (Toml: '[a';                             Error: TE_TABLE;   Line: 1),
    (Toml: '[[a]';                           Error: TE_TABLE;   Line: 1),
    (Toml: '[[a] ]';                         Error: TE_TABLE;   Line: 1));

// compare two TDocVariant with no regard to the order of their object names
function TomlSame(const A, B: variant): boolean;
var
  da, db: PDocVariantData;
  i, ndx: PtrInt;
begin
  result := false;
  if not _Safe(A, da) then
  begin
    result := not _Safe(B, db) and
              (VariantSaveJson(A) = VariantSaveJson(B));
    exit;
  end;
  if not _Safe(B, db) or
     (db^.Kind <> da^.Kind) or
     (db^.Count <> da^.Count) then
    exit;
  for i := 0 to da^.Count - 1 do
  begin
    ndx := i;
    if da^.IsObject then
      ndx := db^.GetValueIndex(pointer(da^.Names[i]), length(da^.Names[i]),
        {casesensitive=}true);
    if (ndx < 0) or
       not TomlSame(da^.Values[i], db^.Values[ndx]) then
      exit;
  end;
  result := true;
end;

procedure TTestCoreProcess.TomlGolden;
var
  i: PtrInt;
  doc, doc2: TDocVariantData;
  u, toml: RawUtf8;
begin
  for i := low(TOML_GOLDEN) to high(TOML_GOLDEN) do
    with TOML_GOLDEN[i] do
    begin
      CheckUtf8(TryTomlToVariant(Toml, doc), 'golden %', [Name]);
      CheckEqual(doc.ToJson, ExpectedJson, Name);
      CheckEqual(TomlToJson(Toml), ExpectedJson, Name);
      // our own TOML output should be parsed back as the same content, even
      // if the values of each object are written before its [tables]
      u := VariantToToml(variant(doc));
      TomlToVariant(u, doc2);
      CheckUtf8(TomlSame(variant(doc), variant(doc2)), 'same %', [Name]);
      CheckEqual(VariantToToml(variant(doc2)), u, Name);
      doc.Clear;
      doc2.Clear;
    end;
  Check(not TomlSame(_JsonFast('{"a":1,"b":[2]}'),
    _JsonFast('{"a":1,"b":[3]}')));
  Check(TomlSame(_JsonFast('{"a":1,"b":[2]}'), _JsonFast('{"b":[2],"a":1}')));
  // \x \u \U escapes are stored as UTF-8, and raw UTF-8 is kept as such
  TomlToVariant('a = "\u00E9\u20AC\U0001F600"', doc);
  u := doc.U['a'];
  CheckEqualHex(u, 'C3A9E282ACF09F9880');
  toml := VariantToToml(variant(doc));
  CheckEqualHex(toml, '61203D2022C3A9E282ACF09F9880220A');
  doc.Clear;
  TomlToVariant(toml, doc);
  u := doc.U['a'];
  CheckEqualHex(u, 'C3A9E282ACF09F9880');
  // \u0000 can't be stored, and is decoded as ? as our JSON parser does
  CheckEqual(TomlToJson('a = "x\x00y\u0000\U00000000"'), '{"a":"x?y??"}');
  CheckEqual(TomlToJson('"\u0000" = 1'), '{"?":1}');
  // a non-ASCII key needs quotes
  FastSetString(toml, 8);
  PInt64(toml)^ := $31203d2022a9c322; // "\xC3\xA9" = 1
  doc.Clear;
  TomlToVariant(toml, doc);
  CheckEqual(doc.Count, 1);
  CheckEqualHex(doc.Names[0], 'C3A9');
  CheckEqual(VariantToToml(variant(doc)), toml + #10);
  // any UTF-8 BOM is ignored
  FastSetString(toml, 8);
  PInt64(toml)^ := $31203d2061bfbbef; // BOM + a = 1
  CheckEqual(TomlToJson(toml), '{"a":1}');
  // JSON_TOML names are case-sensitive, so a and A are two keys
  doc.Clear;
  TomlToVariant('a = 1'#10'A = 2', doc);
  CheckEqual(doc.Count, 2);
  CheckEqual(doc.I['a'], 1);
  CheckEqual(doc.I['A'], 2);
  // the file extension
  Check(IsTomlFileName('settings.toml'));
  Check(IsTomlFileName('SETTINGS.TOML'));
  Check(not IsTomlFileName('settings.yaml'));
  Check(not IsTomlFileName('toml'));
end;

procedure TTestCoreProcess.TomlTypes;
var
  doc: TDocVariantData;

  function VT(ndx: integer): cardinal;
  begin
    result := TVarData(doc.Values[ndx]).VType;
  end;

begin
  // a TOML float should stay a float, and an integer an integer
  TomlToVariant('i = 1'#10'big = 4294967296'#10'f = 1.5'#10'z = 0.0'#10 +
    'nz = -0.0'#10'e = 1e2'#10'n = 1.5e1'#10'm = 15e-1'#10'd = 3.14159265'#10 +
    'b = true'#10's = "s"'#10'dt = 1979-05-27'#10'x = inf'#10'h = 0xff'#10 +
    'a = [1]'#10't = {}'#10'c = false'#10'p = +0e0'#10'q = 0x3b9ac9ff'#10 +
    'r = 0x3b9aca00', doc);
  if not CheckEqual(doc.Count, 20) then
    exit;
  Check(VT(0) = varInteger, 'i');
  Check(VT(1) = varInt64, 'big');
  Check(doc.Values[1] = 4294967296);
  Check(VT(2) = varCurrency, 'f');
  Check(VT(3) = varDouble, 'z');
  CheckEqual(TVarData(doc.Values[3]).VInt64, 0);
  Check(VT(4) = varDouble, 'nz');
  CheckEqual(TVarData(doc.Values[4]).VInt64, 0, '-0.0');
  Check(VT(5) = varDouble, 'e');
  CheckSame(TVarData(doc.Values[5]).VDouble, 100);
  Check(VT(6) = varDouble, 'n');
  CheckSame(TVarData(doc.Values[6]).VDouble, 15);
  Check(VT(7) = varCurrency, 'm');
  Check(TVarData(doc.Values[7]).VInt64 = 15000);
  Check(VT(8) = varDouble, 'd');
  CheckSame(TVarData(doc.Values[8]).VDouble, 3.14159265);
  Check(VT(9) = varBoolean, 'b');
  Check(boolean(doc.Values[9]));
  Check(VT(10) = varString, 's');
  Check(VT(11) = varString, 'dt');
  Check(VT(12) = varDouble, 'x');
  Check(VT(13) = varInteger, 'h');
  Check(doc.Values[13] = 255);
  Check(VT(14) = DocVariantVType, 'a');
  Check(_Safe(doc.Values[14])^.IsArray);
  Check(VT(15) = DocVariantVType, 't');
  Check(_Safe(doc.Values[15])^.IsObject);
  Check(VT(16) = varBoolean, 'c');
  Check(not boolean(doc.Values[16]));
  Check(VT(17) = varDouble, 'p');
  CheckEqual(TVarData(doc.Values[17]).VInt64, 0);
  Check(VT(18) = varInteger, 'q');
  Check(doc.Values[18] = 999999999);
  Check(VT(19) = varInt64, 'r');
  Check(doc.Values[19] = 1000000000);
  CheckEqual(VariantToToml(variant(doc)),
    'i = 1'#10'big = 4294967296'#10'f = 1.5'#10'z = 0.0'#10'nz = 0.0'#10 +
    'e = 100.0'#10'n = 15.0'#10'm = 1.5'#10'd = 3.14159265'#10'b = true'#10 +
    's = "s"'#10'dt = "1979-05-27"'#10'x = inf'#10'h = 255'#10'a = [1]'#10 +
    'c = false'#10'p = 0.0'#10'q = 999999999'#10'r = 1000000000'#10#10'[t]'#10);
  // without dvoAllowDoubleValue, a double is stored as text, as with JSON
  doc.Clear;
  TomlToVariant('d = 3.141_592_65'#10'f = +1.5'#10'e = 1e2'#10'x = -inf'#10 +
    'z = 0.0', doc, JSON_FAST);
  if not CheckEqual(doc.Count, 5) then
    exit;
  Check(VT(0) = varString, 'd');
  CheckEqual(doc.U['d'], '3.14159265');
  Check(VT(1) = varCurrency, 'f');
  Check(VT(2) = varString, 'e');
  CheckEqual(doc.U['e'], '1E2');
  Check(VT(3) = varDouble, 'x');
  Check(VT(4) = varString, 'z');
  CheckEqual(doc.U['z'], '0.0');
end;

procedure TTestCoreProcess.TomlExpectError(const Toml, Expected: RawUtf8;
  Line: integer);
var
  doc: TDocVariantData;
  msg, msg2: RawUtf8;
begin
  CheckUtf8(not TryTomlToVariant(Toml, doc, JSON_TOML, @msg), 'accepted %',
    [EscapeToShort(Toml)]);
  CheckEqual(msg, FormatUtf8('TOML error at line %: %', [Line, Expected]),
    EscapeToShort(Toml));
  Check(doc.Kind = dvUndefined);
  CheckEqual(doc.Count, 0);
  CheckEqual(TomlToJson(Toml), '');
  // TomlToVariant() raises an exception with the very same message
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    try
      TomlToVariant(Toml, doc);
    except
      on E: ETomlException do
        StringToUtf8(E.Message, msg2);
    end;
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
  CheckEqual(msg2, msg);
  Check(doc.Kind = dvUndefined);
end;

procedure TTestCoreProcess.TomlErrors;
var
  i: PtrInt;
  u: RawUtf8;
  doc: TDocVariantData;
begin
  for i := low(TOML_ERRORS) to high(TOML_ERRORS) do
    with TOML_ERRORS[i] do
      TomlExpectError(Toml, Error, Line);
  for i := low(TOML_KEY_ERRORS) to high(TOML_KEY_ERRORS) do
    with TOML_KEY_ERRORS[i] do
      TomlExpectError(Toml, Error, Line);
  // invalid UTF-8, #0 and UTF-16 surrogates are refused before any parsing
  u := 'a = "xyz"';
  Check(TryTomlToVariant(u, doc));
  u[6] := AnsiChar($ff);
  TomlExpectError(u, TE_UTF8, 1);
  u[6] := #0;
  TomlExpectError(u, TE_UTF8, 1);
  u[6] := AnsiChar($ed); // U+D800 as UTF-8
  u[7] := AnsiChar($a0);
  u[8] := AnsiChar($80);
  TomlExpectError(u, TE_UTF8, 1);
  u[6] := AnsiChar($ed); // U+D7FF is the last one before surrogates
  u[7] := AnsiChar($9f);
  u[8] := AnsiChar($bf);
  Check(TryTomlToVariant(u, doc));
  u := '# x' + #1;
  TomlExpectError(u, TE_CHAR, 1);
  // TOML_MAX_DEPTH arrays or inline tables can be nested, but not one more
  u := 'a = ' + RawUtf8OfChar('[', TOML_MAX_DEPTH) +
    RawUtf8OfChar(']', TOML_MAX_DEPTH);
  Check(TryTomlToVariant(u, doc));
  CheckEqual(length(doc.ToJson), TOML_MAX_DEPTH * 2 + 6);
  u := 'a = ' + RawUtf8OfChar('[', TOML_MAX_DEPTH + 1) +
    RawUtf8OfChar(']', TOML_MAX_DEPTH + 1);
  TomlExpectError(u, TE_NESTING, 1);
  u := '1';
  for i := 1 to TOML_MAX_DEPTH do
    u := '{a=' + u + '}';
  Check(TryTomlToVariant('a = ' + u, doc));
  TomlExpectError('a = [' + u + ']', TE_NESTING, 1);
  // TOML_MAX_DEPTH is for the whole document: the root table is at level 0,
  // and any table or array is one level deeper than its parent
  u := 'a';
  for i := 2 to TOML_MAX_DEPTH do
    u := u + '.a'; // TOML_MAX_DEPTH keys
  Check(TryTomlToVariant('[' + u + ']', doc), 'header');
  CheckEqual(length(doc.ToJson), TOML_MAX_DEPTH * 6 + 2);
  TomlExpectError('[' + u + '.a]'#10'b = 1', TE_NESTING, 1);
  Check(TryTomlToVariant(u + '.a = 1', doc), 'dotted');
  TomlExpectError(u + '.a.a = 1', TE_NESTING, 1);
  Check(TryTomlToVariant('[' + u + ']'#10'b = 1', doc));
  TomlExpectError('[' + u + ']'#10'b = []', TE_NESTING, 2);
  TomlExpectError('[' + u + ']'#10'b.c = 1', TE_NESTING, 2);
  Check(TryTomlToVariant('x = {' + u + ' = 1}', doc), 'inline');
  TomlExpectError('x = {' + u + '.a = 1}', TE_NESTING, 1);
  // an array of tables uses two levels: the array, then each of its tables
  delete(u, 1, 2); // TOML_MAX_DEPTH - 1 keys
  Check(TryTomlToVariant('[[' + u + ']]', doc), 'array of tables');
  TomlExpectError('[[a.' + u + ']]'#10'b = 1', TE_NESTING, 1);
  TomlExpectError('[[' + u + ']]'#10'b = {}', TE_NESTING, 2);
  Check(TryTomlToVariant('[[a]]'#10'[' + u + ']', doc));
  TomlExpectError('[[a]]'#10'[' + u + '.a]', TE_NESTING, 2);
  // a number of 251 chars is fine, a longer one is refused
  u := 'a = 0.' + RawUtf8OfChar('1', 249);
  Check(TryTomlToVariant(u, doc));
  CheckSame(doc.D['a'], 1 / 9);
  u := u + '1';
  TomlExpectError(u, TE_NUMBER, 1);
end;

procedure TTestCoreProcess.TomlWriter;
const
  REF_JSON = '{"title":"x","n":1,"f":1.5,"d":3.14159265,"b":true,"nul":null,' +
    '"arr":[1,2],"empty":[],"srv":{"host":"h","port":80,"tls":{"on":true},' +
    '"none":null},"pts":[{"x":1},{"x":2,"sub":{"k":"v"}}],' +
    '"mix":[1,{"a":1,"z":null,"b":[{"c":2}]},[2],{}],"odd key":"v","e":{},' +
    '"deep":{"er":{"k":1}},"last":"value"}';
  REF_TOML =
    'title = "x"'#10'n = 1'#10'f = 1.5'#10'd = 3.14159265'#10'b = true'#10 +
    'arr = [1, 2]'#10'empty = []'#10 +
    'mix = [1, { a = 1, b = [{ c = 2 }] }, [2], {}]'#10'"odd key" = "v"'#10 +
    'last = "value"'#10 +
    #10'[srv]'#10'host = "h"'#10'port = 80'#10 +
    #10'[srv.tls]'#10'on = true'#10 +
    #10'[[pts]]'#10'x = 1'#10 +
    #10'[[pts]]'#10'x = 2'#10 +
    #10'[pts.sub]'#10'k = "v"'#10 +
    #10'[e]'#10 +
    #10'[deep]'#10 +
    #10'[deep.er]'#10'k = 1'#10;
  // null members are lost, and each [table] is after the values of its parent
  REF_BACK = '{"title":"x","n":1,"f":1.5,"d":3.14159265,"b":true,' +
    '"arr":[1,2],"empty":[],"mix":[1,{"a":1,"b":[{"c":2}]},[2],{}],' +
    '"odd key":"v","last":"value",' +
    '"srv":{"host":"h","port":80,"tls":{"on":true}},' +
    '"pts":[{"x":1},{"x":2,"sub":{"k":"v"}}],"e":{},"deep":{"er":{"k":1}}}';
var
  doc: TDocVariantData;
  u, json: RawUtf8;
  d: double;
  s: single;
  c: currency;
  {$ifdef HASQWORD} q: QWord; {$endif}
  i: PtrInt;
  v: variant;

  procedure ExpectRaise(const Doc: variant; const Msg: RawUtf8);
  var
    m: RawUtf8;
  begin
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      try
        VariantToToml(Doc);
      except
        on E: ETomlException do
          StringToUtf8(E.Message, m);
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := false;
    end;
    CheckEqual(m, 'VariantToToml: ' + Msg);
  end;

begin
  CheckEqual(JsonToToml(REF_JSON), REF_TOML);
  CheckEqual(TomlToJson(REF_TOML), REF_BACK);
  CheckEqual(JsonToToml(REF_BACK), REF_TOML);
  CheckEqual(VariantToToml(_JsonFastFloat(REF_JSON)), REF_TOML);
  CheckEqual(JsonToToml('{}'), '');
  CheckEqual(JsonToToml('{"a":null}'), '');
  CheckEqual(JsonToToml('{"a":{}}'), '[a]'#10);
  CheckEqual(JsonToToml('{"a":{"b":null}}'), '[a]'#10);
  CheckEqual(JsonToToml('{"a":{"b":[1,2]}}'), '[a]'#10'b = [1, 2]'#10);
  CheckEqual(JsonToToml('{"a":'), '');
  // an array of objects only is an [[array of tables]], even void ones
  CheckEqual(JsonToToml('{"a":[{}]}'), '[[a]]'#10);
  CheckEqual(JsonToToml('{"a":[{"b":1},{}]}'),
    '[[a]]'#10'b = 1'#10#10'[[a]]'#10);
  CheckEqual(JsonToToml('{"a":[{"b":[{"c":1}]}],"d":1}'),
    'd = 1'#10#10'[[a]]'#10#10'[[a.b]]'#10'c = 1'#10);
  CheckEqual(JsonToToml('{"a":[{"b":1},2]}'), 'a = [{ b = 1 }, 2]'#10);
  CheckEqual(JsonToToml('{"a":{"b":[{"c":[{}]}]}}'),
    '[a]'#10#10'[[a.b]]'#10#10'[[a.b.c]]'#10);
  // what TOML can't store is an error, and not a silently altered document
  ExpectRaise(_JsonFast('[{"a":1}]'), 'TOML root should be an object');
  ExpectRaise(12, 'TOML root should be an object');
  ExpectRaise(v, 'TOML root should be an object');
  doc.Init(JSON_TOML); // neither an object nor an array yet
  ExpectRaise(variant(doc), 'TOML root should be an object');
  ExpectRaise(_JsonFast('{"a":[null]}'),
    'TOML has no null to store in an array');
  ExpectRaise(_JsonFast('{"a":1,"b":{"c":[{"d":[[1,null]]}]}}'),
    'TOML has no null to store in an array');
  // a [path] of TOML_MAX_DEPTH keys, but not one more
  json := '1';
  for i := 0 to TOML_MAX_DEPTH do
    json := '{"a":' + json + '}';
  doc.Clear;
  Check(doc.InitJson(json, JSON_TOML));
  u := VariantToToml(variant(doc));
  CheckEqual(TomlToJson(u), json);
  json := '{"a":' + json + '}';
  doc.Clear;
  Check(doc.InitJson(json, JSON_TOML));
  ExpectRaise(variant(doc), 'too much nesting');
  // TOML_MAX_DEPTH nested arrays or inline tables, but not one more
  u := '{"a":' + RawUtf8OfChar('[', TOML_MAX_DEPTH) +
    RawUtf8OfChar(']', TOML_MAX_DEPTH) + '}';
  doc.Clear;
  Check(doc.InitJson(u, JSON_TOML));
  u := VariantToToml(variant(doc));
  Check(TryTomlToVariant(u, doc));
  u := '{"a":' + RawUtf8OfChar('[', TOML_MAX_DEPTH + 1) +
    RawUtf8OfChar(']', TOML_MAX_DEPTH + 1) + '}';
  doc.Clear;
  Check(doc.InitJson(u, JSON_TOML));
  ExpectRaise(variant(doc), 'too much nesting');
  // an [[array of tables]] uses two levels, as TomlToVariant() expects
  json := '{"k":1}';
  for i := 1 to TOML_MAX_DEPTH shr 1 do
    json := '{"a":[' + json + ']}';
  json := '{"b":' + json + '}'; // {"k":1} is at level TOML_MAX_DEPTH
  doc.Clear;
  Check(doc.InitJson(json, JSON_TOML));
  u := VariantToToml(variant(doc));
  CheckEqual(TomlToJson(u), json);
  json := '{"c":' + json + '}';
  doc.Clear;
  Check(doc.InitJson(json, JSON_TOML));
  ExpectRaise(variant(doc), 'too much nesting');
  {$ifdef HASQWORD}
  // a TOML integer is a signed 64-bit value
  doc.Clear;
  doc.Init(JSON_TOML, dvObject);
  q := High(Int64);
  doc.AddValue('q', q);
  CheckEqual(TVarData(doc.Values[0]).VType, varWord64, 'VType');
  CheckEqual(VariantToToml(variant(doc)), 'q = 9223372036854775807'#10);
  inc(q);
  doc.AddValue('r', q);
  ExpectRaise(variant(doc), 'integer does not fit in signed 64-bit');
  {$endif HASQWORD}
  // a TOML float always has a fraction or an exponent
  doc.Clear;
  doc.Init(JSON_TOML, dvObject);
  d := 1;
  doc.AddValue('one', d);
  d := -2.5;
  doc.AddValue('neg', d);
  d := 1e100;
  doc.AddValue('huge', d);
  d := 0.001;
  doc.AddValue('tiny', d);
  d := NaN;
  doc.AddValue('nan', d);
  d := Infinity;
  doc.AddValue('inf', d);
  d := NegInfinity;
  doc.AddValue('ninf', d);
  s := 0.5;
  doc.AddValue('single', s);
  c := 3;
  doc.AddValue('cur', c);
  c := -0.0001;
  doc.AddValue('small', c);
  u := VariantToToml(variant(doc));
  CheckEqual(u, 'one = 1.0'#10'neg = -2.5'#10'huge = 1E100'#10 +
    'tiny = 0.001'#10'nan = nan'#10'inf = inf'#10'ninf = -inf'#10 +
    'single = 0.5'#10'cur = 3.0'#10'small = -0.0001'#10);
  doc.Clear;
  TomlToVariant(u, doc);
  CheckEqual(VariantToToml(variant(doc)), u);
  // strings and keys are escaped as TOML expects, with DEL not as JSON does
  doc.Clear;
  doc.Init(JSON_TOML, dvObject);
  doc.AddValue('s', RawUtf8ToVariant('a"b\c'#10#9#127#1#127));
  doc.AddValue('bare-Key_1', 1);
  doc.AddValue('a.b', 2);
  doc.AddValue('with space', 3);
  doc.AddValue('q"', 4);
  doc.AddValue(#127, 5);
  v := _ObjFast(['x.y', _ObjFast(['k', 6])]);
  doc.AddValue('t t', v);
  u := VariantToToml(variant(doc));
  CheckEqual(u, 's = "a\"b\\c\n\t\u007F\u0001\u007F"'#10'bare-Key_1 = 1'#10 +
    '"a.b" = 2'#10'"with space" = 3'#10'"q\"" = 4'#10'"\u007F" = 5'#10 +
    #10'["t t"]'#10#10'["t t"."x.y"]'#10'k = 6'#10);
  doc.Clear;
  TomlToVariant(u, doc);
  CheckEqual(VariantToToml(variant(doc)), u);
  CheckEqual(doc.U['s'], 'a"b\c'#10#9#127#1#127);
end;

type
  // real-world settings, with nested objects, sets and arrays of objects
  TTomlSettingsTest = class(TSynJsonFileSettings)
  protected
    fProxy: THttpProxyServerSettings;
    fLines: TRawUtf8DynArray;
  published
    property Proxy: THttpProxyServerSettings
      read fProxy;
    property Lines: TRawUtf8DynArray
      read fLines;
  end;

procedure TTestCoreProcess.TomlSettings;
var
  a, b: TTomlSettingsTest;
  fn: TFileName;
  toml: RawUtf8;
begin
  fn := WorkDir + 'test-settings.toml';
  DeleteFile(fn);
  a := TTomlSettingsTest.Create;
  b := TTomlSettingsTest.Create;
  try
    // the .toml extension alone selects TOML for a missing file
    Check(not a.LoadFromFile(fn));
    Check(fsoWriteToml in a.SettingsOptions);
    a.Proxy.Server.Port := '809';
    a.Proxy.Server.Options := [psoReusePort, psoDisableGzip];
    a.Proxy.AddProxy('http://ftp.debian.org', '/debian');
    a.Proxy.AddProxy('http://ftp.ubuntu.org', '/ubuntu');
    AddRawUtf8(a.fLines, 'one=1');
    Check(a.SaveIfNeeded);
    toml := RawUtf8FromFile(fn);
    Check(PosEx('[Proxy.Server.Log]', toml) > 0, 'nested table');
    Check(PosEx('[[Proxy.Url]]', toml) > 0, 'array of tables');
    Check(PosEx('Options = ["psoReusePort", "psoDisableGzip"]', toml) > 0,
      'set as an array of text, with no comment');
    Check(not a.SaveIfNeeded, 'unchanged');
    // read back from the file as the same settings, with no rewrite needed
    Check(b.LoadFromFile(fn));
    Check(fsoWriteToml in b.SettingsOptions);
    CheckEqual(b.Proxy.Server.Port, '809');
    Check(b.Proxy.Server.Options = a.Proxy.Server.Options);
    CheckEqual(length(b.Proxy.Url), 2);
    CheckEqual(RawUtf8ArrayToCsv(b.Lines), 'one=1');
    CheckEqual(ObjectToJson(b), ObjectToJson(a));
    Check(not b.SaveIfNeeded, 'loaded content is the saved content');
    b.Proxy.Server.Port := '810';
    Check(b.SaveIfNeeded);
    Check(PosEx('Port = "810"', RawUtf8FromFile(fn)) > 0);
  finally
    b.Free;
    a.Free;
    DeleteFile(fn);
  end;
  a := TTomlSettingsTest.Create;
  try
    Check(not a.LoadFromTomlText('[Proxy.Server'#10'Port = "811"'));
    Check(not (fsoWriteToml in a.SettingsOptions), 'invalid TOML');
    Check(a.LoadFromTomlText('[Proxy.Server]'#10'Port = "811"'));
    CheckEqual(a.Proxy.Server.Port, '811');
    Check(fsoWriteToml in a.SettingsOptions);
  finally
    a.Free;
  end;
end;

type
  TSettingsFileTest = class(TSynJsonFileSettings)
  protected
    fPort: integer;
    fName: RawUtf8;
    fRejectLoad: boolean;
    function AfterLoad(const aText: RawUtf8): boolean; override;
  published
    property Port: integer
      read fPort write fPort;
    property Name: RawUtf8
      read fName write fName;
  end;

  TIniRule = class(TSynPersistent)
  protected
    fName: RawUtf8;
    fInfo: RawUtf8;
  published
    property Name: RawUtf8
      read fName write fName;
    property Info: RawUtf8
      read fInfo write fInfo;
  end;
  TIniRuleObjArray = array of TIniRule;

  TIniRoute = class(TSynAutoCreateFields)
  protected
    fName: RawUtf8;
    fFirst: TIniRule;
    fRules: TIniRuleObjArray;
  published
    property Name: RawUtf8
      read fName write fName;
    property First: TIniRule
      read fFirst;
    property Rules: TIniRuleObjArray
      read fRules;
  end;
  TIniRouteObjArray = array of TIniRoute;

  TIniRulesTest = class(TSynJsonFileSettings)
  protected
    fRules: TIniRuleObjArray;
  published
    property Rules: TIniRuleObjArray
      read fRules;
  end;

  TIniRoutesTest = class(TIniRulesTest)
  protected
    fName: RawUtf8;
    fRoutes: TIniRouteObjArray;
    fDefault: TIniRoute;
  published
    property Name: RawUtf8
      read fName write fName;
    property Routes: TIniRouteObjArray
      read fRoutes;
    property Default: TIniRoute
      read fDefault;
  end;

function TSettingsFileTest.AfterLoad(const aText: RawUtf8): boolean;
begin
  if fRejectLoad then
    result := false
  else
    result := inherited AfterLoad(aText);
end;

procedure TTestCoreProcess.SettingsFiles;
const
  BADJSON = '{"Port":8080,"Name":"edited by hand}';
  GOODJSON = '{"Port":8080,"Name":"edited by hand"}';
  BADYAML = 'Port: 8080'#10'Name: [edited by hand';
  GOODYAML = 'Port: 8080'#10'Name: edited by hand'#10;

  procedure CheckFile(const Ext: TFileName; const Invalid, Valid: RawUtf8);
  var
    a: TSettingsFileTest;
    fn: TFileName;
    bom: RawUtf8;

    procedure RejectLoad;
    var
      bak: boolean;
    begin
      bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        Check(not a.LoadFromFile(fn));
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
      end;
    end;

  begin
    fn := TemporaryFileName(WorkDir, 'test-settings-load', Ext);
    a := TSettingsFileTest.Create;
    try
      a.Port := 80;
      if Ext = 'ini' then
      begin
        Check(FileFromString('[Other]'#10'Name=keep', fn));
        RejectLoad; // no [Main] yet
        Check(a.SaveIfNeeded, 'add missing INI section');
        CheckEqual(FindIniEntry(RawUtf8FromFile(fn), 'Other', 'Name'), 'keep');
        Check(a.LoadFromFile(fn));
        CheckEqual(a.Port, 80);
        Check(FileFromString('[Other]'#10'Name=keep'#10'[Main'#10'Port=81', fn));
        RejectLoad;
        Check(not a.SaveIfNeeded, 'malformed INI header');
        CheckEqual(StringFromFile(fn), '[Other]'#10'Name=keep'#10'[Main'#10'Port=81');
        Check(FileFromString('[Name]'#10'a'#10'b'#10'[Main]'#10, fn));
        a.fRejectLoad := true;
        RejectLoad;
        Check(not a.SaveIfNeeded, 'rejected with a void INI section');
        a.fRejectLoad := false;
      end;
      if Ext = 'toml' then
        a.SettingsOptions := [fsoWriteIni, fsoWriteYaml, fsoWriteHjson];
      Check(FileFromString(Invalid, fn));
      RejectLoad;
      if Ext = 'toml' then
        Check(a.SettingsOptions = [fsoWriteToml], 'explicit TOML format');
      Check(not (fsoDisableSaveIfNeeded in a.SettingsOptions));
      a.Port := 81;
      Check(not a.SaveIfNeeded);
      Check(not a.SaveIfNeeded);
      CheckEqual(StringFromFile(fn), Invalid, 'keep invalid file');
      // an application-level validation failure must protect the file too
      Check(FileFromString(Valid, fn));
      a.fRejectLoad := true;
      RejectLoad;
      Check(not a.SaveIfNeeded);
      CheckEqual(StringFromFile(fn), Valid, 'keep rejected file');
      // a successful reload re-enables saving
      a.fRejectLoad := false;
      Check(a.LoadFromFile(fn));
      CheckEqual(a.Port, 8080);
      a.Port := 8081;
      Check(a.SaveIfNeeded);
      Check(a.LoadFromFile(fn));
      CheckEqual(a.Port, 8081);
      // a subsequent missing file also re-enables saving
      Check(FileFromString(Invalid, fn));
      RejectLoad;
      DeleteFile(fn);
      RejectLoad;
      a.Port := 80;
      Check(a.SaveIfNeeded);
      Check(a.LoadFromFile(fn));
      CheckEqual(a.Port, 80);
      // an existing empty file must remain writable
      Check(FileFromString(Invalid, fn));
      RejectLoad;
      Check(FileFromString('', fn));
      if Ext = 'toml' then
      begin
        a.fRejectLoad := true;
        RejectLoad;
        Check(not a.SaveIfNeeded, 'empty TOML rejected by AfterLoad');
        CheckEqual(FileSize(fn), 0);
        a.fRejectLoad := false;
      end;
      Check(a.LoadFromFile(fn) = (Ext = 'toml'));
      a.Port := 82;
      Check(a.SaveIfNeeded);
      Check(a.LoadFromFile(fn));
      CheckEqual(a.Port, 82);
      if Ext = 'toml' then
      begin
        a.SettingsOptions := [fsoWriteIni, fsoWriteYaml, fsoWriteHjson];
        Check(a.LoadFromTomlText('Port = 83'));
        Check(a.SettingsOptions = [fsoWriteToml]);
        Check(a.SaveIfNeeded);
        Check(TomlToJson(RawUtf8FromFile(fn)) <> '');
      end;
      // BOM-only non-empty file: do not mistake it for a missing file
      bom := RawBytes([$ef, $bb, $bf]);
      Check(FileFromString(bom, fn));
      RejectLoad;
      Check(not a.SaveIfNeeded);
      CheckEqual(StringFromFile(fn), bom);
    finally
      a.Free;
      DeleteFile(fn);
    end;
  end;

  procedure CheckIniArrays;
  var
    a: TIniRoutesTest;
    b: TIniRulesTest;
    fn: TFileName;
    ini: RawUtf8;

    procedure Load(const Expected: RawUtf8);
    begin
      a.Free;
      a := TIniRoutesTest.Create;
      Check(a.LoadFromFile(fn));
      a.Name := TrimRight(a.Name); // as ObjectToIni() with multi-line text
      CheckEqual(ObjectToJson(a, [woDontStoreVoid]), Expected);
    end;

    procedure SaveAndLoad(const Expected: RawUtf8);
    begin
      Check(a.SaveIfNeeded, 'save');
      Check(not a.SaveIfNeeded, 'saved');
      Load(Expected);
      Check(not a.SaveIfNeeded, 'loaded');
    end;

    procedure AddRule(var Rules: TIniRuleObjArray; const Name: RawUtf8);
    var
      rule: TIniRule;
    begin
      rule := TIniRule.Create;
      rule.Name := Name;
      ObjArrayAdd(Rules, rule);
    end;

    procedure AddRoute(const Name: RawUtf8);
    var
      route: TIniRoute;
    begin
      route := TIniRoute.Create;
      route.Name := Name;
      ObjArrayAdd(a.fRoutes, route);
    end;

    function Entry(const Section, Name: RawUtf8): RawUtf8;
    begin
      result := FindIniEntry(RawUtf8FromFile(fn), Section, Name);
    end;

  begin
    Rtti.RegisterObjArrays([
      TypeInfo(TIniRuleObjArray), TIniRule,
      TypeInfo(TIniRouteObjArray), TIniRoute]);
    fn := TemporaryFileName(WorkDir, 'test-settings-arrays', 'ini');
    a := nil;
    b := nil;
    try
      // sections named by hand should be updated, not duplicated
      Check(FileFromString('[Routes-my.name]'#10'Name=1'#10'[Main]'#10 +
        '[Routes two]'#10'Name=2'#10'[Routes-notes]'#10'Text=keep'#10 +
        '[Rules-main]'#10'Name=m'#10'[Default]'#10'Name=def'#10 +
        '[Default.Rules-x]'#10'; comment'#10'Name=x'#10'Info='#10, fn));
      Load('{"Rules":[{"Name":"m"}],"Routes":[{"Name":"1"},{"Name":"2"}],' +
        '"Default":{"Name":"def","Rules":[{"Name":"x"}]}}');
      a.Routes[1].Name := '2b';
      a.Default.Rules[0].Name := 'y';
      SaveAndLoad('{"Rules":[{"Name":"m"}],' +
        '"Routes":[{"Name":"1"},{"Name":"2b"}],' +
        '"Default":{"Name":"def","Rules":[{"Name":"y"}]}}');
      CheckEqual(Entry('Routes two', 'Name'), '2b');
      CheckEqual(GetSectionContent(RawUtf8FromFile(fn), 'Default.Rules-x'),
        '; comment'#10'Name=y'#10'Info='#10);
      // the items of a nested array are not items of the main array
      ObjArrayClear(a.fRules);
      AddRule(a.Routes[0].fRules, 'r1');
      AddRule(a.Routes[0].fRules, 'r2');
      SaveAndLoad(
        '{"Routes":[{"Name":"1","Rules":[{"Name":"r1"},{"Name":"r2"}]},' +
        '{"Name":"2b"}],"Default":{"Name":"def","Rules":[{"Name":"y"}]}}');
      // removed items should not come back, nor their nested items
      ObjArrayDelete(a.Routes[0].fRules, 0);
      ObjArrayClear(a.Default.fRules);
      SaveAndLoad('{"Routes":[{"Name":"1","Rules":[{"Name":"r2"}]},' +
        '{"Name":"2b"}],"Default":{"Name":"def"}}');
      ObjArrayDelete(a.fRoutes, 0);
      AddRule(a.Routes[0].fRules, 'r3');
      a.Routes[0].First.Name := 'c'#10'd'; // multi-line text in its own section
      AddRule(a.Default.fRules, 'z');
      SaveAndLoad('{"Routes":[{"Name":"2b","First":{"Name":"c\nd\n\n"},' +
        '"Rules":[{"Name":"r3"}]}],' +
        '"Default":{"Name":"def","Rules":[{"Name":"z"}]}}');
      ObjArrayClear(a.fRoutes);
      SaveAndLoad('{"Default":{"Name":"def","Rules":[{"Name":"z"}]}}');
      AddRoute('new');
      SaveAndLoad('{"Routes":[{"Name":"new"}],' +
        '"Default":{"Name":"def","Rules":[{"Name":"z"}]}}');
      CheckEqual(Entry('Routes-notes', 'Text'), 'keep');
      // the nested object has its own Name, even if the main one is multi-line
      a.Name := 'a'#10'b';
      SaveAndLoad('{"Name":"a\nb","Routes":[{"Name":"new"}],' +
        '"Default":{"Name":"def","Rules":[{"Name":"z"}]}}');
      // [Default.Info] if [Default.First] is stored as First.Name=
      a.Default.First.Info := 'e'#10'f';
      Check(FileFromString(ObjectToIni(a, 'Main', [], 0,
        [ifClassValue, ifMultiLineSections, ifArraySection]), fn));
      Load('{"Name":"a\nb","Routes":[{"Name":"new"}],"Default":' +
        '{"Name":"def","First":{"Info":"e\nf\n\n"},"Rules":[{"Name":"z"}]}}');
      // inlined JSON is replaced by its own sections
      Check(FileFromString(
        '[Main]'#10'Routes=[{"Name":"6"},{"Name":"7"}]'#10, fn));
      Load('{"Routes":[{"Name":"6"},{"Name":"7"}]}');
      SaveAndLoad('{"Routes":[{"Name":"6"},{"Name":"7"}]}');
      // keep any section which was not loaded: here [Default] is missing
      Check(FileFromString('[Main]'#10'[Routes-one]'#10'Name=1'#10 +
        '[Default.Rules-x]'#10'Name=x'#10'Info='#10, fn));
      Load('{"Routes":[{"Name":"1"}]}');
      a.Routes[0].Name := '1b';
      Check(a.SaveIfNeeded);
      a.Routes[0].Name := '1c';
      SaveAndLoad('{"Routes":[{"Name":"1c"}],' +
        '"Default":{"Rules":[{"Name":"x"}]}}');
      // [Main] is void when there is only an array with no item
      DeleteFile(fn);
      b := TIniRulesTest.Create;
      Check(not b.LoadFromFile(fn));
      Check(b.SaveIfNeeded);
      Check(b.LoadFromFile(fn), 'void');
      Check(FileFromString(
        RawUtf8FromFile(fn) + '[Other]'#10'Name=keep'#10, fn));
      Check(b.LoadFromFile(fn), 'void with other sections');
      AddRule(b.fRules, 'first');
      Check(b.SaveIfNeeded);
      ObjArrayClear(b.fRules);
      Check(b.LoadFromFile(fn));
      CheckEqual(ObjectToJson(b, [woDontStoreVoid]),
        '{"Rules":[{"Name":"first"}]}');
      CheckEqual(Entry('Other', 'Name'), 'keep');
      Check(FileFromString('[Main]'#10'unknown=1'#10, fn));
      Check(not b.LoadFromFile(fn), 'not void');
    finally
      b.Free;
      a.Free;
      DeleteFile(fn);
    end;
    ini := '[a]'#10'[b]'#10'c=1'#10;
    Check(not DeleteSection(ini, 'a', {header=}false), 'already void');
    Check(DeleteSection(ini, 'a'), 'void first section');
    CheckEqual(ini, '[b]'#10'c=1'#10);
  end;

var
  s: TSettingsFileTest;
begin
  CheckIniArrays;
  // loading must not overwrite the original file
  CheckFile('json', BADJSON, GOODJSON);
  CheckFile('jsonc', BADJSON, GOODJSON);
  CheckFile('json5', BADJSON, GOODJSON);
  CheckFile('hjson', BADJSON, GOODJSON);
  CheckFile('yaml', BADYAML, GOODYAML);
  CheckFile('yml', BADYAML, GOODYAML);
  CheckFile('toml', 'Port = 8080'#10'Name = "edited by hand',
    'Port = 8080'#10'Name = "edited by hand"'#10);
  CheckFile('ini', '[Main'#10'Port=8080',
    '[Main]'#10'Port=8080'#10'Name=edited by hand'#10);
  CheckFile('cfg', BADJSON, GOODJSON); // fallback format detection
  // a missing value must not take the next setting as its value
  CheckFile('hjson', 'Port: 8080'#10'Name'#10'Other: 1'#10, GOODJSON);
  CheckFile('json5', '{Port:8080,Name,Other:1}', GOODJSON);
  // an invalid content must not be partially loaded
  s := TSettingsFileTest.Create;
  try
    s.Port := 80;
    Check(not s.LoadFromJsonText('{Port:8080,Name:}'));
    CheckEqual(s.Port, 80, 'partial load');
  finally
    s.Free;
  end;
end;

// convert a TOML date/time into its toml-test normalized text and type name
function TomlTestDate(const Text: RawUtf8; out Kind: RawUtf8): RawUtf8;
var
  t, f, e: PtrInt;
begin
  FastSetString(result, pointer(Text), length(Text)); // private copy
  t := 1;
  if (length(result) >= 10) and
     (result[5] = '-') then
    if length(result) = 10 then
    begin
      Kind := 'date-local';
      exit;
    end
    else
    begin
      result[11] := 'T'; // from t or a space
      t := 12;
      Kind := 'datetime-local';
    end
  else
    Kind := 'time-local';
  if (length(result) < t + 5) or
     (result[t + 5] <> ':') then
    insert(':00', result, t + 5); // seconds are optional since TOML 1.1
  f := t + 8;
  if (f <= length(result)) and
     (result[f] = '.') then
  begin
    e := f + 1;
    while (e <= length(result)) and
          (result[e] in ['0' .. '9']) do
      inc(e);
    t := e;
    while result[t - 1] = '0' do
      dec(t); // .600 and .6 are the same
    if result[t - 1] = '.' then
      dec(t);
    delete(result, t, e - t);
    f := t;
  end;
  if f > length(result) then
    exit;
  Kind := 'datetime';
  if result[f] = 'z' then
    result[f] := 'Z';
end;

// compare the JSON of a toml-test expectation with our own TDocVariant
function TomlTestMatch(const Expected, Actual: variant): boolean;
var
  e, a: PDocVariantData;
  v: PVarData;
  i, ndx: PtrInt;
  typ, val, kind, kind2: RawUtf8;
  d, x: double;
  err: integer;
  tmp: ShortString;
  fn: TFloatNan;
begin
  result := false;
  if not _Safe(Expected, e) then
    exit; // toml-test files only have objects and arrays
  if e^.IsArray then
  begin
    if not _Safe(Actual, a) or
       not a^.IsArray or
       (a^.Count <> e^.Count) then
      exit;
    for i := 0 to e^.Count - 1 do
      if not TomlTestMatch(e^.Values[i], a^.Values[i]) then
        exit;
    result := true;
    exit;
  end;
  if (e^.Count = 2) and
     (TVarData(e^.Values[0]).VType = varString) and
     (TVarData(e^.Values[1]).VType = varString) and
     (e^.Names[0] = 'type') and
     (e^.Names[1] = 'value') then
  begin
    // a value is stored as {"type":"integer","value":"42"}
    typ := RawUtf8(TVarData(e^.Values[0]).VAny);
    val := RawUtf8(TVarData(e^.Values[1]).VAny);
    v := @Actual;
    while v^.VType = varVariantByRef do
      v := v^.VPointer;
    if typ = 'string' then
      result := (v^.VType = varString) and
                (RawUtf8(v^.VAny) = val)
    else if typ = 'integer' then
      if v^.VType = varInteger then
        result := Int32ToUtf8(v^.VInteger) = val
      else
        result := (v^.VType = varInt64) and
                  (Int64ToUtf8(v^.VInt64) = val)
    else if typ = 'bool' then
      result := (v^.VType = varBoolean) and
                (val = BOOL_UTF8[v^.VBoolean])
    else if typ = 'float' then
    begin
      if v^.VType = varCurrency then
        d := v^.VCurrency
      else if v^.VType = varDouble then
        d := v^.VDouble
      else
        exit;
      DoubleToShort(@tmp, d);
      fn := ShortToFloatNan(tmp); // comparing nan may raise EInvalidOp
      if (val = 'nan') or
         (val = '+nan') or
         (val = '-nan') then
        result := fn = fnNan
      else if (val = 'inf') or
              (val = '+inf') then
        result := fn = fnInf
      else if val = '-inf' then
        result := fn = fnNegInf
      else if fn = fnNumber then
      begin
        x := GetExtended(pointer(val), err);
        result := (err = 0) and
                  ((d = x) or
                   (Abs(d - x) <= Abs(x) * 1E-15));
      end;
    end
    else
      // datetime datetime-local date-local time-local are kept as text
      result := (v^.VType = varString) and
                (TomlTestDate(RawUtf8(v^.VAny), kind) =
                   TomlTestDate(val, kind2)) and
                (kind = typ) and
                (kind2 = typ);
    exit;
  end;
  if not _Safe(Actual, a) or
     not a^.IsObject or
     (a^.Count <> e^.Count) then
    exit;
  for i := 0 to e^.Count - 1 do
  begin
    ndx := a^.GetValueIndex(pointer(e^.Names[i]), length(e^.Names[i]),
      {casesensitive=}true);
    if (ndx < 0) or
       not TomlTestMatch(e^.Values[i], a^.Values[ndx]) then
      exit;
  end;
  result := true;
end;

procedure TTestCoreProcess.TomlConformance;
const
  // https://github.com/toml-lang/toml-test at a fixed commit of 2026-10-27
  TOMLTEST = '96fd088448ec0f4d9f061c730ed7854399c46faf';
  // invalid/*.toml files which are accepted, since date/time values are only
  // recognized by their first characters, then stored as text with no check
  TOMLTEST_ACCEPTED =
    'datetime/day-zero datetime/feb-29 datetime/feb-30 datetime/hour-over ' +
    'datetime/mday-over datetime/mday-under datetime/minute-over ' +
    'datetime/month-over datetime/month-under datetime/no-date-time-sep ' +
    'datetime/no-leads datetime/no-leads-month datetime/no-leads-with-milli ' +
    'datetime/no-mins datetime/no-t datetime/offset-minus-minute-1digit ' +
    'datetime/offset-minus-no-hour-minute ' +
    'datetime/offset-minus-no-hour-minute-sep ' +
    'datetime/offset-minus-no-minute ' +
    'datetime/offset-overflow-hour datetime/offset-overflow-minute ' +
    'datetime/offset-plus-minute-1digit ' +
    'datetime/offset-plus-no-hour-minute ' +
    'datetime/offset-plus-no-hour-minute-sep datetime/offset-plus-no-minute ' +
    'datetime/second-over datetime/second-trailing-dot ' +
    'datetime/second-trailing-dotz datetime/time-no-leads ' +
    'local-date/day-1digit local-date/feb-29 local-date/feb-30 ' +
    'local-date/mday-over local-date/mday-under local-date/month-over ' +
    'local-date/month-under local-date/no-leads ' +
    'local-date/no-leads-with-milli local-date/trailing-t ' +
    'local-date/with-timezone-offset-01 local-date/with-timezone-offset-02 ' +
    'local-datetime/feb-29 local-datetime/feb-30 local-datetime/hour-over ' +
    'local-datetime/mday-over local-datetime/mday-under ' +
    'local-datetime/minute-over local-datetime/month-over ' +
    'local-datetime/month-under local-datetime/no-leads ' +
    'local-datetime/no-leads-with-milli local-datetime/no-mins ' +
    'local-datetime/no-t local-datetime/second-over ' +
    'local-datetime/time-no-leads ' +
    'local-time/hour-over local-time/minute-over local-time/second-over ' +
    'local-time/time-no-leads-02 local-time/trailing-dot ' +
    'local-time/trailing-dotdot local-time/with-timezone-offset-01 ' +
    'local-time/with-timezone-offset-02 ';
  // valid/*.toml files which are refused, since a TDocVariant has no "" name
  TOMLTEST_VOIDKEY =
    'key/dotted-empty key/empty-01 key/empty-02 key/empty-03 key/empty-04 ' +
    'key/empty-05 table/array-empty-name table/empty-name ';
var
  zipdata, bin: RawByteString;
  zip: TZipRead;
  tests: TFileName;
  list, name, toml, toml2, json, msg, accepted, voidkey: RawUtf8;
  p: PUtf8Char;
  i: PtrInt;
  doc, doc2, expected: TDocVariantData;
  valid, invalid: integer;
  bak: boolean;
begin
  // direct link, since github.com/toml-lang/toml-test/archive is a 302
  bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    zipdata := DownloadFile('https://codeload.github.com/toml-lang/toml-test/' +
      'zip/' + TOMLTEST, 'toml-test-96fd088.zip');
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
  end;
  if zipdata = '' then
    exit; // no Internet access: the above tests should be enough
  valid := 0;
  invalid := 0;
  zip := TZipRead.Create(pointer(zipdata), length(zipdata));
  try
    if not Check(zip.Count > 1000, 'toml-test zip') then
      exit;
    // all files are within the same 'toml-test-<commit>' root folder
    tests := zip.Entry[0].zipName;
    i := 1;
    while (i <= length(tests)) and
          (tests[i] <> '/') and
          (tests[i] <> '\') do
      inc(i);
    SetLength(tests, i);
    tests := tests + 'tests/';
    // the reference list of all TOML 1.1.0 files
    bin := zip.UnZip(tests + 'files-toml-1.1.0');
    if not Check(bin <> '', 'files-toml-1.1.0') then
      exit;
    FastSetString(list, pointer(bin), length(bin));
    p := pointer(list);
    while p <> nil do
    begin
      name := GetNextLine(p, p);
      if not EndWith(name, '.TOML') then
        continue;
      bin := zip.UnZip(tests + Utf8ToString(name));
      FastSetString(toml, pointer(bin), length(bin)); // no code page involved
      if IdemPChar(pointer(name), 'INVALID/') then
      begin
        inc(invalid);
        if TryTomlToVariant(toml, doc) then
          Append(accepted, [copy(name, 9, length(name) - 13), ' ']);
        continue;
      end;
      inc(valid);
      if not TryTomlToVariant(toml, doc, JSON_TOML, @msg) then
      begin
        if EndWith(msg, 'KEY IS NOT SUPPORTED') then
          Append(voidkey, [copy(name, 7, length(name) - 11), ' '])
        else
          CheckUtf8(false, '% = %', [name, msg]);
        continue;
      end;
      // the expected content is in the .json file of the same name
      SetLength(name, length(name) - 4);
      bin := zip.UnZip(tests + Utf8ToString(name) + 'json');
      FastSetString(json, pointer(bin), length(bin));
      if not CheckUtf8(expected.InitJson(json, JSON_TOML),
               'json %', [name]) then
        continue;
      CheckUtf8(TomlTestMatch(variant(expected), variant(doc)),
        'content of %', [name]);
      // our own TOML output should be read back as the same content
      toml2 := VariantToToml(variant(doc));
      if CheckUtf8(TryTomlToVariant(toml2, doc2), 'read back %', [name]) then
        CheckUtf8(TomlTestMatch(variant(expected), variant(doc2)),
          'round trip of %', [name]);
      expected.Clear;
    end;
  finally
    zip.Free;
  end;
  CheckEqual(valid, 218, 'valid');
  CheckEqual(invalid, 502, 'invalid');
  CheckEqual(accepted, TOMLTEST_ACCEPTED, 'accepted invalid');
  CheckEqual(voidkey, TOMLTEST_VOIDKEY, 'void key');
end;

procedure TTestCoreProcess._XML;
begin
  XmlSaxTokens;
  XmlSaxEntities;
  XmlSaxOptions;
  XmlSaxErrors;
  XmlSaxBoundaries;
  XmlToVariant;
  XmlParserConsume;
end;

procedure TTestCoreProcess.XmlWalk(var p: TXmlParser; kind: TXmlToken;
  const name, value: RawUtf8);
var
  n, v: RawUtf8;
begin
  Check(p.ParseNext = kind, 'no more tokens');
  Check(p.Kind = kind, 'kind');
  p.NameToUtf8(n);
  Check(p.ValueToUtf8(v), 'valuetoutf8');
  CheckEqual(n, name, 'name');
  CheckEqual(v, value, 'value');
end;

procedure TTestCoreProcess.XmlExpectRaise(Expected: TXmlParserError;
  const Context: string; const Xml: RawUtf8; Options: TXmlParserOptions);
var
  p: TXmlParser;
  n, v: RawUtf8;
  ok: boolean;
begin
  // first try to catch the EXmlException (default behavior)
  ok := false;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    p.Init(Xml, Options);
    Check(p.LastError = xpeNone);
    while p.ParseNext <> xtEof do
    begin
      p.NameToUtf8(n);
      p.ValueToUtf8(v); // may set xpeXmlUnescapeFailed
    end;
  except
    on EXmlException do
      ok := Check(p.LastError = Expected, Context);
  end;
  TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  Check(ok, Context);
  CheckEqual(ord(p.LastError), ord(Expected), XML_ERROR[Expected]);
  // check properly return xtError with xpoNoException option
  p.Init(Xml, Options + [xpoNoException]);
  Check(p.LastError = xpeNone);
  while not (p.ParseNext in [xtEof, xtError]) do
  begin
    Check(p.LastError = xpeNone);
    p.ValueToUtf8(v); // may set xtError and xpeXmlUnescapeFailed
  end;
  Check(p.Kind = xtError, Context);
  CheckEqual(ord(p.LastError), ord(Expected), XML_ERROR[Expected]);
  Check(p.Kind = xtError, Context);
  Check(p.LastError = Expected, Context);
end;

const
  XML1: RawUtf8 = '<?xml version="1.0" encoding="UTF-8"?>'#13#10 +
    '<root a="1" b=''two''>'#10 +
    '  <item> some text </item>'#10 +
    '  <empty/>'#10 +
    '  <![CDATA[raw <>&'' " ]]>'#10 +
    '  <!-- a comment -->tail</root>';

procedure TTestCoreProcess.XmlSaxTokens;
var
  p: TXmlParser;
begin
  p.Init(XML1);
  Check(p.Kind = xtNotStarted, 'not started');
  Check(p.LastError = xpeNone);
  CheckEqual(p.Depth, 0);
  XmlWalk(p, xtElementStart, 'root');
  CheckEqual(p.Depth, 1);
  XmlWalk(p, xtAttribute, 'a', '1');
  XmlWalk(p, xtAttribute, 'b', 'two');
  XmlWalk(p, xtElementStart, 'item');
  CheckEqual(p.Depth, 2);
  XmlWalk(p, xtText, '', ' some text ');
  XmlWalk(p, xtElementEnd, 'item');
  CheckEqual(p.Depth, 1);
  XmlWalk(p, xtElementStart, 'empty');
  XmlWalk(p, xtElementEnd, 'empty');
  CheckEqual(p.Depth, 1);
  XmlWalk(p, xtCData, '', 'raw <>&'' " ');
  XmlWalk(p, xtText, '', 'tail');
  XmlWalk(p, xtElementEnd, 'root');
  CheckEqual(p.Depth, 0);
  Check(p.ParseNext = xtEof, 'eof');
  Check(p.Kind = xtEof);
  Check(p.ParseNext = xtEof, 'still eof');
  Check(p.LastError = xpeNone);
end;

procedure TTestCoreProcess.XmlSaxEntities;
var
  p: TXmlParser;
  unicode: RawUtf8;
  buf: array[0..7] of AnsiChar;
begin
  // compute the U+4E2D UTF-8 bytes at runtime: a #$e4#$b8#$ad literal would
  // be re-encoded from UTF-16 chars by the Delphi compiler
  SetString(unicode, PAnsiChar(@buf), Ucs4ToUtf8($4E2D, @buf));
  p.Init('<r q="&quot;&apos;">&lt;&amp;&gt; &#65;&#x42;c &#x4E2D;</r>');
  XmlWalk(p, xtElementStart, 'r');
  XmlWalk(p, xtAttribute, 'q', '"''');
  XmlWalk(p, xtText, '', '<&> ABc ' + unicode);
  XmlWalk(p, xtElementEnd, 'r');
  Check(p.ParseNext = xtEof);
  // the shared NumCharToUcs4() decoder is also wired into HTML unescape
  CheckEqual(HtmlUnescape('x &#65;&#x42; &amp; y'), 'x AB & y');
end;

procedure TTestCoreProcess.XmlSaxOptions;
var
  p: TXmlParser;
  s: RawUtf8;
begin
  // namespace prefixes are part of the names by default
  s := '<ns:a xsi:x="1"><ns:b/></ns:a>';
  p.Init(s);
  XmlWalk(p, xtElementStart, 'ns:a');
  XmlWalk(p, xtAttribute, 'xsi:x', '1');
  XmlWalk(p, xtElementStart, 'ns:b');
  XmlWalk(p, xtElementEnd, 'ns:b');
  XmlWalk(p, xtElementEnd, 'ns:a');
  Check(p.ParseNext = xtEof);
  // ... but can be stripped on request
  p.Init(s, [xpoStripNamespacePrefix]);
  XmlWalk(p, xtElementStart, 'a');
  XmlWalk(p, xtAttribute, 'x', '1');
  XmlWalk(p, xtElementStart, 'b');
  XmlWalk(p, xtElementEnd, 'b');
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  // comments and processing instructions on request
  p.Init(XML1, [xpoKeepComments, xpoKeepPI]);
  XmlWalk(p, xtPI, 'xml', 'version="1.0" encoding="UTF-8"');
  XmlWalk(p, xtElementStart, 'root');
  XmlWalk(p, xtAttribute, 'a', '1');
  XmlWalk(p, xtAttribute, 'b', 'two');
  XmlWalk(p, xtElementStart, 'item');
  XmlWalk(p, xtText, '', ' some text ');
  XmlWalk(p, xtElementEnd, 'item');
  XmlWalk(p, xtElementStart, 'empty');
  XmlWalk(p, xtElementEnd, 'empty');
  XmlWalk(p, xtCData, '', 'raw <>&'' " ');
  XmlWalk(p, xtComment, '', ' a comment ');
  XmlWalk(p, xtText, '', 'tail');
  XmlWalk(p, xtElementEnd, 'root');
  Check(p.ParseNext = xtEof);
  // pure whitespace text nodes on request
  p.Init('<a>  <b/>  </a>', [xpoKeepWhiteSpace]);
  XmlWalk(p, xtElementStart, 'a');
  XmlWalk(p, xtText, '', '  ');
  XmlWalk(p, xtElementStart, 'b');
  XmlWalk(p, xtElementEnd, 'b');
  XmlWalk(p, xtText, '', '  ');
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  // simple DOCTYPE is ignored by default
  s := '<!DOCTYPE svg PUBLIC "-//W3C//DTD SVG 1.1//EN" '#10 +
       '  "http://www.w3.org/Graphics/SVG/1.1/DTD/svg11.dtd">'#10 +
       '<svg/>';
  p.Init(s);
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  // XML declaration, whitespace and DOCTYPE
  s := '<?xml version="1.0" encoding="UTF-8"?>'#10 +
       '<!DOCTYPE svg SYSTEM "svg.dtd">'#10 +
       '<svg/>';
  p.Init(s);
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  // quoted '>' doesn't terminate the declaration
  p.Init('<!DOCTYPE svg SYSTEM "foo>bar.dtd"><svg/>');
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  // works even when prolog whitespace is explicitly returned
  p.Init('  <!DOCTYPE svg><svg/>', [xpoKeepWhiteSpace]);
  XmlWalk(p, xtText, '', '  ');
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  // exercises the prolog state choice directly
  p.Init('<!--before--><!DOCTYPE svg><svg/>', [xpoKeepComments]);
  XmlWalk(p, xtComment, '', 'before');
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  // DOCTYPE should be properly supported after Save/Restore
  p.Init('<!DOCTYPE svg><svg/>');
  p.Save;
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  p.Restore;
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  Check(p.ParseNext = xtEof);
  p.Init('<!--before--><!DOCTYPE svg><svg/>', [xpoKeepComments]);
  XmlWalk(p, xtComment, '', 'before');
  p.Save;
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
  p.Restore;
  XmlWalk(p, xtElementStart, 'svg');
  XmlWalk(p, xtElementEnd, 'svg');
end;

procedure TTestCoreProcess.XmlSaxErrors;
var
  deep: RawUtf8;
  i: integer;
begin
  XmlExpectRaise(xpeUnsupportedMarkup, 'dtd',
    '<!DOCTYPE foo [<!ENTITY x "y">]><a>&x;</a>');
  XmlExpectRaise(xpeWrongEndTag, 'mismatch',
    '<a><b></a>');
  XmlExpectRaise(xpeEofElement, 'unclosed',
    '<a><b>text');
  XmlExpectRaise(xpeEofInTag, 'eof in tag',
    '<a');
  XmlExpectRaise(xpeEofInAttribute, 'eof in attr',
    '<a b="c');
  XmlExpectRaise(xpeMissingAttrQuote, 'unquoted attr',
    '<a b=c/>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'unknown entity',
    '<a>&nbsp;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'bad numeric ref',
    '<a>&#xzz;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'overflow ref',
    '<a>&#x110000;</a>');
  XmlExpectRaise(xpeUnexpectedEndTag, 'lone end tag',
    '</a>');
  XmlExpectRaise(xpeWrongEndTag, 'shorter end tag',
    '<ab></a>');
  XmlExpectRaise(xpeWrongEndTag, 'longer end tag',
    '<a></ab>');
  XmlExpectRaise(xpeWrongEndTag, 'end tag with namespace',
    '<a></ns:a>');
  XmlExpectRaise(xpeEofEndTag, 'end tag with attribute',
    '<a></a b>');
  XmlExpectRaise(xpeEofEndTag, 'truncated end tag',
    '<a></a');
  XmlExpectRaise(xpeEofInComment, 'eof in comment',
    '<a><!-- x</a>');
  XmlExpectRaise(xpeEofInCdata, 'eof in cdata',
    '<a><![CDATA[x</a>');
  XmlExpectRaise(xpeVoidTagName, 'void name',
   '< a></a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'dangling amp',
    '<a>&</a>');
  for i := 1 to 300 do
    Append(deep, '<a>');
  XmlExpectRaise(xpeTooMuchNesting, 'too much nesting', deep);
  deep := '<' + RawUtf8OfChar('n', 300) + '/>';
  XmlExpectRaise(xpeTagNameTooLong, 'name too long', deep);
  XmlExpectRaise(xpeUnsupportedMarkup, 'dtd internal subset',
    '<!DOCTYPE foo [<!ENTITY x "y">]><foo>&x;</foo>');
  XmlExpectRaise(xpeUnsupportedMarkup, 'dtd nested definition',
    '<!DOCTYPE foo <!ENTITY x "y">><foo/>');
  XmlExpectRaise(xpeUnsupportedMarkup, 'doctype after root',
    '<foo/><!DOCTYPE foo>');
  XmlExpectRaise(xpeUnsupportedMarkup, 'doctype explicitly rejected',
    '<!DOCTYPE svg SYSTEM "svg.dtd"><svg/>',
    [xpoRejectDocType]);
  // A simple DOCTYPE never defines or loads entities.
  XmlExpectRaise(xpeXmlUnescapeFailed, 'doctype entity is never resolved',
    '<!DOCTYPE foo SYSTEM "foo.dtd"><foo>&custom;</foo>');
end;

procedure TTestCoreProcess.XmlSaxBoundaries;
var
  p: TXmlParser;
  deep, bom, u, v, s: RawUtf8;
  i, n: PtrInt;
  maxcp: RawUtf8;
  buf: array[0..7] of AnsiChar;
  raw: PUtf8Char;

  procedure Scan(var x: TXmlParser; len: PtrInt; const Context: string);
  // consume all tokens of an already Init-ed parser, checking that no
  // spurious empty xtText is reported at the very end of the buffer
  var
    tok: PtrInt;
    err: RawUtf8;
  begin
    tok := 0;
    err := '';
    try
      while x.ParseNext <> xtEof do
      begin
        inc(tok);
        // an empty text token would mean the end of buffer was mis-detected
        Check((x.Kind <> xtText) or
              (x.Value.Len > 0), Context);
        if tok > 100 then
          break; // paranoid: detect any infinite loop
      end;
      CheckEqual(x.Position, len);
      Check(x.Depth = 0, Context);
      Check(x.Kind = xtEof, Context);
      Check(x.ParseNext = xtEof, Context); // idempotent at eof
      Check(x.Depth = 0, Context);
      CheckEqual(x.Position, len);
    except
      on E: EXmlException do
        err := StringToUtf8(E.Message);
    end;
    Check(err = '', Context);
    Check(tok <= 100, Context);
  end;

  procedure ExpectOk(const Context, Xml: RawUtf8;
    Options: TXmlParserOptions = []);
  // the mirror of ExpectRaise(): parse the whole input with no error at all,
  // reported as a plain failed assertion rather than as an escaping exception
  var
    x: TXmlParser;
    n, v, err: RawUtf8;
  begin
    err := '';
    try
      x.Init(Xml, Options);
      while x.ParseNext <> xtEof do
      begin
        x.NameToUtf8(n);
        Check(x.ValueToUtf8(v), 'valuetoutf82');
      end;
      CheckEqual(x.Position, length(Xml), Context);
    except
      on E: EXmlException do
        StringToUtf8(E.Message, err);
    end;
    CheckEqual(err, '', Context);
  end;

  function DeepStarts(const Xml: RawUtf8; out Reason: RawUtf8): PtrInt;
  // how many xtElementStart are accepted before an EXmlException is raised
  var
    x: TXmlParser;
  begin
    result := 0;
    Reason := '';
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      x.Init(Xml);
      while x.ParseNext <> xtEof do
        if x.Kind = xtElementStart then
          inc(result);
    except
      on E: Exception do
        StringToUtf8(E.Message, Reason);
    end;
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;

  procedure NoTerm(const Xml: RawUtf8; const Context: string);
  // parse a buffer holding exactly length(Xml) bytes with NO #0 terminator:
  // the intent is to guard against any read of buffer[len], i.e. one single
  // byte past the end of the input
  // - on Windows the buffer is flushed against a PAGE_NOACCESS page, so such
  // an overread does raise an access violation instead of going unnoticed
  // - elsewhere a plain GetMem() block of the exact size is used: a regression
  // would then show up as a wrong token, and any ASAN/valgrind run would
  // still catch the overread itself
  var
    x: TXmlParser;
    len: PtrInt;
    raw: PUtf8Char;
  begin
    len := length(Xml);
    raw := GetmemDualAccessPagesLock(Xml);
    if Check(raw <> nil, 'GetmemDualAccessPagesLock') then
    try
      x.Init(raw, len);
      Scan(x, len, Context);
    finally
      GetmemDualAccessPagesUnLock;
    end;
  end;

begin
  // 1. mixed content: non-blank text nodes keep their leading/trailing blanks
  ExpectOk('mixed 1', '<a>  hello</a>');
  ExpectOk('mixed 2', '<p><b>Hi</b> there</p>');
  ExpectOk('mixed 3', '<a> both </a>');
  ExpectOk('mixed 5', '<a>  <b/>  </a>');
  ExpectOk('mixed 6', '<a>  <b/>  </a>', [xpoKeepWhiteSpace]);
  p.Init('<a>  hello</a>');
  XmlWalk(p, xtElementStart, 'a');
  XmlWalk(p, xtText, '', '  hello'); // two leading blanks are preserved
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  p.Init('<p><b>Hi</b> there</p>');
  XmlWalk(p, xtElementStart, 'p');
  XmlWalk(p, xtElementStart, 'b');
  XmlWalk(p, xtText, '', 'Hi');
  XmlWalk(p, xtElementEnd, 'b');
  XmlWalk(p, xtText, '', ' there'); // one leading blank is preserved
  XmlWalk(p, xtElementEnd, 'p');
  Check(p.ParseNext = xtEof);
  // but a pure-blank text node is still ignored, unless asked for
  p.Init('<a>  <b/>  </a>');
  XmlWalk(p, xtElementStart, 'a');
  XmlWalk(p, xtElementStart, 'b');
  XmlWalk(p, xtElementEnd, 'b');
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  CheckEqual(XmlToJson('<a> both </a>'), '{"a":" both "}');
  CheckEqual(XmlToJson('<p>Hello <b>x</b> world</p>'),
    '{"p":{"b":"x","#text":"Hello  world"}}');
  // 2. markup whose last byte is the very last byte of the input buffer
  ExpectOk('cdata at end', '<a></a><![CDATA[x]]>');
  ExpectOk('lone cdata', '<![CDATA[x]]>');
  ExpectOk('cdata then blank', '<a></a><![CDATA[x]]> ');
  ExpectOk('empty cdata at end', '<a></a><![CDATA[]]>');
  ExpectOk('pi at end', '<a/><?pi x?>', [xpoKeepPI]);
  ExpectOk('pi at end skipped', '<a/><?pi x?>');
  ExpectOk('pi then blank', '<a/><?pi x?> ', [xpoKeepPI]);
  ExpectOk('void pi at end', '<a/><?pi?>', [xpoKeepPI]);
  ExpectOk('blank pi at end', '<a/><?pi ?>', [xpoKeepPI]);
  ExpectOk('comment at end', '<a/><!-- c -->', [xpoKeepComments]);
  ExpectOk('comment at end skipped', '<a/><!-- c -->');
  ExpectOk('element at end', '<a/>');
  ExpectOk('text at end', '<a>x</a>');
  // a PI body is trimmed, and never reported with a negative length
  p.Init('<?pi   ?><a/>', [xpoKeepPI]);
  XmlWalk(p, xtPI, 'pi', '');
  CheckEqual(p.Value.Len, 0, 'blanks-only PI body');
  XmlWalk(p, xtElementStart, 'a');
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  p.Init('<?pi  x  ?><a/>', [xpoKeepPI]);
  XmlWalk(p, xtPI, 'pi', 'x');
  XmlWalk(p, xtElementStart, 'a');
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  // truncated markup is still rejected, i.e. the fixes above did not open up
  XmlExpectRaise(xpeEofInCdata, 'cdata cut', '<a/><![CDATA[x]]');
  XmlExpectRaise(xpeEofInCdata, 'cdata cut 2', '<a/><![CDATA[x]');
  XmlExpectRaise(xpeEofInCdata, 'cdata cut 3', '<a/><![CDATA[x');
  XmlExpectRaise(xpeEofInPi, 'pi cut', '<a/><?pi x?', [xpoKeepPI]);
  XmlExpectRaise(xpeEofInPi, 'pi cut 2', '<a/><?pi x', [xpoKeepPI]);
  XmlExpectRaise(xpeEofInPi, 'pi cut 3', '<a/><?pi', [xpoKeepPI]);
  XmlExpectRaise(xpeVoidPiName, 'void pi', '<a/><?', [xpoKeepPI]);
  XmlExpectRaise(xpeEofInComment, 'comment cut', '<a/><!-- c --', [xpoKeepComments]);
  XmlExpectRaise(xpeEofInComment, 'comment cut 2', '<a/><!-- c -', [xpoKeepComments]);
  XmlExpectRaise(xpeEofInComment, 'comment cut 3', '<a/><!-- c ', [xpoKeepComments]);
  XmlExpectRaise(xpeEofInTag, 'element cut', '<a');
  XmlExpectRaise(xpeSlashInTag, 'element cut 2', '<a/');
  // 3. numeric character references at and above the Unicode range
  maxcp := '';
  SetString(maxcp, PAnsiChar(@buf), Ucs4ToUtf8($10ffff, @buf)); // no literal
  p.Init('<a>&#x10FFFF;</a>');
  XmlWalk(p, xtElementStart, 'a');
  Check(p.ParseNext = xtText);
  Check(p.ValueToUtf8(v), 'valuetoutf83');
  CheckEqual(v, maxcp, 'highest code point');
  XmlWalk(p, xtElementEnd, 'a');
  Check(p.ParseNext = xtEof);
  XmlExpectRaise(xpeXmlUnescapeFailed, 'above range', '<a>&#x110000;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'above range dec', '<a>&#1114112;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'way above range', '<a>&#xFFFFFFF;</a>');
  // a 32-bit wraparound must not smuggle any markup character back in
  XmlExpectRaise(xpeXmlUnescapeFailed, 'wrap to lt', '<a>&#x10000003C;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'wrap to amp', '<a>&#x100000026;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'wrap to lt dec', '<a>&#4294967356;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'wrap many digits', '<a>&#x000000000000003C;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'void ref', '<a>&#;</a>');
  XmlExpectRaise(xpeXmlUnescapeFailed, 'void hex ref', '<a>&#x;</a>');
  // 4. the nesting limit is 255 opened elements, with a per-root offset origin
  for n := 253 to 257 do
  begin
    // well-formed documents of exactly n nesting levels
    deep := '';
    u := '';
    for i := 1 to n do
      Append(deep, ['<e', i, '>']); // per-level distinct names
    for i := n downto 1 do
      Append(deep, ['</e', i, '>']);
    for i := 1 to n do
      u := u + '<e>';                              // all levels sharing a name
    for i := 1 to n do
      u := u + '</e>';
    s := Make(['nesting ', n]);
    if n <= 255 then
    begin
      CheckEqual(DeepStarts(deep, v), n, s);
      CheckEqual(v, '', s);
      CheckEqual(DeepStarts(u, v), n, s);
      CheckEqual(v, '', s);
    end
    else
    begin
      CheckEqual(DeepStarts(deep, v), 255, s);
      CheckNotEqual(v, '', s);
      CheckEqual(DeepStarts(u, v), 255, s);
      CheckNotEqual(v, '', s);
    end;
  end;
  XmlExpectRaise(xpeTooMuchNesting, 'nesting 257', deep); // deep is 257 levels here
  deep := '';
  for i := 1 to 300 do
    Append(deep, '<a>');
  CheckEqual(DeepStarts(deep, v), 255, 'nesting 300');
  // the packed offsets origin is reset once the nesting returns to 0
  ExpectOk('two roots', '<a><b/></a><c><d/></c>');
  u := '';
  for i := 1 to 255 do
    Append(u, ['<e', i, '>']);
  for i := 255 downto 1 do
    Append(u, ['</e', i, '>']);
  ExpectOk('255 deep', u);
  ExpectOk('255 deep then sibling root', u + '<z/>');
  CheckEqual(DeepStarts(u + '<z/>', v), 256, 'sibling root is a new origin');
  CheckEqual(v, '', 'sibling root');
  ExpectOk('255 deep twice', u + u);
  // names are limited to 255 bytes, and the limit itself must be reachable
  u := RawUtf8OfChar('n', 255);
  Join(['<', u, '/>'], v);
  ExpectOk('255-bytes name', v);
  ExpectOk('255-bytes name nested', '<a>' + v + '</a>');
  p.Init(v);
  XmlWalk(p, xtElementStart, u);
  CheckEqual(p.Name.Len, 255, '255-bytes name length');
  XmlWalk(p, xtElementEnd, u);
  Check(p.ParseNext = xtEof);
  Join(['<', RawUtf8OfChar('n', 256), '/>'], u);
  XmlExpectRaise(xpeTagNameTooLong, '256-bytes name', u);
  // 5. no byte at all may be read past the end of the input buffer, i.e. the
  // parser must never rely on any #0 terminator - see NoTerm() comments above
  NoTerm('<a/>', 'clean');
  NoTerm('<a/>'#10, 'lf');
  NoTerm('<a>x</a>', 'text');
  NoTerm('<a>x</a> ', 'trailing blank');
  NoTerm('<a> x </a>', 'inner blanks');
  NoTerm('    ', 'blanks only');
  NoTerm(' ', 'single blank');
  // 3 bytes is the exact length at which Init() checks for a leading UTF-8
  // BOM, and it must not read a 4th byte to do so
  bom := RawBytes([$ef, $bb, $bf]);
  NoTerm('   ', '3 blanks');
  NoTerm(bom, 'BOM only');
  NoTerm(Join([bom, '<a/>']), 'BOM then element');
  SetLength(bom, 2);
  NoTerm(bom, '2 bytes of a BOM');
  SetLength(bom, 1);
  NoTerm(bom, '1 byte of a BOM');
  NoTerm('<a/>'#13#10, 'crlf');
  NoTerm('<a></a><![CDATA[x]]>', 'cdata');
  NoTerm('<a/><!-- c -->', 'comment');
  NoTerm('<a b="c"/>', 'attribute');
  NoTerm('<a>&amp;</a>', 'entity');
  NoTerm(XML1, 'xml1');
  // 6. end tags are compared in place with the name of the current element
  ExpectOk('end tag blank', '<a></a >');
  ExpectOk('end tag lf', '<a></a'#10'>');
  ExpectOk('end tag namespace', '<ns:a></ns:a>');
  ExpectOk('end tag stripped', '<ns:a></a>', [xpoStripNamespacePrefix]);
  ExpectOk('end tag stripped 2', '<a></ns:a>', [xpoStripNamespacePrefix]);
  NoTerm('<a><bc></bc ></a>', 'end tags');
  // a truncated end tag shorter than the current element name should not be
  // compared past the end of the input
  raw := GetmemDualAccessPagesLock('<abc></a');
  if Check(raw <> nil, 'GetmemDualAccessPagesLock') then
  try
    // also exercise ByteScanIndex() at the protected-page boundary
    CheckEqual(ByteScanIndex(pointer(raw), 8, ord('a')), 1);
    CheckEqual(ByteScanIndex(pointer(raw), 8, ord('/')), 6);
    CheckEqual(ByteScanIndex(pointer(raw), 8, ord('z')), -1);
    CheckEqual(ByteScanIndex(pointer(raw + 7), 1, ord('a')), 0);
    p.Init(raw, 8, [xpoNoException]);
    repeat
    until p.ParseNext in [xtEof, xtError];
    Check(p.LastError = xpeEofEndTag, 'truncated end tag');
  finally
    GetmemDualAccessPagesUnLock;
  end;
end;

procedure TTestCoreProcess.XmlToVariant;
var
  doc: variant;
  deep, xml: RawUtf8;
  i: integer;
begin
  // plain string value for text-only elements
  CheckEqual(XmlToJson('<a>hello</a>'), '{"a":"hello"}');
  CheckEqual(XmlToJson('<a>0</a>'), '{"a":"0"}');
  CheckEqual(XmlToJson('<a>123</a>'), '{"a":"123"}');
  CheckEqual(XmlToJson('<a>12.3</a>'), '{"a":"12.3"}');
  CheckEqual(XmlToJson('<a>true</a>'), '{"a":"true"}');
  CheckEqual(XmlToJson('<a>false</a>'), '{"a":"false"}');
  // void element as an empty string
  CheckEqual(XmlToJson('<a/>'), '{"a":""}');
  // attribute-only element
  CheckEqual(XmlToJson('<a d="x"/>'), '{"a":{"@d":"x"}}');
  // all values remain (lossless) strings
  CheckEqual(XmlToJson('<c><sipId>34020000001320000001</sipId>' +
    '<port>5060</port></c>'),
    '{"c":{"sipId":"34020000001320000001","port":"5060"}}');
  // attributes with '@' prefix, repeated siblings as arrays, mixed as #text
  CheckEqual(XmlToJson('<a><b>1</b><b>2</b><c d="x">t</c></a>'),
    '{"a":{"b":["1","2"],"c":{"@d":"x","#text":"t"}}}');
  CheckEqual(XmlToJson('<a><b>1</b><b>2</b><b>3</b></a>'),
    '{"a":{"b":["1","2","3"]}}');
  CheckEqual(XmlToJson('<a>false</a><a>7</a><a>hello</a>'),
    '{"a":["false","7","hello"]}');
  // mixed content
  CheckEqual(XmlToJson('<a>pre <b/>post</a>'),
    '{"a":{"b":"","#text":"pre post"}}');
  // entities and CDATA
  CheckEqual(XmlToJson('<a>x &amp; y</a>'), '{"a":"x & y"}');
  CheckEqual(XmlToJson('<a><![CDATA[<raw> & unescaped]]></a>'),
    '{"a":"<raw> & unescaped"}');
  // XML declaration and comments are ignored
  CheckEqual(XmlToJson(XMLUTF8_HEADER + '<a><!-- c --><b>1</b></a>'),
    '{"a":{"b":"1"}}');
  // whitespace after the root element, e.g. a file ending with a line feed
  CheckEqual(XmlToJson('<a>1</a>'#10), '{"a":"1"}');
  CheckEqual(XmlToJson('<a>1</a><!-- c -->'#13#10#9' '), '{"a":"1"}');
  CheckEqual(XmlToJson('<a>1</a>'#10, [xpoKeepWhiteSpace]),
    '{"a":"1","#text":"\n"}');
  // namespace prefixes kept by default, stripped on request
  CheckEqual(XmlToJson('<s:e><s:b>x</s:b></s:e>'),
    '{"s:e":{"s:b":"x"}}');
  CheckEqual(XmlToJson('<s:e xmlns:s="u"><s:b>x</s:b></s:e>',
    [xpoStripNamespacePrefix]),
    '{"e":{"@s":"u","b":"x"}}');
  // validate xpoVariantGuessType
  CheckEqual(XmlToJson('<a>hello</a>', [xpoVariantGuessType]), '{"a":"hello"}');
  CheckEqual(XmlToJson('<a>0</a>', [xpoVariantGuessType]), '{"a":0}');
  CheckEqual(XmlToJson('<a>123</a>', [xpoVariantGuessType]), '{"a":123}');
  CheckEqual(XmlToJson('<a>12.3</a>', [xpoVariantGuessType]), '{"a":12.3}');
  CheckEqual(XmlToJson('<a>true</a>', [xpoVariantGuessType]), '{"a":true}');
  CheckEqual(XmlToJson('<a>false</a>', [xpoVariantGuessType]), '{"a":false}');
  CheckEqual(XmlToJson('<a>false</a><a>7</a><a>hello</a>',
    [xpoVariantGuessType]), '{"a":[false,7,"hello"]}');
  // validate dvoInternNames
  CheckEqual(XmlToJson('<a><a/></a>', [], JSON_XML + [dvoInternNames]),
    '{"a":{"a":""}}');
  // TryXmlToVariant
  Check(TryXmlToVariant('<a><b>1</b></a>', doc) = xpeNone, 'try ok');
  CheckEqual(VariantSaveJson(doc), '{"a":{"b":"1"}}');
  Check(TryXmlToVariant('<a><b></a>', doc) = xpeWrongEndTag, 'try mismatch');
  CheckEqual(_Safe(doc)^.Count, 0);
  // JsonToXml() reverse direction: no '@name'/'#text' mapping by default
  CheckEqual(JsonToXml('{"a":"hello"}', ''), '<a>hello</a>');
  CheckEqual(JsonToXml('{"a":{"b":"1"}}', ''), '<a><b>1</b></a>');
  CheckEqual(JsonToXml('{"a":{"@d":"x","#text":"t"}}', ''),
    '<a><@d>x</@d><#text>t</#text></a>');
  // jxoAttribute/jxoText follow the very same conventions as XmlToVariant()
  CheckEqual(JsonToXml('{"a":{"@d":"x"}}', '', '', JXO_ENABLED), '<a d="x"></a>');
  CheckEqual(JsonToXml('{"a":{"@d":"x","#text":"t"}}', '', '', JXO_ENABLED),
    '<a d="x">t</a>');
  CheckEqual(JsonToXml('{"a":{"@x":"1","@y":"2","b":"3"}}', '', '', JXO_ENABLED),
    '<a x="1" y="2"><b>3</b></a>');
  CheckEqual(JsonToXml('{"a":{"@d":1}}', '', '', JXO_ENABLED), '<a d="1"></a>');
  CheckEqual(JsonToXml('{"e":{"@xmlns:s":"u","b":"x"}}', '', '', JXO_ENABLED),
    '<e xmlns:s="u"><b>x</b></e>');
  // attribute values and text are XML-escaped as expected
  CheckEqual(JsonToXml('{"a":{"@d":"a<b&c\"d"}}', '', '', JXO_ENABLED),
    '<a d="a&lt;b&amp;c&quot;d"></a>');
  // '#text' may appear after the sub-elements, as XmlToVariant() generates it
  CheckEqual(JsonToXml('{"a":{"b":"","#text":"pre post"}}', '', '', JXO_ENABLED),
    '<a><b></b>pre post</a>');
  // array items may have their own attributes
  CheckEqual(JsonToXml('{"item":[{"@id":"1"},{"@id":"2"}]}', '', '', JXO_ENABLED),
    '<item id="1"></item><item id="2"></item>');
  // XmlToJson() then JsonToXml() should round-trip the original XML content
  CheckEqual(JsonToXml(XmlToJson('<a d="x"/>'), '', '', JXO_ENABLED), '<a d="x"></a>');
  CheckEqual(JsonToXml(XmlToJson('<a><b>1</b><b>2</b><c d="x">t</c></a>'),
    '', '', JXO_ENABLED), '<a><b>1</b><b>2</b><c d="x">t</c></a>');
  CheckEqual(JsonToXml(XmlToJson('<a><b i="1">x</b><b i="2">y</b></a>'),
    '', '', JXO_ENABLED), '<a><b i="1">x</b><b i="2">y</b></a>');
  // VariantToXml() applies the same conventions, straight from the DOM
  CheckEqual(VariantToXml(_Json('{"a":{"b":"1"}}'), ''), '<a><b>1</b></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x"}}'), ''), '<a d="x"></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x","#text":"t"}}'), ''),
    '<a d="x">t</a>');
  CheckEqual(VariantToXml(_Json('{"a":{"@x":"1","@y":"2","b":"3"}}'), ''),
    '<a x="1" y="2"><b>3</b></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"a<b&c\"d"}}'), ''),
    '<a d="a&lt;b&amp;c&quot;d"></a>');
  CheckEqual(VariantToXml(_Json('{"item":[{"@id":"1"},{"@id":"2"}]}'), ''),
    '<item id="1"></item><item id="2"></item>');
  // unlike JsonToXml(), the whole object is available: '@name' fields may
  // appear after the content fields and are still written as attributes
  CheckEqual(VariantToXml(_Json('{"a":{"b":"1","@d":"x"}}'), ''),
    '<a d="x"><b>1</b></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x","#text":"t"}}'), '', '', []),
    '<a><@d>x</@d><#text>t</#text></a>');
  CheckEqual(VariantToXml(_Json('{"a":"1"}'), '', '<c>'), '<c><a>1</a></c>');
  // XmlToVariant() then VariantToXml() should round-trip the XML content
  mormot.core.fmt.XmlToVariant('<a><b>1</b><b>2</b><c d="x">t</c></a>', doc);
  CheckEqual(VariantToXml(doc, ''), '<a><b>1</b><b>2</b><c d="x">t</c></a>');
  mormot.core.fmt.XmlToVariant('<a><b i="1">x</b><b i="2">y</b></a>', doc);
  CheckEqual(VariantToXml(doc, ''), '<a><b i="1">x</b><b i="2">y</b></a>');
  // a void document is an element with no content - and never JSON text
  CheckEqual(VariantToXml(_Json('{"a":{}}'), ''), '<a></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"b":{}}}'), ''), '<a><b></b></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x","b":{}}}'), ''),
    '<a d="x"><b></b></a>');
  CheckEqual(VariantToXml(_Json('{"a":{}}'), '', '', []), '<a></a>');
  // a void array writes no element at all, as JsonToXml() does
  CheckEqual(VariantToXml(_Json('{"a":[]}'), ''), '');
  CheckEqual(JsonToXml('{"a":[]}', '', '', JXO_ENABLED), '');
  CheckEqual(VariantToXml(_Json('{}'), ''), '');
  CheckEqual(JsonToXml('{"a":{"b":{}}}', '', '', JXO_ENABLED), '<a><b></b></a>');
  // independently bound the recursive JSON-to-XML conversion to 501 containers
  deep := '1';
  for i := 1 to 501 do
    deep := Join(['{"a":', deep, '}']);
  xml := JsonToXml(deep, '');
  CheckHash(xml, $189D2B97, 'xml deep');
  CheckEqual(length(xml), 501 * 7 + 1, '501 objects');
  CheckEqual(JsonToXml('{"a":' + deep + '}', 'header', '<root>'), '',
    '502 objects'); // no partial XML, not even a header
  deep := RawUtf8OfChar('[', 501) + '1' + RawUtf8OfChar(']', 501);
  CheckEqual(length(JsonToXml(deep, '')), 501 * 7 + 1, '501 arrays');
  CheckEqual(JsonToXml('[' + deep + ']', 'header'), '', '502 arrays');
  CheckEqual(JsonToXml('{"a":' + deep + '}', 'header'), '', 'mixed depth');
  CheckEqual(JsonToXml('{"a":{"#text":' + deep + '}}', 'header', '', JXO_ENABLED),
    '', 'nested text');
  CheckEqual(JsonToXml('{"a":{"@skip":[' + deep + ']}}', 'header', '', JXO_ENABLED),
    '', 'invalid skipped attribute');
  // jxoSelfClosed writes '<name/>' for elements with no text nor sub-element
  CheckEqual(JsonToXml('{"a":""}', '', '', JXO_SHORT), '<a/>');
  CheckEqual(JsonToXml('{"a":null}', '', '', JXO_SHORT), '<a/>');
  CheckEqual(JsonToXml('{"a":{}}', '', '', JXO_SHORT), '<a/>');
  CheckEqual(JsonToXml('{"a":{"@d":"x"}}', '', '', JXO_SHORT), '<a d="x"/>');
  CheckEqual(JsonToXml('{"a":{"@d":"x","#text":""}}', '', '', JXO_SHORT),
    '<a d="x"/>');
  CheckEqual(JsonToXml('{"a":{"b":"","c":"1"}}', '', '', JXO_SHORT),
    '<a><b/><c>1</c></a>');
  CheckEqual(JsonToXml('{"item":[{"@id":"1"},{"@id":"2"}]}', '', '', JXO_SHORT),
    '<item id="1"/><item id="2"/>');
  CheckEqual(JsonToXml('{"a":["",""]}', '', '', JXO_SHORT), '<a/><a/>');
  CheckEqual(JsonToXml('["",""]', '', '', JXO_SHORT), '<0/><1/>');
  // non-void elements are not affected by jxoSelfClosed
  CheckEqual(JsonToXml('{"a":{"@d":"x","#text":"t"}}', '', '', JXO_SHORT),
    '<a d="x">t</a>');
  CheckEqual(JsonToXml('{"a":{"b":"","#text":"pre post"}}', '', '', JXO_SHORT),
    '<a><b/>pre post</a>');
  CheckEqual(JsonToXml('{"a":{"b":"1"}}', '', '', JXO_SHORT), '<a><b>1</b></a>');
  CheckEqual(JsonToXml('{"a":{"@d":"x"}}', '', '', [jxoSelfClosed]),
    '<a><@d>x</@d></a>');
  // VariantToXml() supports jxoSelfClosed the very same way
  CheckEqual(VariantToXml(_Json('{"a":""}'), '', '', JXO_SHORT), '<a/>');
  CheckEqual(VariantToXml(_Json('{"a":null}'), '', '', JXO_SHORT), '<a/>');
  CheckEqual(VariantToXml(_Json('{"a":{}}'), '', '', JXO_SHORT), '<a/>');
  CheckEqual(VariantToXml(_Json('{"a":[]}'), '', '', JXO_SHORT), '');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x"}}'), '', '', JXO_SHORT),
    '<a d="x"/>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x","#text":""}}'), '', '', JXO_SHORT),
    '<a d="x"/>');
  CheckEqual(VariantToXml(_Json('{"a":{"b":"","c":"1"}}'), '', '', JXO_SHORT),
    '<a><b/><c>1</c></a>');
  CheckEqual(VariantToXml(_Json('{"a":{"b":"","@d":"x"}}'), '', '', JXO_SHORT),
    '<a d="x"><b/></a>');
  CheckEqual(VariantToXml(_Json('{"item":[{"@id":"1"},{"@id":"2"}]}'), '', '',
    JXO_SHORT), '<item id="1"/><item id="2"/>');
  CheckEqual(VariantToXml(_Json('{"a":{"@d":"x","#text":"t"}}'), '', '', JXO_SHORT),
    '<a d="x">t</a>');
  CheckEqual(VariantToXml(_Json('{"a":{"b":{"c":{"@d":"x"}}}}'), '', '', JXO_SHORT),
    '<a><b><c d="x"/></b></a>');
  // both forms are read back as the very same content
  CheckEqual(XmlToJson(JsonToXml('{"a":{"@d":"x"}}', '', '', JXO_SHORT)),
    '{"a":{"@d":"x"}}');
  CheckEqual(XmlToJson(VariantToXml(_Json('{"a":{"@d":"x"}}'), '', '', JXO_SHORT)),
    '{"a":{"@d":"x"}}');
  CheckEqual(JsonToXml(XmlToJson('<a d="x"/>'), '', '', JXO_SHORT), '<a d="x"/>');
end;

procedure TTestCoreProcess.XmlParserConsume;
const
  _XML: RawUtf8 = '<root>' +
                    '<header>' +
                      '<version>2.4</version>' +
                      '<author>Some rodent</author>' +
                      '<catalog>Trap for Next(''catalog'')</catalog>' +
                    '</header>' +
                    '<catalog>' +
                      '<book id="1">' +
                        '<title>mORMot</title>' +
                        '<comment lng="en">Nice species</comment>' +
                        '<price>42</price>' +
                      '</book>' +
                      '<ignore>nothing</ignore>'+
                      '<book id="2">' +
                        '<title>Delphi</title>' +
                        '<price>99</price>' +
                      '</book>' +
                      '<pending />' +
                    '</catalog>' +
                    '<footer>done</footer>' +
                  '</root>';
var
  x: TXmlParser;
  title, json, footer: RawUtf8;
  header, comment, book, doc, catalog: TDocVariantData;
  price: currency;
  n, id: integer;
begin
  // the natural way using the hybrix SAX/DOM mode via Find/Consume
  n := 0;
  if x.Init(_XML).Find('/root/catalog') then
    while x.Consume('book', book) do
    begin
      id      := book.I['@id'];
      title   := book.U['title'];
      price   := book.Value['price'];
      comment := book.O['comment']^;
      Check((id = 1) or (id = 2), 'id');
      Check((title = 'mORMot') or (title = 'Delphi'), 'title1');
      Check((price = 42) or (price = 99), 'price');
      if id = 1 then
        CheckEqual(comment.ToJson, '{"@lng":"en","#text":"Nice species"}')
      else
        CheckEqual(comment.Count, 0, 'comment');
      inc(n);
      CheckEqual(id, n);
    end;
  CheckEqual(n, 2, 'books');
  Check(x.Kind = xtElementEnd, 'after Consume(book)');
  Check(x.Name.Equal('catalog'), '</catalog>');
  Check(x.Find('/root/header'));
  Check(x.Kind = xtElementStart, 'find1');
  Check(x.Consume(header), 'consume(header)');
  Check(x.Kind = xtElementEnd, 'after consume(header)');
  json := header.ToJson;
  CheckEqual(json, '{"version":"2.4","author":"Some rodent",' +
    '"catalog":"Trap for Next(''catalog'')"}');
  Check(x.Rewind.Find('root'));
  Check(x.Find('header'));
  Check(x.Consume(header));
  CheckEqual(header.ToJson, json);
  Check(x.Rewind.Find('root/header'));
  Check(x.Consume(header));
  CheckEqual(header.ToJson, json);
  Check(not x.Find('root/header'));
  Check(not x.Consume(header));
  CheckNotEqual(header.ToJson, json);
  Check(not x.Find('/root/hEader'));
  Check(not x.Find('/roo/header'));
  Check(x.Find('/root/footer'));
  Check(x.Kind = xtElementStart, 'find2');
  CheckNotEqual(footer, 'done');
  Check(x.ConsumeText(footer));
  CheckEqual(footer, 'done');
  Check(x.Kind = xtElementEnd, 'after consumetext(title)');
  footer := '';
  Check(x.Find('/root/footer'));
  Check(x.ConsumeText(footer));
  CheckEqual(footer, 'done');
  Check(x.Find('/root/catalog'));
  Check(x.Consume(book));
  CheckEqual(book.ToJson,
    '{"book":[{"@id":"1","title":"mORMot","comment":{"@lng":"en","#text":"Nice' +
    ' species"},"price":"42"},{"@id":"2","title":"Delphi","price":"99"}],"igno' +
    're":"nothing","pending":""}');
  catalog.InitFast;
  x.Rewind;
  while x.Find('//catalog') do
  begin
    Check(x.Consume(doc));
    catalog.AddItem(doc);
  end;
  CheckEqual(catalog.ToJson,
   '[{"#text":"Trap for Next(''catalog'')"},{"book":[{"@id":"1","title":"mORM' +
   'ot","comment":{"@lng":"en","#text":"Nice species"},"price":"42"},{"@id":"' +
   '2","title":"Delphi","price":"99"}],"ignore":"nothing","pending":""}]');
  Check(not x.Rewind.Find('//katalog'));
  // Structured Streaming search with Find/ForEach
  Check(x.Find('/root/catalog'));
  x.Save;
  x.Save;
  n := 0;
  while x.ForEach('book', 0) do
    if x.Find('title') and
       x.ConsumeText(title) then
    begin
      Check((title = 'mORMot') or (title = 'Delphi'), 'title2');
      inc(n);
    end;
  CheckEqual(n, 2);
  x.Restore; // back to x.Find('/root/catalog'))
  n := 0;
  while x.Next('book') do
  begin
    if x.GetU('title', title) then
    begin
      Check((title = 'mORMot') or (title = 'Delphi'), 'title2');
      inc(n);
    end;
    x.Skip;
  end;
  CheckEqual(n, 2);
  x.Restore; // back to x.Find('/root/catalog'))
  n := 0;
  while x.ForEach('book', 0) do
    if x.GetU('title', title) then
    begin
      Check((title = 'mORMot') or (title = 'Delphi'), 'title2');
      inc(n);
    end;
  CheckEqual(n, 2);
  x.Init('<r><c>trap</c><c><i>1</i></c></r>');
  while x.Find('//c') do
  begin
    x.Consume(doc);
    dec(n);
  end;
  CheckEqual(n, 0);
end;

{ relational table export regression tests }

type
  // own copies of callback data, whose lifetime is otherwise limited to the call
  TTableTestData = record
    Info: TTableInfo;
    Rows: array of TTableRow;
  end;

  TTableTestWriter = class
  public
    Tables: array of TTableTestData;
    Events: RawUtf8;
    Active: PtrInt;
    Invalid: boolean;
    RaiseEnabled: boolean;
    RaiseMemory: boolean;
    RaiseAt: TTableWriteEvent;
    procedure Clear;
    procedure WriteTable(Event: TTableWriteEvent;
      const Table: TTableInfo; Row: PTableRow);
  end;

procedure TTableTestWriter.Clear;
begin
  Tables := nil;
  Events := '';
  Active := -1;
  Invalid := false;
  RaiseEnabled := false;
  RaiseMemory := false;
end;

procedure TTableTestWriter.WriteTable(Event: TTableWriteEvent;
  const Table: TTableInfo; Row: PTableRow);
var
  n: PtrInt;
begin
  if RaiseEnabled and
     (Event = RaiseAt) then
    if RaiseMemory then
      OutOfMemoryError // use the RTL-owned preallocated exception
    else
      raise ESynLogSilent.Create('table test output failure');
  case Event of
    tweBegin:
      begin
        Invalid := Invalid or (Active <> -1) or (Row <> nil);
        Active := length(Tables);
        SetLength(Tables, Active + 1);
        Tables[Active].Info := Table;
        Tables[Active].Info.Columns := copy(Table.Columns, 0,
          length(Table.Columns));
        Append(Events, ['B(', Table.Name, ')']);
      end;
    tweRow:
      begin
        if (Active < 0) or
           (Row = nil) then
        begin
          Invalid := true;
          exit;
        end;
        Invalid := Invalid or (Table.Name <> Tables[Active].Info.Name) or
          (length(Row^.Values) <> length(Table.Columns));
        n := length(Tables[Active].Rows);
        SetLength(Tables[Active].Rows, n + 1);
        // retain the managed array: the exporter must preserve this snapshot
        Tables[Active].Rows[n] := Row^;
        Append(Events, 'R');
      end;
    tweEnd:
      begin
        if Active < 0 then
          Invalid := true
        else
          Invalid := Invalid or (Row <> nil) or
            (Table.Name <> Tables[Active].Info.Name);
        Append(Events, 'E');
        Active := -1;
      end;
  end;
end;

procedure TTestCoreProcess._Tables;
var
  sink: TTableTestWriter;

  procedure OneCsv(const Json, Expected: RawUtf8;
    ExpectedResult: TTableResult = tbrSuccess;
    Options: TTableOptions = TABLE_DEFAULT);
  var
    csv: TTextPairs;
    info: RawUtf8;
    res: TTableResult;
  begin
    SetLength(csv, 1);
    csv[0].Name := 'old';
    csv[0].Value := 'old';
    info := 'old';
    res := JsonToCsv(Json, csv, info, Options);
    CheckEqual(ord(res), ord(ExpectedResult), Json);
    if CheckFailed(length(csv) = 1, 'one csv') then
      exit;
    CheckEqual(csv[0].Name, 'root', 'logical name, without .csv');
    CheckEqual(csv[0].Value, Expected, Json);
    if ExpectedResult = tbrSuccess then
      CheckEqual(info, '', 'no stale diagnostics')
    else
      Check(info <> '', 'remarks');
  end;

  procedure OneMd(const Json, Expected: RawUtf8;
    Options: TTableOptions = TABLE_DEFAULT);
  var
    md, info: RawUtf8;
  begin
    md := 'old';
    info := 'old';
    CheckUtf8(JsonToMd(Json, md, info, Options, 'root',
      ttfMarkdownPipe) = tbrSuccess, Json);
    CheckEqual(md, Expected, Json);
    CheckEqual(info, '');
  end;

  procedure FailJson(const Json: RawUtf8;
    Expected: TTableResult = tbrInvalidJson;
    Options: TTableOptions = TABLE_DEFAULT);
  var
    csv: TTextPairs;
    md, info: RawUtf8;
  begin
    SetLength(csv, 1);
    csv[0].Name := 'old';
    csv[0].Value := 'old';
    info := '';
    CheckEqual(ord(JsonToCsv(Json, csv, info, Options)), ord(Expected), Json);
    CheckEqual(length(csv), 0, 'no partial csv on failure');
    Check(info <> '', 'csv error context');
    md := 'old';
    info := '';
    CheckEqual(ord(JsonToMd(Json, md, info, Options)), ord(Expected), Json);
    CheckEqual(md, '', 'no partial markdown on failure');
    Check(info <> '', 'markdown error context');
    sink.Clear;
    info := '';
    CheckEqual(ord(JsonToTables(Json, sink.WriteTable, info, Options)),
      ord(Expected), Json);
    CheckEqual(sink.Events, '', 'no callback on schema/input error');
    Check(info <> '', 'callback error context');
  end;

  procedure FailVariant(const Doc: variant;
    Expected: TTableResult = tbrInvalidData;
    Options: TTableOptions = TABLE_DEFAULT);
  var
    csv: TTextPairs;
    md, info: RawUtf8;
  begin
    SetLength(csv, 1);
    csv[0].Value := 'old';
    CheckEqual(ord(VariantToCsv(Doc, csv, info, Options)), ord(Expected));
    CheckEqual(length(csv), 0, 'no partial variant csv');
    Check(info <> '', 'variant csv error context');
    md := 'old';
    CheckEqual(ord(VariantToMd(Doc, md, info, Options)), ord(Expected));
    CheckEqual(md, '', 'no partial variant markdown');
    Check(info <> '', 'variant markdown error context');
    sink.Clear;
    CheckEqual(ord(VariantToTables(Doc, sink.WriteTable, info, Options)),
      ord(Expected));
    CheckEqual(sink.Events, '', 'no callback on schema error');
  end;

  procedure Parity(const Json: RawUtf8;
    Options: TTableOptions = TABLE_DEFAULT);
  var
    doc, alias: variant;
    c1, c2: TTextPairs;
    m1, m2, i1, i2, before: RawUtf8;
    r1, r2: TTableResult;
    i: PtrInt;
  begin
    if CheckFailed(VariantLoadJson(doc, Json, @JSON_TABLE, true),
       'native JSON decoding') then
      exit;
    alias := doc;
    before := VariantSaveJson(doc);
    r1 := JsonToCsv(Json, c1, i1, Options);
    r2 := VariantToCsv(doc, c2, i2, Options);
    CheckEqual(ord(r1), ord(r2), 'json/variant csv result');
    CheckEqual(i1, i2, 'json/variant csv diagnostics');
    if Check(length(c1) = length(c2), 'json/variant csv count') then
      for i := 0 to high(c1) do
      begin
        CheckEqual(c1[i].Name, c2[i].Name);
        CheckEqual(c1[i].Value, c2[i].Value);
      end;
    r1 := JsonToMd(Json, m1, i1, Options);
    r2 := VariantToMd(doc, m2, i2, Options);
    CheckEqual(ord(r1), ord(r2), 'json/variant markdown result');
    CheckEqual(m1, m2, 'json/variant markdown');
    CheckEqual(i1, i2, 'json/variant markdown diagnostics');
    CheckEqual(VariantSaveJson(doc), before, 'input is read only');
    CheckEqual(VariantSaveJson(alias), before, 'shared input is read only');
  end;

  procedure Flat;
  var
    doc: variant;
    dv: TSynVarData absolute doc;
    csv: TTextPairs;
    info: RawUtf8;
  begin
    OneCsv('[{"name":"John","age":42},{"name":"Jane","age":39}]',
      '__rowid,name,age'#10'1,John,42'#10'2,Jane,39'#10);
    OneCsv('{"name":"John","age":42}',
      '__rowid,name,age'#10'1,John,42'#10);
    OneCsv('[{"b":2,"a":1},{"a":3,"b":4}]',
      '__rowid,b,a'#10'1,2,1'#10'2,4,3'#10);
    OneCsv('[1,2,3]', '__rowid,value'#10'1,1'#10'2,2'#10'3,3'#10);
    OneCsv('[true,false]', '__rowid,value'#10'1,true'#10'2,false'#10);
    OneCsv('["a","b"]', '__rowid,value'#10'1,a'#10'2,b'#10);
    OneCsv('42', '__rowid,value'#10'1,42'#10);
    OneCsv('true', '__rowid,value'#10'1,true'#10);
    OneCsv('"hello"', '__rowid,value'#10'1,hello'#10);
    OneCsv('null', '__rowid,value'#10'1,'#10);
    OneCsv('null', '__rowid,value'#10'1,null'#10,
      tbrSuccess, [tboNullAsText]);
    OneCsv('[]', '__rowid,value'#10);
    OneCsv('{}', '__rowid'#10'1'#10);
    OneCsv('[{},{}]', '__rowid'#10'1'#10'2'#10);
    OneCsv('{"a":{"b":1,"c":{"d":2}},"e":3}',
      '__rowid,a.b,a.c.d,e'#10'1,1,2,3'#10);
    OneCsv('[{"n":null},{"n":2}]', '__rowid,n'#10'1,'#10'2,2'#10);
    OneCsv('[1,null,2]', '__rowid,value'#10'1,1'#10'2,'#10'3,2'#10);
    OneCsv('[1,null,2]', '__rowid,value'#10'1,1'#10'2,null'#10'3,2'#10,
      tbrSuccess, [tboNullAsText]);
    OneCsv('[{"Name":1,"name":2}]', '__rowid,Name,name'#10'1,1,2'#10);
    // the existing decoder uses Currency, whose writer retains two decimals
    OneCsv('[1,2.5]', '__rowid,value'#10'1,1'#10'2,2.50'#10);
    OneCsv('[1,2.5]', '__rowid,value'#10'1,1'#10'2,2.50'#10,
      tbrSuccess, TABLE_STRICT);
    OneCsv('[null,1]', '__rowid,__index,value'#10'1,0,'#10'2,1,1'#10,
      tbrSuccess, [tboKeepArrayIndex]);
    OneCsv('{"n":1}', '__rowid,n'#10'1,1'#10,
      tbrSuccess, [tboKeepArrayIndex]);
    OneMd('[{"name":"John"},{"name":"Jane"}]',
      '## root'#10#10 +
      '| __rowid | name |'#10 +
      '| --- | --- |'#10 +
      '| 1 | John |'#10 +
      '| 2 | Jane |'#10#10);
    OneMd('[]', '## root'#10#10 +
      '| __rowid | value |'#10'| --- | --- |'#10#10);
    OneMd('{}', '## root'#10#10 +
      '| __rowid |'#10'| --- |'#10'| 1 |'#10#10);
    // scalar Variant entry points do not need a document wrapper
    doc := 42;
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,42'#10);
    doc := Null;
    Check(VariantToCsv(doc, csv, info, [tboNullAsText]) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,null'#10);
    dv.VType := varEmpty;
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,'#10);
    Check(VariantToCsv(doc, csv, info, [tboNullAsText]) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,null'#10);
    dv.VType := varInt64;
    dv.VInt64 := high(Int64);
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,9223372036854775807'#10);
    dv.VType := varInt64;
    dv.VInt64 := low(Int64);
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,-9223372036854775808'#10);
    dv.VType := varDouble;
    dv.VDouble := 2.5;
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,2.5'#10);
    doc := VarFromDateTime(EncodeDate(2024, 1, 2) + EncodeTime(3, 4, 5, 0));
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,2024-01-02T03:04:05'#10);
    Parity('[{"Name":1,"name":2,"child":{"value":3}}]');
    Parity('[{"a":1},{"a":2,"b":3}]');
    Parity('[{"a":null},{"a":2}]', [tboNullAsText]);
  end;

  procedure Relations;
  const
    JSON: RawUtf8 =
      '[{"name":"A","orders":[{"sku":"X","tags":["red","big"]},' +
      '{"sku":"Y","tags":[]}],"phones":["111","222"]},' +
      '{"name":"B","orders":[{"sku":"Z","tags":["blue"]}],' +
      '"phones":["333"]}]';
  var
    csv: TTextPairs;
    info, md: RawUtf8;
  begin
    Check(JsonToCsv(JSON, csv, info) = tbrSuccess, 'relations');
    if CheckFailed(length(csv) = 4, 'four tables') then
      exit;
    CheckEqual(csv[0].Name, 'root');
    CheckEqual(csv[0].Value, '__rowid,name'#10'1,A'#10'2,B'#10);
    CheckEqual(csv[1].Name, 'root.orders');
    CheckEqual(csv[1].Value,
      '__rowid,__parentid,sku'#10'1,1,X'#10'2,1,Y'#10'3,2,Z'#10);
    CheckEqual(csv[2].Name, 'root.orders.tags');
    CheckEqual(csv[2].Value,
      '__rowid,__parentid,value'#10'1,1,red'#10'2,1,big'#10'3,3,blue'#10);
    CheckEqual(csv[3].Name, 'root.phones');
    CheckEqual(csv[3].Value,
      '__rowid,__parentid,value'#10'1,1,111'#10'2,1,222'#10'3,2,333'#10);
    sink.Clear;
    Check(JsonToTables(JSON, sink.WriteTable, info) = tbrSuccess);
    Check(not sink.Invalid, 'callback arguments');
    CheckEqual(sink.Active, -1);
    CheckEqual(sink.Events,
      'B(root)RREB(root.orders)RRREB(root.orders.tags)RRREB(root.phones)RRRE');
    if CheckFailed(length(sink.Tables) = 4) then
      exit;
    CheckEqual(sink.Tables[0].Info.Path, '$');
    CheckEqual(sink.Tables[0].Info.ParentName, '');
    CheckEqual(sink.Tables[1].Info.Path, '$[].orders');
    CheckEqual(sink.Tables[1].Info.ParentName, 'root');
    CheckEqual(sink.Tables[2].Info.Path, '$[].orders[].tags');
    CheckEqual(sink.Tables[2].Info.ParentName, 'root.orders');
    if Check(length(sink.Tables[1].Info.Columns) = 1) then
      CheckEqual(sink.Tables[1].Info.Columns[0], 'sku');
    if CheckFailed((length(sink.Tables[2].Rows) = 3) and
                  (length(sink.Tables[3].Rows) = 3)) then
      exit;
    CheckEqual(sink.Tables[2].Rows[2].ID, 3);
    CheckEqual(sink.Tables[2].Rows[2].ParentID, 3);
    CheckEqual(sink.Tables[3].Rows[2].ParentID, 2);
    // indexes are local to each parent array; generated IDs are per table
    Check(JsonToCsv(JSON, csv, info, [tboKeepArrayIndex]) = tbrSuccess);
    if CheckFailed(length(csv) = 4) then
      exit;
    CheckEqual(csv[0].Value,
      '__rowid,__index,name'#10'1,0,A'#10'2,1,B'#10);
    CheckEqual(csv[1].Value,
      '__rowid,__parentid,__index,sku'#10'1,1,0,X'#10'2,1,1,Y'#10'3,2,0,Z'#10);
    CheckEqual(csv[2].Value,
      '__rowid,__parentid,__index,value'#10 +
      '1,1,0,red'#10'2,1,1,big'#10'3,3,0,blue'#10);
    // an empty child is represented by a header, without a fictitious row
    Check(JsonToCsv('{"list":[]}', csv, info) = tbrSuccess);
    if Check(length(csv) = 2) then
    begin
      CheckEqual(csv[0].Value, '__rowid'#10'1'#10);
      CheckEqual(csv[1].Value, '__rowid,__parentid,value'#10);
    end;
    sink.Clear;
    Check(JsonToTables('{"a":{"list":[1]}}', sink.WriteTable, info) =
      tbrSuccess);
    if Check(length(sink.Tables) = 2) then
    begin
      CheckEqual(sink.Tables[1].Info.Name, 'root.a.list');
      CheckEqual(sink.Tables[1].Info.Path, '$.a.list');
      CheckEqual(sink.Tables[1].Info.ParentName, 'root');
      CheckEqual(sink.Tables[1].Rows[0].ParentID, 1);
    end;
    // child Markdown has the same parent link as CSV
    Check(JsonToMd('{"items":[1]}', md, info, TABLE_DEFAULT, 'root',
      ttfMarkdownPipe) = tbrSuccess);
    CheckEqual(md, '## root'#10#10 +
      '| __rowid |'#10'| --- |'#10'| 1 |'#10#10 +
      '## root\.items'#10#10 +
      '| __rowid | __parentid | value |'#10 +
      '| --- | --- | --- |'#10'| 1 | 1 | 1 |'#10#10);
    Parity(JSON);
    Parity(JSON, [tboKeepArrayIndex]);
  end;

  procedure Schemas;
  var
    doc: variant;
    d: double;
    c: currency;
    csv: TTextPairs;
    info, before: RawUtf8;
  begin
    OneCsv('[{"a":1},{"a":2,"b":3}]',
      '__rowid,a,b'#10'1,1,'#10'2,2,3'#10, tbrSuccessWithRemarks);
    OneCsv('[{"a":1,"b":2},{"a":3}]',
      '__rowid,a,b'#10'1,1,2'#10'2,3,'#10, tbrSuccessWithRemarks);
    OneCsv('[{"a":null},{"b":2}]',
      '__rowid,a,b'#10'1,null,'#10'2,,2'#10,
      tbrSuccessWithRemarks, [tboNullAsText]);
    OneCsv('[{"a":1},{"a":2,"b":3}]',
      '__rowid,a'#10'1,1'#10'2,2'#10,
      tbrSuccessWithRemarks, [tboFirstRowFields]);
    OneCsv('[{"a":1,"b":2},{"a":3}]',
      '__rowid,a,b'#10'1,1,2'#10'2,3,'#10,
      tbrSuccessWithRemarks, [tboFirstRowFields]);
    OneCsv('[{"a":1},{"a":"two"}]',
      '__rowid,a'#10'1,1'#10'2,two'#10);
    OneCsv('[1,"two",false]',
      '__rowid,value'#10'1,1'#10'2,two'#10'3,false'#10);
    FailJson('[{"a":1},{"a":2,"b":3}]', tbrInvalidData,
      [tboStrictFields]);
    FailJson('[{"a":1,"b":2},{"a":3}]', tbrInvalidData,
      [tboStrictFields]);
    FailJson('[{"a":1},{"a":2,"b":3}]', tbrInvalidData,
      [tboFirstRowFields, tboStrictFields]);
    FailJson('[{"a":1},{"a":"two"}]', tbrInvalidData,
      [tboStrictTypes]);
    FailJson('[1,"two"]', tbrInvalidData, [tboStrictTypes]);
    FailJson('[1,true]', tbrInvalidData, [tboStrictTypes]);
    d := 2.5;
    c := 3.25;
    doc := _ArrFast([1, d, c]);
    Check(VariantToCsv(doc, csv, info, [tboStrictTypes]) = tbrSuccess,
      'native numeric Variant kinds are compatible');
    doc := _ArrFast([VarFromDateTime(EncodeDate(2024, 1, 2)), 'plain text']);
    Check(VariantToCsv(doc, csv, info, [tboStrictTypes]) = tbrSuccess,
      'dates and strings use text cells');
    // nullable fields keep the shape and non-null type of their other rows
    OneCsv('[{"a":null},{"a":1}]', '__rowid,a'#10'1,'#10'2,1'#10,
      tbrSuccess, TABLE_STRICT);
    OneCsv('[{"a":null},{"a":{"b":1}}]',
      '__rowid,a.b'#10'1,'#10'2,1'#10);
    OneCsv('[{"a":null},{"a":{"b":1}}]',
      '__rowid,a.b'#10'1,'#10'2,1'#10,
      tbrSuccess, [tboNullAsText]);
    OneCsv('[{"a":null},{"a":{"b":1}}]',
      '__rowid,a.b'#10'1,'#10'2,1'#10,
      tbrSuccess, TABLE_STRICT);
    FailJson('[{"a":1},{"a":{"b":2}}]', tbrInvalidData);
    FailJson('[{"a":[1]},{"a":2}]', tbrInvalidData);
    FailJson('[{"a":{"b":1}},{"a":[2]}]', tbrInvalidData);
    // late child columns are discovered across all parents of that table
    Check(JsonToCsv('[{"items":[{"a":1}]},' +
      '{"items":[{"a":2,"b":3}]}]', csv, info) =
      tbrSuccessWithRemarks);
    if Check(length(csv) = 2) then
      CheckEqual(csv[1].Value,
        '__rowid,__parentid,a,b'#10'1,1,1,'#10'2,2,2,3'#10);
    Check(info <> '');
    FailJson('[{"items":[{"a":1}]},' +
      '{"items":[{"a":2,"b":3}]}]', tbrInvalidData, TABLE_STRICT);
    FailJson('[{"a":1},2]', tbrInvalidData);
    FailJson('[null,{"a":1}]', tbrInvalidData);
    FailJson('[[1],[2]]', tbrInvalidData);
    OneCsv('[{"a":1},2]',
      '__rowid,value'#10'1,"{""a"":1}"'#10'2,2'#10,
      tbrSuccessWithRemarks, [tboMixedAsJson]);
    OneCsv('[null,{"a":1}]',
      '__rowid,value'#10'1,'#10'2,"{""a"":1}"'#10,
      tbrSuccessWithRemarks, [tboMixedAsJson]);
    OneCsv('[null,{"a":1}]',
      '__rowid,value'#10'1,null'#10'2,"{""a"":1}"'#10,
      tbrSuccessWithRemarks, [tboMixedAsJson, tboNullAsText]);
    OneCsv('[[1,2],[3]]',
      '__rowid,value'#10'1,"[1,2]"'#10'2,[3]'#10,
      tbrSuccessWithRemarks, [tboMixedAsJson]);
    FailJson('[{"a":1},2]', tbrInvalidData,
      [tboMixedAsJson, tboStrictTypes]);
    Parity('[{"a":1},2]', [tboMixedAsJson]);
    Parity('[[1,2],[3]]', [tboMixedAsJson]);
    Parity('[{"a":1},{"a":2,"b":3}]', [tboFirstRowFields]);
    // JSON fallback must be standard even if the document requests extended JSON
    doc := _Json('[{"a":{"b":1}},2]', JSON_FAST_FLOAT +
      [dvoSerializeAsExtendedJson, dvoNameCaseSensitive]);
    before := VariantSaveJson(doc);
    Check(VariantToCsv(doc, csv, info, [tboMixedAsJson]) =
      tbrSuccessWithRemarks);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value,
        '__rowid,value'#10'1,"{""a"":{""b"":1}}"'#10'2,2'#10);
    CheckEqual(VariantSaveJson(doc), before, 'keep source JSON options');
  end;

  procedure Escaping;
  var
    csv: TTextPairs;
    info: RawUtf8;
  begin
    OneCsv('["a,b","a\"b","a\nb","a\rb","a\r\nb",""]',
      '__rowid,value'#10 +
      '1,"a,b"'#10'2,"a""b"'#10'3,"a'#10'b"'#10 +
      '4,"a'#13'b"'#10'5,"a'#13#10'b"'#10'6,'#10);
    OneCsv('{"a,b":1,"a\"b":2}',
      '__rowid,"a,b","a""b"'#10'1,1,2'#10);
    OneCsv('["\u00e9","\u4e2d","\ud83d\ude00"]',
      '__rowid,value'#10'1,' + RawBytes([$c3, $a9]) + #10 +
      '2,' + RawBytes([$e4, $b8, $ad]) + #10 +
      '3,' + RawBytes([$f0, $9f, $98, $80]) + #10);
    OneCsv('{"__rowid":1,"__parentid":2,"__index":3,' +
      '"a.b":4,"a":{"b":5},"a\\b":6,"c[0]":7}',
      '__rowid,\__rowid,\__parentid,\__index,a\.b,a.b,a\\b,c\[0\]'#10 +
      '1,1,2,3,4,5,6,7'#10);
    OneCsv('{"a/b":1,"a\"b":2}',
      '__rowid,a/b,"a""b"'#10'1,1,2'#10);
    OneCsv('{"\u000F":1,"\u001a":2,"\u007F":3,"\\u000f":4}',
      '__rowid,\u000f,\u001a,\u007f,\\u000f'#10'1,1,2,3,4'#10);
    OneCsv('{"\u00e9":1}', '__rowid,' + RawBytes([$c3, $a9]) +
      #10'1,1'#10);
    OneMd('{"value":"a|b\\c\n<&>\"\t*_[x]"}',
      '## root'#10#10 +
      '| __rowid | value |'#10'| --- | --- |'#10 +
      '| 1 | a\|b\\c<br>&lt;&amp;&gt;&quot;&#9;\*\_\[x\] |'#10#10);
    OneMd('["a\nb","a\rb","a\r\nb"]',
      '## root'#10#10 +
      '| __rowid | value |'#10'| --- | --- |'#10 +
      '| 1 | a<br>b |'#10'| 2 | a<br>b |'#10'| 3 | a<br>b |'#10#10);
    Check(JsonToCsv('{"a.b":[1],"a":{"b":[2]}}', csv, info) =
      tbrSuccess, 'table path escaping');
    if Check(length(csv) = 3) then
    begin
      CheckEqual(csv[1].Name, 'root.a\.b');
      CheckEqual(csv[2].Name, 'root.a.b');
    end;
    Check(JsonToCsv('{"\u001A":[1]}', csv, info) = tbrSuccess);
    if Check(length(csv) = 2) then
      CheckEqual(csv[1].Name, 'root.\u001a', 'lowercase escaped table name');
    Check(JsonToCsv('[1]', csv, info, TABLE_DEFAULT, 'root.x') = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Name, 'root\.x');
    Check(JsonToCsv('[1]', csv, info, TABLE_DEFAULT, '') = tbrInvalidData);
    CheckEqual(length(csv), 0);
    Parity('{"__rowid":1,"a.b":2,"a":{"b":3},"a\\b":4}');
  end;

  procedure JsonDecoding;
  begin
    // the wrappers deliberately keep the existing mORMot decoding semantics
    OneCsv('"\x41"', '__rowid,value'#10'1,x41'#10);
    OneCsv('"\u0000"', '__rowid,value'#10'1,?'#10);
    OneCsv('{"":1,"a":2}', '__rowid,a'#10'1,2'#10);
    // unpaired UTF-16 surrogates follow native decoding (#861)
    OneCsv('"\ud800"', '__rowid,value'#10'1,?'#10);
    OneCsv('"\udc00"', '__rowid,value'#10'1,?'#10);
    OneCsv('"\ud800x"', '__rowid,value'#10'1,?x'#10);
    OneCsv('"\udc00x"', '__rowid,value'#10'1,?x'#10);
    OneCsv('{"a":"\ud800","b":1}', '__rowid,a,b'#10'1,?,1'#10);
    // repeated names follow the first occurrence used by native field lookup
    OneCsv('{"a":1,"a":2}', '__rowid,a'#10'1,1'#10);
    OneCsv('{"a":1,"\u0061":2}', '__rowid,a'#10'1,1'#10);
    OneCsv('{"a":1,"a":{"b":2}}', '__rowid,a'#10'1,1'#10);
    OneCsv('{"a\u0000b":1}', '__rowid,a?b'#10'1,1'#10);
    OneCsv('{"value":"a\u0000b"}', '__rowid,value'#10'1,a?b'#10);
    OneCsv('"raw'#10'line"', '__rowid,value'#10'1,"raw'#10'line"'#10);
    Parity('"\ud800\u0041"');
    Parity('{"":1}');
    Parity('[{"a":1},{"a":2,"ignored":{"":3}}]', [tboFirstRowFields]);
    OneCsv(RawBytes([$ef, $bb, $bf]) + '[1]', '__rowid,value'#10'1,1'#10);
  end;

  procedure NativeValues;
  var
    v: variant;
    csv: TTextPairs;
    s, expected, info: RawUtf8;
  begin
    // caller-supplied scalar text is passed through, then escaped for CSV
    s := 'a'#0',"b';
    RawUtf8ToVariant(s, v);
    Check(VariantToCsv(v, csv, info) = tbrSuccess);
    expected := '__rowid,value'#10'1,"a'#0',""b"'#10;
    if Check(length(csv) = 1) then
    begin
      CheckEqual(csv[0].Value, expected);
      CheckEqual(length(csv[0].Value), length(expected));
    end;
    s := RawBytes([$c0, $af]);
    RawUtf8ToVariant(s, v);
    Check(VariantToCsv(v, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,' + s + #10);
    // native Variant arrays are scalar JSON text, not relational child tables
    v := VarArrayOf([1, 2]);
    Check(VariantToCsv(v, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,value'#10'1,"[1,2]"'#10);
    // ignored values do not impose a second validation contract
    v := _ArrFast([_ObjFast(['a', 1]),
      _ObjFast(['a', 2, 'ignored', RawUtf8('a'#0'b')])]);
    Check(VariantToCsv(v, csv, info, [tboFirstRowFields]) =
      tbrSuccessWithRemarks);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,a'#10'1,1'#10'2,2'#10);
    // escaping remains unambiguous for native names containing a NUL
    v := _ObjFast(['a'#0'.b', 1, 'a'#0, _ObjFast(['b', 2])]);
    Check(VariantToCsv(v, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value,
        '__rowid,a\u0000\.b,a\u0000.b'#10'1,1,2'#10);
  end;

  procedure InvalidJson;
  var
    csv: TTextPairs;
    info: RawUtf8;
  begin
    FailJson('');
    FailJson(' '#9#10#13);
    FailJson('{');
    FailJson('[');
    FailJson('{"a":');
    FailJson('{"a":1');
    FailJson('[1');
    FailJson('"unfinished');
    FailJson('{"a" 1}');
    FailJson('{"a":1,}');
    FailJson('[1,]');
    FailJson('[1 2]');
    FailJson('true false');
    FailJson('{} garbage');
    FailJson('{}{}');
    FailJson('[1}');
    FailJson('{"a":1]');
    FailJson('01');
    FailJson('+1');
    FailJson('1.');
    FailJson('1e');
    FailJson('1e+');
    FailJson('NaN');
    FailJson('Infinity');
    FailJson('"\u12"');
    FailJson('"'#0'"');
    FailJson('{}'#0);
    FailJson('"\ud800');
    FailJson('"\udc00');
    FailJson('"\ud800\u12"');
    FailJson('"\ud800\udc0g"');
    FailJson('"' + RawBytes([$c0, $af]) + '"'); // overlong UTF-8
    FailJson('"' + RawBytes([$ed, $a0, $80]) + '"'); // encoded surrogate
    FailJson('"' + RawBytes([$f4, $90, $80, $80]) + '"'); // beyond U+10FFFF
    FailJson('"' + RawBytes([$e2, $82]) + '"'); // truncated UTF-8 sequence
    Check(JsonToCsv('{'#13#10'"a":?}', csv, info) = tbrInvalidJson);
    Check(info <> '', 'CRLF JSON error');
    Check(JsonToCsv('{'#10'"a":?}', csv, info) = tbrInvalidJson);
    Check(info <> '', 'LF JSON error');
  end;

  procedure Depth;
  var
    i: PtrInt;
    json, info, ignored: RawUtf8;
    csv: TTextPairs;
    v: variant;
  begin
    // every object counts, including the root; flattened fields keep the limit
    json := '{"value":1}';
    for i := 2 to TableMaxDepth do
      json := '{"a":' + json + '}';
    Check(JsonToCsv(json, csv, info) = tbrSuccess, 'depth boundary');
    Parity(json);
    json := '{"a":' + json + '}';
    FailJson(json, tbrTooDeep);
    v := _Json(json);
    FailVariant(v, tbrTooDeep);
    // fallback containers use the native JSON writer without a pre-walk
    json := '1';
    for i := 1 to TableMaxDepth do
      json := '[' + json + ']';
    Check(JsonToCsv(json, csv, info, [tboMixedAsJson]) =
      tbrSuccessWithRemarks, 'nested arrays at the limit');
    Check(JsonToCsv('[' + json + ']', csv, info, [tboMixedAsJson]) =
      tbrSuccessWithRemarks, 'native fallback beyond table depth');
    // ignored fields are not traversed by the table exporter
    ignored := '1';
    for i := 3 to TableMaxDepth do
      ignored := '{"a":' + ignored + '}';
    json := '[{"a":1},{"a":2,"ignored":' + ignored + '}]';
    Check(JsonToCsv(json, csv, info, [tboFirstRowFields]) =
      tbrSuccessWithRemarks, 'ignored depth boundary');
    json := '[{"a":1},{"a":2,"ignored":{"a":' + ignored + '}}]';
    Check(JsonToCsv(json, csv, info, [tboFirstRowFields]) =
      tbrSuccessWithRemarks, 'ignored content does not affect table depth');
    // structural characters inside strings are not nesting
    json := '"';
    for i := 1 to TableMaxDepth * 2 do
      Append(json, '[{');
    Append(json, '"');
    Check(JsonToCsv(json, csv, info) = tbrSuccess, 'brackets in string');
  end;

  procedure Callbacks;
  var
    info: RawUtf8;
    event: TTableWriteEvent;
    v: variant;
    none: TOnTableWrite;
    savedIgnore, raised: boolean;
  begin
    none := nil;
    Check(JsonToTables('[]', none, info) = tbrOutputError, 'missing callback');
    Check(info <> '');
    sink.Clear;
    Check(JsonToTables('[]', sink.WriteTable, info) = tbrSuccess);
    CheckEqual(sink.Events, 'B(root)E');
    Check(not sink.Invalid);
    sink.Clear;
    v := _Json('{"n":1}');
    Check(VariantToTables(v, sink.WriteTable, info) = tbrSuccess);
    CheckEqual(sink.Events, 'B(root)RE');
    if Check(length(sink.Tables) = 1) then
    begin
      CheckEqual(sink.Tables[0].Rows[0].ID, 1);
      CheckEqual(sink.Tables[0].Rows[0].ParentID, 0);
      CheckEqual(sink.Tables[0].Info.ParentName, '');
    end;
    // callbacks may fail at any stage; the exception becomes an output result
    savedIgnore := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      for event := low(TTableWriteEvent) to high(TTableWriteEvent) do
      begin
        sink.Clear;
        sink.RaiseAt := event;
        sink.RaiseEnabled := true;
        Check(JsonToTables('[1,2]', sink.WriteTable, info) = tbrOutputError);
        Check(info <> '', 'output error context');
        case event of
          tweBegin:
            CheckEqual(sink.Events, '');
          tweRow:
            CheckEqual(sink.Events, 'B(root)');
          tweEnd:
            CheckEqual(sink.Events, 'B(root)RR');
        end;
        sink.Clear;
        sink.RaiseAt := event;
        sink.RaiseEnabled := true;
        Check(JsonToTables('[[1,2],[3]]', sink.WriteTable, info,
          [tboMixedAsJson]) = tbrOutputError, 'release shared JSON writer');
        sink.Clear;
        sink.RaiseAt := event;
        sink.RaiseEnabled := true;
        sink.RaiseMemory := true;
        raised := false;
        try
          JsonToTables('[1,2]', sink.WriteTable, info);
        except
          on EOutOfMemory do
            raised := true;
        end;
        Check(raised, 'JSON callback allocation failure propagates');
        sink.Clear;
        sink.RaiseAt := event;
        sink.RaiseEnabled := true;
        sink.RaiseMemory := true;
        raised := false;
        try
          VariantToTables(v, sink.WriteTable, info);
        except
          on EOutOfMemory do
            raised := true;
        end;
        Check(raised, 'Variant callback allocation failure propagates');
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := savedIgnore;
      sink.Clear;
    end;
    // no state from a failed call is retained on the next conversion
    Check(JsonToTables('[1]', sink.WriteTable, info) = tbrSuccess);
    CheckEqual(sink.Events, 'B(root)RE');
    CheckEqual(info, '');
  end;

  procedure WriterBuffers;
  var
    doc: variant;
    csv: TTextPairs;
    s, md, info: RawUtf8;
  begin
    // cross the writer buffer, then reuse it for a much shorter child table
    s := RawUtf8OfChar('x', 20000);
    doc := _ObjFast(['text', s + ',"' + s,
      'child', _ArrFast(['tiny'])]);
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 2) then
    begin
      CheckEqual(csv[0].Value, '__rowid,text'#10'1,"' +
        s + ',""' + s + '"'#10);
      CheckEqual(csv[1].Value,
        '__rowid,__parentid,value'#10'1,1,tiny'#10);
    end;
    Check(VariantToMd(doc, md, info, TABLE_DEFAULT, 'root',
      ttfMarkdownPipe) = tbrSuccess);
    CheckEqual(md, '## root'#10#10 +
      '| __rowid | text |'#10'| --- | --- |'#10'| 1 | ' +
      s + '\,&quot;' + s + ' |'#10#10 +
      '## root\.child'#10#10 +
      '| __rowid | __parentid | value |'#10 +
      '| --- | --- | --- |'#10'| 1 | 1 | tiny |'#10#10);
    // fenced CSV uses a second writer and must reset the first after flushing
    Check(VariantToMd(doc, md, info) = tbrSuccess);
    CheckEqual(md,
      '### root.csv'#10'```csv'#10'__rowid,text'#10'1,"' +
      s + ',""' + s + '"'#10'```'#10#10 +
      '### root.child.csv'#10'```csv'#10 +
      '__rowid,__parentid,value'#10'1,1,tiny'#10'```'#10#10);
    CheckEqual(info, '');
    // reuse the JSON fallback writer across rows and across child tables
    doc := _ObjFast(['a', _ArrFast([_ObjFast(['x', s]), 2]),
      'b', _ArrFast([_Json('[]'), 3])]);
    sink.Clear;
    Check(VariantToTables(doc, sink.WriteTable, info, [tboMixedAsJson]) =
      tbrSuccessWithRemarks);
    if Check(length(sink.Tables) = 3) then
    begin
      CheckEqual(sink.Tables[1].Rows[0].Values[0], '{"x":"' + s + '"}');
      CheckEqual(sink.Tables[1].Rows[1].Values[0], '2');
      CheckEqual(sink.Tables[2].Rows[0].Values[0], '[]');
      CheckEqual(sink.Tables[2].Rows[1].Values[0], '3');
    end;
  end;

  procedure ScalarVariants;
  var
    v, target: variant;
    vd: TSynVarData absolute v;
    s: RawUtf8;
    d: double;
    n: integer;
    u: cardinal;
    b: WordBool;

    function OneScalar(const Value: variant; const Expected: RawUtf8;
      Options: TTableOptions = TABLE_DEFAULT): boolean;
    var
      info: RawUtf8;
    begin
      result := false;
      sink.Clear;
      if CheckFailed(VariantToTables(Value, sink.WriteTable, info, Options) =
           tbrSuccess) or
         CheckFailed(length(sink.Tables) = 1) then
        exit;
      if CheckFailed(length(sink.Tables[0].Rows) = 1) then
        exit;
      if CheckFailed(length(sink.Tables[0].Rows[0].Values) = 1) then
        exit;
      CheckEqual(sink.Tables[0].Rows[0].Values[0], Expected);
      CheckEqual(info, '');
      result := true;
    end;

  begin
    // assigning a Single to a Variant may promote it to varDouble
    vd.VType := varSingle;
    vd.Data.VSingle := 1.2;
    OneScalar(v, '1.2');
    VarClear(v);
    vd.VType := varBoolean;
    PWord(@vd.Data.VBoolean)^ := 2;
    OneScalar(v, 'true');
    PWord(@vd.Data.VBoolean)^ := $ffff;
    OneScalar(v, 'true');
    PWord(@vd.Data.VBoolean)^ := 0;
    OneScalar(v, 'false');
    VarClear(v);
    vd.VType := varLongWord;
    // bytes outside VLongWord do not belong to an unsigned 32-bit value
    vd.VInt64 := -1;
    vd.Data.VLongWord := 17;
    OneScalar(v, '17');
    vd.Data.VLongWord := high(cardinal);
    OneScalar(v, '4294967295');
    vd.VType := varWord64;
    vd.VInt64 := 17;
    OneScalar(v, '17');
    vd.VInt64 := high(Int64);
    OneScalar(v, '9223372036854775807');
    vd.VInt64 := -1;
    OneScalar(v, '18446744073709551615');
    // plain RawUtf8 cells keep their source reference through the callback
    s := RawUtf8OfChar('a', 128) + RawBytes([$c3, $a9, $e4, $b8, $ad]);
    RawUtf8ToVariant(s, v);
    CheckEqual(vd.VType, varString);
    if OneScalar(v, s) then
      Check(pointer(sink.Tables[0].Rows[0].Values[0]) = vd.VString,
        'retain source RawUtf8');
    // longer UTF-16 text also exercises conversion beyond TTempUtf8.Temp
    RawUtf8ToVariant(s, vd.Data, varOleStr);
    CheckEqual(vd.VType, varOleStr);
    OneScalar(v, s);
    {$ifdef HASVARUSTRING}
    RawUtf8ToVariant(s, vd.Data, varUString);
    CheckEqual(vd.VType, varUString);
    OneScalar(v, s);
    {$endif HASVARUSTRING}
    // retain the native Double formatter's non-finite spelling
    PInt64(@d)^ := $7ff0000000000000;
    v := d;
    OneScalar(v, {$ifndef DOUBLETOSHORT_USEGRISU} 'INF' {$else} '+Inf' {$endif});
    PQWord(@d)^ := QWord($fff0000000000000);
    v := d;
    OneScalar(v, {$ifndef DOUBLETOSHORT_USEGRISU} '-INF' {$else} '-Inf' {$endif});
    PInt64(@d)^ := $7ff8000000000000;
    v := d;
    OneScalar(v, {$ifndef DOUBLETOSHORT_USEGRISU} 'NAN' {$else} 'Nan' {$endif});
    // typed references use native unreferencing before scalar conversion
    VarClear(v);
    vd.VType := varBoolean or varByRef;
    vd.Data.VPointer := @b;
    try
      b := true;
      OneScalar(v, 'true');
      b := false;
      OneScalar(v, 'false');
      n := -42;
      vd.VType := varInteger or varByRef;
      vd.Data.VPointer := @n;
      OneScalar(v, '-42');
      u := high(cardinal);
      vd.VType := varLongWord or varByRef;
      vd.Data.VPointer := @u;
      OneScalar(v, '4294967295');
      d := 2.5;
      vd.VType := varDouble or varByRef;
      vd.Data.VPointer := @d;
      OneScalar(v, '2.5');
      target := false;
      vd.VType := varVariantByRef;
      vd.Data.VPointer := @target;
      OneScalar(v, 'false');
      vd.Data.VPointer := nil;
      OneScalar(v, '');
      OneScalar(v, 'null', [tboNullAsText]);
    finally
      vd.VType := varEmpty;
      vd.Data.VPointer := nil;
    end;
  end;

  procedure LongNamesAndPaths;
  var
    doc: variant;
    csv: TTextPairs;
    name, encoded, info: RawUtf8;
  begin
    // long escaped names and bounded schema diagnostics
    name := RawUtf8OfChar('n', 5000) + '.x';
    encoded := RawUtf8OfChar('n', 5000) + '\.x';
    doc := _ObjFast([name, 1]);
    Check(VariantToCsv(doc, csv, info) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Value, '__rowid,' + encoded + #10'1,1'#10);
    Check(VariantToCsv(doc, csv, info, TABLE_DEFAULT, name) = tbrSuccess);
    if Check(length(csv) = 1) then
      CheckEqual(csv[0].Name, encoded);
    doc := _ArrFast([doc, _Json('{}')]);
    Check(VariantToCsv(doc, csv, info) = tbrSuccessWithRemarks);
    Check(PosEx('nnnn', info) <> 0, 'schema diagnostic includes field context');
    Check(length(info) < 320, 'bounded long diagnostic');
    Check(IsValidUtf8(info));
    // schema diagnostics identify the logical child table and column
    Check(JsonToCsv('[{"a":[{"b":[{"x":1}]}]},' +
      '{"a":[{"b":[{"x":2,"late":3}]}]}]', csv, info) =
      tbrSuccessWithRemarks);
    Check(PosEx('$[].a[].b', info) <> 0, 'logical table context');
    Check(PosEx('late', info) <> 0, 'column context');
  end;

  procedure Growth;
  var
    i, j: PtrInt;
    json, info: RawUtf8;
    csv: TTextPairs;
  begin
    // exercise independent row, column and table capacity growth
    json := '[';
    for i := 0 to 129 do
    begin
      if i <> 0 then
        Append(json, ',');
      Append(json, '{');
      for j := 0 to 34 do
      begin
        if j <> 0 then
          Append(json, ',');
        Append(json, ['"c', Int32ToUtf8(j), '":', Int32ToUtf8(i + j)]);
      end;
      Append(json, '}');
    end;
    Append(json, ']');
    sink.Clear;
    Check(JsonToTables(json, sink.WriteTable, info, TABLE_STRICT) = tbrSuccess);
    if CheckFailed(length(sink.Tables) = 1) then
      exit;
    CheckEqual(length(sink.Tables[0].Info.Columns), 35);
    if CheckFailed(length(sink.Tables[0].Rows) = 130) then
      exit;
    if CheckFailed((length(sink.Tables[0].Rows[129].Values) = 35) and
                  (length(sink.Tables[0].Rows[0].Values) = 35)) then
      exit;
    CheckEqual(sink.Tables[0].Rows[129].ID, 130);
    CheckEqual(sink.Tables[0].Rows[129].Values[34], '163');
    CheckEqual(sink.Tables[0].Rows[0].Values[0], '0', 'retained callback copy');
    Check(not sink.Invalid);
    json := '{';
    for i := 0 to 34 do
    begin
      if i <> 0 then
        Append(json, ',');
      Append(json, ['"child', Int32ToUtf8(i), '":[', Int32ToUtf8(i), ']']);
    end;
    Append(json, '}');
    Check(JsonToCsv(json, csv, info) = tbrSuccess);
    if Check(length(csv) = 36) then
    begin
      CheckEqual(csv[35].Name, 'root.child34');
      CheckEqual(csv[35].Value, '__rowid,__parentid,value'#10'1,1,34'#10);
    end;
    // irregular input must not produce an unbounded diagnostic for every row
    json := '[{"a":1}';
    for i := 1 to 100 do
      Append(json, ',{}');
    Append(json, ']');
    Check(JsonToCsv(json, csv, info) = tbrSuccessWithRemarks);
    Check(length(info) < 9000, 'bounded remarks');
    Check(PosEx('additional remarks omitted', info) <> 0);
    if Check(length(csv) = 1) then
      Check(PosEx(#10'101,'#10, csv[0].Value) <> 0, 'remarks do not stop rows');
  end;

  procedure MarkdownCsv;
  var
    md, info: RawUtf8;

    procedure One(const Json, Expected: RawUtf8;
      Options: TTableOptions = TABLE_DEFAULT);
    begin
      md := 'old';
      info := 'old';
      CheckUtf8(JsonToMd(Json, md, info, Options) = tbrSuccess, Json);
      CheckEqual(md, Expected, Json);
      CheckEqual(info, '', 'default Markdown clears diagnostics');
      Parity(Json, Options);
    end;

  begin
    One('[{"name":"John"},{"name":"Jane"}]',
      '### root.csv'#10'```csv'#10 +
      '__rowid,name'#10'1,John'#10'2,Jane'#10'```'#10#10);
    One('[]', '### root.csv'#10'```csv'#10 +
      '__rowid,value'#10'```'#10#10);
    One('{}', '### root.csv'#10'```csv'#10 +
      '__rowid'#10'1'#10'```'#10#10);
    One('null', '### root.csv'#10'```csv'#10 +
      '__rowid,value'#10'1,'#10'```'#10#10);
    One('null', '### root.csv'#10'```csv'#10 +
      '__rowid,value'#10'1,null'#10'```'#10#10, [tboNullAsText]);
    One('{"items":[1],"empty":[]}',
      '### root.csv'#10'```csv'#10'__rowid'#10'1'#10'```'#10#10 +
      '### root.items.csv'#10'```csv'#10 +
      '__rowid,__parentid,value'#10'1,1,1'#10'```'#10#10 +
      '### root.empty.csv'#10'```csv'#10 +
      '__rowid,__parentid,value'#10'```'#10#10);
    One('["a,b\"c","a\nb","a\rb","a\r\nb"]',
      '### root.csv'#10'```csv'#10'__rowid,value'#10 +
      '1,"a,b""c"'#10'2,"a'#10'b"'#10'3,"a'#13'b"'#10 +
      '4,"a'#13#10'b"'#10'```'#10#10);
    // each table chooses a fence longer than every backtick run in its CSV
    One('{"a":["\n```\n"],"b":["\n````\n"],"c":["\n`````\n"]}',
      '### root.csv'#10'```csv'#10'__rowid'#10'1'#10'```'#10#10 +
      '### root.a.csv'#10'````csv'#10 +
      '__rowid,__parentid,value'#10'1,1,"'#10'```'#10'"'#10'````'#10#10 +
      '### root.b.csv'#10'`````csv'#10 +
      '__rowid,__parentid,value'#10'1,1,"'#10'````'#10'"'#10'`````'#10#10 +
      '### root.c.csv'#10'``````csv'#10 +
      '__rowid,__parentid,value'#10'1,1,"'#10'`````'#10'"'#10'``````'#10#10);
    One('{"```":1}', '### root.csv'#10'````csv'#10 +
      '__rowid,```'#10'1,1'#10'````'#10#10);
    One('[1,null]', '### root.csv'#10'```csv'#10 +
      '__rowid,__index,value'#10'1,0,1'#10'2,1,null'#10'```'#10#10,
      [tboKeepArrayIndex, tboNullAsText]);
    // requesting the CSV-only format from a Markdown wrapper is an error
    md := 'old';
    info := '';
    Check(JsonToMd('[1]', md, info, TABLE_DEFAULT, 'root', ttfCsv) =
      tbrInvalidData);
    CheckEqual(md, '');
    Check(info <> '');
    md := 'old';
    info := '';
    Check(VariantToMd(1, md, info, TABLE_DEFAULT, 'root', ttfCsv) =
      tbrInvalidData);
    CheckEqual(md, '');
    Check(info <> '');
  end;

  procedure JsonBoundaries;
  var
    bom: RawUtf8;

    procedure Root(const Json, Expected: RawUtf8;
      Options: TTableOptions = TABLE_DEFAULT);
    var
      source, alias, before, md, info: RawUtf8;
    begin
      source := Json;
      alias := source;
      FastSetString(before, pointer(source), length(source));
      OneCsv(source, '__rowid,value'#10'1,' + Expected + #10,
        tbrSuccess, Options);
      sink.Clear;
      info := 'old';
      Check(JsonToTables(source, sink.WriteTable, info, Options) = tbrSuccess,
        'scalar root callback');
      CheckEqual(info, '', 'scalar callback clears diagnostics');
      CheckEqual(sink.Events, 'B(root)RE');
      if Check(length(sink.Tables) = 1) then
      begin
        if Check(length(sink.Tables[0].Info.Columns) = 1) then
          CheckEqual(sink.Tables[0].Info.Columns[0], 'value');
        if Check(length(sink.Tables[0].Rows) = 1) then
        begin
          CheckEqual(sink.Tables[0].Rows[0].ID, 1);
          CheckEqual(sink.Tables[0].Rows[0].ParentID, 0);
          if Check(length(sink.Tables[0].Rows[0].Values) = 1) then
            CheckEqual(sink.Tables[0].Rows[0].Values[0], Expected);
        end;
      end;
      md := 'old';
      info := 'old';
      Check(JsonToMd(source, md, info, Options) = tbrSuccess,
        'scalar root Markdown');
      CheckEqual(md, '### root.csv'#10'```csv'#10 +
        '__rowid,value'#10'1,' + Expected + #10'```'#10#10);
      CheckEqual(info, '', 'scalar Markdown clears diagnostics');
      CheckEqual(source, before, 'JSON source remains unchanged');
      CheckEqual(alias, before, 'shared JSON source remains unchanged');
    end;

  begin
    Root('0', '0');
    Root('false', 'false');
    Root('""', '');
    Root(' '#9'42'#13#10, '42');
    Root(' true '#10, 'true');
    Root(' null '#13, '');
    Root(' null '#13, 'null', [tboNullAsText]);
    Root(' "hello" '#10, 'hello');
    Root('-12.5 ', '-12.50');
    bom := RawBytes([$ef, $bb, $bf]);
    Root(bom + '42', '42');
    Root(bom + 'true', 'true');
    Root(bom + 'null', '');
    Root(bom + 'null', 'null', [tboNullAsText]);
    Root(bom + '"hello"', 'hello');
    OneCsv(bom + ' {"n":1} '#10, '__rowid,n'#10'1,1'#10);
    // an end delimiter alone cannot prove that the decoder consumed one value
    FailJson('"hello" garbage');
    FailJson('"a" "b"');
    FailJson('{"a":"hello" garbage}');
    FailJson('42 garbage');
    FailJson('42,');
    FailJson('1+2');
    FailJson('1-2');
    FailJson('1e1e2');
    FailJson('null true');
    FailJson('[1] garbage');
    FailJson('[1],2');
    FailJson('{},');
    FailJson('{} []');
    FailJson(bom);
    FailJson(bom + '{} garbage');
    FailJson(bom + '"' + RawBytes([$c0, $af]) + '"');
    FailJson('42'#0'garbage');
  end;

  procedure LookupOrder;
  begin
    OneCsv('[{"a":1,"b":2,"c":3},{"a":4,"b":5,"c":6}]',
      '__rowid,a,b,c'#10'1,1,2,3'#10'2,4,5,6'#10);
    OneCsv('[{"a":1,"b":2,"c":3},{"c":4,"a":5,"b":6}]',
      '__rowid,a,b,c'#10'1,1,2,3'#10'2,5,6,4'#10);
    OneCsv('[{"a":1,"b":2,"c":3},{"c":4,"a":5,"c":99,"b":6}]',
      '__rowid,a,b,c'#10'1,1,2,3'#10'2,5,6,4'#10);
    OneCsv('[{"a":1,"b":2,"c":3},{"c":4,"a":5}]',
      '__rowid,a,b,c'#10'1,1,2,3'#10'2,5,,4'#10,
      tbrSuccessWithRemarks);
    // equal counts do not imply equal positions or unique input names
    OneCsv('[{"a":1,"b":2,"c":3},{"a":4,"a":5,"c":6}]',
      '__rowid,a,b,c'#10'1,1,2,3'#10'2,4,,6'#10,
      tbrSuccessWithRemarks);
    OneCsv('[{"a":1,"b":2},{"b":3,"b":4}]',
      '__rowid,a,b'#10'1,1,2'#10'2,,3'#10,
      tbrSuccessWithRemarks);
    OneCsv('[{"o":{"a":1,"b":2}},{"o":{"b":3,"a":4}}]',
      '__rowid,o.a,o.b'#10'1,1,2'#10'2,4,3'#10);
    OneCsv('[{"A":1,"a":2},{"a":3,"A":4}]',
      '__rowid,A,a'#10'1,1,2'#10'2,4,3'#10);
  end;

begin
  sink := TTableTestWriter.Create;
  try
    sink.Clear;
    Flat;
    Relations;
    Schemas;
    Escaping;
    JsonDecoding;
    JsonBoundaries;
    MarkdownCsv;
    LookupOrder;
    NativeValues;
    InvalidJson;
    Depth;
    Callbacks;
    ScalarVariants;
    WriterBuffers;
    LongNamesAndPaths;
    Growth;
  finally
    sink.Free;
  end;
end;

procedure TTestCoreProcess._i18n;
begin
  I18nLanguageTable;
  I18nLanguagesRegistry;
  I18nGlobalHooks;
  I18nPoFormat;
  I18nMoFormat;
  I18nIniAndFiles;
  I18nResourceStrings;
end;

procedure TTestCoreProcess.I18nLanguageTable;
var
  l: TLanguageFile;
  bin: RawByteString;

  procedure DoTest;
  var
    t: RawUtf8;
    s: string;
  begin
    CheckEqual(l.Count, 2);
    t := 'Hello';
    Check(l.Translate(t));
    CheckEqual(t, 'Bonjour');
    t := 'Missing';
    Check(not l.Translate(t));
    CheckEqual(t, 'Missing', 'fallback keeps input');
    s := 'World';
    l.TranslateString(s);
    Check(s = 'Monde');
    s := 'Missing';
    l.TranslateString(s);
    Check(s = 'Missing');
  end;

begin
  l := TLanguageFile.Create(lngFrench);
  try
    CheckEqual(l.Iso, 'fr');
    Check(l.Language = lngFrench);
    CheckEqual(l.Count, 0);
    CheckEqual(l.AddFromJson('{"Hello":"Bonjour","World":"Monde"}'), 2);
    CheckEqual(l.Count, 2);
    CheckEqual(l.AddFromJson('invalid'), -1);
    DoTest;
    bin := l.SaveToBinary;
  finally
    l.Free;
  end;
  l := TLanguageFile.Create(lngFrench);
  try
    CheckEqual(l.Count, 0);
    Check(l.LoadFromBinary(bin), 'LoadFromBinary');
    DoTest;
    l.Texts.DeleteAll;
    CheckEqual(l.Count, 0);
    Check(l.LoadFromBinary(bin), 'LoadFromBinary');
    DoTest;
  finally
    l.Free;
  end;
end;

procedure TTestCoreProcess.I18nLanguagesRegistry;
var
  langs: TLanguageFiles;
  bin: RawByteString;

  procedure DoTest;
  var
    m: TSynMustache;
    u: RawUtf8;
    loaded: TLanguageDynArray;
  begin
    CheckEqual(langs.Count, 2);
    Check(TLanguageFiles.ThreadLanguage = lngUndefined);
    CheckEqual(langs.Name, 'ProjectV1');
    Check(langs.Language[lngFrench] <> nil);
    Check(langs.Language[lngChinese] <> nil);
    Check(langs.Language[lngGerman] = nil);
    Check(langs.FindIso('fr') = langs.Language[lngFrench]);
    Check(langs.FindIso('xx') = nil);
    // LoadedLanguages returns the loaded tables, in TLanguage enumerate order
    loaded := langs.LoadedLanguages;
    CheckEqual(length(loaded), 2, 'LoadedLanguages count');
    Check(loaded[0] = lngChinese, 'lngChinese comes first in TLanguage');
    Check(loaded[1] = lngFrench);
    // direct language selection
    u := 'Hello';
    Check(not langs.Translate(lngUndefined, u));
    CheckEqual(u, 'Hello');
    u := 'Hello';
    Check(not langs.Translate(lngGerman, u));
    CheckEqual(u, 'Hello');
    langs.TranslateUtf8(lngGerman, pointer(u), length(u), u);
    CheckEqual(u, '');
    u := 'Hello';
    Check(langs.Translate(lngFrench, u));
    CheckEqual(u, 'Bonjour');
    u := 'Hello';
    langs.TranslateUtf8(lngChinese, pointer(u), length(u), u);
    CheckEqual(u, 'NiHao');
    // no thread language nor default: passthrough
    Check(TLanguageFiles.ThreadLanguage = lngUndefined);
    Check(langs.Current = nil);
    u := 'Hello';
    Check(not langs.Translate(u));
    CheckEqual(u, 'Hello');
    langs.TranslateUtf8(pointer(u), length(u), u);
    CheckEqual(u, '');
    // per-thread selection
    TLanguageFiles.SetThreadLanguage(lngFrench);
    Check(TLanguageFiles.ThreadLanguage = lngFrench);
    Check(langs.Current = langs.Language[lngFrench]);
    u := 'Hello';
    Check(langs.Translate(u));
    CheckEqual(u, 'Bonjour');
    langs.TranslateUtf8(pointer(u), length(u), u);
    CheckEqual(u, '');
    u := 'Hello';
    langs.TranslateUtf8(pointer(u), length(u), u);
    CheckEqual(u, 'Bonjour');
    // fallback to DefaultLanguage when no thread language is set
    TLanguageFiles.SetThreadLanguage(lngUndefined);
    langs.DefaultLanguage := lngChinese;
    Check(TLanguageFiles.ThreadLanguage = lngUndefined);
    Check(langs.Current = langs.Language[lngChinese]);
    u := 'Hello';
    Check(langs.Translate(u));
    CheckEqual(u, 'NiHao');
    // DefaultLanguage should not affect Translate*(Language) methods
    u := 'Hello';
    Check(not langs.Translate(lngGerman, u));
    CheckEqual(u, 'Hello');
    langs.TranslateUtf8(lngGerman, pointer(u), length(u), u);
    CheckEqual(u, '');
    // Mustache {{"text}} channel end-to-end
    TLanguageFiles.SetThreadLanguage(lngFrench);
    m := TSynMustache.Parse('{{"Hello}} {{name}}!');
    CheckEqual(m.Render(_ObjFast(['name', 'world']), nil, nil,
      langs.TranslateString), 'Bonjour world!');
    TLanguageFiles.SetThreadLanguage(lngUndefined);
    langs.DefaultLanguage := lngUndefined;
    CheckEqual(m.Render(_ObjFast(['name', 'world']), nil, nil,
      langs.TranslateString), 'Hello world!', 'passthrough fallback');
  end;

begin
  langs := TLanguageFiles.Create('ProjectV1');
  try
    CheckEqual(length(langs.LoadedLanguages), 0, 'void registry');
    Check(langs.Language[lngFrench] = nil);
    Check(langs.Language[lngChinese] = nil);
    CheckEqual(langs.Add(lngFrench, ['Hello', 'Bonjour']), 1);
    CheckEqual(langs.AddFromJson(lngChinese, '{"Hello":"NiHao"}'), 1);
    DoTest;
    langs.SaveTo(bin);
    DoTest;
  finally
    langs.Free;
  end;
  langs := TLanguageFiles.CreateFrom(bin);
  try
    DoTest;
  finally
    TLanguageFiles.SetThreadLanguage(lngUndefined);
    langs.Free;
  end;
end;

procedure TTestCoreProcess.I18nGlobalHooks;
var
  langs: TLanguageFiles;
  s: string;
begin
  Check(I18n = nil);
  langs := TLanguageFiles.Create;
  try
    Check(langs.Language[lngFrench] = nil);
    langs.AddFromJson(lngFrench, '{"Hello world":"Bonjour tout le monde"}');
    if Check(langs.Language[lngFrench] <> nil) then
      langs.Language[lngFrench].DateTimeFormat := 'yyyy/mm/dd hh:nn';
    langs.SetGlobal;
    Check(I18n = langs);
    TLanguageFiles.SetThreadLanguage(lngFrench);
    // LoadResStringTranslate is consumed by the GetCaptionFrom* family
    GetCaptionFromPCharLen('HelloWorld', s);
    Check(s = 'Bonjour tout le monde', 'caption translation');
    // date/time hooks
    Check(Assigned(i18nDateTimeText));
    s := i18nDateTimeText(EncodeDate(2026, 7, 31) + EncodeTime(12, 30, 0, 0));
    Check(s = '2026/07/31 12:30', 'DateTimeFormat pattern');
  finally
    TLanguageFiles.SetThreadLanguage(lngUndefined);
    langs.Free; // also unhooks the global slots
  end;
  Check(I18n = nil, 'unhooked');
  Check(not Assigned(LoadResStringTranslate));
  Check(not Assigned(i18nDateTimeText));
end;

const
  // a realistic GNU gettext .po sample, mixing CRLF and LF line endings
  _PO: RawUtf8 =
    '# French translation of the demo'#13#10 +
    '# Copyright (C) 2026'#13#10 +
    'msgid ""'#13#10 +
    'msgstr "Project-Id-Version: demo\n"'#13#10 +
    '"Content-Type: text/plain; charset=UTF-8\n"'#13#10 +
    '"Plural-Forms: nplurals=2; plural=(n > 1);\n"'#13#10 +
    #13#10 +
    '#: src/main.c:42'#13#10 +
    'msgid "Hello"'#13#10 +
    'msgstr "Bonjour"'#13#10 +
    #13#10 +
    '#. a multi-line entry, using .po continuation lines'#10 +
    'msgid "Hello "'#10 +
    '"World"'#10 +
    'msgstr "Bonjour "'#10 +
    '"tout le monde"'#10 +
    #10 +
    '#: src/main.c:50'#10 +
    '#, fuzzy, c-format'#10 +
    'msgid "Fuzzy"'#10 +
    'msgstr "Flou"'#10 +
    #10 +
    'msgid "Untranslated"'#10 +
    'msgstr ""'#10 +
    #10 +
    'msgctxt "menu"'#10 +
    'msgid "Open"'#10 +
    'msgstr "Ouvrir"'#10 +
    #10 +
    'msgid "One file"'#10 +
    'msgid_plural "%d files"'#10 +
    'msgstr[0] "Un fichier"'#10 +
    'msgstr[1] "%d fichiers"'#10 +
    #10 +
    'msgid "a\nb\tc \"d\" e\\f"'#10 +
    'msgstr "A\nB\tC \"D\" E\\F"'#10 +
    #10 +
    'msgid "unknown \q and \u escapes"'#10 +
    'msgstr "inconnu \q et \u"'#10 +
    #10 +
    '  msgid "Indented"'#10 +
    '  msgstr "Indente"'#10;

procedure TTestCoreProcess.I18nPoFormat;
var
  l: TLanguageFile;
  t, cha: RawUtf8;
  fn: TFileName;
  tmp: array[0 .. 15] of AnsiChar;
begin
  l := TLanguageFile.Create(lngFrench);
  try
    CheckEqual(l.AddFromPo(''), 0, 'void input');
    CheckEqual(l.Count, 0);
    CheckEqual(l.AddFromPo('# only'#10#10'#. comments'#10'#, fuzzy'#10#10), 0,
      'comments and blank lines only');
    CheckEqual(l.Count, 0);
    // the whole reference sample: 5 entries out of 9 msgid blocks
    CheckEqual(l.AddFromPo(_PO), 5, 'sample entries');
    CheckEqual(l.Count, 5, 'no extra key stored');
    // plain msgid/msgstr pair
    t := 'Hello';
    Check(l.Translate(t), 'plain pair');
    CheckEqual(t, 'Bonjour');
    // multi-line msgid/msgstr continuation
    t := 'Hello World';
    Check(l.Translate(t), 'continuation lines');
    CheckEqual(t, 'Bonjour tout le monde');
    // \n \t \" \\ escape decoding, on both msgid and msgstr
    t := 'a'#10'b'#9'c "d" e\f';
    Check(l.Translate(t), 'escapes');
    CheckEqual(t, 'A'#10'B'#9'C "D" E\F');
    // unknown escapes keep the escaped character itself
    t := 'unknown q and u escapes';
    Check(l.Translate(t), 'unknown escapes');
    CheckEqual(t, 'inconnu q et u');
    // leading blanks are tolerated
    t := 'Indented';
    Check(l.Translate(t), 'indented lines');
    CheckEqual(t, 'Indente');
    // fuzzy entries are pending human review: they should be ignored
    t := 'Fuzzy';
    Check(not l.Translate(t), 'fuzzy is skipped');
    CheckEqual(t, 'Fuzzy');
    // a void msgstr is an untranslated entry
    t := 'Untranslated';
    Check(not l.Translate(t), 'void msgstr is skipped');
    CheckEqual(t, 'Untranslated');
    // msgctxt disambiguation is not supported yet
    t := 'Open';
    Check(not l.Translate(t), 'msgctxt is skipped');
    CheckEqual(t, 'Open');
    // msgid_plural / msgstr[] plural forms are not supported yet
    t := 'One file';
    Check(not l.Translate(t), 'plural forms are skipped');
    CheckEqual(t, 'One file');
    // the void msgid header entry should never pollute the table
    t := 'Project-Id-Version: demo'#10 +
         'Content-Type: text/plain; charset=UTF-8'#10 +
         'Plural-Forms: nplurals=2; plural=(n > 1);'#10;
    Check(not l.Translate(t), 'header is skipped');
    // a missing ending line feed should still store the last entry
    CheckEqual(l.AddFromPo('msgid "EOF"'#10'msgstr "Fin"'), 1, 'no ending LF');
    CheckEqual(l.Count, 6);
    t := 'EOF';
    Check(l.Translate(t));
    CheckEqual(t, 'Fin');
    // an existing key is replaced, not duplicated
    CheckEqual(l.AddFromPo('msgid "Hello"'#10'msgstr "Salut"'#10), 1, 'replace');
    CheckEqual(l.Count, 6, 'replaced, not added');
    t := 'Hello';
    Check(l.Translate(t));
    CheckEqual(t, 'Salut');
    // the parser should be transparent to any UTF-8 multi-byte content
    FastSetString(cha, @tmp, Ucs4ToUtf8($8336, @tmp)); // U+8336 = tea ideogram
    CheckEqual(length(cha), 3, 'utf-8 3 bytes');
    CheckEqual(l.AddFromPo('msgid "Tea"'#10'msgstr "' + cha + '"'#10), 1);
    t := 'Tea';
    Check(l.Translate(t));
    CheckEqual(t, cha, 'utf-8 passthrough');
    // AddFromPoFile() should ignore any leading UTF-8 BOM
    fn := WorkDir + 'test.po';
    Check(FileFromString(BOM_UTF8_CHARS +
      'msgid "File"'#10'msgstr "Fichier"'#10, fn), 'po file');
    CheckEqual(l.AddFromPoFile(fn), 1, 'AddFromPoFile');
    CheckEqual(l.Count, 8);
    t := 'File';
    Check(l.Translate(t), 'BOM skipped');
    CheckEqual(t, 'Fichier');
    Check(DeleteFile(fn));
  finally
    l.Free;
  end;
end;

// generate some GNU gettext .mo binary content, as msgfmt would
// - Swapped will store the multi-byte numbers in the reverse endianness of this
// CPU, to validate the byte swapping code path of TLanguageFile.AddFromMo()
// - Revision and CountDelta allow to generate some deliberately invalid content
function MakeMo(const Ids, Strs: array of RawUtf8; Swapped: boolean;
  Revision: cardinal = 0; CountDelta: integer = 0): RawByteString;
const
  MO_HEAD = 28; // fixed size of the .mo header, in bytes
var
  n, i, p: PtrInt;
  nul: AnsiChar;
  txt: RawByteString;

  procedure AddCard(V: cardinal);
  begin
    if Swapped then
      V := bswap32(V);
    Append(result, @V, 4);
  end;

begin
  result := '';
  txt := '';
  nul := #0;
  n := length(Ids);
  AddCard($950412de);            // magic number
  AddCard(Revision);             // major shl 16 + minor file format
  AddCard(n + CountDelta);       // number of strings
  AddCard(MO_HEAD);              // original strings table offset
  AddCard(MO_HEAD + n * 8);      // translated strings table offset
  AddCard(0);                    // hash table size
  AddCard(0);                    // hash table offset
  p := MO_HEAD + n * 16;         // where the #0 terminated strings begin
  for i := 0 to n - 1 do         // original strings (length, offset) table
  begin
    AddCard(length(Ids[i]));
    AddCard(p);
    inc(p, length(Ids[i]) + 1);  // each string has its #0 terminator
  end;
  for i := 0 to n - 1 do         // translated strings (length, offset) table
  begin
    AddCard(length(Strs[i]));
    AddCard(p);
    inc(p, length(Strs[i]) + 1);
  end;
  for i := 0 to n - 1 do
  begin
    Append(txt, Ids[i]);
    Append(txt, @nul, 1);
  end;
  for i := 0 to n - 1 do
  begin
    Append(txt, Strs[i]);
    Append(txt, @nul, 1);
  end;
  Append(result, txt);
end;

procedure TTestCoreProcess.I18nMoFormat;
var
  l, l2: TLanguageFile;
  langs: TLanguageFiles;
  mo, bad: RawByteString;
  t, cha: RawUtf8;
  fn, folder: TFileName;
  swapped: boolean;
  i: PtrInt;
  tmp: array[0 .. 15] of AnsiChar;
begin
  FastSetString(cha, @tmp, Ucs4ToUtf8($8336, @tmp)); // U+8336 = tea ideogram
  // the same .mo content, in this CPU endianness and in the reverse one
  for swapped := false to true do
  begin
    mo := MakeMo([
      '',                                 // the void msgid header entry
      'Hello',
      'Hello World',
      'Untranslated',
      'One file'#0'%d files',             // msgid + #0 + msgid_plural
      'menu'#4'Open',                     // msgctxt + #4 + msgid
      'Tea'], [
      'Project-Id-Version: demo'#10'Content-Type: text/plain; charset=UTF-8'#10,
      'Bonjour',
      'Bonjour tout le monde',
      '',                                 // an untranslated entry
      'Un fichier'#0'%d fichiers',        // msgstr[0] + #0 + msgstr[1]
      'Ouvrir',
      cha], swapped);
    l := TLanguageFile.Create(lngFrench);
    try
      CheckEqual(l.AddFromMo(mo), 3, 'Hello + Hello World + Tea');
      CheckEqual(l.Count, 3, 'no extra key stored');
      t := 'Hello';
      Check(l.Translate(t), 'plain pair');
      CheckEqual(t, 'Bonjour');
      t := 'Hello World';
      Check(l.Translate(t), 'no escaping in the binary format');
      CheckEqual(t, 'Bonjour tout le monde');
      // the parser should be transparent to any UTF-8 multi-byte content
      t := 'Tea';
      Check(l.Translate(t));
      CheckEqual(t, cha, 'utf-8 passthrough');
      // the void msgid header entry should never pollute the table
      t := 'Project-Id-Version: demo'#10 +
           'Content-Type: text/plain; charset=UTF-8'#10;
      Check(not l.Translate(t), 'header is skipped');
      // a void msgstr is an untranslated entry, as with AddFromPo()
      t := 'Untranslated';
      Check(not l.Translate(t), 'void msgstr is skipped');
      CheckEqual(t, 'Untranslated');
      // msgid_plural / msgstr[] plural forms are not supported yet, as for .po
      t := 'One file';
      Check(not l.Translate(t), 'plural forms are skipped');
      // msgctxt disambiguation is not supported yet, as for .po
      t := 'Open';
      Check(not l.Translate(t), 'msgctxt is skipped');
      t := 'menu'#4'Open';
      Check(not l.Translate(t), 'the raw msgctxt key is not stored either');
    finally
      l.Free;
    end;
  end;
  // a .mo and the .po source it was compiled from should give the same table
  l := TLanguageFile.Create(lngFrench);
  l2 := TLanguageFile.Create(lngFrench);
  try
    CheckEqual(l.AddFromPo('msgid "Hello"'#10'msgstr "Bonjour"'#10 +
      'msgid "Hello World"'#10'msgstr "Bonjour tout le monde"'#10), 2, '.po');
    CheckEqual(l2.AddFromMo(MakeMo(['Hello', 'Hello World'],
      ['Bonjour', 'Bonjour tout le monde'], false)), 2, '.mo');
    CheckEqual(l.Count, l2.Count, 'same entry count as its .po source');
    t := 'Hello';
    Check(l2.Translate(t));
    CheckEqual(t, 'Bonjour', 'same translation as its .po source');
    t := 'Hello World';
    Check(l2.Translate(t));
    CheckEqual(t, 'Bonjour tout le monde');
  finally
    l2.Free;
    l.Free;
  end;
  // invalid content should be rejected, and should never merge anything
  l := TLanguageFile.Create(lngFrench);
  l2 := TLanguageFile.Create(lngFrench);
  try
    CheckEqual(l.AddFromMo(''), -1, 'void input');
    CheckEqual(l.AddFromMo('too short for a header'), -1, 'truncated header');
    CheckEqual(l.Count, 0);
    mo := MakeMo(['One'], ['Un'], false);
    CheckEqual(l.AddFromMo(mo), 1, 'reference sample');
    CheckEqual(l.Count, 1);
    bad := mo;
    bad[1] := 'X'; // whatever the endianness is, the magic is broken
    CheckEqual(l.AddFromMo(bad), -1, 'invalid magic number');
    CheckEqual(l.AddFromMo(MakeMo(['One'], ['Un'], false, 1 shl 16)), 1,
      'revision 1.0 is supported');
    CheckEqual(l.AddFromMo(MakeMo(['One'], ['Un'], false, 2 shl 16)), -1,
      'unsupported major revision');
    CheckEqual(l.AddFromMo(MakeMo(['One'], ['Un'], false, 0, 1)), -1,
      'one more entry than actually supplied');
    CheckEqual(l.AddFromMo(MakeMo(['One'], ['Un'], false, 0, 1 shl 20)), -1,
      'way more entries than this content could store');
    CheckEqual(l.Count, 1, 'no invalid content did pollute the table');
    CheckEqual(l.AddFromMo(MakeMo([], [], false)), 0, 'valid but void .mo');
    // any truncated content should be rejected, and merge nothing at all
    for i := 1 to length(mo) - 1 do
    begin
      CheckEqual(l2.AddFromMo(copy(mo, 1, i)), -1, 'truncated');
      CheckEqual(l2.Count, 0, 'nothing merged from a truncated input');
    end;
    // AddFromMoFile() should read the file as binary, and AddFromFile() should
    // dispatch on the .mo extension
    fn := WorkDir + 'i18ntest.mo';
    Check(FileFromString(mo, fn), 'mo file');
    CheckEqual(l2.AddFromMoFile(fn), 1, 'AddFromMoFile');
    CheckEqual(l2.AddFromFile(fn), 1, '.mo dispatch');
    CheckEqual(l2.Count, 1);
    t := 'One';
    Check(l2.Translate(t));
    CheckEqual(t, 'Un');
    Check(DeleteFile(fn));
  finally
    l2.Free;
    l.Free;
  end;
  // TLanguageFiles.LoadFromFolder() should load the files in a deterministic
  // order, whatever the OS folder enumeration order is
  folder := EnsureDirectoryExists([WorkDir, 'i18nmo']);
  Check(folder <> '', 'folder');
  Check(FileFromString('msgid "Hello"'#10'msgstr "FromPo"'#10 +
    'msgid "OnlyPo"'#10'msgstr "SeulementPo"'#10, folder + 'fr.po'));
  Check(FileFromString(MakeMo(['Hello', 'OnlyMo'],
    ['FromMo', 'SeulementMo'], false), folder + 'fr.mo'));
  langs := TLanguageFiles.Create;
  try
    CheckEqual(langs.AddFromFolder(folder), 2, 'fr.po + fr.mo');
    Check(langs.Language[lngFrench] <> nil);
    CheckEqual(langs.Language[lngFrench].Count, 3, 'Hello + OnlyPo + OnlyMo');
    TLanguageFiles.SetThreadLanguage(lngFrench);
    t := 'Hello';
    Check(langs.Translate(t));
    CheckEqual(t, 'FromMo', 'the compiled .mo wins over its .po source');
    t := 'OnlyPo';
    Check(langs.Translate(t), 'both files are merged');
    CheckEqual(t, 'SeulementPo');
    t := 'OnlyMo';
    Check(langs.Translate(t));
    CheckEqual(t, 'SeulementMo');
  finally
    TLanguageFiles.SetThreadLanguage(lngUndefined);
    langs.Free;
  end;
  Check(DirectoryDelete(folder), 'cleanup');
end;

const
  // an INI sample mixing CRLF and LF line endings, comments and sections
  _INI: RawUtf8 =
    '; a leading comment'#13#10 +
    '# another comment'#10 +
    #13#10 +                        // a blank line
    '   '#10 +                      // a blank-only line
    'Hello=Bonjour'#13#10 +         // plain pair, CRLF ended
    '  World  =  Monde  '#10 +      // indentation and blanks around '='
    'Void='#10 +                    // a void value is ignored
    '=NoKey'#10 +                   // a void key is ignored
    'NoEqualSignHere'#10 +          // a line without '=' is ignored
    '[fr]'#13#10 +
    'Hello=Salut'#10 +
    '; in-section comment'#10 +
    'Bye=Au revoir'#10 +
    '[de]'#10 +
    'Hello=Hallo'#10;

var
  // some WinAnsi chars to avoid any charset/IDE conflict during tests
  _uC9, _uE7, _uE8, _uE9: RawUtf8;

const
  UTF8_ACCENTS: array[0..3] of byte = ($C9, $E7, $E8, $E9);

procedure TTestCoreProcess.I18nIniAndFiles;
var
  l: TLanguageFile;
  langs: TLanguageFiles;
  t, cha: RawUtf8;
  folder: TFileName;
  tmp: array[0 .. 15] of AnsiChar;

  function Fn(const Ext: TFileName): TFileName;
  begin
    result := WorkDir + 'i18ntest.' + Ext;
  end;

begin
  FastSetString(cha, @tmp, Ucs4ToUtf8($8336, @tmp)); // U+8336 = tea ideogram
  l := TLanguageFile.Create(lngFrench);
  try
    // INI basics: no section, so any [section] header is just ignored
    CheckEqual(l.AddFromIni(''), 0, 'void input');
    CheckEqual(l.Count, 0);
    CheckEqual(l.AddFromIni('; only'#10'# comments'#10#13#10), 0, 'comments only');
    CheckEqual(l.Count, 0);
    CheckEqual(l.AddFromIni(_INI), 5, 'all sections merged');
    CheckEqual(l.Count, 3, 'Hello + World + Bye');
    t := 'World';
    Check(l.Translate(t), 'blanks around = are trimmed');
    CheckEqual(t, 'Monde');
    t := 'Hello';
    Check(l.Translate(t));
    CheckEqual(t, 'Hallo', 'last [de] value did overwrite the previous ones');
    t := 'Bye';
    Check(l.Translate(t));
    CheckEqual(t, 'Au revoir');
    t := 'Void';
    Check(not l.Translate(t), 'void value is skipped');
    t := 'NoKey';
    Check(not l.Translate(t), 'void key is skipped');
    t := 'NoEqualSignHere';
    Check(not l.Translate(t), 'line without = is skipped');
  finally
    l.Free;
  end;
  l := TLanguageFile.Create(lngFrench);
  try
    // INI with an explicit [section] filter
    CheckEqual(l.AddFromIni(_INI, 'fr'), 2, '[fr] section only');
    CheckEqual(l.Count, 2);
    t := 'Hello';
    Check(l.Translate(t));
    CheckEqual(t, 'Salut', '[fr] value, not the [de] one');
    t := 'Bye';
    Check(l.Translate(t));
    CheckEqual(t, 'Au revoir');
    t := 'World';
    Check(not l.Translate(t), 'content before any section is out of [fr]');
    CheckEqual(l.AddFromIni(_INI, 'DE'), 1, 'section name is case-insensitive');
    CheckEqual(l.Count, 2, 'Hello was replaced, not added');
    t := 'Hello';
    Check(l.Translate(t));
    CheckEqual(t, 'Hallo');
    CheckEqual(l.AddFromIni(_INI, 'nosuchsection'), 0, 'unknown section');
    CheckEqual(l.Count, 2);
    // the INI parser should be transparent to any UTF-8 multi-byte content
    CheckEqual(length(cha), 3, 'utf-8 3 bytes');
    CheckEqual(l.AddFromIni('Tea = ' + cha + #13#10), 1, 'utf-8 value');
    t := 'Tea';
    Check(l.Translate(t));
    CheckEqual(t, cha, 'utf-8 passthrough');
    // YAML mapping
    CheckEqual(l.AddFromYaml('Hello: Bonjour'#10'World: Monde'#10), 2, 'yaml');
    t := 'Hello';
    Check(l.Translate(t));
    CheckEqual(t, 'Bonjour', 'yaml did overwrite the INI value');
    t := 'World';
    Check(l.Translate(t));
    CheckEqual(t, 'Monde');
    CheckEqual(l.AddFromYaml('- one'#10'- two'#10), -1, 'yaml array is no table');
    // the relaxed JSON variants are supported by AddFromJson()
    CheckEqual(l.AddFromJson(RawUtf8('{ // a JSONC comment'#10' "Six": "Sixi') + _uE8 + 'me"'#10'}'),
      1, 'jsonc');
    t := 'Six';
    Check(l.Translate(t));
    CheckEqual(t, RawUtf8('Sixi') + _uE8 + 'me');
    CheckEqual(l.AddFromJson(RawUtf8('{ /* JSON5 */ Seven: "Septi') + _uE8 + 'me", }'), 1, 'json5');
    t := 'Seven';
    Check(l.Translate(t));
    CheckEqual(t, RawUtf8('Septi') + _uE8 + 'me');
    CheckEqual(l.AddFromJson('invalid'), -1, 'invalid JSON');
    CheckEqual(l.AddFromJson(''), -1, 'void JSON');
    CheckEqual(l.AddFromJson('["Hello"]'), -1, 'JSON array is no table');
  finally
    l.Free;
  end;
  l := TLanguageFile.Create(lngFrench);
  try
    // AddFromFile() dispatches on the file extension
    CheckEqual(l.AddFromFile(WorkDir + 'i18nnotexisting.json'), -1, 'no file');
    Check(FileFromString('this is no translation file', Fn('txt')));
    CheckEqual(l.AddFromFile(Fn('txt')), -1, 'unknown extension');
    Check(DeleteFile(Fn('txt')));
    Check(FileFromString('msgid "One"'#10'msgstr "Un"'#10, Fn('po')));
    CheckEqual(l.AddFromFile(Fn('po')), 1, '.po');
    Check(DeleteFile(Fn('po')));
    Check(FileFromString('[fr]'#13#10'Two=Deux'#13#10, Fn('ini')));
    CheckEqual(l.AddFromFile(Fn('ini')), 1, '.ini');
    Check(DeleteFile(Fn('ini')));
    Check(FileFromString('Five=Cinq'#10, Fn('msg')));
    CheckEqual(l.AddFromFile(Fn('msg')), 1, '.msg');
    Check(DeleteFile(Fn('msg')));
    Check(FileFromString(BOM_UTF8_CHARS + '{"Three":"Trois"}', Fn('json')));
    CheckEqual(l.AddFromFile(Fn('json')), 1, '.json');
    Check(DeleteFile(Fn('json')));
    Check(FileFromString('Four: Quatre'#10, Fn('yaml')));
    CheckEqual(l.AddFromFile(Fn('yaml')), 1, '.yaml');
    Check(DeleteFile(Fn('yaml')));
    CheckEqual(l.Count, 5, 'po + ini + msg + json + yaml');
    t := 'One';
    Check(l.Translate(t));
    CheckEqual(t, 'Un');
    t := 'Two';
    Check(l.Translate(t));
    CheckEqual(t, 'Deux');
    t := 'Three';
    Check(l.Translate(t));
    CheckEqual(t, 'Trois');
    t := 'Four';
    Check(l.Translate(t));
    CheckEqual(t, 'Quatre');
    t := 'Five';
    Check(l.Translate(t));
    CheckEqual(t, 'Cinq');
  finally
    l.Free;
  end;
  // TLanguageFiles.LoadFromFolder() with several extensions
  folder := EnsureDirectoryExists([WorkDir, 'i18n']);
  Check(folder <> '', 'folder');
  Check(FileFromString(RawUtf8('msgid "Hello"'#10'msgstr "Bonjour"'#10 +
    'msgid "Resume"'#10'msgstr "R') + _uE9 + 'sum' + _uE9 + '"'#10 +
    'msgid "Cafe"'#10'msgstr "Caf' + _uE9 + '"'#10, folder + 'fr.po'));
  Check(FileFromString(RawUtf8('{"Facade":"Fa') + _uE7 + 'ade","Elephant":"' + _uC9 + 'l' + _uE9 + 'phant"}', folder + 'fr.json'));
  Check(FileFromString('Hello=' + cha + #10, folder + 'zh.ini'));
  Check(FileFromString('ignored', folder + 'en.txt'), 'unknown extension');
  Check(FileFromString('ignored', folder + 'nolang.json'), 'unknown iso');
  langs := TLanguageFiles.Create;
  try
    CheckEqual(langs.AddFromFolder(folder), 3, 'fr.po + fr.json + zh.ini');
    Check(langs.Language[lngEnglish] = nil, '.txt is not a translation file');
    Check(langs.Language[lngFrench] <> nil);
    CheckEqual(langs.Language[lngFrench].Count, 5);
    t := 'Hello';
    TLanguageFiles.SetThreadLanguage(lngFrench);
    Check(langs.Translate(t), 'from fr.po');
    CheckEqual(t, 'Bonjour');
    t := 'Resume';
    Check(langs.Translate(t));
    CheckEqual(t, RawUtf8('R') + _uE9 + 'sum' + _uE9);
    t := 'Cafe';
    Check(langs.Translate(t));
    CheckEqual(t, RawUtf8('Caf') + _uE9);
    t := 'Facade';
    Check(langs.Translate(t));
    CheckEqual(t, RawUtf8('Fa') + _uE7 + 'ade');
    t := 'Elephant';
    Check(langs.Translate(t));
    CheckEqual(t, _uC9 + 'l' + _uE9 + 'phant');
    Check(langs.Language[lngChinese] <> nil);
    CheckEqual(langs.Language[lngChinese].Count, 1);
    t := 'Hello';
    TLanguageFiles.SetThreadLanguage(lngChinese);
    Check(langs.Translate(t), 'from zh.ini');
    CheckEqual(t, cha);
  finally
    TLanguageFiles.SetThreadLanguage(lngUndefined);
    langs.Free;
  end;
  Check(DirectoryDelete(folder), 'cleanup');
end;

resourcestring
  // the one and only resourcestring of this test executable we do translate
  RS_I18N_TEST = 'i18n test string';

{$ifdef FPC}
var
  // FPC does allow a global variable to be initialized from a resourcestring,
  // and registers its reference into the RTL _FPC_ResStrInitTables so that
  // SetResourceStrings() refreshes it - this is the FPC_HAS_RESSTRINITS
  // feature, which has no Delphi equivalent since a Delphi resourcestring is
  // no compile-time constant, so can't initialize a global variable
  RS_I18N_VAR: string = RS_I18N_TEST;
{$endif FPC}

procedure TTestCoreProcess.I18nResourceStrings;
var
  langs: TLanguageFiles;
  tr: RawUtf8;
  i: integer;

  function Rs: RawUtf8;
  begin // Delphi resourcestring are plain string and FPC are already CP_UTF8
    StringToUtf8(RS_I18N_TEST, result);
  end;

  {$ifdef FPC}
  function RsVar: RawUtf8;
  begin
    FastSetString(result, pointer(RS_I18N_VAR), length(RS_I18N_VAR));
  end;
  {$endif FPC}

begin
  tr := 'traduit ';
  CheckEqual(Rs, 'i18n test string', 'initial English text');
  {$ifdef FPC}
  CheckEqual(RsVar, 'i18n test string', 'initial variable text');
  AppendUcs4(tr, $8336); // U+8336 = tea ideogram into FPC UTF8 systemcodepage
  {$else}
  {$ifdef UNICODE}
  AppendUcs4(tr, $8336); // U+8336 = tea ideogram into UTF-8/UTF-16 strings
  {$else}
  {$endif UNICODE}
  Append(tr, 'ascii7'); // Delphi 7/2007 AnsiString won't drink any tea 
  {$endif FPC}
  langs := TLanguageFiles.Create;
  try
    Check(langs.Language[lngFrench] = nil);
    CheckEqual(langs.Add(lngFrench, ['i18n test string', tr]), 1);
    Check(langs.Language[lngFrench] <> nil);
    langs.TranslateResourceStrings(lngFrench);
    CheckEqual(Rs, tr, 'resourcestring translated');
    {$ifdef FPC}
    // the FPC_HAS_RESSTRINITS references do follow the translation
    CheckEqual(RsVar, tr, 'variable translated');
    {$endif FPC}
    // a language with no table restores the original English text
    langs.TranslateResourceStrings(lngGerman);
    for i := 1 to 100 do // stress resource cache
      CheckEqual(Rs, 'i18n test string', 'unknown language');
    {$ifdef FPC}
    CheckEqual(RsVar, 'i18n test string', 'variable of unknown language');
    {$endif FPC}
    // switching back and forth is safe, thanks to the ResetResourceTables call
    langs.TranslateResourceStrings(lngFrench);
    for i := 1 to 100 do // stress resource cache
      CheckEqual(Rs, tr, 'translated again');
    {$ifdef FPC}
    CheckEqual(RsVar, tr, 'variable translated again');
    {$endif FPC}
    langs.TranslateResourceStrings(lngUndefined);
    for i := 1 to 100 do // stress resource cache
      CheckEqual(Rs, 'i18n test string', 'ResetResourceTables');
    {$ifdef FPC}
    CheckEqual(RsVar, 'i18n test string', 'variable of no language');
    {$endif FPC}
  finally
    langs.Free;
  end;
  CheckEqual(Rs, 'i18n test string', 'restored');
  {$ifdef FPC}
  CheckEqual(RsVar, 'i18n test string', 'variable restored');
  {$endif FPC}
end;


{ TTestCoreCompression }

procedure MakeHardlyCompressible(p: PByteArray);
var
  i: PtrInt;
  c1, c2: byte;
begin
  c1 := $40;
  c2 := $07;
  for i := 1 to 10240 shr 1 do
  begin
    p[0] := c1;
    p[1] := c2;
    inc(c1);
    if c1 = 0 then
      inc(c2);
    p := @p[2];
  end;
end;

procedure TTestCoreCompression.Setup;
begin
  Data := StringFromFile(Executable.ProgramFileName);
  if length(Data) > 1 shl 20 + 1 shl 10 then
    SetLength(Data, 1 shl 20 + 1 shl 10); // no need to compress more than 1.1MB
  DataFile := WorkDir + 'exe.1mb';
  FileFromString(Data, DataFile);
  MakeHardlyCompressible(FastNewRawByteString(Raw10K, 10240));
  CheckEqual(Crc32String(Raw10K), $BF4C2F58, 'raw10k');
end;

procedure TTestCoreCompression.CleanUp;
begin
  FreeAndNil(M);
  DeleteFile(DataFile);
end;

const
  // regression tests use a const table instead of our runtime-computed array
  c32t: TByteToCardinal = ($00000000, $77073096, $EE0E612C,
    $990951BA, $076DC419, $706AF48F, $E963A535, $9E6495A3, $0EDB8832, $79DCB8A4,
    $E0D5E91E, $97D2D988, $09B64C2B, $7EB17CBD, $E7B82D07, $90BF1D91, $1DB71064,
    $6AB020F2, $F3B97148, $84BE41DE, $1ADAD47D, $6DDDE4EB, $F4D4B551, $83D385C7,
    $136C9856, $646BA8C0, $FD62F97A, $8A65C9EC, $14015C4F, $63066CD9, $FA0F3D63,
    $8D080DF5, $3B6E20C8, $4C69105E, $D56041E4, $A2677172, $3C03E4D1, $4B04D447,
    $D20D85FD, $A50AB56B, $35B5A8FA, $42B2986C, $DBBBC9D6, $ACBCF940, $32D86CE3,
    $45DF5C75, $DCD60DCF, $ABD13D59, $26D930AC, $51DE003A, $C8D75180, $BFD06116,
    $21B4F4B5, $56B3C423, $CFBA9599, $B8BDA50F, $2802B89E, $5F058808, $C60CD9B2,
    $B10BE924, $2F6F7C87, $58684C11, $C1611DAB, $B6662D3D, $76DC4190, $01DB7106,
    $98D220BC, $EFD5102A, $71B18589, $06B6B51F, $9FBFE4A5, $E8B8D433, $7807C9A2,
    $0F00F934, $9609A88E, $E10E9818, $7F6A0DBB, $086D3D2D, $91646C97, $E6635C01,
    $6B6B51F4, $1C6C6162, $856530D8, $F262004E, $6C0695ED, $1B01A57B, $8208F4C1,
    $F50FC457, $65B0D9C6, $12B7E950, $8BBEB8EA, $FCB9887C, $62DD1DDF, $15DA2D49,
    $8CD37CF3, $FBD44C65, $4DB26158, $3AB551CE, $A3BC0074, $D4BB30E2, $4ADFA541,
    $3DD895D7, $A4D1C46D, $D3D6F4FB, $4369E96A, $346ED9FC, $AD678846, $DA60B8D0,
    $44042D73, $33031DE5, $AA0A4C5F, $DD0D7CC9, $5005713C, $270241AA, $BE0B1010,
    $C90C2086, $5768B525, $206F85B3, $B966D409, $CE61E49F, $5EDEF90E, $29D9C998,
    $B0D09822, $C7D7A8B4, $59B33D17, $2EB40D81, $B7BD5C3B, $C0BA6CAD, $EDB88320,
    $9ABFB3B6, $03B6E20C, $74B1D29A, $EAD54739, $9DD277AF, $04DB2615, $73DC1683,
    $E3630B12, $94643B84, $0D6D6A3E, $7A6A5AA8, $E40ECF0B, $9309FF9D, $0A00AE27,
    $7D079EB1, $F00F9344, $8708A3D2, $1E01F268, $6906C2FE, $F762575D, $806567CB,
    $196C3671, $6E6B06E7, $FED41B76, $89D32BE0, $10DA7A5A, $67DD4ACC, $F9B9DF6F,
    $8EBEEFF9, $17B7BE43, $60B08ED5, $D6D6A3E8, $A1D1937E, $38D8C2C4, $4FDFF252,
    $D1BB67F1, $A6BC5767, $3FB506DD, $48B2364B, $D80D2BDA, $AF0A1B4C, $36034AF6,
    $41047A60, $DF60EFC3, $A867DF55, $316E8EEF, $4669BE79, $CB61B38C, $BC66831A,
    $256FD2A0, $5268E236, $CC0C7795, $BB0B4703, $220216B9, $5505262F, $C5BA3BBE,
    $B2BD0B28, $2BB45A92, $5CB36A04, $C2D7FFA7, $B5D0CF31, $2CD99E8B, $5BDEAE1D,
    $9B64C2B0, $EC63F226, $756AA39C, $026D930A, $9C0906A9, $EB0E363F, $72076785,
    $05005713, $95BF4A82, $E2B87A14, $7BB12BAE, $0CB61B38, $92D28E9B, $E5D5BE0D,
    $7CDCEFB7, $0BDBDF21, $86D3D2D4, $F1D4E242, $68DDB3F8, $1FDA836E, $81BE16CD,
    $F6B9265B, $6FB077E1, $18B74777, $88085AE6, $FF0F6A70, $66063BCA, $11010B5C,
    $8F659EFF, $F862AE69, $616BFFD3, $166CCF45, $A00AE278, $D70DD2EE, $4E048354,
    $3903B3C2, $A7672661, $D06016F7, $4969474D, $3E6E77DB, $AED16A4A, $D9D65ADC,
    $40DF0B66, $37D83BF0, $A9BCAE53, $DEBB9EC5, $47B2CF7F, $30B5FFE9, $BDBDF21C,
    $CABAC28A, $53B39330, $24B4A3A6, $BAD03605, $CDD70693, $54DE5729, $23D967BF,
    $B3667A2E, $C4614AB8, $5D681B02, $2A6F2B94, $B40BBE37, $C30C8EA1, $5A05DF1B,
    $2D02EF8D);

function ReferenceCrc32(aCRC32: cardinal; inBuf: pointer; inLen: integer): cardinal;
var
  i: integer;
begin
  // slowest reference version
  result := not aCRC32;
  for i := 1 to inLen do
  begin
    result := c32t[(result xor pByte(inBuf)^) and $ff] xor (result shr 8);
    inc(PByte(inBuf));
  end;
  result := not result;
end;

procedure TTestCoreCompression.Algorithms;
var
  Z: TSynZipCompressor;
  L, n: integer;
  P: PAnsiChar;
  crc2, crc3: Cardinal;
  st: TRawByteStringStream;
  s, tmp: RawByteString;
  gzr: TGZRead;
begin
  Run(InMemoryCompression, self, 'deflate synlz', true, true);
  NotifyProgress(['gzip']);
  Check(crc32(0, @c32t, 5) = $DF4EC16C, 'crc32');
  Check(ReferenceCrc32(0, @c32t, 5) = $DF4EC16C, 'crc32');
  Check(crc32(0, @c32t, 1024) = $6FCF9E13, 'crc32');
  Check(ReferenceCrc32(0, @c32t, 1024) = $6FCF9E13);
  Check(crc32(0, @c32t, 1024 - 5) = $70965738, 'crc32');
  Check(ReferenceCrc32(0, @c32t, 1024 - 5) = $70965738);
  Check(crc32(0, pointer(PtrUInt(@c32t) + 1), 2) = $41D912FF, 'crc32');
  Check(ReferenceCrc32(0, pointer(PtrUInt(@c32t) + 1), 2) = $41D912FF);
  Check(crc32(0, pointer(PtrUInt(@c32t) + 3), 1024 - 5) = $E5FAEC6C, 'crc32');
  Check(CompareMem(@c32t, crc32tab, SizeOf(c32t)), 'crc32tab');
  Check(ReferenceCrc32(0, pointer(PtrUInt(@c32t) + 3), 1024 - 5) = $E5FAEC6C, 'crc32');
  M := TMemoryStream.Create;
  Z := TSynZipCompressor.Create(M, 6, szcfGZ);
  L := length(Data);
  P := Pointer(Data);
  crc0 := 0;
  crc2 := 0;
  crc3 := 0;
  while L <> 0 do
  begin
    if L > 1000 then
      n := 1000
    else
      n := L;
    Z.Write(P^, n); // compress by little chunks to test streaming
    crc0 := crc32(crc0, P, n);
    crc2 := ReferenceCrc32(crc2, P, n);
    crc3 := crc32fast(crc3, P, n);
    inc(P, n);
    dec(L, n);
  end;
  CheckEqual(crc0, ReferenceCrc32(0, Pointer(Data), length(Data)), 'crc32');
  Check(crc0 = Z.CRC, '0crc32');
  Check(crc2 = crc0,  '2crc32');
  Check(crc3 = crc0,  '3crc32');
  Z.Free;
  Check(GZRead(M.Memory, M.Position) = Data, 'gzread');
  crc1 := crc32(0, M.Memory, M.Position);
  Check(gzr.Init(M.Memory, M.Position), 'TGZRead');
  Check({%H-}gzr.uncomplen32 = Cardinal(length(Data)));
  Check(gzr.crc32 = crc0);
  Check(gzr.ToMem = Data, 'ToMem');
  st := TRawByteStringStream.Create;
  try
    Check(gzr.ToStream(st), 'ToStream');
    s := st.DataString;
    Check(s = Data, 'ToStream?');
  finally
    st.Free;
  end;
  SetLength(tmp, gzr.uncomplen32 div 5);
  Check(gzr.ZStreamStart(pointer(tmp), length(tmp)), 'ZStreamStart');
  s := '';
  repeat
    n := gzr.ZStreamNext;
    Check(n >= 0, 'ZStreamNext');
    Append(s, pointer(tmp), n);
  until n = 0;
  Check(gzr.ZStreamDone, 'ZStreamDone');
  Check(gzr.uncomplen32 = Cardinal(length(s)));
  CheckEqual(s, Data);
  s := Data;
  CheckEqual(CompressGZip(s, {compress=}true), 'gzip');
  //FileFromString(s, 'test.plain.gz');
  CheckEqual(CompressGZip(s, {compress=}false), 'gzip');
  //FileFromString(s, 'test.plain');
  CheckEqual(s, Data, 'compressGZip');
  s := Data;
  CheckEqual(CompressDeflate(s, true), 'deflate');
  CheckEqual(CompressDeflate(s, false), 'deflate');
  Check(s = Data, 'CompressDeflate');
  Run(ZipFormat, self, '.zip', true, true);
  Run(ZipEncryption, pointer(0), 'zipcrypt0', true, true);
  Run(ZipEncryption, pointer(1), 'zipcrypt1', true, true);
  Run(ZipEncryption, pointer(2), 'zipcrypt2', true, true);
  Run(ZipEncryption, pointer(3), 'zipcrypt3', true, true);
  Run(ZipEncryption, pointer(4), 'zipcrypt4', true, true);
  Run(Bzip2, self, 'bzip2', true, true);
  Run(_TAlgoCompress, self, 'TAlgoCompress', true, true);
end;

procedure TTestCoreCompression.InMemoryCompression;
var
  tmp: RawByteString;
  hash, crc: cardinal;
  len, i: Integer;
  zlib: boolean;
begin
  Check(Crc32String('TestCRC32') = $2CB8CDF3);
  for zlib := false to true do
    try
      tmp := CompressZipString('TestCRC32', 6, zlib);
      CheckEqual(
        UncompressStream(pointer(tmp), length(tmp), nil, @crc, zlib), 9);
      CheckEqual(crc, $2CB8CDF3, 'no output stream');
    except
      on E: Exception do
        FailedRaised(E, 'UncompressStream(nil)');
    end;
  for i := 1 to 10 do
  begin
    tmp := RandomTextParagraph(1000 * i * i * i);
    len := length(tmp);
    hash := Hash32(tmp);
    CompressZLib(tmp, true);
    Check(len div length(tmp) > 2, 'blobloblu should be compressible');
    CompressZLib(tmp, false);
    CheckHash(tmp, hash, 'CompressZLib');
  end;
  DoSynLZ;
end;

function W(p: PAnsiChar; value, bytes: PtrUInt): PAnsiChar;
  {$ifdef HASINLINE} inline; {$endif}
begin
  PCardinal(p)^ := value; // little-endian, as the .zip format
  result := @p[bytes];
end;

function WS(p: PAnsiChar; const text: RawUtf8): PAnsiChar;
begin
  MoveFast(pointer(text)^, p^, length(text));
  result := @p[length(text)];
end;

procedure TTestCoreCompression.ZipFormat(Sender: TObject);
var
  FN, FN2: TFileName;
  S: TRawByteStringStream;
  zip64: boolean;
  onprog: TOnInfoProgress;

  procedure test(Z: TZipRead; aCount: integer);
  var
    i: integer;
    tmp: RawByteString;
    tmpFN: TFileName;
    local: TLocalFileHeader;
    info: TFileInfoFull;
  begin
    Z.OnProgress := onprog;
    Check(Z.TestAll, 'testall');
    with Z do
    try
      if CheckFailed(Count = aCount, 'count') then
        exit;
      for i := 0 to Count - 1 do
      begin
        if Entry[i].dir64 = nil then
          CheckEqual(Entry[i].dir^.fileInfo.neededVersion, 20, 'neededVersion')
        else
          CheckEqual(Entry[i].dir^.fileInfo.neededVersion, 45, 'neededVersion');
        if Check(RetrieveLocalFileHeader(i, local)) then
          Check(CompareMem(@Entry[i].dir^.fileInfo, @local.fileInfo,
            SizeOf(TFileInfo) - SizeOf(Entry[i].dir^.fileInfo.extraLen)));
      end;
      i := NameToIndex('REP1\ONE.exe');
      Check(i = 0, '0');
      FillcharFast(info, SizeOf(info), 0);
      Check(RetrieveFileInfo(i, info), 'info');
      Check(integer(info.f64.zfullSize) = length(Data), 'siz');
      Check(info.f32.zcrc32 = crc0, 'crc0');
      Check(UnZip(i) = Data, 'unzip1');
      i := NameToIndex('REp2\ident.gz');
      Check(i = 1, 'unzip2');
      Check(RetrieveLocalFileHeader(i, local));
      Check(local.fileInfo.zcrc32 = crc1, 'crc1a');
      tmp := UnZip(i);
      Check(tmp <> '', 'unzip3');
      Check(crc32(0, pointer(tmp), length(tmp)) = crc1, 'crc1b');
      i := NameToIndex(ExtractFileName(DataFile));
      Check(i = 2, 'unzip4');
      Check(UnZip(i) = Data, 'unzip6');
      Check(RetrieveLocalFileHeader(i, local));
      Check(local.fileInfo.zcrc32 = info.f32.zcrc32, 'crc32');
      i := NameToIndex('REp2\ident2.gz');
      Check(i = 3, 'unzip5');
      Check(RetrieveLocalFileHeader(i, local));
      Check(local.fileInfo.zcrc32 = crc1, 'crc1c');
      tmp := UnZip(i);
      Check(tmp <> '', 'unzip7');
      Check(crc32(0, pointer(tmp), length(tmp)) = crc1, 'crc1d');
      if aCount = 4 then
        Exit;
      i := NameToIndex('REP1\twO.exe');
      Check(i = 4, 'unzip8');
      Check(UnZip(i) = Data, 'unzip6');
      tmpFN := TemporaryFileName(WorkDir, 'mormot2zipformat');
      Check(UnZip('REP1\one.exe', tmpFN, true), 'unzipa');
      //Check(StringFromFile(tmpFN) = Data, 'unzipb');
      Check(SameFileContent(DataFile, tmpFN), 'unzipb');
      Check(DeleteFile(tmpFN), 'unzipc');
    finally
      Free;
    end;
  end;

  procedure Prepare(Z: TZipWrite);
  var
    s: TStream;
  begin
    try
      Z.OnProgress := onprog;
      Z.ForceZip64 := zip64;
      Z.AddDeflated('rep1\one.exe', pointer(Data), length(Data));
      Check(Z.Count = 1, 'cnt1');
      s := Z.AddDeflatedStream('rep2\ident.gz');
      try
        s.Write(M.Memory^, M.Position);
      finally
        s.Free;
      end;
      Check(Z.Count = 2, 'cnt2');
      Z.AddDeflated(DataFile);
      Check(Z.Count = 3, 'cnt3');
      Z.AddStored('rep2\ident2.gz', M.Memory, M.Position);
      Check(Z.Count = 4, 'cnt4');
      Check(Z.NeedZip64 = zip64);
    finally
      Z.Free;
    end;
  end;

  procedure StreamLevel0;
  // AddDeflatedStream(..., CompressLevel=0) should create a valid entry
  var
    w: TRawByteStringStream;
    s: TStream;
    z: TZipWrite;
  begin
    w := TRawByteStringStream.Create;
    try
      z := TZipWrite.Create(w);
      try
        s := z.AddDeflatedStream('lvl0.txt', 0, 0);
        try
          s.WriteBuffer(pointer(Data)^, length(Data));
        finally
          s.Free;
        end;
      finally
        z.Free;
      end;
      with TZipRead.Create(pointer(w.DataString), length(w.DataString)) do
      try
        if CheckEqual(Count, 1, 'lvl0 count') then
        begin
          Check(TestAll, 'lvl0 testall');
          Check(UnZip(0) = Data, 'lvl0 unzip');
        end;
      finally
        Free;
      end;
    finally
      w.Free;
    end;
  end;

  procedure Rejected(const content: RawByteString; const ctx: string);
  // CreateFrom() should not alter a file which it is not able to update
  begin
    Check(FileFromString(content, FN2), ctx);
    try
      TZipWrite.CreateFrom(FN2).Free;
      Check(false, ctx);
    except
      on E: ESynZip do
        Check(StringFromFile(FN2) = content, ctx);
    end;
  end;

  procedure InterruptedArchive;
  // EventArchiveZip() should not lose the content of a .zip with no directory
  var
    dir, log, zip: TFileName;
    broken: RawByteString;
    files: TFileNameDynArray;
    i: integer;
  begin
    dir := EnsureDirectoryExists([WorkDir, 'ziplog']);
    log := dir + 'test.log';
    zip := dir + '202601.zip';
    for i := 1 to 3 do
    begin
      Check(FileFromString(Data, log), 'log');
      Check(EventArchiveZip(log, dir + '202601' + PathDelim), 'archive');
      EventArchiveZip('', ''); // close the .zip
      if i > 1 then
        continue;
      // as left by a process killed during EventArchiveZip()
      broken := StringFromFile(zip);
      SetLength(broken, length(broken) - SizeOf(TLastHeader));
      Check(FileFromString(broken, zip), 'broken');
    end;
    with TZipRead.Create(zip) do
    try
      CheckEqual(Count, 2, 'new .zip');
      Check(TestAll, 'new .zip content');
    finally
      Free;
    end;
    files := FileNames(dir, FILES_ALL, [ffoSortByFullName]);
    if CheckEqual(length(files), 2, 'broken .zip') then
      Check(StringFromFile(files[1]) = broken, 'broken .zip content');
    Check(DirectoryDelete(dir), 'cleanup');
  end;

  procedure DataDescriptorLastEntry;
  // some tools (e.g. LibreOffice for .xlsx) set FLAG_DATADESCRIPTOR on all
  // entries: retrieving the last one from a memory buffer should not need fSource
  const
    DATA: array[0..1] of RawUtf8 = ('first content', 'second stored content');
  var
    crc, offs: array[0..1] of cardinal;
    cdoffs, v: cardinal;
    i: PtrInt;
    p: PAnsiChar;
    tmp: TTemp512;
    info: TFileInfoFull;
    fn: TFileName;
    z: TZipRead;
  begin
    p := @tmp;
    for i := 0 to 1 do
    begin
      offs[i] := p - PAnsiChar(@tmp);
      crc[i] := crc32(0, pointer(DATA[i]), length(DATA[i]));
      p := W(p, $04034b50, 4);           // local file header with no crc/sizes
      p := W(p, 20, 2);
      p := W(p, 8, 2);                   // FLAG_DATADESCRIPTOR
      p := W(p, 0, 2);                   // stored
      p := W(p, 0, 4);                   // time+date
      p := W(p, 0, 4);
      p := W(p, 0, 4);
      p := W(p, 0, 4);
      p := W(p, 5, 2);                   // name length
      p := W(p, 0, 2);
      p := WS(p, FormatUtf8('f%.tx', [i]));
      p := WS(p, DATA[i]);
      p := W(p, $08074b50, 4);           // data descriptor
      p := W(p, crc[i], 4);
      p := W(p, length(DATA[i]), 4);
      p := W(p, length(DATA[i]), 4);
    end;
    cdoffs := p - PAnsiChar(@tmp);
    for i := 0 to 1 do
    begin
      p := W(p, $02014b50, 4);           // central directory with crc/sizes
      p := W(p, 20, 2);
      p := W(p, 20, 2);
      p := W(p, 8, 2);                   // FLAG_DATADESCRIPTOR
      p := W(p, 0, 2);
      p := W(p, 0, 4);
      p := W(p, crc[i], 4);
      p := W(p, length(DATA[i]), 4);
      p := W(p, length(DATA[i]), 4);
      p := W(p, 5, 2);
      p := W(p, 0, 4);                   // extra + comment length
      p := W(p, 0, 4);                   // disk + internal attr
      p := W(p, 0, 4);                   // external attr
      p := W(p, offs[i], 4);
      p := WS(p, FormatUtf8('f%.tx', [i]));
    end;
    v := cardinal(p - PAnsiChar(@tmp)) - cdoffs;
    p := W(p, $06054b50, 4);             // last header
    p := W(p, 0, 4);
    p := W(p, 2, 2);
    p := W(p, 2, 2);
    p := W(p, v, 4);
    p := W(p, cdoffs, 4);
    p := W(p, 0, 2);
    CheckHash(@tmp, p - PAnsiChar(@tmp), $032B1637);
    try
      with TZipRead.Create(@tmp, p - PAnsiChar(@tmp)) do
      try
        CheckEqual(Count, 2, 'datadesc count');
        for i := 0 to Count - 1 do
        begin
          Check(RetrieveFileInfo(i, info), 'datadesc info');
          Check(info.f64.offset = offs[i], 'datadesc offset');
          CheckEqual(UnZip(i), DATA[i], 'datadesc unzip');
        end;
      finally
        Free;
      end;
      // append one file: the existing entries are kept in place
      fn := WorkDir + 'datadescriptor-update.zip';
      Check(FileFromBuffer(@tmp, p - PAnsiChar(@tmp), fn));
      with TZipWrite.CreateFrom(fn) do
      try
        Check(Dest.Position = cdoffs, 'datadesc append position');
        AddStored('f2.tx', pointer(DATA[0]), length(DATA[0]));
      finally
        Free;
      end;
      with TZipRead.Create(fn) do
      try
        CheckEqual(Count, 3, 'datadesc append count');
        Check(TestAll, 'datadesc append testall');
        for i := 0 to 1 do
        begin
          Check(Entry[i].fileinfo.offset = offs[i], 'datadesc append offset');
          CheckEqual(UnZip(i), DATA[i], 'datadesc append kept');
        end;
        CheckEqual(UnZip(2), DATA[0], 'datadesc append added');
      finally
        Free;
      end;
      // move f1 over f0, then copy f0 from the original archive
      Check(FileFromBuffer(@tmp, p - PAnsiChar(@tmp), fn));
      z := TZipRead.Create(@tmp, p - PAnsiChar(@tmp));
      try
        with TZipWrite.CreateFromIgnore(fn, ['f0.tx']) do
        try
          AddFromZip(z, 0);
        finally
          Free;
        end;
      finally
        z.Free;
      end;
      with TZipRead.Create(fn) do
      try
        CheckEqual(Count, 2, 'datadesc move count');
        Check(TestAll, 'datadesc move testall');
        CheckEqual(UnZip(0), DATA[1], 'datadesc moved');
        CheckEqual(UnZip(1), DATA[0], 'datadesc copied');
      finally
        Free;
      end;
      Check(DeleteFile(fn));
    except
      on E: Exception do
        FailedRaised(E);
    end;
  end;

  procedure DataDescriptorConsistency;
  const
    PAYLOAD: RawUtf8 = 'descriptor content';
    // Raw DEFLATE of 4096 ASCII A bytes, independently generated with zlib.
    DEFLATED_BYTES: array[0..21] of byte = (
      $ed, $c1, $01, $0d, $00, $00, $00, $c2, $a0, $6c, $ef, $5f,
      $ca, $1e, $0e, $28, $00, $00, $00, $e0, $dd, $00);
  var
    tmp: TTemp512;
    p, cd: PAnsiChar;
    crc, sz, zsz, wrongsize, cdoffs, cdsize, archiveSize: cardinal;
    mode, bad, version, extrasize, method: integer;
    hassig, zip64, empty, deflated: boolean;
    fn: TFileName;
    data: RawUtf8;
    compressed: RawByteString;

    procedure Verify(z: TZipRead; valid: boolean; disk: boolean);
    var
      info: TFileInfoFull;
      dest: TMemoryStream;
    begin
      try
        CheckEqual(z.Count, 1, 'descriptor count');
        Check((z.Entry[0].local = nil) = disk, 'descriptor backing');
        Check(z.RetrieveFileInfo(0, info) = valid, 'descriptor metadata');
        dest := TMemoryStream.Create;
        try
          Check(z.UnZip(0, dest) = valid, 'descriptor stream');
          if valid then
          begin
            Check(info.f64.zzipSize = zsz, 'descriptor compressed');
            Check(info.f64.zfullSize = sz, 'descriptor uncompressed');
            CheckEqual(z.UnZip(0), data, 'descriptor data');
            Check(dest.Size = sz, 'descriptor output');
          end
          else
          begin
            Check(z.UnZip(0) = '', 'descriptor rejected');
            CheckEqual(dest.Size, 0, 'descriptor no output');
          end;
        finally
          dest.Free;
        end;
        Check(z.TestAll = valid, 'descriptor testall');
      finally
        z.Free;
      end;
    end;

    procedure PutSize(value: cardinal);
    begin
      p := W(p, value, 4);
      if zip64 then
        p := W(p, 0, 4);
    end;

  begin
    for mode := 0 to 11 do
    begin
      hassig := mode and 1 <> 0;
      zip64 := mode and 2 <> 0;
      empty := mode and 4 <> 0;
      if empty then
        data := ''
      else
        data := PAYLOAD;
      deflated := mode and 8 <> 0;
      method := 0;
      if deflated then
      begin
        method := 8;
        data := RawUtf8OfChar('A', 4096);
        SetLength(compressed, SizeOf(DEFLATED_BYTES));
        MoveFast(DEFLATED_BYTES, pointer(compressed)^, SizeOf(DEFLATED_BYTES));
      end
      else
        compressed := data;
      sz := length(data);
      zsz := length(compressed);
      if deflated then
        wrongsize := 16 // original #844 reproduction
      else
        wrongsize := sz + 1;
      crc := crc32(0, pointer(data), sz);
      version := 20;
      extrasize := 0;
      if zip64 then
      begin
        version := 45;
        extrasize := 20;
      end;
      // 0=valid, 1=full size, 2=compressed size, 3=CRC,
      // 4=misplaced descriptor, 5=truncated descriptor
      for bad := 0 to 5 do
      begin
        p := @tmp;
        p := W(p, $04034b50, 4);
        p := W(p, version, 2);
        p := W(p, 8, 2); // data descriptor
        p := W(p, method, 2); // stored or deflated
        p := W(p, 0, 4); // date
        p := W(p, 0, 4); // crc
        if zip64 then
        begin
          p := W(p, $ffffffff, 4);
          p := W(p, $ffffffff, 4);
        end
        else
        begin
          p := W(p, 0, 4);
          p := W(p, 0, 4);
        end;
        p := W(p, 5, 2);
        p := W(p, extrasize, 2);
        p := WS(p, 'a.txt');
        if zip64 then
        begin
          p := W(p, 1, 2); // ZIP64 extra
          p := W(p, 16, 2);
          p := W(p, 0, 4);
          p := W(p, 0, 4);
          p := W(p, 0, 4);
          p := W(p, 0, 4);
        end;
        if zsz <> 0 then
        begin
          MoveFast(pointer(compressed)^, p^, zsz);
          inc(p, zsz);
        end;
        if bad = 4 then
          p := W(p, $deadbeef, 4); // descriptor not immediately after data
        if hassig then
          p := W(p, $08074b50, 4);
        p := W(p, crc, 4);
        PutSize(zsz);
        if bad <> 5 then
          PutSize(sz);
        cd := p;
        cdoffs := p - PAnsiChar(@tmp);
        p := W(p, $02014b50, 4);
        p := W(p, version, 2);
        p := W(p, version, 2);
        p := W(p, 8, 2);
        p := W(p, method, 2);
        p := W(p, 0, 4);
        p := W(p, crc, 4);
        if zip64 then
        begin
          p := W(p, $ffffffff, 4);
          p := W(p, $ffffffff, 4);
        end
        else
        begin
          p := W(p, zsz, 4);
          p := W(p, sz, 4);
        end;
        p := W(p, 5, 2);
        p := W(p, extrasize, 2);
        p := W(p, 0, 4); // comment + disk
        p := W(p, 0, 2); // internal attributes
        p := W(p, 0, 4); // external attributes
        p := W(p, 0, 4); // local offset
        p := WS(p, 'a.txt');
        if zip64 then
        begin
          p := W(p, 1, 2);
          p := W(p, 16, 2);
          PutSize(sz); // uncompressed
          PutSize(zsz); // compressed
        end;
        // independently corrupt only central directory metadata
        case bad of
          1: if zip64 then
               W(cd + 55, wrongsize, 4)
             else
               W(cd + 24, wrongsize, 4);
          2: if zip64 then
               W(cd + 63, zsz + 1, 4)
             else
               W(cd + 20, zsz + 1, 4);
          3: W(cd + 16, crc xor 1, 4);
        end;
        cdsize := p - cd;
        p := W(p, $06054b50, 4);
        p := W(p, 0, 4);
        p := W(p, 1, 2);
        p := W(p, 1, 2);
        p := W(p, cdsize, 4);
        p := W(p, cdoffs, 4);
        p := W(p, 0, 2);
        archiveSize := p - PAnsiChar(@tmp);
        Verify(TZipRead.Create(@tmp, archiveSize), bad = 0, false);
        fn := TemporaryFileName(WorkDir,
          'datadescriptor-consistency', 'zip');
        Check(FileFromBuffer(@tmp, archiveSize, fn));
        try
          Verify(TZipRead.Create(fn, 0, 0, archiveSize - cdoffs),
            bad = 0, true);
        finally
          Check(DeleteFile(fn));
        end;
      end;
    end;
  end;

var
  i, m: integer;
  mem: QWord;
  json, deleted: TStringDynArray;
  minim: TLastHeader; // a void .zip file is just a void last header (22 bytes)
  last64: PLastHeader64;
begin
  if not IsDebuggerPresent then
  begin
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    Check(not ZipTest(Executable.ProgramFileName), 'exe is no zip');
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
  FN := WorkDir + 'void.zip';
  FillCharFast(minim, SizeOf(minim), 0);
  minim.signature := $06054b50; // = PK#5#6 .zip file header - all other = 0
  Check(FileFromBuffer(@minim, SizeOf(minim), fn));
  try
    with TZipRead.Create(FN) do
      try
        CheckEqual(Count, 0, 'void .zip');
      finally
        Free;
      end;
  except
    on E: Exception do
      FailedRaised(E);
  end;
  Check(DeleteFile(FN));
  TZipWrite.Create(FN).Free;
  CheckEqual(FileSize(FN), SizeOf(minim), 'TZipWrite void .zip');
  Check(DeleteFile(FN));
  DataDescriptorLastEntry;
  DataDescriptorConsistency;
  // AddEmptyFolder() should store crc32=0 for a folder entry (no data)
  S := TRawByteStringStream.Create;
  try
    with TZipWrite.Create(S) do
    try
      AddEmptyFolder('emptydir\');
      CheckEqual(Count, 1, 'emptydir1');
    finally
      Free;
    end;
    with TZipRead.Create(pointer(S.DataString), length(S.DataString)) do
    try
      CheckEqual(Count, 1, 'emptydir2');
      Check(Entry[0].dir^.fileInfo.zcrc32 = 0, 'emptydir crc');
      Check(Entry[0].local^.fileInfo.zcrc32 = 0, 'emptydir local crc');
      Check(TestAll, 'emptydir testall');
    finally
      Free;
    end;
  finally
    S.Free;
  end;
  StreamLevel0;
  InterruptedArchive;
  // onprog := TStreamRedirect.ProgressInfoToConsole;
  onprog := TSynLog.ProgressInfo;
  for m := 1 to 2 do
  for zip64 := false to true do
  begin
    mem := 1 shl 20 * m; // test with and without TZipRead.fSource
    if zip64 then
      FN := TemporaryFileName(WorkDir, 'write64', 'zip')
    else
      FN := TemporaryFileName(WorkDir, 'write', 'zip');
    Prepare(TZipWrite.Create(FN));
    test(TZipRead.Create(FN, 0, 0, mem), 4);
    S := TRawByteStringStream.Create;
    try
      Prepare(TZipWrite.Create(S));
      Check(IsContentCompressed(pointer(S.DataString), length(S.DataString)));
      Check(GetMimeContentTypeFromMemory(pointer(S.DataString), length(S.DataString)) = mtZip);
      //FileFromString(S.DataString, FN + 'mem');
      test(TZipRead.Create(pointer(S.DataString), length(S.DataString)), 4);
      if zip64 then
      begin
        last64 := pointer(PAnsiChar(pointer(S.DataString)) + length(S.DataString) -
          SizeOf(TLastHeader) - SizeOf(TLocator64) - SizeOf(TLastHeader64));
        CheckEqual(last64^.signature, $06064b50, 'zip64 signature');
        CheckEqual(last64^.neededVersion, 45, 'zip64 neededVersion');
      end;
    finally
      S.Free;
    end;
    with TZipWrite.CreateFrom(FN, mem, nil, onprog) do
    try
      Check(Count = 4, 'two4');
      AddDeflated('rep1\two.exe', pointer(Data), length(Data));
      Check(Count = 5, 'two5');
    finally
      Free;
    end;
    test(TZipRead.Create(FN, 0, 0, mem), 5);
    with TZipWrite.CreateFromIgnore(FN, ['rep1\two.exe'], 1 shl 20, onprog) do
    try
      CheckEqual(Count, 4, 'last4');
      AddDeflated('rep1\two.exe', pointer(Data), length(Data));
      CheckEqual(Count, 5, 'last5');
    finally
      Free;
    end;
    test(TZipRead.Create(FN), 5);
    FN2 := ChangeFileExt(FN, 'appended.exe');
    if m = 1 then
    begin
      FileFromString(Data, FN2);
      FileAppend(FN2, FN);
    end
    else
    begin
      FileAppend(DataFile, FN, FN2);
      mem := mem * 2;
    end;
    test(TZipRead.Create(FN2, 0, 0, mem), 5);
    Rejected(StringFromFile(FN2), 'not a plain .zip');
    Rejected(copy(StringFromFile(FN), 1, FileSize(FN) - SizeOf(minim)),
      'truncated .zip');
    DeleteFile(FN2);
    if zip64 then
      FN2 := TemporaryFileName(WorkDir, 'json64', 'zip')
    else
      FN2 := TemporaryFileName(WorkDir, 'json', 'zip');
    json := nil;
    deleted := nil;
    with TZipWrite.Create(FN2) do
    try
      OnProgress := onprog;
      AddFolder(WorkDir, '*.json', true, 1);
      CheckUtf8(Count > 2, 'json=%', [Count]);
      for i := 0 to Count - 1 do
      begin
        Check(AddString(json, Ansi7ToString(Entry[i].intName)) = i);
        if (i and 1) = (m - 1) then
          AddString(deleted, json[i]);
        Check(SameTextS(ExtractFileExt(json[i]), '.json'), 'json1');
        Check(SameTextS(ExtractExt(json[i]), '.json'), 'json2');
        Check(SameTextS(ExtractExt(json[i], true), 'json'), 'json3');
        Check(SameExt(json[i], ['.JSon']) >= 0, 'json4');
        Check(SameExt(json[i], ['JSon'], true) >= 0, 'json5');
        Check(SameExt(json[i], ['.js']) < 0, 'json6');
        Check(HasExt(json[i]), 'ext');
      end;
    finally
      Free;
    end;
    with TZipWrite.CreateFromIgnore(
      FN2, TFileNameDynArray(deleted), 1 shl 20, onprog) do
    try
      CheckEqual(Count, length(json) - length(deleted));
    finally
      Free;
    end;
    Check(ZipTest(FN2), 'zipjson1a');
    Check(ZipTest(FN2, {notestall=}true), 'zipjson1b');
    for i := 0 to high(json) do
      json[i] := WorkDir + json[i];
    ZipAppendFiles(DataFile, FN2, TFileNameDynArray(json), false, 1);
    Check(ZipTest(FN2), 'zipjson2');
    {$ifdef OSWINDOWS}
    if ZipFile = '' then
    begin
      // to be used by TTestCoreCompression._7Zip below
      ZipFile := WorkDir + 'test1.zip';
      DeleteFile(ZipFile);
      RenameFile(FN, ZipFile);
    end
    else
    {$endif OSWINDOWS}
      DeleteFile(FN);
    DeleteFile(FN2);
  end;
end;

procedure TTestCoreCompression.ZipEncryption(Sender: TObject);
const
  INFOZIP: array[0..151] of byte = (
    $50, $4b, $03, $04, $0a, $00, $09, $00, $00, $00, $26, $a3, $5f, $5d,
    $15, $3f, $91, $3f, $1c, $00, $00, $00, $10, $00, $00, $00, $05, $00,
    $00, $00, $61, $2e, $74, $78, $74, $01, $4d, $91, $b2, $a2, $9e, $8c,
    $23, $5d, $b5, $18, $64, $ea, $89, $3b, $ec, $c5, $f6, $b7, $c1, $78,
    $e8, $6c, $0e, $91, $41, $b7, $5b, $50, $4b, $07, $08, $15, $3f, $91,
    $3f, $1c, $00, $00, $00, $10, $00, $00, $00, $50, $4b, $01, $02, $1e,
    $03, $0a, $00, $09, $00, $00, $00, $26, $a3, $5f, $5d, $15, $3f, $91,
    $3f, $1c, $00, $00, $00, $10, $00, $00, $00, $05, $00, $00, $00, $00,
    $00, $00, $00, $00, $00, $00, $00, $a4, $81, $00, $00, $00, $00, $61,
    $2e, $74, $78, $74, $50, $4b, $05, $06, $00, $00, $00, $00, $01, $00,
    $01, $00, $33, $00, $00, $00, $4f, $00, $00, $00, $00, $00);
  // 'mORMot AES-256' encrypted by 7-Zip "7z a -tzip -mem=AES256 -mx=0
  // -mtm=off -mtc=off -mta=off -pmormot v7.zip b.txt"
  SEVENZIP: array[0..171] of byte = (
    $50, $4b, $03, $04, $33, $00, $01, $00, $63, $00, $00, $00, $21, $00,
    $00, $00, $00, $00, $2a, $00, $00, $00, $0e, $00, $00, $00, $05, $00,
    $0b, $00, $62, $2e, $74, $78, $74, $01, $99, $07, $00, $02, $00, $41,
    $45, $03, $00, $00, $50, $2d, $ad, $63, $1a, $e4, $1d, $ef, $61, $49,
    $c4, $bd, $84, $36, $dc, $32, $cb, $3f, $d7, $8b, $17, $b3, $ba, $81,
    $0a, $4c, $4e, $61, $16, $4d, $d3, $42, $b6, $ab, $c2, $d3, $fb, $18,
    $9a, $d9, $9a, $6b, $50, $4b, $01, $02, $3f, $03, $33, $00, $01, $00,
    $63, $00, $00, $00, $21, $00, $00, $00, $00, $00, $2a, $00, $00, $00,
    $0e, $00, $00, $00, $05, $00, $0b, $00, $00, $00, $00, $00, $00, $00,
    $20, $80, $a4, $81, $00, $00, $00, $00, $62, $2e, $74, $78, $74, $01,
    $99, $07, $00, $02, $00, $41, $45, $03, $00, $00, $50, $4b, $05, $06,
    $00, $00, $00, $00, $01, $00, $01, $00, $3e, $00, $00, $00, $58, $00,
    $00, $00, $00, $00);
  // Independent reference vectors from Xtro-ZIP's MIT-0 AE-3 profile:
  // generated with Python PBKDF2/HKDF/AESGCM, not by mORMot itself.
  // Key = "correct horse battery staple", salt = 00..0f; work factor 60/32.
  // The legacy INFOZIP and SEVENZIP vectors above remain unchanged.
  AE3_PASSWORD = 'correct horse battery staple';
  AE3_STORED: array[0..214] of byte = (
    $50, $4b, $03, $04, $14, $00, $01, $00, $63, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $49, $00, $00, $00, $1d, $00, $00, $00, $09, $00,
    $0d, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99, $09,
    $00, $03, $00, $41, $45, $03, $00, $00, $3c, $00, $00, $01, $02, $03,
    $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $97, $3a,
    $b5, $d7, $be, $45, $cb, $26, $c3, $3a, $74, $33, $04, $88, $97, $60,
    $e4, $a8, $17, $75, $bb, $0b, $f2, $20, $ec, $04, $ca, $36, $88, $5c,
    $7a, $b3, $1b, $2e, $f1, $b2, $08, $e0, $5e, $3d, $11, $8d, $eb, $76,
    $93, $60, $e2, $67, $af, $72, $e5, $8b, $91, $24, $67, $48, $53, $50,
    $4b, $01, $02, $14, $00, $14, $00, $01, $00, $63, $00, $00, $00, $00,
    $00, $00, $00, $00, $00, $49, $00, $00, $00, $1d, $00, $00, $00, $09,
    $00, $0d, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00,
    $00, $00, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99,
    $09, $00, $03, $00, $41, $45, $03, $00, $00, $3c, $00, $50, $4b, $05,
    $06, $00, $00, $00, $00, $01, $00, $01, $00, $44, $00, $00, $00, $7d,
    $00, $00, $00, $00, $00);

  AE3_DEFLATED: array[0..268] of byte = (
    $50, $4b, $03, $04, $14, $00, $01, $00, $63, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $7f, $00, $00, $00, $7a, $16, $00, $00, $09, $00,
    $0d, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99, $09,
    $00, $03, $00, $41, $45, $03, $08, $00, $3c, $00, $00, $01, $02, $03,
    $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $97, $3a,
    $b5, $d7, $be, $45, $cb, $26, $6f, $b5, $e8, $09, $a4, $cc, $e6, $56,
    $41, $4c, $1e, $d8, $d4, $3c, $d0, $dc, $0e, $25, $bc, $37, $ea, $f1,
    $11, $37, $75, $4e, $6c, $dc, $e0, $1a, $81, $17, $ad, $a4, $ae, $db,
    $7a, $a5, $a6, $34, $01, $20, $0f, $24, $e2, $95, $cb, $98, $3e, $28,
    $65, $8b, $9d, $34, $dd, $a3, $7c, $1d, $a6, $27, $31, $80, $16, $38,
    $7b, $e5, $d4, $59, $59, $dc, $64, $30, $00, $8c, $fc, $b2, $8e, $e7,
    $49, $7d, $da, $d1, $30, $82, $71, $78, $b1, $50, $e7, $5f, $92, $76,
    $a3, $1b, $18, $c4, $87, $6f, $84, $9d, $84, $66, $9f, $50, $4b, $01,
    $02, $14, $00, $14, $00, $01, $00, $63, $00, $00, $00, $00, $00, $00,
    $00, $00, $00, $7f, $00, $00, $00, $7a, $16, $00, $00, $09, $00, $0d,
    $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00,
    $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99, $09, $00,
    $03, $00, $41, $45, $03, $08, $00, $3c, $00, $50, $4b, $05, $06, $00,
    $00, $00, $00, $01, $00, $01, $00, $44, $00, $00, $00, $b3, $00, $00,
    $00, $00, $00);

  AE3_EMPTY: array[0..185] of byte = (
    $50, $4b, $03, $04, $14, $00, $01, $00, $63, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $2c, $00, $00, $00, $00, $00, $00, $00, $09, $00,
    $0d, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99, $09,
    $00, $03, $00, $41, $45, $03, $00, $00, $3c, $00, $00, $01, $02, $03,
    $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $97, $3a,
    $b5, $d7, $be, $45, $cb, $26, $98, $81, $c8, $fe, $1a, $8d, $57, $8c,
    $2c, $97, $1c, $6a, $b2, $3c, $02, $d9, $69, $54, $12, $f8, $50, $4b,
    $01, $02, $14, $00, $14, $00, $01, $00, $63, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $2c, $00, $00, $00, $00, $00, $00, $00, $09, $00,
    $0d, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00,
    $00, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99, $09,
    $00, $03, $00, $41, $45, $03, $00, $00, $3c, $00, $50, $4b, $05, $06,
    $00, $00, $00, $00, $01, $00, $01, $00, $44, $00, $00, $00, $60, $00,
    $00, $00, $00, $00);

  AE3_320K: array[0..215] of byte = (
    $50, $4b, $03, $04, $14, $00, $01, $00, $63, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $4a, $00, $00, $00, $1e, $00, $00, $00, $09, $00,
    $0d, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01, $99, $09,
    $00, $03, $00, $41, $45, $03, $00, $00, $20, $00, $00, $01, $02, $03,
    $04, $05, $06, $07, $08, $09, $0a, $0b, $0c, $0d, $0e, $0f, $30, $a6,
    $82, $f9, $be, $45, $cb, $26, $6d, $73, $29, $24, $dc, $92, $dc, $ea,
    $40, $35, $c7, $fa, $36, $9d, $33, $d6, $13, $b5, $e6, $66, $af, $ac,
    $ff, $b3, $64, $0b, $60, $ac, $9b, $ea, $2d, $65, $6f, $9d, $0b, $42,
    $c6, $7b, $53, $04, $b2, $d2, $22, $e5, $81, $10, $69, $44, $b2, $31,
    $50, $4b, $01, $02, $14, $00, $14, $00, $01, $00, $63, $00, $00, $00,
    $00, $00, $00, $00, $00, $00, $4a, $00, $00, $00, $1e, $00, $00, $00,
    $09, $00, $0d, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00, $00,
    $00, $00, $00, $00, $68, $65, $6c, $6c, $6f, $2e, $74, $78, $74, $01,
    $99, $09, $00, $03, $00, $41, $45, $03, $00, $00, $20, $00, $50, $4b,
    $05, $06, $00, $00, $00, $00, $01, $00, $01, $00, $44, $00, $00, $00,
    $7e, $00, $00, $00, $00, $00);
  // If the first stored-fixture GCM tag byte is toggled, this is the
  // independently recomputed valid FIN=HMAC(AUT,'FIN'#0||tamperedTag)[0..3].
  AE3_CHANGED_TAG_FIN: array[0..3] of byte = ($d2, $21, $0e, $8a);
var
  z: TZipRead;
  w: TZipWrite;
  mode: integer;
  zip: RawByteString;
  zipfn: TFileName;
  S: TRawByteStringStream;
  st: TStream;

  function Raised(i: integer): boolean;
  begin
    result := false;
    try
      z.UnZip(i);
    except
      on ESynZip do
        result := true;
    end;
  end;

  procedure Vector(p: pointer; len: integer; const expected: RawUtf8);
  begin
    z := TZipRead.Create(p, len);
    try
      CheckEqual(z.Count, 1, 'vector count');
      z.Password := 'mormot';
      CheckEqual(z.UnZip(0), expected, 'vector');
    finally
      z.Free;
    end;
  end;

  // Authenticate every reference vector once; run additional wrong-password,
  // TestAll and streaming checks only on representative fixtures. Each AE-3
  // operation costs a full 600k (or 320k) PBKDF2-HMAC-SHA256 derivation.
  procedure CheckAe3Vector(p: pointer; len: integer;
    const expected: RawByteString; method, iterations: word;
    CheckPassword, CheckStream: boolean);
  var
    e: PZipReadEntry;
    output: TRawByteStringStream;
  begin
    z := TZipRead.Create(p, len);
    try
      CheckEqual(z.Count, 1, 'AE-3 vector count');
      if z.Count <> 1 then
        exit;
      e := @z.Entry[0];
      Check(e^.aes <> nil, 'AE-3 vector extra');
      if e^.aes <> nil then
      begin
        CheckEqual(e^.aes^.id, $9901, 'AE-3 extra ID');
        CheckEqual(e^.aes^.size, 9, 'AE-3 extra payload size');
        CheckEqual(e^.aes^.version, 3, 'AE-3 version');
        CheckEqual(e^.aes^.vendor, $4541, 'AE-3 vendor');
        CheckEqual(e^.aes^.strength, 3, 'AE-3 AES-256');
        CheckEqual(e^.aes^.method, method, 'AE-3 inner method');
        CheckEqual(e^.aes^.iterations, iterations, 'AE-3 PBKDF2 iterations');
      end;
      CheckEqual(e^.dir^.fileInfo.zzipMethod, 99, 'AE-3 outer method');
      CheckEqual(e^.dir^.fileInfo.zcrc32, 0, 'AE-3 no CRC32');
      Check(e^.fileinfo.zfullSize = QWord(length(expected)),
        'AE-3 uncompressed size');
      Check(e^.fileinfo.zzipSize >= 44, 'AE-3 entry overhead');
      if method = 0 then
        Check(e^.fileinfo.zzipSize = QWord(length(expected) + 44),
          'AE-3 stored size');
      if CheckPassword then
      begin
        Check(Raised(0), 'AE-3 password is required');
        z.Password := 'wrong password';
        Check(Raised(0), 'AE-3 wrong password');
      end;
      z.Password := AE3_PASSWORD;
      if CheckPassword then
        Check(z.TestAll, 'AE-3 reference authentication');
      CheckEqual(z.UnZip(0), expected, 'AE-3 reference plaintext');
      if CheckStream then
      begin
        output := TRawByteStringStream.Create;
        try
          Check(z.UnZip(0, output), 'AE-3 reference streaming');
          CheckEqual(output.DataString, expected, 'AE-3 streamed plaintext');
        finally
          output.Free;
        end;
      end;
    finally
      z.Free;
    end;
  end;

  procedure CheckRead(reader: TZipRead; enc: TZipEncryption);
  begin
    z := reader;
    try
      CheckEqual(z.Count, 5, 'crypt count');
      Check(z.Entry[0].dir^.fileInfo.flags and 1 <> 0, 'encrypted');
      Check((z.Entry[0].aes <> nil) = (enc <> zeZipCrypto), 'aes');
      if (enc = zeAes256Gcm) and (z.Entry[0].aes <> nil) then
      begin
        CheckEqual(z.Entry[0].aes^.version, 3, 'AE-3 version');
        CheckEqual(z.Entry[0].aes^.size, 9, 'AE-3 extra length');
        CheckEqual(z.Entry[0].aes^.strength, 3, 'AE-3 AES-256');
        CheckEqual(z.Entry[0].aes^.iterations, 32, 'AE-3 test work factor');
        CheckEqual(z.Entry[0].dir^.fileInfo.zcrc32, 0, 'AE-3 CRC32');
      end;
      Check(z.Entry[4].dir^.fileInfo.flags and 1 = 0, 'plain');
      Check(Raised(0), 'no password');
      z.Password := 'mormot';
      // The AE-3 reference vector tests wrong passwords and TestAll already.
      // Each UnZip below independently verifies the generated entry's GCM.
      if enc <> zeAes256Gcm then
        Check(Raised(1), 'wrong password');
      Check(not Raised(4), 'plain with password');
      z.Password := 'mORMot';
      if enc <> zeAes256Gcm then
        Check(z.TestAll, 'crypt testall');
      CheckEqual(z.UnZip('crypt\deflated'), Data, 'crypt1');
      CheckEqual(z.UnZip('crypt\stored'), Data, 'crypt2');
      CheckEqual(z.UnZip('crypt\file'), Data, 'crypt3');
      CheckEqual(z.UnZip('crypt\filestored'), Data, 'crypt4');
      CheckEqual(z.UnZip('plain'), Data, 'crypt5');
    finally
      z.Free;
    end;
  end;

  procedure RoundTrip(enc: TZipEncryption);
  var
    off: PtrInt;
    sink: TMemoryStream;
  begin
    S := TRawByteStringStream.Create;
    try
      w := TZipWrite.Create(S);
      try
        w.Password := 'mORMot';
        w.Encryption := enc;
        if enc = zeAes256Gcm then
          w.Ae3Iterations := 320000; // exercise the valid minimum for bulk tests
        w.AddDeflated('crypt\deflated', pointer(Data), length(Data));
        w.AddStored('crypt\stored', pointer(Data), length(Data));
        w.AddDeflated(DataFile, true, Z_USUAL_COMPRESSION, 'crypt\file');
        w.AddStored(DataFile, true, 'crypt\filestored');
        w.Password := '';
        w.AddDeflated('plain', pointer(Data), length(Data));
      finally
        w.Free;
      end;
      zip := S.DataString;
    finally
      S.Free;
    end;
    if zipfn <> '' then
      DeleteFile(zipfn);
    zipfn := TemporaryFileName(WorkDir, 'zipcrypt', 'zip');
    Check(FileFromString(zip, zipfn));
    CheckRead(TZipRead.Create(pointer(zip), length(zip)), enc);
    if enc = zeAes256Gcm then
    begin
      // All four AE-3 writer paths are checked above using the memory reader.
      // Verify both file-backed reader paths with one authenticated entry each,
      // rather than decrypting four entries twice and running TestAll twice.
      z := TZipRead.Create(zipfn);
      try
        CheckEqual(z.Count, 5, 'AE-3 file-backed count');
        z.Password := 'mORMot';
        CheckEqual(z.UnZip('crypt\stored'), Data, 'AE-3 file-backed stored');
      finally
        z.Free;
      end;
      z := TZipRead.Create(zipfn, 0, 0, 1024); // force fSource
      try
        CheckEqual(z.Count, 5, 'AE-3 source-backed count');
        z.Password := 'mORMot';
        CheckEqual(z.UnZip('crypt\deflated'), Data,
          'AE-3 source-backed deflated');
      finally
        z.Free;
      end;
    end
    else
    begin
      // Keep all original AE-1/2 and ZipCrypto regression checks intact.
      CheckRead(TZipRead.Create(zipfn), enc);
      CheckRead(TZipRead.Create(zipfn, 0, 0, 1024), enc);
    end;
    // Corrupt the *first* AE-3 ciphertext, not an arbitrary ZIP offset.
    if enc = zeAes256Gcm then
    begin
      z := TZipRead.Create(pointer(zip), length(zip));
      try
        Check(z.Entry[0].local <> nil, 'AE-3 first entry in memory');
        if z.Entry[0].local = nil then
          exit;
        off := PtrInt(PtrUInt(z.Entry[0].local^.Data) -
          PtrUInt(pointer(zip))) + 24; // AE-3 header is 24 bytes
      finally
        z.Free;
      end;
      Check((off > 0) and (off < length(zip)), 'AE-3 ciphertext offset');
      if (off <= 0) or (off >= length(zip)) then
        exit;
      zip[off + 1] := AnsiChar(ord(zip[off + 1]) xor 1);
    end
    else
      // Preserve the original AE-1/2 and ZipCrypto regression check.
      zip[length(zip) shr 2] := AnsiChar(ord(zip[length(zip) shr 2]) xor 1);
    // AE-3 corrupted vectors already exercise memory-backed TestAll.
    // This generated archive is checked via the distinct file-backed stream.
    if enc <> zeAes256Gcm then
    begin
      z := TZipRead.Create(pointer(zip), length(zip));
      try
        z.Password := 'mORMot';
        Check(not z.TestAll, 'tampered');
      finally
        z.Free;
      end;
    end;
    if enc = zeAes256Gcm then
    begin
      // Exercise CryptAuthenticate() against a file-backed invalid GCM tag.
      DeleteFile(zipfn);
      zipfn := TemporaryFileName(WorkDir, 'zipcrypt', 'zip');
      Check(FileFromString(zip, zipfn), 'AE-3 corrupted file');
      z := TZipRead.Create(zipfn, 0, 0, 1024);
      try
        z.Password := 'mORMot';
        // Memory-backed TestAll rejected the same corrupted entry above.
        // Here the distinct property is that streaming returns no plaintext.
        sink := TMemoryStream.Create;
        try
          Check(not z.UnZip(0, sink), 'AE-3 reject before streamed output');
          CheckEqual(sink.Size, 0, 'AE-3 no unauthenticated plaintext');
        finally
          sink.Free;
        end;
      finally
        z.Free;
      end;
    end;
  end;

  procedure CheckAesWritePolicy(const Plain: RawByteString;
    Mode: integer; enc: TZipEncryption);
  var
    s: TRawByteStringStream;
    w: TZipWrite;
    z: TZipRead;
    st: TStream;
    zip: RawByteString;
    fn: TFileName;
    expected: integer;
    crc: cardinal;
  begin
    fn := TemporaryFileName(WorkDir, 'zip-ae-test-input', 'bin');
    s := TRawByteStringStream.Create;
    try
      w := TZipWrite.Create(s);
      try
        w.Password := 'mORMot';
        w.Encryption := enc;
        // Preserve one default-600k writer assertion. The other generated
        // fixtures use the AE-3 minimum (320k), without changing defaults.
        if (enc = zeAes256Gcm) and
           not ((Mode = 0) and (length(Plain) = 1)) then
          w.Ae3Iterations := 320000;
        case Mode of
          0:
            w.AddStored('data', pointer(Plain), length(Plain));
          1:
            begin
              Check(FileFromString(Plain, fn));
              w.AddStored(fn, true, 'data');
            end;
          2:
            begin
              st := w.AddDeflatedStream('data', 0, 0);
              try
                st.WriteBuffer(pointer(Plain)^, length(Plain));
              finally
                st.Free;
              end;
            end;
          3:
            w.AddDeflated('data', pointer(Plain), length(Plain));
        end;
      finally
        w.Free;
      end;
      zip := s.DataString;
    finally
      s.Free;
      if Mode = 1 then
        DeleteFile(fn);
    end;
    z := TZipRead.Create(pointer(zip), length(zip));
    try
      CheckEqual(z.Count, 1, 'AE count');
      Check(z.Entry[0].aes <> nil, 'AE extra');
      if enc = zeAes256Gcm then
      begin
        expected := 3;
        CheckEqual(z.Entry[0].aes^.size, 9, 'AE-3 extra length');
        if (Mode = 0) and (length(Plain) = 1) then
          CheckEqual(z.Entry[0].aes^.iterations, 60,
            'AE-3 default 600k work factor')
        else
          CheckEqual(z.Entry[0].aes^.iterations, 32,
            'AE-3 minimum 320k test work factor');
        Check(z.Entry[0].fileinfo.zzipSize >= 44, 'AE-3 overhead');
      end
      else if length(Plain) < 20 then
        expected := 2
      else
        expected := 1;
      CheckEqual(z.Entry[0].aes^.version, expected,
        'AE version');
      crc := 0;
      if expected = 1 then
        crc := mormot.lib.z.crc32(0, pointer(Plain), length(Plain));
      CheckEqual(z.Entry[0].dir^.fileInfo.zcrc32, crc, 'AE CRC');
      z.Password := 'mORMot';
      CheckEqual(z.UnZip(0), Plain, 'AE roundtrip');
      // Verify that the reader actually checks AE-1 CRC.
      if expected = 1 then
      begin
        z.Entry[0].dir^.fileInfo.zcrc32 := z.Entry[0].dir^.fileInfo.zcrc32 xor 1;
        Check(not z.TestAll, 'AE-1 CRC mismatch');
      end;
    finally
      z.Free;
    end;
  end;

  // Reject malformed AE-3 metadata and payloads, including empty plaintext.
  // A rejection is either an ESynZip or a false result from TestAll.
  procedure Ae3MustReject(const damaged: RawByteString;
    const description: RawUtf8);
  var
    reader: TZipRead;
    rejected: boolean;
  begin
    try
      reader := TZipRead.Create(pointer(damaged), length(damaged));
      try
        reader.Password := AE3_PASSWORD;
        rejected := not reader.TestAll;
      finally
        reader.Free;
      end;
    except
      on Exception do
        rejected := true;
    end;
    CheckUtf8(rejected, description);
  end;

  procedure Ae3ChangeByte(offset: PtrInt; newbyte: byte;
    const description: RawUtf8);
  var
    damaged: RawByteString;
  begin
    SetString(damaged, PAnsiChar(@AE3_320K[0]), SizeOf(AE3_320K));
    Check((offset >= 0) and (offset < length(damaged)),
      'AE-3 fixture offset');
    if (offset < 0) or (offset >= length(damaged)) then
      exit;
    damaged[offset + 1] := AnsiChar(newbyte); // RawByteString is 1-based
    Ae3MustReject(damaged, description);
  end;

  procedure CheckAe3Tampering;
  var
    original, damaged: RawByteString;
    reader: TZipRead;
    dataofs, extraofs, sizeofs, packedlen, tagofs: PtrInt;
  begin
    SetString(original, PAnsiChar(@AE3_320K[0]), SizeOf(AE3_320K));
    reader := TZipRead.Create(pointer(original), length(original));
    try
      Check(reader.Entry[0].local <> nil, 'AE-3 local header in memory');
      Check(reader.Entry[0].aes <> nil, 'AE-3 central AES extra');
      if (reader.Entry[0].local = nil) or
         (reader.Entry[0].aes = nil) then
        exit;
      dataofs := PtrInt(PtrUInt(reader.Entry[0].local^.Data) -
        PtrUInt(pointer(original)));
      extraofs := PtrInt(PtrUInt(reader.Entry[0].aes) -
        PtrUInt(pointer(original)));
      sizeofs := PtrInt(PtrUInt(@reader.Entry[0].dir^.fileInfo.zzipSize) -
        PtrUInt(pointer(original)));
      packedlen := PtrInt(reader.Entry[0].fileinfo.zzipSize);
    finally
      reader.Free;
    end;
    Check((dataofs >= 0) and (dataofs + packedlen <= length(original)) and
      (packedlen >= 44) and (extraofs > 0) and
      (extraofs + 13 <= length(original)) and
      (sizeofs >= 0) and (sizeofs + 4 <= length(original)),
      'AE-3 fixture bounds');
    if (dataofs < 0) or (packedlen < 44) or
       (dataofs + packedlen > length(original)) or
       (extraofs <= 0) or (extraofs + 13 > length(original)) or
       (sizeofs < 0) or (sizeofs + 4 > length(original)) then
      exit;
    tagofs := dataofs + packedlen - 20;
    // Authentication and decryption must cover *all* ciphertext bytes.
    Ae3ChangeByte(dataofs, ord(original[dataofs + 1]) xor 1,
      'AE-3 modified salt');
    Ae3ChangeByte(dataofs + 16, ord(original[dataofs + 17]) xor 1,
      'AE-3 modified password verifier');
    Ae3ChangeByte(dataofs + 20, ord(original[dataofs + 21]) xor 1,
      'AE-3 modified nonce counter');
    Ae3ChangeByte(dataofs + 24, ord(original[dataofs + 25]) xor 1,
      'AE-3 modified ciphertext');
    Ae3ChangeByte(tagofs, ord(original[tagofs + 1]) xor 1,
      'AE-3 modified GCM tag');
    Ae3ChangeByte(tagofs + 19, ord(original[tagofs + 20]) xor 1,
      'AE-3 modified FIN');
    // Recompute FIN for a tampered tag: FIN must pass but GCM must fail.
    SetString(damaged, PAnsiChar(@AE3_320K[0]), SizeOf(AE3_320K));
    damaged[tagofs + 1] := AnsiChar(ord(damaged[tagofs + 1]) xor 1);
    MoveFast(AE3_CHANGED_TAG_FIN, damaged[tagofs + 17], 4);
    Ae3MustReject(damaged, 'AE-3 GCM check with valid FIN');
    // Central-directory AES metadata must be strictly validated before KDF.
    Ae3ChangeByte(extraofs + 2, 7, 'AE-3 wrong extra length');
    Ae3ChangeByte(extraofs + 4, 4, 'AE-3 unknown AES version');
    Ae3ChangeByte(extraofs + 6, 0, 'AE-3 wrong vendor');
    Ae3ChangeByte(extraofs + 8, 2, 'AE-3 wrong strength');
    Ae3ChangeByte(extraofs + 9, 99, 'AE-3 recursive ZIP method');
    Ae3ChangeByte(extraofs + 11, 0, 'AE-3 zero PBKDF2 iterations');
    Ae3ChangeByte(extraofs + 11, 31, 'AE-3 PBKDF2 below minimum');
    Ae3ChangeByte(extraofs + 12, 2, 'AE-3 excessive PBKDF2 iterations');
    // Truncated encrypted entry: underflow must not reach AES-GCM.
    SetString(damaged, PAnsiChar(@AE3_320K[0]), SizeOf(AE3_320K));
    PCardinal(@damaged[sizeofs + 1])^ := 43;
    Ae3MustReject(damaged, 'AE-3 less than 44-byte overhead');
    // An empty encrypted entry still requires its final authentication.
    SetString(damaged, PAnsiChar(@AE3_EMPTY[0]), SizeOf(AE3_EMPTY));
    // The vector has a 52-byte local header, then 24-byte AE-3 header,
    // no ciphertext, then 16-byte tag and four-byte FIN.
    Check(PCardinal(pointer(damaged))^ = $04034b50,
      'AE-3 empty local signature');
    damaged[52 + 44] := AnsiChar(ord(damaged[52 + 44]) xor 1);
    Ae3MustReject(damaged, 'AE-3 empty entry FIN corruption');
  end;

  // Copy an existing encrypted entry *without* re-encryption. This guards
  // the 11-byte AE-1/2 and 13-byte AE-3 variable-length AES extra fields.
  procedure CheckAe3Copy(p: pointer; len: integer;
    const expected, password: RawByteString; version, extrasize: word);
  var
    source, output: TZipRead;
    writer: TZipWrite;
    memory: TRawByteStringStream;
    copied, pack: RawByteString;
  begin
    source := TZipRead.Create(p, len);
    try
      if (version = 3) and (source.Count = 1) and
         (source.Entry[0].local <> nil) then
        SetString(pack, PAnsiChar(source.Entry[0].local^.Data),
          PtrInt(source.Entry[0].fileinfo.zzipSize));
      memory := TRawByteStringStream.Create;
      try
        writer := TZipWrite.Create(memory);
        try
          writer.AddFromZip(source, 0);
        finally
          writer.Free;
        end;
        copied := memory.DataString;
      finally
        memory.Free;
      end;
    finally
      source.Free;
    end;
    output := TZipRead.Create(pointer(copied), length(copied));
    try
      CheckEqual(output.Count, 1, 'AES copy entry count');
      Check(output.Entry[0].aes <> nil, 'AES copy extra');
      if output.Entry[0].aes <> nil then
      begin
        CheckEqual(output.Entry[0].aes^.version, version,
          'AES copy version');
        CheckEqual(output.Entry[0].aes^.size, extrasize,
          'AES copy extra length');
        if version = 3 then
          CheckEqual(output.Entry[0].aes^.iterations, 60,
            'AE-3 copy work factor');
      end;
      if version = 3 then
      begin
        // The original AE-3 vectors are authenticated separately. Byte-for-
        // byte equality is a stronger check that AddFromZip did not modify
        // the encrypted header, ciphertext, GCM tag or FIN while copying.
        Check(length(pack) >= 44, 'AE-3 copy input ciphertext');
        Check(output.Entry[0].local <> nil, 'AE-3 copy local data');
        Check(output.Entry[0].fileinfo.zzipSize = QWord(length(pack)),
          'AE-3 copy ciphertext length');
        if (length(pack) >= 44) and (output.Entry[0].local <> nil) and
           (output.Entry[0].fileinfo.zzipSize = QWord(length(pack))) then
          Check(CompareMem(output.Entry[0].local^.Data, pointer(pack),
            length(pack)), 'AE-3 copied encrypted payload intact');
      end
      else
      begin
        output.Password := password;
        Check(output.TestAll, 'AES copy authentication');
        CheckEqual(output.UnZip(0), expected, 'AES copy plaintext');
      end;
    finally
      output.Free;
    end;
  end;

  // Extract to a private .partial file and publish only after valid AE-3 tag.
  // A corrupted tag must not damage an existing destination.
  procedure CheckAe3PartialFile;
  var
    rawzip: RawByteString;
    inname, outname, tmpname: TFileName;
    reader: TZipRead;
    output: TRawByteStringStream;
  begin
    SetString(rawzip, PAnsiChar(@AE3_320K), SizeOf(AE3_320K));
    inname := WorkDir + 'ae3-partial-fixture.zip';
    outname := WorkDir + 'ae3-partial-result.txt';
    tmpname := outname + '.partial';
    DeleteFile(outname);
    DeleteFile(tmpname);
    try
      Check(FileFromString(rawzip, inname), 'AE-3 partial fixture');
      Check(FileFromString('old content', outname),
        'AE-3 existing destination');
      reader := TZipRead.Create(inname, 0, 0, 128); // force fSource
      try
        reader.Password := AE3_PASSWORD;
        // Force CryptAuthenticate() + DecryptReset() + actual decryption.
        Check(reader.Entry[0].local = nil, 'AE-3 source-backed stream');
        output := TRawByteStringStream.Create;
        try
          Check(reader.UnZip(0, output), 'AE-3 valid two-pass stream');
          CheckEqual(output.DataString,
            'AE-3 custom iterations=320000' + #10,
            'AE-3 two-pass plaintext');
        finally
          output.Free;
        end;
        Check(reader.UnZip(0, outname, {DestDirIsFileName=}true),
          'AE-3 one-pass file extraction');
        CheckEqual(StringFromFile(outname),
          'AE-3 custom iterations=320000' + #10, 'AE-3 published contents');
        Check(not FileExists(tmpname, {FollowLink=}false),
          'AE-3 successful partial renamed');
      finally
        reader.Free;
      end;
      // The 320k stored fixture has a 52-byte local header, 24-byte AE-3
      // header, and 30-byte ciphertext. Corrupt the first byte of its tag.
      rawzip[52 + 24 + 30 + 1] := AnsiChar(ord(rawzip[52 + 24 + 30 + 1]) xor 1);
      Check(FileFromString(rawzip, inname), 'AE-3 tampered fixture');
      Check(FileFromString('keep existing', outname),
        'AE-3 reset existing destination');
      reader := TZipRead.Create(inname, 0, 0, 128);
      try
        reader.Password := AE3_PASSWORD;
        Check(not reader.UnZip(0, outname, {DestDirIsFileName=}true),
          'AE-3 reject corrupted tag before rename');
        CheckEqual(StringFromFile(outname), 'keep existing',
          'AE-3 preserve previous destination');
        Check(not FileExists(tmpname, {FollowLink=}false),
          'AE-3 failed partial removed');
      finally
        reader.Free;
      end;
    finally
      DeleteFile(tmpname);
      DeleteFile(outname);
      DeleteFile(inname);
    end;
  end;

  // Remove a preceding plain entry and move the encrypted entry in-place.
  // This covers CreateFromIgnore() compaction and AES extra field rewrites.
  procedure CheckAe3Compact(p: pointer; len: integer;
    const expected, password: RawByteString; version, extrasize: word);
  var
    source, output: TZipRead;
    writer: TZipWrite;
    memory: TRawByteStringStream;
    input, plain, pack: RawByteString;
    filename: TFileName;
  begin
    plain := 'entry to be removed';
    source := TZipRead.Create(p, len);
    try
      if (version = 3) and (source.Count = 1) and
         (source.Entry[0].local <> nil) then
        SetString(pack, PAnsiChar(source.Entry[0].local^.Data),
          PtrInt(source.Entry[0].fileinfo.zzipSize));
      memory := TRawByteStringStream.Create;
      try
        writer := TZipWrite.Create(memory);
        try
          writer.AddStored('discard.txt', pointer(plain), length(plain));
          writer.AddFromZip(source, 0);
        finally
          writer.Free;
        end;
        input := memory.DataString;
      finally
        memory.Free;
      end;
    finally
      source.Free;
    end;
    filename := TemporaryFileName(WorkDir, 'ae3-compact', 'zip');
    Check(FileFromString(input, filename), 'AES compact fixture');
    try
      writer := TZipWrite.CreateFromIgnore(filename, ['discard.txt']);
      try
        CheckEqual(writer.Count, 1, 'AES compact writer count');
      finally
        writer.Free;
      end;
      output := TZipRead.Create(filename);
      try
        CheckEqual(output.Count, 1, 'AES compact reader count');
        Check(output.Entry[0].aes <> nil, 'AES compact metadata');
        if output.Entry[0].aes <> nil then
        begin
          CheckEqual(output.Entry[0].aes^.version, version,
            'AES compact version');
          CheckEqual(output.Entry[0].aes^.size, extrasize,
            'AES compact extra size');
        end;
        if version = 3 then
        begin
          // Compaction must preserve the complete authenticated payload.
          // AE-3 plaintext is independently verified by its reference vector.
          Check(length(pack) >= 44, 'AE-3 compact input ciphertext');
          Check(output.Entry[0].local <> nil, 'AE-3 compact local data');
          Check(output.Entry[0].fileinfo.zzipSize = QWord(length(pack)),
            'AE-3 compact ciphertext length');
          if (length(pack) >= 44) and (output.Entry[0].local <> nil) and
             (output.Entry[0].fileinfo.zzipSize = QWord(length(pack))) then
            Check(CompareMem(output.Entry[0].local^.Data, pointer(pack),
              length(pack)), 'AE-3 compacted encrypted payload intact');
        end
        else
        begin
          output.Password := password;
          Check(output.TestAll, 'AES compact authentication');
          CheckEqual(output.UnZip(0), expected, 'AES compact plaintext');
        end;
      finally
        output.Free;
      end;
    finally
      DeleteFile(filename);
    end;
  end;

begin
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    case PtrInt(Sender) of // naive-but-efficient-parallelizing-of-the-poor (TM)
      0:
        begin
          CheckEqual(SizeOf(TFileInfoExtraAes), 13, 'AES extra size');
          Vector(@INFOZIP, SizeOf(INFOZIP), 'mORMot ZipCrypto');
          Vector(@SEVENZIP, SizeOf(SEVENZIP), 'mORMot AES-256');
          CheckAe3Vector(@AE3_STORED, SizeOf(AE3_STORED),
            'AE-3 test: small stored file' + #10, 0, 60, true, false);
          CheckAe3Vector(@AE3_EMPTY, SizeOf(AE3_EMPTY), '', 0, 60,
            false, false);
          CheckAe3Vector(@AE3_320K, SizeOf(AE3_320K),
            'AE-3 custom iterations=320000' + #10, 0, 32, false, false);
          zip := '';
          for mode := 1 to 137 do
            Append(zip, 'AE-3 zipped data from mORMot test fixture' + #10);
          CheckAe3Vector(@AE3_DEFLATED, SizeOf(AE3_DEFLATED), zip, 8, 60,
            false, true);
        end;
      1:
        begin
          CheckAe3Copy(@SEVENZIP, SizeOf(SEVENZIP), 'mORMot AES-256',
            'mormot', 2, 7);
          CheckAe3Copy(@AE3_STORED, SizeOf(AE3_STORED),
            'AE-3 test: small stored file' + #10, AE3_PASSWORD, 3, 9);
          CheckAe3Copy(@AE3_DEFLATED, SizeOf(AE3_DEFLATED),
            zip, AE3_PASSWORD, 3, 9);
          CheckAe3Compact(@SEVENZIP, SizeOf(SEVENZIP), 'mORMot AES-256',
            'mormot', 2, 7);
          CheckAe3Compact(@AE3_STORED, SizeOf(AE3_STORED),
            'AE-3 test: small stored file' + #10, AE3_PASSWORD, 3, 9);
          CheckAe3Tampering;
          CheckAe3PartialFile;
        end;
      2:
        begin
          S := TRawByteStringStream.Create;
          try
            w := TZipWrite.Create(S);
            try
              Check(w.Encryption = zeAes256, 'default encryption');
              w.Password := 'mORMot';
              // AES-CTR encrypts on the fly: AddDeflatedStream is supported
              st := w.AddDeflatedStream('crypt\stream');
              st.WriteBuffer(pointer(Data)^, length(Data));
              st.Free;
              // ZipCrypto needs the crc32 ahead of time: AddDeflatedStream fails
              w.Encryption := zeZipCrypto; // available with mormot.crypt.zip
              Check(w.Encryption = zeZipCrypto, 'set encryption');
              try
                w.AddDeflatedStream('crypt\stream2').Free;
                Check(false, 'zipcrypto stream');
              except
                on ESynZip do
                  CheckEqual(w.Count, 1, 'zipcrypto stream count');
              end;
            finally
              w.Free;
            end;
            zip := S.DataString;
          finally
            S.Free;
          end;
          z := TZipRead.Create(pointer(zip), length(zip));
          try
            CheckEqual(z.Count, 1, 'stream count');
            z.Password := 'mORMot';
            Check(z.TestAll, 'stream testall');
            CheckEqual(z.UnZip(0), Data, 'stream');
          finally
            z.Free;
          end;
          RoundTrip(zeAes256);
          RoundTrip(zeZipCrypto);
        end;
      3:
        RoundTrip(zeAes256Gcm);
      4:
        begin
          for mode := 0 to 3 do
          begin
            CheckAesWritePolicy(RawUtf8OfChar('x', 19), mode, zeAes256);
            CheckAesWritePolicy(RawUtf8OfChar('x', 20), mode, zeAes256);
            CheckAesWritePolicy(RawUtf8OfChar('x', 300), mode, zeAes256);
          end;
          // RoundTrip(zeAes256Gcm) covers stored/deflated data and file writers.
          // Retain the small-payload AE-3 version policy and the distinct streaming
          // writer API, without repeating all four expensive encryption/decryptions.
          CheckAesWritePolicy(RawUtf8OfChar('g', 1), 0, zeAes256Gcm);
          CheckAesWritePolicy(RawUtf8OfChar('g', 201), 2, zeAes256Gcm);
        end;
    end;
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
  if (zipfn <> '') and FileExists(zipfn) then
    Check(DeleteFile(zipfn));
end;

function By1(pattern: byte; n: integer): RawUtf8;
begin
  FillCharFast(FastSetString(result, n)^, n, pattern);
end;

function By4(pattern, n: integer): RawUtf8;
var
  i: PtrInt;
begin
  FastSetString(result, n * 4);
  for i := 0 to n - 1 do
    PIntegerArray(result)[i] := pattern;
end;

procedure TTestCoreCompression.DoSynLZ;

  procedure TestOne(const a: array of RawByteString);
  var
    v, s, t: RawUtf8;
  begin
    Join(a, v);
    s := AlgoSynLZ.Compress(v);
    t := AlgoSynLZ.Decompress(s);
    CheckEqual(t, v, 'AlgoSynLZ');
    s := AlgoRleLZ.Compress(v);
    t := AlgoRleLZ.Decompress(s);
    CheckEqual(t, v, 'AlgoRleLZ');
    s := SynLZComp(v);
    t := SynLZDecomp(s);
    CheckEqual(t, v, 'SynLZComp/Decomp');
  end;

  procedure TestPartial(const hexa, suffix, expected: RawByteString;
    maxOut: integer);
  var
    buffer: array[0..191] of byte;
    count, k: integer;
    outbuf: PAnsiChar;
    compressed: RawByteString;
  begin
    compressed := Join([HumanHexToBin(hexa), suffix]);
    Check((maxOut >= 0) and (maxOut <= SizeOf(buffer) - 16),
      'partial test bound');
    if (maxOut < 0) or (maxOut > SizeOf(buffer) - 16) then
      exit;
    outbuf := @buffer[16]; // guard 16 bytes before the output
    FillCharFast(buffer, SizeOf(buffer), $A5);
    count := SynLZDecompress1partial(pointer(compressed), length(compressed),
      outbuf, maxOut);
    CheckEqual(count, length(expected), 'partial count');
    if expected <> '' then
      Check(CompareMem(outbuf, pointer(expected), length(expected)),
        'partial content');
    for k := 0 to 15 do
      CheckEqual(buffer[k], $A5, 'partial output underflow');
    for k := 16 + maxOut to high(buffer) do
      CheckEqual(buffer[k], $A5, 'partial output overflow');
  end;

var
  s, t: RawByteString;
  i, j, k, n, complen2: integer;
  comp2, dec1: array of byte;
  {$ifdef ASMINTEL}
  comp1, dec2: array of byte;
  complen1: integer;
  {$endif ASMINTEL}
begin
  for i := 0 to 200 do
    TestOne([RawUtf8OfChar(AnsiChar(i), i)]);
  TestOne(['hello', by1(32, 10000), 'hello', by1(32, 1000), 'world']);
  TestOne(['hello', by1($33, 10000), 'hello', by1($33, 1000), 'world']);
  for i := 1 to 150 do
    TestOne(['hello', by1(i, Random32(200)),
             'hello', by1(i, 100 + Random32(200)), 'world']);
  TestOne(['hello', by4($3031333, 10000),
           'hello', by4($3031333, 1000), 'world']);
  for i := 0 to 1000 do
  begin
    s := RawUtf8OfChar(' ', 20);
    t := RandomTextParagraph(i, '.', s);
    FastSetRawByteString(s, pointer(t), length(t)); // =UniqueString
    CheckEqual(CompressSynLZ(s, true), 'synlz');
    CheckEqual(CompressSynLZ(s, false), 'synlz');
    CheckEqual(s, t, 'CompressSynLZ');
    Check(AlgoSynLZ.Decompress(AlgoSynLZ.Compress(s)) = t);
    SetLength(comp2, AlgoSynLZ.Compressdestlen(length(s)));
    complen2 := SynLZCompress1pas(Pointer(s), length(s), pointer(comp2));
    Check(complen2 < length(comp2));
    {$ifdef ASMINTEL}
    // validate the i386/i86_64 asm versions against their pascal reference
    SetLength(comp1, AlgoSynLZ.Compressdestlen(length(s)));
    complen1 := SynLZCompress1(Pointer(s), length(s), pointer(comp1));
    Check(complen1 < length(comp1));
    CheckEqual(complen1, complen2);
    Check(CompareMem(pointer(comp1), pointer(comp2), complen1));
    CheckEqual(SynLZDecompressdestlen(pointer(comp1)), length(s));
    CheckEqual(SynLZDecompressdestlen(pointer(comp2)), length(s));
    SetLength(dec1, Length(s));
    CheckEqual(SynLZDecompress1pas(Pointer(comp1), complen1, pointer(dec1)), length(s));
    Check(CompareMem(pointer(dec1), pointer(s), length(s)));
    SetLength(dec2, Length(s));
    CheckEqual(SynLZDecompress1(Pointer(comp2), complen2, pointer(dec2)), length(s));
    Check(CompareMem(pointer(dec1), pointer(s), length(s)));
    {$endif ASMINTEL}
    CheckEqual(SynLZDecomp(SynLZComp(s)), s, 'SynLZDecomp');
  end;
  SetLength(dec1, length(t));
  for j := 0 to length(t) - 1 do
  begin
    FillCharFast(pointer(dec1)^, length(t), 0);
    CheckEqual(SynLZDecompress1partial(pointer(comp2), complen2, Pointer(dec1), j), j);
    Check(CompareMem(pointer(dec1), pointer(t), j));
    CheckEqual(StrLen(pointer(dec1)), j, 'underflow');
    n := 0;
    for k := j to length(t) - 1 do
      if dec1[k] <> 0 then
        inc(n);
    CheckEqual(n, 0, 'overflow');
  end;
  s := Data;
  Check(CompressSynLZ(s, true) = 'synlz');
  Check(Length(s) < Length(Data), 'exelen');
  Check(CompressSynLZ(s, false) = 'synlz');
  CheckEqual(s, Data);
  s := HumanHexToBin('0A000000000041');
  CheckEqual(SynLZDecompressdestlen(pointer(s)), 10);
  dec1[0] := 0;
  CheckEqual(SynLZDecompress1partial(pointer(s), length(s), Pointer(dec1), length(dec1)), 1);
  CheckEqual(dec1[0], $41, 'truncated');
  dec1[0] := 0;
  CheckEqual(SynLZDecompress1partial(pointer(s), length(s), Pointer(dec1), 0), 0);
  CheckEqual(dec1[0], 0, 'partial0');
  // in the ABC fixtures, hash('ABC') = $675, so 5167 encodes a 3-byte match
  // and 506702 encodes an extended 20-byte match
  TestPartial('', '', '',
    8); // missing header
  TestPartial('00', '', '',
    8); // short header
  TestPartial('0000', '', '',
    8); // header alone
  TestPartial('00000000', '', '',
    8); // partial CW
  TestPartial('008000', '', '',
    8); // short extended header
  TestPartial('010000000000', 'ABC', 'ABC',
    16); // ignore advertised size
  TestPartial('0080000000000000', 'ABC', 'ABC',
    16); // extended header
  TestPartial('000001000000', '', '',
    8);  // missing match token
  TestPartial('00000100000010', '', '',
    8);  // one-byte token
  TestPartial('0000010000000000', '', '',
    8);  // unset hash entry
  TestPartial('0000080000004142430000', '', 'ABC',
    16); // invalid after literals
  TestPartial('0000080000004142435067', '', 'ABC',
    16); // missing length byte
  TestPartial('0000080000004142435167', '', 'ABCABC',
    6);  // final 2-byte token
  TestPartial('0000080000004142435167', '', 'ABCABC',
    16); // count < maxOut
  TestPartial('0000080000004142435367', '', 'ABCABCAB',
    16); // overlap
  TestPartial('000008000000414243506702',  '','ABCABCABCABCABCABCABCAB',
    23); // final 3-byte token
  TestPartial('000008000000414243506702', '', 'ABCA',
    4);  // clipped match
  TestPartial('000008000000414243506702', '', 'ABCABCA',
    7);
  TestPartial('00001800000041424351675167', '', 'ABCABCABC',
    16); // consecutive matches/hash
  TestPartial('0000080000004142435167', '123456789', 'ABCABC123456789',
   15);  // 8-byte match fast path
  // literal runs across a 32-bit control-word boundary
  TestPartial('000000000000' +
    '4141414141414141414141414141414141414141414141414141414141414141' +
    '00000000', 'Z', Join([RawUtf8OfChar('A', 32), 'Z']), 64);
  TestPartial('000008000000414243506702', '', '', 0); // no writes
end;

procedure TTestCoreCompression._TAlgoCompress(Sender: TObject);

  procedure TestAlgo(algo: TAlgoCompress);
  var
    log, s, t, s2: RawByteString;
    i, plain, comp: integer;
    timer: TPrecisionTimer;
    timecomp, timedecomp: Int64;
  begin
    if algo = nil then
      exit;
    for i := 1 to 50 do
    begin
      t := RawUtf8OfChar(AnsiChar(i), i){%H-}+{%H-}t;
      s := RawUtf8OfChar(AnsiChar(i), i){%H-}+{%H-}s;
      s2 := algo.Compress(s);
      Check(s2 <> '');
      Check(algo.Decompress(s2) = t);
      Check(algo.Decompress(s2, aclSafeSlow) = t);
    end;
    s2 := algo.Decompress(algo.Compress(Raw10K));
    checkUtf8(s2 = Raw10k, 'uncompressible%', [algo]);
    plain := 0;
    comp := 0;
    timecomp := 0;
    timedecomp := 0;
    log := StringFromFile(WorkDir + 'bigTest.log');
    for i := 0 to 100 do
    begin
      t := '';
      s2 := '';
      if log = '' then
        s := copy(Data, 1, i * 800) // first 80KB from executable
      else
        s := log;
      timer.Start;
      t := algo.Compress(s);
      inc(timecomp, timer.StopInMicroSec);
      timer.Start;
      s2 := algo.Decompress(t, aclNoCrcFast);
      inc(timedecomp, timer.StopInMicroSec);
      Check(s2 = s, algo.ClassName);
      Check(algo.Decompress(t) = s, algo.ClassName);
      if (log <> '') and
         (s2 <> s) then
        FileFromString(s2, WorkDir + 'bigTest' + algo.ClassName + '.log');
      inc(plain, length(s));
      inc(comp, length(t));
      if log <> '' then
        break;
    end;
    AddConsole(format('%s %s->%s: comp %s/s decomp %s/s',
      [algo.ClassName, KB(plain), KB(comp),
       KBNoSpace((plain * Int64(1000 * 1000)) div timecomp),
       KBNoSpace((plain * Int64(1000 * 1000)) div timedecomp)]));
    s2 := algo.Decompress(algo.Compress(s), aclNoCrcFast);
    Check(s2 = s, algo.ClassName);
  end;

var
  i: PtrInt;
  h: array[0 .. 3] of byte;
begin
  // length-aware raw header parsing (never allocate or decode a body)
  FillChar(h, SizeOf(h), 0);
  h[0] := 16;
  CheckEqual(AlgoSynLZ.AlgoDecompressDestLen(@h, 0), 0);
  CheckEqual(AlgoSynLZ.AlgoDecompressDestLen(@h, 1), 0);
  CheckEqual(AlgoSynLZ.AlgoDecompressDestLen(@h, 2), 16);
  h[1] := $80;
  CheckEqual(AlgoSynLZ.AlgoDecompressDestLen(@h, 2), 0);
  CheckEqual(AlgoSynLZ.AlgoDecompressDestLen(@h, 3), 0);
  h[2] := 1;
  CheckEqual(AlgoSynLZ.AlgoDecompressDestLen(@h, 4), 32784);
  CheckEqual(AlgoDeflateFast.AlgoDecompressDestLen(nil, 0), 0);
  h[0] := $80;
  CheckEqual(AlgoDeflateFast.AlgoDecompressDestLen(@h, 1), 0);
  CheckEqual(AlgoSynLZ.AlgoID, COMPRESS_SYNLZ);
  CheckEqual(AlgoDeflateFast.AlgoID, COMPRESS_DEFLATEFAST);
  Check(AlgoSynLZ.AlgoName = 'synlz');
  Check(AlgoDeflateFast.AlgoName = 'deflatefast');
  {$ifdef OSWINDOWS}
  if (Lizard = nil) and
     FileExists(Executable.ProgramFilePath + LIZARD_LIB_NAME) then
    Lizard := TSynLizardDynamic.Create;
  {$endif OSWINDOWS}
  // validate all registered compression classes
  for i := 0 to high(SynCompressAlgos) do
    TestAlgo(SynCompressAlgos[i]);
end;

const
  // .bz2 samples created by the bzip2 1.0.8 reference command line tool
  // - bzip2 -1 of 1 'b' + 2 'c' + 3 'd' + ... + 260 'a', i.e. RLE1 runs
  BZ_RUNS =
    '425A6831314159265359B1F10F650000577FFFFFFFFFFFFFFFFFFFFFFFFFFFFF' +
    'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF840023383515812A2A803F4503F' +
    'D540FD500000001A1A0000000000001880D00000000000340000D34068F50F53' +
    '468D1EA3F54F50C83D4D0D0F53D4CD4F4D34D2240000068FFFF5555000000000' +
    '000000000000000C800000000000000000000000000000000400000000000000' +
    '06800000000000000340000000000000000000000000000000002525500DFA94' +
    'D07EA81FAA0034036A00000000001EA0000681A000D0681A0681A321A1EA001A' +
    '1A681EA001A01A69EA001EA1A1A66A6991EA320082B5DA2D96DB75BEE171B95C' +
    'EE975BB5DEF179BD5EEF97D8182808E5F606080000000000000000040027FAA7' +
    '6DC34FF3B0D151920F8D1111F14251D02B7747EA4E861F931B22F408D54D5484' +
    'ED1AA84B1B67FA9413770E5DBD08D14824E927CA12D781CB56B55BBE7787E4D1' +
    '608300F6A025D73C4672C5AEDFF47C724B101807B500FADB1D036A8588EA797E' +
    '6B101809EA807DC16520AE50F1317E7935880C032A02F18ACDC1B6DC723B3E99' +
    '45880C032A0300FF030983DEB8EE3AFA2C40601950189CC69B66FDC2E7F7BD9F' +
    '55880C032A01FF3FAC6F9389E9B98E78B10140BA40CD6A7710D9DEAB46CE2496' +
    '100A05D2068F63BFE669A21AB11EED6100A05D406A21B791507D28CF4484AAC4' +
    '0601950108DE21C42C5B974EE59620300CA80DF723A7DCE0F93D7F2FD49AC201' +
    '40BA4086E84434E4F9DBB872F56100A05D2073E1E262BA4DA37ECEA516100A05' +
    'D2043F79AC6765BFCE4245F2C20140BA40896BE861A4747FEDDCAAC20140BA40' +
    '8A8C62362DC483A78FD6100A05D20366F1CE22FF0E649ECB2C20300CA80751D1' +
    'EEE364DE4B7EFE0B04528460195011F232529E6792BF9FE34588CD28113A09FA' +
    '4072EA45876F1EBE7EC99B2040A413748825EF24DEB128FA55FCB336441E0D06' +
    '8A426131A8875B9BC4DDECB53A0CBE3B0B0375B658EB551A44FE6F2F93800000' +
    '000000000000000000011B07FC5DC914E14242C7C43D94';
  // - bzip2 -9 (one block) and -1 (three blocks) of 25000 'abcdefghij'
  BZ_PATTERN9 =
    '425A683931415926535995A770510030D381003FF0200091100300A550C26704' +
    '9417824A0BD12505F09282C09282C89282D09282D89282FC4941704941317724' +
    '538509095A770510';
  BZ_PATTERN1 =
    '425A68313141592653591ED863B500138701003FF0200070400C029543099C54' +
    '151E550547AA82A3E54151854151954151A54151B54151FAA0A8E2A0A8E98A0A' +
    'C9329ACB7D86BDC00138700801FF81000382006014AA184CE2A0A8F150547B54' +
    '151F2A0A8C2A0A8CAA0A8D2A0A8DAA0A8FD505471505474C50564994D67B229F' +
    'FF0004E2C0400FFC08001A829509A1814AA1826E521518A42A319A42A3450A8C' +
    '142A3250A8D142A3650A8FCA151C2854745DC914E1424122297960';
  // - bzip2 -1 of 'hello', bzip2 -9 of 'world' and of no data
  BZ_HELLO =
    '425A68313141592653591931653D00000081000244A000219A68334D07338BB9' +
    '229C28480C98B29E80';
  BZ_WORLD =
    '425A683931415926535959CE7BCB000002018004049080200030CD00C1A4C071' +
    '7724538509059CE7BCB0';
  BZ_EMPTY =
    '425A683917724538509000000000';

procedure TTestCoreCompression.Bzip2(Sender: TObject);
var
  runs, pattern, bzruns, bz9, bz1, hello, world, empty, s: RawByteString;
  i, n: PtrInt;
  dest: TRawByteStringStream;
  w: TBzip2Writer;
  bak: boolean;

  // decode all content with Read(Chunk), from memory or from a TTrickleStream
  function Decode(const Bz: RawByteString; Chunk: integer;
    Trickle: integer = 0): RawByteString;
  var
    r: TBzip2Reader;
    src: TStream;
    tmp: RawByteString;
    n: integer;
  begin
    result := '';
    src := nil;
    if Trickle = 0 then
      r := TBzip2Reader.Create(pointer(Bz), length(Bz))
    else
    begin
      src := TTrickleStream.Create(Bz, Trickle);
      r := TBzip2Reader.Create(src);
    end;
    try
      SetLength(tmp, Chunk);
      repeat
        n := r.Read(pointer(tmp)^, Chunk);
        Append(result, pointer(tmp), n);
      until n < Chunk; // less than Count bytes only at the end of the input
      CheckEqual(r.Read(pointer(tmp)^, Chunk), 0, 'eof');
      CheckEqual(r.Position, length(result), 'position');
    finally
      r.Free;
      src.Free;
    end;
  end;

  // invalid input should raise EAlgoCompress, but never return wrong data
  function Rejected(const Bz, Expected: RawByteString): boolean;
  begin
    result := true;
    try
      Check(Decode(Bz, 1 shl 20) = Expected, 'wrong data');
      result := false;
    except
      on EAlgoCompress do
        ; // any other exception (e.g. EAccessViolation) is a failure
    end;
  end;

  procedure Corrupt(const Bz, Expected: RawByteString; BitStep: PtrInt);
  var
    i, tested, failed: PtrInt;
    bad: RawByteString;
  begin
    // any truncated input is detected, since the stream ends with its CRC
    for i := 0 to length(Bz) - 1 do
      Check(Rejected(copy(Bz, 1, i), ''), 'truncated');
    // flipped bits: only a few bits (e.g. the final padding) may be unused
    tested := 0;
    failed := 0;
    i := 0;
    while i < length(Bz) * 8 do
    begin
      FastSetRawByteString(bad, pointer(Bz), length(Bz));
      PByteArray(bad)[i shr 3] := PByteArray(bad)[i shr 3] xor (1 shl (i and 7));
      inc(tested);
      if Rejected(bad, Expected) then
        inc(failed);
      inc(i, BitStep);
    end;
    CheckUtf8(failed > tested shr 1, 'rejected=%/%', [failed, tested]);
  end;

  // TAlgoCompress header + TAlgoCompressWithNoDestLen varuint + .bz2 stream
  function Frame(const Plain, Bz: RawByteString): RawByteString;
  var
    len: array[0 .. 7] of byte;
    n: PtrInt;
  begin
    n := PAnsiChar(ToVarUInt32(length(Plain), @len)) - PAnsiChar(@len);
    SetLength(result, 9 + n + length(Bz));
    PCardinal(result)^ := crc32c(0, pointer(Plain), length(Plain));
    PByteArray(result)[4] := COMPRESS_BZIP2;
    MoveFast(len, PByteArray(result)[9], n);
    MoveFast(pointer(Bz)^, PByteArray(result)[9 + n], length(Bz));
    PCardinal(@PByteArray(result)[5])^ :=
      crc32c(0, @PByteArray(result)[9], n + length(Bz));
  end;

begin
  // expected content of the .bz2 samples
  SetLength(runs, 33930); // = 1 + 2 + ... + 260
  n := 0;
  for i := 1 to 260 do
  begin
    FillCharFast(PByteArray(runs)[n], i, ord('a') + i mod 26);
    inc(n, i);
  end;
  CheckEqual(n, length(runs));
  SetLength(pattern, 250000);
  for i := 0 to length(pattern) - 1 do
    PByteArray(pattern)[i] := ord('a') + i mod 10;
  bzruns := HexToBin(BZ_RUNS);
  bz9 := HexToBin(BZ_PATTERN9);
  bz1 := HexToBin(BZ_PATTERN1);
  hello := HexToBin(BZ_HELLO);
  world := HexToBin(BZ_WORLD);
  empty := HexToBin(BZ_EMPTY);
  // decode by chunks crossing the RLE1 runs, from memory or a slow stream
  Check(Decode(bzruns, 1 shl 20) = runs, 'runs');
  Check(Decode(bzruns, 1) = runs, 'runs1');
  Check(Decode(bzruns, 7, 1) = runs, 'runs7');
  Check(Decode(bzruns, 255, 3) = runs, 'runs255');
  Check(Decode(bzruns, 4096, 64) = runs, 'runs4096');
  Check(Decode(bz9, 1 shl 20) = pattern, 'bz9');
  Check(Decode(bz1, 1000, 5) = pattern, 'bz1'); // three blocks
  // concatenated streams, as written e.g. by pbzip2 or in Wikipedia dumps
  CheckEqual(Decode(hello + world, 3), 'helloworld');
  CheckEqual(Decode(hello + empty + world, 3, 1), 'helloworld');
  CheckEqual(Decode(empty, 10), '');
  CheckEqual(Decode(empty + empty, 10, 1), '');
  Check(Decode(bz9 + bz1, 1 shl 20) = pattern + pattern, 'bz9bz1');
  Check(Decode(bz1 + bz9, 65536, 7) = pattern + pattern, 'bz1bz9');
  // invalid or trailing input
  bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    Check(Rejected('', ''), 'void');
    Check(Rejected(hello + 'x', 'hello'), 'garbage');
    Check(Rejected(hello + #0, 'hello'), 'padding');
    s := hello;
    s[4] := '0';
    Check(Rejected(s, 'hello'), 'BZh0');
    s := bz9;
    s[4] := '1'; // a 250000 bytes block is too big for 'BZh1'
    Check(Rejected(s, pattern), 'BZh1');
    Check(Rejected(bz9 + s, pattern + pattern), 'BZh9BZh1');
    s := hello;
    s[length(s) - 1] := AnsiChar(ord(s[length(s) - 1]) xor 1); // stream CRC
    Check(Rejected(s, 'hello'), 'stream crc');
    Corrupt(hello, 'hello', 1);
    Corrupt(bzruns, runs, 11);
    Corrupt(bz1, pattern, 37);
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
  end;
  // TAlgoBzip2 frames, as compressed by libbz2, are decoded in pure pascal
  CheckEqual(AlgoBzip2.AlgoID, COMPRESS_BZIP2);
  Check(AlgoBzip2.AlgoName = 'bzip2');
  s := Frame(runs, bzruns);
  Check(AlgoBzip2.Decompress(s) = runs, 'frame');
  Check(AlgoBzip2.Decompress(s, aclNoCrcFast) = runs, 'nocrc');
  Check(AlgoBzip2.Decompress(s, aclSafeSlow) = runs, 'safe');
  bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    s := Frame(runs + 'x', bzruns);
    Check(AlgoBzip2.Decompress(s) = '', 'longer');
    Check(AlgoBzip2.Decompress(s, aclNoCrcFast) = '', 'longer nocrc');
    s := Frame(runs, bzruns + 'x');
    Check(AlgoBzip2.Decompress(s, aclNoCrcFast) = '', 'trailing nocrc');
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
  end;
  // compression via libbz2, which is an optional dependency
  CheckEqual(SizeOf(TBzStream), {$ifdef CPU64} 80 {$else} 48 {$endif});
  if Bzip2IsAvailable then
  begin
    AddConsole('libbz2 %', [libbz2.bzlibVersion]);
    dest := TRawByteStringStream.Create;
    try
      w := TBzip2Writer.Create(dest, 1);
      try
        i := 0;
        while i < length(runs) do
        begin
          n := MinPtrInt(1000, length(runs) - i);
          CheckEqual(w.Write(PByteArray(runs)[i], n), n);
          inc(i, n);
        end;
        w.Finish;
        CheckUtf8(length(dest.DataString) < 1000, 'size=%',
          [length(dest.DataString)]);
        Check(Decode(dest.DataString, 1 shl 20) = runs, 'writer');
        bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
        TSynLog.Family.ExceptionIgnoreCurrentThread := true;
        try
          try
            w.Write(pointer(runs)^, 1);
            Check(false, 'write after finish');
          except
            on EAlgoCompress do
              ;
          end;
        finally
          TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
        end;
      finally
        w.Free;
      end;
      dest.Clear;
      w := TBzip2Writer.Create(dest); // -9
      try
        w.Write(pointer(pattern)^, length(pattern));
      finally
        w.Free; // calls Finish
      end;
      Check(Decode(dest.DataString, 1 shl 20) = pattern, 'writer9');
    finally
      dest.Free;
    end;
    s := AlgoBzip2.Compress(runs);
    Check(s[5] = AnsiChar(COMPRESS_BZIP2), 'compressed');
    Check(AlgoBzip2.Decompress(s) = runs, 'compressed');
    RandomByteString(1000, s);
    s := AlgoBzip2.Compress(s);
    Check(s[5] = COMPRESS_STORED, 'incompressible');
  end
  else
  begin
    s := AlgoBzip2.Compress(runs);
    Check(s[5] = COMPRESS_STORED, 'no libbz2');
    Check(AlgoBzip2.Decompress(s) = runs, 'no libbz2');
    w := nil;
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      try
        w := TBzip2Writer.Create(nil);
        Check(false, 'no libbz2 writer');
      except
        on EAlgoCompress do
          Check(w = nil);
      end;
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
  end;
end;

{$ifdef OSWINDOWS}

const
  ZIP_EXTS = '*.zip;*.jar;*.docx;*.pptx;*.xlsx;*.xpi;*.odt;*.ods';

procedure TTestCoreCompression.Run7zExtract(const Params: array of const);
var
  fn, pw: RawUtf8;
  f: TFileName;
  ms: TMemoryStream;
begin
  // open archive Params[0] with password Params[1] and extract its first entry
  Check(VarRecToUtf8IsString(Params[0], fn));
  Check(VarRecToUtf8IsString(Params[1], pw));
  Utf8ToFileName(fn, f);
  ms := TMemoryStream.Create;
  try
    New7zReader(f, fhUndefined,
      Executable.ProgramFilePath + '7z.dll', pw).Extract(0, ms);
  finally
    ms.Free;
  end;
end;

procedure TTestCoreCompression.Run7zUpdate(const Params: array of const);
var
  fn, pw: RawUtf8;
  f: TFileName;
  lib: I7zLib;
begin
  // open archive Params[0] for update with password Params[1]
  Check(VarRecToUtf8IsString(Params[0], fn));
  Check(VarRecToUtf8IsString(Params[1], pw));
  Utf8ToFileName(fn, f);
  lib := T7zLib.Create(Executable.ProgramFilePath + '7z.dll');
  lib.NewWriter(f, fhUndefined, pw);
end;

procedure TTestCoreCompression._7Zip;
var
  s: RawByteString;
  lib, folder, newfile1, newfile2: TFileName;
  i: PtrInt;
  tot1, tot2: Int64;
  zlib: I7zLib;
  zin: I7zReader;
  zout: I7zWriter;
  files: TFindFilesDynArray;
begin
  RunWait(true, 120, false); // we need the local expected .zip
  // T7zLib formats detection
  CheckEqual(ToUtf8(T7zLib.FormatGuid(fhGZip)),
             '23170F69-40C1-278A-1000-000110EF0000');
  Check(T7zLib.FormatDetect(Zipfile, {onlyext=}true) = fhZip);
  Check(T7zLib.FormatDetect(Zipfile, false) = fhZip);
  Check(T7zLib.FormatDetect(Executable.ProgramFileName, true) = fhPe);
  Check(T7zLib.FormatDetect(Executable.ProgramFileName, false) = fhPe);
  Check(T7zLib.FormatFileExtension(fhZip) = 'zip');
  Check(T7zLib.FormatFileExtensions(fhZip) = ZIP_EXTS);
  lib := Executable.ProgramFilePath + '7z.dll';
  if FileExists(lib) then
  begin
    // validate I7zReader
    zin := New7zReader(ZipFile, fhUndefined, lib);
    Check(zin.Format = fhZip);
    Check(zin.FormatExt = 'zip');
    Check(zin.FormatExts = ZIP_EXTS);
    CheckEqual(zin.Count, 5, 'count');
    tot1 := 0;
    for i := 0 to zin.Count - 1 do
      inc(tot1, zin.Size[i]);
    {allocconsole; with zin do
      for i := 0 to Count - 1 do
         writeln('fullname=',FullName[i], ' zipname=',ZipName[i],
        ' size=',Size[i], ' packsize=',packsize[i], ' method=',Method[i],
        ' date=', DateTimeToIso8601text(ModDate[i]));}
    zin.SetProgressCallback(Callback7z);
    Tot7z := 0;
    s := zin.Extract('REP1\ONE.exe');
    Check(s = Data, 'one');
    CheckEqual(length(s), Tot7z, 'callbacksizeone');
    Tot7z := 0;
    s := zin.Extract('exe.1mb');
    Check(s = Data, 'exe');
    CheckEqual(length(s), Tot7z, 'callbacksizeexe');
    Tot7z := 0;
    zin.ExtractAll;
    CheckEqual(tot1, Tot7z, 'callbacksize1');
    folder := WorkDir + '7zipout';
    DirectoryDelete(folder);
    Check(FindFiles(folder) = nil);
    Tot7z := 0;
    zin.ExtractAll(folder, {nosubfolder=}true);
    CheckEqual(tot1, Tot7z, 'callbacksize2');
    files := FindFiles(folder);
    CheckEqual(length(files), zin.Count, 'extractto');
    tot2 := 0;
    for i := 0 to high(files) do
      inc(tot2, files[i].Size);
    CheckEqual(tot1, tot2, 'extractsize');
    DirectoryDelete(folder);
    Check(FindFiles(folder) = nil);
    Tot7z := 0;
    zin.Extract('exe.1mb', folder);
    CheckEqual(length(Data), Tot7z, 'extractfileto');
    Check(length(FindFiles(folder)) = 1);
    // validate I7zWriter
    newfile1 := WorkDir + 'from7zadd.zip';
    newfile2 := WorkDir + 'from7zupd.zip';
    zout := New7ZWriter(fhZip, lib);
    zout.AddFile(folder + '\exe.1mb', 'A.1mb');
    zout.AddBuffer('B.1mb', data);
    zout.SaveToFile(newfile1);
    zin := New7zReader(newfile1, fhUndefined, lib);
    CheckEqual(zin.Count, 2);
    zin.SetProgressCallback(Callback7z);
    Tot7z := 0;
    s := zin.Extract('A.1mb');
    Check(s = Data, 'a');
    CheckEqual(length(s), Tot7z, 'callbacksizeexe');
    s := zin.Extract('B.1mb');
    Check(s = Data, 'b');
    s := zin.Extract('C.1mb');
    CheckEqual(s, '', 'c');
    zin := nil; // so that we could change the file
    zout := nil;
    zout := New7zWriter(newfile1, fhUndefined, lib);
    zout.SetProgressCallback(Callback7z);
    Tot7z := 0;
    zout.AddFile(folder + '\exe.1mb', 'C.1mb');
    zout.AddBuffer('A.1mb', copy(Data, 1, 200));
    zout.AddBuffer('void.txt', '');
    {with zout do
      for i := 0 to Count - 1 do
         writeln('fullname=',FullName[i], ' zipname=',ZipName[i],
        ' size=',Size[i], ' packsize=',packsize[i], ' method=',Method[i],
        ' date=', DateTimeToIso8601text(ModDate[i]));}
    CheckEqual(Tot7z, 0);
    Tot7z := 0;
    zout.SaveToFile(newfile2);
    Check(Tot7z <> 0);
    zout := nil; // so that we could read the file
    zlib := T7zLib.Create(lib);
    zin := zlib.NewReader(newfile2);
    CheckEqual(zin.Count, 4);
    s := zin.Extract('A.1mb');
    Check(length(s) = 200, 'ua1');
    Check(CompareMem(pointer(Data), pointer(s), 200), 'ua2');
    s := zin.Extract('B.1mb');
    Check(s = Data, 'ub');
    s := zin.Extract('C.1mb');
    Check(s = Data, 'uc');
    s := zin.Extract('void.txt');
    CheckEqual(s, '', 'uv');
    zin := nil; // so that we could delete the file
    Check(DeleteFile(newfile1));
    Check(DeleteFile(newfile2));
    DirectoryDelete(folder);
    Check(FindFiles(folder) = nil);
    // validate ZipCrypto password and extraction failure detection
    newfile1 := WorkDir + 'pass.zip';
    zout := zlib.NewWriter(fhZip);
    zout.SetPassword('password');
    zout.SetEncryptionMethod(emZipCrypto);
    zout.AddBuffer('A.1mb', Data);
    zout.SaveToFile(newfile1);
    zout := nil;
    // the correct password round-trips the content
    zin := zlib.NewReader(newfile1, fhZip, 'password');
    CheckEqual(zin.Count, 1, 'pw1');
    Check(zin.Extract('A.1mb') = Data, 'pw2');
    zin := nil;
    // a wrong password is reported as failure, not silently swallowed
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      zin := zlib.NewReader(newfile1, fhZip, 'wrongpassword');
      Check(not zin.Extract('A.1mb', folder, {nosubfolder=}true), 'pw3');
      CheckEqual(zin.Extract('A.1mb'), '', 'pw4');
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := false;
    end;
    zin := nil;
    // a wrong password raises E7Zip on direct item extraction
    CheckRaised(Run7zExtract, [newfile1, 'wrongpassword'], E7Zip, 'pw5');
    DirectoryDelete(folder);
    Check(DeleteFile(newfile1));
    // validate a .7z with encrypted headers (7z -mhe=on)
    newfile2 := WorkDir + 'mhe.7z';
    zout := zlib.NewWriter(fh7z);
    zout.SetPassword('password');
    zout.EncryptHeaders7z(true);
    zout.AddBuffer('A.1mb', Data);
    zout.SaveToFile(newfile2);
    zout := nil;
    // without the password, it can neither be opened nor updated
    CheckRaised(Run7zExtract, [newfile2, ''], E7Zip, 'mhe1');
    CheckRaised(Run7zUpdate, [newfile2, ''], E7Zip, 'mhe2');
    // NewWriter() with the password can update the existing archive
    zout := zlib.NewWriter(newfile2, fh7z, 'password');
    zout.SetPassword('password');
    zout.EncryptHeaders7z(true);
    zout.AddBuffer('B.1mb', Data);
    zout.SaveToFile(newfile2);
    zout := nil;
    zin := zlib.NewReader(newfile2, fh7z, 'password');
    CheckEqual(zin.Count, 2, 'mhe3');
    Check(zin.Extract('A.1mb') = Data, 'mhe4');
    Check(zin.Extract('B.1mb') = Data, 'mhe5');
    zin := nil;
    Check(DeleteFile(newfile2));
  end;
  Check(DeleteFile(ZipFile));
end;

function TTestCoreCompression.Callback7z(const sender: I7zArchive;
  current, total: Int64): HRESULT;
begin
  result := S_OK;
  Check(current <= total);
  if Tot7z = 0 then
    Tot7z := total
  else
    CheckEqual(Tot7z, total);
end;

{$endif OSWINDOWS}


initialization
  _uC9 := WinAnsiToUtf8(@UTF8_ACCENTS[0], 1);
  _uE7 := WinAnsiToUtf8(@UTF8_ACCENTS[1], 1);
  _uE8 := WinAnsiToUtf8(@UTF8_ACCENTS[2], 1);
  _uE9 := WinAnsiToUtf8(@UTF8_ACCENTS[3], 1);

  {$ifndef HASDYNARRAYTYPE}
  Rtti.RegisterObjArray(TypeInfo(TSimpleExampleObjArray), TSimpleExample);
  {$endif HASDYNARRAYTYPE}


finalization

end.


