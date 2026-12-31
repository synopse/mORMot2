/// regression tests for RESTful SOA core process
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.soa.core;

interface

{$I ..\src\mormot.defines.inc}

{$ifdef FPC}
  {$define HASPARALOCS} // ParaLocs from typinfo.pp
  // small const records are passed by value, as in mormot.core.interfaces.pas
  {$ifdef ABISYSVX64}
    {$define RECORDBYVALUE}
  {$endif ABISYSVX64}
  {$ifdef ABISYSVA64}
    {$define RECORDBYVALUE}
    {$define HFABYVALUE} // up to 4 double
    {$ifdef OSDARWINARM}
      {$define NORECORDONSTACK} // not supported by value on the macOS stack
    {$endif OSDARWINARM}
  {$endif ABISYSVA64}
{$else}
  {$ifdef ISDELPHI13}
    {$ifdef CPUINTEL}
      {$define HASPARALOCS} // GetParamLocs() from System.Rtti.pas
    {$endif CPUINTEL}
  {$endif ISDELPHI13}
{$endif FPC}

uses
  sysutils,
  classes,
  {$ifdef HASPARALOCS}
  {$ifdef FPC}
  typinfo,
  {$else}
  System.Rtti,
  {$endif FPC}
  {$endif HASPARALOCS}
  mormot.core.base,
  mormot.core.os,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.crypt.core,
  mormot.core.data,
  mormot.core.variants,
  mormot.core.json,
  mormot.core.fmt,
  mormot.core.log,
  mormot.core.perf,
  mormot.core.search,
  mormot.core.mustache,
  mormot.core.test,
  mormot.core.threads,
  mormot.core.interfaces,
  mormot.core.mvc,
  mormot.crypt.jwt,
  mormot.net.client,
  mormot.net.server,
  mormot.net.http,
  mormot.net.relay,
  mormot.net.ws.core,
  mormot.net.ws.client,
  mormot.net.ws.server,
  mormot.db.core,
  mormot.db.nosql.bson,
  mormot.orm.base,
  mormot.orm.core,
  mormot.orm.rest,
  mormot.orm.storage,
  mormot.orm.sqlite3,
  mormot.orm.client,
  mormot.orm.server,
  mormot.soa.core,
  mormot.soa.client,
  mormot.soa.server,
  mormot.soa.codegen,
  mormot.rest.core,
  mormot.rest.client,
  mormot.rest.server,
  mormot.rest.memserver,
  mormot.rest.sqlite3,
  mormot.rest.http.client,
  mormot.rest.http.server,
  mormot.rest.mvc,
  mormot.db.raw.sqlite3,
  mormot.db.raw.sqlite3.static,
  test.core.data,
  test.core.base,
  test.orm.core;

type
   /// a record used by IComplexCalculator.GetCustomer
  TCustomerData = packed record
    Id: Integer;
    AccountNum: RawUtf8;
    Name: RawUtf8;
    Address: RawUtf8;
  end;

  /// a record which is an Homogeneous Floating-point Aggregate (HFA)
  TCoords = packed record
    X, Y: double;
  end;

  TClientSide = (
    csUndefined, csDirect, csServer,
    csMainThread, csBackground, csJsonObject, csSessions, csLocked,
    csCrc32, csCrc32c, csXxHash, csMd5, csSha1, csSha256, csSha512, csSha3,
    csWeak, csBasic, csDbLog, csJsonRpc, csHttp, csHttpLog, csHttpBearer,
    csCustomRtti);

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test basic and high-level remote service calls
  ICalculator = interface(IInvokable)
    ['{9A60C8ED-CEB2-4E09-87D4-4A16F496E5FE}']
    /// add two signed 32 bit integers
    function Add(n1, n2: integer): integer;
    /// multiply two signed 64 bit integers
    function Multiply(n1, n2: Int64): Int64;
    /// substract two floating-point values
    function Subtract(n1, n2: double): double;
    /// convert a currency value into text
    procedure ToText(Value: Currency; var Result: RawUtf8);
    /// convert a floating-point value into text
    function ToTextFunc(Value: double): string;
    /// swap two by-reference floating-point values
    // - would validate pointer use instead of XMM1/XMM2 registers on x86-64
    // - also that /calculator/swap would be processed by ICalculator._Swap()
    procedure _Swap(var n1, n2: double);
    /// test unaligned stack access
    function StackIntMultiply(n1, n2, n3, n4, n5, n6, n7, n8, n9, n10: integer): Int64;
    /// test float stack access
    function StackFloatMultiply(n1, n2, n3, n4, n5, n6, n7, n8, n9, n10: double): Int64;
    /// do some work with strings, sets and enumerates parameters,
    // testing also var (in/out) parameters and set as a function result
    function SpecialCall(Txt: RawUtf8; var Int: integer; var Card: cardinal;
      field: TRttiParserComplexTypes; fields: TRttiParserComplexTypes;
      var options: TServiceInstanceImplementations): TRttiParserComplexTypes;
    /// test integer, strings and wide strings dynamic arrays, together with records
    function ComplexCall(const Ints: TIntegerDynArray;
      const Strs1: TRawUtf8DynArray; var Str2: TWideStringDynArray;
      const Rec1: TVirtualTableModuleProperties; var Rec2: TEntry;
      Float1: double; var Float2: double): TEntry;
    /// a variant is a TVarRec with mixed types so is a pointer even on the SysV ABI
    function VariantCall(const Value: variant): RawUtf8;
    {$ifndef HASNOSTATICRTTI} // Delphi 7/2007 raises "TGuid has no type info"
    /// test small TGuid record and HFA to be passed on registers on the SysV ABI
    function RecordCall(const Uuid: TGuid; const Pos: TCoords): RawJson;
    {$endif HASNOSTATICRTTI}
    /// validates ArgsInputIsOctetStream raw binary upload
    function DirectCall(const Data: RawBlob): integer;
    // validates huge RawJson/RawUtf8
    function RepeatJsonArray(const item: RawUtf8; count: integer): RawJson;
    function RepeatTextArray(const item: RawUtf8; count: integer): RawUtf8;
    // validates IDocList/IDocDict parameters - cannot be in result
    procedure TestDocList(var list: IDocList; const data: variant; out input: IDocList);
    procedure TestDocDict(var dict: IDocDict; const data: variant; out input: IDocDict);
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test remote service calls with objects as parameters (its published
  // properties will be serialized as standard Json objects)
  // - since it inherits from ICalculator interface, it will also test
  // the proper interface inheritance handling (i.e. it will test that
  // ICalculator methods are also available)
  IComplexCalculator = interface(ICalculator)           
    ['{8D0F3839-056B-4488-A616-986CF8D4DEB7}']
    /// customize the server-side execution expectations for this interface
    /// purpose of this method is to substract two complex numbers
    // - using class instances as parameters
    procedure Substract(n1, n2: TComplexNumber; out Result: TComplexNumber);
    /// purpose of this method is to check for boolean handling
    function IsNull(n: TComplexNumber): boolean;
    /// this will test the BLOB kind of remote answer
    function TestBlob(n: TComplexNumber; cs: TClientSide): TServiceCustomAnswer;
    /// test variant kind of parameters
    function TestVariants(const Text: RawUtf8; V1: Variant;
      var V2: variant): variant;
    /// test (maybe huge) RawJson content
    function TestRawJson(len, value: integer; const j: RawJson): RawJson;
    /// test in/out collections
    procedure Collections(Item: TCollTest; var List: TCollTestsI;
      out Copy: TCollTestsI);
    /// returns the thread ID running the method on server side
    function GetCurrentThreadID: PtrUInt;
    /// validate record transmission
    function GetCustomer(CustomerId: Integer;
      out CustomerData: TCustomerData): Boolean;
    //// validate TOrm transmission
    procedure FillPeople(var People: TOrmPeople);
    /// validate array of TOrm transmission
    procedure FillPeoples(n: integer; out People: TOrmPeopleObjArray);
    {$ifndef ABIA64} // FPC doesn't follow the AARCH64 ABI -> fixme
    {$ifndef HASNOSTATICRTTI}
    /// validate simple record transmission
    // - older Delphi versions (e.g. 6-7-2009) do not allow records without
    // nested reference-counted types
    // - CPUAARCH64 has troubles with TConsultNav size and trigger GPF when
    // returned as function result -> Echo is an "out" parameter here
    function EchoRecord(const Nav: TConsultaNav): TConsultaNav;
    {$endif HASNOSTATICRTTI}
    {$endif ABIA64}
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test sicClientDriven implementation pattern: data will remain on
  // the server until the IComplexNumber instance is out of scope
  IComplexNumber = interface(IInvokable)
    ['{29D753B2-E7EF-41B3-B7C3-827FEB082DC1}']
    procedure Assign(aReal, aImaginary: double);
    function GetImaginary: double;
    function GetReal: double;
    procedure SetImaginary(const Value: double);
    procedure SetReal(const Value: double);
    procedure Add(aReal, aImaginary: double);
    property Real: double
      read GetReal write SetReal;
    property Imaginary: double
      read GetImaginary write SetImaginary;
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test sicPerUser implementation pattern
  ITestUser = interface(IInvokable)
    ['{EABB42BF-FD08-444A-BF9C-6B73FA4C4788}']
    function GetContextSessionID: integer;
    function GetContextSessionUser: integer;
    function GetContextSessionGroup: integer;
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test sicPerGroup implementation pattern
  ITestGroup = interface(ITestUser)
    ['{DCBA5A38-62CC-4A52-8639-E709B31DDCE1}']
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test sicPerSession implementation pattern
  ITestSession = interface(ITestUser)
    ['{5237A687-C0B2-46BA-9F39-BEEA7C3AA6A9}']
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test threading implementation pattern
  ITestPerThread = interface(IInvokable)
    ['{202B6C9F-FCCB-488D-A425-5472554FD9B1}']
    function GetContextServiceInstanceID: PtrUInt;
    function GetThreadIDAtCreation: PtrUInt;
    function GetCurrentThreadID: PtrUInt;
    function GetCurrentRunningThreadID: PtrUInt;
  end;

  /// a test value object, used by IUserRepository/ISmsSender interfaces
  // - to test stubing/mocking implementation pattern
  TUser = packed record
    Name: RawUtf8;
    Password: RawUtf8;
    MobilePhoneNumber: RawUtf8;
    ID: Integer;
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test stubing/mocking implementation pattern
  IUserRepository = interface(IInvokable)
    ['{B21E5B21-28F4-4874-8446-BD0B06DAA07F}']
    function GetUserByName(const Name: RawUtf8): TUser;
    procedure Save(const User: TUser);
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - to test stubing/mocking implementation pattern
  ISmsSender = interface(IInvokable)
    ['{8F87CB56-5E2F-437E-B2E6-B3020835DC61}']
    function Send(const Text, Number: RawUtf8): boolean;
  end;

  /// a test interface, used by TTestServiceOrientedArchitecture
  // - a currency result may not use the same register as a double
  IPriceList = interface(IInvokable)
    ['{6E1B6C0B-3E0D-4B0E-9C57-2A4D8F1C7A35}']
    function Price(Count: integer; Marker: double): currency;
  end;

  TServicePriceList = class(TInterfacedObject, IPriceList)
  public
    function Price(Count: integer; Marker: double): currency;
  end;

const
  IID_ICalculator: TGuid = '{9A60C8ED-CEB2-4E09-87D4-4A16F496E5FE}';

type
  TTestServiceInstances = record
    I: ICalculator;
    CC: IComplexCalculator;
    CN: IComplexNumber;
    CU: ITestUser;
    CG: ITestGroup;
    CS: ITestSession;
    CT: ITestPerThread;
    ClientSide: TClientSide;
    ExpectedSessionID: integer;
    ExpectedUserID: integer;
    ExpectedGroupID: integer;
  end;

  TRestClientDBNamed = class(TRestClientDB)
  public
    Name: RawUtf8;
    ClientSide: TClientSide;
  end;

  /// a simple ViewModel/Controller service, used by
  // TTestServiceOrientedArchitecture.MvcViewsMustache
  IMvcViewsService = interface(IInvokable)
    ['{A0D9C7E5-7A3B-4E64-9D28-61C1B0F4C8A2}']
    procedure Welcome(const name: RawUtf8);
  end;

  /// a 40 bytes record, i.e. passed by reference as a pointer on all ABIs
  TStackRecord = record
    A, B, C, D, E: Int64;
  end;

  /// a 24 bytes Homogeneous Floating-point Aggregate (HFA) record
  TCoords3 = record
    X, Y, Z: double;
  end;

  /// a test interface with parameters on the stack, used by
  // TTestServiceOrientedArchitecture.StackParameters
  // - all methods return their parameters as JSON array without brackets
  // - a separated interface to keep ICalculator contract hash untouched
  IStackParams = interface(IInvokable)
    ['{3B0C7E52-25D6-4E8B-9C41-7A2F0E9D61B4}']
    function Ints9(i1, i2, i3, i4, i5, i6, i7, i8, i9: integer): RawUtf8;
    function IntsBools(i1, i2, i3, i4, i5, i6, i7: integer;
      b1, b2: boolean; i8: integer): RawUtf8;
    {$ifndef HASNOSTATICRTTI} // Delphi 7/2007 have no TStackRecord type info
    function Rec6(i1, i2, i3, i4, i5, i6: integer;
      const r: TStackRecord): RawUtf8;
    function Rec7(i1, i2, i3, i4, i5, i6, i7: integer;
      const r: TStackRecord): RawUtf8;
    function Rec8(i1, i2, i3, i4, i5, i6, i7, i8: integer;
      const r: TStackRecord): RawUtf8;
    {$endif HASNOSTATICRTTI}
  end;

  {$ifndef HASNOSTATICRTTI}
  TPoint2S = record
    X, Y: single;
  end;

  // const records bigger than a pointer, as passed by value by FPC in one or
  // two kinds of registers on SysV x64 and aarch64, or as a pointer
  TRecord2D = record
    X, Y: double;
  end;
  TRecord3S = record
    A, B, C: single;
  end;
  TRecord4S = record // nested HFA
    P: TPoint2S;
    Q: array[0..1] of single;
  end;
  TRecordDI = record
    D: double;
    I: Int64;
  end;
  TRecordID = record
    I: integer;
    D: double;
  end;
  TRecordSI = record
    A, B: single;
    I: integer;
  end;
  TRecordIS = record // the first 8 bytes are not a floating point value
    A: single;
    I: integer;
    B, C: single;
  end;
  TRecordDT = record // not a HFA for FPC
    D: double;
    T: TDateTime;
  end;
  TRecord3N = record // nested HFA
    P: TRecord2D;
    D: double;
  end;
  TRecordTI = packed record
    T: RawUtf8;
    I: integer;
  end;
  TRecordBI = packed record // unaligned
    B: byte;
    I: Int64;
  end;
  {$ifdef CPU32}
  TRecord1D = record // not bigger than a pointer on 64-bit
    X: double;
  end;
  {$endif CPU32}
  TRecord2C = record
    A, B: Currency;
  end;
  TRecord3C = record
    A, B, C: Currency;
  end;
  TRecordCD = record
    C: Currency;
    D: Double;
  end;

  /// a test interface with const records, used by
  // TTestServiceOrientedArchitecture.StackParameters
  // - each record is followed by other parameters, with or without enough
  // registers left for the record
  IRecordParams = interface(IInvokable)
    ['{D2A86B1F-93C4-4E07-B5D8-0C6E7F1A2B95}']
    function Guid(const r: TGuid; i: integer; d: double): RawUtf8;
    function TwoGuids(const r, s: TGuid; i: integer): RawUtf8;
    function Doubles2(const r: TRecord2D; i: integer; d: double): RawUtf8;
    function Doubles3(const r: TCoords3; i: integer; d: double): RawUtf8;
    function DoubleDate(const r: TRecordDT; i: integer; d: double): RawUtf8;
    function Hash(const r: THash128; i: integer; d: double): RawUtf8;
    function Singles3(const r: TRecord3S; i: integer; d: double): RawUtf8;
    function Singles4(d1: double; const r: TRecord4S; d: double): RawUtf8;
    function DoubleInt(const r: TRecordDI; i: integer; d: double): RawUtf8;
    function IntDouble(const r: TRecordID; i: integer; d: double): RawUtf8;
    function SinglesInt(const r: TRecordSI; i: integer; d: double): RawUtf8;
    function IntSingles(const r: TRecordIS; i: integer; d: double): RawUtf8;
    function TextInt(const r: TRecordTI; i: integer; d: double): RawUtf8;
    function ByteInt(const r: TRecordBI; i: integer; d: double): RawUtf8;
    {$ifdef CPU32}
    function Double1(const r: TRecord1D; i: integer; d: double): RawUtf8;
    function Double1Last(d1, d2, d3, d4, d5, d6, d7, d8: double;
      const r: TRecord1D; i: integer; j: Int64): RawUtf8;
    {$endif CPU32}
    procedure VarGuid(var r: TGuid; i: integer; d: double);
    function Currencies(const r2: TRecord2C;
      const r3: TRecord3C; const cd: TRecordCD;
      i: integer; d: double): RawUtf8;
    {$ifndef NORECORDONSTACK}
    function CurrenciesLast(i1, i2, i3, i4, i5, i6: integer;
      const r2: TRecord2C; const r3: TRecord3C; i: integer): RawUtf8;
    function Guid3(i1, i2, i3: integer; const r: TGuid;
      i: integer; d: double): RawUtf8;
    function Guid5(i1, i2, i3, i4, i5: integer; const r: TGuid;
      i: integer; d: double): RawUtf8;
    function Doubles2Last(d1, d2, d3, d4, d5, d6, d7: double;
      const r: TRecord2D; i: integer; d: double): RawUtf8;
    function Doubles3Last(d1, d2, d3, d4, d5, d6: double;
      const r: TCoords3; i: integer; d: double): RawUtf8;
    function Singles4Last(d1, d2, d3, d4, d5: double;
      const r: TRecord4S; i: integer; d: double): RawUtf8;
    function DoubleInt6(i1, i2, i3, i4, i5, i6: integer; const r: TRecordDI;
      i: integer; d: double): RawUtf8;
    function DoubleIntLast(d1, d2, d3, d4, d5, d6, d7, d8: double;
      const r: TRecordDI; i: integer; d: double): RawUtf8;
    function TextInt6(b1, b2, b3, b4, b5, b6: boolean; const r: TRecordTI;
      b: boolean; const s: TRecordTI; i: integer): RawUtf8;
    {$endif NORECORDONSTACK}
  end;
  {$endif HASNOSTATICRTTI}

  {$ifdef FPC}
  // FPC has no RTTI about the fields of its bitpacked types
  TRecordBD = bitpacked record
    B: byte;
    D: double; // unaligned
  end;
  TRecordBits = bitpacked record
    A, B: 0 .. 15;
    C: byte;
  end;
  TRecordBitsD = record
    B: TRecordBits;
    D: double;
  end;
  TRecordBitsI = packed record
    B: TRecordBits;
    I: Int64; // unaligned
  end;
  TRecordE = record
    E: extended;
  end;

  /// a bitpacked record is not a supported type
  IBitpacked = interface(IInvokable)
    ['{6F0B3C1D-52E8-4A97-B1D4-3E8C7A90F215}']
    procedure Bits(const r: TRecordBD);
  end;

  /// the location of a const record with a bitpacked member is unknown if this
  // record is passed by value
  IBitpackedMember = interface(IInvokable)
    ['{A37D5E82-1C46-4F0B-9E73-5B2D8F61C04E}']
    procedure Bits(const r: TRecordBitsD);
  end;

  /// those bitpacked members have no impact on how the record is passed
  IBitpackedKnown = interface(IInvokable)
    ['{0E9C4B17-D3A5-4862-8F1E-C75A2B6D4093}']
    procedure BitsVar(var r: TRecordBitsD; i: integer);
    procedure BitsInt(const r: TRecordBitsI; i: integer);
  end;

  /// a x87 value is passed by value on the stack on SysV x64
  IExtendedMember = interface(IInvokable)
    ['{B82F6A94-7E10-4D3C-A65B-19D7E3C0F582}']
    procedure Ext(const r: TRecordE);
  end;
  {$endif FPC}

  {$ifdef NORECORDONSTACK}
  /// a TGuid is passed by value on the stack on aarch64: not supported yet
  IStackGuid = interface(IInvokable)
    ['{8E5D2B61-0C47-4F3A-A1D9-52B6E7C3F048}']
    function Guid(i1, i2, i3, i4, i5, i6, i7, i8: integer;
      const g: TGuid): RawUtf8;
  end;
  {$endif NORECORDONSTACK}

  {$ifndef HASNOSTATICRTTI}
  /// a HFA record after all integer and floating point registers
  // - FPC passes it by value on aarch64-darwin so not supported there yet
  IStackHfa = interface(IInvokable)
    ['{C4A71F09-6B3E-4D25-8E90-1F5D2A7B3C66}']
    function Hfa(i1, i2, i3, i4, i5, i6, i7, i8: integer;
      d1, d2, d3, d4, d5, d6, d7, d8: double; const p: TRecord3N): RawUtf8;
  end;
  {$endif HASNOSTATICRTTI}

  TServiceStackParams = class(TInterfacedObject, IStackParams)
  public
    function Ints9(i1, i2, i3, i4, i5, i6, i7, i8, i9: integer): RawUtf8;
    function IntsBools(i1, i2, i3, i4, i5, i6, i7: integer;
      b1, b2: boolean; i8: integer): RawUtf8;
    {$ifndef HASNOSTATICRTTI}
    function Rec6(i1, i2, i3, i4, i5, i6: integer;
      const r: TStackRecord): RawUtf8;
    function Rec7(i1, i2, i3, i4, i5, i6, i7: integer;
      const r: TStackRecord): RawUtf8;
    function Rec8(i1, i2, i3, i4, i5, i6, i7, i8: integer;
      const r: TStackRecord): RawUtf8;
    {$endif HASNOSTATICRTTI}
  end;

  {$ifndef HASNOSTATICRTTI}
  TServiceRecordParams = class(TInterfacedObject, IRecordParams)
  public
    function Guid(const r: TGuid; i: integer; d: double): RawUtf8;
    function TwoGuids(const r, s: TGuid; i: integer): RawUtf8;
    function Doubles2(const r: TRecord2D; i: integer; d: double): RawUtf8;
    function Doubles3(const r: TCoords3; i: integer; d: double): RawUtf8;
    function DoubleDate(const r: TRecordDT; i: integer; d: double): RawUtf8;
    function Hash(const r: THash128; i: integer; d: double): RawUtf8;
    function Singles3(const r: TRecord3S; i: integer; d: double): RawUtf8;
    function Singles4(d1: double; const r: TRecord4S; d: double): RawUtf8;
    function DoubleInt(const r: TRecordDI; i: integer; d: double): RawUtf8;
    function IntDouble(const r: TRecordID; i: integer; d: double): RawUtf8;
    function SinglesInt(const r: TRecordSI; i: integer; d: double): RawUtf8;
    function IntSingles(const r: TRecordIS; i: integer; d: double): RawUtf8;
    function TextInt(const r: TRecordTI; i: integer; d: double): RawUtf8;
    function ByteInt(const r: TRecordBI; i: integer; d: double): RawUtf8;
    {$ifdef CPU32}
    function Double1(const r: TRecord1D; i: integer; d: double): RawUtf8;
    function Double1Last(d1, d2, d3, d4, d5, d6, d7, d8: double;
      const r: TRecord1D; i: integer; j: Int64): RawUtf8;
    {$endif CPU32}
    procedure VarGuid(var r: TGuid; i: integer; d: double);
    function Currencies(const r2: TRecord2C;
      const r3: TRecord3C; const cd: TRecordCD;
      i: integer; d: double): RawUtf8;
    function CurrenciesLast(i1, i2, i3, i4, i5, i6: integer;
      const r2: TRecord2C; const r3: TRecord3C; i: integer): RawUtf8;
    function Guid3(i1, i2, i3: integer; const r: TGuid;
      i: integer; d: double): RawUtf8;
    function Guid5(i1, i2, i3, i4, i5: integer; const r: TGuid;
      i: integer; d: double): RawUtf8;
    function Doubles2Last(d1, d2, d3, d4, d5, d6, d7: double;
      const r: TRecord2D; i: integer; d: double): RawUtf8;
    function Doubles3Last(d1, d2, d3, d4, d5, d6: double;
      const r: TCoords3; i: integer; d: double): RawUtf8;
    function Singles4Last(d1, d2, d3, d4, d5: double;
      const r: TRecord4S; i: integer; d: double): RawUtf8;
    function DoubleInt6(i1, i2, i3, i4, i5, i6: integer; const r: TRecordDI;
      i: integer; d: double): RawUtf8;
    function DoubleIntLast(d1, d2, d3, d4, d5, d6, d7, d8: double;
      const r: TRecordDI; i: integer; d: double): RawUtf8;
    function TextInt6(b1, b2, b3, b4, b5, b6: boolean; const r: TRecordTI;
      b: boolean; const s: TRecordTI; i: integer): RawUtf8;
  end;
  {$endif HASNOSTATICRTTI}

  /// a test case which will test the interface-based SOA implementation of
  // the mORMot framework
  TTestServiceOrientedArchitecture = class(TSynTestCase)
  protected
    fMain: TRestClientDBNamed;
    fIntercepted: array[TInterfaceMethodExecuteEventStep] of integer;
    procedure Setup; override;
    procedure CleanUp; override;
    procedure Test(const Inst: TTestServiceInstances; Iterations: Cardinal = 700);
    procedure TestHttp(aClient: TRestClientDBNamed; const port: RawUtf8);
    function TestHttpAuthorizedBearer(var Call: TRestUriParams): boolean;
    procedure ClientTest(aClient: TRestClientDBNamed; aRouting: TRestServerUriContextClass;
      aAsJsonObject: boolean; aRunInOtherThread: boolean = false;
      aOptions: TInterfaceMethodOptions = []);
    class procedure CustomReader(var Context: TJsonParserContext; Data: pointer);
    class procedure CustomWriter(W: TJsonWriter; Data: pointer;
      Options: TTextWriterWriteObjectOptions);
    procedure IntSubtractJson(Ctxt: TOnInterfaceStubExecuteParamsJson);
    procedure IntSubtractVariant(Ctxt: TOnInterfaceStubExecuteParamsVariant);
    procedure IntSubtractVariantVoid(Ctxt: TOnInterfaceStubExecuteParamsVariant);
    procedure LevelVariantFixed(Ctxt: TOnInterfaceStubExecuteParamsVariant);
    procedure IntToTextVariant(Ctxt: TOnInterfaceStubExecuteParamsVariant);
    procedure MustacheViewsTranslate(var English: string);
    procedure RestErrorMethod(Ctxt: TRestServerUriContext);
    function RestErrorOverride(Ctxt: TRestServerUriContext; E: Exception): boolean;
    procedure StackParamsJson(Ctxt: TOnInterfaceStubExecuteParamsJson);
    procedure StackParamsCheck(const I: IStackParams; const Context: RawUtf8);
    procedure ExecuteParams(Ctxt: TOnInterfaceStubExecuteParamsJson;
      Info: PRttiInfo; Impl: pointer);
    {$ifndef HASNOSTATICRTTI}
    procedure RecordParamsJson(Ctxt: TOnInterfaceStubExecuteParamsJson);
    procedure RecordParamsCheck(const I: IRecordParams; const Context: RawUtf8);
    {$endif HASNOSTATICRTTI}
    {$ifdef HASPARALOCS}
    procedure ParaLocsCheck(Info: PRttiInfo);
    {$endif HASPARALOCS}
    procedure FactoryGet(const Params: array of const);
    procedure OnIntercept(Sender: TInterfaceMethodExecuteRaw;
      Step: TInterfaceMethodExecuteEventStep);
    procedure InstanceGarbageCollection;
    /// validate OpenApiFromModel() against the actual requests and responses
    procedure OpenApi;
    /// test the caching policies of TMvcRunWithViews.SetCache()
    procedure MvcViewsCache;
  public
    { all threaded callbacks for validating all client side modes }
    /// test the client-side in RESTful mode with values transmitted as Json objects
    procedure ClientSideRESTAsJsonObject(Sender: TObject);
    /// test the client-side in RESTful mode with full SQlite3 session statistics
    procedure ClientSideRESTSessionsStats(Sender: TObject);
    /// test the client-side implementation with threading options
    procedure ClientSideRESTThread(Sender: TObject);
    /// test the client-side implementation with any hash URI signature
    procedure ClientSideRESTSign(Sender: TObject);
    /// test the client-side implementation using TRestServerAuthentication*
    procedure ClientSideRESTAuth(Sender: TObject);
    /// test the client-side in RESTful mode with all calls logged in a table
    procedure ClientSideRESTServiceLogToDB(Sender: TObject);
    /// test the client-side implementation in Json-RPC mode
    procedure ClientSideJsonRPC(Sender: TObject);
    /// test REStful mode using HTTP client/server communication
    procedure ClientSideOverHTTP(Sender: TObject);
    /// test the custom record Json serialization - could NOT be parallelized
    procedure ClientSideRESTCustomRecord(Client: TRestClientDBNamed);
    /// initialize a new REST server + REST client with SOA implementation
    function NewClient(aClientSide: TClientSide): TRestClientDBNamed;
    /// test HTTP Basic session cookies with and without rsoCookieSecure
    procedure DoHttpBasicCookies;
    /// test the Mustache code generation of mormot.soa.codegen.pas
    procedure CodeGeneration;
  published
    /// test the SetWeak/SetWeakZero weak interface functions
    procedure WeakInterfaces;
    /// test direct call to the class instance
    procedure DirectCall;
    /// test parameters on the stack, e.g. aarch64-darwin packed arguments
    procedure StackParameters;
    /// test the server-side implementation
    procedure ServerSide;
    /// test the security features
    procedure Security;
    /// test automatic REST/SOA error disclosure and explicit error responses
    procedure RestErrors;
    /// multi-threaded tests of the client-side implementation in all mode
    procedure ClientSide;
    /// test interface stubbing / mocking
    procedure MocksAndStubs;
    /// test TMvcViewsMustache rendering, including the OnTranslate property
    procedure MvcViewsMustache;
  end;



implementation

{$ifdef OSANDROID}
var
  // The FMX Android runner executes the suite from TTestRunnerThread.  Keep
  // that worker id as the test's logical main thread for the thread checks.
  // These checks do not assert dispatch to the actual FMX UI thread.
  AndroidTestThreadID: PtrUInt;
{$endif OSANDROID}

procedure TTestServiceOrientedArchitecture.Setup;
var
  a: TRawUtf8DynArray;
  json: RawUtf8;
begin
  Check(jpoRejectBinaryMagic in JSONPARSER_SERVICE);
  SetLength(a, 1);
  a[0] := 'one';
  json := '["' + BinToBase64WithMagic(
    DynArraySave(a, TypeInfo(TRawUtf8DynArray))) + '"]';
  Check(LoadJson(a, json, TypeInfo(TRawUtf8DynArray),
    JSONPARSER_SERVICE - [jpoRejectBinaryMagic]), 'trusted binary JSON');
  Check(not LoadJson(a, json, TypeInfo(TRawUtf8DynArray),
    JSONPARSER_SERVICE), 'reject binary JSON in services');
  Check(LoadJson(a, '["one"]', TypeInfo(TRawUtf8DynArray),
    JSONPARSER_SERVICE), 'plain JSON still allowed');
  exclude(JSONPARSER_SERVICE, jpoRejectBinaryMagic);
  Rtti.RegisterFromText(TypeInfo(TUser), 'name,pwd,phone:RawUtf8 id: Integer');
  inherited Setup;
  {$ifdef OSANDROID}
  AndroidTestThreadID := PtrUInt(GetCurrentThreadID);
  {$endif OSANDROID}
end;

procedure TTestServiceOrientedArchitecture.CleanUp;
begin
  inherited Cleanup;
  include(JSONPARSER_SERVICE, jpoRejectBinaryMagic);
end;


{ TServiceCalculator }

type
  TServiceCalculator = class(TInjectableObject, ICalculator)
  public
    function Add(n1, n2: integer): integer;
    function Subtract(n1, n2: double): double;
    procedure _Swap(var n1, n2: double);
    function Multiply(n1, n2: Int64): Int64;
    procedure ToText(Value: Currency; var Result: RawUtf8);
    function ToTextFunc(Value: double): string;
    function StackIntMultiply(n1, n2, n3, n4, n5, n6, n7, n8, n9, n10: integer): Int64;
    function StackFloatMultiply(n1, n2, n3, n4, n5, n6, n7, n8, n9, n10: double): Int64;
    function SpecialCall(Txt: RawUtf8; var Int: integer; var Card: cardinal;
      field: TRttiParserComplexTypes; fields: TRttiParserComplexTypes;
      var options: TServiceInstanceImplementations): TRttiParserComplexTypes;
    function ComplexCall(const Ints: TIntegerDynArray;
      const Strs1: TRawUtf8DynArray; var Str2: TWideStringDynArray;
      const Rec1: TVirtualTableModuleProperties; var Rec2: TEntry;
      Float1: double; var Float2: double): TEntry;
    function DirectCall(const Data: RawBlob): integer; // not used on Delphi 7/2007
    function VariantCall(const Value: variant): RawUtf8;
    function RecordCall(const Uuid: TGuid; const Pos: TCoords): RawJson;
    function RepeatJsonArray(const item: RawUtf8; count: integer): RawJson;
    function RepeatTextArray(const item: RawUtf8; count: integer): RawUtf8;
    procedure TestDocList(var list: IDocList; const data: variant; out input: IDocList);
    procedure TestDocDict(var dict: IDocDict; const data: variant; out input: IDocDict);
    function Test(A, B: Integer): RawUtf8;
  end;

  TServiceComplexCalculator = class(TServiceCalculator, IComplexCalculator)
  protected
    fExpected: TClientSide;
    fMethodThread: PtrUInt;
    procedure EnsureInExpectedThread;
  public
    procedure Substract(n1, n2: TComplexNumber; out Result: TComplexNumber);
    function IsNull(n: TComplexNumber): boolean;
    function TestBlob(n: TComplexNumber; cs: TClientSide): TServiceCustomAnswer;
    function TestVariants(const Text: RawUtf8;
      V1: Variant; var V2: variant): variant;
    function TestRawJson(len, value: integer; const j: RawJson): RawJson;
    procedure Collections(Item: TCollTest; var List: TCollTestsI;
      out Copy: TCollTestsI);
    destructor Destroy; override;
    function GetCurrentThreadID: PtrUInt;
    function EchoRecord(const Nav: TConsultaNav): TConsultaNav;
    function GetCustomer(CustomerId: Integer;
      out CustomerData: TCustomerData): Boolean;
    procedure FillPeople(var People: TOrmPeople);
    procedure FillPeoples(n: integer; out People: TOrmPeopleObjArray);
  end;

  TServiceComplexNumber = class(TInterfacedObject, IComplexNumber)
  private
    fReal: double;
    fImaginary: double;
    function GetImaginary: double;
    function GetReal: double;
    procedure SetImaginary(const Value: double);
    procedure SetReal(const Value: double);
  public
    procedure Assign(aReal, aImaginary: double);
    procedure Add(aReal, aImaginary: double);
    property Real: double
      read GetReal write SetReal;
    property Imaginary: double
      read GetImaginary write SetImaginary;
  end;

  TServiceUserGroupSession = class(TInterfacedObject, ITestUser, ITestGroup, ITestSession)
  public
    function GetContextSessionID: integer;
    function GetContextSessionUser: integer;
    function GetContextSessionGroup: integer;
  end;

  TServicePerThread = class(TInterfacedPersistent, ITestPerThread)
  protected
    fThreadIDAtCreation: PtrUInt; // TThreadID  = ^TThreadRec under BSD
  public
    constructor Create; override;
    function GetContextServiceInstanceID: PtrUInt;
    function GetThreadIDAtCreation: PtrUInt;
    function GetCurrentThreadID: PtrUInt;
    function GetCurrentRunningThreadID: PtrUInt;
  end;

function TServiceCalculator.Add(n1, n2: integer): integer;
begin
  result := n1 + n2;
end;

function TServiceCalculator.Multiply(n1, n2: Int64): Int64;
begin
  result := n1 * n2;
end;

function TServiceCalculator.StackIntMultiply(
  n1, n2, n3, n4, n5, n6, n7, n8, n9, n10: integer): Int64;
begin
  result := n1 * n2 * n3 * n4 * n5 * n6 * n7 * n8 * n9 * n10;
end;

function TServiceCalculator.StackFloatMultiply(
  n1, n2, n3, n4, n5, n6, n7, n8, n9, n10: double): Int64;
begin
  result := round(n1 * n2 * n3 * n4 * n5 * n6 * n7 * n8 * n9 * n10);
end;

function TServiceCalculator.SpecialCall(Txt: RawUtf8; var Int: integer;
  var Card: cardinal; field, fields: TRttiParserComplexTypes;
  var options: TServiceInstanceImplementations): TRttiParserComplexTypes;
var
  dummy: IComplexNumber;
begin
  TryResolve(TypeInfo(IComplexNumber), dummy);
  inc(Int, length(Txt));
  inc(Card);
  result := fields + field;
  Include(options, sicClientDriven);
  Exclude(options, sicSingle);
end;

function TServiceCalculator.Subtract(n1, n2: double): double;
begin
  result := n1 - n2;
end;

procedure TServiceCalculator._Swap(var n1, n2: double);
var
  tmp: double;
begin
  tmp := n2;
  n2 := n1;
  n1 := tmp;
end;

function TServiceCalculator.Test(A, B: Integer): RawUtf8;
begin
  result := Int32ToUtf8(A + B);
end;

procedure TServiceCalculator.ToText(Value: Currency; var Result: RawUtf8);
begin
  Result := Curr64ToStr(PInt64(@Value)^);
end;

function TServiceCalculator.ToTextFunc(Value: double): string;
begin
  Result := DoubleToString(Value);
end;

function TServiceCalculator.ComplexCall(const Ints: TIntegerDynArray;
  const Strs1: TRawUtf8DynArray; var Str2: TWideStringDynArray;
  const Rec1: TVirtualTableModuleProperties; var Rec2: TEntry;
  Float1: double; var Float2: double): TEntry;
var
  i: integer;
begin
  Result := Rec2;
  Result.Json := StringToUtf8(Rec1.FileExtension);
  i := length(Str2);
  SetLength(Str2, i + 1);
  Str2[i] := UTF8ToWideString(RawUtf8ArrayToCSV(Strs1));
  inc(Rec2.ID);
  dec(Rec2.Timestamp512);
  Rec2.Json := IntegerDynArrayToCSV(pointer(Ints), length(Ints));
  Float2 := Float1;
end;

function TServiceCalculator.DirectCall(const Data: RawBlob): integer;
var
  i: integer;
begin
  Result := length(Data);
  for i := 1 to Result do
    if Data[i] <> #1 then
      Result := 0;
end;

function TServiceCalculator.VariantCall(const Value: variant): RawUtf8;
begin
  VariantToUtf8(Value, result);
end;

function TServiceCalculator.RecordCall(const Uuid: TGuid; const Pos: TCoords): RawJson;
begin
  result := FormatUtf8('["%",%,%]', [GuidToShort(Uuid), Pos.X, Pos.Y]);
end;

{ TServiceStackParams }

function TServiceStackParams.Ints9(i1, i2, i3, i4, i5, i6, i7, i8, i9: integer): RawUtf8;
begin
  result := JsonEncodeArray([i1, i2, i3, i4, i5, i6, i7, i8, i9], true);
end;

function TServiceStackParams.IntsBools(i1, i2, i3, i4, i5, i6, i7: integer;
  b1, b2: boolean; i8: integer): RawUtf8;
begin
  result := JsonEncodeArray([i1, i2, i3, i4, i5, i6, i7, b1, b2, i8], true);
end;

{$ifndef HASNOSTATICRTTI}

function StackRecArgs(const Ints: array of const; const r: TStackRecord): RawUtf8;
begin
  result := JsonEncodeArray(Ints, true) + ',' +
            RecordSaveJson(r, TypeInfo(TStackRecord));
end;

function TServiceStackParams.Rec6(i1, i2, i3, i4, i5, i6: integer;
  const r: TStackRecord): RawUtf8;
begin
  result := StackRecArgs([i1, i2, i3, i4, i5, i6], r);
end;

function TServiceStackParams.Rec7(i1, i2, i3, i4, i5, i6, i7: integer;
  const r: TStackRecord): RawUtf8;
begin
  result := StackRecArgs([i1, i2, i3, i4, i5, i6, i7], r);
end;

function TServiceStackParams.Rec8(i1, i2, i3, i4, i5, i6, i7, i8: integer;
  const r: TStackRecord): RawUtf8;
begin
  result := StackRecArgs([i1, i2, i3, i4, i5, i6, i7, i8], r);
end;

function TServiceRecordParams.Guid(const r: TGuid;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % %', [ToUtf8(r), i, d], result);
end;

function TServiceRecordParams.TwoGuids(const r, s: TGuid; i: integer): RawUtf8;
begin
  FormatUtf8('% % %', [ToUtf8(r), ToUtf8(s), i], result);
end;

function TServiceRecordParams.Doubles2(const r: TRecord2D;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % %', [r.X, r.Y, i, d], result);
end;

function TServiceRecordParams.DoubleDate(const r: TRecordDT;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % %', [r.D, double(r.T), i, d], result);
end;

function TServiceRecordParams.Hash(const r: THash128;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % %', [Md5DigestToString(r), i, d], result);
end;

function TServiceRecordParams.Doubles3(const r: TCoords3;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % %', [r.X, r.Y, r.Z, i, d], result);
end;

function TServiceRecordParams.Singles3(const r: TRecord3S;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % %', [r.A, r.B, r.C, i, d], result);
end;

function TServiceRecordParams.Singles4(d1: double; const r: TRecord4S;
  d: double): RawUtf8;
begin
  FormatUtf8('% % % % % %', [d1, r.P.X, r.P.Y, r.Q[0], r.Q[1], d], result);
end;

function TServiceRecordParams.DoubleInt(const r: TRecordDI;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % %', [r.D, r.I, i, d], result);
end;

function TServiceRecordParams.IntDouble(const r: TRecordID;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % %', [r.I, r.D, i, d], result);
end;

function TServiceRecordParams.SinglesInt(const r: TRecordSI;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % %', [r.A, r.B, r.I, i, d], result);
end;

function TServiceRecordParams.IntSingles(const r: TRecordIS;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % %', [r.A, r.I, r.B, r.C, i, d], result);
end;

function TServiceRecordParams.TextInt(const r: TRecordTI;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % %', [r.T, r.I, i, d], result);
end;

function TServiceRecordParams.ByteInt(const r: TRecordBI;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % %', [r.B, r.I, i, d], result);
end;

{$ifdef CPU32}

function TServiceRecordParams.Double1(const r: TRecord1D;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % %', [r.X, i, d], result);
end;

function TServiceRecordParams.Double1Last(
  d1, d2, d3, d4, d5, d6, d7, d8: double; const r: TRecord1D;
  i: integer; j: Int64): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % %',
    [d1, d2, d3, d4, d5, d6, d7, d8, r.X, i, j], result);
end;

{$endif CPU32}

procedure TServiceRecordParams.VarGuid(var r: TGuid; i: integer; d: double);
begin
  inc(r.D1, i);
  inc(r.D2, trunc(d));
end;

function TServiceRecordParams.Currencies(const r2: TRecord2C; const r3: TRecord3C;
  const cd: TRecordCD; i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % % %',
    [r2.A, r2.B, r3.A, r3.B, r3.C, cd.C, cd.D, i, d], result);
end;

function TServiceRecordParams.CurrenciesLast(i1, i2, i3, i4, i5, i6: integer;
  const r2: TRecord2C; const r3: TRecord3C; i: integer): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % % %',
    [i1, i2, i3, i4, i5, i6, r2.A, r2.B, r3.A, r3.B, r3.C, i], result);
end;

function TServiceRecordParams.Guid3(i1, i2, i3: integer; const r: TGuid;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % %', [i1, i2, i3, ToUtf8(r), i, d], result);
end;

function TServiceRecordParams.Guid5(i1, i2, i3, i4, i5: integer;
  const r: TGuid; i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % %', [i1, i2, i3, i4, i5, ToUtf8(r), i, d], result);
end;

function TServiceRecordParams.Doubles2Last(d1, d2, d3, d4, d5, d6, d7: double;
  const r: TRecord2D; i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % %',
    [d1, d2, d3, d4, d5, d6, d7, r.X, r.Y, i, d], result);
end;

function TServiceRecordParams.Doubles3Last(d1, d2, d3, d4, d5, d6: double;
  const r: TCoords3; i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % %',
    [d1, d2, d3, d4, d5, d6, r.X, r.Y, r.Z, i, d], result);
end;

function TServiceRecordParams.Singles4Last(d1, d2, d3, d4, d5: double;
  const r: TRecord4S; i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % %',
    [d1, d2, d3, d4, d5, r.P.X, r.P.Y, r.Q[0], r.Q[1], i, d], result);
end;

function TServiceRecordParams.DoubleInt6(i1, i2, i3, i4, i5, i6: integer;
  const r: TRecordDI; i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % %',
    [i1, i2, i3, i4, i5, i6, r.D, r.I, i, d], result);
end;

function TServiceRecordParams.DoubleIntLast(
  d1, d2, d3, d4, d5, d6, d7, d8: double; const r: TRecordDI;
  i: integer; d: double): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % % %',
    [d1, d2, d3, d4, d5, d6, d7, d8, r.D, r.I, i, d], result);
end;

function TServiceRecordParams.TextInt6(b1, b2, b3, b4, b5, b6: boolean;
  const r: TRecordTI; b: boolean; const s: TRecordTI; i: integer): RawUtf8;
begin
  FormatUtf8('% % % % % % % % % % % %',
    [b1, b2, b3, b4, b5, b6, r.T, r.I, b, s.T, s.I, i], result);
end;

{$endif HASNOSTATICRTTI}

function TServiceCalculator.RepeatJsonArray(
  const item: RawUtf8; count: integer): RawJson;
var
  buf: TBuffer64K;
begin
  with TJsonWriter.CreateOwnedStream(@buf, SizeOf(buf)) do
  try
    Add('[');
    while count > 0 do
    begin
      Add('"');
      AddJsonEscape(pointer(item));
      Add('"', ',');
      dec(count);
    end;
    ReplaceLastComma(']');
    SetText(RawUtf8(Result));
  finally
    Free;
  end;
end;

function TServiceCalculator.RepeatTextArray(
  const item: RawUtf8; count: integer): RawUtf8;
var
  buf: TBuffer64K;
begin
  with TJsonWriter.CreateOwnedStream(@buf, SizeOf(buf)) do
  try
    while count > 0 do
    begin
      AddJsonEscape(pointer(item));
      dec(count);
    end;
    SetText(Result);
  finally
    Free;
  end;
end;

procedure TServiceCalculator.TestDocList(var list: IDocList;
  const data: variant; out input: IDocList);
begin
  input := list;
  list := DocList([1, 2, 3, data]);
end;

procedure TServiceCalculator.TestDocDict(var dict: IDocDict;
  const data: variant; out input: IDocDict);
begin
  input := dict;
  dict := DocDict(['a', 1, 'b', 2, 'data', data]);
end;



{ TServiceComplexCalculator }

function GetThreadID: PtrUInt; {$ifdef HASINLINE} inline; {$endif}
begin // avoid name conflict with TServiceComplexCalculator.GetCurrentThreadID
  Result := PtrUInt(GetCurrentThreadId);
end;

function TServiceComplexCalculator.IsNull(n: TComplexNumber): boolean;
begin
  result := (n.Real = 0) and (n.Imaginary = 0);
end;

procedure TServiceComplexCalculator.Substract(n1, n2: TComplexNumber;
  out Result: TComplexNumber);
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  {%H-}result.Real := n1.Real - n2.Real;
  result.Imaginary := n1.Imaginary - n2.Imaginary;
end;

function TServiceComplexCalculator.EchoRecord(const Nav: TConsultaNav): TConsultaNav;
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  result := Nav;
end;

procedure TServiceComplexCalculator.EnsureInExpectedThread;
var
  name: PShortString;
  thrid: PtrUInt;
begin
  name := GetEnumName(TypeInfo(TClientSide), ord(fExpected));
  thrid := GetThreadID;
  if fMethodThread <> 0 then
    if fMethodThread <> thrid then
      ESynException.RaiseUtf8('%.EnsureInExpectedThread % in #% <> #%',
        [self, name^, thrid, fMethodThread]);
  case fExpected of
    csDirect,
    csServer,
    csMainThread:
      {$ifdef OSANDROID}
      if thrid <> AndroidTestThreadID then
        ESynException.RaiseUtf8('% shall be in the test worker thread', [name^]);
      {$else}
      if thrid <> PtrUInt(MainThreadID) then
        ESynException.RaiseUtf8('% shall be in main thread', [name^]);
      {$endif OSANDROID}
    csBackground,
    csHttp,
    csHttpLog,
    csHttpBearer:
      if thrid = PtrUInt(MainThreadID) then
        ESynException.RaiseUtf8('% shall NOT be in main thread', [name^])
      else if ServiceRunningContext.RunningThread = nil then
        ESynException.RaiseUtf8('% shall have a known RunningThread', [name^]);
    // other TClientSide could be in main thread or background thread
  end;
end;

function TServiceComplexCalculator.TestBlob(n: TComplexNumber;
  cs: TClientSide): TServiceCustomAnswer;
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  fExpected := cs;
  EnsureInExpectedThread;
  Result.Header := TEXT_CONTENT_TYPE_HEADER;
  if n.Real = maxInt then
    Result.Content := RawUtf8OfChar('-', 600)
  else
    Result.Content := FormatUtf8('%,%', [n.Real, n.Imaginary]);
end;

function TServiceComplexCalculator.TestVariants(const Text: RawUtf8;
  V1: Variant; var V2: variant): variant;
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  V2 := V2 + V1;
  VariantLoadJson(Result, Text);
end;

const
  _TESTRAWJSON = '["toto"]';

function TServiceComplexCalculator.TestRawJson(
  len, value: integer; const j: RawJson): RawJson;
var
  p: PByteArray;
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  if len < 0 then
    len := 0;
  if j <> _TESTRAWJSON then
  begin
    result:= '';
    exit;
  end;
  p := FastSetString(RawUtf8(result), len + 2);
  p[0] := ord('"');
  FillcharFast(p[1], len, value);
  p[len + 1] := ord('"');
end;

function TServiceComplexCalculator.GetCurrentThreadID: PtrUInt;
begin
  Result := GetThreadID;
  fMethodThread := Result;
end;

function TServiceComplexCalculator.GetCustomer(CustomerId: Integer;
  out CustomerData: TCustomerData): Boolean;
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  CustomerData.Id := CustomerId;
  CustomerData.AccountNum := Int32ToUtf8(CustomerId);
  Result := True;
end;

procedure TServiceComplexCalculator.FillPeople(var People: TOrmPeople);
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  if People.ID = 0 then
    exit; // check transmission of LastName/FirstName as ""
  People.LastName  := FormatUtf8('Last %', [People.ID]);
  People.FirstName := FormatUtf8('First %', [People.ID]);
end;

procedure TServiceComplexCalculator.FillPeoples(
  n: integer; out People: TOrmPeopleObjArray);
var
  i: PtrInt;
  p: TOrmPeople;
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  SetLength(People, n);
  for i := 0 to n - 1 do
  begin
    p := TOrmPeople.Create;
    p.IDValue := i;
    p.FirstName := UInt32ToUtf8(i);
    p.LastName := 'Last';
    p.YearOfBirth := 1982 + i;
    p.YearOfDeath := 1992 + i;
    People[i] := p;
  end;
end;

procedure TServiceComplexCalculator.Collections(Item: TCollTest;
  var List: TCollTestsI; out Copy: TCollTestsI);
begin
  if fMethodThread = 0 then
    fMethodThread := GetThreadID;
  CopyObject(Item, List.Add);
  CopyObject(List, Copy{%H-});
end;

destructor TServiceComplexCalculator.Destroy;
begin
  EnsureInExpectedThread;
  inherited;
end;


{ TServiceComplexNumber }

procedure TServiceComplexNumber.Add(aReal, aImaginary: double);
begin
  fReal := fReal + aReal;
  fImaginary := fImaginary + aImaginary;
end;

procedure TServiceComplexNumber.Assign(aReal, aImaginary: double);
begin
  fReal := aReal;
  fImaginary := aImaginary;
end;

function TServiceComplexNumber.GetImaginary: double;
begin
  Result := fImaginary;
end;

function TServiceComplexNumber.GetReal: double;
begin
  Result := fReal;
end;

procedure TServiceComplexNumber.SetImaginary(const Value: double);
begin
  fImaginary := Value;
end;

procedure TServiceComplexNumber.SetReal(const Value: double);
begin
  fReal := Value;
end;


{ TServiceUserGroupSession }

function TServiceUserGroupSession.GetContextSessionGroup: integer;
begin
  with ServiceRunningContext^ do
    if Request = nil then
      Result := 0
    else
      Result := Request.SessionGroup;
end;

function TServiceUserGroupSession.GetContextSessionID: integer;
begin
  with ServiceRunningContext^ do
    if Request = nil then
      Result := 0
    else
      Result := Request.Session;
end;

function TServiceUserGroupSession.GetContextSessionUser: integer;
begin
  with ServiceRunningContext^ do
    if Request = nil then
      Result := 0
    else
      Result := Request.SessionUser;
end;


{ TServicePerThread }

constructor TServicePerThread.Create;
begin
  inherited;
  fThreadIDAtCreation := GetThreadID;
end;

function TServicePerThread.GetCurrentThreadID: PtrUInt;
begin
  result := GetThreadID;
  with ServiceRunningContext^ do
    if Request <> nil then
      if result <> PtrUInt(Request.ServiceInstanceID) then
        ESynException.RaiseUtf8('%.GetCurrentThreadID=%<>%',
          [self, result, Request.ServiceInstanceID]);
end;

function TServicePerThread.GetThreadIDAtCreation: PtrUInt;
begin
  result := fThreadIDAtCreation;
end;

function TServicePerThread.GetContextServiceInstanceID: PtrUInt;
begin
  with ServiceRunningContext^ do
    if Request = nil then
      result := 0
    else
    begin
      result := Request.ServiceInstanceID;
      if result <> GetThreadID then
        ESynException.RaiseUtf8('%.GetContextServiceInstanceID=%<>%',
          [self, result, GetThreadID]);
    end;
end;

function TServicePerThread.GetCurrentRunningThreadID: PtrUInt;
var
  Thread: TThread;
begin
  Thread := ServiceRunningContext.RunningThread;
  if Thread = nil then
    result := 0
  else
  begin
    result := PtrUInt(Thread.ThreadID);
    if result <> GetThreadID then
      ESynException.RaiseUtf8('%.GetCurrentRunningThreadID=%<>%',
        [self, result, GetThreadID]);
  end;
end;


{ TTestServiceOrientedArchitecture }

function TTestServiceOrientedArchitecture.NewClient(
  aClientSide: TClientSide): TRestClientDBNamed;

  function Ask(client: TRestClientDBNamed; Method, Params, ParamsURI, ParamsObj: RawUtf8;
    ExpectedResult: integer): RawUtf8;
  var
    resp, data, uriencoded, head: RawUtf8;
  begin
    Params := ' [ ' + Params + ' ]'; // add some ' ' to test real-world values
    uriencoded := '?' + UrlEncode(Params);
    if client.Server.ServicesRouting = TRestServerRoutingRest then
    begin
      FastSetString(data, pointer(Params), length(Params)); // =UniqueString
      CheckEqual(client.URI(
        'root/calculator.' + Method, 'POST', @resp, nil, @data),
        ExpectedResult);
      if ExpectedResult = HTTP_SUCCESS then
      begin
        CheckEqual(client.URI(
          'root/CALCulator.' + Method + uriencoded, 'POST', @data),
          ExpectedResult);
        CheckEqual(data, resp, 'alternative URI-encoded-inlined parameters use');
        CheckEqual(client.URI(
          'root/Calculator.' + Method + '?' + ParamsURI, 'GET', @data),
          ExpectedResult);
        CheckEqual(data, resp,
          'alternative "param1=value1&param2=value2" URI-encoded scheme');
        FastSetString(data, pointer(Params), length(Params)); // =UniqueString
        CheckEqual(client.URI(
          'root/calculator/' + Method, 'POST', @data, nil, @data),
          ExpectedResult);
        CheckEqual(data, resp, 'interface/method routing');
        FastSetString(data, pointer(Params), length(Params)); // =UniqueString
        CheckEqual(client.URI(
          'root/CALCulator/' + Method + uriencoded, 'POST', @data),
          ExpectedResult);
        CheckEqual(data, resp, 'alternative URI-encoded-inlined parameters use');
        CheckEqual(client.URI(
           'root/Calculator/' + Method + '?' + ParamsURI, 'GET', @data),
           ExpectedResult);
        CheckEqual(data, resp,
          'alternative "param1=value1&param2=value2" URI-encoded scheme');
        FastSetString(data, pointer(ParamsObj), length(ParamsObj)); // =UniqueString
        CheckEqual(client.URI(
          'root/calculator/' + Method, 'POST', @data, nil, @data),
          ExpectedResult);
        CheckEqual(data, resp, 'alternative object-encoded-as-body parameters use');
        head := 'accept: application/xml';
        CheckEqual(client.URI(
          'root/Calculator/' + Method + '?' + ParamsURI, 'GET', @data, @head),
          ExpectedResult);
        Check(data <> resp, 'returned as XML');
        CheckEqual(head, XML_CONTENT_TYPE_HEADER);
        Check(IdemPChar(pointer(data), '<?XML'), 'returned as XML');
      end;
    end
    else if client.Server.ServicesRouting = TRestServerRoutingJsonRpc then
    begin
      data := '{"method":"' + Method + '", "params":' + Params + '}';
      CheckEqual(client.URI(
        'root/calculator', 'POST', @resp, nil, @data), ExpectedResult);
    end
    else
      raise Exception.Create('Invalid call');
    result := JsonDecode(resp, 'result', nil, true);
    if IdemPChar(Pointer(result), '{"result"') then
      result := JsonDecode(result, 'result', nil, false)
    else
      TrimChars(result, 1, 1); // trim '[' + ']'
    if (result <> '') and
       (result[1] = '"') then
      result := UnQuoteSQLString(result); // '"777"' -> '777'
    if (ExpectedResult = HTTP_SUCCESS) and
       (client.Server.ServicesRouting = TRestServerRoutingRest) then
    begin
      resp := XMLUTF8_HEADER + '<result><Result>' + result + '</Result></result>';
      CheckEqual(data, resp, 'xml');
    end;
  end;

var
  S: TServiceFactory;
  i: integer;
  uid: TID;
  rout: integer;
  resp: RawUtf8;
const
  ROUTING: array[0..1] of TRestServerURIContextClass = (
    TRestServerRoutingRest, TRestServerRoutingJsonRpc);
const
  ExpectedURI: array[0..5] of RawUtf8 = (
    'Add', 'Multiply', 'Subtract', 'ToText', 'ToTextFunc', '_Swap');
  ExpectedParCount: array[0..5] of Integer = (
    4, 4, 4, 3, 3, 3);
  ExpectedArgs: array[0..5] of TInterfaceMethodValueTypes = (
    [imvSelf, imvInteger],
    [imvSelf, imvInt64],
    [imvSelf, imvDouble],
    [imvSelf, imvCurrency, imvRawUtf8],
    [imvSelf, imvDouble, imvString],
    [imvSelf, imvDouble]);
  ExpectedTypes: array[0..4] of string[10] = (
    'Integer', 'Int64', 'Double', 'Currency', 'Double');
  ExpectedType: array[0..5] of TInterfaceMethodValueType = (
    imvInteger, imvInt64, imvDouble, imvCurrency, imvDouble, imvDouble);
  ExpectedResult: array[0..2] of string[10] = (
    'Integer', 'Int64', 'Double');
begin
  // create model, client and server
  result := TRestClientDBNamed.Create(
    TOrmModel.Create([TAuthUser, TAuthGroup]),
    nil, SQLITE_MEMORY_DATABASE_NAME, TRestServerDB, {useAuth=}true);
  result.Name := GetEnumNameTrimed(TypeInfo(TClientSide), ord(aClientSide));
  result.ClientSide := aClientSide;
  result.Model.Owner := result;
  result.Server.Server.CreateMissingTables; // if tests are run with no db
  uid := result.Server.Orm.MainFieldID(TAuthGroup, 'User');
  Check(uid <> 0, 'server orm');
  CheckEqual(result.Orm.MainFieldID(TAuthGroup, 'User'), 0, 'client orm');
  Check(result.SetUser('User', 'synopse'), 'default user for Security tests');
  Check(result.Server.ServiceRegister(TServiceCalculator,
    [TypeInfo(ICalculator)], sicShared) <> nil,
    'register TServiceCalculator as the ICalculator implementation on the server');
  // verify ICalculator RTTI-generated details
  Check(result.Server.Services <> nil);
  if CheckFailed(result.Server.Services.Count = 1) then
    exit;
  S := result.Server.Services.Index(0);
  if CheckFailed(S <> nil) then
    exit;
  Check(S.InterfaceURI = 'Calculator');
  Check(S.InstanceCreation = sicShared);
  Check(S.InterfaceTypeInfo^.Kind = rkInterface);
  Check(S.InterfaceTypeInfo^.Name^ = 'ICalculator');
  Check(GuidToString(S.InterfaceIID) = '{9A60C8ED-CEB2-4E09-87D4-4A16F496E5FE}');
  CheckEqual(GuidToRawUtf8(S.InterfaceIID), '{9A60C8ED-CEB2-4E09-87D4-4A16F496E5FE}');
  CheckEqual(S.InterfaceMangledURI, '7chgmrLOCU6H1EoW9Jbl_g');
  i := S.ServiceMethodIndex('swap');
  Check(i > 0);
  CheckEqual(S.ServiceMethodIndex('_swap'), i); // /calc/swap -> ICalc._Swap
  result.Server.Services.ExpectMangledURI := true;
  Check(result.Server.Services[S.InterfaceMangledURI] = S);
  result.Server.Services.ExpectMangledURI := false;
  Check(result.Server.Services['Calculator'] = S);
  Check(result.Server.Services['CALCULAtor'] = S);
  Check(result.Server.Services['CALCULAtors'] = nil);
  if not CheckEqual(length(S.InterfaceFactory.Methods),
     16 {$ifndef HASNOSTATICRTTI} + 1 {$endif}, 'methods') then
    exit;
  //FileFromString{JsonReformatToFile}(S.Contract, 'contract.json');
  //FileFromString(S.ContractHash, 'contract.hash');
  {$ifdef HASNOSTATICRTTI}
  CheckEqual(S.ContractHash, '"52FBB4DF85F3145E"');
  {$else}
  CheckEqual(S.ContractHash, '"A6BCBB7E50FD2CE3"');
  with S.InterfaceFactory.Methods[11] do
  begin // 11 function RecordCall(const Uuid: TGuid; const Pos: TCoords): RawJson;
    CheckEqual(URI, 'RecordCall');
    if CheckEqual(length(Args), 4) then
    begin
      CheckEqual(ArgsName[0], 'Self');
      Check(Args[0].ValueDirection = imdConst);
      Check(Args[0].ValueType = imvSelf);
      Check(Args[0].ArgTypeName^ = 'ICalculator');
      CheckEqualShort(Args[1].ParamName^, 'Uuid');
      CheckEqual(Args[1].ArgRtti.Name, 'TGuid');
      Check(not (vIsHFA in Args[1].ValueKindAsm), 'hfa1');
      CheckEqualShort(Args[2].ParamName^, 'Pos');
      CheckEqual(Args[2].ArgRtti.Name, 'TCoords');
      {$ifdef RECORDBYVALUE} // is passed by reference otherwise
      Check(vIsHFA in Args[2].ValueKindAsm, 'hfa2');
      {$endif RECORDBYVALUE}
    end;
  end;
  {$endif HASNOSTATICRTTI}
  with TInterfaceFactory.Get(TypeInfo(IComplexCalculator)) do
  begin // ICalculator methods, then IComplexCalculator methods
    CheckEqual(Methods[0].Uri, 'Add');
    Check(imfIsInherited in Methods[0].Flags, 'inherited');
    i := FindMethodIndex('Substract');
    Check((i > 0) and
          not (imfIsInherited in Methods[i].Flags), 'own');
  end;
  Check(TServiceCalculator(nil).Test(1, 2) = '3');
  Check(TServiceCalculator(nil).ToTextFunc(777) = '777');
  for i := 0 to high(ExpectedURI) do // SpecialCall interface not checked
    with S.InterfaceFactory.Methods[i] do
    begin
      CheckEqual(URI, ExpectedURI[i]);
      CheckEqual(length(Args), ExpectedParCount[i]);
      Check(ArgsUsed = ExpectedArgs[i], 'used');
      CheckEqualShort(Args[0].ParamName^, 'Self');
      CheckEqual(ArgsName[0], 'Self');
      Check(Args[0].ValueDirection = imdConst);
      Check(Args[0].ValueType = imvSelf);
      Check(Args[0].ArgTypeName^ = 'ICalculator');
      Check(not (imfIsInherited in Flags), 'own');
      Check(Args[1].ValueType = ExpectedType[i]);
      if i < 3 then
      begin
        // 0 function Add(n1,n2: integer): integer;
        // 1 function Multiply(n1,n2: Int64): Int64;
        // 2 function Subtract(n1,n2: double): double;
        Check(Args[1].ParamName^ = 'n1');
        CheckEqual(ArgsName[1], 'n1');
        Check(Args[1].ValueDirection = imdConst);
        Check(Args[2].ParamName^ = 'n2');
        CheckEqual(ArgsName[2], 'n2');
        Check(Args[2].ValueDirection = imdConst);
        Check(Args[2].ValueType = ExpectedType[i]);
        Check(IdemPropName(Args[3].ArgTypeName^, ExpectedTypes[i]),
          string(Args[3].ArgTypeName^));
        Check(Args[3].ValueDirection = imdResult);
        Check(Args[3].ValueType = ExpectedType[i]);
      end
      else if i < 5 then
      begin
        // 3 procedure ToText(Value: Currency; var Result: RawUtf8);
        // 4 function ToTextFunc(Value: double): string;
        Check(Args[1].ParamName^ = 'Value');
        CheckEqual(ArgsName[1], 'Value');
        Check(Args[1].ValueDirection = imdConst);
        Check(Args[2].ParamName^ = 'Result');
        CheckEqual(ArgsName[2], 'Result');
        if i < 4 then
          Check(Args[2].ValueDirection = imdVar)
        else
          Check(Args[2].ValueDirection = imdResult);
        if i < 4 then
          Check(Args[2].ValueType = imvRawUtf8)
        else
          Check(Args[2].ValueType = imvString);
      end
      else
      begin
        // 5 procedure Swap(var n1,n2: double);
        Check(Args[1].ParamName^ = 'n1');
        CheckEqual(ArgsName[1], 'n1');
        Check(Args[1].ValueDirection = imdVar);
        Check(Args[2].ParamName^ = 'n2');
        CheckEqual(ArgsName[2], 'n2');
        Check(Args[2].ValueDirection = imdVar);
      end;
    end;
  // register IComplexCalculator + IComplexNumber services on server side
  Check(result.Server.ServiceRegister(
    TServiceComplexCalculator, [TypeInfo(IComplexCalculator)], sicSingle) <> nil);
  Check(result.Server.ServiceRegister(
    TServiceComplexNumber, [TypeInfo(IComplexNumber)], sicClientDriven) <> nil);
  Check(result.Server.ServiceRegister(
    TServiceUserGroupSession, [TypeInfo(ITestSession)], sicPerSession) <> nil);
  Check(result.Server.ServiceRegister(
    TServiceUserGroupSession, [TypeInfo(ITestUser)], sicPerUser) <> nil);
  Check(result.Server.ServiceRegister(
    TServiceUserGroupSession, [TypeInfo(ITestGroup)], sicPerGroup) <> nil);
  Check(result.Server.ServiceRegister(
    TServicePerThread, [TypeInfo(ITestPerThread)], sicPerThread) <> nil);
  // Json-level access
  for rout := low(ROUTING) to high(ROUTING) do
  begin
    result.ServicesRouting := ROUTING[rout].ClientRouting;
    result.Server.ServicesRouting := ROUTING[rout];
    if rout = 0 then // TRestServerRoutingRest not JsonRpc
      (result.Server.Services['Calculator'] as TServiceFactoryServer).
        ResultAsXMLObjectIfAcceptOnlyXML := true;
    CheckEqual(Ask(result, 'None', '1,2', 'one=1&two=2',
      '{one:1,two=2}', HTTP_BADREQUEST), '');
    CheckEqual(Ask(result, 'Add', '1,2', 'n1=1&n2=2',
      '{n1:1,n2:2}', HTTP_SUCCESS), '3');
    CheckEqual(Ask(result, 'Add', '1,2', 'n2=2&n1=1',
      '{n2:2,n1:1}', HTTP_SUCCESS), '3');
    CheckEqual(Ask(result, 'Add', '1,0', 'n1=1',
      '{n1:1}', HTTP_SUCCESS), '1');
    CheckEqual(Ask(result, 'Add', '1,0', 'dummy=10&n2=1',
      '{dummy:10,n2:1}', HTTP_SUCCESS), '1');
    CheckEqual(Ask(result, 'Add', '1,0', 'dummy=10&n2=1&dummy2=2',
      '{dummy:10,n2:1,dummy2:2}', HTTP_SUCCESS), '1');
    CheckEqual(Ask(result, 'Add', '0,0', 'n2=0',
      'null', HTTP_SUCCESS), '0');
    CheckEqual(Ask(result, 'Multiply', '2,3', 'n1=2&n2=3',
      '{n0:"abc",n2:3,m:null,n1:2}', HTTP_SUCCESS), '6');
    CheckEqual(Ask(result, 'Subtract', '23,20', 'n2=20&n1=23',
      '{n0:"abc",n2:20,n1:23}', HTTP_SUCCESS), '3');
    CheckEqual(Ask(result, 'ToText', '777,"abc"', 'result=abc&value=777',
      '{result:"abc",value=777}', HTTP_SUCCESS), '777');
    CheckEqual(Ask(result, 'ToTextFunc', '777', 'value=777',
      '{result:"abc",value=777}', HTTP_SUCCESS), '777');
    if rout = 0 then
      CheckEqual(result.URI(
        'root/ComplexCalculator.GetCustomer?buggy=dum]my&CustomerId=John%20Doe',
        'POST', @resp, nil, nil), HTTP_SUCCESS);
  end;
  result.ServicesRouting := TRestServerRoutingRest.ClientRouting; // back to default
  result.Server.ServicesRouting := TRestServerRoutingRest;
end;

procedure TTestServiceOrientedArchitecture.Test(
  const Inst: TTestServiceInstances; Iterations: cardinal);
var
  rnd: PLecuyer; // local thread-safe non blocking random generator

  procedure TestCalculator(const I: ICalculator);
  var
    n, t, i1, i2, i3: integer;
    c: cardinal;
    cu: currency;
    n1, n2, s1, s2: double;
    o: TServiceInstanceImplementations;
    Ints: TIntegerDynArray;
    Strs1: TRawUtf8DynArray;
    Str2: TWideStringDynArray;
    Rec1: TVirtualTableModuleProperties;
    Rec2, RecRes: TEntry;
    s, u: RawUtf8;
    p: PUtf8Char;
    r: string;
    l1, l2: IDocList;
    d1, d2: IDocDict;
  begin
    Setlength(Ints, 2);
    CsvToRawUtf8DynArray('one,two,three', Strs1);
    CheckEqual(length(strs1), 3);
    for t := 1 to Iterations do
    begin
      i1 := rnd.Next31 - rnd.Next31;
      i2 := rnd.Next31 - i1;
      CheckEqual(I.Add(i1, i2), integer(i1 + i2));
      CheckEqual(I.Multiply(i1, i2), Int64(i1) * Int64(i2));
      n1 := rnd.NextDouble * 1E-9 - rnd.NextDouble * 1E-8;
      n2 := n1 * rnd.NextDouble;
      CheckSame(I.Subtract(n1, n2), n1 - n2);
      s1 := n1;
      s2 := n2;
      CheckSame(s1, n1);
      CheckSame(s2, n2);
      I._Swap(s1, s2);
      CheckSame(s1, n2);
      CheckSame(s2, n1);
      cu := i1 * 0.01;
      I.ToText(cu, s);
      Check(s = Curr64ToStr(PInt64(@cu)^));
      r := I.ToTextFunc(n1);
      CheckSame(GetExtended(pointer(ToUtf8(r))), n1);
      o := [sicSingle, sicPerGroup];
      i3 := i1;
      c := cardinal(i2);
      Check(I.SpecialCall(s, i3, c, [pctNone], [pctModTime, pctCreateTime], o) =
        [pctModTime, pctCreateTime, pctNone]);
      CheckEqual(i3, i1 + length(s));
      Check(c = cardinal(i2) + 1);
      Check(o = [sicClientDriven, sicPerGroup]);
      Ints[0] := i1;
      Ints[1] := i2;
      SetLength(Str2, 3);
      Str2[0] := 'ABC';
      Str2[1] := 'DEF';
      Str2[2] := 'GHIJK';
      FillCharFast(Rec1, SizeOf(Rec1), 0);
      Rec1.Features := [vtTransaction, vtSavePoint];
      Rec1.FileExtension := Executable.ProgramFileName;
      Rec2.ID := i1;
      Rec2.Timestamp512 := c;
      Rec2.Json := 'abc';
      RecRes := I.ComplexCall(Ints, Strs1, Str2, Rec1, Rec2, n1, n2);
      Check(length(Str2) = 4);
      Check(Str2[0] = 'ABC');
      Check(Str2[1] = 'DEF');
      Check(Str2[2] = 'GHIJK');
      Check(Str2[3] = 'one,two,three');
      Check(Rec1.Features = [vtTransaction, vtSavePoint]);
      Check(Rec1.FileExtension = Executable.ProgramFileName);
      Check(Rec2.ID = i1 + 1);
      Check(Rec2.Timestamp512 = c - 1);
      CheckEqual(Rec2.Json, IntegerDynArrayToCSV(pointer(Ints), length(Ints)));
      CheckEqual(RecRes.ID, i1);
      Check(RecRes.Timestamp512 = c);
      CheckEqual(RecRes.Json, StringToUtf8(Rec1.FileExtension));
      CheckSame(n1, n2);
      Rec1.FileExtension := ''; // to avoid memory leak
    end;
    i1 := rnd.RawNext;
    i2 := rnd.RawNext;
    l1 := DocList([i1, i2]);
    I.TestDocList(l1, i1, l2); // l2:=l1 & l1:=DocList([1,2,3,i1])
    CheckEqual(l1.Json, FormatUtf8('[1,2,3,%]', [i1]));
    CheckEqual(l2.Len, 2);
    CheckEqual(l2.I[0], i1);
    CheckEqual(l2.I[1], i2);
    d1 := DocDict(['a', i1]);
    I.TestDocDict(d1, i2, d2); // d2:=d1 & d1:=DocDict(['a',1,'b',2,'data',i2])
    CheckEqual(d1.Json, FormatUtf8('{"a":1,"b":2,"data":%}', [i2]));
    CheckEqual(d2.Len, 1);
    CheckEqual(d2.I['a'], i1);
    n1 := 0;
    RecRes := I.ComplexCall(Ints, nil, Str2, Rec1, Rec2, n1, n2);
    Check(length(Str2) = 5);
    Check(Str2[0] = 'ABC');
    Check(Str2[1] = 'DEF');
    Check(Str2[2] = 'GHIJK');
    Check(Str2[3] = 'one,two,three');
    Check(Str2[4] = '');
    s := RawUtf8OfChar(#1, 100);
    CheckEqual(I.DirectCall(s), 100);
    CheckEqual(I.VariantCall(100), '100');
    CheckEqual(I.VariantCall(100.0), '100');
    CheckEqual(JsonUnicodeUnEscape(I.VariantCall(s)), s);
    CheckEqual(I.VariantCall(_JsonFastFloat('{pi:3.14}')), '{"pi":3.14}');
    s := RandomUri(600);
    u := I.RepeatJsonArray(s, 100);
    t := length(u);
    checkutf8(t = 1 + 100 * 603, 'RawJson %', [KB(t)]);
    l1 := DocList(u);
    CheckEqual(l1.Len, 100, 'RJA');
    for i1 := 0 to l1.Len - 1 do
      CheckEqual(l1.U[i1], s, 'RJA');
    c := 1; // within the same process, no need to push this request
    if Inst.ClientSide in [csHttp, csHttpLog, csHttpBearer] then
      c := 50;   // >5000 for very agressive tests
    n := 100;
    if Inst.ClientSide = csHttp then
      n := 1000; // generate a 600KB response (e.g. test IOCP background send)
    repeat
      u := I.RepeatTextArray(s, n);
      t := length(u);
      CheckEqual(t, n * 600, 'RepeatTextArray');
      p := pointer(u);
      repeat
        Check(CompareMem(p, pointer(s), 600), 'RTA');
        inc(p, 600);
        dec(t, 600)
      until t = 0;
      Check(p^ = #0, 'end RTA');
      dec(c);
    until c = 0;
  end;

var
  s: RawUtf8;
  data: TCustomerData;
  people: TOrmPeople;
  peoples: TOrmPeopleObjArray;
  cust: TServiceCustomAnswer;
  c: cardinal;
  n1, n2: double;
  C1, C2, C3: TComplexNumber;
  Item: TCollTest;
  List, Copy: TCollTestsI;
  n, j: integer;
  w, x, y, z: PtrUInt; // TThreadID  = ^TThreadRec under BSD
  V1, V2, V3: variant;
  {$ifndef HASNOSTATICRTTI}
  Nav, Nav2: TConsultaNav;
  {$endif HASNOSTATICRTTI}
begin
  rnd := ThreadRandom; // use the TLecuyer instance of this thread
  CheckEqual(Inst.I.Add(1, 2), 3);
  Check(Inst.I.Multiply($1111333, $222266667) = $24693E8DB170B85, 'I.Mul');
  CheckEqual(Inst.I.StackIntMultiply(1, 2, 3, 4, 5, 6, 7, 8, 9, 10), 3628800, 'sm1');
  Check(Inst.I.StackFloatMultiply(1, 2, 3, 4, 5, 6, 7, 8, 9, 10) = 3628800, 'sm2');
  CheckSame(Inst.I.Subtract(23, 20), 3, DOUBLE_SAME, 'substract');
  Inst.I.ToText(3.14, s);
  CheckEqual(s, '3.14');
  Check(Inst.I.ToTextFunc(777) = '777', '777');
  x := Inst.CT.GetCurrentThreadID;
  Check(x <> 0, 'x');
  if not (Inst.ClientSide in [csHttp, csHttpLog, csHttpBearer]) then
  begin
    y := Inst.CT.GetThreadIDAtCreation;
    Check(x = y, 'x=y');
  end;
  y := Inst.CC.GetCurrentThreadID;
  Check(y <> 0, 'y');
  case Inst.ClientSide of
    csDirect,
    csServer,
    csMainThread:
      {$ifdef OSANDROID}
      Check(y = AndroidTestThreadID, 'thrd1');
      {$else}
      Check(y = PtrUInt(MainThreadID), 'thrd1');
      {$endif OSANDROID}
    csBackground,
    csHttp,
    csHttpLog,
    csHttpBearer:
      {$ifdef OSANDROID}
      Check(y <> AndroidTestThreadID, 'thrd2');
      {$else}
      Check(y <> PtrUInt(MainThreadID), 'thrd2');
      {$endif OSANDROID}
  end;
  TestCalculator(Inst.I);
  TestCalculator(Inst.CC); // test the fact that CC inherits from ICalculator
  n := 1000;
  s := Inst.CC.TestRawJson(n, 49, _TESTRAWJSON);
  CheckEqual(length(s), n + 2, 'len TestRawJson');
  CheckHash(s, 4223609852, 'TestRawJson'); // n = 1000
  //CheckHash(s, 2508875362, 'TestRawJson'); // n = 100000000
  C3 := TComplexNumber.Create(0, 0);
  C1 := TComplexNumber.Create(2, 3);
  C2 := TComplexNumber.Create(20, 30);
  List := TCollTestsI.Create;
  Copy := TCollTestsI.Create;
  Item := TCollTest.Create(nil);
  try
    Check(Inst.CC.IsNull(C3));
    for c := 0 to Iterations do
    begin
      Check(not Inst.CC.IsNull(C1));
      C3.Imaginary := 0;
      Inst.CC.Substract(C1, C2, C3);
      CheckSame(C3.Real, c - 18.0);
      CheckSame(C3.Imaginary, -27);
      cust := Inst.CC.TestBlob(C3, Inst.ClientSide);
      Check(PosEx(TEXT_CONTENT_TYPE_HEADER, cust.Header) > 0);
      FormatUtf8('%,%', [C3.Real, C3.Imaginary], s);
      CheckEqual(cust.Content, s);
      V1 := C3.Real;
      V2 := c;
      case c mod 3 of
        0:
          s := DoubleToStr(C3.Real);
        1:
          s := Int32ToUtf8(c);
        2:
          s := QuotedStr(Int32ToUtf8(c), '"');
      end;
      V3 := Inst.CC.TestVariants(s, V1, V2);
      CheckSame(V1, C3.Real);
      CheckSame(V2, C3.Real + c);
      Check(VariantSaveJson(V3) = s);
      s := Inst.CC.TestRawJson(c, c and 31 + 48, _TESTRAWJSON);
      Check(length(s) = integer(c + 2));
      Check(IsValidJson(s));
      if s <> '' then
      begin
        Check(s[1] = '"');
        if c > 0 then
          Check(ord(s[2]) = c and 31 + 48);
        for j := 3 to length(s) - 1 do
          Check(s[j] = s[2]);
        Check(s[length(s)] = '"');
      end;
      Check(Inst.CC.GetCustomer(c, data));
      Check(data.Id = integer(c));
      Check(GetCardinal(pointer(data.AccountNum)) = c);
      people := TOrmPeople.Create;
      try
        people.IDValue := c;
        Inst.CC.FillPeople(people);
        Check(people.ID = c);
        if c = 0 then
        begin
          Check(people.LastName = '');
          Check(people.FirstName = '');
        end
        else
        begin
          Check(people.LastName = FormatUtf8('Last %', [c]));
          Check(people.FirstName = FormatUtf8('First %', [c]));
        end;
      finally
        people.Free;
      end;
      n := c and 7; // not too much data
      Inst.CC.FillPeoples(n, peoples);
      Check(length(peoples) = n);
      for j := 0 to n - 1 do
        with peoples[j] do
        begin
          CheckEqual(IDValue, j);
          CheckEqual(FirstName, UInt32ToUtf8(j));
          CheckEqual(LastName, 'Last');
          CheckEqual(YearOfBirth, 1982 + j);
          CheckEqual(YearOfDeath, 1992 + j);
        end;
      ObjArrayClear(peoples);
      {$ifndef ABIA64} // FPC doesn't follow the AARCH64 ABI -> fixme
      {$ifndef HASNOSTATICRTTI} // need RTTI for static records
      Nav.MaxRows := c;
      Nav.Row0 := c * 2;
      Nav.RowCount := c * 3;
      Nav.IsSQLUpdateBack := c and 1 = 0;
      Nav.EOF := c and 1 = 1;
      Nav2 := Inst.CC.EchoRecord(Nav);
      Check(Nav2.MaxRows = c);
      Check(Nav2.Row0 = c * 2);
      Check(Nav2.RowCount = c * 3);
      Check(Nav2.IsSQLUpdateBack = (c and 1 = 0));
      Check(Nav2.EOF = (c and 1 = 1));
      {$endif HASNOSTATICRTTI}
      {$endif ABIA64}
      if c mod 10 = 1 then
      begin
        Item.Color := Item.Color + 1;
        Item.Length := Item.Color * 2;
        Item.Name := Int32ToUtf8(Item.Color);
        Inst.CC.Collections(Item, List, Copy);
      end;
      if Check(List.Count = Item.Color) or
         Check(Copy.Count = List.Count) then
        for j := 0 to List.Count - 1 do
        begin
          with TCollTest(List.Items[j]) do
          begin
            Check(Color = j + 1);
            Check(Length = Color * 2);
            Check(GetInteger(pointer(Name)) = Color);
          end;
          with TCollTest(Copy.Items[j]) do
          begin
            Check(Color = j + 1);
            Check(Length = Color * 2);
            Check(GetInteger(pointer(Name)) = Color);
          end;
        end;
      C1.Real := C1.Real + 1;
    end;
    C3.Real := maxInt; // magic value for huge content
    cust := Inst.CC.TestBlob(C3, Inst.ClientSide);
    j := length(cust.Content);
    checkutf8(j = 600, 'TestBlob len=%', [j]);
  finally
    C3.Free;
    C1.Free;
    C2.Free;
    Item.Free;
    List.Free;
    Copy.Free;
  end;
  n2 := Inst.CN.Imaginary;
  for c := 0 to Iterations shr 2 do
  begin
    CheckSame(Inst.CN.Imaginary, n2, 1E-9);
    n1 := rnd.NextDouble * 1000;
    Inst.CN.Real := n1;
    CheckSame(Inst.CN.Real, n1);
    CheckSame(Inst.CN.Imaginary, n2, 1E-9);
    n2 := rnd.NextDouble * 1000;
    Inst.CN.Imaginary := n2;
    CheckSame(Inst.CN.Real, n1);
    CheckSame(Inst.CN.Imaginary, n2, 1E-9);
    Inst.CN.Add(1, 2);
    CheckSame(Inst.CN.Real, n1 + 1, 1E-9);
    n2 := n2 + 2;
    CheckSame(Inst.CN.Imaginary, n2, 1E-9);
  end;
  Inst.CN.Assign(3.14, 1.05946);
  CheckSame(Inst.CN.Real, 3.14);
  CheckSame(Inst.CN.Imaginary, 1.05946);
  CheckEqual(Inst.CU.GetContextSessionID, Inst.ExpectedSessionID, 'session');
  CheckEqual(Inst.CG.GetContextSessionGroup, Inst.ExpectedGroupID, 'group');
  CheckEqual(Inst.CS.GetContextSessionUser, Inst.ExpectedUserID, 'user');
  w := Inst.CT.GetContextServiceInstanceID;
  x := Inst.CT.GetCurrentThreadID;
  Check(x <> 0, 'x0');
  y := Inst.CT.GetThreadIDAtCreation;
  z := Inst.CT.GetCurrentRunningThreadID;
  case Inst.ClientSide of
    csServer,
    csDirect:
      begin
        Check(x = y);
        {$ifdef OSANDROID}
        Check(x = AndroidTestThreadID);
        {$else}
        Check(x = PtrUInt(MainThreadID));
        {$endif OSANDROID}
        Check(z = 0);
        Check(w = 0);
      end;
    csHttp,
    csHttpLog,
    csHttpBearer:
      begin
        Check(z <> 0);
        {$ifdef OSANDROID}
        Check(x <> AndroidTestThreadID);
        Check(y <> AndroidTestThreadID);
        {$else}
        Check(x <> PtrUInt(MainThreadID));
        Check(y <> PtrUInt(MainThreadID));
        {$endif OSANDROID}
        Check(w <> 0);
      end;
  // csLocked, csMainThread, csBackground does not apply to CC: ITestPerThread
  else
    begin
      Check(x = y);
      Check(z = 0);
      Check(w <> 0);
    end;
  end;
end;

procedure SetOptions(aClient: TRestClientDBNamed; aAsJsonObject: boolean;
  aOptions: TInterfaceMethodOptions);
var
  s: integer;
begin
  with aClient.Server.Services do
    for s := 0 to count - 1 do
      with Index(s) as TServiceFactoryServer do
      begin
        ResultAsJsonObject := aAsJsonObject;
        if InterfaceTypeInfo <> TypeInfo(ITestPerThread) then
          SetOptions([], aOptions);
      end;
end;

procedure TTestServiceOrientedArchitecture.ClientTest(aClient: TRestClientDBNamed;
  aRouting: TRestServerUriContextClass; aAsJsonObject: boolean;
  aRunInOtherThread: boolean; aOptions: TInterfaceMethodOptions);
var
  Inst: TTestServiceInstances;
  O: TObject;
  sign, sign2, ok: RawUtf8;
  stat: TSynMonitorInputOutput;
  timer: TPrecisionTimer;
begin
  if CheckFailed(aClient <> nil) then
    exit;
  timer.Start;
  FillCharFast(Inst, SizeOf(Inst), 0);
  Inst.ClientSide := aClient.ClientSide;
  ok := '!';
  try
    // define at least ICalculator with specific options
    Check(aClient.ServiceRegister([TypeInfo(ICalculator)], sicShared));
    {
    // no need to register other services - after SetUser "soa" or via GET /stat/soa
    if aClient.Session.Services = nil then
    begin
      // after aClient.SetUser(), can't rely on late registration using "soa"
      Check(aClient.ServiceRegister([TypeInfo(IComplexCalculator)], sicSingle));
      Check(aClient.ServiceRegister([TypeInfo(ITestSession)], sicPerSession));
      Check(aClient.ServiceRegister([TypeInfo(ITestUser)], sicPerUser));
      Check(aClient.ServiceRegister([TypeInfo(ITestGroup)], sicPerGroup));
      Check(aClient.ServiceRegister([TypeInfo(ITestPerThread)], sicPerThread));
    end;
    }
    (aClient.Services['Calculator'] as TServiceFactoryClient).
      ParamsAsJsonObject := aAsJsonObject;
    SetOptions(aClient, aAsJsonObject, aOptions);
    aClient.Server.ServicesRouting := aRouting;
    aClient.ServicesRouting := aRouting.ClientRouting;
    (aClient.Server.Services as TServiceContainerServer).PublishSignature := true;
    sign := aClient.Services['Calculator'].RetrieveSignature;
    sign2 := aClient.Server.Services['Calculator'].RetrieveSignature;
    CheckEqual(sign, sign2, 'sign');
    (aClient.Server.Services as TServiceContainerServer).PublishSignature := false;
    CheckEqual(aClient.Services['Calculator'].RetrieveSignature, '');
    // client access by its GUID or URI (with "soa" resolution)
    {$ifdef HASGENERICS}
    if CheckFailed(
         aClient.Services.Resolve<ICalculator>(Inst.I)) or
       // those services will use late registration via "soa" info
       CheckFailed(
         aClient.Services.Resolve<IComplexCalculator>(Inst.CC)) or
       CheckFailed(
         aClient.Services.Resolve<IComplexNumber>(Inst.CN)) or
       CheckFailed(
         aClient.Services.Resolve<ITestUser>(Inst.CU)) or
       CheckFailed(
         aClient.Services.Resolve<ITestSession>(Inst.CS)) or
       CheckFailed(
         aClient.Services.Resolve<ITestGroup>(Inst.CG)) or
       CheckFailed(
         aClient.Services.Resolve<ITestPerThread>(Inst.CT)) then
      exit;
    {$else}
    if CheckFailed(
         aClient.Services.Info(TypeInfo(ICalculator)).Get(Inst.I)) or
       // those services will use late registration via "soa" info
       CheckFailed(
         aClient.Services.Info(TypeInfo(IComplexCalculator)).Get(Inst.CC)) or
       CheckFailed(
         aClient.Services.Info(TypeInfo(IComplexNumber)).Get(Inst.CN)) or
       CheckFailed(
         aClient.Services.Info(TypeInfo(ITestUser)).Get(Inst.CU)) or
       CheckFailed(
         aClient.Services.Info(TypeInfo(ITestSession)).Get(Inst.CS)) or
       CheckFailed(
         aClient.Services.Info(TypeInfo(ITestGroup)).Get(Inst.CG)) or
       CheckFailed(
         aClient.Services.Info(TypeInfo(ITestPerThread)).Get(Inst.CT)) then
      exit;
    {$endif HASGENERICS}
    O := ObjectFromInterface(Inst.I);
    Check((O <> nil) and
          (Copy(O.ClassName, 1, 21) = 'TInterfacedObjectFake'));
    Inst.ExpectedSessionID := aClient.SessionID;
    if CheckFailed(aClient.SessionUser <> nil) then
      exit;
    aClient.Orm.Retrieve('LogonName=?', [], [aClient.SessionUser.LogonName],
      aClient.SessionUser);
    Inst.ExpectedUserID := aClient.SessionUser.ID;
    Inst.ExpectedGroupID := aClient.SessionUser.GroupRights.ID;
    Test(Inst);
    Inst.I := nil;
    if CheckFailed(aClient.Services.Info(ICalculator).Get(Inst.I)) then
      exit;
    Test(Inst);
    Inst.I := nil;
    if CheckFailed(aClient.Services.Resolve(ICalculator, Inst.I)) then
      exit;
    Test(Inst);
    Finalize(Inst);
    if CheckFailed(aClient.Services['Calculator'].Get(Inst.I)) or
       CheckFailed(aClient.Services['ComplexCalculator'].Get(Inst.CC)) or
       CheckFailed(aClient.Services['ComplexNumber'].Get(Inst.CN)) or
       CheckFailed(aClient.Services['TestUser'].Get(Inst.CU)) or
       CheckFailed(aClient.Services['TestSession'].Get(Inst.CS)) or
       CheckFailed(aClient.Services['TestGroup'].Get(Inst.CG)) or
       CheckFailed(aClient.Services['testperthread'].Get(Inst.CT)) then
      exit;
    {$ifndef CPUARM}
    // The FPC arm optimizer ruins a return address at level -O2
    // So, disable this test until a suitable fix is found.
    Inst.CN.Imaginary;
    {$endif CPUARM}
    Test(Inst);
    SetOptions(aClient, false, []);
    stat := (aClient.Server.Services['Calculator'] as TServiceFactoryServer).stat['ToText'];
    Check(stat.TaskCount > 0);
    ok := '';
  finally
    NotifyProgress([ok, aClient.Name, ' ', timer.Stop]);
  end;
end;

procedure TTestServiceOrientedArchitecture.DirectCall;
var
  Inst: TTestServiceInstances;
begin
  {$ifndef HASNOSTATICRTTI} // Delphi 7/2007 raises "TGuid has no type info"
  Rtti.RegisterFromText(TypeInfo(TCoords), 'x,y:double');
  {$endif HASNOSTATICRTTI}
  FillCharFast(Inst, SizeOf(Inst), 0); // all Expected..ID=0
  Inst.ClientSide := csDirect;
  Inst.I := TServiceCalculator.Create;
  Inst.CC := TServiceComplexCalculator.Create;
  Inst.CN := TServiceComplexNumber.Create;
  Inst.CS := TServiceUserGroupSession.Create;
  Inst.CG := TServiceUserGroupSession.Create;
  Inst.CU := TServiceUserGroupSession.Create;
  Inst.CT := TServicePerThread.Create;
  Test(Inst);
  Test(Inst);
  Test(Inst);
end;

procedure TTestServiceOrientedArchitecture.ExecuteParams(
  Ctxt: TOnInterfaceStubExecuteParamsJson; Info: PRttiInfo; Impl: pointer);
var
  exec: TInterfaceMethodExecute;
  W: TJsonWriter;
  json: RawUtf8;
begin
  // server side: execute the JSON parameters on the actual implementation
  json := '[' + Ctxt.Params + ']'; // ExecuteJson() parses in-place
  W := TJsonWriter.CreateOwnedStream;
  exec := TInterfaceMethodExecute.Create(
    TInterfaceFactory.Get(Info), Ctxt.Method, []);
  try
    W.Add('['); // ExecuteJson() writes only the values
    if Check(exec.ExecuteJson([Impl], pointer(json), W), 'execute') then
    begin
      W.Add(']');
      Ctxt.Returns(W.Text); // e.g. '["1,2,3"]'
    end;
  finally
    exec.Free;
    W.Free;
  end;
end;

procedure TTestServiceOrientedArchitecture.StackParamsCheck(
  const I: IStackParams; const Context: RawUtf8);
{$ifndef HASNOSTATICRTTI}
var
  r: TStackRecord;
  rjson: RawUtf8;
{$endif HASNOSTATICRTTI}
begin
  CheckEqual(I.Ints9(1, 2, 3, 4, 5, 6, 7, 8, 9),
    '1,2,3,4,5,6,7,8,9', Context);
  CheckEqual(I.IntsBools(1, 2, 3, 4, 5, 6, 7, true, false, 8),
    '1,2,3,4,5,6,7,true,false,8', Context);
  CheckEqual(I.IntsBools(-1, -2, -3, -4, -5, -6, -7, false, true, -8),
    '-1,-2,-3,-4,-5,-6,-7,false,true,-8', Context);
  {$ifndef HASNOSTATICRTTI}
  r.A := 10;
  r.B := -20;
  r.C := 30;
  r.D := $123456789;
  r.E := -50;
  rjson := RecordSaveJson(r, TypeInfo(TStackRecord));
  CheckEqual(I.Rec6(1, 2, 3, 4, 5, 6, r), '1,2,3,4,5,6,' + rjson, Context);
  CheckEqual(I.Rec7(1, 2, 3, 4, 5, 6, 7, r), '1,2,3,4,5,6,7,' + rjson, Context);
  CheckEqual(I.Rec8(1, 2, 3, 4, 5, 6, 7, 8, r), '1,2,3,4,5,6,7,8,' + rjson, Context);
  {$endif HASNOSTATICRTTI}
end;

procedure TTestServiceOrientedArchitecture.StackParamsJson(
  Ctxt: TOnInterfaceStubExecuteParamsJson);
var
  impl: IStackParams;
begin
  impl := TServiceStackParams.Create;
  ExecuteParams(Ctxt, TypeInfo(IStackParams), pointer(impl));
end;

{$ifndef HASNOSTATICRTTI}

procedure TTestServiceOrientedArchitecture.RecordParamsJson(
  Ctxt: TOnInterfaceStubExecuteParamsJson);
var
  impl: IRecordParams;
begin
  impl := TServiceRecordParams.Create;
  ExecuteParams(Ctxt, TypeInfo(IRecordParams), pointer(impl));
end;

procedure TTestServiceOrientedArchitecture.RecordParamsCheck(
  const I: IRecordParams; const Context: RawUtf8);
const
  G1: TGuid = '{00112233-4455-6677-8899-AABBCCDDEEFF}';
  G2: TGuid = '{FFEEDDCC-BBAA-9988-7766-554433221100}';
  G3: TGuid = '{0011223A-4457-6677-8899-AABBCCDDEEFF}'; // after VarGuid()
var
  g: TGuid;
  d2: TRecord2D;
  d3: TCoords3;
  dt: TRecordDT;
  s3: TRecord3S;
  s4: TRecord4S;
  di: TRecordDI;
  id: TRecordID;
  si: TRecordSI;
  ss: TRecordIS;
  ti, tj: TRecordTI;
  bi: TRecordBI;
  {$ifdef CPU32}
  d1: TRecord1D;
  {$endif CPU32}
  c2: TRecord2C;
  c3: TRecord3C;
  cd: TRecordCD;
begin
  d2.X := 1.5;
  d2.Y := -2.5;
  d3.X := 3.5;
  d3.Y := 4.5;
  d3.Z := -5.5;
  dt.D := 10.5;
  dt.T := 40000.25;
  s3.A := 1.25;
  s3.B := 2.25;
  s3.C := -3.25;
  s4.P.X := 4.25;
  s4.P.Y := 5.25;
  s4.Q[0] := 6.25;
  s4.Q[1] := -7.25;
  di.D := 0.5;
  di.I := $123456789abc;
  id.I := -10;
  id.D := 20.5;
  si.A := 8.25;
  si.B := 9.25;
  si.I := -11;
  ss.I := 12;
  ss.A := 1.75;
  ss.B := 2.75;
  ss.C := 3.75;
  ti.T := 'first';
  ti.I := 13;
  tj.T := 'second';
  tj.I := -14;
  bi.B := 200;
  bi.I := -$123456789abc;
  CheckEqual(I.Guid(G1, 7, 8.5),
    '00112233-4455-6677-8899-AABBCCDDEEFF 7 8.5', Context);
  CheckEqual(I.TwoGuids(G1, G2, 7), '00112233-4455-6677-8899-AABBCCDDEEFF ' +
    'FFEEDDCC-BBAA-9988-7766-554433221100 7', Context);
  CheckEqual(I.Doubles2(d2, 7, 8.5), '1.5 -2.5 7 8.5', Context);
  CheckEqual(I.Doubles3(d3, 7, 8.5), '3.5 4.5 -5.5 7 8.5', Context);
  CheckEqual(I.DoubleDate(dt, 7, 8.5), '10.5 40000.25 7 8.5', Context);
  CheckEqual(I.Hash(PHash128(@G1)^, 7, 8.5),
    '33221100554477668899aabbccddeeff 7 8.5', Context);
  CheckEqual(I.Singles3(s3, 7, 8.5), '1.25 2.25 -3.25 7 8.5', Context);
  CheckEqual(I.Singles4(9.5, s4, 8.5),
    '9.5 4.25 5.25 6.25 -7.25 8.5', Context);
  CheckEqual(I.DoubleInt(di, 7, 8.5), '0.5 20015998343868 7 8.5', Context);
  CheckEqual(I.IntDouble(id, 7, 8.5), '-10 20.5 7 8.5', Context);
  CheckEqual(I.SinglesInt(si, 7, 8.5), '8.25 9.25 -11 7 8.5', Context);
  CheckEqual(I.IntSingles(ss, 7, 8.5), '1.75 12 2.75 3.75 7 8.5', Context);
  CheckEqual(I.TextInt(ti, 7, 8.5), 'first 13 7 8.5', Context);
  CheckEqual(I.ByteInt(bi, 7, 8.5), '200 -20015998343868 7 8.5', Context);
  {$ifdef CPU32}
  d1.X := 6.5;
  CheckEqual(I.Double1(d1, 7, 8.5), '6.5 7 8.5', Context);
  CheckEqual(I.Double1Last(1, 2, 3, 4, 5, 6, 7, 8, d1, 7, 9),
    '1 2 3 4 5 6 7 8 6.5 7 9', Context);
  {$endif CPU32}
  g := G1;
  I.VarGuid(g, 7, 2.5);
  CheckUtf8(IsEqualGuid(g, G3), Context);
  {$ifndef NORECORDONSTACK}
  CheckEqual(I.Guid3(1, 2, 3, G1, 7, 8.5),
    '1 2 3 00112233-4455-6677-8899-AABBCCDDEEFF 7 8.5', Context);
  CheckEqual(I.Guid5(1, 2, 3, 4, 5, G1, 7, 8.5),
    '1 2 3 4 5 00112233-4455-6677-8899-AABBCCDDEEFF 7 8.5', Context);
  CheckEqual(I.Doubles2Last(1, 2, 3, 4, 5, 6, 7, d2, 8, 9.5),
    '1 2 3 4 5 6 7 1.5 -2.5 8 9.5', Context);
  CheckEqual(I.Doubles3Last(1, 2, 3, 4, 5, 6, d3, 8, 9.5),
    '1 2 3 4 5 6 3.5 4.5 -5.5 8 9.5', Context);
  CheckEqual(I.Singles4Last(1, 2, 3, 4, 5, s4, 8, 9.5),
    '1 2 3 4 5 4.25 5.25 6.25 -7.25 8 9.5', Context);
  CheckEqual(I.DoubleInt6(1, 2, 3, 4, 5, 6, di, 8, 9.5),
    '1 2 3 4 5 6 0.5 20015998343868 8 9.5', Context);
  CheckEqual(I.DoubleIntLast(1, 2, 3, 4, 5, 6, 7, 8, di, 9, 9.5),
    '1 2 3 4 5 6 7 8 0.5 20015998343868 9 9.5', Context);
  CheckEqual(I.TextInt6(true, false, true, false, true, true, ti, false, tj, 7),
    '1 0 1 0 1 1 first 13 0 second -14 7', Context);
  {$endif NORECORDONSTACK}
  c2.A := 1.25;
  c2.B := -2.5;
  c3.A := 3.75;
  c3.B := -4.5;
  c3.C := 5.25;
  cd.C := -6.75;
  cd.D := 7.5;
  CheckEqual(I.Currencies(c2, c3, cd, 8, 9.5),
    '1.25 -2.50 3.75 -4.50 5.25 -6.75 7.5 8 9.5', Context);
  {$ifndef NORECORDONSTACK}
  CheckEqual(I.CurrenciesLast(1, 2, 3, 4, 5, 6, c2, c3, 7),
    '1 2 3 4 5 6 1.25 -2.50 3.75 -4.50 5.25 7', Context);
  {$endif NORECORDONSTACK}
end;

{$endif HASNOSTATICRTTI}

{$ifdef HASPARALOCS}

procedure TTestServiceOrientedArchitecture.ParaLocsCheck(Info: PRttiInfo);
var
  factory: TInterfaceFactory;
  reg, fpreg, stack: integer;

  // our own layout should match the registers and stack used by the compiler
  procedure ParamCheck(const MethodName, Param: RawUtf8);
  var
    m, n: PtrInt;
  begin
    m := factory.FindMethodIndexExact(MethodName);
    if CheckFailed(m >= 0, 'ParaLocs') then
      exit;
    with factory.Methods[m] do
      for n := 1 to high(Args) do // ignore self and the result
        with Args[n] do
          if (ValueDirection <> imdResult) and
             PropNameEquals(ShortStringToUtf8(ParamName^), Param) then
            CheckUtf8((RegisterIdent = reg) and
                      (FPRegisterIdent = fpreg) and
                      (InStackOffset = stack),
              '%.% reg=%/% fpreg=%/% stack=%/%', [InterfaceDotMethodName,
               Param, RegisterIdent, reg, FPRegisterIdent, fpreg,
               InStackOffset, stack]);
  end;

{$ifdef FPC}
const // from 1 = first parameter register, as in RegisterIdent
  {$ifdef ABIX86}
  REGS: array[1..3] of byte = (0, 2, 1); // EAX EDX ECX
  {$endif ABIX86}
  {$ifdef ABIWINX64}
  REGS: array[1..4] of byte = (1, 2, 8, 9); // RCX RDX R8 R9
  SHADOW = 32; // included in the compiler offsets, but not in InStackOffset
  {$else}
  SHADOW = 0;
  {$endif ABIWINX64}
  {$ifdef ABISYSVX64}
  REGS: array[1..6] of byte = (5, 4, 2, 1, 8, 9); // RDI RSI RDX RCX R8 R9
  {$endif ABISYSVX64}
  {$ifdef ABIA32}
  REGS: array[1..4] of byte = (0, 1, 2, 3); // R0..R3
  {$endif ABIA32}
  {$ifdef ABIA64}
  REGS: array[1..8] of byte = (0, 1, 2, 3, 4, 5, 6, 7); // X0..X7
  {$endif ABIA64}
var
  table: PIntfMethodTable;
  entry: PIntfMethodEntry;
  param: PVmtMethodParam;
  m, p, i: PtrInt;
begin
  factory := TInterfaceFactory.Get(Info);
  table := PInterfaceData(GetTypeData(pointer(Info)))^.MethodTable;
  for m := 0 to table^.Count - 1 do // without the inherited methods
  begin
    entry := table^.Method[m];
    for p := 0 to entry^.ParamCount - 1 do
    begin
      param := entry^.Param[p];
      reg := 0;
      fpreg := 0;
      stack := -1;
      for i := param^.ParaLocs^.Count - 1 downto 0 do
        with param^.ParaLocs^.Location[i]^ do
          if Reference then
            stack := Offset - SHADOW
          else if RegType = TRegisterType.Int then
            reg := ByteScanIndex(@REGS, length(REGS), RegNumber) + 1
          else
            fpreg := RegNumber + 1;
      ParamCheck(ShortStringToUtf8(entry^.NamePtr^),
        ShortStringToUtf8(param^.NamePtr^));
    end;
  end;
end;
{$else}
var
  ctx: TRttiContext;
  method: System.Rtti.TRttiMethod;
  params: TArray<TRttiParameter>;
  invoke: TMethodImplementation.TInvokeInfo;
  p, loc: integer;
begin
  factory := TInterfaceFactory.Get(Info);
  for method in ctx.GetType(pointer(Info)).GetDeclaredMethods do
  begin
    params := method.GetParameters;
    invoke := TMethodImplementation.TInvokeInfo.Create(
      method.CallingConvention, {HasSelf=}true);
    try
      invoke.Populate(false, pointer(Info), params, method.ReturnType);
      invoke.Seal;
      for p := 0 to high(params) do
      begin
        loc := invoke.GetParamLocs[p + 1].FOffset; // [0] is self
        reg := 0;
        fpreg := 0;
        stack := -1;
        {$ifdef ABISYSVX64}
        if loc >= $10000008 then // RDI RSI RDX RCX R8 R9
          if (params[p].ParamType.Handle = TypeInfo(double)) and
             not invoke.GetParamLocs[p + 1].FByRefParam then
            continue // a double after XMM7 is on the stack, as actually called
          else
            reg := loc - $10000007
        else if loc >= $10000000 then // XMM0..XMM7
          fpreg := loc - $0fffffff
        {$else}
        if loc < -4 then // XMM0..XMM3 on Win64
          fpreg := -4 - loc
        else if loc < 0 then // EAX EDX ECX or RCX RDX R8 R9
          reg := -loc
        {$endif ABISYSVX64}
        else
          stack := loc;
        ParamCheck(StringToUtf8(method.Name), StringToUtf8(params[p].Name));
      end;
    finally
      invoke.Free;
    end;
  end;
end;
{$endif FPC}

{$endif HASPARALOCS}

procedure TTestServiceOrientedArchitecture.FactoryGet(const Params: array of const);
begin
  TInterfaceFactory.Get(Params[0].VPointer);
end;

procedure TTestServiceOrientedArchitecture.StackParameters;
var
  I: IStackParams;
  {$ifndef HASNOSTATICRTTI}
  R: IRecordParams;
  {$endif HASNOSTATICRTTI}
  m: integer;
begin
  {$ifndef HASNOSTATICRTTI}
  Rtti.RegisterFromText(TypeInfo(TStackRecord), 'a,b,c,d,e:Int64');
  Rtti.RegisterFromText(TypeInfo(TCoords3), 'x,y,z:double');
  {$endif HASNOSTATICRTTI}
  // direct call to the implementation class
  I := TServiceStackParams.Create;
  StackParamsCheck(I, 'direct');
  I := nil;
  // client side (TInterfacedObjectFake) -> JSON -> server side (RawExecute)
  with TInterfaceStub.Create(TypeInfo(IStackParams), I) do
    for m := 0 to InterfaceFactory.MethodsCount - 1 do
      Executes(InterfaceFactory.Methods[m].Uri, StackParamsJson);
  StackParamsCheck(I, 'stub');
  I := nil;
  {$ifndef HASNOSTATICRTTI}
  // idem with const records, including TRecord2D as JSON object
  Rtti.RegisterFromText(TypeInfo(TRecord2D), 'x,y:double');
  R := TServiceRecordParams.Create;
  RecordParamsCheck(R, 'direct');
  R := nil;
  with TInterfaceStub.Create(TypeInfo(IRecordParams), R) do
    for m := 0 to InterfaceFactory.MethodsCount - 1 do
      Executes(InterfaceFactory.Methods[m].Uri, RecordParamsJson);
  RecordParamsCheck(R, 'stub');
  R := nil;
  {$endif HASNOSTATICRTTI}
  {$ifdef HASPARALOCS}
  ParaLocsCheck(TypeInfo(IStackParams));
  ParaLocsCheck(TypeInfo(IRecordParams));
  ParaLocsCheck(TypeInfo(ICalculator));
  ParaLocsCheck(TypeInfo(IComplexCalculator));
  {$endif HASPARALOCS}
  {$ifdef FPC}
  // records which could not be located from their RTTI should be rejected
  CheckRaised(FactoryGet, [TypeInfo(IBitpacked)], EInterfaceFactory, 'bits1');
  {$ifdef RECORDBYVALUE}
  CheckRaised(FactoryGet, [TypeInfo(IBitpackedMember)],
    EInterfaceFactory, 'bits2');
  {$else}
  Check(TInterfaceFactory.Get(TypeInfo(IBitpackedMember)) <> nil, 'bits2');
  {$endif RECORDBYVALUE}
  ParaLocsCheck(TypeInfo(IBitpackedKnown));
  {$ifdef ABISYSVX64}
  CheckRaised(FactoryGet, [TypeInfo(IExtendedMember)],
    EInterfaceFactory, 'ext');
  {$endif ABISYSVX64}
  {$endif FPC}
  {$ifdef NORECORDONSTACK}
  // small records and HFA are passed by value on the stack: not supported yet
  CheckRaised(FactoryGet, [TypeInfo(IStackGuid)], EInterfaceFactory, 'guid');
  CheckRaised(FactoryGet, [TypeInfo(IStackHfa)], EInterfaceFactory, 'hfa');
  {$else}
  {$ifndef HASNOSTATICRTTI}
  // a HFA with no register left should go on the stack, by reference or value
  with TInterfaceFactory.Get(TypeInfo(IStackHfa)).Methods[0] do
    if CheckEqual(length(Args), 19, 'hfa args') then
      with Args[17] do
      begin
        CheckEqualShort(ParamName^, 'p');
        Check(vIsOnStack in ValueKindAsm, 'hfa stack');
        CheckEqual(RegisterIdent, 0, 'hfa reg');
        CheckEqual(FPRegisterIdent, 0, 'hfa fpreg');
        {$ifdef HFABYVALUE}
        Check(RawExecute = reValStack, 'hfa value');
        {$else}
        Check(RawExecute = reRefStack, 'hfa ref');
        {$endif HFABYVALUE}
      end;
  {$endif HASNOSTATICRTTI}
  {$endif NORECORDONSTACK}
end;

type
  TServiceFactoryServerAccess = class(TServiceFactoryServer);

  TTestGcInstance = class(TInterfacedObject)
    ID: integer;
    Released: PIntegerDynArray;
    destructor Destroy; override;
  end;

destructor TTestGcInstance.Destroy;
begin
  AddInteger(Released^, ID);
  inherited Destroy;
end;

procedure TTestServiceOrientedArchitecture.InstanceGarbageCollection;
var
  f: TServiceFactoryServerAccess;
  inst: TServiceFactoryServerInstance;
  obj: TTestGcInstance;
  hold: IInterface;
  released: TIntegerDynArray;
  i: integer;
begin
  f := TServiceFactoryServerAccess.Create(fMain.Server, TypeInfo(IComplexNumber),
    sicClientDriven, TServiceComplexNumber, '', 60, nil);
  try
    FillCharFast(inst, SizeOf(inst), 0);
    for i := 0 to 5 do
    begin
      obj := TTestGcInstance.Create;
      obj.ID := i;
      obj.Released := @released;
      IInterface(obj)._AddRef; // one reference owned by the factory
      if i = 2 then
        hold := obj; // cannot be released by normal GC yet
      inst.Instance := obj;
      inst.InstanceID := i + 1;
      inst.Session := 1 + (i and 1);
      f.fInstances.DynArray.Add(inst);
    end;
    f.fInstances.DynArray.Sorted := true;
    CheckEqual(f.DoInstanceGCSession(3), 0);
    CheckEqual(f.DoInstanceGCSession(1), 3);
    CheckEqual(f.InstanceCount, 3);
    Check(f.fInstances.DynArray.Sorted);
    for i := 0 to 2 do
      CheckEqual(f.fInstance[i].InstanceID, (i + 1) * 2);
    CheckEqual(f.InstanceGCCount, 3);
    CheckEqual(length(released), 0); // merely queued, not released
    CheckEqual(f.DoInstanceGC(1), 2);
    CheckEqual(f.InstanceGCCount, 1);
    CheckEqual(IntegerDynArrayToCsv(released), '0,4'); // original release order
    hold := nil; // now RefCount=1, but same tick is throttled
    CheckEqual(f.DoInstanceGC(1), 0);
    CheckEqual(f.DoInstanceGC(2), 1);
    CheckEqual(IntegerDynArrayToCsv(released), '0,4,2');
    hold := f.fInstance[0].Instance; // Final releases even with RefCount > 1
    CheckEqual(f.DoInstanceGCSession(2), 3);
    CheckEqual(f.InstanceCount, 0);
    CheckEqual(f.DoInstanceGC(0, true), 3);
    CheckEqual(f.InstanceGCCount, 0);
    CheckEqual(IntegerDynArrayToCsv(released), '0,4,2,3,5');
    hold := nil;
    CheckEqual(IntegerDynArrayToCsv(released), '0,4,2,3,5,1');
  finally
    hold := nil;
    f.Free;
  end;
end;

type
  // should not collide with the framework errors component
  // - note: records <= 16 bytes can not be passed as const on all 64-bit ABIs
  Error = packed record
    Code: Int64;
    Text, Info: RawUtf8;
  end;

  // same type name as in test.core.base.pas
  TRecordPeople = packed record
    FullName, Phone: RawUtf8;
    Age: Int64;
  end;

  TOpenApiLevel = (olLow, olMedium, olHigh);
  TOpenApiLevels = set of TOpenApiLevel;
  TOpenApiSubLevel = olMedium .. olHigh; // Delphi needs a named type for RTTI
  TOpenApiSubLevels = set of TOpenApiSubLevel;

  // serialized as custom text
  TOpenApiColor = (ocRed, ocDarkGreen);
  TOpenApiColors = set of TOpenApiColor;

  // serialized as text by a custom callback
  TOpenApiPrice = packed record
    Amount: currency;
    Code, Info: RawUtf8;
  end;

  // not registered: serialized as Base64 text if the compiler has no field RTTI
  TOpenApiRaw = packed record
    a, b, c: Int64;
  end;

  // serialized as hexadecimal text by RegisterBinaryType()
  TOpenApiKey = type Int64;

  TOpenApiTags = array[0..1] of RawUtf8;
  TOpenApiOrder = packed record
    Id: Int64;
    Lines: array of record
      Sku: RawUtf8;
      Qty: integer;
    end;
    Level: TOpenApiLevel;
    Extra: RawJson;
    Created: TDateTime;
    Data: RawBlob;
    Key: TOpenApiKey;
    Tags: TOpenApiTags;
    Owner: TSynPersistent;
  end;
  TOpenApiOrders = array of TOpenApiOrder;

  IOpenApiCallback = interface(IInvokable)
    ['{0B4A3B1E-56E4-4C83-9C55-3C0F3F0B7D21}']
    procedure Notify(Id: Int64);
  end;

  IOpenApiTest = interface(IInvokable)
    ['{4D3A7C52-8E1B-4F60-9B27-61C0D5E8F3A4}']
    procedure Nothing;
    function Add(n1, n2: integer): integer;
    procedure Swap(var a: Int64; var b: double; out sum: currency);
    procedure Text(const u: RawUtf8; const s: string);
    {$ifdef ISDELPHI2010_OR_FPC_NEWRTTI}
    procedure Guid(var id: TGuid);
    procedure Raw(const r: TOpenApiRaw; out s: TOpenApiRaw);
    {$endif ISDELPHI2010_OR_FPC_NEWRTTI}
    function Date(const d: TDateTime): TDateTime;
    function Blob(const b: RawBlob): RawBlob;
    function Level(one: TOpenApiLevel; some: TOpenApiLevels;
      sub: TOpenApiSubLevels; log: TSynLogLevels): TOpenApiLevels;
    function Color(one: TOpenApiColor; some: TOpenApiColors): TOpenApiColor;
    function Nullable(const i: TNullableInteger;
      const f: TNullableFloat): TNullableFloat;
    function Json(const v: variant; const j: RawJson; const d: IDocDict): variant;
    function Price(const p: TOpenApiPrice): TOpenApiPrice;
    function Orders(const o: TOpenApiOrders): TOpenApiOrders;
    function Same(const p: test.core.base.TRecordPeople;
      const q: TRecordPeople): Error;
    procedure Lists(const u: TRawUtf8List; out v: TRawUtf8List;
      out p: TSynPersistent);
    function Custom(const txt: RawUtf8): TServiceCustomAnswer;
    function Status(code: integer): TServiceCustomStatus;
    procedure Fail(const msg: RawUtf8);
    procedure Subscribe(const callback: IOpenApiCallback);
  end;

  TOpenApiTest = class(TInterfacedObject, IOpenApiTest)
  public
    class procedure PriceWriter(W: TJsonWriter; Data: pointer;
      Options: TTextWriterWriteObjectOptions);
    procedure Nothing;
    function Add(n1, n2: integer): integer;
    procedure Swap(var a: Int64; var b: double; out sum: currency);
    procedure Text(const u: RawUtf8; const s: string);
    {$ifdef ISDELPHI2010_OR_FPC_NEWRTTI}
    procedure Guid(var id: TGuid);
    procedure Raw(const r: TOpenApiRaw; out s: TOpenApiRaw);
    {$endif ISDELPHI2010_OR_FPC_NEWRTTI}
    function Date(const d: TDateTime): TDateTime;
    function Blob(const b: RawBlob): RawBlob;
    function Level(one: TOpenApiLevel; some: TOpenApiLevels;
      sub: TOpenApiSubLevels; log: TSynLogLevels): TOpenApiLevels;
    function Color(one: TOpenApiColor; some: TOpenApiColors): TOpenApiColor;
    function Nullable(const i: TNullableInteger;
      const f: TNullableFloat): TNullableFloat;
    function Json(const v: variant; const j: RawJson; const d: IDocDict): variant;
    function Price(const p: TOpenApiPrice): TOpenApiPrice;
    function Orders(const o: TOpenApiOrders): TOpenApiOrders;
    function Same(const p: test.core.base.TRecordPeople;
      const q: TRecordPeople): Error;
    procedure Lists(const u: TRawUtf8List; out v: TRawUtf8List;
      out p: TSynPersistent);
    function Custom(const txt: RawUtf8): TServiceCustomAnswer;
    function Status(code: integer): TServiceCustomStatus;
    procedure Fail(const msg: RawUtf8);
    procedure Subscribe(const callback: IOpenApiCallback);
  end;

  IOpenApiThread = interface(IInvokable)
    ['{A3E1F0C4-2D5B-4B7E-8F19-7C2D9E6B5A10}']
    function Next(n: integer): integer;
  end;

  TOpenApiThread = class(TInterfacedObject, IOpenApiThread)
  public
    function Next(n: integer): integer;
  end;

const
  OPENAPICOLOR: array[TOpenApiColor] of RawUtf8 = (
    'red', 'dark green');

class procedure TOpenApiTest.PriceWriter(W: TJsonWriter; Data: pointer;
  Options: TTextWriterWriteObjectOptions);
begin
  with TOpenApiPrice(Data^) do
    W.AddJsonString(FormatUtf8('% %', [Amount, Code]));
end;

procedure TOpenApiTest.Nothing;
begin
end;

function TOpenApiTest.Add(n1, n2: integer): integer;
begin
  result := n1 + n2;
end;

procedure TOpenApiTest.Swap(var a: Int64; var b: double; out sum: currency);
begin
  inc(a);
  b := b + 0.25;
  sum := a + b;
end;

procedure TOpenApiTest.Text(const u: RawUtf8; const s: string);
begin
end;

{$ifdef ISDELPHI2010_OR_FPC_NEWRTTI}
procedure TOpenApiTest.Guid(var id: TGuid);
begin
end;

procedure TOpenApiTest.Raw(const r: TOpenApiRaw; out s: TOpenApiRaw);
begin
  s := r;
  inc(s.a);
end;
{$endif ISDELPHI2010_OR_FPC_NEWRTTI}

function TOpenApiTest.Date(const d: TDateTime): TDateTime;
begin
  result := d;
end;

function TOpenApiTest.Blob(const b: RawBlob): RawBlob;
begin
  result := b;
end;

function TOpenApiTest.Level(one: TOpenApiLevel; some: TOpenApiLevels;
  sub: TOpenApiSubLevels; log: TSynLogLevels): TOpenApiLevels;
begin
  if log <> [low(TSynLogLevel) .. high(TSynLogLevel)] then
    EServiceException.RaiseU('Unexpected 32-bit set');
  result := some + sub + [one];
end;

function TOpenApiTest.Color(one: TOpenApiColor;
  some: TOpenApiColors): TOpenApiColor;
begin
  result := one;
end;

function TOpenApiTest.Nullable(const i: TNullableInteger;
  const f: TNullableFloat): TNullableFloat;
begin
  result := f;
end;

function TOpenApiTest.Json(const v: variant; const j: RawJson;
  const d: IDocDict): variant;
begin
  result := v;
end;

function TOpenApiTest.Price(const p: TOpenApiPrice): TOpenApiPrice;
begin
  result := p;
end;

function TOpenApiTest.Orders(const o: TOpenApiOrders): TOpenApiOrders;
begin
  result := o;
end;

function TOpenApiTest.Same(const p: test.core.base.TRecordPeople;
  const q: TRecordPeople): Error;
begin
  result.Code := p.YearOfBirth;
  result.Text := q.FullName;
end;

procedure TOpenApiTest.Lists(const u: TRawUtf8List; out v: TRawUtf8List;
  out p: TSynPersistent);
begin
  v.AddRawUtf8List(u);
end;

function TOpenApiTest.Custom(const txt: RawUtf8): TServiceCustomAnswer;
begin
  result.Header := TEXT_CONTENT_TYPE_HEADER;
  result.Content := txt;
  result.Status := HTTP_ACCEPTED;
end;

function TOpenApiTest.Status(code: integer): TServiceCustomStatus;
begin
  result := code;
end;

procedure TOpenApiTest.Fail(const msg: RawUtf8);
begin
  EServiceException.RaiseU(msg);
end;

procedure TOpenApiTest.Subscribe(const callback: IOpenApiCallback);
begin
end;

function TOpenApiThread.Next(n: integer): integer;
begin
  result := n + 1;
end;

// JSON schemas are case-sensitive
function CaseSensitiveJson(const json: RawUtf8): variant;
begin
  result := _Json(json, JSON_FAST_FLOAT + [dvoNameCaseSensitive]);
end;

// validate a value against the JSON schema subset used by OpenApiFromModel()
function MatchSchema(const schemas, schema: TDocVariantData;
  const value: variant): boolean;
var
  i, j, n: PtrInt;
  i64: Int64;
  guid: TGuid;
  json: PDocVariantData;
  v, s: PDocVariantData;
  kind, name, types: RawUtf8;
begin
  result := false; // any unknown keyword is an error
  v := _Safe(value);
  if VarIsEmptyOrNull(value) then
    kind := 'null'
  else if v^.IsObject then
    kind := 'object'
  else if v^.IsArray then
    kind := 'array'
  else if VarIsString(value) then
    kind := 'string'
  else if TVarData(value).VType = varBoolean then
    kind := 'boolean'
  else if VariantToInt64(value, i64) then
    kind := 'integer'
  else
    kind := 'number';
  for i := 0 to schema.Count - 1 do
  begin
    s := _Safe(schema.Values[i]);
    name := schema.Names[i];
    if name = '$ref' then
    begin
      name := VariantToUtf8(schema.Values[i]);
      if (PosEx('#/components/schemas/', name) <> 1) or
         not schemas.GetAsObject(copy(name, 22, maxInt), json) or
         not MatchSchema(schemas, json^, value) then
        exit;
    end
    else if name = 'type' then
    begin
      types := VariantToUtf8(schema.Values[i]); // e.g. number or ["number","null"]
      if (PosEx(kind, types) = 0) and
         ((kind <> 'integer') or // an integer is also a number
          (PosEx('number', types) = 0)) then
        exit;
    end
    else if name = 'enum' then
    begin
      if s^.SearchItemByValue(value) < 0 then
        exit;
    end
    else if name = 'anyOf' then
    begin
      n := 0;
      for j := 0 to s^.Count - 1 do
        if MatchSchema(schemas, _Safe(s^.Values[j])^, value) then
          inc(n);
      if n = 0 then
        exit;
    end
    else if name = 'minimum' then
    begin
      if (kind = 'integer') and
         (i64 < schema.I[name]) then
        exit;
    end
    else if (name = 'minItems') or
            (name = 'maxItems') then
    begin
      if (kind = 'array') and
         (CompareInteger(v^.Count, schema.I[name]) =
          1 - 2 * ord(name = 'minItems')) then
        exit;
    end
    else if name = 'required' then
    begin
      if kind = 'object' then
        for j := 0 to s^.Count - 1 do
          if not v^.Exists(VariantToUtf8(s^.Values[j])) then
            exit;
    end
    else if name = 'properties' then
    begin
      if kind = 'object' then
        for j := 0 to s^.Count - 1 do
        begin
          n := v^.GetValueIndex(s^.Names[j]);
          if (n >= 0) and
             not MatchSchema(schemas, _Safe(s^.Values[j])^, v^.Values[n]) then
            exit;
        end;
    end
    else if name = 'additionalProperties' then
    begin
      if (kind = 'object') and
         not schema.B[name] then
        for j := 0 to v^.Count - 1 do
          if not schema.O['properties']^.Exists(v^.Names[j]) then
            exit;
    end
    else if name = 'prefixItems' then
    begin
      if kind = 'array' then
        for j := 0 to MinPtrInt(s^.Count, v^.Count) - 1 do
          if not MatchSchema(schemas, _Safe(s^.Values[j])^, v^.Values[j]) then
            exit;
    end
    else if name = 'items' then
    begin
      if kind = 'array' then
        for j := schema.A['prefixItems']^.Count to v^.Count - 1 do
          if not s^.IsObject or // "items":false
             not MatchSchema(schemas, s^, v^.Values[j]) then
            exit;
    end
    else if name = 'format' then
    begin
      if (schema.U[name] = 'uuid') and
         not RawUtf8ToGuid(VariantToUtf8(value), guid) then
        exit;
    end
    else if FindPropName(['contentEncoding', 'description',
              'x-enum-varnames'], name) < 0 then
      exit;
  end;
  result := true;
end;

procedure TTestServiceOrientedArchitecture.OpenApi;
var
  srv: TRestServerFullMemory;
  svc: TServiceFactoryServerAbstract;
  doc: variant;
  paths, schemas: PDocVariantData;
  fn: TFileName;
  i, n: PtrInt;

  function Load(server: TRestServer; const source: TFileName = '';
    const url: RawUtf8 = ''): boolean;
  begin
    doc := CaseSensitiveJson(OpenApiFromModel(server, url, source));
    paths := _Safe(doc)^.O['paths'];
    schemas := _Safe(doc)^.O['components']^.O['schemas'];
    result := _Safe(doc)^.U['openapi'] = '3.1.0';
  end;

  function Responses(const uri: RawUtf8): PDocVariantData;
  begin
    result := paths^.O[uri]^.O['post']^.O['responses'];
  end;

  function Output(const uri: RawUtf8; status: integer): PDocVariantData;
  begin
    if not Responses(uri)^.GetAsObject(UInt32ToUtf8(status), result) then
      result := Responses(uri)^.O['default'];
    result := result^.O['content'];
  end;

  procedure Ask(const uri, body, expected: RawUtf8;
    status: integer = HTTP_SUCCESS; server: TRestServer = nil);
  var
    call: TRestUriParams;
    content: PDocVariantData;
    bak: boolean;
  begin
    if not CheckUtf8(paths^.Exists(uri), uri) then
      exit;
    // validate the request against the description
    if body <> '' then
    begin
      content := paths^.O[uri]^.O['post']^.O['requestBody']^.O['content']^.
        O['application/json'];
      CheckUtf8(content^.Exists('schema'), uri);
      CheckUtf8(MatchSchema(schemas^, content^.O['schema']^,
        CaseSensitiveJson(body)) = (status <> HTTP_NOTACCEPTABLE),
        '% request', [uri]);
    end;
    // actual execution of the service
    // with a User-Agent as any REST client, otherwise may return extended JSON
    call.Init('root' + uri, 'POST',
      JSON_CONTENT_TYPE_HEADER + #13#10'User-Agent: test', body);
    UniqueRawUtf8(call.InBody); // body constants would be parsed in-place
    call.RestAccessRights := @FULL_ACCESS_RIGHTS;
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      if server = nil then
        server := srv;
      server.Uri(call);
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    CheckEqual(call.OutStatus, status, uri);
    if expected <> '' then
      CheckEqual(call.OutBody, expected, uri);
    // validate the response against the description
    content := Output(uri, status);
    if content^.GetAsObject('application/json', content) then
      CheckUtf8(content^.Exists('schema') and
        MatchSchema(schemas^, content^.O['schema']^,
          CaseSensitiveJson(call.OutBody)), '% response', [uri])
    else
      CheckUtf8(Output(uri, status)^.Exists('*/*'), uri);
  end;

  // unexpected responses should not match the description
  procedure Reject(const uri, body: RawUtf8);
  var
    content: PDocVariantData;
  begin
    content := Output(uri, HTTP_SUCCESS);
    if CheckUtf8(content^.GetAsObject('application/json', content), uri) then
      CheckUtf8(not MatchSchema(schemas^, content^.O['schema']^,
        CaseSensitiveJson(body)), '% reject %', [uri, body]);
  end;

  procedure GetDescription(status: integer; const expected: RawUtf8);
  var
    call: TRestUriParams;
    bak: boolean;
  begin
    call.Init('root/wrapper/openapi.json', 'GET', '', '');
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      srv.Uri(call);
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    CheckEqual(call.OutStatus, status, 'openapi.json');
    CheckUtf8(PosEx(expected, call.OutBody) > 0, call.OutBody);
    if status = HTTP_SUCCESS then
      CheckEqual(PosEx(JSON_CONTENT_TYPE_HEADER_VAR, call.OutHead), 1, 'head');
  end;

begin
  Rtti.RegisterTypes([
    TypeInfo(TOpenApiLevel), TypeInfo(TOpenApiTags), TypeInfo(TSynPersistent)]);
  Rtti.RegisterBinaryType(TypeInfo(TOpenApiKey));
  Rtti.RegisterFromText([
    TypeInfo(Error),
      'Code:Int64 Text,Info:RawUtf8',
    TypeInfo(TRecordPeople),
      'FullName,Phone:RawUtf8 Age:Int64',
    TypeInfo(TOpenApiPrice),
      'Amount:currency Code,Info:RawUtf8',
    TypeInfo(TOpenApiOrder),
      'Id:Int64 Lines:[Sku:RawUtf8 Qty:integer] Level:TOpenApiLevel ' +
      'Extra:RawJson Created:TDateTime Data:RawBlob Key:TOpenApiKey ' +
      'Tags:TOpenApiTags Owner:TSynPersistent']);
  TRttiJson.RegisterCustomEnumValues(
    TypeInfo(TOpenApiColor), TypeInfo(TOpenApiColors), @OPENAPICOLOR);
  TRttiJson.RegisterCustomSerializer(
    TypeInfo(TOpenApiPrice), nil, TOpenApiTest.PriceWriter);
  srv := TRestServerFullMemory.CreateWithOwnModel([]);
  try
    Check(Load(srv) and paths^.IsObject and (paths^.Count = 0), 'no service');
    svc := srv.ServiceRegister(TOpenApiTest, [TypeInfo(IOpenApiTest)], sicShared);
    srv.ServiceRegister(TOpenApiThread, [TypeInfo(IOpenApiThread)], sicPerThread).
      ResultAsJsonObjectWithoutResult := true;
    if CheckFailed(Load(srv), 'load') then
      exit;
    // Subscribe() has a callback parameter, and IOpenApiThread one method
    CheckEqual(paths^.Count, svc.InterfaceFactory.MethodsCount - 1 + 1, 'paths');
    Check(not paths^.Exists('/OpenApiTest/Subscribe'), 'callback');
    Check(not Responses('/OpenApiTest/Add')^.Exists('403'), 'no authentication');
    // fixed-size tuples, with zero, one or several output parameters
    Ask('/OpenApiTest/Nothing', '', '{"result":[]}');
    Reject('/OpenApiTest/Nothing', '{"result":[1]}');
    Ask('/OpenApiTest/Add', '{"n1":1,"n2":2}', '{"result":[3]}');
    Reject('/OpenApiTest/Add', '{"result":[]}');
    Reject('/OpenApiTest/Add', '{"result":[1,2]}');
    Reject('/OpenApiTest/Add', '{"result":["1"]}');
    Reject('/OpenApiTest/Add', '{"result":[1.5]}');
    Reject('/OpenApiTest/Add', '{"result":1}');
    Reject('/OpenApiTest/Add', '{}');
    Ask('/OpenApiTest/Swap', '{"a":1,"b":2.5}', '{"result":[2,2.75,4.75]}');
    Reject('/OpenApiTest/Swap', '{"result":[2,2.75]}');
    // missing input parameters have a default value
    Ask('/OpenApiTest/Add', '{"n1":1}', '{"result":[1]}');
    Ask('/OpenApiTest/Add', '{}', '{"result":[0]}');
    Ask('/OpenApiTest/Add', '', '{"result":[0]}');
    Check(not paths^.O['/OpenApiTest/Add']^.O['post']^.O['requestBody']^.
      B['required'], 'body');
    svc.SetOptions(['Add'], [optErrorOnMissingParam]);
    Load(srv);
    Check(paths^.O['/OpenApiTest/Add']^.O['post']^.O['requestBody']^.
      B['required'], 'body add');
    Check(not paths^.O['/OpenApiTest/Swap']^.O['post']^.O['requestBody']^.
      B['required'], 'body swap');
    Ask('/OpenApiTest/Add', '', '', HTTP_NOTACCEPTABLE);
    Ask('/OpenApiTest/Add', '{"n1":1,"n22":2}', '', HTTP_NOTACCEPTABLE);
    Ask('/OpenApiTest/Add', '{"n1":1}', '{"result":[1]}');
    svc.SetOptions(['Add'], []);
    Load(srv);
    // simple types
    Ask('/OpenApiTest/Text', '{"u":"a","s":"b"}', '{"result":[]}');
    Ask('/OpenApiTest/Text', '{}', '{"result":[]}');
    {$ifdef ISDELPHI2010_OR_FPC_NEWRTTI}
    Ask('/OpenApiTest/Guid',
      '{"id":"3F2504E0-4F89-11D3-9A0C-0305E82C3301"}',
      '{"result":["3F2504E0-4F89-11D3-9A0C-0305E82C3301"]}');
    Ask('/OpenApiTest/Guid', '{}',
      '{"result":["00000000-0000-0000-0000-000000000000"]}');
    Reject('/OpenApiTest/Guid', '{"result":["3F2504E0"]}');
    Ask('/OpenApiTest/Raw', '{}', '');
    {$endif ISDELPHI2010_OR_FPC_NEWRTTI}
    Ask('/OpenApiTest/Date', '{"d":"2026-12-22T10:20:30"}',
      '{"result":["2026-12-22T10:20:30"]}');
    Ask('/OpenApiTest/Date', '{"d":"2026-12-22"}', '{"result":["2026-12-22"]}');
    Ask('/OpenApiTest/Date', '{"d":null}', '{"result":[null]}');
    Ask('/OpenApiTest/Blob', '{"b":"YWJj"}', '{"result":["YWJj"]}');
    Ask('/OpenApiTest/Blob', '{"b":null}', '{"result":[null]}');
    Reject('/OpenApiTest/Blob', '{"result":[1]}');
    // enumerations and sets are integers, unless some custom text is defined
    Ask('/OpenApiTest/Level', '{"one":0,"some":2,"sub":4,"log":4294967295}',
      '{"result":[7]}');
    Reject('/OpenApiTest/Level', '{"result":[-1]}');
    Ask('/OpenApiTest/Color', '{"one":"dark green","some":["red"]}',
      '{"result":["dark green"]}');
    Reject('/OpenApiTest/Color', '{"result":["blue"]}');
    Reject('/OpenApiTest/Color', '{"result":[1]}');
    CheckEqual(schemas^.O['TOpenApiLevel']^.A['enum']^.ToJson, '[0,1,2]');
    CheckEqual(schemas^.O['TOpenApiLevel']^.A['x-enum-varnames']^.ToJson,
      '["olLow","olMedium","olHigh"]');
    CheckEqual(schemas^.O['TOpenApiLevels']^.U['description'],
      'bits: 0=olLow 1=olMedium 2=olHigh');
    CheckEqual(schemas^.O['TOpenApiSubLevels']^.U['description'],
      'bits: 1=olMedium 2=olHigh');
    CheckEqual(schemas^.O['TSynLogLevels']^.U['format'], 'int64', '32-bit set');
    // variants and custom JSON
    Ask('/OpenApiTest/Nullable', '{"i":1,"f":2.5}', '{"result":[2.5]}');
    Ask('/OpenApiTest/Nullable', '{"i":1,"f":2}', '{"result":[2]}');
    Ask('/OpenApiTest/Nullable', '{"i":null,"f":null}', '{"result":[null]}');
    Reject('/OpenApiTest/Nullable', '{"result":["a"]}');
    Ask('/OpenApiTest/Json', '{"v":{"a":[1,null]},"j":["b",2],"d":{"c":3}}',
      '{"result":[{"a":[1,null]}]}');
    Ask('/OpenApiTest/Price', '{"p":{"Amount":1.5,"Code":"EUR"}}',
      '{"result":["1.50 EUR"]}');
    // nested record, with raw JSON, void date, blob, binary and class instance
    Ask('/OpenApiTest/Orders', '{"o":[{"Id":1,"Lines":[{"Sku":"a","Qty":2}],' +
      '"Level":1,"Extra":[3],"Key":"0102030405060708","Tags":["b","c"]},{}]}', '');
    Ask('/OpenApiTest/Orders', '{"o":[{"Tags":["b"]}]}', '', HTTP_NOTACCEPTABLE);
    Reject('/OpenApiTest/Orders', '{"result":[[{"Id":"1"}]]}');
    Reject('/OpenApiTest/Orders', '{"result":[[{"Lines":[{"Qty":"2"}]}]]}');
    Reject('/OpenApiTest/Orders', '{"result":[[{"Level":3}]]}');
    Reject('/OpenApiTest/Orders', '{"result":[[{"Key":1}]]}');
    // several types with the same name
    Ask('/OpenApiTest/Same', '{"p":{"YearOfBirth":1},"q":{"FullName":"a"}}',
      '{"result":[{"Code":1,"Text":"a","Info":""}]}');
    Reject('/OpenApiTest/Same', '{"result":[{"Code":"1"}]}');
    Check(schemas^.O['Error']^.O['properties']^.Exists('errorCode'), 'error');
    n := 0;
    for i := 0 to schemas^.Count - 1 do
    begin
      // nested records only have a '#1' internal name, so are not components
      Check(schemas^.Names[i][1] in ['A' .. 'Z'], 'component name');
      if _Safe(schemas^.Values[i])^.O['properties']^.Exists('FullName') or
         _Safe(schemas^.Values[i])^.O['properties']^.Exists('YearOfBirth') then
        inc(n);
    end;
    CheckEqual(n, 2, 'same name');
    // class instances
    Ask('/OpenApiTest/Lists', '{"u":["a","b"]}', '{"result":[["a","b"],{}]}');
    Ask('/OpenApiTest/Lists', '{"u":null}', '{"result":[[],{}]}');
    Reject('/OpenApiTest/Lists', '{"result":["a",{}]}');
    Check(schemas^.O['TOpenApiOrder']^.O['properties']^.O['Owner']^.
      B['additionalProperties'], 'class');
    // custom HTTP content or status, and errors
    Ask('/OpenApiTest/Custom', '{"txt":"some text"}', 'some text', HTTP_ACCEPTED);
    Ask('/OpenApiTest/Status', '{"code":200}', '{"result":[200]}');
    Ask('/OpenApiTest/Status', '{"code":201}', '{"result":[201]}', HTTP_CREATED);
    Ask('/OpenApiTest/Fail', '{"msg":"failed"}', '', HTTP_SERVERERROR);
    // the two other output layouts
    svc.ResultAsJsonObject := true;
    Load(srv);
    Ask('/OpenApiTest/Nothing', '', '{"result":{}}');
    Ask('/OpenApiTest/Add', '{"n1":1,"n2":2}', '{"result":{"Result":3}}');
    Reject('/OpenApiTest/Add', '{"result":{}}');
    Reject('/OpenApiTest/Add', '{"result":{"result":3}}');
    Reject('/OpenApiTest/Add', '{"result":[3]}');
    Ask('/OpenApiTest/Swap', '{"a":1,"b":2.5}',
      '{"result":{"a":2,"b":2.75,"sum":4.75}}');
    svc.ResultAsJsonObjectWithoutResult := true;
    Load(srv);
    Ask('/OpenApiTest/Nothing', '', '{}');
    Ask('/OpenApiTest/Add', '{"n1":1,"n2":2}', '{"Result":3}');
    Reject('/OpenApiTest/Add', '{"result":{}}');
    Reject('/OpenApiTest/Add', '{}');
    // "result" is always there if the instance has some "id"
    Ask('/OpenApiThread/Next', '{"n":1}', FormatUtf8(
      '{"result":{"Result":2},"id":%}', [TID(PtrUInt(GetCurrentThreadId))]));
    Reject('/OpenApiThread/Next', '{"Result":2}');
    Reject('/OpenApiThread/Next', '{"result":{"Result":2}}');
    Reject('/OpenApiThread/Next', '{"result":{"Result":2},"id":"1"}');
    // a service returning XML
    svc.ResultAsXMLObject := true;
    Load(srv);
    Check(Output('/OpenApiTest/Add', HTTP_SUCCESS)^.Exists('*/*'), 'xml');
    svc.ResultAsXMLObject := false;
    // description from the source code comments
    fn := FormatString('%%.pas', [WorkDir,
      svc.InterfaceFactory.InterfaceRtti.Info^.InterfaceUnitName^]);
    if Check(not FileExists(fn), 'source') then
    begin
      FileFromString('unit test;'#13#10'interface'#13#10'type'#13#10 +
        '  /// some service'#13#10'  IOpenApiTest = interface(IInvokable)'#13#10 +
        '    /// some method'#13#10'    function Add(n1, n2: integer): integer;' +
        #13#10'implementation'#13#10, fn);
      try
        Load(srv, WorkDir);
      finally
        DeleteFile(fn);
      end;
      CheckEqual(_Safe(_Safe(doc)^.A['tags']^.Values[0])^.U['description'],
        'Some service');
      CheckEqual(paths^.O['/OpenApiTest/Add']^.O['post']^.U['description'],
        'Some method');
    end;
    // mangled URI
    srv.Services.ExpectMangledUri := true;
    Load(srv);
    Ask('/' + svc.InterfaceMangledUri + '/Add', '{"n1":1,"n2":2}', '{"Result":3}');
    srv.Services.ExpectMangledUri := false;
    // only the POST method is described
    svc.SetMethods([mGET]);
    Load(srv);
    CheckEqual(paths^.Count, 1, 'GET');
    svc.SetMethods([mGET, mPOST]);
    // the wrapper/openapi.json endpoint
    AddToServerWrapperMethod(srv, []);
    GetDescription(HTTP_SUCCESS, '/OpenApiTest/Add');
    srv.ServicesRouting := TRestServerRoutingJsonRpc;
    GetDescription(HTTP_SERVERERROR, 'EWrapperContext');
  finally
    srv.Free;
  end;
  // generate a description at build time, with no actual server
  srv := WrapperFakeServer([], 'api', [IOpenApiThread], [], false);
  try
    Load(srv);
    CheckEqual(paths^.Count, 1, 'fake');
    Check(paths^.Exists('/OpenApiThread/Next'), 'fake');
    CheckEqual(_Safe(_Safe(doc)^.A['servers']^.Values[0])^.U['url'], '/api');
    Load(srv, '', 'https://test/api');
    CheckEqual(_Safe(_Safe(doc)^.A['servers']^.Values[0])^.U['url'],
      'https://test/api');
  finally
    srv.Free;
  end;
  // some more services, including sicClientDriven, with authentication
  if CheckFailed(fMain <> nil) or
     CheckFailed(Load(fMain.Server), 'main') then
    exit;
  n := 0;
  for i := 0 to fMain.Server.Services.Count - 1 do
    with fMain.Server.Services.Index(i) do
      if InstanceCreation <> sicClientDriven then
        inc(n, InterfaceFactory.MethodsCount);
  CheckEqual(paths^.Count, n, 'paths');
  Check(not paths^.Exists('/ComplexNumber/Assign'), 'sicClientDriven');
  Check(Responses('/Calculator/Add')^.Exists('403'), 'authentication');
  Ask('/Calculator/Add', '{"n1":1,"n2":2}', '', HTTP_FORBIDDEN, fMain.Server);
  svc := fMain.Server.Services['Calculator'] as TServiceFactoryServerAbstract;
  svc.ByPassAuthentication := true;
  Load(fMain.Server);
  Check(not Responses('/Calculator/Add')^.Exists('403'), 'bypass');
  Ask('/Calculator/Add', '{"n1":1,"n2":2}', '{"result":[3]}', HTTP_SUCCESS,
    fMain.Server);
  svc.ByPassAuthentication := false;
end;

procedure TTestServiceOrientedArchitecture.OnIntercept(
  Sender: TInterfaceMethodExecuteRaw; Step: TInterfaceMethodExecuteEventStep);
begin
  inc(fIntercepted[Step]);
end;

procedure TTestServiceOrientedArchitecture.ServerSide;
var
  Inst: TTestServiceInstances;
  i: integer;
begin
  fMain := NewClient(csServer);
  if fMain <> nil then
  begin
    InstanceGarbageCollection;
    OpenApi;
  end;
  FillCharFast(Inst, SizeOf(Inst), 0); // all Expected..ID=0
  Inst.ClientSide := csServer;
  if CheckFailed(fMain <> nil) or
     CheckFailed(fMain.Server.Services.Count = 7) or
     CheckFailed(fMain.Server.Services.Index(0).Get(Inst.I)) or
     CheckFailed(Assigned(Inst.I)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(ICalculator)).Get(Inst.I)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(IComplexCalculator)).Get(Inst.CC)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(IComplexNumber)).Get(Inst.CN)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(ITestUser)).Get(Inst.CU)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(ITestSession)).Get(Inst.CS)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(ITestGroup)).Get(Inst.CG)) or
     CheckFailed(fMain.Server.Services.Info(
       TypeInfo(ITestPerThread)).Get(Inst.CT)) then
    exit;
  Test(Inst);
  Finalize(Inst);
  Check(Inst.I = nil);
  if CheckFailed(fMain.Server.Services['Calculator'].Get(Inst.I)) or
     CheckFailed(fMain.Server.Services['ComplexCalculator'].Get(Inst.CC)) or
     CheckFailed(fMain.Server.Services['ComplexNumber'].Get(Inst.CN)) or
     CheckFailed(fMain.Server.Services['TestUser'].Get(Inst.CU)) or
     CheckFailed(fMain.Server.Services['TestSession'].Get(Inst.CS)) or
     CheckFailed(fMain.Server.Services['TestGroup'].Get(Inst.CG)) or
     CheckFailed(fMain.Server.Services['TestPerThread'].Get(Inst.CT)) then
    exit;
  Test(Inst);
  Test(Inst);
  // the hooks are called once per request, even if the instance is reused
  (fMain.Server.Services['Calculator'] as TServiceFactoryServer).
    AddInterceptor(OnIntercept);
  for i := 1 to 3 do
    CheckEqual(fMain.URI('root/Calculator.Add?n1=1&n2=2', 'GET'), HTTP_SUCCESS);
  CheckEqual(fIntercepted[smsBefore], 3, 'smsBefore');
  CheckEqual(fIntercepted[smsAfter], 3, 'smsAfter');
  CodeGeneration;
end;

type
  TNestedOrder = packed record
    Id: Int64;
    Lines: array of record
      Sku: RawUtf8;
      Qty: integer;
    end;
    Extra: RawJson;
  end;

  INestedOrder = interface(IInvokable)
    ['{5A65AA5E-09E9-4696-820C-CEABEA1CA686}']
    function Echo(const Order: TNestedOrder): TNestedOrder;
  end;

  TServiceNestedOrder = class(TInterfacedObject, INestedOrder)
  public
    function Echo(const Order: TNestedOrder): TNestedOrder;
  end;

function TServiceNestedOrder.Echo(const Order: TNestedOrder): TNestedOrder;
begin
  result := Order;
end;

procedure TTestServiceOrientedArchitecture.CodeGeneration;
const
  TEMPLATE: RawUtf8 =
    '{{#soa.services}}{{#methods}}{{methodName}}({{#args}}{{dirName}} ' +
    '{{argName}}: {{typeDelphi}}; {{/args}}){{/methods}}{{/soa.services}}' +
    '{{#records}}|{{name}}={{#fields}}{{propName}}: {{typeDelphi}}; ' +
    '{{#nestedRecordArray}}[{{#fields}}{{propName}}: {{typeDelphi}}; ' +
    '{{/fields}}]{{/nestedRecordArray}}{{/fields}}{{/records}}';
var
  server: TRestServerFullMemory;
  rec: RawUtf8;

  procedure CheckArg(const Method: RawUtf8; Arg: PtrInt; const Typ: RawUtf8);
  var
    ctx: variant;
  begin
    ctx := ContextFromMethod(
      TInterfaceFactory.Get(TypeInfo(IComplexCalculator)).FindMethod(Method)^);
    CheckEqual(_Safe(ctx)^.A['args']^._[Arg]^.U['typeWrapper'], Typ, Method);
  end;

begin
  // some records are known from their type name
  CheckArg('TestBlob', 2, 'wCustomAnswer');
  {$ifndef HASNOSTATICRTTI}
  CheckArg('RecordCall', 0, 'wGuid');
  CheckArg('RecordCall', 1, 'wRecord');
  {$endif HASNOSTATICRTTI}
  // the nested array of a record registered from text has no TRttiCustom.Info
  Rtti.RegisterFromText(TypeInfo(TNestedOrder),
    'Id:Int64 Lines:[Sku:RawUtf8 Qty:integer] Extra:RawJson');
  server := TRestServerFullMemory.CreateWithOwnModel([]);
  try
    Check(server.ServiceRegister(TServiceNestedOrder,
      [TypeInfo(INestedOrder)], sicShared) <> nil);
    rec := WrapperFromModel(server, TEMPLATE, 'test', 0);
    CheckEqual(rec, 'Echo(const Order: TNestedOrder; ' +
      'result Result: TNestedOrder; )' +
      '|T2=Sku: RawUtf8; Qty: Integer; ' +
      '|TNestedOrder=Id: Int64; Lines: TLines1; ' +
      '[Sku: RawUtf8; Qty: Integer; ]Extra: RawJson; ');
  finally
    server.Free;
  end;
end;

procedure TTestServiceOrientedArchitecture.Security;

  procedure Test(Expected: TOrmTableBits; const msg: string);

    function Ask(const Method, Params: RawUtf8): RawUtf8;
    var
      resp, data: RawUtf8;
    begin
      data := '{"method":"' + Method + '", "params": [ ' + Params + ' ]}';
      fMain.URI('root/calculator', 'POST', @resp, nil, @data);
      Result := JsonDecode(resp, 'result', nil, true);
    end;

  begin
    Check((Ask('None', '1,2') = ''), msg);
    CheckMatchAny(Ask('Add', '1,2'), ['[3]', '{"Result":3}'],
      true, (1 in Expected), msg);
    CheckMatchAny(Ask('Multiply', '2,3'), ['[6]', '{"Result":6}'],
      true, (2 in Expected), msg);
    CheckMatchAny(Ask('Subtract', '23,20'), ['[3]', '{"Result":3}'],
      true, (3 in Expected), msg);
    CheckMatchAny(Ask('ToText', '777,"abc"'), ['["777"]', '{"Result":"777"}'],
      true, (4 in Expected), msg);
    CheckMatchAny(Ask('ToTextFunc', '777'), ['["777"]', '{"Result":"777"}'],
      true, (5 in Expected), msg);
  end;

var
  S: TServiceFactoryServer;
  GroupID: TID;
  g: TIDDynArray;
begin
  DoHttpBasicCookies;
  fMain.ServicesRouting := TRestServerRoutingJsonRpc.ClientRouting;
  fMain.Server.ServicesRouting := TRestServerRoutingJsonRpc;
  GroupID := fMain.Server.Orm.MainFieldID(TAuthGroup, 'User');
  Check(GroupID <> 0);
  Check(fMain.Server.Orm.MainFieldIDs(TAuthGroup, ['User', 'Admin'], g));
  if Check(length(g) = 2) then
    Check((g[0] = GroupID) or (g[1] = GroupID));
  S := fMain.Server.Services['Calculator'] as TServiceFactoryServer;
  Test([1, 2, 3, 4, 5], 'by default, all methods are allowed');
  S.AllowAll;
  Test([1, 2, 3, 4, 5], 'AllowAll should change nothing');
  S.DenyAll;
  Test([], 'DenyAll will reset all settings');
  S.AllowAll;
  Test([1, 2, 3, 4, 5], 'back to full acccess for everybody');
  S.DenyAllByID([GroupID]);
  Test([], 'our current user shall be denied');
  S.AllowAll;
  Test([1, 2, 3, 4, 5], 'restore allowed for everybody');
  S.DenyAllByID([GroupID + 1]);
  Test([1, 2, 3, 4, 5], 'this group ID won''t affect the current user');
  S.DenyByID(['Add'], [GroupID]);
  Test([2, 3, 4, 5], 'exclude a specific method for the current user');
  S.DenyByID(['totext'], [GroupID]);
  Test([2, 3, 5], 'exclude another method for the current user');
  S.AllowByID(['Add'], [GroupID + 1]);
  Test([2, 3, 5], 'this group ID won''t affect the current user');
  S.AllowByID(['Add'], [GroupID]);
  Test([1, 2, 3, 5], 'allow a specific method for the current user');
  S.AllowAll;
  Test([1, 2, 3, 4, 5], 'restore allowed for the current user');
  Check(not fMain.SetUser('unknown', 'wrongpass'));
  Test([], 'no authentication -> access denied');
  Check(fMain.SetUser('Admin', 'synopse'));
  Test([1, 2, 3, 4, 5], 'authenticated user');
  S.DenyAll;
  Test([], 'DenyAll works even for admins');
  S.AllowAll;
  Test([1, 2, 3, 4, 5], 'restore allowed for everybody');
  S.AllowAllByName(['Supervisor']);
  Test([1, 2, 3, 4, 5], 'this group name won''t affect the current Admin user');
  S.DenyAllByName(['Supervisor']);
  Test([1, 2, 3, 4, 5], 'this group name won''t affect the current Admin user');
  S.DenyAllByName(['Supervisor', 'Admin']);
  Test([], 'Admin group user was explicitly denied access');
  S.AllowAllByName(['Admin']);
  Test([1, 2, 3, 4, 5], 'restore allowed for current Admin user');
  S.AllowAll;
  Check(fMain.SetUser('User', 'synopse'));
  Test([1, 2, 3, 4, 5], 'restore allowed for everybody');
  FreeAndNil(fMain);
end;

procedure TTestServiceOrientedArchitecture.DoHttpBasicCookies;
var
  c: TRestClientDBNamed;
  secure: boolean;

  procedure TestCookies;
  var
    call: TRestUriParams;
    p: PUtf8Char;
    cookie, name, value, wrong, resp: RawUtf8;

    procedure Ask(const header: RawUtf8; status: integer);
    var
      req: TRestUriParams;
    begin
      req.Init('root/Calculator.Add?n1=1&n2=2', 'GET', header, '');
      req.RestAccessRights := @FULL_ACCESS_RIGHTS;
      c.Server.Uri(req);
      CheckEqual(req.OutStatus, status, 'HTTP Basic cookie');
    end;

  begin
    c.SessionClose;
    c.Server.AuthenticationUnregisterAll;
    c.Server.AuthenticationRegister(TRestServerAuthenticationHttpBasic);
    if secure then
      c.Server.Options := c.Server.Options + [rsoCookieSecure]
    else
      c.Server.Options := c.Server.Options - [rsoCookieSecure];
    // simulate a browser: replay exactly the cookie name sent by /auth
    call.Init('root/auth', 'GET', 'Authorization: Basic VXNlcjpzeW5vcHNl', '');
    call.RestAccessRights := @FULL_ACCESS_RIGHTS;
    c.Server.Uri(call);
    if not CheckEqual(call.OutStatus, HTTP_SUCCESS) then
      exit;
    p := FindNameValue(pointer(call.OutHead), 'SET-COOKIE:');
    if not Check(p <> nil) then
      exit;
    p := GotoNextNotSpaceSameLine(p);
    GetNextItem(p, ';', cookie);
    Split(cookie, '=', name, value);
    Check(value <> '');
    if secure then
    begin
      CheckEqual(name, '__Secure-root');
      Check(PosEx('; Secure', call.OutHead) > 0);
      wrong := 'root=' + value;
    end
    else
    begin
      CheckEqual(name, 'root');
      wrong := '__Secure-root=' + value;
    end;
    Ask('Cookie: ' + cookie, HTTP_SUCCESS);
    Ask('', HTTP_FORBIDDEN);
    Ask('Cookie: ' + wrong, HTTP_FORBIDDEN); // no fallback to another name
    // the native client must preserve the same wire name
    if Check(TRestClientAuthenticationHttpBasic.ClientSetUser(c, 'User', 'synopse')) then
      CheckEqual(c.Uri('root/Calculator.Add?n1=1&n2=2', 'GET', @resp), HTTP_SUCCESS);
  end;

begin
  for secure := false to true do
  begin
    c := NewClient(csBasic);
    try
      TestCookies;
    finally
      c.Free;
    end;
  end;
end;

type
  ERestErrorTest = class(ESynException)
  private
    fPrivateInfo: RawUtf8;
  published
    property PrivateInfo: RawUtf8
      read fPrivateInfo write fPrivateInfo;
  end;

  IRestErrorTest = interface(IInvokable)
    ['{97354C2A-BF6D-4D4B-95D8-B78AD6950F88}']
    procedure Fail;
  end;

  TServiceRestError = class(TInterfacedObject, IRestErrorTest)
  public
    procedure Fail;
  end;

function NewRestError: ERestErrorTest;
begin
  result := ERestErrorTest.Create('private detail');
  result.PrivateInfo := 'private property';
end;

procedure TServiceRestError.Fail;
begin
  raise NewRestError;
end;

procedure TTestServiceOrientedArchitecture.RestErrorMethod(
  Ctxt: TRestServerUriContext);
begin
  case Ctxt.InputInt['kind'] of
    0: raise NewRestError;
    1: raise EInterfaceFactory.Create('private detail');
    2:
      try
        raise NewRestError;
      except
        on E: Exception do
          Ctxt.Error(E, 'public %', ['context'], HTTP_BADREQUEST);
      end;
    else
      Ctxt.Error('public error', HTTP_BADREQUEST);
  end;
end;

function TTestServiceOrientedArchitecture.RestErrorOverride(
  Ctxt: TRestServerUriContext; E: Exception): boolean;
begin
  Ctxt.Error('public override', HTTP_BADREQUEST);
  result := false;
end;

procedure TTestServiceOrientedArchitecture.RestErrors;
var
  srv: TRestServerDB;
  opt: integer;
  debug: boolean;

  procedure Ask(const url, meth, body: RawUtf8; status: integer;
    const classname: RawUtf8 = ''; const publicmsg: RawUtf8 = '');
  var
    call: TRestUriParams;
    bak: boolean;
  begin
    call.Init(url, meth, JSON_CONTENT_TYPE_HEADER, body);
    call.RestAccessRights := @FULL_ACCESS_RIGHTS;
    bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      srv.Uri(call);
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
    end;
    CheckEqual(call.OutStatus, status, url);
    if classname <> '' then
    begin
      Check(PosEx(classname, call.OutBody) > 0, 'exception class');
      Check((PosEx('private detail', call.OutBody) > 0) = debug,
        'exception message');
      if classname = 'ERestErrorTest' then
        Check((PosEx('private property', call.OutBody) > 0) = debug,
          'exception property');
      if not debug then
        Check(PosEx('"' + classname + '":{}', call.OutBody) > 0,
          'class-only JSON');
    end;
    if publicmsg <> '' then
      Check(PosEx(publicmsg, call.OutBody) > 0, 'public message');
    if classname = '' then
      Check(PosEx('private detail', call.OutBody) = 0, 'no private detail');
  end;

begin
  srv := TRestServerDB.CreateWithOwnModel([TOrmPeople], false);
  try
    srv.ServiceMethodRegister('resterror', RestErrorMethod, true, [mGET]);
    Check(srv.ServiceRegister(TServiceRestError,
      [TypeInfo(IRestErrorTest)], sicShared) <> nil);
    Check(not (rsoDebugError in srv.Options), 'safe default');
    for opt := 0 to 2 do // also test disabling debugging again
    begin
      debug := opt = 1;
      if debug then
        srv.Options := srv.Options + [rsoDebugError]
      else
        srv.Options := srv.Options - [rsoDebugError];
      srv.ServicesRouting := TRestServerRoutingRest;
      Ask('root/resterror?kind=0', 'GET', '', HTTP_SERVERERROR, 'ERestErrorTest');
      Ask('root/resterror?kind=1', 'GET', '', HTTP_NOTACCEPTABLE, 'EInterfaceFactory');
      Ask('root/resterror?kind=2', 'GET', '', HTTP_BADREQUEST,
        'ERestErrorTest', 'public context');
      Ask('root/resterror?kind=3', 'GET', '', HTTP_BADREQUEST, '', 'public error');
      Ask('root/RestErrorTest.Fail', 'POST', '[]', HTTP_SERVERERROR, 'ERestErrorTest');
      srv.ServicesRouting := TRestServerRoutingJsonRpc;
      Ask('root/RestErrorTest', 'POST', '{"method":"Fail","params":[]}',
        HTTP_SERVERERROR, 'ERestErrorTest');
      srv.OnErrorUri := RestErrorOverride;
      Ask('root/resterror?kind=0', 'GET', '', HTTP_BADREQUEST, '', 'public override');
      srv.OnErrorUri := nil;
    end;
  finally
    srv.Free;
  end;
end;

procedure TTestServiceOrientedArchitecture.ClientSide;
var
  threaded: boolean;

  procedure One(const Event: TNotifyEvent; cs: TClientSide);
  begin
    Run(Event, NewClient(cs), SmallUInt32Utf8[ord(cs)],
      threaded, {notify=}false, {forcedThreaded=}threaded);
  end;

begin
  threaded := {$ifdef OSWINDOWS}not (wsFavorFewThreads in WindowsSpecs){$else}true{$endif};
  // most client test cases would be run in their own thread (if possible)
  {$ifndef OSANDROID} // no "main" thread on Android?
  One(ClientSideRESTThread,           csMainThread); // should be threaded
  {$endif OSANDROID}
  One(ClientSideRESTThread,           csBackground); // (slowest first)
  One(ClientSideRESTAsJsonObject,     csJsonObject);
  One(ClientSideRESTSessionsStats,    csSessions);
  One(ClientSideRESTThread,           csLocked);
  One(ClientSideRESTSign,             csCrc32);
  One(ClientSideRESTSign,             csCrc32c);
  if threaded then // PRISM does not seem to properly handle so much at once
  begin
    One(ClientSideRESTSign,           csXxhash);
    One(ClientSideRESTSign,           csMd5);
    One(ClientSideRESTSign,           csSha1);
    One(ClientSideRESTSign,           csSha256);
    One(ClientSideRESTSign,           csSha512);
    One(ClientSideRESTSign,           csSha3);
    One(ClientSideRESTAuth,           csWeak);
    One(ClientSideRESTAuth,           csBasic);
    One(ClientSideRESTServiceLogToDB, csDblog);
    One(ClientSideJsonRPC,            csJsonrpc);
    One(ClientSideOverHTTP,           csHttp);
    One(ClientSideOverHTTP,           csHttplog);
    One(ClientSideOverHTTP,           csHttpBearer);
    // wait for all multi-threaded background process to finish
    RunWait({notifyThreadCount=}false, {timeoutSec=}120, {callSynchronize=}true);
  end;
  // RTTI override could NOT be parallelized
  ClientSideRESTCustomRecord(NewClient(csCustomRtti));
end;

procedure TTestServiceOrientedArchitecture.ClientSideRESTServiceLogToDB(Sender: TObject);
var
  Log: TRestServerDB;
  c: TRestClientDBNamed absolute Sender;
begin
  DeleteFile(WorkDir + 'servicelog.db');
  Log := TRestServerDB.CreateWithOwnModel([TOrmServiceLog], WorkDir + 'servicelog.db');
  try
    Log.DB.Synchronous := smOff;
    Log.DB.LockingMode := lmExclusive;
    Log.Server.CreateMissingTables;
    (c.Server.ServiceContainer as TServiceContainerServer).SetServiceLog(Log.Orm);
    ClientTest(c, TRestServerRoutingRest, false);
  finally
    (c.Server.ServiceContainer as TServiceContainerServer).SetServiceLog(nil);
    Log.Free;
  end;
  c.Free;
end;

procedure TTestServiceOrientedArchitecture.ClientSideRESTSessionsStats(Sender: TObject);
var
  stats: RawUtf8;
  store: TRestServerDB;
  c: TRestClientDBNamed absolute Sender;
begin
  store := TRestServerDB.CreateWithOwnModel(
    [TOrmMonitorUsage], WorkDir + 'servicestats.db3');
  try
    c.Server.StatLevels := SERVERDEFAULTMONITORLEVELS + [mlSessions];
    store.DB.Synchronous := smOff;
    store.DB.LockingMode := lmExclusive;
    store.Server.CreateMissingTables;
    c.Server.StatUsage := TSynMonitorUsageRest.Create(store.Orm, 1);
    ClientTest(c, TRestServerRoutingRest, false);
    c.CallBackGet('stat', ['withall', true], stats);
    JsonReformatToFile(stats, WorkDir + 'statsSessions.Json');
    c.Server.StatLevels := SERVERDEFAULTMONITORLEVELS;
    c.Server.StatUsage := nil;
  finally
    store.Free;
    c.Free;
  end;
end;

procedure TTestServiceOrientedArchitecture.ClientSideJsonRPC(Sender: TObject);
begin
  ClientTest(Sender as TRestClientDBNamed, TRestServerRoutingJsonRpc, false);
  Sender.Free;
end;

procedure TTestServiceOrientedArchitecture.ClientSideRESTAsJsonObject(Sender: TObject);
begin
  ClientTest(Sender as TRestClientDBNamed, TRestServerRoutingRest, true);
  Sender.Free;
end;

procedure TTestServiceOrientedArchitecture.ClientSideOverHTTP(Sender: TObject);
var
  c: TRestClientDBNamed absolute Sender;
  port: integer;
begin
  port := GetInteger(HTTP_DEFAULTPORT); // parallel execution on several ports
  case c.ClientSide of
    csHttpLog:
      inc(port);
    csHttpBearer:
      inc(port, 2);
  end;
  TestHttp(c, UInt32ToUtf8(port));
  c.Free;
end;

function TTestServiceOrientedArchitecture.TestHttpAuthorizedBearer(
  var Call: TRestUriParams): boolean;
begin
  result := false; // still process the REST request
  if PosEx('findservice=without-bearer', Call.Url) <> 0 then
  begin
    Check(Call.LowLevelBearerToken <> '', 'expected signed bearer');
    include(Call.LowLevelConnectionFlags, llfAuthorized);
    // simulate a verified user name equal to the valid signed bearer
    Call.InHead := ''; // no actual Bearer header
  end;
end;

procedure TTestServiceOrientedArchitecture.TestHttp(
  aClient: TRestClientDBNamed; const port: RawUtf8);
var
  srv: TRestHttpServer;
  clt: TRestHttpClient;
  Inst: TTestServiceInstances;
  Json: RawUtf8;
  i: integer;
  opt: TRestHttpServerOptions;
  URI: TRestServerUriDynArray;
  timer: TPrecisionTimer;
const
  SERVICES: array[0..4] of RawUtf8 = (
    'Calculator',
    'ComplexCalculator',
    'TestUser',
    'TestGroup',
    'TestPerThread');
begin
  timer.Start;
  Check(aClient.Server.ServicesRouting = TRestServerRoutingRest);
  opt := HTTPSERVER_DEFAULT_OPTIONS;
  //opt := opt + [rsoLogVerbose];
  case aClient.ClientSide of
    csHttpLog:
      opt := opt + [rsoEnableLogging, rsoTelemetryCsv, rsoTelemetryJson];
    csHttpBearer:
      aClient.Server.Options := aClient.Server.Options +
        [rsoAuthenticationBearerHeader];
  end;
  srv := TRestHttpServer.Create(port, [aClient.Server], '+',
    useBidirAsync, // HTTP_DEFAULT_MODE,
    8, secNone, '', '', opt);
  try
    Check(srv.HttpServer <> nil);
    if aClient.ClientSide = csHttpLog then
    begin
      Check(srv.HttpServer.Logger <> nil);
      Check(srv.HttpServer.Logger.Settings <> nil);
      srv.HttpServer.Logger.Settings.DefaultRotate := hrtAfter1MB;
    end
    else
      Check(srv.HttpServer.Logger = nil);
    FillCharFast(Inst, SizeOf(Inst), 0); // all Expected..ID=0
    Inst.ClientSide := aClient.ClientSide;
    clt := TRestHttpClient.Create('127.0.0.1', port, aClient.Model);
    try
      clt.ServicePublishOwnInterfaces :=
        aClient.Server.ServicesPublishedInterfaces;
      //clt.OnIdle := TLoginForm.OnIdleProcess; // from mORMotUILogin
      // clt.Compression := [hcSynShaAes]; // 350ms (300ms for [])
      Check(clt.SetUser('User', 'synopse'));
      {
      // no need to register services on the client side - will use SetUser "soa"
      Check(clt.ServiceRegister([TypeInfo(ICalculator)], sicShared));
      Check(clt.ServiceRegister([TypeInfo(IComplexCalculator)], sicSingle));
      Check(clt.ServiceRegister([TypeInfo(ITestSession)], sicPerSession));
      Check(clt.ServiceRegister([TypeInfo(ITestUser)], sicPerUser));
      Check(clt.ServiceRegister([TypeInfo(ITestGroup)], sicPerGroup));
      Check(clt.ServiceRegister([TypeInfo(ITestPerThread)], sicPerThread));
      }
      // retrieve service instances
      if CheckFailed(clt.ServiceContainer.Info(TypeInfo(ICalculator)).
           Get(Inst.I)) or
         CheckFailed(clt.Services.Info(TypeInfo(IComplexCalculator)).
           Get(Inst.CC)) or
         CheckFailed(clt.Services.Info(TypeInfo(IComplexNumber)).
           Get(Inst.CN)) or
         CheckFailed(clt.Services.Info(TypeInfo(ITestUser)).
           Get(Inst.CU)) or
         CheckFailed(clt.Services.Info(TypeInfo(ITestSession)).
           Get(Inst.CS)) or
         CheckFailed(clt.Services.Info(TypeInfo(ITestGroup)).
           Get(Inst.CG)) or
         CheckFailed(clt.Services.Info(TypeInfo(ITestPerThread)).
           Get(Inst.CT)) then
        exit;
      Inst.ExpectedSessionID := clt.SessionID;
      clt.Orm.Retrieve('LogonName=?', [],
        [clt.SessionUser.LogonName], clt.SessionUser);
      Inst.ExpectedUserID := clt.SessionUser.ID;
      Inst.ExpectedGroupID := clt.SessionUser.GroupRights.ID;
      if aClient.ClientSide = csHttpBearer then
      begin
        srv.OnCustomRequest := TestHttpAuthorizedBearer;
        try
          CheckEqual(clt.CallBackGet('stat', ['findservice', 'without-bearer'],
            Json), HTTP_FORBIDDEN);
        finally
          srv.OnCustomRequest := nil;
        end;
      end;
      CheckEqual(
        clt.CallBackGet('stat', ['findservice', 'toto'], Json),
        HTTP_SUCCESS);
      CheckEqual(Json, '[]');
      for i := 0 to High(SERVICES) do
      begin
        CheckEqual(clt.CallBackGet(
          'stat', ['findservice', SERVICES[i]], Json), HTTP_SUCCESS, 'stat');
        Check(Json <> '[]');
        Check(clt.ServiceRetrieveAssociated(SERVICES[i], URI));
        Check(length(URI) = 1);
        Check(URI[0].Port = port);
        Check(URI[0].Root = aClient.Model.Root);
      end;
      Check(clt.ServiceRetrieveAssociated(IComplexNumber, URI));
      Check(length(URI) = 1);
      Check(clt.ServiceRetrieveAssociated(ITestSession, URI));
      Check(length(URI) = 1);
      Test(Inst, 100);
      NotifyProgress([aClient.Name, ' ', timer.Stop]);
    finally
      Finalize(Inst);
      clt.Free;
    end;
  finally
    srv.Free;
  end;
end;

const
  CS_ALGO: array[csCrc32 .. csSha3] of TRestAuthenticationSignedUriAlgo = (
    suaCrc32, suaCrc32c, suaXxHash, suaMd5, suaSha1, suaSha256, suaSha512, suaSha3);

procedure TTestServiceOrientedArchitecture.ClientSideRESTSign(Sender: TObject);
var
  c: TRestClientDBNamed absolute Sender;
begin
  (c.Server.AuthenticationRegister(TRestServerAuthenticationDefault) as
    TRestServerAuthenticationDefault).Algorithm := CS_ALGO[c.ClientSide];
  c.SetUser('User', 'synopse');
  ClientTest(c, TRestServerRoutingRest, false);
  c.Free;
end;

procedure TTestServiceOrientedArchitecture.ClientSideRESTAuth(Sender: TObject);
var
  c: TRestClientDBNamed absolute Sender;
begin
  c.Server.AuthenticationUnregister([
    {$ifdef OSWINDOWS}
    TRestServerAuthenticationSspi,
    {$endif OSWINDOWS}
    TRestServerAuthenticationDefault]);
  case c.ClientSide of
    csWeak:
      begin
        c.Server.AuthenticationRegister(TRestServerAuthenticationNone);
        TRestClientAuthenticationNone.ClientSetUser(c, 'User', '');
      end;
    csBasic:
      begin
        c.Server.AuthenticationRegister(TRestServerAuthenticationHttpBasic);
        TRestClientAuthenticationHttpBasic.ClientSetUser(c, 'User', 'synopse');
      end;
  end;
  ClientTest(c, TRestServerRoutingRest, false);
  c.Free;
end;

procedure TTestServiceOrientedArchitecture.ClientSideRESTCustomRecord(
  Client: TRestClientDBNamed);
begin
  // warning: could NOT be parallelized before RTTI override is global
  TRttiJson.RegisterCustomSerializer(TypeInfo(TEntry),
    TTestServiceOrientedArchitecture.CustomReader,
    TTestServiceOrientedArchitecture.CustomWriter);
  try
    ClientTest(Client, TRestServerRoutingRest, false);
  finally
    TRttiJson.UnRegisterCustomSerializer(TypeInfo(TEntry));
    Client.Free;
  end;
end;

class procedure TTestServiceOrientedArchitecture.CustomReader(
  var Context: TJsonParserContext; Data: pointer);
var
  V: PEntry absolute Data;
  Values: array[0..2] of TValuePUtf8Char;
begin
  // {"ID":1786554763,"Timestamp":323618765,"Json":"D:\\TestSQL3.exe"}
  if Context.ParseObject(['ID', 'Timestamp', 'Json'], @Values) then
  begin
    V.ID := Values[0].ToInt64;
    V.Timestamp512 := Values[1].ToCardinal;
    Values[2].ToUtf8(V.Json);
  end;
end;

class procedure TTestServiceOrientedArchitecture.CustomWriter(
  W: TJsonWriter; Data: pointer; Options: TTextWriterWriteObjectOptions);
var
  V: PEntry absolute Data;
begin
  W.AddJsonEscape([
    'ID',        V.ID,
    'Timestamp', Int64(V.Timestamp512),
    'Json',      V.Json]);
end;

{procedure TTestServiceOrientedArchitecture.Cleanup;
var
  stats: RawUtf8;
begin
  if fClient = nil then
    exit;
  fClient.CallBackGet('stat', [
    'withtables',     true,
    'withsqlite3',    true,
    'withmethods',    true,
    'withinterfaces', true,
    'withsessions',   true], stats);
  FileFromString(JsonReformat(stats), WorkDir + 'stats.Json');
  FreeAndNil(fClient);
end;}

procedure TTestServiceOrientedArchitecture.ClientSideRESTThread(Sender: TObject);
var
  c: TRestClientDBNamed absolute Sender;
  opt: TInterfaceMethodOptions;
begin
  case c.ClientSide of
    csMainThread:
      opt := [optExecInMainThread, optFreeInMainThread];
    csBackground:
      opt := [optExecInPerInterfaceThread, optFreeInPerInterfaceThread];
    csLocked:
      opt := [optExecLockedPerInterface];
  end;
  ClientTest(c, TRestServerRoutingRest, false, true, opt);
  c.Free;
end;

type
  IChild = interface;

  IParent = interface
    procedure SetChild(const Value: IChild);
    function GetChild: IChild;
    function HasChild: boolean;
    property Child: IChild
      read GetChild write SetChild;
  end;

  IChild = interface
    procedure SetParent(const Value: IParent);
    function GetParent: IParent;
    property Parent: IParent
      read GetParent write SetParent;
  end;

  TParent = class(TInterfacedObject, IParent)
  private
    FChild: IChild;
    procedure SetChild(const Value: IChild);
    function GetChild: IChild;
  public
    destructor Destroy; override;
    function HasChild: boolean;
    property Child: IChild
      read GetChild write SetChild;
  end;

  TChild = class(TInterfacedObject, IChild)
  private
    FParent: IParent;
    procedure SetParent(const Value: IParent);
    function GetParent: IParent;
  public
    constructor Create(const AParent: IParent; SetChild: boolean);
    destructor Destroy; override;
    property Parent: IParent
      read GetParent write SetParent;
  end;

  TUseWeakRef = (
    direct,
    weakref
    {$ifndef NOPATCHVMT} , zeroing {$endif} );

var
  ParentDestroyed, ChildDestroyed: boolean;
  UseWeakRef: TUseWeakRef;

procedure TTestServiceOrientedArchitecture.WeakInterfaces;
var
  Parent: IParent;
  Child, Child2: IChild;
  P: TParent;
  C: TChild;

  procedure Init(aWeakRef: TUseWeakRef);
  begin
    ParentDestroyed := false;
    ChildDestroyed := false;
    UseWeakRef := aWeakRef;
    Check(Parent = nil);
    Check(Child = nil);
    P := TParent.Create;
    Parent := P;
    Check(ObjectFromInterface(Parent) = P);
    C := TChild.Create(Parent, true);
    Child := C;
    Check(ObjectFromInterface(Child) = C);
    Parent.Child := Child;
  end;

  procedure WeakTest(aWeakRef: TUseWeakRef);
  var
    Child2: IChild;
  begin
    Init(aWeakRef);
    Check(ParentDestroyed = false);
    Check(ChildDestroyed = false);
    Child2 := Parent.Child;
    Child2 := nil; // otherwise memory leak, but it is OK
    Check(ChildDestroyed = false);
    Child := nil;
    Check(ChildDestroyed = true);
    Check(ParentDestroyed = false);
    Check(Parent.HasChild = (aWeakRef = weakref), 'ZEROed Weak');
    Parent := nil;
  end;

begin
  CheckEqual(SizeOf(TMvcAction), SizeOf(TServiceCustomAnswer));
  Init(direct);
  Parent := nil;
  Check(ParentDestroyed = false);
  Check(ChildDestroyed = false);
  Child := nil;
  Check(ParentDestroyed = false, 'Without weak reference: memory leak');
  Check(ChildDestroyed = false);
  {%H-}P._Release;
  Check(ParentDestroyed = true, 'Manual release');
  Check(ChildDestroyed = true);
  WeakTest(weakref);
  {$ifndef NOPATCHVMT}
  Init(zeroing);
  Check(ParentDestroyed = false);
  Check(ChildDestroyed = false);
  Child2 := Parent.Child;
  Child2 := nil;
  Check(ChildDestroyed = false);
  Parent := nil;
  Check(ParentDestroyed = false);
  Check(ChildDestroyed = false);
  Child := nil;
  Check(ParentDestroyed = true);
  Check(ChildDestroyed = true);
  WeakTest(zeroing);
  Init(zeroing);
  Check(Parent.HasChild);
  Child2 := TChild.Create(Parent, false);
  Check(Parent.HasChild);
  Parent.Child := Child2;
  Check(Parent.HasChild);
  Child2 := nil;
  Check(not Parent.HasChild);
  Check(ChildDestroyed = true);
  ChildDestroyed := false;
  Check(not Parent.HasChild);
  Child := nil;
  Check(ParentDestroyed = false);
  Check(ChildDestroyed = true);
  Check(not Parent.HasChild);
  ChildDestroyed := false;
  Parent := nil;
  Check(ParentDestroyed = true);
  Check(ChildDestroyed = false);
  {$endif NOPATCHVMT}
end;


{ TParent }

destructor TParent.Destroy;
begin
  ParentDestroyed := true;
  if UseWeakRef = weakref then
    SetWeak(@FChild, nil);
  inherited;
end;

function TParent.GetChild: IChild;
begin
  Result := FChild;
end;

function TParent.HasChild: boolean;
begin
  Result := FChild <> nil;
end;

procedure TParent.SetChild(const Value: IChild);
begin
  case UseWeakRef of
    direct:
      FChild := Value;
    weakref:
      SetWeak(@FChild, Value);
    {$ifndef NOPATCHVMT}
    zeroing:
      SetWeakZero(self, @FChild, Value);
    {$endif NOPATCHVMT}
  end;
end;

{ TChild }

constructor TChild.Create(const AParent: IParent; SetChild: boolean);
begin
  FParent := AParent;
  if SetChild then
    FParent.Child := self;
end;

destructor TChild.Destroy;
begin
  ChildDestroyed := true;
  inherited;
end;

function TChild.GetParent: IParent;
begin
  Result := FParent;
end;

procedure TChild.SetParent(const Value: IParent);
begin
  case UseWeakRef of
    direct:
      FParent := Value;
    weakref:
      SetWeak(@FParent, Value);
    {$ifndef NOPATCHVMT}
    zeroing:
      SetWeakZero(self, @FParent, Value);
    {$endif NOPATCHVMT}
  end;
end;

type
  TLoginController = class
  protected
    fUserRepository: IUserRepository;
    fSmsSender: ISmsSender;
  public
    constructor Create(const aUserRepository: IUserRepository;
      const aSmsSender: ISmsSender);
    procedure ForgotMyPassword(const UserName: RawUtf8);
  end;

constructor TLoginController.Create(const aUserRepository: IUserRepository;
  const aSmsSender: ISmsSender);
begin
  fUserRepository := aUserRepository;
  fSmsSender := aSmsSender;
end;

procedure TLoginController.ForgotMyPassword(const UserName: RawUtf8);
var
  U: TUser;
begin
  U := fUserRepository.GetUserByName(UserName);
  Assert(U.Name = UserName, 'internal verification');
  U.Password := UInt32ToUtf8(Random32);
  U.MobilePhoneNumber := UInt32ToUtf8(Random32);
  if fSmsSender.Send('Your new password is ' + U.Password, U.MobilePhoneNumber) then
    fUserRepository.Save(U);
end;

procedure TTestServiceOrientedArchitecture.IntSubtractJson(
  Ctxt: TOnInterfaceStubExecuteParamsJson);
var
  P: PUtf8Char;
begin
  if Ctxt.Sender is TInterfaceMock then
    TInterfaceMock(Ctxt.Sender).TestCase.Check(Ctxt.EventParams = 'toto');
  P := pointer(Ctxt.Params);
  Ctxt.Returns([GetNextItemDouble(P) - GetNextItemDouble(P)]);
  // Ctxt.Result := '['+DoubleToStr(GetNextItemDouble(P)-GetNextItemDouble(P))+']';
end;

procedure TTestServiceOrientedArchitecture.IntSubtractVariant(
  Ctxt: TOnInterfaceStubExecuteParamsVariant);
var
  v: variant;
  expected: double;
  d: PDocVariantData;
  kind: TInterfaceMethodParamsDocVariantKind;
begin
  if Ctxt.Sender is TInterfaceMock then
    TInterfaceMock(Ctxt.Sender).TestCase.Check(Ctxt.EventParams = 'toto');
  {
   real code would rather use one of those lines:
    Ctxt['result'] := Ctxt['n1'] - Ctxt['n2'];
    with Ctxt do Output[0] := Input[0]-Input[1];
  }
  // PR #1040: overwrite a numeric variant
  v := Ctxt['n1'];
  v := Ctxt.InputAsDocVariant(pdvObject);
  Check(_Safe(v)^.Count = 2);
  expected := Ctxt['n1'] - Ctxt['n2'];
  Ctxt['result'] := expected;
  // Check both object representations
  for kind := pdvObject to pdvObjectFixed do
  begin
    v := Ctxt['n1'];
    v := Ctxt.OutputAsDocVariant(kind);
    if Check(_Safe(v, d)) then
    begin
      Check(d^.IsObject);
      Check(d^.Count = 1);
      Check(d^.Exists('result'));
      Check(not d^.Exists('n1'));
      Check(not d^.Exists('n2'));
      CheckSame(d^.D['result'], expected, 1E-9);
    end;
  end;
  // Also cover PR #1040's output-side memory safety
  v := Ctxt['n1'];
  v := Ctxt.OutputAsDocVariant(pdvArray);
  if Check(_Safe(v, d)) then
  begin
    Check(d^.IsArray);
    if Check(d^.Count = 1) then
      CheckSame(d^.Values[0], expected, 1E-9);
  end;
end;

procedure TTestServiceOrientedArchitecture.IntSubtractVariantVoid(
  Ctxt: TOnInterfaceStubExecuteParamsVariant);
var
  v: variant;
begin
  v := Ctxt.InputAsDocVariant(pdvObject);
  CheckEqual(_Safe(v)^.ToJson, '{"n1":10,"n2":20}', 'input');
  v := Ctxt.OutputAsDocVariant(pdvObject);
  CheckEqual(_Safe(v)^.Count, 1, 'output');
  Check(_Safe(v)^.Exists('result'), 'output name');
end;

procedure TTestServiceOrientedArchitecture.LevelVariantFixed(
  Ctxt: TOnInterfaceStubExecuteParamsVariant);

  procedure CheckFixed;
  var
    v: variant;
    input: RawUtf8;
  begin
    input := VariantSaveJson(Ctxt.InputAsDocVariant(pdvArray));
    v := Ctxt.InputAsDocVariant(pdvObjectFixed);
    CheckEqual(_Safe(v)^.Count, 4, 'input');
    CheckEqual(_Safe(v)^.U['one'], 'olMedium');
    v := Ctxt.OutputAsDocVariant(pdvObjectFixed);
    CheckEqual(_Safe(v)^.Count, 1, 'output');
    CheckEqual(_Safe(v)^.U['result'], '["olLow","olHigh"]');
    // the actual values should not have been converted
    CheckEqual(VariantSaveJson(Ctxt.InputAsDocVariant(pdvArray)), input);
    CheckEqual(VariantSaveJson(Ctxt.OutputAsDocVariant(pdvArray)), '[5]');
  end;

begin
  Ctxt['result'] := 5; // [olLow, olHigh]
  CheckFixed;
end;

procedure TTestServiceOrientedArchitecture.IntToTextVariant(
  Ctxt: TOnInterfaceStubExecuteParamsVariant);
var
  v: variant;
  d: PDocVariantData;
  kind: TInterfaceMethodParamsDocVariantKind;
begin
  Ctxt['result'] := 'hello';
  for kind := pdvObject to pdvObjectFixed do
  begin
    v := Ctxt.OutputAsDocVariant(kind);
    if Check(_Safe(v, d)) then
    begin
      Check(d^.IsObject);
      Check(d^.Count = 1);
      Check(d^.Exists('result'));
      Check(not d^.Exists('Value'));
      CheckEqual(d^.U['result'], 'hello');
    end;
  end;
end;

function TServicePriceList.Price(Count: integer; Marker: double): currency;
begin
  // use the scaled integer directly, leaving Marker unrelated to the result
  PInt64(@result)^ := Int64(Count) * 12345;
end;

procedure TTestServiceOrientedArchitecture.MocksAndStubs;
var
  I: ICalculator;
  n: integer;
  UserRepository: IUserRepository;
  SmsSender: ISmsSender;
  U: TUser;
  log, UJson: RawUtf8;
  HashGetUserByNameToto: cardinal;
  Stub: TInterfaceStub;
  Mock: TInterfaceMockSpy;
  Api: IOpenApiTest;

  procedure CurrencyResults;
  const
    // on x64, make sure an unchanged XMM0 can't masquerade as the result
    MARKER: double = 123.5;
  var
    impl, prices: IPriceList;
    stub: TInterfaceStub;
    factory: TInterfaceFactory;
    exec: TInterfaceMethodExecute;
    W: TJsonWriter;
    expected, actual: currency;
    json: RawUtf8;
    n: integer;
  begin
    impl := TServicePriceList.Create;
    stub := TInterfaceStub.Create(TypeInfo(IPriceList), prices);
    for n := -10 to 10 do
    begin
      expected := impl.Price(n, MARKER);
      Check(PInt64(@expected)^ = Int64(n) * 12345, 'currency native ABI');
      stub.Returns('Price', [n, MARKER], [expected]);
    end;
    // consecutive calls also detect leakage of the eight x87 registers
    for n := -10 to 10 do
    begin
      actual := prices.Price(n, MARKER);
      Check(PInt64(@actual)^ = Int64(n) * 12345, 'currency client ABI');
    end;
    // independently check the reverse ABI, i.e. CallMethod/x64callmethod
    factory := TInterfaceFactory.Get(TypeInfo(IPriceList));
    exec := TInterfaceMethodExecute.Create(factory, @factory.Methods[0], []);
    try
      for n := -10 to 10 do
      begin
        W := TJsonWriter.CreateOwnedStream;
        try
          json := FormatUtf8('[%,123.5]', [n]);
          if Check(exec.ExecuteJson([pointer(impl)], pointer(json), W),
              'currency server execute') then
          begin
            json := W.Text;
            Check(json <> '', 'currency server result');
            CheckEqual(StrToCurr64(pointer(json)), Int64(n) * 12345,
              'currency server ABI');
          end;
        finally
          W.Free;
        end;
      end;
    finally
      exec.Free;
    end;
  end;

begin
  Stub := TInterfaceStub.Create(TypeInfo(ICalculator), I).
    SetOptions([imoLogMethodCallsAndResults]);
  Check(I.Add(10, 20) = 0, 'Default result');
  log := Stub.LogAsText;
  Check(log = 'Add(10,20)=[0]');
  I := nil;
  Stub := TInterfaceStub.Create(TypeInfo(ICalculator), I).
    Returns('Add', '30').
    Returns('Multiply', [60]).
    Returns('Multiply', [2, 35], [70]).
    ExpectsCount('Multiply', ioEqualTo, 2).
    ExpectsCount('Subtract', ioGreaterThan, 0).
    ExpectsCount('ToTextFunc', ioLessThan, 2).
    ExpectsTrace('Add', Hash32('Add(10,30)=[30]')).
    ExpectsTrace('Multiply', 'Multiply(10,30)=[60],Multiply(2,35)=[70]').
    ExpectsTrace('Multiply', [10, 30], 'Multiply(10,30)=[60]').
    ExpectsTrace('Add(10,30)=[30],Multiply(10,30)=[60],' +
      'Multiply(2,35)=[70],Subtract(2.3,1.2)=[0],ToTextFunc(2.3)=["default"]').
    Returns('ToTextFunc', ['default']);
  Check(I.Add(10, 30) = 30);
  Check(I.Multiply(10, 30) = 60);
  Check(I.Multiply(2, 35) = 70);
  Check(I.Subtract(2.3, 1.2) = 0, 'Default result');
  Check(I.ToTextFunc(2.3) = 'default');
  CheckEqual(Stub.LogAsText, 'Add(10,30)=[30],Multiply(10,30)=[60],' +
    'Multiply(2,35)=[70],Subtract(2.3,1.2)=[0],ToTextFunc(2.3)=["default"]');
  Check(Stub.LogHash = $34FA7AAF);
  I := nil; // release Stub -> will check all expectations
  TInterfaceMock.Create(TypeInfo(ICalculator), I, self).
    Returns('Add', '30').
    Fails('Add', [1, 2], 'expected failure').
    SetOptions([imoMockFailsWillPassTestCase]). // -> Check(true)
    ExpectsCount('Add', ioEqualTo, 3).
    ExpectsCount('Add', [10, 30], ioNotEqualTo, 1).
    Executes('Subtract', IntSubtractJson, 'toto').
    Returns('Multiply', [60]).
    Returns('Multiply', [2, 35], [70]).
    Returns('ToTextFunc', [2.3], ['two point three']).
    Returns('ToTextFunc', ['default']);
  Check(I.ToTextFunc(2.3) = 'two point three');
  Check(I.ToTextFunc(2.4) = 'default');
  Check(I.Add(10, 30) = 30);
  n := Assertions;
  I.Add(1, 2); // will launch TInterfaceMock.InternalCheck -> Check(true)
  n := Assertions - n; // tricky code due to Check() inlined Assertions modif.
  Check(n = 1, 'test should have passed');
  Check(I.Multiply(10, 30) = 60);
  Check(I.Multiply(2, 35) = 70);
  for n := 1 to 10000 do
    CheckSame(I.Subtract(n * 10.5, n * 0.5), n * 10, 1E-9);
  n := Assertions;
  I := nil; // release TInterfaceMock -> will check all expectations
  n := Assertions - n;
  Check(n = 2, 'Add count<>3');
  TInterfaceStub.Create(IID_ICalculator, I).
    Executes('ToTextFunc', IntToTextVariant);
  Check(I.ToTextFunc(123) = 'hello');
  TInterfaceStub.Create(TypeInfo(ISmsSender), SmsSender).
    Returns('Send', [true]);
  U.Name := 'toto';
  UJson := RecordSaveJson(U, TypeInfo(TUser));
  HashGetUserByNameToto := Hash32('GetUserByName("toto")=[' + UJson + ']');
  Mock := TInterfaceMockSpy.Create(
    TypeInfo(IUserRepository), UserRepository, self);
  Mock.Returns('GetUserByName', '"toto"', UJson).
    ExpectsCount('GetUserByName', ioEqualTo, 1).
    ExpectsCount('GetUserByName', ['toto'], ioEqualTo, 1).
    ExpectsCount('GetUserByName', '"tata"', ioEqualTo, 0).
    ExpectsTrace('GetUserByName', ['toto'], HashGetUserByNameToto).
    ExpectsTrace('GetUserByName', HashGetUserByNameToto).
    ExpectsCount('Save', ioEqualTo, 1);
  with TLoginController.Create(UserRepository, SmsSender) do
  try
    ForgotMyPassword('toto');
  finally
    Free;
  end;
  Mock.Verify('Save');
  Mock.Verify('GetUserByName', ioEqualTo, 1);
  Mock.Verify('GetUserByName', ['toto'], ioEqualTo, 1);
  Mock.Verify('GetUserByName', '"toto"', ioNotEqualTo, 2);
  Mock.Verify('GetUserByName', ['toto'], '[' + UJson + ']');
  UserRepository := nil; // will release TInterfaceMock and check Excepts*()
  SmsSender := nil;
  CurrencyResults;
  TInterfaceStub.Create(IID_ICalculator, I).
    Executes('Subtract', IntSubtractVariantVoid, 'titi');
  check(I.Subtract(10, 20) = 0);
  TInterfaceStub.Create(TypeInfo(IOpenApiTest), Api).
    Executes('Level', LevelVariantFixed);
  Check(Api.Level(olMedium, [olLow], [olHigh], []) = [olLow, olHigh], 'fixed');
  TInterfaceStub.Create(IID_ICalculator, I).
    Returns('Subtract', [10, 20], [3]).
    Executes('Subtract', IntSubtractVariant, 'toto').
    Fails('Add', 'expected exception').
    Raises('Add', [1, 2], ESynLogSilent, 'expected exception');
  for n := 1 to 10000 do
    CheckSame(I.Subtract(n * 10.5, n * 0.5), n * 10, 1E-9);
  Check(I.Subtract(10, 20) = 3, 'Explicit result');
  TSynLog.Family.ExceptionIgnore.Add(EInterfaceFactory);
  try
    I.Add(0, 0);
    Check(false, 'dead code EInterfaceFactory');
  except
    on E: EInterfaceFactory do
      Check(Pos('TInterfaceStub returned error: expected exception',
        E.Message) > 0, E.Message);
  end;
  Check(TSynLog.Family.ExceptionIgnore.Remove(EInterfaceFactory) >= 0);
  try
    I.Add(1, 2);
    Check(false, 'dead code ESynException');
  except
    on E: ESynException do
      Check(E.Message = 'expected exception', E.Message);
  end;
end;

type
  TMvcViewsMustacheHack = class(TMvcViewsMustache); // to call protected Render

  IMvcItems = interface(IMvcApplication)
    ['{7FE795E9-5D73-4564-BADE-6E07610BCFE4}']
    procedure Item(const code: RawUtf8; out title: RawUtf8);
  end;

  TMvcItems = class(TMvcApplication, IMvcItems)
  public
    Rendered: integer;
    procedure Default(var Scope: variant);
    procedure Item(const code: RawUtf8; out title: RawUtf8);
  end;

procedure TMvcItems.Default(var Scope: variant);
begin
end;

procedure TMvcItems.Item(const code: RawUtf8; out title: RawUtf8);
begin
  inc(Rendered); // a page from the cache keeps its original number
  Make([code, Rendered], title);
end;

procedure TTestServiceOrientedArchitecture.MvcViewsCache;
const
  INVALID = 'Cookie: mORMot=deprecated'; // e.g. from another server instance
var
  folder: TFileName;
  app: TMvcItems;
  run: TMvcRunWithViews;
  session: TMvcSessionWithRenderer;
  cookie, cookie2: RawUtf8;
  tix: cardinal;

  procedure SetPolicy(policy: TMvcRendererCachePolicy; seconds: cardinal = 60);
  begin
    run.SetCache('Item', policy, seconds);
    app.Rendered := 0;
  end;

  function Get(const code: RawUtf8; const headers: RawUtf8 = '';
    renderer: TMvcRendererReturningDataClass = nil): RawUtf8;
  var
    r: TMvcRendererReturningData;
    ctxt: variant;
  begin
    if code <> '' then
      ctxt := _ObjFast(['code', code]);
    if renderer = nil then
      renderer := TMvcRendererFromViews;
    r := renderer.Create;
    try
      r.Prepare(run, '', '', tix, @ctxt, pointer(headers),
        app.Factory.FindMethod('Item'));
      r.ExecuteCommand;
      CheckEqual(r.Output.Status, HTTP_SUCCESS);
      result := r.Output.Content;
    finally
      r.Free;
    end;
  end;

begin
  folder := WorkDir + 'mvccache';
  ForceDirectories(folder);
  FileFromString('{{title}}', MakePath([folder, 'Item.html']));
  app := TMvcItems.Create;
  try
    app.SetInterface(TypeInfo(IMvcItems));
    run := TMvcRunWithViews.Create(app, folder, nil, [], [mGET]);
    app.fMainRunner := run; // owned by app
    session := TMvcSessionWithRenderer.Create(app);
    app.CurrentSession := session;
    session.Context.Generate(cookie);
    cookie := 'Cookie: mORMot=' + cookie;
    session.Context.Generate(cookie2);
    cookie2 := 'Cookie: mORMot=' + cookie2;
    tix := 1000;
    // cache only the page with no parameter
    SetPolicy(cacheRootIgnoringSession);
    CheckEqual(Get('A'), 'A1');
    CheckEqual(Get(''), '2', 'not the page of A');
    CheckEqual(Get('A'), 'A3');
    CheckEqual(Get(''), '2', 'cached root');
    // cache only the page of the guests
    SetPolicy(cacheRootIfNoSession);
    CheckEqual(Get('', cookie), '1');
    CheckEqual(Get(''), '2', 'not the page of the session');
    CheckEqual(Get('', cookie), '3');
    CheckEqual(Get(''), '2', 'cached guest');
    // cache one page per session
    SetPolicy(cacheRootWithSession);
    CheckEqual(Get('', cookie), '1');
    CheckEqual(Get('', cookie2), '2');
    CheckEqual(Get('', INVALID), '3', 'guest');
    CheckEqual(Get('', cookie), '1', 'cached session');
    CheckEqual(Get('', cookie2), '2', 'cached session 2');
    CheckEqual(Get(''), '3', 'cached guest');
    // cache only the pages of the valid sessions
    SetPolicy(cacheRootIfSession);
    CheckEqual(Get('', cookie), '1');
    CheckEqual(Get('', INVALID), '2', 'not a session');
    CheckEqual(Get('', cookie2), '1', 'cached for all sessions');
    SetPolicy(cacheWithParametersIfSession);
    CheckEqual(Get('c', cookie), 'c1');
    CheckEqual(Get('c', INVALID), 'c2', 'not a session');
    CheckEqual(Get('c', cookie2), 'c1', 'cached for all sessions');
    // cache one page per parameter value, until it expires
    SetPolicy(cacheWithParametersIgnoringSession);
    CheckEqual(Get('b'), 'b1');
    CheckEqual(Get('B'), 'B2', 'case sensitive');
    CheckEqual(Get('b'), 'b1', 'cached parameter');
    inc(tix, 59);
    CheckEqual(Get('b'), 'b1', 'not expired');
    inc(tix);
    CheckEqual(Get('b'), 'b3', 'expired');
    // flush all kind of pages
    CheckEqual(Get(''), '4');
    app.FlushAnyCache;
    CheckEqual(Get(''), '5', 'flushed root');
    CheckEqual(Get('b'), 'b6', 'flushed parameter');
    // the views and their JSON context do not share the cache
    Check(PosEx('"title"', Get('', '', TMvcRendererJson)) > 0, 'json');
    CheckEqual(Get(''), '5', 'cached view');
    app.FlushAnyCache;
    Check(PosEx('"title"', Get('', '', TMvcRendererJson)) > 0, 'json first');
    CheckEqual(Get(''), '9', 'not the json');
    // default aTimeOutSeconds = 0 means 15 minutes
    SetPolicy(cacheRootIgnoringSession, 0);
    CheckEqual(Get(''), '1');
    inc(tix, 15 * 60 - 1);
    CheckEqual(Get(''), '1', 'default not expired');
    inc(tix);
    CheckEqual(Get(''), '2', 'default expired');
  finally
    app.Free;
    DirectoryDelete(folder);
  end;
end;

procedure TTestServiceOrientedArchitecture.MustacheViewsTranslate(
  var English: string);
begin
  if English = 'Hello' then
    English := 'Bonjour';
end;

procedure TTestServiceOrientedArchitecture.MvcViewsMustache;
var
  folder: TFileName;
  params: TMvcViewsMustacheParameters;
  views: TMvcViewsMustache;
  ndx: integer;
  answer: TServiceCustomAnswer;
begin
  folder := WorkDir + 'mvcviews';
  ForceDirectories(folder);
  FileFromString('{{"Hello}} {{name}}!', MakePath([folder, 'Welcome.html']));
  FillCharFast(params, SizeOf(params), 0);
  params.Folder := folder;
  views := TMvcViewsMustache.Create(TypeInfo(IMvcViewsService), params);
  try
    ndx := views.Factory.FindMethodIndex('Welcome');
    Check(ndx >= 0);
    TMvcViewsMustacheHack(views).Render(ndx, _ObjFast(['name', 'world']), answer);
    CheckEqual(answer.Content, 'Hello world!');
    Check(IdemPChar(pointer(answer.Header), 'CONTENT-TYPE: TEXT/HTML'));
    // wire the translation callback of the {{"text}} tags
    views.OnTranslate := MustacheViewsTranslate;
    answer.Content := '';
    TMvcViewsMustacheHack(views).Render(ndx, _ObjFast(['name', 'world']), answer);
    CheckEqual(answer.Content, 'Bonjour world!');
  finally
    views.Free;
    DirectoryDelete(folder);
  end;
  MvcViewsCache;
end;


end.

