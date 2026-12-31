/// regression tests for ORM process over external SQL DB engines
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.orm.extdb;

interface

{$I ..\src\mormot.defines.inc}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.unicode,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.crypt.core,
  mormot.crypt.secure,
  mormot.core.data,
  mormot.core.variants,
  mormot.core.json,
  mormot.core.log,
  mormot.core.mustache,
  mormot.core.test,
  mormot.db.core,
  mormot.db.sql,
  mormot.db.sql.sqlite3,
  mormot.db.sql.oledb,
  {$ifdef USEIBX}
  mormot.db.sql.ibx,
  {$endif USEIBX}
  mormot.db.nosql.bson,
  mormot.db.raw.odbc,
  mormot.db.raw.sqlite3,
  mormot.db.raw.sqlite3.static,
  mormot.db.raw.postgres,
  mormot.db.raw.duckdb,
  mormot.db.sql.duckdb,
  mormot.db.sql.postgres,
  mormot.db.proxy,
  mormot.orm.base,
  mormot.orm.core,
  mormot.orm.storage,
  mormot.orm.sql,
  mormot.orm.rest,
  mormot.orm.client,
  mormot.orm.server,
  mormot.soa.core,
  mormot.rest.core,
  mormot.rest.client,
  mormot.rest.server,
  mormot.rest.memserver,
  mormot.rest.sqlite3,
  mormot.rest.http.server,
  mormot.rest.http.client,
  {$ifdef FPC}
  mormot.db.rad.ui.sql, // assume we have this unit on FPC
  {$endif FPC}
  test.core.base,
  test.core.data,
  test.orm.sqlite3;

type
  /// a test case which will test most external DB functions of the
  // mormot.orm.sql.pas unit
  // - the external DB will be in fact a SQLite3 instance, expecting a
  // test.db3 file available in the current directory, populated with
  // some TOrmPeople rows
  // - note that SQL statement caching at SQLite3 engine level makes those test
  // 2 times faster: nice proof of performance improvement
  TTestExternalDatabase = class(TSynTestCase)
  protected
    fExternalModel: TOrmModel;
    fPeopleData: TOrmTable;
    {$ifdef USEIBX}
    procedure FailIbxRollback(Sender: TSqlDBConnection;
      Event: TOnSqlDBProcessEvent);
    {$endif USEIBX}
    /// regular Engine*() from another thread during a BATCH of this thread
    procedure BatchFromOtherThread(Sender: TObject);
    /// test an external DuckDB database via direct REST calls
    // - DuckDB is an OLAP engine, very slow for single row INSERT/UPDATE: this
    // is a small test, and the Virtual Table (one row per statement) is not used
    procedure ExternalDuckDB(Sender: TObject);
    /// called by ExternalViaREST/ExternalViaVirtualTable and
    // ExternalViaRESTWithChangeTracking tests method
    procedure Test(StaticVirtualTableDirect, TrackChanges: boolean);
  public
    /// release used instances (e.g. server) and memory
    procedure CleanUp; override;
  published
    /// test SynDB connection remote access via HTTP
    procedure _SynDBRemote;
    /// test TSqlDBConnectionProperties persistent as JSON
    procedure DBPropertiesPersistence;
    /// NewStatementPrepared() when NewStatement itself raises an exception
    procedure NewStatementFailure;
    /// handle doubled SQL quotes when inlining parameters
    procedure SqlInlinedQuotes;
    /// EngineLockedNextID() when 'select max(ID)' fails (e.g. connection lost)
    procedure NextIDSelectMaxFailure;
    /// SharedTransaction() when the actual Commit fails
    procedure SharedTransactionCommitFailure;
    /// NewStatementPrepared() cache after a connection lost without Disconnect
    procedure StatementCacheLostConnection;
    /// never retry a statement on a lost transaction
    procedure StatementLostTransaction;
    /// ReleaseRows should close the SQLite3 cursor of a cached statement
    procedure ReleaseRows;
    /// split an external BATCH DELETE and clear the associated references
    procedure BatchDelete;
    /// initialize needed RESTful client (and server) instances
    // - i.e. a RESTful direct access to an external DB
    procedure ExternalRecords;
    /// check the SQL auto-adaptation features
    procedure AutoAdaptSQL;
    /// check the INSERT prefix/suffix generated from TRestBatchOptions
    procedure BatchInsertOptions;
    /// check the per-db encryption
    // - the testpass.db3-wal file is not encrypted, but the main
    // testpass.db3 file will
    procedure CryptedDatabase;
    /// test external DB implementation via faster REST calls
    // - will mostly call directly the TRestStorageExternal instance,
    // bypassing the Virtual Table mechanism of SQLite3
    procedure ExternalViaREST;
    /// test external DB implementation via slower Virtual Table calls
    // - using the Virtual Table mechanism of SQLite3 is more than 2 times
    // slower than direct REST access
    procedure ExternalViaVirtualTable;
    /// test external DB implementation via faster REST calls and change tracking
    // - a TOrmHistory table will be used to store record history
    procedure ExternalViaRESTWithChangeTracking;
    {$ifdef CPU32}
    {$ifdef OSWINDOWS}
    /// test external DB using the JET engine
    procedure JETDatabase;
    {$endif OSWINDOWS}
    {$endif CPU32}
    {$ifdef OSWINDOWS}
    {$ifdef USEZEOS}
    /// test external Firebird embedded engine via Zeos/ZDBC (if available)
    procedure FirebirdEmbeddedViaZDBCOverHTTP;
    {$endif USEZEOS}
    {$endif OSWINDOWS}
  end;

type
  TOrmPeopleExt = class(TOrm)
  private
    fFirstName: RawUtf8;
    fLastName: RawUtf8;
    fData: RawBlob;
    fYearOfBirth: integer;
    fYearOfDeath: word;
    fValue: TVariantDynArray;
    fLastChange: TModTime;
    fCreatedAt: TCreateTime;
  published
    property FirstName: RawUtf8
      index 40 read fFirstName write fFirstName;
    property LastName: RawUtf8
      index 40 read fLastName write fLastName;
    property Data: RawBlob
      read fData write fData;
    property YearOfBirth: integer
      read fYearOfBirth write fYearOfBirth;
    property YearOfDeath: word
      read fYearOfDeath write fYearOfDeath;
    property Value: TVariantDynArray
      read fValue write fValue;
    property LastChange: TModTime
      read fLastChange;
    property CreatedAt: TCreateTime
      read fCreatedAt write fCreatedAt;
  end;

  TOrmOnlyBlob = class(TOrm)
  private
    fData: RawBlob;
  published
    property Data: RawBlob
      read fData write fData;
  end;

  TOrmTestJoin = class(TOrm)
  private
    fName: RawUtf8;
    fPeople: TOrmPeopleExt;
  published
    property Name: RawUtf8
      index 30 read fName write fName;
    property People: TOrmPeopleExt
      read fPeople write fPeople;
  end;

  TOrmMyHistory = class(TOrmHistory);


implementation


{$ifdef OSWINDOWS}
{$ifdef USEZEOS}

uses
  mormot.db.sql.zeos;

{$endif USEZEOS}
{$endif OSWINDOWS}

type
  TSqlDBConnectionHook = class(TSqlDBConnection);

  // class hooks to access DMBS property for TTestExternalDatabase.AutoAdaptSQL
  TSqlDBConnectionPropertiesHook = class(TSqlDBConnectionProperties);
  TSqlDBPostgresStatementHook = class(TSqlDBPostgresStatement);
  TRestStorageExternalHook = class(TRestStorageExternal);
  {$ifdef FPC}
  TSqlDataSetHook = class(TSqlDataSet); // PSReset is called by a provider
  {$endif FPC}

  // a connection whose NewStatement always fails - as TSqlDBZeosConnection
  // does when its implicit Connect raises (e.g. database server unreachable)
  TSqlDBSQLite3ConnectionNoStatement = class(TSqlDBSQLite3Connection)
  public
    function NewStatement: TSqlDBStatement; override;
  end;

  TSqlDBSQLite3ConnectionPropertiesNoStatement = class(TSqlDBSQLite3ConnectionProperties)
  public
    function NewConnection: TSqlDBConnection; override;
  end;

  // a connection which can be "lost" without any Disconnect, as e.g. when
  // TSqlDBZeosConnection is closed by the driver after "server has gone away",
  // and counting its statements to detect any reuse from the cache
  TSqlDBSQLite3ConnectionLost = class(TSqlDBSQLite3Connection)
  protected
    procedure CacheChanged(Sender: TObject);
  public
    Lost, LoseOnNewStatement: boolean;
    Created, Destroyed, PublishedRefCount, BoundIDs: integer;
    procedure WatchCachePublication;
    function IsConnected: boolean; override;
    function NewStatement: TSqlDBStatement; override;
  end;

  TSqlDBSQLite3StatementCounted = class(TSqlDBSQLite3Statement)
  public
    Num: integer; // 1,2,3... in creation order
    procedure BindArray(Param: integer; ParamType: TSqlDBFieldType;
      const Values: TRawUtf8DynArray; ValuesCount: integer); override;
    destructor Destroy; override;
  end;

  TSqlDBSQLite3ConnectionPropertiesLost = class(TSqlDBSQLite3ConnectionProperties)
  public
    function NewConnection: TSqlDBConnection; override;
  end;

  // a regular EngineUpdate() run from its own thread
  TBatchOtherThreadUpdate = class(TThread)
  protected
    fExt: TRestStorageExternal;
    fNdx: PtrInt;
    procedure Execute; override;
  public
    Updated, Done: boolean;
    constructor Create(aExt: TRestStorageExternal; aNdx: PtrInt);
  end;

constructor TBatchOtherThreadUpdate.Create(aExt: TRestStorageExternal; aNdx: PtrInt);
begin
  fExt := aExt;
  fNdx := aNdx;
  inherited Create({suspended=}false);
end;

procedure TBatchOtherThreadUpdate.Execute;
begin
  Updated := fExt.EngineUpdate(fNdx, 10, '{"FirstName":"after"}');
  Done := true;
end;

function TSqlDBSQLite3ConnectionNoStatement.{%H-}NewStatement: TSqlDBStatement;
begin
  raise ESynLogSilent.Create('NewStatement failed');
end;

function TSqlDBSQLite3ConnectionPropertiesNoStatement.NewConnection: TSqlDBConnection;
begin
  result := TSqlDBSQLite3ConnectionNoStatement.Create(self);
end;

procedure TSqlDBSQLite3ConnectionLost.WatchCachePublication;
begin
  PublishedRefCount := -1;
  fCache.OnChange := CacheChanged;
end;

procedure TSqlDBSQLite3ConnectionLost.CacheChanged(Sender: TObject);
var
  cache: TRawUtf8List;
begin
  cache := TRawUtf8List(Sender);
  if cache.Count <> 0 then
    PublishedRefCount :=
      TSqlDBStatement(cache.Objects[cache.Count - 1]).RefCount;
end;

function TSqlDBSQLite3ConnectionLost.IsConnected: boolean;
begin
  result := not Lost and
            inherited IsConnected;
end;

function TSqlDBSQLite3ConnectionLost.NewStatement: TSqlDBStatement;
begin
  if LoseOnNewStatement then
  begin
    LoseOnNewStatement := false;
    Lost := true;
    raise ESynLogSilent.Create('forced connection loss');
  end;
  Lost := false; // as TSqlDBZeosConnection.NewStatement reconnects
  inc(Created);
  result := TSqlDBSQLite3StatementCounted.Create(self);
  TSqlDBSQLite3StatementCounted(result).Num := Created;
end;

procedure TSqlDBSQLite3StatementCounted.BindArray(Param: integer;
  ParamType: TSqlDBFieldType; const Values: TRawUtf8DynArray; ValuesCount: integer);
var
  i: integer;
begin
  // emulate array binding of a single DELETE parameter on SQLite3
  inherited BindArray(Param, ParamType, Values, ValuesCount);
  inc(TSqlDBSQLite3ConnectionLost(Connection).BoundIDs, ValuesCount);
  for i := 0 to ValuesCount - 1 do
  begin
    if i <> 0 then
    begin
      ExecutePrepared;
      Reset;
    end;
    Bind(Param, GetInt64(pointer(Values[i])));
  end;
end;

destructor TSqlDBSQLite3StatementCounted.Destroy;
begin
  inc(TSqlDBSQLite3ConnectionLost(Connection).Destroyed);
  inherited Destroy;
end;

function TSqlDBSQLite3ConnectionPropertiesLost.NewConnection: TSqlDBConnection;
begin
  result := TSqlDBSQLite3ConnectionLost.Create(self);
end;


{ TTestExternalDatabase }

procedure TTestExternalDatabase.ExternalRecords;
begin
  if CheckFailed(fExternalModel = nil) then
    exit; // should be called once
  fExternalModel := TOrmModel.Create([TOrmPeopleExt, TOrmOnlyBlob, TOrmTestJoin,
    TOrmASource, TOrmADest, TOrmADests, TOrmPeople, TOrmMyHistory]);
end;

procedure TTestExternalDatabase.AutoAdaptSQL;
var
  SqlOrigin, s: RawUtf8;
  Props: TSqlDBConnectionProperties;
  def: TSqlDBDefinition;
  Server: TRestServer;
  Ext: TRestStorageExternalHook;
  Stmt: TSqlDBPostgresStatementHook;
  v: TRawUtf8DynArray;
  i: PtrInt;

  procedure TestOdbcTime;
  var
    stamp: SQL_TIMESTAMP_STRUCT;
    size: SqlLen;

    procedure TestOne(kind: SqlSmallint; ms: boolean; const expected: RawUtf8);
    var
      tmp: TTemp32;
      len: integer;
    begin
      len := stamp.ToIso8601(@tmp, kind, ms);
      FastSetString(s, @tmp, len);
      CheckEqual(s, expected);
    end;

  begin
    stamp.From(EncodeDate(2024, 2, 29) + EncodeTime(9, 15, 30, 678), size);
    TestOne(SQL_TYPE_DATE, false, '"2024-02-29"');
    TestOne(SQL_TYPE_TIME, false, '"T09:15:30"');
    TestOne(SQL_TYPE_TIME, true, '"T09:15:30.678"');
    TestOne(SQL_TYPE_TIMESTAMP, false, '"2024-02-29T09:15:30"');
    TestOne(SQL_TYPE_TIMESTAMP, true, '"2024-02-29T09:15:30.678"');
    stamp.From(EncodeDate(2024, 2, 29), size); // midnight
    TestOne(SQL_TYPE_TIME, false, '"T00:00:00"');
    TestOne(SQL_TYPE_TIMESTAMP, false, '"2024-02-29"');
  end;

  procedure Test(aDbms: TSqlDBDefinition; AdaptShouldWork: boolean;
    const SQLExpected: RawUtf8 = '');
  var
    SQL: RawUtf8;
  begin
    SQL := SqlOrigin;
    TSqlDBConnectionPropertiesHook(Props).fDbms := aDbms;
    Check((Props.Dbms = aDbms) or (aDbms = dUnknown));
    Check(Ext.AdaptSQLForEngineList(SQL) = AdaptShouldWork);
    CheckUtf8(SameTextU(SQL, SQLExpected) or
          not AdaptShouldWork, SQLExpected + #13#10 + SQL);
  end;

  procedure TestByteVariant;
  var
    rows: ISqlDBRows;
    v: variant;
  begin
    v := 123456;
    v := byte(12); // only the first byte of the previous integer is overwritten
    rows := Props.Execute('select ?', [v]);
    Check(rows.Step);
    CheckEqual(rows.ColumnInt(0), 12, 'varByte');
  end;

  procedure Test2(const Orig, Expected: RawUtf8);
  var
    db: TSqlDBDefinition;
  begin
    SqlOrigin := Orig;
    for db := low(db) to high(db) do
      Test(db, true, Expected);
  end;

  procedure TestBytea(const Expected: RawByteString);
  var
    bin: RawByteString;
    n: integer;
  begin
    for n := 1 to 2 do // the same column could be read several times
    begin
      ByteaToBin(pointer(UniqueRawUtf8(s)), length(s), bin);
      Check(bin = Expected, 'bytea');
    end;
  end;

begin
  TestOdbcTime;
  CheckEqual(ReplaceParamsByNames('', s), 0);
  CheckEqual(s, '');
  CheckEqual(ReplaceParamsByNames('toto titi', s), 0);
  CheckEqual(s, 'toto titi');
  CheckEqual(ReplaceParamsByNames('toto titi  ', s), 0);
  CheckEqual(s, 'toto titi');
  CheckEqual(ReplaceParamsByNames('insert (titi);', s), 0);
  CheckEqual(s, 'insert (titi)');
  CheckEqual(ReplaceParamsByNames('insert (titi); ', s), 0);
  CheckEqual(s, 'insert (titi)');
  CheckEqual(ReplaceParamsByNames('insert (titi);', s, false), 0);
  CheckEqual(s, 'insert (titi);');
  CheckEqual(ReplaceParamsByNames('insert (titi); ', s, false), 0);
  CheckEqual(s, 'insert (titi); ');
  CheckEqual(ReplaceParamsByNames('begin titi end;', s), 0);
  CheckEqual(s, 'begin titi end;');
  CheckEqual(ReplaceParamsByNames('begin titi end; ', s), 0);
  CheckEqual(s, 'begin titi end;');
  CheckEqual(ReplaceParamsByNames('begin titi end;', s, false), 0);
  CheckEqual(s, 'begin titi end;');
  CheckEqual(ReplaceParamsByNames('begin titi end; ', s, false), 0);
  CheckEqual(s, 'begin titi end; ');
  CheckEqual(ReplaceParamsByNames('toto=? titi', s), 1);
  CheckEqual(s, 'toto=:AA titi');
  CheckEqual(ReplaceParamsByNames('toto=? titi=?', s), 2);
  CheckEqual(s, 'toto=:AA titi=:AB');
  CheckEqual(ReplaceParamsByNames('toto=? titi=? and a=''''', s), 2);
  CheckEqual(s, 'toto=:AA titi=:AB and a=''''');
  CheckEqual(ReplaceParamsByNames('toto=? titi=? and a=''', s), 0, 'unfinished');
  CheckEqual(s, 'toto=? titi=? and a=''');
  CheckEqual(ReplaceParamsByNames('toto=? titi=? and a=''d?d''', s), 2);
  CheckEqual(s, 'toto=:AA titi=:AB and a=''d?d''');
  CheckEqual(ReplaceParamsByNames('toto=? titi=? and a=''d''''d''?', s), 3);
  CheckEqual(s, 'toto=:AA titi=:AB and a=''d''''d'':AC');
  CheckEqual(ReplaceParamsByNames('toto=? titi=? and a=''d?d''', s), 2);
  CheckEqual(s, 'toto=:AA titi=:AB and a=''d?d''');
  CheckEqual(ReplaceParamsByNames('1?2?3?4?5?6?7?8?9?10?11?12? x', s), 12);
  CheckEqual(s, '1:AA2:AB3:AC4:AD5:AE6:AF7:AG8:AH9:AI10:AJ11:AK12:AL x');
  CheckEqual(ReplaceParamsByNames('(1,2,3,4,5,6,7,8) values (?,?,?,?,?,?,?,?)', s), 8);
  CheckEqual(s, '(1,2,3,4,5,6,7,8) values (:AA,:AB,:AC,:AD,:AE,:AF,:AG,:AH)');
  CheckEqual(ReplaceParamsByNames('select distinct(hd.referenzid) f0 from ha_doku ' +
    'hd inner join #tmp_ids_FAB4C3C346934CB884E2FAB4B5F0E444 t on t.tempid = ' +
    'hd.referenzid where (hd.referenz = ?) and (hd.werteart = ?);', s), 2);
  CheckEqual(s,
   'select distinct(hd.referenzid) f0 from ha_doku hd inner join #tmp_ids_FAB' +
   '4C3C346934CB884E2FAB4B5F0E444 t on t.tempid = hd.referenzid where (hd.ref' +
   'erenz = :AA) and (hd.werteart = :AB)');
  CheckEqual(ReplaceParamsByNumbers('', s), 0);
  CheckEqual(s, '');
  CheckEqual(ReplaceParamsByNumbers('toto titi', s), 0);
  CheckEqual(s, 'toto titi');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi', s), 1);
  CheckEqual(s, 'toto=$1 titi');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=?', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2');
  CheckEqual(ReplaceParamsByNumbers('toto=?;titi=?', s), 0);
  CheckEqual(s, 'toto=?;titi=?');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''''', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2 and a=''''');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''dd''', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2 and a=''dd''');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''dd''eee', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2 and a=''dd''eee');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''dd''e''e''', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2 and a=''dd''e''e''');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''d''d'' end', s), 0);
  CheckEqual(s, 'toto=? titi=? and a=''d''d'' end');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''d''''d'' end', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2 and a=''d''''d'' end');
  CheckEqual(ReplaceParamsByNumbers('toto=? titi=? and a=''d?d''', s), 2);
  CheckEqual(s, 'toto=$1 titi=$2 and a=''d?d''');
  CheckEqual(ReplaceParamsByNumbers('(1,2,3,4,5,6,7,8) values (?,?,?,?,?,?,?,?)', s), 8);
  CheckEqual(s, '(1,2,3,4,5,6,7,8) values ($1,$2,$3,$4,$5,$6,$7,$8)');
  CheckEqual(ReplaceParamsByNumbers('1?2?3?4?5?6?7?8?9?10?11?12? x', s), 12);
  CheckEqual(s, '1$12$23$34$45$56$67$78$89$910$1011$1112$12 x');
  SqlOrigin := RawUtf8OfChar('?', 100);
  CheckEqual(ReplaceParamsByNumbers(SqlOrigin, s), 100);
  CheckEqual(s,
    '$1$2$3$4$5$6$7$8$9$10$11$12$13$14$15$16$17$18$19$20$21$22$23$24$25$26$27$' +
    '28$29$30$31$32$33$34$35$36$37$38$39$40$41$42$43$44$45$46$47$48$49$50$51$5' +
    '2$53$54$55$56$57$58$59$60$61$62$63$64$65$66$67$68$69$70$71$72$73$74$75$76' +
    '$77$78$79$80$81$82$83$84$85$86$87$88$89$90$91$92$93$94$95$96$97$98$99$100');
  CheckHash(s, $284F9F2A);
  CheckEqual(ReplaceParamsByNames(SqlOrigin, s), 100);
  CheckEqual(s,
    ':AA:AB:AC:AD:AE:AF:AG:AH:AI:AJ:AK:AL:AM:AN:AO:AP:AQ:AR:AU:AV:AW:AX:AY:AZ:' +
    'BA:BB:BC:BD:BE:BF:BG:BH:BI:BJ:BK:BL:BM:BN:BO:BP:BQ:BR:BS:BT:BU:BV:BW:BX:B' +
    'Z:CA:CB:CC:CD:CE:CF:CG:CH:CI:CJ:CK:CL:CM:CN:CO:CP:CQ:CR:CS:CT:CU:CV:CW:CX' +
    ':CY:CZ:DA:DB:DC:DD:DE:DF:DG:DH:DI:DJ:DK:DL:DM:DN:DP:DQ:DR:DS:DT:DU:DV:DW:' +
    'DX:DY:DZ');
  Check(PosEx(':CO', s) <> 0);
  Check(PosEx(':AS', s) = 0);
  Check(PosEx(':AT', s) = 0);
  Check(PosEx(':BY', s) = 0);
  Check(PosEx(':DO', s) = 0);
  CheckHash(s, $3A1DB9C2);
  ReplaceParamsByNames(RawUtf8OfChar('?', 300), s);
  Check(PosEx(':CO', s) <> 0);
  Check(PosEx(':AS', s) = 0);
  Check(PosEx(':AT', s) = 0);
  Check(PosEx(':BY', s) = 0);
  Check(PosEx(':DO', s) = 0);
  Check(PosEx(':IE', s) <> 0);
  Check(PosEx(':IF', s) = 0);
  CheckHash(s, $B2377655, 'excludes :IF :OF');
  s := '\x61005c5C'; // default hexadecimal output of PostgreSQL 9.0+
  TestBytea('a'#0'\\');
  s := 'a\000\\\134'; // former escape output
  TestBytea('a'#0'\\');
  s := '\x';
  TestBytea('');
  checkequal(BoundArrayToJsonArray(TRawUtf8DynArrayFrom([])), '');
  checkequal(BoundArrayToJsonArray(TRawUtf8DynArrayFrom(['1'])), '{1}');
  checkequal(BoundArrayToJsonArray(TRawUtf8DynArrayFrom(['''1'''])), '{"1"}');
  checkequal(BoundArrayToJsonArray(TRawUtf8DynArrayFrom(['1', '2', '3'])), '{1,2,3}');
  checkequal(BoundArrayToJsonArray(TRawUtf8DynArrayFrom(['''1''', '2', '''3'''])),
    '{"1",2,"3"}');
  checkequal(BoundArrayToJsonArray(TRawUtf8DynArrayFrom(
    ['''1"1''', '2', '''"3\'''])), '{"1\"1",2,"\"3\\"}');
  Check(not JsonArrayToBoundArray(nil, ftUtf8, ' ', false, v));
  s := '{one}';
  Check(not JsonArrayToBoundArray(UniqueRawUtf8(s), ftUtf8, ' ', false, v));
  s := '[]';
  Check(not JsonArrayToBoundArray(UniqueRawUtf8(s), ftUtf8, ' ', false, v));
  s := '[1]';
  Check(JsonArrayToBoundArray(UniqueRawUtf8(s), ftUtf8, ' ', false, v));
  CheckEqual(RawUtf8ArrayToCsv(v), '''1''');
  s := '[1]';
  Check(JsonArrayToBoundArray(UniqueRawUtf8(s), ftInt64, ' ', false, v));
  CheckEqual(RawUtf8ArrayToCsv(v), '1');
  s := '[1,2,3,null]';
  Check(JsonArrayToBoundArray(UniqueRawUtf8(s), ftInt64, ' ', false, v));
  CheckEqual(RawUtf8ArrayToCsv(v), '1,2,3,null');
  s := '["a","''","c"]';
  Check(JsonArrayToBoundArray(UniqueRawUtf8(s), ftUtf8, ' ', false, v));
  CheckEqual(RawUtf8ArrayToCsv(v), '''a'','''''''',''c''');
  s := '[null,"","null"]';
  Check(JsonArrayToBoundArray(UniqueRawUtf8(s), ftUtf8, ' ', false, v));
  CheckEqual(RawUtf8ArrayToCsv(v), 'null,'''',''null''');
  s := '["2012-05-04T03:02:01",null]';
  Check(JsonArrayToBoundArray(UniqueRawUtf8(s), ftDate, 'T', false, v));
  CheckEqual(RawUtf8ArrayToCsv(v), '''2012-05-04T03:02:01'',null');

  Check(TSqlDBConnectionProperties.IsSQLKeyword(dUnknown, 'SELEct'));
  Check(not TSqlDBConnectionProperties.IsSQLKeyword(dUnknown, 'toto'));
  Check(TSqlDBConnectionProperties.IsSQLKeyword(dOracle, 'SELEct'));
  Check(not TSqlDBConnectionProperties.IsSQLKeyword(dOracle, 'toto'));
  Check(TSqlDBConnectionProperties.IsSQLKeyword(dOracle, ' auDIT '));
  Check(not TSqlDBConnectionProperties.IsSQLKeyword(dMySQL, ' auDIT '));
  Check(TSqlDBConnectionProperties.IsSQLKeyword(dSQLite, 'SELEct'));
  Check(not TSqlDBConnectionProperties.IsSQLKeyword(dSQLite, 'clustER'));
  Check(not TSqlDBConnectionProperties.IsSQLKeyword(dSQLite, 'value'));
  for i := 0 to high(SQLITE_KEYWORDS) do
  begin
    s := SQLITE_KEYWORDS[i];
    CheckUtf8(TSqlDBConnectionProperties.IsSQLKeyword(dSQLite, s), s);
  end;
  for i := 0 to high(SQL_KEYWORDS) do
  begin
    s := SQL_KEYWORDS[i]; // such basic SQL keywords should always be detected
    if not IdemPropNameU(s, 'LIMIT') then // only LIMIT is SQLite3 specific
      for def := low(def) to high(def) do
        CheckUtf8(TSqlDBConnectionProperties.IsSQLKeyword(def, s), s);
  end;

  Server := TRestServerFullMemory.Create(fExternalModel);
  try
    Props := TSqlDBSQLite3ConnectionProperties.Create(
      SQLITE_MEMORY_DATABASE_NAME, '', '', '');
    try
      TestByteVariant;
      OrmMapExternal(fExternalModel, TOrmPeopleExt, Props,
        'SampleRecord').MapField('LastChange', 'Changed');
      Ext := TRestStorageExternalHook.Create(
        TOrmPeopleExt, Server.OrmInstance as TRestOrmServer);
      try
        Test2('select rowid,firstname from PeopleExt where rowid=2',
          'select id,firstname from SampleRecord where id=2');
        Test2('select rowid,firstname from PeopleExt where rowid=?',
          'select id,firstname from SampleRecord where id=?');
        Test2('select rowid,firstname from PeopleExt where rowid>=?',
          'select id,firstname from SampleRecord where id>=?');
        Test2('select rowid,firstname from PeopleExt where rowid<?',
          'select id,firstname from SampleRecord where id<?');
        Test2('select rowid,firstname from PeopleExt where rowid=2 and lastname=:(''toto''):',
          'select id,firstname from SampleRecord where id=2 and lastname=:(''toto''):');
        Test2('select rowid,firstname from PeopleExt where rowid=2 and rowID=:(2): order by rowid',
          'select id,firstname from SampleRecord where id=2 and id=:(2): order by id');
        Test2('select rowid,firstname from PeopleExt where rowid=2 or lastname=:(''toto''):',
          'select id,firstname from SampleRecord where id=2 or lastname=:(''toto''):');
        Test2('select rowid,firstname from PeopleExt where rowid=2 and not lastname like ?',
          'select id,firstname from SampleRecord where id=2 and not lastname like ?');
        Test2('select rowid,firstname from PeopleExt where rowid=2 and not (lastname like ?)',
          'select id,firstname from SampleRecord where id=2 and not (lastname like ?)');
        Test2('select rowid,firstname from PeopleExt where (rowid=2 and lastname="toto") or lastname like ?',
          'select id,firstname from SampleRecord where (id=2 and lastname="toto") or lastname like ?');
        Test2('select rowid,firstname from PeopleExt where (rowid=2 or lastname=:("toto"):) and lastname like ?',
          'select id,firstname from SampleRecord where (id=2 or lastname=:("toto"):) and lastname like ?');
        Test2('select rowid,firstname from PeopleExt where (rowid=2) and (lastname="toto" or lastname like ?)',
          'select id,firstname from SampleRecord where (id=2) and (lastname="toto" or lastname like ?)');
        Test2('select rowid,firstname from PeopleExt where (rowid=2) and (lastname=:("toto"): or (lastname like ?))',
          'select id,firstname from SampleRecord where (id=2) and (lastname=:("toto"): or (lastname like ?))');
        Test2('select rowid,firstname from PeopleExt where rowid=2 order by RowID',
          'select id,firstname from SampleRecord where id=2 order by ID');
        Test2('select rowid,firstname from PeopleExt where rowid=2 order by RowID DeSC',
          'select id,firstname from SampleRecord where id=2 order by ID desc');
        Test2('select rowid,firstname from PeopleExt order by RowID,firstName DeSC',
          'select id,firstname from SampleRecord order by ID,firstname desc');
        Test2('select rowid, firstName from PeopleExt order by RowID, firstName',
          'select id,firstname from SampleRecord order by ID,firstname');
        Test2('select rowid, firstName from PeopleExt  order by RowID, firstName asC',
          'select id,firstname from SampleRecord order by ID,firstname');
        Test2('select rowid,firstname from PeopleExt where firstname like :(''test''): order by lastname',
          'select id,firstname from SampleRecord where firstname like :(''test''): order by lastname');
        Test2('   select    COUNT(*)  from   PeopleExt   ',
          'select count(*) from SampleRecord');
        Test2('select count(*) from PeopleExt where rowid=2',
          'select count(*) from SampleRecord where id=2');
        Test2('select count(*) from PeopleExt where rowid=2 /*tobeignored*/',
          'select count(*) from SampleRecord where id=2');
        Test2('select count(*) from PeopleExt where /*tobeignored*/ rowid=2',
          'select count(*) from SampleRecord where id=2');
        Test2('select Distinct(firstname) , max(lastchange)+100 from PeopleExt where rowid >= :(2):',
          'select Distinct(FirstName),max(Changed)+100 as LastChange from SampleRecord where ID>=:(2):');
        Test2('select Distinct(lastchange) , max(rowid)-100 as newid from PeopleExt where rowid >= :(2):',
          'select Distinct(Changed) as lastchange,max(id)-100 as newid from SampleRecord where ID>=:(2):');
        SqlOrigin := 'select rowid,firstname from PeopleExt where   rowid=2   limit 2';
        Test(dUnknown, false);
        Test(dDefault, false);
        Test(dOracle, true,
          'select id,firstname from SampleRecord where rownum<=2 and id=2');
        Test(dMSSQL, true, 'select top(2) id,firstname from SampleRecord where id=2');
        Test(dJet, true, 'select top 2 id,firstname from SampleRecord where id=2');
        Test(dMySQL, true, 'select id,firstname from SampleRecord where id=2 limit 2');
        Test(dSQLite, true, 'select id,firstname from SampleRecord where id=2 limit 2');
        SqlOrigin :=
          'select rowid,firstname from PeopleExt where rowid=2 order by LastName limit 2';
        Test(dUnknown, false);
        Test(dDefault, false);
        Test(dOracle, true,
          'select id,firstname from SampleRecord where rownum<=2 and id=2 order by LastName');
        Test(dMSSQL, true,
          'select top(2) id,firstname from SampleRecord where id=2 order by LastName');
        Test(dJet, true,
          'select top 2 id,firstname from SampleRecord where id=2 order by LastName');
        Test(dMySQL, true,
          'select id,firstname from SampleRecord where id=2 order by LastName limit 2');
        Test(dSQLite, true,
          'select id,firstname from SampleRecord where id=2 order by LastName limit 2');
        SqlOrigin :=
          'select rowid,firstname from PeopleExt where firstname=:(''test''): limit 2';
        Test(dUnknown, false);
        Test(dDefault, false);
        Test(dOracle, true,
          'select id,firstname from SampleRecord where rownum<=2 and firstname=:(''test''):');
        Test(dMSSQL, true,
          'select top(2) id,firstname from SampleRecord where firstname=:(''test''):');
        Test(dJet, true,
          'select top 2 id,firstname from SampleRecord where firstname=:(''test''):');
        Test(dMySQL, true,
          'select id,firstname from SampleRecord where firstname=:(''test''): limit 2');
        Test(dSQLite, true,
          'select id,firstname from SampleRecord where firstname=:(''test''): limit 2');
        SqlOrigin := 'select id,firstname from PeopleExt limit 2';
        Test(dUnknown, false);
        Test(dDefault, false);
        Test(dOracle, true, 'select id,firstname from SampleRecord where rownum<=2');
        Test(dMSSQL, true, 'select top(2) id,firstname from SampleRecord');
        Test(dJet, true, 'select top 2 id,firstname from SampleRecord');
        Test(dMySQL, true, 'select id,firstname from SampleRecord limit 2');
        Test(dSQLite, true, 'select id,firstname from SampleRecord limit 2');
        SqlOrigin := 'select id,firstname from PeopleExt order by firstname limit 2';
        Test(dUnknown, false);
        Test(dDefault, false);
        Test(dOracle, true,
          'select id,firstname from SampleRecord where rownum<=2 order by firstname');
        Test(dMSSQL, true,
          'select top(2) id,firstname from SampleRecord order by firstname');
        Test(dJet, true,
          'select top 2 id,firstname from SampleRecord order by firstname');
        Test(dMySQL, true,
          'select id,firstname from SampleRecord order by firstname limit 2');
        Test(dSQLite, true,
          'select id,firstname from SampleRecord order by firstname limit 2');
        SqlOrigin := 'SELECT RowID,firstname FROM PeopleExt WHERE :(3001): ' +
          'BETWEEN firstname AND RowID LIMIT 1';
        Test(dSQLite, false);
      finally
        Ext.Free;
      end;
      // PostgreSQL arrays have no \n \t \u.... as JSON - no server needed here
      TSqlDBConnectionPropertiesHook(Props).fBatchSendingAbilities := [cCreate];
      Stmt := TSqlDBPostgresStatementHook.Create(Props.MainConnection);
      try
        s := '["a","b",null]';
        Stmt.BindArrayJson(1, ftUtf8, s, 3);
        CheckEqual(RawUtf8(Stmt.fParams[0].VData), '{"a","b",null}');
        s := '["a\nb","\u0041","C:\\new","\"",null]';
        Stmt.BindArrayJson(1, ftUtf8, s, 5);
        CheckEqual(BoundArrayToJsonArray(Stmt.fParams[0].VArray),
          '{"a'#10'b","A","C:\\new","\"",null}');
      finally
        Stmt.Free;
      end;
    finally
      Props.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TTestExternalDatabase.BatchInsertOptions;
const
  // as the ORM would supply them: the key first, then the assignable columns
  FIELDS: array[0..2] of PUtf8Char = ('id', 'a', 'b');
  // a table whose only column is its own key: nothing left to assign
  KEYONLY: array[0..0] of PUtf8Char = ('mid');
var
  db: TSqlDBDefinition;
  raised: boolean;

  // build the whole INSERT the way EncodeAsSql/EncodeAsSqlPrepared do
  function Encode(const opt: TRestBatchOptions; d: TSqlDBDefinition): RawUtf8;
  var
    W: TTextWriter;
    tmp: TTextWriterStackBuffer;
  begin
    W := TTextWriter.CreateOwnedStream(tmp);
    try
      EncodeInsertPrefix(W, opt, d);
      W.AddShort('t (a,b) values (?,?)');
      EncodeInsertSuffix(W, opt, d);
      W.SetText(result);
    finally
      W.Free;
    end;
  end;

  // same, through the overload that knows the key and the column list
  function EncodeKey(const opt: TRestBatchOptions; d: TSqlDBDefinition;
    const key: RawUtf8; names: PPUtf8CharArray; count: integer): RawUtf8;
  var
    W: TTextWriter;
    tmp: TTextWriterStackBuffer;
  begin
    W := TTextWriter.CreateOwnedStream(tmp);
    try
      EncodeInsertPrefix(W, opt, d);
      W.AddShort('t (id,a,b) values (?,?,?)');
      EncodeInsertSuffix(W, opt, d, key, names, count);
      W.SetText(result);
    finally
      W.Free;
    end;
  end;

  procedure Test(const opt: TRestBatchOptions; d: TSqlDBDefinition;
    const expected: RawUtf8);
  begin
    CheckEqual(Encode(opt, d), expected, DBDEF_TXT[d]);
  end;

  procedure TestKey(d: TSqlDBDefinition; const expected: RawUtf8);
  begin
    CheckEqual(EncodeKey([boUpsert], d, 'id', @FIELDS, 3), expected, DBDEF_TXT[d]);
  end;

  // ensure the encoding refuses to emit anything rather than emit bad SQL
  function Refused(const opt: TRestBatchOptions; d: TSqlDBDefinition;
    const key: RawUtf8; names: PPUtf8CharArray; count: integer): boolean;
  begin
    result := false;
    try
      EncodeKey(opt, d, key, names, count);
    except
      on EJsonObjectDecoder do
        result := true;
    end;
  end;

begin
  TSynLog.Family.ExceptionIgnore.Add(EJsonObjectDecoder); // no log needed
  try
    // no option: a plain INSERT on every engine
    for db := low(db) to high(db) do
      Test([], db, 'insert into t (a,b) values (?,?)');
    // boInsertOrIgnore
    Test([boInsertOrIgnore], dMySQL,   'insert ignore into t (a,b) values (?,?)');
    Test([boInsertOrIgnore], dMariaDB, 'insert ignore into t (a,b) values (?,?)');
    Test([boInsertOrIgnore], dSQLite,  'insert or ignore into t (a,b) values (?,?)');
    // PostgreSQL has no prefix form: it is an ON CONFLICT clause after the VALUES
    Test([boInsertOrIgnore], dPostgreSQL,
      'insert into t (a,b) values (?,?) on conflict do nothing');
    // boInsertOrReplace
    Test([boInsertOrReplace], dMySQL,    'replace into t (a,b) values (?,?)');
    Test([boInsertOrReplace], dSQLite,   'replace into t (a,b) values (?,?)');
    Test([boInsertOrReplace], dFirebird,
      'update or insert into t (a,b) values (?,?)');
    // ... but it has no REPLACE INTO equivalent, so it should say so loudly
    // instead of emitting SQL the server will reject
    raised := false;
    try
      Encode([boInsertOrReplace], dPostgreSQL);
    except
      on EJsonObjectDecoder do
        raised := true;
    end;
    Check(raised, 'boInsertOrReplace should raise on PostgreSQL');
    // the suffix must never leak into an engine which encodes it as a prefix
    for db := low(db) to high(db) do
      if db <> dPostgreSQL then
        CheckUtf8(PosEx('conflict', Encode([boInsertOrIgnore], db)) = 0,
          'no conflict clause on %', [DBDEF_TXT[db]]);
    // boUpsert: MERGE semantics, i.e. only the supplied columns are assigned -
    // the key itself never is, since it is what identifies the conflict
    TestKey(dPostgreSQL, 'insert into t (id,a,b) values (?,?,?) ' +
      'on conflict (id) do update set a=excluded.a,b=excluded.b');
    TestKey(dSQLite,     'insert into t (id,a,b) values (?,?,?) ' +
      'on conflict (id) do update set a=excluded.a,b=excluded.b');
    TestKey(dMySQL,      'insert into t (id,a,b) values (?,?,?) ' +
      'on duplicate key update a=values(a),b=values(b)');
    TestKey(dMariaDB,    'insert into t (id,a,b) values (?,?,?) ' +
      'on duplicate key update a=values(a),b=values(b)');
    // Firebird is the only engine whose upsert is a prefix + a MATCHING clause
    TestKey(dFirebird,   'update or insert into t (id,a,b) values (?,?,?) ' +
      'matching (id)');
    // a non-ID key name is honoured, and excluded from the assignment list
    CheckEqual(EncodeKey([boUpsert], dPostgreSQL, 'a', @FIELDS, 3),
      'insert into t (id,a,b) values (?,?,?) on conflict (a) do update set ' +
      'b=excluded.b', 'custom key');
    // nothing left to assign: an empty SET would be a syntax error
    CheckEqual(EncodeKey([boUpsert], dPostgreSQL, 'mid', @KEYONLY, 1),
      'insert into t (id,a,b) values (?,?,?) on conflict (mid) do nothing',
      'key-only PostgreSQL');
    CheckEqual(EncodeKey([boUpsert], dMySQL, 'mid', @KEYONLY, 1),
      'insert into t (id,a,b) values (?,?,?) on duplicate key update mid=mid',
      'key-only MySQL');
    // without boUpsert the overload must behave like the parameterless one
    CheckEqual(EncodeKey([boInsertOrIgnore], dPostgreSQL, 'id', @FIELDS, 3),
      'insert into t (id,a,b) values (?,?,?) on conflict do nothing',
      'overload falls back');
    // refusals, rather than SQL the server would reject
    Check(Refused([boUpsert], dOracle, 'id', @FIELDS, 3),
      'boUpsert unsupported on Oracle');
    Check(Refused([boUpsert], dPostgreSQL, '', @FIELDS, 3),
      'boUpsert needs a conflict target');
    Check(Refused([boUpsert], dFirebird, '', @FIELDS, 3),
      'MATCHING needs a key too');
    Check(Refused([boUpsert, boInsertOrIgnore], dPostgreSQL, 'id', @FIELDS, 3),
      'boUpsert is exclusive with boInsertOrIgnore');
    Check(Refused([boUpsert, boInsertOrReplace], dMySQL, 'id', @FIELDS, 3),
      'boUpsert is exclusive with boInsertOrReplace');
  finally
    Check(TSynLog.Family.ExceptionIgnore.Remove(EJsonObjectDecoder) >= 0);
  end;
end;

procedure TTestExternalDatabase.CleanUp;
begin
  FreeAndNil(fExternalModel);
  FreeAndNil(fPeopleData);
  inherited;
end;

procedure TTestExternalDatabase.ExternalViaREST;
begin
  Test(true, false);
end;

procedure TTestExternalDatabase.ExternalViaVirtualTable;
begin
  Test(false, false);
end;

procedure TTestExternalDatabase.ExternalViaRESTWithChangeTracking;
begin
  Test(true, true);
end;

procedure TTestExternalDatabase.ExternalDuckDB;
const
  COUNT = 2000;
  BLOB_COUNT = 100;
var
  props: TSqlDBConnectionProperties;
  client: TRestClientDB;
  ext: TOrmPeopleExt;
  blob: TOrmOnlyBlob;
  ids: TIDDynArray;
  i: integer;
begin
  if fExternalModel = nil then
    exit; // avoid GPF if previous methods of TTestExternalDatabase were not run
  props := nil;
  {$ifdef CPU64}
  // the DuckDB library should be within the main executable folder
  if FileExists(Executable.ProgramFilePath + DuckDBLibraryName) then
  begin
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      if DuckDBLibraryAvailable then
        props := TSqlDBDuckDBConnectionProperties.Create(':memory:', '', '', '');
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := false;
    end;
  end;
  {$endif CPU64}
  if props = nil then
  begin
    NotifyProgress(['DuckDB library not available - test skipped']);
    exit;
  end;
  // map the same tables as Test(): TOrmPeopleExt has renamed fields, so its
  // batch uses the multi-values INSERT, whereas TOrmOnlyBlob may use the Appender
  Check(OrmMapExternal(fExternalModel, TOrmPeopleExt, props, 'PeopleExternal').
    MapField('ID', 'Key').
    MapField('YearOfDeath', 'YOD').
    MapAutoKeywordFields <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmOnlyBlob, props, 'OnlyBlobExternal') <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmTestJoin, props, 'TestJoinExternal') <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmASource,  props, 'SourceExternal')   <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmADest,    props, 'DestExternal')     <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmADests,   props, 'DestsExternal')    <> nil);
  DeleteFile('testExternal.db3');
  client := TRestClientDB.Create(
    fExternalModel, nil, 'testExternal.db3', TRestServerDB);
  try
    client.Server.Server.SetStaticVirtualTableDirect(true);
    client.Server.Server.CreateMissingTables;
    ext := TOrmPeopleExt.Create;
    blob := TOrmOnlyBlob.Create;
    try
      // batch insert
      CheckEqual(client.Orm.TableRowCount(TOrmPeopleExt), 0);
      client.Client.BatchStart(TOrmPeopleExt);
      for i := 1 to COUNT do
      begin
        ext.FirstName := FormatUtf8('First%', [i]);
        ext.LastName := FormatUtf8('Last%', [i mod 10]);
        ext.YearOfBirth := 1800 + i mod 100;
        ext.YearOfDeath := 1900 + i mod 100;
        ext.Value := ValuesToVariantDynArray(['text', i]);
        client.Client.BatchAdd(ext, true);
      end;
      CheckEqual(client.Client.BatchSend(ids), HTTP_SUCCESS);
      CheckEqual(length(ids), COUNT);
      CheckEqual(ids[0], 1);
      CheckEqual(ids[COUNT - 1], COUNT);
      CheckEqual(client.Orm.TableRowCount(TOrmPeopleExt), COUNT);
      CheckEqual(client.Orm.TableMaxID(TOrmPeopleExt), COUNT);
      // retrieve
      for i := 1 to COUNT do
        if i mod 97 = 0 then
        begin
          ext.ClearProperties;
          Check(client.Orm.Retrieve(i, ext));
          CheckEqual(ext.FirstName, FormatUtf8('First%', [i]));
          CheckEqual(ext.YearOfBirth, 1800 + i mod 100);
          CheckEqual(VariantDynArrayToJson(ext.Value),
            FormatUtf8('["text",%]', [i]));
        end;
      // query
      ext.FillPrepare(client.Orm, 'LastName=? and YearOfBirth=?', ['Last3', 1803]);
      CheckEqual(ext.FillTable.RowCount, COUNT div 100); // i mod 100 = 3 -> mod 10 = 3
      // update and delete
      Check(client.Orm.Retrieve(10, ext));
      ext.YearOfBirth := 1;
      Check(client.Orm.Update(ext));
      ext.ClearProperties;
      Check(client.Orm.Retrieve(10, ext));
      CheckEqual(ext.YearOfBirth, 1);
      CheckEqual(ext.YearOfDeath, 1910);
      Check(client.Orm.Delete(TOrmPeopleExt, 10));
      Check(not client.Orm.Retrieve(10, ext));
      CheckEqual(client.Orm.TableRowCount(TOrmPeopleExt), COUNT - 1);
      // BLOB batch
      client.Client.ForceBlobTransfertTable[TOrmOnlyBlob] := true;
      client.Client.BatchStart(TOrmOnlyBlob);
      for i := 1 to BLOB_COUNT do
      begin
        blob.Data := Int32ToUtf8(i);
        client.Client.BatchAdd(blob, true, false, ALL_FIELDS); // include the BLOB
      end;
      CheckEqual(client.Client.BatchSend(ids), HTTP_SUCCESS);
      CheckEqual(length(ids), BLOB_COUNT);
      for i := 1 to BLOB_COUNT do
        if i mod 7 = 0 then
        begin
          blob.ClearProperties;
          Check(client.Orm.Retrieve(i, blob));
          CheckEqual(GetInteger(pointer(blob.Data)), i);
        end;
    finally
      blob.Free;
      ext.Free;
    end;
  finally
    client.Free;
    props.Free;
  end;
end;

{$ifdef OSWINDOWS}
{$ifdef USEZEOS}

const
  // if this library file is available and USEZEOS conditional is set, will run
  //   TTestExternalDatabase.FirebirdEmbeddedViaODBC
  // !! download driver from http://www.firebirdsql.org/en/odbc-driver
  FIREBIRDEMBEDDEDDLL =
    'd:\Dev\Lib\SQLite3\Samples\15 - External DB performance\Firebird' +
    {$ifdef CPU64} '64' + {$endif=} '\fbembed.dll';

procedure TTestExternalDatabase.FirebirdEmbeddedViaZDBCOverHTTP;
var
  R: TOrmPeople;
  Model: TOrmModel;
  Props: TSqlDBConnectionProperties;
  Server: TRestServerDB;
  Http: TRestHttpServer;
  Client: TRestClientURI;
  i, n: integer;
  ids: array[0..3] of TID;
  res: TIDDynArray;
  bak: boolean;

  procedure TestReconnect;
  const
    SQL = 'select 1 from rdb$database';
  var
    conn: TSqlDBZeosConnection;
    st: ISqlDBStatement;
    direct: boolean;
  begin
    conn := Props.ThreadSafeConnection as TSqlDBZeosConnection;
    conn.ClearStatementCache;
    for direct := false to true do
    begin
      st := conn.NewStatementPrepared(SQL, true, true);
      Check(scOnClient in st.Instance.Cache, 'Zeos cached');
      conn.Database.Close; // driver closes without mORMot Disconnect
      Check(not conn.Connected, 'Zeos driver closed');
      if direct then
        conn.Connect
      else
        with conn.NewStatement do
          Free;
      Check(conn.Connected, 'Zeos reconnected');
      Check(not (scOnClient in st.Instance.Cache), 'Zeos stale cache cleared');
      st := nil; // old statement may no longer be executable
      st := conn.NewStatementPrepared(SQL, true, true);
      st.ExecutePrepared;
      Check(st.Step, 'Zeos fresh statement');
      CheckEqual(st.ColumnInt(0), 1, 'Zeos fresh value');
      st := nil;
    end;
  end;

begin
  if not FileExists(FIREBIRDEMBEDDEDDLL) then
    exit;
  Model := TOrmModel.Create([TOrmPeople]);
  try
    R := TOrmPeople.Create;
    try
      DeleteFile('test.fdb'); // will be re-created at first connection
      Props := TSqlDBZeosConnectionProperties.Create(
        TSqlDBZeosConnectionProperties.URI(
          dFirebird, '', FIREBIRDEMBEDDEDDLL, False), 'test.fdb', '', '');
      try
        OrmMapExternal(Model, TOrmPeople, Props, 'peopleext').
          MapFields(['ID', 'key',
                     'YearOfBirth', 'yob']);
        Server := TRestServerDB.Create(Model, SQLITE_MEMORY_DATABASE_NAME);
        try
          Server.CreateMissingTables;
          bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
          TSynLog.Family.ExceptionIgnoreCurrentThread := true;
          try
            Http := TRestHttpServer.Create(HTTP_DEFAULTPORT, Server);
          finally
            TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
          end;
          Client := TRestHttpClient.Create('localhost', HTTP_DEFAULTPORT,
            TOrmModel.Create(Model));
          Client.Model.Owner := Client;
          try
            R.FillPrepare(fPeopleData);
            if Check(R.FillContext <> nil) then
            begin
              Client.BatchStart(TOrmPeople);
              n := 0;
              while R.FillOne do
              begin
                R.YearOfBirth := n;
                Client.BatchAdd(R, true);
                inc(n);
              end;
              Check(Client.BatchSend(res) = HTTP_SUCCESS);
              Check(length(res) = n);
              for i := 1 to 100 do
              begin
                R.ClearProperties;
                Check(Client.Retrieve(res[Random32(n)], R));
                Check(R.ID <> 0);
                Check(res[R.YearOfBirth] = R.ID);
              end;
            end;
            for i := 0 to high(ids) do
            begin
              R.YearOfBirth := i;
              ids[i] := Client.Add(R, true);
            end;
            for i := 0 to high(ids) do
            begin
              Check(Client.Retrieve(ids[i], R));
              Check(R.YearOfBirth = i);
            end;
            for i := 0 to high(ids) do
            begin
              Client.BatchStart(TOrmPeople, {autotrans=}0);
              Client.BatchDelete(ids[i]);
              Check(Client.BatchSend(res) = HTTP_SUCCESS);
              Check(length(res) = 1);
              Check(res[0] = HTTP_SUCCESS);
            end;
            for i := 0 to high(ids) do
              Check(not Client.Retrieve(ids[i], R));
            R.ClearProperties;
            for i := 0 to high(ids) do
            begin
              R.IDValue := ids[i];
              Check(Client.Update(R), 'test locking');
            end;
            for i := 0 to high(ids) do
            begin
              R.YearOfBirth := i;
              ids[i] := Client.Add(R, true);
            end;
            for i := 0 to high(ids) do
            begin
              Check(Client.Retrieve(ids[i], R));
              Check(R.YearOfBirth = i);
            end;
          finally
            Client.Free;
            Http.Free;
          end;
          TestReconnect; // no more concurrent HTTP requests
        finally
          Server.Free;
        end;
      finally
        Props.Free;
      end;
    finally
      R.Free;
    end;
  finally
    Model.Free;
  end;
end;

{$endif USEZEOS}
{$endif OSWINDOWS}

{$ifdef CPU32}
{$ifdef OSWINDOWS}

procedure TTestExternalDatabase.JETDatabase;
var
  R: TOrmPeople;
  Model: TOrmModel;
  Props: TSqlDBConnectionProperties;
  Client: TRestClientDB;
  i, n, ID, LastID: integer;
begin
  if wsWine in WindowsSpecs then
    exit; // JET is not available/stable enough with Wine - nor useful
  Model := TOrmModel.Create([TOrmPeople]);
  try
    R := TOrmPeople.Create;
    R.FillPrepare(fPeopleData);
    if Check(R.FillContext <> nil) then
    try
      DeleteFile('test.mdb');
      Props := TSqlDBOleDBJetConnectionProperties.Create('test.mdb', '', '', '');
      try
        OrmMapExternal(Model, TOrmPeople, Props, '');
        Client := TRestClientDB.Create(
          Model, nil, SQLITE_MEMORY_DATABASE_NAME, TRestServerDB);
        try
          Client.Server.Server.CreateMissingTables;
          Client.Orm.TransactionBegin(TOrmPeople);
          n := 0;
          while R.FillOne do
          begin
            inc(n);
            CheckEqual(Client.Orm.Add(R, true, true),
                       R.FillContext.Table.GetID(n));
            if n > 999 then
              break; // Jet is very slow e.g. within the Delphi IDE
          end;
          Client.Orm.Commit;
          R.FirstName := '';
          R.LastName := '';
          R.YearOfBirth := 100;
          R.YearOfDeath := 0;
          R.Data := '';
          LastID := Client.Orm.Add(R, true);
          for i := 1 to n do
          begin
            R.ClearProperties;
            ID := R.FillContext.Table.GetID(n);
            Check(Client.Orm.Retrieve(ID, R));
            Check(R.IDValue = ID);
            Check(R.ID = ID);
            Check(R.FirstName <> '');
            Check(R.YearOfBirth >= 1400);
            Check(R.YearOfDeath >= 1468);
          end;
          Check(Client.Orm.Retrieve(LastID, R));
          Check(R.FirstName = '');
          Check(R.LastName = '');
          Check(R.YearOfBirth = 100);
          Check(R.YearOfDeath = 0);
          Check(R.Data = '');
        finally
          Client.Free;
        end;
      finally
        Props.Free;
      end;
    finally
      R.Free;
    end;
  finally
    Model.Free;
  end;
end;

{$endif OSWINDOWS}
{$endif CPU32}

procedure TTestExternalDatabase._SynDBRemote;
var
  Props: TSqlDBConnectionProperties;

  {$ifdef FPC}
  procedure DoDataSet(proxy: TSqlDBConnectionProperties);
  var
    ds: TSqlDataSet;
    long: string;

    procedure Reopen(const sql, expected: string; size: integer);
    begin
      ds.Close;
      ds.CommandText := sql;
      ds.Open;
      Check(ds.Fields[0].AsString = expected);
      CheckEqual(ds.Fields[0].Size, size);
    end;

  begin
    ds := TSqlDataSet.Create(nil);
    try
      ds.Connection := proxy;
      // the size of a text is computed from the rows, and never reduced
      Reopen('select ''Ada'' as Name', 'Ada', 3);
      Reopen('select ''Evariste'' as Name', 'Evariste', 8);
      Reopen('select ''Ada'' as Name', 'Ada', 8);
      Reopen('select FirstName as Name from People where ID<0', '', 8);
      Reopen('select 7 as Name', '7', 0);
      long := StringOfChar('a', 70000);
      Reopen('select ''' + long + ''' as Name', long, length(long));
      // a custom size is not modified
      ds.Close;
      ds.FieldDefs.Items[0].Size := 5;
      Reopen('select ''Ada'' as Name', 'Ada', 5);
      Reopen('select ''Evariste'' as Name', 'Evari', 5);
      Reopen('select ''Paris'' as City', 'Paris', 5);
      ds.Close;
      ds.FieldDefs.Clear;
      with ds.FieldDefs.AddFieldDef do
      begin
        Name := 'City';
        Size := 5; // the size which was computed just above
      end;
      Reopen('select ''Lisbon'' as City', 'Lisbo', 5);
      // a memo field remains a memo
      Reopen('select FirstName as Name from People where ID<0', '', 0);
      Reopen('select ''Ada'' as Name', 'Ada', 0);
      // the size of a number is not a custom size
      Reopen('select 7 as City', '7', 0);
      Reopen('select ''Paris'' as City', 'Paris', 5);
      // IgnoreColumnDataSize=true forces a memo
      Reopen('select ''Ada'' as Name', 'Ada', 3);
      ds.Close;
      ds.CommandText := '';
      ds.From(proxy.Execute('select ''Evariste'' as Name', []).Instance,
        {maxrows=}0, {ignorecolumndatasize=}true);
      ds.Open;
      Check(ds.Fields[0].AsString = 'Evariste');
      CheckEqual(ds.Fields[0].Size, 0);
      Reopen('select ''Ada'' as Name', 'Ada', 0);
      // TClientDataSet.Refresh expects the previous sizes
      Reopen('select ''Paris'' as City', 'Paris', 5);
      TSqlDataSetHook(ds).PSReset;
      Reopen('select ''Lisbon'' as City', 'Lisbo', 5);
      Reopen('select 7 as City', '7', 5);
      ds.KeepFieldDefs := false;
      Reopen('select ''Lisbon'' as City', 'Lisbon', 6);
    finally
      ds.Free;
    end;
  end;
  {$endif FPC}

  procedure DoTest(proxy: TSqlDBConnectionProperties; msg: PUtf8Char);

    procedure DoTests;
    var
      res: ISqlDBRows;
      id, lastid, i, n, n1: integer;
      IDs: TIntegerDynArray;
      names: TRawUtf8DynArray;
      ndx: TSqlDBIndexDefineDynArray;
      Row, RowDoc, all: variant;
      r, v: PDocVariantData;
      fields, expected: TSqlDBColumnDefineDynArray;
      f, e: ^TSqlDBColumnDefine;
      json: RawUtf8;
      csv: TRawByteStringStream;
      tab: boolean;
      stmt: ISqlDBStatement;

      procedure DoInsert;
      var
        i: integer;
      begin
        for i := 0 to high(IDs) do
          Check(proxy.ExecuteNoResult(
            'INSERT INTO People (ID,FirstName,LastName,YearOfBirth,YearOfDeath) ' +
            'VALUES (?,?,?,?,?)', [IDs[i], Make(['FirstName New ', i]),
            'New Last', i + 1400, 1519]) = 1);
      end;

      procedure CheckBinary(const expected: double);
      var
        bin: TRawByteStringStream;
        rows: TSqlDBProxyStatementRandomAccess;
      begin
        bin := TRawByteStringStream.Create;
        try
          proxy.Execute('select 7 as Price union all select ?', [19.95]).
            FetchAllToBinary(bin);
          rows := TSqlDBProxyStatementRandomAccess.Create(
            pointer(bin.DataString), length(bin.DataString));
          try
            Check(rows.GotoRow(1));
            CheckSame(rows.ColumnDouble(0), expected);
          finally
            rows.Free;
          end;
        finally
          bin.Free;
        end;
      end;

      procedure DoExpressions;
      const
        SQL = 'select 7 as Price,null as Total,1.25 as Note,''a'' as Name,' +
          'null as Void union all select 19.95,12.5,''-'',''bcd'',null ' +
          'union all select 1,2,3,''ef'',null';
      var
        res: ISqlDBRows;
        {$ifdef FPC}
        ds: TBinaryDataSet;
        query: TSqlDataSet;
        max: integer;

        procedure Reopen(keep: boolean; const sql, field, value: string);
        begin
          query.Close;
          query.KeepFieldDefs := keep; // true for TClientDataSet.Refresh
          query.CommandText := sql;
          query.Open;
          Check(query.FieldByName('Note').ClassNameIs(field));
          Check(query.FieldByName('Note').AsString = value);
        end;
        {$endif FPC}

      begin
        // by default, all values of an expression have the type of the first row
        CheckBinary(19);
        // the option of the server does not change the content sent to a client
        Props.PreserveRowColumnTypes := true;
        if proxy <> Props then
          CheckBinary(19);
        Props.PreserveRowColumnTypes := false;
        // PreserveRowColumnTypes=true keeps the type of each value
        proxy.PreserveRowColumnTypes := true;
        CheckBinary(19.95);
        res := proxy.Execute(SQL, []);
        CheckEqual(TrimU(res.FetchAllAsJson({expand=}true)),
          '[{"Price":7,"Total":null,"Note":1.25,"Name":"a","Void":null},' +
          '{"Price":19.95,"Total":12.5,"Note":"-","Name":"bcd","Void":null},' +
          '{"Price":1,"Total":2,"Note":3,"Name":"ef","Void":null}]');
        // same for the columns after an expression
        proxy.ThreadSafeConnection.StartTransaction;
        proxy.ExecuteNoResult(
          'create table Rate (Value decimal(12,6),Day date)', []);
        proxy.ExecuteNoResult(
          'insert into Rate values (1,null),(1.234567,null)', []);
        res := proxy.Execute('select ''a'' as Name,Value from Rate', []);
        Check(res.Step and
              res.Step);
        CheckSame(res.ColumnDouble(1), 1.234567);
        res := nil;
        {$ifdef FPC}
        for max := 2 to 3 do
        begin
          res := proxy.Execute(SQL, []);
          Check(res.Step); // the first row is also part of the dataset
          ds := ToDataSet(nil, res, max);
          try
            CheckEqual(ds.RecordCount, max);
            CheckSame(ds.Fields[0].AsFloat, 7);
            Check(ds.Fields[1].IsNull);
            Check(ds.Fields[2].AsString = '1.25');
            CheckEqual(ds.Fields[3].Size, 3);
            Check(ds.Fields[4].IsNull);
            ds.Next;
            CheckSame(ds.Fields[0].AsFloat, 19.95);
            CheckSame(ds.Fields[1].AsFloat, 12.5);
            Check(ds.Fields[2].AsString = '-');
            ds.Fields[0].Index := 1; // e.g. from a column moved in a TDBGrid
            CheckEqual(ds.FieldByName('Price').Index, 1);
            CheckEqual(ds.FieldByName('Price').FieldNo, 1);
            CheckSame(ds.Fields[0].AsFloat, 12.5);
            CheckSame(ds.Fields[1].AsFloat, 19.95);
          finally
            ds.Free;
          end;
        end;
        // the type of a column depends on the current rows
        query := TSqlDataSet.Create(nil);
        try
          query.Connection := proxy;
          Reopen(false, SQL, 'TWideStringField', '1.25');
          Reopen(true, 'select 8 as Note', 'TWideStringField', '8');
          Reopen(false, 'select 8 as Note', 'TLargeintField', '8');
          Reopen(true, 'select null as Note', 'TLargeintField', '');
          Reopen(true, 'select 2.0 as Note', 'TFloatField', '2');
          Reopen(true, 'select 8 as Note', 'TFloatField', '8');
          Reopen(false, 'select x''61'' as Note', 'TBlobField', 'a');
          Reopen(true, 'select null as Note', 'TBlobField', '');
          // there may be no row
          Reopen(false, 'select ''a'' as Name,Value as Note from Rate ' +
            'where Value=1', 'TLargeintField', '1');
          Reopen(true, 'select ''a'' as Name,Value as Note from Rate ' +
            'where Value=0', 'TLargeintField', '');
          Reopen(false, 'select Day as Note from Rate', 'TDateTimeField', '');
          Reopen(true, 'select Day as Note from Rate where Value=0',
            'TDateTimeField', '');
        finally
          query.Free;
        end;
        {$endif FPC}
        proxy.ThreadSafeConnection.Rollback;
        proxy.PreserveRowColumnTypes := false;
        CheckBinary(19); // the cached statements do not keep this option
      end;

      function DoCount: integer;
      var
        res: ISqlDBRows;
      begin
        res := proxy.Execute(
          'select count(*) from People where YearOfDeath=?', [1519]);
        {%H-}Check(res.Step);
        result := res.ColumnInt(0);
        res.ReleaseRows;
      end;

    const
      SQL_ESCAPED_NAME = 'select 12 as "24"" screen"';
    var
      log: ISynLog;
    begin
      TSynLogTestLog.EnterLocal(log, proxy, msg);
      if proxy <> Props then
        Check(proxy.UserID = 'user');
      // metadata should be transmitted as retrieved on the server side
      proxy.GetFields('CustomProps', fields);
      Props.GetFields('CustomProps', expected);
      f := pointer(fields);
      e := pointer(expected);
      if CheckEqual(length(fields), length(expected), 'GetFields') then
        for i := 1 to length(fields) do
        begin
          CheckEqual(f^.ColumnName, e^.ColumnName);
          CheckEqual(f^.ColumnTypeNative, e^.ColumnTypeNative);
          CheckEqual(f^.ColumnLength, e^.ColumnLength);
          CheckEqual(f^.ColumnPrecision, e^.ColumnPrecision);
          CheckEqual(f^.ColumnScale, e^.ColumnScale);
          Check(f^.ColumnType = e^.ColumnType);
          Check(f^.ColumnIndexed = e^.ColumnIndexed);
          inc(f);
          inc(e);
        end;
      proxy.GetFields('People', fields);
      SaveJson(fields, TypeInfo(TSqlDBColumnDefineDynArray),
        [twoIgnoreDefaultInRecord, twoEnumSetsAsTextInRecord], json);
      CheckEqual(json,
       '[{"ColumnName":"ID","ColumnTypeNative":"INTEGER","ColumnType":"ftInt64","' +
       'ColumnIndexed":true},{"ColumnName":"FirstName","ColumnTypeNative":"TEXT",' +
       '"ColumnType":"ftUtf8"},{"ColumnName":"LastName","ColumnTypeNative":"TEXT"' +
       ',"ColumnType":"ftUtf8"},{"ColumnName":"Data","ColumnTypeNative":"BLOB","C' +
       'olumnType":"ftBlob"},{"ColumnName":"YearOfBirth","ColumnTypeNative":"INTE' +
       'GER","ColumnType":"ftInt64"},{"ColumnName":"YearOfDeath","ColumnTypeNativ' +
       'e":"INTEGER","ColumnType":"ftInt64"}]');
      Check(names = nil);
      proxy.GetTableNames(names);
      CheckEqual(RawUtf8ArrayToCsv(names),
        'ADest,ADests,ASource,AuthGroup,AuthUser,CustomProps,Dali1,Dali2,FtsTest,F' +
        'tsTest_content,FtsTest_segdir,FtsTest_segments,People,PeopleArray,PeopleO' +
        'bject,test');
      proxy.GetFieldDefinitions('PEOPLE', names, {withkeys=}false);
      CheckEqual(RawUtf8ArrayToCsv(names),
        'ID [INTEGER] *,FirstName [TEXT],LastName [TEXT],Data [BLOB],YearOfBirth [' +
        'INTEGER],YearOfDeath [INTEGER]');
      proxy.GetFieldDefinitions('PEOPLE', names, {withkeys=}true);
      CheckEqual(RawUtf8ArrayToCsv(names),
        'ID [INTEGER] *,FirstName [TEXT],LastName [TEXT],Data [BLOB],YearOfBirth [' +
        'INTEGER],YearOfDeath [INTEGER]');
      proxy.GetIndexes('ADests', ndx);
      CheckEqual(DynArraySaveJson(ndx, TypeInfo(TSqlDBIndexDefineDynArray)),
       '[{"IndexName":"IndexADestsDest","TypeDesc":"BTREE","Filter":"","KeyColumn' +
       's":"Dest","IncludedColumns":"","IsUnique":false,"IsPrimaryKey":false,"IsU' +
       'niqueConstraint":false},{"IndexName":"IndexADestsSource","TypeDesc":"BTRE' +
       'E","Filter":"","KeyColumns":"Source","IncludedColumns":"","IsUnique":fals' +
       'e,"IsPrimaryKey":false,"IsUniqueConstraint":false}]');
      // CSV export should double the inner quotes, and escape nothing else
      csv := TRawByteStringStream.Create;
      try
        for tab := false to true do
        begin
          res := proxy.Execute(
            'select 1 as ID,? as "24"" screen"', ['c:\dir'#10'"']);
          CheckEqual(res.Instance.FetchAllToCsvValues(
            csv, tab, ',', {bom=}false), 1);
        end;
        CheckEqual(csv.DataString,
          '"ID","24"" screen"'#13#10'1,"c:\dir'#10'"""'#13#10 +
          'ID'#9'24" screen'#13#10'1'#9'c:\dir'#10'"'#13#10, 'csv');
      finally
        csv.Free;
      end;
      // the same statement instance should be executable several times
      stmt := proxy.NewThreadSafeStatementPrepared(
        'select count(*) from People where YearOfDeath=?', true, true);
      for i := 1 to 3 do
      begin
        stmt.Bind(1, 1519);
        stmt.ExecutePrepared;
        Check(stmt.Step, 'reuse');
        CheckEqual(stmt.ColumnInt(0), DoCount, 'reuse');
        stmt.Instance.Reset;
      end;
      stmt := nil;
      DoExpressions; // have no column type with SQLite3
      proxy.ExecuteNoResult('delete from people where ID>=?', [50000]);
      res := proxy.Execute('select * from People where YearOfDeath=?', [1519]);
      Check(res <> nil);
      n := 0;
      lastid := 0;
      while res.Step do
      begin
        id := res.ColumnInt('ID');
        Check(id <> lastid);
        Check(id > 0);
        lastid := id;
        Check(res.ColumnInt('YearOfDeath') = 1519);
        inc(n);
      end;
      CheckEqual(n, DoCount);
      n1 := n;
      n := 0;
      Row := res.RowData;
      if res.Step({rewind=}true) then
        repeat
          Check(Row.ID > 0);
          Check(Row.YearOfDeath = 1519);
          res.RowDocVariant(RowDoc);
          Check(RowDoc.ID = Row.ID);
          CheckEqual(_Safe(RowDoc)^.I['YearOfDeath'], 1519);
          inc(n);
        until not res.Step;
      Check(res <> nil);
      CheckEqual(n, n1);
      Check(res.Step({first=}true), 'rewind');
      all := res.FetchAllToDocVariantArray; // makes ReleaseRows
      r := _Safe(all);
      CheckEqual(r^.Count, n);
      for i := 0 to r^.Count - 1 do
      begin
        v := _Safe(r^.Values[i]);
        Check(v^.I['id'] > 0);
        CheckEqual(v^.I['YearOfDeath'], 1519);
      end;
      if proxy <> Props then // direct SQLite3 access does not use AddColumn()
      begin
        res := proxy.Execute('select 1 as ID,2 as "",3 as ""', []);
        CheckEqual(TrimU(res.FetchAllAsJson({expand=}true)),
          '[{"ID":1,"col_2":2,"col_3":3}]', 'unnamed');
      end;
      SetLength(IDs, 50);
      FillIncreasing(pointer(IDs), 50000, length(IDs));
      proxy.ThreadSafeConnection.StartTransaction;
      DoInsert;
      proxy.ThreadSafeConnection.Rollback;
      CheckEqual(DoCount, n);
      proxy.ThreadSafeConnection.StartTransaction;
      DoInsert;
      proxy.ThreadSafeConnection.Commit;
      n1 := DoCount;
      CheckEqual(n1, n + length(IDs));
      proxy.ExecuteNoResult('delete from people where ID>=?', [50000]);
      CheckEqual(DoCount, n);
      // column names may need some JSON escape, e.g. SELECT max("Unit Price")
      res := proxy.Execute(SQL_ESCAPED_NAME, []);
      CheckEqual(TrimU(res.FetchAllAsJson({expand=}true)),
        '[{"24\" screen":12}]');
      res := proxy.Execute(SQL_ESCAPED_NAME, []);
      CheckEqual(TrimU(res.FetchAllAsJson({expand=}false)),
        '{"fieldCount":1,"values":["24\" screen",12],"rowCount":1}');
      stmt := proxy.NewThreadSafeStatementPrepared(
        SQL_ESCAPED_NAME, true, true);
      stmt.ExecutePrepared;
      CheckEqual(stmt.StepAsJson, '{"24\" screen":12}');
      stmt := nil;
    end;

  begin
    try
      DoTests;
      {$ifdef FPC}
      DoDataSet(proxy);
      {$endif FPC}
    finally
      if proxy <> Props then
        proxy.Free;
    end;
  end;

  procedure TestCopyRows;
  var
    source, dest: TSqlDBSQLite3ConnectionProperties;
    rows: ISqlDBRows;
  begin
    source := TSqlDBSQLite3ConnectionProperties.Create(
      SQLITE_MEMORY_DATABASE_NAME, '', '', '');
    dest := TSqlDBSQLite3ConnectionProperties.Create(
      SQLITE_MEMORY_DATABASE_NAME, '', '', '');
    try
      // SQLite3 stores 80 as INTEGER and 19.95 as REAL in a DECIMAL column
      source.ExecuteNoResult(
        'create table Invoice(Amount decimal(12,2),Note text)', []);
      source.ExecuteNoResult(
        'insert into Invoice values (80,null),(19.95,''paid'')', []);
      dest.MainConnection.Connect;
      rows := source.Execute('select Amount,Note from Invoice', []);
      CheckEqual(dest.MainConnection.NewTableFromRows(
        'Copy', rows.Instance, {withintransaction=}true), 2);
      rows := dest.Execute('select Amount,Note from Copy', []);
      CheckEqual(TrimU(rows.FetchAllAsJson({expand=}true)),
        '[{"Amount":80,"Note":null},{"Amount":19.95,"Note":"paid"}]');
      rows := nil;
    finally
      dest.Free;
      source.Free;
    end;
  end;

var
  Server: TSqlDBServerAbstract;
const
  ADDR = '127.0.0.1:' + HTTP_DEFAULTPORT;
begin
  Run(BatchFromOtherThread, self, 'BatchFromOtherThread', true, false);
  Run(ExternalDuckDB, self, 'External DuckDB', true, false);
  TestCopyRows;
  Props := TSqlDBSQLite3ConnectionProperties.Create('test.db3', '', '', '');
  try
    DoTest(Props, 'raw Props');
    DoTest(TSqlDBRemoteConnectionPropertiesTest.Create(
      Props, 'user', 'pass', TSqlDBProxyConnectionProtocol), 'proxy test');
    DoTest(TSqlDBRemoteConnectionPropertiesTest.Create(
      Props, 'user', 'pass', TSqlDBRemoteConnectionProtocol), 'remote test');
    Server := TSqlDBServerRemote.Create(
      Props, 'root', HTTP_DEFAULTPORT, 'user', 'pass');
    try
      DoTest(TSqlDBSocketConnectionProperties.Create(
        ADDR, 'root', 'user', 'pass'), 'socket');
      {$ifdef USEWININET}
      if not (wsWeakHttpApi in WindowsSpecs) then // e.g. PRISM or Wine
      begin
        DoTest(TSqlDBWinHTTPConnectionProperties.Create(
          ADDR, 'root', 'user', 'pass'), 'winhttp');
        DoTest(TSqlDBWinINetConnectionProperties.Create(
          ADDR, 'root', 'user', 'pass'), 'wininet');
      end;
      {$endif USEWININET}
      {$ifdef USELIBCURL}
      DoTest(TSqlDBCurlConnectionProperties.Create(
        ADDR, 'root', 'user', 'pass'), 'libcurl');
      {$endif USELIBCURL}
    finally
      Server.Free;
    end;
  finally
    Props.Free;
  end;
end;

procedure TTestExternalDatabase.SqlInlinedQuotes;
var
  props: TSqlDBSQLite3ConnectionProperties;
  stmt: ISqlDBStatement;
  level: TSynLogLevels;

  procedure Test(const sql, expected: RawUtf8);
  begin
    stmt := props.NewThreadSafeStatementPrepared(sql, true);
    if CheckFailed(stmt <> nil) then
      exit;
    stmt.BindTextU(1, 'first');
    stmt.BindTextU(2, 'second');
    CheckEqual(stmt.Instance.SqlWithInlinedParams, expected, 'issue #1003');
    stmt := nil;
  end;

begin
  level := SynDBLog.Family.Level;
  SynDBLog.Family.Level := level + [sllSQL];
  props := nil;
  try
    props := TSqlDBSQLite3ConnectionProperties.Create(
      SQLITE_MEMORY_DATABASE_NAME, '', '', '');
    Test('select '''' as e, ? as a, ? as b',
      'select '''' as e, ''first'' as a, ''second'' as b');
    Test('select ''it''''s ?'' as e, ?, ?',
      'select ''it''''s ?'' as e, ''first'', ''second''');
    Test('select '''' as e, ?, '''' as f, ?',
      'select '''' as e, ''first'', '''' as f, ''second''');
  finally
    stmt := nil;
    props.Free;
    SynDBLog.Family.Level := level;
  end;
end;

procedure TTestExternalDatabase.NewStatementFailure;
var
  props: TSqlDBConnectionProperties;
  conn: TSqlDBConnection;
  raised: TClass;
  level: TSynLogLevels;
begin
  // TryPrepare() logged stmt.SqlWithInlinedParams in its except block, with
  // stmt=nil when NewStatement raised: an EAccessViolation replaced the
  // original error, and LastErrorMessage was never set
  level := SynDBLog.Family.Level;
  SynDBLog.Family.Level := level + [sllError]; // force the logging branch
  props := TSqlDBSQLite3ConnectionPropertiesNoStatement.Create(
    SQLITE_MEMORY_DATABASE_NAME, '', '', '');
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    conn := props.NewConnection;
    try
      Check(conn.NewStatementPrepared('select 1', true, false) = nil);
      Check(PosEx('NewStatement failed', conn.LastErrorMessage) > 0,
        'LastErrorMessage');
      raised := nil;
      try
        conn.NewStatementPrepared('select 1', true, true);
      except
        on E: Exception do
          raised := E.ClassType;
      end;
      Check(raised = ESynLogSilent, 'original exception re-raised');
      // Regression test for issue #802:
      // enabling reconnection must not change the exception class
      // when the error is unrelated to the connection.
      props.ReconnectAfterConnectionError := true;
      raised := nil;
      try
        conn.NewStatementPrepared('select 1', true, true);
      except
        on E: Exception do
          raised := E.ClassType;
      end;
      Check(raised = ESynLogSilent,
        'original exception class with reconnection');
      Check(conn.LastErrorException = ESynLogSilent,
        'LastErrorException with reconnection');
      Check(PosEx('NewStatement failed',
        conn.LastErrorMessage) > 0,
        'LastErrorMessage with reconnection');
    finally
      conn.Free;
    end;
  finally
    props.Free;
    SynDBLog.Family.Level := level;
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
end;

{$ifdef USEIBX}
procedure TTestExternalDatabase.FailIbxRollback(Sender: TSqlDBConnection;
  Event: TOnSqlDBProcessEvent);
begin
  // inherited Rollback has decremented the count before this notification
  if Event = speRollback then
    ESqlDBException.RaiseU('forced IBX rollback failure');
end;
{$endif USEIBX}

procedure TTestExternalDatabase.ReleaseRows;
var
  props: TSqlDBSQLite3ConnectionProperties;

  procedure Exec(const sql: RawUtf8);
  var
    msg: string;
  begin
    msg := '';
    try
      props.MainSQLite3DB.Execute(sql);
    except
      on E: Exception do
        msg := E.Message;
    end;
    Check(msg = '', msg);
  end;

  procedure DoTests;
  var
    rows: ISqlDBRows;
    i: integer;
  begin
    // a cached SELECT whose rows were not all retrieved was still pending after
    // ReleaseRows, so DROP TABLE (and also ALTER TABLE DROP COLUMN since SQLite3
    // 3.55) did fail as SQLITE_LOCKED, even on another table
    Exec('CREATE TABLE t(id INTEGER PRIMARY KEY, a TEXT, b TEXT)');
    Exec('CREATE TABLE u(id INTEGER PRIMARY KEY)');
    Exec('INSERT INTO t VALUES (1,''a'',''b''),(2,''c'',''d'')');
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      for i := 1 to 2 do // the 2nd time is from the statements cache
      begin
        rows := props.Execute('select id from t order by id', []);
        Check(rows.Step, 'step');
        CheckEqual(rows.ColumnInt(0), 1, 'first row');
        rows.ReleaseRows;
        rows.ReleaseRows; // no-op
        rows := nil;
      end;
      if sqlite3.VersionNumber >= 3035000000 then // DROP COLUMN since 3.35
        Exec('ALTER TABLE t DROP COLUMN b');
      Exec('DROP TABLE u');
      rows := props.Execute('select count(*) from t', []);
      Check(rows.Step, 'count');
      CheckEqual(rows.ColumnInt(0), 2, 'rows');
      rows.ReleaseRows;
      rows := nil;
      Exec('DROP TABLE t');
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := false;
    end;
  end;

begin
  props := TSqlDBSQLite3ConnectionProperties.Create(
    SQLITE_MEMORY_DATABASE_NAME, '', '', '');
  try
    DoTests; // local sub-procedure to ensure all local interfaces are cleared
  finally
    props.Free;
  end;
end;

procedure TTestExternalDatabase.SharedTransactionCommitFailure;

  procedure CheckStartTransaction(owner: TSqlDBSQLite3Connection);
  var
    other: TSqlDBSQLite3ConnectionProperties;
    c: TSqlDBSQLite3Connection;
    db: TSqlDataBase;
    saved: boolean;
    rows: Int64;

    procedure CheckRejected(aConn: TSqlDBConnection);
    var
      rejected: boolean;
    begin
      rejected := false;
      try
        aConn.StartTransaction;
      except
        on ESqlDBException do
          rejected := true;
      end;
      Check(rejected, 'second BEGIN');
    end;

  begin
    db := owner.DB;
    other := TSqlDBSQLite3ConnectionProperties.Create(db);
    try
      c := other.MainConnection as TSqlDBSQLite3Connection;
      c.Connect;
      Check(c.DB = db);
      owner.StartTransaction;
      db.Execute('INSERT INTO p VALUES (10)');
      // neither connection may discard the pending insert
      saved := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        CheckRejected(owner);
        CheckRejected(c);
        Check(other.SharedTransaction(2, transBegin) = nil, 'shared BEGIN');
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := saved;
      end;
      CheckEqual(owner.TransactionCount, 1);
      CheckEqual(c.TransactionCount, 0);
      Check(db.TransactionActive);
      owner.Commit;
      Check(not db.TransactionActive);
      db.Execute('select count(*) from p', rows);
      CheckEqual(rows, 1, 'first insert committed');
      // retry the same session and nest via SharedTransaction
      Check(other.SharedTransaction(2, transBegin) = c, 'retry');
      Check(other.SharedTransaction(2, transBegin) = c, 'nested');
      other.ExecuteNoResult('INSERT INTO p VALUES (20)', []);
      Check(other.SharedTransaction(2, transCommitWithException) = c);
      CheckEqual(c.TransactionCount, 1);
      Check(db.TransactionActive);
      Check(other.SharedTransaction(2, transRollback) = c);
      CheckEqual(c.TransactionCount, 0);
      Check(not db.TransactionActive);
      db.Execute('select count(*) from p', rows);
      CheckEqual(rows, 1, 'second insert rolled back');
      // SQLite may roll back on its own, leaving the logical count set
      owner.StartTransaction;
      db.Execute('INSERT INTO p VALUES (30)');
      saved := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          db.Execute('INSERT OR ROLLBACK INTO p VALUES (10)');
          Check(false, 'OR ROLLBACK should raise');
        except
          on ESqlite3Exception do
            Check(not db.TransactionActive, 'SQLite automatic rollback');
        end;
        CheckEqual(owner.TransactionCount, 1, 'stale logical transaction');
        CheckRejected(owner);
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := saved;
      end;
      CheckEqual(owner.TransactionCount, 1);
      Check(not db.TransactionActive);
      owner.Rollback; // finalize the logical transaction
      CheckEqual(owner.TransactionCount, 0);
      owner.StartTransaction;
      db.Execute('INSERT INTO p VALUES (30)');
      owner.Commit;
      CheckEqual(owner.TransactionCount, 0);
      Check(not db.TransactionActive);
      db.Execute('select count(*) from p', rows);
      CheckEqual(rows, 2, 'BEGIN after logical rollback');
    finally
      other.Free;
    end;
  end;

  procedure CheckSharedCache;
  const
    SQL = 'select Qty from Stock';
  var
    db: TSqlDataBase;
    other: TSqlDBSQLite3ConnectionProperties;
    rows: ISqlDBRows;
  begin
    db := TSqlDataBase.Create(SQLITE_MEMORY_DATABASE_NAME);
    try
      db.UseCache := true;
      db.ExecuteAll('create table Stock(Qty integer);' +
        'insert into Stock values (12)');
      other := TSqlDBSQLite3ConnectionProperties.Create(db);
      try
        CheckEqual(TrimU(db.ExecuteJson(SQL, true)), '[{"Qty":12}]');
        CheckEqual(other.ExecuteNoResult('update Stock set Qty=Qty-?', [3]), 1);
        CheckEqual(TrimU(db.ExecuteJson(SQL, true)), '[{"Qty":9}]', 'update');
        if sqlite3.VersionNumber >= 3035000000 then // RETURNING since 3.35
        begin
          rows := other.Execute(
            'update Stock set Qty=Qty+? returning Qty', [10]);
          Check(rows.Step);
          CheckEqual(rows.ColumnInt(0), 19);
          rows := nil;
          CheckEqual(TrimU(db.ExecuteJson(SQL, true)),
            '[{"Qty":19}]', 'returning');
        end;
      finally
        other.Free;
      end;
    finally
      db.Free;
    end;
  end;

var
  props: TSqlDBSQLite3ConnectionProperties;
  conn: TSqlDBConnection;
  raised: boolean;

  function Count(db: TSqlDBConnectionProperties; const table: RawUtf8): integer;
  begin
    with db.Execute(FormatUtf8('select count(*) from %', [table]), []) do
    begin
      CheckUtf8(Step, table);
      result := ColumnInt(0);
    end;
  end;

  {$ifdef USEIBX}
  procedure CheckIbxCurrency(db: TSqlDBConnectionProperties);
  begin
    with db.Execute('select cast(0.125 as numeric(4,4)) as a,' +
      'cast(-100.0625 as decimal(9,4)) as b,' +
      'cast(2.125 as decimal(18,4)) as c,' +
      'cast(1.25 as decimal(9,2)) as d from rdb$database', []) do
      if Check(Step) then
      begin
        Check(ColumnCurrency(0) = 0.125, 'NUMERIC(4,4)');
        Check(ColumnCurrency(1) = -100.0625, 'DECIMAL(9,4)');
        Check(ColumnCurrency(2) = 2.125, 'DECIMAL(18,4)');
        Check(ColumnCurrency(3) = 1.25, 'DECIMAL(9,2)');
      end;
  end;

  // Requires FBIntf and the embedded Firebird engine.
  procedure CheckIbx;
  var
    db: TSqlDBIbxConnectionProperties;
    c: TSqlDBIbxConnection;
    fn: TFileName;
    saved: boolean;
  begin
    fn := TemporaryFileName(GetCurrentDir);
    db := TSqlDBIbxConnectionProperties.Create('', StringToUtf8(fn), '', '');
    try
      db.ExecuteNoResult('create table items(id integer primary key)', []);
      c := db.MainConnection as TSqlDBIbxConnection;
      c.StartTransaction;
      db.ExecuteNoResult('insert into items values (1)', []);
      c.Commit;
      c.StartTransaction;
      db.ExecuteNoResult('insert into items values (2)', []);
      c.Rollback;
      CheckEqual(c.TransactionCount, 0);
      Check(not c.Transaction.InTransaction, 'IBX rollback');
      c.Disconnect;
      CheckEqual(Count(db, 'items'), 1, 'IBX after reconnect');
      // a live transaction must not be committed just because its count is 0
      Check(c.RollbackOnDisconnect);
      c.StartTransaction;
      db.ExecuteNoResult('insert into items values (3)', []);
      TSqlDBConnectionHook(c).fTransactionCount := 0;
      c.Disconnect;
      CheckEqual(Count(db, 'items'), 1, 'IBX disconnect rollback');
      // simulate a failure in inherited Rollback, including on disconnect
      c.StartTransaction;
      db.ExecuteNoResult('insert into items values (4)', []);
      c.OnProcess := FailIbxRollback;
      saved := TSynLog.Family.ExceptionIgnoreCurrentThread;
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          c.Rollback;
          Check(false, 'IBX rollback should raise');
        except
          on ESqlDBException do
            CheckEqual(c.TransactionCount, 1, 'IBX failed rollback counter');
        end;
        Check(c.Transaction.InTransaction);
        try
          c.Disconnect;
          Check(false, 'IBX disconnect should raise');
        except
          on ESqlDBException do
            CheckEqual(c.TransactionCount, 0, 'IBX disconnect counter');
        end;
      finally
        c.OnProcess := nil;
        TSynLog.Family.ExceptionIgnoreCurrentThread := saved;
      end;
      Check(not c.IsConnected, 'IBX detached after failed rollback');
      CheckEqual(Count(db, 'items'), 1, 'IBX failed rollback not committed');
      // keep explicitly configured commit-on-disconnect behavior
      c.RollbackOnDisconnect := false;
      try
        c.StartTransaction;
        db.ExecuteNoResult('insert into items values (5)', []);
        c.Disconnect;
        CheckEqual(Count(db, 'items'), 2, 'IBX disconnect commit');
      finally
        c.RollbackOnDisconnect := true;
      end;
      CheckIbxCurrency(db);
    finally
      db.Free;
      DeleteFile(fn);
    end;
  end;
  {$endif USEIBX}

begin
  // a failed COMMIT (here a SQLite3 deferred foreign key) left the connection
  // with TransactionCount=1 and the database transaction open, whereas the
  // shared transaction entry was already removed: nobody would ever close it
  DeleteFile('sharedtx.db3');
  props := TSqlDBSQLite3ConnectionProperties.Create('sharedtx.db3', '', '', '');
  try
    props.ExecuteNoResult('PRAGMA foreign_keys=ON', []);
    props.ExecuteNoResult('CREATE TABLE p(id INTEGER PRIMARY KEY)', []);
    props.ExecuteNoResult('CREATE TABLE c(pid INTEGER REFERENCES p(id) ' +
      'DEFERRABLE INITIALLY DEFERRED)', []);
    // the COMMIT failures below are expected: no exception logging
    TSynLog.Family.ExceptionIgnoreCurrentThread := true;
    try
      conn := props.SharedTransaction(1, transBegin);
      Check(conn <> nil, 'begin');
      props.ExecuteNoResult('INSERT INTO c VALUES (999)', []);
      Check(props.SharedTransaction(1, transCommitWithoutException) = nil, 'commit');
      CheckEqual(conn.TransactionCount, 0, 'counter');
      Check(not TSqlDBSQLite3Connection(conn).DB.TransactionActive, 'rolled back');
      CheckEqual(Count(props, 'c'), 0, 'row rolled back');
      // another transaction counted on the same connection is kept as such
      conn := props.SharedTransaction(1, transBegin);
      Check(conn <> nil, 'begin 2');
      // simulate a second counted level without issuing another SQLite3 BEGIN
      inc(TSqlDBConnectionHook(conn).fTransactionCount);
      props.ExecuteNoResult('INSERT INTO p VALUES (1)', []);
      props.ExecuteNoResult('INSERT INTO c VALUES (999)', []);
      Check(props.SharedTransaction(1, transCommitWithoutException) = nil, 'commit 2');
      CheckEqual(conn.TransactionCount, 1, 'other transaction still counted');
      Check(TSqlDBSQLite3Connection(conn).DB.TransactionActive, 'left to its owner');
      conn.Rollback;
      CheckEqual(conn.TransactionCount, 0, 'counter 2');
      CheckEqual(Count(props, 'p'), 0, 'owner rolled back');
      // with exception: same cleaning, and the error is propagated
      conn := props.SharedTransaction(1, transBegin);
      props.ExecuteNoResult('INSERT INTO c VALUES (999)', []);
      raised := false;
      try
        props.SharedTransaction(1, transCommitWithException);
      except
        raised := true;
      end;
      Check(raised, 'commit 3 should raise');
      CheckEqual(conn.TransactionCount, 0, 'counter 3');
      Check(not TSqlDBSQLite3Connection(conn).DB.TransactionActive, 'rolled back 3');
    finally
      TSynLog.Family.ExceptionIgnoreCurrentThread := false;
    end;
    // and a new shared transaction works as usual
    Check(props.SharedTransaction(1, transBegin) <> nil, 'begin again');
    Check(props.SharedTransaction(1, transRollback) <> nil, 'rollback');
    CheckEqual(conn.TransactionCount, 0, 'counter 4');
    CheckStartTransaction(TSqlDBSQLite3Connection(conn));
  finally
    props.Free;
    DeleteFile('sharedtx.db3');
  end;
  // SynDB writes should flush the JSON cache of a shared TSqlDataBase
  CheckSharedCache;
  {$ifdef USEIBX}
  CheckIbx;
  {$endif USEIBX}
end;

procedure TTestExternalDatabase.StatementCacheLostConnection;
var
  props: TSqlDBSQLite3ConnectionProperties;
  conn: TSqlDBSQLite3ConnectionLost;
  held: ISqlDBStatement;
  reconnect: boolean;

  function Run(const sql: RawUtf8; value: integer): integer; // returns Num
  var
    st: ISqlDBStatement;
  begin
    st := conn.NewStatementPrepared(sql, true, true);
    st.Bind(1, value);
    st.ExecutePrepared;
    Check(st.Step, 'step');
    CheckEqual(st.ColumnInt(0), value, sql);
    result := TSqlDBSQLite3StatementCounted(st.Instance).Num;
  end;

begin
  // when the connection was lost without any Disconnect (e.g. Zeos closes
  // it on "server has gone away"), the cached statements were reused once
  // NewStatement reconnected this instance: with Zeos, their parameters
  // positions were cleared, so "select ?" was executed as "5select ?"
  props := TSqlDBSQLite3ConnectionPropertiesLost.Create(
    SQLITE_MEMORY_DATABASE_NAME, '', '', '');
  try
    for reconnect := false to true do
    begin
      props.ReconnectAfterConnectionError := reconnect;
      conn := props.NewConnection as TSqlDBSQLite3ConnectionLost;
      try
        conn.Connect;
        CheckEqual(Run('select ?', 1), 1, 'prepared');
        CheckEqual(Run('select ?', 2), 1, 'cached');
        conn.Lost := true;
        CheckEqual(Run('select ?', 3), 2, 'not reused after lost');
        CheckEqual(conn.Destroyed, 1, 'lost statement released');
        CheckEqual(Run('select ?', 4), 2, 'new statement cached');
        // a statement still in use when the connection is lost
        held := conn.NewStatementPrepared('select ?+1', true, true);
        CheckEqual(conn.Created, 3, 'held');
        conn.Lost := true;
        CheckEqual(Run('select ?', 5), 4, 'not reused after lost 2');
        CheckEqual(conn.Destroyed, 2, 'held not released');
        held.Bind(1, 10);
        held.ExecutePrepared;
        Check(held.Step, 'held step');
        CheckEqual(held.ColumnInt(0), 11, 'held value');
        held := nil;
        CheckEqual(conn.Destroyed, 3, 'held released by its owner');
        // AddObject() notifies before the cache acquires its own reference:
        // the caller must already hold one to prevent concurrent reuse/free.
        conn.WatchCachePublication;
        CheckEqual(Run('select ?*1', 6), 5, 'published');
        Check(conn.PublishedRefCount > 0, 'caller reference before publication');
      finally
        held := nil;
        conn.Free;
      end;
    end;
  finally
    props.Free;
  end;
end;

procedure TTestExternalDatabase.StatementLostTransaction;
var
  props: TSqlDBSQLite3ConnectionProperties;
  conn: TSqlDBSQLite3ConnectionLost;
  stmt: ISqlDBStatement;
  raised: TClass;

  procedure Reconnect;
  begin
    stmt := conn.NewStatementPrepared('select 1', true, true);
    Check(stmt <> nil, 'next independent statement reconnects');
    stmt := nil;
  end;

begin
  props := TSqlDBSQLite3ConnectionPropertiesLost.Create(
    SQLITE_MEMORY_DATABASE_NAME, '', '', '');
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    props.ReconnectAfterConnectionError := true;
    conn := props.NewConnection as TSqlDBSQLite3ConnectionLost;
    try
      conn.Connect;
      conn.StartTransaction;
      conn.LoseOnNewStatement := true;
      raised := nil;
      try
        stmt := conn.NewStatementPrepared('select 1', true, true);
      except
        on E: Exception do
          raised := E.ClassType;
      end;
      Check(raised = ESynLogSilent, 'issue #1010: original error');
      Check(stmt = nil, 'no retry');
      stmt := nil;
      CheckEqual(conn.TransactionCount, 0, 'lost transaction reset');
      Check(not conn.IsConnected);
      Reconnect;
      conn.StartTransaction;
      conn.LoseOnNewStatement := true;
      stmt := conn.NewStatementPrepared('select 2', true, false);
      Check(stmt = nil, 'non-raising path');
      stmt := nil;
      Check(conn.LastErrorException = ESynLogSilent);
      Check(not conn.IsConnected);
      Reconnect;
      conn.StartTransaction;
      conn.Lost := true; // already lost before entering NewStatementPrepared
      stmt := conn.NewStatementPrepared('select 3', true, false);
      Check(stmt = nil, 'no implicit reconnect');
      stmt := nil;
      CheckEqual(conn.TransactionCount, 0);
      Reconnect;
    finally
      stmt := nil;
      conn.Free;
    end;
  finally
    props.Free;
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
end;

procedure TTestExternalDatabase.NextIDSelectMaxFailure;
var
  model: TOrmModel;
  server: TRestServerFullMemory;
  props: TSqlDBConnectionProperties;
  ext: TRestStorageExternalHook;
  ndx: PtrInt;
begin
  // when 'select max(ID)' failed (e.g. "MySQL server has gone away"), the
  // counter silently restarted from 0, so the next INSERT used ID=1, then 2, 3..
  // with a "Duplicate entry for key PRIMARY" error until the next reset
  model := TOrmModel.Create([TOrmPeopleExt]);
  try
    server := TRestServerFullMemory.Create(model);
    try
      DeleteFile('maxidtest.db3');
      props := TSqlDBSQLite3ConnectionProperties.Create(
        'maxidtest.db3', '', '', '');
      try
        OrmMapExternal(model, TOrmPeopleExt, props, 'MaxIDTest');
        ext := TRestStorageExternalHook.Create(
          TOrmPeopleExt, server.OrmInstance as TRestOrmServer);
        try
          ndx := model.GetTableIndexExisting(TOrmPeopleExt);
          props.ExecuteNoResult('insert into MaxIDTest (ID) values (?)', [10]);
          // make 'select max(ID)' fail: ExecuteDirect() returns nil
          props.ExecuteNoResult('alter table MaxIDTest rename to MaxIDAway', []);
          TSynLog.Family.ExceptionIgnoreCurrentThread := true;
          try
            CheckEqual(ext.EngineLockedNextID, 0, 'no ID on select failure');
            CheckEqual(ext.EngineLockedNextID, 0, 'no counter from 0');
            CheckEqual(ext.EngineAdd(ndx, '{"FirstName":"a"}'), 0, 'add');
          finally
            TSynLog.Family.ExceptionIgnoreCurrentThread := false;
          end;
          // once the database is back, max(ID) is retrieved again
          props.ExecuteNoResult('alter table MaxIDAway rename to MaxIDTest', []);
          CheckEqual(ext.EngineLockedNextID, 11, 'recovered');
          CheckEqual(ext.EngineAdd(ndx, '{"FirstName":"b"}'), 12, 'add ok');
          // void table: max(ID)=NULL is no error -> first ID is 1
          props.ExecuteNoResult('delete from MaxIDTest', []);
          ext.EngineAddForceSelectMaxID;
          CheckEqual(ext.EngineLockedNextID, 1, 'void table');
        finally
          ext.Free;
        end;
      finally
        props.Free;
        DeleteFile('maxidtest.db3');
      end;
    finally
      server.Free;
    end;
  finally
    model.Free;
  end;
end;

procedure TTestExternalDatabase.BatchDelete;
var
  props: TSqlDBConnectionProperties;
  model: TOrmModel;
  server: TRestServerDB;
  link: TOrmTestJoin;
  batch: TRestBatch;
  res: TIDDynArray;
  json: RawUtf8;
  i: integer;
begin
  props := TSqlDBSQLite3ConnectionPropertiesLost.Create(
    SQLITE_MEMORY_DATABASE_NAME, '', '', '');
  model := TOrmModel.Create([TOrmPeopleExt, TOrmTestJoin]);
  try
    TSqlDBConnectionPropertiesHook(props).fBatchSendingAbilities := [cDelete];
    props.BatchMaxSentAtOnce := 3;
    OrmMapExternal(model, TOrmPeopleExt, props, 'BatchPeople');
    server := TRestServerDB.Create(model, SQLITE_MEMORY_DATABASE_NAME);
    try
      server.Server.CreateMissingTables;
      link := TOrmTestJoin.Create;
      try
        for i := 1 to 6 do
        begin
          props.ExecuteNoResult('insert into BatchPeople (ID) values (?)', [i]);
          link.IDValue := 0;
          link.People := TOrmPeopleExt(i);
          CheckEqual(server.Orm.Add(link, true), i);
        end;
        batch := TRestBatch.Create(server.Orm, TOrmPeopleExt, 1000);
        try
          for i := 1 to 5 do
            CheckEqual(batch.Delete(i), i - 1);
          CheckEqual(server.Orm.BatchSend(batch, res), HTTP_SUCCESS);
        finally
          batch.Free;
        end;
        CheckEqual(TSqlDBSQLite3ConnectionLost(props.MainConnection).BoundIDs, 5);
        CheckEqual(server.Orm.TableRowCount(TOrmPeopleExt), 1);
        for i := 1 to 5 do
        begin
          Check(server.Orm.Retrieve(i, link));
          CheckEqual(link.People.ID, 0);
        end;
        Check(server.Orm.Retrieve(6, link));
        CheckEqual(link.People.ID, 6);
      finally
        link.Free;
      end;
      // the client should receive the error of the database
      TSqlDBConnectionPropertiesHook(props).fBatchSendingAbilities := [cCreate];
      json := FormatUtf8('{"PeopleExt":["automaticTransactionPerRow",9,' +
        '"POST",{"RowID":%},"POST",{"RowID":%}]}', [6, 7]); // parsed in-place
      TSynLog.Family.ExceptionIgnoreCurrentThread := true;
      try
        try
          server.Orm.BatchSend(TOrmPeopleExt, json, res, 2);
          Check(false, 'duplicated ID');
        except
          on E: Exception do
            CheckEqual(ClassNameShort(E)^, 'ESqlite3Exception');
        end;
      finally
        TSynLog.Family.ExceptionIgnoreCurrentThread := false;
      end;
      json := FormatUtf8('{"PeopleExt":["automaticTransactionPerRow",9,' +
        '"POST",{"RowID":%}]}', [8]);
      CheckEqual(server.Orm.BatchSend(TOrmPeopleExt, json, res, 1), HTTP_SUCCESS);
      if CheckEqual(length(res), 1) then
        CheckEqual(res[0], 8);
    finally
      server.Free;
    end;
  finally
    model.Free;
    props.Free;
  end;
end;

procedure TTestExternalDatabase.BatchFromOtherThread;
var
  model: TOrmModel;
  server: TRestServerFullMemory;
  props: TSqlDBConnectionProperties;

  procedure DoTests;
  var
    ext: TRestStorageExternalHook;
    ndx: PtrInt;
    th: TBatchOtherThreadUpdate;
    rows: ISqlDBRows;
    i: integer;
  begin
    OrmMapExternal(model, TOrmPeopleExt, props, 'BatchThread');
    ext := TRestStorageExternalHook.Create(
      TOrmPeopleExt, server.OrmInstance as TRestOrmServer);
    try
      ndx := model.GetTableIndexExisting(TOrmPeopleExt);
      props.ExecuteNoResult(
        'insert into BatchThread (ID,FirstName) values (?,?)', [10, 'before']);
      th := nil;
      Check(ext.InternalBatchStart(encPost, []), 'batch');
      try
        // the BATCH thread itself still appends its own rows
        CheckEqual(ext.EngineAdd(ndx, '{"ID":20,"FirstName":"batch"}'), 20, 'add');
        th := TBatchOtherThreadUpdate.Create(ext, ndx);
        try
          for i := 1 to 20 do
            if th.Done then
              break
            else
              SleepHiRes(10);
          // the other thread waits for the storage lock, as a regular update
          Check(not th.Done, 'other thread waits for the batch');
        finally
          ext.InternalBatchStop;
        end;
        th.WaitFor;
        Check(th.Updated, 'update from other thread after the batch');
      finally
        th.Free;
      end;
      rows := props.Execute('select FirstName from BatchThread where ID=?', [10]);
      Check(rows.Step, 'row 10');
      CheckEqual(rows.ColumnUtf8(0), 'after', 'updated');
      rows := props.Execute('select count(*) from BatchThread', []);
      Check(rows.Step, 'count');
      CheckEqual(rows.ColumnInt(0), 2, 'batch row');
      rows := nil; // to avoid GPF when exiting this method
    finally
      ext.Free;
    end;
  end;

begin
  // EngineAdd/Update/Delete/DeleteWhere did check fBatchMethod BEFORE the
  // storage lock: during a BATCH POST of one thread, a regular Update from
  // another thread returned false at once - with no exception nor DB error
  model := TOrmModel.Create([TOrmPeopleExt]);
  try
    server := TRestServerFullMemory.Create(model);
    try
      DeleteFile('batchthread.db3');
      props := TSqlDBSQLite3ConnectionProperties.Create(
        'batchthread.db3', '', '', '');
      try
        // local sub-procedure to ensure all local interfaces are cleared
        DoTests;
      finally
        props.Free;
        DeleteFile('batchthread.db3');
      end;
    finally
      server.Free;
    end;
  finally
    model.Free;
  end;
end;

procedure TTestExternalDatabase.DBPropertiesPersistence;
var
  props: TSqlDBConnectionProperties;
  def: TSynConnectionDefinition;
  json: RawUtf8;
  pwd: SpiUtf8;
begin
  def := TSynConnectionDefinition.Create;
  try
    props := TSqlDBSQLite3ConnectionProperties.Create('server', '', '', '');
    try
      json := props.DefinitionToJson(14);
      CheckEqual(json, '{"Kind":"TSqlDBSQLite3ConnectionProperties",' +
        '"ServerName":"server","DatabaseName":"","User":"","Password":""}');
      props.Free;
      props := TSqlDBSQLite3ConnectionProperties.Create('server', '', '', '1234');
      json := props.DefinitionToJson(14);
      CheckEqual(json, '{"Kind":"TSqlDBSQLite3ConnectionProperties",' +
        '"ServerName":"server","DatabaseName":"","User":"","Password":"MnVfJg=="}');
      props.DefinitionToFile(WorkDir + 'connectionprops.json');
      def.Key := 14; // same encoding as props.DefinitionToJson(14) above
      props.DefinitionTo(def);
    finally
      props.Free;
    end;
    CheckEqual(def.Password, 'MnVfJg==');
    CheckEqual(def.PasswordPlain, '1234');
    def.Key := OBJECTPASSWORD_PLAIN;
    CheckEqual(def.PasswordPlain, 'MnVfJg==');
    def.PasswordPlain := '1222';
    CheckEqual(def.Password, '1222');
    CheckEqual(def.PasswordPlain, '1222');
    def.SetPassWordPlainCurrentUser('731');
    CheckNotEqual(def.Password, '731');
    CheckEqual(def.PasswordPlain, '731');
    def.SetPassWordPlainCurrentUser('777', 'app');
    CheckNotEqual(def.Password, '777');
    CheckEqual(def.PasswordPlain, '');
    def.GetPassWordSafe(pwd, 'app');
    CheckEqual(pwd, '777');
    FillZero(pwd);
    CheckEqual(pwd, '');
  finally
    def.Free;
  end;
  props := TSqlDBConnectionProperties.CreateFromFile(WorkDir + 'connectionprops.json');
  try
    Check(props.ClassType = TSqlDBSQLite3ConnectionProperties);
    Check(props.ServerName = 'server');
    Check(props.DatabaseName = '');
    Check(props.UserID = '');
    Check(props.PassWord = '1234');
  finally
    props.Free;
  end;
  DeleteFile(WorkDir + 'connectionprops.json');
end;

procedure TTestExternalDatabase.CryptedDatabase;
var
  R, R2: TOrmPeople;
  Model: TOrmModel;
  aID: integer;
  Client, Client2: TRestClientDB;
  Res: TIDDynArray;

  procedure CheckFilledRow;
  begin
    Check(R.FillRewind);
    while R.FillOne do
      if Check(R2.FillOne) then
      begin
        Check(R.ID <> 0);
        Check(R2.ID <> 0);
        Check(R.FirstName = R2.FirstName);
        Check(R.LastName = R2.LastName);
        Check(R.YearOfBirth = R2.YearOfBirth);
        Check(R.YearOfDeath = R2.YearOfDeath);
      end;
  end;

{$ifdef NOSQLITE3STATIC}
const
  password = '';
{$else}
const
  password = 'pass';
{$endif NOSQLITE3STATIC}

begin
  exclude(RestServerOptionsDefault, rsoNoTableURI); // tests expects remote access
  DeleteFile('testpass.db3');
  Model := TOrmModel.Create([TOrmPeople]);
  try
    Client := TRestClientDB.Create(Model, nil, 'test.db3', TRestServerDB, false, '');
    try
      R := TOrmPeople.Create;
      Assert(fPeopleData = nil);
      fPeopleData := Client.Client.List([TOrmPeople], '*');
      R.FillPrepare(fPeopleData);
      try
        Client2 := TRestClientDB.Create(
          Model, nil, 'testpass.db3', TRestServerDB, false, password);
        try
          Client2.Server.DB.Synchronous := smOff;
          Client2.Server.DB.LockingMode := lmExclusive;
          Client2.Server.DB.WALMode := true;
          Client2.Server.Server.CreateMissingTables;

          Check(Client2.Client.TransactionBegin(TOrmPeople));
          Check(Client2.Client.BatchStart(TOrmPeople, {autotrans=}0));
          Check(Client2.Client.BatchSend(Res) = 200, 'Void batch');
          Check(Res = nil);
          Client2.Client.Commit;
          Check(Client2.Client.TransactionBegin(TOrmPeople));
          Check(Client2.Client.BatchStart(TOrmPeople, {autotrans=}0));
          while R.FillOne do
          begin
            Check(R.ID <> 0);
            Check(Client2.Client.BatchAdd(R, true) >= 0);
          end;
          Check(Client2.Client.BatchSend(Res) = 200, 'INSERT batch');
          Client2.Client.Commit;
        finally
          Client2.Free;
        end;
        Check(IsSQLite3File('testpass.db3'));
        Check(IsSQLite3FileEncrypted('testpass.db3') = (password <> ''), 'encrypt1');
        // try to read then update the crypted file
        Client2 := TRestClientDB.Create(
          Model, nil, 'testpass.db3', TRestServerDB, false, password);
        try
          Client2.Server.DB.Synchronous := smOff;
          Client2.Server.DB.LockingMode := lmExclusive;

          R2 := TOrmPeople.CreateAndFillPrepare(Client2.Orm, '');
          try
            CheckFilledRow;
            R2.FirstName := 'One';
            aID := Client2.Orm.Add(R2, true);
            Check(aID <> 0);
            R2.FillPrepare(Client2.Orm, '');
            CheckFilledRow;
            R2.ClearProperties;
            Check(R2.FirstName = '');
            Check(Client2.Orm.Retrieve(aID, R2));
            Check(R2.FirstName = 'One');
          finally
            R2.Free;
          end;

        finally
          Client2.Free;
        end;

        Check(IsSQLite3File('testpass.db3'));
        Check(IsSQLite3FileEncrypted('testpass.db3') = (password <> ''), 'encrypt2');

        {$ifndef NOSQLITE3STATIC}

        // now read it after uncypher
        Check(ChangeSqlEncryptTablePassWord('testpass.db3', password, ''));
        Check(IsSQLite3File('testpass.db3'));
        Check(not IsSQLite3FileEncrypted('testpass.db3'), 'encrypt3');

        Client2 := TRestClientDB.Create(Model, nil, 'testpass.db3',
          TRestServerDB, false, '');
        try
          R2 := TOrmPeople.CreateAndFillPrepare(Client2.Orm, '');
          try
            CheckFilledRow;
            R2.ClearProperties;
            Check(R2.FirstName = '');
            Check(Client2.Orm.Retrieve(aID, R2));
            Check(R2.FirstName = 'One');
          finally
            R2.Free;
          end;
        finally
          Client2.Free;
        end;

        {$endif NOSQLITE3STATIC}
      finally
        R.Free;
      end;
    finally
      Client.Free;
    end;
  finally
    Model.Free;
  end;
end;

procedure TTestExternalDatabase.Test(StaticVirtualTableDirect, TrackChanges: boolean);
const
  BLOB_MAX = 1000;
var
  RInt, RInt1: TOrmPeople;
  RExt: TOrmPeopleExt;
  RBlob: TOrmOnlyBlob;
  RJoin: TOrmTestJoin;
  RHist: TOrmMyHistory;
  Tables: TRawUtf8DynArray;
  i, n, nb, aID: integer;
  Orm: TRestOrmServer;
  ok: Boolean;
  BatchID, BatchIDUpdate, BatchIDJoined: TIDDynArray;
  ids: array[0..3] of TID;
  aExternalClient: TRestClientDB;
  fProperties: TSqlDBConnectionProperties;
  json: RawUtf8;
  Start, Updated: TTimeLog; // will work with both TModTime and TCreateTime properties

  procedure HistoryCheck(aIndex, aYOB: Integer; aEvent: TOrmHistoryEvent);
  var
    Event: TOrmHistoryEvent;
    Timestamp: TModTime;
    R: TOrmPeopleExt;
  begin
    RExt.ClearProperties;
    Check(RHist.HistoryGet(aIndex, Event, Timestamp, RExt), 'get1');
    Check(Event = aEvent, 'event');
    CheckUtf8(Timestamp >= Start, '%>=%', [TimeStamp, Start]);
    if Event = heDelete then
      exit;
    CheckEqual(RExt.ID, 400, 'rext');
    CheckEqual(RExt.FirstName, 'Franz36');
    CheckEqual(RExt.YearOfBirth, aYOB);
    R := RHist.HistoryGet(aIndex) as TOrmPeopleExt;
    if CheckFailed(R <> nil, 'get2') then
      exit;
    CheckEqual(R.ID, 400, 'r');
    CheckEqual(R.FirstName, 'Franz36');
    CheckEqual(R.YearOfBirth, aYOB);
    R.Free;
  end;

  procedure HistoryChecks;
  var
    i: integer;
  begin
    RHist := TOrmMyHistory.CreateHistory(aExternalClient.Orm, TOrmPeopleExt, 400);
    try
      CheckEqual(RHist.HistoryCount, 504, 'HistoryCount');
      HistoryCheck(0, 1797, heAdd);
      HistoryCheck(1, 1828, heUpdate);
      HistoryCheck(2, 1515, heUpdate);
      for i := 1 to 500 do
        HistoryCheck(i + 2, i, heUpdate);
      HistoryCheck(503, 0, heDelete);
    finally
      RHist.Free;
    end;
  end;

var
  historyDB: TRestServerDB;
begin
  // run tests over an in-memory SQLite3 external database (much faster than file)
  DeleteFile('extdata.db3');
  fProperties := TSqlDBSQLite3ConnectionProperties.Create('extdata.db3', '', '', '');
  (fProperties.MainConnection as TSqlDBSQLite3Connection).Synchronous := smOff;
  (fProperties.MainConnection as TSqlDBSQLite3Connection).LockingMode := lmExclusive;
  Check(OrmMapExternal(fExternalModel, TOrmPeopleExt, fProperties, 'PeopleExternal').
      MapField('ID', 'Key').
      MapField('YearOfDeath', 'YOD').
      MapAutoKeywordFields <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmOnlyBlob, fProperties, 'OnlyBlobExternal') <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmTestJoin, fProperties, 'TestJoinExternal') <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmASource,  fProperties, 'SourceExternal')   <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmADest,    fProperties, 'DestExternal')     <> nil);
  Check(OrmMapExternal(fExternalModel, TOrmADests,   fProperties, 'DestsExternal')    <> nil);
  DeleteFile('testExternal.db3'); // need a file for backup testing
  if TrackChanges and
     StaticVirtualTableDirect then
  begin
    DeleteFile('history.db3');
    historyDB := TRestServerDB.Create(
      TOrmModel.Create([TOrmMyHistory], 'history'), 'history.db3', false);
  end
  else
    historyDB := nil;
  aExternalClient := TRestClientDB.Create(
    fExternalModel, nil, 'testExternal.db3', TRestServerDB);
  try
    if historyDB <> nil then
    begin
      historyDB.Model.Owner := historyDB;
      historyDB.DB.Synchronous := smOff;
      historyDB.DB.LockingMode := lmExclusive;
      historyDB.Server.CreateMissingTables;
      Check((aExternalClient.Server.OrmInstance as TRestOrmServer).
        RemoteDataCreate(TOrmMyHistory, historyDB.OrmInstance) <> nil,
          'TOrmMyHistory should not be accessed from an external process');
    end;
    aExternalClient.Server.DB.Synchronous := smOff;
    aExternalClient.Server.DB.LockingMode := lmExclusive;
    aExternalClient.Server.DB.GetTableNames(Tables);
    Check(Tables = nil, 'reset testExternal.db3 file');
    Start := aExternalClient.Client.GetServerTimestamp;
    aExternalClient.Server.Server.
      SetStaticVirtualTableDirect(StaticVirtualTableDirect);
    aExternalClient.Server.Server.CreateMissingTables;
    if TrackChanges then
      aExternalClient.Server.Server.TrackChanges(
        [TOrmPeopleExt], TOrmMyHistory, 100, 10, 65536);
    Check(aExternalClient.Server.Server.
      CreateSqlMultiIndex(TOrmPeopleExt, ['FirstName', 'LastName'], false));
    InternalTestMany(self, aExternalClient.OrmInstance as TRestOrmClientUri);
    Check(fPeopleData <> nil);
    RInt := TOrmPeople.Create;
    RInt1 := TOrmPeople.Create;
    try
      RInt.FillPrepare(fPeopleData);
      Check(RInt.FillTable <> nil);
      Check(RInt.FillTable.RowCount > 0);
      Check(not aExternalClient.Orm.TableHasRows(TOrmPeopleExt));
      CheckEqual(aExternalClient.Orm.TableRowCount(TOrmPeopleExt), 0);
      Check(not aExternalClient.Server.Orm.TableHasRows(TOrmPeopleExt));
      CheckEqual(aExternalClient.Server.Orm.TableRowCount(TOrmPeopleExt), 0);
      RExt := TOrmPeopleExt.Create;
      try
        n := 0;
        while RInt.FillOne do
        begin
          if RInt.IDValue < 100 then // some real entries for backup testing
            aExternalClient.Orm.Add(RInt, true, true);
          RExt.Data := RInt.Data;
          RExt.FirstName := RInt.FirstName;
          RExt.LastName := RInt.LastName;
          RExt.YearOfBirth := RInt.YearOfBirth;
          RExt.YearOfDeath := RInt.YearOfDeath;
          RExt.Value := ValuesToVariantDynArray(['text', RInt.YearOfDeath]);
          RExt.fLastChange := 0;
          RExt.CreatedAt := 0;
          if RInt.IDValue > 100 then
          begin
            if aExternalClient.Client.BatchCount = 0 then
              aExternalClient.Client.BatchStart(TOrmPeopleExt);
            aExternalClient.Client.BatchAdd(RExt, true);
          end
          else
          begin
            aID := aExternalClient.Orm.Add(RExt, true);
            Check(aID <> 0);
            Check(RExt.LastChange >= Start);
            Check(RExt.CreatedAt >= Start);
            RExt.ClearProperties;
            CheckEqual(RExt.YearOfBirth, 0);
            CheckEqual(RExt.FirstName, '');
            CheckEqual(pointer(RExt.Value), nil);
            Check(aExternalClient.Orm.Retrieve(aID, RExt));
            CheckEqual(RExt.FirstName, RInt.FirstName);
            CheckEqual(RExt.LastName, RInt.LastName);
            CheckEqual(RExt.YearOfBirth, RInt.YearOfBirth);
            CheckEqual(RExt.YearOfDeath, RInt.YearOfDeath);
            Check(RExt.YearOfBirth <> RExt.YearOfDeath);
            json := FormatUtf8('["text",%]', [RInt.YearOfDeath]);
            CheckEqual(VariantDynArrayToJson(RExt.Value), json);
          end;
          inc(n);
        end;
        Check(aExternalClient.Orm.Retrieve(1, RInt1));
        Check(RInt1.IDValue = 1);
        CheckEqual(n, fPeopleData.RowCount);
        CheckEqual(aExternalClient.Client.BatchSend(BatchID), HTTP_SUCCESS, 'bs');
        CheckEqual(length(BatchID), n - 99, 'bsn1');
        for i := 0 to high(BatchID) do
          CheckEqual(BatchID[i], i + 100, 'batchid');
        nb := BatchID[high(BatchID)];
        Check(aExternalClient.Orm.TableHasRows(TOrmPeopleExt));
        CheckEqual(aExternalClient.Orm.TableMaxID(TOrmPeopleExt), n);
        CheckEqual(aExternalClient.Orm.TableRowCount(TOrmPeopleExt), n);
        Check(aExternalClient.Orm.MemberExists(TOrmPeopleExt, 1));
        Check(aExternalClient.Server.Orm.TableHasRows(TOrmPeopleExt));
        CheckEqual(aExternalClient.Server.Orm.TableMaxID(TOrmPeopleExt), n);
        CheckEqual(aExternalClient.Server.Orm.TableRowCount(TOrmPeopleExt), n);
        Check(aExternalClient.Server.Orm.MemberExists(TOrmPeopleExt, 1));
        Check(RInt.FillRewind);
        while RInt.FillOne do
        begin
          RExt.FillPrepare(aExternalClient.Orm, 'FirstName=? and LastName=?',
            [RInt.FirstName, RInt.LastName]); // query will use index -> fast :)
          while RExt.FillOne do
          begin
            CheckEqual(RExt.FirstName, RInt.FirstName);
            CheckEqual(RExt.LastName, RInt.LastName);
            CheckEqual(RExt.YearOfBirth, RInt.YearOfBirth);
            CheckEqual(RExt.YearOfDeath, RInt.YearOfDeath);
            Check(RExt.YearOfBirth <> RExt.YearOfDeath);
            CheckEqual(VariantDynArrayToJson(RExt.Value),
              FormatUtf8('["text",%]', [RInt.YearOfDeath]));
          end;
        end;
        Updated := aExternalClient.Orm.GetServerTimestamp;
        Check(Updated >= Start);
        CheckEqual(nb, BatchID[high(BatchID)]);
        for i := 1 to nb do
          if i mod 100 = 0 then
          begin
            RExt.fLastChange := 0;
            RExt.CreatedAt := 0;
            RExt.Value := nil;
            Check(aExternalClient.Orm.Retrieve(i, RExt, true), 'for update');
            Check(RExt.YearOfBirth <> RExt.YearOfDeath);
            Check(RExt.CreatedAt <= Updated);
            CheckEqual(VariantDynArrayToJson(RExt.Value),
              FormatUtf8('["text",%]', [RExt.YearOfDeath]));
            RExt.YearOfBirth := RExt.YearOfDeath; // YOB=YOD for 1/100 rows
            if i > 4000 then
            begin
              if aExternalClient.Client.BatchCount = 0 then
                aExternalClient.Client.BatchStart(TOrmPeopleExt);
              Check(aExternalClient.Client.BatchUpdate(RExt) >= 0,
                'BatchUpdate 1/100 rows');
            end
            else
            begin
              Check(aExternalClient.Client.Update(RExt), 'Update 1/100 rows');
              Check(aExternalClient.Client.UnLock(RExt));
              Check(RExt.LastChange >= Updated);
              RExt.ClearProperties;
              CheckEqual(pointer(RExt.Value), nil);
              CheckEqual(RExt.YearOfDeath, 0);
              CheckEqual(RExt.YearOfBirth, 0);
              CheckEqual(RExt.CreatedAt, 0);
              Check(aExternalClient.Client.Retrieve(i, RExt), 'after update');
              CheckEqual(RExt.YearOfBirth, RExt.YearOfDeath);
              Check(RExt.CreatedAt >= Start);
              Check(RExt.CreatedAt <= Updated);
              Check(RExt.LastChange >= Updated);
              CheckEqual(VariantDynArrayToJson(RExt.Value),
                FormatUtf8('["text",%]', [RExt.YearOfDeath]));
            end;
          end;
        Check(aExternalClient.Client.BatchSend(BatchIDUpdate) = HTTP_SUCCESS);
        Check(length(BatchIDUpdate) = 70);
        CheckEqual(nb, BatchID[high(BatchID)]);
        for i := 1 to nb do
          if i and 127 = 0 then
            if i > 4000 then
            begin
              if aExternalClient.Client.BatchCount = 0 then
                aExternalClient.Client.BatchStart(TOrmPeopleExt);
              Check(aExternalClient.Client.BatchDelete(i) >= 0,
                'BatchDelete 1/128 rows');
            end
            else
              Check(aExternalClient.Client.Delete(TOrmPeopleExt, i),
                'Delete 1/128 rows');
        CheckEqual(aExternalClient.Client.BatchSend(BatchIDUpdate), HTTP_SUCCESS);
        CheckEqual(length(BatchIDUpdate), 55);
        n := aExternalClient.Client.TableRowCount(TOrmPeople); // check below
        CheckEqual(aExternalClient.Server.Server.TableRowCount(TOrmPeopleExt), 10925);
        Orm := aExternalClient.Server.OrmInstance as TRestOrmServer;
        CheckEqual(Orm.GetVirtualStorage(TOrmPeople), nil);
        Check(Orm.GetVirtualStorage(TOrmPeopleExt) <> nil);
        Check(Orm.GetVirtualStorage(TOrmOnlyBlob) <> nil);
        CheckEqual(nb, BatchID[high(BatchID)]);
        for i := 1 to nb do
        begin
          RExt.fLastChange := 0;
          RExt.CreatedAt := 0;
          RExt.YearOfBirth := 0;
          ok := aExternalClient.Client.Retrieve(i, RExt, false);
          Check(ok = (i and 127 <> 0), 'deletion');
          if not ok then
            continue;
          CheckEqual(VariantDynArrayToJson(RExt.Value),
            FormatUtf8('["text",%]', [RExt.YearOfDeath]));
          Check(RExt.CreatedAt >= Start);
          Check(RExt.CreatedAt <= Updated);
          if i mod 100 = 0 then
          begin
            CheckEqual(RExt.YearOfBirth, RExt.YearOfDeath, 'Update1');
            CheckUtf8(RExt.LastChange >= Updated, 'LastChange1 %>=%',
              [RExt.LastChange, Updated]);
          end
          else
          begin
            Check(RExt.YearOfBirth <> RExt.YearOfDeath, 'Update2');
            Check(RExt.LastChange >= Start);
            CheckUtf8(RExt.LastChange <= Updated, 'LastChange2 %<=%',
              [RExt.LastChange, Updated]);
          end;
        end;
        aExternalClient.Client.Retrieve(400, RExt);
        CheckEqual(RExt.IDValue, 400);
        CheckEqual(RExt.FirstName, 'Franz36');
        CheckEqual(RExt.YearOfBirth, 1828);
        aExternalClient.Client.UpdateField(
          TOrmPeopleExt, 400, 'YearOfBirth', [1515]);
        RInt1.ClearProperties;
        Check(aExternalClient.Client.Retrieve(1, RInt1));
        CheckEqual(RInt1.IDValue, 1);
        for i := 0 to high(ids) do
        begin
          RExt.YearOfBirth := i;
          ids[i] := aExternalClient.Orm.Add(RExt, true);
        end;
        for i := 0 to high(ids) do
        begin
          Check(aExternalClient.Orm.Retrieve(ids[i], RExt));
          CheckEqual(RExt.YearOfBirth, i);
        end;
        for i := 0 to high(ids) do
        begin
          aExternalClient.Client.BatchStart(TOrmPeopleExt, {autotrans=}0);
          aExternalClient.Client.BatchDelete(ids[i]);
          CheckEqual(aExternalClient.Client.BatchSend(BatchID), HTTP_SUCCESS);
          CheckEqual(length(BatchID), 1);
          CheckEqual(BatchID[0], HTTP_SUCCESS);
        end;
        for i := 0 to high(ids) do
          Check(not aExternalClient.Orm.Retrieve(ids[i], RExt));
        RExt.ClearProperties;
        for i := 0 to high(ids) do
        begin
          RExt.IDValue := ids[i];
          Check(aExternalClient.Orm.Update(RExt), 'test locking');
        end;
      finally
        RExt.Free;
      end;
      RJoin := TOrmTestJoin.Create;
      try
        aExternalClient.Client.BatchStart(TOrmTestJoin, 1000);
        for i := 1 to BLOB_MAX do
          if i and 127 <> 0 then
          begin
            RJoin.Name := Int32ToUTF8(i);
            RJoin.People := TOrmPeopleExt(i);
            aExternalClient.Client.BatchAdd(RJoin, true);
          end;
        CheckEqual(aExternalClient.Client.BatchSend(BatchIDJoined), HTTP_SUCCESS);
        CheckEqual(length(BatchIDJoined), 993);
        RJoin.FillPrepare(aExternalClient.Orm);
        CheckEqual(RJoin.FillTable.RowCount, 993);
        i := 1;
        while RJoin.FillOne do
        begin
          if i and 127 = 0 then
            inc(i); // deleted item
          CheckEqual(GetInteger(pointer(RJoin.Name)), i);
          CheckEqual(RJoin.People.ID, i, 'retrieve ID from pointer');
          inc(i);
        end;
      finally
        RJoin.Free;
      end;
      for i := 0 to high(BatchIDJoined) do
      begin
        RJoin := TOrmTestJoin.CreateJoined(aExternalClient.Orm, BatchIDJoined[i]);
        try
          Check(RJoin.FillTable.FieldType(0) = oftInteger);
          Check(RJoin.FillTable.FieldType(3) = oftUTF8Text);
          CheckEqual(RJoin.ID, BatchIDJoined[i]);
          if Check(Assigned(RJoin.People)) then
          begin
            Check(PtrUInt(RJoin.People) > 1000);
            CheckEqual(GetInteger(pointer(RJoin.Name)), RJoin.People.ID);
            CheckEqual(length(RJoin.People.Value), 2);
            Check(RJoin.People.Value[0] = 'text');
            Check(RJoin.People.Value[1] = RJoin.People.YearOfDeath);
          end;
          RJoin.ClearProperties;
          CheckEqual(RJoin.ID, 0);
          CheckEqual(RJoin.People.ID, 0);
        finally
          RJoin.Free;
        end;
      end;
      Check(not aExternalClient.Server.Orm.TableHasRows(TOrmOnlyBlob));
      CheckEqual(aExternalClient.Server.Orm.TableRowCount(TOrmOnlyBlob), 0);
      RBlob := TOrmOnlyBlob.Create;
      try
        aExternalClient.Client.ForceBlobTransfertTable[TOrmOnlyBlob] := true;
        aExternalClient.Orm.TransactionBegin(TOrmOnlyBlob);
        for i := 1 to BLOB_MAX do
        begin
          RBlob.Data := Int32ToUtf8(i);
          CheckEqual(aExternalClient.Orm.Add(RBlob, true), i);
          CheckEqual(RBlob.ID, i);
        end;
        aExternalClient.Orm.Commit;
        for i := 1 to BLOB_MAX do
        begin
          Check(aExternalClient.Orm.Retrieve(i, RBlob));
          CheckEqual(GetInteger(pointer(RBlob.Data)), i);
        end;
        aExternalClient.Orm.TransactionBegin(TOrmOnlyBlob);
        for i := BLOB_MAX downto 1 do
        begin
          RBlob.IDValue := i;
          RBlob.Data := Int32ToUtf8(i * 2);
          Check(aExternalClient.Orm.Update(RBlob));
        end;
        aExternalClient.Orm.Commit;
        for i := 1 to BLOB_MAX do
        begin
          Check(aExternalClient.Orm.Retrieve(i, RBlob));
          CheckEqual(GetInteger(pointer(RBlob.Data)), i * 2);
        end;
        aExternalClient.Client.ForceBlobTransfertTable[TOrmOnlyBlob] := false;
        RBlob.ClearProperties;
        for i := 1 to BLOB_MAX do
        begin
          Check(aExternalClient.Orm.Retrieve(i, RBlob));
          CheckEqual(RBlob.Data, '');
        end;
      finally
        RBlob.Free;
      end;
      Check(aExternalClient.Orm.TableHasRows(TOrmOnlyBlob));
      CheckEqual(aExternalClient.Orm.TableRowCount(TOrmOnlyBlob), 1000);
      CheckEqual(aExternalClient.Orm.TableRowCount(TOrmPeople), n);
      RInt1.ClearProperties;
      Orm := aExternalClient.Server.OrmInstance as TRestOrmServer;
      Check(Orm.GetVirtualStorage(TOrmPeople) = nil);
      Check(Orm.GetVirtualStorage(TOrmPeopleExt) <> nil);
      Check(Orm.GetVirtualStorage(TOrmOnlyBlob) <> nil);
      Check(aExternalClient.Orm.TableHasRows(TOrmPeople));
      CheckEqual(aExternalClient.Orm.TableRowCount(TOrmPeople), n);
      RInt1.ClearProperties;
      aExternalClient.Orm.Retrieve(1, RInt1);
      CheckEqual(RInt1.IDValue, 1);
      CheckEqual(RInt1.FirstName, 'Salvador1');
      CheckEqual(RInt1.YearOfBirth, 1904);
    finally
      RInt.Free;
      RInt1.Free;
    end;
    if TrackChanges then
    begin
      RExt := TOrmPeopleExt.Create;
      try
        RHist := TOrmMyHistory.CreateHistory(
          aExternalClient.Orm, TOrmPeopleExt, 400);
        try
          Check(RHist.HistoryCount = 3);
          HistoryCheck(0, 1797, heAdd);
          HistoryCheck(1, 1828, heUpdate);
          HistoryCheck(2, 1515, heUpdate);
        finally
          RHist.Free;
        end;
        for i := 1 to 500 do
        begin
          RExt.YearOfBirth := i;
          aExternalClient.Orm.Update(RExt, 'YearOfBirth');
        end;
        aExternalClient.Orm.Delete(TOrmPeopleExt, 400);
        HistoryChecks;
        aExternalClient.Server.Server.TrackChangesFlush(TOrmMyHistory);
        HistoryChecks;
      finally
        RExt.Free;
      end;
    end;
  finally
    aExternalClient.Free;
    fProperties.Free;
    historyDB.Free;
  end;
end;

end.

