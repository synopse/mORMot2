unit PerfTestCases;

interface

{$I mormot.defines.inc}

// enable/disable third-party libraries
{.$define USENEXUSDB}
{.$define USEBDE}
{.$define USEUNIDAC}
{.$define USEZEOS}
{.$define USEIBX}
{.$define USEFIREDAC}

// enable/disable database engines
{.$define USEJET}
{.$define USEFIREBIRDEMB}
{.$define ODBCSQLITEFIREBIRD}
{.$define USELOCALMSSQLEXPRESS}    // SQL Server 2008 R2 Express locally
{.$define USELOCALDBMSSQLEXPRESS}  // SQL Server 2012 LocalDB edition
{.$define USELOCALDB2}
{.$define USELOCALPOSTGRESQL}
{.$define USELOCALMYSQL}
{.$define USEMONGODB} // those tests are not converted from mORMot 1.18 yet

{$ifdef CPU64}
  {$undef USENEXUSDB} // official NexusDB is not yet 64 bit ready :(
  {$undef USEJET}     // MS Access / JET is not available under Win64
{$endif CPU64}

{$ifndef OSWINDOWS}
  {$undef USENEXUSDB}
  {$undef USEJET}
{$endif OSWINDOWS}

// if defined, will create two "stored false" properties, to test UNIQUE columns
{.$define UNIK}

uses
  {$I mormot.uses.inc}
  SysUtils,
  mormot.core.base,
  mormot.core.data,
  mormot.core.text,
  mormot.core.fmt,
  mormot.core.buffers,
  mormot.core.datetime,
  mormot.core.os,
  mormot.core.perf,
  mormot.core.unicode,
  mormot.core.test,
  mormot.orm.core,
  mormot.orm.base,
  mormot.orm.sql,
  mormot.orm.storage,
  mormot.orm.rest,
  mormot.rest.core,
  mormot.rest.sqlite3,
  mormot.rest.memserver,
  mormot.rest.server,
  mormot.db.sql,
  mormot.db.sql.sqlite3,
  mormot.db.raw.sqlite3,
  mormot.db.raw.sqlite3.static,
  mormot.db.proxy,
  mormot.core.log,
  {$ifdef OSWINDOWS}
  mormot.db.sql.oledb,
  mormot.db.rad,
  {$endif OSWINDOWS}
  mormot.db.sql.odbc,
  {$ifdef USENEXUSDB}
  mormot.db.rad.nexusdb,
  {$endif USENEXUSDB}
  {$ifdef USEBDE}
  mormot.db.rad.bde,
  {$endif USEBDE}
  {$ifdef USEUNIDAC}
  mormot.db.rad.unidac,
  SQLiteUniProvider,
  InterbaseUniProvider,
  OracleUniProvider,
  DB2UniProvider,
  SQLServerUniProvider,
  PostgreSQLUniProvider,
  MySqlUniProvider,
  {$endif USEUNIDAC}
  {$ifdef USEZEOS}
  mormot.db.sql.zeos,
  {$endif USEZEOS}
  {$ifdef USEIBX}
  mormot.db.sql.ibx,
  {$endif USEIBX}
  {$ifdef USEFIREDAC}
  mormot.db.rad.firedac,
  {$ifdef ISDELPHIXE5}
  FireDAC.Phys.Oracle,
  FireDAC.Phys.MSAcc,
  FireDAC.Phys.MSSQL,
  FireDAC.Phys.MySQL,
  FireDAC.Phys.SQLite,
  FireDAC.Phys.IB,
  FireDAC.Phys.PG,
  FireDAC.Phys.DB2,
  {$else}
  uADPhysOracle,
  uADPhysMSAcc,
  uADPhysMSSQL,
  uADPhysSQLite,
  uADPhysIB,
  uADPhysPG,
  uADPhysDB2,
  uADPhysMySQL,
  {$endif ISDELPHIXE5}
  {$endif USEFIREDAC}
  {$ifdef USELOCALPOSTGRESQL}
  mormot.db.sql.postgres,
  {$endif USELOCALPOSTGRESQL}
  {$ifdef USEMONGODB}
  mormot.db.nosql.mongodb,
  {$endif USEMONGODB}
  mormot.db.core;

type
  TStat = class(TSynPersistent)
  private
    fCreateTable: RawUtf8;
    fNumberOfElements: integer;
    fInsertTime: RawUtf8;
    fEngine: RawUtf8;
    fClientCloseTime: RawUtf8;
    fInsertRate: integer;
    fReadOneByOneTime: RawUtf8;
    fReadOneByOneRate: integer;
    fInsertBatchTransactionRate: integer;
    fInsertTransactionRate: integer;
    fInsertBatchRate: integer;
    fInsertBatchTransactionTime: RawUtf8;
    fInsertTransactionTime: RawUtf8;
    fInsertBatchTime: RawUtf8;
    fReadAllVirtualRate: integer;
    fReadAllDirectRate: integer;
    fReadAllDirectTime: RawUtf8;
    fReadAllVirtualTime: RawUtf8;
    fDeleteOneRate: integer;
    fDeleteBatchRate: integer;
    fDeleteWhereRate: integer;
    {$ifdef UNIK}
    fReadOneByNameRate: integer;
    fReadOneByNameTime: RawUtf8;
    {$endif UNIK}
  published
    property Engine: RawUtf8
      read fEngine;
    property CreateTableTime: RawUtf8
      read fCreateTable write fCreateTable;
    property NumberOfElements: integer
      read fNumberOfElements write fNumberOfElements;
    property InsertTime: RawUtf8
      read fInsertTime;
    property InsertRate: integer
      read fInsertRate;
    property InsertBatchTime: RawUtf8
      read fInsertBatchTime;
    property InsertBatchRate: integer
      read fInsertBatchRate;
    property InsertTransactionTime: RawUtf8
      read fInsertTransactionTime;
    property InsertTransactionRate: integer
      read fInsertTransactionRate;
    property InsertBatchTransactionTime: RawUtf8
      read fInsertBatchTransactionTime;
    property InsertBatchTransactionRate: integer
      read fInsertBatchTransactionRate;
    property ReadOneByOneTime: RawUtf8
      read fReadOneByOneTime;
    property ReadOneByOneRate: integer
      read fReadOneByOneRate;
    {$ifdef UNIK}
    property ReadOneByNameTime: RawUtf8
      read fReadOneByNameTime;
    property ReadOneByNameRate: integer
      read fReadOneByNameRate;
    {$endif UNIK}
    property ReadAllVirtualTime: RawUtf8
      read fReadAllVirtualTime;
    property ReadAllVirtualRate: integer
      read fReadAllVirtualRate;
    property ReadAllDirectTime: RawUtf8
      read fReadAllDirectTime;
    property ReadAllDirectRate: integer
      read fReadAllDirectRate;
    property DeleteOneRate: integer
      read fDeleteOneRate;
    property DeleteBatchRate: integer
      read fDeleteBatchRate;
    property DeleteWhereRate: integer
      read fDeleteWhereRate;
    property ClientCloseTime: RawUtf8
      read fClientCloseTime;
  end;

  TOrmSample = class(TOrm)
  private
    fFirstName: RawUtf8;
    fLastName: RawUtf8;
    fAmount: Currency;
    fBirthDate: TDateTime;
    fLastChange: TModTime;
    fCreatedAt: TCreateTime;
  published
    property FirstName: RawUtf8 index 40
      read fFirstName write fFirstName
      {$ifdef UNIK} stored AS_UNIQUE{$endif};
    property LastName: RawUtf8 index 40
      read fLastName write fLastName
      {$ifdef UNIK} stored AS_UNIQUE{$endif};
    property Amount: Currency
      read fAmount write fAmount;
    property BirthDate: TDateTime
      read fBirthDate write fBirthDate;
    property LastChange: TModTime
      read fLastChange write fLastChange;
    property CreatedAt: TCreateTime
      read fCreatedAt write fCreatedAt;
  end;

  TReadMostlyStat = record
    Engine, Operation, Latency: RawUtf8;
    Rows: integer;
    Rate, Nanoseconds: Int64;
  end;

  TStorageStat = record
    Engine, FileName: RawUtf8;
    Rows: integer;
    Legacy: boolean;
    MainBytes, WalBytes, ShmBytes, ClosedBytes: Int64;
  end;

  TTestDatabaseBenchmark = class(TSynTestsLogged)
  public
    Ini: RawUtf8;
    Stats: TSynObjectList;
    ReadMostly: array of TReadMostlyStat;
    Storage: array of TStorageStat;
    procedure AddStorage(const Engine: RawUtf8; const FileName: TFileName;
      Rows: integer; Legacy: boolean; MainBytes, WalBytes, ShmBytes: Int64);
    constructor Create(const Ident: string = ''); override;
    destructor Destroy; override;
    procedure SaveStats;
  published
    procedure DirectDatabaseAccess;
    procedure ExternalDatabaseAccess;
  end;

  TTestDatabaseFlags = set of (
    dbIsFile,
    dbInMemory,
    dbInMemoryVirtual,
    dbPropIsMemory,
    dbPropUntouched,
    dbDropTable,
    dbSlowInsert,
    dbRemoteDB);

  TTestDatabaseAbstract = class(TSynTestCase)
  protected
    Main: TTestDatabaseBenchmark;
    Value: TOrmSample;
    Stat: TStat;
    Namee, Num: RawUtf8;
    ChangeStart: TTimeLog;
    RunTimer: TPrecisionTimer;
    SQlite3Mode: TSQLSynchronousMode;
    SQlite3Lock: TSQLLockingMode;
    Client: TRestClientDB;
    Orm: IRestOrmClient;
    Server: TRestServerDB;
    DBFileName: TFileName;
    DBPassword: RawUtf8;
    ValueLastName, ValueFirstName: TRawUtf8DynArray;
    Res: TIDDynArray;
    Flags: TTestDatabaseFlags;
    procedure Setup; override;
    procedure CleanUp; override;
    procedure MethodSetup; override;
    procedure MethodCleanUp; override;
    procedure RunTests; virtual;
    function ModelCreate: TOrmModel; virtual;
    procedure ClientCreate; virtual;
    procedure ClientFree; virtual;
    procedure RunWrites(UseTransactions, UseBatch: boolean); virtual;
    procedure ValueCheck(i: PtrInt);
    procedure RunModeLock(Mode: TSQLSynchronousMode; Lock: TSQLLockingMode); virtual;
  end;

  TTestDirectSqliteEngine = class(TTestDatabaseAbstract)
  protected
    procedure RunModeLock(Mode: TSQLSynchronousMode; Lock: TSQLLockingMode); override;
  published
    procedure SqliteFileFull;
    procedure SqliteFileOff;
    procedure SqliteFileOffExc;
    procedure SqliteFileOffExcAes;
    procedure SqliteInMemory;
  end;

  TTestInMemoryEngine = class(TTestDatabaseAbstract)
  protected
    function ModelCreate: TOrmModel; override;
    procedure ClientCreate; override;
  published
    procedure InMemoryStatic;
    procedure InMemoryVirtual;
  end;

  // Standalone native ORM versus SQLite3 on read-mostly workloads.
  TTestReadMostlyEngine = class(TSynTestCase)
  protected
    procedure RunWorkload(Count: integer; Native, Binary, Wal: boolean);
    procedure RunSizes(Native, Binary, Wal: boolean);
  published
    procedure NativeJson;
    procedure NativeBinary;
    procedure SqliteMemory;
    procedure SqliteWal;
  end;

  TTestDatabaseExternalAbstract = class(TTestDatabaseAbstract)
  protected
    Props: TSQLDBConnectionProperties;
    function ModelCreate: TOrmModel; override;
    procedure ClientCreate; override;
    procedure ClientFree; override;
    procedure RunExternal(P: TSQLDBConnectionProperties); virtual;
  public
  end;

  TTestSqliteExternal = class(TTestDatabaseExternalAbstract)
  protected
    fn: TFileName;
    sm: TSQLSynchronousMode;
    lm: TSQLLockingMode;
    procedure ClientCreate; override;
    procedure RunExternalSqlite(Mode: TSQLSynchronousMode; Lock: TSQLLockingMode);
  published
    procedure ExternalSqliteFileFull;
    procedure ExternalSqliteFileOff;
    procedure ExternalSqliteFileOffExc;
    procedure ExternalSqliteInMemory;
  end;

  TTestSqliteRemote = class(TTestDatabaseExternalAbstract)
  protected
    RemoteProps: TSQLDBSQLite3ConnectionProperties;
    RemoteServer: TSQLDBServerRemote;
    RemoteClient: TSQLDBConnectionPropertiesClass;
    procedure ClientCreate; override;
    procedure ClientFree; override;
  published
    {$ifdef OSWINDOWS}
    procedure RemoteSqliteWinHTTP;
    {$endif OSWINDOWS}
    procedure RemoteSqliteSocket;
  end;

  {$ifdef USELOCALPOSTGRESQL}
  TTestPostgresql = class(TTestDatabaseExternalAbstract)
  published
    procedure _SynDBPostgres;
    {$ifdef USEZEOS}
    procedure ZeosPostgres;
    {$endif USEZEOS}
  end;
  {$endif USELOCALPOSTGRESQL}

  {$ifdef USELOCALMYSQL}
  TTestmysql = class(TTestDatabaseExternalAbstract)
  published
    {$ifdef USEZEOS}
    procedure Zeosmysql;
    {$endif USEZEOS}
  end;
  {$endif USELOCALMYSQL}

  {$ifdef USEFIREBIRDEMB}

  { TTestFirebird }

  TTestFirebird = class(TTestDatabaseExternalAbstract)
  published
    {$ifdef USEIBX}
    procedure IbxFirebird;
    {$endif USEIBX}
    {$ifdef USEZEOS}
    procedure ZeosFirebird;
    {$endif USEZEOS}
  end;

  {$endif USEFIREBIRDEMB}




implementation

const
  VOIDINDEX = 150; // to identify potential issues with "" values
  READ_MOSTLY_SIZES: array[0..1] of integer = (1000, 10000);

type
  TDeleteMode = (dmOne, dmBatch, dmWhere);

const
  DELETE_COUNT = 100;
  DELETE_NAMES: array[TDeleteMode] of RawUtf8 = (
    'delete by ID', 'batch delete', 'delete WHERE');

{$ifdef USEFIREBIRDEMB}

{ TTestFirebird }

const
  /// Please configure parameters for firebird connection
  {$ifdef CPU64}
//  cFIREBIRDEMBEDDEDDLL = '';
  cFIREBIRDEMBEDDEDDLL = 'C:\Firebird\Firebird3_64\fbclient.dll';
  {$else}
  cFIREBIRDEMBEDDEDDLL = 'C:\Firebird\firebird3_32\fbclient.dll';
  {$endif CPU64}
  {$ifdef USEZEOS}
  cFirebirdServerZeos = '';  // 'localhost:3033'
  cFirebirdDBFileZeos = 'r:\perftestZeos.fdb';
  {$endif USEZEOS}
  {$ifdef USEIBX}
  cFirebirdServerIbx = '';  // 'localhost/3033'
  cFirebirdDBFileIbx = 'r:\perftestIbx.fdb';
  {$endif USEIBX}
  cUserName = 'SYSDBA';
  cPassword = 'masterkey';

{$ifdef USEZEOS}
procedure TTestFirebird.ZeosFirebird;
begin
  Flags := [dbPropUntouched, dbDropTable];
//  if FileExists(cFirebirdDBFileZeos) then
//    DeleteFile(cFirebirdDBFileZeos);
  RunExternal(TSqlDBZeosConnectionProperties.Create('zdbc:firebird://' +
    cFirebirdServerZeos + '/' + cFirebirdDBFileZeos + '?username=' + cUserName +
    ';password=' + cPassword + ';LibLocation=' + cFIREBIRDEMBEDDEDDLL, '', '', ''));
end;
{$endif USEZEOS}

{$ifdef USEIBX}

procedure TTestFirebird.IbxFirebird;
var
  lProps: TSqlDBIbxConnectionProperties;
begin
  Flags := Flags - [dbPropUntouched, dbDropTable];
//  if FileExists(cFirebirdDBFileIbx) then
//    DeleteFile(cFirebirdDBFileIbx);
  lProps := TSqlDBIbxConnectionProperties.Create(cFirebirdServerIbx,
    cFirebirdDBFileIbx, cUserName, cPassword);
  lProps.FirebirdLibraryPathName := cFIREBIRDEMBEDDEDDLL;
  lProps.CreateDescendingOnlyPK := True;
  RunExternal(lProps);
end;
{$endif USEIBX}

{$endif USEFIREBIRDEMB}


procedure BenchmarkDelete(Test: TSynTestCase; const Orm: IRestOrm;
  const IDs: TIDDynArray; RowCount: integer; Mode: TDeleteMode;
  var Timer: TPrecisionTimer);
var
  first, last, i: integer;
  batch: TRestBatch;
  results: TIDDynArray;
  remaining: TInt64DynArray;
begin
  // Delete adjacent blocks from right to left around the middle: each mode
  // starts with the same number of rows after its block in a sorted storage.
  first := RowCount div 2 + (1 - ord(Mode)) * DELETE_COUNT;
  last := first + DELETE_COUNT - 1;
  Timer.Start;
  case Mode of
    dmOne:
      for i := first to last do
        Test.Check(Orm.Delete(TOrmSample, IDs[i]), 'delete ID');
    dmBatch:
      begin
        batch := TRestBatch.Create(Orm, TOrmSample, DELETE_COUNT);
        try
          for i := first to last do
            Test.Check(batch.Delete(IDs[i]) >= 0);
          Test.Check(Orm.BatchSend(batch, results) = HTTP_SUCCESS);
        finally
          batch.Free;
        end;
      end;
    dmWhere:
      Test.Check(Orm.Delete(TOrmSample, 'RowID>=? and RowID<=?',
        [IDs[first], IDs[last]]), 'delete WHERE');
  end;
  Timer.Pause;
  // Validate the batch responses and the stored data outside the timing.
  if Mode = dmBatch then
  begin
    Test.CheckEqual(length(results), DELETE_COUNT);
    for i := 0 to high(results) do
      Test.CheckEqual(results[i], HTTP_SUCCESS);
  end;
  Test.CheckEqual(Orm.TableRowCount(TOrmSample),
    RowCount - (ord(Mode) + 1) * DELETE_COUNT);
  Orm.OneFieldValues(TOrmSample, 'RowID',
    FormatUtf8('RowID>=% and RowID<=%', [IDs[first], IDs[last]]), remaining);
  Test.CheckEqual(length(remaining), 0, 'deleted range');
  Test.Check(not Orm.MemberExists(TOrmSample, IDs[first]));
  Test.Check(not Orm.MemberExists(TOrmSample, IDs[last]));
  Test.Check(Orm.MemberExists(TOrmSample, IDs[first - 1]));
  Test.Check(Orm.MemberExists(TOrmSample, IDs[RowCount - 1]));
end;


{ TTestDatabaseAbstract }

procedure TTestDatabaseAbstract.Setup;
begin
  EnsureDirectoryExists(Executable.ProgramFilePath + 'db', nil, {noexpand=}true);
  Main := Owner as TTestDatabaseBenchmark;
  Value := TOrmSample.Create;
  Namee := 'Name/ ';
  UniqueRawUtf8(Namee);        // FPC does not call it
  PWord(@Namee[4])^ := $a9c3;  // some 'e'acute to test UTF-8 encoding
  SQlite3Mode := smOff;        // fastest SQlite3 modes by default
  SQlite3Lock := lmExclusive;
end;

procedure TTestDatabaseAbstract.Cleanup;
begin
  // warning: this method could be called several times after a single Setup
  FreeAndNil(Value);
end;

procedure TTestDatabaseAbstract.MethodSetup;
begin
  Flags := [];
  Stat := TStat.Create;
  Stat.fEngine := ToUtf8(Owner.CurrentMethodInfo^.TestName);
end;

procedure TTestDatabaseAbstract.MethodCleanup;
begin
  if Stat.Engine <> '' then
    Main.Stats.Add(Stat)
  else
    FreeAndNil(Stat);
  ClientFree;
end;

procedure TTestDatabaseAbstract.RunTests;
const
  _ID: array['1'..'4'] of RawUtf8 = (
    '',
    ' batch',
    ' trans',
    ' batch trans');
var
  trans, batch, UseDirect: boolean;
  mode: TDeleteMode;
  time: RawUtf8;
  rate, elapsed: QWord;
  i: PtrInt;
  {%H-}log: ISynLog;
begin
  // Insertion tests
  Num := '1';
  for trans := false to true do
    for batch := false to true do
    begin
      log := TSynLog.Enter('% Insert%',
        [Owner.CurrentMethodInfo^.IdentTestName, _ID[Num[1]]], self);
      RunWrites(trans, batch);
      RunTimer.Pause; // NotifyTestSpeed stops a copy, not the supplied timer
      NotifyTestSpeed('insert%',
        [_ID[Num[1]]], Stat.NumberOfElements, 0, @RunTimer);
      time := RunTimer.LastTime;
      rate := RunTimer.PerSec(Stat.NumberOfElements);
      log := nil;
      case Num[1] of
        '1':
          begin
            Stat.fInsertTime := time;
            Stat.fInsertRate := rate;
          end;
        '2':
          begin
            Stat.fInsertBatchTime := time;
            Stat.fInsertBatchRate := rate;
          end;
        '3':
          begin
            Stat.fInsertTransactionTime := time;
            Stat.fInsertTransactionRate := rate;
          end;
        '4':
          begin
            Stat.fInsertBatchTransactionTime := time;
            Stat.fInsertBatchTransactionRate := rate;
            break; // still need Client for Read tests
          end;
      end;
      ClientFree;
      // The third insertion run has all rows, before any deletion.
      if (Num = '3') and
         ((dbIsFile in Flags) or
          ((dbInMemory in Flags) and not (dbInMemoryVirtual in Flags))) then
      begin
        Check(mormot.core.os.FileSize(DBFileName) > 0, 'persisted file');
        Main.AddStorage(Stat.Engine, DBFileName, Stat.NumberOfElements,
          {legacy=}true, 0, 0, 0);
      end;
      inc(Num[1]);
    end;
  // Read tests
  log := TSynLog.Enter('% Read One',
    [Owner.CurrentMethodInfo^.IdentTestName], self);
  Value.ClearProperties;
  RunTimer.Start;
  for i := 0 to Stat.NumberOfElements - 1 do
  begin
    // if i = VOIDINDEX then
    //  Orm.Retrieve(Res[i], Value);
    Orm.Retrieve(Res[i], Value);
    ValueCheck(i);
  end;
  RunTimer.Pause;
  NotifyTestSpeed('read one', Stat.NumberOfElements, 0, @RunTimer);
  Stat.fReadOneByOneTime := RunTimer.LastTime;
  Stat.fReadOneByOneRate := RunTimer.PerSec(Stat.NumberOfElements);
  log := nil;
  {$ifdef UNIK}
  // one by one retrieve values using Name property
  log := TSynLog.Enter('% Read Unique',
    [Owner.CurrentMethodInfo^.IdentTestName], self);
  RunTimer.Start;
  for i := 0 to Stat.NumberOfElements - 1 do
  begin
    Client.Retrieve('LastName=?', [], [ValueLastName[i]], Value);
    Check((Value.IDValue = Res[i]) and
          (PInt64(@Value.Amount)^ = (i + 1) * 100) and
          (Value.LastChange >= ChangeStart));
  end;
  RunTimer.Pause;
  NotifyTestSpeed('read unique', Stat.NumberOfElements, 0, @RunTimer);
  Stat.fReadOneByNameTime := RunTimer.LastTime;
  Stat.fReadOneByNameRate := RunTimer.PerSec(Stat.NumberOfElements);
  {$endif UNIK}
  // retrieve all rows with or without the virtual module
  for UseDirect := false to true do
  begin
    log := nil;
    log := TSynLog.Enter('% Read Direct=%',
      [Owner.CurrentMethodInfo^.IdentTestName, BOOL_STR[UseDirect]], self);
    Server.Server.Cache.Flush; // fair benchmark
    Server.DB.CacheFlush; // fair benchmark (16100 rows/s->456000 with cache!)
    Server.Server.SetStaticVirtualTableDirect(UseDirect);
    RunTimer.Start;
    Value.ClearProperties;
    Check(Value.FillPrepare(Client.Orm, 'order by RowId'), 'FillPrepare');
    //FileFromString((Value.FillTable as TSQLTableJSON).PrivateInternalCopy,Stat.Engine+'.json');
    i := 0;
    while Value.FillOne do
    begin
      ValueCheck(i);
      inc(i);
    end;
    RunTimer.Pause;
    CheckEqual(i, Stat.NumberOfElements, 'FillOne');
    if UseDirect then
    begin
      NotifyTestSpeed('read direct', Stat.NumberOfElements, 0, @RunTimer);
      Stat.fReadAllDirectTime := RunTimer.LastTime;
      Stat.fReadAllDirectRate := RunTimer.PerSec(Stat.NumberOfElements);
    end
    else
    begin
      NotifyTestSpeed('read virtual', Stat.NumberOfElements, 0, @RunTimer);
      Stat.fReadAllVirtualTime := RunTimer.LastTime;
      Stat.fReadAllVirtualRate := RunTimer.PerSec(Stat.NumberOfElements);
    end;
  end;
  // Reuse the last populated table, after all read measurements.
  log := nil;
  log := TSynLog.Enter('% Delete', [Owner.CurrentMethodInfo^.IdentTestName], self);
  Value.FillClose;
  for mode := low(TDeleteMode) to high(TDeleteMode) do
  begin
    BenchmarkDelete(self, Orm, Res, Stat.NumberOfElements, mode, RunTimer);
    elapsed := NotifyTestSpeed('%', [DELETE_NAMES[mode]], DELETE_COUNT,
      0, @RunTimer);
    // BenchmarkDelete already paused the timer, before its validation queries.
    CheckEqual(elapsed, RunTimer.TimeInMicroSec, 'delete timing');
    rate := RunTimer.PerSec(DELETE_COUNT);
    case mode of
      dmOne:   Stat.fDeleteOneRate := rate;
      dmBatch: Stat.fDeleteBatchRate := rate;
      dmWhere: Stat.fDeleteWhereRate := rate;
    end;
  end;
end;

function TTestDatabaseAbstract.ModelCreate: TOrmModel;
begin
  result := TOrmModel.Create([TOrmSample]);
end;

procedure TTestDatabaseAbstract.ClientCreate;
var
  fn: TFileName;
begin
  if dbIsFile in Flags then
    fn := DBFileName
  else
    fn := SQLITE_MEMORY_DATABASE_NAME;
  Client := TRestClientDB.Create(ModelCreate, nil, fn, TRestServerDB,
    {auth=}false, DBPassword);
  Client.Model.Owner := Client;
  Orm := Client.Client;
  Server := (Client as TRestClientDB).Server;
  Server.DB.Synchronous := SQlite3Mode;
  Server.DB.LockingMode := SQlite3Lock;
end;

procedure TTestDatabaseAbstract.ClientFree;
begin
  Orm := nil; // to be freed before Client
  FreeAndNil(Client);
end;

procedure TTestDatabaseAbstract.RunWrites(UseTransactions, UseBatch: boolean);
var
  i: PtrInt;
  forceID: boolean;
begin
  DBFileName := FormatString('%db%%.%.db', [Executable.ProgramFilePath,
    PathDelim, Owner.CurrentMethodInfo^.MethodName, Num]);
  if FileExists(DBFileName) then
    DeleteFile(DBFileName);
  RunTimer.Start;
  ClientCreate;
  if CheckFailed(Client <> nil, 'Client?') then
    exit; // avoid GPF
  Server.Server.CreateMissingTables;
  ChangeStart := Server.OrmInstance.GetServerTimestamp; // use by ValueCheck
  if Stat.CreateTableTime = '' then
    Stat.CreateTableTime := RunTimer.Stop;
  if (dbSlowInsert in Flags) and not UseTransactions then // full synch is slow
    Stat.NumberOfElements := 200
  else if (dbRemoteDB in Flags) and not UseBatch then
    if UseTransactions then
      Stat.NumberOfElements := 1000
    else
      Stat.NumberOfElements := 200
  else
    Stat.NumberOfElements := 10000;
  SetLength(ValueLastName, Stat.NumberOfElements);
  SetLength(ValueFirstName, Stat.NumberOfElements);
  for i := 0 to Stat.NumberOfElements - 1 do
    if ValueLastName[i] = '' then
    begin
      UInt32ToUtf8(i + 1, ValueLastName[i]);
      {$ifndef UNIK}
      if i <> VOIDINDEX then // test https://synopse.info/fossil/info/e8c211062e
      {$endif UNIK}
        ValueFirstName[i] := Namee + ValueLastName[i];
    end;
  RunTimer.Start;
  if UseTransactions then
    Orm.TransactionBegin(TOrmSample, Client.SessionID);
  if UseBatch then
    Orm.BatchStart(TOrmSample, {autotrans=}0);
  if length(Res) < Stat.NumberOfElements then
    SetLength(Res, Stat.NumberOfElements);
  for i := 0 to Stat.NumberOfElements - 1 do
  begin
    Value.Amount := (i + 1) * 0.01;
    Value.LastName := ValueLastName[i];
    Value.FirstName := ValueFirstName[i];
    Value.BirthDate := i + 1;
    forceID := false; //forceID := i and 3 = 1;
    if forceID then
      if {$ifdef UNIK} (dbInMemory in Flags) or {$endif UNIK}
         (Res[i - 1] = 0) then
        forceID := false // not yet in TRestStorageInMemory.AddOne
      else
        Value.IDValue := Res[i - 1] + 1;
    if UseBatch then
      Check(Orm.BatchAdd(Value, {senddata=}true, forceID) >= 0)
    else
    begin
      Res[i] := Orm.Add(Value, true, forceID);
      Check(Res[i] > 0, 'Add');
    end;
  end;
  if UseBatch then
    Check(Orm.BatchSend(Res) = HTTP_SUCCESS);
  if UseTransactions then
    Orm.Commit(Client.SessionID);
  Value.ClearProperties;
  Check(Orm.Retrieve(Res[1], Value), 'One Retrieve after Add');
  ValueCheck(1);
end;

procedure TTestDatabaseAbstract.ValueCheck(i: PtrInt);
begin
  CheckEqual(Value.IDValue, Res[i], 'ID');
  CheckEqual(PInt64(@Value.Amount)^, (i + 1) * 100, 'Amount');
  Check(Value.LastChange >= ChangeStart, 'LastChange');
  CheckEqual(Value.FirstName, ValueFirstName[i], 'FirstName');
  Value.IDValue := 0;
  Value.Amount := 0;
  Value.FirstName := '';
  Value.LastChange := 0;
end;

procedure TTestDatabaseAbstract.RunModeLock(Mode: TSQLSynchronousMode; Lock:
  TSQLLockingMode);
begin
  SQlite3Mode := Mode;
  SQlite3Lock := Lock;
  RunTests;
end;


{ TTestDirectSqliteEngine }

procedure TTestDirectSqliteEngine.RunModeLock(
  Mode: TSQLSynchronousMode; Lock: TSQLLockingMode);
begin
  Flags := [dbIsFile];
  if Mode = smFull then
    include(Flags, dbSlowInsert);
  inherited RunModeLock(Mode, Lock);
end;

procedure TTestDirectSqliteEngine.SqliteFileFull;
begin
  RunModeLock(smFull, lmNormal);
end;

procedure TTestDirectSqliteEngine.SqliteFileOff;
begin
  RunModeLock(smOff, lmNormal);
end;

procedure TTestDirectSqliteEngine.SqliteFileOffExc;
begin
  RunModeLock(smOff, lmExclusive);
end;

procedure TTestDirectSqliteEngine.SqliteFileOffExcAes;
begin
  DBPassword := 'password';
  RunModeLock(smOff, lmExclusive);
  DBPassword := '';
end;

procedure TTestDirectSqliteEngine.SqliteInMemory;
begin
  Flags := [];
  RunTests;
end;


{ TTestInMemoryEngine }

function TTestInMemoryEngine.ModelCreate: TOrmModel;
begin
  result := inherited ModelCreate;
  // registration should be done BEFORE Client is initialized
  if dbInMemoryVirtual in Flags then
    result.VirtualTableRegister(TOrmSample, TOrmVirtualTableBinary)
end;

procedure TTestInMemoryEngine.ClientCreate;
begin
  inherited ClientCreate;
  if not (dbInMemoryVirtual in Flags) then
    OrmMapInMemory(Client.Server.OrmInstance, TOrmSample, DBFileName, true);
end;

procedure TTestInMemoryEngine.InMemoryStatic;
begin
  Flags := [dbInMemory];
  RunTests;
end;

procedure TTestInMemoryEngine.InMemoryVirtual;
begin
  Flags := [dbInMemory, dbInMemoryVirtual];
  RunTests;
end;


{ TTestReadMostlyEngine }

procedure TTestReadMostlyEngine.RunWorkload(Count: integer;
  Native, Binary, Wal: boolean);
const
  QUERIES = 200;
  UPDATES = 20;
var
  Server: TRestServer;
  Model: TOrmModel;
  V: TOrmSample;
  Timer: TPrecisionTimer;
  fn: TFileName;
  i, k, q, n, expected: integer;
  mode: TDeleteMode;
  ids: TIDDynArray;
  where, EngineName: RawUtf8;
  mainbytes, walbytes, shmbytes: Int64;

  function OpenServer: TRestServer;
  begin
    Model := TOrmModel.Create([TOrmSample]);
    try
      if Native then
        result := TRestServerFullMemory.Create(Model, fn, Binary)
      else
        result := TRestServerDB.Create(Model, fn);
      Model.Owner := result;
    except
      Model.Free;
      raise;
    end;
    if Wal then
    begin
      TRestServerDB(result).DB.LockingMode := lmNormal;
      TRestServerDB(result).DB.WALMode := true;
      TRestServerDB(result).DB.Synchronous := smNormal;
    end;
  end;

  procedure FlushSnapshot;
  begin
    (Server.OrmInstance as TRestOrmServerFullMemory).UpdateToFile;
  end;

  procedure Report(const Name: RawUtf8; Operations: integer);
  var
    elapsed: Int64;
    main: TTestDatabaseBenchmark;
    n: integer;
  begin
    Timer.Pause;
    elapsed := NotifyTestSpeed('% (% rows)', [Name, Count], Operations, 0, @Timer);
    CheckEqual(elapsed, Timer.TimeInMicroSec, 'read-mostly timing');
    main := TTestDatabaseBenchmark(Owner);
    n := length(main.ReadMostly);
    SetLength(main.ReadMostly, n + 1);
    main.ReadMostly[n].Engine := EngineName;
    main.ReadMostly[n].Operation := Name;
    main.ReadMostly[n].Rows := Count;
    main.ReadMostly[n].Rate := Timer.PerSec(Operations);
    main.ReadMostly[n].Nanoseconds := (elapsed * 1000) div Operations;
    main.ReadMostly[n].Latency := Timer.ByCount(Operations);
  end;

begin
  if Native then
    if Binary then
      EngineName := 'Native binary'
    else
      EngineName := 'Native JSON'
  else if Wal then
    EngineName := 'SQLite WAL'
  else
    EngineName := 'SQLite in memory';
  EnsureDirectoryExists(Executable.ProgramFilePath + 'db', nil, {noexpand=}true);
  if Native or Wal then
  begin
    fn := FormatString('%db%readmostly-%.%.db', [Executable.ProgramFilePath,
      PathDelim, Owner.CurrentMethodInfo^.MethodName, Count]);
    DeleteFile(fn);
    DeleteFile(fn + '.tmp');
    DeleteFile(fn + '-wal');
    DeleteFile(fn + '-shm');
  end
  else
    fn := SQLITE_MEMORY_DATABASE_NAME;
  V := TOrmSample.Create;
  Server := nil;
  try
    Server := OpenServer;
    Server.Server.CreateMissingTables;
    // Same deterministic dataset for every engine; setup is not timed.
    for i := 1 to Count do
    begin
      V.FirstName := Int32ToUtf8(i);
      V.LastName := V.FirstName;
      V.Amount := i;
      CheckEqual(Server.Orm.Add(V, true), i);
    end;
    if Native then
    begin
      Timer.Start;
      FlushSnapshot;
      Report('initial snapshot', 1);
    end;
    Server.Server.Cache.Flush;
    if not Native then
      TRestServerDB(Server).DB.CacheFlush;
    Timer.Start;
    for i := 1 to Count do
    begin
      Check(Server.Orm.Retrieve(i, V));
      CheckEqual(V.IDValue, i);
    end;
    Report('retrieve ID', Count);
    for q := 0 to 3 do
    begin
      Timer.Start;
      for i := 0 to QUERIES - 1 do
      begin
        k := 1 + (i * 37) mod (Count - 20);
        case q of
          0: begin
               where := FormatUtf8('ID=% and Amount=%', [k, k]);
               expected := 1;
             end;
          1: begin
               where := FormatUtf8('Amount>=% and Amount<%', [k, k + 5]);
               expected := 5;
             end;
          2: begin
               where := FormatUtf8('Amount=% or Amount=% and ID=%',
                 [k, k + 1, k + 1]);
               expected := 2;
             end;
        else
          begin
            where := FormatUtf8('ID>=% and ID<% order by ID desc limit 5 offset 2',
              [k, k + 10]);
            expected := 5;
          end;
        end;
        Check(V.FillPrepare(Server.Orm, where));
        n := 0;
        while V.FillOne do
        begin
          if q = 3 then
            CheckEqual(V.IDValue, k + 7 - n);
          inc(n);
        end;
        CheckEqual(n, expected);
        V.FillClose;
      end;
      case q of
        0: Report('indexed AND', QUERIES);
        1: Report('scan AND', QUERIES);
        2: Report('scan OR', QUERIES);
        3: Report('ID pagination', QUERIES);
      end;
    end;
    {$ifdef UNIK}
    Timer.Start;
    for i := 1 to QUERIES do
    begin
      Check(V.FillPrepare(Server.Orm, 'LastName=? and Amount=?', [],
        [Int32ToUtf8(i), i]));
      Check(V.FillOne);
      CheckEqual(V.IDValue, i);
      Check(not V.FillOne);
      V.FillClose;
    end;
    Report('unique AND', QUERIES);
    {$endif UNIK}
    // One small burst of changes; snapshots are timed separately from updates.
    Timer.Start;
    for i := 1 to UPDATES do
    begin
      Check(Server.Orm.Retrieve(i, V));
      V.Amount := -i;
      Check(Server.Orm.Update(V));
    end;
    Report('retrieve and update', UPDATES);
    if Native then
    begin
      Timer.Start;
      FlushSnapshot;
      Report('modified snapshot', 1);
      Timer.Start;
      for i := 1 to QUERIES do
        FlushSnapshot;
      Report('unchanged flush', QUERIES);
    end;
    if Native or Wal then
    begin
      // Actual file sizes, outside timings and before any deletion.
      mainbytes := mormot.core.os.FileSize(fn);
      walbytes := mormot.core.os.FileSize(fn + '-wal');
      shmbytes := mormot.core.os.FileSize(fn + '-shm');
      FreeAndNil(Server); // SQLite may checkpoint and remove its sidecars
      Check(mormot.core.os.FileSize(fn) > 0, 'persisted file');
      TTestDatabaseBenchmark(Owner).AddStorage(EngineName, fn, Count,
        {legacy=}false, mainbytes, walbytes, shmbytes);
      if Native then
        CheckEqual(mormot.core.os.FileSize(fn), mainbytes, 'unchanged snapshot');
      Timer.Start;
      Server := OpenServer;
      Report('reopen', 1);
      CheckEqual(Server.Orm.TableRowCount(TOrmSample), Count);
      Check(Server.Orm.Retrieve(UPDATES, V));
      Check(V.Amount = -UPDATES);
      Check(Server.Orm.Retrieve(Count, V));
      Check(V.Amount = Count);
    end;
    // Delete only after the read, update and persistence measurements.
    SetLength(ids, Count);
    for i := 0 to Count - 1 do
      ids[i] := i + 1;
    for mode := low(TDeleteMode) to high(TDeleteMode) do
    begin
      BenchmarkDelete(self, Server.Orm, ids, Count, mode, Timer);
      Report(DELETE_NAMES[mode], DELETE_COUNT);
    end;
  finally
    Server.Free;
    V.Free;
    if Native or Wal then
    begin
      DeleteFile(fn);
      DeleteFile(fn + '.tmp');
      DeleteFile(fn + '-wal');
      DeleteFile(fn + '-shm');
    end;
  end;
end;

procedure TTestReadMostlyEngine.RunSizes(Native, Binary, Wal: boolean);
var
  i: integer;
begin
  for i := low(READ_MOSTLY_SIZES) to high(READ_MOSTLY_SIZES) do
    RunWorkload(READ_MOSTLY_SIZES[i], Native, Binary, Wal);
end;

procedure TTestReadMostlyEngine.NativeJson;
begin
  RunSizes(true, false, false);
end;

procedure TTestReadMostlyEngine.NativeBinary;
begin
  RunSizes(true, true, false);
end;

procedure TTestReadMostlyEngine.SqliteMemory;
begin
  RunSizes(false, false, false);
end;

procedure TTestReadMostlyEngine.SqliteWal;
begin
  RunSizes(false, false, true);
end;


{ TTestDatabaseExternalAbstract }

function TTestDatabaseExternalAbstract.ModelCreate: TOrmModel;
begin
  result := inherited ModelCreate;
  // registration should be done BEFORE Client is initialized
  OrmMapExternal(result, TOrmSample, Props, 'SampleRecord');
end;

procedure TTestDatabaseExternalAbstract.ClientCreate;
begin
  if (Props <> nil) and
     (dbDropTable in Flags) then
  begin
    // clean the connection pool (slower, but validate its logic)
    Props.ClearConnectionPool;
    Props.ThreadSafeConnection.Disconnect;
    // drop this table
    try
      Props.ExecuteNoResult('drop table SAMPLERECORD', []);
    except
      // ignore any exception if table does not exist yet (e.g. at first run)
    end;
  end;
  inherited ClientCreate;
end;

procedure TTestDatabaseExternalAbstract.ClientFree;
begin
  inherited ClientFree;
  if not (dbPropUntouched in Flags) then
    FreeAndNil(Props);
end;

procedure TTestDatabaseExternalAbstract.RunExternal(P: TSQLDBConnectionProperties);
begin
  Flags := Flags + [dbPropUntouched, dbDropTable, dbPropIsMemory, dbRemoteDB];
  Props := P;
  try
    Props.ThreadSafeConnection.Connect;
    Check(Props.ThreadSafeConnection.Connected, 'connected');
    RunTests;
  finally
    FreeAndNil(Props);
  end;
end;


{ TTestSqliteExternal }

procedure TTestSqliteExternal.ClientCreate;
var
  P: TSqlDBSQLite3ConnectionProperties;
begin
  Exclude(Flags, dbDropTable);
  if fn <> SQLITE_MEMORY_DATABASE_NAME then
  begin
    DeleteFile(fn);
    P := TSqlDBSQLite3ConnectionProperties.Create(StringToUtf8(fn), '', '', '');
    P.MainSQLite3DB.Synchronous := sm;
    P.MainSQLite3DB.LockingMode := lm;
    Props := P;
  end;
  inherited ClientCreate;
end;

procedure TTestSqliteExternal.RunExternalSqlite(Mode: TSQLSynchronousMode; Lock:
  TSQLLockingMode);
begin
  if dbPropIsMemory in Flags then
    fn := SQLITE_MEMORY_DATABASE_NAME
  else
    fn := FormatString('%db%%.db', [Executable.ProgramFilePath, PathDelim,
      Owner.CurrentMethodInfo^.MethodName]);
  sm := Mode;
  lm := Lock;
  if Mode = smFull then
    include(Flags, dbSlowInsert);
  Flags := Flags + [dbPropIsMemory];
  RunTests;
end;

procedure TTestSqliteExternal.ExternalSqliteFileFull;
begin
  RunExternalSqlite(smFull, lmNormal);
end;

procedure TTestSqliteExternal.ExternalSqliteFileOff;
begin
  RunExternalSqlite(smOff, lmNormal);
end;

procedure TTestSqliteExternal.ExternalSqliteFileOffExc;
begin
  RunExternalSqlite(smOff, lmExclusive);
end;

procedure TTestSqliteExternal.ExternalSqliteInMemory;
begin
  Flags := [dbPropIsMemory];
  RunExternalSqlite(smOff, lmExclusive);
end;


{ TTestSqliteRemote }

procedure TTestSqliteRemote.ClientCreate;
begin
  // initialize a fast in-memory SQLite3 remote server
  RemoteProps := TSQLDBSQLite3ConnectionProperties.Create(
    {DBFileName} SQLITE_MEMORY_DATABASE_NAME, '', '', '');
  RemoteProps.MainSQLite3DB.Synchronous := SQlite3Mode;
  RemoteProps.MainSQLite3DB.LockingMode := SQlite3Lock;
  RemoteServer := TSQLDBServerRemote.Create(
    RemoteProps, 'root', '8888', 'user', 'password');
  // we actually connect to this DB using our remote binary protocol over HTTP
  Props := RemoteClient.Create('localhost:8888', 'root', 'user', 'password');
  inherited ClientCreate;
end;

procedure TTestSqliteRemote.ClientFree;
begin
  inherited ClientFree;
  RemoteServer.Free;
  RemoteProps.Free;
end;

{$ifdef OSWINDOWS}
procedure TTestSqliteRemote.RemoteSqliteWinHTTP;
begin
  RemoteClient := TSQLDBWinHTTPConnectionProperties;
  RunTests;
end;
{$endif OSWINDOWS}

procedure TTestSqliteRemote.RemoteSqliteSocket;
begin
  RemoteClient := TSQLDBSocketConnectionProperties;
  RunTests;
end;


{$ifdef USELOCALPOSTGRESQL}

{ TTestPostgresql }

procedure TTestPostgresql._SynDBPostgres;
begin
  RunExternal(TSQLDBPostgresConnectionProperties.Create(
//    'localhost', 'postgres', 'postgres', 'docker'));
  'tfb-database:5432', 'hello_world', 'benchmarkdbuser', 'benchmarkdbpass'));
end;


{$ifdef USEZEOS}
procedure TTestPostgresql.ZeosPostgres;
begin
  RunExternal(TSQLDBZEOSConnectionProperties.Create(
    TSQLDBZEOSConnectionProperties.URI(dPostgreSQL, 'localhost', 'libpq.so.5', false),
    'postgres', 'postgres', 'docker'));
end;
{$endif USEZEOS}

{$endif USELOCALPOSTGRESQL}

{$ifdef USELOCALMYSQL}

{ TTestmysql }

{$ifdef USEZEOS}
procedure TTestmysql.Zeosmysql;
begin
  RunExternal(TSQLDBZEOSConnectionProperties.Create(
    TSQLDBZEOSConnectionProperties.URI(dMySQL, 'localhost', 'libmariadb.dll', false),
    'mormot', 'anon', 'nona'));
end;
{$endif USEZEOS}

{$endif USELOCALMYSQL}


{ TTestDatabaseBenchmark }

constructor TTestDatabaseBenchmark.Create(const Ident: string);
var
  fn: TFileName;
begin
  Stats := TSynObjectList.Create;
  fn := ChangeFileExt(Executable.ProgramFileName, '.ini');
  if FileExists(fn) then
    Ini := StringFromFile(fn)
  else
    FileFromString('', fn);
  inherited Create(Ident);
end;

destructor TTestDatabaseBenchmark.Destroy;
begin
  inherited Destroy;
  SaveStats;
  Stats.Free;
end;

procedure TTestDatabaseBenchmark.AddStorage(const Engine: RawUtf8;
  const FileName: TFileName; Rows: integer; Legacy: boolean;
  MainBytes, WalBytes, ShmBytes: Int64);
var
  n: integer;
begin
  n := length(Storage);
  SetLength(Storage, n + 1);
  Storage[n].Engine := Engine;
  Storage[n].FileName := StringToUtf8(ExtractFileName(FileName));
  Storage[n].Rows := Rows;
  Storage[n].Legacy := Legacy;
  Storage[n].MainBytes := MainBytes;
  Storage[n].WalBytes := WalBytes;
  Storage[n].ShmBytes := ShmBytes;
  Storage[n].ClosedBytes := mormot.core.os.FileSize(FileName) +
    mormot.core.os.FileSize(FileName + '-wal') +
    mormot.core.os.FileSize(FileName + '-shm');
end;

procedure TTestDatabaseBenchmark.SaveStats;
type
  TReportCell = record
    Value: Int64;
    Text, Detail: RawUtf8;
  end;
  TReportRow = record
    Engine: RawUtf8;
    Size: integer;
    Cells: array of TReportCell;
  end;
  TReportRows = array of TReportRow;
const
  HTML_HEAD = '<!DOCTYPE html><html lang="en"><head><meta charset="utf-8">' +
    '<meta name="viewport" content="width=device-width,initial-scale=1">' +
    '<title>mORMot database benchmark</title><style>' +
    'body{font:15px/1.5 system-ui,sans-serif;color:#172b3b;background:#f3f6f9;' +
      'margin:0 auto;padding:24px;max-width:1260px}' +
    'h1{font-size:28px;margin:0}h2{font-size:21px;margin:32px 0 4px}' +
    'h3{font-size:17px;margin:24px 0 6px}p{margin:6px 0 14px;color:#526577}' +
    'nav{display:flex;flex-wrap:wrap;gap:16px;margin:18px 0}' +
    'a{color:#145c85}section{scroll-margin:12px}' +
    '.table-wrap{overflow-x:auto;background:white;border:1px solid #d6e0e8;' +
      'border-radius:8px;margin:12px 0 22px}' +
    'table{width:100%;border-collapse:collapse;font-variant-numeric:tabular-nums}' +
    'th,td{padding:9px 14px;border-bottom:1px solid #e8edf2;text-align:right}' +
    'thead th{background:#e5edf4;vertical-align:bottom;min-width:105px}' +
    'th:first-child{text-align:left;white-space:nowrap;min-width:175px}' +
    'thead th:first-child{width:24%}' +
    'tbody th{font-weight:500}tr:nth-child(even){background:#f8fafc}' +
    '.group th{background:#e5edf4;font-weight:650}' +
    '.value{font-weight:600;white-space:nowrap}' +
    '.detail{font-size:12px;color:#526577;white-space:nowrap}' +
    '.track{background:#e7edf3;height:6px;border-radius:3px;margin-top:5px}' +
    '.bar{display:block;height:100%;background:#29789e;border-radius:3px}' +
    '.latency .bar{background:#8272b0}' +
    '.na{color:#8796a3}small{font-size:12px;font-weight:400;color:#526577}' +
    '@media(max-width:600px){body{padding:12px}th,td{padding:8px 10px}}' +
    '</style></head><body>'#13#10;
var
  Html, Doc, Cons: TTextWriter;
  s, Intro: RawUtf8;
  Data: TReportRows;

  function Grouped(Value: Int64): RawUtf8;
  var
    i: integer;
  begin
    result := Int64ToUtf8(Value);
    i := length(result) - 2;
    while i > 1 do
    begin
      insert(',', result, i);
      dec(i, 3);
    end;
  end;

  procedure ReportTable(const Title, Note: RawUtf8;
    const Categories: array of RawUtf8; Latency: boolean = false;
    Legacy: boolean = false);
  var
    i, j, lastsize, col1len, width: integer;
    maxima: TInt64DynArray;
    labeltext: RawUtf8;
  begin
    if length(Data) = 0 then
      exit;
    SetLength(maxima, length(Categories));
    col1len := 0;
    for i := 0 to high(Data) do
    begin
      if length(Data[i].Engine) > col1len then
        col1len := length(Data[i].Engine);
      for j := 0 to high(Categories) do
        if Data[i].Cells[j].Value > maxima[j] then
          maxima[j] := Data[i].Cells[j].Value;
    end;
    if not Legacy then
    begin
      Html.AddShort('<h3>');
      AddHtmlEscapeUtf8(Html, Title);
      Html.AddShort('</h3>');
    end;
    Html.AddShort('<p>');
    AddHtmlEscapeUtf8(Html, Note);
    Html.AddShort('</p><div class="table-wrap');
    if Latency then
      Html.AddShort(' latency');
    Html.AddShort('"><table><thead><tr><th scope="col">Engine</th>');
    for j := 0 to high(Categories) do
    begin
      Html.AddShort('<th scope="col">');
      AddHtmlEscapeUtf8(Html, Categories[j]);
      Html.AddShort('</th>');
    end;
    Html.AddShort('</tr></thead><tbody>'#13#10);
    lastsize := -1;
    for i := 0 to high(Data) do
    begin
      if (Data[i].Size > 0) and
         (Data[i].Size <> lastsize) then
      begin
        lastsize := Data[i].Size;
        Html.AddShort('<tr class="group"><th colspan="');
        Html.Add(length(Categories) + 1);
        Html.AddShort('">');
        Html.AddString(Grouped(lastsize));
        Html.AddShort(' records</th></tr>'#13#10);
      end;
      Html.AddShort('<tr><th scope="row">');
      AddHtmlEscapeUtf8(Html, Data[i].Engine);
      Html.AddShort('</th>');
      for j := 0 to high(Categories) do
        with Data[i].Cells[j] do
          if Text = '' then
            Html.AddShort('<td class="na">&mdash;</td>')
          else
          begin
            width := 0;
            if maxima[j] > 0 then
              width := (Value * 1000) div maxima[j];
            if (width = 0) and
               (Value > 0) then
              width := 1;
            Html.AddShort('<td><div class="value">');
            AddHtmlEscapeUtf8(Html, Text);
            Html.AddShort('</div>');
            if Detail <> '' then
            begin
              Html.AddShort('<div class="detail">');
              AddHtmlEscapeUtf8(Html, Detail);
              Html.AddShort('</div>');
            end;
            Html.AddShort('<div class="track" aria-hidden="true">' +
              '<span class="bar" style="width:');
            Html.Add(width div 10);
            Html.Add('.');
            Html.Add(width mod 10);
            Html.AddShort('%"></span></div></td>');
          end;
      Html.AddShort('</tr>'#13#10);
    end;
    Html.AddShort('</tbody></table></div>'#13#10);
    if not Legacy then
      exit;
    // Keep the existing plain-text/forum and wiki table exports.
    Cons.AddCR;
    Cons.AddString(Title);
    Cons.AddCR;
    Cons.AddChars(' ', col1len + 2);
    Doc.AddShort('|%30');
    for j := 0 to high(Categories) do
    begin
      Cons.AddString(Categories[j]);
      Cons.AddChars(' ', 14 - length(Categories[j]));
      Doc.AddShort('%15');
    end;
    Cons.AddCR;
    Doc.AddShort(#13#10'|');
    for j := 0 to high(Categories) do
    begin
      Doc.AddShort('|{\b ');
      Doc.AddString(Categories[j]);
      Doc.Add('}');
    end;
    Doc.AddCR;
    for i := 0 to high(Data) do
    begin
      Cons.AddString(Data[i].Engine);
      Cons.AddChars(' ', col1len - length(Data[i].Engine) + 2);
      Doc.AddShort('|{\b ');
      Doc.AddString(Data[i].Engine);
      Doc.Add('}');
      for j := 0 to high(Categories) do
      begin
        labeltext := Int64ToUtf8(Data[i].Cells[j].Value);
        Cons.AddString(labeltext);
        Cons.AddChars(' ', 14 - length(labeltext));
        Doc.Add('|');
        Doc.Add(Data[i].Cells[j].Value);
      end;
      Cons.AddCR;
      Doc.AddCR;
    end;
    Doc.AddShort('|%'#13#10);
  end;

  procedure AddRate(const Engine: RawUtf8; const Rates: array of integer);
  var
    i, n: integer;
  begin
    n := length(Data);
    SetLength(Data, n + 1);
    Data[n].Engine := Engine;
    SetLength(Data[n].Cells, length(Rates));
    for i := 0 to high(Rates) do
    begin
      Data[n].Cells[i].Value := Rates[i];
      Data[n].Cells[i].Text := Grouped(Data[n].Cells[i].Value);
    end;
  end;

  procedure ReadMostlyTable(const Title, Note: RawUtf8;
    const Operations: array of RawUtf8; ShowLatency: boolean = false);
  var
    i, j, k, size, n: integer;
  begin
    Data := nil;
    // Group by dataset size, retaining the same engine order and scale.
    for k := low(READ_MOSTLY_SIZES) to high(READ_MOSTLY_SIZES) do
    begin
      size := READ_MOSTLY_SIZES[k];
      for i := 0 to high(ReadMostly) do
        with ReadMostly[i] do
          if Rows = size then
            for j := 0 to high(Operations) do
              if Operation = Operations[j] then
              begin
                n := 0;
                while (n < length(Data)) and
                      ((Data[n].Size <> size) or
                       (Data[n].Engine <> Engine)) do
                  inc(n);
                if n = length(Data) then
                begin
                  SetLength(Data, n + 1);
                  Data[n].Engine := Engine;
                  Data[n].Size := size;
                  SetLength(Data[n].Cells, length(Operations));
                end;
                if ShowLatency then
                begin
                  Data[n].Cells[j].Value := ReadMostly[i].Nanoseconds;
                  Data[n].Cells[j].Text := ReadMostly[i].Latency;
                end
                else
                begin
                  Data[n].Cells[j].Value := ReadMostly[i].Rate;
                  Data[n].Cells[j].Text := Grouped(Data[n].Cells[j].Value);
                  Data[n].Cells[j].Detail := ReadMostly[i].Latency + '/op';
                end;
                break;
              end;
    end;
    ReportTable(Title, Note, Operations, ShowLatency);
  end;

  procedure StorageTable(Original: boolean);
  var
    i, n, j, k, size: integer;
    bytesperrow: Int64;
    fraction: RawUtf8;

    procedure Cell(col: integer; bytes: Int64);
    begin
      Data[n].Cells[col].Value := bytes;
      Data[n].Cells[col].Text := Grouped(bytes);
    end;

  begin
    Data := nil;
    for k := low(READ_MOSTLY_SIZES) to high(READ_MOSTLY_SIZES) do
    begin
      size := READ_MOSTLY_SIZES[k];
      for i := 0 to high(Storage) do
        if (Storage[i].Legacy = Original) and
           (Original or (Storage[i].Rows = size)) then
          with Storage[i] do
          begin
            n := length(Data);
            SetLength(Data, n + 1);
            Data[n].Engine := Engine + ' (' + FileName + ')';
            Data[n].Size := Rows;
            if Original then
              SetLength(Data[n].Cells, 2)
            else
            begin
              SetLength(Data[n].Cells, 6);
              Cell(0, MainBytes);
              Cell(1, WalBytes);
              Cell(2, ShmBytes);
              Cell(3, MainBytes + WalBytes + ShmBytes);
            end;
            j := high(Data[n].Cells);
            Cell(j - 1, ClosedBytes);
            bytesperrow := (ClosedBytes * 100 + Rows div 2) div Rows;
            fraction := Int64ToUtf8(bytesperrow mod 100);
            if length(fraction) = 1 then
              fraction := '0' + fraction;
            Data[n].Cells[j].Value := bytesperrow;
            Data[n].Cells[j].Text := Grouped(bytesperrow div 100) + '.' + fraction;
          end;
      if Original then
        break;
    end;
    if Original then
      ReportTable('Original insertion benchmark',
        'Actual .3.db files, after close and before deletion. ' +
        'InMemoryStatic uses compressed binary, not JSON. Shorter bars are better.',
        ['Closed bytes', 'Bytes/row'])
    else
      ReportTable('Read-mostly benchmark',
        'Different, simpler dataset and temporary files removed after testing. ' +
        'Sizes before and after close; zero means no sidecar bytes. ' +
        'Bytes/row is based on the closed total. Shorter bars are better.',
        ['Main open', 'WAL open', 'SHM open', 'Open total',
         'Closed total', 'Bytes/row']);
  end;

var
  i: integer;
begin
  FormatUtf8('Running tests using Synopse mORMot framework %, ' +
    'compiled with %, against SQLite %, on %, at %.',
    [SYNOPSE_FRAMEWORK_VERSION, COMPILER_VERSION, SQLite3.libversion,
     OSVersionText, NowToString], Intro);
  Doc := nil;
  Cons := nil;
  Html := TTextWriter.CreateOwnedStream;
  try
    Doc := TTextWriter.CreateOwnedStream;
    Cons := TTextWriter.CreateOwnedStream;
    Cons.AddShort('[code]'#13#10);
    Cons.AddString(Intro);
    Cons.AddShort(#13#10#13#10);
    Html.AddString(HTML_HEAD);
    Html.AddShort('<h1>mORMot database benchmark</h1><p>');
    AddHtmlEscapeUtf8(Html, Intro);
    Html.AddShort('</p><nav><a href="#insert">Insertion</a>' +
      '<a href="#read">Read speed</a><a href="#delete">Deletion</a>');
    if length(ReadMostly) <> 0 then
      Html.AddShort('<a href="#readmostly">Read-mostly</a>');
    if length(Storage) <> 0 then
      Html.AddShort('<a href="#storage">Storage footprint</a>');
    Html.AddShort('</nav><section id="insert"><h2>Insertion speed</h2>');
    for i := 0 to Stats.Count - 1 do
      with TStat(Stats.List[i]) do
        AddRate(Engine, [InsertRate, InsertBatchRate, InsertTransactionRate,
          InsertBatchTransactionRate]);
    ReportTable('Insertion speed (rows/second)',
      'Rows/second (higher is better). Each column has its own linear scale.',
      ['Direct', 'Batch', 'Trans', 'Batch Trans'], false, true);
    Data := nil;
    Html.AddShort('</section><section id="read"><h2>Read speed</h2>');
    for i := 0 to Stats.Count - 1 do
      with TStat(Stats.List[i]) do
        AddRate(Engine, [ReadOneByOneRate,
          {$ifdef UNIK} ReadOneByNameRate, {$endif}
          ReadAllVirtualRate, ReadAllDirectRate]);
    ReportTable('Read speed (rows/second)',
      'Rows/second (higher is better). Each column has its own linear scale.',
      ['By one', {$ifdef UNIK} 'By name', {$endif} 'All Virtual', 'All Direct'],
      false, true);
    Data := nil;
    Html.AddShort('</section><section id="delete"><h2>Deletion speed</h2>');
    for i := 0 to Stats.Count - 1 do
      with TStat(Stats.List[i]) do
        AddRate(Engine, [DeleteOneRate, DeleteBatchRate, DeleteWhereRate]);
    ReportTable('Deletion speed (rows/second)',
      FormatUtf8('Rows/second (higher is better). Each mode deletes % rows. ' +
        'Batch uses one automatic transaction; WHERE uses one range. ' +
        'Native snapshot writing is not included.', [DELETE_COUNT]),
      DELETE_NAMES, false, true);
    Html.AddShort('</section>');
    if length(ReadMostly) <> 0 then
    begin
      Html.AddShort('<section id="readmostly"><h2>Read-mostly workloads</h2>' +
        '<p>Each query counts as one operation, regardless of returned rows. ' +
        'Within each column, bars share the same scale for both dataset sizes.</p>');
      ReadMostlyTable('Indexed reads and pagination',
        'Operations/second (higher is better), with mean latency per operation.',
        ['retrieve ID', 'indexed AND', {$ifdef UNIK} 'unique AND', {$endif}
         'ID pagination']);
      ReadMostlyTable('Non-indexed scans',
        'Queries/second (higher is better), with mean latency per query.',
        ['scan AND', 'scan OR']);
      ReadMostlyTable('Updates',
        'Retrieve + update operations/second (higher is better), with mean latency.',
        ['retrieve and update']);
      ReadMostlyTable('Deletion speed',
        FormatUtf8('Rows/second (higher is better), with mean time per deleted row. ' +
          '% rows per mode; native snapshot writing is not included.', [DELETE_COUNT]),
        DELETE_NAMES);
      ReadMostlyTable('Snapshots and reopening',
        'Mean latency per operation (lower is better). ' +
        'Reopening SQLite does not imply loading all rows into memory. ' +
        'A dash means not measured.',
        ['initial snapshot', 'modified snapshot', 'unchanged flush', 'reopen'], true);
      Html.AddShort('</section>');
    end;
    if length(Storage) <> 0 then
    begin
      Html.AddShort('<section id="storage"><h2>Storage footprint</h2>');
      StorageTable(true);
      StorageTable(false);
      Html.AddShort('</section>');
    end;
    Html.AddShort('</body></html>');
    Cons.AddShort('[/code]');
    FileFromString(Doc.Text, ChangeFileExt(Executable.ProgramFileName, '.doc'));
    FileFromString(Cons.Text, ChangeFileExt(Executable.ProgramFileName, '.txt'));
    Html.SetText(s);
    FileFromString(s, ChangeFileExt(Executable.ProgramFileName, '.htm'));
    FileFromString(s, FormatString('%%-%%.html',
      [EnsureDirectoryExists(Executable.ProgramFilePath + 'reports'),
       DateTimeToFileShort(Now), COMP_TEXT, OS_TEXT]));
  finally
    Cons.Free;
    Doc.Free;
    Html.Free;
  end;
end;

procedure TTestDatabaseBenchmark.DirectDatabaseAccess;
begin
  //exit;
  AddCase(TTestDirectSqliteEngine);
  AddCase(TTestInMemoryEngine);
  AddCase(TTestReadMostlyEngine);
end;

procedure TTestDatabaseBenchmark.ExternalDatabaseAccess;
begin
  //exit;
  AddCase(TTestSqliteExternal);
  AddCase(TTestSqliteRemote);
  {$ifdef USELOCALPOSTGRESQL}
  AddCase(TTestPostgresql);
  {$endif USELOCALPOSTGRESQL}
  {$ifdef USELOCALMYSQL}
  AddCase(TTestmysql);
  {$endif USELOCALMYSQL}
  {$ifdef USEFIREBIRDEMB}
  AddCase(TTestFirebird);
  {$endif USEFIREBIRDEMB}
end;

end.

