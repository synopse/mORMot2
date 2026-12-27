/// regression tests for the PostgreSQL SynDB provider
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
// - optional command-line parameter (see mormot2tests --help):
// $ --postgres "host=localhost user=postgres password=secret"
// - tests are skipped unless --postgres is supplied
// - a configured test requires a working libpq 14+ client library
// - no table is needed on the server
unit test.db.postgres;

interface

{$I ..\src\mormot.defines.inc}

uses
  sysutils,
  classes,
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.datetime,
  mormot.core.rtti,
  mormot.core.log,
  mormot.core.test,
  mormot.net.sock,
  mormot.db.core,
  mormot.db.sql,
  mormot.db.raw.postgres,
  mormot.db.sql.postgres;

type
  /// regression tests for mormot.db.sql.postgres.pas
  TTestPostgres = class(TSynTestCase)
  protected
    fProps: TSqlDBPostgresConnectionProperties;
    fConnInfo: RawUtf8;
    fAsyncDone: TSynEvent;
    fAsyncPending: integer;
    fAsyncResult: RawUtf8;
    function Prepare: boolean; override;
    procedure Setup; override;
    procedure CleanUp; override;
    function Json(const Sql: RawUtf8; const Params: array of const): RawUtf8;
    function ErrorFrom(const Method: TThreadMethod): RawUtf8;
    procedure RunArrays;
    procedure RunTransactions;
    procedure RunPrepared;
    procedure RunReconnection;
    procedure RunPipeline(conn: TSqlDBPostgresConnection);
    procedure OnAsync(Statement: TSqlDBPostgresAsyncStatement; Context: PtrInt);
    procedure RunAsync(async: TSqlDBPostgresAsync);
  published
    /// column values of each type, as JSON or native types
    procedure Columns;
    /// values and arrays of each type, sent as text or binary parameters
    procedure Parameters;
    /// transactions, prepared statements and reconnection
    procedure Statements;
    /// several statements sent at once, each one with its own Sync
    procedure Pipeline;
  end;


implementation

{ TTestPostgres }

function TTestPostgres.Prepare: boolean;
begin
  result := Executable.Command.Get('postgres', fConnInfo);
  if not result then
    NotifyProgress(['no --postgres supplied - tests skipped']);
end;

procedure TTestPostgres.Setup;
begin
  fProps := TSqlDBPostgresConnectionProperties.Create('', fConnInfo, '', '');
end;

procedure TTestPostgres.CleanUp;
begin
  FreeAndNil(fProps);
end;

function TTestPostgres.Json(const Sql: RawUtf8;
  const Params: array of const): RawUtf8;
begin
  result := TrimU(fProps.Execute(Sql, Params).FetchAllAsJson(true));
end;

function TTestPostgres.ErrorFrom(const Method: TThreadMethod): RawUtf8;
begin
  result := '';
  TSynLog.Family.ExceptionIgnoreCurrentThread := true;
  try
    try
      Method;
    except
      on E: ESqlDBPostgres do
        result := StringToUtf8(E.Message);
    end;
  finally
    TSynLog.Family.ExceptionIgnoreCurrentThread := false;
  end;
end;

procedure TTestPostgres.Columns;
const
  SQL =
    'select cast(-32768 as int2) as i2,cast(-2147483648 as int4) as i4,' +
    'cast(-9223372036854775808 as int8) as i8,true as b,' +
    'cast(1.5 as float4) as f4,cast(-2.25 as float8) as f8,' +
    'cast(-922337203685477.5807 as numeric(19,4)) as c,' +
    'timestamp ''2026-12-24 13:14:15.678'' as ts,date ''2026-12-24'' as d,' +
    'cast(''a"b\c'' as varchar) as t,cast(''{"a":[1]}'' as json) as j,' +
    'cast(''\x00ff'' as bytea) as bin,cast(null as text) as n';
  TYPES: array[0..12] of TSqlDBFieldType = (
    ftInt64, ftInt64, ftInt64, ftInt64, ftDouble, ftDouble, ftCurrency,
    ftDate, ftDate, ftUtf8, ftUtf8, ftBlob, ftUtf8);
  VALUES: array[0..10] of RawUtf8 = (
    '-32768', '-2147483648', '-9223372036854775808', '1', '1.5', '-2.25',
    '-922337203685477.5807', '2026-12-24T13:14:15', '2026-12-24', 'a"b\c',
    '{"a":[1]}');
var
  rows: ISqlDBRows;
  bin: RawByteString;
  curr: currency;
  i: integer;
begin
  bin := HexToBin('00ff');
  CheckEqual(Json(SQL, []), FormatUtf8(
    '[{"i2":-32768,"i4":-2147483648,"i8":-9223372036854775808,"b":true,' +
    '"f4":1.5,"f8":-2.25,"c":-922337203685477.5807,' +
    '"ts":"2026-12-24T13:14:15.678","d":"2026-12-24","t":"a\"b\\c",' +
    '"j":{"a":[1]},"bin":"%","n":null}]', [BinToBase64WithMagic(bin)]));
  rows := fProps.Execute(SQL, []);
  Check(rows.Step, 'row');
  CheckEqual(rows.ColumnCount, length(TYPES));
  for i := 0 to high(TYPES) do
    Check(rows.ColumnType(i) = TYPES[i], 'type');
  for i := 0 to high(VALUES) do
    CheckEqual(VariantToUtf8(rows.ColumnVariant(i)), VALUES[i], 'variant');
  CheckEqual(rows.ColumnInt('i2'), low(SmallInt));
  CheckEqual(rows.ColumnInt('i4'), low(integer));
  CheckEqual(rows.ColumnInt('i8'), low(Int64));
  CheckEqual(rows.ColumnInt('b'), 1);
  CheckSame(rows.ColumnDouble('f4'), 1.5);
  CheckSame(rows.ColumnDouble('f8'), -2.25);
  curr := rows.ColumnCurrency('c');
  CheckEqual(PInt64(@curr)^, -high(Int64));
  CheckEqual(DateTimeToIso8601(rows.ColumnDateTime('ts'), true, 'T', true),
    '2026-12-24T13:14:15.678');
  CheckEqual(DateToIso8601(rows.ColumnDateTime('d'), true), '2026-12-24');
  CheckEqual(rows.ColumnUtf8('t'), 'a"b\c');
  Check(rows.ColumnBlob('bin') = bin);
  Check(rows.ColumnNull('n'));
  Check(not rows.ColumnNull('t'));
  Check(not rows.Step, 'single row');
end;

procedure TTestPostgres.RunArrays;
var
  st: ISqlDBStatement;
  stmt: TSqlDBPostgresStatement;
  values: RawUtf8;
  binary: boolean;

  procedure PrepareFor(const sqltype: RawUtf8);
  begin
    st := fProps.NewThreadSafeStatementPrepared(
      'select array_to_string(cast(? as %[]),''|'')', [sqltype], true, true);
    stmt := st.Instance as TSqlDBPostgresStatement;
  end;

  procedure Expect(const expected: RawUtf8);
  begin
    stmt.ExecutePrepared;
    Check(stmt.Step, 'row');
    CheckEqual(stmt.ColumnUtf8(0), expected);
    stmt.ReleaseRows;
  end;

begin
  for binary := false to true do
  begin
    fProps.ArrayParamsAsBinary := binary; // for int4[] and int8[]
    PrepareFor('int8');
    stmt.BindArrayInt(1, [low(Int64), 0, high(Int64)]);
    Expect('-9223372036854775808|0|9223372036854775807');
    stmt.BindArrayInt32(1, TIntegerDynArrayFrom([-1, high(integer)]));
    Expect('-1|2147483647');
    PrepareFor('int4');
    stmt.BindArrayInt(1, [low(integer), 0, high(integer)]);
    Expect('-2147483648|0|2147483647');
    stmt.BindArrayInt32(1, TIntegerDynArrayFrom([-1, high(integer)]));
    Expect('-1|2147483647');
  end;
  fProps.ArrayParamsAsBinary := false;
  PrepareFor('float8');
  stmt.BindArrayDouble(1, [1.5, -2.25]);
  Expect('1.5|-2.25');
  PrepareFor('numeric');
  stmt.BindArrayCurrency(1, [-0.0001, 1234567.8901]);
  Expect('-0.0001|1234567.8901');
  PrepareFor('timestamp');
  stmt.BindArrayDateTime(1, [Iso8601ToDateTime('2026-12-24T13:14:15')]);
  Expect('2026-12-24 13:14:15');
  PrepareFor('text');
  stmt.BindArray(1, ['a''b', 'c"d', 'e\f', '{g,h}', '', 'null']);
  Expect('a''b|c"d|e\f|{g,h}||null');
  values := '["a","b c",""]';
  stmt.BindArrayJson(1, ftUtf8, values, 3);
  Expect('a|b c|');
end;

procedure TTestPostgres.Parameters;
const
  // int4, int8, float8 and bytea are sent as binary, others are sent as text
  SQL =
    'select cast(? as int4) as i4,cast(? as int8) as i8,' +
    'cast(? as float8) as f8,cast(? as bytea) as bin,' +
    'cast(? as int2) as i2,cast(? as float4) as f4,cast(? as boolean) as b,' +
    'cast(? as numeric(19,4)) as c,cast(? as timestamp) as ts,' +
    'cast(? as text) as t';
var
  bin: RawUtf8;
  curr: currency;
begin
  bin := BinToBase64WithMagic(HexToBin('00ff'));
  curr := -0.0001;
  CheckEqual(Json(SQL, [low(integer), low(Int64), -1.25, bin, -123, 0.5, true,
    curr, DateTimeToSql(Iso8601ToDateTime('2026-12-24T13:14:15')), 'a''b"\?']),
    FormatUtf8('[{"i4":-2147483648,"i8":-9223372036854775808,"f8":-1.25,' +
    '"bin":"%","i2":-123,"f4":0.5,"b":true,"c":-0.0001,' +
    '"ts":"2026-12-24T13:14:15","t":"a''b\"\\?"}]', [bin]));
  curr := 1234567.8901;
  CheckEqual(Json(SQL, [high(integer), high(Int64), 1E300, bin, 0, 0.0, false,
    curr, DateToSql(1899, 12, 31), '']),
    FormatUtf8('[{"i4":2147483647,"i8":9223372036854775807,"f8":1e+300,' +
    '"bin":"%","i2":0,"f4":0,"b":false,"c":1234567.8901,' +
    '"ts":"1899-12-31T00:00:00","t":""}]', [bin]));
  CheckEqual(Json(SQL, [nil, nil, nil, nil, nil, nil, nil, nil, nil, nil]),
    '[{"i4":null,"i8":null,"f8":null,"bin":null,"i2":null,"f4":null,' +
    '"b":null,"c":null,"ts":null,"t":null}]');
  RunArrays;
end;

procedure TTestPostgres.RunTransactions;
var
  conn: TSqlDBPostgresConnection;
  insert: ISqlDBStatement;

  procedure Add(const ids: array of Int64);
  begin
    insert.BindArrayInt(1, ids);
    insert.ExecutePrepared;
    CheckEqual(insert.UpdateCount, length(ids), 'UpdateCount');
  end;

  procedure AddFails(id: Int64; const sqlstate: RawUtf8);
  var
    err: RawUtf8;
  begin
    insert.BindArrayInt(1, [id]);
    err := ErrorFrom(insert.Instance.ExecutePrepared);
    CheckUtf8(PosEx(sqlstate, err) > 0, err);
  end;

  procedure Expect(count, max: integer);
  begin
    CheckEqual(Json('select count(*) as n,max(id) as m from tmp', []),
      FormatUtf8('[{"n":%,"m":%}]', [count, max]));
  end;

begin
  conn := fProps.ThreadSafeConnection as TSqlDBPostgresConnection;
  fProps.ExecuteNoResult('create temp table tmp (id int4 primary key)', []);
  insert := fProps.NewThreadSafeStatementPrepared(
    'insert into tmp select unnest(cast(? as int4[]))', false, true);
  conn.StartTransaction;
  Add([1, 2, 3]);
  conn.Commit;
  Expect(3, 3);
  conn.StartTransaction;
  Add([4, 5]);
  Expect(5, 5);
  conn.Rollback;
  Expect(3, 3);
  // after an error, the server rejects any other statement until Rollback
  conn.StartTransaction;
  Add([6]);
  AddFails(1, ' 23505 '); // unique_violation
  AddFails(7, ' 25P02 '); // in_failed_sql_transaction
  conn.Rollback;
  Add([8]);
  Expect(4, 8);
end;

procedure TTestPostgres.RunPrepared;
const
  SQL = 'select cast(? as int4)';
var
  conn: TSqlDBPostgresConnection;
  first, second: ISqlDBStatement;
  prepared: integer;
begin
  // two statements can use the same SQL at the same time
  first := fProps.NewThreadSafeStatementPrepared(SQL, true, true);
  conn := fProps.ThreadSafeConnection as TSqlDBPostgresConnection;
  prepared := conn.PreparedCount;
  second := fProps.NewThreadSafeStatementPrepared(SQL, true, true);
  first.Bind(1, 10);
  first.ExecutePrepared;
  second.Bind(1, 20);
  second.ExecutePrepared;
  Check(first.Step and second.Step, 'rows');
  CheckEqual(first.ColumnInt(0), 10);
  CheckEqual(second.ColumnInt(0), 20);
  // but the server prepared it only once: the last one is this query
  CheckEqual(Json('select count(*) as n from pg_prepared_statements', []),
    FormatUtf8('[{"n":%}]', [prepared + 1]));
end;

procedure TTestPostgres.RunReconnection;
const
  SQL = 'select cast(? as int4) as i';
var
  kept, terminate: ISqlDBStatement;
  err: RawUtf8;
begin
  fProps.ClearConnectionPool; // so that kept is the first to be prepared
  kept := fProps.NewThreadSafeStatementPrepared(
    'select -cast(? as int4)', true, true);
  CheckEqual(Json(SQL, [1]), '[{"i":1}]');
  terminate := fProps.NewThreadSafeStatementPrepared(
    'select pg_terminate_backend(pg_backend_pid())', true, true);
  Check(ErrorFrom(terminate.Instance.ExecutePrepared) <> '', 'terminated');
  // a new statement opens the connection again, and is prepared again
  CheckEqual(Json(SQL, [2]), '[{"i":2}]');
  // a previous statement should not execute this other SQL
  kept.Bind(1, 3);
  err := ErrorFrom(kept.Instance.ExecutePrepared);
  CheckUtf8(PosEx(' 26000 ', err) > 0, err); // invalid_sql_statement_name
end;

procedure TTestPostgres.Statements;
begin
  RunTransactions;
  RunPrepared;
  RunReconnection;
end;

procedure TTestPostgres.RunPipeline(conn: TSqlDBPostgresConnection);
const
  COUNT = 20;
var
  st: ISqlDBStatement; // to be released before the connection
  stmt: TSqlDBPostgresStatement;
  err: RawUtf8;
  i: integer;

  procedure Send(divisor: integer; delaysec: double);
  begin
    stmt.Bind(1, divisor);
    stmt.Bind(2, delaysec);
    stmt.SendPipelinePrepared;
    conn.SendPipelineSync;
  end;

  procedure Receive(divisor: integer);
  begin
    stmt.GetPipelineResult;
    Check(stmt.Step, 'row');
    CheckEqual(stmt.ColumnInt(0), 1000 div divisor, 'order');
    Check(not stmt.Step, 'single row');
    stmt.ReleaseRows;
    conn.CheckPipelineSync;
  end;

begin
  // should be prepared before EnterPipelineMode
  st := conn.NewStatementPrepared(
    'select 1000 / cast(? as integer) from pg_sleep(?)', true, true);
  stmt := st.Instance as TSqlDBPostgresStatement;
  Check(ErrorFrom(conn.SendPipelineSync) <> '', 'before EnterPipelineMode');
  conn.EnterPipelineMode;
  // results are returned in order, even if one of them is delayed
  for i := 1 to COUNT do
    Send(i, ord(i = 2) * 0.05);
  for i := 1 to COUNT do
    Receive(i);
  // a SQL error is raised for its own statement only
  Send(1, 0);
  Send(0, 0);
  Send(2, 0);
  Receive(1);
  err := ErrorFrom(stmt.GetPipelineResult);
  // check the SQLSTATE, since the text depends on the server language
  CheckUtf8(PosEx(' 22012 ', err) > 0, 'division by zero: ' + err);
  conn.CheckPipelineSync;
  Receive(2);
  // no result comes before Flush - but with the libpq 14-16 fallback
  Send(3, 0);
  Check((neRead in conn.Socket.WaitFor(100, [neRead])) <>
    Assigned(PQ.sendPipelineSync), 'before Flush');
  conn.Flush;
  Check(neRead in conn.Socket.WaitFor(5000, [neRead]), 'after Flush');
  Receive(3);
  conn.ExitPipelineMode;
end;

const
  // RunAsync() special requests - any other value is a divisor
  COMMIT_ERROR = -1;
  TERMINATE_CONNECTION = -2;

procedure TTestPostgres.OnAsync(Statement: TSqlDBPostgresAsyncStatement;
  Context: PtrInt);
begin
  // called from the asynchronous background thread
  if GetCurrentThreadId = MainThreadID then
    Append(fAsyncResult, 'mainthread ');
  if Statement = nil then
    Append(fAsyncResult, [Context, '=error '])
  else if Context < 0 then
    Append(fAsyncResult, [Context, '=done '])
  else if Statement.Step then
    Append(fAsyncResult, [Context, '=', Statement.ColumnInt(0), ' ']);
  dec(fAsyncPending);
  if fAsyncPending = 0 then
    fAsyncDone.SetEvent;
end;

procedure TTestPostgres.RunAsync(async: TSqlDBPostgresAsync);
var
  divide, commit, terminate: TSqlDBPostgresAsyncStatement;

  procedure Execute(const requests: array of integer; const expected: RawUtf8);
  var
    i: PtrInt;
  begin
    fAsyncResult := '';
    fAsyncPending := length(requests);
    async.Lock;
    try
      for i := 0 to high(requests) do
        case requests[i] of
          COMMIT_ERROR:
            commit.ExecuteAsync(COMMIT_ERROR, OnAsync);
          TERMINATE_CONNECTION:
            terminate.ExecuteAsync(TERMINATE_CONNECTION, OnAsync);
        else
          begin
            divide.Bind(1, requests[i]);
            divide.ExecuteAsync(requests[i], OnAsync);
          end;
        end;
    finally
      async.UnLock;
    end;
    Check(fAsyncDone.WaitFor(5000), 'async timeout');
    CheckEqual(fAsyncResult, expected);
  end;

begin
  divide := async.Prepare('select 1000 / cast(? as integer)',
    true, [asoForcePipelineSync]);
  commit := async.Prepare('do $$ begin create temp table t ' +
    '(i integer unique deferrable initially deferred); ' +
    'insert into t values (1), (1); end $$', false, [asoForcePipelineSync]);
  terminate := async.Prepare('select pg_terminate_backend(pg_backend_pid())',
    true, [asoForcePipelineSync]);
  // a SQL error is notified to its own request only
  Execute([1, 0, 4], '1=1000 0=error 4=250 ');
  // also when it comes from the final commit of its implicit transaction
  Execute([5, COMMIT_ERROR, 8], '5=200 -1=error 8=125 ');
  // nothing remains on the connection for the next requests
  Execute([10, 20], '10=100 20=50 ');
  // all requests are notified, in any order, once the connection is lost
  Execute([TERMINATE_CONNECTION, TERMINATE_CONNECTION], '-2=error -2=error ');
  Execute([1], '1=error ');
  Check(async.Connection.Socket = nil, 'disconnected');
  // a new statement should not replace the SQL of the previous ones
  try
    async.Prepare('select -cast(? as integer)', true, [asoForcePipelineSync]);
    Check(false, 'Prepare after a lost connection');
  except
    on ESqlDBPostgresAsync do; // the connection is not opened again
  end;
  Execute([1], '1=error ');
end;

procedure TTestPostgres.Pipeline;
var
  props: TSqlDBPostgresConnectionProperties;
  conn: TSqlDBPostgresConnection;
  native: pointer;
begin
  props := TSqlDBPostgresConnectionProperties.Create('', fConnInfo, '', '');
  try
    fAsyncDone := TSynEvent.Create;
    conn := props.NewConnection as TSqlDBPostgresConnection;
    try
      native := @PQ.sendPipelineSync;
      Check(Assigned(native) = (PQ.LibVersion >= 170000), 'libpq 17+');
      RunPipeline(conn);
      RunAsync(props.Async);
      props.ClearConnectionPool; // to be able to connect again
      RunAsync(props.Async);
      if native = nil then
        exit;
      @PQ.sendPipelineSync := nil; // as with libpq 14-16
      try
        RunPipeline(conn);
      finally
        @PQ.sendPipelineSync := native;
      end;
    finally
      conn.Free;
    end;
  finally
    props.Free; // also terminates the asynchronous thread
    FreeAndNil(fAsyncDone);
  end;
end;


end.
