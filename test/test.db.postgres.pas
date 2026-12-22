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
  mormot.core.rtti,
  mormot.core.log,
  mormot.core.test,
  mormot.net.sock,
  mormot.db.sql,
  mormot.db.raw.postgres,
  mormot.db.sql.postgres;

type
  /// regression tests for mormot.db.sql.postgres.pas
  TTestPostgres = class(TSynTestCase)
  protected
    fConnInfo: RawUtf8;
    fAsyncDone: TSynEvent;
    fAsyncPending: integer;
    fAsyncResult: RawUtf8;
    function Prepare: boolean; override;
    function ErrorFrom(const Method: TThreadMethod): RawUtf8;
    procedure RunPipeline(conn: TSqlDBPostgresConnection);
    procedure OnAsync(Statement: TSqlDBPostgresAsyncStatement; Context: PtrInt);
    procedure RunAsync(async: TSqlDBPostgresAsync);
  published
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
