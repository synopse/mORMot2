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
    function Prepare: boolean; override;
    function ErrorFrom(const Method: TThreadMethod): RawUtf8;
    procedure RunPipeline(conn: TSqlDBPostgresConnection);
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
  Check(PQ.getResult(conn.Direct) = nil, 'end of the failed statement');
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

procedure TTestPostgres.Pipeline;
var
  props: TSqlDBPostgresConnectionProperties;
  conn: TSqlDBPostgresConnection;
  native: pointer;
begin
  props := TSqlDBPostgresConnectionProperties.Create('', fConnInfo, '', '');
  try
    conn := props.NewConnection as TSqlDBPostgresConnection;
    try
      native := @PQ.sendPipelineSync;
      Check(Assigned(native) = (PQ.LibVersion >= 170000), 'libpq 17+');
      RunPipeline(conn);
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
    props.Free;
  end;
end;


end.
