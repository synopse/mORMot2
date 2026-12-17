/// regression tests for the PostgreSQL libpq pipeline
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
// - opt in with --pgpipeline host:port and libpq 14 or later
// - use a dedicated test database via PGDATABASE, PGUSER and libpq defaults
unit test.db.postgres;

interface

{$I ..\src\mormot.defines.inc}

uses
  mormot.core.base,
  mormot.core.os,
  mormot.core.text,
  mormot.core.test,
  mormot.db.sql.postgres;

type
  TTestPostgresPipeline = class(TSynTestCase)
  protected
    fServer: RawUtf8;
    fDone: TSynEvent;
    fCount, fValid: integer;
    function Prepare: boolean; override;
    procedure OnRow(Statement: TSqlDBPostgresAsyncStatement; Context: PtrInt);
  published
    /// a blocked query should not prevent submitting another statement
    procedure SubmitWhileWaiting;
  end;

implementation

function TTestPostgresPipeline.Prepare: boolean;
begin
  result := Executable.Command.Get('pgpipeline', fServer) and
            (fServer <> '');
end;

procedure TTestPostgresPipeline.OnRow(Statement: TSqlDBPostgresAsyncStatement;
  Context: PtrInt);
begin
  inc(fCount);
  if (Statement <> nil) and
     (Context = fCount) and
     Statement.Step and
     (Statement.ColumnInt(0) = Context) and
     not Statement.Step then
    inc(fValid);
  if fCount in [1, 3, 4] then
    fDone.SetEvent;
end;

procedure TTestPostgresPipeline.SubmitWhileWaiting;
var
  db: TSqlDBPostgresConnectionProperties;
  a: TSqlDBPostgresAsync;
  row, blocked: TSqlDBPostgresAsyncStatement;
  key: integer;
  timeout: Int64;
  submitted: boolean;

  function Scalar(const Sql: RawUtf8): integer;
  begin
    result := 0;
    with db.Execute(Sql, []) do
      if Check(Step) then
        result := ColumnInt(0);
  end;

begin
  fCount := 0;
  fValid := 0;
  fDone := nil;
  db := TSqlDBPostgresConnectionProperties.Create(fServer, '', '', '');
  try
    fDone := TSynEvent.Create;
    a := db.Async;
    row := a.Prepare('select cast(? as integer)', true, [asoForcePipelineSync]);
    blocked := a.Prepare('select 2 from pg_advisory_xact_lock(cast(? as integer), 1)',
      true, [asoForcePipelineSync]);
    // keep the second command waiting on the synchronous connection's lock
    key := Scalar('select pg_backend_pid() where ' +
                  'pg_try_advisory_lock(pg_backend_pid(), 1)');
    if not Check(key > 0) then
      exit;
    submitted := false;
    try
      a.Lock;
      try
        row.Bind(1, 1);
        row.ExecuteAsync(1, OnRow);
        blocked.Bind(1, key);
        blocked.ExecuteAsync(2, OnRow);
      finally
        a.Unlock;
      end;
      if not Check(fDone.WaitFor(5000)) then
        exit;
      timeout := GetTickCount64 + 500;
      repeat
        if a.Safe.TryLock then
        try
          CheckEqual(fCount, 1);
          row.Bind(1, 3);
          row.ExecuteAsync(3, OnRow);
          submitted := true;
          break;
        finally
          a.Unlock;
        end;
        SleepHiRes(1);
      until GetTickCount64 >= timeout;
    finally
      CheckEqual(Scalar('select cast(pg_advisory_unlock(pg_backend_pid(), 1)' +
                        ' as integer)'), 1);
    end;
    if Check(submitted, 'submit while waiting') and
       Check(fDone.WaitFor(5000)) then
    begin
      SleepHiRes(20); // let the reader go idle before the next submission
      a.Lock;
      try
        row.Bind(1, 4);
        row.ExecuteAsync(4, OnRow);
      finally
        a.Unlock;
      end;
      if not Check(fDone.WaitFor(5000)) then
        exit;
      a.Lock;
      try
        CheckEqual(fCount, 4);
        CheckEqual(fValid, 4);
      finally
        a.Unlock;
      end;
    end;
  finally
    db.Free;
    fDone.Free;
  end;
end;

end.
