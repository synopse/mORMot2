/// regression tests for basic ORM classes
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
unit test.orm.core;

interface

{$I ..\src\mormot.defines.inc}

uses
  sysutils,
  {$ifndef FPC}
  typinfo, // to avoid Delphi inlining problems
  {$endif FPC}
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
  mormot.core.log,
  mormot.core.mustache,
  mormot.core.test,
  {$ifdef ORMGENERICS} // not supported on oldest compilers (e.g. < Delphi XE8)
  mormot.core.collections,
  {$endif ORMGENERICS}
  mormot.db.core,
  mormot.db.nosql.bson,
  mormot.net.http,
  mormot.orm.base,
  mormot.orm.core,
  mormot.orm.rest,
  mormot.soa.core,
  mormot.rest.core,
  mormot.rest.client,
  mormot.rest.server,
  mormot.rest.memserver,
  test.core.data;

type
  /// common ancestor for tables with digitally signed RawUtf8 content
  // - content is signed according to a specific User Name and the digital
  // signature date and time
  // - internally uses the very secure SHA-256 hashing algorithm for performing
  // the digital signature
  TOrmSigned = class(TOrm)
  protected
    /// time and date of signature
    fSignatureTime: TTimeLog;
    /// hashed signature
    fSignature: RawUtf8;
    function ComputeSignature(const UserName, Content: RawByteString): RawUtf8;
  public
    /// time and date of signature
    // - if the signature is invalid, this field will contain numerical 1 value
    // - this property is defined here to allow inherited to just declared the name
    // in its published section:
    // ! property SignatureTime;
    property SignatureTime: TTimeLog
      read fSignatureTime write fSignatureTime;
    /// as the Content of this record is added to the database,
    // its value is hashed and stored as 'UserName/03A35C92....' into this property
    // - secured SHA-256 hashing is used internally
    // - digital signature is allowed only once: this property is written only once
    // - this property is defined here to allow inherited to just declared the name
    // in its published section:
    // ! property Signature;
    property Signature: RawUtf8
      read fSignature write fSignature;
  public
    /// use this procedure to sign the supplied Content of this record for a
    // specified UserName, with the current Date and Time
    // - SHA-256 hashing is used internally
    // - returns true if signed successfully (not already signed)
    function SetAndSignContent(const UserName: RawUtf8; const Content:
      RawByteString; ForcedSignatureTime: Int64 = 0): boolean;
    /// returns true if this record content is correct according to the
    // stored digital Signature
    function CheckSignature(const Content: RawByteString): boolean;
    /// retrieve the UserName who digitally signed this record
    // - returns '' if was not digitally signed
    function SignedBy: RawUtf8;
    /// reset the stored digital signature
    // - SetAndSignContent() can be called after this method
    procedure UnSign;
  end;

  /// base ORM class, which will have creation and modification timestamp fields
  TOrmTimed = class(TOrm)
  protected
    fCreated: TCreateTime;
    fModified: TModTime;
  published
    /// will be filled by the ORM when this item will be created in the database
    property Created: TCreateTime
      read fCreated write fCreated;
    /// will be filled by the ORM each time this item will be written in the database
    property Modified: TModTime
      read fModified write fModified;
  end;



type
  /// this test case will test some generic classes
  // defined and implemented in the mormot.orm.core.pas unit
  TTestOrmCore = class(TSynTestCase)
  protected
    procedure DoUniqueUpdate;
    procedure DoReloadBinary;
  published
    /// test the TOrm class
    // - especially SQL auto generation, or JSON export/import
    procedure _TOrm;
    /// test the digital signature of records
    procedure _TOrmSigned;
    /// test the TOrmModel class
    procedure _TOrmModel;
    /// test a full in-memory server
    // - use ExportServerGlobalLibraryRequest/TRestClientLibraryRequest for communication
    // - without any SQLite3 engine linked
    procedure _TRestServerFullMemory;
    /// exercise bulk DELETE batches and sequential fallback
    procedure _BulkBatchDelete;
  end;

implementation  

type
  TOrmBatchDelete = class(TOrm)
  protected
    fName: RawUtf8;
  published
    property Name: RawUtf8 read fName write fName stored AS_UNIQUE;
  end;

  TOrmUniqueUpdate = class(TOrm)
  protected
    fCode: integer;
    fName: RawUtf8;
  published
    property Code: integer
      read fCode write fCode stored AS_UNIQUE;
    property Name: RawUtf8
      read fName write fName stored AS_UNIQUE;
  end;

  TOrmJson = class(TOrm)
  protected
    fJson: RawJson;
  published
    property Json: RawJson
      read fJson write fJson;
  end;

  TOrmNullable = class(TOrm)
  protected
    fRate: TNullableFloat;
  published
    property Rate: TNullableFloat
      read fRate write fRate;
  end;

{ TTestOrmCore }

procedure TTestOrmCore._TOrmModel;
var
  M: TOrmModel;
  U: TRestServerUri;
begin
  M := TOrmModel.Create([TOrmTest, TOrmJson]);
  try
    Check(M['Test'] <> nil);
    Check(M['Test2'] = nil);
    Check(M['TEST'] = TOrmTest);
    Check(M['Json'] = TOrmJSON);
  finally
    M.Free;
  end;
  Check(U.Uri = '');
  U.Uri := 'addr:port/root';
  Check(U.Address = 'addr');
  Check(U.Port = 'port');
  Check(U.Root = 'root');
  U.Uri := 'addr:port';
  Check(U.Address = 'addr');
  Check(U.Port = 'port');
  Check(U.Root = '');
  U.Uri := 'addr/root';
  Check(U.Address = 'addr');
  Check(U.Port = '');
  Check(U.Root = 'root');
  U.Uri := 'addr';
  Check(U.Address = 'addr');
  Check(U.Port = '');
  Check(U.Root = '');
end;

procedure TTestOrmCore._BulkBatchDelete;
var
  Model: TOrmModel;
  Server: TRestServerFullMemory;
  Rec: TOrmBatchDelete;
  Batch: TRestBatch;
  IDs: TIDDynArray;
  i: integer;
  bak: boolean;
  call: TRestUriParams;
begin
  Model := TOrmModel.Create([TOrmBatchDelete]);
  try
    Server := TRestServerFullMemory.Create(Model);
    try
      Check(rsoNoTableURI in Server.Options, 'remote ORM disabled by default');
      call.Init('root/BatchDelete', 'GET', '', '');
      Server.Uri(call);
      CheckEqual(call.OutStatus, HTTP_BADREQUEST);
      call.Init('root', 'GET', '', 'select ID from BatchDelete');
      Server.Uri(call);
      CheckEqual(call.OutStatus, HTTP_BADREQUEST);
      call.Init('root/batch', 'POST', '', '[]');
      Server.Uri(call);
      CheckEqual(call.OutStatus, HTTP_BADREQUEST);
      call.Init('root/timestamp', 'GET', '', '');
      Server.Uri(call);
      CheckEqual(call.OutStatus, HTTP_SUCCESS);
      CheckEqual(call.OutInternalState, 0);
      Rec := TOrmBatchDelete.Create;
      try
        for i := 1 to 128 do
        begin
          Rec.Name := Int32ToUtf8(i);
          CheckEqual(Server.Orm.Add(Rec, true), i);
        end;
        // two transaction chunks; reverse batch order; reuse a UNIQUE value
        Batch := TRestBatch.Create(Server.Orm, TOrmBatchDelete, 23);
        try
          for i := 64 downto 25 do
            Check(Batch.Delete(i) >= 0);
          Rec.Name := '64';
          Check(Batch.Add(Rec, true, false, ALL_FIELDS) >= 0);
          CheckEqual(Server.Orm.BatchSend(Batch, IDs), HTTP_SUCCESS);
          CheckEqual(length(IDs), 41);
          for i := 0 to 39 do
            CheckEqual(IDs[i], HTTP_SUCCESS);
          CheckEqual(IDs[40], 129);
        finally
          Batch.Free;
        end;
        CheckEqual(Server.Orm.TableRowCount(TOrmBatchDelete), 89);
        for i := 1 to 128 do
          Check(Server.Orm.MemberExists(TOrmBatchDelete, i) =
            ((i < 25) or (i > 64)));
        Check(Server.Orm.Retrieve(129, Rec));
        CheckEqual(Rec.Name, '64');
        // repeated or absent IDs are not silently deduplicated
        Batch := TRestBatch.Create(Server.Orm, TOrmBatchDelete, 100);
        try
          for i := 1 to 18 do
            Check(Batch.Delete(i) >= 0);
          Check(Batch.Delete(1) >= 0);
          Check(Batch.Delete(9999) >= 0);
          Check(Batch.Delete(19) >= 0);
          CheckEqual(Server.Orm.BatchSend(Batch, IDs), HTTP_SUCCESS);
          CheckEqual(length(IDs), 21);
          for i := 0 to 17 do
            CheckEqual(IDs[i], HTTP_SUCCESS);
          CheckEqual(IDs[18], HTTP_NOTMODIFIED);
          CheckEqual(IDs[19], HTTP_NOTMODIFIED);
          CheckEqual(IDs[20], HTTP_SUCCESS);
        finally
          Batch.Free;
        end;
        CheckEqual(Server.Orm.TableRowCount(TOrmBatchDelete), 70);
        // native rollback-on-error stops at the failure (no native undo log)
        Batch := TRestBatch.Create(Server.Orm, TOrmBatchDelete, 100,
          [boExtendedJson, boRollbackOnError]);
        try
          for i := 80 to 96 do
            Check(Batch.Delete(i) >= 0);
          Check(Batch.Delete(9999) >= 0);
          Check(Batch.Delete(97) >= 0);
          bak := TSynLog.Family.ExceptionIgnoreCurrentThread;
          TSynLog.Family.ExceptionIgnoreCurrentThread := true;
          try
            Check(Server.Orm.BatchSend(Batch, IDs) <> HTTP_SUCCESS);
          finally
            TSynLog.Family.ExceptionIgnoreCurrentThread := bak;
          end;
        finally
          Batch.Free;
        end;
        for i := 80 to 96 do
          Check(not Server.Orm.MemberExists(TOrmBatchDelete, i));
        Check(Server.Orm.MemberExists(TOrmBatchDelete, 97));
        CheckEqual(Server.Orm.TableRowCount(TOrmBatchDelete), 53);
        // sparse, scattered deletions must use the shared index map
        for i := 130 to 1130 do
        begin
          Rec.Name := Int32ToUtf8(i);
          CheckEqual(Server.Orm.Add(Rec, true), i);
        end;
        Batch := TRestBatch.Create(Server.Orm, TOrmBatchDelete, 100);
        try
          for i := 0 to 31 do
            Check(Batch.Delete(130 + i * 3) >= 0);
          CheckEqual(Server.Orm.BatchSend(Batch, IDs), HTTP_SUCCESS);
          CheckEqual(length(IDs), 32);
          for i := 0 to 31 do
            CheckEqual(IDs[i], HTTP_SUCCESS);
        finally
          Batch.Free;
        end;
        CheckEqual(Server.Orm.TableRowCount(TOrmBatchDelete), 1022);
        for i := 130 to 1130 do
          if (i <= 223) and
             ((i - 130) mod 3 = 0) then
            Check(not Server.Orm.MemberExists(TOrmBatchDelete, i))
          else
          begin
            Check(Server.Orm.Retrieve(i, Rec));
            CheckEqual(Rec.Name, Int32ToUtf8(i));
          end;
        // check every deleted UNIQUE key can be reused
        for i := 0 to 31 do
        begin
          Rec.Name := Int32ToUtf8(130 + i * 3);
          CheckEqual(Server.Orm.Add(Rec, true), 1131 + i);
        end;
      finally
        Rec.Free;
      end;
    finally
      Server.Free;
    end;
  finally
    Model.Free;
  end;
end;

procedure TTestOrmCore.DoUniqueUpdate;
const
  MAX = 1000; // enough for some hash collisions
var
  server: TRestServerFullMemory;
  rec: TOrmUniqueUpdate;
  batch: TRestBatch;
  ids: TIDDynArray;
  i: integer;

  procedure CheckRow(id, code: integer; const name: RawUtf8);
  begin
    Check(server.Orm.Retrieve('Code=?', [], [code], rec), 'code');
    CheckEqual(rec.IDValue, id);
    Check(server.Orm.Retrieve('Name=?', [], [name], rec), 'name');
    CheckEqual(rec.IDValue, id);
    CheckEqual(rec.Code, code);
    CheckEqual(rec.Name, name);
  end;

begin
  server := TRestServerFullMemory.CreateWithOwnModel([TOrmUniqueUpdate]);
  try
    rec := TOrmUniqueUpdate.Create;
    try
      for i := 1 to MAX do
      begin
        rec.Code := i;
        rec.Name := Make(['old', i]);
        CheckEqual(server.Orm.Add(rec, true), i);
      end;
      // update one or both UNIQUE fields
      for i := 1 to MAX do
      begin
        Check(server.Orm.Retrieve(i, rec));
        rec.Name := Make(['new', i]);
        if i and 1 = 0 then
          Check(server.Orm.Update(rec, 'Name'))
        else
        begin
          rec.Code := i + MAX;
          Check(server.Orm.Update(rec));
        end;
      end;
      batch := TRestBatch.Create(server.Orm, TOrmUniqueUpdate, 100);
      try
        for i := 1 to 100 do
        begin
          rec.IDValue := i;
          rec.Code := i + MAX * 2;
          Check(batch.Update(rec, 'Code') >= 0);
        end;
        CheckEqual(server.Orm.BatchSend(batch, ids), HTTP_SUCCESS);
      finally
        batch.Free;
      end;
      for i := 1 to MAX do
      begin
        if i <= 100 then
          CheckRow(i, i + MAX * 2, Make(['new', i]))
        else
          CheckRow(i, i + (i and 1) * MAX, Make(['new', i]));
        Check(not server.Orm.Retrieve('Name=?', [], [Make(['old', i])], rec));
      end;
      // a rejected update should leave both fields untouched
      Check(server.Orm.Retrieve(7, rec));
      rec.Code := 0;
      rec.Name := 'new8';
      Check(not server.Orm.Update(rec), 'duplicate');
      CheckRow(7, 7 + MAX * 2, 'new7');
      CheckRow(8, 8 + MAX * 2, 'new8');
      Check(not server.Orm.Retrieve('Code=?', [], [0], rec));
      // only the previous values could be added
      rec.Code := 0;
      rec.Name := 'new7';
      Check(server.Orm.Add(rec, true) <= 0, 'new7');
      rec.Name := 'old7';
      CheckEqual(server.Orm.Add(rec, true), MAX + 1);
      CheckRow(MAX + 1, 0, 'old7');
      // the updated rows could be deleted
      for i := 1 to MAX do
        Check(server.Orm.Delete(TOrmUniqueUpdate, i));
      CheckEqual(server.Orm.TableRowCount(TOrmUniqueUpdate), 1);
      CheckRow(MAX + 1, 0, 'old7');
      // more than 65535 rows, i.e. with 32-bit indexes in the hash tables
      for i := 1 to 66000 do
      begin
        rec.Code := i;
        rec.Name := Make(['old', i + MAX]);
        CheckEqual(server.Orm.Add(rec, true), MAX + 1 + i);
      end;
      for i := 65901 to 66000 do
      begin
        rec.IDValue := MAX + 1 + i;
        rec.Name := Make(['new', i]);
        Check(server.Orm.Update(rec, 'Name'));
      end;
      for i := 65901 to 66000 do
        CheckRow(MAX + 1 + i, i, Make(['new', i]));
    finally
      rec.Free;
    end;
  finally
    server.Free;
  end;
end;

procedure TTestOrmCore.DoReloadBinary;

  function Reload(const ids: array of TID): Int64;
  var
    model: TOrmModel;
    server: TRestServerFullMemory;
    rec: TOrmUniqueUpdate;
    fn: TFileName;
    i: PtrInt;
  begin
    fn := WorkDir + 'fullmemids.data';
    DeleteFile(fn);
    model := TOrmModel.Create([TOrmUniqueUpdate]);
    rec := TOrmUniqueUpdate.Create;
    try
      server := TRestServerFullMemory.Create(model, fn, {binary=}true);
      try
        for i := 0 to high(ids) do
        begin
          rec.IDValue := ids[i];
          rec.Code := i;
          rec.Name := Make(['name', i]);
          CheckEqual(server.Orm.Add(rec, true, {forceid=}true), ids[i]);
        end;
      finally
        server.Free; // write the file
      end;
      result := FileSize(fn);
      server := TRestServerFullMemory.Create(model, fn, {binary=}true);
      try
        CheckEqual(server.Orm.TableRowCount(TOrmUniqueUpdate), length(ids));
        for i := 0 to high(ids) do
          if Check(server.Orm.Retrieve(ids[i], rec), 'reload') then
            CheckEqual(rec.Code, i);
      finally
        server.Free;
      end;
    finally
      rec.Free;
      model.Free;
      DeleteFile(fn);
    end;
  end;

var
  ids: TIDDynArray;
  size: Int64;
  i: PtrInt;
begin
  // e.g. once a large range of rows has been deleted
  SetLength(ids, 100);
  for i := 0 to high(ids) do
    ids[i] := i + 1;
  size := Reload(ids);
  for i := 50 to high(ids) do
    inc(ids[i], 100000);
  Reload(ids);
  Reload([1, 2, 70000, 70001, 70002, High(integer)]);
  // some IDs between High(integer) and High(cardinal), sorted or not
  for i := 50 to high(ids) do
    inc(ids[i], 2400000000);
  Reload(ids);
  ids[0] := High(cardinal);
  Reload(ids);
  // IDs with only large gaps do not need more space
  for i := 0 to high(ids) do
    ids[i] := (i + 1) * 100000;
  Check(Reload(ids) < size + 32, 'gaps');
end;

procedure TTestOrmCore._TRestServerFullMemory;
var
  Model: TOrmModel;
  Server: TRestServerFullMemory;
  {$ifdef MSWINDOWS2}
  Client: TRestClientUriMessage;
  {$else}
  // Under Linux, no windows message loop : URIDll will be used
  Client: TRestClientUri;
  {$endif MSWINDOWS2}
  R: TOrmTest;
  Batch: TRestBatch;
  IDs: TIDDynArray;
  i, j, n: integer;
  dummy, s: RawUtf8;

  procedure CheckVariantWith(const V: Variant; i, offset: Integer);
  var
    b1, b2: RawByteString;
  begin
    Check(V.ID = i);
    Check(V.Int = i);
    Check(V.Test = Int32ToUtf8(i));
    Check(V.Ansi = V.Test);
    Check(V.Unicode = V.Test);
    Check(V.ValFloat = i * 2.5);
    Check(V.ValWord = i + offset);
    Check(V.ValDate = i + 30000);
    VariantToRawByteString(V.Data, b1);
    VariantToRawByteString(V.Test, b2);
    Check(b1 = b2);
    Check(DocVariantType.IsOfType(V.ValVariant));
    Check(VariantSaveJson(V.ValVariant) = '{"id":' + V.Test + '}');
  end;

var
  readonly: boolean;
  docs: variant;
  T: TOrmTable;
  c: PtrInt;
  json: RawUtf8;
  options: TRestServerOptions;
  {$ifdef ORMGENERICS}
  List: IList<TOrmTest>;
  {$endif ORMGENERICS}
begin
  Model := TOrmModel.Create([TOrmTest]);
  options := RestServerOptionsDefault;
  exclude(RestServerOptionsDefault, rsoNoTableURI); // tests expects remote access
  try
    DeleteFile(WorkDir + 'fullmem.data');
    Check(not FileExists(WorkDir + 'fullmem.data'));
    Server := TRestServerFullMemory.Create(Model, WorkDir + 'fullmem.data', true, true);
    try
      Server.{$ifdef PUREMORMOT2}Server.{$endif}CreateMissingTables;
      {$ifdef MSWINDOWS2}
      Check(Server.ExportServerMessage('fullmem'));
      Client := TRestClientUriMessage.Create(Model, 'fullmem', 'fullmemclient', 1000);
      {$else}
      Server.ExportServerGlobalLibraryRequest;
      Client := TRestClientLibraryRequest.Create(Model, LibraryRequest);
      {$endif MSWINDOWS2}
      try
        Client.Client.ForceBlobTransfert := true;
        Check(Client.ServerTimestampSynchronize);
        Check(Client.SetUser('User', 'synopse'));
        // append some content within a transaction
        Client.Orm.TransactionBegin(TOrmTest);
        R := TOrmTest.Create;
        try
          for i := 1 to 99 do
          begin
            R.FillWith(i);
            Check(Client.Orm.Add(R, true) = i);
          end;
          Client.Orm.Commit;
          Check(Client.Client.BatchStart(TOrmTest, 1000));
          for i := 100 to 9999 do
          begin
            R.FillWith(i);
            Check(Client.Client.BatchAdd(R, true, false, ALL_FIELDS) = i - 100);
          end;
          CheckEqual(Client.Client.BatchSend(IDs), HTTP_SUCCESS);
          Check(Length(IDs) = 9900);
          // validate database to file flush
          Check(not FileExists(WorkDir + 'fullmem.data'));
          Check(Client.CallBackPut('Flush', '', dummy) = HTTP_SUCCESS);
          Check(FileExists(WorkDir + 'fullmem.data'));
          // check that we can retrieve data from ORM or SQL methods
          Check(Client.Orm.Retrieve(200, R));
          R.CheckWith(self, 200);
          c := 0;
          json := Server.Orm.ExecuteJson([TOrmTest], 'select id from test', false, @c);
          CheckHash(json, $B3C0E823, 'id');
          Check(c = 9999);
          c := 0;
          json := Server.Orm.ExecuteJson([TOrmTest], 'select * from test limit 2', false, @c);
          CheckHash(json, $D25F059C, '* 2');
          Check(c = 2);
          c := 0;
          json := Server.Orm.ExecuteJson([TOrmTest], 'select rowid from test limit 2', false, @c);
          CheckHash(json, $CBE157EF, 'rowid 2');
          Check(c = 2);
          c := 0;
          json := Server.Orm.ExecuteJson([TOrmTest], 'select id from test limit 2', false, @c);
          CheckHash(json, $CBE157EF, 'id 2');
          Check(c = 2);
          c := 0;
          json := Server.Orm.ExecuteJson(
            [TOrmTest], 'select * from test where id=:(200):', false, @c);
          CheckHash(json, $17EA83E8, 'id');
          Check(c = 1);
          R.ClearProperties;
          R.FillFrom(pointer(json));
          R.CheckWith(self, 200, 0, {blob=}false);
          json := Server.Orm.ExecuteJson(
            [TOrmTest], 'select * from test where id<=:(200):', false, @c);
          CheckHash(json, $6BF2723A, 'id');
          Check(c = 200);
          json := Client.Orm.RetrieveListJson(TOrmTest, 'Int>?', [200]);
          CheckHash(json, $0B45C53B, 'id');
          json := Client.Orm.RetrieveListJson(TOrmTest, 'Test<>?', ['10'], 'ID');
          CheckHash(json, $53959B0E, 'id');
        finally
          R.Free;
        end;
      finally
        Client.Free;
      end;
    finally
      Server.Free;
    end;
    Server := TRestServerFullMemory.Create(Model, WorkDir + 'fullmem.data', true, true);
    try
      Server.Server.CreateMissingTables;
      {$ifdef MSWINDOWS2}
      Check(Server.ExportServerMessage('fullmem'));
      Client := TRestClientUriMessage.Create(Model, 'fullmem', 'fullmemclient', 1000);
      {$else}
      Server.ExportServerGlobalLibraryRequest;
      Client := TRestClientLibraryRequest.Create(Model, LibraryRequest);
      {$endif MSWINDOWS2}
      try
        Client.Client.ForceBlobTransfert := true;
        Check(Client.ServerTimestampSynchronize);
        Check(Client.SetUser('User', 'synopse'));
        // validate ORM read access
        R := TOrmTest.CreateAndFillPrepare(Client.Orm, '', '*');
        try
          Check((R.FillTable <> nil) and (R.FillTable.RowCount = 9999));
          i := 0;
          while R.FillOne do
          begin
            inc(i);
            R.CheckWith(self, i);
          end;
          Check(i = 9999);
          for i := 1 to 9999 do
          begin
            Check(R.FillRow(i));
            R.CheckWith(self, i);
          end;
          for i := 1 to 20000 do
          begin
            j := Random32(9999) + 1;
            Check(R.FillRow(j));
            R.CheckWith(self, j);
          end;
        finally
          R.Free;
        end;
        {$ifdef ORMGENERICS}
        Check(Client.Orm.RetrieveIList(TOrmTest, List, '*'));
        if Check(List <> nil) then
        begin
          Check(List.Count = 9999);
          for R in List do
            R.CheckWith(self, R.IDValue);
          for i := 0 to List.Count - 1 do
          begin
            R := List[i];
            R.CheckWith(self, i + 1);
          end;
          // List := nil; // not mandatory
        end;
        {$endif ORMGENERICS}
        for readonly := false to true do
        begin
          T := Client.Orm.MultiFieldValues(TOrmTest, '*');
          if CheckFailed(T <> nil) then
            Continue;
          Check(T.RowCount = 9999);
          T.ToDocVariant(docs, readonly);
          with DocVariantData(docs)^ do
            for j := 0 to Count - 1 do
              CheckVariantWith(Values[j], j + 1, 0);
          T.Free;
        end;
        dummy := TSynMustache.Parse(
          '{{#items}}'#13#10'{{Int}}={{Test}}'#13#10'{{/items}}').
          Render(Client.Orm.RetrieveDocVariantArray(TOrmTest, 'items', 'Int,Test'));
        check(IdemPChar(pointer(dummy), '1=1'#13#10'2=2'#13#10'3=3'#13#10'4=4'));
        CheckHash(dummy, $BC89CA72);
        // validate ORM write methods
        Check(Client.Orm.UpdateField(TOrmTest, 100, 'ValWord', [100 + 10]),
          'update one field of a given record');
        R := TOrmTest.Create(Client.Orm, 100);
        try
          R.CheckWith(self, 100, 10);
        finally
          R.Free;
        end;
        s := Client.Orm.OneFieldValues(TOrmTest, 'Test', 'ValWord=:(110):');
        Check(s = '100,110');
        Check(Client.Orm.UpdateField(TOrmTest, 100, 'ValWord', [100]));
        R := TOrmTest.Create(Client.Orm, 100);
        try
          R.CheckWith(self, 100);
        finally
          R.Free;
        end;
        s := Client.Orm.OneFieldValues(TOrmTest, 'Test',
          FormatSql('ValWord=?', [], [110]));
        Check(s = '110');
        Check(Client.Orm.UpdateField(TOrmTest,
          'Unicode', ['110'],
          'ValWord', [120]), 'update one field of a given record');
        R := TOrmTest.Create(Client.Orm, 110);
        try
          R.CheckWith(self, 110, 10);
          Batch := TRestBatch.Create(Server.Orm, TOrmTest, 30);
          try
            for i := 10000 to 10099 do
            begin
              R.FillWith(i);
              Check(Batch.Add(R, true, false, ALL_FIELDS) = i - 10000);
            end;
            Check(Server.Orm.BatchSend(Batch, IDs) = HTTP_SUCCESS);
          finally
            Batch.Free;
          end;
        finally
          R.Free;
        end;
        Check(Length(IDs) = 100);
        R := TOrmTest.CreateAndFillPrepare(Server.Orm, '', '*');
        try
          i := 0;
          while R.FillOne do
          begin
            inc(i);
            if i = 110 then
              R.CheckWith(self, i, 10)
            else
              R.CheckWith(self, i);
            if (i = 200) or (i = 300) then
            begin
              R.FillWith(R.ID + 10);
              Check(Client.Orm.Update(R, 'ValWord,ValDate'), '2 fields update');
            end;
          end;
          Check(i = 10099);
        finally
          R.Free;
        end;
        // note: SELECT .. IN ... is implemented via a TDocVariant
        R := TOrmTest.CreateAndFillPrepare(
          Client.Orm, [200, 300], 'ValWord,ValDate,ID');
        try
          i := 0;
          while R.FillOne do
          begin
            inc(i);
            Check(R.ID >= 200);
            R.FillWith(R.ID + 10);
            Check(Client.Orm.Update(R, 'ValWord,ValDate'), '2 fields update');
          end;
          Check(i = 2);
        finally
          R.Free;
        end;
        n := 20000;
        R := TOrmTest.Create;
        try
          for i := 10100 to n do
          begin
            R.FillWith(i);
            Check(Server.Orm.AddWithBlobs(R, false) = i);
          end;
        finally
          R.Free;
        end;
        CheckEqual(Server.Orm.TableRowCount(TOrmTest), n);
        for i := 1 to n do
          if i and 511 = 0 then
          begin
            Check(Client.Orm.Delete(TOrmTest, i));
            dec(n);
          end;
        CheckEqual(Client.Orm.TableRowCount(TOrmTest), n);
        for i := 1 to n do
          Check(Server.Orm.MemberExists(TOrmTest, i) = (i and 511 <> 0));
        R := TOrmTest.CreateAndFillPrepare(Server.Orm, '', '*');
        try
          i := 0;
          while R.FillOne do
          begin
            inc(i);
            if i and 511 = 0 then
              inc(i);
            if i = 110 then
              R.CheckWith(self, i, 10)
            else if (i = 200) or (i = 300) then
            begin
              Check(R.Int = i);
              Check(R.Test = Int32ToUtf8(i));
              Check(R.ValFloat = i * 2.5);
              Check(R.ValWord = i + 10);
              Check(R.ValDate = i + 30010);
            end
            else
              R.CheckWith(self, i);
          end;
          Check(i = 20000);
        finally
          R.Free;
        end;
      finally
        Client.Free;
      end;
    finally
      Server.Free;
    end;
  finally
    RestServerOptionsDefault := options;
    Model.Free;
  end;
  DoUniqueUpdate;
  DoReloadBinary;
end;

procedure TTestOrmCore._TOrm;

  procedure MarkedRows;
  var
    t: TOrmTableJson;
    bits: cardinal;
  begin
    t := TOrmTableJson.Create('',
      '[{"ID":1,"Name":"a"},{"ID":2,"Name":"blue"},{"ID":3,"Name":"red"}]');
    try
      bits := 1 shl 2; // only the last row is marked
      t.SortBitsFirst(bits);
      CheckEqual(bits, 1);
      CheckEqual(Join([t.GetU(1, 0), ' ', t.GetU(2, 0), ' ', t.GetU(3, 0)]),
        '3 1 2');
      CheckEqual(Join([t.GetU(1, 1), ' ', t.GetU(2, 1), ' ', t.GetU(3, 1)]),
        'red a blue');
      Check(t.DeleteRow(1));
      CheckEqual(Join([t.GetU(1, 0), ' ', t.GetU(2, 0)]), '1 2');
      CheckEqual(Join([t.GetU(1, 1), ' ', t.GetU(2, 1)]), 'a blue');
    finally
      t.Free;
    end;
  end;

const
  WITH_READ: array[0 .. 4] of RawUtf8 = (
    'with t as (select 1) select "last update",[a insert b],updated_at from t',
    'with t as (select id as replace from t2) select * from t',
    'with t as (select 1) select replace (a,'' update '',''''''insert'')from t',
    'with t as (select 1) /* delete from t */ select * from t ',
    'with t as (select 1) select * from t -- insert into t'#10'limit 1');
  WITH_WRITE: array[0 .. 7] of RawUtf8 = (
    'with t as ('#10'  select id from t2'#10')'#10'update toto set a=1',
    'with t as (select 1)insert into toto select * from t',
    'with t as (select 1)/**/delete from toto',
    'with t as (select 1) -- '''#10'update toto set a=1 -- ''',
    'with t as (select 1) insert/**/into toto select * from t',
    'with t as (select 1) update"toto"set a=1',
    'with t as (select 1) replace into toto select * from t',
    'with t as (select 1) select ''');

  procedure NullableFloats;
  var
    rec: TOrmNullable;
    d: double;

    procedure Load(const rate: RawUtf8);
    var
      json: RawUtf8;
    begin
      json := Join(['{"Rate":', rate, '}']);
      rec.FillFrom(json);
      CheckUtf8(NullableFloatToValue(rec.Rate, d) = (rate <> 'null'), rate);
    end;

  begin
    rec := TOrmNullable.Create;
    try
      Load('0.5');
      Check(d = 0.5);
      Load('-3');
      Check(d = -3);
      Load('3.1415926535'); // more than the 4 decimals of a currency
      CheckSame(d, 3.1415926535);
      Load('1.5E-12');
      CheckSame(d * 1E12, 1.5);
      Load('null');
      Check(NullableFloatIsEmptyOrNull(rec.Rate));
    finally
      rec.Free;
    end;
  end;

var
  i: PtrInt;
  P: PRttiProp;
  s, s1, s2: RawUtf8;
  wa: WinAnsiString;
  M: TOrmModel;
  T, T2: TOrmTest;
  J: TOrmJson;
  pi: TOrmPropInfo;
  s3: RawUtf8;
  bin: RawByteString;
  valid: boolean;
  obj, v: Variant;
  cache: TOrmCacheTableDynArray;
begin
  Check(IsSqlReserved('in'));
  Check(IsSqlReserved('iF'));
  Check(IsSqlReserved('TO'));
  Check(not IsSqlReserved('inz'));
  Check(not IsSqlReserved('iz'));
  Check(not IsSqlReserved('TOo'));
  Check(IsSQLiteReserved('in'));
  Check(IsSQLiteReserved('iF'));
  Check(IsSQLiteReserved('TO'));
  Check(not IsSQLiteReserved('inz'));
  Check(not IsSQLiteReserved('iz'));
  Check(not IsSQLiteReserved('TOo'));
  for i := 0 to high(SQL_KEYWORDS) do
  begin
    s := SQL_KEYWORDS[i];
    Check(IsSqlReserved(s));
    Check(IsSqliteReserved(s));
    LowerCaseSelf(s);
    Check(IsSqlReserved(s));
    Check(IsSqliteReserved(s));
    Append(s, 'u');
    Check(not IsSqlReserved(s));
    Check(not IsSqliteReserved(s));
  end;
  for i := 0 to high(SQLITE_KEYWORDS) do
  begin
    s := SQLITE_KEYWORDS[i];
    Check(IsSqliteReserved(s));
    LowerCaseSelf(s);
    Check(IsSqliteReserved(s));
    Append(s, 'u');
    Check(not IsSqlReserved(s));
    Check(not IsSqliteReserved(s));
  end;
  Check(PosSelectTable('select * from toto')^ = 't');
  Check(PosSelectTable('select * from   toto')^ = 't');
  Check(PosSelectTable('select * from'#9'toto')^ = 't');
  Check(PosSelectTable('select * fromage toto') = nil);
  Check(PosSelectTable('select * toto') = nil);
  Check(IsSelect('select * from toto'));
  Check(IsSelect(' select * from toto'));
  Check(IsSelect(' select * from toto', @s));
  CheckEqual(s, '*');
  Check(IsSelect(' select'#10' a, b, fromage, d   from toto', @s));
  CheckEqual(s, 'a, b, fromage, d');
  Check(IsSelect('vacuum'));
  Check(IsSelect(' vacuum'));
  Check(IsSelect('pragma'));
  Check(IsSelect(' pragma'));
  Check(not IsSelect('update toto'));
  Check(not IsSelect(' update toto'));
  Check(not IsSelect('insert into toto'));
  Check(not IsSelect(' insert into toto'));
  Check(not IsSelect('delete from toto'));
  Check(not IsSelect(' delete from toto'));
  Check(IsSelect('with recursive cnt(x) as (values(1) union all ' +
    'select x+1 from cnt where x<1000000) select x from cnt'));
  Check(not IsSelect('with recursive cnt(x) as (values(1) union all ' +
    'select x+1 from cnt where x<1000000) insert into toto select x from cnt'));
  for i := 0 to high(WITH_READ) do
    CheckUtf8(IsSelect(pointer(WITH_READ[i])), WITH_READ[i]);
  for i := 0 to high(WITH_WRITE) do
    CheckUtf8(not IsSelect(pointer(WITH_WRITE[i])), WITH_WRITE[i]);
  Check(IsCacheableDML('select * from toto'));
  Check(IsCacheableDML(' select * from toto'));
  Check(IsCacheableDML('select'#13#10'* from toto'));
  Check(not IsCacheableDML('select * from toto where data=1'));
  Check(IsCacheableDML('select * from toto where data=?'));
  Check(IsCacheableDML('select'#10'* from toto where data=?'));
  Check(not IsCacheableDML('selecta * from toto where data=?'));
  Check(not IsCacheableDML(''));
  Check(not IsCacheableDML('   '));
  Check(IsCacheableDML('INSERT INTO users (name, email, age) VALUES (?, ?, ?)'));
  Check(not IsCacheableDML('INSERT INTO users (name, email, age) VALUES (''?'',''?'',10)'));
  Check(IsCacheableDML('UPDATE products SET price = ? WHERE product_id = ?'));
  Check(IsCacheableDML('DELETE FROM orders WHERE order_id = ? AND status = ?'));
  CheckEqual(GetTableNameFromSqlSelect('select a,b  from  titi', false), 'titi');
  CheckEqual(GetTableNameFromSqlSelect('select a,b  from  titi limit 10', false), 'titi');
  CheckEqual(GetTableNameFromSqlSelect('select a,b  from  titi,tutu', false), 'titi');
  CheckEqual(GetTableNameFromSqlSelect(
    'select a,b  from  titi,tutu order by a', false), 'titi');
  CheckEqual(GetTableNameFromSqlSelect('select a,b  from  titi,tutu', true), '');
  CheckEqual(RawUtf8ArrayToCsv(GetTableNamesFromSqlSelect(
    'select a,b  from  titi where id=2')), 'titi');
  CheckEqual(RawUtf8ArrayToCsv(GetTableNamesFromSqlSelect(
    'select a,b  from  titi,tutu')), 'titi,tutu');
  CheckEqual(RawUtf8ArrayToCsv(GetTableNamesFromSqlSelect(
    'select a,b  from  titi, tutu ,  tata where a=2')), 'titi,tutu,tata');
  CheckEqual(RawUtf8ArrayToCsv(GetTableNamesFromSqlSelect(
    'select '' from tata '',[a from b] /* from tutu */ from/**/titi')), 'titi');
  Check(PosSelectTable('select 1 -- from toto') = nil);
  T := TOrmTest.Create;
  J := TOrmJson.Create;
  M := TOrmModel.Create([TOrmTest, TOrmJson]);
  for i := 0 to GetRttiProp(TOrmTest, P) - 1 do
  begin
    CheckEqual(TOrmTest.OrmProps.Fields.IndexByName(LowerCase(P^.NameUtf8)), i);
    Check(T.OrmProps.Fields.ByRawUtf8Name(P^.NameUtf8) <> nil);
    P := P^.Next;
  end;
  for i := 0 to GetRttiProp(TOrmJson, P) - 1 do
  begin
    CheckEqual(TOrmJson.OrmProps.Fields.IndexByName(LowerCase(P^.NameUtf8)), i);
    pi := J.OrmProps.Fields.ByRawUtf8Name(P^.NameUtf8);
    check(pi <> nil);
    if pi.name = 'Json' then
    begin
      check(pi.SqlDBFieldType = ftUtf8);
      check(pi.OrmFieldType = oftUtf8Text);
      check(pi.OrmFieldTypeStored = oftUtf8Text);
    end;
    P := P^.Next;
  end;
  Check(TOrmTest.OrmProps.Fields.IndexByName('') < 0);
  Check(TOrmTest.OrmProps.Fields.IndexByName('none') < 0);
  Check(TOrmTest.OrmProps.Fields.IndexByName('nex') < 0);
  Check(TOrmTest.OrmProps.Fields.IndexByName('next') >= 0);
  Check(TOrmTest.OrmProps.Fields.IndexByName('nexte') < 0);
  s := TOrmTest.GetSqlCreate(M);
  CheckEqual(s,
    'CREATE TABLE Test(ID INTEGER PRIMARY KEY AUTOINCREMENT, Int INTEGER, ' +
    'Test TEXT COLLATE SYSTEMNOCASE, Unicode TEXT COLLATE SYSTEMNOCASE, ' +
    'Ansi TEXT COLLATE NOCASE, ValFloat FLOAT, ValWord INTEGER, ' +
    'ValDate TEXT COLLATE ISO8601, Next INTEGER, Data BLOB, ' +
    'ValVariant TEXT COLLATE BINARY);');
  s := TOrmTest.OrmProps.SqlAddField(0);
  CheckEqual(s, 'ALTER TABLE Test ADD COLUMN Int INTEGER; ');
  s := TOrmTest.OrmProps.SqlAddField(1000);
  CheckEqual(s, '');
  T2 := TOrmTest.Create;
  try
    Check(T.OrmProps = T.Orm);
    CheckEqual(T.Orm.SqlTableName, 'Test');
    CheckEqual(T.SqlTableName, 'Test');
    Check(GetCaptionFromClass(T.RecordClass) = 'Test');
    s := T.GetSqlSet;
    CheckEqual(s,
      'Int=0, Test='''', Unicode='''', Ansi='''', ValFloat=0, ValWord=0, ' +
      'ValDate='''', Next=0, ValVariant=null');
    s := T.GetSqlValues;
    CheckEqual(s,
      'Int,Test,Unicode,Ansi,ValFloat,ValWord,ValDate,Next,ValVariant ' +
      'VALUES (0,'''','''','''',0,0,'''',0,null)');
    s := ObjectToJson(T);
    CheckEqual(s,
      '{"RowID":0,"Int":0,"Test":"","Unicode":"","Ansi":"","ValFloat":0,' +
      '"ValWord":0,"ValDate":"","Next":0,"Data":null,"ValVariant":null}');
    T.ValDate := 39882.888612; // a fixed date and time
    wa := 'abcde6ef90';
    wa[6] := #$E9; // put some accents to validate UTF-8 encoding
    wa[9] := #$E0;
    wa[10] := #$E9;
    T.Ansi := wa;
    T.Test := WinAnsiToUtf8(T.Ansi);
    T.Unicode := Utf8ToSynUnicode(T.Test);
    Check(RawUnicodeToWinAnsi(pointer(T.Unicode), length(T.Unicode)) = T.Ansi);
    // the same string is stored with some Delphi types, but will remain
    // identical in UTF-8 SQL, as all will be converted into UTF-8
    T.Valfloat := 3.141592653;
    T.ValWord := 1203;
    T.ValVariant := 3.1416; // will be stored as TEXT, i.e. '3.1416'
    s := T.GetSqlSet;
    CheckEqual(s, 'Int=0, Test=''' + T.Test + ''', Unicode=''' + T.Test +
      ''', Ansi=''' + T.Test + ''', ValFloat=3.141592653, ValWord=1203, ' +
      'ValDate=''2009-03-10T21:19:36'', Next=0, ValVariant=''3.1416''');
    s := T.GetSqlValues;
    CheckEqual(s,
      'Int,Test,Unicode,Ansi,ValFloat,ValWord,ValDate,Next,ValVariant VALUES (0,''' +
      T.Test + ''',''' + T.Test + ''',''' + T.Test +
      ''',3.141592653,1203,''2009-03-10T21:19:36'',0,''3.1416'')');
    s := T.GetJsonValues(false, true, ooSelect);
    {$ifdef HASCODEPAGE}
    CheckEqual(GetCodePage(s), CP_UTF8);
    {$endif HASCODEPAGE}
    s1 := '{"fieldCount":10' +
      ',"values":["RowID","Int","Test","Unicode","Ansi",' +
      '"ValFloat","ValWord","ValDate","Next","ValVariant",0,0,"' +
      T.Test + '","' + T.Test + '","' + T.Test +
      '",3.141592653,1203,"2009-03-10T21:19:36",0,3.1416]}';
    CheckEqual(s, s1);
    Check(T.SameValues(T));
    Check(not T.SameValues(T2));
    T2.FillFrom(s);
    Check(T.SameValues(T2));
    CheckEqual(T2.GetJsonValues(false, true, ooSelect), s);
    T.IDValue := 10;
    s := T.GetJsonValues(true, true, ooSelect);
    {$ifdef VERBOSE}    writeln(s); {$endif}
    T2.ClearProperties;
    Check(not T.SameValues(T2));
    T2.FillFrom(s);
    Check(T.SameValues(T2));
    CheckEqual(T2.GetJsonValues(true, true, ooSelect), s);
    obj := T.GetSimpleFieldsAsDocVariant;
    s3 := VariantSaveJson(obj);
    Check(s3 = s);
    s := ObjectToJson(T);
    CheckEqual(s, '{"RowID":10,"Int":0,"Test":"' + T.Test + '","Unicode":"' +
      T.Test + '","Ansi":"' + T.Test + '","ValFloat":3.141592653,"ValWord":1203,' +
      '"ValDate":"2009-03-10T21:19:36","Next":0,"Data":null,"ValVariant":3.1416}');
    T2.ClearProperties;
    Check(not T.SameValues(T2));
    Check(JsonToObject(T2, pointer(s), valid) <> nil);
    Check(valid);
    Check(T.SameValues(T2));
    T.Int := 1234567890123456;
    s := T.GetJsonValues(true, true, ooSelect);
    {$ifdef HASCODEPAGE}
    CheckEqual(GetCodePage(s), CP_UTF8);
    {$endif HASCODEPAGE}
    CheckEqual(s, '{"RowID":10,"Int":1234567890123456,"Test":"' + T.Test +
      '","Unicode":"' + T.Test + '","Ansi":"' + T.Test +
      '","ValFloat":3.141592653,"ValWord":1203,' +
      '"ValDate":"2009-03-10T21:19:36","Next":0,"ValVariant":3.1416}');
    T2.ClearProperties;
    Check(not T.SameValues(T2));
    T2.FillFrom(s);
    Check(T.SameValues(T2));
    CheckEqual(T2.GetJsonValues(true, true, ooSelect), s);
    Check(T2.Int = 1234567890123456);
    T.ValVariant := Utf8ToSynUnicode(T.Test);
    s := T.GetJsonValues(true, true, ooSelect);
    {$ifdef HASCODEPAGE}
    CheckEqual(GetCodePage(s), CP_UTF8);
    {$endif HASCODEPAGE}
    s1 := '{"RowID":10,"Int":1234567890123456,"Test":"' + T.Test +
      '","Unicode":"' + T.Test + '","Ansi":"' + T.Test +
      '","ValFloat":3.141592653,"ValWord":1203,' +
      '"ValDate":"2009-03-10T21:19:36","Next":0';
    CheckEqual(s, s1 + ',"ValVariant":"' + T.Test + '"}');
    s := T.GetSqlSet;
    s2 := 'Int=1234567890123456, Test=''' + T.Test + ''', Unicode=''' + T.Test +
      ''', Ansi=''' + T.Test + ''', ValFloat=3.141592653, ValWord=1203, ' +
      'ValDate=''2009-03-10T21:19:36'', Next=0';
    CheckEqual(s, s2 + ', ValVariant=''' + T.Test + '''');
    T.ValVariant := _Json('{name:"John",int:1234}');
    s := T.GetSqlSet;
    CheckEqual(s, s2 + ', ValVariant=''{"name":"John","int":1234}''',
      'JSON object as text');
    s := T.GetJsonValues(true, true, ooSelect);
    Check(s = s1 + ',"ValVariant":{"name":"John","int":1234}}');
    T2.ClearProperties;
    Check(not T.SameValues(T2));
    T2.FillFrom(s);
    s := VariantSaveMongoJson(T2.ValVariant, modMongoStrict);
    CheckEqual(s, VariantSaveMongoJson(T.ValVariant, modMongoStrict));
    Check(T.SameValues(T2));
    s := T.GetJsonValues(true, true, ooSelect);
    Check(T2.GetJsonValues(true, true, ooSelect) = s);
    s := GetJsonObjectAsSql(s, true, false, 0, true);
    CheckEqual(s, StringReplaceAll(s2, ', ', ',') +
      ',ValVariant=''{"name":"John","int":1234}''');
    s := ObjectToJson(T);
    s := StringReplaceAll(s, 'null', '0');
    CheckEqual(s, s1 + ',"Data":0,"ValVariant":{"name":"John","int":1234}}');
    bin := T.GetBinary;
    T2.ClearProperties;
    T2.SetBinary(bin);
    Check(T.SameValues(T2));
    bin := VariantSave(T.ValVariant);
    Check(bin <> '');
    Check(VariantLoad(v, pointer(bin), @JSON_[mFast],
      PAnsiChar(bin) + length(bin)) <> nil);
    CheckEqual(VariantSaveMongoJson(v, modMongoStrict), '{"name":"John","int":1234}');
    // The first ID empties the cache while the batch still has work to do.
    SetLength(cache, 1);
    with cache[0] do
    begin
      Init;
      try
        SetCacheAll;
        SetValue(1, J);
        Check(Exists(1));
        FlushCacheEntries([1, 2]);
        CheckEqual(CachedEntries, 0);
        SetValue(2, J);
        Check(Exists(2));
        Check(not Exists(1));
      finally
        Clear;
      end;
    end;
  finally
    M.Free;
    T2.Free;
    T.Free;
    J.Free;
  end;
  NullableFloats;
  MarkedRows;
end;


{ TOrmSigned }

function TOrmSigned.ComputeSignature(const UserName, Content: RawByteString): RawUtf8;
var
  SHA: TSha256;
  Digest: TSha256Digest;
begin
  SHA.Init;
  SHA.Update(TTimeLogBits(fSignatureTime).Text(false));
  SHA.Update(ToText(ClassType));
  SHA.Update(UserName);
  SHA.Update(Content);
  SHA.Final(Digest);
  result := Sha256DigestToString(Digest);
end;

function TOrmSigned.CheckSignature(const Content: RawByteString): boolean;
var
  i: integer;
  sign: RawUtf8;
begin
  result := false;
  if self = nil then
    exit;
  i := PosExChar('/', fSignature);
  if i = 0 then
    exit;
  sign := ComputeSignature(copy(fSignature, 1, i - 1), Content);
  if IdemPropNameU(sign, copy(fSignature, i + 1, SizeOf(TSha256Digest) * 2)) then
    result := true;
end;

function TOrmSigned.SetAndSignContent(const UserName: RawUtf8;
  const Content: RawByteString; ForcedSignatureTime: Int64): boolean;
begin
  result := (fSignature = '') and
            (fSignatureTime = 0);
  if not result then
    exit; // sign is allowed only once
  if ForcedSignatureTime <> 0 then
    fSignatureTime := ForcedSignatureTime
  else
    fSignatureTime := TimeLogNow;
  fSignature := UserName + '/' + ComputeSignature(UserName, Content);
end;

function TOrmSigned.SignedBy: RawUtf8;
var
  i: integer;
begin
  if self = nil then
    i := 0
  else
    i := PosExChar('/', fSignature);
  if i = 0 then
    result := ''
  else
    result := copy(fSignature, 1, i - 1);
end;

procedure TOrmSigned.UnSign;
begin
  fSignature := '';
  fSignatureTime := 0;
end;

procedure TTestOrmCore._TOrmSigned;
var
  R: TOrmSigned;
  i: integer;
  Content: RawByteString;
begin
  R := TOrmSigned.Create;
  try
    for i := 1 to 50 do
    begin
      Content := RandomAnsi7(5 * Random32(1000));
      Check(R.SetAndSignContent('User', Content));
      Check(R.SignedBy = 'User');
      Check(R.CheckSignature(Content));
      Content := Content + '?'; // invalidate content
      Check(not R.CheckSignature(Content));
      R.UnSign;
    end;
  finally
    R.Free;
  end;
end;

end.

