/// regression tests for the Oracle SynDB provider text parameters charset
// - this unit is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
// - optional command-line parameters (see mormot2tests --help):
// $ --oraclesb server --oracleusr user --oraclepwd password
// $ --oraclemb server --oracleusr user --oraclepwd password
// - tests are skipped unless --oraclesb and/or --oraclemb is supplied
// - SB expects EE8MSWIN1250 or EE8ISO8859P2, MB expects AL32UTF8
// - a configured test requires a working Oracle client library (OCI)
// - use a dedicated test schema with rights to create tables and indexes
// - a uniquely named test table is created and dropped by each test mode
unit test.db.oracle;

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
  mormot.core.test,
  mormot.db.core,
  mormot.db.sql,
  mormot.db.sql.oracle;

type
  /// regression tests for TSqlDBOracleConnectionProperties.BindTextAsNChar
  // - runs the same scenarios on a single-byte and on a multi-byte (UTF-8)
  // Oracle database, for the three BindTextAsNChar modes, to ensure that
  // bnNever keeps the previous behavior, and that the other modes fix the
  // NVARCHAR2/NCLOB content of single-byte databases without any regression
  // on UTF-8 databases
  TTestOracleCharset = class(TSynTestCase)
  protected
    function Prepare: boolean; override;
    function GetConfig(const aSwitch: RawUtf8): TRawUtf8DynArray;
    procedure RunDatabase(const Config: TRawUtf8DynArray; IsSingleByte: boolean);
    procedure RunMode(const Config: TRawUtf8DynArray; IsSingleByte: boolean;
      Mode: TSqlDBOracleBindTextAsNChar);
  published
    /// all scenarios on a database with a single-byte charset, e.g. EE8MSWIN1250
    procedure SingleByteDatabase;
    /// all scenarios on a database with the AL32UTF8 charset
    procedure MultiByteDatabase;
  end;


implementation

type
  /// the sample texts, as UTF-8
  TTexts = record
    Ascii, Polish, Cyrillic: RawUtf8;
    // the same texts as returned by the ASCIISTR() function of Oracle, which
    // tells what is stored on the server, whatever the client side conversion
    PolishAsciiStr, CyrillicAsciiStr: RawUtf8;
  end;

function CodePointsToUtf8(const CodePoints: array of cardinal): RawUtf8;
var
  i: PtrInt;
  tmp: array[0..7] of AnsiChar;
  one: RawUtf8;
begin
  result := '';
  for i := 0 to high(CodePoints) do
  begin
    FastSetString(one, @tmp, Ucs4ToUtf8(CodePoints[i], @tmp));
    result := result + one;
  end;
end;

procedure InitTexts(out T: TTexts);
begin
  T.Ascii := 'plain ascii text 123';
  // Polish: part of EE8MSWIN1250 / EE8ISO8859P2 / AL32UTF8
  T.Polish := CodePointsToUtf8([$17C, $F3, $142, $107, 32, $119, $15B, $6C, $105]);
  // Cyrillic: only part of AL32UTF8 (and of the national charset of the database)
  T.Cyrillic := CodePointsToUtf8([$41F, $440, $438, $432, $435, $442]);
  T.PolishAsciiStr := '\017C\00F3\0142\0107 \0119\015Bl\0105';
  T.CyrillicAsciiStr := '\041F\0440\0438\0432\0435\0442';
end;


{ TTestOracleCharset }

function TTestOracleCharset.GetConfig(const aSwitch: RawUtf8): TRawUtf8DynArray;
begin
  result := nil;
  with Executable.Command do
  begin
    if not Has(aSwitch) then
      exit;
    SetLength(result, 3); // server, user, password
    if not Get(aSwitch, result[0]) or
       not Get('oracleusr', result[1]) or
       not Get('oraclepwd', result[2]) or
       (result[0] = '') or (result[1] = '') or (result[2] = '') then
      ESqlDBException.RaiseUtf8(
        'Specify --% server --oracleusr user --oraclepwd password', [aSwitch]);
  end;
end;

function TTestOracleCharset.Prepare: boolean;
begin
  result := Executable.Command.Has(['oraclesb', 'oraclemb']);
  if not result then
    NotifyProgress(['no --oraclesb or --oraclemb supplied - tests skipped']);
end;

procedure TTestOracleCharset.SingleByteDatabase;
var
  config: TRawUtf8DynArray;
begin
  config := GetConfig('oraclesb');
  if config <> nil then
    RunDatabase(config, true);
end;

procedure TTestOracleCharset.MultiByteDatabase;
var
  config: TRawUtf8DynArray;
begin
  config := GetConfig('oraclemb');
  if config <> nil then
    RunDatabase(config, false);
end;

procedure TTestOracleCharset.RunDatabase(const Config: TRawUtf8DynArray;
  IsSingleByte: boolean);
var
  mode: TSqlDBOracleBindTextAsNChar;
begin
  // each mode uses its own properties and connection, since BindTextAsNChar
  // is applied when connecting
  for mode := low(mode) to high(mode) do
    RunMode(Config, IsSingleByte, mode);
end;

procedure TTestOracleCharset.RunMode(const Config: TRawUtf8DynArray;
  IsSingleByte: boolean; Mode: TSqlDBOracleBindTextAsNChar);
var
  props: TSqlDBOracleConnectionProperties;

  // all statements are released in this nested procedure, before props.Free
  procedure DoTests;
  var
    t: TTexts;
    modeName, tableName: RawUtf8;
    nchar: boolean; // NVARCHAR2/NCLOB parameters are bound with SQLCS_NCHAR
    big: RawUtf8;

    function Prepare: boolean;
    var
      rows: ISqlDBRows;
      cs: RawUtf8;
    begin
      result := false;
      rows := props.Execute('select value, ''MORMOT_NC_'' || ' +
        'substr(rawtohex(sys_guid()), -16) from nls_database_parameters ' +
        'where parameter=''NLS_CHARACTERSET''', []);
      if CheckFailed(rows.Step, 'charset step') then
        exit;
      cs := rows.ColumnUtf8(0);
      tableName := rows.ColumnUtf8(1); // <= 30 chars even with index suffix
      rows := nil;
      // the Polish/Cyrillic expectations require these particular charsets
      if IsSingleByte then
        result := Check((cs = 'EE8MSWIN1250') or (cs = 'EE8ISO8859P2'),
          'SB database must be EE8MSWIN1250 or EE8ISO8859P2: ' + cs)
      else
        result := Check(cs = 'AL32UTF8', 'MB database must be AL32UTF8: ' + cs);
    end;

    // what is expected to be stored in the VARCHAR2 column
    function ExpectedV(const Text: RawUtf8): RawUtf8;
    begin
      if IsSingleByte and (Text = t.Cyrillic) then
        result := '' // lost anyway: not part of the database charset
      else
        result := Text;
    end;

    // what is expected to be stored in the NVARCHAR2 and NCLOB columns
    function ExpectedN(const Text: RawUtf8): RawUtf8;
    begin
      if IsSingleByte and (Text = t.Cyrillic) and not nchar then
        result := '' // the bnNever behavior: replaced by '?' by the server
      else
        result := Text;
    end;

    // as returned by asciistr() on the server
    function ServerForm(const Text: RawUtf8): RawUtf8;
    begin
      if Text = t.Polish then
        result := t.PolishAsciiStr
      else if Text = t.Cyrillic then
        result := t.CyrillicAsciiStr
      else
        result := Text;
    end;

    procedure CheckColumn(const Msg, Expected, Actual, Original: RawUtf8);
    begin
      if Expected = '' then // Original is not expected to be kept
        Check((Actual <> '') and (Actual <> Original),
          Msg + ' should have lost characters')
      else
        CheckEqual(Actual, Expected, Msg);
    end;

    procedure CheckRow(ID: integer; const Original: RawUtf8; WithNClob: boolean);
    var
      st: ISqlDBStatement;
      msg: RawUtf8;
    begin
      msg := FormatUtf8('% id=%', [modeName, ID]);
      st := props.ThreadSafeConnection.NewStatementPrepared(
        FormatUtf8('select V,NV,NC from %  where ID=?', [tableName]), true, true);
      st.Bind(1, ID);
      st.ExecutePrepared;
      if CheckFailed(st.Step, msg + ' step') then
        exit;
      CheckColumn(msg + ' V', ExpectedV(Original), st.ColumnUtf8(0), Original);
      // NVARCHAR2 is fetched with the database charset form (not SQLCS_NCHAR):
      // characters outside of a single-byte database charset can not be read
      // back, even if they are stored - the stored value is checked below
      if not (IsSingleByte and (Original = t.Cyrillic)) then
        CheckColumn(msg + ' NV', ExpectedN(Original), st.ColumnUtf8(1), Original);
      if WithNClob then
        CheckColumn(msg + ' NC', ExpectedN(Original), st.ColumnUtf8(2), Original);
      Check(not st.Step, msg + ' one row');
      // what is stored on the server, independently from the way it is fetched
      st := nil;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'select asciistr(V),asciistr(NV) from % where ID=?', [tableName]), true, true);
      st.Bind(1, ID);
      st.ExecutePrepared;
      if CheckFailed(st.Step, msg + ' asciistr step') then
        exit;
      CheckColumn(msg + ' server V', ServerForm(ExpectedV(Original)),
        st.ColumnUtf8(0), ServerForm(Original));
      CheckColumn(msg + ' server NV', ServerForm(ExpectedN(Original)),
        st.ColumnUtf8(1), ServerForm(Original));
    end;

    // one row DML, with the same prepared statement reused for several rows
    procedure Scalar;
    var
      st: ISqlDBStatement;
      txt: array[1..3] of RawUtf8;
      i: integer;
    begin
      txt[1] := t.Ascii;
      txt[2] := t.Polish;
      txt[3] := t.Cyrillic;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'insert into %(ID,V,NV,NC) values (?,?,?,?)', [tableName]), false, true);
      for i := 1 to 3 do
      begin
        st.Bind(1, i);
        st.BindTextU(2, txt[i]);
        st.BindTextU(3, txt[i]);
        st.BindTextU(4, txt[i]);
        st.ExecutePrepared;
        CheckEqual(st.UpdateCount, 1, 'insert updatecount');
        st.Instance.Reset; // reuse the very same statement with other values
      end;
      st := nil;
      for i := 1 to 3 do
        CheckRow(i, txt[i], {nclob=}true);
    end;

    // array DML: several rows in a single execution
    procedure ArrayDml;
    var
      st: ISqlDBStatement;
      txt: array[0..2] of RawUtf8;
      i: integer;
    begin
      txt[0] := t.Ascii;
      txt[1] := t.Polish;
      txt[2] := t.Cyrillic;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'insert into %(ID,V,NV) values (?,?,?)', [tableName]), false, true);
      st.BindArray(1, [101, 102, 103]);
      // BindArray() of RawUtf8 values quotes them by itself
      st.BindArray(2, [txt[0], txt[1], txt[2]]);
      st.BindArray(3, [txt[0], txt[1], txt[2]]);
      st.ExecutePrepared;
      st := nil;
      for i := 0 to 2 do
        CheckRow(101 + i, txt[i], {nclob=}false);
    end;

    // large NCLOB value: bigger than any VARCHAR2 inlined buffer
    procedure LargeNClob;
    var
      st: ISqlDBStatement;
      i: integer;
    begin
      big := '';
      for i := 1 to 20000 do
        big := big + t.Polish + t.Cyrillic + ' ';
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'insert into %(ID,NC) values (?,?)', [tableName]), false, true);
      st.Bind(1, 200);
      st.BindTextU(2, big);
      st.ExecutePrepared;
      st := nil;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'select NC from % where ID=?', [tableName]), true, true);
      st.Bind(1, 200);
      st.ExecutePrepared;
      if CheckFailed(st.Step, 'big step') then
        exit;
      if IsSingleByte and not nchar then // Cyrillic part is lost
        CheckColumn(modeName + ' big NCLOB', '', st.ColumnUtf8(0), big)
      else
        Check(st.ColumnUtf8(0) = big, modeName + ' big NCLOB'); // no huge diff
    end;

    // OUT text uses the same charset form as IN text
    procedure OutParameter;
    var
      st: ISqlDBStatement;
      v: variant;
      expected: RawUtf8;
    begin
      if IsSingleByte and not nchar then
        expected := t.Ascii
      else
        expected := t.Cyrillic;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'begin ? := unistr(''%''); end;', [ServerForm(expected)]), false, true);
      st.BindTextU(1, StringToUtf8(StringOfChar(' ', 128)), paramOut);
      st.ExecutePrepared;
      Check(st.ParamToVariant(1, v) = ftUtf8, modeName + ' OUT type');
      CheckEqual(VariantToUtf8(v), expected, modeName + ' OUT value');
    end;

    // predicates on indexed VARCHAR2 and NVARCHAR2 columns must still match
    // - the execution plan (SYS_OP_C2C, see the BindTextAsNChar documentation)
    // is not checked here: only the results
    procedure IndexedPredicates;
    var
      st: ISqlDBStatement;
      cyr: integer;
    begin
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'select count(*) from % where V=?', [tableName]), true, true);
      st.BindTextU(1, t.Ascii);
      st.ExecutePrepared;
      Check(st.Step and (st.ColumnInt(0) = 2), modeName + ' V=ascii'); // ID 1 + 101
      st := nil;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'select count(*) from % where V=?', [tableName]), true, true);
      st.BindTextU(1, t.Polish);
      st.ExecutePrepared;
      Check(st.Step and (st.ColumnInt(0) = 2), modeName + ' V=polish');
      st := nil;
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'select count(*) from % where NV=?', [tableName]), true, true);
      st.BindTextU(1, t.Cyrillic);
      st.ExecutePrepared;
      if CheckFailed(st.Step, modeName + ' NV=cyrillic step') then
        exit;
      cyr := st.ColumnInt(0);
      // with bnNever on a single-byte database, both the stored values and the
      // parameter are '??????' so the rows still match: always 2 rows
      CheckEqual(cyr, 2, modeName + ' NV=cyrillic');
    end;

    // array bound as a SYS.ODCIVARCHAR2LIST (SQLT_NTY): not impacted by the mode
    procedure CollectionParameter;
    var
      st: ISqlDBStatement;
    begin
      st := props.ThreadSafeConnection.NewStatementPrepared(FormatUtf8(
        'select count(*) from % where V in ' +
        '(select column_value from table(cast(? as sys.odcivarchar2list)))',
        [tableName]), true, true);
      st.BindArray(1, [t.Ascii, t.Polish]);
      st.ExecutePrepared;
      Check(st.Step and (st.ColumnInt(0) = 4), modeName + ' SQLT_NTY');
    end;

  begin
    InitTexts(t);
    modeName := FormatUtf8('% SB=% mode=%', [Config[0], IsSingleByte, ord(Mode)]);
    nchar := (Mode = bnAlways) or ((Mode = bnWhenNeeded) and IsSingleByte);
    if not Prepare then
      exit;
    props.ExecuteNoResult('alter session set nls_nchar_conv_excp=false', []);
    // never drop an existing table: only clean up after successful creation
    props.ExecuteNoResult('create table ' + tableName + ' (' +
      'ID number(10) primary key, V varchar2(400 char), ' +
      'NV nvarchar2(400), NC nclob)', []);
    try
      props.ExecuteNoResult('create index ' + tableName + '_V on ' +
        tableName + '(V)', []);
      props.ExecuteNoResult('create index ' + tableName + '_NV on ' +
        tableName + '(NV)', []);
      Scalar;
      ArrayDml;
      LargeNClob;
      OutParameter;
      IndexedPredicates;
      CollectionParameter;
    finally
      props.ExecuteNoResult('drop table ' + tableName + ' purge', []);
    end;
  end;

begin
  props := TSqlDBOracleConnectionProperties.Create(
    Config[0], '', Config[1], Config[2]);
  try
    Check(props.BindTextAsNChar = bnNever, 'default BindTextAsNChar');
    props.BindTextAsNChar := Mode; // before the first connection
    DoTests;
  finally
    props.Free;
  end;
end;


end.
