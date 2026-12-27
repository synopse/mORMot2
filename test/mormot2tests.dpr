/// framework unitary, performance and regression tests for continuous integration
// - this program is a part of the Open Source Synopse mORMot framework 2,
// licensed under a MPL/GPL/LGPL three license - see LICENSE.md
program mormot2tests;

// ---------------------------------------------------------------------
//  NOTE: on FPC/Lazarus, please first install packages/lazarus/mormot2*.lpk
// ---------------------------------------------------------------------

{.$define NO_UI} // disable UI/PDF coverage
{$I ..\src\mormot.defines.inc}

{$ifdef OSWINDOWS}
  {$apptype console}
  {$R ..\src\mormot.win.default.manifest.res}
{$endif OSWINDOWS}

uses
  {$I ..\src\mormot.uses.inc} // follow FPC_X64MM or FPC_LIBCMM conditionals
  {$ifdef UNIX}
  {$ifndef OSFREEBSD} // FPC RTL uses iconv_open but should be __bsd_iconv_open
  cwstring, // needed as fallback if ICU is not available
  {$endif OSFREEBSD}
  {$endif UNIX}
  classes,
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.os.mac,
  mormot.core.os.security,
  mormot.core.unicode,
  mormot.core.text,
  mormot.core.buffers,
  mormot.core.data,
  mormot.core.rtti,
  mormot.core.json,
  mormot.core.datetime,
  mormot.core.fmt,
  mormot.core.search,
  mormot.core.threads,
  mormot.core.log,
  mormot.core.test,
  mormot.db.raw.sqlite3, // for the SQLite3 version below
  {$ifdef USEZEOS}
  mormot.db.sql.zeos,
  {$endif USEZEOS}
  {$ifdef FPC}
  mormot.tools.mget,
  //jsontools in '.\3party\jsontools.pas',
  //superobject in '.\3party\superobject.pas',
  //supertypes in '.\3party\supertypes.pas',
  //superdate in '.\3party\superdate.pas',
  {$else}
  //mormot.db.rad,
  //mormot.db.rad.bde,
  //mormot.db.rad.firedac,
  //mormot.db.rad.unidac,
  //mormot.db.rad.nexusdb,
  {$endif FPC}
  mormot.lib.openssl11,
  mormot.lib.gssapi,
  mormot.crypt.x509,
  mormot.crypt.openssl,
  mormot.tools.ecc         in '..\src\tools\ecc\mormot.tools.ecc.pas',
  mormot.tools.jop         in '..\src\tools\jop\mormot.tools.jop.pas',
  test.core.base           in '.\test.core.base.pas',
  test.core.threads        in '.\test.core.threads.pas',
  test.core.data           in '.\test.core.data.pas',
  test.core.crypt          in '.\test.core.crypt.pas',
  test.core.fmt            in '.\test.core.fmt.pas',
  test.core.ecc            in '.\test.core.ecc.pas',
  test.core.collections    in '.\test.core.collections.pas',
  {$ifdef LIBQUICKJSSTATIC}
  test.core.script         in '.\test.core.script.pas',
  {$endif LIBQUICKJSSTATIC}
  {$ifdef HAS_UI_PDF}
  {$ifdef FPC}
  Interfaces, // initialize the LCL widgetset used by test.ui.pdf
  {$endif FPC}
  test.ui.pdf            in '.\test.ui.pdf.pas',
  {$endif HAS_UI_PDF}
  test.net.proto           in '.\test.net.proto.pas',
  test.orm.core            in '.\test.orm.core.pas',
  test.orm.sqlite3         in '.\test.orm.sqlite3.pas',
  test.orm.extdb           in '.\test.orm.extdb.pas',
  test.db.duckdb           in '.\test.db.duckdb.pas',
  test.db.oracle           in '.\test.db.oracle.pas',
  test.db.postgres         in '.\test.db.postgres.pas',
  test.orm.threads         in '.\test.orm.threads.pas',
  test.orm.network         in '.\test.orm.network.pas',
  test.soa.core            in '.\test.soa.core.pas',
  test.soa.network         in '.\test.soa.network.pas';


{ TIntegrationTests }

type
  TIntegrationTests = class(TSynTestsLogged)
  protected
    class procedure DescribeCommandLine; override;
  public
    function Run: boolean; override;
  published
    procedure CoreUnits;
    procedure ORM;
    procedure SOA;
    {$ifdef HAS_UI_PDF}
    procedure UI;
    {$endif HAS_UI_PDF}
  end;

class procedure TIntegrationTests.DescribeCommandLine;
begin
  with Executable.Command do
  begin
    ExeDescription := 'mORMot '+ SYNOPSE_FRAMEWORK_VERSION + ' Regression Tests';
    Param('dns', 'a DNS #server name/IP for LDAP tests via Kerberos ' +
      {$ifdef OSWINDOWS}
      'with current logged user or /ldapusr /ldappwd');
      {$else}
      'after kinit user or --ldapusr --ldappwd');
      {$endif OSWINDOWS}
    Param('ldapusr',      'the LDAP #user for --dns, e.g. name@ad.company.com');
    Param('ldappwd',      'the LDAP #password for --dns');
    Option('ldaps',       'force LDAPS connection + plain auth instead of Kerberos');
    Param('oraclesb',     'an Oracle single-byte database #server for charset tests');
    Param('oraclemb',     'an Oracle AL32UTF8 database #server for charset tests');
    Param('oracleusr',    'the Oracle #user for --oraclesb/--oraclemb');
    Param('oraclepwd',    'the Oracle #password for --oraclesb/--oraclemb');
    Param('postgres',     'a PostgreSQL #conninfo string or URI for pipeline tests');
    Option('fullthreads', 'force extensive test.core.threads coverage');
    Option('wsheartbeatwire', 'run real-time WebSocket heartbeat integration tests');
    Param('ntp',          'a NTP/SNTP #server name/IP instead of time.google.com');
    Option('nontp',       'disable the NTP/SNTP server tests');
    {$ifdef USE_OPENSSL}
    // refine the OpenSSL library path - RegisterOpenSsl is done in Run method
    OpenSslDefaultCrypto := ParamS('lib&crypto',   'the OpenSSL libcrypto #filename');
    OpenSslDefaultSsl    := ParamS('lib&ssl',      'the OpenSSL libssl #filename');
    OpenSslDefaultPath   := ParamS('openssl&path', 'the OpenSSL library #path');
    {$endif USE_OPENSSL}
    {$ifdef OSPOSIX}
    GssLib_Custom := ParamS('lib&krb5', 'the Kerberos libgssapi #filename');
    {$endif OSPOSIX}
  end;
end;

function TIntegrationTests.Run: boolean;
var
  ssl: shortstring;
begin
  ssl[0] := #0;
  {$ifdef USE_OPENSSL}
  // warning: OpenSSL on Windows requires to download the right libraries
  RegisterOpenSsl;
  RegisterX509; // enable the additional CryptPublicKey[] algorithms for X.509
  if OpenSslIsAvailable then
    FormatShort(' and %', [OpenSslVersionText], ssl);
  {$endif USE_OPENSSL}
  // add addition version information about the system and the executable
  CustomVersions := Format(CRLF + CRLF + '%s [%s %s %x]'+ CRLF +
    '    %s' + CRLF + '    on %s'+ CRLF + 'Using mORMot %s %s%s'+ CRLF + '    %s',
    [OSVersionText, CodePageToText(Unicode_CodePage), KBNoSpace(SystemMemorySize),
     OSVersionInt32, CpuInfoText, BiosInfoText, SYNOPSE_FRAMEWORK_FULLVERSION,
     // get compilation date of this executable: if moved to mormot.core.os, will
     // return the compilation timestamp of this unit, not of the project itself
     DateToTextDateShort({$ifdef FPC} Iso8601ToDateTime({$I %DATE%}) {$else}
       Executable.Version.BuildDateTime {$endif}), ssl, sqlite3.Version]);
  result := inherited Run;
end;

procedure TIntegrationTests.CoreUnits;
begin
  AddCase([
    TTestCoreBase,
    TTestCoreThreads,
    TTestCoreProcess,
    TTestCoreJop,
    {$ifdef HASGENERICS} // do-nothing on oldest compilers (e.g. <= Delphi XE7)
    TTestCoreCollections,
    {$endif HASGENERICS}
    TTestCoreCrypto,
    TTestCoreEcc,
    TTestCoreCompression,
    TNetworkProtocols
  ]);
end;

procedure TIntegrationTests.ORM;
begin
  AddCase([
    TTestOrmCore,
    TTestSqliteFile,
    TTestSqliteFileWAL,
    TTestSqliteFileMemoryMap,
    TTestSqliteMemory,
    TTestExternalDatabase,
    TTestDuckDB,
    TTestQuack,
    TTestOracleCharset,
    TTestPostgres,
    TTestClientServerAccess,
    TTestMultiThreadProcess
  ]);
end;

procedure TIntegrationTests.SOA;
begin
  {$ifdef LIBQUICKJSSTATIC}
  AddCase(TTestCoreScript);
  {$endif LIBQUICKJSSTATIC}
  AddCase([
    TTestServiceOrientedArchitecture,
    TTestBidirectionalRemoteConnection
  ]);
end;

{$ifdef HAS_UI_PDF}
procedure TIntegrationTests.UI;
begin
  AddCase(TTestUiPdf);
end;
{$endif HAS_UI_PDF}


begin
  SetExecutableVersion(SYNOPSE_FRAMEWORK_VERSION);
  TIntegrationTests.RunAsConsole('mORMot2 Regression Tests',
    //LOG_VERBOSE +
    LOG_FILTER[lfExceptions] // + [sllErrors, sllWarning]
    ,[], Executable.ProgramFilePath + 'data');
  {$ifdef FPC_X64MM}
  WriteHeapStatus(' ', 16, 8, {compileflags=}true);
  {$endif FPC_X64MM}
end.

