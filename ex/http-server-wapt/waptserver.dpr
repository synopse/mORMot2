/// Run the WAPT HTTPS frontend with a multi-host configuration
program waptserver;

{$I ..\..\src\mormot.defines.inc}

uses
  {$I ..\..\src\mormot.uses.inc}
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.log,
  mormot.core.unicode,
  mormot.core.text,
  mormot.app.daemon,
  mormot.net.sock,
  mormot.net.proxy,
  {$ifdef USE_OPENSSL}
  mormot.lib.openssl11,
  mormot.crypt.openssl,
  {$endif USE_OPENSSL}
  waptproxy;

type
  TWaptMode = (
    wmConsole,
    wmCheck,
    wmRun,
    wmService,
    wmInstall,
    wmUninstall);

  TWaptDaemon = class(TSynDaemon)
  protected
    fConfig: TFileName;
    fSchannel, fServiceMode, fPreprocess: boolean;
    fDefines: TRawUtf8DynArray;
    fProxySettings: TWaptProxySettings;
    fProxy: TWaptProxyServer;
    procedure Prepare;
  public
    constructor Create(const Config: TFileName;
      Schannel, ServiceMode, Preprocess: boolean;
      const Defines: TRawUtf8DynArray); reintroduce;
    procedure CheckConfig;
    procedure Start; override;
    procedure Stop; override;
  end;

procedure SelectTlsProvider(Schannel: boolean);
begin
  if Schannel then
  begin
    {$ifdef OSWINDOWS}
    // Do not register/load OpenSSL just for SChannel or ACME account signing.
    NewNetTls := NewSChannelNetTls;
    {$else}
    EHttpProxyServer.RaiseUtf8('SChannel requires Windows', []);
    {$endif OSWINDOWS}
  end
  else
  begin
    {$ifdef USE_OPENSSL}
    RegisterOpenSsl;
    if OpenSslIsAvailable then
      NewNetTls := NewOpenSslNetTls
    else
    {$endif USE_OPENSSL}
      {$ifdef OSWINDOWS}
      NewNetTls := NewSChannelNetTls;
      {$else}
      EHttpProxyServer.RaiseUtf8('No TLS provider available', []);
      {$endif OSWINDOWS}
  end;
end;

constructor TWaptDaemon.Create(const Config: TFileName;
  Schannel, ServiceMode, Preprocess: boolean; const Defines: TRawUtf8DynArray);
var
  service: TSynDaemonSettings;
begin
  fConfig := Config;
  if fConfig <> '' then
    fConfig := ExpandFileName(fConfig);
  fSchannel := Schannel;
  fServiceMode := ServiceMode;
  fPreprocess := Preprocess;
  fDefines := Defines;
  service := TSynDaemonSettings.Create;
  service.Log := []; // runtime-log in the proxy config owns the log policy
  service.ServiceName := 'waptserver';
  service.ServiceDisplayName := 'WAPT HTTPS frontend';
  inherited Create(service);
end;

procedure TWaptDaemon.Prepare;
begin
  if fServiceMode and not SetCurrentDir(ExtractFilePath(fConfig)) then
    EHttpProxyServer.RaiseU('Cannot select the WAPT configuration directory');
  SelectTlsProvider(fSchannel);
  fProxySettings := TWaptProxySettings.Create;
  if fPreprocess then
    fProxySettings.EnableConfigPreprocessing(fDefines);
  fProxySettings.LoadVirtualHosts(fConfig);
  fProxy := TWaptProxyServer.Create(fProxySettings);
end;

procedure TWaptDaemon.CheckConfig;
begin
  try
    Prepare;
    fProxy.CheckConfig;
    ConsoleWrite('WAPT configuration is valid');
  finally
    Stop;
  end;
end;

procedure TWaptDaemon.Start;
begin
  try
    Prepare;
    fProxySettings.RuntimeLog.Apply;
    fProxy.Start;
  except
    on E: Exception do
    begin
      TSynLog.DoLog(sllError, 'Start=fail as %', [PClass(E)^]);
      Stop;
      raise;
    end;
  end;
  TSynLog.DoLog(sllInfo, 'Start=ok hosts=%', [length(fProxySettings.Hosts)]);
  if not fServiceMode then
    ConsoleWrite(['WAPT HTTPS frontend listening on ', fProxySettings.Server.Port]);
end;

procedure TWaptDaemon.Stop;
begin
  FreeAndNil(fProxy);
  FreeAndNil(fProxySettings);
end;

procedure Run;
var
  cmd: TExecutableCommandLine;
  daemon: TWaptDaemon;
  mode: TWaptMode;
  config: TFileName;
  filename, error: RawUtf8;
  defines: TRawUtf8DynArray;
  index: integer;
  schannel, preprocess, openssllibcmm, help: boolean;

  procedure Invalid(const msg: RawUtf8);
  begin
    Append(error, msg, CRLF);
  end;

  procedure SelectMode(value: TWaptMode; enabled: boolean);
  begin
    if enabled then
      if mode <> wmConsole then
        Invalid('Select only one execution mode')
      else
        mode := value;
  end;

begin
  cmd := Executable.Command;
  // Keep the existing --long-switch spelling on Windows as well as POSIX.
  cmd.Parse(CRLF, '-', '--');
  cmd.CaseSensitiveNames := true;
  cmd.ExeDescription := 'WAPT HTTPS frontend with a multi-host configuration';
  {$ifdef OSPOSIX}
  filename := cmd.ArgU(0, '#configuration file');
  {$else}
  filename := cmd.ArgU(0, '#configuration file (except --uninstall)');
  {$endif OSPOSIX}
  mode := wmConsole;
  error := '';
  SelectMode(wmCheck, cmd.Flag('check', filename,
    'validate configuration without listening'));
  {$ifdef OSPOSIX}
  SelectMode(wmRun, cmd.Flag('run', filename,
    'run in the foreground until terminated'));
  {$else}
  SelectMode(wmService, cmd.Flag('service', filename,
    'run as a Windows service (SCM)'));
  SelectMode(wmInstall, cmd.Flag('install', filename,
    'validate and install the Windows service'));
  SelectMode(wmUninstall, cmd.Option('uninstall', 'uninstall the Windows service'));
  {$endif OSPOSIX}
  schannel := cmd.Flag('schannel', filename,
    'use Windows native TLS (Windows only)');
  preprocess := cmd.Flag('preprocess', filename,
    'enable strict configuration preprocessing');
  openssllibcmm := cmd.Flag('openssl-libc-mm', filename,
    'use OpenSSL native memory manager (keep Pascal leak reporting)');
  cmd.Get(['define'], defines,
    '#NAME=value literal definition (repeatable, nonsecret)', {includeempty=}true);
  help := cmd.Option(['h', 'help'], 'display this help');
  if help then
  begin
    ConsoleWrite(cmd.FullDescription);
    exit;
  end;
  if mode = wmUninstall then
  begin
    if (length(cmd.Args) <> 0) or
      (filename <> '') or
       schannel or preprocess or openssllibcmm or
       (defines <> nil) then
      Invalid('--uninstall does not accept a configuration file or other options');
  end
  else
  begin
    if filename = '' then
      Invalid('Missing configuration file');
    if (defines <> nil) and not preprocess then
      Invalid('--define requires --preprocess');
    for index := 0 to high(defines) do
      if (pos('=', defines[index]) <= 1) or
         (copy(defines[index], 1, 2) = '--') then
        Invalid('--define expects NAME=value');
  end;
  error := error + cmd.DetectUnknown;
  if error <> '' then
  begin
    ConsoleWrite(cmd.FullDescription);
    ConsoleWrite(error, ccLightRed);
    ExitCode := 2;
    exit;
  end;
  {$ifdef USE_OPENSSL}
  // use the faster Pascal MM by default, before any OpenSSL initialization
  if openssllibcmm then
    exclude(OpenSslInitOptions, oioUsePascalMM)
  else
    include(OpenSslInitOptions, oioUsePascalMM);
  {$endif USE_OPENSSL}
  config := '';
  if filename <> '' then
    config := ExpandFileName(Utf8ToString(filename));
  daemon := TWaptDaemon.Create(config, schannel, mode in [wmService, wmInstall],
    preprocess, defines);
  try
    case mode of
      wmCheck:
        daemon.CheckConfig;
      wmConsole:
        begin
          daemon.Start;
          readln;
        end;
      {$ifdef OSPOSIX}
      wmRun:
        daemon.Command(cRun);
      {$else}
      wmService:
        daemon.Command(cNone);
      wmInstall:
        begin
          daemon.CheckConfig;
          with daemon.Settings do
          begin
            ServiceExecutable := WinQuoteCommandArg(Executable.ProgramFileName) +
                                 ' --service ' + WinQuoteCommandArg(config);
            if schannel then
              ServiceExecutable := ServiceExecutable + ' --schannel';
            if openssllibcmm then
              ServiceExecutable := ServiceExecutable + ' --openssl-libc-mm';
            if preprocess then
            begin
              ServiceExecutable := ServiceExecutable + ' --preprocess';
              for index := 0 to high(defines) do
                ServiceExecutable := ServiceExecutable + ' --define ' +
                  WinQuoteCommandArg(Utf8ToString(defines[index]));
            end;
          end;
          daemon.Command(cInstall);
        end;
      wmUninstall:
        daemon.Command(cUninstall);
      {$endif OSPOSIX}
    end;
  finally
    daemon.Free;
  end;
end;

begin
  try
    Run;
  except
    on E: Exception do
    begin
      ExitCode := 1;
      ConsoleShowFatalException(E, {WaitForEnterKey=}false);
    end;
    else
    begin
      ExitCode := 1;
      ConsoleWrite('Unexpected non-Exception object', ccLightRed);
    end;
  end;
end.

