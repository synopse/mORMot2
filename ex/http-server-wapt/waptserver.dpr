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
  mormot.app.daemon,
  mormot.net.sock,
  mormot.net.proxy,
  {$ifdef USE_OPENSSL}
  mormot.lib.openssl11,
  mormot.crypt.openssl,
  {$endif USE_OPENSSL}
  waptproxy;

type
  TWaptMode = (wmConsole, wmCheck, wmRun, wmService, wmInstall, wmUninstall);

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
    writeln('WAPT configuration is valid');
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
    TSynLog.DoLog(sllError, 'Start result=fail', []);
    Stop;
    raise;
  end;
  TSynLog.DoLog(sllNewRun, 'Start result=ok hosts=%',
    [length(fProxySettings.Hosts)]);
  if not fServiceMode then
  begin
    writeln('WAPT HTTPS frontend listening on ', fProxySettings.Server.Port);
    Flush(Output);
  end;
end;

procedure TWaptDaemon.Stop;
begin
  FreeAndNil(fProxy);
  FreeAndNil(fProxySettings);
end;

procedure Usage;
begin
  writeln('Usage: waptserver <waptserver.hjson> [options]');
  writeln('       waptserver --check <waptserver.hjson> [options]');
  {$ifdef OSPOSIX}
  writeln('       waptserver --run <waptserver.hjson> [options]');
  {$else}
  writeln('       waptserver --install <waptserver.hjson> [options]');
  writeln('       waptserver --uninstall');
  writeln('  --schannel              use Windows native TLS');
  {$endif OSPOSIX}
  writeln('  --preprocess            enable strict configuration preprocessing');
  writeln('  --define NAME=value     literal definition (repeatable, nonsecret)');
  Halt(2);
end;

{$ifdef OSWINDOWS}
// Quote one Windows command-line argument (including trailing backslashes).
// The SCM stores the complete command line, not an argv array.
function QuoteServiceArg(const Arg: string): string;
var
  i, n: integer;
begin
  result := '"';
  n := 0;
  for i := 1 to length(Arg) do
    if Arg[i] = '\' then
      inc(n)
    else
    begin
      if Arg[i] = '"' then
        n := 2 * n + 1;
      result := result + StringOfChar('\', n) + Arg[i];
      n := 0;
    end;
  result := result + StringOfChar('\', 2 * n) + '"';
end;
{$endif OSWINDOWS}

var
  daemon: TWaptDaemon;
  mode: TWaptMode;
  config: TFileName;
  arg: string;
  defines: TRawUtf8DynArray;
  index: integer;
  schannel, preprocess: boolean;

begin
  if ParamCount = 0 then
    Usage;
  index := 2;
  mode := wmConsole;
  if ParamStr(1) = '--check' then
    mode := wmCheck
  {$ifdef OSPOSIX}
  else if ParamStr(1) = '--run' then
    mode := wmRun
  {$else}
  else if ParamStr(1) = '--service' then
    mode := wmService
  else if ParamStr(1) = '--install' then
    mode := wmInstall
  else if ParamStr(1) = '--uninstall' then
    mode := wmUninstall
  {$endif OSPOSIX}
  else
    index := 1;
  schannel := false;
  preprocess := false;
  if mode = wmUninstall then
  begin
    if ParamCount <> 1 then
      Usage;
  end
  else
  begin
    while index <= ParamCount do
    begin
      arg := ParamStr(index);
      if (arg = '--schannel') and not schannel then
        schannel := true
      else if (arg = '--preprocess') and not preprocess then
        preprocess := true
      else if arg = '--define' then
      begin
        inc(index);
        if index > ParamCount then
          Usage;
        arg := ParamStr(index);
        if (pos('=', arg) <= 1) or (copy(arg, 1, 2) = '--') then
          Usage;
        SetLength(defines, length(defines) + 1);
        defines[high(defines)] := StringToUtf8(arg);
      end
      else if (config = '') and (arg <> '') and (copy(arg, 1, 2) <> '--') then
        config := arg
      else
        Usage;
      inc(index);
    end;
    if (config = '') or ((defines <> nil) and not preprocess) then
      Usage;
    config := ExpandFileName(config);
  end;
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
            ServiceExecutable := QuoteServiceArg(Executable.ProgramFileName) +
              ' --service ' + QuoteServiceArg(config);
            if schannel then
              ServiceExecutable := ServiceExecutable + ' --schannel';
            if preprocess then
            begin
              ServiceExecutable := ServiceExecutable + ' --preprocess';
              for index := 0 to high(defines) do
                ServiceExecutable := ServiceExecutable + ' --define ' +
                  QuoteServiceArg(Utf8ToString(defines[index]));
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
end.
