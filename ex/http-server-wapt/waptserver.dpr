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
    fSchannel, fServiceMode: boolean;
    fProxySettings: TWaptProxySettings;
    fProxy: TWaptProxyServer;
    procedure Prepare;
  public
    constructor Create(const Config: TFileName; Schannel, ServiceMode: boolean); reintroduce;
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

constructor TWaptDaemon.Create(const Config: TFileName; Schannel, ServiceMode: boolean);
var
  service: TSynDaemonSettings;
begin
  fConfig := Config;
  if fConfig <> '' then
    fConfig := ExpandFileName(fConfig);
  fSchannel := Schannel;
  fServiceMode := ServiceMode;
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
  writeln('Usage: waptserver <waptserver.hjson> [--schannel]');
  writeln('       waptserver --check <waptserver.hjson> [--schannel]');
  {$ifdef OSPOSIX}
  writeln('       waptserver --run <waptserver.hjson>');
  {$else}
  writeln('       waptserver --install <waptserver.hjson> [--schannel]');
  writeln('       waptserver --uninstall');
  {$endif OSPOSIX}
  Halt(2);
end;

var
  daemon: TWaptDaemon;
  mode: TWaptMode;
  config: TFileName;
  index: integer;
  schannel: boolean;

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
  if mode = wmUninstall then
  begin
    if ParamCount <> 1 then
      Usage;
  end
  else
  begin
    config := ParamStr(index);
    schannel := ParamStr(index + 1) = '--schannel';
    if (config = '') or (copy(config, 1, 2) = '--') or
       (ParamCount <> index + ord(schannel)) then
      Usage;
    config := ExpandFileName(config);
  end;
  daemon := TWaptDaemon.Create(config, schannel, mode in [wmService, wmInstall]);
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
            ServiceExecutable := '"' + Executable.ProgramFileName +
              '" --service "' + config + '"';
            if schannel then
              ServiceExecutable := ServiceExecutable + ' --schannel';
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
