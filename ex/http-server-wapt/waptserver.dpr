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
  mormot.net.sock,
  mormot.net.proxy,
  {$ifdef USE_OPENSSL}
  mormot.lib.openssl11,
  mormot.crypt.openssl,
  {$endif USE_OPENSSL}
  waptproxy;

var
  settings: TWaptProxySettings;
  server: TWaptProxyServer;

begin
  if (ParamCount < 1) or (ParamCount > 2) or
     ((ParamCount = 2) and (ParamStr(2) <> '--schannel')) then
  begin
    writeln('Usage: waptserver <waptserver.hjson> [--schannel]');
    Halt(2);
  end;
  if ParamCount = 2 then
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
  settings := TWaptProxySettings.Create;
  try
    settings.LoadVirtualHosts(ParamStr(1));
    settings.RuntimeLog.Apply;
    server := TWaptProxyServer.Create(settings);
    try
      try
        server.Start;
      except
        TSynLog.DoLog(sllError, 'Start result=fail', []);
        raise;
      end;
      TSynLog.DoLog(sllNewRun, 'Start result=ok hosts=%',
        [length(settings.Hosts)]);
      writeln('WAPT HTTPS frontend listening on ', settings.Server.Port);
      Flush(Output);
      readln;
    finally
      server.Free;
    end;
  finally
    settings.Free;
  end;
end.
