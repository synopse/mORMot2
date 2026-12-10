/// Run the WAPT HTTPS frontend with a multi-host configuration
program waptserver;

{$I ..\..\src\mormot.defines.inc}

uses
  {$I ..\..\src\mormot.uses.inc}
  sysutils,
  mormot.core.base,
  mormot.core.os,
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
  {$ifdef USE_OPENSSL}
  RegisterOpenSsl;
  if not OpenSslIsAvailable then
    EHttpProxyServer.RaiseUtf8('WAPT certificate subject formatting requires OpenSSL', []);
  {$else}
  EHttpProxyServer.RaiseUtf8('WAPT certificate subject formatting requires OpenSSL', []);
  NewNetTls := NewOpenSslNetTls;
  {$endif USE_OPENSSL}
  if ParamCount = 2 then
    {$ifdef OSWINDOWS}
    NewNetTls := NewSChannelNetTls;
    {$else}
    EHttpProxyServer.RaiseUtf8('SChannel requires Windows', []);
    {$endif OSWINDOWS}
  settings := TWaptProxySettings.Create;
  try
    settings.LoadVirtualHosts(ParamStr(1));
    server := TWaptProxyServer.Create(settings);
    try
      server.Start;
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
