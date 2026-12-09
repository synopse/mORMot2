/// Run the WAPT HTTPS frontend with an HJson or JSON route array
program waptserver;

{$I ..\..\src\mormot.defines.inc}

uses
  {$I ..\..\src\mormot.uses.inc}
  sysutils,
  mormot.core.base,
  mormot.core.os,
  mormot.core.unicode,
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
  if ParamCount <> 5 then
  begin
    writeln('Usage: waptserver <routes.hjson> <address:port> <certificate.pem> <key.pem> <client-ca.pem>');
    Halt(2);
  end;
  {$ifdef USE_OPENSSL}
  RegisterOpenSsl;
  if not OpenSslIsAvailable then
    EHttpProxyServer.RaiseUtf8('WAPT certificate subject formatting requires OpenSSL', []);
  {$else}
  EHttpProxyServer.RaiseUtf8('WAPT certificate subject formatting requires OpenSSL', []);
  {$endif USE_OPENSSL}
  settings := TWaptProxySettings.Create;
  try
    settings.LoadRoutes(ParamStr(1));
    settings.Server.Port := StringToUtf8(ParamStr(2));
    settings.Server.CertificateFile := ParamStr(3);
    settings.Server.PrivateKeyFile := ParamStr(4);
    settings.Server.CACertificatesFile := ParamStr(5);
    settings.Server.OptionalClientCertificates := true;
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
