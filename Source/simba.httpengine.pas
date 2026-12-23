{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  HTTP/1.1 over FPC sockets, HTTPS with OpenSSL. One connection per request.
  Started from FPC's fphttpclient and opensslsockets (Copyright (c) 2011 by the Free Pascal development team).
}
unit simba.httpengine;

{$i simba.inc}

interface

uses
  Classes, SysUtils, ssockets, uriparser,
  simba.base;

type
  ESimbaHTTPError = class(Exception);

  // Done counts body bytes. Total is -1 if the server sent no length.
  // Set Abort to stop, Execute then returns 0 with the body so far in Output.
  TSimbaHTTPEngineProgress = procedure(URL: String; Done, Total: Int64; var Abort: Boolean) of object;

  TSimbaHTTPEngine = class
  protected
    FURL: String;
    FSocket: TInetSocket;
    FBuffer: String;
    FBufferPos: Int32;
    FBufferLen: Int32;
    FDone: Int64;
    FTotal: Int64;
    FProxyHost: String;
    FProxyPort: Int32;
    FProxyUser: String;
    FProxyPassword: String;

    function DoProgress(Done, Total: Int64): Boolean;
    function ProxyAuthorization: String;

    procedure Connect(const Host: String; Port: Int32; TLS: Boolean);
    procedure Disconnect;
    procedure Send(const Data: String);

    function Fill: Boolean;
    function ReadLine: String;
    function ReadFields: TStringArray;
    function ReadHeaders(out Headers: TStringArray): Int32;
    // Count -1 reads until the server closes
    procedure ReadBody(Output: TStream; Count: Int64);
    procedure ReadChunkedBody(Output: TStream);
    procedure ReadResponseBody(Output: TStream; const Headers: TStringArray);

    function RequestHead(const Method: String; const URI: TURI; TLS: Boolean; const Headers: TStringArray; BodyLength: Int64): String;
    function DoRequest(const Method: String; const Headers: TStringArray; const Body: String; Output: TStream; out ResponseHeaders: TStringArray): Int32;
  public
    Timeout: Int32; // milliseconds, the longest wait to connect and for each read or write. 0 waits forever.
    OnProgress: TSimbaHTTPEngineProgress;

    property URL: String read FURL; // after redirects
    property ProxyHost: String read FProxyHost;
    property ProxyPort: Int32 read FProxyPort;
    property ProxyUser: String read FProxyUser;
    property ProxyPassword: String read FProxyPassword;

    constructor Create;
    destructor Destroy; override;

    // "Host:Port" or "Host:Port User:Password". The password is the rest, so it may hold ':' and ' '.
    procedure SetProxy(const Value: String);

    // Method and Headers ("Name: Value") are already checked by the client.
    function Execute(const Method, RequestURL: String; const Headers: TStringArray; const Body: String; Output: TStream; out ResponseHeaders: TStringArray): Int32; virtual;
  end;

function HeaderIndex(const Headers: TStringArray; const Name: String): Int32;
function HeaderValue(const Headers: TStringArray; const Name: String): String;

// RFC 3986: all but letters, digits and -._~ becomes %XX, so the result is safe in a path or query
function URLEncode(const S: String): String;
// %XX becomes the byte, a malformed % is kept. + stays +.
function URLDecode(const S: String): String;

implementation

uses
  Math, sockets, openssl, opensslsockets, base64,
  simba.openssl;

const
  CRLF = #13#10;
  BUFFER_SIZE = 64 * 1024;
  MAX_LINE = 32 * 1024;
  MAX_HEADERS = 256;
  MAX_REDIRECTS = 16;
  HEX_DIGITS = ['0'..'9', 'A'..'F', 'a'..'f'];

type
  ESimbaHTTPAborted = class(Exception);

  // OpenSSL with the handshake left to StartTLS, so it can follow a proxy's CONNECT reply.
  // Until then Send and Recv are plain.
  TSimbaTLSHandler = class(TOpenSSLSocketHandler)
  public
    HostName: String; // for SNI, Socket.Host is the proxy when there is one

    function Connect: Boolean; override;
    function StartTLS: Boolean;
    // -1 on an error or timeout
    function Send(const Buffer; Count: Integer): Integer; override;
    function Recv(const Buffer; Count: Integer): Integer; override;
  end;

function TSimbaTLSHandler.Connect: Boolean;
begin
  Result := True;
end;

function TSimbaTLSHandler.StartTLS: Boolean;
var
  SNI: AnsiString;
begin
  Result := InitContext(False) and CheckSSL(SSL.SetFD(Socket.Handle));
  if Result then
  begin
    SNI := LowerCase(HostName);
    if SNI.EndsWith('.') then
      SetLength(SNI, Length(SNI) - 1);
    if (StrToHostAddr(SNI).s_addr = 0) then
      SSL.Ctrl(SSL_CTRL_SET_TLSEXT_HOSTNAME, TLSEXT_NAMETYPE_host_name, PAnsiChar(SNI));

    Result := CheckSSL(SSL.Connect()) and DoVerifyCert();
    if Result then
      SetSSLActive(True);
  end;
end;

function TSimbaTLSHandler.Send(const Buffer; Count: Integer): Integer;
var
  E: Integer;
begin
  if (not SSLActive) then
    Exit(fpSend(Socket.Handle, @Buffer, Count, 0));

  repeat
    Result := SSL.Write(@Buffer, Count);
    if (Result > 0) then
      Exit;

    E := SSL.GetError(Result);
    if ((E <> SSL_ERROR_WANT_READ) and (E <> SSL_ERROR_WANT_WRITE)) or (Socket.IOTimeout > 0) then
      Exit(-1);
  until False;
end;

function TSimbaTLSHandler.Recv(const Buffer; Count: Integer): Integer;
var
  E: Integer;
begin
  if (not SSLActive) then
    Exit(fpRecv(Socket.Handle, @Buffer, Count, 0));

  repeat
    Result := SSL.Read(@Buffer, Count);
    if (Result > 0) then
      Exit;

    E := SSL.GetError(Result);
    if (E = SSL_ERROR_WANT_READ) or (E = SSL_ERROR_WANT_WRITE) then
    begin
      if (Socket.IOTimeout > 0) then
        Exit(-1);
    end
    else if (E = SSL_ERROR_ZERO_RETURN) or (Result = 0) then
      Exit(0)
    else
      Exit(-1);
  until False;
end;

function WithoutHeaders(const Headers: TStringArray; const Names: array of String): TStringArray;
var
  Header, Name: String;
  Keep: Boolean;
begin
  Result := [];
  for Header in Headers do
  begin
    Keep := True;
    for Name in Names do
      if (HeaderIndex([Header], Name) > -1) then
        Keep := False;
    if Keep then
      Result += [Header];
  end;
end;

function RedirectLocation(Status: Int32; const Headers: TStringArray): String;
begin
  if (Status = 301) or (Status = 302) or (Status = 303) or (Status = 307) or (Status = 308) then
    Result := HeaderValue(Headers, 'Location')
  else
    Result := '';
end;

// ParseURI, but the query starts at the first '?' where that takes the last. Nothing is decoded.
function ParseURL(const URL: String): TURI;
var
  S: String;
  I: Int32;
begin
  S := URL;
  I := Pos('#', S);
  if (I > 0) then
    SetLength(S, I - 1);

  I := Pos('?', S);
  if (I > 0) then
  begin
    Result := ParseURI(Copy(S, 1, I - 1), False);
    Result.Params := Copy(S, I + 1);
  end else
    Result := ParseURI(S, False);
end;

function RemoveDotSegments(const Path: String): String;
var
  Parts: TStringArray;
  I: Int32;
begin
  Result := '';

  Parts := Path.Split(['/']);
  for I := 1 to High(Parts) do
    if (Parts[I] = '.') or (Parts[I] = '..') then
    begin
      if (Parts[I] = '..') then
        Result := Copy(Result, 1, LastDelimiter('/', Result) - 1);
      if (I = High(Parts)) then
        Result += '/';
    end else
      Result += '/' + Parts[I];
end;

// A Location header against the URL that sent it (RFC 3986 5.2).
// uriparser's ResolveRelativeURI decodes both, turning %26 into & and %2F into /
function ResolveLocation(const Base, Location: String): String;
var
  URI: TURI;
  BasePath, Path, Tail: String;
  I: Int32;
begin
  if IsAbsoluteURI(Location) then
    Exit(Location);
  if (Location[1] = '#') then
    Exit(Base);
  if Location.StartsWith('//') then
    Exit(Copy(Base, 1, Pos('//', Base) - 1) + Location);

  Path := Location;
  Tail := '';
  I := Location.IndexOfAny(['?', '#']);
  if (I > -1) then
  begin
    Path := Copy(Location, 1, I);
    Tail := Copy(Location, I + 1);
  end;

  URI := ParseURL(Base);
  BasePath := URI.Path + URI.Document;
  if (Path = '') then
    Path := BasePath
  else if (Path[1] <> '/') then
    Path := Copy(BasePath, 1, LastDelimiter('/', BasePath)) + Path;
  if (Path = '') or (Path[1] <> '/') then
    Path := '/' + Path;

  I := Pos('//', Base) + 2;
  while (I <= Length(Base)) and (not (Base[I] in ['/', '?', '#'])) do
    Inc(I);
  Result := Copy(Base, 1, I - 1) + RemoveDotSegments(Path) + Tail;
end;

function EncodeTarget(const S: String): String;
var
  C: Char;
begin
  Result := '';
  for C in S do
    if (C <= ' ') or (C >= #127) then
      Result += '%' + IntToHex(Ord(C), 2)
    else
      Result += C;
end;

function RequestTarget(const URI: TURI): String;
begin
  Result := EncodeTarget(URI.Path + URI.Document);
  if (Result = '') or (Result[1] <> '/') then
    Result := '/' + Result;
  if (URI.Params <> '') then
    Result += '?' + EncodeTarget(URI.Params);
end;

function IsChunked(const TransferEncoding: String): Boolean;
var
  Codings: TStringArray;
begin
  Codings := TransferEncoding.Split([',']);
  Result := (Length(Codings) > 0) and SameText(Trim(Codings[High(Codings)]), 'chunked');
end;

function ContentLength(const Headers: TStringArray; const URL: String): Int64;
var
  S: String;
  C: Char;
begin
  S := HeaderValue(Headers, 'Content-Length');
  if (S = '') then
    Exit(-1);
  for C in S do
    if (Length(S) > 18) or (not (C in ['0'..'9'])) then
      raise ESimbaHTTPError.CreateFmt('"%s" sent an invalid Content-Length "%s"', [URL, Copy(S, 1, 50)]);

  Result := StrToInt64(S);
end;

function TSimbaHTTPEngine.DoProgress(Done, Total: Int64): Boolean;
begin
  Result := False;
  if Assigned(OnProgress) then
    OnProgress(FURL, Done, Total, Result);
end;

function TSimbaHTTPEngine.ProxyAuthorization: String;
begin
  if (ProxyUser <> '') then
    Result := 'Proxy-Authorization: Basic ' + EncodeStringBase64(ProxyUser + ':' + ProxyPassword) + CRLF
  else
    Result := '';
end;

procedure TSimbaHTTPEngine.Connect(const Host: String; Port: Int32; TLS: Boolean);
var
  Handler: TSocketHandler; // TInetSocket connects at once without one
  TLSHandler: TSimbaTLSHandler;
  Address: String;
  Reply: TStringArray;
  Status: Int32;
begin
  TLSHandler := nil;
  if TLS then
  begin
    LoadSSL();

    TLSHandler := TSimbaTLSHandler.Create();
    TLSHandler.HostName := Host;
    Handler := TLSHandler;
  end else
    Handler := TSocketHandler.Create();

  if (ProxyHost <> '') then
    FSocket := TInetSocket.Create(ProxyHost, ProxyPort, Handler)
  else
    FSocket := TInetSocket.Create(Host, Port, Handler);
  FSocket.ConnectTimeout := Timeout;
  FSocket.IOTimeout := Timeout;
  FSocket.Connect();

  FBufferPos := 1;
  FBufferLen := 0;

  if TLS and (ProxyHost <> '') then
  begin
    Address := Host + ':' + IntToStr(Port);
    Send('CONNECT ' + Address + ' HTTP/1.1' + CRLF + 'Host: ' + Address + CRLF + ProxyAuthorization() + CRLF);

    Status := ReadHeaders(Reply);
    if (Status < 200) or (Status > 299) then
      raise ESimbaHTTPError.CreateFmt('Proxy "%s" refused to connect to "%s" (status %d)', [ProxyHost, Host, Status]);
    // the TLS handshake reads the socket, so nothing may be left in our buffer
    if (FBufferPos <= FBufferLen) then
      raise ESimbaHTTPError.CreateFmt('Proxy "%s" sent data after its reply', [ProxyHost]);
  end;

  if TLS and (not TLSHandler.StartTLS()) then
    raise ESimbaHTTPError.CreateFmt('TLS handshake with "%s" failed', [Host]);
end;

procedure TSimbaHTTPEngine.Disconnect;
begin
  FreeAndNil(FSocket);
end;

procedure TSimbaHTTPEngine.Send(const Data: String);
var
  P, Count: Int32;
begin
  P := 1;
  while (P <= Length(Data)) do
  begin
    Count := FSocket.Write(Data[P], Min(Length(Data) - P + 1, BUFFER_SIZE));
    if (Count <= 0) then
      raise ESimbaHTTPError.CreateFmt('Sending to "%s" failed or timed out', [FURL]);
    P += Count;
  end;
end;

function TSimbaHTTPEngine.Fill: Boolean;
var
  Count: Int32;
begin
  Count := FSocket.Read(FBuffer[1], Length(FBuffer));
  if (Count < 0) then
    raise ESimbaHTTPError.CreateFmt('Reading from "%s" failed or timed out', [FURL]);

  FBufferPos := 1;
  FBufferLen := Count;

  Result := (Count > 0);
end;

function TSimbaHTTPEngine.ReadLine: String;
var
  P: Int32;
begin
  Result := '';

  repeat
    if (FBufferPos > FBufferLen) and (not Fill()) then
      raise ESimbaHTTPError.CreateFmt('"%s" closed the connection mid response', [FURL]);

    P := IndexByte(FBuffer[FBufferPos], FBufferLen - FBufferPos + 1, 10);
    if (P > -1) then
    begin
      Result += Copy(FBuffer, FBufferPos, P);
      FBufferPos += P + 1;
    end else
    begin
      Result += Copy(FBuffer, FBufferPos, FBufferLen - FBufferPos + 1);
      FBufferPos := FBufferLen + 1;
    end;

    if (Length(Result) > MAX_LINE) then
      raise ESimbaHTTPError.CreateFmt('"%s" sent a header line over %d bytes', [FURL, MAX_LINE]);
  until (P > -1);

  if (Result <> '') and (Result[Length(Result)] = #13) then
    SetLength(Result, Length(Result) - 1);
end;

function TSimbaHTTPEngine.ReadFields: TStringArray;
var
  Line: String;
  Lines: Int32;
begin
  Result := [];
  Lines := 0;

  repeat
    Line := ReadLine();
    if (Line = '') then
      Break;

    Inc(Lines);
    if (Lines > MAX_HEADERS) then
      raise ESimbaHTTPError.CreateFmt('"%s" sent over %d header lines', [FURL, MAX_HEADERS]);

    if (Line[1] in [' ', #9]) and (Length(Result) > 0) then
      Result[High(Result)] := Result[High(Result)] + ' ' + Trim(Line)
    else
      Result += [Line];
  until False;
end;

function TSimbaHTTPEngine.ReadHeaders(out Headers: TStringArray): Int32;
var
  Line: String;
  P: Int32;
begin
  repeat
    Line := ReadLine();
    P := Pos(' ', Line);
    Result := -1;
    if Line.StartsWith('HTTP/', True) and (P > 0) and (Length(Line) >= P + 3) and ((Length(Line) = P + 3) or (Line[P + 4] = ' ')) then
      Result := StrToIntDef(Copy(Line, P + 1, 3), -1);
    if (Result < 100) then
      raise ESimbaHTTPError.CreateFmt('"%s" sent an invalid status line "%s"', [FURL, Copy(Line, 1, 50)]);

    Headers := ReadFields();
  until (Result >= 200) or (Result = 101);
end;

procedure TSimbaHTTPEngine.ReadBody(Output: TStream; Count: Int64);
var
  N: Int64;
begin
  while (Count <> 0) do
  begin
    if (FBufferPos > FBufferLen) and (not Fill()) then
    begin
      if (Count > 0) then
        raise ESimbaHTTPError.CreateFmt('"%s" closed the connection mid response', [FURL]);
      Exit;
    end;

    N := FBufferLen - FBufferPos + 1;
    if (Count > 0) and (N > Count) then
      N := Count;
    Output.WriteBuffer(FBuffer[FBufferPos], N);
    Inc(FBufferPos, N);
    if (Count > 0) then
      Count -= N;

    FDone += N;
    if DoProgress(FDone, FTotal) then
      raise ESimbaHTTPAborted.Create('');
  end;
end;

procedure TSimbaHTTPEngine.ReadChunkedBody(Output: TStream);
var
  Line: String;
  Size: Int64;
  I: Int32;
begin
  repeat
    Line := ReadLine();
    I := 1;
    while (I <= Length(Line)) and (Line[I] in HEX_DIGITS) do
      Inc(I);
    // 1 to 15 digits, so it fits, then the end or an extension
    if (I = 1) or (I > 16) or ((I <= Length(Line)) and (not (Line[I] in [';', ' ']))) then
      raise ESimbaHTTPError.CreateFmt('"%s" sent an invalid chunk size "%s"', [FURL, Copy(Line, 1, 20)]);

    Size := StrToInt64('$' + Copy(Line, 1, I - 1));
    if (Size = 0) then
      Break;
    ReadBody(Output, Size);
    if (ReadLine() <> '') then
      raise ESimbaHTTPError.CreateFmt('"%s" sent a chunk without its line end', [FURL]);
  until False;

  ReadFields(); // trailer, unused
end;

// Transfer-Encoding wins over Content-Length. Without chunked last, the body runs to the close.
procedure TSimbaHTTPEngine.ReadResponseBody(Output: TStream; const Headers: TStringArray);
var
  TransferEncoding: String;
begin
  TransferEncoding := HeaderValue(Headers, 'Transfer-Encoding');

  FDone := 0;
  FTotal := -1;
  if (HeaderIndex(Headers, 'Transfer-Encoding') = -1) then
    FTotal := ContentLength(Headers, FURL);

  if IsChunked(TransferEncoding) then
    ReadChunkedBody(Output)
  else
    ReadBody(Output, FTotal);
end;

function TSimbaHTTPEngine.RequestHead(const Method: String; const URI: TURI; TLS: Boolean; const Headers: TStringArray; BodyLength: Int64): String;
var
  Host, Header: String;
begin
  Host := URI.Host;
  if (URI.Port <> 0) then
    Host += ':' + IntToStr(URI.Port);

  if (ProxyHost <> '') and (not TLS) then
    Result := Method + ' http://' + Host + RequestTarget(URI) + ' HTTP/1.1' + CRLF + ProxyAuthorization()
  else
    Result := Method + ' ' + RequestTarget(URI) + ' HTTP/1.1' + CRLF;

  if (HeaderIndex(Headers, 'Host') = -1) then
    Result += 'Host: ' + Host + CRLF;
  if (URI.Username <> '') and (HeaderIndex(Headers, 'Authorization') = -1) then
    Result += 'Authorization: Basic ' + EncodeStringBase64(URLDecode(URI.Username) + ':' + URLDecode(URI.Password)) + CRLF;
  if ((BodyLength > 0) or (Method = 'POST') or (Method = 'PUT') or (Method = 'PATCH')) and (HeaderIndex(Headers, 'Content-Length') = -1) then
    Result += 'Content-Length: ' + IntToStr(BodyLength) + CRLF;
  if (HeaderIndex(Headers, 'Connection') = -1) then
    Result += 'Connection: close' + CRLF;
  for Header in Headers do
    Result += Header + CRLF;
  Result += CRLF;
end;

function TSimbaHTTPEngine.DoRequest(const Method: String; const Headers: TStringArray; const Body: String; Output: TStream; out ResponseHeaders: TStringArray): Int32;
var
  URI: TURI;
  Scheme: String;
  Port: Int32;
  TLS: Boolean;
  C: Char;
begin
  URI := ParseURL(FURL);
  Scheme := LowerCase(URI.Protocol);
  if (Scheme <> 'http') and (Scheme <> 'https') then
    raise ESimbaHTTPError.CreateFmt('URL "%s" must start with http:// or https://', [FURL]);
  if (URI.Host = '') then
    raise ESimbaHTTPError.CreateFmt('URL "%s" has no host', [FURL]);
  for C in URI.Host do
    if (C <= ' ') or (C = #127) then // it goes in the request as given
      raise ESimbaHTTPError.CreateFmt('URL "%s" has an invalid host', [FURL]);

  TLS := (Scheme = 'https');
  Port := URI.Port;
  if (Port = 0) then
    if TLS then
      Port := 443
    else
      Port := 80;

  try
    Connect(URI.Host, Port, TLS);
    Send(RequestHead(Method, URI, TLS, Headers, Length(Body)));
    Send(Body);

    Result := ReadHeaders(ResponseHeaders);
    if (Method <> 'HEAD') and (Result <> 101) and (Result <> 204) and (Result <> 304) and (RedirectLocation(Result, ResponseHeaders) = '') then
    try
      ReadResponseBody(Output, ResponseHeaders);
    except
      on ESimbaHTTPAborted do
        Result := 0;
    end;
  finally
    Disconnect();
  end;
end;

constructor TSimbaHTTPEngine.Create;
begin
  inherited Create();

  Timeout := 30000;
  SetLength(FBuffer, BUFFER_SIZE);
end;

destructor TSimbaHTTPEngine.Destroy;
begin
  Disconnect();

  inherited Destroy();
end;

procedure TSimbaHTTPEngine.SetProxy(const Value: String);
var
  Address: String;
  I: Int32;
begin
  Address := Value;
  I := Pos(' ', Value);
  if (I > 0) then
  begin
    Address := Copy(Value, 1, I - 1);
    FProxyUser := Copy(Value, I + 1);
    I := Pos(':', FProxyUser);
    if (I > 0) then
    begin
      FProxyPassword := Copy(FProxyUser, I + 1);
      SetLength(FProxyUser, I - 1);
    end;
  end;

  I := Pos(':', Address);
  if (I < 2) or (not TryStrToInt(Copy(Address, I + 1), FProxyPort)) or (FProxyPort < 1) or (FProxyPort > 65535) then
    raise ESimbaHTTPError.CreateFmt('Proxy must be "Host:Port" or "Host:Port User:Password", got "%s"', [Value]);
  FProxyHost := Copy(Address, 1, I - 1);
end;

// 301, 302 and 303: GET the new URL without the body (HEAD stays HEAD). 307 and 308: send the same request again.
// Host, Authorization and Cookie are not sent on to another host.
function TSimbaHTTPEngine.Execute(const Method, RequestURL: String; const Headers: TStringArray; const Body: String; Output: TStream; out ResponseHeaders: TStringArray): Int32;
var
  CurMethod, CurBody, Location: String;
  CurHeaders: TStringArray;
  Redirects: Int32;
begin
  FURL := RequestURL;
  CurMethod := UpperCase(Method);
  CurHeaders := Headers;
  CurBody := Body;
  Redirects := 0;

  repeat
    Result := DoRequest(CurMethod, CurHeaders, CurBody, Output, ResponseHeaders);

    Location := RedirectLocation(Result, ResponseHeaders);
    if (Location = '') then
      Break;

    Inc(Redirects);
    if (Redirects > MAX_REDIRECTS) then
      raise ESimbaHTTPError.CreateFmt('Request to "%s" redirected more than %d times', [RequestURL, MAX_REDIRECTS]);
    Location := ResolveLocation(FURL, Location);

    if (not SameText(ParseURL(Location).Host, ParseURL(FURL).Host)) then
      CurHeaders := WithoutHeaders(CurHeaders, ['Host', 'Authorization', 'Cookie']);
    if (Result = 301) or (Result = 302) or (Result = 303) then
    begin
      if (CurMethod <> 'HEAD') then
        CurMethod := 'GET';
      CurBody := '';
      CurHeaders := WithoutHeaders(CurHeaders, ['Content-Type', 'Content-Length']);
    end;

    FURL := Location;
  until False;
end;

function HeaderIndex(const Headers: TStringArray; const Name: String): Int32;
var
  I: Int32;
begin
  for I := 0 to High(Headers) do
    if (Pos(':', Headers[I]) = Length(Name) + 1) and SameText(Copy(Headers[I], 1, Length(Name)), Name) then
      Exit(I);
  Result := -1;
end;

function HeaderValue(const Headers: TStringArray; const Name: String): String;
var
  I: Int32;
begin
  I := HeaderIndex(Headers, Name);
  if (I > -1) then
    Result := Trim(Copy(Headers[I], Length(Name) + 2))
  else
    Result := '';
end;

function URLEncode(const S: String): String;
const
  HEX: array[0..15] of Char = '0123456789ABCDEF';
var
  I, N: Int32;
  C: Char;
begin
  SetLength(Result, Length(S) * 3);
  N := 0;
  for I := 1 to Length(S) do
  begin
    C := S[I];
    if (C in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~']) then
    begin
      Result[N + 1] := C;
      Inc(N);
    end else
    begin
      Result[N + 1] := '%';
      Result[N + 2] := HEX[Ord(C) shr 4];
      Result[N + 3] := HEX[Ord(C) and 15];
      Inc(N, 3);
    end;
  end;
  SetLength(Result, N);
end;

function URLDecode(const S: String): String;
var
  I, N: Int32;
begin
  SetLength(Result, Length(S));
  N := 0;
  I := 1;
  while (I <= Length(S)) do
  begin
    Inc(N);
    if (S[I] = '%') and (I + 2 <= Length(S)) and (S[I + 1] in HEX_DIGITS) and (S[I + 2] in HEX_DIGITS) then
    begin
      Result[N] := Char(StrToInt('$' + S[I + 1] + S[I + 2]));
      Inc(I, 3);
    end else
    begin
      Result[N] := S[I];
      Inc(I);
    end;
  end;
  SetLength(Result, N);
end;

end.
