{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.httpclient;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  simba.baseclass,
  simba.httpengine
  {$IFDEF DARWIN},
  simba.httpengine_cocoa
  {$ENDIF};

var
  HTTP_USER_AGENT: String; // sent unless a request gives its own

const
  HTTP_ABORTED = 0; // OnProgress abort
  HTTP_OK = 200;
  HTTP_CREATED = 201;
  HTTP_NO_CONTENT = 204;
  HTTP_PARTIAL_CONTENT = 206;
  HTTP_NOT_MODIFIED = 304;
  HTTP_BAD_REQUEST = 400;
  HTTP_UNAUTHORIZED = 401;
  HTTP_FORBIDDEN = 403;
  HTTP_NOT_FOUND = 404;
  HTTP_TOO_MANY_REQUESTS = 429;
  HTTP_INTERNAL_SERVER_ERROR = 500;
  HTTP_BAD_GATEWAY = 502;
  HTTP_SERVICE_UNAVAILABLE = 503;
  HTTP_GATEWAY_TIMEOUT = 504;

type
  PSimbaHTTPResponse = ^TSimbaHTTPResponse;
  TSimbaHTTPResponse = record
  private
    function GetHeader(Name: String): String;
  public
    Status: Int32;
    URL: String; // after redirects
    Headers: TStringArray; // "Name: Value"
    Body: String;

    property Header[Name: String]: String read GetHeader;
  end;

  TSimbaHTTPProgressEvent = procedure(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean) of object;

  TSimbaHTTPClient = class(TSimbaBaseClass)
  protected
    // Only settings, engine is created per request for thread safety
    FTimeout: Int32;
    FProxy: String;
    FSender: Pointer;
    FOnProgress: TSimbaHTTPProgressEvent;

    function DoRequest(const Method, URL, Data, ContentType: String; const Headers: TStringArray; Stream: TStream = nil): TSimbaHTTPResponse;
    procedure DoProgress(URL: String; Done, Total: Int64; var Abort: Boolean);

    function NewEngine: TSimbaHTTPEngine;
  public
    constructor Create; reintroduce;

    // Headers are "Name: Value", sent with this request only. Nothing carries over between requests
    function Request(Method, URL: String; Data: String = ''; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function Get(URL: String; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function Head(URL: String; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function DownloadFile(URL, FileName: String; Headers: TStringArray = nil): TSimbaHTTPResponse;

    function Post(URL, Data: String; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function Put(URL, Data: String; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function Patch(URL, Data: String; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function Delete(URL: String; Data: String = ''; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function Options(URL: String; Data: String = ''; Headers: TStringArray = nil): TSimbaHTTPResponse;

    // Data is already url encoded: "a=1&b=2"
    function PostForm(URL, Data: String; Headers: TStringArray = nil): TSimbaHTTPResponse;
    function PostFormFile(URL, FieldName, FileName: String; Headers: TStringArray = nil): TSimbaHTTPResponse;

    // in milliseconds - timeout for connect and for each read or write
    property Timeout: Int32 read FTimeout write FTimeout;
    // "Host:Port" or "Host:Port User:Password"
    property Proxy: String read FProxy write FProxy;
    // what callbacks get as Sender (for scripts)
    property Sender: Pointer read FSender write FSender;
    // Total is -1 if the server sent no length
    property OnProgress: TSimbaHTTPProgressEvent read FOnProgress write FOnProgress;
  end;

  function Download(URL: String): String;
  // True if the status is 2xx, else there is no file
  function DownloadFile(URL, FileName: String): Boolean;

implementation

uses
  simba.vartype_string,
  simba.fs;

procedure CheckRequest(const Method: String; const Headers: TStringArray);
var
  Header: String;
  C: Char;
begin
  if (Method = '') then
    raise ESimbaHTTPError.Create('Request method is empty');
  for C in Method do
    if (not (C in ['A'..'Z', 'a'..'z'])) then
      raise ESimbaHTTPError.CreateFmt('Invalid request method "%s"', [Copy(Method, 1, 50)]);

  for Header in Headers do
  begin
    if (Pos(':', Header) < 2) then
      raise ESimbaHTTPError.CreateFmt('Header must be "Name: Value", got "%s"', [Copy(Header, 1, 50)]);
    if (Pos(#13, Header) > 0) or (Pos(#10, Header) > 0) or (Pos(#0, Header) > 0) then
      raise ESimbaHTTPError.CreateFmt('Header "%s" has a line break or #0', [Copy(Header, 1, 50)]);
  end;
end;

function TSimbaHTTPResponse.GetHeader(Name: String): String;
begin
  Result := HeaderValue(Headers, Name);
end;

function TSimbaHTTPClient.DoRequest(const Method, URL, Data, ContentType: String; const Headers: TStringArray; Stream: TStream): TSimbaHTTPResponse;
var
  RequestURL: String;
  RequestHeaders, ResponseHeaders: TStringArray;
  Body: TRawByteStringStream;
  Engine: TSimbaHTTPEngine;
begin
  CheckRequest(Method, Headers);

  RequestURL := URL;
  if (not RequestURL.StartsWith('http://', False)) and (not RequestURL.StartsWith('https://', False)) then
    RequestURL := 'http://' + RequestURL;

  RequestHeaders := [];
  if (HeaderIndex(Headers, 'User-Agent') = -1) then
    RequestHeaders := RequestHeaders + ['User-Agent: ' + HTTP_USER_AGENT];
  if (ContentType <> '') and (HeaderIndex(Headers, 'Content-Type') = -1) then
    RequestHeaders := RequestHeaders + ['Content-Type: ' + ContentType];
  RequestHeaders := RequestHeaders + Headers;

  Body := nil;
  if (Stream = nil) then
  begin
    Body := TRawByteStringStream.Create('');
    Stream := Body;
  end;

  Engine := nil;
  try
    Engine := NewEngine();
    Result := Default(TSimbaHTTPResponse);
    Result.Status := Engine.Execute(Method, RequestURL, RequestHeaders, Data, Stream, ResponseHeaders);
    Result.URL := Engine.URL;
    Result.Headers := ResponseHeaders;
    if (Body <> nil) then
      Result.Body := Body.DataString;
  finally
    Engine.Free();
    Body.Free();
  end;
end;

procedure TSimbaHTTPClient.DoProgress(URL: String; Done, Total: Int64; var Abort: Boolean);
begin
  if Assigned(FOnProgress) then
    FOnProgress(FSender, URL, Done, Total, Abort);
end;

function TSimbaHTTPClient.NewEngine: TSimbaHTTPEngine;
begin
  {$IFDEF DARWIN}
  Result := TSimbaHTTPEngineCocoa.Create();
  {$ELSE}
  Result := TSimbaHTTPEngine.Create();
  {$ENDIF}

  try
    Result.Timeout := FTimeout;
    Result.OnProgress := @DoProgress;
    if (FProxy <> '') then
      Result.SetProxy(FProxy);
  except
    Result.Free();
    raise;
  end;
end;

constructor TSimbaHTTPClient.Create;
begin
  inherited Create();

  FTimeout := 30000;
  FSender := Self;
end;

function TSimbaHTTPClient.Request(Method, URL: String; Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := DoRequest(Method, URL, Data, '', Headers);
end;

function TSimbaHTTPClient.Get(URL: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('GET', URL, '', Headers);
end;

function TSimbaHTTPClient.Head(URL: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('HEAD', URL, '', Headers);
end;

function TSimbaHTTPClient.DownloadFile(URL, FileName: String; Headers: TStringArray): TSimbaHTTPResponse;
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(FileName, fmCreate);
  try
    try
      Result := DoRequest('GET', URL, '', '', Headers, Stream);
    finally
      Stream.Free();
    end;
  except
    DeleteFile(FileName);
    raise;
  end;

  if (Result.Status < 200) or (Result.Status > 299) then
    DeleteFile(FileName);
end;

function TSimbaHTTPClient.Post(URL, Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('POST', URL, Data, Headers);
end;

function TSimbaHTTPClient.Put(URL, Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('PUT', URL, Data, Headers);
end;

function TSimbaHTTPClient.Patch(URL, Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('PATCH', URL, Data, Headers);
end;

function TSimbaHTTPClient.Delete(URL: String; Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('DELETE', URL, Data, Headers);
end;

function TSimbaHTTPClient.Options(URL: String; Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := Request('OPTIONS', URL, Data, Headers);
end;

function TSimbaHTTPClient.PostForm(URL, Data: String; Headers: TStringArray): TSimbaHTTPResponse;
begin
  Result := DoRequest('POST', URL, Data, 'application/x-www-form-urlencoded', Headers);
end;

function TSimbaHTTPClient.PostFormFile(URL, FieldName, FileName: String; Headers: TStringArray): TSimbaHTTPResponse;

  function Escape(const S: String): String;
  begin
    Result := S.Replace('"', '%22').Replace(#13, '%0D').Replace(#10, '%0A');
  end;

var
  Boundary, Data: String;
begin
  if (not FileExists(FileName)) then
    raise ESimbaHTTPError.CreateFmt('File "%s" does not exist', [FileName]);

  Boundary := '----Boundary' + IntToHex(Random(MaxInt), 8) + IntToHex(Random(MaxInt), 8) + '----';
  Data := '--' + Boundary + #13#10 +
          'Content-Disposition: form-data; name="' + Escape(FieldName) + '"; filename="' + Escape(ExtractFileName(FileName)) + '"' + #13#10 +
          'Content-Type: application/octet-stream' + #13#10 + #13#10 +
          TSimbaFile.FileRead(FileName) + #13#10 +
          '--' + Boundary + '--' + #13#10;

  Result := DoRequest('POST', URL, Data, 'multipart/form-data; boundary=' + Boundary, Headers);
end;

function Download(URL: String): String;
var
  Client: TSimbaHTTPClient;
begin
  Client := TSimbaHTTPClient.Create();
  try
    Result := Client.Get(URL).Body;
  finally
    Client.Free();
  end;
end;

function DownloadFile(URL, FileName: String): Boolean;
var
  Client: TSimbaHTTPClient;
begin
  Client := TSimbaHTTPClient.Create();
  try
    case Client.DownloadFile(URL, FileName).Status of
      200..299:
        Result := True;
      else
        Result := False;
    end;
  finally
    Client.Free();
  end;
end;

initialization
  HTTP_USER_AGENT := Format('Mozilla/5.0 (compatible; Simba/%d; Target/%s', [SIMBA_VERSION, {$I %FPCTARGETOS%} + '-' + {$I %FPCTARGETCPU%}]);
  if (SIMBA_COMMIT <> '') then // empty in non github actions built builds
    HTTP_USER_AGENT := HTTP_USER_AGENT + '; Commit/' + SIMBA_COMMIT;
  HTTP_USER_AGENT := HTTP_USER_AGENT + ')';

end.
