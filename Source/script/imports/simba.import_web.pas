unit simba.import_web;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.script;

procedure ImportWeb(Script: TSimbaScript);

implementation

uses
  lptypes, ffi,
  simba.script_classwrapper,
  simba.nativeinterface, simba.httpengine, simba.httpclient, simba.internetsocket, simba.openssl, simba.json;

type
  PInternetSocket = ^TInternetSocket;
  PInternetSocketASync = ^TInternetSocketASync;
  PInternetSocketServer = ^TInternetSocketServer;

  THTTPClientWrapper = specialize TClassWrapper<TSimbaHTTPClient>;
  PHTTPClientWrapper = ^THTTPClientWrapper;

  TJSONWrapper = specialize TClassWrapper<TSimbaJSONItem>;
  PJSONWrapper = ^TJSONWrapper;

(*
Web
===
HTTP requests.

Every request returns a `THTTPResponse`:
```
THTTPResponse = record
  Status: Int32;          // response status
  URL: String;            // the final URL, after redirects
  Headers: TStringArray;  // "Name: Value"
  Body: String;           // response

  property Header[Name: String]: String read GetHeader; // header value for name
end;
```

```
var
  Client: THTTPClient;
  Response: THTTPResponse;
begin
  Client := new THTTPClient();
  Response := Client.Post('https://example.com/api', '{"a": 1}', ['Content-Type: application/json']);
  if (Response.Status = HTTP_CREATED) then
    WriteLn(Response.Json.Item['id'].AsInt)
  else
    WriteLn(Response.Status, ': ', Response.Body);
end;
```
*)

(*
THTTPResponse.Header
--------------------
```
property THTTPResponse.Header[Name: String]: String;
```
The value of a response header, '' if it was not sent. `Name` is not case sensitive.
```
WriteLn(Response.Header['Content-Type']);
```
*)
procedure _LapeHTTPResponse_Header_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PSimbaHTTPResponse(Params^[0])^.Header[PString(Params^[1])^];
end;

(*
THTTPResponse.Json
------------------
```
function THTTPResponse.Json: TJSONItem;
```
Parses the body as json.
*)
procedure _LapeHTTPResponse_Json(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PJSONWrapper(Result)^.Instance := ParseJSON(PSimbaHTTPResponse(Params^[0])^.Body);
end;

(*
THTTPClient.Create
------------------
```
function THTTPClient.Construct: THTTPClient; static;
```
```
Client := new THTTPClient();
```
*)
procedure _LapeHTTPClient_Construct(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PHTTPClientWrapper(Result)^.Instance := TSimbaHTTPClient.Create();
  PHTTPClientWrapper(Result)^.Instance.Sender := PPointer(Result)^;
end;

procedure _LapeHTTPClient_Destroy(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PHTTPClientWrapper(Params^[0])^.Free();
end;

(*
THTTPClient.OnProgress
----------------------
```
property THTTPClient.OnProgress: THTTPProgressEvent;
```
```
THTTPProgressEvent = procedure(Sender: THTTPClient; URL: String; Done, Total: Int64; var Abort: Boolean) of object;
```
Called as the response arrives. `Total` is -1 if the server did not send a length.
*)
procedure _LapeHTTPClient_OnProgress_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TSimbaHTTPProgressEvent(Result^) := PHTTPClientWrapper(Params^[0])^.Instance.OnProgress;
end;

procedure _LapeHTTPClient_OnProgress_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PHTTPClientWrapper(Params^[0])^.Instance.OnProgress := TSimbaHTTPProgressEvent(Params^[1]^);
end;

(*
THTTPClient.Timeout
-------------------
```
property THTTPClient.Timeout: Integer;
```
How long to wait for the server each time, in milliseconds.
*)
procedure _LapeHTTPClient_Timeout_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Timeout;
end;

procedure _LapeHTTPClient_Timeout_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PHTTPClientWrapper(Params^[0])^.Instance.Timeout := PInteger(Params^[1])^;
end;

(*
THTTPClient.Proxy
-----------------
```
property THTTPClient.Proxy: String;
```
'Host:Port' or 'Host:Port User:Password'

```
Client.Proxy := '127.0.0.1:8080';
Client.Proxy := '127.0.0.1:8080 user:password';
```
*)
procedure _LapeHTTPClient_Proxy_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Proxy;
end;

procedure _LapeHTTPClient_Proxy_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PHTTPClientWrapper(Params^[0])^.Instance.Proxy := PString(Params^[1])^;
end;

(*
THTTPClient.Request
-------------------
```
function THTTPClient.Request(Method, URL: String; Data: String = ''; Headers: TStringArray = []): THTTPResponse;
```
A request with any method `Data` is the body.

```
Response := Client.Request('PURGE', 'https://example.com/cache');
```
*)
procedure _LapeHTTPClient_Request(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Request(PString(Params^[1])^, PString(Params^[2])^, PString(Params^[3])^, PStringArray(Params^[4])^);
end;

(*
THTTPClient.Get
---------------
```
function THTTPClient.Get(URL: String; Headers: TStringArray = []): THTTPResponse;
```

```
Response := Client.Get(URL, ['Authorization: Bearer abc', 'Accept: application/json']);
```
*)
procedure _LapeHTTPClient_Get(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Get(PString(Params^[1])^, PStringArray(Params^[2])^);
end;

(*
THTTPClient.Head
----------------
```
function THTTPClient.Head(URL: String; Headers: TStringArray = []): THTTPResponse;
```

Only the status and headers, there is no body.
*)
procedure _LapeHTTPClient_Head(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Head(PString(Params^[1])^, PStringArray(Params^[2])^);
end;

(*
THTTPClient.DownloadFile
------------------------
```
function THTTPClient.DownloadFile(URL, FileName: String; Headers: TStringArray = []): THTTPResponse;
```

The body is written to `FileName`, which is kept only if the status is 2xx.
*)
procedure _LapeHTTPClient_DownloadFile(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.DownloadFile(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.Post
----------------
```
function THTTPClient.Post(URL, Data: String; Headers: TStringArray = []): THTTPResponse;
```

`Data` is the request body.

```
Response := Client.Post(URL, '{"a": 1}', ['Content-Type: application/json']);
```
*)
procedure _LapeHTTPClient_Post(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Post(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.Put
---------------
```
function THTTPClient.Put(URL, Data: String; Headers: TStringArray = []): THTTPResponse;
```
*)
procedure _LapeHTTPClient_Put(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Put(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.Patch
-----------------
```
function THTTPClient.Patch(URL, Data: String; Headers: TStringArray = []): THTTPResponse;
```
*)
procedure _LapeHTTPClient_Patch(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Patch(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.Delete
------------------
```
function THTTPClient.Delete(URL: String; Data: String = ''; Headers: TStringArray = []): THTTPResponse;
```
*)
procedure _LapeHTTPClient_Delete(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Delete(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.Options
-------------------
```
function THTTPClient.Options(URL: String; Data: String = ''; Headers: TStringArray = []): THTTPResponse;
```
*)
procedure _LapeHTTPClient_Options(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.Options(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.PostForm
--------------------
```
function THTTPClient.PostForm(URL, Data: String; Headers: TStringArray = []): THTTPResponse;
```

Posts url encoded form data, such as `'name=Simba&version=2000'`.
*)
procedure _LapeHTTPClient_PostForm(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.PostForm(PString(Params^[1])^, PString(Params^[2])^, PStringArray(Params^[3])^);
end;

(*
THTTPClient.PostFormFile
------------------------
```
function THTTPClient.PostFormFile(URL, FieldName, FileName: String; Headers: TStringArray = []): THTTPResponse;
```

Uploads a local file as a multipart form field.
*)
procedure _LapeHTTPClient_PostFormFile(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaHTTPResponse(Result)^ := PHTTPClientWrapper(Params^[0])^.Instance.PostFormFile(PString(Params^[1])^, PString(Params^[2])^, PString(Params^[3])^, PStringArray(Params^[4])^);
end;

(*
OpenURL
-------
```
procedure OpenURL(URL: String);
```

Opens a URL in the systems default internet browser.
*)
procedure _LapeOpenURL(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  SimbaNativeInterface.OpenURL(PString(Params^[0])^);
end;

(*
Download
--------
```
function Download(URL: String): String;
```

Returns the body, whatever the status. `THTTPClient.Get` gives the status and headers too.
*)
procedure _LapeDownload(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := Download(PString(Params^[0])^);
end;

(*
DownloadFile
------------
```
function DownloadFile(URL, FileName: String): Boolean;
```

Downloads to a file. False, and no file, if the status is not 2xx.
`THTTPClient.DownloadFile` gives the whole response.
*)
procedure _LapeDownloadFile(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := DownloadFile(PString(Params^[0])^, PString(Params^[1])^);
end;

(*
URLEncode
---------
```
function URLEncode(S: String): String;
```
Percent-encodes everything but letters, digits and `-._~`, so the result is safe in a path or a query value.
A space becomes `%20`.
*)
procedure _LapeURLEncode(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := URLEncode(PString(Params^[0])^);
end;

(*
URLDecode
---------
```
function URLDecode(S: String): String;
```
Reverse of URLEncode
*)
procedure _LapeURLDecode(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := URLDecode(PString(Params^[0])^);
end;

(*
TInternetSocket.Create
----------------------
```
function TInternetSocket.Create(AHost: String; APort: UInt16; UseSSL: Boolean): TInternetSocket; static;
```

Basic internet socket functionality.
The socket is blocking which means `Read` calls will wait for data to arrive.

Use either ReadWriteTimeout() / HasData() / ReadStringUntil() to avoid hanging.
*)
procedure _LapeSimbaInternetSocket_Create(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocket(Result)^ := TInternetSocket.Create(PString(Params^[0])^, PUInt16(Params^[1])^, PBoolean(Params^[2])^);
end;

(*
TInternetSocket.Connect
-----------------------
```
procedure TInternetSocket.Connect;
```

Connects to the host and port.
*)
procedure _LapeSimbaInternetSocket_Connect(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocket(Params^[0])^.Connect();
end;

(*
TInternetSocket.Close
---------------------
```
procedure TInternetSocket.Close;
```

Closes the socket
*)
procedure _LapeSimbaInternetSocket_Close(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocket(Params^[0])^.Close();
end;

(*
TInternetSocket.HasData
-----------------------
```
function TInternetSocket.HasData: Boolean;
```

Returns true if there is data waiting to be read.
*)
procedure _LapeSimbaInternetSocket_HasData(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PInternetSocket(Params^[0])^.HasData();
end;

(*
TInternetSocket.Read
--------------------
```
function TInternetSocket.Read(MaxLen: Integer = 8192): TByteArray;
```

Read bytes from the socket up to `MaxLen` bytes.

```{note}
By default this call is blocking - it will wait until there is data to be read.
To change this behavior use `ReadWriteTimeout` or use `HasData`.
```
*)
procedure _LapeSimbaInternetSocket_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PByteArray(Result)^ := PInternetSocket(Params^[0])^.Read(PInteger(Params^[1])^);
end;

(*
TInternetSocket.ReadUntil
-------------------------
```
function TInternetSocket.ReadUntil(Seq: TByteArray; Timeout: Integer): TByteArray;
```

Reads until the data ends with `Seq` or `Timeout` (in milliseconds) is reached.
This is useful if you are reading data which is terminated with consistent endings.
*)
procedure _LapeSimbaInternetSocket_ReadUntil(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PByteArray(Result)^ := PInternetSocket(Params^[0])^.ReadUntil(PByteArray(Params^[1])^, PInteger(Params^[2])^);
end;

(*
TInternetSocket.ReadString
--------------------------
```
function TInternetSocket.ReadString(MaxLen: Integer = 8192): String;
```

ReadString a string from the socket up to `MaxLen` bytes.
*)
procedure _LapeSimbaInternetSocket_ReadString(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PInternetSocket(Params^[0])^.ReadString(PInteger(Params^[1])^);
end;

(*
TInternetSocket.ReadStringUntil
-------------------------------
```
function TInternetSocket.ReadStringUntil(Seq: String; Timeout: Integer): String;
```

Reads a string until the data ends with `Seq` or `Timeout` (in milliseconds) is reached.
This is useful if you are ReadStringing data which is terminated with consistent endings.
*)
procedure _LapeSimbaInternetSocket_ReadStringUntil(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PInternetSocket(Params^[0])^.ReadStringUntil(PString(Params^[1])^, PInteger(Params^[2])^);
end;

(*
TInternetSocket.Write
---------------------
```
function TInternetSocket.Write(Data: TByteArray): Integer;
```

Write bytes to the socket.
*)
procedure _LapeSimbaInternetSocket_Write(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PInternetSocket(Params^[0])^.Write(PByteArray(Params^[1])^);
end;

(*
TInternetSocket.WriteString
---------------------------
```
function TInternetSocket.WriteString(Str: String): Integer;
```

Write a string to the socket.
*)
procedure _LapeSimbaInternetSocket_WriteString(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PInternetSocket(Params^[0])^.WriteString(PString(Params^[1])^);
end;

(*
TInternetSocket.LocalAddress
----------------------------
```
property TInternetSocket.LocalAddress: String;
```
*)
procedure _LapeSimbaInternetSocket_LocalAddress_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PInternetSocket(Params^[0])^.LocalAddress;
end;

(*
TInternetSocket.RemoteAddress
-----------------------------
```
property TInternetSocket.RemoteAddress: String;
```
*)
procedure _LapeSimbaInternetSocket_RemoteAddress_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PInternetSocket(Params^[0])^.RemoteAddress;
end;

(*
TInternetSocket.ReadWriteTimeout
--------------------------------
```
property TInternetSocket.ReadWriteTimeout: Integer
property TInternetSocket.ReadWriteTimeout(Value: Integer)
```

Timeout (in milliseconds) on Read/Write operations.
*)
procedure _LapeSimbaInternetSocket_ReadWriteTimeout_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PInternetSocket(Params^[0])^.ReadWriteTimeout;
end;

procedure _LapeSimbaInternetSocket_ReadWriteTimeout_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocket(Params^[0])^.ReadWriteTimeout := PInteger(Params^[1])^;
end;

(*
TInternetSocket.ConnectTimeout
------------------------------
```
property TInternetSocket.ConnectTimeout: Integer;
```
```
property TInternetSocket.ConnectTimeout(Value: Integer);
```

Connect timeout (in milliseconds).
*)
procedure _LapeSimbaInternetSocket_ConnectTimeout_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PInternetSocket(Params^[0])^.ConnectTimeout;
end;

procedure _LapeSimbaInternetSocket_ConnectTimeout_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocket(Params^[0])^.ConnectTimeout := PInteger(Params^[1])^;
end;

(*
TInternetSocket.LastError
-------------------------
```
property TInternetSocket.LastError: Integer;
```

Returns the sockets last error code.
*)
procedure _LapeSimbaInternetSocket_LastError_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PInternetSocket(Params^[0])^.LastError;
end;

(*
TInternetSocketASync.Create
---------------------------
```
function TInternetSocketASync.Create(AHost: String; APort: UInt16; UseSSL: Boolean): TInternetSocketASync; static;
```

Internet socket but runs in the background and calls the OnData callback when data arrives.
*)
procedure _LapeInternetSocketASync_Create(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketASync(Result)^ := TInternetSocketASync.Create(PString(Params^[0])^, PUInt16(Params^[1])^, PBoolean(Params^[2])^);
end;

(*
TInternetSocketASync.OnData
---------------------------
```
property TInternetSocketASync.OnData: TSocketDataEvent;
```
```
property TInternetSocketASync.OnData(Value: TSocketDataEvent);
```
*)
procedure _LapeInternetSocketASync_DataEvent_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TInternetSocketASync.TDataEvent(Result^) := PInternetSocketASync(Params^[0])^.OnData;
end;

procedure _LapeInternetSocketASync_DataEvent_Write(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketASync(Params^[0])^.OnData := TInternetSocketASync.TDataEvent(Params^[1]^);
end;

(*
TInternetSocketASync.OnDisconnect
---------------------------------
```
property TInternetSocketASync.OnDisconnect: TSocketDisconnectEvent;
```
```
property TInternetSocketASync.OnDisconnect(Value: TSocketDisconnectEvent);
```
*)
procedure _LapeInternetSocketASync_DisconnectEvent_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TInternetSocketASync.TDisconnectEvent(Result^) := PInternetSocketASync(Params^[0])^.OnDisconnect;
end;

procedure _LapeInternetSocketASync_DisconnectEvent_Write(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketASync(Params^[0])^.OnDisconnect := TInternetSocketASync.TDisconnectEvent(Params^[1]^);
end;

(*
TInternetSocketASync.Running
----------------------------
```
property TInternetSocketASync.Running: Boolean;
```
*)
procedure _LapeInternetSocketASync_Running_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PInternetSocketASync(Params^[0])^.Running;
end;

(*
TInternetSocketServer.Create
----------------------------
```
function TInternetSocketServer.Create(APort: Integer): TInternetSocketServer;
```
```
function TInternetSocketServer.Create(AHost: String; APort: Integer): TInternetSocketServer;
```
*)
procedure _LapeInternetSocketServer_Create1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketServer(Result)^ := TInternetSocketServer.Create(PInteger(Params^[0])^);
end;

procedure _LapeInternetSocketServer_Create2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketServer(Result)^ := TInternetSocketServer.Create(PString(Params^[0])^, PInteger(Params^[1])^);
end;

(*
TInternetSocketServer.Start
---------------------------
```
procedure TInternetSocketServer.Start;
```
*)
procedure _LapeInternetSocketServer_Start(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketServer(Params^[0])^.Start();
end;

(*
TInternetSocketServer.Stop
--------------------------
```
procedure TInternetSocketServer.Stop;
```
*)
procedure _LapeInternetSocketServer_Stop(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketServer(Params^[0])^.Stop();
end;

(*
TInternetSocketServer.Running
-----------------------------
```
function TInternetSocketServer.Running: Boolean;
```
*)
procedure _LapeInternetSocketServer_Running_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PInternetSocketServer(Params^[0])^.Running;
end;

(*
TInternetSocketServer.ConnectionCount
-------------------------------------
```
property TInternetSocketServer.ConnectionCount: Integer;
```
*)
procedure _LapeInternetSocketServer_ConnectionCount_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PInternetSocketServer(Params^[0])^.ConnectionCount;
end;

(*
TInternetSocketServer.OnHandleClient
------------------------------------
```
property TInternetSocketServer.OnHandleClient: THandleClientEvent;
```
```
property TInternetSocketServer.OnHandleClient(Value: THandleClientEvent);
```
*)
procedure _LapeInternetSocketServer_OnHandleClient_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TInternetSocketServer.THandleClientEvent(Result^) := PInternetSocketServer(Params^[0])^.OnHandleClient;
end;

procedure _LapeInternetSocketServer_OnHandleClient_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketServer(Params^[0])^.OnHandleClient := TInternetSocketServer.THandleClientEvent(Params^[1]^);
end;

(*
TInternetSocketServer.OnAllowClient
-----------------------------------
```
property TInternetSocketServer.OnAllowClient: TAllowClientEvent;
```
```
property TInternetSocketServer.OnAllowClient(Value: TAllowClientEvent);
```
*)
procedure _LapeInternetSocketServer_OnAllowClient_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TInternetSocketServer.TAllowClientEvent(Result^) := PInternetSocketServer(Params^[0])^.OnAllowClient;
end;

procedure _LapeInternetSocketServer_OnAllowClient_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PInternetSocketServer(Params^[0])^.OnAllowClient := TInternetSocketServer.TAllowClientEvent(Params^[1]^);
end;

(*
LoadSSL
-------
```
function LoadSSL(Debug: Boolean = False): Boolean;
```

Loads SSL. This is automatically done on demand but is useful for debugging errors relating to loading OpenSSL.
*)
procedure _LapeLoadSSL(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := LoadSSL(PBoolean(Params^[0])^);
end;

procedure ImportWeb(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    DumpSection := 'Web';

    ClassWrapperImport(Script.Compiler, 'THTTPClient');

    addGlobalVar('String', @HTTP_USER_AGENT, 'HTTP_USER_AGENT');
    addGlobalVar(Int32(HTTP_ABORTED), 'HTTP_ABORTED').isConstant := True;
    addGlobalVar(Int32(HTTP_OK), 'HTTP_OK').isConstant := True;
    addGlobalVar(Int32(HTTP_CREATED), 'HTTP_CREATED').isConstant := True;
    addGlobalVar(Int32(HTTP_NO_CONTENT), 'HTTP_NO_CONTENT').isConstant := True;
    addGlobalVar(Int32(HTTP_PARTIAL_CONTENT), 'HTTP_PARTIAL_CONTENT').isConstant := True;
    addGlobalVar(Int32(HTTP_NOT_MODIFIED), 'HTTP_NOT_MODIFIED').isConstant := True;
    addGlobalVar(Int32(HTTP_BAD_REQUEST), 'HTTP_BAD_REQUEST').isConstant := True;
    addGlobalVar(Int32(HTTP_UNAUTHORIZED), 'HTTP_UNAUTHORIZED').isConstant := True;
    addGlobalVar(Int32(HTTP_FORBIDDEN), 'HTTP_FORBIDDEN').isConstant := True;
    addGlobalVar(Int32(HTTP_NOT_FOUND), 'HTTP_NOT_FOUND').isConstant := True;
    addGlobalVar(Int32(HTTP_TOO_MANY_REQUESTS), 'HTTP_TOO_MANY_REQUESTS').isConstant := True;
    addGlobalVar(Int32(HTTP_INTERNAL_SERVER_ERROR), 'HTTP_INTERNAL_SERVER_ERROR').isConstant := True;
    addGlobalVar(Int32(HTTP_BAD_GATEWAY), 'HTTP_BAD_GATEWAY').isConstant := True;
    addGlobalVar(Int32(HTTP_SERVICE_UNAVAILABLE), 'HTTP_SERVICE_UNAVAILABLE').isConstant := True;
    addGlobalVar(Int32(HTTP_GATEWAY_TIMEOUT), 'HTTP_GATEWAY_TIMEOUT').isConstant := True;

    addGlobalType('record Status: Int32; URL: String; Headers: TStringArray; Body: String; end;', 'THTTPResponse');
    addGlobalFunc('property THTTPResponse.Header(Name: String): String;', @_LapeHTTPResponse_Header_Read);
    addGlobalFunc('function THTTPResponse.Json: TJSONItem;', @_LapeHTTPResponse_Json);

    addGlobalType('procedure(Sender: THTTPClient; URL: String; Done, Total: Int64; var Abort: Boolean) of object', 'THTTPProgressEvent', FFI_DEFAULT_ABI);

    addGlobalFunc('function THTTPClient.Construct: THTTPClient; static;', @_LapeHTTPClient_Construct);
    addGlobalFunc('procedure THTTPClient.Destroy;', @_LapeHTTPClient_Destroy);

    addProperty('THTTPClient', 'OnProgress', 'THTTPProgressEvent', @_LapeHTTPClient_OnProgress_Read, @_LapeHTTPClient_OnProgress_Write);
    addProperty('THTTPClient', 'Timeout', 'Integer', @_LapeHTTPClient_Timeout_Read, @_LapeHTTPClient_Timeout_Write);
    addProperty('THTTPClient', 'Proxy', 'String', @_LapeHTTPClient_Proxy_Read, @_LapeHTTPClient_Proxy_Write);

    addGlobalFunc('function THTTPClient.Request(Method, URL: String; Data: String = ""; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Request);
    addGlobalFunc('function THTTPClient.Get(URL: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Get);
    addGlobalFunc('function THTTPClient.Head(URL: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Head);
    addGlobalFunc('function THTTPClient.DownloadFile(URL, FileName: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_DownloadFile);

    addGlobalFunc('function THTTPClient.Post(URL, Data: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Post);
    addGlobalFunc('function THTTPClient.Put(URL, Data: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Put);
    addGlobalFunc('function THTTPClient.Patch(URL, Data: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Patch);
    addGlobalFunc('function THTTPClient.Delete(URL: String; Data: String = ""; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Delete);
    addGlobalFunc('function THTTPClient.Options(URL: String; Data: String = ""; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_Options);

    addGlobalFunc('function THTTPClient.PostForm(URL, Data: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_PostForm);
    addGlobalFunc('function THTTPClient.PostFormFile(URL, FieldName, FileName: String; Headers: TStringArray = []): THTTPResponse', @_LapeHTTPClient_PostFormFile);

    addGlobalFunc('procedure OpenURL(URL: String)', @_LapeOpenURL);
    addGlobalFunc('function Download(URL: String): String', @_LapeDownload);
    addGlobalFunc('function DownloadFile(URL, FileName: String): Boolean', @_LapeDownloadFile);

    addGlobalFunc('function URLEncode(S: String): String', @_LapeURLEncode);
    addGlobalFunc('function URLDecode(S: String): String', @_LapeURLDecode);

    DumpSection := '';

    addGlobalType('type TBaseClass', 'TInternetSocket');
    addGlobalFunc('function TInternetSocket.Create(AHost: String; APort: UInt16; UseSSL: Boolean = False): TInternetSocket; static;', @_LapeSimbaInternetSocket_Create);
    addGlobalFunc('procedure TInternetSocket.Connect;', @_LapeSimbaInternetSocket_Connect);
    addGlobalFunc('procedure TInternetSocket.Close;', @_LapeSimbaInternetSocket_Close);
    addGlobalFunc('function TInternetSocket.HasData: Boolean', @_LapeSimbaInternetSocket_HasData);

    addGlobalFunc('function TInternetSocket.Read(MaxLen: Integer = 8192): TByteArray;', @_LapeSimbaInternetSocket_Read);
    addGlobalFunc('function TInternetSocket.ReadUntil(Seq: TByteArray; Timeout: Integer): TByteArray;', @_LapeSimbaInternetSocket_ReadUntil);
    addGlobalFunc('function TInternetSocket.ReadString(MaxLen: Integer = 8192): String;', @_LapeSimbaInternetSocket_ReadString);
    addGlobalFunc('function TInternetSocket.ReadStringUntil(Seq: String; Timeout: Integer): String;', @_LapeSimbaInternetSocket_ReadStringUntil);

    addGlobalFunc('function TInternetSocket.Write(Data: TByteArray): Integer;', @_LapeSimbaInternetSocket_Write);
    addGlobalFunc('function TInternetSocket.WriteString(Str: String): Integer;', @_LapeSimbaInternetSocket_WriteString);

    addProperty('TInternetSocket', 'LocalAddress', 'String', @_LapeSimbaInternetSocket_LocalAddress_Read);
    addProperty('TInternetSocket', 'RemoteAddress', 'String', @_LapeSimbaInternetSocket_RemoteAddress_Read);
    addProperty('TInternetSocket', 'LastError', 'Integer', @_LapeSimbaInternetSocket_LastError_Read);
    addProperty('TInternetSocket', 'ConnectTimeout', 'Integer', @_LapeSimbaInternetSocket_ConnectTimeout_Read, @_LapeSimbaInternetSocket_ConnectTimeout_Write);
    addProperty('TInternetSocket', 'ReadWriteTimeout', 'Integer', @_LapeSimbaInternetSocket_ReadWriteTimeout_Read, @_LapeSimbaInternetSocket_ReadWriteTimeout_Write);

    addGlobalType('type TBaseClass', 'TInternetSocketASync');
    addGlobalType('procedure(Socket: TInternetSocketASync) of object', 'TSocketDataEvent', FFI_DEFAULT_ABI);
    addGlobalType('procedure(Socket: TInternetSocketASync) of object', 'TSocketDisconnectEvent', FFI_DEFAULT_ABI);
    addGlobalFunc('function TInternetSocketASync.Create(AHost: String; APort: UInt16; UseSSL: Boolean = False): TInternetSocketASync; static;', @_LapeInternetSocketASync_Create);
    addProperty('TInternetSocketASync', 'OnData', 'TSocketDataEvent', @_LapeInternetSocketASync_DataEvent_Read, @_LapeInternetSocketASync_DataEvent_Write);
    addProperty('TInternetSocketASync', 'OnDisconnect', 'TSocketDisconnectEvent', @_LapeInternetSocketASync_DisconnectEvent_Read, @_LapeInternetSocketASync_DisconnectEvent_Write);
    addProperty('TInternetSocketASync', 'Running', 'Boolean', @_LapeInternetSocketASync_Running_Read);

    addGlobalType('type TBaseClass', 'TInternetSocketServer');
    addClassConstructor('TInternetSocketServer', '(Port: Integer)', @_LapeInternetSocketServer_Create1);
    addClassConstructor('TInternetSocketServer', '(AHost: String; APort: Integer)', @_LapeInternetSocketServer_Create2, True);
    addGlobalType('procedure(Sender: TInternetSocketServer; Sock: TInternetSocket) of object', 'THandleClientEvent', FFI_DEFAULT_ABI);
    addGlobalType('procedure(Sender: TInternetSocketServer; Address: String; ConnectionCount: Integer; var Allow: Boolean) of object', 'TAllowClientEvent', FFI_DEFAULT_ABI);
    addGlobalFunc('procedure TInternetSocketServer.Start', @_LapeInternetSocketServer_Start);
    addGlobalFunc('procedure TInternetSocketServer.Stop', @_LapeInternetSocketServer_Stop);
    addProperty('TInternetSocketServer', 'Running', 'Boolean', @_LapeInternetSocketServer_Running_Read);
    addProperty('TInternetSocketServer', 'ConnectionCount', 'Integer', @_LapeInternetSocketServer_ConnectionCount_Read);
    addProperty('TInternetSocketServer', 'OnHandleClient', 'THandleClientEvent', @_LapeInternetSocketServer_OnHandleClient_Read, @_LapeInternetSocketServer_OnHandleClient_Write);
    addProperty('TInternetSocketServer', 'OnAllowClient', 'TAllowClientEvent', @_LapeInternetSocketServer_OnAllowClient_Read, @_LapeInternetSocketServer_OnAllowClient_Write);

    addGlobalFunc('function LoadSSL(Debug: Boolean = False): Boolean', @_LapeLoadSSL);
  end;
end;

end.
