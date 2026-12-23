{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)

  HTTP with NSURLSession: Foundation's TLS, proxies and redirects. macOS only.
}
unit simba.httpengine_cocoa;

{$i simba.inc}
{$MODESWITCH objectivec1}

interface

uses
  Classes, SysUtils, CocoaAll,
  simba.base, simba.httpengine;

type
  // Filled by the session delegate on Foundation's thread, emptied by Execute on the caller's.
  // Foundation's thread is not an FPC thread, so the delegate does no Pascal heap work.
  // Cond guards every field. The delegate signals while holding it, so once Execute has
  // seen Completed the delegate is done with this and it may be freed.
  TSimbaURLSessionTransfer = class
  public
    Cond: NSCondition;
    Buffer: NSMutableData;
    Received: Int64;
    Expected: Int64;
    Completed: Boolean;
    Error: NSError;

    constructor Create;
    destructor Destroy; override;

    function IsCompleted: Boolean;
    // Cancels the task if needed and waits up to 5s for it. If False this must be leaked.
    function Finish(Task: NSURLSessionDataTask): Boolean;
  end;

  TSimbaHTTPEngineCocoa = class(TSimbaHTTPEngine)
  protected
    function Pump(Task: NSURLSessionDataTask; Transfer: TSimbaURLSessionTransfer; Output: TStream): Boolean;
  public
    // No proxy authentication.
    function Execute(const Method, RequestURL: String; const Headers: TStringArray; const Body: String; Output: TStream; out ResponseHeaders: TStringArray): Int32; override;
  end;

implementation

uses
  CocoaUtils;

type
  TSimbaURLSessionDelegate = objcclass(NSObject, NSURLSessionDataDelegateProtocol)
  public
    Transfer: TSimbaURLSessionTransfer;

    procedure URLSession_dataTask_didReceiveData(session: NSURLSession; dataTask: NSURLSessionDataTask; data: NSData); message 'URLSession:dataTask:didReceiveData:';
    procedure URLSession_task_didCompleteWithError(session: NSURLSession; task: NSURLSessionTask; error: NSError); message 'URLSession:task:didCompleteWithError:';
  end;

constructor TSimbaURLSessionTransfer.Create;
begin
  inherited Create();

  Cond := NSCondition.alloc.init;
  Buffer := NSMutableData.alloc.init;
  Expected := -1;
end;

destructor TSimbaURLSessionTransfer.Destroy;
begin
  Buffer.release;
  if (Error <> nil) then
    Error.release;
  Cond.release;

  inherited Destroy();
end;

function TSimbaURLSessionTransfer.IsCompleted: Boolean;
begin
  Cond.lock;
  Result := Completed;
  Cond.unlock;
end;

function TSimbaURLSessionTransfer.Finish(Task: NSURLSessionDataTask): Boolean;
var
  Limit: NSDate;
begin
  Result := IsCompleted();
  if Result then
    Exit;

  Task.cancel;

  Limit := NSDate.alloc.initWithTimeIntervalSinceNow(5);
  Cond.lock;
  while (not Completed) do
    if not Cond.waitUntilDate(Limit) then
      Break;
  Result := Completed;
  Cond.unlock;
  Limit.release;
end;

procedure TSimbaURLSessionDelegate.URLSession_dataTask_didReceiveData(session: NSURLSession; dataTask: NSURLSessionDataTask; data: NSData);
begin
  Transfer.Cond.lock;
  Transfer.Buffer.appendData(data);
  Transfer.Received := Transfer.Received + Int64(data.length);
  Transfer.Expected := dataTask.countOfBytesExpectedToReceive;
  Transfer.Cond.signal;
  Transfer.Cond.unlock;
end;

procedure TSimbaURLSessionDelegate.URLSession_task_didCompleteWithError(session: NSURLSession; task: NSURLSessionTask; error: NSError);
begin
  Transfer.Cond.lock;
  if (error <> nil) then
  begin
    error.retain;
    Transfer.Error := error;
  end;
  Transfer.Completed := True;
  Transfer.Cond.signal;
  Transfer.Cond.unlock;
end;

// Not NSSTR for runtime strings: it makes constant CFStrings, which are never freed
function NewURLRequest(const Method, URL: String; const Headers: TStringArray; const Body: String): NSMutableURLRequest;
var
  RequestURL: NSURL;
  Header: String;
  P: Int32;
begin
  RequestURL := NSURL.URLWithString(StrToNSString(URL));
  if (RequestURL = nil) then
    raise ESimbaHTTPError.CreateFmt('Invalid URL "%s"', [URL]);

  Result := NSMutableURLRequest.requestWithURL(RequestURL);
  Result.setHTTPMethod(StrToNSString(UpperCase(Method)));
  Result.setHTTPShouldHandleCookies(False);
  if (Body <> '') then
    Result.setHTTPBody(NSData.dataWithBytes_length(@Body[1], Length(Body)));
  for Header in Headers do
  begin
    P := Pos(':', Header);
    Result.addValue_forHTTPHeaderField(StrToNSString(Trim(Copy(Header, P + 1))), StrToNSString(Trim(Copy(Header, 1, P - 1))));
  end;
end;

function NewURLSession(Engine: TSimbaHTTPEngine; Transfer: TSimbaURLSessionTransfer): NSURLSession;
var
  Config: NSURLSessionConfiguration;
  Proxy: NSMutableDictionary;
  Delegate: TSimbaURLSessionDelegate;
begin
  Config := NSURLSessionConfiguration.ephemeralSessionConfiguration;
  if (Engine.Timeout > 0) then
    Config.setTimeoutIntervalForRequest(Engine.Timeout / 1000)
  else
    Config.setTimeoutIntervalForRequest(24 * 60 * 60);
  Config.setHTTPShouldSetCookies(False);

  if (Engine.ProxyHost <> '') then
  begin
    // the values of the kCFNetworkProxies* keys
    Proxy := NSMutableDictionary.dictionary;
    Proxy.setObject_forKey(NSNumber.numberWithInt(1), NSSTR('HTTPEnable'));
    Proxy.setObject_forKey(StrToNSString(Engine.ProxyHost), NSSTR('HTTPProxy'));
    Proxy.setObject_forKey(NSNumber.numberWithInt(Engine.ProxyPort), NSSTR('HTTPPort'));
    Proxy.setObject_forKey(NSNumber.numberWithInt(1), NSSTR('HTTPSEnable'));
    Proxy.setObject_forKey(StrToNSString(Engine.ProxyHost), NSSTR('HTTPSProxy'));
    Proxy.setObject_forKey(NSNumber.numberWithInt(Engine.ProxyPort), NSSTR('HTTPSPort'));
    Config.setConnectionProxyDictionary(Proxy);
  end;

  Delegate := TSimbaURLSessionDelegate.alloc.init;
  Delegate.Transfer := Transfer;
  Result := NSURLSession.sessionWithConfiguration_delegate_delegateQueue(Config, NSURLSessionDelegateProtocol(id(Delegate)), nil);
  Delegate.release;
end;

function HeadersOf(Response: NSHTTPURLResponse): TStringArray;
var
  Fields: NSDictionary;
  Keys: NSArray;
  Key: NSString;
  I: Int32;
begin
  Result := [];
  Fields := Response.allHeaderFields;
  Keys := Fields.allKeys;
  for I := 0 to Int32(Keys.count) - 1 do
  begin
    Key := NSString(Keys.objectAtIndex(I));
    Result += [NSStringToString(Key) + ': ' + NSStringToString(NSString(Fields.objectForKey(Key)))];
  end;
end;

function TSimbaHTTPEngineCocoa.Pump(Task: NSURLSessionDataTask; Transfer: TSimbaURLSessionTransfer; Output: TStream): Boolean;
var
  Done, Total: Int64;
  NewData, IsDone: Boolean;
begin
  Result := False;

  repeat
    Transfer.Cond.lock;
    try
      while (Transfer.Buffer.length = 0) and (not Transfer.Completed) do
        Transfer.Cond.wait;

      NewData := (Transfer.Buffer.length > 0);
      if NewData then
      begin
        Output.WriteBuffer(Transfer.Buffer.bytes^, Transfer.Buffer.length);
        Transfer.Buffer.setLength(0);
      end;
      Done := Transfer.Received;
      Total := Transfer.Expected;
      IsDone := Transfer.Completed;
    finally
      Transfer.Cond.unlock;
    end;

    if NewData and (not Result) and DoProgress(Done, Total) then
    begin
      Task.cancel;
      Result := True;
    end;
  until IsDone;
end;

// Foundation follows redirects itself
function TSimbaHTTPEngineCocoa.Execute(const Method, RequestURL: String; const Headers: TStringArray; const Body: String; Output: TStream; out ResponseHeaders: TStringArray): Int32;
var
  Pool: NSAutoreleasePool;
  Request: NSMutableURLRequest;
  Transfer: TSimbaURLSessionTransfer;
  Session: NSURLSession;
  Task: NSURLSessionDataTask;
  Response: NSHTTPURLResponse;
  Aborted: Boolean;
  ErrorText: String;
begin
  if (ProxyUser <> '') then
    raise ESimbaHTTPError.Create('Proxy authentication is not supported on macOS');

  ResponseHeaders := [];
  FURL := RequestURL;

  Pool := NSAutoreleasePool.alloc.init;
  try
    Request := NewURLRequest(Method, RequestURL, Headers, Body);

    Transfer := TSimbaURLSessionTransfer.Create();
    Session := NewURLSession(Self, Transfer);
    Task := nil;
    Aborted := False;
    ErrorText := '';
    try
      Task := Session.dataTaskWithRequest(Request);
      Task.resume;
      Aborted := Pump(Task, Transfer, Output);

      if (Transfer.Error <> nil) then
        ErrorText := NSStringToString(Transfer.Error.localizedDescription);
    finally
      // the delegate uses Transfer until the task completes, else it's leaked
      if (Task = nil) or Transfer.Finish(Task) then
        Transfer.Free();
      Session.finishTasksAndInvalidate;
    end;

    if Aborted then
      Exit(0);
    Response := NSHTTPURLResponse(Task.response);
    if (ErrorText <> '') or (Response = nil) then
      raise ESimbaHTTPError.CreateFmt('Request to "%s" failed: %s', [RequestURL, ErrorText]);

    Result := Response.statusCode;
    ResponseHeaders := HeadersOf(Response);
    if (Response.URL <> nil) then
      FURL := NSStringToString(Response.URL.absoluteString);
  finally
    Pool.release;
  end;
end;

end.
