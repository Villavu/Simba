unit simba.import_process;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms,
  simba.base, simba.script;

procedure ImportProcess(Script: TSimbaScript);

implementation

uses
  lptypes, DateUtils,
  simba.process, simba.nativeinterface, simba.script_classwrapper;

type
  TProcessWrapper = specialize TClassWrapper<TSimbaProcess>;
  PProcessWrapper = ^TProcessWrapper;

(*
Process
=======

Starting other programs, and information about running ones.

To run a program, wait for it to finish and read its output:
```
var
  Process: TProcess;
begin
  Process := new TProcess('ping', ['127.0.0.1']);
  Process.Piped := True;
  Process.Start();
  Process.WaitFor();

  WriteLn(Process.Read());
  WriteLn('Finished: ', Process.ExitCode);
end;
```

To run another Simba script use `TScriptProcess`:
```
Process := new TScriptProcess('script.simba', ['Count=5']);
Process.Start();
```

Processes that weren't started by the script can be used by their process ID (PID):
```
WriteLn(ProcessPath(GetSimbaTargetPID()));
```

A `TProcess` is a managed object, there is no `Free`. The program carries on running if the
script drops it or ends, use `Terminate` to stop it.
*)

(*
TProcess.Construct
------------------
function TProcess.Construct(Executable: String; Params: TStringArray = []): TProcess; static;

Use the `new` keyword. This doesn't start it, call `Start` after setting any properties.

Each parameter is its own string and doesn't need quotes, even if it has spaces.
```
Process := new TProcess('notepad', ['file.txt']);
Process.Start();
```
*)
procedure _LapeProcess_Construct(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Result)^.Instance := TSimbaProcess.Create(PString(Params^[0])^, PStringArray(Params^[1])^);
end;

procedure _LapeProcess_Destroy(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Free();
end;

(*
TProcess.WorkingDir
-------------------
property TProcess.WorkingDir: String;
property TProcess.WorkingDir(Value: String);

The directory to start in, the same as the script's by default. Set it before `Start`.
*)
procedure _LapeProcess_WorkingDir_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PProcessWrapper(Params^[0])^.Instance.WorkingDir;
end;

procedure _LapeProcess_WorkingDir_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Instance.WorkingDir := PString(Params^[1])^;
end;

(*
TProcess.Env
------------
property TProcess.Env: TStringArray;
property TProcess.Env(Value: TStringArray);

Environment variables to add or change, as `Name=Value`. Set it before `Start`.
```
Process.Env := ['DEBUG=1', 'LANG=en'];
```
*)
procedure _LapeProcess_Env_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PStringArray(Result)^ := PProcessWrapper(Params^[0])^.Instance.Env;
end;

procedure _LapeProcess_Env_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Instance.Env := PStringArray(Params^[1])^;
end;

(*
TProcess.Piped
--------------
property TProcess.Piped: Boolean;
property TProcess.Piped(Value: Boolean);

Whether the script can read the output and errors, and write to the input. Set it before
`Start`, it is False by default.

@note
  Only a limited amount of output is kept for you. Once that is full the process is paused until the
  script reads or calls `WaitFor`.
*)
procedure _LapeProcess_Piped_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PProcessWrapper(Params^[0])^.Instance.Piped;
end;

procedure _LapeProcess_Piped_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Instance.Piped := PBoolean(Params^[1])^;
end;

(*
TProcess.Start
--------------
procedure TProcess.Start;

Starts the process, without waiting for it. It can only be started once.

Raises an exception if it can't be started, such as when the program doesn't exist.
*)
procedure _LapeProcess_Start(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Instance.Start();
end;

(*
TProcess.Terminate
------------------
procedure TProcess.Terminate;

Forces the process to stop. Anything it started itself carries on running.
*)
procedure _LapeProcess_Terminate(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Instance.Terminate();
end;

(*
TProcess.WaitFor
----------------
procedure TProcess.WaitFor;
function TProcess.WaitFor(Timeout: Integer): Boolean;

Waits for the process to finish. With a timeout (in milliseconds), returns False if it has not
finished by then.
```
if not Process.WaitFor(5000) then
  Process.Terminate();
```
*)
procedure _LapeProcess_WaitFor1(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Params^[0])^.Instance.WaitFor();
end;

procedure _LapeProcess_WaitFor2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PProcessWrapper(Params^[0])^.Instance.WaitFor(PInteger(Params^[1])^);
end;

(*
TProcess.Read
-------------
function TProcess.Read: String;

Returns all the output there is so far, without waiting for more.

To get everything, wait for it to finish first:
```
Process.WaitFor();
WriteLn(Process.Read());
```
*)
procedure _LapeProcess_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PProcessWrapper(Params^[0])^.Instance.Read();
end;

(*
TProcess.ReadError
------------------
function TProcess.ReadError: String;

Same as `Read` but for what the process output as errors. Some programs also use this for warnings and
progress.
```
Process.WaitFor();
if (Process.ExitCode <> 0) then
  WriteLn(Process.ReadError());
```
*)
procedure _LapeProcess_ReadError(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PProcessWrapper(Params^[0])^.Instance.ReadError();
end;

(*
TProcess.ReadBytes
------------------
function TProcess.ReadBytes: TByteArray;

Same as `Read` but returns bytes.
*)
procedure _LapeProcess_ReadBytes(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PByteArray(Result)^ := PProcessWrapper(Params^[0])^.Instance.ReadBytes();
end;

(*
TProcess.ReadUntil
------------------
function TProcess.ReadUntil(Seq: String; Timeout: Integer = -1): String;

Waits for `Seq` to be output, and returns everything up to and including it. Anything after it is
left for the next read.

Returns an empty string if the timeout (in milliseconds) passes or the process finishes first. The
output can still be read.

To read each line as it is output:
```
Line := Process.ReadUntil(#10);
while (Line <> '') do
begin
  WriteLn(Line.TrimRight());
  Line := Process.ReadUntil(#10);
end;
```
*)
procedure _LapeProcess_ReadUntil(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PProcessWrapper(Params^[0])^.Instance.ReadUntil(PString(Params^[1])^, PInteger(Params^[2])^);
end;

(*
TProcess.Write
--------------
function TProcess.Write(Str: String): Boolean;

Writes to the input of the process. Returns False if it has finished.
```
Process.Write('hello' + LINE_SEP);
```

@note
  If you write a lot to a process that also outputs a lot, write it in smaller pieces and read in
  between. Otherwise both can get stuck waiting for the other.
*)
procedure _LapeProcess_Write(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PProcessWrapper(Params^[0])^.Instance.Write(PString(Params^[1])^);
end;

(*
TProcess.WriteBytes
-------------------
function TProcess.WriteBytes(Bytes: TByteArray): Boolean;

Same as `Write` but with bytes.
*)
procedure _LapeProcess_WriteBytes(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PProcessWrapper(Params^[0])^.Instance.WriteBytes(PByteArray(Params^[1])^);
end;

(*
TProcess.Running
----------------
property TProcess.Running: Boolean;

False if it has finished, or has not been started.
*)
procedure _LapeProcess_Running_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PProcessWrapper(Params^[0])^.Instance.Running;
end;

(*
TProcess.ExitCode
-----------------
property TProcess.ExitCode: Integer;

What the process returned when it finished, usually 0 if there were no errors. On Linux and macOS it
is negative if the process was killed.

Raises an exception if the process has not finished yet.
*)
procedure _LapeProcess_ExitCode_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PProcessWrapper(Params^[0])^.Instance.ExitCode;
end;

(*
TProcess.PID
------------
property TProcess.PID: Integer;

The process ID, which can be used to get more information about the process:
```
WriteLn(ProcessMemUsage(Process.PID));
```
*)
procedure _LapeProcess_PID_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PProcessWrapper(Params^[0])^.Instance.PID;
end;

(*
TScriptProcess.Construct
------------------------
function TScriptProcess.Construct(Script: String; Params: TStringArray = []): TScriptProcess; static;

A `TProcess` that runs a Simba script, everything `TProcess` has can be used.

`Params` are `Name=Value`, the script can read them with `GetProcessArg`.
```
Process := new TScriptProcess('script.simba', ['Count=5']);
Process.Start();
Process.WaitFor();
if (Process.ExitCode <> 0) then
  WriteLn('The script had an error');
```
*)
procedure _LapeScriptProcess_Construct(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PProcessWrapper(Result)^.Instance := TSimbaScriptProcess.Create(PString(Params^[0])^, PStringArray(Params^[1])^);
end;

(*
ProcessIsRunning
----------------
function ProcessIsRunning(PID: Integer): Boolean;

Returns True if there is a running process with this ID.
*)
procedure _LapeProcessIsRunning(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := SimbaNativeInterface.IsProcessRunning(PInteger(Params^[0])^);
end;

(*
ProcessIs64Bit
--------------
function ProcessIs64Bit(PID: Integer): Boolean;

Returns True if the process is 64 bit, False if it is 32 bit.
*)
procedure _LapeProcessIs64Bit(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := SimbaNativeInterface.IsProcess64Bit(PInteger(Params^[0])^);
end;

(*
ProcessPath
-----------
function ProcessPath(PID: Integer): String;

The path of the executable.
*)
procedure _LapeProcessPath(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := SimbaNativeInterface.GetProcessPath(PInteger(Params^[0])^);
end;

(*
ProcessMemUsage
---------------
function ProcessMemUsage(PID: Integer): Int64;

How much memory the process is using, in bytes.
*)
procedure _LapeProcessMemUsage(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInt64(Result)^ := SimbaNativeInterface.GetProcessMemUsage(PInteger(Params^[0])^);
end;

(*
ProcessStartTime
----------------
function ProcessStartTime(PID: Integer): TDateTime;

When the process was started, in local time.
*)
procedure _LapeProcessStartTime(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PDateTime(Result)^ := SimbaNativeInterface.GetProcessStartTime(PInteger(Params^[0])^);
end;

(*
ProcessAge
----------
function ProcessAge(PID: Integer): UInt64;

How long it has been running, in milliseconds. 0 if there is no such process.
*)
procedure _LapeProcessAge(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
var
  StartTime: TDateTime;
begin
  StartTime := SimbaNativeInterface.GetProcessStartTime(PInteger(Params^[0])^);
  if (StartTime > 0) then
    PUInt64(Result)^ := MilliSecondsBetween(StartTime, Now())
  else
    PUInt64(Result)^ := 0;
end;

(*
ProcessTerminate
----------------
procedure ProcessTerminate(PID: Integer);

Forces the process to stop.
*)
procedure _LapeProcessTerminate(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  SimbaNativeInterface.TerminateProcess(PInteger(Params^[0])^);
end;

(*
GetProcessID
------------
function GetProcessID: Integer;

Returns the process ID of the running script.
*)
procedure _LapeGetProcessID(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := GetProcessID();
end;

(*
GetProcessArgs
--------------
function GetProcessArgs: TStringArray;

Returns all process arguments. The first is the path of the executable.
*)
procedure _LapeGetProcessArgs(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV

  function _GetProcessArgs: TStringArray;
  var
    I: Integer;
  begin
    SetLength(Result, Application.ParamCount + 1); // 0 is the executable
    for I := 0 to High(Result) do
      Result[I] := Application.Params[I];
  end;

begin
  PStringArray(Result)^ := _GetProcessArgs();
end;

(*
GetProcessArg
-------------
function GetProcessArg(Key: String): String;

Returns the value of an argument that was passed as `Name=Value`, or an empty string if it wasn't.
```
// started with: new TScriptProcess('script.simba', ['Count=5'])
WriteLn(GetProcessArg('Count')); // 5
```
*)
procedure _LapeGetProcessArg(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := Application.GetOptionValue(PString(Params^[0])^);
end;

(*
GetEnvVar
---------
function GetEnvVar(Name: String): String;

Returns the value of an environment variable, or an empty string if it doesn't exist.
```
WriteLn(GetEnvVar('PATH'));
```
*)
procedure _LapeGetEnvVar(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := GetEnvironmentVariable(PString(Params^[0])^);
end;

(*
GetEnvVars
----------
function GetEnvVars: TStringArray;

Returns all the environment variables, as `Name=Value`.
*)
procedure _LapeGetEnvVars(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV

  function _GetEnvVars: TStringArray;
  var
    I: Integer;
  begin
    SetLength(Result, GetEnvironmentVariableCount());
    for I := 0 to High(Result) do
      Result[I] := GetEnvironmentString(I + 1);
  end;

begin
  PStringArray(Result)^ := _GetEnvVars();
end;

procedure ImportProcess(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    DumpSection := 'Process';

    ClassWrapperImport(Script.Compiler, 'TProcess');
    addGlobalFunc('function TProcess.Construct(Executable: String; Params: TStringArray = []): TProcess; static;', @_LapeProcess_Construct);
    addGlobalFunc('procedure TProcess.Destroy;', @_LapeProcess_Destroy);
    addProperty('TProcess', 'WorkingDir', 'String', @_LapeProcess_WorkingDir_Read, @_LapeProcess_WorkingDir_Write);
    addProperty('TProcess', 'Env', 'TStringArray', @_LapeProcess_Env_Read, @_LapeProcess_Env_Write);
    addProperty('TProcess', 'Piped', 'Boolean', @_LapeProcess_Piped_Read, @_LapeProcess_Piped_Write);
    addGlobalFunc('procedure TProcess.Start;', @_LapeProcess_Start);
    addGlobalFunc('procedure TProcess.Terminate;', @_LapeProcess_Terminate);
    addGlobalFunc('procedure TProcess.WaitFor; overload;', @_LapeProcess_WaitFor1);
    addGlobalFunc('function TProcess.WaitFor(Timeout: Integer): Boolean; overload;', @_LapeProcess_WaitFor2);
    addGlobalFunc('function TProcess.Read: String;', @_LapeProcess_Read);
    addGlobalFunc('function TProcess.ReadError: String;', @_LapeProcess_ReadError);
    addGlobalFunc('function TProcess.ReadBytes: TByteArray;', @_LapeProcess_ReadBytes);
    addGlobalFunc('function TProcess.ReadUntil(Seq: String; Timeout: Integer = -1): String;', @_LapeProcess_ReadUntil);
    addGlobalFunc('function TProcess.Write(Str: String): Boolean;', @_LapeProcess_Write);
    addGlobalFunc('function TProcess.WriteBytes(Bytes: TByteArray): Boolean;', @_LapeProcess_WriteBytes);
    addProperty('TProcess', 'Running', 'Boolean', @_LapeProcess_Running_Read);
    addProperty('TProcess', 'ExitCode', 'Integer', @_LapeProcess_ExitCode_Read);
    addProperty('TProcess', 'PID', 'Integer', @_LapeProcess_PID_Read);

    addGlobalType('type TProcess', 'TScriptProcess');
    addGlobalFunc('function TScriptProcess.Construct(Script: String; Params: TStringArray = []): TScriptProcess; static;', @_LapeScriptProcess_Construct);

    addGlobalFunc('function ProcessIsRunning(PID: Integer): Boolean', @_LapeProcessIsRunning);
    addGlobalFunc('function ProcessIs64Bit(PID: Integer): Boolean', @_LapeProcessIs64Bit);
    addGlobalFunc('function ProcessPath(PID: Integer): String', @_LapeProcessPath);
    addGlobalFunc('function ProcessMemUsage(PID: Integer): Int64', @_LapeProcessMemUsage);
    addGlobalFunc('function ProcessStartTime(PID: Integer): TDateTime', @_LapeProcessStartTime);
    addGlobalFunc('function ProcessAge(PID: Integer): UInt64', @_LapeProcessAge);
    addGlobalFunc('procedure ProcessTerminate(PID: Integer)', @_LapeProcessTerminate);

    addGlobalFunc('function GetProcessID: Integer', @_LapeGetProcessID);
    addGlobalFunc('function GetProcessArgs: TStringArray', @_LapeGetProcessArgs);
    addGlobalFunc('function GetProcessArg(Key: String): String', @_LapeGetProcessArg);

    addGlobalFunc('function GetEnvVar(Name: String): String', @_LapeGetEnvVar);
    addGlobalFunc('function GetEnvVars: TStringArray', @_LapeGetEnvVars);

    DumpSection := '';
  end;
end;

end.
