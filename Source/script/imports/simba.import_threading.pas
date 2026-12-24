{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.import_threading;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.script;

procedure ImportThreading(Script: TSimbaScript);

implementation

uses
  syncobjs, lptypes, lpvartypes,
  simba.threading, simba.script_classwrapper, simba.script_threading;

type
  TThreadWrapper = specialize TClassWrapper<TSimbaScriptSpawnedThread>;
  PThreadWrapper = ^TThreadWrapper;

  TLockWrapper = specialize TClassWrapper<TCriticalSection>;
  PLockWrapper = ^TLockWrapper;

(*
Threading
=========
Multithreading methods.

A thread runs a script method at the same time as the rest of the script:

```
var
  Thread: TThread;
begin
  Thread := new TThread(@Worker);
  Thread.Start();
  Thread.WaitFor();
end;
```

A thread is a managed object, there is no `Free`. One that is running carries on when the
script drops it, and is freed once it finishes. Threads still running when the script ends are
stopped.
*)

(*
new TThread
-----------
```
Thread := new TThread(@Method, Args...);
```
A thread that runs `Method` once started. `Method` is a script procedure, or a method of a record
or object (`@Rec.Method`).

Arguments for `Method` follow it, one for each parameter (defaults are not used), and are copied
when the thread is made:
```
procedure Worker(N: Int32; S: String);

Thread := new TThread(@Worker, 5, 'abc');
```
An array or object argument still refers to the same array or object, use `Copy` if the thread
needs its own.

A `var`, `out` or `constref` parameter is not copied, the thread uses the variable itself:
```
procedure Find(Img: TImage; var TPA: TPointArray);

Thread := new TThread(@Find, Img, TPA);
Thread.Start();
Thread.WaitFor();
WriteLn(TPA);
```
The variable must stay in scope until the thread has finished, or the thread writes over other
memory. Use `WaitFor` or a `TThreadLock` before reading it.
*)

procedure _LapeThread_Create(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PThreadWrapper(Result)^.Instance := TSimbaScriptSpawnedThread.Create(TLapeCodeEmitter(Params^[0]), PMethod(Params^[1])^, Params^[2]^, PInt32(Params^[3])^, PPointer(Params^[4])^);
end;

procedure _LapeThread_Destroy(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  with PThreadWrapper(Params^[0])^ do
    if (Instance <> nil) then
    begin
      Instance.DecRef();
      Instance := nil;
    end;
end;

(*
TThread.Start
-------------
```
procedure TThread.Start;
```
Starts running the method. A thread can only be started once.
*)
procedure _LapeThread_Start(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PThreadWrapper(Params^[0])^.Instance.Start();
end;

(*
TThread.WaitFor
---------------
```
procedure TThread.WaitFor;
function TThread.WaitFor(Timeout: Int32): Boolean;
```
Waits for the thread to finish. With a timeout (in milliseconds), returns False if it has not
finished by then.
*)
procedure _LapeThread_WaitFor1(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PThreadWrapper(Params^[0])^.Instance.WaitFor();
end;

procedure _LapeThread_WaitFor2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PThreadWrapper(Params^[0])^.Instance.WaitFor(PInt32(Params^[1])^);
end;

(*
TThread.Terminate
-----------------
```
procedure TThread.Terminate;
```
Asks the thread to stop: sets `Terminated`, which the method should check. A thread terminated
before it starts still runs the method once started.
*)
procedure _LapeThread_Terminate(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PThreadWrapper(Params^[0])^.Instance.Terminate();
end;

(*
TThread.Terminated
------------------
```
property TThread.Terminated: Boolean;
```
True once `Terminate` has been called, or the script is ending.
*)
procedure _LapeThread_Terminated_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PThreadWrapper(Params^[0])^.Instance.Terminated;
end;

(*
TThread.Running
---------------
```
property TThread.Running: Boolean;
```
True once started, until the method (and OnFinish) has finished.
*)
procedure _LapeThread_Running_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PThreadWrapper(Params^[0])^.Instance.Running;
end;

(*
TThread.ThreadID
----------------
```
property TThread.ThreadID: UInt64;
```
The operating system's id for the thread.
*)
procedure _LapeThread_ThreadID_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PUInt64(Result)^ := UInt64(PThreadWrapper(Params^[0])^.Instance.ThreadID);
end;

(*
TThread.Name
------------
```
property TThread.Name: String;
property TThread.Name(Value: String);
```
A name to tell threads apart, empty by default. Debuggers show it too.
*)
procedure _LapeThread_Name_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PThreadWrapper(Params^[0])^.Instance.Name;
end;

procedure _LapeThread_Name_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PThreadWrapper(Params^[0])^.Instance.Name := PString(Params^[1])^;
end;

(*
TThread.FatalException
----------------------
```
property TThread.FatalException: String;
```
The message of the exception that ended the method (or else OnFinish), empty if there was none.
*)
procedure _LapeThread_FatalException_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PThreadWrapper(Params^[0])^.Instance.FatalException;
end;

(*
ToString(TThread)
-----------------
```
function ToString(constref Thread: TThread): String; override;
```
The name and state, and the fatal exception if there is one. `WriteLn(Thread)` prints it.
*)
procedure _LapeThread_ToString(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PThreadWrapper(Params^[0])^.Instance.ToString();
end;

(*
TThread.OnFinish
----------------
```
property TThread.OnFinish: TThreadEvent;
property TThread.OnFinish(Value: TThreadEvent);
```
Runs on the thread after the method, even if the method raised. Set it before `Start`.
```
type
  TThreadEvent = procedure(Thread: TThread) of object;
```
`Thread` is the thread that finished:
```
procedure Finished(Thread: TThread);
begin
  WriteLn(Thread.Name, ' finished ', Thread.FatalException);
end;

Thread.OnFinish := @Finished;
```
*)
procedure _LapeThread_OnFinish_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PMethod(Result)^ := PThreadWrapper(Params^[0])^.Instance.OnFinish;
end;

procedure _LapeThread_OnFinish_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PThreadWrapper(Params^[0])^.Instance.OnFinish := PMethod(Params^[1])^;
end;

(*
CurrentThread
-------------
```
function CurrentThread: TThread;
```
The thread running the calling code, so its method can read `Terminated`, `Name` and so on.
Nil on the script's main thread.
```
procedure Worker;
begin
  while not CurrentThread.Terminated do
    Sleep(100);
end;
```
*)
procedure _LapeCurrentThread(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
var
  Thread: TSimbaScriptSpawnedThread;
begin
  Thread := TSimbaScriptSpawnedThread.Current;
  if (Thread <> nil) then
  begin
    Thread.IncRef();
    PThreadWrapper(Result)^.Instance := Thread;
  end;
end;

(*
TThreadLock.Construct
---------------------
```
function TThreadLock.Construct: TThreadLock; static;
```
A lock lets one thread at a time run the code between `Enter` and `Leave`. Use the `new` keyword.
*)
procedure _LapeLock_Construct(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PLockWrapper(Result)^.Instance := TCriticalSection.Create();
end;

procedure _LapeLock_Destroy(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PLockWrapper(Params^[0])^.Free();
end;

(*
TThreadLock.TryEnter
--------------------
```
function TThreadLock.TryEnter: Boolean;
```
Enters the lock if no other thread is inside it, else returns False without waiting.
*)
procedure _LapeLock_TryEnter(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PLockWrapper(Params^[0])^.Instance.TryEnter();
end;

(*
TThreadLock.Enter
-----------------
```
procedure TThreadLock.Enter;
```
Enters the lock, waiting for any other thread to leave it first.
*)
procedure _LapeLock_Enter(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PLockWrapper(Params^[0])^.Instance.Enter();
end;

(*
TThreadLock.Leave
-----------------
```
procedure TThreadLock.Leave;
```
Call once for each `Enter`, or `TryEnter` that returned True.
*)
procedure _LapeLock_Leave(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PLockWrapper(Params^[0])^.Instance.Leave();
end;

procedure ImportThreading(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    DumpSection := 'Threading';

    addGlobalVar(
      'record'                    + LineEnding +
       '  CoreCount: Int32;'      + LineEnding +
       '  ThreadCount: Int32;'    + LineEnding +
       '  PhysicalMemory: Int32;' + LineEnding +
       '  PCoreCount: Int32;'     + LineEnding +
       'end;',
       @SimbaCPUInfo,
       'CPUInfo'
    ).isConstant := True;

    ClassWrapperImport(Script.Compiler, 'TThread');
    addGlobalType('procedure(Thread: TThread) of object', 'TThreadEvent');
    addGlobalFunc('procedure TThread.Destroy;', @_LapeThread_Destroy);
    addGlobalFunc('procedure TThread.Start;', @_LapeThread_Start);
    addGlobalFunc('procedure TThread.WaitFor; overload;', @_LapeThread_WaitFor1);
    addGlobalFunc('function TThread.WaitFor(Timeout: Int32): Boolean; overload;', @_LapeThread_WaitFor2);
    addGlobalFunc('procedure TThread.Terminate;', @_LapeThread_Terminate);
    addProperty('TThread', 'Terminated', 'Boolean', @_LapeThread_Terminated_Read);
    addProperty('TThread', 'Running', 'Boolean', @_LapeThread_Running_Read);
    addProperty('TThread', 'ThreadID', 'UInt64', @_LapeThread_ThreadID_Read);
    addProperty('TThread', 'Name', 'String', @_LapeThread_Name_Read, @_LapeThread_Name_Write);
    addProperty('TThread', 'FatalException', 'String', @_LapeThread_FatalException_Read);
    addProperty('TThread', 'OnFinish', 'TThreadEvent', @_LapeThread_OnFinish_Read, @_LapeThread_OnFinish_Write);
    addGlobalFunc('function CurrentThread: TThread;', @_LapeCurrentThread);
    addGlobalFunc('function ToString(constref Thread: TThread): String; override;', @_LapeThread_ToString);

    ClassWrapperImport(Script.Compiler, 'TThreadLock');
    addGlobalFunc('function TThreadLock.Construct: TThreadLock; static;', @_LapeLock_Construct);
    addGlobalFunc('procedure TThreadLock.Destroy;', @_LapeLock_Destroy);
    addGlobalFunc('function TThreadLock.TryEnter: Boolean;', @_LapeLock_TryEnter);
    addGlobalFunc('procedure TThreadLock.Enter;', @_LapeLock_Enter);
    addGlobalFunc('procedure TThreadLock.Leave;', @_LapeLock_Leave);

    DumpSection := '';

    // called by `new TThread`, see simba.script_threading
    addGlobalFunc('function _ThreadCreate(Method: TMethod; var Params; ParamsSize: Int32; constref DisposeParams): TThread;', @_LapeThread_Create, [Emitter]);
  end;
end;

end.
