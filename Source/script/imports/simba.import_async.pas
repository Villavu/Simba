unit simba.import_async;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.baseclass, simba.script;

procedure ImportASync(Script: TSimbaScript);

implementation

uses
  lptypes,
  simba.script_classwrapper,
  simba.target,
  simba.target_asyncmovemouse;

type
  TASyncMouseWrapper = specialize TClassWrapper<TASyncMouse>;
  PASyncMouseWrapper = ^TASyncMouseWrapper;

  TTargetWrapper = specialize TClassWrapper<TSimbaTarget>;
  PTargetWrapper = ^TTargetWrapper;

(*
ASync
=====
Run a method on a schedule, or move the mouse, in the background on another thread.
*)

(*
TASyncMouse.Construct
---------------------
```
function TASyncMouse.Construct(Target: TTarget): TASyncMouse; static;
```
Construct a ASyncMouse for a target.
The `new` keyword is used like so:
```
m := new TASyncMouse(Target);
```
*)
procedure _LapeASyncMouse_Construct(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PASyncMouseWrapper(Result)^.Instance := TASyncMouse.Create(PTargetWrapper(Params^[0])^.Instance);
end;

procedure _LapeASyncMouse_Destroy(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PASyncMouseWrapper(Params^[0])^.Free();
end;

(*
TASyncMouse.Move
----------------
```
procedure TASyncMouse.Move(Dest: TPoint; Accuracy: Single = 1);
```
*)
procedure _LapeASyncMouse_Move(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PASyncMouseWrapper(Params^[0])^.Instance.Move(PPoint(Params^[1])^, PSingle(Params^[2])^);
end;

(*
TASyncMouse.MouseChangeDest
---------------------------
```
property TASyncMouse.Destination(Value: TPoint);
property TASyncMouse.Destination: TPoint;
```
*)
procedure _LapeASyncMouse_Destination_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PASyncMouseWrapper(Params^[0])^.Instance.Destination := PPoint(Params^[1])^;
end;

procedure _LapeASyncMouse_Destination_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPoint(Result)^ := PASyncMouseWrapper(Params^[0])^.Instance.Destination;
end;

(*
TASyncMouse.IsMoving
--------------------
```
property TASyncMouse.IsMoving: Boolean;
```
*)
procedure _LapeASyncMouse_IsMoving_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PASyncMouseWrapper(Params^[0])^.Instance.IsMoving;
end;

(*
TASyncMouse.Wait
----------------
```
function TASyncMouse.Wait(Timeout: Integer = -1): Boolean
```
*)
procedure _LapeASyncMouse_Wait(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PASyncMouseWrapper(Params^[0])^.Instance.Wait(PInteger(Params^[1])^);
end;

(*
TASyncMouse.Stop
----------------
```
procedure TASyncMouse.Stop;
```
*)
procedure _LapeASyncMouse_Stop(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PASyncMouseWrapper(Params^[0])^.Instance.Stop();
end;

(*
ASync.Schedules
---------------
```
function ASync.Schedules: TStringArray; static;
```
Returns all running schedules.
*)

(*
ASync.ScheduleEvery
-------------------
```
function ASync.ScheduleEvery(Name: String; Method: procedure of object; Interval: Integer); static;
```
Schedule a method to be called every `interval` (in milliseconds).
*)

(*
ASync.ScheduleEvery
-------------------
```
function ASync.ScheduleEvery(Name: String; Method: procedure(Params: TPointerArray) of object; Params: TPointerArray; Interval: Integer); static;
```
ScheduleEvery with passing parameters to the method (as TPointerArray).
*)

(*
ASync.ScheduleStop
------------------
```
procedure ASync.ScheduleStop(Name: String); static;
```
Stop a scheduled method.
*)

procedure ImportASync(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    DumpSection := 'ASync';

    ClassWrapperImport(Script.Compiler, 'TASyncMouse');
    addGlobalFunc('function TASyncMouse.Construct(Target: TTarget): TASyncMouse; static;', @_LapeASyncMouse_Construct);
    addGlobalFunc('procedure TASyncMouse.Destroy;', @_LapeASyncMouse_Destroy);
    addGlobalFunc('property TASyncMouse.Destination: TPoint;', @_LapeASyncMouse_Destination_Read);
    addGlobalFunc('property TASyncMouse.Destination(Value: TPoint);', @_LapeASyncMouse_Destination_Write);
    addGlobalFunc('property TASyncMouse.IsMoving: Boolean', @_LapeASyncMouse_IsMoving_Read);
    addGlobalFunc('function TASyncMouse.Wait(Timeout: Integer = -1): Boolean;', @_LapeASyncMouse_Wait);
    addGlobalFunc('procedure TASyncMouse.Stop;', @_LapeASyncMouse_Stop);
    addGlobalFunc('procedure TASyncMouse.Move(Dest: TPoint; Accuracy: Single = 0.5); overload;', @_LapeASyncMouse_Move);

    // namespace
    addGlobalType('record end;', 'ASync');

    addGlobalFunc(
      'function ASync.Schedules: TStringArray; static;', [
      'begin',
      '  Result := _ScheduleNames();',
      'end;'
    ]);
    addGlobalFunc(
      'procedure ASync.ScheduleEvery(Name: String; Method: procedure of object; Interval: Integer); static; overload;', [
      'begin',
      '  _ScheduleEvery(Name, @Method, Interval);',
      'end;'
    ]);
    addGlobalFunc(
      'procedure ASync.ScheduleEvery(Name: String; Method: procedure(Params: TPointerArray) of object; Params: TPointerArray; Interval: Integer); static; overload;', [
      'begin',
      '  _ScheduleEveryEx(Name, @Method, Params, Interval);',
      'end;'
    ]);
    addGlobalFunc(
      'procedure ASync.ScheduleStop(Name: String); static;', [
      'begin',
      '  _ScheduleStop(Name);',
      'end;'
    ]);

    DumpSection := '';
  end;
end;

end.
