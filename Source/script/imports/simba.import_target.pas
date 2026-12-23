unit simba.import_target;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.script, simba.script_classwrapper;

procedure ImportTarget(Script: TSimbaScript);

implementation

uses
  lptypes, ffi,
  simba.colormath, simba.dtm, simba.misc,
  simba.target, simba.canvas_external, simba.image,
  simba.vartype_quad, simba.vartype_string;

type
  PMouseButton = ^EMouseButton;
  PKeyCode = ^EKeyCode;
  PTargetEvent = ^ETargetEvent;
  PQuad = ^TQuad;
  PSimbaTargetKind = ^ESimbaTargetKind;
  PSimbaTargetInfo = ^TSimbaTargetInfo;
  PSimbaTargetOptions = ^TSimbaTargetOptions;

  TTargetWrapper = specialize TClassWrapper<TSimbaTarget>;
  PTargetWrapper = ^TTargetWrapper;

  TImageWrapper = specialize TClassWrapper<TSimbaImage>;
  PImageWrapper = ^TImageWrapper;

(*
Target
======
Target related methods.

A TTarget is a `TFinder`: `FindColor`, `FindImage`, `FindDTM` and the rest are documented there and are all on `Target`.
*)

(*
TTargetOptions.ForceFocus
-------------------------
```
property TTargetOptions.ForceFocus: Boolean;
property TTargetOptions.ForceFocus(Value: Boolean);
```

Request window focus before mouse/key press.
*)
procedure _LapeTargetOptions_ForceFocus_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PSimbaTargetOptions(Params^[0])^.ForceFocus;
end;

procedure _LapeTargetOptions_ForceFocus_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.ForceFocus := PBoolean(Params^[1])^;
end;

(*
TTargetOptions.MousePressMin
----------------------------
```
property TTargetOptions.MousePressMin: Integer;
property TTargetOptions.MousePressMin(Value: Integer);
```

When clicking the mouse with `MouseClick` the minimum milliseconds to hold the button down for.
*)
procedure _LapeTargetOptions_MousePressMin_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PSimbaTargetOptions(Params^[0])^.MousePressMin;
end;

procedure _LapeTargetOptions_MousePressMin_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.MousePressMin := PInteger(Params^[1])^;
end;

(*
TTargetOptions.MousePressMax
----------------------------
```
property TTargetOptions.MousePressMax: Integer;
property TTargetOptions.MousePressMax(Value: Integer);
```

When clicking the mouse with `MouseClick` the maximum milliseconds to hold the button down for.
*)
procedure _LapeTargetOptions_MousePressMax_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PSimbaTargetOptions(Params^[0])^.MousePressMax;
end;

procedure _LapeTargetOptions_MousePressMax_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.MousePressMax := PInteger(Params^[1])^;
end;

(*
TTargetOptions.MouseSpeed
-------------------------
```
property TTargetOptions.MouseSpeed: Double;
property TTargetOptions.MouseSpeed(Value: Double);
```
*)
procedure _LapeTargetOptions_MouseSpeed_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PDouble(Result)^ := PSimbaTargetOptions(Params^[0])^.MouseSpeed;
end;

procedure _LapeTargetOptions_MouseSpeed_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.MouseSpeed := PDouble(Params^[1])^;
end;

(*
TTargetOptions.MouseGravity
---------------------------
```
property TTargetOptions.MouseGravity: Double;
property TTargetOptions.MouseGravity(Value: Double);
```
*)
procedure _LapeTargetOptions_MouseGravity_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PDouble(Result)^ := PSimbaTargetOptions(Params^[0])^.MouseGravity;
end;

procedure _LapeTargetOptions_MouseGravity_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.MouseGravity := PDouble(Params^[1])^;
end;

(*
TTargetOptions.MouseWind
------------------------
```
property TTargetOptions.MouseWind: Double;
property TTargetOptions.MouseWind(Value: Double);
```
*)
procedure _LapeTargetOptions_MouseWind_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PDouble(Result)^ := PSimbaTargetOptions(Params^[0])^.MouseWind;
end;

procedure _LapeTargetOptions_MouseWind_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.MouseWind := PDouble(Params^[1])^;
end;

(*
TTargetOptions.MouseTimeout
---------------------------
```
property TTargetOptions.MouseTimeout: Integer;
property TTargetOptions.MouseTimeout(Value: Integer);
```
*)
procedure _LapeTargetOptions_MouseTimeout_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PSimbaTargetOptions(Params^[0])^.MouseTimeout;
end;

procedure _LapeTargetOptions_MouseTimeout_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.MouseTimeout := PInteger(Params^[1])^;
end;

(*
TTargetOptions.KeyPressMin
--------------------------
```
property TTargetOptions.KeyPressMin: Integer;
property TTargetOptions.KeyPressMin(Value: Integer);
```

When pressing a key with `KeyPress/KeySend` the minimum milliseconds to hold the button down for.
*)
procedure _LapeTargetOptions_KeyPressMin_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PSimbaTargetOptions(Params^[0])^.KeyPressMin;
end;

procedure _LapeTargetOptions_KeyPressMin_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.KeyPressMin := PInteger(Params^[1])^;
end;

(*
TTargetOptions.KeyPressMax
--------------------------
```
property TTargetOptions.KeyPressMax: Integer;
property TTargetOptions.KeyPressMax(Value: Integer);
```

When pressing a key with `KeyPress/KeySend` maximum milliseconds to hold the button down for.
*)
procedure _LapeTargetOptions_KeyPressMax_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PSimbaTargetOptions(Params^[0])^.KeyPressMax;
end;

procedure _LapeTargetOptions_KeyPressMax_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Params^[0])^.KeyPressMax := PInteger(Params^[1])^;
end;

(*
TTarget.Construct
-----------------
```
function TTarget.Construct: TTarget; static;
```

TTarget constructor. Use the `new` keyword to call this method like so:
```
myTarget := new TTarget();
```
*)
procedure _LapeTarget_Construct(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Result)^.Instance := TSimbaTarget.Create();
  PTargetWrapper(Result)^.Instance.Sender := PPointer(Result)^;
end;

procedure _LapeTarget_Destroy(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Free();
end;

(*
TTarget.SetDesktop
------------------
```
procedure TTarget.SetDesktop;
```

Sets the desktop as the target.

```{note}
This is the default target for any TTarget created
```
*)
procedure _LapeTarget_SetDesktop(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.SetDesktop();
end;

(*
TTarget.SetImage
----------------
```
procedure TTarget.SetImage(TImage: TImage);
```

Sets the TSimbaImage as a target.

```{note}
Ownership of the image is taken. It will be freed whenever the target is changed or freed
```
*)
procedure _LapeTarget_SetImage(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  if PImageWrapper(Params^[1])^.IsNil then
    PTargetWrapper(Params^[0])^.Instance.SetImage(nil)
  else
  begin
    PTargetWrapper(Params^[0])^.Instance.SetImage(PImageWrapper(Params^[1])^.Instance);
    PImageWrapper(Params^[1])^.Owner := EObjectOwner.NATIVE;
  end;
end;

(*
TTarget.SetWindow
-----------------
```
procedure TTarget.SetWindow(Window: TWindowHandle);
```

Sets a window handle as a target.
*)
procedure _LapeTarget_SetWindow(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.SetWindow(PWindowHandle(Params^[1])^);
end;

(*
TTarget.SetEIOS
---------------
```
procedure TTarget.SetEIOS(Plugin, Args: String);
```

Sets a plugin (via EIOS API) as the target.
*)
procedure _LapeTarget_SetEIOS(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.SetEIOS(PString(Params^[1])^, PString(Params^[2])^);
end;

(*
TTarget.SetPlugin
-----------------
```
procedure TTarget.SetPlugin(FileName, Args: String);
```

Sets a plugin (via SimbaPluginTarget API) as the target.
For more details about the API see <http://villavu.github.io/Simba/tutorials/plugins/plugin-target.html>
*)
procedure _LapeTarget_SetPlugin1(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.SetPlugin(PString(Params^[1])^, PString(Params^[2])^);
end;

(*
TTarget.SetPlugin
-----------------
```
procedure TTarget.SetPlugin(FileName, Args: String; out Canvas: TExternalCanvas);
```

Overloaded version that returns a "external canvas" to draw on.
*)
procedure _LapeTarget_SetPlugin2(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.SetPlugin(PString(Params^[1])^, PString(Params^[2])^, TSimbaExternalCanvas(Params^[3]^));
end;

(*
TTarget.FreezeImage
-------------------
```
procedure TTarget.FreezeImage(Bounds: TBox = [-1,-1,-1,-1]);
```
*)
procedure _LapeTarget_FreezeImage(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.FreezeImage(PBox(Params^[1])^);
end;

(*
TTarget.UnFreezeImage
---------------------
```
procedure TTarget.UnFreezeImage;
```
*)
procedure _LapeTarget_UnFreezeImage(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.UnFreezeImage();
end;

(*
TTarget.IsImageFrozen
---------------------
```
function TTarget.IsImageFrozen: Boolean;
```
*)
procedure _LapeTarget_IsImageFrozen(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.IsImageFrozen();
end;

(*
TTarget.GetImage
----------------
```
function TTarget.GetImage(Bounds: TBox = [-1,-1,-1,-1]): TImage;
```

Returns the image of the target in the desired bounds.
If bounds is not specified the entire target image is returned.
*)
procedure _LapeTarget_GetImage(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PImageWrapper(Result)^.Instance := PTargetWrapper(Params^[0])^.Instance.GetImage(PBox(Params^[1])^);
end;

(*
TTarget.IsValid
---------------
```
function TTarget.IsValid: Boolean;
```
*)
procedure _LapeTarget_IsValid(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.IsValid();
end;

(*
TTarget.IsFocused
-----------------
```
function TTarget.IsFocused: Boolean;
```
*)
procedure _LapeTarget_IsFocused(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.IsFocused();
end;

(*
TTarget.Focus
-------------
```
function TTarget.Focus: Boolean;
```
*)
procedure _LapeTarget_Focus(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.Focus();
end;

(*
TTarget.ToString
----------------
```
function TTarget.ToString: String;
```
*)
procedure _LapeTarget_ToString(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PTargetWrapper(Params^[0])^.Instance.ToString();
end;

(*
TTarget.CustomClientArea
------------------------
```
property TTarget.CustomClientArea: TBox;
property TTarget.CustomClientArea(Value: TBox);
```

Set a custom client area within the bounds of the target.

```
Target.CustomClientArea := [100,100,600,600];
Input.MouseMove([1,1]); // Will move the mouse to [101,101] on the "real" bounds
```
*)
procedure _LapeTarget_SetCustomClientArea(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.CustomClientArea := PBox(Params^[1])^;
end;

procedure _LapeTarget_GetCustomClientArea(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBox(Result)^ := PTargetWrapper(Params^[0])^.Instance.CustomClientArea;
end;

(*
TTarget.Bounds
--------------
```
property TTarget.Bounds: TBox;
```
*)
procedure _LapeTarget_Bounds(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBox(Result)^ := PTargetWrapper(Params^[0])^.Instance.Bounds;
end;

(*
TTarget.Width
-------------
```
property TTarget.Width: Integer;
```
*)
procedure _LapeTarget_Width(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PTargetWrapper(Params^[0])^.Instance.Width;
end;

(*
TTarget.Height
--------------
```
property TTarget.Height: Integer;
```
*)
procedure _LapeTarget_Height(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PTargetWrapper(Params^[0])^.Instance.Height;
end;

(*
TTarget.Size
------------
```
property TTarget.Size: TSize;
```

Returns the targets dimensions as in a TSize.
*)
procedure _LapeTarget_Size(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSize(Result)^ := PTargetWrapper(Params^[0])^.Instance.Size;
end;

(*
TTarget.Info
------------
```
property TTarget.Info: TTargetInfo;
```
Return (read only) info for the current target.
This includes the target type and such info relating to what is targetted.

```
  TTargetInfo = record
    Kind: ETargetKind;
    Image: TImage;
    Window: TWindowHandle;
    PluginFile: String;
    PluginTarget: Pointer;
    EIOSFile: String;
    EIOSTarget: Pointer;
  end;
```
*)
procedure _LapeTarget_Info_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetInfo(Result)^ := PTargetWrapper(Params^[0])^.Instance.TargetInfo;
end;

(*
TTarget.Options
---------------
```
property TTarget.Options: TTargetOptions;
```
Returns options for the target.
Mostly contains input options controlling speed of mouse/keyboard.

Example for changing the mouse speed:
```
Target.Options.MouseSpeed := 15;
```
*)
procedure _LapeTarget_Options_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PSimbaTargetOptions(Result)^ := PTargetWrapper(Params^[0])^.Instance.Options;
end;

(*
TTarget.AddEvent
----------------
```
function TTarget.AddEvent(EventType: ETargetEvent; Event: TTargetEvent): Integer;
```
Add an event. Valid events are:
  - `ETargetEvent.TARGET_CHANGE`
  - `ETargetEvent.TARGET_INVALID`
  - `ETargetEvent.TARGET_RESIZE`
  - `ETargetEvent.MOUSE_TELEPORT`
  - `ETargetEvent.MOUSE_BUTTON`

Returns the index of the added event, use for RemoveEvent.
*)
procedure _LapeTarget_AddEvent(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PTargetWrapper(Params^[0])^.Instance.AddEvent(PTargetEvent(Params^[1])^, TSimbaTargetEvent(Params^[2]^));
end;

(*
TTarget.RemoveEvent
-------------------
```
procedure TTarget.RemoveEvent(EventType: ETargetEventType; Index: Integer);
```
*)
procedure _LapeTarget_RemoveEvent(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.RemoveEvent(PTargetEvent(Params^[1])^, PInteger(Params^[2])^);
end;

(*
TTarget.MouseTeleport
---------------------
```
procedure TTarget.MouseTeleport(P: TPoint);
```

Instantly moves the mouse to `P`
*)
procedure _LapeTarget_MouseTeleport(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseTeleport(PPoint(Params^[1])^);
end;

(*
TTarget.MouseClick
------------------
```
procedure TTarget.MouseClick(Button: EMouseButton);
```
*)
procedure _LapeTarget_MouseClick(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseClick(PMouseButton(Params^[1])^);
end;

(*
TTarget.MouseDown
-----------------
```
procedure TTarget.MouseDown(Button: EMouseButton);
```
*)
procedure _LapeTarget_MouseDown(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseDown(PMouseButton(Params^[1])^);
end;

(*
TTarget.MouseUp
---------------
```
procedure TTarget.MouseUp(Button: EMouseButton);
```
*)
procedure _LapeTarget_MouseUp(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseUp(PMouseButton(Params^[1])^);
end;

(*
TTarget.MouseScroll
-------------------
```
procedure TTarget.MouseScroll(Scrolls: Integer);
```
*)
procedure _LapeTarget_MouseScroll(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseScroll(PInteger(Params^[1])^);
end;

(*
TTarget.MousePressed
--------------------
```
function TTarget.MousePressed(Button: EMouseButton): Boolean;
```
*)
procedure _LapeTarget_MousePressed(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.MousePressed(PMouseButton(Params^[1])^);
end;

(*
TTarget.MouseMove
-----------------
```
procedure TTarget.MouseMove(Dest: TPoint);
```

Move the mouse in a "human-like" way.
Speed, Gravity and Wind variables of `Options` variable affects this.

```{note}
The algorithm used is WindMouse. For more details see <https://ben.land/post/2021/04/25/windmouse-human-mouse-movement>
```
*)
procedure _LapeTarget_MouseMove1(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseMove(PPoint(Params^[1])^);
end;

(*
TTarget.MouseMove
-----------------
```
procedure MouseMove(Box: TBox; ForcedMove: Boolean = False); overload;
procedure MouseMove(Quad: TQuad; ForcedMove: Boolean = False); overload;
```

`MouseMove` overloads.
Use `ForcedMove` to determine if the mouse will still move if it's already inside the box/quad.
*)
procedure _LapeTarget_MouseMove2(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseMove(PBox(Params^[1])^, PBoolean(Params^[2])^);
end;

procedure _LapeTarget_MouseMove3(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseMove(PQuad(Params^[1])^, PBoolean(Params^[2])^);
end;

(*
TTarget.MouseXY
---------------
```
property TTarget.MouseXY: TPoint;
property TTarget.MouseXY(Value: TPoint);
```
*)
procedure _LapeTarget_MouseXY_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPoint(Result)^ := PTargetWrapper(Params^[0])^.Instance.MouseXY;
end;

procedure _LapeTarget_MouseXY_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseXY := PPoint(Params^[1])^;
end;

(*
TTarget.MouseX
--------------
```
property TTarget.MouseX: Integer;
property TTarget.MouseX(Value: Integer);
```
*)
procedure _LapeTarget_MouseX_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PTargetWrapper(Params^[0])^.Instance.MouseX;
end;

procedure _LapeTarget_MouseX_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseX := PInteger(Params^[1])^;
end;

(*
TTarget.MouseY
--------------
```
property TTarget.MouseY: Integer;
property TTarget.MouseY(Value: Integer);
```
*)
procedure _LapeTarget_MouseY_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PTargetWrapper(Params^[0])^.Instance.MouseY;
end;

procedure _LapeTarget_MouseY_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.MouseY := PInteger(Params^[1])^;
end;

(*
TTarget.KeySend
---------------
```
procedure TTarget.KeySend(Text: String);
```
*)
procedure _LapeTarget_KeySend(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.KeySend(PString(Params^[1])^);
end;

(*
TTarget.KeyDown
---------------
```
procedure TTarget.KeyDown(Key: EKeyCode);
```
*)
procedure _LapeTarget_KeyDown(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.KeyDown(PKeyCode(Params^[1])^);
end;

(*
TTarget.KeyUp
-------------
```
procedure TTarget.KeyUp(Key: EKeyCode);
```
*)
procedure _LapeTarget_KeyUp(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.KeyUp(PKeyCode(Params^[1])^);
end;

(*
TTarget.KeyPress
----------------
```
procedure TTarget.KeyPress(Key: EKeyCode);
```
*)
procedure _LapeTarget_KeyPress(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.KeyPress(PKeyCode(Params^[1])^);
end;

(*
TTarget.KeyPressed
------------------
```
function TTarget.KeyPressed(Key: EKeyCode): Boolean;
```
*)
procedure _LapeTarget_KeyPressed(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.KeyPressed(PKeyCode(Params^[1])^);
end;

(*
TTarget.KeyCodeFromChar
-----------------------
```
function TTarget.KeyCodeFromChar(C: Char): EKeyCode;
```
*)
procedure _LapeTarget_KeyCodeFromChar(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PKeyCode(Result)^ := PTargetWrapper(Params^[0])^.Instance.KeyCodeFromChar(PChar(Params^[1])^);
end;

(*
TTarget.GetPixelDifference
--------------------------
```
function TTarget.GetPixelDifference(WaitTime: Integer; Bounds: TBox = [-1,-1,-1,-1]): TPointArray;
function TTarget.GetPixelDifference(WaitTime: Integer; Tolerance: Single; Bounds: TBox = [-1,-1,-1,-1]): TPointArray;
```

The pixels that changed over `WaitTime` milliseconds.
*)
procedure _LapeTarget_GetPixelDifference1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPointArray(Result)^ := PTargetWrapper(Params^[0])^.Instance.GetPixelDifference(PInteger(Params^[1])^, PBox(Params^[2])^);
end;

procedure _LapeTarget_GetPixelDifference2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPointArray(Result)^ := PTargetWrapper(Params^[0])^.Instance.GetPixelDifference(PInteger(Params^[1])^, PSingle(Params^[2])^, PBox(Params^[3])^);
end;

{$IFDEF USE_WGCAPTURE}
procedure _LapeTarget_WGCEnabled_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.WGCEnabled;
end;

procedure _LapeTarget_WGCEnabled_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PTargetWrapper(Params^[0])^.Instance.WGCEnabled := PBoolean(Params^[1])^;
end;

procedure _LapeTarget_WGCSupported_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PTargetWrapper(Params^[0])^.Instance.WGCSupported;
end;

procedure _LapeTarget_GetLastWGCError_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PString(Result)^ := PTargetWrapper(Params^[0])^.Instance.WGCLastError;
end;
{$ENDIF}

procedure ImportTarget(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    DumpSection := 'Target';

    addGlobalType('type TFinder', 'TTarget'); // a TFinder: every finder is on it
    with addGlobalVar('TTarget', '[]', 'Target') do
      Used := duTrue;

    addGlobalType(specialize GetEnumDecl<ESimbaTargetKind>(True, False), 'ETargetKind');
    addGlobalType(specialize GetEnumDecl<ETargetEvent>(True, False), 'ETargetEvent');
    addGlobalType(specialize GetEnumDecl<EMouseButton>(True, False), 'EMouseButton');
    addGlobalType(specialize GetEnumDecl<EKeyCode>(True, True), 'EKeyCode');

    addGlobalType('type Pointer', 'TTargetOptions');
    addProperty('TTargetOptions', 'ForceFocus', 'Boolean', @_LapeTargetOptions_ForceFocus_Read, @_LapeTargetOptions_ForceFocus_Write);
    addProperty('TTargetOptions', 'MousePressMin', 'Integer', @_LapeTargetOptions_MousePressMin_Read, @_LapeTargetOptions_MousePressMin_Write);
    addProperty('TTargetOptions', 'MousePressMax', 'Integer', @_LapeTargetOptions_MousePressMax_Read, @_LapeTargetOptions_MousePressMax_Write);
    addProperty('TTargetOptions', 'MouseSpeed', 'Double', @_LapeTargetOptions_MouseSpeed_Read, @_LapeTargetOptions_MouseSpeed_Write);
    addProperty('TTargetOptions', 'MouseGravity', 'Double', @_LapeTargetOptions_MouseGravity_Read, @_LapeTargetOptions_MouseGravity_Write);
    addProperty('TTargetOptions', 'MouseWind', 'Double', @_LapeTargetOptions_MouseWind_Read, @_LapeTargetOptions_MouseWind_Write);
    addProperty('TTargetOptions', 'MouseTimeout', 'Integer', @_LapeTargetOptions_MouseTimeout_Read, @_LapeTargetOptions_MouseTimeout_Write);
    addProperty('TTargetOptions', 'KeyPressMin', 'Integer', @_LapeTargetOptions_KeyPressMin_Read, @_LapeTargetOptions_KeyPressMin_Write);
    addProperty('TTargetOptions', 'KeyPressMax', 'Integer', @_LapeTargetOptions_KeyPressMax_Read, @_LapeTargetOptions_KeyPressMax_Write);

    addCode([
      'function ToString(constref Param: TTargetOptions): String; override;',
      'begin',
      '  Result :=',
      '    "ForceFocus="    + ToString(Param.ForceFocus)    + LINE_SEP +',
      '    "MousePressMin=" + ToString(Param.MousePressMin) + LINE_SEP +',
      '    "MousePressMax=" + ToString(Param.MousePressMax) + LINE_SEP +',
      '    "MouseSpeed="    + ToString(Param.MouseSpeed)    + LINE_SEP +',
      '    "MouseGravity="  + ToString(Param.MouseGravity)  + LINE_SEP +',
      '    "MouseWind="     + ToString(Param.MouseWind)     + LINE_SEP +',
      '    "MouseTimeout="  + ToString(Param.MouseTimeout)  + LINE_SEP +',
      '    "KeyPressMin="   + ToString(Param.KeyPressMin)   + LINE_SEP +',
      '    "KeyPressMax="   + ToString(Param.KeyPressMax);',
      'end;'
    ]);

    addGlobalType([
      'record',
      '  EventType: ETargetEvent;',
      '',
      '  TargetResize: record',
      '    Width, Height: Integer;',
      '  end;',
      '',
      '  TargetChange: record',
      '    { nothing }',
      '  end;',
      '',
      '  TargetInvalid: record',
      '    { nothing }',
      '  end;',
      '',
      '  MouseButton: record',
      '    Button: EMouseButton;',
      '    Down: Boolean;',
      '  end;',
      '',
      '  MouseTeleport: record',
      '    X: Integer;',
      '    Y: Integer;',
      '  end;',
      'end;'],
      'TTargetEventData'
    );
    addGlobalType('procedure(Sender: TTarget; Data: TTargetEventData) of object', 'TTargetEvent', FFI_DEFAULT_ABI);

    addGlobalType([
      'record',
      '  Kind: ETargetKind;',
      '  Image: TImage;',
      '  Window: TWindowHandle;',
      '  PluginFile: String;',
      '  PluginTarget: Pointer;',
      '  EIOSFile: String;',
      '  EIOSTarget: Pointer;',
      'end;'],
      'TTargetInfo'
    );

    addGlobalFunc('function TTarget.Construct: TTarget; static;', @_LapeTarget_Construct);
    addGlobalFunc('procedure TTarget.Destroy;', @_LapeTarget_Destroy);

    addGlobalFunc('function TTarget.AddEvent(EventType: ETargetEvent; Event: TTargetEvent): Integer', @_LapeTarget_AddEvent);
    addGlobalFunc('procedure TTarget.RemoveEvent(EventType: ETargetEvent; Index: Integer);', @_LapeTarget_RemoveEvent);

    addGlobalFunc('procedure TTarget.SetDesktop', @_LapeTarget_SetDesktop);
    addGlobalFunc('procedure TTarget.SetImage(TImage: TImage)', @_LapeTarget_SetImage);
    addGlobalFunc('procedure TTarget.SetWindow(Window: TWindowHandle)', @_LapeTarget_SetWindow);
    addGlobalFunc('procedure TTarget.SetEIOS(Plugin, Args: String)', @_LapeTarget_SetEIOS);
    addGlobalFunc('procedure TTarget.SetPlugin(Plugin, Args: String); overload', @_LapeTarget_SetPlugin1);
    addGlobalFunc('procedure TTarget.SetPlugin(Plugin, Args: String; out Canvas: TExternalCanvas); overload', @_LapeTarget_SetPlugin2);

    addGlobalFunc('procedure TTarget.FreezeImage(Bounds: TBox = [-1,-1,-1,-1]);', @_LapeTarget_FreezeImage);
    addGlobalFunc('procedure TTarget.UnFreezeImage;', @_LapeTarget_UnFreezeImage);
    addGlobalFunc('function TTarget.IsImageFrozen: Boolean;', @_LapeTarget_IsImageFrozen);
    addGlobalFunc('function TTarget.GetImage(Bounds: TBox = [-1,-1,-1,-1]): TImage', @_LapeTarget_GetImage);

    addGlobalFunc('function TTarget.IsValid: Boolean', @_LapeTarget_IsValid);
    addGlobalFunc('function TTarget.IsFocused: Boolean', @_LapeTarget_IsFocused);
    addGlobalFunc('function TTarget.Focus: Boolean', @_LapeTarget_Focus);
    addGlobalFunc('function TTarget.ToString: String;', @_LapeTarget_ToString);

    addProperty('TTarget', 'Info', 'TTargetInfo', @_LapeTarget_Info_Read);
    addProperty('TTarget', 'Options', 'TTargetOptions', @_LapeTarget_Options_Read);
    addProperty('TTarget', 'CustomClientArea', 'TBox', @_LapeTarget_GetCustomClientArea, @_LapeTarget_SetCustomClientArea);
    addProperty('TTarget', 'Bounds', 'TBox', @_LapeTarget_Bounds);
    addProperty('TTarget', 'Width', 'Integer', @_LapeTarget_Width);
    addProperty('TTarget', 'Height', 'Integer', @_LapeTarget_Height);
    addProperty('TTarget', 'Size', 'TSize', @_LapeTarget_Size);

    // MOUSE
    addGlobalFunc('procedure TTarget.MouseTeleport(P: TPoint)', @_LapeTarget_MouseTeleport);
    addGlobalFunc('procedure TTarget.MouseClick(Button: EMouseButton)', @_LapeTarget_MouseClick);
    addGlobalFunc('procedure TTarget.MouseDown(Button: EMouseButton)', @_LapeTarget_MouseDown);
    addGlobalFunc('procedure TTarget.MouseUp(Button: EMouseButton)', @_LapeTarget_MouseUp);
    addGlobalFunc('procedure TTarget.MouseScroll(Scrolls: Integer)', @_LapeTarget_MouseScroll);
    addGlobalFunc('procedure TTarget.MouseMove(Dest: TPoint); overload', @_LapeTarget_MouseMove1);
    addGlobalFunc('procedure TTarget.MouseMove(Box: TBox; ForcedMove: Boolean = False); overload', @_LapeTarget_MouseMove2);
    addGlobalFunc('procedure TTarget.MouseMove(Quad: TQuad; ForcedMove: Boolean = False); overload', @_LapeTarget_MouseMove3);
    addGlobalFunc('function TTarget.MousePressed(Button: EMouseButton): Boolean', @_LapeTarget_MousePressed);

    addProperty('TTarget', 'MouseXY', 'TPoint', @_LapeTarget_MouseXY_Read, @_LapeTarget_MouseXY_Write);
    addProperty('TTarget', 'MouseX', 'Integer', @_LapeTarget_MouseX_Read, @_LapeTarget_MouseX_Write);
    addProperty('TTarget', 'MouseY', 'Integer', @_LapeTarget_MouseY_Read, @_LapeTarget_MouseY_Write);

    // KEY
    addGlobalFunc('procedure TTarget.KeySend(Text: String)', @_LapeTarget_KeySend);
    addGlobalFunc('procedure TTarget.KeyPress(Key: EKeyCode)', @_LapeTarget_KeyPress);
    addGlobalFunc('procedure TTarget.KeyDown(Key: EKeyCode)', @_LapeTarget_KeyDown);
    addGlobalFunc('procedure TTarget.KeyUp(Key: EKeyCode)', @_LapeTarget_KeyUp);
    addGlobalFunc('function TTarget.KeyPressed(Key: EKeyCode): Boolean', @_LapeTarget_KeyPressed);
    addGlobalFunc('function TTarget.KeyCodeFromChar(C: Char): EKeyCode', @_LapeTarget_KeyCodeFromChar);

    // the finders are TFinder's
    addGlobalFunc('function TTarget.GetPixelDifference(WaitTime: Integer; Bounds: TBox = [-1,-1,-1,-1]): TPointArray; overload;', @_LapeTarget_GetPixelDifference1);
    addGlobalFunc('function TTarget.GetPixelDifference(WaitTime: Integer; Tolerance: Single; Bounds: TBox = [-1,-1,-1,-1]): TPointArray; overload;', @_LapeTarget_GetPixelDifference2);

    {$IFDEF USE_WGCAPTURE}
    addProperty('TTarget', 'WGCEnabled', 'Boolean', @_LapeTarget_WGCEnabled_Read, @_LapeTarget_WGCEnabled_Write);
    addProperty('TTarget', 'WGCSupported', 'Boolean', @_LapeTarget_WGCSupported_Read);
    addProperty('TTarget', 'WGCLastError', 'String', @_LapeTarget_GetLastWGCError_Read);
    {$ENDIF}

    addCode([
      'function ToString(constref Target: TTarget): String; override;',
      'begin',
      '  Result := Target.ToString();',
      'end;'
    ]);

    // init global target variable
    addCode(
      'begin' +
      '  Target := new TTarget();' + IfThen(Script.TargetWindow.IsInteger, 'Target.SetWindow(' + Script.TargetWindow + ');', '') +
      'end;',
      '!TargetSetup'
    );

    DumpSection := '';
  end;
end;

end.

