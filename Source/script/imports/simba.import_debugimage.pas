unit simba.import_debugimage;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.script;

procedure ImportDebugImage(Script: TSimbaScript);

implementation

uses
  lptypes,
  simba.image,
  simba.script_classwrapper,
  simba.script_communication;

type
  TImageWrapper = specialize TClassWrapper<TSimbaImage>;
  PImageWrapper = ^TImageWrapper;

(*
Debug Image
===========

The debug image is a window in Simba that a script can show images on. It stays open after the script ends.

`Show` and `ShowOnTarget` are the quickest way to see what a script has found. To show an image use `TImage.Show`.

@note Double click the image to print the position and color of a pixel.
*)

(*
Show
----
procedure Show(TPA: TPointArray);
procedure Show(ATPA: T2DPointArray);
procedure Show(Box: TBox; Filled: Boolean = False);
procedure Show(Boxes: TBoxArray; Filled: Boolean = False);
procedure Show(Quad: TQuad; Filled: Boolean = False);
procedure Show(Quads: TQuadArray; Filled: Boolean = False);
procedure Show(Matrix: TIntegerMatrix);
procedure Show(Matrix: TSingleMatrix; ColorMapType: Integer = 0; EnsureVisible: Boolean = True);

Draws something on a black image and shows it. In an array of boxes, quads or point arrays, each one gets its own color.

The values of a `TIntegerMatrix` are used as colors. A `TSingleMatrix` is shown with `DebugMatrixShow`.

@param `Filled` Fill the shapes, instead of only drawing the edges.

```
Show(TPointArray([[10, 10], [20, 20], [30, 10]]));
Show(TBox([50, 50, 150, 100]), True);
```
*)

(*
ShowOnTarget
------------
procedure ShowOnTarget(TPA: TPointArray);
procedure ShowOnTarget(ATPA: T2DPointArray);
procedure ShowOnTarget(Box: TBox; Filled: Boolean = False);
procedure ShowOnTarget(Boxes: TBoxArray; Filled: Boolean = False);
procedure ShowOnTarget(Quad: TQuad; Filled: Boolean = False);
procedure ShowOnTarget(Quads: TQuadArray; Filled: Boolean = False);

Like `Show`, but draws on an image of the target.

@param `Filled` Fill the shapes, instead of only drawing the edges.

```
ShowOnTarget(Target.FindColor($0000FF, 10));
```
*)

function Communication(const Params: PParamArray): TSimbaScriptCommunication;
begin
  Result := TSimbaScript(Params^[0]).SimbaCommunication;
  if (Result = nil) then
    SimbaException('DebugImage requires Simba communication');
end;

(*
DebugImageUpdate
----------------
procedure DebugImageUpdate(Image: TImage);

Changes the image, without opening or resizing the window. Use it to show an image that keeps changing.

```
var
  Img: TImage;
  I: Integer;
begin
  Img := new TImage(500, 500);
  DebugImageShow(Img);

  for I := 1 to 100 do
  begin
    Img.Clear();
    Img.Canvas.DrawCircle([I * 4, 250], 50);
    DebugImageUpdate(Img);
    Sleep(20);
  end;
end.
```
*)
procedure _LapeDebugImage_Update(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugImage_Update(PImageWrapper(Params^[1])^.Instance, False, False);
end;

(*
DebugImageShow
--------------
procedure DebugImageShow(Image: TImage; EnsureVisible: Boolean = True);

Shows an image, and makes the window bigger if the image does not fit. This is what `TImage.Show` calls.

@param `EnsureVisible` Open the window if it is closed, and bring it to the front.
*)
procedure _LapeDebugImage_Show(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugImage_Update(PImageWrapper(Params^[1])^.Instance, True, PBoolean(Params^[2])^);
end;

(*
DebugImageDisplay
-----------------
procedure DebugImageDisplay(Width, Height: Integer);
procedure DebugImageDisplay(X, Y, Width, Height: Integer);

Opens the window without changing the image, and makes it big enough for an image of this size.

@param `X, Y` Where to move the window to on the screen.
*)
procedure _LapeDebugImage_Display1(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugImage_Display(PInteger(Params^[1])^, PInteger(Params^[2])^);
end;

procedure _LapeDebugImage_Display2(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugImage_Display(PInteger(Params^[1])^, PInteger(Params^[2])^, PInteger(Params^[3])^, PInteger(Params^[4])^);
end;

(*
DebugImageSetMaxSize
--------------------
procedure DebugImageSetMaxSize(MaxWidth, MaxHeight: Integer);

The biggest the window gets when an image is shown, `1500` by `1000` by default. Bigger images can be scrolled.
*)
procedure _LapeDebugImage_SetMaxSize(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugImage_SetMaxSize(PInteger(Params^[1])^, PInteger(Params^[2])^);
end;

(*
DebugImageClose
---------------
procedure DebugImageClose;

Closes the window.
*)
procedure _LapeDebugImage_Close(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugImage_Close();
end;

(*
DebugMatrixUpdate
-----------------
procedure DebugMatrixUpdate(Matrix: TSingleMatrix; ColorMapType: Integer = 0);

Changes the matrix, without opening or resizing the window.

@param `ColorMapType` The colors to use, see `DebugMatrixShow`.
*)
procedure _LapeDebugMatrix_Update(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugMatrix_Update(TSingleMatrix(Params^[1]^), PInteger(Params^[2])^, False, False);
end;

(*
DebugMatrixShow
---------------
procedure DebugMatrixShow(Matrix: TSingleMatrix; ColorMapType: Integer = 0; EnsureVisible: Boolean = True);

Shows a matrix as colors, from its lowest value to its highest. It has its own window, which also shows the value under the mouse.

@param `ColorMapType` The colors to use, the same as in `TImage.FromMatrix`.
@param `EnsureVisible` Open the window if it is closed, and bring it to the front.

@see Image
*)
procedure _LapeDebugMatrix_Show(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  Communication(Params).DebugMatrix_Update(TSingleMatrix(Params^[1]^), PInteger(Params^[2])^, True, PBoolean(Params^[3])^);
end;

procedure ImportDebugImage(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    DumpSection := 'Debug Image';

    addGlobalFunc('procedure DebugImageUpdate(Image: TImage)', @_LapeDebugImage_Update, [Script]);
    addGlobalFunc('procedure DebugImageShow(Image: TImage; EnsureVisible: Boolean = True)', @_LapeDebugImage_Show, [Script]);
    addGlobalFunc('procedure DebugImageDisplay(Width, Height: Integer); overload', @_LapeDebugImage_Display1, [Script]);
    addGlobalFunc('procedure DebugImageDisplay(X, Y, Width, Height: Integer); overload', @_LapeDebugImage_Display2, [Script]);
    addGlobalFunc('procedure DebugImageSetMaxSize(MaxWidth, MaxHeight: Integer);', @_LapeDebugImage_SetMaxSize, [Script]);
    addGlobalFunc('procedure DebugImageClose', @_LapeDebugImage_Close, [Script]);

    addGlobalFunc('procedure DebugMatrixUpdate(Matrix: TSingleMatrix; ColorMapType: Integer = 0)', @_LapeDebugMatrix_Update, [Script]);
    addGlobalFunc('procedure DebugMatrixShow(Matrix: TSingleMatrix; ColorMapType: Integer = 0; EnsureVisible: Boolean = True)', @_LapeDebugMatrix_Show, [Script]);

    DumpSection := 'Image';

    addGlobalFunc(
      'procedure TImage.Show(EnsureVisible: Boolean = True);', [
      'begin',
      '  DebugImageShow(Self, EnsureVisible);',
      'end;'
    ]);

    DumpSection := 'Debug Image';

    addGlobalFunc(
      'procedure Show(Matrix: TIntegerMatrix); overload;', [
      'var img: TImage;',
      'begin',
      '  img := new TImage();',
      '  img.FromMatrix(Matrix);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(Matrix: TSingleMatrix; ColorMapType: Integer = 0; EnsureVisible: Boolean = True); overload;', [
      'begin',
      '  DebugMatrixShow(Matrix, ColorMapType, EnsureVisible);',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(Boxes: TBoxArray; Filled: Boolean = False); overload;', [
      'var img: TImage;',
      'begin',
      '  with Boxes.Merge() do',
      '    img := new TImage(X1+Width, Y1+Height);',
      '  img.Canvas.DrawFilled := Filled;',
      '  img.Canvas.DrawBoxArray(Boxes);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(Box: TBox; Filled: Boolean = False); overload;', [
      'begin',
      '  Show(TBoxArray([Box]), Filled);',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(TPA: TPointArray); overload;', [
      'var img: TImage;',
      'begin',
      '  with TPA.Bounds() do',
      '    img := new TImage(X1+Width, Y1+Height);',
      '  img.Canvas.DrawTPA(TPA);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(ATPA: T2DPointArray); overload;', [
      'var img: TImage;',
      'begin',
      '  with ATPA.Bounds() do',
      '    img := new TImage(X1+Width, Y1+Height);',
      '  img.Canvas.DrawATPA(ATPA);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(Quads: TQuadArray; Filled: Boolean = False); overload;', [
      'var img: TImage;',
      'begin',
      '  with Quads.Merge().Bounds do',
      '    img := new TImage(X1+Width, Y1+Height);',
      '  img.Canvas.DrawFilled := Filled;',
      '  img.Canvas.DrawQuadArray(Quads);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure Show(Quad: TQuad; Filled: Boolean = False); overload;', [
      'begin',
      '  Show(TQuadArray([Quad]), Filled);',
      'end;'
    ]);

    addGlobalFunc(
      'procedure ShowOnTarget(Boxes: TBoxArray; Filled: Boolean = False); overload;', [
      'var img: TImage;',
      'begin',
      '  img := Target.GetImage();',
      '  img.Canvas.DrawFilled := Filled;',
      '  img.Canvas.DrawBoxArray(Boxes);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure ShowOnTarget(Box: TBox; Filled: Boolean = False); overload;', [
      'begin',
      '  ShowOnTarget(TBoxArray([Box]), Filled);',
      'end;'
    ]);

    addGlobalFunc(
      'procedure ShowOnTarget(TPA: TPointArray); overload;', [
      'var img: TImage;',
      'begin',
      '  img := Target.GetImage();',
      '  img.Canvas.DrawTPA(TPA);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure ShowOnTarget(ATPA: T2DPointArray); overload;', [
      'var img: TImage;',
      'begin',
      '  img := Target.GetImage();',
      '  img.Canvas.DrawATPA(ATPA);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure ShowOnTarget(Quads: TQuadArray; Filled: Boolean = False); overload;', [
      'var img: TImage;',
      'begin',
      '  img := Target.GetImage();',
      '  img.Canvas.DrawFilled := Filled;',
      '  img.Canvas.DrawQuadArray(Quads);',
      '  img.Show();',
      'end;'
    ]);

    addGlobalFunc(
      'procedure ShowOnTarget(Quad: TQuad; Filled: Boolean = False); overload;', [
      'begin',
      '  ShowOnTarget(TQuadArray([Quad]), Filled);',
      'end;'
    ]);

    DumpSection := '';
  end;
end;

end.
