{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_shapebox;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics, ExtCtrls,
  simba.base, simba.canvas,
  simba.component_imagebox, simba.component_shapebox_shape;

type
  TSimbaShapeBox = class(TSimbaImageBox)
  protected
    FShapes: TSimbaShapeArray; // owned
    FSelectedIndex: Integer;
    FSelectedPoint: Integer;
    FPlacing: TSimbaShape; // owned, not in FShapes till finished

    FDragIndex: Integer;
    FDragHandle: Integer;
    FDragStart: TPoint;
    FDragFrom: TPointArray;
    FDragMoved: Boolean; // until the mouse moves, a press only selects

    FDrawAlpha: Byte;
    FFlashTimer: TTimer;
    FFlashStart: UInt64;

    FOnSelectionChange: TNotifyEvent;
    FOnShapesChange: TNotifyEvent;

    function CheckIndex(Index: Integer): Boolean;
    // takes Shape
    function AddShape(Shape: TSimbaShape): Integer;
    // takes Shapes, freeing the current ones
    procedure SetShapes(const Shapes: TSimbaShapeArray);
    procedure SelectionChanged;
    procedure ShapesChanged;
    procedure RepaintNow;
    procedure StopPlacing(Keep: Boolean);
    function ShapeAt(P: TPoint): Integer;

    function GetCount: Integer;
    function GetShape(Index: Integer): TSimbaShape;
    procedure SetDrawAlpha(Value: Byte);
    procedure DoFlashTimer(Sender: TObject);

    procedure ImgKeyDown(var Key: Word; Shift: TShiftState); override;
    procedure ImgMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure ImgMouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure ImgMouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure ImgMouseLeave; override;
    procedure ImgPaintArea(ACanvas: TSimbaCanvas; R: TRect); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure Place(AKind: TSimbaShapeClass);
    procedure EditKeyDown(var Key: UInt16; Shift: TShiftState);

    // Point is -1 for the whole shape
    procedure Select(Index, Point: Integer);
    procedure FlashSelectedPoint;
    procedure DeleteSelection;

    procedure Print(Index: Integer); overload;
    procedure Print; overload;

    procedure Save(const FileName: String);
    // False, changing nothing, when the file is not shapes: then don't save over it
    function Load(const FileName: String): Boolean;

    function Duplicate(Index: Integer): Integer;
    procedure Delete(Index: Integer);
    procedure Clear;
    procedure Rename(Index: Integer; NewName: String);

    function HasSelection: Boolean;
    procedure MakeSelectionVisible;

    property OnSelectionChange: TNotifyEvent read FOnSelectionChange write FOnSelectionChange;
    property OnShapesChange: TNotifyEvent read FOnShapesChange write FOnShapesChange;

    property DrawAlpha: Byte read FDrawAlpha write SetDrawAlpha;
    property Count: Integer read GetCount;
    // read only: changes go through the methods, which raise the events
    property Shapes[Index: Integer]: TSimbaShape read GetShape;
    property SelectedIndex: Integer read FSelectedIndex;
    property SelectedPoint: Integer read FSelectedPoint;
  end;

implementation

uses
  LCLType,
  simba.image, simba.vartype_box, simba.json;

const
  FLASH_TIME   = 500; // ms
  FLASH_RADIUS = 20;
  FLASH_END    = 6;

// I after the item at Deleted is removed, -1 if it was I
function IndexAfterDelete(I, Deleted: Integer): Integer;
begin
  if (Deleted = -1) or (I < Deleted) then
    Result := I
  else
  if (I = Deleted) then
    Result := -1
  else
    Result := I - 1;
end;

function TSimbaShapeBox.CheckIndex(Index: Integer): Boolean;
begin
  Result := (Index >= 0) and (Index < Length(FShapes));
end;

function TSimbaShapeBox.AddShape(Shape: TSimbaShape): Integer;
begin
  Result := Length(FShapes);
  SetLength(FShapes, Result + 1);
  FShapes[Result] := Shape;
  ShapesChanged();

  Select(Result, -1);
end;

procedure TSimbaShapeBox.SetShapes(const Shapes: TSimbaShapeArray);
var
  Deselect: Boolean;
  Shape: TSimbaShape;
begin
  StopPlacing(False);
  FDragIndex := -1;
  Deselect := (FSelectedIndex > -1);
  FSelectedIndex := -1;
  FSelectedPoint := -1;

  for Shape in FShapes do
    Shape.Free();
  FShapes := Shapes;
  ShapesChanged();
  if Deselect then
    SelectionChanged();
end;

procedure TSimbaShapeBox.SelectionChanged;
begin
  Invalidate();

  if Assigned(FOnSelectionChange) then
    FOnSelectionChange(Self);
end;

procedure TSimbaShapeBox.ShapesChanged;
begin
  Invalidate();

  if Assigned(FOnShapesChange) then
    FOnShapesChange(Self);
end;

procedure TSimbaShapeBox.RepaintNow;
begin
  Invalidate();
  Update();
end;

procedure TSimbaShapeBox.StopPlacing(Keep: Boolean);
var
  Shape: TSimbaShape;
begin
  if (FPlacing = nil) then
    Exit;

  Shape := FPlacing;
  FPlacing := nil;
  Status := '';

  if Keep then
    AddShape(Shape)
  else
  begin
    Shape.Free();
    Invalidate();
  end;
end;

function TSimbaShapeBox.ShapeAt(P: TPoint): Integer;
var
  I: Integer;
  Dist, BestDist: Double;
begin
  Result := -1;
  BestDist := 0;

  for I := High(FShapes) downto 0 do
  begin
    Dist := FShapes[I].HitDistance(P);
    if (Dist >= 0) and ((Result = -1) or (Dist < BestDist)) then
    begin
      BestDist := Dist;
      Result := I;
    end;
  end;
end;

function TSimbaShapeBox.GetCount: Integer;
begin
  Result := Length(FShapes);
end;

function TSimbaShapeBox.GetShape(Index: Integer): TSimbaShape;
begin
  if not CheckIndex(Index) then
    SimbaException('TSimbaShapeBox: Index %d is out of range (Count = %d)', [Index, Length(FShapes)]);

  Result := FShapes[Index];
end;

procedure TSimbaShapeBox.SetDrawAlpha(Value: Byte);
begin
  if (FDrawAlpha = Value) then
    Exit;

  FDrawAlpha := Value;
  Invalidate();
end;

procedure TSimbaShapeBox.DoFlashTimer(Sender: TObject);
begin
  if (GetTickCount64() - FFlashStart >= FLASH_TIME) then
    FFlashTimer.Enabled := False;
  Invalidate();
end;

procedure TSimbaShapeBox.ImgKeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited ImgKeyDown(Key, Shift);

  EditKeyDown(Key, Shift);
  if (Key = 0) then
    Exit;

  if (FPlacing <> nil) then
  begin
    if (Key = VK_ESCAPE) then
      StopPlacing(False)
    else
    if (Key = VK_RETURN) and FPlacing.CanFinish() then
      StopPlacing(True);

    Key := 0;
  end;
end;

procedure TSimbaShapeBox.ImgMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  P: TPoint;
  Index: Integer;
begin
  inherited ImgMouseDown(Button, Shift, X, Y);

  if (Button <> mbLeft) then
    Exit;
  P := TPoint.Create(X, Y);

  if (FPlacing <> nil) then
  begin
    if FPlacing.AddPoint(P) then
      StopPlacing(True)
    else
      Invalidate();
    Exit;
  end;

  Index := ShapeAt(P);
  if (Index > -1) then
  begin
    FDragIndex := Index;
    FDragHandle := FShapes[Index].HandleAt(P);
    FDragStart := P;
    FDragFrom := Copy(FShapes[Index].Points);
    FDragMoved := False;
    Select(Index, FDragHandle);
  end;
end;

procedure TSimbaShapeBox.ImgMouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited ImgMouseUp(Button, Shift, X, Y);

  if (Button = mbLeft) then
    FDragIndex := -1;
end;

procedure TSimbaShapeBox.ImgMouseMove(Shift: TShiftState; X, Y: Integer);
var
  P: TPoint;
begin
  inherited ImgMouseMove(Shift, X, Y);

  P := TPoint.Create(X, Y);
  if (FDragIndex > -1) and not (ssLeft in Shift) then
    FDragIndex := -1;

  if (FDragIndex > -1) then
  begin
    if not FDragMoved then
    begin
      if (P = FDragStart) then
        Exit;
      FDragMoved := True;
    end;
    Select(FDragIndex, FShapes[FDragIndex].Drag(FDragHandle, FDragFrom, FDragStart, P));
    ShapesChanged();
    RepaintNow();
  end else
  if (FPlacing <> nil) then
  begin
    Cursor := crDefault;
    RepaintNow();
  end else
  if (ShapeAt(P) > -1) then
    Cursor := crHandPoint
  else
    Cursor := crDefault;
end;

procedure TSimbaShapeBox.ImgMouseLeave;
begin
  inherited ImgMouseLeave();

  if (FPlacing <> nil) then
    Invalidate();
end;

procedure TSimbaShapeBox.ImgPaintArea(ACanvas: TSimbaCanvas; R: TRect);
var
  SavedState: TSimbaCanvasState;
  I: Integer;
  Preview: TSimbaShape;
  T: Double;
begin
  inherited ImgPaintArea(ACanvas, R);

  SavedState := ACanvas.State;
  ACanvas.DrawAntialiasing := True;
  ACanvas.DrawAlpha := FDrawAlpha;
  ACanvas.DrawFilled := False;

  for I := 0 to High(FShapes) do
    if (I <> FSelectedIndex) then
      FShapes[I].Paint(ACanvas, False);
  if (FSelectedIndex > -1) then
    FShapes[FSelectedIndex].Paint(ACanvas, True);

  if FFlashTimer.Enabled and (FSelectedPoint > -1) then
  begin
    T := Min(1, (GetTickCount64() - FFlashStart) / FLASH_TIME);
    ACanvas.DrawColor := clYellow;
    ACanvas.DrawThickness := 2;
    ACanvas.DrawAlpha := Round(FDrawAlpha * (1 - T));
    ACanvas.DrawCircle(FShapes[FSelectedIndex].Points[FSelectedPoint], Round(FLASH_RADIUS - (FLASH_RADIUS - FLASH_END) * T));
    ACanvas.DrawAlpha := FDrawAlpha;
  end;

  // preview: as a click at the mouse would leave it
  if (FPlacing <> nil) then
  begin
    Preview := FPlacing.Clone();
    try
      if MouseInClient then
        Preview.AddPoint(MouseXY);
      if (Length(Preview.Points) > 0) then
        Preview.Paint(ACanvas, True);
    finally
      Preview.Free();
    end;
  end;

  ACanvas.State := SavedState;
end;

constructor TSimbaShapeBox.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  Background := TSimbaImage.Create(1500, 1500);
  FSelectedIndex := -1;
  FSelectedPoint := -1;
  FDragIndex := -1;
  FDrawAlpha := ALPHA_OPAQUE;

  FFlashTimer := TTimer.Create(Self);
  FFlashTimer.Enabled := False;
  FFlashTimer.Interval := 50;
  FFlashTimer.OnTimer := @DoFlashTimer;
end;

destructor TSimbaShapeBox.Destroy;
var
  Shape: TSimbaShape;
begin
  for Shape in FShapes do
    Shape.Free();
  FPlacing.Free();

  inherited Destroy();
end;

procedure TSimbaShapeBox.Place(AKind: TSimbaShapeClass);
var
  SameKind: Boolean;
begin
  if (FPlacing <> nil) then
  begin
    SameKind := (FPlacing.ClassType = AKind);
    StopPlacing(FPlacing.CanFinish());
    if SameKind then
      Exit;
  end;

  Select(-1, -1);
  FPlacing := AKind.Create();
  Status := FPlacing.PlaceHint();
  Invalidate();
end;

procedure TSimbaShapeBox.EditKeyDown(var Key: UInt16; Shift: TShiftState);
begin
  if (Key = VK_DELETE) and (Shift = []) then
  begin
    DeleteSelection();
    Key := 0;
  end;
end;

procedure TSimbaShapeBox.Select(Index, Point: Integer);
begin
  if not CheckIndex(Index) then
    Index := -1;
  if (Index = -1) or (Point < 0) or (Point >= Length(FShapes[Index].Points)) then
    Point := -1;
  if (Index = FSelectedIndex) and (Point = FSelectedPoint) then
    Exit;

  FFlashTimer.Enabled := False;
  FSelectedIndex := Index;
  FSelectedPoint := Point;
  SelectionChanged();
end;

procedure TSimbaShapeBox.FlashSelectedPoint;
begin
  if (FSelectedPoint = -1) then
    Exit;

  FFlashStart := GetTickCount64();
  FFlashTimer.Enabled := True;
  Invalidate();
end;

procedure TSimbaShapeBox.DeleteSelection;
begin
  if (FPlacing <> nil) then
  begin
    if (Length(FPlacing.Points) > 0) then
    begin
      FPlacing.DeletePoint(High(FPlacing.Points));
      Invalidate();
    end;
  end
  else if (FSelectedPoint > -1) and FShapes[FSelectedIndex].CanDeletePoint() then
  begin
    FDragIndex := -1; // a drag still going holds the points as they were
    FShapes[FSelectedIndex].DeletePoint(FSelectedPoint);
    FSelectedPoint := -1;
    ShapesChanged();
    SelectionChanged();
  end else
    Delete(FSelectedIndex);
end;

procedure TSimbaShapeBox.Print(Index: Integer);
begin
  if not CheckIndex(Index) then
    Exit;

  DebugLn(FShapes[Index].Name + ' := [' + FShapes[Index].ToStr() + '];');
  DebugLn(DEBUG_FOCUS);
end;

procedure TSimbaShapeBox.Print;
var
  Shape: TSimbaShape;
begin
  for Shape in FShapes do
    DebugLn(Shape.Name + ' := [' + Shape.ToStr() + '];');
  DebugLn(DEBUG_FOCUS);
end;

procedure TSimbaShapeBox.Save(const FileName: String);
var
  Json: TSimbaJSONItem;
begin
  Json := ShapesToJSON(FShapes);
  try
    try
      SaveJSON(Json, FileName);
    except
      on E: Exception do
        DebugLn('TSimbaShapeBox.Save: %s', [E.Message]);
    end;
  finally
    Json.Free();
  end;
end;

function TSimbaShapeBox.Load(const FileName: String): Boolean;
var
  Json: TSimbaJSONItem;
  FromFile: TSimbaShapeArray;
begin
  Result := False;

  FromFile := [];
  if FileExists(FileName) then
  begin
    Json := nil;
    try
      try
        Json := LoadJSON(FileName);
        FromFile := JSONToShapes(Json);
      finally
        Json.Free();
      end;
    except
      on E: Exception do
      begin
        DebugLn('TSimbaShapeBox.Load: %s', [E.Message]);
        Exit;
      end;
    end;
  end;

  Result := True;
  SetShapes(FromFile);
end;

function TSimbaShapeBox.Duplicate(Index: Integer): Integer;
begin
  if CheckIndex(Index) then
    Result := AddShape(FShapes[Index].Clone())
  else
    Result := -1;
end;

procedure TSimbaShapeBox.Delete(Index: Integer);
var
  Deselect: Boolean;
begin
  if not CheckIndex(Index) then
    Exit;

  FDragIndex := IndexAfterDelete(FDragIndex, Index);
  Deselect := (Index = FSelectedIndex);
  FSelectedIndex := IndexAfterDelete(FSelectedIndex, Index);
  if Deselect then
    FSelectedPoint := -1;

  FShapes[Index].Free();
  System.Delete(FShapes, Index, 1);
  ShapesChanged();
  if Deselect then
    SelectionChanged();
end;

procedure TSimbaShapeBox.Clear;
begin
  SetShapes([]);
end;

procedure TSimbaShapeBox.Rename(Index: Integer; NewName: String);
begin
  if not CheckIndex(Index) then
    Exit;

  if (NewName = '') then
    NewName := FShapes[Index].Kind();
  if (NewName = FShapes[Index].Name) then
    Exit;

  FShapes[Index].Name := NewName;
  ShapesChanged();
end;

function TSimbaShapeBox.HasSelection: Boolean;
begin
  Result := (FSelectedIndex > -1);
end;

procedure TSimbaShapeBox.MakeSelectionVisible;
var
  P: TPoint;
begin
  if HasSelection() then
  begin
    if (FSelectedPoint > -1) then
      P := FShapes[FSelectedIndex].Points[FSelectedPoint]
    else
      P := FShapes[FSelectedIndex].Bounds().Center;

    if not IsPointVisible(P) then
      MoveTo(P);
  end;
end;

end.
