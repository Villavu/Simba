{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_shapebox_shape;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Graphics,
  simba.base, simba.canvas, simba.json;

type
  TSimbaShape = class;
  TSimbaShapeClass = class of TSimbaShape;
  TSimbaShapeArray = array of TSimbaShape;

  TSimbaShape = class
  protected
    FName: String;
    FPoints: TPointArray;

    function DragHandle(Handle: Integer; From: TPointArray; P: TPoint): Integer; virtual;
    procedure PaintHandles(ACanvas: TSimbaCanvas; Handles: TPointArray; Selected: Boolean);
  public
    class function Kind: String; virtual; abstract;
    class function PlaceHint: String; virtual; abstract;

    constructor Create; virtual;
    function Clone: TSimbaShape;

    function ToStr: String; virtual; abstract;
    // Points is undefined when False
    function FromStr(const Str: String): Boolean; virtual; abstract;

    function PointText(Index: Integer): String; virtual;
    function CanDeletePoint: Boolean; virtual;
    procedure DeletePoint(Index: Integer);

    function Bounds: TBox; virtual;
    // a Circle's whole ring is handle 1
    function HandleAt(P: TPoint): Integer; virtual;
    // -1 when P is neither on nor in the shape
    function HitDistance(P: TPoint): Double; virtual; abstract;
    // Handle -1 moves the whole shape. Returns the handle's new index: a Box's corners reorder
    function Drag(Handle: Integer; From: TPointArray; Start, P: TPoint): Integer;
    // True when P completes it
    function AddPoint(P: TPoint): Boolean; virtual; abstract;
    function CanFinish: Boolean; virtual;

    // Points is not empty
    procedure Paint(ACanvas: TSimbaCanvas; Selected: Boolean); virtual; abstract;

    property Name: String read FName write FName;
    property Points: TPointArray read FPoints;
  end;

  TSimbaShape_Point = class(TSimbaShape)
  public
    class function Kind: String; override;
    class function PlaceHint: String; override;

    function ToStr: String; override;
    function FromStr(const Str: String): Boolean; override;
    function HitDistance(P: TPoint): Double; override;
    function AddPoint(P: TPoint): Boolean; override;
    procedure Paint(ACanvas: TSimbaCanvas; Selected: Boolean); override;
  end;

  // 4 corners clockwise from top left: DragHandle relies on it
  TSimbaShape_Box = class(TSimbaShape)
  protected
    function DragHandle(Handle: Integer; From: TPointArray; P: TPoint): Integer; override;
  public
    class function Kind: String; override;
    class function PlaceHint: String; override;

    function ToStr: String; override;
    function FromStr(const Str: String): Boolean; override;
    function HitDistance(P: TPoint): Double; override;
    function AddPoint(P: TPoint): Boolean; override;
    procedure Paint(ACanvas: TSimbaCanvas; Selected: Boolean); override;
  end;

  // center, then a point on the edge
  TSimbaShape_Circle = class(TSimbaShape)
  public
    class function Kind: String; override;
    class function PlaceHint: String; override;

    function Radius: Integer;
    function ToStr: String; override;
    function FromStr(const Str: String): Boolean; override;
    function PointText(Index: Integer): String; override;
    function Bounds: TBox; override;
    function HandleAt(P: TPoint): Integer; override;
    function HitDistance(P: TPoint): Double; override;
    function AddPoint(P: TPoint): Boolean; override;
    procedure Paint(ACanvas: TSimbaCanvas; Selected: Boolean); override;
  end;

  TSimbaShape_Lines = class(TSimbaShape)
  protected
    class function MinPoints: Integer; virtual; abstract;
  public
    function ToStr: String; override;
    function FromStr(const Str: String): Boolean; override;
    function CanDeletePoint: Boolean; override;
    function AddPoint(P: TPoint): Boolean; override;
    function CanFinish: Boolean; override;
  end;

  TSimbaShape_Poly = class(TSimbaShape_Lines)
  protected
    class function MinPoints: Integer; override;
  public
    class function Kind: String; override;
    class function PlaceHint: String; override;

    function HitDistance(P: TPoint): Double; override;
    function AddPoint(P: TPoint): Boolean; override;
    procedure Paint(ACanvas: TSimbaCanvas; Selected: Boolean); override;
  end;

  TSimbaShape_Path = class(TSimbaShape_Lines)
  protected
    class function MinPoints: Integer; override;
  public
    class function Kind: String; override;
    class function PlaceHint: String; override;

    function HitDistance(P: TPoint): Double; override;
    procedure Paint(ACanvas: TSimbaCanvas; Selected: Boolean); override;
  end;

function ShapesToJSON(const Shapes: TSimbaShapeArray): TSimbaJSONItem;
// skips items that are not shapes; raises when Json is not an array
function JSONToShapes(Json: TSimbaJSONItem): TSimbaShapeArray;

implementation

uses
  simba.geometry, simba.vartype_pointarray, simba.vartype_box, simba.vartype_string, simba.vartype_point;

const
  CLOSE_DISTANCE = 5; // pixels that still count as on a point or edge
  HANDLE_RADIUS  = 3;
  MARKER_RADIUS  = 6;
  MARKER_SIZE    = 16;
  LINE_WIDTH     = 1;

function BoxCorners(A, B: TPoint): TPointArray;
begin
  Result := TBox.Create(Min(A.X, B.X), Min(A.Y, B.Y), Max(A.X, B.X), Max(A.Y, B.Y)).Corners();
end;

function LinesDistance(P: TPoint; Points: TPointArray; Closed: Boolean): Double;
var
  I: Integer;
begin
  if (Length(Points) = 1) then
    Exit(P.DistanceTo(Points[0]));

  Result := TSimbaGeometry.DistToLine(P, Points[0], Points[1]);
  for I := 2 to High(Points) do
    Result := Min(Result, TSimbaGeometry.DistToLine(P, Points[I - 1], Points[I]));
  if Closed and (Length(Points) >= 3) then
    Result := Min(Result, TSimbaGeometry.DistToLine(P, Points[High(Points)], Points[0]));
end;

// Ints is undefined when False
function StrToInts(const Str: String; Count: Integer; out Ints: TIntegerArray): Boolean;
var
  Parts: TStringArray;
  I: Integer;
begin
  Result := False;

  Parts := Str.Split(',', False);
  if (Length(Parts) <> Count) then
    Exit;

  SetLength(Ints, Count);
  for I := 0 to Count - 1 do
    if not TryStrToInt(Trim(Parts[I]), Ints[I]) then
      Exit;

  Result := True;
end;

// on the outline or inside it, else -1
function AreaHitDistance(P: TPoint; Points: TPointArray): Double;
begin
  Result := LinesDistance(P, Points, True);
  if (Result > CLOSE_DISTANCE) and not TSimbaGeometry.PointInPolygon(P, Points) then
    Result := -1;
end;

procedure SetPen(ACanvas: TSimbaCanvas; Selected: Boolean; Color: TColor);
begin
  ACanvas.DrawThickness := LINE_WIDTH;
  if Selected then
    ACanvas.DrawColor := clRed
  else
    ACanvas.DrawColor := Color;
end;

procedure DrawLines(ACanvas: TSimbaCanvas; Points: TPointArray; Closed: Boolean);
var
  I: Integer;
begin
  if Closed then
    ACanvas.DrawPolygon(Points)
  else
    for I := 1 to High(Points) do
      ACanvas.DrawLine(Points[I - 1], Points[I]);
end;

procedure DrawMarker(ACanvas: TSimbaCanvas; P: TPoint);
const
  GAP = MARKER_RADIUS + 3;
begin
  ACanvas.DrawCircle(P, MARKER_RADIUS);
  ACanvas.DrawLine(TPoint.Create(P.X - MARKER_SIZE, P.Y), TPoint.Create(P.X - GAP, P.Y));
  ACanvas.DrawLine(TPoint.Create(P.X + GAP, P.Y), TPoint.Create(P.X + MARKER_SIZE, P.Y));
  ACanvas.DrawLine(TPoint.Create(P.X, P.Y - MARKER_SIZE), TPoint.Create(P.X, P.Y - GAP));
  ACanvas.DrawLine(TPoint.Create(P.X, P.Y + GAP), TPoint.Create(P.X, P.Y + MARKER_SIZE));
end;

procedure DrawPathLines(ACanvas: TSimbaCanvas; Points: TPointArray);
const
  ARROW_LENGTH = 12;
  ARROW_WIDTH  = 7;
  ARROW_MIN_LINE = 28; // shorter lines get no arrow
var
  I: Integer;
  Tip: TPoint;
  DirX, DirY, Len: Double;
begin
  for I := 0 to High(Points) - 1 do
  begin
    ACanvas.DrawLine(Points[I], Points[I + 1]);

    DirX := Points[I + 1].X - Points[I].X;
    DirY := Points[I + 1].Y - Points[I].Y;
    Len := Sqrt(Sqr(DirX) + Sqr(DirY));
    if (Len < ARROW_MIN_LINE) then
      Continue;

    DirX := DirX / Len;
    DirY := DirY / Len;
    Tip.X := Round((Points[I].X + Points[I + 1].X) / 2 + DirX * (ARROW_LENGTH / 2));
    Tip.Y := Round((Points[I].Y + Points[I + 1].Y) / 2 + DirY * (ARROW_LENGTH / 2));
    ACanvas.DrawLine(Tip, TPoint.Create(Round(Tip.X - DirX * ARROW_LENGTH - DirY * ARROW_WIDTH), Round(Tip.Y - DirY * ARROW_LENGTH + DirX * ARROW_WIDTH)));
    ACanvas.DrawLine(Tip, TPoint.Create(Round(Tip.X - DirX * ARROW_LENGTH + DirY * ARROW_WIDTH), Round(Tip.Y - DirY * ARROW_LENGTH - DirX * ARROW_WIDTH)));
  end;
end;

function TSimbaShape.DragHandle(Handle: Integer; From: TPointArray; P: TPoint): Integer;
begin
  FPoints[Handle] := P;
  Result := Handle;
end;

procedure TSimbaShape.PaintHandles(ACanvas: TSimbaCanvas; Handles: TPointArray; Selected: Boolean);
var
  P: TPoint;
begin
  if Selected then
    ACanvas.DrawColor := clYellow
  else
    ACanvas.DrawColor := clLime;

  ACanvas.DrawFilled := True;
  for P in Handles do
    ACanvas.DrawBox(TBox.Create(P, HANDLE_RADIUS, HANDLE_RADIUS));
  ACanvas.DrawFilled := False;
end;

constructor TSimbaShape.Create;
begin
  inherited Create();

  FName := Kind();
end;

function TSimbaShape.Clone: TSimbaShape;
begin
  Result := TSimbaShapeClass(ClassType).Create();
  Result.FName := FName;
  Result.FPoints := Copy(FPoints);
end;

function TSimbaShape.PointText(Index: Integer): String;
begin
  Result := Format('%d, %d', [FPoints[Index].X, FPoints[Index].Y]);
end;

function TSimbaShape.CanDeletePoint: Boolean;
begin
  Result := False;
end;

procedure TSimbaShape.DeletePoint(Index: Integer);
begin
  Delete(FPoints, Index, 1);
end;

function TSimbaShape.Bounds: TBox;
begin
  Result := FPoints.Bounds();
end;

function TSimbaShape.HandleAt(P: TPoint): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FPoints) do
    if (P.DistanceTo(FPoints[I]) <= CLOSE_DISTANCE) then
      Exit(I);
  Result := -1;
end;

function TSimbaShape.Drag(Handle: Integer; From: TPointArray; Start, P: TPoint): Integer;
begin
  if (Handle = -1) then
  begin
    FPoints := From.Offset(P.X - Start.X, P.Y - Start.Y);
    Result := -1;
  end else
    Result := DragHandle(Handle, From, P);
end;

function TSimbaShape.CanFinish: Boolean;
begin
  Result := False;
end;

class function TSimbaShape_Point.Kind: String;
begin
  Result := 'Point';
end;

class function TSimbaShape_Point.PlaceHint: String;
begin
  Result := 'Point: click to place it, Esc to cancel';
end;

function TSimbaShape_Point.ToStr: String;
begin
  Result := Format('%d,%d', [FPoints[0].X, FPoints[0].Y]);
end;

function TSimbaShape_Point.FromStr(const Str: String): Boolean;
var
  Ints: TIntegerArray;
begin
  Result := StrToInts(Str, 2, Ints);
  if Result then
    FPoints := [TPoint.Create(Ints[0], Ints[1])];
end;

function TSimbaShape_Point.HitDistance(P: TPoint): Double;
begin
  Result := P.DistanceTo(FPoints[0]);
  if (Result > MARKER_SIZE) then
    Result := -1;
end;

function TSimbaShape_Point.AddPoint(P: TPoint): Boolean;
begin
  FPoints := [P];
  Result := True;
end;

procedure TSimbaShape_Point.Paint(ACanvas: TSimbaCanvas; Selected: Boolean);
begin
  SetPen(ACanvas, Selected, $40D0FF);
  DrawMarker(ACanvas, FPoints[0]);
end;

function TSimbaShape_Box.DragHandle(Handle: Integer; From: TPointArray; P: TPoint): Integer;
var
  I: Integer;
begin
  FPoints := BoxCorners(From[(Handle + 2) mod 4], P); // the corner across stays put
  for I := 0 to High(FPoints) do
    if (FPoints[I] = P) then
      Exit(I);
  Result := Handle;
end;

class function TSimbaShape_Box.Kind: String;
begin
  Result := 'Box';
end;

class function TSimbaShape_Box.PlaceHint: String;
begin
  Result := 'Box: click one corner then the opposite one, Esc to cancel';
end;

function TSimbaShape_Box.ToStr: String;
var
  B: TBox;
begin
  B := Bounds();
  Result := Format('%d,%d,%d,%d', [B.X1, B.Y1, B.X2, B.Y2]);
end;

function TSimbaShape_Box.FromStr(const Str: String): Boolean;
var
  Ints: TIntegerArray;
begin
  Result := StrToInts(Str, 4, Ints);
  if Result then
    FPoints := BoxCorners(TPoint.Create(Ints[0], Ints[1]), TPoint.Create(Ints[2], Ints[3]));
end;

function TSimbaShape_Box.HitDistance(P: TPoint): Double;
begin
  Result := AreaHitDistance(P, FPoints);
end;

function TSimbaShape_Box.AddPoint(P: TPoint): Boolean;
begin
  FPoints := FPoints + [P];
  Result := Length(FPoints) = 2;
  if Result then
    FPoints := BoxCorners(FPoints[0], FPoints[1]);
end;

procedure TSimbaShape_Box.Paint(ACanvas: TSimbaCanvas; Selected: Boolean);
begin
  SetPen(ACanvas, Selected, $80E080);
  DrawLines(ACanvas, FPoints, Length(FPoints) >= 3); // 1 point while placing it
  PaintHandles(ACanvas, FPoints, Selected);
end;

class function TSimbaShape_Circle.Kind: String;
begin
  Result := 'Circle';
end;

class function TSimbaShape_Circle.PlaceHint: String;
begin
  Result := 'Circle: click the center then a point on the edge, Esc to cancel';
end;

function TSimbaShape_Circle.Radius: Integer;
begin
  if (Length(FPoints) >= 2) then
    Result := Round(FPoints[1].DistanceTo(FPoints[0]))
  else
    Result := 0;
end;

function TSimbaShape_Circle.ToStr: String;
begin
  Result := Format('%d,%d,%d', [FPoints[0].X, FPoints[0].Y, Radius()]);
end;

function TSimbaShape_Circle.FromStr(const Str: String): Boolean;
var
  Ints: TIntegerArray;
begin
  Result := StrToInts(Str, 3, Ints) and (Ints[2] >= 0);
  if Result then
    FPoints := [TPoint.Create(Ints[0], Ints[1]), TPoint.Create(Ints[0] + Ints[2], Ints[1])];
end;

function TSimbaShape_Circle.PointText(Index: Integer): String;
begin
  if (Index = 0) then
    Result := Format('%d, %d', [FPoints[0].X, FPoints[0].Y])
  else
    Result := Format('%d', [Radius()]);
end;

function TSimbaShape_Circle.Bounds: TBox;
begin
  Result := TBox.Create(FPoints[0], Radius(), Radius());
end;

function TSimbaShape_Circle.HandleAt(P: TPoint): Integer;
begin
  if (Abs(P.DistanceTo(FPoints[0]) - Radius()) <= CLOSE_DISTANCE) then
    Result := 1
  else
    Result := -1;
end;

function TSimbaShape_Circle.HitDistance(P: TPoint): Double;
var
  D: Double;
  R: Integer;
begin
  D := P.DistanceTo(FPoints[0]);
  R := Radius();
  Result := Abs(D - R);
  if (D > R + CLOSE_DISTANCE) then
    Result := -1;
end;

function TSimbaShape_Circle.AddPoint(P: TPoint): Boolean;
begin
  FPoints := FPoints + [P];
  Result := Length(FPoints) = 2;
end;

procedure TSimbaShape_Circle.Paint(ACanvas: TSimbaCanvas; Selected: Boolean);
begin
  SetPen(ACanvas, Selected, $FFB050);
  ACanvas.DrawCircle(FPoints[0], Radius());
  PaintHandles(ACanvas, [FPoints[0]], Selected);
end;

function TSimbaShape_Lines.ToStr: String;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(FPoints) do
  begin
    if (I > 0) then
      Result := Result + ', ';
    Result := Result + Format('[%d,%d]', [FPoints[I].X, FPoints[I].Y]);
  end;
end;

function TSimbaShape_Lines.FromStr(const Str: String): Boolean;
var
  Elements: TStringArray;
  Ints: TIntegerArray;
  I: Integer;
begin
  Elements := Str.BetweenAll('[', ']');
  if (Length(Elements) < MinPoints()) then
    Exit(False);

  SetLength(FPoints, Length(Elements));
  for I := 0 to High(Elements) do
  begin
    if not StrToInts(Elements[I], 2, Ints) then
      Exit(False);
    FPoints[I] := TPoint.Create(Ints[0], Ints[1]);
  end;
  Result := True;
end;

function TSimbaShape_Lines.CanDeletePoint: Boolean;
begin
  Result := Length(FPoints) > MinPoints();
end;

function TSimbaShape_Lines.AddPoint(P: TPoint): Boolean;
begin
  FPoints := FPoints + [P];
  Result := False;
end;

function TSimbaShape_Lines.CanFinish: Boolean;
begin
  Result := Length(FPoints) >= MinPoints();
end;

class function TSimbaShape_Poly.MinPoints: Integer;
begin
  Result := 3;
end;

class function TSimbaShape_Poly.Kind: String;
begin
  Result := 'Poly';
end;

class function TSimbaShape_Poly.PlaceHint: String;
begin
  Result := 'Polygon: click to add points, Enter or the first point to finish, Esc to cancel';
end;

function TSimbaShape_Poly.HitDistance(P: TPoint): Double;
begin
  Result := AreaHitDistance(P, FPoints);
end;

function TSimbaShape_Poly.AddPoint(P: TPoint): Boolean;
begin
  if CanFinish() and (P.DistanceTo(FPoints[0]) <= CLOSE_DISTANCE) then
    Result := True
  else
    Result := inherited AddPoint(P);
end;

procedure TSimbaShape_Poly.Paint(ACanvas: TSimbaCanvas; Selected: Boolean);
begin
  SetPen(ACanvas, Selected, $F070E0);
  DrawLines(ACanvas, FPoints, Length(FPoints) >= 3);
  PaintHandles(ACanvas, FPoints, Selected);
end;

class function TSimbaShape_Path.MinPoints: Integer;
begin
  Result := 2;
end;

class function TSimbaShape_Path.Kind: String;
begin
  Result := 'Path';
end;

class function TSimbaShape_Path.PlaceHint: String;
begin
  Result := 'Path: click to add points, Enter to finish, Esc to cancel';
end;

function TSimbaShape_Path.HitDistance(P: TPoint): Double;
begin
  Result := LinesDistance(P, FPoints, False);
  if (Result > CLOSE_DISTANCE) then
    Result := -1;
end;

procedure TSimbaShape_Path.Paint(ACanvas: TSimbaCanvas; Selected: Boolean);
begin
  SetPen(ACanvas, Selected, $C8C820);
  DrawPathLines(ACanvas, FPoints);
  PaintHandles(ACanvas, FPoints, Selected);
end;

function ShapesToJSON(const Shapes: TSimbaShapeArray): TSimbaJSONItem;
var
  Shape: TSimbaShape;
  Item: TSimbaJSONItem;
begin
  Result := NewJSONArray();
  for Shape in Shapes do
  begin
    Item := NewJSONObject();
    Item.AddString('shape', Shape.Kind());
    Item.AddString('name', Shape.Name);
    Item.AddString('value', Shape.ToStr());
    Result.Add('', Item);
  end;
end;

function JSONToShapes(Json: TSimbaJSONItem): TSimbaShapeArray;
var
  I: Integer;
  Item: TSimbaJSONItem;
  Shape: TSimbaShape;
  KindVal, NameVal, ValueVal: String;
begin
  if (Json = nil) or (Json.Typ <> EJSONItemType.ARR) then
    SimbaException('Not a shapes file');

  Result := [];
  try
    for I := 0 to Json.Count - 1 do
    begin
      Item := Json.ItemsByIndex[I];
      if (Item.Typ <> EJSONItemType.OBJ) then
        Continue;
      if not (Item.GetString('shape', KindVal) and Item.GetString('name', NameVal) and Item.GetString('value', ValueVal)) then
        Continue;

      case KindVal of
        'Point':  Shape := TSimbaShape_Point.Create();
        'Box':    Shape := TSimbaShape_Box.Create();
        'Circle': Shape := TSimbaShape_Circle.Create();
        'Poly':   Shape := TSimbaShape_Poly.Create();
        'Path':   Shape := TSimbaShape_Path.Create();
        else
          Continue;
      end;

      if (NameVal <> '') then
        Shape.Name := NameVal;
      if Shape.FromStr(ValueVal) then
        Result := Result + [Shape]
      else
        Shape.Free();
    end;
  except
    for Shape in Result do
      Shape.Free();
    raise;
  end;
end;

end.
