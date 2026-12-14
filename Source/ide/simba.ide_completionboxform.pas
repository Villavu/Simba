{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Rewritten from Lazarus TSynCompletionForm (syncompletion.pas).
}
unit simba.ide_completionboxform;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, ATScrollBar,
  simba.base, simba.component_scrollbar;

type
  TSimbaCompletionBoxForm = class;

  // R is the row's, or the hint's when InHint (the whole row, wider than the box)
  TSimbaCompletionBoxPaintRowEvent = procedure(Canvas: TCanvas; Index: Integer; R: TRect; InHint: Boolean) of object;
  // the width the row needs drawn in full, for the hint
  TSimbaCompletionBoxRowWidthEvent = function(Canvas: TCanvas; Index: Integer): Integer of object;

  TSimbaCompletionBoxHint = class(THintWindow)
  protected
    FBox: TSimbaCompletionBoxForm;
    FIndex: Integer;

    procedure CreateWnd; override;
    function UseBGThemes: Boolean; override;
    function UseFGThemes: Boolean; override;
    procedure Paint; override;
    // clicks go to the box under it (Lazarus issue 21952)
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
  public
    constructor Create(ABox: TSimbaCompletionBoxForm); reintroduce;

    // shows row AIndex in full at R (screen)
    procedure ShowRow(AIndex: Integer; R: TRect);
  end;

  TSimbaCompletionBoxGrip = class(TCustomControl)
  protected
    FBox: TSimbaCompletionBoxForm;
    FDragging: Boolean;
    FDownPos: TPoint;  // on the screen
    FDownSize: TPoint;

    procedure Paint; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
  public
    constructor Create(ABox: TSimbaCompletionBoxForm); reintroduce;
  end;

  TSimbaCompletionBoxForm = class(TForm)
  protected
    FScrollBar: TSimbaScrollBar;
    FScrollTheme: TATScrollbarTheme; // the shared theme in the box's colours
    FGrip: TSimbaCompletionBoxGrip;
    FHint: TSimbaCompletionBoxHint;
    FBorder: Integer;
    FRowHeight: Integer;
    FRows: Integer;                  // shown at once
    FCount: Integer;
    FIndex: Integer;                 // selected, -1 if none
    FSelectedColor: TColor;
    FWheelDelta: Integer;

    FOnPaintRow: TSimbaCompletionBoxPaintRowEvent;
    FOnRowWidth: TSimbaCompletionBoxRowWidthEvent;
    FOnPick: TNotifyEvent;
    FOnCancel: TNotifyEvent;

    function TopRow: Integer;
    // the right of the rows: the scroll bar's left, else the border's
    function RowsRight: Integer;
    // the row at a client point, -1 if none
    function RowAt(X, Y: Integer): Integer;
    procedure ShowRowHint(Row: Integer);
    procedure Layout;
    procedure UpdateScrollBar;
    procedure Pick;

    procedure SetCount(Value: Integer);
    procedure SetIndex(Value: Integer);
    procedure SetRows(Value: Integer);

    procedure DoScrollBarChange(Sender: TObject);
    procedure DoScrollBarSizeChange(Sender: TObject);
    procedure DoAppDeactivate(Sender: TObject);

    procedure CreateWnd; override;
    procedure FontChanged(Sender: TObject); override;
    procedure Resize; override;
    procedure Paint; override;
    procedure DoShow; override;
    procedure DoHide; override;
    procedure Deactivate; override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
  public
    constructor Create; reintroduce;
    destructor Destroy; override;

    // Shows at X below the line from LineTop to LineBottom (screen), else above it if there is no
    // room below.
    procedure Execute(X, LineTop, LineBottom: Integer);
    // Moves the selection (arrows, page up and down, home, end), or picks (Enter) or cancels
    // (Escape). Key is 0 if used.
    procedure HandleKey(var Key: Word; Shift: TShiftState);

    property Count: Integer read FCount write SetCount;
    property Index: Integer read FIndex write SetIndex;
    property Rows: Integer read FRows write SetRows;
    property SelectedColor: TColor read FSelectedColor write FSelectedColor;

    property OnPaintRow: TSimbaCompletionBoxPaintRowEvent read FOnPaintRow write FOnPaintRow;
    property OnRowWidth: TSimbaCompletionBoxRowWidthEvent read FOnRowWidth write FOnRowWidth;
    // Enter, or double clicking the selected row
    property OnPick: TNotifyEvent read FOnPick write FOnPick;
    // Escape; hides if not assigned
    property OnCancel: TNotifyEvent read FOnCancel write FOnCancel;
  end;

implementation

uses
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  LCLType, ATCanvasPrimitives,
  simba.component_theme;

const
  MIN_ROWS = 3;
  WHEEL_CLICK = 120;

procedure SetLayoutCenter(Canvas: TCanvas);
var
  Style: TTextStyle;
begin
  Style := Canvas.TextStyle;
  Style.Layout := tlCenter;
  Canvas.TextStyle := Style;
end;

// Windows gives popups a drop shadow; not these
procedure RemoveDropShadow(Handle: THandle);
{$IFDEF WINDOWS}
const
  CS_DROPSHADOW = $20000;
begin
  Windows.SetClassLong(Handle, GCL_STYLE, Windows.GetClassLong(Handle, GCL_STYLE) and not CS_DROPSHADOW);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TSimbaCompletionBoxHint.CreateWnd;
begin
  inherited CreateWnd();

  RemoveDropShadow(Handle);
end;

function TSimbaCompletionBoxHint.UseBGThemes: Boolean;
begin
  Result := False;
end;

function TSimbaCompletionBoxHint.UseFGThemes: Boolean;
begin
  Result := False;
end;

procedure TSimbaCompletionBoxHint.Paint;
begin
  if (FIndex = FBox.FIndex) then
    Canvas.Brush.Color := FBox.FSelectedColor
  else
    Canvas.Brush.Color := FBox.Color;
  Canvas.FillRect(ClientRect);

  SetLayoutCenter(Canvas);
  if Assigned(FBox.FOnPaintRow) then
    FBox.FOnPaintRow(Canvas, FIndex, ClientRect, True);
end;

procedure TSimbaCompletionBoxHint.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  P: TPoint;
begin
  P := FBox.ScreenToClient(ClientToScreen(TPoint.Create(X, Y)));
  FBox.MouseDown(Button, Shift, P.X, P.Y);
end;

constructor TSimbaCompletionBoxHint.Create(ABox: TSimbaCompletionBoxForm);
begin
  inherited Create(ABox);

  FBox := ABox;
  AutoHide := False;
  Visible := False;
  FormStyle := fsSystemStayOnTop;
end;

procedure TSimbaCompletionBoxHint.ShowRow(AIndex: Integer; R: TRect);
begin
  if Visible and (AIndex = FIndex) and (R = BoundsRect) then
  begin
    Invalidate(); // the selection may have changed
    Exit;
  end;

  FIndex := AIndex;
  Color := FBox.Color;
  // hidden first: a visible window keeps its old pixels when moved
  Hide();
  HintRect := R;
  ActivateSub();
end;

// Two short diagonals in the corner, a pixel (scaled) from its edges. Each device row moves one
// pixel, so the lines are exactly 45 degrees at any scale, W pixels thick.
procedure TSimbaCompletionBoxGrip.Paint;
var
  W, D, X, Y: Integer;
  R: TRect;
begin
  R := ClientRect;
  W := Max(1, Scale96ToScreen(1));

  Canvas.Brush.Color := FBox.Color;
  Canvas.FillRect(R);
  Canvas.Brush.Color := ColorBlendHalf(FBox.Color, SimbaComponentTheme.ColorFontHint);

  for D := 0 to 7 * W - 1 do
  begin
    X := R.Right - 8 * W + D;
    Y := R.Bottom - W - 1 - D;
    Canvas.FillRect(X, Y, X + W, Y + 1);
  end;

  for D := 0 to 4 * W - 1 do
  begin
    X := R.Right - 5 * W + D;
    Y := R.Bottom - W - 1 - D;
    Canvas.FillRect(X, Y, X + W, Y + 1);
  end;
end;

procedure TSimbaCompletionBoxGrip.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);
  if (Button <> mbLeft) then
    Exit;

  FDragging := True;
  FDownPos := Mouse.CursorPos;
  FDownSize := TPoint.Create(FBox.Width, FBox.Height);
  FBox.FHint.Hide();
  MouseCapture := True;
end;

procedure TSimbaCompletionBoxGrip.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  P: TPoint;
begin
  inherited MouseMove(Shift, X, Y);
  if not FDragging then
    Exit;

  P := Mouse.CursorPos;
  FBox.Width := Max(FDownSize.X + P.X - FDownPos.X, Scale96ToScreen(100));
  FBox.SetRows((FDownSize.Y + P.Y - FDownPos.Y - 2 * FBox.FBorder) div FBox.FRowHeight);
end;

procedure TSimbaCompletionBoxGrip.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseUp(Button, Shift, X, Y);
  if not FDragging then
    Exit;

  FDragging := False;
  MouseCapture := False;
  FBox.ShowRowHint(FBox.FIndex);
end;

constructor TSimbaCompletionBoxGrip.Create(ABox: TSimbaCompletionBoxForm);
begin
  inherited Create(ABox);

  FBox := ABox;
  Cursor := crSizeNWSE;
end;

function TSimbaCompletionBoxForm.TopRow: Integer;
begin
  Result := FScrollBar.Position;
end;

function TSimbaCompletionBoxForm.RowsRight: Integer;
begin
  if FScrollBar.Visible then
    Result := FScrollBar.Left
  else
    Result := ClientWidth - FBorder;
end;

function TSimbaCompletionBoxForm.RowAt(X, Y: Integer): Integer;
begin
  Result := -1;
  if (X < FBorder) or (X >= RowsRight()) or (Y < FBorder) or (Y >= FBorder + FRows * FRowHeight) then
    Exit;

  Result := TopRow() + (Y - FBorder) div FRowHeight;
  if (Result >= FCount) then
    Result := -1;
end;

// pushed left at the monitor's right edge
procedure TSimbaCompletionBoxForm.ShowRowHint(Row: Integer);
var
  W: Integer;
  P: TPoint;
  M: TRect;
begin
  if (not Visible) or FGrip.FDragging or (Row < TopRow()) or (Row >= Min(FCount, TopRow() + FRows)) or (not Assigned(FOnRowWidth)) then
  begin
    FHint.Hide();
    Exit;
  end;

  W := FOnRowWidth(Canvas, Row);
  if (W <= RowsRight() - FBorder) then
  begin
    FHint.Hide();
    Exit;
  end;

  M := Monitor.BoundsRect;
  P := ClientToScreen(TPoint.Create(FBorder, FBorder + (Row - TopRow()) * FRowHeight));
  W := Min(W, M.Width);
  P.X := Max(M.Left, Min(P.X, M.Right - W));

  FHint.ShowRow(Row, Bounds(P.X, P.Y, W, FRowHeight));
end;

// the scroll bar down the right, the grip in the corner below it
procedure TSimbaCompletionBoxForm.Layout;
var
  Size: Integer;
begin
  Size := FScrollBar.Width;

  FGrip.SetBounds(ClientWidth - FBorder - Size, ClientHeight - FBorder - Size, Size, Size);
  FScrollBar.SetBounds(ClientWidth - FBorder - Size, FBorder, Size, Max(0, ClientHeight - 2 * FBorder - Size));
end;

procedure TSimbaCompletionBoxForm.UpdateScrollBar;
begin
  FScrollBar.Visible := FCount > FRows;
  if FScrollBar.Visible then
  begin
    FScrollBar.Max := FCount - 1;
    FScrollBar.PageSize := FRows;
    FScrollBar.LargeChange := FRows;
    FScrollBar.Position := Min(FScrollBar.Position, FCount - FRows);
  end else
    FScrollBar.Position := 0;
end;

procedure TSimbaCompletionBoxForm.Pick;
begin
  if Assigned(FOnPick) then
    FOnPick(Self);
end;

procedure TSimbaCompletionBoxForm.SetCount(Value: Integer);
begin
  FCount := Value;

  UpdateScrollBar();
  SetIndex(FIndex);
  Invalidate();
end;

// always scrolled into view
procedure TSimbaCompletionBoxForm.SetIndex(Value: Integer);
begin
  if (FCount = 0) then
    Value := -1
  else
    Value := Max(0, Min(Value, FCount - 1));

  if (Value <> FIndex) then
  begin
    FIndex := Value;
    Invalidate();
  end;

  if (FIndex > -1) then
    if (FIndex < TopRow()) then
      FScrollBar.Position := FIndex
    else
    if (FIndex >= TopRow() + FRows) then
      FScrollBar.Position := FIndex - FRows + 1;

  if Showing then
    ShowRowHint(FIndex);
end;

procedure TSimbaCompletionBoxForm.SetRows(Value: Integer);
begin
  FRows := Max(Value, MIN_ROWS);
  Height := FRows * FRowHeight + 2 * FBorder;

  UpdateScrollBar();
  Invalidate();
end;

// keeps the selection in view, and moves the hint with its row
procedure TSimbaCompletionBoxForm.DoScrollBarChange(Sender: TObject);
begin
  SetIndex(Max(TopRow(), Min(FIndex, TopRow() + FRows - 1)));
  Invalidate();
end;

procedure TSimbaCompletionBoxForm.DoScrollBarSizeChange(Sender: TObject);
begin
  Layout();
end;

procedure TSimbaCompletionBoxForm.DoAppDeactivate(Sender: TObject);
begin
  Hide();
end;

procedure TSimbaCompletionBoxForm.CreateWnd;
begin
  inherited CreateWnd();

  RemoveDropShadow(Handle);
end;

procedure TSimbaCompletionBoxForm.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);

  if (FHint <> nil) then
    FHint.Font := Font;

  with Graphics.TBitmap.Create() do
  try
    Canvas.Font := Self.Font;
    FRowHeight := Canvas.TextHeight('Tay') + 2;
  finally
    Free();
  end;

  if (FScrollBar <> nil) then
    SetRows(FRows);
end;

procedure TSimbaCompletionBoxForm.Resize;
begin
  inherited Resize();

  if (FScrollBar <> nil) then
    Layout();
end;

procedure TSimbaCompletionBoxForm.Paint;
var
  I, Row: Integer;
  R: TRect;
begin
  Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);
  if not Assigned(FOnPaintRow) then
    Exit;

  SetLayoutCenter(Canvas);
  for I := 0 to FRows - 1 do
  begin
    Row := TopRow() + I;
    if (Row >= FCount) then
      Break;

    R := TRect.Create(FBorder, FBorder + I * FRowHeight, RowsRight(), FBorder + (I + 1) * FRowHeight);
    if (Row = FIndex) then
    begin
      Canvas.Brush.Color := FSelectedColor;
      Canvas.FillRect(R);
    end;
    FOnPaintRow(Canvas, Row, R, False);
  end;
end;

procedure TSimbaCompletionBoxForm.DoShow;
begin
  inherited DoShow();

  Application.AddOnDeactivateHandler(@DoAppDeactivate);
end;

procedure TSimbaCompletionBoxForm.DoHide;
begin
  FHint.Hide();
  Application.RemoveOnDeactivateHandler(@DoAppDeactivate);

  inherited DoHide();
end;

// another of Simba's windows took focus
procedure TSimbaCompletionBoxForm.Deactivate;
begin
  inherited Deactivate();

  Hide();
end;

// what HandleKey doesn't use goes to OnKeyDown
procedure TSimbaCompletionBoxForm.KeyDown(var Key: Word; Shift: TShiftState);
begin
  HandleKey(Key, Shift);
  if (Key <> 0) then
    inherited KeyDown(Key, Shift);
end;

procedure TSimbaCompletionBoxForm.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Row: Integer;
begin
  Row := RowAt(X, Y);
  if (Row = -1) then
    Exit;

  if (ssDouble in Shift) and (Row = FIndex) then
    Pick()
  else
    SetIndex(Row);
end;

procedure TSimbaCompletionBoxForm.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  Row: Integer;
begin
  Row := RowAt(X, Y);
  if (Row > -1) and ((Row <> FHint.FIndex) or not FHint.Visible) then
    ShowRowHint(Row);
end;

function TSimbaCompletionBoxForm.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
var
  Clicks: Integer;
begin
  Inc(FWheelDelta, WheelDelta);
  Clicks := FWheelDelta div WHEEL_CLICK;
  Dec(FWheelDelta, Clicks * WHEEL_CLICK);

  FScrollBar.Position := Max(0, Min(TopRow() - Clicks * Mouse.WheelScrollLines, FCount - FRows));
  Result := True;
end;

constructor TSimbaCompletionBoxForm.Create;
begin
  inherited CreateNew(nil);

  BorderStyle := bsNone;
  FormStyle := fsSystemStayOnTop;
  KeyPreview := True;
  Visible := False;

  FBorder := Scale96ToScreen(5);
  FIndex := -1;
  FRows := MIN_ROWS;

  FHint := TSimbaCompletionBoxHint.Create(Self);

  // the box's colours: the track and arrows on its background, the thumb a step up
  FScrollBar := TSimbaScrollBar.Create(Self);
  FScrollTheme := FScrollBar.Theme^;
  with FScrollTheme do
  begin
    ColorBG := SimbaComponentTheme.ColorRaised;
    ColorBorder := SimbaComponentTheme.ColorRaised;
    ColorCorner := SimbaComponentTheme.ColorRaised;
    ColorArrowFill := SimbaComponentTheme.ColorRaised;
    ColorArrowBorder := SimbaComponentTheme.ColorRaised;
    ColorArrowFillOver := SimbaComponentTheme.ColorRaised;
    ColorArrowFillPressed := SimbaComponentTheme.ColorRaised;
    ColorThumbBorder := SimbaComponentTheme.ColorControl;
    ColorThumbFill := SimbaComponentTheme.ColorControl;
    ColorThumbFillOver := SimbaComponentTheme.ColorControl;
    ColorThumbFillPressed := SimbaComponentTheme.ColorControl;
    ColorThumbDecor := SimbaComponentTheme.ColorControl;
  end;
  FScrollBar.Theme := @FScrollTheme;
  FScrollBar.Color := SimbaComponentTheme.ColorRaised;
  FScrollBar.Kind := sbVertical;
  FScrollBar.Min := 0;
  FScrollBar.Visible := False;
  FScrollBar.Parent := Self;
  FScrollBar.OnChange := @DoScrollBarChange;
  FScrollBar.OnSizeChange := @DoScrollBarSizeChange;
  FScrollBar.Update();

  FGrip := TSimbaCompletionBoxGrip.Create(Self);
  FGrip.Parent := Self;

  Color := SimbaComponentTheme.ColorRaised;
  FSelectedColor := clHighlight;
  FontChanged(Font);
  Layout();
end;

destructor TSimbaCompletionBoxForm.Destroy;
begin
  Application.RemoveOnDeactivateHandler(@DoAppDeactivate);

  inherited Destroy();
end;

procedure TSimbaCompletionBoxForm.Execute(X, LineTop, LineBottom: Integer);
var
  M: TRect;
  Y: Integer;
begin
  M := Screen.MonitorFromPoint(TPoint.Create(X, LineBottom)).WorkareaRect;
  if (LineBottom + Height <= M.Bottom) or (LineTop - Height < M.Top) then
    Y := LineBottom
  else
    Y := LineTop - Height;
  X := Max(M.Left, Min(X, M.Right - Width));

  SetBounds(X, Y, Width, Height);
  Show();
  ShowRowHint(FIndex);
end;

procedure TSimbaCompletionBoxForm.HandleKey(var Key: Word; Shift: TShiftState);
begin
  case Key of
    VK_RETURN:
      Pick();
    VK_ESCAPE:
      if Assigned(FOnCancel) then
        FOnCancel(Self)
      else
        Hide();
    VK_PRIOR:
      SetIndex(Max(FIndex - FRows, 0));
    VK_NEXT:
      SetIndex(FIndex + FRows);
    VK_HOME:
      SetIndex(0);
    VK_END:
      SetIndex(FCount - 1);
    VK_UP:
      if (ssCtrl in Shift) then
        SetIndex(0)
      else
      if (FIndex > 0) then
        SetIndex(FIndex - 1);
    VK_DOWN:
      if (ssCtrl in Shift) then
        SetIndex(FCount - 1)
      else
        SetIndex(FIndex + 1);
    else
      Exit;
  end;

  Key := 0;
end;

end.
