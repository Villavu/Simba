{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  A list of rows of one height, which a descendant gives and draws. Only those in view are drawn.

  For DPI a descendant's RowHeight uses TextHeight and Scale96ToFont. The list asks for it again
  when its size, font or DPI changes.
}
unit simba.component_ownerdrawlist;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics,
  simba.base,
  simba.component_scrollbar;

type
  TSimbaOwnerDrawList = class(TCustomControl)
  protected
    FCount: Integer;
    FRowHeight: Integer;     // RowHeight, at the last Layout; at least 1
    FItemWidth: Integer;
    FContentHeight: Integer;
    FScrollPos: Integer;
    FScrollBar: TSimbaScrollBar;
    FItemIndex: Integer;
    FEmptyMessage: String;
    FMeasure: TBitmap;       // the canvas to measure with
    FInLayout: Boolean;
    FDownItem: Integer;      // the item the last mouse down was on; -1 if none
    FOnSelectionChange: TNotifyEvent;
    FOnItemDoubleClick: TNotifyEvent;

    // Canvas's Font is the list's, reset before each
    procedure DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean); virtual; abstract;

    // sizes the content and scrollbar again
    procedure Layout;
    procedure ScrollTo(Value: Integer);
    procedure MakeVisible(Index: Integer);
    procedure SelectionChanged;

    procedure SetCount(Value: Integer);
    procedure SetItemIndex(Value: Integer);
    procedure SetEmptyMessage(const Value: String);
    procedure DoScrollBarChange(Sender: TObject);
    procedure DoScrollBarSizeChange(Sender: TObject);

    procedure Resize; override;
    procedure FontChanged(Sender: TObject); override;
    procedure DoAutoAdjustLayout(const AMode: TLayoutAdjustmentPolicy; const AXProportion, AYProportion: Double); override;
    procedure Paint; override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure DblClick; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    // a line of text's height in Font
    function TextHeight: Integer;
    // every row's height, with Font; a line of text unless overridden
    function RowHeight: Integer; virtual;
    // -1 if none
    function ItemAt(X, Y: Integer): Integer;
    // in the client, scrolled
    function ItemRect(Index: Integer): TRect;

    // setting it repaints, even if it is the same; the selection is kept if still in range
    property Count: Integer read FCount write SetCount;
    property ItemIndex: Integer read FItemIndex write SetItemIndex;
    // shown while there are no items
    property EmptyMessage: String read FEmptyMessage write SetEmptyMessage;

    property OnSelectionChange: TNotifyEvent read FOnSelectionChange write FOnSelectionChange;
    // on an item, which the first click selected
    property OnItemDoubleClick: TNotifyEvent read FOnItemDoubleClick write FOnItemDoubleClick;
  end;

implementation

uses
  Math, Forms, LCLType,
  simba.component_theme;

procedure TSimbaOwnerDrawList.Layout;
begin
  if FInLayout or (FScrollBar = nil) or (csDestroying in ComponentState) then
    Exit;

  FInLayout := True;
  try
    FRowHeight := Max(1, RowHeight());
    FContentHeight := FCount * FRowHeight;
    FScrollBar.Visible := FContentHeight > ClientHeight;
    if FScrollBar.Visible then
      FItemWidth := Max(0, ClientWidth - FScrollBar.Width)
    else
      FItemWidth := ClientWidth;

    FScrollPos := Max(0, Min(FScrollPos, FContentHeight - ClientHeight));
    FScrollBar.Max := FContentHeight;
    FScrollBar.PageSize := Max(1, ClientHeight);
    FScrollBar.LargeChange := Max(1, ClientHeight);
    FScrollBar.SmallChange := Max(1, TextHeight() * 3);
    FScrollBar.Position := FScrollPos;
  finally
    FInLayout := False;
  end;

  Invalidate();
end;

procedure TSimbaOwnerDrawList.ScrollTo(Value: Integer);
begin
  Value := Max(0, Min(Value, FContentHeight - ClientHeight));
  if (Value = FScrollPos) then
    Exit;

  FScrollPos := Value;
  FScrollBar.Position := FScrollPos;
  Invalidate();
end;

procedure TSimbaOwnerDrawList.MakeVisible(Index: Integer);
var
  RowTop: Integer;
begin
  RowTop := Index * FRowHeight;
  if (RowTop < FScrollPos) then
    ScrollTo(RowTop)
  else if (RowTop + FRowHeight > FScrollPos + ClientHeight) then
    ScrollTo(RowTop + FRowHeight - ClientHeight);
end;

procedure TSimbaOwnerDrawList.SelectionChanged;
begin
  if Assigned(FOnSelectionChange) then
    FOnSelectionChange(Self);
end;

procedure TSimbaOwnerDrawList.SetCount(Value: Integer);
var
  Dropped: Boolean; // the selected item is gone
begin
  Value := Max(0, Value);
  Dropped := FItemIndex >= Value;
  if Dropped then
    FItemIndex := -1;
  if (Value = 0) then
    FScrollPos := 0;
  FCount := Value;

  Layout();
  if Dropped then
    SelectionChanged();
end;

procedure TSimbaOwnerDrawList.SetItemIndex(Value: Integer);
begin
  if (Value < -1) or (Value >= FCount) then
    Value := -1;
  if (Value = FItemIndex) then
    Exit;

  FItemIndex := Value;
  if (FItemIndex > -1) then
    MakeVisible(FItemIndex);
  Invalidate();

  SelectionChanged();
end;

procedure TSimbaOwnerDrawList.SetEmptyMessage(const Value: String);
begin
  if (Value = FEmptyMessage) then
    Exit;

  FEmptyMessage := Value;
  Invalidate();
end;

procedure TSimbaOwnerDrawList.DoScrollBarChange(Sender: TObject);
begin
  ScrollTo(FScrollBar.Position);
end;

// the items are narrowed by the bar's width
procedure TSimbaOwnerDrawList.DoScrollBarSizeChange(Sender: TObject);
begin
  Layout();
end;

procedure TSimbaOwnerDrawList.Resize;
begin
  inherited Resize();

  Layout();
end;

procedure TSimbaOwnerDrawList.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);

  Layout();
end;

procedure TSimbaOwnerDrawList.DoAutoAdjustLayout(const AMode: TLayoutAdjustmentPolicy; const AXProportion, AYProportion: Double);
begin
  inherited DoAutoAdjustLayout(AMode, AXProportion, AYProportion);

  Layout();
end;

procedure TSimbaOwnerDrawList.Paint;
var
  TextStyle: TTextStyle;
  I: Integer;
begin
  Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);

  if (FCount = 0) then
  begin
    if (FEmptyMessage <> '') then
    begin
      TextStyle := Canvas.TextStyle;
      TextStyle.Alignment := taCenter;
      TextStyle.Layout := tlCenter;
      Canvas.Font := Font;
      Canvas.Font.Color := SimbaComponentTheme.ColorFont;
      Canvas.TextRect(ClientRect, 0, 0, FEmptyMessage, TextStyle);
    end;
    Exit;
  end;

  I := FScrollPos div FRowHeight;
  while (I < FCount) and (I * FRowHeight - FScrollPos < ClientHeight) do
  begin
    Canvas.Font := Font;
    Canvas.Brush.Style := bsSolid;
    DrawItem(I, Canvas, ItemRect(I), I = FItemIndex);
    Inc(I);
  end;
end;

procedure TSimbaOwnerDrawList.KeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited KeyDown(Key, Shift);

  case Key of
    VK_UP:
      if (FItemIndex > 0) then
        SetItemIndex(FItemIndex - 1);
    VK_DOWN:
      if (FItemIndex < FCount - 1) then
        SetItemIndex(FItemIndex + 1);
    else
      Exit;
  end;

  Key := 0;
end;

procedure TSimbaOwnerDrawList.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);

  if CanSetFocus() then
    SetFocus();
  FDownItem := ItemAt(X, Y);
  if (FDownItem > -1) then
    SetItemIndex(FDownItem);
end;

procedure TSimbaOwnerDrawList.DblClick;
begin
  inherited DblClick();

  if (FDownItem > -1) and Assigned(FOnItemDoubleClick) then
    FOnItemDoubleClick(Self);
end;

function TSimbaOwnerDrawList.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
begin
  ScrollTo(FScrollPos - Round(WheelDelta / 120 * FScrollBar.SmallChange));

  Result := True;
end;

constructor TSimbaOwnerDrawList.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  ControlStyle := ControlStyle + [csOpaque];
  DoubleBuffered := True;
  TabStop := True;
  Color := SimbaComponentTheme.ColorBackground;
  FItemIndex := -1;
  FDownItem := -1;
  FRowHeight := 1;

  FMeasure := TBitmap.Create();

  FScrollBar := TSimbaScrollBar.Create(Self);
  FScrollBar.Parent := Self;
  FScrollBar.Kind := sbVertical;
  FScrollBar.Align := alRight;
  FScrollBar.Visible := False;
  FScrollBar.OnChange := @DoScrollBarChange;
  FScrollBar.OnSizeChange := @DoScrollBarSizeChange;
end;

destructor TSimbaOwnerDrawList.Destroy;
begin
  FreeAndNil(FMeasure);

  inherited Destroy();
end;

function TSimbaOwnerDrawList.TextHeight: Integer;
begin
  FMeasure.Canvas.Font := Font;
  Result := FMeasure.Canvas.TextHeight('Tay');
end;

function TSimbaOwnerDrawList.RowHeight: Integer;
begin
  Result := TextHeight();
end;

function TSimbaOwnerDrawList.ItemAt(X, Y: Integer): Integer;
begin
  Result := -1;
  Y += FScrollPos;
  if (Y >= 0) and (Y < FContentHeight) and (X >= 0) and (X < FItemWidth) then
    Result := Y div FRowHeight;
end;

function TSimbaOwnerDrawList.ItemRect(Index: Integer): TRect;
begin
  Result := Bounds(0, Index * FRowHeight - FScrollPos, FItemWidth, FRowHeight);
end;

end.
