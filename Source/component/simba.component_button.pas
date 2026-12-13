{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_button;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, StdCtrls, ExtCtrls, Buttons, Graphics, ImgList,
  simba.base;

type
  {$push}
  {$scopedenums on}
  ESimbaButtonImage = (
    NONE,
    OK,
    CLOSE,
    CLEAR_FILTER,
    SELECT_DIR
  );
  {$pop}

type
  TSimbaButton = class(TCustomControl)
  protected
    FImageList: TCustomImageList;
    FImageIndex: Integer;
    FImage: ESimbaButtonImage;
    FImageSpacing: Integer;

    FDown: Boolean;
    FToggle: Boolean;
    FXPadding: Integer;
    FYPadding: Integer;

    FMeasureText: String;

    function HasImage: Boolean;
    function ImageSize: TSize;
    function CalculateSize: TPoint;

    procedure MouseEnter; override;
    procedure MouseLeave; override;
    procedure TextChanged; override;

    procedure CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer; WithThemeSpace: Boolean); override;

    procedure SetDown(AValue: Boolean);
    procedure SetToggle(AValue: Boolean);
    procedure SetXPadding(AValue: Integer);
    procedure SetYPadding(AValue: Integer);
    procedure SetMeasureText(Value: String);
    procedure SetImageSpacing(AValue: Integer);
    procedure SetImage(Img: ESimbaButtonImage);
    procedure SetImageIndex(Index: Integer);
  public
    constructor Create(AOwner: TComponent); override;

    procedure Paint; override;
    // public; a Toggle flips Down first, or in a TSimbaToggleButtonGroup sets it
    procedure Click; override;

    property ImageList: TCustomImageList read FImageList write FImageList;
    property ImageIndex: Integer read FImageIndex write SetImageIndex;
    property Image: ESimbaButtonImage read FImage write SetImage;
    property Down: Boolean read FDown write SetDown;
    // a click flips Down
    property Toggle: Boolean read FToggle write SetToggle;
    // between the image and the caption, at 96 DPI; the image is left of it
    property ImageSpacing: Integer read FImageSpacing write SetImageSpacing;
    property XPadding: Integer read FXPadding write SetXPadding;
    property YPadding: Integer read FYPadding write SetYPadding;

    property MeasureText: String read FMeasureText write SetMeasureText;

    property ParentColor;
    property ParentFont;
    property OnMouseDown;
    property OnMouseUp;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
  end;

  // a box as tall as the font's text, ticked while Down
  TSimbaCheckButton = class(TCustomControl)
  protected
    FDown: Boolean;

    procedure SetDown(Value: Boolean);
    procedure CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer; WithThemeSpace: Boolean); override;
    procedure FontChanged(Sender: TObject); override;
    procedure MouseEnter; override;
    procedure MouseLeave; override;
  public
    constructor Create(AOwner: TComponent); override;

    procedure Paint; override;
    // toggles Down, then calls OnClick
    procedure Click; override;

    property Down: Boolean read FDown write SetDown;
    property OnClick;
  end;

  // a control after a label that shows its Caption
  TSimbaLabeledControl = class(TCustomControl)
  protected
    FLabel: TLabel;

    procedure TextChanged; override;
    // the label dims while disabled
    procedure EnabledChanged; override;
  public
    constructor Create(AOwner: TComponent); override;
  end;

  TSimbaLabeledCheckButton = class(TSimbaLabeledControl)
  protected
    FCheckButton: TSimbaCheckButton;

    procedure DoLabelClick(Sender: TObject);
    // the box greys out too
    procedure EnabledChanged; override;
  public
    constructor Create(AOwner: TComponent); override;

    property CheckButton: TSimbaCheckButton read FCheckButton;
  end;

  // toggle buttons of which one is down
  TSimbaToggleButtonGroup = class(TFlowPanel)
  protected
    FOnChange: TNotifyEvent;

    function GetSelectedText: String;
    procedure DoButtonClick(Sender: TObject);
  public
    function Add(AText: String): TSimbaButton;
    property SelectedText: String read GetSelectedText;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    constructor Create(AOwner: TComponent); override;
  end;

  // Buttons the same width, ChildSizing.ControlsPerLine (2) to a row.
  TSimbaButtonGrid = class(TCustomControl)
  public
    constructor Create(AOwner: TComponent); override;
  end;

  TSimbaLabeledToggleButtonGroup = class(TSimbaLabeledControl)
  protected
    FToggleButtons: TSimbaToggleButtonGroup;
  public
    constructor Create(AOwner: TComponent); override;

    property ToggleButtons: TSimbaToggleButtonGroup read FToggleButtons;
  end;

implementation

uses
  simba.component_theme,
  simba.component_images,
  LCLType,
  ATCanvasPrimitives;

function TSimbaButton.HasImage: Boolean;
begin
  Result := Assigned(FImageList) and (FImageIndex > -1);
end;

function TSimbaButton.ImageSize: TSize;
begin
  if HasImage() then
    Result := FImageList.SizeForPPI[FImageList.Width, Font.PixelsPerInch]
  else
    Result := TSize.Create(0, 0);
end;

function TSimbaButton.CalculateSize: TPoint;
var
  Str: String;
  ImgSize: TSize;
begin
  Result.X := 0;
  Result.Y := 0;

  Str := FMeasureText;
  if (Str = '') then
    Str := Caption;
  if (Str <> '') then
    with TBitmap.Create() do
    try
      Canvas.Font := Self.Font;

      Result.X := Canvas.TextWidth(Str) + (BorderWidth * 2);
      Result.Y := Canvas.TextHeight('Fj') + (BorderWidth * 2);
    finally
      Free();
    end;

  if HasImage() then
  begin
    ImgSize := ImageSize();
    Result.X += ImgSize.Width;
    if (Str <> '') then // spacing goes only between image and text
      Result.X += Scale96ToScreen(FImageSpacing);
    if (ImgSize.Height > Result.Y) then
      Result.Y := ImgSize.Height;
  end;

  Result.X += Scale96ToScreen(FXPadding) * 2;
  Result.Y += Scale96ToScreen(FYPadding) * 2;
end;

procedure TSimbaButton.MouseEnter;
begin
  inherited MouseEnter();

  Invalidate();
end;

procedure TSimbaButton.MouseLeave;
begin
  inherited MouseLeave();

  Invalidate();
end;

procedure TSimbaButton.TextChanged;
begin
  inherited TextChanged();

  // does not repaint by itself, and the size may not change
  InvalidatePreferredSize();
  AdjustSize();
  Invalidate();
end;

procedure TSimbaButton.CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer; WithThemeSpace: Boolean);
begin
  inherited CalculatePreferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);

  with CalculateSize() do
  begin
    PreferredWidth := X;
    PreferredHeight := Y;
  end;
end;

procedure TSimbaButton.SetDown(AValue: Boolean);
begin
  if (FDown = AValue) then
    Exit;
  FDown := AValue;

  Invalidate();
end;

procedure TSimbaButton.SetToggle(AValue: Boolean);
begin
  FToggle := AValue;
  // a double click's second click would not toggle
  if FToggle then
    ControlStyle := ControlStyle - [csDoubleClicks]
  else
    ControlStyle := ControlStyle + [csDoubleClicks];
end;

procedure TSimbaButton.SetXPadding(AValue: Integer);
begin
  if (FXPadding = AValue) then
    Exit;
  FXPadding := AValue;

  InvalidatePreferredSize();
  AdjustSize();
  Invalidate();
end;

procedure TSimbaButton.SetYPadding(AValue: Integer);
begin
  if (FYPadding = AValue) then
    Exit;
  FYPadding := AValue;

  InvalidatePreferredSize();
  AdjustSize();
  Invalidate();
end;

procedure TSimbaButton.SetMeasureText(Value: String);
begin
  if (FMeasureText = Value) then
    Exit;
  FMeasureText := Value;

  InvalidatePreferredSize();
  AdjustSize();
end;

procedure TSimbaButton.SetImageSpacing(AValue: Integer);
begin
  if (FImageSpacing = AValue) then
    Exit;
  FImageSpacing := AValue;

  InvalidatePreferredSize();
  AdjustSize();
  Invalidate();
end;

procedure TSimbaButton.SetImage(Img: ESimbaButtonImage);
begin
  FImageList := LCLGlyphs;
  case Img of
    ESimbaButtonImage.NONE:         ImageIndex := -1;
    ESimbaButtonImage.OK:           ImageIndex := LCLGlyphs.GetImageIndex('btn_ok');
    ESimbaButtonImage.CLOSE:        ImageIndex := LCLGlyphs.GetImageIndex('btn_cancel');
    ESimbaButtonImage.CLEAR_FILTER: ImageIndex := LCLGlyphs.GetImageIndex('btnfiltercancel');
    ESimbaButtonImage.SELECT_DIR:   ImageIndex := LCLGlyphs.GetImageIndex('btnseldir');
  end;
  FImage := Img; // after: SetImageIndex resets it
end;

procedure TSimbaButton.SetImageIndex(Index: Integer);
begin
  FImageIndex := Index;
  FImage := ESimbaButtonImage.NONE;

  InvalidatePreferredSize();
  AdjustSize();
  Invalidate();
end;

constructor TSimbaButton.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  Color := SimbaComponentTheme.ColorControl;
  AutoSize := True;

  FImageList := LCLGlyphs;
  FImageIndex := -1;

  FImageSpacing := 5;
  FXPadding := 10;
  FYPadding := 2;
end;

procedure TSimbaButton.Paint;
var
  Style: TTextStyle;
  R: TRect;
  ImgSize: TSize;
  ImgPoint: TPoint;
begin
  if MouseInClient or FDown then
    Canvas.Brush.Color := SimbaComponentTheme.ColorActive
  else
    Canvas.Brush.Color := Color;

  Canvas.FillRect(ClientRect);
  CanvasPaintRoundedCorners(Canvas, ClientRect, [acckLeftTop, acckRightTop, acckLeftBottom, acckRightBottom], Parent.GetRGBColorResolvingParent(), Canvas.Brush.Color, Canvas.Brush.Color);

  ImgSize := ImageSize();
  ImgPoint := TPoint.Create(0, 0);
  if HasImage() then
  begin
    R := ClientRect;
    R.Left += Scale96ToScreen(FXPadding);
    R.Right -= Scale96ToScreen(FXPadding);
    R.Top += Scale96ToScreen(FYPadding);
    R.Bottom -= Scale96ToScreen(FYPadding);

    if (Caption = '') then
    begin
      ImgPoint.X := R.Left + (R.Width div 2)  - (ImgSize.Width div 2);
      ImgPoint.Y := R.Top  + (R.Height div 2) - (ImgSize.Height div 2);
    end else
    begin
      ImgPoint.X := R.Left;
      ImgPoint.Y := R.CenterPoint.Y - (ImgSize.Height div 2);
    end;

    FImageList.DrawForControl(Canvas, ImgPoint.X, ImgPoint.Y, FImageIndex, FImageList.Width, Self, Enabled);
  end;

  if (Caption <> '') then
  begin
    Style := Canvas.TextStyle;
    Style.Layout := tlCenter;
    Style.Alignment := taCenter;

    if Enabled then
      Canvas.Font.Color := SimbaComponentTheme.FontColor(Font)
    else
      Canvas.Font.Color := SimbaComponentTheme.ColorFontHint;

    R := ClientRect;
    if HasImage() then
      R.Left += ImgSize.Width + Scale96ToScreen(FImageSpacing);

    Canvas.TextRect(R, 0, 0, Caption, Style);
  end;

  inherited Paint();
end;

procedure TSimbaButton.Click;
begin
  if FToggle then
  begin
    if (Parent is TSimbaToggleButtonGroup) then
      Down := True
    else
      Down := not Down;
  end;

  inherited Click();
end;

procedure TSimbaCheckButton.SetDown(Value: Boolean);
begin
  if (Value = FDown) then
    Exit;

  FDown := Value;
  Invalidate();
end;

procedure TSimbaCheckButton.CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer; WithThemeSpace: Boolean);
begin
  inherited CalculatePreferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);

  with TBitmap.Create() do
  try
    Canvas.Font := Self.Font;
    PreferredHeight := Canvas.TextHeight('Fj');
    PreferredWidth := PreferredHeight;
  finally
    Free();
  end;
end;

procedure TSimbaCheckButton.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);

  InvalidatePreferredSize();
  AdjustSize();
end;

procedure TSimbaCheckButton.MouseEnter;
begin
  inherited MouseEnter();

  Invalidate();
end;

procedure TSimbaCheckButton.MouseLeave;
begin
  inherited MouseLeave();

  Invalidate();
end;

constructor TSimbaCheckButton.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  // a double click's second click would not toggle
  ControlStyle := ControlStyle + [csOpaque] - [csDoubleClicks];
  AutoSize := True;
  Color := SimbaComponentTheme.ColorControl;
end;

procedure TSimbaCheckButton.Paint;
var
  Size: Integer;
  Tick: TCustomImageListResolution;
begin
  if Enabled and (MouseInClient or FDown) then
    Canvas.Brush.Color := SimbaComponentTheme.ColorActive
  else
    Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);
  CanvasPaintRoundedCorners(Canvas, ClientRect, [acckLeftTop, acckRightTop, acckLeftBottom, acckRightBottom], Parent.GetRGBColorResolvingParent(), Canvas.Brush.Color, Canvas.Brush.Color);

  // the largest tick that fits, unscaled: a scaled one is blurry
  if FDown then
  begin
    // SimbaImages' own sizes, whole so their margin pads the tick
    Size := Min(ClientWidth, ClientHeight);
    if (Size >= 32) then
      Tick := SimbaImages.Resolution[32]
    else if (Size >= 24) then
      Tick := SimbaImages.Resolution[24]
    else
      Tick := SimbaImages.Resolution[16];

    Tick.Draw(Canvas, (ClientWidth - Tick.Width) div 2, (ClientHeight - Tick.Height) div 2, SimbaImages.TICK, Enabled);
  end;
end;

procedure TSimbaCheckButton.Click;
begin
  Down := not Down;

  inherited Click();
end;

procedure TSimbaLabeledControl.TextChanged;
begin
  inherited TextChanged();

  if Assigned(FLabel) then
    FLabel.Caption := Text;
end;

procedure TSimbaLabeledControl.EnabledChanged;
begin
  inherited EnabledChanged();

  if Assigned(FLabel) then
    if Enabled then
      FLabel.Font.Color := SimbaComponentTheme.ColorFont
    else
      FLabel.Font.Color := SimbaComponentTheme.ColorFontHint;
end;

constructor TSimbaLabeledControl.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  ControlStyle := ControlStyle + [csOpaque];
  Color := SimbaComponentTheme.ColorFrame;
  AutoSize := True;

  FLabel := TLabel.Create(Self);
  FLabel.Parent := Self;
  FLabel.Align := alLeft;
  FLabel.AutoSize := True;
  FLabel.Layout := tlCenter;
end;

procedure TSimbaLabeledCheckButton.DoLabelClick(Sender: TObject);
begin
  if FCheckButton.Enabled then
    FCheckButton.Click();
end;

procedure TSimbaLabeledCheckButton.EnabledChanged;
begin
  inherited EnabledChanged();

  if Assigned(FCheckButton) then
    FCheckButton.Enabled := Enabled;
end;

constructor TSimbaLabeledCheckButton.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FLabel.OnClick := @DoLabelClick;
  FLabel.ControlStyle := FLabel.ControlStyle - [csDoubleClicks];

  FCheckButton := TSimbaCheckButton.Create(Self);
  FCheckButton.Parent := Self;
  FCheckButton.Anchors := [akLeft];
  FCheckButton.AnchorSideLeft.Control := FLabel;
  FCheckButton.AnchorSideLeft.Side := asrRight;
  FCheckButton.AnchorVerticalCenterTo(FLabel);
  FCheckButton.BorderSpacing.Top := 5;
  FCheckButton.BorderSpacing.Bottom := 5;
  FCheckButton.BorderSpacing.Right := 5;
  FCheckButton.BorderSpacing.Left := 8;
end;

function TSimbaToggleButtonGroup.GetSelectedText: String;
var
  I: Integer;
begin
  for I := 0 to ControlCount - 1 do
    if (Controls[I] is TSimbaButton) and TSimbaButton(Controls[I]).Down then
      Exit(TSimbaButton(Controls[I]).Caption);

  Result := '';
end;

procedure TSimbaToggleButtonGroup.DoButtonClick(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to ControlCount - 1 do
    if (Controls[I] is TSimbaButton) and (Controls[I] <> Sender) then
      TSimbaButton(Controls[I]).Down := False;

  if Assigned(FOnChange) then
    FOnChange(Self);
end;

function TSimbaToggleButtonGroup.Add(AText: String): TSimbaButton;
begin
  Result := TSimbaButton.Create(Self);
  Result.Parent := Self;
  Result.Toggle := True;
  Result.Caption := AText;
  Result.BorderSpacing.Around := 3;
  Result.OnClick := @DoButtonClick;
  Result.Down := (ControlCount = 1);
end;

constructor TSimbaToggleButtonGroup.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  AutoSize := True;
  Color := SimbaComponentTheme.ColorBackground;
  BevelOuter := bvNone;
end;

constructor TSimbaButtonGrid.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  AutoSize := True;
  ParentColor := True;
  ChildSizing.Layout := cclLeftToRightThenTopToBottom;
  ChildSizing.ControlsPerLine := 2;
  ChildSizing.EnlargeHorizontal := crsSameSize;
  ChildSizing.ShrinkHorizontal := crsScaleChilds;
  ChildSizing.HorizontalSpacing := 5;
  ChildSizing.VerticalSpacing := 5;
end;

constructor TSimbaLabeledToggleButtonGroup.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FLabel.BorderSpacing.Left := 5;
  FLabel.BorderSpacing.Right := 5;

  FToggleButtons := TSimbaToggleButtonGroup.Create(Self);
  FToggleButtons.Parent := Self;
  FToggleButtons.ParentColor := True;
  FToggleButtons.Anchors := [akLeft, akTop, akRight, akBottom];
  FToggleButtons.AnchorSide[akLeft].Control := FLabel;
  FToggleButtons.AnchorSide[akLeft].Side := asrRight;
  FToggleButtons.AnchorSide[akTop].Control := Self;
  FToggleButtons.AnchorSide[akTop].Side := asrTop;
  FToggleButtons.AnchorSide[akRight].Control := Self;
  FToggleButtons.AnchorSide[akRight].Side := asrRight;
  FToggleButtons.AnchorSide[akBottom].Control := Self;
  FToggleButtons.AnchorSide[akBottom].Side := asrBottom;
end;

end.

