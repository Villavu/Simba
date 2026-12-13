{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  The package forms' lists: the packages, a package's versions, and an install's log.
}
unit simba.ide_package_components;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics,
  simba.base,
  simba.ide_package_manager,
  simba.component_ownerdrawlist;

type
  // The manager's packages, those with an update first, then the other installed ones, then the rest,
  // each in the manager's order.
  TSimbaPackageList = class(TSimbaOwnerDrawList)
  protected
    FPackages: TSimbaPackageArray;

    procedure DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean); override;
    function GetSelectedPackage: TSimbaPackage;
    procedure SetSelectedPackage(Value: TSimbaPackage);
  public
    function RowHeight: Integer; override;
    // the manager's packages again, sorted; the selected one stays selected, without OnSelectionChange
    procedure Reload;

    // nil if none
    property SelectedPackage: TSimbaPackage read GetSelectedPackage write SetSelectedPackage;
  end;

  TSimbaPackageVersionList = class(TSimbaOwnerDrawList)
  protected
    FCaptions: TStringArray;
    FHover: Integer; // -1 if none

    procedure DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean); override;
    procedure SetHover(Value: Integer);
    procedure Paint; override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseLeave; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
  public
    constructor Create(AOwner: TComponent); override;

    function RowHeight: Integer; override;
    // none selected after, without OnSelectionChange
    procedure SetCaptions(const Captions: TStringArray);
  end;

  TSimbaPackageInstallLog = class(TSimbaOwnerDrawList)
  protected
    FLines: TStringArray;
    FErrors: array of Boolean;

    procedure DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean); override;
  public
    procedure Add(Line: String; IsError: Boolean = False);
    function RowHeight: Integer; override;
  end;

implementation

uses
  Math, Forms, ATCanvasPrimitives,
  simba.component_theme,
  simba.component_images,
  simba.component_linklabel;

const
  // at 96 DPI
  PADDING = 8;
  DIVIDER = 3;

  COLOR_ERROR = $6B6BFF; // #FF6B6B

// one line at X, cut with "..." at Right
procedure DrawLine(ACanvas: TCanvas; X, Y, Right, LineHeight: Integer; const Str: String);
var
  TextStyle: TTextStyle;
begin
  if (X >= Right) then
    Exit;

  TextStyle := ACanvas.TextStyle;
  TextStyle.SingleLine := True;
  TextStyle.Clipping := True;
  TextStyle.EndEllipsis := True;
  TextStyle.Alignment := taLeftJustify;
  ACanvas.TextRect(Rect(X, Y, Right, Y + LineHeight), X, Y, Str, TextStyle);
end;

// fills R, less a divider at its bottom; R less the divider
function FillRow(ACanvas: TCanvas; R: TRect; Fill, Divider: TColor; DividerHeight: Integer): TRect;
begin
  Result := R;
  Result.Bottom -= DividerHeight;

  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := Divider;
  ACanvas.FillRect(R.Left, Result.Bottom, R.Right, R.Bottom);
  ACanvas.Brush.Color := Fill;
  ACanvas.FillRect(Result);
  ACanvas.Brush.Style := bsClear;
end;

const
  STATUS_TEXT: array[ESimbaPackageStatus] of String = ('Update available', 'Up to date', 'Installed', 'Not installed');

procedure TSimbaPackageList.DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean);
var
  Info: TSimbaPackage;
  Content: TRect;
  ImageSize: TSize;
  Pad, LineHeight, X, Y: Integer;
  Fill: TColor;
  Status: ESimbaPackageStatus;
begin
  Info := FPackages[Index];
  Status := PackageStatus(Info);

  Pad := Scale96ToFont(PADDING);
  LineHeight := ACanvas.TextHeight('Tay');
  ImageSize := SimbaImages.SizeForPPI[SimbaImages.Width, Font.PixelsPerInch];

  if ASelected then
    Fill := SimbaComponentTheme.ColorActive
  else
    Fill := Color;
  Content := FillRow(ACanvas, R, Fill, SimbaComponentTheme.ColorRaised, Scale96ToFont(DIVIDER));

  SimbaImages.DrawForControl(ACanvas, Content.Left + Pad, Content.Top + (Content.Height - ImageSize.Height) div 2, SimbaImages.PACKAGE, SimbaImages.Width, Self);

  X := Content.Left + Pad + ImageSize.Width + Pad;
  Y := Content.Top + (Content.Height - LineHeight * 2) div 2;

  ACanvas.Font.Style := [fsBold];
  ACanvas.Font.Color := SimbaComponentTheme.ColorFont;
  DrawLine(ACanvas, X, Y, Content.Right - Pad, LineHeight, Copy(Info.Name, Pos('/', Info.Name) + 1));

  ACanvas.Font.Style := [];
  if (Status = ESimbaPackageStatus.UPDATE_AVAILABLE) then
    ACanvas.Font.Color := COLOR_LINK
  else
    ACanvas.Font.Color := ColorBlendHalf(SimbaComponentTheme.ColorFont, Fill);
  DrawLine(ACanvas, X, Y + LineHeight, Content.Right - Pad, LineHeight, STATUS_TEXT[Status]);
end;

function TSimbaPackageList.GetSelectedPackage: TSimbaPackage;
begin
  if (ItemIndex > -1) then
    Result := FPackages[ItemIndex]
  else
    Result := nil;
end;

procedure TSimbaPackageList.SetSelectedPackage(Value: TSimbaPackage);
var
  I: Integer;
begin
  for I := 0 to High(FPackages) do
    if (FPackages[I] = Value) then
    begin
      ItemIndex := I;
      Exit;
    end;
  ItemIndex := -1;
end;

function TSimbaPackageList.RowHeight: Integer;
begin
  Result := Max(TextHeight() * 2, SimbaImages.SizeForPPI[SimbaImages.Width, Font.PixelsPerInch].Height) + Scale96ToFont(PADDING) + Scale96ToFont(DIVIDER);
end;

// by status, then the manager's order: an insertion sort, so it is stable
procedure TSimbaPackageList.Reload;
var
  Selected, Package: TSimbaPackage;
  I, J: Integer;
begin
  Selected := GetSelectedPackage();

  FPackages := Copy(SimbaPackageManager.Packages);
  for I := 1 to High(FPackages) do
  begin
    Package := FPackages[I];
    J := I - 1;
    while (J >= 0) and (PackageStatus(FPackages[J]) > PackageStatus(Package)) do
    begin
      FPackages[J + 1] := FPackages[J];
      Dec(J);
    end;
    FPackages[J + 1] := Package;
  end;

  // the row the selected package is now in, quietly
  FItemIndex := -1;
  for I := 0 to High(FPackages) do
    if (FPackages[I] = Selected) then
      FItemIndex := I;
  Count := Length(FPackages);
  if (FItemIndex > -1) then
    MakeVisible(FItemIndex);
end;

procedure TSimbaPackageVersionList.DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean);
var
  Pad: Integer;
begin
  ACanvas.Brush.Style := bsSolid;
  if ASelected then
    ACanvas.Brush.Color := SimbaComponentTheme.ColorActive
  else if (Index = FHover) then
    ACanvas.Brush.Color := SimbaComponentTheme.ColorRaised
  else
    ACanvas.Brush.Color := Color;
  ACanvas.FillRect(R);
  ACanvas.Brush.Style := bsClear;

  Pad := Scale96ToFont(PADDING);
  ACanvas.Font.Color := SimbaComponentTheme.ColorFont;
  DrawLine(ACanvas, R.Left + Pad, R.Top + Pad div 2, R.Right - Pad, R.Height - Pad, FCaptions[Index]);
end;

procedure TSimbaPackageVersionList.SetHover(Value: Integer);
begin
  if (Value = FHover) then
    Exit;

  FHover := Value;
  Invalidate();
end;

// the outline over the rows' edges
procedure TSimbaPackageVersionList.Paint;
begin
  inherited Paint();

  Canvas.Brush.Style := bsClear;
  Canvas.Pen.Color := SimbaComponentTheme.ColorControl;
  Canvas.Pen.Width := 1;
  Canvas.Rectangle(ClientRect);
end;

procedure TSimbaPackageVersionList.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseMove(Shift, X, Y);

  SetHover(ItemAt(X, Y));
end;

procedure TSimbaPackageVersionList.MouseLeave;
begin
  inherited MouseLeave();

  SetHover(-1);
end;

// the rows move under a still mouse
function TSimbaPackageVersionList.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
begin
  Result := inherited DoMouseWheel(Shift, WheelDelta, MousePos);

  MousePos := ScreenToClient(Mouse.CursorPos);
  SetHover(ItemAt(MousePos.X, MousePos.Y));
end;

constructor TSimbaPackageVersionList.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FHover := -1;
  FScrollBar.BorderSpacing.Around := 1; // inside the outline
end;

function TSimbaPackageVersionList.RowHeight: Integer;
begin
  Result := TextHeight() + Scale96ToFont(PADDING);
end;

procedure TSimbaPackageVersionList.SetCaptions(const Captions: TStringArray);
begin
  FItemIndex := -1;
  FCaptions := Captions;
  FHover := -1;
  Count := Length(FCaptions);
end;

procedure TSimbaPackageInstallLog.DrawItem(Index: Integer; ACanvas: TCanvas; R: TRect; ASelected: Boolean);
var
  Pad: Integer;
begin
  Pad := Scale96ToFont(PADDING);
  if FErrors[Index] then
    ACanvas.Font.Color := COLOR_ERROR
  else
    ACanvas.Font.Color := SimbaComponentTheme.ColorFontHint;
  DrawLine(ACanvas, R.Left + Pad div 2, R.Top + Pad div 4, R.Right - Pad div 2, R.Height - Pad div 2, FLines[Index]);
end;

procedure TSimbaPackageInstallLog.Add(Line: String; IsError: Boolean);
begin
  FLines += [Line];
  FErrors += [IsError];
  Count := Length(FLines);
  MakeVisible(Count - 1);
end;

function TSimbaPackageInstallLog.RowHeight: Integer;
begin
  Result := TextHeight() + Scale96ToFont(PADDING) div 2;
end;

end.
