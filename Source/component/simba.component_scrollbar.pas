{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_scrollbar;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics,
  ATScrollBar, simba.base, simba.settings;

type
  TSimbaScrollBar = class(TATScrollBar)
  protected
    FOnSizeChange: TNotifyEvent;

    procedure DoSettingChange_ScrollBarSize(Setting: TSimbaSetting);
    procedure DoSettingChange_ScrollBarArrowSize(Setting: TSimbaSetting);
    procedure DoOwnerDraw(Sender: TObject; AType: TATScrollbarElemType; ACanvas: TCanvas; const ARect, ARect2: TRect; var ACanDraw: Boolean);
  public
    constructor Create(AOwner: TComponent); override;

    // after the scroll bar size setting has resized the bar, so its owner can lay out again
    property OnSizeChange: TNotifyEvent read FOnSizeChange write FOnSizeChange;
  end;

implementation

uses
  Math,
  ATCanvasPrimitives;

// an antialiased triangle pointing Dir, in the middle of R, over Back
procedure PaintArrowSmooth(Canvas: TCanvas; const R: TRect; Dir: TATScrollbarElemType; Color, Back: TColor);
var
  H, CX, CY, DX, DY, A, V, Cover: Double;
  X, Y: Integer;
begin
  H := Min(R.Width, R.Height) * 0.128;
  CX := (R.Left + R.Right) / 2 - 0.5;
  CY := (R.Top + R.Bottom) / 2 - 0.5;
  for Y := R.Top to R.Bottom - 1 do
    for X := R.Left to R.Right - 1 do
    begin
      DX := X - CX;
      DY := Y - CY;
      case Dir of
        aseArrowUp:
          begin
            A := -DY;
            V := Abs(DX);
          end;
        aseArrowDown:
          begin
            A := DY;
            V := Abs(DX);
          end;
        aseArrowLeft:
          begin
            A := -DX;
            V := Abs(DY);
          end;
      else
        begin
          A := DX;
          V := Abs(DY);
        end;
      end;
      A := A - H * 0.06;
      // how far inside the triangle the pixel is
      Cover := Min(A + H, 0.664 * (H - A) - 0.747 * V) + H * 0.16 + 0.5;
      if (Cover > 0) then
        Canvas.Pixels[X, Y] := ColorBlend(Color, Back, Round(Min(Cover, 1) * 255));
    end;
end;

// Theme is shared by every bar: each bar's handler writes it and resizes itself
procedure TSimbaScrollBar.DoSettingChange_ScrollBarSize(Setting: TSimbaSetting);
begin
  Theme^.InitialSize := Scale96ToScreen(Setting.Value);

  Update();
  if Assigned(FOnSizeChange) then
    FOnSizeChange(Self);
end;

procedure TSimbaScrollBar.DoSettingChange_ScrollBarArrowSize(Setting: TSimbaSetting);
begin
  Theme^.ArrowSize := Scale96ToScreen(Setting.Value);

  Update();
end;

procedure TSimbaScrollBar.DoOwnerDraw(Sender: TObject; AType: TATScrollbarElemType; ACanvas: TCanvas; const ARect, ARect2: TRect; var ACanDraw: Boolean);
var
  Back, Glyph: TColor;
begin
  if not (AType in [aseArrowUp, aseArrowDown, aseArrowLeft, aseArrowRight]) then
    Exit;

  Back := ColorToRGB(Theme^.ColorArrowFill);
  if MouseInClient and ARect.Contains(ScreenToClient(Mouse.CursorPos)) then
    Glyph := ColorBlend(ColorToRGB(Theme^.ColorArrowSignOver), Back, 124) // halfway: hover brightens it a step
  else
    Glyph := ColorToRGB(Theme^.ColorArrowSign);

  ACanvas.Brush.Color := Back;
  ACanvas.FillRect(ARect);
  PaintArrowSmooth(ACanvas, ARect, AType, Glyph, Back);

  ACanDraw := False;
end;

constructor TSimbaScrollBar.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  OnOwnerDraw := @DoOwnerDraw;

  SimbaSettings.RegisterChangeHandler(Self, SimbaSettings.General.ScrollBarSize, @DoSettingChange_ScrollBarSize, True);
  SimbaSettings.RegisterChangeHandler(Self, SimbaSettings.General.ScrollBarArrowSize, @DoSettingChange_ScrollBarArrowSize, True);
end;

end.

