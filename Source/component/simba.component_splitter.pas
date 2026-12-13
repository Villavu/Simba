{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Custom drawn splitter, width is forced and not customizable
}
unit simba.component_splitter;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, ExtCtrls, Graphics,
  simba.base;

type
  TSimbaSplitter = class(TSplitter)
  protected
    FAlwaysShow: Boolean;

    procedure Paint; override;
    procedure ChangeBounds(ALeft, ATop, AWidth, AHeight: Integer; KeepBase: Boolean); override;
    procedure SetResizeAnchor(const AValue: TAnchorKind); override;
  public
    constructor Create(TheOwner: TComponent); override;

    // the bar always drawn (no hover highlight)
    property AlwaysShow: Boolean read FAlwaysShow write FAlwaysShow;
  end;

procedure PaintSplitterHover(Canvas: TCanvas; const R: TRect);
function SplitterInset(PPI: Integer): Integer;
function SplitterThickness(PPI: Integer): Integer;

implementation

uses
  Math,
  simba.component_theme;

function SplitterScale(PPI: Integer): Integer;
begin
  Result := Max(1, Round(PPI / 96));
end;

function SplitterInset(PPI: Integer): Integer;
begin
  Result := 2 * SplitterScale(PPI);
end;

function SplitterThickness(PPI: Integer): Integer;
begin
  Result := 7 * SplitterScale(PPI);
end;

procedure PaintSplitterHover(Canvas: TCanvas; const R: TRect);
begin
  Canvas.Brush.Color := SimbaComponentTheme.ColorActive;
  Canvas.FillRect(R);
end;

procedure TSimbaSplitter.Paint;
var
  Inset: Integer;
begin
  Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);

  Inset := SplitterInset(Font.PixelsPerInch);
  if FAlwaysShow then
  begin
    Canvas.Brush.Color := SimbaComponentTheme.ColorControl;
    Canvas.FillRect(Inset, Inset, Width - Inset, Height - Inset);
  end
  else if MouseInClient then
    PaintSplitterHover(Canvas, Rect(Inset, Inset, Width - Inset, Height - Inset));
end;

procedure TSimbaSplitter.ChangeBounds(ALeft, ATop, AWidth, AHeight: Integer; KeepBase: Boolean);
begin
  if (ResizeAnchor in [akLeft, akRight]) then
    AWidth := SplitterThickness(Font.PixelsPerInch)
  else
    AHeight := SplitterThickness(Font.PixelsPerInch);

  inherited ChangeBounds(ALeft, ATop, AWidth, AHeight, KeepBase);
end;

procedure TSimbaSplitter.SetResizeAnchor(const AValue: TAnchorKind);
begin
  inherited SetResizeAnchor(AValue);

  SetBounds(Left, Top, Width, Height);
end;

constructor TSimbaSplitter.Create(TheOwner: TComponent);
begin
  inherited Create(TheOwner);

  Width := SplitterThickness(Font.PixelsPerInch);
  Height := SplitterThickness(Font.PixelsPerInch);
  Color := SimbaComponentTheme.ColorFrame;
end;

end.

