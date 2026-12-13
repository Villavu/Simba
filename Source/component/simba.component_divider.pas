unit simba.component_divider;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls,
  simba.base;

type
  // a thin rounded bar
  TSimbaDivider = class(TCustomControl)
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
  end;

implementation

uses
  ATCanvasPrimitives,
  simba.component_theme;

procedure TSimbaDivider.Paint;
begin
  // csOpaque: all of it is painted here
  Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);

  CanvasPaintRoundedCorners(Canvas, ClientRect, [acckLeftTop, acckRightTop, acckLeftBottom, acckRightBottom], Parent.GetRGBColorResolvingParent(), Color, Color);
end;

constructor TSimbaDivider.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  ControlStyle := ControlStyle + [csOpaque, csNoFocus];

  Height := Scale96ToScreen(4);
  Color := SimbaComponentTheme.ColorControl;
end;

end.

