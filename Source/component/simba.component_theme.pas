{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_theme;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Graphics,
  simba.base;

type
  TSimbaComponentTheme = class(TObject)
  private
    {$IFDEF WINDOWS}
    procedure DoFormAdded(Sender: TObject; Form: TCustomForm);
    procedure DoWindowsFrameColoring(Sender: TObject);
    {$ENDIF}

    function GetScrollBarArrowSize: Integer;
    function GetScrollBarSize: Integer;
  public
    ColorBackground: TColor;
    ColorFrame: TColor;
    ColorActive: TColor;
    ColorControl: TColor;
    ColorRaised: TColor;

    ColorFont: TColor;
    ColorFontHint: TColor;

    property ScrollBarSize: Integer read GetScrollBarSize;
    property ScrollBarArrowSize: Integer read GetScrollBarArrowSize;

    // Font's colour, or ColorFont when that is clDefault
    function FontColor(Font: TFont): TColor;

    constructor Create;
    destructor Destroy; override;
  end;

var
  SimbaComponentTheme: TSimbaComponentTheme;

implementation

uses
  {$IFDEF WINDOWS}
  DwmApi,
  {$ENDIF}
  ATScrollBar,
  LCLType,
  simba.initializations;

{$IFDEF WINDOWS}
procedure TSimbaComponentTheme.DoFormAdded(Sender: TObject; Form: TCustomForm);
begin
  // seems to need applying everytime a window is made visible
  Form.AddHandlerOnVisibleChanged(@DoWindowsFrameColoring);
end;

procedure TSimbaComponentTheme.DoWindowsFrameColoring(Sender: TObject);
const
  DWMWA_CAPTION_COLOR = 35;
begin
  if (not TCustomForm(Sender).Visible) then
    Exit;

  // DWMWA_CAPTION_COLOR (Sadly need windows 11)
  if (Win32BuildNumber >= 22000) and Assigned(DwmSetWindowAttribute) then
    DwmSetWindowAttribute(TCustomForm(Sender).Handle, DWMWA_CAPTION_COLOR, @ColorFrame, SizeOf(TColor));
end;
{$ENDIF}

function TSimbaComponentTheme.GetScrollBarArrowSize: Integer;
begin
  Result := ATScrollbarTheme.ArrowSize;
end;

function TSimbaComponentTheme.GetScrollBarSize: Integer;
begin
  Result := ATScrollbarTheme.InitialSize;
end;

function TSimbaComponentTheme.FontColor(Font: TFont): TColor;
begin
  if (Font.Color = clDefault) then
    Result := ColorFont
  else
    Result := Font.Color;
end;

constructor TSimbaComponentTheme.Create;
begin
  ColorFrame := $1F1F1F;
  ColorBackground := $191919;
  ColorActive := $76482E; // $854F31 blended 15% toward ColorFrame
  ColorControl := $404040;
  ColorRaised := $2E2E2E;
  ColorFontHint := $9E9E9E;
  ColorFont := $EFEFEF;

  with ATScrollbarTheme do
  begin
    InitialSize := 12;
    ThumbMinSize := 60;
    ThumbRoundedRect := False;
    DirectJumpOnClickPageUpDown := True;

    ColorCorner := ColorFrame;
    ColorBG := ColorFrame;
    ColorThumbBorder := ColorRaised;
    ColorThumbFill := ColorRaised;
    ColorThumbFillOver := ColorRaised;
    ColorThumbFillPressed := ColorRaised;
    ColorThumbDecor := ColorRaised;
    ColorArrowFill := ColorFrame;
    ColorArrowBorder := ColorFrame;
    ColorArrowSign := ColorControl;
    ColorArrowSignOver := ColorFontHint;
    ColorArrowFillOver := ColorFrame;
    ColorArrowFillPressed := ColorFrame;
  end;

  {$IFDEF WINDOWS}
  Screen.AddHandlerFormAdded(@Self.DoFormAdded);
  {$ENDIF}
end;

destructor TSimbaComponentTheme.Destroy;
{$IFDEF WINDOWS}
var
  I: Integer;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  if Assigned(Screen) then
  begin
    Screen.RemoveHandlerFormAdded(@Self.DoFormAdded);
    for I := 0 to Screen.CustomFormCount - 1 do
      Screen.CustomForms[I].RemoveHandlerOnVisibleChanged(@Self.DoWindowsFrameColoring);
  end;
  {$ENDIF}

  inherited Destroy();
end;

procedure DoCreate;
begin
  SimbaComponentTheme := TSimbaComponentTheme.Create();
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaComponentTheme);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.CREATE, @DoCreate, 'SimbaComponentTheme', 20); // Priority 20 = init before settings
  SimbaInitialization_Add(ESimbaInit.DESTROY, @DoDestroy, 'SimbaComponentTheme', -20); // Priority -20 = finalize after settings

end.

