{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  A label that is a hyperlink.
}
unit simba.component_linklabel;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics, StdCtrls,
  simba.base;

const
  COLOR_LINK       = $FFA658; // github's link blue, #58A6FF
  COLOR_LINK_HOVER = $FFC98C; // lighter, #8CC9FF

type
  // Link blue, lighter and underlined with a hand cursor under the mouse; a click opens URL.
  // Without a URL it is plain text.
  TSimbaLinkLabel = class(TLabel)
  protected
    FURL: String;
    FPlain: Boolean;

    procedure MouseEnter; override;
    procedure MouseLeave; override;
    procedure SetURL(const Value: String);
    procedure SetPlain(Value: Boolean);
  public
    constructor Create(AOwner: TComponent); override;

    procedure Click; override;

    property URL: String read FURL write SetURL;
    // the theme's font colour always, underlined under the mouse; else link blue
    property Plain: Boolean read FPlain write SetPlain;
  end;

implementation

uses
  simba.nativeinterface,
  simba.component_theme;

procedure TSimbaLinkLabel.MouseEnter;
begin
  inherited MouseEnter();

  if (FURL = '') then
    Exit;
  if not FPlain then
    Font.Color := COLOR_LINK_HOVER;
  Font.Style := Font.Style + [fsUnderline];
end;

procedure TSimbaLinkLabel.MouseLeave;
begin
  inherited MouseLeave();

  if (FURL = '') then
    Exit;
  if not FPlain then
    Font.Color := COLOR_LINK;
  Font.Style := Font.Style - [fsUnderline];
end;

procedure TSimbaLinkLabel.SetURL(const Value: String);
begin
  FURL := Value;

  Font.Style := Font.Style - [fsUnderline];
  if (FURL <> '') and not FPlain then
    Font.Color := COLOR_LINK
  else
    Font.Color := SimbaComponentTheme.ColorFont;
  if (FURL <> '') then
    Cursor := crHandPoint
  else
    Cursor := crDefault;
end;

procedure TSimbaLinkLabel.SetPlain(Value: Boolean);
begin
  FPlain := Value;
  SetURL(FURL);
end;

constructor TSimbaLinkLabel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  SetURL('');
end;

procedure TSimbaLinkLabel.Click;
begin
  inherited Click();

  if (FURL <> '') then
    SimbaNativeInterface.OpenURL(FURL);
end;

end.
