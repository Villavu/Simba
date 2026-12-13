{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_buttonpanel;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Forms, ExtCtrls,
  simba.base, simba.component_button;

type
  TSimbaButtonPanel = class(TCustomControl)
  protected
    FButtonsContainer: TFlowPanel;
    FButtonOk: TSimbaButton;
    FButtonCancel: TSimbaButton;
    FButtonClose: TSimbaButton;

    FCloseOnCancel: Boolean;
    FCloseOnOk: Boolean;

    procedure SetParent(NewParent: TWinControl); override;
  public
    constructor Create(AOwner: TComponent); override;

    function AddButton: TSimbaButton;

    property ButtonOk: TSimbaButton read FButtonOk;
    property ButtonCancel: TSimbaButton read FButtonCancel;
    property ButtonClose: TSimbaButton read FButtonClose;

    // default True. False leaves a modal form open, ModalResult unset
    property CloseOnCancel: Boolean read FCloseOnCancel write FCloseOnCancel;
    property CloseOnOk: Boolean read FCloseOnOk write FCloseOnOk;
  end;

implementation

uses
  simba.component_theme;

type
  TButtonPanelButton = class(TSimbaButton)
  protected
    // sets ModalResult only if DoClose: setting it closes a modal form
    procedure CloseForm(Form: TCustomForm; AModalResult: TModalResult; DoClose: Boolean);
  public
    ButtonPanel: TSimbaButtonPanel;

    procedure Click; override;
  end;

procedure TButtonPanelButton.CloseForm(Form: TCustomForm; AModalResult: TModalResult; DoClose: Boolean);
begin
  if (fsModal in Form.FormState) then
  begin
    if DoClose then
      Form.ModalResult := AModalResult; // Close would make it mrCancel
  end else
  begin
    Form.ModalResult := AModalResult;
    if DoClose then
      Form.Close();
  end;
end;

procedure TButtonPanelButton.Click;
var
  Form: TCustomForm;
begin
  Form := GetTopFormSkipNonDocked(Self);

  if Assigned(Form) then
  begin
    if (Self = ButtonPanel.FButtonOk) then
      CloseForm(Form, mrOk, ButtonPanel.CloseOnOk)
    else
    if (Self = ButtonPanel.FButtonCancel) then
      CloseForm(Form, mrCancel, ButtonPanel.CloseOnCancel)
    else
    if (Self = ButtonPanel.FButtonClose) then
      CloseForm(Form, mrClose, True);
  end;

  inherited Click();
end;

procedure TSimbaButtonPanel.SetParent(NewParent: TWinControl);
begin
  inherited SetParent(NewParent);

  Align := alBottom;
end;

constructor TSimbaButtonPanel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FCloseOnOk := True;
  FCloseOnCancel := True;

  FButtonsContainer := TFlowPanel.Create(Self);
  FButtonsContainer.Parent := Self;
  FButtonsContainer.AutoSize := True;
  FButtonsContainer.Align := alClient;
  FButtonsContainer.BorderStyle := bsNone;
  FButtonsContainer.BevelOuter := bvNone;
  FButtonsContainer.FlowStyle := fsRightLeftTopBottom;

  FButtonCancel := AddButton();
  FButtonCancel.Caption := 'Cancel';
  FButtonCancel.Image := ESimbaButtonImage.CLOSE;

  FButtonOk := AddButton();
  FButtonOk.Caption := 'Ok';
  FButtonOk.Image := ESimbaButtonImage.OK;

  FButtonClose := AddButton();
  FButtonClose.Caption := 'Close';
  FButtonClose.Visible := False;

  Color := SimbaComponentTheme.ColorFrame;
  AutoSize := True;
end;

function TSimbaButtonPanel.AddButton: TSimbaButton;
begin
  Result := TButtonPanelButton.Create(Self);
  Result.Parent := FButtonsContainer;
  Result.BorderSpacing.Around := 5;

  TButtonPanelButton(Result).ButtonPanel := Self;
end;

end.

