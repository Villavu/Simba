{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Custom drawn dialogs to replace MessageDlg, ShowMessage etc
}
unit simba.dialog;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base;

type
  {$PUSH}
  {$SCOPEDENUMS ON}
  ESimbaDialogIcon = (NONE, ERROR, WARNING, INFO);
  ESimbaDialogButton = (YES, NO, OK, CANCEL, ABORT, RETRY, IGNORE, ALL, NO_TO_ALL, YES_TO_ALL, CLOSE);
  ESimbaDialogButtons = set of ESimbaDialogButton;
  {$POP}

  function ShowDialog(Icon: ESimbaDialogIcon; Buttons: ESimbaDialogButtons; Title, Msg: String): ESimbaDialogButton;

  function ShowQuestionDialog(Title: String; Question: String; Args: array of const): ESimbaDialogButton; overload;
  function ShowQuestionDialog(Title: String; Question: TStringArray; Args: array of const): ESimbaDialogButton; overload;

  procedure ShowErrorDialog(Title: String; Err: String; Args: array of const); overload;
  procedure ShowErrorDialog(Title: String; Err: TStringArray; Args: array of const); overload;

  // Not custom drawn, just wraps TSaveDialog
  function ShowSaveDialog(InitialDir, DefaultExt, Filter: String): String;

implementation

uses
  Controls,
  Forms,
  StdCtrls,
  ExtCtrls,
  DialogRes,
  Dialogs,
  LCLType,
  simba.component_theme,
  simba.component_button;

type
  // As wide as the message wrapped to half the monitor.
  TSimbaDialog = class(TForm)
  private type
    TLabelProtectedAccess = class(TLabel);
  private const
    ButtonTexts: array[ESimbaDialogButton] of String = ('Yes', 'No', 'OK', 'Cancel', 'Abort', 'Retry', 'Ignore', 'All', 'No to all', 'Yes to all', 'Close');
    ButtonIcons: array[ESimbaDialogIcon] of Integer = (0, idDialogError, idDialogWarning, idDialogInfo);
    // at 96 DPI
    SPACING = 15;
    BUTTON_SPACING = 5;
    BUTTON_PADDING = 17;
  private
    FIcon: TImage;
    FMessageLabel: TLabel;
    FButtonPanel: TPanel;

    procedure DoButtonClick(Sender: TObject);
  protected
    procedure CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer; WithThemeSpace: Boolean); override;
    // Escape closes, as the title bar's X does
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
  public
    // the button clicked; CLOSE if closed without one
    DialogResult: ESimbaDialogButton;

    constructor Create(AIcon: ESimbaDialogIcon; AButtons: ESimbaDialogButtons; ATitle, AMessage: String); reintroduce;
  end;

procedure TSimbaDialog.DoButtonClick(Sender: TObject);
begin
  DialogResult := ESimbaDialogButton(TSimbaButton(Sender).Tag);
  Close();
end;

// Worked out rather than read from the controls' bounds, which aren't laid out yet. Anchored
// siblings share the larger of their spacings, so the icon and message have one gap between them.
procedure TSimbaDialog.CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer; WithThemeSpace: Boolean);
var
  TextWidth, TextHeight, ButtonsWidth, W, H, I: Integer;
begin
  inherited CalculatePreferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);

  TextWidth := 0;
  TextHeight := 0;
  TLabelProtectedAccess(FMessageLabel).CalculateSize(Monitor.Width div 2, TextWidth, TextHeight);
  TextWidth += FMessageLabel.BorderSpacing.Around * 2;
  if FIcon.Visible then
    TextWidth += FIcon.Width + FIcon.BorderSpacing.Around;

  ButtonsWidth := 0;
  for I := 0 to FButtonPanel.ControlCount - 1 do
  begin
    W := 0;
    H := 0;
    FButtonPanel.Controls[I].GetPreferredSize(W, H);
    ButtonsWidth += W + FButtonPanel.Controls[I].BorderSpacing.Around * 2;
  end;

  PreferredWidth := Max(TextWidth, ButtonsWidth);
end;

procedure TSimbaDialog.KeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited KeyDown(Key, Shift);

  if (Key = VK_ESCAPE) then
  begin
    Key := 0;
    Close();
  end;
end;

constructor TSimbaDialog.Create(AIcon: ESimbaDialogIcon; AButtons: ESimbaDialogButtons; ATitle, AMessage: String);
var
  MainPanel: TPanel;
  ButtonType: ESimbaDialogButton;
  Button: TSimbaButton;
begin
  CreateNew(Application);

  DialogResult := ESimbaDialogButton.CLOSE;

  Caption := ATitle;
  BorderStyle := bsDialog;
  Position := poScreenCenter;
  KeyPreview := True;
  Constraints.MinWidth := Scale96ToScreen(200);
  Constraints.MinHeight := Scale96ToScreen(100);
  AutoSize := True;

  MainPanel := TPanel.Create(Self);
  MainPanel.Parent := Self;
  MainPanel.Align := alClient;
  MainPanel.Color := SimbaComponentTheme.ColorBackground;
  MainPanel.AutoSize := True;
  MainPanel.BevelOuter := bvNone;

  FIcon := TImage.Create(Self);
  FIcon.Parent := MainPanel;
  FIcon.AutoSize := True;
  FIcon.BorderSpacing.Around := Scale96ToScreen(SPACING);
  if (AIcon = ESimbaDialogIcon.NONE) then
    FIcon.Visible := False
  else
    DialogGlyphs.ResolutionForPPI[32, Font.PixelsPerInch, 1].GetBitmap(DialogGlyphs.DialogIcon[ButtonIcons[AIcon]], FIcon.Picture.Bitmap); // 32 at 96 DPI

  // right of the icon, or of the panel's edge while it is hidden; both centered down the panel
  FMessageLabel := TLabel.Create(Self);
  FMessageLabel.Parent := MainPanel;
  FMessageLabel.Anchors := [akLeft, akTop, akRight];
  FMessageLabel.AnchorSide[akLeft].Control := FIcon;
  FMessageLabel.AnchorSide[akLeft].Side := asrRight;
  FMessageLabel.AnchorSide[akRight].Control := MainPanel;
  FMessageLabel.AnchorSide[akRight].Side := asrRight;
  FMessageLabel.AnchorSide[akTop].Control := MainPanel;
  FMessageLabel.AnchorSide[akTop].Side := asrCenter;
  FMessageLabel.Font.Color := SimbaComponentTheme.ColorFont;
  FMessageLabel.WordWrap := True;
  FMessageLabel.BorderSpacing.Around := Scale96ToScreen(SPACING);
  FMessageLabel.Caption := AMessage;

  FIcon.Anchors := [akLeft, akTop];
  FIcon.AnchorSide[akLeft].Control := MainPanel;
  FIcon.AnchorSide[akLeft].Side := asrLeft;
  FIcon.AnchorSide[akTop].Control := FMessageLabel;
  FIcon.AnchorSide[akTop].Side := asrCenter;

  FButtonPanel := TPanel.Create(Self);
  FButtonPanel.Parent := Self;
  FButtonPanel.Align := alBottom;
  FButtonPanel.Color := SimbaComponentTheme.ColorFrame;
  FButtonPanel.AutoSize := True;
  FButtonPanel.BevelOuter := bvNone;

  for ButtonType in AButtons do
  begin
    Button := TSimbaButton.Create(Self);
    Button.Parent := FButtonPanel;
    Button.Caption := ButtonTexts[ButtonType];
    Button.XPadding := BUTTON_PADDING;
    Button.AutoSize := True;
    Button.Align := alRight;
    Button.BorderSpacing.Around := Scale96ToScreen(BUTTON_SPACING);
    Button.Tag := Ord(ButtonType);
    Button.OnClick := @DoButtonClick;
  end;
end;

function ShowDialog(Icon: ESimbaDialogIcon; Buttons: ESimbaDialogButtons; Title, Msg: String): ESimbaDialogButton;
var
  Dialog: TSimbaDialog;
begin
  Dialog := TSimbaDialog.Create(Icon, Buttons, Title, Msg);
  try
    Dialog.ShowModal();

    Result := Dialog.DialogResult;
  finally
    Dialog.Free();
  end;
end;

function ShowQuestionDialog(Title: String; Question: String; Args: array of const): ESimbaDialogButton;
begin
  Result := ShowDialog(ESimbaDialogIcon.INFO, [ESimbaDialogButton.YES, ESimbaDialogButton.NO, ESimbaDialogButton.CANCEL], Title, Question.Format(Args));
end;

function ShowQuestionDialog(Title: String; Question: TStringArray; Args: array of const): ESimbaDialogButton;
begin
  Result := ShowQuestionDialog(Title, ''.Join(LineEnding, Question), Args);
end;

procedure ShowErrorDialog(Title: String; Err: String; Args: array of const);
begin
  ShowDialog(ESimbaDialogIcon.ERROR, [ESimbaDialogButton.OK], Title, Err.Format(Args));
end;

procedure ShowErrorDialog(Title: String; Err: TStringArray; Args: array of const);
begin
  ShowErrorDialog(Title, ''.Join(LineEnding, Err), Args);
end;

function ShowSaveDialog(InitialDir: String; DefaultExt: String; Filter: String): String;
var
  Dialog: TSaveDialog;
begin
  Result := '';

  Dialog := TSaveDialog.Create(nil);
  try
    Dialog.Filter := Filter;
    Dialog.DefaultExt := DefaultExt; // added before the overwrite prompt checks the name
    Dialog.Options := Dialog.Options + [ofOverwritePrompt];
    Dialog.InitialDir := IfThen(InitialDir = '', Application.Location, InitialDir);
    if Dialog.Execute() then
    begin
      Result := Dialog.FileName;
      if (DefaultExt <> '') and (ExtractFileExt(Result) = '') then
        Result := ChangeFileExt(Result, DefaultExt);
    end;
  finally
    Dialog.Free();
  end;
end;

end.

