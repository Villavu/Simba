{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Installs a package's version where the user picks, and shows the progress.
}
unit simba.form_packageinstall;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, ExtCtrls, StdCtrls, Graphics,
  simba.base,
  simba.ide_package_manager,
  simba.ide_package_components,
  simba.component_button,
  simba.component_buttonpanel,
  simba.component_edit;

type
  // It can't close while installing: the install calls back into it.
  TSimbaPackageInstallForm = class(TForm)
  protected
    FPackage: TSimbaPackage;
    FVersion: String;
    FInstalling: Boolean;
    FInstalled: Boolean;

    FContent: TPanel;
    FPathEdit: TSimbaEdit;
    FBrowseButton: TSimbaButton;
    FLog: TSimbaPackageInstallLog;
    FButtons: TSimbaButtonPanel;

    procedure SetInstalling(Value: Boolean);
    // Path's text, against Simba's directory when relative
    function GetPath: String;

    procedure DoBrowseClick(Sender: TObject);
    procedure DoInstallClick(Sender: TObject);
    procedure DoInstallLog(Sender: TObject; Line: String);
    procedure DoInstallDone(Sender: TObject; Error: String);

    procedure DoShow; override;
  public
    // Version: a tag's name, else a branch's
    constructor Create(Package: TSimbaPackage; Version: String); reintroduce;

    function CloseQuery: Boolean; override;

    // modal; True once the package is installed
    class function Execute(Package: TSimbaPackage; Version: String): Boolean;
  end;

implementation

uses
  Dialogs, LazFileUtils,
  simba.env,
  simba.fs,
  simba.git,
  simba.dialog,
  simba.component_theme;

const
  LOG_ROWS = 4;

procedure TSimbaPackageInstallForm.SetInstalling(Value: Boolean);
begin
  FInstalling := Value;
  FPathEdit.Enabled := not Value;
  FBrowseButton.Enabled := not Value;
  FButtons.ButtonOk.Enabled := not Value;
  FButtons.ButtonCancel.Enabled := not Value;
end;

function TSimbaPackageInstallForm.GetPath: String;
begin
  Result := Trim(FPathEdit.Text);
  if (Result = '') then
    Exit;
  if not FilenameIsAbsolute(Result) then
    Result := TSimbaPath.PathJoin([SimbaEnv.SimbaPath, Result]);
  // resolves "..", so it can't leave Simba's directory unseen
  Result := TSimbaPath.PathExcludeTrailingSep(ExpandFileName(Result));
end;

procedure TSimbaPackageInstallForm.DoBrowseClick(Sender: TObject);
var
  Dir: String;
begin
  if SelectDirectory('Install to', TSimbaPath.PathExtractDir(GetPath()), Dir) then
    FPathEdit.Text := TSimbaPath.PathJoin([Dir, Copy(FPackage.Name, Pos('/', FPackage.Name) + 1)]);
end;

procedure TSimbaPackageInstallForm.DoInstallClick(Sender: TObject);
var
  Path: String;
begin
  if FInstalling then
    Exit;

  Path := GetPath();

  // files the package has are overwritten, which is expected only of an old install
  if TSimbaDir.DirExists(Path) and not TSimbaDir.DirIsEmpty(Path) and not SameFileName(Path, TSimbaPath.PathExcludeTrailingSep(FPackage.InstalledPath)) then
    if ShowQuestionDialog('Install Package', '"%s" is not empty: files in it that the package also has will be overwritten. Continue?', [Path]) <> ESimbaDialogButton.YES then
      Exit;

  SetInstalling(True);
  SimbaPackageManager.Install(FPackage, FVersion, Path, @DoInstallLog, @DoInstallDone);
end;

procedure TSimbaPackageInstallForm.DoInstallLog(Sender: TObject; Line: String);
begin
  FLog.Add(Line);
end;

procedure TSimbaPackageInstallForm.DoInstallDone(Sender: TObject; Error: String);
begin
  SetInstalling(False);

  if (Error <> '') then
  begin
    FLog.Add('Failed: ' + Error, True);
    Exit;
  end;

  FInstalled := True;
  FLog.Add('Installed %s %s'.Format([FPackage.Name, FVersion]));
  FPathEdit.Enabled := False;
  FBrowseButton.Enabled := False;
  FButtons.ButtonOk.Visible := False;
  FButtons.ButtonCancel.Visible := False;
  FButtons.ButtonClose.Visible := True;
end;

// as tall as the content, once it has its size
procedure TSimbaPackageInstallForm.DoShow;
begin
  inherited DoShow();

  ClientHeight := FContent.Top + FContent.Height + FContent.BorderSpacing.Around + FButtons.Height;
end;

constructor TSimbaPackageInstallForm.Create(Package: TSimbaPackage; Version: String);
  procedure AddHeading(const ACaption: String);
  begin
    with TLabel.Create(Self) do
    begin
      Parent := FContent;
      Align := alTop;
      Caption := ACaption;
      Font.Color := SimbaComponentTheme.ColorFontHint;
      BorderSpacing.Top := 6;
      BorderSpacing.Bottom := 4;
    end;
  end;

var
  Title, VersionLabel: TLabel;
  Row: TPanel;
  Ref: TGitRef;
begin
  inherited CreateNew(nil);

  FPackage := Package;
  FVersion := Version;

  Caption := 'Install Package';
  Position := poMainFormCenter;
  BorderStyle := bsSingle;
  BorderIcons := [biSystemMenu];
  Width := Scale96ToScreen(500);
  Color := SimbaComponentTheme.ColorFrame;
  Font.Color := SimbaComponentTheme.ColorFont;

  FButtons := TSimbaButtonPanel.Create(Self);
  FButtons.Parent := Self;
  FButtons.ButtonOk.Caption := 'Install';
  FButtons.ButtonOk.OnClick := @DoInstallClick;
  FButtons.CloseOnOk := False;

  FContent := TPanel.Create(Self);
  FContent.Parent := Self;
  FContent.Align := alTop;
  FContent.AutoSize := True;
  FContent.BevelOuter := bvNone;
  FContent.ParentColor := True;
  FContent.BorderSpacing.Around := 10;

  // Built bottom to top, as a control newly set alTop goes above its siblings (its Top is 0, which
  // sorts first).

  FLog := TSimbaPackageInstallLog.Create(Self);
  FLog.Parent := FContent;
  FLog.Align := alTop;
  FLog.Height := FLog.RowHeight() * LOG_ROWS;
  AddHeading('Log');

  Row := TPanel.Create(Self);
  Row.Parent := FContent;
  Row.Align := alTop;
  Row.BevelOuter := bvNone;
  Row.ParentColor := True;
  Row.AutoSize := True;
  FBrowseButton := TSimbaButton.Create(Self);
  FBrowseButton.Parent := Row;
  FBrowseButton.Align := alRight;
  FBrowseButton.Image := ESimbaButtonImage.SELECT_DIR;
  FBrowseButton.BorderSpacing.Left := 5;
  FBrowseButton.OnClick := @DoBrowseClick;
  FPathEdit := TSimbaEdit.Create(Self);
  FPathEdit.Parent := Row;
  FPathEdit.Align := alClient;
  FPathEdit.ColorBorder := SimbaComponentTheme.ColorControl;
  AddHeading('Destination');

  VersionLabel := TLabel.Create(Self);
  VersionLabel.Parent := FContent;
  VersionLabel.Align := alTop;
  // a branch, unless a tag has its name: what Install gets
  VersionLabel.Caption := Version + ' (branch)';
  for Ref in Package.Tags do
    if (Ref.Name = Version) then
      VersionLabel.Caption := Version;
  AddHeading('Version');

  Title := TLabel.Create(Self);
  Title.Parent := FContent;
  Title.Align := alTop;
  Title.Caption := Package.Name;
  Title.Font.Style := [fsBold];
  Title.Font.Size := 13;

  if (Package.InstalledVersion <> '') then
    FPathEdit.Text := TSimbaPath.PathExtractRelative(SimbaEnv.SimbaPath, TSimbaPath.PathExcludeTrailingSep(Package.InstalledPath))
  else
    FPathEdit.Text := TSimbaPath.PathExtractRelative(SimbaEnv.SimbaPath, TSimbaPath.PathJoin([SimbaEnv.IncludesPath, Copy(Package.Name, Pos('/', Package.Name) + 1)]));
end;

function TSimbaPackageInstallForm.CloseQuery: Boolean;
begin
  Result := (not FInstalling) and inherited CloseQuery();
end;

class function TSimbaPackageInstallForm.Execute(Package: TSimbaPackage; Version: String): Boolean;
begin
  with TSimbaPackageInstallForm.Create(Package, Version) do
  try
    ShowModal();
    Result := FInstalled;
  finally
    Free();
  end;
end;

end.
