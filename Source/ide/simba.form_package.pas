{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Lists the packages: git repositories, installed from a tag or a branch.
}
unit simba.form_package;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, ExtCtrls, StdCtrls, Menus,
  simba.base,
  simba.git,
  simba.ide_events,
  simba.ide_package_manager,
  simba.ide_package_components,
  simba.component_linklabel,
  simba.component_button;

type
  TSimbaPackageForm = class(TForm)
  protected
    FContent: TPanel;    // all but FBusyLabel
    FBusyLabel: TLabel;  // shown alone while busy
    FList: TSimbaPackageList;
    FDetails: TPanel;
    FNameLabel: TSimbaLinkLabel;
    FInfoLabel: TLabel;
    FVersions: TSimbaPackageVersionList; // FRefs; its selection is the picked version
    FInstallButton: TSimbaButton;
    FUninstallButton: TSimbaButton;
    FNotesLink: TSimbaLinkLabel;  // the picked version's page on GitHub; empty elsewhere
    FListPopup: TPopupMenu;
    FListPopupInstall: TMenuItem;
    FListPopupUninstall: TMenuItem;
    FListPopupRemove: TMenuItem;

    FRefs: TGitRefArray;  // the selected package's tags then branches
    FBusy: Boolean;
    FLoaded: Boolean;    // the manager loaded its packages since the IDE started

    // Status alone on an empty panel; '' shows the rest again
    procedure SetBusy(Status: String);
    // after the selection or installs change: the details, and the versions with the latest picked
    procedure UpdateSelected;
    procedure UpdateVersion;
    procedure Refresh;
    // after an install, uninstall or refresh: selects the first if none is
    procedure PackagesChanged;

    procedure DoRefresh(Data: PtrInt);
    procedure DoLoadProgress(Done, Total: Integer);
    procedure DoRefreshClick(Sender: TObject);
    procedure DoAddClick(Sender: TObject);
    procedure DoListSelectionChange(Sender: TObject);
    procedure DoVersionSelectionChange(Sender: TObject);
    procedure DoInstallClick(Sender: TObject);
    procedure DoUninstallClick(Sender: TObject);
    procedure DoRemoveClick(Sender: TObject);
    procedure DoListPopup(Sender: TObject);
    procedure DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);

    procedure DoShow; override;
  public
    constructor Create; reintroduce;
    destructor Destroy; override;

    function CloseQuery: Boolean; override;
  end;

var
  SimbaPackageForm: TSimbaPackageForm;

implementation

uses
  Dialogs, Graphics,
  simba.initializations,
  simba.dialog,
  simba.env,
  simba.fs,
  simba.form_packageinstall,
  simba.component_theme,
  simba.component_splitter;

const
  URL_TAG    = '%s/releases/tag/%s'; // the release's notes if one, else the tag's commit
  URL_BRANCH = '%s/tree/%s';

procedure TSimbaPackageForm.SetBusy(Status: String);
begin
  FBusy := (Status <> '');

  FBusyLabel.Caption := Status;
  FBusyLabel.Visible := FBusy;
  FContent.Visible := not FBusy;
end;

procedure TSimbaPackageForm.UpdateSelected;
var
  Package: TSimbaPackage;
  Lines, Captions, Notes: TStringArray;
  I, Installed: Integer;
begin
  Package := FList.SelectedPackage;
  FRefs := [];
  Installed := -1;

  FDetails.Visible := Package <> nil;
  if (Package <> nil) then
  begin
    FRefs := Package.Tags + Package.Branches;

    FNameLabel.Caption := Package.Name;
    FNameLabel.URL := Package.URL;

    Lines := [];
    if (Length(Package.Tags) > 0) then
      Lines += ['Latest Version: ' + FRefs[0].Name]
    else
      Lines += ['Latest Version: no releases'];
    if (Package.InstalledVersion <> '') then
      Lines += ['Installed Version: ' + Package.InstalledVersion + ' (' + TSimbaPath.PathExcludeTrailingSep(TSimbaPath.PathExtractRelative(SimbaEnv.SimbaPath, Package.InstalledPath)) + ')']
    else
      Lines += ['Installed Version: none'];
    FInfoLabel.Caption := String.Join(LineEnding, Lines);
    FUninstallButton.Visible := Package.InstalledVersion <> '';

    // by name, a tag first if a branch has the same
    for I := High(FRefs) downto 0 do
      if (FRefs[I].Name = Package.InstalledVersion) then
        Installed := I;
  end;

  SetLength(Captions, Length(FRefs));
  for I := 0 to High(FRefs) do
  begin
    Notes := [];
    if (I = 0) and (Length(Package.Tags) > 0) then
      Notes += ['latest'];
    if (I >= Length(Package.Tags)) then
      Notes += ['branch'];
    if (I = Installed) then
      Notes += ['installed'];

    Captions[I] := FRefs[I].Name;
    if (Length(Notes) > 0) then
      Captions[I] += ' (' + String.Join(', ', Notes) + ')';
  end;
  FVersions.SetCaptions(Captions);

  if (Length(Captions) > 0) then
    FVersions.ItemIndex := 0 // which calls UpdateVersion
  else
    UpdateVersion();
end;

procedure TSimbaPackageForm.UpdateVersion;
var
  Package: TSimbaPackage;
  I: Integer;
begin
  Package := FList.SelectedPackage;
  I := FVersions.ItemIndex;

  FInstallButton.Enabled := I > -1;
  // emptied, not hidden: a hidden alTop control is never placed, so it would show again at the top.
  // Other hosts' pages are elsewhere.
  if (I = -1) or not Package.URL.StartsWith('https://github.com/', False) then
  begin
    FNotesLink.Caption := '';
    FNotesLink.URL := '';
  end
  else if (I < Length(Package.Tags)) then
  begin
    FNotesLink.Caption := 'Release notes for ' + FRefs[I].Name;
    FNotesLink.URL := Format(URL_TAG, [Package.URL, FRefs[I].Name]);
  end else
  begin
    FNotesLink.Caption := 'View branch ' + FRefs[I].Name + ' on GitHub';
    FNotesLink.URL := Format(URL_BRANCH, [Package.URL, FRefs[I].Name]);
  end;
end;

// The manager never moves or unlists a package, so the rows and selection stay good while it loads.
procedure TSimbaPackageForm.Refresh;
begin
  if FBusy then
    Exit;

  SetBusy('Loading packages...');
  try
    SimbaPackageManager.Load(@DoLoadProgress);
    FLoaded := True;
  finally
    SetBusy('');
  end;

  PackagesChanged();
end;

procedure TSimbaPackageForm.PackagesChanged;
begin
  FList.Reload();
  if (FList.ItemIndex = -1) and (FList.Count > 0) then
    FList.ItemIndex := 0 // which updates the rest
  else
    UpdateSelected();
end;

// loads only the first time the form shows
procedure TSimbaPackageForm.DoRefresh(Data: PtrInt);
begin
  if FLoaded then
    PackagesChanged()
  else
    Refresh();
end;

procedure TSimbaPackageForm.DoLoadProgress(Done, Total: Integer);
begin
  SetBusy(Format('Loading packages... (%d%%)', [Done * 100 div Total]));
end;

procedure TSimbaPackageForm.DoRefreshClick(Sender: TObject);
begin
  Refresh();
end;

procedure TSimbaPackageForm.DoAddClick(Sender: TObject);
var
  URL, Error: String;
  Package: TSimbaPackage;
begin
  URL := '';
  if not InputQuery('Add Package', 'Git repository URL, or "owner/name" for GitHub, such as "Villavu/SRL-T":', URL) then
    Exit;

  SetBusy('Adding package...');
  try
    Package := SimbaPackageManager.Add(URL, Error);
  finally
    SetBusy('');
  end;

  if (Package = nil) then
  begin
    ShowErrorDialog('Add Package', ['Could not load %s', '%s'], [URL, Error]);
    Exit;
  end;

  FList.Reload();
  FList.SelectedPackage := Package;
end;

procedure TSimbaPackageForm.DoListSelectionChange(Sender: TObject);
begin
  UpdateSelected();
end;

procedure TSimbaPackageForm.DoVersionSelectionChange(Sender: TObject);
begin
  UpdateVersion();
end;

procedure TSimbaPackageForm.DoInstallClick(Sender: TObject);
var
  Package: TSimbaPackage;
  I: Integer;
begin
  Package := FList.SelectedPackage;
  I := FVersions.ItemIndex;
  if (Package = nil) or (I = -1) then
    Exit;

  if TSimbaPackageInstallForm.Execute(Package, FRefs[I].Name) then
    PackagesChanged();
end;

procedure TSimbaPackageForm.DoUninstallClick(Sender: TObject);
var
  Info: TSimbaPackage;
  Path: String;
begin
  Info := FList.SelectedPackage;
  if (Info = nil) or (Info.InstalledVersion = '') then
    Exit;

  Path := TSimbaPath.PathExcludeTrailingSep(TSimbaPath.PathExtractRelative(SimbaEnv.SimbaPath, Info.InstalledPath)).Replace('\', '/');
  if ShowDialog(ESimbaDialogIcon.WARNING, [ESimbaDialogButton.YES, ESimbaDialogButton.NO], 'Uninstall Package', 'Uninstall %s?%sThis permanently deletes the "%s" directory.'.Format([Info.Name, LineEnding + LineEnding, Path])) <> ESimbaDialogButton.YES then
    Exit;

  SimbaPackageManager.Uninstall(Info);
  PackagesChanged();
end;

procedure TSimbaPackageForm.DoRemoveClick(Sender: TObject);
var
  Package: TSimbaPackage;
begin
  Package := FList.SelectedPackage;
  if (Package = nil) or (Package.InstalledVersion <> '') then
    Exit;

  SimbaPackageManager.Remove(Package);
  PackagesChanged();
end;

// right-clicking a row selects it first
procedure TSimbaPackageForm.DoListPopup(Sender: TObject);
var
  Package: TSimbaPackage;
begin
  Package := FList.SelectedPackage;

  FListPopupInstall.Enabled := (Package <> nil) and (Package.InstalledVersion = '') and (FVersions.ItemIndex > -1);
  FListPopupUninstall.Enabled := (Package <> nil) and (Package.InstalledVersion <> '');
  FListPopupRemove.Enabled :=(Package <> nil) and (Package.InstalledVersion = '');
end;

procedure TSimbaPackageForm.DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);
begin
  case Event of
    ESimbaEvent.ACTION_PACKAGES:
      if not Visible then
        ShowModal();
  end;
end;

// queued, so the form shows first
procedure TSimbaPackageForm.DoShow;
begin
  inherited DoShow();

  Application.QueueAsyncCall(@DoRefresh, 0);
end;

constructor TSimbaPackageForm.Create;

  function AddPanel(AParent: TWinControl; AAlign: TAlign): TPanel;
  begin
    Result := TPanel.Create(Self);
    Result.Parent := AParent;
    Result.Align := AAlign;
    Result.BevelOuter := bvNone;
    Result.ParentColor := True;
  end;

  function AddRow(AParent: TWinControl; AAlign: TAlign): TPanel;
  begin
    Result := AddPanel(AParent, AAlign);
    Result.AutoSize := True;
    Result.ChildSizing.Layout := cclLeftToRightThenTopToBottom;
    Result.ChildSizing.ControlsPerLine := MaxInt;
    Result.ChildSizing.HorizontalSpacing := 5;
  end;

  function AddButton(AParent: TWinControl; const ACaption: String; OnClick: TNotifyEvent): TSimbaButton;
  begin
    Result := TSimbaButton.Create(Self);
    Result.Parent := AParent;
    Result.Caption := ACaption;
    Result.OnClick := OnClick;
  end;

  function AddMenuItem(const ACaption: String; OnClick: TNotifyEvent): TMenuItem;
  begin
    Result := TMenuItem.Create(FListPopup);
    Result.Caption := ACaption;
    Result.OnClick := OnClick;
    FListPopup.Items.Add(Result);
  end;

var
  LeftPane, LeftBar, Actions: TPanel;
  Splitter: TSimbaSplitter;
begin
  inherited CreateNew(nil);

  Caption := 'Packages';
  Position := poMainFormCenter;
  Width := Scale96ToScreen(600);
  Height := Scale96ToScreen(400);
  Color := SimbaComponentTheme.ColorFrame;
  Font.Color := SimbaComponentTheme.ColorFont;

  FBusyLabel := TLabel.Create(Self);
  FBusyLabel.Parent := Self;
  FBusyLabel.Align := alClient;
  FBusyLabel.Alignment := taCenter;
  FBusyLabel.Layout := tlCenter;
  FBusyLabel.Font.Color := SimbaComponentTheme.ColorFontHint;
  FBusyLabel.Visible := False;

  FContent := AddPanel(Self, alClient);

  LeftPane := AddPanel(FContent, alLeft);
  LeftPane.Width := Scale96ToScreen(207);
  LeftPane.BorderSpacing.Right := 3;
  LeftPane.ParentColor := False;
  LeftPane.Color := SimbaComponentTheme.ColorBackground;

  LeftBar := AddRow(LeftPane, alBottom);
  LeftBar.BorderSpacing.Around := 8;
  LeftBar.ChildSizing.HorizontalSpacing := 8;
  LeftBar.ChildSizing.ControlsPerLine := 2;
  LeftBar.ChildSizing.EnlargeHorizontal := crsHomogenousChildResize;
  AddButton(LeftBar, 'Add', @DoAddClick).MeasureText := 'Refresh'; // the wider caption
  AddButton(LeftBar, 'Refresh', @DoRefreshClick).MeasureText := 'Refresh';

  FList := TSimbaPackageList.Create(Self);
  FList.Parent := LeftPane;
  FList.Align := alClient;
  FList.EmptyMessage := 'No packages: Add a git repository';
  FList.OnSelectionChange := @DoListSelectionChange;

  FListPopup := TPopupMenu.Create(Self);
  FListPopup.OnPopup := @DoListPopup;
  FListPopupInstall := AddMenuItem('Install', @DoInstallClick);
  FListPopupUninstall := AddMenuItem('Uninstall', @DoUninstallClick);
  FListPopupRemove := AddMenuItem('Remove From List', @DoRemoveClick);
  FList.PopupMenu := FListPopup;

  Splitter := TSimbaSplitter.Create(Self);
  Splitter.Parent := FContent;
  Splitter.Align := alLeft;
  Splitter.Left := LeftPane.Width + 1;
  Splitter.AlwaysShow := True;

  // Built bottom to top, as a control newly set alTop goes above its siblings (its Top is 0, which
  // sorts first).
  FDetails := AddPanel(FContent, alClient);
  // little on the left: the splitter is the gap
  FDetails.BorderSpacing.Left := 3;
  FDetails.BorderSpacing.Top := 8;
  FDetails.BorderSpacing.Right := 8;
  FDetails.BorderSpacing.Bottom := 8;

  Actions := AddRow(FDetails, alTop);
  Actions.BorderSpacing.Top := 12;
  Actions.ChildSizing.HorizontalSpacing := 10;
  FInstallButton := AddButton(Actions, 'Install', @DoInstallClick);
  FUninstallButton := AddButton(Actions, 'Uninstall', @DoUninstallClick);

  FNotesLink := TSimbaLinkLabel.Create(Self);
  FNotesLink.Parent := FDetails;
  FNotesLink.Align := alTop;
  FNotesLink.BorderSpacing.Top := 6;

  FVersions := TSimbaPackageVersionList.Create(Self);
  FVersions.Parent := FDetails;
  FVersions.Align := alTop;
  FVersions.Height := FVersions.RowHeight() * 5;
  FVersions.EmptyMessage := 'No releases or branches';
  FVersions.OnSelectionChange := @DoVersionSelectionChange;
  FVersions.OnItemDoubleClick := @DoInstallClick; // the first click picked it

  FInfoLabel := TLabel.Create(Self);
  FInfoLabel.Parent := FDetails;
  FInfoLabel.Align := alTop;
  FInfoLabel.Font.Color := SimbaComponentTheme.ColorFontHint;
  FInfoLabel.BorderSpacing.Bottom := 12;

  FNameLabel := TSimbaLinkLabel.Create(Self);
  FNameLabel.Parent := FDetails;
  FNameLabel.Align := alTop;
  FNameLabel.Plain := True;
  FNameLabel.Font.Style := [fsBold];
  FNameLabel.Font.Size := 13;
  FNameLabel.BorderSpacing.Bottom := 4;

  UpdateSelected();

  SimbaEvents.Register(Self, @DoSimbaEvent, [ESimbaEvent.ACTION_PACKAGES]);
end;

destructor TSimbaPackageForm.Destroy;
begin
  Application.RemoveAsyncCalls(Self);

  inherited Destroy();
end;

// not while loading: the load waits on this form
function TSimbaPackageForm.CloseQuery: Boolean;
begin
  Result := (not FBusy) and inherited CloseQuery();
end;

procedure DoCreate;
begin
  SimbaPackageForm := TSimbaPackageForm.Create();
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaPackageForm);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_BEFORE_SHOW, @DoCreate, 'SimbaPackageForm');
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'SimbaPackageForm');

end.
