{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.form_backups;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, ExtCtrls,
  simba.base,
  simba.ide_editor,
  simba.ide_events,
  simba.component_treeview,
  simba.component_buttonpanel;

type
  TSimbaBackupsForm = class(TForm)
  protected
  type
    TBackup = record
      Time: TDateTime;
      Contents: String;
    end;
    TScriptBackups = record
      Script: String;
      Backups: array of TBackup;
    end;
    TScriptBackupsArray = array of TScriptBackups;
  protected
    FTreeView: TSimbaTreeView;
    FPreview: TPanel;
    FEditor: TSimbaEditor;
    FButtonPanel: TSimbaButtonPanel;

    FLoader: TThread;
    FLoaded: TScriptBackupsArray;
    FLastLoad: UInt64;

    function ReadBackups: TScriptBackupsArray;
    procedure LoadBackups;
    procedure ShowBackups;
    procedure UpdateBackups;

    procedure DoSelectionChanged(Sender: TObject);
    procedure DoOpen(Sender: TObject);
    procedure DoPreviewClick(Sender: TObject);
    procedure DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);

    procedure Activate; override;
  public
    constructor Create; reintroduce;
    destructor Destroy; override;
  end;

var
  SimbaBackupsForm: TSimbaBackupsForm;

implementation

uses
  ComCtrls, AnchorDocking,
  simba.initializations,
  simba.threading,
  simba.ide_docking,
  simba.ide_controller,
  simba.component_button,
  simba.component_splitter,
  simba.component_theme,
  simba.component_images,
  simba.env,
  simba.fs,
  simba.vartype_ordarray,
  simba.zip;

const
  RELOAD_INTERVAL = 60000;

type
  TBackupNode = class(TTreeNode)
  public
    Contents: String;
  end;

function TSimbaBackupsForm.ReadBackups: TScriptBackupsArray;
var
  FileName: String;
  Zip: TSimbaZipFile;
  Entry: TZipEntry;
  Script: TScriptBackups;
  Backup: TBackup;
begin
  Result := [];

  Zip := TSimbaZipFile.Create();
  try
    for FileName in TSimbaDir.DirSearch(SimbaEnv.BackupsPath, '*.zip') do
    try
      Zip.Load(FileName);

      Script.Script := TSimbaPath.PathExtractNameWithoutExt(FileName);
      Script.Backups := [];
      for Entry in Zip.Entries do
      begin
        Backup.Time := Entry.Modified;
        Backup.Contents := Zip.ExtractBytes(Entry.Name).ToString();
        Script.Backups += [Backup];
      end;

      Result += [Script];
    except
      // not a zip
    end;
  finally
    Zip.Free();
  end;
end;

procedure TSimbaBackupsForm.LoadBackups;
begin
  FLoaded := ReadBackups();

  RunInMainThread(@ShowBackups);
end;

procedure TSimbaBackupsForm.ShowBackups;
var
  Script: TScriptBackups;
  Backup: TBackup;
  ScriptNode: TTreeNode;
begin
  FTreeView.Clear();

  for Script in FLoaded do
  begin
    ScriptNode := FTreeView.AddNode(Script.Script, SimbaImages.FOLDER);
    for Backup in Script.Backups do
      TBackupNode(FTreeView.AddNode(ScriptNode, FormatDateTime('c', Backup.Time), SimbaImages.DOCUMENT)).Contents := Backup.Contents;
  end;

  FLoaded := nil;
end;

// loads them in a thread, at most once a minute
procedure TSimbaBackupsForm.UpdateBackups;
begin
  if Assigned(FLoader) then
  begin
    if not FLoader.Finished then
      Exit;
    FreeAndNil(FLoader);
  end;

  if (FLastLoad > 0) and (GetTickCount64() - FLastLoad < RELOAD_INTERVAL) then
    Exit;
  FLastLoad := GetTickCount64();

  FLoader := RunInThread(@LoadBackups);
end;

procedure TSimbaBackupsForm.DoSelectionChanged(Sender: TObject);
var
  Node: TTreeNode;
begin
  Node := FTreeView.Selected;

  FEditor.Visible := (Node is TBackupNode) and (TBackupNode(Node).Contents <> '');
  if FEditor.Visible then
    FEditor.Text := TBackupNode(Node).Contents;
end;

procedure TSimbaBackupsForm.DoOpen(Sender: TObject);
begin
  if FEditor.Visible then
    SimbaController.NewTab(FEditor.Text);
end;

procedure TSimbaBackupsForm.DoPreviewClick(Sender: TObject);
begin
  UpdateBackups();
end;

procedure TSimbaBackupsForm.DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);
begin
  case Event of
    ESimbaEvent.FORM_DOCK, ESimbaEvent.FORM_UNDOCK:
      if (TObject(Data) = HostDockSite) then
      begin
        FButtonPanel.ButtonCancel.Visible := (Event = ESimbaEvent.FORM_UNDOCK);
        UpdateBackups();
      end;

    ESimbaEvent.ACTION_OPEN_BACKUP, ESimbaEvent.ACTION_VIEW_BACKUP:
      SimbaDocking.Show(Self);
  end;
end;

procedure TSimbaBackupsForm.Activate;
begin
  inherited Activate();

  UpdateBackups();
end;

constructor TSimbaBackupsForm.Create;
var
  Splitter: TSimbaSplitter;
begin
  inherited CreateNew(nil);

  Caption := 'Backups';
  Position := poMainFormCenter;
  ShowInTaskBar := stAlways;
  Width := Scale96ToScreen(800);
  Height := Scale96ToScreen(600);

  FButtonPanel := TSimbaButtonPanel.Create(Self);
  FButtonPanel.Parent := Self;
  FButtonPanel.ButtonOk.Caption := 'Open';
  FButtonPanel.ButtonOk.Image := ESimbaButtonImage.NONE;
  FButtonPanel.ButtonOk.OnClick := @DoOpen;
  FButtonPanel.ButtonCancel.Image := ESimbaButtonImage.NONE;
  FButtonPanel.CloseOnOk := False;

  FTreeView := TSimbaTreeView.Create(Self, TBackupNode);
  FTreeView.Parent := Self;
  FTreeView.Align := alLeft;
  FTreeView.Width := Scale96ToScreen(200);
  FTreeView.Images := SimbaImages;
  FTreeView.FilterOnlyTopLevel := True;
  FTreeView.FilterCollapseOnClear := True;
  FTreeView.OnSelectionChange := @DoSelectionChanged;
  FTreeView.OnDoubleClick := @DoOpen;

  Splitter := TSimbaSplitter.Create(Self);
  Splitter.Parent := Self;
  Splitter.Align := alLeft;
  Splitter.Left := FTreeView.Left + FTreeView.Width;
  Splitter.Width := DockMaster.SplitterWidth;

  FPreview := TPanel.Create(Self);
  FPreview.Parent := Self;
  FPreview.Align := alClient;
  FPreview.BevelOuter := bvNone;
  FPreview.Caption := '(no file selected)';
  FPreview.Color := SimbaComponentTheme.ColorBackground;
  FPreview.Font.Color := SimbaComponentTheme.ColorFont;
  FPreview.OnClick := @DoPreviewClick;

  FEditor := TSimbaEditor.Create(Self, []);
  FEditor.Parent := FPreview;
  FEditor.Align := alClient;
  FEditor.ReadOnly := True;
  FEditor.Visible := False;

  SimbaEvents.Register(Self, @DoSimbaEvent, [
    ESimbaEvent.FORM_DOCK,
    ESimbaEvent.FORM_UNDOCK,
    ESimbaEvent.ACTION_OPEN_BACKUP,
    ESimbaEvent.ACTION_VIEW_BACKUP
  ]);
end;

destructor TSimbaBackupsForm.Destroy;
begin
  if Assigned(FLoader) then
  begin
    FLoader.WaitFor();
    FreeAndNil(FLoader);
  end;

  inherited Destroy();
end;

procedure DoCreate;
begin
  SimbaBackupsForm := TSimbaBackupsForm.Create();
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaBackupsForm);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_BEFORE_SHOW, @DoCreate, 'SimbaBackupsForm');
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'SimbaBackupsForm');

end.
