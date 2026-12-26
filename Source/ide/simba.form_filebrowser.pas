{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.form_filebrowser;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, ComCtrls, Graphics, Menus, Masks,
  simba.base,
  simba.component_treeview,
  simba.settings,
  simba.ide_events;

type
  TSimbaFileBrowserNode = class(TTreeNode)
  public
    Path: String;
    IsDirectory: Boolean;
  end;

  TSimbaFileBrowserForm = class(TForm)
  published
    PopupMenu_UseFileMaskFiltering: TMenuItem;
    PopupMenu_CopyRelativePath: TMenuItem;
    PopupMenu_CopyFullPath: TMenuItem;
    PopupMenu_Seperator1: TMenuItem;
    PopupMenu_Open: TMenuItem;
    PopupMenu_OpenExternally: TMenuItem;
    PopupMenu_Seperator2: TMenuItem;
    PopupMenu_Refresh: TMenuItem;
    Popup: TPopupMenu;

    procedure DoUpdate(Sender: TObject);
    procedure DoPopupClick(Sender: TObject);
    procedure PopupMenu_UseFileMaskFilteringClick(Sender: TObject);
    procedure PopupPopup(Sender: TObject);
  protected
  type
    TFileInfo = record
      Path: String;
      Name: String;
      Image: Integer;
    end;

    PDirectoryInfo = ^TDirectoryInfo;
    TDirectoryInfo = record
      Info: TFileInfo;
      Files: array of TFileInfo;
      Directories: array of TDirectoryInfo;
    end;
  protected
    FTreeView: TSimbaTreeView;
    FFiles: TDirectoryInfo;
    FUpdating: Boolean;
    FUpdateThread: TThread;

    FMaskList: TMaskList;

    procedure DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);
    procedure DoFindFiles;
    procedure DoPopluateTreeView;
    function DoGetNodeHint(Node: TTreeNode): String;
    procedure DoDoubleClick(Sender: TObject);
    procedure DoAfterFilter(Sender: TObject);
    function DoFilterMatch(const Filter: String; Node: TTreeNode): Boolean;
    procedure DoSimbaSettingChanged(Setting: TSimbaSetting);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure Fill;
  end;

var
  SimbaFileBrowserForm: TSimbaFileBrowserForm;

implementation

{$R *.lfm}

uses
  Clipbrd, AnchorDocking,
  simba.ide_docking,
  simba.component_images,
  simba.ide_controller,
  simba.initializations,
  simba.threading,
  simba.fs;

procedure TSimbaFileBrowserForm.DoFindFiles;

  function FileInfo(const FileName: String; const IsDirectory: Boolean): TFileInfo; inline;
  begin
    Result.Path := FileName;
    Result.Name := ExtractFileName(ExcludeTrailingPathDelimiter(FileName));
    if IsDirectory then
      Result.Image := SimbaImages.SECTION
    else if FileName.EndsWith('.simba') then
      Result.Image := SimbaImages.SIMBA
    else
      Result.Image := SimbaImages.DOCUMENT;
  end;

  procedure Build(const Node: PDirectoryInfo);
  var
    Files, Directories: TStringArray;
    I: Integer;
  begin
    Files := TSimbaDir.DirListFiles(Node^.Info.Path);
    Directories := TSimbaDir.DirListDirectories(Node^.Info.Path);

    SetLength(Node^.Files, Length(Files));
    SetLength(Node^.Directories, Length(Directories));

    for I := 0 to High(Directories) do
    begin
      Node^.Directories[I].Info := FileInfo(Directories[I], True);

      Build(@Node^.Directories[I]);
    end;

    for I := 0 to High(Files) do
      Node^.Files[I] := FileInfo(Files[I], False);
  end;

begin
  FFiles.Info := FileInfo(Application.Location, True);

  try
    Build(@FFiles);
  finally
    RunInMainThread(@DoPopluateTreeView);
  end;
end;

procedure TSimbaFileBrowserForm.DoPopluateTreeView;

  function Add(const ParentNode: TTreeNode; const Info: TFileInfo): TTreeNode;
  begin
    Result := FTreeView.AddNode(ParentNode, Info.Name);
    with TSimbaFileBrowserNode(Result) do
    begin
      Path := Info.Path;
      ImageIndex := Info.Image;
      SelectedIndex := Info.Image;
    end;
  end;

  procedure Populate(ParentNode: TTreeNode; Dir: TDirectoryInfo);
  var
    I: Integer;
  begin
    ParentNode := Add(ParentNode, Dir.Info);
    for I := 0 to High(Dir.Directories) do
      Populate(ParentNode, Dir.Directories[i]);

    for I := 0 to High(Dir.Files) do
      Add(ParentNode, Dir.Files[I]);
  end;

begin
  FTreeView.BeginUpdate();
  FTreeView.Clear();

  Populate(nil, FFiles);

  if Assigned(FTreeView.Items.GetFirstNode()) then
    FTreeView.Items.GetFirstNode.Expanded := True;
  FTreeView.EndUpdate();

  FFiles := Default(TDirectoryInfo);
  FUpdating := False;
end;

function TSimbaFileBrowserForm.DoGetNodeHint(Node: TTreeNode): String;
begin
  if (Node is TSimbaFileBrowserNode) and (Node.Level > 1) then
    Result := TSimbaPath.PathExtractRelative(Application.Location, TSimbaFileBrowserNode(Node).Path)
  else
    Result := '';
end;

procedure TSimbaFileBrowserForm.Fill;
begin
  if FUpdating then
    Exit;
  FUpdating := True;

  FreeAndNil(FUpdateThread);
  FUpdateThread :=RunInThread(@DoFindFiles);
end;

procedure TSimbaFileBrowserForm.DoPopupClick(Sender: TObject);
var
  Node: TSimbaFileBrowserNode;
begin
  Node := TSimbaFileBrowserNode(FTreeView.Selected);

  if (Node is TSimbaFileBrowserNode) then
  begin
    if (Sender = PopupMenu_CopyFullPath) then
      Clipboard.AsText := Node.Path
    else
    if (Sender = PopupMenu_CopyRelativePath) then
      Clipboard.AsText := TSimbaPath.PathExtractRelative(Application.Location, Node.Path)
    else
    if (Sender = PopupMenu_Open) then
      SimbaController.OpenInTab(Node.Path)
    else
    if (Sender = PopupMenu_OpenExternally) then
      SimbaController.OpenInExplorer(Node.Path);
  end;
end;

procedure TSimbaFileBrowserForm.PopupMenu_UseFileMaskFilteringClick(Sender: TObject);
begin
  SimbaSettings.General.FileBrowserMasks.Value := TMenuItem(Sender).Checked;
end;

procedure TSimbaFileBrowserForm.PopupPopup(Sender: TObject);
var
  Node: TSimbaFileBrowserNode;
begin
  Node := TSimbaFileBrowserNode(FTreeView.Selected);

  PopupMenu_Open.Caption := 'Open';
  PopupMenu_Open.Enabled := False;
  PopupMenu_OpenExternally.Caption := 'Open Externally';
  PopupMenu_OpenExternally.Enabled := False;

  if (Node is TSimbaFileBrowserNode) then
  begin
    if (not Node.IsDirectory) then
    begin
      PopupMenu_Open.Caption := 'Open "' + Node.Text + '"';
      PopupMenu_Open.Enabled := True;
    end;

    PopupMenu_Open.Caption := 'Open "' + Node.Text + '"';
    PopupMenu_OpenExternally.Caption := 'Open Externally "' + Node.Text + '"';
    PopupMenu_OpenExternally.Enabled := True;
  end;
end;

procedure TSimbaFileBrowserForm.DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);

  procedure DoViewFileBrowser(Item: TMenuItem);
  begin
    SimbaDocking.Show(Self);
  end;

  procedure DoSplitterDoubleClick;
  var
    Splitter: TAnchorDockSplitter;
  begin
    if (GetDockSplitter(DockMaster.GetAnchorSite(Self), akRight, Splitter) and (Splitter = TObject(Data))) then
      Splitter.SetSplitterPosition((Splitter.GetSplitterPosition() - Width) + FTreeView.MaxRight)
    else if (GetDockSplitter(DockMaster.GetAnchorSite(Self), akLeft, Splitter) and (Splitter = TObject(Data))) then
      Splitter.SetSplitterPosition((Splitter.GetSplitterPosition() + Width) - FTreeView.MaxRight);
  end;

begin
  case Event of
    ESimbaEvent.ACTION_VIEW_FILEBROWSER: DoViewFileBrowser(TMenuItem(Data));
    ESimbaEvent.SPLITTER_DOUBLE_CLICK:   DoSplitterDoubleClick();
  end;
end;

procedure TSimbaFileBrowserForm.DoUpdate(Sender: TObject);
begin
  Fill();
end;

procedure TSimbaFileBrowserForm.DoDoubleClick(Sender: TObject);
var
  Node: TSimbaFileBrowserNode;
begin
  Node := TSimbaFileBrowserNode(FTreeView.Selected);

  if (Node is TSimbaFileBrowserNode) then
  begin
    if Node.IsDirectory then
      SimbaController.OpenInExplorer(Node.Path)
    else if TSimbaFile.FileIsText(Node.Path) then
      SimbaController.OpenInTab(Node.Path);
  end;
end;

procedure TSimbaFileBrowserForm.DoAfterFilter(Sender: TObject);
begin
  if (FTreeView.Filter = '') then
  begin
    FTreeView.FullCollapse();
    if Assigned(FTreeView.Items.GetFirstNode()) then
      FTreeView.Items.GetFirstNode.Expanded := True;
  end;
end;

// the filter as file masks
function TSimbaFileBrowserForm.DoFilterMatch(const Filter: String; Node: TTreeNode): Boolean;
begin
  if (FMaskList.Mask <> Filter) then
    FMaskList.Mask := Filter;

  Result := FMaskList.Matches(TSimbaFileBrowserNode(Node).Path);
end;

procedure TSimbaFileBrowserForm.DoSimbaSettingChanged(Setting: TSimbaSetting);
begin
  PopupMenu_UseFileMaskFiltering.Checked := SimbaSettings.General.FileBrowserMasks.Value;
  if SimbaSettings.General.FileBrowserMasks.Value then
    FTreeView.OnFilterMatch := @DoFilterMatch
  else
    FTreeView.OnFilterMatch := nil;
  if (FTreeView.Filter <> '') then
    FTreeView.UpdateFilter();
end;

constructor TSimbaFileBrowserForm.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FMaskList := TMaskList.Create('');
  FTreeView := TSimbaTreeView.Create(Self, TSimbaFileBrowserNode);
  FTreeView.Parent := Self;
  FTreeView.Align := alClient;
  FTreeView.Images := SimbaImages;
  FTreeView.OnGetNodeHint := @DoGetNodeHint;
  FTreeView.OnDoubleClick := @DoDoubleClick;
  FTreeView.OnAfterFilter := @DoAfterFilter;
  FTreeView.PopupMenu := Popup;

  SimbaEvents.Register(Self, @DoSimbaEvent, [ESimbaEvent.ACTION_VIEW_FILEBROWSER, ESimbaEvent.SPLITTER_DOUBLE_CLICK]);
  SimbaSettings.RegisterChangeHandler(Self, SimbaSettings.General.FileBrowserMasks, @DoSimbaSettingChanged, True);

  Fill();
end;

destructor TSimbaFileBrowserForm.Destroy;
begin
  FreeAndNil(FUpdateThread); // terminates and waits
  if (FMaskList <> nil) then
    FreeAndNil(FMaskList);

  inherited Destroy();
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaFileBrowserForm);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'SimbaFileBrowserForm');

end.

