{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Lists the builds in the README of https://github.com/Villavu/Simba-Build-Archive and downloads one next to Simba.
}
unit simba.form_downloadsimba;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, Graphics,
  simba.base,
  simba.ide_events,
  simba.ide_downloader,
  simba.component_treeview,
  simba.component_button;

type
  TSimbaDownloadSimbaForm = class(TForm)
  protected
    FTreeView: TSimbaTreeView;
    FAllBranches: TSimbaLabeledCheckButton;
    FStatusLabel: TLabel;

    FReadme: TSimbaDownloader;
    FBuild: TSimbaDownloader; // one at a time
    FBuildCommit: String;     // '' when not downloading
    FBuildFile: String;       // where the build was extracted to

    procedure LoadBuilds;
    procedure ShowReadmeError(Message: String);

    procedure DoReadmeDone(Sender: TObject);
    procedure DoBuildProgress(Sender: TObject; Done, Size: Int64);
    function ExtractBuild(ZipFile: String): String;
    procedure DoBuildDone(Sender: TObject);
    procedure DoTreeDoubleClick(Sender: TObject);
    procedure DoGetNodeFontStyle(Node: TTreeNode; var Style: TFontStyles);
    procedure DoAllBranchesClick(Sender: TObject);
    procedure DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);

    procedure DoShow; override;
  public
    constructor Create; reintroduce;
    destructor Destroy; override;
  end;

var
  SimbaDownloadSimbaForm: TSimbaDownloadSimbaForm;

implementation

uses
  simba.initializations,
  simba.dialog,
  simba.component_theme,
  simba.component_images,
  simba.component_buttonpanel,
  simba.vartype_string,
  simba.fs,
  simba.zip;

const
  RELEASES_URL       = 'https://github.com/Villavu/Simba/releases';
  ARCHIVE_URL        = 'https://github.com/Villavu/Simba-Build-Archive';
  ARCHIVE_README_URL = 'https://raw.githubusercontent.com/Villavu/Simba-Build-Archive/main/README.md';

  // The README's has default branch in a comment: "Simba Build Archive<!--simba2000-->".
  DEFAULT_BRANCH_PATTERN = '<!--(.+?)-->';
  // Then a table row per build, such as:
  //   2026/08-22 | simba2000 | [2591bfe121](https://...) | [Win32](https://...) - [Win64](https://...)
  BUILD_PATTERN = '(?m-s)^(\S+) \| (\S+) \| \[(\w+)\]\(.*?\) \| (.+)$';
  // Each download is a markdown link: "[Win64&nbsp;Debug](https://...)"
  DOWNLOAD_PATTERN = '\[(.+?)\]\((.+?)\)';

type
  TDownloadNode = class(TTreeNode)
  public
    Commit: String;
    URL: String;        // '' for a build's node
    IsCurrent: Boolean; // the build that is running, shown in bold
  end;

procedure TSimbaDownloadSimbaForm.LoadBuilds;
var
  DefaultBranch: String;
  Date, Branch, Commit, Downloads: String;
  DownloadName, DownloadURL: String;
  BranchMatch, BuildMatch, DownloadMatch: TRegExprMatch;
  BuildNode, DownloadNode: TDownloadNode;
begin
  // '' shows every branch
  DefaultBranch := '';
  BranchMatch := FReadme.Data.RegExprFind(DEFAULT_BRANCH_PATTERN);
  if (Length(BranchMatch.Groups) > 0) then
    DefaultBranch := BranchMatch.Groups[0].Match;

  FTreeView.BeginUpdate();
  try
    FTreeView.Clear();

    for BuildMatch in FReadme.Data.RegExprFindAll(BUILD_PATTERN) do
    begin
      Date      := BuildMatch.Groups[0].Match;
      Branch    := BuildMatch.Groups[1].Match;
      Commit    := BuildMatch.Groups[2].Match;
      Downloads := BuildMatch.Groups[3].Match;

      // other branches only when asked for
      if (not FAllBranches.CheckButton.Down) and (DefaultBranch <> '') and (Branch <> DefaultBranch) then
        Continue;

      BuildNode := TDownloadNode(FTreeView.AddNode(Date + ' | ' + Branch + ' | ' + Commit));
      BuildNode.Commit := Commit;
      BuildNode.IsCurrent := (SIMBA_COMMIT <> '') and Commit.StartsWith(SIMBA_COMMIT);

      for DownloadMatch in Downloads.RegExprFindAll(DOWNLOAD_PATTERN) do
      begin
        DownloadName := DownloadMatch.Groups[0].Match.Replace('&nbsp;', ' ');
        DownloadURL  := DownloadMatch.Groups[1].Match;

        DownloadNode := TDownloadNode(FTreeView.AddNode(BuildNode, DownloadName, SimbaImages.SIMBA));
        DownloadNode.Commit := Commit;
        DownloadNode.URL := DownloadURL;
      end;
    end;
  finally
    FTreeView.EndUpdate();
  end;

  if (FTreeView.Items.Count > 0) then
    FTreeView.Items[0].Expanded := True;
end;

// not if the form was closed while loading: it loads again when shown
procedure TSimbaDownloadSimbaForm.ShowReadmeError(Message: String);
begin
  if not Visible then
    Exit;

  ShowErrorDialog('Download Simba', [
    '%s',
    '',
    'You''ll have to download manually from:',
    'Releases: %s',
    'Development builds: %s'
  ], [Message, RELEASES_URL, ARCHIVE_URL]);
end;

procedure TSimbaDownloadSimbaForm.DoReadmeDone(Sender: TObject);
begin
  if (FReadme.Error <> '') then
    ShowReadmeError('Could not load the builds: ' + FReadme.Error)
  else
  begin
    LoadBuilds();
    if not FReadme.Data.RegExprExists(BUILD_PATTERN) then
      ShowReadmeError('No builds found!');
  end;
end;

procedure TSimbaDownloadSimbaForm.DoBuildProgress(Sender: TObject; Done, Size: Int64);
begin
  if (Size > 0) then
    FStatusLabel.Caption := 'Downloading: %.2f / %.2f MB'.Format([Done / (1024 * 1024), Size / (1024 * 1024)])
  else
    FStatusLabel.Caption := 'Downloading: %.2f MB'.Format([Done / (1024 * 1024)]);
end;

// the zip's first file, next to Simba, named after FBuildCommit; deletes the zip
function TSimbaDownloadSimbaForm.ExtractBuild(ZipFile: String): String;
var
  Zip: TSimbaZipFile;
  Entry: TZipEntry;
begin
  Zip := TSimbaZipFile.Create();
  try
    Zip.Load(ZipFile);
    for Entry in Zip.Entries do
      if not Entry.IsDirectory then
      begin
        Result := Application.Location + 'Simba_' + FBuildCommit + TSimbaPath.PathExtractExt(Entry.Name);
        Zip.ExtractFile(Entry.Name, Result);
        Exit;
      end;
  finally
    Zip.Free();
    DeleteFile(ZipFile);
  end;

  SimbaException('Download has no file');
end;

procedure TSimbaDownloadSimbaForm.DoBuildDone(Sender: TObject);
var
  Error: String;
begin
  Error := FBuild.Error;
  if (Error = '') then
  try
    FBuildFile := ExtractBuild(FBuild.FileName);
  except
    on E: Exception do
      Error := E.Message;
  end;
  FBuildCommit := '';

  if (Error <> '') then
  begin
    FStatusLabel.Caption := 'Double click on an item to download it!';
    ShowErrorDialog('Download Simba', 'Download failed: %s', [Error]);
  end
  else
    FStatusLabel.Caption := 'Downloaded: ' + TSimbaPath.PathExtractRelative(Application.Location, FBuildFile);
end;

procedure TSimbaDownloadSimbaForm.DoTreeDoubleClick(Sender: TObject);
var
  Node: TDownloadNode;
begin
  Node := TDownloadNode(FTreeView.Selected);
  if (Node = nil) or (Node.URL = '') then
    Exit;
  if (FBuildCommit <> '') then
  begin
    FStatusLabel.Caption := 'Already downloading';
    Exit;
  end;

  FreeAndNil(FBuild);
  FBuildCommit := Node.Commit;
  FStatusLabel.Caption := 'Downloading';

  FBuild := TSimbaDownloader.Create(Node.URL, GetTempFileName());
  FBuild.OnProgress := @DoBuildProgress;
  FBuild.OnFinish := @DoBuildDone;
  FBuild.Start();
end;

procedure TSimbaDownloadSimbaForm.DoGetNodeFontStyle(Node: TTreeNode; var Style: TFontStyles);
begin
  if TDownloadNode(Node).IsCurrent then
    Style := [fsBold];
end;

procedure TSimbaDownloadSimbaForm.DoAllBranchesClick(Sender: TObject);
begin
  if Assigned(FReadme) and FReadme.Finished and (FReadme.Error = '') then
    LoadBuilds();
end;

procedure TSimbaDownloadSimbaForm.DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);
begin
  case Event of
    ESimbaEvent.ACTION_DOWNLOAD_SIMBA:
      ShowOnTop();
  end;
end;

// reads the README once, again if that failed or found nothing
procedure TSimbaDownloadSimbaForm.DoShow;
begin
  inherited DoShow();

  if Assigned(FReadme) and ((not FReadme.Finished) or (FTreeView.Items.Count > 0)) then
    Exit;

  FreeAndNil(FReadme);
  FReadme := TSimbaDownloader.Create(ARCHIVE_README_URL);
  FReadme.OnFinish := @DoReadmeDone;
  FReadme.Start();
end;

constructor TSimbaDownloadSimbaForm.Create;
var
  ButtonPanel: TSimbaButtonPanel;
begin
  inherited CreateNew(nil);

  Caption := 'Download Simba';
  Position := poMainFormCenter;
  ShowInTaskBar := stAlways;
  Width := Scale96ToScreen(750);
  Height := Scale96ToScreen(450);
  Color := SimbaComponentTheme.ColorFrame;
  Font.Color := SimbaComponentTheme.ColorFont;

  FAllBranches := TSimbaLabeledCheckButton.Create(Self);
  FAllBranches.Parent := Self;
  FAllBranches.Align := alTop;
  FAllBranches.Caption := 'Show all branches';
  FAllBranches.BorderSpacing.Around := 5;
  FAllBranches.CheckButton.OnClick := @DoAllBranchesClick;

  ButtonPanel := TSimbaButtonPanel.Create(Self);
  ButtonPanel.Parent := Self;
  ButtonPanel.ButtonCancel.Visible := False;

  FStatusLabel := TLabel.Create(Self);
  FStatusLabel.Parent := ButtonPanel;
  FStatusLabel.Align := alLeft;
  FStatusLabel.Layout := tlCenter;
  FStatusLabel.AutoSize := True;
  FStatusLabel.BorderSpacing.Left := 5;
  FStatusLabel.Font.Color := SimbaComponentTheme.ColorFont;
  FStatusLabel.Caption := 'Double click on an item to download it!';

  FTreeView := TSimbaTreeView.Create(Self, TDownloadNode);
  FTreeView.Parent := Self;
  FTreeView.Align := alClient;
  FTreeView.FilterVisible := False;
  FTreeView.Images := SimbaImages;
  FTreeView.OnDoubleClick := @DoTreeDoubleClick;
  FTreeView.OnGetNodeFontStyle := @DoGetNodeFontStyle;

  SimbaEvents.Register(Self, @DoSimbaEvent, [ESimbaEvent.ACTION_DOWNLOAD_SIMBA]);
end;

// both terminated first, so neither runs its events while the other is waited for
destructor TSimbaDownloadSimbaForm.Destroy;
begin
  if Assigned(FReadme) then
    FReadme.Terminate();
  if Assigned(FBuild) then
    FBuild.Terminate();
  FreeAndNil(FReadme);
  FreeAndNil(FBuild);

  inherited Destroy();
end;

procedure DoCreate;
begin
  SimbaDownloadSimbaForm := TSimbaDownloadSimbaForm.Create();
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaDownloadSimbaForm);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_BEFORE_SHOW, @DoCreate, 'SimbaDownloadSimbaForm');
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'SimbaDownloadSimbaForm');

end.
