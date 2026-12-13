{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Lists the builds released in https://github.com/Villavu/Simba-Build-Archive-New (a tag each) and downloads one next to Simba.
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
    FOtherBranches: TSimbaLabeledCheckButton;
    FStatusLabel: TLabel;
    FLoadingLabel: TLabel;

    FTagsDownloader: TSimbaDownloaderGitRefs;
    FBuildDownloader: TSimbaDownloader;

    procedure Fill;

    procedure DoLoaderDone(Sender: TObject);
    procedure DoBuildProgress(Sender: TObject; Done, Size: Int64);
    procedure DoBuildDone(Sender: TObject);
    procedure DoTreeDoubleClick(Sender: TObject);
    procedure DoGetNodeFontStyle(Node: TTreeNode; var Style: TFontStyles);
    procedure DoOtherBranchesClick(Sender: TObject);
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
  simba.component_theme,
  simba.component_images,
  simba.component_buttonpanel,
  simba.vartype_string,
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  simba.fs,
  simba.git;

const
  ARCHIVE_URL = 'https://github.com/Villavu/Simba-Build-Archive-New';
  RELEASE_FILES: TStringArray = (
    'Simba_windows_i386.exe',
    'Simba_windows_x86_64.exe',
    'Simba_windows_x86_64_debug.exe',
    'Simba_macos_x86_64.dmg',
    'Simba_macos_aarch64.dmg',
    'Simba_linux_x86_64',
    'Simba_linux_aarch64'
  );

type
  TDownloadNode = class(TTreeNode)
  public
    Commit: String;
    URL: String;        // '' for a build's node
    IsCurrent: Boolean; // the build that is running, shown in bold
  end;

// A tag is "<date>-<time>-<branch>-<commit>" in UTC, such as "2026-12-14-1530-simba2000-8efa1faee8".
// A "/" in branch is "-".
procedure ParseTag(Tag: String; out Date, Branch, Commit: String);
var
  I: Integer;
begin
  I := Tag.LastIndexOf('-');
  Date := Copy(Tag, 1, 10) + ' ' + Copy(Tag, 12, 2) + ':' + Copy(Tag, 14, 2);
  Branch := Copy(Tag, 17, I - 17);
  Commit := Copy(Tag, I + 1);
end;

procedure TSimbaDownloadSimbaForm.Fill;
var
  Ref: TGitRef;
  Date, Branch, Commit: String;
  BuildNode, DownloadNode: TDownloadNode;
  FileName: String;
begin
  FTreeView.BeginUpdate();
  try
    FTreeView.Clear();

    for Ref in FTagsDownloader.Refs.Tags do
    begin
      ParseTag(Ref.Name, Date, Branch, Commit);
      if (not FOtherBranches.CheckButton.Down) and (SIMBA_BRANCH <> '') and (Branch <> String(SIMBA_BRANCH).Replace('/', '-')) then
        Continue;

      BuildNode := TDownloadNode(FTreeView.AddNode(Date + ' | ' + Branch + ' | ' + Commit));
      BuildNode.Commit := Commit;
      BuildNode.IsCurrent := (SIMBA_COMMIT <> '') and Commit.StartsWith(SIMBA_COMMIT);

      for FileName in RELEASE_FILES do
      begin
        DownloadNode := TDownloadNode(FTreeView.AddNode(BuildNode, FileName, SimbaImages.SIMBA));
        DownloadNode.Commit := Commit;
        DownloadNode.URL := ARCHIVE_URL + '/releases/download/' + Ref.Name + '/' + FileName;
      end;
    end;
  finally
    FTreeView.EndUpdate();
  end;

  if (FTreeView.Items.Count > 0) then
    FTreeView.Items[0].Expanded := True;
end;

procedure TSimbaDownloadSimbaForm.DoLoaderDone(Sender: TObject);
begin
  if (FTagsDownloader.Error <> '') then
  begin
    FLoadingLabel.Caption := 'Could not load builds: ' + FTagsDownloader.Error;
    Exit;
  end;

  Fill();
  FLoadingLabel.Visible := False;
  FTreeView.Visible := True;
  FOtherBranches.Enabled := True;
end;

procedure TSimbaDownloadSimbaForm.DoBuildProgress(Sender: TObject; Done, Size: Int64);
begin
  if (Size > 0) then
    FStatusLabel.Caption := 'Downloading: %.2f / %.2f MB'.Format([Done / (1024 * 1024), Size / (1024 * 1024)])
  else
    FStatusLabel.Caption := 'Downloading: %.2f MB'.Format([Done / (1024 * 1024)]);
end;

procedure TSimbaDownloadSimbaForm.DoBuildDone(Sender: TObject);
begin
  if (FBuildDownloader.Error = '') then
  begin
    {$IFDEF UNIX}
    if (TSimbaPath.PathExtractExt(FBuildDownloader.FileName) = '') then
      FpChmod(FBuildDownloader.FileName, &755);
    {$ENDIF}
    FStatusLabel.Caption := 'Downloaded: ' + TSimbaPath.PathExtractRelative(Application.Location, FBuildDownloader.FileName);
  end else
    FStatusLabel.Caption := 'Download failed: ' + FBuildDownloader.Error;
end;

procedure TSimbaDownloadSimbaForm.DoTreeDoubleClick(Sender: TObject);
var
  Node: TDownloadNode;
begin
  Node := TDownloadNode(FTreeView.Selected);
  if (Node = nil) or (Node.URL = '') then
    Exit;
  // already downloading
  if Assigned(FBuildDownloader) and not FBuildDownloader.Finished then
    Exit;

  FreeAndNil(FBuildDownloader);
  FBuildDownloader :=TSimbaDownloader.Create(Node.URL, Application.Location + 'Simba_' + Node.Commit + TSimbaPath.PathExtractExt(Node.URL));
  FBuildDownloader.OnProgress := @DoBuildProgress;
  FBuildDownloader.OnFinish := @DoBuildDone;
  FBuildDownloader.Start();
end;

procedure TSimbaDownloadSimbaForm.DoGetNodeFontStyle(Node: TTreeNode; var Style: TFontStyles);
begin
  if TDownloadNode(Node).IsCurrent then
    Style := [fsBold];
end;

procedure TSimbaDownloadSimbaForm.DoOtherBranchesClick(Sender: TObject);
begin
  Fill();
end;

procedure TSimbaDownloadSimbaForm.DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);
begin
  case Event of
    ESimbaEvent.ACTION_DOWNLOAD_SIMBA:
      ShowOnTop();
  end;
end;

// loads the builds each time, unless still loading
procedure TSimbaDownloadSimbaForm.DoShow;
begin
  inherited DoShow();

  if Assigned(FTagsDownloader) and not FTagsDownloader.Finished then
    Exit;

  FTreeView.Visible := False;
  FOtherBranches.Enabled := False;
  FLoadingLabel.Caption := 'Loading builds...';
  FLoadingLabel.Visible := True;

  FreeAndNil(FTagsDownloader);
  FTagsDownloader := TSimbaDownloaderGitRefs.Create(ARCHIVE_URL + '.git');
  FTagsDownloader.OnFinish := @DoLoaderDone;
  FTagsDownloader.Start();
end;

constructor TSimbaDownloadSimbaForm.Create;
var
  ButtonPanel: TSimbaButtonPanel;
begin
  inherited CreateNew(nil);

  Caption := 'Download Simba';
  Position := poMainFormCenter;
  ShowInTaskBar := stAlways;
  Width := Scale96ToScreen(650);
  Height := Scale96ToScreen(450);
  Color := SimbaComponentTheme.ColorFrame;
  Font.Color := SimbaComponentTheme.ColorFont;

  FOtherBranches := TSimbaLabeledCheckButton.Create(Self);
  FOtherBranches.Parent := Self;
  FOtherBranches.Align := alTop;
  FOtherBranches.Caption := 'Show other branches';
  FOtherBranches.BorderSpacing.Around := 5;
  FOtherBranches.CheckButton.OnClick := @DoOtherBranchesClick;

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

  FLoadingLabel := TLabel.Create(Self);
  FLoadingLabel.Parent := Self;
  FLoadingLabel.Align := alClient;
  FLoadingLabel.Alignment := taCenter;
  FLoadingLabel.Layout := tlCenter;
  FLoadingLabel.WordWrap := True;
  FLoadingLabel.Font.Color := SimbaComponentTheme.ColorFont;

  SimbaEvents.Register(Self, @DoSimbaEvent, [ESimbaEvent.ACTION_DOWNLOAD_SIMBA]);
end;

destructor TSimbaDownloadSimbaForm.Destroy;
begin
  if Assigned(FTagsDownloader) then
    FTagsDownloader.Terminate();
  if Assigned(FBuildDownloader) then
    FBuildDownloader.Terminate();
  FreeAndNil(FTagsDownloader);
  FreeAndNil(FBuildDownloader);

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
