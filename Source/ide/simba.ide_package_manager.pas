{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  The packages: git repositories on any server, installed from a tag or a branch.

  The added and installed ones are sections of Data/Packages/packages.ini, under their URL.
}
unit simba.ide_package_manager;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  simba.git,
  simba.ide_downloader;

type
  // in the order the package list sorts by
  ESimbaPackageStatus = (UPDATE_AVAILABLE, UP_TO_DATE, INSTALLED, NOT_INSTALLED);

  // Only the manager changes one. A listed one stays listed, and is freed with the manager, so a
  // reference stays good.
  TSimbaPackage = class
  public
    URL: String;              // the repository's, without "/" or ".git" at the end
    Name: String;             // the last two parts of URL, such as "owner/name"
    InstalledVersion: String; // the tag's or branch's name; '' if not installed, or its directory is gone
    InstalledPath: String;
    Tags: TGitRefArray;       // newest first, without times or messages
    Branches: TGitRefArray;   // as git lists them, likewise
  end;
  TSimbaPackageArray = array of TSimbaPackage;

  TSimbaPackageInstallLogEvent = procedure(Sender: TObject; Line: String) of object;
  TSimbaPackageInstallDoneEvent = procedure(Sender: TObject; Error: String) of object; // '' if installed
  // before each package loads, Done of Total loaded
  TSimbaPackageLoadProgressEvent = procedure(Done, Total: Integer) of object;

  // Installs one at a time.
  TSimbaPackageManager = class
  protected
    FPackages: TSimbaPackageArray;

    FDownloader: TSimbaDownloaderGit; // the last install, kept until the next
    FInstalling: TSimbaPackage;
    FInstallVersion: String;
    FInstallPath: String;
    FOnInstallLog: TSimbaPackageInstallLogEvent;
    FOnInstallDone: TSimbaPackageInstallDoneEvent;
    FWriting: Boolean;         // write progress came, so "Writing to" is logged
    FProgressLoggedAt: UInt64; // tick count: progress is logged once a second at most
    FProgressLogged: String;
    FProgressHeld: String;     // the latest held back by the once a second, '' if none

    // the listed one with URL, nil if none
    function Find(URL: String): TSimbaPackage;
    // Its tags and branches, in one request; '' if got, else why not, and it has none. Waits, handling messages.
    function LoadRefs(Package: TSimbaPackage): String;
    // logs Line once a second at most, else holds it back
    procedure LogProgress(Line: String);
    // logs what LogProgress held back: when a step ends, so its last figure shows
    procedure FlushProgress;

    procedure DoDownloadProgress(Sender: TObject; Done, Size: Int64);
    procedure DoWriteProgress(Sender: TObject; Done, Size: Int64);
    procedure DoDone(Sender: TObject);
  public
    destructor Destroy; override;

    // Lists any new in packages.ini, then rereads every package's install and loads its tags and
    // branches, a request each, one after another. Never unlists: one gone from packages.ini stays
    // until Simba restarts. Waits, handling messages.
    procedure Load(OnProgress: TSimbaPackageLoadProgressEvent = nil);
    // The repository, given its URL, or "owner/name" for GitHub: listed and kept listed if new.
    // nil with Error if it can't load. Waits, handling messages.
    function Add(URL: String; out Error: String): TSimbaPackage;
    // In the background, the events on the main thread. Path must be in Simba's directory, and not
    // be or hold one of Simba's own (uninstalling deletes it): else OnDone has why, before this returns.
    // Version is a tag's name, else a branch's.
    procedure Install(Package: TSimbaPackage; Version, Path: String;
                      OnLog: TSimbaPackageInstallLogEvent; OnDone: TSimbaPackageInstallDoneEvent);
    // deletes its directory, unless one Install would refuse; it stays listed
    procedure Uninstall(Package: TSimbaPackage);
    // unlists and frees it, unless installed
    procedure Remove(Package: TSimbaPackage);

    property Packages: TSimbaPackageArray read FPackages;
  end;

// INSTALLED if from a branch, or with no tags loaded: those can't be compared
function PackageStatus(Package: TSimbaPackage): ESimbaPackageStatus;

var
  SimbaPackageManager: TSimbaPackageManager;

implementation

uses
  Forms, IniFiles,
  simba.initializations,
  simba.ide_utils,
  simba.httpclient,
  simba.vartype_string,
  simba.env,
  simba.fs;

function PackageStatus(Package: TSimbaPackage): ESimbaPackageStatus;
var
  I: Integer;
begin
  if (Package.InstalledVersion = '') then
    Exit(ESimbaPackageStatus.NOT_INSTALLED);
  if (Length(Package.Tags) > 0) and (Package.InstalledVersion = Package.Tags[0].Name) then
    Exit(ESimbaPackageStatus.UP_TO_DATE);
  for I := 1 to High(Package.Tags) do
    if (Package.InstalledVersion = Package.Tags[I].Name) then
      Exit(ESimbaPackageStatus.UPDATE_AVAILABLE);
  Result := ESimbaPackageStatus.INSTALLED;
end;

// in Simba's directory, and not one of Simba's own or holding one: a package's to delete when uninstalled
function IsPackageDir(Path: String): Boolean;
var
  Dir: String;
begin
  if not TSimbaPath.PathIsInDir(Path, SimbaEnv.SimbaPath) then
    Exit(False);
  // PathIsInDir counts a directory as in itself
  for Dir in [SimbaEnv.SimbaPath, SimbaEnv.IncludesPath, SimbaEnv.PluginsPath, SimbaEnv.ScriptsPath, SimbaEnv.DataPath,
              SimbaEnv.TempPath, SimbaEnv.PackagesPath, SimbaEnv.DumpsPath, SimbaEnv.ScreenshotsPath, SimbaEnv.BackupsPath] do
    if TSimbaPath.PathIsInDir(Dir, Path) then
      Exit(False);
  Result := True;
end;

function ConfigFileName: String;
begin
  Result := SimbaEnv.PackagesPath + 'packages.ini';
end;

// Str as a repository's URL, without "/" or ".git" at the end; '' if not one. "owner/name" is
// GitHub's, and one without "://" https.
function RepositoryURL(Str: String): String;
var
  Part: String;
begin
  Str := Str.Trim().TrimRight(['/']);
  if Str.EndsWith('.git', False) then
    SetLength(Str, Length(Str) - 4);

  if (Pos('://', Str) = 0) then
  begin
    if (Str.Count('/') = 1) and (Pos('.', Str.Before('/')) = 0) then
      Str := 'https://github.com/' + Str
    else
      Str := 'https://' + Str;
  end;

  // a host, and a path
  if (Str.After('://').Count('/') = 0) then
    Exit('');
  for Part in Str.After('://').Split('/') do
    if (Part = '') then
      Exit('');
  Result := Str;
end;

function PackageName(URL: String): String;
var
  Parts: TStringArray;
begin
  Parts := URL.After('://').Split('/');
  Result := Parts[High(Parts) - 1] + '/' + Parts[High(Parts)];
end;

function PackageURLs: TStringArray;
var
  Sections: TStringList;
  Str: String;
begin
  Result := [];

  Sections := TStringList.Create();
  try
    with TIniFile.Create(ConfigFileName()) do
    try
      ReadSections(Sections);
    finally
      Free();
    end;
    for Str in Sections do
      Result += [RepositoryURL(Str)];
  finally
    Sections.Free();
  end;
end;

procedure ReadConfig(Package: TSimbaPackage);
begin
  with TIniFile.Create(ConfigFileName()) do
  try
    Package.InstalledVersion := ReadString(Package.URL, 'InstalledVersion', '');
    Package.InstalledPath := ReadString(Package.URL, 'InstalledPath', '');
  finally
    Free();
  end;

  if not DirectoryExists(Package.InstalledPath) then
    Package.InstalledVersion := '';
end;

procedure SaveConfig(Package: TSimbaPackage);
begin
  with TIniFile.Create(ConfigFileName()) do
  try
    WriteString(Package.URL, 'InstalledVersion', Package.InstalledVersion);
    WriteString(Package.URL, 'InstalledPath', Package.InstalledPath);
  finally
    Free();
  end;
end;

function TSimbaPackageManager.Find(URL: String): TSimbaPackage;
begin
  for Result in FPackages do
    if SameText(Result.URL, URL) then
      Exit;
  Result := nil;
end;

// the request in a thread, then set here: the package can be on screen meanwhile
function TSimbaPackageManager.LoadRefs(Package: TSimbaPackage): String;
var
  URL: String;
  Refs: TGitRefs;

  // what it raises is the thread's error
  procedure DoLoad;
  var
    Client: TSimbaHTTPClient;
  begin
    Client := TSimbaHTTPClient.Create();
    try
      try
        Refs := GitGetRefs(Client, URL + '.git');
      except
        on E: EGitHTTPError do
          if (E.Status = EHTTPStatus.UNAUTHORIZED) or (E.Status = EHTTPStatus.NOT_FOUND) then
            raise Exception.Create('Repository not found')
          else
            raise;
      end;
    finally
      Client.Free();
    end;
  end;

begin
  URL := Package.URL;
  Refs := Default(TGitRefs);
  Result := Application.RunInThreadAndWait(@DoLoad);
  if (Result <> '') then
    DebugLn('[Packages] %s: %s', [URL, Result]);

  Package.Tags := Refs.Tags;
  Package.Branches := Refs.Branches;
end;

procedure TSimbaPackageManager.LogProgress(Line: String);
begin
  if (Line = FProgressLogged) then
    Exit;
  if (GetTickCount64() - FProgressLoggedAt < 1000) then
  begin
    FProgressHeld := Line;
    Exit;
  end;

  FProgressLoggedAt := GetTickCount64();
  FProgressLogged := Line;
  FProgressHeld := '';
  FOnInstallLog(Self, Line);
end;

procedure TSimbaPackageManager.FlushProgress;
begin
  if (FProgressHeld <> '') then
    FOnInstallLog(Self, FProgressHeld);
  FProgressLogged := FProgressHeld;
  FProgressHeld := '';
end;

// the size is the request's, and the files come in a second one
procedure TSimbaPackageManager.DoDownloadProgress(Sender: TObject; Done, Size: Int64);
begin
  LogProgress('Downloaded %.2f MB'.Format([Done / (1024 * 1024)]));
end;

procedure TSimbaPackageManager.DoWriteProgress(Sender: TObject; Done, Size: Int64);
begin
  if not FWriting then
  begin
    FWriting := True;
    FlushProgress();
    FOnInstallLog(Self, 'Writing to "%s"'.Format([FInstallPath]));
    FProgressLoggedAt := 0;
  end;

  if (Size > 0) then
    LogProgress('Written %.0f%%'.Format([Done / Size * 100]));
end;

procedure TSimbaPackageManager.DoDone(Sender: TObject);
var
  Error: String;
begin
  FlushProgress();

  Error := FDownloader.Error;
  if (Error = '') then
  begin
    FInstalling.InstalledVersion := FInstallVersion;
    FInstalling.InstalledPath := FInstallPath;
    SaveConfig(FInstalling);
  end;

  FOnInstallDone(Self, Error);
end;

destructor TSimbaPackageManager.Destroy;
var
  Package: TSimbaPackage;
begin
  FreeAndNil(FDownloader);
  for Package in FPackages do
    Package.Free();

  inherited Destroy();
end;

procedure TSimbaPackageManager.Load(OnProgress: TSimbaPackageLoadProgressEvent);
var
  URL: String;
  Package: TSimbaPackage;
  I: Integer;
begin
  for URL in PackageURLs() do
  begin
    if (URL = '') or (Find(URL) <> nil) then
      Continue;

    Package := TSimbaPackage.Create();
    Package.URL := URL;
    Package.Name := PackageName(URL);
    FPackages += [Package];
  end;

  for I := 0 to High(FPackages) do
  begin
    if Assigned(OnProgress) then
      OnProgress(I, Length(FPackages));
    ReadConfig(FPackages[I]);
    LoadRefs(FPackages[I]);
  end;
end;

function TSimbaPackageManager.Add(URL: String; out Error: String): TSimbaPackage;
begin
  Error := '';
  URL := RepositoryURL(URL);
  if (URL = '') then
  begin
    Error := 'Enter a git repository''s URL, or "owner/name" for one on GitHub, such as "Villavu/SRL-T".';
    Exit(nil);
  end;

  Result := Find(URL);
  if (Result = nil) then
  begin
    Result := TSimbaPackage.Create();
    Result.URL := URL;
    Result.Name := PackageName(URL);
    ReadConfig(Result);
    Error := LoadRefs(Result);
    if (Error <> '') then
    begin
      FreeAndNil(Result);
      Exit;
    end;

    FPackages += [Result];
  end;

  SaveConfig(Result);
end;

procedure TSimbaPackageManager.Install(Package: TSimbaPackage; Version, Path: String;
                                       OnLog: TSimbaPackageInstallLogEvent; OnDone: TSimbaPackageInstallDoneEvent);
begin
  if not IsPackageDir(Path) then
  begin
    OnDone(Self, 'Packages must be installed to a directory of their own in Simba''s directory ("%s"), not one of Simba''s own: "%s".'.Format([SimbaEnv.SimbaPath, Path]));
    Exit;
  end;

  FreeAndNil(FDownloader);

  FInstalling := Package;
  FInstallVersion := Version;
  FInstallPath := Path;
  FOnInstallLog := OnLog;
  FOnInstallDone := OnDone;
  FWriting := False;
  FProgressLoggedAt := 0;
  FProgressLogged := '';
  FProgressHeld := '';

  FOnInstallLog(Self, 'Downloading %s from %s'.Format([Version, Package.URL]));

  FDownloader := TSimbaDownloaderGit.Create(Package.URL + '.git', Version, Path);
  FDownloader.OnProgress := @DoDownloadProgress;
  FDownloader.OnWriteProgress := @DoWriteProgress;
  FDownloader.OnFinish := @DoDone;
  FDownloader.Start();
end;

procedure TSimbaPackageManager.Uninstall(Package: TSimbaPackage);
begin
  if (Package.InstalledVersion = '') then
    Exit;
  // packages.ini may be old or edited: a directory no package can own is kept
  if IsPackageDir(Package.InstalledPath) then
    TSimbaDir.DirDelete(Package.InstalledPath, False);

  Package.InstalledVersion := '';
  Package.InstalledPath := '';
  SaveConfig(Package);
end;

procedure TSimbaPackageManager.Remove(Package: TSimbaPackage);
var
  I: Integer;
begin
  if (Package.InstalledVersion <> '') then
    Exit;

  with TIniFile.Create(ConfigFileName()) do
  try
    EraseSection(Package.URL);
  finally
    Free();
  end;

  for I := 0 to High(FPackages) do
    if (FPackages[I] = Package) then
    begin
      Delete(FPackages, I, 1);
      Package.Free();
      Exit;
    end;
end;

procedure DoCreate;
begin
  SimbaPackageManager := TSimbaPackageManager.Create();
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaPackageManager);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_BEFORE_SHOW, @DoCreate, 'SimbaPackageManager');
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'SimbaPackageManager');

end.
