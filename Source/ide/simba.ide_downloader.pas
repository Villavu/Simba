{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Download a URL on another thread, either into `FileName` or `Data` if filename is empty.
  TSimbaDownloaderGit, apart from it, gets a git repository's tag or branch, writing only what changed.
  TSimbaDownloaderGitRefs lists a git repository's tags and branches.
}
unit simba.ide_downloader;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  simba.httpclient,
  simba.git;

type
  TSimbaDownloaderProgressEvent = procedure(Sender: TObject; Done, Size: Int64) of object;

  TSimbaDownloader = class(TThread)
  protected
    FClient: TSimbaHTTPClient;
    FURL: String;
    FFileName: String;
    FData: String;
    FError: String;
    FDone: Int64;
    FSize: Int64;
    FLastProgress: UInt64;

    FOnProgress: TSimbaDownloaderProgressEvent;
    FOnFinish: TNotifyEvent;

    procedure DoDownloadProgress(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean);
    procedure DoProgress;
    procedure DoFinished;

    procedure Execute; override;
  public
    constructor Create(URL: String; FileName: String = ''); reintroduce;
    destructor Destroy; override;

    property FileName: String read FFileName;
    property Data: String read FData;
    property Error: String read FError; // '' if it succeeded

    property OnProgress: TSimbaDownloaderProgressEvent read FOnProgress write FOnProgress;
    property OnFinish: TNotifyEvent read FOnFinish write FOnFinish;
  end;

  // The files of a tag or branch of the git repository at URL, written into OutputDir.
  // only files that differ (or dont exist are copied in)
  TSimbaDownloaderGit = class(TThread)
  protected
    FClient: TSimbaHTTPClient;
    FURL: String;
    FRef: String;
    FOutputDir: String;
    FError: String;
    FDone: Int64;
    FSize: Int64;
    FLastProgress: UInt64;

    FOnProgress: TSimbaDownloaderProgressEvent;
    FOnWriteProgress: TSimbaDownloaderProgressEvent;
    FOnFinish: TNotifyEvent;

    procedure DoDownloadProgress(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean);
    procedure DoProgress;
    procedure DoWriteProgress;
    procedure DoFinished;

    procedure Execute; override;
  public
    constructor Create(AURL, ARef, AOutputDir: String); reintroduce;
    destructor Destroy; override;

    property Error: String read FError; // '' if it succeeded

    property OnProgress: TSimbaDownloaderProgressEvent read FOnProgress write FOnProgress;
    property OnWriteProgress: TSimbaDownloaderProgressEvent read FOnWriteProgress write FOnWriteProgress;
    property OnFinish: TNotifyEvent read FOnFinish write FOnFinish;
  end;

  // The tags and branches of the git repository at URL.
  TSimbaDownloaderGitRefs = class(TThread)
  protected
    FClient: TSimbaHTTPClient;
    FURL: String;
    FRefs: TGitRefs;
    FError: String;

    FOnFinish: TNotifyEvent;

    procedure DoDownloadProgress(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean);
    procedure DoFinished;

    procedure Execute; override;
  public
    constructor Create(AURL: String); reintroduce;
    destructor Destroy; override;

    property Refs: TGitRefs read FRefs;
    property Error: String read FError; // '' if it succeeded
    property OnFinish: TNotifyEvent read FOnFinish write FOnFinish;
  end;

implementation

uses
  simba.fs;

procedure TSimbaDownloader.DoDownloadProgress(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean);
var
  Time: UInt64;
begin
  Abort := Terminated;

  FDone := Done;
  FSize := Total;

  Time := GetTickCount64();
  if Assigned(FOnProgress) and (Time - FLastProgress >= 250) then
  begin
    FLastProgress := Time;
    Synchronize(@DoProgress);
  end;
end;

procedure TSimbaDownloader.DoProgress;
begin
  if not Terminated then
    FOnProgress(Self, FDone, FSize);
end;

procedure TSimbaDownloader.DoFinished;
begin
  if Assigned(FOnFinish) and not Terminated then
    FOnFinish(Self);
end;

procedure TSimbaDownloader.Execute;
var
  Response: TSimbaHTTPResponse;
begin
  try
    if (FFileName <> '') then
      Response := FClient.DownloadFile(FURL, FFileName)
    else
    begin
      Response := FClient.Get(FURL);
      FData := Response.Body;
    end;
    // progress is throttled, so it may not have shown the end
    if Assigned(FOnProgress) then
      Synchronize(@DoProgress);

    if (Response.Status <> HTTP_OK) then
      SimbaException('Server replied %d', [Response.Status]);
  except
    on E: Exception do
      FError := E.Message;
  end;

  if (FError <> '') or Terminated then
  begin
    FData := '';
    if (FFileName <> '') then
      DeleteFile(FFileName);
  end;

  if not Terminated then
    Synchronize(@DoFinished);
end;

constructor TSimbaDownloader.Create(URL: String; FileName: String);
begin
  inherited Create(True);

  FURL := URL;
  FFileName := FileName;
  FClient := TSimbaHTTPClient.Create();
  FClient.OnProgress := @DoDownloadProgress;
end;

destructor TSimbaDownloader.Destroy;
begin
  inherited Destroy();

  FreeAndNil(FClient);
end;

procedure TSimbaDownloaderGit.DoDownloadProgress(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean);
var
  Time: UInt64;
begin
  Abort := Terminated;

  FDone := Done;
  FSize := Total;

  Time := GetTickCount64();
  if Assigned(FOnProgress) and (Time - FLastProgress >= 250) then
  begin
    FLastProgress := Time;
    Synchronize(@DoProgress);
  end;
end;

procedure TSimbaDownloaderGit.DoProgress;
begin
  if not Terminated then
    FOnProgress(Self, FDone, FSize);
end;

procedure TSimbaDownloaderGit.DoWriteProgress;
begin
  if not Terminated then
    FOnWriteProgress(Self, FDone, FSize);
end;

procedure TSimbaDownloaderGit.DoFinished;
begin
  if Assigned(FOnFinish) and not Terminated then
    FOnFinish(Self);
end;

procedure TSimbaDownloaderGit.Execute;
var
  Files: TGitFileArray;
  Dests: TStringArray;
  I: Integer;
  Time: UInt64;
begin
  try
    Files := GitGetFiles(FClient, FURL, FRef);
    // progress is throttled, so it may not have shown the end
    if Assigned(FOnProgress) then
      Synchronize(@DoProgress);

    SetLength(Dests, Length(Files));
    FSize := 0;
    for I := 0 to High(Files) do
    begin
      Dests[I] := ExpandFileName(FOutputDir + SetDirSeparators(Files[I].Path));
      if not TSimbaPath.PathIsInDir(Dests[I], FOutputDir) then
        SimbaException('"%s" leaves the directory', [Files[I].Path]);
      FSize += Length(Files[I].Data);
    end;

    if not TSimbaDir.DirCreate(FOutputDir) then
      SimbaException('Cannot create "%s"', [FOutputDir]);

    FDone := 0;
    for I := 0 to High(Files) do
    begin
      if Terminated then
        SimbaException('Cancelled');

      if (TSimbaFile.FileSize(Dests[I]) <> Length(Files[I].Data)) or
         (TSimbaFile.FileRead(Dests[I]) <> Files[I].Data) then
      begin
        TSimbaDir.DirCreate(ExtractFileDir(Dests[I]));
        if not TSimbaFile.FileWrite(Dests[I], Files[I].Data) then
          SimbaException('Cannot write "%s"', [Dests[I]]);
      end;

      FDone += Length(Files[I].Data);
      Time := GetTickCount64();
      if Assigned(FOnWriteProgress) and ((Time - FLastProgress >= 1000) or (I = High(Files))) then
      begin
        FLastProgress := Time;
        Synchronize(@DoWriteProgress);
      end;
    end;
  except
    on E: Exception do
      FError := E.Message;
  end;

  if not Terminated then
    Synchronize(@DoFinished);
end;

constructor TSimbaDownloaderGit.Create(AURL, ARef, AOutputDir: String);
begin
  inherited Create(True);

  FURL := AURL;
  FRef := ARef;
  FOutputDir := TSimbaPath.PathIncludeTrailingSep(ExpandFileName(AOutputDir));
  FClient := TSimbaHTTPClient.Create();
  FClient.OnProgress := @DoDownloadProgress;
end;

destructor TSimbaDownloaderGit.Destroy;
begin
  inherited Destroy();

  FreeAndNil(FClient);
end;

procedure TSimbaDownloaderGitRefs.DoDownloadProgress(Sender: Pointer; URL: String; Done, Total: Int64; var Abort: Boolean);
begin
  Abort := Terminated;
end;

procedure TSimbaDownloaderGitRefs.DoFinished;
begin
  if Assigned(FOnFinish) and not Terminated then
    FOnFinish(Self);
end;

procedure TSimbaDownloaderGitRefs.Execute;
begin
  try
    FRefs := GitGetRefs(FClient, FURL);
  except
    on E: Exception do
      FError := E.Message;
  end;

  if not Terminated then
    Synchronize(@DoFinished);
end;

constructor TSimbaDownloaderGitRefs.Create(AURL: String);
begin
  inherited Create(True);

  FURL := AURL;
  FClient := TSimbaHTTPClient.Create();
  FClient.OnProgress := @DoDownloadProgress;
end;

destructor TSimbaDownloaderGitRefs.Destroy;
begin
  inherited Destroy();

  FreeAndNil(FClient);
end;

end.
