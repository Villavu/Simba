{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------

  Automatically save copies of editor contents to a zipped file.
}
unit simba.ide_scriptbackup;

{$i simba.inc}

interface

uses
  Classes, SysUtils, ExtCtrls,
  simba.base, simba.settings;

type
  TSimbaScriptBackup = class(TComponent)
  protected
    FTimer: TTimer;
    FWorker: TThread;
    FNames: TStringArray;
    FContents: TStringArray;
    FSaved: TStringList; // TabName=CRC of what its zip is known to hold to exit early without opening zip

    procedure BackupTab(TabName, Contents: String);
    procedure BackupTabs;

    procedure DoTimer(Sender: TObject);
    procedure DoSettingChanged(Setting: TSimbaSetting);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

var
  SimbaScriptBackup: TSimbaScriptBackup;

implementation

uses
  Math,
  simba.zip, simba.env, simba.fs, simba.initializations, simba.threading, simba.crc,
  simba.ide_controller, simba.vartype_string;

// each backup is an entry named by its number, BackupsPath/<TabName>.zip
procedure TSimbaScriptBackup.BackupTab(TabName, Contents: String);
var
  ZipName: String;
  Zip: TSimbaZipFile;
  Entry: TZipEntry;
  CRC: UInt32;
begin
  CRC := CRC32(@Contents[1], Length(Contents));
  if (FSaved.Values[TabName] = IntToStr(CRC)) then
    Exit;

  ZipName := TSimbaPath.PathJoin([SimbaEnv.BackupsPath, TabName + '.zip']);
  Zip := nil;
  try
    Zip := TSimbaZipFile.Create();
    if FileExists(ZipName) then
      Zip.Load(ZipName);

    for Entry in Zip.Entries do
      if (Entry.CRC32 = CRC) then
      begin
        FSaved.Values[TabName] := IntToStr(CRC);
        Exit;
      end;

    Zip.AddBytes(Contents.ToBytes(), IntToStr(Zip.Count));
    Zip.Save(ZipName);
  finally
    Zip.Free();
  end;

  FSaved.Values[TabName] := IntToStr(CRC);
  DebugLn('Backed up %s', [TabName]);
end;

procedure TSimbaScriptBackup.BackupTabs;
var
  I: Integer;
begin
  for I := 0 to High(FNames) do
  try
    if (FContents[I] <> '') then
      BackupTab(FNames[I], FContents[I]);
  except
    on E: Exception do
      DebugLn('Failed to backup "%s": %s', [FNames[I], E.Message]);
  end;
end;

// the worker reads FNames and FContents, so they are only replaced once it is done
procedure TSimbaScriptBackup.DoTimer(Sender: TObject);
begin
  if Assigned(FWorker) then
  begin
    if not FWorker.Finished then
      Exit;
    FreeAndNil(FWorker);
  end;

  SimbaController.GetTabContents(FNames, FContents);
  FWorker := RunInThread(@BackupTabs);
end;

procedure TSimbaScriptBackup.DoSettingChanged(Setting: TSimbaSetting);
begin
  FTimer.Interval := Max(1, SimbaSettings.ScriptBackup.Interval.Value) * 60000;
  FTimer.Enabled := SimbaSettings.ScriptBackup.Enabled.Value;
end;

constructor TSimbaScriptBackup.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FTimer := TTimer.Create(Self);
  FTimer.OnTimer := @DoTimer;

  FSaved := TStringList.Create();

  SimbaSettings.RegisterChangeHandler(Self, SimbaSettings.ScriptBackup.Enabled, @DoSettingChanged);
  SimbaSettings.RegisterChangeHandler(Self, SimbaSettings.ScriptBackup.Interval, @DoSettingChanged, True);
end;

destructor TSimbaScriptBackup.Destroy;
begin
  if Assigned(FWorker) then
  begin
    FWorker.WaitFor();
    FreeAndNil(FWorker);
  end;
  FreeAndNil(FSaved);

  inherited Destroy();
end;

procedure DoCreate;
begin
  SimbaScriptBackup := TSimbaScriptBackup.Create(nil);
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaScriptBackup);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_BEFORE_SHOW, @DoCreate, 'ScriptBackup');
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'ScriptBackup');

end.
