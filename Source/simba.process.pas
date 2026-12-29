{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.process;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Process,
  simba.base, simba.baseclass;

type
  // Freeing this doesn't stop the process.
  TSimbaProcess = class(TSimbaBaseClass)
  protected
    FProcess: TProcess;
    FWorkingDir: String;
    FEnv: TStringArray;
    FPiped: Boolean;
    FOutput: String; // taken from the pipes, but not read yet
    FOutputPos: Integer;
    FError: String;

    function GetPID: Integer;
    function GetExitCode: Integer;
    function GetRunning: Boolean;

    procedure AddEnv;
    procedure CheckPiped;
    function ReadPipes: Boolean;
    function TakeOutput(Count: Integer): String;
    function WriteInput(Data: PByte; Count: Integer): Boolean;
  public
    constructor Create(Executable: String; Params: TStringArray); reintroduce;
    destructor Destroy; override;

    procedure Start;
    procedure Terminate;
    function WaitFor(Timeout: Integer = -1): Boolean;

    function Read: String;
    function ReadError: String;
    function ReadBytes: TByteArray;
    function ReadUntil(Seq: String; Timeout: Integer = -1): String;
    function Write(Str: String): Boolean;
    function WriteBytes(Bytes: TByteArray): Boolean;

    // set before Start
    property WorkingDir: String read FWorkingDir write FWorkingDir;
    property Env: TStringArray read FEnv write FEnv;
    property Piped: Boolean read FPiped write FPiped;

    property PID: Integer read GetPID;
    property ExitCode: Integer read GetExitCode;
    property Running: Boolean read GetRunning;
  end;

  // Runs a script with this Simba. Params are name=value
  TSimbaScriptProcess = class(TSimbaProcess)
  public
    constructor Create(Script: String; Params: TStringArray); reintroduce;
  end;

implementation

uses
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  Forms, Math, Pipes,
  simba.nativeinterface, simba.vartype_string;

{$IFDEF WINDOWS}
// Windows passes the parameters as one string. TProcess only adds quotes around spaces,
// and leaves anything that already has a quote alone.
function QuoteParam(const Param: String): String;
var
  C: Char;
  Slashes: Integer;
begin
  if (Param <> '') and (Pos(' ', Param) = 0) and (Pos(#9, Param) = 0) and (Pos('"', Param) = 0) then
    Exit(Param);

  Result := '"';
  Slashes := 0;
  for C in Param do
  begin
    if (C = '\') then
      Inc(Slashes)
    else
    begin
      if (C = '"') then
        Result += StringOfChar('\', Slashes + 1);
      Slashes := 0;
    end;
    Result += C;
  end;
  Result += StringOfChar('\', Slashes) + '"';
end;
{$ENDIF}

function TSimbaProcess.GetPID: Integer;
begin
  Result := FProcess.ProcessID;
end;

function TSimbaProcess.GetExitCode: Integer;
begin
  if (PID = 0) then
    SimbaException('The process has not been started');
  if Running then
    SimbaException('The process has not finished, so there is no exit code yet');

  Result := FProcess.ExitCode;
  {$IFDEF UNIX}
  // FPC returns 0 if it crashed or was killed, which looks like success
  if wifsignaled(FProcess.ExitStatus) then
    Result := -wtermsig(FProcess.ExitStatus);
  {$ENDIF}
end;

function TSimbaProcess.GetRunning: Boolean;
begin
  Result := FProcess.Running;
end;

// Anything in Environment replaces ours, so copy ours first
procedure TSimbaProcess.AddEnv;
var
  I: Integer;
  S: String;
begin
  FProcess.Environment.Clear();
  for I := 1 to GetEnvironmentVariableCount() do
    FProcess.Environment.Add(GetEnvironmentString(I));
  {$IFDEF UNIX}
  TStringList(FProcess.Environment).CaseSensitive := True;
  {$ENDIF}

  for S in FEnv do
  begin
    if (Pos('=', S) = 0) then
      SimbaException('Invalid environment variable "%s". Expected "name=value"', [S]);

    I := FProcess.Environment.IndexOfName(S.Before('='));
    if (I > -1) then
      FProcess.Environment[I] := S
    else
      FProcess.Environment.Add(S);
  end;
end;

procedure TSimbaProcess.CheckPiped;
begin
  if (FProcess.Output = nil) then
    SimbaException('The process must be started with Piped set to read or write');
end;

// Moves what's in the pipes to FOutput and FError, without waiting. False if both were empty
function TSimbaProcess.ReadPipes: Boolean;

  procedure ReadPipe(Pipe: TInputPipeStream; var Str: String);
  var
    Count, Len: Integer;
  begin
    Count := Pipe.NumBytesAvailable;
    if (Count > 0) then
    begin
      Len := Length(Str);
      SetLength(Str, Len + Count);
      Count := Pipe.Read(Str[Len + 1], Count);
      SetLength(Str, Len + Max(Count, 0));

      Result := True;
    end;
  end;

begin
  Result := False;

  ReadPipe(FProcess.Output, FOutput);
  ReadPipe(FProcess.Stderr, FError);
end;

function TSimbaProcess.TakeOutput(Count: Integer): String;
begin
  Result := Copy(FOutput, FOutputPos, Count);

  Inc(FOutputPos, Length(Result));
  if (FOutputPos > Length(FOutput) div 2) then // not every time, as this moves the rest
  begin
    Delete(FOutput, 1, FOutputPos - 1);
    FOutputPos := 1;
  end;
end;

function TSimbaProcess.WriteInput(Data: PByte; Count: Integer): Boolean;
begin
  CheckPiped();

  // writing nothing can look like the end of the input
  Result := Running and ((Count = 0) or (FProcess.Input.Write(Data^, Count) = Count));
end;

constructor TSimbaProcess.Create(Executable: String; Params: TStringArray);
var
  Param: String;
begin
  inherited Create();

  FOutputPos := 1;
  FProcess := TProcess.Create(nil);
  FProcess.Executable := Executable;
  FProcess.PipeBufferSize := 1024 * 1024;
  for Param in Params do
    FProcess.Parameters.Add({$IFDEF WINDOWS}QuoteParam(Param){$ELSE}Param{$ENDIF});
end;

destructor TSimbaProcess.Destroy;
begin
  FreeAndNil(FProcess);

  inherited Destroy();
end;

procedure TSimbaProcess.Start;
begin
  if (PID <> 0) then
    SimbaException('The process has already been started');
  if (FWorkingDir <> '') and (not DirectoryExists(FWorkingDir)) then
    SimbaException('Failed to start "%s": WorkingDir "%s" does not exist', [FProcess.Executable, FWorkingDir]);

  FProcess.CurrentDirectory := FWorkingDir;
  if (Length(FEnv) > 0) then
    AddEnv();
  if FPiped then
    FProcess.Options := [poUsePipes, poNoConsole]; // without poNoConsole an empty console pops up

  try
    FProcess.Execute();
  except
    on E: Exception do
      SimbaException('Failed to start "%s": %s', [FProcess.Executable, {$IFDEF WINDOWS}SysErrorMessage(GetLastOSError()){$ELSE}E.Message{$ENDIF}]);
  end;

  {$IFDEF UNIX}
  // programs started after this would get a copy, which keeps the pipes open after we close ours
  if FPiped then
  begin
    SimbaNativeInterface.SetHandleInheritable(FProcess.Input.Handle, False);
    SimbaNativeInterface.SetHandleInheritable(FProcess.Output.Handle, False);
    SimbaNativeInterface.SetHandleInheritable(FProcess.Stderr.Handle, False);
  end;
  {$ENDIF}
end;

procedure TSimbaProcess.Terminate;
begin
  if Running then
  begin
    FProcess.Terminate(1);
    WaitFor(); // Windows doesn't wait for it
  end;
end;

function TSimbaProcess.WaitFor(Timeout: Integer): Boolean;
var
  T: UInt64;
  HadOutput: Boolean;
begin
  if (PID = 0) then
    SimbaException('The process has not been started');
  T := GetTickCount64();

  while Running do
  begin
    // the process can't finish if a pipe is full, so keep emptying them
    HadOutput := (FProcess.Output <> nil) and ReadPipes();
    if (Timeout > -1) and (GetTickCount64() - T >= Timeout) then
      Exit(False);
    if not HadOutput then
      FProcess.WaitOnExit(10);
  end;

  Result := True;
end;

function TSimbaProcess.Read: String;
begin
  CheckPiped();

  ReadPipes();
  Result := TakeOutput(Length(FOutput));
end;

function TSimbaProcess.ReadError: String;
begin
  CheckPiped();

  ReadPipes();
  Result := FError;
  FError := '';
end;

function TSimbaProcess.ReadBytes: TByteArray;
begin
  Result := Read().ToBytes();
end;

function TSimbaProcess.ReadUntil(Seq: String; Timeout: Integer): String;
var
  T: UInt64;
  I: Integer;
  Finished: Boolean;
begin
  CheckPiped();
  if (Seq = '') then
    SimbaException('Seq is empty');

  T := GetTickCount64();
  repeat
    Finished := not Running; // before ReadPipes, or the last output could be missed
    ReadPipes();

    I := Pos(Seq, FOutput, FOutputPos);
    if (I > 0) then
      Exit(TakeOutput(I + Length(Seq) - FOutputPos));

    SimbaNativeInterface.PreciseSleep(1);
  until Finished or ((Timeout > -1) and (GetTickCount64() - T >= Timeout));

  Result := '';
end;

function TSimbaProcess.Write(Str: String): Boolean;
begin
  Result := WriteInput(PByte(Str), Length(Str));
end;

function TSimbaProcess.WriteBytes(Bytes: TByteArray): Boolean;
begin
  Result := WriteInput(PByte(Bytes), Length(Bytes));
end;

constructor TSimbaScriptProcess.Create(Script: String; Params: TStringArray);
var
  Param: String;
begin
  inherited Create(Application.ExeName, []);

  // added here so they aren't quoted: FPC programs, like us, don't read \" or \\ the usual way
  for Param in Params do
  begin
    if (Pos('=', Param) = 0) then
      SimbaException('Invalid script parameter "%s". Expected "name=value"', [Param]);

    FProcess.Parameters.Add('--' + Param.TrimLeft(['-']));
  end;
  FProcess.Parameters.Add('--run');
  FProcess.Parameters.Add(Script);

  FWorkingDir := Application.Location;
end;

end.
