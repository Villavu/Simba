{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.baseclass;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base;

type
  TSimbaBaseClass = class
  protected
    FName: String;
    FFreeOnTerminate: Boolean;

    procedure NotifyUnfreed; virtual;

    function GetName: String;
    procedure SetName(Value: String);
  public
    constructor Create;
    destructor Destroy; override;

    function GetSelf: TSimbaBaseClass;

    property Name: String read GetName write SetName;
    property FreeOnTerminate: Boolean read FFreeOnTerminate write FFreeOnTerminate;
  end;

  TSimbaBaseThread = class(TThread)
  protected
    FName: String;
    FStarted: Boolean; // Suspended can still be True when the thread is already running

    procedure NotifyUnfreed; virtual; // also used for unfinished
  public
    constructor Create; reintroduce; virtual;
    destructor Destroy; override;

    procedure Start;
    // At script end: Terminate, and whatever else ends the thread sooner
    procedure Stop; virtual;
    function Running: Boolean;

    property Terminated;
  end;

  procedure PrintUnfreedObjects;
  procedure PrintUnfinishedThreads;
  procedure PrintUnfreedThreads;

  // Lists and stops running threads, waiting up to Timeout ms for them to finish.
  procedure StopThreads(Timeout: Int32);

implementation

uses
  simba.containers;

type
  TTrackedObjects = specialize TSimbaThreadsafeObjectList<TSimbaBaseClass>;
  TTrackedThreads = specialize TSimbaThreadsafeObjectList<TSimbaBaseThread>;

var
  TrackedObjects: TTrackedObjects;
  TrackedThreads: TTrackedThreads;

procedure PrintUnfreedObjects;
var
  NeedHeader: Boolean = True;
begin
  TrackedObjects.Lock();
  try
    while (TrackedObjects.Count > 0) do
    begin
      if not TrackedObjects.First.FreeOnTerminate then
      begin
        if NeedHeader then
          DebugLn(DEBUG_YELLOW + 'The following objects were not freed:' + DEBUG_RESET);
        NeedHeader := False;

        TrackedObjects.First.NotifyUnfreed();
      end;

      TrackedObjects.First.Free();
    end;
  finally
    TrackedObjects.Unlock();
  end;
end;

procedure PrintUnfinishedThreads;
var
  NeedHeader: Boolean = True;
  I: Integer;
begin
  TrackedThreads.Lock();
  try
    for I := 0 to TrackedThreads.Count - 1 do
      if TrackedThreads[I].Running then
      begin
        if NeedHeader then
          DebugLn(DEBUG_YELLOW + 'The following threads could not be stopped:' + DEBUG_RESET);
        NeedHeader := False;

        TrackedThreads[I].NotifyUnfreed();
      end;
  finally
    TrackedThreads.Unlock();
  end;
end;

procedure PrintUnfreedThreads;
var
  NeedHeader: Boolean = True;
begin
  TrackedThreads.Lock();
  try
    while (TrackedThreads.Count > 0) do
    begin
      if TrackedThreads.First.Finished and (not TrackedThreads.First.FreeOnTerminate) then
      begin
        if NeedHeader then
          DebugLn(DEBUG_YELLOW + 'The following threads were not freed:' + DEBUG_RESET);
        NeedHeader := False;

        TrackedThreads.First.NotifyUnfreed();
      end;

      if TrackedThreads.First.FreeOnTerminate then
        TrackedThreads.Delete(TrackedThreads.First)
      else
        TrackedThreads.First.Free();
    end;
  finally
    TrackedThreads.Unlock();
  end;
end;

procedure StopThreads(Timeout: Int32);

  function AnyRunning: Boolean;
  var
    I: Integer;
  begin
    TrackedThreads.Lock();
    try
      for I := 0 to TrackedThreads.Count - 1 do
        if TrackedThreads[I].Running then
          Exit(True);
      Result := False;
    finally
      TrackedThreads.Unlock();
    end;
  end;

var
  NeedHeader: Boolean = True;
  I: Integer;
  Deadline: UInt64;
begin
  TrackedThreads.Lock();
  try
    for I := 0 to TrackedThreads.Count - 1 do
      if TrackedThreads[I].Running then
      begin
        if NeedHeader then
          DebugLn(DEBUG_YELLOW + 'The following threads were still running and have been terminated:' + DEBUG_RESET);
        NeedHeader := False;

        TrackedThreads[I].NotifyUnfreed();
        TrackedThreads[I].Stop();
      end;
  finally
    TrackedThreads.Unlock();
  end;

  // unlocked: a finishing thread needs the lock to leave the list
  Deadline := GetTickCount64() + Timeout;
  while AnyRunning() and (GetTickCount64() < Deadline) do
    Sleep(5);
end;

procedure TSimbaBaseClass.NotifyUnfreed;
begin
  DebugLn(DEBUG_YELLOW + '  ' + ClassName + ' (' + HexStr(Self) + ')' + IfThen(Name <> '', ' "' + Name + '"', '') + DEBUG_RESET);
end;

function TSimbaBaseClass.GetName: String;
begin
  Result := FName;
end;

procedure TSimbaBaseClass.SetName(Value: String);
begin
  FName := Value;
end;

constructor TSimbaBaseClass.Create;
begin
  inherited Create();

  if (TrackedObjects <> nil) then
    TrackedObjects.Add(Self);
end;

destructor TSimbaBaseClass.Destroy;
begin
  if (TrackedObjects <> nil) then
    TrackedObjects.Delete(Self);

  inherited Destroy();
end;

function TSimbaBaseClass.GetSelf: TSimbaBaseClass;
begin
  Result := Self;
end;

procedure TSimbaBaseThread.NotifyUnfreed;
begin
  DebugLn(DEBUG_YELLOW + '  ' + ClassName + ' (' + HexStr(Self) + ')' + IfThen(FName <> '', ' "' + FName + '"', '') + DEBUG_RESET);
end;

constructor TSimbaBaseThread.Create;
begin
  inherited Create(True, DefaultStackSize div 2);

  if (TrackedThreads <> nil) then
    TrackedThreads.Add(Self);
end;

destructor TSimbaBaseThread.Destroy;
begin
  {$IFDEF WINDOWS}
  // The thread still uses the object after setting Finished, and TThread only waits if it is not set
  if FStarted and (GetCurrentThreadID() <> ThreadID) then
    WaitFor();
  {$ENDIF}

  inherited Destroy();

  if (TrackedThreads <> nil) then
    TrackedThreads.Delete(Self);
end;

procedure TSimbaBaseThread.Start;
begin
  FStarted := True;

  inherited Start();
end;

procedure TSimbaBaseThread.Stop;
begin
  Terminate();
end;

function TSimbaBaseThread.Running: Boolean;
begin
  Result := FStarted and (not Finished);
end;

initialization
  TrackedObjects := TTrackedObjects.Create();
  TrackedThreads := TTrackedThreads.Create();

finalization
  // Dont free the objects, this is only for tracking leaks.
  FreeAndNil(TrackedObjects);

  if (TrackedThreads <> nil) then
  begin
    while (TrackedThreads.Count > 0) do
      TrackedThreads.First.Free();
    FreeAndNil(TrackedThreads);
  end;

end.
