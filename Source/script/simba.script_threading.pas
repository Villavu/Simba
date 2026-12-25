{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.script_threading;

{$i simba.inc}

interface

uses
  Classes, SysUtils, syncobjs,
  lptypes, lpvartypes, lpinterpreter, lpcompiler,
  simba.base, simba.baseclass;

type
  // The script's TThread. Each script object holds a reference, and the thread its own while running.
  //
  // Terminate and Terminated hide TThread's, as FPC would skip Execute if terminated before it runs.
  TSimbaScriptSpawnedThread = class(TSimbaBaseThread)
  protected
    FEmitter: TLapeCodeEmitter;
    FCodeRunner: TLapeCodeRunner;
    FExecute: TMethod;
    FExecuteParams: TByteArray; // nil once run, else we will call dispose
    FDisposeParams: Pointer; // _Dispose(var Params), nil if there is nothing to release
    FOnFinish: TMethod;
    FRefCount: Int32;
    FTerminated: Boolean;
    FFatalException: String;
    FDone: TSimpleEvent; // FPC's WaitForThreadTerminate ignores the timeout on Unix

    // The method releases Params. An exception is stored in FatalException
    procedure RunMethod(const Method: TMethod; const Params; ParamsSize: Int32);
    procedure Execute; override;

    procedure SetName(Value: String);
    procedure SetOnFinish(Value: TMethod);
  public
    // Takes Params from the caller, who holds the first reference
    constructor Create(Emitter: TLapeCodeEmitter; const Method: TMethod; var Params; ParamsSize: Int32; DisposeParams: Pointer); reintroduce;
    destructor Destroy; override;

    procedure IncRef;
    procedure DecRef;

    procedure Start;
    procedure Terminate;
    procedure Stop; override;
    function WaitFor(Timeout: UInt32 = INFINITE): Boolean;
    function ToString: String; override;

    class function Current: TSimbaScriptSpawnedThread;

    property Name: String read FName write SetName;
    property Terminated: Boolean read FTerminated;
    property FatalException: String read FFatalException;
    property OnFinish: TMethod read FOnFinish write SetOnFinish;
  end;

// Adds `new TThread(@Proc, Args...)`
procedure InitializeThreading(Compiler: TLapeCompiler);

implementation

uses
  lpmessages, lpinterpreter_types, lptree, lpvartypes_record, lpeval, lpinternalmethods,
  simba.vartype_string, simba.script_classwrapper;

type
  TThreadWrapper = specialize TClassWrapper<TSimbaScriptSpawnedThread>;
  PThreadWrapper = ^TThreadWrapper;

  TLapeTree_InternalMethod_SimbaNew = class(TLapeTree_InternalMethod_New)
  protected
    // The method to run, checked to be one a thread can
    function ResolveProc: TLapeType_Method;
    function CompileThread: TResVar;
  public
    function Compile: TResVar; override;
  end;

// A script method's pointer is its offset in the emitter's code
function IsScriptMethod(Emitter: TLapeCodeEmitter; Code: Pointer): Boolean;
begin
  Result := (PtrUInt(Code) < PtrUInt(Emitter.CodeLen)) and (POpCode(Emitter.Code + PtrUInt(Code))^ = ocFrame);
end;

procedure TSimbaScriptSpawnedThread.RunMethod(const Method: TMethod; const Params; ParamsSize: Int32);
begin
  try
    FCodeRunner.Write(Method.Data, SizeOf(Pointer));
    FCodeRunner.Write(Params, ParamsSize);
    FCodeRunner.Run(TCodePos(Method.Code));
  except
    on E: Exception do
    begin
      if (FFatalException <> '') then
        Exit; // OnFinish raised too, keep the first
      if (E is lpException) then
        FFatalException := lpException(E).Error
      else
        FFatalException := E.Message;
    end;
  end;
end;

procedure TSimbaScriptSpawnedThread.Execute;
var
  Thread: Pointer = nil; // TThreadWrapper, which allocates if nil
begin
  try
    RunMethod(FExecute, Pointer(FExecuteParams)^, Length(FExecuteParams));
    FExecuteParams := nil;

    if Assigned(FOnFinish.Code) then
    begin
      IncRef(); // for Thread, the script will DecRef when it releases it
      PThreadWrapper(@Thread)^.Instance := Self;
      RunMethod(FOnFinish, Thread, SizeOf(Thread));
    end;
  finally
    FDone.SetEvent();
    DecRef();
  end;
end;

procedure TSimbaScriptSpawnedThread.SetName(Value: String);
begin
  FName := Value;
  NameThreadForDebugging(FName, ThreadID);
end;

procedure TSimbaScriptSpawnedThread.SetOnFinish(Value: TMethod);
begin
  if FStarted then
    SimbaException('OnFinish must be set before the thread is started');
  if Assigned(Value.Code) and (not IsScriptMethod(FEmitter, Value.Code)) then
    SimbaException('OnFinish must be a script method');

  FOnFinish := Value;
end;

constructor TSimbaScriptSpawnedThread.Create(Emitter: TLapeCodeEmitter; const Method: TMethod; var Params; ParamsSize: Int32; DisposeParams: Pointer);
begin
  inherited Create();

  FRefCount := 1;
  FEmitter := Emitter;
  FCodeRunner := TLapeCodeRunner.Create(Emitter, 512 * 1024); // ~5000 calls deep
  FDone := TSimpleEvent.Create();

  FExecute := Method;
  SetLength(FExecuteParams, ParamsSize);
  Move(Params, Pointer(FExecuteParams)^, ParamsSize);
  FillChar(Params, ParamsSize, 0); // the thread owns them now, so the script doesn't release them
  FDisposeParams := DisposeParams;
end;

destructor TSimbaScriptSpawnedThread.Destroy;
begin
  inherited Destroy(); // first, it waits for the thread

  try
    // never run, so nothing has released the parameters
    if (FExecuteParams <> nil) and (FDisposeParams <> nil) then
    begin
      FCodeRunner.Write(FExecuteParams, SizeOf(Pointer));
      FCodeRunner.Run(TCodePos(FDisposeParams));
    end;
  finally
    FreeAndNil(FCodeRunner);
    FreeAndNil(FDone);
  end;
end;

procedure TSimbaScriptSpawnedThread.IncRef;
begin
  InterLockedIncrement(FRefCount);
end;

procedure TSimbaScriptSpawnedThread.DecRef;
begin
  if (InterLockedDecrement(FRefCount) > 0) then
    Exit;

  // Destroy waits for the thread, so the thread can't call it
  if (GetCurrentThreadID() = ThreadID) then
    FreeOnTerminate := True
  else
    Free();
end;

procedure TSimbaScriptSpawnedThread.Start;
begin
  if FStarted then
    SimbaException('Thread has already been started');

  IncRef(); // the thread's own, released by Execute
  inherited Start();
end;

procedure TSimbaScriptSpawnedThread.Terminate;
begin
  FTerminated := True;
end;

procedure TSimbaScriptSpawnedThread.Stop;
begin
  FTerminated := True;
  inherited Stop();

  FCodeRunner.Stop();
end;

function TSimbaScriptSpawnedThread.WaitFor(Timeout: UInt32): Boolean;
begin
  if not FStarted then
    SimbaException('Thread has not been started');

  Result := (Timeout = INFINITE) or (FDone.WaitFor(Timeout) = wrSignaled);
  if Result and (not Finished) then // Unix: a second join is undefined
    inherited WaitFor();
end;

function TSimbaScriptSpawnedThread.ToString: String;
begin
  Result := 'TThread(Name="%s", Running=%s, Terminated=%s'.Format([FName, BoolToStr(Running(), True), BoolToStr(FTerminated, True)]);
  if (FFatalException <> '') then
    Result := Result + ', FatalException="' + FFatalException + '"';
  Result := Result + ')';
end;

class function TSimbaScriptSpawnedThread.Current: TSimbaScriptSpawnedThread;
begin
  Result := nil;
  if (TThread.CurrentThread is TSimbaScriptSpawnedThread) then
    Result := TSimbaScriptSpawnedThread(TThread.CurrentThread);
end;

function TLapeTree_InternalMethod_SimbaNew.ResolveProc: TLapeType_Method;
var
  ProcType: TLapeType;
  Overload: TLapeGlobalVar;
  ArgTypes: TLapeTypeArray;
  i: Integer;
begin
  if (FParams.Count < 2) then
    LapeExceptionFmt(lpeWrongNumberParams, [1], DocPos);

  ProcType := FParams[1].resType();
  if (ProcType is TLapeType_OverloadedMethod) then
  begin
    SetLength(ArgTypes, FParams.Count - 2);
    for i := 0 to High(ArgTypes) do
      ArgTypes[i] := FParams[i + 2].resType();

    Overload := TLapeType_OverloadedMethod(ProcType).getMethod(ArgTypes);
    if (Overload = nil) then
      LapeException('No overload of the thread method matches these arguments', FParams[1].DocPos);
    ProcType := Overload.VarType;
  end;

  if (not (ProcType is TLapeType_Method)) then
    LapeException('Thread method expected', FParams[1].DocPos);
  Result := TLapeType_Method(ProcType);

  if (Result.Res <> nil) then
    LapeException('Thread method must be a procedure', FParams[1].DocPos);
  if (Result.ImplicitParams > 0) then
    LapeException('Thread method cannot use the variables of the method it is nested in', FParams[1].DocPos);
  if (Result.Params.Count <> FParams.Count - 2) then
    LapeExceptionFmt(lpeWrongNumberParams, [Result.Params.Count + 1], DocPos);
end;

// Compiles to:
//   Method := @Proc; // or Objectify(@Proc) if a plain procedure
//   Args: record Arg0: Param0Type; ..; end;
//   Args.Arg0 := <first argument>; ..
//   Result := _ThreadCreate(Method, Args, SizeOf(Args), _Dispose<record>);
function TLapeTree_InternalMethod_SimbaNew.CompileThread: TResVar;
var
  Proc: TLapeType_Method;
  Args: TLapeType_Record;
  MethodVar, ArgsVar, Field, Dispose: TResVar;
  i: Integer;

  // Frees Arg
  function AddressOf(Arg: TLapeTree_ExprBase; Index: Integer): TLapeTree_ExprBase;
  var
    Param: TLapeParameter;
    ArgVar, Address: TResVar;
  begin
    try
      Param := Proc.Params[Index];

      ArgVar := Arg.Compile();
      if (Param.ParType in [lptVar, lptOut]) and (not ArgVar.Writeable) then
        LapeException(lpeVariableExpected, Arg.DocPos);
      if (ArgVar.VarPos.MemPos = mpVar) and (ArgVar.VarPos.LocalVar is TLapeTempVar) then
        LapeExceptionFmt('Argument %d is passed by reference, so must be a variable', [Index + 1], Arg.DocPos);
      if (not Param.VarType.Equals(ArgVar.VarType)) then
        LapeExceptionFmt(lpeVariableOfTypeExpected, [Param.VarType.AsString, ArgVar.VarType.AsString], Arg.DocPos);

      Address := _ResVar.New(FCompiler.getTempVar(ltPointer));
      FCompiler.Emitter._Eval(getEvalProc(op_Addr, ltUnknown, ltUnknown), Address, ArgVar, NullResVar, Arg.DocPos);
    finally
      Arg.Free();
    end;

    Result := TLapeTree_ResVar.Create(Address, Self);
  end;

  // Frees Source
  procedure Assign(Dest: TResVar; Source: TLapeTree_ExprBase);
  begin
    with TLapeTree_Operator.Create(op_Assign, Self) do
    try
      Left := TLapeTree_ResVar.Create(Dest, Self);
      Right := Source;
      Compile();
    finally
      Free();
    end;
  end;

begin
  Proc := ResolveProc();

  Args := TLapeType_Record(FCompiler.addManagedType(TLapeType_Record.Create(FCompiler, nil, '')));
  for i := 0 to Proc.Params.Count - 1 do
  begin
    if (Proc.Params[i].VarType = nil) then
      LapeExceptionFmt('Thread method parameter %d needs a type', [i + 1], DocPos);

    if (Proc.Params[i].ParType in Lape_RefParams) then
      Args.addField(FCompiler.getBaseType(ltPointer), 'Arg' + IntToStr(i))
    else
      Args.addField(Proc.Params[i].VarType, 'Arg' + IntToStr(i));
  end;

  // FParams: [TThread, @Proc, Arg0, ..]
  MethodVar := _ResVar.New(FCompiler.getTempVar(Proc));
  MethodVar.Writeable := True;
  Assign(MethodVar, FParams.Delete(1));

  // A plain procedure as a method of object, so there is always a Self
  if (not (Proc is TLapeType_MethodOfObject)) then
    with TLapeTree_InternalMethod_Objectify.Create(Self) do
    try
      addParam(TLapeTree_ResVar.Create(MethodVar, Self));
      MethodVar := Compile();
    finally
      Free();
    end;
  Assert(Args.Size + SizeOf(Pointer) = TLapeType_Method(MethodVar.VarType).ParamSize); // Self is not in Args
  MethodVar.VarType := FCompiler.getGlobalType('TMethod');

  if (Args.Size > 0) then
    ArgsVar := _ResVar.New(FCompiler.getTempVar(Args))
  else
    ArgsVar := _ResVar.New(FCompiler.getTempVar(ltPointer)); // unused, but a variable can't be empty
  ArgsVar.Writeable := True;

  for i := 0 to Proc.Params.Count - 1 do
  begin
    Field := ArgsVar;
    Field.VarType := Args.FieldMap.ItemsI[i].FieldType;
    Field.IncOffset(Args.FieldMap.ItemsI[i].Offset);

    if (Proc.Params[i].ParType in Lape_RefParams) then
      Assign(Field, AddressOf(FParams.Delete(1), i))
    else
      Assign(Field, FParams.Delete(1));
  end;

  Dispose := GetMagicMethodOrNil(FCompiler, '_Dispose', [Args]); // nil if nothing in the record is managed

  with TLapeTree_Invoke.Create('_ThreadCreate', Self) do
  try
    addParam(TLapeTree_ResVar.Create(MethodVar, Self));
    addParam(TLapeTree_ResVar.Create(ArgsVar, Self));
    addParam(TLapeTree_Integer.Create(Args.Size, Self));
    addParam(TLapeTree_ResVar.Create(Dispose, Self));
    Result := Compile();
  finally
    Free();
  end;
end;

function TLapeTree_InternalMethod_SimbaNew.Compile: TResVar;
begin
  if (resType() = FCompiler.getGlobalType('TThread')) then
    Result := CompileThread()
  else
    Result := inherited;
end;

procedure InitializeThreading(Compiler: TLapeCompiler);
begin
  Compiler.InternalMethodMap['New'] := TLapeTree_InternalMethod_SimbaNew;
end;

end.

