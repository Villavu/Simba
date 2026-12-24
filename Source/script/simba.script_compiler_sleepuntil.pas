{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.script_compiler_sleepuntil;

{$i simba.inc}

interface

uses
  classes, sysutils,
  lpcompiler;

procedure InitializeSleepUntil(Compiler: TLapeCompiler);

implementation

uses
  lptypes, lptree, lpvartypes, lpmessages;

type
  TLapeTree_SleepUntil_Operator = class(TLapeTree_Operator) // Dont take ownership of FLeft
  protected
    procedure setLeft(Node: TLapeTree_ExprBase); override;
  end;

  TLapeTree_InternalMethod_SleepUntil = class(TLapeTree_InternalMethod)
  public
    function resType: TLapeType; override;
    function Compile: TResVar; override;
  end;

procedure TLapeTree_SleepUntil_Operator.setLeft(Node: TLapeTree_ExprBase);
begin
  FLeft := Node;
end;

function TLapeTree_InternalMethod_SleepUntil.resType: TLapeType;
begin
  if (FResType = nil) then
    FResType := FCompiler.getBaseType(ltBoolean);

  Result := inherited;
end;

// Compiles to:
//   Limit := PerformanceTime() + Timeout;
//   while (not (Result := Condition)) and (PerformanceTime() < Limit) do
//     PreciseSleep(Min(Interval, Limit - PerformanceTime()));
function TLapeTree_InternalMethod_SleepUntil.Compile: TResVar;
var
  Loop: TLapeTree_While;
  Condition, Assignment, NotResult, InTime, LoopCondition, Remaining: TLapeTree_Operator;
  SleepCall, MinCall: TLapeTree_Invoke;
  Interval, Timeout, Limit: TResVar;
begin
  Result := NullResVar;

  if (FParams.Count <> 3) then
    LapeException('Expected three parameters (Condition, Interval, Timeout)', DocPos);
  if isEmpty(FParams[0]) or (FParams[0].resType() = nil) or (not (FParams[0].resType().BaseType in LapeBoolTypes)) then
    LapeException('Condition parameter is invalid: Boolean expression expected.', DocPos);
  if isEmpty(FParams[1]) or (FParams[1].resType() = nil) or (not (FParams[1].resType().BaseType in LapeIntegerTypes)) then
    LapeException('Interval parameter is invalid: Integer expected.', DocPos);
  if isEmpty(FParams[2]) or (FParams[2].resType() = nil) or (not (FParams[2].resType().BaseType in LapeIntegerTypes)) then
    LapeException('Timeout parameter is invalid: Integer expected.', DocPos);

  Result := _ResVar.New(FCompiler.getTempVar(resType()));

  FCompiler.VarToDefault(Result, Self.DocPos);

  Interval := FParams[1].Compile();
  Timeout := FParams[2].Compile();

  // Limit := PerformanceTime() + Timeout;
  with TLapeTree_Operator.Create(op_Plus, Self) do
  try
    Left := TLapeTree_Invoke.Create('PerformanceTime', Self);
    Right := TLapeTree_ResVar.Create(Timeout, Self);
    Limit := Compile();
  finally
    Free();
  end;

  Loop := TLapeTree_While.Create(Self);
  try
    // Result := Condition = True (it can be another boolean type)
    Condition := TLapeTree_SleepUntil_Operator.Create(op_cmp_Equal, Self);
    Condition.Left := FParams[0];
    Condition.Right := TLapeTree_GlobalVar.Create(FCompiler.getConstInt(1, ltBoolean), Self);

    Assignment := TLapeTree_Operator.Create(op_Assign, Self);
    Assignment.Left := TLapeTree_ResVar.Create(Result, Self);
    Assignment.Right := Condition;

    // while (not Assignment) and (PerformanceTime() < Limit) do
    NotResult := TLapeTree_Operator.Create(op_NOT, Self);
    NotResult.Left := Assignment;

    InTime := TLapeTree_Operator.Create(op_cmp_LessThan, Self);
    InTime.Left := TLapeTree_Invoke.Create('PerformanceTime', Self);
    InTime.Right := TLapeTree_ResVar.Create(Limit, Self);

    LoopCondition := TLapeTree_Operator.Create(op_AND, Self);
    LoopCondition.Left := NotResult;
    LoopCondition.Right := InTime;
    Loop.Condition := LoopCondition;

    // PreciseSleep(Min(Interval, Limit - PerformanceTime()));
    Remaining := TLapeTree_Operator.Create(op_Minus, Self);
    Remaining.Left := TLapeTree_ResVar.Create(Limit, Self);
    Remaining.Right := TLapeTree_Invoke.Create('PerformanceTime', Self);

    MinCall := TLapeTree_Invoke.Create('Min', Self);
    MinCall.addParam(TLapeTree_ResVar.Create(Interval, Self));
    MinCall.addParam(Remaining);

    SleepCall := TLapeTree_Invoke.Create('PreciseSleep', Self);
    SleepCall.addParam(MinCall);
    Loop.Body := SleepCall;

    Loop.Compile();
  finally
    Loop.Free();
  end;
end;

procedure InitializeSleepUntil(Compiler: TLapeCompiler);
begin
  Compiler.InternalMethodMap['SleepUntil'] := TLapeTree_InternalMethod_SleepUntil;
end;

end.

