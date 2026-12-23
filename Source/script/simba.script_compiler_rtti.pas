{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.script_compiler_rtti;

{$i simba.inc}

interface

uses
  classes, sysutils,
  lpcompiler;

procedure InitializeRTTI(Compiler: TLapeCompiler);

implementation

uses
  lptypes, lptree, lpvartypes, lpmessages, lpvartypes_record, lpinternalmethods;

type
  TLapeTree_InternalMethod_RTTIFields = class(TLapeTree_InternalMethod)
  public
    function resType: TLapeType; override;
    function Compile: TResVar; override;
    function isConstant: Boolean; override;
  end;

function TLapeTree_InternalMethod_RTTIFields.resType: TLapeType;
begin
  if (FResType = nil) then
    FResType := FCompiler.getGlobalType('TRTTIFields');

  Result := inherited;
end;

function TLapeTree_InternalMethod_RTTIFields.Compile: TResVar;
var
  RecordVar: TResVar;
  RecordType: TLapeType;

  procedure Add(FieldName: String; FieldType: TLapeType; isConst: Boolean);
  var
    NameExpr, TypeExpr, ValueExpr, IsConstExpr: TLapeTree_ExprBase;
    FieldVar: TLapeTree_Operator;
  begin
    if (FieldType <> nil) then
      if (FieldType.Name <> '') then
        TypeExpr := TLapeTree_String.Create(FieldType.Name, Self)
      else
        TypeExpr := TLapeTree_String.Create(FieldType.AsString, Self)
    else
      TypeExpr := TLapeTree_String.Create('', Self);

    NameExpr  := TLapeTree_String.Create(FieldName, Self);
    ValueExpr := TLapeTree_InternalMethod_ToStr.Create(Self);
    if isConst then
      IsConstExpr := TLapeTree_GlobalVar.Create(FCompiler.getConstInt(1, ltBoolean), Self)
    else
      IsConstExpr := TLapeTree_GlobalVar.Create(FCompiler.getConstInt(0, ltBoolean), Self);

    with TLapeTree_InternalMethod_ToStr(ValueExpr) do
    begin
      if (RecordVar.VarType is TLapeType_Type) then
        addParam(TLapeTree_GlobalVar.Create(FieldType.NewGlobalVarP(), Self))
      else
      begin
        FieldVar := TLapeTree_Operator.Create(op_Dot, Self);
        FieldVar.Left := TLapeTree_ResVar.Create(RecordVar, Self);
        FieldVar.Right := TLapeTree_String.Create(FieldName, Self);

        addParam(FieldVar);
      end;
    end;

    // Result := Result + [Name, Type, Value, IsConst]
    with TLapeTree_Operator.Create(op_Assign, Self) do
    try
      Left := TLapeTree_ResVar.Create(Result, Self);
      Right := TLapeTree_Operator.Create(op_Plus, Self);
      with TLapeTree_Operator(Right) do
      begin
        Left := TLapeTree_ResVar.Create(Result, Self);
        Right := TLapeTree_OpenArray.Create(Self);
        with TLapeTree_OpenArray(Right) do
        begin
          addValue(NameExpr);
          addValue(TypeExpr);
          addValue(ValueExpr);
          addValue(IsConstExpr);
        end;
      end;

      Compile();
    finally
      Free();
    end;
  end;

var
  i: Integer;
  Decls: TLapeDeclArray;
begin
  Result := _ResVar.New(FCompiler.getTempVar(resType()));

  if (FParams.Count <> 1) or isEmpty(FParams[0]) then
    LapeExceptionFmt(lpeWrongNumberParams, [1]);

  RecordVar := FParams[0].Compile();
  RecordType := RecordVar.VarType;
  if (RecordType is TLapeType_Type) then
    RecordType := TLapeType_Type(RecordType).TType;

  if (not (RecordType is TLapeType_Record)) then
    LapeExceptionFmt(lpeExpected, ['Record']);

  with TLapeType_Record(RecordType) do
  begin
    for i := 0 to FieldMap.Count - 1 do
      Add(FieldMap.Key[i], FieldMap.ItemsI[i].FieldType, False);

    // Consts
    Decls := ManagedDeclarations.GetByClass(TLapeGlobalVar, bTrue);
    for i := 0 to High(Decls) do
    begin
      if (TLapeGlobalVar(Decls[i]).BaseType in [ltUnknown, ltScriptMethod, ltImportedMethod]) then
        Continue;

      Add(Decls[i].Name, TLapeGlobalvar(Decls[I]).VarType, True);
    end;
  end;
end;

function TLapeTree_InternalMethod_RTTIFields.isConstant: Boolean;
begin
  if (FConstant = bUnknown) then
    FConstant := bFalse;

  Result := inherited;
end;

procedure InitializeRTTI(Compiler: TLapeCompiler);
begin
  Compiler.addGlobalType('record Name, VarType, Value: String; isConst: Boolean; end;', 'TRTTIField');
  Compiler.addGlobalType('array of TRTTIField;', 'TRTTIFields');

  Compiler.InternalMethodMap['RTTIFields'] := TLapeTree_InternalMethod_RTTIFields;
end;

end.

