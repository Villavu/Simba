{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Records everything Simba imports as source code, for codetools.
}
unit simba.script_compiler_dump;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  lptypes, lpvartypes, lptree,
  simba.base, simba.script_compiler;

type
  TScriptCompilerDump = class(TScriptCompiler)
  protected
    FSections: TStringList; // Section=Code
    FDefaultSection: String;

    procedure DumpCode(Section, Code: String);
    procedure DumpDecl(Decl: String);
    procedure DumpType(Name, Typ: String);
    procedure DumpVar(Name, Typ: String);
  public
    constructor Create; reintroduce;
    destructor Destroy; override;

    function addGlobalVar(Typ: lpString; Value: Pointer; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Typ: lpString; Value: lpString; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Typ: ELapeBaseType; Value: Pointer; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: Int32; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: UInt32; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: Int64; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: UInt64; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: Single; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: Double; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: AnsiString; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: UnicodeString; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: Variant; AName: lpString): TLapeGlobalVar; override;
    function addGlobalVar(Value: Pointer; AName: lpString): TLapeGlobalVar; override;
    function addGlobalFunc(Header: lpString; Value: Pointer; const Implicit: array of Pointer): TLapeGlobalVar; override;
    procedure addGlobalFunc(Header: lpString; Body: TStringArray); override;
    function addGlobalType(Str: lpString; AName: lpString): TLapeType; override;
    function addGlobalType(Typ: TLapeType; AName: lpString = ''; ACopy: Boolean = True): TLapeType; override;
    function addClass(Name, Parent: String; LazClassType: TClass): TLapeType; override;
    function addCode(ACode: lpString; AFileName: lpString = ''): TLapeTree_Base; override;

    procedure SaveToFile(FileName: String);
  end;

implementation

uses
  simba.vartype_string;

const
  // Built into the compiler, so never imported
  BASE_TYPES: TStringArray = (
    'UInt8', 'Int8', 'UInt16', 'Int16', 'UInt32', 'Int32', 'UInt64', 'Int64',
    'Currency', 'Single', 'Double',
    'Boolean', 'ByteBool', 'WordBool', 'LongBool',
    'AnsiChar', 'WideChar',
    'ShortString', 'AnsiString', 'WideString', 'UnicodeString',
    'Variant',
    'Pointer', 'ConstPointer'
  );

  BASE_METHODS: TStringArray = (
    'procedure Assert(Expr: Boolean); overload;',
    'procedure Assert(Expr: Boolean; Msg: String); overload;',
    'procedure Break;',
    'procedure Continue;',
    'procedure FallThrough;',
    'procedure Exit; overload;',
    'procedure Exit(Value: Anything); overload;',
    'procedure Halt;',

    'procedure Dispose(var P: Pointer);',
    'function Succ(X: Ordinal; Amount: SizeInt = 1): Ordinal;',
    'function Pred(X: Ordinal; Amount: SizeInt = 1): Ordinal;',

    'procedure Delete(A: array; Index: Int32; Count: Int32 = Length(A));',
    'procedure Insert(Item: Anything; A: array; Index: Int32);',
    'function Remove(Item: Anything; var A: array): Anything;',
    'function Copy(A: array; Index: Int32 = 0; Count: Int32 = Length(A)): array;',
    'function Slice(A: array; Start, Stop, Step: SizeInt): array;',
    'procedure SetLength(A: array; Length: Int32);',
    'function Low(A: array): Int32;',
    'function High(A: array): Int32;',
    'function Length(A: array): Int32;',
    'procedure WriteLn(Args: Anything);',
    'procedure Write(Args: Anything);',
    'procedure Swap(var A, B: Anything);',
    'function SizeOf(A: Anything): Int32;',
    'function ToString(A: Anything): String;',
    'function ToStr(A: Anything): String;',
    'function Inc(var X: Ordinal; Amount: SizeInt = 1): Ordinal;',
    'function Dec(var X: Ordinal; Amount: SizeInt = 1): Ordinal;',
    'function Ord(X: Ordinal): Int32;',
    'function SleepUntil(Condition: BoolExpr; Interval, Timeout: Int32): Boolean;',
    'function Default(T: AnyType): AnyType;',
    'procedure Sort(var A: array); overload;',
    'procedure Sort(var A: array; Weights: array of Ordinal; LowToHigh: Boolean); overload;',
    'procedure Sort(var A: array; CompareFunc: function(L, R: Anything): Int32); overload;',
    'function Sorted(const A: array): array; overload;',
    'function Sorted(const A: array; CompareFunc: function(L, R: Anything): Int32): array; overload;',
    'function Sorted(const A: array; Weights: array of Ordinal; LowToHigh: Boolean): array; overload;',
    'function Unique(const A: array): array;',
    'procedure Reverse(var A: array);',
    'function Reversed(const A: array): array;',
    'function IndexOf(const Item: T; const A: array): Integer;',
    'function IndicesOf(const Item: T; const A: array): TIntegerArray;',
    'function Contains(const Item: T; const A: array): Boolean;',
    'function RTTIFields(constref RecordTypeOrVar): TRTTIFields;',
    'function GetExceptionLocation: Pointer;',
    'function GetExceptionLocationStr: String;',
    'function GetExceptionMessage: String;',
    'function GetCallerAddress: Pointer;',
    'function GetCallerName: String;',
    'function GetScriptMethodName(Address: Pointer): String;',
    'function IsScriptMethod(Method: Anything): Boolean;',
    'function DumpCallStack(Start: Integer = 0): String;',

    'function TMap(KeyType: T; ValueType: V): TMap;',
    'function TStringMap(ValueType: V): TStringMap;',
    'function THeap(ValueType: V): THeap;',
    'function TArrayBuffer(ValueType: V): TArrayBuffer;'
  );

procedure TScriptCompilerDump.DumpCode(Section, Code: String);
begin
  FSections.Values[Section] := FSections.Values[Section] + Code + LineEnding;
end;

procedure TScriptCompilerDump.DumpDecl(Decl: String);
begin
  if not Decl.EndsWith(';') then
    Decl := Decl + ';';

  if (DumpSection = '') then
    DumpCode(FDefaultSection, Decl)
  else
    DumpCode(DumpSection, Decl);
end;

procedure TScriptCompilerDump.DumpType(Name, Typ: String);
begin
  if not Name.StartsWith('!') then
    DumpDecl('type ' + Name + ' = ' + Typ);
end;

procedure TScriptCompilerDump.DumpVar(Name, Typ: String);
begin
  if not Name.StartsWith('!') then
    DumpDecl('var ' + Name + ': ' + Typ);
end;

constructor TScriptCompilerDump.Create;
var
  Str: String;
begin
  FSections := TStringList.Create(); // inherited already imports
  FSections.LineBreak := #0;

  FDefaultSection := 'Base';
  inherited Create('');
  FDefaultSection := '!Simba';

  for Str in BASE_TYPES do
    DumpCode('Base', 'type ' + Str + ' = ' + Str + ';');
  for Str in BASE_METHODS do
    DumpCode('Base', Str + ' external;');
  DumpCode('Base', 'var True, False: Boolean;');
end;

destructor TScriptCompilerDump.Destroy;
begin
  FreeAndNil(FSections);

  inherited Destroy();
end;

function TScriptCompilerDump.addGlobalVar(Typ: lpString; Value: Pointer; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, Typ);
end;

function TScriptCompilerDump.addGlobalVar(Typ: lpString; Value: lpString; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, Typ);
end;

function TScriptCompilerDump.addGlobalVar(Typ: ELapeBaseType; Value: Pointer; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, LapeTypeToString(Typ));
end;

function TScriptCompilerDump.addGlobalVar(Value: Int32; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'Int32');
end;

function TScriptCompilerDump.addGlobalVar(Value: UInt32; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'UInt32');
end;

function TScriptCompilerDump.addGlobalVar(Value: Int64; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'Int64');
end;

function TScriptCompilerDump.addGlobalVar(Value: UInt64; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'UInt64');
end;

function TScriptCompilerDump.addGlobalVar(Value: Single; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'Single');
end;

function TScriptCompilerDump.addGlobalVar(Value: Double; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'Double');
end;

function TScriptCompilerDump.addGlobalVar(Value: AnsiString; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'String');
end;

function TScriptCompilerDump.addGlobalVar(Value: UnicodeString; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'UnicodeString');
end;

function TScriptCompilerDump.addGlobalVar(Value: Variant; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'Variant');
end;

function TScriptCompilerDump.addGlobalVar(Value: Pointer; AName: lpString): TLapeGlobalVar;
begin
  Result := inherited;
  DumpVar(AName, 'Pointer');
end;

// Lape's addGlobalFunc without Implicit calls this one
function TScriptCompilerDump.addGlobalFunc(Header: lpString; Value: Pointer; const Implicit: array of Pointer): TLapeGlobalVar;
begin
  Result := inherited;

  Header := Header.Trim();
  if not Header.EndsWith(';') then
    Header := Header + ';';
  DumpDecl(Header + ' external;');
end;

procedure TScriptCompilerDump.addGlobalFunc(Header: lpString; Body: TStringArray);
begin
  inherited;
  DumpDecl(Header + LineEnding + LineEnding.Join(Body));
end;

function TScriptCompilerDump.addGlobalType(Str: lpString; AName: lpString): TLapeType;
begin
  Result := inherited;
  DumpType(AName, Str);
end;

function TScriptCompilerDump.addGlobalType(Typ: TLapeType; AName: lpString; ACopy: Boolean): TLapeType;
begin
  if (Typ <> nil) and (Typ.Name <> '') then // inherited renames Typ
    DumpType(AName, Typ.Name);

  Result := inherited;
end;

function TScriptCompilerDump.addClass(Name, Parent: String; LazClassType: TClass): TLapeType;
begin
  Result := inherited;
  DumpType(Name, 'type ' + Parent);
end;

function TScriptCompilerDump.addCode(ACode: lpString; AFileName: lpString): TLapeTree_Base;
begin
  if (AFileName <> '') and (not AFileName.StartsWith('!')) then
    DumpCode(AFileName, ACode);

  Result := inherited;
end;

procedure TScriptCompilerDump.SaveToFile(FileName: String);
begin
  FSections.SaveToFile(FileName);
end;

end.
