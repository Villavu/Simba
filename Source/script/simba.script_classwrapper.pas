{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)

  Lape objects that wrap a native class, which is how classes are imported.
}
unit simba.script_classwrapper;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base,
  lpcompiler, lptypes;

{$SCOPEDENUMS ON}
type
  // Who frees the instance. SCRIPT is first: a new wrapper is zero filled.
  EObjectOwner = (SCRIPT, NATIVE);
{$SCOPEDENUMS OFF}

type
  // The script's variable, of a lape object that wraps a class.
  generic TClassWrapper<T> = record
  private type
    TObjectFields = record //  ClassWrapperImport object
      Instance: T;
      Owner: EObjectOwner;
    end;
    PObjectFields = ^TObjectFields;
  private
    FData: array of Byte; // populated by the cast: PImageWrapper(Params^[0])

    function GetInstance: T; inline;
    procedure SetInstance(Value: T);
    function GetOwner: EObjectOwner;
    procedure SetOwner(Value: EObjectOwner);
  public
    function IsNil: Boolean;
    procedure Clear;
    procedure Free;
    property Instance: T read GetInstance write SetInstance;
    property Owner: EObjectOwner read GetOwner write SetOwner;
  end;

procedure ClassWrapperImport(const Compiler: TLapeCompiler; const Name: lpString);

implementation

function TClassWrapper.GetInstance: T;
begin
  if (FData = nil) then
    SimbaException('Object is nil');
  Result := PObjectFields(FData)^.Instance;
end;

procedure TClassWrapper.SetInstance(Value: T);
begin
  if (FData = nil) then
    SetLength(FData, SizeOf(TObjectFields));
  PObjectFields(FData)^.Instance := Value;
end;

function TClassWrapper.GetOwner: EObjectOwner;
begin
  Result := PObjectFields(FData)^.Owner;
end;

procedure TClassWrapper.SetOwner(Value: EObjectOwner);
begin
  PObjectFields(FData)^.Owner := Value;
end;

function TClassWrapper.IsNil: Boolean;
begin
  Result := FData = nil;
end;

procedure TClassWrapper.Clear;
begin
  FData := nil;
end;

procedure TClassWrapper.Free;
begin
  if (Owner = EObjectOwner.SCRIPT) then
    FreeAndNil(PObjectFields(FData)^.Instance);
end;

procedure ClassWrapperImport(const Compiler: TLapeCompiler; const Name: lpString);
begin
  Compiler.addGlobalType('object {%CODETOOLS OFF} Instance: Pointer; Owner: EObjectOwner; {%CODETOOLS ON} end;', Name);
end;

end.

