{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Jumps to the declaration of the identifier/expression on a link click.
}
unit simba.ide_editor_finddecl;

{$i simba.inc}

interface

uses
  Classes, SysUtils, SynEditMouseCmds,
  simba.base,
  simba.ide_editor;

type
  TSimbaEditor_FindDecl = class(TSimbaEditorPlugin)
  protected
    function DoMouseAction(AnAction: TSynEditMouseAction; var AnInfo: TSynEditMouseActionInfo): Boolean;
  public
    constructor Create(AEditor: TSimbaEditor); override;
    destructor Destroy; override;
  end;

implementation

function TSimbaEditor_FindDecl.DoMouseAction(AnAction: TSynEditMouseAction; var AnInfo: TSynEditMouseActionInfo): Boolean;
begin
  Result := False;
  if (AnAction.Command = emcMouseLink) then
  begin
    Editor.Codetools.FindDeclAt(Editor.CaretX, Editor.CaretY);
    Result := True;
  end;
end;

constructor TSimbaEditor_FindDecl.Create(AEditor: TSimbaEditor);
begin
  inherited Create(AEditor);

  Editor.RegisterMouseActionExecHandler(@DoMouseAction);
end;

destructor TSimbaEditor_FindDecl.Destroy;
begin
  Editor.UnregisterMouseActionExecHandler(@DoMouseAction);

  inherited Destroy();
end;

end.
