{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.ide_editor_mousewheelzoom;

{$i simba.inc}

interface

uses
  classes, sysutils, lcltype,
  synedit, syneditkeycmds, syneditmousecmds,
  simba.ide_editor;

type
  TSimbaEditorPlugin_MouseWheelZoom = class(TSimbaEditorPlugin)
  protected
    function DoMouseAction(AnAction: TSynEditMouseAction; var AnInfo: TSynEditMouseActionInfo): Boolean;
    procedure DoZoom(Data: PtrInt);
  public
    class var EditorCommand: TSynEditorCommand;
    class constructor Create;

    constructor Create(AEditor: TSimbaEditor); override;
    destructor Destroy; override;
  end;

implementation

uses
  forms,
  simba.settings;

function TSimbaEditorPlugin_MouseWheelZoom.DoMouseAction(AnAction: TSynEditMouseAction; var AnInfo: TSynEditMouseActionInfo): Boolean;
begin
  Result := False;

  if (AnAction.Command = emcWheelZoomIn) or (AnAction.Command = emcWheelZoomOut) then
    Application.QueueAsyncCall(@DoZoom, 0);
end;

procedure TSimbaEditorPlugin_MouseWheelZoom.DoZoom(Data: PtrInt);
begin
  SimbaSettings.Editor.FontSize.Value := Editor.Font.Size;
end;

class constructor TSimbaEditorPlugin_MouseWheelZoom.Create;
begin
  EditorCommand := AllocatePluginKeyRange(1);
end;

constructor TSimbaEditorPlugin_MouseWheelZoom.Create(AEditor: TSimbaEditor);
begin
  inherited Create(AEditor);

  Editor.RegisterMouseActionExecHandler(@DoMouseAction);
end;

destructor TSimbaEditorPlugin_MouseWheelZoom.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  Editor.UnregisterMouseActionExecHandler(@DoMouseAction);

  inherited Destroy();
end;

end.

