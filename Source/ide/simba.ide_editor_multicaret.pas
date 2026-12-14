{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  SynEdit's multi caret plugin, tweaked a little:
    - Ctrl + click with a selection makes carets of the selection
    - Middle mouse drag selects in column mode, not pastes
    - Escape clears the carets
}
unit simba.ide_editor_multicaret;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  SynEdit, SynEditKeyCmds, SynEditMouseCmds, SynPluginMultiCaret, LCLType,
  simba.ide_editor;

type
  TSimbaEditorPlugin_MultiCaret = class(TSimbaEditorPlugin)
  protected
    FMultiCaret: TSynPluginMultiCaret;

    procedure DoCommand(Sender: TObject; AfterProcessing: Boolean; var Handled: Boolean; var Command: TSynEditorCommand; var AChar: TUtf8Char; Data: Pointer; HandlerData: Pointer);
  public
    constructor Create(AEditor: TSimbaEditor); override;
    destructor Destroy; override;
  end;

implementation

type
  // replaces the plugin's mouse handler, which is protected
  TMultiCaret = class(TSynPluginMultiCaret)
  protected
    function DoSimbaHandleMouseAction(AnAction: TSynEditMouseAction; var AnInfo: TSynEditMouseActionInfo): Boolean;
    procedure DoEditorAdded(Value: TCustomSynEdit); override;
    procedure DoEditorRemoving(Value: TCustomSynEdit); override;
  end;

function TMultiCaret.DoSimbaHandleMouseAction(AnAction: TSynEditMouseAction; var AnInfo: TSynEditMouseActionInfo): Boolean;
begin
  if (AnAction.Command = emcPluginMultiCaretToggleCaret) and Editor.SelAvail then
    AnAction.Command := emcPluginMultiCaretSelectionToCarets;

  Result := DoHandleMouseAction(AnAction, AnInfo);
end;

procedure TMultiCaret.DoEditorAdded(Value: TCustomSynEdit);
begin
  inherited DoEditorAdded(Value);

  Value.UnRegisterMouseActionExecHandler(@DoHandleMouseAction);
  Value.RegisterMouseActionExecHandler(@DoSimbaHandleMouseAction);
end;

procedure TMultiCaret.DoEditorRemoving(Value: TCustomSynEdit);
begin
  Value.UnRegisterMouseActionExecHandler(@DoSimbaHandleMouseAction);

  inherited DoEditorRemoving(Value);
end;

procedure TSimbaEditorPlugin_MultiCaret.DoCommand(Sender: TObject; AfterProcessing: Boolean; var Handled: Boolean; var Command: TSynEditorCommand; var AChar: TUtf8Char; Data: Pointer; HandlerData: Pointer);
begin
  Handled := (Command = ecChar) and (AChar = Char(VK_ESCAPE)) and (FMultiCaret.CaretsCount > 0);
  if Handled then
    Editor.CommandProcessor(ecPluginMultiCaretClearAll, #0, nil);
end;

constructor TSimbaEditorPlugin_MultiCaret.Create(AEditor: TSimbaEditor);
var
  I: Integer;
begin
  inherited Create(AEditor);

  FMultiCaret := TMultiCaret.Create(nil);
  FMultiCaret.Editor := Editor;

  Editor.RegisterCommandHandler(@DoCommand, nil);

  for I := 0 to Editor.MouseTextActions.Count - 1 do
    if (Editor.MouseTextActions[I].Command = emcPasteSelection) then
    begin
      Editor.MouseTextActions.Delete(I);
      Break;
    end;
  Editor.MouseTextActions.AddCommand(emcStartColumnSelections, True, mbXMiddle, ccSingle, cdDown, [], []);
end;

destructor TSimbaEditorPlugin_MultiCaret.Destroy;
begin
  Editor.UnRegisterCommandHandler(@DoCommand);
  FreeAndNil(FMultiCaret); // detaches it from the editor

  inherited Destroy();
end;

end.
