{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.form_openexample;

// "Project options > Resources" to add examples

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, ComCtrls, ExtCtrls,
  simba.base,
  simba.ide_editor,
  simba.ide_events,
  simba.component_treeview,
  simba.component_buttonpanel;

type
  TSimbaOpenExampleForm = class(TForm)
    TreeView: TSimbaTreeView;
    Editor: TSimbaEditor;
    LeftPanel: TPanel;
    RightPanel: TPanel;
    Splitter: TSplitter;
    ButtonPanel: TSimbaButtonPanel;
    SimbaNode: TTreeNode;

    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure SplitterPaint(Sender: TObject);
  protected
    procedure DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);
    procedure DoButtonOkClick(Sender: TObject);
    procedure DoSplitterEnterExit(Sender: TObject);
    procedure DoTreeViewSelectionChanged(Sender: TObject);
    procedure UpdateTreeSize;
    procedure AddSimbaExamples;
  end;

var
  SimbaOpenExampleForm: TSimbaOpenExampleForm;

implementation

{$R *.lfm}

uses
  LCLType, AnchorDocking, simba.vartype_string,
  simba.component_images,
  simba.component_theme,
  simba.fs,
  simba.initializations,
  simba.ide_controller;

function ReadResourceString(ResourceName: String): String;
begin
  Result := '';

  with TResourceStream.Create(HINSTANCE, ResourceName, RT_RCDATA) do
  try
    SetLength(Result, Size);

    Read(Result[1], Size);
  finally
    Free();
  end;
end;

type
  TExampleNode = class(TTreeNode)
  public
    Script: String;
  end;

function AddExamplesFromResources(ModuleHandle: TFPResourceHMODULE; ResourceType, ResourceName: PChar; lParam: PtrInt): LongBool; stdcall;
var
  Name: String;
begin
  Name := ResourceName;
  if (Name.StartsWith('EXAMPLE_')) then
  begin
    Name := Name.After('EXAMPLE_').Replace('-', ' ').Replace('_', ' ').CapitalizeWords();
    with TExampleNode(SimbaOpenExampleForm.TreeView.AddNode(SimbaOpenExampleForm.SimbaNode, Name, SimbaImages.SIMBA)) do
      Script := ReadResourceString(ResourceName);
  end;

  Result := True;
end;

procedure TSimbaOpenExampleForm.AddSimbaExamples;
begin
  TreeView.BeginUpdate();
  EnumResourceNames(HINSTANCE, RT_RCDATA, @AddExamplesFromResources, 0);
  TreeView.EndUpdate();
end;

procedure TSimbaOpenExampleForm.FormShow(Sender: TObject);
begin
  Splitter.Width := DockMaster.SplitterWidth;

  TreeView.ClearSelection();
  TreeView.FullExpand();
end;

procedure TSimbaOpenExampleForm.SplitterPaint(Sender: TObject);
begin
  with TSplitter(Sender) do
  begin
    Canvas.Brush.Color := SimbaComponentTheme.ColorFrame;
    Canvas.FillRect(ClientRect);

    if MouseInClient then
    begin
      Canvas.Brush.Color := SimbaComponentTheme.ColorActive;
      Canvas.FillRect(3, 3, Width-3, Height-3);
    end;
  end;
end;

procedure TSimbaOpenExampleForm.DoSimbaEvent(Event: ESimbaEvent; Data: Pointer);

  procedure DoShowForm();
  begin
    ShowOnTop();
  end;

begin
  case Event of
    ESimbaEvent.ACTION_OPEN_EXAMPLE: DoShowForm();
  end;
end;

procedure TSimbaOpenExampleForm.DoButtonOkClick(Sender: TObject);
begin
  if Editor.Visible then
  begin
    SimbaController.NewTab(Editor.Text);
    if (Sender is TTreeView) then
      Close();
  end;
end;

procedure TSimbaOpenExampleForm.DoSplitterEnterExit(Sender: TObject);
begin
  Splitter.Invalidate();
end;

procedure TSimbaOpenExampleForm.FormCreate(Sender: TObject);
begin
  Width := Scale96ToScreen(800);
  Height := Scale96ToScreen(600);

  TreeView := TSimbaTreeView.Create(Self, TExampleNode);
  TreeView.Parent := LeftPanel;
  TreeView.Align := alClient;
  TreeView.Images := SimbaImages;
  TreeView.OnSelectionChange := @DoTreeViewSelectionChanged;
  TreeView.OnDoubleClick := @DoButtonOkClick;

  Editor := TSimbaEditor.Create(Self, []);
  Editor.Parent := RightPanel;
  Editor.Align := alClient;
  Editor.Visible := False;

  Splitter.OnEnter := @DoSplitterEnterExit;
  Splitter.OnExit := @DoSplitterEnterExit;

  RightPanel.Color := SimbaComponentTheme.ColorBackground;
  RightPanel.Font.Color := SimbaComponentTheme.ColorFont;

  ButtonPanel := TSimbaButtonPanel.Create(Self);
  ButtonPanel.Parent := Self;
  ButtonPanel.ButtonOk.OnClick := @DoButtonOkClick;

  SimbaNode := TreeView.AddNode('Simba', SimbaImages.PACKAGE);

  AddSimbaExamples();
  UpdateTreeSize();

  SimbaEvents.Register(Self, @DoSimbaEvent, [ESimbaEvent.ACTION_OPEN_EXAMPLE]);
end;

procedure TSimbaOpenExampleForm.DoTreeViewSelectionChanged(Sender: TObject);
var
  Node: TExampleNode;
begin
  Node := TExampleNode(TreeView.Selected);

  if (Node is TExampleNode) then
  begin
    if (Node.Script <> '') then
    begin
      Editor.Lines.Text := Node.Script;
      Editor.Visible := True;
    end else
      Editor.Visible := False;
  end else
    Editor.Visible := False;
end;

procedure TSimbaOpenExampleForm.UpdateTreeSize;
var
  Node: TTreeNode;
  MaxWidth: Integer;
begin
  MaxWidth := 0;

  Node := TreeView.Items.GetFirstNode();
  while Assigned(Node) do
  begin
    MaxWidth := Max(MaxWidth, Node.DisplayTextRight);
    Node := Node.GetNext();
  end;

  LeftPanel.Width := MaxWidth + TreeView.ScrollbarVert.Width + 1;
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaOpenExampleForm);
end;

initialization
  SimbaInitialization_Add(ESimbaInit.IDE_DESTROY, @DoDestroy, 'SimbaOpenExampleForm');

end.

