{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.form_shapebox;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Forms, Menus, ComCtrls, Graphics,
  simba.base,
  simba.toolform,
  simba.component_imagebox,
  simba.component_shapebox,
  simba.component_shapebox_shape,
  simba.component_treeview,
  simba.component_button;

type
  TSimbaShapeBoxForm = class(TSimbaToolForm)
  protected
    FShapeBox: TSimbaShapeBox;
    FList: TSimbaTreeView;
    FSyncing: Boolean;
    FLoaded: Boolean; // shapes.json loaded, or isn't there: closing may save over it

    function CreateImageBox: TSimbaImageBox; override;
    procedure SetDrawAlpha(Value: Byte); override;

    // the list, in step with the shape box's shapes and selection
    procedure DoShapesChange(Sender: TObject);
    procedure DoListSelectionChange(Sender: TObject);
    procedure DoKindClick(Sender: TObject);

    procedure DoDeleteClick(Sender: TObject);
    procedure DoDuplicateClick(Sender: TObject);
    procedure DoNameClick(Sender: TObject);
    procedure DoPrintClick(Sender: TObject);
    procedure DoClearShapesClick(Sender: TObject);
    procedure DoPrintShapesClick(Sender: TObject);

    procedure DoLoadShapesClick(Sender: TObject);
    procedure DoSaveShapesClick(Sender: TObject);

    procedure DoFormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState); override;
    procedure DoFirstShow; override;
    procedure DoClose(var CloseAction: TCloseAction); override;
  public
    constructor Create(ImageSupplier: TImageSupplier); override;
  end;

implementation

uses
  Dialogs, LCLType,
  simba.env, simba.dialog, simba.component_theme;

function TSimbaShapeBoxForm.CreateImageBox: TSimbaImageBox;
begin
  FShapeBox := TSimbaShapeBox.Create(Self);

  Result := FShapeBox;
end;

procedure TSimbaShapeBoxForm.SetDrawAlpha(Value: Byte);
begin
  inherited SetDrawAlpha(Value);

  FShapeBox.DrawAlpha := Value;
end;

procedure TSimbaShapeBoxForm.DoShapesChange(Sender: TObject);

  procedure SetText(Node: TTreeNode; const Text: String);
  begin
    if (Node.Text <> Text) then
      Node.Text := Text;
  end;

  // its kind, then its name if it has one, over a node per point
  procedure SyncShape(Node: TTreeNode; Shape: TSimbaShape);
  var
    I: Integer;
    HadPoints: Boolean;
  begin
    if (Shape.Name = Shape.Kind()) then
      SetText(Node, Shape.Name)
    else
      SetText(Node, Shape.Kind() + ' "' + Shape.Name + '"');

    HadPoints := Node.Count > 0;
    while (Node.Count > Length(Shape.Points)) do
      FList.Items.Delete(Node.Items[Node.Count - 1]);
    while (Node.Count < Length(Shape.Points)) do
      FList.AddNode(Node, '');
    for I := 0 to Node.Count - 1 do
      SetText(Node.Items[I], Shape.PointText(I));

    // opened once, when it is added
    if not HadPoints and (Node.Count > 0) then
      Node.Expanded := True;
  end;

var
  I: Integer;
  Node: TTreeNode;
begin
  FSyncing := True;
  FList.BeginUpdate();
  try
    while (FList.TopLevelCount > FShapeBox.Count) do
      FList.Items.Delete(FList.TopLevelItem[FList.TopLevelCount - 1]);
    while (FList.TopLevelCount < FShapeBox.Count) do
      FList.AddNode('');
    for I := 0 to FShapeBox.Count - 1 do
      SyncShape(FList.TopLevelItem[I], FShapeBox.Shapes[I]);

    Node := nil;
    if FShapeBox.HasSelection() then
    begin
      Node := FList.TopLevelItem[FShapeBox.SelectedIndex];
      if (FShapeBox.SelectedPoint > -1) then
      begin
        Node.Expanded := True; // a point picked on the image shows in the list
        Node := Node.Items[FShapeBox.SelectedPoint];
      end;
    end;
    FList.Selected := Node;
  finally
    FList.EndUpdate();
    FSyncing := False;
  end;
end;

// the user picked a shape or a point: it is brought into view, and a point flashes
procedure TSimbaShapeBoxForm.DoListSelectionChange(Sender: TObject);
var
  Node: TTreeNode;
begin
  if FSyncing then
    Exit;

  Node := FList.Selected;
  if (Node = nil) then
    FShapeBox.Select(-1, -1)
  else
  if (Node.Parent <> nil) then
    FShapeBox.Select(Node.Parent.Index, Node.Index)
  else
    FShapeBox.Select(Node.Index, -1);
  FShapeBox.MakeSelectionVisible();
  FShapeBox.FlashSelectedPoint();
end;

// the keys that place it (Esc, Enter, Delete) go to the shape box straight away
procedure TSimbaShapeBoxForm.DoKindClick(Sender: TObject);
begin
  FShapeBox.Place(TSimbaShapeClass(TSimbaButton(Sender).Tag)); // its Tag is the class
  if FShapeBox.CanSetFocus() then
    FShapeBox.SetFocus();
end;

procedure TSimbaShapeBoxForm.DoDeleteClick(Sender: TObject);
begin
  FShapeBox.DeleteSelection();
end;

procedure TSimbaShapeBoxForm.DoDuplicateClick(Sender: TObject);
begin
  FShapeBox.Duplicate(FShapeBox.SelectedIndex);
end;

procedure TSimbaShapeBoxForm.DoNameClick(Sender: TObject);
var
  NewName: String;
begin
  if not FShapeBox.HasSelection() then
    Exit;

  NewName := FShapeBox.Shapes[FShapeBox.SelectedIndex].Name;
  if InputQuery('Shape name', 'Enter shape name', NewName) then
    FShapeBox.Rename(FShapeBox.SelectedIndex, NewName);
end;

procedure TSimbaShapeBoxForm.DoPrintClick(Sender: TObject);
begin
  FShapeBox.Print(FShapeBox.SelectedIndex);
end;

procedure TSimbaShapeBoxForm.DoClearShapesClick(Sender: TObject);
begin
  if (FShapeBox.Count > 0) and (ShowQuestionDialog('Simba', 'Delete all shapes?', []) = ESimbaDialogButton.YES) then
    FShapeBox.Clear();
end;

procedure TSimbaShapeBoxForm.DoPrintShapesClick(Sender: TObject);
begin
  FShapeBox.Print();
end;

procedure TSimbaShapeBoxForm.DoLoadShapesClick(Sender: TObject);
begin
  with TOpenDialog.Create(Self) do
  try
    if Execute() and FileExists(FileName) and (not FShapeBox.Load(FileName)) then
      ShowErrorDialog('Load Shapes', '"%s" is not a shapes file', [FileName]);
  finally
    Free();
  end;
end;

procedure TSimbaShapeBoxForm.DoSaveShapesClick(Sender: TObject);
begin
  with TSaveDialog.Create(Self) do
  try
    Options := Options + [ofOverwritePrompt];
    DefaultExt := 'json';
    if Execute() then
      FShapeBox.Save(FileName);
  finally
    Free();
  end;
end;

// Delete whether the image or the list has the focus
procedure TSimbaShapeBoxForm.DoFormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  inherited DoFormKeyDown(Sender, Key, Shift);

  FShapeBox.EditKeyDown(Key, Shift);
end;

procedure TSimbaShapeBoxForm.DoFirstShow;
begin
  inherited DoFirstShow();

  FLoaded := FShapeBox.Load(SimbaEnv.DataPath + 'shapes.json');
end;

procedure TSimbaShapeBoxForm.DoClose(var CloseAction: TCloseAction);
begin
  FShapeBox.Print();
  if FLoaded then
    FShapeBox.Save(SimbaEnv.DataPath + 'shapes.json');

  inherited DoClose(CloseAction);
end;

constructor TSimbaShapeBoxForm.Create(ImageSupplier: TImageSupplier);
var
  Items: TMenuItem;
  ListMenu: TPopupMenu;
  Buttons: TSimbaButtonGrid;

  procedure AddKindButton(ShapeClass: TSimbaShapeClass);
  begin
    with TSimbaButton.Create(Self) do
    begin
      Parent := Buttons;
      Caption := ShapeClass.Kind();
      XPadding := 4;
      Tag := PtrInt(ShapeClass);
      OnClick := @DoKindClick;
    end;
  end;

begin
  inherited Create(ImageSupplier);

  Caption := 'Shape Box';
  FUpdateImageOnFirstShow := False; // the shape box's own black image, until Update Image
  ShowButtonDivider := False;
  ShowZoom := False;

  addImageMenu();

  Items := addMenu('Shapes');
  addMenuItem(Items, 'Load Shapes', @DoLoadShapesClick);
  addMenuItem(Items, 'Save Shapes', @DoSaveShapesClick);

  FShapeBox.OnShapesChange := @DoShapesChange;
  FShapeBox.OnSelectionChange := @DoShapesChange;

  Buttons := TSimbaButtonGrid.Create(Self);
  Buttons.Parent := FSidePanel;
  Buttons.Align := alTop;
  Buttons.BorderSpacing.Around := 5;
  Buttons.ChildSizing.ControlsPerLine := 5;

  AddKindButton(TSimbaShape_Point);
  AddKindButton(TSimbaShape_Box);
  AddKindButton(TSimbaShape_Circle);
  AddKindButton(TSimbaShape_Poly);
  AddKindButton(TSimbaShape_Path);

  ListMenu := TPopupMenu.Create(Self);
  addMenuItem(ListMenu.Items, 'Delete', @DoDeleteClick);
  addMenuItem(ListMenu.Items, 'Duplicate', @DoDuplicateClick);
  addMenuItem(ListMenu.Items, 'Name', @DoNameClick);
  addMenuItem(ListMenu.Items, 'Print', @DoPrintClick);

  FList := TSimbaTreeView.Create(Self);
  FList.Parent := FSidePanel;
  FList.Align := alClient;
  FList.FilterVisible := False;
  FList.ExpandOnClick := False; // a click selects a shape, without closing it
  FList.OnSelectionChange := @DoListSelectionChange;
  FList.PopupMenu := ListMenu;

  addButton('Clear Shapes', @DoClearShapesClick);
  addButton('Print Shapes', @DoPrintShapesClick);
end;

end.
