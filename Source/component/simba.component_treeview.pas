{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)

  Treeview container that includes custom scrollbars and filter edit.
}
unit simba.component_treeview;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Forms, Graphics, StdCtrls, ComCtrls, LCLType, ImgList, Types,
  simba.base,
  simba.component_edit,
  simba.component_treeviewhint,
  simba.component_scrollbar,
  simba.component_button;

type
  TSimbaInternalTreeView = class(TTreeView)
  protected
  type
    TSimbaInternalTreeNodes = class(TTreeNodes)
    public
      OnEndUpdate: TNotifyEvent;
      procedure EndUpdate; override;
    end;
  private
    FNodeClass: TTreeNodeClass;
  protected
    FWasDragging: Boolean; // a drop's MouseUp leaves the node alone
    FExpandOnClick: Boolean;
    FScrollbarVert: TSimbaScrollBar;
    FScrollbarHorz: TSimbaScrollBar;
    FOnEndUpdate: TNotifyEvent;

    procedure DoEndUpdate(Sender: TObject);
    procedure DoCreateNodeClass(var NewNodeClass: TTreeNodeClass); override;
    function CreateNodes: TTreeNodes; override;
    procedure UpdateScrollBars;
    procedure Added(Node: TTreeNode); override;
    procedure Delete(Node: TTreeNode); override;
    // updates the scroll bars once the paint has settled item heights and tops
    procedure Paint; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
  public
    constructor Create(AnOwner: TComponent; NodeClass: TTreeNodeClass); reintroduce;

    function AddNodeWithClass(NodeClass: TTreeNodeClass; ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer = -1): TTreeNode;
    function AddNode(ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer = -1): TTreeNode;

    // The widest node's right edge plus the vertical scroll bar.
    function GetMaxLvl: Integer; reintroduce;

    property OnEndUpdate: TNotifyEvent read FOnEndUpdate write FOnEndUpdate;
  end;

  TNodePaintEvent = procedure(Canvas: TCanvas; Node: TTreeNode) of object;
  TNodeFontStyleEvent = procedure(Node: TTreeNode; var Style: TFontStyles) of object;
  TNodeHintEvent = function(Node: TTreeNode): String of object;
  // Filter is lower case, and never empty
  TNodeFilterMatchEvent = function(const Filter: String; Node: TTreeNode): Boolean of object;

  TSimbaTreeView = class(TCustomControl)
  protected
    FFilterPanel: TCustomControl;
    FFilterEdit: TSimbaEdit;
    FFilterClearButton: TSimbaButton;
    FTree: TSimbaInternalTreeView;
    FScrollbarVert: TSimbaScrollBar;
    FScrollbarHorz: TSimbaScrollBar;
    FOnGetNodeHint: TNodeHintEvent;
    FOnGetNodeFontStyle: TNodeFontStyleEvent;
    FOnPaintNode: TNodePaintEvent;
    FOnAfterFilter: TNotifyEvent;
    FOnFilterMatch: TNodeFilterMatchEvent;
    FOnModify: TNotifyEvent;
    FFilterOnlyTopLevel: Boolean;
    FFilterCollapseOnClear: Boolean;
    FKeyEvents: array of record
      Key: Integer;
      Shift: TShiftState;
      Callback: TKeyEvent;
    end;
    FModified: Boolean;
    FPendingFilter: Boolean; // UpdateFilter during an update: it runs when that ends

    // the tree's background
    procedure SetColor(Value: TColor); override;

    function GetImages: TCustomImageList;
    function GetOnDoubleClick: TNotifyEvent;
    function GetOnSelectionChange: TNotifyEvent;
    function GetFilterVisible: Boolean;
    function GetItems: TTreeNodes;
    function GetSelected: TTreeNode;
    function GetFilter: String;
    function GetTopLevelCount: Integer;
    function GetTopLevelItem(Index: Integer): TTreeNode;
    function GetExpandOnClick: Boolean;

    procedure SetFilterVisible(Value: Boolean);
    procedure SetFilter(Value: String);
    procedure SetImages(Value: TCustomImageList);
    procedure SetOnDoubleClick(Value: TNotifyEvent);
    procedure SetOnSelectionChange(Value: TNotifyEvent);
    procedure SetSelected(AValue: TTreeNode);
    procedure SetExpandOnClick(Value: Boolean);

    procedure DoClearFilterClick(Sender: TObject);
    procedure DoFilterEditChange(Sender: TObject);
    procedure DoMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    // draws the whole node itself, then calls OnPaintNode
    procedure DoDrawItem(Sender: TCustomTreeView; Node: TTreeNode; State: TCustomDrawState; Stage: TCustomDrawStage; var PaintImages, DefaultDraw: Boolean);
    procedure DoScrollHorzChange(Sender: TObject);
    procedure DoScrollVertChange(Sender: TObject);
    procedure DoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure DoEndUpdate(Sender: TObject);
    procedure DoTreeAddOrDelete(Sender: TObject; Node: TTreeNode);
    procedure DoDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure DoDragOver(Sender, Source: TObject; X, Y: Integer; State: TDragState; var Accept: Boolean);
  public
    constructor Create(AOwner: TComponent; NodeClass: TTreeNodeClass = nil); reintroduce;

    // Shows the nodes that match the filter and those above them, opening those to show the
    // matches. An empty filter shows every node. Disabled nodes are always hidden.
    // Nodes added or deleted in an update are filtered when it ends.
    procedure UpdateFilter;
    procedure HideRoot;
    procedure FullCollapse;
    procedure FullExpand;
    procedure BeginUpdate;
    procedure EndUpdate;
    procedure Clear;
    procedure ClearSelection;
    procedure DeleteSelection;

    procedure Invalidate; override;

    property OnDragOver;
    property OnDragDrop;

    property OnPaintNode: TNodePaintEvent read FOnPaintNode write FOnPaintNode;
    property OnGetNodeFontStyle: TNodeFontStyleEvent read FOnGetNodeFontStyle write FOnGetNodeFontStyle; // Style starts as []
    property OnGetNodeHint: TNodeHintEvent read FOnGetNodeHint write FOnGetNodeHint;
    property OnDoubleClick: TNotifyEvent read GetOnDoubleClick write SetOnDoubleClick;
    property OnSelectionChange: TNotifyEvent read GetOnSelectionChange write SetOnSelectionChange;
    property OnAfterFilter: TNotifyEvent read FOnAfterFilter write FOnAfterFilter;
    // whether a node matches; unset, its text contains the filter, ignoring case
    property OnFilterMatch: TNodeFilterMatchEvent read FOnFilterMatch write FOnFilterMatch;
    property OnModify: TNotifyEvent read FOnModify write FOnModify;
    property Images: TCustomImageList read GetImages write SetImages;
    property Items: TTreeNodes read GetItems;
    property Selected: TTreeNode read GetSelected write SetSelected;
    property Filter: String read GetFilter write SetFilter;
    property TopLevelCount: Integer read GetTopLevelCount;
    property TopLevelItem[Index: Integer]: TTreeNode read GetTopLevelItem;
    property FilterVisible: Boolean read GetFilterVisible write SetFilterVisible;
    // only top-level nodes are matched, and a match is opened
    property FilterOnlyTopLevel: Boolean read FFilterOnlyTopLevel write FFilterOnlyTopLevel;
    property FilterCollapseOnClear: Boolean read FFilterCollapseOnClear write FFilterCollapseOnClear;
    // a click on a node's text toggles it too; on by default
    property ExpandOnClick: Boolean read GetExpandOnClick write SetExpandOnClick;

    property ScrollbarHorz: TSimbaScrollBar read FScrollbarHorz;
    property ScrollbarVert: TSimbaScrollBar read FScrollbarVert;

    function AddNode(const NodeText: String; ImageIndex: Integer = -1): TTreeNode; overload;
    function AddNode(ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer = -1): TTreeNode; overload;
    function AddNodeWithClass(NodeClass: TTreeNodeClass; const NodeText: String; ImageIndex: Integer = -1): TTreeNode; overload;
    function AddNodeWithClass(NodeClass: TTreeNodeClass; ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer = -1): TTreeNode; overload;

    procedure AddKeyEvent(Key: Integer; Shift: TShiftState; Callback: TKeyEvent);

    procedure SetItemHeight(AValue: Integer);

    function MaxRight: Integer;
  end;

// For an OnPaintNode: a swatch of Color in front of the node's text.
procedure PaintColorNode(ACanvas: TCanvas; Node: TTreeNode; Color: TColor);

implementation

uses
  Math,
  simba.component_theme,
  simba.component_images;

procedure TSimbaInternalTreeView.TSimbaInternalTreeNodes.EndUpdate;
begin
  inherited EndUpdate();
  if Assigned(OnEndUpdate) and not IsUpdating then
    OnEndUpdate(Self);
end;

procedure TSimbaInternalTreeView.DoEndUpdate(Sender: TObject);
begin
  if (csDestroying in ComponentState) then // the nodes being freed end an update too
    Exit;

  UpdateScrollBars();
  if Assigned(FOnEndUpdate) then
    FOnEndUpdate(Self);
end;

procedure TSimbaInternalTreeView.DoCreateNodeClass(var NewNodeClass: TTreeNodeClass);
begin
  if (FNodeClass <> nil) then
    NewNodeClass := FNodeClass;
end;

function TSimbaInternalTreeView.CreateNodes: TTreeNodes;
begin
  Result := TSimbaInternalTreeNodes.Create(Self);
  TSimbaInternalTreeNodes(Result).OnEndUpdate := @DoEndUpdate;
end;

procedure TSimbaInternalTreeView.UpdateScrollBars;
var
  Node: TTreeNode;
  ItemHeight: Integer;
begin
  if (FScrollbarVert = nil) or (FScrollbarHorz = nil) then
    Exit;
  if not HandleAllocated or Items.IsUpdating then // done once in DoEndUpdate, not per node
    Exit;

  Node := Items.GetFirstNode();
  if Assigned(Node) and (Node.Height > 0) then
    ItemHeight := Node.Height
  else
    ItemHeight := DefaultItemHeight;
  if (ItemHeight < 1) then
    ItemHeight := Scale96ToFont(17);

  FScrollbarVert.Min := 0;
  FScrollbarVert.PageSize := Height;
  FScrollbarVert.Max := GetMaxScrollTop() + FScrollbarVert.PageSize;
  FScrollbarVert.Position := ScrolledTop;
  FScrollbarVert.SmallChange := ItemHeight;

  FScrollbarHorz.Min := 0;
  FScrollbarHorz.PageSize := Max(1, ClientWidth);
  FScrollbarHorz.Max := Max(1, GetMaxScrollLeft() + FScrollbarHorz.PageSize);
  FScrollbarHorz.Position := Max(0, ScrolledLeft);
  FScrollbarHorz.SmallChange := ItemHeight;
end;

procedure TSimbaInternalTreeView.Added(Node: TTreeNode);
begin
  inherited Added(Node);

  if not Items.IsUpdating then
    Invalidate(); // Paint updates the scroll bars
end;

procedure TSimbaInternalTreeView.Delete(Node: TTreeNode);
begin
  inherited Delete(Node);

  // the node is still linked here, so leave the scroll bars to Paint
  if not (csDestroying in ComponentState) and not Items.IsUpdating then
    Invalidate();
end;

procedure TSimbaInternalTreeView.Paint;
begin
  inherited Paint();

  UpdateScrollBars();
end;

function TSimbaInternalTreeView.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
begin
  GetTreeViewHint().Hide(); // another node moves under the mouse
  Result := inherited DoMouseWheel(Shift, WheelDelta, MousePos);
end;

procedure TSimbaInternalTreeView.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Node: TTreeNode;
begin
  inherited MouseUp(Button, Shift, X, Y);

  if FWasDragging then
  begin
    FWasDragging := False;
    Exit;
  end;

  if FExpandOnClick and (Button = mbLeft) and not (ssDouble in Shift) then
  begin
    Node := GetNodeAtY(Y);
    if Assigned(Node) and (X > Node.DisplayStateIconLeft) then
    begin
      Node.Selected := True;
      Node.Expanded := not Node.Expanded;
    end;
  end;
end;

constructor TSimbaInternalTreeView.Create(AnOwner: TComponent; NodeClass: TTreeNodeClass);
begin
  inherited Create(AnOwner);

  FNodeClass := NodeClass;
  FExpandOnClick := True;
end;

function TSimbaInternalTreeView.AddNodeWithClass(NodeClass: TTreeNodeClass; ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer): TTreeNode;
var
  OldNodeClass: TTreeNodeClass;
begin
  OldNodeClass := FNodeClass;
  FNodeClass := NodeClass;
  try
    if (ParentNode = nil) then
      Result := Items.Add(nil, NodeText)
    else
      Result := Items.AddChild(ParentNode, NodeText);
  finally
    FNodeClass := OldNodeClass;
  end;

  Result.ImageIndex := ImageIndex;
  Result.SelectedIndex := ImageIndex;
end;

function TSimbaInternalTreeView.AddNode(ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer): TTreeNode;
begin
  Result := AddNodeWithClass(FNodeClass, ParentNode, NodeText, ImageIndex);
end;

function TSimbaInternalTreeView.GetMaxLvl: Integer;
begin
  Result := inherited GetMaxLvl() + FScrollbarVert.Width;
end;

procedure TSimbaTreeView.SetColor(Value: TColor);
begin
  inherited SetColor(Value);

  if Assigned(FTree) then
  begin
    FTree.BackgroundColor := Value;
    FTree.Parent.Color := Value; // shows in the tree's left margin
  end;
end;

function TSimbaTreeView.GetImages: TCustomImageList;
begin
  Result := FTree.Images;
end;

function TSimbaTreeView.GetOnDoubleClick: TNotifyEvent;
begin
  Result := FTree.OnDblClick;
end;

function TSimbaTreeView.GetOnSelectionChange: TNotifyEvent;
begin
  Result := FTree.OnSelectionChanged;
end;

function TSimbaTreeView.GetFilterVisible: Boolean;
begin
  Result := FFilterPanel.Visible;
end;

function TSimbaTreeView.GetItems: TTreeNodes;
begin
  Result := FTree.Items;
end;

function TSimbaTreeView.GetSelected: TTreeNode;
begin
  Result := FTree.Selected;
end;

function TSimbaTreeView.GetFilter: String;
begin
  Result := FFilterEdit.Text;
end;

function TSimbaTreeView.GetTopLevelCount: Integer;
begin
  Result := FTree.Items.TopLvlCount;
end;

function TSimbaTreeView.GetTopLevelItem(Index: Integer): TTreeNode;
begin
  Result := FTree.Items.TopLvlItems[Index];
end;

function TSimbaTreeView.GetExpandOnClick: Boolean;
begin
  Result := FTree.FExpandOnClick;
end;

procedure TSimbaTreeView.SetFilterVisible(Value: Boolean);
begin
  FFilterPanel.Visible := Value;
end;

procedure TSimbaTreeView.SetFilter(Value: String);
begin
  if (FFilterEdit.Text <> Value) then
    FFilterEdit.Text := Value;
end;

procedure TSimbaTreeView.SetImages(Value: TCustomImageList);
begin
  FTree.Images := Value;
end;

procedure TSimbaTreeView.SetOnDoubleClick(Value: TNotifyEvent);
begin
  FTree.OnDblClick := Value;
end;

procedure TSimbaTreeView.SetOnSelectionChange(Value: TNotifyEvent);
begin
  FTree.OnSelectionChanged := Value;
end;

procedure TSimbaTreeView.SetSelected(AValue: TTreeNode);
begin
  FTree.Selected := AValue;
end;

procedure TSimbaTreeView.SetExpandOnClick(Value: Boolean);
begin
  FTree.FExpandOnClick := Value;
end;

procedure TSimbaTreeView.DoClearFilterClick(Sender: TObject);
begin
  Filter := '';
end;

procedure TSimbaTreeView.DoFilterEditChange(Sender: TObject);
begin
  UpdateFilter();
end;

procedure TSimbaTreeView.DoMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
var
  Node: TTreeNode;
  HintText: String;
begin
  if not Assigned(FOnGetNodeHint) then
    Exit;

  Node := FTree.GetNodeAt(X, Y);
  if Assigned(Node) and (X > Node.DisplayTextLeft) and (X < Node.DisplayTextRight) then
    HintText := FOnGetNodeHint(Node)
  else
    HintText := '';

  if (HintText = '') then
    GetTreeViewHint().Hide()
  else
    GetTreeViewHint().Show(FTree, Node, HintText);
end;

procedure TSimbaTreeView.DoDrawItem(Sender: TCustomTreeView; Node: TTreeNode; State: TCustomDrawState; Stage: TCustomDrawStage; var PaintImages, DefaultDraw: Boolean);
var
  C: TCanvas;
  Row: TRect;
  X, Space, ImgIndex: Integer;
  Res: TScaledImageListResolution;
  Style: TFontStyles;
begin
  if (Stage <> cdPrePaint) then
    Exit;
  DefaultDraw := False;

  C := Sender.Canvas;
  Row := Node.DisplayRect(False);
  Space := Scale96ToScreen(2);

  C.Brush.Style := bsSolid;
  C.Brush.Color := FTree.BackgroundColor;
  C.FillRect(Row);

  // centred in its column; the glyphs are centred in their images
  if Node.HasChildren then
  begin
    Res := SimbaImages.ResolutionForPPI[16, Sender.Font.PixelsPerInch, Sender.GetCanvasScaleFactor];
    Res.Draw(C,
      Node.DisplayExpandSignLeft() + (FTree.Indent - Res.Width) div 2,
      Row.Top + (Row.Height - Res.Height) div 2,
      IfThen(Node.Expanded, SimbaImages.ARROW_DOWN, SimbaImages.ARROW_RIGHT));
  end;

  if (FTree.Images <> nil) then
  begin
    ImgIndex := IfThen(Node.Selected, Node.SelectedIndex, Node.ImageIndex);
    if (ImgIndex >= 0) and (ImgIndex < FTree.Images.Count) then
    begin
      Res := FTree.Images.ResolutionForPPI[FTree.ImagesWidth, Sender.Font.PixelsPerInch, Sender.GetCanvasScaleFactor];
      Res.Draw(C, Node.DisplayIconLeft(), Row.Top + (Row.Height - Res.Height) div 2, ImgIndex);
    end;
  end;

  // where the LCL puts the text, so its clicks and DisplayRect(True) still match
  X := Node.DisplayTextLeft();

  Style := [];
  if Assigned(FOnGetNodeFontStyle) then
    FOnGetNodeFontStyle(Node, Style);
  C.Font.Style := Style;
  C.Font.Color := SimbaComponentTheme.FontColor(FTree.Font);

  if Node.Selected then
  begin
    C.Brush.Color := FTree.SelectionColor;
    C.FillRect(X, Row.Top, X + C.TextWidth(Node.Text) + Space * 2, Row.Bottom);
  end;
  C.Brush.Style := bsClear;
  C.TextOut(X + Space, Row.Top + (Row.Height - C.TextHeight(Node.Text)) div 2, Node.Text);

  // OnPaintNode starts from the background brush
  C.Brush.Style := bsSolid;
  C.Brush.Color := FTree.BackgroundColor;
  if Assigned(FOnPaintNode) then
    FOnPaintNode(C, Node);
end;

procedure TSimbaTreeView.DoScrollHorzChange(Sender: TObject);
begin
  FTree.ScrolledLeft := FScrollbarHorz.Position;
end;

procedure TSimbaTreeView.DoScrollVertChange(Sender: TObject);
begin
  FTree.ScrolledTop := FScrollbarVert.Position;
end;

procedure TSimbaTreeView.DoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  I: Integer;
begin
  for I := 0 to High(FKeyEvents) do
    if (FKeyEvents[I].Key = Key) and (FKeyEvents[I].Shift = Shift) then
      FKeyEvents[I].Callback(Self, Key, Shift);
end;

procedure TSimbaTreeView.DoEndUpdate(Sender: TObject);
begin
  if FModified and (Filter <> '') then
    FPendingFilter := True;

  if FModified and Assigned(FOnModify) then
    FOnModify(Self);
  FModified := False;

  if FPendingFilter then
  begin
    FPendingFilter := False;
    UpdateFilter();
  end;
end;

procedure TSimbaTreeView.DoTreeAddOrDelete(Sender: TObject; Node: TTreeNode);
begin
  if FTree.Items.IsUpdating then // will get called in DoEndUpdate
  begin
    FModified := True;
    Exit;
  end;

  if Assigned(FOnModify) then
    FOnModify(Self);
end;

procedure TSimbaTreeView.DoDragDrop(Sender, Source: TObject; X, Y: Integer);
begin
  FTree.FWasDragging := True;
  if Assigned(OnDragDrop) then
    OnDragDrop(Sender, Source, X, Y);
end;

procedure TSimbaTreeView.DoDragOver(Sender, Source: TObject; X, Y: Integer; State: TDragState; var Accept: Boolean);
begin
  if Assigned(OnDragOver) then
    OnDragOver(Sender, Source, X, Y, State, Accept);
end;

constructor TSimbaTreeView.Create(AOwner: TComponent; NodeClass: TTreeNodeClass);
var
  TreePanel: TCustomControl;
begin
  inherited Create(AOwner);

  ControlStyle := ControlStyle + [csOpaque];

  TreePanel := TCustomControl.Create(Self);
  TreePanel.Parent := Self;
  TreePanel.Align := alClient;
  FScrollbarVert := TSimbaScrollBar.Create(Self);
  FScrollbarVert.Parent := TreePanel;
  FScrollbarVert.Kind := sbVertical;
  FScrollbarVert.Align := alRight;
  FScrollbarVert.OnChange := @DoScrollVertChange;
  FScrollbarVert.Visible := True;

  FScrollbarHorz := TSimbaScrollBar.Create(Self);
  FScrollbarHorz.Parent := TreePanel;
  FScrollbarHorz.Kind := sbHorizontal;
  FScrollbarHorz.Align := alBottom;
  FScrollbarHorz.IndentCorner := 100;
  FScrollbarHorz.OnChange := @DoScrollHorzChange;
  FScrollbarHorz.Visible := True;

  FTree := TSimbaInternalTreeView.Create(Self, NodeClass);
  FTree.Parent := TreePanel;
  FTree.Align := alClient;
  FTree.BorderSpacing.Left := Scale96ToFont(2);
  FTree.ScrollBars := ssNone;
  FTree.FScrollbarVert := FScrollbarVert;
  FTree.FScrollbarHorz := FScrollbarHorz;
  FTree.BorderStyle := bsNone;
  FTree.Options := FTree.Options + [tvoReadOnly, tvoAutoItemHeight, tvoNoDoubleClickExpand, tvoRightClickSelect] - [tvoToolTips, tvoThemedDraw];
  FTree.OnMouseMove := @DoMouseMove;
  FTree.DragMode := dmAutomatic;
  FTree.TabStop := False;
  FTree.SelectionColor := SimbaComponentTheme.ColorActive;
  FTree.OnAdvancedCustomDrawItem := @DoDrawItem;
  FTree.OnEndUpdate := @DoEndUpdate;
  FTree.OnAddition := @DoTreeAddOrDelete;
  FTree.OnDeletion := @DoTreeAddOrDelete;
  FTree.OnDragDrop := @DoDragDrop;
  FTree.OnDragOver := @DoDragOver;
  FTree.AddHandlerOnKeyDown(@DoKeyDown);
  FTree.Indent := Scale96ToFont(12); // the arrow's column, and each level's step in

  FFilterPanel := TCustomControl.Create(Self);
  FFilterPanel.Parent := Self;
  FFilterPanel.Align := alBottom;
  FFilterPanel.AutoSize := True;
  FFilterPanel.Color := SimbaComponentTheme.ColorFrame;

  FFilterEdit := TSimbaEdit.Create(Self);
  FFilterEdit.Parent := FFilterPanel;
  FFilterEdit.Align := alClient;
  FFilterEdit.OnChange := @DoFilterEditChange;
  FFilterEdit.HintText := '(search)';

  FFilterClearButton := TSimbaButton.Create(Self);
  FFilterClearButton.Parent := FFilterPanel;
  FFilterClearButton.ParentColor := True;
  FFilterClearButton.Align := alRight;
  FFilterClearButton.AutoSize := True;
  FFilterClearButton.OnClick := @DoClearFilterClick;
  FFilterClearButton.Hint := 'Clear Filter';
  FFilterClearButton.ShowHint := True;
  FFilterClearButton.Image := ESimbaButtonImage.CLEAR_FILTER;
  FFilterClearButton.BorderSpacing.Around := Scale96ToFont(2);
  FFilterClearButton.XPadding := 3;

  Color := SimbaComponentTheme.ColorBackground;
end;

procedure TSimbaTreeView.UpdateFilter;
var
  FilterText: String;

  function Matches(Node: TTreeNode): Boolean;
  begin
    if (FilterText = '') then
      Result := True
    else
    if Assigned(FOnFilterMatch) then
      Result := FOnFilterMatch(FilterText, Node)
    else
      Result := Pos(FilterText, LowerCase(Node.Text)) > 0;
  end;

  // shows Node if it, or a node under it, matches
  function FilterNode(Node: TTreeNode): Boolean;
  var
    Child: TTreeNode;
    ChildShown: Boolean;
  begin
    Result := Node.Enabled and Matches(Node);
    ChildShown := False;
    if Node.Enabled and not FFilterOnlyTopLevel then
    begin
      Child := Node.GetFirstChild();
      while Assigned(Child) do
      begin
        if FilterNode(Child) then
          ChildShown := True;
        Child := Child.GetNextSibling();
      end;
    end;

    Node.Visible := Result or ChildShown;
    if (FilterText <> '') and (ChildShown or (FFilterOnlyTopLevel and Result)) then
      Node.Expanded := True;
    Result := Node.Visible;
  end;

var
  Node: TTreeNode;
begin
  if Items.IsUpdating then
  begin
    FPendingFilter := True;
    Exit;
  end;

  FilterText := LowerCase(FFilterEdit.Text);

  Items.BeginUpdate();
  try
    Node := Items.GetFirstNode();
    while Assigned(Node) do
    begin
      FilterNode(Node);
      Node := Node.GetNextSibling();
    end;

    if (FilterText = '') and FFilterCollapseOnClear then
      FullCollapse();

    if Assigned(FOnAfterFilter) then
      FOnAfterFilter(Self);
  finally
    Items.EndUpdate();
  end;
end;

procedure TSimbaTreeView.HideRoot;
begin
  FTree.Options := FTree.Options - [tvoShowRoot];
end;

procedure TSimbaTreeView.FullCollapse;
begin
  FTree.BeginUpdate();
  FTree.FullCollapse();
  FTree.EndUpdate();
end;

procedure TSimbaTreeView.FullExpand;
begin
  FTree.BeginUpdate();
  FTree.FullExpand();
  FTree.EndUpdate();
end;

procedure TSimbaTreeView.BeginUpdate;
begin
  FTree.BeginUpdate();
end;

procedure TSimbaTreeView.EndUpdate;
begin
  FTree.EndUpdate();
end;

procedure TSimbaTreeView.Clear;
begin
  FTree.Items.Clear();
  FFilterEdit.Clear();
end;

procedure TSimbaTreeView.ClearSelection;
begin
  FTree.ClearSelection();
end;

procedure TSimbaTreeView.DeleteSelection;
begin
  if (FTree.Selected = nil) then
    Exit;

  FTree.Items.BeginUpdate(); // OnModify then comes once the node is gone
  try
    FTree.Items.Delete(FTree.Selected);
  finally
    FTree.Items.EndUpdate();
  end;
end;

procedure TSimbaTreeView.Invalidate;
begin
  inherited Invalidate();

  FTree.Invalidate();
  FScrollbarHorz.Invalidate();
  FScrollbarVert.Invalidate();
end;

function TSimbaTreeView.AddNode(const NodeText: String; ImageIndex: Integer): TTreeNode;
begin
  Result := FTree.AddNode(nil, NodeText, ImageIndex);
end;

function TSimbaTreeView.AddNode(ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer): TTreeNode;
begin
  Result := FTree.AddNode(ParentNode, NodeText, ImageIndex);
end;

function TSimbaTreeView.AddNodeWithClass(NodeClass: TTreeNodeClass; const NodeText: String; ImageIndex: Integer): TTreeNode;
begin
  Result := FTree.AddNodeWithClass(NodeClass, nil, NodeText, ImageIndex);
end;

function TSimbaTreeView.AddNodeWithClass(NodeClass: TTreeNodeClass; ParentNode: TTreeNode; const NodeText: String; ImageIndex: Integer): TTreeNode;
begin
  Result := FTree.AddNodeWithClass(NodeClass, ParentNode, NodeText, ImageIndex);
end;

procedure TSimbaTreeView.AddKeyEvent(Key: Integer; Shift: TShiftState; Callback: TKeyEvent);
begin
  SetLength(FKeyEvents, Length(FKeyEvents) + 1);
  FKeyEvents[High(FKeyEvents)].Key := Key;
  FKeyEvents[High(FKeyEvents)].Shift := Shift;
  FKeyEvents[High(FKeyEvents)].Callback := Callback;
end;

procedure TSimbaTreeView.SetItemHeight(AValue: Integer);
begin
  FTree.Options := FTree.Options - [tvoAutoItemHeight];
  FTree.DefaultItemHeight := AValue;
  FTree.Invalidate();
end;

function TSimbaTreeView.MaxRight: Integer;
begin
  Result := FTree.GetMaxLvl();
end;

procedure PaintColorNode(ACanvas: TCanvas; Node: TTreeNode; Color: TColor);
var
  R, Swatch: TRect;
  Style: TTextStyle;
begin
  R := Node.DisplayRect(True);

  Swatch := R;
  Swatch.Top += 5;
  Swatch.Bottom -= 5;
  Swatch.Left += 5;
  Swatch.Right := R.Left + Round(Swatch.Height * 1.5);

  // the tree drew the text where the swatch goes; its brush is the background again
  ACanvas.FillRect(R);

  R.Left := Swatch.Right + 5;
  R.Right += Swatch.Width + 8;
  if Node.Selected then
  begin
    ACanvas.Brush.Color := SimbaComponentTheme.ColorActive;
    ACanvas.FillRect(R);
  end;

  ACanvas.Brush.Color := Color;
  ACanvas.Pen.Color := ACanvas.Font.Color;
  ACanvas.Pen.Width := 1;
  ACanvas.Rectangle(Swatch);

  Style := ACanvas.TextStyle;
  Style.Layout := tlCenter;
  Style.Clipping := False;
  ACanvas.TextRect(R, R.Left, R.Top, Node.Text, Style);
end;

end.

