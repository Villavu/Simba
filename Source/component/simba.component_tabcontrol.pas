{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_tabcontrol;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, ImgList, Menus,
  attabs,
  simba.base;

type
  TSimbaTabControl = class;
  TSimbaTab = class(TCustomControl)
  protected
    FUID: Int64;

    procedure TextChanged; override;

    function GetIsActiveTab: Boolean;
    function GetImageIndex: TImageIndex;
    function GetTabControl: TSimbaTabControl;
    function GetTabData: TATTabData;
    procedure SetImageIndex(Value: TImageIndex);
  public
    constructor Create(AOwner: TComponent); override;

    property UID: Int64 read FUID;
    property TabControl: TSimbaTabControl read GetTabControl;
    property ImageIndex: TImageIndex read GetImageIndex write SetImageIndex;
    property IsActiveTab: Boolean read GetIsActiveTab;
  end;
  TSimbaTabClass = class of TSimbaTab;

  TSimbaTabControl = class(TCustomControl)
  public type
    TTabMovedEvent     = procedure(Sender: TSimbaTabControl; AFrom, ATo: Integer) of object;
    TTabCanChangeEvent = procedure(Sender: TSimbaTabControl; OldTab, NewTab: TSimbaTab; var AllowChange: Boolean) of object;
    TTabCloseEvent     = procedure(Sender: TSimbaTabControl; Tab: TSimbaTab; var CanClose: Boolean) of object;
    TTabChangeEvent    = procedure(Sender: TSimbaTabControl; NewTab: TSimbaTab) of object;
  protected
    FUID: Int64;
    FTabs: TATTabs;
    FTabClass: TSimbaTabClass;
    FTabMovedEvent: TTabMovedEvent;
    FTabCloseEvent: TTabCloseEvent;
    FTabCanChangeEvent: TTabCanChangeEvent;
    FTabChangeEvent: TTabChangeEvent;
    FDefaultTitle: String;
    FActiveTab: TSimbaTab; // last passed to OnTabChange, nil once freed

    function GetTabUID: Int64;
    function GetTabHeight: Integer;
    procedure UpdateTabHeight;

    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure ShowControl(AControl: TControl); override;
    procedure FontChanged(Sender: TObject); override;
    procedure Paint; override;

    procedure CallTabChanged(Data: PtrInt);

    procedure DoTabMoved(Sender: TObject; AIndexFrom, AIndexTo: Integer);
    procedure DoTabChanged(Sender: TObject);
    procedure DoTabPlusClick(Sender: TObject);
    procedure DoTabClose(Sender: TObject; ATabIndex: Integer; var ACanClose, ACanContinue: Boolean);
    procedure DoTabRightClick(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
    procedure DoTabChangeQuery(Sender: TObject; ANewTabIndex: Integer; var ACanChange: Boolean);

    function GetIsClickingCloseButton: Boolean;
    function GetActiveTab: TSimbaTab;
    function GetCanAddTabOnDoubleClick: Boolean;
    function GetCanMoveTabs: Boolean;
    function GetTabByIndex(Index: Integer): TSimbaTab;
    function GetTabCount: Integer;
    function GetShowCloseButtons: Boolean;
    function GetOnMouseDown: TMouseEvent;
    function GetOnMouseUp: TMouseEvent;
    function GetOnMouseLeave: TNotifyEvent;
    function GetOnMouseMove: TMouseMoveEvent;
    function GetImages: TImageList;

    procedure SetImages(AValue: TImageList);
    procedure SetActiveTab(Value: TSimbaTab);
    procedure SetCanAddTabOnDoubleClick(Value: Boolean);
    procedure SetCanMoveTabs(Value: Boolean);
    procedure SetShowCloseButtons(Value: Boolean);
    procedure SetOnMouseDown(Value: TMouseEvent);
    procedure SetOnMouseUp(Value: TMouseEvent);
    procedure SetOnMouseLeave(Value: TNotifyEvent);
    procedure SetOnMouseMove(Value: TMouseMoveEvent);
  public
    constructor Create(AOwner: TComponent; TabClass: TSimbaTabClass; ADefaultTitle: String = ''); reintroduce;
    destructor Destroy; override;

    function FindTab(ID: Int64): TSimbaTab;
    function AddTab(Title: String = ''): TSimbaTab; overload;
    function AddTab(Title: String; ATabClass: TSimbaTabClass): TSimbaTab; overload;
    function DeleteTab(Tab: TSimbaTab): Boolean;
    procedure MoveTab(AFrom, ATo: Integer);

    property Images: TImageList read GetImages write SetImages;
    property DefaultTitle: String read FDefaultTitle write FDefaultTitle;
    property IsClickingCloseButton: Boolean read GetIsClickingCloseButton;
    property CanMoveTabs: Boolean read GetCanMoveTabs write SetCanMoveTabs;
    property CanAddTabOnDoubleClick: Boolean read GetCanAddTabOnDoubleClick write SetCanAddTabOnDoubleClick;
    property ShowCloseButtons: Boolean read GetShowCloseButtons write SetShowCloseButtons;

    property TabCount: Integer read GetTabCount;
    property Tabs[Index: Integer]: TSimbaTab read GetTabByIndex; default;
    property ActiveTab: TSimbaTab read GetActiveTab write SetActiveTab;

    property OnMouseDown: TMouseEvent read GetOnMouseDown write SetOnMouseDown;
    property OnMouseUp: TMouseEvent read GetOnMouseUp write SetOnMouseUp;
    property OnMouseMove: TMouseMoveEvent read GetOnMouseMove write SetOnMouseMove;
    property OnMouseLeave: TNotifyEvent read GetOnMouseLeave write SetOnMouseLeave;

    property OnTabMoved: TTabMovedEvent read FTabMovedEvent write FTabMovedEvent;
    property OnTabClose: TTabCloseEvent read FTabCloseEvent write FTabCloseEvent;
    property OnTabCanChange: TTabCanChangeEvent read FTabCanChangeEvent write FTabCanChangeEvent;
    property OnTabChange: TTabChangeEvent read FTabChangeEvent write FTabChangeEvent;

    function InEmptySpace(X, Y: Integer): Boolean;
    function GetTabAt(X, Y: Integer): TSimbaTab;

    function TabStripScreenRect: TRect;
    function InTabStrip(X, Y: Integer): Boolean;
    function IndexOfTab(Tab: TSimbaTab): Integer;
  end;

implementation

uses
  simba.component_theme,
  simba.misc,
  simba.ide_utils;

procedure TSimbaTab.TextChanged;
var
  Data: TATTabData;
begin
  inherited TextChanged();

  Data := GetTabData();
  if (Data <> nil) then
    Data.TabCaption := Caption;
end;

function TSimbaTab.GetIsActiveTab: Boolean;
begin
  Result := TabControl.ActiveTab = Self;
end;

function TSimbaTab.GetImageIndex: TImageIndex;
var
  Data: TATTabData;
begin
  Data := GetTabData();
  if (Data <> nil) then
    Result := Data.TabImageIndex
  else
    Result := -1;
end;

function TSimbaTab.GetTabControl: TSimbaTabControl;
begin
  Result := Owner as TSimbaTabControl;
end;

function TSimbaTab.GetTabData: TATTabData;
begin
  Result := TabControl.FTabs.GetTabData(TabControl.FTabs.FindTabByObject(Self));
end;

procedure TSimbaTab.SetImageIndex(Value: TImageIndex);
var
  Data: TATTabData;
begin
  Data := GetTabData();
  if (Data <> nil) then
    Data.TabImageIndex := Value;
end;

constructor TSimbaTab.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FUID := TabControl.GetTabUID();
  ControlStyle := ControlStyle + [csOpaque];
end;

function TSimbaTabControl.GetTabUID: Int64;
begin
  Inc(FUID);
  Result := FUID;
end;

function TSimbaTabControl.GetTabHeight: Integer;
var
  FontHeight: Integer;
begin
  with TBitmap.Create() do
  try
    Canvas.Font := Self.Font;
    Canvas.Font.Size := GetFontSize(Self);

    FontHeight := Canvas.TextHeight('Tay');
  finally
    Free();
  end;

  Result := Max(FontHeight, ImageWidthForDPI(Canvas.Font.PixelsPerInch)) + Scale96ToScreen(8);
end;

procedure TSimbaTabControl.UpdateTabHeight;
begin
  FTabs.Height := GetTabHeight();
  FTabs.OptTabHeight := FTabs.Height;
end;

procedure TSimbaTabControl.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);

  if (Operation = opRemove) and (AComponent = FActiveTab) then
    FActiveTab := nil;
end;

procedure TSimbaTabControl.ShowControl(AControl: TControl);
var
  I, TabIndex: Integer;
begin
  if (AControl is TSimbaTab) and ContainsControl(AControl) then
  begin
    for I := 0 to ControlCount - 1 do
      if (Controls[I] is TSimbaTab) and Controls[I].Visible and (Controls[I] <> AControl) then // not the one shown already: hiding it drops focus and relayouts
        Controls[I].Visible := False;
    AControl.Visible := True;

    TabIndex := FTabs.FindTabByObject(AControl);
    if (TabIndex > -1) then
      FTabs.TabIndex := TabIndex;
  end;
end;

procedure TSimbaTabControl.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);

  if (FTabs <> nil) then
  begin
    FTabs.ColorFont := SimbaComponentTheme.FontColor(Font);
    UpdateTabHeight();
  end;
end;

procedure TSimbaTabControl.Paint;
begin
  Canvas.Brush.Color := SimbaComponentTheme.ColorActive;
  if (FActiveTab = nil) then
    Canvas.FillRect(0, FTabs.Height, Width, Height)
  else
    Canvas.FillRect(0, FTabs.Height, Width, FTabs.Height + FTabs.BorderSpacing.Bottom);
end;

procedure TSimbaTabControl.CallTabChanged(Data: PtrInt);
begin
  DoTabChanged(FTabs);
end;

procedure TSimbaTabControl.DoTabMoved(Sender: TObject; AIndexFrom, AIndexTo: Integer);
begin
  if (AIndexFrom = -1) or (AIndexTo = -1) then
    Exit;

  if Assigned(FTabMovedEvent) then
    FTabMovedEvent(Self, AIndexFrom, AIndexTo);
end;

procedure TSimbaTabControl.DoTabChanged(Sender: TObject);
var
  NewTab: TSimbaTab;
begin
  NewTab := GetTabByIndex(FTabs.TabIndex);
  if (NewTab = nil) or (NewTab = FActiveTab) then
    Exit;
  FActiveTab := NewTab; // before Show: ShowControl sets TabIndex again, which must not re-enter

  NewTab.Show();
  if Assigned(FTabChangeEvent) then
    FTabChangeEvent(Self, NewTab);
end;

procedure TSimbaTabControl.DoTabPlusClick(Sender: TObject);
begin
  AddTab();
end;

procedure TSimbaTabControl.DoTabClose(Sender: TObject; ATabIndex: Integer; var ACanClose, ACanContinue: Boolean);
var
  Tab: TSimbaTab;
begin
  Tab := GetTabByIndex(ATabIndex);

  if Assigned(Tab) then
  begin
    if Assigned(FTabCloseEvent) then
    begin
      FTabCloseEvent(Self, Tab, ACanClose);

      ACanContinue := ACanClose;
    end;

    if ACanClose then
    begin
      Tab.Free();

      // closing the active tab re-selects the same index, which fires no OnTabChanged
      Application.QueueAsyncCall(@CallTabChanged, 0);
    end;
  end;
end;

procedure TSimbaTabControl.DoTabRightClick(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
var
  PressedX: Boolean;
  TabIndex: Integer;
begin
  if Assigned(PopupMenu) then
  begin
    TabIndex := FTabs.GetTabAt(MousePos.X, MousePos.Y, PressedX);
    if (TabIndex >= 0) then
      with FTabs.ClientToScreen(MousePos) do
        PopupMenu.PopUp(X, Y);
  end;

  Handled := True;
end;

procedure TSimbaTabControl.DoTabChangeQuery(Sender: TObject; ANewTabIndex: Integer; var ACanChange: Boolean);
var
  NewTab: TSimbaTab;
begin
  // compare tabs, not indices: closing or dragging shifts indices before ATTabs asks
  NewTab := GetTabByIndex(ANewTabIndex);
  if Assigned(FTabCanChangeEvent) and (NewTab <> FActiveTab) then
    FTabCanChangeEvent(Self, FActiveTab, NewTab, ACanChange);
end;

function TSimbaTabControl.GetIsClickingCloseButton: Boolean;
begin
  Result := FTabs.IsClickingCloseButton;
end;

function TSimbaTabControl.GetActiveTab: TSimbaTab;
begin
  Result := GetTabByIndex(FTabs.TabIndex);
end;

function TSimbaTabControl.GetCanAddTabOnDoubleClick: Boolean;
begin
  Result := FTabs.OptMouseDoubleClickPlus;
end;

function TSimbaTabControl.GetCanMoveTabs: Boolean;
begin
  Result := FTabs.OptMouseDragEnabled;
end;

function TSimbaTabControl.GetTabByIndex(Index: Integer): TSimbaTab;
var
  Data: TATTabData;
begin
  Data := FTabs.GetTabData(Index);
  if (Data <> nil) then
    Result := TSimbaTab(Data.TabObject)
  else
    Result := nil;
end;

function TSimbaTabControl.GetTabCount: Integer;
begin
  Result := FTabs.TabCount;
end;

function TSimbaTabControl.GetShowCloseButtons: Boolean;
begin
  Result := FTabs.OptShowXButtons = atbxShowAll;
end;

function TSimbaTabControl.GetOnMouseDown: TMouseEvent;
begin
  Result := FTabs.OnMouseDown;
end;

function TSimbaTabControl.GetOnMouseUp: TMouseEvent;
begin
  Result := FTabs.OnMouseUp;
end;

function TSimbaTabControl.GetOnMouseLeave: TNotifyEvent;
begin
  Result := FTabs.OnMouseLeave;
end;

function TSimbaTabControl.GetOnMouseMove: TMouseMoveEvent;
begin
  Result := FTabs.OnMouseMove;
end;

function TSimbaTabControl.GetImages: TImageList;
begin
  Result := FTabs.Images;
end;

procedure TSimbaTabControl.SetImages(AValue: TImageList);
begin
  FTabs.Images := AValue;
end;

procedure TSimbaTabControl.SetActiveTab(Value: TSimbaTab);
begin
  if (Value <> nil) then
    FTabs.TabIndex := FTabs.FindTabByObject(Value);
end;

procedure TSimbaTabControl.SetCanAddTabOnDoubleClick(Value: Boolean);
begin
  FTabs.OptMouseDoubleClickPlus := Value;
end;

procedure TSimbaTabControl.SetCanMoveTabs(Value: Boolean);
begin
  FTabs.OptMouseDragEnabled := Value;
end;

procedure TSimbaTabControl.SetShowCloseButtons(Value: Boolean);
begin
  if Value then
    FTabs.OptShowXButtons := atbxShowAll
  else
    FTabs.OptShowXButtons := atbxShowNone;
end;

procedure TSimbaTabControl.SetOnMouseDown(Value: TMouseEvent);
begin
  FTabs.OnMouseDown := Value;
end;

procedure TSimbaTabControl.SetOnMouseUp(Value: TMouseEvent);
begin
  FTabs.OnMouseUp := Value;
end;

procedure TSimbaTabControl.SetOnMouseLeave(Value: TNotifyEvent);
begin
  FTabs.OnMouseLeave := Value;
end;

procedure TSimbaTabControl.SetOnMouseMove(Value: TMouseMoveEvent);
begin
  FTabs.OnMouseMove := Value;
end;

constructor TSimbaTabControl.Create(AOwner: TComponent; TabClass: TSimbaTabClass; ADefaultTitle: String);
begin
  inherited Create(AOwner);

  ControlStyle := ControlStyle + [csOpaque];

  FDefaultTitle := ADefaultTitle;
  FTabClass := TabClass;

  FTabs := TATTabs.Create(Self);
  FTabs.Parent := Self;
  FTabs.Align := alTop;
  FTabs.OnTabChanged := @DoTabChanged;
  FTabs.OnTabPlusClick := @DoTabPlusClick;
  FTabs.OnTabMove := @DoTabMoved;
  FTabs.OnTabClose := @DoTabClose;
  FTabs.OnTabChangeQuery := @DoTabChangeQuery;
  FTabs.OnContextPopup := @DoTabRightClick;
  FTabs.ColorFont := SimbaComponentTheme.FontColor(Font);
  FTabs.BorderSpacing.Bottom := 5;

  FTabs.OptSpaceBeforeText := 12;
  FTabs.OptSpaceAfterText := 12;
  FTabs.OptSpaceBetweenIconCaption := 2;
  FTabs.OptShowPlusTab := False;
  FTabs.OptVarWidth := True;
  FTabs.OptShowScrollMark := False;
  FTabs.OptSpacer := 0;
  FTabs.OptMouseDoubleClickPlus := True;
  FTabs.OptActiveVisibleOnResize := False;
  FTabs.OptShowFlat := True;
  UpdateTabHeight();

  FTabs.ColorArrow := SimbaComponentTheme.ColorFontHint;
  FTabs.ColorCloseX := SimbaComponentTheme.ColorFontHint;
  FTabs.ColorBg := SimbaComponentTheme.ColorFrame;
  FTabs.ColorTabPassive := SimbaComponentTheme.ColorActive;
  FTabs.ColorTabOver := SimbaComponentTheme.ColorActive;
  FTabs.ColorSeparator := SimbaComponentTheme.ColorFont;
  FTabs.ColorTabActive := SimbaComponentTheme.ColorActive;
  FTabs.ColorActiveMark := SimbaComponentTheme.ColorActive;
  FTabs.ColorCloseBgOver := clNone;
end;

destructor TSimbaTabControl.Destroy;
begin
  Application.RemoveAsyncCalls(Self);

  inherited Destroy();
end;

function TSimbaTabControl.FindTab(ID: Int64): TSimbaTab;
var
  I: Integer;
begin
  for I := 0 to TabCount - 1 do
    if (Tabs[I].UID = ID) then
      Exit(Tabs[I]);
  Result := nil;
end;

function TSimbaTabControl.AddTab(Title: String): TSimbaTab;
begin
  Result := AddTab(Title, FTabClass);
end;

function TSimbaTabControl.AddTab(Title: String; ATabClass: TSimbaTabClass): TSimbaTab;
begin
  Result := ATabClass.Create(Self);
  Result.Parent := Self;

  Result.Anchors := [akTop, akBottom, akLeft, akRight];
  Result.AnchorSide[akTop].Control := FTabs;
  Result.AnchorSide[akTop].Side := asrBottom;
  Result.AnchorSide[akBottom].Control := Self;
  Result.AnchorSide[akBottom].Side := asrBottom;
  Result.AnchorSide[akRight].Control := Self;
  Result.AnchorSide[akRight].Side := asrRight;

  FTabs.AddTab(FTabs.TabCount, IfThen(Title <> '', Title, FDefaultTitle), Result);
  FTabs.TabIndex := FTabs.TabCount - 1;

  // ATTabs activates the first tab as it adds it, without OnTabChanged
  DoTabChanged(FTabs);
end;

function TSimbaTabControl.DeleteTab(Tab: TSimbaTab): Boolean;
begin
  Result := FTabs.DeleteTab(FTabs.FindTabByObject(Tab), True, True);
end;

procedure TSimbaTabControl.MoveTab(AFrom, ATo: Integer);
begin
  FTabs.MoveTab(AFrom, ATo, True);
end;

function TSimbaTabControl.InEmptySpace(X, Y: Integer): Boolean;
var
  PressedX: Boolean;
begin
  Result := FTabs.GetTabAt(X, Y, PressedX) = cTabIndexEmptyArea;
end;

function TSimbaTabControl.GetTabAt(X, Y: Integer): TSimbaTab;
var
  PressedX: Boolean;
begin
  Result := GetTabByIndex(FTabs.GetTabAt(X, Y, PressedX));
end;

function TSimbaTabControl.TabStripScreenRect: TRect;
var
  TopLeft: TPoint;
begin
  TopLeft := ClientToScreen(Point(0, 0));
  Result := Bounds(TopLeft.X, TopLeft.Y, Width, FTabs.Height);
end;

function TSimbaTabControl.InTabStrip(X, Y: Integer): Boolean;
begin
  Result := (Y >= 0) and (Y <= FTabs.Height);
end;

function TSimbaTabControl.IndexOfTab(Tab: TSimbaTab): Integer;
begin
  Result := FTabs.FindTabByObject(Tab);
end;

end.
