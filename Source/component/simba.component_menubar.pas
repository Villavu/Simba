{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_menubar;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Forms, Menus, Graphics, ExtCtrls,
  simba.base;

type
  TPopupMenuArray = array of TPopupMenu;

  TSimbaMenuBar = class(TCustomControl)
  protected
    FItems: array of record
      Text: String;
      Rect: TRect;
      Menu: TPopupMenu;
      MenuOnClose: TNotifyEvent; // the menu's own: chained from ours, restored on Destroy
    end;
    FHotIndex: Integer;
    FTrackTimer: TTimer;
    FPopupIndex: Integer;

    procedure SetHotIndex(Index: Integer);

    function IndexAtXY(X, Y: Integer): Integer;

    procedure DoTrackTimer(Sender: TObject);
    procedure ClearPopupIndex(Data: PtrInt);

    procedure CalculateSizes;
    procedure Paint; override;
    procedure FontChanged(Sender: TObject); override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;

    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseLeave; override;

    procedure DoMenuClose(Sender: TObject);

    procedure MaybeReplaceModifiers(Menu: TPopupMenu);

    function GetMenuCount: Integer;
    function GetMenus: TPopupMenuArray;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure PopupDelayed(Data: PtrInt);
    procedure Popup(Index: Integer);

    procedure AddMenu(Title: String; APopupMenu: TPopupMenu);

    property HotIndex: Integer read FHotIndex write SetHotIndex;
    property Menus: TPopupMenuArray read GetMenus;
    property MenuCount: Integer read GetMenuCount;
  end;

implementation

uses
  LCLType, LCLIntf, LMessages,
  simba.component_theme, simba.misc;

procedure TSimbaMenuBar.SetHotIndex(Index: Integer);
begin
  if (Index = -1) and (FPopupIndex > -1) then
    Index := FPopupIndex;
  if (FHotIndex = Index) then // set on every key press and mouse move
    Exit;
  FHotIndex := Index;

  Invalidate();
end;

function TSimbaMenuBar.IndexAtXY(X, Y: Integer): Integer;
var
  I: Integer;
begin
  Result := -1;
  if (Y < 0) or (Y >= Height) then
    Exit;

  for I := 0 to High(FItems) do
    if (X >= FItems[I].Rect.Left) and (X < FItems[I].Rect.Right) then
      Exit(I);
end;

procedure TSimbaMenuBar.DoTrackTimer(Sender: TObject);
var
  NewIndex: Integer;
begin
  with ScreenToClient(Mouse.CursorPos) do
  begin
    NewIndex := IndexAtXY(X, Y);
    SetHotIndex(NewIndex);

    if (NewIndex <> -1) and (NewIndex <> FPopupIndex) then
    begin
      if (GetCapture <> 0) then
        SendMessage(GetCapture(), LM_CANCELMODE, 0, 0);
      ReleaseCapture();

      Application.QueueAsyncCall(@PopupDelayed, NewIndex);
    end;
  end;
end;

procedure TSimbaMenuBar.ClearPopupIndex(Data: PtrInt);
begin
  FPopupIndex := -1;

  SetHotIndex(-1);
end;

procedure TSimbaMenuBar.CalculateSizes;
var
  I, ItemLeft, Gap, TextPadding: Integer;
begin
  Gap := 5;
  TextPadding := 10;

  with TBitmap.Create() do
  try
    Canvas.Font := Self.Font;
    Canvas.Font.Size := GetFontSize(Self, 3);
    Self.Height := Canvas.TextHeight('Tay');

    Canvas.Font.Size := GetFontSize(Self);
    ItemLeft := Gap;
    for I := 0 to High(FItems) do
    begin
      FItems[I].Rect.Left := ItemLeft;
      FItems[I].Rect.Right := ItemLeft + Canvas.TextWidth(FItems[I].Text) + TextPadding;
      FItems[I].Rect.Top := 0;
      FItems[I].Rect.Bottom := Self.Height;

      ItemLeft := FItems[I].Rect.Right + Gap;
    end;
  finally
    Free();
  end;
end;

procedure TSimbaMenuBar.Paint;
var
  I: Integer;
  R: TRect;
  Style: TTextStyle;
begin
  Style := Canvas.TextStyle;
  Style.Alignment := taCenter;
  Style.Layout := tlCenter;

  Canvas.Font.Color := SimbaComponentTheme.FontColor(Font);
  Canvas.Brush.Color := Color;
  Canvas.FillRect(ClientRect);

  for I := 0 to High(FItems) do
  begin
    R := FItems[I].Rect;
    R.Top := 0;
    R.Height := Height;

    if (I = FHotIndex) then
    begin
      Canvas.Brush.Color := SimbaComponentTheme.ColorActive;
      Canvas.FillRect(R.Left, R.Top + 2, R.Right, R.Bottom - 2);
    end;

    Canvas.TextRect(R, R.Left, R.Top, FItems[I].Text, Style);
  end;

  Canvas.Pen.Color := SimbaComponentTheme.ColorControl;
  Canvas.Line(0, Height - 1, Width, Height - 1);
end;

procedure TSimbaMenuBar.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);

  CalculateSizes();
end;

procedure TSimbaMenuBar.Notification(AComponent: TComponent; Operation: TOperation);
var
  I, J: Integer;
begin
  inherited Notification(AComponent, Operation);

  if (Operation = opRemove) then
    for I := High(FItems) downto 0 do
      if (FItems[I].Menu = AComponent) then
      begin
        for J := I to High(FItems) - 1 do
          FItems[J] := FItems[J + 1];
        SetLength(FItems, Length(FItems) - 1);

        FHotIndex := -1;
        FPopupIndex := -1;

        CalculateSizes();
        Invalidate();
      end;
end;

procedure TSimbaMenuBar.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);

  Popup(IndexAtXY(X, Y));
end;

procedure TSimbaMenuBar.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseMove(Shift, X, Y);

  SetHotIndex(IndexAtXY(X, Y));
end;

procedure TSimbaMenuBar.MouseLeave;
begin
  inherited MouseLeave();

  if (FPopupIndex = -1) then
    SetHotIndex(-1);
end;

procedure TSimbaMenuBar.DoMenuClose(Sender: TObject);
var
  I: Integer;
begin
  FTrackTimer.Enabled := False;

  Application.QueueAsyncCall(@ClearPopupIndex, 0);

  for I := 0 to High(FItems) do
    if (FItems[I].Menu = Sender) then
    begin
      if Assigned(FItems[I].MenuOnClose) then
        FItems[I].MenuOnClose(Sender);
      Break;
    end;
end;

procedure TSimbaMenuBar.MaybeReplaceModifiers(Menu: TPopupMenu);

  procedure ReplaceModifiers(const MenuItem: TMenuItem);
  var
    I: Integer;
    Key: Word;
    Shift: TShiftState;
  begin
    if (MenuItem.ShortCut > 0) then
    begin
      ShortCutToKey(MenuItem.ShortCut, Key, Shift);
      if (ssCtrl in Shift) then
        MenuItem.ShortCut := ShortCut(Key, Shift - [ssCtrl] + [ssMeta]);
    end;

    for I := 0 to MenuItem.Count - 1 do
      ReplaceModifiers(MenuItem.Items[I]);
  end;

var
  I: Integer;
begin
  if (Application.HasOption('no-macos-commandkey')) then
    Exit;

  for I := 0 to Menu.Items.Count - 1 do
    ReplaceModifiers(Menu.Items[I]);
end;

function TSimbaMenuBar.GetMenuCount: Integer;
begin
  Result := Length(FItems);
end;

function TSimbaMenuBar.GetMenus: TPopupMenuArray;
var
  I: Integer;
begin
  SetLength(Result, Length(FItems));
  for I := 0 to High(Result) do
    Result[I] := FItems[I].Menu;
end;

constructor TSimbaMenuBar.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FPopupIndex := -1;
  FHotIndex := -1;

  FTrackTimer := TTimer.Create(Self);
  FTrackTimer.Enabled := False;
  FTrackTimer.Interval := 100;
  FTrackTimer.OnTimer := @DoTrackTimer;

  ControlStyle := ControlStyle + [csOpaque, csNoFocus];
  Color := SimbaComponentTheme.ColorFrame;

  CalculateSizes();
end;

destructor TSimbaMenuBar.Destroy;
var
  I: Integer;
begin
  Application.RemoveAsyncCalls(Self);

  // the menus can outlive us: give back their OnClose
  for I := 0 to High(FItems) do
  begin
    FItems[I].Menu.OnClose := FItems[I].MenuOnClose;
    FItems[I].Menu.RemoveFreeNotification(Self);
  end;
  FItems := nil;

  inherited Destroy();
end;

procedure TSimbaMenuBar.PopupDelayed(Data: PtrInt);
begin
  Popup(Data);
end;

procedure TSimbaMenuBar.Popup(Index: Integer);
begin
  if (Index > High(FItems)) then // queued before a menu was removed
    Index := -1;
  if (FPopupIndex = Index) then
    Exit;
  FPopupIndex := Index;
  if (FPopupIndex = -1) then
    Exit;

  FTrackTimer.Enabled := True;

  with ClientToScreen(TPoint.Create(FItems[Index].Rect.Left, Height)) do
  begin
    FItems[Index].Menu.PopupComponent := Self;
    FItems[Index].Menu.PopUp(X, Y);
  end;
end;

procedure TSimbaMenuBar.AddMenu(Title: String; APopupMenu: TPopupMenu);
var
  I: Integer;
begin
  for I := 0 to High(FItems) do
    if (FItems[I].Menu = APopupMenu) then
      Exit;

  SetLength(FItems, Length(FItems) + 1);
  FItems[High(FItems)].Text := Title;
  FItems[High(FItems)].Menu := APopupMenu;
  FItems[High(FItems)].MenuOnClose := APopupMenu.OnClose;
  APopupMenu.OnClose := @DoMenuClose;
  APopupMenu.FreeNotification(Self);

  {$IFDEF DARWIN}
  MaybeReplaceModifiers(APopupMenu);
  {$ENDIF}

  CalculateSizes();
  Invalidate();
end;

end.

