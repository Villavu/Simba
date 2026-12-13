{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.component_listbox;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics, ATListbox,
  simba.base;

type
  TSimbaListBox = class(TCustomControl)
  public type
    TPaintItemEvent = procedure(Sender: TObject; C: TCanvas; AIndex: Integer; const ARect: TRect) of object;
  protected
    FListComponent: TATListbox;
    FPaintItemEvent: TPaintItemEvent;

    procedure DoDblClick(Sender: TObject);
    procedure DoPaintItem(Sender: TObject; C: TCanvas; AIndex: Integer; const ARect: TRect);

    function GetItemHeight: Integer;
    function GetItemIndex: Integer;
  public
    constructor Create(AOwner: TComponent); override;

    procedure SetColumns(Titles: TStringArray);
    // Widths: > 0 is pixels, < 0 a percentage of what the fixed columns leave, 0 shares the rest.
    procedure SetColumnWidths(Widths: TIntegerArray);
    // Adds a row of cells; an empty Row adds nothing.
    procedure AddRow(Row: TStringArray);

    property OnPaintItem: TPaintItemEvent read FPaintItemEvent write FPaintItemEvent;
    property ItemIndex: Integer read GetItemIndex;
    property ItemHeight: Integer read GetItemHeight;
    property OnDblClick;
  end;

implementation

uses
  simba.component_theme;

procedure TSimbaListBox.DoDblClick(Sender: TObject);
begin
  if Assigned(OnDblClick) then
    OnDblClick(Self);
end;

procedure TSimbaListBox.DoPaintItem(Sender: TObject; C: TCanvas; AIndex: Integer; const ARect: TRect);
begin
  FListComponent.DoDefaultDrawItem(C, AIndex, ARect);
  if Assigned(FPaintItemEvent) then
    FPaintItemEvent(Self, C, AIndex, ARect);
end;

function TSimbaListBox.GetItemHeight: Integer;
begin
  Result := FListComponent.ItemHeight;
end;

function TSimbaListBox.GetItemIndex: Integer;
begin
  Result := FListComponent.ItemIndex;
end;

constructor TSimbaListBox.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FListComponent := TATListbox.Create(Self);
  FListComponent.Parent := Self;
  FListComponent.Align := alClient;
  FListComponent.OwnerDrawn := True;
  FListComponent.VirtualMode := False;
  FListComponent.CanGetFocus := True;
  FListComponent.ColorBgListbox := SimbaComponentTheme.ColorBackground;
  FListComponent.ColorBgListboxHeader := SimbaComponentTheme.ColorFrame;
  FListComponent.ColorBgListboxSel := SimbaComponentTheme.ColorActive;
  FListComponent.ColorFontListbox := SimbaComponentTheme.ColorFont;
  FListComponent.ColorFontListboxHeader := SimbaComponentTheme.ColorFont;
  FListComponent.ColorFontListboxSel := SimbaComponentTheme.ColorFont;
  FListComponent.ColorSeparators := SimbaComponentTheme.ColorFontHint;
  FListComponent.OnDblClick := @DoDblClick;
  FListComponent.OnDrawItem := @DoPaintItem;
end;

procedure TSimbaListBox.SetColumns(Titles: TStringArray);
var
  Str: String;
  I: Integer;
  ColumnSizes: TIntegerArray;
begin
  SetLength(ColumnSizes, Length(Titles));

  Str := '';
  for I := 0 to High(Titles) do
    Str := Str + Titles[I] + FListComponent.ColumnSeparator;

  FListComponent.HeaderText := Str;
  FListComponent.ColumnSizes := ColumnSizes;
end;

procedure TSimbaListBox.SetColumnWidths(Widths: TIntegerArray);
begin
  FListComponent.ColumnSizes := Widths;
end;

procedure TSimbaListBox.AddRow(Row: TStringArray);
var
  I: Integer;
  NewRow: String;
begin
  if (Length(Row) = 0) then
    Exit;

  NewRow := Row[0];
  for I := 1 to High(Row) do
    NewRow := NewRow + FListComponent.ColumnSeparator + Row[I];

  FListComponent.Items.Add(NewRow);
end;

end.

