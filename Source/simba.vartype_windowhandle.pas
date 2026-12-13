{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.vartype_windowhandle;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base;

type
  TWindowHandleHelper = type Helper for TWindowHandle
  public
    function IsValid: Boolean;
    function IsActive: Boolean;
    function IsVisible: Boolean;
    function GetPID: TProcessID;
    function GetRootWindow: TWindowHandle;
    function GetClassName: String;
    function GetTitle: String;
    function GetClassNameW: WideString;
    function GetTitleW: WideString;
    function GetBounds: TBox;
    function GetChildren(Recursive: Boolean = True): TWindowHandleArray;
    function GetRelativeCursorPos: TPoint;
    procedure SetBounds(Bounds: TBox);
    function Activate: Boolean;
    procedure Kill;
    function EnsureValid: TWindowHandle;
  end;

  function GetVisibleWindows: TWindowHandleArray;
  function GetWindows: TWindowHandleArray;
  function GetTopWindows: TWindowHandleArray;
  function GetActiveWindow: TWindowHandle;
  function GetDesktopWindow: TWindowHandle;
  function GetWindowAtCursor(Exclude: TWindowHandleArray = nil): TWindowHandle;

  function FindWindow(Title: String; out Window: TWindowHandle): Boolean;
  function FindWindows(Title: String): TWindowHandleArray;
  function FindChildWindow(Title: String; ClassName: String; out Child: TWindowHandle): Boolean;
  function FindChildWindows(Title: String; ClassName: String): TWindowHandleArray;

  operator in(const Left: TWindowHandle; const Right: TWindowHandleArray): Boolean;

implementation

uses
  simba.nativeinterface, simba.vartype_string;

function TWindowHandleHelper.IsValid: Boolean;
begin
  Result := (Self > 0) and SimbaNativeInterface.IsWindowValid(Self);
end;

function TWindowHandleHelper.IsActive: Boolean;
begin
  Result := SimbaNativeInterface.IsWindowActive(Self);
end;

function TWindowHandleHelper.IsVisible: Boolean;
begin
  Result := SimbaNativeInterface.IsWindowVisible(Self);
end;

function TWindowHandleHelper.GetPID: TProcessID;
begin
  Result := SimbaNativeInterface.GetWindowPID(Self);
end;

function TWindowHandleHelper.GetRootWindow: TWindowHandle;
begin
  Result := SimbaNativeInterface.GetRootWindow(Self);
end;

function TWindowHandleHelper.GetClassName: String;
begin
  Result := SimbaNativeInterface.GetWindowClass(Self);
end;

function TWindowHandleHelper.GetTitle: String;
begin
  Result := SimbaNativeInterface.GetWindowTitle(Self);
end;

function TWindowHandleHelper.GetClassNameW: WideString;
begin
  Result := UTF8Decode(SimbaNativeInterface.GetWindowClass(Self));
end;

function TWindowHandleHelper.GetTitleW: WideString;
begin
  Result := UTF8Decode(SimbaNativeInterface.GetWindowTitle(Self));
end;

function TWindowHandleHelper.GetBounds: TBox;
begin
  Result := SimbaNativeInterface.GetWindowBounds(Self);
end;

function TWindowHandleHelper.GetChildren(Recursive: Boolean): TWindowHandleArray;
begin
  Result := SimbaNativeInterface.GetWindowChildren(Self, Recursive);
end;

procedure TWindowHandleHelper.SetBounds(Bounds: TBox);
begin
  SimbaNativeInterface.SetWindowBounds(Self, Bounds);
end;

function TWindowHandleHelper.Activate: Boolean;
begin
  Result := SimbaNativeInterface.ActivateWindow(Self);
end;

procedure TWindowHandleHelper.Kill;
begin
  SimbaNativeInterface.TerminateProcess(Self.GetPID());
end;

function TWindowHandleHelper.EnsureValid: TWindowHandle;
begin
  Result := Self;
  if not Result.IsValid() then
    Result := GetDesktopWindow();
end;

function TWindowHandleHelper.GetRelativeCursorPos: TPoint;
begin
  Result := SimbaNativeInterface.GetMousePosition(Self);
end;

function GetVisibleWindows: TWindowHandleArray;
begin
  Result := SimbaNativeInterface.GetVisibleWindows();
end;

function GetWindows: TWindowHandleArray;
begin
  Result := SimbaNativeInterface.GetWindows();
end;

function GetActiveWindow: TWindowHandle;
begin
  Result := SimbaNativeInterface.GetActiveWindow();
end;

function GetDesktopWindow: TWindowHandle;
begin
  Result := SimbaNativeInterface.GetDesktopWindow();
end;

function GetWindowAtCursor(Exclude: TWindowHandleArray): TWindowHandle;
begin
  Result := SimbaNativeInterface.GetWindowAtCursor(Exclude);
end;

function GetTopWindows: TWindowHandleArray;
begin
  Result := SimbaNativeInterface.GetTopWindows();
end;

function FindWindow(Title: String; out Window: TWindowHandle): Boolean;
var
  Windows: TWindowHandleArray;
  I: Integer;
begin
  Windows := GetWindows();
  for I := 0 to High(Windows) do
    if Windows[I].GetTitle().RegExprExists(Title) then
    begin
      Window := Windows[I];

      Result := True;
      Exit;
    end;

  Result := False;
end;

function FindWindows(Title: String): TWindowHandleArray;
var
  Windows: TWindowHandleArray;
  I: Integer;
begin
  Result := Default(TWindowHandleArray);

  Windows := GetWindows();
  for I := 0 to High(Windows) do
    if Windows[I].GetTitle().RegExprExists(Title) then
      Result := Result + [Windows[I]];
end;

function FindChildWindow(Title: String; ClassName: String; out Child: TWindowHandle): Boolean;
var
  Windows, ChildWindows: TWindowHandleArray;
  I, J: Integer;
begin
  Windows := FindWindows(Title);

  for I := 0 to High(Windows) do
  begin
    ChildWindows := Windows[I].GetChildren();
    for J := 0 to High(ChildWindows) do
      if ChildWindows[J].GetClassName().RegExprExists(ClassName) then
      begin
        Child := ChildWindows[J];

        Result := True;
        Exit;
      end;
  end;

  Result := False;
end;

function FindChildWindows(Title: String; ClassName: String): TWindowHandleArray;
var
  Windows, ChildWindows: TWindowHandleArray;
  I, J: Integer;
begin
  Result := Default(TWindowHandleArray);

  Windows := FindWindows(Title);
  for I := 0 to High(Windows) do
  begin
    ChildWindows := Windows[I].GetChildren();
    for J := 0 to High(ChildWindows) do
      if ChildWindows[J].GetClassName().RegExprExists(ClassName) then
        Result := Result + [ChildWindows[J]];
  end;
end;

operator in(const Left: TWindowHandle; const Right: TWindowHandleArray): Boolean;
begin
  Result := (Length(Right) > 0) and (IndexQWord(Right[0], Length(Right), Left) > -1);
end;

end.

