{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
}
unit simba.nativeinterface;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base;

type
  TSimbaNativeInterface = class
  public
    function GetWindowImage(Window: TWindowHandle; X, Y, Width, Height: Integer; var ImageData: PColorBGRA): Boolean; virtual; abstract;
    function GetWindowBounds(Window: TWindowHandle; out Bounds: TBox): Boolean; virtual; abstract;
    function GetWindowBounds(Window: TWindowHandle): TBox; virtual; abstract;

    procedure MouseUp(Button: EMouseButton); virtual; abstract;
    procedure MouseDown(Button: EMouseButton); virtual; abstract;
    procedure MouseScroll(Scrolls: Integer); virtual; abstract;
    procedure MouseTeleport(RelativeWindow: TWindowHandle; P: TPoint); virtual; abstract;
    function MousePressed(Button: EMouseButton): Boolean; virtual; abstract;

    function GetMousePosition: TPoint; virtual; abstract;
    function GetMousePosition(Window: TWindowHandle): TPoint; virtual; abstract;

    procedure KeySend(Text: PChar; TextLen: Integer; SleepTimes: PInt32); virtual; abstract;
    function KeyPressed(Key: EKeyCode): Boolean; virtual; abstract;
    procedure KeyDown(Key: EKeyCode); virtual; abstract;
    procedure KeyUp(Key: EKeyCode); virtual; abstract;

    function GetProcessStartTime(PID: Integer): TDateTime; virtual; abstract;
    function GetProcessMemUsage(PID: Integer): Int64; virtual; abstract;
    function GetProcessPath(PID: Integer): String; virtual; abstract;
    function IsProcess64Bit(PID: Integer): Boolean; virtual; abstract;
    function IsProcessRunning(PID: Integer): Boolean; virtual; abstract;
    procedure TerminateProcess(PID: Integer); virtual; abstract;
    procedure SetHandleInheritable(Handle: THandle; Value: Boolean); virtual; abstract;

    function IsWindowActive(Window: TWindowHandle): Boolean; virtual; abstract;
    function IsWindowValid(Window: TWindowHandle): Boolean; virtual; abstract;
    function GetWindowPID(Window: TWindowHandle): Integer; virtual; abstract;
    function IsWindowVisible(Window: TWindowHandle): Boolean; virtual; abstract;
    function GetRootWindow(Window: TWindowHandle): TWindowHandle; virtual; abstract;
    function GetWindowTitle(Window: TWindowHandle): WideString; virtual; abstract;
    function GetWindowClass(Window: TWindowHandle): WideString; virtual; abstract;
    function GetWindowChildren(Window: TWindowHandle; Recursive: Boolean): TWindowHandleArray; virtual; abstract;
    function GetVisibleWindows: TWindowHandleArray; virtual; abstract;
    function GetWindows: TWindowHandleArray; virtual; abstract;
    function GetTopWindows: TWindowHandleArray; virtual; abstract;

    function GetWindowAtCursor(Exclude: TWindowHandleArray): TWindowHandle; virtual; abstract;
    function GetDesktopWindow: TWindowHandle; virtual; abstract;
    function GetActiveWindow: TWindowHandle; virtual; abstract;

    procedure SetWindowBounds(Window: TWindowHandle; Bounds: TBox); virtual; abstract;
    function ActivateWindow(Window: TWindowHandle): Boolean; virtual; abstract;

    function HighResolutionTime: Double; virtual; abstract;
    function UnixTime: Int64; virtual; abstract;

    // Not abstract
    procedure PreciseSleep(Milliseconds: Double); virtual;

    procedure PlaySound(Path: String); virtual;
    procedure StopSound; virtual;

    procedure OpenDirectory(Path: String); virtual;
    procedure OpenFile(Path: String); virtual;
    procedure OpenURL(URL: String); virtual;

    function GetVirtualKeyCode(Character: Char): Integer; virtual;
  end;

var
  SimbaNativeInterface: TSimbaNativeInterface;

implementation

{$IF (NOT DEFINED(WINDOWS)) and (NOT DEFINED(LINUX)) and (NOT DEFINED(DARWIN)))}
  {$ERROR This platform has no native interface!}
{$ENDIF}

uses
  LCLType, LCLIntf,
  simba.initializations,
  {$IF DEFINED(WINDOWS)}
  simba.nativeinterface_windows;
  {$ELSEIF DEFINED(LINUX)}
  simba.nativeinterface_linux;
  {$ELSEIF DEFINED(DARWIN)}
  simba.nativeinterface_darwin;
  {$ENDIF}

procedure TSimbaNativeInterface.PreciseSleep(Milliseconds: Double);
begin
  Sleep(Round(Milliseconds));
end;

procedure TSimbaNativeInterface.PlaySound(Path: String);
begin
  { not critical }
end;

procedure TSimbaNativeInterface.StopSound;
begin
  { not critical }
end;

procedure TSimbaNativeInterface.OpenDirectory(Path: String);
begin
  LCLIntf.OpenDocument(IncludeTrailingPathDelimiter(Path));
end;

procedure TSimbaNativeInterface.OpenFile(Path: String);
begin
  LCLIntf.OpenDocument(Path);
end;

procedure TSimbaNativeInterface.OpenURL(URL: String);
begin
  LCLIntf.OpenURL(URL);
end;

function TSimbaNativeInterface.GetVirtualKeyCode(Character: Char): Integer;
begin
  case Character of
    '0'..'9': Result := VK_0 + Ord(Character) - Ord('0');
    'a'..'z': Result := VK_A + Ord(Character) - Ord('a');
    'A'..'Z': Result := VK_A + Ord(Character) - Ord('A');
    ' ': Result := VK_SPACE;
    '!': Result := VK_1;
    '"': Result := VK_OEM_7;
    '#': Result := VK_3;
    '$': Result := VK_4;
    '%': Result := VK_5;
    '&': Result := VK_7;
    '''': Result := VK_OEM_7;
    '(': Result := VK_9;
    ')': Result := VK_0;
    '*': Result := VK_8;
    '+': Result := VK_ADD;
    ',': Result := VK_OEM_COMMA;
    '-': Result := VK_OEM_MINUS;
    '.': Result := VK_OEM_PERIOD;
    '/': Result := VK_OEM_2;
    ':': Result := VK_OEM_1;
    ';': Result := VK_OEM_1;
    '<': Result := VK_OEM_COMMA;
    '=': Result := VK_ADD;
    '>': Result := VK_OEM_PERIOD;
    '?': Result := VK_OEM_2;
    '@': Result := VK_2;
    '[': Result := VK_OEM_4;
    '\': Result := VK_OEM_5;
    ']': Result := VK_OEM_6;
    '^': Result := VK_6;
    '_': Result := VK_OEM_MINUS;
    '`': Result := VK_OEM_3;
    '{': Result := VK_OEM_4;
    '|': Result := VK_OEM_5;
    '}': Result := VK_OEM_6;
    '~': Result := VK_OEM_3;
    else
      Result := VK_UNKNOWN;
  end;
end;

procedure DoCreate;
begin
  SimbaNativeInterface := {$IF DEFINED(WINDOWS)}
                          TSimbaNativeInterface_Windows.Create();
                          {$ELSEIF DEFINED(LINUX)}
                          TSimbaNativeInterface_Linux.Create();
                          {$ELSEIF DEFINED(DARWIN)}
                          TSimbaNativeInterface_Darwin.Create();
                          {$ENDIF}
end;

procedure DoDestroy;
begin
  FreeAndNil(SimbaNativeInterface)
end;

initialization
  SimbaInitialization_Add(ESimbaInit.CREATE, @DoCreate, 'SimbaNativeInterface', 40);
  SimbaInitialization_Add(ESimbaInit.DESTROY, @DoDestroy, 'SimbaNativeInterface', -40);

end.

