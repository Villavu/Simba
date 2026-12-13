{
ATScrollBar for Delphi/Lazarus
Copyright (c) Alexey Torgashin (UVViewSoft)
License: MPL 2.0 or LGPL

Features:
- fully supports owner-draw of all elements (arrows, backgnd, thumb, corner empty area)
- prop: border size
- prop: arrow mark size
- prop: size of corner empty area (for additional controls maybe)
- prop: kind of arrows (normal, both above, both below, no arrows)

Mouse usage:
- click and holding mouse on arrows
- click and holding mouse on page-up (area above thumb) / page-down (area below thumb)
- dragging of thumb

Simba changes (from ATFlatControls fa2e422):
- FPC only: Delphi paths, pf24bit and the per-bar TTimer removed
- one shared TATScrollbarRepeater for arrow/page repeat: 300 ms delay, then 30 ms
- PosToCoord takes a Double position and rounds
- mouse wheel: WheelScroll (a line is SmallChange), WheelTargetControl and a DoMouseWheel override
- ColorCorner theme colour; public ScrollBy; published OnMouseEnter
- MouseMove repaints only when the hovered element (HoverElemAt) changes or while dragging
- a lost mouse-up also clears the arrow press and stops the repeat
- arrow hover is tested on the full arrow rect
}

unit ATScrollBar;

{$mode delphi}

interface

uses
  {$ifdef windows}
  Windows, Messages,
  {$endif}
  InterfaceBase,
  LCLIntf,
  LCLType,
  LMessages,
  Classes, Types, Graphics,
  Controls, ExtCtrls, Forms,
  ATCanvasPrimitives;

type
  TATScrollbarElemType = (
    aseArrowUp,
    aseArrowDown,
    aseArrowLeft,
    aseArrowRight,
    aseBackAndThumbH,
    aseBackAndThumbV,
    aseScrollingAreaH,
    aseScrollingAreaV,
    aseCorner
    );

type
  TATScrollbarArrowsStyle = (
    asaArrowsNormal,
    asaArrowsBelow,
    asaArrowsAbove,
    asaArrowsHidden
    );

type
  //element under the mouse cursor, MouseMove repaints only when it changes
  TATScrollbarHoverElem = (
    ashNone,
    ashArrowUp,
    ashArrowDown,
    ashThumb,
    ashPageUp,
    ashPageDown
    );

type
  TATScrollbarDrawEvent =procedure (Sender: TObject; AType: TATScrollbarElemType;
    ACanvas: TCanvas; const ARect, ARect2: TRect; var ACanDraw: boolean) of object;

type
  PATScrollbarTheme = ^TATScrollbarTheme;
  TATScrollbarTheme = record
    ColorCorner: TColor;
    ColorBG: TColor;
    ColorBorder: TColor;
    ColorThumbBorder: TColor;
    ColorThumbFill: TColor;
    ColorThumbFillOver: TColor;
    ColorThumbFillPressed: TColor;
    ColorThumbDecor: TColor;
    ColorThumbDecor2: TColor;

    ColorArrowBorder: TColor;
    ColorArrowFill: TColor;
    ColorArrowFillOver: TColor;
    ColorArrowFillPressed: TColor;

    ColorArrowSign: TColor;
    ColorArrowSignOver: TColor;
    ColorArrowSignPressed: TColor;
    ColorScrolled: TColor;

    InitialSize: integer;
    ScalePercents: integer;
    ArrowStyleH: TATScrollbarArrowsStyle;
    ArrowStyleV: TATScrollbarArrowsStyle;
    ArrowSize: integer;
    ArrowLengthPercents: integer;
    BorderSize: integer;
    TimerInterval: integer;       // initial delay (ms) before press-and-hold auto-repeat starts
    TimerIntervalRepeat: integer; // interval (ms) between auto-repeat ticks once it has started
    DirectJumpOnClickPageUpDown: boolean;
    ClickFocusesParentControl: boolean;

    MinSizeToShowThumb: integer;
    ThumbMinSize: integer;
    ThumbMarkerOffset: integer;
    ThumbMarkerMinimalSize: integer;
    ThumbMarkerDecorSize: integer;
    ThumbMarkerDecorSpace: integer;
    ThumbMarkerDecorDouble: boolean;
    ThumbRoundedRect: boolean;
  end;

var
  ATScrollbarTheme: TATScrollbarTheme;

type
  { TATScrollbar }

  TATScrollbar = class(TCustomControl)
  private
    FKind: TScrollBarKind;
    FIndentCorner: Integer;
    FTheme: PATScrollbarTheme;
    FThemePainted: TATScrollbarTheme;
    FThemePaintedInit: boolean;
    FLastResizeW: integer; //issue #6730: LCL autosize passes call Resize even without a real size change
    FLastResizeH: integer;

    FPos: Int64;
    FMin: Int64;
    FMax: Int64;
    FSmallChange: Int64;
    FLargeChange: Int64;
    FPageSize: Int64;
    FDeltaOfThumb: Int64;

    //internal
    FRectMain: TRect; //area for scrolling
    FRectArrUp: TRect; //area for up or left arrow
    FRectArrDown: TRect; //area for down or right arrow
    FRectThumb: TRect; //area for scroll-thumb
    FRectCorner: TRect;
    FRectPageUp: TRect;
    FRectPageDown: TRect;

    FBitmap: TBitmap;
    FOnChange: TNotifyEvent;
    FOnOwnerDraw: TATScrollbarDrawEvent;
    FCompositedEnabled: boolean;

    //drag-drop
    FMouseDirectJumping: boolean;
    FMouseDown: boolean;
    FMouseDragOffset: Integer;
    FMouseDownOnUp,
    FMouseDownOnDown,
    FMouseDownOnThumb,
    FMouseDownOnPageUp,
    FMouseDownOnPageDown: boolean;
    FHoverElem: TATScrollbarHoverElem; //element under the cursor at the last paint or MouseMove

    function EffectiveRectSize: integer;

    procedure DoPaintArrow(C: TCanvas; const R: TRect; AType: TATScrollbarElemType; AActionEnabled: boolean);
    procedure DoPaintBackAndThumb(C: TCanvas);
    procedure DoPaintBackScrolling(C: TCanvas);
    procedure DoPaintTo(C: TCanvas);
    procedure DoPaintStd_Corner(C: TCanvas; const R: TRect);
    procedure DoPaintStd_Back(C: TCanvas; const R: TRect);
    procedure DoPaintStd_BackScrolling(C: TCanvas; const R: TRect);
    procedure DoPaintStd_Arrow(C: TCanvas; R: TRect; AType: TATScrollbarElemType; AActionEnabled: boolean);
    procedure DoPaintStd_Thumb(C: TCanvas; const R: TRect);

    function IsHorz: boolean;
    function CoordToPos(X, Y: Integer): Int64;
    procedure DoUpdateThumbRect;
    procedure DoUpdateCornerRect;
    procedure DoUpdatePosOnDrag(X, Y: Integer);
    procedure DoScrollBy(const ADelta: Int64);
    function DoDrawEvent(AType: TATScrollbarElemType; ACanvas: TCanvas; const ARect, ARect2: TRect): boolean;
    function WheelTargetControl: TControl;
    function PosToCoord(APos: Double): Integer;
    function DoScale(AValue: integer): integer;
    function IsThemeChangedForPaint: boolean;
    function BetterPtInRect(R: TRect; P: TPoint): boolean;
    function HoverElemAt(const P: TPoint): TATScrollbarHoverElem;

    procedure RepeatStep; // one arrow/page repeat tick, driven by the shared repeat timer
    procedure SetKind(AValue: TScrollBarKind);
    procedure SetPos(AValue: Int64);
    procedure SetMin(const Value: Int64);
    procedure SetMax(const Value: Int64);
    procedure SetPageSize(const Value: Int64);
    procedure SetIndentCorner(Value: Integer);

  public
    constructor Create(AOnwer: TComponent); override;
    destructor Destroy; override;
    function CanFocus: boolean; override;
    property Theme: PATScrollbarTheme read FTheme write FTheme;
    procedure Update; reintroduce;
    procedure WheelScroll(AWheelDelta: Integer);
  protected
    procedure MouseLeave; override;
    procedure MouseEnter; override;
    procedure Paint; override;
    procedure Resize; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
    procedure Click; override;
    {$ifdef windows}
    procedure EnableWinStyleComposited;
    procedure WMEraseBkgnd(var Message: TLMEraseBkgnd); message LM_ERASEBKGND;
    {$endif}
  published
    procedure ScrollBy(Delta: Integer); reintroduce;

    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Enabled;
    property DoubleBuffered;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property Visible;

    property Position: Int64 read FPos write SetPos default 0;
    property Min: Int64 read FMin write SetMin default 0;
    property Max: Int64 read FMax write SetMax default 100;
    property SmallChange: Int64 read FSmallChange write FSmallChange default 1;
    property LargeChange: Int64 read FLargeChange write FLargeChange default 0;
    property PageSize: Int64 read FPageSize write SetPageSize default 20;
    property Kind: TScrollBarKind read FKind write SetKind default sbHorizontal;
    property IndentCorner: Integer read FIndentCorner write SetIndentCorner default 0;

    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    property OnMouseDown;
    property OnMouseUp;
    property OnMouseEnter;
    property OnOwnerDraw: TATScrollbarDrawEvent read FOnOwnerDraw write FOnOwnerDraw;
    property OnContextPopup;
    property OnResize;
  end;

implementation

uses
  SysUtils, Math;

type
  { TATScrollbarRepeater - Single shared timer drives the arrow/page
    press-and-hold repeat for whichever scrollbar is currently held, instead of
    every scrollbar owning its own timer (wasteful with many bars in a heavy app). }
  TATScrollbarRepeater = class
  private
    FRepeatTimer: TTimer;
    FRepeatBar: TATScrollbar;
    FRepeatInterval: Integer; // fast interval to switch to after the initial delay
    procedure DoRepeatTimer(Sender: TObject);
  public
    constructor Create;
    destructor Destroy; override;
    procedure StartRepeat(ABar: TATScrollbar; AInitialDelay, ARepeatInterval: Integer);
    procedure StopRepeat(ABar: TATScrollbar);
  end;

var
  ScrollbarRepeater: TATScrollbarRepeater = nil;

constructor TATScrollbarRepeater.Create;
begin
  inherited Create();

  FRepeatTimer := TTimer.Create(nil);
  FRepeatTimer.Enabled := false;
  FRepeatTimer.OnTimer := DoRepeatTimer;
end;

destructor TATScrollbarRepeater.Destroy;
begin
  FreeAndNil(FRepeatTimer);
  inherited Destroy();
end;

procedure TATScrollbarRepeater.DoRepeatTimer(Sender: TObject);
begin
  // Only one scrollbar can be held at a time, so a single timer works
  if Assigned(FRepeatBar) then
    FRepeatBar.RepeatStep;

  // First tick fires after the longer initial delay; subsequent ticks use faster interval
  if (FRepeatTimer.Interval <> FRepeatInterval) then
    FRepeatTimer.Interval := FRepeatInterval;
end;

procedure TATScrollbarRepeater.StartRepeat(ABar: TATScrollbar; AInitialDelay, ARepeatInterval: Integer);
begin
  FRepeatBar := ABar;
  FRepeatInterval := ARepeatInterval;
  FRepeatTimer.Interval := AInitialDelay;
  FRepeatTimer.Enabled := True;
end;

procedure TATScrollbarRepeater.StopRepeat(ABar: TATScrollbar);
begin
  if (FRepeatBar = ABar) then
  begin
    FRepeatBar := nil;
    FRepeatTimer.Enabled := False;
  end;
end;

function IsDoubleBufferedNeeded: boolean;
begin
  Result := WidgetSet.GetLCLCapability(lcCanDrawOutsideOnPaint) = LCL_CAPABILITY_YES;
end;

{ TATScrollbar }

procedure TATScrollbar.MouseLeave;
begin
  inherited;
  FHoverElem:= ashNone;
  Invalidate;
end;

procedure TATScrollbar.MouseEnter;
begin
  inherited;
  Invalidate;
end;

constructor TATScrollbar.Create(AOnwer: TComponent);
begin
  inherited;

  Caption:= '';
  BorderStyle:= bsNone;
  ControlStyle:= ControlStyle+[csOpaque];

  FKind:= sbHorizontal;
  FIndentCorner:= 0;

  FTheme:= @ATScrollbarTheme;
  Width:= 200;
  Height:= FTheme.InitialSize;
  Color:= FTheme^.ColorBG;

  DoubleBuffered:= IsDoubleBufferedNeeded;

  FMin:= 0;
  FMax:= 100;
  FSmallChange:= 1;
  FLargeChange:= 0;
  FPageSize:= 20;

  FBitmap:= TBitmap.Create;
  BitmapResize(FBitmap, 600, 50);

  FMouseDown:= false;
  FMouseDragOffset:= 0;
  FHoverElem:= ashNone;
end;

destructor TATScrollbar.Destroy;
begin
  if Assigned(ScrollbarRepeater) then
    ScrollbarRepeater.StopRepeat(Self);
  FreeAndNil(FBitmap);
  inherited;
end;

function TATScrollbar.CanFocus: boolean;
begin
  Result:= false;
end;

procedure TATScrollbar.Update;
//fixes CudaText issue #6267: editor calls Update() on every its repaint
//(typing, CJK IME, autocomplete), and unconditional Invalidate here caused
//constant flickering of the whole bar on Windows (WM_ERASEBKGND fills BG,
//then WM_PAINT draws everything again). Invalidate only when size or theme
//is really changed; value changes are already invalidated in their setters
var
  NSize: integer;
begin
  NSize:= DoScale(FTheme^.InitialSize);
  if IsHorz then
  begin
    if Height<>NSize then
    begin
      Height:= NSize;
      Invalidate;
    end;
  end
  else
  begin
    if Width<>NSize then
    begin
      Width:= NSize;
      Invalidate;
    end;
  end;

  //theme could be changed at runtime (CudaText writes new colors to
  //ATScrollbarTheme when user switches UI theme): invalidate once here,
  //so new colors are painted on next paint pass
  if IsThemeChangedForPaint then
    Invalidate;
end;

function TATScrollbar.DoScale(AValue: integer): integer;
begin
  Result:= AValue * FTheme^.ScalePercents div 100;
end;

function TATScrollbar.IsThemeChangedForPaint: boolean;
//theme record has no managed fields, so record assignment copies the whole
//memory incl. alignment padding, and CompareMem gives no false mismatches
begin
  Result:= (not FThemePaintedInit) or
    (not CompareMem(@FThemePainted, FTheme, SizeOf(TATScrollbarTheme)));
end;

procedure TATScrollbar.Paint;
begin
  {$ifdef windows}
  EnableWinStyleComposited;
  {$endif}

  if DoubleBuffered then
  begin
    if Assigned(FBitmap) then
    begin
      DoPaintTo(FBitmap.Canvas);
      Canvas.Draw(0, 0, FBitmap);
    end;
  end
  else
    DoPaintTo(Canvas);
end;

procedure TATScrollbar.DoPaintTo(C: TCanvas);
var
  FSize: Integer;
begin
  FRectMain:= ClientRect;
  FRectArrUp:= Rect(0, 0, 0, 0);
  FRectArrDown:= Rect(0, 0, 0, 0);

  DoUpdateCornerRect;
  if not IsRectEmpty(FRectCorner) then
    if DoDrawEvent(aseCorner, C, FRectCorner, FRectCorner) then
      DoPaintStd_Corner(C, FRectCorner);

  C.Brush.Color:= ColorToRGB(FTheme^.ColorBorder);
  C.FillRect(FRectMain);

  InflateRect(FRectMain,
    -DoScale(FTheme^.BorderSize),
    -DoScale(FTheme^.BorderSize)
    );

  if IsHorz then
  begin
    //horz kind
    FSize:= Math.Min(
      FRectMain.Height * FTheme^.ArrowLengthPercents div 100,
      FRectMain.Width div 2
      );
    case FTheme^.ArrowStyleH of
      asaArrowsNormal:
        begin
          FRectArrUp:= Rect(FRectMain.Left, FRectMain.Top, FRectMain.Left+FSize, FRectMain.Bottom);
          FRectArrDown:= Rect(FRectMain.Right-FSize, FRectMain.Top, FRectMain.Right, FRectMain.Bottom);
          Inc(FRectMain.Left, FSize);
          Dec(FRectMain.Right, FSize);
        end;
      asaArrowsBelow:
        begin
          FRectArrUp:= Rect(FRectMain.Left, FRectMain.Top, FRectMain.Left+FSize, FRectMain.Bottom);
          FRectArrDown:= Rect(FRectMain.Left+FSize, FRectMain.Top, FRectMain.Left+2*FSize, FRectMain.Bottom);
          Inc(FRectMain.Left, 2*FSize);
        end;
      asaArrowsAbove:
        begin
          FRectArrDown:= Rect(FRectMain.Right-FSize, FRectMain.Top, FRectMain.Right, FRectMain.Bottom);
          FRectArrUp:= Rect(FRectMain.Right-2*FSize, FRectMain.Top, FRectMain.Right-FSize, FRectMain.Bottom);
          Dec(FRectMain.Right, 2*FSize);
        end;
    end;
    DoPaintArrow(C, FRectArrUp, aseArrowLeft, FPos>0);
    DoPaintArrow(C, FRectArrDown, aseArrowRight, FPos<FMax-FPageSize);
  end
  else
  begin
    //vertical kind
    FSize:= Math.Min(
      FRectMain.Width * FTheme^.ArrowLengthPercents div 100,
      FRectMain.Height div 2
      );
    case FTheme^.ArrowStyleV of
      asaArrowsNormal:
        begin
          FRectArrUp:= Rect(FRectMain.Left, FRectMain.Top, FRectMain.Right, FRectMain.Top+FSize);
          FRectArrDown:= Rect(FRectMain.Left, FRectMain.Bottom-FSize, FRectMain.Right, FRectMain.Bottom);
          Inc(FRectMain.Top, FSize);
          Dec(FRectMain.Bottom, FSize);
        end;
      asaArrowsBelow:
        begin
          FRectArrUp:= Rect(FRectMain.Left, FRectMain.Bottom-2*FSize, FRectMain.Right, FRectMain.Bottom-FSize);
          FRectArrDown:= Rect(FRectMain.Left, FRectMain.Bottom-FSize, FRectMain.Right, FRectMain.Bottom);
          Dec(FRectMain.Bottom, 2*FSize);
        end;
      asaArrowsAbove:
        begin
          FRectArrUp:= Rect(FRectMain.Left, FRectMain.Top, FRectMain.Right, FRectMain.Top+FSize);
          FRectArrDown:= Rect(FRectMain.Left, FRectMain.Top+FSize, FRectMain.Right, FRectMain.Top+2*FSize);
          Inc(FRectMain.Top, 2*FSize);
        end;
    end;
    DoPaintArrow(C, FRectArrUp, aseArrowUp, FPos>0);
    DoPaintArrow(C, FRectArrDown, aseArrowDown, FPos<Max-FPageSize);
  end;

  DoUpdateThumbRect;
  DoPaintBackAndThumb(C);
  DoPaintBackScrolling(C);

  //snapshot of theme, to detect runtime theme changes in Update()
  FThemePainted:= FTheme^;
  FThemePaintedInit:= true;

  //the hover state just painted, so MouseMove compares against what is on screen
  //even when the rects moved under a still cursor
  FHoverElem:= HoverElemAt(ScreenToClient(Mouse.CursorPos));
end;

procedure TATScrollbar.DoPaintBackAndThumb(C: TCanvas);
var
  Typ: TATScrollbarElemType;
begin
  if IsHorz then
    Typ:= aseBackAndThumbH
  else
    Typ:= aseBackAndThumbV;

  if DoDrawEvent(Typ, C, FRectMain, FRectThumb) then
  begin
    DoPaintStd_Back(C, FRectMain);
    if not IsRectEmpty(FRectThumb) then
      DoPaintStd_Thumb(C, FRectThumb);
  end;
end;

procedure TATScrollbar.DoPaintBackScrolling(C: TCanvas);
var
  Typ: TATScrollbarElemType;
begin
  if FMouseDirectJumping then exit;

  if IsHorz then
    Typ:= aseScrollingAreaH
  else
    Typ:= aseScrollingAreaV;

  if FMouseDown and FMouseDownOnPageUp then
    if DoDrawEvent(Typ, C, FRectPageUp, FRectPageUp) then
      DoPaintStd_BackScrolling(C, FRectPageUp);

  if FMouseDown and FMouseDownOnPageDown then
    if DoDrawEvent(Typ, C, FRectPageDown, FRectPageDown) then
      DoPaintStd_BackScrolling(C, FRectPageDown);
end;

function TATScrollbar.BetterPtInRect(R: TRect; P: TPoint): boolean;
//this wrapper is to catch MouseDown on the right-most pixels
begin
  if IsHorz then
    Inc(R.Bottom)
  else
    Inc(R.Right);
  Result:= PtInRect(R, P);
end;

function TATScrollbar.HoverElemAt(const P: TPoint): TATScrollbarHoverElem;
//same full rects as the hover tests in painting and in owner-draw handlers
begin
  if PtInRect(FRectArrUp, P) then
    Result:= ashArrowUp
  else
  if PtInRect(FRectArrDown, P) then
    Result:= ashArrowDown
  else
  if PtInRect(FRectThumb, P) then
    Result:= ashThumb
  else
  if PtInRect(FRectPageUp, P) then
    Result:= ashPageUp
  else
  if PtInRect(FRectPageDown, P) then
    Result:= ashPageDown
  else
    Result:= ashNone;
end;

procedure TATScrollbar.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  NScrollVal: Int64;
begin
  inherited;

  FMouseDown:= Button in [mbLeft, mbMiddle];
  FMouseDownOnThumb:= BetterPtInRect(FRectThumb, Point(X, Y));
  FMouseDownOnUp:= BetterPtInRect(FRectArrUp, Point(X, Y));
  FMouseDownOnDown:= BetterPtInRect(FRectArrDown, Point(X, Y));
  FMouseDownOnPageUp:= BetterPtInRect(FRectPageUp, Point(X, Y));
  FMouseDownOnPageDown:= BetterPtInRect(FRectPageDown, Point(X, Y));
  FMouseDirectJumping:= false;

  Invalidate;

  if IsHorz then
    FMouseDragOffset:= X-FRectThumb.Left
  else
    FMouseDragOffset:= Y-FRectThumb.Top;

  if FMouseDown then
  begin
    if FMouseDownOnUp then
    begin
      DoScrollBy(-FSmallChange);
      ScrollbarRepeater.StartRepeat(Self, FTheme^.TimerInterval, FTheme^.TimerIntervalRepeat);
    end
    else
    if FMouseDownOnDown then
    begin
      DoScrollBy(FSmallChange);
      ScrollbarRepeater.StartRepeat(Self, FTheme^.TimerInterval, FTheme^.TimerIntervalRepeat);
    end
    else
    if FMouseDownOnPageUp or FMouseDownOnPageDown then
    begin
      FMouseDirectJumping:=
        (Button=mbMiddle) xor //middle-click makes different choice
        (((Button=mbLeft) and (ssShift in Shift)) or
         FTheme^.DirectJumpOnClickPageUpDown);

      if FMouseDirectJumping then
      begin
        FMouseDownOnThumb:= true;
        FMouseDragOffset:= 0;

        Position:= Math.Min(FMax-FPageSize,
                   Math.Max(FMin,
                   CoordToPos(X, Y)));
      end
      else
      begin
        if FLargeChange>0 then
          NScrollVal:= FLargeChange
        else
          NScrollVal:= FPageSize;

        if FMouseDownOnPageUp then
          DoScrollBy(-NScrollVal)
        else
          DoScrollBy(NScrollVal);

        ScrollbarRepeater.StartRepeat(Self, FTheme^.TimerInterval, FTheme^.TimerIntervalRepeat);
      end;
    end;
  end;
end;

procedure TATScrollbar.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
begin
  inherited;

  FMouseDown:= false;
  FMouseDownOnThumb:= false;

  FMouseDownOnUp:= false;
  FMouseDownOnDown:= false;

  if Assigned(ScrollbarRepeater) then
    ScrollbarRepeater.StopRepeat(Self);
  Invalidate;
end;

procedure TATScrollbar.Resize;
begin
  inherited;

  //issue #6730 (same fix as TATButton.Resize in atbuttons.pas): LCL's
  //DoAllAutoSize->CallAllOnResize calls Resize even when bounds did NOT
  //change. Only a real size change must repaint.
  if (FLastResizeW=Width) and (FLastResizeH=Height) then exit;
  FLastResizeW:= Width;
  FLastResizeH:= Height;

  if Assigned(FBitmap) then
    BitmapResizeBySteps(FBitmap, Width, Height);

  Invalidate;
end;

{$ifdef windows}
procedure TATScrollbar.EnableWinStyleComposited;
begin
  //fix CudaText issue #6267 regression: setting WS_EX_COMPOSITED in
  //CreateParams made the redirected surface white before the first WM_PAINT
  //(visible white flash on startup, dark theme + maximized window), same as
  //TATButton. Enable the style lazily after the first correct Paint, so the
  //startup frame is painted by the normal path, and all later repaints
  //(typing, IME, autocomplete, editor scrolling) are flicker-free.
  if FCompositedEnabled then exit;
  FCompositedEnabled:= true;
  if HandleAllocated then
    SetWindowLongPtrW(Handle, GWL_EXSTYLE,
      GetWindowLongPtrW(Handle, GWL_EXSTYLE) or WS_EX_COMPOSITED);
end;

procedure TATScrollbar.WMEraseBkgnd(var Message: TLMEraseBkgnd);
var
  R: TRect;
begin
  //to avoid flickering with white on app startup
  if (Message.DC<>0) then
  begin
    Brush.Color:= ATScrollbarTheme.ColorBG;
    R.Left:= 0;
    R.Top:= 0;
    R.Width:= Width;
    R.Height:= Height;
    Windows.FillRect(Message.DC, R, Brush.Reference.Handle);
  end;

  //to remove flickering on resize and mouse-over
  Message.Result:= 1;
end;
{$endif}

procedure TATScrollbar.Click;
var
  Ctl: TWinControl;
begin
  inherited;

  if Theme^.ClickFocusesParentControl then
    if Parent is TWinControl then
    begin
      Ctl:= TWinControl(Parent);
      if Ctl.Visible and Ctl.Enabled and Ctl.CanFocus then
        Ctl.SetFocus;
    end;
end;

function TATScrollbar.DoDrawEvent(AType: TATScrollbarElemType; ACanvas: TCanvas; const ARect, ARect2: TRect): boolean;
begin
  Result:= true;
  if Assigned(FOnOwnerDraw) then
    FOnOwnerDraw(Self, AType, ACanvas, ARect, ARect2, Result);
end;

procedure TATScrollbar.SetKind(AValue: TScrollBarKind);
begin
  if AValue=FKind then Exit;
  FKind:= AValue;

  if IsHorz then
  begin
    Width:= 200;
    Height:= FTheme^.InitialSize;
  end
  else
  begin
    Height:= 200;
    Width:= FTheme^.InitialSize;
  end;
end;

procedure TATScrollbar.DoPaintArrow(C: TCanvas; const R: TRect; AType: TATScrollbarElemType; AActionEnabled: boolean);
begin
  if IsRectEmpty(R) then exit;
  if DoDrawEvent(AType, C, R, R) then
    DoPaintStd_Arrow(C, R, AType, AActionEnabled);
end;

procedure TATScrollbar.DoPaintStd_Arrow(C: TCanvas; R: TRect; AType: TATScrollbarElemType; AActionEnabled: boolean);
var
  P: TPoint;
  NSize: Integer;
  NColorBack, NColorSymbol: TColor;
  bOver: boolean;
begin
  if IsRectEmpty(R) then exit;
  C.Brush.Color:= ColorToRGB(FTheme^.ColorArrowBorder);
  C.FillRect(R);

  //hover is tested on the full rect, the one MouseMove tracks for repainting
  P:= ScreenToClient(Mouse.CursorPos);
  bOver:= PtInRect(R, P);

  InflateRect(R, -1, -1);
  NColorBack:= FTheme^.ColorArrowFill;
  NColorSymbol:= FTheme^.ColorArrowSign;

  if (FMouseDownOnUp and (AType in [aseArrowUp, aseArrowLeft])) or
    (FMouseDownOnDown and (AType in [aseArrowDown, aseArrowRight])) then
  begin
    NColorBack:= ColorToRGB(FTheme^.ColorArrowFillPressed);
    NColorSymbol:= ColorToRGB(FTheme^.ColorArrowSignPressed);
  end
  else
  if bOver then
  begin
    NColorBack:= ColorToRGB(FTheme^.ColorArrowFillOver);
    NColorSymbol:= ColorToRGB(FTheme^.ColorArrowSignOver);
  end;

  if not AActionEnabled then
    NColorSymbol:= FTheme^.ColorArrowSign;

  C.Brush.Color:= NColorBack;
  C.FillRect(R);

  P:= CenterPoint(R);
  NSize:= DoScale(FTheme^.ArrowSize);

  case AType of
    aseArrowUp:
      CanvasPaintTriangleUp(C, NColorSymbol, P, NSize);
    aseArrowDown:
      CanvasPaintTriangleDown(C, NColorSymbol, P, NSize);
    aseArrowLeft:
      CanvasPaintTriangleLeft(C, NColorSymbol, P, NSize);
    aseArrowRight:
      CanvasPaintTriangleRight(C, NColorSymbol, P, NSize);
    else
      Exit;
  end;
end;

function TATScrollbar.IsHorz: boolean;
begin
  Result:= FKind=sbHorizontal;
end;

function TATScrollbar.EffectiveRectSize: integer;
begin
  if IsHorz then
    Result:= FRectMain.Width
  else
    Result:= FRectMain.Height;

  if FDeltaOfThumb<0 then
    Inc(Result, FDeltaOfThumb);

  if Result<1 then
    Result:= 1;
end;

function TATScrollbar.PosToCoord(APos: Double): Integer;
var
  N0: Integer;
begin
  if IsHorz then
  begin
    N0:= FRectMain.Left;
  end
  else
  begin
    N0:= FRectMain.Top;
  end;
  Result:= N0 + Round((APos-FMin) * EffectiveRectSize / Math.Max(1, FMax-FMin));
end;

procedure TATScrollbar.DoUpdateThumbRect;
var
  R: TRect;
  NMin: integer;
begin
  FRectThumb:= Rect(0, 0, 0, 0);
  FRectPageUp:= Rect(0, 0, 0, 0);
  FRectPageDown:= Rect(0, 0, 0, 0);
  NMin:= FTheme^.ThumbMinSize;

  if IsHorz then
  begin
    if FRectMain.Width<FTheme^.MinSizeToShowThumb then Exit;
    R.Top:= FRectMain.Top;
    R.Bottom:= FRectMain.Bottom;
    R.Left:= PosToCoord(FPos);
    R.Right:= PosToCoord(FPos+FPageSize);
    FDeltaOfThumb:= R.Right-R.Left-NMin;
    R.Left:= Math.Min(R.Left, FRectMain.Right-NMin);
    R.Right:= Math.Max(R.Right, R.Left+NMin);
    R.Right:= Math.Min(R.Right, FRectMain.Right);
  end
  else
  begin
    if FRectMain.Height<FTheme^.MinSizeToShowThumb then Exit;
    R.Left:= FRectMain.Left;
    R.Right:= FRectMain.Right;
    R.Top:= PosToCoord(FPos);
    R.Bottom:= PosToCoord(FPos+FPageSize);
    FDeltaOfThumb:= R.Bottom-R.Top-NMin;
    R.Top:= Math.Min(R.Top, FRectMain.Bottom-NMin);
    R.Bottom:= Math.Max(R.Bottom, R.Top+NMin);
    R.Bottom:= Math.Min(R.Bottom, FRectMain.Bottom);
  end;
  FRectThumb:= R;

  if IsHorz then
  begin
    FRectPageUp:= Rect(FRectMain.Left, FRectMain.Top, FRectThumb.Left, FRectMain.Bottom);
    FRectPageDown:= Rect(FRectThumb.Right, FRectMain.Top, FRectMain.Right, FRectMain.Bottom);
  end
  else
  begin
    FRectPageUp:= Rect(FRectMain.Left, FRectMain.Top, FRectMain.Right, FRectThumb.Top);
    FRectPageDown:= Rect(FRectMain.Left, FRectThumb.Bottom, FRectMain.Right, FRectMain.Bottom);
  end;
end;

procedure TATScrollbar.DoPaintStd_Thumb(C: TCanvas; const R: TRect);

  procedure PaintMarkerHorz(X: integer; NDecorSize, NDecorSpace, NOffset, NInc: integer);
  var
    i: integer;
  begin
    for i:= 0 to NDecorSize-1 do
    begin
      C.MoveTo(X-NDecorSpace*i + NInc, R.Top+NOffset);
      C.LineTo(X-NDecorSpace*i + NInc, R.Bottom-NOffset);
      if i>0 then
      begin
        C.MoveTo(X+NDecorSpace*i + NInc, R.Top+NOffset);
        C.LineTo(X+NDecorSpace*i + NInc, R.Bottom-NOffset);
      end;
    end;
  end;

  procedure PaintMarkerVert(Y: integer; NDecorSize, NDecorSpace, NOffset, NInc: integer);
  var
    i: integer;
  begin
    for i:= 0 to NDecorSize-1 do
    begin
      C.MoveTo(R.Left+NOffset, Y-NDecorSpace*i + NInc);
      C.LineTo(R.Right-NOffset, Y-NDecorSpace*i + NInc);
      if i>0 then
      begin
        C.MoveTo(R.Left+NOffset, Y+NDecorSpace*i + NInc);
        C.LineTo(R.Right-NOffset, Y+NDecorSpace*i + NInc);
      end;
    end;
  end;

var
  P: TPoint;
  NColorFill, NColorBorder, NColorBack: TColor;
  NColorThumbDecor1, NColorThumbDecor2: TColor;
  NOffset, NDecorSize, NDecorSpace: integer;
begin
  NColorFill:= ColorToRGB(FTheme^.ColorThumbFill);
  NColorBorder:= ColorToRGB(FTheme^.ColorThumbBorder);
  NColorBack:= FTheme^.ColorBG;

  NColorThumbDecor1:= ColorToRGB(FTheme^.ColorThumbDecor);
  NColorThumbDecor2:= ColorToRGB(FTheme^.ColorThumbDecor2);

  NOffset:= DoScale(FTheme^.ThumbMarkerOffset);
  NDecorSize:= FTheme^.ThumbMarkerDecorSize;
  NDecorSpace:= DoScale(FTheme^.ThumbMarkerDecorSpace);

  {
  if NBorderSize>0 then
  begin
    if IsHorz then
    begin
      Inc(R.Top, NBorderSize);
      Dec(R.Bottom, NBorderSize);
    end
    else
    begin
      Inc(R.Left, NBorderSize);
      Dec(R.Right, NBorderSize);
    end;
  end;
  }

  if FMouseDownOnThumb then
    NColorFill:= ColorToRGB(FTheme^.ColorThumbFillPressed)
  else
  begin
    P:= Mouse.CursorPos;
    P:= ScreenToClient(P);
    if PtInRect(R, P) then
      NColorFill:= ColorToRGB(FTheme^.ColorThumbFillOver);
  end;

  C.Brush.Color:= NColorFill;
  C.Pen.Color:= NColorBorder;
  C.Rectangle(R);

  if FTheme^.ThumbRoundedRect then
    CanvasPaintRoundedCorners(
      C, R,
      [acckLeftTop, acckRightTop, acckLeftBottom, acckRightBottom],
      NColorBack,
      NColorBorder,
      NColorFill);

  if IsHorz then
  begin
    if R.Width>FTheme^.ThumbMarkerMinimalSize then
    begin
      P:= CenterPoint(R);
      if FTheme^.ThumbMarkerDecorDouble then
        Inc(P.X);

      C.Pen.Color:= NColorThumbDecor1;
      PaintMarkerHorz(P.X, NDecorSize, NDecorSpace, NOffset, 0);

      if FTheme^.ThumbMarkerDecorDouble then
      begin
        C.Pen.Color:= NColorThumbDecor2;
        PaintMarkerHorz(P.X, NDecorSize, NDecorSpace, NOffset, -1);
      end;
    end;
  end
  else
  begin
    if R.Height>FTheme^.ThumbMarkerMinimalSize then
    begin
      P:= CenterPoint(R);
      if FTheme^.ThumbMarkerDecorDouble then
        Inc(P.Y);

      C.Pen.Color:= NColorThumbDecor1;
      PaintMarkerVert(P.Y, NDecorSize, NDecorSpace, NOffset, 0);

      if FTheme^.ThumbMarkerDecorDouble then
      begin
        C.Pen.Color:= NColorThumbDecor2;
        PaintMarkerVert(P.Y, NDecorSize, NDecorSpace, NOffset, -1);
      end;
    end;
  end;
end;

procedure TATScrollbar.SetMax(const Value: Int64);
begin
  if FMax<>Value then
  begin
    FMax:= Value;
    FPos:= Math.Min(FPos, FMax);
    Invalidate;
  end;
end;

procedure TATScrollbar.SetMin(const Value: Int64);
begin
  if FMin<>Value then
  begin
    FMin:= Value;
    FPos:= Math.Max(FPos, FMin);
    Invalidate;
  end;
end;

procedure TATScrollbar.SetPageSize(const Value: Int64);
begin
  if FPageSize<>Value then
  begin
    FPageSize:= Value;
    Invalidate;
  end;
end;

procedure TATScrollbar.SetPos(AValue: Int64);
begin
  if AValue>FMax then
    AValue:= FMax;
  if AValue<FMin then
    AValue:= FMin;

  if FPos<>AValue then
  begin
    FPos:= AValue;

    //fixes CudaText issue #6267: editor sets Position from UpdateScrollbars()
    //on every repaint (typing, CJK IME, autocomplete), and sync Repaint here
    //caused flicker: it painted the scrollbar nested inside editor's own
    //paint cycle. Invalidate is enough for such programmatic updates.
    //Sync Repaint is kept only for mouse interaction (dragging thumb,
    //holding arrow/page-area): it gives instant feedback there, and fixes
    //the old bug of 2019-09-13 "slow repainting on dragging thumb,
    //on big files" (async painting was delayed by editor's heavy paints).
    if FMouseDown then
    begin
      {$IF Defined(LCLWin32)}
      Repaint;
      {$else}
      Invalidate;
      {$endif}
    end
    else
      Invalidate;

    if Assigned(FOnChange) then
      FOnChange(Self);
  end;
end;

procedure TATScrollbar.SetIndentCorner(Value: Integer);
begin
  if FIndentCorner<>Value then
  begin
    FIndentCorner:= Value;
    Invalidate;
  end;
end;

procedure TATScrollbar.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  NElem: TATScrollbarHoverElem;
  bRepaint: boolean;
begin
  inherited;
  bRepaint:= false;

  //workaround for Lazarus issue: MouseUp is not called
  //if middle-button is released when cursor is out of control
  if [ssLeft, ssMiddle]*Shift=[] then
  begin
    //end the press-and-hold too, or the shared repeater keeps scrolling
    if FMouseDown then
    begin
      FMouseDownOnUp:= false;
      FMouseDownOnDown:= false;
      if Assigned(ScrollbarRepeater) then
        ScrollbarRepeater.StopRepeat(Self);
      bRepaint:= true;
    end;
    if FMouseDownOnThumb then
      bRepaint:= true;

    FMouseDown:= false;
    FMouseDownOnThumb:= false;
  end;

  NElem:= HoverElemAt(Point(X, Y));
  if NElem<>FHoverElem then
  begin
    FHoverElem:= NElem;
    bRepaint:= true;
  end;

  if FMouseDown and FMouseDownOnThumb then
    bRepaint:= true;

  //before the drag's SetPos, whose sync Repaint (Win32) then paints it once
  if bRepaint then
    Invalidate;

  if FMouseDown and FMouseDownOnThumb then
  begin
    DoUpdatePosOnDrag(X, Y);
  end;
end;

function TATScrollbar.CoordToPos(X, Y: Integer): Int64;
begin
  if IsHorz then
    Result:= FMin + Int64(X-FRectMain.Left) * (FMax-FMin) div EffectiveRectSize
  else
    Result:= FMin + Int64(Y-FRectMain.Top) * (FMax-FMin) div EffectiveRectSize;
end;

procedure TATScrollbar.DoUpdatePosOnDrag(X, Y: Integer);
var
  N: Int64;
begin
  N:= CoordToPos(
    X-FMouseDragOffset,
    Y-FMouseDragOffset);
  N:= Math.Max(N, FMin);
  N:= Math.Min(N, FMax-FPageSize);
  SetPos(N);
end;

procedure TATScrollbar.DoScrollBy(const ADelta: Int64);
var
  N: Int64;
begin
  N:= FPos+ADelta;
  if (ADelta>0) then
    N:= Math.Min(N, FMax-FPageSize);
  SetPos(N);
end;

procedure TATScrollbar.WheelScroll(AWheelDelta: Integer);
var
  LinesPerNotch, PerNotch, Step, NewPos: Int64;
begin
  //Simba: a line is SmallChange, so pixel-scrolled controls scroll by their line height
  LinesPerNotch:= Mouse.WheelScrollLines;
  if (LinesPerNotch < 0) then
    PerNotch:= Math.Max(FPageSize - FSmallChange, FSmallChange)
  else
    PerNotch:= LinesPerNotch * FSmallChange;

  Step:= (AWheelDelta * PerNotch) div 120;
  if (Step = 0) then
    if (AWheelDelta > 0) then Step:= 1 else Step:= -1;

  NewPos:= FPos - Step;
  if (NewPos > FMax - FPageSize) then NewPos:= FMax - FPageSize;
  if (NewPos < FMin) then NewPos:= FMin;
  SetPos(NewPos);
end;

function TATScrollbar.WheelTargetControl: TControl;
var
  i: Integer;
  C: TControl;
begin
  // Find the "sibling" control that fills the parent (alClient)
  // Other scrollbars and the bar itself are skipped.
  Result:= nil;
  if (Parent = nil) then
    Exit;
  for i:= 0 to Parent.ControlCount-1 do
  begin
    C := Parent.Controls[i];
    if (C = Self) or (C is TATScrollbar) or (not C.Visible) then
      Continue;
    if (C.Align = alClient) then
      Exit(C);
    if (Result = nil) then
      Result := C; // fallback when nothing is alClient
  end;
end;

function TATScrollbar.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
var
  Target: TControl;
begin
  Target := WheelTargetControl;
  if Assigned(Target) then
    Target.Perform(LM_MOUSEWHEEL, WheelDelta shl 16, 0) // WheelDelta goes in the high word of WParam
  else
    WheelScroll(WheelDelta);

  Result := True;
end;

procedure TATScrollbar.RepeatStep;
var
  P: TPoint;
begin
  P:= Mouse.CursorPos;
  P:= ScreenToClient(P);

  if FMouseDownOnDown and PtInRect(FRectArrDown, P) then
    DoScrollBy(FSmallChange)
  else
  if FMouseDownOnUp and PtInRect(FRectArrUp, P) then
    DoScrollBy(-FSmallChange)
  else
  if FMouseDownOnPageDown and PtInRect(FRectPageDown, P) then
    DoScrollBy(FPageSize)
  else
  if FMouseDownOnPageUp and PtInRect(FRectPageUp, P) then
    DoScrollBy(-FPageSize);
end;

procedure TATScrollbar.DoPaintStd_Corner(C: TCanvas; const R: TRect);
begin
  if IsRectEmpty(R) then exit;
  C.Brush.Color:= ColorToRGB(FTheme^.ColorCorner);
  C.FillRect(R);
end;

procedure TATScrollbar.DoPaintStd_Back(C: TCanvas; const R: TRect);
begin
  if IsRectEmpty(R) then exit;
  C.Brush.Color:= ColorToRGB(FTheme^.ColorBG);
  C.FillRect(R);
end;

procedure TATScrollbar.DoPaintStd_BackScrolling(C: TCanvas; const R: TRect);
begin
  if IsRectEmpty(R) then exit;
  C.Brush.Color:= ColorToRGB(FTheme^.ColorScrolled);
  C.FillRect(R);
end;

procedure TATScrollbar.DoUpdateCornerRect;
var
  w, h, Delta: integer;
begin
  w:= Width;
  h:= Height;
  FRectCorner:= Rect(0, 0, 0, 0);

  if IsHorz then
    Delta:= FIndentCorner * h div 100
  else
    Delta:= FIndentCorner * w div 100;

  if IsHorz then
  begin
    if Delta>0 then
    begin
      FRectCorner:= Rect(w-Delta, 0, w, h);
      Dec(FRectMain.Right, Delta);
    end
    else
    if Delta<0 then
    begin
      FRectCorner:= Rect(0, 0, Abs(Delta), h);
      Inc(FRectMain.Left, Abs(Delta));
    end;
  end
  else
  begin
    if Delta>0 then
    begin
      FRectCorner:= Rect(0, h-Delta, w, h);
      Dec(FRectMain.Bottom, Delta);
    end
    else
    if Delta<0 then
    begin
      FRectCorner:= Rect(0, 0, w, Abs(Delta));
      Inc(FRectMain.Top, Abs(Delta));
    end;
  end;
end;

procedure TATScrollbar.ScrollBy(Delta: Integer);
begin
  DoScrollBy(Delta);
end;

initialization
  with ATScrollbarTheme do
  begin
    ColorCorner := $d0d0d0;
    ColorBG:= $d0d0d0;
    ColorBorder:= clLtGray;
    ColorThumbBorder:= $808080;
    ColorThumbFill:= $c0c0c0;
    ColorThumbFillOver:= $d0d0d0;
    ColorThumbFillPressed:= $e0c0c0;
    ColorThumbDecor:= ColorThumbBorder;
    ColorThumbDecor2:= clWhite;

    ColorArrowBorder:= $808080;
    ColorArrowFill:= $c0c0c0;
    ColorArrowFillOver:= $d0d0d0;
    ColorArrowFillPressed:= $e0a0a0;

    ColorArrowSign:= $404040;
    ColorArrowSignOver:= ColorArrowSign;
    ColorArrowSignPressed:= ColorArrowSign;
    ColorScrolled:= $d0b0b0;

    InitialSize:= 14;
    ScalePercents:= 100;
    ArrowStyleH:= asaArrowsNormal;
    ArrowStyleV:= asaArrowsNormal;
    ArrowSize:= 2;
    ArrowLengthPercents:= 100;
    BorderSize:= 0;
    TimerInterval:= 300;
    TimerIntervalRepeat:= 30;
    DirectJumpOnClickPageUpDown:= false;
    ClickFocusesParentControl:= true;

    MinSizeToShowThumb:= 20;
    ThumbMinSize:= 16;
    ThumbMarkerOffset:= 3;
    ThumbMarkerMinimalSize:= 20;
    ThumbMarkerDecorSize:= 2;
    ThumbMarkerDecorSpace:= 2;
    ThumbMarkerDecorDouble:= false;
    ThumbRoundedRect := {$ifdef darwin} false {$else} true {$endif};
  end;

  ScrollbarRepeater := TATScrollbarRepeater.Create();

finalization
  FreeAndNil(ScrollbarRepeater);

end.
