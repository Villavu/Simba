{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------

  Auto complete (Ctrl + Space, or typing "."): the declarations in scope, filtered by the word at
  the caret.
}
unit simba.ide_editor_completionbox;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Graphics, Forms, LCLType,
  SynEdit, SynEditTypes, SynEditKeyCmds,
  simba.base,
  simba.ide_completionboxform,
  simba.ide_codetools_parser,
  simba.ide_codetools_insight,
  simba.ide_editor;

type
  // The declarations to pick from, and the ones that match a filter.
  TSimbaCompletionList = class
  protected
    FDecls: TDeclarationArray;   // locals then the rest, each part by name
    FNames: TStringArray;        // FDecls' names in upper case
    FLocalCount: Int32;
    FMatches: TIntegerArray;     // FDecls indices, in the order shown
    FFilter: String;             // what FMatches matched, in upper case

    function GetCount: Integer;
    function GetItem(Index: Integer): TDeclaration;
  public
    procedure SetDecls(LocalDecls, GlobalDecls: TDeclarationArray);
    // Ranked by the first match's position and how much of the name it is, earlier and fuller
    // first, ties by name; locals before the rest. A filter that only grew searches the last matches.
    procedure Match(const Filter: String);

    property Count: Integer read GetCount;
    // nil if out of range
    property Items[Index: Integer]: TDeclaration read GetItem; default;
  end;

  TSimbaCompletionBox = class(TSimbaEditorPlugin)
  protected
    FForm: TSimbaCompletionBoxForm;
    FCodeinsight: TCodeinsight;
    FList: TSimbaCompletionList;
    FStart: TPoint;              // where the word being completed starts, logical
    FFilter: String;             // the word, up to the caret
    FTextColor: TColor;

    // what follows the name; IsHint adds a variable's default value
    function GetDeclText(Decl: TDeclaration; IsHint: Boolean): String;
    // Each draws from R.Left, unless Measure, and returns the width it takes.
    function PaintColumn(Canvas: TCanvas; R: TRect; Decl: TDeclaration; Measure: Boolean): Integer;
    function PaintName(Canvas: TCanvas; R: TRect; const AName: String; Measure: Boolean): Integer;
    function PaintText(Canvas: TCanvas; R: TRect; const AText: String; Measure: Boolean): Integer;
    function PaintRow(Canvas: TCanvas; Index: Integer; R: TRect; IsHint, Measure: Boolean): Integer;

    // what to offer at the caret, and the part of the word before it; False if nothing
    function GetDecls(out LocalDecls, GlobalDecls: TDeclarationArray; out Filter: String): Boolean;
    procedure Open;
    // re-reads the word up to the caret; closes if the caret left it or nothing matches
    procedure Refilter;
    // closes, and replaces the word at the caret with the selection, then KeyChar
    procedure Accept(KeyChar: TUTF8Char);
    procedure Close;
    procedure ContinueCompletion(Data: PtrInt);

    procedure DoPaintRow(Canvas: TCanvas; Index: Integer; R: TRect; InHint: Boolean);
    function DoRowWidth(Canvas: TCanvas; Index: Integer): Integer;
    procedure DoFormPick(Sender: TObject);
    procedure DoFormCancel(Sender: TObject);
    procedure DoFormHide(Sender: TObject);
    // from the box, or from the editor before the box took focus
    procedure DoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure DoKeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
    procedure DoEditorKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure DoEditorStatusChange(Sender: TObject; Changes: TSynStatusChanges);
    procedure DoEditorCommand(Sender: TObject; AfterProcessing: Boolean; var Handled: Boolean; var Command: TSynEditorCommand; var AChar: TUTF8Char; Data: Pointer; HandlerData: Pointer);
  public
    constructor Create(AEditor: TSimbaEditor); override;
    destructor Destroy; override;

    procedure HidePopups; override;
  end;

implementation

uses
  Character, LazUTF8, ATCanvasPrimitives,
  simba.array_algorithm, simba.vartype_string, simba.settings,
  simba.component_theme,
  simba.ide_editor_commands, simba.ide_codetools_setup;

const
  IDENT_CHARS = ['A'..'Z', 'a'..'z', '0'..'9', '_'];

function CompareDeclarations(const A, B: TDeclaration): Integer;
begin
  Result := CompareText(A.Name, B.Name);
end;

function IsIdentifierChar(P: PChar): Boolean;
var
  U: UnicodeString;
  I: Integer;
  L: SizeUInt;
begin
  Result := P^ in IDENT_CHARS;
  if Result then
    Exit;
  I := UTF8CodepointSize(P);
  if (I <= 1) then
    Exit;
  SetLength(U, 3); // a surrogate pair and the trailing #0
  if (ConvertUTF8ToUTF16(PWideChar(U), 3, P, I, [toInvalidCharToSymbol], L) = trNoError) then
    Result := TCharacter.IsLetterOrDigit(U, 1);
end;

function IsIdentifier(const Str: String): Boolean;
var
  P: PChar;
begin
  P := PChar(Str);
  while (P^ <> #0) do
  begin
    if not IsIdentifierChar(P) then
      Exit(False);
    Inc(P, UTF8CodepointSize(P));
  end;
  Result := True;
end;

function TSimbaCompletionList.GetCount: Integer;
begin
  Result := Length(FMatches);
end;

function TSimbaCompletionList.GetItem(Index: Integer): TDeclaration;
begin
  if (Index >= 0) and (Index < Length(FMatches)) then
    Result := FDecls[FMatches[Index]]
  else
    Result := nil;
end;

procedure TSimbaCompletionList.SetDecls(LocalDecls, GlobalDecls: TDeclarationArray);
var
  Total: Int32;

  procedure Add(Decls: TDeclarationArray);
  var
    Decl: TDeclaration;
    StartIndex: Int32;
  begin
    StartIndex := Total;
    for Decl in Decls do
      if (Decl.Name <> '') and not ((Decl is TDeclaration_Method) and (TDeclaration_Method(Decl).isOverride or TDeclaration_Method(Decl).isOperator)) then
      begin
        FDecls[Total] := Decl;
        Inc(Total);
      end;

    specialize TArraySortFunc<TDeclaration>.QuickSort(FDecls, StartIndex, Total - 1, @CompareDeclarations);
  end;

var
  I: Int32;
begin
  SetLength(FDecls, Length(LocalDecls) + Length(GlobalDecls));
  Total := 0;
  Add(LocalDecls);
  FLocalCount := Total;
  Add(GlobalDecls);
  SetLength(FDecls, Total);

  SetLength(FNames, Total);
  for I := 0 to Total - 1 do
    FNames[I] := FDecls[I].Name.ToUpper();

  SetLength(FMatches, Total);
  for I := 0 to Total - 1 do
    FMatches[I] := I;
  FFilter := '';
end;

procedure TSimbaCompletionList.Match(const Filter: String);
var
  Upper: String;
  Weights: TInt64Array;
  I, Index, MatchPos, MatchCount, LocalCount: Int32;
begin
  Upper := Filter.ToUpper();

  if (Upper = '') or (Copy(Upper, 1, Length(FFilter)) <> FFilter) then
  begin
    SetLength(FMatches, Length(FDecls));
    for I := 0 to High(FMatches) do
      FMatches[I] := I;
  end;

  if (Upper <> '') then
  begin
    SetLength(Weights, Length(FMatches));
    MatchCount := 0;
    LocalCount := 0;
    for I := 0 to High(FMatches) do
    begin
      Index := FMatches[I];
      MatchPos := Pos(Upper, FNames[Index]);
      if (MatchPos > 0) then
      begin
        FMatches[MatchCount] := Index;
        Weights[MatchCount] := Int64((100 - Round(Length(Upper) / Length(FNames[Index]) * 100)) + MatchPos * 100) * Length(FDecls) + Index;
        if (Index < FLocalCount) then
          Inc(LocalCount);
        Inc(MatchCount);
      end;
    end;
    SetLength(FMatches, MatchCount);

    specialize TArraySortWeighted<Integer, Int64>.QuickSort(FMatches, Weights, 0, LocalCount - 1, True);
    specialize TArraySortWeighted<Integer, Int64>.QuickSort(FMatches, Weights, LocalCount, MatchCount - 1, True);
  end;

  FFilter := Upper;
end;

function TSimbaCompletionBox.GetDeclText(Decl: TDeclaration; IsHint: Boolean): String;

  function GetMethodText(Decl: TDeclaration_Method): String;
  begin
    if Decl.isProperty then
      Result := PropertyHeader(Decl as TDeclaration_Property, False)
    else
      Result := Decl.ParamString + Decl.ResultString;
  end;

  function GetVarText(Decl: TDeclaration_Var): String;
  begin
    if IsHint then
      Result := Decl.VarTypeString + Decl.VarDefaultString
    else
      Result := Decl.VarTypeString;
  end;

  function GetEnumElementText(Decl: TDeclaration_EnumElement): String;
  var
    ParentDecl: TDeclaration;
  begin
    Result := '';

    ParentDecl := Decl.ParentByClass[TDeclaration_TypeSet];
    if (ParentDecl = nil) then
      ParentDecl := Decl.Parent;

    if (ParentDecl <> nil) and (ParentDecl.Name <> '') then
      Result := ': ' + ParentDecl.Name;
  end;

  function GetTypeText(Decl: TDeclaration_Type): String;
  begin
    if (Decl is TDeclaration_TypeAlias) and (TDeclaration_TypeAlias(Decl).VarType.Text = Decl.Name) then // BaseType (Integer = Integer)
      Result := ''
    else
      Result := ' = ' + Decl.TextNoCommentsSingleLine
  end;

begin
  Result := '';

  if (Decl is TDeclaration_Method) then
    Result := GetMethodText(Decl as TDeclaration_Method)
  else
  if (Decl is TDeclaration_EnumElement) then
    Result := GetEnumElementText(Decl as TDeclaration_EnumElement)
  else
  if (Decl is TDeclaration_Var) then
    Result := GetVarText(Decl as TDeclaration_Var)
  else
  if (Decl is TDeclaration_Type) then
    Result := GetTypeText(Decl as TDeclaration_Type);
end;

function TSimbaCompletionBox.PaintColumn(Canvas: TCanvas; R: TRect; Decl: TDeclaration; Measure: Boolean): Integer;
type
  TColumnFormat = record
    Text: String;
    Color: TColor;
  end;
const
  COLUMN_VAR:     TColumnFormat = (Text: 'var';         Color: $3cb44b);
  COLUMN_FUNC:    TColumnFormat = (Text: 'function';    Color: $ffe119);
  COLUMN_PROC:    TColumnFormat = (Text: 'procedure';   Color: $e632f0);
  COLUMN_PROP:    TColumnFormat = (Text: 'property';    Color: $ff944d);
  COLUMN_TYPE:    TColumnFormat = (Text: 'type';        Color: $45efbf);
  COLUMN_ENUM:    TColumnFormat = (Text: 'enum';        Color: $3182f5);
  COLUMN_CONST:   TColumnFormat = (Text: 'const';       Color: $b1d8ff);
  COLUMN_KEYWORD: TColumnFormat = (Text: 'keyword';     Color: $BB7DC7);
  COLUMN_MARK:    TColumnFormat = (Text: 'marker';      Color: $40e0f0);
  COLUMN_UNKNOWN: TColumnFormat = (Text: '';            Color: $000000);
var
  Column: TColumnFormat;
begin
  if not Measure then
  begin
    case DeclarationKind(Decl) of
      'property':    Column := COLUMN_PROP;
      'function':    Column := COLUMN_FUNC;
      'procedure':   Column := COLUMN_PROC;
      'type':        Column := COLUMN_TYPE;
      'const':       Column := COLUMN_CONST;
      'var':         Column := COLUMN_VAR;
      'enumelement': Column := COLUMN_ENUM;
      'keyword':     Column := COLUMN_KEYWORD;
      'marker':      Column := COLUMN_MARK;
      else
        Column := COLUMN_UNKNOWN;
    end;

    Canvas.Font.Color := Column.Color;
    Canvas.TextRect(R, R.Left, R.Top, Column.Text);
  end;

  Result := Canvas.TextWidth('procedure ');
end;

// bold, the typed part underlined
function TSimbaCompletionBox.PaintName(Canvas: TCanvas; R: TRect; const AName: String; Measure: Boolean): Integer;

  procedure DrawText(const Str: String);
  begin
    if not Measure then
    begin
      Canvas.Font.Color := FTextColor;
      Canvas.TextRect(R, R.Left, R.Top, Str);
    end;

    R.Left := R.Left + Canvas.TextWidth(Str);
  end;

var
  Strings: TStringArray;
  Left, Y, MatchWidth: Integer;
begin
  Left := R.Left;
  Canvas.Font.Bold := True;

  if Measure or (FFilter = '') then
    DrawText(AName)
  else
  begin
    Strings := AName.Partition(FFilter, False);

    DrawText(Strings[0]);

    MatchWidth := Canvas.TextWidth(Strings[1]);
    Y := R.Top + (R.Height + Canvas.TextHeight('Tay')) div 2 - 4;
    Canvas.Pen.EndCap := pecFlat;
    Canvas.Pen.Color := FTextColor;
    Canvas.Line(R.Left + 1, Y, R.Left + MatchWidth - 1, Y);
    Canvas.Pen.Color := ColorBlendHalf(FForm.Color, FTextColor);
    Canvas.Line(R.Left + 1, Y + 1, R.Left + MatchWidth - 1, Y + 1);

    DrawText(Strings[1]);
    DrawText(Strings[2]);
  end;

  Canvas.Font.Bold := False;
  Result := R.Left - Left;
end;

// highlighted as the editor would
function TSimbaCompletionBox.PaintText(Canvas: TCanvas; R: TRect; const AText: String; Measure: Boolean): Integer;
var
  TokStart: PChar;
  TokLen, Left: Integer;
  Token: String;
begin
  Left := R.Left;

  Editor.Highlighter.ResetRange();
  Editor.Highlighter.SetLine(AText, 0);

  Canvas.Font.Style := [];
  while (not Editor.Highlighter.GetEol()) do
  begin
    Editor.Highlighter.GetTokenEx(TokStart, TokLen);
    if (TokLen > 0) then
    begin
      SetString(Token, TokStart, TokLen);
      if not Measure then
      begin
        if (Editor.Highlighter.GetTokenAttribute().Foreground = clNone) then
          Canvas.Font.Color := FTextColor
        else
          Canvas.Font.Color := Editor.Highlighter.GetTokenAttribute().Foreground;

        Canvas.TextRect(R, R.Left, R.Top, Token);
      end;
      R.Left := R.Left + Canvas.TextWidth(Token);
    end;

    Editor.Highlighter.Next();
  end;

  Result := R.Left - Left;
end;

function TSimbaCompletionBox.PaintRow(Canvas: TCanvas; Index: Integer; R: TRect; IsHint, Measure: Boolean): Integer;
var
  Decl: TDeclaration;
  Left: Integer;
begin
  Decl := FList[Index];
  if (Decl = nil) then
    Exit(0);

  Left := R.Left;
  R.Left := R.Left + PaintColumn(Canvas, R, Decl, Measure);
  R.Left := R.Left + PaintName(Canvas, R, Decl.Name, Measure);
  R.Left := R.Left + PaintText(Canvas, R, GetDeclText(Decl, IsHint), Measure);

  Result := R.Left - Left;
end;

// After a dot, the members of what is before it; else the locals and globals.
function TSimbaCompletionBox.GetDecls(out LocalDecls, GlobalDecls: TDeclarationArray; out Filter: String): Boolean;
var
  Expression: String;
  LastDot: Integer;
  Decl: TDeclaration;
begin
  LocalDecls := [];
  GlobalDecls := [];
  Filter := '';

  if Editor.ReadOnly or Editor.IsHighlighterAttribute(['Number', 'Comment', 'String']) then
    Exit(False);

  FCodeinsight.SetScript(Editor.Text, Editor.FileName, Editor.GetCaretPos(True));
  FCodeinsight.Run();

  // in bytes, as the line is
  Expression := Editor.GetExpression(Editor.LogicalCaretXY.X - 1, Editor.CaretY);
  if Expression.Contains('.') then
  begin
    LastDot := Expression.LastIndexOf('.');
    Filter := Copy(Expression, LastDot + 1);
    Expression := Copy(Expression, 1, LastDot - 1);

    Decl := FCodeinsight.ParseExpr(Expression);
    if (Decl is TDeclaration_Method) then
      Decl := FCodeinsight.ResolveVarType(TDeclaration_Method(Decl).ResultType);
    if (Decl is TDeclaration_Var) then
      Decl := FCodeinsight.ResolveVarType(TDeclaration_Var(Decl).VarType);
    if (Decl is TDeclaration_Type) then
      GlobalDecls := RemoveDuplicateProperties(FCodeinsight.GetTypeMembers(Decl as TDeclaration_Type, True));
  end else
  begin
    Filter := Expression;

    LocalDecls := FCodeinsight.GetLocals();
    GlobalDecls := FCodeinsight.GetGlobals();
    if SimbaSettings.CodeTools.CompletionAddKeywords.Value then
      GlobalDecls := GlobalDecls + CodetoolsKeywords;
  end;

  Result := (Length(LocalDecls) > 0) or (Length(GlobalDecls) > 0);
end;

procedure TSimbaCompletionBox.Open;
var
  P: TPoint;
begin
  FTextColor := Editor.Highlighter.IdentifierAttribute.Foreground;
  if (FTextColor = clNone) then
    FTextColor := SimbaComponentTheme.ColorFont;
  FForm.Font := Editor.Font;
  FForm.SelectedColor := Editor.SelectedColor.Background;
  FForm.Width := SimbaSettings.Editor.AutoCompleteWidth.Value;
  FForm.Rows := SimbaSettings.Editor.AutoCompleteLines.Value;
  FForm.Count := FList.Count;
  FForm.Index := 0;

  // the caret stays where typing goes while the box has focus
  Editor.Options := Editor.Options + [eoPersistentCaret];
  Editor.RegisterStatusChangedHandler(@DoEditorStatusChange, [scTopLine, scCaretX, scCaretY]);
  Editor.RegisterBeforeKeyDownHandler(@DoEditorKeyDown);
  Editor.RegisterBeforeUtf8KeyPressHandler(@DoKeyPress);

  P := Editor.ClientToScreen(Editor.RowColumnToPixels(Editor.LogicalToPhysicalPos(FStart)));
  FForm.Execute(P.X, P.Y, P.Y + Editor.LineHeight);
end;

procedure TSimbaCompletionBox.Refilter;
var
  Caret: TPoint;
  Filter: String;
begin
  Caret := Editor.LogicalCaretXY;
  if (Caret.Y <> FStart.Y) or (Caret.X < FStart.X) then
  begin
    Close();
    Exit;
  end;

  // short if the caret is past the line's end
  Filter := Copy(Editor.LineText, FStart.X, Caret.X - FStart.X);
  if (Length(Filter) <> Caret.X - FStart.X) or not IsIdentifier(Filter) then
  begin
    Close();
    Exit;
  end;
  if (Filter = FFilter) then
    Exit;

  FFilter := Filter;
  FList.Match(FFilter);
  if (FList.Count = 0) then
  begin
    Close();
    Exit;
  end;

  FForm.Count := FList.Count;
  FForm.Index := 0;
end;

// "TFoo.Con" picking Construct becomes "new TFoo"
procedure TSimbaCompletionBox.Accept(KeyChar: TUTF8Char);

  function IsObjectConstructor(Decl: TDeclaration): Boolean;
  var
    Decls: TDeclarationArray;
  begin
    if (Decl <> nil) and Decl.IsName('Construct') and (Decl is TDeclaration_MethodOfType) then
    begin
      Decls := FCodeinsight.Get(TDeclaration_MethodOfType(Decl).ObjectName);
      Result := (Length(Decls) > 0) and (FCodeinsight.ResolveVarType(Decls[0]) is TDeclaration_TypeObject);
    end else
      Result := False;
  end;

var
  Decl: TDeclaration;
  Line, Before, Value: String;
  StartX, EndX, Y: Integer;
begin
  Decl := FList[FForm.Index];

  Close();
  if (Decl = nil) or Editor.ReadOnly then
  begin
    if (KeyChar <> '') then
      Editor.CommandProcessor(ecChar, KeyChar, nil);
    Exit;
  end;

  Line := Editor.LineText;
  Y := FStart.Y;
  StartX := FStart.X;
  EndX := Editor.LogicalCaretXY.X;
  while (EndX <= Length(Line)) and IsIdentifierChar(@Line[EndX]) do
    Inc(EndX, UTF8CodepointSize(@Line[EndX]));

  if IsObjectConstructor(Decl) then
  begin
    while (StartX > 1) and (StartX - 1 <= Length(Line)) and (Line[StartX - 1] in IDENT_CHARS + ['.']) do
      Dec(StartX);

    Before := Copy(Line, 1, StartX - 1).TrimRight();
    if Before.EndsWith('new', False) and ((Length(Before) = 3) or not (Before[Length(Before) - 3] in IDENT_CHARS)) then
      Value := TDeclaration_MethodOfType(Decl).ObjectName
    else
      Value := 'new ' + TDeclaration_MethodOfType(Decl).ObjectName;
  end else
  if Decl.IsName(Copy(Line, StartX, EndX - StartX)) then
    Value := Copy(Line, StartX, EndX - StartX) // as typed
  else
    Value := Decl.Name;

  Editor.BeginUndoBlock();
  try
    Editor.TextBetweenPointsEx[TPoint.Create(StartX, Y), TPoint.Create(EndX, Y), scamEnd] := Value + KeyChar;
  finally
    Editor.EndUndoBlock();
  end;

  case KeyChar of
    '.':      Application.QueueAsyncCall(@ContinueCompletion, ecCompletionBox);
    ',', '(': Application.QueueAsyncCall(@ContinueCompletion, ecParamHint);
  end;
end;

procedure TSimbaCompletionBox.Close;
begin
  FForm.Hide();
  if Editor.CanFocus then
    Editor.SetFocus();
end;

procedure TSimbaCompletionBox.ContinueCompletion(Data: PtrInt);
begin
  Editor.CommandProcessor(TSynEditorCommand(Data), #0, nil);
end;

procedure TSimbaCompletionBox.DoPaintRow(Canvas: TCanvas; Index: Integer; R: TRect; InHint: Boolean);
begin
  PaintRow(Canvas, Index, R, InHint, False);
end;

function TSimbaCompletionBox.DoRowWidth(Canvas: TCanvas; Index: Integer): Integer;
begin
  Result := PaintRow(Canvas, Index, Default(TRect), True, True) + FForm.Scale96ToScreen(4);
end;

procedure TSimbaCompletionBox.DoFormPick(Sender: TObject);
begin
  Accept('');
end;

procedure TSimbaCompletionBox.DoFormCancel(Sender: TObject);
begin
  Close();
end;

// however it closed: by us, another window taking focus, or a tab change
procedure TSimbaCompletionBox.DoFormHide(Sender: TObject);
begin
  Editor.UnRegisterStatusChangedHandler(@DoEditorStatusChange);
  Editor.UnregisterBeforeKeyDownHandler(@DoEditorKeyDown);
  Editor.UnregisterBeforeUtf8KeyPressHandler(@DoKeyPress);
  Editor.Options := Editor.Options - [eoPersistentCaret];

  SimbaSettings.Editor.AutoCompleteWidth.Value := FForm.Width;
  SimbaSettings.Editor.AutoCompleteLines.Value := FForm.Rows;
end;

// Editing keys go to the editor, Refilter follows the caret. The caret stays in the word: Backspace
// and Left stop at its start, Right at its end.
procedure TSimbaCompletionBox.DoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);

  function AtIdentifierChar: Boolean;
  var
    Line: String;
    X: Integer;
  begin
    Line := Editor.LineText;
    X := Editor.LogicalCaretXY.X;
    Result := (X <= Length(Line)) and IsIdentifierChar(@Line[X]);
  end;

begin
  case Key of
    VK_TAB:
      Accept('');
    VK_BACK:
      if (Shift = []) and (FFilter <> '') then
        Editor.CommandProcessor(ecDeleteLastChar, '', nil);
    VK_DELETE:
      Editor.CommandProcessor(ecDeleteChar, '', nil);
    VK_LEFT:
      if (Shift = []) and (FFilter <> '') then
        Editor.CommandProcessor(ecLeft, '', nil);
    VK_RIGHT:
      if (Shift = []) and AtIdentifierChar() then
        Editor.CommandProcessor(ecRight, '', nil);
    else
      Exit;
  end;

  Key := 0;
end;

// Identifier characters are typed, other printable ones pick the selection and are typed after
// it. Control characters close the box, or go to the editor if it has focus.
procedure TSimbaCompletionBox.DoKeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
begin
  if (not FForm.Visible) or (UTF8Key = '') then
    Exit;

  if IsIdentifierChar(@UTF8Key[1]) then
  begin
    if (Sender = FForm) then
    begin
      Editor.CommandProcessor(ecChar, UTF8Key, nil);
      UTF8Key := '';
    end;
    Exit;
  end;

  if (Length(UTF8Key) = 1) and ((UTF8Key[1] < #32) or (UTF8Key[1] = #127)) then
  begin
    if (Sender = FForm) then
    begin
      Close();
      UTF8Key := '';
    end;
    Exit;
  end;

  Accept(UTF8Key);
  UTF8Key := '';
end;

// before the box took focus: as if it had
procedure TSimbaCompletionBox.DoEditorKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  FForm.HandleKey(Key, Shift);
  if (Key <> 0) then
    DoKeyDown(Sender, Key, Shift);
end;

procedure TSimbaCompletionBox.DoEditorStatusChange(Sender: TObject; Changes: TSynStatusChanges);
begin
  if (scTopLine in Changes) then
    Close()
  else
    Refilter();
end;

procedure TSimbaCompletionBox.DoEditorCommand(Sender: TObject; AfterProcessing: Boolean; var Handled: Boolean; var Command: TSynEditorCommand; var AChar: TUTF8Char; Data: Pointer; HandlerData: Pointer);
var
  LocalDecls, GlobalDecls: TDeclarationArray;
  Filter: String;
begin
  if not ((Command = ecCompletionBox) or ((Command = ecChar) and (AChar = '.') and SimbaSettings.CodeTools.CompletionOpenAutomatically.Value)) then
    Exit;
  if not CodetoolsSetup then
    Exit;

  Handled := True;
  FForm.Hide();
  if not GetDecls(LocalDecls, GlobalDecls, Filter) then
    Exit;

  FList.SetDecls(LocalDecls, GlobalDecls);
  FList.Match(Filter);
  if (FList.Count = 0) then
    Exit;

  FFilter := Filter;
  FStart := Editor.LogicalCaretXY;
  FStart.X := FStart.X - Length(Filter);
  Open();
end;

constructor TSimbaCompletionBox.Create(AEditor: TSimbaEditor);
begin
  inherited Create(AEditor);

  FForm := TSimbaCompletionBoxForm.Create();
  FForm.OnPaintRow := @DoPaintRow;
  FForm.OnRowWidth := @DoRowWidth;
  FForm.OnPick := @DoFormPick;
  FForm.OnCancel := @DoFormCancel;
  FForm.OnHide := @DoFormHide;
  FForm.OnKeyDown := @DoKeyDown;
  FForm.OnUTF8KeyPress := @DoKeyPress;

  FCodeinsight := TCodeinsight.Create();
  FList := TSimbaCompletionList.Create();

  Editor.RegisterCommandHandler(@DoEditorCommand, nil, [hcfPostExec]);
end;

destructor TSimbaCompletionBox.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  FForm.Hide(); // DoFormHide unhooks the editor
  Editor.UnregisterCommandHandler(@DoEditorCommand);

  FreeAndNil(FForm);
  FreeAndNil(FList);
  FreeAndNil(FCodeinsight);

  inherited Destroy();
end;

procedure TSimbaCompletionBox.HidePopups;
begin
  FForm.Hide();
end;

end.
