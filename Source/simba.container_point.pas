{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)
  --------------------------------------------------------------------------
  Point containers:

  "TPointBuffer" and "TPointArrayBuffer" are growable buffers; ToArray(False)
  hands out the internal array without copying.

  "TPointSet" and "TPointHashSet" is presence only (exists or doesnt).

  Algorithmically the differences are:
    - "TPointSet" uses scanline for extremely fast lookup
      however needs allocate an array the size of entire point bounds.
    - "TPointHashSet" uses a lightweight dictonary.
}
unit simba.container_point;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base;

type
  // A growable buffer of points. ToArray(False) hands out the internal array without copying.
  TPointBuffer = record
  private
    FLength: Integer;
    FCount: Integer;
    FArr: TPointArray;

    procedure Grow(const Len: Integer = 1);
    function GetItem(const Index: Integer): TPoint; inline;
  public
    property Size: Integer read FLength;
    property Count: Integer read FCount;
    property Item[Index: Integer]: TPoint read GetItem; default;

    procedure Clear;
    procedure Init(const InitialSize: Integer = 1024);
    procedure InitWith(const Values: TPointArray);

    procedure Add(const Value: TPoint); overload; inline;
    procedure Add(const X, Y: Integer); overload; inline;
    procedure Add(const Values: TPointArray); overload; inline;

    function First: TPoint; inline;
    function Last: TPoint; inline;
    function Pop: TPoint; inline;

    function ToArray(Copy: Boolean = True): TPointArray;

    class operator Initialize(var Self: TPointBuffer);
  end;

  // A growable buffer of point-arrays. ToArray(False) hands out the internal array without copying.
  TPointArrayBuffer = record
  private
    FLength: Integer;
    FCount: Integer;
    FArr: T2DPointArray;

    procedure Grow(const Len: Integer = 1);
    function GetItem(const Index: Integer): TPointArray; inline;
  public
    property Size: Integer read FLength;
    property Count: Integer read FCount;
    property Item[Index: Integer]: TPointArray read GetItem; default;

    procedure Clear;
    procedure Init(const InitialSize: Integer = 1024);
    procedure InitWith(const Values: T2DPointArray);

    procedure Add(const Value: TPointArray); overload; inline;
    procedure Add(const Values: T2DPointArray); overload; inline;

    function First: TPointArray; inline;
    function Last: TPointArray; inline;
    function Pop: TPointArray; inline;

    function ToArray(Copy: Boolean = True): T2DPointArray;

    class operator Initialize(var Self: TPointArrayBuffer);
  end;

  // Presence only: uses scanline
  TPointSet = record
  private
    FBits: array of UInt64; // 1 bit per pixel (bit-packed presence grid)
    FBounds: TBox;
    FWidth, FHeight: Integer;
    FCount: Integer;

    function IndexOf(const P: TPoint): Integer; inline;
  public
    class operator Initialize(var Self: TPointSet);

    procedure Init(const ABounds: TBox);

    // Adds P. False if it was already there
    function Add(const P: TPoint): Boolean;
    // True if P has been added.
    function Contains(const P: TPoint): Boolean; inline;
    // Every point added
    function ToArray: TPointArray;

    property Count: Integer read FCount;
  end;

  // Presence only: uses hashing
  TPointHashSet = record
  private
    FKeys: array of Int64;   // open-addressing; 0 = empty slot (8-byte slots vs the old {Key; Used} = 16)
    FHasZero: Boolean;       // the point (0,0) packs to key 0 = the empty sentinel, so it's tracked here instead
    FCount: Integer;

    function SlotOf(const Key: Int64): Integer; inline;   // Key must be non-zero
    procedure Grow;
  public
    class operator Initialize(var Self: TPointHashSet);

    procedure Init(ACapacity: Integer = 64);

    function Add(const P: TPoint): Boolean;
    function Contains(const P: TPoint): Boolean; inline;
    function ToArray: TPointArray;

    property Count: Integer read FCount;
  end;

  function ShouldHashSet(const ABounds: TBox; PointCount: Integer): Boolean;

implementation

uses
  simba.math;

const
  MAX_SPACE = 128 * 1024 * 1024; // scanline is 1 bit/location, so this cap is ~16 MB of bits
  SPACE_PER_POINT = 128; // bit-packed scanline beats hashing up to ~1 point per 128 locations

// Fibonacci hash of a point (aka Int64)
{$PUSH}
{$Q-}{$R-}
function HashPoint(const Key: Int64): Integer; inline;
begin
  Result := Integer((UInt64(Key) * UInt64($9E3779B97F4A7C15)) shr 32);
end;
{$POP}

function ShouldHashSet(const ABounds: TBox; PointCount: Integer): Boolean;
var
  W, H: Int64;
  Space: Double; // Int64 can overflow
begin
  W := (Int64(ABounds.X2) - ABounds.X1) + 1;
  H := (Int64(ABounds.Y2) - ABounds.Y1) + 1;
  Space := Double(W) * H;

  // hash when a scanline would be too big to allocate or too sparse to be worth it
  Result := (W < 1) or (H < 1) or (Space > MAX_SPACE) or
            (Int64(PointCount) * SPACE_PER_POINT < Space);
end;

procedure TPointBuffer.Grow(const Len: Integer);
begin
  FLength := FLength + Len;
  if (FLength < 32) then
    FLength := 32
  else
  if (FLength > 256000) then
    FLength := FLength * 4
  else
    FLength := FLength * 2;

  SetLength(FArr, FLength);
end;

function TPointBuffer.GetItem(const Index: Integer): TPoint;
begin
  Result := FArr[Index];
end;

procedure TPointBuffer.Clear;
begin
  FCount := 0;
end;

procedure TPointBuffer.Init(const InitialSize: Integer);
begin
  FLength := InitialSize;
  FCount := 0;

  if (FLength > 0) then
    SetLength(FArr, FLength);
end;

procedure TPointBuffer.InitWith(const Values: TPointArray);
begin
  FArr := Values;
  FLength := Length(FArr);
  FCount := FLength;
end;

procedure TPointBuffer.Add(const Value: TPoint);
begin
  if (FCount >= FLength) then
    Grow();

  FArr[FCount] := Value;
  Inc(FCount);
end;

procedure TPointBuffer.Add(const X, Y: Integer);
begin
  if (FCount >= FLength) then
    Grow();

  FArr[FCount].X := X;
  FArr[FCount].Y := Y;
  Inc(FCount);
end;

procedure TPointBuffer.Add(const Values: TPointArray);
var
  Len: Integer;
begin
  Len := Length(Values);
  if (Len > 0) then
  begin
    if (FCount + Len >= FLength) then
      Grow(Len);
    Move(Values[0], FArr[FCount], Len * SizeOf(TPoint));
    Inc(FCount, Len);
  end;
end;

function TPointBuffer.First: TPoint;
begin
  Result := FArr[0];
end;

function TPointBuffer.Last: TPoint;
begin
  Result := FArr[FCount - 1];
end;

function TPointBuffer.Pop: TPoint;
begin
  Result := FArr[FCount - 1];
  Dec(FCount);
end;

function TPointBuffer.ToArray(Copy: Boolean): TPointArray;
begin
  if Copy then
    Result := System.Copy(FArr, 0, FCount)
  else
  begin
    FLength := FCount;
    SetLength(FArr, FLength);

    Result := FArr;
  end;
end;

class operator TPointBuffer.Initialize(var Self: TPointBuffer);
begin
  Self := Default(TPointBuffer);
end;

procedure TPointArrayBuffer.Grow(const Len: Integer);
begin
  FLength := FLength + Len;
  if (FLength < 32) then
    FLength := 32
  else
  if (FLength > 256000) then
    FLength := FLength * 4
  else
    FLength := FLength * 2;

  SetLength(FArr, FLength);
end;

function TPointArrayBuffer.GetItem(const Index: Integer): TPointArray;
begin
  Result := FArr[Index];
end;

procedure TPointArrayBuffer.Clear;
begin
  FCount := 0;
end;

procedure TPointArrayBuffer.Init(const InitialSize: Integer);
begin
  FLength := InitialSize;
  FCount := 0;

  if (FLength > 0) then
    SetLength(FArr, FLength);
end;

procedure TPointArrayBuffer.InitWith(const Values: T2DPointArray);
begin
  FArr := Values;
  FLength := Length(FArr);
  FCount := FLength;
end;

procedure TPointArrayBuffer.Add(const Value: TPointArray);
begin
  if (FCount >= FLength) then
    Grow();

  FArr[FCount] := Value;
  Inc(FCount);
end;

procedure TPointArrayBuffer.Add(const Values: T2DPointArray);
var
  Len, I: Integer;
begin
  Len := Length(Values);
  if (Len > 0) then
  begin
    if (FCount + Len >= FLength) then
      Grow(Len);
    for I := 0 to Len - 1 do // element-wise: TPointArray is managed, Move would skip refcounts
      FArr[FCount + I] := Values[I];
    Inc(FCount, Len);
  end;
end;

function TPointArrayBuffer.First: TPointArray;
begin
  Result := FArr[0];
end;

function TPointArrayBuffer.Last: TPointArray;
begin
  Result := FArr[FCount - 1];
end;

function TPointArrayBuffer.Pop: TPointArray;
begin
  Result := FArr[FCount - 1];
  Dec(FCount);
end;

function TPointArrayBuffer.ToArray(Copy: Boolean): T2DPointArray;
begin
  if Copy then
    Result := System.Copy(FArr, 0, FCount)
  else
  begin
    FLength := FCount;
    SetLength(FArr, FLength);

    Result := FArr;
  end;
end;

class operator TPointArrayBuffer.Initialize(var Self: TPointArrayBuffer);
begin
  Self := Default(TPointArrayBuffer);
end;

class operator TPointSet.Initialize(var Self: TPointSet);
begin
  Self := Default(TPointSet);
end;

procedure TPointSet.Init(const ABounds: TBox);
var
  Space: Int64;
begin
  FBounds := ABounds;
  FWidth := (ABounds.X2 - ABounds.X1) + 1;
  FHeight := (ABounds.Y2 - ABounds.Y1) + 1;
  Space := Int64(FWidth * FHeight);

  FBits := nil;
  if (Space > 0) then
    SetLength(FBits, (Space + 63) shr 6);

  FCount := 0;
end;

// Location of P in the bounds, or -1 when outside
function TPointSet.IndexOf(const P: TPoint): Integer;
var
  X, Y: Integer;
begin
  X := P.X - FBounds.X1;
  Y := P.Y - FBounds.Y1;
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then
    Exit(-1);

  Result := (Y * FWidth) + X;
end;

function TPointSet.Add(const P: TPoint): Boolean;
var
  Index: Integer;
  Mask: UInt64;
begin
  Index := IndexOf(P);
  if (Index < 0) then Exit(False);

  Mask := UInt64(1) shl (Index and 63);
  Result := (FBits[Index shr 6] and Mask) = 0;
  if Result then
  begin
    FBits[Index shr 6] := FBits[Index shr 6] or Mask;
    Inc(FCount);
  end;
end;

function TPointSet.Contains(const P: TPoint): Boolean;
var
  Index: Integer;
begin
  Index := IndexOf(P);
  Result := (Index >= 0) and ((FBits[Index shr 6] and (UInt64(1) shl (Index and 63))) <> 0);
end;

function TPointSet.ToArray: TPointArray;
var
  W, Index, Taken: Integer;
  Bits: UInt64;
begin
  SetLength(Result, FCount);
  Taken := 0;

  for W := 0 to High(FBits) do   // skip 64 empty pixels at a time; BSF out the set ones
  begin
    Bits := FBits[W];
    while (Bits <> 0) do
    begin
      Index := (W shl 6) + BsfQWord(Bits);
      Bits := Bits and (Bits - 1);   // clear the lowest set bit
      Result[Taken].X := FBounds.X1 + (Index mod FWidth);
      Result[Taken].Y := FBounds.Y1 + (Index div FWidth);
      Inc(Taken);
    end;
  end;

  SetLength(Result, Taken);
end;

class operator TPointHashSet.Initialize(var Self: TPointHashSet);
begin
  Self := Default(TPointHashSet);
end;

procedure TPointHashSet.Init(ACapacity: Integer);
begin
  if (ACapacity < 4) then
    ACapacity := 4;

  FKeys := nil;
  SetLength(FKeys, NextPower2(ACapacity * 2));
  FHasZero := False;
  FCount := 0;
end;

function TPointHashSet.SlotOf(const Key: Int64): Integer;
var
  Mask: Integer;
begin
  Mask := High(FKeys);
  Result := HashPoint(Key) and Mask;
  while (FKeys[Result] <> 0) and (FKeys[Result] <> Key) do
    Result := (Result + 1) and Mask;
end;

procedure TPointHashSet.Grow;
var
  Old: array of Int64;
  I: Integer;
  HadZero: Boolean;
begin
  Old := FKeys;
  HadZero := FHasZero;
  Init(Length(Old)); // Init doubles (and resets FHasZero/FCount)

  for I := 0 to High(Old) do
    if (Old[I] <> 0) then
    begin
      FKeys[SlotOf(Old[I])] := Old[I];
      Inc(FCount);
    end;

  FHasZero := HadZero;
  if HadZero then Inc(FCount);
end;

function TPointHashSet.Add(const P: TPoint): Boolean;
var
  Key: Int64;
  Slot: Integer;
begin
  if (FKeys = nil) then
    Init();

  Key := Int64(P);
  if (Key = 0) then // (0,0) collides with the empty so track it in a flag
  begin
    Result := not FHasZero;
    if Result then
    begin
      FHasZero := True;
      Inc(FCount);
    end;
    Exit;
  end;

  Slot := SlotOf(Key);
  Result := (FKeys[Slot] = 0);
  if Result then
  begin
    FKeys[Slot] := Key;
    Inc(FCount);

    if (FCount * 2 > Length(FKeys)) then
      Grow();
  end;
end;

function TPointHashSet.Contains(const P: TPoint): Boolean;
var
  Key: Int64;
begin
  if (FKeys = nil) then
    Exit(False);

  Key := Int64(P);
  if (Key = 0) then
    Exit(FHasZero);

  Result := (FKeys[SlotOf(Key)] = Key);
end;

function TPointHashSet.ToArray: TPointArray;
var
  I, Taken: Integer;
begin
  SetLength(Result, FCount);
  Taken := 0;

  for I := 0 to High(FKeys) do
    if (FKeys[I] <> 0) then
    begin
      Result[Taken] := TPoint(FKeys[I]);
      Inc(Taken);
    end;

  if FHasZero then
  begin
    Result[Taken].X := 0;
    Result[Taken].Y := 0;
    Inc(Taken);
  end;

  SetLength(Result, Taken);
end;

end.
