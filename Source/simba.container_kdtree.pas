{==============================================================================]
  Copyright (c) 2024, Jarl `slacky` Holta
  Project: SlackTree
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)
[==============================================================================}
unit simba.container_kdtree;

{$DEFINE SIMBA_MAX_OPTIMIZATION}
{$i simba.inc}

interface

uses
  Classes, SysUtils, Math,
  simba.base;

type
  EKDTreeOption = (
    SkipEqual,     // leave out what is equal to the searched vector. Does nothing in RangeQuery
    IncludeHidden, // return hidden ones too
    HideFound      // hide what is returned
  );
  EKDTreeOptions = set of EKDTreeOption;

  TKDItem = record
    Tag: Integer;
    Vector: TSingleArray;
  end;

  TKDItems = array of TKDItem;
  T2DKDItems = array of TKDItems;

  PKDNode = ^TKDNode;
  TKDNode = record
    Split: TKDItem;
    L, R: Integer;
    Hidden: Boolean;
  end;

  TKDNodeArray = array of TKDNode;

  (*
    KDTree is a static tree for quick "spatial lookups" that also contains `Tag` per item added
    which means it can be used for simple classifcation for example.

    Each level splits by the next dimension. L or R is -1 if there is nothing on that side.
  *)
  PKDTree = ^TKDTree;
  TKDTree = record
  private
    FDimensions: Integer;
    FData: TKDNodeArray;

    // Moves the item that belongs in the middle there, with the lower ones before it and the higher ones after it.
    // No two items can be equal
    class function SelectMiddle(First, Last: PInt64): PInt64; static;

    function GetNode(Index: Integer): PKDNode;
    function GetCount: Integer;
    function GetItem(Index: Integer): TKDItem;
    function GetHidden(Index: Integer): Boolean;
    procedure SetHidden(Index: Integer; Value: Boolean);
  public
    class function Create(const AData: TKDItems): TKDTree; static;

    procedure Load(FileName: String);
    function Save(FileName: String): Boolean;
    function Copy: TKDTree;

    // Index in Items, or -1
    function IndexOf(const Value: TSingleArray): Integer;
    // False if it is not in the tree
    function Hide(const Value: TSingleArray): Boolean;

    // Tag: only return items with this Tag, or -1 for any

    // An empty Vector with a Tag of -1 if there is nothing
    function Nearest(Vector: TSingleArray): TKDItem; overload;
    function Nearest(Vector: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItem; overload;
    // The nearest is first
    function KNearest(Vector: TSingleArray; K: Integer): TKDItems; overload;
    function KNearest(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TKDItems; overload;
    // Same but indexes in Items
    function KNearestIndex(Vector: TSingleArray; K: Integer): TIntegerArray; overload;
    function KNearestIndex(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TIntegerArray; overload;
    // The most common Tag of the K nearest, or -1 if there are none. Every Tag must be 0 or higher.
    // Closer ones count more if Weighted.
    function KNearestClassify(Vector: TSingleArray; K: Integer; Weighted: Boolean = False): Integer;

    // Everything with all values within Low and High
    function RangeQuery(Low, High: TSingleArray): TKDItems; overload;
    function RangeQuery(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems; overload;
    // Same but indexes in Items
    function RangeQueryIndex(Low, High: TSingleArray): TIntegerArray; overload;
    function RangeQueryIndex(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TIntegerArray; overload;
    // Everything within the max ellipsoid but not within the min one, which can be 0
    function RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray): TKDItems; overload;
    function RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems; overload;

    // Groups of items with the same Tag that are within Radii of each other
    function Clusters(Radii: TSingleArray): T2DKDItems;

    property Dimensions: Integer read FDimensions;
    property Count: Integer read GetCount;
    property Data: TKDNodeArray read FData;
    property Items[Index: Integer]: TKDItem read GetItem;
    property Hidden[Index: Integer]: Boolean read GetHidden write SetHidden;
  end;

implementation

uses
  simba.container_heaparray, simba.fs;

// Quickselect: pick a pivot, move the lower items to the front, then repeat on only the side the middle is in.
// Faster than sorting, as the order within each side doesn't matter.
//
//   [9, 2, 7, 1, 5]  pivot 7: [2, 1, 5 | 9, 7]  the middle is on the left
//   [2, 1, 5]        pivot 5: [2, 1 | 5]        5 is the middle, done
class function TKDTree.SelectMiddle(First, Last: PInt64): PInt64;
const
  GOLDEN_RATIO = 1327217885; // 0.618.. of 2^31

  function Median(A, B, C: Int64): Int64;
  begin
    Result := Max(Min(A, B), Min(Max(A, B), C));
  end;

  // Moves the ones below Pivot to the front, returns the first one that is not.
  // Always swaps, because an "if" per item is guessed wrong half of the time
  function Partition(First, Last: PInt64; Pivot: Int64): PInt64;
  var
    Tmp: Int64;
    Step: SizeInt;
  begin
    Result := First;
    while (First <= Last) do
    begin
      Tmp := First^;
      Step := Ord(Tmp < Pivot); // before the swap: twice as fast
      First^ := Result^;
      Result^ := Tmp;
      Inc(Result, Step);
      Inc(First);
    end;
  end;

var
  P: PInt64;
  Pivot, Size, Step: Int64;
begin
  Result := First + (Last - First) shr 1;

  while (First < Last) do
  begin
    // three items a third apart, the golden ratio picks the start so that regular data doesn't line up with them
    Size := Last - First;
    Step := Size div 3;
    P := First + (((Size * GOLDEN_RATIO) and $7FFFFFFF) * Step) shr 31;
    Pivot := Median(P[0], P[Step], P[Step * 2]);

    P := Partition(First, Last, Pivot);
    if (Result < P) then
      Last := P - 1
    else
    if (P > First) then
      First := P
    else
    begin
      // Pivot is the lowest, move it to the front
      First := Partition(First, Last, Pivot + 1);
      if (Result < First) then
        Break;
    end;
  end;
end;

// Can Node be returned?
function Matches(const Node: TKDNode; Options: EKDTreeOptions; Tag: Integer): Boolean; inline;
begin
  Result := ((not Node.Hidden) or (IncludeHidden in Options)) and
            ((Tag = -1) or (Node.Split.Tag = Tag));
end;

// Stops early once past Limit
function SqDistance(const A, B: TSingleArray; Limit: Single = MaxSingle): Single; inline;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(A) do
  begin
    Result += Sqr(A[I] - B[I]);
    if (Result > Limit) then
      Exit;
  end;
end;

function RadiiWeights(const Radii: TSingleArray): TDoubleArray;
var
  I: Integer;
begin
  SetLength(Result, Length(Radii));
  for I := 0 to High(Radii) do
    if (Radii[I] = 0) then
      Result[I] := 1e100 // only an equal value fits
    else
      Result[I] := 1 / Sqr(Double(Radii[I]));
end;

const
  // not exactly 1, so rounding doesn't lose what is right on the edge
  MAX_EDGE: Double = 1.000001;
  MIN_EDGE: Double = 0.999999;

function WithinRadii(const A, B: TSingleArray; const Weights: TDoubleArray; Edge: Double): Boolean;
var
  I: Integer;
  Dist: Double;
begin
  Dist := 0;
  for I := 0 to High(A) do
  begin
    Dist += Sqr(A[I] - B[I]) * Weights[I];
    if (Dist > Edge) then
      Exit(False);
  end;

  Result := True;
end;

// The Tag with the highest total weight, the lowest of them if equal
function HeaviestTag(const Items: TKDItems; const Weights: TSingleArray): Integer;
var
  Totals: TSingleArray;
  I: Integer;
begin
  Totals := [];
  for I := 0 to High(Items) do
  begin
    if (Items[I].Tag > High(Totals)) then
      SetLength(Totals, Items[I].Tag + 1);
    Totals[Items[I].Tag] += Weights[I];
  end;

  Result := -1;
  for I := 0 to High(Totals) do
    if (Totals[I] > 0) and ((Result = -1) or (Totals[I] > Totals[Result])) then
      Result := I;
end;

function TKDTree.GetNode(Index: Integer): PKDNode;
begin
  if (Index < 0) or (Index > High(FData)) then
    SimbaException('TKDTree: Index %d is out of range', [Index]);

  Result := @FData[Index];
end;

function TKDTree.GetCount: Integer;
begin
  Result := Length(FData);
end;

function TKDTree.GetItem(Index: Integer): TKDItem;
begin
  Result := GetNode(Index)^.Split;
end;

function TKDTree.GetHidden(Index: Integer): Boolean;
begin
  Result := GetNode(Index)^.Hidden;
end;

procedure TKDTree.SetHidden(Index: Integer; Value: Boolean);
begin
  GetNode(Index)^.Hidden := Value;
end;

class function TKDTree.Create(const AData: TKDItems): TKDTree;
var
  Nodes: PKDNode;
  Dims: Integer;

  // An item is its index in AData, with its value on the axis above it as an integer that sorts the same way
  procedure SetValues(First, Last: PInt64; Axis: Integer);
  var
    Value: Int32;
  begin
    while (First <= Last) do
    begin
      Value := PInt32(@AData[PInt32(First)^].Vector[Axis])^;
      PInt32(First)[1] := Value xor (SarLongint(Value, 31) and $7FFFFFFF);
      Inc(First);
    end;
  end;

  procedure Build(Node: Integer; First, Last: PInt64; Depth: Integer);
  var
    Middle: PInt64;
  begin
    SetValues(First, Last, Depth mod Dims);
    Middle := SelectMiddle(First, Last);

    Nodes[Node].Split := AData[PInt32(Middle)^];
    Nodes[Node].L := -1;
    Nodes[Node].R := -1;

    if (Middle > First) then
    begin
      Nodes[Node].L := Node + 1;
      Build(Nodes[Node].L, First, Middle - 1, Depth + 1);
    end;

    if (Middle < Last) then
    begin
      Nodes[Node].R := Node + 1 + (Middle - First);
      Build(Nodes[Node].R, Middle + 1, Last, Depth + 1);
    end;
  end;

var
  Values: TInt64Array;
  I: Integer;
begin
  Result := Default(TKDTree);
  if (Length(AData) = 0) then
    Exit;

  Dims := Length(AData[0].Vector);
  Result.FDimensions := Dims;
  SetLength(Result.FData, Length(AData));

  SetLength(Values, Length(AData));
  for I := 0 to High(Values) do
  begin
    if (Length(AData[I].Vector) <> Dims) then
      SimbaException('TKDTree.Create: All vectors must have the same dimensions');
    Values[I] := I;
  end;

  Nodes := @Result.FData[0];
  Build(0, @Values[0], @Values[High(Values)], 0);
end;

procedure TKDTree.Load(FileName: String);
var
  Bytes: TByteArray;
  Offset: Integer;

  procedure Read(out Value; Count: Integer);
  begin
    Move(Bytes[Offset], Value, Count);
    Inc(Offset, Count);
  end;

var
  Nodes: TKDNodeArray;
  I, Dims, Size: Integer;
begin
  Bytes := TSimbaFile.FileReadBytes(FileName);
  Offset := 0;
  Dims := 0;
  Size := 0;
  if (Length(Bytes) >= 8) then
  begin
    Read(Dims, SizeOf(Int32));
    Read(Size, SizeOf(Int32));
  end;
  if (Offset = 0) or (Dims < 0) or (Size < 0) or
     ((Dims = 0) and (Size > 0)) or
     (Length(Bytes) < 8 + Size * (13 + 4 * Double(Dims))) then
    SimbaException('TKDTree.Load: "%s" does not exist or is not a KDTree file', [FileName]);

  SetLength(Nodes, Size);
  for I := 0 to High(Nodes) do
    with Nodes[I] do
    begin
      Read(Hidden, SizeOf(Boolean));
      Read(L, SizeOf(Int32));
      Read(R, SizeOf(Int32));
      Read(Split.Tag, SizeOf(Int32));
      SetLength(Split.Vector, Dims);
      Read(Split.Vector[0], Dims * SizeOf(Single));

      // what is below a node is always after it
      if ((L <> -1) and (not InRange(L, I + 1, Size - 1))) or
         ((R <> -1) and (not InRange(R, I + 1, Size - 1))) then
        SimbaException('TKDTree.Load: "%s" is damaged', [FileName]);
    end;

  FDimensions := Dims;
  FData := Nodes;
end;

function TKDTree.Save(FileName: String): Boolean;
var
  Bytes: TByteArray;
  Offset: Integer;

  procedure Write(const Value; Count: Integer);
  begin
    Move(Value, Bytes[Offset], Count);
    Inc(Offset, Count);
  end;

var
  I, Size: Integer;
begin
  Size := Length(FData);
  SetLength(Bytes, 8 + Size * (13 + 4 * FDimensions));
  Offset := 0;

  Write(FDimensions, SizeOf(Int32));
  Write(Size, SizeOf(Int32));
  for I := 0 to High(FData) do
    with FData[I] do
    begin
      Write(Hidden, SizeOf(Boolean));
      Write(L, SizeOf(Int32));
      Write(R, SizeOf(Int32));
      Write(Split.Tag, SizeOf(Int32));
      if (Dimensions > 0) then
        Write(Split.Vector[0], Dimensions * SizeOf(Single));
    end;

  Result := TSimbaFile.FileWriteBytes(FileName, Bytes);
end;

function TKDTree.Copy: TKDTree;
begin
  Result.FData := System.Copy(FData);
  Result.FDimensions := FDimensions;
end;

function TKDTree.IndexOf(const Value: TSingleArray): Integer;
const
  EPSILON = 0.000001;

  function IsValue(const Vector: TSingleArray): Boolean;
  var
    I: Integer;
  begin
    for I := 0 to Dimensions - 1 do
      if (Abs(Vector[I] - Value[I]) > EPSILON) then
        Exit(False);

    Result := True;
  end;

  function Search(Node, Depth: Integer): Integer;
  var
    Delta: Single;
  begin
    if (Node = -1) or IsValue(FData[Node].Split.Vector) then
      Exit(Node);

    Result := -1;
    Delta := FData[Node].Split.Vector[Depth mod Dimensions] - Value[Depth mod Dimensions];
    if (Delta >= -EPSILON) then
      Result := Search(FData[Node].L, Depth + 1);
    if (Delta <= EPSILON) and (Result = -1) then
      Result := Search(FData[Node].R, Depth + 1);
  end;

begin
  Result := -1;
  if (Length(FData) = 0) then
    Exit;
  if (Length(Value) <> Dimensions) then
    SimbaException('TKDTree.IndexOf: Input dimensions does not match the tree');

  Result := Search(0, 0);
end;

function TKDTree.Hide(const Value: TSingleArray): Boolean;
var
  Index: Integer;
begin
  Index := IndexOf(Value);
  Result := (Index <> -1);
  if Result then
    FData[Index].Hidden := True;
end;

function TKDTree.Nearest(Vector: TSingleArray): TKDItem;
begin
  Result := Nearest(Vector, [], -1);
end;

function TKDTree.Nearest(Vector: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItem;
var
  Found: TKDItems;
begin
  Found := KNearest(Vector, 1, Options, Tag);
  if (Length(Found) > 0) then
    Exit(Found[0]);

  Result.Tag := -1;
  Result.Vector := [];
end;

function TKDTree.KNearest(Vector: TSingleArray; K: Integer): TKDItems;
begin
  Result := KNearest(Vector, K, [], -1);
end;

function TKDTree.KNearest(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TKDItems;
var
  Indexes: TIntegerArray;
  I: Integer;
begin
  Indexes := KNearestIndex(Vector, K, Options, Tag);

  SetLength(Result, Length(Indexes));
  for I := 0 to High(Indexes) do
    Result[I] := FData[Indexes[I]].Split;
end;

function TKDTree.KNearestIndex(Vector: TSingleArray; K: Integer): TIntegerArray;
begin
  Result := KNearestIndex(Vector, K, [], -1);
end;

function TKDTree.KNearestIndex(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TIntegerArray;
var
  Heap: TSimbaHeapArrayF; // the nearest so far, with the furthest of them first
  Found: Integer;
  Limit: Single; // distance of the furthest one once there are K

  function IsWanted(Dist: Single): Boolean; inline;
  begin
    Result := (Dist < Limit) or (Found < K);
  end;

  procedure Search(Index, Depth: Integer);
  var
    Node: PKDNode;
    Dist, Delta: Single;
  begin
    if (Index = -1) then
      Exit;
    Node := @FData[Index];

    if Matches(Node^, Options, Tag) then
    begin
      Dist := SqDistance(Node^.Split.Vector, Vector, Limit);
      if IsWanted(Dist) and ((Dist > 0) or (not (SkipEqual in Options))) then
      begin
        if (Found = K) then
          Heap.Pop(False)
        else
          Inc(Found);
        Heap.Push(Dist, Index, False);
        if (Found = K) then
          Limit := Heap.Peek.Value;
      end;
    end;

    // the side which Vector is on first, then the other one if it can have something closer
    Delta := Node^.Split.Vector[Depth mod Dimensions] - Vector[Depth mod Dimensions];
    if (Delta > 0) then
    begin
      Search(Node^.L, Depth + 1);
      if IsWanted(Sqr(Delta)) then
        Search(Node^.R, Depth + 1);
    end else
    begin
      Search(Node^.R, Depth + 1);
      if IsWanted(Sqr(Delta)) then
        Search(Node^.L, Depth + 1);
    end;
  end;

var
  I: Integer;
begin
  Result := [];
  if (Length(FData) = 0) or (K < 1) then
    Exit;
  if (Length(Vector) <> Dimensions) then
    SimbaException('TKDTree.KNearest: Input dimensions does not match the tree');

  Found := 0;
  Limit := Infinity;
  Search(0, 0);

  SetLength(Result, Found);
  for I := High(Result) downto 0 do
  begin
    Result[I] := Heap.Peek.Index;
    Heap.Pop(False);

    if (HideFound in Options) then
      FData[Result[I]].Hidden := True;
  end;
end;

function TKDTree.KNearestClassify(Vector: TSingleArray; K: Integer; Weighted: Boolean): Integer;
var
  Found: TKDItems;
  Weights: TSingleArray;
  Dist: Single;
  I: Integer;
begin
  Found := KNearest(Vector, K);
  SetLength(Weights, Length(Found));
  for I := 0 to High(Found) do
  begin
    Weights[I] := 1;
    if Weighted then
    begin
      Dist := Sqrt(SqDistance(Vector, Found[I].Vector));
      if (Dist = 0) then
        Weights[I] := Infinity
      else
        Weights[I] := 1 / Dist;
    end;
  end;

  Result := HeaviestTag(Found, Weights);
end;

function TKDTree.RangeQuery(Low, High: TSingleArray): TKDItems;
begin
  Result := RangeQuery(Low, High, [], -1);
end;

function TKDTree.RangeQuery(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems;
var
  Indexes: TIntegerArray;
  I: Integer;
begin
  Indexes := RangeQueryIndex(Low, High, Options, Tag);

  SetLength(Result, Length(Indexes));
  for I := 0 to System.High(Indexes) do
    Result[I] := FData[Indexes[I]].Split;
end;

function TKDTree.RangeQueryIndex(Low, High: TSingleArray): TIntegerArray;
begin
  Result := RangeQueryIndex(Low, High, [], -1);
end;

function TKDTree.RangeQueryIndex(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TIntegerArray;
var
  Found: Integer;

  function InRange(const Vector: TSingleArray): Boolean;
  var
    I: Integer;
  begin
    for I := 0 to Dimensions - 1 do
      if (Vector[I] < Low[I]) or (Vector[I] > High[I]) then
        Exit(False);

    Result := True;
  end;

  procedure Search(Index, Depth: Integer);
  var
    Node: PKDNode;
    Axis: Integer;
  begin
    if (Index = -1) then
      Exit;
    Node := @FData[Index];

    if InRange(Node^.Split.Vector) and Matches(Node^, Options, Tag) then
    begin
      if (Found = Length(Result)) then
        SetLength(Result, Found * 2);
      Result[Found] := Index;
      Inc(Found);

      if (HideFound in Options) then
        Node^.Hidden := True;
    end;

    Axis := Depth mod Dimensions;
    if (Low[Axis] <= Node^.Split.Vector[Axis]) then
      Search(Node^.L, Depth + 1);
    if (High[Axis] >= Node^.Split.Vector[Axis]) then
      Search(Node^.R, Depth + 1);
  end;

begin
  Result := [];
  if (Length(FData) = 0) then
    Exit;
  if (Length(Low) <> Dimensions) or (Length(High) <> Dimensions) then
    SimbaException('TKDTree.RangeQuery: Input dimensions does not match the tree');

  SetLength(Result, 64);
  Found := 0;
  Search(0, 0);
  SetLength(Result, Found);
end;

function TKDTree.RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray): TKDItems;
begin
  Result := RangeQueryEx(Center, MinRadii, MaxRadii, [], -1);
end;

function TKDTree.RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems;
var
  Found: Integer;
  MinWeights, MaxWeights: TDoubleArray;
  HasMin: Boolean;

  function InRing(const Vector: TSingleArray): Boolean;
  begin
    Result := WithinRadii(Vector, Center, MaxWeights, MAX_EDGE) and
              ((not HasMin) or (not WithinRadii(Vector, Center, MinWeights, MIN_EDGE)));
  end;

  procedure Search(Index, Depth: Integer);
  var
    Node: PKDNode;
    Axis: Integer;
  begin
    if (Index = -1) then
      Exit;
    Node := @FData[Index];

    if InRing(Node^.Split.Vector) and Matches(Node^, Options, Tag) and
       ((not (SkipEqual in Options)) or (SqDistance(Node^.Split.Vector, Center) > 0)) then
    begin
      if (Found = Length(Result)) then
        SetLength(Result, Found * 2);
      Result[Found] := Node^.Split;
      Inc(Found);

      if (HideFound in Options) then
        Node^.Hidden := True;
    end;

    Axis := Depth mod Dimensions;
    if (Center[Axis] - MaxRadii[Axis] * MAX_EDGE <= Node^.Split.Vector[Axis]) then
      Search(Node^.L, Depth + 1);
    if (Center[Axis] + MaxRadii[Axis] * MAX_EDGE >= Node^.Split.Vector[Axis]) then
      Search(Node^.R, Depth + 1);
  end;

var
  I: Integer;
begin
  Result := [];
  if (Length(FData) = 0) then
    Exit;
  if (Length(Center) <> Dimensions) or (Length(MinRadii) <> Dimensions) or (Length(MaxRadii) <> Dimensions) then
    SimbaException('TKDTree.RangeQueryEx: Input dimensions does not match the tree');

  MinWeights := RadiiWeights(MinRadii);
  MaxWeights := RadiiWeights(MaxRadii);

  // nothing is inside an ellipsoid that is flat
  HasMin := True;
  for I := 0 to High(MinRadii) do
    if (MinRadii[I] = 0) then
      HasMin := False;

  SetLength(Result, 64);
  Found := 0;
  Search(0, 0);
  SetLength(Result, Found);
end;

(*
  Best case:                  O(n)
  Average Time Complexity:    O(n log n)

  Best case of O(n) can happen when we prune all branches in the first pass,
  this requires a radii that covers all points from anywhere or luck point selection.
*)
function TKDTree.Clusters(Radii: TSingleArray): T2DKDItems;
type
  EState = (OPEN, TAKEN, FINISHED); // finished: this item and everything below it is taken
var
  States: array of EState;
  Weights: TDoubleArray;
  Group: TKDItems;
  Queue: TIntegerArray;
  Grouped, Queued: Integer;

  // Adds the open items around Middle to the group
  procedure Search(const Middle: TKDItem; Index, Depth: Integer);
  var
    Node: PKDNode;
    Axis: Integer;
    GoLeft, GoRight: Boolean;
  begin
    if (Index = -1) or (States[Index] = FINISHED) then
      Exit;
    Node := @FData[Index];

    Axis := Depth mod Dimensions;
    GoLeft := Middle.Vector[Axis] - Radii[Axis] * MAX_EDGE <= Node^.Split.Vector[Axis];
    GoRight := Middle.Vector[Axis] + Radii[Axis] * MAX_EDGE >= Node^.Split.Vector[Axis];

    if GoLeft and GoRight and (States[Index] = OPEN) and
       (Node^.Split.Tag = Middle.Tag) and WithinRadii(Node^.Split.Vector, Middle.Vector, Weights, MAX_EDGE) then
    begin
      if (Grouped = Length(Group)) then
        SetLength(Group, Grouped * 2);
      Group[Grouped] := Node^.Split;
      Inc(Grouped);
      Queue[Queued] := Index;
      Inc(Queued);

      States[Index] := TAKEN;
    end;

    if GoLeft then
      Search(Middle, Node^.L, Depth + 1);
    if GoRight then
      Search(Middle, Node^.R, Depth + 1);

    if (States[Index] = TAKEN) and
       ((Node^.L = -1) or (States[Node^.L] = FINISHED)) and
       ((Node^.R = -1) or (States[Node^.R] = FINISHED)) then
      States[Index] := FINISHED;
  end;

var
  I: Integer;
begin
  Result := [];
  if (Length(FData) = 0) then
    Exit;
  if (Length(Radii) <> Dimensions) then
    SimbaException('TKDTree.Clusters: Input dimensions does not match the tree');

  Weights := RadiiWeights(Radii);

  SetLength(States, Length(FData));
  for I := 0 to High(FData) do
    if FData[I].Hidden then
      States[I] := TAKEN;

  SetLength(Queue, Length(FData));
  SetLength(Group, 64);
  for I := 0 to High(FData) do
    if (States[I] = OPEN) then
    begin
      States[I] := TAKEN;
      Group[0] := FData[I].Split;
      Grouped := 1;
      Queue[0] := I;
      Queued := 1;
      while (Queued > 0) do
      begin
        Dec(Queued);
        Search(FData[Queue[Queued]].Split, 0, 0);
      end;

      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := System.Copy(Group, 0, Grouped);
    end;
end;

end.
