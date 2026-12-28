{==============================================================================]
  Copyright (c) 2021, Jarl `slacky` Holta
  Project: SlackTree
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)
[==============================================================================}
unit simba.container_kdpointtree;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.vartype_box;

type
  PKDPointNode = ^TKDPointNode;
  TKDPointNode = record
    Split: TPoint;
    L, R: Integer;
    Hidden: Boolean;

    function IsLeaf: Boolean; inline;
    // How many points are here: this node and the ones after it if a leaf, else only this one
    function Count: Integer; inline;
  end;

  TKDPointNodeArray = array of TKDPointNode;

  (*
    SlackTree is a static tree for quick "spatial lookups".
    Allows quick nearest neighbour lookup, and range-query.

    Like TKDTree, but only for TPoint and faster.

    A node with L = -1 is a leaf: it and the nodes after it are the points, -R of them in total.
    The others split by X and Y in turns, and always have both L and R.
  *)
  TKDPointTree = record
  private
    FData: TKDPointNodeArray;

    // Moves the point that belongs in the middle there, with the lower ones before it and the higher ones after it.
    // Equal ones can be on either side
    class function SelectMiddle(First, Last: PPoint; Axis: Integer): PPoint; static;

    function GetNode(Index: Integer): PKDPointNode;
    function GetCount: Integer;
    function GetItem(Index: Integer): TPoint;
    function GetHidden(Index: Integer): Boolean;
    procedure SetHidden(Index: Integer; Value: Boolean);
  public
    class function Create(TPA: TPointArray): TKDPointTree; static;

    function Copy: TKDPointTree;

    // Index in Items, or -1
    function IndexOf(P: TPoint): Integer;
    // False if it is not in the tree
    function Hide(P: TPoint): Boolean;

    // [-1, -1] if there is nothing
    function Nearest(P: TPoint): TPoint;
    // The nearest is first
    function KNearest(P: TPoint; K: Integer): TPointArray;
    // Same but indexes in Items
    function KNearestIndex(P: TPoint; K: Integer): TIntegerArray;

    // Everything in the box
    function RangeQuery(B: TBox): TPointArray;
    // Same but indexes in Items
    function RangeQueryIndex(B: TBox): TIntegerArray;
    // Everything within the max ellipse but not within the min one, which can be 0
    function RangeQueryEx(Center: TPoint; XMin, YMin, XMax, YMax: Double): TPointArray;
    // Same but indexes in Items
    function RangeQueryExIndex(Center: TPoint; XMin, YMin, XMax, YMax: Double): TIntegerArray;

    property Count: Integer read GetCount;
    property Data: TKDPointNodeArray read FData;
    property Items[Index: Integer]: TPoint read GetItem;
    property Hidden[Index: Integer]: Boolean read GetHidden write SetHidden;
  end;

implementation

uses
  Math;

const
  LEAF_SIZE = 16; // this many points or less are not split any further

// Quickselect: pick a pivot, move the lower points to the front, then repeat on only the side the middle is in.
// Faster than sorting, as the order within each side doesn't matter.
//
//   [9, 2, 7, 1, 5]  pivot 7: [2, 1, 5 | 9, 7]  the middle is on the left
//   [2, 1, 5]        pivot 5: [2, 1 | 5]        5 is the middle, done
class function TKDPointTree.SelectMiddle(First, Last: PPoint; Axis: Integer): PPoint;
const
  GOLDEN_RATIO = 1327217885; // 0.618.. of 2^31

  function Median(A, B, C: Integer): Integer;
  begin
    Result := Max(Min(A, B), Min(Max(A, B), C));
  end;

  // Moves the ones below Pivot to the front, returns the first one that is not.
  // Always swaps, because an "if" per point is guessed wrong half of the time
  function Partition(First, Last: PPoint; Pivot: Int64; Axis: Integer): PPoint;
  var
    Tmp: TPoint;
    Step: SizeInt;
  begin
    Result := First;
    while (First <= Last) do
    begin
      Tmp := First^;
      if (Axis = 0) then // before the swap: twice as fast
        Step := Ord(Tmp.X < Pivot)
      else
        Step := Ord(Tmp.Y < Pivot);
      First^ := Result^;
      Result^ := Tmp;
      Inc(Result, Step);
      Inc(First);
    end;
  end;

var
  P: PPoint;
  Pivot, Size, Step: Int64;
begin
  Result := First + (Last - First) shr 1;

  while (First < Last) do
  begin
    // three points a third apart, the golden ratio picks the start so that regular shapes don't line up with them
    Size := Last - First;
    Step := Size div 3;
    P := First + (((Size * GOLDEN_RATIO) and $7FFFFFFF) * Step) shr 31;
    if (Axis = 0) then
      Pivot := Median(P[0].X, P[Step].X, P[Step * 2].X)
    else
      Pivot := Median(P[0].Y, P[Step].Y, P[Step * 2].Y);

    P := Partition(First, Last, Pivot, Axis);
    if (Result < P) then
      Last := P - 1
    else
    if (P > First) then
      First := P
    else
    begin
      // Pivot is the lowest, skip all of its duplicates
      First := Partition(First, Last, Pivot + 1, Axis);
      if (Result < First) then
        Break;
    end;
  end;
end;

function TKDPointNode.IsLeaf: Boolean;
begin
  Result := (L = -1);
end;

function TKDPointNode.Count: Integer;
begin
  if IsLeaf then
    Result := -R
  else
    Result := 1;
end;

function TKDPointTree.GetNode(Index: Integer): PKDPointNode;
begin
  if (Index < 0) or (Index > High(FData)) then
    SimbaException('TKDPointTree: Index %d is out of range', [Index]);

  Result := @FData[Index];
end;

function TKDPointTree.GetCount: Integer;
begin
  Result := Length(FData);
end;

function TKDPointTree.GetItem(Index: Integer): TPoint;
begin
  Result := GetNode(Index)^.Split;
end;

function TKDPointTree.GetHidden(Index: Integer): Boolean;
begin
  Result := GetNode(Index)^.Hidden;
end;

procedure TKDPointTree.SetHidden(Index: Integer; Value: Boolean);
begin
  GetNode(Index)^.Hidden := Value;
end;

class function TKDPointTree.Create(TPA: TPointArray): TKDPointTree;
var
  Nodes: PKDPointNode;

  procedure Build(Node: Integer; First, Last: PPoint; Axis: Integer);
  var
    Middle: PPoint;
    I, Count: Integer;
  begin
    Count := Last - First + 1;
    if (Count <= LEAF_SIZE) then
    begin
      for I := 0 to Count - 1 do
      begin
        Nodes[Node + I].Split := First[I];
        Nodes[Node + I].L := -1;
        Nodes[Node + I].R := -1;
      end;
      Nodes[Node].R := -Count;
      Exit;
    end;

    Middle := SelectMiddle(First, Last, Axis);

    Nodes[Node].Split := Middle^;
    Nodes[Node].L := Node + 1;
    Nodes[Node].R := Node + 1 + (Middle - First);

    Build(Nodes[Node].L, First, Middle - 1, Axis xor 1);
    Build(Nodes[Node].R, Middle + 1, Last, Axis xor 1);
  end;

begin
  Result := Default(TKDPointTree);

  if (Length(TPA) > 0) then
  begin
    TPA := System.Copy(TPA);

    SetLength(Result.FData, Length(TPA));
    Nodes := @Result.FData[0];
    Build(0, @TPA[0], @TPA[High(TPA)], 0);
  end;
end;

function TKDPointTree.Copy: TKDPointTree;
begin
  Result.FData := System.Copy(FData);
end;

function TKDPointTree.IndexOf(P: TPoint): Integer;

  function Find(Node, Axis: Integer): Integer;
  var
    I: Integer;
    Delta: Int64;
  begin
    for I := Node to Node + FData[Node].Count - 1 do
      if (FData[I].Split = P) then
        Exit(I);

    Result := -1;
    if FData[Node].IsLeaf then
      Exit;

    if (Axis = 0) then
      Delta := Int64(P.X) - FData[Node].Split.X
    else
      Delta := Int64(P.Y) - FData[Node].Split.Y;

    // if equal it can be on either side
    if (Delta <= 0) then
      Result := Find(FData[Node].L, Axis xor 1);
    if (Delta >= 0) and (Result = -1) then
      Result := Find(FData[Node].R, Axis xor 1);
  end;

begin
  if (Length(FData) > 0) then
    Result := Find(0, 0)
  else
    Result := -1;
end;

function TKDPointTree.Hide(P: TPoint): Boolean;
var
  Index: Integer;
begin
  Index := IndexOf(P);
  Result := (Index <> -1);
  if Result then
    FData[Index].Hidden := True;
end;

function TKDPointTree.Nearest(P: TPoint): TPoint;
var
  Best: PKDPointNode;
  BestDist: Int64;

  procedure Search(Node: PKDPointNode; Axis: Integer);
  var
    I: Integer;
    Dist, Delta: Int64;
  begin
    for I := 0 to Node^.Count - 1 do
      if (not Node[I].Hidden) then
      begin
        Dist := Sqr(Int64(Node[I].Split.X) - P.X) + Sqr(Int64(Node[I].Split.Y) - P.Y);
        if (Dist < BestDist) then
        begin
          BestDist := Dist;
          Best := @Node[I];
        end;
      end;

    if Node^.IsLeaf or (BestDist = 0) then
      Exit;

    // the side which P is on first, then the other one if it can have something closer
    if (Axis = 0) then
      Delta := Int64(Node^.Split.X) - P.X
    else
      Delta := Int64(Node^.Split.Y) - P.Y;

    if (Delta > 0) then
    begin
      Search(@FData[Node^.L], Axis xor 1);
      if (Sqr(Delta) < BestDist) then
        Search(@FData[Node^.R], Axis xor 1);
    end else
    begin
      Search(@FData[Node^.R], Axis xor 1);
      if (Sqr(Delta) < BestDist) then
        Search(@FData[Node^.L], Axis xor 1);
    end;
  end;

begin
  Best := nil;
  BestDist := High(Int64);
  if (Length(FData) > 0) then
    Search(@FData[0], 0);

  if (Best = nil) then
    Result := Point(-1, -1)
  else
    Result := Best^.Split;
end;

function TKDPointTree.KNearest(P: TPoint; K: Integer): TPointArray;
var
  Indexes: TIntegerArray;
  I: Integer;
begin
  Indexes := KNearestIndex(P, K);

  SetLength(Result, Length(Indexes));
  for I := 0 to High(Indexes) do
    Result[I] := FData[Indexes[I]].Split;
end;

function TKDPointTree.KNearestIndex(P: TPoint; K: Integer): TIntegerArray;
var
  Dists: TInt64Array; // of what is in Result
  Found: Integer;
  Limit: Int64; // distance of the furthest one once there are K

  // Keeps the nearest first. If there are K already the furthest one drops off.
  procedure Add(Index: Integer; Dist: Int64);
  var
    I: Integer;
  begin
    if (Found < K) then
      Inc(Found);

    I := Found - 1;
    while (I > 0) and (Dists[I - 1] > Dist) do
    begin
      Dists[I] := Dists[I - 1];
      Result[I] := Result[I - 1];
      Dec(I);
    end;
    Dists[I] := Dist;
    Result[I] := Index;

    if (Found = K) then
      Limit := Dists[K - 1];
  end;

  procedure Search(Index, Axis: Integer);
  var
    Node: PKDPointNode;
    I: Integer;
    Dist, Delta: Int64;
  begin
    Node := @FData[Index];
    for I := 0 to Node^.Count - 1 do
      if (not Node[I].Hidden) then
      begin
        Dist := Sqr(Int64(Node[I].Split.X) - P.X) + Sqr(Int64(Node[I].Split.Y) - P.Y);
        if (Dist < Limit) then
          Add(Index + I, Dist);
      end;

    if Node^.IsLeaf then
      Exit;

    // the side which P is on first, then the other one if it can have something closer
    if (Axis = 0) then
      Delta := Int64(Node^.Split.X) - P.X
    else
      Delta := Int64(Node^.Split.Y) - P.Y;

    if (Delta > 0) then
    begin
      Search(Node^.L, Axis xor 1);
      if (Sqr(Delta) < Limit) then
        Search(Node^.R, Axis xor 1);
    end else
    begin
      Search(Node^.R, Axis xor 1);
      if (Sqr(Delta) < Limit) then
        Search(Node^.L, Axis xor 1);
    end;
  end;

begin
  Result := [];
  K := Min(K, Length(FData));
  if (K < 1) then
    Exit;

  SetLength(Result, K);
  SetLength(Dists, K);
  Found := 0;
  Limit := High(Int64);
  Search(0, 0);
  SetLength(Result, Found);
end;

function TKDPointTree.RangeQuery(B: TBox): TPointArray;
var
  Indexes: TIntegerArray;
  I: Integer;
begin
  Indexes := RangeQueryIndex(B);

  SetLength(Result, Length(Indexes));
  for I := 0 to High(Indexes) do
    Result[I] := FData[Indexes[I]].Split;
end;

function TKDPointTree.RangeQueryIndex(B: TBox): TIntegerArray;
var
  Found: Integer;

  procedure Search(Index, Axis: Integer);
  var
    Node: PKDPointNode;
    I: Integer;
  begin
    Node := @FData[Index];
    for I := 0 to Node^.Count - 1 do
      if (not Node[I].Hidden) and
         (Node[I].Split.X >= B.X1) and (Node[I].Split.X <= B.X2) and
         (Node[I].Split.Y >= B.Y1) and (Node[I].Split.Y <= B.Y2) then
      begin
        if (Found = Length(Result)) then
          SetLength(Result, Found * 2);
        Result[Found] := Index + I;
        Inc(Found);
      end;

    if Node^.IsLeaf then
      Exit;

    if (Axis = 0) then
    begin
      if (B.X1 <= Node^.Split.X) then
        Search(Node^.L, 1);
      if (B.X2 >= Node^.Split.X) then
        Search(Node^.R, 1);
    end else
    begin
      if (B.Y1 <= Node^.Split.Y) then
        Search(Node^.L, 0);
      if (B.Y2 >= Node^.Split.Y) then
        Search(Node^.R, 0);
    end;
  end;

begin
  Result := [];
  if (Length(FData) = 0) then
    Exit;

  SetLength(Result, 64);
  Found := 0;
  Search(0, 0);
  SetLength(Result, Found);
end;

function TKDPointTree.RangeQueryEx(Center: TPoint; XMin, YMin, XMax, YMax: Double): TPointArray;
var
  Indexes: TIntegerArray;
  I: Integer;
begin
  Indexes := RangeQueryExIndex(Center, XMin, YMin, XMax, YMax);

  SetLength(Result, Length(Indexes));
  for I := 0 to High(Indexes) do
    Result[I] := FData[Indexes[I]].Split;
end;

function TKDPointTree.RangeQueryExIndex(Center: TPoint; XMin, YMin, XMax, YMax: Double): TIntegerArray;
var
  I, Found: Integer;
  MinX, MinY, MaxX, MaxY: Double; // squared
  X, Y, MinXY, MaxXY: Double;
begin
  Result := RangeQueryIndex(
    TBox.Create(
      Max(Center.X - Trunc(XMax), Low(Integer)), Max(Center.Y - Trunc(YMax), Low(Integer)),
      Min(Center.X + Trunc(XMax), High(Integer)), Min(Center.Y + Trunc(YMax), High(Integer))
    )
  );
  Found := 0;

  MinX := Sqr(XMin);
  MinY := Sqr(YMin);
  MaxX := Sqr(XMax);
  MaxY := Sqr(YMax);
  // not exactly, so rounding doesn't lose what is right on the edge
  MinXY := MinX * MinY * 0.999999999999;
  MaxXY := MaxX * MaxY * 1.000000000001;

  for I := 0 to High(Result) do
  begin
    X := Sqr(Double(FData[Result[I]].Split.X) - Center.X);
    Y := Sqr(Double(FData[Result[I]].Split.Y) - Center.Y);
    if (X * MaxY + Y * MaxX <= MaxXY) and (X * MinY + Y * MinX >= MinXY) then
    begin
      Result[Found] := Result[I];
      Inc(Found);
    end;
  end;

  SetLength(Result, Found);
end;

end.
