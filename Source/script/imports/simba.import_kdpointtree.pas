unit simba.import_kdpointtree;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.script;

procedure ImportKDPointTree(Script: TSimbaScript);

implementation

uses
  lptypes,
  simba.container_kdpointtree;

type
  PKDPointTree = ^TKDPointTree;

(*
KDPointTree
===========

A tree for quickly finding which points are close to another one, without checking all of them.

Building the tree takes longer than checking every point once, so it is for when you search the same points many times.

@note For more than two dimensions, decimals, or a number stored with each item use TKDTree, which has the same searches.

@see KDTree

```
var
  Tree: TKDPointTree;
begin
  Tree := TKDPointTree.Create([[10, 10], [13, 10], [50, 50], [52, 50], [90, 10]]);

  WriteLn(Tree.Nearest([45, 45]));            // the closest point
  WriteLn(Tree.KNearest([0, 0], 2));          // the two closest points
  WriteLn(Tree.RangeQuery([0, 0, 60, 20]));   // the points in a box
  WriteLn(Tree.RangeQueryEx([50, 50], 0, 0, 5, 5)); // the points within 5 of 50,50
end;
```
*)

(*
Hiding
------

Points can't be removed from a tree, but they can be hidden. Searches skip hidden points.

```
Tree.Hide([50, 50]);     // by point
Tree.Hidden[0] := True;  // by index
Tree.Hidden[0] := False; // show it again
```

To hide what a search finds:

```
for Index in Tree.KNearestIndex([0, 0], 2) do
  Tree.Hidden[Index] := True;
```
*)

(*
Indexes
-------

Every point has an index from 0 to `Count - 1`, which you use with `Items` and `Hidden`. `IndexOf`, `KNearestIndex`, `RangeQueryIndex` and `RangeQueryExIndex` return them.

The order is not the order of the points you passed.
*)

(*
TKDPointTree.Create
-------------------
function TKDPointTree.Create(TPA: TPointArray): TKDPointTree; static;

Builds a tree from the points.
*)
procedure _LapeKDPointTreeCreate(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PKDPointTree(Result)^ := TKDPointTree.Create(PPointArray(Params^[0])^);
end;

(*
TKDPointTree.Count
------------------
property TKDPointTree.Count: Integer;

How many points are in the tree, hidden ones included.
*)
procedure _LapeKDPointTreeCount_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PKDPointTree(Params^[0])^.Count;
end;

(*
TKDPointTree.Items
------------------
property TKDPointTree.Items(Index: Integer): TPoint;

The point at the index.
*)
procedure _LapeKDPointTreeItems_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPoint(Result)^ := PKDPointTree(Params^[0])^.Items[PInteger(Params^[1])^];
end;

(*
TKDPointTree.Hidden
-------------------
property TKDPointTree.Hidden(Index: Integer): Boolean;
property TKDPointTree.Hidden(Index: Integer; Value: Boolean);

If the point at the index is hidden. Can be set.
*)
procedure _LapeKDPointTreeHidden_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PKDPointTree(Params^[0])^.Hidden[PInteger(Params^[1])^];
end;

procedure _LapeKDPointTreeHidden_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  PKDPointTree(Params^[0])^.Hidden[PInteger(Params^[1])^] := PBoolean(Params^[2])^;
end;

(*
TKDPointTree.Copy
-----------------
function TKDPointTree.Copy(): TKDPointTree;

Returns a copy of the tree. Hiding points in one does not affect the other.
*)
procedure _LapeKDPointTreeCopy(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PKDPointTree(Result)^ := PKDPointTree(Params^[0])^.Copy();
end;

(*
TKDPointTree.IndexOf
--------------------
function TKDPointTree.IndexOf(P: TPoint): Integer;

Returns the index of the point, or -1 if it is not in the tree. Hidden points are found too.
*)
procedure _LapeKDPointTreeIndexOf(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := PKDPointTree(Params^[0])^.IndexOf(PPoint(Params^[1])^);
end;

(*
TKDPointTree.Hide
-----------------
function TKDPointTree.Hide(P: TPoint): Boolean;

Hides the point, so that searches skip it. Returns False if it is not in the tree.

@note If the point is in the tree more than once only one of them is hidden.
*)
procedure _LapeKDPointTreeHide(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := PKDPointTree(Params^[0])^.Hide(PPoint(Params^[1])^);
end;


(*
TKDPointTree.Nearest
--------------------
function TKDPointTree.Nearest(P: TPoint): TPoint;

Returns the point closest to `P`, or [-1, -1] if there is nothing.
*)
procedure _LapeKDPointTreeNearest(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPoint(Result)^ := PKDPointTree(Params^[0])^.Nearest(PPoint(Params^[1])^);
end;

(*
TKDPointTree.KNearest
---------------------
function TKDPointTree.KNearest(P: TPoint; K: Integer): TPointArray;

Returns the `K` points closest to `P`, the nearest is first. There are fewer if the tree doesn't have that many.
*)
procedure _LapeKDPointTreeKNearest(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPointArray(Result)^ := PKDPointTree(Params^[0])^.KNearest(PPoint(Params^[1])^, PInteger(Params^[2])^);
end;

(*
TKDPointTree.KNearestIndex
--------------------------
function TKDPointTree.KNearestIndex(P: TPoint; K: Integer): TIntegerArray;

Same as `KNearest`, but returns the indexes of the points.
*)
procedure _LapeKDPointTreeKNearestIndex(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := PKDPointTree(Params^[0])^.KNearestIndex(PPoint(Params^[1])^, PInteger(Params^[2])^);
end;

(*
TKDPointTree.RangeQuery
-----------------------
function TKDPointTree.RangeQuery(B: TBox): TPointArray;

Returns the points that are in the box.
*)
procedure _LapeKDPointTreeRangeQuery(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPointArray(Result)^ := PKDPointTree(Params^[0])^.RangeQuery(PBox(Params^[1])^);
end;

(*
TKDPointTree.RangeQueryIndex
----------------------------
function TKDPointTree.RangeQueryIndex(B: TBox): TIntegerArray;

Same as `RangeQuery`, but returns the indexes of the points.
*)
procedure _LapeKDPointTreeRangeQueryIndex(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := PKDPointTree(Params^[0])^.RangeQueryIndex(PBox(Params^[1])^);
end;

(*
TKDPointTree.RangeQueryEx
-------------------------
function TKDPointTree.RangeQueryEx(Center: TPoint; XMin, YMin, XMax, YMax: Double): TPointArray;

Returns the points within `XMax` and `YMax` of `Center`, but not the ones closer than `XMin` and `YMin`. Use 0 for `XMin` and `YMin` to get everything within `XMax` and `YMax`.

This is a circle if X and Y are the same, else an ellipse.

```
// Within 20
Tree.RangeQueryEx([100, 100], 0, 0, 20, 20);
// Between 10 and 20 away
Tree.RangeQueryEx([100, 100], 10, 10, 20, 20);
```
*)
procedure _LapeKDPointTreeRangeQueryEx(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PPointArray(Result)^ := PKDPointTree(Params^[0])^.RangeQueryEx(PPoint(Params^[1])^, PDouble(Params^[2])^, PDouble(Params^[3])^, PDouble(Params^[4])^, PDouble(Params^[5])^);
end;

(*
TKDPointTree.RangeQueryExIndex
------------------------------
function TKDPointTree.RangeQueryExIndex(Center: TPoint; XMin, YMin, XMax, YMax: Double): TIntegerArray;

Same as `RangeQueryEx`, but returns the indexes of the points.
*)
procedure _LapeKDPointTreeRangeQueryExIndex(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := PKDPointTree(Params^[0])^.RangeQueryExIndex(PPoint(Params^[1])^, PDouble(Params^[2])^, PDouble(Params^[3])^, PDouble(Params^[4])^, PDouble(Params^[5])^);
end;

procedure ImportKDPointTree(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    //DumpSection := 'KDPointTree';

    addGlobalType('record InternalData: array of record Split: TPoint; L, R: Integer; Hidden: Boolean; end; end;', 'TKDPointTree');

    addGlobalFunc('property TKDPointTree.Count: Integer;', @_LapeKDPointTreeCount_Read);
    addGlobalFunc('property TKDPointTree.Items(Index: Integer): TPoint;', @_LapeKDPointTreeItems_Read);
    addGlobalFunc('property TKDPointTree.Hidden(Index: Integer): Boolean;', @_LapeKDPointTreeHidden_Read);
    addGlobalFunc('property TKDPointTree.Hidden(Index: Integer; Value: Boolean);', @_LapeKDPointTreeHidden_Write);

    addGlobalFunc('function TKDPointTree.Create(TPA: TPointArray): TKDPointTree; static;', @_LapeKDPointTreeCreate);
    addGlobalFunc('function TKDPointTree.Copy(): TKDPointTree;', @_LapeKDPointTreeCopy);
    addGlobalFunc('function TKDPointTree.IndexOf(P: TPoint): Integer;', @_LapeKDPointTreeIndexOf);
    addGlobalFunc('function TKDPointTree.Hide(P: TPoint): Boolean;', @_LapeKDPointTreeHide);
    addGlobalFunc('function TKDPointTree.Nearest(P: TPoint): TPoint;', @_LapeKDPointTreeNearest);
    addGlobalFunc('function TKDPointTree.KNearest(P: TPoint; K: Integer): TPointArray;', @_LapeKDPointTreeKNearest);
    addGlobalFunc('function TKDPointTree.KNearestIndex(P: TPoint; K: Integer): TIntegerArray;', @_LapeKDPointTreeKNearestIndex);
    addGlobalFunc('function TKDPointTree.RangeQuery(B: TBox): TPointArray;', @_LapeKDPointTreeRangeQuery);
    addGlobalFunc('function TKDPointTree.RangeQueryIndex(B: TBox): TIntegerArray;', @_LapeKDPointTreeRangeQueryIndex);
    addGlobalFunc('function TKDPointTree.RangeQueryEx(Center: TPoint; XMin, YMin, XMax, YMax: Double): TPointArray;', @_LapeKDPointTreeRangeQueryEx);
    addGlobalFunc('function TKDPointTree.RangeQueryExIndex(Center: TPoint; XMin, YMin, XMax, YMax: Double): TIntegerArray;', @_LapeKDPointTreeRangeQueryExIndex);
  end;
end;

end.

