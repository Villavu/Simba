unit simba.import_kdtree;

{$i simba.inc}

interface

uses
  Classes, SysUtils,
  simba.base, simba.script;

procedure ImportKDTree(Script: TSimbaScript);

implementation

uses
  lptypes,
  simba.container_kdtree;

(*
KDTree
======

A tree for quickly finding which vectors are close to another one, without checking all of them.

A vector is a list of numbers, such as a 3D position or the channels of a color. It can have any
length, but all vectors in a tree must have the same length.

Building the tree takes longer than checking every vector once, so it is for when you search the same vectors many times.

@note For points use TKDPointTree, which is faster and has the same searches.

@see KDPointTree
*)

(*
Items
-----

What you put in the tree, and what the searches return:

```
TKDItem = record
  Tag: Integer;
  Vector: TSingleArray;
end;
```

`Tag` is any number you like, for example:

- The index in your own array, to get back to what the vector belongs to.
- A category. The searches can return only the items with one `Tag`, and `KNearestClassify` tells you which category a vector fits best.

```
var
  Items: TKDItems;
  Item: TKDItem;
  Tree: TKDTree;
begin
  SetLength(Items, 3);
  Items[0].Tag := 0;
  Items[0].Vector := [255, 0, 0];
  Items[1].Tag := 1;
  Items[1].Vector := [0, 255, 0];
  Items[2].Tag := 2;
  Items[2].Vector := [0, 0, 255];
  Tree := TKDTree.Create(Items);

  Item := Tree.Nearest([200, 30, 10]);
  WriteLn(Item.Tag); // 0

  for Item in Tree.KNearest([10, 200, 90], 2) do
    WriteLn(Item.Tag); // 1, then 2
end;
```

If `Tag` is passed to a search only the items with that Tag are returned, -1 is any.

```
Tree.KNearest([10, 200, 90], 2, [], 1); // only the ones with a Tag of 1
```
*)

(*
Hiding
------

Items can't be removed from a tree, but they can be hidden. Searches and `Clusters` skip hidden items.

```
Tree.Hide([255, 0, 0]);  // by vector
Tree.Hidden[0] := True;  // by index
Tree.Hidden[0] := False; // show it again
```
*)

(*
Options
-------

The searches take a set of these:

- `EKDTreeOption.SkipEqual` leaves out items that are equal to the searched vector. Does nothing in `RangeQuery`.
- `EKDTreeOption.IncludeHidden` returns hidden items too.
- `EKDTreeOption.HideFound` hides what is returned, so later searches skip it.

```
Tree.KNearest([10, 200, 90], 2, [EKDTreeOption.SkipEqual, EKDTreeOption.HideFound], -1);
```
*)

(*
Indexes
-------

Every item has an index from 0 to `Count - 1`, which you use with `Items` and `Hidden`. `IndexOf`, `KNearestIndex` and `RangeQueryIndex` return them.

The order is not the order of the items you passed. Use `Tag` if you need that.
*)

(*
TKDTree.Create
--------------
function TKDTree.Create(const AData: TKDItems): TKDTree; static;

Builds a tree from the items. All vectors must have the same length.
*)
procedure _LapeKDTreeCreate(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDTree(Result^) := TKDTree.Create(TKDItems(Params^[0]^));
end;

(*
TKDTree.Dimensions
------------------
property TKDTree.Dimensions: Integer;

The length of the vectors.
*)
procedure _LapeKDTreeDimensions_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := TKDTree(Params^[0]^).Dimensions;
end;

(*
TKDTree.Count
-------------
property TKDTree.Count: Integer;

How many items are in the tree, hidden ones included.
*)
procedure _LapeKDTreeCount_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := TKDTree(Params^[0]^).Count;
end;

(*
TKDTree.Items
-------------
property TKDTree.Items(Index: Integer): TKDItem;

The item at the index.
*)
procedure _LapeKDTreeItems_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItem(Result^) := TKDTree(Params^[0]^).Items[Integer(Params^[1]^)];
end;

(*
TKDTree.Hidden
--------------
property TKDTree.Hidden(Index: Integer): Boolean;
property TKDTree.Hidden(Index: Integer; Value: Boolean);

If the item at the index is hidden. Can be set.
*)
procedure _LapeKDTreeHidden_Read(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := TKDTree(Params^[0]^).Hidden[Integer(Params^[1]^)];
end;

procedure _LapeKDTreeHidden_Write(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  TKDTree(Params^[0]^).Hidden[Integer(Params^[1]^)] := Boolean(Params^[2]^);
end;

(*
TKDTree.Load
------------
procedure TKDTree.Load(FileName: String);

Loads a tree that was saved with `TKDTree.Save`, replacing what is in this one.
*)
procedure _LapeKDTreeLoad(const Params: PParamArray); LAPE_WRAPPER_CALLING_CONV
begin
  TKDTree(Params^[0]^).Load(String(Params^[1]^));
end;

(*
TKDTree.Save
------------
function TKDTree.Save(const FileName: string): Boolean;

Saves the tree to a file, so that you don't have to build it again. What is hidden is saved too.

Returns True on success.

```
TKDTree.Create(Items).Save('file.kd');
Tree.Load('file.kd');
```
*)
procedure _LapeKDTreeSave(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  Boolean(Result^) := TKDTree(Params^[0]^).Save(String(Params^[1]^));
end;

(*
TKDTree.Copy
------------
function TKDTree.Copy(): TKDTree;

Returns a copy of the tree. Hiding items in one does not affect the other.
*)
procedure _LapeKDTreeCopy(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDTree(Result^) := TKDTree(Params^[0]^).Copy();
end;

(*
TKDTree.IndexOf
---------------
function TKDTree.IndexOf(const Value: TSingleArray): Integer;

Returns the index of the item with this vector, or -1 if it is not in the tree. Hidden items are found too.
*)
procedure _LapeKDTreeIndexOf(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PInteger(Result)^ := TKDTree(Params^[0]^).IndexOf(TSingleArray(Params^[1]^));
end;

(*
TKDTree.Hide
------------
function TKDTree.Hide(const Value: TSingleArray): Boolean;

Hides the item with this vector, so that searches skip it. Returns False if it is not in the tree.

@note If the vector is in the tree more than once only one of them is hidden.
*)
procedure _LapeKDTreeHide(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  PBoolean(Result)^ := TKDTree(Params^[0]^).Hide(TSingleArray(Params^[1]^));
end;

(*
TKDTree.Nearest
---------------
function TKDTree.Nearest(Vector: TSingleArray): TKDItem;
function TKDTree.Nearest(Vector: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItem;

Returns the item closest to the vector. If there is nothing the item has an empty `Vector` and a `Tag` of -1.
*)
procedure _LapeKDTreeNearest1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItem(Result^) := TKDTree(Params^[0]^).Nearest(TSingleArray(Params^[1]^));
end;

procedure _LapeKDTreeNearest2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItem(Result^) := TKDTree(Params^[0]^).Nearest(TSingleArray(Params^[1]^), EKDTreeOptions(Params^[2]^), Integer(Params^[3]^));
end;

(*
TKDTree.KNearest
----------------
function TKDTree.KNearest(Vector: TSingleArray; K: Integer): TKDItems;
function TKDTree.KNearest(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TKDItems;

Returns the `K` items closest to the vector, the nearest is first. There are fewer if the tree doesn't have that many.
*)
procedure _LapeKDTreeKNearest1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItems(Result^) := TKDTree(Params^[0]^).KNearest(TSingleArray(Params^[1]^), Integer(Params^[2]^));
end;

procedure _LapeKDTreeKNearest2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItems(Result^) := TKDTree(Params^[0]^).KNearest(TSingleArray(Params^[1]^), Integer(Params^[2]^), EKDTreeOptions(Params^[3]^), Integer(Params^[4]^));
end;

(*
TKDTree.KNearestIndex
---------------------
function TKDTree.KNearestIndex(Vector: TSingleArray; K: Integer): TIntegerArray;
function TKDTree.KNearestIndex(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TIntegerArray;

Same as `KNearest`, but returns the indexes of the items.
*)
procedure _LapeKDTreeKNearestIndex1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := TKDTree(Params^[0]^).KNearestIndex(TSingleArray(Params^[1]^), Integer(Params^[2]^));
end;

procedure _LapeKDTreeKNearestIndex2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := TKDTree(Params^[0]^).KNearestIndex(TSingleArray(Params^[1]^), Integer(Params^[2]^), EKDTreeOptions(Params^[3]^), Integer(Params^[4]^));
end;

(*
TKDTree.RangeQuery
------------------
function TKDTree.RangeQuery(Low, High: TSingleArray): TKDItems;
function TKDTree.RangeQuery(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems;

Returns the items where every value of the vector is within `Low` and `High`. In 3D this is a box.

```
// 0..10 in the first value, 50..60 in the second, 0..255 in the third
Tree.RangeQuery([0, 50, 0], [10, 60, 255]);
```
*)
procedure _LapeKDTreeRangeQuery1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItems(Result^) := TKDTree(Params^[0]^).RangeQuery(TSingleArray(Params^[1]^), TSingleArray(Params^[2]^));
end;

procedure _LapeKDTreeRangeQuery2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItems(Result^) := TKDTree(Params^[0]^).RangeQuery(TSingleArray(Params^[1]^), TSingleArray(Params^[2]^), EKDTreeOptions(Params^[3]^), Integer(Params^[4]^));
end;

(*
TKDTree.RangeQueryIndex
-----------------------
function TKDTree.RangeQueryIndex(Low, High: TSingleArray): TIntegerArray;
function TKDTree.RangeQueryIndex(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TIntegerArray;

Same as `RangeQuery`, but returns the indexes of the items.
*)
procedure _LapeKDTreeRangeQueryIndex1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := TKDTree(Params^[0]^).RangeQueryIndex(TSingleArray(Params^[1]^), TSingleArray(Params^[2]^));
end;

procedure _LapeKDTreeRangeQueryIndex2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TIntegerArray(Result^) := TKDTree(Params^[0]^).RangeQueryIndex(TSingleArray(Params^[1]^), TSingleArray(Params^[2]^), EKDTreeOptions(Params^[3]^), Integer(Params^[4]^));
end;

(*
TKDTree.RangeQueryEx
--------------------
function TKDTree.RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray): TKDItems;
function TKDTree.RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems;

Returns the items within `MaxRadii` of `Center`, but not the ones closer than `MinRadii`. Use 0 for `MinRadii` to get everything within `MaxRadii`.

There is a radius for each value of the vector, use the same one for all of them for a normal distance.
In 3D this is a sphere, or an ellipsoid if the radii are different.

```
// Within 20
Tree.RangeQueryEx([100, 100, 100], [0, 0, 0], [20, 20, 20]);
// Between 10 and 20 away
Tree.RangeQueryEx([100, 100, 100], [10, 10, 10], [20, 20, 20]);
```
*)
procedure _LapeKDTreeRangeQueryEx1(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItems(Result^) := TKDTree(Params^[0]^).RangeQueryEx(TSingleArray(Params^[1]^), TSingleArray(Params^[2]^), TSingleArray(Params^[3]^));
end;

procedure _LapeKDTreeRangeQueryEx2(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  TKDItems(Result^) := TKDTree(Params^[0]^).RangeQueryEx(TSingleArray(Params^[1]^), TSingleArray(Params^[2]^), TSingleArray(Params^[3]^), EKDTreeOptions(Params^[4]^), Integer(Params^[5]^));
end;

(*
TKDTree.KNearestClassify
------------------------
function TKDTree.KNearestClassify(Vector: TSingleArray; K: Integer; Weighted: Boolean = False): Integer;

Returns the most common `Tag` of the `K` items closest to the vector, or -1 if there are none.

If `Tag` is a category this tells you which category the vector fits best. If `Weighted` is True closer items count more.

@note Every `Tag` must be 0 or higher. Use small numbers (0, 1, 2...) as memory is used for each one up to the highest.
*)
procedure _LapeKDTreeKNearestClassify(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  Integer(Result^) := TKDTree(Params^[0]^).KNearestClassify(TSingleArray(Params^[1]^), Integer(Params^[2]^), Boolean(Params^[3]^));
end;

(*
TKDTree.Clusters
----------------
function TKDTree.Clusters(Radii: TSingleArray): T2DKDItems;

Like `TPointArray.Cluster`: groups the items so that items within `Radii` of each other are in the same group.
There is a radius for each value of the vector.

@note Items with a different `Tag` are never in the same group.
*)
procedure _LapeKDTreeClusters(const Params: PParamArray; const Result: Pointer); LAPE_WRAPPER_CALLING_CONV
begin
  T2DKDItems(Result^) := TKDTree(Params^[0]^).Clusters(TSingleArray(Params^[1]^));
end;

procedure ImportKDTree(Script: TSimbaScript);
begin
  with Script.Compiler do
  begin
    //DumpSection := 'KDTree';
    addGlobalType('(SkipEqual, IncludeHidden, HideFound);', 'EKDTreeOption');
    addGlobalType('set of EKDTreeOption;', 'EKDTreeOptions');

    addGlobalType('record Tag: Integer; Vector: TSingleArray; end;', 'TKDItem');
    addGlobalType('record InternalDimensions: Integer; InternalData: array of record Split: TKDItem; L, R: Integer; Hidden: Boolean; end; end;', 'TKDTree');
    addGlobalType('array of TKDItem;', 'TKDItems');
    addGlobalType('array of TKDItems;', 'T2DKDItems');

    addGlobalFunc('property TKDTree.Dimensions: Integer;', @_LapeKDTreeDimensions_Read);
    addGlobalFunc('property TKDTree.Count: Integer;', @_LapeKDTreeCount_Read);
    addGlobalFunc('property TKDTree.Items(Index: Integer): TKDItem;', @_LapeKDTreeItems_Read);
    addGlobalFunc('property TKDTree.Hidden(Index: Integer): Boolean;', @_LapeKDTreeHidden_Read);
    addGlobalFunc('property TKDTree.Hidden(Index: Integer; Value: Boolean);', @_LapeKDTreeHidden_Write);

    addGlobalFunc('function TKDTree.Create(const AData: TKDItems): TKDTree; static;', @_LapeKDTreeCreate);
    addGlobalFunc('procedure TKDTree.Load(FileName: String);', @_LapeKDTreeLoad);
    addGlobalFunc('function TKDTree.Save(const FileName: string): Boolean;', @_LapeKDTreeSave);

    addGlobalFunc('function TKDTree.Copy(): TKDTree;', @_LapeKDTreeCopy);
    addGlobalFunc('function TKDTree.IndexOf(const Value: TSingleArray): Integer;', @_LapeKDTreeIndexOf);
    addGlobalFunc('function TKDTree.Hide(const Value: TSingleArray): Boolean;', @_LapeKDTreeHide);
    addGlobalFunc('function TKDTree.Nearest(Vector: TSingleArray): TKDItem; overload;', @_LapeKDTreeNearest1);
    addGlobalFunc('function TKDTree.Nearest(Vector: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItem; overload;', @_LapeKDTreeNearest2);
    addGlobalFunc('function TKDTree.KNearest(Vector: TSingleArray; K: Integer): TKDItems; overload;', @_LapeKDTreeKNearest1);
    addGlobalFunc('function TKDTree.KNearest(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TKDItems; overload;', @_LapeKDTreeKNearest2);
    addGlobalFunc('function TKDTree.KNearestIndex(Vector: TSingleArray; K: Integer): TIntegerArray; overload;', @_LapeKDTreeKNearestIndex1);
    addGlobalFunc('function TKDTree.KNearestIndex(Vector: TSingleArray; K: Integer; Options: EKDTreeOptions; Tag: Integer): TIntegerArray; overload;', @_LapeKDTreeKNearestIndex2);
    addGlobalFunc('function TKDTree.RangeQuery(Low, High: TSingleArray): TKDItems; overload;', @_LapeKDTreeRangeQuery1);
    addGlobalFunc('function TKDTree.RangeQuery(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems; overload;', @_LapeKDTreeRangeQuery2);
    addGlobalFunc('function TKDTree.RangeQueryIndex(Low, High: TSingleArray): TIntegerArray; overload;', @_LapeKDTreeRangeQueryIndex1);
    addGlobalFunc('function TKDTree.RangeQueryIndex(Low, High: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TIntegerArray; overload;', @_LapeKDTreeRangeQueryIndex2);
    addGlobalFunc('function TKDTree.RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray): TKDItems; overload;', @_LapeKDTreeRangeQueryEx1);
    addGlobalFunc('function TKDTree.RangeQueryEx(Center, MinRadii, MaxRadii: TSingleArray; Options: EKDTreeOptions; Tag: Integer): TKDItems; overload;', @_LapeKDTreeRangeQueryEx2);
    addGlobalFunc('function TKDTree.KNearestClassify(Vector: TSingleArray; K: Integer; Weighted: Boolean = False): Integer;', @_LapeKDTreeKNearestClassify);
    addGlobalFunc('function TKDTree.Clusters(Radii: TSingleArray): T2DKDItems;', @_LapeKDTreeClusters);
  end;
end;

end.

