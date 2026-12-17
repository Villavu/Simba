{
  Author: Raymond van Venetië and Merlijn Wajer
  Project: Simba (https://github.com/MerlijnWajer/Simba)
  License: GNU General Public License (https://www.gnu.org/licenses/gpl-3.0)

  Color math that finds the ""best"" color and modifiers from a given color array.

  Lots of code from: https://github.com/slackydev/colorlib
}
unit simba.colormath_aca;

{$i simba.inc}

interface

uses
  Classes, SysUtils, Graphics, Math,
  simba.base, simba.math, simba.colormath, simba.colormath_distance;

const
  COLOR_FITTING_ACCURACY: Single = 1.0;

type
  TBestColor = record
    Color: TColor;
    Mods: TChannelMultipliers;
    Tolerance: Single;
  end;

function GetBestColor(Formula: EColorSpace; Colors: TColorArray): TBestColor;

implementation

uses
  simba.vartype_ordarray;

type
  TColorRange  = record A1,B1,C1, A2,B2,C2: Double; end;

  TSuperColor = record
    A,B,C: Single;

    class operator := (aValue: TColorRGB): TSuperColor;
    class operator := (aValue: TColorXYZ): TSuperColor;
    class operator := (aValue: TColorLAB): TSuperColor;
    class operator := (aValue: TColorLCH): TSuperColor;
    class operator := (aValue: TColorHSV): TSuperColor;
    class operator := (aValue: TColorHSL): TSuperColor;
  end;

class operator TSuperColor.:=(aValue: TColorRGB): TSuperColor;
begin
  Result.A := aValue.R;
  Result.B := aValue.G;
  Result.C := aValue.B;
end;

class operator TSuperColor.:=(aValue: TColorXYZ): TSuperColor;
begin
  Result.A := aValue.X;
  Result.B := aValue.Y;
  Result.C := aValue.Z;
end;

class operator TSuperColor.:=(aValue: TColorLAB): TSuperColor;
begin
  Result.A := aValue.L;
  Result.B := aValue.A;
  Result.C := aValue.B;
end;

class operator TSuperColor.:=(aValue: TColorLCH): TSuperColor;
begin
  Result.A := aValue.L;
  Result.B := aValue.C;
  Result.C := aValue.H;
end;

class operator TSuperColor.:=(aValue: TColorHSV): TSuperColor;
begin
  Result.A := aValue.H;
  Result.B := aValue.S;
  Result.C := aValue.V;
end;

class operator TSuperColor.:=(aValue: TColorHSL): TSuperColor;
begin
  Result.A := aValue.H;
  Result.B := aValue.S;
  Result.C := aValue.L;
end;

function NormalizeMods(Mods: TChannelMultipliers): TChannelMultipliers;
var x: Double;
begin
  x := (Mods[0] + Mods[1] + Mods[2]) / 3;
  if IsZero(x) then
    Result := Mods
  else
  begin
    Result[0] := Mods[0] / x;
    Result[1] := Mods[1] / x;
    Result[2] := Mods[2] / x;
  end;
end;

// Centre of the smallest arc holding every hue, Spread is its half width.
// Grays are skipped (same thresholds as the distance functions), they have no hue.
function HueCenter(Formula: EColorSpace; Colors: TColorArray; out Spread: Double): Double;

  function GetHue(Color: TColor; out Hue: Double): Boolean;
  var
    HSL: TColorHSL;
    HSV: TColorHSV;
    LCH: TColorLCH;
  begin
    case Formula of
      EColorSpace.HSL:
        begin
          HSL := Color.ToHSL();
          Hue := HSL.H;
          Result := (HSL.S >= Single(1.0e-10));
        end;
      EColorSpace.HSV:
        begin
          HSV := Color.ToHSV();
          Hue := HSV.H;
          Result := (HSV.S >= Single(1.0e-10));
        end;
      EColorSpace.LCH, EColorSpace.DeltaE:
        begin
          LCH := Color.ToLCH();
          Hue := LCH.H;
          Result := (LCH.C >= Single(0.4));
        end;
      else
        begin
          Hue := 0;
          Result := False;
        end;
    end;
  end;

var
  Hues: TDoubleArray;
  Count, i, GapIndex: Int32;
  Gap, MaxGap: Double;
begin
  Result := 0;
  Spread := 0;

  SetLength(Hues, Length(Colors));
  Count := 0;
  for i := 0 to High(Colors) do
    if GetHue(Colors[i], Hues[Count]) then
      Inc(Count);
  if (Count = 0) then
    Exit;
  SetLength(Hues, Count);
  Hues.Sort();

  // the arc is the circle minus the largest gap between neighbouring hues
  // GapIndex is the hue before the gap, starting with the wrap around gap
  GapIndex := Count - 1;
  MaxGap := Hues[0] + 360 - Hues[Count - 1];
  for i := 0 to Count - 2 do
  begin
    Gap := Hues[i + 1] - Hues[i];
    if (Gap > MaxGap) then
    begin
      MaxGap := Gap;
      GapIndex := i;
    end;
  end;

  Spread := (360 - MaxGap) / 2;
  Result := DegNormalize(Hues[(GapIndex + 1) mod Count] + Spread);
end;

function ColorRange(Formula: EColorSpace; Colors: TColorArray): TColorRange;
var
  CL: TSuperColor;
  i: Integer;
begin
  if (Length(Colors) = 1) then
  begin
    case Formula of
      EColorSpace.RGB:    CL := Colors[0].ToRGB;
      EColorSpace.XYZ:    CL := Colors[0].ToXYZ;
      EColorSpace.LAB:    CL := Colors[0].ToLAB;
      EColorSpace.HSV:    CL := Colors[0].ToHSV;
      EColorSpace.HSL:    CL := Colors[0].ToHSL;
      EColorSpace.LCH:    CL := Colors[0].ToLCH;
      EColorSpace.DeltaE: CL := Colors[0].ToLCH;
    end;

    Result.A1 := CL.A;
    Result.B1 := CL.B;
    Result.C1 := CL.C;

    Result.A2 := CL.A;
    Result.B2 := CL.B;
    Result.C2 := CL.C;
  end else
  begin
    Result.A1 := 10000;
    Result.B1 := 10000;
    Result.C1 := 10000;

    Result.A2 := -10000;
    Result.B2 := -10000;
    Result.C2 := -10000;

    for i := 0 to High(Colors) do
    begin
      case Formula of
        EColorSpace.RGB:    CL := Colors[i].ToRGB;
        EColorSpace.XYZ:    CL := Colors[i].ToXYZ;
        EColorSpace.LAB:    CL := Colors[i].ToLAB;
        EColorSpace.HSV:    CL := Colors[i].ToHSV;
        EColorSpace.HSL:    CL := Colors[i].ToHSL;
        EColorSpace.LCH:    CL := Colors[i].ToLCH;
        EColorSpace.DeltaE: CL := Colors[i].ToLCH;
      end;

      if (CL.A > Result.A2) then Result.A2 := CL.A;
      if (CL.A < Result.A1) then Result.A1 := CL.A;
      if (CL.B > Result.B2) then Result.B2 := CL.B;
      if (CL.B < Result.B1) then Result.B1 := CL.B;
      if (CL.C > Result.C2) then Result.C2 := CL.C;
      if (CL.C < Result.C1) then Result.C1 := CL.C;
    end;
  end;
end;

function GetTolerance(Formula: EColorSpace; Color: TColor; Colors: TColorArray; Mods: TChannelMultipliers): Single;

  function GetDistance(Color1, Color2: TColor): Single;
  begin
    case Formula of
      EColorSpace.RGB:    Result := DistanceRGB(Color1.ToRGB(), Color2.ToRGB(), Mods);
      EColorSpace.XYZ:    Result := DistanceXYZ(Color1.ToXYZ(), Color2.ToXYZ(), Mods);
      EColorSpace.LAB:    Result := DistanceLAB(Color1.ToLAB(), Color2.ToLAB(), Mods);
      EColorSpace.HSV:    Result := DistanceHSV(Color1.ToHSV(), Color2.ToHSV(), Mods);
      EColorSpace.HSL:    Result := DistanceHSL(Color1.ToHSL(), Color2.ToHSL(), Mods);
      EColorSpace.LCH:    Result := DistanceLCH(Color1.ToLCH(), Color2.ToLCH(), Mods);
      EColorSpace.DeltaE: Result := DistanceDeltaE(Color1.ToLAB(), Color2.ToLAB(), Mods);
    end;
  end;

var
  MaxDist: Single;
  i: Integer;
begin
  Result := 0;

  case Formula of
    EColorSpace.RGB:    MaxDist := DistanceRGB_Max(Mods);
    EColorSpace.XYZ:    MaxDist := DistanceXYZ_Max(Mods);
    EColorSpace.LAB:    MaxDist := DistanceLAB_Max(Mods);
    EColorSpace.HSV:    MaxDist := DistanceHSV_Max(Mods);
    EColorSpace.HSL:    MaxDist := DistanceHSL_Max(Mods);
    EColorSpace.LCH:    MaxDist := DistanceLCH_Max(Mods);
    EColorSpace.DeltaE: MaxDist := DistanceDeltaE_Max(Mods);
  end;

  if (MaxDist > 0) then
    for i := 0 to High(Colors) do
      Result := Max(Result, GetDistance(Color, Colors[i]) / MaxDist * 100);
end;

function GetBestColor(Formula: EColorSpace; Colors: TColorArray): TBestColor;
var
  delA,delB,delC: Double;
  ABC: TSuperColor;
  range: TColorRange;
  RGB: TColorRGB;
begin
  Result := Default(TBestColor);

  range := ColorRange(Formula, Colors);

  if (Formula in [EColorSpace.HSL, EColorSpace.HSV]) then
    ABC.A := HueCenter(Formula, Colors, delA)
  else
  begin
    ABC.A := (range.A1 + range.A2) / 2;
    delA  := Abs(range.A1 - range.A2) / 2;
  end;

  ABC.B := (range.B1 + range.B2) / 2;
  delB  := Abs(range.B1 - range.B2) / 2;

  if (Formula in [EColorSpace.LCH, EColorSpace.DeltaE]) then
    ABC.C := HueCenter(Formula, Colors, delC)
  else
  begin
    ABC.C := (range.C1 + range.C2) / 2;
    delC  := Abs(range.C1 - range.C2) / 2;
  end;

  Result.Mods[0] := 1 / Max(COLOR_FITTING_ACCURACY, delA);
  Result.Mods[1] := 1 / Max(COLOR_FITTING_ACCURACY, delB);
  Result.Mods[2] := 1 / Max(COLOR_FITTING_ACCURACY, delC);
  Result.Mods := NormalizeMods(Result.Mods);
  Result.Mods[0] := CeilTo(Result.Mods[0], 3);
  Result.Mods[1] := CeilTo(Result.Mods[1], 3);
  Result.Mods[2] := CeilTo(Result.Mods[2], 3);

  case Formula of
    EColorSpace.RGB:
      begin
        RGB.R := Trunc(ABC.A);
        RGB.G := Trunc(ABC.B);
        RGB.B := Trunc(ABC.C);

        Result.Color := RGB.ToColor;
      end;

    EColorSpace.XYZ:    Result.Color := TColorXYZ(ABC).ToColor;
    EColorSpace.LAB:    Result.Color := TColorLAB(ABC).ToColor;
    EColorSpace.HSV:    Result.Color := TColorHSV(ABC).ToColor;
    EColorSpace.HSL:    Result.Color := TColorHSL(ABC).ToColor;
    EColorSpace.LCH:    Result.Color := TColorLCH(ABC).ToColor;
    EColorSpace.DeltaE: Result.Color := TColorLCH(ABC).ToColor;
  end;

  Result.Tolerance := CeilTo(GetTolerance(Formula, Result.Color, Colors, Result.Mods), 3);
end;

{
function GetBestFormula(ColorArr: TColorArray): EDistanceFormula;
var
  tmpBest: Double;
  CS: EDistanceFormula;
begin
  Colors := TColorArray(ColorArr);
  tmpBest := 101;

  Result := EColorSpace.RGB;
  for CS in [EColorSpace.RGB, EColorSpace.HSV, EColorSpace.HSL,EColorSpace.XYZ, EColorSpace.LAB, EColorSpace.LCH, EColorSpace.DeltaE] do
  begin
    Self.SetFormula(CS);
    Self.Best := [];
    Self.ComputeBestColor();
    if Best.Tolerance < tmpBest then
    begin
      Result := CS;
      tmpBest := Best.Tolerance;
    end;
  end;
end;
}

//function Run(Formula: EColorSpace; Colors: TColorArray; DynamicFormula: Boolean=False): TBestColor;
////var i: Integer;
//begin
//  //if DynamicFormula then Self.SetFormula(Self.GetBestFormula(ColorArr));
//  //ComputeBestColor(Formula, Colors);
//  Result := Best;
//
//  WriteLn('+----| '+ToStr(Formula)+' |-----------------------------------------+');
//  WriteLn('| Color:     '+ ToStr(Best.Color)+ '  |  '+ ToStr(Best.Color.ToRGB));
//  WriteLn('| Tolerance: '+ ToStr(Best.Tolerance));
//  WriteLn('| Modifiers: '+ ToStr(Best.Mods));
//  WriteLn('+------------------------------------------------------+');
//end;

end.

