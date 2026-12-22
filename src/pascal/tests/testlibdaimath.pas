(* Copyright (C) 2020-2026 Enrico Croce - AGPL >= 3.0
*
* This program is free software: you can redistribute it and/or modify it under the terms of the
* GNU Affero General Public License as published by the Free Software Foundation, either version 3
* of the License, or (at your option) any later version.
*
* This program is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without
* even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
* Affero General Public License for more details.
*
* You should have received a copy of the GNU Affero General Public License along with this program.
* If not, see <http://www.gnu.org/licenses/>.
*
*)
unit testlibdaimath;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, fpcunit, testregistry, libTools, libDAIMath;

type
  TLibDAIMathTest = class(TTestCase)
  published
    procedure TestSingleRoundTrip;
    procedure TestDecodeDouble;
    procedure TestFPTToString;
    procedure TestIntegerConversion;
  end;

implementation

procedure TLibDAIMathTest.TestSingleRoundTrip;
const
  VALUES: array[0..7] of single = (0.0, 1.0, -1.0, 2.5, -3.75, 0.125, 1000.0, 0.0001);
var
  i: integer;
  v, outv: single;
  val: VariableVal;
  eps: single;
begin
  for i := Low(VALUES) to High(VALUES) do begin
    v := VALUES[i];
    AssertTrue('single2DAIFPT failed', single2DAIFPT(v, val));
    AssertTrue('DAIFPT2single failed', DAIFPT2single(val, outv));
    if v = 0.0 then begin
      AssertEquals(0.0, double(outv), 0.0);
    end
    else begin
      eps := Abs(v) * 1e-5;
      if eps < 1e-7 then begin
        eps := 1e-7;
      end;
      AssertTrue('roundtrip mismatch', Abs(outv - v) <= eps);
    end;
  end;
end;

procedure TLibDAIMathTest.TestDecodeDouble;
var
  val: VariableVal;
begin
  AssertTrue(single2DAIFPT(2.5, val));
  AssertEquals(2.5, decodeDouble(val), 1e-5);
  AssertTrue(single2DAIFPT(-0.25, val));
  AssertEquals(-0.25, decodeDouble(val), 1e-5);
end;

procedure TLibDAIMathTest.TestFPTToString;
var
  val: VariableVal;
begin
  AssertTrue(single2DAIFPT(0.0, val));
  AssertEquals('0.0', DAIFPT2string(val));
  AssertTrue(single2DAIFPT(1.0, val));
  AssertEquals('1.0', DAIFPT2string(val));
  AssertTrue(single2DAIFPT(2.5, val));
  AssertEquals('2.5', DAIFPT2string(val));
  AssertTrue(single2DAIFPT(-3.5, val));
  AssertEquals('-3.5', DAIFPT2string(val));
end;

procedure TLibDAIMathTest.TestIntegerConversion;
var
  val: VariableVal;
  i: int32;
begin
  val.i := -12345;
  AssertTrue(DAIINT2int32(val, i));
  AssertEquals(-12345, integer(i));
  val.i := 42;
  AssertTrue(DAIINT2int32(val, i));
  AssertEquals(42, integer(i));
end;

initialization
  RegisterTest(TLibDAIMathTest);
end.
