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
unit testlibgraphfast;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FPImage, fpcunit, testregistry, libTools, libGraph, libGraphFast;

type
  TLibGraphFastTest = class(TTestCase)
  published
    procedure TestDecodeGraph16AndHeightClip;
    procedure TestDecodeGraph16CarryOver;
    procedure TestDecodeGraph4_528WidthClip;
    procedure TestDecodeInvalid;
  end;

implementation

procedure AddWord(var seg: RSegment; var addr: integer; w: integer);
begin
  seg.Data[addr] := (w shr 8) and $FF;
  Dec(addr);
  seg.Data[addr] := w and $FF;
  Dec(addr);
end;

procedure AddByte(var seg: RSegment; var addr: integer; b: integer);
begin
  seg.Data[addr] := byte(b);
  Dec(addr);
end;

function SameColor(const a, b: TFPColor): boolean;
begin
  Result := (a.Red = b.Red) and (a.Green = b.Green) and (a.Blue = b.Blue) and (a.Alpha = b.Alpha);
end;

procedure TLibGraphFastTest.TestDecodeGraph16AndHeightClip;
var
  seg: RSegment;
  img: TFPMemoryImage;
  addr, highAddr, i, col, Lines: integer;
  cw: word;
begin
  Lines := (DAI_SCREEN_LINES + 3) div 4;
  highAddr := Lines * (2 + 44 * 2) + 16;
  Segment_init(seg, highAddr + 1);
  addr := highAddr;
  for i := 1 to Lines do begin
    cw := DAI_encodeControlWord(2, 2, 3, False, False, 0, 0);
    AddWord(seg, addr, cw);
    for col := 1 to 44 do begin
      AddByte(seg, addr, $FF);
      AddByte(seg, addr, $0F);
    end;
  end;
  Segment_slice(seg, addr + 1, highAddr);
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, 8);
  try
    AssertTrue(DAI_decodeFrameBuffer(seg, seg.size - 1, img));
    AssertTrue(SameColor(DAI_PALETTE[0], img.Colors[0, 0]));
    AssertTrue(SameColor(DAI_PALETTE[0], img.Colors[DAI_SCREEN_WIDTH - 1, 0]));
    AssertTrue(SameColor(DAI_PALETTE[0], img.Colors[0, 7]));
  finally
    img.Free;
  end;
end;

procedure TLibGraphFastTest.TestDecodeGraph16CarryOver;
var
  seg: RSegment;
  img: TFPMemoryImage;
  addr, highAddr, i, col, Lines: integer;
  cw: word;
  data1, data2: array[0..3] of integer;
begin
  Lines := (DAI_SCREEN_LINES + 3) div 4;
  highAddr := Lines * (2 + 44 * 2) + 16;
  Segment_init(seg, highAddr + 1);
  addr := highAddr;
  data1[0] := $80; data2[0] := $15; // fg=1, bg=5, first pixel fg
  data1[1] := $00; data2[1] := $00; // all carry (5)
  data1[2] := $0F; data2[2] := $27; // 4 carry pixels, 4 fg=2, then carry=7
  data1[3] := $00; data2[3] := $FF; // all carry (7), ignores data2
  for i := 1 to Lines do begin
    cw := DAI_encodeControlWord(2, 2, 3, False, False, 0, 0);
    AddWord(seg, addr, cw);
    for col := 1 to 44 do begin
      if (col - 1) <= 3 then begin
        AddByte(seg, addr, data1[col - 1]);
        AddByte(seg, addr, data2[col - 1]);
      end
      else begin
        AddByte(seg, addr, $80);
        AddByte(seg, addr, $11);
      end;
    end;
  end;
  Segment_slice(seg, addr + 1, highAddr);
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, 4);
  try
    AssertTrue(DAI_decodeFrameBuffer(seg, seg.size - 1, img));
    AssertTrue(SameColor(DAI_PALETTE[1], img.Colors[0, 0]));
    AssertTrue(SameColor(DAI_PALETTE[5], img.Colors[1, 0]));
    AssertTrue(SameColor(DAI_PALETTE[5], img.Colors[8, 0]));
    AssertTrue(SameColor(DAI_PALETTE[5], img.Colors[16, 0]));
    AssertTrue(SameColor(DAI_PALETTE[2], img.Colors[20, 0]));
    AssertTrue(SameColor(DAI_PALETTE[7], img.Colors[24, 0]));
    AssertTrue(SameColor(DAI_PALETTE[7], img.Colors[31, 0]));
    AssertTrue(SameColor(DAI_PALETTE[1], img.Colors[32, 0]));
  finally
    img.Free;
  end;
end;

procedure TLibGraphFastTest.TestDecodeGraph4_528WidthClip;
var
  seg: RSegment;
  img: TFPMemoryImage;
  addr, highAddr, i, col, Lines: integer;
  cw: word;
begin
  Lines := (DAI_SCREEN_LINES + 15) div 16;
  highAddr := Lines * (2 + 66 * 2) + 16;
  Segment_init(seg, highAddr + 1);
  addr := highAddr;
  for i := 1 to Lines do begin
    cw := DAI_encodeControlWord(3, 0, 15, False, False, 0, 0);
    AddWord(seg, addr, cw);
    for col := 1 to 66 do begin
      AddByte(seg, addr, $FF);
      AddByte(seg, addr, $00);
    end;
  end;
  Segment_slice(seg, addr + 1, highAddr);
  DAI_COLORREG[0] := 0;
  DAI_COLORREG[1] := 1;
  DAI_COLORREG[2] := 2;
  DAI_COLORREG[3] := 3;
  img := TFPMemoryImage.Create(100, 5);
  try
    AssertTrue(DAI_decodeFrameBuffer(seg, seg.size - 1, img));
    AssertTrue(SameColor(DAI_PALETTE[2], img.Colors[0, 0]));
  finally
    img.Free;
  end;
end;

procedure TLibGraphFastTest.TestDecodeInvalid;
var
  seg: RSegment;
  img: TFPMemoryImage;
begin
  Segment_init(seg, 0);
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    AssertFalse(DAI_decodeFrameBuffer(seg, 0, img));
  finally
    img.Free;
  end;
end;

initialization
  RegisterTest(TLibGraphFastTest);
end.
