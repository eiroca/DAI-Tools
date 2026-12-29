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
unit testlibgraphframe;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, FPImage, fpcunit, testregistry, libTools, libGraph, libGraphFrame;

type
  TLibGraphFrameTest = class(TTestCase)
  published
    procedure TestCreateFrame;
    procedure TestCreateFrameOpt;
    procedure TestCreateFrameOptResolutionReduction;
    procedure TestCreateFrameFirstBlockNoCarry;
    procedure TestCreateFrameCarryOver;
    procedure TestCreateFrameOptCarryOver;
  end;

implementation

procedure FillTestImage(C: TFPCustomImage);
var
  x, y: integer;
begin
  for y := 0 to C.Height - 1 do begin
    for x := 0 to C.Width - 1 do begin
      if ((x div 16) + (y div 16)) and 1 = 0 then begin
        C.Colors[x, y] := DAI_PALETTE[0];
      end
      else begin
        C.Colors[x, y] := DAI_PALETTE[15];
      end;
    end;
  end;
end;

procedure TLibGraphFrameTest.TestCreateFrame;
var
  img: TFPMemoryImage;
  seg: RSegment;
  fbi: RFrameBufferInfo;
begin
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    FillTestImage(img);
    Segment_init(seg, 0);
    AssertTrue(DAI_createFrame(seg, img));
    AssertTrue(seg.size > 0);
    AssertTrue(seg.size <= $C000);
    AssertTrue(DAI_infoFrameBuffer(seg, seg.size - 1, fbi));
    AssertTrue(fbi.numCW > 0);
  finally
    img.Free;
  end;
end;

procedure TLibGraphFrameTest.TestCreateFrameOpt;
var
  img: TFPMemoryImage;
  seg: RSegment;
  fbi: RFrameBufferInfo;
begin
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    FillTestImage(img);
    Segment_init(seg, 0);
    AssertTrue(DAI_createFrameOpt(seg, img));
    AssertTrue(seg.size > 0);
    AssertTrue(seg.size <= $C000);
    AssertTrue(DAI_infoFrameBuffer(seg, seg.size - 1, fbi));
    AssertTrue(fbi.numCW > 0);
  finally
    img.Free;
  end;
end;

procedure TLibGraphFrameTest.TestCreateFrameFirstBlockNoCarry;
var
  img: TFPMemoryImage;
  seg: RSegment;
  x, y: integer;
begin
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    for y := 0 to DAI_SCREEN_LINES - 1 do begin
      for x := 0 to DAI_SCREEN_WIDTH - 1 do begin
        img.Colors[x, y] := DAI_PALETTE[5];
      end;
    end;
    for x := 0 to 6 do begin
      img.Colors[x, 0] := DAI_PALETTE[3];
    end;
    Segment_init(seg, 0);
    AssertTrue(DAI_createFrame(seg, img));
    // First field of the first line must start with a foreground bit; it cannot
    // rely on a carried background colour at the beginning of a line.
    AssertTrue((seg.Data[seg.size - 3] and $80) <> 0);
  finally
    img.Free;
  end;
end;

procedure FillCarryTestImage(C: TFPCustomImage);
const
  PREFIX_COLOR = 5;
  FG_COLOR = 10;
  BG_COLOR = 3;
  Block3Col: array[0..7] of integer = (PREFIX_COLOR, FG_COLOR, FG_COLOR, FG_COLOR, BG_COLOR, BG_COLOR, BG_COLOR, BG_COLOR);
var
  x, y, blk: integer;
begin
  for y := 0 to C.Height - 1 do begin
    for x := 0 to C.Width - 1 do begin
      blk := x div 8;
      if (blk mod 2) = 0 then begin
        C.Colors[x, y] := DAI_PALETTE[PREFIX_COLOR];
      end
      else begin
        C.Colors[x, y] := DAI_PALETTE[Block3Col[x mod 8]];
      end;
    end;
  end;
end;

procedure DecodeCarryFrame(var seg: RSegment; const C: TFPCustomImage);
var
  curAddr, curLin, rows: integer;
  CW: ControlWord;
  masks, cols: array[0..43] of integer;
  xl, yl, xc, i, k, s, y, posX: integer;
  data1, data2, carry, fg, bg, first, colIdx, bit: integer;
begin
  curAddr := seg.size - 1;
  curLin := 0;
  rows := DAI_SCREEN_LINES;
  while (curLin < rows) do begin
    CW := DAI_decodeControlWord(seg, curAddr);
    xl := RES_PXL[CW.resolution];
    yl := CW.line_pxlHei;
    xc := CW.line_colCnt;
    if CW.unit_color then begin
      data1 := seg.Data[curAddr];
      Dec(curAddr);
      data2 := seg.Data[curAddr];
      Dec(curAddr);
      for i := 0 to xc - 1 do begin
        masks[i] := data1;
        cols[i] := data2;
      end;
    end
    else begin
      for i := 0 to xc - 1 do begin
        masks[i] := seg.Data[curAddr];
        Dec(curAddr);
        cols[i] := seg.Data[curAddr];
        Dec(curAddr);
      end;
    end;
    carry := cols[0] and $0F;
    for i := 0 to xc - 1 do begin
      data1 := masks[i];
      data2 := cols[i];
      fg := (data2 shr 4) and $0F;
      bg := data2 and $0F;
      first := -1;
      if (data1 <> 0) then begin
        for k := 0 to 7 do begin
          if (((data1 shr (7 - k)) and 1) <> 0) then begin
            first := k;
            break;
          end;
        end;
      end;
      for k := 0 to 7 do begin
        if (first < 0) or (k < first) then begin
          colIdx := carry;
        end
        else begin
          bit := (data1 shr (7 - k)) and 1;
          if (k = first) or (bit <> 0) then begin
            colIdx := fg;
          end
          else begin
            colIdx := bg;
          end;
        end;
        posX := (i * 8 + k) * xl;
        for y := 0 to yl - 1 do begin
          if ((curLin + y) < rows) then begin
            for s := 0 to xl - 1 do begin
              if ((posX + s) < C.Width) then begin
                C.Colors[posX + s, curLin + y] := DAI_PALETTE[colIdx];
              end;
            end;
          end;
        end;
      end;
      if (first >= 0) then begin
        carry := bg;
      end;
    end;
    Inc(curLin, yl);
  end;
end;

function SameImage(const A, B: TFPCustomImage): boolean;
var
  x, y: integer;
  ca, cb: TFPColor;
begin
  Result := False;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then begin
    exit;
  end;
  for y := 0 to A.Height - 1 do begin
    for x := 0 to A.Width - 1 do begin
      ca := A.Colors[x, y];
      cb := B.Colors[x, y];
      if (ca.Red <> cb.Red) or (ca.Green <> cb.Green) or (ca.Blue <> cb.Blue) or (ca.Alpha <> cb.Alpha) then begin
        exit;
      end;
    end;
  end;
  Result := True;
end;

procedure TLibGraphFrameTest.TestCreateFrameOptResolutionReduction;
var
  img, decoded: TFPMemoryImage;
  seg: RSegment;
  x, y: integer;
begin
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  decoded := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    // Eight-pixel solid color blocks; reducing to 88 columns would put four
    // different colors into one 16-color field and lose colors.
    for y := 0 to DAI_SCREEN_LINES - 1 do begin
      for x := 0 to DAI_SCREEN_WIDTH - 1 do begin
        img.Colors[x, y] := DAI_PALETTE[(x div 8) mod 4];
      end;
    end;
    Segment_init(seg, 0);
    AssertTrue(DAI_createFrameOpt(seg, img));
    DecodeCarryFrame(seg, decoded);
    AssertTrue('Decoded optimized frame differs from source image', SameImage(img, decoded));
  finally
    decoded.Free;
    img.Free;
  end;
end;

procedure TLibGraphFrameTest.TestCreateFrameCarryOver;
var
  img, decoded: TFPMemoryImage;
  seg: RSegment;
begin
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  decoded := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    FillCarryTestImage(img);
    Segment_init(seg, 0);
    AssertTrue(DAI_createFrame(seg, img));
    DecodeCarryFrame(seg, decoded);
    AssertTrue('Decoded frame differs from source image', SameImage(img, decoded));
  finally
    decoded.Free;
    img.Free;
  end;
end;

procedure TLibGraphFrameTest.TestCreateFrameOptCarryOver;
var
  img, decoded: TFPMemoryImage;
  seg: RSegment;
begin
  img := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  decoded := TFPMemoryImage.Create(DAI_SCREEN_WIDTH, DAI_SCREEN_LINES);
  try
    FillCarryTestImage(img);
    Segment_init(seg, 0);
    AssertTrue(DAI_createFrameOpt(seg, img));
    DecodeCarryFrame(seg, decoded);
    AssertTrue('Decoded frame differs from source image', SameImage(img, decoded));
  finally
    decoded.Free;
    img.Free;
  end;
end;

initialization
  RegisterTest(TLibGraphFrameTest);
end.
