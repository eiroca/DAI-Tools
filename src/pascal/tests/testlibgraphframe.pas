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

initialization
  RegisterTest(TLibGraphFrameTest);
end.
