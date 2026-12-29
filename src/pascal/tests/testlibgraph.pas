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
unit testlibgraph;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libTools, libGraph;

type
  TLibGraphTest = class(TTestCase)
  published
    procedure TestControlWordEncodeDecode;
    procedure TestInitFont;
    procedure TestTextFrameBufferRoundTrip;
    procedure TestInfoFrameBufferColorDepth;
    procedure TestColorTokens;
    procedure TestTextFrameBufferInvalid;
  end;

implementation

uses
  testhelpers;

procedure TLibGraphTest.TestControlWordEncodeDecode;
var
  seg: RSegment;
  cw: ControlWord;
  curAddr: integer;
  w: word;
begin
  // mode=2, resolution=2, repLines=5, enable_change=true,
  // unit_color=true, color_reg=1, color_sel=7
  w := DAI_encodeControlWord(2, 2, 5, True, True, 1, 7);
  AssertEquals($A597, integer(w));
  Segment_init(seg, 2);
  seg.Data[0] := w and $FF;
  seg.Data[1] := (w shr 8) and $FF;
  curAddr := 1;
  cw := DAI_decodeControlWord(seg, curAddr);
  AssertEquals(-1, curAddr);
  AssertEquals(2, cw.resolution);
  AssertEquals(2, cw.mode);
  AssertEquals(5, cw.repLines);
  AssertTrue(cw.enable_change);
  AssertTrue(cw.unit_color);
  AssertEquals(1, cw.color_reg);
  AssertEquals(7, cw.color_sel);
  AssertEquals(7, DAI_COLORREG[1]);
  AssertEquals(352, cw.line_width);
  AssertEquals(6, cw.line_pxlHei);
  AssertEquals(2, cw.data_size);

  // Complex color mode with enable_change disabled.
  w := DAI_encodeControlWord(3, 0, 1, False, False, 2, 3);
  seg.Data[0] := w and $FF;
  seg.Data[1] := (w shr 8) and $FF;
  curAddr := 1;
  cw := DAI_decodeControlWord(seg, curAddr);
  AssertEquals(3, cw.resolution);
  AssertEquals(0, cw.mode);
  AssertEquals(1, cw.repLines);
  AssertFalse(cw.enable_change);
  AssertFalse(cw.unit_color);
  AssertEquals(2, cw.color_reg);
  AssertEquals(3, cw.color_sel);
  AssertEquals(528, cw.line_width);
  AssertEquals(132, cw.data_size);
end;

procedure TLibGraphTest.TestInitFont;
var
  path: string;
  fs: TFileStream;
  buf: array[0..FONTCHAR_SIZE - 1] of byte;
  i: integer;
begin
  path := TempPath('.bin');
  try
    for i := 0 to FONTCHAR_SIZE - 1 do begin
      buf[i] := byte(i and $FF);
    end;
    fs := TFileStream.Create(path, fmCreate);
    try
      fs.WriteBuffer(buf, SizeOf(buf));
    finally
      fs.Free;
    end;
    AssertTrue(DAI_initFont(path));
    AssertEquals(0, integer(FONT[0]));
    AssertEquals($80, integer(FONT[128]));
    AssertEquals($FF, integer(FONT[FONTCHAR_SIZE - 1]));

    // Wrong size must be rejected.
    fs := TFileStream.Create(path, fmCreate);
    try
      fs.WriteBuffer(buf, 10);
    finally
      fs.Free;
    end;
    AssertFalse(DAI_initFont(path));
  finally
    RemoveTempFile(path);
  end;
end;

procedure TLibGraphTest.TestTextFrameBufferRoundTrip;
var
  src, outLines: TStringList;
  seg: RSegment;
  msg, outText: string;
  i: integer;
  fbi: RFrameBufferInfo;
begin
  src := TStringList.Create;
  outLines := TStringList.Create;
  try
    for i := 1 to 19 do begin
      src.Add('[P:1,2,3,4] 352x16 F4 $1234');
    end;
    AssertTrue(DAI_TextToFrameBuffer(src, seg, msg));
    AssertEquals('', msg);
    AssertTrue(seg.size > 0);
    AssertTrue(DAI_infoFrameBuffer(seg, seg.size - 1, fbi));
    AssertTrue(fbi.numCW > 0);
    AssertTrue(DAI_FrameBufferToText(seg, seg.size - 1, outLines));
    AssertEquals(19, outLines.Count);
    outText := outLines.Text;
    AssertTrue(Pos('[P:1,2,3,4]', outText) > 0);
    AssertTrue(Pos('352x16 F4', outText) > 0);
    AssertTrue(Pos('$', outText) > 0);
  finally
    outLines.Free;
    src.Free;
  end;
end;

procedure TLibGraphTest.TestInfoFrameBufferColorDepth;
var
  src: TStringList;
  seg: RSegment;
  msg, line: string;
  fbi: RFrameBufferInfo;
  i, j: integer;
begin
  src := TStringList.Create;
  try
    line := '528x16 G';
    for j := 1 to 66 do begin
      line := line + ' $0000';
    end;
    for i := 1 to 13 do begin
      src.Add(line);
    end;
    AssertTrue(DAI_TextToFrameBuffer(src, seg, msg));
    AssertEquals('', msg);
    AssertTrue(DAI_infoFrameBuffer(seg, seg.size - 1, fbi));
    AssertTrue(fbi.stat[mGraph].col_16);
    AssertFalse(fbi.stat[mGraph].col_04);
  finally
    src.Free;
  end;
end;

procedure TLibGraphTest.TestColorTokens;
var
  src: TStringList;
  seg: RSegment;
  msg: string;
  cw: ControlWord;
  curAddr: integer;
begin
  src := TStringList.Create;
  try
    src.Add('[P:1,2,3,4] 352x1 F4 P1=5 $ABCD');
    AssertTrue(DAI_TextToFrameBuffer(src, seg, msg));
    AssertEquals('', msg);
    AssertEquals(1, DAI_COLORREG[0]);
    AssertEquals(5, DAI_COLORREG[1]);
    AssertEquals(3, DAI_COLORREG[2]);
    AssertEquals(4, DAI_COLORREG[3]);
    curAddr := seg.size - 1;
    cw := DAI_decodeControlWord(seg, curAddr);
    AssertEquals(2, cw.resolution);
    AssertEquals(0, cw.mode);
    AssertEquals(0, cw.repLines);
    AssertTrue(cw.enable_change);
    AssertTrue(cw.unit_color);
    AssertEquals(1, cw.color_reg);
    AssertEquals(5, cw.color_sel);
  finally
    src.Free;
  end;
end;

procedure TLibGraphTest.TestTextFrameBufferInvalid;
var
  src: TStringList;
  seg: RSegment;
  msg: string;
begin
  src := TStringList.Create;
  try
    src.Add('123x1 F4 $0000');
    AssertFalse(DAI_TextToFrameBuffer(src, seg, msg));
    AssertTrue(msg <> '');
  finally
    src.Free;
  end;
end;

initialization
  RegisterTest(TLibGraphTest);
end.
