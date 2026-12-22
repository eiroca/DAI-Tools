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
unit testlibtools;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libTools;

type
  TLibToolsTest = class(TTestCase)
  published
    procedure TestSegmentInitAndResize;
    procedure TestSegmentCopyRangeAndSlice;
    procedure TestSegmentXorAndDiff;
    procedure TestSegmentSplit;
    procedure TestSegmentText;
    procedure TestSegmentMetadataPath;
    procedure TestDumpDetectAndDecode;
  end;

implementation

procedure TLibToolsTest.TestSegmentInitAndResize;
var
  seg: RSegment;
begin
  Segment_init(seg, 4);
  AssertEquals(0, integer(seg.addr));
  AssertEquals(4, integer(seg.size));
  AssertEquals(4, Length(seg.Data));
  AssertEquals(0, Length(seg.auxData));
  seg.Data[3] := $5A;
  Segment_resize(seg, 8);
  AssertEquals(8, integer(seg.size));
  AssertEquals(8, Length(seg.Data));
  AssertEquals($5A, integer(seg.Data[3]));
  Segment_resize(seg, 2);
  AssertEquals(2, integer(seg.size));
  AssertEquals(2, Length(seg.Data));
end;

procedure TLibToolsTest.TestSegmentCopyRangeAndSlice;
var
  seg, dst: RSegment;
  i: integer;
begin
  Segment_init(seg, 16);
  for i := 0 to 15 do begin
    seg.Data[i] := i;
  end;
  Segment_copyRange(seg, dst, 4, 6);
  AssertEquals(4, integer(dst.addr));
  AssertEquals(6, integer(dst.size));
  AssertEquals(6, Length(dst.Data));
  for i := 0 to 5 do begin
    AssertEquals(i + 4, integer(dst.Data[i]));
  end;

  Segment_copyRange(seg, dst, 14, 10);
  AssertEquals(14, integer(dst.addr));
  AssertEquals(2, integer(dst.size));
  AssertEquals(14, integer(dst.Data[0]));
  AssertEquals(15, integer(dst.Data[1]));

  Segment_copyRange(seg, dst, 2, 0);
  AssertEquals(2, integer(dst.addr));
  AssertEquals(0, integer(dst.size));
  AssertEquals(0, Length(dst.Data));
end;

procedure TLibToolsTest.TestSegmentXorAndDiff;
var
  a, b, x: RSegment;
  sPos, ePos: integer;
begin
  Segment_init(a, 4);
  Segment_init(b, 4);
  a.Data[0] := 1;
  a.Data[1] := 2;
  a.Data[2] := 3;
  a.Data[3] := 4;
  b.Data[0] := 1;
  b.Data[1] := 0;
  b.Data[2] := 3;
  b.Data[3] := 8;
  Segment_xor(a, b, x);
  AssertEquals(4, integer(x.size));
  AssertEquals(0, integer(x.Data[0]));
  AssertEquals(2, integer(x.Data[1]));
  AssertEquals(0, integer(x.Data[2]));
  AssertEquals(12, integer(x.Data[3]));

  Segment_diff(a, b, sPos, ePos);
  AssertEquals(1, sPos);
  AssertEquals(3, ePos);
end;

procedure TLibToolsTest.TestSegmentSplit;
var
  seg, oddSeg, evenSeg: RSegment;
  i: integer;
begin
  Segment_init(seg, 6);
  for i := 0 to 5 do begin
    seg.Data[i] := i;
  end;
  Segment_split(seg, oddSeg, evenSeg);
  // Address 0 is even: the odd segment contains odd absolute addresses.
  AssertEquals(3, integer(oddSeg.size));
  AssertEquals(3, integer(evenSeg.size));
  AssertEquals(1, integer(oddSeg.Data[0]));
  AssertEquals(3, integer(oddSeg.Data[1]));
  AssertEquals(5, integer(oddSeg.Data[2]));
  AssertEquals(0, integer(evenSeg.Data[0]));
  AssertEquals(2, integer(evenSeg.Data[1]));
  AssertEquals(4, integer(evenSeg.Data[2]));

  Segment_init(seg, 5);
  seg.addr := 1;
  for i := 0 to 4 do begin
    seg.Data[i] := 10 + i;
  end;
  Segment_split(seg, oddSeg, evenSeg);
  AssertEquals(3, integer(oddSeg.size));
  AssertEquals(2, integer(evenSeg.size));
  AssertEquals(10, integer(oddSeg.Data[0]));
  AssertEquals(12, integer(oddSeg.Data[1]));
  AssertEquals(14, integer(oddSeg.Data[2]));
  AssertEquals(11, integer(evenSeg.Data[0]));
  AssertEquals(13, integer(evenSeg.Data[1]));

  Segment_init(seg, 0);
  Segment_split(seg, oddSeg, evenSeg);
  AssertEquals(0, integer(oddSeg.size));
  AssertEquals(0, integer(evenSeg.size));
end;

procedure TLibToolsTest.TestSegmentText;
var
  seg: RSegment;
  L: TStringList;
begin
  L := TStringList.Create;
  try
    Segment_init(seg, 4);
    seg.addr := $1000;
    seg.Data[0] := $A0;
    seg.Data[1] := $B1;
    seg.Data[2] := $C2;
    seg.Data[3] := $D3;
    AssertTrue(Segment_text(seg, L, 'H %.4x %.4x', 'P%.4x:', '%.2x', ' '));
    AssertEquals(2, L.Count);
    AssertEquals('H 1000 1003', L[0]);
    AssertEquals('P1000:A0 B1 C2 D3', L[1]);
    L.Clear;
    Segment_init(seg, 0);
    AssertTrue(Segment_text(seg, L, 'H %.4x %.4x', 'P%.4x:', '%.2x', ' '));
    AssertEquals(0, L.Count);
  finally
    L.Free;
  end;
end;

procedure TLibToolsTest.TestSegmentMetadataPath;
begin
  AssertEquals('metadata.json', Segment_metadataPath('file.bin'));
  AssertEquals('dir' + PathDelim + 'metadata.json', Segment_metadataPath('dir' + PathDelim + 'file.bin'));
  AssertEquals('.' + PathDelim + 'metadata.json', Segment_metadataPath('.' + PathDelim + 'file.bin'));
  AssertEquals(PathDelim + 'metadata.json', Segment_metadataPath(PathDelim + 'file.bin'));
end;

procedure TLibToolsTest.TestDumpDetectAndDecode;
var
  L: TStringList;
  seg: RSegment;
begin
  L := TStringList.Create;
  try
    L.Add('BFF0 00 00 B8 36 00 00 AF 36 00 00 9F 36 00 00 80 36');
    AssertEquals(Ord(dDAI), Ord(Dump_detect(L)));
    AssertTrue(Dump_decode(L, seg));
    AssertEquals($BFF0, integer(seg.addr));
    AssertEquals(16, integer(seg.size));
    AssertEquals($00, integer(seg.Data[0]));
    AssertEquals($00, integer(seg.Data[1]));
    AssertEquals($B8, integer(seg.Data[2]));
    AssertEquals($36, integer(seg.Data[3]));

    L.Clear;
    L.Add('BFF0:  00 B8 36 00 00 AF 36 00 00 9F 36 00 00 80 36 00');
    AssertEquals(Ord(dMAME), Ord(Dump_detect(L)));
    AssertTrue(Dump_decode(L, seg));
    AssertEquals($BFF0, integer(seg.addr));
    AssertEquals(16, integer(seg.size));
    AssertEquals($00, integer(seg.Data[0]));
    AssertEquals($B8, integer(seg.Data[1]));

    L.Clear;
    L.Add('not a dump');
    AssertEquals(Ord(dUnknown), Ord(Dump_detect(L)));
    AssertFalse(Dump_decode(L, seg));
  finally
    L.Free;
  end;
end;

initialization
  RegisterTest(TLibToolsTest);
end.
