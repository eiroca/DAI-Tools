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
unit testlibdai;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libTools, libDAI;

type
  TLibDAITest = class(TTestCase)
  published
    procedure TestBinAndSBinRoundTrip;
    procedure TestDumpRoundTrip;
    procedure TestBASPipeline;
    procedure TestInvalidInputs;
  end;

implementation

uses
  testhelpers;

procedure TLibDAITest.TestBinAndSBinRoundTrip;
var
  seg, loaded: RSegment;
  path: string;
  i: integer;
begin
  Segment_init(seg, 10);
  seg.addr := $1234;
  seg.Name := 'demo';
  for i := 0 to 9 do begin
    seg.Data[i] := i + 1;
  end;

  path := TempPath('.bin');
  try
    AssertTrue(DAI_saveBin(path, seg));
    Segment_init(loaded, 0);
    AssertTrue(DAI_loadBin(path, loaded));
    AssertEquals(0, integer(loaded.addr));
    AssertEquals(10, integer(loaded.size));
    for i := 0 to 9 do begin
      AssertEquals(i + 1, integer(loaded.Data[i]));
    end;
  finally
    RemoveTempFile(path);
  end;

  path := TempPath('.sbin');
  try
    AssertTrue(DAI_saveSBin(path, seg));
    Segment_init(loaded, 0);
    AssertTrue(DAI_loadSBin(path, loaded));
    AssertEquals($1234, integer(loaded.addr));
    AssertEquals(10, integer(loaded.size));
    for i := 0 to 9 do begin
      AssertEquals(i + 1, integer(loaded.Data[i]));
    end;
  finally
    RemoveTempFile(path);
  end;
end;

procedure TLibDAITest.TestDumpRoundTrip;
var
  seg, loaded: RSegment;
  path: string;
  i: integer;
begin
  Segment_init(seg, 6);
  seg.addr := $1000;
  for i := 0 to 5 do begin
    seg.Data[i] := i;
  end;
  path := TempPath('.dump');
  try
    AssertTrue(DAI_saveDump(path, seg));
    Segment_init(loaded, 0);
    AssertTrue(DAI_loadDump(path, loaded));
    AssertEquals($1000, integer(loaded.addr));
    AssertEquals(6, integer(loaded.size));
    for i := 0 to 5 do begin
      AssertEquals(i, integer(loaded.Data[i]));
    end;
  finally
    RemoveTempFile(path);
  end;
end;

procedure TLibDAITest.TestBASPipeline;
var
  basPath, tapPath, decodedPath: string;
  src, outSrc: TStringList;
  seg, raw: RSegment;
begin
  basPath := TempPath('.bas');
  tapPath := TempPath('.tap');
  decodedPath := TempPath('.bas');
  src := TStringList.Create;
  outSrc := TStringList.Create;
  try
    try
      src.Add('10 A=1+2');
      src.Add('20 PRINT A');
      src.SaveToFile(basPath);

      Segment_init(seg, 0);
      seg.Name := 'demo';
      AssertTrue(DAI_loadBAS(basPath, seg));
      AssertEquals('demo', seg.Name);
      AssertTrue(seg.size > 0);
      AssertTrue(Length(seg.auxData) > 1);
      AssertEquals(0, integer(seg.auxData[High(seg.auxData)]));

      AssertTrue(DAI_saveDAIbas(tapPath, seg));
      AssertTrue(FileExists(tapPath));

      Segment_init(raw, 0);
      AssertTrue(DAI_loadBin(tapPath, raw));
      AssertTrue(DAI_saveBAS(decodedPath, raw));
      outSrc.LoadFromFile(decodedPath);
      AssertTrue(Pos('A=1.0+2.0', outSrc.Text) > 0);
      AssertTrue(Pos('PRINT A', outSrc.Text) > 0);
    finally
      RemoveTempFile(basPath);
      RemoveTempFile(tapPath);
      RemoveTempFile(decodedPath);
    end;
  finally
    outSrc.Free;
    src.Free;
  end;
end;

procedure TLibDAITest.TestInvalidInputs;
var
  seg: RSegment;
  missing: string;
begin
  missing := TempPath('.doesnotexist');
  RemoveTempFile(missing);
  Segment_init(seg, 0);
  AssertFalse(DAI_loadBin(missing, seg));
  AssertTrue(DAI_lastError <> '');
  Segment_init(seg, 0);
  AssertFalse(DAI_loadDAI(missing, seg));
  AssertTrue(DAI_lastError <> '');

  Segment_init(seg, 0);
  AssertFalse(DAI_saveBin(missing, seg));
  AssertTrue(DAI_lastError <> '');
end;

initialization
  RegisterTest(TLibDAITest);
end.
