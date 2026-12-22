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
unit testlibaudio;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libAudio;

type
  TLibAudioTest = class(TTestCase)
  published
    procedure TestAudioAppendAndTrunc;
    procedure TestAudioSaveLoadRoundTrip;
    procedure TestAudioLoadInvalid;
  end;

implementation

uses
  testhelpers;

procedure TLibAudioTest.TestAudioAppendAndTrunc;
var
  w: RAudio;
begin
  Audio_Init(w);
  AssertEquals(0, w.len);
  AssertEquals(0, w.durTot);

  Audio_Append(w, False, 10);
  AssertEquals(1, w.len);
  AssertEquals(10, w.durTot);
  AssertFalse(w.bit[0]);
  AssertEquals(10, w.dur[0]);

  // Same value must be merged into the previous segment.
  Audio_Append(w, False, 5);
  AssertEquals(1, w.len);
  AssertEquals(15, w.durTot);
  AssertEquals(15, w.dur[0]);

  Audio_Append(w, True, 3);
  AssertEquals(2, w.len);
  AssertEquals(18, w.durTot);
  AssertTrue(w.bit[1]);
  AssertEquals(3, w.dur[1]);

  // Truncate capacity arrays to logical length.
  Audio_Trunc(w);
  AssertEquals(w.len, Length(w.bit));
  AssertEquals(w.len, Length(w.dur));
end;

procedure TLibAudioTest.TestAudioSaveLoadRoundTrip;
var
  w, loaded: RAudio;
  path: string;
begin
  path := TempPath('.wav');
  try
    Audio_Init(w);
    Audio_Append(w, False, 2);
    Audio_Append(w, True, 3);
    Audio_Append(w, False, 1);
    Audio_Trunc(w);
    AssertTrue(Audio_Save(w, path));
    AssertTrue(FileExists(path));

    Audio_Init(loaded);
    AssertTrue(Audio_Load(path, loaded));
    AssertEquals(3, loaded.len);
    AssertEquals(6, loaded.durTot);
    AssertFalse(loaded.bit[0]);
    AssertTrue(loaded.bit[1]);
    AssertFalse(loaded.bit[2]);
    AssertEquals(2, loaded.dur[0]);
    AssertEquals(3, loaded.dur[1]);
    AssertEquals(1, loaded.dur[2]);
  finally
    RemoveTempFile(path);
  end;
end;

procedure TLibAudioTest.TestAudioLoadInvalid;
var
  loaded: RAudio;
  path: string;
  fs: TFileStream;
  Data: array[0..7] of char = 'NOTAUIDX';
begin
  path := TempPath('.wav');
  try
    fs := TFileStream.Create(path, fmCreate);
    try
      fs.WriteBuffer(Data, SizeOf(Data));
    finally
      fs.Free;
    end;
    Audio_Init(loaded);
    AssertFalse(Audio_Load(path, loaded));
    AssertEquals(0, loaded.len);
    AssertEquals(0, loaded.durTot);
  finally
    RemoveTempFile(path);
  end;
end;

initialization
  RegisterTest(TLibAudioTest);
end.
