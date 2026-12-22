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
unit testlibimage;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, FPImage, FPWritePNG, fpcunit, testregistry, libGraph, libImage;

type
  TLibImageTest = class(TTestCase)
  private
    function CreateTestImage: string;
  published
    procedure TestPrepareImageResizeOnly;
    procedure TestPrepareImageQuantizeAndDither;
  end;

implementation

uses
  testhelpers;

function TLibImageTest.CreateTestImage: string;
var
  img: TFPMemoryImage;
  writer: TFPWriterPNG;
  x, y: integer;
  col: TFPColor;
begin
  Result := TempPath('.png');
  img := TFPMemoryImage.Create(64, 48);
  try
    for y := 0 to img.Height - 1 do begin
      for x := 0 to img.Width - 1 do begin
        col.Red := (x * 65535) div (img.Width - 1);
        col.Green := (y * 65535) div (img.Height - 1);
        col.Blue := ((x + y) * 65535) div (img.Width + img.Height - 2);
        col.Alpha := $FFFF;
        img.Colors[x, y] := col;
      end;
    end;
    writer := TFPWriterPNG.Create;
    try
      img.SaveToFile(Result, writer);
    finally
      writer.Free;
    end;
  finally
    img.Free;
  end;
end;

procedure TLibImageTest.TestPrepareImageResizeOnly;
var
  path: string;
  img: TFPCustomImage;
begin
  path := CreateTestImage();
  try
    img := prepareImage(path, 0, False);
    try
      AssertNotNull(img);
      AssertEquals(DAI_SCREEN_WIDTH, img.Width);
      AssertEquals(DAI_SCREEN_LINES, img.Height);
    finally
      img.Free;
    end;
  finally
    RemoveTempFile(path);
  end;
end;

procedure TLibImageTest.TestPrepareImageQuantizeAndDither;
var
  path: string;
  img: TFPCustomImage;
begin
  path := CreateTestImage();
  try
    img := prepareImage(path, 16, True);
    try
      AssertNotNull(img);
      AssertEquals(DAI_SCREEN_WIDTH, img.Width);
      AssertEquals(DAI_SCREEN_LINES, img.Height);
    finally
      img.Free;
    end;
  finally
    RemoveTempFile(path);
  end;
end;

initialization
  RegisterTest(TLibImageTest);
end.
