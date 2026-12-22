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
unit testlibbasic;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, libTools, libBASIC;

type
  TLibBASICTest = class(TTestCase)
  private
    function Encode(const Lines: array of string; out codeSeg, dataSeg: RSegment): integer;
    function Decode(const codeSeg, dataSeg: RSegment): string;
  published
    procedure TestLineAndProgramFormat;
    procedure TestSymbolTableAndOffsets;
    procedure TestConstantTags;
    procedure TestExpressions;
    procedure TestStatementsRoundTrip;
    procedure TestCommentsAndBlankLines;
    procedure TestHexAndFloatConstants;
    procedure TestErrors;
    procedure TestDecodeInvalid;
  end;

implementation

function TLibBASICTest.Encode(const Lines: array of string; out codeSeg, dataSeg: RSegment): integer;
var
  src: TStringList;
  i: integer;
begin
  src := TStringList.Create;
  try
    for i := Low(Lines) to High(Lines) do begin
      src.Add(Lines[i]);
    end;
    Result := BASIC_encode(src, codeSeg, dataSeg);
  finally
    src.Free;
  end;
end;

function TLibBASICTest.Decode(const codeSeg, dataSeg: RSegment): string;
var
  out1: TStringList;
  outS: TStrings;
  res: integer;
begin
  out1 := TStringList.Create;
  try
    outS := out1;
    res := BASIC_decode(codeSeg, dataSeg, outS);
    AssertEquals('BASIC_decode failed', R_OK, res);
    Result := out1.Text;
  finally
    out1.Free;
  end;
end;

procedure TLibBASICTest.TestLineAndProgramFormat;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  outText: string;
  src: TStringList;
begin
  res := Encode(['10 PRINT "HELLO",1+2'], codeSeg, dataSeg);
  AssertEquals(R_OK, res);
  AssertTrue(codeSeg.size > 2);
  AssertEquals(Length(codeSeg.Data), integer(codeSeg.size));
  AssertEquals(Length(dataSeg.Data), integer(dataSeg.size));
  AssertEquals(integer(codeSeg.size) - 2, integer(codeSeg.Data[0]));
  AssertEquals($00, integer(codeSeg.Data[1]));
  AssertEquals($0A, integer(codeSeg.Data[2]));
  AssertEquals($AD, integer(codeSeg.Data[3]));
  AssertEquals(0, integer(codeSeg.Data[High(codeSeg.Data)]));
  AssertEquals(0, integer(dataSeg.Data[High(dataSeg.Data)]));

  outText := Decode(codeSeg, dataSeg);
  AssertTrue(Pos('PRINT "HELLO",1.0+2.0', outText) > 0);

  // Decoded text must be encodable again.
  src := TStringList.Create;
  try
    src.Text := outText;
    res := BASIC_encode(src, codeSeg, dataSeg);
    AssertEquals(R_OK, res);
    Decode(codeSeg, dataSeg);
  finally
    src.Free;
  end;
end;

procedure TLibBASICTest.TestSymbolTableAndOffsets;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  outText: string;
  src: TStringList;
begin
  res := Encode(['10 A=1', '20 B%=A', '30 C$="X"', '40 DIM D(3)'], codeSeg, dataSeg);
  AssertEquals(R_OK, res);
  // First symbol table entry: name length 1, type FPT, name 'A', value length 4.
  AssertTrue(dataSeg.size > 1);
  AssertEquals($01, integer(dataSeg.Data[0]));
  AssertEquals(Ord('A'), integer(dataSeg.Data[1]));
  AssertEquals(4, integer(dataSeg.Data[2]));
  AssertEquals(0, integer(dataSeg.Data[High(dataSeg.Data)]));

  outText := Decode(codeSeg, dataSeg);
  AssertTrue(Pos('A!', outText) > 0);
  AssertTrue(Pos('B%', outText) > 0);
  AssertTrue(Pos('C$', outText) > 0);
  AssertTrue(Pos('D!()', outText) > 0);

  src := TStringList.Create;
  try
    src.Text := outText;
    res := BASIC_encode(src, codeSeg, dataSeg);
    AssertEquals(R_OK, res);
    Decode(codeSeg, dataSeg);
  finally
    src.Free;
  end;
end;

procedure TLibBASICTest.TestConstantTags;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  outText: string;
  seen10, seen14, seen15: boolean;
  i: integer;
begin
  res := Encode(['10 A%=42', '20 PRINT #FF', '30 PRINT 1.5'], codeSeg, dataSeg);
  AssertEquals(R_OK, res);
  seen10 := False;
  seen14 := False;
  seen15 := False;
  for i := 0 to High(codeSeg.Data) do begin
    if codeSeg.Data[i] = $10 then begin
      seen10 := True;
    end;
    if codeSeg.Data[i] = $14 then begin
      seen14 := True;
    end;
    if codeSeg.Data[i] = $15 then begin
      seen15 := True;
    end;
  end;
  AssertTrue(seen10);
  AssertTrue(seen14);
  AssertTrue(seen15);

  outText := Decode(codeSeg, dataSeg);
  AssertTrue(Pos('A%=42', outText) > 0);
  AssertTrue(Pos('#FF', outText) > 0);
  AssertTrue(Pos('1.5', outText) > 0);
end;

procedure TLibBASICTest.TestExpressions;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  outText: string;
begin
  res := Encode(['10 LET A=1+2*3', '20 LET B=(1+2)*3', '30 LET C$="A"+"B"', '40 LET D%=5 MOD 2', '50 LET E%=1 IAND 3'], codeSeg, dataSeg);
  AssertEquals(R_OK, res);
  outText := Decode(codeSeg, dataSeg);
  AssertTrue(Pos('LET A=1.0+2.0*3.0', outText) > 0);
  AssertTrue(Pos('LET B=(1.0+2.0)*3.0', outText) > 0);
  AssertTrue(Pos('LET C$="A"+"B"', outText) > 0);
  AssertTrue(Pos('LET D%=5 MOD 2', outText) > 0);
  AssertTrue(Pos('LET E%=1 IAND 3', outText) > 0);
end;

procedure TLibBASICTest.TestStatementsRoundTrip;
const
  Lines: array[0..38] of string = (
    '10 INPUT A,B%,C$',
    '20 INPUT "PROMPT";A',
    '30 PRINT',
    '40 PRINT "A";A;',
    '50 WAIT 1,2',
    '60 WAIT TIME 10',
    '70 WAIT MEM 100,5',
    '80 SOUND OFF',
    '90 SOUND 1 OFF',
    '100 NOISE 2 3',
    '110 ENVELOPE 1 2,3;4,5;6',
    '120 MODE 3A',
    '130 DOT 1,2 3',
    '140 DRAW 1,2 3,4 5',
    '150 FILL 1,2 3,4 5',
    '160 COLORT 1 2 3 4',
    '170 COLORG 5 6 7 8',
    '180 CLEAR 0',
    '190 TALK 1',
    '200 FOR I=1 TO 10 STEP 2',
    '210 NEXT I',
    '220 IF A=1 THEN B=2',
    '230 IF A=1 GOTO 100',
    '240 IF A=1 THEN 100',
    '250 ON A GOTO 10,20,30',
    '260 ON A GOSUB 100,200',
    '270 GOTO 100',
    '280 GOSUB 200',
    '290 RUN 100',
    '300 LIST 10-20',
    '310 SAVE "NAME"',
    '320 LOAD "NAME"',
    '330 SAVEA A,"NAME"',
    '340 LOADA A',
    '350 CALLM 100,A',
    '360 DIM X(10)',
    '370 READ A,B%',
    '380 DATA 1,2,HELLO',
    '390 REM COMMENT: WITH COLON'
    );
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  outText: string;
  src: TStringList;
begin
  res := Encode(Lines, codeSeg, dataSeg);
  AssertEquals(R_OK, res);
  outText := Decode(codeSeg, dataSeg);
  AssertTrue(Pos('INPUT A,B%,C$', outText) > 0);
  AssertTrue(Pos('INPUT "PROMPT";A', outText) > 0);
  AssertTrue(Pos('PRINT "A";A;', outText) > 0);
  AssertTrue(Pos('WAIT 1,2', outText) > 0);
  AssertTrue(Pos('WAIT TIME 10', outText) > 0);
  AssertTrue(Pos('WAIT MEM 100,5', outText) > 0);
  AssertTrue(Pos('SOUND OFF', outText) > 0);
  AssertTrue(Pos('SOUND 1 OFF', outText) > 0);
  AssertTrue(Pos('NOISE 2 3', outText) > 0);
  AssertTrue(Pos('ENVELOPE 1 2,3;4,5;6', outText) > 0);
  AssertTrue(Pos('MODE 3A', outText) > 0);
  AssertTrue(Pos('DOT 1,2 3', outText) > 0);
  AssertTrue(Pos('DRAW 1,2 3,4 5', outText) > 0);
  AssertTrue(Pos('FILL 1,2 3,4 5', outText) > 0);
  AssertTrue(Pos('COLORT 1 2 3 4', outText) > 0);
  AssertTrue(Pos('COLORG 5 6 7 8', outText) > 0);
  AssertTrue(Pos('CLEAR 0', outText) > 0);
  AssertTrue(Pos('TALK 1', outText) > 0);
  AssertTrue(Pos('FOR I=1.0 TO 10.0 STEP 2.0', outText) > 0);
  AssertTrue(Pos('NEXT I', outText) > 0);
  AssertTrue(Pos('IF A=1.0 THEN B=2.0', outText) > 0);
  AssertTrue(Pos('IF A=1.0 GOTO 100', outText) > 0);
  AssertTrue(Pos('IF A=1.0 THEN 100', outText) > 0);
  AssertTrue(Pos('ON A GOTO 10,20,30', outText) > 0);
  AssertTrue(Pos('ON A GOSUB 100,200', outText) > 0);
  AssertTrue(Pos('GOTO 100', outText) > 0);
  AssertTrue(Pos('GOSUB 200', outText) > 0);
  AssertTrue(Pos('RUN 100', outText) > 0);
  AssertTrue(Pos('LIST 10-20', outText) > 0);
  AssertTrue(Pos('SAVE "NAME"', outText) > 0);
  AssertTrue(Pos('LOAD "NAME"', outText) > 0);
  AssertTrue(Pos('SAVEA A "NAME"', outText) > 0);
  AssertTrue(Pos('LOADA A', outText) > 0);
  AssertTrue(Pos('CALLM 100,A', outText) > 0);
  AssertTrue(Pos('DIM X(10.0)', outText) > 0);
  AssertTrue(Pos('READ A,B%', outText) > 0);
  AssertTrue(Pos('DATA 1,2,HELLO', outText) > 0);
  AssertTrue(Pos('REM COMMENT: WITH COLON', outText) > 0);

  src := TStringList.Create;
  try
    src.Text := outText;
    res := BASIC_encode(src, codeSeg, dataSeg);
    AssertEquals(R_OK, res);
    Decode(codeSeg, dataSeg);
  finally
    src.Free;
  end;
end;

procedure TLibBASICTest.TestCommentsAndBlankLines;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  src: TStringList;
  out1: TStringList;
  outS: TStrings;
begin
  src := TStringList.Create;
  out1 := TStringList.Create;
  try
    src.Add('; comment');
    src.Add('');
    src.Add('10 PRINT 1');
    src.Add('   ');
    src.Add('; trailing comment');
    res := BASIC_encode(src, codeSeg, dataSeg);
    AssertEquals(R_OK, res);
    outS := out1;
    res := BASIC_decode(codeSeg, dataSeg, outS);
    AssertEquals(R_OK, res);
    AssertTrue(Pos('PRINT 1.0', out1.Text) > 0);
  finally
    out1.Free;
    src.Free;
  end;
end;

procedure TLibBASICTest.TestHexAndFloatConstants;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  outText: string;
begin
  res := Encode(['10 PRINT #ff,#FFFFFFFF,1E3,1.25E-2'], codeSeg, dataSeg);
  AssertEquals(R_OK, res);
  outText := Decode(codeSeg, dataSeg);
  AssertTrue(Pos('#FF', outText) > 0);
  AssertTrue(Pos('#FFFFFFFF', outText) > 0);
  AssertTrue(Pos('1000.0', outText) > 0);
  AssertTrue(Pos('1.25E-2', outText) > 0);
end;

procedure TLibBASICTest.TestErrors;
var
  codeSeg, dataSeg: RSegment;
  res: integer;
  longLine: string;
  i: integer;
begin
  res := Encode(['10 PRINT &'], codeSeg, dataSeg);
  AssertEquals(R_SYNTAXERROR, res);
  AssertTrue(encodeError <> '');

  res := Encode(['0 PRINT 1'], codeSeg, dataSeg);
  AssertEquals(R_OUTOFRANGE, res);

  res := Encode(['10 PRINT A>B'], codeSeg, dataSeg);
  AssertEquals(R_TYPEMISMATCH, res);

  res := Encode(['10 IF A THEN END'], codeSeg, dataSeg);
  AssertEquals(R_TYPEMISMATCH, res);

  longLine := '10 ';
  for i := 1 to 30 do begin
    longLine := longLine + 'PRINT 1:';
  end;
  SetLength(longLine, Length(longLine) - 1);
  res := Encode([longLine], codeSeg, dataSeg);
  AssertEquals(R_OUTOFRANGE, res);
end;

procedure TLibBASICTest.TestDecodeInvalid;
var
  codeSeg, dataSeg: RSegment;
  out1: TStringList;
  outS: TStrings;
begin
  out1 := TStringList.Create;
  try
    outS := out1;
    Segment_init(codeSeg, 0);
    Segment_init(dataSeg, 1);
    dataSeg.Data[0] := 0;
    AssertEquals(R_INVALIDPROG, BASIC_decode(codeSeg, dataSeg, outS));

    Segment_init(codeSeg, 1);
    codeSeg.Data[0] := 0;
    Segment_init(dataSeg, 0);
    AssertEquals(R_INVALIDPROG, BASIC_decode(codeSeg, dataSeg, outS));
  finally
    out1.Free;
  end;
end;

initialization
  RegisterTest(TLibBASICTest);
end.
