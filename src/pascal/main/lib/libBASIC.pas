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
unit libBASIC;

{$mode objfpc}{$H+}

interface

uses
  libTools,
  libDAIMath,
  Classes, SysUtils;

const
  BASIC_TAPEHEADER = $30;

const
  R_OK = 0;
  // Decoding Errors
  R_INVALIDPROG = -1; // Invalid Program
  R_INVALIDLINE = -2; // Invalid Line
  // Parsing Errors
  R_SYNTAXERROR = 1;
  R_OUTOFRANGE = 2;
  R_INVALIDCOMMAND = 3;
  R_IMMEDIATEONLY = 4;
  R_TYPEMISMATCH = 5;

const
  ENCODE_ERRORS: array[1..5] of string = (
    'SYNTAX ERROR',
    'OUT OF RANGE',
    'INVALID COMMAND',
    'IMMEDIATE COMMAND NOT ALLOWED',
    'TYPE MISMATCH'
    );

type
  RBasicSettings = record

    SEP_SPACE: string;
    SEP_ARG: string;
    SEP_LIST: string;
    SEP_STMT: string;
    SEP_EQUAL: string;

    TYPE_FLOAT: string;
    TYPE_INTEGER: string;
    TYPE_STRING: string;

    FMT_LINENR: string;
    FMT_LINENR_START: string;
    FMT_LINENR_RANGE: string;
    FMT_LINENR_RANGEALT: string;

    FMT_OPER: string;
    FMT_OPERALT: string;

    FMT_INTEGER: string;
    FMT_HEX: string;
    FMT_STRING: string;
    FMT_QSTRING: string;

    FPT_DAILIKE: boolean;
  end;

var
  Settings: RBasicSettings;

var
  encodeError: string;

function BASIC_decode(const codeSeg, dataSeg: RSegment; var src: TStrings): integer;
function BASIC_encode(const src: TStrings; out codeSeg, dataSeg: RSegment): integer;

implementation

{$include basic_formats.inc}

type

  PVariableRef = ^VariableRef;

  VariableRef = record
    offset: integer;
    typ: integer;
    Name: string;
    Count: integer;
    hasVal: boolean;
    val: VariableVal;
    ref: integer;
  end;

  PLineRef = ^LineRef;

  LineRef = record
    lineNR: integer;
    addr: integer;
  end;

  PBasicContext = ^RBasicContext;

  RBasicContext = record
    codePos: integer;
    codeLen: integer;
    code: array of byte;
    dataLen: integer;
    Data: array of byte;
    reqType: integer;
    Lines: array of LineRef;
    vars: array of VariableRef;
  end;

type
  TokenDecoder = function(var ctx: RBasicContext): string;
  TokenEncoder = function(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;

type
  RToken = record
    Name: string;
    decoder: TokenDecoder;
    encoder: TokenEncoder;
  end;

  RFunction = record
    Name: string;
    retType: integer;
    args: array of integer;
  end;

  POperator = ^ROperator;

  ROperator = record
    Name: string;
    Code: integer;
    Pri: integer;
    Uni: boolean;
  end;

var
  IMP: array['A'..'Z'] of byte;

var
  TOKENS: array[$81..$BE] of RToken;
  FUNCS: array[0..39] of RFunction;
  OPERS: array[0..$1F] of ROperator;

  (* Decoding *)

function decodeStatement(var ctx: RBasicContext): string; forward;
function decodeExpression(var ctx: RBasicContext): string; forward;

function peekCode(var ctx: RBasicContext): integer; inline;
begin
  with ctx do begin
    if (codePos < codeLen) then begin
      Result := code[codePos];
    end
    else begin
      Result := 0;
    end;
  end;
end;

function getByte(var ctx: RBasicContext): integer; inline;
begin
  with ctx do begin
    Result := peekCode(ctx);
    Inc(codePos);
  end;
end;

function getWord(var ctx: RBasicContext): integer;
begin
  with ctx do begin
    if ((codePos + 1) < codeLen) then begin
      Result := code[codePos] * 256 + code[codePos + 1];
    end
    else begin
      Result := 0;
    end;
    Inc(codePos, 2);
  end;
end;

function getVarVal(var ctx: RBasicContext): VariableVal;
var
  i: integer;
begin
  with ctx do begin
    if ((codePos + 3) < codeLen) then begin
      for i := 0 to 3 do begin
        Result.b[3 - i] := code[codePos + i];
      end;
    end
    else begin
      Result.i := 0;
    end;
    Inc(codePos, 4);
  end;
end;

function getPString(var ctx: RBasicContext): string;
var
  i, l: integer;
begin
  Result := '';
  l := getByte(ctx);
  if l > 0 then begin
    with ctx do begin
      SetLength(Result, l);
      for i := 1 to l do begin
        Result[i] := chr(getByte(ctx));
      end;
    end;
  end;
end;

procedure decodeSymbolTable(var ctx: RBasicContext);
var
  addr: integer;
  numVars: integer;
  t, len, i: integer;
begin
  with ctx do begin
    addr := 0;
    numVars := 0;
    while True do begin
      if (dataLen - addr) < 1 then begin
        break;
      end;
      t := Data[addr];
      Inc(addr);
      len := t and $0F;
      if (len = 0) then begin
        break;
      end;
      if (dataLen - addr) < len then begin
        break;
      end;
      Inc(numVars);
      if (numVars > Length(vars)) then begin
        SetLength(vars, numVars + 100);
      end;
      with vars[numVars - 1] do begin
        Count := 0;
        typ := t and $F0 shr 4;
        SetLength(Name, len);
        for i := 1 to len do begin
          Name[i] := chr(Data[addr]);
          Inc(addr);
        end;
        offset := addr;
        len := Data[addr] and $0F;
        Inc(addr);
        if (dataLen - addr) < len then begin
          break;
        end;
        if len = 4 then begin
          hasVal := True;
          for i := 0 to 3 do begin
            val.b[i] := Data[addr];
            Inc(addr);
          end;
        end
        else begin
          hasVal := False;
          ref := Data[addr] * 256 + Data[addr + 1];
          addr := addr + len;
        end;
      end;
    end;
    SetLength(vars, NumVars);
  end;
end;

function findSymbolByOffset(var ctx: RBasicContext; aOffset: integer): PVariableRef;
var
  i: integer;
begin
  Result := nil;
  with ctx do begin
    for i := low(vars) to High(vars) do begin
      with vars[i] do begin
        if (offset = aOffset) then begin
          Result := @vars[i];
          Inc(Count);
          break;
        end;
      end;
    end;
  end;
end;

function decodeLineNRs(var ctx: RBasicContext): string;
var
  n, i, linNR: integer;
begin
  n := getByte(ctx);
  Result := '';
  for i := 1 to n do begin
    if (i > 1) then begin
      Result := Result + Settings.SEP_ARG;
    end;
    linNR := getWord(ctx);
    Result := Result + Format(Settings.FMT_LINENR, [linNR]);
  end;
end;

function decodeType(typ: integer; impl: char): string;
var
  t: integer;
begin
  t := typ and $03;
  if (impl >= 'A') and (impl <= 'Z') then begin
    if t = IMP[impl] then begin
      t := -1;
    end;
  end;
  case (t) of
    $0: begin
      Result := Settings.TYPE_FLOAT;
    end;
    $1: begin
      Result := Settings.TYPE_INTEGER;
    end;
    $2: begin
      Result := Settings.TYPE_STRING;
    end;
    else begin
      Result := '';
    end;
  end;
end;

function FormatFPT(const v: VariableVal): string;
var
  cs: single;
begin
  if (Settings.FPT_DAILIKE) then begin
    Result := DAIFPT2string(v);
  end
  else begin
    cs := decodeDouble(v);
    Result := UpperCase(Format('%g', [cs]));
  end;
end;

function decodeValue(cType: longint; const val: VariableVal): string;
begin
  case cTYpe of
    $0: begin
      Result := FormatFPT(val);
    end;
    $1: begin
      Result := Format(Settings.FMT_INTEGER, [val.i]);
    end;
    else begin
      Result := '';
    end;
  end;
end;

function decodeConstant(var ctx: RBasicContext): string;
var
  cType: integer;
begin
  with ctx do begin
    cType := getByte(ctx);
    case cType of
      $10: begin
        Result := FormatFPT(getVarVal(ctx));
      end;
      $14: begin
        Result := Format(Settings.FMT_INTEGER, [getVarVal(ctx).i]);
      end;
      $15: begin
        Result := Format(Settings.FMT_HEX, [getVarVal(ctx).i]);
      end;
      $18: begin // Quoted String
        Result := Format(Settings.FMT_QSTRING, [getPString(ctx)]);
      end;
      $19: begin // Unquoted String
        Result := Format(Settings.FMT_STRING, [getPString(ctx)]);
      end;
      else begin
        Result := '';
      end;
    end;
  end;
end;

function decodeVarRef(var ctx: RBasicContext; withArg: boolean): string;
var
  offset: integer;
  VR: PVariableRef;
  numArg, i: integer;
  typeC: string;
begin
  offset := getWord(ctx) and $3FFF;
  VR := findSymbolByOffset(ctx, offset);
  if (VR <> nil) then begin
    typeC := decodeType(VR^.typ, VR^.Name[1]);
    Result := VR^.Name + typeC;
    if (withArg) and ((VR^.typ and $4) <> 0) then begin
      Result := Result + '(';
      numArg := getByte(ctx);
      for i := 1 to numArg do begin
        getByte(ctx);
        if (i > 1) then begin
          Result := Result + Settings.SEP_ARG;
        end;
        Result := Result + decodeExpression(ctx);
      end;
      Result := Result + ')';
    end;
  end
  else begin
    Result := '';
  end;
end;

function decodeExpression(var ctx: RBasicContext): string;
var
  opcode, i: integer;
  tmp, le, re: string;
begin
  Result := '';
  with ctx do begin
    opcode := getByte(ctx);
    if opcode >= $80 then begin // Operator
      opcode := opcode and $1F;
      with OPERS[opcode] do begin
        if Uni then begin
          if Name = '(' then begin
            Result := '(' + decodeExpression(ctx) + ')';
          end
          else begin
            Result := Name + decodeExpression(ctx);
          end;
        end
        else begin
          if Name <> '' then begin
            if CharInSet(Name[1], ['A'..'Z']) then begin
              tmp := Format(Settings.FMT_OPERALT, [Name]);
            end
            else begin
              tmp := Format(Settings.FMT_OPER, [Name]);
            end;
          end
          else begin
            tmp := '';
          end;
          le := decodeExpression(ctx);
          re := decodeExpression(ctx);
          Result := le + tmp + re;
        end;
      end;
    end
    else if opcode >= $40 then begin // Variable reference
      Dec(codePos);
      Result := decodeVarRef(ctx, True);
    end
    else if opcode >= $20 then begin // Function call
      opcode := getByte(ctx);
      if opcode < Length(FUNCS) then begin
        with FUNCS[opcode] do begin
          Result := Name;
          if Length(args) > 0 then begin
            Result := Result + '(';
            for i := 0 to Length(args) - 1 do begin
              if (i > 0) then begin
                Result := Result + Settings.SEP_ARG;
              end;
              Result := Result + decodeExpression(ctx);
            end;
            Result := Result + ')';
          end;
        end;
      end;
    end
    else begin // Constants
      Dec(codePos);
      Result := decodeConstant(ctx);
    end;
  end;
end;

function decoderLNR(var ctx: RBasicContext): string;
  // (01) linenr
var
  lnr: integer;
begin
  with ctx do begin
    lnr := getWord(ctx);
    if (lnr <> 0) then begin
      Result := Format(Settings.FMT_LINENR, [lnr]);
    end
    else begin
      Result := '';
    end;
  end;
end;

function decoderLNRLNR(var ctx: RBasicContext): string;
  // (02) linenr linenr (not used)
var
  lin1, lin2: integer;
begin
  lin1 := getWord(ctx);
  lin2 := getWord(ctx);
  Result := Format(Settings.FMT_LINENR_RANGE, [lin1, lin2]);
end;

function TokenDecoder03(var ctx: RBasicContext): string;
  // (03) unquoted string
begin
  Result := getPString(ctx);
end;

function decoderExpr(var ctx: RBasicContext): string;
  // (04) E (E=expr)
begin
  Result := decodeExpression(ctx);
end;

function decoderExprExpr(var ctx: RBasicContext): string;
  // (05) E, E
begin
  Result := decodeExpression(ctx) + Settings.SEP_ARG + decodeExpression(ctx);
end;

function decoderExpr_Expr(var ctx: RBasicContext): string;
  // (06) E E
begin
  Result := decodeExpression(ctx) + Settings.SEP_SPACE + decodeExpression(ctx);
end;

function decoderExprExpr_Expr(var ctx: RBasicContext): string;
  // (07) E,E E
begin
  Result := decoderExprExpr(ctx);
  Result := Result + Settings.SEP_SPACE + decodeExpression(ctx);
end;

function decoderExprExpr_ExprExpr_Expr(var ctx: RBasicContext): string;
  // (08) E,E E,E E
begin
  Result := decoderExprExpr(ctx);
  Result := Result + Settings.SEP_SPACE + decoderExprExpr_Expr(ctx);
end;

function TokenExpr_Expr_Expr_Expr(var ctx: RBasicContext): string;
  // (09) E E E E
begin
  Result := decoderExpr_Expr(ctx);
  Result := Result + Settings.SEP_SPACE + decoderExpr_Expr(ctx);
end;

function decoderExprExpr_Expr_(var ctx: RBasicContext): string;
  // (0A) E
var
  eol: integer;
begin
  Result := decodeExpression(ctx) + Settings.SEP_ARG + decodeExpression(ctx);
  repeat
    eol := peekCode(ctx);
    if eol <> $FF then begin
      Result := Result + Settings.SEP_ARG + decodeExpression(ctx);
    end
    else begin
      Inc(ctx.codePos);
    end;
  until eol = $FF;
end;

function decoderLNR_LNR(var ctx: RBasicContext): string;
  // (0E) linenr-linenr
var
  lin1, lin2: integer;
begin
  lin1 := getWord(ctx);
  lin2 := getWord(ctx);
  Result := Format(Settings.FMT_LINENR_RANGEALT, [lin1, lin2]);
end;

function decoderSOUND(var ctx: RBasicContext): string;
  // (0C) sound
var
  eol: integer;
begin
  eol := peekCode(ctx);
  if (eol = $FF) then begin
    Result := 'OFF';
    Inc(ctx.codePos);
  end
  else begin
    Result := decodeExpression(ctx) + Settings.SEP_SPACE;
    eol := peekCode(ctx);
    if (eol = $FF) then begin
      Result := Result + 'OFF';
      Inc(ctx.codePos);
    end
    else begin
      Result := Result + TokenExpr_Expr_Expr_Expr(ctx);
    end;
  end;
end;

function decoderNOISE(var ctx: RBasicContext): string;
  // (0D) noise
var
  eol: integer;
begin
  eol := peekCode(ctx);
  if (eol = $FF) then begin
    Result := 'OFF';
    Inc(ctx.codePos);
  end
  else begin
    Result := decoderExpr_Expr(ctx);
  end;
end;

function decoderENVELOPE(var ctx: RBasicContext): string;
  // (0E) envelope
var
  n, i, eol: integer;
begin
  Result := decodeExpression(ctx) + Settings.SEP_SPACE;
  n := getByte(ctx);
  for i := 1 to n do begin
    Result := Result + decoderExprExpr(ctx) + Settings.SEP_LIST;
  end;
  eol := peekCode(ctx);
  if (eol = $FF) then begin
    Inc(ctx.codePos);
  end
  else begin
    Result := Result + decodeExpression(ctx);
  end;
end;

function decoderMODE(var ctx: RBasicContext): string;
  // (0F) mode
var
  m: integer;
  a: boolean;
begin
  m := getByte(ctx);
  if (m = $FF) then begin
    Result := '0';
  end
  else begin
    a := (m and $01) <> 0;
    m := m shr 1;
    Result := chr(Ord('1') + m);
    if a then begin
      Result := Result + 'A';
    end;
  end;
end;

function decoderVarList(var ctx: RBasicContext): string;
  // (11) input/read/dim
var
  numVar, i: integer;
begin
  numVar := getByte(ctx);
  Result := '';
  for i := 1 to numVar do begin
    if (i > 1) then begin
      Result := Result + Settings.SEP_ARG;
    end;
    Result := Result + decodeVarRef(ctx, True);
  end;
end;

function decoderINPUT(var ctx: RBasicContext): string;
  // (10) input <string>
begin
  Result := decodeExpression(ctx) + Settings.SEP_LIST + decoderVarList(ctx);
end;

function TokenDecoder12(var ctx: RBasicContext): string;
  // (12) (not used [*])
begin
  with ctx do begin
    Result := '';
  end;
end;

function decoderLET(var ctx: RBasicContext): string;
  // (13) let
begin
  Result := decodeVarRef(ctx, True) + Settings.SEP_EQUAL + decodeExpression(ctx);
end;

function decoderIFTHEN(var ctx: RBasicContext): string;
  // (14) if then <E>
begin
  Result := decodeExpression(ctx) + ' THEN ';
  getByte(ctx);
  Result := Result + decodeStatement(ctx);
end;

function decoderIFGOTO(var ctx: RBasicContext): string;
  // (15) if goto <linenr>
var
  linNR: integer;
begin
  Result := decodeExpression(ctx) + ' GOTO ';
  linNR := getWord(ctx);
  Result := Result + Format(Settings.FMT_LINENR, [linNR]);
end;

function decoderIFTHEN_LNR(var ctx: RBasicContext): string;
  // (16) if then <linenr>
var
  linNR: integer;
begin
  Result := decodeExpression(ctx) + ' THEN ';
  linNR := getWord(ctx);
  Result := Result + Format(Settings.FMT_LINENR, [linNR]);
end;

function decoderFOR(var ctx: RBasicContext): string;
  // (17) for to step
var
  eol: integer;
begin
  Result := decoderLET(ctx) + ' TO ' + decodeExpression(ctx);
  eol := peekCode(ctx);
  if (eol = $FF) then begin
    Inc(ctx.codePos);
  end
  else begin
    Result := Result + ' STEP ' + decodeExpression(ctx);
  end;
end;

function decoderNEXT(var ctx: RBasicContext): string;
  // (18) next
begin
  Result := decodeExpression(ctx);
end;

function decoderPRINT(var ctx: RBasicContext): string;
  // (19) print
var
  n, i, b: integer;
begin
  Result := '';
  n := getByte(ctx);
  for i := 1 to n do begin
    getByte(ctx);
    Result := Result + decodeExpression(ctx);
    b := getByte(ctx);
    if (b = $FF) then begin
      break;
    end;
    Result := Result + chr(b);
  end;
end;

function decoderONGOTO(var ctx: RBasicContext): string;
  // (1A) on goto
begin
  Result := decodeExpression(ctx) + ' GOTO ' + decodeLineNRs(ctx);
end;

function decoderONGOSUB(var ctx: RBasicContext): string;
  // (1B) on gosub
begin
  Result := decodeExpression(ctx) + ' GOSUB ' + decodeLineNRs(ctx);
end;

function decoderCALLM(var ctx: RBasicContext): string;
  // (1C) callm
var
  eol: integer;
begin
  Result := decodeExpression(ctx);
  repeat
    eol := peekCode(ctx);
    if eol <> $FF then begin
      Result := Result + Settings.SEP_ARG + decodeExpression(ctx);
    end
    else begin
      Inc(ctx.codePos);
    end;
  until eol = $FF;
end;

function TokenDecoder1D(var ctx: RBasicContext): string;
  // (1D) (not used [*])
begin
  with ctx do begin
    Result := '';
  end;
end;

function decoderLDSV_A(var ctx: RBasicContext): string;
  // (1E) savea/loada
begin
  Result := decodeVarRef(ctx, False) + Settings.SEP_SPACE + decodeExpression(ctx);
end;

function decodeStatement(var ctx: RBasicContext): string;
var
  token: integer;
begin
  token := getByte(ctx);
  Result := '?';
  if (token < Low(TOKENS)) or (token > High(TOKENS)) then begin
    exit;
  end;
  with TOKENS[token] do begin
    Result := Name;
    if (decoder <> nil) then begin
      if (Result <> '') then begin
        Result := Result + Settings.SEP_SPACE;
      end;
      Result := Result + decoder(ctx);
    end;
  end;
end;

function BASIC_decode(const codeSeg, dataSeg: RSegment; var src: TStrings): integer;
var
  ctx: RBasicContext;
  lineLen, lineNr: integer;
  lineNRStr, outLine: string;
  nxtCmd, curLine: integer;
  numLin, i: integer;
  token, s, Nam: string;
  v: VariableRef;
begin
  with ctx do begin
    codeLen := codeSeg.size;
    dataLen := dataSeg.size;
    if (codeLen < 1) or (dataLen < 1) then begin
      Result := R_INVALIDPROG;
      exit;
    end;
    codePos := 0;
    code := codeSeg.Data;
    Data := dataSeg.Data;
    SetLength(Lines, 0);
    SetLength(vars, 0);
    decodeSymbolTable(ctx);
  end;
  numLin := 0;
  with ctx do begin
    while (codePos < (codeLen - 1)) do begin
      lineLen := getByte(ctx);
      if (lineLen = 0) then begin
        break;
      end;
      curLine := codePos - 1;
      Inc(numLin);
      outLine := '';
      if ((codeLen - codePos) < lineLen + 1) then begin
        Result := R_INVALIDLINE;
        exit;
      end;
      lineNr := getWord(ctx);
      lineNRStr := Format(Settings.FMT_LINENR_START, [lineNr]);
      if (numLin > Length(Lines)) then begin
        SetLength(Lines, numLin + 1000);
      end;
      Lines[numLin - 1].lineNR := lineNR;
      Lines[numLin - 1].addr := curLine;
      outLine := lineNRStr;
      repeat
        token := decodeStatement(ctx);
        if token = '?' then begin
          Result := R_INVALIDPROG;
          exit;
        end;
        outline := outline + token;
        nxtCmd := peekCode(ctx);
        if (nxtCmd > $80) then begin
          outLine := outline + Settings.SEP_STMT;
        end;
      until (nxtCmd <= $80);
      src.add(outLine);
    end;
    SetLength(Lines, numLin);
  end;
  with ctx do begin
    if Length(vars) > 0 then begin
      src.add(';DATA SECTION');
      for i := low(vars) to High(vars) do begin
        v := vars[i];
        with v do begin
          Nam := Name + decodeType(typ, #0);
          if (v.typ and $04) <> 0 then begin
            Nam := Nam + '()';
          end;
          s := Format('%.4x %-15s %6d reference(s)', [offset, Nam, Count]);
          src.add('; ' + s);
        end;
      end;
    end;
  end;
  Result := R_OK;
end;

(* Encoding *)

function encodeLine(var ctx: RBasicContext; const line: string; var pos: integer): integer; forward;
function encodeLineNR(var ctx: RBasicContext; const line: string; var pos: integer): integer; forward;

function encodeCommand(var ctx: RBasicContext; const line: string; var pos: integer; var lineLen: integer): integer; forward;
function encodeExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer): integer; forward;
function encodeTerm(var ctx: RBasicContext; const line: string; var pos, outLen: integer; prio: integer; var typ: integer): integer; forward;
function encodePrimary(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer): integer; forward;
function encodeUnary(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer): integer; forward;

function IsNumber(const c: char): boolean; inline;
begin
  Result := CharInSet(c, ['0'..'9']);
end;

function IsHexNumber(const c: char): boolean; inline;
begin
  Result := CharInSet(c, ['0'..'9', 'A'..'F', 'a'..'f']);
end;

function IsInteger(const c: char): boolean; inline;
begin
  Result := CharInSet(c, ['+', '-', '0'..'9']);
end;

function IsFPT(const c: char): boolean; inline;
begin
  Result := CharInSet(c, ['+', '-', '0'..'9', 'E', '.']);
end;

function IsSpace(const c: char): boolean; inline;
begin
  Result := CharInSet(c, [' ', #9]);
end;

function IsCmdSep(const c: char): boolean; inline;
begin
  Result := CharInSet(c, [#0, ':']);
end;

function IsUpperAlpha(const c: char): boolean; inline;
begin
  Result := CharInSet(c, ['A'..'Z']);
end;

function IsUpperAlphaNum(const c: char): boolean; inline;
begin
  Result := CharInSet(c, ['A'..'Z', '0'..'9']);
end;

function peekChar(const line: string; var pos: integer): char;
begin
  if pos <= Length(line) then begin
    Result := line[pos];
  end
  else begin
    Result := #0;
  end;
end;

function getChar(const line: string; var pos: integer): char;
begin
  Result := peekChar(line, pos);
  Inc(pos);
end;

procedure skipSpace(const line: string; var pos: integer);
begin
  while IsSpace(peekChar(line, pos)) do begin
    Inc(pos);
  end;
end;

function peekCharNoSpace(const line: string; var pos: integer): char;
begin
  repeat
    Result := peekChar(line, pos);
    if not IsSpace(Result) then begin
      break;
    end;
    Inc(pos);
  until False;
end;

function getCharNoSpace(const line: string; var pos: integer): char;
begin
  Result := peekCharNoSpace(line, pos);
  Inc(pos);
end;

function pushWord(var ctx: RBasicContext; w: integer): integer;
begin
  with ctx do begin
    if (codeLen + 1) >= Length(code) then begin
      SetLength(code, Length(code) + 4096);
    end;
    Result := codeLen;
    code[codeLen] := (w shr 8) and $FF;
    Inc(codeLen);
    code[codeLen] := w and $FF;
    Inc(codeLen);
  end;
end;

function pushDWord(var ctx: RBasicContext; dw: integer): integer;
var
  i: integer;
begin
  with ctx do begin
    if (codeLen + 3) >= Length(code) then begin
      SetLength(code, Length(code) + 4096);
    end;
    Result := codeLen;
    for i := 3 downto 0 do begin
      code[codeLen + i] := dw and $FF;
      dw := dw shr 8;
    end;
    Inc(codeLen, 4);
  end;
end;

function pushByte(var ctx: RBasicContext; b: integer): integer;
begin
  with ctx do begin
    if codeLen >= Length(code) then begin
      SetLength(code, Length(code) + 4096);
    end;
    Result := codeLen;
    code[codeLen] := b;
    Inc(codeLen);
  end;
end;

procedure InsertByte(var ctx: RBasicContext; const atPos: integer; vl: integer);
var
  pos: integer;
begin
  if (atPos < 0) or (atPos > ctx.codeLen) then begin
    exit;
  end;
  with ctx do begin
    if (codeLen + 1) >= Length(code) then begin
      SetLength(code, Length(code) + 4096);
    end;
    pos := codeLen;
    while (pos > atPos) do begin
      code[pos] := code[pos - 1];
      Dec(pos);
    end;
    code[atPos] := vl;
    Inc(codeLen);
  end;
end;

procedure changeToken(var ctx: RBasicContext; const newToken: integer);
begin
  if (ctx.codeLen > 0) then begin
    ctx.code[ctx.codeLen - 1] := newToken;
  end;
end;

function findToken(const tokens: array of string; const line: string; var pos: integer): integer;
var
  i: integer;
  tl, cl: integer;
  tn, cn: string;
begin
  Result := -1;
  skipSpace(line, pos);
  cl := Length(line) - pos + 1;
  for i := Low(tokens) to high(tokens) do begin
    tn := tokens[i];
    tl := length(tn);
    if (tl > 0) and (tl <= cl) then begin
      cn := Copy(line, pos, tl);
      if tn = cn then begin
        Result := i;
        break;
      end;
    end;
  end;
end;

function findBasicToken(const line: string; const cmdPos: integer): integer;
var
  i: integer;
  tl, cl, bestLen: integer;
  tn, cn: string;
begin
  Result := -1;
  bestLen := 0;
  cl := Length(line) - cmdPos + 1;
  for i := Low(TOKENS) to high(TOKENS) do begin
    tn := TOKENS[i].Name;
    if Pos(' ', tn) > 0 then begin
      continue; // multi-word commands are encoded by the base token encoder
    end;
    tl := length(tn);
    if (tl > bestLen) and (tl <= cl) then begin
      cn := Copy(line, cmdPos, tl);
      if tn = cn then begin
        Result := i;
        bestLen := tl;
      end;
    end;
  end;
end;

function findBasicFunction(const line: string; const cmdPos: integer): integer;
var
  i: integer;
  tl, cl, bestLen: integer;
  tn, cn: string;
begin
  Result := -1;
  bestLen := 0;
  cl := Length(line) - cmdPos + 1;
  for i := Low(FUNCS) to high(FUNCS) do begin
    tn := FUNCS[i].Name;
    tl := length(tn);
    if (tl > bestLen) and (tl <= cl) then begin
      cn := Copy(line, cmdPos, tl);
      if tn = cn then begin
        Result := i;
        bestLen := tl;
      end;
    end;
  end;
end;

function findBasicOper(const line: string; const cmdPos: integer; onlyUnitary: boolean): integer;
var
  i: integer;
  tl, cl: integer;
  tn, cn: string;
begin
  Result := -1;
  cl := Length(line) - cmdPos + 1;
  for i := Low(OPERS) to high(OPERS) do begin
    if onlyUnitary and not OPERS[i].Uni then begin
      continue;
    end;
    tn := OPERS[i].Name;
    tl := length(tn);
    if (tl > 0) and (tl <= cl) then begin
      cn := Copy(line, cmdPos, tl);
      if tn = cn then begin
        Result := i;
        break;
      end;
    end;
  end;
end;

function findUnaryOper(const line: string; const cmdPos: integer): integer;
var
  i: integer;
  tl, cl: integer;
  tn, cn: string;
begin
  Result := -1;
  cl := Length(line) - cmdPos + 1;
  for i := Low(OPERS) to high(OPERS) do begin
    if (not OPERS[i].Uni) or (OPERS[i].Code < $1C) or (OPERS[i].Code > $1E) then begin
      continue;
    end;
    tn := OPERS[i].Name;
    tl := length(tn);
    if (tl > 0) and (tl <= cl) then begin
      cn := Copy(line, cmdPos, tl);
      if tn = cn then begin
        Result := i;
        break;
      end;
    end;
  end;
end;

function findBinaryOper(const line: string; const cmdPos: integer): integer;
var
  i: integer;
  tl, cl: integer;
  tn, cn: string;
begin
  Result := -1;
  cl := Length(line) - cmdPos + 1;
  for i := Low(OPERS) to high(OPERS) do begin
    if OPERS[i].Uni or (OPERS[i].Name = '') then begin
      continue;
    end;
    tn := OPERS[i].Name;
    tl := length(tn);
    if (tl > 0) and (tl <= cl) then begin
      cn := Copy(line, cmdPos, tl);
      if tn = cn then begin
        Result := i;
        break;
      end;
    end;
  end;
end;

function findBasicFunctionByName(const vn: string): integer;
var
  i: integer;
  fn: string;
begin
  Result := -1;
  if (vn <> '') then begin
    for i := Low(FUNCS) to high(FUNCS) do begin
      fn := FUNCS[i].Name;
      if (fn = vn) then begin
        Result := i;
        break;
      end;
    end;
  end;
end;

function getLine(const src: TStrings; var row: integer): string;
begin
  Result := '';
  while (row < src.Count) do begin
    Result := Trim(src[row]);
    Inc(row);
    if (Result <> '') and (Result[1] <> ';') then begin
      break;
    end;
    Result := '';
  end;
end;

function getLineNR(const line: string; var pos: integer): integer;
var
  s: string;
  c: char;
begin
  s := '';
  repeat
    c := peekChar(line, pos);
    if IsNumber(c) then begin
      s := s + c;
      Inc(pos);
    end
    else begin
      break;
    end;
  until False;
  Result := StrToIntDef(s, -1);
end;

function getVariableName(const line: string; var pos: integer): string;
var
  c: char;
begin
  Result := '';
  c := peekCharNoSpace(line, pos);
  if (not IsUpperAlpha(c)) then begin
    exit;
  end;
  Inc(pos);
  Result := c;
  repeat
    c := peekChar(line, pos);
    if isUpperAlphaNum(c) then begin
      Result := Result + c;
      Inc(pos);
    end
    else begin
      break;
    end;
  until False;
end;

function findSymbolByName(var ctx: RBasicContext; const vn: string; vt: longint): PVariableRef;
var
  i: integer;
begin
  Result := nil;
  with ctx do begin
    for i := low(vars) to High(vars) do begin
      with vars[i] do begin
        if (Name = vn) and (typ = vt) then begin
          Result := @vars[i];
          Inc(Count);
          break;
        end;
      end;
    end;
    if (Result = nil) then begin // Create a new var
      i := Length(vars);
      SetLength(vars, i + 1);
      Result := @vars[i];
      with Result^ do begin
        Count := 1;
        Name := vn;
        typ := vt;
        if (typ and $4) <> 0 then begin // Array
          ref := 0;
          hasVal := False;
        end
        else begin
          case typ of
            0: begin // FPT
              hasVal := True;
              val.i := 0;
            end;
            1: begin // INT
              hasVal := True;
              val.i := 0;
            end;
            2: begin // STR
              hasVal := False;
              ref := 0;
            end;
          end;
        end;
        if i = 0 then begin
          offset := 1 + length(Name);
        end
        else begin
          offset := 1 + length(Name) + (vars[i - 1].offset + 3);
          if vars[i - 1].hasVal then begin
            Inc(offset, 2);
          end;
        end;
      end;
    end;
  end;
end;

function encodeCheck(const line: string; var pos: integer; cExp: char): integer;
var
  c: char;
begin
  c := getCharNoSpace(line, pos);
  if c <> cExp then begin
    Result := R_SYNTAXERROR;
  end
  else begin
    Result := R_OK;
  end;
end;

function encodeHEXConst(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  n, len: integer;
  c: char;
begin
  Result := encodeCheck(line, pos, '#');
  if (Result <> R_OK) then begin
    exit;
  end;
  n := 0;
  len := 0;
  repeat
    c := peekChar(line, pos);
    if IsHexNumber(c) then begin
      Inc(pos);
      n := n shl 4;
      Inc(len);
      if c >= 'A' then begin
        if c >= 'a' then begin
          n := n + Ord(c) - Ord('a') + 10;
        end
        else begin
          n := n + Ord(c) - Ord('A') + 10;
        end;
      end
      else begin
        n := n + Ord(c) - Ord('0');
      end;
    end
    else begin
      break;
    end;
  until len > 8;
  if (len = 0) or (len > 8) then begin
    Result := R_SYNTAXERROR;
  end
  else begin
    pushByte(ctx, $15);
    pushDWord(ctx, n);
    Inc(outLen, 5);
    Result := R_OK;
  end;
end;

function encodeINTConst(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  n, raw: cardinal;
  len: integer;
  c: char;
  neg: boolean;
begin
  Result := R_SYNTAXERROR;
  n := 0;
  len := 0;
  neg := False;
  c := peekChar(line, pos);
  if c = '-' then begin
    neg := True;
    Inc(pos);
  end;
  repeat
    c := peekChar(line, pos);
    if IsNumber(c) then begin
      Inc(pos);
      n := n * 10 + Ord(c) - Ord('0');
      Inc(len);
    end
    else begin
      break;
    end;
  until n > $80000000;
  if (len = 0) or (n > $80000000) or ((n > $7FFFFFFF) and not neg) then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  // A number followed by '.' or 'E' is a floating point constant.
  c := peekChar(line, pos);
  if (c = '.') or (c = 'E') then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  pushByte(ctx, $14);
  if neg then begin
    raw := (0 - n) and $FFFFFFFF;
  end
  else begin
    raw := n;
  end;
  pushDWord(ctx, integer(raw));
  Inc(outLen, 5);
  Result := R_OK;
end;

function encodeFPTConst(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  c: char;
  s: string;
  v: single;
  allowSign, allowDot, allowExp: boolean;
  dv: VariableVal;
begin
  s := '';
  Result := R_SYNTAXERROR;
  allowDot := True;
  allowExp := True;
  allowSign := True;
  repeat
    c := getChar(line, pos);
    if CharInSet(c, ['0'..'9']) then begin
      allowSign := False;
      s := s + c;
    end
    else if (c = '.') and (allowDot) then begin
      allowSign := False;
      allowDot := False;
      s := s + c;
    end
    else if CharInSet(c, ['+', '-']) and allowSign then begin
      allowSign := False;
      s := s + c;
    end
    else if (c = 'E') and (allowExp) then begin
      s := s + c;
      allowExp := False;
      allowSign := True;
      allowDot := False;
    end
    else begin
      Dec(pos);
      break;
    end;
  until False;
  if (s <> '') then begin
    if TryStrToFloat(s, v) then begin
      if single2DAIFPT(v, dv) then begin
        Result := R_OK;
        pushByte(ctx, $10);
        pushDWord(ctx, dv.i);
        Inc(outLen, 5);
      end;
    end;
  end;
end;

function encodeNumber(var ctx: RBasicContext; const line: string; var pos, outLen: integer; const reqType: integer; var typ: integer): integer;
var
  c: char;
  oldPos: integer;
begin
  c := peekCharNoSpace(line, pos);
  if c = '#' then begin // INT in hex format
    Result := encodeHEXConst(ctx, line, pos, outLen);
    if Result = R_OK then begin
      typ := 1;
    end;
    exit;
  end;
  oldPos := pos;
  if (reqType = 1) then begin
    Result := encodeINTConst(ctx, line, pos, outLen);
    if (Result = R_OK) then begin
      typ := 1;
      exit;
    end;
    if (Result <> R_SYNTAXERROR) then begin
      exit;
    end;
    pos := oldPos;
  end;
  typ := 0;
  Result := encodeFPTConst(ctx, line, pos, outLen);
end;

function encodeStringConst(var ctx: RBasicContext; const line: string; var pos, outLen: integer; const quoted, withToken: boolean; const eos: char): integer;
var
  token: integer;
  start, len, i: integer;
  c: char;
begin
  Result := R_SYNTAXERROR;
  if quoted then begin
    token := $18;
    Result := encodeCheck(line, pos, '"');
    if (Result <> R_OK) then begin
      exit;
    end;
    start := pos;
    while True do begin
      c := peekChar(line, pos);
      if (c = '"') or (c = #0) then begin
        break;
      end;
      Inc(pos);
    end;
    if c <> '"' then begin
      Result := R_SYNTAXERROR;
      exit;
    end;
    len := pos - start;
    Inc(pos); // closing quote
  end
  else if withToken then begin
    // Unquoted string expression (normally terminated by ',' or end of line).
    token := $19;
    skipSpace(line, pos);
    start := pos;
    while True do begin
      c := peekChar(line, pos);
      if (c = #0) or ((eos <> #0) and (c = eos)) then begin
        break;
      end;
      Inc(pos);
    end;
    len := pos - start;
  end
  else begin
    // DATA, REM and '***': everything up to the end of line.
    token := 0;
    skipSpace(line, pos);
    start := pos;
    while peekChar(line, pos) <> #0 do begin
      Inc(pos);
    end;
    len := pos - start;
  end;
  if (len < 0) or (len > 255) then begin
    Result := R_OUTOFRANGE;
    exit;
  end;
  if withToken then begin
    pushByte(ctx, token);
    Inc(outLen);
  end;
  pushByte(ctx, len);
  Inc(outLen);
  for i := 0 to len - 1 do begin
    pushByte(ctx, Ord(line[start + i]));
    Inc(outLen);
  end;
  Result := R_OK;
end;

function encodeINTExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  codePos, typ, oldReq: integer;
begin
  codePos := ctx.codeLen;
  oldReq := ctx.reqType;
  ctx.reqType := 1;
  typ := 0;
  Result := encodeExpr(ctx, line, pos, outLen, typ);
  ctx.reqType := oldReq;
  if (Result <> R_OK) then begin
    exit;
  end;
  if (typ = 1) then begin
    exit;
  end;
  if (typ = 0) then begin
    InsertByte(ctx, codePos, $9F); // FPT->INT
    Inc(outLen);
  end
  else begin
    Result := R_TYPEMISMATCH;
  end;
end;

function encodeFPTExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  codePos, typ, oldReq: integer;
begin
  codePos := ctx.codeLen;
  oldReq := ctx.reqType;
  ctx.reqType := 0;
  typ := 0;
  Result := encodeExpr(ctx, line, pos, outLen, typ);
  ctx.reqType := oldReq;
  if (Result <> R_OK) then begin
    exit;
  end;
  if (typ = 0) then begin
    exit;
  end;
  if (typ = 1) then begin
    InsertByte(ctx, codePos, $BF); // INT->FPT
    Inc(outLen);
  end
  else begin
    Result := R_TYPEMISMATCH;
  end;
end;

function encodeSTRExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  typ, oldReq: integer;
begin
  oldReq := ctx.reqType;
  ctx.reqType := 0;
  typ := 0;
  Result := encodeExpr(ctx, line, pos, outLen, typ);
  ctx.reqType := oldReq;
  if (Result = R_OK) and (typ <> 2) then begin
    Result := R_TYPEMISMATCH;
  end;
end;

function encodeBOOLExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  typ, oldReq: integer;
begin
  oldReq := ctx.reqType;
  ctx.reqType := 0;
  typ := 0;
  Result := encodeExpr(ctx, line, pos, outLen, typ);
  ctx.reqType := oldReq;
  if (Result = R_OK) and (typ <> 3) then begin
    Result := R_TYPEMISMATCH;
  end;
end;

function encodeNotBoolExprTyp(var ctx: RBasicContext; const line: string; var pos, outLen: integer; out typ: integer): integer;
var
  oldReq: integer;
begin
  oldReq := ctx.reqType;
  ctx.reqType := 0;
  typ := 0;
  Result := encodeExpr(ctx, line, pos, outLen, typ);
  ctx.reqType := oldReq;
  if (Result = R_OK) and (typ = 3) then begin
    Result := R_TYPEMISMATCH;
  end;
end;

function encodeNotBoolExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  typ: integer;
begin
  Result := encodeNotBoolExprTyp(ctx, line, pos, outLen, typ);
end;

function insertConversion(var ctx: RBasicContext; const atPos, conv: integer; var outLen: integer): integer;
begin
  Result := R_OK;
  case conv of
    0: begin
    end;
    1: begin
      InsertByte(ctx, atPos, $9F); // FPT->INT
      Inc(outLen);
    end;
    2: begin
      InsertByte(ctx, atPos, $BF); // INT->FPT
      Inc(outLen);
    end;
    else begin
      Result := R_TYPEMISMATCH;
    end;
  end;
end;

function encodeArguments(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  numArg, numArgPtr, typePtr, argTyp: integer;
  c: char;
begin
  Result := encodeCheck(line, pos, '(');
  if Result <> R_OK then begin
    exit;
  end;
  numArg := 0;
  numArgPtr := pushByte(ctx, 0);
  Inc(outLen);
  c := peekCharNoSpace(line, pos);
  if c = ')' then begin
    Inc(pos);
    ctx.code[numArgPtr] := 0;
    exit;
  end;
  repeat
    if numArg >= 255 then begin
      Result := R_OUTOFRANGE;
      exit;
    end;
    typePtr := pushByte(ctx, 0);
    Inc(outLen);
    Result := encodeNotBoolExprTyp(ctx, line, pos, outLen, argTyp);
    if Result <> R_OK then begin
      exit;
    end;
    ctx.code[typePtr] := (argTyp and $0F) shl 4;
    Inc(numArg);
    c := peekCharNoSpace(line, pos);
    if c = ',' then begin
      Inc(pos);
      continue;
    end;
    if c = ')' then begin
      Inc(pos);
      break;
    end;
    Result := R_SYNTAXERROR;
    exit;
  until False;
  ctx.code[numArgPtr] := numArg;
  Result := R_OK;
end;

function encodeVarRef(var ctx: RBasicContext; const line: string; var pos, outLen: integer; ArrRef: boolean; out vt: integer): integer;
var
  c: char;
  vn: string;
  varRefPtr, baseTyp, arrTyp, off: integer;
  varRef: PVariableRef;
begin
  Result := R_SYNTAXERROR;
  c := peekCharNoSpace(line, pos);
  if (not IsUpperAlpha(c)) then begin
    exit;
  end;
  baseTyp := IMP[c]; // Default type
  if (findBasicToken(line, pos) >= 0) then begin // BASIC commands not allowed as VAR name
    exit;
  end;
  if (findBasicFunction(line, pos) >= 0) then begin // BASIC functions not allowed as VAR name
    exit;
  end;
  vn := getVariableName(line, pos);
  if Length(vn) > 14 then begin
    SetLength(vn, 14);
  end;
  c := peekChar(line, pos);
  case c of
    '!': begin
      baseTyp := 0;
      Inc(pos);
    end;
    '%': begin
      baseTyp := 1;
      Inc(pos);
    end;
    '$': begin
      baseTyp := 2;
      Inc(pos);
    end;
    else begin
      // No explicit type marker: use the implicit type of the first letter.
    end;
  end;
  varRefPtr := pushWord(ctx, 0);
  Inc(outLen, 2);
  arrTyp := baseTyp;
  if ArrRef then begin
    arrTyp := arrTyp or $4;
  end
  else begin
    c := peekCharNoSpace(line, pos);
    if c = '(' then begin
      Result := encodeArguments(ctx, line, pos, outLen);
      if Result <> R_OK then begin
        exit;
      end;
      arrTyp := arrTyp or $4;
    end;
  end;
  varRef := findSymbolByName(ctx, vn, arrTyp);
  if varRef = nil then begin
    Result := R_OUTOFRANGE;
    exit;
  end;
  off := varRef^.offset;
  if off > $3FFF then begin
    Result := R_OUTOFRANGE;
    exit;
  end;
  ctx.code[varRefPtr + 0] := $40 or ((off shr 8) and $3F);
  ctx.code[varRefPtr + 1] := off and $FF;
  vt := arrTyp and $03;
  Result := R_OK;
end;

function encodeVarRef(var ctx: RBasicContext; const line: string; var pos, outLen: integer; ArrRef: boolean): integer;
var
  typ: integer;
begin
  Result := encodeVarRef(ctx, line, pos, outLen, ArrRef, typ);
end;

function encodeFunction(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer; funcID: integer): integer;
var
  i: integer;
begin
  Result := R_OK;
  pushByte(ctx, $20);
  pushByte(ctx, funcID);
  Inc(outLen, 2);
  with FUNCS[funcID] do begin
    Inc(pos, Length(Name));
    typ := retType;
    if Length(args) = 0 then begin
      exit;
    end;
    Result := encodeCheck(line, pos, '(');
    if (Result <> R_OK) then begin
      exit;
    end;
    for i := Low(args) to high(args) do begin
      case args[i] of
        0: begin
          Result := encodeFPTExpr(ctx, line, pos, outLen);
        end;
        1: begin
          Result := encodeINTExpr(ctx, line, pos, outLen);
        end;
        2: begin
          Result := encodeSTRExpr(ctx, line, pos, outLen);
        end;
        3: begin
          Result := encodeVarRef(ctx, line, pos, outLen, False);
        end;
        else begin
          Result := R_SYNTAXERROR;
        end;
      end;
      if Result <> R_OK then begin
        exit;
      end;
      if i <> high(args) then begin
        Result := encodeCheck(line, pos, ',');
        if (Result <> R_OK) then begin
          exit;
        end;
      end;
    end;
    Result := encodeCheck(line, pos, ')');
    if (Result <> R_OK) then begin
      exit;
    end;
  end;
end;

const
  // Binary operator type table from the DAI firmware manual.
  // Index order: FPT/FPT, INT/INT, STR/STR, BOOL/BOOL, INT/FPT, FPT/INT.
  BINARY_TYPE_TABLE: array[0..5, 0..5] of byte = (
    ($00, $50, $A0, $FF, $08, $02), // +
    ($00, $50, $FF, $FF, $08, $02), // -, /, *
    ($00, $0A, $FF, $FF, $08, $02), // ^
    ($55, $50, $FF, $FF, $51, $54), // IAND, IOR, IXOR, MOD, SHL, SHR
    ($30, $70, $B0, $FF, $38, $32), // comparisons
    ($FF, $FF, $FF, $F0, $FF, $FF)  // AND, OR
    );

function binaryOpGroup(opcode: integer): integer;
begin
  case opcode of
    0: begin
      Result := 0;
    end;
    1, 2, 3: begin
      Result := 1;
    end;
    4: begin
      Result := 2;
    end;
    $09, $0A, $0C, $0D, $0E, $0F: begin
      Result := 3;
    end;
    $10, $11, $12, $13, $14, $15: begin
      Result := 4;
    end;
    $18, $19: begin
      Result := 5;
    end;
    else begin
      Result := -1;
    end;
  end;
end;

function getBinaryOpInfo(opcode, leftTyp, rightTyp: integer; out resultTyp, computeTyp, convLeft, convRight: integer): boolean;
var
  grp, idx: integer;
  entry: byte;
begin
  Result := False;
  grp := binaryOpGroup(opcode);
  if grp < 0 then begin
    exit;
  end;
  if (leftTyp = 0) and (rightTyp = 0) then begin
    idx := 0;
  end
  else if (leftTyp = 1) and (rightTyp = 1) then begin
    idx := 1;
  end
  else if (leftTyp = 2) and (rightTyp = 2) then begin
    idx := 2;
  end
  else if (leftTyp = 3) and (rightTyp = 3) then begin
    idx := 3;
  end
  else if (leftTyp = 1) and (rightTyp = 0) then begin
    idx := 4;
  end
  else if (leftTyp = 0) and (rightTyp = 1) then begin
    idx := 5;
  end
  else begin
    exit;
  end;
  entry := BINARY_TYPE_TABLE[grp, idx];
  if entry = $FF then begin
    exit;
  end;
  resultTyp := (entry shr 4) and $03;
  computeTyp := (entry shr 6) and $03;
  convLeft := (entry shr 2) and $03;
  convRight := entry and $03;
  Result := True;
end;

function encodePrimary(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer): integer;
var
  c: char;
  t: integer;
begin
  Result := R_SYNTAXERROR;
  c := peekCharNoSpace(line, pos);
  case c of
    '"': begin
      typ := 2;
      Result := encodeStringConst(ctx, line, pos, outLen, True, True, '"');
    end;
    '(': begin
      Result := encodeCheck(line, pos, '(');
      if Result <> R_OK then begin
        exit;
      end;
      pushByte(ctx, $9A);
      Inc(outLen);
      Result := encodeExpr(ctx, line, pos, outLen, typ);
      if Result <> R_OK then begin
        exit;
      end;
      Result := encodeCheck(line, pos, ')');
    end;
    'A'..'Z': begin
      t := findBasicFunction(line, pos);
      if (t >= 0) then begin
        Result := encodeFunction(ctx, line, pos, outLen, typ, t);
      end
      else begin
        Result := encodeVarRef(ctx, line, pos, outLen, False, typ);
      end;
    end;
    '0'..'9', '#', '.': begin
      Result := encodeNumber(ctx, line, pos, outLen, ctx.reqType, typ);
    end;
    else begin
      Result := R_SYNTAXERROR;
    end;
  end;
end;

function encodeUnary(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer): integer;
var
  t, opCode, opStart, operandTyp, opByte: integer;
  op: POperator;
begin
  skipSpace(line, pos);
  t := findUnaryOper(line, pos);
  if t < 0 then begin
    Result := encodePrimary(ctx, line, pos, outLen, typ);
    exit;
  end;
  op := @OPERS[t];
  opCode := op^.Code;
  opStart := ctx.codeLen;
  Inc(pos, Length(op^.Name));
  Result := encodeUnary(ctx, line, pos, outLen, operandTyp);
  if Result <> R_OK then begin
    exit;
  end;
  case opCode of
    $1C, $1D: begin // unary + / -
      if (operandTyp <> 0) and (operandTyp <> 1) then begin
        Result := R_TYPEMISMATCH;
        exit;
      end;
      typ := operandTyp;
      if operandTyp = 0 then begin
        opByte := $80 or opCode;       // FPT
      end
      else begin
        opByte := $A0 or opCode;       // INT
      end;
    end;
    $1E: begin // INOT
      if operandTyp <> 1 then begin
        Result := R_TYPEMISMATCH;
        exit;
      end;
      typ := 1;
      opByte := $BE;
    end;
    else begin
      Result := R_SYNTAXERROR;
      exit;
    end;
  end;
  InsertByte(ctx, opStart, opByte);
  Inc(outLen);
  Result := R_OK;
end;

function encodeTerm(var ctx: RBasicContext; const line: string; var pos, outLen: integer; prio: integer; var typ: integer): integer;
var
  t, p: integer;
  op: POperator;
  startPos, rightStart, leftTyp, rightTyp, resTyp, computeTyp, convLeft, convRight, opByte: integer;
begin
  startPos := ctx.codeLen;
  Result := encodeUnary(ctx, line, pos, outLen, typ);
  if Result <> R_OK then begin
    exit;
  end;
  while True do begin
    skipSpace(line, pos);
    t := findBinaryOper(line, pos);
    if t < 0 then begin
      break;
    end;
    op := @OPERS[t];
    p := op^.Pri;
    if p < prio then begin
      break;
    end;
    Inc(pos, Length(op^.Name));
    leftTyp := typ;
    rightStart := ctx.codeLen;
    Result := encodeTerm(ctx, line, pos, outLen, p + 1, rightTyp);
    if Result <> R_OK then begin
      exit;
    end;
    if not getBinaryOpInfo(op^.Code, leftTyp, rightTyp, resTyp, computeTyp, convLeft, convRight) then begin
      Result := R_TYPEMISMATCH;
      exit;
    end;
    if convLeft <> 0 then begin
      Result := insertConversion(ctx, startPos, convLeft, outLen);
      if Result <> R_OK then begin
        exit;
      end;
      Inc(rightStart); // the left conversion byte was inserted before the right subtree
    end;
    if convRight <> 0 then begin
      Result := insertConversion(ctx, rightStart, convRight, outLen);
      if Result <> R_OK then begin
        exit;
      end;
    end;
    opByte := $80 or (computeTyp shl 5) or (op^.Code and $1F);
    InsertByte(ctx, startPos, opByte);
    Inc(outLen);
    typ := resTyp;
  end;
  Result := R_OK;
end;

function encodeExpr(var ctx: RBasicContext; const line: string; var pos, outLen: integer; var typ: integer): integer;
begin
  Result := encodeTerm(ctx, line, pos, outLen, 0, typ);
end;

procedure consumeOptionalComma(const line: string; var pos: integer);
begin
  skipSpace(line, pos);
  if peekChar(line, pos) = ',' then begin
    Inc(pos);
    skipSpace(line, pos);
  end;
end;

function encoderInt(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encodeINTExpr(ctx, line, pos, outLen);
end;

function encoderIntInt(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encodeINTExpr(ctx, line, pos, outLen);
  if Result <> R_OK then begin
    exit;
  end;
  Result := encodeCheck(line, pos, ',');
  if Result <> R_OK then begin
    exit;
  end;
  Result := encodeINTExpr(ctx, line, pos, outLen);
  if Result <> R_OK then begin
    exit;
  end;
end;

function encoderIntListFF(var ctx: RBasicContext; const line: string; var pos, outLen: integer; minCount: integer): integer;
var
  n: integer;
  c: char;
begin
  Result := R_OK;
  n := 0;
  repeat
    if n > 0 then begin
      consumeOptionalComma(line, pos);
    end;
    Result := encoderInt(ctx, line, pos, outLen);
    if Result <> R_OK then begin
      exit;
    end;
    Inc(n);
    c := peekCharNoSpace(line, pos);
    if IsCmdSep(c) then begin
      break;
    end;
  until n >= 255;
  if n < minCount then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  pushByte(ctx, $FF);
  Inc(outLen);
end;

function encoderInts(var ctx: RBasicContext; const line: string; var pos, outLen: integer; n: integer): integer;
var
  i: integer;
begin
  for i := 1 to n do begin
    if i > 1 then begin
      consumeOptionalComma(line, pos);
    end;
    Result := encoderInt(ctx, line, pos, outLen);
    if (Result <> R_OK) then begin
      exit;
    end;
  end;
end;

function encoderLNR(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encodeLineNR(ctx, line, pos);
  if (Result = R_OK) then begin
    Inc(outLen, 2);
  end;
end;

function encoderLNRs(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  n, lenPtr: integer;
  c: char;
begin
  n := 0;
  lenPtr := pushByte(ctx, 0);
  Inc(outLen);
  repeat
    if n >= 255 then begin
      Result := R_OUTOFRANGE;
      exit;
    end;
    Result := encodeLineNR(ctx, line, pos);
    if (Result <> R_OK) then begin
      exit;
    end;
    Inc(n);
    Inc(outLen, 2);
    c := peekCharNoSpace(line, pos);
    if (IsCmdSep(c)) then begin
      break;
    end;
    if (c <> ',') then begin
      Result := R_SYNTAXERROR;
      exit;
    end;
    Inc(pos); // consume ','
  until False;
  ctx.code[lenPtr] := n;
end;

function encoderRUN(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  c: char;
begin
  c := peekCharNoSpace(line, pos);
  if (not IsCmdSep(c)) then begin
    changeToken(ctx, $88);// RUN -> RUN lineNR
    Result := encoderLNR(ctx, line, pos, outLen);
  end
  else begin
    Result := R_OK;
  end;
end;

function encoderLDSV(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  c: char;
begin
  c := peekCharNoSpace(line, pos);
  if (not IsCmdSep(c)) then begin
    Result := encodeSTRExpr(ctx, line, pos, outLen);
  end
  else begin // Default name is ""
    pushByte(ctx, $19);
    pushByte(ctx, 0);
    Inc(outLen, 2);
    Result := R_OK;
  end;
end;

function encoderLDSV_A(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encodeVarRef(ctx, line, pos, outLen, False);
  if (Result <> R_OK) then begin
    exit;
  end;
  consumeOptionalComma(line, pos);
  Result := encoderLDSV(ctx, line, pos, outLen);
end;

function encoderWAIT(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  m: integer;
begin
  Result := R_OK;
  m := findToken(['TIME', 'MEM'], line, pos);
  case m of
    -1: begin
      Result := encoderIntListFF(ctx, line, pos, outLen, 2);
    end;
    0: begin // TIME
      Inc(pos, 4);
      changeToken(ctx, $92);
      Result := encoderInt(ctx, line, pos, outLen);
    end;
    1: begin // MEM
      Inc(pos, 3);
      changeToken(ctx, $91);
      Result := encoderIntListFF(ctx, line, pos, outLen, 2);
    end;
  end;
end;

function encoderLIST(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  tkPtr: integer;
  c: char;
begin
  Result := R_OK;
  if ctx.codeLen = 0 then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  tkPtr := ctx.codeLen - 1;
  c := peekCharNoSpace(line, pos);
  if (IsCmdSep(c)) then begin
    exit;
  end;
  ctx.code[tkPtr] := $94;// LIST -> LIST lineNR
  Result := encoderLNR(ctx, line, pos, outLen);
  if Result <> R_OK then begin
    exit;
  end;
  c := peekCharNoSpace(line, pos);
  if (IsCmdSep(c)) then begin
    exit;
  end;
  if (c <> '-') then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  Inc(pos); // consume '-'
  ctx.code[tkPtr] := $95;// LIST -> LIST lineNR-lineNR
  Result := encoderLNR(ctx, line, pos, outLen);
end;

function encoderOFF(var ctx: RBasicContext; const line: string; var pos, outLen: integer): boolean;
begin
  Result := findToken(['OFF'], line, pos) = 0;
  if (Result) then begin
    Inc(pos, 3);
    pushByte(ctx, $FF);
    Inc(outLen);
  end;
end;

function encoderCALLM(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  c: char;
begin
  Result := encoderInt(ctx, line, pos, outLen);
  if Result <> R_OK then begin
    exit;
  end;
  consumeOptionalComma(line, pos);
  c := peekCharNoSpace(line, pos);
  if not IsCmdSep(c) then begin
    Result := encodeVarRef(ctx, line, pos, outLen, False);
    if Result <> R_OK then begin
      exit;
    end;
  end;
  pushByte(ctx, $FF);
  Inc(outLen);
  Result := R_OK;
end;

function encoderREM(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encodeStringConst(ctx, line, pos, outLen, False, False, #0);
end;

function encoderSOUND(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  i: integer;
begin
  Result := R_OK;
  if (encoderOFF(ctx, line, pos, outLen)) then begin
    exit;
  end;
  Result := encoderInt(ctx, line, pos, outLen); // Channel NR
  if Result <> R_OK then begin
    exit;
  end;
  consumeOptionalComma(line, pos);
  if (encoderOFF(ctx, line, pos, outLen)) then begin
    exit;
  end;
  for i := 1 to 4 do begin // Envelope Volume TG Freq
    consumeOptionalComma(line, pos);
    Result := encoderInt(ctx, line, pos, outLen);
    if Result <> R_OK then begin
      exit;
    end;
  end;
end;

function encoderNOISE(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := R_OK;
  if (encoderOFF(ctx, line, pos, outLen)) then begin
    exit;
  end;
  Result := encoderInts(ctx, line, pos, outLen, 2); // Envelope Volume
end;

function encoderENVELOPE(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  lenPtr, n: integer;
  c: char;
begin
  Result := encoderInt(ctx, line, pos, outLen);  // ENV number
  if (Result <> R_OK) then begin
    exit;
  end;
  lenPtr := pushByte(ctx, 0);
  Inc(outLen);
  n := 0;
  consumeOptionalComma(line, pos);
  repeat
    Result := encoderInt(ctx, line, pos, outLen);  // V
    if (Result <> R_OK) then begin
      exit;
    end;
    c := peekCharNoSpace(line, pos);
    if (IsCmdSep(c)) then begin
      // Final single <V>; no FF marker is needed.
      break;
    end;
    Result := encodeCheck(line, pos, ',');
    if (Result <> R_OK) then begin
      exit;
    end;
    Result := encoderInt(ctx, line, pos, outLen); // T
    if (Result <> R_OK) then begin
      exit;
    end;
    if n >= 255 then begin
      Result := R_OUTOFRANGE;
      exit;
    end;
    Result := encodeCheck(line, pos, ';');
    if (Result <> R_OK) then begin
      exit;
    end;
    Inc(n);
    c := peekCharNoSpace(line, pos);
    if (IsCmdSep(c)) then begin
      pushByte(ctx, $FF);
      Inc(outLen);
      break;
    end;
  until False;
  ctx.code[lenPtr] := n;
  Result := R_OK;
end;

function encoderMODE(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  c: char;
  m: integer;
begin
  Result := R_OK;
  c := getCharNoSpace(line, pos);
  if not CharInSet(c, ['0'..'9']) then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  if c > '7' then begin
    Result := R_OUTOFRANGE;
    exit;
  end;
  if c = '0' then begin
    m := $FF;
  end
  else begin
    m := (Ord(c) - Ord('1')) * 2;
    c := peekCharNoSpace(line, pos);
    if c = 'A' then begin
      Inc(pos); // consume 'A'
      m := m or 1;
    end;
  end;
  pushByte(ctx, m);
  Inc(outLen);
end;

function encoderDOT(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encoderIntInt(ctx, line, pos, outLen);
  if Result = R_OK then begin
    consumeOptionalComma(line, pos);
    Result := encoderInt(ctx, line, pos, outLen);
  end;
end;

function encoderDRAWFILL(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encoderIntInt(ctx, line, pos, outLen);
  if Result = R_OK then begin
    consumeOptionalComma(line, pos);
    Result := encoderIntInt(ctx, line, pos, outLen);
    if Result = R_OK then begin
      consumeOptionalComma(line, pos);
      Result := encoderInt(ctx, line, pos, outLen);
    end;
  end;
end;

function encoderCOLOR(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encoderInts(ctx, line, pos, outLen, 4);
end;

function encoderDATA(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encodeStringConst(ctx, line, pos, outLen, False, False, #0);
end;

function encoderREAD(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  lenPtr, n, vt: integer;
  c: char;
begin
  Result := R_OK;
  lenPtr := pushByte(ctx, 0);
  Inc(outLen);
  n := 0;
  repeat
    if n >= 255 then begin
      Result := R_OUTOFRANGE;
      exit;
    end;
    Result := encodeVarRef(ctx, line, pos, outLen, False, vt);
    if Result <> R_OK then begin
      exit;
    end;
    Inc(n);
    c := peekCharNoSpace(line, pos);
    if c = ',' then begin
      Inc(pos);
    end
    else begin
      break;
    end;
  until False;
  ctx.code[lenPtr] := n;
end;

function encoderLET(var ctx: RBasicContext; const line: string; var pos, outLen: integer; out vt: integer): integer;
begin
  Result := encodeVarRef(ctx, line, pos, outLen, False, vt);
  if Result <> R_OK then begin
    exit;
  end;
  Result := encodeCheck(line, pos, '=');
  if Result <> R_OK then begin
    exit;
  end;
  case vt of
    0: begin
      Result := encodeFPTExpr(ctx, line, pos, outLen);
    end;
    1: begin
      Result := encodeINTExpr(ctx, line, pos, outLen);
    end;
    2: begin
      Result := encodeSTRExpr(ctx, line, pos, outLen);
    end;
    else begin
      Result := R_TYPEMISMATCH;
    end;
  end;
end;

function encoderLET(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  vt: integer;
begin
  Result := encoderLET(ctx, line, pos, outLen, vt);
end;

function encoderINPUT(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  c: char;
begin
  c := peekCharNoSpace(line, pos);
  if c = '"' then begin
    changeToken(ctx, $A1); // INPUT with string prompt
    Result := encodeStrExpr(ctx, line, pos, outLen);
    if (Result <> R_OK) then begin
      exit;
    end;
    Result := encodeCheck(line, pos, ';');
    if (Result <> R_OK) then begin
      exit;
    end;
  end;
  Result := encoderREAD(ctx, line, pos, outLen);
end;

function encoderIF(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  tokPtr, t, gapPos, stmtLen: integer;
begin
  Result := R_SYNTAXERROR;
  if ctx.codeLen = 0 then begin
    exit;
  end;
  tokPtr := ctx.codeLen - 1; // token was emitted by encodeCommand
  Result := encodeBOOLExpr(ctx, line, pos, outLen);
  if (Result <> R_OK) then begin
    exit;
  end;
  t := findToken(['THEN', 'GOTO'], line, pos);
  if t < 0 then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  Inc(pos, 4);
  if t = 1 then begin // IF <bool> GOTO <linenr>
    ctx.code[tokPtr] := $A7;
    Result := encoderLNR(ctx, line, pos, outLen);
  end
  else begin // IF <bool> THEN ...
    skipSpace(line, pos);
    if IsNumber(peekChar(line, pos)) then begin
      ctx.code[tokPtr] := $A8; // IF <bool> THEN <linenr>
      Result := encoderLNR(ctx, line, pos, outLen);
    end
    else begin
      // IF <bool> THEN <statement>: emit statement length byte first.
      gapPos := pushByte(ctx, 0);
      Inc(outLen);
      Result := encodeCommand(ctx, line, pos, outLen);
      if Result <> R_OK then begin
        exit;
      end;
      stmtLen := ctx.codeLen - gapPos - 1;
      if stmtLen > 255 then begin
        Result := R_OUTOFRANGE;
        exit;
      end;
      ctx.code[gapPos] := stmtLen;
      Result := R_OK;
    end;
  end;
end;

function encoderFOR(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  vt, t: integer;
begin
  Result := encoderLET(ctx, line, pos, outLen, vt);
  if (Result <> R_OK) then begin
    exit;
  end;
  if vt = 2 then begin
    Result := R_TYPEMISMATCH;
    exit;
  end;
  t := findToken(['TO'], line, pos);
  if t < 0 then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  Inc(pos, 2);
  if vt = 0 then begin
    Result := encodeFPTExpr(ctx, line, pos, outLen);
  end
  else begin
    Result := encodeINTExpr(ctx, line, pos, outLen);
  end;
  if Result <> R_OK then begin
    exit;
  end;
  t := findToken(['STEP'], line, pos);
  if t = 0 then begin
    Inc(pos, 4);
    if vt = 0 then begin
      Result := encodeFPTExpr(ctx, line, pos, outLen);
    end
    else begin
      Result := encodeINTExpr(ctx, line, pos, outLen);
    end;
    if Result <> R_OK then begin
      exit;
    end;
  end
  else begin
    pushByte(ctx, $FF);
    Inc(outLen);
  end;
  Result := R_OK;
end;

function encoderNEXT(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  vt: integer;
  c: char;
begin
  Result := R_OK;
  c := peekCharNoSpace(line, pos);
  if (IsCmdSep(c)) then begin
    exit;
  end;
  changeToken(ctx, $AC); // NEXT -> NEXT var
  Result := encodeVarRef(ctx, line, pos, outlen, False, vt);
  if (Result <> R_OK) then begin
    exit;
  end;
  if vt = 2 then begin
    Result := R_TYPEMISMATCH;
  end;
end;

function encoderON(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  tokPtr, t: integer;
begin
  Result := R_SYNTAXERROR;
  if ctx.codeLen = 0 then begin
    exit;
  end;
  tokPtr := ctx.codeLen - 1;
  Result := encoderInt(ctx, line, pos, outlen);
  if (Result <> R_OK) then begin
    exit;
  end;
  consumeOptionalComma(line, pos);
  t := findToken(['GOTO', 'GOSUB'], line, pos);
  if t < 0 then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  if t = 0 then begin // GOTO
    Inc(pos, 4);
  end
  else begin // GOSUB
    Inc(pos, 5);
    ctx.code[tokPtr] := $AF;
  end;
  Result := encoderLNRs(ctx, line, pos, outLen);
end;

function encoderPRINT(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
var
  lenPtr, n, typePtr, typ: integer;
  c: char;
begin
  Result := R_OK;
  lenPtr := pushByte(ctx, 0);
  Inc(outLen);
  n := 0;
  c := peekCharNoSpace(line, pos);
  if IsCmdSep(c) then begin
    ctx.code[lenPtr] := 0;
    exit;
  end;
  repeat
    if n >= 255 then begin
      Result := R_OUTOFRANGE;
      exit;
    end;
    Inc(n);
    typePtr := pushByte(ctx, 0);
    Inc(outLen);
    Result := encodeNotBoolExprTyp(ctx, line, pos, outLen, typ);
    if (Result <> R_OK) then begin
      exit;
    end;
    ctx.code[typePtr] := (typ and $0F) shl 4;
    c := peekCharNoSpace(line, pos);
    if IsCmdSep(c) then begin
      pushByte(ctx, $FF);
      Inc(outLen);
      break;
    end;
    if (c <> ',') and (c <> ';') then begin
      Result := R_SYNTAXERROR;
      exit;
    end;
    Inc(pos);
    pushByte(ctx, Ord(c));
    Inc(outLen);
    c := peekCharNoSpace(line, pos);
    if IsCmdSep(c) then begin
      break;
    end;
  until False;
  ctx.code[lenPtr] := n;
end;

function encoderDIM(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := encoderREAD(ctx, line, pos, outLen);
end;

function encoderImmediateOnly(var ctx: RBasicContext; const line: string; var pos, outLen: integer): integer;
begin
  Result := R_IMMEDIATEONLY;
end;

function encodeCommand(var ctx: RBasicContext; const line: string; var pos: integer; var lineLen: integer): integer;
var
  c: char;
  cmdPos: integer;
  token: integer;
begin
  c := peekCharNoSpace(line, pos);
  if c = #0 then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  cmdPos := pos;
  token := findBasicToken(line, cmdPos);
  if token < 0 then begin
    // Implicit LET / assignment token (#A5)
    pushByte(ctx, $A5);
    Inc(lineLen);
    Result := encoderLET(ctx, line, pos, lineLen);
  end
  else begin
    Result := R_OK;
    with TOKENS[token] do begin
      Inc(pos, length(Name));
      pushByte(ctx, token);
      Inc(lineLen);
      if (encoder <> nil) then begin
        Result := encoder(ctx, line, pos, lineLen);
      end;
    end;
  end;
end;

function encodeConstant(var ctx: RBasicContext; const line: string; var pos, outLen: integer; const typ: integer): integer;
var
  c: char;
begin
  case typ of
    $0: begin
      Result := encodeFPTConst(ctx, line, pos, outLen);
    end;
    $1: begin
      c := peekCharNoSpace(line, pos);
      if c = '#' then begin
        Result := encodeHexConst(ctx, line, pos, outLen);
      end
      else begin
        Result := encodeINTConst(ctx, line, pos, outLen);
      end;
    end;
    $2: begin
      c := peekCharNoSpace(line, pos);
      if c = '"' then begin
        Result := encodeStringConst(ctx, line, pos, outLen, True, True, '"');
      end
      else begin
        Result := encodeStringConst(ctx, line, pos, outLen, False, True, ',');
      end;
    end;
  end;
end;

function encodeLineNR(var ctx: RBasicContext; const line: string; var pos: integer): integer;
var
  lineNR: integer;
begin
  skipSpace(line, pos);
  lineNR := getLineNR(line, pos);
  if (lineNR < 0) then begin
    Result := R_SYNTAXERROR;
    exit;
  end;
  if (lineNR = 0) or (lineNR > 65535) then begin
    Result := R_OUTOFRANGE;
    exit;
  end;
  pushWord(ctx, lineNr);
  Result := R_OK;
end;

function encodeLine(var ctx: RBasicContext; const line: string; var pos: integer): integer;
var
  lineLenPtr, lineLen: integer;
  c: char;
begin
  pos := 1;
  lineLenPtr := pushByte(ctx, 0);
  Result := encodeLineNR(ctx, line, pos);
  if (Result <> R_OK) then begin
    exit;
  end;
  lineLen := 2; // line number bytes
  repeat
    Result := encodeCommand(ctx, line, pos, lineLen);
    if (Result <> R_OK) then begin
      exit;
    end;
    c := getCharNoSpace(line, pos);
    if c = #0 then begin
      break;
    end;
    if c <> ':' then begin
      Result := R_SYNTAXERROR;
      exit;
    end;
  until False;
  lineLen := ctx.codeLen - lineLenPtr - 1;
  if lineLen > $7F then begin
    Result := R_OUTOFRANGE;
    exit;
  end;
  ctx.code[lineLenPtr] := lineLen and $FF;
  Result := R_OK;
end;

procedure encodeSymbolTable(var ctx: RBasicContext);
var
  i, j: integer;
  v: VariableRef;
  t: byte;

  procedure putData(b: byte);
  begin
    with ctx do begin
      if dataLen >= Length(Data) then begin
        SetLength(Data, Length(Data) + 4096);
      end;
      Data[dataLen] := b;
      Inc(dataLen);
    end;
  end;

begin
  ctx.dataLen := 0;
  for i := Low(ctx.vars) to High(ctx.vars) do begin
    v := ctx.vars[i];
    if Length(v.Name) > 14 then begin
      SetLength(v.Name, 14);
    end;
    t := ((v.typ and $0F) shl 4) or (Length(v.Name) and $0F);
    putData(t);
    for j := 1 to Length(v.Name) do begin
      putData(Ord(v.Name[j]));
    end;
    if v.hasVal then begin
      putData(4);
      for j := 0 to 3 do begin
        putData(v.val.b[j]);
      end;
    end
    else begin
      putData(2);
      putData((v.ref shr 8) and $FF);
      putData(v.ref and $FF);
    end;
  end;
  putData(0); // symbol table terminator
end;

function BASIC_encode(const src: TStrings; out codeSeg, dataSeg: RSegment): integer;
var
  ctx: RBasicContext;
  line: string;
  pos: integer;
begin
  Result := R_OK;
  encodeError := '';
  Segment_init(codeSeg, 0);
  Segment_init(dataSeg, 0);
  with ctx do begin
    codeLen := 0;
    dataLen := 0;
    codePos := 0;
    reqType := 0;
    SetLength(code, 64 * 1024);
    SetLength(Data, 64 * 1024);
    SetLength(Lines, 0);
    SetLength(vars, 0);
    repeat
      line := getLine(src, codePos);
      if (line <> '') then begin
        pos := 0;
        Result := encodeLine(ctx, line, pos);
        if (Result <> R_OK) then begin
          if (Result >= 1) and (Result <= High(ENCODE_ERRORS)) then begin
            encodeError := ENCODE_ERRORS[Result] + ' @' + IntToStr(pos) + ' in ' + line;
          end
          else begin
            encodeError := 'ERROR ' + IntToStr(Result) + ' @' + IntToStr(pos) + ' in ' + line;
          end;
          exit;
        end;
      end;
    until (line = '');
    pushByte(ctx, 0); // program terminator
    encodeSymbolTable(ctx);
    Segment_init(codeSeg, ctx.codeLen);
    if ctx.codeLen > 0 then begin
      Move(ctx.code[0], codeSeg.Data[0], ctx.codeLen);
    end;
    Segment_init(dataSeg, ctx.dataLen);
    if ctx.dataLen > 0 then begin
      Move(ctx.Data[0], dataSeg.Data[0], ctx.dataLen);
    end;
  end;
  Result := R_OK;
  encodeError := '';
end;

procedure InitIMP();
var
  ch: char;
begin
  for ch := 'A' to 'Z' do begin
    IMP[ch] := 0;
  end;
end;

{$include basic_tokens.inc}

procedure InitSettings();
begin
  Settings_DAIOriginal(Settings);
end;

initialization
  encodeError := '';
  InitIMP();
  InitTokens();
  InitFuncs();
  InitOpers();
  InitSettings();
end.
