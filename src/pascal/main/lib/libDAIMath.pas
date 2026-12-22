(* Copyright (C) 2020-2021 Enrico Croce - AGPL >= 3.0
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
unit libDAIMath;

{$mode objfpc}{$H+}

interface

uses
  libTools,
  Classes, Math, SysUtils;

type

  PVariableVal = ^VariableVal;
  VariableVal = record
    case integer of
      0: (b: array[0..3] of byte);
      1: (i: int32);
  end;

procedure decodeFPT(const v: VariableVal; out sm, se: boolean; out e, c: integer; out m: double);
function decodeDouble(const v: VariableVal): double;

function DAIFPT2string(const v: VariableVal): string;
function DAIINT2int32(const v: VariableVal; var i: int32): boolean;
function DAIFPT2single(const v: VariableVal; var s: single): boolean;
function single2DAIFPT(const s: single; out v: VariableVal): boolean;

implementation

var
  CST_V: array[0..6] of double;
  CST_P: array[0..6] of integer = (0, 0, 1, 2, 4, 9, 19);

type
  RSingle = record
    case integer of
      0: (b: array[0..3] of byte);
      1: (i: int32);
      2: (s: single);
  end;

function decodeDouble(const v: VariableVal): double;
var
  s: boolean;
  e, m: integer;
begin
  s := (v.b[3] and $80) <> 0;
  e := v.b[3] and $7f;
  m := v.i and $00FFFFFF;
  if (e > $40) then begin
    e := -(e xor $7F + 1);
  end;
  e := e - 24;
  Result := m * IntPower(2, e);
  if (s) then begin
    Result := -Result;
  end;
end;

procedure decodeFPT(const v: VariableVal; out sm, se: boolean; out e, c: integer; out m: double);
var
  f: boolean;
  i: integer;
begin
  sm := (v.b[3] and $80) <> 0;
  e := v.b[3] and $7f;
  c := 0;
  se := (e > $40);
  if (se) then begin
    e := (e xor $7F) + 1;
  end;
  m := (v.i and $00FFFFFF) / IntPower(2, 24);
  for i := 0 to 6 do begin
    f := (e and $01) <> 0;
    e := e shr 1;
    if (f) then begin
      c := c + CST_P[i];
      if se then begin
        m := m / CST_V[i];
      end
      else begin
        m := m * CST_V[i];
      end;
    end;
  end;
  if not se then begin
    while (m >= 1.0) do begin
      m := m * 0.1;
      Inc(c);
    end;
  end
  else begin
    c := -c;
    while (m < 0.1) do begin
      m := m * 10.0;
      Inc(c);
    end;
  end;
end;

procedure trimZeros(var s: string; keepZero: boolean);
var
  len: integer;
begin
  len := length(s);
  while (len > 0) and (s[len] = '0') do begin
    Dec(len);
  end;
  if (len > 0) and (s[len] = '.') then begin
    if (keepZero) then begin
      Inc(len);
    end
    else begin
      Dec(len);
    end;
  end;
  SetLength(s, len);
end;

function decodeDigits(m: double; c, n: integer): string;
var
  i: integer;
begin
  Result := '';
  for i := 1 to n do begin
    m := frac(m) * 10;
    Result := Result + chr(Ord('0') + trunc(m));
    if (c = i) then begin
      Result := Result + '.';
    end;
  end;
end;

function DAIFPT2string(const v: VariableVal): string;
var
  sm, se: boolean;
  e, c: integer;
  m: double;
  n: integer;
begin
  if v.i = 0 then begin
    Result := '0.0';
    exit;
  end;
  decodeFPT(v, sm, se, e, c, m);
  if (sm) then begin
    Result := '-';
  end
  else begin
    Result := '';
  end;
  n := 7;
  if (c >= 0) and (c <= 6) then begin
    if (c <= 0) then begin
      Result := Result + '0.';
    end;
    while ((c < 0) and (n > 1)) do begin
      Result := Result + '0';
      Inc(c);
      Dec(n);
    end;
    Result := Result + decodeDigits(m, c, n);
    trimZeros(Result, True);
  end
  else begin
    Result := Result + decodeDigits(m, 1, n);
    trimZeros(Result, False);
    Result := Result + 'E';
    Result := Result + IntToStr(c - 1);
  end;
end;

function DAIINT2int32(const v: VariableVal; var i: int32): boolean;
begin
  i := v.i;
  Result := True;
end;

function DAIFPT2single(const v: VariableVal; var s: single): boolean;
var
  de, se: integer;
  dm, sm: integer;
  ss, ds: boolean;
  r: RSingle;
begin
  r.i := 0;
  if (v.i <> 0) then begin
    ds := (v.b[3] and $80) <> 0;
    de := v.b[3] and $7f;
    dm := v.i and $00FFFFFF;
    ss := ds;
    // DAI mantissa = 0.1xxxxx  -> IEEE mantissa 1.xxxxxx (mantissa * 2, exp - 1)
    if (de > $40) then begin
      de := -(de xor $7F + 1);
    end;
    se := de + 127 - 1;
    sm := dm and $007FFFFF;
    r.i := sm;
    if ss then begin
      r.b[3] := $80;
    end;
    r.b[3] := r.b[3] or ((se shr 1) and $7F);
    r.b[2] := r.b[2] or ((se and 1) shl 7);
  end;
  s := r.s;
  Result := True;
end;

function single2DAIFPT(const s: single; out v: VariableVal): boolean;
var
  de, se: integer;
  dm, sm: integer;
  ss, ds: boolean;
  r: RSingle;
begin
  v.i := 0;
  r.s := s;
  Result := False;
  if r.i <> 0 then begin
    ss := (r.b[3] and $80) <> 0;
    se := ((r.b[3] and $7f) shl 1) or (r.b[2] shr 7);
    if (se = $FF) then begin
      exit;
    end;
    ds := ss;
    if (se <> 0) then begin
      sm := r.i and $007FFFFF;
      dm := sm or $00800000;
      de := se - 127 + 1;
      if (de > 63) or (de < -64) then begin
        exit;
      end;
    end
    else begin
      dm := sm;
      de := 0;
    end;
    v.i := dm;
    if ds then begin
      v.b[3] := $80;
    end;
    v.b[3] := v.b[3] or (de and $7F);
  end;
  Result := True;
end;

initialization
  CST_V[0] := IntPower(2, 1) / IntPower(10, 0);
  CST_V[1] := IntPower(2, 2) / IntPower(10, 0);
  CST_V[2] := IntPower(2, 4) / IntPower(10, 1);
  CST_V[3] := IntPower(2, 8) / IntPower(10, 2);
  CST_V[4] := IntPower(2, 16) / IntPower(10, 4);
  CST_V[5] := IntPower(2, 32) / IntPower(10, 9);
  CST_V[6] := IntPower(2, 64) / IntPower(10, 19);
end.
