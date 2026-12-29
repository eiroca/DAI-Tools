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
unit libTools;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics;

const
  MAX_ADDR = 64 * 1024 - 1;

const
  HEXNUM: TSysCharSet = ['0'..'9', 'A'..'F'];

type
  EDumpType = (
    dUnknown,
    dDAI, // Example line: 'BFF0 00 00 B8 36 00 00 AF 36 00 00 9F 36 00 00 80 36'
    dApple2, // Example line: 'BFF0: 00 00 B8 36 00 00 AF 36 00 00 9F 36 00 00 80 36'
    dMAME// Example line: 'BFF0: 00 00 B8 36 00 00 AF 36 00 00 9F 36 00 00 80 36 ................'
    );

  PSegment = ^RSegment;

  RSegment = record
    Name: string;
    size: uint32;
    addr: uint16;
    entrypoint: uint16;
    segType: uint16;
    Data: array of byte;
    auxData: array of byte;
    info: string;
  end;

procedure Segment_init(out seg: RSegment; const aSize: integer = (MAX_ADDR + 1));
procedure Segment_resize(var seg: RSegment; const aSize: integer);
procedure Segment_copy(const src: RSegment; out dst: RSegment);
procedure Segment_copyRange(const src: RSegment; out dst: RSegment; const addr, len: integer);
procedure Segment_xor(const srcA, srcB: RSegment; out dst: RSegment);
procedure Segment_diff(const srcA, srcB: RSegment; out sPos, ePos: integer);
procedure Segment_slice(var seg: RSegment; const minAddr, maxAddr: integer);
function Segment_metadataPath(const outPath: string): string;
procedure Segment_writeMetadata(var seg: RSegment; const path: string);
procedure Segment_split(var seg: RSegment; var oddseg, evenseg: RSegment);
function Segment_text(var seg: RSegment; Lines: TStringList; const headerFmt, prefixFmt, byteFmt, separator: string): boolean;

function Dump_detect(const Lines: TStringList): EDumpType;
function Dump_decode(const Lines: TStringList; var seg: RSegment): boolean;

implementation

uses
  StrUtils, Math, jsonConf;

const
  MAX_LOOK_HEAD = 10;
  DUMP_SIGN: array [EDumpType] of integer = (0, %11110111111111, %1111011011111111, %111101011011111111);
  DUMP_MASK: array [EDumpType] of integer = (0, %11111111111111, %1111111111111111, %111111111111111111);
  DUMP_ODAT: array [EDumpType] of integer = (0, 2, 3, 4);
  DUMP_MLEN: array [EDumpType] of integer = (0, $FFFF, $FFFF, 16);

const
  N_LOADADDR: unicodestring = '/LoadAddress';
  N_ENDADDR: unicodestring = '/LastAddress';
  N_ENTRYPOINT: unicodestring = '/EntryPoint';
  N_TYPE: unicodestring = '/Type';
  N_LENGTH: unicodestring = '/Length';
  N_INFO: unicodestring = '/Info';

procedure Segment_init(out seg: RSegment; const aSize: integer = (MAX_ADDR + 1));
begin
  with seg do begin
    addr := 0;
    size := aSize;
    entrypoint := 0;
    segType := 0;
    info := '';
    SetLength(auxData, 0);
    SetLength(Data, size);
  end;
end;

procedure Segment_resize(var seg: RSegment; const aSize: integer);
begin
  if (seg.size <> aSize) or (Length(seg.Data) <> aSize) then begin
    with seg do begin
      size := aSize;
      SetLength(Data, size);
    end;
  end;
end;

procedure _copyseg(var srcseg: RSegment; out dstseg: RSegment; offset, step, len: integer);
var
  adr, pos: integer;
begin
  dstseg.addr := srcseg.addr;
  SetLength(dstseg.auxData, 0);
  Segment_resize(dstseg, len);
  pos := 0;
  adr := offset;
  while (pos < len) do begin
    dstseg.Data[pos] := srcseg.Data[adr];
    Inc(pos);
    Inc(adr, step);
  end;
end;

procedure Segment_split(var seg: RSegment; var oddseg, evenseg: RSegment);
var
  oddOff, evenOff: integer;
  oddLen, evenLen: integer;
begin
  if (seg.size = 0) then begin
    Segment_resize(oddseg, 0);
    oddseg.addr := seg.addr;
    Segment_resize(evenseg, 0);
    evenseg.addr := seg.addr;
    exit;
  end;
  // Index of the first odd/even absolute address in Data
  if odd(seg.addr) then begin
    oddOff := 0;
  end
  else begin
    oddOff := 1;
  end;
  evenOff := 1 - oddOff;
  if (seg.size > oddOff) then begin
    oddLen := (seg.size - oddOff + 1) div 2;
  end
  else begin
    oddLen := 0;
  end;
  if (seg.size > evenOff) then begin
    evenLen := (seg.size - evenOff + 1) div 2;
  end
  else begin
    evenLen := 0;
  end;
  _copyseg(seg, oddseg, oddOff, 2, oddLen);
  _copyseg(seg, evenseg, evenOff, 2, evenLen);
end;

function Segment_text(var seg: RSegment; Lines: TStringList; const headerFmt, prefixFmt, byteFmt, separator: string): boolean;
var
  endAddr: integer;
  i, sAdr, len, cPos: integer;
  s: string;
begin
  Result := True;
  if (seg.size = 0) then begin
    exit;
  end;
  endAddr := integer(seg.addr) + integer(seg.size) - 1;
  sAdr := seg.addr;
  cPos := 0;
  Lines.Add(Format(headerFmt, [seg.addr, endAddr]));
  while (sAdr <= endAddr) do begin
    s := Format(prefixFmt, [sAdr]);
    len := $10 - (sAdr and $000F);
    Inc(sAdr, len);
    if (sAdr > endAddr) then begin
      len := len - (sAdr - endAddr) + 1;
    end;
    for i := 0 to len - 1 do begin
      if (i > 0) then begin
        s := s + separator;
      end;
      s := s + Format(byteFmt, [seg.Data[cPos]]);
      Inc(cPos);
    end;
    Lines.Add(s);
  end;
end;

procedure Segment_copy(const src: RSegment; out dst: RSegment);
begin
  dst := src;
end;

procedure Segment_copyRange(const src: RSegment; out dst: RSegment; const addr, len: integer);
begin
  dst := src;
  if (len <= 0) then begin
    dst.addr := addr;
    dst.size := 0;
    SetLength(dst.Data, 0);
  end
  else begin
    Segment_slice(dst, addr, addr + len - 1);
  end;
end;

procedure Segment_xor(const srcA, srcB: RSegment; out dst: RSegment);
var
  i, len: integer;
begin
  len := Min(srcA.size, srcB.size);
  Segment_init(dst, len);
  dst.addr := srcA.addr;
  for i := 0 to len - 1 do begin
    dst.Data[i] := srcA.Data[i] xor srcB.Data[i];
  end;
end;

procedure Segment_diff(const srcA, srcB: RSegment; out sPos, ePos: integer);
var
  i, len: integer;
begin
  len := Min(srcA.size, srcB.size);
  sPos := 0;
  for i := 0 to len - 1 do begin
    if (srcA.Data[i] <> srcB.Data[i]) then begin
      sPos := i;
      break;
    end;
  end;
  ePos := sPos;
  for i := len - 1 downto sPos + 1 do begin
    if (srcA.Data[i] <> srcB.Data[i]) then begin
      ePos := i;
      break;
    end;
  end;
end;

procedure Segment_slice(var seg: RSegment; const minAddr, maxAddr: integer);
var
  oldAddr, srcPos, len: integer;
begin
  oldAddr := seg.addr;
  if (maxAddr < minAddr) then begin
    len := 0;
  end
  else begin
    len := maxAddr - minAddr + 1;
  end;
  srcPos := minAddr - oldAddr;
  if (srcPos < 0) then begin
    srcPos := 0;
  end;
  if (srcPos > Length(seg.Data)) then begin
    srcPos := Length(seg.Data);
  end;
  if (len > (Length(seg.Data) - srcPos)) then begin
    len := Length(seg.Data) - srcPos;
  end;
  if (len < 0) then begin
    len := 0;
  end;
  seg.addr := minAddr;
  seg.size := len;
  seg.Data := Copy(seg.Data, srcPos, len);
end;

function Segment_metadataPath(const outPath: string): string;
var
  dir: string;
begin
  dir := ExtractFileDir(outPath);
  if (dir <> '') then begin
    Result := IncludeTrailingPathDelimiter(dir) + 'metadata.json';
  end
  else begin
    Result := 'metadata.json';
  end;
end;

procedure Segment_writeMetadata(var seg: RSegment; const path: string);
var
  conf: TJsonConfig;
  aName: unicodestring;
  sa, ea: integer;
  sLoad, sEnd, sEntry: string;
begin
  conf := TJSONConfig.Create(nil);
  try
    conf.Filename := path;
    conf.Formatted := True;
    aName := seg.Name;
    if (aName = '') then begin
      aName := 'segment';
    end;
    sa := seg.addr;
    ea := seg.addr + seg.size - 1;
    sLoad := Format('$%.4x', [sa]);
    sEnd := Format('$%.4x', [ea]);
    if (Seg.entrypoint > 0) then begin
      sEntry := Format('$%.4x', [seg.entrypoint]);
    end
    else begin
      sEntry := '';
    end;
    conf.SetDeleteValue(aName + N_LOADADDR, sLoad, '');
    conf.SetDeleteValue(aName + N_ENDADDR, sEnd, '');
    conf.SetDeleteValue(aName + N_LENGTH, seg.size, 0);
    conf.SetDeleteValue(aName + N_ENTRYPOINT, sEntry, '');
    conf.SetDeleteValue(aName + N_TYPE, seg.segType, 0);
    conf.SetDeleteValue(aName + N_INFO, seg.info, '');
  finally
    conf.Free;
  end;
end;

function _readBound(conf: TJsonConfig; Name: unicodestring; def: integer; min: integer; max: integer): integer;
begin
  Result := conf.GetValue(Name, def);
  if (Result < min) then begin
    Result := min;
  end
  else if (Result > max) then begin
    Result := max;
  end;
end;

function _readAddrBound(conf: TJsonConfig; const Name: unicodestring; def: integer; min: integer; max: integer): integer;
var
  s: unicodestring;
  v: integer;
begin
  Result := def;
  s := conf.GetValue(Name, '');
  if (s <> '') then begin
    if TryStrToInt(UTF8Encode(s), v) then begin
      Result := v;
    end;
  end;
  if (Result < min) then begin
    Result := min;
  end
  else if (Result > max) then begin
    Result := max;
  end;
end;

procedure Segment_loadMetadata(var seg: RSegment; const path: string);
var
  conf: TJsonConfig;
  aName: unicodestring;
begin
  conf := TJSONConfig.Create(nil);
  try
    conf.Filename := path;
    conf.Formatted := True;
    aName := seg.Name;
    if (aName = '') then begin
      aName := 'segment';
    end;
    with seg do begin
      addr := _readAddrBound(conf, aName + N_LOADADDR, addr, 0, MAX_ADDR);
      entrypoint := _readAddrBound(conf, aName + N_ENTRYPOINT, entrypoint, 0, MAX_ADDR);
      segType := conf.GetValue(aName + N_TYPE, segType);
      size := _readBound(conf, aName + N_LENGTH, size, 0, MAX_ADDR + 1);
      SetLength(Data, size);
    end;
  finally
    conf.Free;
  end;
end;

// Returns True if `s` looks like a valid UT hex dump line.
function _isValidLine(const s: string): boolean;
var
  i: integer;
  c: char;
begin
  Result := False;
  if (Length(s) < 7) then begin
    exit;
  end;
  for i := 1 to 7 do begin
    c := s[i];
    if i = 5 then begin
      if (c <> ' ') then begin
        exit;
      end;
    end
    else if not CharInSet(c, HEXNUM) then begin
      exit;
    end;
  end;
  Result := True;
end;

function _sign_is(const sign: integer; t: EDumpType): boolean; inline;
begin
  if (sign and DUMP_MASK[t]) = DUMP_SIGN[t] then begin
    Result := True;
  end
  else begin
    Result := False;
  end;
end;

function _dump_signature(const s: string): integer;
var
  i, ln: integer;
  v: integer;
begin
  Result := 0;
  ln := Min(9, length(s));
  for i := 0 to ln - 1 do begin
    case (s[i + 1]) of
      '0'..'9', 'A'..'Z': begin
        v := 3;
      end;
      ':': begin
        v := 2;
      end;
      ' ': begin
        v := 1;
      end;
      else begin
        v := 0;
      end;
    end;
    Result := Result or (v shl (i * 2));
  end;
end;

function Dump_detect(const Lines: TStringList): EDumpType;
var
  i, n: integer;
  sign: integer;
  s: string;
  t: EDumpType;
begin
  Result := dUnknown;
  n := min(MAX_LOOK_HEAD, Lines.Count);
  for i := 0 to n - 1 do begin
    s := Lines[i];
    sign := _dump_signature(s);
    for t in EDumpType do begin
      if t = dUnknown then begin
        continue;
      end;
      if _sign_is(sign, t) then begin
        Result := t;
        exit;
      end;
    end;
  end;
end;

function _dump_decode(const Lines: TStringList; var seg: RSegment; dt: EDumpType): boolean;
var
  s, bStr: string;
  b, pos, len: integer;
  numByte, addr: integer;
  minAddr, maxAddr: integer;
  maxLen: integer;
  sign: integer;
  gotData: boolean;
begin
  Result := False;
  minAddr := MaxInt;
  maxAddr := -1;
  gotData := False;
  try
    maxLen := DUMP_MLEN[dt];
    for s in Lines do begin
      sign := _dump_signature(s);
      if not _sign_is(sign, dt) then begin
        continue;
      end;
      if not TryStrToInt('$' + Copy(s, 1, 4), addr) then begin
        continue;
      end;
      if (addr < 0) or (addr > MAX_ADDR) or (addr >= Length(seg.Data)) then begin
        continue;
      end;
      len := Length(s);
      if (dt = dMAME) then begin
        maxLen := 16 - (addr and $F); // Avoid to read ASCII if present
      end;
      pos := 4 + DUMP_ODAT[dt];
      numByte := 0;
      while (numByte < maxLen) do begin
        if (len - pos + 1) < 2 then begin
          break;
        end;
        bStr := Copy(s, pos, 2);
        if not TryStrToInt('$' + bStr, b) then begin
          break;
        end;
        if (addr > MAX_ADDR) or (addr >= Length(seg.Data)) then begin
          break;
        end;
        seg.Data[addr] := byte(b);
        gotData := True;
        if (addr < minAddr) then begin
          minAddr := addr;
        end;
        if (addr > maxAddr) then begin
          maxAddr := addr;
        end;
        Inc(numByte);
        if (addr = MAX_ADDR) then begin
          break;
        end;
        Inc(addr);
        Inc(pos, 3);
      end;
    end;
    if gotData then begin
      Segment_slice(seg, minAddr, maxAddr);
      Result := True;
    end;
  except
    SetLength(seg.Data, 0);
    seg.size := 0;
    minAddr := 0;
    maxAddr := -1;
    Result := False;
  end;
end;

function Dump_decode(const Lines: TStringList; var seg: RSegment): boolean;
var
  dt: EDumpType;
begin
  Result := False;
  Segment_init(seg);
  dt := Dump_detect(Lines);
  if dt <> dUnknown then begin
    Result := _dump_decode(Lines, seg, dt);
  end;
end;

end.
