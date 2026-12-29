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
unit libGraphFrame;

{$mode objfpc}{$H+}

interface

uses
  libTools, libGraph,
  Classes, SysUtils, FPImage;

function DAI_createFrame(var seg: RSegment; const C: TFPCustomImage): boolean;
function DAI_createFrameOpt(var seg: RSegment; const C: TFPCustomImage): boolean;

implementation

type
  RColArr = array[0..15] of integer;
  RPxlArr = array[0..DAI_SCREEN_WIDTH - 1] of byte;
  TPxlCols = array[0..7] of TFPColor;

  RRowDef = record
    yp: integer;
    w: integer;
    h: integer;
    colCnt: integer;
    md: integer;
    ct: ColorTable;
    frq: RColArr;
    idx: RColArr;
    pxl: RPxlArr;
  end;

  RScreen = array[0..DAI_SCAN_LINES - 1] of RRowDef;

procedure _findColorPair(freq: RColArr; out CL_FG, CL_BG: integer);
var
  idx: array[0..15] of integer;
  i: integer;
  newn, n: integer;
  e1, e2: integer;
begin
  for i := 0 to 15 do begin
    idx[i] := i;
  end;
  n := 15;
  repeat
    newn := 0;
    for i := 1 to n do begin
      e1 := idx[i - 1];
      e2 := idx[i];
      if freq[e1] > freq[e2] then begin
        idx[i - 1] := e2;
        idx[i] := e1;
        newn := i;
      end;
    end;
    n := newn;
  until (n = 0);
  CL_FG := idx[15];
  CL_BG := idx[14];
  if (freq[CL_BG] = 0) then begin // 1 color only
    CL_BG := CL_FG;
  end;
end;

procedure RedGreenBlue(const col: TFPColor; out R, G, B: byte); inline;
begin
  R := col.Red shr 8;
  G := col.Green shr 8;
  B := col.Blue shr 8;
end;

function _findBestColor(const col: TFPColor; const pal: TFPPalette): integer;
var
  i, err: integer;
  daiCol: TFPColor;
  R1, G1, B1: byte;
  R2, G2, B2: byte;
  dR, dG, dB: integer;
  minErr: integer;
begin
  Result := 0;
  minErr := MaxInt;
  RedGreenBlue(col, R1, G1, B1);
  for i := 0 to pal.Count - 1 do begin
    daiCol := pal[i];
    RedGreenBlue(daiCol, R2, G2, B2);
    dR := (R1 - R2);
    dG := (G1 - G2);
    dB := (B1 - B2);
    err := dR * dR + dG * dG + dB * dB;
    if (err < minErr) then begin
      Result := i;
      minErr := err;
      if (err = 0) then begin
        break;
      end;
    end;
  end;
end;

procedure _encodeBlock16(const cols: TPxlCols; var carry: integer; const pal1, pal2: TFPPalette; out data1, data2: integer);
var
  blkCol: RColArr;
  i, tC, c16: integer;
  CL_FG, CL_BG: integer;
  BestCol: integer;
  v, m: integer;
  pal: TFPPalette;
  useCarry, FGStart, haveFirst: boolean;
  carryMask: integer;
begin
  useCarry := True;
  FGStart := False;
  haveFirst := False;
  carryMask := $FF;
  FillByte(blkCol, SizeOf(blkCol), 0);
  for i := 0 to 7 do begin
    c16 := _findBestColor(cols[i], DAI_PALETTE);
    Inc(blkCol[c16]);
  end;
  _findColorPair(blkCol, CL_FG, CL_BG);
  // Ordina i colori per aumentare la compressibilità
  if (CL_FG > CL_BG) then begin
    tC := CL_FG;
    CL_FG := CL_BG;
    CL_BG := tC;
  end;
  pal2[0] := DAI_PALETTE[CL_FG];
  pal2[1] := DAI_PALETTE[CL_BG];
  if (carry >= 0) then begin
    pal1[0] := DAI_PALETTE[carry];
    pal1[1] := DAI_PALETTE[CL_FG];
    pal1[2] := DAI_PALETTE[CL_BG];
    useCarry := True;
    pal := pal1;
  end
  else begin
    useCarry := False;
    pal := pal2;
  end;
  v := 0;
  if (CL_FG <> CL_BG) then begin
    m := $80;
    for i := 0 to 7 do begin
      BestCol := _findBestColor(cols[i], pal);
      if useCarry and (BestCol = 0) then begin
        // vecchio backgound ancora valido, blocca il bit a 0 togliendolo dalla mask
        carryMask := carryMask xor m;
      end
      else begin
        if (useCarry) then begin
          // Scarta il carry, o FG o BG
          Dec(BestCol);
          pal := pal2;
        end;
        if (BestCol = 0) then begin
          // FG
          if not haveFirst then begin
            // ultimo bit era carry, nuovo è FG -> tutto OK
            FGStart := True;
          end;
          v := v or m;
        end
        else begin
          // BG: se e' il primo bit dopo il carry, FG e BG vanno scambiati
          if not haveFirst then begin
            FGStart := False;
          end;
        end;
        haveFirst := True;
        useCarry := False;
      end;
      m := m shr 1;
    end;
  end
  else begin
    // A solid field needs a foreground bit to make its background active
    // for the carry-over hardware.
    // CL_FG = CL_BG
    if (carry <> CL_FG) then  begin
      data1 := $FF;
      data2 := (CL_FG shl 4) or CL_BG;
      carry := CL_FG;
    end
    else begin // solid backgound with carried color -> no changes
      CL_BG := $00;
      CL_FG := $00;
      data1 := $00;
      data2 := (CL_FG shl 4) or CL_BG;
    end;
    exit;
  end;
  // Background carry-over hardware renders leading 0 bits with the previous
  // field's background until the first foreground (1) bit. Swap the colors
  // and invert the mask when needed so those bits still show the field's
  // background.
  if (not FGStart) then begin
    // Inverti FG con BG(nuovo) preserva BG(carry)
    tC := CL_FG;
    CL_FG := CL_BG;
    CL_BG := tC;
    // Inverte i bit di FG e BG, setta a 0 quelli che devono usare il carry
    v := ((v xor $FF) and carryMask);
  end;
  if (v <> 0) or (carry < 0) then begin
    carry := CL_BG;
  end;
  data1 := v;
  data2 := (CL_FG shl 4) or CL_BG;
end;

function _compareRows(const row1, row2: RRowDef): boolean;
var
  i, s: integer;
begin
  s := DAI_SCREEN_WIDTH - 1;
  Result := True;
  for i := 0 to s do begin
    if row1.pxl[i] <> row2.pxl[i] then begin
      Result := False;
      break;
    end;
  end;
end;

procedure _sortColors(freq: RColArr; out idx: RColArr);
var
  i: integer;
  newn, n: integer;
  e1, e2: integer;
begin
  for i := 0 to 15 do begin
    idx[i] := i;
  end;
  n := 15;
  repeat
    newn := 0;
    for i := 1 to n do begin
      e1 := idx[i - 1];
      e2 := idx[i];
      if freq[e1] < freq[e2] then begin
        idx[i - 1] := e2;
        idx[i] := e1;
        newn := i;
      end;
    end;
    n := newn;
  until (n = 0);
end;

procedure _emitFooter(var seg: RSegment; var addr: integer);
var
  y: integer;
begin
  // Append some data for invisible line 3 black bar of 96 scan lines
  for y := 1 to 3 do begin
    seg.Data[addr] := $AF;
    Dec(addr);
    seg.Data[addr] := $00;
    Dec(addr);
    seg.Data[addr] := $00;
    Dec(addr);
    seg.Data[addr] := $00;
    Dec(addr);
  end;
end;

procedure _emitFill(var seg: RSegment; var addr: integer; const h: integer; const lin: RRowDef);
var
  CW: word;
  c16: integer;
begin
  CW := DAI_encodeControlWord(2, 2, (h - 1), False, True, 0, 0);
  c16 := lin.idx[0];
  seg.Data[addr] := (CW shr 8) and $FF;
  Dec(addr);
  seg.Data[addr] := CW and $FF;
  Dec(addr);
  seg.Data[addr] := 0;
  Dec(addr);
  seg.Data[addr] := c16 shl 4 + c16;
  Dec(addr);
end;

procedure _emitRow16Cols(var seg: RSegment; var addr: integer; const h: integer; const lin: RRowDef);
var
  xc, x: integer;
  posX: integer;
  cols: TPxlCols;
  carry: integer;
  pal1, pal2: TFPPalette;
  CW: word;
  i, r: integer;
  data1, data2: integer;
begin
  pal1 := TFPPalette.Create(3);
  pal2 := TFPPalette.Create(2);
  posX := 0;
  r := 2;
  for i := low(RES_WIDTH) to high(RES_WIDTH) do begin
    if (RES_WIDTH[i] = lin.w) then begin
      r := i;
      break;
    end;
  end;
  CW := DAI_encodeControlWord(r, lin.md, (h - 1), False, False, 0, 0);
  seg.Data[addr] := (CW shr 8) and $FF;
  Dec(addr);
  seg.Data[addr] := CW and $FF;
  Dec(addr);
  carry := -1;
  for xc := 0 to RES_COLS[r] - 1 do begin
    for x := 0 to 7 do begin
      cols[x] := DAI_PALETTE[lin.pxl[posX]];
      Inc(posX);
    end;
    _encodeBlock16(cols, carry, pal1, pal2, data1, data2);
    seg.Data[addr] := data1;
    Dec(addr);
    seg.Data[addr] := data2;
    Dec(addr);
  end;
  FreeAndNil(pal1);
  FreeAndNil(pal2);
end;

const
  MAX_DIFFS = 0;

function DAI_createFrameOpt(var seg: RSegment; const C: TFPCustomImage): boolean;
var
  i, x, y: integer;
  curLin, nxtLin: integer;
  r, diff: integer;
  col: TFPColor;
  nc, ht, hh, c16: integer;
  addr: integer;
  Screen: RScreen;
  cct: ColorTable;
  f, j, col1, col2, cidx: integer;
  ok: boolean;
begin
  Segment_resize(seg, $C000);
  Result := False;
  // Step 1 -> convert to 16 col
  for i := 0 to 3 do begin
    cct[i] := -1;
  end;
  for y := 0 to DAI_SCREEN_LINES - 1 do begin
    with Screen[y] do begin
      yp := y;
      w := DAI_SCREEN_WIDTH;
      h := 1;
      colCnt := 0;
      md := %10; // 16 cols graph
      ct := cct;
      FillByte(frq, SizeOf(frq), 0);
      for x := 0 to DAI_SCREEN_WIDTH - 1 do begin
        col := C.Colors[x, y];
        c16 := _findBestColor(col, DAI_PALETTE);
        pxl[x] := c16;
        Inc(frq[c16]);
        if (frq[c16] = 1) then begin
          Inc(colCnt);
        end;
      end;
      _sortColors(frq, idx);
    end;
  end;
  // Step 2 -> merge equal row
  curLin := 0;
  nxtLin := 1;
  while (nxtLin < DAI_SCREEN_LINES) do begin
    if _compareRows(Screen[curLin], Screen[nxtLin]) then begin
      Inc(Screen[curLin].h, Screen[nxtLin].h);
      Screen[nxtLin].h := 0;
    end
    else begin
      curLin := nxtLin;
    end;
    Inc(nxtLin);
  end;
  // Step 3 -> try to reduce horiz res
  curLin := 0;
  while (curLin < DAI_SCREEN_LINES) do begin
    with Screen[curLin] do begin
      r := 0;
      for i := 2 downto 0 do begin
        if RES_WIDTH[i] = w then begin
          r := i;
        end;
      end;
      if (h > 0) and (colCnt > 1) then begin
        while (r > 0) do begin
          diff := 0;
          x := 0;
          while (x < w) do begin
            if pxl[x] <> pxl[x + 1] then begin
              Inc(diff);
            end;
            Inc(x, 2);
          end;
          if (diff <= MAX_DIFFS) then begin
            // Each 16-color field can encode at most two colors.
            ok := True;
            for f := 0 to RES_COLS[r - 1] - 1 do begin
              col1 := -1;
              col2 := -1;
              for j := 0 to 7 do begin
                cidx := pxl[(f * 8 + j) * 2];
                if (cidx <> col1) then begin
                  if (col1 < 0) then begin
                    col1 := cidx;
                  end
                  else if (cidx <> col2) then begin
                    if (col2 < 0) then begin
                      col2 := cidx;
                    end
                    else begin
                      ok := False;
                      break;
                    end;
                  end;
                end;
              end;
              if not ok then begin
                break;
              end;
            end;
            if not ok then begin
              break;
            end;
            y := 0;
            w := w div 2;
            for x := 0 to w - 1 do begin
              pxl[x] := pxl[y];
              Inc(y, 2);
            end;
            Dec(r);
          end
          else begin
            break;
          end;
        end;
      end;
    end;
    Inc(curLin);
  end;
  // Step 4 -> generate frame buffer
  addr := $BFFF;
  curLin := 0;
  while (curLin < DAI_SCREEN_LINES) do begin
    ht := screen[curLin].h;
    nc := screen[curLin].colCnt;
    while (ht > 0) do begin
      hh := ht;
      if (hh > 16) then begin
        hh := 16;
      end;
      if (nc = 1) then begin
        _emitFill(seg, addr, hh, screen[curLin]);
      end
      else begin
        _emitRow16Cols(seg, addr, hh, screen[curLin]);
      end;
      Dec(ht, hh);
    end;
    Inc(curLin);
  end;
  _emitFooter(seg, addr);
  Segment_slice(seg, addr + 1, $BFFF);
  Result := True;
end;

function DAI_createFrame(var seg: RSegment; const C: TFPCustomImage): boolean;
var
  xc, x, y: integer;
  posX, PosY: integer;
  cols: TPxlCols;
  carry: integer;
  pal1, pal2: TFPPalette;
  CW: word;
  addr: integer;
  data1, data2: integer;
begin
  Segment_resize(seg, $C000);
  Result := False;
  posY := 0;
  addr := $BFFF;
  pal1 := TFPPalette.Create(3);
  pal2 := TFPPalette.Create(2);
  for y := 0 to DAI_SCREEN_LINES - 1 do begin
    posX := 0;
    carry := -1;
    CW := DAI_encodeControlWord(2, 2, 0, False, False, 0, 0);
    seg.Data[addr] := (CW shr 8) and $FF;
    Dec(addr);
    seg.Data[addr] := CW and $FF;
    Dec(addr);
    for xc := 0 to 44 - 1 do begin
      for x := 0 to 7 do begin
        cols[x] := C.Colors[posX, PosY];
        Inc(posX);
      end;
      _encodeBlock16(cols, carry, pal1, pal2, data1, data2);
      seg.Data[addr] := data1;
      Dec(addr);
      seg.Data[addr] := data2;
      Dec(addr);
    end;
    Inc(posY);
  end;
  _emitFooter(seg, addr);
  Segment_slice(seg, addr + 1, $BFFF);
  FreeAndNil(pal1);
  FreeAndNil(pal2);
  Result := True;
end;

end.
