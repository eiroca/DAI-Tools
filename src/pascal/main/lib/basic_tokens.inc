procedure InitTokens();
begin
  with TOKENS[$81] do begin
    Name := 'NEW';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$82] do begin
    Name := 'CONT';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$83] do begin
    Name := 'STOP';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$84] do begin
    Name := 'END';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$85] do begin
    Name := 'RESTORE';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$86] do begin
    Name := 'RETURN';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$87] do begin
    Name := 'RUN';
    decoder := nil;
    encoder := @encoderRUN;
  end;
  with TOKENS[$88] do begin
    Name := 'RUN';
    decoder := @decoderLNR;
    encoder := @encoderRUN;
  end;
  with TOKENS[$89] do begin
    Name := 'GOTO';
    decoder := @decoderLNR;
    encoder := @encoderLNR;
  end;
  with TOKENS[$8A] do begin
    Name := 'GOSUB';
    decoder := @decoderLNR;
    encoder := @encoderLNR;
  end;
  with TOKENS[$8B] do begin
    Name := 'LOAD';
    decoder := @decoderExpr;
    encoder := @encoderLDSV;
  end;
  with TOKENS[$8C] do begin
    Name := 'SAVE';
    decoder := @decoderExpr;
    encoder := @encoderLDSV;
  end;
  with TOKENS[$8D] do begin
    Name := 'CHECK';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$8E] do begin
    Name := 'OUT';
    decoder := @decoderExprExpr;
    encoder := @encoderIntInt;
  end;
  with TOKENS[$8F] do begin
    Name := 'POKE';
    decoder := @decoderExprExpr;
    encoder := @encoderIntInt;
  end;
  with TOKENS[$90] do begin
    Name := 'WAIT';
    decoder := @decoderExprExpr_Expr_;
    encoder := @encoderWAIT;
  end;
  with TOKENS[$91] do begin
    Name := 'WAIT MEM';
    decoder := @decoderExprExpr_Expr_;
    encoder := nil;
  end;
  with TOKENS[$92] do begin
    Name := 'WAIT TIME';
    decoder := @DecoderExpr;
    encoder := nil;
  end;
  with TOKENS[$93] do begin
    Name := 'LIST';
    decoder := nil;
    encoder := @encoderLIST;
  end;
  with TOKENS[$94] do begin
    Name := 'LIST';
    decoder := @decoderLNR;
    encoder := @encoderLIST;
  end;
  with TOKENS[$95] do begin
    Name := 'LIST';
    decoder := @decoderLNR_LNR;
    encoder := @encoderLIST;
  end;
  with TOKENS[$96] do begin
    Name := 'SOUND';
    decoder := @decoderSOUND;
    encoder := @encoderSOUND;
  end;
  with TOKENS[$97] do begin
    Name := 'NOISE';
    decoder := @decoderNOISE;
    encoder := @encoderNOISE;
  end;
  with TOKENS[$98] do begin
    Name := 'ENVELOPE';
    decoder := @decoderENVELOPE;
    encoder := @encoderENVELOPE;
  end;
  with TOKENS[$99] do begin
    Name := 'CURSOR';
    decoder := @decoderExprExpr;
    encoder := @encoderIntInt;
  end;
  with TOKENS[$9A] do begin
    Name := 'MODE';
    decoder := @decoderMODE;
    encoder := @encoderMODE;
  end;
  with TOKENS[$9B] do begin
    Name := 'DOT';
    decoder := @decoderExprExpr_Expr;
    encoder := @encoderDOT;
  end;
  with TOKENS[$9C] do begin
    Name := 'DRAW';
    decoder := @decoderExprExpr_ExprExpr_Expr;
    encoder := @encoderDRAWFILL;
  end;
  with TOKENS[$9D] do begin
    Name := 'FILL';
    decoder := @decoderExprExpr_ExprExpr_Expr;
    encoder := @encoderDRAWFILL;
  end;
  with TOKENS[$9E] do begin
    Name := 'COLORT';
    decoder := @TokenExpr_Expr_Expr_Expr;
    encoder := @encoderCOLOR;
  end;
  with TOKENS[$9F] do begin
    Name := 'COLORG';
    decoder := @TokenExpr_Expr_Expr_Expr;
    encoder := @encoderCOLOR;
  end;
  with TOKENS[$A0] do begin
    Name := 'INPUT';
    decoder := @decoderVarList;
    encoder := @encoderINPUT;
  end;
  with TOKENS[$A1] do begin
    Name := 'INPUT';
    decoder := @decoderINPUT;
    encoder := @encoderINPUT;
  end;
  with TOKENS[$A2] do begin
    Name := 'DATA';
    decoder := @TokenDecoder03;
    encoder := @encoderDATA;
  end;
  with TOKENS[$A3] do begin
    Name := 'READ';
    decoder := @decoderVarList;
    encoder := @encoderREAD;
  end;
  with TOKENS[$A4] do begin
    Name := 'LET';
    decoder := @decoderLET;
    encoder := @encoderLET;
  end;
  with TOKENS[$A5] do begin
    Name := '';
    decoder := @decoderLET;
  end; // LET
  with TOKENS[$A6] do begin
    Name := 'IF';
    decoder := @decoderIFTHEN;
    encoder := @encoderIF;
  end;
  with TOKENS[$A7] do begin
    Name := 'IF';
    decoder := @decoderIFGOTO;
    encoder := @encoderIF;
  end;
  with TOKENS[$A8] do begin
    Name := 'IF';
    decoder := @decoderIFTHEN_LNR;
    encoder := @encoderIF;
  end;
  with TOKENS[$A9] do begin
    Name := 'REM';
    decoder := @TokenDecoder03;
    encoder := @encoderREM;
  end;
  with TOKENS[$AA] do begin
    Name := 'FOR';
    decoder := @decoderFOR;
    encoder := @encoderFOR;
  end;
  with TOKENS[$AB] do begin
    Name := 'NEXT';
    decoder := nil;
    encoder := @encoderNEXT;
  end;
  with TOKENS[$AC] do begin
    Name := 'NEXT';
    decoder := @decoderNEXT;
    encoder := @encoderNEXT;
  end;
  with TOKENS[$AD] do begin
    Name := 'PRINT';
    decoder := @decoderPRINT;
    encoder := @encoderPRINT;
  end;
  with TOKENS[$AE] do begin
    Name := 'ON';
    decoder := @decoderONGOTO;
    encoder := @encoderON;
  end;
  with TOKENS[$AF] do begin
    Name := 'ON';
    decoder := @decoderONGOSUB;
    encoder := @encoderON;
  end;
  with TOKENS[$B0] do begin
    Name := 'DIM';
    decoder := @decoderVarList;
    encoder := @encoderDIM;
  end;
  with TOKENS[$B1] do begin
    Name := '***';
    decoder := @TokenDecoder03;
    encoder := nil;
  end;
  with TOKENS[$B2] do begin
    Name := 'UT';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$B3] do begin
    Name := 'CALLM';
    decoder := @decoderCALLM;
    encoder := @encoderCALLM;
  end;
  with TOKENS[$B4] do begin
    Name := 'CLEAR';
    decoder := @decoderExpr;
    encoder := @encoderInt;
  end;
  with TOKENS[$B5] do begin
    Name := 'IMP';
    decoder := nil;
    encoder := @encoderImmediateOnly;
  end;
  with TOKENS[$B6] do begin
    Name := 'LIST';
    decoder := nil;
    encoder := @encoderLIST;
  end;
  with TOKENS[$B7] do begin
    Name := 'LIST';
    decoder := @decoderLNR;
    encoder := @encoderLIST;
  end;
  with TOKENS[$B8] do begin
    Name := 'LIST';
    decoder := @decoderLNR_LNR;
    encoder := @encoderLIST;
  end;
  with TOKENS[$B9] do begin
    Name := 'SAVEA';
    decoder := @decoderLDSV_A;
    encoder := @encoderLDSV_A;
  end;
  with TOKENS[$BA] do begin
    Name := 'LOADA';
    decoder := @decoderLDSV_A;
    encoder := @encoderLDSV_A;
  end;
  with TOKENS[$BB] do begin
    Name := 'TALK';
    decoder := @decoderExpr;
    encoder := @encoderInt;
  end;
  with TOKENS[$BC] do begin
    Name := 'STEP';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$BD] do begin
    Name := 'TRON';
    decoder := nil;
    encoder := nil;
  end;
  with TOKENS[$BE] do begin
    Name := 'TROFF';
    decoder := nil;
    encoder := nil;
  end;
end;

procedure InitFuncs();
begin
  with FUNCS[$00] do begin
    Name := 'ABS';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$01] do begin
    Name := 'ALOG';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$02] do begin
    Name := 'ASC';
    retType := $1;
    args := [$2];
  end;
  with FUNCS[$03] do begin
    Name := 'CHR$';
    retType := $2;
    args := [$1];
  end;
  with FUNCS[$04] do begin
    Name := 'CURX';
    retType := $1;
    args := [];
  end;
  with FUNCS[$05] do begin
    Name := 'CURY';
    retType := $1;
    args := [];
  end;
  with FUNCS[$06] do begin
    Name := 'EXP';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$07] do begin
    Name := 'FRAC';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$08] do begin
    Name := 'FRE';
    retType := $1;
    args := [];
  end;
  with FUNCS[$09] do begin
    Name := 'FREQ';
    retType := $1;
    args := [$0];
  end;
  with FUNCS[$0A] do begin
    Name := 'GETC';
    retType := $1;
    args := [];
  end;
  with FUNCS[$0B] do begin
    Name := 'HEX$';
    retType := $2;
    args := [$1];
  end;
  with FUNCS[$0C] do begin
    Name := 'INP';
    retType := $1;
    args := [$1];
  end;
  with FUNCS[$0D] do begin
    Name := 'INT';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$0E] do begin
    Name := 'LEFT$';
    retType := $2;
    args := [$2, $1];
  end;
  with FUNCS[$0F] do begin
    Name := 'LEN';
    retType := $1;
    args := [$2];
  end;
  with FUNCS[$10] do begin
    Name := 'VARPTR';
    retType := $1;
    args := [$3];
  end;
  with FUNCS[$11] do begin
    Name := 'LOG';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$12] do begin
    Name := 'LOGT';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$13] do begin
    Name := 'XMAX';
    retType := $1;
    args := [];
  end;
  with FUNCS[$14] do begin
    Name := 'YMAX';
    retType := $1;
    args := [];
  end;
  with FUNCS[$15] do begin
    Name := 'MID$';
    retType := $2;
    args := [$2, $1, $1];
  end;
  with FUNCS[$16] do begin
    Name := 'PDL';
    retType := $1;
    args := [$1];
  end;
  with FUNCS[$17] do begin
    Name := 'PEEK';
    retType := $1;
    args := [$1];
  end;
  with FUNCS[$18] do begin
    Name := 'PI';
    retType := $0;
    args := [];
  end;
  with FUNCS[$19] do begin
    Name := 'RIGHT$';
    retType := $2;
    args := [$2, $1];
  end;
  with FUNCS[$1A] do begin
    Name := 'RND';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$1B] do begin
    Name := 'SCRN';
    retType := $1;
    args := [$1, $1];
  end;
  with FUNCS[$1C] do begin
    Name := 'SGN';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$1D] do begin
    Name := 'SPC';
    retType := $2;
    args := [$1];
  end;
  with FUNCS[$1E] do begin
    Name := 'SQR';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$1F] do begin
    Name := 'STR$';
    retType := $2;
    args := [$0];
  end;
  with FUNCS[$20] do begin
    Name := 'TAB';
    retType := $2;
    args := [$1];
  end;
  with FUNCS[$21] do begin
    Name := 'VAL';
    retType := $0;
    args := [$2];
  end;
  with FUNCS[$22] do begin
    Name := 'SIN';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$23] do begin
    Name := 'COS';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$24] do begin
    Name := 'TAN';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$25] do begin
    Name := 'ASIN';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$26] do begin
    Name := 'ACOS';
    retType := $0;
    args := [$0];
  end;
  with FUNCS[$27] do begin
    Name := 'ATN';
    retType := $0;
    args := [$0];
  end;
end;

procedure InitOpers();
begin
  with OPERS[$00] do begin
    Name := '+';
    Code := $00;
    Pri := 5;
    Uni := False;
  end;
  with OPERS[$01] do begin
    Name := '-';
    Code := $01;
    Pri := 5;
    Uni := False;
  end;
  with OPERS[$02] do begin
    Name := '/';
    Code := $02;
    Pri := 6;
    Uni := False;
  end;
  with OPERS[$03] do begin
    Name := '*';
    Code := $03;
    Pri := 6;
    Uni := False;
  end;
  with OPERS[$04] do begin
    Name := '^';
    Code := $04;
    Pri := 7;
    Uni := False;
  end;
  with OPERS[$05] do begin
    Name := '';
    Code := $05;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$06] do begin
    Name := '';
    Code := $06;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$07] do begin
    Name := '';
    Code := $07;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$08] do begin
    Name := '';
    Code := $08;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$09] do begin
    Name := 'IAND';
    Code := $09;
    Pri := 3;
    Uni := False;
  end;
  with OPERS[$0A] do begin
    Name := 'IOR';
    Code := $0A;
    Pri := 3;
    Uni := False;
  end;
  with OPERS[$0B] do begin
    Name := '';
    Code := $0B;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$0C] do begin
    Name := 'IXOR';
    Code := $0C;
    Pri := 3;
    Uni := False;
  end;
  with OPERS[$0D] do begin
    Name := 'SHL';
    Code := $0D;
    Pri := 4;
    Uni := False;
  end;
  with OPERS[$0E] do begin
    Name := 'SHR';
    Code := $0E;
    Pri := 4;
    Uni := False;
  end;
  with OPERS[$0F] do begin
    Name := 'MOD';
    Code := $0F;
    Pri := 6;
    Uni := False;
  end;
  with OPERS[$10] do begin
    Name := '>=';
    Code := $10;
    Pri := 2;
    Uni := False;
  end;
  with OPERS[$11] do begin
    Name := '>';
    Code := $11;
    Pri := 2;
    Uni := False;
  end;
  with OPERS[$12] do begin
    Name := '<>';
    Code := $12;
    Pri := 2;
    Uni := False;
  end;
  with OPERS[$13] do begin
    Name := '<=';
    Code := $13;
    Pri := 2;
    Uni := False;
  end;
  with OPERS[$14] do begin
    Name := '<';
    Code := $14;
    Pri := 2;
    Uni := False;
  end;
  with OPERS[$15] do begin
    Name := '=';
    Code := $15;
    Pri := 2;
    Uni := False;
  end;
  with OPERS[$16] do begin
    Name := '';
    Code := $16;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$17] do begin
    Name := '';
    Code := $17;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$18] do begin
    Name := 'AND';
    Code := $18;
    Pri := 1;
    Uni := False;
  end;
  with OPERS[$19] do begin
    Name := 'OR';
    Code := $19;
    Pri := 1;
    Uni := False;
  end;
  with OPERS[$1A] do begin
    Name := '(';
    Code := $1A;
    Pri := 0;
    Uni := True;
  end;
  with OPERS[$1B] do begin
    Name := '';
    Code := $1B;
    Pri := 0;
    Uni := False;
  end;
  with OPERS[$1C] do begin
    Name := '+';
    Code := $1C;
    Pri := 0;
    Uni := True;
  end;
  with OPERS[$1D] do begin
    Name := '-';
    Code := $1D;
    Pri := 0;
    Uni := True;
  end;
  with OPERS[$1E] do begin
    Name := 'INOT';
    Code := $1E;
    Pri := 0;
    Uni := True;
  end;
  with OPERS[$1F] do begin
    Name := '';
    Code := $1F;
    Pri := 0;
    Uni := True;
  end;
end;

