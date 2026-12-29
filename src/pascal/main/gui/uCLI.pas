unit uCLI;

{$mode ObjFPC}{$H+}

interface

uses
  {$IFDEF UNIX}
  {$IFDEF UseCThreads} cthreads, {$ENDIF}
  {$ENDIF}
  Classes,
  SysUtils,
  CustApp,
  libDAI,
  libTools,
  libImage,
  libGraphFrame,
  libBASIC,
  FPImage,
  uFilters;

type

  ROption = record
    sName: char;
    lName: string;
    optional: boolean;
    hasValue: boolean;
    desc: string;
    defDesc: string;
  end;

  RCommand = record
    cmdID: integer;
    sName: char;
    lName: string;
    hasValue: boolean;
    desc: string;
    opts: array of ROption;
  end;

  { TDAIToolCLI }

type
  TDAIToolCLI = class(TCustomApplication)
  private
    procedure InitCommands();
    procedure createParam(out sNames: string; lNames: TStrings);
    function _has(const o: ROption): boolean;
    function _get(const o: ROption): string;
    function _getInt(const o: ROption; defVal, noVal: integer): integer;
    function _getOutType(const param: string): integer;
  protected
    function RunCommand(const aCMDS: RCommand; const paths: TStringList; const param: string): boolean;
    procedure WriteError(const msg: string = '');
    procedure DoRun; override;
  protected
    function cmdHelp(): boolean;
    function cmdConvertFile(const paths: TStrings; const param: string): boolean;
    function cmdConvertGraphic(const paths: TStrings; const param: string): boolean;
    function cmdConvertFrame(const paths: TStrings; const param: string): boolean;
  private
    function getOutPath(const outPath: string; const defPath, defName, defExt: string; force: boolean): string;
  public
    constructor Create(TheOwner: TComponent); override;
    destructor Destroy; override;
  end;


implementation

var
  CMDS: array of RCommand;

const
  OPT_OUTPUT: ROption = (sName: 'o'; lName: 'output'; optional: True; hasValue: True; desc: 'output file name'; defDesc: 'if missing is input file with extension changed');
  OPT_INTYPE: ROption = (sName: 't'; lName: 'input-type'; optional: True; hasValue: True; desc: 'input file type'; defDesc: 'if missing is input file extension');
  OPT_QUANTIZE: ROption = (sName: 'q'; lName: 'quantize'; optional: True; hasValue: True; desc: 'quantize[numer_of_colors]'; defDesc: '16');
  OPT_DITHER: ROption = (sName: 'd'; lName: 'dither'; optional: True; hasValue: False; desc: 'enable dither'; defDesc: 'OFF');
  OPT_OPTIMIZE: ROption = (sName: 'z'; lName: 'optimize'; optional: True; hasValue: False; desc: 'use DAI tricks to reduce the image size'; defDesc: '');
  OPT_XOR: ROption = (sName: 'x'; lName: 'xor'; optional: True; hasValue: False; desc: 'enable to apply xor to frames'; defDesc: '');
  OPT_NOTRIM: ROption = (sName: 'n'; lName: 'no-trim'; optional: True; hasValue: False; desc: 'enabe to skip trim of common parts'; defDesc: '');

{ TDAIToolCLI }
procedure TDAIToolCLI.WriteError(const msg: string = '');
begin
  if (msg = '') then begin
    WriteLn('Invalid combination of parameters, use -h for help');
  end
  else begin
    WriteLn(msg);
  end;
  Terminate(1);
end;


procedure TDAIToolCLI.InitCommands();
begin
  SetLength(CMDS, 4);
  with CMDS[0] do begin
    cmdID := 0;
    sName := 'h';
    lName := 'help';
    hasValue := False;
    desc := '';
    SetLength(opts, 0);
  end;
  with CMDS[1] do begin
    cmdID := 1;
    sName := 'c';
    lName := 'convert-file';
    hasValue := True;
    desc := 'convert between DAI file formats';
    opts := [OPT_OUTPUT, OPT_INTYPE];
  end;
  with CMDS[2] do begin
    cmdID := 2;
    sName := 'g';
    lName := 'convert-graphic';
    desc := 'convert a PNG in different DAI file formats';
    hasValue := True;
    opts := [OPT_OUTPUT, OPT_QUANTIZE, OPT_DITHER, OPT_OPTIMIZE];
  end;
  with CMDS[3] do begin
    cmdID := 3;
    sName := 'f';
    lName := 'convert-frame';
    hasValue := True;
    desc := 'generated a delta sequence';
    opts := [OPT_OUTPUT, OPT_XOR, OPT_NOTRIM];
  end;
end;

procedure TDAIToolCLI.createParam(out sNames: string; lNames: TStrings);
var
  i, o: integer;
  os: set of char;
  sn, ln: string;
begin
  lNames.Clear;
  sNames := '';
  os := [];
  for i := low(CMDS) to High(CMDS) do begin
    with CMDS[i] do begin
      if (hasValue) then begin
        sn := sName + ':';
        ln := lName + ':';
      end
      else begin
        sn := sName;
        ln := lName;
      end;
      sNames := sNames + sn;
      lNames.Add(ln);
      for o := Low(opts) to high(opts) do begin
        if (opts[o].hasValue) then begin
          sn := opts[o].sName + ':';
          ln := opts[o].lName + ':';
        end
        else begin
          sn := opts[o].sName;
          ln := opts[o].lName;
        end;
        lNames.Add(ln);
        if not CharInSet(opts[o].sName, os) then begin
          Include(os, opts[o].sName);
          sNames := sNames + sn;
        end;
      end;
    end;
  end;
end;

procedure TDAIToolCLI.DoRun;
var
  ErrorMsg: string;
  opts, argPaths, paths: TStringList;
  path, inPath, inDir: string;
  i: integer;
  SR: TSearchRec;
  sNames: string;
  param: string;
  lNames: TStringList;
  ok, cmdFound: boolean;
begin
  paths := TStringList.Create;
  argPaths := TStringList.Create;
  opts := TStringList.Create;
  lNames := TStringList.Create;
  try
    // Pre processing of parameters
    createParam(sNames, lNames);
    ErrorMsg := CheckOptions(snames, lNames, opts, argPaths);
    if ErrorMsg <> '' then begin
      WriteError(ErrorMsg);
      Exit;
    end;
    // Target file(s)
    for i := 0 to argPaths.Count - 1 do begin
      inPath := argPaths[i];
      inDir := ExtractFileDir(inPath);
      if FindFirst(inPath, faAnyFile and not faDirectory, SR) = 0 then begin
        repeat
          if (inDir <> '') then begin
            path := IncludeTrailingPathDelimiter(inDir) + SR.Name;
          end
          else begin
            path := SR.Name;
          end;
          paths.Add(path);
        until FindNext(SR) <> 0;
        findclose(SR);
      end;
    end;
    // Find the command
    ok := False;
    cmdFound := False;
    for i := low(CMDS) to High(CMDS) do begin
      with CMDS[i] do begin
        if HasOption(sName, lName) then begin
          cmdFound := True;
          if CMDS[i].hasValue then begin
            param := GetOptionValue(sName, lName);
          end
          else begin
            param := '';
          end;
          ok := RunCommand(CMDS[i], paths, param);
          break;
        end;
      end;
    end;
    if not cmdFound then begin
      ok := RunCommand(CMDS[0], nil, '');
    end;
    if ok then begin
      Terminate(0);
    end
    else begin
      WriteLn('KO!');
      Terminate(1);
    end;
  finally
    FreeAndNil(argPaths);
    FreeAndNil(opts);
    FreeAndNil(paths);
    FreeAndNil(lNames);
  end;
end;

function TDAIToolCLI.getOutPath(const outPath: string; const defPath, defName, defExt: string; force: boolean): string;
var
  base: string;
  i: integer;
  filePath, fileName, fileExt: string;
begin
  if (outPath = '') then begin
    filePath := defPath;
    fileName := defName;
    fileExt := '.' + defExt;
  end
  else if (outPath[Length(outPath)] = PathDelim) then begin
    filePath := ExtractFileDir(outPath);
    if (filePath = '') then begin
      filePath := outPath;
    end;
    filePath := IncludeTrailingPathDelimiter(filePath);
    fileName := defName;
    fileExt := '.' + defExt;
    force := False;
  end
  else begin
    filePath := ExtractFilePath(outPath);
    fileName := ChangeFileExt(ExtractFileName(outPath), '');
    fileExt := ExtractFileExt(outPath);
  end;
  base := filePath + fileName + '.%.3d' + fileExt;
  if not force then begin
    Result := filePath + fileName + fileExt;
  end;
  for i := 0 to 999 do begin
    if (i <> 0) or force then begin
      Result := Format(base, [i]);
    end;
    if not FileExists(Result) then begin
      break;
    end;
  end;
end;

function TDAIToolCLI._has(const o: ROption): boolean; inline;
begin
  Result := HasOption(o.sName, o.lName);
end;

function TDAIToolCLI._get(const o: ROption): string; inline;
begin
  Result := GetOptionValue(o.sName, o.lName);
end;

function TDAIToolCLI._getInt(const o: ROption; defVal, noVal: integer): integer;
var
  t: string;
begin
  Result := noVal;
  if HasOption(o.sName, o.lName) then begin
    Result := defVal;
    t := GetOptionValue(o.sName, o.lName);
    if (t <> '') then begin
      Result := StrToIntDef(t, defVal);
    end;
  end;
end;

function TDAIToolCLI._getOutType(const param: string): integer;
begin
  Result := IndexOfSaveFilter(param);
  if (Result < 0) then begin
    WriteError('Invalid output type');
    exit;
  end;
end;

constructor TDAIToolCLI.Create(TheOwner: TComponent);
begin
  inherited Create(TheOwner);
  StopOnException := True;
  InitCommands();
end;

destructor TDAIToolCLI.Destroy;
begin
  inherited Destroy;
end;

function TDAIToolCLI.RunCommand(const aCMDS: RCommand; const paths: TStringList; const param: string): boolean;
begin
  case aCMDS.cmdID of
    0: begin
      Result := cmdHelp();
    end;
    1: begin
      Result := cmdConvertFile(paths, param);
    end;
    2: begin
      Result := cmdConvertGraphic(paths, param);
    end;
    3: begin
      Result := cmdConvertFrame(paths, param);
    end;
  end;
end;

function TDAIToolCLI.cmdConvertFile(const paths: TStrings; const param: string): boolean;
var
  inType: integer;
  inTypeOpt: string;
  hasInType: boolean;
  outPath: string;
  outType: integer;
  ext, outName: string;
  loadFilter, saveFilter: PFilter;
  s: RSegment;
  i: integer;
  inPath: string;
begin
  Result := False;
  outType := _getOutType(param);
  if (outType < 0) then begin
    exit;
  end;
  saveFilter := FindSaveFilter(outType);
  inTypeOpt := GetOptionValue(OPT_INTYPE.sName, OPT_INTYPE.lName);
  hasInType := (inTypeOpt <> '');
  if hasInType then begin
    inType := IndexOfLoadFilter(inTypeOpt);
    if (inType < 0) then begin
      WriteLn('Invalid input type');
      exit;
    end;
  end;
  outPath := _get(OPT_OUTPUT);
  for i := 0 to paths.Count - 1 do begin
    inPath := paths[i];
    if not hasInType then begin
      ext := ExtractFileExt(inPath);
      if (length(ext) > 1) then begin
        ext := copy(ext, 2, length(ext) - 1);
      end;
      inType := IndexOfLoadFilter(ext);
      if (inType < 0) then begin
        WriteLn('Invalid input type');
        Result := False;
        Exit;
      end;
    end;
    loadFilter := FindLoadFilter(inType);
    outName := getOutPath(outPath, ExtractFilePath(inPath), ChangeFileExt(ExtractFileName(inPath), ''), saveFilter^.ext, paths.Count > 1);
    WriteLn('Converting ' + inPath + ' to ' + outName);
    s.size := 0;
    s.Name := ChangeFileExt(ExtractFileName(outName), '');
    Result := loadFilter^.proc(inPath, s);
    if not Result then begin
      WriteLn(DAI_lastError());
      Exit;
    end;
    Result := saveFilter^.proc(outName, s);
    if not Result then begin
      WriteLn(DAI_lastError());
      Exit;
    end;
    Segment_writeMetadata(s, Segment_metadataPath(outName));
  end;
  Result := paths.Count > 0;
end;

function TDAIToolCLI.cmdConvertGraphic(const paths: TStrings; const param: string): boolean;
var
  outPath: string;
  outType: integer;
  quantize: integer;
  dither: boolean;
  optimize: boolean;
  outName: string;
  saveFilter: PFilter;
  s: RSegment;
  image: TFPCustomImage;
  i: integer;
  inPath: string;
begin
  Result := False;
  outType := _getOutType(param);
  if (outType < 0) then begin
    exit;
  end;
  saveFilter := FindSaveFilter(outType);
  outPath := _get(OPT_OUTPUT);
  optimize := _has(OPT_OPTIMIZE);
  dither := _has(OPT_DITHER);
  quantize := _getInt(OPT_QUANTIZE, 256, 0);
  for i := 0 to paths.Count - 1 do begin
    inPath := paths[i];
    outName := getOutPath(outPath, ExtractFilePath(inPath), ChangeFileExt(ExtractFileName(inPath), ''), saveFilter^.ext, paths.Count > 1);
    WriteLn('Converting ' + inPath + ' to ' + outName);
    s.size := 0;
    s.Name := ChangeFileExt(ExtractFileName(outName), '');
    image := nil;
    try
      try
        image := prepareImage(inPath, quantize, dither);
        Result := DAI_loadPNG(image, optimize, s);
        if not Result then begin
          WriteLn(DAI_lastError());
          Exit;
        end;
        Result := saveFilter^.proc(outName, s);
        if not Result then begin
          WriteLn(DAI_lastError());
          Exit;
        end;
        Segment_writeMetadata(s, Segment_metadataPath(outName));
      except
        on E: Exception do begin
          WriteLn(E.Message);
          Result := False;
          Exit;
        end;
      end;
    finally
      if (image <> nil) then begin
        FreeAndNil(image);
      end;
    end;
  end;
  Result := paths.Count > 0;
end;

function TDAIToolCLI.cmdConvertFrame(const paths: TStrings; const param: string): boolean;
var
  outPath: string;
  outType: integer;
  doXor, skipTrim: boolean;
  outName: string;
  saveFilter: PFilter;
  s: array[0..1] of RSegment;
  res: RSegment;
  dst: PSegment;
  idx: integer;
  sa, ea: integer;
  image: TFPCustomImage;
  i: integer;
  inPath: string;
begin
  Result := False;
  outType := _getOutType(param);
  if (outType < 0) then begin
    exit;
  end;
  saveFilter := FindSaveFilter(outType);
  outPath := _get(OPT_OUTPUT);
  doXor := _has(OPT_XOR);
  skipTrim := _has(OPT_NOTRIM);
  idx := 0;
  for i := 0 to paths.Count - 1 do begin
    inPath := paths[i];
    outName := getOutPath(outPath, ExtractFilePath(inPath), ChangeFileExt(ExtractFileName(inPath), ''), saveFilter^.ext, paths.Count > 1);
    WriteLn('Frame ', i: 4, '-', inPath);
    image := nil;
    try
      dst := @s[idx];
      dst^.size := 0;
      dst^.Name := ChangeFileExt(ExtractFileName(outName), '');
      Result := DAI_loadBIN(inPath, dst^);
      if not Result then begin
        WriteLn(DAI_lastError());
        Exit;
      end;
      if (i <> 0) then begin
        dst := @res;
        if (doXor) then begin
          Segment_xor(s[1 - idx], s[idx], res);
        end
        else begin
          Segment_copy(s[idx], res);
        end;
        if not skipTrim then begin
          Segment_diff(s[1 - idx], s[idx], sa, ea);
          Segment_slice(res, sa, ea);
        end;
      end;
      Result := saveFilter^.proc(outName, dst^);
      if not Result then begin
        WriteLn(DAI_lastError());
        Exit;
      end;
      Segment_writeMetadata(dst^, Segment_metadataPath(outName));
      idx := 1 - idx;
    finally
      if (image <> nil) then begin
        FreeAndNil(image);
      end;
    end;
  end;
  Result := paths.Count > 0;
end;

function TDAIToolCLI.cmdHelp(): boolean;
var
  i, j: integer;
begin
  WriteLn('Usage:');
  for i := low(CMDS) to high(CMDS) do begin
    with CMDS[i] do begin
      Write('  ', ExtractFileName(ExeName), ' [-', sName, '|--', lName, ']');
      if length(opts) > 0 then begin
        Write(' save_type [options] inputfile1 [inoutfile2 [...]]');
      end;
    end;
    WriteLn();
  end;
  WriteLn();
  WriteLn('Command:');
  for i := low(CMDS) to high(CMDS) do begin
    with CMDS[i] do begin
      if length(opts) = 0 then begin
        continue;
      end;
      WriteLn('  --', lName, ' ', desc);
      for j := low(opts) to high(opts) do begin
        Write('    ');
        if (opts[j].optional) then begin
          Write('[');
        end;
        Write('-', opts[j].sName, '|--', opts[j].lName);
        if (opts[j].optional) then begin
          Write(']');
        end;
        Write(' ', opts[j].desc);
        if (opts[j].defDesc <> '') then begin
          Write(' (', opts[j].defDesc, ')');
        end;
        WriteLn();
      end;
      WriteLn();
    end;
  end;
  WriteLn('Input types allowed:');
  for i := low(LOAD_FILTERS) to high(LOAD_FILTERS) do begin
    WriteLn('  ', LOAD_FILTERS[i].ext, ' -> ', StringReplace(LOAD_FILTERS[i].displayName, ' ', '_', [rfReplaceAll]));
  end;
  WriteLn();
  WriteLn('Output types allowed:');
  for i := low(SAVE_FILTERS) to high(SAVE_FILTERS) do begin
    WriteLn('  ', StringReplace(SAVE_FILTERS[i].displayName, ' ', '_', [rfReplaceAll]), ' -> ', SAVE_FILTERS[i].ext);
  end;
  Result := True;
end;

end.
