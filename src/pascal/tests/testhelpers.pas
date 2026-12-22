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
unit testhelpers;

{$mode objfpc}{$H+}

interface

uses
  SysUtils;

function TempPath(const ext: string = '.tmp'): string;
procedure RemoveTempFile(const path: string);

implementation

var
  seq: integer = 0;

function TempPath(const ext: string = '.tmp'): string;
begin
  Inc(seq);
  Result := IncludeTrailingPathDelimiter(GetTempDir(False)) + Format('dai_tools_test_%x_%d%s', [Random(MaxInt), seq, ext]);
end;

procedure RemoveTempFile(const path: string);
begin
  if FileExists(path) then begin
    DeleteFile(path);
  end;
end;

initialization
  Randomize;
end.
