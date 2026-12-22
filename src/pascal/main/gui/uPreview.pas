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
unit uPreview;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, FPImage,
  IntfGraphics, GraphType, libGraph;

type
  TPreviewForm = class(TForm)
  private
    FImage: TImage;
    procedure DoKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
  public
    constructor CreatePreview(AOwner: TComponent);
    procedure ShowImage(const AImage: TFPCustomImage; const ACaption: string);
  end;

implementation

constructor TPreviewForm.CreatePreview(AOwner: TComponent);
begin
  inherited CreateNew(AOwner);
  Caption := 'Preview converted';
  Width := DAI_IMAGE_WIDTH;
  Height := DAI_IMAGE_LINES;
  Position := poMainFormCenter;
  KeyPreview := True;
  OnKeyDown := @DoKeyDown;

  FImage := TImage.Create(Self);
  FImage.Parent := Self;
  FImage.Align := alClient;
  FImage.Stretch := True;
  FImage.Proportional := True;
  FImage.Center := True;
  FImage.AutoSize := False;
end;

procedure TPreviewForm.DoKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if Key = 27 then begin
    Close;
  end;
end;

procedure TPreviewForm.ShowImage(const AImage: TFPCustomImage; const ACaption: string);
var
  intf: TLazIntfImage;
begin
  Caption := ACaption;
  intf := TLazIntfImage.Create(AImage.Width, AImage.Height, [riqfRGB, riqfAlpha]);
  try
    intf.CopyPixels(AImage);
    FImage.Picture.Bitmap.LoadFromIntfImage(intf);
  finally
    intf.Free;
  end;
end;

end.
