{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Win32;

{$mode objfpc}{$H+}

interface

uses
  Graphics,
  LowerCanvasText;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);

implementation

uses
  Windows;

function SStringHasCharsBadForLigatures(const S: UnicodeString): boolean;
//Georgian chars are badly rendered (disappear) with ligatures=on on Win32
var
  P: PWord;
  Len: SizeInt;
begin
  Len := Length(S);
  P := PWord(Pointer(S));

  while Len > 0 do
  begin
    if (P^ >= $10A0) and (P^ <= $10FF) then
      Exit(True);
    Inc(P);
    Dec(Len);
  end;

  Result := False;
end;

var
  _DC: HDC = 0;
  _CharPlaceInfo: GCP_RESULTSW;
  _Glyphs: array[0..255] of WideChar;

procedure LowerTextout_Begin(C: TCanvas);
begin
  _DC:= C.Handle;
end;

procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString; ALigatures: boolean);
var
  NumGlyphs: UINT;
begin
  if AText='' then exit;

  if ALigatures and (Length(AText)>1) and not SStringHasCharsBadForLigatures(AText) then
  begin
    NumGlyphs:= Min(Length(AText), Length(_Glyphs));
    _CharPlaceInfo:= Default(GCP_RESULTSW);
    _CharPlaceInfo.lStructSize:= SizeOf(_CharPlaceInfo);
    _CharPlaceInfo.lpGlyphs:= @_Glyphs[0];
    _CharPlaceInfo.nGlyphs:= NumGlyphs;

    if GetCharacterPlacementW(_DC, PWChar(AText), Length(AText), 0, @_CharPlaceInfo, GCP_LIGATE)<>0 then
    begin
      Windows.ExtTextOutW(_DC, AX, AY, ETO_GLYPH_INDEX, nil{Rect}, Pointer(@_Glyphs[0]), NumGlyphs, nil);
      exit; //important
    end;
  end;

  Windows.ExtTextOutW(_DC, AX, AY, 0, nil, PWChar(AText), Length(AText), nil);
end;

procedure LowerTextout_End();
begin
  _DC:= 0;
end;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);
var
  Item: PLowerTextoutItem;
  DC: HDC;
  iItem: integer;
begin
  DC:= C.Handle; //it also applies C.Font and C.Brush to DC
  LowerTextout_Begin(C);

  for iItem:= 0 to AItemCount-1 do
  begin
    Item:= @AItems[iItem];
    LowerTextout_Out(
      Item^.X,
      Item^.Y,
      Item^.Text,
      TLowerTextoutFlag.Ligatures in Item^.Flags
      );
  end;

  LowerTextout_End;
end;

end.

