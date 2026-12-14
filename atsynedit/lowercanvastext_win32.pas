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

{
Runs of items on the same visual line are painted with one ExtTextOutW call: the chars
are concatenated, and the X of each char is given by the lpDx array (distance from the char
to the next one). Each CJK char is a separate item (see TATTextOutSplitter), so one call per
item is slow when there are 1000+ CJK chars on the screen.
Flag ETO_PDY (pairs dx/dy, to join several lines) is not used: with it GDI does not do the
font fallback (font linking), so CJK chars are painted as rectangles with fonts like Consolas.
A run can have:
- items of one char (CJK, etc): the X of the char is the X of the item;
- items of several ASCII chars w/o ligatures: X of the inner chars is found from the widths
  of ASCII chars, which are got from the font once per batch. GDI uses the same integer widths
  when it paints the text w/o lpDx, so the output is the same.
Other items (ligatures, other chars) are painted separately, widths of their chars are not known.
}
const
  cMaxRunLen = 1024; //ExtTextOutW limit is 8192 chars

var
  _RunText: array[0..cMaxRunLen-1] of WideChar;
  _RunDx: array[0..cMaxRunLen-1] of integer;
  _RunLen: integer = 0;
  _RunX, _RunY: integer; //position of the first char of the run
  _RunLastX: integer; //X of the last char of the run

procedure RunFlush;
begin
  if _RunLen=0 then exit;
  Windows.ExtTextOutW(_DC, _RunX, _RunY, 0, nil, @_RunText[0], _RunLen, @_RunDx[0]);
  _RunLen:= 0;
end;

procedure RunAdd(AX, AY: integer; ch: WideChar);
begin
  if (_RunLen>0) and ((_RunLen>=cMaxRunLen) or (AY<>_RunY) or (AX<=_RunLastX)) then
    RunFlush;
  if _RunLen=0 then
  begin
    _RunX:= AX;
    _RunY:= AY;
  end
  else
    _RunDx[_RunLen-1]:= AX-_RunLastX;
  _RunText[_RunLen]:= ch;
  _RunDx[_RunLen]:= 0; //width of the last char is not used for positioning
  Inc(_RunLen);
  _RunLastX:= AX;
end;

const
  cAsciiFirst = 32;
  cAsciiLast = 126;

var
  _AsciiWidths: array[cAsciiFirst..cAsciiLast] of integer;
  _AsciiWidthsState: (Unknown, Ready, Failed);

function IsJoinableAscii(const S: UnicodeString): boolean;
var
  i: integer;
begin
  if Length(S)>cMaxRunLen then
    exit(false);
  for i:= 1 to Length(S) do
    if (Ord(S[i])<cAsciiFirst) or (Ord(S[i])>cAsciiLast) then
      exit(false);

  if _AsciiWidthsState=Unknown then
    if Windows.GetCharWidth32W(_DC, cAsciiFirst, cAsciiLast, @_AsciiWidths[cAsciiFirst]) then
      _AsciiWidthsState:= Ready
    else
      _AsciiWidthsState:= Failed;
  Result:= _AsciiWidthsState=Ready;
end;

procedure RunAddAscii(AX, AY: integer; const S: UnicodeString);
//S must be checked by IsJoinableAscii
var
  i: integer;
begin
  if _RunLen+Length(S)>cMaxRunLen then
    RunFlush;
  for i:= 1 to Length(S) do
  begin
    RunAdd(AX, AY, S[i]);
    Inc(AX, _AsciiWidths[Ord(S[i])]);
  end;
end;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);
var
  Item: PLowerTextoutItem;
  DC: HDC;
  iItem: integer;
  bCanJoin: boolean;
begin
  DC:= C.Handle; //it also applies C.Font and C.Brush to DC
  LowerTextout_Begin(C);

  //underline/strikeout line would be painted from the first char of the run to its last char
  bCanJoin:= not (fsUnderline in C.Font.Style) and not (fsStrikeOut in C.Font.Style);
  _RunLen:= 0;
  _AsciiWidthsState:= Unknown; //widths depend on the font

  for iItem:= 0 to AItemCount-1 do
  begin
    Item:= @AItems[iItem];
    if bCanJoin and (Length(Item^.Text)=1) then
      RunAdd(Item^.X, Item^.Y, Item^.Text[1])
    else
    if bCanJoin and
      not (TLowerTextoutFlag.Ligatures in Item^.Flags) and
      IsJoinableAscii(Item^.Text) then
      RunAddAscii(Item^.X, Item^.Y, Item^.Text)
    else
    begin
      //keep the order of painting, items can overlap
      RunFlush;
      LowerTextout_Out(
        Item^.X,
        Item^.Y,
        Item^.Text,
        TLowerTextoutFlag.Ligatures in Item^.Flags
        );
    end;
  end;

  RunFlush;
  LowerTextout_End;
end;

end.

