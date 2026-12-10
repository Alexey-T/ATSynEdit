{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATStringProc_Arrays;

{$mode objfpc}{$H+}

interface

type
  TATIntArray = array of integer;
  TATInt64Array = array of Int64;
  TATPointPair = packed record X, Y, X2, Y2: integer; end;
  TATPointPairArray = array of TATPointPair;

type
  TATMarkerMarkerRecord = record
    Tag: integer;
    TagEx: integer;
    PosX: integer;
    PosY: integer;
    SelX: integer;
    SelY: integer;
    MicromapMode: integer;
  end;
  TATMarkerMarkerArray = array of TATMarkerMarkerRecord;

type
  TATMarkerAttribRecord = record
    Tag: integer;
    TagEx: integer;
    PosX: integer;
    PosY: integer;
    SelX: integer;
    ColorFont: integer;
    ColorBG: integer;
    ColorBorder: integer;
    FontStyles: integer;
    BorderLeft: integer;
    BorderRight: integer;
    BorderUp: integer;
    BorderDown: integer;
    MicromapMode: integer;
  end;
  TATMarkerAttribArray = array of TATMarkerAttribRecord;

const
  //TATEditorCharSize uses this constant.
  //must be some big value from e.g. 100 to e.g. 10K.
  ATEditorCharXScale = 1024;

  //if line is longer - all line chars will be rendered in normal-width (100%) cells
  //so all CJK chars (full width 200%) will overlap by design
  ATEditorMaxFixedArray = 4*1024;

type
  //must be with Int64 items, 32-bit is not enough for single line with len>40M
  TATIntFixedArray = record
    Data: packed array[0..ATEditorMaxFixedArray-1] of Int64;
    Len: SizeInt;
  end;

  //must be with Longint items, it's for Dx offsets for rendering
  TATInt32FixedArray = record
    Data: packed array[0..ATEditorMaxFixedArray-1] of Longint;
    Len: SizeInt;
  end;

function MarkerArrayToString(const Ar: TATMarkerMarkerArray): string;
function PointPairArrayToString(const A: TATPointPairArray): string;

procedure StringToMarkerArray(out Ar: TATMarkerMarkerArray; const S: string);
procedure StringToPointPairArray(out A: TATPointPairArray; const S: string);

function DebugIntFixedArray(const Info: TATIntFixedArray): string;

implementation

uses
  SysUtils,
  Classes,
  ATStringProc,
  ATStringProc_Separator;

function PointPairArrayToString(const A: TATPointPairArray): string;
var
  L: TStringList;
  NLen, i: integer;
begin
  NLen:= Length(A);
  if NLen=0 then
    exit('');

  if NLen=1 then
    exit(
      IntToStr(A[0].X)+','+IntToStr(A[0].Y)+';'+
      IntToStr(A[0].X2)+','+IntToStr(A[0].Y2)+';'
      );

  L:= TStringList.Create;
  try
    L.LineBreak:= ';';
    L.TrailingLineBreak:= true;
    L.Capacity:= NLen*2;
    for i:= 0 to NLen-1 do
    begin
      L.Add( IntToStr(A[i].X)+','+IntToStr(A[i].Y) );
      L.Add( IntToStr(A[i].X2)+','+IntToStr(A[i].Y2) );
    end;
    Result:= L.Text;
  finally
    FreeAndNil(L);
  end;
end;


function MarkerArrayToString(const Ar: TATMarkerMarkerArray): string;
var
  L: TStringList;
  i: integer;
begin
  if Length(Ar)=0 then
    exit('');
  L:= TStringList.Create;
  try
    L.LineBreak:= ',';
    L.TrailingLineBreak:= true;
    for i:= 0 to High(Ar) do
    begin
      L.Add(IntToStr(Ar[i].PosX));
      L.Add(IntToStr(Ar[i].PosY));
      L.Add(IntToStr(Ar[i].SelX));
      L.Add(IntToStr(Ar[i].SelY));
      L.Add(IntToStr(Ar[i].Tag));
      L.Add(IntToStr(Ar[i].TagEx));
      L.Add(IntToStr(Ar[i].MicromapMode));
    end;
    Result:= L.Text;
  finally
    FreeAndNil(L);
  end;
end;


procedure StringToMarkerArray(out Ar: TATMarkerMarkerArray; const S: string);
var
  Sep: TATStringSeparator;
  Len: integer;
  i: integer;
begin
  Ar:= nil;
  if S='' then
    exit;

  Len:= SFindCharCount(S, ',');
  if Len=0 then exit;
  SetLength(Ar, Len div 7);

  Sep.Init(S);
  for i:= 0 to Length(Ar)-1 do
  begin
    Sep.GetItemInt(Ar[i].PosX, 0);
    Sep.GetItemInt(Ar[i].PosY, 0);
    Sep.GetItemInt(Ar[i].SelX, 0);
    Sep.GetItemInt(Ar[i].SelY, 0);
    Sep.GetItemInt(Ar[i].Tag, 0);
    Sep.GetItemInt(Ar[i].TagEx, 0);
    Sep.GetItemInt(Ar[i].MicromapMode, 0);
  end;
end;


procedure StringToPointPairArray(out A: TATPointPairArray; const S: string);
var
  Sep: TATStringSeparator;
  SItem, S1, S2: string;
  i, NLen: integer;
begin
  NLen:= SFindCharCount(S, ';') div 2;
  A:= nil;
  SetLength(A, NLen);
  Sep.Init(S, ';');
  for i:= 0 to NLen-1 do
  begin
    Sep.GetItemStr(SItem);
    SSplitByChar(SItem, ',', S1, S2);
    A[i].X:= StrToIntDef(S1, 0);
    A[i].Y:= StrToIntDef(S2, 0);

    Sep.GetItemStr(SItem);
    SSplitByChar(SItem, ',', S1, S2);
    A[i].X2:= StrToIntDef(S1, -1);
    A[i].Y2:= StrToIntDef(S2, -1);
  end;
end;

function DebugIntFixedArray(const Info: TATIntFixedArray): string;
var
  i: integer;
begin
  Result:= '';
  for i:= 0 to Info.Len-1 do
    Result+= IntToStr(Info.Data[i])+'% ';
end;

end.

