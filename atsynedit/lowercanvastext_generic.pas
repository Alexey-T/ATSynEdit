{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Generic;

{$mode objfpc}{$H+}

interface

uses
  Graphics,
  LowerCanvasText;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);   

implementation

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);   
var
  Item: PLowerTextoutItem;
  i: integer;
begin
  for i:= 0 to AItemCount-1 do
  begin
    Item:= @AItems[i];
    C.TextOut(Item^.X, Item^.Y, UTF8Encode(Item^.Text));
  end;
end;

end.
