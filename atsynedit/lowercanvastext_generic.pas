{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Generic;

{$mode objfpc}{$H+}

interface

uses
  Graphics;

procedure LowerTextout_Begin(C: TCanvas);
procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
procedure LowerTextout_End();

implementation

var
  _Canvas: TCanvas;

procedure LowerTextout_Begin(C: TCanvas);
begin
  _Canvas:= C;
end;

procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
begin
  _Canvas.TextOut(AX, AY, UTF8Encode(AText));
end;

procedure LowerTextout_End();
begin
  _Canvas:= nil;
end;

end.
