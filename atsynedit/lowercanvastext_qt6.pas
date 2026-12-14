{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Qt6;

{$mode objfpc}{$H+}

interface

uses
  Graphics,
  LowerCanvasText;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);

implementation

uses
  Classes, SysUtils, Types,
  LCLType,
  Qt6, qtobjects;

type
  ECairoException = class(Exception);

  TFontKey = record
    Name: string;
    Size: Integer;
    Bold: Boolean;
    Italic: Boolean;
    Underline: Boolean;
    StrikeOut: Boolean;
  end;

  TCachedFont = record
    Key: TFontKey;
    Font: QFontH;
    Metrics: QFontMetricsH;
    Ascent: Integer;
  end;

const
  MaxCachedFonts = 16;

var
  CachedFonts: array[0..MaxCachedFonts - 1] of TCachedFont;
  CachedCount: Integer = 0;
  DefaultFontName: string;
  DefaultFontSize: Integer;
  DefaultFontInited: Boolean = False;
  i: Integer;

  // State kept between LowerTextout_Begin and LowerTextout_End.
  BegunPainter: QPainterH = nil;
  BegunFont: QFontH = nil;
  BegunAscent: Integer = 0;
  BegunPenColor: TColor = clBlack;

procedure EnsureDefaultFont;
var
  DefFont: QFontH;
  Family: WideString;
begin
  if not DefaultFontInited then
  begin
    DefFont := QFont_Create();
    QApplication_font(DefFont);
    QFont_family(DefFont, @Family);
    DefaultFontName := UTF8Encode(Family);
    DefaultFontSize := QFont_pointSize(DefFont);
    if DefaultFontSize <= 0 then
      DefaultFontSize := 10;
    QFont_destroy(DefFont);
    DefaultFontInited := True;
  end;
end;

procedure MakeFontKey(AFont: TFont; out Key: TFontKey);
begin
  Key.Bold := fsBold in AFont.Style;
  Key.Italic := fsItalic in AFont.Style;
  Key.Underline := fsUnderline in AFont.Style;
  Key.StrikeOut := fsStrikeOut in AFont.Style;

  if (AFont.Name = '') or AFont.IsDefault then
  begin
    EnsureDefaultFont;
    Key.Name := DefaultFontName;
  end
  else
    Key.Name := AFont.Name;

  if AFont.Size <= 0 then
  begin
    EnsureDefaultFont;
    Key.Size := DefaultFontSize;
  end
  else
    Key.Size := AFont.Size;

  if Key.Size <= 0 then
    Key.Size := 10;
end;

function SameFontKey(const A, B: TFontKey): Boolean;
begin
  Result :=
    (A.Size = B.Size) and
    (A.Bold = B.Bold) and
    (A.Italic = B.Italic) and
    (A.Underline = B.Underline) and
    (A.StrikeOut = B.StrikeOut) and
    (CompareText(A.Name, B.Name) = 0);
end;

function FindCachedFont(const Key: TFontKey): Integer;
var
  j: Integer;
begin
  for j := 0 to CachedCount - 1 do
    if SameFontKey(CachedFonts[j].Key, Key) then
      Exit(j);
  Result := -1;
end;

{ Creates a QFont, returns live objects for the cache.
  IMPORTANT: Font and Metrics are NOT destroyed here - they are owned by the cache. }
{ Path 1 against fractional glyph advances. A fractional advance makes Qt
  place next glyphs at fractional positions - a string of N chars "creeps"
  a few pixels away from N*advance.
  Tool 1 (primary): QFontPreferFullHinting - FreeType with full hinting
  quantizes the advance of monospaced fonts to whole pixels.
  Tool 2 (fallback): if the advance is still fractional with full hinting,
  try the nearest pixelSize (+-2) with an integral advance; if not found,
  keep the original size (editor metrics are not changed without a guarantee).
  The qt6 bindings have no qreal advance method for a single char,
  so the width is taken via QFontMetricsF_size() into QSizeF. }
procedure AdjustFontSizeToIntegralAdvance(Font: QFontH);
const
  cMaxDelta = 2;
var
  Info: QFontInfoH;
  BasePx, Px, Delta, BestPx: Integer;
  FM: QFontMetricsFH;
  SZ: QSizeFH;
  WS: WideString;
  Adv, Diff: Double;
begin
  QFont_setHintingPreference(Font, QFontPreferFullHinting);

  Info := QFontInfo_Create(Font);
  BasePx := QFontInfo_pixelSize(Info);
  QFontInfo_Destroy(Info);
  if BasePx <= 0 then
    exit;

  WS := 'M';
  BestPx := 0;
  for Delta := 0 to cMaxDelta do
  begin
    Px := BasePx + Delta;
    QFont_setPixelSize(Font, Px);
    FM := QFontMetricsF_Create(Font);
    SZ := QSizeF_Create();
    QFontMetricsF_size(FM, SZ, 0, @WS);
    Adv := QSizeF_width(SZ);
    QSizeF_Destroy(SZ);
    QFontMetricsF_destroy(FM);
    Diff := Abs(Adv - Round(Adv));
    if Diff < 0.01 then
    begin
      BestPx := Px; // first integral size - closest to the original one
      break;
    end;

    if Delta > 0 then
    begin
      Px := BasePx - Delta;
      if Px > 0 then
      begin
        QFont_setPixelSize(Font, Px);
        FM := QFontMetricsF_Create(Font);
        SZ := QSizeF_Create();
        QFontMetricsF_size(FM, SZ, 0, @WS);
        Adv := QSizeF_width(SZ);
        QSizeF_Destroy(SZ);
        QFontMetricsF_destroy(FM);
        Diff := Abs(Adv - Round(Adv));
        if Diff < 0.01 then
        begin
          BestPx := Px;
          break;
        end;
      end;
    end;
  end;

  // no integral size in the +-2 window - restore the original pixelSize
  if BestPx = 0 then
    BestPx := BasePx;
  QFont_setPixelSize(Font, BestPx);
end;

procedure CreateFontForContext(const Key: TFontKey;
  out Font: QFontH; out Metrics: QFontMetricsH; out Ascent: Integer);
var
  Weight: QtFontWeight;
  WS: WideString;
begin
  Font := QFont_Create();

  WS := Key.Name;
  QFont_setFamily(Font, @WS);
  QFont_setPointSize(Font, Key.Size);

  // Qt6 uses the weight scale 100..900 (Normal=400, Bold=700),
  // not the old Qt5 integer scale 1..99 (Normal=50, Bold=75).
  if Key.Bold then
    Weight := QtFontWeight_Bold
  else
    Weight := QtFontWeight_Normal;
  QFont_setWeight(Font, Weight);

  QFont_setItalic(Font, Key.Italic);
  QFont_setUnderline(Font, Key.Underline);
  QFont_setStrikeOut(Font, Key.StrikeOut);

  // Path 1 against fractional glyph advances: kerning is disabled (string
  // width becomes exactly the sum of per-char advances) and the nearest
  // pixelSize with an integral advance is selected. With integral advances
  // the pen never leaves integer coordinates and int width() stops
  // diverging from the sum of char widths.
  QFont_setKerning(Font, False);
  AdjustFontSizeToIntegralAdvance(Font);

  Metrics := QFontMetrics_Create(Font);
  Ascent := QFontMetrics_ascent(Metrics);
end;

procedure AddCachedFont(const Key: TFontKey; Font: QFontH;
  Metrics: QFontMetricsH; Ascent: Integer);
begin
  if CachedCount >= MaxCachedFonts then
    Exit;

  CachedFonts[CachedCount].Key := Key;
  CachedFonts[CachedCount].Font := Font;
  CachedFonts[CachedCount].Metrics := Metrics;
  CachedFonts[CachedCount].Ascent := Ascent;
  Inc(CachedCount);
end;

procedure SetPenColor(Painter: QPainterH; AColor: TColor);
var
  Color: TQColor;
begin
  // TQColor from the Qt6 bindings is a 14-byte packed record; the only safe
  // way to build it is QColor_fromRgb, exactly like LCL's ColorRefToTQColor.
  // (A hand-made small R,G,B,A record gives garbage in ColorSpec and
  // QPainter_setPen silently stops drawing any glyphs.)
  QColor_fromRgb(@Color, Red(AColor), Green(AColor), Blue(AColor), 255);
  QPainter_setPen(Painter, @Color);
end;

{
Text output via QPainter, split into three procedures so that each line
output is as cheap as possible (the same contract as in LowerCanvasText_Qt5):

- LowerTextout_Begin(C): takes the font properties of the canvas (family,
  size, style, color), finds/creates a cached QFont, applies it and the pen
  color to the canvas QPainter. Called once per series of outputs.
- LowerTextout_Out(X, Y, S): only QPainter_drawText. The pen is re-applied
  from the Begin snapshot (a single setPen - LCL's FillRect of the selection
  background between Out calls overwrites the painter pen), the font stays
  set. QPainter_drawText draws only the glyphs, the background behind the
  text is not touched.
  Y is the top of the text, the baseline lands at Y + ascent of the base
  font (cached), the same contract NativeTextOut had.
- LowerTextout_End(): resets the state. The canvas QPainter is not destroyed
  (it belongs to LCL), cached fonts live until unit finalization.
}

procedure LowerTextout_Begin(C: TCanvas);
var
  QtDC: TQtDeviceContext;
  Key: TFontKey;
  idx: Integer;
  NewFont: QFontH;
  Metrics: QFontMetricsH;
  Ascent: Integer;
begin
  BegunPainter := nil;
  BegunFont := nil;
  BegunAscent := 0;
  BegunPenColor := clBlack;

  if not C.HandleAllocated then
    exit;

  QtDC := TQtDeviceContext(C.Handle);
  BegunPainter := QtDC.Widget;
  if not Assigned(BegunPainter) then
    raise ECairoException.Create('Invalid QPainter handle in HDC');

  MakeFontKey(C.Font, Key);

  idx := FindCachedFont(Key);
  if idx >= 0 then
  begin
    { Fast path: the font is already in the cache }
    BegunFont := CachedFonts[idx].Font;
    BegunAscent := CachedFonts[idx].Ascent;
  end
  else
  begin
    { Slow path: create the font and store it in the cache ALIVE }
    CreateFontForContext(Key, NewFont, Metrics, Ascent);
    AddCachedFont(Key, NewFont, Metrics, Ascent);
    BegunFont := NewFont;
    BegunAscent := Ascent;
  end;

  BegunPenColor := C.Font.Color;
  QPainter_setFont(BegunPainter, BegunFont);
  SetPenColor(BegunPainter, BegunPenColor);
end;

procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
var
  WS: WideString;
begin
  if (BegunPainter = nil) or (AText = '') then
    exit;

  // QPainter_drawText needs a pointer to a WideString variable; taking @AText
  // of a const parameter is not reliable here, so copy to a local first
  // (same as the previous NativeTextOut did).
  WS := AText;

  // Re-apply the pen from the Begin snapshot: LCL CanvasFillRect (selection
  // background) between Out calls replaces the painter pen.
  SetPenColor(BegunPainter, BegunPenColor);

  QPainter_drawText(BegunPainter, AX, AY + BegunAscent, @WS);
end;

procedure LowerTextout_End();
begin
  { QPainter and fonts belong to the canvas/cache - nothing to free here,
    just reset the state so the next Begin starts clean. }
  BegunPainter := nil;
  BegunFont := nil;
  BegunAscent := 0;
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
      Item^.Text
      );
  end;

  LowerTextout_End;
end;

initialization
  CachedCount := 0;

finalization
  LowerTextout_End();
  for i := 0 to CachedCount - 1 do
  begin
    if Assigned(CachedFonts[i].Metrics) then
      QFontMetrics_destroy(CachedFonts[i].Metrics);
    if Assigned(CachedFonts[i].Font) then
      QFont_destroy(CachedFonts[i].Font);
  end;
  CachedCount := 0;

end.
