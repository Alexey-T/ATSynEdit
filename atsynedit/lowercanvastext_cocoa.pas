{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Cocoa;

{$mode objfpc}{$H+}

interface

uses
  Graphics;

procedure LowerTextout_Begin(C: TCanvas);
procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
procedure LowerTextout_End();

implementation

uses
  Classes, SysUtils, Types, Math,
  LCLType,
  MacOSAll,
  CocoaGDIObjects;

const
  MaxCachedFonts = 16;

type
  ECocoaTextException = class(Exception);

  // Cache key: the properties of the canvas font which matter for the
  // created font record.
  TFontKey = record
    Name: string;
    Size: Integer;
    Bold: Boolean;
    Italic: Boolean;
    Underline: Boolean;
    StrikeOut: Boolean;
  end;

  // Cached per font: retained NSFont (toll-free bridged to CTFont) of the
  // canvas, ascent in pixels from the text top edge to the baseline,
  // underline/strikeout metrics, antialiasing flag of the LCL font.
  TCachedFont = record
    Key: TFontKey;
    Font: CTFontRef;      // retained, released in unit finalization
    Attrs: CFDictionaryRef; // (kCTFontAttributeName: Font), the attributes of each drawn string
    Ascent: Integer;
    UnderlinePos: Integer;  // distance from baseline down to the underline (positive)
    UnderlineThick: Integer;
    StrikeoutPos: Integer;  // distance from baseline down to the strikeout line (positive)
    Antialiased: Boolean;
  end;

var
  CachedFonts: array[0..MaxCachedFonts - 1] of TCachedFont;
  CachedCount: Integer = 0;

  // State kept between LowerTextout_Begin and LowerTextout_End.
  BegunCG: CGContextRef = nil; // not nil: its graphics state is saved, LowerTextout_End restores it
  BegunHeight: Integer = 0;
  BegunFont: CTFontRef = nil;
  BegunAttrs: CFDictionaryRef = nil;
  BegunAscent: Integer = 0;
  BegunUnderlinePos: Integer = 0;
  BegunStrikeoutPos: Integer = 0;
  BegunStyle: TFontStyles = [];

procedure MakeFontKey(AFont: TFont; out Key: TFontKey);
begin
  Key.Name := AFont.Name;
  Key.Size := AFont.Size;
  if Key.Size <= 0 then
    Key.Size := 10;
  Key.Bold := fsBold in AFont.Style;
  Key.Italic := fsItalic in AFont.Style;
  Key.Underline := fsUnderline in AFont.Style;
  Key.StrikeOut := fsStrikeOut in AFont.Style;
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

{ Adds the font currently selected in the DC to the cache, with metrics
  taken via CoreText (NSFont is toll-free bridged to CTFont, exactly how
  LCL itself passes TCocoaFont.Font into kCTFontAttributeName).
  The NSFont pointer is retained: the canvas can free its TCocoaFont at any
  time, the cache must not hold a dangling pointer. }
procedure ClearCachedFonts;
var
  j: Integer;
begin
  for j := 0 to CachedCount - 1 do
  begin
    if CachedFonts[j].Attrs <> nil then
      CFRelease(CachedFonts[j].Attrs);
    if CachedFonts[j].Font <> nil then
      CFRelease(CachedFonts[j].Font);
  end;
  CachedCount := 0;
end;

procedure AddCachedFont(const Key: TFontKey; ADC: TCocoaContext);
var
  CocoaFont: TCocoaFont;
  CTFont: CTFontRef;
  Keys: array[0..0] of Pointer;
  Values: array[0..0] of Pointer;
  Attrs: CFDictionaryRef;
begin
  // cache is full (e.g. after zooming through many sizes): drop all entries
  if CachedCount >= MaxCachedFonts then
    ClearCachedFonts;

  CocoaFont := ADC.Font;
  if not Assigned(CocoaFont) then
    Exit;

  CTFont := CTFontRef(CocoaFont.Font);

  // the attributes depend on the font only, so the dictionary is made once
  // per font, not once per drawn string
  Keys[0] := Pointer(kCTFontAttributeName);
  Values[0] := Pointer(CTFont);
  Attrs := CFDictionaryCreate(kCFAllocatorDefault, @Keys[0], @Values[0], 1,
    @kCFTypeDictionaryKeyCallBacks, @kCFTypeDictionaryValueCallBacks);
  if Attrs = nil then
    Exit;

  CachedFonts[CachedCount].Key := Key;
  CachedFonts[CachedCount].Font := CTFontRef(CFRetain(CocoaFont.Font));
  CachedFonts[CachedCount].Attrs := Attrs;
  CachedFonts[CachedCount].Ascent := Round(CTFontGetAscent(CTFont));

  // CTFontGetUnderlinePosition returns a negative value (below baseline),
  // store the distance as positive
  CachedFonts[CachedCount].UnderlinePos :=
    -Round(CTFontGetUnderlinePosition(CTFont));
  CachedFonts[CachedCount].UnderlineThick :=
    Max(1, Round(CTFontGetUnderlineThickness(CTFont)));

  // strikeout line is taken at half of the x-height below the baseline
  // (positive distance), like LCL draws it above the baseline in flipped coords
  CachedFonts[CachedCount].StrikeoutPos :=
    Round(CTFontGetXHeight(CTFont) / 2);

  CachedFonts[CachedCount].Antialiased := CocoaFont.Antialiased;

  Inc(CachedCount);
end;

procedure SetFillColor(AGC: CGContextRef; AColor: TColor);
var
  RGB: TColorRef;
begin
  // TColor may hold a system color constant, resolve it first
  RGB := ColorToRGB(AColor);
  CGContextSetRGBFillColor(AGC,
    Red(RGB) / 255, Green(RGB) / 255, Blue(RGB) / 255, 1.0);
  CGContextSetRGBStrokeColor(AGC,
    Red(RGB) / 255, Green(RGB) / 255, Blue(RGB) / 255, 1.0);
end;

{
Text output via CoreText, split into three procedures so that each line
output is as cheap as possible (the same contract as in LowerCanvasText_Qt5/Qt6):

- LowerTextout_Begin(C): takes the font properties of the canvas (family,
  size, style, color), finds/creates a cached font record, saves the
  graphics state of the CG context of the canvas and sets all that is the
  same for every string: flipped coordinates, antialiasing, color, line
  width. Called once per series of outputs.
- LowerTextout_Out(X, Y, S): draws the string with CoreText.
  Y is the top of the text, the baseline lands at Y + ascent of the base
  font (cached), the same contract NativeTextOut had.
  It must not leave the graphics state changed, and the caller must not
  paint anything else on the canvas between Begin and End.
- LowerTextout_End(): restores the graphics state and resets the unit state.
  It must be called after each Begin. The CG context belongs to LCL,
  cached fonts live until unit finalization.

Path 2 against fractional glyph advances (CoreText has no hinting, advances
of a typical monospaced font are fractional, e.g. Menlo 14pt gives about
8.4 px; "path 1" of the Qt units - full hinting - does not work on macOS).
A fractional advance makes CoreText place next glyphs at cumulative
fractional positions - a string of N chars "creeps" a few pixels away from
N*advance, while the editor measures columns by rounded integer widths
(LCL Cocoa GetTextExtentPoint rounds the CTLine width, so the editor's
char width is Round(advance), and column i is placed at X + i*charWidth).
Instead of drawing the whole fragment via CTLineDraw (which positions
glyphs at cumulative fractional advances), the fragment is laid out, but
each glyph is drawn on an integer grid: the position of glyph j is the sum
of the per-glyph ROUNDED advances of glyphs 0..j-1:
- for the common editor case (monospaced font, ASCII fragment) every
  rounded advance equals the editor's char width, so glyph j lands exactly
  at X + j*TextWidth(char) - the same grid the editor uses for the caret,
  selection and column highlighting;
- rounding each advance (not the cumulative sum!) keeps the grid aligned
  with the editor on long lines: rounding the cumulative sum would drift
  from the editor grid by up to N*0.5 px;
- combining marks have zero advance and stay on the origin of their base
  char; per-glyph deviations of bold/italic faces are quantized the same
  deterministic way for every repaint.
This is the same approach LCL itself uses in TCocoaContext.TextOut when
the caller passes inter-char deltas (CharsDelta): cumulative integer
positions are fed into CTFontDrawGlyphs.
}

procedure LowerTextout_Begin(C: TCanvas);
var
  CocoaDC: TCocoaContext;
  CG: CGContextRef;
  Key: TFontKey;
  idx: Integer;
begin
  // Begin without End: restore the graphics state saved by the previous Begin
  LowerTextout_End();

  if not C.HandleAllocated then
    exit;

  if not (TObject(C.Handle) is TCocoaContext) then
    raise ECocoaTextException.Create('Invalid Cocoa context handle in HDC');
  CocoaDC := TCocoaContext(C.Handle);

  CG := CocoaDC.CGContext;
  if not Assigned(CG) then
    exit;

  MakeFontKey(C.Font, Key);

  // the font of the canvas is already selected into the DC by LCL
  // (TCanvas.Font changes go through SelectObject), so cache it per key
  idx := FindCachedFont(Key);
  if idx < 0 then
  begin
    { Slow path: create the cache entry from the DC font }
    AddCachedFont(Key, CocoaDC);
    idx := FindCachedFont(Key);
    if idx < 0 then
      exit;
  end;
  { Fast path: the font is already in the cache }

  BegunFont := CachedFonts[idx].Font;
  BegunAttrs := CachedFonts[idx].Attrs;
  BegunAscent := CachedFonts[idx].Ascent;
  BegunUnderlinePos := CachedFonts[idx].UnderlinePos;
  BegunStrikeoutPos := CachedFonts[idx].StrikeoutPos;
  BegunStyle := C.Font.Style;
  BegunHeight := CocoaDC.Size.cy;

  // All of the graphics state is the same for every string of the series,
  // so it is saved and set here once, and restored in LowerTextout_End.
  CGContextSaveGState(CG);
  BegunCG := CG;

  // replicate the coordinate flip of TCocoaContext.TextOut:
  // after it, Y grows down and the text position is given as
  // Height - AY - ascent (the same formula LCL uses with
  // FSize.Height and Font.Font.ascender)
  CGContextTranslateCTM(CG, 0, BegunHeight);
  CGContextScaleCTM(CG, 1, -1);
  CGContextSetTextMatrix(CG, CGAffineTransformIdentity);
  CGContextSetShouldAntialias(CG, CBool(CachedFonts[idx].Antialiased));
  SetFillColor(CG, C.Font.Color);
  CGContextSetLineWidth(CG, CachedFonts[idx].UnderlineThick);
end;

procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
var
  Str: CFStringRef;
  AttrStr: CFAttributedStringRef;
  CoreLine: CTLineRef;
  Runs: CFArrayRef;
  RunCount, RunIdx: Integer;
  CurRun: CTRunRef;
  CurGlyphCount: Integer;
  Glyphs: array of CGGlyph = nil;
  Advances: array of CGSize = nil;
  Positions: array of CGPoint = nil;
  j: Integer;
  CumX: Double;
  YPrime, BaseY: CGFloat;
  CG: CGContextRef;
  RunFont: CTFontRef;
begin
  CG := BegunCG;
  if (CG = nil) or (AText = '') then
    exit;

  // The string, the attributed string and the line are made from the text,
  // so they are created (and must be released) for each call.
  // The attributed string copies the text and the line keeps all it needs,
  // so each source object is released as soon as the next one is created.
  Str := CFStringCreateWithCharacters(kCFAllocatorDefault,
    UniCharPtr(@AText[1]), Length(AText));
  if Str = nil then
    exit;
  AttrStr := CFAttributedStringCreate(kCFAllocatorDefault, Str, BegunAttrs);
  CFRelease(Str);
  if AttrStr = nil then
    exit;
  CoreLine := CTLineCreateWithAttributedString(AttrStr);
  CFRelease(AttrStr);
  if CoreLine = nil then
    exit;

  try
    YPrime := BegunHeight - AY - BegunAscent;
    CGContextSetTextPosition(CG, AX, YPrime);
    BaseY := 0; // all positions are relative to the text position

    Runs := CTLineGetGlyphRuns(CoreLine);
    RunCount := CFArrayGetCount(Runs);
    CumX := 0;
    for RunIdx := 0 to RunCount - 1 do
    begin
      CurRun := CTRunRef(CFArrayGetValueAtIndex(Runs, RunIdx));
      CurGlyphCount := CTRunGetGlyphCount(CurRun);
      if CurGlyphCount <= 0 then
        Continue;

      SetLength(Glyphs, CurGlyphCount);
      CTRunGetGlyphs(CurRun, CFRangeMake(0, 0), @Glyphs[0]);

      SetLength(Advances, CurGlyphCount);
      CTRunGetAdvances(CurRun, CFRangeMake(0, 0), @Advances[0]);

      // Path 2: each glyph origin is the sum of the per-glyph ROUNDED
      // advances - a deterministic integer pixel grid. This mirrors
      // LCL's own TCocoaContext.TextOut with CharsDelta (integer
      // inter-char deltas from the editor) and matches the editor's
      // column grid exactly: the editor measures a monospaced char as
      // Round(advance) and places column i at X + i*charWidth.
      // Rounding the cumulative sum instead would drift from the
      // editor grid by up to N*0.5 px on long lines.
      SetLength(Positions, CurGlyphCount);
      for j := 0 to CurGlyphCount - 1 do
      begin
        Positions[j].x := CumX;
        Positions[j].y := BaseY;
        CumX := CumX + Advances[j].width;
      end;

      RunFont := CTFontRef(CFDictionaryGetValue(CTRunGetAttributes(CurRun),
        kCTFontAttributeName));
      if RunFont = nil then
        RunFont := BegunFont;
      CTFontDrawGlyphs(RunFont, @Glyphs[0], @Positions[0],
        CurGlyphCount, CG);
    end;

    // underline/strikeout are not drawn by CTFontDrawGlyphs,
    // paint them manually like LCL does;
    // in the flipped coordinates Y grows down from the baseline,
    // so the underline is at +UnderlinePos
    if (fsUnderline in BegunStyle) or (fsStrikeOut in BegunStyle) then
    begin
      if fsUnderline in BegunStyle then
      begin
        CGContextMoveToPoint(CG, AX, YPrime + BegunUnderlinePos);
        CGContextAddLineToPoint(CG, AX + Round(CumX), YPrime + BegunUnderlinePos);
      end;
      if fsStrikeOut in BegunStyle then
      begin
        CGContextMoveToPoint(CG, AX, YPrime + BegunStrikeoutPos);
        CGContextAddLineToPoint(CG, AX + Round(CumX), YPrime + BegunStrikeoutPos);
      end;
      CGContextStrokePath(CG);
    end;
  finally
    CFRelease(CoreLine);
  end;
end;

procedure LowerTextout_End();
begin
  { Restore the graphics state saved in LowerTextout_Begin. The CG context
    belongs to LCL, fonts are retained by the cache - nothing to free here. }
  if BegunCG <> nil then
    CGContextRestoreGState(BegunCG);
  BegunCG := nil;
  BegunFont := nil;
  BegunAttrs := nil;
  BegunAscent := 0;
  BegunStyle := [];
end;

initialization
  CachedCount := 0;

finalization
  LowerTextout_End();
  ClearCachedFonts;

end.
