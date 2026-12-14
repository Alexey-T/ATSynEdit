{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Cocoa;

{$mode objfpc}{$H+}

interface

uses
  Graphics,
  LowerCanvasText;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);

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

  // Part of a laid out string which is drawn with one font: the font of the
  // canvas, or a fallback font which CoreText took for chars missing in it.
  TLaidRun = record
    Font: CTFontRef;   // retained
    First: Integer;    // index in TLaidText.Glyphs/Positions
    Count: Integer;
  end;

  // Laid out string: all that is needed to draw it again without CoreText
  // layout. It depends on the font and the text only, not on the position,
  // the color and the context.
  TLaidText = record
    Text: UnicodeString; // cache key, with FontIndex
    FontIndex: Integer;  // cache key: index in CachedFonts
    Hash: Cardinal;
    Next: Integer;       // next item with the same hash bucket, or -1
    Runs: array of TLaidRun;
    RunCount: Integer;
    Glyphs: array of CGGlyph;
    Positions: array of CGPoint; // relative to the text position
    Width: Double;
  end;
  PLaidText = ^TLaidText;

  // Glyphs of one font in the current batch, at absolute positions.
  TGlyphGroup = record
    Font: CTFontRef;   // retained while the batch is collected
    Glyphs: array of CGGlyph;
    Positions: array of CGPoint;
    Count: Integer;
  end;
  PGlyphGroup = ^TGlyphGroup;

const
  // Cache of laid out strings. On each repaint the editor draws almost the same
  // strings (tokens of the visible lines) as on the previous one, so the layout,
  // which takes more time than the drawing, is made once per string.
  // When the cache is full, it is cleared at once: it is refilled by one repaint.
  MaxLaidTexts = 8192;
  MaxLaidChars = 400000;     // limit of the total length of cached strings
  MaxLaidTextLen = 2000;     // longer strings are not cached
  LaidBucketCount = 16384;   // power of 2

var
  CachedFonts: array[0..MaxCachedFonts - 1] of TCachedFont;
  CachedCount: Integer = 0;

  LaidTexts: array of TLaidText;      // allocated on the first use
  LaidBuckets: array of Integer;      // index in LaidTexts, or -1
  LaidCount: Integer = 0;
  LaidChars: Integer = 0;
  LaidTemp: TLaidText;                // for strings which are not cached

  // Glyphs of the current batch, grouped by font; the arrays are kept
  // between batches, to not allocate them on each repaint.
  Groups: array of TGlyphGroup;
  GroupCount: Integer = 0;
  GroupLast: Integer = 0;   // index of the last used group
  Lines: array of CGPoint;  // underline/strikeout segments: pairs of points
  LineCount: Integer = 0;

  // State kept between LowerTextout_Begin and LowerTextout_End.
  BegunCG: CGContextRef = nil; // not nil: its graphics state is saved, LowerTextout_End restores it
  BegunHeight: Integer = 0;
  BegunFont: CTFontRef = nil;
  BegunFontIndex: Integer = 0; // index in CachedFonts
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
procedure ClearLaidText(var L: TLaidText);
var
  j: Integer;
begin
  for j := 0 to L.RunCount - 1 do
    if L.Runs[j].Font <> nil then
      CFRelease(L.Runs[j].Font);
  L.RunCount := 0;
  L.Text := '';
  L.Runs := nil;
  L.Glyphs := nil;
  L.Positions := nil;
end;

procedure ClearLaidTexts;
var
  j: Integer;
begin
  for j := 0 to LaidCount - 1 do
    ClearLaidText(LaidTexts[j]);
  LaidCount := 0;
  LaidChars := 0;
  for j := 0 to High(LaidBuckets) do
    LaidBuckets[j] := -1;
end;

procedure ClearCachedFonts;
var
  j: Integer;
begin
  // laid out strings refer to the cached fonts by index
  ClearLaidTexts;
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
Text output via CoreText. LowerTextout_OutBatch draws all items of a batch
(the same font, style and color) in three steps:

- LowerTextout_Begin(C): takes the font properties of the canvas (family,
  size, style, color), finds/creates a cached font record, saves the
  graphics state of the CG context of the canvas and sets all that is the
  same for every string: flipped coordinates, antialiasing, color, line
  width.
- BatchAdd(X, Y, S) for each item: takes the layout of the string from the
  cache and appends its glyphs, at absolute positions, to the glyph group of
  their font (the font of the canvas, or a fallback font).
  Y is the top of the text, the baseline lands at Y + ascent of the base
  font (cached), the same contract NativeTextOut had.
- BatchFlush: draws each glyph group with one CTFontDrawGlyphs call, and all
  underline/strikeout lines with one CGContextStrokeLineSegments call.
  This is the CoreText counterpart of one ExtTextOutW call with Dx on Windows
  (issue #435): usually the whole batch is drawn by one or two calls.
- LowerTextout_End(): restores the graphics state and resets the unit state.
  The CG context belongs to LCL, cached fonts live until unit finalization.

Glyph positions. CoreText has no hinting: the advance of a typical monospaced
font is fractional, e.g. about 9.63 px for Menlo 12 px. The glyphs are drawn
at these fractional advances, like CTLineDraw places them: the origin of
glyph j is the sum of the advances of glyphs 0..j-1, not rounded.
So the editor must count the columns with the same fractional char width:
ATEditorOptions.PreciseCalculationOfCharWidth must be True on macOS (the
char width is the width of 64 chars / 64). With the rounded char width the
caret is 60..130 px away from the text at column 300.
The Qt units do the opposite: they make each advance integer.

Layout cache. The layout of a string (CFString, attributed string, CTLine,
reading of glyphs and advances) takes more time than its drawing, and it
depends on the font and the text only. On each repaint the editor draws
almost the same strings as on the previous one, so the laid out strings are
kept in a cache (TLaidText), and BatchAdd for a cached string only copies
its glyphs and positions.
}

procedure LowerTextout_End(); forward;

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
  BegunFontIndex := idx;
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

{ Lays out AText with the font of the series: fills the glyphs and their
  positions. Result is False if CoreText failed. }
function LayoutText(const AText: UnicodeString; var L: TLaidText): Boolean;
var
  Str: CFStringRef;
  AttrStr: CFAttributedStringRef;
  CoreLine: CTLineRef;
  Runs: CFArrayRef;
  RunIdx: Integer;
  CurRun: CTRunRef;
  CurGlyphCount, GlyphCount: Integer;
  Advances: array of CGSize = nil;
  j: Integer;
  CumX: Double;
  RunFont: CTFontRef;
begin
  Result := False;
  L.RunCount := 0;
  L.Width := 0;

  // The string, the attributed string and the line are made from the text,
  // so they are created (and must be released) for each layout.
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
    Runs := CTLineGetGlyphRuns(CoreLine);
    GlyphCount := CTLineGetGlyphCount(CoreLine);
    SetLength(L.Glyphs, GlyphCount);
    SetLength(L.Positions, GlyphCount);
    SetLength(L.Runs, CFArrayGetCount(Runs));
    SetLength(Advances, GlyphCount);

    GlyphCount := 0;
    CumX := 0;
    for RunIdx := 0 to CFArrayGetCount(Runs) - 1 do
    begin
      CurRun := CTRunRef(CFArrayGetValueAtIndex(Runs, RunIdx));
      CurGlyphCount := CTRunGetGlyphCount(CurRun);
      if CurGlyphCount <= 0 then
        Continue;

      CTRunGetGlyphs(CurRun, CFRangeMake(0, 0), @L.Glyphs[GlyphCount]);
      CTRunGetAdvances(CurRun, CFRangeMake(0, 0), @Advances[0]);

      // Each glyph origin is the sum of the advances of the previous glyphs,
      // as CoreText gives them (fractional), like CTLineDraw places them.
      // The editor counts the columns with the same fractional char width
      // (ATEditorOptions.PreciseCalculationOfCharWidth).
      for j := 0 to CurGlyphCount - 1 do
      begin
        L.Positions[GlyphCount + j].x := CumX;
        L.Positions[GlyphCount + j].y := 0;
        CumX := CumX + Advances[j].width;
      end;

      RunFont := CTFontRef(CFDictionaryGetValue(CTRunGetAttributes(CurRun),
        kCTFontAttributeName));
      if RunFont = nil then
        RunFont := BegunFont;
      L.Runs[L.RunCount].Font := CTFontRef(CFRetain(RunFont));
      L.Runs[L.RunCount].First := GlyphCount;
      L.Runs[L.RunCount].Count := CurGlyphCount;
      Inc(L.RunCount);
      Inc(GlyphCount, CurGlyphCount);
    end;
    L.Width := CumX;
    Result := True;
  finally
    CFRelease(CoreLine);
  end;
end;

{ Gives the laid out AText for the font of the series: from the cache, or
  lays it out and adds to the cache. Result is nil if CoreText failed. }
function GetLaidText(const AText: UnicodeString): PLaidText;
var
  Hash: Cardinal;
  Len, Bucket, Idx, j: Integer;
  P: PWord;
begin
  Len := Length(AText);

  // long strings are rare and take much memory, they are not cached
  if Len > MaxLaidTextLen then
  begin
    ClearLaidText(LaidTemp);
    if LayoutText(AText, LaidTemp) then
      Result := @LaidTemp
    else
      Result := nil;
    exit;
  end;

  // FNV-1a hash of the font and the chars
  Hash := 2166136261 xor Cardinal(BegunFontIndex);
  P := PWord(Pointer(AText));
  {$push}{$Q-}{$R-}
  for j := 0 to Len - 1 do
    Hash := (Hash xor P[j]) * 16777619;
  {$pop}
  Bucket := Hash and (LaidBucketCount - 1);

  if LaidBuckets = nil then
  begin
    SetLength(LaidTexts, MaxLaidTexts);
    SetLength(LaidBuckets, LaidBucketCount);
    for j := 0 to High(LaidBuckets) do
      LaidBuckets[j] := -1;
  end;

  Idx := LaidBuckets[Bucket];
  while Idx >= 0 do
  begin
    Result := @LaidTexts[Idx];
    if (Result^.Hash = Hash) and (Result^.FontIndex = BegunFontIndex) and
      (Result^.Text = AText) then
      exit;
    Idx := Result^.Next;
  end;

  if (LaidCount >= MaxLaidTexts) or (LaidChars + Len > MaxLaidChars) then
    ClearLaidTexts;

  Result := @LaidTexts[LaidCount];
  if not LayoutText(AText, Result^) then
  begin
    ClearLaidText(Result^);
    exit(nil);
  end;
  Result^.Text := AText;
  Result^.FontIndex := BegunFontIndex;
  Result^.Hash := Hash;
  Result^.Next := LaidBuckets[Bucket];
  LaidBuckets[Bucket] := LaidCount;
  Inc(LaidCount);
  Inc(LaidChars, Len);
end;

{ Appends Count glyphs, drawn with AFont, to the glyph group of this font;
  APositions are relative to (DX, DY). The group retains the font: a fallback
  font is owned by the laid out strings, and the cache of them can be cleared
  while the batch is collected. }
procedure BatchAddGlyphs(AFont: CTFontRef; AGlyphs: CGGlyphPtr; APositions: CGPointPtr;
  ACount: Integer; DX, DY: CGFloat);
var
  G: PGlyphGroup;
  idx, NewLen, j: Integer;
begin
  if ACount <= 0 then
    exit;

  // most often all glyphs of the batch are of one font, so the last found
  // group is checked first
  idx := -1;
  if (GroupLast < GroupCount) and (Groups[GroupLast].Font = AFont) then
    idx := GroupLast
  else
    for j := 0 to GroupCount - 1 do
      if Groups[j].Font = AFont then
      begin
        idx := j;
        Break;
      end;

  if idx < 0 then
  begin
    if GroupCount >= Length(Groups) then
      SetLength(Groups, GroupCount + 4);
    idx := GroupCount;
    Inc(GroupCount);
    Groups[idx].Font := CTFontRef(CFRetain(AFont));
    Groups[idx].Count := 0;
  end;
  GroupLast := idx;

  G := @Groups[idx];
  if G^.Count + ACount > Length(G^.Glyphs) then
  begin
    NewLen := Max(256, Max(G^.Count + ACount, Length(G^.Glyphs) * 2));
    SetLength(G^.Glyphs, NewLen);
    SetLength(G^.Positions, NewLen);
  end;

  Move(AGlyphs^, G^.Glyphs[G^.Count], ACount * SizeOf(CGGlyph));
  for j := 0 to ACount - 1 do
  begin
    G^.Positions[G^.Count + j].x := APositions[j].x + DX;
    G^.Positions[G^.Count + j].y := APositions[j].y + DY;
  end;
  Inc(G^.Count, ACount);
end;

procedure BatchAddLine(X1, X2, Y: CGFloat);
begin
  if LineCount + 2 > Length(Lines) then
    SetLength(Lines, Max(64, Length(Lines) * 2));
  Lines[LineCount].x := X1;
  Lines[LineCount].y := Y;
  Lines[LineCount + 1].x := X2;
  Lines[LineCount + 1].y := Y;
  Inc(LineCount, 2);
end;

procedure BatchAdd(AX, AY: integer; const AText: UnicodeString);
var
  L: PLaidText;
  YPrime: CGFloat;
  j: Integer;
begin
  if AText = '' then
    exit;

  L := GetLaidText(AText);
  if L = nil then
    exit;

  YPrime := BegunHeight - AY - BegunAscent;

  for j := 0 to L^.RunCount - 1 do
    BatchAddGlyphs(L^.Runs[j].Font, @L^.Glyphs[L^.Runs[j].First],
      @L^.Positions[L^.Runs[j].First], L^.Runs[j].Count, AX, YPrime);

  // underline/strikeout are not drawn by CTFontDrawGlyphs,
  // paint them manually like LCL does;
  // in the flipped coordinates Y grows down from the baseline,
  // so the underline is at +UnderlinePos
  if fsUnderline in BegunStyle then
    BatchAddLine(AX, AX + Round(L^.Width), YPrime + BegunUnderlinePos);
  if fsStrikeOut in BegunStyle then
    BatchAddLine(AX, AX + Round(L^.Width), YPrime + BegunStrikeoutPos);
end;

procedure BatchFlush;
var
  j: Integer;
begin
  for j := 0 to GroupCount - 1 do
  begin
    if Groups[j].Count > 0 then
      CTFontDrawGlyphs(Groups[j].Font, @Groups[j].Glyphs[0],
        @Groups[j].Positions[0], Groups[j].Count, BegunCG);
    Groups[j].Count := 0;
    CFRelease(Groups[j].Font);
    Groups[j].Font := nil;
  end;
  GroupCount := 0;
  GroupLast := 0;

  if LineCount > 0 then
    CGContextStrokeLineSegments(BegunCG, @Lines[0], LineCount);
  LineCount := 0;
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

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);
var
  DC: HDC;
  iItem: integer;
begin
  DC:= C.Handle; //it also applies C.Font and C.Brush to DC
  if DC = 0 then
    exit;
  LowerTextout_Begin(C);
  if BegunCG = nil then
    exit;

  // glyph positions are absolute, so the text position is the origin
  CGContextSetTextPosition(BegunCG, 0, 0);

  for iItem:= 0 to AItemCount-1 do
    BatchAdd(AItems[iItem].X, AItems[iItem].Y, AItems[iItem].Text);

  BatchFlush;
  LowerTextout_End;
end;

initialization
  CachedCount := 0;

finalization
  LowerTextout_End();
  ClearLaidText(LaidTemp);
  ClearCachedFonts;

end.
