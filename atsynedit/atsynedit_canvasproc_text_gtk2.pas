{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit ATSynEdit_CanvasProc_Text_Gtk2;

{$mode Delphi}{$H+}

interface

uses
  Graphics;

procedure NativeTextOut(ACanvas: TCanvas; AX, AY: Integer; const AStr: string);

implementation

uses
  SysUtils,
  LCLType,
  LCLIntf,
  Types,
  gdk2,
  Gtk2Def,
  Cairo,
  Pango,
  PangoCairo,
  glib2,
  Math;

var
  CairoColors: array [0..255] of Double;

type
  ECairoException = class(Exception);

  // Cache key for font state and context matrix.
  TFontKey = record
    Name: string;
    Height: Integer;
    Bold: Boolean;
    Italic: Boolean;
    mxx, mxy, myx, myy, mx0, my0: Double;
  end;

  // Cached pango font description (for the layout) and baseline of the
  // primary font, in pixels from the text top edge.
  TCachedFont = record
    Key: TFontKey;
    Desc: PPangoFontDescription;
    Baseline: Integer;
  end;

const
  MaxCachedFonts = 64;

var
  CachedFonts: array[0..MaxCachedFonts - 1] of TCachedFont;
  CachedCount: Integer;

  DefaultFontInited: Boolean;
  DefaultFontName: string;
  DefaultFontHeight: Integer;

function cairo_create_context(DC: HDC): pcairo_t;
var
  Ctx: TGtkDeviceContext;
  Matrix: cairo_matrix_t;
begin
  Ctx := TGtkDeviceContext(DC);
  Result := gdk_cairo_create(Ctx.Drawable);

  if Result = nil then
    raise ECairoException.Create('Cannot create cairo context');

  // Preserve LCL mapping if it is active.
  if (Ctx.WindowExt.X <> 0) and (Ctx.WindowExt.Y <> 0) and
     (Ctx.WindowExt <> Ctx.ViewPortExt) then
  begin
    Matrix.xx := Ctx.ViewPortExt.X / Ctx.WindowExt.X;
    Matrix.yy := Ctx.ViewPortExt.Y / Ctx.WindowExt.Y;
    Matrix.x0 := Ctx.ViewPortOrg.X;
    Matrix.y0 := Ctx.ViewPortOrg.Y;
    Matrix.yx := 0;
    Matrix.xy := 0;
    cairo_set_matrix(Result, @Matrix);
  end;
end;

procedure EnsureDefaultFont;
var
  ADefFont: TFontData;
begin
  if not DefaultFontInited then
  begin
    ADefFont := GetFontData(GetStockObject(DEFAULT_GUI_FONT));
    DefaultFontName := string(ADefFont.Name);
    DefaultFontHeight := Abs(ADefFont.Height);

    if DefaultFontHeight <= 0 then
      DefaultFontHeight := 10;

    DefaultFontInited := True;
  end;
end;

procedure MakeFontKey(AFont: TFont; const Matrix: cairo_matrix_t; out Key: TFontKey);
begin
  Key.Bold := fsBold in AFont.Style;
  Key.Italic := fsItalic in AFont.Style;

  if AFont.IsDefault or (AFont.Name = '') then
  begin
    EnsureDefaultFont;
    Key.Name := DefaultFontName;
  end
  else
    Key.Name := AFont.Name;

  if AFont.Height = 0 then
  begin
    EnsureDefaultFont;
    Key.Height := DefaultFontHeight;
  end
  else
    Key.Height := Abs(AFont.Height);

  if Key.Height <= 0 then
    Key.Height := 10;

  Key.mxx := Matrix.xx;
  Key.mxy := Matrix.xy;
  Key.myx := Matrix.yx;
  Key.myy := Matrix.yy;
  Key.mx0 := Matrix.x0;
  Key.my0 := Matrix.y0;
end;

function SameFontKey(const A, B: TFontKey): Boolean;
begin
  Result :=
    (A.Height = B.Height) and
    (A.Bold = B.Bold) and
    (A.Italic = B.Italic) and
    (CompareText(A.Name, B.Name) = 0) and
    (A.mxx = B.mxx) and
    (A.mxy = B.mxy) and
    (A.myx = B.myx) and
    (A.myy = B.myy) and
    (A.mx0 = B.mx0) and
    (A.my0 = B.my0);
end;

function FindCachedFont(const Key: TFontKey): Integer;
var
  i: Integer;
begin
  for i := 0 to CachedCount - 1 do
    if SameFontKey(CachedFonts[i].Key, Key) then
      Exit(i);

  Result := -1;
end;

procedure AddCachedFont(const Key: TFontKey; Desc: PPangoFontDescription;
  Baseline: Integer);
begin
  if CachedCount >= MaxCachedFonts then
    Exit;

  CachedFonts[CachedCount].Key := Key;
  CachedFonts[CachedCount].Desc := Desc;
  CachedFonts[CachedCount].Baseline := Baseline;

  Inc(CachedCount);
end;

procedure SetSourceColor(ct: pcairo_t; AColor: TColor);
var
  RGBColor: TColor;
begin
  RGBColor := ColorToRGB(AColor);

  cairo_set_source_rgba(
    ct,
    CairoColors[GetRValue(RGBColor)],
    CairoColors[GetGValue(RGBColor)],
    CairoColors[GetBValue(RGBColor)],
    1.0
  );
end;

{
Fixes the CJK rendering bug of issue #410 (see comment 7532466941 and the
follow-up by Alexey-T): on Linux gtk2, CJK chars were rendered as hollow
rectangles (tofu) when the editor's mono font has no CJK glyphs, e.g.
'DejaVu Sans Mono'. Windows and qt5/qt6 were not affected.

Cause: this unit painted text via cairo_select_font_face + cairo_show_text,
which is cairo's "toy" API: it loads exactly one font (by family name) and
has no font fallback, so every char missing from that font is drawn as the
notdef box.

Fix: paint via a Pango layout (PangoCairo), like the LCL gtk2 widgetset
itself does in TGtkDeviceContext.DrawTextWithColors, and like QPainter
does on qt5 (QFont merging), which is why those widgetsets work.
Pango performs per-run font fallback: for runs not covered by the base
font (CJK in a Latin mono font) it automatically takes another font from
fontconfig, so CJK is rendered with any editor font.

The font is described with PangoFontDescription:
- family from TFont.Name;
- absolute size in pixels = Abs(TFont.Height), because the editor font is
  sized in pixels (pango_font_description_set_absolute_size);
- style/weight from TFont.Style.

Baseline handling (NativeTextOut contract: AY is the top edge of the text,
baseline sits at AY + ascent of the primary font):
- Baseline is cached per font key, computed from the font metrics of the
  selected font (pango_context_get_metrics + pango_font_metrics_get_ascent),
  like the previous code did with cairo font extents, and like the qt5 unit
  does with QFontMetrics_ascent. So all lines are painted on the same
  baseline, independently of fallback fonts of the actual runs.
- At paint time, the first line's baseline of the created layout is read
  (pango_layout_get_iter + pango_layout_iter_get_baseline), and the layout
  is placed so that this baseline lands exactly at AY + Baseline:
  top edge of the layout is at AY + Baseline - LayoutBaseline.
  Without this, a line which is fully CJK (fallback font with bigger ascent)
  would be placed lower than ASCII lines of the same font.
}

procedure NativeTextOut(ACanvas: TCanvas; AX, AY: Integer; const AStr: string);
var
  ct: pcairo_t;
  m: cairo_matrix_t;
  Key: TFontKey;
  idx: Integer;
  Layout: PPangoLayout;
  Desc: PPangoFontDescription;
  Metrics: PPangoFontMetrics;
  Iter: PPangoLayoutIter;
  Baseline, LayoutBaseline: Integer;
begin
  if AStr = '' then
    exit;

  ct := cairo_create_context(ACanvas.Handle);
  try
    cairo_get_matrix(ct, @m);
    MakeFontKey(ACanvas.Font, m, Key);

    idx := FindCachedFont(Key);
    if idx >= 0 then
    begin
      // Fast path: reuse the cached font description and baseline.
      Desc := CachedFonts[idx].Desc;
      Baseline := CachedFonts[idx].Baseline;
    end
    else
    begin
      // Slow path: create the pango font description and cache it.
      Desc := pango_font_description_new();
      pango_font_description_set_family(Desc, PChar(Key.Name));
      // set_absolute_size takes device units * PANGO_SCALE (like all pango sizes)
      pango_font_description_set_absolute_size(Desc, Key.Height * PANGO_SCALE);

      if Key.Italic then
        pango_font_description_set_style(Desc, PANGO_STYLE_ITALIC)
      else
        pango_font_description_set_style(Desc, PANGO_STYLE_NORMAL);

      if Key.Bold then
        pango_font_description_set_weight(Desc, PANGO_WEIGHT_BOLD)
      else
        pango_font_description_set_weight(Desc, PANGO_WEIGHT_NORMAL);

      Baseline := 0;
    end;

    // Layout is created per call; the font description (cached or new)
    // provides its context for the metrics of a new cache entry.
    Layout := pango_cairo_create_layout(ct);
    if Layout = nil then
    begin
      if idx < 0 then
        pango_font_description_free(Desc);
      raise ECairoException.Create('Cannot create pango layout');
    end;

    try
      if idx < 0 then
      begin
        // Ascent of the selected font, in pixels: the cached baseline.
        Metrics := pango_context_get_metrics(
          pango_layout_get_context(Layout), Desc, nil);
        if Metrics <> nil then
        try
          Baseline := PANGO_PIXELS(pango_font_metrics_get_ascent(Metrics));
        finally
          pango_font_metrics_unref(Metrics);
        end;
        if Baseline <= 0 then
          Baseline := Key.Height * 3 div 4;

        AddCachedFont(Key, Desc, Baseline);
      end;

      pango_layout_set_font_description(Layout, Desc);
      pango_layout_set_text(Layout, PChar(AStr), Length(AStr));

      // Baseline of the layout's first line, in pixels from its top edge.
      Iter := pango_layout_get_iter(Layout);
      if Iter <> nil then
      try
        LayoutBaseline := PANGO_PIXELS(pango_layout_iter_get_baseline(Iter));
      finally
        pango_layout_iter_free(Iter);
      end
      else
        LayoutBaseline := Baseline;

      // Color must be set every time because a new Cairo context is used.
      SetSourceColor(ct, ACanvas.Font.Color);

      // Place the first line's baseline at AY + Baseline.
      cairo_move_to(ct, AX, AY + Baseline - LayoutBaseline);
      pango_cairo_update_layout(ct, Layout);
      pango_cairo_show_layout(ct, Layout);
    finally
      g_object_unref(Layout);
    end;
  finally
    cairo_destroy(ct);
  end;
end;

var
  I: Integer;

initialization
  for I := 0 to 255 do
    CairoColors[I] := I / 255;

finalization
  for I := 0 to CachedCount - 1 do
    pango_font_description_free(CachedFonts[I].Desc);

end.
