{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Gtk2;

{$mode Delphi}{$H+}

interface

uses
  Graphics,
  LowerCanvasText;

procedure LowerTextout_OutBatch(C: TCanvas; constref AItems: TLowerTextoutItems; AItemCount: integer);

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

  // Cache key for the font state, like the gtk3 unit. The context matrix
  // is not part of the key: the cached items (pango description, baseline)
  // do not depend on it, and the editor never rotates text.
  TFontKey = record
    Name: string;
    Height: Integer;
    Bold: Boolean;
    Italic: Boolean;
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

  // State kept between LowerTextout_Begin and LowerTextout_End.
  BegunCt: pcairo_t = nil;
  BegunLayout: PPangoLayout = nil;
  BegunFontDesc: PPangoFontDescription = nil;
  BegunBaseline: Integer = 0;
  // True when the cairo "toy" font face is selected in BegunCt with the
  // begun font (family/size/bold/italic): ascii-only Out calls can then
  // draw with cairo_show_text without touching pango at all.
  BegunToyFont: Boolean = False;
  // Parameters of the toy font face, to re-select it after a pango draw
  // (pango_cairo_show_layout installs its own font into the context).
  BegunToyName: string;
  BegunToySlant: cairo_font_slant_t = CAIRO_FONT_SLANT_NORMAL;
  BegunToyWeight: cairo_font_weight_t = CAIRO_FONT_WEIGHT_NORMAL;
  BegunToySize: Double = 0;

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

function MakeFontKey(AFont: TFont): TFontKey;
begin
  Result.Bold := fsBold in AFont.Style;
  Result.Italic := fsItalic in AFont.Style;

  if AFont.IsDefault or (AFont.Name = '') then
  begin
    EnsureDefaultFont;
    Result.Name := DefaultFontName;
  end
  else
    Result.Name := AFont.Name;

  if AFont.Height = 0 then
  begin
    EnsureDefaultFont;
    Result.Height := DefaultFontHeight;
  end
  else
    Result.Height := Abs(AFont.Height);

  if Result.Height <= 0 then
    Result.Height := 10;
end;

function SameFontKey(const A, B: TFontKey): Boolean;
begin
  Result :=
    (A.Height = B.Height) and
    (A.Bold = B.Bold) and
    (A.Italic = B.Italic) and
    (CompareText(A.Name, B.Name) = 0);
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
begin
  cairo_set_source_rgba(
    ct,
    CairoColors[GetRValue(AColor)],
    CairoColors[GetGValue(AColor)],
    CairoColors[GetBValue(AColor)],
    1.0
  );
end;

{ Selects the cairo "toy" font face (cairo_select_font_face +
  cairo_set_font_size) for the begun font, so that ascii-only strings can
  be drawn with cairo_show_text. The toy API resolves the font through
  fontconfig like pango does, and cairo caches the resolved scaled font
  internally, so the selection is paid once per font, not per Out call. }
procedure SelectToyFont(ct: pcairo_t; const Key: TFontKey);
begin
  if Key.Italic then
    BegunToySlant := CAIRO_FONT_SLANT_ITALIC
  else
    BegunToySlant := CAIRO_FONT_SLANT_NORMAL;

  if Key.Bold then
    BegunToyWeight := CAIRO_FONT_WEIGHT_BOLD
  else
    BegunToyWeight := CAIRO_FONT_WEIGHT_NORMAL;

  BegunToyName := Key.Name;
  BegunToySize := Key.Height;

  cairo_select_font_face(ct, PChar(BegunToyName), BegunToySlant, BegunToyWeight);
  cairo_set_font_size(ct, BegunToySize);
end;

{
Text output via a Pango layout (PangoCairo) — the fix of the CJK tofu bug
(Alexey-T/ATSynEdit#410, comment 7532466941): cairo's "toy" text API has no
font fallback, CJK chars missing from the editor font were drawn as notdef
boxes. Pango performs per-run font fallback through fontconfig, like the
LCL gtk2 widgetset itself and QPainter (qt5) do.

The API is split into three procedures so that per-string output is as
cheap as possible:

- LowerTextout_Begin(C): takes a snapshot of the canvas font (family,
  height, style, color), creates the cairo context and the pango layout,
  applies the font description and the text color to both. Called once per
  paint batch.
- LowerTextout_Out(X, Y, S): only sets the layout text, reads the first
  line's baseline and paints. Does not touch any canvas property, font,
  or color — they are already in the layout/context. The background behind
  the glyphs is not erased: pango_cairo_show_layout draws glyphs only,
  so whatever was painted before (e.g. the line background fill) stays.
  Y is the top edge of the text, the baseline lands at Y + ascent of the
  primary font (cached per font key), the same contract NativeTextOut had.
- LowerTextout_End(): frees the layout and the cairo context.

Font descriptions are cached per (name, height, bold, italic) like
in the previous NativeTextOut, so Begin is cheap after the first call too.
}

procedure LowerTextout_End();
begin
  if BegunLayout <> nil then
  begin
    g_object_unref(BegunLayout);
    BegunLayout := nil;
  end;

  BegunFontDesc := nil;
  BegunBaseline := 0;
  BegunToyFont := False;
  BegunToyName := '';

  if BegunCt <> nil then
  begin
    cairo_destroy(BegunCt);
    BegunCt := nil;
  end;
end;

procedure LowerTextout_Begin(C: TCanvas);
var
  Key: TFontKey;
  idx: Integer;
  Desc: PPangoFontDescription;
  Metrics: PPangoFontMetrics;
  Baseline: Integer;
begin
  BegunCt := cairo_create_context(C.Handle);
  BegunToyFont := False;
  try
    Key := MakeFontKey(C.Font);

    idx := FindCachedFont(Key);
    if idx >= 0 then
    begin
      // Fast path: reuse the cached font description and baseline.
      BegunFontDesc := CachedFonts[idx].Desc;
      BegunBaseline := CachedFonts[idx].Baseline;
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

      // Layout provides the pango context for the metrics of the new entry.
      BegunLayout := pango_cairo_create_layout(BegunCt);
      if BegunLayout = nil then
      begin
        pango_font_description_free(Desc);
        raise ECairoException.Create('Cannot create pango layout');
      end;

      pango_layout_set_font_description(BegunLayout, Desc);

      // Ascent of the selected font, in pixels: the cached baseline.
      Metrics := pango_context_get_metrics(
        pango_layout_get_context(BegunLayout), Desc, nil);
      Baseline := 0;
      if Metrics <> nil then
      try
        Baseline := PANGO_PIXELS(pango_font_metrics_get_ascent(Metrics));
      finally
        pango_font_metrics_unref(Metrics);
      end;
      if Baseline <= 0 then
        Baseline := Key.Height * 3 div 4;

      AddCachedFont(Key, Desc, Baseline);

      BegunFontDesc := Desc;
      BegunBaseline := Baseline;
    end;

    if BegunLayout = nil then
    begin
      // Fast path: create the layout and apply the cached description.
      BegunLayout := pango_cairo_create_layout(BegunCt);
      if BegunLayout = nil then
        raise ECairoException.Create('Cannot create pango layout');

      pango_layout_set_font_description(BegunLayout, BegunFontDesc);
    end;

    // Select the toy font face for the whole batch: ascii-only Out calls
    // draw via cairo_show_text, all other calls switch back to the pango
    // layout (pango_cairo_show_layout installs its own font into the
    // context, so the toy face must be re-selected before the next
    // ascii-only call).
    SelectToyFont(BegunCt, Key);
    BegunToyFont := True;

    // Color must be set every time because a new Cairo context is used.
    SetSourceColor(BegunCt, C.Font.Color);
  except
    LowerTextout_End();
    raise;
  end;
end;

procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
var
  Buf: string;
  Iter: PPangoLayoutIter;
  LayoutBaseline: Integer;
  bAscii: boolean;
  i: integer;
begin
  if (BegunCt = nil) or (AText = '') then
    exit;

  bAscii:= true;
  for i:= 1 to Length(AText) do
    if Ord(AText[i])>=$80 then
    begin
      bAscii:= false;
      Break;
    end;

  if bAscii and BegunToyFont then
  begin
    // Ascii-only string: draw it with the cairo "toy" text API, without
    // touching pango at all. The toy font face and the color are already
    // selected in the context (Begin), cairo caches the resolved scaled
    // font, so this is just two calls. The toy font has no fallback,
    // but an ascii string is covered by any editor font (the code editor
    // font is always ascii-complete).
    // cairo_show_text places the BASELINE of the first glyph at the
    // current point, so the baseline is set directly, without the
    // ascent correction which the pango path needs (there cairo_move_to
    // gives the top-left corner of the layout instead).
    Buf:= '';
    SetLength(Buf, Length(AText));
    for i:= 1 to Length(AText) do
      Buf[i]:= chr(ord(AText[i]));

    cairo_move_to(BegunCt, AX, AY + BegunBaseline);
    cairo_show_text(BegunCt, PChar(Buf));
    exit;
  end;

  if BegunLayout = nil then
    exit;

  if bAscii then
  begin
    Buf:= '';
    SetLength(Buf, Length(AText));
    for i:= 1 to Length(AText) do
      Buf[i]:= chr(ord(AText[i]));
  end
  else
    Buf:= UTF8Encode(AText);

  pango_layout_set_text(BegunLayout, PChar(Buf), Length(Buf));

  // Baseline of the layout's first line, in pixels from its top edge.
  Iter := pango_layout_get_iter(BegunLayout);
  if Iter <> nil then
  try
    LayoutBaseline := PANGO_PIXELS(pango_layout_iter_get_baseline(Iter));
  finally
    pango_layout_iter_free(Iter);
  end
  else
    LayoutBaseline := BegunBaseline;

  // Place the first line's baseline at AY + BegunBaseline.
  // The color set in Begin is kept for the whole batch: the cairo context
  // here is owned by this unit (created in Begin), so no one else can
  // overwrite the source between Out calls.
  cairo_move_to(BegunCt, AX, AY + BegunBaseline - LayoutBaseline);
  pango_cairo_update_layout(BegunCt, BegunLayout);

  // pango_cairo_show_layout installs the pango font into the cairo
  // context, dropping the toy font face: re-select it for the next
  // ascii-only call.
  pango_cairo_show_layout(BegunCt, BegunLayout);
  if BegunToyFont then
  begin
    cairo_select_font_face(BegunCt, PChar(BegunToyName),
      BegunToySlant, BegunToyWeight);
    cairo_set_font_size(BegunCt, BegunToySize);
  end;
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

var
  I: Integer;

initialization
  for I := 0 to 255 do
    CairoColors[I] := I / 255;

finalization
  LowerTextout_End();
  for I := 0 to CachedCount - 1 do
    pango_font_description_free(CachedFonts[I].Desc);

end.
