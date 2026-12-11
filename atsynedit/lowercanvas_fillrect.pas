{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}

unit LowerCanvas_FillRect;

{$mode objfpc}{$H+}

interface

uses
  Graphics, Types;

procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
//fills first ACount rects of ARects with one color; faster than CanvasFillRect for each rect
procedure CanvasFillRects(C: TCanvas; const ARects: array of TRect; ACount: integer; AColor: TColor);

implementation

uses
  Math,
  {$ifdef LCLWin32}
  Windows,
  {$endif}
  {$ifdef LCLGtk2}
  Gdk2,
  Gtk2Def,
  {$endif}
  {$ifdef LCLGtk3}
  Gtk3Objects,
  Cairo,
  {$endif}
  {$ifdef LCLQt5}
  Qt5,
  QtObjects,
  {$endif}
  {$ifdef LCLQt6}
  Qt6,
  QtObjects,
  {$endif}
  {$ifdef LCLCocoa}
  MacOSAll,
  CocoaGDIObjects,
  {$endif}
  LCLType;

const
  INV255 = Double(1.0/255.0);

{$ifdef LCLGtk2}
{$define HAS_F}
procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
var
  DC: TGtkDeviceContext;
  drawable: PGdkDrawable;
  temp_gc: PGdkGC;
  col: TGdkColor;
  W, H: Integer;
begin
  if (C.Handle = 0) then Exit;

  W := R.Width;
  H := R.Height;
  if (W <= 0) or (H <= 0) then Exit;

  DC := TGtkDeviceContext(C.Handle);
  drawable := DC.Drawable;
  if drawable = nil then Exit;
  temp_gc := DC.GC;
  if temp_gc = nil then Exit;

  // GDK2 uses 16-bit color components
  // multiply by $101 (257) - to scale 0..255 -> 0..65535
  col.red   := (AColor and $FF) * $101;
  col.green := ((AColor shr 8) and $FF) * $101;
  col.blue  := ((AColor shr 16) and $FF) * $101;

  gdk_gc_set_rgb_fg_color(temp_gc, @col);

  gdk_draw_rectangle(drawable, temp_gc, 1, R.Left, R.Top, W, H);
end;
{$endif}

{$ifdef LCLGtk3}
{$define HAS_F}
procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
var
  Cr: Pcairo_t;
begin
  if (C.Handle = 0) then Exit;

  cr := pcairo_t(TGtk3DeviceContext(C.Handle).pcr);
  if cr = nil then Exit;

  cairo_set_source_rgb(Cr,
    (AColor and $FF) * INV255,
    ((AColor shr 8) and $FF) * INV255,
    ((AColor shr 16) and $FF) * INV255);

  cairo_rectangle(Cr, R.Left, R.Top, R.Width, R.Height);
  cairo_fill(Cr);
end;
{$endif}

{$ifdef LCLWin32}
{$define HAS_F}
procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
var
  DC: HDC;
  OldBrush: HGDIOBJ;
  OldBrushColor: COLORREF;
  W, H: Integer;
begin
  if (C.Handle = 0) then Exit;

  W := R.Width;
  H := R.Height;
  if (W <= 0) or (H <= 0) then Exit;

  DC := HDC(C.Handle);

  // using stock brush DC_BRUSH is faster than do everytime CreateSolidBrush/DeleteObject.
  OldBrush := SelectObject(DC, GetStockObject(DC_BRUSH));
  if OldBrush = 0 then Exit;

  try
    OldBrushColor := SetDCBrushColor(DC, AColor);

    PatBlt(DC, R.Left, R.Top, W, H, PATCOPY);

    SetDCBrushColor(DC, OldBrushColor);
  finally
    SelectObject(DC, OldBrush);
  end;
end;
{$endif}

{$ifdef LCLQt5}
{$define HAS_F}
procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
const
  QColor_Spec_Rgb = 1; // QColor::Rgb
var
  DC: TQtDeviceContext;
  P: QPainterH;
  Col: TQColor;
begin
  if (C.Handle = 0) then Exit;

  DC := TQtDeviceContext(C.Handle);
  P := DC.Widget;
  if P = nil then Exit;

  // channels are 16-bit: 0..65535, so 0..255 -> * 257.
  Col.ColorSpec := QColor_Spec_Rgb;
  Col.Alpha     := $FFFF;
  Col.r         := Word((AColor and $FF) * $101);
  Col.g         := Word(((AColor shr 8) and $FF) * $101);
  Col.b         := Word(((AColor shr 16) and $FF) * $101);
  Col.Pad       := 0;

  QPainter_fillRect(P, R.Left, R.Top, R.Width, R.Height, @Col);
end;
{$endif}

{$ifdef LCLQt6}
{$define HAS_F}
procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
const
  QColor_Spec_Rgb = 1; // QColor::Rgb
var
  DC: TQtDeviceContext;
  P: QPainterH;
  Col: TQColor;
begin
  if (C.Handle = 0) then Exit;

  DC := TQtDeviceContext(C.Handle);
  P := DC.Widget;
  if P = nil then Exit;

  // channels are 16-bit: 0..65535, so 0..255 -> * 257.
  Col.ColorSpec := QColor_Spec_Rgb;
  Col.Alpha     := $FFFF;
  Col.r         := Word((AColor and $FF) * $101);
  Col.g         := Word(((AColor shr 8) and $FF) * $101);
  Col.b         := Word(((AColor shr 16) and $FF) * $101);
  Col.Pad       := 0;

  QPainter_fillRect(P, R.Left, R.Top, R.Width, R.Height, @Col);
end;
{$endif}

{$ifdef LCLCocoa}
{$define HAS_F}
type
  TCocoaContextAccess = class(TCocoaContext);

procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
var
  ctx: TCocoaContext;
  cg: CGContextRef;
begin
  if (R.Width <= 0) or (R.Height <= 0) then Exit;

  // C.Handle is TCocoaContext (not NSGraphicsContext)
  ctx := TCocoaGDIUtil.checkDC(C.Handle);
  if ctx = nil then Exit;
  cg := ctx.CGContext;
  if cg = nil then Exit;

  CGContextSetRGBFillColor(cg,
    (AColor and $FF) * INV255,
    ((AColor shr 8) and $FF) * INV255,
    ((AColor shr 16) and $FF) * INV255,
    1.0);
  CGContextFillRect(cg, CGRectMake(R.Left, R.Top, R.Width, R.Height));

  // LCL doesn't know that we changed the fill color of CGContext,
  // so restore it from the current brush, otherwise the next
  // C.Polygon/C.Ellipse (with the same C.Brush) fills with our color.
  // This is cheaper than CGContextSaveGState/CGContextRestoreGState.
  if Assigned(ctx.Brush) then
    ctx.Brush.Apply(ctx);

  // for TBitmap canvas: mark bitmap as changed, like LCL does
  TCocoaContextAccess(ctx).AttachedBitmap_SetModified;
end;

{$define HAS_FS}
procedure CanvasFillRects(C: TCanvas; const ARects: array of TRect; ACount: integer; AColor: TColor);
var
  ctx: TCocoaContext;
  cg: CGContextRef;
  CGRects: array of CGRect = nil;
  N, i: integer;
begin
  ACount:= Min(ACount, Length(ARects));
  if ACount<=0 then Exit;

  ctx := TCocoaGDIUtil.checkDC(C.Handle);
  if ctx = nil then Exit;
  cg := ctx.CGContext;
  if cg = nil then Exit;

  SetLength(CGRects, ACount);
  N:= 0;
  for i:= 0 to ACount-1 do
    with ARects[i] do
      if (Right>Left) and (Bottom>Top) then
      begin
        CGRects[N]:= CGRectMake(Left, Top, Right-Left, Bottom-Top);
        Inc(N);
      end;
  if N=0 then Exit;

  // the same as in CanvasFillRect, but the color is set once, and all rects are filled by one call
  CGContextSetRGBFillColor(cg,
    (AColor and $FF) * INV255,
    ((AColor shr 8) and $FF) * INV255,
    ((AColor shr 16) and $FF) * INV255,
    1.0);
  CGContextFillRects(cg, @CGRects[0], N);

  if Assigned(ctx.Brush) then
    ctx.Brush.Apply(ctx);

  TCocoaContextAccess(ctx).AttachedBitmap_SetModified;
end;
{$endif}

{$ifndef HAS_F}
procedure CanvasFillRect(C: TCanvas; const R: TRect; AColor: TColor);
begin
  C.Brush.Style:= bsSolid;
  C.Brush.Color:= AColor;
  C.FillRect(R);
end;
{$endif}

{$ifndef HAS_FS}
procedure CanvasFillRects(C: TCanvas; const ARects: array of TRect; ACount: integer; AColor: TColor);
var
  i: integer;
begin
  for i:= 0 to Min(ACount, Length(ARects))-1 do
    CanvasFillRect(C, ARects[i], AColor);
end;
{$endif}

end.
