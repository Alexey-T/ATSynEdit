{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText_Qt6;

{$mode objfpc}{$H+}

interface

uses
  Graphics;

procedure LowerTextout_Begin(C: TCanvas);
procedure LowerTextout_Out(AX, AY: integer; const AText: UnicodeString);
procedure LowerTextout_End();

implementation

uses
  Classes, SysUtils, Types,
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

{ Создаёт QFont, возвращает живые объекты для кэша.
  ВАЖНО: Font и Metrics НЕ уничтожаются здесь — они передаются в кэш. }
{ Путь 1 против дробных advance глифов. Дробный advance заставляет Qt
  ставить следующие глифы в дробные позиции — строка из N символов
  «расползается» на несколько пикселей относительно N*advance.
  Средство 1 (основное): QFontPreferFullHinting — FreeType с полным
  хинтингом квантует advance моноширинных шрифтов в целые пиксели.
  Средство 2 (страховка): если даже с полным хинтингом advance дробный,
  подбираем ближайший pixelSize (±2) с целым advance; не нашли —
  оставляем исходный размер (метрики редактора не меняются без гарантии).
  В qt6-биндингах нет qreal-метода advance для одиночного символа,
  поэтому ширина снимается через QFontMetricsF_size() в QSizeF. }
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
      BestPx := Px; // первый целый размер — минимальное отклонение от исходного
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

  // целого размера в окне ±2 не нашлось — вернуть исходный pixelSize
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

  // Путь 1 против дробных advance глифов: кернинг выключаем (ширина строки
  // становится ровно суммой посимвольных advance) и подбираем ближайший
  // pixelSize с целым advance. При целых advance перо не уходит с целых
  // координат и int width() перестаёт расходиться с суммой ширин символов.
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
Вывод текста через QPainter, разбитый на три процедуры, чтобы вывод каждой
строки был максимально дёшев (тот же контракт, что в LowerCanvasText_Qt5):

- LowerTextout_Begin(C): снимает свойства шрифта канвы (семейство, размер,
  стиль, цвет), находит/создаёт кэшированный QFont, применяет его и цвет
  пера к QPainter'у канвы. Вызывается один раз на серию выводов.
- LowerTextout_Out(X, Y, S): только QPainter_drawText. Перо переустанавливается
  из снапшота Begin (один setPen — LCL-овский FillRect фона выделения между
  Out-ами перезаписывает перо painter'а), шрифт остаётся установленным.
  QPainter_drawText рисует только глифы, фон за текстом не трогается.
  Y — верхняя граница текста, baseline попадает на Y + ascent основного
  шрифта (кэширован), тот же контракт, что был у NativeTextOut.
- LowerTextout_End(): сбрасывает состояние. QPainter канвы не уничтожается
  (он принадлежит LCL), кэшированные шрифты живут до финализации юнита.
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
    { Быстрый путь: шрифт уже в кэше }
    BegunFont := CachedFonts[idx].Font;
    BegunAscent := CachedFonts[idx].Ascent;
  end
  else
  begin
    { Медленный путь: создаём шрифт и сохраняем в кэш ЖИВЫМ }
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
  { QPainter и шрифты принадлежат канве/кэшу — освобождать нечего,
    просто сбрасываем состояние, чтобы следующий Begin был чистым. }
  BegunPainter := nil;
  BegunFont := nil;
  BegunAscent := 0;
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
