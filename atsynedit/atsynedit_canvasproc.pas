{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATSynEdit_CanvasProc;

{$mode objfpc}{$H+}
{$MinEnumSize 1}
{$ScopedEnums on}

{$I atsynedit_defines.inc}
{$if defined(LCLGtk2) or defined(LCLGtk3)}
  {$define USE_CAIRO}
{$endif}

interface

uses
  {$ifdef windows}
  Windows,
  {$endif}
  Classes, SysUtils, Graphics, Types,
  Forms,
  BGRABitmap,
  BGRABitmapTypes,
  ATCanvasPrimitives,
  ATStringProc,
  ATStrings,
  ATSynEdit_CanvasProc_FillRect,
  ATSynEdit_Globals,
  ATSynEdit_LineParts,
  ATSynEdit_CharSizer;

type
  TATSynEditCallbackIsCharSelected = function(AX, AY: integer): boolean of object;

  TATWiderFlags = record
    ForNormal: boolean;
    ForBold: boolean;
    ForItalic: boolean;
    ForBoldItalic: boolean;
  end;

type
  TATSynEditDrawLineEvent = procedure(Sender: TObject; C: TCanvas;
    ALineIndex: integer;
    AX, AY: integer; const AStr: atString; const ACharSize: TATEditorCharSize;
    constref AExtent: TATIntFixedArray) of object;

type
  TATLineEndsSymbols = (
    None,
    LF,
    CRLF,
    CR,
    EOF
    );

const
  cLineEndsToSymbols: array[TATLineEnds] of TATLineEndsSymbols = (
    TATLineEndsSymbols.None,
    TATLineEndsSymbols.CRLF,
    TATLineEndsSymbols.LF,
    TATLineEndsSymbols.CR
    );

type
  TATCanvasTextOutProps = record
    Editor: TObject;
    HasAsciiNoTabs: boolean; //line has only ASCII chars w/o tab-char
    SuperFast: boolean; //line is very long so render it in simpler way (don't calculate Dx offsets array)
    TabHelper: TATStringTabHelper;
    LineIndex: integer; //index of line in Strings
    CharIndexInLine: integer; //for part of long wrapped line, this is the char index of part's begin
    CharSize: TATEditorCharSize;
    CharsSkipped: integer; //count of chars removed from the line start, before passing line to renderer
    TrimmedTrailingNonSpaces: boolean; //lines's trailing non-space chars were removed before passing line to renderer (for speedup for too long line)
    DrawEvent: TATSynEditDrawLineEvent;
    ControlWidth: integer; //width of editor control, plus small delta to render 2 edge chars
    SpacingTopEdge: integer; //Y offset, additional to Y coord of line (to emulate indent of 1st line from top edge)
    SpacingTop: integer; //Y offset, from text inside each line
    ShowUnprinted: boolean; //unprinted chars: global enabling flag
    ShowUnprintedSpacesTrailing: boolean;
    ShowUnprintedSpacesBothEnds: boolean;
    ShowUnprintedSpacesOnlyInSelection: boolean;
    ShowUnprintedSpacesAlsoInSelection: boolean;
    ShowUnprintedForceTabs: boolean;
    ShowFontLigatures: boolean;
    ColorNormalFont: TColor;
    ColorUnprintedFont: TColor;
    ColorUnprintedHexFont: TColor;
    FontProportional: boolean;
    FontNormal_Name: string;
    FontNormal_Size: integer;
    FontItalic_Name: string;
    FontItalic_Size: integer;
    FontBold_Name: string;
    FontBold_Size: integer;
    FontBoldItalic_Name: string;
    FontBoldItalic_Size: integer;
    FontQuality: TFontQuality;
    DetectIsPosSelected: TATSynEditCallbackIsCharSelected;
  end;

procedure CanvasLineHorz(C: TCanvas; X1, Y, X2: integer; AWithEnd: boolean=false); inline;
procedure CanvasLineVert(C: TCanvas; X, Y1, Y2: integer; AWithEnd: boolean=false); inline;
procedure CanvasLineVert2(C: TCanvas; AX, AY1, AY2: integer; AWithEnd: boolean; ALineWidth: integer);

procedure CanvasLineEx(C: TCanvas;
  Color: TColor; Style: TATLineStyle;
  X1, Y1, X2, Y2: integer; AtDown: boolean);

type
  TATEditorTextOutFlag = (
    Ascii, //text has only ASCII chars; allows faster string conversion on non-Windows
    Ligatures, //allow font ligatures (used on Windows only)
    Proportional //font is proportional; used only with Dx offsets: each char is painted separately at its X
    );
  TATEditorTextOutFlags = set of TATEditorTextOutFlag;

{
EditorTextOut is the single point through which all text rendering on the editor canvas goes:
normal text, hex codes of unprinted chars, gutter line numbers, gutter decor texts,
ruler numbers, corner texts, folded-marks, text hint, etc.
(But not minimap/micromap, and not the debug timing indicator.)

- AFontSize, AFontColor: applied to C.Font, if they differ from the current values.
  Font name and font styles (bold/italic) are taken from C.Font, the caller must set them before.
- ABackColor (if not clNone) is applied to C.Brush.Color.
- ADx (if not nil) is the array of char widths in pixels, with one item
  per UTF-16 char of AText, at least Length(AText) items.
  The array is not passed to OS API. The text is split to fragments (see TATTextOutSplitter),
  each fragment gets its X from the sum of previous widths, and it is painted as a simple
  text at X:Y, w/o inter-char offsets. So the storage has no offsets too.

It works in 2 modes.

1) Collecting mode: canvas C is the one passed to EditorTextOutStorage.BeginCollect.
   Text is not painted, it is added to EditorTextOutStorage, and painted later by
   EditorTextOutStorage.Flush, always transparently. Only the background is painted immediately:
   if ARect is not nil, it is filled with the brush color. If ARect=nil, background is not painted,
   the caller must paint it before.

2) Immediate mode: any other canvas, or nobody called BeginCollect
   (e.g. painting of carets, painting to the bitmap of minimap tooltip).
    - ABackColor=clNone, ARect=nil, ADx=nil: simple transparent output, C.Brush is not touched,
      the caller must paint the background (and set C.Brush.Style) before.
    - ADx<>nil: ARect (if not nil) is filled with the brush color, then the fragments
      of the text are painted transparently.
    - otherwise: opaque output (ExtTextOut with ETO_OPAQUE),
      ARect (if not nil) is filled with the brush color, before painting the text.
}
procedure EditorTextOut(C: TCanvas;
  const AText: UnicodeString;
  AX, AY: integer;
  AFontSize: integer;
  AFontColor: TColor;
  ABackColor: TColor = clNone;
  ARect: Types.PRect = nil;
  ADx: System.PLongint = nil;
  AFlags: TATEditorTextOutFlags = []);

type
  { TATTextOutItem }

  //one collected text fragment, it must be painted at X:Y as is, w/o inter-char offsets.
  //EditorTextOut gives one item per call, or several items if it was called with Dx offsets.
  TATTextOutItem = record
    X, Y: integer;
    Text: UnicodeString;
    Flags: TATEditorTextOutFlags;
  end;
  PATTextOutItem = ^TATTextOutItem;

  { TATTextOutBatch }

  //all collected text-outs for a single key (FontName, FontSize, FontColor, FontStyles)
  TATTextOutBatch = class
  private
    FNextInBucket: integer; //index of the next batch in the same hash bucket, or -1
  public
    //key
    FontName: string;
    FontSize: integer;
    FontColor: TColor;
    FontStyles: TFontStyles;
    //content; arrays are bigger than counts, they are not shrinked, to avoid mem allocs
    Items: array of TATTextOutItem;
    ItemCount: integer;
    procedure Add(const AText: UnicodeString; AX, AY: integer;
      AFlags: TATEditorTextOutFlags);
    procedure Clear;
  end;

  { TATTextOutDrawEvent }

  //one postponed call of TATSynEditDrawLineEvent
  TATTextOutDrawEvent = record
    Event: TATSynEditDrawLineEvent;
    Sender: TObject;
    LineIndex: integer;
    X, Y: integer;
    Text: atString;
    CharSize: TATEditorCharSize;
    ExtentIndex: integer; //index in TATTextOutStorage.FEventExtents of the first item
    ExtentLen: integer;
  end;

  { TATTextOutStorage }

  //hashed list of batches; key is (FontName, FontSize, FontColor, FontStyles)
  TATTextOutStorage = class
  private const
    cBucketCount = 64; //must be power of 2
    cMaxKeptBatches = 256; //if more keys were used, free all batches on clearing
    cInitialBatchItems = 64;
  private
    FCanvas: TCanvas;
    FBatches: array of TATTextOutBatch;
    FBatchCount: integer;
    FBuckets: array[0..cBucketCount-1] of integer;
    FLastBatch: TATTextOutBatch;
    FEvents: array of TATTextOutDrawEvent;
    FEventCount: integer;
    FEventExtents: array of Int64; //extents of all postponed events, one after another
    FEventExtentCount: integer;
    FEventExtentTemp: TATIntFixedArray; //it is a field, to alloc 32Kb not in stack
    function GetBatch(AIndex: integer): TATTextOutBatch;
    function FindOrAddBatch(const AFontName: string; AFontSize: integer;
      AFontColor: TColor; AFontStyles: TFontStyles): TATTextOutBatch;
    procedure FreeBatches;
    procedure RenderBatch(C: TCanvas; ABatch: TATTextOutBatch);
    procedure RenderBatches(C: TCanvas);
    procedure CallDrawEvents(C: TCanvas);
  public
    constructor Create;
    destructor Destroy; override;
    //Starts collecting of text-outs for canvas C. Gives False if collecting is already started
    //(nested painting), then caller must not call Flush/EndCollect.
    function BeginCollect(C: TCanvas): boolean;
    //Stops collecting; forgets the text-outs which were not flushed.
    procedure EndCollect;
    //Canvas for which text-outs are collected now, or nil.
    property Canvas: TCanvas read FCanvas;
    //Gives the batch (it is created if needed) for the key, which is taken
    //from params + C.Font.Name + C.Font.Style.
    function FindBatch(C: TCanvas; AFontSize: integer; AFontColor: TColor): TATTextOutBatch;
    //Adds text-out to the batch; key is taken like in FindBatch.
    procedure Add(C: TCanvas; const AText: UnicodeString; AX, AY: integer;
      AFontSize: integer; AFontColor: TColor;
      AFlags: TATEditorTextOutFlags);
    //Postpones the call of line drawing event (TATSynEdit.OnDrawLine) until Flush.
    //The event handler can paint over the text of its line, so it must be called
    //after the text is painted. AExtent is copied.
    procedure AddDrawEvent(AEvent: TATSynEditDrawLineEvent; ASender: TObject;
      ALineIndex: integer; AX, AY: integer; const AText: atString;
      const ACharSize: TATEditorCharSize; constref AExtent: TATIntFixedArray);
    //Paints all collected text-outs, batch by batch (so font props are changed once per batch),
    //then calls the postponed line drawing events, then clears the storage.
    //Collecting goes on after that.
    procedure Flush;
    //Forgets all collected text-outs, w/o painting.
    procedure Clear;
    //Batches, including the empty ones (ItemCount=0), which are kept for reusing.
    property BatchCount: integer read FBatchCount;
    property Batches[AIndex: integer]: TATTextOutBatch read GetBatch;
  end;

var
  //Single storage for all editors. It's ok, because painting is performed only in the main thread,
  //and text-outs are flushed in the same DoPaintMain call which collects them.
  EditorTextOutStorage: TATTextOutStorage;

//immediate text output, which bypasses EditorTextOut;
//for the editor it's used only in DoPaintTiming, which paints after the main painting is done
procedure CanvasTextOutSimplest(C: TCanvas; X, Y: integer; const S: string);
procedure CanvasTextOutSimplest(C: TCanvas; X, Y: integer; const S: UnicodeString);
procedure CanvasTextOutSimplest_PChar(C: TCanvas; X, Y: integer; Buf: PChar; Len: integer); inline;

procedure CanvasTextOut(C: TCanvas;
  APosX, APosY: integer;
  const AText: UnicodeString;
  AParts: PATLineParts;
  out ATextWidth: Int64;
  const AProps: TATCanvasTextOutProps
  );

procedure CanvasTextOutMinimap(
  C: TBGRABitmap;
  const ARect: TRect;
  APosX, APosY: integer;
  const ACharSize: TATEditorCharSize;
  ATabSize: integer;
  constref AParts: TATLineParts;
  AColorBG: TColor;
  AColorAfter: TColor;
  const ALine: atString;
  AUsePixels: boolean
  );

procedure DoPaintUnprintedSymbols(C: TCanvas;
  ASymbols: TATLineEndsSymbols;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont, AColorBG: TColor);

procedure DoPaintUnprintedEndSymbol(C: TCanvas;
  ALineEnds: TATLineEnds;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont: TColor);

procedure DoPaintUnprintedWrapMark(C: TCanvas;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont: TColor);

function CanvasTextWidth(const S: atString; ALineIndex: integer;
  ATabHelper: TATStringTabHelper; ACharWidth: integer; AFontProportional: boolean): Int64; inline;

procedure UpdateWiderFlags(C: TCanvas; out Flags: TATWiderFlags);

var
  FTickTextout: QWord;

implementation

uses
  Math,
  {$ifdef USE_CAIRO}
    {$if defined(LCLGtk2)}
    ATSynEdit_CanvasProc_Text_Gtk2,
    {$endif}
    {$if defined(LCLGtk3)}
    ATSynEdit_CanvasProc_Text_Gtk3,
    {$endif}
    {$if defined(LCLQt5)}
    ATSynEdit_CanvasProc_Text_Qt5,
    {$endif}
  {$endif}
  LCLType,
  LCLIntf,
  ATSynEdit_CharSizeArray;

const
  //TextOut with bsClear is faster on Linux/macOS
  cTextoutBrushStyle = {$ifdef USE_CAIRO} bsSolid {$else} bsClear {$endif};

procedure UpdateWiderFlags(C: TCanvas; out Flags: TATWiderFlags);
const
  cTest = 'WW';
var
  N1, N2: integer;
  PrevStyle: TFontStyles;
begin
  PrevStyle:= C.Font.Style;
  try
    C.Font.Style:= [];
    N1:= C.TextWidth('n');
    N2:= C.TextWidth(cTest);

    Flags.ForNormal:= N2<>N1*Length(cTest);
    if Flags.ForNormal then
    begin
      Flags.ForBold:= true;
      Flags.ForItalic:= true;
      Flags.ForBoldItalic:= true;
      exit;
    end;

    C.Font.Style:= [fsBold];
    N2:= C.TextWidth(cTest);
    Flags.ForBold:= N2<>N1*Length(cTest);

    C.Font.Style:= [fsItalic];
    N2:= C.TextWidth(cTest);
    Flags.ForItalic:= N2<>N1*Length(cTest);

    if Flags.ForBold or Flags.ForItalic then
      Flags.ForBoldItalic:= true
    else
    begin
      C.Font.Style:= [fsBold, fsItalic];
      N2:= C.TextWidth(cTest);
      Flags.ForBoldItalic:= N2<>N1*Length(cTest);
    end;
  finally
    C.Font.Style:= PrevStyle;
  end;
  {
  application.MainForm.caption:= (format('norm %d, b %d, i %d, bi %d', [
    Ord(Flags.ForNormal),
    Ord(Flags.ForBold),
    Ord(Flags.ForItalic),
    Ord(Flags.ForBoldItalic)
    ]));
    }
end;

function SRemoveHexDisplayedChars(const S: UnicodeString): UnicodeString;
var
  ch: WideChar;
  i: integer;
begin
  Result:= S;
  for i:= 1 to Length(Result) do
  begin
    ch:= Result[i];
    if ch=#9 then
      Result[i]:= ' '
    else
    if IsCharHexDisplayed(ch) then
      Result[i]:= ' '; //not '?', because it will render '?' above gray 'x00'
  end;
end;


{$IF Defined(LCLWin32)}
//to draw font ligatures
function _TextOut_Windows(DC: HDC;
  X, Y: Integer;
  Rect: Types.PRect;
  const Str: UnicodeString;
  AllowLigatures: boolean
  ): boolean;
var
  CharPlaceInfo: GCP_RESULTSW;
  Glyphs: array of WideChar;
  Options: UINT;
begin
  //Rect=nil is used for transparent output
  if Rect<>nil then
    Options:= ETO_CLIPPED or ETO_OPAQUE
  else
    Options:= 0;

  if AllowLigatures and not SStringHasCharsBadForLigatures(Str) then
  begin
    CharPlaceInfo:= Default(GCP_RESULTSW);
    CharPlaceInfo.lStructSize:= SizeOf(CharPlaceInfo);
    Glyphs:= nil;
    SetLength(Glyphs, Length(Str));
    CharPlaceInfo.lpGlyphs:= @Glyphs[0];
    CharPlaceInfo.nGlyphs:= Length(Glyphs);

    if GetCharacterPlacementW(DC, PWChar(Str), Length(Str), 0, @CharPlaceInfo, GCP_LIGATE)<> 0 then
    begin
      Result:= Windows.ExtTextOutW(DC, X, Y, Options or ETO_GLYPH_INDEX, Rect, Pointer(Glyphs), Length(Glyphs), nil);
      exit; //important
    end;
  end;

  Result:= Windows.ExtTextOutW(DC, X, Y, Options, Rect, PWChar(Str), Length(Str), nil);
end;

{$else}
function _TextOut_Unix(Canvas: TCanvas;
  X, Y: Integer;
  constref Rect: Types.PRect;
  const Str: string
  ): boolean;
begin
  //ETO_CLIPPED runs more code in TGtk2WidgetSet.ExtTextOut
  //ETO_OPAQUE paints rect first, but it's needed
  //  a) to fill tab-chars in selection (full width >1)
  //  b) to fill inter-line 1px area

  {$ifdef USE_CAIRO}
  if Rect<>nil then
    CanvasFillRect(Canvas, Rect^, Canvas.Brush.Color);
  NativeTextOut(Canvas, X, Y, Str);
  Result:= true;
  {$else}
  Canvas.Brush.Style:= bsSolid; //2026.08: needed?
  Result:= ExtTextOut(Canvas.Handle, X, Y, {ETO_CLIPPED or} ETO_OPAQUE, Rect, PChar(Str), Length(Str), nil);
  {$endif}
end;
{$endif}

procedure CanvasTextOutSimplest(C: TCanvas; X, Y: integer; const S: string);
begin
  //don't set Brush.Style here, causes CudaText issue #3625
  {$IF Defined(LCLWin32)}
  Windows.TextOutA(C.Handle, X, Y, PChar(S), Length(S));
  {$else}
    {$ifdef USE_CAIRO}
    NativeTextOut(C, X, Y, S);
    {$else}
    LCLIntf.TextOut(C.Handle, X, Y, PChar(S), Length(S));
    {$endif}
  {$endif}
end;

procedure CanvasTextOutSimplest(C: TCanvas; X, Y: integer; const S: UnicodeString);
var
  Buf: string;
begin
  //don't set Brush.Style here, causes CudaText issue #3625
  {$IF Defined(LCLWin32)}
  Windows.TextOutW(C.Handle, X, Y, PWChar(S), Length(S));
  {$else}
  Buf:= UTF8Encode(S);
    {$ifdef USE_CAIRO}
    NativeTextOut(C, X, Y, Buf);
    {$else}
    LCLIntf.TextOut(C.Handle, X, Y, PChar(Buf), Length(Buf));
    {$endif}
  {$endif}
end;


procedure CanvasTextOutSimplest_PChar(C: TCanvas; X, Y: integer; Buf: PChar; Len: integer); inline;
begin
  {$IF Defined(LCLWin32)}
  Windows.TextOutA(C.Handle, X, Y, Buf, Len);
  {$else}
    {$ifdef USE_CAIRO}
    NativeTextOut(C, X, Y, string(Buf));
    {$else}
    LCLIntf.TextOut(C.Handle, X, Y, Buf, Len);
    {$endif}
  {$endif}
end;

procedure CanvasUnprintedSpace(C: TCanvas; const ARect: TRect;
  AScale: integer; AFontColor: TColor);
const
  cMinDotSize = 1; //should be 1, VSCode paints unprinted-space as 1 pixel
var
  R: TRect;
  NSize: integer;
begin
  NSize:= Max(cMinDotSize, ARect.Height * AScale div 100);
  R.Left:= (ARect.Left+ARect.Right) div 2 - NSize div 2;
  R.Top:= (ARect.Top+ARect.Bottom) div 2 - NSize div 2;
  R.Right:= R.Left + NSize;
  R.Bottom:= R.Top + NSize;
  CanvasFillRect(C, R, AFontColor);
end;

procedure DoPaintUnprintedChar(
  C: TCanvas;
  ch: WideChar;
  AIndex: integer;
  var AOffsets: TATIntFixedArray;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont: TColor);
var
  R: TRect;
begin
  R.Left:= AX;
  R.Right:= AX;
  if AIndex>1 then
    Inc(R.Left, AOffsets.Data[AIndex-2]);
  Inc(R.Right, AOffsets.Data[AIndex-1]);

  R.Top:= AY;
  R.Bottom:= AY+ACharSize.Y;

  if ch<>#9 then
    CanvasUnprintedSpace(C, R, ATEditorOptions.UnprintedSpaceDotScale, AColorFont)
  else
    CanvasArrowHorz(C, R,
      AColorFont,
      ATEditorOptions.UnprintedTabCharLength*ACharSize.XScaled div ATEditorCharXScale,
      true,
      ATEditorOptions.UnprintedTabPointerScale);
end;


procedure CanvasLineHorz(C: TCanvas; X1, Y, X2: integer; AWithEnd: boolean);
begin
  //Assert(X2>X1, 'LineHorz x2>x1');
  if AWithEnd then Inc(X2);
  {$IF Defined(LCLWin32)}
  Windows.MoveToEx(C.Handle, X1, Y, nil);
  Windows.LineTo(C.Handle, X2, Y);
  {$else}
  C.Line(X1, Y, X2, Y);
  {$endif}
end;

procedure CanvasLineVert(C: TCanvas; X, Y1, Y2: integer; AWithEnd: boolean);
begin
  //Assert(Y2>Y1, 'LineVert y2>y1');
  if AWithEnd then Inc(Y2);
  {$IF Defined(LCLWin32)}
  Windows.MoveToEx(C.Handle, X, Y1, nil);
  Windows.LineTo(C.Handle, X, Y2);
  {$else}
  C.Line(X, Y1, X, Y2);
  {$endif}
end;

procedure CanvasLineVert2(C: TCanvas; AX, AY1, AY2: integer; AWithEnd: boolean; ALineWidth: integer);
var
  XFrom, XTo, X: integer;
begin
  if ALineWidth<=1 then
    CanvasLineVert(C, AX, AY1, AY2, AWithEnd)
  else
  begin
    XFrom:= AX-ALineWidth div 2;
    XTo:= XFrom+ALineWidth-1;
    for X:= XFrom to XTo do
      CanvasLineVert(C, X, AY1, AY2, AWithEnd);
  end;
end;


procedure CanvasLineEx(C: TCanvas; Color: TColor; Style: TATLineStyle; X1, Y1, X2, Y2: integer; AtDown: boolean);
  //
  procedure CanvasLine_WithEnd(X1, Y1, X2, Y2: integer); inline;
  begin
    if Y1=Y2 then
      CanvasLineHorz(C, X1, Y1, X2, true)
    else
      CanvasLineVert(C, X1, Y1, Y2, true);
  end;
  //
begin
  case Style of
    TATLineStyle.None:
      exit;

    TATLineStyle.Solid:
      begin
        C.Pen.Color:= Color;
        CanvasLine_WithEnd(X1, Y1, X2, Y2);
      end;

    TATLineStyle.Solid2px:
      begin
        C.Pen.Color:= Color;
        CanvasLine_WithEnd(X1, Y1, X2, Y2);
        if Y1=Y2 then
        begin
          if AtDown then
            begin Dec(Y1); Dec(Y2) end
          else
            begin Inc(Y1); Inc(Y2) end;
        end
        else
        begin
          if AtDown then
            begin Dec(X1); Dec(X2) end
          else
            begin Inc(X1); Inc(X2) end;
        end;
        CanvasLine_WithEnd(X1, Y1, X2, Y2);
      end;

    TATLineStyle.Dash:
      begin
        C.Pen.Color:= Color;
        C.Pen.Style:= psDot;
        CanvasLine_WithEnd(X1, Y1, X2, Y2);
        C.Pen.Style:= psSolid;
      end;

    TATLineStyle.Dotted:
      CanvasLine_Dotted(C, Color, X1, Y1, X2, Y2);

    TATLineStyle.Rounded:
      CanvasLine_RoundedEdge(C, Color, X1, Y1, X2, Y2, AtDown);

    TATLineStyle.Wave:
      CanvasLine_WavyHorz(C, Color, X1, Y1, X2, Y2, AtDown);
  end;
end;


procedure DoPaintHexChars(C: TCanvas;
  const AString: atString;
  ADx: PIntegerArray;
  AX, AY: integer;
  AColorFont,
  AColorBg: TColor;
  ASuperFast: boolean);
const
  HexDigits: array[0..15] of WideChar = '0123456789ABCDEF';
var
  BufStr: UnicodeString;
  NValue, NHexLen: integer;
  ch: WideChar;
  iChar, j: integer;
  bColorSet: boolean;
  NFontSize: integer;
begin
  if AString='' then Exit;
  bColorSet:= false;
  NFontSize:= 0;

  for iChar:= 1 to Length(AString) do
  begin
    ch:= AString[iChar];
    if IsCharHexDisplayed(ch) then
    begin
      if not bColorSet then
      begin
        bColorSet:= true;
        NFontSize:= C.Font.Size;
        C.Font.Color:= AColorFont;
        C.Brush.Color:= AColorBg;
        C.Brush.Style:= bsClear;
      end;

      if ASuperFast then
        EditorTextOut(C,
          UnicodeString('?'),
          AX,
          AY,
          NFontSize,
          AColorFont,
          clNone,
          nil,
          nil,
          [TATEditorTextOutFlag.Ascii]
          )
      else
      begin
        NValue:= Ord(ch);
        if NValue>$FF then
          BufStr:= 'x????'
        else
          BufStr:= 'x??';

        UniqueString(BufStr);
        NHexLen:= Length(BufStr);

        for j:= 0 to NHexLen-2 do
        begin
          BufStr[NHexLen-j]:= HexDigits[NValue and 15];
          NValue:= NValue shr 4;
        end;

        EditorTextOut(C,
          BufStr,
          AX,
          AY,
          NFontSize,
          AColorFont,
          clNone,
          nil,
          nil,
          [TATEditorTextOutFlag.Ascii]
          );
      end;
    end;

    Inc(AX, ADx^[iChar-1]);
  end;
end;

procedure CanvasRenderChar(C: TCanvas;
  AColorFont, AColorBg: TColor;
  AChar: AnsiChar;
  X, Y, W, H: integer);
begin
  C.Pen.Color:= AColorFont;
  if AColorBg<>clNone then
  begin
    CanvasFillRect(C, Rect(X-1, Y-1, X+W+2, Y+H+2), AColorBg);
  end;

  case AChar of
    'L':
      begin
        CanvasLineVert(C, X, Y, Y+H, true);
        CanvasLineHorz(C, X, Y+H, X+W, true);
      end;
    'F':
      begin
        CanvasLineVert(C, X, Y, Y+H, true);
        CanvasLineHorz(C, X, Y, X+W, true);
        CanvasLineHorz(C, X, Y+H div 2, X+W*3 div 4, true);
      end;
    'C':
      begin
        CanvasLineVert(C, X, Y+1, Y+H-1, true);
        CanvasLineHorz(C, X+1, Y, X+W, true);
        CanvasLineHorz(C, X+1, Y+H, X+W, true);
      end;
    'R':
      begin
        CanvasLineVert(C, X, Y, Y+H, true);
        CanvasLineVert(C, X+W, Y+1, Y+H div 2-1, true);
        CanvasLineHorz(C, X, Y, X+W-1, true);
        CanvasLineHorz(C, X, Y+H div 2, X+W-1, true);
        CanvasLine(C, Point(X+W, Y+H), Point(X+W div 2, Y+H div 2), AColorFont);
      end;
    'E':
      begin
        CanvasLineVert(C, X, Y, Y+H, true);
        CanvasLineHorz(C, X, Y, X+W, true);
        CanvasLineHorz(C, X, Y+H div 2, X+W*3 div 4, true);
        CanvasLineHorz(C, X, Y+H, X+W, true);
      end;
    'O':
      begin
        CanvasLineVert(C, X, Y+1, Y+H-1, true);
        CanvasLineVert(C, X+W, Y+1, Y+H-1, true);
        CanvasLineHorz(C, X+1, Y, X+W-1, true);
        CanvasLineHorz(C, X+1, Y+H, X+W-1, true);
      end;
    else
      raise Exception.Create('Unsupported char in CanvasRenderChar');
  end;
end;

procedure DoPaintUnprintedSymbols(C: TCanvas;
  ASymbols: TATLineEndsSymbols;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont, AColorBG: TColor);
const
  cText: array[TATLineEndsSymbols] of string[4] = ('', 'LF', 'CRLF', 'CR', 'EOF');
var
  SText: string[4];
  X, Y, W, H: integer;
  i: integer;
begin
  H:= ACharSize.Y * ATEditorOptions.UnprintedEndFontScale div 100;
  W:= H div 2;

  X:= AX + 2;
  Y:= AY + ACharSize.Y div 2 - H div 2;

  SText:= cText[ASymbols];
  for i:= 1 to Length(SText) do
  begin
    CanvasRenderChar(C, AColorFont, AColorBG, SText[i], X, Y, W, H);
    Inc(X, W+2);
  end;
end;

procedure DoPaintUnprintedEndSymbol(C: TCanvas;
  ALineEnds: TATLineEnds;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont: TColor);
begin
  case ATEditorOptions.UnprintedEndSymbol of
    TATEditorUnptintedEolSymbol.Dot:
      CanvasUnprintedSpace(C,
        Rect(AX, AY, AX+ACharSize.XScaled div ATEditorCharXScale, AY+ACharSize.Y),
        ATEditorOptions.UnprintedEndDotScale,
        AColorFont);

    TATEditorUnptintedEolSymbol.ArrowDown:
      begin
        case ALineEnds of
          TATLineEnds.Unix:
            CanvasArrowDown(C,
              Rect(AX, AY, AX+ACharSize.XScaled div ATEditorCharXScale, AY+ACharSize.Y),
              AColorFont,
              ATEditorOptions.UnprintedEndArrowLength,
              ATEditorOptions.UnprintedTabPointerScale
              );
          TATLineEnds.Windows:
            CanvasArrowWrapped(C,
              Rect(AX, AY, AX+ACharSize.XScaled div ATEditorCharXScale, AY+ACharSize.Y),
              AColorFont,
              ATEditorOptions.UnprintedWrapArrowLength,
              ATEditorOptions.UnprintedWrapArrowWidth,
              ATEditorOptions.UnprintedTabPointerScale,
              false
              );
          TATLineEnds.Mac:
            CanvasArrowHorz(C,
              Rect(AX, AY, AX+ACharSize.XScaled div ATEditorCharXScale, AY+ACharSize.Y),
              AColorFont,
              ATEditorOptions.UnprintedEndArrowLength,
              false,
              ATEditorOptions.UnprintedTabPointerScale
              );
        end;
      end;

    TATEditorUnptintedEolSymbol.Pilcrow:
      CanvasPilcrowChar(C,
        Rect(AX, AY, AX+ACharSize.XScaled div ATEditorCharXScale, AY+ACharSize.Y),
        AColorFont,
        ATEditorOptions.UnprintedPilcrowScale);
  end;
end;

procedure DoPaintUnprintedWrapMark(C: TCanvas;
  AX, AY: integer;
  const ACharSize: TATEditorCharSize;
  AColorFont: TColor);
begin
  CanvasArrowWrapped(C,
    Rect(AX, AY, AX+ACharSize.XScaled div ATEditorCharXScale, AY+ACharSize.Y),
    AColorFont,
    ATEditorOptions.UnprintedWrapArrowLength,
    ATEditorOptions.UnprintedWrapArrowWidth,
    ATEditorOptions.UnprintedTabPointerScale,
    true
    )
end;


function CanvasTextWidth(const S: atString; ALineIndex: integer;
  ATabHelper: TATStringTabHelper; ACharWidth: integer; AFontProportional: boolean): Int64;
begin
  Result:= ATabHelper.CalcCharOffsetLast(ALineIndex, S) * ACharWidth div 100;
end;


function CanvasTextOutNeedsOffsets(C: TCanvas; const AStr: UnicodeString): boolean; inline;
begin
  if ATEditorOptions.TextoutNeedsOffsets then
    exit(true);

  //force Offsets not for all unicode.
  //only for those chars, which are full-width or "hex displayed" or unknown width.
  Result:= IsStringWithUnusualWidthChars(AStr);
end;

function CanvasTextOutNeedsOffsets(C: TCanvas; ABuf: PWideChar; ACount: integer): boolean;
begin
  if ATEditorOptions.TextoutNeedsOffsets then
    exit(true);

  Result:= IsStringWithUnusualWidthChars(ABuf, ACount);
end;


//global vars to avoid mem allocs, speeds up rendering by 10-30%
var
  ListOffsets: TATIntFixedArray;
  ListInt: TATIntFixedArray;
  Dx: TATInt32FixedArray; //must be with 'longint' items
  bPartsSpaces: packed array[0..High(TATLineParts)] of boolean;


//Paints the text at X:Y as is, with the current font and brush of canvas; no inter-char offsets.
//DC must be C.Handle.
procedure _TextOutPlain(C: TCanvas; DC: HDC; X, Y: integer;
  const AText: UnicodeString; AFlags: TATEditorTextOutFlags);
{$IF not Defined(LCLWin32)}
var
  Buf: string;
  i: integer;
{$endif}
begin
  {$IF Defined(LCLWin32)}
  if TATEditorTextOutFlag.Ligatures in AFlags then
    _TextOut_Windows(DC, X, Y, nil, AText, true)
  else
    Windows.TextOutW(DC, X, Y, PWChar(AText), Length(AText));
  {$else}
  if TATEditorTextOutFlag.Ascii in AFlags then
  begin
    Buf:= '';
    SetLength(Buf, Length(AText));
    for i:= 1 to Length(AText) do
      Buf[i]:= chr(ord(AText[i]));
  end
  else
    Buf:= UTF8Encode(AText);

    {$ifdef USE_CAIRO}
    NativeTextOut(C, X, Y, Buf);
    {$else}
    LCLIntf.TextOut(DC, X, Y, PChar(Buf), Length(Buf));
    {$endif}
  {$endif}
end;


{ TATTextOutSplitter }

{
Splits the text, which was given to EditorTextOut with Dx offsets (widths of chars in pixels),
to fragments. Each fragment gets its X coord from the sum of widths of previous chars, and it is
painted w/o the offsets, so inside the fragment the widths come from the font.
So a fragment can have only chars, for which the editor and the font have the same idea of width:

- chars of normal width (FixedSizes[]=uw_normal: ASCII, and also Cyrillic, Greek, etc)
  go together to one fragment;
- surrogate pair (2 WideChars) is a separate fragment, it is never broken;
- full-width char (CJK), char of unknown width, control char: each one is a separate fragment;
- combining char (accent) is added to the fragment of the previous char, and ends that fragment,
  because the editor gives to the accent a cell, and the font gives to it the zero width;
  the same for variation selectors U+FE00..U+FE0F and for emoji skin tone modifiers;
- space is added to the fragment, if its width is the same as the width of the first char in
  the fragment. Otherwise the space ends the fragment and it is not painted: it is the tab-char
  or hex-displayed char, which were replaced with the space by the caller.
  But with underlined/strikeout font (AKeepSpaces) such space is painted as a separate fragment;
- tab-char and other whitespaces (their font width is unknown) end the fragment, they are not painted.

With a proportional font (ASeparateChars) chars are not joined: each char is a separate fragment
(only accents, variation selectors and skin tone modifiers are added to the previous char).
Widths in Dx are rounded to pixels and the widths from the font are not, so even a word,
painted as one fragment, is wider or narrower than the editor expects.
}
type
  TATTextOutSplitter = object
  private
    FText: PWideChar;
    FDx: System.PLongint;
    FLen: integer;
    FPos: integer; //index of next char, 1-based
    FX: integer; //X coord of char at FPos
    FKeepSpaces: boolean;
    FSeparateChars: boolean;
  public
    procedure Init(const AText: UnicodeString; ADx: System.PLongint; AX: integer;
      AKeepSpaces, ASeparateChars: boolean);
    //Gives the next fragment: 1-based index of its first char, length, and X coord.
    function Next(out AIndex, ALen, AX: integer): boolean;
  end;

procedure TATTextOutSplitter.Init(const AText: UnicodeString; ADx: System.PLongint;
  AX: integer; AKeepSpaces, ASeparateChars: boolean);
begin
  FText:= PWideChar(AText);
  FDx:= ADx;
  FLen:= Length(AText);
  FPos:= 1;
  FX:= AX;
  FKeepSpaces:= AKeepSpaces;
  FSeparateChars:= ASeparateChars;
end;

function TATTextOutSplitter.Next(out AIndex, ALen, AX: integer): boolean;
type
  TKind = (Normal, Space, Skipped, Combined, Single);
var
  ch: WideChar;
  Kind: TKind;
  NWidth, NNormalWidth: integer;
  bEnded: boolean; //fragment cannot be continued (only accents can be added)
begin
  AIndex:= 0;
  ALen:= 0;
  AX:= 0;
  NNormalWidth:= 0;
  bEnded:= false;

  while FPos<=FLen do
  begin
    ch:= FText[FPos-1];
    NWidth:= FDx[FPos-1];

    if (ch>=#$D800) and (ch<=#$DBFF) and (FPos<FLen) and
      (FText[FPos]>=#$DC00) and (FText[FPos]<=#$DFFF) then
    begin
      //emoji skin tone modifier U+1F3FB..U+1F3FF changes the previous emoji
      if (ALen>0) and (ch=#$D83C) and (FText[FPos]>=#$DFFB) then
        Inc(ALen, 2)
      else
      begin
        if ALen>0 then exit(true);
        AIndex:= FPos;
        ALen:= 2;
        AX:= FX;
      end;
      bEnded:= true;
      Inc(FX, NWidth+FDx[FPos]);
      Inc(FPos, 2);
      Continue;
    end;

    if ch=' ' then
      Kind:= TKind.Space
    else
    if ch=#9 then
      Kind:= TKind.Skipped
    else
    if Ord(ch)<32 then
      Kind:= TKind.Single
    else
    if (ch>=#$FE00) and (ch<=#$FE0F) then
      Kind:= TKind.Combined //variation selector changes the look of previous char (text or emoji)
    else
    case FixedSizes[Ord(ch)] of
      uw_normal:
        Kind:= TKind.Normal;
      uw_combined:
        Kind:= TKind.Combined;
      uw_space:
        Kind:= TKind.Skipped;
      else
        Kind:= TKind.Single;
    end;

    case Kind of
      TKind.Normal:
        begin
          if ALen=0 then
          begin
            AIndex:= FPos;
            AX:= FX;
            NNormalWidth:= NWidth;
          end
          else
          if bEnded then
            exit(true);
          Inc(ALen);
          if FSeparateChars then
            bEnded:= true;
        end;

      TKind.Space:
        begin
          //width can differ by 1px from the width of a neighbour char,
          //if the char cell has not integer width
          if (ALen>0) and (not bEnded) and (Abs(NWidth-NNormalWidth)<=1) then
            Inc(ALen)
          else
          begin
            if ALen>0 then exit(true);
            if FKeepSpaces then
            begin
              AIndex:= FPos;
              ALen:= 1;
              AX:= FX;
              bEnded:= true;
            end;
          end;
        end;

      TKind.Skipped:
        begin
          if ALen>0 then exit(true);
        end;

      TKind.Combined:
        begin
          if ALen=0 then
          begin
            AIndex:= FPos;
            AX:= FX;
          end;
          Inc(ALen);
          bEnded:= true;
        end;

      TKind.Single:
        begin
          if ALen>0 then exit(true);
          AIndex:= FPos;
          ALen:= 1;
          AX:= FX;
          bEnded:= true;
        end;
    end;

    Inc(FX, NWidth);
    Inc(FPos);
  end;

  Result:= ALen>0;
end;


{ TATTextOutBatch }

procedure TATTextOutBatch.Add(const AText: UnicodeString; AX, AY: integer;
  AFlags: TATEditorTextOutFlags);
var
  Item: PATTextOutItem;
begin
  if ItemCount>=Length(Items) then
    SetLength(Items, Max(TATTextOutStorage.cInitialBatchItems, ItemCount*2));
  Item:= @Items[ItemCount];
  Inc(ItemCount);

  Item^.X:= AX;
  Item^.Y:= AY;
  Item^.Text:= AText;
  Item^.Flags:= AFlags;
end;

procedure TATTextOutBatch.Clear;
var
  i: integer;
begin
  //free strings, but keep the arrays
  for i:= 0 to ItemCount-1 do
    Items[i].Text:= '';
  ItemCount:= 0;
end;

{ TATTextOutStorage }

constructor TATTextOutStorage.Create;
begin
  inherited Create;
  FillChar(FBuckets, SizeOf(FBuckets), $FF); //fill with -1
end;

destructor TATTextOutStorage.Destroy;
begin
  FreeBatches;
  inherited Destroy;
end;

procedure TATTextOutStorage.FreeBatches;
var
  i: integer;
begin
  for i:= 0 to FBatchCount-1 do
    FBatches[i].Free;
  FBatches:= nil;
  FBatchCount:= 0;
  FLastBatch:= nil;
  FillChar(FBuckets, SizeOf(FBuckets), $FF);
end;

function TATTextOutStorage.GetBatch(AIndex: integer): TATTextOutBatch;
begin
  Result:= FBatches[AIndex];
end;

function TATTextOutStorage.FindOrAddBatch(const AFontName: string;
  AFontSize: integer; AFontColor: TColor; AFontStyles: TFontStyles): TATTextOutBatch;
var
  NHash: DWord;
  NBucket, NIndex, NLen: integer;
begin
  //fast check: consecutive text-outs often have the same key
  Result:= FLastBatch;
  if (Result<>nil) and
    (Result.FontColor=AFontColor) and
    (Result.FontSize=AFontSize) and
    (Result.FontStyles=AFontStyles) and
    (Result.FontName=AFontName) then
    exit;

  NHash:= DWord(AFontColor)*31 + DWord(AFontSize)*7;
  if fsBold in AFontStyles then Inc(NHash, 1);
  if fsItalic in AFontStyles then Inc(NHash, 2);
  if fsUnderline in AFontStyles then Inc(NHash, 4);
  if fsStrikeOut in AFontStyles then Inc(NHash, 8);
  NLen:= Length(AFontName);
  if NLen>0 then
    Inc(NHash, DWord(NLen)*131 + Ord(AFontName[1])*17 + Ord(AFontName[NLen])*53);
  NHash:= NHash xor (NHash shr 6) xor (NHash shr 12) xor (NHash shr 18);
  NBucket:= NHash and (cBucketCount-1);

  NIndex:= FBuckets[NBucket];
  while NIndex>=0 do
  begin
    Result:= FBatches[NIndex];
    if (Result.FontColor=AFontColor) and
      (Result.FontSize=AFontSize) and
      (Result.FontStyles=AFontStyles) and
      (Result.FontName=AFontName) then
    begin
      FLastBatch:= Result;
      exit;
    end;
    NIndex:= Result.FNextInBucket;
  end;

  Result:= TATTextOutBatch.Create;
  Result.FontName:= AFontName;
  Result.FontSize:= AFontSize;
  Result.FontColor:= AFontColor;
  Result.FontStyles:= AFontStyles;
  Result.FNextInBucket:= FBuckets[NBucket];

  if FBatchCount>=Length(FBatches) then
    SetLength(FBatches, Max(16, FBatchCount*2));
  FBatches[FBatchCount]:= Result;
  FBuckets[NBucket]:= FBatchCount;
  Inc(FBatchCount);
  FLastBatch:= Result;
end;

function TATTextOutStorage.BeginCollect(C: TCanvas): boolean;
begin
  Result:= FCanvas=nil;
  if Result then
  begin
    Clear;
    FCanvas:= C;
  end;
end;

procedure TATTextOutStorage.EndCollect;
begin
  FCanvas:= nil;
  Clear;
end;

function TATTextOutStorage.FindBatch(C: TCanvas; AFontSize: integer;
  AFontColor: TColor): TATTextOutBatch;
begin
  Result:= FindOrAddBatch(C.Font.Name, AFontSize, AFontColor, C.Font.Style);
end;

procedure TATTextOutStorage.Add(C: TCanvas; const AText: UnicodeString;
  AX, AY: integer; AFontSize: integer; AFontColor: TColor;
  AFlags: TATEditorTextOutFlags);
begin
  if AText='' then exit;
  FindBatch(C, AFontSize, AFontColor).Add(AText, AX, AY, AFlags);
end;

procedure TATTextOutStorage.Clear;
var
  i: integer;
begin
  if FBatchCount>cMaxKeptBatches then
    FreeBatches
  else
    for i:= 0 to FBatchCount-1 do
      FBatches[i].Clear;

  for i:= 0 to FEventCount-1 do
    FEvents[i].Text:= '';
  FEventCount:= 0;
  FEventExtentCount:= 0;
end;

procedure TATTextOutStorage.AddDrawEvent(AEvent: TATSynEditDrawLineEvent;
  ASender: TObject; ALineIndex: integer; AX, AY: integer; const AText: atString;
  const ACharSize: TATEditorCharSize; constref AExtent: TATIntFixedArray);
var
  Ev: ^TATTextOutDrawEvent;
  NLen, NNeeded: integer;
begin
  if FEventCount>=Length(FEvents) then
    SetLength(FEvents, Max(64, FEventCount*2));
  Ev:= @FEvents[FEventCount];
  Inc(FEventCount);

  Ev^.Event:= AEvent;
  Ev^.Sender:= ASender;
  Ev^.LineIndex:= ALineIndex;
  Ev^.X:= AX;
  Ev^.Y:= AY;
  Ev^.Text:= AText;
  Ev^.CharSize:= ACharSize;

  //AExtent is the global array, which is reused for the next line, so copy it
  NLen:= Max(0, Min(AExtent.Len, ATEditorMaxFixedArray));
  NNeeded:= FEventExtentCount+NLen;
  if NNeeded>Length(FEventExtents) then
    SetLength(FEventExtents, Max(4*1024, NNeeded*2));
  if NLen>0 then
    Move(AExtent.Data[0], FEventExtents[FEventExtentCount], NLen*SizeOf(Int64));
  Ev^.ExtentIndex:= FEventExtentCount;
  Ev^.ExtentLen:= NLen;
  FEventExtentCount:= NNeeded;
end;

procedure TATTextOutStorage.CallDrawEvents(C: TCanvas);
var
  Ev: ^TATTextOutDrawEvent;
  NLen, NPrevLen, i: integer;
begin
  NPrevLen:= ATEditorMaxFixedArray; //so the whole array is zeroed for the first event
  //event handler cannot add events, only CanvasTextOut does it, so FEventCount is not changed in the loop
  for i:= 0 to FEventCount-1 do
  begin
    Ev:= @FEvents[i];
    //make the same array as CanvasTextOut had: items after Len are zeros
    NLen:= Ev^.ExtentLen;
    if NLen>0 then
      Move(FEventExtents[Ev^.ExtentIndex], FEventExtentTemp.Data[0], NLen*SizeOf(Int64));
    if NPrevLen>NLen then
      FillChar(FEventExtentTemp.Data[NLen], (NPrevLen-NLen)*SizeOf(Int64), 0);
    FEventExtentTemp.Len:= NLen;
    NPrevLen:= NLen;

    Ev^.Event(
      Ev^.Sender,
      C,
      Ev^.LineIndex,
      Ev^.X,
      Ev^.Y,
      Ev^.Text,
      Ev^.CharSize,
      FEventExtentTemp
      );
  end;
end;

procedure TATTextOutStorage.RenderBatch(C: TCanvas; ABatch: TATTextOutBatch);
//Paints all items of the batch, transparently.
//C.Font is already set from the batch key; C.Brush.Style is bsClear.
//This is the place to call low-level rendering for the whole batch:
//each item is only a text at X:Y, items have no inter-char offsets.
var
  Item: PATTextOutItem;
  DC: HDC;
  iItem: integer;
begin
  DC:= C.Handle; //it also applies C.Font and C.Brush to DC

  for iItem:= 0 to ABatch.ItemCount-1 do
  begin
    Item:= @ABatch.Items[iItem];
    _TextOutPlain(C, DC, Item^.X, Item^.Y, Item^.Text, Item^.Flags);
  end;
end;

procedure TATTextOutStorage.RenderBatches(C: TCanvas);
//Paints all batches and clears them. Events are not touched.
var
  Batch: TATTextOutBatch;
  PrevFontName: string;
  PrevFontSize: integer;
  PrevFontColor: TColor;
  PrevFontStyles: TFontStyles;
  PrevBrushStyle: TBrushStyle;
  bPrevSaved: boolean;
  i: integer;
begin
  bPrevSaved:= false;
  try
    for i:= 0 to FBatchCount-1 do
    begin
      Batch:= FBatches[i];
      if Batch.ItemCount=0 then Continue;

      if not bPrevSaved then
      begin
        bPrevSaved:= true;
        PrevFontName:= C.Font.Name;
        PrevFontSize:= C.Font.Size;
        PrevFontColor:= C.Font.Color;
        PrevFontStyles:= C.Font.Style;
        PrevBrushStyle:= C.Brush.Style;
        C.Brush.Style:= bsClear;
      end;

      C.Font.Name:= Batch.FontName;
      C.Font.Size:= Batch.FontSize;
      C.Font.Style:= Batch.FontStyles;
      C.Font.Color:= Batch.FontColor;

      RenderBatch(C, Batch);
    end;
  finally
    for i:= 0 to FBatchCount-1 do
      FBatches[i].Clear;
    //the next painting code can rely on canvas props, so restore them
    if bPrevSaved then
    begin
      C.Font.Name:= PrevFontName;
      C.Font.Size:= PrevFontSize;
      C.Font.Style:= PrevFontStyles;
      C.Font.Color:= PrevFontColor;
      C.Brush.Style:= PrevBrushStyle;
    end;
  end;
end;

procedure TATTextOutStorage.Flush;
var
  C: TCanvas;
  tick: QWord;
begin
  C:= FCanvas;
  if C=nil then exit;

  if ATEditorOptions.DebugTiming then
    tick:= GetTickCount64;
  try
    RenderBatches(C);
  finally
    if ATEditorOptions.DebugTiming then
      FTickTextout+= GetTickCount64-tick;
  end;

  //line drawing events were postponed, to call them after the text is painted
  if FEventCount>0 then
    try
      CallDrawEvents(C);
      //if the event handler called EditorTextOut, paint it now, above the text
      RenderBatches(C);
    finally
      Clear;
    end;
end;


procedure EditorTextOut(C: TCanvas;
  const AText: UnicodeString;
  AX, AY: integer;
  AFontSize: integer;
  AFontColor: TColor;
  ABackColor: TColor;
  ARect: Types.PRect;
  ADx: System.PLongint;
  AFlags: TATEditorTextOutFlags);
var
  Splitter: TATTextOutSplitter;
  Batch: TATTextOutBatch;
  PartStr: UnicodeString;
  PrevBrushStyle: TBrushStyle;
  DC: HDC;
  NIndex, NLen, NX: integer;
  bOpaque, bCollect: boolean;
  {$IF not Defined(LCLWin32)}
  Buf: string;
  i: integer;
  {$endif}
begin
  if ABackColor<>clNone then
    C.Brush.Color:= ABackColor;
  //don't set Brush.Style here for not-opaque output, causes CudaText issue #3625

  bCollect:= C=EditorTextOutStorage.Canvas;

  //text with inter-char offsets: split it to fragments, each one is painted w/o offsets
  if ADx<>nil then
  begin
    if ARect<>nil then
      CanvasFillRect(C, ARect^, C.Brush.Color);
    if AText='' then exit;

    Splitter.Init(AText, ADx, AX,
      C.Font.Style*[fsUnderline, fsStrikeOut]<>[],
      TATEditorTextOutFlag.Proportional in AFlags);

    if bCollect then
    begin
      Batch:= nil;
      while Splitter.Next(NIndex, NLen, NX) do
      begin
        if Batch=nil then
          Batch:= EditorTextOutStorage.FindBatch(C, AFontSize, AFontColor);
        if NLen=Length(AText) then
          Batch.Add(AText, NX, AY, AFlags)
        else
          Batch.Add(Copy(AText, NIndex, NLen), NX, AY, AFlags);
      end;
    end
    else
    begin
      PrevBrushStyle:= C.Brush.Style;
      C.Brush.Style:= bsClear;
      DC:= C.Handle; //it also applies C.Font and C.Brush to DC
      while Splitter.Next(NIndex, NLen, NX) do
      begin
        if NLen=Length(AText) then
          _TextOutPlain(C, DC, NX, AY, AText, AFlags)
        else
        begin
          PartStr:= Copy(AText, NIndex, NLen);
          _TextOutPlain(C, DC, NX, AY, PartStr, AFlags);
        end;
      end;
      C.Brush.Style:= PrevBrushStyle;
    end;
    exit;
  end;

  //collecting mode: paint only the background now, text will be painted in EditorTextOutStorage.Flush
  if bCollect then
  begin
    if ARect<>nil then
      CanvasFillRect(C, ARect^, C.Brush.Color);
    EditorTextOutStorage.Add(C, AText, AX, AY, AFontSize, AFontColor, AFlags);
    exit;
  end;

  bOpaque:= (ABackColor<>clNone) or (ARect<>nil);

  {$IF Defined(LCLWin32)}
  if bOpaque then
    _TextOut_Windows(C.Handle, AX, AY, ARect, AText, TATEditorTextOutFlag.Ligatures in AFlags)
  else
    Windows.TextOutW(C.Handle, AX, AY, PWChar(AText), Length(AText));
  {$else}
  if TATEditorTextOutFlag.Ascii in AFlags then
  begin
    Buf:= '';
    SetLength(Buf, Length(AText));
    for i:= 1 to Length(AText) do
      Buf[i]:= chr(ord(AText[i]));
  end
  else
    Buf:= UTF8Encode(AText);

  if bOpaque then
    _TextOut_Unix(C, AX, AY, ARect, Buf)
  else
  begin
    {$ifdef USE_CAIRO}
    NativeTextOut(C, AX, AY, Buf);
    {$else}
    LCLIntf.TextOut(C.Handle, AX, AY, PChar(Buf), Length(Buf));
    {$endif}
  end;
  {$endif}
end;

procedure CanvasTextOut(C: TCanvas;
  APosX, APosY: integer;
  const AText: UnicodeString;
  AParts: PATLineParts;
  out ATextWidth: Int64;
  const AProps: TATCanvasTextOutProps);
  //
  function _IsCharSelected(AColumn: integer): boolean; inline;
  begin
    Result:= AProps.DetectIsPosSelected(AColumn-2+AProps.CharIndexInLine, AProps.LineIndex);
  end;
  //
  procedure _PaintUnprintedChars;
  var
    bShowUnprintedPartially: boolean;
    NPosFirstChar, NPosLastChar: integer;
    ch: WideChar;
    i: integer;
  begin
    bShowUnprintedPartially:= true;
    if AProps.ShowUnprintedSpacesOnlyInSelection then
    begin
      for i:= 1 to Length(AText) do
      begin
        ch:= AText[i];
        if IsCharUnicodeSpace(ch) and _IsCharSelected(i) then
          DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
      end;
    end
    else
    if AProps.ShowUnprintedSpacesBothEnds then
    begin
      NPosFirstChar:= SGetIndentChars(AText);
      NPosLastChar:= Max(NPosFirstChar, SGetNonSpaceLength(AText))+1;
      //paint leading
      for i:= 1 to NPosFirstChar do
      begin
        ch:= AText[i];
        if IsCharUnicodeSpace(ch) then
          DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
      end;
      //paint trailing
      for i:= NPosLastChar to Length(AText) do
      begin
        ch:= AText[i];
        if IsCharUnicodeSpace(ch) then
          DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
      end;
      //paint middle if "also in selection"
      if AProps.ShowUnprintedSpacesAlsoInSelection then
        for i:= NPosFirstChar+1 to NPosLastChar-1 do
        begin
          ch:= AText[i];
          if IsCharUnicodeSpace(ch) and _IsCharSelected(i) then
            DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
        end;
    end
    else
    if AProps.ShowUnprintedSpacesTrailing then
    begin
      NPosLastChar:= SGetNonSpaceLength(AText)+1;
      //paint trailing
      if not AProps.TrimmedTrailingNonSpaces then
        for i:= NPosLastChar to Length(AText) do
        begin
          ch:= AText[i];
          if IsCharUnicodeSpace(ch) then
            DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
        end;
      //paint middle if "also in selection"
      if AProps.ShowUnprintedSpacesAlsoInSelection then
        for i:= 1 to NPosLastChar-1 do
        begin
          ch:= AText[i];
          if IsCharUnicodeSpace(ch) and _IsCharSelected(i) then
            DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
        end;
    end
    else
    begin
      //paint all
      bShowUnprintedPartially:= false;
      for i:= 1 to Length(AText) do
      begin
        ch:= AText[i];
        if IsCharUnicodeSpace(ch) then
          DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
      end;
    end;

    if AProps.ShowUnprintedForceTabs and bShowUnprintedPartially then
    begin
      //paint all tab-chars
      for i:= 1 to Length(AText) do
      begin
        ch:= AText[i];
        if ch=#9 then
          DoPaintUnprintedChar(C, ch, i, ListInt, APosX, APosY, AProps.CharSize, AProps.ColorUnprintedFont);
      end;
    end;
  end;
  //
  procedure _PaintAllBorders(APart: PATLinePart; ALeft, ATop, ARight, ABottom: integer);
  begin
    CanvasLineEx(C,
      APart^.ColorBorder,
      APart^.BorderDown,
      ALeft, ABottom,
      ARight, ABottom,
      true);

    CanvasLineEx(C,
      APart^.ColorBorder,
      APart^.BorderUp,
      ALeft, ATop,
      ARight, ATop,
      false);

    CanvasLineEx(C,
      APart^.ColorBorder,
      APart^.BorderLeft,
      ALeft, ATop,
      ALeft, ABottom,
      false);

    CanvasLineEx(C,
      APart^.ColorBorder,
      APart^.BorderRight,
      ARight, ATop,
      ARight, ABottom,
      true);
  end;
  //
  procedure _PrepareCanvasProps(APart: PATLinePart; out bItalic: boolean);
  var
    NStyles: integer;
    bBold: boolean;
  begin
    C.Brush.Color:= APart^.ColorBG;

    NStyles:= APart^.FontStyles;
    bBold:= (NStyles and afsFontBold)<>0;
    bItalic:= (NStyles and afsFontItalic)<>0;
    //bCrossed:= (NStyles and afsFontCrossed)<>0;

    C.Font.Style:= ConvertIntegerToFontStyles(NStyles);
    C.Font.Color:= APart^.ColorFont;
    C.Font.Quality:= AProps.FontQuality;

    if bItalic and not bBold then
    begin
      if AProps.FontItalic_Name<>'' then
      begin
        C.Font.Name:= AProps.FontItalic_Name;
        C.Font.Size:= AProps.FontItalic_Size;
      end;
    end
    else
    if bBold and not bItalic then
    begin
      if AProps.FontBold_Name<>'' then
      begin
        C.Font.Name:= AProps.FontBold_Name;
        C.Font.Size:= AProps.FontBold_Size;
      end;
    end
    else
    if bBold and bItalic then
    begin
      if AProps.FontBoldItalic_Name<>'' then
      begin
        C.Font.Name:= AProps.FontBoldItalic_Name;
        C.Font.Size:= AProps.FontBoldItalic_Size;
      end;
    end
    else
    begin
      C.Font.Name:= AProps.FontNormal_Name;
      C.Font.Size:= AProps.FontNormal_Size;
    end;
  end;
  //
  procedure _PaintWithoutParts;
  var
    BufW: UnicodeString;
    DxPointer: PInteger;
    Flags: TATEditorTextOutFlags = [];
  begin
    if AProps.HasAsciiNoTabs and not ATEditorOptions.TextoutNeedsOffsets then
    begin
      BufW:= AText;
      DxPointer:= nil;
    end
    else
    begin
      BufW:= SRemoveHexDisplayedChars(AText);
      if AProps.FontProportional or CanvasTextOutNeedsOffsets(C, AText) then
        DxPointer:= @Dx.Data[0]
      else
        DxPointer:= nil;
      if AProps.FontProportional then
        Include(Flags, TATEditorTextOutFlag.Proportional);
    end;

    C.Brush.Style:= cTextoutBrushStyle;

    EditorTextOut(C,
      BufW,
      APosX,
      APosY+AProps.SpacingTop,
      C.Font.Size,
      C.Font.Color,
      C.Brush.Color, //not clNone, to have opaque output like before
      nil,
      DxPointer,
      Flags
      );
  end;
  //
var
  PartStr: UnicodeString;
  PartRect: TRect;
  PartOffset, PixOffset1, PixOffset2: integer;
  //
  procedure _PaintPart(APart: PATLinePart);
  var
    BufW: UnicodeString = '';
    DxPointer: PInteger = nil;
    Flags: TATEditorTextOutFlags = [];
    tick: QWord;
  begin
    if AProps.HasAsciiNoTabs and not ATEditorOptions.TextoutNeedsOffsets then
    begin
      BufW:= PartStr;
      Flags:= [TATEditorTextOutFlag.Ascii];
      if AProps.ShowFontLigatures then
        Include(Flags, TATEditorTextOutFlag.Ligatures);
      DxPointer:= nil;
    end
    else
    begin
      BufW:= SRemoveHexDisplayedChars(PartStr);
      {$ifdef LCLWin32}
      if AProps.ShowFontLigatures
        and not IsStringWithUnusualWidthChars(BufW) then //disable ligatures if unicode chars
        Include(Flags, TATEditorTextOutFlag.Ligatures);
      {$endif}

      if AProps.FontProportional or CanvasTextOutNeedsOffsets(C, PartStr) then
        DxPointer:= @Dx.Data[PartOffset]
      else
        DxPointer:= nil;
      if AProps.FontProportional then
        Include(Flags, TATEditorTextOutFlag.Proportional);
    end;

    if ATEditorOptions.DebugTiming then
      tick:= GetTickCount64;
    EditorTextOut(C,
      BufW,
      APosX+PixOffset1,
      APosY+AProps.SpacingTopEdge+AProps.SpacingTop,
      C.Font.Size,
      APart^.ColorFont,
      APart^.ColorBG,
      @PartRect,
      DxPointer,
      Flags
      );
    if ATEditorOptions.DebugTiming then
      FTickTextout+= GetTickCount64-tick;
  end;
  //
var
  NLen, NCharWidthScaled, NDeltaForItalic, iPart, i: integer;
  NLastPart: integer;
  PartPtr: PATLinePart;
  PartLen: integer;
  PrevColor: TColor;
  bPrevColorInited: boolean;
  bItalic: boolean;
begin
  NLen:= Min(Length(AText), ATEditorMaxFixedArray);
  if NLen=0 then Exit;
  NCharWidthScaled:= AProps.CharSize.XScaled;
  NDeltaForItalic:= C.Font.Size * ATEditorOptions.ItalicFontLongerInPercents div 100;

  ListInt:= Default(TATIntFixedArray);
  Dx:= Default(TATInt32FixedArray);
  FillChar(bPartsSpaces, SizeOf(bPartsSpaces), 0);

  if AProps.SuperFast or (AProps.HasAsciiNoTabs and not ATEditorOptions.TextoutNeedsOffsets) then
  begin
    ListInt.Len:= NLen;
    Dx.Len:= NLen;
    for i:= 0 to NLen-1 do
    begin
      ListInt.Data[i]:= NCharWidthScaled*(i+1) div ATEditorCharXScale;
      Dx.Data[i]:= NCharWidthScaled div ATEditorCharXScale;
    end;
  end
  else
  begin
    AProps.TabHelper.CalcCharOffsets(AProps.LineIndex, AText, ListOffsets, AProps.CharsSkipped);

    ListInt.Len:= ListOffsets.Len;
    Dx.Len:= ListOffsets.Len;

    for i:= 0 to ListOffsets.Len-1 do
      ListInt.Data[i]:= ListOffsets.Data[i] * NCharWidthScaled div 100 div ATEditorCharXScale;

    Dx.Data[0]:= ListInt.Data[0];
    for i:= 1 to ListInt.Len-1 do
      Dx.Data[i]:= ListInt.Data[i]-ListInt.Data[i-1];
  end;

  if AParts=nil then
  begin
    _PaintWithoutParts;

    if not AProps.HasAsciiNoTabs then
      DoPaintHexChars(C,
        AText,
        @Dx.Data[0],
        APosX,
        APosY,
        AProps.ColorUnprintedHexFont,
        C.Brush.Color,
        AProps.SuperFast
        );
  end
  else
  begin
    //first, process space-only parts
    PrevColor:= clRed;
    bPrevColorInited:= false;
    for iPart:= 0 to High(TATLineParts) do
    begin
      PartPtr:= @AParts^[iPart];
      PartLen:= PartPtr^.Len;
      if PartLen=0 then Break;
      PartOffset:= PartPtr^.Offset;
      if PartOffset>ListInt.Len then Break;
      if not IsStringSpaces(AText, PartOffset+1, PartLen) then Continue;
      bPartsSpaces[iPart]:= true;

      if PartOffset>0 then
        PixOffset1:= ListInt.Data[PartOffset-1]
      else
        PixOffset1:= 0;

      i:= Min(PartOffset+PartLen, ListInt.Len);
      if i>0 then
        PixOffset2:= ListInt.Data[i-1]
      else
        PixOffset2:= 0;

      PartRect:= Rect(
        APosX+PixOffset1,
        APosY,
        APosX+PixOffset2,
        APosY+AProps.CharSize.Y);

      {
      //avoid clipping previous 'italic' part
      if (iPart>0) and ((AParts^[iPart-1].FontStyles and afsFontItalic)<>0) then
        Inc(PartRect.Left, NDeltaForItalic);
      }
      if (not bPrevColorInited) or (PartPtr^.ColorBG<>PrevColor) then
      begin
        PrevColor:= PartPtr^.ColorBG;
        bPrevColorInited:= true;
        C.Brush.Color:= PrevColor;
      end;

      CanvasFillRect(C, PartRect, C.Brush.Color);
    end;

    //next, process non-space parts
    NLastPart:= 0;
    for iPart:= 0 to High(TATLineParts) do
    begin
      if bPartsSpaces[iPart] then Continue;
      PartPtr:= @AParts^[iPart];
      PartLen:= PartPtr^.Len;
      if PartLen=0 then Break;
      PartOffset:= PartPtr^.Offset;
      if PartOffset>ListInt.Len then Break;
      PartStr:= Copy(AText, PartOffset+1, PartLen);
      if PartStr='' then Break;
      NLastPart:= iPart;

      if PartOffset>0 then
        PixOffset1:= ListInt.Data[PartOffset-1]
      else
        PixOffset1:= 0;

      i:= Min(PartOffset+PartLen, ListInt.Len);
      if i>0 then
        PixOffset2:= ListInt.Data[i-1]
      else
        PixOffset2:= 0;

      _PrepareCanvasProps(PartPtr, bItalic);

      PartRect:= Rect(
        APosX+PixOffset1,
        APosY,
        APosX+PixOffset2,
        APosY+AProps.CharSize.Y);

      //increase rect to avoid clipping of italic font at line end,
      //eg comment //WWW, if theme has italic comments style,
      //with font eg "Fira Code Retina"
      if bItalic then
        Inc(PartRect.Right, NDeltaForItalic);

      C.Brush.Style:= cTextoutBrushStyle;

      _PaintPart(PartPtr);

      if not AProps.HasAsciiNoTabs then
        DoPaintHexChars(C,
          PartStr,
          @Dx.Data[PartOffset],
          APosX+PixOffset1,
          APosY+AProps.SpacingTopEdge+AProps.SpacingTop,
          AProps.ColorUnprintedHexFont,
          PartPtr^.ColorBG,
          AProps.SuperFast
          );

      _PaintAllBorders(
        PartPtr,
        PartRect.Left,
        PartRect.Top,
        PartRect.Right-1,
        PartRect.Bottom-1
        );
    end;

    //paint chars after all LineParts are painted, when too many tokens in line
    if NLastPart>=High(TATLineParts)-1 then
    begin
      PartPtr:= @AParts^[NLastPart];
      PartLen:= PartPtr^.Len;
      PartOffset:= PartPtr^.Offset;
      PartStr:= Copy(AText, PartOffset+1+PartLen, MaxInt);
      PixOffset1:= ListInt.Data[PartOffset];
      C.Font.Color:= AProps.ColorNormalFont;
      C.Font.Style:= [];
      C.Brush.Style:= cTextoutBrushStyle;

      EditorTextOut(C,
        PartStr,
        APosX+PixOffset1,
        APosY+AProps.SpacingTopEdge+AProps.SpacingTop,
        C.Font.Size,
        AProps.ColorNormalFont,
        C.Brush.Color //not clNone, to have opaque output like before
        );
    end;
  end;

  if AProps.ShowUnprinted then
    _PaintUnprintedChars;

  ATextWidth:= ListInt.Data[ListInt.Len-1];

  if AText<>'' then
    if Assigned(AProps.DrawEvent) then
    begin
      //in collecting mode the text is not painted yet, and the event handler can paint over the text,
      //so postpone the event until EditorTextOutStorage.Flush
      if C=EditorTextOutStorage.Canvas then
        EditorTextOutStorage.AddDrawEvent(
          AProps.DrawEvent,
          AProps.Editor,
          AProps.LineIndex,
          APosX,
          APosY,
          AText,
          AProps.CharSize,
          ListInt
          )
      else
        AProps.DrawEvent(
          AProps.Editor,
          C,
          AProps.LineIndex,
          APosX,
          APosY,
          AText,
          AProps.CharSize,
          ListInt
          );
    end;
end;


procedure CanvasTextOutMinimap(
  C: TBGRABitmap;
  const ARect: TRect;
  APosX, APosY: integer;
  const ACharSize: TATEditorCharSize;
  ATabSize: integer;
  constref AParts: TATLineParts;
  AColorBG: TColor;
  AColorAfter: TColor;
  const ALine: atString;
  AUsePixels: boolean
  );
{
Line is painted with ACharSize.Y=2px height, with 1px spacing between lines
}
var
  Part: PATLinePart;
  NPartIndex, NCharIndex, NSpaces, NSpaceThis: integer;
  X1, X2, Y1, Y2, Y2b: integer;
  bHasBG: boolean;
  bSpace: boolean;
  NColorBack, NColorFont, NColorFontHalf: TColor;
  rColorBack, rColorFont: TBGRAPixel;
begin
  //offset<0 means some bug on making parts!
  if AParts[0].Offset<0 then exit;

  X1:= 0;
  X2:= 0;
  Y1:= APosY;
  Y2:= Y1 + ACharSize.Y;
  Y2b:= Y1 + ACharSize.Y div 2;
  NSpaces:= 0;

  for NPartIndex:= Low(TATLineParts) to High(TATLineParts) do
  begin
    Part:= @AParts[NPartIndex];
    if Part^.Len=0 then Break; //last part
    if Part^.Offset>Length(ALine) then Break; //part out of ALine

    NColorFont:= Part^.ColorFont;
    NColorBack:= Part^.ColorBG;
    if NColorBack=clNone then
      NColorBack:= AColorBG;
    bHasBG:= NColorBack<>AColorBG;

    //clNone means that it's empty/space part (adapter must set so)
    if NColorFont=clNone then
      if bHasBG then
        NColorFont:= NColorBack
      else
        Continue;

    NColorFontHalf:= ColorBlendHalf(NColorBack, NColorFont);

    rColorBack.FromColor(NColorBack);
    rColorFont.FromColor(NColorFontHalf);

    //iterate over all chars, to check for spaces (ignore them) and Tabs (add indent for them).
    //because need to paint multiline comments/strings nicely.
    for NCharIndex:= Part^.Offset+1 to
                     Min(Part^.Offset+Part^.Len, Length(ALine)) do
    begin
      case ALine[NCharIndex] of
        ' ':
          begin
            bSpace:= true;
            NSpaceThis:= 1;
          end;
        #9:
          begin
            bSpace:= true;
            NSpaceThis:= ATabSize;
          end
        else
          begin
            bSpace:= false;
            NSpaceThis:= 1;
          end;
      end;

      X1:= APosX + ACharSize.XScaled*NSpaces div ATEditorCharXScale;
      X2:= X1 + ACharSize.XScaled*NSpaceThis div ATEditorCharXScale;

      if X1>ARect.Right then Break;
      Inc(NSpaces, NSpaceThis);

      if AUsePixels and (NSpaceThis=1) then
      begin
        if bHasBG then
          C.SetPixel(X1, Y1, rColorBack);
        if bSpace then
          C.SetPixel(X1, Y2b, rColorBack)
        else
          C.SetPixel(X1, Y2b, rColorFont);
      end
      else
      begin
        if bHasBG then
          C.FillRect(X1, Y1, X2, Y2, rColorBack);
        if not bSpace then
          C.FillRect(X1, Y2b, X2, Y2, rColorFont);
      end;
    end;
  end;

  if AColorAfter<>clNone then
  begin
    rColorBack.FromColor(AColorAfter);
    C.FillRect(X2, Y1, ARect.Right, Y2, rColorBack);
  end;
end;

initialization
  EditorTextOutStorage:= TATTextOutStorage.Create;

finalization
  FreeAndNil(EditorTextOutStorage);

end.
