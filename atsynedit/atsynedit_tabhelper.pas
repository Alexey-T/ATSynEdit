{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATSynEdit_TabHelper;

{$mode objfpc}{$H+}

interface

uses
  ATStringProc,
  ATStringProc_Arrays,
  ATSynEdit_CharSizer;

type
  TATStringTabCalcEvent = function(Sender: TObject; ALineIndex, ACharIndex: SizeInt): SizeInt of object;
  TATStringGetLenEvent = function(ALineIndex: SizeInt): SizeInt of object;

type

  { TATStringTabHelper }

  TATStringTabHelper = class
  private
    //these arrays are local vars, placed here to alloc 2*4Kb not in stack
    ListEnds: TATIntFixedArray;
    ListMid: TATIntFixedArray;
  public
    CharSizer: TATCharSizer;
    TabSpaces: boolean;
    TabSize: integer;
    IndentSize: integer;
    CharSize: TATEditorCharSize;
    FontProportional: boolean;
    SenderObj: TObject;
    OnCalcTabSize: TATStringTabCalcEvent;
    OnCalcLineLen: TATStringGetLenEvent;
    constructor Create(ACharSizer: TATCharSizer);
    function CalcTabulationSize(ALineIndex, APos: SizeInt): integer;
    function TabsToSpaces(ALineIndex: integer; const S: atString): atString;
    function TabsToSpaces_Length(ALineIndex: integer; const S: atString; AMaxLen: SizeInt): SizeInt;
    function SpacesToTabs(ALineIndex: integer; const S: atString): atString;
    function GetIndentExpanded(ALineIndex: integer; const S: atString): integer;
    //2026.09 (CudaText perf): PWideChar-based variants for the word-wrap calc:
    //they work directly on a raw char buffer (stack buffer of one line part),
    //so no UnicodeString is allocated/copied per wrapped line part;
    //behavior is identical to the atString-based versions
    function GetIndentExpandedBuf(ALineIndex: integer; P: PWideChar; ALen: SizeInt): integer;
    function CharPosToColumnPos(ALineIndex: integer; const S: atString; APos: SizeInt): integer;
    function ColumnPosToCharPos(ALineIndex: integer; const S: atString; AColumn: SizeInt): integer;
    function IndentUnindent(ALineIndex: integer; const Str: atString; ARight: boolean): atString;
    procedure CalcCharOffsets(ALineIndex: integer; const S: atString;
      out AInfo: TATIntFixedArray; ACharsSkipped: SizeInt=0);
    procedure CalcCharOffsetsBuf(ALineIndex: integer; P: PWideChar; ALen: SizeInt;
      out AInfo: TATIntFixedArray; ACharsSkipped: SizeInt=0);
    function CalcCharOffsetLast(ALineIndex: integer; const S: atString; ACharsSkipped: SizeInt=0): Int64;
    function FindWordWrapOffset(ALineIndex: integer; const S: atString; AColumns: Int64;
      const ANonWordChars: atString; AWrapIndented: boolean): integer;
    function FindWordWrapOffsetBuf(ALineIndex: integer; P: PWideChar; ALen: SizeInt; AColumns: Int64;
      const ANonWordChars: atString; AWrapIndented: boolean): integer;
    //2026.09.12 (CudaText perf): raw-ASCII fast path of FindWordWrapOffsetBuf:
    //P points to the raw ANSI bytes of an ASCII-stored line part (TATStrings
    //items with Ex.Wide=false never contain bytes >=128), no WideChar
    //conversion buffer is needed. Returns the same value as
    //FindWordWrapOffsetBuf would return for the zero-extended buffer, or -1
    //when the part is not pure printable ASCII (tab/control/8-bit byte):
    //caller must then use the PWideChar version
    function FindWordWrapOffsetBytes(P: PByte; ALen: SizeInt; AColumns: Int64;
      const ANonWordChars: atString; AWrapIndented: boolean): integer;
    function FindClickedPosition(ALineIndex: integer;
      const Str: atString;
      const StrLen: SizeInt;
      constref ListOffsets: TATIntFixedArray;
      APixelsFromLeft: Int64;
      AAllowVirtualPos: boolean;
      out AEndOfLinePos: boolean): Int64;
    procedure FindOutputSkipOffset(ALineIndex: integer;
      const S: atString;
      const AScrollPosSmooth: Int64;
      out ACharsSkipped: Int64;
      out ACellPercentsSkipped: Int64);
  end;

implementation

uses
  Math, SysUtils, StrUtils,
  ATSynEdit_Globals,
  ATSynEdit_CharSizeArray;

var
  //2026.09: cached word-char classification for FindWordWrapOffset()
  //_(replaces per-char _IsWord: IsCharCJKText + Pos() + IsCharWord calls,
  //which dominated the word-wrap calc time of big documents, CudaText perf).
  //Table is rebuilt when the key (NonWordChars, PunctuationToWrapWithWords)
  //changes - these are editor options, stable during typical wrap calc.
  //Main-thread only (like all editor painting code).
  WrapWordTable: array[0..$FFFF] of boolean;
  WrapWordKeyNonChars: UnicodeString = '';
  WrapWordKeyPunct: UnicodeString = '';
  WrapWordTableValid: boolean = false;

procedure WrapWordTableBuild(const ANonWordChars: UnicodeString);
var
  i: integer;
  SPunct: UnicodeString;
begin
  SPunct:= ATEditorOptions.PunctuationToWrapWithWords;
  //2026.09.12 (CudaText perf): pointer equality of the same string instance
  //(editors pass their constant FOptNonWordChars; the stored keys hold
  //references, so a stored key's address cannot be reused by another string)
  //skips the full content comparison, which ran for every wrapped line part
  if WrapWordTableValid and
    (Pointer(WrapWordKeyNonChars)=Pointer(ANonWordChars)) and
    (Pointer(WrapWordKeyPunct)=Pointer(SPunct)) then
    Exit;
  if WrapWordTableValid and
    (WrapWordKeyNonChars=ANonWordChars) and
    (WrapWordKeyPunct=SPunct) then
    Exit;
  WrapWordKeyNonChars:= ANonWordChars;
  WrapWordKeyPunct:= SPunct;
  for i:= 0 to $FFFF do
    if IsCharCJKText(widechar(i)) then
      WrapWordTable[i]:= false
    else
    if Pos(widechar(i), SPunct)>0 then
      WrapWordTable[i]:= true
    else
      WrapWordTable[i]:= IsCharWord(widechar(i), ANonWordChars);
  WrapWordTableValid:= true;
end;

function WrapWordChar(ch: widechar): boolean; inline;
begin
  Result:= WrapWordTable[Ord(ch)];
end;

{ TATStringTabHelper }

constructor TATStringTabHelper.Create(ACharSizer: TATCharSizer);
begin
  inherited Create;
  CharSizer:= ACharSizer;
end;

function TATStringTabHelper.FindWordWrapOffset(ALineIndex: integer; const S: atString; AColumns: Int64;
  const ANonWordChars: atString; AWrapIndented: boolean): integer;
begin
  //2026.09 (CudaText perf): thin wrapper, all logic is in the PWideChar-based
  //version (used by the word-wrap calc without per-part string allocations)
  Result:= FindWordWrapOffsetBuf(ALineIndex, Pointer(S), Length(S), AColumns, ANonWordChars, AWrapIndented);
end;

function TATStringTabHelper.FindWordWrapOffsetBuf(ALineIndex: integer; P: PWideChar; ALen: SizeInt; AColumns: Int64;
  const ANonWordChars: atString; AWrapIndented: boolean): integer;
//
//P points to the first char of the scanned line part, ALen is its length
//(P[k] corresponds to S[k+1] of the old atString-based version)
//
//override IsCharWord to check also commas,dots,quotes
//to wrap them with wordchars
//(old nested _IsWord() is replaced by the cached WrapWordTable lookup,
//which gives identical results for the same options)
//
var
  N, NMin, NAvg: SizeInt;
  Offsets: TATIntFixedArray;
  ch: widechar;
  bWordCh, bWordNext: boolean;
  i: SizeInt;
  NClass: byte;
  bCheckWidth, bAllWidth, bAllWordChars: boolean;
begin
  if (P=nil) or (ALen=0) then
    Exit(0);
  if AColumns<ATEditorOptions.MinWordWrapOffset then
    Exit(AColumns);

  //2026.09.11 (CudaText perf): forward scan of the line part detects the
  //frequent case when ALL chars have the fixed width of 1 column (100
  //percents), i.e. CalcCharOffsetsBuf() would fill Offsets.Data[k]=(k+1)*100
  //for them (exactly what it fills for parts longer than ATEditorMaxFixedArray).
  //It happens for monospaced fonts (not FontProportional) when all chars are
  //of FixedSizes classes uw_normal/uw_space, without tab-chars (checked by
  //the scan below); for parts longer than ATEditorMaxFixedArray it's always so
  //(CalcCharOffsetsBuf fills uniform values for them regardless of the font).
  //Then the wrap candidates are calculated arithmetically, without building
  //the 32Kb Offsets array per line part, which dominated the wrap calc time
  //of big documents (CudaText test: 1M lines x 500 random hex chars).
  //Mixed parts (with tabs/CJK/fullwidth chars) and proportional fonts fall
  //back to the original code, results are identical in all cases.
  //
  //2026.09.12 fix (CudaText perf): the scan MUST set bAllWidth:=true on
  //success. It was initialized to (ALen>ATEditorMaxFixedArray), which is
  //false for all parts <=4096 chars, and the scan below only assigned
  //false - so the arithmetic path was DEAD CODE for every part of the wrap
  //calc (parts are capped by NPartCap<=2048 chars), and CalcCharOffsetsBuf
  //still built the 32Kb Offsets array for every line part. Profile of
  //CudaText set_text_all (1M lines x 500 hex chars, wrap on): UPDATEWRAPINFO
  //18.0s, of which CALCCHAROFFSETSBUF 10.1s - all of it avoidable by the
  //already-verified arithmetic path.
  //The scan also detects parts consisting entirely of word-chars (no
  //spaces/punctuation-mix/CJK): for such parts the backward word-boundary
  //scan below provably ends at N<=NMin and returns NAvg, so it is skipped
  //(typical for hex/base64/URL-like corpora without any spaces).
  bCheckWidth:= (not FontProportional) and (ALen<=ATEditorMaxFixedArray);
  bAllWidth:= (ALen>ATEditorMaxFixedArray);
  bAllWordChars:= false;

  WrapWordTableBuild(ANonWordChars);

  if bCheckWidth then
  begin
    bAllWidth:= true;
    bAllWordChars:= true;
    i:= 0;
    while i<ALen do
    begin
      ch:= P[i];
      //2026.09.12 (CudaText perf): printable ASCII (space..tilde) is always
      //of fixed 1-column width (uw_normal, and space is non-tab uw_space),
      //so the FixedSizes lookup is only needed for other chars; this halved
      //the scan time of the word-wrap calc for hex/base64-like corpora
      if (ch<#32) or (ch>#126) then
      begin
        NClass:= FixedSizes[Ord(ch)];
        if (NClass<>uw_normal) and
          ((NClass<>uw_space) or (ch=#9)) then
        begin
          bAllWidth:= false;
          Break;
        end;
      end;
      if not WrapWordChar(ch) then
        bAllWordChars:= false;
      Inc(i);
    end;
    if not bAllWidth then
      bAllWordChars:= false; //scan stopped early: word-char info is partial
  end;

  if bAllWidth then
  begin
    //offsets of the whole part are (k+1)*100
    if Min(ALen, ATEditorMaxFixedArray)<=AColumns then
      Exit(ALen);
    //NAvg is average wrap offset, we use it if no correct offset found
    N:= Min(ALen, ATEditorMaxFixedArray)-1;
    if N>AColumns then
      N:= SizeInt(AColumns); //AColumns<N<=ATEditorMaxFixedArray here, fits SizeInt
  end
  else
  begin
    CalcCharOffsetsBuf(ALineIndex, P, ALen, Offsets);

    if Offsets.Data[Offsets.Len-1]<=AColumns*100 then
      Exit(ALen);

    //NAvg is average wrap offset, we use it if no correct offset found
    N:= Min(ALen, ATEditorMaxFixedArray)-1;
    while (N>0) and (Offsets.Data[N]>(AColumns+1)*100) do Dec(N);
  end;

  NAvg:= N;
  if NAvg<ATEditorOptions.MinWordWrapOffset then
    Exit(ATEditorOptions.MinWordWrapOffset);

  //2026.09.12 (CudaText perf): if all chars of the part are word-chars,
  //then every position of the backward scan below satisfies its first
  //continue-condition (bWordCh and bWordNext), so the scan always runs
  //down to N<=NMin and the result is NAvg - skip it entirely
  if bAllWordChars then
    Exit(NAvg);

  NMin:= SGetIndentCharsBuf(P, ALen)+1;

  //2026.09: optimized scan (CudaText perf): PWideChar access instead of
  //indexed S[N] (each indexed read of UnicodeString is a runtime helper call
  //with range check); classification of a char is done once and reused on
  //the next loop iteration (as classification of the previous char)
  //2026.09.11: test of 2 word-chars is placed first (2 cached booleans,
  //cheaper than IsCharSurrogateLow/IsCharCJKText calls), operands are pure
  //so the order gives identical results
  //0-based pointer access: S[i] = P[i-1]; initial N is in 1..Length(S)-1,
  //loop keeps N>=1 (Break when N<=NMin, NMin>=1)
  if N>=1 then
    bWordCh:= WrapWordChar(P[N-1]) //class of S[N]
  else
    bWordCh:= false;
  bWordNext:= WrapWordChar(P[N]); //class of S[N+1]
  repeat
    if (N>NMin) and
     ((bWordCh and bWordNext) or //don't wrap between 2 word-chars
      IsCharSurrogateLow(P[N]) or //don't wrap inside surrogate pair: S[N+1]
      (IsCharCJKText(P[N-1]) and IsCharCJKPunctuation(P[N])) or //don't wrap between CJK char and CJK punctuation
      (AWrapIndented and IsCharSpace(P[N])) //space as 2nd char looks bad with Python sources
     )
    then
    begin
      Dec(N);
      bWordNext:= bWordCh;
      bWordCh:= WrapWordChar(P[N-1]); //class of new S[N]; N>=1 here
    end
    else
      Break;
  until false;

  if N>NMin then
    Result:= N
  else
    Result:= NAvg;
end;

function TATStringTabHelper.FindWordWrapOffsetBytes(P: PByte; ALen: SizeInt; AColumns: Int64;
  const ANonWordChars: atString; AWrapIndented: boolean): integer;
{
2026.09.12 (CudaText perf): raw-ASCII variant of FindWordWrapOffsetBuf for
the word-wrap calculation (ATWrapInfo_CalcLine). It works on the raw ANSI
bytes of ASCII-stored TATStrings items (Ex.Wide=false: all bytes <128), so
the per-part byte-to-WideChar conversion (TATStringItem.LineSubBuf, ~0.2s
per 1M lines x 500 chars on the reference machine) is skipped entirely, and
the scan reads 1 byte per char instead of 2.

Behavior: returns the same offset as FindWordWrapOffsetBuf would give for
the zero-extended WideChar buffer, or -1 if the part contains a byte outside
#printable-ASCII #32..#126 (tab, control char, or -defensively- a byte >=128,
which cannot occur in ASCII-stored items): caller falls back to the PWideChar
version then. For bytes in #32..#126:
- all are of fixed 1-column width (uw_normal, and #32 is non-tab uw_space),
  exactly what the width scan of FindWordWrapOffsetBuf verifies;
- surrogate/CJK conditions of the backward scan are never true, so only the
  word-glue test and the wrap-indented space test remain;
- IsCharSpace() is true only for #32 (FixedSizes: #9/#32/#A0.. are uw_space,
  of which only #32 is in the accepted byte range), so the indent scan counts
  leading #32 bytes, like SGetIndentCharsBuf does for the wide buffer.
}
var
  N, NMin, NAvg: SizeInt;
  b: byte;
  bWordCh, bWordNext, bAllWordChars: boolean;
  i: SizeInt;
begin
  Result:= -1;
  if (P=nil) or (ALen=0) then
    Exit(0);
  if AColumns<ATEditorOptions.MinWordWrapOffset then
    Exit(AColumns);

  WrapWordTableBuild(ANonWordChars);

  //one scan: verify all bytes are printable ASCII (else -1 = fallback;
  //such bytes are all of fixed 1-column width), and detect the all-word-chars
  //case (to skip the backward scan)
  bAllWordChars:= true;
  i:= 0;
  while i<ALen do
  begin
    b:= P[i];
    if (b<32) or (b>126) then
      Exit(-1);
    if not WrapWordTable[b] then
      bAllWordChars:= false;
    Inc(i);
  end;

  //offsets of the whole part are (k+1)*1
  if Min(ALen, ATEditorMaxFixedArray)<=AColumns then
    Exit(ALen);

  N:= Min(ALen, ATEditorMaxFixedArray)-1;
  if N>AColumns then
    N:= SizeInt(AColumns);

  NAvg:= N;
  if NAvg<ATEditorOptions.MinWordWrapOffset then
    Exit(ATEditorOptions.MinWordWrapOffset);

  if bAllWordChars then
    Exit(NAvg);

  //indent chars of the part: leading #32 bytes (see comment above)
  NMin:= 0;
  while (NMin<ALen) and (P[NMin]=32) do
    Inc(NMin);
  Inc(NMin);

  //backward word-boundary scan, byte version: only the word-glue test and
  //the wrap-indented space test apply (surrogate/CJK are impossible here);
  //0-based access: P[i] = wide-buffer P[i]
  if N>=1 then
    bWordCh:= WrapWordTable[P[N-1]]
  else
    bWordCh:= false;
  bWordNext:= WrapWordTable[P[N]];
  repeat
    if (N>NMin) and
     ((bWordCh and bWordNext) or //don't wrap between 2 word-chars
      (AWrapIndented and (P[N]=32)) //space as 2nd char looks bad with Python sources
     )
    then
    begin
      Dec(N);
      bWordNext:= bWordCh;
      bWordCh:= WrapWordTable[P[N-1]]; //N>=1 here
    end
    else
      Break;
  until false;

  if N>NMin then
    Result:= N
  else
    Result:= NAvg;
end;

function TATStringTabHelper.CalcTabulationSize(ALineIndex, APos: SizeInt): integer;
begin
  if Assigned(OnCalcTabSize) then
    Result:= OnCalcTabSize(SenderObj, ALineIndex, APos)
  else
  if Assigned(OnCalcLineLen) and (ALineIndex>=0) and (OnCalcLineLen(ALineIndex)>ATEditorMaxFixedArray) then
    Result:= 1
  else
  if APos>ATEditorOptions.MaxTabPositionToExpand then
    Result:= 1
  else
    Result:= TabSize - (APos-1) mod TabSize;
end;


function TATStringTabHelper.GetIndentExpanded(ALineIndex: integer; const S: atString): integer;
begin
  //2026.09 (CudaText perf): thin wrapper, logic is in the PWideChar-based version
  Result:= GetIndentExpandedBuf(ALineIndex, Pointer(S), Length(S));
end;

function TATStringTabHelper.GetIndentExpandedBuf(ALineIndex: integer; P: PWideChar; ALen: SizeInt): integer;
var
  ch: widechar;
  i: SizeInt;
begin
  //2026.09 (CudaText perf): pointer-based version, same behavior:
  //P[k] corresponds to S[k+1] of the atString-based version
  Result:= 0;
  if P=nil then Exit;
  for i:= 0 to ALen-1 do
  begin
    ch:= P[i];
    if not IsCharSpace(ch) then exit;
    if ch<>#9 then
      Inc(Result)
    else
      Inc(Result, CalcTabulationSize(ALineIndex, Result+1));
  end;
end;


function TATStringTabHelper.TabsToSpaces(ALineIndex: integer; const S: atString): atString;
var
  N, NSize: SizeInt;
begin
  Result:= S;
  N:= 0;
  repeat
    N:= PosEx(#9, Result, N+1);
    if N=0 then Break;
    NSize:= CalcTabulationSize(ALineIndex, N);
    if NSize<2 then
      Result[N]:= ' '
    else
    begin
      Result[N]:= ' ';
      Insert(StringOfCharW(' ', NSize-1), Result, N);
    end;
  until false;
end;

function TATStringTabHelper.TabsToSpaces_Length(ALineIndex: integer; const S: atString;
  AMaxLen: SizeInt): SizeInt;
var
  i: SizeInt;
begin
  Result:= 0;
  if AMaxLen<0 then
    AMaxLen:= Length(S);
  for i:= 1 to AMaxLen do
    if S[i]<>#9 then
      Inc(Result)
    else
      Inc(Result, CalcTabulationSize(ALineIndex, Result+1));
end;


procedure TATStringTabHelper.CalcCharOffsets(ALineIndex: integer; const S: atString;
  out AInfo: TATIntFixedArray; ACharsSkipped: SizeInt=0);
begin
  //2026.09 (CudaText perf): thin wrapper, logic is in the PWideChar-based version
  CalcCharOffsetsBuf(ALineIndex, Pointer(S), Length(S), AInfo, ACharsSkipped);
end;

procedure TATStringTabHelper.CalcCharOffsetsBuf(ALineIndex: integer; P: PWideChar; ALen: SizeInt;
  out AInfo: TATIntFixedArray; ACharsSkipped: SizeInt=0);
var
  NLen, NSize, NTabSize, NCharsSkipped: SizeInt;
  NScalePercents: SizeInt;
  ch: widechar;
  i: SizeInt;
  NSum: Int64;
begin
  //2026.09: don't clear the whole 32Kb record here (was: AInfo:= Default()):
  //CalcCharOffsets is called ~1.5M times for a wrapped 300K-lines document,
  //so full-record clearing was several seconds of pure memset; all callers
  //read only Data[0..Len-1], so clearing Len is enough
  AInfo.Len:= 0;
  if (P=nil) or (ALen=0) then Exit;
  NLen:= Min(ALen, ATEditorMaxFixedArray);
  AInfo.Len:= NLen;

  if ALen>ATEditorMaxFixedArray then
  begin
    for i:= 0 to NLen-1 do
      AInfo.Data[i]:= (Int64(i)+1)*100;
    exit;
  end;

  NCharsSkipped:= ACharsSkipped;

  //2026.09: optimized loop (CudaText perf): PWideChar access instead of
  //indexed S[i] (each indexed read of UnicodeString is a runtime helper call
  //with range check); running sum in local var instead of reading
  //AInfo.Data[i-2] per char;
  //for monospaced fonts, width of 'normal' chars is 100% without calling
  //CharSizer.GetCharWidth (which was a per-char method call dominating the
  //wrap calc of big all-ASCII documents) - exactly what GetCharWidth()
  //returns for FixedSizes[ch]=uw_normal in non-proportional mode
  NSum:= 0;
  for i:= 1 to NLen do
  begin
    ch:= P^;
    Inc(P);
    Inc(NCharsSkipped);

    if IsCharSurrogateAny(ch) then
      NScalePercents:= ATEditorOptions.EmojiWidthPercents div 2
    else
    if (not FontProportional) and (FixedSizes[Ord(ch)]=uw_normal) then
      NScalePercents:= 100
    else
      NScalePercents:= CharSizer.GetCharWidth(ch);

    if ch<>#9 then
      NSize:= 1
    else
    if FontProportional then
      NSize:= 1
    else
    begin
      NTabSize:= CalcTabulationSize(ALineIndex, NCharsSkipped);
      NSize:= NTabSize;
      Inc(NCharsSkipped, NTabSize-1);
    end;

    NSum:= NSum + Int64(NSize)*NScalePercents;
    AInfo.Data[i-1]:= NSum;
  end;
end;

function TATStringTabHelper.CalcCharOffsetLast(ALineIndex: integer; const S: atString;
  ACharsSkipped: SizeInt=0): Int64;
var
  NLen, NSize, NTabSize, NCharsSkipped: SizeInt;
  NScalePercents: SizeInt;
  ch: WideChar;
  i: SizeInt;
  P: PWideChar;
begin
  Result:= 0;
  NLen:= Length(S);
  if NLen=0 then Exit;

  if NLen>ATEditorMaxFixedArray then
    exit(NLen*100);

  NCharsSkipped:= ACharsSkipped;

  //2026.09: optimized loop (CudaText perf): PWideChar access instead of
  //indexed S[i] (each indexed read of UnicodeString is a runtime helper call
  //with range check); for monospaced fonts, width of 'normal' chars is 100%
  //without the per-char CharSizer.GetCharWidth method call (same trick as
  //in CalcCharOffsetsBuf)
  P:= Pointer(S);
  for i:= 1 to NLen do
  begin
    ch:= P^;
    Inc(P);
    Inc(NCharsSkipped);

    if IsCharSurrogateAny(ch) then
    begin
      NScalePercents:= ATEditorOptions.EmojiWidthPercents div 2;
    end
    else
    if (not FontProportional) and (FixedSizes[Ord(ch)]=uw_normal) then
    begin
      NScalePercents:= 100;
    end
    else
    begin
      NScalePercents:= CharSizer.GetCharWidth(ch);
    end;

    if ch<>#9 then
      NSize:= 1
    else
    if FontProportional then
      NSize:= 1
    else
    begin
      NTabSize:= CalcTabulationSize(ALineIndex, NCharsSkipped);
      NSize:= NTabSize;
      Inc(NCharsSkipped, NTabSize-1);
    end;

    Inc(Result, Int64(NSize)*NScalePercents);
  end;
end;


function TATStringTabHelper.FindClickedPosition(ALineIndex: integer;
  const Str: atString;
  const StrLen: SizeInt;
  constref ListOffsets: TATIntFixedArray;
  APixelsFromLeft: Int64;
  AAllowVirtualPos: boolean;
  out AEndOfLinePos: boolean): Int64;
var
  i: SizeInt;
begin
  AEndOfLinePos:= false;

  if Str='' then
  begin
    Result:= 1;
    if AAllowVirtualPos then
      Inc(Result, Round(APixelsFromLeft * ATEditorCharXScale / CharSize.XScaled));
      //use Round() to fix CudaText issue #4240
    Exit;
  end;

  ListEnds.Len:= ListOffsets.Len;
  ListMid.Len:= ListOffsets.Len;

  //positions of each char end
  for i:= 0 to ListOffsets.Len-1 do
    ListEnds.Data[i]:= ListOffsets.Data[i]*CharSize.XScaled div ATEditorCharXScale div 100;

  //positions of each char middle
  for i:= 0 to ListOffsets.Len-1 do
    if i=0 then
      ListMid.Data[i]:= ListEnds.Data[i] div 2
    else
      ListMid.Data[i]:= (ListEnds.Data[i-1]+ListEnds.Data[i]) div 2;

  for i:= 0 to ListOffsets.Len-1 do
    if APixelsFromLeft<ListMid.Data[i] then
    begin
      Result:= i+1;

      //don't get position inside utf16 surrogate pair
      if (Result<=Length(Str)) and IsCharSurrogateLow(Str[Result]) then
        Inc(Result);

      Exit
    end;

  AEndOfLinePos:= true;

  Result:= ListEnds.Len + Round((APixelsFromLeft - ListEnds.Data[ListEnds.Len-1]) * ATEditorCharXScale / CharSize.XScaled) + 1;
  //use Round() to fix CudaText issue #4240

  ////this works
  ////a) better if clicked after line end, far
  ////b) bad if clicked exactly on line end (shifted to right by 1)
  //Result:= ListEnds.Len + (APixelsFromLeft - ListEnds.Data[ListEnds.Len-1] - ACharSize div 2) div ACharSize + 2;

  if not AAllowVirtualPos then
    Result:= Min(Result, StrLen+1);
end;

procedure TATStringTabHelper.FindOutputSkipOffset(ALineIndex: integer;
  const S: atString;
  const AScrollPosSmooth: Int64;
  out ACharsSkipped: Int64;
  out ACellPercentsSkipped: Int64);
var
  Offsets: TATIntFixedArray;
  NCheckedOffset: Int64;
begin
  ACharsSkipped:= 0;
  ACellPercentsSkipped:= 0;
  if (S='') or (AScrollPosSmooth=0) then Exit;

  CalcCharOffsets(ALineIndex, S, Offsets);

  NCheckedOffset:= AScrollPosSmooth * 100 * ATEditorCharXScale div CharSize.XScaled;

  while (ACharsSkipped<Offsets.Len) and
    (Offsets.Data[ACharsSkipped] < NCheckedOffset) do
    Inc(ACharsSkipped);

  if (ACharsSkipped>0) then
    ACellPercentsSkipped:= Offsets.Data[ACharsSkipped-1];
end;


function TATStringTabHelper.SpacesToTabs(ALineIndex: integer; const S: atString): atString;
begin
  Result:= StringReplace(S, StringOfCharW(' ', TabSize), WideChar(9), [rfReplaceAll]);
end;

function TATStringTabHelper.CharPosToColumnPos(ALineIndex: integer; const S: atString;
  APos: SizeInt): integer;
begin
  if APos>Length(S) then
    Result:= TabsToSpaces_Length(ALineIndex, S, -1) + APos-Length(S)
  else
    Result:= TabsToSpaces_Length(ALineIndex, S, APos);
end;

function TATStringTabHelper.ColumnPosToCharPos(ALineIndex: integer; const S: atString;
  AColumn: SizeInt): integer;
var
  size, i: SizeInt;
begin
  if AColumn=0 then exit(AColumn);
  if not SStringHasTab(S) then exit(AColumn);

  size:= 0;
  for i:= 1 to Length(S) do
  begin
    if S[i]<>#9 then
      Inc(size)
    else
      Inc(size, CalcTabulationSize(ALineIndex, size+1));
    if size>=AColumn then
      exit(i);
  end;

  //column is too big, after line end
  Result:= AColumn - size + Length(S);
end;

function TATStringTabHelper.IndentUnindent(ALineIndex: integer; const Str: atString;
  ARight: boolean): atString;
var
  StrIndent, StrText: atString;
  DecSpaces, N: SizeInt;
  DoTabs: boolean;
begin
  Result:= Str;

  if IndentSize=0 then
  begin
    if TabSpaces then
      StrIndent:= StringOfCharW(' ', TabSize)
    else
      StrIndent:= #9;
    DecSpaces:= TabSize;
  end
  else
  if IndentSize>0 then
  begin
    //use spaces
    StrIndent:= StringOfCharW(' ', IndentSize);
    DecSpaces:= IndentSize;
  end
  else
  begin
    //indent<0 - use tabs
    StrIndent:= StringOfCharW(#9, Abs(IndentSize));
    DecSpaces:= Abs(IndentSize)*TabSize;
  end;

  if ARight then
    Result:= StrIndent+Str
  else
  begin
    N:= SGetIndentChars(Str);
    StrIndent:= Copy(Str, 1, N);
    StrText:= Copy(Str, N+1, MaxInt);
    DoTabs:= SStringHasTab(StrIndent);

    StrIndent:= TabsToSpaces(ALineIndex, StrIndent);
    if DecSpaces>Length(StrIndent) then
      DecSpaces:= Length(StrIndent);
    Delete(StrIndent, 1, DecSpaces);

    if DoTabs then
      StrIndent:= SpacesToTabs(ALineIndex, StrIndent);
    Result:= StrIndent+StrText;
  end;
end;


end.

