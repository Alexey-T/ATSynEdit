{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATStringProc;

{$mode objfpc}{$H+}
{$codepage utf8}
{$ScopedEnums on}
{$ModeSwitch advancedrecords}

interface

uses
  Classes, SysUtils, StrUtils,
  LCLType, LCLIntf, Clipbrd,
  ATSynEdit_Globals,
  ATSynEdit_UnicodeData,
  ATSynEdit_RegExpr,
  ATSynEdit_CharSizer;

type
  atString = UnicodeString;
  atChar = WideChar;
  PatChar = PWideChar;

type

  { TATPoint }

  TATPoint = record
    X, Y: Int64;
    class operator =(const A, B: TATPoint): boolean;
  end;

type
  TATEditorCharSize = record
    //XScaled is the average-char-width (usually of 'N'),
    //multiplied by ATEditorCharXScale and truncated.
    //on Win32/Gtk2, XScaled is multiple of ATEditorCharXScale; but not on Qt5/macOS.
    //macOS has actually floating-number font width, e.g. 7.801 pixels of a single char in monospaced fonts
    //(all ASCII chars have the same width, it was tested on macOS).
    XScaled: Int64;
    //XSpacePercents is the width of space-char in percents (of average-char-width).
    //if FontProportional=False, it is 100; otherwise it's different.
    XSpacePercents: Int64;
    //line height.
    //macOS height is still an integer number.
    Y: Int64;
  end;

type
  TATLineChangeKind = (
    Edited,
    Added,
    Deleted,
    DeletedAll
    );

type
  TATSimpleRange = record NFrom, NTo: integer; end;
  TATSimpleRangeArray = array of TATSimpleRange;

function ATPoint(const X, Y: Int64): TATPoint;
function ATPointInRect(const Rect: TRect; const P: TATPoint): boolean;

function IsStringWithUnicode(const S: string): boolean; inline;
function IsStringWithUnicode(const S: UnicodeString): boolean; inline;

function SCharUpper(ch: WideChar): WideChar; inline;
function SCharLower(ch: WideChar): WideChar; inline;

function SConvertCaseToTitle(const S, SNonWordChars: UnicodeString): UnicodeString;
function SConvertCaseToInverted(const S: UnicodeString): UnicodeString;
function SConvertCaseToSentence(const S, SNonWordChars: UnicodeString): UnicodeString;
function SConvertCaseToUpper(const S: UnicodeString): UnicodeString;
function SConvertCaseToLower(const S: UnicodeString): UnicodeString;

function StringOfCharW(ch: WideChar; Len: SizeInt): UnicodeString;

{$Z1}
type
  TATLineEnds = (None, Windows, Unix, Mac);

  TATLineState = (None, Changed, Added, Saved);

const
  cLineEndOsDefault = {$ifdef windows} TATLineEnds.Windows {$else} TATLineEnds.Unix {$endif};
  cLineEndLength: array[TATLineEnds] of integer = (0, 2, 1, 1);

const
  BoolToPlusMinusOne: array[boolean] of integer = (-1, 1);

type
  TATStringTabCalcEvent = function(Sender: TObject; ALineIndex, ACharIndex: SizeInt): SizeInt of object;
  TATStringGetLenEvent = function(ALineIndex: SizeInt): SizeInt of object;

function IsCharEol(ch: widechar): boolean; inline;
function IsCharEol(ch: char): boolean; inline;
function IsCharWord(ch: widechar; const ANonWordChars: UnicodeString): boolean;
function IsCharWordA(ch: char): boolean; inline;
function IsCharWordInIdentifier(ch: widechar): boolean;
function IsCharDigit(ch: widechar): boolean; inline;
function IsCharDigit(ch: char): boolean; inline;
function IsCharSpace(ch: widechar): boolean; inline;
function IsCharSpace(ch: char): boolean; inline;
function IsCharSymbol(ch: widechar): boolean;
function IsCharHexDigit(ch: widechar): boolean; inline;
function IsCharHexDigit(ch: char): boolean; inline;
function IsCharSurrogateAny(ch: widechar): boolean; inline;
function IsCharSurrogateHigh(ch: widechar): boolean; inline;
function IsCharSurrogateLow(ch: widechar): boolean; inline;
function IsCharCJKText(ch: widechar): boolean; inline;
function IsCharCJKPunctuation(ch: widechar): boolean; inline;

function IsStringSpaces(const S: atString): boolean; inline;
function IsStringSpaces(const S: atString; AFrom, ALen: SizeInt): boolean;

function HexDigitToInt(ch: char): integer;
function SBeginsWith(const S, SubStr: UnicodeString): boolean;
function SBeginsWith(const S, SubStr: string): boolean;
function SBeginsWith(const S: UnicodeString; ch: WideChar): boolean; inline;
function SBeginsWith(const S: string; ch: char): boolean; inline;
function SEndsWith(const S, SubStr: UnicodeString): boolean;
function SEndsWith(const S, SubStr: string): boolean;
function SEndsWith(const S: UnicodeString; ch: WideChar): boolean; inline;
function SEndsWith(const S: string; ch: char): boolean; inline;
function SEndsWithEol(const S: string): boolean; inline;
function SEndsWithEol(const S: atString): boolean; inline;

function STrimAll(const S: UnicodeString): UnicodeString;
function STrimLeft(const S: UnicodeString): UnicodeString;
function STrimRight(const S: UnicodeString): UnicodeString;

function SGetIndentChars(const S: string): SizeInt;
function SGetIndentChars(const S: atString): SizeInt;
function SGetIndentCharsToOpeningBracket(const S: atString): SizeInt;
function SGetTrailingSpaceChars(const S: atString): SizeInt;
function SGetNonSpaceLength(const S: atString): SizeInt;

function SStringHasEol(const S: atString): boolean; inline;
function SStringHasEol(const S: string): boolean; inline;
function SStringHasTab(const S: atString): boolean; inline;
function SStringHasTab(const S: string): boolean; inline;
//function SStringHasAsciiAndNoTabs(const S: atString): boolean;
//function SStringHasAsciiAndNoTabs(const S: string): boolean;
function SStringHasCharsBadForLigatures(const S: UnicodeString): boolean;

function STrimNewlineChars(const S: UnicodeString): UnicodeString;
function SRemoveNewlineChars(const S: UnicodeString): UnicodeString;

function SGetItem(var S: string; const ch: Char = ','): string;
procedure SSwapEndianWide(var S: UnicodeString);
procedure SSwapEndianUCS4(var S: UCS4String); inline;
procedure SAddStringToHistory(const S: string; List: TStrings; MaxItems: integer);

procedure TrimStringList(L: TStringList); inline;

procedure SDeleteFrom(var s: string; const SFrom: string); inline;
procedure SDeleteFrom(var s: UnicodeString; const SFrom: UnicodeString); inline;
procedure SDeleteFromEol(var S: string);
procedure SDeleteFromEol(var S: UnicodeString);

procedure SClipboardCopy(AText: string; AClipboardObj: TClipboard=nil);
function SFindCharCount(const S: string; ch: char): SizeInt;
function SFindCharCount(const S: UnicodeString; ch: WideChar): SizeInt;
function SFindRegexMatch(const Subject, Regex: UnicodeString; out MatchPos, MatchLen: SizeInt): boolean;
function SFindRegexMatch(const Subject, Regex: UnicodeString; GroupIndex: integer; ModS, ModI, ModM: boolean): UnicodeString;
function SCountTextOccurrences(const SubStr, Str: UnicodeString): SizeInt;
function SCountTextLines(const Str, StrBreak: UnicodeString): SizeInt;
procedure SSplitByChar(const S: string; Sep: char; out S1, S2: string);
procedure SDeleteAndInsert(var AStr: UnicodeString; AFromPos, ACount: SizeInt; const AReplace: UnicodeString);
procedure SDeleteHtmlTags(var S: string);
procedure SFixGreekTextAfterCaseConversion(var S: UnicodeString; ALastCharIsWordEdge: boolean);
procedure SCompressRepeatingSpacesAndEols(var S: string);

function SCalcHashQword(const S: string): QWord;

type
  TATSetOfByte = set of byte;

function SUnescapePercentEncodedString(const S: string; const AEncodableChars: TATSetOfByte): string;
function SGetIndentCharsBuf(P: PatChar; ALen: SizeInt): SizeInt; inline;


implementation

uses
  Dialogs, Math,
  ATSynEdit_CharSizeArray;

function ATPoint(const X, Y: Int64): TATPoint;
begin
  Result.X:= X;
  Result.Y:= Y;
end;

function ATPointInRect(const Rect: TRect; const P: TATPoint): boolean;
begin
  Result:= (p.y>=Rect.Top) and
           (p.y<Rect.Bottom) and
           (p.x>=Rect.Left) and
           (p.x<Rect.Right);
end;

function IsCharEol(ch: widechar): boolean;
begin
  Result:= (ch=#10) or (ch=#13);
end;

function IsCharEol(ch: char): boolean;
begin
  Result:= (ch=#10) or (ch=#13);
end;

function IsCharWord(ch: widechar; const ANonWordChars: UnicodeString): boolean;
begin
  //to make '_' non-word char, specify it as _first_ in ANonWordChars
  if ch='_' then
    exit( (ANonWordChars='') or (ANonWordChars[1]<>'_') );

  //if it's unicode letter, return true, ignore option string
  //if it's not letter, check for option (maybe char '$' is present there for PHP lexer)
  // bit 7 in value: is word char
  Result := CharCategoryArray[Ord(ch)] and 128 <> 0;
  if not Result then
  begin
    if Ord(ch)<=32 then
      exit(false);

    if IsCharUnicodeSpace(ch) then
      exit(false);

    if Pos(ch, ANonWordChars)=0 then
      exit(true);
  end;
end;

function IsCharWordA(ch: char): boolean;
begin
  // bit 7 in value: is word char
  Result := CharCategoryArray[Ord(ch)] and 128 <> 0;
end;


function IsCharWordInIdentifier(ch: widechar): boolean;
begin
  if Ord(ch)>Ord('z') then
    exit(false);
  case ch of
    '0'..'9',
    'a'..'z',
    'A'..'Z',
    '_':
      Result:= true;
    else
      Result:= false;
  end;
end;

function IsCharDigit(ch: widechar): boolean;
begin
  Result:= (ch>='0') and (ch<='9');
end;

function IsCharDigit(ch: char): boolean;
begin
  Result:= (ch>='0') and (ch<='9');
end;

function IsCharHexDigit(ch: widechar): boolean;
begin
  case ch of
    '0'..'9',
    'a'..'f',
    'A'..'F':
      Result:= true
    else
      Result:= false;
  end;
end;

function IsCharHexDigit(ch: char): boolean;
begin
  case ch of
    '0'..'9',
    'a'..'f',
    'A'..'F':
      Result:= true
    else
      Result:= false;
  end;
end;

function IsCharSpace(ch: widechar): boolean; inline;
begin
  //2026.09.11 (CudaText perf): inlined body of IsCharUnicodeSpace() (same
  //FixedSizes lookup, no cross-unit call): this function is called per char
  //in the word-wrap scan of SGetIndentCharsBuf()/FindWordWrapOffsetBuf()
  Result:= FixedSizes[Ord(ch)]=uw_space;
end;

function IsCharSpace(ch: char): boolean;
begin
  case ch of
    #9, //tab
    ' ', //space
    #$A0: //no-break space, NBSP, often used on macOS
      Result:= true;
    else
      Result:= false;
  end;
end;

function IsCharSymbol(ch: widechar): boolean;
begin
  Result:= Pos(ch, '.,;:''"/\-+*=()[]{}<>?!@#$%^&|~`')>0;
end;

function IsCharSurrogateAny(ch: widechar): boolean; inline;
begin
  Result:= (ch>=#$D800) and (ch<=#$DFFF);
end;

function IsCharSurrogateHigh(ch: widechar): boolean;
begin
  Result:= (ch>=#$D800) and (ch<=#$DBFF);
end;

function IsCharSurrogateLow(ch: widechar): boolean; inline;
begin
  Result:= (ch>=#$DC00) and (ch<=#$DFFF);
end;


function IsStringSpaces(const S: atString): boolean;
var
  i: SizeInt;
begin
  for i:= 1 to Length(S) do
    if not IsCharSpace(S[i]) then
      exit(false);
  Result:= true;
end;

function IsStringSpaces(const S: atString; AFrom, ALen: SizeInt): boolean;
var
  i: SizeInt;
begin
  for i:= AFrom to Min(AFrom+ALen-1, Length(S)) do
    if not IsCharSpace(S[i]) then
      exit(false);
  Result:= true;
end;

{
function SStringHasUnicodeChars(const S: atString): boolean;
var
  i, N: SizeInt;
begin
  for i:= 1 to Length(S) do
  begin
    N:= Ord(S[i]);
    if (N<32) or (N>126) then exit(true);
  end;
  Result:= false;
end;
}

{
    Blocks Containing Han Ideographs
    Han ideographic characters are found in five main blocks of the Unicode Standard, as shown in Table 12-2
Table 12-2. Blocks Containing Han Ideographs
Block                                   Range       Comment
CJK Unified Ideographs                  4E00-9FFF   Common
CJK Unified Ideographs Extension A      3400-4DBF   Rare
CJK Unified Ideographs Extension B      20000-2A6DF Rare, historic
CJK Unified Ideographs Extension C      2A700–2B73F Rare, historic
CJK Unified Ideographs Extension D      2B740–2B81F Uncommon, some in current use
CJK Unified Ideographs Extension E      2B820–2CEAF Rare, historic
CJK Compatibility Ideographs            F900-FAFF   Duplicates, unifiable variants, corporate characters
CJK Compatibility Ideographs Supplement 2F800-2FA1F Unifiable variants
}

function IsCharCJKText(ch: widechar): boolean; inline;
begin
  case Ord(ch) of
    $4E00..$9FFF,
    $3400..$4DBF,
    $F900..$FAFF:
      Result:= true;
    else
      Result:= false;
  end;
end;

function IsCharCJKPunctuation(ch: widechar): boolean; inline;
begin
  case Ord(ch) of
    $3002,
    $ff01,
    $ff0c,
    $ff1a,
    $ff1b,
    $ff1f:
      Result:= true;
    else
      Result:= false;
  end;
end;

{ TATPoint }

class operator TATPoint.=(const A, B: TATPoint): boolean;
begin
  Result:= (A.X=B.X) and (A.Y=B.Y);
end;


function SGetIndentCharsBuf(P: PatChar; ALen: SizeInt): SizeInt; inline;
begin
  //2026.09 (CudaText perf): pointer-based version of SGetIndentChars(atString)
  Result:= 0;
  if P=nil then Exit;
  while (Result<ALen) and IsCharSpace(P[Result]) do
    Inc(Result);
end;

function SGetIndentChars(const S: string): SizeInt;
var
  P: PChar;
begin
  //2026.09: optimized (CudaText perf): pointer access instead of indexed S[i]
  Result:= 0;
  P:= Pointer(S);
  while (P<>nil) and (P^<>#0) and IsCharSpace(P^) do
  begin
    Inc(Result);
    Inc(P);
  end;
end;

function SGetIndentChars(const S: atString): SizeInt;
begin
  //2026.09 (CudaText perf): reuses the pointer-based scan
  Result:= SGetIndentCharsBuf(Pointer(S), Length(S));
end;

function SGetTrailingSpaceChars(const S: atString): SizeInt;
var
  N: SizeInt;
begin
  Result:= 0;
  N:= Length(S);
  while (N>0) and IsCharSpace(S[N]) do
  begin
    Inc(Result);
    Dec(N);
  end;
end;


function SGetIndentCharsToOpeningBracket(const S: atString): SizeInt;
var
  n: SizeInt;
begin
  Result:= 0;
  n:= Length(S);
  //note RPos() don't work with UnicodeString
  while (n>0) and (S[n]<>'(') do Dec(n);
  if n>0 then
    //test that found bracket is not closed
    if PosEx(')', S, n)=0 then
      Result:= n;
end;

function SGetNonSpaceLength(const S: atString): SizeInt;
begin
  Result:= Length(S);
  while (Result>0) and IsCharSpace(S[Result]) do Dec(Result);
end;

procedure SSwapEndianWide(var S: UnicodeString);
var
  i: SizeInt;
  P: PWord;
begin
  if S='' then exit;
  UniqueString(S);
  for i:= 1 to Length(S) do
  begin
    P:= @S[i];
    P^:= SwapEndian(P^);
  end;
end;

procedure SSwapEndianUCS4(var S: UCS4String);
var
  i: SizeInt;
begin
  for i:= 0 to Length(S)-1 do
    S[i]:= SwapEndian(S[i]);
end;


function SGetItem(var S: string; const ch: Char = ','): string;
var
  i: SizeInt;
begin
  i:= Pos(ch, S);
  if i=0 then
  begin
    Result:= S;
    S:= '';
  end
  else
  begin
    Result:= Copy(S, 1, i-1);
    Delete(S, 1, i);
  end;
end;


procedure TrimStringList(L: TStringList);
begin
  //dont do "while", we need correct last empty lines
  if (L.Count>0) and (L[L.Count-1]='') then
    L.Delete(L.Count-1);
end;


function SStringHasEol(const S: UnicodeString): boolean;
{
2026.09.12 (CudaText perf): same SWAR idea adapted to UTF-16:
4 WideChars (8 bytes) per iteration instead of two Pos() passes.
Zero-*word* detection per 16-bit lane for both #0010 and #000D.
Lane constants are symmetric, so the code is endian-safe.
}
var
  P: PWord;
  NLen: SizeInt; // in WideChars
  Q, X: QWord;
begin
  NLen:= Length(S);
  if NLen=0 then exit(false);
  P:= Pointer(S);
  //leading unaligned WideChars: per-char
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    if (P^=10) or (P^=13) then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  //main part: 4 WideChars per iteration, SWAR zero-word test for #0010 and #000D
  while NLen>=4 do
  begin
    Q:= PQWord(P)^;
    X:= Q xor QWord($000A000A000A000A);
    if (((X-QWord($0001000100010001)) and (not X) and QWord($8000800080008000))<>0) then exit(true);
    X:= Q xor QWord($000D000D000D000D);
    if (((X-QWord($0001000100010001)) and (not X) and QWord($8000800080008000))<>0) then exit(true);
    Inc(P, 4);
    Dec(NLen, 4);
  end;
  //tail: per-char
  while NLen>0 do
  begin
    if (P^=10) or (P^=13) then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  Result:= false;
end;


function SStringHasEol(const S: string): boolean;
{
2026.09.12 (CudaText perf): word-at-a-time scan - 8 bytes per iteration instead
of two Pos() calls (two full passes over the line). Same result: any byte
#10 or #13. It's called per line by TATStrings.TextReplaceLines_UTF8 (the
parse loop of CudaText's ed.replace_lines: 1M lines x 500 chars gave
~0.4s in the user's callgrind for the two Pos passes).
}
var
  P: PByte;
  NLen: SizeInt;
  Q, X: QWord;
begin
  NLen:= Length(S);
  if NLen=0 then exit(false);
  P:= Pointer(S);
  //leading unaligned bytes: per-byte
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    if (P^=10) or (P^=13) then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  //main part: 8 bytes per iteration, SWAR zero-byte detection for both #10 and #13
  while NLen>=8 do
  begin
    Q:= PQWord(P)^;
    X:= Q xor QWord($0A0A0A0A0A0A0A0A);
    if (((X-QWord($0101010101010101)) and (not X) and QWord($8080808080808080))<>0) then exit(true);
    X:= Q xor QWord($0D0D0D0D0D0D0D0D);
    if (((X-QWord($0101010101010101)) and (not X) and QWord($8080808080808080))<>0) then exit(true);
    Inc(P, 8);
    Dec(NLen, 8);
  end;
  //tail: per-byte
  while NLen>0 do
  begin
    if (P^=10) or (P^=13) then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  Result:= false;
end;

function SStringHasTab(const S: UnicodeString): boolean;
{
2026.09.12 (CudaText perf): same SWAR idea adapted to UTF-16:
4 WideChars (8 bytes) per iteration instead of a Pos() pass.
Zero-*word* detection per 16-bit lane for single char #0009.
Lane constants are symmetric, so the code is endian-safe.
It's called by TATStringTabHelper.ColumnPosToCharPos (caret/column
mapping on every caret move), IndentUnindent, and CudaText's
EditorConvertTabsToSpaces (per line, whole document).
}
var
  P: PWord;
  NLen: SizeInt; // in WideChars
  Q, X: QWord;
begin
  NLen:= Length(S);
  if NLen=0 then exit(false);
  P:= Pointer(S);
  //leading unaligned WideChars: per-char
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    if P^=9 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  //main part: 4 WideChars per iteration, SWAR zero-word test for #0009
  while NLen>=4 do
  begin
    Q:= PQWord(P)^;
    X:= Q xor QWord($0009000900090009);
    if (((X-QWord($0001000100010001)) and (not X) and QWord($8000800080008000))<>0) then exit(true);
    Inc(P, 4);
    Dec(NLen, 4);
  end;
  //tail: per-char
  while NLen>0 do
  begin
    if P^=9 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  Result:= false;
end;

function SStringHasTab(const S: string): boolean;
{
2026.09.12 (CudaText perf): word-at-a-time scan - 8 bytes per iteration instead
of a Pos() pass. Same result: any byte #9. No in-tree callers, kept for API
symmetry with the other SStringHas* helpers.
}
var
  P: PByte;
  NLen: SizeInt;
  Q, X: QWord;
begin
  NLen:= Length(S);
  if NLen=0 then exit(false);
  P:= Pointer(S);
  //leading unaligned bytes: per-byte
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    if P^=9 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  //main part: 8 bytes per iteration, SWAR zero-byte detection for #9
  while NLen>=8 do
  begin
    Q:= PQWord(P)^;
    X:= Q xor QWord($0909090909090909);
    if (((X-QWord($0101010101010101)) and (not X) and QWord($8080808080808080))<>0) then exit(true);
    Inc(P, 8);
    Dec(NLen, 8);
  end;
  //tail: per-byte
  while NLen>0 do
  begin
    if P^=9 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  Result:= false;
end;


function STrimNewlineChars(const S: UnicodeString): UnicodeString;
var
  Ofs, Len: sizeint;
begin
  Len := Length(S);
  while (Len>0) and IsCharEol(S[Len]) do
    Dec(Len);
  Ofs := 1;
  while (Ofs<=Len) and IsCharEol(S[Ofs]) do
    Inc(Ofs);
  result := Copy(S, Ofs, 1 + Len - Ofs);
end;

function SRemoveNewlineChars(const S: UnicodeString): UnicodeString;
var
  i: SizeInt;
begin
  Result:= S;
  for i:= 1 to Length(Result) do
    if IsCharEol(Result[i]) then
      Result[i]:= ' ';
end;

function STrimAll(const S: UnicodeString): UnicodeString;
var
  Ofs, Len: sizeint;
begin
  len := Length(S);
  while (Len>0) and (IsCharSpace(S[Len])) do
   dec(Len);
  Ofs := 1;
  while (Ofs<=Len) and (IsCharSpace(S[Ofs])) do
    Inc(Ofs);
  result := Copy(S, Ofs, 1 + Len - Ofs);
end;

function STrimLeft(const S: UnicodeString): UnicodeString;
var
  i,l:sizeint;
begin
  l := length(s);
  i := 1;
  while (i<=l) and (IsCharSpace(s[i])) do
    inc(i);
  Result := copy(s, i, l);
end;

function STrimRight(const S: UnicodeString): UnicodeString;
var
  l:sizeint;
begin
  l := length(s);
  while (l>0) and (IsCharSpace(s[l])) do
    dec(l);
  result := copy(s,1,l);
end;

function SBeginsWith(const S, SubStr: UnicodeString): boolean;
var
  i: SizeInt;
begin
  Result:= false;
  if S='' then exit;
  if SubStr='' then exit;
  if Length(SubStr)>Length(S) then exit;
  for i:= 1 to Length(SubStr) do
    if S[i]<>SubStr[i] then exit;
  Result:= true;
end;

function SBeginsWith(const S, SubStr: string): boolean;
var
  i: SizeInt;
begin
  Result:= false;
  if S='' then exit;
  if SubStr='' then exit;
  if Length(SubStr)>Length(S) then exit;
  for i:= 1 to Length(SubStr) do
    if S[i]<>SubStr[i] then exit;
  Result:= true;
end;

function SEndsWith(const S, SubStr: UnicodeString): boolean;
var
  i, Offset: SizeInt;
begin
  Result:= false;
  if S='' then exit;
  if SubStr='' then exit;
  Offset:= Length(S)-Length(SubStr);
  if Offset<0 then exit;
  for i:= 1 to Length(SubStr) do
    if S[i+Offset]<>SubStr[i] then exit;
  Result:= true;
end;

function SEndsWith(const S, SubStr: string): boolean;
var
  i, Offset: SizeInt;
begin
  Result:= false;
  if S='' then exit;
  if SubStr='' then exit;
  Offset:= Length(S)-Length(SubStr);
  if Offset<0 then exit;
  for i:= 1 to Length(SubStr) do
    if S[i+Offset]<>SubStr[i] then exit;
  Result:= true;
end;

function SBeginsWith(const S: UnicodeString; ch: WideChar): boolean;
begin
  Result:= (S<>'') and (S[1]=ch);
end;

function SBeginsWith(const S: string; ch: char): boolean;
begin
  Result:= (S<>'') and (S[1]=ch);
end;

function SEndsWith(const S: UnicodeString; ch: WideChar): boolean;
begin
  Result:= (S<>'') and (S[Length(S)]=ch);
end;

function SEndsWith(const S: string; ch: char): boolean;
begin
  Result:= (S<>'') and (S[Length(S)]=ch);
end;

function SEndsWithEol(const S: string): boolean;
begin
  Result:= (S<>'') and IsCharEol(S[Length(S)]);
end;

function SEndsWithEol(const S: atString): boolean;
begin
  Result:= (S<>'') and IsCharEol(S[Length(S)]);
end;

function SCharUpper(ch: WideChar): WideChar;
begin
  Result := CharUpperArray[Ord(Ch)];
end;

function SCharLower(ch: WideChar): WideChar;
begin
  Result := CharLowerArray[Ord(Ch)];
end;


function SConvertCaseToTitle(const S, SNonWordChars: UnicodeString): UnicodeString;
var
  i: SizeInt;
begin
  Result:= S;
  for i:= 1 to Length(Result) do
    if (i=1) or (S[i-1]='_') or not IsCharWord(S[i-1], SNonWordChars) then
      Result[i]:= SCharUpper(Result[i])
    else
      Result[i]:= SCharLower(Result[i]);
end;

function SConvertCaseToInverted(const S: UnicodeString): UnicodeString;
var
  ch, ch_up: WideChar;
  i: SizeInt;
begin
  Result:= S;
  for i:= 1 to Length(Result) do
  begin
    ch:= Result[i];
    ch_up:= SCharUpper(ch);
    if ch<>ch_up then
      Result[i]:= ch_up
    else
      Result[i]:= SCharLower(ch);
  end;
end;

function SConvertCaseToUpper(const S: UnicodeString): UnicodeString;
var
  i: SizeInt;
begin
  Result:= S;
  for i:= 1 to Length(Result) do
    Result[i]:= SCharUpper(Result[i]);
end;

function SConvertCaseToLower(const S: UnicodeString): UnicodeString;
var
  i: SizeInt;
begin
  Result:= S;
  for i:= 1 to Length(Result) do
    Result[i]:= SCharLower(Result[i]);
end;

function SConvertCaseToSentence(const S, SNonWordChars: UnicodeString): UnicodeString;
var
  dot: boolean;
  ch: WideChar;
  i: SizeInt;
begin
  Result:= S;
  dot:= True;
  for i:= 1 to Length(Result) do
  begin
    ch:= Result[i];
    if IsCharWord(ch, SNonWordChars) then
    begin
      if dot then
        Result[i]:= SCharUpper(ch)
      else
        Result[i]:= SCharLower(ch);
      dot:= False;
    end
    else
      if (ch = '.') or (ch = '!') or (ch = '?') then
        dot:= True;
  end;
end;

function StringOfCharW(ch: WideChar; Len: SizeInt): UnicodeString;
var
  i: SizeInt;
begin
  SetLength(Result{%H-}, Len);
  for i:= 1 to Len do
    Result[i]:= ch;
end;


procedure SDeleteFrom(var s: string; const SFrom: string);
var
  n: SizeInt;
begin
  n:= Pos(SFrom, S);
  if n>0 then
    SetLength(S, n-1);
end;

procedure SDeleteFrom(var s: UnicodeString; const SFrom: UnicodeString);
var
  n: SizeInt;
begin
  n:= Pos(SFrom, S);
  if n>0 then
    SetLength(S, n-1);
end;

procedure SDeleteFromEol(var S: string);
var
  i: SizeInt;
  ch: char;
begin
  for i:= 1 to Length(S) do
  begin
    ch:= S[i];
    if (ch=#10) or (ch=#13) then
    begin
      SetLength(S, i-1);
      Exit;
    end;
  end;
end;

procedure SDeleteFromEol(var S: UnicodeString);
var
  i: SizeInt;
  ch: WideChar;
begin
  for i:= 1 to Length(S) do
  begin
    ch:= S[i];
    if (ch=#10) or (ch=#13) then
    begin
      SetLength(S, i-1);
      Exit;
    end;
  end;
end;

procedure SAddStringToHistory(const S: string; List: TStrings; MaxItems: integer);
var
  n: integer;
begin
  if s<>'' then
  begin
    n:= List.IndexOf(s);
    if n>=0 then
      List.Delete(n);
    List.Insert(0, s);
  end;

  while List.Count>MaxItems do
    List.Delete(List.Count-1);
end;

procedure SClipboardCopy({const? not for gtk2} AText: string; AClipboardObj: TClipboard=nil);
begin
  if AText='' then exit;
  if AClipboardObj=nil then
    AClipboardObj:= Clipboard;

  {$IFDEF LCLGTK2}
  //Workaround for Lazarus bug #0021453. LCL adds trailing zero to clipboard in Clipboard.AsText.
  AClipboardObj.Clear;
  AClipboardObj.AddFormat(PredefinedClipboardFormat(pcfText), AText[1], Length(AText));
  {$ELSE}
  AClipboardObj.AsText:= AText;
  {$ENDIF}
end;


function SFindCharCount(const S: string; ch: char): SizeInt;
var
  i: SizeInt;
begin
  Result:= 0;
  for i:= 1 to Length(S) do
    if S[i]=ch then
      Inc(Result);
end;

function SFindCharCount(const S: UnicodeString; ch: WideChar): SizeInt;
var
  i: SizeInt;
begin
  Result:= 0;
  for i:= 1 to Length(S) do
    if S[i]=ch then
      Inc(Result);
end;


function SFindRegexMatch(const Subject, Regex: UnicodeString; out MatchPos, MatchLen: SizeInt): boolean;
var
  Obj: TRegExpr;
begin
  Result:= false;
  MatchPos:= 0;
  MatchLen:= 0;

  Obj:= TRegExpr.Create;
  try
    Obj.ModifierS:= false;
    Obj.ModifierM:= true;
    Obj.ModifierI:= false;
    Obj.Expression:= Regex;

    if Obj.Exec(Subject) then
    begin
      Result:= true;
      MatchPos:= Obj.MatchPos[0];
      MatchLen:= Obj.MatchLen[0];
    end;
  finally
    FreeAndNil(Obj);
  end;
end;

function SFindRegexMatch(const Subject, Regex: UnicodeString; GroupIndex: integer; ModS, ModI, ModM: boolean): UnicodeString;
var
  Obj: TRegExpr;
begin
  Result:= '';
  Obj:= TRegExpr.Create;
  try
    Obj.ModifierS:= ModS;
    Obj.ModifierM:= ModM;
    Obj.ModifierI:= ModI;
    Obj.Expression:= Regex;
    if Obj.Exec(Subject) then
      Result:= Obj.Match[GroupIndex];
  finally
    FreeAndNil(Obj);
  end;
end;


function SCountTextOccurrences(const SubStr, Str: UnicodeString): SizeInt;
var
  Offset: SizeInt;
begin
  Result:= 0;
  if (Str='') or (SubStr='') then exit;
  Offset:= PosEx(SubStr, Str, 1);
  while Offset<>0 do
  begin
    Inc(Result);
    Offset:= PosEx(SubStr, Str, Offset + Length(SubStr));
  end;
end;

function SCountTextLines(const Str, StrBreak: UnicodeString): SizeInt;
begin
  Result:= SCountTextOccurrences(StrBreak, Str)+1;
  // ignore trailing EOL
  if Length(Str)>=Length(StrBreak) then
    if Copy(Str, Length(Str)-Length(StrBreak)+1, Length(StrBreak))=StrBreak then
      Dec(Result);
end;

procedure SSplitByChar(const S: string; Sep: char; out S1, S2: string);
var
  N: SizeInt;
begin
  N:= Pos(Sep, S);
  if N=0 then
  begin
    S1:= S;
    S2:= '';
  end
  else
  begin
    S1:= Copy(S, 1, N-1);
    S2:= Copy(S, N+1, Length(S));
  end;
end;

function IsStringWithUnicode(const S: string): boolean;
{
2026.09 (CudaText perf): word-at-a-time scan - 8 bytes per iteration instead of
per-byte loop (it's called per line on the API paths: replace_lines, file load,
SetLineW/SetLineA classification of big blocks). Gives the same result: any byte
with high bit set = multi-byte UTF8 sequence. Bytes are read via PQWord only
after the pointer is 8-aligned (leading bytes handled per-byte), so it's safe
on all CPUs/OSes.
}
var
  P: PByte;
  NLen: SizeInt;
  Q: QWord;
begin
  NLen:= Length(S);
  if NLen=0 then exit(false);
  P:= Pointer(S);
  //leading unaligned bytes: per-byte
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    if P^>=128 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  //main part: 8 bytes per iteration
  while NLen>=8 do
  begin
    Q:= PQWord(P)^;
    if (Q and QWord($8080808080808080))<>0 then exit(true);
    Inc(P, 8);
    Dec(NLen, 8);
  end;
  //tail: per-byte
  while NLen>0 do
  begin
    if P^>=128 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  Result:= false;
end;

function IsStringWithUnicode(const S: UnicodeString): boolean;
{
2026.09 (CudaText perf): word-at-a-time scan - 4 WideChars per iteration
instead of per-char loop (used by TATStringItem.SetLineW). Gives the same
result: any WideChar >=128. Alignment-safe like the 'string' overload.
}
var
  P: PWord;
  NLen: SizeInt;
  Q: QWord;
begin
  NLen:= Length(S);
  if NLen=0 then exit(false);
  P:= Pointer(S);
  //leading unaligned words: per-char
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    if P^>=128 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  //main part: 4 WideChars (8 bytes) per iteration
  //mask $FF80 per 16-bit lane: char>=128 <=> (lane and $FF80)<>0
  //(low byte's bit 7, or any bit of the high byte)
  while NLen>=4 do
  begin
    Q:= PQWord(P)^;
    if (Q and QWord($FF80FF80FF80FF80))<>0 then exit(true);
    Inc(P, 4);
    Dec(NLen, 4);
  end;
  //tail: per-char
  while NLen>0 do
  begin
    if P^>=128 then exit(true);
    Inc(P);
    Dec(NLen);
  end;
  Result:= false;
end;

function HexDigitToInt(ch: char): integer;
begin
  case ch of
    '0'..'9':
      Result:= Ord(ch)-Ord('0');
    'a'..'f':
      Result:= Ord(ch)-Ord('a')+10;
    'A'..'F':
      Result:= Ord(ch)-Ord('A')+10;
    else
      Result:= 0;
  end;
end;


//from https://forum.lazarus.freepascal.org/index.php?topic=65813.0
procedure SDeleteAndInsert(var AStr: UnicodeString; AFromPos, ACount: SizeInt;
  const AReplace: UnicodeString);
var
  LenStr: SizeInt;
  LenReplace: SizeInt;
  GrowCount: SizeInt;
  MoveSize: SizeInt;
  AfterPos: SizeInt;
begin
  LenStr := Length(AStr);
  if LenStr = 0 then
  begin
    AStr := AReplace;
    UniqueString(AStr);
    Exit;
  end;
  LenReplace := Length(AReplace);
  if LenReplace = 0 then
  begin
    Delete(AStr, AFromPos, ACount);
    Exit;
  end;
  AFromPos := Min(AFromPos, LenStr + 1);
  ACount := Max(0, Min(ACount, LenStr + 1 - AFromPos));
  AfterPos := AFromPos + ACount;
  // Was: AStr[1]..AStr[AFromPos]..AStr[AfterPos]..AStr[LenStr]
  // New: AStr[1]..AReplace..AStr[LenStr]
  MoveSize := (LenStr + 1 - AfterPos) * SizeOf(UnicodeChar);
  GrowCount := LenReplace - ACount;
  if GrowCount > 0 then  // Need grow
    SetLength(AStr, LenStr + GrowCount);
  if MoveSize > 0 then
    Move(AStr[AfterPos], AStr[AFromPos + LenReplace], MoveSize);
  Move(AReplace[1], AStr[AFromPos], LenReplace * SizeOf(UnicodeChar));
  if GrowCount < 0 then  // Need shrink
    SetLength(AStr, LenStr + GrowCount);
end;


procedure SDeleteHtmlTags(var S: string);
var
  n1, n2: SizeInt;
begin
  repeat
    n1:= Pos('<', S);
    if n1=0 then Break;
    n2:= Pos('>', S, n1+1);
    if n2=0 then Break;
    Delete(S, n1, n2-n1+1);
  until false;
end;


procedure SFixGreekTextAfterCaseConversion(var S: UnicodeString;
  ALastCharIsWordEdge: boolean);
var
  SNonWord: UnicodeString;
  NLen, i: SizeInt;
begin
  UniqueString(S);
  NLen:= Length(S);
  SNonWord:= ATEditorOptions.DefaultNonWordChars;

  //replace sigma 'σ' at word ends to final-sigma 'ς'
  i:= 0;
  repeat
    i:= Pos('σ', S, i+1);
    if i=0 then
      Break;
    if (i=NLen) and (not ALastCharIsWordEdge) then
      Break;
    if ((i=1) or IsCharWord(S[i-1], SNonWord)) and
       ((i=NLen) or not IsCharWord(S[i+1], SNonWord)) then
      S[i]:= 'ς';
  until false;

  //uppercase letters don't need diacritics (this is what Remove_Greek_Accents CudaText plugin does)
  S:= UnicodeStringReplace(S, 'Ά' , 'Α', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Έ' , 'Ε', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Ή' , 'Η', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Ί' , 'Ι', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Ϊ́' , 'Ι', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Ό' , 'Ο', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Ύ' , 'Υ', [rfReplaceAll]);
  S:= UnicodeStringReplace(S, 'Ώ' , 'Ω', [rfReplaceAll]);
end;


function SStringHasCharsBadForLigatures(const S: UnicodeString): boolean;
//Georgian chars are badly rendered (disappear) with ligatures=on on Win32
var
  P: PWord;
  Len: SizeInt;
begin
  Len := Length(S);
  P := PWord(Pointer(S));

  while Len > 0 do
  begin
    if (P^ >= $10A0) and (P^ <= $10FF) then
      Exit(True);
    Inc(P);
    Dec(Len);
  end;

  Result := False;
end;


{$push}
{$RANGECHECKS OFF}
{$OVERFLOWCHECKS OFF}
function SCalcHashQword(const S: string): QWord;
{
FNV-1a hash of the line's raw buffer bytes, used only to compare identity of
lines ("is this line the same text as that deleted line?"), so the encoding
of the buffer doesn't matter, hashing must be just stable and fast.
2026.09 (CudaText perf): 8 bytes per iteration, two independent FNV chains
(one per 4-byte half of each QWord, combined at the end) - about 2x faster
than the old 1-byte-per-iteration loop on big buffers (callgrind: it was
~6s of the wrap recalc of a 1M-lines replace_lines). Hash values differ from
the old version, but the hash is not persisted anywhere - it's only compared
at runtime, as a part of wrap-cache keys. Alignment-safe: leading bytes
before an 8-aligned pointer are hashed one-by-one.
}
var
  P: PByte;
  NLen, i: SizeInt;
  H1, H2: QWord;
  Q: QWord;
begin
  Result:= 14695981039346656037;
  NLen:= Length(S);
  if NLen=0 then Exit;
  P:= Pointer(S);
  H1:= Result;
  H2:= Result;
  //leading unaligned bytes: per-byte chain H1
  while (NLen>0) and ((PtrUInt(P) and 7)<>0) do
  begin
    H1:= (H1 xor P^) * 1099511628211;
    Inc(P);
    Dec(NLen);
  end;
  //main part: 8 bytes per iteration, two 4-byte chains
  i:= NLen;
  while i>=8 do
  begin
    Q:= PQWord(P)^;
    H1:= (H1 xor (Q and QWord($FFFFFFFF))) * 1099511628211;
    H2:= (H2 xor (Q shr 32)) * 1099511628211;
    Inc(P, 8);
    Dec(i, 8);
  end;
  //tail: per-byte chain H1
  while i>0 do
  begin
    H1:= (H1 xor P^) * 1099511628211;
    Inc(P);
    Dec(i);
  end;
  Result:= (H1 xor H2) * 1099511628211;
end;
{$pop}


procedure SCompressRepeatingSpacesAndEols(var S: string);
//replace #10 with space, then collapse runs of spaces to single space; single pass
var
  NLen, iSrc, iDest: integer;
  ch: char;
  bPrevSpace: boolean;
begin
  if (Pos(#10, S)=0) and (Pos('  ', S)=0) then exit;
  NLen:= Length(S);
  UniqueString(S);
  iDest:= 0;
  bPrevSpace:= false;
  for iSrc:= 1 to NLen do
  begin
    ch:= S[iSrc];
    if ch=#10 then
      ch:= ' ';
    if ch=' ' then
    begin
      if bPrevSpace then Continue;
      bPrevSpace:= true;
    end
    else
      bPrevSpace:= false;
    Inc(iDest);
    S[iDest]:= ch;
  end;
  SetLength(S, iDest);
end;


function SUnescapePercentEncodedString(const S: string; const AEncodableChars: TATSetOfByte): string;

  //decodes 2 uppercase hex digits at APos, true if decoded char is encodable
  function TryDecodeHexPair(const AStr: string; APos: integer; out ACode: integer): boolean;
  const
    cHexDigits: set of byte = [Ord('0')..Ord('9'), Ord('A')..Ord('F')];
  var
    N1, N2: integer;
  begin
    Result:= false;
    N1:= Ord(AStr[APos]);
    N2:= Ord(AStr[APos+1]);
    if (N1 in cHexDigits) and (N2 in cHexDigits) then
    begin
      if N1 <= Ord('9') then
        Dec(N1, Ord('0'))
      else
        Dec(N1, Ord('A') - 10);
      if N2 <= Ord('9') then
        Dec(N2, Ord('0'))
      else
        Dec(N2, Ord('A') - 10);
      ACode:= N1 * 16 + N2;
      Result:= ACode in AEncodableChars;
    end;
  end;

var
  i, j, N, Code: integer;
begin
  Result:= S;
  N:= Length(S);
  if N < 3 then Exit;

  //find 1st encodable '%XX', to skip entire job for common case
  i:= 1;
  while i <= N - 2 do
  begin
    if (S[i] = '%') and TryDecodeHexPair(S, i + 1, Code) then
      Break;
    Inc(i);
  end;
  if i > N - 2 then Exit;

  //replace all encodable pairs, compacting string in Result
  //(copy-on-write: 1st write gives Result its own buffer, S is not modified):
  //result is always shorter, so write pos never overtakes read pos
  j:= i;
  while i <= N - 2 do
  begin
    if (S[i] = '%') and TryDecodeHexPair(S, i + 1, Code) then
    begin
      Result[j]:= Chr(Code);
      Inc(j);
      Inc(i, 3);
      Continue;
    end;
    Result[j]:= S[i];
    Inc(i);
    Inc(j);
  end;
  while i <= N do
  begin
    Result[j]:= S[i];
    Inc(i);
    Inc(j);
  end;
  SetLength(Result, j - 1);
end;


end.
