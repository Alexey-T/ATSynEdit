{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATSynEdit_Finder;

{$mode objfpc}{$H+}
{$ModeSwitch advancedrecords}
{$ScopedEnums on}

interface

uses
  SysUtils, Classes, Graphics,
  LCLType,
  Forms, Math, Character,
  ATSynEdit,
  ATSynEdit_FGL,
  ATSynEdit_RegExpr, //must be with {$define Unicode}
  ATSynEdit_Carets,
  ATSynEdit_Markers,
  ATSynEdit_UnicodeData,
  ATSynEdit_LineParts,
  ATStrings,
  ATStringProc,
  ATStringProc_Separator,
  ATStringProc_TextBuffer;

type
  TATFinderProgress = procedure(Sender: TObject;
    const ACurPos, AMaxPos: Int64;
    var AContinue: boolean) of object;
  TATFinderFound = procedure(Sender: TObject; APos1, APos2: TPoint) of object;
  TATFinderConfirmReplace = procedure(Sender: TObject;
    APos1, APos2: TPoint; AForMany: boolean;
    var AConfirm, AContinue: boolean;
    var AReplacement: UnicodeString) of object;

type

  { TATFinderResult }

  PATFinderResult = ^TATFinderResult;
  TATFinderResult = record
  public
    PosBegin,
    PosEnd: TPoint;
    Replacement: UnicodeString;
    procedure Init(APosBegin, APosEnd: TPoint);
    class operator =(const a, b: TATFinderResult): boolean;
  end;

  { TATFinderResults }

  TATFinderResults = class(specialize TFPGList<TATFinderResult>)
  protected
    procedure Deref(Item: Pointer); override;
  public
    //list must be filled in the document order (like DoAction_FindAll does):
    //items sorted by PosBegin (Y, then X)
    function IsSortedByPos: boolean;
    //binary search; list must be sorted by PosBegin (see IsSortedByPos),
    //returns index of item with PosBegin=(AX, AY) or -1
    function IndexOfPosBegin_Sorted(AX, AY: integer): integer;
    //auto-detects sortedness and uses binary search or linear scan
    function IndexOfPosBegin(AX, AY: integer): integer;
  end;

  { TATFinderResult2 }

  TATFinderResult2 = record
  public
    Pos, PosEnd, PosAfter: TPoint;
    class operator =(const a, b: TATFinderResult2): boolean;
  end;

  TATFinderResults2 = specialize TFPGList<TATFinderResult2>;

  TATFinderTokensAllowed = (
    All,
    OnlyComments,
    OnlyStrings,
    OnlyCommentsAndStrings,
    NoComments,
    NoStrings,
    NoCommentsAndStrings
    );

type
  TATFinderGetToken = procedure(Sender: TObject;
    AX, AY: integer;
    out AKind: TATTokenKind) of object;

type
  { TATTextFinder }

  TATTextFinder = class
  private
    FMatchPos: integer;
    FMatchLen: integer;
    FStrFind: UnicodeString;
    FStrFind_Upper: UnicodeString;
    FStrReplace: UnicodeString;
    FStrFindUnicode: boolean;
    FCachedText: UnicodeString;
    FCachedOptCase: boolean;
    FRegex: TRegExpr;
    FRegexBad: boolean;
    FRegexErrorMsg: string;
    FProgressPrev: integer;
    FProgressDelta: integer;
    FOnProgress: TATFinderProgress;
    FOnGetToken: TATFinderGetToken;
    procedure ClearMatchPos; virtual;
    //function IsMatchUsual(APos: integer): boolean;
    //function DoFind_Usual(AFromPos: integer): boolean;
    function DoFind_Regex(AFromPos: integer): boolean;
    procedure InitRegex;
    procedure SetStrFind(const AValue: UnicodeString);
    procedure SetStrReplace(const AValue: UnicodeString);
    function GetRegexReplacement: UnicodeString;
    function GetPreserveCaseReplacement(const AFromText: UnicodeString): UnicodeString;
    function IsProgressNeeded(ANewPos: integer): boolean; inline;
  protected
    procedure DoOnFound(AWithEvent: boolean); virtual;
    function CheckTokensBuffer(APos1, APos2: integer): boolean; virtual;
  public
    OptDisableOnProgress: boolean;
    OptBack: boolean;
    OptWords: boolean; //for non-regex
    OptCase: boolean; //for regex and usual
    OptRegex: boolean;
    OptRegexSubst: boolean;
    OptWrapped: boolean;
    OptWrappedConfirm: boolean;
    OptTokens: TATFinderTokensAllowed;
    StrText: UnicodeString;
    property StrFind: UnicodeString read FStrFind write SetStrFind;
    property StrReplace: UnicodeString read FStrReplace write SetStrReplace;
    function IsRegexBad: boolean;
    property RegexErrorMsg: string read FRegexErrorMsg;
    constructor Create;
    destructor Destroy; override;
    function FindMatch_Regex(AStartPos: integer): boolean;
    property MatchLen: integer read FMatchLen;
    property MatchPos: integer read FMatchPos;
    property OnProgress: TATFinderProgress read FOnProgress write FOnProgress;
    property OnGetToken: TATFinderGetToken read FOnGetToken write FOnGetToken;
  end;

type

  { TATEditorFragment }

  TATEditorFragment = record
    X1, Y1, X2, Y2: integer;
    procedure Init(AX1, AY1, AX2, AY2: integer);
    function Inited: boolean;
    function IsMarkerOnFragmentEnd(Ed: TATSynEdit): boolean;
  end;

  TATEditorFragments = array of TATEditorFragment;

type
  { TATEditorFinder }

  TATEditorFinder = class(TATTextFinder)
  private
    FBuffer: TATStringBuffer;
    FSkipLen: integer;
    FFragments: TATEditorFragments;
    FFragmentIndex: integer;
    FMatchEdPos: TPoint;
    FMatchEdEnd: TPoint;
    FMatchEdPosAfterRep: TPoint;
    FMaxLineLen: integer;
    //note: all code of finder must use FinderCarets, not Editor.Carets! except in: FinderCarets.Assign(Editor.Carets)
    FinderCarets: TATCarets;
    FinderCaretsSel: TATCaretSelections;
    FVirtualCaretsAsString: string;
    FIndentHorz: integer;
    FIndentVert: integer;
    FDataString: string;
    FCallbackString: string;
    FPlaceMarker: boolean;
    FReplacedAtLine: integer;
    FLastTick: QWord;
    FLastActionTime: QWord;
    FEnableCaretEvent: boolean;
    //FReplacedAtEndOfText: boolean;
    FIsSearchWrapped: boolean;
    //
    //cache for GetFindAllMatches()/GetFindAllMatchIndex():
    //holds the results of last DoAction_FindAll for a big document, so that
    //FindNext/FindPrev (e.g. 'N/1000000' match counter in CudaText) don't
    //rescan the entire document on every keypress (CudaText issues #6537, #6557)
    FFindAllCache: TATFinderResults;
    FFindAllCacheSorted: boolean;
    FFindAllCacheReusable: boolean;
    FFindAllCacheStrFind: UnicodeString;
    FFindAllCacheOptCase: boolean;
    FFindAllCacheOptWords: boolean;
    FFindAllCacheOptRegex: boolean;
    FFindAllCacheOptTokens: TATFinderTokensAllowed;
    FFindAllCacheMaxLineLen: integer;
    FFindAllCacheStringsId: QWord;
    FFindAllCacheStringsVersion: Int64;
    FFindAllCacheStringsCount: integer;
    //
    FOnFound: TATFinderFound;
    FOnWrapAtEdge: TNotifyEvent;
    FOnConfirmReplace: TATFinderConfirmReplace;
    //
    function GetEnableChangeEvent: boolean;
    procedure SetEnableChangeEvent(AValue: boolean);
    function ConfirmWrappedSearch: boolean;
    function IsSelStartsAtMatch: boolean;
    procedure UpdateFinderCarets(ASimpleAction: boolean);
    procedure SetVirtualCaretsAsString(const AValue: string);
    procedure ClearMatchPos; override;
    function FindMatch_InEditor(APosStart, APosEnd: TPoint; AWithEvent: boolean;
      const AFirstLoopedLine: UnicodeString): boolean;
    procedure InitProgress;
    procedure UpdateBuffer;
    procedure UpdateBuffer_FromText(const AText: UnicodeString);
    procedure UpdateBuffer_FromStrings(AStrings: TATStrings);
    function ConvertBufferPosToCaretPos(APos: integer): TPoint;
    function ConvertCaretPosToBufferPos(APos: TPoint): integer;
    function GetOffsetOfCaret: integer;
    function GetOffsetStartPos: integer;
    function GetRegexSkipIncrement: integer;
    procedure GetMarkerPos(out AX, AY: integer);
    procedure GetEditorSelRange(out AX1, AY1, AX2, AY2: integer; out ASelText: UnicodeString);
    procedure DoFixCaretSelectionDirection;
    //
    //CudaText issue #6723: re-exec regex at selected match, to restore
    //group bounds of exactly the selected match, before Substitute() call
    function FixRegexGroupsForSelection(AX, AY: integer): boolean;
    //
    function IsFindAllCacheValid: boolean;
    procedure RunFindAll_FillCache;
    //
    procedure DoCollect_Usual(AList: TATFinderResults; out AListCount: integer; AWithEvent, AWithConfirm: boolean);
    procedure DoCollect_Regex(AList: TATFinderResults; out AListCount: integer; AFromPos: integer; AWithEvent, AWithConfirm, AReplace: boolean);
    function DoCount_InFragment(AWithEvent: boolean): integer;
    function DoReplace_InFragment: integer;
    //
    function DoFindOrReplace_InFragment(AReplace, AForMany: boolean; out AChanged: boolean;
      AUpdateCaret: boolean): boolean;
    function DoFindOrReplace_InEditor(AReplace, AForMany: boolean; out AChanged: boolean;
      AUpdateCaret: boolean): boolean;
    function DoFindOrReplace_InEditor_Internal(AReplace, AForMany: boolean; out AChanged: boolean; APosStart,
      APosEnd: TPoint; AUpdateCaret: boolean): boolean;
    function DoFindOrReplace_Buffered(AReplace, AForMany: boolean; out AChanged: boolean;
      AUpdateCaret: boolean): boolean;
    function DoFindOrReplace_Buffered_Internal(AReplace, AForMany: boolean; out AChanged: boolean;
      AStartPos: integer; AUpdateCaret: boolean): boolean;
    procedure DoReplaceTextInEditor(APosBegin, APosEnd: TPoint;
      const AReplacement: UnicodeString; AUpdateBuffer, AUpdateCaret: boolean;
      out APosAfterReplace: TPoint);
    procedure PlaceCaret(APosX, APosY: integer; AEndX: integer=-1; AEndY: integer=-1);
    //fragments
    procedure DoFragmentsClear;
    procedure DoFragmentsInit;
    function DoFragmentsShow: string;
    procedure SetFragmentIndex(AValue: integer);
    function GetFragmentsTouched: boolean;
    procedure UpdateFragments;
    function CurrentFragment: TATEditorFragment;
    property CurrentFragmentIndex: integer read FFragmentIndex write SetFragmentIndex;
    //timing
    procedure BeginTiming;
    procedure EndTiming;
  protected
    procedure DoOnFound(AWithEvent: boolean); override;
    procedure DoConfirmReplace(APos, AEnd: TPoint; var AConfirmThis,
      AConfirmContinue: boolean; var AReplacement: UnicodeString);
    function CheckTokensEd(AX, AY, AX2, AY2: integer): boolean;
    function CheckTokensBuffer(APos1, APos2: integer): boolean; override;
  public
    Editor: TATSynEdit;
    OptFromCaret: boolean;
    OptConfirmReplace: boolean;
    OptInSelection: boolean;
    OptPutBackwardSelection: boolean; //on backward search, place backward selection, ie caret on left of selection
    OptPreserveCase: boolean;
    //
    constructor Create;
    destructor Destroy; override;
    procedure Clear;
    //
    property MatchEdPos: TPoint read FMatchEdPos write FMatchEdPos;
    property MatchEdEnd: TPoint read FMatchEdEnd write FMatchEdEnd;
    property MatchEdPosAfterRep: TPoint read FMatchEdPosAfterRep;
    property MaxLineLen: integer read FMaxLineLen write FMaxLineLen;
    property VirtualCaretsAsString: string read FVirtualCaretsAsString write SetVirtualCaretsAsString;
    property IndentHorz: integer read FIndentHorz write FIndentHorz;
    property IndentVert: integer read FIndentVert write FIndentVert;
    property DataString: string read FDataString write FDataString;
    property CallbackString: string read FCallbackString write FCallbackString;
    property LastActionTime: QWord read FLastActionTime;
    property IsSearchWrapped: boolean read FIsSearchWrapped;
    property EnableCaretEvent: boolean read FEnableCaretEvent write FEnableCaretEvent;
    property EnableChangeEvent: boolean read GetEnableChangeEvent write SetEnableChangeEvent;
    //
    function DoAction_FindSimple(const APosStart: TPoint): boolean;
    function DoAction_FindOrReplace(AReplace, AForMany: boolean; out AChanged: boolean;
      AUpdateCaret: boolean): boolean;
    function DoAction_ReplaceSelected(AUpdateCaret: boolean): boolean;
    procedure DoAction_FindAll(AResults: TATFinderResults; AWithEvent: boolean);
    function DoAction_CountAll(AWithEvent: boolean): integer;
    procedure DoAction_ExtractAll(AWithEvent: boolean; AMatches: TStringList;
      ASorted, ACaseSens: boolean; ADuplicates: TDuplicates);
    function DoAction_ReplaceAll: integer;
    function DoAction_HighlightAllEditorMatches(
      AColorBorder: TColor;
      AStyleBorder: TATLineStyle;
      ATagValue: Int64;
      AMaxLines: integer): integer;
    //
    //cached variant of FindAll: for 'N/total' match counters (CudaText issues #6537, #6557);
    //full rescan is done only when editor text / search options are changed,
    //all next calls reuse the cached list of matches
    procedure ClearFindAllCache;
    function GetFindAllMatches: TATFinderResults;
    function GetFindAllMatchIndex(AX, AY: integer; out AMatchCount: integer): integer;
    //
    property OnFound: TATFinderFound read FOnFound write FOnFound;
    property OnWrapAtEdge: TNotifyEvent read FOnWrapAtEdge write FOnWrapAtEdge;
    property OnConfirmReplace: TATFinderConfirmReplace read FOnConfirmReplace write FOnConfirmReplace;
 end;


function IsFinderWholeWordRange(const S: UnicodeString; APos1, APos2: integer): boolean; inline;

const
  msgConfirmWrappedFwd: string = 'The document end has been reached by forward search. Continue from the opposite edge?';
  msgConfirmWrappedBack: string = 'The document beginning has been reached by backward search. Continue from the opposite edge?';

var
  MsgBox_InFinder: function(const AText: string; AFlags: Longint): integer;

implementation

const
  cStepForProgress = 100;

function IsWordChar(ch: WideChar): boolean; inline;
begin
  // bit 7 in value: is word char
  Result := CharCategoryArray[Ord(ch)] and 128 <> 0;
end;

{
function SRegexReplaceEscapedTabs(const AStr: string): string;
begin
  Result:= AStr;
  Result:= StringReplace(Result, '\\', #1, [rfReplaceAll]);
  Result:= StringReplace(Result, '\t', #9, [rfReplaceAll]);
  Result:= StringReplace(Result, #1, '\\', [rfReplaceAll]);
end;
}

procedure StringList_Reverse(L: TStringList);
var
  LTemp: TStringList;
  i: integer;
begin
  LTemp:= TStringList.Create;
  try
    for i:= L.Count-1 downto 0 do
      LTemp.Add(L[i]);
    L.Assign(LTemp);
  finally
    LTemp.Free;
  end;
end;

procedure StringArray_SetFromString(out L: TATUnicodeStringArray; const Str: UnicodeString; Reversed: boolean);
var
  NCount, i: integer;
  Sep: TATStringSeparator;
begin
  NCount:= SFindCharCount(Str, #10)+1;
  L:= nil;
  SetLength(L, NCount);
  if NCount=1 then
    L[0]:= Str
  else
  begin
    Sep.Init(Str, #10);
    if not Reversed then
      for i:= 0 to NCount-1 do
        Sep.GetItemStr(L[i])
    else
      for i:= 0 to NCount-1 do
        Sep.GetItemStr(L[NCount-1-i]);
  end;
end;

function StringArray_GetText(const L: TATUnicodeStringArray): UnicodeString;
var
  S: UnicodeString;
  Last, i: integer;
begin
  Result:= '';
  Last:= Length(L)-1;
  for i:= 0 to Last do
  begin
    S:= L[i];
    if i<Last then
      S+= #10;
    Result+= S;
  end;
end;


function STestStringMatch(
  const SFind, SLine: UnicodeString;
  CharIndex: integer;
  CaseSens: boolean): boolean;
//- if CaseSens=False, SFind must be already in uppercase
//- function must return True for empty SFind (it's used in backward search for multi-line text)
var
  pf, ps: PWideChar;
  ch: WideChar;
  MaxCount, i: integer;
begin
  if CharIndex<1 then exit(false);
  MaxCount:= Min(Length(SFind), Length(SLine)-CharIndex+1);
  if MaxCount<=0 then exit(true); //True for empty text

  pf:= @SFind[1];
  ps:= @SLine[CharIndex];

  if CaseSens then
    for i:= 1 to MaxCount do
    begin
      if pf^<>ps^ then
        exit(false);
      Inc(pf);
      Inc(ps);
    end
  else
    for i:= 1 to MaxCount do
    begin
      ch:= SCharUpper(ps^);
      if pf^<>ch then
        exit(false);
      Inc(pf);
      Inc(ps);
    end;

  Result:= true;
end;


function SCustomUpperCase(const S: UnicodeString): UnicodeString;
var
  i: integer;
begin
  Result:= '';
  SetLength(Result, Length(S));
  for i:= 1 to Length(S) do
    Result[i]:= SCharUpper(S[i]);
end;


{ TATFinderResult2 }

class operator TATFinderResult2.=(const a, b: TATFinderResult2): boolean;
begin
  Result:= false;
end;

{ TATEditorFragment }

procedure TATEditorFragment.Init(AX1, AY1, AX2, AY2: integer);
begin
  X1:= AX1;
  Y1:= AY1;
  X2:= AX2;
  Y2:= AY2;
end;

function TATEditorFragment.Inited: boolean;
begin
  Result:= Y1>=0;
end;

function TATEditorFragment.IsMarkerOnFragmentEnd(Ed: TATSynEdit): boolean;
var
  Mark: TATMarkerItem;
begin
  if Ed.Markers.Count=0 then exit(false);
  Mark:= Ed.Markers[0];
  Result:=
    (Mark.LineLen<>0) and (Mark.PosY=Y2) and
    ((Mark.PosX=X2) or (Mark.PosX+Mark.LineLen=X2));
end;


{ TATFinderResult }

procedure TATFinderResult.Init(APosBegin, APosEnd: TPoint);
begin
  PosBegin:= APosBegin;
  PosEnd:= APosEnd;
  Replacement:= '';
end;

class operator TATFinderResult.=(const a, b: TATFinderResult): boolean;
begin
  Result:= false;
end;

{ TATFinderResults }

procedure TATFinderResults.Deref(Item: Pointer);
begin
  PATFinderResult(Item)^.Replacement:= '';
end;

function TATFinderResults.IsSortedByPos: boolean;
var
  PtrItem, PtrPrev: PATFinderResult;
  i: integer;
begin
  Result:= true;
  PtrPrev:= nil;
  for i:= 0 to Count-1 do
  begin
    PtrItem:= PATFinderResult(ItemPtrRaw(i));
    if PtrPrev<>nil then
      if (PtrItem^.PosBegin.Y<PtrPrev^.PosBegin.Y) or
        ((PtrItem^.PosBegin.Y=PtrPrev^.PosBegin.Y) and
         (PtrItem^.PosBegin.X<PtrPrev^.PosBegin.X)) then
        exit(false);
    PtrPrev:= PtrItem;
  end;
end;

function TATFinderResults.IndexOfPosBegin_Sorted(AX, AY: integer): integer;
var
  PtrItem: PATFinderResult;
  NLow, NHigh, NMid: integer;
begin
  Result:= -1;
  NLow:= 0;
  NHigh:= Count-1;
  while NLow<=NHigh do
  begin
    NMid:= (NLow+NHigh) div 2;
    PtrItem:= PATFinderResult(ItemPtrRaw(NMid));
    if (PtrItem^.PosBegin.Y<AY) or
      ((PtrItem^.PosBegin.Y=AY) and (PtrItem^.PosBegin.X<AX)) then
      NLow:= NMid+1
    else
      NHigh:= NMid-1;
  end;

  if NLow>Count-1 then exit;
  PtrItem:= PATFinderResult(ItemPtrRaw(NLow));
  if (PtrItem^.PosBegin.Y=AY) and (PtrItem^.PosBegin.X=AX) then
  begin
    Result:= NLow;
    //if duplicates exist, return the first of them, like linear scan does
    while Result>0 do
    begin
      PtrItem:= PATFinderResult(ItemPtrRaw(Result-1));
      if (PtrItem^.PosBegin.Y=AY) and (PtrItem^.PosBegin.X=AX) then
        Dec(Result)
      else
        Break;
    end;
  end;
end;

function TATFinderResults.IndexOfPosBegin(AX, AY: integer): integer;
var
  PtrItem: PATFinderResult;
  i: integer;
begin
  if IsSortedByPos then
    exit(IndexOfPosBegin_Sorted(AX, AY));

  Result:= -1;
  for i:= 0 to Count-1 do
  begin
    PtrItem:= PATFinderResult(ItemPtrRaw(i));
    if (PtrItem^.PosBegin.Y=AY) and (PtrItem^.PosBegin.X=AX) then
      exit(i);
  end;
end;


{ TATTextFinder }

procedure TATTextFinder.ClearMatchPos;
begin
  FMatchPos:= -1;
  FMatchLen:= 0;
end;

procedure TATTextFinder.SetStrFind(const AValue: UnicodeString);
begin
  if FStrFind=AValue then Exit;
  FStrFind:= AValue;
  FStrFindUnicode:= IsStringWithUnicode(AValue);
  FStrFind_Upper:= SCustomUpperCase(AValue);
  ClearMatchPos;
end;

procedure TATTextFinder.SetStrReplace(const AValue: UnicodeString);
begin
  if FStrReplace=AValue then Exit;
  FStrReplace:= AValue;
end;

procedure TATTextFinder.DoOnFound(AWithEvent: boolean);
begin
  //
end;

function TATTextFinder.CheckTokensBuffer(APos1, APos2: integer): boolean;
begin
  Result:= true;
end;

function TATTextFinder.IsRegexBad: boolean;
begin
  Result:= OptRegex and FRegexBad;
end;

function TATTextFinder.DoFind_Regex(AFromPos: integer): boolean;
var
  FoundPos, FoundLen: integer;
begin
  Result:= false;
  if StrText='' then exit;
  if StrFind='' then exit;
  InitRegex;

  try
    if (FCachedText<>StrFind) or
      (FCachedOptCase<>OptCase) then
    begin
      FCachedText:= StrFind;
      FCachedOptCase:= OptCase;
      FRegex.ModifierI:= not OptCase;
      FRegex.Expression:= StrFind;
      FRegex.Compile;
      FRegexBad:= false;
    end
    else
    //previous call was failed to compile?
    if FRegexBad then exit;
  except
    on e: Exception do
    begin
      FRegexBad:= true;
      FRegexErrorMsg:= e.Message;
      exit;
    end;
  end;

  FRegex.InputString:= StrText;

  try
    if FRegex.ExecPos(AFromPos, false, OptBack) then
      repeat
        FoundPos:= FRegex.MatchPos[0];
        FoundLen:= FRegex.MatchLen[0];
        if CheckTokensBuffer(FoundPos, FoundPos+FoundLen) then
        begin
          Result:= true;
          FMatchPos:= FoundPos;
          FMatchLen:= FoundLen;
          exit
        end;
      until not FRegex.ExecNext(OptBack);
  except
    on E: ERegExpr do
    begin
      //just supress exception
      //it may be 'stack overflow' if '.+:\s*$' is used on huge line
    end;
  end;
end;

function TATTextFinder.GetRegexReplacement: UnicodeString;
begin
  if OptRegexSubst and (StrReplace<>'') then
    Result:= FRegex.Substitute(StrReplace)
  else
    Result:= StrReplace;
end;

{
The VS Code's logic is:
- If the original string contains only upper-case or only lower-case characters,
  the result will be either all upper-case or all lower-case characters:
  "ABCDE" -> replace with "xyz" -> "XYZ" (preserving all upper-case);
  "abcde" -> replace with "xYz" -> "xyz" (preserving all lower-case).
- The case of the first character in the original string is always preserved:
  if it is upper-case, the first character in the result will be upper-case;
  if it is lower-case, the first character in the result will be lower-case.
  "Abcde" -> replace with "xyz" -> "Xyz" (preserving the first upper-case);
  "abcde" -> replace with "Xyz" -> "xyz" (preserving the first lower-case).
- In case of a mixed-case original string, the result follows the case of
  characters in the replacing string, excluding the very first character of
  the original string that always preserves its original case.
  "ABcde" -> replace with "xyZ" -> "XyZ" (preserving the first upper-case);
  "abCDE" -> replace with "XYz" -> "xYz" (preserving the first lower-case).
}
function TATTextFinder.GetPreserveCaseReplacement(const AFromText: UnicodeString): UnicodeString;
type
  TLetterCase = (Unknown, Lower, Upper, AsIs);
var
  inputLen: Integer;
  numLetters: Integer;
  numUpperCaseLetters: Integer;
  firstLetterCase: TLetterCase;
  i: Integer;
begin
  if StrReplace = '' then
    exit('');

  firstLetterCase := TLetterCase.Unknown;
  numLetters := 0;
  numUpperCaseLetters := 0;
  inputLen := Length(AFromText);
  i := 1;
  while i <= inputLen do
  begin
    if IsWordChar(AFromText[i]) then
      break
    else
      Inc(i); // skipping non-word characters
  end;
  while i <= inputLen do
  begin
    if TCharacter.IsLetter(AFromText[i]) then
    begin
      Inc(numLetters);
      if TCharacter.IsUpper(AFromText[i]) then // upper-case letter
      begin
        Inc(numUpperCaseLetters);
        if firstLetterCase = TLetterCase.Unknown then firstLetterCase := TLetterCase.Upper;
      end
      else // lower-case letter
      begin
        if firstLetterCase = TLetterCase.Unknown then firstLetterCase := TLetterCase.Lower;
      end
    end
    else // not a letter
    begin
      if firstLetterCase = TLetterCase.Unknown then firstLetterCase := TLetterCase.AsIs;
    end;
    Inc(i);
  end;

  if numLetters = 0 then // no letters, replace as is
    Result := StrReplace
  else if numUpperCaseLetters = numLetters then // only upper-case letters
    Result := UnicodeUpperCase(StrReplace)
  else if numUpperCaseLetters = 0 then // only lower-case letters
    Result := UnicodeLowerCase(StrReplace)
  else
  begin
    Result := StrReplace;
    if firstLetterCase = TLetterCase.Upper then
      Result[1] := TCharacter.ToUpper(Result[1])
    else if firstLetterCase = TLetterCase.Lower then
      Result[1] := TCharacter.ToLower(Result[1])
  end
end;

function TATTextFinder.IsProgressNeeded(ANewPos: integer): boolean;
begin
  if OptDisableOnProgress then
    Exit(false);
  Result:= Abs(FProgressPrev-ANewPos) >= FProgressDelta;
  if Result then
    FProgressPrev:= ANewPos;
end;


procedure TATEditorFinder.DoCollect_Usual(AList: TATFinderResults; out AListCount: integer;
  AWithEvent, AWithConfirm: boolean);
var
  St: TATStrings;
  IndexLineMax: integer;
  PosStart, PosEnd: TPoint;
  bOk, bContinue: boolean;
  Res: TATFinderResult;
  Fr: TATEditorFragment;
  SFirstLoopedLine: UnicodeString = '';
  SFirstLoopedLineIndex: integer = -1;
  SReplacement: UnicodeString = '';
begin
  if Assigned(AList) then
    AList.Clear;
  AListCount:= 0;

  if StrFind='' then exit;

  St:= Editor.Strings;
  IndexLineMax:= St.Count-1;
  if IndexLineMax<0 then exit;
  InitProgress;

  if Length(FFragments)=0 then
  begin
    PosStart.X:= 0;
    PosStart.Y:= 0;
    PosEnd.Y:= IndexLineMax;
    PosEnd.X:= St.LinesLen[IndexLineMax];
  end
  else
  begin
    Fr:= CurrentFragment;
    PosStart.X:= Fr.X1;
    PosStart.Y:= Fr.Y1;
    PosEnd.X:= Fr.X2;
    PosEnd.Y:= Fr.Y2;
  end;

  repeat
    if Application.Terminated then Break;
    if not St.IsIndexValid(PosStart.Y) then Break;

    if PosStart.Y<>SFirstLoopedLineIndex then
    begin
      SFirstLoopedLineIndex:= PosStart.Y;
      SFirstLoopedLine:= St.Lines[SFirstLoopedLineIndex];
    end;
    if not FindMatch_InEditor(PosStart, PosEnd, AWithEvent, SFirstLoopedLine) then Break;

    if FMatchEdPos.X < St.LinesLen[FMatchEdPos.Y] then
    begin
      PosStart.X:= FMatchEdEnd.X;
      PosStart.Y:= FMatchEdEnd.Y;
    end
    else
    begin
      PosStart.X:= 0;
      PosStart.Y:= FMatchEdPos.Y+1;
    end;

    if AWithConfirm then
    begin
      bOk:= true;
      bContinue:= true;
      DoConfirmReplace(FMatchEdPos, FMatchEdEnd, bOk, bContinue, SReplacement);
      if not bContinue then exit;
      if not bOk then Continue;
    end;

    Res.Init(FMatchEdPos, FMatchEdEnd);

    if Assigned(AList) then
      AList.Add(Res);
    Inc(AListCount);

    if IsProgressNeeded(FMatchEdPos.Y) then
      if Assigned(FOnProgress) then
      begin
        bOk:= true;
        FOnProgress(Self, FMatchEdPos.Y, IndexLineMax, bOk);
        if not bOk then Break;
      end;
  until false;
end;


procedure TATEditorFinder.DoCollect_Regex(AList: TATFinderResults; out AListCount: integer;
  AFromPos: integer; AWithEvent, AWithConfirm, AReplace: boolean);
var
  NMaxPos: integer;
  bOk, bContinue: boolean;
  Res: TATFinderResult;
  PosBegin, PosEnd: TPoint;
  SReplacement: UnicodeString = '';
begin
  if Assigned(AList) then
    AList.Clear;
  AListCount:= 0;

  if StrFind='' then exit;
  if StrText='' then exit;
  InitRegex;
  NMaxPos:= Editor.Strings.Count-1;
  if NMaxPos<0 then exit;

  try
    if (FCachedText<>StrFind) or
      (FCachedOptCase<>OptCase) then
    begin
      FCachedText:= StrFind;
      FCachedOptCase:= OptCase;
      FRegex.ModifierI:= not OptCase;
      FRegex.Expression:= StrFind;
      FRegex.Compile;
      FRegexBad:= false;
    end
    else
    //previous call was failed to compile?
    if FRegexBad then exit;
  except
    on e: Exception do
    begin
      FRegexBad:= true;
      FRegexErrorMsg:= e.Message;
      exit;
    end;
  end;

  FRegex.InputString:= StrText;
  try
    if not FRegex.ExecPos(AFromPos) then exit;
  except
    on E: ERegExpr do
      exit;
  end;

  PosBegin:= ConvertBufferPosToCaretPos(FRegex.MatchPos[0]);
  PosEnd:= ConvertBufferPosToCaretPos(FRegex.MatchPos[0]+FRegex.MatchLen[0]);

  bOk:= true;
  bContinue:= true;

  if bOk then
    if not CheckTokensEd(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y) then
      bOk:= false;

  if bOk and AWithConfirm then
  begin
    DoConfirmReplace(PosBegin, PosEnd, bOk, bContinue, SReplacement);
    if not bContinue then exit;
  end;

  if bOk then
  begin
    Res.Init(PosBegin, PosEnd);
    if AReplace and OptRegexSubst and (StrReplace<>'') then
      Res.Replacement:= GetRegexReplacement();

    if Assigned(AList) then
      AList.Add(Res);
    Inc(AListCount);

    FMatchPos:= FRegex.MatchPos[0];
    FMatchLen:= FRegex.MatchLen[0];
    DoOnFound(AWithEvent);
  end;

 try
  while FRegex.ExecNext do
  begin
    PosBegin:= ConvertBufferPosToCaretPos(FRegex.MatchPos[0]);
    PosEnd:= ConvertBufferPosToCaretPos(FRegex.MatchPos[0]+FRegex.MatchLen[0]);

    if Application.Terminated then exit;

    if not CheckTokensEd(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y) then Continue;

    if AWithConfirm then
    begin
      DoConfirmReplace(PosBegin, PosEnd, bOk, bContinue, SReplacement);
      if not bContinue then exit;
      if not bOk then Continue;
    end;

    Res.Init(PosBegin, PosEnd);
    if AReplace and OptRegexSubst and (StrReplace<>'') then
      Res.Replacement:= GetRegexReplacement();

    if Assigned(AList) then
      AList.Add(Res);
    Inc(AListCount);

    FMatchPos:= FRegex.MatchPos[0];
    FMatchLen:= FRegex.MatchLen[0];
    DoOnFound(AWithEvent);

    if IsProgressNeeded(Res.PosBegin.Y) then
      if Assigned(FOnProgress) then
      begin
        bOk:= true;
        FOnProgress(Self, Res.PosBegin.Y, NMaxPos, bOk);
        if not bOk then exit;
      end;
  end;
 except
   on E: ERegExpr do
     exit;
 end;
end;

function TATEditorFinder.DoCount_InFragment(AWithEvent: boolean): integer;
begin
  if OptRegex then
    DoCollect_Regex(nil, Result, 1, AWithEvent, false, false)
  else
    DoCollect_Usual(nil, Result, AWithEvent, false);
end;

{ TATEditorFinder }

procedure TATEditorFinder.UpdateFinderCarets(ASimpleAction: boolean);
var
  St: TATStrings;
  Caret: TATCaretItem;
  iCaret, NLen: integer;
begin
  if Assigned(Editor) then
    St:= Editor.Strings
  else
    St:= nil;

  if (St=nil) or (St.Count=0) then
  begin
    FinderCarets.Clear;
    FinderCarets.Add(0, 0);
    FinderCaretsSel.Clear;
    FPlaceMarker:= false;
    Exit
  end;

  if FVirtualCaretsAsString='' then
    FinderCarets.Assign(Editor.Carets);

  FPlaceMarker:= ASimpleAction and OptInSelection and FinderCarets.IsSelection;

  FinderCarets.GetSelections(FinderCaretsSel);

  //fix carets if after line-end,
  //to fix bug with find-previous when caret is after line-end
  for iCaret:= 0 to FinderCarets.Count-1 do
  begin
    Caret:= FinderCarets[iCaret];
    if St.IsIndexValid(Caret.PosY) then
    begin
      NLen:= St.LinesLen[Caret.PosY];
      if Caret.PosX>NLen then
        Caret.PosX:= NLen;
    end
    else
    begin
      Caret.PosY:= St.Count-1;
      Caret.PosX:= St.LinesLen[Caret.PosY];
      Caret.EndX:= -1;
      Caret.EndY:= -1;
      Continue;
    end;

    if St.IsIndexValid(Caret.EndY) then
    begin
      NLen:= St.LinesLen[Caret.EndY];
      if Caret.EndX>NLen then
        Caret.EndX:= NLen;
    end
    else
    begin
      Caret.EndY:= -1;
      Caret.EndX:= -1;
    end;
  end;
end;

procedure TATEditorFinder.SetVirtualCaretsAsString(const AValue: string);
begin
  if FVirtualCaretsAsString=AValue then exit;
  FVirtualCaretsAsString:= AValue;
  FinderCarets.AsString:= AValue;
end;

procedure TATEditorFinder.ClearMatchPos;
begin
  inherited;
  FMatchEdPos:= Point(-1, -1);
  FMatchEdEnd:= Point(-1, -1);
end;

procedure TATEditorFinder.UpdateBuffer_FromText(const AText: UnicodeString);
begin
  if not OptRegex then
    raise Exception.Create('Finder UpdateBuffer called for non-regex mode');

  FBuffer.SetupSlow(AText);
  StrText:= AText;
end;

procedure TATEditorFinder.UpdateBuffer_FromStrings(AStrings: TATStrings);
var
  Lens: array of integer;
  i: integer;
begin
  if not OptRegex then
    raise Exception.Create('Finder UpdateBuffer called for non-regex mode');

  SetLength(Lens{%H-}, AStrings.Count);
  for i:= 0 to Length(Lens)-1 do
    Lens[i]:= AStrings.LinesLen[i];
  FBuffer.Setup(AStrings.TextString_Unicode, Lens);
  StrText:= FBuffer.FText;
end;

procedure TATEditorFinder.UpdateBuffer;
var
  Fr: TATEditorFragment;
begin
  Fr:= CurrentFragment;
  if Fr.Inited then
    UpdateBuffer_FromText(Editor.Strings.TextSubstring(Fr.X1, Fr.Y1, Fr.X2, Fr.Y2))
  else
    UpdateBuffer_FromStrings(Editor.Strings);
end;

procedure TATEditorFinder.UpdateFragments;
begin
  DoFragmentsClear;
  if OptInSelection then
    DoFragmentsInit;
end;


constructor TATEditorFinder.Create;
begin
  inherited;

  Editor:= nil;
  FBuffer:= TATStringBuffer.Create;
  FSkipLen:= 0;
  FFragments:= nil;
  FFragmentIndex:= 0;
  FinderCarets:= TATCarets.Create;
  //FReplacedAtEndOfText:= false;
  FMaxLineLen:= MaxInt;
  FEnableCaretEvent:= true;
  FIsSearchWrapped:= false;

  OptFromCaret:= false;
  OptConfirmReplace:= false;
  OptInSelection:= false;
  OptPutBackwardSelection:= false;
  OptPreserveCase:= false;

  FIndentVert:= -5;
  FIndentHorz:= 10;
end;

destructor TATEditorFinder.Destroy;
begin
  Editor:= nil;
  DoFragmentsClear;
  FinderCaretsSel.Clear;
  FreeAndNil(FinderCarets);
  FFragments:= nil;
  FreeAndNil(FBuffer);
  FreeAndNil(FFindAllCache);
  inherited;
end;

function TATEditorFinder.GetEnableChangeEvent: boolean;
begin
  Result:= Editor.Strings.EnabledChangeEvents;
end;

procedure TATEditorFinder.SetEnableChangeEvent(AValue: boolean);
begin
  Editor.Strings.EnabledChangeEvents:= AValue;
end;

function TATEditorFinder.ConfirmWrappedSearch: boolean;
var
  Str: string;
begin
  if not OptWrappedConfirm then
    exit(false);
  if not Assigned(MsgBox_InFinder) then
    exit(false);
  if OptBack then
    Str:= msgConfirmWrappedBack
  else
    Str:= msgConfirmWrappedFwd;
  Result:= MsgBox_InFinder(Str, MB_OKCANCEL) = ID_OK;
end;

function TATEditorFinder.DoAction_FindSimple(const APosStart: TPoint): boolean;
var
  St: TATStrings;
  Cnt: integer;
  PosEnd: TPoint;
  bStartAtEdge: boolean;
begin
  UpdateFinderCarets(true);
  if OptRegex then
    raise Exception.Create('Finder FindSimple called in regex mode');

  St:= Editor.Strings;
  Cnt:= St.Count;
  if Cnt=0 then
    Exit(false);
  PosEnd.X:= St.LinesLen[Cnt-1];
  PosEnd.Y:= Cnt-1;
  bStartAtEdge:= (APosStart.X=0) and (APosStart.Y=0);
  FIsSearchWrapped:= false;
  if not St.IsIndexValid(APosStart.Y) then
    Exit(false);

  BeginTiming;
  Result:= FindMatch_InEditor(APosStart, PosEnd, false, St.Lines[APosStart.Y]);
  if not Result and OptWrapped and not bStartAtEdge then
  begin
    Result:= FindMatch_InEditor(Point(0, 0), APosStart, false, St.Lines[0]);
    FIsSearchWrapped:= true;
  end;
  EndTiming;
end;

function TATEditorFinder.ConvertBufferPosToCaretPos(APos: integer): TPoint;
var
  Fr: TATEditorFragment;
begin
  Dec(APos); //was 1-based
  Result:= FBuffer.StrToCaret(APos);

  Fr:= CurrentFragment;
  if Fr.Inited then
  begin
    if Result.Y=0 then
      Inc(Result.X, Fr.X1);
    Inc(Result.Y, Fr.Y1);
  end;
end;

function TATEditorFinder.ConvertCaretPosToBufferPos(APos: TPoint): integer;
var
  Fr: TATEditorFragment;
begin
  Fr:= CurrentFragment;
  if Fr.Inited then
  begin
    if (APos.Y<Fr.Y1) or ((APos.Y=Fr.Y1) and (APos.X<Fr.X1)) then
      Exit(1);
    if (APos.Y>Fr.Y2) then
      Exit(FBuffer.TextLength);
    if (APos.Y=Fr.Y1) then
      Dec(APos.X, Fr.X1);
    Dec(APos.Y, Fr.Y1);
  end;

  Result:= FBuffer.CaretToStr(APos);
  Inc(Result); //was 0-based
end;

function TATEditorFinder.GetOffsetOfCaret: integer;
var
  Pnt: TPoint;
  MarkX, MarkY: integer;
  bMarkerUsed: boolean;
  NDelta: integer;
begin
  bMarkerUsed:= false;
  if FPlaceMarker then
  begin
    GetMarkerPos(MarkX, MarkY);
    if MarkY>=0 then
    begin
      bMarkerUsed:= true;
      Pnt.X:= MarkX;
      Pnt.Y:= MarkY;
    end;
  end;

  if not bMarkerUsed then
  begin
    if FinderCarets.Count>0 then
    begin
      with FinderCarets[0] do
      begin
        Pnt.X:= PosX;
        Pnt.Y:= PosY;
      end
    end
    else
      Pnt:= Point(0, 0);
  end;

  Result:= ConvertCaretPosToBufferPos(Pnt);

  //find-back must goto previous match
  if OptBack then
  begin
    if OptRegex then
      NDelta:= 1
    else
      NDelta:= Length(StrFind);
    Dec(Result, NDelta);
  end;

  if not (OptBack and OptRegex) then
    if Result<1 then
      Result:= 1;
end;

function TATEditorFinder.DoAction_CountAll(AWithEvent: boolean): integer;
var
  i: integer;
begin
  UpdateFinderCarets(false);
  UpdateFragments;
  if OptRegex then
    UpdateBuffer;
  BeginTiming;

  Result:= 0;
  for i:= 0 to Max(0, Length(FFragments)-1) do
  begin
    CurrentFragmentIndex:= i;
    Inc(Result, DoCount_InFragment(AWithEvent));
  end;
  CurrentFragmentIndex:= 0;

  EndTiming;
end;

procedure TATEditorFinder.DoAction_FindAll(AResults: TATFinderResults; AWithEvent: boolean);
var
  TempResults: TATFinderResults;
  NListCount, iFragment: integer;
begin
  BeginTiming;
  UpdateFinderCarets(false);
  UpdateFragments;
  if OptRegex then
    UpdateBuffer;
  TempResults:= TATFinderResults.Create;
  AResults.Clear;
  EnableCaretEvent:= false;

  for iFragment:= 0 to Max(0, Length(FFragments)-1) do
  begin
    CurrentFragmentIndex:= iFragment;

    if OptRegex then
      DoCollect_Regex(TempResults, NListCount, 1, AWithEvent, false, false)
    else
      DoCollect_Usual(TempResults, NListCount, AWithEvent, false);

    AResults.AddList(TempResults);
  end;

  EnableCaretEvent:= true;
  CurrentFragmentIndex:= 0;
  FreeAndNil(TempResults);
  EndTiming;
end;


function TATEditorFinder.IsFindAllCacheValid: boolean;
var
  St: TATStrings;
begin
  Result:= false;
  if FFindAllCache=nil then exit;
  if not FFindAllCacheReusable then exit;
  if Editor=nil then exit;
  St:= Editor.Strings;
  if St=nil then exit;
  //'find in selection' result depends on the live selection state, don't cache it
  if OptInSelection then exit;

  if FFindAllCacheStrFind<>FStrFind then exit;
  if FFindAllCacheOptCase<>OptCase then exit;
  if FFindAllCacheOptWords<>OptWords then exit;
  if FFindAllCacheOptRegex<>OptRegex then exit;
  if FFindAllCacheOptTokens<>OptTokens then exit;
  if FFindAllCacheMaxLineLen<>FMaxLineLen then exit;

  //another document?
  if FFindAllCacheStringsId<>St.InstanceId then exit;
  //text was edited/undone/reloaded?
  if FFindAllCacheStringsVersion<>St.ModifiedVersion then exit;
  if FFindAllCacheStringsCount<>St.Count then exit;

  Result:= true;
end;

procedure TATEditorFinder.ClearFindAllCache;
begin
  FreeAndNil(FFindAllCache);
  FFindAllCacheReusable:= false;
end;

procedure TATEditorFinder.RunFindAll_FillCache;
var
  //note: local names must not shadow inherited members like 'property MatchPos'
  SaveMatchEdPos, SaveMatchEdEnd: TPoint;
  bOldBack, bOldFromCaret,
  bOldCaretEvent, bOldChangeEvent, bOldDisableProgress: boolean;
begin
  ClearFindAllCache;
  if Editor=nil then exit;
  if StrFind='' then exit;

  FFindAllCache:= TATFinderResults.Create;

  SaveMatchEdPos:= FMatchEdPos;
  SaveMatchEdEnd:= FMatchEdEnd;

  bOldBack:= OptBack;
  bOldFromCaret:= OptFromCaret;
  bOldCaretEvent:= FEnableCaretEvent;
  bOldChangeEvent:= GetEnableChangeEvent();
  bOldDisableProgress:= OptDisableOnProgress;
  OptBack:= false;
  OptFromCaret:= false;
  FEnableCaretEvent:= false;
  SetEnableChangeEvent(false);
  OptDisableOnProgress:= true;
  try
    DoAction_FindAll(FFindAllCache, false);
  finally
    OptBack:= bOldBack;
    OptFromCaret:= bOldFromCaret;
    FEnableCaretEvent:= bOldCaretEvent;
    SetEnableChangeEvent(bOldChangeEvent);
    OptDisableOnProgress:= bOldDisableProgress;
  end;

  //avoid scrolling to the last pos of FindAll
  FMatchEdPos:= SaveMatchEdPos;
  FMatchEdEnd:= SaveMatchEdEnd;

  FFindAllCacheSorted:= FFindAllCache.IsSortedByPos();
  //'find in selection' results are limited to current selection fragments,
  //they must not be reused later
  FFindAllCacheReusable:= not OptInSelection;

  FFindAllCacheStrFind:= FStrFind;
  FFindAllCacheOptCase:= OptCase;
  FFindAllCacheOptWords:= OptWords;
  FFindAllCacheOptRegex:= OptRegex;
  FFindAllCacheOptTokens:= OptTokens;
  FFindAllCacheMaxLineLen:= FMaxLineLen;
  FFindAllCacheStringsId:= Editor.Strings.InstanceId;
  FFindAllCacheStringsVersion:= Editor.Strings.ModifiedVersion;
  FFindAllCacheStringsCount:= Editor.Strings.Count;
end;

function TATEditorFinder.GetFindAllMatches: TATFinderResults;
begin
  Result:= nil;
  if Editor=nil then exit;
  if StrFind='' then exit;

  if not IsFindAllCacheValid() then
    RunFindAll_FillCache();

  Result:= FFindAllCache;
end;

function TATEditorFinder.GetFindAllMatchIndex(AX, AY: integer; out AMatchCount: integer): integer;
var
  List: TATFinderResults;
begin
  Result:= -1;
  AMatchCount:= 0;

  List:= GetFindAllMatches();
  if List=nil then exit;

  AMatchCount:= List.Count;
  if FFindAllCacheSorted then
    Result:= List.IndexOfPosBegin_Sorted(AX, AY)
  else
    Result:= List.IndexOfPosBegin(AX, AY);
end;


procedure TATEditorFinder.DoAction_ExtractAll(AWithEvent: boolean; AMatches: TStringList;
  ASorted, ACaseSens: boolean; ADuplicates: TDuplicates);
var
  St: TATStrings;
  ListRes: TATFinderResults;
  Res: TATFinderResult;
  Str: UnicodeString;
  NListCount, i: integer;
begin
  if not OptRegex then
    raise Exception.Create('Finder Extract action called for non-regex mode');
  UpdateFinderCarets(false);
  UpdateBuffer;
  BeginTiming;

  St:= Editor.Strings;
  AMatches.Clear;
  ListRes:= TATFinderResults.Create;
  try
    AMatches.TextLineBreakStyle:= tlbsLF;
    AMatches.Sorted:= ASorted;
    AMatches.Duplicates:= ADuplicates;
    AMatches.CaseSensitive:= ACaseSens;

    DoCollect_Regex(ListRes, NListCount, 1, AWithEvent, false, false);
    for i:= 0 to ListRes.Count-1 do
    begin
      Res:= ListRes[i];
      Str:= St.TextSubstring(
        Res.PosBegin.X,
        Res.PosBegin.Y,
        Res.PosEnd.X,
        Res.PosEnd.Y);
      if Str<>'' then
        AMatches.Add(UTF8Encode(Str));
    end;
  finally
    FreeAndNil(ListRes);
  end;

  EndTiming;
end;

function TATEditorFinder.DoAction_ReplaceAll: integer;
var
  i: integer;
begin
  Result:= 0;
  FReplacedAtLine:= MaxInt;
  BeginTiming;
  if Editor.ModeReadOnly then exit;
  Editor.Strings.SetNewCommandMark;
  EnableChangeEvent:= false; //avoid big slowdown if lexer is set
  EnableCaretEvent:= false;

  UpdateFinderCarets(false);
  UpdateFragments;
  if OptRegex then
    UpdateBuffer;

  if Length(FFragments)=0 then
    Result:= DoReplace_InFragment
  else
  begin
    Result:= 0;
    //always loop downto, coz multiline replacement deletes/adds lines
    for i:= Length(FFragments)-1 downto 0 do
    begin
      CurrentFragmentIndex:= i;
      Inc(Result, DoReplace_InFragment);
    end;
    CurrentFragmentIndex:= 0;
  end;

  EnableCaretEvent:= true;
  EnableChangeEvent:= true;

  if FReplacedAtLine<>MaxInt then
  begin
    Editor.DoEventChange(FReplacedAtLine);
    Editor.DoEventCarets;
  end;

  EndTiming;
end;


function TATEditorFinder.DoReplace_InFragment: integer;
var
  St: TATStrings;
  BufferLine: UnicodeString = '';
  BufferLineIndex: integer = -1;
  bSimpleReplace: boolean;
  //
  procedure FlushBufferLine;
  var
    RepFlags: TReplaceFlags;
    Shift, PosAfter: TPoint;
  begin
    if St.IsIndexValid(BufferLineIndex) then
    begin
      if bSimpleReplace then
      begin
        RepFlags:= [rfReplaceAll];
        if not OptCase then
          Include(RepFlags, rfIgnoreCase);
        BufferLine:= UnicodeStringReplace(BufferLine, StrFind, StrReplace, RepFlags);
      end;
      if Pos(#10, BufferLine)>0 then
        St.TextReplaceRange(0, BufferLineIndex, St.LinesLen[BufferLineIndex], BufferLineIndex, BufferLine, Shift, PosAfter, false)
      else
        St.Lines[BufferLineIndex]:= BufferLine;
    end;
    BufferLineIndex:= -1;
    BufferLine:= '';
  end;
  //
var
  L: TATFinderResults;
  Res: TATFinderResult;
  PosBegin, PosEnd, PosAfter: TPoint;
  SReplacement: UnicodeString;
  NListCount, NLastResult, iResult: integer;
  bOk: boolean;
begin
  Result:= 0;
  St:= Editor.Strings;

  //allow to use UnicodeStringReplace for entire line?
  bSimpleReplace:=
    (not OptRegex) and
    (not OptInSelection) and
    (not OptWords) and
    (not OptPreserveCase) and
    (not OptConfirmReplace) and
    (OptTokens=TATFinderTokensAllowed.All) and
    //search-text must not have problematic chars: small iota with tonos and dialytika (its UnicodeData upcase-data was fixed by hands)
    (OptCase or ( (Pos('ΐ', StrFind)=0) and
                  (Pos('ϊ', StrFind)=0) and
                  (Pos('Ϊ', StrFind)=0)
                ));

  //first, we collect positions of all matches to L,
  //then we do the loop over L and replace all matches there;
  //it allows to correctly consider 'in selection' option

  L:= TATFinderResults.Create;
  try
    if OptRegex then
      DoCollect_Regex(L, NListCount, 1, false, OptConfirmReplace, true)
    else
      DoCollect_Usual(L, NListCount, false, OptConfirmReplace);

    NLastResult:= L.Count-1;
    for iResult:= NLastResult downto 0 do
    begin
      if Application.Terminated then exit;
      Res:= L[iResult];

      PosBegin:= Res.PosBegin;
      PosEnd:= Res.PosEnd;
      if not IsPosSorted(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y, true) then
      begin
        PosBegin:= Res.PosEnd;
        PosEnd:= Res.PosBegin;
      end;

      if OptRegex then
      begin
        if OptRegexSubst and (StrReplace<>'') then
        begin
          SReplacement:= Res.Replacement;
          //bRepWithEol:= bRepWithEol or (Pos(#10, SReplacement)>0);
        end
        else
        begin
          SReplacement:= StrReplace;
        end;
      end
      else if OptPreserveCase then
      begin
        SReplacement:= GetPreserveCaseReplacement(St.TextSubstring(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y));
      end
      else
      begin
        SReplacement:= StrReplace;
      end;

      //for single-line matches:
      //don't replace _in editor_, replace only inside one string,
      //and when we go to another string, put old string to editor.
      //huge speedup for huge one-liners of length 400k, with 20k matches.

      if (PosBegin.Y=PosEnd.Y) then
      begin
        if BufferLineIndex<>PosBegin.Y then
        begin
          FlushBufferLine;
          BufferLineIndex:= PosBegin.Y;
          BufferLine:= St.Lines[BufferLineIndex];
        end;
        if not bSimpleReplace then
          SDeleteAndInsert(BufferLine, PosBegin.X+1, PosEnd.X-PosBegin.X, SReplacement);
      end
      else
      begin
        FlushBufferLine;
        DoReplaceTextInEditor(PosBegin, PosEnd, SReplacement, false, false, PosAfter);
      end;

      Inc(Result);

      if iResult mod cStepForProgress = 0 then
        if Assigned(FOnProgress) then
        begin
          bOk:= true;
          FOnProgress(Self, NLastResult-iResult, NLastResult, bOk);
          if not bOk then Break;
        end;
    end;

    FlushBufferLine;
    FReplacedAtLine:= Min(FReplacedAtLine, PosBegin.Y);

  finally
    FreeAndNil(L);
  end;
end;


procedure TATEditorFinder.DoReplaceTextInEditor(APosBegin, APosEnd: TPoint;
  const AReplacement: UnicodeString; AUpdateBuffer, AUpdateCaret: boolean; out
  APosAfterReplace: TPoint);
var
  Shift: TPoint;
  Strs: TATStrings;
begin
  Strs:= Editor.Strings;
  //FReplacedAtEndOfText:=
  //  (APosEnd.Y>Strs.Count-1) or
  //  ((APosEnd.Y=Strs.Count-1) and (APosEnd.X=Strs.LinesLen[APosEnd.Y]));

  FReplacedAtLine:= Min(FReplacedAtLine, APosBegin.Y);

  Strs.TextReplaceRange(
    APosBegin.X, APosBegin.Y,
    APosEnd.X, APosEnd.Y,
    AReplacement,
    Shift,
    APosAfterReplace,
    true //use grouped undo
    );

  if AUpdateBuffer and OptRegex then
  begin
    UpdateBuffer_FromStrings(Strs);
  end;

  if AUpdateCaret then
    if not OptBack then
    begin
      //correct caret pos
      //e.g. replace "dddddd" to "--": move lefter
      //e.g. replace "ab" to "cd cd": move righter
      PlaceCaret(APosAfterReplace.X, APosAfterReplace.Y);
    end;
end;

function TATEditorFinder.GetOffsetStartPos: integer;
begin
  if OptFromCaret then
    Result:= GetOffsetOfCaret
  else
  if OptBack then
    Result:= Length(StrText)
  else
    Result:= 1;
end;

procedure TATEditorFinder.DoFixCaretSelectionDirection;
var
  Caret: TATCaretItem;
  X1, Y1, X2, Y2: integer;
  bSel: boolean;
begin
  if FinderCarets.Count=0 then exit;
  Caret:= FinderCarets[0];
  Caret.GetRange(X1, Y1, X2, Y2, bSel);
  if not bSel then exit;

  if OptBack then
  begin
    Caret.PosX:= X1;
    Caret.PosY:= Y1;
    Caret.EndX:= X2;
    Caret.EndY:= Y2;
  end
  else
  begin
    Caret.PosX:= X2;
    Caret.PosY:= Y2;
    Caret.EndX:= X1;
    Caret.EndY:= Y1;
  end;
end;

function TATEditorFinder.CheckTokensEd(AX, AY, AX2, AY2: integer): boolean;
var
  Kind: TATTokenKind;
begin
  if OptInSelection then
  begin
    if FinderCaretsSel.IsRangeSelected(AX, AY, AX2, AY2)<>TATRangeSelection.AllSelected then
      exit(false);
  end;

  if OptTokens=TATFinderTokensAllowed.All then
    exit(true);

  if not Assigned(FOnGetToken) then
    exit(true);

  FOnGetToken(Editor, AX, AY, Kind);
  case OptTokens of
    TATFinderTokensAllowed.OnlyComments:
      Result:= Kind=TATTokenKind.Comment;
    TATFinderTokensAllowed.OnlyStrings:
      Result:= Kind=TATTokenKind.Str;
    TATFinderTokensAllowed.OnlyCommentsAndStrings:
      Result:= Kind<>TATTokenKind.Other; //Kind in [TATTokenKind.Comment, atkString];
    TATFinderTokensAllowed.NoComments:
      Result:= Kind<>TATTokenKind.Comment;
    TATFinderTokensAllowed.NoStrings:
      Result:= Kind<>TATTokenKind.Str;
    TATFinderTokensAllowed.NoCommentsAndStrings:
      Result:= Kind=TATTokenKind.Other; //not (Kind in [TATTokenKind.Comment, atkString]);
  end;
end;

function TATEditorFinder.CheckTokensBuffer(APos1, APos2: integer): boolean;
var
  P1, P2: TPoint;
begin
  P1:= ConvertBufferPosToCaretPos(APos1);
  P2:= ConvertBufferPosToCaretPos(APos2);
  Result:= CheckTokensEd(P1.X, P1.Y, P2.X, P2.Y);
end;

function TATEditorFinder.DoAction_FindOrReplace(AReplace, AForMany: boolean;
  out AChanged: boolean; AUpdateCaret: boolean): boolean;
//label
//  LoopFw;
var
  NMaxFragment: integer;
  i: integer;
  //bWasGoodFragment: boolean;
begin
  Result:= false;
  AChanged:= false;
  FReplacedAtLine:= MaxInt;
  UpdateFinderCarets(true);
  BeginTiming;
  if OptInSelection and not FinderCarets.IsSelection then exit;

  if not Assigned(Editor) then
    raise Exception.Create('Finder.Editor not set');
  if StrFind='' then
    exit; //raise Exception.Create('Finder.StrFind is empty'); //this occurs in real work
  if FinderCarets.Count=0 then
    raise Exception.Create('Finder.FinderCarets is empty');
  if AReplace and Editor.ModeReadOnly then exit;
  if AReplace then
    Editor.Strings.SetNewCommandMark;

  UpdateFragments;
  //EnableCaretEvent:= false; //for usual find-next, we need EnableCaretEvent=True
  DoFixCaretSelectionDirection;

  if not OptInSelection or (Length(FFragments)=0) then
  begin
    Result:= DoFindOrReplace_InFragment(AReplace, AForMany, AChanged, AUpdateCaret);
    //EnableCaretEvent:= true;
    exit
  end;

  NMaxFragment:= Length(FFragments)-1;

  if not OptBack then
  begin
    //bWasGoodFragment:= false;

    //handle OptWrapped #1, Result isn't ready
    //this is to reset special marker, when last match in last selection is: abc[def], ie until selection end
    if OptWrapped then
      if FPlaceMarker then
        if FFragments[NMaxFragment].IsMarkerOnFragmentEnd(Editor) then
        begin
          Editor.Markers.Clear;
          //bWasGoodFragment:= true;
        end;

    //LoopFw:
    for i:= 0 to NMaxFragment do
    begin
      CurrentFragmentIndex:= i;
      Result:= DoFindOrReplace_InFragment(AReplace, AForMany, AChanged, AUpdateCaret);
      if Result then
      begin
        //bWasGoodFragment:= true;
        Break;
      end;
    end;

    {
    removed due to looping forever:
    https://github.com/Alexey-T/CudaText/issues/3006
    http://synwrite.sourceforge.net/forums/viewtopic.php?p=14438#p14438

    //handle OptWrapped #2, "if not Result"
    //this is to reset special marker, when last match in last selection is: abc[def]gh, ie not until selection end
    if OptWrapped and bWasGoodFragment then
      if not Result then
        if FPlaceMarker then
          if CurrentFragmentIndex=NMaxFragment then
          begin
            Editor.Markers.Clear;
            goto LoopFw;
          end;
          }
  end
  else
  begin
    //OptWrap isn't supported for multi-select for backward search yet
    for i:= NMaxFragment downto 0 do
    begin
      CurrentFragmentIndex:= i;
      Result:= DoFindOrReplace_InFragment(AReplace, AForMany, AChanged, AUpdateCaret);
      if Result then Break;
    end;
  end;

  CurrentFragmentIndex:= -1;

  if FReplacedAtLine<>MaxInt then
    Editor.DoEventChange(FReplacedAtLine);

  EnableCaretEvent:= true;
  EndTiming;
end;


function TATEditorFinder.DoFindOrReplace_InFragment(AReplace, AForMany: boolean;
  out AChanged: boolean; AUpdateCaret: boolean): boolean;
begin
  if OptRegex then
    Result:= DoFindOrReplace_Buffered(AReplace, AForMany, AChanged, AUpdateCaret)
  else
    Result:= DoFindOrReplace_InEditor(AReplace, AForMany, AChanged, AUpdateCaret);
end;

function TATEditorFinder.DoFindOrReplace_InEditor(AReplace, AForMany: boolean;
  out AChanged: boolean; AUpdateCaret: boolean): boolean;
var
  Caret: TATCaretItem;
  NLastX, NLastY, NLines: integer;
  PosStart, PosEnd, SecondStart, SecondEnd: TPoint;
  bStartAtEdge: boolean;
  bMarkerFound: boolean;
  Fr: TATEditorFragment;
  MarkX, MarkY: integer;
begin
  Result:= false;
  AChanged:= false;
  FIsSearchWrapped:= false;

  NLines:= Editor.Strings.Count;
  if NLines=0 then exit;
  NLastY:= NLines-1;
  NLastX:= Editor.Strings.LinesLen[NLastY];

  if not OptBack then
  begin
    PosStart.X:= 0;
    PosStart.Y:= 0;
    PosEnd.X:= NLastX;
    PosEnd.Y:= NLastY;
  end
  else
  begin
    PosStart.X:= NLastX;
    PosStart.Y:= NLastY;
    PosEnd.X:= 0;
    PosEnd.Y:= 0;
  end;

  bMarkerFound:= false;
  if OptFromCaret and FPlaceMarker then
  begin
    GetMarkerPos(MarkX, MarkY);
    if MarkY>=0 then
    begin
      bMarkerFound:= true;
      PosStart.X:= MarkX;
      PosStart.Y:= MarkY;
    end;
  end;

  if not bMarkerFound then
  begin
    Fr:= CurrentFragment;
    if Fr.Inited then
    begin
      if not OptBack then
      begin
        PosStart.X:= Fr.X1;
        PosStart.Y:= Fr.Y1;
      end
      else
      begin
        PosStart.X:= Fr.X2;
        PosStart.Y:= Fr.Y2;
      end;
    end
    else
    if OptFromCaret then
    begin
      if FinderCarets.Count=0 then exit;
      Caret:= FinderCarets[0];
      PosStart.X:= Caret.PosX;
      PosStart.Y:= Caret.PosY;
    end;
  end;

  Result:= DoFindOrReplace_InEditor_Internal(AReplace, AForMany, AChanged, PosStart, PosEnd, AUpdateCaret);

  if not OptBack then
    bStartAtEdge:= (PosStart.X=0) and (PosStart.Y=0)
  else
    bStartAtEdge:= (PosStart.X=NLastX) and (PosStart.Y=NLastY);

  if not Result and
    not OptInSelection and
    not bStartAtEdge and
    (OptWrapped or ConfirmWrappedSearch) then
  begin
    FIsSearchWrapped:= true;
    if OptWrapped then
      if Assigned(FOnWrapAtEdge) then
        FOnWrapAtEdge(Self);

    if not OptBack then
    begin
      SecondEnd.X:= PosStart.X;
      SecondEnd.Y:= PosStart.Y;
      SecondStart.X:= 0;
      SecondStart.Y:= 0;
    end
    else
    begin
      SecondEnd.X:= PosStart.X;
      SecondEnd.Y:= PosStart.Y;
      SecondStart.X:= NLastX;
      SecondStart.Y:= NLastY;
    end;

    //same as _buffered version:
    //we must have AReplace=false
    //(if not, need more actions: don't allow to replace in wrapped part if too big pos)
    if DoFindOrReplace_InEditor_Internal(false, AForMany, AChanged, SecondStart, SecondEnd, AUpdateCaret) then
    begin
      Result:= (not OptBack and IsPosSorted(FMatchEdPos.X, FMatchEdPos.Y, PosStart.X, PosStart.Y, false)) or
               (OptBack and IsPosSorted(PosStart.X, PosStart.Y, FMatchEdPos.X, FMatchEdPos.Y, false));
      if not Result then
        ClearMatchPos;
    end;
  end;
end;


function TATEditorFinder.DoFindOrReplace_InEditor_Internal(AReplace, AForMany: boolean;
  out AChanged: boolean; APosStart, APosEnd: TPoint; AUpdateCaret: boolean): boolean;
var
  St: TATStrings;
  ConfirmThis, ConfirmContinue: boolean;
  SReplacement: UnicodeString;
  PosBegin, PosEnd: TPoint;
begin
  Result:= false;
  AChanged:= false;
  ClearMatchPos;
  St:= Editor.Strings;
  if not St.IsIndexValid(APosStart.Y) then Exit;

  Result:= FindMatch_InEditor(APosStart, APosEnd, true, St.Lines[APosStart.Y]);
  if Result then
  begin
    if AUpdateCaret then
      PlaceCaret(FMatchEdPos.X, FMatchEdPos.Y);

    if AReplace then
    begin
      ConfirmThis:= true;
      ConfirmContinue:= true;

      if OptRegex then
      begin
        PosBegin:= FMatchEdPos;
        PosEnd:= FMatchEdEnd;
        if not IsPosSorted(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y, true) then
        begin
          PosBegin:= FMatchEdEnd;
          PosEnd:= FMatchEdPos;
        end;
        SReplacement:= GetRegexReplacement();
      end
      else if OptPreserveCase then
        SReplacement:= GetPreserveCaseReplacement(St.TextSubstring(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y))
      else
        SReplacement:= StrReplace;

      if OptConfirmReplace then
        if Assigned(FOnConfirmReplace) then
          FOnConfirmReplace(Self, FMatchEdPos, FMatchEdEnd, AForMany, ConfirmThis, ConfirmContinue, SReplacement);

      if not ConfirmContinue then
        Exit(false);

      if ConfirmThis then
      begin
        DoReplaceTextInEditor(FMatchEdPos, FMatchEdEnd, SReplacement, true, true, FMatchEdPosAfterRep);
        FSkipLen:= Length(SReplacement)+GetRegexSkipIncrement;
        AChanged:= true;
      end;
    end;

    if AUpdateCaret then
    begin
      if AReplace then
        //don't select
        //PlaceCaret(FMatchEdPos.X, FMatchEdPos.Y) //bad: cudatext.finder_proc(.. FINDER_REP_ALL_EX) won't go to next
        PlaceCaret(FMatchEdEnd.X, FMatchEdEnd.Y)
      else
      if OptBack and OptPutBackwardSelection then
        PlaceCaret(FMatchEdPos.X, FMatchEdPos.Y, FMatchEdEnd.X, FMatchEdEnd.Y)
      else
        PlaceCaret(FMatchEdEnd.X, FMatchEdEnd.Y, FMatchEdPos.X, FMatchEdPos.Y);
    end;
  end;
end;

function TATEditorFinder.DoFindOrReplace_Buffered(AReplace, AForMany: boolean;
  out AChanged: boolean; AUpdateCaret: boolean): boolean;
var
  NStartPos: integer;
  bStartAtEdge: boolean;
begin
  Result:= false;
  AChanged:= false;
  //FReplacedAtEndOfText:= false;
  FIsSearchWrapped:= false;

  UpdateBuffer;

  NStartPos:= GetOffsetStartPos;
  if (NStartPos<0) and OptBack then
    Result:= false
  else
    Result:= DoFindOrReplace_Buffered_Internal(AReplace, AForMany, AChanged, NStartPos, AUpdateCaret);

  if not OptBack then
    bStartAtEdge:= NStartPos<=0
  else
    bStartAtEdge:= NStartPos>=Length(StrText);

  if not Result and
    not OptInSelection and
    not bStartAtEdge and
    (OptWrapped or ConfirmWrappedSearch) then
    begin
      FIsSearchWrapped:= true;
      if OptWrapped then
        if Assigned(FOnWrapAtEdge) then
          FOnWrapAtEdge(Self);

      //we must have AReplace=false
      //(if not, need more actions: don't allow to replace in wrapped part if too big pos)
      //
      if DoFindOrReplace_Buffered_Internal(false, AForMany, AChanged,
        IfThen(not OptBack, 1, Length(StrText)),
        AUpdateCaret) then
      begin
        Result:= (not OptBack and (FMatchPos<NStartPos)) or
                 (OptBack and (FMatchPos>NStartPos));
        if not Result then
          ClearMatchPos;
      end;
    end;
end;


function TATEditorFinder.DoFindOrReplace_Buffered_Internal(AReplace, AForMany: boolean;
  out AChanged: boolean; AStartPos: integer; AUpdateCaret: boolean): boolean;
  //function usually called 1 time in outer func,
  //or 1-2 times if OptWrap=true
var
  PosBegin, PosEnd: TPoint;
  ConfirmThis, ConfirmContinue: boolean;
  SReplacement: UnicodeString;
begin
  AChanged:= false;
  Result:= FindMatch_Regex(AStartPos);

  FSkipLen:= FMatchLen+GetRegexSkipIncrement;

  if Result then
  begin
    PosBegin:= ConvertBufferPosToCaretPos(FMatchPos);
    PosEnd:= ConvertBufferPosToCaretPos(FMatchPos+FMatchLen);
    if AUpdateCaret then
      PlaceCaret(PosBegin.X, PosBegin.Y);

    if AReplace then
    begin
      ConfirmThis:= true;
      ConfirmContinue:= true;

      if OptRegex then
        SReplacement:= GetRegexReplacement()
      else if OptPreserveCase then
        SReplacement:= GetPreserveCaseReplacement(FBuffer.SubString(FMatchPos, FMatchLen))
      else
        SReplacement:= StrReplace;

      if OptConfirmReplace then
        if Assigned(FOnConfirmReplace) then
          FOnConfirmReplace(Self, PosBegin, PosEnd, AForMany, ConfirmThis, ConfirmContinue, SReplacement);

      if not ConfirmContinue then
        Exit(false);

      if ConfirmThis then
      begin
        DoReplaceTextInEditor(PosBegin, PosEnd, SReplacement, true, true, FMatchEdPosAfterRep);
        FSkipLen:= Length(SReplacement)+GetRegexSkipIncrement;
        AChanged:= true;
      end;
    end;

    if AUpdateCaret then
    begin
      if AReplace then
        //don't select
        PlaceCaret(PosBegin.X, PosBegin.Y)
      else
      if OptBack and OptPutBackwardSelection then
        PlaceCaret(PosBegin.X, PosBegin.Y, PosEnd.X, PosEnd.Y)
      else
        PlaceCaret(PosEnd.X, PosEnd.Y, PosBegin.X, PosBegin.Y);
    end;
  end;
end;

function TATEditorFinder.IsSelStartsAtMatch: boolean;
var
  X1, Y1, X2, Y2: integer;
  SSelText: UnicodeString;
begin
  Result:= false;
  GetEditorSelRange(X1, Y1, X2, Y2, SSelText);
  if SSelText='' then exit;

  //FMatchEd* are set even in OptRegex mode
  Result:= (
    (FMatchEdPos.X=X1) and
    (FMatchEdPos.Y=Y1) and
    (FMatchEdEnd.X=X2) and
    (FMatchEdEnd.Y=Y2)
    );
  if Result then exit;

  if not FPlaceMarker then
    Result:= SSelText=StrFind;
end;

procedure TATEditorFinder.PlaceCaret(APosX, APosY: integer; AEndX: integer;
  AEndY: integer);
const
  cTag = 100;
var
  NLineLen: integer;
begin
  if FPlaceMarker then
  begin
    if APosY=AEndY then
      NLineLen:= AEndX-APosX
    else
      NLineLen:= 0;
    Editor.Markers.Clear;
    Editor.Markers.Add(
      Point(APosX, APosY),
      Point(0, 0),
      TATMarkerTags.Init(cTag, 0),
      nil,
      TATMarkerMicromapMode.TextOnly,
      NLineLen
      );
  end
  else
  begin
    Editor.DoCaretSingle(APosX, APosY, AEndX, AEndY);
    if EnableCaretEvent then
      Editor.DoEventCarets;

    //solve CudaText issue #3261:
    Editor.ActionAddJumpToUndo(Point(APosX, APosY));
  end;
end;

function TATEditorFinder.FixRegexGroupsForSelection(AX, AY: integer): boolean;
//CudaText issue #6723 (regex + immediate search broken):
//DoAction_ReplaceSelected() calls Substitute() which reads group bounds
//of the last successful Exec*() call of FRegex. No Exec is done for the
//selected text there, so group data is left from an earlier find-next;
//with 'Im' (immediate find) on, that action could be a failed find-next
//(ClearMatches zeroes group bounds, all $N are empty) or find-next of
//another match, so $1..$N expanded to empty/garbage text.
//Fix: exec the regex EXACTLY at the selected match position, using
//ExecPos() with ATryOnce=True (TRegExpr.MatchAtOnePos fast-path), which
//tests the match at one position only and does not scan the document
//('Replace' button must be fast on huge files too).
var
  NPos: integer;
begin
  Result:= false;
  if not OptRegex then exit;
  if StrText='' then exit;
  if StrFind='' then exit;
  InitRegex;

  //buffer must be synced with editor text (it's also synced by callers,
  //but e.g. after DoHiAll the finder state is not guaranteed)
  UpdateBuffer;

  NPos:= ConvertCaretPosToBufferPos(Point(AX, AY));
  //regex offsets are 1-based
  if NPos<1 then
    NPos:= 1;

  try
    //ATryOnce=True: match only at NPos, like anchor \G;
    //on success GrpBounds are filled for exactly this match,
    //on failure ClearMatches keeps them zeroed (safe)
    Result:= FRegex.ExecPos(NPos, true, false);
  except
    on E: Exception do
      Result:= false;
  end;

  if Result then
  begin
    //group bounds now belong to the match at selection start;
    //sync FMatchPos/FMatchLen/FMatchEdPos/FMatchEdEnd with it
    FMatchPos:= FRegex.MatchPos[0];
    FMatchLen:= FRegex.MatchLen[0];
    DoOnFound(false);
  end
  else
    ClearMatchPos;
end;

function TATEditorFinder.DoAction_ReplaceSelected(AUpdateCaret: boolean): boolean;
var
  Caret: TATCaretItem;
  X1, Y1, X2, Y2: integer;
  SSelText, SNew: UnicodeString;
  bSel: boolean;
begin
  Result:= false;
  FReplacedAtLine:= MaxInt;
  BeginTiming;
  if Editor.ModeReadOnly then exit;
  Editor.Strings.SetNewCommandMark;

  UpdateFinderCarets(true);
  if OptInSelection and not FinderCarets.IsSelection then exit;
  UpdateFragments;

  if not IsSelStartsAtMatch then
  begin
    if OptRegex then
      DoFindOrReplace_Buffered(false, false, bSel, AUpdateCaret)
    else
      DoFindOrReplace_InEditor(false, false, bSel, AUpdateCaret);
    exit;
  end;

  GetEditorSelRange(X1, Y1, X2, Y2, SSelText);
  if (Y2<0) then exit;

  if not FPlaceMarker then
  begin
    Caret:= FinderCarets[0];
    Caret.EndX:= -1;
    Caret.EndY:= -1;
  end;

  if OptRegex then
    //CudaText issue #6723:
    //Substitute() reads group bounds (GrpBounds) of the last successful
    //Exec*() call, but code above doesn't run any Exec here; it relies on
    //group data left by the previous find-next action. With 'Im' (immediate
    //find) enabled, that previous action could be a FAILED find-next
    //(ClearMatches zeroes group bounds) or a find-next of another match
    //(e.g. after Hi-All/DoHiAll runs), so $1..$N expanded to empty/garbage.
    //Fix: exec the regex exactly at the selected match position (ExecPos
    //with ATryOnce=True, no document scan), to fill group bounds for
    //exactly the selected match before Substitute().
    if not FixRegexGroupsForSelection(X1, Y1) then exit;

  if OptRegex then
    SNew:= GetRegexReplacement()
  else if OptPreserveCase then
    SNew:= GetPreserveCaseReplacement(SSelText)
  else
    SNew:= StrReplace;

  DoReplaceTextInEditor(
    Point(X1, Y1),
    Point(X2, Y2),
    SNew, true, true, FMatchEdPosAfterRep);
  Result:= true;

  if FReplacedAtLine<>MaxInt then
    Editor.DoEventChange(FReplacedAtLine);

  EndTiming;
end;


constructor TATTextFinder.Create;
begin
  StrText:= '';
  FStrFind:= '';
  FStrReplace:= '';
  OptBack:= false;
  OptCase:= false;
  OptWords:= false;
  OptRegex:= false;
  OptRegexSubst:= true;
  OptWrapped:= false;
  OptWrappedConfirm:= true;
  OptTokens:= TATFinderTokensAllowed.All;
  ClearMatchPos;

  FRegex:= nil;
end;

destructor TATTextFinder.Destroy;
begin
  if Assigned(FRegex) then
    FreeAndNil(FRegex);

  inherited Destroy;
end;

procedure TATTextFinder.InitRegex;
begin
  if FRegex=nil then
  begin
    FRegex:= TRegExpr.Create;
    FRegex.ModifierS:= false;
    FRegex.ModifierM:= true;
  end;
end;

function TATTextFinder.FindMatch_Regex(AStartPos: integer): boolean;
begin
  Result:= false;
  if StrText='' then Exit;
  if StrFind='' then Exit;

  if OptRegex then
  begin
    if not (OptBack and OptRegex) then
    begin
      //Assert(AStartPos>0, 'FindMatch_Regex: bad AStartPos=0');
      if AStartPos<1 then
        AStartPos:= 1;
    end;

    Result:= DoFind_Regex(AStartPos);
    if Result then
      DoOnFound(true);
  end
  else
    raise Exception.Create('Finder.FindMatch_Regex called for non-regex');
end;

procedure TATEditorFinder.DoOnFound(AWithEvent: boolean);
begin
  if OptRegex then
  begin
    FMatchEdPos:= ConvertBufferPosToCaretPos(FMatchPos);
    FMatchEdEnd:= ConvertBufferPosToCaretPos(FMatchPos+FMatchLen);
  end;

  if AWithEvent then
    if Assigned(FOnFound) then
      FOnFound(Self, FMatchEdPos, FMatchEdEnd);
end;

function TATEditorFinder.GetRegexSkipIncrement: integer;
//this is to solve loop-forever if regex "$" or "\b" replaced-all to eg "==="
//(need to skip one more char)
begin
  if OptRegex and (FMatchLen=0) then
    Result:= 1
  else
    Result:= 0;
end;

procedure TATEditorFinder.DoFragmentsInit;
var
  Sel: TATCaretSelection;
  i: integer;
begin
  DoFragmentsClear;
  if Editor=nil then exit;

  SetLength(FFragments, Length(FinderCaretsSel.Data));
  for i:= 0 to High(FinderCaretsSel.Data) do
  begin
    Sel:= FinderCaretsSel.Data[i];
    FFragments[i].Init(Sel.PosX, Sel.PosY, Sel.EndX, Sel.EndY);
  end;

  //debug
  //DoFragmentsShow;
end;

function TATEditorFinder.DoFragmentsShow: string;
var
  Fr: TATEditorFragment;
  S: string;
  i: integer;
begin
  S:= '';
  for i:= 0 to Length(FFragments)-1 do
  begin
    Fr:= FFragments[i];
    S:= S +
      Format(#10'--[%d:%d .. %d:%d]-----'#10, [Fr.Y1, Fr.X1, Fr.Y2, Fr.X2]);
  end;
  Result:= S;
end;

procedure TATEditorFinder.DoFragmentsClear;
begin
  FFragments:= nil;
  FFragmentIndex:= -1;
end;

function TATEditorFinder.CurrentFragment: TATEditorFragment;
begin
  Result.Init(-1, -1, -1, -1);
  if OptInSelection then
    if (FFragmentIndex>=0) and (FFragmentIndex<Length(FFragments)) then
      Result:= FFragments[FFragmentIndex];
end;

procedure TATEditorFinder.SetFragmentIndex(AValue: integer);
var
  Fr: TATEditorFragment;
begin
  if FFragmentIndex=AValue then Exit;
  if (AValue>=0) and (AValue<Length(FFragments)) then
  begin
    FFragmentIndex:= AValue;
    Fr:= FFragments[FFragmentIndex];
    if OptRegex then
      UpdateBuffer_FromText(Editor.Strings.TextSubstring(Fr.X1, Fr.Y1, Fr.X2, Fr.Y2));
  end;
end;

function TATEditorFinder.GetFragmentsTouched: boolean;
var
  Fr1, Fr2: TATEditorFragment;
  i: integer;
begin
  Result:= false;
  for i:= 0 to Length(FFragments)-2 do
  begin
    Fr1:= FFragments[i];
    Fr2:= FFragments[i+1];
    if Fr1.Y2=Fr2.Y1 then Exit(true);
  end;
end;

procedure TATEditorFinder.DoConfirmReplace(APos, AEnd: TPoint;
  var AConfirmThis, AConfirmContinue: boolean;
  var AReplacement: UnicodeString);
begin
  AConfirmThis:= true;
  AConfirmContinue:= true;

  if Assigned(FOnConfirmReplace) then
  begin
    PlaceCaret(APos.X, APos.Y);
    FOnConfirmReplace(Self, APos, AEnd, true, AConfirmThis, AConfirmContinue, AReplacement);
  end;
end;

function IsFinderWholeWordRange(const S: UnicodeString; APos1, APos2: integer): boolean; inline;
// APos1 - index of 1st word char
// APos2 - index after last word char
// dont do "if IsWordChar(i)=IsWordChar(i+1)", which gives False for position inside non-word chars
begin
  if (APos1>1) then
  begin
    if IsWordChar(S[APos1-1]) and IsWordChar(S[APos1]) then
      exit(false);
  end;
  if (APos2<=Length(S)) then
  begin
    if IsWordChar(S[APos2-1]) and IsWordChar(S[APos2]) then
      exit(false);
  end;
  Result:= true;
end;

function TATEditorFinder.FindMatch_InEditor(APosStart, APosEnd: TPoint;
  AWithEvent: boolean;
  const AFirstLoopedLine: UnicodeString): boolean;
var
  PartCount: integer;
  ListParts, ListLooped: TATUnicodeStringArray;
  SLinePartW, SLineLoopedW: UnicodeString;
  SLinePart_Len, SLineLooped_Len: integer;
  //---------
  function _GetLenLooped(AIndex: integer): integer; inline;
  begin
    if (PartCount=1) or (AIndex=0) then
      Result:= Length(SLineLoopedW)
    else
    if AIndex<Length(ListLooped) then
      Result:= Length(ListLooped[AIndex])
    else
      Result:= 0;
  end;
  //---------
  function _GetLenPart(AIndex: integer): integer; inline;
  begin
    if (PartCount=1) or (AIndex=0) then
      Result:= SLinePart_Len
    else
    if AIndex<Length(ListParts) then
      Result:= Length(ListParts[AIndex])
    else
      Result:= 0;
  end;
  //---------
  function _CompareParts_ByLen: boolean;
  var
    i: integer;
  begin
    Result:= false;
    for i:= 1 to PartCount-2 do
      if _GetLenLooped(i)<>_GetLenPart(i) then exit;
    if _GetLenLooped(PartCount-1)<_GetLenPart(PartCount-1) then exit;
    Result:= true;
  end;
  //---------
  function _CompareParts_Back(AEndOffset: integer): boolean;
  var
    S1, S2: UnicodeString;
    i: integer;
  begin
    Result:= false;

    //compare 1st part
    S1:= SLinePartW;
    S2:= SLineLoopedW;
    if Length(S1)>Length(S2) then exit;

    if PartCount=1 then
    begin
      //test 1st part at given offset
      //S1='' - search-string ends with EOL and search is backward
      if not STestStringMatch(S1, S2, AEndOffset-Length(S1), OptCase) then exit;
    end
    else
    begin
      //test 1st part at begin
      //S1='' - search-string ends with EOL and search is backward
      if not STestStringMatch(S1, S2, 1, OptCase) then exit;

      //test middle parts
      for i:= 1 to PartCount-2 do
      begin
        S1:= ListParts[i];
        S2:= ListLooped[i];
        if Length(S1)<>Length(S2) then exit;
        if not STestStringMatch(S1, S2, 1, OptCase) then exit;
      end;

      //test last part at end
      S1:= ListParts[PartCount-1];
      S2:= ListLooped[PartCount-1];
      if Length(S1)>Length(S2) then exit;
      if not STestStringMatch(S1, S2, Length(S2)-Length(S1)+1, OptCase) then exit;
    end;

    Result:= true;
  end;
  //---------
  function _GetLineToTest: UnicodeString; inline;
  begin
    if PartCount=1 then
      Result:= SLineLoopedW
    else
      Result:= StringArray_GetText(ListLooped);
  end;
  //
var
  Strs: TATStrings;
  SFind, SLineToTest: UnicodeString;
  NLineCount: integer;
  NLen, NStartOffset, NEndOffset: integer;
  IndexLine, IndexChar, IndexLineMax, i: integer;
  FoundPos, FoundEnd: TPoint;
  bLineMustBeUnicode: boolean;
  bOk: boolean;
begin
  Result:= false;
  if StrFind='' then Exit;

  Strs:= Editor.Strings;

  NLineCount:= Strs.Count;
  if NLineCount=0 then exit;
  if APosStart.Y>=NLineCount then exit;
  if APosEnd.Y>=NLineCount then
    APosEnd.Y:= NLineCount-1;

  if OptCase then
    SFind:= FStrFind
  else
    SFind:= FStrFind_Upper;

  StringArray_SetFromString(ListParts, SFind, OptBack);
  PartCount:= Length(ListParts);
  if PartCount=0 then exit;
  ListLooped:= nil;

  SLinePartW:= ListParts[0];
  SLinePart_Len:= Length(SLinePartW);

  //don't check unicode for multi-line StrFind
  //(entire StrFind can be unicode, but individual parts can be ascii)
  bLineMustBeUnicode:= FStrFindUnicode and (PartCount<=1);

  InitProgress;
  IndexLineMax:= Strs.Count-PartCount;
  if IndexLineMax<0 then exit;

    if not OptBack then
    //forward search
      for IndexLine:= APosStart.Y to APosEnd.Y do
      begin
        NLen:= Strs.LinesLen[IndexLine];
        if NLen<SLinePart_Len then Continue;
        if NLen>FMaxLineLen then Continue;

        if bLineMustBeUnicode then
          if Strs.LinesAscii[IndexLine] then Continue;

        if IsProgressNeeded(IndexLine) then
          if Assigned(FOnProgress) then
          begin
            if Application.Terminated then exit;
            bOk:= true;
            FOnProgress(Self, IndexLine, IndexLineMax, bOk);
            if not bOk then Break;
          end;

        if IndexLine=APosStart.Y then //helps much for 'find all' in huge line len=400K with 20K matches
          SLineLoopedW:= AFirstLoopedLine
        else
          SLineLoopedW:= Strs.Lines[IndexLine];
        SLineLooped_Len:= Length(SLineLoopedW);

        if PartCount>1 then
        begin
          SetLength(ListLooped, PartCount);
          ListLooped[0]:= SLineLoopedW;
          for i:= 1 to PartCount-1 do
            if Strs.IsIndexValid(IndexLine+i) then
              ListLooped[i]:= Strs.Lines[IndexLine+i]
            else
            begin
              SetLength(ListLooped, i);
              Break
            end;
        end;

        //quick check by len
        if SLineLooped_Len<SLinePart_Len then Continue;
        if PartCount>1 then
          if not _CompareParts_ByLen then Continue;

        SLineToTest:= _GetLineToTest;

        //exact search
        if IndexLine=APosStart.Y then
          NStartOffset:= APosStart.X
        else
          NStartOffset:= 0;

        if IndexLine=APosEnd.Y then
          NEndOffset:= Min(Max(0, APosEnd.X-1), Max(0, SLineLooped_Len-SLinePart_Len))
        else
          NEndOffset:= Max(0, SLineLooped_Len-SLinePart_Len);

        for IndexChar:= NStartOffset to NEndOffset do
        begin
          bOk:= STestStringMatch(SFind, SLineToTest, IndexChar+1, OptCase);
          //consider whole words (only for single line)
          if bOk and OptWords and (PartCount=1) then
            bOk:= IsFinderWholeWordRange(SLineLoopedW, IndexChar+1, IndexChar+1+SLinePart_Len);

          FoundPos.Y:= IndexLine;
          FoundPos.X:= IndexChar;
          FoundEnd.Y:= IndexLine+PartCount-1;
          if PartCount=1 then
            FoundEnd.X:= IndexChar+SLinePart_Len
          else
            FoundEnd.X:= _GetLenPart(PartCount-1);

          //consider syntax-elements
          if bOk then
            bOk:= CheckTokensEd(FoundPos.X, FoundPos.Y, FoundEnd.X, FoundEnd.Y);
          if bOk then
          begin
            FMatchEdPos:= FoundPos;
            FMatchEdEnd:= FoundEnd;
            DoOnFound(AWithEvent);
            Exit(true);
          end;
        end;
      end
    else
    //backward search
      for IndexLine:= APosStart.Y downto APosEnd.Y do
      begin
        NLen:= Strs.LinesLen[IndexLine];
        if NLen<SLinePart_Len then Continue;
        if NLen>FMaxLineLen then Continue;

        if bLineMustBeUnicode then
          if Strs.LinesAscii[IndexLine] then Continue;

        if IsProgressNeeded(IndexLine) then
          if Assigned(FOnProgress) then
          begin
            if Application.Terminated then exit;
            bOk:= true;
            FOnProgress(Self, IndexLineMax-IndexLine, IndexLineMax, bOk);
            if not bOk then Break;
          end;

        if IndexLine=APosStart.Y then //helps much for 'find all' in huge line len=400K with 20K matches
          SLineLoopedW:= AFirstLoopedLine
        else
          SLineLoopedW:= Strs.Lines[IndexLine];
        SLineLooped_Len:= Length(SLineLoopedW);

        if PartCount>1 then
        begin
          SetLength(ListLooped, PartCount);
          ListLooped[0]:= SLineLoopedW;
          for i:= 1 to PartCount-1 do //store ListLooped as reversed
            if Strs.IsIndexValid(IndexLine-i) then
              ListLooped[i]:= Strs.Lines[IndexLine-i]
            else
            begin
              SetLength(ListLooped, i);
              Break
            end;
        end;

        //quick check by len
        if SLineLooped_Len<SLinePart_Len then Continue;
        if PartCount>1 then
          if not _CompareParts_ByLen then Continue;

        //exact search
        if IndexLine=APosStart.Y then
          NStartOffset:= APosStart.X
        else
          NStartOffset:= SLineLooped_Len;

        if IndexLine=APosEnd.Y then
          NEndOffset:= APosEnd.X
        else
          NEndOffset:= 0;

        //for PartCount>1 must be single compare
        for IndexChar:= IfThen(PartCount=1, NStartOffset+1, SLinePart_Len) downto NEndOffset+SLinePart_Len do
        begin
          bOk:= _CompareParts_Back(IndexChar);
          //consider whole words (only for single line)
          if bOk and OptWords and (PartCount=1) then
            bOk:= IsFinderWholeWordRange(SLineLoopedW, IndexChar-SLinePart_Len, IndexChar);

          if PartCount=1 then
          begin
            FoundEnd.Y:= IndexLine;
            FoundEnd.X:= IndexChar-1;
            FoundPos.Y:= IndexLine;
            FoundPos.X:= IndexChar-1-SLinePart_Len;
          end
          else
          begin
            FoundPos.Y:= IndexLine;
            FoundPos.X:= SLinePart_Len;
            FoundEnd.Y:= IndexLine-PartCount+1;
            FoundEnd.X:= Strs.LinesLen[FoundEnd.Y] - _GetLenPart(PartCount-1);
          end;

          //check syntax-elements
          if bOk then
            bOk:= CheckTokensEd(FoundPos.X, FoundPos.Y, FoundEnd.X, FoundEnd.Y);
          if bOk then
          begin
            FMatchEdPos:= FoundPos;
            FMatchEdEnd:= FoundEnd;
            DoOnFound(AWithEvent);
            Exit(true);
          end;
        end;
      end
end;

procedure TATEditorFinder.InitProgress;
begin
  if Assigned(Editor) and not OptRegex then
    FProgressDelta:= Max(Editor.Strings.Count div 20, 2)
  else
    FProgressDelta:= 100;
end;

procedure TATEditorFinder.Clear;
begin
  FStrFind:= '';
  FStrReplace:= '';
  StrText:= '';

  OptBack:= false;
  OptWords:= false;
  OptCase:= false;
  OptRegex:= false;
  OptWrapped:= false;
  OptWrappedConfirm:= true;
  OptTokens:= TATFinderTokensAllowed.All;

  OptFromCaret:= false;
  OptConfirmReplace:= false;
  OptInSelection:= false;
  OptPutBackwardSelection:= false;

  ClearFindAllCache;
  Editor:= nil;
  ClearMatchPos;

  if Assigned(FRegex) then
  begin
    FRegex.Expression:= '';
    FRegex.InputString:= '';
  end;

  if Assigned(FBuffer) then
    FBuffer.Clear;

  FIsSearchWrapped:= false;
  FSkipLen:= 0;
  FMaxLineLen:= MaxInt;
  DoFragmentsClear;
  FinderCarets.Clear;
  FinderCaretsSel.Clear;

  FIndentVert:= -5;
  FIndentHorz:= 10;

  FDataString:= '';
  FCallbackString:= '';
end;

procedure TATEditorFinder.GetMarkerPos(out AX, AY: integer);
var
  Mark: TATMarkerItem;
  Caret: TATCaretItem;
  Sel: TATCaretSelection;
  MarkX, MarkY: integer;
  X1, Y1, X2, Y2: integer;
  bSel: boolean;
  i: integer;
begin
  AX:= -1;
  AY:= -1;

  if Editor.Markers.Count<>1 then
  begin
    if FinderCarets.Count=0 then exit;
    Caret:= FinderCarets[0];
    Caret.GetRange(X1, Y1, X2, Y2, bSel);
    if bSel then
    begin
      AX:= X1;
      AY:= Y1;
    end;
    exit;
  end;

  Mark:= Editor.Markers[0];
  MarkX:= Mark.PosX;
  MarkY:= Mark.PosY;
  if OptBack then
    Inc(MarkX, Mark.LineLen);

  if FinderCaretsSel.IsPosSelected(MarkX, MarkY) then
  begin
    AX:= MarkX;
    AY:= MarkY;
    exit;
  end;

  //if marker is not in selection, find first selection _after_ the marker,
  //and return it's left side
  for i:= 0 to High(FinderCaretsSel.Data) do
  begin
    Sel:= FinderCaretsSel.Data[i];
    if IsPosSorted(MarkX, MarkY, Sel.PosX, Sel.PosY, false) then
    begin
      AX:= Sel.PosX;
      AY:= Sel.PosY;
      exit;
    end;
  end;
end;

procedure TATEditorFinder.GetEditorSelRange(out AX1, AY1, AX2, AY2: integer;
  out ASelText: UnicodeString);
var
  Mark: TATMarkerItem;
  Caret: TATCaretItem;
  bSel: boolean;
begin
  AX1:= -1;
  AY1:= -1;
  AX2:= -1;
  AY2:= -1;
  ASelText:= '';

  if FPlaceMarker then
  begin
    if Editor.Markers.Count<>1 then exit;
    Mark:= Editor.Markers[0];
    if Mark.LineLen=0 then exit;
    AX1:= Mark.PosX;
    AY1:= Mark.PosY;
    AX2:= Mark.PosX+Mark.LineLen;
    AY2:= Mark.PosY;
    if Mark.LineLen<0 then
      SwapInt(AX1, AX2);
  end
  else
  begin
    if FinderCarets.Count<>1 then exit;
    Caret:= FinderCarets[0];
    Caret.GetRange(AX1, AY1, AX2, AY2, bSel);
    if not bSel then exit;
  end;

  ASelText:= Editor.Strings.TextSubstring(AX1, AY1, AX2, AY2);
end;


function TATEditorFinder.DoAction_HighlightAllEditorMatches(
  AColorBorder: TColor;
  AStyleBorder: TATLineStyle;
  ATagValue: Int64;
  AMaxLines: integer): integer;
var
  St: TATStrings;
  Results: TATFinderResults;
  Res: TATFinderResult;
  PosX, PosY, SelX, SelY: integer;
  AttrRec: TATLinePart;
  bMatchVisible: boolean;
  iRes, iLine: integer;
const
  MicromapMode: TATMarkerMicromapMode = TATMarkerMicromapMode.TextAndMicromap;
  MicromapColumnTag = 1;
begin
  Result:= 0;
  BeginTiming;
  if Editor=nil then exit;
  bMatchVisible:= false;
  if StrFind='' then exit;
  St:= Editor.Strings;
  if St.Count=0 then exit;
  if St.Count>=AMaxLines then exit;

  Results:= TATFinderResults.Create;
  try
    try
      OptDisableOnProgress:= true; //fix CudaText flickering on scrolling (Win64, Qt5), CudaText issue #5679
      DoAction_FindAll(Results, false);
      OptDisableOnProgress:= false;
      Result:= Results.Count;
    except
      exit;
    end;
    if Results.Count=0 then exit;

    AttrRec:= Default(TATLinePart);
    AttrRec.ColorBG:= clNone;
    AttrRec.ColorFont:= clNone;
    AttrRec.ColorBorder:= AColorBorder;
    AttrRec.BorderDown:= AStyleBorder;
    AttrRec.BorderLeft:= AStyleBorder;
    AttrRec.BorderRight:= AStyleBorder;
    AttrRec.BorderUp:= AStyleBorder;

    for iRes:= 0 to Results.Count-1 do
    begin
      Res:= Results[iRes];

      if not bMatchVisible then
        if Editor.IsPosInVisibleArea(Res.PosBegin.X, Res.PosBegin.Y) then
          bMatchVisible:= true;

      //single line attrib
      if Res.PosBegin.Y=Res.PosEnd.Y then
      begin
        PosX:= Res.PosBegin.X;
        PosY:= Res.PosBegin.Y;
        SelY:= 0;
        SelX:= Abs(Res.PosEnd.X-Res.PosBegin.X);
        if SelX=0 then Continue; //don't add attrib for zero-len match
        Editor.Attribs.Add(
          Point(PosX, PosY),
          Point(SelX, SelY),
          TATMarkerTags.Init(ATagValue, MicromapColumnTag),
          @AttrRec,
          MicromapMode
          );
      end
      else
      //multi-line attrib
      //add N attribs per each line of a match
      for iLine:= Res.PosBegin.Y to Res.PosEnd.Y do
        if St.IsIndexValid(iLine) then
        begin
          PosY:= iLine;
          SelY:= 0;
          //attr on first line
          if iLine=Res.PosBegin.Y then
          begin
            PosX:= Res.PosBegin.X;
            SelX:= St.LinesLen[iLine];
          end
          else
          //attr in final line
          if iLine=Res.PosEnd.Y then
          begin
            PosX:= 0;
            SelX:= Res.PosEnd.X;
          end
          else
          //attr on middle line
          begin
            PosX:= 0;
            SelX:= St.LinesLen[iLine];
          end;

          Editor.Attribs.Add(
            Point(PosX, PosY),
            Point(SelX, SelY),
            TATMarkerTags.Init(ATagValue, MicromapColumnTag),
            @AttrRec,
            MicromapMode
            );
        end;
    end;
  finally
    FreeAndNil(Results);
  end;

  Editor.Update; //CudaText issue #3441
  EndTiming;
end;

procedure TATEditorFinder.BeginTiming;
begin
  FLastTick:= GetTickCount64;
  FLastActionTime:= 0;
end;

procedure TATEditorFinder.EndTiming;
begin
  FLastActionTime:= GetTickCount64-FLastTick;
end;

end.
