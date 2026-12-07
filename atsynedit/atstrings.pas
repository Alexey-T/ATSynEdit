{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATStrings;

{$mode objfpc}{$H+}
{$ModeSwitch advancedrecords}
{$ScopedEnums on}
{$MinEnumSize 1}

interface

uses
  {$ifdef windows} Windows, {$endif}
  SysUtils, Classes, Graphics, Forms,
  ATStringProc,
  ATStringProc_UTF8Detect,
  ATStringProc_UTF8Decode,
  ATStrings_Undo,
  ATSynEdit_fgl,
  ATSynEdit_Gaps,
  ATSynEdit_Bookmarks,
  ATSynEdit_Gutter_Decor,
  ATSynEdit_Commands,
  ATSynEdit_Globals,
  EncConv;

type
  TATIntegerList = specialize TFPGList<integer>;

type
  EEditorTooLongLine = class(Exception);
  EEditorUserStopped = class(Exception);

type
  TATLineIndentKind = (
    Other,
    Spaces,
    Tabs
    );

  TATLineSeparator = (
    None,
    Top,
    Bottom
    );

  TATFileEncoding = (
    ANSI,
    UTF8,
    UTF16LE,
    UTF16BE,
    UTF32LE,
    UTF32BE
    );

  TATBlockChangeKind = (
    DeleteLines,
    InsertLines,
    DeleteColumn,
    InsertColumn
  );

type
  {
  2026.09: performance fix (word-wrap). Structural line changes, which were made
  in TATStrings since the last TATSynEdit.UpdateWrapInfo() call, are recorded
  here as a short list of simple ops. Wrap-info update can apply these ops
  incrementally (shift line indexes, recalc wrap only for new lines), instead
  of the full recalculation of WrapInfo for all editor lines (which is very
  slow for big documents, e.g. CudaText test: 300K lines, DEL of 200K lines
  with word-wrap enabled takes ~6 sec, UNDO takes ~60 sec).
  Ops are recorded in TATStrings.DoEventChange() for events Added/Deleted.
  Each op is expressed in line indexes of the document state BEFORE the op.
  Ops list is cleared when editor applies it in UpdateWrapInfo(), or when
  wrapping falls back to the full recalculation.
  }
  TATWrapStructOpKind = (
    Inserted,
    Deleted
    );

  TATWrapStructOp = record
    Kind: TATWrapStructOpKind;
    Line: SizeInt; //first line of the range, in coordinates before the op
    Count: SizeInt; //number of inserted/deleted lines
    Hashes: array of QWord; //for Kind=Deleted: hash of each deleted line's text
    HashesAll: boolean; //True when Hashes[] covers all Count lines (enables wrap-cache reuse on undo)
  end;

  TATWrapStructOpArray = array of TATWrapStructOp;

const
  ATStrings_MaxWrapStructOps = 8;
    //if more structural ops are made before UpdateWrapInfo() applies them,
    //tracking is marked "complex" and full recalculation is used
  ATStrings_MaxWrapStructHashes = 2*1024*1024;
    //hard limit of stored deleted-lines hashes (16 MB of QWords); ops with
    //more deleted lines get HashesAll=False (no wrap-cache reuse for them)

const
  cEncodingSize: array[TATFileEncoding] of integer = (1, 1, 2, 2, 4, 4);

type
  TATTrimSpaces = (
    Left,
    Right,
    All
    );

type
  TATLineFlag = (
    Unknown,
    No,
    Yes
    );

  TATStringsSortAction = (
    Asc,
    Desc,
    AscNoCase,
    DescNoCase
    );

type
  { TATStringItem }

  TATBits2 = 0..3;
  TATStringItem_FoldFrom = 0..255; //8 bits should be enougth

  TATStringItemEx = bitpacked record
    Ends: TATBits2; //line-endings (LF/CR/CRLF/none)
    State: TATBits2; //line-state (normal/modified/saved...)
    HasTab: TATBits2; //string has tab-char
    HasAsciiNoTabs: TATBits2; //string has only ASCII-chars without tab-char
    FoldFrom_0,
    FoldFrom_1: TATStringItem_FoldFrom;
      //state of partial folding:
      //0: line not folded
      //>0: line folded from this char-pos
    Wide: boolean; //string is actually a UnicodeString packed into AnsiString
    Updated: boolean; //string was changed by last editing operations
    Sep: TATBits2; //kind of separator line near StringItem; not used in CudaText
    Hidden_0, Hidden_1: boolean; //line is fully hidden by folding
  end;

  TATStringItem = packed record
  private
    function GetLine: UnicodeString;
    function GetLineEnds: TATLineEnds;
    function GetLineState: TATLineState;
    procedure SetLineW(const S: UnicodeString);
    procedure SetLineA(const S: string; AllowBadCharsOfLen1: boolean);
  public
    Buf: string;
    Ex: TATStringItemEx;
    function CharLen: SizeInt;
    property Line: UnicodeString read GetLine write SetLineW;
    property LineState: TATLineState read GetLineState;
    property LineEnds: TATLineEnds read GetLineEnds;
    function LineSubLen(AFrom, ALen: SizeInt): SizeInt;
    function LineSub(AFrom, ALen: SizeInt): UnicodeString;
    function LineSubBuf(AFrom, ALen: SizeInt; ADest: PWideChar): SizeInt;
    procedure LineToBuffer(OtherBuf: PWideChar);
    function CharAt(AIndex: SizeInt): WideChar;
    function CharAt_Fast(AIndex: SizeInt): WideChar; inline; //don't have range checks
    function HasTab: boolean;
    function HasAsciiNoTabs: boolean;
    procedure Init(const S: string; AEnd: TATLineEnds; AllowBadCharsOfLen1: boolean);
    procedure Init(const S: UnicodeString; AEnd: TATLineEnds);
    //2026.09.11 (CudaText perf): Init() for a line which the caller has already
    //checked to be pure ASCII (byte<128), it skips the IsStringWithUnicode()
    //re-scan in SetLineA(); used by the loading code, which scans buffer bytes
    //for EOL chars anyway
    procedure InitAscii(const S: string; AEnd: TATLineEnds);
    procedure LineStateToChanged;
    procedure LineStateToSaved; inline;
    procedure LineStateToNone; inline;
    function IsFake: boolean; inline;
    procedure GetIndentProp(out ACharCount: SizeInt; out AKind: TATLineIndentKind);
    function CharLenWithoutSpace: SizeInt;
    function IsBlank: boolean;
  end;
  PATStringItem = ^TATStringItem;

  { TATStringItemList }

  TATStringItemList = class(TFPSList)
  public
    constructor Create;
    function GetItem(AIndex: SizeInt): PATStringItem;
    procedure Deref(Item: Pointer); override; overload;
    procedure SortRange(L, R: SizeInt; Compare: TFPSListCompareFunc);
  end;

type
  TATStringsProgressKind = (
    None,
    Loading,
    Saving
    );

  TATLoadStreamOption = (
    FromUTF8, // Stream already has UTF8 encoding, so we can load it faster.
    AllowBadCharsOfLen1, // Ignore incorrect UTF8 sequences of length=1. Otherwise, raise exception.
    KeepScroll // Keep vertical scroll position in editor after stream is loaded.
    );
  TATLoadStreamOptions = set of TATLoadStreamOption;

type
  TATStringsGetCarets = function: TATPointPairArray of object;
  TATStringsGetMarkers = function: TATMarkerMarkerArray of object;
  TATStringsGetAttribs = function: TATMarkerAttribArray of object;
  TATStringsSetCarets = procedure(const ACarets: TATPointPairArray) of object;
  TATStringsSetMarkers = procedure(const AMarkers: TATMarkerMarkerArray) of object;
  TATStringsSetAttribs = procedure(const AMarkers: TATMarkerAttribArray) of object;
  TATStringsChangeLogEvent = procedure(Sender: TObject; ALine: SizeInt) of object;
  TATStringsChangeExEvent = procedure(Sender: TObject; AChange: TATLineChangeKind; ALine, AItemCount, ALineCount: SizeInt) of object;
  TATStringsChangeBlockEvent = procedure(Sender: TObject; const AStartPos, AEndPos: TPoint; 
                                 AChange: TATBlockChangeKind; ABlock: TStringList) of object;
  TATStringsUndoBeforeEvent = procedure(Sender: TObject; AX, AY: SizeInt; var ABlockEvent: boolean) of object;
  TATStringsUndoAfterEvent = procedure(Sender: TObject; AX, AY: SizeInt) of object;
  TATStringsUnfoldLineEvent = procedure(Sender: TObject; ALine: SizeInt) of object;
  TATStringsProgressEvent = procedure(Sender: TObject; var ACancel: boolean) of object;

type
  { TATStrings }

  TATStrings = class
  private
    FList: TATStringItemList;
    FIndexesOfEditedLines: TATIntegerList;
    FEnableCachedWrapinfoUpdate: boolean;
    FWrapStructOps: TATWrapStructOpArray;
    FWrapStructComplex: boolean;
    FGaps: TATGaps;
    FBookmarks: TATBookmarks;
    FBookmarks2: TATBookmarks;
    FGutterDecor1: TATGutterDecor;
    FGutterDecor2: TATGutterDecor;
    FUndoList,
    FRedoList: TATUndoList;
    FRunningUndoOrRedo: TATEditorRunningUndoOrRedo;
    FCommandCode: integer;
    FUndoLimit: integer;
    FEndings: TATLineEnds;
    FEncoding: TATFileEncoding;
    FEncodingDetect: boolean;
    FEncodingDetectDefaultUtf8: boolean;
    FEncodingCodepage: TEncConvId;
    FModified: boolean;
    FModifiedRecent: boolean;
    FModifiedVersion: Int64;
    FInstanceId: QWord;
    FSaveSignUtf8: boolean;
    FSaveSignWide: boolean;
    FReadOnly: boolean;
    FUndoAfterSave: boolean;
    FUndoGroupCounter: integer;
    FOneLine: boolean;
    FProgressValue: SizeInt;
    FProgressKind: TATStringsProgressKind;
    FOnGetCaretsArray: TATStringsGetCarets;
    FOnGetCaretsArray2: TATStringsGetCarets;
    FOnGetMarkersArray: TATStringsGetMarkers;
    FOnGetMarkersArray2: TATStringsGetMarkers;
    FOnGetAttribsArray: TATStringsGetAttribs;
    FOnSetCaretsArray: TATStringsSetCarets;
    FOnSetCaretsArray2: TATStringsSetCarets;
    FOnSetMarkersArray: TATStringsSetMarkers;
    FOnSetMarkersArray2: TATStringsSetMarkers;
    FOnSetAttribsArray: TATStringsSetAttribs;
    FOnProgress: TATStringsProgressEvent;
    FOnChangeLog: TATStringsChangeLogEvent;
    FOnChangeEx: TATStringsChangeExEvent;
    FOnChangeEx2: TATStringsChangeExEvent;
    FOnUndoBefore: TATStringsUndoBeforeEvent;
    FOnUndoAfter: TATStringsUndoAfterEvent;
    FOnUndoTooLongLine: TATStringsUndoAfterEvent;
    FOnChangeBlock: TATStringsChangeBlockEvent;
    FOnUnfoldLine: TATStringsUnfoldLineEvent;
    FChangeBlockActive: boolean;
      //to use with OnChangeBlock:
      //indicates that program can ignore separate line changes in OnChange,
      //because OnChangeBlock is called for all lines at once
    FLastCommandChangedLines: integer;
    FEnabledBookmarksUpdate: boolean;
    FEnabledChangeEvents: boolean;
    FEnabledCaretsInUndo: boolean;
    FCountAtPostCaretsUpdate: integer;
      //2026.10 (CudaText #6249): count of FUndoList items, when post-carets were
      //stored into trailing items last time (in StorePostCaretsInUndoItems from
      //ActionSaveLastEditionPos). Items at indexes >= this value were added after
      //that, i.e. they belong to the just-finished command, and get ItemCaretsPost.
    FLoadingForcedANSI: boolean;
    FLoadingFromStream: boolean;
    FLastUndoY: SizeInt;

    function Compare_Asc(Key1, Key2: Pointer): Integer;
    function Compare_AscNoCase(Key1, Key2: Pointer): Integer;
    function Compare_Desc(Key1, Key2: Pointer): Integer;
    function Compare_DescNoCase(Key1, Key2: Pointer): Integer;
    procedure StorePostCaretsInUndoItems(const ACarets: TATPointPairArray);
      //2026.10 (CudaText #6249): stores 'carets after command' into undo-items,
      //which the just-finished command added (VS Code 'afterCursorState')
    procedure AddUndoItem(AAction: TATEditAction; AIndex: SizeInt;
      const AText: atString; AEnd: TATLineEnds; ALineState: TATLineState;
      ACommandCode: integer);
    procedure AddUndoItemEx(AAction: TATEditAction; AIndex: SizeInt;
      const AText: atString; AEnd: TATLineEnds; ALineState: TATLineState;
      ACommandCode: integer;
      const ACarets, ACarets2: TATPointPairArray;
      const AMarkers, AMarkers2: TATMarkerMarkerArray;
      const AAttribs: TATMarkerAttribArray;
      AArraysDisabled: boolean = false);
    function DebugText: string;
    function IsFilled: boolean;
    procedure DoFinalizeSaving;
    function GetCaretsArray: TATPointPairArray;
    function GetCaretsArray2: TATPointPairArray;
    function GetMarkersArray: TATMarkerMarkerArray;
    function GetMarkersArray2: TATMarkerMarkerArray;
    function GetAttribsArray: TATMarkerAttribArray;
    function GetLine(AIndex: SizeInt): atString;
    function GetLineAscii(AIndex: SizeInt): boolean;
    function GetLineBlank(AIndex: SizeInt): boolean;
    function GetLineEnd(AIndex: SizeInt): TATLineEnds;
    function GetLineFoldFrom(ALine, AClient: SizeInt): SizeInt;
    function GetLineHasTab(AIndex: SizeInt): boolean;
    function GetLineHasAsciiNoTabs(AIndex: SizeInt): boolean;
    function GetLineHidden(ALine, AClient: SizeInt): boolean;
    function GetLineSep(AIndex: SizeInt): TATLineSeparator;
    function GetLineState(AIndex: SizeInt): TATLineState;
    function GetLineUpdated(AIndex: SizeInt): boolean;
    function GetLineLen(AIndex: SizeInt): SizeInt;
    function GetLineLenPhysical(AIndex: SizeInt): SizeInt;
    function GetRedoAsString: string;
    function GetRedoCount: integer;
    function GetRedoEmpty: boolean;
    function GetUndoAsString: string;
    function GetUndoCount: integer;
    function GetUndoEmpty: boolean;
    function GetUndoLimit: integer;
    procedure SetCaretsArray(const L: TATPointPairArray);
    procedure SetCaretsArray2(const L: TATPointPairArray);
    procedure SetMarkersArray(const L: TATMarkerMarkerArray);
    procedure SetMarkersArray2(const L: TATMarkerMarkerArray);
    procedure SetAttribsArray(const L: TATMarkerAttribArray);
    procedure SetEndings(AValue: TATLineEnds);
    procedure SetLine(AIndex: SizeInt; const AValue: atString);
    procedure SetLineEnd(AIndex: SizeInt; AValue: TATLineEnds);
    procedure SetLineFoldFrom(AIndexLine, AIndexClient: SizeInt; AValue: SizeInt);
    procedure SetLineHidden(AIndexLine, AIndexClient: SizeInt; AValue: boolean);
    procedure SetLineSep(AIndex: SizeInt; AValue: TATLineSeparator);
    procedure SetLineState(AIndex: SizeInt; AValue: TATLineState);
    procedure SetLineUpdated(AIndex: SizeInt; AValue: boolean);
    procedure DoLoadFromStream(Stream: TStream; AOptions: TATLoadStreamOptions; out AForcedToANSI: boolean);
    //2026.09.11 (CudaText perf): the buffer-parsing core split from DoLoadFromStream:
    //line scanning + items creation + UTF8-to-ANSI fallback + progress events.
    //Lets LoadFromString() parse the string data in-place, without copying the
    //whole text into TMemoryStream + GetMem buffer (2x memcpy of the full text)
    procedure ParseBuffer(ABuf: PAnsiChar; ABufSize, AStreamSize: Int64; ACharSize: SizeInt;
      AOptions: TATLoadStreamOptions; AFirePreProgress: boolean; out AForcedToANSI: boolean);
    procedure DoDetectEndings;
    procedure DoFinalizeLoading;
    procedure ClearLineStates(ASaved: boolean; AFrom: SizeInt=-1; ATo: SizeInt=-1);
    procedure ChangeLineStates(AFrom, ATo: SizeInt);
    procedure SetModified(AValue: boolean);
    procedure SetRedoAsString(const AValue: string);
    procedure SetUndoAsString(const AValue: string);
    procedure SetUndoLimit(AValue: integer);
    procedure UndoSingle_Begin(ACurList: TATUndoList; AAction: TATEditAction;
      ACommandCode: integer; ASoftMarked, AHardMarked, AWithoutPause: boolean;
      const ACarets: TATPointPairArray;
      out AEnableEventAfter: boolean; out AEventX, AEventY: SizeInt);
    procedure UndoSingle_End(ACurList: TATUndoList; ADeleteLast,
      AEnableEventAfter: boolean; AEventX, AEventY: SizeInt);
    function UndoSingle(ACurList: TATUndoList; AGrouped: boolean;
      out ASoftMarked, AHardMarked,
      AHardMarkedNext, AUnmodifiedNext: boolean;
      out ACommandCode: integer;
      out ATickCount: QWord;
      out ALineIndexFailed: integer): boolean;
    function UndoCountRun(ACurList: TATUndoList; AAction: TATEditAction; ALineIndex: SizeInt;
      out AIndexMin: SizeInt): SizeInt;
    function UndoRunInserts(ACurList: TATUndoList; ALineIndex, ACount: SizeInt;
      out ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext: boolean;
      out ACommandCode: integer;
      out ATickCount: QWord;
      out ALineIndexFailed: integer): boolean;
    function UndoRunDeletes(ACurList: TATUndoList; ALineIndex, ACount: SizeInt;
      out ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext: boolean;
      out ACommandCode: integer;
      out ATickCount: QWord;
      out ALineIndexFailed: integer): boolean;
    procedure AddUpdatesAction(ALineIndex: integer; AAction: TATEditAction);
    procedure WrapStructRecord(AKind: TATWrapStructOpKind; ALine, ACount: SizeInt);
    procedure WrapStructShiftEditedIndexes(AKind: TATWrapStructOpKind; ALine, ACount: SizeInt);
    procedure UpdateModified;
    procedure LineInsertToSlot(AIndexForUndoItem, AIndexForLine: SizeInt; const AString: atString);
    //2026.09 (CudaText perf): same, but AString is UTF8 (avoids UTF8Decode
    //for pure-ASCII lines) and undo-item's carets/markers/attribs arrays are
    //passed by caller (captured once for the whole block-insert loop)
    procedure LineInsertToSlotUtf8(AIndexForUndoItem, AIndexForLine: SizeInt; const AString: string;
      AEnd: TATLineEnds;
      const ACarets, ACarets2: TATPointPairArray;
      const AMarkers, AMarkers2: TATMarkerMarkerArray;
      const AAttribs: TATMarkerAttribArray);
    //2026.09.12 (CudaText perf): slot-fill part of LineInsertToSlotUtf8,
    //WITHOUT the undo-item creation - used by LineBlockInsertEnds, which
    //creates all placeholder undo-items with one TATUndoList.AddInsertRun()
    //call before the fill loop
    procedure LineFillSlotUtf8(AIndexForLine: SizeInt; const AString: string; AEnd: TATLineEnds);
  public
    CaretsAfterLastEdition: TATPointPairArray;
    EditingActive: boolean;
    EditingTopLine: SizeInt;
    StringBufferObject: TObject;
    constructor Create(AUndoLimit: integer); virtual;
    destructor Destroy; override;
    procedure Clear(AWithEvent: boolean=true);
    procedure ClearSeparators;
    function Count: SizeInt;
    function IsIndexValid(N: SizeInt): boolean; inline;
    function IsLastLineFake: boolean;
    function IsPosFolded(AX, AY, AIndexClient: SizeInt): boolean;
    function IsSizeBig(const ALimit: SizeInt): boolean;
    procedure LineAddRaw_NoUndo(const S: string; AEnd: TATLineEnds; AllowBadCharsOfLen1: boolean);
    //2026.09.11 (CudaText perf): LineAddRaw_NoUndo() for a line which the caller
    //has already checked to be pure ASCII (byte<128): skips the
    //IsStringWithUnicode() re-scan, which was a notable cost when loading
    //big ASCII files (a full extra pass over all buffer bytes)
    procedure LineAddRaw_NoUndoAscii(const S: string; AEnd: TATLineEnds);
    procedure LineAddRaw_NoUndo(const S: UnicodeString; AEnd: TATLineEnds);
    procedure LineAddRaw(const AString: atString; AEnd: TATLineEnds; AWithEvent: boolean=true);
    procedure LineAdd(const AString: atString);
    procedure LineAddEx(const AString: atString; AEnd: TATLineEnds);
    procedure LineInsertRaw(ALineIndex: SizeInt; const AString: atString; AEnd: TATLineEnds; AWithEvent: boolean=true);
    procedure LineInsertEx(ALineIndex: SizeInt; const AString: atString; AEnd: TATLineEnds; AWithEvent: boolean=true);
    procedure LineInsert(ALineIndex: SizeInt; const AString: atString; AWithEvent: boolean=true);
    procedure LineInsertStrings(ALineIndex: SizeInt; ABlock: TATStrings; AWithFinalEol: boolean); deprecated 'Dont use it, not safe code';
    procedure LineDelete(ALineIndex: SizeInt; AForceLast: boolean=true;
      AWithEvent: boolean=true; AWithUndo: boolean=true);
    procedure LineMove(AIndexFrom, AIndexTo: SizeInt; AWithUndo: boolean=true);
    property Lines[Index: SizeInt]: atString read GetLine write SetLine;
    property LinesAscii[Index: SizeInt]: boolean read GetLineAscii;
    property LinesLen[Index: SizeInt]: SizeInt read GetLineLen;
    property LinesLenPhysical[Index: SizeInt]: SizeInt read GetLineLenPhysical;
    property LinesEnds[Index: SizeInt]: TATLineEnds read GetLineEnd write SetLineEnd;
    property LinesHidden[IndexLine, IndexClient: SizeInt]: boolean read GetLineHidden write SetLineHidden;
    property LinesHasTab[Index: SizeInt]: boolean read GetLineHasTab;
    property LinesHasAsciiNoTabs[Index: SizeInt]: boolean read GetLineHasAsciiNoTabs;
    property LinesBlank[Index: SizeInt]: boolean read GetLineBlank;
    property LinesFoldFrom[IndexLine, IndexClient: SizeInt]: SizeInt read GetLineFoldFrom write SetLineFoldFrom;
    property LinesState[Index: SizeInt]: TATLineState read GetLineState write SetLineState;
    property LinesUpdated[Index: SizeInt]: boolean read GetLineUpdated write SetLineUpdated;
    property LinesSeparator[Index: SizeInt]: TATLineSeparator read GetLineSep write SetLineSep;
    function LineSubLen(ALineIndex, APosFrom, ALen: SizeInt): SizeInt;
    function LineSub(ALineIndex, APosFrom, ALen: SizeInt): atString;
    //2026.09 (CudaText perf): copies a line part into a raw WideChar buffer
    //(caller-provided, no UnicodeString allocation/refcount), returns copied char count
    function LineSubBuf(ALineIndex, APosFrom, ALen: SizeInt; ADest: PWideChar): SizeInt;
    //2026.09.12 (CudaText perf): direct read access to the raw ANSI buffer
    //of an ASCII-stored line (Ex.Wide=false: all bytes <128, chars=bytes),
    //for the word-wrap calculation's raw-byte fast path (ATWrapInfo_CalcLine
    //-> FindWordWrapOffsetBytes): skips the per-part byte-to-WideChar
    //conversion. Returns False for wide-stored lines (P=nil, NLen=0).
    //Valid until the next modification of TATStrings (the wrap calc makes none)
    function LineBytesPtr(ALineIndex: SizeInt; out P: PByte; out NLen: SizeInt): boolean;
    function LineCharAt(ALineIndex, ACharIndex: SizeInt): WideChar;
    procedure GetIndentProp(ALineIndex: SizeInt; out ACharCount: SizeInt; out AKind: TATLineIndentKind);
    function LineLenWithoutSpace(ALineIndex: SizeInt): SizeInt;
    procedure LineBlockDelete(ALine1, ALine2: SizeInt; AForceLast: boolean = true);
    procedure LineBlockInsert(ALineFrom: SizeInt; ANewLines: TStringList);
    //2026.09.12 (CudaText perf): like LineBlockInsert, but lines are created
    //with their final line-endings (AEnds[k], None = document's Endings), so
    //the caller's LinesEnds[] fixup loop becomes a no-op - TextReplaceLines_
    //UTF8 made a ChangeEol undo-item per line when the parsed endings differed
    //from Endings (~1.3s per 1M lines). Undo-items are identical (one Insert
    //placeholder per line), no ChangeEol items are needed: undoing deletes the
    //lines wholesale (mirror-items capture final text+endings at undo time)
    procedure LineBlockInsertEnds(ALineFrom: SizeInt; ANewLines: TStringList;
      const AEnds: array of TATLineEnds);
    function ColumnPosToCharPos(AIndex: SizeInt; AX: SizeInt; ATabHelper: TATStringTabHelper): SizeInt;
    function CharPosToColumnPos(AIndex: SizeInt; AX: SizeInt; ATabHelper: TATStringTabHelper): SizeInt;
    function GetItemPtr(AIndex: SizeInt): PATStringItem;

    property Encoding: TATFileEncoding read FEncoding write FEncoding;
    property EncodingCodepage: TEncConvId read FEncodingCodepage write FEncodingCodepage;
    property EncodingDetect: boolean read FEncodingDetect write FEncodingDetect;
    property EncodingDetectDefaultUtf8: boolean read FEncodingDetectDefaultUtf8 write FEncodingDetectDefaultUtf8;
    property Endings: TATLineEnds read FEndings write SetEndings;
    property LoadingForcedANSI: boolean read FLoadingForcedANSI;
    property LoadingFromStream: boolean read FLoadingFromStream write FLoadingFromStream;
    property IndexesOfEditedLines: TATIntegerList read FIndexesOfEditedLines; //list has line indexes of edited lines; UpdateWrapInfo maybe performs cached update
    property EnableCachedWrapinfoUpdate: boolean read FEnableCachedWrapinfoUpdate write FEnableCachedWrapinfoUpdate; //if False, UpdateWrapInfo cached update will be disabled for the next call

    //2026.09: structural line changes since the last UpdateWrapInfo();
    //used by TATSynEdit.UpdateWrapInfo() for the incremental WrapInfo update
    property WrapStructOps: TATWrapStructOpArray read FWrapStructOps;
    property WrapStructComplex: boolean read FWrapStructComplex;
    procedure WrapStructClear; //forget all recorded ops (used after WrapInfo was fully recalculated, or document was cleared/replaced)
    procedure WrapStructInvalidate; //mark tracking as complex: next UpdateWrapInfo() must fully recalculate (e.g. folding state was changed)
    function GetLineHash(AIndex: SizeInt): QWord; //stable hash of line's raw buffer; used to identify restored-on-undo lines
    property Modified: boolean read FModified write SetModified;
    property ModifiedRecent: boolean read FModifiedRecent write FModifiedRecent;
    property ModifiedVersion: Int64 read FModifiedVersion;
    //unique id of this TATStrings object; unlike the object pointer it's never
    //recycled, so caches can safely detect 'document was replaced by another one'
    property InstanceId: QWord read FInstanceId;
    property OneLine: boolean read FOneLine write FOneLine;
    property ProgressValue: SizeInt read FProgressValue write FProgressValue;
    property ProgressKind: TATStringsProgressKind read FProgressKind write FProgressKind;
    property ChangeBlockActive: boolean read FChangeBlockActive write FChangeBlockActive;
    property EnabledBookmarksUpdate: boolean read FEnabledBookmarksUpdate write FEnabledBookmarksUpdate;
    property EnabledChangeEvents: boolean read FEnabledChangeEvents write FEnabledChangeEvents;
    property EnabledCaretsInUndo: boolean read FEnabledCaretsInUndo write FEnabledCaretsInUndo;
    property Gaps: TATGaps read FGaps;
    property Bookmarks: TATBookmarks read FBookmarks;
    property Bookmarks2: TATBookmarks read FBookmarks2;
    property GutterDecor1: TATGutterDecor read FGutterDecor1 write FGutterDecor1;
    property GutterDecor2: TATGutterDecor read FGutterDecor2 write FGutterDecor2;
    property CommandCode: integer read FCommandCode write FCommandCode; //Affects UndoList/RedoList's items ACommandCode field
    function IsLastFakeLineUnneeded: boolean;
    function IsSavingWithSignature: boolean;
    //actions
    procedure ActionDeleteFakeLine;
    procedure ActionDeleteFakeLineAndFinalEol;
    procedure ActionDeleteDupFakeLines;
    function ActionDeleteAllBlanks: boolean;
    function ActionDeleteAdjacentBlanks: boolean;
    function ActionDeleteAdjacentDups: boolean;
    function ActionDeleteAllDups(AKeepBlanks: boolean): boolean;
    function ActionAddFakeLineIfNeeded: boolean;
    function ActionTrimSpaces(AMode: TATTrimSpaces): boolean;
    function ActionEnsureFinalEol: boolean;
    function ActionFixEolBeforeLast: boolean;
    function ActionTrimFinalEmptyLines: boolean;
    procedure ActionSort(AAction: TATStringsSortAction; AFrom, ATo: SizeInt);
    procedure ActionReverseLines;
    procedure ActionShuffleLines;
    procedure ActionAddJumpToUndo(constref ACaretsArray: TATPointPairArray; ANewCaretPos: TPoint);
    //file
    procedure LoadFromStream(AStream: TStream; AOptions: TATLoadStreamOptions);
    procedure LoadFromFile(const AFilename: string; AOptions: TATLoadStreamOptions);
    procedure LoadFromString(const AText: string);
    procedure LoadFromStrings(AList: TStrings; AEnds: TATLineEnds; AllowBadCharsOfLen1: boolean);
    procedure SaveToStream(AStream: TStream; AEncoding: TATFileEncoding; AWithSignature: boolean);
    procedure SaveToFile(const AFilename: string; AsCopy: boolean=false);
    property SaveSignUtf8: boolean read FSaveSignUtf8 write FSaveSignUtf8;
    property SaveSignWide: boolean read FSaveSignWide write FSaveSignWide;
    //text
    property ReadOnly: boolean read FReadOnly write FReadOnly;
    function TextString_Unicode(AMaxLen: SizeInt=0; AIgnoreLineEnds: boolean=true): UnicodeString;
    procedure TextInsert(AX, AY: SizeInt; const AText: atString; AOverwrite: boolean;
      out AShift, APosAfter: TPoint);
    procedure TextAppend(const AText: atString; out AShift, APosAfter: TPoint);
    procedure TextInsertColumnBlock(AX, AY: SizeInt; ABlock: TATStrings;
      AOverwrite: boolean);
    procedure TextDeleteLeft(AX, AY: SizeInt; ALen: SizeInt; out AShift,
      APosAfter: TPoint; AllowGoToPrevLine: boolean; out ATextChanged: boolean);
    procedure TextDeleteRight(AX, AY: SizeInt; ALen: SizeInt; out AShift,
      APosAfter: TPoint; ACanDelEol: boolean=true);
    function TextDeleteRange(AFromX, AFromY, AToX, AToY: SizeInt; out AShift: TPoint): boolean;
    procedure TextInsertEol(AX, AY: SizeInt; AKeepCaret, ATrimPrevLine: boolean;
      const AStrIndent: atString; out AShift, APosAfter: TPoint);
    procedure TextDeleteLine(AX, AY: SizeInt; out AShift, APosAfter: TPoint);
    procedure TextReplace_OneLine(AY, AX1, AX2: SizeInt; const AText: atString);
    procedure TextReplace_OneLine_ReplaceOneEol(AY, AX1, AX2: SizeInt; const ATextPart1, ATextPart2: atString);
    procedure TextReplaceRange(AFromX, AFromY, AToX, AToY: SizeInt; const AText: atString; out AShift,
      APosAfter: TPoint; AWithUndoGroup: boolean);
    function TextReplaceLines_UTF8(ALineFrom, ALineTo: SizeInt; ANewLines: TStringList): boolean;
    function TextSubstring(AX1, AY1, AX2, AY2: SizeInt; const AEolString: UnicodeString = #10): atString;
    function TextSubstringLength(AX1, AY1, AX2, AY2: SizeInt; const AEolString: UnicodeString=#10): SizeInt;
    //undo
    property OnGetCaretsArray: TATStringsGetCarets read FOnGetCaretsArray write FOnGetCaretsArray;
    property OnGetCaretsArray2: TATStringsGetCarets read FOnGetCaretsArray2 write FOnGetCaretsArray2;
    property OnGetMarkersArray: TATStringsGetMarkers read FOnGetMarkersArray write FOnGetMarkersArray;
    property OnGetMarkersArray2: TATStringsGetMarkers read FOnGetMarkersArray2 write FOnGetMarkersArray2;
    property OnGetAttribsArray: TATStringsGetAttribs read FOnGetAttribsArray write FOnGetAttribsArray;
    property OnSetCaretsArray: TATStringsSetCarets read FOnSetCaretsArray write FOnSetCaretsArray;
    property OnSetCaretsArray2: TATStringsSetCarets read FOnSetCaretsArray2 write FOnSetCaretsArray2;
    property OnSetMarkersArray: TATStringsSetMarkers read FOnSetMarkersArray write FOnSetMarkersArray;
    property OnSetMarkersArray2: TATStringsSetMarkers read FOnSetMarkersArray2 write FOnSetMarkersArray2;
    property OnSetAttribsArray: TATStringsSetAttribs read FOnSetAttribsArray write FOnSetAttribsArray;
    procedure SetGroupMark;
    procedure SetNewCommandMark;
    procedure BeginUndoGroup;
    procedure EndUndoGroup;
    procedure UndoOrRedo(AUndo: boolean; AGrouped: boolean);
    property UndoLimit: integer read GetUndoLimit write SetUndoLimit;
    property UndoAfterSave: boolean read FUndoAfterSave write FUndoAfterSave;
    property UndoCount: integer read GetUndoCount;
    property RedoCount: integer read GetRedoCount;
    property UndoEmpty: boolean read GetUndoEmpty;
    property RedoEmpty: boolean read GetRedoEmpty;
    property UndoAsString: string read GetUndoAsString write SetUndoAsString;
    property RedoAsString: string read GetRedoAsString write SetRedoAsString;
    procedure ClearUndo(ALocked: boolean = false);
    procedure ClearLineStatesUpdated;
    procedure DoEventLog(ALine: SizeInt);
    procedure DoEventChange(AChange: TATLineChangeKind; ALineIndex, AItemCount: SizeInt);
    //misc
    procedure ActionSaveLastEditionPos(AX: SizeInt=-1; AY: SizeInt=-1);
    procedure ActionGotoLastEditionPos;
    procedure DoOnChangeBlock(AX1, AY1, AX2, AY2: SizeInt;
      AChange: TATBlockChangeKind; ABlock: TStringList);
    property LastCommandChangedLines: integer read FLastCommandChangedLines write FLastCommandChangedLines;
    //events
    property OnProgress: TATStringsProgressEvent read FOnProgress write FOnProgress;
    property OnChangeLog: TATStringsChangeLogEvent read FOnChangeLog write FOnChangeLog;
    property OnChangeEx: TATStringsChangeExEvent read FOnChangeEx write FOnChangeEx;
    property OnChangeEx2: TATStringsChangeExEvent read FOnChangeEx2 write FOnChangeEx2;
    property OnChangeBlock: TATStringsChangeBlockEvent read FOnChangeBlock write FOnChangeBlock;
    property OnUndoBefore: TATStringsUndoBeforeEvent read FOnUndoBefore write FOnUndoBefore;
    property OnUndoAfter: TATStringsUndoAfterEvent read FOnUndoAfter write FOnUndoAfter;
    property OnUndoTooLongLine: TATStringsUndoAfterEvent read FOnUndoTooLongLine write FOnUndoTooLongLine;
    property OnUnfoldLine: TATStringsUnfoldLineEvent read FOnUnfoldLine write FOnUnfoldLine;
  end;

type
  TATBufferUTF8State = ATStringProc_Utf8Detect.TATBufferUTF8State;

function ATStrings_To_StringList(AStr: TATStrings): TStringList;
function DetectStreamUtf8NoBom(Stream: TStream; BufSizeKb: word): TATBufferUTF8State;
function DetectStreamUtf16NoBom(Stream: TStream; BufSizeWords: integer; out IsLE: boolean): boolean;

implementation

uses
  FileUtil,
  LCLVersion,
  Math,
  ATStringProc_Separator;

var
  //counter for TATStrings.InstanceId (atomic: instances can be created on background threads)
  GATStringsInstanceId: LongInt = 0;

const
  cSignUTF8: string = #$EF#$BB#$BF;
  cSignWideLE: string = #$FF#$FE;
  cSignWideBE: string = #$FE#$FF;
  cSign32LE: string = #$FF#$FE#0#0;
  cSign32BE: string = #0#0#$FE#$FF;

procedure DoEncError;
begin
  raise Exception.Create('Unknown encoding value');
end;

procedure _ReadFileToStream(AStream: TStream;
  const AFileName: string;
  AMaxSize: integer=20*1024*1024);
const
  BufSize = 4096;
var
  Buf: array[0..BufSize-1] of char;
  fs: TFileStream;
  NSize, NTotalSize: integer;
begin
  fs:= TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
  try
    AStream.Position:= 0;
    NTotalSize:= 0;
    repeat
      NSize:= fs.Read(Buf, BufSize);
      if NSize>0 then
      begin
        AStream.Write(Buf, NSize);
        Inc(NTotalSize, NSize);
        if NTotalSize>=AMaxSize then
          Break;
      end;
    until NSize<BufSize;
  finally
    FreeAndNil(fs);
  end;
end;

{ TATStringItem }

function TATStringItem.IsFake: boolean; inline;
begin
  Result:=
    (Buf='') and
    (LineEnds=TATLineEnds.None);
end;

procedure TATStringItem.GetIndentProp(out ACharCount: SizeInt; out AKind: TATLineIndentKind);
var
  NSpaces, NTabs, i: SizeInt;
begin
  ACharCount:= 0;
  AKind:= TATLineIndentKind.Other;
  NSpaces:= 0;
  NTabs:= 0;

  for i:= 1 to CharLen do
  begin
    case CharAt(i) of
      ' ':
        begin
          Inc(ACharCount);
          Inc(NSpaces);
        end;
      #9:
        begin
          Inc(ACharCount);
          Inc(NTabs);
        end
      else
        Break;
    end;
  end;

  if ACharCount=0 then exit;
  if (NSpaces>0) and (NTabs>0) then exit;
  if NSpaces>0 then
    AKind:= TATLineIndentKind.Spaces
  else
    AKind:= TATLineIndentKind.Tabs;
end;

function TATStringItem.CharLenWithoutSpace: SizeInt;
var
  ch: WideChar;
begin
  Result:= CharLen;
  repeat
    if Result<=0 then Break;
    ch:= CharAt(Result);
    if not IsCharSpace(ch) then Break;
    Dec(Result);
  until false;
end;

function TATStringItem.IsBlank: boolean;
var
  PtrChar: PChar;
  Len, i: SizeInt;
  code: byte;
begin
  Len:= Length(Buf);
  if Len=0 then
    exit(true);
  if Ex.Wide then
    exit(false);
  PtrChar:= PChar(Buf);
  for i:= 1 to Len do
  begin
    code:= byte(PtrChar^);
    Inc(PtrChar);
    if code=9 then Continue;
    if code=32 then Continue;
    exit(false);
  end;
  Result:= true;
end;

function TATStringItem.CharLen: SizeInt;
begin
  if Ex.Wide then
    Result:= Length(Buf) div 2
  else
    Result:= Length(Buf);
end;

function TATStringItem.GetLine: UnicodeString;
var
  NLen: SizeInt;
  BytePtr, BytePtrLast: PByte;
  WordPtr: PWord;
begin
  NLen:= Length(Buf);
  if NLen=0 then exit('');
  if Ex.Wide then
  begin
    SetLength(Result, NLen div 2);
    Move(Buf[1], Result[1], NLen);
  end
  else
  begin
    SetLength(Result, NLen);
    //avoid assign Result[i] coz it implicitely calls UniqueString
    BytePtr:= @Buf[1];
    BytePtrLast:= @Buf[NLen];
    WordPtr:= @Result[1];
    repeat
      WordPtr^:= Word(BytePtr^);
      Inc(BytePtr);
      Inc(WordPtr);
    until BytePtr>BytePtrLast;
  end;
end;

procedure TATStringItem.LineToBuffer(OtherBuf: PWideChar);
//OtherBuf must point to WideChar array of enough size
var
  NLen, i: SizeInt;
  SrcBuf: PChar;
begin
  NLen:= Length(Buf);
  if NLen=0 then exit;
  if Ex.Wide then
  begin
    Move(Buf[1], OtherBuf^, NLen);
  end
  else
  begin
    SrcBuf:= PChar(Buf);
    i:= NLen;
    while i>0 do
    begin
      OtherBuf^:= WideChar(Ord(SrcBuf^));
      Inc(SrcBuf);
      Inc(OtherBuf);
      Dec(i);
    end;
  end;
end;

function TATStringItem.GetLineEnds: TATLineEnds;
begin
  Result:= TATLineEnds(Ex.Ends);
end;

function TATStringItem.GetLineState: TATLineState;
begin
  Result:= TATLineState(Ex.State);
end;

procedure TATStringItem.SetLineW(const S: UnicodeString);
var
  NLen, i: SizeInt;
  BytePtr: PByte;
  WordPtr: PWord;
begin
  NLen:= Length(S);
  if NLen>=MaxInt-1 then
    raise EEditorTooLongLine.Create('Storing too long line: 0x'+IntToHex(NLen, 8));
  if NLen=0 then
  begin
    Ex.Wide:= false;
    Buf:= '';
  end
  else
  if not IsStringWithUnicode(S) then
  begin
    Ex.Wide:= false;
    SetLength(Buf, NLen);
    {
    2026.09 (CudaText perf): 4 wide-chars per iteration instead of per-char
    loop (same result: chars are known to be <=255 here, so the low byte of
    each word is the value). It speeds up block-operations which store
    UnicodeStrings line-by-line (callgrind: ~8.6s of a 1M-lines
    replace_lines was in this loop).
    }
    BytePtr:= @Buf[1];
    WordPtr:= @S[1];
    i:= NLen;
    while i>=4 do
    begin
      BytePtr[0]:= Byte(WordPtr[0]);
      BytePtr[1]:= Byte(WordPtr[1]);
      BytePtr[2]:= Byte(WordPtr[2]);
      BytePtr[3]:= Byte(WordPtr[3]);
      Inc(BytePtr, 4);
      Inc(WordPtr, 4);
      Dec(i, 4);
    end;
    while i>0 do
    begin
      BytePtr^:= Byte(WordPtr^);
      Inc(BytePtr);
      Inc(WordPtr);
      Dec(i);
    end;
  end
  else
  begin
    Ex.Wide:= true;
    SetLength(Buf, NLen*2);
    Move(S[1], Buf[1], NLen*2);
  end;

  LineStateToChanged;
  Ex.HasTab:= 0; //cFlagUnknown
  Ex.HasAsciiNoTabs:= 0; //cFlagUnknown
  Ex.Updated:= true;
end;

procedure TATStringItem.SetLineA(const S: string; AllowBadCharsOfLen1: boolean);
var
  NLen, N: SizeInt;
begin
  LineStateToChanged;
  Ex.HasTab:= 0; //cFlagUnknown
  Ex.HasAsciiNoTabs:= 0; //cFlagUnknown
  Ex.Updated:= true;

  NLen:= Length(S);
  if NLen>=MaxInt-1 then
    raise EEditorTooLongLine.Create('Storing too long line: 0x'+IntToHex(NLen, 8));
  if NLen=0 then
  begin
    Ex.Wide:= false;
    Buf:= '';
  end
  else
  if not IsStringWithUnicode(S) then
  begin
    Ex.Wide:= false;
    Buf:= S;
    //UniqueString(Buf); //makes slower loading file by 5-7%
  end
  else
  begin
    Ex.Wide:= true;
    SetLength(Buf, NLen*2);
    try
      //this func is the same as Utf8ToUnicode but raises exception
      N:= CustomUtf8ToUnicode(PUnicodeChar(PChar(Buf)), NLen, PChar(S), NLen, AllowBadCharsOfLen1);
      if N>0 then
        SetLength(Buf, 2*(N-1))
      else
        Buf:= '';
    except
      //failed to load as UTF8
      //load it again with FPC which replaces bad characters with '?'
      //and raise exception, to allow outer procedure to load file again
      N:= Utf8ToUnicode(PUnicodeChar(PChar(Buf)), NLen, PChar(S), NLen);
      if N>0 then
        SetLength(Buf, 2*(N-1))
      else
        Buf:= '';
      RaiseUTF8TextError;
    end;
  end;
end;

procedure TATStringItem.Init(const S: string; AEnd: TATLineEnds; AllowBadCharsOfLen1: boolean);
begin
  FillChar(Ex, SizeOf(Ex), 0);
  SetLineA(S, AllowBadCharsOfLen1);

  Ex.Ends:= TATBits2(AEnd);
  Ex.State:= TATBits2(TATLineState.Added);
  Ex.Updated:= true;
end;

procedure TATStringItem.Init(const S: UnicodeString; AEnd: TATLineEnds);
begin
  FillChar(Ex, SizeOf(Ex), 0);
  SetLineW(S);

  Ex.Ends:= TATBits2(AEnd);
  Ex.State:= TATBits2(TATLineState.Added);
  Ex.Updated:= true;
end;

procedure TATStringItem.InitAscii(const S: string; AEnd: TATLineEnds);
//2026.09.11 (CudaText perf): same as Init(S, AEnd, false) minus the
//IsStringWithUnicode() scan: caller guarantees all bytes of S are <128
//(the loading EOL scan checks buffer bytes for it), so SetLineA() takes
//the non-Wide 'Buf:=S' branch anyway. Skips one full extra pass over
//all chars of loaded files.
var
  NLen: SizeInt;
begin
  FillChar(Ex, SizeOf(Ex), 0);

  //SetLineA(S, false) with the known-pure-ASCII shortcut
  LineStateToChanged;
  Ex.HasTab:= 0; //cFlagUnknown
  Ex.HasAsciiNoTabs:= 0; //cFlagUnknown
  Ex.Updated:= true;

  NLen:= Length(S);
  if NLen>=MaxInt-1 then
    raise EEditorTooLongLine.Create('Storing too long line: 0x'+IntToHex(NLen, 8));

  Ex.Wide:= false;
  Buf:= S;

  Ex.Ends:= TATBits2(AEnd);
  Ex.State:= TATBits2(TATLineState.Added);
  Ex.Updated:= true;
end;

procedure TATStringItem.LineStateToChanged;
//switch LineState to "changed" only for "none"+"saved" lines,
//but skip "added" lines
// https://github.com/Alexey-T/CudaText/issues/2617
begin
  case TATLineState(Ex.State) of
    TATLineState.None,
    TATLineState.Saved:
      Ex.State:= TATBits2(TATLineState.Changed);
  end;
end;

procedure TATStringItem.LineStateToSaved;
begin
  if TATLineState(Ex.State)<>TATLineState.None then
    Ex.State:= TATBits2(TATLineState.Saved);
end;

procedure TATStringItem.LineStateToNone;
begin
  Ex.State:= TATBits2(TATLineState.None);
end;

function TATStringItem.LineSubLen(AFrom, ALen: SizeInt): SizeInt;
var
  NLen: SizeInt;
begin
  NLen:= Length(Buf);
  if NLen=0 then exit(0);
  if Ex.Wide then
    Result:= Max(0, Min(ALen, NLen div 2 - AFrom + 1))
  else
    Result:= Max(0, Min(ALen, NLen-AFrom+1));
end;

function TATStringItem.LineSub(AFrom, ALen: SizeInt): UnicodeString;
var
  ResLen, i: SizeInt;
begin
  Result:= '';
  ResLen:= LineSubLen(AFrom, ALen);
  if ResLen=0 then exit;
  SetLength(Result, ResLen);
  if Ex.Wide then
  begin
    Move(Buf[AFrom*2-1], Result[1], ResLen*2);
  end
  else
  begin
    for i:= 1 to ResLen do
      Result[i]:= WideChar(Ord(Buf[i+AFrom-1]));
  end;
end;

function TATStringItem.LineSubBuf(AFrom, ALen: SizeInt; ADest: PWideChar): SizeInt;
//2026.09 (CudaText perf): same as LineSub, but copies into a raw WideChar
//buffer (no UnicodeString allocation); ADest must have space for ALen chars.
//For non-wide (ASCII) items, bytes are zero-extended to WideChar, like
//LineSub/CharAt do
var
  ResLen: SizeInt;
  Src: PChar;
  Dst: PWideChar;
begin
  Result:= 0;
  if ADest=nil then exit;
  ResLen:= LineSubLen(AFrom, ALen);
  if ResLen=0 then exit;
  Result:= ResLen;
  if Ex.Wide then
    Move(Buf[AFrom*2-1], ADest^, ResLen*2)
  else
  begin
    //2026.09.11 (CudaText perf): zero-extension of bytes is unrolled by 4
    //(same stores, but 4x less loop overhead); it's the per-line-part work
    //of the word-wrap calculation for ASCII documents
    Src:= @Buf[AFrom];
    Dst:= ADest;
    while ResLen>=4 do
    begin
      Dst[0]:= WideChar(Ord(Src[0]));
      Dst[1]:= WideChar(Ord(Src[1]));
      Dst[2]:= WideChar(Ord(Src[2]));
      Dst[3]:= WideChar(Ord(Src[3]));
      Inc(Src, 4);
      Inc(Dst, 4);
      Dec(ResLen, 4);
    end;
    while ResLen>0 do
    begin
      Dst[0]:= WideChar(Ord(Src[0]));
      Inc(Src);
      Inc(Dst);
      Dec(ResLen);
    end;
  end;
end;

function TATStringItem.CharAt(AIndex: SizeInt): WideChar;
begin
  if Ex.Wide then
  begin
    AIndex:= AIndex shl 1;
    Dec(AIndex);
    if (AIndex<1) or (AIndex>Length(Buf)) then exit(#0);
    Result:= PWideChar(@Buf[AIndex])^;
  end
  else
  begin
    if (AIndex<1) or (AIndex>Length(Buf)) then exit(#0);
    Result:= WideChar(Ord(Buf[AIndex]));
  end;
end;

function TATStringItem.CharAt_Fast(AIndex: SizeInt): WideChar; inline;
begin
  if Ex.Wide then
  begin
    AIndex:= AIndex shl 1;
    Dec(AIndex);
    //if (AIndex<1) or (AIndex>Length(Buf)) then exit(#0);
    Result:= PWideChar(@Buf[AIndex])^;
  end
  else
  begin
    //if (AIndex<1) or (AIndex>Length(Buf)) then exit(#0);
    Result:= WideChar(Ord(Buf[AIndex]));
  end;
end;

function TATStringItem.HasTab: boolean;
var
  Value: TATLineFlag;
  NLen, i: SizeInt;
  Ptr: PWideChar;
begin
  case TATLineFlag(Ex.HasTab) of
    TATLineFlag.No:
      exit(false);
    TATLineFlag.Yes:
      exit(true);
  end;

  Result:= false;
  NLen:= Length(Buf);
  if NLen>0 then
    if Ex.Wide then
    begin
      Ptr:= @Buf[1];
      for i:= 1 to NLen div 2 do
      begin
        if Ptr^=#9 then
        begin
          Result:= true;
          Break
        end;
        Inc(Ptr);
      end;
    end
    else
    begin
      for i:= 1 to NLen do
        if Buf[i]=#9 then
        begin
          Result:= true;
          Break
        end;
    end;

  if Result then
    Value:= TATLineFlag.Yes
  else
    Value:= TATLineFlag.No;
  Ex.HasTab:= TATBits2(Value);
end;

function TATStringItem.HasAsciiNoTabs: boolean;
var
  Value: TATLineFlag;
  NLen, i: SizeInt;
  NCode: integer;
  Ptr: PWideChar;
begin
  case TATLineFlag(Ex.HasAsciiNoTabs) of
    TATLineFlag.No:
      exit(false);
    TATLineFlag.Yes:
      exit(true);
  end;

  Result:= true;
  NLen:= Length(Buf);
  if NLen>0 then
    if Ex.Wide then
    begin
      Ptr:= @Buf[1];
      for i:= 1 to NLen div 2 do
      begin
        NCode:= Ord(Ptr^);
        if (NCode<32) or (NCode>=127) then
        begin
          Result:= false;
          Break
        end;
        Inc(Ptr);
      end;
    end
    else
    begin
      for i:= 1 to NLen do
      begin
        NCode:= Ord(Buf[i]);
        if (NCode<32) or (NCode>=127) then
        begin
          Result:= false;
          Break
        end;
      end;
    end;

  if Result then
    Value:= TATLineFlag.Yes
  else
    Value:= TATLineFlag.No;
  Ex.HasAsciiNoTabs:= TATBits2(Value);
end;


function ATStrings_To_StringList(AStr: TATStrings): TStringList;
var
  i: SizeInt;
begin
  Result:= TStringList.Create;
  for i:= 0 to AStr.Count-1 do
    Result.Add(AStr.Lines[i]);
end;

{ TATStringItemList }

constructor TATStringItemList.Create;
begin
  inherited Create(SizeOf(TATStringItem));
end;

function TATStringItemList.GetItem(AIndex: SizeInt): PATStringItem; inline;
begin
  Result:= PATStringItem(Get(AIndex));
end;

procedure TATStringItemList.Deref(Item: Pointer);
begin
  PATStringItem(Item)^.Buf:= '';
end;

procedure TATStringItemList.SortRange(L, R: SizeInt; Compare: TFPSListCompareFunc);
begin
  QuickSort(L, R, Compare);
end;

{ TATStrings }

function TATStrings.GetLine(AIndex: SizeInt): atString;
begin
  Result:= FList.GetItem(AIndex)^.Line;
end;

function TATStrings.GetLineAscii(AIndex: SizeInt): boolean;
begin
  Result:= not FList.GetItem(AIndex)^.Ex.Wide;
end;

function TATStrings.GetLineBlank(AIndex: SizeInt): boolean;
begin
  Result:= FList.GetItem(AIndex)^.IsBlank;
end;

function TATStrings.GetLineLen(AIndex: SizeInt): SizeInt;
begin
  Result:= FList.GetItem(AIndex)^.CharLen;
end;

function TATStrings.GetLineEnd(AIndex: SizeInt): TATLineEnds;
begin
  Result:= FList.GetItem(AIndex)^.LineEnds;
end;

function TATStrings.GetLineFoldFrom(ALine, AClient: SizeInt): SizeInt;
begin
  case AClient of
    0: Result:= FList.GetItem(ALine)^.Ex.FoldFrom_0;
    1: Result:= FList.GetItem(ALine)^.Ex.FoldFrom_1;
    else Result:= 0;
  end;
end;

function TATStrings.GetLineHidden(ALine, AClient: SizeInt): boolean;
begin
  case AClient of
    0: Result:= FList.GetItem(ALine)^.Ex.Hidden_0;
    1: Result:= FList.GetItem(ALine)^.Ex.Hidden_1;
    else Result:= false;
  end;
end;

function TATStrings.GetLineState(AIndex: SizeInt): TATLineState;
begin
  Result:= FList.GetItem(AIndex)^.LineState;
end;

function TATStrings.GetLineUpdated(AIndex: SizeInt): boolean;
begin
  Result:= FList.GetItem(AIndex)^.Ex.Updated;
end;

function TATStrings.GetLineLenPhysical(AIndex: SizeInt): SizeInt;
var
  ItemPtr: PATStringItem;
begin
  ItemPtr:= FList.GetItem(AIndex);
  Result:= ItemPtr^.CharLen + cLineEndLength[ItemPtr^.LineEnds];
end;

function TATStrings.GetRedoAsString: string;
begin
  Result:= FRedoList.AsString;
end;

function TATStrings.GetLineSep(AIndex: SizeInt): TATLineSeparator;
begin
  Result:= TATLineSeparator(FList.GetItem(AIndex)^.Ex.Sep);
end;

function TATStrings.GetLineHasTab(AIndex: SizeInt): boolean;
begin
  Result:= FList.GetItem(AIndex)^.HasTab;
end;

function TATStrings.GetLineHasAsciiNoTabs(AIndex: SizeInt): boolean;
begin
  Result:= FList.GetItem(AIndex)^.HasAsciiNoTabs;
end;


function TATStrings.GetUndoCount: integer;
begin
  if Assigned(FUndoList) then
    Result:= FUndoList.Count
  else
    Result:= 0;
end;

function TATStrings.GetUndoEmpty: boolean;
begin
  Result:= FUndoList.IsEmpty;
end;

function TATStrings.GetRedoCount: integer;
begin
  if Assigned(FRedoList) then
    Result:= FRedoList.Count
  else
    Result:= 0;
end;

function TATStrings.GetRedoEmpty: boolean;
begin
  Result:= FRedoList.IsEmpty;
end;

function TATStrings.GetUndoAsString: string;
begin
  Result:= FUndoList.AsString;
end;


function TATStrings.GetUndoLimit: integer;
begin
  if Assigned(FUndoList) then
    Result:= FUndoList.MaxCount
  else
    Result:= 2000;
end;

procedure TATStrings.SetNewCommandMark;
begin
  if Assigned(FUndoList) then
    FUndoList.NewCommandMark:= true;
end;

procedure TATStrings.SetEndings(AValue: TATLineEnds);
var
  typ: TATLineEnds;
  i: SizeInt;
begin
  if FReadOnly then Exit;

  FEndings:= AValue;
  for i:= 0 to Count-1 do
  begin
    typ:= LinesEnds[i];
    if (typ<>AValue) and (typ<>TATLineEnds.None) then
      LinesEnds[i]:= AValue;
  end;
end;

procedure TATStrings.SetLine(AIndex: SizeInt; const AValue: atString);
var
  Item: PATStringItem;
  bFolded0, bFolded1: boolean;
begin
  //Assert(IsIndexValid(AIndex));
  if FReadOnly then Exit;
  Item:= FList.GetItem(AIndex);

  UpdateModified;
  AddUndoItem(TATEditAction.Change, AIndex, Item^.Line, Item^.LineEnds, Item^.LineState, FCommandCode);
  DoEventLog(AIndex);
  DoEventChange(TATLineChangeKind.Edited, AIndex, 1);

  Item^.Line:= AValue;

  //fully unfold this line
  bFolded0:= Item^.Ex.FoldFrom_0>0;
  bFolded1:= Item^.Ex.FoldFrom_1>0;
  if bFolded0 then
    Item^.Ex.FoldFrom_0:= 0;
  if bFolded1 then
    Item^.Ex.FoldFrom_1:= 0;

  Item^.LineStateToChanged;

  Item^.Ex.Updated:= true;
  Item^.Ex.HasTab:= 0; //unknown

  if bFolded0 or bFolded1 then
    if Assigned(FOnUnfoldLine) then
      FOnUnfoldLine(Self, AIndex);
end;

procedure TATStrings.SetLineSep(AIndex: SizeInt; AValue: TATLineSeparator);
var
  Item: PATStringItem;
begin
  if IsIndexValid(AIndex) then
  begin
    Item:= FList.GetItem(AIndex);
    Item^.Ex.Sep:= TATBits2(AValue);
  end;
end;


procedure TATStrings.SetLineEnd(AIndex: SizeInt; AValue: TATLineEnds);
var
  Item: PATStringItem;
begin
  //Assert(IsIndexValid(AIndex));
  if FReadOnly then Exit;

  {
  //debug
  if AValue=TATLineEnds.None then
    if Random(0)=2 then ;
    }

  Item:= FList.GetItem(AIndex);

  {
  2026.09 (CudaText perf): setting the same line-ending is a no-op - early exit,
  don't make a ChangeEol undo-item which restores the same value (it has no
  visible effect on undo/redo, only eats time/memory: big replace_lines calls
  set EOLs of ~all inserted lines, e.g. 1M no-op items, ~1.1s in callgrind).
  The undo engine already skips duplicate Change/ChangeEol items (see
  TATUndoList.Add "not duplicate change?"), same idea here. Line's text,
  LineState, wrap-cache validity are not affected - nothing changes.
  }
  if Item^.LineEnds=AValue then Exit;

  UpdateModified;
  AddUndoItem(TATEditAction.ChangeEol, AIndex, '', Item^.LineEnds, Item^.LineState, FCommandCode);

  Item^.Ex.Ends:= TATBits2(AValue);
  Item^.LineStateToChanged;
  Item^.Ex.Updated:= true;
end;

procedure TATStrings.SetLineFoldFrom(AIndexLine, AIndexClient: SizeInt; AValue: SizeInt);
const
  cMax = High(TATStringItem_FoldFrom);
var
  Item: PATStringItem;
begin
  //Assert(IsIndexValid(AIndexLine));
  if AValue<0 then AValue:= 0;
  if AValue>cMax then AValue:= cMax;

  Item:= FList.GetItem(AIndexLine);
  case AIndexClient of
    0: Item^.Ex.FoldFrom_0:= AValue;
    1: Item^.Ex.FoldFrom_1:= AValue;
  end;
end;

procedure TATStrings.SetLineHidden(AIndexLine, AIndexClient: SizeInt; AValue: boolean);
var
  Item: PATStringItem;
begin
  //Assert(IsIndexValid(AIndexLine));
  Item:= FList.GetItem(AIndexLine);
  case AIndexClient of
    0: Item^.Ex.Hidden_0:= AValue;
    1: Item^.Ex.Hidden_1:= AValue;
  end;
end;

procedure TATStrings.SetLineState(AIndex: SizeInt; AValue: TATLineState);
var
  Item: PATStringItem;
begin
  //Assert(IsIndexValid(AIndex));
  Item:= FList.GetItem(AIndex);
  Item^.Ex.State:= TATBits2(AValue);
end;

procedure TATStrings.SetLineUpdated(AIndex: SizeInt; AValue: boolean);
var
  Item: PATStringItem;
begin
  //Assert(IsIndexValid(AIndex));
  Item:= FList.GetItem(AIndex);
  Item^.Ex.Updated:= AValue;
end;


function TATStrings.TextString_Unicode(AMaxLen: SizeInt=0; AIgnoreLineEnds: boolean=true): UnicodeString;
const
  cEndLengths: array[TATLineEnds] of SizeInt = (1, 2, 1, 1);
var
  Item: PATStringItem;
  Ptr: pointer;
  Len, LenEol, LastIndex, i: SizeInt;
  bFinalEol: boolean;
begin
  Result:= '';
  if Count=0 then Exit;
  LastIndex:= Count-1;

  Len:= 0;
  for i:= 0 to LastIndex-1 do
  begin
    Item:= FList.GetItem(i);
    if AIgnoreLineEnds then
      LenEol:= 1
    else
      LenEol:= cEndLengths[Item^.LineEnds];
    Inc(Len, Item^.CharLen+LenEol);
  end;

  Item:= FList.GetItem(LastIndex);
  Inc(Len, Item^.CharLen);

  bFinalEol:= LinesEnds[LastIndex]<>TATLineEnds.None;
  if bFinalEol then
  begin
    if AIgnoreLineEnds then
      LenEol:= 1
    else
      LenEol:= cEndLengths[Item^.LineEnds];
    Inc(Len, LenEol);
  end;

  if Len=0 then Exit;

  SetLength(Result, Len);
  Ptr:= @Result[1];

  for i:= 0 to LastIndex do
  begin
    Item:= FList.GetItem(i);
    Len:= Item^.CharLen;
    //copy string
    if Len>0 then
    begin
      if (AMaxLen>0) and (Len>AMaxLen) then
        FillChar(Ptr^, Len*2, $20) //fill item with spaces
      else
        Item^.LineToBuffer(Ptr);
      Inc(Ptr, Len*2);
    end;
    //copy eol
    if bFinalEol or (i<LastIndex) then
    begin
      if AIgnoreLineEnds then
      begin
        LenEol:= 1;
        PWideChar(Ptr)^:= #10
      end
      else
      begin
        LenEol:= cEndLengths[Item^.LineEnds];
        case Item^.LineEnds of
          TATLineEnds.None,
          TATLineEnds.Unix:
            PWideChar(Ptr)^:= #10;
          TATLineEnds.Windows:
            begin
              PWideChar(Ptr)^:= #13;
              PWideChar(Ptr+2)^:= #10;
            end;
          TATLineEnds.Mac:
            PWideChar(Ptr)^:= #13;
        end;
      end;
      Inc(Ptr, LenEol*2);
    end;
  end;
end;


constructor TATStrings.Create(AUndoLimit: integer);
begin
  FList:= TATStringItemList.Create;
  FIndexesOfEditedLines:= TATIntegerList.Create;
  FEnableCachedWrapinfoUpdate:= true;
  FUndoLimit:= AUndoLimit;
  FUndoList:= TATUndoList.Create(FUndoLimit);
  FRedoList:= TATUndoList.Create(FUndoLimit);
  FRunningUndoOrRedo:= TATEditorRunningUndoOrRedo.NotUndoRedo;
  FGaps:= TATGaps.Create;
  FBookmarks:= TATBookmarks.Create;
  FBookmarks2:= TATBookmarks.Create;
  FEnabledBookmarksUpdate:= true;
  FEnabledChangeEvents:= true;
  FEnabledCaretsInUndo:= true;
  FCountAtPostCaretsUpdate:= 0;

  FEncoding:= TATFileEncoding.UTF8;
  FEncodingDetect:= true;
  FEncodingDetectDefaultUtf8:= true;
  FEncodingCodepage:= ATEditorOptions.FallbackEncoding;
  FEndings:= cLineEndOsDefault;

  FModified:= false;
  FModifiedRecent:= false;
  FModifiedVersion:= 0;
  FInstanceId:= QWord(InterLockedIncrement(GATStringsInstanceId));
  FChangeBlockActive:= false;

  FSaveSignUtf8:= true;
  FSaveSignWide:= true;
  FUndoAfterSave:= true;
  FOneLine:= false;
  FProgressValue:= 0;
  FProgressKind:= TATStringsProgressKind.None;
  CaretsAfterLastEdition:= nil;

  ActionAddFakeLineIfNeeded;
  ClearUndo;
end;

destructor TATStrings.Destroy;
begin
  //disable events: so Clear won't call them
  FOnChangeEx:= nil;
  FOnChangeEx2:= nil;
  FOnChangeLog:= nil;
  FOnChangeBlock:= nil;
  FOnGetCaretsArray:= nil;
  FOnGetCaretsArray2:= nil;
  FOnSetCaretsArray:= nil;
  FOnSetCaretsArray2:= nil;
  FOnGetMarkersArray:= nil;
  FOnGetMarkersArray2:= nil;
  FOnGetAttribsArray:= nil;
  FOnSetMarkersArray:= nil;
  FOnSetMarkersArray2:= nil;
  FOnSetAttribsArray:= nil;
  FOnProgress:= nil;

  GutterDecor1:= nil;
  GutterDecor2:= nil;

  if Assigned(StringBufferObject) then
    FreeAndNil(StringBufferObject);

  ClearUndo(true);
  FList.Clear; //Clear calls event, no need

  FreeAndNil(FList);
  FreeAndNil(FBookmarks2);
  FreeAndNil(FBookmarks);
  FreeAndNil(FGaps);
  FreeAndNil(FIndexesOfEditedLines);
  FreeAndNil(FUndoList);
  FreeAndNil(FRedoList);

  inherited;
end;

function TATStrings.IsLastLineFake: boolean;
var
  NCount: SizeInt;
begin
  NCount:= Count;
  Result:= (NCount>0) and
    FList.GetItem(NCount-1)^.IsFake;
end;

function TATStrings.IsLastFakeLineUnneeded: boolean;
var
  NCount: SizeInt;
begin
  NCount:= Count;
  Result:= (NCount>1) and
    IsLastLineFake and
    (FList.GetItem(NCount-2)^.LineEnds=TATLineEnds.None);
end;

procedure TATStrings.ActionDeleteFakeLine;
begin
  if IsLastLineFake then
  begin
    LineDelete(Count-1, false{AForceLast}, false, false);
    //2026.09: LineDelete is silent here (AWithEvent=false), but wrap-struct
    //tracking must know about this line deletion: record op directly
    //(deleted line had index = current Count, in before-op coordinates)
    WrapStructRecord(TATWrapStructOpKind.Deleted, Count, 1);
  end;
end;

procedure TATStrings.ActionDeleteFakeLineAndFinalEol;
var
  NCount: SizeInt;
begin
  ActionDeleteFakeLine;
  NCount:= Count;
  if NCount>0 then
    if LinesEnds[NCount-1]<>TATLineEnds.None then
      LinesEnds[NCount-1]:= TATLineEnds.None;
end;

function TATStrings.ActionAddFakeLineIfNeeded: boolean;
begin
  if Count=0 then
  begin
    LineAddRaw('', TATLineEnds.None, false{AWithEvent});
    //2026.09: record silent line add for wrap-struct tracking
    //(added line has index = current Count-1, in before-op coordinates)
    WrapStructRecord(TATWrapStructOpKind.Inserted, Count-1, 1);
    Exit(true);
  end;

  if IsLastLineFake then
    Exit(false);

  if LinesEnds[Count-1]<>TATLineEnds.None then
  begin
    LineAddRaw('', TATLineEnds.None, false{AWithEvent});
    //2026.09: record silent line add for wrap-struct tracking
    WrapStructRecord(TATWrapStructOpKind.Inserted, Count-1, 1);
    Exit(true);
  end;

  Result:= false;
end;

procedure TATStrings.LineAddRaw(const AString: atString; AEnd: TATLineEnds; AWithEvent: boolean);
var
  Item: TATStringItem;
begin
  if FReadOnly then Exit;
  if IsFilled then Exit;

  UpdateModified;
  AddUndoItem(TATEditAction.Add, Count, '', TATLineEnds.None, TATLineState.None, FCommandCode);
  if AWithEvent then
  begin
    DoEventLog(Count);
    DoEventChange(TATLineChangeKind.Added, Count, 1);
  end;

  Item.Init(AString, AEnd);
  FList.Add(@Item);
  FillChar(Item, SizeOf(Item), 0);
end;

procedure TATStrings.LineAddEx(const AString: atString; AEnd: TATLineEnds);
var
  TempEnd: TATLineEnds;
  NLastIndex: integer;
begin
  if FReadOnly then Exit;

  if IsLastLineFake then
  begin
    TempEnd:= AEnd;
    if TempEnd=TATLineEnds.None then
      TempEnd:= FEndings;

    //avoid here LineInsert* (it was here before 2025.12),
    //because it turns off EnableCachedWrapinfoUpdate

    NLastIndex:= Count-1;
    Lines[NLastIndex]:= AString;
    LinesEnds[NLastIndex]:= TempEnd;
    LineAddRaw('', TATLineEnds.None);
  end
  else
  begin
    LineAddRaw(AString, AEnd);
    if AEnd<>TATLineEnds.None then
      LineAddRaw('', TATLineEnds.None);
  end;
end;

procedure TATStrings.LineAdd(const AString: atString);
begin
  LineAddEx(AString, FEndings);
end;


function TATStrings.IsFilled: boolean;
begin
  if FOneLine then
  begin
    Result:= Count>0;
    if Result then
      while Count>1 do
        LineDelete(Count-1);
  end
  else
    Result:= false;
end;

procedure TATStrings.LineInsertRaw(ALineIndex: SizeInt; const AString: atString;
  AEnd: TATLineEnds; AWithEvent: boolean=true);
var
  NOldCount: SizeInt;
  EditAction: TATEditAction;
  Item: TATStringItem;
begin
  if FReadOnly then Exit;
  if IsFilled then Exit;

  UpdateModified;

  {
  2024.01, _adding_ lines makes action=Add, so allows cached WrapInfo update
  (action=Insert makes EnabledCachedWrapUpdate:=False);
  it solves CudaText issue #5360:
  ed.set_text_line was of time complexity O(n), while it must be O(1).
  }
  EditAction:= TATEditAction.Insert;

  NOldCount:= Count;
  if (ALineIndex=NOldCount)
    {
    below line is commented 2025.01 to fix CudaText issue #5764.
    we must change EditAction to Add very carefully, we cannot do it when
    last empty line is _changed_, we can do it only when line is really appended.
    otherwise:
      - new document with line "aa" and 2nd empty line
      - paste 3 lines at and
      - call undo + redo + undo
      --> gives wrong 2nd 'undo', because 'redo' changed EditAction to Add when not ok
    }
    // or ((ALineIndex=NOldCount-1) and IsLastLineFake)
  then
    EditAction:= TATEditAction.Add;

  AddUndoItem(EditAction, ALineIndex, '', TATLineEnds.None, TATLineState.None, FCommandCode);

  if AWithEvent then
  begin
    DoEventLog(ALineIndex);
    DoEventChange(TATLineChangeKind.Added, ALineIndex, 1);
  end;

  Item.Init(AString, AEnd);
  FList.Insert(ALineIndex, @Item);
  FillChar(Item, SizeOf(Item), 0);
end;

procedure TATStrings.LineInsertToSlot(AIndexForUndoItem, AIndexForLine: SizeInt; const AString: atString);
{
Same as LineInsertRaw(), but it does NOT call FList.Insert():
the list-slot at AIndexForLine must be already opened (zeroed) by
TATStringItemList.InsertRange(). FReadOnly/IsFilled are not checked here,
caller (LineBlockInsert) checks them once. AEnd is FEndings, like
LineInsert/LineInsertEx pass to LineInsertRaw.
Undo-item gets AIndexForUndoItem (=index of block start, same for all lines
of block) - it gives undo-items exactly like old LineBlockInsert code made
(Insert@AIndexForUndoItem per line), so undo/redo sequences are identical.
}
var
  Item: PATStringItem;
begin
  UpdateModified;
  AddUndoItem(TATEditAction.Insert, AIndexForUndoItem, '', TATLineEnds.None, TATLineState.None, FCommandCode);

  Item:= FList.GetItem(AIndexForLine);
  Item^.Init(AString, FEndings);
end;

procedure TATStrings.LineInsertToSlotUtf8(AIndexForUndoItem, AIndexForLine: SizeInt; const AString: string;
  AEnd: TATLineEnds;
  const ACarets, ACarets2: TATPointPairArray;
  const AMarkers, AMarkers2: TATMarkerMarkerArray;
  const AAttribs: TATMarkerAttribArray);
{
2026.09 (CudaText perf): variant of LineInsertToSlot() for LineBlockInsert's
fast path. Changes (undo-items and document content are the same as
LineInsertToSlot gives):
- input string is UTF8, like the caller's TStringList items: pure-ASCII lines
  (IsStringWithUnicode=false) skip UTF8Decode+SetLineW and go to
  Init(S: string)->SetLineA, which stores such line as Buf:=S - O(1) assign,
  like file loading does. Multi-byte lines use the old path (UTF8Decode),
  identical results.
- carets/markers/attribs arrays are captured once for the whole
  block-insert loop (the loop fires no events, so they are the same for every
  line) and passed to AddUndoItemEx(), like LineBlockDelete() does.
2026.09.12 (CudaText perf): AEnd param - the line's FINAL line-ending is set
//by Init() directly (was: FEndings + caller's per-line LinesEnds[] fixup,
//which made a ChangeEol undo-item per line when endings differed).
//Item state is identical: Init sets Ends:=AEnd, State:=Added, Updated:=true;
//the old fixup's SetLineEnd changed Ends and called LineStateToChanged()
//(no-op for Added lines, see #2617) + Updated:=true - same visible state.
}
var
  Item: PATStringItem;
begin
  UpdateModified;
  AddUndoItemEx(TATEditAction.Insert, AIndexForUndoItem, '', TATLineEnds.None, TATLineState.None, FCommandCode,
    ACarets, ACarets2, AMarkers, AMarkers2, AAttribs);

  Item:= FList.GetItem(AIndexForLine);
  if not IsStringWithUnicode(AString) then
    //pure ASCII: direct store, no UTF8Decode/UnicodeString round-trip
    Item^.Init(AString, AEnd, false{AllowBadCharsOfLen1})
  else
    Item^.Init(UTF8Decode(AString), AEnd);
end;

procedure TATStrings.LineFillSlotUtf8(AIndexForLine: SizeInt; const AString: string; AEnd: TATLineEnds);
//2026.09.12 (CudaText perf): the fill part of LineInsertToSlotUtf8 (without
//AddUndoItemEx): UpdateModified + GetItem + Init with the final line-ending.
//The undo-items for the whole block are created in advance by
//LineBlockInsertEnds via TATUndoList.AddInsertRun()
var
  Item: PATStringItem;
begin
  UpdateModified;
  Item:= FList.GetItem(AIndexForLine);
  if not IsStringWithUnicode(AString) then
    //pure ASCII: direct store, no UTF8Decode/UnicodeString round-trip
    Item^.Init(AString, AEnd, false{AllowBadCharsOfLen1})
  else
    Item^.Init(UTF8Decode(AString), AEnd);
end;

procedure TATStrings.LineInsertEx(ALineIndex: SizeInt; const AString: atString; AEnd: TATLineEnds;
  AWithEvent: boolean=true);
begin
  if FReadOnly then Exit;

  if IsIndexValid(ALineIndex) then
    LineInsertRaw(ALineIndex, AString, AEnd, AWithEvent)
  else
  if ALineIndex=Count then
  begin
    if AString='' then //avoid adding _two_ lines at end
      AEnd:= TATLineEnds.None;
    LineAddEx(AString, AEnd);
  end;
  //else
  //  raise Exception.Create('Incorrect Insert index: '+IntToStr(ALineIndex));
end;

procedure TATStrings.LineInsert(ALineIndex: SizeInt; const AString: atString;
  AWithEvent: boolean=true);
var
  bAtEnd: boolean;
begin
  bAtEnd:= ALineIndex=Count;
  LineInsertEx(ALineIndex, AString, FEndings, AWithEvent);
  if bAtEnd then
    if (ALineIndex-1>=0) and (LinesEnds[ALineIndex-1]=TATLineEnds.None) then
      LinesEnds[ALineIndex-1]:= Endings;
end;

procedure TATStrings.LineInsertStrings(ALineIndex: SizeInt; ABlock: TATStrings; AWithFinalEol: boolean);
{
2025.03: this method is now not used at all, to delete.
before, it was called from TextInsert and gave CudaText #5898.
}
//AWithFinalEol:
//  True to insert whole lines;
//  False to insert whole lines except last + concat last item to existing line
var
  Item: TATStringItem;
  Str: atString;
  NCount, i: SizeInt;
begin
  NCount:= ABlock.Count;
  if NCount=0 then exit;
  if not AWithFinalEol then Dec(NCount);

  UpdateModified;

  if NCount>0 then
  begin
    for i:= 0 to NCount-1 do
    begin
      {
      special case: 1st line, in empty document.
      if/then-block is to fix bug with Undo/Redo after Paste in empty document: CudaText issue #5472.
      that issue is hard to fix in another way.
      before, we had only else-block.
      }
      if (ALineIndex+i=0) and (FList.Count=1) and (LinesLen[0]=0) and (LinesEnds[0]=TATLineEnds.None) then
      begin
        Lines[0]:= ABlock.GetLine(i);
        LinesEnds[0]:= Endings;
        ActionAddFakeLineIfNeeded;
      end
      else
      begin
        AddUndoItem(TATEditAction.Insert, ALineIndex+i, '', TATLineEnds.None, TATLineState.None, FCommandCode);
        Item.Init(
          ABlock.GetLine(i),
          Endings
          );
        FList.Insert(ALineIndex+i, @Item);
        FillChar(Item, SizeOf(Item), 0);
      end;
    end;

    DoEventLog(ALineIndex);
    DoEventChange(TATLineChangeKind.Added, ALineIndex, NCount);
  end;

  //insert last item specially, if no eol
  if not AWithFinalEol then
  begin
    i:= ALineIndex+ABlock.Count-1;
    Str:= ABlock.Lines[ABlock.Count-1];
    if IsIndexValid(i) then
      Lines[i]:= Str+Lines[i]
    else
      LineAdd(Str);
  end;
end;


function TATStrings.IsIndexValid(N: SizeInt): boolean; inline;
begin
  Result:= (N>=0) and (N<FList.Count);
end;

function TATStrings.Count: SizeInt; inline;
begin
  Result:= FList.Count;
end;

procedure TATStrings.LineDelete(ALineIndex: SizeInt;
  AForceLast: boolean=true;
  AWithEvent: boolean=true;
  AWithUndo: boolean=true);
var
  Item: PATStringItem;
begin
  if FReadOnly then Exit;

  if IsIndexValid(ALineIndex) then
  begin
    Item:= FList.GetItem(ALineIndex);

    UpdateModified;
    if AWithUndo then
      AddUndoItem(TATEditAction.Delete, ALineIndex, Item^.Line, Item^.LineEnds, Item^.LineState, FCommandCode);

    if AWithEvent then
    begin
      DoEventLog(ALineIndex);
      DoEventChange(TATLineChangeKind.Deleted, ALineIndex, 1);
    end;

    FList.Delete(ALineIndex);
  end;
  //else
  //  raise Exception.Create('Invalid LineDelete index: '+IntToStr(ALineIndex));

  if AForceLast then
    ActionAddFakeLineIfNeeded;
end;

procedure TATStrings.LineMove(AIndexFrom, AIndexTo: SizeInt; AWithUndo: boolean=true);
var
  ItemFrom, ItemTo: PATStringItem;
  BmItem: TATBookmarkItem;
  NLineMin, NLineMax, i: SizeInt;
  NBmIndex: integer;
  SBmHint: string;
begin
  UpdateModified;

  if AWithUndo then
  begin
    ItemFrom:= GetItemPtr(AIndexFrom);
    ItemTo:= GetItemPtr(AIndexTo);

    AddUndoItem(TATEditAction.Delete, AIndexFrom, ItemFrom^.Line, ItemFrom^.LineEnds, ItemFrom^.LineState, FCommandCode);
    AddUndoItem(TATEditAction.Insert, AIndexTo, ItemTo^.Line, ItemTo^.LineEnds, ItemTo^.LineState, FCommandCode);
  end;

  NBmIndex:= Bookmarks.Find(AIndexTo);
  if NBmIndex>=0 then
  begin
    BmItem:= Bookmarks.ItemPtr[NBmIndex]^;
    SBmHint:= StrPas(BmItem.Data.Hint);
    Bookmarks.Delete(NBmIndex);
  end;

  FList.Move(AIndexFrom, AIndexTo);

  LinesState[AIndexFrom]:= TATLineState.Changed;
  if LinesEnds[AIndexFrom]=TATLineEnds.None then
    LinesEnds[AIndexFrom]:= Endings;
  if LinesEnds[AIndexTo]=TATLineEnds.None then
    LinesEnds[AIndexTo]:= Endings;

  ActionAddFakeLineIfNeeded;
  Modified:= true;

  NLineMin:= Min(AIndexFrom, AIndexTo);
  NLineMax:= Max(AIndexFrom, AIndexTo);

  for i:= NLineMin to NLineMax do
    FIndexesOfEditedLines.Add(i);

  if NBmIndex>=0 then
  begin
    BmItem.Data.LineNum:= AIndexFrom;
    BmItem.Data.Hint:= StrNew(PChar(SBmHint));
    Bookmarks.Add(BmItem.Data);
  end;

  DoEventLog(NLineMin);
end;

function TATStrings.LineSubLen(ALineIndex, APosFrom, ALen: SizeInt): SizeInt;
var
  Item: PATStringItem;
begin
  if ALen=0 then exit(0);
  Item:= GetItemPtr(ALineIndex);
  Result:= Item^.LineSubLen(APosFrom, ALen);
end;

function TATStrings.LineSub(ALineIndex, APosFrom, ALen: SizeInt): atString;
var
  Item: PATStringItem;
begin
  if ALen=0 then exit('');
  Item:= GetItemPtr(ALineIndex);
  Result:= Item^.LineSub(APosFrom, ALen);
end;

function TATStrings.LineSubBuf(ALineIndex, APosFrom, ALen: SizeInt; ADest: PWideChar): SizeInt;
var
  Item: PATStringItem;
begin
  if (ALen=0) or (ADest=nil) then exit(0);
  Item:= GetItemPtr(ALineIndex);
  Result:= Item^.LineSubBuf(APosFrom, ALen, ADest);
end;

function TATStrings.LineBytesPtr(ALineIndex: SizeInt; out P: PByte; out NLen: SizeInt): boolean;
//2026.09.12 (CudaText perf): see the interface comment. LineSubLen is not
//needed: for ASCII-stored items chars=bytes, so the buffer length IS the
//line length
var
  ItemPtr: PATStringItem;
begin
  P:= nil;
  NLen:= 0;
  if not IsIndexValid(ALineIndex) then exit(false);
  ItemPtr:= FList.GetItem(ALineIndex);
  if ItemPtr^.Ex.Wide then exit(false);
  P:= Pointer(ItemPtr^.Buf);
  NLen:= Length(ItemPtr^.Buf);
  Result:= P<>nil;
end;

function TATStrings.LineCharAt(ALineIndex, ACharIndex: SizeInt): WideChar;
begin
  Result:= GetItemPtr(ALineIndex)^.CharAt(ACharIndex);
end;

procedure TATStrings.GetIndentProp(ALineIndex: SizeInt; out
  ACharCount: SizeInt; out AKind: TATLineIndentKind);
begin
  GetItemPtr(ALineIndex)^.GetIndentProp(ACharCount, AKind);
end;

function TATStrings.LineLenWithoutSpace(ALineIndex: SizeInt): SizeInt;
begin
  Result:= GetItemPtr(ALineIndex)^.CharLenWithoutSpace;
end;

function TATStrings.ColumnPosToCharPos(AIndex: SizeInt; AX: SizeInt; ATabHelper: TATStringTabHelper): SizeInt;
var
  SLine: atString;
begin
  if not LinesHasTab[AIndex] then exit(AX);

  //optimized for huge lines
  SLine:= LineSub(AIndex, 1, AX+ATabHelper.TabSize);
  Result:= ATabHelper.ColumnPosToCharPos(AIndex, SLine, AX);
end;

function TATStrings.CharPosToColumnPos(AIndex: SizeInt; AX: SizeInt; ATabHelper: TATStringTabHelper): SizeInt;
var
  SLine: atString;
begin
  if not LinesHasTab[AIndex] then exit(AX);

  //optimized for huge lines
  SLine:= LineSub(AIndex, 1, AX+ATabHelper.TabSize);
  Result:= ATabHelper.CharPosToColumnPos(AIndex, SLine, AX);
end;

function TATStrings.GetItemPtr(AIndex: SizeInt): PATStringItem;
begin
  Result:= FList.GetItem(AIndex);
end;

procedure TATStrings.Clear(AWithEvent: boolean);
begin
  //content is fully replaced here (loaders/Reopen/etc), so bump the
  //content version: caches (e.g. Finder's list of all matches) must be invalidated
  Inc(FModifiedVersion);

  ClearUndo(FUndoList.Locked);

  if AWithEvent then
  begin
    DoEventLog(0);
    DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
  end;

  FList.Clear;
  IndexesOfEditedLines.Clear;
  EnableCachedWrapinfoUpdate:= false;
  WrapStructClear; //document is replaced: all recorded structural ops are not valid
end;

procedure TATStrings.ClearLineStates(ASaved: boolean; AFrom: SizeInt=-1; ATo: SizeInt=-1);
var
  Item: PATStringItem;
  i: SizeInt;
begin
  if AFrom<0 then
  begin
    AFrom:= 0;
    ATo:= Count-1;
  end;

  for i:= AFrom to ATo do
  begin
    Item:= FList.GetItem(i);
    if ASaved then
      Item^.LineStateToSaved
    else
      Item^.LineStateToNone;
  end;
end;

procedure TATStrings.ChangeLineStates(AFrom, ATo: SizeInt);
var
  Item: PATStringItem;
  i: SizeInt;
begin
  if AFrom<0 then
  begin
    AFrom:= 0;
    ATo:= Count-1;
  end;

  for i:= AFrom to ATo do
  begin
    Item:= FList.GetItem(i);
    Item^.LineStateToChanged;
  end;
end;


procedure TATStrings.SetModified(AValue: boolean);
begin
  FModified:= AValue;
  if FModified then
  begin
  end
  else
    FUndoList.AddUnmodifiedMark;
end;

procedure TATStrings.SetRedoAsString(const AValue: string);
begin
  FRedoList.AsString:= AValue;
end;

procedure TATStrings.SetUndoAsString(const AValue: string);
begin
  FUndoList.AsString:= AValue;
  //2026.10 (CudaText #6249): restored items already have their post-carets from
  //the serialized data (or none, for old-format data); don't let the next
  //StorePostCaretsInUndoItems() call overwrite them with a new command's carets
  FCountAtPostCaretsUpdate:= FUndoList.Count;
end;

procedure TATStrings.SetUndoLimit(AValue: integer);
begin
  if Assigned(FUndoList) then
    FUndoList.MaxCount:= AValue;
end;

procedure TATStrings.DoDetectEndings;
begin
  if not IsIndexValid(0) then Exit;
  FEndings:= LinesEnds[0]; //no range-check needed
  if FEndings=TATLineEnds.None then
    FEndings:= cLineEndOsDefault;
end;

function TATStrings.TextSubstring(AX1, AY1, AX2, AY2: SizeInt;
  const AEolString: UnicodeString = #10): atString;
var
  List: TStringList;
  i: SizeInt;
begin
  Result:= '';
  if AY1>AY2 then Exit;
  if not IsIndexValid(AY1) then Exit;
  if not IsIndexValid(AY2) then Exit;

  if AY1=AY2 then
    Exit(LineSub(AY1, AX1+1, AX2-AX1));

  //first line
  List:= TStringList.Create;
  try
    List.LineBreak:= UTF8Encode(AEolString);
    List.TrailingLineBreak:= false;

    //first
    List.Add(UTF8Encode(LineSub(AY1, AX1+1, MaxInt)));

    //middle
    for i:= AY1+1 to AY2-1 do
      List.Add(UTF8Encode(Lines[i]));

    //last line
    List.Add(UTF8Encode(LineSub(AY2, 1, AX2)));

    Result:= UTF8Decode(List.Text);
  finally
    FreeAndNil(List);
  end;
end;

function TATStrings.TextSubstringLength(AX1, AY1, AX2, AY2: SizeInt;
  const AEolString: UnicodeString = #10): SizeInt;
var
  NLen, NLenEol, i: SizeInt;
begin
  Result:= 0;
  if AY1>AY2 then Exit;
  if not IsIndexValid(AY1) then Exit;
  if not IsIndexValid(AY2) then Exit;

  NLenEol:= Length(AEolString);

  if AY1=AY2 then
  begin
    NLen:= LinesLen[AY1];
    Exit(Max(0, Min(NLen, AX2)-AX1));
  end;

  //first line
  NLen:= LinesLen[AY1];
  Result:= Max(0, NLen-AX1);

  //middle
  for i:= AY1+1 to AY2-1 do
  begin
    NLen:= LinesLen[i];
    Result+= NLen+NLenEol;
  end;

  //last line
  NLen:= LinesLen[AY2];
  Result+= Min(NLen, AX2)+NLenEol;
end;

procedure TATStrings.SetGroupMark;
begin
  if Assigned(FUndoList) then
    FUndoList.SoftMark:= true;
end;

procedure TATStrings.BeginUndoGroup;
begin
  Inc(FUndoGroupCounter);
  if Assigned(FUndoList) then
  begin
    if FUndoList.Locked then exit;
    //softmark if not-nested call
    if FUndoGroupCounter=1 then
      FUndoList.SoftMark:= true;
    //hardmark always
    FUndoList.HardMark:= true;
  end;
end;

procedure TATStrings.EndUndoGroup;
begin
  if FUndoGroupCounter>0 then
    Dec(FUndoGroupCounter)
  else
    FUndoGroupCounter:= 0;

  if FUndoGroupCounter=0 then
    if Assigned(FUndoList) then
    begin
      if FUndoList.Locked then exit;
      FUndoList.HardMark:= false;
    end;
end;

procedure TATStrings.UndoSingle_Begin(ACurList: TATUndoList; AAction: TATEditAction;
  ACommandCode: integer; ASoftMarked, AHardMarked, AWithoutPause: boolean;
  const ACarets: TATPointPairArray;
  out AEnableEventAfter: boolean; out AEventX, AEventY: SizeInt);
var
  bEnableEventBefore, bBlockEventBefore: boolean;
begin
  CommandCode:= ACommandCode;
  ACurList.Locked:= true;

  case AAction of
    TATEditAction.Change,
    TATEditAction.Delete,
    TATEditAction.Insert:
      AEnableEventAfter:= ASoftMarked or AHardMarked;
    TATEditAction.CaretJump:
      AEnableEventAfter:= true;
    else
      AEnableEventAfter:= false;
  end;

  if Length(ACarets)>0 then
  begin
    AEventX:= ACarets[0].X;
    AEventY:= ACarets[0].Y;
  end
  else
  begin
    AEventX:= -1;
    AEventY:= -1;
  end;

  bEnableEventBefore:= (AEventY>=0) and (AEventY<>FLastUndoY);
  FLastUndoY:= AEventY;

  //fixing issue #3427, flag nnnAfter must be false if nnnBefore=false
  if not bEnableEventBefore then
    AEnableEventAfter:= false;

  if AWithoutPause then
  begin
    bEnableEventBefore:= false;
    AEnableEventAfter:= false;
  end;

  if bEnableEventBefore then
    if Assigned(FOnUndoBefore) then
    begin
      bBlockEventBefore:= false;
      FOnUndoBefore(Self, AEventX, AEventY, bBlockEventBefore);
      if bBlockEventBefore then
        AEnableEventAfter:= false;
    end;
end;

procedure TATStrings.UndoSingle_End(ACurList: TATUndoList; ADeleteLast,
  AEnableEventAfter: boolean; AEventX, AEventY: SizeInt);
begin
  ACurList.Locked:= false;
  if ADeleteLast then
    ACurList.DeleteLast;
  ActionDeleteDupFakeLines;

  if AEnableEventAfter then
    if Assigned(FOnUndoAfter) then
      FOnUndoAfter(Self, AEventX, AEventY);

  CommandCode:= 0;
end;


function TATStrings.UndoSingle(ACurList: TATUndoList; AGrouped: boolean;
  out ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext: boolean;
  out ACommandCode: integer;
  out ATickCount: QWord;
  out ALineIndexFailed: integer): boolean;
var
  CurItem, PrevItem: TATUndoItem;
  CurAction: TATEditAction;
  CurLineEnd: TATLineEnds;
  CurLineState: TATLineState;
  CurCaretsArray: TATPointPairArray;
  CurCaretsArray2: TATPointPairArray;
  CurPostCaretsArray: TATPointPairArray;
  CurPostCaretsArray2: TATPointPairArray;
  CurMarkersArray: TATMarkerMarkerArray;
  CurMarkersArray2: TATMarkerMarkerArray;
  CurAttribsArray: TATMarkerAttribArray;
  CurIndex: SizeInt;
  CurText: atString;
  OtherList: TATUndoList;
  NCurCount, NStringsCount, NIndexMin: SizeInt;
  NEventX, NEventY: SizeInt;
  NOtherCountBefore: integer;
  i: integer;
  bWithoutPause,
  bArraysDisabled,
  bEnableEventAfter: boolean;
begin
  Result:= true;
  ASoftMarked:= true;
  AHardMarked:= false;
  AHardMarkedNext:= false;
  AUnmodifiedNext:= false;
  ACommandCode:= 0;
  ATickCount:= 0;
  ALineIndexFailed:= -1;
  if FReadOnly then Exit;
  if ACurList=nil then Exit;

  //Performance path for large runs produced by block insert/delete operations.
  //Keep this decision inside UndoSingle so there is only one normal undo entry point.
  if AGrouped and (not FReadOnly) and (not FOneLine) then
  begin
    CurItem:= ACurList.Last;
    if (CurItem<>nil) and (CurItem.ItemIndex>=0) and
       (CurItem.ItemIndex<Count) then
    begin
      CurIndex:= CurItem.ItemIndex;
      NCurCount:= UndoCountRun(ACurList, CurItem.ItemAction, CurIndex, NIndexMin);
      if NCurCount>=ATStrings_MinUndoRunCount then
        case CurItem.ItemAction of
          TATEditAction.Insert:
            //range of lines, which the run deletes, is NIndexMin..NIndexMin+NCurCount-1,
            //it must exist in the list (for same-index runs NIndexMin=CurIndex,
            //for consecutive-index runs NIndexMin is the minimal index of run)
            if NIndexMin+NCurCount<=Count then
              Exit(UndoRunInserts(ACurList, NIndexMin, NCurCount,
                ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext,
                ACommandCode, ATickCount, ALineIndexFailed));
          TATEditAction.Delete:
            Exit(UndoRunDeletes(ACurList, CurIndex, NCurCount,
              ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext,
              ACommandCode, ATickCount, ALineIndexFailed));
        end;
    end;
  end;

  CurItem:= ACurList.Last;
  if CurItem=nil then Exit;
  CurAction:= CurItem.ItemAction;
  CurIndex:= CurItem.ItemIndex;

  //CurIndex=Count is allowed, CudaText issue #3258
  if (CurIndex>Count) then CurIndex:= Count;
  if (CurIndex<0) then Exit;

  CurText:= CurItem.ItemText;
  CurLineEnd:= CurItem.ItemEnd;
  CurLineState:= CurItem.ItemLineState;
  CurCaretsArray:= CurItem.ItemCarets;
  CurCaretsArray2:= CurItem.ItemCarets2;
  CurPostCaretsArray:= CurItem.ItemCaretsPost;
  CurPostCaretsArray2:= CurItem.ItemCaretsPost2;
  CurMarkersArray:= CurItem.ItemMarkers;
  CurMarkersArray2:= CurItem.ItemMarkers2;
  CurAttribsArray:= CurItem.ItemAttribs;
  bArraysDisabled:= CurItem.ItemArraysDisabled;
  ACommandCode:= CurItem.ItemCommandCode;
  ASoftMarked:= CurItem.ItemSoftMark;
  AHardMarked:= CurItem.ItemHardMark;
  ATickCount:= CurItem.ItemTickCount;
  NCurCount:= ACurList.Count;
  bWithoutPause:= IsCommandToUndoInOneStep(ACommandCode);

  //note: do not break this issue https://github.com/Alexey-T/CudaText/issues/2677
  if NCurCount>=2 then
  begin
    PrevItem:= ACurList[NCurCount-2];
    AHardMarkedNext:= PrevItem.ItemHardMark;
    AUnmodifiedNext:= PrevItem.ItemAction=TATEditAction.ClearModified;
  end;

  //don't undo if one item left: unmodified-mark
  if ACurList.IsEmpty then exit;
  //affect Redo list's items ACommandCode
  CommandCode:= ACommandCode;

  CurItem:= nil;

  if ACurList=FUndoList then
    OtherList:= FRedoList
  else
    OtherList:= FUndoList;

  //2026.10 (CudaText #6249): remember which mirror-items this undo-step creates
  //in OtherList (edit-ops below add them), to fix up their carets afterwards
  NOtherCountBefore:= OtherList.Count;

  UndoSingle_Begin(ACurList, CurAction, ACommandCode, ASoftMarked, AHardMarked,
    bWithoutPause, CurCaretsArray, bEnableEventAfter, NEventX, NEventY);

  try
    case CurAction of
      TATEditAction.Change:
        begin
          if IsIndexValid(CurIndex) then
          begin
            if LinesLen[CurIndex]>ATEditorOptions.MaxLineLenForUndo then
            begin
              ALineIndexFailed:= CurIndex;
              exit(false);
            end;
            if Lines[CurIndex]<>CurText then //check first, fixing CudaText #6097
              Lines[CurIndex]:= CurText;
            if LinesState[CurIndex]<>CurLineState then
              LinesState[CurIndex]:= CurLineState;
            //force caret to line CurIndex, to fix wrong undo-data after first undo/redo with caret-jump (CudaText #6027)
            if Length(CurCaretsArray)=1 then
              if CurCaretsArray[0].Y2=-1 then //fix CudaText #6249
                CurCaretsArray[0].Y:= CurIndex;
          end;
        end;

      TATEditAction.ChangeEol:
        begin
          if IsIndexValid(CurIndex) then
          begin
            if LinesEnds[CurIndex]<>CurLineEnd then
              LinesEnds[CurIndex]:= CurLineEnd;
            if LinesState[CurIndex]<>CurLineState then
              LinesState[CurIndex]:= CurLineState;
            //force caret to line CurIndex, to fix wrong undo-data after first undo/redo with caret-jump (CudaText #6027)
            if Length(CurCaretsArray)=1 then
              if CurCaretsArray[0].Y2=-1 then //fix CudaText #6249
                CurCaretsArray[0].Y:= CurIndex;
          end;
        end;

      TATEditAction.Insert:
        begin
          if IsIndexValid(CurIndex) then
          begin
            if LinesLen[CurIndex]>ATEditorOptions.MaxLineLenForUndo then
            begin
              ALineIndexFailed:= CurIndex;
              exit(false);
            end;
            LineDelete(CurIndex, true{AForceLast});
            //don't do CurCaretsArray[0].Y:= CurIndex, to fix CudaText #6097 part-2
          end;
        end;

      TATEditAction.Delete:
        begin
          if CurIndex>=Count then
          begin
            LineAddRaw(CurText, CurLineEnd);
            ActionFixEolBeforeLast;
            //fixing CudaText #6097
            //2026.09 (issue #385): don't create the fake caret for items with
            //disabled arrays: such item must not touch the current carets
            if (Length(CurCaretsArray)=0) and (not bArraysDisabled) then
            begin
              SetLength(CurCaretsArray, 1);
              CurCaretsArray[0].X:= 0;
              CurCaretsArray[0].Y:= CurIndex;
              CurCaretsArray[0].X2:= -1;
              CurCaretsArray[0].Y2:= -1;
            end;
          end
          else
            LineInsertRaw(CurIndex, CurText, CurLineEnd);
          if IsIndexValid(CurIndex) then
            LinesState[CurIndex]:= CurLineState;
          //don't do CurCaretsArray[0].Y:= CurIndex, to fix CudaText #6097 part-3
        end;

      TATEditAction.Add:
        begin
          NStringsCount:= Count;
          if NStringsCount>1 then
          begin
            if LinesLen[NStringsCount-1]>ATEditorOptions.MaxLineLenForUndo then
            begin
              ALineIndexFailed:= NStringsCount-1;
              exit(false);
            end;
            LineDelete(NStringsCount-1, false);
            ActionDeleteFakeLineAndFinalEol; //fixes CudaText #5379
          end
          else
          if IsIndexValid(0) then
            Lines[0]:= ''
          else
            LineAdd('');
        end;

      TATEditAction.ClearModified:
        begin
          OtherList.AddUnmodifiedMark;
          exit;
        end;

      TATEditAction.CaretJump:
        begin
          OtherList.Add(
            CurAction,
            0,
            '',
            TATLineEnds.None,
            TATLineState.None,
            CurCaretsArray,
            CurCaretsArray2,
            CurMarkersArray,
            CurMarkersArray2,
            CurAttribsArray,
            ACommandCode,
            FRunningUndoOrRedo
            );

          //for CaretJump items, ItemMarkers has special meaning, caret-jump pos
          if FRunningUndoOrRedo=TATEditorRunningUndoOrRedo.Redo then
            if Length(CurMarkersArray)>0 then
            begin
              SetLength(CurCaretsArray, 1);
              CurCaretsArray[0].X:= CurMarkersArray[0].PosX;
              CurCaretsArray[0].Y:= CurMarkersArray[0].PosY;
              CurCaretsArray[0].X2:= -1;
              CurCaretsArray[0].Y2:= -1;
              CurCaretsArray2:= CurCaretsArray;
            end;
        end;
    end;

    //2026.10 (CudaText #6249, VS Code-like redo): fix up carets of mirror-items,
    //which this undo-step just created in OtherList. Mirror-item carets were
    //captured from the CURRENT editor state (before this undo-step restored its
    //own carets), for multi-step undo runs they are stale (e.g. selection
    //restored by the previous undo-step), which gave 'redoes the selection too'
    //behavior. VS Code instead restores afterCursorState on Redo: carets as they
    //were AFTER the edit-command finished, stored in ItemCaretsPost of the
    //undone item. Also mirror gets ItemCaretsPost = source's ItemCarets
    //(beforeCursorState), so the next swap (Redo of this mirror creates a
    //mirror-back item) restores it on Undo deterministically.
    //Skipped for CaretJump/ClearModified (no post-state, keep old behavior) and
    //for items with disabled arrays (issue #385).
    if not (CurAction in [TATEditAction.CaretJump, TATEditAction.ClearModified]) then
      for i:= NOtherCountBefore to OtherList.Count-1 do
      begin
        CurItem:= OtherList.Items[i];
        if CurItem=nil then Continue;
        if CurItem.ItemArraysDisabled then Continue;
        if Length(CurItem.ItemCarets)>0 then
        begin
          if Length(CurPostCaretsArray)>0 then
            CurItem.ItemCarets:= Copy(CurPostCaretsArray);
          CurItem.ItemCaretsPost:= Copy(CurCaretsArray);
        end
        else
        //2026.10 (CudaText #6027, 'eaten' undo steps): mirror-items WITHOUT
        //captured carets (all mirrors added after the 1st item of this
        //undo/redo step, when EnabledCaretsInUndo=False, CudaText #6097 part-3)
        //must still get the before-state (source's ItemCarets) in
        //ItemCaretsPost. On the next direction swap, such mirror is the 1st
        //processed item of its mirror-group, and the terminator-mirror of THAT
        //pass takes its ItemCarets from this ItemCaretsPost. Without it, that
        //terminator keeps the stale carets captured at redo/undo time, so
        //after Redo-then-Undo cycles, undoing a multi-item command (e.g. paste)
        //restored a wrong caret line: text was correctly undone, but the caret
        //jumped elsewhere - the step was never visible, like 2 undos in 1 click.
        //Shared array (no Copy) is safe: ItemCaretsPost is never modified in
        //place, and the source item is freed right after this undo-step, the
        //dynarray refcount keeps the data alive - same sharing which
        //StorePostCaretsInUndoItems() and UndoRun*() already rely on.
        if Length(CurCaretsArray)>0 then
          CurItem.ItemCaretsPost:= CurCaretsArray;
        if Length(CurItem.ItemCarets2)>0 then
        begin
          if Length(CurPostCaretsArray2)>0 then
            CurItem.ItemCarets2:= Copy(CurPostCaretsArray2);
          CurItem.ItemCaretsPost2:= Copy(CurCaretsArray2);
        end
        else
        if Length(CurCaretsArray2)>0 then
          CurItem.ItemCaretsPost2:= CurCaretsArray2;
      end;

    //2026.09 (issue #385): items with disabled arrays must NOT touch the current
    //carets/markers/attribs, so all Set*Array() calls are skipped for them
    //(SetMarkersArray(nil)/SetAttribsArray(nil) would clear the current state)
    if not bArraysDisabled then
    begin
      if Length(CurCaretsArray)>0 then
        SetCaretsArray(CurCaretsArray);
      if Length(CurCaretsArray2)>0 then
        SetCaretsArray2(CurCaretsArray2);

      if CurAction<>TATEditAction.CaretJump then
      begin
        SetMarkersArray(CurMarkersArray);
        SetMarkersArray2(CurMarkersArray2);
        SetAttribsArray(CurAttribsArray);
      end;
    end;

  finally
    UndoSingle_End(ACurList, Result, bEnableEventAfter, NEventX, NEventY);
  end;
end;

function TATStrings.UndoCountRun(ACurList: TATUndoList; AAction: TATEditAction;
  ALineIndex: SizeInt; out AIndexMin: SizeInt): SizeInt;
{
2026.09: performance fix. Counts trailing undo-items in ACurList, which make a "run":
all items have same action, and their line indexes make one of these patterns
(index of item N-1, which is processed first, is ALineIndex):
- same index for all items: runs are made by LineBlockInsert()
  (ed.replace_lines) and by UndoRunInserts();
- consecutive indexes: for Delete-runs, popped indexes grow by 1
  (LineBlockDelete pushes items from ALine2 downto ALine1, so they pop
  in increasing order ALine1, ALine1+1, ...); for Insert-runs, popped
  indexes decrease by 1 (mirror items re-created on undo of a
  LineBlockDelete run). Other patterns are not optimized, so classic
  per-item undo handles them.
AIndexMin gets the minimal line index of the run: it's the start index of
the line-range, which the whole run deletes/inserts.
Run ends at item with SoftMark: that item is undone last, and UndoOrRedo()
loop breaks after it, so it's included in the run.
}
var
  Item: TATUndoItem;
  N: SizeInt;
  NIndex: SizeInt;
  bStepKnown: boolean;
  NStep: SizeInt;
begin
  Result:= 0;
  AIndexMin:= ALineIndex;
  NStep:= 0;
  bStepKnown:= false;
  N:= ACurList.Count;
  while Result<N do
  begin
    Item:= ACurList.Items[N-1-Result];
    if Item=nil then Break;
    if Item.ItemAction<>AAction then Break;

    if Result=0 then
      NIndex:= Item.ItemIndex
    else
    if bStepKnown then
    begin
      //continue the detected pattern
      Inc(NIndex, NStep);
      if Item.ItemIndex<>NIndex then Break;
    end
    else
    begin
      //2nd item of the run detects the pattern: same index, or +1, or -1
      if Item.ItemIndex=NIndex then
        NStep:= 0
      else
      if (AAction=TATEditAction.Delete) and (Item.ItemIndex=NIndex+1) then
        NStep:= 1
      else
      if (AAction=TATEditAction.Insert) and (Item.ItemIndex=NIndex-1) then
        NStep:= -1
      else
        Break;
      bStepKnown:= true;
      NIndex:= Item.ItemIndex;
    end;

    Inc(Result);
    if Item.ItemSoftMark then Break;
  end;

  if NStep<0 then
    AIndexMin:= ALineIndex-Result+1
  else
    AIndexMin:= ALineIndex;
end;

function TATStrings.UndoRunInserts(ACurList: TATUndoList; ALineIndex, ACount: SizeInt;
  out ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext: boolean;
  out ACommandCode: integer;
  out ATickCount: QWord;
  out ALineIndexFailed: integer): boolean;
{
2026.09: performance fix. Undo/redo of a run of ACount undo-items: all are
TATEditAction.Insert, ALineIndex is the minimal ItemIndex of the run.
Two run kinds are handled (detection is done in UndoCountRun):
- same ItemIndex for all items: runs are created by LineBlockInsert()
  (called from TextReplaceLines_UTF8, CudaText's ed.replace_lines);
- consecutive ItemIndex, popped indexes decrease by 1: mirror items,
  which LineInsertRaw() re-creates on undo of a LineBlockDelete() run
  (e.g. redo of DEL with many selected lines, issue #368).

It makes the same work as UndoSingle() called for each item separately:
- same redo-items are created (one per deleted line, with same texts/ends/states);
- same OnUndoBefore/OnUndoAfter events in same cases;
- same final carets/markers/attribs are restored (values of the last item);
- same mark-handling of 'other' list items;
- same handling of too long lines (partial undo, then exit(False)).
Line-change events (OnChangeLog, OnChangeEx) are coalesced: one event for
the whole range, with AItemCount>1, like TextInsert() already does.

Only the physical deletion is changed: ONE FList.DeleteRange() call instead of
ACount of FList.Delete() calls, each of which moved all tail items (O(n^2) total).
Caller checks: ALineIndex>=0, ALineIndex+ACount<=Count, items form a run.
}
var
  CurItem, PrevItem: TATUndoItem;
  CurCaretsArray, CurCaretsArray2: TATPointPairArray;
  CurMarkersArray, CurMarkersArray2: TATMarkerMarkerArray;
  CurAttribsArray: TATMarkerAttribArray;
  LastCaretsArray, LastCaretsArray2: TATPointPairArray;
  LastMarkersArray, LastMarkersArray2: TATMarkerMarkerArray;
  LastAttribsArray: TATMarkerAttribArray;
  RunCarets, RunCarets2: TATPointPairArray;
  RunPostCarets, RunPostCarets2: TATPointPairArray;
  RunMarkers, RunMarkers2: TATMarkerMarkerArray;
  RunAttribs: TATMarkerAttribArray;
  bLastCarets, bLastCarets2: boolean;
  bFirstMirror: boolean;
  bArraysDisabled, bRunArrays: boolean;
  OtherList: TATUndoList;
  ItemData: PATStringItem;
  NEventX, NEventY: SizeInt;
  bWithoutPause, bEnableEventAfter, bConsecutive: boolean;
  bCurHardMarked, bCurHardMarkedNext, bCurUnmodifiedNext: boolean;
  j, N, NRunCount, NItemIndex, NLineIndex, NRangeStart: SizeInt;
  NOtherCountBefore: integer;
begin
  Result:= true;
  ASoftMarked:= true;
  AHardMarked:= false;
  AHardMarkedNext:= false;
  AUnmodifiedNext:= false;
  ACommandCode:= 0;
  ATickCount:= 0;
  ALineIndexFailed:= -1;
  bLastCarets:= false;
  bLastCarets2:= false;
  RunPostCarets:= nil;
  RunPostCarets2:= nil;
  LastCaretsArray:= nil;
  LastCaretsArray2:= nil;
  LastMarkersArray:= nil;
  LastMarkersArray2:= nil;
  LastAttribsArray:= nil;

  N:= ACurList.Count;
  if ACurList=FUndoList then
    OtherList:= FRedoList
  else
    OtherList:= FUndoList;

  //detect the run kind: for same-index runs, the top item's index is ALineIndex;
  //for consecutive runs, popped indexes decrease by 1, so the top item's index
  //is ALineIndex+ACount-1 (ACount>=2 is guaranteed by ATStrings_MinUndoRunCount)
  bConsecutive:= (ACount>=2) and (ACurList.Items[N-1].ItemIndex>ALineIndex);

  //pre-scan for too long lines: same check as UndoSingle() does per item.
  //UndoSingle() checks LinesLen[CurIndex] of each item; for same-index runs,
  //lines 0..j-1 are already deleted in it, so j-th item checks line ALineIndex+j
  //here; for consecutive runs, item's line is not shifted by previous deletes
  //(they are above), so it checks line of item's own index
  NRunCount:= ACount;
  for j:= 0 to ACount-1 do
  begin
    if bConsecutive then
      NLineIndex:= ALineIndex+ACount-1-j
    else
      NLineIndex:= ALineIndex+j;
    if LinesLen[NLineIndex] > ATEditorOptions.MaxLineLenForUndo then
    begin
      NRunCount:= j; //only items 0..j-1 are undone, item j will fail
      //same value which UndoSingle() reports: CurIndex of failing item,
      //it equals ALineIndex for same-index runs, item's index for consecutive
      if bConsecutive then
        ALineIndexFailed:= NLineIndex
      else
        ALineIndexFailed:= ALineIndex;
      Result:= false;
      Break;
    end;
  end;

  {
  2026.09 (CudaText issue #6480): capture carets/markers/attribs ONCE for all
  mirror-items of the run. The loop below fires no events (bWithoutPause=true
  for all items, DoEventChange is fired once after the loop), and Set*Array()
  are called only after the loop, so per-item AddUndoItem() captured the SAME
  values ACount times: with M live attribs/markers, it was O(ACount*M) time and
  RAM (60K lines with 30K attribs = minutes of Undo, ~100 GB of memory
  traffic). AddUndoItemEx() passes the arrays to all items, which SHARE them.
  Carets: only the first mirror item gets them - after it, OtherList is not
  empty anymore, and the loop sets FEnabledCaretsInUndo to false, exactly like
  per-item AddUndoItem() behaved.
  }
  if FEnabledCaretsInUndo then
  begin
    RunCarets:= GetCaretsArray;
    RunCarets2:= GetCaretsArray2;
    //2026.10 (CudaText #6249, VS Code-like redo): prefer the post-edit carets
    //(afterCursorState) stored in the run's source item with real arrays
    //(first item of the run, index N-ACount); mirrors then restore them on Redo,
    //instead of the carets captured at undo-time
    if N-ACount>=0 then
    begin
      CurItem:= ACurList.Items[N-ACount];
      if (CurItem<>nil) and (not CurItem.ItemArraysDisabled) then
      begin
        if Length(CurItem.ItemCaretsPost)>0 then
          RunCarets:= CurItem.ItemCaretsPost;
        if Length(CurItem.ItemCaretsPost2)>0 then
          RunCarets2:= CurItem.ItemCaretsPost2;
        RunPostCarets:= CurItem.ItemCarets;
        RunPostCarets2:= CurItem.ItemCarets2;
      end;
    end;
  end
  else
  begin
    RunCarets:= nil;
    RunCarets2:= nil;
  end;
  NOtherCountBefore:= OtherList.Count;
  RunMarkers:= GetMarkersArray;
  RunMarkers2:= GetMarkersArray2;
  RunAttribs:= GetAttribsArray;
  bFirstMirror:= true;
  //2026.09 (issue #385): True, if any processed undo-item had non-disabled arrays;
  //when all processed items had ItemArraysDisabled, the final Set*Array() calls
  //must be skipped (they must not touch the current carets/markers/attribs)
  bRunArrays:= false;

  for j:= 0 to NRunCount-1 do
  begin
    CurItem:= ACurList.Items[N-1-j];
    ASoftMarked:= CurItem.ItemSoftMark;
    AHardMarked:= CurItem.ItemHardMark;
    bCurHardMarked:= CurItem.ItemHardMark;
    ACommandCode:= CurItem.ItemCommandCode;
    ATickCount:= CurItem.ItemTickCount;

    bCurHardMarkedNext:= false;
    bCurUnmodifiedNext:= false;
    if N-j>=2 then
    begin
      PrevItem:= ACurList.Items[N-j-2];
      bCurHardMarkedNext:= PrevItem.ItemHardMark;
      bCurUnmodifiedNext:= PrevItem.ItemAction=TATEditAction.ClearModified;
    end;
    AHardMarkedNext:= bCurHardMarkedNext;
    AUnmodifiedNext:= bCurUnmodifiedNext;

    CurCaretsArray:= CurItem.ItemCarets;
    CurCaretsArray2:= CurItem.ItemCarets2;
    CurMarkersArray:= CurItem.ItemMarkers;
    CurMarkersArray2:= CurItem.ItemMarkers2;
    CurAttribsArray:= CurItem.ItemAttribs;
    bArraysDisabled:= CurItem.ItemArraysDisabled;
    //2026.09: always disable pause-events for items of a bulk run:
    //one undo step must not scroll/pause the editor in its middle
    bWithoutPause:= true;

    UndoSingle_Begin(ACurList, CurItem.ItemAction, ACommandCode,
      ASoftMarked, AHardMarked, bWithoutPause, CurCaretsArray,
      bEnableEventAfter, NEventX, NEventY);

    try
      //same as UndoSingle() for TATEditAction.Insert:
      //  LineDelete(ALineIndex, AForceLast=true)
      //but physical deletion is deferred to single DeleteRange() below.
      //NItemIndex: index of undo-item re-created for 'other' list, and index
      //for events: it's the item's CurIndex. NLineIndex: index of line, which
      //is deleted by this item (and its text/ends are re-created) - for
      //same-index runs, j-th item deletes line ALineIndex+j (previous lines
      //are already deleted, so line 'slides' to ALineIndex); for consecutive
      //runs, j-th item deletes line of its own index (previous deletes are
      //above it, so it doesn't move)
      if bConsecutive then
      begin
        NItemIndex:= ALineIndex+ACount-1-j;
        NLineIndex:= NItemIndex;
      end
      else
      begin
        NItemIndex:= ALineIndex;
        NLineIndex:= ALineIndex+j;
      end;
      ItemData:= FList.GetItem(NLineIndex);
      UpdateModified;
      //2026.09 (issue #385): only the 1st created mirror-item stores the captured
      //arrays; other mirror-items get AArraysDisabled=True (empty arrays, not
      //applied on undo/redo), which gives the big RAM saving for huge runs
      if bFirstMirror then
      begin
        bFirstMirror:= false;
        AddUndoItemEx(TATEditAction.Delete, NItemIndex,
          ItemData^.Line, ItemData^.LineEnds, ItemData^.LineState, FCommandCode,
          RunCarets, RunCarets2, RunMarkers, RunMarkers2, RunAttribs);
      end
      else
        AddUndoItemEx(TATEditAction.Delete, NItemIndex,
          ItemData^.Line, ItemData^.LineEnds, ItemData^.LineState, FCommandCode,
          nil, nil, nil, nil, nil,
          true{AArraysDisabled, issue #385});

      //remember the last values of carets/markers/attribs: they are applied
      //once after the loop (coalesced events), see comment below.
      //2026.09 (issue #385): items with disabled arrays don't contribute here:
      //their empty arrays must not clear the collected values. The run is
      //processed from the last-created item down to the 1st-created one, which
      //is the only item with real arrays, so it gives the final values
      if not bArraysDisabled then
      begin
        bRunArrays:= true;
        if Length(CurCaretsArray)>0 then
        begin
          LastCaretsArray:= CurCaretsArray;
          bLastCarets:= true;
        end;
        if Length(CurCaretsArray2)>0 then
        begin
          LastCaretsArray2:= CurCaretsArray2;
          bLastCarets2:= true;
        end;
        LastMarkersArray:= CurMarkersArray;
        LastMarkersArray2:= CurMarkersArray2;
        LastAttribsArray:= CurAttribsArray;
      end;
    finally
      UndoSingle_End(ACurList, true, bEnableEventAfter, NEventX, NEventY);
    end;

    //same as UndoOrRedo() loop does after each UndoSingle() call
    if not OtherList.IsEmpty then //for CudaText #6097 part-3
      FEnabledCaretsInUndo:= false;

    //handle unmodified
    if bCurUnmodifiedNext then
      FModified:= false;

    //apply Hardmark to ListOther
    if bCurHardMarked then
      if OtherList.Count>0 then
        OtherList.Last.ItemHardMark:= true;
  end;

  //2026.10 (CudaText #6249, VS Code-like redo): store the before-state carets
  //in the 1st created mirror-item (the only one with real arrays), so the next
  //Redo of this mirror-run transfers them to its mirror-back items, and Undo
  //of that run restores the pre-edit carets deterministically
  if (NOtherCountBefore<OtherList.Count) and
     ((Length(RunPostCarets)>0) or (Length(RunPostCarets2)>0)) then
  begin
    CurItem:= OtherList.Items[NOtherCountBefore];
    if (CurItem<>nil) and (not CurItem.ItemArraysDisabled) then
    begin
      if Length(RunPostCarets)>0 then
        CurItem.ItemCaretsPost:= RunPostCarets;
      if Length(RunPostCarets2)>0 then
        CurItem.ItemCaretsPost2:= RunPostCarets2;
    end;
  end;

  //physical deletion of all undone lines, in one operation;
  //same result as per-item LineDelete() calls. For same-index runs, items
  //0..NRunCount-1 deleted lines ALineIndex..ALineIndex+NRunCount-1; for
  //consecutive runs, item j deletes line of index ALineIndex+ACount-1-j,
  //so items 0..NRunCount-1 deleted lines ALineIndex+ACount-NRunCount..
  //ALineIndex+ACount-1 (top part of the range; full range when no failure)
  if NRunCount>0 then
  begin
    if bConsecutive then
    begin
      NRangeStart:= ALineIndex+ACount-NRunCount;
    end
    else
    begin
      NRangeStart:= ALineIndex;
    end;

    //coalesced events for the whole deleted range (same as UndoRunDeletes(),
    //see comment there): old code fired them per line, N event-roundtrips
    //into the editor made undo of big blocks seconds-slow.
    //2026.09: events are fired BEFORE the physical deletion, like LineDelete()
    //does; WrapStructRecord() needs the deleted lines to be still present
    //(it hashes their texts, to reuse wrap-items on redo)
    //
    //2026.09 FIX (fatal bug after Sep 2, 2026): physical delete and fake-line
    //fixup must run with ACurList LOCKED, exactly like per-item processing did
    //(LineDelete(...,AForceLast=true) was called inside UndoSingle, with the
    //list locked). When the run's deletion empties the document (or the new
    //last line has an EOL), ActionAddFakeLineIfNeeded calls LineAddRaw ->
    //AddUndoItem(Add,...). With both undo-lists UNLOCKED (as it was here),
    //AddUndoItem did two fatal things:
    //  1) cleared FRedoList/other-list ('if not FUndoList.Locked and not
    //     FRedoList.Locked then FRedoList.Clear'), destroying ALL mirror-items
    //     just created by the loop above -> after Undo, Redo had no items and
    //     the document became EMPTY (data loss, e.g. replace_lines of 25+
    //     lines + Undo + Redo gave empty text);
    //  2) added the Add-item to the WRONG list (current list, being consumed,
    //     instead of the other list).
    //With the lock held, AddUndoItem routes the mirror Add-item to the other
    //list and never clears it - same as classic per-item undo.
    ACurList.Locked:= true;
    try
      DoEventLog(NRangeStart);
      DoEventChange(TATLineChangeKind.Deleted, NRangeStart, NRunCount);

      if bConsecutive then
        FList.DeleteRange(ALineIndex+ACount-NRunCount, ALineIndex+ACount-1)
      else
        FList.DeleteRange(ALineIndex, ALineIndex+NRunCount-1);

      //LineDelete(AForceLast=true) was made per item, same final fixup here
      ActionAddFakeLineIfNeeded;
    finally
      ACurList.Locked:= false;
    end;

    //2026.09 (issue #385): if no processed item had arrays (all had them disabled),
    //don't touch the current carets/markers/attribs at all
    if bRunArrays then
    begin
      if bLastCarets then
        SetCaretsArray(LastCaretsArray);
      if bLastCarets2 then
        SetCaretsArray2(LastCaretsArray2);
      SetMarkersArray(LastMarkersArray);
      SetMarkersArray2(LastMarkersArray2);
      SetAttribsArray(LastAttribsArray);
    end;
  end;

  if Result then Exit;

  //failing item (too long line): same as UndoSingle() which exits(False):
  //it fires events, doesn't change lines, doesn't remove itself from the list
  CurItem:= ACurList.Items[N-1-NRunCount];
  ASoftMarked:= CurItem.ItemSoftMark;
  AHardMarked:= CurItem.ItemHardMark;
  ACommandCode:= CurItem.ItemCommandCode;
  ATickCount:= CurItem.ItemTickCount;

  bCurHardMarkedNext:= false;
  bCurUnmodifiedNext:= false;
  if N-NRunCount>=2 then
  begin
    PrevItem:= ACurList.Items[N-NRunCount-2];
    bCurHardMarkedNext:= PrevItem.ItemHardMark;
    bCurUnmodifiedNext:= PrevItem.ItemAction=TATEditAction.ClearModified;
  end;
  AHardMarkedNext:= bCurHardMarkedNext;
  AUnmodifiedNext:= bCurUnmodifiedNext;

  CurCaretsArray:= CurItem.ItemCarets;
  CurCaretsArray2:= CurItem.ItemCarets2;
  CurMarkersArray:= CurItem.ItemMarkers;
  CurMarkersArray2:= CurItem.ItemMarkers2;
  CurAttribsArray:= CurItem.ItemAttribs;
  bWithoutPause:= IsCommandToUndoInOneStep(ACommandCode);

  UndoSingle_Begin(ACurList, CurItem.ItemAction, ACommandCode,
    ASoftMarked, AHardMarked, bWithoutPause, CurCaretsArray,
    bEnableEventAfter, NEventX, NEventY);

  try
    //no line deletion: too long line found
  finally
    //no DeleteLast(): item is not undone
    UndoSingle_End(ACurList, false, bEnableEventAfter, NEventX, NEventY);
  end;
end;

function TATStrings.UndoRunDeletes(ACurList: TATUndoList; ALineIndex, ACount: SizeInt;
  out ASoftMarked, AHardMarked, AHardMarkedNext, AUnmodifiedNext: boolean;
  out ACommandCode: integer;
  out ATickCount: QWord;
  out ALineIndexFailed: integer): boolean;
{
2026.09: performance fix. Undo/redo of a run of ACount undo-items: all are
TATEditAction.Delete, ALineIndex is the index of the first processed item
(top item of the run). Two run kinds are handled (detection is done in
UndoCountRun):
- same ItemIndex for all items: runs are created in the 'other' undo-list by
  UndoRunInserts() (one Delete-item per restored line), so Redo of
  ed.replace_lines re-inserts all lines here;
- consecutive ItemIndex, popped indexes grow by 1: runs are created by
  LineBlockDelete() (e.g. DEL with many selected lines, issue #368).
Per-item processing (LineInsertRaw per item) was O(n^2).

It makes the same work as UndoSingle() called for each item separately:
- same redo-items are created (one per deleted line, with same texts/ends/states);
- same OnUndoBefore/OnUndoAfter events in same cases;
- same final carets/markers/attribs are restored (values of the last item);
- same mark-handling of 'other' list items;
Line-change events (OnChangeLog, OnChangeEx) are coalesced: one event for
the whole range, with AItemCount>1, like TextInsert() already does.

Only the physical insert is changed: ONE FList.InsertRange() call opens the
gap for all lines, then items are written to gap slots.
Caller checks: ALineIndex>=0, ALineIndex<Count, items form a run.
}
var
  CurItem, PrevItem: TATUndoItem;
  CurCaretsArray, CurCaretsArray2: TATPointPairArray;
  CurMarkersArray, CurMarkersArray2: TATMarkerMarkerArray;
  CurAttribsArray: TATMarkerAttribArray;
  LastCaretsArray, LastCaretsArray2: TATPointPairArray;
  LastMarkersArray, LastMarkersArray2: TATMarkerMarkerArray;
  LastAttribsArray: TATMarkerAttribArray;
  RunCarets, RunCarets2: TATPointPairArray;
  RunPostCarets, RunPostCarets2: TATPointPairArray;
  RunMarkers, RunMarkers2: TATMarkerMarkerArray;
  RunAttribs: TATMarkerAttribArray;
  bLastCarets, bLastCarets2: boolean;
  bFirstMirror: boolean;
  bArraysDisabled, bRunArrays: boolean;
  OtherList: TATUndoList;
  Item: TATStringItem;
  PItem: PATStringItem;
  NEventX, NEventY: SizeInt;
  bWithoutPause, bEnableEventAfter, bForwardFill: boolean;
  bCurHardMarked, bCurHardMarkedNext, bCurUnmodifiedNext: boolean;
  j, N, NItemIndex, NLineSlot: SizeInt;
  NOtherCountBefore: integer;
begin
  Result:= true;
  ASoftMarked:= true;
  AHardMarked:= false;
  AHardMarkedNext:= false;
  AUnmodifiedNext:= false;
  ACommandCode:= 0;
  ATickCount:= 0;
  ALineIndexFailed:= -1;
  bLastCarets:= false;
  bLastCarets2:= false;
  bFirstMirror:= true;
  //2026.09 (issue #385): True, if any processed undo-item had non-disabled arrays;
  //when all processed items had ItemArraysDisabled, the final Set*Array() calls
  //must be skipped (they must not touch the current carets/markers/attribs)
  bRunArrays:= false;
  LastCaretsArray:= nil;
  LastCaretsArray2:= nil;
  LastMarkersArray:= nil;
  LastMarkersArray2:= nil;
  LastAttribsArray:= nil;
  RunCarets:= nil;
  RunCarets2:= nil;
  RunPostCarets:= nil;
  RunPostCarets2:= nil;
  RunMarkers:= nil;
  RunMarkers2:= nil;
  RunAttribs:= nil;

  N:= ACurList.Count;
  if ACurList=FUndoList then
    OtherList:= FRedoList
  else
    OtherList:= FUndoList;

  //detect the run kind: for same-index runs, the 2nd processed item (list
  //index N-2) has index ALineIndex; for consecutive runs, popped indexes
  //grow by 1, so it has index ALineIndex+1 (ACount>=2 is guaranteed by
  //ATStrings_MinUndoRunCount)
  bForwardFill:= (ACount>=2) and (ACurList.Items[N-2].ItemIndex=ALineIndex+1);

  //2026.09: coalesced events for the whole run (was at the end of function):
  //- fired BEFORE the physical insertion, like LineInsert() does:
  //  WrapStructRecord() must shift edited-line indexes before lines move,
  //  and fake-line ops (recorded by the per-item loop below) are expressed
  //  in coordinates, which already include this insertion;
  //- pause-events (OnUndoBefore/OnUndoAfter) are disabled for all items of
  //  the run (see bWithoutPause in the loop): a bulk run is one undo step,
  //  it must not scroll/pause the editor in the middle of it (also, painting
  //  inside the run needs WrapInfo for a not-yet-complete document state)
  //
  //2026.09 FIX: same lock discipline as per-item processing (UndoSingle ran
  //LineInsertRaw fully inside the locked region). Nothing here calls
  //AddUndoItem, but a re-entrant edit from an event handler (plugin editing
  //the document inside an OnChange event) must not clear the other undo-list
  //and must not push its undo-item into the list being consumed.
  ACurList.Locked:= true;
  try
    DoEventLog(ALineIndex);
    DoEventChange(TATLineChangeKind.Added, ALineIndex, ACount);

    //open the gap for all lines at ALineIndex, in one operation;
    //gap slots are zeroed, same as single Insert() zeroes its slot
    FList.InsertRange(ALineIndex, ACount);

    //slot, where j-th processed item (list index N-1-j) inserts its line:
    //- same-index runs: per-item processing inserted each line at ALineIndex,
    //  and next items pushed it down, so slot for j-th item is
    //  ALineIndex+ACount-1-j (fill from the end of block);
    //- consecutive runs: per-item processing inserted j-th line at its own
    //  index ALineIndex+j, so slot for j-th item is ALineIndex+j (fill forward).
    //For consecutive runs we must fill ALL slots here, BEFORE the per-item loop
    //below: that loop calls ActionDeleteDupFakeLines per item (in UndoSingle_End),
    //and it must see fully-filled lines - with zeroed (empty) slots near the end
    //of list, it would wrongly delete them as 'unneeded fake lines'
    if bForwardFill then
    begin
      for j:= 0 to ACount-1 do
      begin
        CurItem:= ACurList.Items[N-1-j];
        //raw copy of record, like FList.Insert() does with CopyItem();
        //ownership of Item.Buf is transferred to list item, zero local record
        Item.Init(CurItem.ItemText, CurItem.ItemEnd);
        PItem:= FList.GetItem(ALineIndex+j);
        System.Move(Item, PItem^, SizeOf(Item));
        FillChar(Item, SizeOf(Item), 0);
      end;
    end
    else
      PItem:= FList.GetItem(ALineIndex+ACount-1);
  finally
    ACurList.Locked:= false;
  end;

  {
  2026.09 (CudaText issue #6480): capture carets/markers/attribs ONCE for all
  mirror-items of the run. The loop below fires no events (bWithoutPause=true
  for all items, DoEventChange was fired once above, before the loop,
  ActionDeleteDupFakeLines is silent), and Set*Array() are called only after
  the loop, so per-item AddUndoItem() captured the SAME values ACount times:
  with M live attribs/markers, it was O(ACount*M) time and RAM (60K lines with
  30K attribs = minutes of Undo, ~100 GB of memory traffic). AddUndoItemEx()
  passes the arrays to all items, which SHARE them.
  Carets: only the first mirror item gets them - after it, OtherList is not
  empty anymore, and the loop sets FEnabledCaretsInUndo to false, exactly like
  per-item AddUndoItem() behaved.
  }
  if FEnabledCaretsInUndo then
  begin
    RunCarets:= GetCaretsArray;
    RunCarets2:= GetCaretsArray2;
    //2026.10 (CudaText #6249, VS Code-like redo): prefer the post-edit carets
    //(afterCursorState) stored in the run's source item with real arrays
    //(first item of the run, index N-ACount); mirrors then restore them on Redo,
    //instead of the carets captured at undo-time
    if N-ACount>=0 then
    begin
      CurItem:= ACurList.Items[N-ACount];
      if (CurItem<>nil) and (not CurItem.ItemArraysDisabled) then
      begin
        if Length(CurItem.ItemCaretsPost)>0 then
          RunCarets:= CurItem.ItemCaretsPost;
        if Length(CurItem.ItemCaretsPost2)>0 then
          RunCarets2:= CurItem.ItemCaretsPost2;
        RunPostCarets:= CurItem.ItemCarets;
        RunPostCarets2:= CurItem.ItemCarets2;
      end;
    end;
  end;
  NOtherCountBefore:= OtherList.Count;
  RunMarkers:= GetMarkersArray;
  RunMarkers2:= GetMarkersArray2;
  RunAttribs:= GetAttribsArray;

  for j:= 0 to ACount-1 do
  begin
    CurItem:= ACurList.Items[N-1-j];
    ASoftMarked:= CurItem.ItemSoftMark;
    AHardMarked:= CurItem.ItemHardMark;
    bCurHardMarked:= CurItem.ItemHardMark;
    ACommandCode:= CurItem.ItemCommandCode;
    ATickCount:= CurItem.ItemTickCount;

    bCurHardMarkedNext:= false;
    bCurUnmodifiedNext:= false;
    if N-j>=2 then
    begin
      PrevItem:= ACurList.Items[N-j-2];
      bCurHardMarkedNext:= PrevItem.ItemHardMark;
      bCurUnmodifiedNext:= PrevItem.ItemAction=TATEditAction.ClearModified;
    end;
    AHardMarkedNext:= bCurHardMarkedNext;
    AUnmodifiedNext:= bCurUnmodifiedNext;

    CurCaretsArray:= CurItem.ItemCarets;
    CurCaretsArray2:= CurItem.ItemCarets2;
    CurMarkersArray:= CurItem.ItemMarkers;
    CurMarkersArray2:= CurItem.ItemMarkers2;
    CurAttribsArray:= CurItem.ItemAttribs;
    bArraysDisabled:= CurItem.ItemArraysDisabled;
    //2026.09: always disable pause-events for items of a bulk run:
    //one undo step must not scroll/pause the editor in its middle
    bWithoutPause:= true;

    UndoSingle_Begin(ACurList, CurItem.ItemAction, ACommandCode,
      ASoftMarked, AHardMarked, bWithoutPause, CurCaretsArray,
      bEnableEventAfter, NEventX, NEventY);

    try
      //same as UndoSingle() for TATEditAction.Delete:
      //  LineInsertRaw(NItemIndex, CurItem.ItemText, CurItem.ItemEnd)
      //NItemIndex is the item's own index: ALineIndex for same-index runs,
      //ALineIndex+j for consecutive runs
      if bForwardFill then
        NItemIndex:= ALineIndex+j
      else
        NItemIndex:= ALineIndex;
      UpdateModified;
      //2026.09 (issue #385): only the 1st created mirror-item stores the captured
      //arrays; other mirror-items get AArraysDisabled=True (empty arrays, not
      //applied on undo/redo), which gives the big RAM saving for huge runs
      if bFirstMirror then
      begin
        bFirstMirror:= false;
        AddUndoItemEx(TATEditAction.Insert, NItemIndex, '',
          TATLineEnds.None, TATLineState.None, FCommandCode,
          RunCarets, RunCarets2, RunMarkers, RunMarkers2, RunAttribs);
      end
      else
        AddUndoItemEx(TATEditAction.Insert, NItemIndex, '',
          TATLineEnds.None, TATLineState.None, FCommandCode,
          nil, nil, nil, nil, nil,
          true{AArraysDisabled, issue #385});

      //physical line write: same-index runs write the line here, walking
      //PItem down from the end of block; consecutive runs got all lines
      //written above (fill forward), before this per-item loop
      if bForwardFill then
        NLineSlot:= ALineIndex+j
      else
      begin
        //raw copy of record, like FList.Insert() does with CopyItem();
        //ownership of Item.Buf is transferred to list item, zero local record
        Item.Init(CurItem.ItemText, CurItem.ItemEnd);
        System.Move(Item, PItem^, SizeOf(Item));
        FillChar(Item, SizeOf(Item), 0);
        Dec(PItem);
        NLineSlot:= ALineIndex+ACount-1-j;
      end;

      //same as UndoSingle(): if IsIndexValid(NItemIndex) then
      //  LinesState[NItemIndex]:= CurItem.ItemLineState
      //line, just inserted by item j, is at slot NLineSlot
      LinesState[NLineSlot]:= CurItem.ItemLineState;

      //remember the last values of carets/markers/attribs: they are applied
      //once after the loop (coalesced events), see comment below the loop.
      //2026.09 (issue #385): items with disabled arrays don't contribute here:
      //their empty arrays must not clear the collected values. The run is
      //processed from the last-created item down to the 1st-created one, which
      //is the only item with real arrays, so it gives the final values
      if not bArraysDisabled then
      begin
        bRunArrays:= true;
        if Length(CurCaretsArray)>0 then
        begin
          LastCaretsArray:= CurCaretsArray;
          bLastCarets:= true;
        end;
        if Length(CurCaretsArray2)>0 then
        begin
          LastCaretsArray2:= CurCaretsArray2;
          bLastCarets2:= true;
        end;
        LastMarkersArray:= CurMarkersArray;
        LastMarkersArray2:= CurMarkersArray2;
        LastAttribsArray:= CurAttribsArray;
      end;
    finally
      UndoSingle_End(ACurList, true, bEnableEventAfter, NEventX, NEventY);
    end;

    //same as UndoOrRedo() loop does after each UndoSingle() call
    if not OtherList.IsEmpty then //for CudaText #6097 part-3
      FEnabledCaretsInUndo:= false;

    //handle unmodified
    if bCurUnmodifiedNext then
      FModified:= false;

    //apply Hardmark to ListOther
    if bCurHardMarked then
      if OtherList.Count>0 then
        OtherList.Last.ItemHardMark:= true;
  end;

  //2026.10 (CudaText #6249, VS Code-like redo): store the before-state carets
  //in the 1st created mirror-item (the only one with real arrays), so the next
  //Redo of this mirror-run transfers them to its mirror-back items, and Undo
  //of that run restores the pre-edit carets deterministically
  if (NOtherCountBefore<OtherList.Count) and
     ((Length(RunPostCarets)>0) or (Length(RunPostCarets2)>0)) then
  begin
    CurItem:= OtherList.Items[NOtherCountBefore];
    if (CurItem<>nil) and (not CurItem.ItemArraysDisabled) then
    begin
      if Length(RunPostCarets)>0 then
        CurItem.ItemCaretsPost:= RunPostCarets;
      if Length(RunPostCarets2)>0 then
        CurItem.ItemCaretsPost2:= RunPostCarets2;
    end;
  end;

  {
  2026.09: coalesced events (2nd performance fix of issue #368).
  Old code (UndoSingle per item) fired DoEventLog/DoEventChange/SetCaretsArray/
  SetMarkersArray/SetAttribsArray once PER LINE of the run: for a run of N=100K
  lines, the editor received N event-roundtrips (each one runs TATSynEdit
  handlers: Carets.AsArray + DoCaretsFixIncorrectPos for SetCaretsArray, then
  CudaText-level handlers of OnChangeEx/OnChangeLog), which made undo of big
  blocks 10+ seconds slow even with the O(N) list work, e.g. CudaText test
  (300K lines file, DEL first 200K lines, then Undo): 19-59 seconds spent in
  per-item event handlers.
  Bulk operations of the editor already use coalesced events with AItemCount>1:
  TextInsert() ends with single DoEventLog(AY) + DoEventChange(Added, AY, Count)
  for the whole inserted block; TATGaps/TATBookmarks/TATSynEdit.Fold handle
  AItemCount>1 natively. Same is done here: one event for the whole run
  (DoEventLog/DoEventChange are fired at the beginning of the function, before
  the physical insertion - like LineInsert() does).
  Carets/markers/attribs: only the values of the LAST processed item are applied
  (for all-same-values runs and for mirror-runs, this gives the same final
  editor state as N per-item applications: the last application wins).
  2026.09 (issue #385): items with disabled arrays don't contribute their
  (empty) values; if ALL processed items had them disabled, Set*Array() calls
  are skipped, to not touch the current carets/markers/attribs.
  }

  if bRunArrays then
  begin
    if bLastCarets then
      SetCaretsArray(LastCaretsArray);
    if bLastCarets2 then
      SetCaretsArray2(LastCaretsArray2);
    SetMarkersArray(LastMarkersArray);
    SetMarkersArray2(LastMarkersArray2);
    SetAttribsArray(LastAttribsArray);
  end;
end;


function TATStrings.DebugText: string;
const
  cLineEndNiceNames: array[TATLineEnds] of string = ('', 'CRLF', 'LF', 'CR');
var
  Item: PATStringItem;
  i: SizeInt;
begin
  Result:= '';
  for i:= 0 to Min(20, Count-1) do
  begin
    Item:= FList.GetItem(i);
    Result:= Result+Format('[%d] "%s" <%s>', [
      i,
      Item^.Line,
      cLineEndNiceNames[Item^.LineEnds]
      ])+#10;
  end;
end;

function TATStrings.GetCaretsArray: TATPointPairArray;
begin
  if Assigned(FOnGetCaretsArray) then
    Result:= FOnGetCaretsArray()
  else
    Result:= nil;
end;

function TATStrings.GetCaretsArray2: TATPointPairArray;
begin
  if Assigned(FOnGetCaretsArray2) then
    Result:= FOnGetCaretsArray2()
  else
    Result:= nil;
end;

function TATStrings.GetMarkersArray: TATMarkerMarkerArray;
begin
  if Assigned(FOnGetMarkersArray) then
    Result:= FOnGetMarkersArray()
  else
    Result:= nil;
end;

function TATStrings.GetMarkersArray2: TATMarkerMarkerArray;
begin
  if Assigned(FOnGetMarkersArray2) then
    Result:= FOnGetMarkersArray2()
  else
    Result:= nil;
end;

function TATStrings.GetAttribsArray: TATMarkerAttribArray;
begin
  if Assigned(FOnGetAttribsArray) then
    Result:= FOnGetAttribsArray()
  else
    Result:= nil;
end;

procedure TATStrings.SetCaretsArray(const L: TATPointPairArray);
begin
  if Assigned(FOnSetCaretsArray) then
    FOnSetCaretsArray(L);
end;

procedure TATStrings.SetCaretsArray2(const L: TATPointPairArray);
begin
  if Assigned(FOnSetCaretsArray2) then
    FOnSetCaretsArray2(L);
end;

procedure TATStrings.SetMarkersArray(const L: TATMarkerMarkerArray);
begin
  if Assigned(FOnSetMarkersArray) then
    FOnSetMarkersArray(L);
end;

procedure TATStrings.SetMarkersArray2(const L: TATMarkerMarkerArray);
begin
  if Assigned(FOnSetMarkersArray2) then
    FOnSetMarkersArray2(L);
end;

procedure TATStrings.SetAttribsArray(const L: TATMarkerAttribArray);
begin
  if Assigned(FOnSetAttribsArray) then
    FOnSetAttribsArray(L);
end;

procedure TATStrings.UpdateModified;
begin
  FModified:= true;
  FModifiedRecent:= true;
  Inc(FModifiedVersion);
end;

procedure TATStrings.AddUndoItem(AAction: TATEditAction; AIndex: SizeInt;
  const AText: atString; AEnd: TATLineEnds; ALineState: TATLineState;
  ACommandCode: integer);
var
  CurList: TATUndoList;
  CurCarets, CurCarets2: TATPointPairArray;
begin
  if FUndoList=nil then exit;
  if FRedoList=nil then exit;
  if FUndoLimit=0 then exit;

  if not FUndoList.Locked then
    CurList:= FUndoList
  else
  if not FRedoList.Locked then
    CurList:= FRedoList
  else
    exit;

  if Length(AText)>ATEditorOptions.MaxLineLenForUndo then
  begin
    if Assigned(FOnUndoTooLongLine) then
      FOnUndoTooLongLine(Self, -1, -1);
    CurList.Clear;
    exit
  end;

  //handle CaretJump:
  //if last item was also CaretJump, delete the last item  (don't make huge list on many clicks)
  if AAction=TATEditAction.CaretJump then
  begin
    if (CurList.Count>0) and (CurList.Last.ItemAction=AAction) then
      CurList.DeleteLast;
  end
  else
  begin
    if not FUndoList.Locked and not FRedoList.Locked then
      FRedoList.Clear;
    AddUpdatesAction(AIndex, AAction);
  end;

  {
  EnabledCaretsInUndo is important for multi-carets, with lot of carets, e.g. 10K carets.
  it must be True for first _handled_ caret (first handled caret can be last caret),
  and False when adding UndoItems for other carets.
  without EnabledCaretsInUndo, mem usage for UndoItems is O(caret_count**2) - for 18K carets
  it is fatal, 'out of memory' error, after typing several chars.
  and now mem usage is O(caret_count).
  }
  if FEnabledCaretsInUndo then
  begin
    CurCarets:= GetCaretsArray;
    CurCarets2:= GetCaretsArray2;
  end
  else
  begin
    CurCarets:= nil;
    CurCarets2:= nil;
  end;

  CurList.Add(
    AAction,
    AIndex,
    AText,
    AEnd,
    ALineState,
    CurCarets,
    CurCarets2,
    GetMarkersArray,
    GetMarkersArray2,
    GetAttribsArray,
    ACommandCode,
    FRunningUndoOrRedo
    );
end;

procedure TATStrings.AddUndoItemEx(AAction: TATEditAction; AIndex: SizeInt;
  const AText: atString; AEnd: TATLineEnds; ALineState: TATLineState;
  ACommandCode: integer;
  const ACarets, ACarets2: TATPointPairArray;
  const AMarkers, AMarkers2: TATMarkerMarkerArray;
  const AAttribs: TATMarkerAttribArray;
  AArraysDisabled: boolean);
{
2026.09: performance fix, for LineBlockDelete(): same as AddUndoItem(), but carets/
markers/attribs are passed by caller (they are captured once for the whole deleted
block, not per line). It makes the same undo-items: AddUndoItem() captured the
SAME arrays for every line of one block-delete (nothing changes during its loop:
it doesn't fire per-line events, carets/markers don't move).
2026.09 (CudaText issue #6480): created items SHARE the passed arrays
(AShareArrays=true of TATUndoList.Add), instead of copying them per item.
For a block of N lines with M markers/attribs, per-item copies made it O(N*M)
time and RAM. Sharing is safe: all callers pass arrays which are constant for
the whole call-run, and undo-items never mutate their arrays after creation
(see comment at TATUndoItem.Create).
2026.09 (issue #385): AArraysDisabled=True creates the item with empty (nil)
arrays and ItemArraysDisabled=True: undo/redo of such item must not touch the
current carets/markers/attribs. Bulk callers (LineBlockDelete, mirror-items of
UndoRunInserts/UndoRunDeletes) store real arrays only in the 1st saved item of
the bulk run, all other items are created with AArraysDisabled=True.
}
var
  CurList: TATUndoList;
begin
  if FUndoList=nil then exit;
  if FRedoList=nil then exit;
  if FUndoLimit=0 then exit;

  if not FUndoList.Locked then
    CurList:= FUndoList
  else
  if not FRedoList.Locked then
    CurList:= FRedoList
  else
    exit;

  if Length(AText)>ATEditorOptions.MaxLineLenForUndo then
  begin
    if Assigned(FOnUndoTooLongLine) then
      FOnUndoTooLongLine(Self, -1, -1);
    CurList.Clear;
    exit
  end;

  //handle CaretJump: (not used by LineBlockDelete, kept for symmetry)
  if AAction=TATEditAction.CaretJump then
  begin
    if (CurList.Count>0) and (CurList.Last.ItemAction=AAction) then
      CurList.DeleteLast;
  end
  else
  begin
    if not FUndoList.Locked and not FRedoList.Locked then
      FRedoList.Clear;
    AddUpdatesAction(AIndex, AAction);
  end;

  CurList.Add(
    AAction,
    AIndex,
    AText,
    AEnd,
    ALineState,
    ACarets,
    ACarets2,
    AMarkers,
    AMarkers2,
    AAttribs,
    ACommandCode,
    FRunningUndoOrRedo,
    AArraysDisabled
    );
end;

procedure TATStrings.UndoOrRedo(AUndo: boolean; AGrouped: boolean);
var
  List, ListOther: TATUndoList;
  LastItem: TATUndoItem;
  bSoftMarked,
  bHardMarked,
  bHardMarkedNext,
  bMarkedUnmodified: boolean;
  NCommandCode, NLineIndexFailed: integer;
  NTickCount: QWord;
  PrevUndoOrRedo: TATEditorRunningUndoOrRedo;
  i, NCountOther: integer;
begin
  if not Assigned(FUndoList) then Exit;
  if not Assigned(FRedoList) then Exit;

  PrevUndoOrRedo:= FRunningUndoOrRedo;
  if AUndo then
    FRunningUndoOrRedo:= TATEditorRunningUndoOrRedo.Undo
  else
    FRunningUndoOrRedo:= TATEditorRunningUndoOrRedo.Redo;

  if AUndo then
  begin
    List:= FUndoList;
    ListOther:= FRedoList;
  end
  else
  begin
    List:= FRedoList;
    ListOther:= FUndoList;
  end;

  //ShowMessage('Undo list:'#10+FUndolist.DebugText);

  {
  solve CudaText #3261:
   - Type something on line e.g. 100
   - Press Ctrl+F and find any text on line e.g. 25
   - Go to main window and try Undo/Redo
  it undoes/redoes editing on the line 100, but moves the caret to line 25.
  Usually first time it doesn't jump (as expected) but after repeating steps 2 and 3 it's starting to jump again.
  }
  if Length(CaretsAfterLastEdition)>0 then
    SetCaretsArray(CaretsAfterLastEdition);

  {
  solve CudaText #3268
  - Type something in line 100
  - Scroll screen to line 1 (to hide line 100 from the screen)
  - Perform undo
  In my case I see blink but don't see the change itself on the line 100.
  }
  FLastUndoY:= -1;

  //init values, which are filled by UndoSingle() below;
  //needed if repeat-loop exits before any UndoSingle() call,
  //because code in 'finally' section reads them
  bSoftMarked:= false;
  bHardMarked:= false;
  bHardMarkedNext:= false;
  bMarkedUnmodified:= false;

 try
  repeat
    //better to have this, e.g. for Undo after Ctrl+A, Del
    //we can have not fixed 'chain reaction of pauses'
    if Application.Terminated then Break;

    if List.Count=0 then Break;
    if List.IsEmpty then Break;

    //count of items in ListOther, before this undo/redo step;
    //new mirror-items (added to ListOther by UndoSingle) occupy indexes
    //NCountOther..ListOther.Count-1
    NCountOther:= ListOther.Count;

    if not UndoSingle(
             List,
             AGrouped,
             bSoftMarked,
             bHardMarked,
             bHardMarkedNext,
             bMarkedUnmodified,
             NCommandCode,
             NTickCount,
             NLineIndexFailed) then
             begin
               if Assigned(FOnUndoTooLongLine) then
                 FOnUndoTooLongLine(Self, -1, NLineIndexFailed);
               Break;
             end;

    if not ListOther.IsEmpty then //for CudaText #6097 part-3
      FEnabledCaretsInUndo:= false;

    //handle unmodified
    //don't clear FModified if List.IsEmpty! http://synwrite.sourceforge.net/forums/viewtopic.php?f=5&t=2504
    if bMarkedUnmodified then
      FModified:= false;

    //apply Hardmark to ListOther
    //CudaText issue #6446: one UndoSingle() call can add to ListOther not one
    //item, but several items, e.g. undoing of Delete-item with CurIndex>=Count
    //calls LineAddRaw() + ActionFixEolBeforeLast(), which add 'Add'-item and
    //'ChangeEol'-item. Old code (marked only ListOther.Last) leaved first such
    //items without hardmark, so next Redo (with AGrouped=false) breaked the
    //chain of hardmarks and stopped in the middle of the undo-group, giving
    //wrong text. So we mark here ALL items added by this undo/redo step.
    if bHardMarked then
      for i:= NCountOther to ListOther.Count-1 do
        ListOther.Items[i].ItemHardMark:= bHardMarked;

    if bHardMarked and bHardMarkedNext and not bSoftMarked then
      Continue;
    if not AGrouped then
      Break;

    //make commands with non-zero ItemCommandCode grouped (ie 'move lines up/down')
    if (NCommandCode<>0) and
      (NTickCount>0) and (List.Count>0) then
      begin
        LastItem:= List.Last;
        if LastItem.ItemCommandCode=NCommandCode then
          if Abs(Int64(LastItem.ItemTickCount)-Int64(NTickCount))<ATStrings_PauseForUndoGroup then
            Continue;
      end;

    if bSoftMarked then
      Break;
  until false;
 finally
  FEnabledCaretsInUndo:= true;

  //apply SoftMark to ListOther
  //CudaText issue #6446: condition 'and AGrouped' was wrong here, it leaved
  //mirror-groups without softmark terminators when option undo_grouped=false,
  //so Redo worked wrong (stopped inside a group / over-consumed groups).
  //ListOther.SoftMark affects only the NEXT item, added to ListOther, i.e.
  //the first mirror-item of the next undone/redone group; that item is
  //processed last, and it terminates the group - in both grouped/ungrouped modes.
  if bSoftMarked then
    ListOther.SoftMark:= true;

  //to fix this:
  // - new tab, make 5 lines "dd'
  // - caret at end of 1st line
  // - Shift+Alt+Down to make 5 carets column
  // - do fast: 'd', Undo, 'dd', Undo, 'd', Undo...
  // -> it gave return to single caret, but must return to multi-carets
  // https://github.com/Alexey-T/CudaText/issues/3274#issuecomment-810522418
  if bSoftMarked then
    List.SoftMark:= true;

  FRunningUndoOrRedo:= PrevUndoOrRedo;
 end; //of try/finally
end;

procedure TATStrings.ClearUndo(ALocked: boolean = false);
begin
  if Assigned(FUndoList) then
  begin
    FUndoList.Clear;
    FUndoList.Locked:= ALocked;
  end;

  if Assigned(FRedoList) then
  begin
    FRedoList.Clear;
    FRedoList.Locked:= ALocked;
  end;

  FCountAtPostCaretsUpdate:= 0;

  if Assigned(IndexesOfEditedLines) then
  begin
    IndexesOfEditedLines.Clear;
    EnableCachedWrapinfoUpdate:= true;
  end;
end;

procedure TATStrings.ClearLineStatesUpdated;
var
  i: SizeInt;
begin
  for i:= 0 to FList.Count-1 do
    FList.GetItem(i)^.Ex.Updated:= false;
end;

procedure TATStrings.ActionSaveLastEditionPos(AX: SizeInt; AY: SizeInt);
var
  Ar: TATPointPairArray;
begin
  ModifiedRecent:= false;

  if (AX>=0) and (AY>=0) then
  begin
    SetLength(Ar{%H-}, 1);
    Ar[0].X:= AX;
    Ar[0].Y:= AY;
    Ar[0].X2:= -1;
    Ar[0].Y2:= -1;
  end
  else
    Ar:= GetCaretsArray;

  if Length(Ar)>0 then
    CaretsAfterLastEdition:= Ar;

  //2026.10 (CudaText #6249): store post-edit carets (VS Code 'afterCursorState')
  //into undo-items, which the just-finished command added to FUndoList
  StorePostCaretsInUndoItems(Ar);
end;

procedure TATStrings.StorePostCaretsInUndoItems(const ACarets: TATPointPairArray);
{
2026.10 (CudaText #6249): VS Code-like undo/redo of carets.
VS Code editStack keeps 2 cursor states per undo element: beforeCursorState
(restored on Undo) and afterCursorState (restored on Redo). ATSynEdit had only
the first one (ItemCarets, captured when the edit starts). This method stores
the second one: carets AFTER the edit-command finished, captured in
ActionSaveLastEditionPos, i.e. exactly after TATSynEdit.DoCommandResults
saved CaretsAfterLastEdition. Stored into all undo-items, which were added to
FUndoList since the previous call (FCountAtPostCaretsUpdate), i.e. items of the
just-finished command. All items share ONE copy of the array (refcounted), RAM
overhead is one array per command.
Skipping after an Undo-command happens automatically: undo consumes FUndoList
items and adds none, so the update-range below is empty; after a Redo-command
the range covers the newly created mirror-items, which get the correct
post-state (carets after the redone change).
}
var
  Ar2: TATPointPairArray;
  ArPost: TATPointPairArray;
  ArPost2: TATPointPairArray;
  Item: TATUndoItem;
  i: integer;
begin
  if not Assigned(FUndoList) then Exit;

  if Length(ACarets)=0 then
  begin
    FCountAtPostCaretsUpdate:= FUndoList.Count;
    Exit;
  end;

  if FCountAtPostCaretsUpdate > FUndoList.Count then
    FCountAtPostCaretsUpdate:= FUndoList.Count;

  //private copies: CaretsAfterLastEdition keeps its own array, which must not
  //be shared with undo-items (undo code adjusts CurCaretsArray[0].Y in place,
  //see the #6027/#6249 fix in UndoSingle)
  ArPost:= Copy(ACarets);
  Ar2:= GetCaretsArray2;
  if Length(Ar2)>0 then
    ArPost2:= Copy(Ar2)
  else
    ArPost2:= nil;

  for i:= FCountAtPostCaretsUpdate to FUndoList.Count-1 do
  begin
    Item:= FUndoList.Items[i];
    if Item=nil then Continue;
    //issue #385: items with disabled arrays must keep all arrays empty
    if Item.ItemArraysDisabled then Continue;
    Item.ItemCaretsPost:= ArPost;
    Item.ItemCaretsPost2:= ArPost2;
  end;

  FCountAtPostCaretsUpdate:= FUndoList.Count;
end;

procedure TATStrings.ActionGotoLastEditionPos;
begin
  if Length(CaretsAfterLastEdition)>0 then
    SetCaretsArray(CaretsAfterLastEdition);
end;

procedure TATStrings.ActionDeleteDupFakeLines;
var
  NDeleted: SizeInt;
begin
  NDeleted:= 0;
  while IsLastFakeLineUnneeded do
  begin
    LineDelete(Count-1, false, false, false);
    Inc(NDeleted);
  end;
  //2026.09: LineDelete is silent here (AWithEvent=false), record ops directly:
  //deleted lines had indexes [Count .. Count+NDeleted-1] in before-op coordinates
  if NDeleted>0 then
    WrapStructRecord(TATWrapStructOpKind.Deleted, Count, NDeleted);
end;

function TATStrings.ActionDeleteAllBlanks: boolean;
var
  i: SizeInt;
begin
  Result:= false;
  ClearUndo;
  ClearLineStates(false);

  for i:= Count-1 downto 0 do
    if LinesBlank[i] then
    begin
      FList.Delete(i);
      Result:= true;
    end;

  if Result then
  begin
    ActionAddFakeLineIfNeeded;
    ClearUndo;
    ClearLineStates(false);
    UpdateModified;

    DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
    DoEventLog(0);
  end;
end;

function TATStrings.ActionDeleteAdjacentBlanks: boolean;
var
  i: SizeInt;
begin
  Result:= false;
  ClearUndo;
  ClearLineStates(false);

  for i:= Count-1 downto 1{!} do
    if LinesBlank[i] and LinesBlank[i-1] then
    begin
      FList.Delete(i);
      Result:= true;
    end;

  if Result then
  begin
    ActionAddFakeLineIfNeeded;
    ClearLineStates(false);
    UpdateModified;

    DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
    DoEventLog(0);
  end;
end;

function TATStrings.ActionDeleteAdjacentDups: boolean;
var
  i: SizeInt;
begin
  Result:= false;
  ClearUndo;
  ClearLineStates(false);

  for i:= Count-1 downto 1{!} do
    if (LinesLen[i]=LinesLen[i-1]) and (Lines[i]=Lines[i-1]) then
    begin
      FList.Delete(i);
      Result:= true;
    end;

  if Result then
  begin
    ActionAddFakeLineIfNeeded;
    ClearLineStates(false);
    UpdateModified;

    DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
    DoEventLog(0);
  end;
end;

function TATStrings.ActionDeleteAllDups(AKeepBlanks: boolean): boolean;
var
  i, j, NLen: SizeInt;
  S: UnicodeString;
begin
  Result:= false;
  ClearUndo;
  ClearLineStates(false);

  for i:= Count-1 downto 1{!} do
  begin
    if AKeepBlanks then
      if LinesBlank[i] then Continue;
    S:= Lines[i];
    NLen:= Length(S);
    for j:= 0 to i-1 do
      if (NLen=LinesLen[j]) and (S=Lines[j]) then
      begin
        FList.Delete(i);
        Result:= true;
        Break
      end;
  end;

  if Result then
  begin
    ActionAddFakeLineIfNeeded;
    ClearLineStates(false);
    UpdateModified;

    DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
    DoEventLog(0);
  end;
end;


procedure TATStrings.ActionReverseLines;
var
  NCount, NMiddle, i: SizeInt;
begin
  ActionEnsureFinalEol;
  ActionDeleteFakeLine;

  NCount:= Count;
  if NCount<2 then
  begin
    ActionAddFakeLineIfNeeded;
    exit;
  end;

  ClearUndo;
  ClearLineStates(false);

  NMiddle:= NCount div 2;
  if Odd(NCount) then
    Inc(NMiddle);

  for i:= NCount-1 downto NMiddle do
    FList.Exchange(i, NCount-1-i);

  ActionAddFakeLineIfNeeded;
  ClearLineStates(false);
  UpdateModified;

  DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
  DoEventLog(0);
end;

procedure TATStrings.ActionShuffleLines;
var
  Cnt, i: SizeInt;
begin
  UpdateModified;
  ActionEnsureFinalEol;
  ActionDeleteFakeLine;

  Cnt:= Count;
  if Cnt<2 then
  begin
    ActionAddFakeLineIfNeeded;
    exit;
  end;

  ClearUndo;
  ClearLineStates(false);

  // https://stackoverflow.com/a/14006825/6792690
  for i:= Cnt-1 downto 1 do
    FList.Exchange(i, Random(i+1));

  ActionAddFakeLineIfNeeded;
  ClearLineStates(false);
  UpdateModified;

  DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
  DoEventLog(0);
end;

procedure TATStrings.ActionAddJumpToUndo(constref ACaretsArray: TATPointPairArray; ANewCaretPos: TPoint);
var
  Item: TATUndoItem;
begin
  if FUndoList.Locked then exit;
  AddUndoItem(
    TATEditAction.CaretJump,
    0,
    '',
    TATLineEnds.None,
    TATLineState.None,
    0
    );

  Item:= FUndoList.Last;
  if Assigned(Item) then
  begin
    if Length(ACaretsArray)>0 then
      Item.ItemCarets:= ACaretsArray;
    if ANewCaretPos.Y>=0 then
    begin
      SetLength(Item.ItemMarkers, 1);
      Item.ItemMarkers[0].PosX:= ANewCaretPos.X;
      Item.ItemMarkers[0].PosY:= ANewCaretPos.Y;
    end;
  end;
end;


procedure TATStrings.AddUpdatesAction(ALineIndex: integer; AAction: TATEditAction);
begin
  if not Assigned(IndexesOfEditedLines) then Exit;

  if not cEditAction_CachedWrapinfoUpdate[AAction] then
  begin
    EnableCachedWrapinfoUpdate:= false;
    Exit
  end;

  if IndexesOfEditedLines.Count>ATEditorOptions.MaxUpdatesCountEasy then
  begin
    EnableCachedWrapinfoUpdate:= false;
    Exit
  end;

  if IndexesOfEditedLines.IndexOf(ALineIndex)<0 then
    IndexesOfEditedLines.Add(ALineIndex);
end;


procedure TATStrings.WrapStructRecord(AKind: TATWrapStructOpKind; ALine, ACount: SizeInt);
{
Records one structural line op (made by this event) in the ops list, merging it
with the last op when possible. Each op has line indexes of the document state
BEFORE that op, so editor applies ops to WrapInfo in the same order.
Merge rules (conservative; anything not mergeable marks the tracking complex,
which makes the next UpdateWrapInfo() use full recalculation - like it always
worked before 2026.09):
- "Inserted at Q, M" merges with pending "Inserted at P, K" when new lines
  continue the same block: Q in [P-1 .. P+K].
- "Deleted at Q, M" merges with pending "Deleted at P, K" when removed ranges
  are adjacent in the pending op's "before" coordinates:
  * Q+M-1 = P-1: adjacent above (e.g. LineBlockDelete's loop from ALine2
    downto ALine1, or undo of a block-insert run, pops items with
    decreasing indexes);
  * Q = P: adjacent below, in current coordinates (e.g. per-item undo of a
    same-index Insert run, LineDelete at same index);
  * Q+M-1 < P-1 or Q > P: not adjacent, full recalculation.
- "Deleted" followed by "Inserted" (e.g. TextReplaceLines) is not merged:
  full recalculation is used.
IndexesOfEditedLines entries are shifted here, to keep them valid in the
coordinates after all ops (entries can be recorded before a structural op).
Hashes of deleted lines are merged in line order, so undo of the whole block
can reuse the wrap-items cache.
}
var
  Last: ^TATWrapStructOp;
  CurHashes: array of QWord;
  bCurHashesAll: boolean;
  i: SizeInt;
  bMerged, bMergeAbove: boolean;
begin
  if FWrapStructComplex then Exit;

  //line indexes of edited lines (recorded earlier) must be shifted now
  WrapStructShiftEditedIndexes(AKind, ALine, ACount);

  if ACount<=0 then Exit;

  //hash texts of deleted lines, to let editor reuse their wrap-items on undo;
  //lines must be still present: all "Deleted" events are fired before
  //the physical deletion (LineDelete/LineBlockDelete/UndoRunInserts)
  CurHashes:= nil;
  bCurHashesAll:= false;
  if AKind=TATWrapStructOpKind.Deleted then
    if ACount<=ATStrings_MaxWrapStructHashes then
    begin
      SetLength(CurHashes, ACount);
      bCurHashesAll:= true;
      for i:= 0 to ACount-1 do
        if IsIndexValid(ALine+i) then
          CurHashes[i]:= GetLineHash(ALine+i)
        else
        begin
          SetLength(CurHashes, 0);
          bCurHashesAll:= false;
          Break
        end;
    end;

  if Length(FWrapStructOps)>0 then
  begin
    Last:= @FWrapStructOps[High(FWrapStructOps)];
    bMerged:= false;

    case AKind of
      TATWrapStructOpKind.Inserted:
        if Last^.Kind=TATWrapStructOpKind.Inserted then
          if (ALine>=Last^.Line-1) and (ALine<=Last^.Line+Last^.Count) then
          begin
            if ALine<Last^.Line then
              Dec(Last^.Line, ACount); //inserted block starts earlier
            Inc(Last^.Count, ACount);
            bMerged:= true;
          end;

      TATWrapStructOpKind.Deleted:
        if Last^.Kind=TATWrapStructOpKind.Deleted then
          if (ALine+ACount-1=Last^.Line-1) or (ALine=Last^.Line) then
          begin
            bMergeAbove:= ALine+ACount-1=Last^.Line-1;
            if bMergeAbove then
              Dec(Last^.Line, ACount); //removed block starts earlier
            Inc(Last^.Count, ACount);
            //merge hashes in line order
            if Last^.HashesAll and bCurHashesAll then
            begin
              if bMergeAbove then
              begin
                SetLength(Last^.Hashes, Length(Last^.Hashes)+ACount);
                for i:= High(Last^.Hashes) downto ACount do
                  Last^.Hashes[i]:= Last^.Hashes[i-ACount];
                for i:= 0 to ACount-1 do
                  Last^.Hashes[i]:= CurHashes[i];
              end
              else
              begin
                SetLength(Last^.Hashes, Length(Last^.Hashes)+ACount);
                for i:= 0 to ACount-1 do
                  Last^.Hashes[Length(Last^.Hashes)-ACount+i]:= CurHashes[i];
              end;
            end
            else
            begin
              SetLength(Last^.Hashes, 0);
              Last^.HashesAll:= false;
            end;
            bMerged:= true;
          end;
    end;

    if bMerged then
    begin
      if Length(Last^.Hashes)>ATStrings_MaxWrapStructHashes then
      begin
        SetLength(Last^.Hashes, 0);
        Last^.HashesAll:= false;
      end;
      Exit
    end;
  end;

  if Length(FWrapStructOps)>=ATStrings_MaxWrapStructOps then
  begin
    WrapStructInvalidate;
    Exit
  end;

  SetLength(FWrapStructOps, Length(FWrapStructOps)+1);
  Last:= @FWrapStructOps[High(FWrapStructOps)];
  FillChar(Last^, SizeOf(Last^), 0);
  Last^.Kind:= AKind;
  Last^.Line:= ALine;
  Last^.Count:= ACount;
  if bCurHashesAll then
  begin
    Last^.Hashes:= CurHashes;
    Last^.HashesAll:= true;
  end;
end;

procedure TATStrings.WrapStructShiftEditedIndexes(AKind: TATWrapStructOpKind; ALine, ACount: SizeInt);
var
  List: TATIntegerList;
  i, N, NWritten: integer;
begin
  List:= IndexesOfEditedLines;
  if not Assigned(List) then Exit;
  if List.Count=0 then Exit;

  NWritten:= 0;
  for i:= 0 to List.Count-1 do
  begin
    N:= List[i];
    case AKind of
      TATWrapStructOpKind.Inserted:
        if N>=ALine then
          Inc(N, ACount);
      TATWrapStructOpKind.Deleted:
        begin
          if (N>=ALine) and (N<ALine+ACount) then
            Continue; //line is deleted
          if N>=ALine+ACount then
            Dec(N, ACount);
        end;
    end;
    List[NWritten]:= N;
    Inc(NWritten);
  end;
  while List.Count>NWritten do
    List.Delete(List.Count-1);
end;

procedure TATStrings.WrapStructClear;
var
  i: integer;
begin
  for i:= 0 to High(FWrapStructOps) do
    SetLength(FWrapStructOps[i].Hashes, 0);
  FWrapStructOps:= nil;
  FWrapStructComplex:= false;
end;

procedure TATStrings.WrapStructInvalidate;
begin
  WrapStructClear;
  FWrapStructComplex:= true;
end;

function TATStrings.GetLineHash(AIndex: SizeInt): QWord;
var
  Item: PATStringItem;
begin
  Item:= FList.GetItem(AIndex);
  Result:= SCalcHashQword(Item^.Buf);
end;

procedure TATStrings.DoOnChangeBlock(AX1, AY1, AX2, AY2: SizeInt;
  AChange: TATBlockChangeKind; ABlock: TStringList);
begin
  if Assigned(FOnChangeBlock) then
    FOnChangeBlock(Self,
      Point(AX1, AY1),
      Point(AX2, AY2),
      AChange,
      ABlock);
end;

function TATStrings.ActionEnsureFinalEol: boolean;
var
  NCount: SizeInt;
begin
  Result:= false;
  if IsLastLineFake then Exit;
  NCount:= Count;
  if NCount>0 then
  begin
    if LinesEnds[NCount-1]=TATLineEnds.None then
    begin
      LinesEnds[NCount-1]:= Endings;
      ActionAddFakeLineIfNeeded;
      Result:= true;
    end;
  end;
end;

function TATStrings.ActionFixEolBeforeLast: boolean;
var
  NCount: SizeInt;
begin
  Result:= false;
  NCount:= Count;
  if (NCount>1) then
    if LinesEnds[NCount-2]=TATLineEnds.None then
    begin
      LinesEnds[NCount-2]:= Endings;
      Result:= true;
    end;
end;

function TATStrings.ActionTrimFinalEmptyLines: boolean;
begin
  Result:= false;
  while (Count>=2) and (LinesLen[Count-1]=0) and (LinesLen[Count-2]=0) do
  begin
    LineDelete(Count-2);
    Result:= true;
  end;
end;

function TATStrings.ActionTrimSpaces(AMode: TATTrimSpaces): boolean;
var
  NLen, iLine: SizeInt;
begin
  Result:= false;
  FLastCommandChangedLines:= 0;
  EnabledCaretsInUndo:= true;

  for iLine:= 0 to Count-1 do
  begin
    NLen:= LinesLen[iLine];
    if NLen=0 then Continue;

    case AMode of
      TATTrimSpaces.Right:
        begin
          if not IsCharSpace(LineCharAt(iLine, NLen)) then
            Continue;
          Lines[iLine]:= STrimRight(Lines[iLine]);
          Inc(FLastCommandChangedLines);
          EnabledCaretsInUndo:= false;
          Result:= true;
        end;

      TATTrimSpaces.Left:
        begin
          if not IsCharSpace(LineCharAt(iLine, 1)) then
            Continue;
          Lines[iLine]:= STrimLeft(Lines[iLine]);
          Inc(FLastCommandChangedLines);
          EnabledCaretsInUndo:= false;
          Result:= true;
        end;

      TATTrimSpaces.All:
        begin
          if not IsCharSpace(LineCharAt(iLine, 1)) and
             not IsCharSpace(LineCharAt(iLine, NLen)) then
            Continue;
          Lines[iLine]:= STrimAll(Lines[iLine]);
          Inc(FLastCommandChangedLines);
          EnabledCaretsInUndo:= false;
          Result:= true;
        end;
    end;
  end;

  if Result then
    UpdateModified;
  EnabledCaretsInUndo:= true;
end;

function TATStrings.IsPosFolded(AX, AY, AIndexClient: SizeInt): boolean;
var
  ValueFoldFrom: SizeInt;
begin
  Result:= false;
  if not IsIndexValid(AY) then Exit;

  if LinesHidden[AY, AIndexClient] then
    Exit(true);

  ValueFoldFrom:= LinesFoldFrom[AY, AIndexClient];
  if (ValueFoldFrom>0) and (AX>=ValueFoldFrom) then
    Exit(true);
end;

procedure TATStrings.LineAddRaw_NoUndo(const S: string; AEnd: TATLineEnds; AllowBadCharsOfLen1: boolean);
var
  Item: TATStringItem;
begin
  Item.Init(S, AEnd, AllowBadCharsOfLen1);
  Item.Ex.State:= TATBits2(TATLineState.Added);
  FList.Add(@Item);
  FillChar(Item, SizeOf(Item), 0);
end;

procedure TATStrings.LineAddRaw_NoUndo(const S: UnicodeString; AEnd: TATLineEnds);
var
  Item: TATStringItem;
begin
  Item.Init(S, AEnd);
  Item.Ex.State:= TATBits2(TATLineState.Added);
  FList.Add(@Item);
  FillChar(Item, SizeOf(Item), 0);
end;

procedure TATStrings.LineAddRaw_NoUndoAscii(const S: string; AEnd: TATLineEnds);
//2026.09.11 (CudaText perf): LineAddRaw_NoUndo() for a caller-checked
//pure-ASCII line, see TATStringItem.InitAscii
var
  Item: TATStringItem;
begin
  Item.InitAscii(S, AEnd);
  Item.Ex.State:= TATBits2(TATLineState.Added);
  FList.Add(@Item);
  FillChar(Item, SizeOf(Item), 0);
end;

procedure TATStrings.DoEventLog(ALine: SizeInt);
begin
  if not FEnabledChangeEvents then exit;

  if (EditingTopLine<0) or (ALine<EditingTopLine) then
    EditingTopLine:= ALine;

  if Assigned(FOnChangeLog) then
    FOnChangeLog(Self, ALine);
end;

procedure TATStrings.DoEventChange(AChange: TATLineChangeKind; ALineIndex, AItemCount: SizeInt);
var
  NNewLineCount: SizeInt;
begin
  if not FEnabledChangeEvents then exit;

  //2026.09: record structural line changes for the incremental WrapInfo update.
  //Must be done while affected lines are still present for Kind=Deleted
  //(all "Deleted" events are fired before the physical deletion).
  //Edited lines are also indexed here: AddUpdatesAction() indexes them only
  //when undo items are made (AddUndoItem exits when UndoLimit=0), while the
  //incremental WrapInfo update needs edited-line indexes in any case.
  case AChange of
    TATLineChangeKind.Added:
      WrapStructRecord(TATWrapStructOpKind.Inserted, ALineIndex, AItemCount);
    TATLineChangeKind.Deleted:
      WrapStructRecord(TATWrapStructOpKind.Deleted, ALineIndex, AItemCount);
    TATLineChangeKind.Edited:
      if not FWrapStructComplex then
        if IsIndexValid(ALineIndex) then
        begin
          if IndexesOfEditedLines.IndexOf(ALineIndex)<0 then
            IndexesOfEditedLines.Add(ALineIndex);
          if IndexesOfEditedLines.Count>ATEditorOptions.MaxUpdatesCountEasy then
            WrapStructInvalidate;
        end;
  end;

  if AChange=TATLineChangeKind.Deleted then
    NNewLineCount:= Max(0, Count-AItemCount)
  else
    NNewLineCount:= -1;

  FGaps.Update(AChange, ALineIndex, AItemCount, NNewLineCount);

  if FEnabledBookmarksUpdate then
  begin
    FBookmarks.Update(AChange, ALineIndex, AItemCount, NNewLineCount);
    FBookmarks2.Update(AChange, ALineIndex, AItemCount, NNewLineCount);
  end;

  if Assigned(FGutterDecor1) then
    FGutterDecor1.Update(AChange, ALineIndex, AItemCount, NNewLineCount);
  if Assigned(FGutterDecor2) then
    FGutterDecor2.Update(AChange, ALineIndex, AItemCount, NNewLineCount);

  if Assigned(FOnChangeEx) then
    FOnChangeEx(Self, AChange, ALineIndex, AItemCount, NNewLineCount);
  if Assigned(FOnChangeEx2) then
    FOnChangeEx2(Self, AChange, ALineIndex, AItemCount, NNewLineCount);
end;

procedure TATStrings.ClearSeparators;
var
  Item: PATStringItem;
  i: SizeInt;
begin
  for i:= 0 to Count-1 do
  begin
    Item:= FList.GetItem(i);
    Item^.Ex.Sep:= TATBits2(TATLineSeparator.None);
  end;
end;

{
_MyUnicode* funcs are to be consistent on all platforms.
FPC's UnicodeCompareStr() is not consistent on Win/Linux.
}
function _MyUnicodeCompareStr(const S1, S2: UnicodeString): Integer;
var
  C1, C2: UnicodeChar;
  I, Len: SizeInt;
begin
  Len := Min(Length(S1), Length(S2));
  for I := 1 to Len do
  begin
    C1 := S1[I];
    C2 := S2[I];
    if C1 <> C2 then
    begin
      Result := Ord(C1) - Ord(C2);
      Exit;
    end;
  end;
  Result := Length(S1) - Length(S2);
end;

function _MyUnicodeCompareText(const S1, S2: UnicodeString): Integer;
var
  C1, C2: UnicodeChar;
  I, Len: SizeInt;
begin
  Len := Min(Length(S1), Length(S2));
  for I := 1 to Len do
  begin
    C1 := UpCase(S1[I]);
    C2 := UpCase(S2[I]);
    if C1 <> C2 then
    begin
      Result := Ord(C1) - Ord(C2);
      Exit;
    end;
  end;
  Result := Length(S1) - Length(S2);
end;


function TATStrings.Compare_Asc(Key1, Key2: Pointer): Integer;
var
  P1, P2: PATStringItem;
begin
  P1:= PATStringItem(Key1);
  P2:= PATStringItem(Key2);

  Result:= _MyUnicodeCompareStr(P1^.Line, P2^.Line);

  {
  //this code is bad: if some lines have unicode, and some not -->
  //resulting order changes on every sort! CudaText issue #6094
  if P1^.Ex.Wide or P2^.Ex.Wide then
    Result:= UnicodeCompareStr(P1^.Line, P2^.Line)
  else
    Result:= CompareStr(P1^.Buf, P2^.Buf);
    }
end;

function TATStrings.Compare_AscNoCase(Key1, Key2: Pointer): Integer;
var
  P1, P2: PATStringItem;
begin
  P1:= PATStringItem(Key1);
  P2:= PATStringItem(Key2);

  Result:= _MyUnicodeCompareText(P1^.Line, P2^.Line);

  {
  //this code is bad: if some lines have unicode, and some not -->
  //resulting order changes on every sort! CudaText issue #6094
  if P1^.Ex.Wide or P2^.Ex.Wide then
    Result:= UnicodeCompareText(P1^.Line, P2^.Line)
  else
    Result:= CompareText(P1^.Buf, P2^.Buf);
    }
end;

function TATStrings.Compare_Desc(Key1, Key2: Pointer): Integer;
begin
  Result:= -Compare_Asc(Key1, Key2);
end;

function TATStrings.Compare_DescNoCase(Key1, Key2: Pointer): Integer;
begin
  Result:= -Compare_AscNoCase(Key1, Key2);
end;


procedure TATStrings.ActionSort(AAction: TATStringsSortAction; AFrom, ATo: SizeInt);
  //
  procedure RemoveEmptyLines;
  var
    i: SizeInt;
  begin
    for i:= Count-1 downto 0 do
      if LinesLen[i]=0 then
        FList.Delete(i);
  end;
  //
var
  Func: TFPSListCompareFunc;
  bAllText, bWasFakeLine: boolean;
begin
  bWasFakeLine:= IsLastLineFake;
  bAllText:= AFrom<0;
  if bAllText then
  begin
    ActionEnsureFinalEol;
    ActionDeleteFakeLine;

    if Count<2 then
    begin
      ActionAddFakeLineIfNeeded;
      exit;
    end;
  end;

  case AAction of
    TATStringsSortAction.Asc:
      Func:= @Compare_Asc;
    TATStringsSortAction.AscNoCase:
      Func:= @Compare_AscNoCase;
    TATStringsSortAction.Desc:
      Func:= @Compare_Desc;
    TATStringsSortAction.DescNoCase:
      Func:= @Compare_DescNoCase;
  end;

  ClearUndo;

  if bAllText then
  begin
    //RemoveEmptyLines; //GitHub user asked to not remove empty lines, issue #6094
    FList.Sort(Func);
    if bWasFakeLine then
      ActionAddFakeLineIfNeeded;
  end
  else
    FList.SortRange(AFrom, ATo, Func);

  EnableCachedWrapinfoUpdate:= false;
  ChangeLineStates(AFrom, ATo);
  UpdateModified;

  //this clears all bookmarks, ranges, decors - it's ok
  DoEventChange(TATLineChangeKind.DeletedAll, -1, 1);
  DoEventLog(0);
end;


function TATStrings.IsSizeBig(const ALimit: SizeInt): boolean;
var
  NTotal, i: SizeInt;
begin
  Result:= false;
  NTotal:= 0;
  for i:= 0 to Count-1 do
  begin
    Inc(NTotal, LinesLen[i]);
    Inc(NTotal); //EOL char
    if NTotal>ALimit then
      exit(true);
  end;
end;

{$I atstrings_editing.inc}
{$I atstrings_load.inc}
{$I atstrings_save.inc}

end.
