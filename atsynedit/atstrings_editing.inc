{$ifdef none}begin end;{$endif}


procedure TATStrings.TextReplace_OneLine(AY, AX1, AX2: SizeInt; const AText: atString);
//simple, made to speedup mass-replace in CudaText
//(usually match replaced inside one line)
//IsIndexValid must be in outer func
var
  Str: atString;
begin
  Str:= Lines[AY];
  SDeleteAndInsert(Str, AX1+1, AX2-AX1, AText);
  Lines[AY]:= Str;
end;

procedure TATStrings.TextReplace_OneLine_ReplaceOneEol(AY, AX1, AX2: SizeInt; const ATextPart1,
  ATextPart2: atString);
{
removes substr (AX1, AX2) from line AY, and splits the line to two parts.
ATextPart1 is appeneded to 1st part (before AX1),
ATextPart2 is prepended to 2nd part (after AX2).
}
var
  Str: atString;
  NEnd: TATLineEnds;
begin
  Str:= Lines[AY];
  if AY=Count-1 then
    NEnd:= LinesEnds[AY]
  else
    NEnd:= FEndings;

  Lines[AY]:= Copy(Str, 1, AX1) + ATextPart1;

  //line AY becomes not last, so set ending for it
  if LinesEnds[AY]=TATLineEnds.None then
    LinesEnds[AY]:= FEndings;
  //line AY+1 can be last, so keep old eol
  LineInsertEx(AY+1, ATextPart2 + Copy(Str, AX2+1, MaxInt), NEnd);
end;


procedure TATStrings.TextReplaceRange(AFromX, AFromY, AToX, AToY: SizeInt;
  const AText: atString; out AShift, APosAfter: TPoint; AWithUndoGroup: boolean);
var
  bOneLine, bOneEol: boolean;
  NCountEol, N: SizeInt;
  SPart1, SPart2, SBegin: atString;
begin
  AShift:= Point(0, 0);
  APosAfter:= Point(AFromX, AFromY);

  if AToY<0 then exit;
  if (AToY<AFromY) or ((AToY=AFromY) and (AToX<AFromX)) then exit;

  if not IsIndexValid(AFromY) then exit;
  AFromX:= Min(AFromX, LinesLen[AFromY]);

  if not IsIndexValid(AToY) then
  begin
    AToY:= Count-1;
    AToX:= LinesLen[AToY];
  end
  else
    AToX:= Min(AToX, LinesLen[AToY]);

  NCountEol:= SFindCharCount(AText, #10);
  bOneLine:= (AFromY=AToY) and (NCountEol=0);
  bOneEol:= (AFromY=AToY) and (NCountEol=1);

  //handle specially: regex replacement of '^' (zero-len match) to text+EOL.
  //to avoid changing line-states of text following the zero-len match.
  if (AFromX=AToX) and (AFromY=AToY) and (AFromX=0) and (NCountEol>0) and SEndsWithEol(AText) then
  begin
    SBegin:= AText;
    UniqueString(SBegin);
    if SEndsWith(SBegin, #10) then
      SetLength(SBegin, Length(SBegin)-1);
    if SEndsWith(SBegin, #13) then
      SetLength(SBegin, Length(SBegin)-1);
    if not SStringHasEol(SBegin) then
    begin
      LineInsert(AFromY, SBegin);
      AShift:= Point(0, 1);
      APosAfter:= Point(AFromX, AFromY+1);
    end
    else
    begin
      LineInsert(AFromY, '', false);
      TextInsert(AFromX, AFromY, SBegin, false, AShift, APosAfter);
    end;
    exit;
  end;

  if bOneLine then
  begin
    TextReplace_OneLine(AFromY, AFromX, AToX, AText);
    AShift.X:= Length(AText)-(AToX-AFromX);
    AShift.Y:= 0;
    APosAfter.X:= AFromX+Length(AText);
    APosAfter.Y:= AFromY;
  end
  else
  if bOneEol then
  begin
    N:= Pos(#10, AText);
    SPart1:= Copy(AText, 1, N-1);
    SPart2:= Copy(AText, N+1, MaxInt);
    TextReplace_OneLine_ReplaceOneEol(AFromY, AFromX, AToX, SPart1, SPart2);
    AShift.X:= 0;
    AShift.Y:= 1;
    APosAfter.X:= Length(SPart2);
    APosAfter.Y:= AFromY+1;
  end
  else
  begin
    if AWithUndoGroup then
      BeginUndoGroup;
    TextDeleteRange(AFromX, AFromY, AToX, AToY, AShift);
    TextInsert(AFromX, AFromY, AText, false, AShift, APosAfter);
    if AWithUndoGroup then
      EndUndoGroup;
  end;
end;


function TATStrings.TextReplaceLines_UTF8(ALineFrom, ALineTo: SizeInt;
  ANewLines: TStringList): boolean;
var
  EndsArray: array of TATLineEnds;
  S: string;
  charLast, charPrev: char;
  bHadFakeLine, bDeleteWithLastLine, bKeepFinalEol: boolean;
  NLastInserted, i: integer;
begin
  Result:= false;
  if not IsIndexValid(ALineFrom) then exit;
  if ALineFrom>ALineTo then exit;
  Result:= true;

  //parse line-endings; TATLineEnds.None marks "no explicit EOL in the item"
  EndsArray:= nil;
  SetLength(EndsArray, ANewLines.Count);
  for i:= 0 to ANewLines.Count-1 do
  begin
    S:= ANewLines[i];
    if S='' then
      EndsArray[i]:= TATLineEnds.None
    else
    begin
      charLast:= S[Length(S)];
      if Length(S)>1 then
        charPrev:= S[Length(S)-1]
      else
        charPrev:= #0;
      if (charLast=#10) and (charPrev=#13) then
      begin
        EndsArray[i]:= TATLineEnds.Windows;
        SetLength(S, Length(S)-2);
        ANewLines[i]:= S;
      end
      else if charLast=#10 then
      begin
        EndsArray[i]:= TATLineEnds.Unix;
        SetLength(S, Length(S)-1);
        ANewLines[i]:= S;
      end
      else if charLast=#13 then
      begin
        EndsArray[i]:= TATLineEnds.Mac;
        SetLength(S, Length(S)-1);
        ANewLines[i]:= S;
      end
      else
        EndsArray[i]:= TATLineEnds.None;

      //don't allow CR LF chars, except at the line ends
      if SStringHasEol(S) then exit(false);
    end;
  end;

  BeginUndoGroup;
  try
    bHadFakeLine:= IsLastLineFake;
    bDeleteWithLastLine:= ALineTo>=Count-1;
    //we replace to the end of doc, and last item has explicit EOL:
    //document must get final EOL, like after loading of file; CudaText #6432
    bKeepFinalEol:= bDeleteWithLastLine and
      (Length(EndsArray)>0) and
      (EndsArray[High(EndsArray)]<>TATLineEnds.None);

    LineBlockDelete(ALineFrom, Min(ALineTo, Count-1)); //too big ALineTo allowed
    //2026.09.12 (CudaText perf): per-line line-endings are applied at the
    //insert (lines are created with their FINAL endings), so the LinesEnds[]
    //fixup loop below becomes a no-op for the fast path - it made a ChangeEol
    //undo-item per line when the parsed endings differed from Endings
    //(CudaText ed.replace_lines on Windows: new file has CRLF, Python lines
    //end with LF -> 1M redundant ChangeEol items, ~1.3s per 1M lines).
    //The slow per-line path (readonly/one-line/single line) still needs it.
    LineBlockInsertEnds(ALineFrom, ANewLines, EndsArray);

    //set line-endings of inserted lines, except doc's last line;
    //items w/o explicit EOL give default Endings
    NLastInserted:= ALineFrom+Length(EndsArray)-1;
    for i:= ALineFrom to Min(NLastInserted, Count-2) do
      if EndsArray[i-ALineFrom]<>TATLineEnds.None then
        LinesEnds[i]:= EndsArray[i-ALineFrom]
      else
        LinesEnds[i]:= Endings;

    if bKeepFinalEol then
    begin
      //last item had EOL: keep it as final EOL of document;
      //normalized state is "last line with EOL" + fake line, like on file loading
      if (NLastInserted>=0) and (NLastInserted<=Count-1) then
        LinesEnds[NLastInserted]:= EndsArray[High(EndsArray)];
      ActionAddFakeLineIfNeeded;
    end
    else
    if IsLastLineFake and
         not ((Count=1) and (LinesLen[0]=0)) then //document becomes empty?
      if bDeleteWithLastLine or
         //fake line maybe appeared if we insert block until file end. delete fake line.
         (not bHadFakeLine and (Count>1)) then
       ActionDeleteFakeLineAndFinalEol;
  finally
    EndUndoGroup;
  end;
end;


procedure TATStrings.TextInsert(AX, AY: SizeInt; const AText: atString; AOverwrite: boolean; out AShift, APosAfter: TPoint);
var
  Str, StrLead, StrTail: atString;
  LastItem: PATStringItem;
  Block: TATStrings;
  BlockUTF8: TStringList;
  bTrimRedundantEol, bInsertSingleLine,
  bAtLineEnd, bAtFileEnd, bAtEmptyLine,
  //bBlockBeginsWithEol,
  bBlockWithEol: boolean;
  NBlockOriginalCount, NBlockLastCount, NBlockLastLineLen,
  NDeleteLen, NLineOfBlockInsert, iLine: SizeInt;
begin
  AShift.X:= 0;
  AShift.Y:= 0;
  APosAfter.X:= AX;
  APosAfter.Y:= AY;

  if not IsIndexValid(AY) then Exit;
  if AX<0 then Exit;
  if AText='' then Exit;

  Str:= Lines[AY];
  StrLead:= '';
  StrTail:= '';

  bBlockWithEol:= SEndsWithEol(AText);
  //bBlockBeginsWithEol:= IsCharEol(AText[1]);
  bAtLineEnd:= AX>=Length(Str);
  bAtFileEnd:= bAtLineEnd and (AY>=Count-1);
  bAtEmptyLine:= Str='';
  bInsertSingleLine:= not SStringHasEol(AText);
  bTrimRedundantEol:= false;

  if bAtFileEnd then
    bTrimRedundantEol:= not bBlockWithEol
  else
  if not bBlockWithEol then
  begin
    if (Count=0) or ((Count=1) and (LinesLen[0]=0)) then
      bTrimRedundantEol:= not bBlockWithEol
    else
    begin
      LastItem:= FList.GetItem(Count-1);
      bTrimRedundantEol:= (LastItem^.CharLen>0) and (LastItem^.LineEnds=TATLineEnds.None);
    end
  end;

  if not bAtLineEnd then
  begin
    if bInsertSingleLine then
    begin
      //simplest case: typing a char in a middle of line
      //optimize it specially via SDeleteAndInsert
      if not AOverwrite then
        NDeleteLen:= 0
      else
      begin
        NDeleteLen:= Length(AText);
        //if we type over emoji - delete 2 surrogate chars
        if IsCharSurrogateHigh(Str[AX+1]) then
          Inc(NDeleteLen);
      end;
      SDeleteAndInsert(Str, AX+1, NDeleteLen, AText);
      Lines[AY]:= Str;
      if not AOverwrite then
        AShift.X:= Length(AText);
      APosAfter.X:= AX+Length(AText);
      Exit
    end
    else
    begin
      StrLead:= Copy(Str, 1, AX);
      StrTail:= Copy(Str, AX+1, MaxInt);
    end;
  end
  else
  begin
    StrLead:= Str+StringOfCharW(' ', AX-Length(Str));
    StrTail:= '';
  end;

  if AOverwrite and (StrTail<>'') then
  begin
    NDeleteLen:= Length(AText);
    //if we type over emoji - delete 2 surrogate chars
    if IsCharSurrogateHigh(StrTail[1]) then
      Inc(NDeleteLen);
    Delete(StrTail, 1, NDeleteLen);
  end;

  //------------------
  //Insert single line

  if bInsertSingleLine then
  begin
    Lines[AY]:= StrLead+AText+StrTail;
    if not AOverwrite then
      AShift.X:= Length(AText);
    APosAfter.X:= AX+Length(AText);
    Exit
  end;

  //----------------------
  //Insert multi-line text

  {
  2026.09: multi-line TextInsert (paste) is not handled by the incremental
  WrapInfo update (WrapStruct tracking is marked "complex", so next
  UpdateWrapInfo() fully recalculates): TextInsert combines several line
  mutations, and its coalesced event (Added, AY, AShift.Y) is fired after the
  mutations, while WrapStructRecord() must know structural ops before the
  physical line moves, to shift edited-line indexes correctly. Paste worked
  with full WrapInfo recalculation before 2026.09 too (any Insert action
  disabled the cached update), so this is not a regression.
  Block-insertions of replace_lines (LineBlockInsert) and undo/redo runs are
  handled incrementally.
  }
  WrapStructInvalidate;

  Block:= TATStrings.Create(0); //set UndoLimit=0 to avoid undo in Block
  try
    FChangeBlockActive:= true;
    BeginUndoGroup;

    Block.LoadFromString(UTF8Encode(StrLead+AText));
    NBlockOriginalCount:= Block.Count;
    if Block.Count=0 then Exit;
    NLineOfBlockInsert:= AY;
    NBlockLastLineLen:= Block.LinesLen[Block.Count-1];

    if StrTail<>'' then
    begin
      if not bBlockWithEol then
      begin
        Lines[AY]:= Block.Lines[Block.Count-1]+StrTail;
        Block.LineDelete(Block.Count-1, false, false, false);
      end
      else
        Lines[AY]:= StrTail;
    end
    else
    if Lines[AY]<>'' then
    begin
      Lines[AY]:= Block.Lines[0];
      Block.LineDelete(0, false, false, false);
      if (Block.Count>0) and (LinesEnds[AY]=TATLineEnds.None) then
        LinesEnds[AY]:= Endings;
      Inc(NLineOfBlockInsert);
    end;

    if Assigned(FOnChangeBlock) then
    begin
      BlockUTF8:= ATStrings_To_StringList(Block);
      try
        DoOnChangeBlock(
          0, NLineOfBlockInsert,
          0, 0,
          TATBlockChangeKind.InsertLines,
          BlockUTF8);
      finally
        FreeAndNil(BlockUTF8);
      end;
    end;

    {
    must test like this:
    1) copy to clipboard 3 lines without trailing EOL
      test pasting at:
       a) empty line
       b) middle of line
       c) end of non-empty line
    2) copy to clipboard 3 lines with trailing EOL
       again: a) b) c)
    }

    if not bBlockWithEol or not bAtLineEnd or bAtEmptyLine then
      Block.ActionDeleteFakeLine;

    NBlockLastCount:= Block.Count;
    if NBlockLastCount=0 then
      ActionAddFakeLineIfNeeded
    else
    for iLine:= 0 to NBlockLastCount-1 do
    begin
      if IsIndexValid(NLineOfBlockInsert+iLine) then
      begin
        if (iLine=NBlockLastCount-1) and not bBlockWithEol and bAtEmptyLine then //to fix redundant newline on pasting "11<eol>22"
          Lines[NLineOfBlockInsert+iLine]:= Block.Lines[iLine]
        else
          LineInsert(NLineOfBlockInsert+iLine, Block.Lines[iLine], false);
      end
      else
        LineAdd(Block.Lines[iLine]);
    end;

    //fix CudaText issue #3408
    if bTrimRedundantEol then
      ActionDeleteFakeLineAndFinalEol;

    if bBlockWithEol then
    begin
      APosAfter.X:= 0;
      APosAfter.Y:= AY+NBlockOriginalCount-1;
    end
    else
    begin
      APosAfter.X:= NBlockLastLineLen;
      APosAfter.Y:= AY+NBlockOriginalCount-1;
    end;

    //make sure caret won't go after text end
    if not IsIndexValid(APosAfter.Y) then
    begin
      APosAfter.Y:= Count-1;
      APosAfter.X:= LinesLen[APosAfter.Y];
    end;

    AShift.Y:= APosAfter.Y-AY;
    {
    //commented to fix CudaText #5925
    if bBlockWithEol and not bBlockBeginsWithEol and bAtLineEnd and not bAtEmptyLine then
      Dec(AShift.Y);
      }
    AShift.Y:= Max(1, AShift.Y);
    //to check that AShift.Y is ok:
    //paste eg 3-lines block, when eg 4 carets exist below (on different lines),
    //and check how 4 carets were shifted down.

    DoEventLog(AY);
    DoEventChange(TATLineChangeKind.Added, AY, AShift.Y);
    //to check DoEventChange params are ok:
    //paste eg 3-lines block, when a bookmark exists below,
    //and check how bookmark was shifted down.

  finally
    FreeAndNil(Block);
    EndUndoGroup;
    FChangeBlockActive:= false;
  end;
end;

procedure TATStrings.TextAppend(const AText: atString; out AShift, APosAfter: TPoint);
var
  NX, NY: SizeInt;
begin
  if Count=0 then
    TextInsert(0, 0, AText, false, AShift, APosAfter)
  else
  begin
    NY:= Count-1;
    NX:= LinesLen[NY];
    TextInsert(NX, NY, AText, false, AShift, APosAfter);
  end;
end;

procedure TATStrings.TextDeleteLeft(AX, AY: SizeInt; ALen: SizeInt;
  out AShift, APosAfter: TPoint;
  AllowGoToPrevLine: boolean;
  out ATextChanged: boolean);
var
  Str, StrPrev: atString;
  bNeedGroup: boolean;
begin
  AShift.X:= 0;
  AShift.Y:= 0;
  APosAfter.X:= AX;
  APosAfter.Y:= AY;
  ATextChanged:= false;
  if not IsIndexValid(AY) then Exit;

  ATextChanged:= true;
  Str:= Lines[AY];

  bNeedGroup:= true; //ALen>1; //must not create undo-group for usual BkSpace pressing (ALen=1)
  if bNeedGroup then
    BeginUndoGroup;

  try

    //handle spec case: caret on last fake line, BkSp pressed:
    //delete fake line,
    //delete EOL at prev line
    if (AX=0) and (AY=Count-1) and (AY>0) and IsLastLineFake and AllowGoToPrevLine then
    begin
      //DoOnChangeBlock(
      //  0, AY,
      //  0, AY+1,
      //  cBlockDeleteLines,
      //  nil);

      LineDelete(AY, false);
      LinesEnds[AY-1]:= TATLineEnds.None;
      AShift.Y:= -1;
      APosAfter.X:= Length(Lines[AY-1]);
      APosAfter.Y:= AY-1;
      exit
    end;

    if AX>0 then
    begin
      if AX-ALen<Length(Str) then
      begin
        System.Delete(Str, Max(1, AX+1-ALen), ALen);
        Lines[AY]:= Str;
      end
      else
        ATextChanged:= false;
      AShift.X:= -Min(AX, ALen);
      APosAfter.X:= Max(0, AX-ALen);
    end
    else
    if (AY>0) and AllowGoToPrevLine then
    begin
      //DoOnChangeBlock(
      //  0, AY,
      //  0, AY+1,
      //  cBlockDeleteLines,
      //  nil);

      StrPrev:= Lines[AY-1];
      if StrPrev<>'' then
        //better do changing of line AY (and delete AY-1), this will unfold block on this line
        Lines[AY]:= StrPrev+Str;
      LineDelete(AY-1);

      AShift.Y:= -1;
      APosAfter.X:= Length(StrPrev);
      APosAfter.Y:= AY-1;
    end
    else
      ATextChanged:= false;

  finally
    if bNeedGroup then
      EndUndoGroup;
  end;
end;

procedure TATStrings.TextDeleteRight(AX, AY: SizeInt; ALen: SizeInt; out AShift,
  APosAfter: TPoint; ACanDelEol: boolean = true);
var
  Str: atString;
  bDelEol: boolean;
  bNeedGroup: boolean;
begin
  AShift.X:= 0;
  AShift.Y:= 0;
  APosAfter.X:= AX;
  APosAfter.Y:= AY;
  if not IsIndexValid(AY) then Exit;
  Str:= Lines[AY];

  //special case: last fake line
  if (AY=Count-1) and (Str='') and (LinesEnds[AY]=TATLineEnds.None) then
    Exit;

  bNeedGroup:= true; //ALen>1; //must not create undo-group for usual Delete pressing
  if bNeedGroup then
    BeginUndoGroup;

  try
    bDelEol:= false;
    if AX<Length(Str) then
    begin
      System.Delete(Str, AX+1, ALen);
      Lines[AY]:= Str;
      AShift.X:= -ALen;
    end
    else
      bDelEol:= ACanDelEol;

    if bDelEol then
      if Str='' then //handle for simpler line-states
      begin
        AShift.Y:= -1;
        if (AY>0) and (AY=Count-1) then
        begin
          APosAfter.X:= 0;
          APosAfter.Y:= AY-1;
        end;

        //DoOnChangeBlock(
        //  0, AY,
        //  0, AY+1,
        //  cBlockDeleteLines,
        //  nil);

        LineDelete(AY);
      end
      else
      begin
        //add spaces if we are after eol
        if AX>=Length(Str) then
          Str+= StringOfCharW(' ', AX-Length(Str));

        //not last: del next line
        if AY+1<Count then
        begin
          //DoOnChangeBlock(
          //  0, AY+1,
          //  0, AY+2,
          //  cBlockDeleteLines,
          //  nil);

          Lines[AY]:= Str+Lines[AY+1];
          LineDelete(AY+1, false{not force});
          //maybe also eol
          if AY=Count-1 then
            LinesEnds[AY]:= TATLineEnds.None;
        end
        else
          //last line: del eol
          LinesEnds[AY]:= TATLineEnds.None;

        AShift.Y:= -1;
      end;

  finally
    if bNeedGroup then
      EndUndoGroup;
  end;
end;


procedure TATStrings.LineBlockDelete(ALine1, ALine2: SizeInt; AForceLast: boolean = true);
var
  NCount, i: SizeInt;
  bFast: boolean;
  Item: PATStringItem;
  CurCarets, CurCarets2: TATPointPairArray;
  CurMarkers, CurMarkers2: TATMarkerMarkerArray;
  CurAttribs: TATMarkerAttribArray;
  //CurUndoList: TATUndoList;
  //NNeedUndoCapacity: integer;
begin
  if FReadOnly or FOneLine then exit;
  if ALine1>ALine2 then Exit;

  NCount:= Count;
  if ALine1>=NCount then ALine1:= NCount-1;
  if ALine2>=NCount then ALine2:= NCount-1;

  {
  //reduce reallocs when adding lot of undo-items.
  //but, seems it don't give any speedup.
  //on deleting 700K lines on CPU Intel Core i3 3GHz - time is ~1sec.
  case FRunningUndoOrRedo of
    TATEditorRunningUndoOrRedo.Undo:
      CurUndoList:= FRedoList;
    TATEditorRunningUndoOrRedo.Redo:
      CurUndoList:= FUndoList;
    else
      CurUndoList:= FUndoList;
  end;

  NNeedUndoCapacity:= CurUndoList.Count+(ALine2-ALine1+2);
  if CurUndoList.Capacity<NNeedUndoCapacity then
    CurUndoList.Capacity:= NNeedUndoCapacity;
  }

  FChangeBlockActive:= true;
  DoOnChangeBlock(
    0, ALine1,
    0, ALine2,
    TATBlockChangeKind.DeleteLines,
    nil);

  {
  2026.09: optimized delete of big block (issue #368).
  Old code called LineDelete() per line: each one called FList.Delete(i),
  which moved all lines below the block down - O(N_block * N_below)
  list-moves (slow when the deleted block ends far above the last line,
  e.g. deleting the first half of a 300K-lines file).
  New code creates the SAME undo-items, which old code made (action Delete,
  one per line, pushed in same order ALine2..ALine1, each with its own
  original index, text/ends/state), reading them from the intact list,
  then removes all lines with a single FList.DeleteRange() - one memory-move
  of the lines below the block.
  Carets/markers/attribs are captured once for the whole block, and passed to
  AddUndoItemEx() per line: old code captured the same values per line (loop
  fires no events, so editor state doesn't change in it), but each capture was
  3 event-callbacks into the editor (OnGetCaretsArray allocates an array in
  TATSynEdit.GetCaretsArray), which dominated the delete time of big blocks.
  Undo/redo results are identical: per-item undo of these items
  (LineInsertRaw at each item's index) is unchanged, and such runs of
  consecutive-index items are optimized too (see UndoCountRun/UndoRun*
  comments in atstrings.pas).
  2026.09 (issue #385): only the 1st saved undo-item of the block (loop's
  first iteration, i=ALine2) stores the captured arrays; all other items are
  added with AArraysDisabled=True, so undo/redo of them doesn't touch the
  current carets/markers/attribs. All items of one block-delete captured the
  same values (the loop is eventless), so applying them once - on undo of
  the 1st item - gives the same final editor state as before. RAM usage drops
  from O(N_items*M_markers) to O(M_markers).
  }
  bFast:= (ALine2-ALine1>0) and (ALine1>=0) and (not FReadOnly);

  if bFast then
  begin
    //capture once for all undo-items of the block (same values as per-line capture)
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
    CurMarkers:= GetMarkersArray;
    CurMarkers2:= GetMarkersArray2;
    CurAttribs:= GetAttribsArray;

    for i:= ALine2 downto ALine1 do
    begin
      Item:= FList.GetItem(i);
      UpdateModified;
      //2026.09 (issue #385): 1st saved undo-item stores the real arrays,
      //all other items of the block get AArraysDisabled=True
      if i=ALine2 then
        AddUndoItemEx(TATEditAction.Delete, i,
          Item^.Line, Item^.LineEnds, Item^.LineState, FCommandCode,
          CurCarets, CurCarets2, CurMarkers, CurMarkers2, CurAttribs)
      else
        AddUndoItemEx(TATEditAction.Delete, i,
          Item^.Line, Item^.LineEnds, Item^.LineState, FCommandCode,
          nil, nil, nil, nil, nil,
          true{AArraysDisabled, issue #385});
    end;

    //2026.09: fire event before the physical deletion, like LineDelete() does;
    //WrapStructRecord() needs the deleted lines to be still present
    //(it hashes their texts, to reuse wrap-items on undo)
    DoEventLog(ALine1);
    DoEventChange(TATLineChangeKind.Deleted, ALine1, ALine2-ALine1+1);

    FList.DeleteRange(ALine1, ALine2)
  end
  else
  begin
    //2026.09: event before deletion, same reason as above
    DoEventLog(ALine1);
    DoEventChange(TATLineChangeKind.Deleted, ALine1, ALine2-ALine1+1);

    //delete slowly with undo; yes, we do it for any count of deleted lines
    for i:= ALine2 downto ALine1 do
      LineDelete(i,
        false{AForceLast},
        false{WithEvent},
        true{AWithUndo}
        );
  end;

  (*
  if (ALine2-ALine1)<FUndoList.MaxCount then
  begin
    //delete slowly with undo
    //AWithEvent=false to fix freeze by NN sec, by Ctrl+A,Del during lexer parsing
    for i:= ALine2 downto ALine1 do
      LineDelete(i, false{AForceLast}, false{WithEvent});
  end
  else
  begin
    //delete fast
    FList.DeleteRange(ALine1, ALine2);
    ClearUndo;
  end;
  *)

  if AForceLast then
    ActionAddFakeLineIfNeeded;

  Modified:= true;

  FChangeBlockActive:= false;
end;

procedure TATStrings.LineBlockInsert(ALineFrom: SizeInt; ANewLines: TStringList);
begin
  //2026.09.12 (CudaText perf): old behavior kept as a thin wrapper - all
  //inserted lines get Endings (no per-line endings passed)
  LineBlockInsertEnds(ALineFrom, ANewLines, []);
end;

procedure TATStrings.LineBlockInsertEnds(ALineFrom: SizeInt; ANewLines: TStringList;
  const AEnds: array of TATLineEnds);
{
2026.09.12 (CudaText perf): LineBlockInsert with per-line line-endings
(AEnds[k], TATLineEnds.None = document's Endings, like TextReplaceLines_
UTF8's EOL fixup loop maps). Lines are created with their FINAL endings, so
the caller's LinesEnds[] fixup becomes a no-op: TextReplaceLines_UTF8 made
a ChangeEol undo-item per line whenever the parsed endings differed from
Endings (CudaText ed.replace_lines on Windows: new file has CRLF endings,
Python lines end with LF -> 1M ChangeEol items, ~1.3s). Those items were
redundant: undoing the block deletes the lines wholesale, and mirror-items
capture the final text+endings at undo time, so redo is identical too.

Also creates the Insert placeholder undo-items with ONE bulk
TATUndoList.AddInsertRun() call instead of AddUndoItemEx() per line (same
items, ~0.3s less per 1M lines).
}
var
  bFast: boolean;
  i, NDone, NUndoSaved: SizeInt;
  CurEnd: TATLineEnds;
  CurCarets, CurCarets2: TATPointPairArray;
  CurMarkers, CurMarkers2: TATMarkerMarkerArray;
  CurAttribs: TATMarkerAttribArray;
  CurUndoList: TATUndoList;
begin
  if FReadOnly or FOneLine then exit;

  FChangeBlockActive:= true;
  DoOnChangeBlock(
    0, ALineFrom,
    0, 0,
    TATBlockChangeKind.InsertLines,
    ANewLines);

  {
  2026.09: optimized insert of big block.
  Old code inserted lines in reverse order, at same index, so every line
  called FList.Insert() which shifts the list tail - it's O(N^2) list-moves
  for N lines (e.g. ~1 hour for 1M lines, CudaText perf issue with
  ed.replace_lines). New code opens all list-slots with a single
  memory-move (TATStringItemList.InsertRange) and fills slots in forward
  order - O(N) list-moves. Undo-items are the same as before
  (TATEditAction.Insert, one per line): both old/new order give identical
  document and identical undo/redo results.
  Edge cases (readonly/one-line/index at end) use old per-line code.
  }
  bFast:= (ANewLines.Count>1) and
    IsIndexValid(ALineFrom);

  //2026.09: fire event before the physical insertion, like LineInsert() does:
  //WrapStructRecord() must shift edited-line indexes before lines are moved
  //(SetLine calls, which caller TextReplaceLines_UTF8 makes after this, must
  //record edited-line indexes already in the new coordinates)
  DoEventLog(ALineFrom);
  DoEventChange(TATLineChangeKind.Added, ALineFrom, ANewLines.Count);

  if bFast then
  begin
    FList.InsertRange(ALineFrom, ANewLines.Count);

    {
    2026.09 (CudaText perf): capture carets/markers/attribs once for all
    undo-items of the block (loop fires no events, so the same values are
    captured per line) - like LineBlockDelete() does. Per-line capture made
    5 editor callbacks per line (OnGetCaretsArray allocates an array),
    ~0.9s of 1M-lines replace_lines in callgrind.
    2026.09.12: all Insert placeholder undo-items are created with ONE
    TATUndoList.AddInsertRun() call (same items as per-line AddUndoItemEx
    made: one TATEditAction.Insert item per line, same index, empty text).
    The per-line AddUndoItemEx also did (per line): FRedoList.Clear (no-op
    after the first call), AddUpdatesAction (same flag write every call) -
    both are done once here, with the same resulting state.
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
    CurMarkers:= GetMarkersArray;
    CurMarkers2:= GetMarkersArray2;
    CurAttribs:= GetAttribsArray;

    if not FUndoList.Locked then
      CurUndoList:= FUndoList
    else
    if not FRedoList.Locked then
      CurUndoList:= FRedoList
    else
      CurUndoList:= nil;

    NUndoSaved:= 0;
    if CurUndoList<>nil then
    begin
      //same per-line AddUndoItemEx() did, once:
      if not FUndoList.Locked and not FRedoList.Locked then
        FRedoList.Clear;
      AddUpdatesAction(ALineFrom, TATEditAction.Insert);

      //bulk undo-items (skipped when the per-item AddUndoItemEx would skip:
      //nil lists / zero undo limit are handled by the FUndoLimit check;
      //AddInsertRun checks Locked and MaxCount itself)
      if (FUndoList<>nil) and (FRedoList<>nil) and (FUndoLimit<>0) then
      begin
        NUndoSaved:= CurUndoList.Count;
        CurUndoList.AddInsertRun(ALineFrom, ANewLines.Count, FCommandCode,
          CurCarets, CurCarets2, CurMarkers, CurMarkers2, CurAttribs);
      end;
    end;

    NDone:= 0;
    try
      for i:= 0 to ANewLines.Count-1 do
      begin
        if i<=High(AEnds) then
        begin
          CurEnd:= AEnds[i];
          if CurEnd=TATLineEnds.None then
            CurEnd:= FEndings;
        end
        else
          CurEnd:= FEndings;
        //undo-item index is ALineFrom for all lines (like old code made),
        //list-slot index grows
        LineFillSlotUtf8(ALineFrom+i, ANewLines[i], CurEnd);
        Inc(NDone);
      end;
    except
      //keep list consistent on exception: slots, which were not filled,
      //must be removed; already filled lines (and their undo-items) remain,
      //like old per-line code would leave on exception. The bulk-created
      //undo-items are trimmed to what per-line code would have made:
      //(NDone+1) items (the item of the failing line was created before its
      //Init in the per-line code)
      if NDone<ANewLines.Count then
      begin
        FList.DeleteRange(ALineFrom+NDone, ALineFrom+ANewLines.Count-1);
        if NUndoSaved>0 then
          while CurUndoList.Count>NUndoSaved+NDone+1 do
            CurUndoList.DeleteLast;
      end;
      raise;
    end;
  end
  else
    for i:= ANewLines.Count-1 downto 0 do
      LineInsert(ALineFrom, UTF8Decode(ANewLines[i]), false{AWithEvent});

  FChangeBlockActive:= false;
end;


function TATStrings.TextDeleteRange(AFromX, AFromY, AToX, AToY: SizeInt;
  out AShift: TPoint): boolean;
var
  Str: atString;
  bDeleteEol, bDeleteEol_Alt: boolean;
begin
  Result:= false;
  AShift.X:= 0;
  AShift.Y:= 0;

  if Count=0 then Exit;
  if not IsIndexValid(AFromY) then Exit;

  if AToY<0 then exit;
  if (AToY<AFromY) or ((AToY=AFromY) and (AToX<AFromX)) then exit;

  if not IsIndexValid(AFromY) then exit;
  AFromX:= Min(AFromX, LinesLen[AFromY]);

  if not IsIndexValid(AToY) then
  begin
    AToY:= Count-1;
    AToX:= LinesLen[AToY];
  end
  else
    AToX:= Min(AToX, LinesLen[AToY]);

  if (AFromX=AToX) and (AFromY=AToY) then Exit;
  if (AFromY>AToY) then Exit;
  if (AFromX<0) or (AToX<0) then Exit;

  bDeleteEol:= (AFromY=0) and (AToY>=Count-1);
  bDeleteEol_Alt:= false;

  if (AFromY=AToY) then
  begin
    //delete range in one line
    Str:= Lines[AFromY];
    Delete(Str, AFromX+1, AToX-AFromX);
    Lines[AFromY]:= Str;

    AShift.X:= -(AToX-AFromX);
  end
  else
  if (AFromX=0) and (AToX=0) then
  begin
    //selected entire lines
    LineBlockDelete(AFromY, AToY-1, false{AForceLast});

    AShift.Y:= -(AToY-AFromY);
  end
  else
  if (AFromX=0) and (AToY=Count-1) and (AToX=LinesLen[AToY]) then
  begin
    //selected entire lines, to the end of last line
    LineBlockDelete(AFromY, AToY);

    AShift.Y:= -(AToY-AFromY);
  end
  else
  begin
    //for empty last line
    if (AToY>0) and (LinesLen[AToY]=0) then
    begin
      if AToY=Count-1 then //AFromY<AToY here
        bDeleteEol:= true;
      LineDelete(AToY, false{AForceLast});
      Dec(AToY);
      AToX:= LinesLen[AToY];
    end;

    //remember no final eol
    bDeleteEol_Alt:= (AFromY=0) and (AToY=Count-1) and (LinesEnds[AToY]=TATLineEnds.None);

    //concat remaining parts of 1st+last lines
    Str:= '';
    if AFromX>0 then
      Str:= LineSub(AFromY, 1, AFromX);
    Str:= Str + LineSub(AToY, AToX+1, MaxInt);
    Lines[AFromY]:= Str;
    LinesEnds[AFromY]:= LinesEnds[AToY];
    
    //del middle lines
    LineBlockDelete(AFromY+1, AToY, false{AForceLast});

    if bDeleteEol then
    begin
      if Count>0 then
        LinesEnds[Count-1]:= TATLineEnds.None;
      ActionDeleteFakeLineAndFinalEol;
    end
    else
    if bDeleteEol_Alt then
    begin
      ActionDeleteFakeLineAndFinalEol;
    end;

    AShift.X:= AFromX-AToX;
    AShift.Y:= -(AToY-AFromY);
  end;

  //count=0 may be after deleting block, if last line has no eol
  if Count=0 then
    ActionAddFakeLineIfNeeded;

  //when deleting multiline block, _cached_ WrapInfo update works incorrect
  if AToY>AFromY then
    EnabledCachedWrapinfoUpdate:= false;

  Result:= true;
end;


procedure TATStrings.TextInsertColumnBlock(AX, AY: SizeInt; ABlock: TATStrings; AOverwrite: boolean);
var
  Shift, PosAfter: TPoint;
  BlockUTF8: TStringList;
  i: SizeInt;
begin
  if not IsIndexValid(AY) then exit;
  FChangeBlockActive:= true;

  if Assigned(FOnChangeBlock) then
  begin
    BlockUTF8:= ATStrings_To_StringList(ABlock);
    try
      if AOverwrite then
        DoOnChangeBlock(
          AX, AY,
          AX + Length(ABlock.Lines[0]), AY + ABlock.Count,
          TATBlockChangeKind.DeleteColumn,
          nil);
      DoOnChangeBlock(
        AX, AY,
        0, 0,
        TATBlockChangeKind.InsertColumn,
        BlockUTF8);
    finally
      FreeAndNil(BlockUTF8);
    end;
  end;

  for i:= 0 to ABlock.Count-1 do
  begin
    TextInsert(AX, AY+i, ABlock.Lines[i], AOverwrite, Shift, PosAfter);
    LinesEnds[AY+i]:= Endings; //force eol
    if not IsIndexValid(AY+i+1) then
      LineAddRaw('', TATLineEnds.None);
  end;

  FChangeBlockActive:= false;
end;

procedure TATStrings.TextInsertEol(AX, AY: SizeInt;
  AKeepCaret, ATrimPrevLine: boolean;
  const AStrIndent: atString;
  out AShift, APosAfter: TPoint);
var
  Str, StrMove: atString;
  NewEnd: TATLineEnds;
begin
  AShift.X:= 0;
  AShift.Y:= 0;
  APosAfter.X:= AX;
  APosAfter.Y:= AY;
  if not IsIndexValid(AY) then Exit;

  Str:= Lines[AY];
  StrMove:= '';

  //special case AX=0: just insert empty line
  //(less changes in undo)
  if AX=0 then
  begin
    LineInsertRaw(AY, '', Endings);
  end
  else
  begin
    BeginUndoGroup;

    if (LinesFoldFrom[AY, 0]>0) or
      (LinesFoldFrom[AY, 1]>0) then
      if Assigned(FOnUnfoldLine) then
        FOnUnfoldLine(Self, AY);

    if AX<Length(Str) then
    begin
      StrMove:= Copy(Str, AX+1, MaxInt);
      SetLength(Str, AX);
      if ATrimPrevLine then
        Str:= STrimRight(Str);
      Lines[AY]:= Str;
    end;

    //handle situation when we at non-eol line, this must give
    //inserted line also w/o eol
    NewEnd:= LinesEnds[AY];
    if NewEnd=TATLineEnds.None then
      LinesEnds[AY]:= Endings; //force eol to cur line
    LineInsertRaw(AY+1, AStrIndent+StrMove, NewEnd);

    EndUndoGroup;
  end;

  if not AKeepCaret then
  begin
    APosAfter.X:= Length(AStrIndent);
    APosAfter.Y:= AY+1;
    AShift.Y:= 1;
  end;
end;

procedure TATStrings.TextDeleteLine(AX, AY: SizeInt; out AShift, APosAfter: TPoint);
var
  bOnLastLine: boolean;
begin
  AShift.X:= 0;
  AShift.Y:= 0;
  APosAfter.X:= AX;
  APosAfter.Y:= AY;
  if not IsIndexValid(AY) then Exit;

  AShift.Y:= -1;
  bOnLastLine:= AY=Count-1;

  LineDelete(AY, false{AForceLast});

  if Count=0 then
    LineAddEx('', TATLineEnds.None)
  else
  if bOnLastLine then
  begin
    Dec(AY);
    if AY>=0 then
      LinesEnds[AY]:= TATLineEnds.None;
  end;
end;


