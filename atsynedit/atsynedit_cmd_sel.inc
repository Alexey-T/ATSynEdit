{$ifdef nnn}begin end;{$endif}

function TATSynEdit.DoCommand_SelectAll: TATCommandResults;
begin
  DoSelect_All;
  Result:= [TATCommandResult.CaretAny];
  //don't return [TATCommandResult.CaretBottom] - this scrolls to file end,
  //while Sublime & EmEditor & GEdit keep scroll position after "select all"
end;

function TATSynEdit.DoCommand_SelectInverted: TATCommandResults;
begin
  DoSelect_Inverted;
  Result:= [TATCommandResult.CaretBottom];
end;

function TATSynEdit.DoCommand_SelectSplitToLines: TATCommandResults;
begin
  DoSelect_SplitSelectionToLines;
  Result:= [TATCommandResult.CaretBottom];
end;

function TATSynEdit.DoCommand_SelectExtendByLine(AUp: boolean): TATCommandResults;
begin
  DoSelect_ExtendSelectionByLine(AUp);
  if AUp then
    Result:= [TATCommandResult.CaretTop]
  else
    Result:= [TATCommandResult.CaretBottom];
end;

procedure TATSynEdit.DoSelect_ColumnBlock_MoveEndUpDown(var AX, AY: integer; ALineDelta: integer);
var
  St: TATStrings;
  bDown: boolean;
  YMax, i: integer;
  PntText: TPoint;
  PntCoord: TATPoint;
  Details: TATEditorPosDetails;
begin
  if AY<0 then exit;
  St:= Strings;
  bDown:= ALineDelta>0;
  YMax:= St.Count-1;
  if YMax<0 then exit;

  if not bDown then
  begin
    if AY=0 then exit;
  end
  else
  begin
    if AY>=YMax then exit;
  end;

  if FOptCaretsPrimitiveColumnSelection then
  begin
    AX:= St.ColumnPosToCharPos(AY, AX, FTabHelper);
    PntCoord:= CaretPosToClientPos(Point(AX, AY));
    Inc(PntCoord.Y, ALineDelta*FCharSize.Y);
    PntText:= ClientPosToCaretPos(PntCoord, Details);
    if PntText.Y<0 then exit;
    AX:= PntText.X;
    AY:= PntText.Y;
    AX:= St.CharPosToColumnPos(AY, AX, FTabHelper);
  end
  else
  begin
    for i:= 1 to Abs(ALineDelta) do
    begin
      if bDown then
      begin
        Inc(AY);
        if AY>YMax then
        begin
          AY:= YMax;
          Break;
        end;
      end
      else
      begin
        Dec(AY);
        if AY<0 then
        begin
          AY:= 0;
          Break;
        end;
      end;
      AY:= Unfolded_NextLineNumber(AY, bDown);
    end;
  end;
end;

function TATSynEdit.DoCommand_SelectColumnToDirection(ADir: TATEditorSelectColumnDirection): TATCommandResults;
var
  N, NPageLines: integer;
  NLenTotal, NLenNonspace, NIndent: integer;
  bDown, bHadSelection: boolean;
begin
  Result:= [];
  if Carets.Count=0 then Exit;
  FLastCommandMakesColumnSel:= true;

  //it's needed to Undo to multi-carets, not one caret
  Strings.SetGroupMark;

  if not IsSelColumn then
    if not DoSelect_MultiCaretsLookLikeColumnSelection then
    begin
      DoSelect_NormalSelToColumnSel(FSelRectBegin, FSelRectEnd);
      DoCaretSingleAsIs;
      DoSelect_None;
    end;

  if FSelRectEnd.Y<0 then Exit;

  if ADir in [TATEditorSelectColumnDirection.PageUp, TATEditorSelectColumnDirection.PageDown] then
    NPageLines:= GetPageLines
  else
    NPageLines:= 1;

  bDown:= ADir in [TATEditorSelectColumnDirection.Down, TATEditorSelectColumnDirection.PageDown];
  if not bDown then
    NPageLines:= -NPageLines;

  bHadSelection:= Carets.IsSelection;

  //make correct FSelRectEnd, w/o making any carets
  case ADir of
    TATEditorSelectColumnDirection.Left:
      begin
        N:= Strings.ColumnPosToCharPos(FSelRectEnd.Y, FSelRectEnd.X, FTabHelper);
        if N>0 then Dec(N);
        N:= Strings.CharPosToColumnPos(FSelRectEnd.Y, N, FTabHelper);
        FSelRectEnd.X:= N;
        Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretLeft];
      end;

    TATEditorSelectColumnDirection.Right:
      begin
        N:= Strings.ColumnPosToCharPos(FSelRectEnd.Y, FSelRectEnd.X, FTabHelper);
        Inc(N);
        N:= Strings.CharPosToColumnPos(FSelRectEnd.Y, N, FTabHelper);
        FSelRectEnd.X:= N;
        Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretRight];
      end;

    TATEditorSelectColumnDirection.Up,
    TATEditorSelectColumnDirection.PageUp,
    TATEditorSelectColumnDirection.Down,
    TATEditorSelectColumnDirection.PageDown:
      begin
        DoSelect_ColumnBlock_MoveEndUpDown(FSelRectEnd.X, FSelRectEnd.Y, NPageLines);

        if FSelRectEnd.Y>=FSelRectBegin.Y then
          Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretBottom]
        else
          Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretTop];
      end;

    TATEditorSelectColumnDirection.LineBegin:
      begin
        DoCalcRangeLineIndent(
          Min(FSelRectBegin.Y, FSelRectEnd.Y),
          Max(FSelRectBegin.Y, FSelRectEnd.Y),
          NIndent
          );
        if (FSelRectEnd.X<>NIndent) and FOptKeyHomeToNonSpace then
          FSelRectEnd.X:= NIndent
        else
          FSelRectEnd.X:= 0;
        Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretAny];
      end;

    TATEditorSelectColumnDirection.LineEnd:
      begin
        DoCalcRangeLineLength(
          Min(FSelRectBegin.Y, FSelRectEnd.Y),
          Max(FSelRectBegin.Y, FSelRectEnd.Y),
          NLenTotal,
          NLenNonspace
          );
        if (FSelRectEnd.X<>NLenNonspace) and FOptKeyEndToNonSpace then
          FSelRectEnd.X:= NLenNonspace
        else
          FSelRectEnd.X:= NLenTotal;
        Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretAny];
      end;

    TATEditorSelectColumnDirection.AbsBegin:
      begin
        FSelRectEnd.X:= 0;
        FSelRectEnd.Y:= 0;
        Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretAny];
      end;

    TATEditorSelectColumnDirection.AbsEnd:
      begin
        N:= Strings.Count-1;
        if N<0 then Exit([]);
        DoCalcRangeLineLength(
          Min(FSelRectBegin.Y, FSelRectEnd.Y),
          N,
          NLenTotal,
          NLenNonspace
          );
        FSelRectEnd.X:= NLenTotal;
        FSelRectEnd.Y:= N;
        Result:= [TATCommandResult.KeepColumnSel, TATCommandResult.CaretAny];
      end;
  end;

  //this makes multi-carets from FSelRectBegin/FSelRectEnd
  //and considers OptCaretsPrimitiveColumnSelection
  DoSelect_ColumnBlock_FromPointsColumns(FSelRectBegin, FSelRectEnd);

  //DoSelect_ColumnBlock_xxxx call for the case "primitive column selection"
  //can make selection for the new caret (part of one long wrapped line).
  //when we do "extend carets line up" and go through long wrapped line.
  //this selection is very bad looking. let's avoid it.
  if ADir in [
      TATEditorSelectColumnDirection.Up,
      TATEditorSelectColumnDirection.PageUp,
      TATEditorSelectColumnDirection.Down,
      TATEditorSelectColumnDirection.PageDown] then
    if OptCaretsPrimitiveColumnSelection and not bHadSelection and Carets.IsSelection then
      DoSelect_None;

  //DebugSelRect; ////debug
end;

function TATSynEdit.DoCommand_SelectFoldingRangeAtCaret: TATCommandResults;
begin
  Result:= [];
  if DoSelect_FoldingRangeAtCaret then
    Result:= [TATCommandResult.CaretAny];
end;

function TATSynEdit.DoCommand_RemoveOneCaret(AFirstCaret: boolean): TATCommandResults;
begin
  if Carets.Count>1 then
  begin
    if AFirstCaret then
      Carets.Delete(0)
    else
      Carets.Delete(Carets.Count-1);
    Result:= [TATCommandResult.CaretAny];
  end
  else
    Result:= [];
end;

function TATSynEdit.DoCommand_MoveSelectionUpDown(ADown: boolean): TATCommandResults;
var
  St: TATStrings;
  Caret: TATCaretItem;
  BookmarkPtr: PATBookmarkItem;
  Pnt: TPoint;
  NFrom, NTo, NLastLine, iCaret, iLine, NBookmark: integer;
  bLastNoEol: boolean;
begin
  Result:= [];
  if ModeReadOnly then Exit;
  if ModeOneLine then Exit;
  St:= Strings;

  DoCaretsDeleteOnSameLines;

  St.BeginUndoGroup;
  St.EnabledBookmarksUpdate:= false;

  try
    for iCaret:= Carets.Count-1 downto 0 do
    begin
      Caret:= Carets[iCaret];
      Caret.GetSelLines(NFrom, NTo);
      if NFrom<0 then
      begin
        NFrom:= Caret.PosY;
        NTo:= NFrom;
      end;

      //-2: to fix Undo cannot undo move-down at last line.
      //Undo cannot undo at last line, because St.LineMove makes 2 undo-items
      //Delete+Insert which cannot be undone at last line.
      NLastLine:= St.Count-1-1;

      if ADown and (NTo>=St.Count-1) then Continue;

      //if move-down runs at the end, and no fake line present, force it.
      //this is to remove limitation: cannot move-down on 2-lines document without fake like.
      if NTo>=NLastLine then
        if St.ActionEnsureFinalEol then
          Inc(NLastLine);

      if ADown then
      //move lines down
      begin
        if NTo>=NLastLine then Continue;
        bLastNoEol:= (NTo+1=NLastLine) and (St.LinesEnds[NLastLine]=TATLineEnds.None);

        {
        S:= St.Lines[NTo+1];
        St.LineDelete(NTo+1);
        St.LineInsert(NFrom, S);
        }
        St.LineMove(NTo+1, NFrom);

        NBookmark:= St.Bookmarks.Find(NTo+1);
        if NBookmark>=0 then
        begin
          BookmarkPtr:= St.Bookmarks.ItemPtr[NBookmark];
          BookmarkPtr^.Data.LineNum:= Max(0, BookmarkPtr^.Data.LineNum - (NTo-NFrom+1));
        end;

        if bLastNoEol then
          St.ActionDeleteFakeLineAndFinalEol;

        Inc(Caret.PosY);
        if Caret.EndY>=0 then
          Inc(Caret.EndY);

        //correct caret if out of file
        if Caret.PosY>=St.Count then
        begin
          Pnt:= GetEndOfFilePos;
          Caret.PosX:= Pnt.X;
          Caret.PosY:= Pnt.Y;
        end;
      end
      else
      //move lines up
      begin
        if NFrom<=0 then Break;
        bLastNoEol:= (NTo=NLastLine) and (St.LinesEnds[NTo]=TATLineEnds.None);

        if bLastNoEol then
          St.LinesEnds[NTo]:= St.Endings;

        {
        S:= St.Lines[NFrom-1];
        St.LineDelete(NFrom-1);
        St.LineInsert(NTo, S);
        }
        St.LineMove(NFrom-1, NTo);

        NBookmark:= St.Bookmarks.Find(NFrom-1);
        if NBookmark>=0 then
        begin
          BookmarkPtr:= St.Bookmarks.ItemPtr[NBookmark];
          BookmarkPtr^.Data.LineNum:= Min(St.Count-1, BookmarkPtr^.Data.LineNum + (NTo-NFrom+1));
        end;

        if bLastNoEol then
          St.ActionDeleteFakeLineAndFinalEol;

        Dec(Caret.PosY);
        if Caret.EndY>=0 then
          Dec(Caret.EndY);
      end;

      //make it like in Sublime
      for iLine:= IfThen(ADown, NFrom+1, NFrom) to IfThen(ADown, NTo, NTo-1) do
        St.LinesState[iLine]:= TATLineState.Changed;
    end;
  finally
    St.EndUndoGroup;
    St.EnabledBookmarksUpdate:= true;
  end;

  FWrapUpdateNeeded:= true;

  //overrides False which was set from AddUndoItem for Delete-action;
  //this is needed to keep the command time O(1) instead of O(lines_count)
  St.EnabledCachedWrapinfoUpdate:= true;

  Result:= [TATCommandResult.Text, TATCommandResult.CaretTop];
end;

function TATSynEdit.DoCommand_SelectWords: TATCommandResults;
var
  St: TATStrings;
  Item: TATCaretItem;
  i, NOffset1, NOffset2: integer;
  Str: atString;
begin
  St:= Strings;
  for i:= FCarets.Count-1 downto 0 do
  begin
    Item:= FCarets[i];
    if not St.IsIndexValid(Item.PosY) then Continue;

    Str:= St.Lines[Item.PosY];
    SFindWordBounds(Str, Item.PosX, NOffset1, NOffset2, FOptNonWordChars);
    if NOffset1<>NOffset2 then
    begin
      Item.EndY:= Item.PosY;
      Item.EndX:= NOffset1;
      Item.PosX:= NOffset2;
    end;
  end;

  Result:= [TATCommandResult.CaretAny];
end;

function TATSynEdit.DoCommand_SelectLines: TATCommandResults;
var
  Item: TATCaretItem;
  i: integer;
  Str: atString;
begin
  for i:= FCarets.Count-1 downto 0 do
  begin
    Item:= FCarets[i];
    if not Strings.IsIndexValid(Item.PosY) then Continue;

    Str:= Strings.Lines[Item.PosY];
    Item.EndY:= Item.PosY;
    Item.EndX:= 0;
    Item.PosX:= Length(Str);
  end;

  Result:= [TATCommandResult.CaretAny];
end;


