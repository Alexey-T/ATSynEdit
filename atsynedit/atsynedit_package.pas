{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit atsynedit_package;

{$warn 5023 off : no warning about unused units}
interface

uses
  ATSynEdit_Register, ATStringProc, ATStringProc_Arrays, 
  ATStringProc_TextBuffer, ATStringProc_WordJump, ATStringProc_HtmlColor, 
  ATStringProc_Separator, ATStringProc_UTF8Detect, ATStringProc_UTF8Decode, 
  ATStrings, ATStrings_Undo, ATSynEdit, ATSynEdit_Adapters, 
  ATSynEdit_CanvasProc, ATSynEdit_Carets, ATSynEdit_Commands, ATSynEdit_Edits, 
  ATSynEdit_Gutter, ATSynEdit_Keymap, ATSynEdit_Keymap_Init, ATSynEdit_Ranges, 
  ATSynEdit_WrapInfo, ATSynEdit_Finder, ATSynEdit_Colors, 
  ATSynEdit_Export_HTML, ATSynEdit_Markers, atsynedit_regexpr, 
  ATSynEdit_Adapter_Cache, ATSynEdit_Gaps, ATSynEdit_DimRanges, 
  ATSynEdit_Bookmarks, ATSynEdit_Gutter_Decor, ATSynEdit_fgl, 
  ATSynEdit_Micromap, atsynedit_unicodedata, ATSynEdit_LinkCache, 
  ATSynEdit_CharSizeArray, ATSynEdit_LineParts, ATSynEdit_Globals, 
  ATSynEdit_ClipRecents, ATSynEdit_Scrollbar, ATSynEdit_TabHelper, 
  LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('ATSynEdit_Register', @ATSynEdit_Register.Register);
end;

initialization
  RegisterPackage('atsynedit_package', @Register);
end.
