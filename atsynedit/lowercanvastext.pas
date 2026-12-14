{
Copyright (c) 2026 Alexey Torgashin (uvviewsoft.com)
License: MPL 2.0 or LGPL
}

unit LowerCanvasText;

{$mode objfpc}{$H+}

interface

type
  TLowerTextoutFlag = (
    Ascii, //text has only ASCII chars; allows faster string conversion on non-Windows
    Ligatures, //allow font ligatures (used on Windows only)
    Proportional //font is proportional; used only with Dx offsets: each char is painted separately at its X
    );
  TLowerTextoutFlags = set of TLowerTextoutFlag;

type
  TLowerTextoutItem = record
    X, Y: integer;
    Text: UnicodeString;
    Flags: TLowerTextoutFlags;
  end;
  PLowerTextoutItem = ^TLowerTextoutItem;

  TLowerTextoutItems = array of TLowerTextoutItem;

implementation

end.
