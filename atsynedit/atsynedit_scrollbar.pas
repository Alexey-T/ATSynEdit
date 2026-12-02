{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}
unit ATSynEdit_Scrollbar;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Controls, Forms,
  ATScrollBar;

type
  { TATEditorScrollbarBase }

  //base class for editor scrollbars, which are used when OptScrollbarsNew=true.
  //child class wraps some scrollbar control, it must create and free that control.
  //editor sets control's Parent, Align, Cursor, Visible.
  TATEditorScrollbarBase = class
  private
    FOnChange: TNotifyEvent;
  protected
    function GetControl: TControl; virtual; abstract;
    function GetPosition: Int64; virtual; abstract;
    procedure DoChange;
    //child class must call it, when user changes the position in the control
  public
    procedure Update(const AMax, ASmallChange, APageSize, APosition: Int64;
      AIndentCorner: boolean); virtual; abstract;
    //called on editor repaint, when the control is visible.
    //minimal position is 0. values are in pixels, they can be bigger than MaxInt.
    //AIndentCorner: used only for horizontal bar, it's True when vertical bar
    //is visible, so the bar should leave the square at its right edge.

    property Control: TControl read GetControl;
    property Position: Int64 read GetPosition;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  { TATEditorScrollbar }

  //default editor scrollbar, it uses TATScrollbar
  TATEditorScrollbar = class(TATEditorScrollbarBase)
  private
    FBar: TATScrollbar;
    procedure OnBarChanged(Sender: TObject);
  protected
    function GetControl: TControl; override;
    function GetPosition: Int64; override;
  public
    constructor Create(AOwner: TComponent; AVertical: boolean);
    destructor Destroy; override;
    procedure Update(const AMax, ASmallChange, APageSize, APosition: Int64;
      AIndentCorner: boolean); override;
  end;

implementation

{ TATEditorScrollbarBase }

procedure TATEditorScrollbarBase.DoChange;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

{ TATEditorScrollbar }

constructor TATEditorScrollbar.Create(AOwner: TComponent; AVertical: boolean);
begin
  inherited Create;
  FBar:= TATScrollbar.Create(AOwner);
  if AVertical then
  begin
    FBar.Kind:= sbVertical;
    FBar.Width:= ATScrollbarTheme.InitialSize;
  end
  else
  begin
    FBar.Kind:= sbHorizontal;
    FBar.Height:= ATScrollbarTheme.InitialSize;
    FBar.IndentCorner:= 100;
  end;
  FBar.Update;
  FBar.OnChange:= @OnBarChanged;
end;

destructor TATEditorScrollbar.Destroy;
begin
  FreeAndNil(FBar);
  inherited;
end;

function TATEditorScrollbar.GetControl: TControl;
begin
  Result:= FBar;
end;

function TATEditorScrollbar.GetPosition: Int64;
begin
  Result:= FBar.Position;
end;

procedure TATEditorScrollbar.Update(const AMax, ASmallChange, APageSize, APosition: Int64;
  AIndentCorner: boolean);
begin
  FBar.Min:= 0;
  FBar.Max:= AMax;
  FBar.SmallChange:= ASmallChange;
  FBar.PageSize:= APageSize;
  FBar.Position:= APosition;
  if FBar.Kind=sbHorizontal then
    FBar.IndentCorner:= IfThen(AIndentCorner, 100, 0);
end;

procedure TATEditorScrollbar.OnBarChanged(Sender: TObject);
begin
  DoChange;
end;

end.
