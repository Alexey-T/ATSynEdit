unit Unit1;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, StdCtrls, ExtCtrls,
  ATSynEdit,
  ATSynEdit_Scrollbar;

type
  { TMyScrollbar }

  //example of custom editor scrollbar, it uses LCL TScrollBar.
  //TScrollBar has integer range, so big editor values are divided by FScale.
  TMyScrollbar = class(TATEditorScrollbarBase)
  private
    FBar: TScrollBar;
    FScale: Int64;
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

type
  { TForm1 }

  TForm1 = class(TForm)
    chkCustom: TCheckBox;
    Panel1: TPanel;
    procedure chkCustomChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    { private declarations }
    ed: TATSynEdit;
  public
    { public declarations }
  end;

var
  Form1: TForm1;

implementation

{$R *.lfm}

{ TMyScrollbar }

constructor TMyScrollbar.Create(AOwner: TComponent; AVertical: boolean);
begin
  inherited Create;
  FScale:= 1;
  FBar:= TScrollBar.Create(AOwner);
  FBar.TabStop:= false;
  if AVertical then
    FBar.Kind:= sbVertical
  else
    FBar.Kind:= sbHorizontal;
  FBar.OnChange:= @OnBarChanged;
end;

destructor TMyScrollbar.Destroy;
begin
  FreeAndNil(FBar);
  inherited;
end;

function TMyScrollbar.GetControl: TControl;
begin
  Result:= FBar;
end;

function TMyScrollbar.GetPosition: Int64;
begin
  Result:= Int64(FBar.Position)*FScale;
end;

procedure TMyScrollbar.Update(const AMax, ASmallChange, APageSize, APosition: Int64;
  AIndentCorner: boolean);
begin
  FScale:= AMax div High(Integer) + 1;
  FBar.SetParams(
    APosition div FScale,
    0,
    AMax div FScale,
    Max(1, APageSize div FScale)
    );
  FBar.SmallChange:= Min(High(TScrollBarInc), Max(1, ASmallChange div FScale));
  FBar.LargeChange:= Min(High(TScrollBarInc), Max(1, APageSize div FScale));
  if AIndentCorner then
    FBar.BorderSpacing.Right:= FBar.Height
  else
    FBar.BorderSpacing.Right:= 0;
end;

procedure TMyScrollbar.OnBarChanged(Sender: TObject);
begin
  DoChange;
end;

{ TForm1 }

procedure TForm1.FormCreate(Sender: TObject);
begin
  ed:= TATSynEdit.Create(Self);
  ed.Parent:= Self;
  ed.Font.Name:= 'Courier New';
  ed.Align:= alClient;
  ed.OptWrapMode:= TATEditorWrapMode.ModeOff;
  ed.OptScrollbarsNew:= true;
  ed.OptScrollStyleHorz:= TATEditorScrollbarStyle.Show;
end;

procedure TForm1.FormShow(Sender: TObject);
var
  fn: string;
begin
  fn:= ExtractFilePath(Application.ExeName)+'unit1.pas';
  if FileExists(fn) then
    ed.LoadFromFile(fn, []);
  ActiveControl:= ed;
end;

procedure TForm1.chkCustomChange(Sender: TObject);
begin
  if chkCustom.Checked then
  begin
    ed.ScrollbarImplVert:= TMyScrollbar.Create(ed, true);
    ed.ScrollbarImplHorz:= TMyScrollbar.Create(ed, false);
  end
  else
  begin
    //nil restores the default scrollbars
    ed.ScrollbarImplVert:= nil;
    ed.ScrollbarImplHorz:= nil;
  end;
end;

end.
