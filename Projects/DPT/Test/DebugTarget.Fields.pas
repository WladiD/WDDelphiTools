unit DebugTarget.Fields;

// Fixture unit for Test.DPT.Rsm.Fields: the fields of a class, a record
// or an old-style object, which the reader takes from the definition of
// the type. Every type here has one field per line, so that the test can
// read what must be listed from this source.
//
// Declared here:
//
//   * TFdCell, TFdCellRef -- a record and a pointer to it whose name is
//     no "P" in front of the name of the record.
//   * TFdVariant -- a record with a variant part: two fields at one
//     offset.
//   * TFdGuarded -- a record with private fields and methods.
//   * TFdOld -- an old-style object.
//   * TFdEmptyFirst, EFdPlain, TFdEmptyAfter -- classes without a field
//     of their own, in front of and behind TFdUser, which uses the
//     instance TFdBox<Integer> of DebugTarget.Fields.Other. No field of
//     another class may be listed for them.
//   * TFdAfter -- a class behind them whose field FFdValue has the name
//     of a field of TFdBox<T>, at another offset.
//   * TFdBig -- two fields behind an array of 70,000 bytes: their offset
//     does not fit in two bytes.
//   * TFdShapes -- fields of many kinds, in every visibility, a class
//     variable among them; its parent TFdBase is declared in the other
//     unit.
//   * TFdOuter, TFdOuter.TFdInner -- a class declared inside a class.
//   * TFdPair<K, V> -- a generic class of this unit.
//   * TFdNoRtti -- a class whose fields are in no runtime type
//     information ($RTTI EXPLICIT FIELDS([])).
//   * FieldsProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// FD-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses
  System.Classes,
  System.SysUtils,
  DebugTarget.Fields.Other;

type
  TFdCell = record
    FdCellA: Integer;
    FdCellB: Integer;
  end;
  TFdCellRef = ^TFdCell;

  TFdVariant = record
    FdVTag: Byte;
    case Integer of
      0: (FdVInt: Integer);
      1: (FdVWord: Word);
  end;

  TFdGuarded = record
  private
    FFdGuardA: Integer;
    FFdGuardB: Int64;
  public
    FdGuardOpen: Word;
    procedure Init(ASeed: Integer);
    function FdGuardSum(AAdd: Integer): Integer;
  end;

  TFdOld = object
    FdOldA: Integer;
    FdOldB: Byte;
    procedure Init(ASeed: Integer);
  end;

  TFdEmptyFirst = class
  public
    function FdEmptySum(AAdd: Integer): Integer;
  end;

  TFdUser = class
  private
    FFdUserBox: TFdBox<Integer>;
    FFdUserInt: Integer;
  public
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function FdUserSum(AAdd: Integer): Integer;
  end;

  EFdPlain = class(Exception)
  end;

  TFdEmptyAfter = class(TFdEmptyFirst)
  public
    function FdEmptyMore(AAdd: Integer): Integer;
  end;

  TFdAfter = class
  private
    FFdPadA: Integer;
    FFdPadB: Integer;
    FFdValue: Integer;
  public
    constructor Create(ASeed: Integer);
    function FdAfterSum(AAdd: Integer): Integer;
  end;

  TFdBig = class
  private
    FFdBigHead: Integer;
    FFdBigBlock: array[0..69999] of Byte;
    FFdBigTail: Integer;
    FFdBigLast: Word;
  public
    constructor Create(ASeed: Integer);
    function FdBigSum(AAdd: Integer): Integer;
  end;

  TFdShapes = class(TFdBase)
  strict private
    FFdInt: Integer;
    FFdText: string;
  private
    FFdColor: TFdColor;
    FFdColors: TFdColors;
    FFdRec: TFdOtherRec;
    FFdRef: TFdCellRef;
    FFdList: TArray<Integer>;
    FFdBox: TFdBox<string>;
    FFdIntf: IInterface;
    FFdEvent: TNotifyEvent;
    FFdVariant: TFdVariant;
    FFdCell: TFdCell;
    class var FFdShared: Integer;
  protected
    FFdProt: Byte;
  public
    FdPublic: Int64;
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function FdShapesSum(AAdd: Integer): Integer;
  end;

  TFdOuter = class
  public type
    TFdInner = class
    private
      FFdInnerPad: Integer;
      FFdInnerInt: Integer;
    end;
  private
    FFdInner: TFdInner;
    FFdOuterInt: Integer;
  public
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
  end;

  TFdPair<K, V> = class
  private
    FFdKey: K;
    FFdVal: V;
    FFdCount: Integer;
  public
    constructor Create(const AKey: K; const AVal: V; ACount: Integer);
  end;

  {$RTTI EXPLICIT FIELDS([])}
  TFdNoRtti = class
  private
    FFdQuietA: Integer;
    FFdQuietB: string;
  public
    constructor Create(ASeed: Integer);
    function FdQuietSum(AAdd: Integer): Integer;
  end;
  {$RTTI EXPLICIT FIELDS([vcPrivate, vcProtected, vcPublic, vcPublished])}

procedure FieldsProbe(ASeed: Integer);

implementation

var
  GFdSink: Integer;

procedure TFdGuarded.Init(ASeed: Integer);
begin
  FFdGuardA := ASeed + 1;
  FFdGuardB := Int64(ASeed) + 2;
  FdGuardOpen := Word(ASeed + 3);
end;

function TFdGuarded.FdGuardSum(AAdd: Integer): Integer;
begin
  Result := FFdGuardA + Integer(FFdGuardB) + FdGuardOpen + AAdd;
end;

procedure TFdOld.Init(ASeed: Integer);
begin
  FdOldA := ASeed + 1;
  FdOldB := Byte(ASeed + 2);
end;

function TFdEmptyFirst.FdEmptySum(AAdd: Integer): Integer;
begin
  Result := AAdd + 1;
end;

constructor TFdUser.Create(ASeed: Integer);
begin
  inherited Create;
  FFdUserBox := TFdBox<Integer>.Create(ASeed + 10, ASeed + 12);
  FFdUserInt := ASeed + 1;
end;

destructor TFdUser.Destroy;
begin
  FFdUserBox.Free;
  inherited Destroy;
end;

function TFdUser.FdUserSum(AAdd: Integer): Integer;
begin
  Result := FFdUserInt + FFdUserBox.FdBoxSum(AAdd);
end;

function TFdEmptyAfter.FdEmptyMore(AAdd: Integer): Integer;
begin
  Result := FdEmptySum(AAdd) + 1; // FD-BP: empty
end;

constructor TFdAfter.Create(ASeed: Integer);
begin
  inherited Create;
  FFdPadA := ASeed + 1;
  FFdPadB := ASeed + 2;
  FFdValue := ASeed + 3;
end;

function TFdAfter.FdAfterSum(AAdd: Integer): Integer;
begin
  Result := FFdPadA + FFdPadB + FFdValue + AAdd; // FD-BP: after
end;

constructor TFdBig.Create(ASeed: Integer);
begin
  inherited Create;
  FFdBigHead := ASeed + 1;
  FFdBigBlock[69999] := Byte(ASeed + 2);
  FFdBigTail := ASeed + 3;
  FFdBigLast := Word(ASeed + 4);
end;

function TFdBig.FdBigSum(AAdd: Integer): Integer;
begin
  Result := FFdBigHead + FFdBigBlock[69999] + FFdBigTail + FFdBigLast + AAdd; // FD-BP: big
end;

constructor TFdShapes.Create(ASeed: Integer);
begin
  inherited Create(ASeed + 50);
  FFdInt := ASeed + 1;
  FFdText := 'shapes' + IntToStr(ASeed + 2);
  FFdColor := fdBlue;
  FFdColors := [fdRed, fdBlue];
  FFdRec.FdOrA := ASeed + 3;
  FFdRec.FdOrB := Word(ASeed + 4);
  FFdCell.FdCellA := ASeed + 5;
  FFdCell.FdCellB := ASeed + 6;
  FFdRef := @FFdCell;
  FFdList := [ASeed + 7, ASeed + 8];
  FFdBox := TFdBox<string>.Create(ASeed + 20, 'box' + IntToStr(ASeed + 22));
  FFdVariant.FdVTag := 1;
  FFdVariant.FdVInt := ASeed + 9;
  FFdProt := Byte(ASeed + 10);
  FdPublic := Int64(ASeed) + 11;
  FFdShared := ASeed + 12;
end;

destructor TFdShapes.Destroy;
begin
  FFdBox.Free;
  inherited Destroy;
end;

function TFdShapes.FdShapesSum(AAdd: Integer): Integer;
begin
  Result := FFdInt + Length(FFdText) + Ord(FFdColor) + FFdRec.FdOrA + FFdRec.FdOrB + FFdRef^.FdCellB;
  Inc(Result, Length(FFdList) + FFdBox.FdBoxSum(1) + FFdVariant.FdVInt + FFdCell.FdCellA + FFdProt);
  if Assigned(FFdEvent) or (FFdIntf <> nil) or (fdGreen in FFdColors) then
    Inc(Result);
  Inc(Result, Integer(FdPublic) + FFdShared + FFdBaseB + AAdd); // FD-BP: shapes
end;

constructor TFdOuter.Create(ASeed: Integer);
begin
  inherited Create;
  FFdInner := TFdInner.Create;
  FFdInner.FFdInnerPad := ASeed + 1;
  FFdInner.FFdInnerInt := ASeed + 2;
  FFdOuterInt := ASeed + 3;
end;

destructor TFdOuter.Destroy;
begin
  FFdInner.Free;
  inherited Destroy;
end;

constructor TFdPair<K, V>.Create(const AKey: K; const AVal: V; ACount: Integer);
begin
  inherited Create;
  FFdKey := AKey;
  FFdVal := AVal;
  FFdCount := ACount;
end;

constructor TFdNoRtti.Create(ASeed: Integer);
begin
  inherited Create;
  FFdQuietA := ASeed + 1;
  FFdQuietB := 'quiet' + IntToStr(ASeed + 2);
end;

function TFdNoRtti.FdQuietSum(AAdd: Integer): Integer;
begin
  Result := FFdQuietA + Length(FFdQuietB) + AAdd; // FD-BP: quiet
end;

procedure FieldsProbe(ASeed: Integer);
var
  LFdAfter : TFdAfter;
  LFdBig   : TFdBig;
  LFdEmpty : TFdEmptyAfter;
  LFdGuard : TFdGuarded;
  LFdOld   : TFdOld;
  LFdOuter : TFdOuter;
  LFdPair  : TFdPair<Word, string>;
  LFdPlain : EFdPlain;
  LFdQuiet : TFdNoRtti;
  LFdShapes: TFdShapes;
  LFdUser  : TFdUser;
begin
  LFdGuard.Init(ASeed + 100);
  LFdOld.Init(ASeed + 110);
  LFdAfter := TFdAfter.Create(ASeed + 120);
  LFdBig := TFdBig.Create(ASeed + 130);
  LFdEmpty := TFdEmptyAfter.Create;
  LFdOuter := TFdOuter.Create(ASeed + 140);
  LFdPair := TFdPair<Word, string>.Create(Word(ASeed + 150), 'pair' + IntToStr(ASeed + 151), ASeed + 152);
  LFdPlain := EFdPlain.Create('plain');
  LFdQuiet := TFdNoRtti.Create(ASeed + 160);
  LFdShapes := TFdShapes.Create(ASeed + 170);
  LFdUser := TFdUser.Create(ASeed + 200);
  try
    Inc(GFdSink, LFdEmpty.FdEmptyMore(ASeed + 1));
    Inc(GFdSink, LFdAfter.FdAfterSum(ASeed + 2));
    Inc(GFdSink, LFdBig.FdBigSum(ASeed + 3));
    Inc(GFdSink, LFdShapes.FdShapesSum(ASeed + 4));
    Inc(GFdSink, LFdQuiet.FdQuietSum(ASeed + 5));
    Inc(GFdSink, LFdUser.FdUserSum(ASeed + 6) + LFdGuard.FdGuardSum(1) + LFdOld.FdOldA + LFdOld.FdOldB);
    Inc(GFdSink, LFdOuter.FFdOuterInt + LFdPair.FFdCount + Length(LFdPlain.Message)); // FD-BP: locals
  finally
    LFdUser.Free;
    LFdShapes.Free;
    LFdQuiet.Free;
    LFdPlain.Free;
    LFdPair.Free;
    LFdOuter.Free;
    LFdEmpty.Free;
    LFdBig.Free;
    LFdAfter.Free;
  end;
  if GFdSink = -1 then
    Writeln('fields ', GFdSink);
end;

end.
