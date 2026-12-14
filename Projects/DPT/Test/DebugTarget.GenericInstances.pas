unit DebugTarget.GenericInstances;

// Fixture unit for Test.DPT.Rsm.GenericInstances: generic types and what
// becomes of them when they are instantiated. An instance is a type of
// the unit that instantiates it, with a type number of its own, a name of
// the form "{Unit of the generic type}Name<Arguments>" and a definition
// that lists its fields with the offsets this instance has.
//
// Declared here:
//
//   * TGiBox<T> -- a generic class whose field of the type parameter
//     stands in front of two further fields. Their offsets therefore
//     differ from instance to instance: FGiColor follows a Byte in
//     TGiBox<Byte>, a record of eight bytes in TGiBox<TGiPoint> and an
//     Int64 in TGiBox<Int64>. A reader that takes the layout of one
//     instance for another reads wrong values.
//   * TGiBox<T>.TGiSlot -- a nested record with a field of the type
//     parameter; every instance of the class has an instance of it.
//   * TGiPair<K, V> -- a generic record with two type parameters and a
//     class function. The instance over Byte and Int64 is named in
//     declarations only; the instance over two Words is named in a
//     statement, which calls the class function.
//   * TGiBare<T> -- a generic record without any routine.
//   * TGiPadded -- a plain record whose narrow fields stand in front of
//     alignment padding, two of them signed. The distance to the next
//     field overstates their width.
//   * TGiHolder -- a class whose fields are instances.
//   * TGiPoint has an operator: the name of an operator routine starts
//     with an ampersand, that of a routine of an instance with the unit of
//     its generic type in braces.
//   * GenericInstancesProbe -- the routine DebugTarget.dpr calls. Its
//     argument is the seed every value the tests expect follows from.
//
// Breakpoint lines carry a trailing "// GI-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  System.Generics.Collections;

type
  TGiPoint = record
    GiX: Integer;
    GiY: Integer;
    class operator Add(const ALeft, ARight: TGiPoint): TGiPoint;
  end;

  TGiColor = (gicRed, gicGreen, gicBlue);

  TGiBox<T> = class
  public type
    TGiSlot = record
      GiTag : Integer;
      GiItem: T;
    end;
  public
    FGiCount: Integer;
    FGiValue: T;
    FGiColor: TGiColor;
    FGiSlot : TGiSlot;
    constructor Create(const AValue: T; ACount: Integer; AColor: TGiColor);
    function GiCount: Integer;
  end;

  TGiPair<K, V> = record
    GiKey  : K;
    GiValue: V;
    GiStamp: Integer;
    class function GiMake(const AKey: K; const AValue: V; AStamp: Integer): TGiPair<K, V>; static;
  end;

  TGiBare<T> = record
    GiPad : Byte;
    GiOnly: T;
  end;

  TGiSameName<T> = record
    GiFirstA: Integer;
    GiFirstB: T;
  end;

  TGiPadded = record
    GiByte : Byte;
    GiWide : Int64;
    GiShort: ShortInt;
    GiLong : Integer;
    GiSmall: SmallInt;
    GiLast : Int64;
  end;

  TGiHolder = class
  public
    FGiBytes : TGiBox<Byte>;
    FGiPoints: TGiBox<TGiPoint>;
    FGiPair  : TGiPair<Byte, Int64>;
    FGiList  : TList<Integer>;
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function GiSum: Integer;
  end;

procedure GenericInstancesProbe(ASeed: Integer);

implementation

var
  GGiSink: Integer;

{ TGiPoint }

class operator TGiPoint.Add(const ALeft, ARight: TGiPoint): TGiPoint;
var
  LGiSum: Integer;
begin
  LGiSum := ALeft.GiX + ARight.GiX;
  Result.GiX := LGiSum; // GI-BP: operator
  Result.GiY := ALeft.GiY + ARight.GiY;
end;

{ TGiBox<T> }

constructor TGiBox<T>.Create(const AValue: T; ACount: Integer; AColor: TGiColor);
begin
  inherited Create;
  FGiCount := ACount;
  FGiValue := AValue;
  FGiColor := AColor;
  FGiSlot.GiTag := ACount + 100;
  FGiSlot.GiItem := AValue;
end;

function TGiBox<T>.GiCount: Integer;
begin
  Result := FGiCount; // GI-BP: method
end;

{ TGiPair<K, V> }

class function TGiPair<K, V>.GiMake(const AKey: K; const AValue: V; AStamp: Integer): TGiPair<K, V>;
begin
  Result.GiKey := AKey;
  Result.GiValue := AValue;
  Result.GiStamp := AStamp;
end;

{ TGiHolder }

constructor TGiHolder.Create(ASeed: Integer);
var
  LPoint: TGiPoint;
begin
  inherited Create;
  LPoint.GiX := ASeed + 21;
  LPoint.GiY := ASeed + 22;
  FGiBytes := TGiBox<Byte>.Create(Byte(ASeed + 23), ASeed + 24, gicBlue);
  FGiPoints := TGiBox<TGiPoint>.Create(LPoint, ASeed + 25, gicGreen);
  FGiPair.GiKey := Byte(ASeed + 26);
  FGiPair.GiValue := Int64(ASeed) + 27;
  FGiPair.GiStamp := ASeed + 28;
  FGiList := TList<Integer>.Create;
  FGiList.Add(ASeed + 29);
  FGiList.Add(ASeed + 30);
end;

destructor TGiHolder.Destroy;
begin
  FGiList.Free;
  FGiPoints.Free;
  FGiBytes.Free;
  inherited;
end;

function TGiHolder.GiSum: Integer;
begin
  Result := FGiBytes.FGiCount + FGiPoints.FGiCount + FGiPair.GiStamp + FGiList.Count; // GI-BP: fields
end;

procedure GiLocals(ASeed: Integer);
var
  LGiBare  : TGiBare<Word>;
  LGiBytes : TGiBox<Byte>;
  LGiList  : TList<Integer>;
  LGiLongs : TGiBox<Int64>;
  LGiPadded: TGiPadded;
  LGiPair  : TGiPair<Byte, Int64>;
  LGiPoint : TGiPoint;
  LGiPoints: TGiBox<TGiPoint>;
  LGiSame  : TGiSameName<Byte>;
begin
  LGiPoint.GiX := ASeed + 1;
  LGiPoint.GiY := ASeed + 2;
  LGiBytes := TGiBox<Byte>.Create(Byte(ASeed + 3), ASeed + 4, gicGreen);
  LGiPoints := TGiBox<TGiPoint>.Create(LGiPoint, ASeed + 5, gicBlue);
  LGiLongs := TGiBox<Int64>.Create(Int64(ASeed) + 6, ASeed + 7, gicGreen);
  LGiList := TList<Integer>.Create;
  try
    LGiPair.GiKey := Byte(ASeed + 8);
    LGiPair.GiValue := Int64(ASeed) + 9;
    LGiPair.GiStamp := ASeed + 10;
    LGiList.Add(ASeed + 11);
    LGiList.Add(ASeed + 12);
    LGiList.Add(ASeed + 13);
    LGiBare.GiPad := Byte(ASeed + 14);
    LGiBare.GiOnly := Word(ASeed + 15);
    Inc(GGiSink, LGiBare.GiPad + LGiBare.GiOnly);
    LGiSame.GiFirstA := ASeed + 16;
    LGiSame.GiFirstB := Byte(ASeed + 17);
    Inc(GGiSink, LGiSame.GiFirstA + LGiSame.GiFirstB);
    LGiPadded.GiByte := Byte(ASeed + 31);
    LGiPadded.GiWide := -1;
    LGiPadded.GiShort := ShortInt(-ASeed - 32);
    LGiPadded.GiLong := -1;
    LGiPadded.GiSmall := SmallInt(-ASeed - 33);
    LGiPadded.GiLast := -1;
    Inc(GGiSink, LGiPadded.GiByte + LGiPadded.GiShort + LGiPadded.GiSmall);
    Inc(GGiSink, LGiBytes.FGiCount + LGiPoints.FGiCount + LGiPair.GiStamp + LGiList.Count); // GI-BP: locals
    Inc(GGiSink, Integer(LGiLongs.FGiValue));
    Inc(GGiSink, TGiPair<Word, Word>.GiMake(Word(ASeed), Word(ASeed + 1), ASeed + 2).GiStamp);
  finally
    LGiList.Free;
    LGiLongs.Free;
    LGiPoints.Free;
    LGiBytes.Free;
  end;
end;

procedure GiMethods(ASeed: Integer);
var
  LGiBytes : TGiBox<Byte>;
  LGiPoint : TGiPoint;
  LGiPoints: TGiBox<TGiPoint>;
begin
  LGiPoint.GiX := ASeed + 41;
  LGiPoint.GiY := ASeed + 42;
  LGiBytes := TGiBox<Byte>.Create(Byte(ASeed + 43), ASeed + 44, gicGreen);
  LGiPoints := TGiBox<TGiPoint>.Create(LGiPoint, ASeed + 45, gicBlue);
  try
    // The breakpoint in TGiBox<T>.GiCount is hit twice, in this order.
    Inc(GGiSink, LGiBytes.GiCount);
    Inc(GGiSink, LGiPoints.GiCount);
    LGiPoint := LGiPoint + LGiPoint;
    Inc(GGiSink, LGiPoint.GiX);
  finally
    LGiPoints.Free;
    LGiBytes.Free;
  end;
end;

procedure GenericInstancesProbe(ASeed: Integer);
var
  LGiHolder: TGiHolder;
begin
  GiLocals(ASeed);
  LGiHolder := TGiHolder.Create(ASeed);
  try
    Inc(GGiSink, LGiHolder.GiSum);
  finally
    LGiHolder.Free;
  end;
  GiMethods(ASeed);
  if GGiSink = -1 then
    Writeln('GiNever');
  Writeln('GiDone');
end;

end.
