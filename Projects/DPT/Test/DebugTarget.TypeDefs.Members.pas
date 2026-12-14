unit DebugTarget.TypeDefs.Members;

// Third fixture unit for Test.DPT.Rsm.TypeDefs: forms inside a type
// definition that the two other units do not have (DPT.Rsm.Format.md,
// type definitions of a unit). Each of them first showed up in a large
// program; here it stands in a type whose name the tests know, so that a
// reader that does not understand the form loses the run of this unit.
//
// Shapes exercised:
//
//   * TTdmObject / TTdmObjectChild -- types declared with "object".
//   * ITdmDual -- an interface whose methods carry a dispid.
//   * ITdmEvents -- a dispinterface with methods and properties.
//   * TTdmAliased -- a class that lists an interface under another name
//     of it (ITdmAlias, IUnknown).
//   * TTdmAttributed -- members with one attribute, with two, with an
//     attribute whose constructor is inherited, and a method whose
//     parameters carry attributes; properties that read a field of a
//     field and an element of an array field.
//   * TTdmGeneric<T> / TTdmThunks<T> -- class variables of a generic
//     type, a nested type, and typed constants of a generic type: one
//     whose value depends on the type parameter, one that names
//     routines.
//   * TTdmDefaults .. TTdmDefaultsRef -- procedural types whose
//     parameters have default values of several kinds.
//   * TTdmAttrProc -- a procedural type whose parameters carry
//     attributes.
//   * TTdmProps -- array, indexed and published properties.
//   * TTdmVariantRec / TTdmMoney -- a record with a variant part, and one
//     with operators and a helper.
//   * TdmClosure -- an anonymous method that captures a variable declared
//     inside a block.
//   * TTdmLevel / TTdmLevelSub -- an enumeration stored in two bytes and a
//     subrange of it that fits one byte: the subrange has a definition of
//     its own, with its own size. TdmSubranges holds variables of both;
//     its breakpoint line carries the marker "// TD-BP: subranges".

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TTdmColor = (tdmRed, tdmGreen, tdmBlue);

  TTdmColors = set of TTdmColor;

  TTdmPair = record
    TdmX: Integer;
    TdmY: Integer;
  end;

  TTdmObject = object
    TdmA: Integer;
    TdmB: Integer;
    procedure TdmSet(AValue: Integer);
    function TdmSum: Integer;
  end;

  TTdmObjectChild = object(TTdmObject)
    TdmC: Integer;
    function TdmAll: Integer;
  end;

  ITdmBase = interface
    ['{A1B2C3D4-0001-4000-8000-000000000001}']
    function TdmValue: Integer;
  end;

  ITdmAlias = ITdmBase;

  ITdmDual = interface(IDispatch)
    ['{A1B2C3D4-0002-4000-8000-000000000002}']
    procedure TdmClick; dispid 7;
    function TdmGet: Integer; dispid 8;
    procedure TdmPlain;
  end;

  ITdmEvents = dispinterface
    ['{A1B2C3D4-0003-4000-8000-000000000003}']
    procedure TdmFire; dispid -600;
    function TdmAsk(AValue: Integer): Integer; dispid 12;
    property TdmCount: Integer dispid 3;
    property TdmName: WideString readonly dispid 4;
    property TdmSink: Integer writeonly dispid 5;
  end;

  TTdmAliased = class(TInterfacedObject, ITdmAlias, IUnknown)
  public
    function TdmValue: Integer;
  end;

  TdmMarkAttribute = class(TCustomAttribute)
  private
    FTdmValue: Integer;
  public
    constructor Create(AValue: Integer); overload;
    constructor Create(const AText: string); overload;
  end;

  TdmChildAttribute = class(TdmMarkAttribute);

  TdmFlagAttribute = class(TCustomAttribute);

  [TdmMark(1)]
  TTdmAttributed = class
  private
    [TdmMark(5)] [TdmFlag]
    FTdmTwo: Integer;
    [TdmMark('text')]
    FTdmText: Integer;
    [TdmChild(3)]
    FTdmChild: Integer;
    [Volatile]
    FTdmVolatile: Integer;
    FTdmArr : array[0..3] of Integer;
    FTdmPair: TTdmPair;
  public
    constructor Create(ASeed: Integer);
    function TdmCall([TdmMark(9)] AValue: Integer; [TdmFlag] const AText: string;
      [Ref] const ARef: Integer): Integer;
    [TdmMark(2)] [TdmMark('prop')]
    property TdmTwo: Integer read FTdmTwo write FTdmTwo;
    property TdmPathX: Integer read FTdmPair.TdmX write FTdmPair.TdmX;
    property TdmPathIdx: Integer read FTdmArr[2] write FTdmArr[2];
  end;

  TTdmGeneric<T> = class
  private class var
    FTdmShared : Integer;
    FTdmDefault: T;
  public type
    TTdmNode = record
      TdmValue: T;
      TdmNext : Pointer;
    end;
  private
    FTdmItem : T;
    FTdmNodes: TArray<TTdmNode>;
  public
    class constructor Create;
    constructor Create(const AItem: T);
    function TdmItem: T; inline;
    function TdmNodeCount: Integer;
    class property TdmShared: Integer read FTdmShared write FTdmShared;
  end;

function TdmNopFirst(AValue: Pointer): Integer;
function TdmNopSecond(AValue: Pointer): Integer;

type
  TTdmThunks<T> = record
  private
    class function TdmFirst(const AValue: T): Integer; static;
    class function TdmSecond(const AValue: T): Integer; static;
  public const
    TdmSizes: array[0..1] of Integer = (SizeOf(T), SizeOf(T) * 2);
    TdmTable: array[0..1] of Pointer = (@TdmNopFirst, @TdmNopSecond);
  public
    class var TdmCount: Integer;
    class function TdmSize(AIndex: Integer): Integer; static;
  end;

  TTdmDefaults = procedure(AValue: Integer = 5; const AText: string = 'abc'; AFlag: Boolean = True;
    AChar: Char = 'x'; AReal: Double = 1.5; AColor: TTdmColor = tdmGreen; APtr: Pointer = nil;
    ABig: Int64 = $123456789);

  TTdmDefaultsOfObject = function(const AAnsi: AnsiString = 'ansi'; const AWide: WideString = 'wide';
    const AShort: ShortString = 'short'; AColors: TTdmColors = [tdmRed]; AObj: TObject = nil): Integer of object;

  TTdmDefaultsRef = reference to procedure(AValue: Integer = 7; const AText: string = 'ref');

  TTdmIntFunc = reference to function: Integer;

  TTdmAttrProc = procedure([Ref] const AValue: Integer; [TdmFlag] AOther: Integer; [TdmMark(4)] AThird: Integer);

  {$M+}
  TTdmProps = class
  private
    FTdmItems : array[0..3] of Integer;
    FTdmStored: Integer;
    function GetTdmIndexed(const AIndex: Integer): Integer;
    function GetTdmItem(AIndex: Integer): Integer;
    function IsTdmStored: Boolean;
    procedure SetTdmItem(AIndex: Integer; AValue: Integer);
  public
    property TdmFirst: Integer index 0 read GetTdmIndexed;
    property TdmItems[AIndex: Integer]: Integer read GetTdmItem write SetTdmItem; default;
    property TdmSecond: Integer index 1 read GetTdmIndexed;
  published
    property TdmNoDefault: Integer read FTdmStored write FTdmStored nodefault;
    property TdmStored: Integer read FTdmStored write FTdmStored stored IsTdmStored default 5;
  end;
  {$M-}

  TTdmPropsHelper = class helper for TTdmProps
    function TdmHelp: Integer;
  end;

  TTdmVariantRec = packed record
    TdmKind: Byte;
    case Integer of
      0: (TdmInt: Integer);
      1: (TdmLo, TdmHi: Word);
      2: (TdmBytes: array[0..3] of Byte);
  end;

  TTdmMoney = record
    TdmCents: Int64;
    class operator Add(const ALeft, ARight: TTdmMoney): TTdmMoney;
    class operator Implicit(AValue: Integer): TTdmMoney;
  end;

  TTdmMoneyHelper = record helper for TTdmMoney
    function TdmEuros: Int64;
  end;

  TTdmLevel    = (tdmLow = 3, tdmMid = 40, tdmHigh = 300);
  TTdmLevelSub = tdmLow..tdmMid;

procedure TypeDefsMembersProbe;

implementation

var
  GTdmSink: Integer;

function TdmNopFirst(AValue: Pointer): Integer;
begin
  Result := Ord(AValue <> nil);
end;

function TdmNopSecond(AValue: Pointer): Integer;
begin
  Result := Ord(AValue = nil);
end;

{ TTdmObject }

procedure TTdmObject.TdmSet(AValue: Integer);
begin
  TdmA := AValue;
  TdmB := AValue + 1;
end;

function TTdmObject.TdmSum: Integer;
begin
  Result := TdmA + TdmB;
end;

{ TTdmObjectChild }

function TTdmObjectChild.TdmAll: Integer;
begin
  Result := TdmSum + TdmC;
end;

{ TTdmAliased }

function TTdmAliased.TdmValue: Integer;
begin
  Result := 11;
end;

{ TdmMarkAttribute }

constructor TdmMarkAttribute.Create(AValue: Integer);
begin
  inherited Create;
  FTdmValue := AValue;
end;

constructor TdmMarkAttribute.Create(const AText: string);
begin
  inherited Create;
  FTdmValue := Length(AText);
end;

{ TTdmAttributed }

constructor TTdmAttributed.Create(ASeed: Integer);
begin
  inherited Create;
  FTdmTwo := ASeed;
  FTdmText := ASeed + 1;
  FTdmChild := ASeed + 2;
  FTdmVolatile := ASeed + 3;
  FTdmArr[2] := ASeed + 4;
  FTdmPair.TdmX := ASeed + 5;
end;

function TTdmAttributed.TdmCall(AValue: Integer; const AText: string; [Ref] const ARef: Integer): Integer;
begin
  Result := AValue + Length(AText) + ARef + FTdmTwo + FTdmText + FTdmChild + FTdmVolatile + TdmPathX +
    TdmPathIdx;
end;

{ TTdmGeneric<T> }

class constructor TTdmGeneric<T>.Create;
begin
  FTdmShared := 3;
  FTdmDefault := Default(T);
end;

constructor TTdmGeneric<T>.Create(const AItem: T);
begin
  inherited Create;
  FTdmItem := AItem;
  SetLength(FTdmNodes, 2);
  FTdmNodes[0].TdmValue := AItem;
  FTdmNodes[1].TdmValue := FTdmDefault;
end;

function TTdmGeneric<T>.TdmItem: T;
begin
  Result := FTdmItem;
end;

function TTdmGeneric<T>.TdmNodeCount: Integer;
begin
  Result := Length(FTdmNodes);
end;

{ TTdmThunks<T> }

class function TTdmThunks<T>.TdmFirst(const AValue: T): Integer;
begin
  Result := SizeOf(AValue);
end;

class function TTdmThunks<T>.TdmSecond(const AValue: T): Integer;
begin
  Result := SizeOf(AValue) + 1;
end;

class function TTdmThunks<T>.TdmSize(AIndex: Integer): Integer;
begin
  Inc(TdmCount);
  Result := TdmSizes[AIndex];
  if TdmTable[AIndex] <> nil then
    Inc(Result, TdmFirst(Default(T)) + TdmSecond(Default(T)));
end;

{ TTdmProps }

function TTdmProps.GetTdmIndexed(const AIndex: Integer): Integer;
begin
  Result := FTdmItems[AIndex];
end;

function TTdmProps.GetTdmItem(AIndex: Integer): Integer;
begin
  Result := FTdmItems[AIndex];
end;

function TTdmProps.IsTdmStored: Boolean;
begin
  Result := FTdmStored <> 5;
end;

procedure TTdmProps.SetTdmItem(AIndex: Integer; AValue: Integer);
begin
  FTdmItems[AIndex] := AValue;
end;

{ TTdmPropsHelper }

function TTdmPropsHelper.TdmHelp: Integer;
begin
  Result := TdmFirst + TdmSecond + TdmStored;
end;

{ TTdmMoney }

class operator TTdmMoney.Add(const ALeft, ARight: TTdmMoney): TTdmMoney;
begin
  Result.TdmCents := ALeft.TdmCents + ARight.TdmCents;
end;

class operator TTdmMoney.Implicit(AValue: Integer): TTdmMoney;
begin
  Result.TdmCents := Int64(AValue) * 100;
end;

{ TTdmMoneyHelper }

function TTdmMoneyHelper.TdmEuros: Int64;
begin
  Result := TdmCents div 100;
end;

function TdmClosure(ASeed: Integer): Integer;
var
  LFunc : TTdmIntFunc;
  LOuter: Integer;
begin
  LOuter := ASeed;
  Result := 0;
  for var LIndex: Integer := 1 to 2 do
  begin
    var LInline: Integer := ASeed + LIndex;
    LFunc := function: Integer
      begin
        Result := LOuter + LInline;
      end;
    Inc(Result, LFunc());
  end;
end;

procedure TdmDefaults(AValue: Integer = 5; const AText: string = 'abc'; AFlag: Boolean = True;
  AChar: Char = 'x'; AReal: Double = 1.5; AColor: TTdmColor = tdmGreen; APtr: Pointer = nil;
  ABig: Int64 = $123456789);
begin
  Inc(GTdmSink, AValue + Length(AText) + Ord(AFlag) + Ord(AChar) + Trunc(AReal) + Ord(AColor) +
    Integer(ABig and $FF));
  if APtr <> nil then
    Inc(GTdmSink);
end;

procedure TdmSubranges(ALevel: TTdmLevel; ALevelSub: TTdmLevelSub);
var
  LTdmLevel   : TTdmLevel;
  LTdmLevelSub: TTdmLevelSub;
begin
  LTdmLevel := ALevel;
  LTdmLevelSub := ALevelSub;
  Inc(GTdmSink, Ord(LTdmLevel) + Ord(LTdmLevelSub));
  Writeln('TdmSubranges ', Ord(LTdmLevel), ' ', Ord(LTdmLevelSub)); Flush(Output); // TD-BP: subranges
end;

procedure TypeDefsMembersProbe;
var
  LAliased   : ITdmAlias;
  LAttributed: TTdmAttributed;
  LChild     : TTdmObjectChild;
  LDefaults  : TTdmDefaults;
  LInts      : TTdmGeneric<Integer>;
  LMoney     : TTdmMoney;
  LProps     : TTdmProps;
  LTexts     : TTdmGeneric<string>;
  LVariant   : TTdmVariantRec;
begin
  LChild.TdmSet(4);
  LChild.TdmC := 6;
  Inc(GTdmSink, LChild.TdmAll);
  LAliased := TTdmAliased.Create;
  Inc(GTdmSink, LAliased.TdmValue);
  LAttributed := TTdmAttributed.Create(20);
  try
    Inc(GTdmSink, LAttributed.TdmCall(1, 'ab', 3));
  finally
    LAttributed.Free;
  end;
  LInts := TTdmGeneric<Integer>.Create(8);
  LTexts := TTdmGeneric<string>.Create('text');
  try
    Inc(GTdmSink, LInts.TdmItem + LInts.TdmNodeCount + Length(LTexts.TdmItem) + TTdmGeneric<Integer>.TdmShared);
  finally
    LTexts.Free;
    LInts.Free;
  end;
  Inc(GTdmSink, TTdmThunks<Integer>.TdmSize(0) + TTdmThunks<Int64>.TdmSize(1));
  LDefaults := TdmDefaults;
  LDefaults();
  LProps := TTdmProps.Create;
  try
    LProps[0] := 2;
    LProps[1] := 3;
    LProps.TdmStored := 5;
    Inc(GTdmSink, LProps.TdmHelp);
  finally
    LProps.Free;
  end;
  LVariant.TdmKind := 1;
  LVariant.TdmInt := $00020001;
  Inc(GTdmSink, LVariant.TdmLo + LVariant.TdmHi);
  LMoney := 3;
  LMoney := LMoney + 4;
  Inc(GTdmSink, Integer(LMoney.TdmEuros));
  Inc(GTdmSink, TdmClosure(10));
  TdmSubranges(tdmHigh, tdmMid);
  Writeln('TdmDone ', GTdmSink); Flush(Output);
end;

end.
