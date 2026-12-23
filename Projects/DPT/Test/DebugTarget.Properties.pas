unit DebugTarget.Properties;

// Fixture for Test.DPT.Rsm.Properties: the properties a class, a record
// and a generic class declare, read from their type definitions.
//
// Declared here:
//
//   * TPrHost -- a descendant of TPrBase of DebugTarget.Properties.Other.
//     Its private and protected properties are in no runtime type
//     information; they read a field, a field of a record field, an
//     element of an array field, a field, a getter and a virtual getter
//     of the parent (which TPrHost does not override), a getter, a
//     virtual getter, and they have the types Integer, Byte,
//     string, an enumeration, a record and a class. PrSecond passes an
//     index to its getter, PrItems is the default array property,
//     PrNamed another array property, PrWriteOnly has no read part and
//     PrBaseHidden is the parent's property declared again as public.
//     PrOnEvent has a procedural type, PrPtr is a pointer to a record,
//     PrWide and PrGetPoint have getters
//     whose result does not come back in a register (PrWide: of a 32-bit
//     program), PrClassPlain and PrClassCalc are class properties.
//   * TPrChild -- a descendant of TPrHost that declares PrPrivateCalc
//     again, read from a field of its own, and three properties that
//     read a field, a getter and a virtual getter of TPrHost. It
//     overrides the virtual getter of TPrBase that a property of TPrHost
//     reads, and ToString, which PrObjText of TPrHost reads: a virtual
//     method of TObject, in a slot before the first one of the table.
//   * TPrGrand -- a descendant of TPrHost with a property that reads the
//     virtual getter of TPrBase, as a property of TPrHost does: both
//     definitions have a member without a name for it.
//   * TPrOld -- an old-style object with a property.
//   * TPrTwin -- has the name of a class of DebugTarget.Properties.Other
//     (see there).
//   * TPrGen<T> -- a generic class with a protected property of the type
//     parameter.
//   * TPrGenBase<T>, TPrGenChild -- a class whose parent is an instance
//     of a generic class of this unit; its properties read a field, a
//     field of the type argument, a getter and a virtual getter of that
//     parent. They are protected, so that no runtime type information
//     describes them.
//   * TPrGenNear<T>, TPrFarChild -- the same with TPrGenFar<T> of
//     DebugTarget.Properties.Other as the generic class, two steps up:
//     the parent of TPrFarChild is an instance of TPrGenNear<T>, a
//     descendant of TPrGenFar<T>. (With that descendant in the other unit
//     as well, or with a second generic class of the other unit between
//     the two, the compiler fails with the internal error F2084 on the
//     property that reads the getter.)
//   * TPrHostAlias -- a second name of TPrHost, declared in front of the
//     class behind a forward declaration. The unit's type table has an
//     entry for each name under one number, the alias first; a local of
//     PropertiesProbe is declared with it.
//   * TPrRec -- a record with a private and two public properties.
//   * A local of PropertiesProbe is an instance of the generic record
//     TPrGenRecFar<T> of DebugTarget.Properties.Other.
//   * TPrQuiet -- a class compiled without runtime type information for
//     properties: its public properties are in its definition alone.
//   * PropertiesProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// PR-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.Properties.Other;

type
  TPrHost = class;
  TPrHostAlias = TPrHost;

  TPrColor = (prRed, prGreen, prBlue);

  TPrPoint = record
    PrX: Integer;
    PrY: Integer;
  end;

  PPrPoint = ^TPrPoint;

  TPrEvent = procedure(ASender: TObject) of object;

  TPrOld = object
  private
    FPrOldPad: Integer;
    FPrOldInt: Integer;
  public
    property PrOldInt: Integer read FPrOldInt;
  end;

  TPrRec = record
  private
    FPrRecPad: Integer;
    FPrRecInt: Integer;
    function GetPrRecCalc: Integer;
    property PrRecHidden: Integer read FPrRecInt;
  public
    function PrRecSum(AAdd: Integer): Integer;
    property PrRecPlain: Integer read FPrRecPad;
    property PrRecCalc: Integer read GetPrRecCalc;
  end;

  TPrHost = class(TPrBase)
  private
    FPrInt  : Integer;
    FPrText : string;
    FPrColor: TPrColor;
    FPrPoint: TPrPoint;
    FPrNext : TPrHost;
    FPrArr  : array[0..3] of Integer;
    FPrByte : Byte;
    FPrOnEvent: TPrEvent;
    FPrPtr  : PPrPoint;
    class var FPrClassVar: Integer;
    class function GetPrClassCalc: Integer; static;
    function GetPrWide: Int64;
    function GetPrPoint: TPrPoint;
    function GetPrCalc: Integer;
    function GetPrText: string;
    function GetPrVirt: Integer; virtual;
    function GetPrColor: TPrColor;
    function GetPrNext: TPrHost;
    function GetPrIndexed(AIndex: Integer): Integer;
    function GetPrItem(AIndex: Integer): Integer;
    property PrPrivate: Integer read FPrInt;
    property PrPrivateCalc: Integer read GetPrCalc;
  protected
    function GetPrBaseVirt: Integer; override;
    property PrText: string read FPrText;
    property PrGetText: string read GetPrText;
    property PrVirt: Integer read GetPrVirt;
    property PrColor: TPrColor read FPrColor;
    property PrGetColor: TPrColor read GetPrColor;
    property PrNext: TPrHost read FPrNext;
    property PrGetNext: TPrHost read GetPrNext;
    property PrPoint: TPrPoint read FPrPoint;
    property PrByte: Byte read FPrByte;
    property PrPathY: Integer read FPrPoint.PrY;
    property PrPathIdx: Integer read FPrArr[2];
    property PrInherited: Integer read FPrShared;
    property PrInheritedCalc: Integer read GetPrBaseCalc;
    property PrInheritedVirt: Integer read GetPrBaseOnly;
    property PrSecond: Integer index 1 read GetPrIndexed;
    property PrItems[AIndex: Integer]: Integer read GetPrItem; default;
    property PrNamed[AIndex: Integer]: Integer read GetPrItem;
    property PrObjText: string read ToString;
    property PrOnEvent: TPrEvent read FPrOnEvent;
    property PrPtr: PPrPoint read FPrPtr;
    property PrWide: Int64 read GetPrWide;
    property PrGetPoint: TPrPoint read GetPrPoint;
    class property PrClassPlain: Integer read FPrClassVar;
    class property PrClassCalc: Integer read GetPrClassCalc;
    property PrWriteOnly: Integer write FPrInt;
  public
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function PrSum(AAdd: Integer): Integer;
    property PrPublic: Integer read FPrInt;
    property PrBaseHidden;
  end;

  TPrChild = class(TPrHost)
  private
    FPrChild: Integer;
  protected
    function GetPrBaseOnly: Integer; override;
  public
    function ToString: string; override;
  protected
    property PrPrivateCalc: Integer read FPrChild;
    property PrParentField: Integer read FPrInt;
    property PrParentCalc: Integer read GetPrCalc;
    property PrParentVirt: Integer read GetPrVirt;
  public
    function PrChildSum(AAdd: Integer): Integer;
  end;

  TPrGrand = class(TPrHost)
  protected
    property PrGrandVirt: Integer read GetPrBaseOnly;
  end;

  TPrTwin = class
  private
    FPrTwinValue: Integer;
    FPrTwinFirst: Integer;
    function GetPrTwinCalc: Integer;
  protected
    property PrTwinValue: Integer read FPrTwinValue;
    property PrTwinSecret: Integer read FPrTwinFirst;
    property PrTwinCalc: Integer read GetPrTwinCalc;
  public
    constructor Create(ASeed: Integer);
    function PrTwinSum(AAdd: Integer): Integer;
  end;

  TPrGen<T> = class
  private
    FPrGenPad  : Integer;
    FPrGenValue: T;
  protected
    property PrGenValue: T read FPrGenValue;
  public
    constructor Create(APad: Integer; const AValue: T);
    function PrGenSum(AAdd: Integer): Integer;
  end;

  TPrGenBase<T> = class
  private
    FPrGbPad  : Byte;
    FPrGbValue: T;
    FPrGbInt  : Integer;
    function GetPrGbCalc: Integer;
  protected
    function GetPrGbVirt(AScale: Integer): Integer; overload; virtual;
    function GetPrGbVirt: Integer; overload; virtual;
  public
    constructor Create(ASeed: Integer; const AValue: T);
  end;

  TPrGenChild = class(TPrGenBase<Int64>)
  private
    FPrGcOwn: Integer;
  protected
    property PrGcField: Integer read FPrGbInt;
    property PrGcValue: Int64 read FPrGbValue;
    property PrGcCalc: Integer read GetPrGbCalc;
    property PrGcVirt: Integer read GetPrGbVirt;
  public
    function PrGcSum(AAdd: Integer): Integer;
  end;

  TPrGenNear<T> = class(TPrGenFar<T>)
  protected
    FPrNear: T;
  end;

  TPrFarChild = class(TPrGenNear<Int64>)
  private
    FPrFcOwn: Integer;
  protected
    property PrFcField: Integer read FPrFarInt;
    property PrFcValue: Int64 read FPrFarValue;
    property PrFcCalc: Integer read GetPrFarCalc;
    property PrFcVirt: Integer read GetPrFarVirt;
  public
    function PrFcSum(AAdd: Integer): Integer;
  end;

  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished]) PROPERTIES([]) FIELDS([vcPrivate, vcProtected, vcPublic, vcPublished])}
  TPrQuiet = class
  private
    FPrQuietPad: Integer;
    FPrQuietInt: Integer;
    function GetPrQuietCalc: Integer;
  public
    constructor Create(ASeed: Integer);
    property PrQuietPlain: Integer read FPrQuietInt;
    property PrQuietCalc: Integer read GetPrQuietCalc;
  end;

procedure PropertiesProbe(ASeed: Integer);

implementation

var
  GPrSink: Integer;

function TPrRec.GetPrRecCalc: Integer;
begin
  Result := FPrRecInt + 700;
end;

function TPrRec.PrRecSum(AAdd: Integer): Integer;
begin
  Result := PrRecHidden + AAdd; // PR-BP: record
end;

constructor TPrHost.Create(ASeed: Integer);
begin
  inherited Create(ASeed);
  FPrInt := ASeed + 3;
  FPrText := 'host text';
  FPrColor := prBlue;
  FPrPoint.PrX := ASeed + 4;
  FPrPoint.PrY := ASeed + 5;
  FPrArr[0] := ASeed + 10;
  FPrArr[1] := ASeed + 11;
  FPrArr[2] := ASeed + 12;
  FPrArr[3] := ASeed + 13;
  FPrByte := 200;
  FPrClassVar := 77;
  FPrPtr := @FPrPoint;
end;

destructor TPrHost.Destroy;
begin
  FPrNext.Free;
  inherited;
end;

function TPrHost.GetPrCalc: Integer;
begin
  Result := FPrInt + 500;
end;

function TPrHost.GetPrText: string;
begin
  Result := FPrText + '!';
end;

function TPrHost.GetPrVirt: Integer;
begin
  Result := FPrInt + 600;
end;

class function TPrHost.GetPrClassCalc: Integer;
begin
  Result := FPrClassVar + 1;
end;

function TPrHost.GetPrWide: Int64;
begin
  Result := Int64(FPrInt) + 5000000000;
end;

function TPrHost.GetPrPoint: TPrPoint;
begin
  Result := FPrPoint;
end;

function TPrHost.GetPrColor: TPrColor;
begin
  Result := prGreen;
end;

function TPrHost.GetPrNext: TPrHost;
begin
  Result := FPrNext;
end;

function TPrHost.GetPrIndexed(AIndex: Integer): Integer;
begin
  Result := FPrArr[AIndex];
end;

function TPrHost.GetPrItem(AIndex: Integer): Integer;
begin
  Result := FPrArr[AIndex] * 2;
end;

function TPrHost.GetPrBaseVirt: Integer;
begin
  Result := FPrInt + 3000;
end;

function TPrHost.PrSum(AAdd: Integer): Integer;
begin
  Result := PrPrivate + PrPrivateCalc + PrVirt + PrByte + PrPathY + PrPathIdx + PrInherited;
  Inc(Result, PrInheritedCalc + PrSecond + PrItems[0] + PrBaseVirt + Ord(PrColor) + Ord(PrGetColor));
  Inc(Result, Length(PrText) + Length(PrGetText) + PrPoint.PrX);
  Inc(Result, PrClassPlain + PrClassCalc + PrGetPoint.PrX + Integer(PrWide and $FF));
  if Assigned(PrOnEvent) then
    Inc(Result);
  Inc(Result, AAdd); // PR-BP: host
  if PrGetNext <> nil then
    Inc(Result, PrNext.PrPublic);
  PrWriteOnly := FPrInt;
end;

function TPrChild.GetPrBaseOnly: Integer;
begin
  Result := FPrChild + 5000;
end;

function TPrChild.ToString: string;
begin
  Result := 'child text';
end;

function TPrChild.PrChildSum(AAdd: Integer): Integer;
begin
  Result := PrParentField + PrParentCalc + PrParentVirt + PrInheritedVirt;
  Inc(Result, PrPrivateCalc + PrPublic + AAdd); // PR-BP: child
end;

constructor TPrTwin.Create(ASeed: Integer);
begin
  inherited Create;
  FPrTwinValue := ASeed + 1;
  FPrTwinFirst := ASeed + 2;
end;

function TPrTwin.GetPrTwinCalc: Integer;
begin
  Result := FPrTwinValue + 10000;
end;

function TPrTwin.PrTwinSum(AAdd: Integer): Integer;
begin
  Result := PrTwinCalc;
  Result := PrTwinValue + PrTwinSecret + AAdd; // PR-BP: twin
end;

constructor TPrGen<T>.Create(APad: Integer; const AValue: T);
begin
  inherited Create;
  FPrGenPad := APad;
  FPrGenValue := AValue;
end;

function TPrGen<T>.PrGenSum(AAdd: Integer): Integer;
begin
  Result := FPrGenPad + SizeOf(T) + AAdd; // PR-BP: generic
end;

constructor TPrGenBase<T>.Create(ASeed: Integer; const AValue: T);
begin
  inherited Create;
  FPrGbPad := 7;
  FPrGbValue := AValue;
  FPrGbInt := ASeed + 3;
end;

function TPrGenBase<T>.GetPrGbCalc: Integer;
begin
  Result := FPrGbInt + 6000;
end;

function TPrGenBase<T>.GetPrGbVirt(AScale: Integer): Integer;
begin
  Result := FPrGbInt * AScale;
end;

function TPrGenBase<T>.GetPrGbVirt: Integer;
begin
  Result := FPrGbInt + 7000;
end;

function TPrGenChild.PrGcSum(AAdd: Integer): Integer;
begin
  FPrGcOwn := PrGcField + PrGcCalc + PrGcVirt;
  Result := FPrGcOwn + Integer(PrGcValue) + AAdd; // PR-BP: generic child
end;

function TPrFarChild.PrFcSum(AAdd: Integer): Integer;
begin
  FPrFcOwn := PrFcField + PrFcCalc + PrFcVirt;
  Result := FPrFcOwn + Integer(PrFcValue) + AAdd; // PR-BP: far child
end;

constructor TPrQuiet.Create(ASeed: Integer);
begin
  inherited Create;
  FPrQuietPad := ASeed + 1;
  FPrQuietInt := ASeed + 2;
end;

function TPrQuiet.GetPrQuietCalc: Integer;
begin
  Result := FPrQuietInt + 800;
end;

procedure PropertiesProbe(ASeed: Integer);
var
  LPrAlias : TPrHostAlias;
  LPrChild : TPrChild;
  LPrFarKid: TPrFarChild;
  LPrGenInt: TPrGen<Integer>;
  LPrGenKid: TPrGenChild;
  LPrGenRec: TPrGenRecFar<Integer>;
  LPrGenStr: TPrGen<string>;
  LPrHost  : TPrHost;
  LPrOld   : TPrOld;
  LPrQuiet : TPrQuiet;
  LPrRec   : TPrRec;
  LPrTwin  : TPrTwin;
begin
  LPrHost := TPrHost.Create(ASeed);
  LPrHost.FPrNext := TPrHost.Create(ASeed + 100);
  LPrAlias := LPrHost;
  LPrChild := TPrChild.Create(ASeed + 200);
  LPrChild.FPrChild := ASeed + 250;
  LPrTwin := TPrTwin.Create(ASeed + 300);
  LPrGenInt := TPrGen<Integer>.Create(ASeed + 400, ASeed + 401);
  LPrGenStr := TPrGen<string>.Create(ASeed + 410, 'gen text');
  LPrQuiet := TPrQuiet.Create(ASeed + 500);
  LPrGenKid := TPrGenChild.Create(ASeed + 700, ASeed + 702);
  LPrFarKid := TPrFarChild.Create(ASeed + 800, ASeed + 802);
  LPrGenRec.Init(ASeed + 1000, ASeed + 1002);
  LPrOld.FPrOldPad := ASeed + 900;
  LPrOld.FPrOldInt := ASeed + 901;
  LPrRec.FPrRecPad := ASeed + 600;
  LPrRec.FPrRecInt := ASeed + 601;
  try
    Inc(GPrSink, LPrHost.PrSum(ASeed + 1));
    Inc(GPrSink, LPrChild.PrChildSum(ASeed + 2));
    Inc(GPrSink, LPrTwin.PrTwinSum(ASeed + 3));
    Inc(GPrSink, LPrGenInt.PrGenSum(ASeed + 4));
    Inc(GPrSink, LPrGenStr.PrGenSum(ASeed + 5));
    Inc(GPrSink, LPrRec.PrRecSum(ASeed + 6) + LPrRec.PrRecPlain + LPrRec.PrRecCalc);
    Inc(GPrSink, LPrGenKid.PrGcSum(ASeed + 7) + LPrOld.PrOldInt + LPrOld.FPrOldPad);
    Inc(GPrSink, LPrFarKid.PrFcSum(ASeed + 8));
    Inc(GPrSink, LPrAlias.PrPublic - LPrHost.PrPublic);
    Inc(GPrSink, LPrGenRec.PrGrValue + LPrGenRec.PrGrCalc);
    Inc(GPrSink, LPrQuiet.PrQuietPlain + LPrQuiet.PrQuietCalc + LPrHost.PrBaseHidden); // PR-BP: locals
  finally
    LPrFarKid.Free;
    LPrGenKid.Free;
    LPrQuiet.Free;
    LPrGenStr.Free;
    LPrGenInt.Free;
    LPrTwin.Free;
    LPrChild.Free;
    LPrHost.Free;
  end;
  if GPrSink = -1 then
    Writeln('PrNever');
end;

end.
