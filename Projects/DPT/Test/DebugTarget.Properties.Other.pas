unit DebugTarget.Properties.Other;

// Second fixture unit for Test.DPT.Rsm.Properties: the ancestor a class
// of DebugTarget.Properties reads through, and the class that has the
// name of a class of that unit.
//
// Declared here:
//
//   * TPrBase -- the parent of TPrHost of DebugTarget.Properties. It
//     declares the field and the getters TPrHost names in properties of
//     its own, a protected property and a property with a virtual getter
//     that TPrHost overrides.
//   * TPrTwin -- has the name of a class of DebugTarget.Properties. Both
//     declare PrTwinValue, read from a field of one name at another
//     offset, PrTwinSecret, read from a field of another name, and
//     PrTwinCalc, read from a getter of one name.
//   * TPrGenFar<T> -- a generic class. TPrFarChild of
//     DebugTarget.Properties descends from an instance of it and reads
//     its fields and getters in properties.
//   * TPrGenRecFar<T> -- a generic record with a property that reads a
//     getter. DebugTarget.Properties has an instance: its definition
//     stands there, and its name in that unit's type table says in
//     braces that this unit declares the generic record.
//   * PropertiesOtherProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// PR-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TPrBase = class
  private
    FPrBaseInt: Integer;
  protected
    FPrShared: Integer;
    function GetPrBaseCalc: Integer;
    function GetPrBaseVirt: Integer; virtual;
    function GetPrBaseOnly: Integer; virtual;
    property PrBaseHidden: Integer read FPrBaseInt;
    property PrBaseVirt: Integer read GetPrBaseVirt;
  public
    constructor Create(ASeed: Integer);
  end;

  TPrTwin = class
  private
    FPrTwinPad   : Integer;
    FPrTwinValue : Integer;
    FPrTwinSecond: Integer;
    function GetPrTwinCalc: Integer;
  protected
    property PrTwinValue: Integer read FPrTwinValue;
    property PrTwinSecret: Integer read FPrTwinSecond;
    property PrTwinCalc: Integer read GetPrTwinCalc;
  public
    constructor Create(ASeed: Integer);
    function PrTwinSum(AAdd: Integer): Integer;
  end;

  TPrGenFar<T> = class
  protected
    FPrFarPad  : Integer;
    FPrFarValue: T;
    FPrFarInt  : Integer;
    function GetPrFarCalc: Integer;
    function GetPrFarVirt: Integer; virtual;
  public
    constructor Create(ASeed: Integer; const AValue: T);
  end;

  TPrGenRecFar<T> = record
  private
    FPrGrPad  : Integer;
    FPrGrValue: T;
    FPrGrInt  : Integer;
    function GetPrGrCalc: Integer;
  public
    procedure Init(ASeed: Integer; const AValue: T);
    property PrGrValue: T read FPrGrValue;
    property PrGrCalc: Integer read GetPrGrCalc;
  end;

procedure PropertiesOtherProbe(ASeed: Integer);

implementation

var
  GProSink: Integer;

constructor TPrBase.Create(ASeed: Integer);
begin
  inherited Create;
  FPrBaseInt := ASeed + 1;
  FPrShared := ASeed + 2;
end;

function TPrBase.GetPrBaseCalc: Integer;
begin
  Result := FPrShared + 1000;
end;

function TPrBase.GetPrBaseVirt: Integer;
begin
  Result := FPrBaseInt + 2000;
end;

function TPrBase.GetPrBaseOnly: Integer;
begin
  Result := FPrBaseInt + 4000;
end;

constructor TPrTwin.Create(ASeed: Integer);
begin
  inherited Create;
  FPrTwinPad := ASeed + 1;
  FPrTwinValue := ASeed + 2;
  FPrTwinSecond := ASeed + 3;
end;

function TPrTwin.GetPrTwinCalc: Integer;
begin
  Result := FPrTwinValue + 20000;
end;

function TPrTwin.PrTwinSum(AAdd: Integer): Integer;
begin
  Result := PrTwinCalc;
  Result := PrTwinValue + PrTwinSecret + AAdd; // PR-BP: other twin
end;

constructor TPrGenFar<T>.Create(ASeed: Integer; const AValue: T);
begin
  inherited Create;
  FPrFarPad := ASeed + 1;
  FPrFarValue := AValue;
  FPrFarInt := ASeed + 3;
end;

function TPrGenFar<T>.GetPrFarCalc: Integer;
begin
  Result := FPrFarInt + 8000;
end;

function TPrGenFar<T>.GetPrFarVirt: Integer;
begin
  Result := FPrFarInt + 9000;
end;

function TPrGenRecFar<T>.GetPrGrCalc: Integer;
begin
  Result := FPrGrInt + 3000;
end;

procedure TPrGenRecFar<T>.Init(ASeed: Integer; const AValue: T);
begin
  FPrGrPad := ASeed + 1;
  FPrGrValue := AValue;
  FPrGrInt := ASeed + 3;
end;

procedure PropertiesOtherProbe(ASeed: Integer);
var
  LProBase: TPrBase;
  LProTwin: TPrTwin;
begin
  LProBase := TPrBase.Create(ASeed);
  LProTwin := TPrTwin.Create(ASeed + 10);
  try
    Inc(GProSink, LProBase.PrBaseHidden + LProBase.PrBaseVirt + LProBase.GetPrBaseCalc);
    Inc(GProSink, LProTwin.PrTwinSum(ASeed + 20));
    Inc(GProSink, LProTwin.FPrTwinPad); // PR-BP: other locals
  finally
    LProTwin.Free;
    LProBase.Free;
  end;
  if GProSink = -1 then
    Writeln('ProNever');
end;

end.
