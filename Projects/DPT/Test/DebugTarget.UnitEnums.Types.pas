unit DebugTarget.UnitEnums.Types;

// Exported half of the fixture for Test.DPT.Rsm.UnitEnums (see
// DebugTarget.UnitEnums.pas). Enumerated types declared in the INTERFACE
// section of a small unit:
//
//   * TUeColor -- a dense enum (it has RTTI, so the symbol file also holds
//     an enum definition record for it).
//   * TUeLevel -- explicit element values up to 300: no RTTI, and a value
//     needs two bytes.
//   * TUeSign -- an element with a negative value.
//   * TUeHost.TMode -- an enum nested in a class. Its constant records carry
//     a member flag and a trailer naming the class.
//
// A unit numbers the types it imports first and its own types behind them.
// This unit imports only a handful of System types, so the numbers of its
// own types are small and one byte long -- far away from the range
// 2944..3007 (second byte $2E of the 2-byte number) the constant-record
// gate of the scanner used to require for an enum element.
//
// ONLY DebugTarget.UnitEnums uses this unit. The program does not, on
// purpose: a program imports every interface type of the units it uses,
// and each import moves the numbers of the program's own types.
//
// Breakpoint lines carry a trailing "// UE-BP: <name>" marker comment; the
// tests look the line up at run time. Keep each marker unique across both
// fixture units.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TUeColor = (ueRed, ueGreen, ueBlue);
  TUeLevel = (uelLow = 3, uelMid = 40, uelHigh = 300);
  TUeSign  = (uesMinus = -1, uesZero, uesPlus);

  TUeHost = class
  public type
    TMode = (umOff, umOn, umAuto);
  public
    FUeColor: TUeColor;
    FUeMode : TMode;
    FUeLevel: TUeLevel;
    function Describe(AMode: TMode; AColor: TUeColor; ALevel: TUeLevel; ASign: TUeSign): Integer;
  end;

implementation

/// <summary>
///   Parameters and locals of the unit's OWN exported enum types.
/// </summary>
function TUeHost.Describe(AMode: TMode; AColor: TUeColor; ALevel: TUeLevel; ASign: TUeSign): Integer;
var
  LUeColor: TUeColor;
  LUeLevel: TUeLevel;
  LUeMode : TMode;
  LUeSign : TUeSign;
begin
  LUeMode := AMode;
  LUeColor := AColor;
  LUeLevel := ALevel;
  LUeSign := ASign;
  FUeColor := LUeColor;
  FUeMode := LUeMode;
  FUeLevel := LUeLevel;
  Result := Ord(LUeMode) + Ord(LUeColor) + Ord(LUeLevel) + Ord(LUeSign);
  Writeln('UeDescribe ', Result); Flush(Output); // UE-BP: exported
end;

end.
