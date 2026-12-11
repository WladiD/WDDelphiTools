unit DebugTarget.UnitEnums;

// Fixture for Test.DPT.Rsm.UnitEnums: variables of enumerated types in a
// SMALL unit, i.e. one whose type numbers are nowhere near those of the
// program (DPT.Rsm.Format.md, type index of a unit).
//
// Declared in SEPARATE units (see DebugTarget.IfaceProbe for the
// rationale). Breakpoint lines carry a trailing "// UE-BP: <name>" marker
// comment; the tests look the line up at run time. Keep each marker unique
// across this unit and DebugTarget.UnitEnums.Types.
//
// Shapes exercised:
//
//   * TUeHidden -- an enum of the IMPLEMENTATION section. Its constant
//     records have the form without a link token, the one the scanner
//     only accepted for a 2-byte type number with second byte $2E.
//   * TUeInner -- an enum declared inside a routine.
//   * UeImported -- variables of enum types this unit IMPORTS:
//     DebugTarget.EnumAlpha.TStatus and DebugTarget.EnumBeta.TStatus (the
//     same type name from two units; the variable names give no hint which
//     one is meant) and the enums of DebugTarget.UnitEnums.Types, among
//     them one nested in a class.
//   * TUePoint / UeLimit -- a record type and a plain integer constant of
//     this unit. Neither may be taken for an enum; the constant's value
//     equals an element ordinal on purpose.
//   * GUeHidden / GUeColor -- unit-level variables of an own and of an
//     imported enum type.
//   * UeDerived -- variables of types that are an enum only through
//     another type: TUeAlias / TUeHiddenAlias (another name for an
//     imported and for an own enum), TUeDistinct (type TUeColor) and
//     TUeSub (a subrange of an enum); of TUeLongName and TUeUmlaut, whose
//     element names are longer than 64 characters and not pure ASCII; and
//     of TUeScoped, declared under SCOPEDENUMS.
//   * TUeHost.Describe (in DebugTarget.UnitEnums.Types) -- parameters,
//     locals and fields of the declaring unit's own exported enums.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure UnitEnumsProbe;

implementation

uses

  DebugTarget.EnumAlpha,
  DebugTarget.EnumBeta,
  DebugTarget.UnitEnums.Fields,
  DebugTarget.UnitEnums.Types;

type
  TUeHidden = (uehNone, uehSome, uehAll);

  TUePoint = record
    UeX: Integer;
    UeY: Integer;
  end;

  // Types that are an enum only through another type.
  TUeAlias       = TUeColor;          // another name for an imported enum
  TUeHiddenAlias = TUeHidden;         // another name for an enum of this unit
  TUeDistinct    = type TUeColor;     // a type of its own, made from an enum
  TUeSub         = ueGreen..ueBlue;   // a subrange of an enum

  // Element names the constant records must carry unshortened: one longer
  // than 64 characters, one with a letter outside ASCII.
  TUeLongName = (uelnShort,
    uelnAnElementNameThatIsDeliberatelyLongerThanSixtyFourCharactersInTotal);
  TUeUmlaut   = (ueuGrün, ueuBlau);

  // A scoped enum: its elements are only reachable through the type name.
  {$SCOPEDENUMS ON}
  TUeScoped = (uescFirst, uescSecond);
  {$SCOPEDENUMS OFF}

const
  UeLimit = 2;

var
  GUeColor : TUeColor;
  GUeHidden: TUeHidden;
  GUeSink  : Integer;

procedure UeHidden(AHidden: TUeHidden; ACount: Integer);
var
  LUeHidden: TUeHidden;
  LUePoint : TUePoint;
begin
  LUeHidden := AHidden;
  LUePoint.UeX := ACount;
  LUePoint.UeY := UeLimit;
  GUeHidden := LUeHidden;
  Inc(GUeSink, LUePoint.UeX + LUePoint.UeY);
  Writeln('UeHidden ', Ord(LUeHidden), ' ', LUePoint.UeX, ' ', LUePoint.UeY); Flush(Output); // UE-BP: hidden
end;

procedure UeLocalType(ASeed: Integer);
type
  TUeInner = (ueiFirst, ueiSecond, ueiThird);
var
  LUeInner: TUeInner;
begin
  LUeInner := TUeInner(ASeed mod 3);
  Inc(GUeSink, Ord(LUeInner));
  Writeln('UeLocalType ', Ord(LUeInner)); Flush(Output); // UE-BP: local-type
end;

procedure UeImported(AOne: DebugTarget.EnumAlpha.TStatus; ATwo: DebugTarget.EnumBeta.TStatus;
  AColor: TUeColor);
var
  LUeColor: TUeColor;
  LUeLevel: TUeLevel;
  LUeMode : TUeHost.TMode;
  LUeOne  : DebugTarget.EnumAlpha.TStatus;
  LUeSign : TUeSign;
  LUeTwo  : DebugTarget.EnumBeta.TStatus;
begin
  LUeOne := AOne;
  LUeTwo := ATwo;
  LUeColor := AColor;
  LUeLevel := uelMid;
  LUeSign := uesPlus;
  LUeMode := TUeHost.TMode.umOn;
  GUeColor := LUeColor;
  Inc(GUeSink, Ord(LUeOne) + Ord(LUeTwo) + Ord(LUeLevel) + Ord(LUeSign) + Ord(LUeMode));
  Writeln('UeImported ', Ord(LUeOne), ' ', Ord(LUeTwo), ' ', Ord(LUeColor)); Flush(Output); // UE-BP: imported
end;

procedure UeDerived(AAlias: TUeAlias; ADistinct: TUeDistinct; ASub: TUeSub);
var
  LUeAlias      : TUeAlias;
  LUeDistinct   : TUeDistinct;
  LUeHiddenAlias: TUeHiddenAlias;
  LUeLongName   : TUeLongName;
  LUeScoped     : TUeScoped;
  LUeSub        : TUeSub;
  LUeUmlaut     : TUeUmlaut;
begin
  LUeAlias := AAlias;
  LUeDistinct := ADistinct;
  LUeSub := ASub;
  LUeHiddenAlias := uehAll;
  LUeLongName := uelnAnElementNameThatIsDeliberatelyLongerThanSixtyFourCharactersInTotal;
  LUeUmlaut := ueuBlau;
  LUeScoped := TUeScoped.uescSecond;
  Inc(GUeSink, Ord(LUeAlias) + Ord(LUeDistinct) + Ord(LUeSub) + Ord(LUeHiddenAlias) + Ord(LUeLongName) +
    Ord(LUeUmlaut) + Ord(LUeScoped));
  Writeln('UeDerived ', Ord(LUeAlias), ' ', Ord(LUeDistinct), ' ', Ord(LUeSub)); Flush(Output); // UE-BP: derived
end;

procedure UnitEnumsProbe;
var
  Host: TUeHost;
begin
  UeHidden(uehSome, 5);
  UeLocalType(2);
  UeImported(saDone, sbActive, ueBlue);
  UeDerived(ueGreen, TUeDistinct(ueBlue), ueBlue);
  Host := TUeHost.Create;
  try
    Inc(GUeSink, Host.Describe(TUeHost.TMode.umAuto, ueGreen, uelHigh, uesMinus));
  finally
    Host.Free;
  end;
  // Fields of enumerated types in structs of odd shapes (its own unit).
  UnitEnumFieldsProbe;
  Writeln('UeDone ', GUeSink, ' ', Ord(GUeHidden), ' ', Ord(GUeColor)); Flush(Output);
end;

end.
