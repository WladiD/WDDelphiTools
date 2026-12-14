unit DebugTarget.TypeDefs;

// Fixture for Test.DPT.Rsm.TypeDefs: the type definitions of a unit
// (DPT.Rsm.Format.md, type definitions of a unit), the pointer type first.
// A pointer type names the type it points to by number; its own name says
// nothing about it.
//
// Declared in SEPARATE units (see DebugTarget.IfaceProbe for the
// rationale). Breakpoint lines carry a trailing "// TD-BP: <name>" marker
// comment; the tests look the line up at run time. Keep each marker unique
// across this unit and DebugTarget.TypeDefs.Other.
//
// Three records carry fields TdX and TdY at different offsets (TTdPair
// here, TTdoPoint and TTdoTrap in the other unit), and every pointer leads
// into an array of known values. Reading a pointer with the layout of the
// wrong record therefore yields a known, different value.
//
// Shapes exercised:
//
//   * PTdoTrap -- named after TTdoTrap, points to TTdoPoint.
//   * TTdoRef -- points to TTdoPoint, named after no record.
//   * PTdShared -- declared by both units, for TTdPair here and for
//     TTdoPoint there.
//   * PTdFar -- declared here, points to a record of the other unit.
//   * TTdFarAlias / PTdVia -- another name for a pointer type, and a
//     pointer to another name of a record.
//   * PTdNode -- declared in front of its record.
//   * PTdInt -- named after the record TTdInt, points to an Integer;
//     PPTdShared -- points to a pointer. Neither leads to a record.
//   * LTdAnon / FTdAnon -- a variable and a field of a pointer type
//     without a name.
//   * TTdHost -- fields of these pointer types, TdLink without the F
//     prefix.
//   * TTdEnum .. TTdBig -- one type of each further kind, so that the
//     tests can tell which definition belongs to which type number.
//     TTdBig has a bound that needs more than 32 bits.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.TypeDefs.Other;

type
  TTdPair = record
    TdTag: Integer;
    TdX  : Integer;
    TdY  : Integer;
  end;

  PTdShared = ^TTdPair;

  PTdFar = ^TTdoPoint;

  TTdFarAlias = PTdFar;

  TTdPointAlias = TTdoPoint;

  PTdVia = ^TTdPointAlias;

  TTdInt = record
    TdX: Integer;
    TdY: Integer;
  end;

  PTdInt = ^Integer;

  PPTdShared = ^PTdShared;

  PTdNode = ^TTdNode;

  TTdNode = record
    TdValue: Integer;
    TdNext : PTdNode;
  end;

  TTdHost = class
  private
    FTdAnon  : ^TTdPair;
    FTdCount : Integer;
    FTdOther : DebugTarget.TypeDefs.Other.PTdShared;
    FTdRef   : TTdoRef;
    FTdShared: PTdShared;
    FTdTrap  : PTdoTrap;
    TdLink   : PTdFar;
  public
    constructor Create(ACount: Integer);
    function Show(ASeed: Integer): Integer;
  end;

  TTdEnum = (tdeOne, tdeTwo, tdeThree);

  TTdSub = tdeTwo..tdeThree;

  TTdSet = set of TTdEnum;

  TTdRange = 10..20;

  TTdArr = array[0..3] of Integer;

  TTdDyn = array of Integer;

  TTdShort = string[20];

  TTdProc = procedure(AValue: Integer);

  TTdMethod = procedure(AValue: Integer) of object;

  TTdFunc = reference to function: Integer;

  ITdIntf = interface
    ['{6C2B5D0E-6E0B-4B63-9E0C-3B8A7B0E4D11}']
    procedure TdDo;
  end;

  TTdHostClass = class of TTdHost;

  TTdFloat = type Double;

  TTdWord = type Word;

  TTdBig = 0..$7FFFFFFFFFFF;

var
  GTdNodes: array[0..2] of TTdNode;
  GTdPairs: array[0..1] of TTdPair;
  GTdRef  : TTdoRef;
  GTdTrap : PTdoTrap;

procedure TypeDefsProbe;

implementation

var
  GTdInt : Integer;
  GTdSink: Integer;

{ TTdHost }

constructor TTdHost.Create(ACount: Integer);
begin
  inherited Create;
  FTdAnon := @GTdPairs[1];
  FTdCount := ACount;
  FTdOther := @GTdoPoints[3];
  FTdRef := @GTdoPoints[2];
  FTdShared := @GTdPairs[0];
  FTdTrap := @GTdoPoints[1];
  TdLink := @GTdoPoints[0];
end;

function TTdHost.Show(ASeed: Integer): Integer;
begin
  Result := ASeed + FTdCount + FTdAnon^.TdX + FTdOther^.TdX + FTdRef^.TdX + FTdShared^.TdX +
    FTdTrap^.TdX + TdLink^.TdX;
  Writeln('TdHostShow ', Result); Flush(Output); // TD-BP: host
end;

procedure TdInit(ASeed: Integer);
var
  I: Integer;
begin
  for I := Low(GTdPairs) to High(GTdPairs) do
  begin
    GTdPairs[I].TdTag := ASeed + 100 + 10 * I;
    GTdPairs[I].TdX := ASeed + 100 + 10 * I + 1;
    GTdPairs[I].TdY := ASeed + 100 + 10 * I + 2;
  end;
  for I := Low(GTdNodes) to High(GTdNodes) do
  begin
    GTdNodes[I].TdValue := ASeed + 200 + I;
    if I < High(GTdNodes) then
      GTdNodes[I].TdNext := @GTdNodes[I + 1]
    else
      GTdNodes[I].TdNext := nil;
  end;
  GTdInt := ASeed + 300;
  GTdRef := @GTdoPoints[1];
  GTdTrap := @GTdoPoints[2];
end;

procedure TdLocals(ASeed: Integer);
var
  LTdAnon  : ^TTdPair;
  LTdFar   : PTdFar;
  LTdFarAl : TTdFarAlias;
  LTdHost  : TTdHost;
  LTdInt   : PTdInt;
  LTdNested: PPTdShared;
  LTdNode  : PTdNode;
  LTdOther : DebugTarget.TypeDefs.Other.PTdShared;
  LTdRef   : TTdoRef;
  LTdShared: PTdShared;
  LTdTrap  : PTdoTrap;
  LTdVia   : PTdVia;
begin
  LTdAnon := @GTdPairs[1];
  LTdFar := @GTdoPoints[0];
  LTdFarAl := @GTdoPoints[1];
  LTdInt := @GTdInt;
  LTdNode := @GTdNodes[0];
  LTdOther := @GTdoPoints[2];
  LTdRef := @GTdoPoints[3];
  LTdShared := @GTdPairs[0];
  LTdNested := @LTdShared;
  LTdTrap := @GTdoPoints[0];
  LTdVia := @GTdoPoints[2];
  LTdHost := TTdHost.Create(ASeed + 1);
  try
    Inc(GTdSink, LTdAnon^.TdX + LTdFar^.TdX + LTdFarAl^.TdX + LTdInt^ + LTdNested^^.TdX +
      LTdNode^.TdNext^.TdValue + LTdOther^.TdX + LTdRef^.TdX + LTdShared^.TdX + LTdTrap^.TdX +
      LTdVia^.TdX + GTdRef^.TdX + GTdTrap^.TdX);
    Writeln('TdLocals ', LTdTrap^.TdX, ' ', LTdRef^.TdY, ' ', LTdShared^.TdX); Flush(Output); // TD-BP: locals
    Inc(GTdSink, LTdHost.Show(ASeed));
  finally
    LTdHost.Free;
  end;
end;

procedure TypeDefsProbe;
begin
  TypeDefsOtherProbe(30);
  TdInit(60);
  TdLocals(4);
  Writeln('TdDone ', GTdSink); Flush(Output);
end;

end.
