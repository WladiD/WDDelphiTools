unit DebugTarget.TypeDefs.Other;

// Second fixture unit for Test.DPT.Rsm.TypeDefs; see DebugTarget.TypeDefs
// for what the pair is for. Breakpoint lines carry a trailing
// "// TD-BP: <name>" marker comment, unique across both units.
//
// Declared here:
//
//   * TTdoPoint -- the record every pointer type of this unit leads to.
//     GTdoPoints is an array of it, so that reading a pointer into it with
//     the layout of another record yields a known, different value.
//   * TTdoTrap -- a record with fields of the same names at other offsets.
//     It is NOT the target of PTdoTrap, the pointer type named after it.
//   * PTdoTrap / TTdoRef / PTdShared -- three pointer types to TTdoPoint:
//     one named after another record, one not named after any record, and
//     one whose name DebugTarget.TypeDefs declares too, for another record.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TTdoPoint = record
    TdX: Integer;
    TdY: Integer;
  end;

  TTdoTrap = record
    TdPad: array[0..3] of Integer;
    TdX  : Integer;
    TdY  : Integer;
  end;

  PTdoTrap = ^TTdoPoint;

  TTdoRef = ^TTdoPoint;

  PTdShared = ^TTdoPoint;

var
  GTdoPoints: array[0..5] of TTdoPoint;
  GTdoTrap  : TTdoTrap;

procedure TypeDefsOtherProbe(ASeed: Integer);

implementation

var
  GTdoSink: Integer;

procedure TdoLocals(ASeed: Integer);
var
  LTdoShared: PTdShared;
  LTdoTrap  : PTdoTrap;
begin
  LTdoShared := @GTdoPoints[1];
  LTdoTrap := @GTdoPoints[0];
  Inc(GTdoSink, ASeed + LTdoShared^.TdX + LTdoTrap^.TdY);
  Writeln('TdoLocals ', LTdoShared^.TdX, ' ', LTdoTrap^.TdY); Flush(Output); // TD-BP: other-locals
end;

procedure TypeDefsOtherProbe(ASeed: Integer);
var
  I: Integer;
begin
  for I := Low(GTdoPoints) to High(GTdoPoints) do
  begin
    GTdoPoints[I].TdX := ASeed + 10 * I + 1;
    GTdoPoints[I].TdY := ASeed + 10 * I + 2;
  end;
  for I := Low(GTdoTrap.TdPad) to High(GTdoTrap.TdPad) do
    GTdoTrap.TdPad[I] := ASeed + 900 + I;
  GTdoTrap.TdX := ASeed + 910;
  GTdoTrap.TdY := ASeed + 911;
  TdoLocals(ASeed);
end;

end.
