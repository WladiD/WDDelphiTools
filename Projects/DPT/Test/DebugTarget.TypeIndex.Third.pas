unit DebugTarget.TypeIndex.Third;

// Third fixture unit of Test.DPT.Rsm.TypeIndex. It declares GTiPicked,
// which DebugTarget.TypeIndex.Other declares too with another type, and
// refers to nothing of the other two fixture units. Paused here, a name
// both of them declare (GTiShared) has no unit to bind to.
//
// TypeIndexThirdProbe has a typed constant of its own named GTiOnlyOther,
// the name of a unit-level variable of DebugTarget.TypeIndex.Other: in
// the routine the name is the constant, everywhere else the variable --
// a constant local to a routine is no second declaration of the name.
//
// Breakpoint lines carry a trailing "// TI-BP: <name>" marker comment;
// keep each marker unique across the three fixture units.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

var
  GTiPicked: Int64;

procedure TypeIndexThirdProbe(ASeed: Integer);

implementation

var
  GTiThirdSink: Integer;

{$WRITEABLECONST ON}
procedure TypeIndexThirdProbe(ASeed: Integer);
const
  GTiOnlyOther: Integer = 0;
begin
  GTiOnlyOther := ASeed + 300;
  Inc(GTiThirdSink, GTiOnlyOther);
  GTiPicked := Int64(ASeed) * 1000;
  Inc(GTiThirdSink, ASeed);
  Writeln('TiThird ', GTiPicked, ' ', GTiThirdSink); Flush(Output); // TI-BP: third
end;
{$WRITEABLECONST OFF}

end.
