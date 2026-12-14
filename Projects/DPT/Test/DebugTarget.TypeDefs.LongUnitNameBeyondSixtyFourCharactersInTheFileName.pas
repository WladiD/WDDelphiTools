unit DebugTarget.TypeDefs.LongUnitNameBeyondSixtyFourCharactersInTheFileName;

// Fixture unit for Test.DPT.Rsm.TypeDefs whose only point is its name:
// the source file name (unit name plus ".pas") is longer than 64
// characters. A reader that caps the name of a unit's introducer record
// does not see this unit at all; everything it declares then counts as
// part of the unit in front of it, and that unit ends up with two runs of
// type definitions and two code blocks.
//
// Declared here:
//
//   * TTdlPoint -- a record no other unit declares.
//   * TTdlHost -- a class with a field of that record.
//   * TypeDefsLongNameProbe -- the routine DebugTarget.dpr calls.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TTdlPoint = record
    TdlX: Integer;
    TdlY: Integer;
  end;

  PTdlPoint = ^TTdlPoint;

  TTdlHost = class
  public
    FTdlPoint: TTdlPoint;
    FTdlRef  : PTdlPoint;
    constructor Create(ASeed: Integer);
    function TdlSum: Integer;
  end;

procedure TypeDefsLongNameProbe(ASeed: Integer);

implementation

var
  GTdlSink: Integer;

constructor TTdlHost.Create(ASeed: Integer);
begin
  inherited Create;
  FTdlPoint.TdlX := ASeed + 1;
  FTdlPoint.TdlY := ASeed + 2;
  FTdlRef := @FTdlPoint;
end;

function TTdlHost.TdlSum: Integer;
begin
  Result := FTdlRef^.TdlX + FTdlRef^.TdlY;
end;

procedure TypeDefsLongNameProbe(ASeed: Integer);
var
  LTdlHost: TTdlHost;
begin
  LTdlHost := TTdlHost.Create(ASeed);
  try
    Inc(GTdlSink, LTdlHost.TdlSum);
    Writeln('TdlDone ', GTdlSink); Flush(Output);
  finally
    LTdlHost.Free;
  end;
end;

end.
