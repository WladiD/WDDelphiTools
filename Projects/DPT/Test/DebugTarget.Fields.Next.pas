unit DebugTarget.Fields.Next;

// Third fixture unit for Test.DPT.Rsm.Fields. It stands behind
// DebugTarget.Fields in the program, and that unit ends with the type
// information of the instance TFdBox<Integer>, which is a class of
// DebugTarget.Fields.Other and listed there.
//
// Declared here:
//
//   * TFdNextFirst -- the first class of this unit. Its field FFdValue
//     has the name of a field of TFdBox<T>, one field further back: the
//     field of the instance in front of this unit must not be taken for
//     it.
//   * FieldsNextProbe -- the routine DebugTarget.dpr calls. It uses
//     TFdBox<Integer> too, so this unit ends like DebugTarget.Fields.
//
// Breakpoint lines carry a trailing "// FD-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses
  DebugTarget.Fields.Other;

type
  TFdNextFirst = class
  private
    FFdNextA: Integer;
    FFdNextB: Integer;
    FFdValue: Integer;
  public
    constructor Create(ASeed: Integer);
    function FdNextSum(AAdd: Integer): Integer;
  end;

procedure FieldsNextProbe(ASeed: Integer);

implementation

var
  GFdNextSink: Integer;

constructor TFdNextFirst.Create(ASeed: Integer);
begin
  inherited Create;
  FFdNextA := ASeed + 1;
  FFdNextB := ASeed + 2;
  FFdValue := ASeed + 3;
end;

function TFdNextFirst.FdNextSum(AAdd: Integer): Integer;
begin
  Result := FFdNextA + FFdNextB + FFdValue + AAdd; // FD-BP: next
end;

procedure FieldsNextProbe(ASeed: Integer);
var
  LFdNextBox  : TFdBox<Integer>;
  LFdNextFirst: TFdNextFirst;
begin
  LFdNextBox := TFdBox<Integer>.Create(ASeed + 10, ASeed + 12);
  LFdNextFirst := TFdNextFirst.Create(ASeed);
  try
    Inc(GFdNextSink, LFdNextFirst.FdNextSum(ASeed + 4) + LFdNextBox.FdBoxSum(1));
  finally
    LFdNextFirst.Free;
    LFdNextBox.Free;
  end;
  if GFdNextSink = -1 then
    Writeln('fields next ', GFdNextSink);
end;

end.
