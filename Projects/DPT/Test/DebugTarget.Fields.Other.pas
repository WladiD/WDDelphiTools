unit DebugTarget.Fields.Other;

// Second fixture unit for Test.DPT.Rsm.Fields: what the classes of
// DebugTarget.Fields are built from.
//
// Declared here:
//
//   * TFdBox<T> -- a generic class with three fields. This unit has the
//     instance TFdBox<Integer>, and so has DebugTarget.Fields: there its
//     type information stands a second time, between the classes of that
//     unit, and is no class of its own.
//   * TFdBase -- the parent of TFdShapes of DebugTarget.Fields, with two
//     fields.
//   * TFdColor, TFdColors, TFdOtherRec -- the types of fields there.
//   * FieldsOtherProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// FD-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TFdColor = (fdRed, fdGreen, fdBlue);
  TFdColors = set of TFdColor;

  TFdOtherRec = record
    FdOrA: Integer;
    FdOrB: Word;
  end;

  TFdBox<T> = class
  private
    FFdBoxPad: Integer;
    FFdValue: T;
    FFdBoxTail: Integer;
  public
    constructor Create(ASeed: Integer; const AValue: T);
    function FdBoxSum(AAdd: Integer): Integer;
  end;

  TFdBase = class
  private
    FFdBaseA: Integer;
  protected
    FFdBaseB: Word;
  public
    constructor Create(ASeed: Integer);
  end;

procedure FieldsOtherProbe(ASeed: Integer);

implementation

var
  GFdOtherSink: Integer;

constructor TFdBox<T>.Create(ASeed: Integer; const AValue: T);
begin
  inherited Create;
  FFdBoxPad := ASeed + 1;
  FFdValue := AValue;
  FFdBoxTail := ASeed + 3;
end;

function TFdBox<T>.FdBoxSum(AAdd: Integer): Integer;
begin
  Result := FFdBoxPad + FFdBoxTail + SizeOf(T) + AAdd; // FD-BP: box
end;

constructor TFdBase.Create(ASeed: Integer);
begin
  inherited Create;
  FFdBaseA := ASeed + 1;
  FFdBaseB := Word(ASeed + 2);
end;

procedure FieldsOtherProbe(ASeed: Integer);
var
  LFdOtherBox: TFdBox<Integer>;
begin
  LFdOtherBox := TFdBox<Integer>.Create(ASeed, ASeed + 2);
  try
    Inc(GFdOtherSink, LFdOtherBox.FdBoxSum(ASeed + 4));
  finally
    LFdOtherBox.Free;
  end;
  if GFdOtherSink = -1 then
    Writeln('fields other ', GFdOtherSink);
end;

end.
