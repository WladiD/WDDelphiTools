unit DebugTarget.Fields.Last;

// Fourth fixture unit for Test.DPT.Rsm.Fields. It stands behind
// DebugTarget.Fields.Next in the program, and that unit ends with the
// type information of the instance TFdBox<Integer>, which is a class of
// DebugTarget.Fields.Other and listed there.
//
// Declared here:
//
//   * EFdLast -- the first class of this unit, without a field of its
//     own. The fields of the instance in front of this unit must not be
//     listed for it.
//   * FieldsLastProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// FD-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses
  System.SysUtils,
  DebugTarget.Fields.Next;

type
  EFdLast = class(Exception)
  end;

procedure FieldsLastProbe(ASeed: Integer);

implementation

var
  GFdLastSink: Integer;

procedure FieldsLastProbe(ASeed: Integer);
var
  LFdLast: EFdLast;
begin
  LFdLast := EFdLast.Create('last' + IntToStr(ASeed));
  try
    Inc(GFdLastSink, Length(LFdLast.Message) + ASeed); // FD-BP: last
  finally
    LFdLast.Free;
  end;
  if GFdLastSink = -1 then
    Writeln('fields last ', GFdLastSink);
end;

end.
