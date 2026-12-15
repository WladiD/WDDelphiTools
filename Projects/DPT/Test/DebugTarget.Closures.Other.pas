unit DebugTarget.Closures.Other;

// Second fixture unit for Test.DPT.Rsm.Closures. It declares a routine
// ClSameName, as DebugTarget.Closures does, so that two units have a
// class of captured variables under the same name. The variables differ:
// LClShared is an Int64 here and stands behind a string.
//
// It also instantiates TClBox<Integer>, as DebugTarget.Closures does, and
// calls the method of it that creates an anonymous method.
//
// Breakpoint lines carry a trailing "// CL-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure ClosuresOtherProbe(ASeed: Integer);

implementation

uses

  DebugTarget.Closures;

var
  GClOtherSink: Integer;

function ClSameName(ASeed: Integer): Integer;
var
  LClFunc  : TClFunc;
  LClShared: Int64;
  LClTheirs: string;
begin
  LClTheirs := 'theirs';
  LClShared := Int64(ASeed) + 53;
  LClFunc :=
    function: Integer
    begin
      Result := Length(LClTheirs) + Integer(LClShared); // CL-BP: other same name body
    end;
  Result := LClFunc(); // CL-BP: other same name outer
end;

procedure ClosuresOtherProbe(ASeed: Integer);
var
  LClBox : TClBox<Integer>;
  LClItem: TClFuncOf<Integer>;
begin
  Inc(GClOtherSink, ClSameName(ASeed));
  LClBox := TClBox<Integer>.Create;
  try
    LClBox.FClItem := ASeed + 91;
    LClItem := LClBox.ClGetter(ASeed + 92);
    Inc(GClOtherSink, LClItem());
    LClItem := nil;
  finally
    LClBox.Free;
  end;
  if GClOtherSink = -1 then
    Writeln('ClOtherNever');
  Writeln('ClOtherDone');
end;

end.
