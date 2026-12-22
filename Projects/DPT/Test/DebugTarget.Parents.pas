unit DebugTarget.Parents;

// Fixture unit for Test.DPT.Rsm.Parents: classes whose parent a name does
// not tell.
//
// Declared here and, under the same names, in DebugTarget.Parents.Other:
//
//   * TPaTwin -- a class. The two have different parents and different
//     fields. TPaFirstChild descends from the one of this unit,
//     TPaSecondChild from the one of the other.
//   * TPaPair<T> -- a generic class. The two have different parents and
//     different fields. DebugTarget.Parents.Other uses TPaPair<Integer>
//     of both.
//
// ParentsProbe is the routine DebugTarget.dpr calls. Breakpoint lines
// carry a trailing "// PA-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TPaBase = class
  public
    FPaBase: Integer;
  end;

  TPaTwin = class(TPaBase)
  public
    FPaFirst: Integer;
  end;

  TPaFirstChild = class(TPaTwin)
  public
    FPaFirstChild: Integer;
    function PaFirstSum(AAdd: Integer): Integer;
  end;

  TPaPair<T> = class(TPaBase)
  public
    FPaPairFirst: T;
  end;

procedure ParentsProbe(ASeed: Integer);

implementation

var
  GPaSink: Integer;

{ TPaFirstChild }

function TPaFirstChild.PaFirstSum(AAdd: Integer): Integer;
begin
  Result := FPaBase + FPaFirst + FPaFirstChild + AAdd; // PA-BP: first child
end;

procedure ParentsProbe(ASeed: Integer);
var
  LPaChild: TPaFirstChild;
begin
  LPaChild := TPaFirstChild.Create;
  try
    LPaChild.FPaBase := ASeed + 1;
    LPaChild.FPaFirst := ASeed + 2;
    LPaChild.FPaFirstChild := ASeed + 3;
    Inc(GPaSink, LPaChild.PaFirstSum(ASeed + 4));
  finally
    LPaChild.Free;
  end;
  if GPaSink = -1 then
    Writeln('PaNever');
end;

end.
