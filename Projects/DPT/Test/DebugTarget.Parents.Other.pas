unit DebugTarget.Parents.Other;

// Second fixture unit for Test.DPT.Rsm.Parents: the classes that have
// the names of classes of DebugTarget.Parents.
//
// Declared here:
//
//   * TPaTwin -- descends from TPaOtherBase, which has two fields where
//     TPaBase has one, so no field of the one TPaTwin stands at the
//     offset of a field of the other.
//   * TPaSecondChild -- descends from the TPaTwin of this unit.
//   * TPaPair<T> -- the generic class of this unit, a descendant of
//     TPaOtherBase.
//   * TPaUser -- a class with a field of TPaPair<Integer> of this unit
//     and one of TPaPair<Integer> of DebugTarget.Parents.
//   * ParentsOtherProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// PA-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.Parents;

type
  TPaOtherBase = class
  public
    FPaOtherBase: Integer;
    FPaOtherPad : Integer;
  end;

  TPaTwin = class(TPaOtherBase)
  public
    FPaSecond: Integer;
  end;

  TPaSecondChild = class(TPaTwin)
  public
    FPaSecondChild: Integer;
    function PaSecondSum(AAdd: Integer): Integer;
  end;

  TPaPair<T> = class(TPaOtherBase)
  public
    FPaPairSecond: T;
  end;

  TPaUser = class
  public
    FPaOurs  : TPaPair<Integer>;
    FPaTheirs: DebugTarget.Parents.TPaPair<Integer>;
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function PaUserSum(AAdd: Integer): Integer;
  end;

procedure ParentsOtherProbe(ASeed: Integer);

implementation

var
  GPaoSink: Integer;

{ TPaSecondChild }

function TPaSecondChild.PaSecondSum(AAdd: Integer): Integer;
begin
  Result := FPaOtherBase + FPaOtherPad + FPaSecond + FPaSecondChild + AAdd; // PA-BP: second child
end;

{ TPaUser }

constructor TPaUser.Create(ASeed: Integer);
begin
  inherited Create;
  FPaOurs := TPaPair<Integer>.Create;
  FPaOurs.FPaOtherBase := ASeed + 1;
  FPaOurs.FPaOtherPad := ASeed + 2;
  FPaOurs.FPaPairSecond := ASeed + 3;
  FPaTheirs := DebugTarget.Parents.TPaPair<Integer>.Create;
  FPaTheirs.FPaBase := ASeed + 4;
  FPaTheirs.FPaPairFirst := ASeed + 5;
end;

destructor TPaUser.Destroy;
begin
  FPaTheirs.Free;
  FPaOurs.Free;
  inherited;
end;

function TPaUser.PaUserSum(AAdd: Integer): Integer;
begin
  Result := FPaOurs.FPaPairSecond + FPaTheirs.FPaPairFirst + AAdd; // PA-BP: user
end;

procedure ParentsOtherProbe(ASeed: Integer);
var
  LPaoChild: TPaSecondChild;
  LPaoUser : TPaUser;
begin
  LPaoChild := TPaSecondChild.Create;
  try
    LPaoChild.FPaOtherBase := ASeed + 1;
    LPaoChild.FPaOtherPad := ASeed + 2;
    LPaoChild.FPaSecond := ASeed + 3;
    LPaoChild.FPaSecondChild := ASeed + 4;
    Inc(GPaoSink, LPaoChild.PaSecondSum(ASeed + 5));
  finally
    LPaoChild.Free;
  end;
  LPaoUser := TPaUser.Create(ASeed + 10);
  try
    Inc(GPaoSink, LPaoUser.PaUserSum(ASeed + 20));
  finally
    LPaoUser.Free;
  end;
  if GPaoSink = -1 then
    Writeln('PaoNever');
end;

end.
