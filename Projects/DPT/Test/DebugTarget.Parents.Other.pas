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
//   * TPaHolder.TPaNested -- a class declared inside another, a
//     descendant of the TPaTwin of this unit. The running object and
//     the symbol file both name it TPaHolder.TPaNested.
//   * ParentsOtherProbe -- the routine DebugTarget.dpr calls. Its locals
//     LPaoBase and LPaoNested are declared with TPaOtherBase and hold a
//     TPaTwin of this unit and a TPaHolder.TPaNested: what they have
//     beyond TPaOtherBase follows from the class of the running object.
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

  TPaHolder = class
  public type
    TPaNested = class(TPaTwin)
    public
      FPaNested: Integer;
    end;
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
  LPaoBase  : TPaOtherBase;
  LPaoChild : TPaSecondChild;
  LPaoNested: TPaOtherBase;
  LPaoUser  : TPaUser;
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
  LPaoBase := TPaTwin.Create;
  LPaoNested := TPaHolder.TPaNested.Create;
  try
    LPaoBase.FPaOtherBase := ASeed + 21;
    TPaTwin(LPaoBase).FPaSecond := ASeed + 22;
    LPaoNested.FPaOtherBase := ASeed + 23;
    TPaTwin(LPaoNested).FPaSecond := ASeed + 24;
    TPaHolder.TPaNested(LPaoNested).FPaNested := ASeed + 25;
    Inc(GPaoSink, LPaoBase.FPaOtherBase + LPaoNested.FPaOtherBase); // PA-BP: locals
  finally
    LPaoNested.Free;
    LPaoBase.Free;
  end;
  if GPaoSink = -1 then
    Writeln('PaoNever');
end;

end.
