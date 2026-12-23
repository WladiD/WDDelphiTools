unit DebugTarget.Attributes;

// Fixture unit for Test.DPT.Rsm.TypeDefs: attributes in numbers a
// unit-test framework produces. The type definition of a class lists the
// attributes of each member behind it, with a count in front and per
// attribute the count of its arguments; a reader that takes a large count
// for a chance hit loses the definitions of the whole unit.
//
// Declared here:
//
//   * AtCaseAttribute -- one case of a test method, two strings.
//   * AtWideAttribute -- an attribute whose constructor takes twenty
//     numbers.
//   * TAtCases -- its method Check carries twenty AtCase attributes.
//   * TAtWide -- its method Run carries one AtWide attribute.
//   * AttributesProbe -- the routine DebugTarget.dpr calls.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  AtCaseAttribute = class(TCustomAttribute)
  private
    FName  : String;
    FValues: String;
  public
    constructor Create(const AName, AValues: String);
  end;

  AtWideAttribute = class(TCustomAttribute)
  private
    FSum: Integer;
  public
    constructor Create(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20: Integer);
  end;

  TAtCases = class
  private
    FChecked: Integer;
    FLast   : String;
  public
    [AtCase('01', '1,1')]
    [AtCase('02', '2,4')]
    [AtCase('03', '3,9')]
    [AtCase('04', '4,16')]
    [AtCase('05', '5,25')]
    [AtCase('06', '6,36')]
    [AtCase('07', '7,49')]
    [AtCase('08', '8,64')]
    [AtCase('09', '9,81')]
    [AtCase('10', '10,100')]
    [AtCase('11', '11,121')]
    [AtCase('12', '12,144')]
    [AtCase('13', '13,169')]
    [AtCase('14', '14,196')]
    [AtCase('15', '15,225')]
    [AtCase('16', '16,256')]
    [AtCase('17', '17,289')]
    [AtCase('18', '18,324')]
    [AtCase('19', '19,361')]
    [AtCase('20', '20,400')]
    procedure Check(const AValues: String);
  end;

  TAtWide = class
  private
    FRuns: Integer;
  public
    [AtWide(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20)]
    procedure Run;
  end;

procedure AttributesProbe(ASeed: Integer);

implementation

var
  GAtSink: Integer;

{ AtCaseAttribute }

constructor AtCaseAttribute.Create(const AName, AValues: String);
begin
  inherited Create;
  FName := AName;
  FValues := AValues;
end;

{ AtWideAttribute }

constructor AtWideAttribute.Create(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20: Integer);
begin
  inherited Create;
  FSum := A1 + A20;
end;

{ TAtCases }

procedure TAtCases.Check(const AValues: String);
begin
  Inc(FChecked);
  FLast := AValues;
end;

{ TAtWide }

procedure TAtWide.Run;
begin
  Inc(FRuns);
end;

procedure AttributesProbe(ASeed: Integer);
var
  LCases: TAtCases;
  LWide : TAtWide;
begin
  LCases := TAtCases.Create;
  LWide := TAtWide.Create;
  try
    LCases.Check('seed');
    LWide.Run;
    Inc(GAtSink, LCases.FChecked + LWide.FRuns + ASeed);
  finally
    LWide.Free;
    LCases.Free;
  end;
  if GAtSink = -1 then
    Writeln('attributes ', GAtSink);
end;

end.
