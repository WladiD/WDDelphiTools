unit DebugTarget.Numbers.Plain;

// Fixture unit for Test.DPT.Numbers: a class of a unit compiled without
// debug information. The symbol file has no type definitions for it, so
// its properties are known from the run-time type information of the
// running object alone -- where they are, and whether they are strings.

{$D-}
{$L-}
{$Y-}

interface

type
  TNuPlain = class
  private
    FNpCount: Integer;
    FNpText : string;
    function GetNpTwice: Integer;
  public
    constructor Create(ASeed: Integer);
    property NpCount: Integer read FNpCount;
    property NpText: string read FNpText;
    property NpTwice: Integer read GetNpTwice;
  end;

implementation

uses

  System.SysUtils;

constructor TNuPlain.Create(ASeed: Integer);
begin
  inherited Create;
  FNpCount := ASeed * 3;
  FNpText := 'plain' + IntToStr(ASeed);
end;

function TNuPlain.GetNpTwice: Integer;
begin
  Result := FNpCount * 2;
end;

end.
