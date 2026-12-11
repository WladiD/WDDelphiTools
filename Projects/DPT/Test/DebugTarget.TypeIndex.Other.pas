unit DebugTarget.TypeIndex.Other;

// Second fixture unit for Test.DPT.Rsm.TypeIndex; see DebugTarget.TypeIndex
// for what the pair is for. Breakpoint lines carry a trailing
// "// TI-BP: <name>" marker comment, unique across both units.
//
// Declared here:
//
//   * TTioPoint / PTioPoint / TTioPointRef / TTioShape / TTioColor -- a
//     record, the pointer type named after it, a pointer type that is NOT
//     named after it, a class and an enum, all used by variables of
//     DebugTarget.TypeIndex.
//   * TTioWide -- a second record with fields of the same names as
//     TTioPoint at other offsets, so that a field name alone does not say
//     which record a pointer leads to.
//   * GTiShared / GTiHidden -- unit-level variables DebugTarget.TypeIndex
//     declares too, with other types (interface and implementation
//     section).
//   * GTiOnlyOther -- a unit-level variable DebugTarget.TypeIndex reads,
//     i.e. imports.
//   * TiTotal -- a unit-level variable here, a frame local of a routine
//     there; TiCounter the other way round.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TTioColor = (tiocRed, tiocGreen, tiocBlue);

  TTioPoint = record
    TioX: Integer;
    TioY: Integer;
  end;

  PTioPoint = ^TTioPoint;

  TTioPointRef = ^TTioPoint;

  TTioWide = record
    TioPad: Int64;
    TioX  : Integer;
    TioY  : Integer;
  end;

  TTioShape = class
  private
    FTioColor: TTioColor;
    FTioSides: Integer;
  public
    constructor Create(ASides: Integer; AColor: TTioColor);
    function Weight: Integer;
  end;

var
  GTiOnlyOther: TTioColor;
  GTiPicked   : TTioColor;
  GTiShared   : string;
  TiTotal     : TTioColor;

procedure TypeIndexOtherProbe(ASeed: Integer);

implementation

uses

  System.SysUtils;

var
  GTiHidden: Double;
  GTioSink : Integer;
  GTioWide : TTioWide;

{ TTioShape }

constructor TTioShape.Create(ASides: Integer; AColor: TTioColor);
begin
  inherited Create;
  FTioSides := ASides;
  FTioColor := AColor;
end;

function TTioShape.Weight: Integer;
begin
  Result := FTioSides * 10 + Ord(FTioColor);
end;

procedure TioGlobals(ASeed: Integer);
begin
  GTiShared := 'shared' + IntToStr(ASeed);
  GTiHidden := ASeed + 0.5;
  GTiOnlyOther := TTioColor(ASeed mod 3);
  TiTotal := TTioColor((ASeed + 1) mod 3);
  GTiPicked := TTioColor(ASeed mod 2);
  GTioWide.TioPad := ASeed;
  GTioWide.TioX := ASeed + 1;
  GTioWide.TioY := ASeed + 2;
  Inc(GTioSink, GTioWide.TioX + GTioWide.TioY);
  Writeln('TioGlobals ', GTiShared, ' ', GTiHidden:0:1, ' ', Ord(GTiOnlyOther), ' ', Ord(TiTotal)); Flush(Output); // TI-BP: other-globals
end;

procedure TioShadowLocals(ASeed: Integer);
var
  TiCounter: string;
begin
  TiCounter := 'other' + IntToStr(ASeed);
  Inc(GTioSink, Length(TiCounter));
  Writeln('TioShadowLocals ', TiCounter); Flush(Output); // TI-BP: other-shadow
end;

procedure TypeIndexOtherProbe(ASeed: Integer);
begin
  TioGlobals(ASeed);
  TioShadowLocals(ASeed + 2);
end;

end.
