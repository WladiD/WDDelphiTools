unit DebugTarget.GenericInstances.Other;

// Second fixture unit for Test.DPT.Rsm.GenericInstances: instances of a
// generic type that another unit declares.
//
// Declared here:
//
//   * TGiBox<Word> -- an instance DebugTarget.GenericInstances does not
//     have. It is a type of this unit, named after the unit of the
//     generic type.
//   * TGiBox<Byte> -- an instance both units have. Each unit gives it a
//     type number of its own.
//   * TGioHost -- a class of this unit with a field of each.
//   * GenericInstancesOtherProbe -- the routine DebugTarget.dpr calls.
//
// Breakpoint lines carry a trailing "// GI-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.GenericInstances;

type
  TGioHost = class
  public
    FGioBytes: TGiBox<Byte>;
    FGioWords: TGiBox<Word>;
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function GioSum: Integer;
  end;

  /// Separate generic type sharing only the bare name TGiSameName with the
  /// one in DebugTarget.GenericInstances, used as the FindInstanceStruct
  /// cross-unit leakage guard.
  TGiSameName<T> = record
    GioOtherOnly: T;
  end;

procedure GenericInstancesOtherProbe(ASeed: Integer);

implementation

var
  GGioSink: Integer;

{ TGioHost }

constructor TGioHost.Create(ASeed: Integer);
begin
  inherited Create;
  FGioBytes := TGiBox<Byte>.Create(Byte(ASeed + 1), ASeed + 2, gicBlue);
  FGioWords := TGiBox<Word>.Create(Word(ASeed + 3), ASeed + 4, gicGreen);
end;

destructor TGioHost.Destroy;
begin
  FGioWords.Free;
  FGioBytes.Free;
  inherited;
end;

function TGioHost.GioSum: Integer;
begin
  Result := FGioBytes.FGiCount + FGioWords.FGiCount; // GI-BP: other fields
end;

procedure GenericInstancesOtherProbe(ASeed: Integer);
var
  LGioBytes: TGiBox<Byte>;
  LGioHost : TGioHost;
  LGioSame : TGiSameName<Byte>;
  LGioWords: TGiBox<Word>;
begin
  LGioBytes := TGiBox<Byte>.Create(Byte(ASeed + 5), ASeed + 6, gicGreen);
  LGioWords := TGiBox<Word>.Create(Word(ASeed + 7), ASeed + 8, gicBlue);
  LGioSame.GioOtherOnly := Byte(ASeed + 9);
  Inc(GGioSink, LGioSame.GioOtherOnly);
  LGioHost := TGioHost.Create(ASeed);
  try
    Inc(GGioSink, LGioBytes.FGiCount + LGioWords.FGiCount); // GI-BP: other locals
    Inc(GGioSink, LGioHost.GioSum);
  finally
    LGioHost.Free;
    LGioWords.Free;
    LGioBytes.Free;
  end;
  if GGioSink = -1 then
    Writeln('GioNever');
  Writeln('GioDone');
end;

end.
