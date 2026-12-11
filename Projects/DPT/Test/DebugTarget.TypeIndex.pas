unit DebugTarget.TypeIndex;

// Fixture for Test.DPT.Rsm.TypeIndex: what the debugger does with the type
// number of a variable beyond enums and built-in types (DPT.Rsm.Format.md,
// type index of a unit), and which variable a name stands for.
//
// Declared in SEPARATE units (see DebugTarget.IfaceProbe for the
// rationale). Breakpoint lines carry a trailing "// TI-BP: <name>" marker
// comment; the tests look the line up at run time. Keep each marker unique
// across this unit and DebugTarget.TypeIndex.Other.
//
// Shapes exercised:
//
//   * GTiShared / GTiHidden -- unit-level variables that
//     DebugTarget.TypeIndex.Other declares too, with other types. A name
//     stands for the variable of the unit the paused routine belongs to.
//   * TiCounter -- a unit-level variable here, a frame local of a routine
//     of the other unit; TiTotal the other way round. A frame local of
//     another routine is no candidate for a name.
//   * GTiOnlyOther -- read here, declared there: found through this unit's
//     import of it.
//   * TiLocals -- locals of a record, a class, an enum and two pointer
//     types of the other unit, and of a record of this unit. Their type
//     numbers are small and count within this unit; the same numbers are
//     other types in nearly every unit of the program.
//   * GTiPoint / GTiShape / GTiPair -- unit-level variables of such types;
//     GTiPtr a unit-level variable of a pointer type.
//   * TTiHolder -- a record whose first field is an object reference: its
//     first bytes are a valid instance pointer, yet the variable is a
//     record.
//   * GTiPicked -- declared by DebugTarget.TypeIndex.Other and by
//     DebugTarget.TypeIndex.Third; this unit refers to the first one by
//     its qualified name, so that is the one a bare name means here.
//   * TiKept -- a typed constant local to TiConstFirst and another one
//     local to TiConstSecond. Each has static storage like a unit-level
//     variable; the name stands for the one of the paused routine.
//   * TiOuterKept / TiNestedKept -- typed constants of a routine and of
//     the routine nested in it. The nested routine stands between the
//     outer routine's constant and the outer routine in the symbol file.
//   * GTiHandler / GTiNoHandler -- variables of a procedural type, one
//     assigned and one nil: a declared type that is neither a built-in
//     type nor an enumeration, record or class, so a bare evaluate has no
//     formatter for it and must say so.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.TypeIndex.Other,
  DebugTarget.TypeIndex.Third;

type
  TTiPair = record
    TiLeft : Integer;
    TiRight: Integer;
  end;

  TTiHolder = record
    TiShape: TTioShape;
    TiCount: Integer;
  end;

var
  GTiPair  : TTiPair;
  GTiPoint : TTioPoint;
  GTiPtr   : PTioPoint;
  GTiShape : TTioShape;
  GTiShared: Integer;
  TiCounter: Integer;

procedure TypeIndexProbe;

implementation

type
  TTiHandler = procedure(ASeed: Integer);

var
  GTiHandler  : TTiHandler;
  GTiHidden   : Integer;
  GTiNoHandler: TTiHandler;
  GTiSink     : Integer;

procedure TiHandle(ASeed: Integer);
begin
  Inc(GTiSink, ASeed);
end;

procedure TiInit(ASeed: Integer);
begin
  GTiHandler := TiHandle;
  GTiNoHandler := nil;
  GTiShared := ASeed;
  GTiHidden := ASeed + 1;
  TiCounter := ASeed + 2;
  GTiPoint.TioX := ASeed + 3;
  GTiPoint.TioY := ASeed + 4;
  GTiPair.TiLeft := ASeed + 5;
  GTiPair.TiRight := ASeed + 6;
  GTiShape := TTioShape.Create(ASeed + 7, tiocBlue);
  GTiPtr := @GTiPoint;
end;

procedure TiGlobals(ASeed: Integer);
begin
  Inc(GTiSink, ASeed + GTiShared + GTiHidden + TiCounter + Ord(GTiOnlyOther) +
    Ord(DebugTarget.TypeIndex.Other.GTiPicked));
  if Assigned(GTiHandler) then
    GTiHandler(ASeed);
  if Assigned(GTiNoHandler) then
    GTiNoHandler(ASeed);
  Writeln('TiGlobals ', GTiShared, ' ', GTiHidden, ' ', TiCounter, ' ', Ord(GTiOnlyOther)); Flush(Output); // TI-BP: globals
end;

procedure TiShadowLocals(ASeed: Integer);
var
  TiTotal: Integer;
begin
  TiTotal := ASeed * 3;
  Inc(GTiSink, TiTotal);
  Writeln('TiShadowLocals ', TiTotal); Flush(Output); // TI-BP: shadow
end;

procedure TiLocals(ASeed: Integer);
var
  LTiColor : TTioColor;
  LTiHolder: TTiHolder;
  LTiPair  : TTiPair;
  LTiPoint : TTioPoint;
  LTiPtr   : PTioPoint;
  LTiRef   : TTioPointRef;
  LTiShape : TTioShape;
begin
  LTiColor := TTioColor(ASeed mod 3);
  LTiPair.TiLeft := ASeed + 1;
  LTiPair.TiRight := ASeed + 2;
  LTiPoint.TioX := ASeed + 3;
  LTiPoint.TioY := ASeed + 4;
  LTiPtr := @LTiPoint;
  LTiRef := @GTiPoint;
  LTiShape := TTioShape.Create(ASeed + 5, LTiColor);
  LTiHolder.TiShape := LTiShape;
  LTiHolder.TiCount := ASeed + 6;
  try
    Inc(GTiSink, LTiPair.TiLeft + LTiPtr^.TioX + LTiRef^.TioY + LTiShape.Weight +
      LTiHolder.TiCount + GTiPtr^.TioX);
    Writeln('TiLocals ', Ord(LTiColor), ' ', LTiPair.TiRight, ' ', LTiPoint.TioY); Flush(Output); // TI-BP: locals
  finally
    LTiShape.Free;
  end;
end;

{$WRITEABLECONST ON}
procedure TiConstFirst(ASeed: Integer);
const
  TiKept: Integer = 0;
begin
  TiKept := ASeed + 100;
  Inc(GTiSink, TiKept);
  Writeln('TiConstFirst ', TiKept); Flush(Output); // TI-BP: const-first
end;

procedure TiConstSecond(ASeed: Integer);
const
  TiKept: Integer = 0;
begin
  TiKept := ASeed + 200;
  Inc(GTiSink, TiKept);
  Writeln('TiConstSecond ', TiKept); Flush(Output); // TI-BP: const-second
end;

procedure TiConstOuter(ASeed: Integer);
const
  TiOuterKept: Integer = 0;

  procedure TiConstNested(AInner: Integer);
  const
    TiNestedKept: Integer = 0;
  begin
    TiNestedKept := AInner + 400;
    Inc(GTiSink, TiNestedKept);
    Writeln('TiConstNested ', TiNestedKept); Flush(Output); // TI-BP: const-nested
  end;

begin
  TiOuterKept := ASeed + 300;
  TiConstNested(ASeed + 1);
  Inc(GTiSink, TiOuterKept);
  Writeln('TiConstOuter ', TiOuterKept); Flush(Output); // TI-BP: const-outer
end;
{$WRITEABLECONST OFF}

procedure TypeIndexProbe;
begin
  TiInit(40);
  TypeIndexOtherProbe(7);
  TypeIndexThirdProbe(3);
  TiGlobals(1);
  TiShadowLocals(5);
  TiLocals(20);
  TiConstFirst(8);
  TiConstSecond(9);
  TiConstOuter(11);
  GTiShape.Free;
  Writeln('TiDone ', GTiSink); Flush(Output);
end;

end.
