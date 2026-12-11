unit DebugTarget.SubRecords;

// Fixture for Test.DPT.Rsm.SubRecords: parameters and locals in the
// sub-record forms the scanner reads ($20 local, $21 value parameter, $22
// by-reference parameter; DPT.Rsm.Format.md §4.2 "Sub-record grammar"), in
// a unit whose own types need a 2-byte type number.
//
// Declared in a SEPARATE unit (see DebugTarget.IfaceProbe for the
// rationale). Breakpoint lines carry a trailing "// SR-BP: <name>" marker
// comment; the tests look the line up at run time. Keep each marker unique.
//
// Shapes exercised:
//
//   * TSrPad001 .. TSrPad200 only take up type numbers. A unit numbers its
//     imported types first and its own types behind them, so TSrPoint,
//     TSrCount and TSrShape get a number of 200 or more. Such a number is
//     written as a 2-byte varint whose second byte is odd -- the case the
//     width guessing of the scanner got wrong for a plain "var" local
//     (it took the second type byte for the start of a wide frame offset).
//     All types are declared in the IMPLEMENTATION section on purpose: the
//     program imports the interface types of the units it uses, and its own
//     types are numbered behind its imports. 200 more imports moved the
//     program's types out of the number range ($B80..$BFF, second byte $2E /
//     $2F) that a gate of the constant records and older pin tests relied
//     on; the gate is gone (DPT.Rsm.Format.md §4.6.1, §4.20).
//   * TSrShape.MoveBy -- Self, a const record (by reference), a scalar and
//     three "var"-block locals of the unit's own types.
//   * SrConstParams -- const value parameters (form $62 / $22).
//   * SrVarParams -- var / out parameters ($22 records).
//   * SrSum -- an open array as the FIRST parameter, followed by a scalar.
//     The array takes two registers (pointer and high index, the latter a
//     hidden parameter named "."), so the scalar is the third register
//     parameter.
//   * SrOptimized -- compiled with optimisation and without stack frames:
//     record locals addressed off ESP (non-negative offsets on Win32), a
//     "var"-block local and an inline variable the optimiser keeps in
//     registers, and a parameter with the register form.
//   * SrLeaf -- an optimised routine without calls, whose locals stay in
//     scratch registers.
//   * SrLabel / TSrShape.LabelOf / SrInner / SrOptLabel -- parameters behind
//     a hidden one: the pointer a string result is returned through, and
//     the parent frame of a nested routine. Win64 passes the hidden one in a
//     parameter register in front of the declared parameters.
//   * GSrSink / GSrOrigin -- unit-level variables: an uninitialised one
//     ($20 record, 1-byte type number) and an initialised one of the unit's
//     own record type ($27 record, 2-byte type number).
//   * GSrText / GSrCount / GSrSmall -- unit-level variables of imported
//     types whose number in this unit differs from the program's (string,
//     an Integer alias, ShortInt).

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure SubRecordsProbe;

implementation

type

  TSrPad001 = type Integer;
  TSrPad002 = type Integer;
  TSrPad003 = type Integer;
  TSrPad004 = type Integer;
  TSrPad005 = type Integer;
  TSrPad006 = type Integer;
  TSrPad007 = type Integer;
  TSrPad008 = type Integer;
  TSrPad009 = type Integer;
  TSrPad010 = type Integer;
  TSrPad011 = type Integer;
  TSrPad012 = type Integer;
  TSrPad013 = type Integer;
  TSrPad014 = type Integer;
  TSrPad015 = type Integer;
  TSrPad016 = type Integer;
  TSrPad017 = type Integer;
  TSrPad018 = type Integer;
  TSrPad019 = type Integer;
  TSrPad020 = type Integer;
  TSrPad021 = type Integer;
  TSrPad022 = type Integer;
  TSrPad023 = type Integer;
  TSrPad024 = type Integer;
  TSrPad025 = type Integer;
  TSrPad026 = type Integer;
  TSrPad027 = type Integer;
  TSrPad028 = type Integer;
  TSrPad029 = type Integer;
  TSrPad030 = type Integer;
  TSrPad031 = type Integer;
  TSrPad032 = type Integer;
  TSrPad033 = type Integer;
  TSrPad034 = type Integer;
  TSrPad035 = type Integer;
  TSrPad036 = type Integer;
  TSrPad037 = type Integer;
  TSrPad038 = type Integer;
  TSrPad039 = type Integer;
  TSrPad040 = type Integer;
  TSrPad041 = type Integer;
  TSrPad042 = type Integer;
  TSrPad043 = type Integer;
  TSrPad044 = type Integer;
  TSrPad045 = type Integer;
  TSrPad046 = type Integer;
  TSrPad047 = type Integer;
  TSrPad048 = type Integer;
  TSrPad049 = type Integer;
  TSrPad050 = type Integer;
  TSrPad051 = type Integer;
  TSrPad052 = type Integer;
  TSrPad053 = type Integer;
  TSrPad054 = type Integer;
  TSrPad055 = type Integer;
  TSrPad056 = type Integer;
  TSrPad057 = type Integer;
  TSrPad058 = type Integer;
  TSrPad059 = type Integer;
  TSrPad060 = type Integer;
  TSrPad061 = type Integer;
  TSrPad062 = type Integer;
  TSrPad063 = type Integer;
  TSrPad064 = type Integer;
  TSrPad065 = type Integer;
  TSrPad066 = type Integer;
  TSrPad067 = type Integer;
  TSrPad068 = type Integer;
  TSrPad069 = type Integer;
  TSrPad070 = type Integer;
  TSrPad071 = type Integer;
  TSrPad072 = type Integer;
  TSrPad073 = type Integer;
  TSrPad074 = type Integer;
  TSrPad075 = type Integer;
  TSrPad076 = type Integer;
  TSrPad077 = type Integer;
  TSrPad078 = type Integer;
  TSrPad079 = type Integer;
  TSrPad080 = type Integer;
  TSrPad081 = type Integer;
  TSrPad082 = type Integer;
  TSrPad083 = type Integer;
  TSrPad084 = type Integer;
  TSrPad085 = type Integer;
  TSrPad086 = type Integer;
  TSrPad087 = type Integer;
  TSrPad088 = type Integer;
  TSrPad089 = type Integer;
  TSrPad090 = type Integer;
  TSrPad091 = type Integer;
  TSrPad092 = type Integer;
  TSrPad093 = type Integer;
  TSrPad094 = type Integer;
  TSrPad095 = type Integer;
  TSrPad096 = type Integer;
  TSrPad097 = type Integer;
  TSrPad098 = type Integer;
  TSrPad099 = type Integer;
  TSrPad100 = type Integer;
  TSrPad101 = type Integer;
  TSrPad102 = type Integer;
  TSrPad103 = type Integer;
  TSrPad104 = type Integer;
  TSrPad105 = type Integer;
  TSrPad106 = type Integer;
  TSrPad107 = type Integer;
  TSrPad108 = type Integer;
  TSrPad109 = type Integer;
  TSrPad110 = type Integer;
  TSrPad111 = type Integer;
  TSrPad112 = type Integer;
  TSrPad113 = type Integer;
  TSrPad114 = type Integer;
  TSrPad115 = type Integer;
  TSrPad116 = type Integer;
  TSrPad117 = type Integer;
  TSrPad118 = type Integer;
  TSrPad119 = type Integer;
  TSrPad120 = type Integer;
  TSrPad121 = type Integer;
  TSrPad122 = type Integer;
  TSrPad123 = type Integer;
  TSrPad124 = type Integer;
  TSrPad125 = type Integer;
  TSrPad126 = type Integer;
  TSrPad127 = type Integer;
  TSrPad128 = type Integer;
  TSrPad129 = type Integer;
  TSrPad130 = type Integer;
  TSrPad131 = type Integer;
  TSrPad132 = type Integer;
  TSrPad133 = type Integer;
  TSrPad134 = type Integer;
  TSrPad135 = type Integer;
  TSrPad136 = type Integer;
  TSrPad137 = type Integer;
  TSrPad138 = type Integer;
  TSrPad139 = type Integer;
  TSrPad140 = type Integer;
  TSrPad141 = type Integer;
  TSrPad142 = type Integer;
  TSrPad143 = type Integer;
  TSrPad144 = type Integer;
  TSrPad145 = type Integer;
  TSrPad146 = type Integer;
  TSrPad147 = type Integer;
  TSrPad148 = type Integer;
  TSrPad149 = type Integer;
  TSrPad150 = type Integer;
  TSrPad151 = type Integer;
  TSrPad152 = type Integer;
  TSrPad153 = type Integer;
  TSrPad154 = type Integer;
  TSrPad155 = type Integer;
  TSrPad156 = type Integer;
  TSrPad157 = type Integer;
  TSrPad158 = type Integer;
  TSrPad159 = type Integer;
  TSrPad160 = type Integer;
  TSrPad161 = type Integer;
  TSrPad162 = type Integer;
  TSrPad163 = type Integer;
  TSrPad164 = type Integer;
  TSrPad165 = type Integer;
  TSrPad166 = type Integer;
  TSrPad167 = type Integer;
  TSrPad168 = type Integer;
  TSrPad169 = type Integer;
  TSrPad170 = type Integer;
  TSrPad171 = type Integer;
  TSrPad172 = type Integer;
  TSrPad173 = type Integer;
  TSrPad174 = type Integer;
  TSrPad175 = type Integer;
  TSrPad176 = type Integer;
  TSrPad177 = type Integer;
  TSrPad178 = type Integer;
  TSrPad179 = type Integer;
  TSrPad180 = type Integer;
  TSrPad181 = type Integer;
  TSrPad182 = type Integer;
  TSrPad183 = type Integer;
  TSrPad184 = type Integer;
  TSrPad185 = type Integer;
  TSrPad186 = type Integer;
  TSrPad187 = type Integer;
  TSrPad188 = type Integer;
  TSrPad189 = type Integer;
  TSrPad190 = type Integer;
  TSrPad191 = type Integer;
  TSrPad192 = type Integer;
  TSrPad193 = type Integer;
  TSrPad194 = type Integer;
  TSrPad195 = type Integer;
  TSrPad196 = type Integer;
  TSrPad197 = type Integer;
  TSrPad198 = type Integer;
  TSrPad199 = type Integer;
  TSrPad200 = type Integer;

  TSrPoint = record
    SrX: Integer;
    SrY: Integer;
  end;

  TSrCount = type Integer;

  TSrShape = class
  public
    FSrOrigin: TSrPoint;
    FSrScale : Integer;
    procedure MoveBy(const ADelta: TSrPoint; ASteps: Integer);
    function  LabelOf(AScale: Integer): string;
  end;

var
  GSrSink  : Integer;
  GSrOrigin: TSrPoint = (SrX: 1; SrY: 2);
  GSrText  : string;
  GSrCount : TSrCount;
  GSrSmall : ShortInt = -5;

procedure SrTouchPoint(var APoint: TSrPoint);
begin
  Inc(GSrSink, APoint.SrX + APoint.SrY);
end;

procedure TSrShape.MoveBy(const ADelta: TSrPoint; ASteps: Integer);
var
  LSrFrom : TSrPoint;
  LSrTo   : TSrPoint;
  LSrTotal: TSrCount;
begin
  LSrFrom := FSrOrigin;
  LSrTo.SrX := LSrFrom.SrX + ADelta.SrX * ASteps;
  LSrTo.SrY := LSrFrom.SrY + ADelta.SrY * ASteps;
  LSrTotal := LSrTo.SrX + LSrTo.SrY;
  FSrOrigin := LSrTo;
  Writeln('SrMoveBy ', LSrFrom.SrX, ' ', LSrTo.SrX, ' ', LSrTo.SrY, ' ', LSrTotal, ' ', ASteps); Flush(Output); // SR-BP: move-by
end;

procedure SrConstParams(const ACount: Integer; const ARatio: Double; const AText: string);
begin
  Writeln('SrConstParams ', ACount, ' ', ARatio:0:2, ' ', AText); Flush(Output); // SR-BP: const-params
end;

procedure SrVarParams(var ACount: Integer; var APoint: TSrPoint; out AText: string);
begin
  Inc(ACount);
  APoint.SrX := ACount;
  AText := 'sr';
  Writeln('SrVarParams ', ACount, ' ', APoint.SrX, ' ', AText); Flush(Output); // SR-BP: var-params
end;

function SrSum(const AItems: array of TSrPoint; AFactor: Integer): Integer;
var
  LSrIdx: Integer;
begin
  Result := 0;
  for LSrIdx := 0 to High(AItems) do
    Inc(Result, (AItems[LSrIdx].SrX + AItems[LSrIdx].SrY) * AFactor);
  Writeln('SrSum ', Result, ' ', AFactor); Flush(Output); // SR-BP: open-array
end;

/// <summary>
///   A string result is returned through a hidden pointer parameter. Win64
///   passes it in the first parameter register, in front of the declared
///   parameters, which therefore arrive one register later than their
///   position in the declaration says.
/// </summary>
function SrLabel(ACount: Integer; AScale: Integer): string;
begin
  Result := 'sr';
  if ACount < AScale then
    Result := Result + '<';
  Writeln('SrLabel ', ACount, ' ', AScale, ' ', Result); Flush(Output); // SR-BP: hidden-result
end;

/// <summary>
///   The same in a method: Self takes the first register, the hidden result
///   pointer the second on Win64, AScale the third.
/// </summary>
function TSrShape.LabelOf(AScale: Integer): string;
begin
  Result := 'shape';
  if AScale > FSrScale then
    Result := Result + '>';
  Writeln('SrLabelOf ', AScale, ' ', Result); Flush(Output); // SR-BP: method-result
end;

/// <summary>
///   A nested routine receives the frame of its parent as a hidden
///   parameter, on Win64 again in the first parameter register.
/// </summary>
procedure SrOuter(ABase: Integer);
var
  LSrOuterSum: Integer;

  procedure SrInner(AStep: Integer);
  begin
    Inc(LSrOuterSum, AStep + ABase);
    Writeln('SrInner ', AStep, ' ', LSrOuterSum); Flush(Output); // SR-BP: nested
  end;

begin
  LSrOuterSum := 0;
  SrInner(7);
  Inc(GSrSink, LSrOuterSum);
end;

{$IFOPT W+}{$DEFINE SR_OPTIMIZED_W_ON}{$ENDIF}
{$IFOPT O-}{$DEFINE SR_OPTIMIZED_O_OFF}{$ENDIF}
{$STACKFRAMES OFF}{$OPTIMIZATION ON}
function SrOptimized(ASeed: Integer): Integer;
var
  LSrBoxA : TSrPoint;
  LSrBoxB : TSrPoint;
  LSrCount: TSrCount;
begin
  LSrBoxA.SrX := ASeed * 3;
  LSrBoxA.SrY := ASeed * 5;
  LSrBoxB.SrX := ASeed * 7;
  LSrBoxB.SrY := ASeed * 11;
  SrTouchPoint(LSrBoxA);
  SrTouchPoint(LSrBoxB);
  LSrCount := ASeed * 13;
  var LSrInline: Integer := ASeed * 17;
  Writeln('SrOptimized ', LSrBoxA.SrX, ' ', LSrBoxB.SrY); Flush(Output); // SR-BP: optimized
  Result := LSrCount + LSrInline + LSrBoxA.SrX + LSrBoxB.SrY + ASeed;
end;

/// <summary>
///   A leaf under the same switches: it calls nothing, so the optimiser can
///   keep its locals in the scratch registers (EDX / ECX on Win32), which a
///   routine with calls never does. Both locals are still needed behind the
///   marker line.
/// </summary>
function SrLeaf(ASeed: Integer): Integer;
var
  LSrLeafA: Integer;
  LSrLeafB: Integer;
begin
  LSrLeafA := ASeed * 3;
  LSrLeafB := LSrLeafA + ASeed * 5;
  Result := LSrLeafA xor LSrLeafB; // SR-BP: leaf
  Result := Result + LSrLeafA * LSrLeafB + ASeed;
end;

/// <summary>
///   A string function under the same switches: the hidden result pointer
///   and a parameter the optimiser keeps in a register.
/// </summary>
function SrOptLabel(ASeed: Integer): string;
begin
  Result := 'opt';
  if ASeed > 3 then
    Result := Result + '+';
  Writeln('SrOptLabel ', ASeed, ' ', Result); Flush(Output); // SR-BP: opt-result
  if ASeed > 100 then
    Result := Result + '!';
end;
{$IFDEF SR_OPTIMIZED_O_OFF}{$OPTIMIZATION OFF}{$UNDEF SR_OPTIMIZED_O_OFF}{$ENDIF}
{$IFDEF SR_OPTIMIZED_W_ON}{$STACKFRAMES ON}{$UNDEF SR_OPTIMIZED_W_ON}{$ENDIF}

procedure SubRecordsProbe;
var
  Count: Integer;
  Delta: TSrPoint;
  Point: TSrPoint;
  Shape: TSrShape;
  Text : string;
begin
  GSrText := 'unit text';
  GSrCount := 4711;
  Shape := TSrShape.Create;
  try
    Shape.FSrOrigin.SrX := 10;
    Shape.FSrOrigin.SrY := 20;
    Delta.SrX := 3;
    Delta.SrY := 4;
    Shape.MoveBy(Delta, 5);
    SrConstParams(7, 2.5, 'seven');
    Count := 41;
    Point.SrX := 0;
    Point.SrY := 0;
    SrVarParams(Count, Point, Text);
    Inc(GSrSink, SrSum([Delta, Shape.FSrOrigin], 6));
    Inc(GSrSink, SrOptimized(9));
    Inc(GSrSink, SrLeaf(9));
    Text := SrLabel(12, 34);
    Text := Text + Shape.LabelOf(56);
    SrOuter(100);
    Text := Text + SrOptLabel(9);
    Inc(GSrSink, GSrOrigin.SrX + GSrOrigin.SrY);
    Writeln('SrDone ', GSrSink, ' ', Text, ' ', GSrText, ' ', GSrCount, ' ', GSrSmall); Flush(Output);
  finally
    Shape.Free;
  end;
end;

end.
