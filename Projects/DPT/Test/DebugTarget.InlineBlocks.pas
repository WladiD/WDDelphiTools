unit DebugTarget.InlineBlocks;

// Fixture unit for Test.DPT.InlineBlocks: inline variables that several
// blocks of one routine declare under the same name. None of them is
// captured by an anonymous method, so each is a local of the routine --
// and the routine has two locals of one name.
//
// Declared here:
//
//   * IbSiblings -- two blocks side by side, each with a variable
//     LIbTwin, of another type and with another value; a line between
//     the blocks belongs to neither.
//   * IbNested -- a block in a block, each with a variable of its own,
//     and a third block that declares the name of the innermost again.
//   * IbLoops -- two for loops with a loop variable of the same name and
//     type.
//   * IbRecords -- two blocks side by side, each with a variable LIbRec
//     of another record type; both types have a field B, at another
//     offset and of another type.
//   * IbMany -- seventy inline variables declared one after the other in
//     one statement list: seventy blocks, each inside the one before.
//   * IbHandlers -- two exception handlers that each name their exception
//     variable E: two locals of one name as well, but no inline
//     variables. The probe calls it twice, once for each handler.
//   * IbLoopForms -- four for loops with a loop variable LIbItem: counting
//     down, over an array, over a string, counting up; each with a body
//     in begin/end, the last with an inline variable of its own
//     (LIbBody). A line between two loops and one behind the last belong
//     to none.
//   * IbLoopEnumerator -- two for-in loops over a list, whose enumerator
//     is an object the loop frees; the first with a single statement as
//     its body.
//   * IbLoopNested -- a loop in a loop, each with a single statement as
//     its body, inside a while loop; and a for loop written on one line
//     (LIbOne).
//   * IbRegisters -- compiled with optimisation: the inline variables
//     live in registers. Two loops with LIbReg, two blocks with LIbTemp.
//   * IbLoopLines -- two loops with LIbHop, the first written on one
//     line.
//   * IbRegisterLines -- the same with LIbJump, compiled with
//     optimisation.
//
// Every loop runs once, so a breakpoint in a body is reached once.
//   * InlineBlocksProbe -- the routine DebugTarget.dpr calls. Its argument
//     is the seed every value the tests expect follows from.
//
// A block in a block cannot declare the name of the enclosing block's
// variable again (E2004), so two inline variables of one name always
// stand in blocks side by side.
//
// The Int64 variables have a value beyond 32 bits (IbHigh), so a read
// with the type of the namesake in the other block shows.
//
// Breakpoint lines carry a trailing "// IB-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure InlineBlocksProbe(ASeed: Integer);

implementation

uses

  System.Classes,
  System.SysUtils;

const
  IbHigh = Int64($100000000);

type
  TIbFirst = record
    A: Integer;
    B: Integer;
  end;

  TIbSecond = record
    B: Int64;
    C: Integer;
  end;

var
  GIbSink: Integer;

function IbSiblings(ASeed: Integer): Integer;
begin
  Result := 0; // IB-BP: sibling ahead
  if ASeed > 0 then
  begin
    var LIbTwin: Integer := ASeed + 11;
    Inc(Result, LIbTwin); // IB-BP: sibling first
  end;
  Inc(Result, ASeed); // IB-BP: sibling between
  if ASeed > 1 then
  begin
    var LIbTwin: Int64 := Int64(ASeed) + 12 + IbHigh;
    Inc(Result, Integer(LIbTwin)); // IB-BP: sibling second
  end;
end;

function IbNested(ASeed: Integer): Integer;
begin
  Result := 0;
  if ASeed > 0 then
  begin
    var LIbOuter: Integer := ASeed + 21;
    if ASeed > 1 then
    begin
      var LIbInner: Integer := ASeed + 22;
      Inc(Result, LIbOuter + LIbInner); // IB-BP: nested inner
    end;
    Inc(Result, LIbOuter); // IB-BP: nested outer
  end;
  if ASeed > 2 then
  begin
    var LIbInner: Int64 := Int64(ASeed) + 23 + IbHigh;
    Inc(Result, Integer(LIbInner)); // IB-BP: nested sibling
  end;
end;

function IbLoops(ASeed: Integer): Integer;
begin
  Result := 0;
  for var LIbIndex: Integer := ASeed + 31 to ASeed + 31 do
    Inc(Result, LIbIndex); // IB-BP: loop first
  for var LIbIndex: Integer := ASeed + 32 to ASeed + 32 do
    Inc(Result, LIbIndex); // IB-BP: loop second
end;

function IbRecords(ASeed: Integer): Integer;
begin
  Result := 0;
  if ASeed > 0 then
  begin
    var LIbRec: TIbFirst;
    LIbRec.A := ASeed + 41;
    LIbRec.B := ASeed + 42;
    Inc(Result, LIbRec.A + LIbRec.B); // IB-BP: record first
  end;
  if ASeed > 1 then
  begin
    var LIbRec: TIbSecond;
    LIbRec.B := Int64(ASeed) + 43 + IbHigh;
    LIbRec.C := ASeed + 44;
    Inc(Result, Integer(LIbRec.B) + LIbRec.C); // IB-BP: record second
  end;
end;

function IbMany(ASeed: Integer): Integer;
begin
  var LIbM01: Integer := ASeed + 1;
  var LIbM02: Integer := ASeed + 2;
  var LIbM03: Integer := ASeed + 3;
  var LIbM04: Integer := ASeed + 4;
  var LIbM05: Integer := ASeed + 5;
  var LIbM06: Integer := ASeed + 6;
  var LIbM07: Integer := ASeed + 7;
  var LIbM08: Integer := ASeed + 8;
  var LIbM09: Integer := ASeed + 9;
  var LIbM10: Integer := ASeed + 10;
  var LIbM11: Integer := ASeed + 11;
  var LIbM12: Integer := ASeed + 12;
  var LIbM13: Integer := ASeed + 13;
  var LIbM14: Integer := ASeed + 14;
  var LIbM15: Integer := ASeed + 15;
  var LIbM16: Integer := ASeed + 16;
  var LIbM17: Integer := ASeed + 17;
  var LIbM18: Integer := ASeed + 18;
  var LIbM19: Integer := ASeed + 19;
  var LIbM20: Integer := ASeed + 20;
  var LIbM21: Integer := ASeed + 21;
  var LIbM22: Integer := ASeed + 22;
  var LIbM23: Integer := ASeed + 23;
  var LIbM24: Integer := ASeed + 24;
  var LIbM25: Integer := ASeed + 25;
  var LIbM26: Integer := ASeed + 26;
  var LIbM27: Integer := ASeed + 27;
  var LIbM28: Integer := ASeed + 28;
  var LIbM29: Integer := ASeed + 29;
  var LIbM30: Integer := ASeed + 30;
  var LIbM31: Integer := ASeed + 31;
  var LIbM32: Integer := ASeed + 32;
  var LIbM33: Integer := ASeed + 33;
  var LIbM34: Integer := ASeed + 34;
  var LIbM35: Integer := ASeed + 35;
  var LIbM36: Integer := ASeed + 36;
  var LIbM37: Integer := ASeed + 37;
  var LIbM38: Integer := ASeed + 38;
  var LIbM39: Integer := ASeed + 39;
  var LIbM40: Integer := ASeed + 40;
  var LIbM41: Integer := ASeed + 41;
  var LIbM42: Integer := ASeed + 42;
  var LIbM43: Integer := ASeed + 43;
  var LIbM44: Integer := ASeed + 44;
  var LIbM45: Integer := ASeed + 45;
  var LIbM46: Integer := ASeed + 46;
  var LIbM47: Integer := ASeed + 47;
  var LIbM48: Integer := ASeed + 48;
  var LIbM49: Integer := ASeed + 49;
  var LIbM50: Integer := ASeed + 50;
  var LIbM51: Integer := ASeed + 51;
  var LIbM52: Integer := ASeed + 52;
  var LIbM53: Integer := ASeed + 53;
  var LIbM54: Integer := ASeed + 54;
  var LIbM55: Integer := ASeed + 55;
  var LIbM56: Integer := ASeed + 56;
  var LIbM57: Integer := ASeed + 57;
  var LIbM58: Integer := ASeed + 58;
  var LIbM59: Integer := ASeed + 59;
  var LIbM60: Integer := ASeed + 60;
  var LIbM61: Integer := ASeed + 61;
  var LIbM62: Integer := ASeed + 62;
  var LIbM63: Integer := ASeed + 63;
  var LIbM64: Integer := ASeed + 64;
  var LIbM65: Integer := ASeed + 65;
  var LIbM66: Integer := ASeed + 66;
  var LIbM67: Integer := ASeed + 67;
  var LIbM68: Integer := ASeed + 68;
  var LIbM69: Integer := ASeed + 69;
  var LIbM70: Integer := ASeed + 70;
  Result := LIbM01 + LIbM02 + LIbM03 + LIbM04 + LIbM05 + LIbM06 + LIbM07 + LIbM08 +
    LIbM09 + LIbM10 + LIbM11 + LIbM12 + LIbM13 + LIbM14 + LIbM15 + LIbM16 +
    LIbM17 + LIbM18 + LIbM19 + LIbM20 + LIbM21 + LIbM22 + LIbM23 + LIbM24 +
    LIbM25 + LIbM26 + LIbM27 + LIbM28 + LIbM29 + LIbM30 + LIbM31 + LIbM32 +
    LIbM33 + LIbM34 + LIbM35 + LIbM36 + LIbM37 + LIbM38 + LIbM39 + LIbM40 +
    LIbM41 + LIbM42 + LIbM43 + LIbM44 + LIbM45 + LIbM46 + LIbM47 + LIbM48 +
    LIbM49 + LIbM50 + LIbM51 + LIbM52 + LIbM53 + LIbM54 + LIbM55 + LIbM56 +
    LIbM57 + LIbM58 + LIbM59 + LIbM60 + LIbM61 + LIbM62 + LIbM63 + LIbM64 +
    LIbM65 + LIbM66 + LIbM67 + LIbM68 + LIbM69 + LIbM70;
end;

// The exception classes are those DebugTarget.dpr raises anyway, so that
// a session which runs past this probe meets no new kind of exception.
function IbHandlers(ASeed: Integer; ASecond: Boolean): Integer;
begin
  Result := 0;
  try
    if ASecond then
      raise Exception.Create(IntToStr(ASeed + 62))
    else
      raise EAbort.Create(IntToStr(ASeed + 61));
  except
    on E: EAbort do
      Inc(Result, Length(E.Message)); // IB-BP: handler first
    on E: Exception do
      Inc(Result, Length(E.Message)); // IB-BP: handler second
  end;
end;

function IbLoopForms(ASeed: Integer): Integer;
var
  LIbText  : String;
  LIbValues: array[0..0] of Integer;
begin
  Result := 0;
  LIbValues[0] := ASeed + 72;
  LIbText := Chr(Ord('a') + ASeed mod 26);
  for var LIbItem: Integer := ASeed + 71 downto ASeed + 71 do
  begin
    Inc(Result, LIbItem); // IB-BP: form downto
  end;
  Inc(Result); // IB-BP: form between
  for var LIbItem: Integer in LIbValues do
  begin
    Inc(Result, LIbItem); // IB-BP: form in array
  end;
  for var LIbItem: Char in LIbText do
  begin
    Inc(Result, Ord(LIbItem)); // IB-BP: form in string
  end;
  for var LIbItem: Integer := ASeed + 73 to ASeed + 73 do
  begin
    var LIbBody: Integer := LIbItem + 1;
    Inc(Result, LIbBody); // IB-BP: form body
  end;
  Inc(Result); // IB-BP: form behind
end;

function IbLoopEnumerator(ASeed: Integer): Integer;
var
  LIbList: TStringList;
begin
  Result := 0;
  LIbList := TStringList.Create;
  try
    LIbList.Add(IntToStr(ASeed + 75));
    for var LIbLine: String in LIbList do
      Inc(Result, Length(LIbLine)); // IB-BP: enum first
    LIbList[0] := IntToStr(ASeed + 76); // IB-BP: enum between
    for var LIbLine: String in LIbList do
    begin
      Inc(Result, Length(LIbLine)); // IB-BP: enum second
    end;
  finally
    LIbList.Free;
  end;
end;

function IbLoopNested(ASeed: Integer): Integer;
var
  LIbRound: Integer;
begin
  Result := 0;
  LIbRound := 0;
  while LIbRound < 1 do
  begin
    for var LIbStep: Integer := ASeed + 77 to ASeed + 77 do
      for var LIbDeep: Integer := ASeed + 78 to ASeed + 78 do
        Inc(Result, LIbStep + LIbDeep); // IB-BP: nested loop body
    Inc(LIbRound); // IB-BP: nested loop behind
  end;
  for var LIbOne: Integer := ASeed + 79 to ASeed + 79 do Inc(Result, LIbOne); // IB-BP: one line
  Inc(Result); // IB-BP: one line behind
end;

{$O+}
function IbRegisters(ASeed: Integer): Integer;
begin
  Result := 0;
  for var LIbReg: Integer := ASeed + 81 to ASeed + 81 do
    Inc(Result, LIbReg); // IB-BP: register first
  for var LIbReg: Integer := ASeed + 84 to ASeed + 84 do
    Inc(Result, LIbReg * 2); // IB-BP: register second
  if ASeed > 0 then
  begin
    var LIbTemp: Integer := ASeed + 87;
    Inc(Result, LIbTemp);
    Inc(Result, LIbTemp xor 1); // IB-BP: register block first
  end;
  if ASeed > 1 then
  begin
    var LIbTemp: Int64 := Int64(ASeed) + 88 + IbHigh;
    Inc(Result, Integer(LIbTemp));
    Inc(Result, Integer(LIbTemp shr 3)); // IB-BP: register block second
  end;
end;
{$O-}

function IbLoopLines(ASeed: Integer): Integer;
begin
  Result := 0;
  for var LIbHop: Integer := ASeed + 91 to ASeed + 91 do Inc(Result, LIbHop); // IB-BP: hop one line
  for var LIbHop: Integer := ASeed + 92 to ASeed + 92 do
    Inc(Result, LIbHop); // IB-BP: hop second
end;

{$O+}
function IbRegisterLines(ASeed: Integer): Integer;
begin
  Result := 0;
  for var LIbJump: Integer := ASeed + 93 to ASeed + 93 do Inc(Result, LIbJump);
  for var LIbJump: Integer := ASeed + 94 to ASeed + 94 do
    Inc(Result, LIbJump * 2); // IB-BP: jump second
end;
{$O-}

procedure InlineBlocksProbe(ASeed: Integer);
begin
  Inc(GIbSink, IbSiblings(ASeed));
  Inc(GIbSink, IbNested(ASeed));
  Inc(GIbSink, IbLoops(ASeed));
  Inc(GIbSink, IbRecords(ASeed));
  Inc(GIbSink, IbMany(ASeed));
  Inc(GIbSink, IbHandlers(ASeed, False));
  Inc(GIbSink, IbHandlers(ASeed, True));
  Inc(GIbSink, IbLoopForms(ASeed));
  Inc(GIbSink, IbLoopEnumerator(ASeed));
  Inc(GIbSink, IbLoopNested(ASeed));
  Inc(GIbSink, IbRegisters(ASeed));
  Inc(GIbSink, IbLoopLines(ASeed));
  Inc(GIbSink, IbRegisterLines(ASeed));
  if GIbSink = -1 then
    Writeln('IbNever');
  Writeln('IbDone');
end;

end.
