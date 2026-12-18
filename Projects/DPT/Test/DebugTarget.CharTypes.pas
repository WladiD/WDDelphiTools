unit DebugTarget.CharTypes;

// Fixture unit for Test.DPT.CharTypes: variables of the character types,
// which evaluate types by the name of their declared type.
//
// Declared here:
//
//   * TCtRecord -- a record with a Char and an AnsiChar between fields of
//     other widths, so a read with the wrong width shows.
//   * TCtHolder -- a class with fields of the three character types, a
//     TCtRecord and a method the test stops in.
//   * GCtWide, GCtAnsi, GCtRec -- unit variables.
//   * CtLocals -- locals of the three types, a record and a parameter.
//   * CharTypesProbe -- the routine DebugTarget.dpr calls. Its argument is
//     the seed every value the tests expect follows from (CtXxx below).
//
// The values cover a letter, a character beyond ASCII, one beyond 8 bits,
// a control character, the apostrophe and an AnsiChar beyond 127.
//
// Breakpoint lines carry a trailing "// CT-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure CharTypesProbe(ASeed: Integer);

implementation

type
  TCtRecord = record
    CtTag  : Byte;
    CtWide : Char;
    CtAnsi : AnsiChar;
    CtAfter: Word;
  end;

  TCtHolder = class
  private
    FCtBefore: Byte;
    FCtWide  : Char;
    FCtAnsi  : AnsiChar;
    FCtWChar : WideChar;
    FCtRec   : TCtRecord;
    FCtAfter : Integer;
  public
    constructor Create(ASeed: Integer);
    function CtSum: Integer;
  end;

var
  GCtWide: Char;
  GCtAnsi: AnsiChar;
  GCtRec : TCtRecord;
  GCtSink: Integer;

// The characters for a seed of 200: 'A', a-umlaut (228), the euro sign
// (8364), a tab (9), the apostrophe (39), 'a' and AnsiChar 200.
function CtLetter(ASeed: Integer): Char;
begin
  Result := Char(ASeed - 135);
end;

function CtUmlaut(ASeed: Integer): Char;
begin
  Result := Char(ASeed + 28);
end;

function CtEuro(ASeed: Integer): Char;
begin
  Result := Char(ASeed + 8164);
end;

function CtTab(ASeed: Integer): Char;
begin
  Result := Char(ASeed - 191);
end;

function CtApostrophe(ASeed: Integer): Char;
begin
  Result := Char(ASeed - 161);
end;

function CtAnsiLetter(ASeed: Integer): AnsiChar;
begin
  Result := AnsiChar(ASeed - 103);
end;

function CtAnsiHigh(ASeed: Integer): AnsiChar;
begin
  Result := AnsiChar(ASeed);
end;

{ TCtHolder }

constructor TCtHolder.Create(ASeed: Integer);
begin
  inherited Create;
  FCtBefore := Byte(ASeed + 1);
  FCtWide := CtUmlaut(ASeed);
  FCtAnsi := CtAnsiHigh(ASeed);
  FCtWChar := CtEuro(ASeed);
  FCtRec.CtTag := Byte(ASeed + 2);
  FCtRec.CtWide := CtLetter(ASeed);
  FCtRec.CtAnsi := CtAnsiLetter(ASeed);
  FCtRec.CtAfter := Word(ASeed + 3);
  FCtAfter := ASeed + 4;
end;

function TCtHolder.CtSum: Integer;
begin
  Result := Ord(FCtWide) + Ord(FCtAnsi) + Ord(FCtWChar) + Ord(FCtRec.CtWide) + FCtBefore + FCtAfter; // CT-BP: fields
end;

function CtLocals(ASeed: Integer; ACtParam: Char; ACtAnsiParam: AnsiChar): Integer;
var
  LCtBefore: Byte;
  LCtWide  : Char;
  LCtAnsi  : AnsiChar;
  LCtWChar : WideChar;
  LCtTab   : Char;
  LCtQuote : Char;
  LCtRec   : TCtRecord;
  LCtAfter : Word;
begin
  LCtBefore := Byte(ASeed + 5);
  LCtWide := CtLetter(ASeed);
  LCtAnsi := CtAnsiLetter(ASeed);
  LCtWChar := CtEuro(ASeed);
  LCtTab := CtTab(ASeed);
  LCtQuote := CtApostrophe(ASeed);
  LCtRec.CtTag := Byte(ASeed + 6);
  LCtRec.CtWide := CtUmlaut(ASeed);
  LCtRec.CtAnsi := CtAnsiHigh(ASeed);
  LCtRec.CtAfter := Word(ASeed + 7);
  LCtAfter := Word(ASeed + 8);
  Result := Ord(LCtWide) + Ord(LCtAnsi) + Ord(LCtWChar) + Ord(LCtTab) + Ord(LCtQuote) + Ord(LCtRec.CtWide);
  Result := Result + Ord(ACtParam) + Ord(ACtAnsiParam) + LCtBefore + LCtAfter; // CT-BP: locals
end;

procedure CharTypesProbe(ASeed: Integer);
var
  LCtHolder: TCtHolder;
begin
  GCtWide := CtEuro(ASeed);
  GCtAnsi := CtAnsiLetter(ASeed);
  GCtRec.CtTag := Byte(ASeed + 9);
  GCtRec.CtWide := CtTab(ASeed);
  GCtRec.CtAnsi := CtAnsiHigh(ASeed);
  GCtRec.CtAfter := Word(ASeed + 10);
  Inc(GCtSink, CtLocals(ASeed, CtUmlaut(ASeed), CtAnsiHigh(ASeed)));
  LCtHolder := TCtHolder.Create(ASeed);
  try
    Inc(GCtSink, LCtHolder.CtSum);
  finally
    LCtHolder.Free;
  end;
end;

end.
