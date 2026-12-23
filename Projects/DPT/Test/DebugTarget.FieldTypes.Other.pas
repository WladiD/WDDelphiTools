unit DebugTarget.FieldTypes.Other;

// Fixture unit for Test.DPT.Rsm.FieldTypes: types
// whose name says something else than their definition. A debugger that
// picks the reading of a value by the NAME of its type reads these wrong;
// the definition of the type says what they are.
//
// Declared here, and used by DebugTarget.FieldTypes under these names:
//
//   * TDate -- named like the floating-point type of System, and a record
//     of four bytes.
//   * AnsiString -- named like the single-byte string of System, and a
//     string of UTF-16 characters.
//   * TFtoLevel -- a subrange of one byte, declared in another unit than
//     the field that has it.
//   * FtoDate -- builds a TDate.
//
// The main program does not use this unit: there the two names would
// stand for these types as well, and a variable declared as AnsiString
// would be a string of UTF-16 characters.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TDate = record
    FtoDay  : Byte;
    FtoMonth: Byte;
    FtoYear : Word;
  end;

  AnsiString = type string;

  TFtoLevel = 0..5;

function FtoDate(ADay, AMonth, AYear: Integer): TDate;

implementation

function FtoDate(ADay, AMonth, AYear: Integer): TDate;
begin
  Result.FtoDay := Byte(ADay);
  Result.FtoMonth := Byte(AMonth);
  Result.FtoYear := Word(AYear);
end;

end.
