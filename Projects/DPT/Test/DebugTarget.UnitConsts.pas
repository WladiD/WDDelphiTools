unit DebugTarget.UnitConsts;

// Fixture unit for Test.DPT.Rsm.FieldTypes: a unit that declares
// constants and no type. No class, record or enumeration of its own says
// which type number its first type definition has, which is the case the
// units of constants of a large program are in (Tfw.Ah.Typ,
// Base.Db.Field.Constants and 37 more of TFW, 64-bit).
//
// The sections initialization and finalization are here on purpose: in a
// 64-bit program each of them has a record for its unwind data, and the
// last of these records stands directly in front of the unit's type
// definitions. Its last bytes follow the grammar of the definition of a
// pointer.
//
// Do not declare a type or a constant of a structured type here: the
// first two definitions of the unit must stay a subrange and the integer
// type that is its base.

{$O-}
{$D+}

interface

const
  UcLimit = 12;

resourcestring
  UcHint = 'A text of the unit of constants';

var
  UcCount: Integer;

implementation

initialization
  UcCount := UcLimit;

finalization
  UcCount := 0;

end.
