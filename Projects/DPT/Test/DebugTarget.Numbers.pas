unit DebugTarget.Numbers;

// Fixture unit for Test.DPT.Numbers: numbers a debugger shows wrong when
// it knows how wide they are and no more. An integer of four or eight
// bytes is signed or not -- the lower bound of its type says so --, a
// floating-point number of six bytes is a Real48, and Extended is ten
// bytes wide in a 32-bit program and a Double in a 64-bit one.
//
// Declared here:
//
//   * TNuHandle, TNuRange -- unsigned types of the unit's own: a new type
//     of Cardinal and a subrange that reaches beyond High(Integer).
//   * TNuRecord -- a record with numbers of each kind, as a field and as
//     a local. NuBefore and NuAfter stand around them.
//   * TNuHolder -- a class with a field of each kind. Every unsigned
//     value has its highest bit set; the signed ones beside them are
//     negative and have to stay so. NuCalc, NuCalcHuge and NuRatio are
//     properties a method reads -- the last one returns a Double, which
//     comes back in a floating-point register --, Nu...Prop are
//     properties that read a field; all are public, so the class has
//     run-time type information for them. FNuByteNext stands directly
//     behind FNuByte: reading more than the one byte of NuByteProp takes
//     it along.
//     FNuExt80 holds the ten bytes of the 80-bit format on either
//     platform (NuExtended80Of). FNuPlain is an object of a class the
//     symbol file has no type definitions for
//     (DebugTarget.Numbers.Plain). Check is the routine the tests pause
//     in.
//   * GNu... -- unit variables of some of the types.
//   * NuLocals -- a routine with locals of some of the types.
//   * NumbersProbe -- the routine DebugTarget.dpr calls. Every value
//     follows from its argument.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.Numbers.Plain;

type
  TNuHandle = type Cardinal;
  TNuRange = 0..3000000000;
  TNuExt80 = array[0..9] of Byte;

  TNuRecord = record
    NuBefore: Integer;
    NuBig   : Cardinal;
    NuHuge  : UInt64;
    NuMinus : Int64;
    NuReal  : Real48;
    NuAfter : Word;
  end;

  TNuHolder = class
  private
    FNuMinus   : Integer;
    FNuBig     : Cardinal;
    FNuHandle  : TNuHandle;
    FNuRange   : TNuRange;
    FNuNative  : NativeUInt;
    FNuNativeS : NativeInt;
    FNuHuge    : UInt64;
    FNuMinus64 : Int64;
    FNuWord    : Word;
    FNuByte    : Byte;
    FNuByteNext: Byte;
    FNuReal    : Real48;
    FNuRealNeg : Real48;
    FNuRealZero: Real48;
    FNuExtended: Extended;
    FNuExt80   : TNuExt80;
    FNuRec     : TNuRecord;
    FNuPlain   : TNuPlain;
    FNuLast    : Integer;
    function GetNuCalc: Cardinal;
    function GetNuCalcHuge: UInt64;
    function GetNuRatio: Double;
  public
    constructor Create(ASeed: Integer);
    destructor Destroy; override;
    function Check: Integer;
    property NuCalc: Cardinal read GetNuCalc;
    property NuCalcHuge: UInt64 read GetNuCalcHuge;
    property NuRatio: Double read GetNuRatio;
    property NuBigProp: Cardinal read FNuBig;
    property NuByteProp: Byte read FNuByte;
    property NuHugeProp: UInt64 read FNuHuge;
  end;

var
  GNuBig     : Cardinal;
  GNuExtended: Extended;
  GNuHuge    : UInt64;
  GNuMinus   : Integer;
  GNuReal    : Real48;

function NuRecordOf(ASeed: Integer): TNuRecord;
procedure NuExtended80Of(ASeed: Integer; out ABytes: TNuExt80);
function NuLocals(ASeed: Integer): Integer;
procedure NumbersProbe(ASeed: Integer);

implementation

function NuRecordOf(ASeed: Integer): TNuRecord;
begin
  Result.NuBefore := -ASeed - 1;
  Result.NuBig := $E0000000 + Cardinal(ASeed);
  Result.NuHuge := UInt64($E000000000000000) + UInt64(ASeed);
  Result.NuMinus := -Int64(ASeed) * 1000000009;
  Result.NuReal := ASeed + 0.75;
  Result.NuAfter := Word(64000 + ASeed mod 1000);
end;

/// <summary>
///   The ten bytes of ASeed + 0.125 in the 80-bit floating-point format:
///   a mantissa of 64 bits with its leading 1 written out, then sign and
///   exponent (biased by $3FFF) in two bytes. Built by hand, because
///   Extended is that format in a 32-bit program only.
/// </summary>
procedure NuExtended80Of(ASeed: Integer; out ABytes: TNuExt80);
var
  Exponent: Word;
  Mantissa: UInt64;
begin
  // ASeed + 0.125 is (ASeed * 8 + 1) / 8: an integer mantissa, scaled by
  // 2^-3, then moved up until its top bit is the leading 1.
  Mantissa := UInt64(ASeed) * 8 + 1;
  Exponent := $3FFF + 63 - 3;
  while (Mantissa and UInt64($8000000000000000)) = 0 do
  begin
    Mantissa := Mantissa shl 1;
    Dec(Exponent);
  end;
  Move(Mantissa, ABytes[0], 8);
  Move(Exponent, ABytes[8], 2);
end;

constructor TNuHolder.Create(ASeed: Integer);
begin
  inherited Create;
  FNuMinus := -ASeed;
  FNuBig := $F0000000 + Cardinal(ASeed);
  FNuHandle := TNuHandle($FFFFFFFF - Cardinal(ASeed));
  FNuRange := 3000000000 - Cardinal(ASeed);
  FNuNative := High(NativeUInt) - NativeUInt(ASeed);
  FNuNativeS := -NativeInt(ASeed) * 3;
  FNuHuge := UInt64($F000000000000000) + UInt64(ASeed);
  FNuMinus64 := -Int64(ASeed) * 1000000007;
  FNuWord := Word(65000 + ASeed mod 500);
  FNuByte := Byte(200 + ASeed mod 50);
  FNuByteNext := Byte(100 + ASeed mod 100);
  FNuReal := ASeed + 0.25;
  FNuRealNeg := -(ASeed + 0.5);
  FNuRealZero := 0;
  FNuExtended := ASeed + 0.125;
  NuExtended80Of(ASeed, FNuExt80);
  FNuRec := NuRecordOf(ASeed);
  FNuPlain := TNuPlain.Create(ASeed);
  FNuLast := -ASeed - 7;
end;

destructor TNuHolder.Destroy;
begin
  FNuPlain.Free;
  inherited;
end;

function TNuHolder.GetNuCalc: Cardinal;
begin
  Result := FNuBig - 1;
end;

function TNuHolder.GetNuCalcHuge: UInt64;
begin
  Result := FNuHuge - 1;
end;

function TNuHolder.GetNuRatio: Double;
begin
  Result := FNuMinus / 4;
end;

function TNuHolder.Check: Integer;
begin
  Result := FNuMinus + FNuWord + FNuByte + FNuLast; // NU-BP: Check
end;

function NuLocals(ASeed: Integer): Integer;
var
  LBig    : Cardinal;
  LHuge   : UInt64;
  LMinus  : Integer;
  LMinus64: Int64;
  LNative : NativeUInt;
  LReal   : Real48;
  LRec    : TNuRecord;
  LWord   : Word;
begin
  LBig := $D0000000 + Cardinal(ASeed);
  LHuge := UInt64($D000000000000000) + UInt64(ASeed);
  LMinus := -ASeed - 3;
  LMinus64 := -Int64(ASeed) * 1000000021;
  LNative := High(NativeUInt) - NativeUInt(ASeed) - 5;
  LReal := -(ASeed + 0.125);
  LRec := NuRecordOf(ASeed + 1);
  LWord := Word(63000 + ASeed mod 1000);
  Result := LMinus + LWord + LRec.NuBefore + Integer(LBig and $FF) + Integer(LHuge and $FF) + // NU-BP: Locals
    Integer(LMinus64 and $FF) + Integer(LNative and $FF) + Trunc(LReal);
end;

procedure NumbersProbe(ASeed: Integer);
var
  Holder: TNuHolder;
begin
  GNuBig := $C0000000 + Cardinal(ASeed);
  GNuExtended := ASeed + 0.375;
  GNuHuge := UInt64($C000000000000000) + UInt64(ASeed);
  GNuMinus := -ASeed - 11;
  GNuReal := ASeed + 0.5;
  Holder := TNuHolder.Create(ASeed);
  try
    Holder.Check;
    NuLocals(ASeed);
  finally
    Holder.Free;
  end;
end;

end.
