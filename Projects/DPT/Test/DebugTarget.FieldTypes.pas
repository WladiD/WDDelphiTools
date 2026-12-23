unit DebugTarget.FieldTypes;

// Fixture unit for Test.DPT.Rsm.FieldTypes: fields,
// unit variables and locals of types a debugger cannot know by their
// name. What a value of such a type is -- an integer of which width,
// signed or not, a Boolean of four bytes, a string of which kind, a
// floating-point number of which format -- stands in the definition of
// the type; so does its size, which the distance to the next field only
// bounds.
//
// Declared here:
//
//   * TFtHandle .. TFtLetter -- types of the unit's own: new types of a
//     built-in one, subranges, a short string.
//   * TFtPoint, TFtVariant -- records as the type of a field; the second
//     with a variant part, whose fields overlap.
//   * TFtHolder -- a class with a field of each kind. FtFlagByte stands in
//     front of padding, FtLast is the last field. Check is the routine the
//     tests pause in. FtGuid is a TGUID, the one record a debugger shows
//     as a value; TFtVariant is as wide and is no TGUID.
//   * GFt... -- unit variables of some of the types.
//   * FtLocals -- a routine with locals of some of the types.
//   * FieldTypesProbe -- the routine DebugTarget.dpr calls. Every value
//     follows from its argument.
//
// The types of DebugTarget.FieldTypes.Other are named like built-in types
// and are something else.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses
  DebugTarget.FieldTypes.Other;

type
  TFtHandle = type Cardinal;
  TFtCount = type Integer;
  TFtTiny = -100..100;
  TFtMonth = 1..12;
  TFtFlag = type Boolean;
  TFtName = type string;
  TFtRaw = type System.AnsiString;
  TFtCode = string[7];
  TFtRatio = type Double;
  TFtLetter = type Char;

  TFtPoint = record
    FtX: Integer;
    FtY: Integer;
  end;

  TFtVariant = record
    FtKind: Byte;
    case Integer of
      0: (FtWide: Int64);
      1: (FtLow, FtHigh: Cardinal);
      2: (FtBytes: array[0..7] of Byte);
  end;

  TFtHolder = class
  private
    FtFlagByte  : Byte;
    FtHandle    : TFtHandle;
    FtCount     : TFtCount;
    FtTiny      : TFtTiny;
    FtMonth     : TFtMonth;
    FtLevel     : 0..5;
    FtOtherLevel: TFtoLevel;
    FtFlag      : TFtFlag;
    FtLong      : LongBool;
    FtWordFlag  : WordBool;
    FtName      : TFtName;
    FtRaw       : TFtRaw;
    FtAlias     : DebugTarget.FieldTypes.Other.AnsiString;
    FtCode      : TFtCode;
    FtShort     : string[3];
    FtRatio     : TFtRatio;
    FtExtended  : Extended;
    FtComp      : Comp;
    FtMoney     : Currency;
    FtLetter    : TFtLetter;
    FtDate      : DebugTarget.FieldTypes.Other.TDate;
    FtPoint     : TFtPoint;
    FtVariant   : TFtVariant;
    FtSingle    : Single;
    FtReal48    : Real48;
    FtGuid      : TGUID;
    FtLast      : Byte;
  public
    constructor Create(ASeed: Integer);
    function Check: Integer;
  end;

var
  GFtAlias   : DebugTarget.FieldTypes.Other.AnsiString;
  GFtCode    : TFtCode;
  GFtDate    : DebugTarget.FieldTypes.Other.TDate;
  GFtExtended: Extended;
  GFtGuid    : TGUID;
  GFtHandle  : TFtHandle;
  GFtLong    : LongBool;
  GFtName    : TFtName;
  GFtTiny    : TFtTiny;

function FtGuidOf(ASeed: Integer): TGUID;
function FtLocals(ASeed: Integer): Integer;
procedure FieldTypesProbe(ASeed: Integer);

implementation

uses
  System.SysUtils;

function FtGuidOf(ASeed: Integer): TGUID;
begin
  Result.D1 := Cardinal(ASeed) * 65537;
  Result.D2 := Word(ASeed);
  Result.D3 := Word(ASeed * 3);
  for var I: Integer := 0 to 7 do
    Result.D4[I] := Byte(ASeed + I);
end;

constructor TFtHolder.Create(ASeed: Integer);
begin
  inherited Create;
  FtFlagByte := Byte(ASeed mod 200 + 1);
  FtHandle := TFtHandle(ASeed * 3);
  FtCount := TFtCount(-ASeed);
  FtTiny := -(ASeed mod 90) - 1;
  FtMonth := ASeed mod 12 + 1;
  FtLevel := ASeed mod 6;
  FtOtherLevel := (ASeed + 3) mod 6;
  FtFlag := True;
  FtLong := LongBool($00010000);
  FtWordFlag := WordBool($0100);
  FtName := TFtName('FtName' + IntToStr(ASeed));
  FtRaw := TFtRaw(System.AnsiString('FtRaw' + IntToStr(ASeed)));
  FtAlias := DebugTarget.FieldTypes.Other.AnsiString('FtAlias' + IntToStr(ASeed));
  FtCode := TFtCode(ShortString('C' + IntToStr(ASeed)));
  FtShort := 'abc';
  FtRatio := ASeed + 0.5;
  FtExtended := ASeed + 0.25;
  FtComp := Int64(ASeed) * 1000;
  FtMoney := ASeed + 0.75;
  FtLetter := TFtLetter(Chr(Ord('A') + ASeed mod 26));
  FtDate := FtoDate(ASeed mod 28 + 1, ASeed mod 12 + 1, 2000 + ASeed mod 50);
  FtPoint.FtX := ASeed + 1;
  FtPoint.FtY := ASeed + 2;
  FtVariant.FtKind := 7;
  FtVariant.FtWide := Int64(ASeed) * 1000000007;
  FtSingle := ASeed + 0.5;
  FtReal48 := ASeed;
  FtGuid := FtGuidOf(ASeed);
  FtLast := Byte(ASeed mod 100 + 7);
end;

function TFtHolder.Check: Integer;
begin
  Result := Integer(FtCount) + FtMonth + FtLast + FtFlagByte; // FT-BP: Check
end;

function FtLocals(ASeed: Integer): Integer;
var
  LAlias   : DebugTarget.FieldTypes.Other.AnsiString;
  LCode    : TFtCode;
  LDate    : DebugTarget.FieldTypes.Other.TDate;
  LExtended: Extended;
  LGuid    : TGUID;
  LHandle  : TFtHandle;
  LLong    : LongBool;
  LName    : TFtName;
  LTiny    : TFtTiny;
begin
  LAlias := DebugTarget.FieldTypes.Other.AnsiString('LAlias' + IntToStr(ASeed));
  LCode := TFtCode(ShortString('L' + IntToStr(ASeed)));
  LDate := FtoDate(ASeed mod 27 + 2, ASeed mod 11 + 2, 1990 + ASeed mod 40);
  LExtended := ASeed + 0.625;
  LGuid := FtGuidOf(ASeed + 2);
  LHandle := TFtHandle(ASeed * 7);
  LLong := LongBool($00000100);
  LName := TFtName('LName' + IntToStr(ASeed));
  LTiny := -(ASeed mod 70) - 3;
  Result := Length(LAlias) + Length(LCode) + LDate.FtoYear + Trunc(LExtended) + Integer(LHandle) + Ord(LLong) + // FT-BP: Locals
    Length(LName) + LTiny + LGuid.D2;
end;

procedure FieldTypesProbe(ASeed: Integer);
var
  Holder: TFtHolder;
begin
  GFtAlias := DebugTarget.FieldTypes.Other.AnsiString('GFtAlias' + IntToStr(ASeed));
  GFtCode := TFtCode(ShortString('G' + IntToStr(ASeed)));
  GFtDate := FtoDate(ASeed mod 26 + 3, ASeed mod 10 + 3, 1980 + ASeed mod 30);
  GFtExtended := ASeed + 0.125;
  GFtGuid := FtGuidOf(ASeed + 1);
  GFtHandle := TFtHandle(ASeed * 5);
  GFtLong := LongBool($01000000);
  GFtName := TFtName('GFtName' + IntToStr(ASeed));
  GFtTiny := -(ASeed mod 80) - 2;
  Holder := TFtHolder.Create(ASeed);
  try
    Holder.Check;
    FtLocals(ASeed);
  finally
    Holder.Free;
  end;
end;

end.
