unit DebugTarget.UnitEnums.Fields;

// Fixture for Test.DPT.Rsm.UnitEnums: FIELDS of enumerated types in structs
// whose field records the field linker did not connect with a member
// (DPT.Rsm.Format.md, members without a field record of their struct).
//
// Called from DebugTarget.UnitEnums, not from the program, and every type
// stands in the IMPLEMENTATION section: the program must not import any of
// them (see DebugTarget.UnitEnums.Types). Breakpoint lines carry a trailing
// "// UE-BP: <name>" marker comment; keep each marker unique across the
// DebugTarget.UnitEnums* units.
//
// Shapes exercised:
//
//   * TUefShort -- a field whose name is ONE character long.
//   * TUefLong -- a field whose name is longer than 40 characters.
//   * TUefOuter -- a field of an anonymous record type and a variant part.
//   * TUefPlain -- a class of the implementation section with a field of
//     an enum of the implementation section.
//   * TUefBox<T> / TUefHolder<T> -- a generic record and a generic class.
//     The instantiations have no type-registry entry of their own in this
//     unit; their field records name an own type number without a name.
//   * TUefNested.TItem -- a record nested in a class.
//   * TUefItems -- a class whose field records carry further items: an
//     attribute, the hint directives deprecated and platform, a
//     documentation comment, an alias type, a dynamic array type and a
//     C-style pointer type. Each is followed by a field of an enum type.
//   * TUefTyped -- fields whose type is a struct: by value, through a
//     pointer alias (the field's NAME does not follow F<X>: P<X>) and by
//     class reference; and a plain Integer next to them.
//   * TUefGuarded -- a record with a private field, a field with an
//     attribute and a method.
//   * UefOverload -- two overloads that each return an anonymous method:
//     the compiler names their closures with a number in square brackets
//     (UefOverload[0]$ActRec for both).
//   * TUefEmpty -- a record without fields, directly followed by
//     TUefAfterEmpty: the fields of the follower are not those of the
//     empty record.
//   * TUefManaged -- a record with the operators Initialize and Finalize
//     (a "managed record"; its type information has its own kind).
//   * TUefBare / TUefBareClass -- a record and a class declared while the
//     run-time type information of fields is switched off ($RTTI). Their
//     fields exist in the field records only. TUefBareTwin has the layout
//     of TUefBare with type information; TUefAfterBare follows TUefBare.
//
// UefFields keeps its locals as they are: its Win64 frame is 128 bytes,
// which the compiler allocates as "add rsp,-128", the prologue form
// TestFrameAllocatedByAddRsp64 needs. New constructs go into UefItems or,
// for the shapes of the field tables, UefTables.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure UnitEnumFieldsProbe;

implementation

uses

  System.SysUtils,

  DebugTarget.UnitEnums.Types;

type
  TUefKind = (uefkNone, uefkOne, uefkTwo);

  TUefShort = record
    N: Integer;
    C: TUeColor;
  end;

  TUefLong = record
    UefPlain: Integer;
    UefAFieldNameThatIsLongerThanFortyCharactersInTotal: TUeColor;
  end;

  TUefOuter = record
    UefTag  : Integer;
    UefInner: record
      UefInnerColor: TUeColor;
      UefInnerCount: Integer;
    end;
    case Integer of
      0: (UefAsColor: TUeColor);
      1: (UefAsInt: Integer);
  end;

  TUefPlain = class
  public
    FUefKind : TUefKind;
    FUefCount: Integer;
  end;

  TUefBox<T> = record
    UefBoxColor: TUeColor;
    UefBoxValue: T;
  end;

  TUefHolder<T> = class
  public
    FUefHolderKind : TUefKind;
    FUefHolderValue: T;
  end;

  TUefNested = class
  public type
    TItem = record
      UefItemLevel: TUeLevel;
      UefItemId   : Integer;
    end;
  public
    FUefItem: TItem;
  end;

  TUefCount = Integer;
  PUefShort = ^TUefShort;

  TUefItems = class
  public
    [Volatile]
    FUefVolatile  : Integer;
    FUefAfterAttr : TUefKind;
    FUefOld       : TUeColor deprecated 'use FUefAfterOld';
    FUefAfterOld  : TUefKind;
    FUefPlatform  : TUeColor platform;
    FUefAlias     : TUefCount;
    /// <summary>A documented field.</summary>
    FUefDocumented: TUeLevel;
    FUefBytes     : TBytes;
    FUefText      : PAnsiChar;
    FUefLast      : TUefKind;
  end;

  TUefTyped = record
    UefHead : TUefShort;
    UefLink : PUefShort;
    UefOwner: TUefPlain;
    UefCount: Integer;
  end;

  TUefGuarded = record
  private
    UefHidden: TUeColor;
  public
    UefShown  : Integer;
    [Volatile]
    UefWatched: Integer;
    UefAfter  : TUefKind;
    function UefSum: Integer;
  end;

  TUefEmpty = record
  end;

  TUefAfterEmpty = record
    UefAeColor: TUeColor;
    UefAeCount: Integer;
  end;

  TUefManaged = record
    UefMgColor: TUeColor;
    UefMgCount: Integer;
    class operator Initialize(out ADest: TUefManaged);
    class operator Finalize(var ADest: TUefManaged);
  end;

  TUefBareTwin = record
    UefBareColor: TUeColor;
    UefBareCount: Integer;
    UefBareHead : TUefShort;
  end;

  {$RTTI EXPLICIT METHODS([]) PROPERTIES([]) FIELDS([])}
  TUefBare = record
    UefBareColor: TUeColor;
    UefBareCount: Integer;
    UefBareHead : TUefShort;
  end;
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished]) PROPERTIES([vcPublic, vcPublished]) FIELDS([vcPrivate..vcPublished])}

  TUefAfterBare = record
    UefAbColor: TUeColor;
    UefAbCount: Integer;
  end;

  {$RTTI EXPLICIT METHODS([]) PROPERTIES([]) FIELDS([])}
  TUefBareClass = class
  public
    FUefBareKind : TUefKind;
    FUefBareCount: Integer;
  end;
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished]) PROPERTIES([vcPublic, vcPublished]) FIELDS([vcPrivate..vcPublished])}

  TUefFunc = reference to function: Integer;

var
  GUefShort: TUefShort;
  GUefSink : Integer;

function TUefGuarded.UefSum: Integer;
begin
  Result := Ord(UefHidden) + UefShown + UefWatched + Ord(UefAfter);
end;

class operator TUefManaged.Initialize(out ADest: TUefManaged);
begin
  ADest.UefMgColor := ueRed;
  ADest.UefMgCount := 0;
end;

class operator TUefManaged.Finalize(var ADest: TUefManaged);
begin
  ADest.UefMgCount := 0;
end;

procedure UefTouch(const AEmpty: TUefEmpty; const ATwin: TUefBareTwin);
begin
  Inc(GUefSink, SizeOf(AEmpty) + ATwin.UefBareCount);
end;

function UefOverload(AValue: Integer): TUefFunc; overload;
begin
  Result :=
    function: Integer
    begin
      Result := AValue + 1;
    end;
end;

function UefOverload(const AText: String): TUefFunc; overload;
begin
  Result :=
    function: Integer
    begin
      Result := Length(AText);
    end;
end;

procedure UefFields(ASeed: Integer);
var
  LUefBox   : TUefBox<Integer>;
  LUefHolder: TUefHolder<Integer>;
  LUefItem  : TUefNested.TItem;
  LUefLong  : TUefLong;
  LUefNested: TUefNested;
  LUefOuter : TUefOuter;
  LUefPlain : TUefPlain;
  LUefShort : TUefShort;
begin
  LUefShort.N := ASeed;
  LUefShort.C := ueGreen;
  GUefShort := LUefShort;
  LUefLong.UefPlain := ASeed + 1;
  LUefLong.UefAFieldNameThatIsLongerThanFortyCharactersInTotal := ueBlue;
  LUefOuter.UefTag := ASeed + 2;
  LUefOuter.UefInner.UefInnerColor := ueGreen;
  LUefOuter.UefInner.UefInnerCount := ASeed + 3;
  LUefOuter.UefAsInt := 0;
  LUefOuter.UefAsColor := ueBlue;
  LUefBox.UefBoxColor := ueBlue;
  LUefBox.UefBoxValue := ASeed + 4;
  LUefItem.UefItemLevel := uelMid;
  LUefItem.UefItemId := ASeed + 5;
  LUefPlain := TUefPlain.Create;
  LUefHolder := TUefHolder<Integer>.Create;
  LUefNested := TUefNested.Create;
  try
    LUefPlain.FUefKind := uefkTwo;
    LUefPlain.FUefCount := ASeed + 6;
    LUefHolder.FUefHolderKind := uefkOne;
    LUefHolder.FUefHolderValue := ASeed + 7;
    LUefNested.FUefItem := LUefItem;
    Inc(GUefSink, LUefShort.N + Ord(LUefShort.C) + LUefLong.UefPlain +
      Ord(LUefLong.UefAFieldNameThatIsLongerThanFortyCharactersInTotal) + LUefOuter.UefTag +
      Ord(LUefOuter.UefInner.UefInnerColor) + LUefOuter.UefInner.UefInnerCount + Ord(LUefOuter.UefAsColor) +
      Ord(LUefBox.UefBoxColor) + LUefBox.UefBoxValue + Ord(LUefItem.UefItemLevel) + LUefItem.UefItemId +
      Ord(LUefPlain.FUefKind) + LUefPlain.FUefCount + Ord(LUefHolder.FUefHolderKind) +
      LUefHolder.FUefHolderValue + Ord(LUefNested.FUefItem.UefItemLevel));
    Writeln('UefFields ', GUefSink, ' ', Ord(GUefShort.C)); Flush(Output); // UE-BP: fields
  finally
    LUefNested.Free;
    LUefHolder.Free;
    LUefPlain.Free;
  end;
end;

{$WARN SYMBOL_DEPRECATED OFF}
{$WARN SYMBOL_PLATFORM OFF}
procedure UefItems(ASeed: Integer);
var
  LUefGuarded: TUefGuarded;
  LUefItems  : TUefItems;
  LUefOwner  : TUefPlain;
  LUefTarget : TUefShort;
  LUefTyped  : TUefTyped;
begin
  LUefGuarded.UefHidden := ueBlue;
  LUefGuarded.UefShown := ASeed + 4;
  LUefGuarded.UefWatched := ASeed + 5;
  LUefGuarded.UefAfter := uefkTwo;
  LUefTarget.N := ASeed;
  LUefTarget.C := ueBlue;
  LUefItems := TUefItems.Create;
  LUefOwner := TUefPlain.Create;
  try
    LUefOwner.FUefKind := uefkTwo;
    LUefOwner.FUefCount := ASeed;
    LUefItems.FUefVolatile := ASeed;
    LUefItems.FUefAfterAttr := uefkOne;
    LUefItems.FUefOld := ueGreen;
    LUefItems.FUefAfterOld := uefkTwo;
    LUefItems.FUefPlatform := ueBlue;
    LUefItems.FUefAlias := ASeed + 1;
    LUefItems.FUefDocumented := uelMid;
    LUefItems.FUefBytes := nil;
    LUefItems.FUefText := nil;
    LUefItems.FUefLast := uefkOne;
    LUefTyped.UefHead.N := ASeed + 2;
    LUefTyped.UefHead.C := ueGreen;
    LUefTyped.UefLink := @LUefTarget;
    LUefTyped.UefOwner := LUefOwner;
    LUefTyped.UefCount := ASeed + 3;
    Inc(GUefSink, LUefItems.FUefVolatile + Ord(LUefItems.FUefAfterAttr) + Ord(LUefItems.FUefOld) +
      Ord(LUefItems.FUefAfterOld) + Ord(LUefItems.FUefPlatform) + LUefItems.FUefAlias +
      Ord(LUefItems.FUefDocumented) + Length(LUefItems.FUefBytes) + Ord(LUefItems.FUefText = nil) +
      Ord(LUefItems.FUefLast) + LUefTyped.UefHead.N + Ord(LUefTyped.UefLink.C) +
      Ord(LUefTyped.UefOwner.FUefKind) + LUefTyped.UefCount + UefOverload(ASeed)() + UefOverload('abc')() +
      LUefGuarded.UefSum);
    Writeln('UefItems ', GUefSink); Flush(Output); // UE-BP: items
  finally
    LUefOwner.Free;
    LUefItems.Free;
  end;
end;
{$WARN SYMBOL_PLATFORM ON}
{$WARN SYMBOL_DEPRECATED ON}

procedure UefTables(ASeed: Integer);
var
  LUefAfterBare : TUefAfterBare;
  LUefAfterEmpty: TUefAfterEmpty;
  LUefBare      : TUefBare;
  LUefBareClass : TUefBareClass;
  LUefEmpty     : TUefEmpty;
  LUefManaged   : TUefManaged;
  LUefTwin      : TUefBareTwin;
begin
  LUefEmpty := Default(TUefEmpty);
  LUefAfterEmpty.UefAeColor := ueGreen;
  LUefAfterEmpty.UefAeCount := ASeed;
  LUefBare.UefBareColor := ueBlue;
  LUefBare.UefBareCount := ASeed + 1;
  LUefBare.UefBareHead.N := ASeed + 2;
  LUefBare.UefBareHead.C := ueGreen;
  LUefTwin.UefBareColor := ueGreen;
  LUefTwin.UefBareCount := ASeed + 6;
  LUefTwin.UefBareHead := LUefBare.UefBareHead;
  LUefAfterBare.UefAbColor := ueGreen;
  LUefAfterBare.UefAbCount := ASeed + 3;
  LUefManaged.UefMgColor := ueBlue;
  LUefManaged.UefMgCount := ASeed + 4;
  LUefBareClass := TUefBareClass.Create;
  try
    LUefBareClass.FUefBareKind := uefkTwo;
    LUefBareClass.FUefBareCount := ASeed + 5;
    UefTouch(LUefEmpty, LUefTwin);
    Inc(GUefSink, Ord(LUefAfterEmpty.UefAeColor) + LUefAfterEmpty.UefAeCount + Ord(LUefBare.UefBareColor) +
      LUefBare.UefBareCount + LUefBare.UefBareHead.N + Ord(LUefAfterBare.UefAbColor) + LUefAfterBare.UefAbCount +
      Ord(LUefManaged.UefMgColor) + LUefManaged.UefMgCount + Ord(LUefBareClass.FUefBareKind) +
      LUefBareClass.FUefBareCount);
    Writeln('UefTables ', GUefSink); Flush(Output); // UE-BP: tables
  finally
    LUefBareClass.Free;
  end;
end;

procedure UnitEnumFieldsProbe;
begin
  UefFields(10);
  UefItems(20);
  UefTables(30);
  Writeln('UefDone ', GUefSink); Flush(Output);
end;

end.
