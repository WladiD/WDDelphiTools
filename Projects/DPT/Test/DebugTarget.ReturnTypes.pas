unit DebugTarget.ReturnTypes;

// Fixture unit for Test.DPT.ReturnTypes: what a function returns in a
// register and what through a hidden parameter -- the caller passes the
// address the result is to be written to --, and methods without a body.
//
// A function with a body says it itself: the hidden parameter has a
// record of its own. An abstract method has the records of its declared
// parameters alone, so that the type of its result has to tell whether
// the caller passes that address, which takes a place in the argument
// list.
//
// Declared here:
//
//   * TRtRec1 .. TRtRec9, TRtRec16 -- packed records of that many bytes.
//   * TRtVariantRec, TRtDoubleRec, TRtSingleRec -- a record with a
//     variant part, and records of one floating-point field.
//   * TRtTextRec, TRtAnsiRec, TRtWideRec, TRtIntfRec, TRtItemsRec,
//     TRtNestRec, TRtTextsRec -- records as wide as a pointer with a
//     field the compiler has to finalise: a string of each kind, an
//     interface, a dynamic array, a record that has such a field, an
//     array of one string.
//   * TRtManagedRec -- an Integer in a record with the operators
//     Initialize and Finalize; TRtInitRec, TRtFinalRec and TRtAssignRec
//     have one of the three operators of such a record each,
//     TRtEqualRec another operator, TRtMethodRec a method and no
//     operator, and TRtHolderRec a field of the type TRtManagedRec.
//   * TRtArr1 .. TRtArr9, TRtInts2, TRtTexts1 -- arrays of that many
//     bytes, of two integers and of one string.
//   * TRtSet1 .. TRtSet9 -- sets of that many bytes (there is none of
//     three).
//   * TRtObj1 .. TRtObj12, TRtTextObj, TRtPropObj -- objects of that many
//     bytes, one with a string, and one of an Integer with a property of
//     the type string, which is no field.
//   * TRtProc, TRtEvent, TRtRef -- a procedure pointer, a method pointer
//     and a method reference.
//   * TRtBox<T> -- a generic record of one field; instantiated with
//     Integer, Int64, string and TRtRec3.
//   * RtRetXxx -- a function without parameters for each of these types
//     and for the simple types the run-time library returns rarely.
//     RtRetStdXxx, RtRetCdeclXxx, RtRetPascalXxx and RtRetSafeXxx do the
//     same under the other calling conventions. RtRetSafeNone is a
//     procedure under safecall, which returns nothing.
//   * TRtHost -- methods that return some of them: behind Self, and in a
//     class method.
//   * TRtBase -- abstract methods, TRtDerived -- their overrides, each of
//     which calls the inherited method. That is the one call that reaches
//     the code of an abstract method: a jump to the routine that reports
//     the error. ReturnTypesProbe replaces the handler of that error by
//     one that raises EAbort, the exception DebugTarget.dpr raises
//     anyway, so that a session which runs past this probe meets no new
//     kind of exception; for the same reason TRtDerived takes the
//     exception of its safecall method for handled.
//   * ReturnTypesProbe -- the routine DebugTarget.dpr calls.
//
// An abstract method has a number, and the value of its Integer
// parameter J follows from that number, J and the argument of
// ReturnTypesProbe (RtInt). The tests repeat the rule.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TRtRec1 = packed record
    RrBytes: array[0..0] of Byte;
  end;

  TRtRec2 = packed record
    RrBytes: array[0..1] of Byte;
  end;

  TRtRec3 = packed record
    RrBytes: array[0..2] of Byte;
  end;

  TRtRec4 = packed record
    RrBytes: array[0..3] of Byte;
  end;

  TRtRec5 = packed record
    RrBytes: array[0..4] of Byte;
  end;

  TRtRec6 = packed record
    RrBytes: array[0..5] of Byte;
  end;

  TRtRec7 = packed record
    RrBytes: array[0..6] of Byte;
  end;

  TRtRec8 = packed record
    RrBytes: array[0..7] of Byte;
  end;

  TRtRec9 = packed record
    RrBytes: array[0..8] of Byte;
  end;

  TRtRec16 = packed record
    RrBytes: array[0..15] of Byte;
  end;

  TRtVariantRec = record
    case Boolean of
      False: (RvInt: Integer);
      True: (RvWide: Int64);
  end;

  TRtDoubleRec = record
    RdValue: Double;
  end;

  TRtSingleRec = record
    RsValue: Single;
  end;

  TRtTextRec = record
    RtText: string;
  end;

  TRtAnsiRec = record
    RaText: AnsiString;
  end;

  TRtWideRec = record
    RwText: WideString;
  end;

  TRtIntfRec = record
    RiIntf: IInterface;
  end;

  TRtItemsRec = record
    RiItems: TArray<Integer>;
  end;

  TRtNestRec = record
    RnInner: TRtTextRec;
  end;

  TRtTextsRec = record
    RtTexts: array[0..0] of string;
  end;

  TRtManagedRec = record
    RmValue: Integer;
    class operator Initialize(out ADest: TRtManagedRec);
    class operator Finalize(var ADest: TRtManagedRec);
  end;

  TRtInitRec = record
    RiValue: Integer;
    class operator Initialize(out ADest: TRtInitRec);
  end;

  TRtFinalRec = record
    RfValue: Integer;
    class operator Finalize(var ADest: TRtFinalRec);
  end;

  TRtAssignRec = record
    RaValue: Integer;
    class operator Assign(var ADest: TRtAssignRec; const [ref] ASource: TRtAssignRec);
  end;

  TRtEqualRec = record
    ReValue: Integer;
    class operator Equal(const ALeft, ARight: TRtEqualRec): Boolean;
  end;

  TRtMethodRec = record
    RmValue: Integer;
    function Doubled: Integer;
  end;

  TRtHolderRec = record
    RhInner: TRtManagedRec;
  end;

  TRtArr1 = array[0..0] of Byte;
  TRtArr2 = array[0..1] of Byte;
  TRtArr3 = array[0..2] of Byte;
  TRtArr4 = array[0..3] of Byte;
  TRtArr5 = array[0..4] of Byte;
  TRtArr6 = array[0..5] of Byte;
  TRtArr7 = array[0..6] of Byte;
  TRtArr8 = array[0..7] of Byte;
  TRtArr9 = array[0..8] of Byte;
  TRtInts2 = array[0..1] of Integer;
  TRtTexts1 = array[0..0] of string;

  TRtSet1 = set of 0..7;
  TRtSet2 = set of 0..15;
  TRtSet4 = set of 0..31;
  TRtSet5 = set of 0..39;
  TRtSet6 = set of 0..47;
  TRtSet7 = set of 0..55;
  TRtSet8 = set of 0..63;
  TRtSet9 = set of 0..71;

  TRtObj1 = packed object
    RoA: Byte;
  end;

  TRtObj2 = packed object
    RoA: Word;
  end;

  TRtObj3 = packed object
    RoA: Byte;
    RoB: Word;
  end;

  TRtObj4 = packed object
    RoA: Integer;
  end;

  TRtObj8 = packed object
    RoA: Integer;
    RoB: Integer;
  end;

  TRtObj12 = packed object
    RoA: Integer;
    RoB: Integer;
    RoC: Integer;
  end;

  TRtTextObj = object
    RoText: string;
  end;

  TRtPropObj = object
    RpValue: Integer;
    function GetText: string;
    property Text: string read GetText;
  end;

  TRtProc = procedure(AValue: Integer);
  TRtEvent = procedure(AValue: Integer) of object;
  TRtRef = reference to procedure(AValue: Integer);

  TRtBox<T> = record
    RbValue: T;
  end;

  TRtShort3 = string[3];
  TRtEnum = (reFirst, reSecond, reThird);

  TRtHost = class
  public
    function RetRec4: TRtRec4;
    function RetRec8: TRtRec8;
    function RetText: string;
    function RetTextRec: TRtTextRec;
    class function RetClassRec8: TRtRec8;
    class function RetStaticRec8: TRtRec8; static;
    class function RetStaticText: string; static;
  end;

  TRtBase = class
  public
    function AbsText(AOne, ATwo: Integer): string; virtual; abstract;
    function AbsFar(AOne, ATwo, AThree, AFour: Integer): string; virtual; abstract;
    function AbsInt(AOne, ATwo, AThree: Integer): Integer; virtual; abstract;
    function AbsWide(AOne, ATwo: Integer): TRtRec16; virtual; abstract;
    function AbsSafe(AOne, ATwo: Integer): Integer; virtual; safecall; abstract;
    procedure AbsProc(AOne, ATwo, AThree: Integer); virtual; abstract;
    class function AbsClass(AOne, ATwo: Integer): string; virtual; abstract;
    function AbsOpen(const AItems: array of Integer; AOne: Integer): string; virtual; abstract;
    function AbsRec8(AOne, ATwo: Integer): TRtRec8; virtual; abstract;
    function AbsManaged(AOne, ATwo: Integer): TRtTextRec; virtual; abstract;
    function AbsStd(AOne, ATwo: Integer): string; virtual; stdcall; abstract;
    function AbsDynamic(AOne, ATwo: Integer): string; dynamic; abstract;
  end;

  TRtDerived = class(TRtBase)
  public
    function AbsText(AOne, ATwo: Integer): string; override;
    function AbsFar(AOne, ATwo, AThree, AFour: Integer): string; override;
    function AbsInt(AOne, ATwo, AThree: Integer): Integer; override;
    function AbsWide(AOne, ATwo: Integer): TRtRec16; override;
    function AbsSafe(AOne, ATwo: Integer): Integer; override; safecall;
    procedure AbsProc(AOne, ATwo, AThree: Integer); override;
    class function AbsClass(AOne, ATwo: Integer): string; override;
    function AbsOpen(const AItems: array of Integer; AOne: Integer): string; override;
    function AbsRec8(AOne, ATwo: Integer): TRtRec8; override;
    function AbsManaged(AOne, ATwo: Integer): TRtTextRec; override;
    function AbsStd(AOne, ATwo: Integer): string; override; stdcall;
    function AbsDynamic(AOne, ATwo: Integer): string; override;
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer): HResult; override;
  end;

procedure ReturnTypesProbe(ASeed: Integer);

implementation

uses

  System.SysUtils,
  System.Variants;

var
  GRtAborted: Integer;
  GRtSeed   : Integer;
  GRtSink   : Integer;

procedure RtSink(AValue: Integer);
begin
  Inc(GRtSink, AValue);
end;

// The value of the Integer parameter AParam of the abstract method
// ARoutine.
function RtInt(ARoutine, AParam: Integer): Integer;
begin
  Result := GRtSeed + 100 * ARoutine + AParam;
end;

class operator TRtManagedRec.Initialize(out ADest: TRtManagedRec);
begin
  ADest.RmValue := 0;
end;

class operator TRtManagedRec.Finalize(var ADest: TRtManagedRec);
begin
  ADest.RmValue := 0;
end;

class operator TRtInitRec.Initialize(out ADest: TRtInitRec);
begin
  ADest.RiValue := 0;
end;

class operator TRtFinalRec.Finalize(var ADest: TRtFinalRec);
begin
  ADest.RfValue := 0;
end;

class operator TRtAssignRec.Assign(var ADest: TRtAssignRec; const [ref] ASource: TRtAssignRec);
begin
  ADest.RaValue := ASource.RaValue;
end;

class operator TRtEqualRec.Equal(const ALeft, ARight: TRtEqualRec): Boolean;
begin
  Result := ALeft.ReValue = ARight.ReValue;
end;

function TRtMethodRec.Doubled: Integer;
begin
  Result := 2 * RmValue;
end;

function TRtPropObj.GetText: string;
begin
  Result := '';
end;

function RtRetRec1: TRtRec1;
begin
  Result := Default(TRtRec1);
end;

function RtRetRec2: TRtRec2;
begin
  Result := Default(TRtRec2);
end;

function RtRetRec3: TRtRec3;
begin
  Result := Default(TRtRec3);
end;

function RtRetRec4: TRtRec4;
begin
  Result := Default(TRtRec4);
end;

function RtRetRec5: TRtRec5;
begin
  Result := Default(TRtRec5);
end;

function RtRetRec6: TRtRec6;
begin
  Result := Default(TRtRec6);
end;

function RtRetRec7: TRtRec7;
begin
  Result := Default(TRtRec7);
end;

function RtRetRec8: TRtRec8;
begin
  Result := Default(TRtRec8);
end;

function RtRetRec9: TRtRec9;
begin
  Result := Default(TRtRec9);
end;

function RtRetRec16: TRtRec16;
begin
  Result := Default(TRtRec16);
end;

function RtRetVariantRec: TRtVariantRec;
begin
  Result := Default(TRtVariantRec);
end;

function RtRetDoubleRec: TRtDoubleRec;
begin
  Result := Default(TRtDoubleRec);
end;

function RtRetSingleRec: TRtSingleRec;
begin
  Result := Default(TRtSingleRec);
end;

function RtRetTextRec: TRtTextRec;
begin
  Result := Default(TRtTextRec);
end;

function RtRetAnsiRec: TRtAnsiRec;
begin
  Result := Default(TRtAnsiRec);
end;

function RtRetWideRec: TRtWideRec;
begin
  Result := Default(TRtWideRec);
end;

function RtRetIntfRec: TRtIntfRec;
begin
  Result := Default(TRtIntfRec);
end;

function RtRetItemsRec: TRtItemsRec;
begin
  Result := Default(TRtItemsRec);
end;

function RtRetNestRec: TRtNestRec;
begin
  Result := Default(TRtNestRec);
end;

function RtRetTextsRec: TRtTextsRec;
begin
  Result := Default(TRtTextsRec);
end;

function RtRetManagedRec: TRtManagedRec;
begin
  Result := Default(TRtManagedRec);
end;

function RtRetInitRec: TRtInitRec;
begin
  Result := Default(TRtInitRec);
end;

function RtRetFinalRec: TRtFinalRec;
begin
  Result := Default(TRtFinalRec);
end;

function RtRetAssignRec: TRtAssignRec;
begin
  Result := Default(TRtAssignRec);
end;

function RtRetEqualRec: TRtEqualRec;
begin
  Result := Default(TRtEqualRec);
end;

function RtRetMethodRec: TRtMethodRec;
begin
  Result := Default(TRtMethodRec);
end;

function RtRetHolderRec: TRtHolderRec;
begin
  Result := Default(TRtHolderRec);
end;

function RtRetArr1: TRtArr1;
begin
  Result := Default(TRtArr1);
end;

function RtRetArr2: TRtArr2;
begin
  Result := Default(TRtArr2);
end;

function RtRetArr3: TRtArr3;
begin
  Result := Default(TRtArr3);
end;

function RtRetArr4: TRtArr4;
begin
  Result := Default(TRtArr4);
end;

function RtRetArr5: TRtArr5;
begin
  Result := Default(TRtArr5);
end;

function RtRetArr6: TRtArr6;
begin
  Result := Default(TRtArr6);
end;

function RtRetArr7: TRtArr7;
begin
  Result := Default(TRtArr7);
end;

function RtRetArr8: TRtArr8;
begin
  Result := Default(TRtArr8);
end;

function RtRetArr9: TRtArr9;
begin
  Result := Default(TRtArr9);
end;

function RtRetInts2: TRtInts2;
begin
  Result := Default(TRtInts2);
end;

function RtRetTexts1: TRtTexts1;
begin
  Result := Default(TRtTexts1);
end;

function RtRetSet1: TRtSet1;
begin
  Result := Default(TRtSet1);
end;

function RtRetSet2: TRtSet2;
begin
  Result := Default(TRtSet2);
end;

function RtRetSet4: TRtSet4;
begin
  Result := Default(TRtSet4);
end;

function RtRetSet5: TRtSet5;
begin
  Result := Default(TRtSet5);
end;

function RtRetSet6: TRtSet6;
begin
  Result := Default(TRtSet6);
end;

function RtRetSet7: TRtSet7;
begin
  Result := Default(TRtSet7);
end;

function RtRetSet8: TRtSet8;
begin
  Result := Default(TRtSet8);
end;

function RtRetSet9: TRtSet9;
begin
  Result := Default(TRtSet9);
end;

function RtRetObj1: TRtObj1;
begin
  Result := Default(TRtObj1);
end;

function RtRetObj2: TRtObj2;
begin
  Result := Default(TRtObj2);
end;

function RtRetObj3: TRtObj3;
begin
  Result := Default(TRtObj3);
end;

function RtRetObj4: TRtObj4;
begin
  Result := Default(TRtObj4);
end;

function RtRetObj8: TRtObj8;
begin
  Result := Default(TRtObj8);
end;

function RtRetObj12: TRtObj12;
begin
  Result := Default(TRtObj12);
end;

function RtRetTextObj: TRtTextObj;
begin
  Result := Default(TRtTextObj);
end;

function RtRetPropObj: TRtPropObj;
begin
  Result := Default(TRtPropObj);
end;

function RtRetProc: TRtProc;
begin
  Result := Default(TRtProc);
end;

function RtRetEvent: TRtEvent;
begin
  Result := Default(TRtEvent);
end;

function RtRetRef: TRtRef;
begin
  Result := Default(TRtRef);
end;

function RtRetBoxInt: TRtBox<Integer>;
begin
  Result := Default(TRtBox<Integer>);
end;

function RtRetBoxInt64: TRtBox<Int64>;
begin
  Result := Default(TRtBox<Int64>);
end;

function RtRetBoxText: TRtBox<string>;
begin
  Result := Default(TRtBox<string>);
end;

function RtRetBoxRec3: TRtBox<TRtRec3>;
begin
  Result := Default(TRtBox<TRtRec3>);
end;

function RtRetReal48: Real48;
begin
  Result := Default(Real48);
end;

function RtRetComp: Comp;
begin
  Result := Default(Comp);
end;

function RtRetCurrency: Currency;
begin
  Result := Default(Currency);
end;

function RtRetExtended: Extended;
begin
  Result := Default(Extended);
end;

function RtRetUInt64: UInt64;
begin
  Result := Default(UInt64);
end;

function RtRetOleVariant: OleVariant;
begin
  Result := Default(OleVariant);
end;

function RtRetUtf8: UTF8String;
begin
  Result := Default(UTF8String);
end;

function RtRetRaw: RawByteString;
begin
  Result := Default(RawByteString);
end;

function RtRetShort: ShortString;
begin
  Result := Default(ShortString);
end;

function RtRetShort3: TRtShort3;
begin
  Result := Default(TRtShort3);
end;

function RtRetPChar: PChar;
begin
  Result := Default(PChar);
end;

function RtRetClass: TClass;
begin
  Result := Default(TClass);
end;

function RtRetEnum: TRtEnum;
begin
  Result := Default(TRtEnum);
end;

function RtRetBool: Boolean;
begin
  Result := Default(Boolean);
end;

function RtRetChar: Char;
begin
  Result := Default(Char);
end;

function RtRetTextItems: TArray<string>;
begin
  Result := Default(TArray<string>);
end;

function RtRetDate: TDateTime;
begin
  Result := Default(TDateTime);
end;

function RtRetWideText: WideString;
begin
  Result := Default(WideString);
end;

function RtRetIntf: IInterface;
begin
  Result := Default(IInterface);
end;

function RtRetVariant: Variant;
begin
  Result := Default(Variant);
end;

function RtRetStdRec3: TRtRec3; stdcall;
begin
  Result := Default(TRtRec3);
end;

function RtRetStdRec4: TRtRec4; stdcall;
begin
  Result := Default(TRtRec4);
end;

function RtRetStdRec8: TRtRec8; stdcall;
begin
  Result := Default(TRtRec8);
end;

function RtRetStdTextRec: TRtTextRec; stdcall;
begin
  Result := Default(TRtTextRec);
end;

function RtRetStdInt64: Int64; stdcall;
begin
  Result := Default(Int64);
end;

function RtRetStdSet8: TRtSet8; stdcall;
begin
  Result := Default(TRtSet8);
end;

function RtRetStdEvent: TRtEvent; stdcall;
begin
  Result := Default(TRtEvent);
end;

function RtRetStdDouble: Double; stdcall;
begin
  Result := Default(Double);
end;

function RtRetCdeclRec3: TRtRec3; cdecl;
begin
  Result := Default(TRtRec3);
end;

function RtRetCdeclRec4: TRtRec4; cdecl;
begin
  Result := Default(TRtRec4);
end;

function RtRetCdeclRec8: TRtRec8; cdecl;
begin
  Result := Default(TRtRec8);
end;

function RtRetCdeclTextRec: TRtTextRec; cdecl;
begin
  Result := Default(TRtTextRec);
end;

function RtRetCdeclInt64: Int64; cdecl;
begin
  Result := Default(Int64);
end;

function RtRetCdeclSet8: TRtSet8; cdecl;
begin
  Result := Default(TRtSet8);
end;

function RtRetCdeclEvent: TRtEvent; cdecl;
begin
  Result := Default(TRtEvent);
end;

function RtRetCdeclDouble: Double; cdecl;
begin
  Result := Default(Double);
end;

function RtRetPascalRec3: TRtRec3; pascal;
begin
  Result := Default(TRtRec3);
end;

function RtRetPascalRec4: TRtRec4; pascal;
begin
  Result := Default(TRtRec4);
end;

function RtRetPascalRec8: TRtRec8; pascal;
begin
  Result := Default(TRtRec8);
end;

function RtRetPascalTextRec: TRtTextRec; pascal;
begin
  Result := Default(TRtTextRec);
end;

function RtRetPascalInt64: Int64; pascal;
begin
  Result := Default(Int64);
end;

function RtRetPascalSet8: TRtSet8; pascal;
begin
  Result := Default(TRtSet8);
end;

function RtRetPascalEvent: TRtEvent; pascal;
begin
  Result := Default(TRtEvent);
end;

function RtRetPascalDouble: Double; pascal;
begin
  Result := Default(Double);
end;

function RtRetSafeRec4: TRtRec4; safecall;
begin
  Result := Default(TRtRec4);
end;

function RtRetSafeText: string; safecall;
begin
  Result := Default(string);
end;

function RtRetSafeDouble: Double; safecall;
begin
  Result := Default(Double);
end;

procedure RtRetSafeNone; safecall;
begin
  RtSink(1);
end;

function TRtHost.RetRec4: TRtRec4;
begin
  Result := Default(TRtRec4);
end;

function TRtHost.RetRec8: TRtRec8;
begin
  Result := Default(TRtRec8);
end;

function TRtHost.RetText: string;
begin
  Result := Default(string);
end;

function TRtHost.RetTextRec: TRtTextRec;
begin
  Result := Default(TRtTextRec);
end;

class function TRtHost.RetClassRec8: TRtRec8;
begin
  Result := Default(TRtRec8);
end;

class function TRtHost.RetStaticRec8: TRtRec8;
begin
  Result := Default(TRtRec8);
end;

class function TRtHost.RetStaticText: string;
begin
  Result := Default(string);
end;

function TRtDerived.AbsText(AOne, ATwo: Integer): string;
begin
  Result := inherited AbsText(AOne, ATwo);
end;

function TRtDerived.AbsFar(AOne, ATwo, AThree, AFour: Integer): string;
begin
  Result := inherited AbsFar(AOne, ATwo, AThree, AFour);
end;

function TRtDerived.AbsInt(AOne, ATwo, AThree: Integer): Integer;
begin
  Result := inherited AbsInt(AOne, ATwo, AThree);
end;

function TRtDerived.AbsWide(AOne, ATwo: Integer): TRtRec16;
begin
  Result := inherited AbsWide(AOne, ATwo);
end;

function TRtDerived.AbsSafe(AOne, ATwo: Integer): Integer; safecall;
begin
  Result := inherited AbsSafe(AOne, ATwo);
end;

procedure TRtDerived.AbsProc(AOne, ATwo, AThree: Integer);
begin
  inherited AbsProc(AOne, ATwo, AThree);
end;

class function TRtDerived.AbsClass(AOne, ATwo: Integer): string;
begin
  Result := inherited AbsClass(AOne, ATwo);
end;

function TRtDerived.AbsOpen(const AItems: array of Integer; AOne: Integer): string;
begin
  Result := inherited AbsOpen(AItems, AOne);
end;

function TRtDerived.AbsRec8(AOne, ATwo: Integer): TRtRec8;
begin
  Result := inherited AbsRec8(AOne, ATwo);
end;

function TRtDerived.AbsManaged(AOne, ATwo: Integer): TRtTextRec;
begin
  Result := inherited AbsManaged(AOne, ATwo);
end;

function TRtDerived.AbsStd(AOne, ATwo: Integer): string; stdcall;
begin
  Result := inherited AbsStd(AOne, ATwo);
end;

function TRtDerived.AbsDynamic(AOne, ATwo: Integer): string;
begin
  Result := inherited AbsDynamic(AOne, ATwo);
end;

// A safecall method turns an exception into the code it returns, and
// its caller turns a code of failure into an exception of another class.
// The one the probe raises in AbsSafe ends here.
function TRtDerived.SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer): HResult;
begin
  Result := 0;
end;

// Calls every function that returns one of the types, so that each is
// part of the program.
procedure RtReturnCells;
var
  LHost: TRtHost;
begin
  RtRetRec1;
  RtRetRec2;
  RtRetRec3;
  RtRetRec4;
  RtRetRec5;
  RtRetRec6;
  RtRetRec7;
  RtRetRec8;
  RtRetRec9;
  RtRetRec16;
  RtRetVariantRec;
  RtRetDoubleRec;
  RtRetSingleRec;
  RtRetTextRec;
  RtRetAnsiRec;
  RtRetWideRec;
  RtRetIntfRec;
  RtRetItemsRec;
  RtRetNestRec;
  RtRetTextsRec;
  RtRetManagedRec;
  RtRetInitRec;
  RtRetFinalRec;
  RtRetAssignRec;
  RtRetEqualRec;
  RtRetMethodRec;
  RtRetHolderRec;
  RtRetArr1;
  RtRetArr2;
  RtRetArr3;
  RtRetArr4;
  RtRetArr5;
  RtRetArr6;
  RtRetArr7;
  RtRetArr8;
  RtRetArr9;
  RtRetInts2;
  RtRetTexts1;
  RtRetSet1;
  RtRetSet2;
  RtRetSet4;
  RtRetSet5;
  RtRetSet6;
  RtRetSet7;
  RtRetSet8;
  RtRetSet9;
  RtRetObj1;
  RtRetObj2;
  RtRetObj3;
  RtRetObj4;
  RtRetObj8;
  RtRetObj12;
  RtRetTextObj;
  RtRetPropObj;
  RtRetProc;
  RtRetEvent;
  RtRetRef;
  RtRetBoxInt;
  RtRetBoxInt64;
  RtRetBoxText;
  RtRetBoxRec3;
  RtRetReal48;
  RtRetComp;
  RtRetCurrency;
  RtRetExtended;
  RtRetUInt64;
  RtRetOleVariant;
  RtRetUtf8;
  RtRetRaw;
  RtRetShort;
  RtRetShort3;
  RtRetPChar;
  RtRetClass;
  RtRetEnum;
  RtRetBool;
  RtRetChar;
  RtRetTextItems;
  RtRetDate;
  RtRetWideText;
  RtRetIntf;
  RtRetVariant;
  RtRetStdRec3;
  RtRetStdRec4;
  RtRetStdRec8;
  RtRetStdTextRec;
  RtRetStdInt64;
  RtRetStdSet8;
  RtRetStdEvent;
  RtRetStdDouble;
  RtRetCdeclRec3;
  RtRetCdeclRec4;
  RtRetCdeclRec8;
  RtRetCdeclTextRec;
  RtRetCdeclInt64;
  RtRetCdeclSet8;
  RtRetCdeclEvent;
  RtRetCdeclDouble;
  RtRetPascalRec3;
  RtRetPascalRec4;
  RtRetPascalRec8;
  RtRetPascalTextRec;
  RtRetPascalInt64;
  RtRetPascalSet8;
  RtRetPascalEvent;
  RtRetPascalDouble;
  RtRetSafeRec4;
  RtRetSafeText;
  RtRetSafeDouble;
  RtRetSafeNone;
  LHost := TRtHost.Create;
  try
    RtSink(SizeOf(LHost.RetRec4));
    RtSink(SizeOf(LHost.RetRec8));
    RtSink(Length(LHost.RetText));
    RtSink(Length(LHost.RetTextRec.RtText));
    RtSink(SizeOf(LHost.RetClassRec8));
  finally
    LHost.Free;
  end;
  RtSink(SizeOf(TRtHost.RetStaticRec8));
  RtSink(Length(TRtHost.RetStaticText));
end;

// The handler of a call of an abstract method while the probe runs.
procedure RtAbortAbstract;
begin
  Abort;
end;

// Calls the abstract method ARoutine of ABase through its override; the
// call ends in the exception RtAbortAbstract raises.
procedure RtCallAbstract(ABase: TRtBase; ARoutine: Integer);
begin
  try
    case ARoutine of
      1: ABase.AbsText(RtInt(1, 0), RtInt(1, 1));
      2: ABase.AbsFar(RtInt(2, 0), RtInt(2, 1), RtInt(2, 2), RtInt(2, 3));
      3: ABase.AbsInt(RtInt(3, 0), RtInt(3, 1), RtInt(3, 2));
      4: ABase.AbsWide(RtInt(4, 0), RtInt(4, 1));
      5: ABase.AbsSafe(RtInt(5, 0), RtInt(5, 1));
      6: ABase.AbsProc(RtInt(6, 0), RtInt(6, 1), RtInt(6, 2));
      7: ABase.AbsClass(RtInt(7, 0), RtInt(7, 1));
      8: ABase.AbsOpen([RtInt(8, 0), RtInt(8, 1), RtInt(8, 2)], RtInt(8, 3));
      9: ABase.AbsRec8(RtInt(9, 0), RtInt(9, 1));
      10: ABase.AbsManaged(RtInt(10, 0), RtInt(10, 1));
      11: ABase.AbsStd(RtInt(11, 0), RtInt(11, 1));
      12: ABase.AbsDynamic(RtInt(12, 0), RtInt(12, 1));
    end;
  except
    on EAbort do
      Inc(GRtAborted);
  end;
end;

procedure ReturnTypesProbe(ASeed: Integer);
var
  LBase : TRtBase;
  LSaved: procedure;
begin
  GRtSeed := ASeed;
  RtReturnCells;
  LSaved := AbstractErrorProc;
  AbstractErrorProc := RtAbortAbstract;
  LBase := TRtDerived.Create;
  try
    RtSink(GRtAborted); // RT-BP: Abstract
    for var LRoutine: Integer := 1 to 12 do
      RtCallAbstract(LBase, LRoutine);
  finally
    LBase.Free;
    AbstractErrorProc := LSaved;
  end;
end;

end.
