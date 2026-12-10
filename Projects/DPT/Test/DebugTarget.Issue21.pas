unit DebugTarget.Issue21;

// GitHub issue #21 fixtures (https://github.com/WladiD/WDDelphiTools/issues/21).
// Declared in a SEPARATE unit on purpose (see DebugTarget.IfaceProbe for the
// rationale): inline additions to DebugTarget.dpr shift its hard-coded
// breakpoint lines and tip the file-offset-proximity resolvers.
//
// Breakpoint lines are NOT hard-coded in the tests. Every line a test stops
// on carries a trailing "// I21-BP: <name>" marker comment; the tests look
// the line number up in this source file at run time, so the unit can grow
// without re-pinning constants. Keep each marker name unique.
//
// Shapes exercised:
//
//   * I21PlaceNextTo -- a proc-local constant whose name contains a 'c'
//     (cI21Gap), followed by inline variables with an INFERRED type. The
//     constant is emitted as a $25 record the scanner did not consume; its
//     name bytes were then walked one by one and the 'c' ($63) was taken for
//     SCOPE_END, so every local declared after the constant vanished
//     (DPT.Rsm.Format.md §4.6.1).
//   * The virtual TI21Derived.SetBounds call and the plain I21Touch call --
//     step_over must run the callee and stop on the caller's next line, not
//     at the callee's entry (before its prologue).
//   * TI21LayoutA.Arrange / TI21LayoutB.Arrange -- two methods that each
//     declare a nested routine with the SAME name (FitToScroll) but different
//     locals. Nested routines are stored under their bare name, so the second
//     one used to be dropped as a duplicate (DPT.Rsm.Format.md §4.1,
//     "Duplicate-name handling").
//   * TI21ClassWithAnExceptionallyLongNameForTheProcRecordCap -- a method
//     whose qualified "Class.Method" name is longer than 64 characters. The
//     $28 record stores it in full (1-byte length), but the scanner capped
//     proc names at 64 and dropped the record; a PC inside the method was
//     then attributed to the PRECEDING registered proc -- its last nested
//     routine -- whose locals get_locals handed out (DPT.Rsm.Format.md §4.1).
//   * I21Scale -- two overloads. Overloads share one $28 name as well; only
//     the first used to be registered.
//   * I21Depth -- a recursive function. Stepping over the recursive call
//     must end in the activation the step started in, although the deeper
//     activations return through the very same return address first.
//   * TI21Window.Arrange -- the follow-up sample of the issue (DptRepro2),
//     kept statement for statement: a method with three parameters (Self and
//     the two Booleans use up the Win32 registers, so the Integer travels on
//     the STACK), two nested routines, an inline record variable inside an
//     if/try block and an inline FOR-LOOP variable.
//   * I21MixedParams -- a Double in front of an Integer. On Win32 the Double
//     is passed on the stack and does not take a register, so the Integer is
//     the FIRST register parameter (EAX) although it is declared second.
//   * I21OptimizedSum -- five Integer parameters in a routine compiled with
//     {$OPTIMIZATION ON}{$STACKFRAMES OFF}. dcc32 still builds an EBP frame
//     for it, but its prologue loads the stack-passed parameters into
//     callee-saved registers and their records name those registers; dcc64
//     saves three registers instead of one in front of the frame.
//   * I21InlineTypes -- block-scoped inline variables of the built-in types
//     (Boolean, ShortInt, Word, Cardinal, Int64, Double, string). A
//     variable's record carries its type only as an index into THIS unit's
//     import list, so `evaluate` has to resolve the index per unit to pick
//     the right formatter and width.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

procedure Issue21Probe;

implementation

uses
  System.Types;

type
  TI21Base = class
  public
    procedure SetBounds(ALeft, ATop, AWidth, AHeight: Integer); virtual;
  end;

  TI21Derived = class(TI21Base)
  public
    FI21Left  : Integer;
    FI21Top   : Integer;
    FI21Width : Integer;
    FI21Height: Integer;
    procedure SetBounds(ALeft, ATop, AWidth, AHeight: Integer); override;
  end;

  TI21LayoutA = class
  public
    FI21ResultA: Integer;
    procedure Arrange(AFlag: Boolean);
  end;

  TI21LayoutB = class
  public
    FI21ResultB: Integer;
    procedure Arrange(AFlag: Boolean);
  end;

  TI21ClassWithAnExceptionallyLongNameForTheProcRecordCap = class
  public
    FI21Long: Integer;
    procedure ArrangeControlsInsideTheScrollableAreaOfTheForm(AFlag: Boolean);
  end;

  TI21Window = class
  public
    FI21WinWidth : Integer;
    FI21WinHeight: Integer;
    FI21Resized  : Boolean;
    procedure Arrange(AChangeWidth: Boolean = False; AChangeHeight: Boolean = False;
      AExtraRuns: Integer = 0);
  end;

var
  GI21Touched: Integer;

procedure TI21Base.SetBounds(ALeft, ATop, AWidth, AHeight: Integer);
begin
end;

procedure TI21Derived.SetBounds(ALeft, ATop, AWidth, AHeight: Integer);
begin
  inherited;
  FI21Left := ALeft; // I21-BP: setbounds-body
  FI21Top := ATop;
  FI21Width := AWidth;
  FI21Height := AHeight;
end;

procedure I21Touch(AFirst, ASecond: Integer);
begin
  GI21Touched := AFirst + ASecond;
end;

procedure I21PlaceNextTo(const AObj: TI21Derived; const ARef: TI21Derived);
const
  cI21Gap = 15;
begin
  var LI21Top := ARef.FI21Top + 15;
  var LI21Width := AObj.FI21Width + 127;
  AObj.SetBounds(ARef.FI21Left + ARef.FI21Width + cI21Gap, LI21Top, LI21Width, AObj.FI21Height + 23); // I21-BP: virtual-call
  I21Touch(LI21Top, LI21Width); // I21-BP: static-call
  Writeln('I21Place ', AObj.FI21Left, ' ', AObj.FI21Top, ' ', AObj.FI21Width, ' ', GI21Touched); Flush(Output); // I21-BP: after-calls
end;

procedure TI21LayoutA.Arrange(AFlag: Boolean);

  function FitToScroll: Boolean;
  begin
    var LI21HeightA := FI21ResultA + 100;
    Result := AFlag and (LI21HeightA > 0);
    Writeln('I21FitA ', LI21HeightA); Flush(Output); // I21-BP: fit-a
  end;

begin
  FI21ResultA := 1;
  if FitToScroll then
    Inc(FI21ResultA);
end;

procedure TI21LayoutB.Arrange(AFlag: Boolean);

  // Same nested-routine name as in TI21LayoutA.Arrange, different locals.
  function FitToScroll: Boolean;
  begin
    var LI21PadB: Int64 := Int64($0102030405060708);
    var LI21HeightB := FI21ResultB + 200;
    Result := AFlag and (LI21HeightB > 0) and (LI21PadB <> 0);
    Writeln('I21FitB ', LI21HeightB, ' ', LI21PadB); Flush(Output); // I21-BP: fit-b
  end;

begin
  var LI21SizeB: Integer := 11;
  FI21ResultB := 2;
  if FitToScroll then
    Inc(FI21ResultB, LI21SizeB);
  Writeln('I21ArrangeB ', FI21ResultB, ' ', LI21SizeB); Flush(Output); // I21-BP: arrange-b
end;

procedure TI21ClassWithAnExceptionallyLongNameForTheProcRecordCap.ArrangeControlsInsideTheScrollableAreaOfTheForm(AFlag: Boolean);

  function I21LongNested: Integer;
  begin
    var LI21NestedOnly := FI21Long + 1000;
    Result := LI21NestedOnly;
  end;

begin
  var LI21LongLocal: Integer := 77;
  FI21Long := 5;
  if AFlag then
    Inc(FI21Long, I21LongNested);
  Writeln('I21Long ', FI21Long, ' ', LI21LongLocal); Flush(Output); // I21-BP: long-name
end;

function I21Scale(AValue: Integer): Integer; overload;
begin
  var LI21ScaledInt := AValue * 2;
  Result := LI21ScaledInt; // I21-BP: overload-int
end;

function I21Scale(const AText: String): Integer; overload;
begin
  var LI21ScaledLen := Length(AText) * 3;
  Result := LI21ScaledLen; // I21-BP: overload-text
end;

function I21Depth(ALevel, ATopLevel: Integer): Integer;
begin
  if ALevel = ATopLevel then
    I21Touch(ALevel, ATopLevel); // I21-BP: recursion-top
  if ALevel > 0 then
    Result := I21Depth(ALevel - 1, ATopLevel) + 1 // I21-BP: recursion-call
  else
    Result := 0;
  GI21Touched := GI21Touched + Result; // I21-BP: recursion-after
end;

procedure TI21Window.Arrange(AChangeWidth: Boolean = False; AChangeHeight: Boolean = False;
  AExtraRuns: Integer = 0);

  function I21Measure(ABase: Integer): TPoint;
  begin
    Result := Point(ABase + FI21WinWidth, ABase + FI21WinHeight);
  end;

  function I21FitToScreen: Boolean;
  begin
    if FI21WinHeight > 0 then
    begin
      var LI21WinHeight := FI21WinHeight + 100;
      var LI21Screen := 768;
      if LI21WinHeight > LI21Screen then
        LI21WinHeight := LI21Screen;
      FI21WinHeight := LI21WinHeight;
      Result := True;
    end
    else
      Result := False;
  end;

begin
  if AChangeWidth or AChangeHeight then
  begin
    var LI21Size: TPoint;
    FI21Resized := False;
    try
      LI21Size := I21Measure(10);
      FI21WinWidth := LI21Size.X; // I21-BP: window-size
      FI21WinHeight := LI21Size.Y;
      if I21FitToScreen then
        FI21Resized := True;
    finally
      Writeln('I21Window ', FI21WinWidth, ' ', FI21WinHeight); Flush(Output);
    end;
  end;
  if AExtraRuns > 0 then
    for var LI21Run := 0 to AExtraRuns - 1 do
      Inc(FI21WinWidth, LI21Run); // I21-BP: window-loop
  Writeln('I21WindowDone ', FI21WinWidth); Flush(Output);
end;

function I21MixedParams(ARatio: Double; ACount: Integer): Integer;
begin
  Result := ACount + Trunc(ARatio);
  Writeln('I21Mixed ', Result); Flush(Output); // I21-BP: mixed-params
end;

{$IFOPT W+}{$DEFINE I21_OPTIMIZED_W_ON}{$ENDIF}
{$IFOPT O-}{$DEFINE I21_OPTIMIZED_O_OFF}{$ENDIF}
{$STACKFRAMES OFF}{$OPTIMIZATION ON}
function I21OptimizedSum(AOne, ATwo, AThree, AFour, AFive: Integer): Integer;
var
  LI21Pad: array[0..7] of Integer;
begin
  LI21Pad[AOne and 7] := ATwo;
  Result := LI21Pad[AOne and 7] + AThree + AFour + AFive;
  Writeln('I21Optimized ', Result, ' ', AFour, ' ', AFive); Flush(Output); // I21-BP: optimized-sum
end;
{$IFDEF I21_OPTIMIZED_O_OFF}{$OPTIMIZATION OFF}{$UNDEF I21_OPTIMIZED_O_OFF}{$ENDIF}
{$IFDEF I21_OPTIMIZED_W_ON}{$STACKFRAMES ON}{$UNDEF I21_OPTIMIZED_W_ON}{$ENDIF}

procedure I21InlineTypes(ASeed: Integer);
begin
  if ASeed > 0 then
  begin
    var LI21Flag : Boolean  := ASeed > 1;
    var LI21Small: ShortInt := ShortInt(-ASeed);
    var LI21Word : Word     := Word(500 + ASeed);
    var LI21Count: Cardinal := Cardinal(ASeed) * 1000;
    var LI21Big  : Int64    := Int64(ASeed) * 10000000000;
    var LI21Ratio: Double   := ASeed / 2;
    var LI21Text : string   := StringOfChar('x', ASeed);
    Writeln('I21InlineTypes ', LI21Flag, ' ', LI21Small, ' ', LI21Word, ' ', LI21Count, ' ', LI21Big, ' ', LI21Ratio:0:2, ' ', LI21Text); Flush(Output); // I21-BP: inline-types
  end;
end;

procedure Issue21Probe;
var
  LayoutA: TI21LayoutA;
  LayoutB: TI21LayoutB;
  LongOne: TI21ClassWithAnExceptionallyLongNameForTheProcRecordCap;
  Obj    : TI21Derived;
  Ref    : TI21Derived;
  Window : TI21Window;
begin
  LayoutA := nil;
  LayoutB := nil;
  LongOne := nil;
  Obj := nil;
  Window := nil;
  Ref := TI21Derived.Create;
  try
    Obj := TI21Derived.Create;
    LayoutA := TI21LayoutA.Create;
    LayoutB := TI21LayoutB.Create;
    Ref.SetBounds(15, 5, 373, 48);
    I21PlaceNextTo(Obj, Ref);
    LayoutA.Arrange(True);
    LayoutB.Arrange(True);
    LongOne := TI21ClassWithAnExceptionallyLongNameForTheProcRecordCap.Create;
    LongOne.ArrangeControlsInsideTheScrollableAreaOfTheForm(True);
    GI21Touched := I21Scale(21) + I21Scale('abc');
    GI21Touched := I21Depth(3, 3);
    Window := TI21Window.Create;
    Window.FI21WinWidth := 300;
    Window.FI21WinHeight := 200;
    Window.Arrange(True, True, 3);
    GI21Touched := I21MixedParams(2.5, 7);
    GI21Touched := I21OptimizedSum(11, 22, 33, 44, 55);
    I21InlineTypes(5);
    Writeln('I21Done ', GI21Touched); Flush(Output);
  finally
    Window.Free;
    LongOne.Free;
    LayoutB.Free;
    LayoutA.Free;
    Obj.Free;
    Ref.Free;
  end;
end;

end.
