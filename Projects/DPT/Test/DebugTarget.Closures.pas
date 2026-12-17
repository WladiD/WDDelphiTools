unit DebugTarget.Closures;

// Fixture unit for Test.DPT.Rsm.Closures: anonymous methods and the
// classes the compiler makes for the variables they capture. Such a class
// is named after its routine with "$ActRec" behind it; the routine that
// creates the anonymous method holds an instance of it in a local named
// __frame, and the body of the anonymous method is a method of it, so
// Self is that instance there. A captured variable is a field of the
// class and no local of either routine.
//
// Declared here:
//
//   * ClCaptures -- captures locals of several types (Integer, a record,
//     an enumeration, a ShortInt, a Byte, a string) and a parameter that
//     is changed after it was captured; LClPlain and AText are not
//     captured and stay ordinary locals.
//   * TClNarrow -- a plain record whose signed narrow fields are followed
//     by a field at the very next offset.
//   * ClInline -- captures an inline variable of the routine's outer
//     block and one declared inside a loop.
//   * ClOverload -- three overloads that are declared in the
//     implementation only. Each creates an anonymous method, and all
//     three classes get the same name. Each captures a variable named
//     LClPick, at another offset and with another value.
//   * ClSameName -- a routine that DebugTarget.Closures.Other declares
//     under the same name, with other captured variables.
//   * ClNested -- an anonymous method that creates an anonymous method.
//   * TClHost.ClMake -- a method: the class captures Self.
//   * TClBox<T>.ClGetter -- a method of a generic class.
//   * ClNoCapture -- an anonymous method that captures nothing.
//   * ClTwins -- two blocks that each declare an inline variable LClTwin
//     and capture it: one class with two fields of one name.
//   * ClMixed -- two blocks that each declare an inline variable LClMix;
//     only the first is captured: a field and a local of one name.
//   * ClosuresProbe -- the routine DebugTarget.dpr calls. Its argument is
//     the seed every value the tests expect follows from.
//
// Breakpoint lines carry a trailing "// CL-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TClFunc = reference to function: Integer;

  TClFuncOf<T> = reference to function: T;

  TClPoint = record
    ClX: Integer;
    ClY: Integer;
  end;

  TClColor = (clcRed, clcGreen, clcBlue);

  TClNarrow = record
    ClShort: ShortInt;
    ClByte : Byte;
    ClSmall: SmallInt;
    ClWord : Word;
  end;

  TClHost = class
  public
    FClBase : Integer;
    FClColor: TClColor;
    FClPoint: TClPoint;
    constructor Create(ABase: Integer);
    function ClMake(AAdd: Integer): TClFunc;
  end;

  TClBox<T> = class
  public
    FClItem: T;
    function ClGetter(ACount: Integer): TClFuncOf<T>;
  end;

procedure ClosuresProbe(ASeed: Integer);

implementation

var
  GClSink: Integer;

{ TClHost }

constructor TClHost.Create(ABase: Integer);
begin
  inherited Create;
  FClBase := ABase;
  FClColor := clcBlue;
  FClPoint.ClX := ABase + 1;
  FClPoint.ClY := ABase + 2;
end;

function TClHost.ClMake(AAdd: Integer): TClFunc;
var
  LClLocal: Integer;
begin
  LClLocal := AAdd + 1;
  Result :=
    function: Integer
    begin
      Result := FClBase + AAdd + LClLocal; // CL-BP: method body
    end;
  Inc(GClSink, LClLocal + FClPoint.ClX); // CL-BP: method outer
end;

{ TClBox<T> }

function TClBox<T>.ClGetter(ACount: Integer): TClFuncOf<T>;
begin
  Result :=
    function: T
    begin
      if ACount > 0 then // CL-BP: generic body
        Result := FClItem
      else
        Result := Default(T);
    end;
end;

procedure ClCaptures(ASeed: Integer; const AText: string; AStep: Integer);
var
  LClByte  : Byte;
  LClColor : TClColor;
  LClCount : Integer;
  LClFunc  : TClFunc;
  LClNarrow: TClNarrow;
  LClPlain : Integer;
  LClPoint : TClPoint;
  LClShort : ShortInt;
  LClText  : string;
begin // CL-BP: entry
  LClCount := ASeed + 1;
  LClPoint.ClX := ASeed + 2;
  LClPoint.ClY := ASeed + 3;
  LClColor := clcGreen;
  LClShort := ShortInt(-ASeed - 4);
  LClByte := Byte(ASeed + 5);
  LClText := AText + '!';
  LClPlain := ASeed + 6;
  LClNarrow.ClShort := ShortInt(-ASeed - 8);
  LClNarrow.ClByte := Byte(ASeed + 9);
  LClNarrow.ClSmall := SmallInt(-ASeed - 10);
  LClNarrow.ClWord := Word(ASeed + 11);
  LClFunc :=
    function: Integer
    begin
      Result := LClCount + LClPoint.ClX + LClPoint.ClY + Ord(LClColor) + LClShort + LClByte + Length(LClText) + AStep; // CL-BP: body
    end;
  // The parameter was captured when the routine was entered; from then on
  // the routine works with the captured copy.
  Inc(AStep, 1000);
  Inc(GClSink, LClFunc() + LClPlain + LClNarrow.ClShort + LClNarrow.ClSmall); // CL-BP: outer
end;

function ClInline(ASeed: Integer): Integer;
var
  LClFunc: TClFunc;
begin
  Result := 0;
  var LClTop: Integer := ASeed + 21;
  for var LClIndex: Integer := 1 to 2 do
  begin
    var LClBlock: Integer := ASeed + 22 + LClIndex;
    LClFunc :=
      function: Integer
      begin
        Result := LClTop + LClBlock; // CL-BP: inline body
      end;
    Inc(Result, LClFunc()); // CL-BP: inline outer
  end;
end;

function ClOverload(AValue: Integer): TClFunc; overload;
var
  LClPick: Integer;
begin
  LClPick := AValue + 41;
  Result :=
    function: Integer
    begin
      Result := LClPick + AValue; // CL-BP: overload first body
    end;
  Inc(GClSink, LClPick); // CL-BP: overload first outer
end;

function ClOverload(const AText: string): TClFunc; overload;
var
  LClPick: Integer;
  LClWide: Int64;
begin
  LClWide := Int64(Length(AText)) + 1;
  LClPick := Length(AText) + 42;
  Result :=
    function: Integer
    begin
      Result := LClPick + Integer(LClWide) + Length(AText); // CL-BP: overload second body
    end;
  Inc(GClSink, LClPick); // CL-BP: overload second outer
end;

function ClOverload(AFlag: Boolean): TClFunc; overload;
var
  LClA   : Integer;
  LClB   : Integer;
  LClPick: Integer;
begin
  LClA := Ord(AFlag) + 1;
  LClB := Ord(AFlag) + 2;
  LClPick := Ord(AFlag) + 43;
  Result :=
    function: Integer
    begin
      Result := LClPick + LClA + LClB + Ord(AFlag); // CL-BP: overload third body
    end;
  Inc(GClSink, LClPick); // CL-BP: overload third outer
end;

function ClSameName(ASeed: Integer): Integer;
var
  LClFunc  : TClFunc;
  LClMine  : Integer;
  LClShared: Integer;
begin
  LClMine := ASeed + 51;
  LClShared := ASeed + 52;
  LClFunc :=
    function: Integer
    begin
      Result := LClMine + LClShared; // CL-BP: same name body
    end;
  Result := LClFunc(); // CL-BP: same name outer
end;

function ClNested(ASeed: Integer): Integer;
var
  LClOuterFunc: TClFunc;
  LClOuterVar : Integer;
begin
  LClOuterVar := ASeed + 61;
  LClOuterFunc :=
    function: Integer
    var
      LClInnerFunc: TClFunc;
      LClInnerVar : Integer;
    begin
      LClInnerVar := ASeed + 62;
      LClInnerFunc :=
        function: Integer
        begin
          Result := LClOuterVar + LClInnerVar; // CL-BP: nested inner
        end;
      Result := LClInnerFunc() + LClInnerVar; // CL-BP: nested middle
    end;
  Result := LClOuterFunc(); // CL-BP: nested outer
end;

function ClNoCapture: Integer;
var
  LClFunc: TClFunc;
begin
  LClFunc :=
    function: Integer
    begin
      Result := 7;
    end;
  Result := LClFunc(); // CL-BP: no capture
end;

function ClTwins(ASeed: Integer): Integer;
var
  LClFunc: TClFunc;
begin
  Result := 0;
  if ASeed > 0 then
  begin
    var LClTwin: Integer := ASeed + 31;
    LClFunc :=
      function: Integer
      begin
        Result := LClTwin; // CL-BP: twin first body
      end;
    Inc(Result, LClFunc()); // CL-BP: twin first outer
  end;
  if ASeed > 1 then
  begin
    var LClTwin: Int64 := Int64(ASeed) + 32;
    LClFunc :=
      function: Integer
      begin
        Result := Integer(LClTwin); // CL-BP: twin second body
      end;
    Inc(Result, LClFunc()); // CL-BP: twin second outer
  end;
end;

function ClMixed(ASeed: Integer): Integer;
var
  LClFunc: TClFunc;
begin
  Result := 0;
  if ASeed > 0 then
  begin
    var LClMix: Integer := ASeed + 91;
    LClFunc :=
      function: Integer
      begin
        Result := LClMix; // CL-BP: mixed body
      end;
    Inc(Result, LClFunc()); // CL-BP: mixed first
  end;
  if ASeed > 1 then
  begin
    var LClMix: Int64 := Int64(ASeed) + 92;
    Inc(Result, Integer(LClMix)); // CL-BP: mixed second
  end;
end;

procedure ClosuresProbe(ASeed: Integer);
var
  LClBox : TClBox<Integer>;
  LClFunc: TClFunc;
  LClHost: TClHost;
  LClItem: TClFuncOf<Integer>;
begin
  ClCaptures(ASeed, 'closure', ASeed + 7);
  Inc(GClSink, ClInline(ASeed));
  LClFunc := ClOverload(ASeed);
  Inc(GClSink, LClFunc());
  LClFunc := ClOverload('text');
  Inc(GClSink, LClFunc());
  LClFunc := ClOverload(True);
  Inc(GClSink, LClFunc());
  Inc(GClSink, ClSameName(ASeed));
  Inc(GClSink, ClNested(ASeed));
  LClHost := TClHost.Create(ASeed + 71);
  try
    LClFunc := LClHost.ClMake(ASeed + 72);
    Inc(GClSink, LClFunc());
    LClFunc := nil;
  finally
    LClHost.Free;
  end;
  LClBox := TClBox<Integer>.Create;
  try
    LClBox.FClItem := ASeed + 81;
    LClItem := LClBox.ClGetter(ASeed + 82);
    Inc(GClSink, LClItem());
    LClItem := nil;
  finally
    LClBox.Free;
  end;
  Inc(GClSink, ClNoCapture);
  Inc(GClSink, ClTwins(ASeed));
  Inc(GClSink, ClMixed(ASeed));
  if GClSink = -1 then
    Writeln('ClNever');
  Writeln('ClDone');
end;

end.
