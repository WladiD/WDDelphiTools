unit DebugTarget.ImplicitSelf;

// Fixture unit for Test.DPT.ImplicitSelf: a member of the object written
// without Self. In a method the source lets a name be a member of the
// object -- FIsBase for Self.FIsBase -- after the locals and parameters
// and before the variables of the units.
//
// Declared here:
//
//   * TIsHost.IsMethod -- a method with a parameter, a local, and a local
//     that has the name of a field of the ancestor (FIsRoot).
//   * TIsHost.GIsTwin -- a field with the name of the unit variable
//     GIsTwin; GIsPlain is a unit variable only.
//   * TIsHost.IsMake -- an anonymous method that uses the object;
//     TIsHost.IsMakeFree -- one that does not.
//   * TIsHost.IsMake itself -- the method that creates the anonymous
//     method: its Self is a captured parameter. Its local FIsHidden has
//     the name of a field of the object and is captured as well.
//   * TIsHost.IsClassMethod -- a class method: Self is the class, not an
//     object.
//   * TIsRoot.IsRootMethod -- a method of the ancestor, called for a
//     TIsHost: the object has the field GIsTwin, the class the method
//     belongs to has not.
//   * TIsComp.IsCompMethod, TIsBare.IsBareMethod -- methods of classes
//     that inherit from TComponent, a class of another unit; TIsBare
//     declares no field of its own.
//   * TIsGenChild.IsGenMethod -- a method of a class whose parent is an
//     instance of a generic class; TIsGen<T>.IsGenBase -- a method of the
//     generic class itself, with the property IsGenProp.
//   * TIsOuter.TIsInner.IsInnerMethod -- a method of a class declared
//     inside another class.
//   * TIsHost.IsBase is a public property, TIsHost.IsPub a published
//     and TIsHost.IsHidden a protected one: the protected one is not in
//     the runtime type information.
//   * TIsRec.IsSum -- a method of a record: Self is the record.
//   * TIsOld.IsOldSum -- a method of an old-style object: Self is the
//     object, which is no instance of a class. TIsOld inherits from
//     TIsOldBase.
//   * TIsIntHelper.IsTwice -- a method of a helper for SmallInt: Self is
//     the number.
//   * ImplicitSelfProbe -- the routine DebugTarget.dpr calls; it has no
//     Self. Its argument is the seed every value the tests expect follows
//     from.
//
// Breakpoint lines carry a trailing "// IS-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses
  System.Classes;

type
  TIsFunc = reference to function: Integer;

  TIsPoint = record
    IsX: Integer;
    IsY: Integer;
  end;

  TIsColor = (iscRed, iscGreen, iscBlue);

  TIsRoot = class
  public
    FIsRoot: Integer;
    function IsRootMethod(AAdd: Integer): Integer;
  end;

  {$M+}
  TIsHost = class(TIsRoot)
  private
    FIsHidden: Integer;
  protected
    property IsHidden: Integer read FIsHidden;
  public
    FIsBase : Integer;
    FIsName : string;
    FIsPoint: TIsPoint;
    FIsColor: TIsColor;
    FIsNext : TIsHost;
    GIsTwin : Integer;
    constructor Create(ABase: Integer);
    destructor Destroy; override;
    function IsMethod(AIsArg: Integer): Integer;
    function IsMake: TIsFunc;
    function IsMakeFree(AAdd: Integer): TIsFunc;
    class function IsClassMethod(AValue: Integer): Integer;
    property IsBase: Integer read FIsBase;
  published
    property IsPub: Integer read FIsBase;
  end;
  {$M-}

  TIsComp = class(TComponent)
  public
    FIsOwn: Integer;
    function IsCompMethod(AAdd: Integer): Integer;
  end;

  TIsBare = class(TComponent)
  public
    function IsBareMethod(AAdd: Integer): Integer;
  end;

  TIsGen<T> = class
  public
    FIsGen: T;
    function IsGenBase(AAdd: Integer): Integer;
    property IsGenProp: T read FIsGen;
  end;

  TIsGenChild = class(TIsGen<Integer>)
  public
    FIsChild: Integer;
    function IsGenMethod(AAdd: Integer): Integer;
  end;

  TIsOuter = class
  public
    type
      TIsInner = class
      public
        FIsIn: Integer;
        function IsInnerMethod(AAdd: Integer): Integer;
        property IsIn: Integer read FIsIn;
      end;
  end;

  TIsRec = record
    IsValue: Integer;
    IsOther: Integer;
    function IsSum(AAdd: Integer): Integer;
  end;

  TIsOldBase = object
    IsOldBase: Integer;
  end;

  TIsOld = object(TIsOldBase)
    IsOldValue: Integer;
    IsOldOther: Integer;
    function IsOldSum(AAdd: Integer): Integer;
  end;

  TIsIntHelper = record helper for SmallInt
    function IsTwice(AAdd: Integer): Integer;
  end;

var
  GIsPlain: Integer;
  GIsTwin : Integer;

procedure ImplicitSelfProbe(ASeed: Integer);

implementation

var
  GIsSink: Integer;

{ TIsRoot }

function TIsRoot.IsRootMethod(AAdd: Integer): Integer;
begin
  Result := FIsRoot + AAdd + GIsTwin; // IS-BP: root method
end;

{ TIsHost }

constructor TIsHost.Create(ABase: Integer);
begin
  inherited Create;
  FIsBase := ABase;
  FIsName := 'IsHost';
  FIsPoint.IsX := ABase + 1;
  FIsPoint.IsY := ABase + 2;
  FIsRoot := ABase + 3;
  FIsHidden := ABase + 4;
  GIsTwin := ABase + 5;
  FIsColor := iscBlue;
end;

destructor TIsHost.Destroy;
begin
  FIsNext.Free;
  inherited Destroy;
end;

function TIsHost.IsMethod(AIsArg: Integer): Integer;
var
  FIsRoot : Integer;
  LIsLocal: Integer;
begin
  FIsRoot := AIsArg + 1;
  LIsLocal := AIsArg + 2;
  Result := FIsBase + FIsRoot + LIsLocal + FIsHidden + GIsTwin + GIsPlain; // IS-BP: method
end;

function TIsHost.IsMake: TIsFunc;
var
  FIsHidden: Integer;
  LIsCap   : Integer;
begin
  LIsCap := FIsBase + 100;
  FIsHidden := FIsBase + 200;
  Inc(GIsSink, LIsCap + GIsTwin + FIsHidden); // IS-BP: make
  Result :=
    function: Integer
    begin
      Result := FIsBase + LIsCap + GIsTwin + FIsHidden; // IS-BP: body
    end;
end;

function TIsHost.IsMakeFree(AAdd: Integer): TIsFunc;
begin
  Result :=
    function: Integer
    begin
      Result := AAdd + GIsPlain; // IS-BP: free body
    end;
end;

class function TIsHost.IsClassMethod(AValue: Integer): Integer;
begin
  Result := AValue + GIsPlain; // IS-BP: class method
end;

{ TIsComp }

function TIsComp.IsCompMethod(AAdd: Integer): Integer;
begin
  Result := FIsOwn + Tag + AAdd; // IS-BP: comp method
end;

{ TIsBare }

function TIsBare.IsBareMethod(AAdd: Integer): Integer;
begin
  Result := Tag + AAdd; // IS-BP: bare method
end;

{ TIsGen<T> }

function TIsGen<T>.IsGenBase(AAdd: Integer): Integer;
begin
  Result := AAdd + GIsPlain; // IS-BP: gen base method
end;

{ TIsOuter.TIsInner }

function TIsOuter.TIsInner.IsInnerMethod(AAdd: Integer): Integer;
begin
  Result := FIsIn + AAdd; // IS-BP: inner method
end;

{ TIsGenChild }

function TIsGenChild.IsGenMethod(AAdd: Integer): Integer;
begin
  Result := FIsGen + FIsChild + AAdd; // IS-BP: gen method
end;

{ TIsRec }

function TIsRec.IsSum(AAdd: Integer): Integer;
begin
  Result := IsValue + IsOther + AAdd; // IS-BP: record method
end;

{ TIsOld }

function TIsOld.IsOldSum(AAdd: Integer): Integer;
begin
  Result := IsOldValue + IsOldOther + AAdd; // IS-BP: object method
end;

{ TIsIntHelper }

function TIsIntHelper.IsTwice(AAdd: Integer): Integer;
begin
  Result := Self * 2 + AAdd; // IS-BP: helper method
end;

procedure ImplicitSelfProbe(ASeed: Integer);
var
  LIsBare : TIsBare;
  LIsComp : TIsComp;
  LIsFunc : TIsFunc;
  LIsGen  : TIsGenChild;
  LIsHost : TIsHost;
  LIsInner: TIsOuter.TIsInner;
  LIsOld  : TIsOld;
  LIsRec  : TIsRec;
  LIsSmall: SmallInt;
begin
  GIsTwin := ASeed + 20;
  GIsPlain := ASeed + 21;
  LIsHost := TIsHost.Create(ASeed + 1);
  try
    LIsHost.FIsNext := TIsHost.Create(ASeed + 11);
    Inc(GIsSink, LIsHost.IsMethod(ASeed + 30));
    LIsFunc := LIsHost.IsMake();
    Inc(GIsSink, LIsFunc());
    LIsFunc := LIsHost.IsMakeFree(ASeed + 40);
    Inc(GIsSink, LIsFunc());
    LIsFunc := nil;
    Inc(GIsSink, TIsHost.IsClassMethod(ASeed + 50));
    Inc(GIsSink, LIsHost.IsRootMethod(ASeed + 80));
  finally
    LIsHost.Free;
  end;
  LIsRec.IsValue := ASeed + 60;
  LIsRec.IsOther := ASeed + 61;
  Inc(GIsSink, LIsRec.IsSum(ASeed + 62));
  LIsOld.IsOldBase := ASeed + 64;
  LIsOld.IsOldValue := ASeed + 65;
  LIsOld.IsOldOther := ASeed + 66;
  Inc(GIsSink, LIsOld.IsOldSum(ASeed + 67));
  LIsComp := TIsComp.Create(nil);
  try
    LIsComp.Name := 'IsComp';
    LIsComp.Tag := ASeed + 70;
    LIsComp.FIsOwn := ASeed + 71;
    Inc(GIsSink, LIsComp.IsCompMethod(ASeed + 72));
  finally
    LIsComp.Free;
  end;
  LIsBare := TIsBare.Create(nil);
  try
    LIsBare.Name := 'IsBare';
    LIsBare.Tag := ASeed + 75;
    Inc(GIsSink, LIsBare.IsBareMethod(ASeed + 76));
  finally
    LIsBare.Free;
  end;
  LIsGen := TIsGenChild.Create;
  try
    LIsGen.FIsGen := ASeed + 85;
    LIsGen.FIsChild := ASeed + 86;
    Inc(GIsSink, LIsGen.IsGenMethod(ASeed + 87));
    Inc(GIsSink, LIsGen.IsGenBase(ASeed + 88));
  finally
    LIsGen.Free;
  end;
  LIsInner := TIsOuter.TIsInner.Create;
  try
    LIsInner.FIsIn := ASeed + 95;
    Inc(GIsSink, LIsInner.IsInnerMethod(ASeed + 96));
  finally
    LIsInner.Free;
  end;
  LIsSmall := SmallInt(ASeed + 90);
  Inc(GIsSink, LIsSmall.IsTwice(ASeed + 91));
  Inc(GIsSink, GIsTwin + GIsPlain); // IS-BP: probe
  if GIsSink = -1 then
    Writeln('IsNever');
end;

end.
