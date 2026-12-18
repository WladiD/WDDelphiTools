unit DebugTarget.ClosureSelf;

// Fixture unit for Test.DPT.ClosureSelf: what Self means in the body of an
// anonymous method. The body's own Self parameter is the instance of the
// class of captured variables; the object of the method that contains the
// anonymous method is the field Self of such an instance -- when the
// anonymous method uses the object at all.
//
// Declared here:
//
//   * TCsHost.CsMake -- a method with an anonymous method that reads a
//     field of the object and a captured local.
//   * TCsHost.CsNested -- an anonymous method in an anonymous method; both
//     read a field of the object.
//   * TCsHost.CsNoSelf -- an anonymous method that does not use the
//     object: its class of captured variables has no field Self.
//   * TCsHost.CsShadow -- a captured local with the name of a field of the
//     object's class (FCsBase is a field of TCsHost and of the class of
//     captured variables).
//   * ClosureSelfProbe -- the routine DebugTarget.dpr calls. Its argument
//     is the seed every value the tests expect follows from.
//
// Breakpoint lines carry a trailing "// CS-BP: <name>" comment.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type
  TCsFunc = reference to function: Integer;

  TCsPoint = record
    CsX: Integer;
    CsY: Integer;
  end;

  TCsRoot = class
  public
    FCsRoot: Integer;
  end;

  TCsHost = class(TCsRoot)
  public
    FCsBase : Integer;
    FCsName : string;
    FCsPoint: TCsPoint;
    constructor Create(ABase: Integer);
    function CsMake(AAdd: Integer): TCsFunc;
    function CsNested(AAdd: Integer): TCsFunc;
    function CsNoSelf(AAdd: Integer): TCsFunc;
    function CsShadow(AAdd: Integer): TCsFunc;
    property CsBase: Integer read FCsBase;
  end;

procedure ClosureSelfProbe(ASeed: Integer);

implementation

var
  GCsSink: Integer;

{ TCsHost }

constructor TCsHost.Create(ABase: Integer);
begin
  inherited Create;
  FCsRoot := ABase + 3;
  FCsBase := ABase;
  FCsName := 'CsHost';
  FCsPoint.CsX := ABase + 1;
  FCsPoint.CsY := ABase + 2;
end;

function TCsHost.CsMake(AAdd: Integer): TCsFunc;
var
  LCsLocal: Integer;
begin
  LCsLocal := AAdd + 1;
  Result :=
    function: Integer
    begin // CS-BP: make begin
      Result := FCsBase + LCsLocal; // CS-BP: make body
    end;
end;

function TCsHost.CsNested(AAdd: Integer): TCsFunc;
var
  LCsOuter: Integer;
begin
  LCsOuter := AAdd + 2;
  Result :=
    function: Integer
    var
      LCsInner : TCsFunc;
      LCsMiddle: Integer;
    begin
      LCsMiddle := LCsOuter + 1;
      LCsInner :=
        function: Integer
        begin
          Result := FCsBase + LCsMiddle + LCsOuter; // CS-BP: nested inner
        end;
      Result := LCsInner() + FCsPoint.CsX; // CS-BP: nested middle
    end;
end;

function TCsHost.CsNoSelf(AAdd: Integer): TCsFunc;
var
  LCsFree: Integer;
begin
  LCsFree := AAdd + 4;
  Result :=
    function: Integer
    begin
      Result := LCsFree + 1; // CS-BP: no self
    end;
end;

function TCsHost.CsShadow(AAdd: Integer): TCsFunc;
var
  FCsBase: Integer;
begin
  FCsBase := AAdd + 5;
  Result :=
    function: Integer
    begin
      Result := FCsBase + FCsPoint.CsY; // CS-BP: shadow
    end;
  Inc(GCsSink, FCsBase + Self.FCsBase); // CS-BP: shadow outer
end;

procedure ClosureSelfProbe(ASeed: Integer);
var
  LCsFunc: TCsFunc;
  LCsHost: TCsHost;
begin
  LCsHost := TCsHost.Create(ASeed + 1);
  try
    LCsFunc := LCsHost.CsMake(ASeed + 10);
    Inc(GCsSink, LCsFunc());
    LCsFunc := LCsHost.CsNested(ASeed + 20);
    Inc(GCsSink, LCsFunc());
    LCsFunc := LCsHost.CsNoSelf(ASeed + 30);
    Inc(GCsSink, LCsFunc());
    LCsFunc := LCsHost.CsShadow(ASeed + 40);
    Inc(GCsSink, LCsFunc());
    LCsFunc := nil;
  finally
    LCsHost.Free;
  end;
  if GCsSink = -1 then
    Writeln('CsNever');
end;

end.
