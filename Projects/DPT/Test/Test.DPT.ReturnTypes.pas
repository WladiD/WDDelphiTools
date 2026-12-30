// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.ReturnTypes;

// What a function returns through a hidden parameter, on the fixture unit
// DebugTarget.ReturnTypes, and what follows from it for a method without
// a body.
//
// A function that does not return its result in a register receives the
// address the result is to be written to. A routine with a body has a
// record for that parameter; an abstract method has the records of its
// declared parameters alone, and the type of its result says whether the
// caller passes the address -- which takes a place in the argument list,
// so that the declared parameters behind it arrive one place later.
//
// The live tests pause a thread on the code of an abstract method: a
// jump to the routine that reports the error, which the call of the
// inherited method in an override reaches. It has no source line, so the
// breakpoint is set on its address.
//
// Every value follows from the argument DebugTarget.dpr passes to
// ReturnTypesProbe and the rule of the fixture, which is repeated here.

interface

uses

  System.Classes,
  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.ParamPassing,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.TypeDefs,

  Test.DPT.RefParams;

type

  [TestFixture]
  TReturnTypeTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    FDebugger: TDebugger;
    FLocals  : TArray<TLocalVar>;
    FRoutine : Integer;
    procedure DoTestAbstract(AUse64Bit, AUseTd32: Boolean; const ARoutines: array of Integer);
    procedure DoTestAbstractBitOfTheWholeFile(AUse64Bit: Boolean);
    procedure DoTestRecordFlags(AUse64Bit: Boolean);
    procedure DoTestReturnCells(AUse64Bit: Boolean);
    procedure DoTestRuleOfTheWholeFile(AUse64Bit: Boolean);
    procedure DoTestTypesToFinalise(AUse64Bit: Boolean);
    function  ResultTypeOf(AReader: TRsmReader; const ARoutine: String; out AProc: TRsmProc): Boolean;
    procedure Int(const AName: String; AParam: Integer);
    procedure PauseInAbstract(ARoutine: Integer);
    function  RtInt(ARoutine, AParam: Integer): Integer;
    function  StubAddress(ARoutine: Integer): Pointer;
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestRuleOfTheWholeFile32;
    [Test]
    procedure TestReturnCells32;
    [Test]
    procedure TestTypesToFinalise32;
    [Test]
    procedure TestRecordFlags32;
    [Test]
    procedure TestAbstractBitOfTheWholeFile32;
    [Test]
    procedure TestAbstractWithStringResult32;
    [Test]
    procedure TestAbstractWithStringResultRsmOnly32;
    [Test]
    procedure TestAbstractWithRegisterResult32;
    [Test]
    procedure TestAbstractWithRegisterResultRsmOnly32;
    [Test]
    procedure TestAbstractWithRecordResult32;
    [Test]
    procedure TestAbstractWithRecordResultRsmOnly32;
    [Test]
    procedure TestAbstractOfOtherKinds32;
    [Test]
    procedure TestAbstractOfOtherKindsRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestRuleOfTheWholeFile64;
    [Test]
    procedure TestReturnCells64;
    [Test]
    procedure TestTypesToFinalise64;
    [Test]
    procedure TestRecordFlags64;
    [Test]
    procedure TestPositionsOfAbstractMethods64;
    [Test]
    procedure TestAbstractBitOfTheWholeFile64;
    [Test]
    procedure TestAbstractWithStringResult64;
    [Test]
    procedure TestAbstractWithStringResultRsmOnly64;
    [Test]
    procedure TestAbstractWithRegisterResult64;
    [Test]
    procedure TestAbstractWithRegisterResultRsmOnly64;
    [Test]
    procedure TestAbstractWithRecordResult64;
    [Test]
    procedure TestAbstractWithRecordResultRsmOnly64;
    [Test]
    procedure TestAbstractOfOtherKinds64;
    [Test]
    procedure TestAbstractOfOtherKindsRsmOnly64;
{$ENDIF}
  end;

implementation

const
  /// The argument DebugTarget.dpr passes to ReturnTypesProbe.
  ProbeSeed = 85;
  /// Where the code of a program starts, counted from its base address.
  CodeSectionRVA = $1000;
  PauseTimeoutMs = 10000;
  /// The numbers of the abstract methods of TRtBase.
  AbsText    = 1;
  AbsFar     = 2;
  AbsInt     = 3;
  AbsWide    = 4;
  AbsSafe    = 5;
  AbsProc    = 6;
  AbsClass   = 7;
  AbsOpen    = 8;
  AbsRec8    = 9;
  AbsManaged = 10;
  AbsStd     = 11;
  AbsDynamic = 12;
  AbstractNames: array[AbsText..AbsDynamic] of String = ('AbsText', 'AbsFar', 'AbsInt', 'AbsWide', 'AbsSafe',
    'AbsProc', 'AbsClass', 'AbsOpen', 'AbsRec8', 'AbsManaged', 'AbsStd', 'AbsDynamic');
  /// How many Integer parameters each of them declares (AOne, ATwo, ...);
  /// AbsOpen has an open array of three integers in front of its one.
  AbstractInts: array[AbsText..AbsDynamic] of Integer = (2, 4, 3, 2, 2, 3, 2, 1, 2, 2, 2, 2);
  IntNames: array[0..3] of String = ('AOne', 'ATwo', 'AThree', 'AFour');
  OpenItems = 3;
  /// What is read of an open array: as many bytes as a slot of a 64-bit
  /// program holds.
  ItemsRead = 2;

function IntBytes(AValue: Integer): TBytes;
begin
  SetLength(Result, SizeOf(AValue));
  Move(AValue, Result[0], SizeOf(AValue));
end;

{ TReturnTypeTests }

function TReturnTypeTests.FixtureFile: String;
begin
  Result := 'DebugTarget.ReturnTypes.pas';
end;

function TReturnTypeTests.MarkerPrefix: String;
begin
  Result := 'RT-BP';
end;

procedure TReturnTypeTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TReturnTypeTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

/// <summary>
///   The value of the Integer parameter AParam of the abstract method
///   ARoutine, by the rule of the fixture.
/// </summary>
function TReturnTypeTests.RtInt(ARoutine, AParam: Integer): Integer;
begin
  Result := ProbeSeed + 100 * ARoutine + AParam;
end;

/// <summary>
///   Where the code of the abstract method ARoutine of TRtBase is in the
///   running fixture, by the address its proc record names.
/// </summary>
function TReturnTypeTests.StubAddress(ARoutine: Integer): Pointer;
var
  ProcIdx: Integer;
begin
  ProcIdx := FDebugger.LocalsReader.FindProcByName('TRtBase.' + AbstractNames[ARoutine]);
  Assert.IsTrue(ProcIdx >= 0, 'No proc record of TRtBase.' + AbstractNames[ARoutine]);
  Result := Pointer(FDebugger.BaseAddress + CodeSectionRVA + FDebugger.LocalsReader.Procs[ProcIdx].SegmentOffset);
end;

/// <summary>
///   Runs on to the code of the abstract method ARoutine, where the
///   session has a breakpoint, and reads the locals there.
/// </summary>
procedure TReturnTypeTests.PauseInAbstract(ARoutine: Integer);
var
  Regs: TRegisters;
begin
  FDebugger.ResumeExecution;
  Assert.IsNotNull(FDebugger.WaitForBreakpoint(PauseTimeoutMs),
    'Target did not pause in ' + AbstractNames[ARoutine]);
  Regs := FDebugger.GetRegisters(FDebugger.LastThreadHit);
  Assert.IsTrue(Regs.Eip = UIntPtr(StubAddress(ARoutine)),
    Format('Paused at %x, not on the code of %s', [Regs.Eip, AbstractNames[ARoutine]]));
  FLocals := FDebugger.GetLocals(FDebugger.LastThreadHit);
  FRoutine := ARoutine;
end;

procedure TReturnTypeTests.Int(const AName: String; AParam: Integer);
begin
  ExpectLocal(FLocals, AName, False, IntBytes(RtInt(FRoutine, AParam)));
end;

/// <summary>
///   Live: a thread on the first instruction of each of the abstract
///   methods ARoutines (at most three, in the order of their numbers; the
///   fourth debug register has the breakpoint the session starts with).
///   Every declared parameter has the value the caller passed. The
///   records of such a method name no place the parameters are in and
///   there is none for the address of a result, so the values are read
///   right only if the argument list is laid out as the caller did it.
/// </summary>
procedure TReturnTypeTests.DoTestAbstract(AUse64Bit, AUseTd32: Boolean; const ARoutines: array of Integer);
var
  Items  : TBytes;
  Routine: Integer;
begin
  FUse64Bit := AUse64Bit;
  FDebugger := StartSession(AUseTd32, ['Abstract']);
  try
    WaitForMarker(FDebugger, 'Abstract');
    FDebugger.BreakpointLock.Enter;
    try
      for Routine in ARoutines do
        FDebugger.Breakpoints.Add(TBreakpoint.Create('', 0, StubAddress(Routine)));
    finally
      FDebugger.BreakpointLock.Leave;
    end;
    for Routine in ARoutines do
    begin
      PauseInAbstract(Routine);
      if Routine = AbsOpen then
      begin
        Items := nil;
        for var I: Integer := 0 to ItemsRead - 1 do
          Items := Items + IntBytes(RtInt(Routine, I));
        ExpectLocal(FLocals, 'AItems', True, Items);
        ExpectLocal(FLocals, '.', False, IntBytes(OpenItems - 1));
        Int('AOne', OpenItems);
      end
      else
        for var I: Integer := 0 to AbstractInts[Routine] - 1 do
          Int(IntNames[I], I);
      for var I: Integer := 0 to FMismatches.Count - 1 do
        if not FMismatches[I].StartsWith('TRtBase.') then
          FMismatches[I] := 'TRtBase.' + AbstractNames[Routine] + '.' + FMismatches[I];
    end;
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('ReturnTypesProbe');
end;

/// <summary>
///   The proc record of the fixture routine ARoutine, which is expected
///   to be there.
/// </summary>
function TReturnTypeTests.ResultTypeOf(AReader: TRsmReader; const ARoutine: String; out AProc: TRsmProc): Boolean;
var
  ProcIdx: Integer;
begin
  ProcIdx := AReader.FindProcByName(ARoutine);
  Result := ProcIdx >= 0;
  if Result then
    AProc := AReader.Procs[ProcIdx]
  else
    FMismatches.Add(ARoutine + ': no proc record');
end;

/// <summary>
///   Whole file: a routine with a body has a record for the pointer its
///   result is returned through exactly when the type of the result and
///   the calling convention say so (TParamPassing.ReturnsThroughPointer)
///   -- the rule a method without a body is laid out by, measured where
///   the file says the answer itself.
///   <para>A few proc records have no result type where the others
///   have theirs, and what follows is read as one (DPT.Rsm.Format.md
///   §6.108). They have no record of a variable either; where the rule
///   would say a pointer for one, it is counted, not compared.</para>
/// </summary>
procedure TReturnTypeTests.DoTestRuleOfTheWholeFile(AUse64Bit: Boolean);
const
  // Fewer than the file has: routines compared, and those among them
  // that return through a pointer.
  LeastChecked     = 5000;
  LeastWithPointer = 600;
  // More than the file has: routines without any record for which the
  // rule would say a pointer.
  MostSilent = 5;
var
  Checked    : Integer;
  HasRecord  : Boolean;
  Passing    : TParamPassing;
  Proc       : TRsmProc;
  Reader     : TRsmReader;
  Silent     : Integer;
  WithPointer: Integer;
begin
  Checked := 0;
  Silent := 0;
  WithPointer := 0;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    Passing := TParamPassing.Create(Reader);
    try
      for var P: Integer := 0 to Reader.Procs.Count - 1 do
      begin
        Proc := Reader.Procs[P];
        if (Proc.SegmentOffset = 0) or Proc.ReferenceOnly or Passing.HasNoBody(Proc) then Continue;
        HasRecord := False;
        for var I: Integer := 0 to Proc.Locals.Count - 1 do
          if Reader.Scanner.ByteAt(NativeInt(Proc.Locals[I].StreamOffset)) = TRsmTag.RESULT_TAG then
            HasRecord := True;
        if Passing.ReturnsThroughPointer(Proc) = HasRecord then
        begin
          Inc(Checked);
          if HasRecord then
            Inc(WithPointer);
        end
        else if Proc.Locals.Count = 0 then
          Inc(Silent)
        else
          FMismatches.Add(Format('%s: a record for the pointer %s, the rule says %s', [Proc.Name,
            BoolToStr(HasRecord, True), BoolToStr(not HasRecord, True)]));
      end;
    finally
      Passing.Free;
    end;
  finally
    Reader.Free;
  end;
  ExpectNoMismatch('the routines with a body');
  Assert.IsTrue(Checked >= LeastChecked, Format('only %d routines compared', [Checked]));
  Assert.IsTrue(WithPointer >= LeastWithPointer, Format('only %d routines that return through a pointer', [WithPointer]));
  Assert.IsTrue(Silent <= MostSilent, Format('%d routines without a record passed over', [Silent]));
  Assert.Pass(Format('COUNTS checked %d with pointer %d silent %d', [Checked, WithPointer, Silent]));
end;

/// <summary>
///   The functions of the fixture, one for each kind of result: which of
///   them have a record for a pointer, and that the rule says the same.
///   What goes through a pointer on both platforms, what in a register on
///   both -- a procedure under safecall among them, which returns
///   nothing --, and what differs: eight bytes fit a register of a 64-bit
///   program only -- a set of five to eight bytes is one of eight bytes
///   there --, and a Real48 has a register in a 32-bit program only.
/// </summary>
procedure TReturnTypeTests.DoTestReturnCells(AUse64Bit: Boolean);
const
  ThroughPointer: array[0..52] of String = ('Rec3', 'Rec5', 'Rec6', 'Rec7', 'Rec9', 'Rec16', 'TextRec', 'AnsiRec',
    'WideRec', 'IntfRec', 'ItemsRec', 'NestRec', 'TextsRec', 'ManagedRec', 'InitRec', 'FinalRec', 'HolderRec',
    'Arr3', 'Arr5', 'Arr6', 'Arr7', 'Arr9', 'Texts1', 'Set9', 'Obj3', 'Obj12', 'TextObj',
    'Event', 'Ref', 'BoxText', 'BoxRec3', 'OleVariant', 'Utf8', 'Raw', 'Short', 'Short3', 'TextItems', 'WideText',
    'Intf', 'Variant', 'StdRec3', 'StdTextRec', 'StdEvent', 'CdeclRec3', 'CdeclTextRec', 'CdeclEvent', 'PascalRec3',
    'PascalTextRec', 'PascalEvent', 'SafeRec4', 'SafeText', 'SafeDouble', 'AssignRec');
  InRegister: array[0..37] of String = ('Rec1', 'Rec2', 'Rec4', 'SingleRec', 'EqualRec', 'MethodRec', 'Arr1', 'Arr2',
    'Arr4', 'Set1', 'Set2', 'Set4', 'Obj1', 'Obj2', 'Obj4', 'PropObj', 'SafeNone', 'Proc', 'BoxInt', 'Comp', 'Currency', 'Extended', 'UInt64',
    'PChar', 'Class', 'Enum', 'Bool', 'Char', 'Date', 'StdRec4', 'StdInt64', 'StdDouble', 'CdeclRec4', 'CdeclInt64',
    'CdeclDouble', 'PascalRec4', 'PascalInt64', 'PascalDouble');
  PointerOnWin32: array[0..14] of String = ('Rec8', 'VariantRec', 'DoubleRec', 'Arr8', 'Ints2', 'Set5', 'Set6',
    'Set7', 'Set8', 'Obj8', 'BoxInt64', 'StdRec8', 'StdSet8', 'CdeclRec8', 'PascalRec8');
  PointerOnWin64: array[0..0] of String = ('Real48');
var
  Passing: TParamPassing;
  Reader : TRsmReader;

  procedure Check(const ANames: array of String; AExpected: Boolean);
  var
    HasRecord: Boolean;
    Proc     : TRsmProc;
  begin
    for var Name: String in ANames do
    begin
      if not ResultTypeOf(Reader, 'RtRet' + Name, Proc) then Continue;
      HasRecord := False;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
        if Reader.Scanner.ByteAt(NativeInt(Proc.Locals[I].StreamOffset)) = TRsmTag.RESULT_TAG then
          HasRecord := True;
      if HasRecord <> AExpected then
        FMismatches.Add(Format('RtRet%s: a record for the pointer %s', [Name, BoolToStr(HasRecord, True)]));
      if Passing.ReturnsThroughPointer(Proc) <> AExpected then
        FMismatches.Add(Format('RtRet%s: the rule says %s', [Name, BoolToStr(not AExpected, True)]));
    end;
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    Passing := TParamPassing.Create(Reader);
    try
      Check(ThroughPointer, True);
      Check(InRegister, False);
      Check(PointerOnWin32, not AUse64Bit);
      Check(PointerOnWin64, AUse64Bit);
    finally
      Passing.Free;
    end;
  finally
    Reader.Free;
  end;
  ExpectNoMismatch('the functions of the fixture');
end;

/// <summary>
///   TRsmReader.TypeNeedsFinalization on the result types of fixture
///   functions: the types the compiler finalises by themselves, an array
///   and an object of one, a record that says it has such a field or the
///   operators of a managed record, an instance of a generic record --
///   and types of the same shapes that need nothing, among them an
///   object whose string is a property, not a field.
/// </summary>
procedure TReturnTypeTests.DoTestTypesToFinalise(AUse64Bit: Boolean);
const
  Finalised: array[0..22] of String = ('Utf8', 'Raw', 'WideText', 'Intf', 'Ref', 'Variant', 'OleVariant', 'TextItems',
    'Texts1', 'TextObj', 'TextRec', 'AnsiRec', 'WideRec', 'IntfRec', 'ItemsRec', 'NestRec', 'TextsRec', 'ManagedRec',
    'InitRec', 'FinalRec', 'HolderRec', 'BoxText', 'AssignRec');
  Plain: array[0..17] of String = ('Rec4', 'Rec16', 'VariantRec', 'DoubleRec', 'EqualRec', 'MethodRec', 'Arr4',
    'Ints2', 'Set8', 'Obj4', 'Obj12', 'PropObj', 'Proc', 'Event', 'BoxInt', 'BoxRec3', 'Short', 'PChar');
var
  Proc  : TRsmProc;
  Reader: TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    for var Name: String in Finalised do
      if ResultTypeOf(Reader, 'RtRet' + Name, Proc) and
         not Reader.TypeNeedsFinalization(Proc.SourceFileIdx, Proc.ResultTypeIdx) then
        FMismatches.Add('RtRet' + Name + ': its type is said to need no finalisation');
    for var Name: String in Plain do
      if ResultTypeOf(Reader, 'RtRet' + Name, Proc) and
         Reader.TypeNeedsFinalization(Proc.SourceFileIdx, Proc.ResultTypeIdx) then
        FMismatches.Add('RtRet' + Name + ': its type is said to need finalisation');
  finally
    Reader.Free;
  end;
  ExpectNoMismatch('the result types of the fixture');
end;

/// <summary>
///   The flags in the head of a record definition (TRsmRecordFlag), on
///   the records of the fixture: which say a field to finalise and which
///   one of the operators Initialize, Finalize and Assign. Another
///   operator and a method leave them clear.
/// </summary>
procedure TReturnTypeTests.DoTestRecordFlags(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  procedure Check(const AName: String; AExpected: UInt32);
  var
    Def    : TRsmTypeDef;
    DefUnit: Integer;
    Proc   : TRsmProc;
  begin
    if not ResultTypeOf(Reader, 'RtRet' + AName, Proc) then Exit;
    if not Reader.TryGetTypeDef(Proc.SourceFileIdx, Proc.ResultTypeIdx, DefUnit, Def) then
    begin
      FMismatches.Add('RtRet' + AName + ': no definition of its result type');
      Exit;
    end;
    if (Def.Tag = TRsmTypeDefTag.GENERIC_INSTANCE) and
       not Reader.Scanner.ReadTypeDef(DefUnit, Def.InstanceNumber, Def) then
      FMismatches.Add('RtRet' + AName + ': no definition of the instance');
    if Def.Tag <> TRsmTypeDefTag.RECORD_TYPE then
      FMismatches.Add(Format('RtRet%s: its result is no record (tag %x)', [AName, Def.Tag]));
    if (Def.RecordFlags and TRsmRecordFlag.MANAGED) <> AExpected then
      FMismatches.Add(Format('RtRet%s: flags %x, expected %x among the four', [AName, Def.RecordFlags, AExpected]));
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    Check('Rec4', 0);
    Check('DoubleRec', 0);
    Check('VariantRec', 0);
    Check('EqualRec', 0);
    Check('MethodRec', 0);
    Check('BoxInt', 0);
    Check('TextRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('AnsiRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('WideRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('IntfRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('ItemsRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('NestRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('TextsRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('HolderRec', TRsmRecordFlag.MANAGED_FIELDS);
    Check('BoxText', TRsmRecordFlag.MANAGED_FIELDS);
    Check('InitRec', TRsmRecordFlag.INITIALIZE);
    Check('FinalRec', TRsmRecordFlag.FINALIZE);
    Check('ManagedRec', TRsmRecordFlag.INITIALIZE or TRsmRecordFlag.FINALIZE);
    Check('AssignRec', TRsmRecordFlag.ASSIGN);
  finally
    Reader.Free;
  end;
  ExpectNoMismatch('the records of the fixture');
end;

/// <summary>
///   Whole file: the bit of the attributes that says a method has no
///   body (TRsmProcAttribute.ABSTRACT), against the code of the image.
///   The code of an abstract method is one jump to the routine of the
///   run-time library that reports the call (@AbstractError), and no
///   other routine is that.
///   <para>A few proc records have no attributes where the others have
///   theirs, and what follows is read as such (DPT.Rsm.Format.md
///   §6.108). They have no record of a parameter either, which an
///   abstract method always has; where one of them seems to say the
///   bit, it is counted, not compared.</para>
/// </summary>
procedure TReturnTypeTests.DoTestAbstractBitOfTheWholeFile(AUse64Bit: Boolean);
const
  JumpNear = $E9;
  JumpSize = 5;
  // Fewer than the file has: abstract methods with code, and routines
  // compared.
  LeastAbstract = 20;
  LeastChecked  = 5000;
  // More than the file has: proc records without attributes that seem
  // to say the bit.
  MostSilent = 3;
var
  Abstracts: Integer;
  Checked  : Integer;
  Header   : Integer;
  Image    : TBytes;
  IsJump   : Boolean;
  P        : Integer;
  Passing  : TParamPassing;
  Proc     : TRsmProc;
  Reader   : TRsmReader;
  Reporter : Integer;
  Silent   : Integer;
  Target   : Int64;
  TextRaw  : Integer;
begin
  Abstracts := 0;
  Checked := 0;
  Silent := 0;
  Image := TFile.ReadAllBytes(ExePath(AUse64Bit));
  Header := PInteger(@Image[$3C])^;
  // The file offset of the first section, the code.
  TextRaw := PInteger(@Image[Header + 24 + PWord(@Image[Header + 20])^ + 20])^;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    Passing := TParamPassing.Create(Reader);
    try
      Reporter := Reader.FindProcByName('@AbstractError');
      Assert.IsTrue(Reporter >= 0, 'No proc record of @AbstractError');
      Target := Reader.Procs[Reporter].SegmentOffset;
      for var I: Integer := 0 to Reader.Procs.Count - 1 do
      begin
        Proc := Reader.Procs[I];
        if (Proc.SegmentOffset = 0) or Proc.ReferenceOnly then Continue;
        P := TextRaw + Integer(Proc.SegmentOffset);
        if (P < 0) or (P + JumpSize > Length(Image)) then Continue;
        IsJump := (Image[P] = JumpNear) and
          (Int64(Proc.SegmentOffset) + JumpSize + PInteger(@Image[P + 1])^ = Target);
        if Passing.HasNoBody(Proc) = IsJump then
        begin
          Inc(Checked);
          if IsJump then
            Inc(Abstracts);
        end
        else if (not IsJump) and (Proc.Locals.Count = 0) then
          Inc(Silent)
        else
          FMismatches.Add(Format('%s: attributes %x, its code a jump to @AbstractError: %s', [Proc.Name,
            Proc.Attributes, BoolToStr(IsJump, True)]));
      end;
    finally
      Passing.Free;
    end;
  finally
    Reader.Free;
  end;
  ExpectNoMismatch('the routines of the file');
  Assert.IsTrue(Checked >= LeastChecked, Format('only %d routines compared', [Checked]));
  Assert.IsTrue(Abstracts >= LeastAbstract, Format('only %d abstract methods', [Abstracts]));
  Assert.IsTrue(Silent <= MostSilent, Format('%d proc records without parameters passed over', [Silent]));
  Assert.Pass(Format('COUNTS checked %d abstract %d silent %d', [Checked, Abstracts, Silent]));
end;

procedure TReturnTypeTests.TestRuleOfTheWholeFile32;
begin
  DoTestRuleOfTheWholeFile(False);
end;

procedure TReturnTypeTests.TestAbstractBitOfTheWholeFile32;
begin
  DoTestAbstractBitOfTheWholeFile(False);
end;

procedure TReturnTypeTests.TestReturnCells32;
begin
  DoTestReturnCells(False);
end;

procedure TReturnTypeTests.TestTypesToFinalise32;
begin
  DoTestTypesToFinalise(False);
end;

procedure TReturnTypeTests.TestRecordFlags32;
begin
  DoTestRecordFlags(False);
end;

{$IFDEF CPUX64}
procedure TReturnTypeTests.TestRuleOfTheWholeFile64;
begin
  DoTestRuleOfTheWholeFile(True);
end;

procedure TReturnTypeTests.TestAbstractBitOfTheWholeFile64;
begin
  DoTestAbstractBitOfTheWholeFile(True);
end;

procedure TReturnTypeTests.TestReturnCells64;
begin
  DoTestReturnCells(True);
end;

procedure TReturnTypeTests.TestTypesToFinalise64;
begin
  DoTestTypesToFinalise(True);
end;

procedure TReturnTypeTests.TestRecordFlags64;
begin
  DoTestRecordFlags(True);
end;

/// <summary>
///   Static: the positions TParamPassing gives the parameters of the
///   abstract methods of the fixture in a 64-bit program, written out.
///   Self is the first argument, the pointer for a result the second
///   (under safecall the last), and what is declared follows.
/// </summary>
procedure TReturnTypeTests.TestPositionsOfAbstractMethods64;
var
  Passing: TParamPassing;
  Reader : TRsmReader;

  procedure Check(ARoutine: Integer; const APositions: array of Integer);
  var
    Proc: TRsmProc;
  begin
    if not ResultTypeOf(Reader, 'TRtBase.' + AbstractNames[ARoutine], Proc) then Exit;
    if Proc.Locals.Count <> Length(APositions) then
    begin
      FMismatches.Add(Format('%s: %d records', [Proc.Name, Proc.Locals.Count]));
      Exit;
    end;
    for var I: Integer := 0 to High(APositions) do
      if Passing.Win64EntryPosition(Proc, I) <> APositions[I] then
        FMismatches.Add(Format('%s.%s: position %d, expected %d', [Proc.Name, Proc.Locals[I].Name,
          Passing.Win64EntryPosition(Proc, I), APositions[I]]));
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(True));
    Passing := TParamPassing.Create(Reader);
    try
      Check(AbsText, [0, 2, 3]);
      Check(AbsFar, [0, 2, 3, 4, 5]);
      Check(AbsInt, [0, 1, 2, 3]);
      Check(AbsWide, [0, 2, 3]);
      Check(AbsSafe, [0, 1, 2]);
      Check(AbsProc, [0, 1, 2, 3]);
      Check(AbsClass, [0, 2, 3]);
      Check(AbsOpen, [0, 2, 3, 4]);
      Check(AbsRec8, [0, 1, 2]);
      Check(AbsManaged, [0, 2, 3]);
      Check(AbsStd, [0, 2, 3]);
      Check(AbsDynamic, [0, 2, 3]);
    finally
      Passing.Free;
    end;
  finally
    Reader.Free;
  end;
  ExpectNoMismatch('the abstract methods of the fixture');
end;
{$ENDIF}

procedure TReturnTypeTests.TestAbstractWithStringResult32;
begin
  DoTestAbstract(False, True, [AbsText, AbsFar, AbsOpen]);
end;

procedure TReturnTypeTests.TestAbstractWithStringResultRsmOnly32;
begin
  DoTestAbstract(False, False, [AbsText, AbsFar, AbsOpen]);
end;

procedure TReturnTypeTests.TestAbstractWithRegisterResult32;
begin
  DoTestAbstract(False, True, [AbsInt, AbsProc, AbsRec8]);
end;

procedure TReturnTypeTests.TestAbstractWithRegisterResultRsmOnly32;
begin
  DoTestAbstract(False, False, [AbsInt, AbsProc, AbsRec8]);
end;

procedure TReturnTypeTests.TestAbstractWithRecordResult32;
begin
  DoTestAbstract(False, True, [AbsWide, AbsClass, AbsManaged]);
end;

procedure TReturnTypeTests.TestAbstractWithRecordResultRsmOnly32;
begin
  DoTestAbstract(False, False, [AbsWide, AbsClass, AbsManaged]);
end;

procedure TReturnTypeTests.TestAbstractOfOtherKinds32;
begin
  DoTestAbstract(False, True, [AbsSafe, AbsStd, AbsDynamic]);
end;

procedure TReturnTypeTests.TestAbstractOfOtherKindsRsmOnly32;
begin
  DoTestAbstract(False, False, [AbsSafe, AbsStd, AbsDynamic]);
end;

{$IFDEF CPUX64}
procedure TReturnTypeTests.TestAbstractWithStringResult64;
begin
  DoTestAbstract(True, True, [AbsText, AbsFar, AbsOpen]);
end;

procedure TReturnTypeTests.TestAbstractWithStringResultRsmOnly64;
begin
  DoTestAbstract(True, False, [AbsText, AbsFar, AbsOpen]);
end;

procedure TReturnTypeTests.TestAbstractWithRegisterResult64;
begin
  DoTestAbstract(True, True, [AbsInt, AbsProc, AbsRec8]);
end;

procedure TReturnTypeTests.TestAbstractWithRegisterResultRsmOnly64;
begin
  DoTestAbstract(True, False, [AbsInt, AbsProc, AbsRec8]);
end;

procedure TReturnTypeTests.TestAbstractWithRecordResult64;
begin
  DoTestAbstract(True, True, [AbsWide, AbsClass, AbsManaged]);
end;

procedure TReturnTypeTests.TestAbstractWithRecordResultRsmOnly64;
begin
  DoTestAbstract(True, False, [AbsWide, AbsClass, AbsManaged]);
end;

procedure TReturnTypeTests.TestAbstractOfOtherKinds64;
begin
  DoTestAbstract(True, True, [AbsSafe, AbsStd, AbsDynamic]);
end;

procedure TReturnTypeTests.TestAbstractOfOtherKindsRsmOnly64;
begin
  DoTestAbstract(True, False, [AbsSafe, AbsStd, AbsDynamic]);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TReturnTypeTests);

end.
