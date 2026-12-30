// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.SubRecords;

// Pins for the sub-records of a routine: $20 local, $21 value parameter,
// $22 by-reference parameter (DPT.Rsm.Format.md §4.2 "Sub-record grammar").
//
// Every such record ends in two prefix varints, the type number and the
// location. The scanner used to read them that way only for stack-passed
// parameters and inline variables; the other forms guessed the width of
// the type number from marker bytes and from the position of the next
// record. Where the guess was wrong, the local had the wrong type, the
// wrong frame offset or none.
//
//   * AuditSubRecords re-reads the record of every local of a loaded
//     symbol file with a small varint reader of its own and compares it
//     with what the scanner stored. It needs no expected constants and
//     runs over the whole file.
//   * The named tests use the fixture DebugTarget.SubRecords.pas, a unit
//     whose own types have 2-byte type numbers. Breakpoint lines are
//     looked up through its "// SR-BP: <name>" marker comments, expected
//     values follow from the arguments SubRecordsProbe passes.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  mormot.core.collections,

  DPT.Debugger,
  DPT.MapFileParser,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.TypeDefs;

type

  /// <summary>
  ///   What a sub-record says when it is read by the grammar.
  /// </summary>
  TSubRecordReading = record
    Tag        : Byte;
    /// The form field in the notation of TRsmLocal.Form.
    Form       : Word;
    IsInline   : Boolean;
    /// The bytes of the type-number varint, little-endian (the form
    /// TRsmLocal.TypeIdx uses).
    TypeIdx    : UInt32;
    Location   : Int64;
    LocationLen: Integer;
    /// The four bytes in front of the type, present when the form has
    /// bit $80 (little-endian), else 0.
    Extra      : UInt32;
    /// First byte behind the record.
    EndPos     : NativeInt;
  end;

  /// <summary>
  ///   Outcome of comparing every local of a symbol file with its record.
  /// </summary>
  TSubRecordAudit = record
    /// Locals whose record follows the grammar and was compared.
    Checked   : Integer;
    /// Locals whose record has a form the grammar does not cover.
    Unreadable: Integer;
    Mismatches: Integer;
    /// The first mismatches, one per line.
    Examples  : String;
    /// One unreadable record per form byte, one per line, and behind them
    /// how often each form byte occurs.
    UnreadableExamples: String;
    /// Parameters whose record has the tag $22: the place it names holds
    /// a reference to the value.
    ByReference: Integer;
    /// Records with the out bit in their form; those of them with the
    /// tag $23 (the result of a safecall function); and those with a tag
    /// that says no reference ($20, $21).
    OutParams        : Integer;
    OutResults       : Integer;
    OutNotByReference: Integer;
    /// The first records with the out bit and another tag, and the first
    /// result records with another name, one per line.
    OutExamples       : String;
    ResultNameExamples: String;
    /// Parameters named Self by the tag of their type's definition
    /// (TRsmTypeDefTag; 0 where the definition was not read), and those
    /// of each tag whose record has the tag $22.
    SelfByDef           : array[Byte] of Integer;
    SelfByReferenceByDef: array[Byte] of Integer;
    /// Self parameters whose tag is not the one their type calls for (the
    /// rule is SelfIsReference in AuditSubRecords), and the first of them,
    /// one per line.
    SelfAgainstRule: Integer;
    SelfExamples   : String;
    /// Records with the tag $23, the hidden parameter a function returns
    /// through, and those of them that are not named Result.
    ResultRecords : Integer;
    ResultsNamedOtherwise: Integer;
    /// Records followed by an attribute record ($9C, items, $FF); those
    /// of them whose attribute record the grammar does not read, with
    /// the first of them; and those whose attribute record holds the byte
    /// $63, which ends the scope of a routine where it is a record of its
    /// own.
    Trailers      : Integer;
    TrailersUnread: Integer;
    TrailerExamples: String;
    TrailersWithScopeEnd: Integer;
    /// Parameters whose record has the memory form: those with a
    /// negative offset, and those with an offset from 0 to 15. In a
    /// 64-bit file the first are in a slot of the routine itself and the
    /// second do not occur: the slots of the arguments begin at 16.
    ParamOffsetsNegative: Integer;
    ParamOffsetsBelow16 : Integer;
    /// Parameter records ($21, $22, $23) and local records ($20) that
    /// stand directly behind a record of a routine and its attribute
    /// record and are not the next local of that routine, with the first
    /// of them. Counted apart: the ones whose name has a byte from $80 on
    /// (a letter outside ASCII, written as UTF-8), which the scanner does
    /// not take for a name (DPT.Rsm.Format.md §6.104).
    ParamsLeftOut  : Integer;
    LocalsLeftOut  : Integer;
    LeftOutExamples: String;
    ParamsLeftOutNonAscii: Integer;
    LocalsLeftOutNonAscii: Integer;
    NonAsciiExamples     : String;
    function ReferenceSummary: String;
  end;

  [TestFixture]
  TRsmSubRecordTests = class
  private
    function  FindLiveLocal(const ALocals: TArray<TLocalVar>; const AName: String): TLocalVar;
    function  FindScannedLocal(AReader: TRsmReader; const AProcName, ALocalName: String;
      out AProcIdx: Integer): TRsmLocal;
    function  LiveInt(const ALocal: TLocalVar; AIndex: Integer = 0): Integer;
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String): Integer;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(AUse64Bit: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
    procedure DoTestEveryLocalMatchesItsRecord(AUse64Bit: Boolean);
    procedure DoTestFixtureTypeNumbers(AUse64Bit: Boolean);
    procedure DoTestFixtureLocations(AUse64Bit: Boolean);
    procedure DoTestUnitLevelVariableAddresses(AUse64Bit: Boolean);
    procedure DoTestLocalsOfTwoByteTypesLive(AUse64Bit: Boolean);
    procedure DoTestParamBehindOpenArrayLive(AUse64Bit: Boolean);
    procedure DoTestOptimizedRoutineLive(AUse64Bit: Boolean);
    procedure DoTestConstAndVarParamsLive(AUse64Bit: Boolean);
    procedure DoTestParamFormBits(AUse64Bit: Boolean);
    procedure DoTestDeclaredRegisterFollowsPosition(AUse64Bit: Boolean);
    procedure DoTestScratchRegisterLocalsLive(AUse64Bit: Boolean);
    procedure DoTestUnitLevelVariablesLive(AUse64Bit: Boolean);
    procedure DoTestParamsBehindHiddenParameterLive(AUse64Bit: Boolean);
    procedure DoTestExtraBytesAreTheLinkToken(AUse64Bit: Boolean);
    procedure DoTestAttributeRecordBehindAParameter(AUse64Bit: Boolean);
  public
    [Test]
    procedure TestEveryLocalMatchesItsRecord32;
    [Test]
    procedure TestFixtureTypeNumbers32;
    [Test]
    procedure TestFixtureLocations32;
    [Test]
    procedure TestUnitLevelVariableAddresses32;
    [Test]
    procedure TestLocalsOfTwoByteTypesLive32;
    [Test]
    procedure TestParamBehindOpenArrayLive32;
    [Test]
    procedure TestOptimizedRoutineLive32;
    [Test]
    procedure TestConstAndVarParamsLive32;
    [Test]
    procedure TestParamFormBits32;
    [Test]
    procedure TestDeclaredRegisterFollowsPosition32;
    [Test]
    procedure TestScratchRegisterLocalsLive32;
    [Test]
    procedure TestUnitLevelVariablesLive32;
    [Test]
    procedure TestParamsBehindHiddenParameterLive32;
    [Test]
    procedure TestExtraBytesAreTheLinkToken32;
    [Test]
    procedure TestAttributeRecordBehindAParameter32;
    [Test]
    procedure TestAttributeRecordWithUnknownItem;
    {$IFDEF CPUX64}
    [Test]
    procedure TestEveryLocalMatchesItsRecord64;
    [Test]
    procedure TestFixtureTypeNumbers64;
    [Test]
    procedure TestFixtureLocations64;
    [Test]
    procedure TestUnitLevelVariableAddresses64;
    [Test]
    procedure TestLocalsOfTwoByteTypesLive64;
    [Test]
    procedure TestParamBehindOpenArrayLive64;
    [Test]
    procedure TestOptimizedRoutineLive64;
    [Test]
    procedure TestConstAndVarParamsLive64;
    [Test]
    procedure TestParamFormBits64;
    [Test]
    procedure TestDeclaredRegisterFollowsPosition64;
    [Test]
    procedure TestScratchRegisterLocalsLive64;
    [Test]
    procedure TestUnitLevelVariablesLive64;
    [Test]
    procedure TestParamsBehindHiddenParameterLive64;
    [Test]
    procedure TestExtraBytesAreTheLinkToken64;
    [Test]
    procedure TestAttributeRecordBehindAParameter64;
    {$ENDIF}
  end;

function AuditSubRecords(AReader: TRsmReader; AMaxExamples: Integer = 12): TSubRecordAudit;
function ReadSubRecordAt(AScanner: TRsmScanner; APos: NativeInt; out AReading: TSubRecordReading): Boolean;

implementation

const
  FixtureUnitFile = 'DebugTarget.SubRecords.pas';
  PauseTimeoutMs  = 10000;

  // The arguments SubRecordsProbe passes (DebugTarget.SubRecords.pas).
  OriginX     = 10;
  OriginY     = 20;
  DeltaX      = 3;
  DeltaY      = 4;
  MoveSteps   = 5;
  ConstCount  = 7;
  ConstRatio  = 2.5;
  SumFactor   = 6;
  OptSeed     = 9;
  LabelCount  = 12;
  LabelScale  = 34;
  MethodScale = 56;
  NestedStep  = 7;

/// <summary>
///   Reads one prefix varint (DPT.Rsm.Format.md §2). Written out here, and
///   not taken from DPT.Rsm.BufferIO, so the audit does not check the
///   scanner against its own reader.
/// </summary>
function ReadVarint(AScanner: TRsmScanner; APos: NativeInt; ASigned: Boolean;
  out AValue: Int64; out ALen: Integer): Boolean;
var
  Extra: Integer;
  First: Byte;
  I    : Integer;
  Raw  : UInt64;
begin
  Result := False;
  AValue := 0;
  ALen := 0;
  if (APos < 0) or (APos >= AScanner.Sz) then Exit;
  First := AScanner.ByteAt(APos);
  if First = $0F then
  begin
    if APos + 4 >= AScanner.Sz then Exit;
    Raw := AScanner.DwordAt(APos + 1);
    if ASigned then
      AValue := Int32(Raw)
    else
      AValue := Int64(Raw);
    ALen := 5;
    Exit(True);
  end;
  Extra := 0;
  while (Extra < 3) and (((First shr Extra) and 1) = 1) do
    Inc(Extra);
  ALen := Extra + 1;
  if APos + ALen > AScanner.Sz then Exit;
  Raw := 0;
  for I := 0 to ALen - 1 do
    Raw := Raw or (UInt64(AScanner.ByteAt(APos + I)) shl (8 * I));
  AValue := Int64(Raw shr ALen);
  if ASigned and (((Raw shr (8 * ALen - 1)) and 1) = 1) then
    AValue := AValue - (Int64(1) shl (7 * ALen));
  Result := True;
end;

/// <summary>
///   Reads the sub-record whose tag byte is at APos by the grammar
///   "tag NL Name form 00 n [04] [4 extra bytes] type location", where
///   form, type and location are prefix varints and the extra bytes stand
///   there when the form has bit $80. False when the bytes are not such a
///   record.
/// </summary>
function ReadSubRecordAt(AScanner: TRsmScanner; APos: NativeInt; out AReading: TSubRecordReading): Boolean;
var
  Body   : NativeInt;
  FormLen: Integer;
  FormPos: NativeInt;
  FormVal: Int64;
  I      : Integer;
  Inl    : Byte;
  TypeLen: Integer;
  TypeVal: Int64;
begin
  Result := False;
  AReading := Default(TSubRecordReading);
  if (APos <= 0) or (APos + 8 >= AScanner.Sz) then Exit;
  AReading.Tag := AScanner.ByteAt(APos);
  if not (AReading.Tag in [$20, $21, $22, $23, $27]) then Exit;
  FormPos := APos + 2 + AScanner.ByteAt(APos + 1);
  if FormPos + 12 >= AScanner.Sz then Exit;
  if not ReadVarint(AScanner, FormPos, False, FormVal, FormLen) then Exit;
  // One byte up to $7F, two bytes from $80 on; nothing longer was seen.
  if (FormLen > 2) or ((FormLen = 2) and (FormVal < $80)) then Exit;
  AReading.Form := Word(FormVal * 2);
  Body := FormPos + FormLen;
  if AScanner.ByteAt(Body) <> $00 then Exit;
  Inl := AScanner.ByteAt(Body + 1);
  if Inl > 1 then Exit;
  Inc(Body, 2);
  AReading.IsInline := Inl = 1;
  if AReading.IsInline then
  begin
    if AScanner.ByteAt(Body) <> $04 then Exit;
    Inc(Body);
  end;
  if (AReading.Form and $80) <> 0 then
  begin
    for I := 0 to 3 do
      AReading.Extra := AReading.Extra or (UInt32(AScanner.ByteAt(Body + I)) shl (8 * I));
    Inc(Body, 4);
  end;
  if not ReadVarint(AScanner, Body, False, TypeVal, TypeLen) then Exit;
  if TypeLen > 4 then Exit;
  for I := 0 to TypeLen - 1 do
    AReading.TypeIdx := AReading.TypeIdx or (UInt32(AScanner.ByteAt(Body + I)) shl (8 * I));
  Result := ReadVarint(AScanner, Body + TypeLen, True, AReading.Location, AReading.LocationLen);
  AReading.EndPos := Body + TypeLen + AReading.LocationLen;
end;

/// <summary>
///   The ten bytes behind the name of a local's record, as hex, for a
///   failure message.
/// </summary>
function BytesBehindName(AScanner: TRsmScanner; const ALocal: TRsmLocal): String;
var
  I    : Integer;
  Start: NativeInt;
begin
  Result := '';
  Start := NativeInt(ALocal.StreamOffset) + 2 + AScanner.ByteAt(NativeInt(ALocal.StreamOffset) + 1);
  for I := 0 to 9 do
    if Start + I < AScanner.Sz then
      Result := Result + IntToHex(AScanner.ByteAt(Start + I), 2) + ' ';
  Result := Result.TrimRight;
end;

/// <summary>
///   Compares every local of every routine with the record it was read
///   from. What must hold:
///   the type number is the record's; the form byte is the record's; a
///   memory form ($2x / $6x) carries the record's frame offset (a 4- or
///   5-byte location is the address of a unit-level variable and is left
///   out); a register form ($1x) carries the record's register number; a
///   local without storage ($0x / $4x) is lkNoLocation; a parameter is by
///   reference when its record has the tag $22, and no other.
///   Counted on the way: the by-reference and the out parameters, and the
///   parameters named Self by the definition tag of their type, with
///   those that are passed against the rule of SelfIsReference.
/// </summary>
function TSubRecordAudit.ReferenceSummary: String;
begin
  Result := Format('%d parameters by reference, %d of them out, %d of these a result (%d out bits ' +
    'without a tag of a reference); Self by definition tag, count (by reference):',
    [ByReference, OutParams - OutNotByReference, OutResults, OutNotByReference]);
  for var T := 0 to 255 do
    if SelfByDef[T] > 0 then
      Result := Result + Format(' $%.2x %d (%d)', [T, SelfByDef[T], SelfByReferenceByDef[T]]);
  Result := Result + Format('; %d result records; %d attribute records behind a record (%d not read, %d ' +
    'with the byte $63); %d parameters in memory with a negative offset; left out for a name outside ' +
    'ASCII: %d parameters, %d locals', [ResultRecords, Trailers, TrailersUnread, TrailersWithScopeEnd,
    ParamOffsetsNegative, ParamsLeftOutNonAscii, LocalsLeftOutNonAscii]);
end;

function AuditSubRecords(AReader: TRsmReader; AMaxExamples: Integer): TSubRecordAudit;
const
  FormInMemory       = $20;
  StaticAddressBytes = 4;
var
  Scanner  : TRsmScanner;
  DefTags  : IKeyValue<UInt64, Integer>;
  Shown    : Integer;
  ShownSelf: Integer;

  /// The tag of the definition of a parameter's type, 0 where it was not
  /// read.
  function DefTagOf(const AProc: TRsmProc; const ALocal: TRsmLocal): Integer;
  var
    Key: UInt64;
  begin
    Key := (UInt64(Cardinal(AProc.SourceFileIdx)) shl 32) or ALocal.TypeIdx;
    if DefTags.TryGetValue(Key, Result) then Exit;
    Result := AReader.DescribeUnitType(AProc.SourceFileIdx, ALocal.TypeIdx).DefTag;
    DefTags.Add(Key, Result);
  end;

  procedure Mismatch(var AAudit: TSubRecordAudit; const AProc: TRsmProc; const ALocal: TRsmLocal;
    const AWhat: String);
  begin
    Inc(AAudit.Mismatches);
    if Shown >= AMaxExamples then Exit;
    Inc(Shown);
    AAudit.Examples := AAudit.Examples + sLineBreak +
      Format('  %s.%s: %s  [%s]', [AProc.Name, ALocal.Name, AWhat, BytesBehindName(Scanner, ALocal)]);
  end;

  /// Whether a Self of a type with this definition tag is a reference:
  /// not for a class, a metaclass, an interface and a pointer -- there
  /// Self is the object, the class, the interface or the pointer --, and
  /// always for the others, the types a value of which a method of a
  /// record, an object or a helper works on. No rule for a generic
  /// instance, which is a class or a record, and for a type whose
  /// definition was not read: there the answer is what the record says.
  function SelfIsReference(ADefTag: Integer; AAsRecorded: Boolean): Boolean;
  begin
    case ADefTag of
      TRsmTypeDefTag.CLASS_TYPE, TRsmTypeDefTag.METACLASS, TRsmTypeDefTag.INTERFACE_TYPE,
      TRsmTypeDefTag.POINTER:
        Result := False;
      0, TRsmTypeDefTag.GENERIC_INSTANCE:
        Result := AAsRecorded;
    else
      Result := True;
    end;
  end;

var
  Form       : Byte;
  FormCount  : array[Byte] of Integer;
  FormList   : String;
  IsParam    : Boolean;
  Local      : TRsmLocal;
  Proc       : TRsmProc;
  Behind     : TSubRecordReading;
  Follower   : NativeInt;
  NonAscii   : Boolean;
  Reading    : TSubRecordReading;
  SelfDef    : Integer;
  ShownResults: Integer;
  TrailerEnd : NativeInt;
  TrailerHex : String;
  Walker     : TRsmTypeDefWalker;
  ShownUnread: Integer;
begin
  Result := Default(TSubRecordAudit);
  Scanner := AReader.Scanner;
  DefTags := Collections.NewKeyValue<UInt64, Integer>;
  Walker := TRsmTypeDefWalker.Create;
  Walker.Init(Scanner.Buf, Scanner.Sz);
  Shown := 0;
  ShownResults := 0;
  ShownSelf := 0;
  ShownUnread := 0;
  FillChar(FormCount, SizeOf(FormCount), 0);
  for var P := 0 to AReader.Procs.Count - 1 do
  begin
    Proc := AReader.Procs[P];
    if Proc.Locals = nil then Continue;
    for var L := 0 to Proc.Locals.Count - 1 do
    begin
      Local := Proc.Locals[L];
      if (Scanner.ByteAt(NativeInt(Local.StreamOffset) + 1) <> Length(Local.Name)) or
         not ReadSubRecordAt(Scanner, NativeInt(Local.StreamOffset), Reading) then
      begin
        Inc(Result.Unreadable);
        Form := Scanner.ByteAt(NativeInt(Local.StreamOffset) + 2 +
          Scanner.ByteAt(NativeInt(Local.StreamOffset) + 1));
        Inc(FormCount[Form]);
        if (FormCount[Form] = 1) and (ShownUnread < AMaxExamples) then
        begin
          Inc(ShownUnread);
          Result.UnreadableExamples := Result.UnreadableExamples + sLineBreak +
            Format('  %s.%s: tag $%.2x, bytes behind the name [%s]', [Proc.Name, Local.Name,
              Scanner.ByteAt(NativeInt(Local.StreamOffset)),
              BytesBehindName(Scanner, Local)]);
        end;
        Continue;
      end;
      Inc(Result.Checked);
      IsParam := Reading.Tag <> $20;
      if IsParam and ((Reading.Form and TRsmLocalForm.IN_MEMORY) <> 0) then
        if Reading.Location < 0 then
          Inc(Result.ParamOffsetsNegative)
        else if Reading.Location < 16 then
          Inc(Result.ParamOffsetsBelow16);
      if Reading.Tag = $23 then
      begin
        Inc(Result.ResultRecords);
        if Local.Name <> 'Result' then
        begin
          Inc(Result.ResultsNamedOtherwise);
          if Result.ResultsNamedOtherwise <= AMaxExamples then
            Result.ResultNameExamples := Result.ResultNameExamples + sLineBreak +
              Format('  %s.%s: bytes behind the name [%s]', [Proc.Name, Local.Name, BytesBehindName(Scanner, Local)]);
        end;
      end;
      // The scope of a routine goes on behind a record and the attribute
      // record that may follow it: the record of a parameter or local
      // there is the next local of the routine. A $20 record in memory
      // with a location of four bytes is a unit-level variable with its
      // address, which stands behind a routine whose scope stayed open,
      // and belongs to no routine.
      Follower := Reading.EndPos;
      if (Follower + 8 < Scanner.Sz) and (Scanner.ByteAt(Follower) = $9C) then
        if Walker.ReadTrailer(Follower, TrailerEnd) then
        begin
          Inc(Result.Trailers);
          for var B := Follower + 1 to TrailerEnd - 2 do
            if Scanner.ByteAt(B) = $63 then
            begin
              Inc(Result.TrailersWithScopeEnd);
              Break;
            end;
          Follower := TrailerEnd;
        end
        else
        begin
          Inc(Result.TrailersUnread);
          if Result.TrailersUnread <= AMaxExamples then
          begin
            TrailerHex := '';
            for var B := Follower to Follower + 23 do
              if B < Scanner.Sz then
                TrailerHex := TrailerHex + IntToHex(Scanner.ByteAt(B), 2) + ' ';
            Result.TrailerExamples := Result.TrailerExamples + sLineBreak +
              Format('  %s.%s: [%s]', [Proc.Name, Local.Name, Trim(TrailerHex)]);
          end;
        end;
      if (Follower + 8 < Scanner.Sz) and (Scanner.ByteAt(Follower) in [$20, $21, $22, $23]) and
         ReadSubRecordAt(Scanner, Follower, Behind) and
         not ((Behind.Tag = $20) and ((Behind.Form and FormInMemory) <> 0) and
              (Behind.LocationLen >= StaticAddressBytes)) and
         ((L = Proc.Locals.Count - 1) or (NativeInt(Proc.Locals[L + 1].StreamOffset) <> Follower)) then
      begin
        NonAscii := False;
        for var B := Follower + 2 to Follower + 1 + Scanner.ByteAt(Follower + 1) do
          if Scanner.ByteAt(B) >= $80 then
            NonAscii := True;
        if NonAscii then
        begin
          if Behind.Tag = $20 then
            Inc(Result.LocalsLeftOutNonAscii)
          else
            Inc(Result.ParamsLeftOutNonAscii);
          if Result.ParamsLeftOutNonAscii + Result.LocalsLeftOutNonAscii <= AMaxExamples then
            Result.NonAsciiExamples := Result.NonAsciiExamples + sLineBreak +
              Format('  %s: the record with tag $%.2x behind %s', [Proc.Name, Behind.Tag, Local.Name]);
        end
        else
        begin
          if Behind.Tag = $20 then
            Inc(Result.LocalsLeftOut)
          else
            Inc(Result.ParamsLeftOut);
          if ShownResults < AMaxExamples then
          begin
            Inc(ShownResults);
            Result.LeftOutExamples := Result.LeftOutExamples + sLineBreak +
              Format('  %s: the record with tag $%.2x behind %s', [Proc.Name, Behind.Tag, Local.Name]);
          end;
        end;
      end;

      // The tag says that the place holds a reference: $22 of a parameter,
      // $23 of the hidden parameter a function returns through.
      if Local.ByReference <> (Reading.Tag in [$22, $23]) then
      begin
        Mismatch(Result, Proc, Local, Format('by reference %s, the record has the tag $%.2x',
          [BoolToStr(Local.ByReference, True), Reading.Tag]));
        Continue;
      end;
      if Local.ByReference then
        Inc(Result.ByReference);
      if (Reading.Form and TRsmLocalForm.OUT_PARAM) <> 0 then
      begin
        Inc(Result.OutParams);
        if Reading.Tag = $23 then
          Inc(Result.OutResults);
        if not (Reading.Tag in [$22, $23]) then
        begin
          Inc(Result.OutNotByReference);
          if Result.OutNotByReference <= AMaxExamples then
            Result.OutExamples := Result.OutExamples + sLineBreak +
              Format('  %s.%s: tag $%.2x, form $%.3x, bytes behind the name [%s]', [Proc.Name, Local.Name,
                Reading.Tag, Reading.Form, BytesBehindName(Scanner, Local)]);
        end;
      end;
      if IsParam and SameText(Local.Name, 'Self') then
      begin
        SelfDef := DefTagOf(Proc, Local);
        Inc(Result.SelfByDef[SelfDef]);
        if Local.ByReference then
          Inc(Result.SelfByReferenceByDef[SelfDef]);
        if SelfIsReference(SelfDef, Local.ByReference) <> Local.ByReference then
        begin
          Inc(Result.SelfAgainstRule);
          if ShownSelf < AMaxExamples then
          begin
            Inc(ShownSelf);
            Result.SelfExamples := Result.SelfExamples + sLineBreak +
              Format('  %s: Self of a type with the definition tag $%.2x, by reference: %s',
                [Proc.Name, SelfDef, BoolToStr(Local.ByReference, True)]);
          end;
        end;
      end;

      if Local.TypeIdx <> Reading.TypeIdx then
      begin
        Mismatch(Result, Proc, Local, Format('type number $%x, record says $%x',
          [Local.TypeIdx, Reading.TypeIdx]));
        Continue;
      end;
      if Local.Form <> Reading.Form then
      begin
        Mismatch(Result, Proc, Local, Format('form $%.3x, record says $%.3x',
          [Local.Form, Reading.Form]));
        Continue;
      end;

      if (Reading.Form and TRsmLocalForm.IN_REGISTER) <> 0 then
      begin
        if IsParam and (Local.Kind <> lkRegister) then
          Mismatch(Result, Proc, Local, Format('kind %d, a register-form parameter is lkRegister',
            [Ord(Local.Kind)]))
        else if (not IsParam) and (Local.Kind <> lkRegisterResident) then
          Mismatch(Result, Proc, Local, Format('kind %d, a register-form local is lkRegisterResident',
            [Ord(Local.Kind)]))
        else if Int64(Local.CpuRegIndex) <> Reading.Location then
          Mismatch(Result, Proc, Local, Format('register %d, record says %d',
            [Local.CpuRegIndex, Reading.Location]));
      end
      else if (Reading.Form and TRsmLocalForm.IN_MEMORY) <> 0 then
      begin
        if (Reading.LocationLen >= 4) and (Reading.Location >= 0) then
          // A static address: a unit-level variable, which is no local of
          // the routine in front of it.
          Mismatch(Result, Proc, Local, Format('a unit-level variable (address $%x) listed as a local',
            [Reading.Location]))
        else if IsParam and not (Local.Kind in [lkRegister, lkStackParam]) then
          Mismatch(Result, Proc, Local, Format('kind %d, a parameter is lkRegister or lkStackParam',
            [Ord(Local.Kind)]))
        else if (not IsParam) and (Local.Kind <> lkBpRel) then
          Mismatch(Result, Proc, Local, Format('kind %d, a memory-form local is lkBpRel',
            [Ord(Local.Kind)]))
        else if Int64(Local.BpOffset) <> Reading.Location then
          Mismatch(Result, Proc, Local, Format('offset %d, record says %d',
            [Local.BpOffset, Reading.Location]));
      end
      else if (not IsParam) and (Local.Kind <> lkNoLocation) then
        Mismatch(Result, Proc, Local, Format('kind %d, the record declares no storage',
          [Ord(Local.Kind)]));
    end;
  end;
  FormList := '';
  for var F := 0 to 255 do
    if FormCount[F] > 0 then
      FormList := FormList + Format(' $%.2x x %d', [F, FormCount[F]]);
  if FormList <> '' then
    Result.UnreadableExamples := Result.UnreadableExamples + sLineBreak + '  form bytes:' + FormList;
  Walker.Free;
end;

{ TRsmSubRecordTests }

function TRsmSubRecordTests.ResolveExePath(AUse64Bit: Boolean): String;
var
  Dir: String;
begin
  if AUse64Bit then
    Dir := 'Win64\'
  else
    Dir := 'Win32\';
  Result := ExpandFileName('Projects\DPT\Test\' + Dir + 'DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName(Dir + 'DebugTarget.exe');
end;

/// <summary>
///   Source line of the fixture statement that carries the trailing
///   "// SR-BP: AMarker" comment.
/// </summary>
function TRsmSubRecordTests.MarkerLine(AUse64Bit: Boolean; const AMarker: String): Integer;
var
  I     : Integer;
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Source := ExpandFileName(ExtractFilePath(ResolveExePath(AUse64Bit)) + '..\' + FixtureUnitFile);
  Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
  Suffix := '// SR-BP: ' + AMarker;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Source);
    for I := 0 to Lines.Count - 1 do
      if Lines[I].TrimRight.EndsWith(Suffix) then
      begin
        Assert.AreEqual(0, Result, 'Marker is not unique in the fixture: ' + AMarker);
        Result := I + 1;
      end;
  finally
    Lines.Free;
  end;
  Assert.IsTrue(Result > 0, 'Marker not found in the fixture: ' + AMarker);
end;

/// <summary>
///   Starts the fixture under a fresh debugger with one breakpoint per
///   marker and resumes it from the entry point. The caller owns the
///   debugger.
/// </summary>
function TRsmSubRecordTests.StartSession(AUse64Bit: Boolean; const AMarkers: array of String): TDebugger;
var
  ExePath: String;
  Marker : String;
begin
  ExePath := ResolveExePath(AUse64Bit);
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Result.LoadDebugInfoFromExe(ExePath);
    for Marker in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureUnitFile, MarkerLine(AUse64Bit, Marker)),
        'Could not set the breakpoint for marker ' + Marker);
    TDebuggerThread.Create(Result, ExePath);
    Result.WaitForReady(5000);
    Result.ResumeExecution;
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   Blocks until the target pauses and checks that it stopped on the line
///   of AMarker.
/// </summary>
procedure TRsmSubRecordTests.WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean;
  const AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs),
    'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AUse64Bit, AMarker), Stack[0].LineNumber,
    'Paused on another line than marker ' + AMarker);
end;

function TRsmSubRecordTests.FindLiveLocal(const ALocals: TArray<TLocalVar>; const AName: String): TLocalVar;
var
  I    : Integer;
  Names: String;
begin
  Names := '';
  for I := 0 to High(ALocals) do
  begin
    if SameText(ALocals[I].Name, AName) then
      Exit(ALocals[I]);
    Names := Names + ALocals[I].Name + ' ';
  end;
  Result := Default(TLocalVar);
  Assert.Fail(AName + ' missing in get_locals: ' + Names.TrimRight);
end;

/// <summary>
///   The AIndex-th 32-bit integer of a local's value bytes.
/// </summary>
function TRsmSubRecordTests.LiveInt(const ALocal: TLocalVar; AIndex: Integer): Integer;
begin
  Assert.IsTrue(Length(ALocal.RawBytes) >= (AIndex + 1) * SizeOf(Integer),
    Format('%s has %d value bytes (bp_offset %d, kind %d)',
      [ALocal.Name, Length(ALocal.RawBytes), ALocal.BpOffset, Ord(ALocal.Kind)]));
  Result := PInteger(@ALocal.RawBytes[AIndex * SizeOf(Integer)])^;
end;

function TRsmSubRecordTests.FindScannedLocal(AReader: TRsmReader; const AProcName, ALocalName: String;
  out AProcIdx: Integer): TRsmLocal;
var
  Locals: IList<TRsmLocal>;
  Names : String;
begin
  Result := Default(TRsmLocal);
  AProcIdx := AReader.FindProcByName(AProcName);
  Assert.IsTrue(AProcIdx >= 0, AProcName + ' not found in the .rsm');
  Locals := AReader.Procs[AProcIdx].Locals;
  Names := '';
  if Locals <> nil then
    for var I := 0 to Locals.Count - 1 do
    begin
      if SameText(Locals[I].Name, ALocalName) then
        Exit(Locals[I]);
      Names := Names + Locals[I].Name + ' ';
    end;
  Assert.Fail(Format('%s has no parameter or local %s: %s', [AProcName, ALocalName, Names.TrimRight]));
end;

/// <summary>
///   Whole-file audit of the fixture's symbol file: what the scanner stored
///   for each parameter and local is what its record says. The file holds
///   the RTL as well, so this covers every form the compiler wrote for some
///   25,000 records, not only the fixture's.
/// </summary>
procedure TRsmSubRecordTests.DoTestEveryLocalMatchesItsRecord(AUse64Bit: Boolean);
var
  Audit : TSubRecordAudit;
  Reader: TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Audit := AuditSubRecords(Reader);
    Writeln('  ' + Audit.ReferenceSummary);
    Assert.IsTrue(Audit.Checked > 20000,
      Format('only %d records audited (%d not readable)', [Audit.Checked, Audit.Unreadable]));
    // The grammar covers every form: a local that does not go back to
    // such a record was made up from other bytes.
    Assert.AreEqual(0, Audit.Unreadable,
      Format('%d of %d parameters and locals do not go back to a record of the grammar, e.g.%s',
        [Audit.Unreadable, Audit.Checked, Audit.UnreadableExamples]));
    Assert.AreEqual(0, Audit.Mismatches,
      Format('%d of %d parameters and locals differ from their record, e.g.%s',
        [Audit.Mismatches, Audit.Checked, Audit.Examples]));
    // By reference: the tag $22, which every out parameter has, and which
    // the Self of a method has by what its type is.
    Assert.IsTrue(Audit.ByReference > 1000, Format('only %d parameters by reference', [Audit.ByReference]));
    Assert.IsTrue(Audit.OutParams > 100, Format('only %d out parameters', [Audit.OutParams]));
    Assert.AreEqual(0, Audit.OutNotByReference, 'out bits on a record with the tag $20 or $21');
    // The result of a safecall function (RsSafe of DebugTarget.Results).
    Assert.IsTrue(Audit.OutResults > 0, 'no result record with the out bit');
    Assert.IsTrue(Audit.SelfByDef[TRsmTypeDefTag.CLASS_TYPE] > 1000, 'Self parameters of a class');
    Assert.IsTrue(Audit.SelfByDef[TRsmTypeDefTag.RECORD_TYPE] > 100, 'Self parameters of a record');
    Assert.IsTrue(Audit.SelfByDef[TRsmTypeDefTag.INTEGER_RANGE] > 10, 'Self parameters of a helper for a number');
    Assert.AreEqual(0, Audit.SelfAgainstRule,
      Format('%d Self parameters are passed against the rule, e.g.%s',
        [Audit.SelfAgainstRule, Audit.SelfExamples]));
    // The hidden parameter a function returns through: its record is
    // read wherever the parameters in front of it are.
    Assert.IsTrue(Audit.ResultRecords > 1000, Format('only %d result records', [Audit.ResultRecords]));
    Assert.AreEqual(0, Audit.ResultsNamedOtherwise, 'result records that are not named Result');
    // 64-bit: a parameter in memory is in the slot of its argument, from
    // +16 on, or -- with a negative offset -- in a slot of the routine.
    if AUse64Bit then
    begin
      Assert.IsTrue(Audit.ParamOffsetsNegative > 1000,
        Format('only %d parameters in a slot of the routine', [Audit.ParamOffsetsNegative]));
      Assert.AreEqual(0, Audit.ParamOffsetsBelow16, 'parameters with an offset from 0 to 15');
    end;
    // The records of a routine go on behind an attribute record, whatever
    // bytes it holds.
    Assert.IsTrue(Audit.Trailers > 1000, Format('only %d attribute records behind a record', [Audit.Trailers]));
    Assert.AreEqual(0, Audit.TrailersUnread, 'attribute records behind a record that the grammar does not read');
    Assert.IsTrue(Audit.TrailersWithScopeEnd > 50,
      Format('only %d attribute records hold the byte $63', [Audit.TrailersWithScopeEnd]));
    Assert.AreEqual(0, Audit.ParamsLeftOut,
      Format('%d parameter records behind a record of a routine are not among its locals, e.g.%s',
        [Audit.ParamsLeftOut, Audit.LeftOutExamples]));
    Assert.AreEqual(0, Audit.LocalsLeftOut,
      Format('%d local records behind a record of a routine are not among its locals, e.g.%s',
        [Audit.LocalsLeftOut, Audit.LeftOutExamples]));
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Type numbers of the fixture's parameters and locals, by name: const
///   and by-reference parameters, a register-form parameter, and locals of
///   the unit's own types, whose number needs two bytes with an odd second
///   one. The same type has the same number wherever it is used.
/// </summary>
procedure TRsmSubRecordTests.DoTestFixtureTypeNumbers(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function TypeOf(const AProcName, ALocalName: String; out ATypeIdx: UInt32;
    out ATypeName: String): TRsmTypeIndexOrigin;
  var
    ProcIdx: Integer;
  begin
    ATypeIdx := FindScannedLocal(Reader, AProcName, ALocalName, ProcIdx).TypeIdx;
    Result := Reader.ResolveProcTypeIndex(ProcIdx, ATypeIdx, ATypeName);
  end;

  procedure ExpectImported(const AProcName, ALocalName: String; const ATypeNames: array of String);
  var
    Found   : Boolean;
    Name    : String;
    Origin  : TRsmTypeIndexOrigin;
    TypeIdx : UInt32;
    TypeName: String;
  begin
    Origin := TypeOf(AProcName, ALocalName, TypeIdx, TypeName);
    Assert.AreEqual(Ord(tioImported), Ord(Origin),
      Format('%s.%s: type number $%x is not an imported type', [AProcName, ALocalName, TypeIdx]));
    Found := False;
    for Name in ATypeNames do
      Found := Found or SameText(Name, TypeName);
    Assert.IsTrue(Found, Format('%s.%s: type number $%x names %s',
      [AProcName, ALocalName, TypeIdx, TypeName]));
  end;

  function ExpectUnitOwn(const AProcName, ALocalName: String): UInt32;
  var
    TypeName: String;
  begin
    Assert.AreEqual(Ord(tioUnitOwn), Ord(TypeOf(AProcName, ALocalName, Result, TypeName)),
      Format('%s.%s: type number $%x is not a type of the unit itself (name "%s")',
        [AProcName, ALocalName, Result, TypeName]));
  end;

var
  PointType: UInt32;
  ProcIdx  : Integer;
  Reading  : TSubRecordReading;
  ShapeType: UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    // The fixture must produce the case this test is about: the record of
    // a local of the unit's own record type has a 2-byte type number whose
    // second byte is odd. Read from the record itself.
    Assert.IsTrue(ReadSubRecordAt(Reader.Scanner,
      NativeInt(FindScannedLocal(Reader, 'TSrShape.MoveBy', 'LSrFrom', ProcIdx).StreamOffset), Reading),
      'the record of TSrShape.MoveBy.LSrFrom is not readable');
    Assert.IsTrue((Reading.TypeIdx > $FF) and (Reading.TypeIdx <= $FFFF) and Odd(Reading.TypeIdx shr 8),
      Format('fixture: the type number of TSrPoint ($%x) is no longer a 2-byte number with ' +
             'an odd second byte; adjust the padding types', [Reading.TypeIdx]));

    // TSrShape.MoveBy(const ADelta: TSrPoint; ASteps: Integer)
    ShapeType := ExpectUnitOwn('TSrShape.MoveBy', 'Self');
    PointType := ExpectUnitOwn('TSrShape.MoveBy', 'ADelta');
    Assert.AreNotEqual(Integer(ShapeType), Integer(PointType), 'TSrShape and TSrPoint share a type number');
    ExpectImported('TSrShape.MoveBy', 'ASteps', ['Integer']);
    Assert.AreEqual(PointType, ExpectUnitOwn('TSrShape.MoveBy', 'LSrFrom'), 'LSrFrom is a TSrPoint');
    Assert.AreEqual(PointType, ExpectUnitOwn('TSrShape.MoveBy', 'LSrTo'), 'LSrTo is a TSrPoint');
    // TSrCount = type Integer: listed among the imports under its base.
    ExpectImported('TSrShape.MoveBy', 'LSrTotal', ['Integer']);

    // SrConstParams(const ACount: Integer; const ARatio: Double; const AText: string)
    ExpectImported('SrConstParams', 'ACount', ['Integer']);
    ExpectImported('SrConstParams', 'ARatio', ['Double']);
    ExpectImported('SrConstParams', 'AText', ['string', 'UnicodeString']);

    // SrVarParams(var ACount: Integer; var APoint: TSrPoint; out AText: string)
    ExpectImported('SrVarParams', 'ACount', ['Integer']);
    Assert.AreEqual(PointType, ExpectUnitOwn('SrVarParams', 'APoint'), 'APoint is a TSrPoint');
    ExpectImported('SrVarParams', 'AText', ['string', 'UnicodeString']);

    // SrSum(const AItems: array of TSrPoint; AFactor: Integer): Integer
    ExpectUnitOwn('SrSum', 'AItems');
    ExpectImported('SrSum', 'AFactor', ['Integer']);
    ExpectImported('SrSum', 'LSrIdx', ['Integer']);

    // SrOptimized(ASeed: Integer): Integer -- register forms
    ExpectImported('SrOptimized', 'ASeed', ['Integer']);
    ExpectImported('SrOptimized', 'LSrCount', ['Integer']);
    ExpectImported('SrOptimized', 'LSrInline', ['Integer']);
    Assert.AreEqual(PointType, ExpectUnitOwn('SrOptimized', 'LSrBoxA'), 'LSrBoxA is a TSrPoint');
    Assert.AreEqual(PointType, ExpectUnitOwn('SrOptimized', 'LSrBoxB'), 'LSrBoxB is a TSrPoint');

    // SubRecordsProbe: a class and a string local behind the padding.
    Assert.AreEqual(ShapeType, ExpectUnitOwn('SubRecordsProbe', 'Shape'), 'Shape is a TSrShape');
    ExpectImported('SubRecordsProbe', 'Text', ['string', 'UnicodeString']);
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Where the fixture's parameters and locals are, as far as the calling
///   convention and the declarations fix it: two TSrPoint locals lie 8
///   bytes apart in a small frame; the scalar behind an open array is the
///   third register parameter (pointer, hidden high index, scalar); the
///   optimised routine keeps its parameter and two locals in three
///   different registers and its records in memory.
/// </summary>
procedure TRsmSubRecordTests.DoTestFixtureLocations(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function Loc(const AProcName, ALocalName: String): TRsmLocal;
  var
    ProcIdx: Integer;
  begin
    Result := FindScannedLocal(Reader, AProcName, ALocalName, ProcIdx);
  end;

  procedure ExpectFrameLocal(const AProcName, ALocalName: String);
  var
    L: TRsmLocal;
  begin
    L := Loc(AProcName, ALocalName);
    Assert.AreEqual(Ord(lkBpRel), Ord(L.Kind), AProcName + '.' + ALocalName + ' kind');
    Assert.IsTrue((L.BpOffset < 0) and (L.BpOffset > -256),
      Format('%s.%s: frame offset %d is outside the routine''s small frame',
        [AProcName, ALocalName, L.BpOffset]));
  end;

var
  Count, Inl, Seed: TRsmLocal;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    // Locals of 2-byte type numbers in a frame of a few dozen bytes.
    ExpectFrameLocal('TSrShape.MoveBy', 'LSrFrom');
    ExpectFrameLocal('TSrShape.MoveBy', 'LSrTo');
    ExpectFrameLocal('TSrShape.MoveBy', 'LSrTotal');
    Assert.AreEqual(8, Abs(Loc('TSrShape.MoveBy', 'LSrFrom').BpOffset - Loc('TSrShape.MoveBy', 'LSrTo').BpOffset),
      'LSrFrom and LSrTo are two adjacent 8-byte records');
    ExpectFrameLocal('SubRecordsProbe', 'Delta');
    ExpectFrameLocal('SubRecordsProbe', 'Point');
    ExpectFrameLocal('SubRecordsProbe', 'Shape');
    ExpectFrameLocal('SubRecordsProbe', 'Text');

    // Open array, its hidden high index, then the scalar.
    Assert.AreEqual(0, Integer(Loc('SrSum', 'AItems').RegParamIdx), 'AItems register slot');
    Assert.AreEqual(1, Integer(Loc('SrSum', '.').RegParamIdx), 'hidden high index register slot');
    Assert.AreEqual(2, Integer(Loc('SrSum', 'AFactor').RegParamIdx), 'AFactor register slot');

    // Optimised routine: three values live at the same time in three
    // registers; the records, whose address is taken, stay in memory.
    Seed := Loc('SrOptimized', 'ASeed');
    Count := Loc('SrOptimized', 'LSrCount');
    Inl := Loc('SrOptimized', 'LSrInline');
    Assert.AreEqual(Ord(lkRegister), Ord(Seed.Kind), 'ASeed kind');
    Assert.AreEqual(Ord(lkRegisterResident), Ord(Count.Kind), 'LSrCount kind');
    Assert.AreEqual(Ord(lkRegisterResident), Ord(Inl.Kind), 'LSrInline kind');
    Assert.IsTrue((Seed.CpuRegIndex < 16) and (Count.CpuRegIndex < 16) and (Inl.CpuRegIndex < 16),
      Format('register numbers %d / %d / %d', [Seed.CpuRegIndex, Count.CpuRegIndex, Inl.CpuRegIndex]));
    Assert.IsTrue((Seed.CpuRegIndex <> Count.CpuRegIndex) and (Seed.CpuRegIndex <> Inl.CpuRegIndex) and
      (Count.CpuRegIndex <> Inl.CpuRegIndex),
      Format('ASeed, LSrCount and LSrInline must sit in three registers, got %d / %d / %d',
        [Seed.CpuRegIndex, Count.CpuRegIndex, Inl.CpuRegIndex]));
    Assert.AreEqual(Ord(lkBpRel), Ord(Loc('SrOptimized', 'LSrBoxA').Kind), 'LSrBoxA kind');
    Assert.AreEqual(Ord(lkBpRel), Ord(Loc('SrOptimized', 'LSrBoxB').Kind), 'LSrBoxB kind');
    Assert.AreEqual(8, Abs(Loc('SrOptimized', 'LSrBoxA').BpOffset - Loc('SrOptimized', 'LSrBoxB').BpOffset),
      'LSrBoxA and LSrBoxB are two adjacent 8-byte records');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Unit-level variables carry their address in the same record body. The
///   address the scanner decodes must differ from the .map's by one shared
///   constant (image base / first segment), for a $27 primitive of the
///   program, a $20 variable with a 1-byte type number (GSrSink) and a $27
///   variable with a 2-byte type number outside the marker bytes
///   (GSrOrigin).
/// </summary>
procedure TRsmSubRecordTests.DoTestUnitLevelVariableAddresses(AUse64Bit: Boolean);
var
  Map   : TMapFileParser;
  Reader: TRsmReader;

  function Delta(const AName: String): Int64;
  var
    MapVa: UInt64;
    RsmVa: UInt32;
  begin
    Assert.IsTrue(Reader.TryGetGlobalVa(AName, RsmVa), AName + ': no address decoded from its record');
    MapVa := Map.VAFromSimpleName(AName);
    Assert.IsTrue(MapVa <> 0, AName + ' not found in the .map');
    Result := Int64(RsmVa) - Int64(MapVa);
  end;

var
  Shared: Int64;
begin
  Reader := TRsmReader.Create;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Shared := Delta('GGlobalInt');
    Assert.AreEqual<Int64>(Shared, Delta('GSrSink'), 'GSrSink ($20, 1-byte type number)');
    Assert.AreEqual<Int64>(Shared, Delta('GSrOrigin'), 'GSrOrigin ($27, 2-byte type number)');
  finally
    Map.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   The form field's named bits on parameters whose declaration fixes
///   them: a const parameter is not assignable, a var parameter is, and
///   only the out parameter carries the out bit -- which makes its form
///   field two bytes long, so its type and location stand one byte further
///   back than in every other record.
/// </summary>
procedure TRsmSubRecordTests.DoTestParamFormBits(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function Form(const AProcName, ALocalName: String): Word;
  var
    ProcIdx: Integer;
  begin
    Result := FindScannedLocal(Reader, AProcName, ALocalName, ProcIdx).Form;
  end;

  procedure Expect(const AProcName, ALocalName: String; AAssignable, AOut: Boolean);
  var
    F: Word;
  begin
    F := Form(AProcName, ALocalName);
    Assert.AreEqual(AAssignable, (F and TRsmLocalForm.ASSIGNABLE) <> 0,
      Format('%s.%s: assignable bit of form $%.3x', [AProcName, ALocalName, F]));
    Assert.AreEqual(AOut, (F and TRsmLocalForm.OUT_PARAM) <> 0,
      Format('%s.%s: out bit of form $%.3x', [AProcName, ALocalName, F]));
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    // SrConstParams(const ACount: Integer; const ARatio: Double; const AText: string)
    Expect('SrConstParams', 'ACount', False, False);
    Expect('SrConstParams', 'ARatio', False, False);
    Expect('SrConstParams', 'AText', False, False);
    // SrVarParams(var ACount: Integer; var APoint: TSrPoint; out AText: string)
    Expect('SrVarParams', 'ACount', True, False);
    Expect('SrVarParams', 'APoint', True, False);
    Expect('SrVarParams', 'AText', True, True);
    // TSrShape.MoveBy(const ADelta: TSrPoint; ASteps: Integer)
    Expect('TSrShape.MoveBy', 'ADelta', False, False);
    Expect('TSrShape.MoveBy', 'ASteps', True, False);
    Expect('TSrShape.MoveBy', 'LSrTotal', True, False);
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   What the register numbers of the register form mean, derived from the
///   calling convention instead of a table: a parameter that is still in a
///   parameter register is in the one its position gives it. Win32 passes
///   in EAX, EDX, ECX, so the numbers 0, 1, 2 are EAX, EDX, ECX; Win64
///   passes in RCX, RDX, R8, R9 -- numbered 1, 2, 8, 9 as the processor
///   does -- or in XMM0..XMM3, numbered 16..19. Counted over every routine
///   of the file whose parameters are all declared in registers, with the
///   position counted here in the order of the declaration.
///
///   On Win64 the order of the records is one short for the parameters
///   behind a hidden one -- the result pointer, whose record stands
///   behind theirs, and the parent frame of a nested routine, which has
///   none; that is the share missing to 100 %.
///   The scanner lays the list out with both (DPT.Rsm.Format.md §4.2
///   "Win64: the record names the argument slot"), without looking at
///   the register: of the parameters in a parameter register further on
///   than their order, RegParamIdx names that register for all but a
///   few. Those the routine moved there itself -- Self and AItem of
///   TInstHashMap.FreeInstItem in R8 and R9, a routine that calls
///   AtomicCmpExchange128 --, which is why a register says nothing
///   about the position.
/// </summary>
procedure TRsmSubRecordTests.DoTestDeclaredRegisterFollowsPosition(AUse64Bit: Boolean);
const
  Win32ParamRegs: array[0..2] of Byte = (0, 1, 2);
  Win64ParamRegs: array[0..3] of Byte = (1, 2, 8, 9);
  Win64FirstXmm = 16;
  // More than the file has: parameters the routine moved to a parameter
  // register further on than their position.
  MostMoved = 12;

  /// Position the register number stands for, or -1 when it is not a
  /// parameter register.
  function PositionOfRegister(ARegister: Byte): Integer;
  begin
    Result := -1;
    if AUse64Bit then
    begin
      for var R := 0 to High(Win64ParamRegs) do
        if ARegister = Win64ParamRegs[R] then
          Exit(R);
      if (ARegister >= Win64FirstXmm) and (ARegister <= Win64FirstXmm + High(Win64ParamRegs)) then
        Result := ARegister - Win64FirstXmm;
    end
    else
      for var R := 0 to High(Win32ParamRegs) do
        if ARegister = Win32ParamRegs[R] then
          Exit(R);
  end;

var
  AllRegister  : Boolean;
  DeclaredPos  : Integer;
  Examples     : String;
  Local        : TRsmLocal;
  Matching     : Integer;
  MinShare     : Integer;
  Position     : Integer;
  Proc         : TRsmProc;
  Reader       : TRsmReader;
  ScanExamples : String;
  ScanMatching : Integer;
  ScanTotal    : Integer;
  Total        : Integer;
  XmmTotal     : Integer;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Total := 0;
    Matching := 0;
    XmmTotal := 0;
    ScanTotal := 0;
    ScanMatching := 0;
    Examples := '';
    ScanExamples := '';
    for var P := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      if Proc.Locals = nil then Continue;
      // Only routines whose parameters all have the register form: a
      // parameter on the stack, or one without a location, would shift
      // the positions behind it.
      AllRegister := True;
      for var L := 0 to Proc.Locals.Count - 1 do
      begin
        Local := Proc.Locals[L];
        if (Local.Kind in [lkRegister, lkStackParam]) and
           ((Local.Form and TRsmLocalForm.IN_REGISTER) = 0) then
          AllRegister := False;
      end;
      if not AllRegister then Continue;
      Position := -1;
      for var L := 0 to Proc.Locals.Count - 1 do
      begin
        Local := Proc.Locals[L];
        if Local.Kind <> lkRegister then Continue;
        Inc(Position);
        // A parameter the optimiser moved to another register says
        // nothing about the numbering.
        DeclaredPos := PositionOfRegister(Local.CpuRegIndex);
        if DeclaredPos < 0 then Continue;
        Inc(Total);
        if AUse64Bit and (Local.CpuRegIndex >= Win64FirstXmm) then
          Inc(XmmTotal);
        if DeclaredPos = Position then
          Inc(Matching)
        else if Length(Examples) < 600 then
          Examples := Examples + Format(' %s.%s(position %d: register %d)',
            [Proc.Name, Local.Name, Position, Local.CpuRegIndex]);
        if AUse64Bit and (DeclaredPos > Position) then
        begin
          // Behind a hidden parameter, which the scanner laid out in
          // front of it.
          Inc(ScanTotal);
          if Local.RegParamIdx = DeclaredPos then
            Inc(ScanMatching)
          else if Length(ScanExamples) < 600 then
            ScanExamples := ScanExamples + Format(' %s.%s(register %d: RegParamIdx %d)',
              [Proc.Name, Local.Name, Local.CpuRegIndex, Local.RegParamIdx]);
        end;
      end;
    end;
    Assert.IsTrue(Total > 2000, Format('only %d parameters in parameter registers', [Total]));
    if AUse64Bit then
      MinShare := 90
    else
      MinShare := 97;
    Assert.IsTrue(Int64(Matching) * 100 >= Int64(Total) * MinShare,
      Format('%d of %d parameters in a parameter register are in the one of their position; others:%s',
        [Matching, Total, Examples]));
    if AUse64Bit then
    begin
      Assert.IsTrue(XmmTotal > 100, Format('only %d parameters in XMM0..XMM3', [XmmTotal]));
      Assert.IsTrue(ScanTotal > 100,
        Format('fixture: only %d parameters behind a hidden parameter', [ScanTotal]));
      Assert.IsTrue(ScanTotal - ScanMatching <= MostMoved,
        Format('%d of %d parameters in a parameter register further on have another RegParamIdx:%s',
          [ScanTotal - ScanMatching, ScanTotal, ScanExamples]));
    end;
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Live: SrLeaf calls nothing, so the optimiser keeps its two locals in
///   scratch registers -- on Win32 EDX and ECX, the two numbers the earlier
///   register table had the wrong way round. Whatever registers the
///   compiler chose, each local must show the value the routine computed.
///   Fixture precondition: at least one of the two has a register number
///   other than 0 and outside the callee-saved ones the older tests cover.
/// </summary>
procedure TRsmSubRecordTests.DoTestScratchRegisterLocalsLive(AUse64Bit: Boolean);
var
  A, B    : TRsmLocal;
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
  ProcIdx : Integer;
  Reader  : TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    A := FindScannedLocal(Reader, 'SrLeaf', 'LSrLeafA', ProcIdx);
    B := FindScannedLocal(Reader, 'SrLeaf', 'LSrLeafB', ProcIdx);
  finally
    Reader.Free;
  end;
  Assert.AreEqual(Ord(lkRegisterResident), Ord(A.Kind), 'fixture: LSrLeafA is not kept in a register');
  Assert.AreEqual(Ord(lkRegisterResident), Ord(B.Kind), 'fixture: LSrLeafB is not kept in a register');
  if not AUse64Bit then
    Assert.IsTrue((A.CpuRegIndex in [1, 2]) or (B.CpuRegIndex in [1, 2]),
      Format('fixture: neither local of SrLeaf is in EDX / ECX (registers %d and %d)',
        [A.CpuRegIndex, B.CpuRegIndex]));

  Debugger := StartSession(AUse64Bit, ['leaf']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'leaf');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.AreEqual(OptSeed * 3, LiveInt(FindLiveLocal(Locals, 'LSrLeafA')),
      Format('LSrLeafA (register %d)', [A.CpuRegIndex]));
    Assert.AreEqual(OptSeed * 3 + OptSeed * 5, LiveInt(FindLiveLocal(Locals, 'LSrLeafB')),
      Format('LSrLeafB (register %d)', [B.CpuRegIndex]));
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: evaluate on unit-level variables of the fixture unit, without a
///   type argument. Their type numbers count through that unit's imports
///   (string and the alias TSrCount stand behind 200 others, so the number
///   is two bytes long), not through the program's: the formatter must
///   follow the type's name. GSrSmall is a ShortInt, so its value also
///   needs the width and the sign of the named type.
/// </summary>
procedure TRsmSubRecordTests.DoTestUnitLevelVariablesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;

  function Evaluate(const AName: String): String;
  var
    EvalHint : String;
    EvalType : String;
    EvalValue: String;
  begin
    EvalType := '';
    Assert.IsTrue(Debugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint),
      Format('evaluate %s failed: %s', [AName, EvalHint]));
    Result := EvalValue;
  end;

var
  Reader  : TRsmReader;
  TypeIdx : UInt32;
  TypeName: String;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Assert.AreEqual(Ord(tioImported), Ord(Reader.ResolveGlobalTypeIndex('GSrCount', TypeIdx, TypeName)),
      Format('GSrCount: type number $%x is not an imported type', [TypeIdx]));
    Assert.AreEqual('Integer', TypeName, 'type of GSrCount (TSrCount = type Integer)');
    Assert.IsTrue(TypeIdx > $FF, Format('fixture: the type number of GSrCount ($%x) is one byte long', [TypeIdx]));
    Assert.AreEqual(Ord(tioImported), Ord(Reader.ResolveGlobalTypeIndex('GSrText', TypeIdx, TypeName)),
      Format('GSrText: type number $%x is not an imported type', [TypeIdx]));
    Assert.IsTrue(SameText(TypeName, 'string') or SameText(TypeName, 'UnicodeString'),
      'type of GSrText: ' + TypeName);
    Assert.AreEqual(Ord(tioImported), Ord(Reader.ResolveGlobalTypeIndex('GSrSmall', TypeIdx, TypeName)),
      Format('GSrSmall: type number $%x is not an imported type', [TypeIdx]));
    Assert.AreEqual('ShortInt', TypeName, 'type of GSrSmall');
    Assert.AreEqual(Ord(tioUnitOwn), Ord(Reader.ResolveGlobalTypeIndex('GSrOrigin', TypeIdx, TypeName)),
      Format('GSrOrigin: type number $%x is not a type of the unit itself', [TypeIdx]));
  finally
    Reader.Free;
  end;

  Debugger := StartSession(AUse64Bit, ['optimized']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'optimized');
    Assert.AreEqual('4711', Evaluate('GSrCount').Split([' '])[0], 'evaluate GSrCount');
    Assert.AreEqual('unit text', Evaluate('GSrText'), 'evaluate GSrText');
    Assert.AreEqual('-5', Evaluate('GSrSmall').Split([' '])[0], 'evaluate GSrSmall');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: the "var"-block locals of TSrShape.MoveBy have types of the unit
///   itself and of an alias behind 200 others, so their type numbers are
///   two bytes wide. Their values must be the ones the routine computed:
///   the origin (10, 20) moved by (3, 4) five times.
/// </summary>
procedure TRsmSubRecordTests.DoTestLocalsOfTwoByteTypesLive(AUse64Bit: Boolean);
var
  Debugger : TDebugger;
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
  Local    : TLocalVar;
  Locals   : TArray<TLocalVar>;
begin
  Debugger := StartSession(AUse64Bit, ['move-by']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'move-by');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);

    Local := FindLiveLocal(Locals, 'LSrFrom');
    Assert.AreEqual(OriginX, LiveInt(Local, 0), Format('LSrFrom.SrX (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual(OriginY, LiveInt(Local, 1), Format('LSrFrom.SrY (bp_offset %d)', [Local.BpOffset]));
    Local := FindLiveLocal(Locals, 'LSrTo');
    Assert.AreEqual(OriginX + DeltaX * MoveSteps, LiveInt(Local, 0),
      Format('LSrTo.SrX (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual(OriginY + DeltaY * MoveSteps, LiveInt(Local, 1),
      Format('LSrTo.SrY (bp_offset %d)', [Local.BpOffset]));
    Local := FindLiveLocal(Locals, 'LSrTotal');
    Assert.AreEqual(OriginX + OriginY + (DeltaX + DeltaY) * MoveSteps, LiveInt(Local),
      Format('LSrTotal (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual('Integer', Local.TypeName, 'type name of LSrTotal');
    Local := FindLiveLocal(Locals, 'ASteps');
    Assert.AreEqual(MoveSteps, LiveInt(Local), 'ASteps');
    Assert.AreEqual('Integer', Local.TypeName, 'type name of ASteps');
    Assert.AreEqual(Ord(tioUnitOwn), Ord(FindLiveLocal(Locals, 'ADelta').TypeOrigin), 'type origin of ADelta');

    EvalType := '';
    Assert.IsTrue(Debugger.EvaluateVariable('LSrTotal', EvalType, EvalValue, EvalHint),
      'evaluate LSrTotal failed: ' + EvalHint);
    Assert.AreEqual(IntToStr(OriginX + OriginY + (DeltaX + DeltaY) * MoveSteps),
      EvalValue.Split([' '])[0], 'evaluate LSrTotal: ' + EvalValue);
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: SrSum(const AItems: array of TSrPoint; AFactor: Integer). The
///   open array takes two register slots, so AFactor is the third register
///   parameter. On Win64 the record of AItems (2-byte type number, home
///   +16) made the scanner count the array's second slot twice, and AFactor
///   was looked up one register too far.
/// </summary>
procedure TRsmSubRecordTests.DoTestParamBehindOpenArrayLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(AUse64Bit, ['open-array']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'open-array');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Local := FindLiveLocal(Locals, 'AFactor');
    Assert.AreEqual(SumFactor, LiveInt(Local), Format('AFactor (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual('Integer', Local.TypeName, 'type name of AFactor');
    // Two items: the delta and the moved origin.
    Local := FindLiveLocal(Locals, 'Result');
    Assert.AreEqual((DeltaX + DeltaY + OriginX + OriginY + (DeltaX + DeltaY) * MoveSteps) * SumFactor,
      LiveInt(Local), Format('Result (bp_offset %d)', [Local.BpOffset]));
    // The hidden high index of the two-element array.
    Assert.AreEqual(1, LiveInt(FindLiveLocal(Locals, '.')), 'hidden high index of AItems');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: SrOptimized(9), compiled with optimisation and without stack
///   frames. The two records are in memory (addressed off ESP on Win32, so
///   their offsets are not negative there); LSrCount, the inline variable
///   LSrInline and the parameter are in registers, on Win64 in callee-saved
///   ones the debugger used not to read.
/// </summary>
procedure TRsmSubRecordTests.DoTestOptimizedRoutineLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(AUse64Bit, ['optimized']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'optimized');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);

    Local := FindLiveLocal(Locals, 'LSrBoxA');
    Assert.AreEqual(OptSeed * 3, LiveInt(Local, 0), Format('LSrBoxA.SrX (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual(OptSeed * 5, LiveInt(Local, 1), Format('LSrBoxA.SrY (bp_offset %d)', [Local.BpOffset]));
    Local := FindLiveLocal(Locals, 'LSrBoxB');
    Assert.AreEqual(OptSeed * 7, LiveInt(Local, 0), Format('LSrBoxB.SrX (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual(OptSeed * 11, LiveInt(Local, 1), Format('LSrBoxB.SrY (bp_offset %d)', [Local.BpOffset]));

    Assert.AreEqual('Integer', FindLiveLocal(Locals, 'ASeed').TypeName, 'type name of ASeed');
    Assert.AreEqual('Integer', FindLiveLocal(Locals, 'LSrCount').TypeName, 'type name of LSrCount');
    Assert.AreEqual('Integer', FindLiveLocal(Locals, 'LSrInline').TypeName, 'type name of LSrInline');

    Assert.AreEqual(OptSeed, LiveInt(FindLiveLocal(Locals, 'ASeed')), 'ASeed');
    Assert.AreEqual(OptSeed * 13, LiveInt(FindLiveLocal(Locals, 'LSrCount')), 'LSrCount');
    Assert.AreEqual(OptSeed * 17, LiveInt(FindLiveLocal(Locals, 'LSrInline')), 'LSrInline');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: const value parameters (form $62 / $22) and var / out
///   parameters ($22 records) come back from get_locals with their type
///   names; the const values are the ones passed, (7, 2.5, 'seven'). The
///   Double is passed on the stack on Win32; on Win64 it arrives in XMM1
///   and is read from the home slot its record names.
/// </summary>
procedure TRsmSubRecordTests.DoTestConstAndVarParamsLive(AUse64Bit: Boolean);
var
  Debugger : TDebugger;
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
  Local    : TLocalVar;
  Locals   : TArray<TLocalVar>;
begin
  Debugger := StartSession(AUse64Bit, ['const-params', 'var-params']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'const-params');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Local := FindLiveLocal(Locals, 'ACount');
    Assert.AreEqual(ConstCount, LiveInt(Local), 'ACount');
    Assert.AreEqual('Integer', Local.TypeName, 'type name of const ACount');
    Local := FindLiveLocal(Locals, 'ARatio');
    Assert.AreEqual('Double', Local.TypeName, 'type name of const ARatio');
    Assert.IsTrue(Length(Local.RawBytes) >= SizeOf(Double), 'ARatio has no value bytes');
    Assert.AreEqual(Double(ConstRatio), PDouble(@Local.RawBytes[0])^, 1E-9,
      Format('ARatio (bp_offset %d)', [Local.BpOffset]));
    Local := FindLiveLocal(Locals, 'AText');
    Assert.IsTrue(SameText(Local.TypeName, 'string') or SameText(Local.TypeName, 'UnicodeString'),
      'type name of const AText: ' + Local.TypeName);
    EvalType := '';
    Assert.IsTrue(Debugger.EvaluateVariable('AText', EvalType, EvalValue, EvalHint),
      'evaluate AText failed: ' + EvalHint);
    Assert.AreEqual('seven', EvalValue, 'evaluate AText');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'var-params');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.AreEqual('Integer', FindLiveLocal(Locals, 'ACount').TypeName, 'type name of var ACount');
    Assert.AreEqual(Ord(tioUnitOwn), Ord(FindLiveLocal(Locals, 'APoint').TypeOrigin),
      'type origin of var APoint');
    Local := FindLiveLocal(Locals, 'AText');
    Assert.IsTrue(SameText(Local.TypeName, 'string') or SameText(Local.TypeName, 'UnicodeString'),
      'type name of out AText: ' + Local.TypeName);
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: parameters that stand behind a hidden parameter. A string result
///   is returned through a hidden pointer, a nested routine receives its
///   parent's frame; Win64 passes either in a parameter register in front
///   of the declared parameters (behind Self in a method), so those arrive
///   one register later than their position in the declaration says. The
///   record names the home slot, which is where the parameter really is.
///   Win32 passes the hidden ones last or on the stack, so nothing shifts
///   there.
/// </summary>
procedure TRsmSubRecordTests.DoTestParamsBehindHiddenParameterLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(AUse64Bit, ['hidden-result', 'method-result', 'nested', 'opt-result']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'hidden-result');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Local := FindLiveLocal(Locals, 'ACount');
    Assert.AreEqual(LabelCount, LiveInt(Local), Format('SrLabel.ACount (bp_offset %d)', [Local.BpOffset]));
    Local := FindLiveLocal(Locals, 'AScale');
    Assert.AreEqual(LabelScale, LiveInt(Local), Format('SrLabel.AScale (bp_offset %d)', [Local.BpOffset]));

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'method-result');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Local := FindLiveLocal(Locals, 'AScale');
    Assert.AreEqual(MethodScale, LiveInt(Local),
      Format('TSrShape.LabelOf.AScale (bp_offset %d)', [Local.BpOffset]));

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'nested');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Local := FindLiveLocal(Locals, 'AStep');
    Assert.AreEqual(NestedStep, LiveInt(Local), Format('SrInner.AStep (bp_offset %d)', [Local.BpOffset]));

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'opt-result');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Local := FindLiveLocal(Locals, 'ASeed');
    Assert.AreEqual(OptSeed, LiveInt(Local), Format('SrOptLabel.ASeed (bp_offset %d)', [Local.BpOffset]));
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The four bytes a record has in front of its type when the form has
///   bit $80 are the link token of the variable: the token other units
///   name it by in their import segments ($67 entry, DPT.Rsm.Format.md
///   §4.17). Compared for every unit-level variable of the file that some
///   unit imports. The import entries are collected from the bytes
///   ("67 NL Name token"), because the reader's segment list ends at the
///   first entry of a kind it does not know (§6.56). An entry without a
///   token (0) says nothing and is left out, and so is a name that occurs
///   with two different tokens (two units declaring a variable of that
///   name, both imported). The records come from the list of variables
///   with static storage, which keeps every unit's record of a name: of
///   two units that declare a variable of one name, only one may be
///   imported (GTiPicked of DebugTarget.TypeIndex.Other and of
///   DebugTarget.TypeIndex.Third), and then one of the records must carry
///   the token.
/// </summary>
procedure TRsmSubRecordTests.DoTestExtraBytesAreTheLinkToken(AUse64Bit: Boolean);
const
  FormHasExtra    = $80;
  ImportSymbolTag = $67;
  MaxNameLen      = 64;

  function IsNameChar(AByte: Byte): Boolean;
  begin
    Result := AnsiChar(AByte) in ['A'..'Z', 'a'..'z', '0'..'9', '_', '@', '$', '.'];
  end;

var
  Ambiguous: IKeyValue<String, Boolean>;
  Carried  : IKeyValue<String, Boolean>;
  Compared : Integer;
  Equal    : Integer;
  Examples : String;
  Hit      : Boolean;
  IsName   : Boolean;
  Key      : String;
  Known    : UInt32;
  NameLen  : Integer;
  P        : NativeInt;
  Pair     : TPair<String, Boolean>;
  Reader   : TRsmReader;
  Reading  : TSubRecordReading;
  Sc       : TRsmScanner;
  Token    : UInt32;
  Tokens   : IKeyValue<String, UInt32>;
  UnitVar  : TRsmUnitVariable;
  WithExtra: Integer;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Sc := Reader.Scanner;
    Tokens := Collections.NewPlainKeyValue<String, UInt32>;
    Ambiguous := Collections.NewPlainKeyValue<String, Boolean>;
    Carried := Collections.NewPlainKeyValue<String, Boolean>;
    P := 0;
    while P + 2 + MaxNameLen + 4 < Sc.Sz do
    begin
      NameLen := Sc.ByteAt(P + 1);
      if (Sc.ByteAt(P) = ImportSymbolTag) and (NameLen >= 2) and (NameLen <= MaxNameLen) then
      begin
        IsName := True;
        for var K := 0 to NameLen - 1 do
          if not IsNameChar(Sc.ByteAt(P + 2 + K)) then
          begin
            IsName := False;
            Break;
          end;
        Token := Sc.DwordAt(P + 2 + NameLen);
        if IsName and (Token <> 0) then
        begin
          SetLength(Key, NameLen);
          for var K := 0 to NameLen - 1 do
            Key[K + 1] := Char(Sc.ByteAt(P + 2 + K));
          Key := LowerCase(Key);
          if Tokens.TryGetValue(Key, Known) and (Known <> Token) then
            Ambiguous[Key] := True;
          Tokens[Key] := Token;
        end;
      end;
      Inc(P);
    end;

    WithExtra := 0;
    Compared := 0;
    Equal := 0;
    Examples := '';
    for var I := 0 to Sc.UnitVariables.Count - 1 do
    begin
      UnitVar := Sc.UnitVariables[I];
      if not ReadSubRecordAt(Sc, NativeInt(UnitVar.RecordPos), Reading) then Continue;
      if (Reading.Form and FormHasExtra) = 0 then Continue;
      Inc(WithExtra);
      Key := LowerCase(UnitVar.Name);
      if Ambiguous.ContainsKey(Key) or not Tokens.TryGetValue(Key, Known) then Continue;
      if not Carried.TryGetValue(Key, Hit) then
        Hit := False;
      Carried[Key] := Hit or (Known = Reading.Extra);
    end;
    for Pair in Carried do
    begin
      Inc(Compared);
      if Pair.Value then
        Inc(Equal)
      else if Length(Examples) < 600 then
        Examples := Examples + Format(' %s(import $%.8x)', [Pair.Key, Tokens[Pair.Key]]);
    end;
    Assert.IsTrue(Compared > 20,
      Format('only %d imported names among %d variables with a token', [Compared, WithExtra]));
    Assert.AreEqual(Compared, Equal,
      Format('%d of %d imported variable names have no record that carries the token of the import entry:%s',
        [Compared - Equal, Compared, Examples]));
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   A parameter whose type is declared under another name of it (AChars:
///   MarshaledAString, of RsChars in DebugTarget.Results): its record is
///   followed by an attribute record -- $9C, an item $17 that names the
///   declared type, $FF -- and the record of the next parameter stands
///   right behind that. The walker reads the attribute record there and
///   nowhere else: not at the record of the parameter itself.
/// </summary>
procedure TRsmSubRecordTests.DoTestAttributeRecordBehindAParameter(AUse64Bit: Boolean);
const
  AttributeRecordTag = $9C;
  DeclaredTypeItem   = $17;
  AttributeRecordEnd = $FF;
var
  Chars  : TRsmLocal;
  EndPos : NativeInt;
  ProcIdx: Integer;
  Reader : TRsmReader;
  Reading: TSubRecordReading;
  Seed   : TRsmLocal;
  Walker : TRsmTypeDefWalker;
begin
  Reader := TRsmReader.Create;
  Walker := TRsmTypeDefWalker.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Walker.Init(Reader.Scanner.Buf, Reader.Scanner.Sz);
    Chars := FindScannedLocal(Reader, 'RsChars', 'AChars', ProcIdx);
    Seed := FindScannedLocal(Reader, 'RsChars', 'ASeed', ProcIdx);
    Assert.IsTrue(ReadSubRecordAt(Reader.Scanner, NativeInt(Chars.StreamOffset), Reading), 'record of AChars');
    Assert.AreEqual<Byte>(AttributeRecordTag, Reader.Scanner.ByteAt(Reading.EndPos), 'byte behind the record');
    Assert.AreEqual<Byte>(DeclaredTypeItem, Reader.Scanner.ByteAt(Reading.EndPos + 1), 'first item');
    Assert.IsTrue(Walker.ReadTrailer(Reading.EndPos, EndPos), 'the attribute record is read');
    Assert.AreEqual<Byte>(AttributeRecordEnd, Reader.Scanner.ByteAt(EndPos - 1), 'last byte of the attribute record');
    Assert.AreEqual(NativeInt(Seed.StreamOffset), EndPos, 'the record of ASeed stands behind the attribute record');
    // No attribute record at the record of the parameter.
    Assert.IsFalse(Walker.ReadTrailer(NativeInt(Chars.StreamOffset), EndPos), 'a parameter record is no attribute record');
    Assert.AreEqual(NativeInt(Chars.StreamOffset), EndPos, 'position where nothing was read');
  finally
    Walker.Free;
    Reader.Free;
  end;
end;

procedure TRsmSubRecordTests.TestAttributeRecordBehindAParameter32;
begin
  DoTestAttributeRecordBehindAParameter(False);
end;

/// <summary>
///   An attribute record with an item the grammar does not have is not
///   read, and the position stays at its first byte: the scanner then
///   walks it byte by byte as it walks everything it does not know. The
///   bytes are those behind the parameter of _errno in Winapi.Dwmapi of
///   TFW.rsm (item $13, DPT.Rsm.Format.md §6.73); no fixture routine has
///   such an item. The same walker reads the record with the item $17
///   that stands behind AChars of RsChars.
/// </summary>
procedure TRsmSubRecordTests.TestAttributeRecordWithUnknownItem;
const
  UnknownItem: array[0..9] of Byte = ($9C, $13, $4D, $02, $08, $08, $00, $00, $00, $FF);
  KnownItem  : array[0..6] of Byte = ($9C, $17, $D8, $02, $52, $00, $FF);
  // Bytes behind the record: the walker reads nothing in the last bytes
  // of its buffer.
  BytesBehind = 32;
var
  Buf   : TBytes;
  EndPos: NativeInt;
  Walker: TRsmTypeDefWalker;
begin
  Walker := TRsmTypeDefWalker.Create;
  try
    SetLength(Buf, Length(UnknownItem) + BytesBehind);
    Move(UnknownItem[0], Buf[0], Length(UnknownItem));
    Walker.Init(@Buf[0], Length(Buf));
    Assert.IsFalse(Walker.ReadTrailer(0, EndPos), 'an item $13 is not in the grammar');
    Assert.AreEqual(NativeInt(0), EndPos, 'position behind a record that was not read');

    Buf := nil;
    SetLength(Buf, Length(KnownItem) + BytesBehind);
    Move(KnownItem[0], Buf[0], Length(KnownItem));
    Walker.Init(@Buf[0], Length(Buf));
    Assert.IsTrue(Walker.ReadTrailer(0, EndPos), 'the item $17');
    Assert.AreEqual(NativeInt(Length(KnownItem)), EndPos, 'position behind the record with the item $17');
  finally
    Walker.Free;
  end;
end;

procedure TRsmSubRecordTests.TestEveryLocalMatchesItsRecord32;
begin
  DoTestEveryLocalMatchesItsRecord(False);
end;

procedure TRsmSubRecordTests.TestFixtureTypeNumbers32;
begin
  DoTestFixtureTypeNumbers(False);
end;

procedure TRsmSubRecordTests.TestFixtureLocations32;
begin
  DoTestFixtureLocations(False);
end;

procedure TRsmSubRecordTests.TestUnitLevelVariableAddresses32;
begin
  DoTestUnitLevelVariableAddresses(False);
end;

procedure TRsmSubRecordTests.TestLocalsOfTwoByteTypesLive32;
begin
  DoTestLocalsOfTwoByteTypesLive(False);
end;

procedure TRsmSubRecordTests.TestParamBehindOpenArrayLive32;
begin
  DoTestParamBehindOpenArrayLive(False);
end;

procedure TRsmSubRecordTests.TestOptimizedRoutineLive32;
begin
  DoTestOptimizedRoutineLive(False);
end;

procedure TRsmSubRecordTests.TestConstAndVarParamsLive32;
begin
  DoTestConstAndVarParamsLive(False);
end;

procedure TRsmSubRecordTests.TestParamFormBits32;
begin
  DoTestParamFormBits(False);
end;

procedure TRsmSubRecordTests.TestDeclaredRegisterFollowsPosition32;
begin
  DoTestDeclaredRegisterFollowsPosition(False);
end;

procedure TRsmSubRecordTests.TestScratchRegisterLocalsLive32;
begin
  DoTestScratchRegisterLocalsLive(False);
end;

procedure TRsmSubRecordTests.TestUnitLevelVariablesLive32;
begin
  DoTestUnitLevelVariablesLive(False);
end;

procedure TRsmSubRecordTests.TestParamsBehindHiddenParameterLive32;
begin
  DoTestParamsBehindHiddenParameterLive(False);
end;

procedure TRsmSubRecordTests.TestExtraBytesAreTheLinkToken32;
begin
  DoTestExtraBytesAreTheLinkToken(False);
end;

{$IFDEF CPUX64}
procedure TRsmSubRecordTests.TestAttributeRecordBehindAParameter64;
begin
  DoTestAttributeRecordBehindAParameter(True);
end;

procedure TRsmSubRecordTests.TestEveryLocalMatchesItsRecord64;
begin
  DoTestEveryLocalMatchesItsRecord(True);
end;

procedure TRsmSubRecordTests.TestFixtureTypeNumbers64;
begin
  DoTestFixtureTypeNumbers(True);
end;

procedure TRsmSubRecordTests.TestFixtureLocations64;
begin
  DoTestFixtureLocations(True);
end;

procedure TRsmSubRecordTests.TestUnitLevelVariableAddresses64;
begin
  DoTestUnitLevelVariableAddresses(True);
end;

procedure TRsmSubRecordTests.TestLocalsOfTwoByteTypesLive64;
begin
  DoTestLocalsOfTwoByteTypesLive(True);
end;

procedure TRsmSubRecordTests.TestParamBehindOpenArrayLive64;
begin
  DoTestParamBehindOpenArrayLive(True);
end;

procedure TRsmSubRecordTests.TestOptimizedRoutineLive64;
begin
  DoTestOptimizedRoutineLive(True);
end;

procedure TRsmSubRecordTests.TestConstAndVarParamsLive64;
begin
  DoTestConstAndVarParamsLive(True);
end;

procedure TRsmSubRecordTests.TestParamFormBits64;
begin
  DoTestParamFormBits(True);
end;

procedure TRsmSubRecordTests.TestDeclaredRegisterFollowsPosition64;
begin
  DoTestDeclaredRegisterFollowsPosition(True);
end;

procedure TRsmSubRecordTests.TestScratchRegisterLocalsLive64;
begin
  DoTestScratchRegisterLocalsLive(True);
end;

procedure TRsmSubRecordTests.TestUnitLevelVariablesLive64;
begin
  DoTestUnitLevelVariablesLive(True);
end;

procedure TRsmSubRecordTests.TestParamsBehindHiddenParameterLive64;
begin
  DoTestParamsBehindHiddenParameterLive(True);
end;

procedure TRsmSubRecordTests.TestExtraBytesAreTheLinkToken64;
begin
  DoTestExtraBytesAreTheLinkToken(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmSubRecordTests);

end.
