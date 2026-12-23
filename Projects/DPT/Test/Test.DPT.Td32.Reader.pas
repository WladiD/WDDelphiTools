// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Td32.Reader;

// Head-to-head: the TD32 reader (TTd32Reader, parsing the embedded
// FB09/FB0A CodeView stream in DebugTarget.exe) and the RSM reader
// (TRsmReader, parsing the <exe>.rsm sidecar) both resolve the nested
// record-member -> sub-record-TYPE edge, also where the sub-record type
// is declared in another unit. The RSM reader was long held unable to do
// that; it follows the type number of the field's $2C record through the
// import list of the record's unit (DPT.Rsm.Format.md §4.9).
//
// The edge under test, for each parent.field:
//   FindClassMember(parent, field, M) -> M.TypeIdx
//   FindStructByTypeIdx(M.TypeIdx)    -> Idx
//   Classes[Idx].Name                 = expected sub-record name
//
// Cases:
//   * SAME-UNIT:   TWithHeader.WhdrHeader -> TWhdrHeader
//   * CROSS-UNIT:  TXAdresse.Anschrift    -> TXAnschrift
//                  TComplexRec.CxR1       -> TCxRec1

interface

uses

  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Td32.Reader;

type

  /// <summary>
  ///   Result of CompareFieldStructTypes. A field is compared when the TD32
  ///   reader types it with a class or record and the names of both structs
  ///   are unique in the TD32 information.
  /// </summary>
  TFieldTypeCensus = record
    /// Fields compared.
    Edges      : Integer;
    /// The .rsm reader names the same struct.
    Agree      : Integer;
    /// The .rsm reader names another struct.
    Wrong      : Integer;
    /// The .rsm reader lists the member without a struct type.
    Untyped    : Integer;
    /// The .rsm reader has the struct, but not the member.
    Absent     : Integer;
    /// The .rsm reader does not have the struct.
    ClassAbsent: Integer;
    /// Left out for a name that is not unique.
    Skipped    : Integer;
    /// The first fields counted under Wrong, Untyped and ClassAbsent.
    Examples       : String;
    UntypedExamples: String;
    AbsentExamples : String;
    /// The layout: structs of a unique name both readers list, and the
    /// fields TD32 lists for them, of whatever type.
    LayoutStructs : Integer;
    LayoutFields  : Integer;
    /// The .rsm reader lists the field at the same offset.
    LayoutAgree   : Integer;
    /// The .rsm reader lists a field of the name at another offset.
    LayoutMoved   : Integer;
    /// The .rsm reader does not list the field for the struct.
    LayoutMissing : Integer;
    /// Fields the .rsm reader lists for these structs and TD32 does not.
    LayoutExtra   : Integer;
    /// The first fields counted under LayoutMoved, LayoutMissing and
    /// LayoutExtra.
    LayoutExamples: String;
    function Summary: String;
    function LayoutSummary: String;
  end;

  [TestFixture]
  TTd32VsRsmCrossUnitEdgeTests = class
  private
    function ResolveTargetPath(const AExeName: String; AUse64Bit: Boolean): String;
  public
    [Test]
    procedure Td32AndRsmResolveCrossUnitMemberTypeEdge;
    [Test]
    procedure Td32StandaloneTdsResolvesSameMemberTypeEdges;
    [Test]
    procedure RsmFieldStructTypesAgreeWithTd32OnTheFixture;
  end;

function CompareFieldStructTypes(ARsm: TRsmReader; ATd32: TTd32Reader;
  AMaxExamples: Integer = 8): TFieldTypeCensus;

implementation

uses

  mormot.core.collections,

  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes;

const
  // Floor of RsmFieldStructTypesAgreeWithTd32OnTheFixture: the Win32
  // fixture has a little over 400 fields that TD32 types with a class or
  // record whose name is unique in the file.
  FixtureEdgesFloor = 350;
  // Floor of the layout comparison of the same test: the Win32 fixture
  // has over 6,000 fields in structs whose name is unique in the file.
  FixtureLayoutFieldsFloor = 5000;

function TFieldTypeCensus.Summary: String;
begin
  Result := Format('fields with a struct type by TD32 (unique names): %d; the .rsm reader agrees on %d, ' +
    'names another struct for %d, leaves %d untyped, lacks the member for %d and the struct for %d ' +
    '(%d more skipped for a non-unique name)',
    [Edges, Agree, Wrong, Untyped, Absent, ClassAbsent, Skipped]);
end;

function TFieldTypeCensus.LayoutSummary: String;
begin
  Result := Format('fields of %d structs by TD32 (unique names): %d; the .rsm reader lists %d at the same offset, ' +
    '%d at another, %d not at all, and %d that TD32 does not list',
    [LayoutStructs, LayoutFields, LayoutAgree, LayoutMoved, LayoutMissing, LayoutExtra]);
end;

/// <summary>
///   Compares the two readers on every field the TD32 information types
///   with a class or record: does the .rsm reader name the same struct for
///   it? And on the layout of every struct both list: does the .rsm
///   reader list the fields TD32 lists, at the same offsets, and no
///   other? Both list the fields a type declares itself.
///   <para>The structs are matched by name. TD32 names a nested type
///   <c>Outer@Inner</c>, a type of a precompiled unit <c>@Unit@Type</c>
///   and a generic instance <c>%Name__N$args%</c> (with C++-mangled type
///   arguments); the .rsm reader has <c>Outer.Inner</c>, <c>Type</c> and
///   <c>Name&lt;Unit.Arg1,Unit.Arg2&gt;</c>. Both sides are normalised to
///   dot-separated components whose generic arguments carry unqualified
///   canonical type names. Only structs whose key occurs once in the TD32
///   information are compared: the .rsm reader keeps one struct per name,
///   so it cannot be asked for one of several.</para>
/// </summary>
function CompareFieldStructTypes(ARsm: TRsmReader; ATd32: TTd32Reader;
  AMaxExamples: Integer): TFieldTypeCensus;
var
  CanonRsm  : TArray<String>;
  Cls       : TTd32ClassInfo;
  ClsParts  : TArray<String>;
  Existing  : Integer;
  I         : Integer;
  Key       : String;
  LeafCount : IKeyValue<String, Integer>;
  M         : Integer;
  Member    : TRsmClassMember;
  OwnerIdx  : Integer;
  RsmByCanon: IKeyValue<String, Integer>;
  RsmByType : IKeyValue<UInt32, Integer>;
  RsmIdx    : Integer;
  Seen      : Integer;
  TargetIdx : Integer;
  TargetName: String;
  TdParts   : TArray<TArray<String>>;
  TdsByType : IKeyValue<UInt32, Integer>;

  function NormalizeLeafTypeName(const AName: String): String;
  begin
    Result := LowerCase(AName);
    if Result = 'unicodestring' then
      Result := 'string'
    else if Result = 'char' then
      Result := 'widechar'
    else if Result = 'longint' then
      Result := 'integer'
    else if Result = 'longword' then
      Result := 'cardinal'
    else if Result = 'tguid' then
      Result := '_guid';
  end;

  function DemangleTd32Parts(const ATd32Name: String): TArray<String>; forward;

  function ParseTd32Arg(const AStr: String; var APos: Integer): String;
  var
    FirstGen: Integer;
    K, Len  : Integer;
    Ptrs    : Integer;
    Sub     : String;
    SubParts: TArray<String>;
    Two     : String;
  begin
    Ptrs := 0;
    // A method pointer (procedure of object) is written "ynpqqr...".
    if Copy(AStr, APos, 2) = 'yn' then
      Inc(APos, 2);
    while (APos <= Length(AStr)) and CharInSet(AStr[APos], ['p', 'x', 'r']) do
    begin
      if AStr[APos] = 'p' then
        Inc(Ptrs);
      Inc(APos);
    end;
    if APos > Length(AStr) then
      Exit('?');
    if (Copy(AStr, APos, 2) = 'qq') or (Copy(AStr, APos, 2) = 'qr') then
    begin
      while (APos <= Length(AStr)) and (AStr[APos] <> '%') do
        Inc(APos);
      Exit('<proc>');
    end;
    if CharInSet(AStr[APos], ['0'..'9']) then
    begin
      Len := 0;
      while (APos <= Length(AStr)) and CharInSet(AStr[APos], ['0'..'9']) do
      begin
        Len := Len * 10 + (Ord(AStr[APos]) - Ord('0'));
        Inc(APos);
      end;
      Sub := Copy(AStr, APos, Len);
      Inc(APos, Len);
      SubParts := DemangleTd32Parts(Sub);
      if Length(SubParts) = 0 then
        Exit(NormalizeLeafTypeName(Sub));
      if (Ptrs > 0) and (SubParts[High(SubParts)] = 'tmetaclass') then
        Exit('tmetaclass');
      FirstGen := -1;
      for K := 0 to High(SubParts) do
        if Pos('<', SubParts[K]) > 0 then
        begin
          FirstGen := K;
          Break;
        end;
      if FirstGen >= 0 then
        Exit(String.Join('.', SubParts, FirstGen, Length(SubParts) - FirstGen));
      Exit(NormalizeLeafTypeName(SubParts[High(SubParts)]));
    end;
    Two := Copy(AStr, APos, 2);
    if Two = 'zc' then begin Inc(APos, 2); Exit('shortint'); end;
    if Two = 'uc' then begin Inc(APos, 2); Exit('byte'); end;
    if Two = 'us' then begin Inc(APos, 2); Exit('word'); end;
    if Two = 'ui' then begin Inc(APos, 2); Exit('cardinal'); end;
    if Two = 'uj' then begin Inc(APos, 2); Exit('uint64'); end;
    case AStr[APos] of
      'o': begin Inc(APos); Exit('boolean'); end;
      'c': begin Inc(APos); Exit('ansichar'); end;
      'b': begin Inc(APos); Exit('widechar'); end;
      's': begin Inc(APos); Exit('smallint'); end;
      'i': begin Inc(APos); Exit('integer'); end;
      'j': begin Inc(APos); Exit('int64'); end;
      'f': begin Inc(APos); Exit('single'); end;
      'd': begin Inc(APos); Exit('double'); end;
      'g': begin Inc(APos); Exit('extended'); end;
      'v':
        begin
          Inc(APos);
          if Ptrs > 0 then
            Exit('pointer');
          Exit('void');
        end;
    end;
    Result := '?' + Copy(AStr, APos, MaxInt);
    APos := Length(AStr) + 1;
  end;

  function DemangleTd32Parts(const ATd32Name: String): TArray<String>;
  var
    ArgCount : Integer;
    Args     : TArray<String>;
    Base     : String;
    CntStr   : String;
    Cur      : String;
    DollarPos: Integer;
    EndPos   : Integer;
    Head     : String;
    J, K, U  : Integer;
    NumStr   : String;
  begin
    Result := nil;
    Cur := '';
    J := 1;
    while J <= Length(ATd32Name) do
    begin
      if ATd32Name[J] = '@' then
      begin
        if Cur <> '' then
        begin
          Result := Result + [NormalizeLeafTypeName(Cur)];
          Cur := '';
        end;
        Inc(J);
      end
      else if ATd32Name[J] = '%' then
      begin
        DollarPos := Pos('$', ATd32Name, J + 1);
        if DollarPos = 0 then
        begin
          Cur := Cur + ATd32Name[J];
          Inc(J);
          Continue;
        end;
        Head := Copy(ATd32Name, J + 1, DollarPos - J - 1);
        if Head = 'DelphiInterface' then
        begin
          K := DollarPos + 1;
          Base := ParseTd32Arg(ATd32Name, K);
          if (K <= Length(ATd32Name)) and (ATd32Name[K] = '%') then
          begin
            Cur := Cur + Base;
            J := K + 1;
            Continue;
          end;
        end
        else if Head = 'DynamicArray' then
        begin
          K := DollarPos + 1;
          Base := ParseTd32Arg(ATd32Name, K);
          if (K <= Length(ATd32Name)) and (ATd32Name[K] = '%') then
          begin
            Cur := Cur + 'tarray<' + Base + '>';
            J := K + 1;
            Continue;
          end;
        end
        else if (Head = 'SmallString') and (Copy(ATd32Name, DollarPos + 1, 4) = 'uc$i') then
        begin
          K := DollarPos + 5;
          NumStr := '';
          while (K <= Length(ATd32Name)) and CharInSet(ATd32Name[K], ['0'..'9']) do
          begin
            NumStr := NumStr + ATd32Name[K];
            Inc(K);
          end;
          if (NumStr <> '') and (Copy(ATd32Name, K, 2) = '$%') then
          begin
            Cur := Cur + 'shortstring[' + NumStr + ']';
            J := K + 2;
            Continue;
          end;
        end
        else if (Head = 'AnsiStringT') and (Copy(ATd32Name, DollarPos + 1, 4) = 'us$i') then
        begin
          K := DollarPos + 5;
          NumStr := '';
          while (K <= Length(ATd32Name)) and CharInSet(ATd32Name[K], ['0'..'9']) do
          begin
            NumStr := NumStr + ATd32Name[K];
            Inc(K);
          end;
          if (NumStr <> '') and (Copy(ATd32Name, K, 2) = '$%') then
          begin
            Cur := Cur + 'ansistring[' + NumStr + ']';
            J := K + 2;
            Continue;
          end;
        end
        else
        begin
          U := Head.LastIndexOf('__');
          if U > 0 then
          begin
            Base := Head.Substring(0, U);
            if Base.StartsWith('@') then
              Base := Base.Substring(1);
            CntStr := Head.Substring(U + 2);
            if TryStrToInt(CntStr, ArgCount) and (ArgCount > 0) then
            begin
              SetLength(Args, ArgCount);
              K := DollarPos + 1;
              for var A: Integer := 0 to ArgCount - 1 do
                Args[A] := ParseTd32Arg(ATd32Name, K);
              if (K <= Length(ATd32Name)) and (ATd32Name[K] = '%') then
              begin
                Cur := Cur + LowerCase(Base) + '<' + String.Join(',', Args) + '>';
                J := K + 1;
                Continue;
              end;
            end;
          end;
        end;
        EndPos := Pos('%', ATd32Name, DollarPos + 1);
        if EndPos = 0 then
          EndPos := Length(ATd32Name);
        Cur := Cur + LowerCase(Copy(ATd32Name, J, EndPos - J + 1));
        J := EndPos + 1;
      end
      else
      begin
        Cur := Cur + ATd32Name[J];
        Inc(J);
      end;
    end;
    if Cur <> '' then
      Result := Result + [NormalizeLeafTypeName(Cur)];
  end;

  function FirstDeclaredTypeName(AUnitIdx: Integer; ANumber: UInt32): String;
  var
    EndIdx  : Integer;
    Entry   : TRsmUnitTypeEntry;
    FirstIdx: Integer;
  begin
    Result := '';
    if not ARsm.Scanner.UnitTypes.FindTypeEntries(AUnitIdx, ANumber, FirstIdx, EndIdx) then Exit;
    for var E: Integer := FirstIdx to EndIdx - 1 do
    begin
      Entry := ARsm.Scanner.UnitTypes.TypeAt(E);
      if Entry.Flags = 0 then
        Exit(ARsm.Scanner.UnitTypes.NameAt(Entry.RecordPos));
    end;
    Result := ARsm.Scanner.UnitTypes.NameAt(ARsm.Scanner.UnitTypes.TypeAt(FirstIdx).RecordPos);
  end;

  function CanonicalRsmParts(const ARsmName: String): TArray<String>; forward;

  function CanonicalRsmArg(const AArg: String): String;
  var
    Def     : TRsmTypeDef;
    DefUnit : Integer;
    DotPos  : Integer;
    Entry   : TRsmUnitTypeEntry;
    FirstGen: Integer;
    NamePart: String;
    Parts   : TArray<String>;
    TgtName : String;
    UnitIdx : Integer;
    UnitPart: String;
  begin
    if Pos('<', AArg) > 0 then
    begin
      Parts := CanonicalRsmParts(AArg);
      FirstGen := 0;
      for var P: Integer := 0 to High(Parts) do
        if Pos('<', Parts[P]) > 0 then
        begin
          FirstGen := P;
          Break;
        end;
      Exit(String.Join('.', Parts, FirstGen, Length(Parts) - FirstGen));
    end;
    DotPos := AArg.LastIndexOf('.');
    while DotPos > 0 do
    begin
      UnitPart := AArg.Substring(0, DotPos);
      UnitIdx := ARsm.Scanner.FindSourceFileByUnitName(UnitPart);
      if UnitIdx >= 0 then
      begin
        NamePart := AArg.Substring(DotPos + 1);
        if ARsm.Scanner.UnitTypes.FindTypeByName(UnitIdx, NamePart, Entry) and
           ARsm.TryGetTypeDef(UnitIdx, Entry.Number, DefUnit, Def) then
        begin
          case Def.Tag of
            TRsmTypeDefTag.SHORT_STRING:
              if Def.Size > 0 then
                Exit(Format('shortstring[%d]', [Def.Size - 1]));
            TRsmTypeDefTag.ANSI_STRING:
              Exit(Format('ansistring[%d]', [Def.CodePage]));
            TRsmTypeDefTag.METACLASS:
              Exit('tmetaclass');
            TRsmTypeDefTag.PROCEDURAL:
              Exit('<proc>');
            TRsmTypeDefTag.POINTER:
              begin
                if Def.RefNumber = 0 then
                  Exit('pointer');
                TgtName := FirstDeclaredTypeName(DefUnit, Def.RefNumber);
                if TgtName <> '' then
                  Exit(NormalizeLeafTypeName(TgtName.Substring(TgtName.LastIndexOf('.') + 1)));
              end;
          end;
        end;
        Break;
      end;
      DotPos := UnitPart.LastIndexOf('.');
    end;
    Result := NormalizeLeafTypeName(AArg.Substring(AArg.LastIndexOf('.') + 1));
  end;

  function CanonicalRsmComponent(const AComp: String): String;
  var
    AnglePos: Integer;
    Args    : TArray<String>;
    Base    : String;
    ClosePos: Integer;
    Depth   : Integer;
    Inner   : String;
    Paren   : Integer;
    Start   : Integer;
  begin
    AnglePos := Pos('<', AComp);
    if (AnglePos = 0) or not AComp.EndsWith('>') then
      Exit(NormalizeLeafTypeName(AComp));
    Base := LowerCase(Copy(AComp, 1, AnglePos - 1));
    ClosePos := Length(AComp);
    Inner := Copy(AComp, AnglePos + 1, ClosePos - AnglePos - 1);
    Args := nil;
    Depth := 0;
    Paren := 0;
    Start := 1;
    for var C: Integer := 1 to Length(Inner) do
    begin
      case Inner[C] of
        '<': Inc(Depth);
        '>': Dec(Depth);
        '(': Inc(Paren);
        ')': Dec(Paren);
        ',':
          if (Depth = 0) and (Paren = 0) then
          begin
            Args := Args + [CanonicalRsmArg(Copy(Inner, Start, C - Start))];
            Start := C + 1;
          end;
      end;
    end;
    Args := Args + [CanonicalRsmArg(Copy(Inner, Start, Length(Inner) - Start + 1))];
    Result := Base + '<' + String.Join(',', Args) + '>';
  end;

  function CanonicalRsmParts(const ARsmName: String): TArray<String>;
  var
    Depth: Integer;
    Paren: Integer;
    Start: Integer;
  begin
    Result := nil;
    Depth := 0;
    Paren := 0;
    Start := 1;
    for var C: Integer := 1 to Length(ARsmName) do
    begin
      case ARsmName[C] of
        '<': Inc(Depth);
        '>': if Depth > 0 then Dec(Depth);
        '(': Inc(Paren);
        ')': if Paren > 0 then Dec(Paren);
        '.':
          if (Depth = 0) and (Paren = 0) then
          begin
            Result := Result + [CanonicalRsmComponent(Copy(ARsmName, Start, C - Start))];
            Start := C + 1;
          end;
      end;
    end;
    if Start <= Length(ARsmName) then
      Result := Result + [CanonicalRsmComponent(Copy(ARsmName, Start, Length(ARsmName) - Start + 1))];
  end;

  function LeafKey(const AParts: TArray<String>): String;
  begin
    if Length(AParts) = 0 then
      Exit('');
    for var K: Integer := 0 to High(AParts) do
      if Pos('<', AParts[K]) > 0 then
        Exit(String.Join('.', AParts, K, Length(AParts) - K));
    Result := AParts[High(AParts)];
  end;

  // The .rsm struct a TD32 name stands for: the longest run of its last
  // components the reader knows.
  function FindRsmStruct(const AParts: TArray<String>): Integer;
  var
    Found : Integer;
    K     : Integer;
    Suffix: String;
  begin
    for K := 0 to High(AParts) do
    begin
      Suffix := String.Join('.', AParts, K, Length(AParts) - K);
      if RsmByCanon.TryGetValue(Suffix, Found) and (Found >= 0) then
        Exit(Found);
      Result := ARsm.FindClassByName(Suffix);
      if Result >= 0 then Exit;
    end;
    Result := -1;
  end;

  // Both names are compared as dot-separated components. A dot can also
  // stand inside a type argument (the nested type of an instance,
  // TNodes<K,V>.TNode), on both sides alike.
  function SameStruct(ARsmIdx: Integer; const ATdParts: TArray<String>): Boolean;
  begin
    Result := ('.' + String.Join('.', ATdParts)).EndsWith('.' + CanonRsm[ARsmIdx]);
  end;

  procedure AddExample(var AList: String; ACount: Integer; const AText: String);
  begin
    if ACount <= AMaxExamples then
      AList := AList + ' ' + AText + ';';
  end;

  // The fields of one struct, by name and offset. A class of captured
  // variables can have two fields of one name: a field counts as listed
  // when one of that name stands at its offset.
  procedure CompareLayout(const ATdCls: TTd32ClassInfo; ARsmIdx: Integer);
  var
    Listed   : IList<TRsmClassMember>;
    NameFound: Boolean;
    Same     : Boolean;
  begin
    Listed := ARsm.Classes[ARsmIdx].Members;
    Inc(Result.LayoutStructs);
    for var T: Integer := 0 to ATdCls.Members.Count - 1 do
    begin
      Inc(Result.LayoutFields);
      NameFound := False;
      Same := False;
      for var R: Integer := 0 to Listed.Count - 1 do
        if Listed[R].Name = ATdCls.Members[T].Name then
        begin
          NameFound := True;
          if Listed[R].Offset = ATdCls.Members[T].Offset then
          begin
            Same := True;
            Break;
          end;
        end;
      if Same then
        Inc(Result.LayoutAgree)
      else if NameFound then
      begin
        Inc(Result.LayoutMoved);
        AddExample(Result.LayoutExamples, Result.LayoutMoved, Format('%s.%s: TD32 has it at %d',
          [ATdCls.Name, ATdCls.Members[T].Name, ATdCls.Members[T].Offset]));
      end
      else
      begin
        Inc(Result.LayoutMissing);
        AddExample(Result.LayoutExamples, Result.LayoutMissing, Format('%s.%s at %d: not listed',
          [ATdCls.Name, ATdCls.Members[T].Name, ATdCls.Members[T].Offset]));
      end;
    end;
    for var R: Integer := 0 to Listed.Count - 1 do
    begin
      NameFound := False;
      for var T: Integer := 0 to ATdCls.Members.Count - 1 do
        if Listed[R].Name = ATdCls.Members[T].Name then
        begin
          NameFound := True;
          Break;
        end;
      if not NameFound then
      begin
        Inc(Result.LayoutExtra);
        AddExample(Result.LayoutExamples, Result.LayoutExtra, Format('%s.%s at %d: not in TD32',
          [ATdCls.Name, Listed[R].Name, Listed[R].Offset]));
      end;
    end;
  end;

begin
  Result := Default(TFieldTypeCensus);
  // Both readers find a struct by its TypeIdx with a linear search; asked
  // for every member of a large file that is quadratic. The first struct
  // with a TypeIdx wins, as in their FindStructByTypeIdx.
  TdsByType := Collections.NewPlainKeyValue<UInt32, Integer>;
  LeafCount := Collections.NewKeyValue<String, Integer>;
  SetLength(TdParts, ATd32.Classes.Count);
  for I := 0 to ATd32.Classes.Count - 1 do
  begin
    TdParts[I] := DemangleTd32Parts(ATd32.Classes[I].Name);
    if not TdsByType.ContainsKey(ATd32.Classes[I].TypeIdx) then
      TdsByType[ATd32.Classes[I].TypeIdx] := I;
    Key := LeafKey(TdParts[I]);
    if not LeafCount.TryGetValue(Key, Seen) then
      Seen := 0;
    LeafCount[Key] := Seen + 1;
  end;
  RsmByType := Collections.NewPlainKeyValue<UInt32, Integer>;
  RsmByCanon := Collections.NewKeyValue<String, Integer>;
  SetLength(CanonRsm, ARsm.Classes.Count);
  for I := 0 to ARsm.Classes.Count - 1 do
  begin
    if not RsmByType.ContainsKey(ARsm.Classes[I].TypeIdx) then
      RsmByType[ARsm.Classes[I].TypeIdx] := I;
    CanonRsm[I] := String.Join('.', CanonicalRsmParts(ARsm.Classes[I].Name));
    if not RsmByCanon.TryGetValue(CanonRsm[I], Existing) then
      RsmByCanon[CanonRsm[I]] := I
    else if Existing >= 0 then
      RsmByCanon[CanonRsm[I]] := -2;
  end;

  for I := 0 to ATd32.Classes.Count - 1 do
  begin
    Cls := ATd32.Classes[I];
    if Cls.Members = nil then Continue;
    ClsParts := TdParts[I];
    OwnerIdx := -2;
    if LeafCount[LeafKey(ClsParts)] = 1 then
    begin
      OwnerIdx := FindRsmStruct(ClsParts);
      if OwnerIdx >= 0 then
        CompareLayout(Cls, OwnerIdx);
    end;
    for M := 0 to Cls.Members.Count - 1 do
    begin
      if not TdsByType.TryGetValue(Cls.Members[M].TypeIdx, TargetIdx) then Continue;
      TargetName := ATd32.Classes[TargetIdx].Name;
      if (LeafCount[LeafKey(ClsParts)] <> 1) or (LeafCount[LeafKey(TdParts[TargetIdx])] <> 1) then
      begin
        Inc(Result.Skipped);
        Continue;
      end;
      Inc(Result.Edges);
      if OwnerIdx = -2 then
        OwnerIdx := FindRsmStruct(ClsParts);
      if OwnerIdx < 0 then
      begin
        Inc(Result.ClassAbsent);
        AddExample(Result.AbsentExamples, Result.ClassAbsent, Cls.Name);
      end
      else if not ARsm.FindClassMember(ARsm.Classes[OwnerIdx].Name, Cls.Members[M].Name, Member) then
        Inc(Result.Absent)
      else
      begin
        if (Member.TypeIdx = 0) or not RsmByType.TryGetValue(Member.TypeIdx, RsmIdx) then
          RsmIdx := -1;
        if RsmIdx < 0 then
        begin
          Inc(Result.Untyped);
          AddExample(Result.UntypedExamples, Result.Untyped,
            Format('%s.%s: %s', [Cls.Name, Cls.Members[M].Name, TargetName]));
        end
        else if SameStruct(RsmIdx, TdParts[TargetIdx]) then
          Inc(Result.Agree)
        else
        begin
          Inc(Result.Wrong);
          AddExample(Result.Examples, Result.Wrong, Format('%s.%s: %s, TD32 %s',
            [Cls.Name, Cls.Members[M].Name, ARsm.Classes[RsmIdx].Name, TargetName]));
        end;
      end;
    end;
  end;
end;

function TTd32VsRsmCrossUnitEdgeTests.ResolveTargetPath(const AExeName: String;
  AUse64Bit: Boolean): String;
// Mirrors the helper used by Test.DPT.Rsm.Reader / Test.DPT.Debugger:
// try the repo-root-relative path first, then the cwd-relative one.
var
  Sub: String;
begin
  if AUse64Bit then
    Sub := 'Win64'
  else
    Sub := 'Win32';
  Result := ExpandFileName('Projects\DPT\Test\' + Sub + '\' + AExeName);
  if not TFile.Exists(Result) then
    Result := ExpandFileName(Sub + '\' + AExeName);
end;

procedure TTd32VsRsmCrossUnitEdgeTests.Td32AndRsmResolveCrossUnitMemberTypeEdge;
var
  ExePath  : String;
  Td32     : TTd32Reader;
  Rsm      : TRsmReader;

  // Resolves parent.field -> sub-record name via the TD32 reader, logging
  // the raw TypeIdx and resolved name so a RED case is self-explanatory.
  function Td32Resolves(const AParent, AField, AExpected: String): Boolean;
  var
    M  : TTd32ClassMember;
    Idx: Integer;
    ResolvedName: String;
  begin
    Result := False;
    ResolvedName := '<unresolved>';
    if not Td32.FindClassMember(AParent, AField, M) then
    begin
      System.Writeln(Format(
        'TD32  %s.%s : FindClassMember FAILED (member not found)',
        [AParent, AField]));
      Exit;
    end;
    Idx := Td32.FindStructByTypeIdx(M.TypeIdx);
    if Idx >= 0 then
      ResolvedName := Td32.Classes[Idx].Name;
    Result := (Idx >= 0) and SameText(ResolvedName, AExpected);
    System.Writeln(Format(
      'TD32  %s.%s -> M.TypeIdx=$%x  FindStructByTypeIdx=%d  name="%s"  (expected "%s")  => %s',
      [AParent, AField, M.TypeIdx, Idx, ResolvedName, AExpected,
       BoolToStr(Result, True)]));
  end;

  // Same probe through the RSM reader. Returns whether RSM resolved the
  // edge; logs the raw M.TypeIdx / resolved name either way.
  function RsmResolves(const AParent, AField, AExpected: String): Boolean;
  var
    M  : TRsmClassMember;
    Idx: Integer;
    ResolvedName: String;
  begin
    Result := False;
    ResolvedName := '<unresolved>';
    if not Rsm.FindClassMember(AParent, AField, M) then
    begin
      System.Writeln(Format(
        'RSM   %s.%s : FindClassMember FAILED (member not found)',
        [AParent, AField]));
      Exit;
    end;
    Idx := Rsm.FindStructByTypeIdx(M.TypeIdx);
    if Idx >= 0 then
      ResolvedName := Rsm.Classes[Idx].Name;
    Result := (Idx >= 0) and SameText(ResolvedName, AExpected);
    System.Writeln(Format(
      'RSM   %s.%s -> M.TypeIdx=$%x  FindStructByTypeIdx=%d  name="%s"  (expected "%s")  => %s',
      [AParent, AField, M.TypeIdx, Idx, ResolvedName, AExpected,
       BoolToStr(Result, True)]));
  end;

begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  if not TFile.Exists(ExePath) then
  begin
    Assert.Pass('DebugTarget.exe fixture missing (' + ExePath +
      '); skipping TD32-vs-RSM cross-unit edge test.');
    Exit;
  end;

  Td32 := TTd32Reader.Create;
  Rsm  := TRsmReader.Create;
  try
    Td32.LoadFromFile(ExePath);
    Rsm.LoadFromFile(ExePath);

    Assert.IsTrue(Td32.Classes.Count > 0,
      'TD32 reader extracted no structured types from the embedded CodeView stream');

    // --- SAME-UNIT sanity: both readers should resolve this. ---
    Assert.IsTrue(Td32Resolves('TWithHeader', 'WhdrHeader', 'TWhdrHeader'),
      'TD32 must resolve same-unit TWithHeader.WhdrHeader -> TWhdrHeader');

    // --- CROSS-UNIT: the sub-record type is declared in another unit. ---
    Assert.IsTrue(Td32Resolves('TXAdresse', 'Anschrift', 'TXAnschrift'),
      'TD32 must resolve cross-unit TXAdresse.Anschrift -> TXAnschrift');
    Assert.IsTrue(Td32Resolves('TComplexRec', 'CxR1', 'TCxRec1'),
      'TD32 must resolve cross-unit TComplexRec.CxR1 -> TCxRec1');

    // --- Head-to-head: the RSM reader resolves the same edges. ---
    // The type number of a field's $2C record counts through the types
    // of the record's unit; followed through that unit's import list it
    // names the declaring unit of the sub-record type (Format.md §4.9).
    // These edges were long held to be absent from the .rsm.
    Assert.IsTrue(RsmResolves('TWithHeader', 'WhdrHeader', 'TWhdrHeader'),
      'RSM must resolve same-unit TWithHeader.WhdrHeader -> TWhdrHeader');
    Assert.IsTrue(RsmResolves('TXAdresse', 'Anschrift', 'TXAnschrift'),
      'RSM must resolve cross-unit TXAdresse.Anschrift -> TXAnschrift');
    Assert.IsTrue(RsmResolves('TComplexRec', 'CxR1', 'TCxRec1'),
      'RSM must resolve cross-unit TComplexRec.CxR1 -> TCxRec1');
  finally
    Rsm.Free;
    Td32.Free;
  end;
end;

procedure TTd32VsRsmCrossUnitEdgeTests.Td32StandaloneTdsResolvesSameMemberTypeEdges;
// Proves the DETACHABLE .tds path: dcc32's -VT detaches the TD32 CodeView
// stream into a standalone <project>.tds (FB09/FB0A at offset 0), leaving a
// lean EXE. The SAME member -> sub-record TYPE resolution must work when the
// reader loads that separate file via LoadFromTdsFile, not the embedded TD32.
var
  TdsPath: String;
  Td32   : TTd32Reader;

  // Resolves parent.field -> sub-record name via the TD32 reader loaded from
  // the standalone .tds; logs the raw TypeIdx + resolved name (raw evidence).
  function Td32Resolves(const AParent, AField, AExpected: String): Boolean;
  var
    M  : TTd32ClassMember;
    Idx: Integer;
    ResolvedName: String;
  begin
    Result := False;
    ResolvedName := '<unresolved>';
    if not Td32.FindClassMember(AParent, AField, M) then
    begin
      System.Writeln(Format(
        'TDS   %s.%s : FindClassMember FAILED (member not found)',
        [AParent, AField]));
      Exit;
    end;
    Idx := Td32.FindStructByTypeIdx(M.TypeIdx);
    if Idx >= 0 then
      ResolvedName := Td32.Classes[Idx].Name;
    Result := (Idx >= 0) and SameText(ResolvedName, AExpected);
    System.Writeln(Format(
      'TDS   %s.%s -> M.TypeIdx=$%x  FindStructByTypeIdx=%d  name="%s"  (expected "%s")  => %s',
      [AParent, AField, M.TypeIdx, Idx, ResolvedName, AExpected,
       BoolToStr(Result, True)]));
  end;

begin
  TdsPath := ChangeFileExt(ResolveTargetPath('DebugTarget.exe', False), '.tds');
  if not TFile.Exists(TdsPath) then
  begin
    Assert.Pass('DebugTarget.tds fixture missing (' + TdsPath +
      '); build DebugTarget with dcc32 -VT to emit it. Skipping standalone-TDS test.');
    Exit;
  end;

  Td32 := TTd32Reader.Create;
  try
    Td32.LoadFromTdsFile(TdsPath);

    Assert.IsTrue(Td32.Classes.Count > 0,
      'TD32 reader extracted no structured types from the standalone .tds');

    // SAME-UNIT control + the two CROSS-UNIT edges, exactly as the embedded
    // path proves them — but now sourced from the detached .tds file.
    Assert.IsTrue(Td32Resolves('TWithHeader', 'WhdrHeader', 'TWhdrHeader'),
      'TDS must resolve same-unit TWithHeader.WhdrHeader -> TWhdrHeader');
    Assert.IsTrue(Td32Resolves('TXAdresse', 'Anschrift', 'TXAnschrift'),
      'TDS must resolve cross-unit TXAdresse.Anschrift -> TXAnschrift');
    Assert.IsTrue(Td32Resolves('TComplexRec', 'CxR1', 'TCxRec1'),
      'TDS must resolve cross-unit TComplexRec.CxR1 -> TCxRec1');
  finally
    Td32.Free;
  end;
end;

/// <summary>
///   The whole fixture instead of three named edges: every field the TD32
///   information of DebugTarget.exe types with a class or record is asked
///   of the .rsm reader. Both files come from the same build, so the
///   reader must name the same struct for every one of them: none typed
///   with another struct, none left untyped.
///   <para>The layout is compared as well, for the structs of a unique
///   name: no field the reader lists under a name TD32 has stands at
///   another offset than TD32 gives. A field of TD32 the reader does
///   not list is tolerated up to one in a hundred -- TD32 lists the
///   members of an anonymous record inside a record as fields of the
///   outer one (<c>_WINTRUST_DATA</c>), the type definition does
///   not.</para>
/// </summary>
procedure TTd32VsRsmCrossUnitEdgeTests.RsmFieldStructTypesAgreeWithTd32OnTheFixture;
var
  Census : TFieldTypeCensus;
  ExePath: String;
  Rsm    : TRsmReader;
  Td32   : TTd32Reader;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  if not TFile.Exists(ExePath) then
  begin
    Assert.Pass('DebugTarget.exe fixture missing (' + ExePath + ')');
    Exit;
  end;
  Td32 := TTd32Reader.Create;
  Rsm := TRsmReader.Create;
  try
    Td32.LoadFromFile(ExePath);
    Rsm.LoadFromFile(ExePath);
    Assert.IsTrue(Td32.Classes.Count > 0, 'no structs in the TD32 information of ' + ExePath);
    Census := CompareFieldStructTypes(Rsm, Td32);
    System.Writeln('  ' + Census.Summary);
    System.Writeln('  ' + Census.LayoutSummary);
    if Census.LayoutExamples <> '' then
      System.Writeln('  layout:' + Census.LayoutExamples);
    if Census.Examples <> '' then
      System.Writeln('  other struct:' + Census.Examples);
    if Census.UntypedExamples <> '' then
      System.Writeln('  untyped:' + Census.UntypedExamples);
    if Census.AbsentExamples <> '' then
      System.Writeln('  struct not listed:' + Census.AbsentExamples);
    Assert.IsTrue(Census.Edges > FixtureEdgesFloor, Format('only %d fields to compare', [Census.Edges]));
    Assert.AreEqual(0, Census.Wrong, 'fields typed with another struct than TD32 names:' + Census.Examples);
    Assert.AreEqual(0, Census.Untyped, 'fields TD32 types with a struct and the reader leaves untyped:' +
      Census.UntypedExamples);
    Assert.IsTrue(Census.LayoutFields > FixtureLayoutFieldsFloor,
      Format('only %d fields to compare the layout of', [Census.LayoutFields]));
    Assert.AreEqual(0, Census.LayoutMoved, 'fields at another offset than TD32 gives:' + Census.LayoutExamples);
    Assert.IsTrue(Census.LayoutMissing * 100 < Census.LayoutFields,
      Format('%d of %d fields of TD32 are not listed:%s',
        [Census.LayoutMissing, Census.LayoutFields, Census.LayoutExamples]));
  finally
    Rsm.Free;
    Td32.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTd32VsRsmCrossUnitEdgeTests);

end.
