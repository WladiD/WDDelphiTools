// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.BufferIO;

// Stateless byte-level helpers for the RSM (CSH7) buffer. Lives in
// its own unit so TRsmScanner and TRsmStructDiscoverer can share one
// implementation of "read N bytes / parse length-prefixed identifier
// / validate a field-typeinfo prefix" without either class taking a
// dependency on the other.
//
// All functions accept the raw <c>(ABuf, ASz)</c> pair so the helpers
// never need to know which class owns the memory; the inline ByteAt
// and DwordAt thin-wrap raw pointer access for readability at call
// sites.

interface

/// <summary>
///   Single byte at the given offset within the supplied buffer. No
///   bounds check (callers verify offset).
/// </summary>
function RsmByteAt(ABuf: PByte; AOffset: NativeInt): Byte; inline;

/// <summary>
///   Little-endian DWORD at the given offset within the supplied
///   buffer. No bounds check.
/// </summary>
function RsmDwordAt(ABuf: PByte; AOffset: NativeInt): UInt32; inline;

/// <summary>
///   True when the 4 bytes at <c>AOffset</c> equal <c>AB0..AB3</c> in
///   stream order. Faster than four <c>RsmByteAt</c> compares (one
///   unaligned 32-bit load + one compare against the byte values folded
///   into an LE DWORD), yet the call site stays self-documenting — the
///   expected anchor bytes are spelled out instead of hidden in a hex
///   literal. No bounds check (callers verify offset + 3).
/// </summary>
function RsmDwordAtEquals(ABuf: PByte; AOffset: NativeInt;
  AB0, AB1, AB2, AB3: Byte): Boolean; inline;

/// <summary>
///   True for bytes that may appear in an RSM identifier (digits,
///   ASCII letters, plus the qualified-name / generic / closure /
///   linker-alias punctuation: '.', '_', '$', '@', '&lt;', '&gt;', ',',
///   '[', ']').
/// </summary>
function RsmIsPrintableAscii(AB: Byte): Boolean; inline;

/// <summary>
///   The number of bytes, 2 or 3, of the character beyond ASCII whose
///   UTF-8 sequence starts at AOffset and ends in front of ALimit; 0
///   when no such sequence starts there. A name is written as UTF-8, and
///   the compiler takes characters of the Basic Multilingual Plane only
///   (one beyond it is error E2038), so a sequence of four bytes is no
///   part of a name. Sequences that UTF-8 does not allow -- a longer
///   form of a shorter one, half of a surrogate pair -- are none either.
/// </summary>
function RsmNameCharLen(ABuf: PByte; ALimit, AOffset: NativeInt): Integer;

/// <summary>
///   The ALen bytes of a name at AOffset as a string. AIsAscii says that
///   no byte of it is beyond ASCII, which the readers know from checking
///   the bytes; any other name is decoded as UTF-8.
/// </summary>
function RsmNameToString(ABuf: PByte; AOffset: NativeInt; ALen: Integer; AIsAscii: Boolean): String;

/// <summary>
///   Length-prefixed identifier reader. Returns False when the length
///   is implausible for a Delphi identifier or any byte in the run is
///   not an identifier character: one of RsmIsPrintableAscii or part of
///   a character beyond ASCII (RsmNameCharLen). The length counts bytes.
/// </summary>
function RsmReadIdentifier(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AName: String): Boolean; overload;

/// <summary>
///   Length-prefixed identifier reader with a caller-chosen length cap
///   (1..255, the range of the one-byte length prefix). The 64-byte
///   default of the two-argument overload is a false-positive filter for
///   records that have no further structural anchor; callers that validate
///   the bytes after the name themselves pass a larger cap so that long
///   qualified / generic names are not dropped. The name of a routine
///   record has more characters than an identifier and its own reader,
///   <c>RsmReadRoutineName</c>.
/// </summary>
function RsmReadIdentifier(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  AMaxLen: Integer; out AName: String): Boolean; overload;

function RsmReadRoutineName(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AName: String): Boolean;

/// <summary>
///   Decodes the prefix-coded variable-length integer the CSH7 emitter
///   uses for symbol / type indices, sizes and constant values: the number
///   of trailing 1-bits in the first byte (0..3) is the number of extra
///   bytes, and the value is the little-endian integer over all bytes,
///   arithmetically shifted right by that count plus one. A first byte of
///   exactly <c>$0F</c> introduces four raw little-endian value bytes.
///   Returns False (and leaves the outputs zero) for a first byte outside
///   that alphabet or a read past the buffer end.
/// </summary>
function RsmReadVarInt(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AValue: Int64; out AByteLen: Integer): Boolean;

/// <summary>
///   Unsigned flavour of <see cref="RsmReadVarInt"/>: same length prefix,
///   but the value bits are NOT sign-extended. The emitter uses it for
///   code addresses, which are written with the fewest bytes that hold the
///   magnitude (a 3-byte form carries 21 bits, a 4-byte form 28, the
///   <c>$0F</c> form 32), so the top bit of the last byte is a value bit.
/// </summary>
function RsmReadVarUInt(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AValue: UInt64; out AByteLen: Integer): Boolean;

/// <summary>
///   Validates the 6 bytes that follow a record-field's name. Anchors
///   the field-walker on structural shape (<c>$02 $00 [last-flag] $00
///   $00 $00</c>) rather than the field name's first character, so
///   records whose fields don't use the F-prefix convention parse
///   correctly.
/// </summary>
function RsmIsValidFieldTypeinfoPrefix(ABuf: PByte; ASz: NativeInt;
  AOffset: NativeInt): Boolean;

implementation

uses

  System.SysUtils,

  DPT.Identifiers;

function RsmByteAt(ABuf: PByte; AOffset: NativeInt): Byte;
begin
  Result := (ABuf + AOffset)^;
end;

function RsmDwordAt(ABuf: PByte; AOffset: NativeInt): UInt32;
begin
  Result := PUInt32(ABuf + AOffset)^;
end;

function RsmDwordAtEquals(ABuf: PByte; AOffset: NativeInt;
  AB0, AB1, AB2, AB3: Byte): Boolean;
begin
  Result := PUInt32(ABuf + AOffset)^ =
    (UInt32(AB0) or (UInt32(AB1) shl 8) or
     (UInt32(AB2) shl 16) or (UInt32(AB3) shl 24));
end;

function RsmIsPrintableAscii(AB: Byte): Boolean;
begin
  // Identifier bytes accepted inside RSM length-prefixed names.
  // The CSH7 emitter writes names verbatim from Delphi source, but
  // a "name" can be qualified or compiler-decorated:
  //   - 'TFormMain.Create'                  -- class-method PROC records
  //   - 'TFormMain.Create$ActRec'           -- closure / nested-func record
  //   - 'TList<TFoo>.Add'                   -- generic instantiation
  //   - '@MyName'                           -- linker-emitted alias
  //   - 'TMap<TKey,TValue>.Get'             -- multi-arg generics (comma)
  // Keeping the check tight (no whitespace, no control bytes) limits
  // false-positive PROC records when a random byte run happens to
  // pass the length-prefix shape, while still letting real qualified
  // names through.
  Result := ((AB >= Ord('A')) and (AB <= Ord('Z'))) or
            ((AB >= Ord('a')) and (AB <= Ord('z'))) or
            ((AB >= Ord('0')) and (AB <= Ord('9'))) or
            (AB = Ord('_')) or
            (AB = Ord('.')) or
            (AB = Ord('$')) or
            (AB = Ord('<')) or
            (AB = Ord('>')) or
            (AB = Ord(',')) or
            (AB = Ord('@')) or
            (AB = Ord('[')) or
            (AB = Ord(']'));
end;

function RsmReadIdentifier(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AName: String): Boolean;
begin
  Result := RsmReadIdentifier(ABuf, ASz, AOffset, 64, AName);
end;

function RsmNameCharLen(ABuf: PByte; ALimit, AOffset: NativeInt): Integer;
var
  First : Byte;
  Second: Byte;
begin
  Result := 0;
  First := RsmByteAt(ABuf, AOffset);
  // $C0 and $C1 would be a longer form of an ASCII character; from $F0
  // on the sequence has four bytes.
  if (First < $C2) or (First > $EF) then Exit;
  if AOffset + 2 > ALimit then Exit;
  Second := RsmByteAt(ABuf, AOffset + 1);
  if (Second and $C0) <> $80 then Exit;
  if First < $E0 then
    Exit(2);
  // A longer form of a two-byte character, and the surrogates.
  if ((First = $E0) and (Second < $A0)) or ((First = $ED) and (Second > $9F)) then Exit;
  if AOffset + 3 > ALimit then Exit;
  if (RsmByteAt(ABuf, AOffset + 2) and $C0) <> $80 then Exit;
  Result := 3;
end;

function RsmNameToString(ABuf: PByte; AOffset: NativeInt; ALen: Integer; AIsAscii: Boolean): String;
begin
  Result := IdentifierFromBytes(PAnsiChar(ABuf + AOffset), ALen, not AIsAscii);
end;

function RsmReadIdentifier(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  AMaxLen: Integer; out AName: String): Boolean;
var
  CharLen: Integer;
  I      : Integer;
  IsAscii: Boolean;
  L      : Integer;
begin
  Result := False;
  AName := '';
  if (AOffset < 0) or (AOffset >= ASz) then Exit;
  L := RsmByteAt(ABuf, AOffset);
  if (L < 1) or (L > AMaxLen) then Exit;
  if AOffset + 1 + L > ASz then Exit;
  IsAscii := True;
  I := 0;
  while I < L do
    if RsmIsPrintableAscii(RsmByteAt(ABuf, AOffset + 1 + I)) then
      Inc(I)
    else
    begin
      CharLen := RsmNameCharLen(ABuf, AOffset + 1 + L, AOffset + 1 + I);
      if CharLen = 0 then Exit;
      IsAscii := False;
      Inc(I, CharLen);
    end;
  AName := RsmNameToString(ABuf, AOffset + 1, L, IsAscii);
  Result := True;
end;

/// <summary>
///   Length-prefixed reader for the name of a routine record
///   (<c>$28</c>). Besides the characters of an identifier such a name
///   holds
///   <list type="bullet">
///     <item>characters beyond ASCII, as an identifier does
///       (RsmNameCharLen);</item>
///     <item>braces: the routine of a generic instance is named
///       <c>{Unit}Type&lt;Arguments&gt;.Routine</c>, with the unit of the
///       generic type in the braces;</item>
///     <item>a backtick: <c>TList`1.Pack</c>, a generic type named by its
///       number of parameters;</item>
///     <item>an ampersand: <c>TPoint.&amp;op_Addition</c>, an operator;</item>
///     <item>parentheses: a type argument that is local to a routine is
///       named with the routine's parameter list. They come in pairs; a
///       name with a parenthesis that closes nothing, or one that is not
///       closed, is no routine name (")TypeName" is the length byte $29
///       of a type-registry entry and its name, read from the byte in
///       front of the entry).</item>
///   </list>
///   The length may use the whole range of the one-byte prefix. The reader
///   is for the routine record only, which checks the bytes behind the
///   name itself (TRsmScanner.IsProcPayloadHeaderAt); a record without
///   such an anchor needs the tighter <see cref="RsmReadIdentifier"/>.
/// </summary>
function RsmReadRoutineName(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AName: String): Boolean;
var
  B      : Byte;
  CharLen: Integer;
  Depth  : Integer;
  I, L   : Integer;
  IsAscii: Boolean;
begin
  Result := False;
  AName := '';
  if (AOffset < 0) or (AOffset >= ASz) then Exit;
  L := RsmByteAt(ABuf, AOffset);
  if (L < 1) or (AOffset + 1 + L > ASz) then Exit;
  Depth := 0;
  IsAscii := True;
  I := 0;
  while I < L do
  begin
    B := RsmByteAt(ABuf, AOffset + 1 + I);
    CharLen := 1;
    if not RsmIsPrintableAscii(B) then
      case B of
        Ord('{'), Ord('}'), Ord('`'), Ord('&'): ;
        Ord('('):
          Inc(Depth);
        Ord(')'):
          begin
            if Depth = 0 then Exit;
            Dec(Depth);
          end;
      else
        CharLen := RsmNameCharLen(ABuf, AOffset + 1 + L, AOffset + 1 + I);
        if CharLen = 0 then Exit;
        IsAscii := False;
      end;
    Inc(I, CharLen);
  end;
  if Depth <> 0 then Exit;
  AName := RsmNameToString(ABuf, AOffset + 1, L, IsAscii);
  Result := True;
end;

function RsmReadVarInt(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AValue: Int64; out AByteLen: Integer): Boolean;
// Format.md §2 "Prefix varint". Samples (dcc32 37.0, proc-local constants):
//   1E -> 15        7E -> 63        01 01 -> 64      FD 7F -> 8191
//   03 00 01 -> 8192                07 00 00 01 -> 1048576
//   0F FF FF FF 7F -> MaxInt        FE -> -1         FD FE -> -65
var
  B0   : Byte;
  Extra: Integer;
  Raw  : Int64;
  I    : Integer;
begin
  Result := False;
  AValue := 0;
  AByteLen := 0;
  if (AOffset < 0) or (AOffset >= ASz) then Exit;
  B0 := RsmByteAt(ABuf, AOffset);
  if B0 = $0F then
  begin
    if AOffset + 4 >= ASz then Exit;
    AValue := Int32(RsmDwordAt(ABuf, AOffset + 1));
    AByteLen := 5;
    Exit(True);
  end;
  if (B0 and $01) = 0 then Extra := 0
  else if (B0 and $03) = $01 then Extra := 1
  else if (B0 and $07) = $03 then Extra := 2
  else if (B0 and $0F) = $07 then Extra := 3
  else Exit;
  if AOffset + Extra >= ASz then Exit;
  Raw := 0;
  for I := Extra downto 0 do
    Raw := (Raw shl 8) or RsmByteAt(ABuf, AOffset + I);
  // Sign-extend from the top bit of the last byte, then drop the
  // length-prefix bits with an arithmetic shift.
  if (RsmByteAt(ABuf, AOffset + Extra) and $80) <> 0 then
    Raw := Raw or (Int64(-1) shl ((Extra + 1) * 8));
  if Raw >= 0 then
    AValue := Raw shr (Extra + 1)
  else
    AValue := -((-Raw + (Int64(1) shl (Extra + 1)) - 1) shr (Extra + 1));
  AByteLen := Extra + 1;
  Result := True;
end;

function RsmReadVarUInt(ABuf: PByte; ASz: NativeInt; AOffset: NativeInt;
  out AValue: UInt64; out AByteLen: Integer): Boolean;
// Format.md §2 "Prefix varint". Samples (proc address slots, DebugTarget):
//   83 B8 A5    -> $14B710   (Win64 RVA; the signed reading would be negative)
//   07 D5 DB 04 -> $4DBD50   (Win32 VA)
var
  B0   : Byte;
  Extra: Integer;
  I    : Integer;
  Raw  : UInt64;
begin
  Result := False;
  AValue := 0;
  AByteLen := 0;
  if (AOffset < 0) or (AOffset >= ASz) then Exit;
  B0 := RsmByteAt(ABuf, AOffset);
  if B0 = $0F then
  begin
    if AOffset + 4 >= ASz then Exit;
    AValue := RsmDwordAt(ABuf, AOffset + 1);
    AByteLen := 5;
    Exit(True);
  end;
  if (B0 and $01) = 0 then Extra := 0
  else if (B0 and $03) = $01 then Extra := 1
  else if (B0 and $07) = $03 then Extra := 2
  else if (B0 and $0F) = $07 then Extra := 3
  else Exit;
  if AOffset + Extra >= ASz then Exit;
  Raw := 0;
  for I := Extra downto 0 do
    Raw := (Raw shl 8) or RsmByteAt(ABuf, AOffset + I);
  AValue := Raw shr (Extra + 1);
  AByteLen := Extra + 1;
  Result := True;
end;

function RsmIsValidFieldTypeinfoPrefix(ABuf: PByte; ASz: NativeInt;
  AOffset: NativeInt): Boolean;
// Validates the 6 bytes that follow a record-field's name. The
// RSM emits every field with the exact prefix
//   $02 $00 <last-flag> $00 $00 $00       (last-flag: $00 or $02)
// where last-flag = $02 marks the record's terminal field. This
// structural anchor is far more selective than any first-character
// heuristic on the field name (e.g. requiring 'F' as the Delphi
// house-style prefix would drop every TFW record whose source uses
// a different convention -- TAppCaps.DbKindName, TMdt.Id, ...).
begin
  Result := False;
  if AOffset + 5 >= ASz then Exit;
  if RsmByteAt(ABuf, AOffset)     <> $02 then Exit;
  if RsmByteAt(ABuf, AOffset + 1) <> $00 then Exit;
  if (RsmByteAt(ABuf, AOffset + 2) <> $00) and
     (RsmByteAt(ABuf, AOffset + 2) <> $02) then Exit;
  if RsmByteAt(ABuf, AOffset + 3) <> $00 then Exit;
  if RsmByteAt(ABuf, AOffset + 4) <> $00 then Exit;
  if RsmByteAt(ABuf, AOffset + 5) <> $00 then Exit;
  Result := True;
end;

end.
