// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Identifiers;

// How two Delphi names compare. The compiler does not tell upper case
// from lower case, and that holds for letters beyond ASCII as well: it
// takes lübertrag for LÜbertrag and LΛ for Lλ. SameText and LowerCase
// know the letters A to Z only, so a name with another letter was found
// under its exact spelling and no other.
//
// Every place that compares a name of the debugged program with another
// one, or keeps names as keys, uses the two functions here: the readers
// of the debug information and the debugger alike.
//
// The border of ASCII is written as a number here, not as the character
// #$80: the compiler reads such a character in the code page of the
// system, where it is the Euro sign.
//
// The compiler writes a name as UTF-8 wherever it writes one: into the
// .rsm file, the .map file, the TD32 information and the type information
// of the program. IdentifierFromBytes reads one.

interface

/// <summary>
///   True when the compiler takes the two names for the same one.
/// </summary>
function SameIdentifier(const AName, AOther: String): Boolean;

/// <summary>
///   The form of a name under which names that are the same for the
///   compiler are equal as strings: the key for a table of names.
/// </summary>
function IdentifierKey(const AName: String): String;

/// <summary>
///   The name that ACount bytes at ABytes spell: UTF-8. Bytes that are no
///   UTF-8 are taken in the code page of the system.
/// </summary>
function IdentifierFromBytes(ABytes: PAnsiChar; ACount: Integer): String; overload;

/// <summary>
///   As above, for a caller that went through the bytes already and knows
///   whether one of them is beyond ASCII.
/// </summary>
function IdentifierFromBytes(ABytes: PAnsiChar; ACount: Integer; ABeyondAscii: Boolean): String; overload;

implementation

uses

  Winapi.Windows;

/// <summary>
///   The lower-case form of one character beyond ASCII, by the table of
///   the system that does not depend on the language of the user.
/// </summary>
function LowerBeyondAscii(AChar: Char): Char; inline;
begin
  Result := Char(NativeUInt(CharLowerW(PChar(NativeUInt(Ord(AChar))))));
end;

function SameIdentifier(const AName, AOther: String): Boolean;
var
  Count: Integer;
  I    : Integer;
  Mine : Char;
  Other: Char;
  P    : PChar;
  Q    : PChar;
begin
  Count := Length(AName);
  if Count <> Length(AOther) then Exit(False);
  P := Pointer(AName);
  Q := Pointer(AOther);
  for I := 0 to Count - 1 do
  begin
    Mine := P[I];
    Other := Q[I];
    if Mine = Other then Continue;
    if (Ord(Mine) < $80) and (Ord(Other) < $80) then
    begin
      // Two different ASCII characters: the same letter in the two cases
      // differs in bit 5 only.
      if (Ord(Mine) xor Ord(Other)) <> $20 then Exit(False);
      Mine := Char(Ord(Mine) or $20);
      if (Mine < 'a') or (Mine > 'z') then Exit(False);
    end
    else if LowerBeyondAscii(Mine) <> LowerBeyondAscii(Other) then
      Exit(False);
  end;
  Result := True;
end;

function IdentifierKey(const AName: String): String;
var
  Beyond: Boolean;
  C     : Char;
  Count : Integer;
  I     : Integer;
  P     : PChar;
begin
  Count := Length(AName);
  SetString(Result, PChar(Pointer(AName)), Count);
  P := Pointer(Result);
  Beyond := False;
  for I := 0 to Count - 1 do
  begin
    C := P[I];
    if (C >= 'A') and (C <= 'Z') then
      P[I] := Char(Ord(C) or $20)
    else if Ord(C) >= $80 then
      Beyond := True;
  end;
  if Beyond then
    CharLowerBuffW(P, Count);
end;

function IdentifierFromBytes(ABytes: PAnsiChar; ACount: Integer): String;
var
  I: Integer;
begin
  for I := 0 to ACount - 1 do
    if Ord(ABytes[I]) >= $80 then
      Exit(IdentifierFromBytes(ABytes, ACount, True));
  Result := IdentifierFromBytes(ABytes, ACount, False);
end;

function IdentifierFromBytes(ABytes: PAnsiChar; ACount: Integer; ABeyondAscii: Boolean): String;
var
  Chars: Integer;
begin
  if ABeyondAscii then
  begin
    Chars := MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, ABytes, ACount, nil, 0);
    if Chars > 0 then
    begin
      SetLength(Result, Chars);
      MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, ABytes, ACount, PChar(Result), Chars);
      Exit;
    end;
  end;
  SetString(Result, ABytes, ACount);
end;

end.
