// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Identifiers;

// How two names of a Delphi program compare and how the bytes of one are
// read (DPT.Identifiers). What the compiler does with such names is
// shown by the fixture DebugTarget.NonAscii.pas, which compiles only
// because it takes lübertrag for LÜbertrag and LΛ for Lλ.

interface

uses

  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Identifiers;

type

  [TestFixture]
  TIdentifierTests = class
  public
    [Test]
    procedure TestSameIdentifier;
    [Test]
    procedure TestIdentifierKey;
    [Test]
    procedure TestIdentifierFromBytes;
  end;

implementation

{ TIdentifierTests }

/// <summary>
///   Two names are the same when they differ in the case of letters only,
///   of the letters beyond ASCII as well. Nothing else makes two names
///   the same: no other pair of characters, and no letter that is written
///   with two in another spelling.
/// </summary>
procedure TIdentifierTests.TestSameIdentifier;
begin
  Assert.IsTrue(SameIdentifier('', ''));
  Assert.IsTrue(SameIdentifier('TFoo.Bar_9', 'tfoo.BAR_9'));
  Assert.IsTrue(SameIdentifier('LÜbertrag', 'lübertrag'));
  Assert.IsTrue(SameIdentifier('LÄußeres', 'läußeres'));
  Assert.IsTrue(SameIdentifier('Lλ', 'LΛ'));
  Assert.IsTrue(SameIdentifier('L数', 'l数'));
  Assert.IsTrue(SameIdentifier('TNaBeleg.Prüfe', 'tnabeleg.PRÜFE'));

  Assert.IsFalse(SameIdentifier('Foo', 'Fo'), 'Another length');
  Assert.IsFalse(SameIdentifier('Fo', 'Foo'), 'Another length');
  Assert.IsFalse(SameIdentifier('Foo', 'Fou'));
  // Characters that differ in the bit that tells the two cases of a
  // letter apart, and are no letters.
  Assert.IsFalse(SameIdentifier('A@', 'A`'));
  Assert.IsFalse(SameIdentifier('A[0]', 'A{0}'));
  Assert.IsFalse(SameIdentifier('A_', 'A'#$7F));
  Assert.IsFalse(SameIdentifier('A1', 'A'#$11));
  Assert.IsFalse(SameIdentifier('Länge', 'Lange'), 'A letter with dots is not the letter without');
  Assert.IsFalse(SameIdentifier('Lünge', 'Länge'));
  Assert.IsFalse(SameIdentifier('Maß', 'Mas'));
  Assert.IsFalse(SameIdentifier('Lλ', 'Lμ'));
  Assert.IsFalse(SameIdentifier('L数', 'L敵'));
end;

/// <summary>
///   The key of a name is the same for every spelling the compiler takes
///   for the same name, and different for two names it tells apart. The
///   name it is made from stays as it was.
/// </summary>
procedure TIdentifierTests.TestIdentifierKey;
var
  Name: String;
begin
  Assert.AreEqual('', IdentifierKey(''));
  Assert.AreEqual('tfoo.bar_9<x,y>', IdentifierKey('TFoo.Bar_9<X,Y>'));
  Assert.AreEqual('@[`{', IdentifierKey('@[`{'), 'Only letters change');
  Assert.AreEqual('lübertrag', IdentifierKey('LÜBERTRAG'));
  Assert.AreEqual(IdentifierKey('LÜbertrag'), IdentifierKey('lübertrag'));
  Assert.AreEqual(IdentifierKey('Lλ'), IdentifierKey('LΛ'));
  Assert.AreEqual('straße', IdentifierKey('Straße'));
  Assert.AreNotEqual(IdentifierKey('Länge'), IdentifierKey('Lange'));
  Assert.AreNotEqual(IdentifierKey('Straße'), IdentifierKey('Strasse'));

  Name := 'LÜ' + IntToStr(1);
  Assert.AreEqual('lü1', IdentifierKey(Name));
  Assert.AreEqual('LÜ1', Name, 'The name itself is not changed');
end;

/// <summary>
///   The bytes of a name are UTF-8. Bytes that are no UTF-8 are taken in
///   the code page of the system, as a name was read before.
/// </summary>
procedure TIdentifierTests.TestIdentifierFromBytes;
const
  Plain  : array[0..2] of Byte = ($46, $6F, $6F);
  Sharp  : array[0..6] of Byte = ($54, $4E, $61, $4D, $61, $C3, $9F);
  Three  : array[0..3] of Byte = ($4C, $E6, $95, $B0);
  NoUtf8 : array[0..3] of Byte = ($41, $6C, $74, $FC);
begin
  Assert.AreEqual('', IdentifierFromBytes(nil, 0));
  Assert.AreEqual('Foo', IdentifierFromBytes(@Plain[0], 3));
  Assert.AreEqual('Fo', IdentifierFromBytes(@Plain[0], 2), 'As many bytes as given');
  Assert.AreEqual('TNaMaß', IdentifierFromBytes(@Sharp[0], 7));
  Assert.AreEqual('L数', IdentifierFromBytes(@Three[0], 4));
  Assert.AreEqual(TEncoding.ANSI.GetString(TBytes.Create($41, $6C, $74, $FC)), IdentifierFromBytes(@NoUtf8[0], 4),
    'No UTF-8: the code page of the system');
  // The caller that knows of no byte beyond ASCII gets the bytes as they
  // are, without a look at them.
  Assert.AreEqual('TNaMaß', IdentifierFromBytes(@Sharp[0], 7, True));
  Assert.AreEqual('Foo', IdentifierFromBytes(@Plain[0], 3, False));
end;

initialization
  TDUnitX.RegisterTestFixture(TIdentifierTests);

end.
