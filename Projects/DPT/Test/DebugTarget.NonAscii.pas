unit DebugTarget.NonAscii;

// Fixture unit for Test.DPT.NonAsciiNames: names with letters outside
// ASCII, which the compiler writes as UTF-8 into the debug information.
//
// Declared here:
//
//   * NaSumme -- parameters and locals with such names, by value and by
//     const, between and in front of names that are plain ASCII: what
//     stands behind such a record must be read as before. Lλ and L数
//     have letters of two and of three bytes; LÄußeres is an inline
//     variable.
//   * TNaBeleg.Prüfe -- a method with such a name, a var parameter and a
//     local, in a class whose fields and property have such names too.
//   * TNaÄnderung -- the class of the instance Prüfe runs on, a descendant
//     of TNaBeleg with a field and a property of its own: the debugger
//     reads the name of the class from the running program to find them.
//   * INaPrüfer, TNaPrüfer -- an interface reference; the debugger names
//     the class behind it, again from the running program.
//   * ENaGrößer, ENaÜberlauf -- two exceptions NonAsciiProbe raises and
//     handles, in this order, behind NaSchnell: the debugger reads the
//     class of an exception from the running program and compares it
//     with the classes it was told to ignore. They are raised only when
//     the environment variable DPT_NA_EXCEPTIONS is set, which the test
//     of this unit does: the tests that run the program to its end
//     count on the exceptions DebugTarget.dpr itself raises and no
//     others.
//   * TNaGröße, TNaMaß -- an enumeration and a record with such names for
//     the type, the constants and the fields.
//   * GNaZähler -- a unit variable.
//   * NaZeichen -- a parameter and a local named with a character that
//     is no letter. The compiler takes such a character of the Basic
//     Multilingual Plane as part of a name (the two here compile); one
//     beyond that plane, a letter or not, is error E2038 (tried with
//     U+10400, a letter, and U+1F600).
//   * NaSchnell -- compiled with optimisation, which keeps the parameter
//     and the local in registers: the other form of the records.
//   * NonAsciiProbe -- the routine DebugTarget.dpr calls.
//
// Every value follows from the argument of NonAsciiProbe; the tests
// repeat the rules. Nothing with such a letter is written to the
// console.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  System.SysUtils;

type

  ENaGrößer = class(Exception);
  ENaÜberlauf = class(Exception);

  TNaGröße = (ngKlein, ngGroß, ngRiesig);

  TNaMaß = record
    NaLänge : Integer;
    NaBreite: Integer;
  end;

  INaPrüfer = interface
    ['{6C0E3B0B-52F0-4F0F-9B6C-7C6A7E3C2D41}']
    function NaErgebnis: Integer;
  end;

  TNaPrüfer = class(TInterfacedObject, INaPrüfer)
  public
    function NaErgebnis: Integer;
  end;

  TNaBeleg = class
  public
    FNaMenge : Integer;
    FNaStraße: String;
    FNaGröße : TNaGröße;
    FNaPrüfer: INaPrüfer;
    function Prüfe(AAufmaß: Integer; var AÄnderung: Integer): Integer;
    property NaStraße: String read FNaStraße;
  end;

  TNaÄnderung = class(TNaBeleg)
  public
    FNaZusatz: Integer;
    property NaZusätzlich: Integer read FNaZusatz;
  end;

var

  GNaZähler: Integer;

procedure NonAsciiProbe(ASeed: Integer);

implementation

function NaSumme(AAufmaßbeleg: Integer; const ARaumbücher: String; AGröße: TNaGröße; const AMaß: TNaMaß;
  ALetzter: Integer): Integer;
var
  LÜbertrag: Integer;
  LStraße  : String;
  Lλ       : Integer;
  L数      : Integer;
  LDanach  : Integer;
begin
  LÜbertrag := AAufmaßbeleg + 1;
  LStraße := ARaumbücher + 'ß';
  Lλ := AMaß.NaLänge * 2;
  L数 := AMaß.NaBreite * 3;
  LDanach := ALetzter + 7;
  var LÄußeres: Integer := LÜbertrag + Ord(AGröße);
  // In another case of the letters, which the compiler takes for the same
  // names.
  Result := lübertrag + LΛ + L数 + LDanach + läußeres + Length(LStraße);
  Writeln('NonAscii ', Result); Flush(Output); // NA-BP: Summe
end;

function TNaPrüfer.NaErgebnis: Integer;
begin
  Result := 1;
end;

function TNaBeleg.Prüfe(AAufmaß: Integer; var AÄnderung: Integer): Integer;
var
  LGeprüft: Integer;
begin
  LGeprüft := AAufmaß + FNaMenge + FNaPrüfer.NaErgebnis - 1;
  AÄnderung := AÄnderung + LGeprüft;
  Result := LGeprüft;
  Writeln('NonAsciiMethod ', Result, ' ', Length(NaStraße)); Flush(Output); // NA-BP: Methode
end;

function NaZeichen(A€: Integer): Integer;
var
  L☺: Integer;
begin
  L☺ := A€ + 1;
  Result := L☺ + A€;
  Writeln('NonAsciiSign ', Result); Flush(Output); // NA-BP: Zeichen
end;

{$O+}
function NaSchnell(AÖffnung, AZweiter: Integer): Integer;
var
  LÖl: Integer;
begin
  LÖl := AÖffnung * 3 + AZweiter;
  Writeln('NonAsciiFast ', LÖl); Flush(Output); // NA-BP: Schnell
  Result := LÖl + AÖffnung;
end;
{$O-}

procedure NonAsciiProbe(ASeed: Integer);
var
  LBeleg   : TNaBeleg;
  LMaß     : TNaMaß;
  LÄnderung: Integer;
begin
  GNaZähler := ASeed + 4;
  LMaß.NaLänge := ASeed + 1;
  LMaß.NaBreite := ASeed + 2;
  Inc(GNaZähler, NaSumme(ASeed, 'Raumbücher', ngGroß, LMaß, ASeed + 3));
  LBeleg := TNaÄnderung.Create;
  try
    TNaÄnderung(LBeleg).FNaZusatz := ASeed + 10;
    LBeleg.FNaPrüfer := TNaPrüfer.Create;
    LBeleg.FNaMenge := ASeed + 5;
    LBeleg.FNaStraße := 'Hauptstraße';
    LBeleg.FNaGröße := ngRiesig;
    LÄnderung := ASeed + 6;
    Inc(GNaZähler, LBeleg.Prüfe(ASeed + 7, LÄnderung));
    Inc(GNaZähler, LÄnderung);
  finally
    LBeleg.Free;
  end;
  Inc(GNaZähler, NaSchnell(ASeed + 8, ASeed + 9));
  if GetEnvironmentVariable('DPT_NA_EXCEPTIONS') <> '' then
  begin
    try
      raise ENaGrößer.Create('NonAscii');
    except
      on ENaGrößer do
        Inc(GNaZähler);
    end;
    try
      raise ENaÜberlauf.Create('NonAscii');
    except
      on ENaÜberlauf do
        Inc(GNaZähler);
    end;
  end;
  Inc(GNaZähler, NaZeichen(ASeed));
end;

end.
