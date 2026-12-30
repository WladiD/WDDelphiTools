// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.SharedDebugInfo;

// The .rsm file of a fixture program, read once for all the tests that
// only look things up in it. Reading it takes a fifth of a second, which
// adds up over the hundreds of tests that each want a single lookup.
//
// What these functions hand out is borrowed: a test must not free it and
// must not change anything in it. A test that is about the loading
// itself, or that needs a reader in a state of its own, creates its own.

interface

uses

  DPT.Rsm.Reader,
  DPT.Rsm.Scanner;

/// <summary>
///   The reader of the .rsm file of the program AExePath, as
///   TRsmReader.LoadFromFile leaves it.
/// </summary>
function SharedRsmReader(const AExePath: String): TRsmReader;

/// <summary>
///   The scanner of the .rsm file of the program AExePath, as
///   TRsmScanner.LoadFromFile leaves it: before the passes that a reader
///   runs over it.
/// </summary>
function SharedRsmScanner(const AExePath: String): TRsmScanner;

implementation

uses

  System.Generics.Collections,
  System.SysUtils;

var
  Readers : TObjectDictionary<String, TRsmReader>;
  Scanners: TObjectDictionary<String, TRsmScanner>;

function SharedRsmReader(const AExePath: String): TRsmReader;
var
  Key: String;
begin
  Key := AnsiLowerCase(ExpandFileName(AExePath));
  if Readers.TryGetValue(Key, Result) then
    Exit;
  Result := TRsmReader.Create;
  try
    Result.LoadFromFile(AExePath);
  except
    Result.Free;
    raise;
  end;
  Readers.Add(Key, Result);
end;

function SharedRsmScanner(const AExePath: String): TRsmScanner;
var
  Key: String;
begin
  Key := AnsiLowerCase(ExpandFileName(AExePath));
  if Scanners.TryGetValue(Key, Result) then
    Exit;
  Result := TRsmScanner.Create;
  try
    Result.LoadFromFile(AExePath);
  except
    Result.Free;
    raise;
  end;
  Scanners.Add(Key, Result);
end;

initialization
  Readers := TObjectDictionary<String, TRsmReader>.Create([doOwnsValues]);
  Scanners := TObjectDictionary<String, TRsmScanner>.Create([doOwnsValues]);

finalization
  Scanners.Free;
  Readers.Free;

end.
