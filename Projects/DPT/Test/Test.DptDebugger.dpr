program Test.DptDebugger;

{$APPTYPE CONSOLE}
{$STRONGLINKTYPES ON}
{$IFDEF WIN32}
  {$SetPEFlags $20} // IMAGE_FILE_LARGE_ADDRESS_AWARE
{$ENDIF}

uses
  System.SysUtils,
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.TestFramework,
  DPT.Debugger.DebugInfoCache,

  Test.DPT.Debugger,
  Test.DPT.DebugInfoCache,
  Test.DPT.Issue21,
  Test.DPT.MapFileParser,
  Test.DPT.McpFixture,
  Test.DPT.MCP.Server,
  Test.DPT.Rsm.LocalsReader,
  Test.DPT.Rsm.Model,
  Test.DPT.Rsm.Scanner,
  Test.DPT.Rsm.SubRecords,
  Test.DPT.Rsm.TypeDefs,
  Test.DPT.Rsm.Closures,
  Test.DPT.Rsm.Fields,
  Test.DPT.Rsm.FieldTypes,
  Test.DPT.Numbers,
  Test.DPT.Sets,
  Test.DPT.RefParams,
  Test.DPT.RecordParams,
  Test.DPT.EntryParams,
  Test.DPT.ReturnTypes,
  Test.DPT.NonAsciiNames,
  Test.DPT.Identifiers,
  Test.DPT.InlineBlocks,
  Test.DPT.CharTypes,
  Test.DPT.ClosureSelf,
  Test.DPT.ImplicitSelf,
  Test.DPT.PauseSignals,
  Test.DPT.SessionLifetime,
  Test.DPT.Rsm.GenericInstances,
  Test.DPT.Rsm.Parents,
  Test.DPT.Rsm.Properties,
  Test.DPT.Rsm.TypeIndex,
  Test.DPT.Rsm.UnitEnums,
  Test.DPT.Rsm.Reader,
  Test.DPT.Rsm.Taifun,
  Test.DPT.Td32.Reader,
  Test.DPT.Win64.Unwind;

var
  runner: ITestRunner;
  results: IRunResults;
  logger: ITestLogger;
  nunitLogger : ITestLogger;
begin
  // The tests start hundreds of debuggers on the same few fixture
  // programs. Their debug information is parsed once and kept for all of
  // them: the two fixtures, each with and without its .map file, and
  // room for the files that single tests bring along.
  TDebugInfoCache.Capacity := 16;
  try
    //Check command line options, will exit if invalid
    TDUnitX.CheckCommandLine;
    //Create the test runner
    runner := TDUnitX.CreateRunner;
    //Tell the runner to use RTTI to find Fixtures
    runner.UseRTTI := True;
    //When true, Assertions must be made during tests;
    runner.FailsOnNoAsserts := False;

    //tell the runner how we will log things
    //Log to the console window if desired
    if TDUnitX.Options.ConsoleMode <> TDunitXConsoleMode.Off then
    begin
      logger := TDUnitXConsoleLogger.Create(TDUnitX.Options.ConsoleMode = TDunitXConsoleMode.Quiet);
      runner.AddLogger(logger);
    end;
    //Generate an NUnit compatible XML File
    nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    runner.AddLogger(nunitLogger);

    //Run tests
    results := runner.Execute;
    if not results.AllPassed then
      System.ExitCode := EXIT_ERRORS;

    {$IFNDEF CI}
    //We don't want this happening when running under CI.
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
    {$ENDIF}
  except
    on E: Exception do
      System.Writeln(E.ClassName, ': ', E.Message);
  end;
end.
