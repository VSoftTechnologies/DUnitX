program DUnitXRichConsole;

(*
  Rich console logger example for DUnitX.

  Uses TDUnitXRichConsoleLogger (Source\DUnitX.Loggers.Console.Rich.pas) in
  place of TDUnitXConsoleLogger. That unit needs the VSoft.AnsiConsole DPM
  package, which this project references:

    dpm install VSoft.AnsiConsole DUnitXRichConsole.dproj --compiler=13.0

  Fixtures run on 4 threads unless -m:x is given (-m:1 runs them one at a
  time). Parallel fixtures need Delphi 11 or later. On an interactive console
  the example waits for <Enter> at the end; --exit:continue turns that off.

  Set the environment variable DUNITX_RICH_MODE to live, plain or auto to
  choose the display mode. The default is auto: live on an interactive
  console, plain when the output is redirected.

  See Docs/Rich-Console.md.
*)

{$APPTYPE CONSOLE}
{$STRONGLINKTYPES ON}

uses
  System.SysUtils,
  VSoft.AnsiConsole,
  DUnitX.TestFramework,
  DUnitX.Loggers.XML.NUnit,
  DUnitX.Loggers.Console.Rich in '..\Source\DUnitX.Loggers.Console.Rich.pas',
  DUnitX.Examples.General in 'DUnitX.Examples.General.pas',
  DUnitX.Examples.RichConsole in 'DUnitX.Examples.RichConsole.pas';

function DisplayModeFromEnvironment : TRichConsoleDisplayMode;
var
  value : string;
begin
  value := GetEnvironmentVariable('DUNITX_RICH_MODE');
  if SameText(value, 'live') then
    result := TRichConsoleDisplayMode.Live
  else if SameText(value, 'plain') then
    result := TRichConsoleDisplayMode.Plain
  else
    result := TRichConsoleDisplayMode.Auto;
end;

var
  runner : ITestRunner;
  results : IRunResults;
  richLogger : TDUnitXRichConsoleLogger;
  logger : ITestLogger;
  nunitLogger : ITestLogger;
begin
  try
    //Defaults for this example. The command line can override both
    //(-m:1 runs the fixtures one at a time, --exit:continue does not wait).
    TDUnitX.Options.MaxDegreeOfParallelism := 2;
    TDUnitX.Options.ExitBehavior := TDUnitXExitBehavior.Pause;

    //Check command line options, will exit if invalid
    TDUnitX.CheckCommandLine;

//    TDUnitX.Options.ConsoleMode := TDunitXConsoleMode.Quiet;

    //The runner reads MaxDegreeOfParallelism when it is created.
    runner := TDUnitX.CreateRunner;
    runner.UseRTTI := True;
    runner.FailsOnNoAsserts := False;

    if TDUnitX.Options.ConsoleMode <> TDunitXConsoleMode.Off then
    begin
      richLogger := TDUnitXRichConsoleLogger.Create(DisplayModeFromEnvironment);
      //Quiet mode lists only the fixtures that did not pass.
      richLogger.ShowPassedFixtures := TDUnitX.Options.ConsoleMode <> TDunitXConsoleMode.Quiet;
      richLogger.ShowSlowestTests := true;
      logger := richLogger;
      runner.AddLogger(logger);
    end;

    if TDUnitX.Options.XMLOutputFile <> '' then
    begin
      nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
      runner.AddLogger(nunitLogger);
    end;

    results := runner.Execute;
    System.ExitCode := TDUnitX.ExitCodeFor(results);

    //Do not wait for <Enter> when the output is redirected.
    if (TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause) and AnsiConsole.Profile.Capabilities.Interactive then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
  except
    on E : Exception do
    begin
      System.Writeln(E.ClassName, ': ', E.Message);
      System.ExitCode := EXIT_ERRORS;
    end;
  end;
end.
