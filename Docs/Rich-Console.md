# Rich Console Logger

## Purpose

`TDUnitXRichConsoleLogger` (`Source/DUnitX.Loggers.Console.Rich.pas`) is an
optional replacement for `TDUnitXConsoleLogger`. It uses the
[VSoft.AnsiConsole](https://github.com/VSoftTechnologies/VSoft.AnsiConsole)
library to show what the run is doing now, and it works well when fixtures run
in parallel (`-m:x`).

The unit is not part of the DUnitX runtime packages, because it depends on
VSoft.AnsiConsole. A project that does not use the unit does not need the
package.

## Requirements

- Delphi XE3 or later, Win32 or Win64. VSoft.AnsiConsole does not support
  Delphi XE2.
- The `VSoft.AnsiConsole` DPM package (it brings in `VSoft.System.Console`).
- Parallel fixtures need Delphi 11 or later. On older versions the logger
  shows one worker row.

## What it shows

On an interactive console with ANSI support, a footer is pinned to the bottom
of the window:

```
✓ Demo.TConnectionTests  6 passed  3.36 s
  ✘ FAILED Demo.TJsonParserTests.CountsNestedArrayItems - Expected [3] but got [2]
✘ Demo.TJsonParserTests  7 passed, 1 failed  661 ms
 ⠸ 1  TConnectionTests › Connects.Primary             0/6    0.3s  authenticating
 ⠼ 2  TReportTests › ExportsPdf                       3/4    1.5s  writing PDF
 ⠦ 3  THttpClientTests › DownloadsLargeFile           5/6    2.6s  downloading 50%
 ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━  87%  62/71  ✓ 56  ✘ 2  ! 2  ○ 2  0:02
```

- One row per worker thread: a spinner, the fixture and the current test (or
  fixture setup/teardown), the fixture's progress, how long the test has run,
  and the latest `Status` or `Log` text. A test that runs longer than
  `SlowTestThresholdMs` turns yellow. The columns only grow during a run, so
  they do not move from one redraw to the next.
- A progress bar coloured by result, with counts of passed, failed, errored
  and ignored tests, and the elapsed time.
- Above the footer, one line per completed fixture (a green ✓, a red ✘, or a
  yellow ○ when all its tests were ignored), one line per failure as it
  happens, and any warnings or errors that tests log.

At the end of the run the footer is removed and a report follows: each
failure in full (message, expected and actual values, exception class,
location, stack trace, log messages), the slowest tests when
`ShowSlowestTests` is set, and a summary.

## Redirected output

When the output is redirected to a file or a pipe (CI logs, for example), the
logger writes plain lines only. There is no cursor movement and no footer.
Each fixture line starts with a `[completed/total]` counter instead. Without
colour, fixture lines show the words `PASS`, `FAIL` or `SKIP` in place of the
symbols, so a log is easy to search. The report at the end is the same.

Colour follows the console's capabilities. `NO_COLOR` turns colour off, and
`CLICOLOR_FORCE=1` turns it on for redirected output (still without cursor
movement).

## Usage

Install the package into the test project:

```
dpm install VSoft.AnsiConsole MyTests.dproj --compiler=13.0
```

Then use the rich logger in place of `TDUnitXConsoleLogger`:

```delphi
uses
  DUnitX.TestFramework,
  DUnitX.Loggers.Console.Rich;

var
  runner : ITestRunner;
  logger : TDUnitXRichConsoleLogger;
begin
  TDUnitX.CheckCommandLine;
  runner := TDUnitX.CreateRunner;
  runner.UseRTTI := True;

  logger := TDUnitXRichConsoleLogger.Create;
  logger.ShowPassedFixtures := TDUnitX.Options.ConsoleMode <> TDunitXConsoleMode.Quiet;
  runner.AddLogger(logger);

  System.ExitCode := TDUnitX.ExitCodeFor(runner.Execute);
end.
```

Use only one console logger at a time. Other loggers, such as the NUnit XML
logger, can be added as usual.

## Options

| Property | Default | Meaning |
|---|---|---|
| `ShowPassedFixtures` | `True` | When `False`, only fixtures with failures, errors or leaks are listed. |
| `ShowSlowestTests` | `False` | Add a "Slowest tests" section to the report. |
| `SlowTestCount` | `5` | How many tests the "Slowest tests" section lists. |
| `SlowTestThresholdMs` | `1000` | A running test turns yellow after this time. |
| `RefreshIntervalMs` | `100` | How often the footer is redrawn (minimum 50). |
| `SpinnerKind` | `TSpinnerKind.Dots` | Any spinner from VSoft.AnsiConsole. |

The constructor takes a `TRichConsoleDisplayMode`:

- `Auto` (default): live footer on an interactive ANSI console, plain lines
  otherwise.
- `Live`: always use the footer, even when redirected (writes escape codes).
- `Plain`: never use the footer.

A second constructor takes an `IAnsiConsole`, for output to a console made with
`VSoft.AnsiConsole.Console.CreateAnsiConsole`.

## Notes

- Use `Status`, `Log` or `WriteLn` inside tests. DUnitX sends these to the
  loggers, and the rich logger shows them in the worker's row.
  `System.Writeln` writes to the console directly. The logger notices that the
  cursor moved and draws a new footer below that output, so nothing is
  overwritten, but a copy of the old footer stays in the scrollback.
- Output written through `AnsiConsole` from inside a test goes above the
  footer, because it passes through the same console.
- If the process is ended with Ctrl+C while the footer is shown, the cursor is
  made visible again.

## Example

`Examples/DUnitXRichConsole.dpr` (Delphi 13, Win32 and Win64) runs the
`DUnitX.Examples.General` fixtures and a set of demo fixtures
(`Examples/DUnitX.Examples.RichConsole.pas`) on 4 threads. Pass `-m:1` to run
them one at a time. Set `DUNITX_RICH_MODE` to `live`, `plain` or `auto` to
choose the display mode.
