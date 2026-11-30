{***************************************************************************}
{                                                                           }
{           DUnitX                                                          }
{                                                                           }
{           Copyright (C) 2026 Vincent Parrett & Contributors               }
{                                                                           }
{           vincent@finalbuilder.com                                        }
{           http://www.finalbuilder.com                                     }
{                                                                           }
{                                                                           }
{***************************************************************************}
{                                                                           }
{  Licensed under the Apache License, Version 2.0 (the "License");          }
{  you may not use this file except in compliance with the License.         }
{  You may obtain a copy of the License at                                  }
{                                                                           }
{      http://www.apache.org/licenses/LICENSE-2.0                           }
{                                                                           }
{  Unless required by applicable law or agreed to in writing, software      }
{  distributed under the License is distributed on an "AS IS" BASIS,        }
{  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. }
{  See the License for the specific language governing permissions and      }
{  limitations under the License.                                           }
{                                                                           }
{***************************************************************************}

unit DUnitX.Loggers.Console.Rich;

///  A rich console logger built on VSoft.AnsiConsole
///  (https://github.com/VSoftTechnologies/VSoft.AnsiConsole).
///
///  This unit is optional. It is not part of the DUnitX runtime packages,
///  because it depends on the VSoft.AnsiConsole package. Add this unit to a
///  test project together with the VSoft.AnsiConsole DPM package, and use
///  TDUnitXRichConsoleLogger in place of TDUnitXConsoleLogger.
///
///  On an interactive console that supports ANSI escape codes, a footer is
///  pinned to the bottom of the window. It shows one row per worker thread
///  (spinner, fixture, current test, elapsed time, latest Status text) and a
///  progress bar with live counts. Completed fixtures and failures scroll
///  above the footer. At the end of the run a report shows the failures in
///  full, the slowest tests and a summary.
///
///  When the output is redirected (a file, a pipe, a CI log) the logger writes
///  plain lines only - no cursor movement - and uses colour only when the
///  console reports that it supports it.
///
///  Requires Delphi XE3 or later (a limit of VSoft.AnsiConsole). Fixtures run
///  in parallel only on Delphi 11 or later (see TDUnitX.Options.MaxDegreeOfParallelism).

interface

{$I DUnitX.inc}

{$IF CompilerVersion < 24.0}
  {$MESSAGE ERROR 'DUnitX.Loggers.Console.Rich needs Delphi XE3 or later, because VSoft.AnsiConsole does not support Delphi XE2.'}
{$IFEND}

uses
  System.Classes,
  System.SysUtils,
  System.SyncObjs,
  System.Diagnostics,
  System.Generics.Collections,
  VSoft.AnsiConsole,
  VSoft.AnsiConsole.Rendering,
  DUnitX.TestFramework,
  DUnitX.Loggers.Null;

{$SCOPEDENUMS ON}

type
  ///  How TDUnitXRichConsoleLogger presents a run.
  TRichConsoleDisplayMode = (
    ///  Live when the console is interactive and supports ANSI escape codes,
    ///  otherwise Plain.
    Auto,
    ///  A footer pinned to the bottom of the console, redrawn several times a
    ///  second. Forcing this mode on redirected output writes escape codes
    ///  into the output.
    Live,
    ///  One line per event and no cursor movement. Safe for files, pipes and
    ///  CI logs.
    Plain
  );

  TDUnitXRichConsoleLogger = class(TDUnitXNullLogger)
  private
    type
      TWorkerPhase = (Idle, Starting, FixtureSetup, TestSetup, Running, TestTeardown, FixtureTeardown);

      //What one worker thread is doing now.
      TWorkerSlot = record
        ThreadId : TThreadID;
        Busy : Boolean;
        Phase : TWorkerPhase;
        FixtureKey : string;
        FixtureName : string;
        TestName : string;
        PhaseStartMs : Int64;
        StatusText : string;
        StatusLevel : TLogLevel;
      end;

      //Result counts for one fixture, kept by the logger because the runner
      //only rolls fixture results up at the end of the run.
      TFixtureTally = record
        Total : Integer;
        Passed : Integer;
        Failed : Integer;
        Errors : Integer;
        Ignored : Integer;
        Leaks : Integer;
        StartMs : Int64;
      end;

      //A copy of a failed test's details, taken when the failure is reported.
      //The test objects behind ITestResult can be gone by the end of the run.
      TFailureInfo = record
        FullName : string;
        ResultType : TTestResultType;
        Message : string;
        ExceptionClassName : string;
        LocationInfo : string;
        IsComparable : Boolean;
        Expected : string;
        Actual : string;
        StackTrace : string;
        LogMessages : TLogMessageArray;
      end;

      TTestTiming = record
        FullName : string;
        DurationMs : Int64;
      end;

      //Attached to the console's render pipeline while the footer is live.
      //Every write to the console then moves the cursor back to the top of
      //the footer, writes the new content over it, and draws the footer again
      //below. This also places output from other code that writes through
      //the same IAnsiConsole above the footer.
      TFooterHook = class(TInterfacedObject, IRenderHook)
      private
        FLock : TCriticalSection;
        FFooter : IRenderable;
        FLastHeight : Integer;
        FFinished : Boolean;
        FNeedNewLine : Boolean;
      public
        constructor Create;
        destructor Destroy; override;
        procedure SetFooter(const value : IRenderable);
        procedure SetLastHeight(const value : Integer);
        procedure ForgetFooter(const needNewLine : Boolean);
        procedure Finish;
        function Process(const options : TRenderOptions; const items : TRenderables) : TRenderables;
      end;

      //Redraws the footer so that the spinners and timers move.
      TTickerThread = class(TThread)
      private
        FOwner : TDUnitXRichConsoleLogger;
        FWakeEvent : TEvent;
        FIntervalMs : Integer;
      protected
        procedure Execute; override;
      public
        constructor Create(const owner : TDUnitXRichConsoleLogger; const intervalMs : Integer);
        destructor Destroy; override;
        procedure Wake;
      end;

  private
    FConsole : IAnsiConsole;
    FRequestedMode : TRichConsoleDisplayMode;
    FTrackCursor : Boolean;
    FLock : TCriticalSection;
    FStopwatch : TStopwatch;
    FLive : Boolean;
    FFooterHook : TFooterHook;
    FFooterHookRef : IRenderHook;
    FTicker : TTickerThread;
    FSpinner : ISpinner;
    FUnicode : Boolean;
    FColor : Boolean;
    FNoWrap : Boolean;
    FCursorKnown : Boolean;
    FCursorX : Integer;
    FCursorY : Integer;
    FLastFooterText : string;
    FNameColumnWidth : Integer;
    FCounterColumnWidth : Integer;
    FFormat : TFormatSettings;

    FSlots : TArray<TWorkerSlot>;
    FSlotByThread : TDictionary<TThreadID, Integer>;
    FTallies : TDictionary<string, TFixtureTally>;
    FFailures : TList<TFailureInfo>;
    FTimings : TList<TTestTiming>;

    FTotal : Integer;
    FCompleted : Integer;
    FPassed : Integer;
    FFailed : Integer;
    FErrors : Integer;
    FIgnored : Integer;
    FLeaks : Integer;
    FFixtureCount : Integer;
    FThreadsHint : Integer;

    FShowPassedFixtures : Boolean;
    FShowSlowestTests : Boolean;
    FSlowTestCount : Integer;
    FSlowTestThresholdMs : Integer;
    FRefreshIntervalMs : Integer;
    FSpinnerKind : TSpinnerKind;

    procedure SetRefreshIntervalMs(const value : Integer);

    //Unless noted otherwise, the methods below expect FLock to be held.
    function NowMs : Int64;
    function Glyph(const unicodeText, asciiText : string) : string;
    function SlotIndex(const threadId : TThreadID; const create : Boolean) : Integer;
    function SlotTestText(const index : Integer) : string;
    function CountRunnableTests(const fixture : ITestFixtureInfo; out longestName : Integer) : Integer;
    procedure ClaimSlotForFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo; const phase : TWorkerPhase);
    procedure CountResult(const testResult : ITestResult; const resultType : TTestResultType);
    procedure RecordFailure(const testResult : ITestResult; const resultType : TTestResultType);

    procedure StartLive;
    procedure StopLive;      //Call without FLock held.
    procedure HandleError;   //Call without FLock held.
    function Tick : Boolean; //Called by the ticker thread, without FLock held.
    procedure Redraw(const force : Boolean);
    procedure UpdateFooter;
    procedure EmitRenderable(const renderable : IRenderable; const noWrap : Boolean);
    procedure EmitLine(const markup : string);
    procedure EmitBlankLine;
    procedure WriteControl(const code : string);
    procedure CheckForeignOutput;
    procedure RememberCursor;

    function BuildFooterText : string;
    function BuildWorkerRow(const index : Integer; const atMs : Int64; const lineWidth, nameWidth, counterWidth, slotDigits, spinWidth : Integer) : string;
    function SlotCounterText(const index : Integer) : string;
    function BuildProgressLine(const lineWidth : Integer) : string;
    function BuildProgressBar(const width, total : Integer) : string;
    function BuildFailurePanel(const info : TFailureInfo) : IRenderable;
    function FormatDuration(const ms : Int64) : string;
    function FormatSeconds(const ms : Int64) : string;
    function FormatClock(const ms : Int64) : string;
    procedure WriteHeader;
    procedure WriteFixtureLine(const fullName : string; const tally : TFixtureTally; const durationMs : Int64);
    procedure WriteFailureNotice(const info : TFailureInfo);
    procedure WriteSlowestTests;
    procedure WriteReport(const runResults : IRunResults);
  protected
    procedure OnTestingStarts(const threadId : TThreadID; testCount, testActiveCount : Cardinal); override;
    procedure OnStartTestFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo); override;
    procedure OnSetupFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo); override;
    procedure OnEndSetupFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo); override;
    procedure OnBeginTest(const threadId : TThreadID; const Test : ITestInfo); override;
    procedure OnSetupTest(const threadId : TThreadID; const Test : ITestInfo); override;
    procedure OnExecuteTest(const threadId : TThreadID; const Test : ITestInfo); override;
    procedure OnTestSuccess(const threadId : TThreadID; const Test : ITestResult); override;
    procedure OnTestError(const threadId : TThreadID; const Error : ITestError); override;
    procedure OnTestFailure(const threadId : TThreadID; const Failure : ITestError); override;
    procedure OnTestIgnored(const threadId : TThreadID; const AIgnored : ITestResult); override;
    procedure OnTestMemoryLeak(const threadId : TThreadID; const Test : ITestResult); override;
    procedure OnLog(const logType : TLogLevel; const msg : string); override;
    procedure OnTeardownTest(const threadId : TThreadID; const Test : ITestInfo); override;
    procedure OnEndTest(const threadId : TThreadID; const Test : ITestResult); override;
    procedure OnTearDownFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo); override;
    procedure OnEndTestFixture(const threadId : TThreadID; const results : IFixtureResult); override;
    procedure OnTestingEnds(const RunResults : IRunResults); override;
  public
    ///  Writes to the shared AnsiConsole.Console.
    constructor Create(const displayMode : TRichConsoleDisplayMode = TRichConsoleDisplayMode.Auto); overload;
    ///  Writes to the console given, for example one made with
    ///  VSoft.AnsiConsole.Console.CreateAnsiConsole for a custom output.
    constructor Create(const console : IAnsiConsole; const displayMode : TRichConsoleDisplayMode = TRichConsoleDisplayMode.Auto); overload;
    destructor Destroy; override;

    ///  List every completed fixture (default). When False, only fixtures with
    ///  failures, errors or leaks are listed.
    property ShowPassedFixtures : Boolean read FShowPassedFixtures write FShowPassedFixtures;
    ///  Add a "Slowest tests" section to the report at the end of the run.
    ///  Default False.
    property ShowSlowestTests : Boolean read FShowSlowestTests write FShowSlowestTests;
    ///  How many tests the "Slowest tests" section lists. Default 5.
    property SlowTestCount : Integer read FSlowTestCount write FSlowTestCount;
    ///  A running test (or fixture setup/teardown) is shown in yellow once it
    ///  has run this long. Default 1000 ms.
    property SlowTestThresholdMs : Integer read FSlowTestThresholdMs write FSlowTestThresholdMs;
    ///  How often the live footer is redrawn. Default 100 ms, minimum 50 ms.
    property RefreshIntervalMs : Integer read FRefreshIntervalMs write SetRefreshIntervalMs;
    ///  The spinner shown in each worker row. Default TSpinnerKind.Dots.
    property SpinnerKind : TSpinnerKind read FSpinnerKind write FSpinnerKind;
  end;

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  System.Math,
  System.Generics.Defaults,
  VSoft.AnsiConsole.Types,
  VSoft.AnsiConsole.Segment,
  VSoft.AnsiConsole.Measurement,
  VSoft.AnsiConsole.Capabilities,
  VSoft.AnsiConsole.Profile,
  DUnitX.Extensibility,
  DUnitX.ResStrs;

const
  CSI = #27'[';
  CLEAR_EOL = #27'[0m'#27'[K';
  CLEAR_BELOW = #27'[0m'#27'[J';
  HIDE_CURSOR = #27'[?25l';
  SHOW_CURSOR = #27'[?25h';

  //U+2713, not U+2714: some terminals draw U+2714 as a colour emoji, which
  //ignores the text colour and is wider than one cell.
  GLYPH_CHECK = #$2713;
  GLYPH_CROSS = #$2718;
  GLYPH_SKIP = #$25CB;
  GLYPH_SEPARATOR = ' '#$203A' ';
  GLYPH_ELLIPSIS = #$2026;
  GLYPH_BAR = #$2501;

  ELAPSED_WIDTH = 6;
  MIN_STATUS_WIDTH = 12;
  MAX_NOTICE_LENGTH = 300;
  MAX_STACK_LINES = 20;
  MAX_LOG_LINES = 10;
  SLOWEST_MINIMUM_MS = 100;

type
  //Renders nothing. Writing it makes the footer hook redraw the footer.
  TEmptyRenderable = class(TInterfacedObject, IRenderable)
  public
    function Measure(const options : TRenderOptions; maxWidth : Integer) : TMeasurement;
    function Render(const options : TRenderOptions; maxWidth : Integer) : TAnsiSegments;
  end;

  //Renders its content followed by exactly one line break, so the line break
  //goes through the render pipeline too (IAnsiConsole.WriteLine writes its
  //line break separately, after the footer).
  TLineTerminated = class(TInterfacedObject, IRenderable)
  private
    FContent : IRenderable;
    FNoWrap : Boolean;
  public
    constructor Create(const content : IRenderable; const noWrap : Boolean);
    function Measure(const options : TRenderOptions; maxWidth : Integer) : TMeasurement;
    function Render(const options : TRenderOptions; maxWidth : Integer) : TAnsiSegments;
  end;

  //One complete live frame: move to the top of the old footer, write the new
  //items over it, draw the footer, clear what is left below. Each line ends
  //with "erase to end of line", so old text is overwritten in place and the
  //screen is never blank between two frames.
  TLiveFrame = class(TInterfacedObject, IRenderable)
  private
    FHook : TDUnitXRichConsoleLogger.TFooterHook;
    FPrefix : string;
    FItems : TRenderables;
    FFooter : IRenderable;
  public
    constructor Create(const hook : TDUnitXRichConsoleLogger.TFooterHook; const prefix : string; const items : TRenderables; const footer : IRenderable);
    function Measure(const options : TRenderOptions; maxWidth : Integer) : TMeasurement;
    function Render(const options : TRenderOptions; maxWidth : Integer) : TAnsiSegments;
  end;

{ helpers }

function Esc(const value : string) : string;
begin
  result := AnsiConsole.EscapeMarkup(value);
end;

function FirstLine(const value : string) : string;
var
  p : Integer;
begin
  result := value;
  p := Pos(#10, result);
  if p > 0 then
    result := Copy(result, 1, p - 1);
  p := Pos(#13, result);
  if p > 0 then
    result := Copy(result, 1, p - 1);
  result := Trim(result);
end;

function LimitLines(const value : string; const maxLines : Integer) : string;
var
  lines : TStringList;
  i : Integer;
begin
  lines := TStringList.Create;
  try
    lines.Text := value;
    if lines.Count <= maxLines then
      Exit(TrimRight(value));
    result := '';
    for i := 0 to maxLines - 1 do
      result := result + lines[i] + #10;
    result := result + Format('... %d more lines', [lines.Count - maxLines]);
  finally
    lines.Free;
  end;
end;

function CountOf(const count : Integer; const singular, plural : string) : string;
begin
  if count = 1 then
    result := '1 ' + singular
  else
    result := IntToStr(count) + ' ' + plural;
end;

function PadLeft(const value : string; const width : Integer) : string;
begin
  if Length(value) >= width then
    result := value
  else
    result := StringOfChar(' ', width - Length(value)) + value;
end;

//Keeps the end of the text, which is the most specific part of a name.
function FitLeft(const value : string; const width : Integer; const ellipsis : string) : string;
begin
  if Length(value) <= width then
    result := value
  else if width <= Length(ellipsis) then
    result := Copy(value, Length(value) - width + 1, width)
  else
    result := ellipsis + Copy(value, Length(value) - (width - Length(ellipsis)) + 1, MaxInt);
end;

function FitRight(const value : string; const width : Integer; const ellipsis : string) : string;
begin
  if Length(value) <= width then
    result := value
  else if width <= Length(ellipsis) then
    result := Copy(value, 1, width)
  else
    result := Copy(value, 1, width - Length(ellipsis)) + ellipsis;
end;

//Fits "fixture > test" into width cells. The test name has priority: the
//fixture name is shortened first, then dropped.
procedure FitName(const fixture, test, separator, ellipsis : string; const width : Integer; out fixturePart, testPart : string);
var
  available : Integer;
begin
  if fixture = '' then
  begin
    fixturePart := '';
    testPart := FitLeft(test, width, ellipsis);
    Exit;
  end;
  if Length(fixture) + Length(separator) + Length(test) <= width then
  begin
    fixturePart := fixture;
    testPart := test;
    Exit;
  end;
  available := width - Length(separator) - Length(test);
  if available >= 6 then
  begin
    fixturePart := FitLeft(fixture, available, ellipsis);
    testPart := test;
    Exit;
  end;
  fixturePart := '';
  testPart := FitLeft(test, width, ellipsis);
end;

function TrimTrailingLineBreaks(const segments : TAnsiSegments) : TAnsiSegments;
var
  count : Integer;
begin
  result := segments;
  count := Length(result);
  while (count > 0) and result[count - 1].IsLineBreak do
    Dec(count);
  if count <> Length(result) then
    SetLength(result, count);
end;

//Adds text to a plain copy (to measure it) and to a markup copy (to draw it).
procedure AddPart(var plain, markup : string; const text, style : string);
begin
  plain := plain + text;
  if style = '' then
    markup := markup + Esc(text)
  else
    markup := markup + '[' + style + ']' + Esc(text) + '[/]';
end;

function IsRunnerResultMessage(const msg : string) : Boolean;
begin
  //The runner logs each failure, error, ignored test and leak before it
  //reports it to the loggers. The rich logger reports those itself.
  result := (Pos(STestFailed, msg) = 1) or (Pos(STestError, msg) = 1) or
            (Pos(STestIgnored, msg) = 1) or (Pos(STestLeaked, msg) = 1);
end;

//Text written with System.Write/Writeln (the DUnitX banner, for example) is
//buffered when the output is redirected, while IAnsiConsole writes straight
//to the handle. Flush the buffer first, so the lines stay in order.
procedure FlushPascalOutput;
begin
  if TTextRec(Output).Mode = fmOutput then
    Flush(Output);
end;

function LevelMarkup(const level : TLogLevel) : string;
begin
  case level of
    TLogLevel.Warning : result := '[yellow]warn[/]';
    TLogLevel.Error : result := '[red]err [/]';
  else
    result := '[grey]info[/]';
  end;
end;

{$IFDEF MSWINDOWS}
const
  RESTORE_CURSOR : AnsiString = #27'[0m'#27'[?25h';

//Ctrl+C or closing the window ends the process while the cursor is hidden.
//Show it again. Returning False lets the default handler end the process.
function RestoreCursorOnCtrlC(ctrlType : DWORD) : BOOL; stdcall;
var
  written : DWORD;
begin
  WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), PAnsiChar(RESTORE_CURSOR)^, Length(RESTORE_CURSOR), written, nil);
  result := False;
end;

function GetStdOutCursor(out x, y : Integer) : Boolean;
var
  info : TConsoleScreenBufferInfo;
begin
  result := GetConsoleScreenBufferInfo(GetStdHandle(STD_OUTPUT_HANDLE), info);
  if result then
  begin
    x := info.dwCursorPosition.X;
    y := info.dwCursorPosition.Y;
  end
  else
  begin
    x := 0;
    y := 0;
  end;
end;
{$ELSE}
function GetStdOutCursor(out x, y : Integer) : Boolean;
begin
  x := 0;
  y := 0;
  result := False;
end;
{$ENDIF}

{ TEmptyRenderable }

function TEmptyRenderable.Measure(const options : TRenderOptions; maxWidth : Integer) : TMeasurement;
begin
  result := TMeasurement.Zero;
end;

function TEmptyRenderable.Render(const options : TRenderOptions; maxWidth : Integer) : TAnsiSegments;
begin
  SetLength(result, 0);
end;

{ TLineTerminated }

constructor TLineTerminated.Create(const content : IRenderable; const noWrap : Boolean);
begin
  inherited Create;
  FContent := content;
  FNoWrap := noWrap;
end;

function TLineTerminated.Measure(const options : TRenderOptions; maxWidth : Integer) : TMeasurement;
begin
  result := FContent.Measure(options, maxWidth);
end;

function TLineTerminated.Render(const options : TRenderOptions; maxWidth : Integer) : TAnsiSegments;
var
  width : Integer;
begin
  //A width of 0 renders markup without wrapping - used for plain output to
  //files and pipes, where the console width is only a guess.
  if FNoWrap then
    width := 0
  else
    width := maxWidth;
  result := TrimTrailingLineBreaks(FContent.Render(options, width));
  SetLength(result, Length(result) + 1);
  result[High(result)] := TAnsiSegment.LineBreak;
end;

{ TLiveFrame }

constructor TLiveFrame.Create(const hook : TDUnitXRichConsoleLogger.TFooterHook; const prefix : string; const items : TRenderables; const footer : IRenderable);
begin
  inherited Create;
  FHook := hook;
  FPrefix := prefix;
  FItems := items;
  FFooter := footer;
end;

function TLiveFrame.Measure(const options : TRenderOptions; maxWidth : Integer) : TMeasurement;
begin
  result := TMeasurement.Create(0, maxWidth);
end;

function TLiveFrame.Render(const options : TRenderOptions; maxWidth : Integer) : TAnsiSegments;
var
  count : Integer;
  i : Integer;
  lineCount : Integer;
  segments : TAnsiSegments;

  procedure Push(const segment : TAnsiSegment);
  begin
    if count >= Length(result) then
      SetLength(result, count * 2 + 16);
    result[count] := segment;
    Inc(count);
  end;

  procedure PushLines(const source : TAnsiSegments);
  var
    j : Integer;
  begin
    for j := 0 to High(source) do
    begin
      if source[j].IsLineBreak then
        Push(TAnsiSegment.ControlCode(CLEAR_EOL));
      Push(source[j]);
    end;
  end;

begin
  SetLength(result, 0);
  count := 0;
  if FPrefix <> '' then
    Push(TAnsiSegment.ControlCode(FPrefix));

  for i := 0 to High(FItems) do
  begin
    //One cell narrower than the console: a line that fills the last column
    //leaves the cursor waiting to wrap, and the erase-to-end-of-line that
    //follows would then remove the last character.
    segments := FItems[i].Render(options, options.Width - 1);
    PushLines(segments);
    //Output from other code may not end its line. The footer must start on a
    //line of its own.
    if (Length(segments) > 0) and (not segments[High(segments)].IsLineBreak) then
    begin
      Push(TAnsiSegment.ControlCode(CLEAR_EOL));
      Push(TAnsiSegment.LineBreak);
    end;
  end;

  lineCount := 0;
  if FFooter <> nil then
  begin
    //One cell narrower than the console, so no footer line can wrap and the
    //line count stays right.
    segments := TrimTrailingLineBreaks(FFooter.Render(options, options.Width - 1));
    if Length(segments) > 0 then
    begin
      lineCount := 1;
      for i := 0 to High(segments) do
        if segments[i].IsLineBreak then
          Inc(lineCount);
      PushLines(segments);
    end;
  end;
  Push(TAnsiSegment.ControlCode(CLEAR_BELOW));
  FHook.SetLastHeight(lineCount);
  SetLength(result, count);
end;

{ TDUnitXRichConsoleLogger.TFooterHook }

constructor TDUnitXRichConsoleLogger.TFooterHook.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
end;

destructor TDUnitXRichConsoleLogger.TFooterHook.Destroy;
begin
  FLock.Free;
  inherited;
end;

procedure TDUnitXRichConsoleLogger.TFooterHook.Finish;
begin
  FLock.Enter;
  try
    FFinished := True;
  finally
    FLock.Leave;
  end;
end;

procedure TDUnitXRichConsoleLogger.TFooterHook.ForgetFooter(const needNewLine : Boolean);
begin
  FLock.Enter;
  try
    FLastHeight := 0;
    FNeedNewLine := needNewLine;
  finally
    FLock.Leave;
  end;
end;

function TDUnitXRichConsoleLogger.TFooterHook.Process(const options : TRenderOptions; const items : TRenderables) : TRenderables;
var
  prefix : string;
  footer : IRenderable;
begin
  FLock.Enter;
  try
    if FNeedNewLine then
      prefix := #13#10
    else if FLastHeight > 1 then
      prefix := #13 + CSI + IntToStr(FLastHeight - 1) + 'A'
    else if FLastHeight = 1 then
      prefix := #13
    else
      prefix := '';
    FNeedNewLine := False;
    if FFinished then
      footer := nil
    else
      footer := FFooter;
  finally
    FLock.Leave;
  end;
  SetLength(result, 1);
  result[0] := TLiveFrame.Create(Self, prefix, items, footer);
end;

procedure TDUnitXRichConsoleLogger.TFooterHook.SetFooter(const value : IRenderable);
begin
  FLock.Enter;
  try
    FFooter := value;
  finally
    FLock.Leave;
  end;
end;

procedure TDUnitXRichConsoleLogger.TFooterHook.SetLastHeight(const value : Integer);
begin
  FLock.Enter;
  try
    FLastHeight := value;
  finally
    FLock.Leave;
  end;
end;

{ TDUnitXRichConsoleLogger.TTickerThread }

constructor TDUnitXRichConsoleLogger.TTickerThread.Create(const owner : TDUnitXRichConsoleLogger; const intervalMs : Integer);
begin
  FOwner := owner;
  FIntervalMs := intervalMs;
  FWakeEvent := TEvent.Create(nil, False, False, '');
  inherited Create(False);
end;

destructor TDUnitXRichConsoleLogger.TTickerThread.Destroy;
begin
  inherited;
  FWakeEvent.Free;
end;

procedure TDUnitXRichConsoleLogger.TTickerThread.Execute;
begin
  NameThreadForDebugging('DUnitX rich console');
  while not Terminated do
  begin
    FWakeEvent.WaitFor(FIntervalMs);
    if Terminated then
      Break;
    if not FOwner.Tick then
      Break;
  end;
end;

procedure TDUnitXRichConsoleLogger.TTickerThread.Wake;
begin
  FWakeEvent.SetEvent;
end;

{ TDUnitXRichConsoleLogger }

constructor TDUnitXRichConsoleLogger.Create(const displayMode : TRichConsoleDisplayMode);
begin
  Create(AnsiConsole.Console, displayMode);
  //Only the shared console writes to this process's stdout, so only then
  //can the cursor position show output written by other code.
  FTrackCursor := True;
end;

constructor TDUnitXRichConsoleLogger.Create(const console : IAnsiConsole; const displayMode : TRichConsoleDisplayMode);
begin
  inherited Create;
  if console <> nil then
    FConsole := console
  else
    FConsole := AnsiConsole.Console;
  FRequestedMode := displayMode;
  FLock := TCriticalSection.Create;
  FSlotByThread := TDictionary<TThreadID, Integer>.Create;
  FTallies := TDictionary<string, TFixtureTally>.Create;
  FFailures := TList<TFailureInfo>.Create;
  FTimings := TList<TTestTiming>.Create;
  FFormat := TFormatSettings.Create;
  FFormat.DecimalSeparator := '.';
  FShowPassedFixtures := True;
  FSlowTestCount := 5;
  FSlowTestThresholdMs := 1000;
  FRefreshIntervalMs := 100;
  FSpinnerKind := TSpinnerKind.Dots;
  FThreadsHint := 1;
end;

destructor TDUnitXRichConsoleLogger.Destroy;
begin
  //Normally done in OnTestingEnds. The runner can raise before that.
  try
    StopLive;
  except
    //nothing more can be done here
  end;
  FTimings.Free;
  FFailures.Free;
  FTallies.Free;
  FSlotByThread.Free;
  FLock.Free;
  inherited;
end;

procedure TDUnitXRichConsoleLogger.SetRefreshIntervalMs(const value : Integer);
begin
  FRefreshIntervalMs := Max(50, value);
end;

function TDUnitXRichConsoleLogger.NowMs : Int64;
begin
  result := FStopwatch.ElapsedMilliseconds;
end;

function TDUnitXRichConsoleLogger.Glyph(const unicodeText, asciiText : string) : string;
begin
  if FUnicode then
    result := unicodeText
  else
    result := asciiText;
end;

function TDUnitXRichConsoleLogger.SlotIndex(const threadId : TThreadID; const create : Boolean) : Integer;
begin
  if FSlotByThread.TryGetValue(threadId, result) then
    Exit;
  if not create then
    Exit(-1);
  result := Length(FSlots);
  SetLength(FSlots, result + 1);
  FSlots[result] := Default(TWorkerSlot);
  FSlots[result].ThreadId := threadId;
  FSlotByThread.Add(threadId, result);
end;

function TDUnitXRichConsoleLogger.SlotTestText(const index : Integer) : string;
begin
  case FSlots[index].Phase of
    TWorkerPhase.Starting : result := 'starting';
    TWorkerPhase.FixtureSetup : result := 'fixture setup';
    TWorkerPhase.FixtureTeardown : result := 'fixture teardown';
  else
    result := FSlots[index].TestName;
  end;
end;

function TDUnitXRichConsoleLogger.CountRunnableTests(const fixture : ITestFixtureInfo; out longestName : Integer) : Integer;
var
  testInfo : ITestInfo;
  test : ITest;
  dontShowIgnored : Boolean;
begin
  result := 0;
  longestName := 0;
  if (fixture = nil) or (fixture.Tests = nil) then
    Exit;
  dontShowIgnored := TDUnitX.Options.DontShowIgnored;
  //The runner applies the command line filters by setting Enabled.
  for testInfo in fixture.Tests do
  begin
    if not testInfo.Enabled then
      Continue;
    if dontShowIgnored and Supports(testInfo, ITest, test) and test.Ignored then
      Continue;
    Inc(result);
    longestName := Max(longestName, Length(testInfo.Name));
  end;
end;

procedure TDUnitXRichConsoleLogger.ClaimSlotForFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo; const phase : TWorkerPhase);
var
  index : Integer;
begin
  //Fixtures that are not tallied (namespace containers, or fixtures whose
  //tests are all filtered out) have nothing to show.
  if (fixture = nil) or (not FTallies.ContainsKey(fixture.FullName)) then
    Exit;
  index := SlotIndex(threadId, True);
  FSlots[index].Busy := True;
  FSlots[index].Phase := phase;
  FSlots[index].FixtureKey := fixture.FullName;
  FSlots[index].FixtureName := fixture.Name;
  FSlots[index].TestName := '';
  FSlots[index].StatusText := '';
  FSlots[index].PhaseStartMs := NowMs;
end;

procedure TDUnitXRichConsoleLogger.CountResult(const testResult : ITestResult; const resultType : TTestResultType);
var
  key : string;
  tally : TFixtureTally;
begin
  case resultType of
    TTestResultType.Pass : Inc(FPassed);
    TTestResultType.Failure : Inc(FFailed);
    TTestResultType.Error : Inc(FErrors);
    TTestResultType.Ignored : Inc(FIgnored);
    TTestResultType.MemoryLeak : Inc(FLeaks);
  end;

  if (testResult = nil) or (testResult.Test = nil) or (testResult.Test.Fixture = nil) then
    Exit;
  key := testResult.Test.Fixture.FullName;
  if not FTallies.TryGetValue(key, tally) then
    Exit;
  case resultType of
    TTestResultType.Pass : Inc(tally.Passed);
    TTestResultType.Failure : Inc(tally.Failed);
    TTestResultType.Error : Inc(tally.Errors);
    TTestResultType.Ignored : Inc(tally.Ignored);
    TTestResultType.MemoryLeak : Inc(tally.Leaks);
  end;
  FTallies[key] := tally;
end;

procedure TDUnitXRichConsoleLogger.RecordFailure(const testResult : ITestResult; const resultType : TTestResultType);
var
  info : TFailureInfo;
  testError : ITestError;
begin
  if testResult = nil then
    Exit;
  info := Default(TFailureInfo);
  info.ResultType := resultType;
  if testResult.Test <> nil then
    info.FullName := testResult.Test.FullName;
  info.Message := testResult.Message;
  info.StackTrace := testResult.StackTrace;
  info.LogMessages := Copy(testResult.LogMessages);
  if Supports(testResult, ITestError, testError) then
  begin
    if testError.ExceptionClass <> nil then
      info.ExceptionClassName := testError.ExceptionClass.ClassName;
    info.LocationInfo := testError.ExceptionLocationInfo;
    info.IsComparable := testError.IsComparable;
    if info.IsComparable then
    begin
      info.Expected := testError.Expected;
      info.Actual := testError.Actual;
    end;
  end;
  FFailures.Add(info);
  WriteFailureNotice(info);
end;

{ live footer }

procedure TDUnitXRichConsoleLogger.StartLive;
begin
  FSpinner := Widgets.Spinner(FSpinnerKind, FUnicode);
  FFooterHook := TFooterHook.Create;
  FFooterHookRef := FFooterHook;
  FConsole.Pipeline.Attach(FFooterHookRef);
  FLive := True;
  FCursorKnown := False;
  WriteControl(HIDE_CURSOR);
  {$IFDEF MSWINDOWS}
  SetConsoleCtrlHandler(@RestoreCursorOnCtrlC, True);
  {$ENDIF}
  Redraw(True);
  FTicker := TTickerThread.Create(Self, FRefreshIntervalMs);
end;

procedure TDUnitXRichConsoleLogger.StopLive;
var
  ticker : TTickerThread;
  empty : IRenderable;
begin
  //The ticker takes FLock in Tick, so wait for it without holding FLock.
  FLock.Enter;
  try
    ticker := FTicker;
    FTicker := nil;
  finally
    FLock.Leave;
  end;
  if ticker <> nil then
  begin
    ticker.Terminate;
    ticker.Wake;
    ticker.WaitFor;
    ticker.Free;
  end;

  FLock.Enter;
  try
    if not FLive then
      Exit;
    FLive := False;
    try
      //One last frame that removes the footer.
      CheckForeignOutput;
      FFooterHook.Finish;
      empty := TEmptyRenderable.Create;
      FConsole.Write(empty);
    finally
      FConsole.Pipeline.Detach(FFooterHookRef);
      FFooterHookRef := nil;
      FFooterHook := nil;
      WriteControl(SHOW_CURSOR);
      {$IFDEF MSWINDOWS}
      SetConsoleCtrlHandler(@RestoreCursorOnCtrlC, False);
      {$ENDIF}
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TDUnitXRichConsoleLogger.HandleError;
begin
  //A logger must never raise: the runner would stop the worker thread. Remove
  //the footer and write plain lines for the rest of the run.
  try
    StopLive;
  except
    //nothing more can be done here
  end;
end;

function TDUnitXRichConsoleLogger.Tick : Boolean;
begin
  result := True;
  try
    FLock.Enter;
    try
      if FLive then
        Redraw(False);
    finally
      FLock.Leave;
    end;
  except
    //Stop the ticker. The footer is still redrawn when lines are written.
    result := False;
  end;
end;

procedure TDUnitXRichConsoleLogger.UpdateFooter;
var
  footerText : string;
begin
  footerText := BuildFooterText;
  FLastFooterText := footerText;
  FFooterHook.SetFooter(Widgets.Markup(footerText).WithOverflow(TOverflow.Ellipsis));
end;

procedure TDUnitXRichConsoleLogger.Redraw(const force : Boolean);
var
  empty : IRenderable;
begin
  if not FLive then
    Exit;
  if (not force) and (BuildFooterText = FLastFooterText) then
    Exit;
  FlushPascalOutput;
  CheckForeignOutput;
  UpdateFooter;
  empty := TEmptyRenderable.Create;
  FConsole.Write(empty);
  RememberCursor;
end;

procedure TDUnitXRichConsoleLogger.EmitRenderable(const renderable : IRenderable; const noWrap : Boolean);
var
  line : IRenderable;
begin
  line := TLineTerminated.Create(renderable, noWrap);
  FlushPascalOutput;
  if FLive then
  begin
    CheckForeignOutput;
    UpdateFooter;
  end;
  FConsole.Write(line);
  if FLive then
    RememberCursor;
end;

procedure TDUnitXRichConsoleLogger.EmitLine(const markup : string);
begin
  EmitRenderable(Widgets.Markup(markup), FNoWrap and (not FLive));
end;

procedure TDUnitXRichConsoleLogger.EmitBlankLine;
var
  empty : IRenderable;
begin
  empty := TEmptyRenderable.Create;
  EmitRenderable(empty, False);
end;

procedure TDUnitXRichConsoleLogger.WriteControl(const code : string);
var
  segments : TAnsiSegments;
begin
  SetLength(segments, 1);
  segments[0] := TAnsiSegment.ControlCode(code);
  FlushPascalOutput;
  FConsole.Write(segments);
end;

procedure TDUnitXRichConsoleLogger.CheckForeignOutput;
var
  x, y : Integer;
begin
  //If the cursor is not where the last frame left it, something else wrote
  //to the console (System.Writeln in a test, for example). Leave the old
  //footer where it is and draw a new one below, so nothing is overwritten.
  if (not FTrackCursor) or (not FCursorKnown) or (FFooterHook = nil) then
    Exit;
  if GetStdOutCursor(x, y) and ((x <> FCursorX) or (y <> FCursorY)) then
  begin
    FFooterHook.ForgetFooter(x <> 0);
    FCursorKnown := False;
  end;
end;

procedure TDUnitXRichConsoleLogger.RememberCursor;
begin
  if FTrackCursor then
    FCursorKnown := GetStdOutCursor(FCursorX, FCursorY);
end;

function TDUnitXRichConsoleLogger.BuildFooterText : string;
var
  currentMs : Int64;
  lineWidth : Integer;
  rowsAllowed : Integer;
  busyCount : Integer;
  shown : Integer;
  nameWidth : Integer;
  counterWidth : Integer;
  fixedWidth : Integer;
  slotDigits : Integer;
  spinWidth : Integer;
  len : Integer;
  i : Integer;
begin
  currentMs := NowMs;
  lineWidth := Max(30, FConsole.Profile.Width - 1);
  rowsAllowed := FConsole.Profile.Height - 2;
  slotDigits := Length(IntToStr(Max(FThreadsHint, Length(FSlots))));
  spinWidth := 1;
  if (FSpinner <> nil) and (FSpinner.Frames > 0) then
    spinWidth := Max(1, Length(FSpinner.Frame(0)));

  //The name and counter columns only ever grow during a run, so the
  //counter, time and status columns do not move from one frame to the next.
  busyCount := 0;
  for i := 0 to High(FSlots) do
  begin
    if not FSlots[i].Busy then
      Continue;
    Inc(busyCount);
    len := Length(FSlots[i].FixtureName) + Length(Glyph(GLYPH_SEPARATOR, ' > ')) + Length(SlotTestText(i));
    FNameColumnWidth := Max(FNameColumnWidth, len);
    FCounterColumnWidth := Max(FCounterColumnWidth, Length(SlotCounterText(i)));
  end;
  counterWidth := FCounterColumnWidth;

  // " spinner slot  name  counter  elapsed  status"
  fixedWidth := 1 + spinWidth + 1 + slotDigits + 2 + 2 + counterWidth + 2 + ELAPSED_WIDTH;
  nameWidth := Min(FNameColumnWidth, lineWidth - fixedWidth - MIN_STATUS_WIDTH);
  nameWidth := Max(nameWidth, 10);

  result := '';
  shown := 0;
  if rowsAllowed >= 1 then
  begin
    for i := 0 to High(FSlots) do
    begin
      if not FSlots[i].Busy then
        Continue;
      if (busyCount > rowsAllowed) and (shown >= rowsAllowed - 1) then
        Break;
      result := result + BuildWorkerRow(i, currentMs, lineWidth, nameWidth, counterWidth, slotDigits, spinWidth) + #10;
      Inc(shown);
    end;
    if busyCount > shown then
      result := result + '[grey]   ' + Glyph(GLYPH_ELLIPSIS, '...') + ' ' + IntToStr(busyCount - shown) + ' more running[/]' + #10;
  end;
  result := result + BuildProgressLine(lineWidth);
end;

//The fixture's progress, padded to the width of its final value ("3/14" is
//as wide as "14/14"), so it does not grow while the fixture runs.
function TDUnitXRichConsoleLogger.SlotCounterText(const index : Integer) : string;
var
  tally : TFixtureTally;
  total : string;
begin
  result := '';
  if not FTallies.TryGetValue(FSlots[index].FixtureKey, tally) then
    Exit;
  total := IntToStr(tally.Total);
  result := PadLeft(IntToStr(tally.Passed + tally.Failed + tally.Errors + tally.Ignored + tally.Leaks), Length(total)) + '/' + total;
end;

function TDUnitXRichConsoleLogger.BuildWorkerRow(const index : Integer; const atMs : Int64; const lineWidth, nameWidth, counterWidth, slotDigits, spinWidth : Integer) : string;
var
  slot : TWorkerSlot;
  frameIndex : Int64;
  elapsedMs : Int64;
  slow : Boolean;
  active : Boolean;
  color : string;
  separator : string;
  fixturePart : string;
  testPart : string;
  counter : string;
  statusColor : string;
  usedWidth : Integer;
  statusWidth : Integer;
begin
  slot := FSlots[index];
  elapsedMs := atMs - slot.PhaseStartMs;
  active := slot.Phase in [TWorkerPhase.FixtureSetup, TWorkerPhase.TestSetup, TWorkerPhase.Running, TWorkerPhase.TestTeardown, TWorkerPhase.FixtureTeardown];
  slow := active and (elapsedMs >= FSlowTestThresholdMs);
  if slow then
    color := 'yellow'
  else if active then
    color := 'aqua'
  else
    color := 'grey';

  result := ' ';
  if (FSpinner <> nil) and (FSpinner.Frames > 0) then
  begin
    frameIndex := ((atMs div Max(1, FSpinner.IntervalMs)) + index) mod FSpinner.Frames;
    result := result + '[' + color + ']' + Esc(FSpinner.Frame(Integer(frameIndex))) + '[/]';
  end
  else
    result := result + StringOfChar(' ', spinWidth);
  result := result + ' [grey]' + PadLeft(IntToStr(index + 1), slotDigits) + '[/]  ';

  separator := Glyph(GLYPH_SEPARATOR, ' > ');
  FitName(slot.FixtureName, SlotTestText(index), separator, Glyph(GLYPH_ELLIPSIS, '...'), nameWidth, fixturePart, testPart);
  usedWidth := Length(testPart);
  if fixturePart <> '' then
  begin
    result := result + Esc(fixturePart) + '[grey]' + Esc(separator) + '[/]';
    Inc(usedWidth, Length(fixturePart) + Length(separator));
  end;
  result := result + '[' + color + ']' + Esc(testPart) + '[/]' + StringOfChar(' ', Max(0, nameWidth - usedWidth));

  counter := SlotCounterText(index);
  result := result + '  [grey]' + PadLeft(counter, counterWidth) + '[/]  ';
  if slow then
    result := result + '[yellow]' + PadLeft(FormatSeconds(elapsedMs), ELAPSED_WIDTH) + '[/]'
  else
    result := result + '[grey]' + PadLeft(FormatSeconds(elapsedMs), ELAPSED_WIDTH) + '[/]';

  statusWidth := lineWidth - (1 + spinWidth + 1 + slotDigits + 2 + nameWidth + 2 + counterWidth + 2 + ELAPSED_WIDTH) - 2;
  if (slot.StatusText <> '') and (statusWidth > 3) then
  begin
    case slot.StatusLevel of
      TLogLevel.Warning : statusColor := 'yellow';
      TLogLevel.Error : statusColor := 'red';
    else
      statusColor := 'grey';
    end;
    result := result + '  [' + statusColor + ']' + Esc(FitRight(slot.StatusText, statusWidth, Glyph(GLYPH_ELLIPSIS, '...'))) + '[/]';
  end;
end;

function TDUnitXRichConsoleLogger.BuildProgressBar(const width, total : Integer) : string;
var
  filledChar : string;
  emptyChar : string;
  used : Integer;

  procedure AddSegment(const count : Integer; const color : string);
  var
    cells : Integer;
  begin
    if (count <= 0) or (total <= 0) then
      Exit;
    cells := (Int64(count) * width) div total;
    //A single failure in a large run must still show.
    if cells = 0 then
      cells := 1;
    cells := Min(cells, width - used);
    if cells <= 0 then
      Exit;
    result := result + '[' + color + ']' + StringOfChar(filledChar[1], cells) + '[/]';
    Inc(used, cells);
  end;

begin
  result := '';
  used := 0;
  filledChar := Glyph(GLYPH_BAR, '#');
  emptyChar := Glyph(GLYPH_BAR, '-');
  AddSegment(FPassed, 'green');
  AddSegment(FIgnored, 'yellow');
  AddSegment(FLeaks, 'purple');
  AddSegment(FErrors, 'fuchsia');
  AddSegment(FFailed, 'red');
  if used < width then
    result := result + '[grey]' + StringOfChar(emptyChar[1], width - used) + '[/]';
end;

function TDUnitXRichConsoleLogger.BuildProgressLine(const lineWidth : Integer) : string;
var
  total : Integer;
  percent : Integer;
  barWidth : Integer;
  statsPlain : string;
  statsMarkup : string;
begin
  total := Max(FTotal, FCompleted);
  if total > 0 then
    percent := (FCompleted * 100) div total
  else
    percent := 0;

  statsPlain := '';
  statsMarkup := '';
  AddPart(statsPlain, statsMarkup, Format(' %3d%%', [percent]), 'bold');
  AddPart(statsPlain, statsMarkup, '  ' + IntToStr(FCompleted) + '/' + IntToStr(total), 'grey');
  AddPart(statsPlain, statsMarkup, '  ' + Glyph(GLYPH_CHECK, '+') + ' ' + IntToStr(FPassed), 'green');
  if FFailed > 0 then
    AddPart(statsPlain, statsMarkup, '  ' + Glyph(GLYPH_CROSS, 'x') + ' ' + IntToStr(FFailed), 'red');
  if FErrors > 0 then
    AddPart(statsPlain, statsMarkup, '  ! ' + IntToStr(FErrors), 'fuchsia');
  if FIgnored > 0 then
    AddPart(statsPlain, statsMarkup, '  ' + Glyph(GLYPH_SKIP, '-') + ' ' + IntToStr(FIgnored), 'yellow');
  if FLeaks > 0 then
    AddPart(statsPlain, statsMarkup, '  leaks ' + IntToStr(FLeaks), 'purple');
  AddPart(statsPlain, statsMarkup, '  ' + FormatClock(NowMs), 'grey');

  barWidth := lineWidth - 1 - Length(statsPlain);
  barWidth := Max(10, Min(60, barWidth));
  result := ' ' + BuildProgressBar(barWidth, total) + statsMarkup;
end;

{ plain lines and report }

function TDUnitXRichConsoleLogger.FormatDuration(const ms : Int64) : string;
begin
  if ms < 1000 then
    result := IntToStr(ms) + ' ms'
  else if ms < 60000 then
    result := Format('%.2f s', [ms / 1000], FFormat)
  else
    result := FormatClock(ms);
end;

function TDUnitXRichConsoleLogger.FormatSeconds(const ms : Int64) : string;
begin
  if ms < 10000 then
    result := Format('%.1fs', [ms / 1000], FFormat)
  else if ms < 60000 then
    result := IntToStr(ms div 1000) + 's'
  else
    result := FormatClock(ms);
end;

function TDUnitXRichConsoleLogger.FormatClock(const ms : Int64) : string;
var
  seconds : Int64;
begin
  seconds := ms div 1000;
  if seconds >= 3600 then
    result := Format('%d:%.2d:%.2d', [seconds div 3600, (seconds div 60) mod 60, seconds mod 60])
  else
    result := Format('%d:%.2d', [seconds div 60, seconds mod 60]);
end;

procedure TDUnitXRichConsoleLogger.WriteHeader;
var
  line : string;
begin
  line := '[bold]DUnitX[/] [grey]running[/] ' + CountOf(FTotal, 'test', 'tests');
  if FThreadsHint > 1 then
    line := line + ' [grey]on up to[/] ' + IntToStr(FThreadsHint) + ' [grey]threads[/]';
  EmitLine(line);
  EmitBlankLine;
end;

procedure TDUnitXRichConsoleLogger.WriteFixtureLine(const fullName : string; const tally : TFixtureTally; const durationMs : Int64);
var
  problems : Boolean;
  marker : string;
  stats : string;
  line : string;

  procedure AddStat(const count : Integer; const text, color : string);
  begin
    if count <= 0 then
      Exit;
    if stats <> '' then
      stats := stats + '[grey],[/] ';
    stats := stats + '[' + color + ']' + IntToStr(count) + ' ' + text + '[/]';
  end;

begin
  problems := (tally.Failed + tally.Errors + tally.Leaks) > 0;
  if (not problems) and (not FShowPassedFixtures) then
    Exit;

  //A coloured symbol when there is colour. Without colour (a CI log, for
  //example) a word is clearer, and easy to search for.
  if problems then
  begin
    if FColor then
      marker := '[red]' + Glyph(GLYPH_CROSS, 'x') + '[/]'
    else
      marker := 'FAIL';
  end
  else if (tally.Passed = 0) and (tally.Ignored > 0) then
  begin
    if FColor then
      marker := '[yellow]' + Glyph(GLYPH_SKIP, '-') + '[/]'
    else
      marker := 'SKIP';
  end
  else
  begin
    if FColor then
      marker := '[green]' + Glyph(GLYPH_CHECK, '+') + '[/]'
    else
      marker := 'PASS';
  end;

  //Only the counts that need attention are coloured.
  stats := '';
  AddStat(tally.Passed, 'passed', 'grey');
  AddStat(tally.Failed, 'failed', 'red');
  AddStat(tally.Errors, 'errored', 'fuchsia');
  AddStat(tally.Ignored, 'ignored', 'yellow');
  AddStat(tally.Leaks, 'leaked', 'purple');
  if stats = '' then
    stats := '[grey]no tests[/]';

  line := '';
  //Without the footer there is no progress bar, so show the count instead.
  if not FLive then
    line := '[grey][[' + PadLeft(IntToStr(FCompleted), Length(IntToStr(FTotal))) + '/' + IntToStr(FTotal) + ']][/] ';
  line := line + marker + ' ' + Esc(fullName) + '  ' + stats + '  [grey]' + FormatDuration(durationMs) + '[/]';
  EmitLine(line);
end;

procedure TDUnitXRichConsoleLogger.WriteFailureNotice(const info : TFailureInfo);
var
  line : string;
  msg : string;
begin
  case info.ResultType of
    TTestResultType.Error : line := '  [fuchsia]' + Glyph(GLYPH_CROSS, 'x') + ' ERROR [/] ';
    TTestResultType.MemoryLeak : line := '  [purple]' + Glyph(GLYPH_CROSS, 'x') + ' LEAKED[/] ';
  else
    line := '  [red]' + Glyph(GLYPH_CROSS, 'x') + ' FAILED[/] ';
  end;
  line := line + Esc(info.FullName);
  msg := FitRight(FirstLine(info.Message), MAX_NOTICE_LENGTH, '...');
  if msg <> '' then
    line := line + '[grey] - ' + Esc(msg) + '[/]';
  EmitLine(line);
end;

function TDUnitXRichConsoleLogger.BuildFailurePanel(const info : TFailureInfo) : IRenderable;
var
  color : string;
  title : string;
  body : string;
  i : Integer;
  panel : IPanel;
begin
  case info.ResultType of
    TTestResultType.Error :
      begin
        color := 'fuchsia';
        title := 'ERROR';
      end;
    TTestResultType.MemoryLeak :
      begin
        color := 'purple';
        title := 'LEAKED';
      end;
  else
    color := 'red';
    title := 'FAILED';
  end;

  if Trim(info.Message) <> '' then
    body := Esc(TrimRight(info.Message))
  else
    body := '[grey](no message)[/]';

  if info.IsComparable then
    body := body + #10#10 + '[grey]Expected:[/] [green]' + Esc(info.Expected) + '[/]' +
                   #10 + '[grey]Actual:[/]   [red]' + Esc(info.Actual) + '[/]';

  if (info.ResultType = TTestResultType.Error) and (info.ExceptionClassName <> '') then
    body := body + #10#10 + '[grey]Exception:[/] ' + Esc(info.ExceptionClassName);
  if Trim(info.LocationInfo) <> '' then
    body := body + #10 + '[grey]Location:[/]  ' + Esc(Trim(info.LocationInfo));

  if Trim(info.StackTrace) <> '' then
    body := body + #10#10 + '[grey]' + Esc(LimitLines(info.StackTrace, MAX_STACK_LINES)) + '[/]';

  if Length(info.LogMessages) > 0 then
  begin
    body := body + #10#10 + '[grey]Log:[/]';
    for i := Max(0, Length(info.LogMessages) - MAX_LOG_LINES) to High(info.LogMessages) do
      body := body + #10 + '  ' + LevelMarkup(info.LogMessages[i].Level) + ' ' + Esc(TrimRight(info.LogMessages[i].Msg));
  end;

  panel := Widgets.Panel(Widgets.Markup(body));
  panel := panel.WithHeader('[bold ' + color + ']' + title + '[/] ' + Esc(info.FullName));
  panel := panel.WithBorder(TBoxBorderKind.Rounded);
  panel := panel.WithBorderStyle(TAnsiStyle.Parse(color));
  panel := panel.WithExpand(True);
  result := panel;
end;

procedure TDUnitXRichConsoleLogger.WriteSlowestTests;
var
  table : ITable;
  i : Integer;
  duration : string;
begin
  if (not FShowSlowestTests) or (FSlowTestCount <= 0) or (FTimings.Count = 0) then
    Exit;
  FTimings.Sort(TComparer<TTestTiming>.Construct(
    function(const left, right : TTestTiming) : Integer
    begin
      if left.DurationMs > right.DurationMs then
        result := -1
      else if left.DurationMs < right.DurationMs then
        result := 1
      else
        result := CompareStr(left.FullName, right.FullName);
    end));
  if FTimings[0].DurationMs < SLOWEST_MINIMUM_MS then
    Exit;

  EmitRenderable(Widgets.Rule('[bold]Slowest tests[/]').WithAlignment(TAlignment.Left).WithStyle(TAnsiStyle.Parse('grey')), False);
  table := Widgets.Table;
  table := table.WithBorder(TTableBorderKind.Rounded);
  table := table.WithBorderStyle(TAnsiStyle.Parse('grey'));
  table := table.AddColumn('[grey]Duration[/]', TAlignment.Right);
  table := table.AddColumn('[grey]Test[/]');
  for i := 0 to Min(FSlowTestCount, FTimings.Count) - 1 do
  begin
    duration := FormatDuration(FTimings[i].DurationMs);
    if FTimings[i].DurationMs >= FSlowTestThresholdMs then
      duration := '[yellow]' + duration + '[/]';
    table := table.AddRow([duration, Esc(FTimings[i].FullName)]);
  end;
  EmitRenderable(table, False);
  EmitBlankLine;
end;

procedure TDUnitXRichConsoleLogger.WriteReport(const runResults : IRunResults);
var
  i : Integer;
  total : Integer;
  passed : Integer;
  failed : Integer;
  errors : Integer;
  ignored : Integer;
  leaks : Integer;
  chart : IBreakdownChart;
  line : string;
  ruleStyle : TAnsiStyle;
begin
  ruleStyle := TAnsiStyle.Parse('grey');

  if FFailures.Count > 0 then
  begin
    EmitBlankLine;
    EmitRenderable(Widgets.Rule('[bold red]Failures[/]').WithAlignment(TAlignment.Left).WithStyle(ruleStyle), False);
    for i := 0 to FFailures.Count - 1 do
      EmitRenderable(BuildFailurePanel(FFailures[i]), False);
  end;

  EmitBlankLine;
  WriteSlowestTests;

  //The run results are the authority for the totals.
  if runResults <> nil then
  begin
    total := runResults.TestCount;
    passed := runResults.PassCount;
    failed := runResults.FailureCount;
    errors := runResults.ErrorCount;
    ignored := runResults.IgnoredCount;
    leaks := runResults.MemoryLeakCount;
  end
  else
  begin
    total := FCompleted;
    passed := FPassed;
    failed := FFailed;
    errors := FErrors;
    ignored := FIgnored;
    leaks := FLeaks;
  end;

  EmitRenderable(Widgets.Rule('[bold]Summary[/]').WithAlignment(TAlignment.Left).WithStyle(ruleStyle), False);
  //Without colour the chart is a row of identical blocks, so leave it out.
  if FColor and (total > 0) then
  begin
    chart := Widgets.BreakdownChart;
    chart := chart.WithWidth(Max(20, Min(60, FConsole.Profile.Width - 2)));
    chart := chart.WithShowTagValues(True);
    if passed > 0 then
      chart := chart.AddItem('Passed', passed, TAnsiColor.Green);
    if failed > 0 then
      chart := chart.AddItem('Failed', failed, TAnsiColor.Red);
    if errors > 0 then
      chart := chart.AddItem('Errors', errors, TAnsiColor.Fuchsia);
    if ignored > 0 then
      chart := chart.AddItem('Ignored', ignored, TAnsiColor.Yellow);
    if leaks > 0 then
      chart := chart.AddItem('Leaks', leaks, TAnsiColor.Purple);
    EmitRenderable(chart, False);
  end;
  EmitBlankLine;

  if total = 0 then
    line := '[bold yellow]' + Glyph(GLYPH_SKIP, '-') + ' NO TESTS[/]'
  else if (failed + errors + leaks) = 0 then
    line := '[bold green]' + Glyph(GLYPH_CHECK, '+') + ' PASSED[/]'
  else
    line := '[bold red]' + Glyph(GLYPH_CROSS, 'x') + ' FAILED[/]';

  line := line + '  ' + CountOf(total, 'test', 'tests');
  line := line + '  [green]' + IntToStr(passed) + ' passed[/]';
  if failed > 0 then
    line := line + '  [red]' + IntToStr(failed) + ' failed[/]';
  if errors > 0 then
    line := line + '  [fuchsia]' + IntToStr(errors) + ' errored[/]';
  if ignored > 0 then
    line := line + '  [yellow]' + IntToStr(ignored) + ' ignored[/]';
  if leaks > 0 then
    line := line + '  [purple]' + IntToStr(leaks) + ' leaked[/]';
  line := line + '  [grey]' + CountOf(FFixtureCount, 'fixture', 'fixtures') + ', ' + FormatDuration(NowMs);
  if Length(FSlots) > 1 then
    line := line + ', ' + IntToStr(Length(FSlots)) + ' threads';
  line := line + '[/]';
  EmitLine(line);
  EmitBlankLine;
end;

{ ITestLogger }

procedure TDUnitXRichConsoleLogger.OnTestingStarts(const threadId : TThreadID; testCount, testActiveCount : Cardinal);
var
  caps : TCapabilities;
  live : Boolean;
begin
  try
    FLock.Enter;
    try
      SetLength(FSlots, 0);
      FSlotByThread.Clear;
      FTallies.Clear;
      FFailures.Clear;
      FTimings.Clear;
      FCompleted := 0;
      FPassed := 0;
      FFailed := 0;
      FErrors := 0;
      FIgnored := 0;
      FLeaks := 0;
      FFixtureCount := 0;
      FLastFooterText := '';
      FNameColumnWidth := 0;
      FCounterColumnWidth := 0;

      if TDUnitX.Options.DontShowIgnored then
        FTotal := testActiveCount
      else
        FTotal := testCount;
      FStopwatch := TStopwatch.StartNew;

      caps := FConsole.Profile.Capabilities;
      FUnicode := caps.Unicode;
      FColor := caps.ColorSystem <> TColorSystem.NoColors;
      FNoWrap := not caps.Interactive;
      case FRequestedMode of
        TRichConsoleDisplayMode.Live : live := True;
        TRichConsoleDisplayMode.Plain : live := False;
      else
        live := caps.Interactive and caps.Ansi;
      end;

      FThreadsHint := 1;
      {$IFDEF PARALLEL_FIXTURES}
      if TDUnitX.Options.MaxDegreeOfParallelism > 1 then
        FThreadsHint := TDUnitX.Options.MaxDegreeOfParallelism;
      {$ENDIF}

      WriteHeader;
      if live then
        StartLive;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnStartTestFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);
var
  tally : TFixtureTally;
  runnable : Integer;
  longestName : Integer;
begin
  try
    runnable := CountRunnableTests(fixture, longestName);
    //Namespace containers have no tests of their own.
    if runnable = 0 then
      Exit;
    FLock.Enter;
    try
      tally := Default(TFixtureTally);
      tally.Total := runnable;
      tally.StartMs := NowMs;
      FTallies.AddOrSetValue(fixture.FullName, tally);
      //Size the footer columns for every test in the fixture now, so they
      //do not grow while the fixture runs. 16 = Length('fixture teardown').
      FNameColumnWidth := Max(FNameColumnWidth, Length(fixture.Name) + Length(GLYPH_SEPARATOR) + Max(longestName, 16));
      FCounterColumnWidth := Max(FCounterColumnWidth, 2 * Length(IntToStr(runnable)) + 1);
      ClaimSlotForFixture(threadId, fixture, TWorkerPhase.Starting);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnSetupFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);
begin
  try
    FLock.Enter;
    try
      ClaimSlotForFixture(threadId, fixture, TWorkerPhase.FixtureSetup);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnEndSetupFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);
var
  index : Integer;
begin
  try
    FLock.Enter;
    try
      index := SlotIndex(threadId, False);
      if (index >= 0) and (FSlots[index].Phase = TWorkerPhase.FixtureSetup) then
      begin
        FSlots[index].Phase := TWorkerPhase.Starting;
        FSlots[index].PhaseStartMs := NowMs;
      end;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnBeginTest(const threadId : TThreadID; const Test : ITestInfo);
var
  index : Integer;
begin
  try
    FLock.Enter;
    try
      index := SlotIndex(threadId, True);
      FSlots[index].Busy := True;
      FSlots[index].Phase := TWorkerPhase.Running;
      if Test.Fixture <> nil then
      begin
        FSlots[index].FixtureKey := Test.Fixture.FullName;
        FSlots[index].FixtureName := Test.Fixture.Name;
      end;
      FSlots[index].TestName := Test.Name;
      FSlots[index].StatusText := '';
      FSlots[index].PhaseStartMs := NowMs;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnSetupTest(const threadId : TThreadID; const Test : ITestInfo);
var
  index : Integer;
begin
  try
    FLock.Enter;
    try
      index := SlotIndex(threadId, False);
      if index >= 0 then
        FSlots[index].Phase := TWorkerPhase.TestSetup;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnExecuteTest(const threadId : TThreadID; const Test : ITestInfo);
var
  index : Integer;
begin
  try
    FLock.Enter;
    try
      index := SlotIndex(threadId, False);
      if index >= 0 then
        FSlots[index].Phase := TWorkerPhase.Running;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTeardownTest(const threadId : TThreadID; const Test : ITestInfo);
var
  index : Integer;
begin
  try
    FLock.Enter;
    try
      index := SlotIndex(threadId, False);
      if index >= 0 then
        FSlots[index].Phase := TWorkerPhase.TestTeardown;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTestSuccess(const threadId : TThreadID; const Test : ITestResult);
begin
  try
    FLock.Enter;
    try
      CountResult(Test, TTestResultType.Pass);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTestIgnored(const threadId : TThreadID; const AIgnored : ITestResult);
begin
  try
    FLock.Enter;
    try
      CountResult(AIgnored, TTestResultType.Ignored);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTestFailure(const threadId : TThreadID; const Failure : ITestError);
begin
  try
    FLock.Enter;
    try
      CountResult(Failure, TTestResultType.Failure);
      RecordFailure(Failure, TTestResultType.Failure);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTestError(const threadId : TThreadID; const Error : ITestError);
begin
  try
    FLock.Enter;
    try
      CountResult(Error, TTestResultType.Error);
      RecordFailure(Error, TTestResultType.Error);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTestMemoryLeak(const threadId : TThreadID; const Test : ITestResult);
begin
  try
    FLock.Enter;
    try
      CountResult(Test, TTestResultType.MemoryLeak);
      RecordFailure(Test, TTestResultType.MemoryLeak);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnEndTest(const threadId : TThreadID; const Test : ITestResult);
var
  index : Integer;
  timing : TTestTiming;
begin
  try
    FLock.Enter;
    try
      Inc(FCompleted);
      index := SlotIndex(threadId, False);
      if index >= 0 then
      begin
        //Wall time from OnBeginTest, so setup and teardown are included.
        timing.DurationMs := NowMs - FSlots[index].PhaseStartMs;
        if (Test <> nil) and (Test.Test <> nil) then
          timing.FullName := Test.Test.FullName
        else
          timing.FullName := FSlots[index].FixtureName + '.' + FSlots[index].TestName;
        FTimings.Add(timing);
        //Keep showing the last test (in grey) until the next one starts.
        FSlots[index].Phase := TWorkerPhase.Idle;
      end;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnLog(const logType : TLogLevel; const msg : string);
var
  index : Integer;
  context : string;
  line : string;
begin
  if IsRunnerResultMessage(msg) then
    Exit;
  try
    FLock.Enter;
    try
      context := '';
      index := SlotIndex(TThread.CurrentThread.ThreadID, False);
      if index >= 0 then
      begin
        FSlots[index].StatusText := FirstLine(msg);
        FSlots[index].StatusLevel := logType;
        if FSlots[index].TestName <> '' then
          context := FSlots[index].FixtureName + '.' + FSlots[index].TestName
        else
          context := FSlots[index].FixtureName;
      end;

      //Information is shown in the worker's row only. Warnings and errors
      //are kept in the scrollback as well.
      if logType <> TLogLevel.Information then
      begin
        if logType = TLogLevel.Warning then
          line := '  [yellow]warning[/] '
        else
          line := '  [red]error[/]   ';
        if context <> '' then
          line := line + '[grey]' + Esc(context) + ':[/] ';
        line := line + Esc(FirstLine(msg));
        EmitLine(line);
      end;
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTearDownFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);
begin
  try
    FLock.Enter;
    try
      ClaimSlotForFixture(threadId, fixture, TWorkerPhase.FixtureTeardown);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnEndTestFixture(const threadId : TThreadID; const results : IFixtureResult);
var
  key : string;
  tally : TFixtureTally;
  index : Integer;
begin
  try
    if (results = nil) or (results.Fixture = nil) then
      Exit;
    key := results.Fixture.FullName;
    FLock.Enter;
    try
      index := SlotIndex(threadId, False);
      if (index >= 0) and (FSlots[index].FixtureKey = key) then
      begin
        FSlots[index].Busy := False;
        FSlots[index].Phase := TWorkerPhase.Idle;
        FSlots[index].FixtureKey := '';
        FSlots[index].FixtureName := '';
        FSlots[index].TestName := '';
        FSlots[index].StatusText := '';
      end;
      if FTallies.TryGetValue(key, tally) then
      begin
        FTallies.Remove(key);
        Inc(FFixtureCount);
        WriteFixtureLine(key, tally, NowMs - tally.StartMs);
      end
      else
        Redraw(False);
    finally
      FLock.Leave;
    end;
  except
    HandleError;
  end;
end;

procedure TDUnitXRichConsoleLogger.OnTestingEnds(const RunResults : IRunResults);
begin
  try
    StopLive;
  except
    //Write the report anyway.
  end;
  try
    FLock.Enter;
    try
      WriteReport(RunResults);
    finally
      FLock.Leave;
    end;
  except
    //A logger must never raise.
  end;
end;

end.
