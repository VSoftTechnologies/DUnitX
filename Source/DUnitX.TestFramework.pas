{***************************************************************************}
{                                                                           }
{           DUnitX                                                          }
{                                                                           }
{           Copyright (C) 2015 Vincent Parrett & Contributors               }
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
{ This unit is contains ideas borrowed largely from NUnit                   }
{ Copyright © 2012-2014 Charlie Poole                                       }
{ License  : http://nunit.org/index.php?p=vsTestAdapterLicense&r=2.6.3      }
{                                                                           }
{***************************************************************************}

unit DUnitX.TestFramework;

interface

{$I DUnitX.inc}

uses
  System.Classes,
  System.SysUtils,
  System.SyncObjs,
  System.TypInfo,
  System.Rtti,
  System.TimeSpan,
  System.Generics.Collections,
  DUnitX.Assert,
  DUnitX.Assert.Ex,
  DUnitX.Attributes,
  DUnitX.Generics,
  DUnitX.Extensibility,
  DUnitX.Filters,
  DUnitX.ComparableFormat,
  DUnitX.Exceptions,
  DUnitX.Types;

{$HPPEMIT '#if defined(USEPACKAGES)'}
{$HPPEMIT '# pragma comment(lib, "DUnitXRuntime.bpi")'}
{$HPPEMIT '#else'}
{$HPPEMIT '# pragma comment(lib, "DUnitXRuntime")'}
{$HPPEMIT '#endif'}

type
  TestFixtureAttribute = DUnitX.Attributes.TestFixtureAttribute;
  TestInOwnThreadAttribute = DUnitX.Attributes.TestInOwnThreadAttribute;
  SetupFixtureAttribute = DUnitX.Attributes.SetupFixtureAttribute;
  SetupAttribute = DUnitX.Attributes.SetupAttribute;
  TearDownAttribute = DUnitX.Attributes.TearDownAttribute;
  TearDownFixtureAttribute = DUnitX.Attributes.TearDownFixtureAttribute;
  IgnoreMemoryLeaks = DUnitX.Attributes.IgnoreMemoryLeaks;
  TestAttribute = DUnitX.Attributes.TestAttribute;
  CategoryAttribute = DUnitX.Attributes.CategoryAttribute;
  IgnoreAttribute = DUnitX.Attributes.IgnoreAttribute;
  RepeatTestAttribute = DUnitX.Attributes.RepeatTestAttribute;
  MaxTimeAttribute = DUnitX.Attributes.MaxTimeAttribute;
  WillRaiseAttribute = DUnitX.Attributes.WillRaiseAttribute;
  TestCaseInfo = DUnitX.Attributes.TestCaseInfo;
  TestCaseInfoArray = DUnitX.Attributes.TestCaseInfoArray;

  CustomTestCaseAttribute = DUnitX.Attributes.CustomTestCaseAttribute;
  CustomTestCaseGeneratorAttribute = DUnitX.Attributes.CustomTestCaseGeneratorAttribute;
  TestCaseAttribute = DUnitX.Attributes.TestCaseAttribute;
  NamedTestCaseAttribute = DUnitX.Attributes.NamedTestCaseAttribute;
  TestCaseProviderAttribute = DUnitX.Attributes.TestCaseProviderAttribute;
  TestCaseSourceAttribute = DUnitX.Attributes.TestCaseSourceAttribute;
  AutoNameTestCaseAttribute = DUnitX.Attributes.TestCaseAttribute deprecated 'Use TestCase, which now names its cases from their values';
  CustomTestCaseSourceAttribute = DUnitX.Attributes.CustomTestCaseGeneratorAttribute deprecated 'Use CustomTestCaseGeneratorAttribute';

  TExceptionInheritance = DUnitX.Types.TExceptionInheritance;

  TTestMethod = DUnitX.Extensibility.TTestMethod;

  TTestLocalMethod = TProc;

{$SCOPEDENUMS ON}
  TLogLevel = (
    Information,
    Warning,
    Error
  );
{$SCOPEDENUMS OFF}

  TLogMessage = record
    Level : TLogLevel;
    Msg : string;
  end;

  TLogMessageArray = array of TLogMessage;

const
  TLogLevelDesc     : array[TLogLevel] of string = ('Info', 'Warn', 'Err');

  exExact           = DUnitX.Types.exExact;
  exDescendant      = DUnitX.Types.exDescendant;

type
  ///	<summary>
  ///	  This helper class is intended to redirect the writeln method to a test
  ///	  runner so that it is logged correctly.
  ///	</summary>
  TTestFixtureHelper = class helper for TObject
  public
    procedure Log(const logType : TLogLevel; const msg : string); overload;
    procedure Log(const msg : string); overload;
    //for backwards compatibility with DUnit tests.
    procedure Status(const msg : string);
    //redirects WriteLn to our loggers.
    procedure WriteLn(const msg : string); overload;
    procedure WriteLn; overload;
  end;

  // inherit because redeclaration raises ICE
  Assert = class(DUnitX.Assert.Ex.Assert);

{$M+}
  ITestFixtureInfo = interface;
{$M-}

{$M+}
  ITestInfo = interface
    ['{FF61A6EB-A76B-4BE7-887A-598EBBAE5611}']
    function GetName : string;
    function GetFullName : string;
    function GetMethodName : string;
    function GetCategories : TList<string>;
    function GetActive : boolean;
    function GetTestFixture : ITestFixtureInfo;

    function GetTestStartTime : TDateTime;
    function GetTestEndTime : TDateTime;
    function GetTestDuration : TTimeSpan;

    function GetEnabled : boolean;
    procedure SetEnabled(const value : boolean);

    property Name : string read GetName;
    property FullName : string read GetFullName;
    property MethodName : string read GetMethodName;
    property Enabled : boolean read GetEnabled write SetEnabled;
    property Categories : TList<string> read GetCategories;

    property Active : boolean read GetActive;
    property Fixture : ITestFixtureInfo read GetTestFixture;
  end;

  ITestInfoList = interface(IList<ITestInfo>)
    ['{1C614DC2-537F-4229-863D-669E4211074E}']
  end;

  TTestInfoList = class(TDUnitXList<ITestInfo>, ITestInfoList);
{$M-}

{$M+}
  ITestFixtureInfo = interface
    ['{9E98B1E8-583A-49FC-B409-9B6937E22E81}']
    function GetName : string;
    function GetNameSpace : string;
    function GetFullName : string;
    function GetUnitName : string;
    function GetCategories : TList<string>;
    function GetDescription : string;
    function GetTests : IList<ITestInfo>;
    function GetTestClass : TClass;
    function GetSetupMethodName : string;
    function GetSetupFixtureMethodName : string;
    function GetTearDownMethodName : string;
    function GetTearDownFixtureMethodName : string;
    function GetTestInOwnThread : boolean;
    function GetHasChildren : boolean;

    function GetTestCount : cardinal;
    function GetActiveTestCount : cardinal;

    property Name : string read GetName;
    property NameSpace : string read GetNameSpace;
    property FullName : string read GetFullName;
    property UnitName : string read GetUnitName;
    property Description : string read GetDescription;
    property HasChildFixtures : boolean read GetHasChildren;
    property TestClass : TClass read GetTestClass;
    property Tests : IList<ITestInfo> read GetTests;
    property SetupMethodName : string read GetSetupMethodName;
    property SetupFixtureMethodName : string read GetSetupFixtureMethodName;
    property TearDownMethodName : string read GetTearDownMethodName;
    property TearDownFixtureMethodName : string read GetTearDownFixtureMethodName;
    property TestInOwnThread : boolean read GetTestInOwnThread;
    property Categories : TList<string> read GetCategories;

    property TestCount : cardinal read GetTestCount;
    property ActiveTestCount : cardinal read GetActiveTestCount;
  end;

  ITestFixtureInfoList = interface(IList<ITestFixtureInfo>)
    ['{DEE229E7-1450-4DC1-BEEA-562461439084}']
  end;
{$M-}
  TTestFixtureInfoList = class(TDUnitXList<ITestFixtureInfo>, ITestFixtureInfoList);

{$M+}
  IResult = interface
    ['{AEA1E458-157B-4B3A-9474-44EDFB3EE7A1}']
    function GetStartTime : TDateTime;
    function GetFinishTime : TDateTime;
    function GetDuration : TTimeSpan;

    //Timing
    property StartTime : TDateTime read GetStartTime;
    property FinishTime : TDateTime read GetFinishTime;
    property Duration : TTimeSpan read GetDuration;
  end;
{$M-}

{$SCOPEDENUMS ON}
  TTestResultType = (
    Pass,
    Failure,
    Error,
    Ignored,
    MemoryLeak,
    Warning
  );
{$M+}
  ITestResult = interface(IResult)
    ['{EFD44ABA-4F3E-435C-B8FC-1F8EB4B35A3B}']
    function GetTest : ITestInfo;
    function GetResult : boolean;
    function GetResultType : TTestResultType;
    function GetMessage : string;
    function GetLogMessages : TLogMessageArray;
    function GetStackTrace : string;

    //Test
    property Test : ITestInfo read GetTest;

    //Results
    property Result : boolean read GetResult;
    property ResultType : TTestResultType read GetResultType;
    property Message : string read GetMessage;
    property LogMessages : TLogMessageArray read GetLogMessages;
    property StackTrace : string read GetStackTrace;

  end;
{$M-}

  ITestError = interface(ITestResult)
    ['{375941C6-CEFD-44E5-9646-30D7915B8A71}']
    function GetExceptionClass : ExceptClass;
    function GetExceptionMessage : string;
    function GetExceptionLocationInfo : string;
    function GetExceptionAddressInfo : string;
    function GetExceptionAddress : Pointer;
    function GetIsComparable : boolean;
    function GetExpected : string;
    function GetActual : string;
    function GetFormat : TDUnitXComparableFormatClass;

    property ExceptionClass : ExceptClass read GetExceptionClass;
    property ExceptionMessage : string read GetExceptionMessage;
    property ExceptionLocationInfo : string read GetExceptionLocationInfo;
    property ExceptionAddressInfo : string read GetExceptionAddressInfo;
    property ExceptionAddress : Pointer read GetExceptionAddress;
    property IsComparable : boolean read GetIsComparable;
    property Expected : string read GetExpected;
    property Actual : string read GetActual;
    property Format : TDUnitXComparableFormatClass read GetFormat;
  end;

  IFixtureResult = interface(IResult)
    ['{7264579D-495E-4E00-A15D-751E6A65BEF6}']
    function GetErrorCount : integer;
    function GetFailureCount : integer;
    function GetIgnoredCount : integer;
    function GetPassCount : integer;
    function GetHasFailures : boolean;
    function GetTestResultCount : integer;
    function GetChildCount : integer;

    function GetFixture : ITestFixtureInfo;
    function GetTestResults : IList<ITestResult>;
    function GetChildren : IList<IFixtureResult>;
    function GetFailures : IList<ITestResult>;
    function GetErrors : IList<ITestError>;
    function GetPasses : IList<ITestResult>;
    function GetName : string;
    function GetNamespace : string;
    procedure Reduce;

    property HasFailures : Boolean read GetHasFailures;
    property FailureCount : integer read GetFailureCount;
    property ErrorCount : integer read GetErrorCount;
    property IgnoredCount : integer read GetIgnoredCount;
    property PassCount : integer read GetPassCount;
    property ResultCount : integer read GetTestResultCount;
    property ChildCount : integer read GetChildCount;

    property Name : string read GetName;
    property Namespace : string read GetNamespace;
    property Fixture : ITestFixtureInfo read GetFixture;
    property Children : IList<IFixtureResult> read GetChildren;
    property TestResults : IList<ITestResult> read GetTestResults;
    property Failures : IList<ITestResult> read GetFailures;
    property Errors : IList<ITestError> read GetErrors;
    property Passes : IList<ITestResult> read GetPasses;
  end;

{$M+}
  IRunResults = interface(IResult)
    ['{4A335B76-33E3-48FD-87DF-9462428C60DA}']
    function GetFixtureCount : integer;
    function GetTestCount : integer;
    function GetAllPassed : boolean;
    function GetFailureCount : integer;
    function GetErrorCount : integer;
    function GetMemoryLeakCount : Integer;
    function GetPassCount : integer;
    function GetIgnoredCount : integer;
    function GetSuccessRate : integer;

    function GetFixtureResults : IEnumerable<IFixtureResult>;

    function GetAllTestResults : IEnumerable<ITestResult>;

    function ToString : string;

    property TestCount : integer read GetTestCount;
    property FixtureCount : integer read GetFixtureCount;

    property FailureCount : integer read GetFailureCount;
    property ErrorCount : integer read GetErrorCount;
    property IgnoredCount : integer read GetIgnoredCount;
    property PassCount : integer read GetPassCount;
    property MemoryLeakCount : integer read GetMemoryLeakCount;

    property SuccessRate : integer read GetSuccessRate;
    //means all enabled/not ignored tests passed.
    property AllPassed : boolean read GetAllPassed;

    property FixtureResults : IEnumerable<IFixtureResult> read GetFixtureResults;
  end;
{$M-}

  ITestLogger = interface
    ['{AADCA392-421C-4060-8D47-79D7CAAB0EEF}']

    ///	<summary>
    ///	  Called at the start of testing. The default console logger prints the
    ///	  DUnitX banner.
    ///	</summary>
    procedure OnTestingStarts(const threadId : TThreadID; testCount, testActiveCount : Cardinal);

    ///	<summary>
    ///	  //Called before a Fixture is run.
    ///	</summary>
    procedure OnStartTestFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);

    ///	<summary>
    ///	  //Called before a fixture Setup method is run
    ///	</summary>
    procedure OnSetupFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);

    ///	<summary>
    ///	  Called after a fixture setup method is run.
    ///	</summary>
    procedure OnEndSetupFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);

    ///	<summary>
    ///	  Called before a Test method is run.
    ///	</summary>
    procedure OnBeginTest(const threadId : TThreadID; const Test : ITestInfo);

    ///	<summary>
    ///	  Called before a test setup method is run.
    ///	</summary>
    procedure OnSetupTest(const threadId : TThreadID; const Test : ITestInfo);

    ///	<summary>
    ///	  Called after a test setup method is run.
    ///	</summary>
    procedure OnEndSetupTest(const threadId : TThreadID; const Test : ITestInfo);

    ///	<summary>
    ///	  Called before a Test method is run.
    ///	</summary>
    procedure OnExecuteTest(const threadId : TThreadID; const Test : ITestInfo);

    ///	<summary>
    ///	  Called when a test succeeds
    ///	</summary>
    procedure OnTestSuccess(const threadId : TThreadID; const Test : ITestResult);

    ///	<summary>
    ///	  Called when a test errors.
    ///	</summary>
    procedure OnTestError(const threadId : TThreadID; const Error : ITestError);

    ///	<summary>
    ///	  Called when a test fails.
    ///	</summary>
    procedure OnTestFailure(const threadId : TThreadID; const Failure : ITestError);

    /// <summary>
    ///   called when a test is ignored.
    /// </summary>
    procedure OnTestIgnored(const threadId : TThreadID; const AIgnored : ITestResult);

    /// <summary>
    ///   called when a test memory leaks.
    /// </summary>
    procedure OnTestMemoryLeak(const threadId : TThreadID; const Test : ITestResult);

    /// <summary>
    ///   allows tests to write to the log.
    /// </summary>
    procedure OnLog(const logType : TLogLevel; const msg : string);

    /// <summary>
    ///   called before a Test Teardown method is run.
    /// </summary>
    procedure OnTeardownTest(const threadId : TThreadID; const Test : ITestInfo);

    /// <summary>
    ///   called after a test teardown method is run.
    /// </summary>
    procedure OnEndTeardownTest(const threadId : TThreadID; const Test : ITestInfo);

    /// <summary>
    ///   called after a test method and teardown is run.
    /// </summary>
    procedure OnEndTest(const threadId : TThreadID; const Test : ITestResult);

    /// <summary>
    ///   called before a Fixture Teardown method is called.
    /// </summary>
    procedure OnTearDownFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);

    /// <summary>
    ///   called after a Fixture Teardown method is called.
    /// </summary>
    procedure OnEndTearDownFixture(const threadId : TThreadID; const fixture : ITestFixtureInfo);

    /// <summary>
    ///   called after a Fixture has run.
    /// </summary>
    procedure OnEndTestFixture(const threadId : TThreadID; const results : IFixtureResult);

    /// <summary>
    ///   called after all fixtures have run.
    /// </summary>
    procedure OnTestingEnds(const RunResults : IRunResults);
  end;

  TDUnitXExitBehavior = (
    Continue,                           //The runner will exit normally
    Pause                               //The runner will pause after displaying it's results
  );

  TDUnitXExitMode = (
    Simple,                             //EXIT_ERRORS when any test fails, errors or leaks (default)
    Bitmask                             //EXIT_BIT_* flags OR'd together
  );

  TDunitXConsoleMode = (
    Off,                                // Don't create a console runner
    Quiet,                              // Create a console runner in quiet mode
    Verbose                             // Create a console runner in verbose mode
  );

  ITestRunner = interface
    ['{06C0D8D2-B2D7-42F9-8D23-8F2D8A75263F}']
    procedure AddLogger(const value : ITestLogger);

    function GetUseRTTI : boolean;
    procedure SetUseRTTI(const value : boolean);

    function GetFailsOnNoAsserts : boolean;
    procedure SetFailsOnNoAsserts(const value : boolean);

    function CurrentTestName : string;

    //This is exposed for the GUI Runner cast as ITestFixtureList.
    function BuildFixtures : IInterface;

    function Execute : IRunResults;

    procedure Log(const logType : TLogLevel; const msg : string); overload;
    procedure Log(const msg : string); overload;
    //for backwards compatibility with DUnit tests.
    procedure Status(const msg : string);
    //redirects WriteLn to our loggers.
    procedure WriteLn(const msg : string); overload;
    procedure WriteLn; overload;

    ///	<summary>
    ///	  When true, test fixtures will be found by using RTTI to search for
    ///	  classes decorated as TestFixtures.  Note for this to work you may
    ///	  need to use {$STRONGLINKTYPES ON} otherwise the classes may not get
    ///	  linked as they are not referenced. When False you will need to
    ///	  register the fixtures using TDUnitX.RegisterTestFixture
    ///	</summary>
    property UseRTTI : boolean read GetUseRTTI write SetUseRTTI;

    property FailsOnNoAsserts : boolean read GetFailsOnNoAsserts write SetFailsOnNoAsserts;

    function GetUseThreadPool : boolean;
    procedure SetUseThreadPool(value : boolean);

    function GetMaxThreads : integer;
    procedure SetMaxThreads(value : integer);

    //when true, and MaxThreads is above 1, fixtures are run in parallel, on up to MaxThreads threads of their own.
    //Loggers are then called from those threads, one call at a time.
    property UseThreadPool : boolean read GetUseThreadPool write SetUseThreadPool;

    property MaxThreads : integer read GetMaxThreads write SetMaxThreads;
  end;

  TDUnitXOptions = class
  private
    FXMLOutputFile : string;
    FXMLFullTestNames : boolean;
    FRun : TStringList;
    FRunListFile : string;
    FInclude : string;
    FExclude : string;
    FLogLevel : TLogLevel;
    FHideBanner : boolean;
    FExitBehavior : TDUnitXExitBehavior;
    FConsoleMode : TDunitXConsoleMode;
    FShowUsage : boolean;
    FDontShowIgnored : boolean;
    FExitMode : TDUnitXExitMode;
    FFailOnIgnored : boolean;
    FFailOnNoTests : boolean;
    FMaxDegreeOfParallelism : integer;
  public
    constructor Create;
    destructor Destroy; override;
    //The xml output file to be generated by xml loggers
    property XMLOutputFile : string read FXMLOutputFile write FXMLOutputFile;

    //The NUnit XML logger, writing NUnit 2.x, names each test-case by the test's full name (namespace, fixture and
    //test) instead of the test's name alone.  Defaults to false
    property XMLFullTestNames : boolean read FXMLFullTestNames write FXMLFullTestNames;

    // Specify the tests to run.
    property Run : TStringList read FRun;

    //the name of a file which lists the tests to run.
    property RunListFile : string read FRunListFile write FRunListFile;

    //Category Include Pattern
    property Include : string read FInclude write FInclude;

    //Category Exclude Pattern
    property Exclude : string read FExclude write FExclude;

    property LogLevel : TLogLevel read FLogLevel write FLogLevel;

    //If true do not show the banner
    property HideBanner : boolean read FHideBanner write FHideBanner;

    //Defaults to Continue
    property ExitBehavior : TDUnitXExitBehavior read FExitBehavior write FExitBehavior;

    property ConsoleMode : TDunitXConsoleMode read FConsoleMode write FConsoleMode;

    // Show command line usage
    property ShowUsage : boolean read FShowUsage write FShowUsage;

    //Don't run or show ignored tests at all
    property DontShowIgnored : boolean read FDontShowIgnored write FDontShowIgnored;

    //How TDUnitX.ExitCodeFor reports the outcome. Defaults to Simple
    property ExitMode : TDUnitXExitMode read FExitMode write FExitMode;

    //Ignored tests make the exit code non zero
    property FailOnIgnored : boolean read FFailOnIgnored write FFailOnIgnored;

    //A run in which no test executes (all filtered out or ignored) makes the exit code non zero
    property FailOnNoTests : boolean read FFailOnNoTests write FFailOnNoTests;

    //The most fixtures run at once, each on a thread of its own.  0 or 1 (the default is 0) runs them one at a time on
    //the runner's thread.
    property MaxDegreeOfParallelism : integer read FMaxDegreeOfParallelism write FMaxDegreeOfParallelism;
  end;

  TDUnitX = class
  private
    class var
      FOptions : TDUnitXOptions;
      FFilter : ITestFilter;
      FAssertCounters : TDictionary<TThreadID, Cardinal>;
      FLock : TCriticalSection;
  protected
    class constructor Create;
    class destructor Destroy;
  public class var
      RegisteredFixtures : TDictionary<TClass, string>;
  public
    class function CreateRunner : ITestRunner; overload;
    class function CreateRunner(const ALogger : ITestLogger) : ITestRunner; overload;
    class function CreateRunner(const ALoggers : array of ITestLogger) : ITestRunner; overload;
    class procedure RegisterTestFixture(const AClass : TClass; const AName : string = '');
    class function CurrentRunner : ITestRunner;
    class function GetAssertCount(const AThreadId : TThreadID) : Cardinal;
    ///  Parses the command line options and applies them the the Options object.
    ///  Will throw exception if there are errors.
    class procedure CheckCommandLine;
    ///  The process exit code for a run, according to Options.ExitMode, Options.FailOnIgnored and Options.FailOnNoTests.
    class function ExitCodeFor(const AResults : IRunResults) : integer;
    ///  The exit code for the given counts. Simple returns EXIT_OK or EXIT_ERRORS,
    ///  Bitmask returns the EXIT_BIT_* flags for the non zero counts.
    class function CalcExitCode(const AMode : TDUnitXExitMode; const AFailOnIgnored : boolean;
      const AErrors, AFailures, ALeaks, AIgnored : integer) : integer;
    //   Container for all options supported
    class property Options : TDUnitXOptions read FOptions;
    //   This is the test filter used by the runners. It's here because we need to build it when checking the command line.
    class property Filter : ITestFilter read FFilter write FFilter;
  end;

  // Register an implementation via TDUnitXServiceLocator.DefaultContainer
  IStacktraceProvider = interface
    ['{382288B7-932C-4B6E-8417-660FFCA849EB}']
    function GetStackTrace(const ex : Exception; const exAddressAddress : Pointer) : string;
    function PointerToLocationInfo(const Addrs : Pointer) : string;
    function PointerToAddressInfo(Addrs : Pointer) : string;
  end;

  IMemoryLeakMonitor = interface
    ['{A374A4D0-9BF6-4E01-8A29-647F92CBF41C}']
    procedure PreSetup;
    procedure PostSetUp;
    procedure PreTest;
    procedure PostTest;
    procedure PreTearDown;
    procedure PostTearDown;

    function SetUpMemoryAllocated : Int64;
    function TearDownMemoryAllocated : Int64;
    function TestMemoryAllocated : Int64;
  end;

  IMemoryLeakMonitor2 = interface(IMemoryLeakMonitor)
    ['{33559983-D522-4ED5-9B5E-AC9A055FA01A}']
    function GetReport : string;
  end;

const
  EXIT_OK           = 0;
  EXIT_ERRORS       = 1;
  EXIT_OPTIONS_ERROR = 100;

  //Exit code flags used when Options.ExitMode is Bitmask
  EXIT_BIT_RUNNER   = $01; //Bad command line options, or the run aborted
  EXIT_BIT_ERRORS   = $02; //Tests raised unexpected exceptions
  EXIT_BIT_FAILURES = $04; //Tests failed an assertion
  EXIT_BIT_LEAKS    = $08; //Tests leaked memory
  EXIT_BIT_IGNORED  = $10; //Tests were ignored, only with Options.FailOnIgnored
  EXIT_BIT_NO_TESTS = $20; //No test was executed, only with Options.FailOnNoTests

implementation

uses
  System.Variants,
  System.Math,
  System.StrUtils,
  System.Types,
  System.RegularExpressions,
  System.Generics.Defaults,
  DUnitX.ResStrs,
  DUnitX.ConsoleWriter.Base,
  DUnitX.Banner,
  DUnitX.OptionsDefinition,
  DUnitX.CommandLine.Options,
  DUnitX.TestRunner,
  DUnitX.Utils,
  DUnitX.ServiceLocator,
  DUnitX.MemoryLeakMonitor.Default,
  DUnitX.FixtureProvider,
  DUnitX.FilterBuilder,
  DUnitX.WeakReference,
  DUnitX.TestDataProvider
  {$IFDEF DELPHI_XE3}
  ,DUnitX.Init
  {$ENDIF}
  ;

{ TDUnitXOptions }

constructor TDUnitXOptions.Create;
begin
  FRun := TStringList.Create;
  FLogLevel := TLogLevel.Information;
  FExitBehavior := TDUnitXExitBehavior.Continue;
  FConsoleMode := TDUnitXConsoleMode.Verbose;
  FMaxDegreeOfParallelism := 0; //don't use threads by default.
end;

destructor TDUnitXOptions.Destroy;
begin
  FRun.Free;
  inherited;
end;

{ TDUnitX }

class function TDUnitX.CreateRunner : ITestRunner;
begin
  result := CreateRunner(nil);
end;

class function TDUnitX.CreateRunner(const ALogger : ITestLogger) : ITestRunner;
begin
  result := TDUnitXTestRunner.Create(ALogger);
end;

class function TDUnitX.CreateRunner(
  const ALoggers : array of ITestLogger) : ITestRunner;
begin
  Result := TDUnitXTestRunner.Create(ALoggers);
end;

procedure WriteLine(consoleWriter : IDUnitXConsoleWriter; const value : string);
begin
  if consoleWriter <> nil then
    consoleWriter.WriteLn(value)
  else
    System.Writeln(value);
end;

procedure ShowUsage(consoleWriter : IDUnitXConsoleWriter);
begin
  if consoleWriter <> nil then
    consoleWriter.SetColour(ccBrightYellow, ccDefault);
  Writeline(consoleWriter, Format(SUsage, [ExtractFileName(ParamStr(0))]) + #13#10);
  Writeline(consoleWriter, SOptions);
  if consoleWriter <> nil then
    consoleWriter.SetColour(ccBrightWhite, ccDefault);

  TOptionsRegistry.PrintUsage(procedure(value : string)
    begin
      WriteLine(consoleWriter, value);
    end);
  if consoleWriter <> nil then
    consoleWriter.SetColour(ccDefault);
end;

class procedure TDUnitX.CheckCommandLine;
var
  parseResult : ICommandLineParseResult;
  consoleWriter : IDUnitXConsoleWriter;
begin
  parseResult := TOptionsRegistry.Parse;
  if parseResult.HasErrors then
  begin
    //if it's a console tell the user what they did wrong
    if IsConsole then
    begin
      //we may have successfully parsed this option so we should respect it.
      if not FOptions.HideBanner then
        DUnitX.Banner.ShowBanner;

      consoleWriter := TDUnitXServiceLocator.DefaultContainer.Resolve<IDUnitXConsoleWriter>;
      if consoleWriter <> nil then
        consoleWriter.SetColour(ccBrightRed, ccDefault);
      Writeline(consoleWriter, parseResult.ErrorText);
      //if the user said hidebanner then don't print the usage either
      if not FOptions.HideBanner then
        ShowUsage(consoleWriter);
      if consoleWriter <> nil then
        consoleWriter.SetColour(ccDefault, ccDefault);
      if FOptions.ExitMode = TDUnitXExitMode.Bitmask then
        System.ExitCode := EXIT_BIT_RUNNER
      else
        System.ExitCode := EXIT_OPTIONS_ERROR;
      raise ECommandLineError.Create(parseResult.ErrorText);
    end
    else
      //Not a console app, raise an exception and let the GUI app deal with it??
      raise ECommandLineError.Create(parseResult.ErrorText);
  end
  else
  begin
    //Command line options parsed ok.
    if IsConsole then
    begin
      if not FOptions.HideBanner then
        DUnitX.Banner.ShowBanner;
      //if /? or -h then just show usage and exit
      if FOptions.ShowUsage then
      begin
        consoleWriter := TDUnitXServiceLocator.DefaultContainer.Resolve<IDUnitXConsoleWriter>;
        ShowUsage(consoleWriter);
        consoleWriter := nil;
        parseResult := nil;
        Halt(EXIT_OK);
      end;
    end;

    //Build the filter only if we're actually going to run tests (not just showing help)
    FFilter := TDUnitXFilterBuilder.BuildFilter(FOptions);
  end;

end;

class constructor TDUnitX.Create;
begin
  FOptions := TDUnitXOptions.Create;
  FAssertCounters := TDictionary<TThreadID, Cardinal>.Create(8);
  FLock := TCriticalSection.Create;
  RegisteredFixtures := TDictionary<TClass, string>.Create;
  //Make sure we have at least a dummy memory leak monitor registered.
  if not TDUnitXServiceLocator.DefaultContainer.HasService<IMemoryLeakMonitor> then
    DUnitX.MemoryLeakMonitor.Default.RegisterDefaultProvider;
  FFilter := nil;
  Assert.OnAssert := procedure
      var
      threadId : TThreadID;
      value : cardinal;
    begin
      threadId := TThread.CurrentThread.ThreadID;
      FLock.Enter;
      try
        if FAssertCounters.TryGetValue(threadId, value) then
        begin
          Inc(value);
          FAssertCounters.AddOrSetValue(threadId, value);
        end
        else
          FAssertCounters.Add(threadId, 1)
      finally
        FLock.Leave;
      end;
    end;
end;

class function TDUnitX.CalcExitCode(const AMode : TDUnitXExitMode; const AFailOnIgnored : boolean;
  const AErrors, AFailures, ALeaks, AIgnored : integer) : integer;
begin
  result := 0;
  if AErrors > 0 then
    result := result or EXIT_BIT_ERRORS;
  if AFailures > 0 then
    result := result or EXIT_BIT_FAILURES;
  if ALeaks > 0 then
    result := result or EXIT_BIT_LEAKS;
  if AFailOnIgnored and (AIgnored > 0) then
    result := result or EXIT_BIT_IGNORED;

  if (AMode = TDUnitXExitMode.Simple) and (result <> 0) then
    result := EXIT_ERRORS;
end;

class function TDUnitX.ExitCodeFor(const AResults : IRunResults) : integer;
begin
  result := CalcExitCode(FOptions.ExitMode, FOptions.FailOnIgnored,
    AResults.ErrorCount, AResults.FailureCount, AResults.MemoryLeakCount, AResults.IgnoredCount);
  if FOptions.FailOnNoTests and (AResults.TestCount - AResults.IgnoredCount <= 0) then
  begin
    if FOptions.ExitMode = TDUnitXExitMode.Simple then
      result := EXIT_ERRORS
    else
      result := result or EXIT_BIT_NO_TESTS;
  end;
end;

class function TDUnitX.CurrentRunner : ITestRunner;
var
  ref : IWeakReference<ITestRunner>;
  found : boolean;
begin
  //Fixtures running in parallel register the runner for their threads, so read the list under its lock.
  MonitorEnter(TDUnitXTestRunner.FActiveRunners);
  try
    found := TDUnitXTestRunner.FActiveRunners.TryGetValue(TThread.CurrentThread.ThreadId, ref);
  finally
    MonitorExit(TDUnitXTestRunner.FActiveRunners);
  end;
  if not found then
    raise Exception.Create(SNoRunner);
  result := ref.Data;

end;

class destructor TDUnitX.Destroy;
begin
  RegisteredFixtures.Free;
  FOptions.Free;
  FAssertCounters.Free;
  FLock.Free;
end;

class function TDUnitX.GetAssertCount(const AThreadId : TThreadID) : Cardinal;
begin
  result := 0;
  FLock.Enter;
  try
    FAssertCounters.TryGetValue(AThreadId, result);
  finally
    FLock.Leave;
  end;
end;

class procedure TDUnitX.RegisterTestFixture(const AClass : TClass; const AName : string);
var
  sName : string;
  attrib : TestFixtureAttribute;
  rType : TRttiType;
begin
  // If a name is passed in, then that's what we'll use, otherwise see if there
  // is a TestFixture attribute and if it's name is set then use it. If no
  // attribute then fallback to classname
  if AName <> '' then
    sName := AName
  else
  begin
    rType := DUnitX.Utils.GetRttiType(AClass);
    if rType <> nil then
    begin
      if rType.TryGetAttributeOfType<TestFixtureAttribute>(attrib) then
        sName := attrib.Name;
    end;

    if sName = '' then
      sName := AClass.ClassName;

  end;

  if not RegisteredFixtures.ContainsKey(AClass) then
    RegisteredFixtures.Add(AClass, sName);
end;

{ TTestFixtureHelper }

procedure TTestFixtureHelper.Log(const msg : string);
begin
  Self.Log(TLogLevel.Information, msg);
end;

procedure TTestFixtureHelper.Log(const logType : TLogLevel; const msg : string);
var
  runner : ITestRunner;
  ref : IWeakReference<ITestRunner>;
  found : boolean;
begin
  MonitorEnter(TDUnitXTestRunner.FActiveRunners);
  try
    found := TDUnitXTestRunner.FActiveRunners.TryGetValue(TThread.CurrentThread.ThreadId, ref);
  finally
    MonitorExit(TDUnitXTestRunner.FActiveRunners);
  end;
  if found then
  begin
    runner := ref.Data;
    if runner <> nil then
      runner.Log(logType, msg)
    else
      System.Writeln(msg);
  end
  else
    System.Writeln(msg);
end;

procedure TTestFixtureHelper.Status(const msg : string);
begin
  Self.Log(TLogLevel.Information, msg);
end;

procedure TTestFixtureHelper.WriteLn;
begin
  Self.Log(TLogLevel.Information, '');
end;

procedure TTestFixtureHelper.WriteLn(const msg : string);
begin
  Self.Log(TLogLevel.Information, msg);
end;

procedure InitAssert;
begin
  Assert.TestFailure := ETestFailure;
  Assert.TestPass := ETestPass;
  Assert.TestIgnored := ETestIgnored;
end;

{$IFNDEF DELPHI_XE3}

initialization
  InitAssert;
  TDUnitXServiceLocator.DefaultContainer.RegisterType<IFixtureProvider, TDUnitXFixtureProvider>();

finalization

{$ENDIF}

end.

