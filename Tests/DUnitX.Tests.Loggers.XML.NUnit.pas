{***************************************************************************}
{                                                                           }
{           DUnitX                                                          }
{                                                                           }
{           Copyright (C) 2012 Vincent Parrett                              }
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

unit DUnitX.Tests.Loggers.XML.NUnit;

interface

{$I DUnitX.inc}

uses
  System.Classes,
  DUnitX.TestFramework,
  DUnitX.Loggers.XML.NUnit;

type
{$M+}
  [TestFixture]
  TDUnitX_LoggerXMLNUnitTests = class
  public
    [Test]
    procedure FileLogger_Accepts_A_Bare_File_Name;
    [Test(false)]
    procedure OnTestingStarts_Fills_The_Start_Of_The_Stream_With_Header_Info;
    [Test]
    procedure OnTestingEnds_Escapes_Category_Names;
    //  [Test(false)]
  //    procedure OnTestingEnds_Fills_The_End_Of_The_Stream_With_Testing_Result_Info;
    [Test]
    procedure OnTestingEnds_Writes_The_Assembly_Time_As_A_Duration;
    [Test(false)]
    procedure OnTestWarning_Adds_Warnings_To_Be_Written_Out_On_Next_Error;
    procedure OnTestWarning_Adds_Warnings_To_Be_Written_Out_On_Next_Success;
    [Test]
    procedure OnTestingEnds_Reports_An_Errored_Fixture_As_Failed;
    [Test]
    procedure OnTestingEnds_Counts_A_Leak_As_A_Failure_In_The_Header;
    //#162: a passed test's message (Assert.Pass's, or what it logged) is written as NUnit 2.x writes it, a
    //<reason><message> in its test-case; a passed test without one stays a self-closed element
    [Test]
    procedure OnTestingEnds_Writes_The_Message_Of_A_Passed_Test;
    //Without a format the logger writes NUnit 2.x, as it always has
    [Test]
    procedure Default_Format_Is_NUnit2;
    [Test]
    procedure NUnit3_Writes_A_Test_Run_With_Counts;
    [Test]
    procedure NUnit3_Writes_The_Results_Of_The_Test_Cases;
    [Test]
    procedure NUnit3_Writes_A_Passing_Run_As_Passed;
    //Reduce collapsing two levels keeps the full namespace
    [Test]
    procedure Reduce_Keeps_The_Full_Namespace_Across_Two_Levels;
    //By default a test-case is named by the test's name alone; with FullTestNames (--xmlfulltestnames) by its full
    //name, so that same-named tests of different fixtures stay apart in a reader that identifies tests by name
    [Test]
    procedure OnTestingEnds_Names_Test_Cases_By_Full_Name_When_Asked;
  end;

  [TestFixture]
  TDUnitX_LoggerTextTests = class
  public
    [Test]
    procedure Issue_List_Keeps_Names_With_Equals_And_Empty_Messages;
  end;

implementation

uses
  System.Rtti,
  System.SysUtils,
  System.Generics.Collections,
  System.TimeSpan,
  System.DateUtils,
  Delphi.Mocks,
  DUnitX.Generics,
  DUnitX.FixtureResult,
  DUnitX.InternalInterfaces,
  DUnitX.Loggers.Text,
  DUnitX.RunResults;

const
  CRLF              = #13#10;

  { TDUnitX_LoggerXMLNUnit }

  {
  procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Fills_The_End_Of_The_Stream_With_Testing_Result_Info;
  var
    logger : ITestLogger;
    mockStream : TStringStream;
    mockResults : TMock<ITestResults>;

    sExpectedEnding : string;

    TempStartTime: TDateTime;
    TempFinishTime: TDateTime;
    StartTimeStr: string;
    FinishTimeStr: string;

  begin
    mockStream := TStringStream.Create('', TEncoding.UTF8);

    mockResults := TMock<ITestResults>.Create;
    mockResults.Setup.WillReturn(6).When.Count;
    mockResults.Setup.WillReturn(3).When.FailureCount;
    mockResults.Setup.WillReturn(1).When.ErrorCount;
    mockResults.Setup.WillReturn(50).When.SuccessRate;
      mockResults.Setup.WillReturn(3).When.IgnoredCount;

    TempStartTime := EncodeDateTime(2000, 2, 1, 11, 32, 50, 0);
    TempFinishTime := EncodeDateTime(2000, 2, 28, 12, 34, 56, 0);
    StartTimeStr := DateTimeToStr(TempStartTime);
    FinishTimeStr := DateTimeToSTr(TempFinishTime);

    mockResults.Setup.WillReturn(TempStartTime).When.StartTime;
    mockResults.Setup.WillReturn(TempFinishTime).When.FinishTime;
    mockResults.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(80129120))).When.TestDuration;

    logger := TDUnitXXMLNUnitLogger.Create(mockStream);
    logger.OnTestingEnds(mockResults);

    sExpectedEnding :=  '<statistics>' + CRLF +
                    Format('<stat name="tests" value="%d" />', [6]) + CRLF +
                    Format('<stat name="failures" value="%d" />', [3]) + CRLF +
                    Format('<stat name="errors" value="%d" />', [1]) + CRLF +
                    Format('<stat name="ignored" value="%d" />', [3]) + CRLF +
                    Format('<stat name="success-rate" value="%d%%" />', [50]) + CRLF +
                    Format('<stat name="started-at" value="%s" />', [StartTimeStr]) + CRLF +
                    Format('<stat name="finished-at" value="%s" />', [FinishTimeStr]) + CRLF +
                    Format('<stat name="runtime" value="%1.3f"/>', [80129.120]) + CRLF +
                    '</statistics>' + CRLF +
                '</test-results>';

    Assert.AreEqual<string>(mockStream.DataString, sExpectedEnding);
  end;
   }
procedure TDUnitX_LoggerXMLNUnitTests.OnTestingStarts_Fills_The_Start_Of_The_Stream_With_Header_Info;
var
  sUnicodePreamble : string;
  logger : ITestLogger;
  mockStream : TStringStream;
  sOnTestingStartsText : string;
  sHeader : string;
  sResults : string;
  sAppName : string;
  sExpectedResults : string;
  sExpectedAppName : string;
  iPrevLastChar : Integer;
const
  EXPECTED_HEADER   = '<?xml version="1.0" encoding="UTF-8" standalone="yes" ?>';
  EXPECTED_RESULTS_FORMAT_STR = '<test-results total="%d" notrun="%d" date="%s" time="%s" >';
  EXPECTED_APP_NAME_FORMAT_STR = '<application name="%s" />';
begin
  //TODO: Break this unit tests into three separate specific tests for each of the header sections.
  mockStream := TStringStream.Create('', TEncoding.UTF8);
  logger := TDUnitXXMLNUnitLogger.Create(mockStream);
  logger.OnTestingStarts(0, 40, 30);

  sOnTestingStartsText := mockStream.DataString;

  //Expected results
  //TODO: Fix this dangerous tests around "NOW"
  sExpectedResults := Format(EXPECTED_RESULTS_FORMAT_STR,
    [40, 40 - 30, DateToStr(Now), TimeToStr(Now)]);

  sExpectedAppName := Format(EXPECTED_APP_NAME_FORMAT_STR,
    [ExtractFileName(ParamStr(0))]);

  iPrevLastChar := 0;
  //Check the preamble
  sUnicodePreamble := TEncoding.UTF8.GetString(TEncoding.UTF8.GetPreamble);

  Assert.AreEqual(Copy(sOnTestingStartsText, iPrevLastChar, Length(sUnicodePreamble)), sUnicodePreamble);
  iPrevLastChar := iPrevLastChar + Length(sUnicodePreamble);

  //Check the header
  sHeader := Copy(sOnTestingStartsText, Succ(iPrevLastChar), Length(EXPECTED_HEADER));
  iPrevLastChar := iPrevLastChar + Length(EXPECTED_HEADER);

  sResults := Copy(sOnTestingStartsText, Succ(iPrevLastChar), Length(sExpectedResults));
  iPrevLastChar := iPrevLastChar + Length(sExpectedResults);

  sAppName := Copy(sOnTestingStartsText, Succ(iPrevLastChar), Length(sExpectedAppName));

  Assert.AreEqual(sHeader, EXPECTED_HEADER);

  Assert.AreEqual(sResults, sExpectedResults);

  Assert.AreEqual(sAppName, sExpectedAppName);
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Writes_The_Assembly_Time_As_A_Duration;
var
  logger : ITestLogger;
  stream : TStringStream;
  categories : TList<string>;
  sTime : string;
  mockFixture : TMock<ITestFixtureInfo>;
  mockTest : TMock<ITestInfo>;
  mockResult : TMock<ITestResult>;
  runResults : TDUnitXRunResults;
  runResultsIntf : IRunResults;
  context : ITestExecuteContext;
  fixtureResult : IFixtureResult;
  xml : string;
  invariant : TFormatSettings;
begin
  categories := TList<string>.Create;
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    mockFixture := TMock<ITestFixtureInfo>.Create;
    mockFixture.Setup.WillReturn('AFixture').When.Name;
    mockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
    mockFixture.Setup.WillReturn('My.Namespace.AFixture').When.FullName;
    mockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
    mockFixture.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;

    mockTest := TMock<ITestInfo>.Create;
    mockTest.Setup.WillReturn('ATest').When.Name;
    mockTest.Setup.WillReturn('My.Namespace.AFixture.ATest').When.FullName;
    mockTest.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;
    mockTest.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;

    mockResult := TMock<ITestResult>.Create;
    mockResult.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.Failure)).When.ResultType;
    mockResult.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
    mockResult.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
    mockResult.Setup.WillReturn('result message').When.Message;
    mockResult.Setup.WillReturn('result stack').When.StackTrace;

    runResults := TDUnitXRunResults.Create;
    runResultsIntf := runResults;
    context := runResults;
    fixtureResult := TDUnitXFixtureResult.Create(nil, mockFixture.Instance);
    context.RecordFixture(fixtureResult);
    context.RecordResult(fixtureResult, mockResult.Instance);
    context.RollupResults;

    logger := TDUnitXXMLNUnitLogger.Create(stream);
    logger.OnTestingEnds(runResultsIntf);
    xml := stream.DataString;

    xml := Copy(xml, Pos('<test-suite type="Assembly"', xml), MaxInt);
    Assert.IsTrue(xml <> '', stream.DataString);
    sTime := Copy(xml, Pos('time="', xml) + Length('time="'), MaxInt);
    sTime := Copy(sTime, 1, Pos('"', sTime) - 1);
    invariant := TFormatSettings.Create;
    invariant.DecimalSeparator := '.';
    Assert.AreEqual(Format('%.3f', [runResultsIntf.Duration.TotalSeconds], invariant), sTime);
  finally
    logger := nil;
    stream.Free;
    categories.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestWarning_Adds_Warnings_To_Be_Written_Out_On_Next_Error;
var
  logger : ITestLogger;
  mockStream : TStringStream;
  mockWarning : TMock<ITestResult>;
  mockFixture : TMock<ITestFixtureInfo>;
  mockTest : TMock<ITestInfo>;
  mockError : TMock<ITestError>;

  sExceptedWarning : string;
  iPositionOfWarning : Integer;
begin
  //Mocks
  mockStream := TStringStream.Create('', TEncoding.UTF8);
  mockWarning := TMock<ITestResult>.Create;
  mockFixture := TMock<ITestFixtureInfo>.Create;
  mockTest := TMock<ITestInfo>.Create;
  mockError := TMock<ITestError>.Create;

  //System under test
  logger := TDUnitXXMLNUnitLogger.Create(mockStream);

  //Setup
  //TODO: Would be nice in Delphi.Mocks to have a auto mock of interface and object properties.
  mockFixture.Setup.WillReturn('WarningFixture').When.Name;
  mockTest.Setup.WillReturn('WarningTest').When.Name;
  mockTest.Setup.WillReturn('WarningTest').When.FullName;
  mockTest.Setup.WillReturn(True).When.Active;
  mockWarning.Setup.WillReturn('!!WarningMessage!!').When.Message;
  mockWarning.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
  mockError.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
  mockError.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
  mockError.Setup.WillReturn(Exception).When.ExceptionClass;
  mockError.Setup.WillReturn('').When.ExceptionLocationInfo;
  mockError.Setup.WillReturn('').When.ExceptionMessage;

  sExceptedWarning := Format('WARNING: %s: %s', [mockTest.Instance.Name, mockWarning.Instance.Message]);

  //Call
  logger.OnTestError(0, mockError);

  //Verify
  iPositionOfWarning := Pos(sExceptedWarning, mockStream.DataString);
  Assert.IsTrue(iPositionOfWarning > 0);
  Assert.AreEqual(Copy(mockStream.DataString, iPositionOfWarning, Length(sExceptedWarning)), sExceptedWarning);
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestWarning_Adds_Warnings_To_Be_Written_Out_On_Next_Success;
var
  logger : ITestLogger;
  mockStream : TStringStream;
  mockWarning : TMock<ITestResult>;
  mockTest : TMock<ITestInfo>;
  mockSuccess : TMock<ITestError>;

  sExceptedWarning : string;
  iPositionOfWarning : Integer;
begin
  //Mocks
  mockStream := TStringStream.Create('', TEncoding.UTF8);
  mockWarning := TMock<ITestResult>.Create;
  mockTest := TMock<ITestInfo>.Create;
  mockSuccess := TMock<ITestError>.Create;

  //System under test
  logger := TDUnitXXMLNUnitLogger.Create(mockStream);

  //Setup
  mockTest.Setup.WillReturn('SuccessfulTest').When.Name;
  mockWarning.Setup.WillReturn('Warning').When.Message;

  //TODO: Would be nice in Delphi.Mocks to have a auto mock of interface and object properties.
  mockWarning.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;

  sExceptedWarning := Format('WARNING: %s: %s', [mockTest.Instance.Name, mockWarning.Instance.Message]);

  //Call
  logger.OnTestSuccess(0, mockSuccess);

  //Verify
  iPositionOfWarning := Pos(sExceptedWarning, mockStream.DataString);
  Assert.IsTrue(iPositionOfWarning > 0);
  Assert.AreEqual(Copy(mockStream.DataString, iPositionOfWarning, Length(sExceptedWarning)), sExceptedWarning);
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Escapes_Category_Names;
var
  logger : ITestLogger;
  stream : TStringStream;
  categories : TList<string>;
  testCategories : TList<string>;
  mockFixture : TMock<ITestFixtureInfo>;
  mockTest : TMock<ITestInfo>;
  mockResult : TMock<ITestResult>;
  runResults : TDUnitXRunResults;
  runResultsIntf : IRunResults;
  context : ITestExecuteContext;
  fixtureResult : IFixtureResult;
  xml : string;
begin
  categories := TList<string>.Create;
  testCategories := TList<string>.Create;
  testCategories.Add('Slow & Steady');
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    mockFixture := TMock<ITestFixtureInfo>.Create;
    mockFixture.Setup.WillReturn('AFixture').When.Name;
    mockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
    mockFixture.Setup.WillReturn('My.Namespace.AFixture').When.FullName;
    mockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
    mockFixture.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;

    mockTest := TMock<ITestInfo>.Create;
    mockTest.Setup.WillReturn('ATest').When.Name;
    mockTest.Setup.WillReturn('My.Namespace.AFixture.ATest').When.FullName;
    mockTest.Setup.WillReturn(TValue.From<TList<string>>(testCategories)).When.Categories;
    mockTest.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;

    mockResult := TMock<ITestResult>.Create;
    mockResult.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.Failure)).When.ResultType;
    mockResult.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
    mockResult.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
    mockResult.Setup.WillReturn('result message').When.Message;
    mockResult.Setup.WillReturn('result stack').When.StackTrace;

    runResults := TDUnitXRunResults.Create;
    runResultsIntf := runResults;
    context := runResults;
    fixtureResult := TDUnitXFixtureResult.Create(nil, mockFixture.Instance);
    context.RecordFixture(fixtureResult);
    context.RecordResult(fixtureResult, mockResult.Instance);
    context.RollupResults;

    logger := TDUnitXXMLNUnitLogger.Create(stream);
    logger.OnTestingEnds(runResultsIntf);
    xml := stream.DataString;

    Assert.Contains(xml, '<category name="Slow &amp; Steady" />');
  finally
    logger := nil;
    stream.Free;
    testCategories.Free;
    categories.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Reports_An_Errored_Fixture_As_Failed;
var
  logger : ITestLogger;
  stream : TStringStream;
  categories : TList<string>;
  mockFixture : TMock<ITestFixtureInfo>;
  mockTest : TMock<ITestInfo>;
  mockError : TMock<ITestResult>;
  runResults : TDUnitXRunResults;
  runResultsIntf : IRunResults;
  context : ITestExecuteContext;
  fixtureResult : IFixtureResult;
begin
  categories := TList<string>.Create;
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    mockFixture := TMock<ITestFixtureInfo>.Create;
    mockFixture.Setup.WillReturn('ErroredFixture').When.Name;
    mockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
    mockFixture.Setup.WillReturn('My.Namespace.ErroredFixture').When.FullName;
    mockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
    mockFixture.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;

    mockTest := TMock<ITestInfo>.Create;
    mockTest.Setup.WillReturn('ATest').When.Name;
    mockTest.Setup.WillReturn('My.Namespace.ErroredFixture.ATest').When.FullName;
    mockTest.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;
    mockTest.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;

    mockError := TMock<ITestResult>.Create;
    mockError.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.Error)).When.ResultType;
    mockError.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
    mockError.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
    mockError.Setup.WillReturn('error message').When.Message;
    mockError.Setup.WillReturn('error stack').When.StackTrace;

    runResults := TDUnitXRunResults.Create;
    runResultsIntf := runResults;
    context := runResults;
    fixtureResult := TDUnitXFixtureResult.Create(nil, mockFixture.Instance);
    context.RecordFixture(fixtureResult);
    context.RecordResult(fixtureResult, mockError.Instance);
    context.RollupResults;

    logger := TDUnitXXMLNUnitLogger.Create(stream);
    logger.OnTestingEnds(runResultsIntf);

    Assert.Contains(stream.DataString, 'name="ErroredFixture" executed="True" result="Failure" success="False"');
  finally
    logger := nil;
    stream.Free;
    categories.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Counts_A_Leak_As_A_Failure_In_The_Header;
var
  logger : ITestLogger;
  stream : TStringStream;
  categories : TList<string>;
  mockFixture : TMock<ITestFixtureInfo>;
  mockTest : TMock<ITestInfo>;
  mockResult : TMock<ITestResult>;
  runResults : TDUnitXRunResults;
  runResultsIntf : IRunResults;
  context : ITestExecuteContext;
  fixtureResult : IFixtureResult;
  xml : string;
begin
  categories := TList<string>.Create;
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    mockFixture := TMock<ITestFixtureInfo>.Create;
    mockFixture.Setup.WillReturn('AFixture').When.Name;
    mockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
    mockFixture.Setup.WillReturn('My.Namespace.AFixture').When.FullName;
    mockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
    mockFixture.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;

    mockTest := TMock<ITestInfo>.Create;
    mockTest.Setup.WillReturn('ATest').When.Name;
    mockTest.Setup.WillReturn('My.Namespace.AFixture.ATest').When.FullName;
    mockTest.Setup.WillReturn(TValue.From<TList<string>>(categories)).When.Categories;
    mockTest.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;

    mockResult := TMock<ITestResult>.Create;
    mockResult.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.MemoryLeak)).When.ResultType;
    mockResult.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
    mockResult.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
    mockResult.Setup.WillReturn('result message').When.Message;
    mockResult.Setup.WillReturn('result stack').When.StackTrace;

    runResults := TDUnitXRunResults.Create;
    runResultsIntf := runResults;
    context := runResults;
    fixtureResult := TDUnitXFixtureResult.Create(nil, mockFixture.Instance);
    context.RecordFixture(fixtureResult);
    context.RecordResult(fixtureResult, mockResult.Instance);
    context.RollupResults;

    logger := TDUnitXXMLNUnitLogger.Create(stream);
    logger.OnTestingEnds(runResultsIntf);
    xml := stream.DataString;

    xml := Copy(xml, Pos('<test-results ', xml), MaxInt);
    xml := Copy(xml, 1, Pos('>', xml));
    Assert.Contains(xml, 'errors="0" failures="1"');
  finally
    logger := nil;
    stream.Free;
    categories.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.FileLogger_Accepts_A_Bare_File_Name;
const
  BARE_FILE_NAME = 'dunitx-nunit-bare-file-name-test.xml';
var
  oldDir : string;
begin
  //A file name with no directory part must not make the logger call ForceDirectories('')
  oldDir := GetCurrentDir;
  SetCurrentDir(GetEnvironmentVariable('TEMP'));
  try
    Assert.WillNotRaiseAny(
      procedure
      var
        logger : ITestLogger;
      begin
        logger := TDUnitXXMLNUnitFileLogger.Create(BARE_FILE_NAME);
      end);
    Assert.IsTrue(FileExists(BARE_FILE_NAME), 'The log file was not created in the current directory');
  finally
    DeleteFile(BARE_FILE_NAME);
    SetCurrentDir(oldDir);
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Writes_The_Message_Of_A_Passed_Test;
var
  logger : ITestLogger;
  stream : TStringStream;
  noCategories : TList<string>;
  mockFixture : TMock<ITestFixtureInfo>;
  mockTestA : TMock<ITestInfo>;
  mockTestB : TMock<ITestInfo>;
  mockPassA : TMock<ITestResult>;
  mockPassB : TMock<ITestResult>;
  runResults : TDUnitXRunResults;
  runResultsIntf : IRunResults;
  context : ITestExecuteContext;
  fixtureResult : IFixtureResult;
  xml : string;
  caseA : string;
  caseB : string;
begin
  noCategories := TList<string>.Create;
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    mockFixture := TMock<ITestFixtureInfo>.Create;
    mockFixture.Setup.WillReturn('PassFixture').When.Name;
    mockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
    mockFixture.Setup.WillReturn('My.Namespace.PassFixture').When.FullName;
    mockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
    mockFixture.Setup.WillReturn(TValue.From<TList<string>>(noCategories)).When.Categories;

    mockTestA := TMock<ITestInfo>.Create;
    mockTestA.Setup.WillReturn('PassWithMessage').When.Name;
    mockTestA.Setup.WillReturn('My.Namespace.PassFixture.PassWithMessage').When.FullName;
    mockTestA.Setup.WillReturn(TValue.From<TList<string>>(noCategories)).When.Categories;
    mockTestA.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;
    mockTestB := TMock<ITestInfo>.Create;
    mockTestB.Setup.WillReturn('PassQuietly').When.Name;
    mockTestB.Setup.WillReturn('My.Namespace.PassFixture.PassQuietly').When.FullName;
    mockTestB.Setup.WillReturn(TValue.From<TList<string>>(noCategories)).When.Categories;
    mockTestB.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;

    mockPassA := TMock<ITestResult>.Create;
    mockPassA.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.Pass)).When.ResultType;
    mockPassA.Setup.WillReturn(mockTestA.InstanceAsValue).When.Test;
    mockPassA.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
    mockPassA.Setup.WillReturn('passed with a message').When.Message;
    mockPassA.Setup.WillReturn('').When.StackTrace;
    mockPassB := TMock<ITestResult>.Create;
    mockPassB.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.Pass)).When.ResultType;
    mockPassB.Setup.WillReturn(mockTestB.InstanceAsValue).When.Test;
    mockPassB.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
    mockPassB.Setup.WillReturn('').When.Message;
    mockPassB.Setup.WillReturn('').When.StackTrace;

    runResults := TDUnitXRunResults.Create;
    runResultsIntf := runResults;
    context := runResults;
    fixtureResult := TDUnitXFixtureResult.Create(nil, mockFixture.Instance);
    context.RecordFixture(fixtureResult);
    context.RecordResult(fixtureResult, mockPassA.Instance);
    context.RecordResult(fixtureResult, mockPassB.Instance);
    context.RollupResults;

    logger := TDUnitXXMLNUnitLogger.Create(stream);
    logger.OnTestingEnds(runResultsIntf);
    xml := stream.DataString;

    caseA := Copy(xml, Pos('<test-case name="PassWithMessage"', xml), MaxInt);
    caseA := Copy(caseA, 1, Pos('</test-case>', caseA));
    Assert.Contains(caseA, '<reason>', False, 'the passed test with a message has a reason: ' + caseA);
    Assert.Contains(caseA, 'passed with a message', False, 'its message: ' + caseA);
    //The quiet pass's own element is self-closed, whatever order the results are written in
    caseB := Copy(xml, Pos('<test-case name="PassQuietly"', xml), MaxInt);
    caseB := Copy(caseB, 1, Pos('>', caseB));
    Assert.EndsWith('/>', caseB, False, 'the quiet pass is self-closed: ' + caseB);
  finally
    logger := nil;
    stream.Free;
    noCategories.Free;
  end;
end;

type
  //The mocks of one fixture's test results, kept alive while the logger writes them
  TNUnitTestRun = class
  private
    FCategories : TList<string>;
    FTestCategories : TList<string>;
    FMockFixture : TMock<ITestFixtureInfo>;
    FMockTests : TArray<TMock<ITestInfo>>;
    FMockResults : TArray<TMock<ITestResult>>;
    FRunResults : IRunResults;
    FContext : ITestExecuteContext;
    FFixtureResult : IFixtureResult;
  public
    constructor Create;
    destructor Destroy; override;
    procedure AddResult(const AName : string; const AResultType : TTestResultType; const AMessage : string);
    //The XML the logger writes in the format for the results added
    function WriteXML(const AFormat : TDUnitXNUnitFormat) : string; overload;
    function WriteXML : string; overload;
  end;

constructor TNUnitTestRun.Create;
var
  runResults : TDUnitXRunResults;
begin
  inherited Create;
  FCategories := TList<string>.Create;
  FTestCategories := TList<string>.Create;
  FTestCategories.Add('Slow & Steady');
  FMockFixture := TMock<ITestFixtureInfo>.Create;
  FMockFixture.Setup.WillReturn('AFixture').When.Name;
  FMockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
  FMockFixture.Setup.WillReturn('My.Namespace.AFixture').When.FullName;
  FMockFixture.Setup.WillReturn('').When.Description;
  FMockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
  FMockFixture.Setup.WillReturn(TValue.From<TList<string>>(FCategories)).When.Categories;

  runResults := TDUnitXRunResults.Create;
  FRunResults := runResults;
  FContext := runResults;
  FFixtureResult := TDUnitXFixtureResult.Create(nil, FMockFixture.Instance);
  FContext.RecordFixture(FFixtureResult);
end;

destructor TNUnitTestRun.Destroy;
begin
  FFixtureResult := nil;
  FContext := nil;
  FRunResults := nil;
  FMockResults := nil;
  FMockTests := nil;
  FTestCategories.Free;
  FCategories.Free;
  inherited;
end;

procedure TNUnitTestRun.AddResult(const AName : string; const AResultType : TTestResultType; const AMessage : string);
var
  mockTest : TMock<ITestInfo>;
  mockResult : TMock<ITestResult>;
begin
  mockTest := TMock<ITestInfo>.Create;
  mockTest.Setup.WillReturn(AName).When.Name;
  mockTest.Setup.WillReturn(AName).When.MethodName;
  mockTest.Setup.WillReturn('My.Namespace.AFixture.' + AName).When.FullName;
  if AResultType = TTestResultType.Failure then
    mockTest.Setup.WillReturn(TValue.From<TList<string>>(FTestCategories)).When.Categories
  else
    mockTest.Setup.WillReturn(TValue.From<TList<string>>(FCategories)).When.Categories;
  mockTest.Setup.WillReturn(FMockFixture.InstanceAsValue).When.Fixture;

  mockResult := TMock<ITestResult>.Create;
  mockResult.Setup.WillReturn(TValue.From<TTestResultType>(AResultType)).When.ResultType;
  mockResult.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
  mockResult.Setup.WillReturn(TValue.From<TDateTime>(EncodeDateTime(2026, 12, 11, 8, 9, 9, 0))).When.StartTime;
  mockResult.Setup.WillReturn(TValue.From<TDateTime>(EncodeDateTime(2026, 12, 11, 8, 9, 9, 250))).When.FinishTime;
  mockResult.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(250))).When.Duration;
  mockResult.Setup.WillReturn(AMessage).When.Message;
  mockResult.Setup.WillReturn('stack of ' + AName).When.StackTrace;

  SetLength(FMockTests, Length(FMockTests) + 1);
  FMockTests[High(FMockTests)] := mockTest;
  SetLength(FMockResults, Length(FMockResults) + 1);
  FMockResults[High(FMockResults)] := mockResult;
  FContext.RecordResult(FFixtureResult, mockResult.Instance);
end;

function TNUnitTestRun.WriteXML(const AFormat : TDUnitXNUnitFormat) : string;
var
  logger : ITestLogger;
  stream : TStringStream;
begin
  FContext.RollupResults;
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    logger := TDUnitXXMLNUnitLogger.Create(stream, false, AFormat);
    logger.OnTestingEnds(FRunResults);
    logger := nil;
    Result := stream.DataString;
  finally
    stream.Free;
  end;
end;

function TNUnitTestRun.WriteXML : string;
var
  logger : ITestLogger;
  stream : TStringStream;
begin
  FContext.RollupResults;
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    logger := TDUnitXXMLNUnitLogger.Create(stream);
    logger.OnTestingEnds(FRunResults);
    logger := nil;
    Result := stream.DataString;
  finally
    stream.Free;
  end;
end;

//The start tag of the element whose start begins with AStartOfTag
function StartTagOf(const AXml : string; const AStartOfTag : string) : string;
begin
  Result := Copy(AXml, Pos(AStartOfTag, AXml), MaxInt);
  Result := Copy(Result, 1, Pos('>', Result));
end;

procedure TDUnitX_LoggerXMLNUnitTests.Default_Format_Is_NUnit2;
var
  run : TNUnitTestRun;
  stream : TStringStream;
  logger : TDUnitXXMLNUnitLogger;
  xml : string;
begin
  stream := TStringStream.Create('', TEncoding.UTF8);
  logger := TDUnitXXMLNUnitLogger.Create(stream);
  try
    Assert.AreEqual(Ord(TDUnitXNUnitFormat.NUnit2), Ord(logger.NUnitFormat));
  finally
    logger.Free;
    stream.Free;
  end;

  run := TNUnitTestRun.Create;
  try
    run.AddResult('APass', TTestResultType.Pass, '');
    xml := run.WriteXML;
    Assert.Contains(xml, '<test-results ');
    Assert.DoesNotContain(xml, '<test-run ');
  finally
    run.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.NUnit3_Writes_A_Test_Run_With_Counts;
var
  run : TNUnitTestRun;
  xml : string;
  tag : string;
begin
  run := TNUnitTestRun.Create;
  try
    run.AddResult('APass', TTestResultType.Pass, '');
    run.AddResult('AFailure', TTestResultType.Failure, 'failure message');
    run.AddResult('AnError', TTestResultType.Error, 'error message');
    run.AddResult('AnIgnored', TTestResultType.Ignored, 'ignored reason');
    run.AddResult('ALeak', TTestResultType.MemoryLeak, 'leak message');
    xml := run.WriteXML(TDUnitXNUnitFormat.NUnit3);

    Assert.DoesNotContain(xml, '<test-results ');
    tag := StartTagOf(xml, '<test-run ');
    Assert.Contains(tag, 'testcasecount="5" result="Failed"', False, tag);
    Assert.Contains(tag, 'total="5" passed="1" failed="3" warnings="0" inconclusive="0" skipped="1"', False, tag);
    Assert.Contains(xml, '</test-run>');

    tag := StartTagOf(xml, '<test-suite type="Assembly"');
    Assert.Contains(tag, 'result="Failed" site="Child"', False, tag);

    tag := StartTagOf(xml, '<test-suite type="TestFixture"');
    Assert.Contains(tag, 'name="AFixture" fullname="My.Namespace.AFixture" classname="My.Namespace.AFixture"', False, tag);
    Assert.Contains(tag, 'testcasecount="5" result="Failed" site="Child"', False, tag);
  finally
    run.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.NUnit3_Writes_The_Results_Of_The_Test_Cases;
var
  run : TNUnitTestRun;
  xml : string;
  testCase : string;
begin
  run := TNUnitTestRun.Create;
  try
    run.AddResult('APass', TTestResultType.Pass, '');
    run.AddResult('APassWithMessage', TTestResultType.Pass, 'passed with a message');
    run.AddResult('AFailure', TTestResultType.Failure, 'failure message');
    run.AddResult('AnError', TTestResultType.Error, 'error message');
    run.AddResult('AnIgnored', TTestResultType.Ignored, 'ignored reason');
    xml := run.WriteXML(TDUnitXNUnitFormat.NUnit3);

    testCase := StartTagOf(xml, '<test-case id="0-1002" name="APass"');
    Assert.Contains(testCase, 'fullname="My.Namespace.AFixture.APass" methodname="APass" classname="My.Namespace.AFixture"', False, testCase);
    Assert.Contains(testCase, 'runstate="Runnable" result="Passed"', False, testCase);
    Assert.EndsWith('/>', testCase, False, 'a quiet pass is self-closed: ' + testCase);

    testCase := Copy(xml, Pos('name="APassWithMessage"', xml), MaxInt);
    testCase := Copy(testCase, 1, Pos('</test-case>', testCase));
    Assert.Contains(testCase, '<reason>', False, testCase);
    Assert.Contains(testCase, '<message><![CDATA[passed with a message]]></message>', False, testCase);

    testCase := Copy(xml, Pos('name="AFailure"', xml), MaxInt);
    testCase := Copy(testCase, 1, Pos('</test-case>', testCase));
    Assert.Contains(testCase, 'result="Failed" start-time=', False, testCase);
    Assert.Contains(testCase, '<property name="Category" value="Slow &amp; Steady" />', False, testCase);
    Assert.Contains(testCase, '<failure>', False, testCase);
    Assert.Contains(testCase, '<message><![CDATA[failure message]]></message>', False, testCase);
    Assert.Contains(testCase, '<stack-trace><![CDATA[stack of AFailure]]></stack-trace>', False, testCase);
    Assert.Contains(testCase, 'duration="0.250000"', False, testCase);

    testCase := StartTagOf(xml, '<test-case id="0-1005" name="AnError"');
    Assert.Contains(testCase, 'result="Failed" label="Error"', False, testCase);

    testCase := Copy(xml, Pos('name="AnIgnored"', xml), MaxInt);
    testCase := Copy(testCase, 1, Pos('</test-case>', testCase));
    Assert.Contains(testCase, 'runstate="Ignored" result="Skipped" label="Ignored"', False, testCase);
    Assert.Contains(testCase, '<message><![CDATA[ignored reason]]></message>', False, testCase);
  finally
    run.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.NUnit3_Writes_A_Passing_Run_As_Passed;
var
  run : TNUnitTestRun;
  xml : string;
  tag : string;
begin
  run := TNUnitTestRun.Create;
  try
    run.AddResult('APass', TTestResultType.Pass, '');
    run.AddResult('AnIgnored', TTestResultType.Ignored, '');
    xml := run.WriteXML(TDUnitXNUnitFormat.NUnit3);

    tag := StartTagOf(xml, '<test-run ');
    Assert.Contains(tag, 'result="Passed"', False, tag);
    Assert.DoesNotContain(tag, 'site=', False, tag);
    Assert.DoesNotContain(xml, '<failure>', False, xml);
    //An ignored test without a reason has nothing to write inside its test-case
    tag := StartTagOf(xml, '<test-case id="0-1003" name="AnIgnored"');
    Assert.EndsWith('/>', tag, False, tag);
  finally
    run.Free;
  end;
end;

procedure TDUnitX_LoggerXMLNUnitTests.Reduce_Keeps_The_Full_Namespace_Across_Two_Levels;

  function MockFixture(const ANameSpace : string; const AName : string) : TMock<ITestFixtureInfo>;
  begin
    Result := TMock<ITestFixtureInfo>.Create;
    Result.Setup.WillReturn(ANameSpace).When.NameSpace;
    Result.Setup.WillReturn(AName).When.Name;
    Result.Setup.WillReturn(TValue.From<TClass>(TObject)).When.TestClass;
  end;

var
  infoA, infoB, infoC, infoD, infoE, infoF : TMock<ITestFixtureInfo>;
  resA, resB, resC, resD : IFixtureResult;
  reduced : IFixtureResult;
begin
  //A > B > C > D, where D holds two fixtures: B and C have one child each and no tests, so both collapse into D
  infoA := MockFixture('A', 'A');
  infoB := MockFixture('A', 'B');
  infoC := MockFixture('A.B', 'C');
  infoD := MockFixture('A.B.C', 'D');
  infoE := MockFixture('A.B.C.D', 'E');
  infoF := MockFixture('A.B.C.D', 'F');

  resA := TDUnitXFixtureResult.Create(nil, infoA.Instance);
  resB := TDUnitXFixtureResult.Create(resA, infoB.Instance);
  resC := TDUnitXFixtureResult.Create(resB, infoC.Instance);
  resD := TDUnitXFixtureResult.Create(resC, infoD.Instance);
  TDUnitXFixtureResult.Create(resD, infoE.Instance);
  TDUnitXFixtureResult.Create(resD, infoF.Instance);

  resA.Reduce;

  Assert.AreEqual(1, resA.ChildCount, 'A keeps one child');
  reduced := resA.Children[0];
  Assert.AreEqual('D', reduced.Name, 'B and C collapse into D');
  Assert.AreEqual('A.B.C', reduced.Namespace, 'the collapsed node keeps every level of its namespace');
  Assert.AreEqual(2, reduced.ChildCount, 'D''s two fixtures stay below it');
end;

procedure TDUnitX_LoggerXMLNUnitTests.OnTestingEnds_Names_Test_Cases_By_Full_Name_When_Asked;

  function WriteXML(const AFullTestNames : boolean) : string;
  var
    logger : TDUnitXXMLNUnitLogger;
    loggerIntf : ITestLogger;
    stream : TStringStream;
    noCategories : TList<string>;
    mockFixture : TMock<ITestFixtureInfo>;
    mockTest : TMock<ITestInfo>;
    mockPass : TMock<ITestResult>;
    runResults : TDUnitXRunResults;
    runResultsIntf : IRunResults;
    context : ITestExecuteContext;
    fixtureResult : IFixtureResult;
  begin
    noCategories := TList<string>.Create;
    stream := TStringStream.Create('', TEncoding.UTF8);
    try
      mockFixture := TMock<ITestFixtureInfo>.Create;
      mockFixture.Setup.WillReturn('NameFixture').When.Name;
      mockFixture.Setup.WillReturn('My.Namespace').When.NameSpace;
      mockFixture.Setup.WillReturn('My.Namespace.NameFixture').When.FullName;
      mockFixture.Setup.WillReturn(TValue.From<TClass>(TStringList)).When.TestClass;
      mockFixture.Setup.WillReturn(TValue.From<TList<string>>(noCategories)).When.Categories;

      mockTest := TMock<ITestInfo>.Create;
      mockTest.Setup.WillReturn('SameName').When.Name;
      mockTest.Setup.WillReturn('My.Namespace.NameFixture.SameName').When.FullName;
      mockTest.Setup.WillReturn(TValue.From<TList<string>>(noCategories)).When.Categories;
      mockTest.Setup.WillReturn(mockFixture.InstanceAsValue).When.Fixture;

      mockPass := TMock<ITestResult>.Create;
      mockPass.Setup.WillReturn(TValue.From<TTestResultType>(TTestResultType.Pass)).When.ResultType;
      mockPass.Setup.WillReturn(mockTest.InstanceAsValue).When.Test;
      mockPass.Setup.WillReturn(TValue.From<TTimeSpan>(TTimeSpan.FromMilliseconds(0))).When.Duration;
      mockPass.Setup.WillReturn('').When.Message;
      mockPass.Setup.WillReturn('').When.StackTrace;

      runResults := TDUnitXRunResults.Create;
      runResultsIntf := runResults;
      context := runResults;
      fixtureResult := TDUnitXFixtureResult.Create(nil, mockFixture.Instance);
      context.RecordFixture(fixtureResult);
      context.RecordResult(fixtureResult, mockPass.Instance);
      context.RollupResults;

      logger := TDUnitXXMLNUnitLogger.Create(stream);
      loggerIntf := logger;
      logger.FullTestNames := AFullTestNames;
      loggerIntf.OnTestingEnds(runResultsIntf);
      result := stream.DataString;
    finally
      loggerIntf := nil;
      stream.Free;
      noCategories.Free;
    end;
  end;

var
  xml : string;
begin
  xml := WriteXML(false);
  Assert.Contains(xml, '<test-case name="SameName"', False, 'by default, the test''s name: ' + xml);

  xml := WriteXML(true);
  Assert.Contains(xml, '<test-case name="My.Namespace.NameFixture.SameName"', False, 'with FullTestNames, its full name: ' + xml);
end;

procedure TDUnitX_LoggerTextTests.Issue_List_Keeps_Names_With_Equals_And_Empty_Messages;
var
  logger : ITestLogger;
  stream : TStringStream;
  mockTestA : TMock<ITestInfo>;
  mockTestB : TMock<ITestInfo>;
  mockFailure : TMock<ITestError>;
  mockIgnored : TMock<ITestResult>;
  runResults : IRunResults;
  text : string;
begin
  stream := TStringStream.Create('', TEncoding.UTF8);
  try
    mockTestA := TMock<ITestInfo>.Create;
    mockTestA.Setup.WillReturn('Fixture.Test(a=b)').When.FullName;
    mockTestB := TMock<ITestInfo>.Create;
    mockTestB.Setup.WillReturn('Fixture.Other').When.FullName;

    mockFailure := TMock<ITestError>.Create;
    mockFailure.Setup.WillReturn(mockTestA.InstanceAsValue).When.Test;
    mockFailure.Setup.WillReturn('x=y').When.Message;
    mockIgnored := TMock<ITestResult>.Create;
    mockIgnored.Setup.WillReturn(mockTestB.InstanceAsValue).When.Test;
    mockIgnored.Setup.WillReturn('').When.Message;

    runResults := TDUnitXRunResults.Create;
    logger := TDunitXTextLogger.Create(stream);
    logger.OnTestFailure(0, mockFailure.Instance);
    logger.OnTestIgnored(0, mockIgnored.Instance);
    logger.OnTestingEnds(runResults);
    text := stream.DataString;

    Assert.Contains(text, '1 Fixture.Test(a=b)', False, 'a test name containing = was split');
    Assert.Contains(text, 'x=y', False, 'the message was lost');
    Assert.Contains(text, '2 Fixture.Other', False, 'an issue with an empty message was dropped');
  finally
    logger := nil;
    stream.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TDUnitX_LoggerXMLNUnitTests);
  TDUnitX.RegisterTestFixture(TDUnitX_LoggerTextTests);
end.

