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
{***************************************************************************}

unit DUnitX.Loggers.XML.NUnit;

interface

{$I DUnitX.inc}

uses
  System.Classes,
  System.SysUtils,
  System.Generics.Collections,
  DUnitX.TestFramework,
  DUnitX.Loggers.Null;

type
{$SCOPEDENUMS ON}
  //The NUnit result file format the logger writes
  TDUnitXNUnitFormat = (
    NUnit2, //NUnit 2.x: a <test-results> root, the format the logger has always written
    NUnit3  //NUnit 3.x: a <test-run> root
  );

  TDUnitXXMLNUnitLogger = class(TDUnitXNullLogger)
  private
    FOutputStream : TStream;
    FOwnsStream : boolean;
    FIndent : integer;
    FFormatSettings : TFormatSettings;
    FNUnitFormat : TDUnitXNUnitFormat;
    FNUnit3NextId : integer;
    FFullTestNames : boolean;
  protected
    procedure Indent;
    procedure Outdent;
    procedure WriteXMLLine(const value : string);

    procedure OnTestingEnds(const RunResults : IRunResults); override;

    { NUnit 2.x }
    procedure WriteNUnit2Results(const RunResults : IRunResults);
    procedure WriteCategoryNodes(const ACategoryList : TList<string>);
    //A <reason> element holding the message, one level deeper than the test-case, as NUnit 2.x writes one for an
    //ignored test and for a passed test with a message; the caller writes the closing tag
    procedure WriteReason(const AMessage : string);
    procedure WriteFixtureResult(const fixtureResult : IFixtureResult);
    procedure WriteTestResult(const testResult : ITestResult);

    { NUnit 3.x }
    procedure WriteNUnit3Results(const RunResults : IRunResults);
    procedure WriteNUnit3FixtureResult(const fixtureResult : IFixtureResult);
    procedure WriteNUnit3TestResult(const testResult : ITestResult; const AClassName : string);
    //A <properties> element with a Category property for each category, and the description if there is one
    procedure WriteNUnit3Properties(const ACategoryList : TList<string>; const ADescription : string = '');
    //An element holding the text in a CDATA section, as <message>, <stack-trace> and <command-line> are written
    procedure WriteNUnit3CDataElement(const AElement : string; const AText : string);
    procedure WriteNUnit3Reason(const AMessage : string);
    procedure WriteNUnit3Failure(const AMessage : string; const AStackTrace : string);
    //The failure or reason NUnit 3.x writes on a suite whose children failed or had warnings
    procedure WriteNUnit3SuiteMessage(const ASuiteResult : string);
    function NextNUnit3Id : string;

    function Format(const Format : string; const Args : array of const) : string;
  public
    constructor Create(const AOutputStream : TStream; const AOwnsStream : boolean = false;
      const ANUnitFormat : TDUnitXNUnitFormat = TDUnitXNUnitFormat.NUnit2);
    destructor Destroy; override;

    property NUnitFormat : TDUnitXNUnitFormat read FNUnitFormat;
    //NUnit 2.x: each test-case is named by the test's full name (namespace, fixture and test) instead of the test's
    //name alone, so that a report reader that identifies tests by name tells apart same-named tests of different
    //fixtures.  NUnit 3.x always writes both, as name and fullname.  Defaults to TDUnitX.Options.XMLFullTestNames
    //(--xmlfulltestnames)
    property FullTestNames : boolean read FFullTestNames write FFullTestNames;
  end;

  TDUnitXXMLNUnitFileLogger = class(TDUnitXXMLNUnitLogger)
  public
    constructor Create(const AFilename : string = ''; const ANUnitFormat : TDUnitXNUnitFormat = TDUnitXNUnitFormat.NUnit2);
  end;

implementation

uses
  DUnitX.Utils.XML,
  System.DateUtils,
  System.StrUtils,
  System.TypInfo;

type
  //The test-case counts NUnit 3.x writes on a test-run and on each test-suite
  TNUnit3Counts = record
    Total : integer;
    Passed : integer;
    Failed : integer;
    Warnings : integer;
    Skipped : integer;
  end;

const
  NUNIT3_CHILD_FAILED_MESSAGE = 'One or more child tests had errors';
  NUNIT3_CHILD_WARNING_MESSAGE = 'One or more child tests had warnings';

procedure AddNUnit3Count(var ACounts : TNUnit3Counts; const AResultType : TTestResultType);
begin
  Inc(ACounts.Total);
  case AResultType of
    TTestResultType.Pass : Inc(ACounts.Passed);
    TTestResultType.Ignored : Inc(ACounts.Skipped);
    TTestResultType.Warning : Inc(ACounts.Warnings);
  else
    //Failure, Error and MemoryLeak are all failed tests to NUnit
    Inc(ACounts.Failed);
  end;
end;

//The counts of the fixture's own tests and of all its child fixtures' tests
procedure CountNUnit3Results(const AFixtureResult : IFixtureResult; var ACounts : TNUnit3Counts);
var
  testResult : ITestResult;
  child : IFixtureResult;
begin
  for testResult in AFixtureResult.TestResults do
    AddNUnit3Count(ACounts, testResult.ResultType);
  for child in AFixtureResult.Children do
    CountNUnit3Results(child, ACounts);
end;

function NUnit3SuiteResult(const ACounts : TNUnit3Counts) : string;
begin
  if ACounts.Failed > 0 then
    Result := 'Failed'
  else if ACounts.Warnings > 0 then
    Result := 'Warning'
  else if (ACounts.Total > 0) and (ACounts.Skipped = ACounts.Total) then
    Result := 'Skipped'
  else
    Result := 'Passed';
end;

function NUnit3CountAttributes(const ACounts : TNUnit3Counts) : string;
begin
  Result := System.SysUtils.Format('total="%d" passed="%d" failed="%d" warnings="%d" inconclusive="0" skipped="%d" asserts="0"',
    [ACounts.Total, ACounts.Passed, ACounts.Failed, ACounts.Warnings, ACounts.Skipped]);
end;

//NUnit 3.x writes its times in UTC, as ISO 8601
function NUnit3DateTime(const ADateTime : TDateTime) : string;
begin
  Result := FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss"."zzz"Z"', TTimeZone.Local.ToUniversalTime(ADateTime));
end;

//The start-time and end-time attributes, or none when the times were never recorded
function NUnit3TimeAttributes(const AStartTime : TDateTime; const AFinishTime : TDateTime) : string;
begin
  if (AStartTime = 0) or (AFinishTime = 0) then
    Result := ''
  else
    Result := System.SysUtils.Format('start-time="%s" end-time="%s" ', [NUnit3DateTime(AStartTime), NUnit3DateTime(AFinishTime)]);
end;

//A top level fixture's namespace is its own name, as TDUnitXTestFixture.GetFullName treats it
function JoinedFullName(const ANamespace : string; const AName : string) : string;
begin
  if (ANamespace = '') or (ANamespace = AName) then
    Result := AName
  else
    Result := ANamespace + '.' + AName;
end;

{ TDUnitXXMLNUnitLogger }

constructor TDUnitXXMLNUnitLogger.Create(const AOutputStream : TStream; const AOwnsStream : boolean = false;
  const ANUnitFormat : TDUnitXNUnitFormat = TDUnitXNUnitFormat.NUnit2);
var
  preamble : TBytes;
begin
  inherited Create;
  FFormatSettings := TFormatSettings.Create;
  FFormatSettings.ThousandSeparator := ',';
  FFormatSettings.DecimalSeparator := '.';
  FFullTestNames := TDUnitX.Options.XMLFullTestNames;
  FOutputStream := AOutputStream;
  FOwnsStream := AOwnsStream;
  FNUnitFormat := ANUnitFormat;

  Preamble := TEncoding.UTF8.GetPreamble;
  FOutputStream.WriteBuffer(preamble[0], Length(preamble));

end;

destructor TDUnitXXMLNUnitLogger.Destroy;
begin
  if FOwnsStream then
    FOutputStream.Free;
  inherited;
end;

function TDUnitXXMLNUnitLogger.Format(const Format : string; const Args : array of const) : string;
begin
  Result := System.SysUtils.Format(Format, Args, FFormatSettings);
end;

procedure TDUnitXXMLNUnitLogger.Indent;
begin
  Inc(FIndent, 2);
end;

procedure TDUnitXXMLNUnitLogger.OnTestingEnds(const RunResults : IRunResults);

  procedure LogFixture(const fixture : IFixtureResult; level : integer);
  var
    child : IFixtureResult;
    sLevel : string;
  begin
    sLevel := StringOfChar(' ', level * 2);
    System.WriteLn(sLevel + fixture.Fixture.NameSpace + ':' + fixture.Fixture.Name + Format(' [Tests: %d] [Children: %d] [Passed : %d]', [fixture.ResultCount,
      fixture.ChildCount, fixture.PassCount]));

    Inc(level);
    for child in fixture.Children do
    begin
      LogFixture(child, level);
    end;

  end;

var
  fixtureRes : IFixtureResult;
begin

  { first things first, rollup the namespaces.
    So, where parent fixtures have no tests, or only one child fixture, combine into a single fixture.
    }
  for fixtureRes in RunResults.FixtureResults do
  begin
    fixtureRes.Reduce;
    //    LogFixture(fixtureRes,0);
  end;

  case FNUnitFormat of
    TDUnitXNUnitFormat.NUnit3 : WriteNUnit3Results(RunResults);
  else
    WriteNUnit2Results(RunResults);
  end;
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit2Results(const RunResults : IRunResults);
var
  fixtureRes : IFixtureResult;
  sExeName : string;
  sResult : string;
  sTime : string;
  sDate : string;
  totalTests : integer;
begin
  //NUnit reports the total without the Ignored.
  totalTests := RunResults.TestCount - RunResults.IgnoredCount;

  sExeName := ParamStr(0);
  FIndent := 0;
  sTime := FormatDateTime('hh":"nn":"ss', RunResults.StartTime);
  sDate := FormatDateTime('yyyy-MM-dd', RunResults.StartTime);

  WriteXMLLine('<?xml version="1.0" encoding="UTF-8" standalone="yes" ?>');
  WriteXMLLine(Format('<test-results name="%s" total="%d" errors="%d" failures="%d" ignored="%d" inconclusive="0" not-run="%d" skipped="0" invalid="0" date="%s" time="%s">',
      [EscapeForXML(sExeName), totalTests, RunResults.ErrorCount, RunResults.FailureCount + RunResults.MemoryLeakCount, RunResults.IgnoredCount, RunResults.IgnoredCount, sDate, sTime]));
  //A leaked test is written as result="Failure", so it is counted as one.
  sExeName := ExtractFileName(sExeName);

  if RunResults.AllPassed then
    sResult := 'Success'
  else
    sResult := 'Failure';

  Indent;
  //TODO: Populate these properly.
//  WriteXMLLine('<environment nunit-version="DUnitX" clr-version="2.0.0.0" os-version="6.1.0.0" platform="Windows" cwd="" machine-name="" user="" user-domain=""  />');
  WriteXMLLine('<culture-info current-culture="en" current-uiculture="en" />');
  WriteXMLLine(Format('<test-suite type="Assembly" name="%s" executed="true" result="%s" success="%s" time="%s" asserts="0">', [EscapeForXML(sExeName), sResult,
    BoolToStr(RunResults.AllPassed, true), Format('%.3f', [RunResults.Duration.TotalSeconds])]));
  Indent;
  WriteXMLLine('<results>');

  Indent;
  for fixtureRes in RunResults.FixtureResults do
    WriteFixtureResult(fixtureRes);
  Outdent;
  WriteXMLLine('</results>');
  Outdent;
  WriteXMLLine('</test-suite>');
  Outdent;
  WriteXMLLine('</test-results>');

end;

procedure TDUnitXXMLNUnitLogger.Outdent;
begin
  Dec(FIndent, 2);
end;

procedure TDUnitXXMLNUnitLogger.WriteFixtureResult(const fixtureResult : IFixtureResult);
var
  sResult : string;
  sTime : string;
  sLineEnd : string;
  child : IFixtureResult;
  testResult : ITestResult;
  sExecuted : string;
  sName : string;
  sSuccess : string;
  fixtureFailed : boolean;
begin
  Indent;
  try
    fixtureFailed := fixtureResult.HasFailures or (fixtureResult.ErrorCount > 0);
    if not fixtureFailed then
      sResult := 'Success'
    else
      sResult := 'Failure';
    sTime := Format('%.3f', [fixtureResult.Duration.TotalSeconds]);

    sName := EscapeForXML(fixtureResult.Fixture.Name);
    sResult := EscapeForXML(sResult);
    sSuccess := EscapeForXML(BoolToStr(not fixtureFailed, true));
    sTime := EscapeForXML(sTime);

    //its a real fixture if the class is not TObject.
    if (not fixtureResult.Fixture.TestClass.ClassNameIs('TObject')) then
    begin
      //if there were no tests then just ignore this fixture.
      if fixtureResult.ResultCount = 0 then
        exit;
      sExecuted := BoolToStr(fixtureResult.ResultCount > 0, true);
      sExecuted := EscapeForXML(sExecuted);

      WriteXMLLine(Format('<test-suite type="Fixture" name="%s" executed="%s" result="%s" success="%s" time="%s" >', [sName, sExecuted, sResult, sSuccess,
        sTime]));
      WriteCategoryNodes(fixtureResult.Fixture.Categories);
      Indent;
      WriteXMLLine('<results>');
      for testResult in fixtureResult.TestResults do
      begin
        WriteTestResult(testResult);
      end;

      for child in fixtureResult.Children do
      begin
        WriteFixtureResult(child);
      end;
      WriteXMLLine('</results>');
      Outdent;
      WriteXMLLine('</test-suite>');
    end
    else
    begin
      if fixtureResult.ChildCount = 0 then
        sLineEnd := '/';
      //It's a Namespace.

      WriteXMLLine(Format('<test-suite type="Namespace" name="%s" executed="true" result="%s" success="%s" time="%s" asserts="0" %s>', [sName, sResult,
        sSuccess, sTime, sLineEnd]));

      if fixtureResult.ChildCount > 0 then
      begin
        Indent;
        WriteXMLLine('<results>');
        Indent;
        for child in fixtureResult.Children do
        begin
          WriteFixtureResult(child);
        end;
        Outdent;
        WriteXMLLine('</results>');
        Outdent;
        WriteXMLLine('</test-suite>');
      end;
    end;
  finally
    Outdent;
  end;
end;

function ResultTypeToString(const value : TTestResultType) : string;
begin
  case value of
    TTestResultType.Pass : result := 'Success';
    TTestResultType.Failure : result := 'Failure';
    TTestResultType.Error : result := 'Error';
    TTestResultType.Ignored : result := 'Ignored';
    TTestResultType.MemoryLeak : result := 'Failure'; //NUnit xml doesn't understand memory leak
  else
    result := GetEnumName(TypeInfo(TTestResultType), Ord(value));
  end;
end;

procedure TDUnitXXMLNUnitLogger.WriteTestResult(const testResult : ITestResult);
var
  sLineEnd : string;
  sResult : string;
  sTime : string;
  sExecuted : string;
  sSuccess : string;
  sName : string;
begin
  Indent;
  try
    sTime := Format('%.3f', [testResult.Duration.TotalSeconds]);
    sResult := ResultTypeToString(testResult.ResultType);
    //A passed test is a self-closed element unless it has categories or a message to write (#162)
    if (testResult.ResultType = TTestResultType.Pass) and (testResult.Test.Categories.Count = 0) and (testResult.Message = '') then
      sLineEnd := '/';
    sExecuted := BoolToStr(testResult.ResultType <> TTestResultType.Ignored, true);

    if testResult.ResultType <> TTestResultType.Ignored then
      sSuccess := Format('success="%s"', [EscapeForXML(BoolToStr(testResult.ResultType = TTestResultType.Pass, true))])
    else
      sSuccess := '';

    if FFullTestNames then
      sName := EscapeForXML(testResult.Test.FullName)
    else
      sName := EscapeForXML(testResult.Test.Name);
    sExecuted := EscapeForXML(sExecuted);
    sResult := EscapeForXML(sResult);
    sTime := EscapeForXML(sTime);

    WriteXMLLine(Format('<test-case name="%s" executed="%s" result="%s" %s time="%s" asserts="0" %s>', [sName, sExecuted, sResult, sSuccess, sTime,
      sLineEnd]));
    WriteCategoryNodes(testResult.Test.Categories);
    case testResult.ResultType of
      TTestResultType.MemoryLeak,
        TTestResultType.Failure,
        TTestResultType.Error :
        begin
          Indent;
          WriteXMLLine('<failure>');
          Indent;
          WriteXMLLine('<message>');
          Indent;
          WriteXMLLine(Format('<![CDATA[ %s ]]>', [EscapeForXML(testResult.Message, False, True)]));
          Outdent;
          WriteXMLLine('</message>');
          Outdent;
          Indent;
          WriteXMLLine('<stack-trace>');
          Indent;
          WriteXMLLine(Format('<![CDATA[ %s ]]>', [EscapeForXML(testResult.StackTrace, False, True)]));
          Outdent;
          WriteXMLLine('</stack-trace>');
          Outdent;
          WriteXMLLine('</failure>');
        end;
      TTestResultType.Ignored :
        WriteReason(testResult.Message);
      TTestResultType.Pass :
        begin
          //Its message (Assert.Pass's, or what it logged), as NUnit 2.x writes one for a passed test (#162)
          if testResult.Message <> '' then
            WriteReason(testResult.Message)
          else if testResult.Test.Categories.Count = 0 then
            exit
          else
            Indent;
        end;
    end;
    Outdent;
    WriteXMLLine('</test-case>');

  finally
    Outdent;
  end;
end;

procedure TDUnitXXMLNUnitLogger.WriteReason(const AMessage : string);
begin
  Indent;
  WriteXMLLine('<reason>');
  Indent;
  WriteXMLLine('<message>');
  Indent;
  //The logger's own Format, with its invariant format settings
  WriteXMLLine(Self.Format('<![CDATA[ %s ]]>', [EscapeForXML(AMessage, False, True)]));
  Outdent;
  WriteXMLLine('</message>');
  Outdent;
  WriteXMLLine('</reason>');
end;

procedure TDUnitXXMLNUnitLogger.WriteCategoryNodes(const ACategoryList : TList<string>);
var
  sCategory : string;
begin
  if ACategoryList.Count > 0 then
  begin
    Indent;
    WriteXMLLine('<categories>');
    Indent;
    for sCategory in ACategoryList do
      WriteXMLLine(Format('<category name="%s" />', [EscapeForXML(sCategory)]));
    Outdent;
    WriteXMLLine('</categories>');
    Outdent;
  end;
end;

procedure TDUnitXXMLNUnitLogger.WriteXMLLine(const value : string);
var
  bytes : TBytes;
  s : string;
begin
  s := StringOfChar(' ', FIndent) + value + #13#10;
  bytes := TEncoding.UTF8.GetBytes(s);
  FOutputStream.Write(bytes[0], Length(bytes));
end;

{ NUnit 3.x }

function TDUnitXXMLNUnitLogger.NextNUnit3Id : string;
begin
  Result := Format('0-%d', [FNUnit3NextId]);
  Inc(FNUnit3NextId);
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3Results(const RunResults : IRunResults);
var
  fixtureRes : IFixtureResult;
  counts : TNUnit3Counts;
  sExeName : string;
  sCommandLine : string;
  sParam : string;
  sResult : string;
  sSite : string;
  sTimes : string;
  sDuration : string;
  i : integer;
begin
  FillChar(counts, SizeOf(counts), 0);
  for fixtureRes in RunResults.FixtureResults do
    CountNUnit3Results(fixtureRes, counts);

  sExeName := ParamStr(0);
  sCommandLine := sExeName;
  for i := 1 to ParamCount do
  begin
    sParam := ParamStr(i);
    if Pos(' ', sParam) > 0 then
      sParam := '"' + sParam + '"';
    sCommandLine := sCommandLine + ' ' + sParam;
  end;

  sResult := NUnit3SuiteResult(counts);
  if (sResult = 'Failed') or (sResult = 'Warning') then
    sSite := 'site="Child" '
  else
    sSite := '';
  sTimes := NUnit3TimeAttributes(RunResults.StartTime, RunResults.FinishTime);
  sDuration := Format('%.6f', [RunResults.Duration.TotalSeconds]);

  FIndent := 0;
  FNUnit3NextId := 1000;

  WriteXMLLine('<?xml version="1.0" encoding="UTF-8" standalone="yes" ?>');
  WriteXMLLine(Format('<test-run id="0" testcasecount="%d" result="%s" %s %sduration="%s">',
    [counts.Total, sResult, NUnit3CountAttributes(counts), sTimes, sDuration]));
  Indent;
  WriteNUnit3CDataElement('command-line', sCommandLine);
  WriteXMLLine(Format('<test-suite type="Assembly" id="%s" name="%s" fullname="%s" runstate="Runnable" testcasecount="%d" result="%s" %s%sduration="%s" %s>',
    [NextNUnit3Id, EscapeForXML(ExtractFileName(sExeName)), EscapeForXML(sExeName), counts.Total, sResult, sSite, sTimes, sDuration,
    NUnit3CountAttributes(counts)]));
  Indent;
  WriteXMLLine('<environment framework-version="DUnitX" culture="en" uiculture="en" />');
  WriteNUnit3SuiteMessage(sResult);
  Outdent;

  for fixtureRes in RunResults.FixtureResults do
    WriteNUnit3FixtureResult(fixtureRes);

  WriteXMLLine('</test-suite>');
  Outdent;
  WriteXMLLine('</test-run>');
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3FixtureResult(const fixtureResult : IFixtureResult);
var
  counts : TNUnit3Counts;
  testResult : ITestResult;
  child : IFixtureResult;
  isFixture : boolean;
  sType : string;
  sFullName : string;
  sClassName : string;
  sResult : string;
  sSite : string;
begin
  FillChar(counts, SizeOf(counts), 0);
  CountNUnit3Results(fixtureResult, counts);
  //A fixture or a namespace without any tests is left out, as the NUnit 2.x output leaves it out
  if counts.Total = 0 then
    exit;

  Indent;
  try
    //its a real fixture if the class is not TObject, otherwise it's a namespace.
    isFixture := not fixtureResult.Fixture.TestClass.ClassNameIs('TObject');
    if isFixture then
    begin
      sType := 'TestFixture';
      sFullName := fixtureResult.Fixture.FullName;
      sClassName := Format('classname="%s" ', [EscapeForXML(sFullName)]);
    end
    else
    begin
      sType := 'TestSuite';
      sFullName := JoinedFullName(fixtureResult.Namespace, fixtureResult.Name);
      sClassName := '';
    end;

    sResult := NUnit3SuiteResult(counts);
    if (sResult = 'Failed') or (sResult = 'Warning') then
      sSite := 'site="Child" '
    else
      sSite := '';

    WriteXMLLine(Format('<test-suite type="%s" id="%s" name="%s" fullname="%s" %srunstate="Runnable" testcasecount="%d" result="%s" %s%sduration="%s" %s>',
      [sType, NextNUnit3Id, EscapeForXML(fixtureResult.Name), EscapeForXML(sFullName), sClassName, counts.Total, sResult, sSite,
      NUnit3TimeAttributes(fixtureResult.StartTime, fixtureResult.FinishTime), Format('%.6f', [fixtureResult.Duration.TotalSeconds]),
      NUnit3CountAttributes(counts)]));

    Indent;
    if isFixture then
      WriteNUnit3Properties(fixtureResult.Fixture.Categories, fixtureResult.Fixture.Description);
    WriteNUnit3SuiteMessage(sResult);
    Outdent;

    for testResult in fixtureResult.TestResults do
      WriteNUnit3TestResult(testResult, sFullName);

    for child in fixtureResult.Children do
      WriteNUnit3FixtureResult(child);

    WriteXMLLine('</test-suite>');
  finally
    Outdent;
  end;
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3TestResult(const testResult : ITestResult; const AClassName : string);
var
  sRunState : string;
  sResult : string;
  sLabel : string;
  sMessage : string;
  hasContent : boolean;
begin
  Indent;
  try
    sRunState := 'Runnable';
    sLabel := '';
    case testResult.ResultType of
      TTestResultType.Pass :
        sResult := 'Passed';
      TTestResultType.Ignored :
        begin
          sRunState := 'Ignored';
          sResult := 'Skipped';
          sLabel := 'label="Ignored" ';
        end;
      TTestResultType.Warning :
        sResult := 'Warning';
      TTestResultType.Error :
        begin
          sResult := 'Failed';
          sLabel := 'label="Error" ';
        end;
    else
      //Failure, and MemoryLeak which NUnit doesn't know, so it is written as a failure
      sResult := 'Failed';
    end;

    sMessage := testResult.Message;
    hasContent := (testResult.Test.Categories.Count > 0) or (sResult = 'Failed') or (Trim(sMessage) <> '');

    WriteXMLLine(Format('<test-case id="%s" name="%s" fullname="%s" methodname="%s" classname="%s" runstate="%s" result="%s" %s%sduration="%s" asserts="0"%s>',
      [NextNUnit3Id, EscapeForXML(testResult.Test.Name), EscapeForXML(testResult.Test.FullName), EscapeForXML(testResult.Test.MethodName),
      EscapeForXML(AClassName), sRunState, sResult, sLabel, NUnit3TimeAttributes(testResult.StartTime, testResult.FinishTime),
      Format('%.6f', [testResult.Duration.TotalSeconds]), IfThen(hasContent, '', ' /')]));

    if not hasContent then
      exit;

    Indent;
    WriteNUnit3Properties(testResult.Test.Categories);
    if sResult = 'Failed' then
      WriteNUnit3Failure(sMessage, testResult.StackTrace)
    else if Trim(sMessage) <> '' then
      //A skipped test's reason, and the message of a passed test (Assert.Pass's, or what it logged) or a warning
      WriteNUnit3Reason(sMessage);
    Outdent;
    WriteXMLLine('</test-case>');
  finally
    Outdent;
  end;
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3Properties(const ACategoryList : TList<string>; const ADescription : string = '');
var
  sCategory : string;
begin
  if ((ACategoryList = nil) or (ACategoryList.Count = 0)) and (ADescription = '') then
    exit;

  WriteXMLLine('<properties>');
  Indent;
  if ADescription <> '' then
    WriteXMLLine(Format('<property name="Description" value="%s" />', [EscapeForXML(ADescription)]));
  if ACategoryList <> nil then
    for sCategory in ACategoryList do
      WriteXMLLine(Format('<property name="Category" value="%s" />', [EscapeForXML(sCategory)]));
  Outdent;
  WriteXMLLine('</properties>');
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3CDataElement(const AElement : string; const AText : string);
begin
  //The logger's own Format, with its invariant format settings
  WriteXMLLine(Self.Format('<%s><![CDATA[%s]]></%s>', [AElement, EscapeForXML(AText, False, True), AElement]));
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3Reason(const AMessage : string);
begin
  WriteXMLLine('<reason>');
  Indent;
  WriteNUnit3CDataElement('message', AMessage);
  Outdent;
  WriteXMLLine('</reason>');
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3Failure(const AMessage : string; const AStackTrace : string);
begin
  WriteXMLLine('<failure>');
  Indent;
  WriteNUnit3CDataElement('message', AMessage);
  if AStackTrace <> '' then
    WriteNUnit3CDataElement('stack-trace', AStackTrace);
  Outdent;
  WriteXMLLine('</failure>');
end;

procedure TDUnitXXMLNUnitLogger.WriteNUnit3SuiteMessage(const ASuiteResult : string);
begin
  if ASuiteResult = 'Failed' then
  begin
    WriteXMLLine('<failure>');
    Indent;
    WriteNUnit3CDataElement('message', NUNIT3_CHILD_FAILED_MESSAGE);
    Outdent;
    WriteXMLLine('</failure>');
  end
  else if ASuiteResult = 'Warning' then
    WriteNUnit3Reason(NUNIT3_CHILD_WARNING_MESSAGE);
end;

{ TDUnitXXMLNUnitFileLogger }

constructor TDUnitXXMLNUnitFileLogger.Create(const AFilename : string = ''; const ANUnitFormat : TDUnitXNUnitFormat = TDUnitXNUnitFormat.NUnit2);
var
  sXmlFilename : string;
  fileStream : TFileStream;
  lXmlDirectory : string;
const
  DEFAULT_NUNIT_FILE_NAME = 'dunitx-results.xml';
begin
  sXmlFilename := AFilename;

  if sXmlFilename = '' then
    sXmlFilename := ExtractFilePath(ParamStr(0)) + DEFAULT_NUNIT_FILE_NAME;

  lXmlDirectory := ExtractFilePath(sXmlFilename);
  //A bare file name has no directory part, and ForceDirectories('') raises
  if lXmlDirectory <> '' then
    ForceDirectories(lXmlDirectory);

  fileStream := TFileStream.Create(sXmlFilename, fmCreate);

  //base class will destroy the stream;
  inherited Create(fileStream, true, ANUnitFormat);
end;

end.

