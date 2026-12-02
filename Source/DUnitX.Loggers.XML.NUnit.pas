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
  TDUnitXXMLNUnitLogger = class(TDUnitXNullLogger)
  private
    FOutputStream : TStream;
    FOwnsStream : boolean;
    FIndent : integer;
    FFormatSettings : TFormatSettings;
    FFullTestNames : boolean;
  protected
    procedure Indent;
    procedure Outdent;
    procedure WriteXMLLine(const value : string);

    procedure OnTestingEnds(const RunResults : IRunResults); override;

    procedure WriteCategoryNodes(const ACategoryList : TList<string>);
    //A <reason> element holding the message, one level deeper than the test-case, as NUnit 2.x writes one for an
    //ignored test and for a passed test with a message; the caller writes the closing tag
    procedure WriteReason(const AMessage : string);
    procedure WriteFixtureResult(const fixtureResult : IFixtureResult);
    procedure WriteTestResult(const testResult : ITestResult);

    function Format(const Format : string; const Args : array of const) : string;
  public
    constructor Create(const AOutputStream : TStream; const AOwnsStream : boolean = false);
    destructor Destroy; override;
    //Each test-case is named by the test's full name (namespace, fixture and test), as NUnit does, instead of the
    //test's name alone, so that a report reader that identifies tests by name tells apart same-named tests of
    //different fixtures.  Defaults to TDUnitX.Options.XMLFullTestNames (--xmlfulltestnames)
    property FullTestNames : boolean read FFullTestNames write FFullTestNames;
  end;

  TDUnitXXMLNUnitFileLogger = class(TDUnitXXMLNUnitLogger)
  public
    constructor Create(const AFilename : string = '');
  end;

implementation

uses
  DUnitX.Utils.XML,
  System.TypInfo;

{ TDUnitXXMLNUnitLogger }

constructor TDUnitXXMLNUnitLogger.Create(const AOutputStream : TStream; const AOwnsStream : boolean = false);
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
  sExeName : string;
  sResult : string;
  sTime : string;
  sDate : string;
  totalTests : integer;
begin

  { first things first, rollup the namespaces.
    So, where parent fixtures have no tests, or only one child fixture, combine into a single fixture.
    }
  for fixtureRes in RunResults.FixtureResults do
  begin
    fixtureRes.Reduce;
    //    LogFixture(fixtureRes,0);
  end;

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

{ TDUnitXXMLNUnitFileLogger }

constructor TDUnitXXMLNUnitFileLogger.Create(const AFilename : string);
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
  inherited Create(fileStream, true);
end;

end.

