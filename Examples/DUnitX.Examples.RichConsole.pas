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

unit DUnitX.Examples.RichConsole;

//Fixtures for the rich console logger example (DUnitXRichConsole.dpr).
//
//The tests only sleep, so each run takes the same time. They report progress
//with Status, so the worker rows have something to show. A few results are
//not passes on purpose: two failures with expected and actual values, one
//error, one ignored test and one test that ignores itself at run time. One
//test runs for more than 3 seconds, to show how a slow test is highlighted.

interface

{$I DUnitX.inc}

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TConnectionTests = class
  public
    [SetupFixture]
    procedure OpenPool;
    [TearDownFixture]
    procedure ClosePool;

    [NamedTestCase('Primary', '350')]
    [NamedTestCase('Replica', '420')]
    [NamedTestCase('Reporting', '280')]
    procedure Connects(const delayMs : Integer);
    [Test]
    procedure RunsQuery;
    [Test]
    procedure CommitsTransaction;
    [Test]
    procedure RollsBackOnError;
  end;

  [TestFixture]
  THttpClientTests = class
  public
    [NamedTestCase('Users', '300')]
    [NamedTestCase('Orders', '450')]
    [NamedTestCase('Products', '250')]
    procedure GetReturns200(const delayMs : Integer);
    [Test]
    procedure PostCreatesResource;
    [Test]
    procedure RetriesWhenServiceUnavailable;
    [Test]
    procedure DownloadsLargeFile;
  end;

  [TestFixture]
  TJsonParserTests = class
  public
    [NamedTestCase('Number', '60')]
    [NamedTestCase('String', '70')]
    [NamedTestCase('Boolean', '40')]
    [NamedTestCase('Null', '50')]
    [NamedTestCase('Array', '90')]
    [NamedTestCase('Object', '110')]
    procedure ParsesValue(const delayMs : Integer);
    [Test]
    procedure CountsNestedArrayItems;
    [Test]
    procedure RejectsTrailingComma;
  end;

  [TestFixture]
  TFileStoreTests = class
  public
    [NamedTestCase('Small', '150')]
    [NamedTestCase('Medium', '400')]
    [NamedTestCase('Large', '900')]
    procedure WritesFile(const delayMs : Integer);
    [Test]
    procedure ReadsBack;
    [Test]
    [Ignore('Needs a network share')]
    procedure WritesToNetworkShare;
    [Test]
    procedure DeletesFile;
  end;

  [TestFixture]
  TCalculatorTests = class
  public
    [NamedTestCase('Zero', '0,0,0')]
    [NamedTestCase('Small', '1,2,3')]
    [NamedTestCase('Negative', '-4,1,-3')]
    [NamedTestCase('Large', '100000,200000,300000')]
    [NamedTestCase('Mixed', '-7,7,0')]
    procedure Adds(const a, b, expected : Integer);
    [NamedTestCase('Zero', '0,5,0')]
    [NamedTestCase('Small', '2,3,6')]
    [NamedTestCase('Negative', '-2,4,-8')]
    [NamedTestCase('Large', '1000,1000,1000000')]
    [NamedTestCase('One', '1,9,9')]
    procedure Multiplies(const a, b, expected : Integer);
    [Test]
    procedure DivideByZeroRaises;
  end;

  [TestFixture]
  TCacheTests = class
  public
    [Test]
    procedure StoresValue;
    [Test]
    procedure ExpiresValue;
    [Test]
    procedure EvictsLeastRecentlyUsed;
    [Test]
    procedure SurvivesConcurrentWriters;
  end;

  [TestFixture]
  TReportTests = class
  public
    [Test]
    procedure RendersHeader;
    [Test]
    procedure RendersTotals;
    [Test]
    procedure UsesTemplate;
    [Test]
    procedure ExportsPdf;
  end;

  [TestFixture]
  TAuthTests = class
  public
    [NamedTestCase('Admin', '250')]
    [NamedTestCase('Guest', '200')]
    procedure LogsIn(const delayMs : Integer);
    [Test]
    procedure RejectsBadPassword;
    [Test]
    procedure LocksAccountAfterFiveAttempts;
  end;

implementation

uses
  System.SysUtils;

//Spreads totalMs over the steps and reports each step with Status.
procedure Work(const totalMs : Integer; const steps : array of string);
var
  i : Integer;
  stepMs : Integer;
begin
  if Length(steps) = 0 then
  begin
    Sleep(totalMs);
    Exit;
  end;
  stepMs := totalMs div Length(steps);
  for i := 0 to High(steps) do
  begin
    TDUnitX.CurrentRunner.Status(steps[i]);
    Sleep(stepMs);
  end;
end;

{ TConnectionTests }

procedure TConnectionTests.OpenPool;
begin
  Work(700, ['opening connection pool', 'warming up 4 connections']);
end;

procedure TConnectionTests.ClosePool;
begin
  Work(300, ['closing connection pool']);
end;

procedure TConnectionTests.Connects(const delayMs : Integer);
begin
  Work(delayMs, ['resolving host', 'authenticating']);
  Assert.IsTrue(delayMs > 0);
end;

procedure TConnectionTests.RunsQuery;
begin
  Work(500, ['preparing statement', 'fetching 1000 rows']);
  Assert.Pass;
end;

procedure TConnectionTests.CommitsTransaction;
begin
  Work(400, ['begin transaction', 'inserting 3 rows', 'commit']);
  Assert.Pass;
end;

procedure TConnectionTests.RollsBackOnError;
begin
  Work(300, ['begin transaction', 'rollback']);
  Assert.Pass;
end;

{ THttpClientTests }

procedure THttpClientTests.GetReturns200(const delayMs : Integer);
begin
  Work(delayMs, ['GET', 'reading response']);
  Assert.AreEqual(200, 200);
end;

procedure THttpClientTests.PostCreatesResource;
begin
  Work(500, ['POST /orders', 'waiting for 201 Created']);
  Assert.Pass;
end;

procedure THttpClientTests.RetriesWhenServiceUnavailable;
begin
  Work(1200, ['attempt 1 of 3: 503', 'attempt 2 of 3: 503', 'attempt 3 of 3: 200']);
  TDUnitX.CurrentRunner.Log(TLogLevel.Warning, 'The server returned 503 twice before it answered');
  Assert.Pass;
end;

procedure THttpClientTests.DownloadsLargeFile;
begin
  Work(3200, ['downloading 0%', 'downloading 25%', 'downloading 50%', 'downloading 75%', 'verifying checksum']);
  Assert.Pass;
end;

{ TJsonParserTests }

procedure TJsonParserTests.ParsesValue(const delayMs : Integer);
begin
  Work(delayMs, []);
  Assert.Pass;
end;

procedure TJsonParserTests.CountsNestedArrayItems;
begin
  Work(120, ['parsing [[1, 2], [3]]']);
  //Fails on purpose.
  Assert.AreEqual(3, 2, 'items in the nested array');
end;

procedure TJsonParserTests.RejectsTrailingComma;
begin
  Work(50, []);
  Assert.Pass;
end;

{ TFileStoreTests }

procedure TFileStoreTests.WritesFile(const delayMs : Integer);
begin
  Work(delayMs, ['creating file', 'writing', 'flushing']);
  Assert.Pass;
end;

procedure TFileStoreTests.ReadsBack;
begin
  Work(300, ['reading', 'comparing']);
  Assert.Pass;
end;

procedure TFileStoreTests.WritesToNetworkShare;
begin
  Assert.Fail('An ignored test must not run');
end;

procedure TFileStoreTests.DeletesFile;
begin
  Work(200, ['deleting']);
  Assert.Pass;
end;

{ TCalculatorTests }

procedure TCalculatorTests.Adds(const a, b, expected : Integer);
begin
  Sleep(40);
  Assert.AreEqual(expected, a + b);
end;

procedure TCalculatorTests.Multiplies(const a, b, expected : Integer);
begin
  Sleep(40);
  Assert.AreEqual(expected, a * b);
end;

procedure TCalculatorTests.DivideByZeroRaises;
begin
  Assert.WillRaise(
    procedure
    var
      zero : Integer;
    begin
      zero := 0;
      if 10 div zero = 0 then
        Exit;
    end, EDivByZero);
end;

{ TCacheTests }

procedure TCacheTests.StoresValue;
begin
  Work(200, ['put', 'get']);
  Assert.Pass;
end;

procedure TCacheTests.ExpiresValue;
begin
  Work(800, ['waiting for the entry to expire']);
  Assert.Pass;
end;

procedure TCacheTests.EvictsLeastRecentlyUsed;
begin
  Work(100, []);
  //Ignores itself at run time.
  Assert.Ignore('No eviction policy is configured in this build');
end;

procedure TCacheTests.SurvivesConcurrentWriters;
begin
  Work(300, ['starting 8 writers']);
  //An error on purpose: an exception that is not an assertion.
  raise EInvalidOpException.Create('The cache is locked by another writer');
end;

{ TReportTests }

function FormatTotal(const value : Integer) : string;
begin
  //A deliberate off-by-one, so that RendersTotals fails.
  result := 'Total: ' + IntToStr(value - 1);
end;

procedure TReportTests.RendersHeader;
begin
  Work(200, ['rendering header']);
  Assert.Pass;
end;

procedure TReportTests.RendersTotals;
begin
  Work(300, ['summing 42 rows']);
  Assert.AreEqual('Total: 42', FormatTotal(42));
end;

procedure TReportTests.UsesTemplate;
begin
  Work(100, ['loading template']);
  TDUnitX.CurrentRunner.Log(TLogLevel.Warning, 'Template "classic" is deprecated');
  Assert.Pass;
end;

procedure TReportTests.ExportsPdf;
begin
  Work(1500, ['laying out 12 pages', 'embedding fonts', 'writing PDF']);
  Assert.Pass;
end;

{ TAuthTests }

procedure TAuthTests.LogsIn(const delayMs : Integer);
begin
  Work(delayMs, ['sending credentials', 'checking token']);
  Assert.Pass;
end;

procedure TAuthTests.RejectsBadPassword;
begin
  Work(150, ['sending a bad password']);
  Assert.Pass;
end;

procedure TAuthTests.LocksAccountAfterFiveAttempts;
begin
  Work(600, ['attempt 1', 'attempt 2', 'attempt 3', 'attempt 4', 'attempt 5', 'account locked']);
  Assert.Pass;
end;

initialization
  TDUnitX.RegisterTestFixture(TConnectionTests);
  TDUnitX.RegisterTestFixture(THttpClientTests);
  TDUnitX.RegisterTestFixture(TJsonParserTests);
  TDUnitX.RegisterTestFixture(TFileStoreTests);
  TDUnitX.RegisterTestFixture(TCalculatorTests);
  TDUnitX.RegisterTestFixture(TCacheTests);
  TDUnitX.RegisterTestFixture(TReportTests);
  TDUnitX.RegisterTestFixture(TAuthTests);

end.
