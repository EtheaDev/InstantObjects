(*
 *   InstantObjects Test Suite
 *   TestInstantCommand
 *)

(* ***** BEGIN LICENSE BLOCK *****
 * Version: MPL 2.0
 *
 * The contents of this file are subject to the Mozilla Public License Version
 * 1.1 (the "License"); you may not use this file except in compliance with
 * the License. You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/
 *
 * Software distributed under the License is distributed on an "AS IS" basis,
 * WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License
 * for the specific language governing rights and limitations under the
 * License.
 *
 * The Original Code is: InstantObjects Test Suite/TestInstantCommand
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantCommand;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  InstantCommand, DUnitX.TestFramework;

type

  // Test methods for the IQL parser (TInstantIQLCommand)
  [TestFixture]
  TestTInstantIQLCommand = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FCommand: TInstantIQLCommand;
    function ParseError(const AText: string): string;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestBracketConstant;
    procedure TestUnterminatedBracketConstant;
    procedure TestNotExists;
    procedure TestNotParamAndFunction;
    procedure TestUnaryMinusAfterAddOp;
    procedure TestCompoundRelOps;
    procedure TestUnterminatedString;
    procedure TestReassignTextClearsDistinct;
  end;

implementation

uses
  SysUtils, InstantClasses;

procedure TestTInstantIQLCommand.SetUp;
begin
  FCommand := TInstantIQLCommand.Create(nil);
end;

procedure TestTInstantIQLCommand.TearDown;
begin
  FreeAndNil(FCommand);
end;

function TestTInstantIQLCommand.ParseError(const AText: string): string;
begin
  // Returns the class name of the exception raised parsing AText, or ''.
  Result := '';
  try
    FCommand.Text := AText;
  except
    on E: Exception do
      Result := E.ClassName;
  end;
end;

procedure TestTInstantIQLCommand.TestBracketConstant;
begin
  AssertEquals('Unexpected exception', '',
    ParseError('SELECT * FROM TContact WHERE Name = [abc]'));
  AssertEquals('TContact', FCommand.ObjectClassName);
end;

procedure TestTInstantIQLCommand.TestUnterminatedBracketConstant;
begin
  // A '[' constant without the closing ']' must raise a parse error
  // instead of looping forever at end of input.
  AssertEquals('Exception class', EInstantError.ClassName,
    ParseError('SELECT * FROM TContact WHERE Name = [abc'));
end;

procedure TestTInstantIQLCommand.TestNotExists;
begin
  // NOT must accept a subquery function, not only paths/constants/(...)
  AssertEquals('Unexpected exception', '', ParseError(
    'SELECT * FROM TCompany WHERE NOT EXISTS(SELECT * FROM TPerson ' +
    'WHERE City = ''San Diego'' USING Employer)'));
  AssertEquals('TCompany', FCommand.ObjectClassName);
end;

procedure TestTInstantIQLCommand.TestNotParamAndFunction;
begin
  // NOT must accept parameters and functions too
  AssertEquals('NOT :param', '', ParseError(
    'SELECT * FROM TContact WHERE NOT :IsActive'));
  AssertEquals('NOT function', '', ParseError(
    'SELECT * FROM TContact WHERE NOT UPPER(Name) = ''X'''));
end;

procedure TestTInstantIQLCommand.TestUnaryMinusAfterAddOp;
begin
  // A sign after an additive operator must not be merged into "+-"
  AssertEquals('A + -1', '', ParseError(
    'SELECT * FROM TContact WHERE Age + -1 > 0'));
  AssertEquals('A - -1', '', ParseError(
    'SELECT * FROM TContact WHERE Age - -1 > 0'));
end;

procedure TestTInstantIQLCommand.TestCompoundRelOps;
begin
  // Multi-token relational operators must still be recognized
  AssertEquals('<>', '', ParseError(
    'SELECT * FROM TContact WHERE Age <> 1'));
  AssertEquals('>=', '', ParseError(
    'SELECT * FROM TContact WHERE Age >= 1'));
  AssertEquals('<= -1', '', ParseError(
    'SELECT * FROM TContact WHERE Age <= -1'));
end;

procedure TestTInstantIQLCommand.TestUnterminatedString;
begin
  // A string constant without the closing quote must raise a parse error,
  // not be silently truncated (losing its last char)
  AssertEquals('Exception class', EInstantError.ClassName,
    ParseError('SELECT * FROM TContact WHERE Name = ''abc'));
  // Escaped quotes inside a terminated string are still accepted
  AssertEquals('Escaped quote', '',
    ParseError('SELECT * FROM TContact WHERE Name = ''O''''Brien'''));
end;

procedure TestTInstantIQLCommand.TestReassignTextClearsDistinct;
begin
  // Reassigning Text must reset every value of the previous command
  FCommand.Text := 'SELECT DISTINCT * FROM TContact';
  AssertTrue('Distinct', FCommand.Distinct);
  FCommand.Text := 'SELECT * FROM TContact';
  AssertFalse('Distinct after new Text', FCommand.Distinct);
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantIQLCommand]);
{$ENDIF}

end.
