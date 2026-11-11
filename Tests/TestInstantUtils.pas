(*
 *   InstantObjects Test Suite
 *   TestInstantUtils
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
 * The Original Code is: InstantObjects Test Suite/TestInstantUtils
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantUtils;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  DUnitX.TestFramework;

type
  [TestFixture]
  TestInstantUtilsFunctions = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  published
    [Test]
    procedure TestCompareValuesBoolean;
    procedure TestCompareValuesMixedStrings;
    procedure TestFindAttributePath;
    procedure TestConstArrayToVariant;
    procedure TestTextReaderReadMatchingAtEof;
    procedure TestTextReaderReadNextOverlapping;
  end;

implementation

uses
  SysUtils, Variants, InstantUtils, InstantPersistence, InstantMock, TestModel,
  InstantTextFiler;

procedure TestInstantUtilsFunctions.TestCompareValuesBoolean;
begin
  // Booleans must be compared, not always reported as equal
  // (e.g. TInstantSelector.Locate on a Boolean property).
  AssertEquals('False = False', 0, InstantCompareValues(False, False, []));
  AssertEquals('True = True', 0, InstantCompareValues(True, True, []));
  AssertTrue('True <> False', InstantCompareValues(True, False, []) <> 0);
  AssertTrue('False <> True', InstantCompareValues(False, True, []) <> 0);
end;

procedure TestInstantUtilsFunctions.TestCompareValuesMixedStrings;
var
  LUString, LOleStr: Variant;
begin
  // A UnicodeString variant compared with a WideString (OleStr) variant
  // must be compared as strings.
  LUString := string('abc');
  LOleStr := WideString('abd');
  AssertEquals('VarType UString', varUString, VarType(LUString));
  AssertEquals('VarType OleStr', varOleStr, VarType(LOleStr));
  AssertTrue('abc < abd', InstantCompareValues(LUString, LOleStr, []) < 0);
  LOleStr := WideString('abc');
  AssertEquals('abc = abc', 0, InstantCompareValues(LUString, LOleStr, []));
end;

procedure TestInstantUtilsFunctions.TestFindAttributePath;
var
  LConn: TInstantMockConnector;
  LContact: TContact;
  LCategory: TCategory;
  LAttribute: TInstantAttribute;
begin
  // A path whose intermediate object is missing ("Category.Name" with no
  // Category) has no attribute: the intermediate attribute must not be
  // returned in its place
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  LConn := TInstantMockConnector.Create(nil);
  try
    LConn.BrokerClass := TInstantMockBroker;
    LContact := TContact.Create(LConn);
    try
      LContact._Category.Value := nil; // AfterCreate assigns a default one
      AssertNull('No category (no exceptions)',
        InstantFindAttribute('Category.Name', LContact, False));
      AssertNull('No category',
        InstantFindAttribute('Category.Name', LContact));
      LCategory := TCategory.Create(LConn);
      LContact.Category := LCategory;
      LCategory.Free;
      LAttribute := InstantFindAttribute('Category.Name', LContact);
      AssertSame('Category name', LContact.Category._Name, LAttribute);
    finally
      LContact.Free;
    end;
  finally
    LConn.Free;
    InstantModel.ClassMetadatas.Clear;
  end;
end;

procedure TestInstantUtilsFunctions.TestConstArrayToVariant;
var
  LValues: Variant;
  LBig: Int64;
begin
  // Unicode strings, wide chars and Int64 values must be converted
  LBig := Int64(5000000000);
  LValues := InstantConstArrayToVariant(['abc', LBig, WideChar('x'), 7]);
  AssertEquals('String', 'abc', string(LValues[0]));
  AssertEquals('Int64', LBig, Int64(LValues[1]));
  AssertEquals('WideChar', 'x', string(LValues[2]));
  AssertEquals('Integer', 7, Integer(LValues[3]));
end;

procedure TestInstantUtilsFunctions.TestTextReaderReadMatchingAtEof;
var
  LReader: TInstantTextReader;
begin
  // A match that ends exactly at the end of the text is a match
  LReader := TInstantTextReader.Create('abc');
  try
    AssertTrue('Match at end of text', LReader.ReadMatching('abc'));
    AssertTrue('Eof', LReader.Eof);
  finally
    LReader.Free;
  end;
end;

procedure TestInstantUtilsFunctions.TestTextReaderReadNextOverlapping;
var
  LReader: TInstantTextReader;
begin
  // "ab" must be found in "xaabz": after a partial match ("a" followed by
  // "a") the current char can start a new match
  LReader := TInstantTextReader.Create('xaabz');
  try
    LReader.ReadNext('ab');
    AssertEquals('Char after the match', 'z', LReader.NextChar);
  finally
    LReader.Free;
  end;
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestInstantUtilsFunctions]);
{$ENDIF}

end.
