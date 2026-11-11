(*
 *   InstantObjects Test Suite
 *   TestInstantTimeStamp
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
 * The Original Code is: InstantObjects Test Suite/TestInstantTimeStamp
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantTimeStamp;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF} InstantPersistence, InstantMock, TestModel,
  DUnitX.TestFramework;

type

  // Test methods for class TInstantTimeStamp (attribute type TimeStamp,
  // stored in a dtTimeStamp field)
  [TestFixture]
  TestTInstantTimeStamp = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
    FInstantTimeStamp: TInstantTimeStamp;
    FOwner: TContact;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestMetadata;
    procedure TestDataType;
    procedure TestValueWithMilliseconds;
    procedure TestAsDateTime;
    procedure TestAssign;
    procedure TestReset;
    procedure TestObjectTimeStampOnStore;
  end;

implementation

uses
  System.Classes, System.SysUtils, System.DateUtils, Data.DB,
  InstantMetadata, InstantTypes, InstantClasses;

procedure TestTInstantTimeStamp.SetUp;
begin
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TInstantMockBroker;

  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));

  FOwner := TContact.Create(FConn);
  FInstantTimeStamp := FOwner._ObjectTimeStamp;
end;

procedure TestTInstantTimeStamp.TearDown;
begin
  FInstantTimeStamp := nil;
  FreeAndNil(FOwner);
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
end;

procedure TestTInstantTimeStamp.TestMetadata;
var
  LMetadata: TInstantAttributeMetadata;
begin
  // "ObjectTimeStamp: TimeStamp" in the IOMETADATA of TContact
  LMetadata := InstantModel.ClassMetadatas.Find('TContact').
    AttributeMetadatas.Find('ObjectTimeStamp');
  AssertNotNull('ObjectTimeStamp metadata', LMetadata);
  AssertTrue('Attribute type', LMetadata.AttributeType = atTimeStamp);
  AssertEquals('Attribute type name', 'TimeStamp', LMetadata.AttributeTypeName);
  AssertTrue('Attribute class', LMetadata.AttributeClass = TInstantTimeStamp);
  AssertTrue('Attribute instance', FInstantTimeStamp is TInstantTimeStamp);
end;

procedure TestTInstantTimeStamp.TestDataType;
begin
  AssertTrue('Data type', InstantAttributeTypeToDataType(atTimeStamp) =
    dtTimeStamp);
  AssertTrue('Data type (XML)', InstantAttributeTypeToDataType(atTimeStamp,
    sfXML) = dtTimeStamp);
  AssertTrue('Field type', InstantDataTypeToFieldType(dtTimeStamp, True) =
    ftDateTime);
  AssertEquals('Data type string', 'TimeStamp',
    InstantDataTypeStrings[dtTimeStamp]);
end;

procedure TestTInstantTimeStamp.TestValueWithMilliseconds;
var
  LValue: TDateTime;
begin
  LValue := EncodeDateTime(2026, 11, 11, 10, 20, 30, 123);
  FInstantTimeStamp.Value := LValue;
  AssertEquals('Milliseconds', 123, MilliSecondOf(FInstantTimeStamp.Value));
  AssertTrue('Value', SameDateTime(LValue, FInstantTimeStamp.Value));
end;

procedure TestTInstantTimeStamp.TestAsDateTime;
var
  LValue: TDateTime;
begin
  LValue := EncodeDateTime(2026, 1, 2, 3, 4, 5, 6);
  FInstantTimeStamp.AsDateTime := LValue;
  AssertTrue('AsDateTime', SameDateTime(LValue, FInstantTimeStamp.AsDateTime));
  AssertTrue('AsDate', SameDate(LValue, FInstantTimeStamp.AsDate));
  AssertTrue('AsTime', SameTime(TimeOf(LValue), FInstantTimeStamp.AsTime));
end;

procedure TestTInstantTimeStamp.TestAssign;
var
  LSource: TInstantTimeStamp;
begin
  LSource := TInstantTimeStamp.Create;
  try
    LSource.Value := 115.3;
    FInstantTimeStamp.Assign(LSource);
    AssertEquals(115.3, FInstantTimeStamp.Value);
  finally
    LSource.Free;
  end;
end;

procedure TestTInstantTimeStamp.TestReset;
begin
  FInstantTimeStamp.Value := Now;
  FInstantTimeStamp.Reset;
  AssertEquals(0, FInstantTimeStamp.Value);
  AssertTrue('IsDefault', FInstantTimeStamp.IsDefault);
end;

procedure TestTInstantTimeStamp.TestObjectTimeStampOnStore;
var
  LBefore, LFirst: TDateTime;
begin
  // TContact.BeforeStore sets ObjectTimeStamp to the moment of the store,
  // both when the contact is created and when it is changed
  AssertEquals('Before the first store', 0, FOwner.ObjectTimeStamp);
  FOwner.Name := 'Time stamped';
  LBefore := Now;
  FOwner.Store;
  LFirst := FOwner.ObjectTimeStamp;
  AssertTrue('Set by the first store', LFirst >= LBefore);
  AssertTrue('Not in the future', LFirst <= Now);

  Sleep(20);
  FOwner.Name := 'Time stamped (changed)';
  FOwner.Store;
  AssertTrue('Updated by the store of the changes',
    FOwner.ObjectTimeStamp > LFirst);
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantTimeStamp]);
{$ENDIF}

end.
