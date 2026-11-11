(*
 *   InstantObjects Test Suite
 *   TestInstantForEachAttribute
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
 * The Original Code is: InstantObjects Test Suite/TestInstantForEachAttribute
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantForEachAttribute;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  InstantPersistence, InstantMock, TestModel, DUnitX.TestFramework;

type
  // ForEachAttribute and StoreAllInstantObjects with circular references
  [TestFixture]
  TestTInstantForEachAttribute = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestForEachAttributeCircular;
    procedure TestForEachAttributeInherited;
    procedure TestStoreAllCircularReferences;
  end;

implementation

uses
  SysUtils;

procedure TestTInstantForEachAttribute.SetUp;
begin
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TInstantMockBroker;
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  FConn.Connect;
end;

procedure TestTInstantForEachAttribute.TearDown;
begin
  FConn.Disconnect;
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
end;

procedure TestTInstantForEachAttribute.TestForEachAttributeCircular;
var
  LContact: TContact;
  LProject: TProject;
  LCount: Integer;
  LRaised: string;
begin
  // TContact.Projects -> TProject.Participants -> same contact: every object
  // must be visited once (no infinite recursion)
  LContact := TContact.Create(FConn);
  LProject := TProject.Create(FConn);
  try
    LContact.AddProject(LProject);
    LProject.AddParticipant(LContact);
    LCount := 0;
    LRaised := '';
    try
      LContact.ForEachAttribute(
        procedure(const AAttribute: TInstantAttribute;
          const AParentContainer: TInstantContainer;
          const AItemIndex: Integer)
        begin
          Inc(LCount);
        end);
    except
      on E: Exception do
        LRaised := E.ClassName;
    end;
    AssertEquals('Unexpected exception', '', LRaised);
    AssertTrue('No attribute visited', LCount > 0);
  finally
    LProject.Free;
    LContact.Free;
  end;
end;

procedure TestTInstantForEachAttribute.TestForEachAttributeInherited;
var
  LPerson: TPerson;
  LNames: string;
begin
  // Inherited attributes (TContact.Name for a TPerson) must be visited too
  LPerson := TPerson.Create(FConn);
  try
    LNames := ';';
    LPerson.ForEachAttribute(
      procedure(const AAttribute: TInstantAttribute;
        const AParentContainer: TInstantContainer;
        const AItemIndex: Integer)
      begin
        if not Assigned(AParentContainer) then
          LNames := LNames + AAttribute.Name + ';';
      end);
    AssertTrue('Own attribute BirthDate', Pos(';BirthDate;', LNames) > 0);
    AssertTrue('Inherited attribute Name', Pos(';Name;', LNames) > 0);
  finally
    LPerson.Free;
  end;
end;

procedure TestTInstantForEachAttribute.TestStoreAllCircularReferences;
var
  LContact, LOther: TContact;
  LProject: TProject;
  LStored: Integer;
  LRaised: string;
begin
  // TContact.Projects -> TProject.Participants -> same contact: each object
  // must be stored once (no infinite recursion)
  LContact := TContact.Create(FConn);
  LProject := TProject.Create(FConn);
  LOther := TContact.Create(FConn);
  try
    LOther.Name := 'Other';
    LProject.AddParticipant(LOther);
    LContact.Name := 'Contact';
    LProject.Name := 'Project';
    LContact.AddProject(LProject);
    LProject.AddParticipant(LContact);
    LRaised := '';
    LStored := 0;
    try
      LStored := StoreAllInstantObjects(LContact);
    except
      on E: Exception do
        LRaised := E.ClassName;
    end;
    AssertEquals('Unexpected exception', '', LRaised);
    AssertTrue('Objects stored', LStored >= 2);
    AssertTrue('Contact persistent', LContact.IsPersistent);
    AssertTrue('Project persistent', LProject.IsPersistent);
    // reached only through the project
    AssertTrue('Other contact persistent', LOther.IsPersistent);
  finally
    LOther.Free;
    LProject.Free;
    LContact.Free;
  end;
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantForEachAttribute]);
{$ENDIF}

end.
