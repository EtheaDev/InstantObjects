(*
 *   InstantObjects Test Suite
 *   TestInstantCrossConnectorAssign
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
 * The Original Code is: InstantObjects Test Suite/TestInstantCrossConnectorAssign
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantCrossConnectorAssign;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  InstantPersistence, InstantMock, TestModel, DUnitX.TestFramework;

type
  // Assign of Reference/References between objects of different connectors
  // (used by TInstantPump): the referenced objects are cloned into the
  // destination connector and must be owned only by the destination.
  [TestFixture]
  TestCrossConnectorAssign = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FSourceConn: TInstantMockConnector;
    FDestConn: TInstantMockConnector;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestReferenceAssign;
    procedure TestReferencesAssign;
  end;

implementation

uses
  SysUtils;

procedure TestCrossConnectorAssign.SetUp;
begin
  FSourceConn := TInstantMockConnector.Create(nil);
  FSourceConn.BrokerClass := TInstantMockBroker;
  FDestConn := TInstantMockConnector.Create(nil);
  FDestConn.BrokerClass := TInstantMockBroker;
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
end;

procedure TestCrossConnectorAssign.TearDown;
begin
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FDestConn);
  FreeAndNil(FSourceConn);
end;

procedure TestCrossConnectorAssign.TestReferenceAssign;
var
  LSource, LDest: TContact;
  LCategory, LCloned: TCategory;
  LRaised: string;
begin
  LSource := TContact.Create(FSourceConn);
  LDest := TContact.Create(FDestConn);
  LCategory := TCategory.Create(FSourceConn);
  try
    LCategory.Name := 'Cat';
    LSource._Category.Value := LCategory;
    LRaised := '';
    try
      LDest._Category.Assign(LSource._Category);
    except
      on E: Exception do
        LRaised := E.ClassName + ': ' + E.Message;
    end;
    AssertEquals('Unexpected exception', '', LRaised);
    LCloned := LDest._Category.Value as TCategory;
    AssertNotNull('Reference not assigned', LCloned);
    AssertTrue('Must be a clone', LCloned <> LCategory);
    AssertSame('Clone connector', FDestConn, LCloned.Connector);
    AssertEquals('Cat', LCloned.Name);
    AssertEquals('Clone refcount', 1, LCloned.RefCount);
  finally
    LCategory.Free;
    LDest.Free;
    LSource.Free;
  end;
end;

procedure TestCrossConnectorAssign.TestReferencesAssign;
var
  LSource, LDest: TContact;
  LProject, LCloned: TProject;
begin
  LSource := TContact.Create(FSourceConn);
  LDest := TContact.Create(FDestConn);
  LProject := TProject.Create(FSourceConn);
  try
    LProject.Name := 'Prj';
    LSource._Projects.Add(LProject);
    LDest._Projects.Assign(LSource._Projects);
    AssertEquals(1, LDest._Projects.Count);
    LCloned := LDest._Projects[0] as TProject;
    AssertTrue('Must be a clone', LCloned <> LProject);
    AssertSame('Clone connector', FDestConn, LCloned.Connector);
    AssertEquals('Prj', LCloned.Name);
    AssertEquals('Clone refcount', 1, LCloned.RefCount);
  finally
    LProject.Free;
    LDest.Free;
    LSource.Free;
  end;
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestCrossConnectorAssign]);
{$ENDIF}

end.
