(*
 *   InstantObjects Test Suite
 *   TestInstantRefreshAll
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
 * The Original Code is: InstantObjects Test Suite/TestInstantRefreshAll
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantRefreshAll;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  Classes, InstantClasses, InstantPersistence, InstantTypes, InstantMock,
  TestModel,
  DUnitX.TestFramework;

type
  // Mock broker that can report some objects as no longer in the database,
  // and counts how many times each object is retrieved.
  TRefreshTestBroker = class(TInstantMockBroker)
  private
    FMissingIds: TStringList;
    FFailingIds: TStringList;
    FRetrieved: TStringList;
  protected
    function InternalRetrieveObject(AObject: TInstantObject;
      const AObjectId: string; ConflictAction: TInstantConflictAction;
      const AObjectData: TInstantAbstractObjectData = nil): Boolean; override;
  public
    constructor Create(AConnector: TInstantConnector); override;
    destructor Destroy; override;
    property MissingIds: TStringList read FMissingIds;
    property FailingIds: TStringList read FFailingIds;
    property Retrieved: TStringList read FRetrieved;
  end;

  [TestFixture]
  TestTInstantRefreshAll = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
    FObjects: TList;
    FLastPercent: Integer;
    FMaxPercent: Integer;
    function Broker: TRefreshTestBroker;
    procedure CreateObjects(ACount: Integer);
    procedure Progress(Sender: TObject; Count: Integer; var Continue: Boolean);
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestRefreshAllWithDeletedObjects;
    procedure TestRefreshAllProgress;
    procedure TestDereferenceBrokenNoRetry;
    procedure TestMissingExternalPart;
    procedure TestRetrieveCachedRefreshError;
  end;

implementation

uses
  SysUtils;

const
  ObjectCount = 15;

{ TRefreshTestBroker }

constructor TRefreshTestBroker.Create(AConnector: TInstantConnector);
begin
  inherited;
  FMissingIds := TStringList.Create;
  FFailingIds := TStringList.Create;
  FRetrieved := TStringList.Create;
end;

destructor TRefreshTestBroker.Destroy;
begin
  FRetrieved.Free;
  FFailingIds.Free;
  FMissingIds.Free;
  inherited;
end;

function TRefreshTestBroker.InternalRetrieveObject(AObject: TInstantObject;
  const AObjectId: string; ConflictAction: TInstantConflictAction;
  const AObjectData: TInstantAbstractObjectData): Boolean;
begin
  FRetrieved.Add(AObjectId);
  if FFailingIds.IndexOf(AObjectId) >= 0 then
    raise EInstantError.Create('Simulated retrieve failure');
  Result := FMissingIds.IndexOf(AObjectId) < 0;
end;

{ TestTInstantRefreshAll }

procedure TestTInstantRefreshAll.SetUp;
begin
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TRefreshTestBroker;
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  FConn.Connect;
  FObjects := TList.Create;
end;

procedure TestTInstantRefreshAll.TearDown;
var
  I: Integer;
begin
  for I := 0 to FObjects.Count - 1 do
    TObject(FObjects[I]).Free;
  FreeAndNil(FObjects);
  FConn.Disconnect;
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
end;

function TestTInstantRefreshAll.Broker: TRefreshTestBroker;
begin
  Result := FConn.Broker as TRefreshTestBroker;
end;

procedure TestTInstantRefreshAll.CreateObjects(ACount: Integer);
var
  I: Integer;
  LCategory: TCategory;
begin
  for I := 1 to ACount do
  begin
    LCategory := TCategory.Create(FConn);
    FObjects.Add(LCategory);
    LCategory.Id := Format('C%.2d', [I]);
    LCategory.Name := LCategory.Id;
    LCategory.Store;
  end;
  AssertEquals('Cached objects', ACount,
    FConn.EnsureObjectStore(TCategory).Count);
  Broker.Retrieved.Clear;
end;

procedure TestTInstantRefreshAll.Progress(Sender: TObject; Count: Integer;
  var Continue: Boolean);
begin
  FLastPercent := Count;
  if Count > FMaxPercent then
    FMaxPercent := Count;
end;

procedure TestTInstantRefreshAll.TestRefreshAllWithDeletedObjects;
var
  I: Integer;
  LId: string;

  function CountOf(const AId: string): Integer;
  var
    J: Integer;
  begin
    Result := 0;
    for J := 0 to Broker.Retrieved.Count - 1 do
      if Broker.Retrieved[J] = AId then
        Inc(Result);
  end;

begin
  // Objects deleted from the database are removed from the cache while
  // RefreshAll enumerates it: every cached object must still be refreshed
  // exactly once (no skipped or repeated nodes, no freed nodes accessed).
  CreateObjects(ObjectCount);
  for I := 1 to ObjectCount do
    if Odd(I) then
      Broker.MissingIds.Add(Format('C%.2d', [I]));
  TCategory.RefreshAll(FConn, nil);
  for I := 1 to ObjectCount do
  begin
    LId := Format('C%.2d', [I]);
    AssertEquals('Refresh count of ' + LId, 1, CountOf(LId));
  end;
  AssertEquals('Total refreshes', ObjectCount, Broker.Retrieved.Count);
  AssertEquals('Cached objects after refresh', ObjectCount div 2,
    FConn.EnsureObjectStore(TCategory).Count);
end;

procedure TestTInstantRefreshAll.TestRefreshAllProgress;
begin
  // Progress must go up to 100%, never beyond.
  CreateObjects(4);
  FLastPercent := -1;
  FMaxPercent := -1;
  TCategory.RefreshAll(FConn, Progress);
  AssertEquals('Last progress', 100, FLastPercent);
  AssertEquals('Max progress', 100, FMaxPercent);
end;

procedure TestTInstantRefreshAll.TestDereferenceBrokenNoRetry;
var
  LRef: TInstantObjectReference;
begin
  // (uses the broker of this unit, that can simulate missing objects)
  // A broken reference (object not found) must not be retrieved again
  // unless Retry is True
  Broker.MissingIds.Add('MISSING');
  LRef := TInstantObjectReference.Create;
  try
    LRef.ReferenceObject(TCategory, 'MISSING');
    AssertNull('First dereference', LRef.Dereference(FConn));
    AssertTrue('Broken', LRef.IsBroken);
    AssertEquals('Retrieves after first dereference', 1, Broker.Retrieved.Count);
    AssertNull('Second dereference', LRef.Dereference(FConn, True, False));
    AssertEquals('Retrieves without retry', 1, Broker.Retrieved.Count);
    AssertNull('Dereference with retry', LRef.Dereference(FConn, True, True));
    AssertEquals('Retrieves with retry', 2, Broker.Retrieved.Count);
  finally
    LRef.Free;
  end;
end;

procedure TestTInstantRefreshAll.TestMissingExternalPart;
var
  LContact: TContact;
  LRaised: string;
  LPart: TInstantObject;
begin
  // (uses the broker of this unit, that can simulate missing objects)
  // An external part whose object no longer exists is returned as nil,
  // not as an Access Violation
  Broker.MissingIds.Add('MISSINGPHONE');
  LContact := TContact.Create(FConn);
  try
    LContact._ExternalPhones.AddReference('TExternalPhone', 'MISSINGPHONE');
    LRaised := '';
    LPart := LContact;
    try
      LPart := LContact._ExternalPhones[0];
    except
      on E: Exception do
        LRaised := E.ClassName;
    end;
    AssertEquals('Unexpected exception', '', LRaised);
    AssertNull('Missing part', LPart);
  finally
    LContact.Free;
  end;
end;

procedure TestTInstantRefreshAll.TestRetrieveCachedRefreshError;
var
  LCached, LRetrieved: TCategory;
  LRaised: string;
begin
  // (uses the broker of this unit, that can simulate retrieve errors)
  // Retrieve with ARefresh of a cached object whose refresh fails must raise
  // the error and leave the cached object valid (no double free, no extra
  // reference)
  CreateObjects(1);
  LCached := TCategory(FObjects[0]);
  AssertEquals('Initial RefCount', 1, LCached.RefCount);
  Broker.FailingIds.Add(LCached.Id);
  LRaised := '';
  LRetrieved := nil;
  try
    LRetrieved := TCategory.Retrieve(LCached.Id, False, True, FConn);
  except
    on E: Exception do
      LRaised := E.Message;
  end;
  Broker.FailingIds.Clear;
  if Assigned(LRetrieved) then
    LRetrieved.Free;
  AssertTrue('Refresh error not raised: [' + LRaised + ']', Pos('Simulated retrieve failure',
    LRaised) > 0);
  AssertEquals('RefCount after the failed Retrieve', 1, LCached.RefCount);
  AssertEquals('Cached object', LCached.Id, LCached.Name);
  AssertSame('Still in cache', LCached,
    FConn.EnsureObjectStore(TCategory).Find(LCached.Id));
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantRefreshAll]);
{$ENDIF}

end.
