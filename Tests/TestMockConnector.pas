(*
 *   InstantObjects Test Suite
 *   TestMockConnector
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
 * The Original Code is: InstantObjects Test Suite/TestMockConnector
 *
 * The Initial Developer of the Original Code is: Uberto Barbini
 *
 * Portions created by the Initial Developer are Copyright (C) 2005
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 * Steven Mitchell
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestMockConnector;

interface

uses
  Classes, SysUtils,
  InstantPersistence,
  {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  InstantMock,
  DUnitX.TestFramework;

type
  // Mock connector whose commit can be forced to fail
  TInstantFailingCommitConnector = class(TInstantMockConnector)
  private
    FFailCommit: Boolean;
    FRollbackCount: Integer;
  protected
    procedure InternalCommitTransaction; override;
    procedure InternalRollbackTransaction; override;
  public
    property FailCommit: Boolean read FFailCommit write FFailCommit;
    property RollbackCount: Integer read FRollbackCount;
  end;

  [TestFixture]
  TTestMockConnector = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestBuildDatabase;
    procedure TestConnectDisconnect;
    procedure TestTransaction;
    procedure TestDefault;
    procedure TestCommitFailureRollsBack;
    procedure TestCommitFailureRestoresObjectState;
    procedure TestRollbackNewObject;
    procedure TestRollbackDispose;
    procedure TestCacheRemoveOtherInstance;
  end;

implementation

uses
  InstantClasses, TestModel;

{ TInstantFailingCommitConnector }

procedure TInstantFailingCommitConnector.InternalCommitTransaction;
begin
  if FFailCommit then
    raise EInstantError.Create('Simulated commit failure');
  inherited;
end;

procedure TInstantFailingCommitConnector.InternalRollbackTransaction;
begin
  Inc(FRollbackCount);
  inherited;
end;

procedure TTestMockConnector.SetUp;
begin
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TInstantMockBroker;

  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
end;

procedure TTestMockConnector.TearDown;
begin
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
end;

{ TTestMockConnector }

procedure TTestMockConnector.TestBuildDatabase;
begin
  AssertNotNull(FConn);
  FConn.MockManager.StartSetUp;
  FConn.MockManager.AddExpectation('InternalConnect');
  FConn.MockManager.AddExpectation('InternalCreateScheme');
  FConn.MockManager.AddExpectation('CreateBroker TInstantMockBroker');
  FConn.MockManager.AddExpectation('InternalDisconnect');
  FConn.MockManager.EndSetUp;
  AssertEquals(4, FConn.MockManager.UncoveredExpectations);
  FConn.BrokerClass := TInstantMockBroker;
  FConn.BuildDatabase(InstantModel);
  FConn.MockManager.Verify;
end;

procedure TTestMockConnector.TestConnectDisconnect;
begin
  FConn.BuildDatabase(InstantModel);
  FConn.MockManager.StartSetUp;
  FConn.MockManager.AddExpectation('InternalConnect');
  FConn.MockManager.AddExpectation('InternalDisconnect');
  FConn.MockManager.EndSetUp;
  FConn.Connect;
  FConn.Disconnect;
  FConn.MockManager.Verify;
end;

procedure TTestMockConnector.TestTransaction;
begin
  FConn.BrokerClass := TInstantMockBroker;
  FConn.BuildDatabase(InstantModel);
  FConn.Connect;
  FConn.MockManager.StartSetUp; //reset expectations
  FConn.MockManager.AddExpectation('InternalStartTransaction');
  FConn.MockManager.AddExpectation('InternalCommitTransaction');
  FConn.MockManager.EndSetUp;
  FConn.StartTransaction;
  AssertTrue(FConn.InTransaction);
  FConn.CommitTransaction;
  AssertFalse(FConn.InTransaction);
  FConn.MockManager.Verify;
  FConn.Disconnect;
end;

procedure TTestMockConnector.TestDefault;
begin
  FConn.IsDefault := True;
  AssertSame(InstantDefaultConnector, FConn);
  FConn.IsDefault := False;
end;

procedure TTestMockConnector.TestCommitFailureRollsBack;
var
  LConn: TInstantFailingCommitConnector;
begin
  // When the commit fails, the backend transaction must be rolled back
  // and the connector must not remain (or look) in transaction.
  LConn := TInstantFailingCommitConnector.Create(nil);
  try
    LConn.BrokerClass := TInstantMockBroker;
    LConn.Connect;
    LConn.StartTransaction;
    LConn.FailCommit := True;
    try
      LConn.CommitTransaction;
    except
      on E: EInstantError do ; // expected
    end;
    AssertFalse('Still in transaction', LConn.InTransaction);
    AssertEquals('Backend rollback calls', 1, LConn.RollbackCount);
    // The connector must be usable again
    LConn.FailCommit := False;
    LConn.StartTransaction;
    LConn.CommitTransaction;
    AssertFalse(LConn.InTransaction);
    LConn.Disconnect;
  finally
    LConn.Free;
  end;
end;

procedure TTestMockConnector.TestCommitFailureRestoresObjectState;
var
  LConn: TInstantFailingCommitConnector;
  LCategory: TCategory;
begin
  // If Store fails at commit time, the object must stay "changed", so that
  // a following Store really writes it again.
  LConn := TInstantFailingCommitConnector.Create(nil);
  try
    LConn.BrokerClass := TInstantMockBroker;
    LConn.Connect;
    LCategory := TCategory.Create(LConn);
    try
      LCategory.Name := 'First';
      LCategory.Store;
      AssertTrue('Persistent', LCategory.IsPersistent);
      AssertFalse('Changed after first store', LCategory.IsChanged);

      LCategory.Name := 'Second';
      LConn.FailCommit := True;
      try
        LCategory.Store;
      except
        on E: EInstantError do ; // expected
      end;
      AssertFalse('Still in transaction', LConn.InTransaction);
      AssertTrue('Changes lost after failed commit', LCategory.IsChanged);

      LConn.FailCommit := False;
      LCategory.Store;
      AssertFalse('Changed after successful store', LCategory.IsChanged);
    finally
      LCategory.Free;
    end;
    LConn.Disconnect;
  finally
    LConn.Free;
  end;
end;

procedure TTestMockConnector.TestRollbackNewObject;
var
  LCategory: TCategory;
begin
  // A new object stored inside a transaction that is rolled back must not
  // remain "persistent": the next Store must insert it again.
  FConn.Connect;
  LCategory := TCategory.Create(FConn);
  try
    LCategory.Name := 'New';
    FConn.StartTransaction;
    LCategory.Store;
    AssertTrue('Persistent inside transaction', LCategory.IsPersistent);
    FConn.RollbackTransaction;
    AssertFalse('Persistent after rollback', LCategory.IsPersistent);
    AssertTrue('Changed after rollback', LCategory.IsChanged);
    AssertNull('Still in cache after rollback',
      FConn.EnsureObjectStore(TCategory).Find(LCategory.Id));
  finally
    LCategory.Free;
  end;
  FConn.Disconnect;
end;

procedure TTestMockConnector.TestRollbackDispose;
var
  LCategory: TCategory;
  LId: string;
begin
  // After the rollback of a Dispose the object is persistent again and must
  // be back in the object cache (otherwise Retrieve creates a duplicate).
  FConn.Connect;
  LCategory := TCategory.Create(FConn);
  try
    LCategory.Name := 'ToDispose';
    LCategory.Store;
    LId := LCategory.Id;
    FConn.StartTransaction;
    LCategory.Dispose;
    AssertFalse('Persistent after dispose', LCategory.IsPersistent);
    FConn.RollbackTransaction;
    AssertTrue('Persistent after rollback', LCategory.IsPersistent);
    AssertSame('Not in cache after rollback', LCategory,
      FConn.EnsureObjectStore(TCategory).Find(LId));
  finally
    LCategory.Free;
  end;
  FConn.Disconnect;
end;

procedure TTestMockConnector.TestCacheRemoveOtherInstance;
var
  LCached, LOther: TCategory;
begin
  // Destroying an object that is not the cached instance for its Id must not
  // remove the cached instance from the cache
  FConn.Connect;
  LCached := TCategory.Create(FConn);
  try
    LCached.Id := 'SAMEID';
    LCached.Store;
    AssertSame('Cached', LCached,
      FConn.EnsureObjectStore(TCategory).Find('SAMEID'));
    LOther := TCategory.Create(FConn);
    try
      LOther.Id := 'SAMEID';
      LOther.Store; // the cache keeps the first instance
      AssertSame('Still cached', LCached,
        FConn.EnsureObjectStore(TCategory).Find('SAMEID'));
    finally
      LOther.Free;
    end;
    AssertSame('Cached instance removed by another instance', LCached,
      FConn.EnsureObjectStore(TCategory).Find('SAMEID'));
  finally
    LCached.Free;
  end;
  FConn.Disconnect;
end;

initialization
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TTestMockConnector]);
{$ENDIF}
end.
