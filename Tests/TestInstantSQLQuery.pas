(*
 *   InstantObjects Test Suite
 *   TestInstantSQLQuery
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
 * The Original Code is: InstantObjects Test Suite/TestInstantSQLQuery
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantSQLQuery;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  Classes, Generics.Collections, DB, FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Comp.DataSet,
  FireDAC.Comp.Client,
  InstantPersistence, InstantBrokers, InstantMock, TestModel,
  DUnitX.TestFramework;

type
  TTestDataSetBuilder = procedure(ADataSet: TFDMemTable) of object;

  // Mock SQL broker that returns an in-memory dataset built by the test
  TTestSQLBroker = class(TInstantMockSQLBroker)
  protected
    function CreateDataSet(const AStatement: string; AParams: TParams = nil;
      OnAssignParamValue: TAssignParamValue = nil): TDataSet; override;
    function InternalCreateQuery: TInstantQuery; override;
  end;

  [TestFixture]
  TestTInstantSQLQuery = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockRelationalConnector;
    FKeyValue: TDateTime;
    procedure BuildDateTimeKeyDataSet(ADataSet: TFDMemTable);
    procedure BuildUnknownClassDataSet(ADataSet: TFDMemTable);
    function OpenQuery: TInstantQuery;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestDateTimePrimaryKeyId;
    procedure TestFullBurstErrorDoesNotDoubleFree;
  end;

implementation

uses
  SysUtils, DateUtils, InstantClasses, InstantConsts, InstantUtils,
  InstantTypes;

var
  DataSetBuilder: TTestDataSetBuilder;

{ TTestSQLBroker }

function TTestSQLBroker.CreateDataSet(const AStatement: string;
  AParams: TParams; OnAssignParamValue: TAssignParamValue): TDataSet;
var
  LMemTable: TFDMemTable;
begin
  LMemTable := TFDMemTable.Create(nil);
  try
    if Assigned(DataSetBuilder) then
      DataSetBuilder(LMemTable);
  except
    LMemTable.Free;
    raise;
  end;
  Result := LMemTable;
end;

function TTestSQLBroker.InternalCreateQuery: TInstantQuery;
begin
  Result := TInstantSQLQuery.Create(Connector);
end;

{ TestTInstantSQLQuery }

procedure TestTInstantSQLQuery.SetUp;
begin
  FConn := TInstantMockRelationalConnector.Create(nil);
  FConn.BrokerClass := TTestSQLBroker;
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  FConn.Connect;
end;

procedure TestTInstantSQLQuery.TearDown;
begin
  DataSetBuilder := nil;
  FConn.Disconnect;
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
end;

function TestTInstantSQLQuery.OpenQuery: TInstantQuery;
begin
  Result := FConn.CreateQuery;
  try
    Result.Command := 'SELECT * FROM TCategory';
    Result.Open;
  except
    Result.Free;
    raise;
  end;
end;

procedure TestTInstantSQLQuery.BuildDateTimeKeyDataSet(ADataSet: TFDMemTable);
begin
  ADataSet.FieldDefs.Add('KEY_DATE', ftDateTime);
  ADataSet.CreateDataSet;
  ADataSet.AppendRecord([FKeyValue]);
  ADataSet.First;
end;

procedure TestTInstantSQLQuery.BuildUnknownClassDataSet(ADataSet: TFDMemTable);
begin
  ADataSet.FieldDefs.Add(InstantClassFieldName, ftString, 32);
  ADataSet.FieldDefs.Add(InstantIdFieldName, ftString, 32);
  ADataSet.CreateDataSet;
  ADataSet.AppendRecord(['TUnknownClassName', 'ID1']);
  ADataSet.First;
end;

procedure TestTInstantSQLQuery.TestDateTimePrimaryKeyId;
var
  LQuery: TInstantQuery;
  LRefs: TList<TInstantObjectReference>;
begin
  // With primary keys (no standard fields) a DateTime key must keep the time
  // part in the object Id, like TInstantConnector.GenerateIdByPrimaryKeys.
  FKeyValue := EncodeDateTime(2026, 11, 9, 10, 30, 15, 0);
  DataSetBuilder := BuildDateTimeKeyDataSet;
  (FConn.Broker as TInstantSQLBroker).AutoGenerateStdFields := False;
  LRefs := TList<TInstantObjectReference>.Create;
  try
    LQuery := OpenQuery;
    try
      (LQuery as TInstantSQLQuery).GetObjectReferenceList(LRefs);
      AssertEquals(1, LRefs.Count);
      AssertEquals('Object Id', InstantDateTimeToStr(FKeyValue),
        LRefs[0].ObjectId);
    finally
      LQuery.Free;
    end;
  finally
    LRefs.Free;
  end;
end;

procedure TestTInstantSQLQuery.TestFullBurstErrorDoesNotDoubleFree;
var
  LQuery: TInstantQuery;
  LOpenError, LFreeError: string;
begin
  // If an object reference cannot be loaded during Open (full burst), the
  // reference must not be freed twice when the query is closed/freed.
  DataSetBuilder := BuildUnknownClassDataSet;
  LQuery := FConn.CreateQuery;
  LOpenError := '';
  LFreeError := '';
  try
    LQuery.Command := 'SELECT * FROM TCategory';
    LQuery.RequestedLoadMode := lmFullBurst;
    try
      LQuery.Open;
    except
      on E: Exception do
        LOpenError := E.ClassName;
    end;
  finally
    try
      LQuery.Free;
    except
      on E: Exception do
        LFreeError := E.ClassName;
    end;
  end;
  AssertTrue('Open should fail for an unknown class', LOpenError <> '');
  AssertEquals('Error freeing the query', '', LFreeError);
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantSQLQuery]);
{$ENDIF}

end.
