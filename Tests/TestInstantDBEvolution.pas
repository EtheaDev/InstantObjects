(*
 *   InstantObjects Test Suite
 *   TestInstantDBEvolution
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
 * The Original Code is: InstantObjects Test Suite/TestInstantDBEvolution
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantDBEvolution;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  InstantPersistence, InstantMetadata, InstantTypes, InstantDBBuild,
  InstantDBEvolution, InstantMock, TestModel, DUnitX.TestFramework;

type
  // Mock broker that reads the "existing database" scheme from a model
  TEvolutionTestBroker = class(TInstantMockBroker)
  protected
    function CreateCatalog(const AScheme: TInstantScheme): TInstantCatalog;
      override;
  end;

  [TestFixture]
  TestTInstantDBEvolver = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
    FDatabaseModel: TInstantModel;
    FTargetModel: TInstantModel;
    FEvolver: TInstantDBEvolver;
    function CopyModel: TInstantModel;
    function IndexOfCommand(AType: TInstantDBBuildCommandType;
      const ATableName: string; const AName: string = ''): Integer;
    procedure BuildSequence;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestNewTableIndexes;
    procedure TestDropIndexBeforeAlterField;
  end;

implementation

uses
  SysUtils, Data.DB;

var
  DatabaseModel: TInstantModel;

{ TEvolutionTestBroker }

function TEvolutionTestBroker.CreateCatalog(
  const AScheme: TInstantScheme): TInstantCatalog;
begin
  Result := TInstantModelCatalog.Create(AScheme, DatabaseModel);
end;

{ TestTInstantDBEvolver }

procedure TestTInstantDBEvolver.SetUp;
begin
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TEvolutionTestBroker;
  FEvolver := TInstantDBEvolver.Create(nil);
  FEvolver.Connector := FConn;
end;

procedure TestTInstantDBEvolver.TearDown;
begin
  FreeAndNil(FEvolver);
  FreeAndNil(FConn);
  DatabaseModel := nil;
  FreeAndNil(FDatabaseModel);
  FreeAndNil(FTargetModel);
  InstantModel.ClassMetadatas.Clear;
end;

function TestTInstantDBEvolver.CopyModel: TInstantModel;
var
  I: Integer;
begin
  Result := TInstantModel.Create;
  for I := 0 to InstantModel.ClassMetadatas.Count - 1 do
    Result.ClassMetadatas.Add.Assign(InstantModel.ClassMetadatas[I]);
end;

procedure TestTInstantDBEvolver.BuildSequence;
begin
  DatabaseModel := FDatabaseModel;
  FEvolver.TargetModel := FTargetModel;
  FEvolver.BuildCommandSequence;
end;

function TestTInstantDBEvolver.IndexOfCommand(
  AType: TInstantDBBuildCommandType; const ATableName: string;
  const AName: string): Integer;
var
  LMetadata: TInstantMetadata;
  LTableName: string;
begin
  for Result := 0 to FEvolver.CommandSequence.Count - 1 do
    if FEvolver.CommandSequence[Result].CommandType = AType then
    begin
      LMetadata := FEvolver.CommandSequence[Result].NewMetadata;
      if not Assigned(LMetadata) then
        LMetadata := FEvolver.CommandSequence[Result].OldMetadata;
      if LMetadata is TInstantTableMetadata then
        LTableName := LMetadata.Name
      else if LMetadata is TInstantFieldMetadata then
        LTableName := TInstantFieldMetadata(LMetadata).TableMetadata.Name
      else if LMetadata is TInstantIndexMetadata then
        LTableName := TInstantIndexMetadata(LMetadata).TableMetadata.Name
      else
        LTableName := '';
      if SameText(LTableName, ATableName) and
        ((AName = '') or SameText(LMetadata.Name, AName)) then
        Exit;
    end;
  Result := -1;
end;

procedure TestTInstantDBEvolver.TestNewTableIndexes;
var
  LTable: TInstantTableMetadata;
  I: Integer;
begin
  // A table missing in the database must be created together with its
  // secondary indexes (like TInstantDBBuilder does).
  FDatabaseModel := TInstantModel.Create; // empty database
  FTargetModel := CopyModel;
  BuildSequence;
  LTable := FEvolver.CommandSequence.TargetScheme.FindTableMetadata('Contact');
  AssertNotNull('Contact table', LTable);
  AssertTrue('Add table', IndexOfCommand(ctAddTable, 'Contact') >= 0);
  for I := 0 to LTable.IndexMetadataCount - 1 do
    if not (ixPrimary in LTable.IndexMetadatas[I].Options) then
      AssertTrue('Missing AddIndex for ' + LTable.IndexMetadatas[I].Name,
        IndexOfCommand(ctAddIndex, 'Contact',
          LTable.IndexMetadatas[I].Name) > IndexOfCommand(ctAddTable, 'Contact'));
end;

procedure TestTInstantDBEvolver.TestDropIndexBeforeAlterField;
var
  LDropIndex, LAlterField: Integer;
begin
  // When a field changes and its index is removed, the index must be
  // dropped before altering the field (many DBMS refuse to alter an
  // indexed column).
  FDatabaseModel := CopyModel;
  FDatabaseModel.ClassMetadatas.Find('TContact').AttributeMetadatas.
    Find('City').Size := 20;
  FTargetModel := CopyModel;
  FTargetModel.ClassMetadatas.Find('TContact').AttributeMetadatas.
    Find('City').IsIndexed := False;
  BuildSequence;
  LAlterField := IndexOfCommand(ctAlterField, 'Contact', 'City');
  AssertTrue('Alter field City', LAlterField >= 0);
  LDropIndex := IndexOfCommand(ctDropIndex, 'Contact');
  AssertTrue('Drop index on City', LDropIndex >= 0);
  AssertTrue('Index dropped after altering the field', LDropIndex < LAlterField);
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantDBEvolver]);
{$ENDIF}

end.
