(*
 *   InstantObjects Test Suite
 *   TestInstantNavigationalQuery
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
 * The Original Code is: InstantObjects Test Suite/TestInstantNavigationalQuery
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantNavigationalQuery;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  DB, FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Comp.DataSet,
  FireDAC.Comp.Client,
  InstantPersistence, InstantBrokers, InstantMock, TestModel,
  DUnitX.TestFramework;

type
  // In-memory dataset whose IsSequenced result can be chosen
  TTestMemTable = class(TFDMemTable)
  private
    FSequenced: Boolean;
  public
    function IsSequenced: Boolean; override;
    property Sequenced: Boolean read FSequenced write FSequenced;
  end;

  // Navigational query working on a TTestMemTable
  TTestNavigationalQuery = class(TInstantNavigationalQuery)
  private
    FMemTable: TTestMemTable;
  protected
    function GetDataSet: TDataSet; override;
  public
    constructor Create(AConnector: TInstantConnector); override;
    destructor Destroy; override;
    procedure AddRow(const AClassName, AId: string);
    function RecNoOf(AObject: TInstantObject): Integer;
    property MemTable: TTestMemTable read FMemTable;
  end;

  [TestFixture]
  TestTInstantNavigationalQuery = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
    FQuery: TTestNavigationalQuery;
    FObjects: array[0..2] of TCategory;
    procedure CheckRecNos;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestRecNoOfObjectSequenced;
    procedure TestRecNoOfObjectNotSequenced;
  end;

implementation

uses
  SysUtils, InstantConsts;

{ TTestMemTable }

function TTestMemTable.IsSequenced: Boolean;
begin
  Result := FSequenced;
end;

{ TTestNavigationalQuery }

constructor TTestNavigationalQuery.Create(AConnector: TInstantConnector);
begin
  inherited;
  FMemTable := TTestMemTable.Create(nil);
  FMemTable.FieldDefs.Add(InstantClassFieldName, ftString, 32);
  FMemTable.FieldDefs.Add(InstantIdFieldName, ftString, 32);
  FMemTable.CreateDataSet;
end;

destructor TTestNavigationalQuery.Destroy;
begin
  inherited;
  FMemTable.Free;
end;

procedure TTestNavigationalQuery.AddRow(const AClassName, AId: string);
begin
  FMemTable.AppendRecord([AClassName, AId]);
end;

function TTestNavigationalQuery.GetDataSet: TDataSet;
begin
  Result := FMemTable;
end;

function TTestNavigationalQuery.RecNoOf(AObject: TInstantObject): Integer;
begin
  Result := RecNoOfObject(AObject);
end;

{ TestTInstantNavigationalQuery }

procedure TestTInstantNavigationalQuery.SetUp;
var
  I: Integer;
begin
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TInstantMockBroker;
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  FQuery := TTestNavigationalQuery.Create(FConn);
  for I := Low(FObjects) to High(FObjects) do
  begin
    FObjects[I] := TCategory.Create(FConn);
    FObjects[I].Id := 'CAT' + IntToStr(I + 1);
    FQuery.AddRow(FObjects[I].ClassName, FObjects[I].Id);
  end;
end;

procedure TestTInstantNavigationalQuery.TearDown;
var
  I: Integer;
begin
  for I := Low(FObjects) to High(FObjects) do
    FreeAndNil(FObjects[I]);
  FreeAndNil(FQuery);
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
end;

procedure TestTInstantNavigationalQuery.CheckRecNos;
var
  I: Integer;
begin
  // RecNoOfObject must return a 1-based record number (0 = not found)
  // in both the sequenced and the non-sequenced branch.
  for I := Low(FObjects) to High(FObjects) do
    AssertEquals('RecNo of ' + FObjects[I].Id, I + 1,
      FQuery.RecNoOf(FObjects[I]));
end;

procedure TestTInstantNavigationalQuery.TestRecNoOfObjectNotSequenced;
begin
  FQuery.MemTable.Sequenced := False;
  CheckRecNos;
end;

procedure TestTInstantNavigationalQuery.TestRecNoOfObjectSequenced;
begin
  FQuery.MemTable.Sequenced := True;
  CheckRecNos;
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantNavigationalQuery]);
{$ENDIF}

end.
