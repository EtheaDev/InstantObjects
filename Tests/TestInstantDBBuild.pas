(*
 *   InstantObjects Test Suite
 *   TestInstantDBBuild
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
 * The Original Code is: InstantObjects Test Suite/TestInstantDBBuild
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantDBBuild;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  SysUtils, Classes, DB, InstantPersistence, InstantBrokers, InstantMetadata,
  InstantDBBuild, InstantMock, DUnitX.TestFramework;

type
  // Build command that always fails
  TFailingDBBuildCommand = class(TInstantDBBuildCommand)
  protected
    procedure InternalExecute; override;
  end;

  // Build command that counts its executions
  TCountingDBBuildCommand = class(TInstantDBBuildCommand)
  protected
    procedure InternalExecute; override;
  end;

  // Mock SQL broker that records the executed statements and can fail at
  // a given statement
  TDDLTestBroker = class(TInstantMockSQLBroker)
  private
    FStatements: TStringList;
    FFailAt: Integer;
  public
    constructor Create(AConnector: TInstantConnector); override;
    destructor Destroy; override;
    function Execute(const AStatement: string; AParams: TParams = nil;
      OnAssignParamValue: TAssignParamValue = nil): Integer; override;
    property Statements: TStringList read FStatements;
    property FailAt: Integer read FFailAt write FFailAt;
  end;

  [TestFixture]
  TestTInstantDBBuildAlterFieldGeneric = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockRelationalConnector;
    FTargetModel: TInstantModel;
    FSourceScheme: TInstantScheme;
    FTargetScheme: TInstantScheme;
    function Broker: TDDLTestBroker;
    function TargetTable: TInstantTableMetadata;
    function ExecuteAlter: string;
    function DropTempFieldExecuted: Boolean;
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestNoTempFieldLeftInScheme;
    procedure TestFailureAfterDropKeepsTempField;
    procedure TestFailureAtFirstStep;
  end;

  [TestFixture]
  TestTInstantDBBuildCommandSequence = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FConn: TInstantMockConnector;
    FErrorEventCount: Integer;
    procedure CommandExecuteError(const Sender: TObject;
      const ACommand: TInstantDBBuildCommand; const Error: Exception;
      var RaiseError: Boolean);
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestOnCommandExecuteError;
  end;

implementation

uses
  InstantTypes;

var
  ExecutedCount: Integer;

{ TFailingDBBuildCommand }

procedure TFailingDBBuildCommand.InternalExecute;
begin
  raise Exception.Create('Simulated build step failure');
end;

{ TCountingDBBuildCommand }

procedure TCountingDBBuildCommand.InternalExecute;
begin
  Inc(ExecutedCount);
end;

{ TDDLTestBroker }

constructor TDDLTestBroker.Create(AConnector: TInstantConnector);
begin
  inherited;
  FStatements := TStringList.Create;
  FFailAt := -1;
end;

destructor TDDLTestBroker.Destroy;
begin
  FStatements.Free;
  inherited;
end;

function TDDLTestBroker.Execute(const AStatement: string; AParams: TParams;
  OnAssignParamValue: TAssignParamValue): Integer;
begin
  if FStatements.Count = FFailAt then
  begin
    FStatements.Add('FAILED: ' + AStatement);
    raise Exception.Create('Simulated DDL failure');
  end;
  FStatements.Add(AStatement);
  Result := 0;
end;

{ TestTInstantDBBuildAlterFieldGeneric }

const
  TempFieldName = 'City_XYZ_'; // STmpFieldSuffix of InstantDBBuild

procedure TestTInstantDBBuildAlterFieldGeneric.SetUp;
var
  I: Integer;
begin
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  FConn := TInstantMockRelationalConnector.Create(nil);
  FConn.BrokerClass := TDDLTestBroker;
  FConn.Connect;
  FTargetModel := TInstantModel.Create;
  for I := 0 to InstantModel.ClassMetadatas.Count - 1 do
    FTargetModel.ClassMetadatas.Add.Assign(InstantModel.ClassMetadatas[I]);
  FTargetModel.ClassMetadatas.Find('TContact').AttributeMetadatas.
    Find('City').Size := 40;
  FSourceScheme := FConn.CreateScheme(InstantModel);
  FTargetScheme := FConn.CreateScheme(FTargetModel);
end;

procedure TestTInstantDBBuildAlterFieldGeneric.TearDown;
begin
  FreeAndNil(FTargetScheme);
  FreeAndNil(FSourceScheme);
  FreeAndNil(FTargetModel);
  FConn.Disconnect;
  FreeAndNil(FConn);
  InstantModel.ClassMetadatas.Clear;
end;

function TestTInstantDBBuildAlterFieldGeneric.Broker: TDDLTestBroker;
begin
  Result := FConn.Broker as TDDLTestBroker;
end;

function TestTInstantDBBuildAlterFieldGeneric.TargetTable: TInstantTableMetadata;
begin
  Result := FTargetScheme.FindTableMetadata('Contact');
end;

function TestTInstantDBBuildAlterFieldGeneric.ExecuteAlter: string;
var
  LCommand: TInstantDBBuildAlterFieldGenericSQLCommand;
begin
  // Returns the message of the raised exception, or ''
  Result := '';
  LCommand := TInstantDBBuildAlterFieldGenericSQLCommand.Create(ctAlterField,
    FConn);
  try
    LCommand.OldMetadata := FSourceScheme.FindTableMetadata('Contact').
      FindFieldMetadata('City');
    LCommand.NewMetadata := TargetTable.FindFieldMetadata('City');
    try
      LCommand.Execute;
    except
      on E: Exception do
        Result := E.Message;
    end;
  finally
    LCommand.Free;
  end;
end;

function TestTInstantDBBuildAlterFieldGeneric.DropTempFieldExecuted: Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to Broker.Statements.Count - 1 do
    if (Pos('DROP', UpperCase(Broker.Statements[I])) > 0) and
      (Pos(UpperCase(TempFieldName), UpperCase(Broker.Statements[I])) > 0) and
      (Pos('FAILED', Broker.Statements[I]) = 0) then
      Exit(True);
end;

procedure TestTInstantDBBuildAlterFieldGeneric.TestNoTempFieldLeftInScheme;
var
  LFieldCount: Integer;
begin
  // The temporary field must not be added (once per statement!) to the
  // target scheme
  LFieldCount := TargetTable.FieldMetadataCount;
  AssertEquals('Unexpected exception', '', ExecuteAlter);
  AssertEquals('Statements executed', 6, Broker.Statements.Count);
  AssertEquals('Fields in target table', LFieldCount,
    TargetTable.FieldMetadataCount);
end;

procedure TestTInstantDBBuildAlterFieldGeneric.TestFailureAfterDropKeepsTempField;
begin
  // Step 3 (add the new column) fails after the original column has been
  // dropped (step 2): the temp field holds the only copy of the data and
  // must not be dropped by the error handling
  Broker.FailAt := 3;
  AssertEquals('Original error', 'Simulated DDL failure', ExecuteAlter);
  AssertFalse('Temp field with the data dropped', DropTempFieldExecuted);
end;

procedure TestTInstantDBBuildAlterFieldGeneric.TestFailureAtFirstStep;
begin
  // Step 0 (add the temp column) fails: there is no temp field to drop
  Broker.FailAt := 0;
  AssertEquals('Original error', 'Simulated DDL failure', ExecuteAlter);
  AssertFalse('Drop of a temp field never created', DropTempFieldExecuted);
end;

{ TestTInstantDBBuildCommandSequence }

procedure TestTInstantDBBuildCommandSequence.SetUp;
begin
  FConn := TInstantMockConnector.Create(nil);
  FConn.BrokerClass := TInstantMockBroker;
end;

procedure TestTInstantDBBuildCommandSequence.TearDown;
begin
  FreeAndNil(FConn);
end;

procedure TestTInstantDBBuildCommandSequence.CommandExecuteError(
  const Sender: TObject; const ACommand: TInstantDBBuildCommand;
  const Error: Exception; var RaiseError: Boolean);
begin
  Inc(FErrorEventCount);
  RaiseError := False; // skip the failing step and go on
end;

procedure TestTInstantDBBuildCommandSequence.TestOnCommandExecuteError;
var
  LSequence: TInstantDBBuildCommandSequence;
  LRaised: string;
begin
  // OnCommandExecuteError must be fired, and setting RaiseError to False
  // must let the sequence go on with the next commands.
  LSequence := TInstantDBBuildCommandSequence.Create(nil);
  try
    LSequence.Connector := FConn;
    LSequence.OnCommandExecuteError := CommandExecuteError;
    LSequence.Append(TFailingDBBuildCommand.Create(ctAddTable, FConn));
    LSequence.Append(TCountingDBBuildCommand.Create(ctAddTable, FConn));
    FErrorEventCount := 0;
    ExecutedCount := 0;
    LRaised := '';
    try
      LSequence.Execute;
    except
      on E: Exception do
        LRaised := E.Message;
    end;
    AssertEquals('Error event calls', 1, FErrorEventCount);
    AssertEquals('Unexpected exception', '', LRaised);
    AssertEquals('Commands executed after the failing one', 1, ExecutedCount);
  finally
    LSequence.Free;
  end;
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantDBBuildCommandSequence]);
{$ENDIF}

end.
