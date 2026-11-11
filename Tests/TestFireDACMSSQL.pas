(*
 *   InstantObjects Test Suite
 *   TestFireDACMSSQL - integration tests with the FireDAC broker on MS SQL Server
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
 * The Original Code is: InstantObjects Test Suite/TestFireDACMSSQL
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestFireDACMSSQL;

{
  The tests need a SQL Server database. Connection parameters can be changed
  with these environment variables (defaults in brackets):
    IO_TEST_MSSQL_SERVER    [localhost\SQLEXPRESS01]
    IO_TEST_MSSQL_DATABASE  [IO_TEST]
  Windows authentication is used. THE DATABASE IS REBUILT BY THE TESTS.
}

interface

uses
  System.SysUtils, System.Classes,
  FireDAC.Comp.Client,
  InstantPersistence, InstantFireDAC,
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestFireDACMSSQL = class
  private
    FConnection: TFDConnection;
    FConnector: TInstantFireDACConnector;
  protected
    // Called before building the database: descendants can change the
    // connector settings
    procedure ConfigureConnector; virtual;
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestStoreAndRetrieve;
    [Test]
    procedure TestEvolveAfterBuildHasNoCommands;
    [Test]
    procedure TestExternalLinksAfterIdChange;
    [Test]
    procedure TestStatementCacheNestedParts;
    [Test]
    procedure TestQueries;
    [Test]
    procedure TestVirtualContainerRead;
    [Test]
    procedure TestVirtualContainerAfterDelete;
    [Test]
    procedure TestDateTimeColumnTypes;
    [Test]
    procedure TestTimeStampStoreAndRetrieve;
    [Test]
    procedure TestEvolveDateTimeColumnToTimeStamp;
  end;

  // Same tests with delimited identifiers ([Name] on MS SQL Server)
  [TestFixture]
  TTestFireDACMSSQLDelimited = class(TTestFireDACMSSQL)
  protected
    procedure ConfigureConnector; override;
  end;

implementation

uses
  System.Variants, System.DateUtils,
  InstantMetadata, InstantDBBuild, InstantDBEvolution, TestModel, VirtualModel;

function EnvOrDefault(const AName, ADefault: string): string;
begin
  Result := GetEnvironmentVariable(AName);
  if Result = '' then
    Result := ADefault;
end;

{ TTestFireDACMSSQL }

procedure TTestFireDACMSSQL.SetupFixture;
begin
  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  // classes with a virtual container (metadata read from VirtualModel.pas)
  LoadVirtualModel(ExtractFilePath(ParamStr(0)) + 'VirtualModel.pas');

  FConnection := TFDConnection.Create(nil);
  FConnection.LoginPrompt := False;
  FConnection.Params.DriverID := 'MSSQL';
  FConnection.Params.Values['Server'] :=
    EnvOrDefault('IO_TEST_MSSQL_SERVER', 'localhost\SQLEXPRESS01');
  FConnection.Params.Database :=
    EnvOrDefault('IO_TEST_MSSQL_DATABASE', 'IO_TEST');
  FConnection.Params.Values['OSAuthent'] := 'Yes';
  FConnection.Params.Values['ODBCAdvanced'] := 'TrustServerCertificate=yes';

  FConnector := TInstantFireDACConnector.Create(nil);
  FConnector.Connection := FConnection;
  FConnector.UseUnicode := True;
  ConfigureConnector;
  FConnector.BuildDatabase(InstantModel);
  FConnector.Connect;
end;

procedure TTestFireDACMSSQL.ConfigureConnector;
begin
end;

procedure TTestFireDACMSSQL.TearDownFixture;
begin
  if Assigned(FConnector) then
    FConnector.Disconnect;
  FreeAndNil(FConnector);
  FreeAndNil(FConnection);
  InstantModel.ClassMetadatas.Clear;
end;

procedure TTestFireDACMSSQL.TestStoreAndRetrieve;
var
  LCategory: TCategory;
  LContact: TContact;
  LId: string;
begin
  LCategory := TCategory.Create(FConnector);
  try
    LCategory.Id := 'CAT000';
    LCategory.Name := 'Default Category';
    LCategory.Store;
  finally
    LCategory.Free;
  end;
  LContact := TContact.Create(FConnector);
  try
    LContact.Name := 'Mario Rossi';
    LContact.Address.City := 'Milano'; // TContact.BeforeStore copies it to City
    LContact.Store;
    LId := LContact.Id;
  finally
    LContact.Free;
  end;
  LContact := TContact.Retrieve(LId, False, False, FConnector);
  try
    Assert.IsNotNull(LContact, 'Contact not retrieved');
    Assert.AreEqual('Mario Rossi', LContact.Name);
    Assert.AreEqual('Milano', LContact.City);
    Assert.AreEqual('Default Category', LContact.Category.Name);
  finally
    LContact.Free;
  end;
end;

procedure TTestFireDACMSSQL.TestEvolveAfterBuildHasNoCommands;
var
  LEvolver: TInstantDBEvolver;
  LCommands: TStringList;
  I: Integer;
begin
  // Right after building the database from the model, the database scheme
  // read back by the catalog must match the model: evolving must not
  // generate any command
  LEvolver := TInstantDBEvolver.Create(nil);
  LCommands := TStringList.Create;
  try
    LEvolver.Connector := FConnector;
    LEvolver.TargetModel := InstantModel;
    LEvolver.BuildCommandSequence;
    for I := 0 to LEvolver.CommandSequence.Count - 1 do
      LCommands.Add(LEvolver.CommandSequence[I].Description);
    Assert.AreEqual(0, LEvolver.CommandSequence.Count,
      'Unexpected evolution commands:' + sLineBreak + LCommands.Text);
  finally
    LCommands.Free;
    LEvolver.Free;
  end;
end;

procedure TTestFireDACMSSQL.TestExternalLinksAfterIdChange;
var
  LContact: TContact;
  LProject: TProject;

  function LinkCount(const ATable, AParentId: string): Integer;
  begin
    Result := FConnection.ExecSQLScalar(
      'SELECT COUNT(*) FROM ' + ATable + ' WHERE ParentId = :P', [AParentId]);
  end;

begin
  // Changing the Id of a stored object with external containers: the link
  // records of the old Id must be replaced, not left orphaned
  LContact := TContact.Create(FConnector);
  try
    LContact.Id := 'IDCHG_OLD';
    LContact.Name := 'Id change';
    LProject := TProject.Create(FConnector);
    LProject.Name := 'Project';
    LContact.AddProject(LProject);
    LProject.Free;
    LContact.AddExternalPart(TExternalPhone.Create(FConnector));
    LContact.Store;
    Assert.AreEqual(1, LinkCount('Contact_Projects', 'IDCHG_OLD'), 'Projects');
    Assert.AreEqual(1, LinkCount('Contact_ExternalPhones', 'IDCHG_OLD'), 'Phones');

    LContact.Id := 'IDCHG_NEW';
    LContact.Store;
    Assert.AreEqual(0, LinkCount('Contact_Projects', 'IDCHG_OLD'),
      'Orphan project links');
    Assert.AreEqual(1, LinkCount('Contact_Projects', 'IDCHG_NEW'),
      'Project links of the new Id');
    Assert.AreEqual(0, LinkCount('Contact_ExternalPhones', 'IDCHG_OLD'),
      'Orphan external phones');
    Assert.AreEqual(1, LinkCount('Contact_ExternalPhones', 'IDCHG_NEW'),
      'External phones of the new Id');
  finally
    LContact.Free;
  end;
end;

procedure TTestFireDACMSSQL.TestStatementCacheNestedParts;
var
  LRoot, LChild, LGrandChild: TProject;
  LRootId: string;
  LRaised: string;
begin
  // With the statement cache enabled, removing a sub project (a recursive
  // external Parts on the same link table) must work: the nested statements
  // must not close the dataset still used by the outer loop
  FConnector.Broker.StatementCacheCapacity := 50;
  try
    LRoot := TProject.Create(FConnector);
    try
      LRoot.Name := 'Root';
      LChild := TProject.Create(FConnector);
      LChild.Name := 'Child';
      LGrandChild := TProject.Create(FConnector);
      LGrandChild.Name := 'GrandChild';
      LChild.AddSubProject(LGrandChild);
      LRoot.AddSubProject(LChild);
      LRoot.Store;
      LRootId := LRoot.Id;
    finally
      LRoot.Free;
    end;
    LRoot := TProject.Retrieve(LRootId, False, False, FConnector);
    try
      Assert.AreEqual(1, LRoot.SubProjectCount, 'Sub projects');
      LRoot.DeleteSubProject(0);
      LRaised := '';
      try
        LRoot.Store;
      except
        on E: Exception do
          LRaised := E.ClassName + ': ' + E.Message;
      end;
      Assert.AreEqual('', LRaised, 'Store with statement cache');
    finally
      LRoot.Free;
    end;
  finally
    FConnector.Broker.StatementCacheCapacity := 0;
  end;
end;

procedure TTestFireDACMSSQL.TestQueries;

  function Count(const ACommand: string): Integer;
  var
    LQuery: TInstantQuery;
  begin
    LQuery := FConnector.CreateQuery;
    try
      LQuery.Command := ACommand;
      LQuery.Open;
      Result := LQuery.ObjectCount;
      LQuery.Close;
    finally
      LQuery.Free;
    end;
  end;

var
  LCategory: TCategory;
  LCompany: TCompany;
  LPerson: TPerson;
begin
  // IQL translated to SQL and executed on MS SQL Server
  LCategory := TCategory.Create(FConnector);
  try
    LCategory.Id := 'QRYCAT';
    LCategory.Name := 'Query category';
    LCategory.Value := 5;
    LCategory.Store;
  finally
    LCategory.Free;
  end;
  LCompany := TCompany.Create(FConnector);
  try
    LCompany.Id := 'QRYCOMP';
    LCompany.Name := 'Company without employees';
    LCompany.Store;
  finally
    LCompany.Free;
  end;
  LPerson := TPerson.Create(FConnector);
  try
    LPerson.Name := 'Employee';
    LPerson.Address.City := 'San Diego';
    LPerson.Store;
  finally
    LPerson.Free;
  end;
  // path with join
  Assert.IsTrue(Count('SELECT * FROM ANY TContact WHERE Category.Name = ' +
    '''Default Category''') > 0, 'Path');
  // unary minus after an additive operator
  Assert.AreEqual(1, Count('SELECT * FROM TCategory WHERE Value + -1 = 4 ' +
    'AND Id = ''QRYCAT'''), 'Unary minus');
  // NOT EXISTS with a subquery
  Assert.AreEqual(1, Count('SELECT * FROM TCompany WHERE Id = ''QRYCOMP'' ' +
    'AND NOT EXISTS(SELECT * FROM TPerson WHERE City = ''San Diego'' ' +
    'USING Employer)'), 'NOT EXISTS');
end;

function CreateInvoiceWithLines(AConnector: TInstantConnector;
  const AId: string; ALineCount: Integer): string;
var
  LInvoice: TVInvoice;
  LLine: TVInvoiceLine;
  I: Integer;
begin
  LInvoice := TVInvoice.Create(AConnector);
  try
    LInvoice.Id := AId;
    LInvoice.Description := 'Invoice ' + AId;
    LInvoice.Store;
    for I := 1 to ALineCount do
    begin
      LLine := TVInvoiceLine.Create(AConnector);
      try
        LLine.Id := AId + '_L' + IntToStr(I);
        LLine.Invoice := LInvoice;
        LLine.Product := 'Product ' + IntToStr(I);
        LLine.Quantity := I;
        LLine.Store;
      finally
        LLine.Free;
      end;
    end;
    Result := LInvoice.Id;
  finally
    LInvoice.Free;
  end;
end;

procedure TTestFireDACMSSQL.TestVirtualContainerRead;
var
  LInvoice: TVInvoice;
  LProducts: string;
  I: Integer;
begin
  // The items of a virtual container are the details whose reference
  // points to the master: they are read with a query on the detail table
  CreateInvoiceWithLines(FConnector, 'VINV1', 3);
  LInvoice := TVInvoice.Retrieve('VINV1', False, True, FConnector) as TVInvoice;
  try
    Assert.IsNotNull(LInvoice, 'Invoice not retrieved');
    Assert.AreEqual(3, LInvoice.LineCount, 'Lines');
    LProducts := '';
    for I := 0 to LInvoice.LineCount - 1 do
    begin
      Assert.AreEqual('VINV1', LInvoice.Lines[I].Invoice.Id, 'Line master');
      LProducts := LProducts + LInvoice.Lines[I].Product + ';';
    end;
    // order set by TVInvoice.GetDetailsStatementValues: product descending
    Assert.AreEqual('Product 3;Product 2;Product 1;', LProducts, 'Lines order');
  finally
    LInvoice.Free;
  end;
end;

procedure TTestFireDACMSSQL.TestVirtualContainerAfterDelete;
var
  LInvoice: TVInvoice;
  LLine: TVInvoiceLine;
begin
  // Disposing a detail removes it from the virtual container: there is no
  // list of Ids in the master to update
  CreateInvoiceWithLines(FConnector, 'VINV2', 3);
  LLine := TVInvoiceLine.Retrieve('VINV2_L2', False, False, FConnector) as TVInvoiceLine;
  try
    Assert.IsNotNull(LLine, 'Line not retrieved');
    LLine.Dispose;
  finally
    LLine.Free;
  end;
  LInvoice := TVInvoice.Retrieve('VINV2', False, True, FConnector) as TVInvoice;
  try
    Assert.AreEqual(2, LInvoice.LineCount, 'Lines after delete');
  finally
    LInvoice.Free;
  end;
end;

// DATA_TYPE(DATETIME_PRECISION) of a column, e.g. 'datetime2(7)'
function ColumnType(AConnection: TFDConnection;
  const ATable, AColumn: string): string;
begin
  Result := VarToStr(AConnection.ExecSQLScalar(
    'SELECT DATA_TYPE + ''('' + CAST(DATETIME_PRECISION AS VARCHAR) + '')'' ' +
    'FROM INFORMATION_SCHEMA.COLUMNS ' +
    'WHERE TABLE_NAME = :T AND COLUMN_NAME = :C', [ATable, AColumn]));
end;

function ContactTable: string;
begin
  Result := InstantModel.ClassMetadatas.Find('TContact').TableName;
end;

procedure TTestFireDACMSSQL.TestDateTimeColumnTypes;
begin
  // On MS SQL Server a TimeStamp attribute is stored in a DATETIME2(7)
  // column, a DateTime attribute in a DATETIME2(3) column
  Assert.AreEqual('datetime2(7)', ColumnType(FConnection, ContactTable,
    'ObjectTimeStamp'), 'TimeStamp');
  Assert.AreEqual('datetime2(3)', ColumnType(FConnection,
    InstantModel.ClassMetadatas.Find('TPerson').TableName, 'BirthDate'),
    'DateTime');
end;

procedure TTestFireDACMSSQL.TestTimeStampStoreAndRetrieve;
var
  LContact: TContact;
  LId: string;
  LStored: TDateTime;
  LDbMilliseconds: Integer;
begin
  // ObjectTimeStamp (set by TContact.BeforeStore) is stored and read back
  // with its milliseconds
  LContact := TContact.Create(FConnector);
  try
    LContact.Name := 'Time stamped';
    LContact.Store;
    LId := LContact.Id;
    LStored := LContact.ObjectTimeStamp;
  finally
    LContact.Free;
  end;
  Assert.IsTrue(LStored > 0, 'ObjectTimeStamp not set');
  LDbMilliseconds := FConnection.ExecSQLScalar(
    'SELECT DATEPART(ms, ObjectTimeStamp) FROM ' + ContactTable +
    ' WHERE Id = :I', [LId]);
  Assert.AreEqual(Integer(MilliSecondOf(LStored)), LDbMilliseconds,
    'Milliseconds in the database');
  LContact := TContact.Retrieve(LId, False, True, FConnector);
  try
    Assert.IsNotNull(LContact, 'Contact not retrieved');
    Assert.AreEqual(Int64(0), MilliSecondsBetween(LStored,
      LContact.ObjectTimeStamp), 'ObjectTimeStamp read back');
  finally
    LContact.Free;
  end;
end;

procedure TTestFireDACMSSQL.TestEvolveDateTimeColumnToTimeStamp;
var
  LEvolver: TInstantDBEvolver;
  LCommands: string;
  I: Integer;
begin
  // A TimeStamp attribute stored in a DATETIME column (for example an
  // attribute changed from DateTime to TimeStamp) is evolved to DATETIME2(7);
  // after the evolution there is nothing left to evolve
  FConnection.ExecSQL('ALTER TABLE ' + ContactTable +
    ' ALTER COLUMN ObjectTimeStamp DATETIME NULL');
  Assert.AreEqual('datetime(3)', ColumnType(FConnection, ContactTable,
    'ObjectTimeStamp'), 'Column before the evolution');
  LEvolver := TInstantDBEvolver.Create(nil);
  try
    LEvolver.Connector := FConnector;
    LEvolver.TargetModel := InstantModel;
    LEvolver.BuildCommandSequence;
    LCommands := '';
    for I := 0 to LEvolver.CommandSequence.Count - 1 do
      LCommands := LCommands + LEvolver.CommandSequence[I].Description +
        sLineBreak;
    Assert.IsTrue(Pos('ObjectTimeStamp', LCommands) > 0,
      'No command for ObjectTimeStamp:' + sLineBreak + LCommands);
    LEvolver.CommandSequence.Execute;
    Assert.AreEqual('datetime2(7)', ColumnType(FConnection, ContactTable,
      'ObjectTimeStamp'), 'Column after the evolution');

    LEvolver.BuildCommandSequence;
    LCommands := '';
    for I := 0 to LEvolver.CommandSequence.Count - 1 do
      LCommands := LCommands + LEvolver.CommandSequence[I].Description +
        sLineBreak;
    Assert.AreEqual(0, LEvolver.CommandSequence.Count,
      'Commands after the evolution:' + sLineBreak + LCommands);
  finally
    LEvolver.Free;
  end;
end;

{ TTestFireDACMSSQLDelimited }

procedure TTestFireDACMSSQLDelimited.ConfigureConnector;
begin
  inherited;
  FConnector.UseDelimitedIdents := True;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestFireDACMSSQL);
  TDUnitX.RegisterTestFixture(TTestFireDACMSSQLDelimited);

end.
