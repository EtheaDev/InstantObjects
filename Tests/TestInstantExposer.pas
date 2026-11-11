(*
 *   InstantObjects Test Suite
 *   TestInstantExposer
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
 * The Original Code is: InstantObjects Test Suite/TestMockBroker
 *
 * The Initial Developer of the Original Code is: Uberto Barbini
 *
 * Portions created by the Initial Developer are Copyright (C) 2005
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 * Nando Dessena
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantExposer;

interface

{$IFDEF LINUX64}
{$I '../InstantDefines.inc'}
{$ELSE}
{$I '..\InstantDefines.inc'}
{$ENDIF}

uses
  {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF} InstantXML, InstantPresentation, DB,
  DUnitX.TestFramework, TestModel;

type
  [TestFixture]
  TTestExposer = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    function CreateCategory(const AId, AName: string;
      const AValue: Integer): TCategory;
    procedure AssignNameField(const Exp: TDataSet);
  protected
    FConn: TInstantXMLConnector;
    FAcc: TXMLFilesAccessor;
    FExp: TInstantExposer;
    FCategory: TCategory;
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure FieldSetValue;
    procedure TestBookmarks;
    procedure TestInstantObjectRefField;
    procedure TestStoreAndRetrieveCategory;
    procedure TestStoreAndRetrieveContact;
    procedure TestStoreAndRetrievePerson;
    procedure TestStoreAndRetrievePicture;
    procedure TestStoreAndRetrieveContactPhones;
    procedure TestValidCharsRange;
    procedure TestLongStringTruncation;
    procedure TestEmptyDateAndTimeFields;
    procedure TestInsertObjectIntoEmpty;
    procedure TestOptionsAfterInsert;
    procedure TestIncludeFieldNames;
    procedure TestCancelBlobReadWrite;
  private
    FIncludeFieldNames: string;
    procedure RecordIncludeField(Sender: TObject; const FieldName: string;
      var Include: Boolean);
  end;

implementation

uses
  SysUtils, Classes, ShellAPI, InstantPersistence, Graphics;

const
  DEF_CATEG_ID = 'CATEG_ID';
  DEF_NAME = 'AName';
  DEF_NAME_UNICODE = '网站导航';
  DEF_CITY = 'Milan (€)';
  ADDRESS_STREET = 'Street';
  ADDRESS_STREET_UNICODE = '链接';
  DEF_HOME = 'Home';
  DEF_OFFICE = 'Office';
  DEF_NUM_HOME  = '012-123-45678';
  DEF_NUM_OFFICE = '012-234-56781';

{ TTestXMLBroker }

procedure TTestExposer.SetUp;
begin
  FAcc := TXMLFilesAccessor.Create(nil);
  FAcc.RootFolder := ExtractFilePath(ParamStr(0)) + 'XMLTestData';
  ClearXMLTestData(FAcc.RootFolder);
  ForceDirectories(FAcc.RootFolder);
  FConn := TInstantXMLConnector.Create(nil);
  FConn.Connection := FAcc;
  //FConn.IsDefault := True;
  FConn.UseUnicode := TestModel.TestUseUnicode;
  FExp := TInstantExposer.Create(nil);

  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
  //Create default Category
  FCategory := TCategory.Create(FConn);
  FCategory.Id := 'CAT000';
  FCategory.Name := 'Default Category';
  FCategory.Store;
end;

procedure TTestExposer.TearDown;

  function DelTree(DirName: string): Boolean;
  var
    SHFileOpStruct : TSHFileOpStruct;
  begin
    try
      Fillchar(SHFileOpStruct,Sizeof(SHFileOpStruct),0) ;
      with SHFileOpStruct do begin
        Wnd := 0;
        pFrom := PChar(ExcludeTrailingPathDelimiter(DirName) + #0);
        wFunc := FO_DELETE;
        fFlags := FOF_ALLOWUNDO;
        fFlags := fFlags or FOF_NOCONFIRMATION;
        fFlags := fFlags or FOF_SILENT;
       end;
       Result := (SHFileOperation(SHFileOpStruct) = 0) ;
    except
      Result := False;
    end;
  end;

begin
  inherited;
  FreeAndNil(FCategory);
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FExp);
  FreeAndNil(FConn);
//  DelTree(FAcc.RootFolder);
  FreeAndNil(FAcc);
end;

procedure TTestExposer.TestBookmarks;
var
  LContact: TContact;
  LPhone1, LPhone2: TPhone;
  LBookmark: TBookmark;
  LRecordCount: Integer;
  LObjectAdded: Integer;
begin
  FExp.ObjectClass := TPhone;
  FExp.Mode := amContent;
  FExp.ContainerName := 'Phones';
  LContact := TContact.Create(FConn);
  try
    LObjectAdded := 0;
    FExp.Subject := LContact;
    LRecordCount := FExp.RecordCount;

    LPhone1 := TPhone.Create(FConn);
    LPhone1.Name := DEF_HOME;
    LPhone1.Number := DEF_NUM_HOME;
    FExp.AddObject(LPhone1);
    Inc(LObjectAdded);
    AssertEquals(FExp.RecordCount, LRecordCount+LObjectAdded);

    LPhone2 := TPhone.Create(FConn);
    LPhone2.Name := DEF_OFFICE;
    LPhone2.Number := DEF_NUM_OFFICE;
    FExp.AddObject(LPhone2);
    Inc(LObjectAdded);
    AssertEquals(FExp.RecordCount, LRecordCount+LObjectAdded);

    FExp.First;
    AssertEquals(FExp.RecNo, 1);

    LBookmark := FExp.GetBookmark;
    FExp.Last;
    AssertEquals(FExp.RecNo, LRecordCount+LObjectAdded);

    FExp.GotoBookmark(LBookmark);
    AssertEquals(FExp.RecNo, 1);

    FExp.RemoveObject(LPhone1);
    Dec(LObjectAdded);
    AssertEquals(FExp.RecordCount, LRecordCount+LObjectAdded);

    FExp.RemoveObject(LPhone2);
    Dec(LObjectAdded);
    AssertEquals(FExp.RecordCount, LRecordCount+LObjectAdded);

    FExp.Close;
    AssertEquals(FExp.RecordCount, 0);
  finally
    LContact.Free;
  end;
end;

procedure TTestExposer.TestInstantObjectRefField;
var
  LField: TField;
  LCategory: TCategory;
begin
  FExp.ObjectClass := TCategory;
  LCategory := CreateCategory(DEF_CATEG_ID, 'Default Category', 0);
  try
    FExp.FieldOptions := [foThorough, foObjects];
    FExp.Mode := amObject;
    FExp.Subject := LCategory;
    LField := FExp.FindField('Self');
    AssertNotNull('Field "Self" not found', LField);
    {$IF DEFINED(WINLINUX64) OR DEFINED(USE_LARGEINT_FIELD_FOR_REF)}
    AssertEquals(LField.ClassName, 'TLargeintField');
    {$ELSE}
    AssertEquals(LField.ClassName, 'TIntegerField');
    {$IFEND}
  finally
    FreeAndNil(LCategory);
  end;
end;

procedure TTestExposer.TestStoreAndRetrieveCategory;
var
  LCategory: TCategory;
  old_id: string;
begin
  FExp.ObjectClass := TCategory;
  LCategory := CreateCategory(DEF_CATEG_ID, 'Default Category', 0);
  try
    FExp.Mode := amObject;
    FExp.Subject := LCategory;
    FExp.Edit;
    //Test Name (Unicode)
    AssignNameField(FExp);
    FExp.Post;
    old_id := LCategory.id;
  finally
    FreeAndNil(LCategory);
  end;
  AssertNull(LCategory);
  LCategory := TCategory.Retrieve(old_id, False, False, FConn);
  try
    AssertNotNull('Object not retrieved', LCategory);
    AssertEquals(old_id, LCategory.Id);
    AssertEquals(DEF_CATEG_ID, LCategory.Id);
    if not FConn.UseUnicode then
    begin
      AssertEquals(DEF_NAME, LCategory.Name);
    end
    else
    begin
      AssertEquals(DEF_NAME_UNICODE, LCategory.Name);
    end;
  finally
    FreeAndNil(LCategory);
  end;
end;

procedure TTestExposer.TestValidCharsRange;
var
  LField: TField;
begin
  // A ValidChars range like 'A..Z' must expand to every char of the range,
  // not just to the three chars 'A', '.', 'Z'.
  InstantModel.ClassMetadatas.Find('TCategory').AttributeMetadatas.
    Find('Name').ValidCharsString := 'A..Z';
  FExp.Mode := amObject;
  FExp.Subject := FCategory;
  FExp.Open;
  LField := FExp.FieldByName('Name');
  AssertTrue('A must be valid', CharInSet('A', LField.ValidChars));
  AssertTrue('M must be valid', CharInSet('M', LField.ValidChars));
  AssertTrue('Z must be valid', CharInSet('Z', LField.ValidChars));
  AssertFalse('a must not be valid', CharInSet('a', LField.ValidChars));
  AssertFalse('. must not be valid', CharInSet('.', LField.ValidChars));
end;

procedure TTestExposer.TestLongStringTruncation;
var
  LField: TField;
  LLong: string;
begin
  // A value longer than the field size must be truncated to exactly Size
  // chars, with a proper terminator (no half char, no garbage).
  LLong := StringOfChar('X', 40);
  FCategory.Name := LLong;
  FExp.Mode := amObject;
  FExp.Subject := FCategory;
  FExp.Open;
  LField := FExp.FieldByName('Name');
  AssertEquals('Field size', 30, LField.Size);
  AssertEquals('Field value', Copy(LLong, 1, LField.Size), LField.AsString);
end;

procedure TTestExposer.TestEmptyDateAndTimeFields;
var
  LPerson: TPerson;
  I: Integer;
begin
  // Date and Time fields store 4 bytes: an empty value must be reported as
  // null (reading 8 bytes picks up garbage after the value buffer)
  LPerson := TPerson.Create(FConn);
  try
    LPerson.EmploymentDate := 0;
    LPerson.BirthTime := 0;
    FExp.Mode := amObject;
    FExp.Subject := LPerson;
    FExp.Open;
    for I := 1 to 50 do
    begin
      AssertTrue('Empty date not null', FExp.FieldByName('EmploymentDate').IsNull);
      AssertTrue('Empty time not null', FExp.FieldByName('BirthTime').IsNull);
    end;
    FExp.Close;
    LPerson.EmploymentDate := EncodeDate(2026, 11, 10);
    FExp.Open;
    AssertFalse('Date null', FExp.FieldByName('EmploymentDate').IsNull);
    AssertEquals('Date value', EncodeDate(2026, 11, 10),
      FExp.FieldByName('EmploymentDate').AsDateTime);
    FExp.Close;
  finally
    LPerson.Free;
  end;
end;

procedure TTestExposer.TestInsertObjectIntoEmpty;
var
  LContact: TContact;
  LPhone: TPhone;
begin
  // InsertObject on an empty dataset (RecNo = 0) must insert the object,
  // not ignore it silently
  LContact := TContact.Create(FConn);
  try
    FExp.Mode := amContent;
    FExp.ContainerName := 'Phones';
    FExp.Subject := LContact;
    FExp.Open;
    AssertEquals('Initial records', 0, FExp.RecordCount);
    LPhone := TPhone.Create(FConn);
    LPhone.Name := 'Home';
    FExp.InsertObject(LPhone);
    AssertEquals('Records after InsertObject', 1, FExp.RecordCount);
    AssertEquals('Phones in container', 1, LContact.PhoneCount);
    FExp.Close;
  finally
    LContact.Free;
  end;
end;

procedure TTestExposer.TestOptionsAfterInsert;
var
  LContact: TContact;
  LRaised: string;
begin
  // After an Insert has been posted (or cancelled) the exposer has no
  // pending new object: Options can be changed again
  LContact := TContact.Create(FConn);
  try
    FExp.Options := [];
    FExp.Mode := amContent;
    FExp.ContainerName := 'Phones';
    FExp.Subject := LContact;
    FExp.Open;
    FExp.Insert;
    FExp.FieldByName('Name').AsString := 'Home';
    FExp.Post;
    FExp.Insert;
    FExp.Cancel;
    LRaised := '';
    try
      FExp.Options := [eoAutoApply];
    except
      on E: Exception do
        LRaised := E.Message;
    end;
    AssertEquals('Unexpected exception', '', LRaised);
    FExp.Close;
  finally
    LContact.Free;
  end;
end;

procedure TTestExposer.RecordIncludeField(Sender: TObject;
  const FieldName: string; var Include: Boolean);
begin
  FIncludeFieldNames := FIncludeFieldNames + FieldName + ';';
end;

procedure TTestExposer.TestIncludeFieldNames;
var
  LPerson: TPerson;
begin
  // The field names passed to OnIncludeField for a repeated (circular)
  // object relation must be well formed: no ".." and no leading "."
  // (TPerson.ExternalAddress -> TExternalAddress.Site_Contact -> TPerson)
  LPerson := TPerson.Create(FConn);
  try
    FIncludeFieldNames := '';
    FExp.FieldOptions := [foObjects, foThorough];
    FExp.OnIncludeField := RecordIncludeField;
    FExp.Mode := amObject;
    FExp.Subject := LPerson;
    FExp.Open;
    FExp.Close;
    AssertTrue('OnIncludeField not called for the circular relation',
      Pos('ExternalAddress.Site_Contact', FIncludeFieldNames) > 0);
    AssertEquals('Names with ".."', 0, Pos('..', FIncludeFieldNames));
    AssertTrue('Name starting with "."', (Pos(';.', FIncludeFieldNames) = 0)
      and (Copy(FIncludeFieldNames, 1, 1) <> '.'));
  finally
    FExp.OnIncludeField := nil;
    LPerson.Free;
  end;
end;

procedure TTestExposer.TestCancelBlobReadWrite;
var
  LPerson: TPerson;
  LStream: TStream;
  LData: RawByteString;
begin
  // Cancel must undo a blob changed through a bmReadWrite blob stream,
  // like it does with bmWrite
  LPerson := TPerson.Create(FConn);
  try
    LPerson._Picture.AsString := 'ABC';
    FExp.Mode := amObject;
    FExp.Subject := LPerson;
    FExp.Open;
    FExp.Edit;
    LStream := FExp.CreateBlobStream(FExp.FieldByName('Picture'), bmReadWrite);
    try
      LData := 'XYZ';
      LStream.Position := 0;
      LStream.WriteBuffer(LData[1], Length(LData));
    finally
      LStream.Free;
    end;
    AssertEquals('Blob written', 'XYZ', LPerson._Picture.AsString);
    FExp.Cancel;
    AssertEquals('Blob after Cancel', 'ABC', LPerson._Picture.AsString);
    FExp.Close;
  finally
    LPerson.Free;
  end;
end;

procedure TTestExposer.TestStoreAndRetrieveContact;
var
  LContact: TContact;
  old_id: string;
  Field: TField;
begin
  FExp.ObjectClass := TContact;
  LContact := TContact.Create(FConn);
  try
    FExp.Subject := LContact;
    FExp.Edit;
    //Test Name (Unicode)
    AssignNameField(FExp);
    //Test Address.City (Unicode)
    Field := FExp.FieldByName('Address.City');
    Field.Value := DEF_CITY;
    AssertEquals(DEF_CITY, LContact.Address.City);
    //Test Address.Street (Unicode)
    Field := FExp.FieldByName('Address.Street');
    if not FConn.UseUnicode then
    begin
      Field.Value := ADDRESS_STREET;
      AssertEquals(ADDRESS_STREET, LContact.Address.Street);
    end
    else
    begin
      Field.Value := ADDRESS_STREET_UNICODE;
      AssertEquals(ADDRESS_STREET_UNICODE, LContact.Address.Street);
    end;

    FExp.Post;
    if not FConn.UseUnicode then
    begin
      AssertEquals(DEF_NAME, LContact.Name);
      AssertEquals(DEF_CITY, LContact.Address.City);
      AssertEquals(ADDRESS_STREET, LContact.Address.Street);
    end
    else
    begin
      AssertEquals(DEF_NAME_UNICODE, LContact.Name);
      AssertEquals(DEF_CITY, LContact.Address.City);
      AssertEquals(ADDRESS_STREET_UNICODE, LContact.Address.Street);
    end;
    old_id := LContact.id;
  finally
    FreeAndNil(LContact);
  end;
  AssertNull(LContact);
  LContact := TContact.Retrieve(old_id, False, False, FConn);
  try
    AssertNotNull('Object not retrieved', LContact);
    AssertEquals(old_id, LContact.Id);
    if not FConn.UseUnicode then
    begin
      AssertEquals(DEF_NAME, LContact.Name);
      AssertEquals(DEF_CITY, LContact.Address.City);
      AssertEquals(ADDRESS_STREET, LContact.Address.Street);
    end
    else
    begin
      AssertEquals(DEF_NAME_UNICODE, LContact.Name);
      AssertEquals(DEF_CITY, LContact.Address.City);
      AssertEquals(ADDRESS_STREET_UNICODE, LContact.Address.Street);
    end;
    AssertNotNull(LContact.Address);
  finally
    FreeAndNil(LContact);
  end;
end;

procedure TTestExposer.AssignNameField(const Exp: TDataSet);
var
  Field: TField;
begin
  Field := FExp.FieldByName('Name');
  if not FConn.UseUnicode then
  begin
    Field.Value := DEF_NAME;
    AssertEquals(DEF_NAME, Field.Value);
  end
  else
  begin
    Field.Value := DEF_NAME_UNICODE;
    AssertEquals(DEF_NAME_UNICODE, Field.Value);
  end;
end;

function TTestExposer.CreateCategory(const AId, AName: string;
  const AValue: Integer): TCategory;
begin
  Result := TCategory.Create(FConn);
  Result.Id := AId;
  Result.Name := AName;
  Result.Value := AValue;
end;

procedure TTestExposer.FieldSetValue;
var
  LCategory: TCategory;
begin
  FExp.ObjectClass := TCategory;
  LCategory := TCategory.Create(FConn);
  try
    LCategory.Name := DEF_NAME;
    FExp.Subject := LCategory;
    FExp.Edit;
    //Test Name (Unicode)
    AssignNameField(FExp);
  finally
    FreeAndNil(LCategory);
  end;
end;

procedure TTestExposer.TestStoreAndRetrieveContactPhones;
var
  LContact: TContact;
  old_id: string;
  DataSetField: TDataSetField;
  Field: TField;
begin
  FExp.ObjectClass := TContact;
  LContact := TContact.Create(FConn);
  try
    FExp.Subject := LContact;
    FExp.Edit;
    //Test Name (Unicode)
    AssignNameField(FExp);
    DataSetField := FExp.FieldByName('Phones') as TDataSetField;
    DataSetField.NestedDataSet.Append;
    Field := DataSetField.NestedDataSet.FieldByName('Name');
    Field.Value := DEF_HOME;
    Field := DataSetField.NestedDataSet.FieldByName('Number');
    Field.Value := DEF_NUM_HOME;
    DataSetField.NestedDataSet.Post;
    AssertEquals(1, LContact.PhoneCount);
    DataSetField.NestedDataSet.Append;
    DataSetField.NestedDataSet.FieldByName('Name').Value := DEF_OFFICE;
    DataSetField.NestedDataSet.FieldByName('Number').Value := DEF_NUM_OFFICE;
    DataSetField.NestedDataSet.Post;
    AssertEquals(2, LContact.PhoneCount);
    FExp.FieldByName('MainPhoneNumber').AsString := DEF_NUM_HOME;
    FExp.Post;
    AssertEquals(2, LContact.PhoneCount);
    AssertEquals(DEF_HOME, LContact.Phones[0].Name);
    AssertEquals(DEF_NUM_HOME, LContact.Phones[0].Number);
    AssertEquals(DEF_OFFICE, LContact.Phones[1].Name);
    AssertEquals(DEF_NUM_OFFICE, LContact.Phones[1].Number);
    old_id := LContact.id;
  finally
    FreeAndNil(LContact);
  end;
  AssertNull(LContact);
  LContact := TContact.Retrieve(old_id, False, False, FConn);
  try
    AssertNotNull('Object not retrieved', LContact);
    AssertEquals(old_id, LContact.Id);
    if not FConn.UseUnicode then
      AssertEquals(DEF_NAME, LContact.Name)
    else
      AssertEquals(DEF_NAME_UNICODE, LContact.Name);
    AssertNotNull(LContact.Address);
    AssertEquals(2, LContact.PhoneCount);
    AssertEquals(DEF_HOME, LContact.Phones[0].Name);
    AssertEquals(DEF_NUM_HOME, LContact.Phones[0].Number);
    AssertEquals(DEF_OFFICE, LContact.Phones[1].Name);
    AssertEquals(DEF_NUM_OFFICE, LContact.Phones[1].Number);
  finally
    FreeAndNil(LContact);
  end;
end;

procedure TTestExposer.TestStoreAndRetrievePerson;
var
  p: TPerson;
  old_id: string;
  Field: TField;
  LBirthDate: TDateTime;
begin
  FExp.ObjectClass := TPerson;
  p := TPerson.Create(FConn);
  try
    FExp.Subject := p;
    FExp.Edit;
    //Test Name (Unicode)
    AssignNameField(FExp);
    //Test particular Date
    LBirthDate := EncodeDate(1974, 09, 30);
    Field := FExp.FieldByName('BirthDate');
    Field.Value := LBirthDate;
    AssertEquals(LBirthDate, p.BirthDate);
    FExp.Post;
    old_id := p.id;
  finally
    FreeAndNil(p);
  end;
  AssertNull(p);
  p := TPerson.Retrieve(old_id, False, False, FConn);
  try
    AssertNotNull('Object not retrieved', p);
    AssertEquals(old_id, p.Id);
    AssertEquals(LBirthDate, p.BirthDate);
  finally
    FreeAndNil(p);
  end;
end;

procedure TTestExposer.TestStoreAndRetrievePicture;
var
  LPerson: TPerson;
  Field: TField;
  BlobContentBefore, BlobContentAfter: string;
begin
  FExp.ObjectClass := TPerson;
  LPerson := TPerson.Create(FConn);
  try
    FExp.Subject := LPerson;
    FExp.Edit;
    Field := FExp.FieldByName('Name');
    if not FConn.UseUnicode then
    begin
      Field.Value := DEF_NAME;
      AssertEquals(DEF_NAME, LPerson.Name);
    end
    else
    begin
      Field.Value := DEF_NAME_UNICODE;
      AssertEquals(DEF_NAME_UNICODE, LPerson.Name);
    end;
    Field := FExp.FieldByName('Picture');
    AssertTrue(Field is TBlobField);
    TBlobField(Field).LoadFromFile(ExtractFilePath(ParamStr(0)) + 'Picture.bmp');
    BlobContentBefore := TBlobField(Field).AsString;
    AssertTrue(BlobContentBefore <> '');
    LPerson.Picture := BlobContentBefore;
    BlobContentAfter := TBlobField(Field).AsString;
    AssertTrue(BlobContentBefore = BlobContentAfter);
    FExp.Post;
  finally
    FreeAndNil(LPerson);
  end;
end;

initialization
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TTestExposer]);
{$ENDIF}
end.

