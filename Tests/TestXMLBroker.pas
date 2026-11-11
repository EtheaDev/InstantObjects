(*
 *   InstantObjects Test Suite
 *   TestMockBroker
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

unit TestXMLBroker;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses
  {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF} InstantXML,
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestXMLBroker = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
  protected
    FConn: TInstantXMLConnector;
    FAcc: TXMLFilesAccessor;
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestStoreAndRetrieveContact;
    procedure TestOrderBy;
    procedure TestDisposeAfterIdChange;
    procedure TestDisposeLockedFile;
    procedure TestTimeStampStoreAndRetrieve;
    procedure TestInsertDuplicateIdRaises;
    procedure TestChangeIdToExistingRaises;
  end;

implementation

uses
  System.Classes, System.DateUtils,
  SysUtils, ShellAPI, InstantPersistence, TestModel;

{ TTestXMLBroker }

procedure TTestXMLBroker.SetUp;
begin
  FAcc := TXMLFilesAccessor.Create(nil);
  FAcc.RootFolder := ExtractFilePath(ParamStr(0)) + 'XMLDB';
  ForceDirectories(FAcc.RootFolder);
  FConn := TInstantXMLConnector.Create(nil);
  FConn.Connection := FAcc;
  FConn.UseUnicode := TestModel.TestUseUnicode;

  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));
end;

procedure TTestXMLBroker.TearDown;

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
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FConn);
  DelTree(FAcc.RootFolder);
  FreeAndNil(FAcc);
end;

procedure TTestXMLBroker.TestDisposeAfterIdChange;
var
  LCat: TCategory;
begin
  // Dispose must delete the stored file (PersistentId), also when the Id
  // has been changed in memory
  LCat := TCategory.Create(FConn);
  try
    LCat.Id := 'DISP1';
    LCat.Name := 'ToDispose';
    LCat.Store;
    LCat.Id := 'DISP1NEW';
    LCat.Dispose;
  finally
    LCat.Free;
  end;
  AssertFalse('Stored file still exists', FileExists(
    FAcc.GetObjectFileName('Categories', 'TCategory', 'DISP1')));
end;

procedure TTestXMLBroker.TestDisposeLockedFile;
var
  LCat: TCategory;
  LLock: TFileStream;
  LRaised: Boolean;
begin
  // If the file cannot be deleted, Dispose must fail (not report success
  // leaving the object in the storage)
  LCat := TCategory.Create(FConn);
  try
    LCat.Id := 'DISP2';
    LCat.Name := 'Locked';
    LCat.Store;
    LLock := TFileStream.Create(FAcc.GetObjectFileName('Categories',
      'TCategory', 'DISP2'), fmOpenRead or fmShareExclusive);
    try
      LRaised := False;
      try
        LCat.Dispose;
      except
        LRaised := True;
      end;
    finally
      LLock.Free;
    end;
    AssertTrue('Dispose did not fail', LRaised);
    AssertTrue('Object no longer persistent', LCat.IsPersistent);
  finally
    LCat.Free;
  end;
end;

procedure TTestXMLBroker.TestOrderBy;
var
  c1, c2: TContact;
  t: TPhone;
  LQuery: TInstantQuery;
begin

  c1 := TContact.Create(FConn);
  try
    c1.Name := 'ZZTop';
    c1.Address.City := 'Dallas';
    t := TPhone.Create(FConn);
    t.Name := 'Home';
    t.Number := '012 12345678';
    c1.AddPhone(t);
    AssertEquals(1, c1.PhoneCount);
    t := TPhone.Create(FConn);
    t.Name := 'Office';
    t.Number := '012 23456781';
    c1.AddPhone(t);
    AssertEquals(2, c1.PhoneCount);
    c1.Store;
  finally
    FreeAndNil(c1);
  end;

  c2 := TContact.Create(FConn);
  try
    c2.Name := 'Aaronson';
    c2.Address.City := 'Las Vegas';
    t := TPhone.Create(FConn);
    t.Name := 'Home';
    t.Number := '012 12345678';
    c2.AddPhone(t);
    AssertEquals(1, c2.PhoneCount);
    t := TPhone.Create(FConn);
    t.Name := 'Office';
    t.Number := '012 23456781';
    c2.AddPhone(t);
    AssertEquals(2, c2.PhoneCount);
    c2.Store;
  finally
    FreeAndNil(c2);
  end;

  LQuery := FConn.CreateQuery;
  try
    LQuery.Command := 'select * from TContact order by Name';
    LQuery.Open;
    AssertEquals(LQuery.ObjectCount, 2);
    AssertEquals((LQuery.Objects[0] as TContact).Name, 'Aaronson');
    LQuery.Close;

    LQuery.Command := 'select * from TContact order by Name desc';
    LQuery.Open;
    AssertEquals(LQuery.ObjectCount, 2);
    AssertEquals((LQuery.Objects[0] as TContact).Name, 'ZZTop');
    LQuery.Close;
  finally
    FreeAndNil(LQuery);
  end;
end;

procedure TTestXMLBroker.TestInsertDuplicateIdRaises;
var
  LCat: TCategory;
begin
  // Storing a new object with the Id of an object already stored is a key
  // violation, as with the SQL brokers: the stored object must not be
  // overwritten
  LCat := TCategory.Create(FConn);
  try
    LCat.Id := 'DUP1';
    LCat.Name := 'Original';
    LCat.Store;
  finally
    LCat.Free;
  end;
  LCat := TCategory.Create(FConn);
  try
    LCat.Id := 'DUP1';
    LCat.Name := 'Duplicate';
    Assert.WillRaise(
      procedure begin
        LCat.Store;
      end, EInstantKeyViolation, 'Insert with an existing Id');
  finally
    LCat.Free;
  end;
  LCat := TCategory.Retrieve('DUP1', False, True, FConn);
  try
    AssertNotNull('Stored object lost', LCat);
    AssertEquals('Stored object overwritten', 'Original', LCat.Name);
  finally
    LCat.Free;
  end;
end;

procedure TTestXMLBroker.TestChangeIdToExistingRaises;
var
  LCatA, LCatB: TCategory;
begin
  // Changing the Id of a stored object to the Id of another stored object is
  // a key violation too
  LCatA := TCategory.Create(FConn);
  LCatB := TCategory.Create(FConn);
  try
    LCatA.Id := 'CHG_A';
    LCatA.Name := 'A';
    LCatA.Store;
    LCatB.Id := 'CHG_B';
    LCatB.Name := 'B';
    LCatB.Store;
    LCatB.Id := 'CHG_A';
    Assert.WillRaise(
      procedure begin
        LCatB.Store;
      end, EInstantKeyViolation, 'Id changed to an existing Id');
  finally
    LCatB.Free;
    LCatA.Free;
  end;
end;

procedure TTestXMLBroker.TestTimeStampStoreAndRetrieve;
var
  c: TContact;
  LId: string;
  LStored: TDateTime;
begin
  // A TimeStamp attribute (TContact.ObjectTimeStamp, set by BeforeStore) is
  // stored and read back with its milliseconds
  c := TContact.Create(FConn);
  try
    c.Name := 'Time stamped';
    c.Store;
    LId := c.Id;
    LStored := c.ObjectTimeStamp;
  finally
    c.Free;
  end;
  AssertTrue('ObjectTimeStamp not set', LStored > 0);
  c := TContact.Retrieve(LId, False, True, FConn);
  try
    AssertNotNull('Object not retrieved', c);
    AssertEquals('Milliseconds', MilliSecondOf(LStored),
      MilliSecondOf(c.ObjectTimeStamp));
    AssertEquals('ObjectTimeStamp', 0,
      MilliSecondsBetween(LStored, c.ObjectTimeStamp));
  finally
    c.Free;
  end;
end;

procedure TTestXMLBroker.TestStoreAndRetrieveContact;
const
  DEF_NAME = 'Mike ''Artù''';
  DEF_NAME_UNICODE = '网站导航';
  DEF_CITY = 'Milan (€)';
var
  c: TContact;
  old_id: string;
  t: TPhone;
begin
  c := TContact.Create(FConn);
  try
    if FConn.UseUnicode then
      c.Name := DEF_NAME_UNICODE
    else
      c.Name := DEF_NAME;
    c.Address.City := DEF_CITY;
    t := TPhone.Create(FConn);
    t.Name := 'Home';
    t.Number := '012 12345678';
    c.AddPhone(t);
    AssertEquals(1, c.PhoneCount);
    t := TPhone.Create(FConn);
    t.Name := 'Office';
    t.Number := '012 23456781';
    c.AddPhone(t);
    AssertEquals(2, c.PhoneCount);
    c.Store();
    old_id := c.id;
  finally
    FreeAndNil(c);
  end;
  AssertNull(c);
  c := TContact.Retrieve(old_id, False, False, FConn);
  try
    AssertNotNull('Object not retrieved', c);
    AssertEquals(old_id, c.Id);
    if FConn.UseUnicode then
      AssertEquals(DEF_NAME_UNICODE, c.Name)
    else
      AssertEquals(DEF_NAME, c.Name);
    AssertEquals(DEF_CITY, c.Address.City);
    AssertNotNull(c.Address);
    AssertEquals(2, c.PhoneCount);
  finally
    FreeAndNil(c);
  end;
end;

initialization
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TTestXMLBroker]);
{$ENDIF}
end.

