(*
 *   InstantObjects Test Suite
 *   TestInstantPump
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
 * The Original Code is: InstantObjects Test Suite/TestInstantPump
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit TestInstantPump;

{$IFDEF LINUX64}
{$I '../../InstantDefines.inc'}
{$ELSE}
{$I '..\..\InstantDefines.inc'}
{$ENDIF}

interface

uses {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF}
  InstantPersistence, InstantMetadata, InstantXML, InstantMock, InstantPump,
  TestModel, DUnitX.TestFramework;

type
  [TestFixture]
  TestTInstantPump = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  private
    FAcc: TXMLFilesAccessor;
    FSource: TInstantXMLConnector;
    FDest: TInstantMockConnector;
    FModel: TInstantModel;
    FDestCachedAfterPump: Integer;
    procedure AfterPump(Sender: TObject; Scheme: TInstantScheme);
  public
    [Setup]
    procedure SetUp; override;
    [TearDown]
    procedure TearDown; override;
  published
    [Test]
    procedure TestPumpReleasesDestObjects;
  end;

implementation

uses
  SysUtils, ShellAPI;

const
  CategoryCount = 3;

procedure TestTInstantPump.SetUp;
var
  I: Integer;
  LCategory: TCategory;
begin
  FAcc := TXMLFilesAccessor.Create(nil);
  FAcc.RootFolder := ExtractFilePath(ParamStr(0)) + 'XMLPumpDB';
  ForceDirectories(FAcc.RootFolder);
  FSource := TInstantXMLConnector.Create(nil);
  FSource.Connection := FAcc;
  FSource.UseUnicode := TestModel.TestUseUnicode;
  FDest := TInstantMockConnector.Create(nil);
  FDest.BrokerClass := TInstantMockBroker;

  if InstantModel.ClassMetadatas.Count > 0 then
    InstantModel.ClassMetadatas.Clear;
  InstantModel.LoadFromResFile(ChangeFileExt(ParamStr(0), '.mdr'));

  // Model containing only TCategory
  FModel := TInstantModel.Create;
  FModel.ClassMetadatas.Add.Assign(TCategory.Metadata);

  for I := 1 to CategoryCount do
  begin
    LCategory := TCategory.Create(FSource);
    try
      LCategory.Id := Format('CAT%d', [I]);
      LCategory.Name := LCategory.Id;
      LCategory.Store;
    finally
      LCategory.Free;
    end;
  end;
end;

procedure TestTInstantPump.TearDown;

  procedure DelTree(const DirName: string);
  var
    SHFileOpStruct: TSHFileOpStruct;
  begin
    FillChar(SHFileOpStruct, SizeOf(SHFileOpStruct), 0);
    SHFileOpStruct.wFunc := FO_DELETE;
    SHFileOpStruct.pFrom := PChar(ExcludeTrailingPathDelimiter(DirName) + #0);
    SHFileOpStruct.fFlags := FOF_NOCONFIRMATION or FOF_SILENT;
    SHFileOperation(SHFileOpStruct);
  end;

begin
  FreeAndNil(FModel);
  InstantModel.ClassMetadatas.Clear;
  FreeAndNil(FDest);
  FreeAndNil(FSource);
  DelTree(FAcc.RootFolder);
  FreeAndNil(FAcc);
end;

procedure TestTInstantPump.AfterPump(Sender: TObject; Scheme: TInstantScheme);
begin
  // Connectors are still connected here
  FDestCachedAfterPump := FDest.EnsureObjectStore(TCategory).Count;
end;

procedure TestTInstantPump.TestPumpReleasesDestObjects;
var
  LPump: TInstantPump;
begin
  // Every object cloned into the destination must be released after Store:
  // no pumped object must remain alive in the destination cache.
  LPump := TInstantPump.Create(nil);
  try
    LPump.SourceConnector := FSource;
    LPump.DestConnector := FDest;
    LPump.Options := [];
    LPump.AfterPump := AfterPump;
    FDestCachedAfterPump := -1;
    LPump.Pump(FModel);
    AssertEquals('Pumped objects still alive', 0, FDestCachedAfterPump);
  finally
    LPump.Free;
  end;
end;

initialization
  // Register any test cases with the test runner (old version)
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TestTInstantPump]);
{$ENDIF}

end.
