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

unit TestInstantCode;

{$IFDEF LINUX64}
{$I '../InstantDefines.inc'}
{$ELSE}
{$I '..\InstantDefines.inc'}
{$ENDIF}

interface

uses
  InstantCode, {$IFNDEF DUNITX_TESTS}testregistry, fpcunit,{$ELSE}InstantTest,{$ENDIF} InstantMock, TestModel,
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestInstantCodeModel = class({$IFNDEF DUNITX_TESTS}TTestCase{$ELSE}TInstantTestCase{$ENDIF})
  published
    [Test]
    {
      This test uses TInstantCodeModel to: read the actual TestModel.pas unit
      from disk; parse it; rename class TCategory to TCategory2, and checks
      that the rename succeeded. The modified source code is not saved back to
      disk.
    }
    procedure TestRenameModelClass;
  private
    function LoadSource(const ASource: string): TInstantCodeModel;
  published
    procedure TestReferenceOptionsRead;
    procedure TestQuotedLabelRead;
    procedure TestQuotedLabelWrite;
    procedure TestLineCommentWithLF;
    procedure TestMetadataTagWithSpace;
    procedure TestTimeStampAttributeRead;
    procedure TestTimeStampAttributeWrite;
  end;

implementation

uses
  SysUtils, Classes, InstantTypes;

{ TTestInstantCodeModel }

procedure TTestInstantCodeModel.TestRenameModelClass;
var
  LCodeModel: TInstantCodeModel;
  LSource: TStringList;
  LClass: TInstantCodeClass;
  LChangeInfo: TInstantCodeClassChangeInfo;
  LSourceCode: string;
  LChangedAttrs: TStringList;
  LNewAttrs: TList;
begin
  LCodeModel := TInstantCodeModel.Create;
  try
    // TStringList detects the encoding of the file (UTF-8 with BOM)
    LSource := TStringList.Create;
    try
      LSource.LoadFromFile(ExtractFilePath(ParamStr(0)) + 'TestModel.pas');
      LCodeModel.LoadModule(LSource.Text);

      AssertNotNull(LCodeModel.FindModule('TestModel'));
      AssertNotNull(LCodeModel.FindClass('TCategory'));

      LClass := LCodeModel.FindClass('TCategory');

      LChangedAttrs := TStringList.Create;
      try
        LNewAttrs := TList.Create;
        try
          LClass.Name := 'TCategory2';
          LChangeInfo := TInstantCodeClassChangeInfo.Create(LClass, ctEdit,
            'TCategory', LChangedAttrs, LNewAttrs);
          try
            LSourceCode := LSource.Text;
            LClass.ApplyToSource(LSourceCode, LChangeInfo);

            LCodeModel.Clear;
            LCodeModel.LoadModule(LSourceCode);

            AssertNotNull('Renamed class not found', LCodeModel.FindClass('TCategory2'));
            AssertNull('Old class is still there', LCodeModel.FindClass('TCategory'));
          finally
            LChangeInfo.Free;
          end;
        finally
          LNewAttrs.Free;
        end;
      finally
        LChangedAttrs.Free;
      end;
    finally
      LSource.Free;
    end;
  finally
    LCodeModel.Free;
  end;
end;

const
  CRLF = #13#10;

function CodeUnit(const AOwnerMetadata: string;
  const ALineBreak: string = CRLF): string;
begin
  Result :=
    'unit TestCodeUnit;' + ALineBreak +
    'interface' + ALineBreak +
    'uses InstantPersistence;' + ALineBreak +
    'type' + ALineBreak +
    '  // a line comment before the classes' + ALineBreak +
    '  TCat = class(TInstantObject)' + ALineBreak +
    '  {IOMETADATA stored ''CATS'';' + ALineBreak +
    '    Name: String(20); }' + ALineBreak +
    '    _Name: TInstantString;' + ALineBreak +
    '  end;' + ALineBreak +
    '  TOwner = class(TInstantObject)' + ALineBreak +
    AOwnerMetadata + ALineBreak +
    '    _Cat: TInstantReference;' + ALineBreak +
    '    _Label1: TInstantString;' + ALineBreak +
    '  end;' + ALineBreak +
    'implementation' + ALineBreak +
    'end.' + ALineBreak;
end;

const
  OwnerMetadata =
    '  {IOMETADATA stored;' + CRLF +
    '    Cat: Reference(TCat) stored ''CAT_ID'' required;' + CRLF +
    '    Label1: String(20) label ''Customer''''s name''; }';

function TTestInstantCodeModel.LoadSource(
  const ASource: string): TInstantCodeModel;
begin
  Result := TInstantCodeModel.Create;
  try
    Result.LoadModule(ASource);
  except
    Result.Free;
    raise;
  end;
end;

procedure TTestInstantCodeModel.TestReferenceOptionsRead;
var
  LModel: TInstantCodeModel;
  LClass: TInstantCodeClass;
begin
  // Options common to every attribute (here "required") must be read also
  // for Reference/References/Part/Parts attributes
  LModel := LoadSource(CodeUnit(OwnerMetadata));
  try
    LClass := LModel.FindClass('TOwner');
    AssertNotNull('TOwner not found', LClass);
    AssertNotNull('Cat not found', LClass.FindAttribute('Cat'));
    AssertEquals('Cat storage name', 'CAT_ID',
      LClass.FindAttribute('Cat').Metadata.StorageName);
    AssertTrue('Cat required', LClass.FindAttribute('Cat').Metadata.IsRequired);
  finally
    LModel.Free;
  end;
end;

procedure TTestInstantCodeModel.TestQuotedLabelRead;
var
  LModel: TInstantCodeModel;
  LClass: TInstantCodeClass;
begin
  // A doubled quote inside a metadata string is an escaped single quote
  LModel := LoadSource(CodeUnit(OwnerMetadata));
  try
    LClass := LModel.FindClass('TOwner');
    AssertNotNull('TOwner not found', LClass);
    AssertEquals('Label', 'Customer''s name',
      LClass.FindAttribute('Label1').Metadata.DisplayLabel);
  finally
    LModel.Free;
  end;
end;

procedure TTestInstantCodeModel.TestLineCommentWithLF;
var
  LModel: TInstantCodeModel;
begin
  // A "//" comment must end at the end of the line also with LF-only
  // line breaks, otherwise the rest of the unit is skipped
  LModel := LoadSource(CodeUnit(StringReplace(OwnerMetadata, CRLF, #10,
    [rfReplaceAll]), #10));
  try
    AssertNotNull('TCat not found', LModel.FindClass('TCat'));
    AssertNotNull('TOwner not found', LModel.FindClass('TOwner'));
  finally
    LModel.Free;
  end;
end;

procedure TTestInstantCodeModel.TestMetadataTagWithSpace;
var
  LModel: TInstantCodeModel;
  LClass: TInstantCodeClass;
begin
  // "{ IOMETADATA" (with a space) is recognized as metadata, so it must
  // also be read without errors
  LModel := LoadSource(CodeUnit(StringReplace(OwnerMetadata, '{IOMETADATA',
    '{ IOMETADATA', [])));
  try
    LClass := LModel.FindClass('TOwner');
    AssertNotNull('TOwner not found', LClass);
    AssertNotNull('Cat not found', LClass.FindAttribute('Cat'));
  finally
    LModel.Free;
  end;
end;

const
  TimeStampMetadata =
    '  {IOMETADATA stored;' + CRLF +
    '    Cat: Reference(TCat);' + CRLF +
    '    Label1: TimeStamp; }';

procedure TTestInstantCodeModel.TestTimeStampAttributeRead;
var
  LModel: TInstantCodeModel;
  LAttribute: TInstantCodeAttribute;
begin
  // "TimeStamp" in the IOMETADATA is the attribute type atTimeStamp,
  // implemented by TInstantTimeStamp
  LModel := LoadSource(StringReplace(CodeUnit(TimeStampMetadata),
    '_Label1: TInstantString', '_Label1: TInstantTimeStamp', []));
  try
    LAttribute := LModel.FindClass('TOwner').FindAttribute('Label1');
    AssertNotNull('Label1 not found', LAttribute);
    AssertTrue('Attribute type', LAttribute.AttributeType = atTimeStamp);
    AssertEquals('Attribute class', 'TInstantTimeStamp',
      LAttribute.AttributeClassName);
    AssertEquals('Property type', 'TDateTime', LAttribute.PropTypeName);
  finally
    LModel.Free;
  end;
end;

procedure TTestInstantCodeModel.TestTimeStampAttributeWrite;
var
  LModel: TInstantCodeModel;
  LAttribute: TInstantCodeAttribute;
  LText: string;
begin
  // The Model Explorer writes "TimeStamp" in the IOMETADATA when the type
  // of an attribute is changed to TimeStamp
  LModel := LoadSource(CodeUnit(OwnerMetadata));
  try
    LAttribute := LModel.FindClass('TOwner').FindAttribute('Label1');
    LAttribute.AttributeType := atTimeStamp;
    LText := LAttribute.AsString;
    AssertTrue('TimeStamp not written: ' + LText,
      Pos('Label1: TimeStamp', LText) > 0);
    AssertEquals('Field class', 'TInstantTimeStamp',
      LAttribute.AttributeClassName);
  finally
    LModel.Free;
  end;
end;

procedure TTestInstantCodeModel.TestQuotedLabelWrite;
var
  LModel: TInstantCodeModel;
  LAttribute: TInstantCodeAttribute;
  LText: string;
begin
  // Writing back the metadata must double the quotes inside the values,
  // otherwise the unit cannot be parsed anymore
  LModel := LoadSource(CodeUnit(OwnerMetadata));
  try
    LAttribute := LModel.FindClass('TOwner').FindAttribute('Label1');
    LAttribute.Metadata.DisplayLabel := 'O''Brien';
    LText := LAttribute.AsString;
    AssertTrue('Label not quoted correctly: ' + LText,
      Pos('label ''O''''Brien''', LText) > 0);
  finally
    LModel.Free;
  end;
end;

initialization
{$IFNDEF DUNITX_TESTS}
  RegisterTests([TTestInstantCodeModel]);
{$ENDIF}
end.
