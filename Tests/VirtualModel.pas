(*
 *   InstantObjects Test Suite
 *   VirtualModel - model with a virtual container (SQL brokers only)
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
 * The Original Code is: InstantObjects Test Suite/VirtualModel
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

unit VirtualModel;

{
  The metadata of these classes are read at run time from this source file
  (see LoadVirtualModel), so this unit must be deployed next to the test
  executable.

  TVInvoice.Lines is a virtual container: there is no field (and no link
  table) for it. Its items are the TVInvoiceLine objects whose Invoice
  reference (fields InvoiceClass and InvoiceId of table VINVOICELINES) points
  to the invoice.
}

interface

uses
  InstantPersistence;

type
  TVInvoice = class;
  TVInvoiceLine = class;

  TVInvoice = class(TInstantObject)
  {IOMETADATA stored 'VINVOICES';
    Description: String(50);
    Lines: References(TVInvoiceLine) virtual 'VINVOICELINES;InvoiceClass;InvoiceId'; }
    _Description: TInstantString;
    _Lines: TInstantReferences;
  private
    function GetDescription: string;
    procedure SetDescription(const Value: string);
    function GetLineCount: Integer;
    function GetLines(Index: Integer): TVInvoiceLine;
  public
    // Custom order of the lines (virtual container): product descending
    procedure GetDetailsStatementValues(var FromClause,
      SequenceNoFieldName, OrderByClause: string); override;
    property LineCount: Integer read GetLineCount;
    property Lines[Index: Integer]: TVInvoiceLine read GetLines;
  published
    property Description: string read GetDescription write SetDescription;
  end;

  TVInvoiceLine = class(TInstantObject)
  {IOMETADATA stored 'VINVOICELINES';
    Invoice: Reference(TVInvoice);
    Product: String(30);
    Quantity: Integer; }
    _Invoice: TInstantReference;
    _Product: TInstantString;
    _Quantity: TInstantInteger;
  private
    function GetInvoice: TVInvoice;
    procedure SetInvoice(const Value: TVInvoice);
    function GetProduct: string;
    procedure SetProduct(const Value: string);
    function GetQuantity: Integer;
    procedure SetQuantity(const Value: Integer);
  published
    property Invoice: TVInvoice read GetInvoice write SetInvoice;
    property Product: string read GetProduct write SetProduct;
    property Quantity: Integer read GetQuantity write SetQuantity;
  end;

// Adds the classes of this unit to InstantModel, reading their metadata
// from the source file AFileName (this unit)
procedure LoadVirtualModel(const AFileName: string);

implementation

uses
  System.SysUtils, System.Classes, InstantCode, InstantMetadata;

procedure LoadVirtualModel(const AFileName: string);
var
  LCodeModel: TInstantCodeModel;
  LSource: TStringList;
  I: Integer;
begin
  LCodeModel := TInstantCodeModel.Create;
  LSource := TStringList.Create;
  try
    LSource.LoadFromFile(AFileName);
    LCodeModel.LoadModule(LSource.Text);
    for I := 0 to LCodeModel.Model.ClassMetadatas.Count - 1 do
      if not Assigned(InstantModel.ClassMetadatas.Find(
        LCodeModel.Model.ClassMetadatas[I].Name)) then
        InstantModel.ClassMetadatas.Add.Assign(
          LCodeModel.Model.ClassMetadatas[I]);
  finally
    LSource.Free;
    LCodeModel.Free;
  end;
end;

{ TVInvoice }

function TVInvoice.GetDescription: string;
begin
  Result := _Description.Value;
end;

procedure TVInvoice.SetDescription(const Value: string);
begin
  _Description.Value := Value;
end;

procedure TVInvoice.GetDetailsStatementValues(var FromClause,
  SequenceNoFieldName, OrderByClause: string);
begin
  inherited;
  if SameText(FromClause, 'VINVOICELINES') then
  begin
    SequenceNoFieldName := 'Product';
    OrderByClause := 'VINVOICELINES.Product DESC';
  end;
end;

function TVInvoice.GetLineCount: Integer;
begin
  Result := _Lines.Count;
end;

function TVInvoice.GetLines(Index: Integer): TVInvoiceLine;
begin
  Result := _Lines[Index] as TVInvoiceLine;
end;

{ TVInvoiceLine }

function TVInvoiceLine.GetInvoice: TVInvoice;
begin
  Result := _Invoice.Value as TVInvoice;
end;

procedure TVInvoiceLine.SetInvoice(const Value: TVInvoice);
begin
  _Invoice.Value := Value;
end;

function TVInvoiceLine.GetProduct: string;
begin
  Result := _Product.Value;
end;

procedure TVInvoiceLine.SetProduct(const Value: string);
begin
  _Product.Value := Value;
end;

function TVInvoiceLine.GetQuantity: Integer;
begin
  Result := _Quantity.Value;
end;

procedure TVInvoiceLine.SetQuantity(const Value: Integer);
begin
  _Quantity.Value := Value;
end;

initialization
  InstantRegisterClasses([TVInvoice, TVInvoiceLine]);

finalization
  InstantUnregisterClasses([TVInvoice, TVInvoiceLine]);

end.
