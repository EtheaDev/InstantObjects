(*
 *   InstantObjects
 *   InstantMdrGen - command line generator of model resources (.mdr)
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
 * The Original Code is: InstantObjects InstantMdrGen
 *
 * The Initial Developer of the Original Code is: Carlo Barazzetta
 *
 * Portions created by the Initial Developer are Copyright (C) 2026
 * the Initial Developer. All Rights Reserved.
 *
 * Contributor(s):
 *
 * ***** END LICENSE BLOCK ***** *)

program InstantMdrGen;

(*
  Generates the model resource (.mdr) of an InstantObjects project from the
  IOMETADATA of its model units, as the Model Expert does when the project is
  compiled in the IDE. Use it to build a project from the command line
  (msbuild, dcc32, continuous integration) after changing the model.

  Usage:
    InstantMdrGen <Project.dpr> [<Project2.dpr> ...]
      Reads the model units from the "{$R *.mdr} {Unit1, Unit2}" directive of
      the project (the same list kept by the Model Expert), finds their files
      in the uses clause ("Unit1 in 'path\Unit1.pas'") or in the project
      folder, and writes <Project>.mdr next to the project.

    InstantMdrGen -o <Output.mdr> <Unit1.pas> [<Unit2.pas> ...]
      Writes the model of the given units to Output.mdr.

  Exit code: 0 = success, 1 = error.
*)

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.Classes,
  System.RegularExpressions,
  InstantCode;

const
  ModelTag = '{$R *.mdr}';

function ReadSource(const AFileName: string): string;
var
  LSource: TStringList;
begin
  // TStringList detects the encoding of the file (UTF-8 with BOM or ANSI)
  LSource := TStringList.Create;
  try
    LSource.LoadFromFile(AFileName);
    Result := LSource.Text;
  finally
    LSource.Free;
  end;
end;

procedure GenerateResource(const AOutputFile: string; AUnitFiles: TStrings);
var
  LModel: TInstantCodeModel;
  I: Integer;
begin
  LModel := TInstantCodeModel.Create;
  try
    for I := 0 to AUnitFiles.Count - 1 do
    begin
      if not FileExists(AUnitFiles[I]) then
        raise Exception.CreateFmt('Model unit not found: %s', [AUnitFiles[I]]);
      LModel.LoadModule(ReadSource(AUnitFiles[I]), AUnitFiles[I]);
    end;
    LModel.SaveToResFile(AOutputFile);
    Writeln(Format('%s: %d classes from %d units', [AOutputFile,
      LModel.Model.ClassMetadatas.Count, AUnitFiles.Count]));
  finally
    LModel.Free;
  end;
end;

// Model unit names listed after the {$R *.mdr} directive of a project
procedure ReadModelUnitNames(const AProjectSource: string; ANames: TStrings);
var
  P, LEnd: Integer;
  LList: string;
  LName: string;
begin
  ANames.Clear;
  P := Pos(UpperCase(ModelTag), UpperCase(AProjectSource));
  if P = 0 then
    raise Exception.Create('The project has no {$R *.mdr} directive');
  P := P + Length(ModelTag);
  while (P <= Length(AProjectSource)) and (AProjectSource[P] = ' ') do
    Inc(P);
  if (P > Length(AProjectSource)) or (AProjectSource[P] <> '{') then
    raise Exception.Create('The {$R *.mdr} directive lists no model units');
  LEnd := Pos('}', AProjectSource, P);
  if LEnd = 0 then
    raise Exception.Create('Unterminated list of model units');
  LList := Copy(AProjectSource, P + 1, LEnd - P - 1);
  for LName in LList.Split([',']) do
    if Trim(LName) <> '' then
      ANames.Add(Trim(LName));
end;

// File of a unit of the project: the path of the "in" clause of the uses,
// otherwise <unit name>.pas in the project folder
function FindUnitFile(const AProjectFile, AProjectSource,
  AUnitName: string): string;
var
  LMatch: TMatch;
begin
  LMatch := TRegEx.Match(AProjectSource, '(?<![\w.])' +
    TRegEx.Escape(AUnitName) + '\s+in\s+''([^'']+)''', [roIgnoreCase]);
  if LMatch.Success then
    Result := LMatch.Groups[1].Value
  else
    Result := AUnitName + '.pas';
  if ExtractFileDrive(Result) = '' then
    Result := ExpandFileName(ExtractFilePath(ExpandFileName(AProjectFile)) +
      Result);
end;

procedure GenerateProjectResource(const AProjectFile: string);
var
  LSource: string;
  LNames, LFiles: TStringList;
  I: Integer;
begin
  if not FileExists(AProjectFile) then
    raise Exception.CreateFmt('Project not found: %s', [AProjectFile]);
  LSource := ReadSource(AProjectFile);
  LNames := TStringList.Create;
  LFiles := TStringList.Create;
  try
    ReadModelUnitNames(LSource, LNames);
    for I := 0 to LNames.Count - 1 do
      LFiles.Add(FindUnitFile(AProjectFile, LSource, LNames[I]));
    GenerateResource(ChangeFileExt(ExpandFileName(AProjectFile), '.mdr'),
      LFiles);
  finally
    LFiles.Free;
    LNames.Free;
  end;
end;

procedure Run;
var
  LFiles: TStringList;
  I: Integer;
begin
  if ParamCount = 0 then
    raise Exception.Create('Usage:' + sLineBreak +
      '  InstantMdrGen <Project.dpr> [<Project2.dpr> ...]' + sLineBreak +
      '  InstantMdrGen -o <Output.mdr> <Unit1.pas> [<Unit2.pas> ...]');
  if SameText(ParamStr(1), '-o') then
  begin
    if ParamCount < 3 then
      raise Exception.Create('Missing output file or model units');
    LFiles := TStringList.Create;
    try
      for I := 3 to ParamCount do
        LFiles.Add(ExpandFileName(ParamStr(I)));
      GenerateResource(ExpandFileName(ParamStr(2)), LFiles);
    finally
      LFiles.Free;
    end;
  end
  else
    for I := 1 to ParamCount do
      GenerateProjectResource(ParamStr(I));
end;

begin
  try
    Run;
  except
    on E: Exception do
    begin
      Writeln(ErrOutput, 'InstantMdrGen: ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
