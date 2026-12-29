(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Creates the files of a new plugin from the templates, without dialogs.
Tested by source/test/wizard/run.ps1
-----------------------------------------------------------------------------*)

unit wizard_generate;

interface

uses
  System.Classes;

// Name of the project file. AParameters: see msPluginWizardOptions
function DelphiProjectFile(const AFolder: string;
  AParameters: TStrings): string;
function CSharpProjectFile(const AFolder: string;
  AParameters: TStrings): string;

// Existing files are overwritten
procedure CreateDelphiPlugin(const AFolder: string; AParameters: TStrings);
procedure CreateDelphiCommand(const AModuleFile, AEditFile: string;
  AParameters: TStrings);
procedure CreateCSharpPlugin(const AFolder: string; AParameters: TStrings);
procedure CreateCSharpCommand(const AFilename: string; AParameters: TStrings);

implementation

uses
  System.SysUtils, System.StrUtils, wizard_parser, wizard_vars,
  msPluginWizardCommon;

const
  // are written into strings of the source code
  TextParameters: array [0 .. 7] of string = ('PLUGINNAME', 'PLUGINAUTHOR',
    'PLUGINHINT', 'PLUGINCATEGORY', 'MENUACTIONPATH', 'COMMANDNAME',
    TestActionCaptionParameterName, 'SAMPLEVARVALUE');

resourcestring
  StrNameMissing = 'The plugin ID and the name of the command must contain ' +
    'letters or digits';

// Copy of the parameters with valid names and texts
function PrepareParameters(AParameters: TStrings; AIsCSharp: Boolean)
  : TStringList;
var
  Name, Value: string;
begin
  if (Trim(AParameters.Values['PLUGINIDENTIFIER']) = '') or
    (AParameters.Values['COMMANDIDENTIFIER'] = '') then
    raise Exception.Create(StrNameMissing);
  Result := TStringList.Create;
  Result.Assign(AParameters);
  for Name in TextParameters do
  begin
    Value := Result.Values[Name];
    if AIsCSharp then
      Value := Value.Replace('\', '\\').Replace('"', '\"')
    else
      Value := Value.Replace('''', '''''');
    if Value <> '' then
      Result.Values[Name] := Value
    else
    begin
      // Values would remove it, and %NAME% would remain in the source code
      if Result.IndexOfName(Name) >= 0 then
        Result.Delete(Result.IndexOfName(Name));
      Result.Add(Name + '=');
    end;
  end;
  for Name in [FilesPrefixParameterName, 'PLUGINIDENTIFIER'] do
    Result.Values[Name] := MakeValidIdent(Result.Values[Name]);
end;

function DelphiProjectFile(const AFolder: string;
  AParameters: TStrings): string;
begin
  Result := IncludeTrailingPathDelimiter(AFolder) +
    MakeValidIdent(AParameters.Values[FilesPrefixParameterName]) + sPluginDpr;
end;

function CSharpProjectFile(const AFolder: string;
  AParameters: TStrings): string;
begin
  Result := IncludeTrailingPathDelimiter(AFolder) +
    MakeValidIdent(AParameters.Values[FilesPrefixParameterName]) +
    sPluginCsproj;
end;

procedure CreateTarget(const AIdent, AFilename: string;
  AParameters: TStrings);
begin
  AParameters.Values['MODULEIDENT'] :=
    ChangeFileExt(ExtractFileName(AFilename), '');
  CreateTemplateSourceFromRessource(AIdent, AFilename, AParameters);
end;

// Names and explanations for scripts. Not a source file: texts as they are
procedure CreateCommands(const AFilename: string; AParameters: TStrings);
var
  Parameters: TStringList;
  Name: string;
begin
  Parameters := TStringList.Create;
  try
    Parameters.Assign(AParameters);
    Name := MakeValidIdent(Parameters.Values['PLUGINIDENTIFIER']);
    Parameters.Values['PLUGINIDENTIFIER'] := Name;
    Parameters.Values['SHORTNAME'] := LowerCase(Name + '.' +
      Parameters.Values['COMMANDIDENTIFIER']);
    // "|" separates several captions. BoolToStr like the other blocks
    Name := Trim(Parameters.Values['COMMANDNAME']);
    Parameters.Values['BLOCKCAPTION'] := BoolToStr((Name <> '') and
      not Name.Contains('|'));
    CreateTarget(sRESID_COMMANDS, AFilename, Parameters);
  finally
    Parameters.Free;
  end;
end;

procedure CreateDelphiPlugin(const AFolder: string; AParameters: TStrings);
var
  Parameters: TStringList;
  Prefix, Folder: string;

  procedure CreateUnit(const AIdent, AFilename: string);
  begin
    CreateTarget(AIdent, Folder + Prefix + AFilename, Parameters);
  end;

  function GetUses(const AFilename, AFormName: string): string;
  begin
    Result := Format('%s in ''%s''', [ChangeFileExt(Prefix + AFilename, ''),
      Prefix + AFilename]);
    if AFormName <> '' then
      Result := Result + ' {' + AFormName + '}';
  end;

begin
  Parameters := PrepareParameters(AParameters, False);
  try
    Folder := IncludeTrailingPathDelimiter(AFolder);
    Prefix := Parameters.Values[FilesPrefixParameterName];
    Parameters.Values['EDITUNIT'] := Prefix + ChangeFileExt(sEditPas, '');
    if Parameters.Values['BLOCKMENUACTION'] <> '0' then
    begin
      CreateUnit(sRESID_PAS_ACTIONS, sActionsPas);
      CreateUnit(sRESID_DFM_ACTIONS, sActionsDfm);
      CreateUnit(sRESID_PAS_ACTIONTEST, sActionTestPas);
      CreateUnit(sRESID_DFM_ACTIONTEST, sActionTestDfm);
      Parameters.Values['USEACTIONS'] := GetUses(sActionsPas, 'FormActions');
      Parameters.Values['USEACTIONTEST'] :=
        GetUses(sActionTestPas, 'FormActionTest');
    end;
    CreateUnit(sRESID_PAS_EDIT, sEditPas);
    CreateUnit(sRESID_DFM_EDIT, sEditDfm);
    CreateUnit(sRESID_PAS_MODULE, sModulePas);
    CreateUnit(sRESID_PAS_VARS, sVarsPas);
    CreateTarget(sRESID_PAS_TLB, Folder + sTlbPas, Parameters);

    Parameters.Values['USEVARS'] := GetUses(sVarsPas, '');
    Parameters.Values['USEEDIT'] := GetUses(sEditPas,
      'FormEdit' + Parameters.Values['COMMANDCOMPONENTNAME']);
    Parameters.Values['USEMODULE'] := GetUses(sModulePas, '');
    CreateUnit(sRESID_DPR_PLUGIN, sPluginDpr);
    CreateUnit(sRESID_DPROJ_PLUGIN, sPluginDproj);
    CreateCommands(Folder + Prefix + sPluginCommands, AParameters);
  finally
    Parameters.Free;
  end;
end;

procedure CreateDelphiCommand(const AModuleFile, AEditFile: string;
  AParameters: TStrings);
var
  Parameters: TStringList;
begin
  Parameters := PrepareParameters(AParameters, False);
  try
    Parameters.Values['EDITUNIT'] :=
      ChangeFileExt(ExtractFileName(AEditFile), '');
    CreateTarget(sRESID_PAS_EDIT, AEditFile, Parameters);
    CreateTarget(sRESID_DFM_EDIT, ChangeFileExt(AEditFile, '.dfm'),
      Parameters);
    CreateTarget(sRESID_PAS_MODULE, AModuleFile, Parameters);
    CreateCommands(ChangeFileExt(AModuleFile, sCommandsExt), AParameters);
  finally
    Parameters.Free;
  end;
end;

procedure CreateCSharpPlugin(const AFolder: string; AParameters: TStrings);
var
  Parameters: TStringList;
  Folder, Prefix: string;
begin
  Parameters := PrepareParameters(AParameters, True);
  try
    Folder := IncludeTrailingPathDelimiter(AFolder);
    Prefix := Parameters.Values[FilesPrefixParameterName];
    CreateTarget(sRESID_CSPROJ_PLUGIN, Folder + Prefix + sPluginCsproj,
      Parameters);
    CreateTarget(sRESID_CS_PLUGIN, Folder + Prefix + sPluginCs, Parameters);
    CreateTarget(sRESID_CS_COMMAND, Folder + Prefix + sModuleCs, Parameters);
    CreateTarget(sRESID_CS_INTERFACES, Folder + sInterfacesCs, Parameters);
    CreateCommands(Folder + Prefix + sPluginCommands, AParameters);
  finally
    Parameters.Free;
  end;
end;

procedure CreateCSharpCommand(const AFilename: string; AParameters: TStrings);
var
  Parameters: TStringList;
begin
  Parameters := PrepareParameters(AParameters, True);
  try
    CreateTarget(sRESID_CS_COMMAND, AFilename, Parameters);
    CreateCommands(ChangeFileExt(AFilename, sCommandsExt), AParameters);
  finally
    Parameters.Free;
  end;
end;

end.
