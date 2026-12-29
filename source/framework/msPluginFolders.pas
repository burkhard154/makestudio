(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Plugins without a DLL: a folder with scripts, each one is a command. The names,
parameters and results of the commands are taken from the first lines of the
scripts, nothing is executed. See doc/plugins.md.
-----------------------------------------------------------------------------*)

unit msPluginFolders;

interface

uses
  System.Classes, System.SysUtils, msInputs, msScriptFormat;

type
  // Description of a command for the script format, and its script
  TPluginDescription = class(TCommandDescription)
  public
    Filename: string;
    Text: string; // of the command "description"
    Items: TArray<TInputDescription>; // inputs, results and passwords
    // For the dialogs of the editor: the same in the language of the user.
    // Everything else uses the texts of the script, also the approval of
    // scripts, because the translations are not part of it
    LocalText: string;
    LocalItems: TArray<TInputDescription>;
    LocalResultText: string;
    function FirstResult: string; // empty = none
  end;

// Reads the folder, or returns the last result if no file was changed.
// The folder is never freed. Raises an exception if there is no script
function LoadPluginFolder(const AFolder: string): TPluginFolder;
// What the plugin does, in the language of the user. Empty = not known
function GetPluginText(APlugin: TPluginFolder): string;
// Problems of the translations. AWarnings: texts without a translation
function CheckLanguages(APlugin: TPluginFolder; out AWarnings: TArray<string>)
  : TArray<string>;
// Plugins in the program folder and in the folder of the user
function GetInstalledPlugins: TArray<TPluginFolder>;
// After an installation. Plugins of open programs stay valid
procedure ReloadInstalledPlugins;
// Incorrect scripts and names which are used twice
function GetInstalledErrors: TArray<string>;

// Name of a folder or a script. The dot separates both
function IsPluginName(const AName: string): Boolean;
// Raises an exception if the name of a folder is not possible
procedure CheckPluginName(const AName: string);
function ProgramPluginsFolder: string;
function UserPluginsFolder: string;

const
  // Names of the parameters in the old format, followed by the name of the input
  InputPrefix = 'Input_';
  PasswordPrefix = 'Password_';

function ParamOriginal(const AInput: TInputDescription): string;
// Name of the parameter in a script
function ParamShortName(const AName: string): string;

resourcestring
  stdErrPluginFolder = 'The folder "%s" does not exist';
  stdErrPluginEmpty = 'The folder "%s" does not contain a script (*.ms)';
  stdErrPluginName = '"%s" is not a possible name of a plugin or command. ' +
    'Only letters, digits, "-" and "_" are possible';
  stdErrPluginUsed =
    'The name "%s" is already used by commands of Make Studio';
  stdErrPluginTwice = 'The plugin "%s" is installed twice, "%s" is not used';
  stdErrPluginParam = 'The name "%s" is not possible for an input or a ' +
    'password, "%s:" is a setting of every command';
  stdErrPluginParamTwice =
    'The names "%s" and "%s" would become the same parameter';

implementation

uses
  System.StrUtils, System.Generics.Collections, msLanguage, msPluginLanguage;

resourcestring
  stdPluginResult = 'Result %s';
  stdPluginLanguageUnknown = '%s: "%s" does not exist in the plugin, or it ' +
    'is not a text';
  stdPluginLanguageMissing = '%s: "%s" is not translated';

type
  TCachedFolder = record
    Files: string; // names and times, to notice changes
    Plugin: TPluginFolder;
  end;

var
  Cache: TDictionary<string, TCachedFolder>;
  // every version which was ever read, the commands of open programs use them
  Loaded: TObjectList<TPluginFolder>;
  IsInstalledRead: Boolean;
  Installed: TArray<TPluginFolder>;
  InstalledErrors: TArray<string>;

{ TPluginDescription }

function TPluginDescription.FirstResult: string;
var
  D: TInputDescription;
begin
  for D in Items do
    if D.IsResult then
      Exit(D.Name);
  Result := '';
end;

function ParamOriginal(const AInput: TInputDescription): string;
begin
  Result := IfThen(AInput.IsSecret, PasswordPrefix, InputPrefix) +
    AInput.Name;
end;

function ParamShortName(const AName: string): string;
begin
  Result := AnsiLowerCase(AName).Replace('_', '-');
end;

{ Description of a script }

function ReadItems(AScript: TScriptProgram): TArray<TInputDescription>;

  function GetItem(ACommand: TScriptCommand): TProgramItem;
  begin
    Result.Identifier := ACommand.Identifier;
    Result.Disabled := ACommand.Disabled;
    Result.GetParam := function(AName: string): string
      begin
        ACommand.FindParam(AName, Result);
      end;
  end;

var
  Command: TScriptCommand;
  ProgramItems: TArray<TProgramItem>;
begin
  ProgramItems := nil;
  for Command in AScript do
    ProgramItems := ProgramItems + [GetItem(Command)];
  try
    Result := CollectInputs(ProgramItems);
  except
    on E: EInputError do
      raise EScriptError.CreateLine(AScript[E.Index].Line, E.Message);
  end;
end;

procedure AddParams(APlugin: TPluginDescription);
const
  // see TScriptReader.ReadParam
  Settings: array [0 .. 3] of string = ('result', 'results', 'on-error',
    'caption');
var
  D: TInputDescription;
  P, Other: TParamDescription;
  HasMain: Boolean;
begin
  HasMain := False;
  for D in APlugin.Items do
  begin
    if D.IsResult then
    begin
      if APlugin.ResultText = '' then
        APlugin.ResultText := IfThen(D.Description <> '', D.Description,
          Format(stdPluginResult, [D.Name]));
      Continue;
    end;

    P := TParamDescription.Create;
    APlugin.Params.Add(P);
    P.Original := ParamOriginal(D);
    P.Default := NotGiven;
    if D.IsInput and MatchStr(D.DataType, [itFile, itFolder]) then
      P.Kind := pkPath
    else if D.IsInput and MatchStr(D.DataType, [itNumber, itBool]) then
      P.Kind := pkSimple
    else
      P.Kind := pkText;

    // the first input is the main value
    if D.IsInput and not HasMain then
    begin
      HasMain := True;
      Continue;
    end;
    if MatchStr(ParamShortName(D.Name), Settings) then
      raise EScriptError.CreateFmt(stdErrPluginParam, [D.Name,
        ParamShortName(D.Name)]);
    for Other in APlugin.Params do
      if (Other.ShortName <> '') and SameText(Other.ShortName,
        ParamShortName(D.Name)) then
        raise EScriptError.CreateFmt(stdErrPluginParamTwice, [D.Name,
          Copy(Other.Original, Pos('_', Other.Original) + 1)]);
    P.ShortName := ParamShortName(D.Name);
  end;

  if APlugin.ResultText = '' then
    Exit;
  P := TParamDescription.Create;
  APlugin.Params.Add(P);
  P.ShortName := 'results';
  P.Original := 'ResultCount';
  P.ItemPrefix := 'ResultName';
  P.TargetPrefix := 'ResultVariable';
  P.Kind := pkTextPairs;
end;

function IsPluginName(const AName: string): Boolean;
begin
  Result := IsName(AName) and not AName.Contains('.');
end;

function ReadCommand(const APluginName, AFilename: string): TPluginDescription;
var
  Script: TScriptProgram;
  Command: TScriptCommand;
  Name: string;
begin
  Name := ChangeFileExt(ExtractFileName(AFilename), '');
  if not IsPluginName(Name) then
    raise EScriptError.CreateFmt(stdErrPluginName, [Name]);
  Script := TScriptProgram.Create;
  Result := TPluginDescription.Create;
  try
    try
      Result.Name := APluginName + '.' + Name;
      Result.Identifier := PluginPrefix + Result.Name;
      Result.AutoCaption := True;
      Result.Filename := AFilename;
      LoadScriptHead(Script, AFilename);
      for Command in Script do
        if SameText(Command.Identifier, IdDescription) and
          not Command.Disabled and (Result.Text = '') then
          Command.FindParam('Value', Result.Text);
      Result.Items := ReadItems(Script);
      AddParams(Result);
    except
      Result.Free;
      raise;
    end;
  finally
    Script.Free;
  end;
end;

{ Languages }

function GetGroup(const AItem: TInputDescription): string;
begin
  if AItem.IsResult then
    Result := GroupResults
  else if AItem.IsSecret then
    Result := GroupSecrets
  else
    Result := GroupInputs;
end;

// Name of the script
function ShortName(ACommand: TCommandDescription): string;
begin
  Result := Copy(ACommand.Name, Pos('.', ACommand.Name) + 1);
end;

function OpenLanguage(const AFolder: string): TPluginLanguage;
var
  Filename: string;
begin
  Result := nil;
  Filename := FindLanguageFile(AFolder, GetProgramLanguage);
  if Filename <> '' then
    try
      Result := TPluginLanguage.Create(Filename);
    except
      // the plugin works without it, "ms /plugin check" shows the reason
      on E: Exception do
        Result := nil;
    end;
end;

// Missing translations are English
procedure Translate(APlugin: TPluginFolder);
var
  Language: TPluginLanguage;
  Command: TCommandDescription;
  D: TPluginDescription;
  Name, S: string;
  I: Integer;
begin
  Language := OpenLanguage(APlugin.Folder);
  try
    for Command in APlugin.Commands do
    begin
      D := TPluginDescription(Command);
      D.LocalText := D.Text;
      D.LocalItems := Copy(D.Items);
      D.LocalResultText := D.ResultText;
      if Language = nil then
        Continue;
      Name := ShortName(D);
      S := Language.CommandText(Name);
      if S <> '' then
        D.LocalText := S;
      for I := High(D.Items) downto 0 do
      begin
        S := Language.ItemText(Name, GetGroup(D.Items[I]), D.Items[I].Name);
        if S = '' then
          Continue;
        D.LocalItems[I].Description := S;
        // the first one is the result of the command, see AddParams
        if D.Items[I].IsResult and SameText(D.Items[I].Name, D.FirstResult)
        then
          D.LocalResultText := S;
      end;
    end;
  finally
    Language.Free;
  end;
end;

function GetPluginText(APlugin: TPluginFolder): string;
var
  Language: TPluginLanguage;
begin
  Result := '';
  Language := OpenLanguage(APlugin.Folder);
  try
    if Language <> nil then
      Result := Language.PluginText;
  finally
    Language.Free;
  end;
end;

function FindCommand(APlugin: TPluginFolder; const AName: string)
  : TPluginDescription;
var
  Command: TCommandDescription;
begin
  for Command in APlugin.Commands do
    if SameText(ShortName(Command), AName) then
      Exit(TPluginDescription(Command));
  Result := nil;
end;

function CheckLanguages(APlugin: TPluginFolder; out AWarnings: TArray<string>)
  : TArray<string>;
var
  Warnings: TArray<string>;

  procedure CheckMissing(ALanguage: TPluginLanguage; const AFilename: string);

    procedure Check(const AText, ATranslation, APath: string);
    begin
      if (AText <> '') and (ATranslation = '') then
        Warnings := Warnings + [Format(stdPluginLanguageMissing, [AFilename,
          APath])];
    end;

  var
    Command: TCommandDescription;
    D: TInputDescription;
    Name: string;
  begin
    for Command in APlugin.Commands do
    begin
      Name := ShortName(Command);
      Check(TPluginDescription(Command).Text, ALanguage.CommandText(Name),
        Name + '.description');
      for D in TPluginDescription(Command).Items do
        Check(D.Description, ALanguage.ItemText(Name, GetGroup(D), D.Name),
          Name + '.' + GetGroup(D) + '.' + D.Name);
    end;
  end;

var
  Filename, Path: string;
  Language: TPluginLanguage;
begin
  Result := nil;
  Warnings := nil;
  for Filename in GetLanguageFiles(APlugin.Folder) do
    try
      Language := TPluginLanguage.Create(Filename);
      try
        for Path in Language.FindUnknown(
          function(ACommand, AGroup, AName: string): Boolean
          var
            Command: TPluginDescription;
            D: TInputDescription;
          begin
            Command := FindCommand(APlugin, ACommand);
            // the error of an incorrect script is reported elsewhere
            Result := (Command <> nil) and (AGroup = '') or
              (Command = nil) and (APlugin.Errors.IndexOfName(ACommand) >= 0);
            if (Command <> nil) and (AGroup <> '') then
              for D in Command.Items do
                Result := Result or (GetGroup(D) = AGroup) and
                  SameText(D.Name, AName);
          end) do
          Result := Result + [Format(stdPluginLanguageUnknown, [Filename,
            Path])];
        CheckMissing(Language, Filename);
      finally
        Language.Free;
      end;
    except
      on E: Exception do
        Result := Result + [Filename + ': ' + E.Message];
    end;
  AWarnings := Warnings;
end;

{ Folders }

// "file(line): message", like /check
function ErrorText(const AFilename: string; E: Exception): string;
begin
  Result := AFilename;
  if (E is EScriptError) and (EScriptError(E).Line > 0) then
    Result := Result + '(' + IntToStr(EScriptError(E).Line) + '): ' +
      EScriptError(E).Detail
  else
    Result := Result + ': ' + E.Message;
end;

procedure CheckPluginName(const AName: string);
var
  D: TCommandDescription;
begin
  if not IsPluginName(AName) then
    raise EScriptError.CreateFmt(stdErrPluginName, [AName]);
  for D in ScriptDescriptions do
    if StartsText(AName + '.', D.Name) then
      raise EScriptError.CreateFmt(stdErrPluginUsed, [AName]);
end;

// A name beginning with "_" is no command, for example a script for "run"
function FindScripts(const AFolder: string; out AFiles: string)
  : TArray<string>;
var
  SR: TSearchRec;
  Names: TStringList;
  Name, Filename: string;
begin
  Result := nil;
  AFiles := '';
  Names := TStringList.Create;
  try
    if FindFirst(IncludeTrailingPathDelimiter(AFolder) + '*' + ScriptFileExt,
      faAnyFile and not faDirectory, SR) = 0 then
      try
        repeat
          // *.ms also finds longer extensions
          if IsScriptFilename(SR.Name) and not StartsStr('_', SR.Name) then
            Names.Add(SR.Name + '|' + IntToStr(SR.Size) + '|' +
              FloatToStr(SR.TimeStamp));
        until FindNext(SR) <> 0;
      finally
        FindClose(SR);
      end;
    Names.Sort;
    AFiles := Names.Text;
    for Name in Names do
      Result := Result + [IncludeTrailingPathDelimiter(AFolder) +
        Name.Split(['|'])[0]];
    // a changed translation is noticed too
    Filename := FindLanguageFile(AFolder, GetProgramLanguage);
    if (Filename <> '') and (FindFirst(Filename, faAnyFile, SR) = 0) then
    begin
      AFiles := AFiles + Filename + '|' + IntToStr(SR.Size) + '|' +
        FloatToStr(SR.TimeStamp);
      FindClose(SR);
    end;
  finally
    Names.Free;
  end;
end;

function LoadPluginFolder(const AFolder: string): TPluginFolder;
var
  Folder, Filename, Files: string;
  Scripts: TArray<string>;
  Entry: TCachedFolder;
begin
  Folder := ExcludeTrailingPathDelimiter(ExpandFileName(AFolder));
  if (AFolder = '') or not DirectoryExists(Folder) then
    raise EScriptError.CreateFmt(stdErrPluginFolder, [AFolder]);
  CheckPluginName(ExtractFileName(Folder));
  Scripts := FindScripts(Folder, Files);
  if Scripts = nil then
    raise EScriptError.CreateFmt(stdErrPluginEmpty, [Folder]);
  if Cache.TryGetValue(AnsiLowerCase(Folder), Entry) and (Entry.Files = Files)
  then
    Exit(Entry.Plugin);

  Result := TPluginFolder.Create;
  Loaded.Add(Result);
  Result.Name := ExtractFileName(Folder);
  Result.Folder := Folder;
  for Filename in Scripts do
    try
      Result.Commands.Add(ReadCommand(Result.Name, Filename));
    except
      on E: Exception do
        Result.Errors.Add(ChangeFileExt(ExtractFileName(Filename), '') + '=' +
          ErrorText(Filename, E));
    end;
  Translate(Result);
  Entry.Files := Files;
  Entry.Plugin := Result;
  Cache.AddOrSetValue(AnsiLowerCase(Folder), Entry);
end;

function ProgramPluginsFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'plugins';
end;

function UserPluginsFolder: string;
begin
  Result := GetEnvironmentVariable('APPDATA') + '\MakeStudio\plugins';
end;

procedure ReadInstalled(const AFolder: string);
var
  SR: TSearchRec;
  Plugin, Other: TPluginFolder;
  Path: string;
  IsUsed: Boolean;
  I: Integer;
begin
  Path := IncludeTrailingPathDelimiter(AFolder);
  if FindFirst(Path + '*', faDirectory, SR) <> 0 then
    Exit;
  try
    repeat
      if (SR.Attr and faDirectory = 0) or StartsStr('.', SR.Name) then
        Continue;
      try
        Plugin := LoadPluginFolder(Path + SR.Name);
        IsUsed := False;
        for Other in Installed do
          IsUsed := IsUsed or SameText(Other.Name, Plugin.Name);
        if IsUsed then
          raise Exception.CreateFmt(stdErrPluginTwice, [Plugin.Name,
            Plugin.Folder]);
        Installed := Installed + [Plugin];
        for I := 0 to Plugin.Errors.Count - 1 do
          InstalledErrors := InstalledErrors + [Plugin.Errors.ValueFromIndex[I]];
      except
        on E: Exception do
          InstalledErrors := InstalledErrors + [E.Message];
      end;
    until FindNext(SR) <> 0;
  finally
    FindClose(SR);
  end;
end;

function GetInstalledPlugins: TArray<TPluginFolder>;
begin
  if not IsInstalledRead then
  begin
    IsInstalledRead := True;
    // the included ones have priority
    ReadInstalled(ProgramPluginsFolder);
    ReadInstalled(UserPluginsFolder);
  end;
  Result := Installed;
end;

procedure ReloadInstalledPlugins;
begin
  IsInstalledRead := False;
  Installed := nil;
  InstalledErrors := nil;
end;

function GetInstalledErrors: TArray<string>;
begin
  GetInstalledPlugins;
  Result := InstalledErrors;
end;

initialization
  Cache := TDictionary<string, TCachedFolder>.Create;
  Loaded := TObjectList<TPluginFolder>.Create;
  OnLoadPluginFolder := LoadPluginFolder;
  OnGetInstalledPlugins := GetInstalledPlugins;

finalization
  OnLoadPluginFolder := nil;
  OnGetInstalledPlugins := nil;
  Loaded.Free;
  Cache.Free;

end.
