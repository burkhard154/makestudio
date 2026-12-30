(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Extensions without a DLL: a folder with scripts, each one is a command. The names,
parameters and results of the commands are taken from the first lines of the
scripts, nothing is executed. See doc/extensions.md.
-----------------------------------------------------------------------------*)

unit msExtensions;

interface

uses
  System.Classes, System.SysUtils, msInputs, msScriptFormat;

type
  // Description of a command for the script format, and its script
  TExtensionDescription = class(TCommandDescription)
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
function LoadExtensionFolder(const AFolder: string): TExtensionFolder;
// What the extension does, in the language of the user. Empty = not known
function GetExtensionText(AExtension: TExtensionFolder): string;
// Problems of the translations. AWarnings: texts without a translation
function CheckLanguages(AExtension: TExtensionFolder; out AWarnings: TArray<string>)
  : TArray<string>;
// Extensions in the program folder and in the folder of the user
function GetInstalledExtensions: TArray<TExtensionFolder>;
// After an installation. Extensions of open programs stay valid
procedure ReloadInstalledExtensions;
// Incorrect scripts and names which are used twice
function GetInstalledErrors: TArray<string>;

// Name of a folder or a script. The dot separates both
function IsExtensionName(const AName: string): Boolean;
// Raises an exception if the name of a folder is not possible
procedure CheckExtensionName(const AName: string);
function ProgramExtensionsFolder: string;
function UserExtensionsFolder: string;

const
  // Names of the parameters in the old format, followed by the name of the input
  InputPrefix = 'Input_';
  PasswordPrefix = 'Password_';

function ParamOriginal(const AInput: TInputDescription): string;
// Name of the parameter in a script
function ParamShortName(const AName: string): string;

resourcestring
  stdErrExtensionFolder = 'The folder "%s" does not exist';
  stdErrExtensionEmpty = 'The folder "%s" does not contain a script (*.ms)';
  stdErrExtensionName = '"%s" is not a possible name of an extension or command. ' +
    'Only letters, digits, "-" and "_" are possible';
  stdErrExtensionUsed =
    'The name "%s" is already used by commands of Make Studio';
  stdErrExtensionTwice = 'The extension "%s" is installed twice, "%s" is not used';
  stdErrExtensionParam = 'The name "%s" is not possible for an input or a ' +
    'password, "%s:" is a setting of every command';
  stdErrExtensionParamTwice =
    'The names "%s" and "%s" would become the same parameter';

implementation

uses
  System.StrUtils, System.Generics.Collections, msLanguage, msExtensionLanguage;

resourcestring
  stdExtensionResult = 'Result %s';
  stdExtensionLanguageUnknown = '%s: "%s" does not exist in the extension, or it ' +
    'is not a text';
  stdExtensionLanguageMissing = '%s: "%s" is not translated';

type
  TCachedFolder = record
    Files: string; // names and times, to notice changes
    Extension: TExtensionFolder;
  end;

var
  Cache: TDictionary<string, TCachedFolder>;
  // every version which was ever read, the commands of open programs use them
  Loaded: TObjectList<TExtensionFolder>;
  IsInstalledRead: Boolean;
  Installed: TArray<TExtensionFolder>;
  InstalledErrors: TArray<string>;

{ TExtensionDescription }

function TExtensionDescription.FirstResult: string;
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

procedure AddParams(AExtension: TExtensionDescription);
const
  // see TScriptReader.ReadParam
  Settings: array [0 .. 4] of string = ('result', 'results', 'on-error',
    'caption', 'warnings');
var
  D: TInputDescription;
  P, Other: TParamDescription;
  HasMain: Boolean;
begin
  HasMain := False;
  for D in AExtension.Items do
  begin
    if D.IsResult then
    begin
      if AExtension.ResultText = '' then
        AExtension.ResultText := IfThen(D.Description <> '', D.Description,
          Format(stdExtensionResult, [D.Name]));
      Continue;
    end;

    P := TParamDescription.Create;
    AExtension.Params.Add(P);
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
      raise EScriptError.CreateFmt(stdErrExtensionParam, [D.Name,
        ParamShortName(D.Name)]);
    for Other in AExtension.Params do
      if (Other.ShortName <> '') and SameText(Other.ShortName,
        ParamShortName(D.Name)) then
        raise EScriptError.CreateFmt(stdErrExtensionParamTwice, [D.Name,
          Copy(Other.Original, Pos('_', Other.Original) + 1)]);
    P.ShortName := ParamShortName(D.Name);
  end;

  if AExtension.ResultText = '' then
    Exit;
  P := TParamDescription.Create;
  AExtension.Params.Add(P);
  P.ShortName := 'results';
  P.Original := 'ResultCount';
  P.ItemPrefix := 'ResultName';
  P.TargetPrefix := 'ResultVariable';
  P.Kind := pkTextPairs;
end;

function IsExtensionName(const AName: string): Boolean;
begin
  Result := IsName(AName) and not AName.Contains('.');
end;

function ReadCommand(const AExtensionName, AFilename: string): TExtensionDescription;
var
  Script: TScriptProgram;
  Command: TScriptCommand;
  Name: string;
begin
  Name := ChangeFileExt(ExtractFileName(AFilename), '');
  if not IsExtensionName(Name) then
    raise EScriptError.CreateFmt(stdErrExtensionName, [Name]);
  Script := TScriptProgram.Create;
  Result := TExtensionDescription.Create;
  try
    try
      Result.Name := AExtensionName + '.' + Name;
      Result.Identifier := ExtensionPrefix + Result.Name;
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

function OpenLanguage(const AFolder: string): TExtensionLanguage;
var
  Filename: string;
begin
  Result := nil;
  Filename := FindLanguageFile(AFolder, GetProgramLanguage);
  if Filename <> '' then
    try
      Result := TExtensionLanguage.Create(Filename);
    except
      // the extension works without it, "ms /extension check" shows the reason
      on E: Exception do
        Result := nil;
    end;
end;

// Missing translations are English
procedure Translate(AExtension: TExtensionFolder);
var
  Language: TExtensionLanguage;
  Command: TCommandDescription;
  D: TExtensionDescription;
  Name, S: string;
  I: Integer;
begin
  Language := OpenLanguage(AExtension.Folder);
  try
    for Command in AExtension.Commands do
    begin
      D := TExtensionDescription(Command);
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

function GetExtensionText(AExtension: TExtensionFolder): string;
var
  Language: TExtensionLanguage;
begin
  Result := '';
  Language := OpenLanguage(AExtension.Folder);
  try
    if Language <> nil then
      Result := Language.ExtensionText;
  finally
    Language.Free;
  end;
end;

function FindCommand(AExtension: TExtensionFolder; const AName: string)
  : TExtensionDescription;
var
  Command: TCommandDescription;
begin
  for Command in AExtension.Commands do
    if SameText(ShortName(Command), AName) then
      Exit(TExtensionDescription(Command));
  Result := nil;
end;

function CheckLanguages(AExtension: TExtensionFolder; out AWarnings: TArray<string>)
  : TArray<string>;
var
  Warnings: TArray<string>;

  procedure CheckMissing(ALanguage: TExtensionLanguage; const AFilename: string);

    procedure Check(const AText, ATranslation, APath: string);
    begin
      if (AText <> '') and (ATranslation = '') then
        Warnings := Warnings + [Format(stdExtensionLanguageMissing, [AFilename,
          APath])];
    end;

  var
    Command: TCommandDescription;
    D: TInputDescription;
    Name: string;
  begin
    for Command in AExtension.Commands do
    begin
      Name := ShortName(Command);
      Check(TExtensionDescription(Command).Text, ALanguage.CommandText(Name),
        Name + '.description');
      for D in TExtensionDescription(Command).Items do
        Check(D.Description, ALanguage.ItemText(Name, GetGroup(D), D.Name),
          Name + '.' + GetGroup(D) + '.' + D.Name);
    end;
  end;

var
  Filename, Path: string;
  Language: TExtensionLanguage;
begin
  Result := nil;
  Warnings := nil;
  for Filename in GetLanguageFiles(AExtension.Folder) do
    try
      Language := TExtensionLanguage.Create(Filename);
      try
        for Path in Language.FindUnknown(
          function(ACommand, AGroup, AName: string): Boolean
          var
            Command: TExtensionDescription;
            D: TInputDescription;
          begin
            Command := FindCommand(AExtension, ACommand);
            // the error of an incorrect script is reported elsewhere
            Result := (Command <> nil) and (AGroup = '') or
              (Command = nil) and (AExtension.Errors.IndexOfName(ACommand) >= 0);
            if (Command <> nil) and (AGroup <> '') then
              for D in Command.Items do
                Result := Result or (GetGroup(D) = AGroup) and
                  SameText(D.Name, AName);
          end) do
          Result := Result + [Format(stdExtensionLanguageUnknown, [Filename,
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

procedure CheckExtensionName(const AName: string);
var
  D: TCommandDescription;
begin
  if not IsExtensionName(AName) then
    raise EScriptError.CreateFmt(stdErrExtensionName, [AName]);
  for D in ScriptDescriptions do
    if StartsText(AName + '.', D.Name) then
      raise EScriptError.CreateFmt(stdErrExtensionUsed, [AName]);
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

function LoadExtensionFolder(const AFolder: string): TExtensionFolder;
var
  Folder, Filename, Files: string;
  Scripts: TArray<string>;
  Entry: TCachedFolder;
begin
  Folder := ExcludeTrailingPathDelimiter(ExpandFileName(AFolder));
  if (AFolder = '') or not DirectoryExists(Folder) then
    raise EScriptError.CreateFmt(stdErrExtensionFolder, [AFolder]);
  CheckExtensionName(ExtractFileName(Folder));
  Scripts := FindScripts(Folder, Files);
  if Scripts = nil then
    raise EScriptError.CreateFmt(stdErrExtensionEmpty, [Folder]);
  if Cache.TryGetValue(AnsiLowerCase(Folder), Entry) and (Entry.Files = Files)
  then
    Exit(Entry.Extension);

  Result := TExtensionFolder.Create;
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
  Entry.Extension := Result;
  Cache.AddOrSetValue(AnsiLowerCase(Folder), Entry);
end;

function ProgramExtensionsFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'extensions';
end;

function UserExtensionsFolder: string;
begin
  Result := GetEnvironmentVariable('APPDATA') + '\MakeStudio\extensions';
end;

procedure ReadInstalled(const AFolder: string);
var
  SR: TSearchRec;
  Extension, Other: TExtensionFolder;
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
        Extension := LoadExtensionFolder(Path + SR.Name);
        IsUsed := False;
        for Other in Installed do
          IsUsed := IsUsed or SameText(Other.Name, Extension.Name);
        if IsUsed then
          raise Exception.CreateFmt(stdErrExtensionTwice, [Extension.Name,
            Extension.Folder]);
        Installed := Installed + [Extension];
        for I := 0 to Extension.Errors.Count - 1 do
          InstalledErrors := InstalledErrors + [Extension.Errors.ValueFromIndex[I]];
      except
        on E: Exception do
          InstalledErrors := InstalledErrors + [E.Message];
      end;
    until FindNext(SR) <> 0;
  finally
    FindClose(SR);
  end;
end;

function GetInstalledExtensions: TArray<TExtensionFolder>;
begin
  if not IsInstalledRead then
  begin
    IsInstalledRead := True;
    // the included ones have priority
    ReadInstalled(ProgramExtensionsFolder);
    ReadInstalled(UserExtensionsFolder);
  end;
  Result := Installed;
end;

procedure ReloadInstalledExtensions;
begin
  IsInstalledRead := False;
  Installed := nil;
  InstalledErrors := nil;
end;

function GetInstalledErrors: TArray<string>;
begin
  GetInstalledExtensions;
  Result := InstalledErrors;
end;

initialization
  Cache := TDictionary<string, TCachedFolder>.Create;
  Loaded := TObjectList<TExtensionFolder>.Create;
  OnLoadExtensionFolder := LoadExtensionFolder;
  OnGetInstalledExtensions := GetInstalledExtensions;

finalization
  OnLoadExtensionFolder := nil;
  OnGetInstalledExtensions := nil;
  Loaded.Free;
  Cache.Free;

end.
