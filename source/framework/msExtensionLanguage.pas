(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Translated descriptions of an extension without a DLL, from lang\<language>.json in
its folder. Names are never translated, they are part of the scripts. See
doc/extensions.md, "Several languages".
-----------------------------------------------------------------------------*)

unit msExtensionLanguage;

interface

uses
  System.SysUtils, System.JSON;

type
  EExtensionLanguageError = class(Exception);

  // One file. The texts are empty if there is no translation
  TExtensionLanguage = class
  private
    FRoot: TJSONObject;
    FLanguage: string;
    function GetCommand(const ACommand: string): TJSONObject;
  public
    // Raises an exception if the file cannot be used
    constructor Create(const AFilename: string);
    destructor Destroy; override;
    // What the extension does
    function ExtensionText: string;
    // What the command does
    function CommandText(const ACommand: string): string;
    // AGroup: GroupInputs, GroupResults or GroupSecrets
    function ItemText(const ACommand, AGroup, AName: string): string;
    // Everything AIsKnown does not accept. AGroup and AName are empty for a
    // command
    function FindUnknown(AIsKnown: TFunc<string, string, string, Boolean>)
      : TArray<string>;
    property Language: string read FLanguage;
  end;

const
  LanguageFolder = 'lang';
  GroupInputs = 'inputs';
  GroupResults = 'results';
  GroupSecrets = 'secrets';

// All *.json, also the ones with incorrect names
function GetLanguageFiles(const AFolder: string): TArray<string>;
// "de-CH" uses de.json if there is no file of its own. Empty = none
function FindLanguageFile(const AFolder, ALanguage: string): string;
// For example "de" or "pt-BR"
function IsLanguageCode(const AText: string): Boolean;

implementation

uses
  System.Classes, System.IOUtils, System.StrUtils, System.Generics.Collections;

const
  LanguageFormat = 1;
  LanguageExtension = '.json';

resourcestring
  stdErrLanguageCode =
    '"%s" is not the code of a language, for example "de" or "pt-BR"';
  stdErrLanguageJson = 'This is not a JSON object (UTF-8) with "format": 1';
  stdErrLanguageNewer =
    'The translation was made for a newer version of Make Studio';

function IsLanguageCode(const AText: string): Boolean;
var
  Part: string;
  C: Char;
  Parts: TArray<string>;
begin
  Parts := AText.Split(['-']);
  Result := (Length(Parts) in [1 .. 3]) and (Length(Parts[0]) in [2, 3]);
  for Part in Parts do
  begin
    Result := Result and (Length(Part) in [2 .. 8]);
    for C in Part do
      Result := Result and CharInSet(C, ['a' .. 'z', 'A' .. 'Z', '0' .. '9']);
  end;
end;

function GetLanguageFiles(const AFolder: string): TArray<string>;
var
  Folder: string;
  Names: TStringList;
begin
  Result := nil;
  Folder := IncludeTrailingPathDelimiter(AFolder) + LanguageFolder;
  if not DirectoryExists(Folder) then
    Exit;
  Names := TStringList.Create;
  try
    for Folder in TDirectory.GetFiles(Folder, '*' + LanguageExtension) do
      // the pattern also finds longer extensions
      if SameText(ExtractFileExt(Folder), LanguageExtension) then
        Names.Add(Folder);
    Names.Sort;
    Result := Names.ToStringArray;
  finally
    Names.Free;
  end;
end;

function FindLanguageFile(const AFolder, ALanguage: string): string;
var
  Language: string;
begin
  Language := ALanguage;
  while IsLanguageCode(Language) do
  begin
    Result := IncludeTrailingPathDelimiter(AFolder) + LanguageFolder + '\' +
      Language + LanguageExtension;
    if FileExists(Result) then
      Exit;
    Language := Copy(Language, 1, Language.LastIndexOf('-'));
  end;
  Result := '';
end;

// Shown in a dialog, so without control characters
function CleanText(const AText: string): string;
var
  I: Integer;
begin
  Result := AText;
  for I := 1 to Length(Result) do
    if (Result[I] < ' ') or ((Result[I] >= #$7F) and (Result[I] < #$A0)) then
      Result[I] := ' ';
  Result := Trim(Result);
end;

// The names are not case-sensitive, the same as in a script
function FindValue(AObject: TJSONObject; const AName: string): TJSONValue;
var
  P: TJSONPair;
begin
  Result := nil;
  if AObject <> nil then
    for P in AObject do
      if SameText(P.JsonString.Value, AName) then
        Exit(P.JsonValue);
end;

function FindObject(AObject: TJSONObject; const AName: string): TJSONObject;
var
  Value: TJSONValue;
begin
  Value := FindValue(AObject, AName);
  if Value is TJSONObject then
    Result := TJSONObject(Value)
  else
    Result := nil;
end;

// A number is a TJSONString too
function IsText(AValue: TJSONValue): Boolean;
begin
  Result := (AValue is TJSONString) and not(AValue is TJSONNumber);
end;

function FindText(AObject: TJSONObject; const AName: string): string;
var
  Value: TJSONValue;
begin
  Value := FindValue(AObject, AName);
  if IsText(Value) then
    Result := CleanText(Value.Value)
  else
    Result := '';
end;

{ TExtensionLanguage }

constructor TExtensionLanguage.Create(const AFilename: string);
var
  Value: TJSONValue;
begin
  inherited Create;
  FLanguage := ChangeFileExt(ExtractFileName(AFilename), '');
  if not IsLanguageCode(FLanguage) then
    raise EExtensionLanguageError.CreateFmt(stdErrLanguageCode, [FLanguage]);
  Value := nil;
  try
    Value := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString
      (TFile.ReadAllBytes(AFilename)).TrimLeft([#$FEFF]));
  except
    on EEncodingError do
      ; // the same message
  end;
  if not(Value is TJSONObject) then
  begin
    Value.Free;
    raise EExtensionLanguageError.Create(stdErrLanguageJson);
  end;
  FRoot := TJSONObject(Value);
  Value := FindValue(FRoot, 'format');
  if not(Value is TJSONNumber) then
    raise EExtensionLanguageError.Create(stdErrLanguageJson);
  if TJSONNumber(Value).AsDouble > LanguageFormat then
    raise EExtensionLanguageError.Create(stdErrLanguageNewer);
end;

destructor TExtensionLanguage.Destroy;
begin
  FRoot.Free;
  inherited;
end;

function TExtensionLanguage.GetCommand(const ACommand: string): TJSONObject;
begin
  Result := FindObject(FindObject(FRoot, 'commands'), ACommand);
end;

function TExtensionLanguage.ExtensionText: string;
begin
  Result := FindText(FRoot, 'extension');
end;

function TExtensionLanguage.CommandText(const ACommand: string): string;
begin
  Result := FindText(GetCommand(ACommand), 'description');
end;

function TExtensionLanguage.ItemText(const ACommand, AGroup, AName: string)
  : string;
begin
  Result := FindText(FindObject(GetCommand(ACommand), AGroup), AName);
end;

function TExtensionLanguage.FindUnknown(AIsKnown: TFunc<string, string, string,
  Boolean>): TArray<string>;
var
  Unknown: TArray<string>;

  // the values must have the correct type too, otherwise they are not used
  procedure Check(AIsCorrect: Boolean; const APath: string);
  begin
    if not AIsCorrect then
      Unknown := Unknown + [APath];
  end;

  procedure CheckCommand(const AName: string; ACommand: TJSONObject);
  var
    P, Item: TJSONPair;
    Group, Path: string;
  begin
    for P in ACommand do
    begin
      Group := P.JsonString.Value;
      Path := AName + '.' + Group;
      if SameText(Group, 'description') then
        Check(IsText(P.JsonValue), Path)
      else if MatchText(Group, [GroupInputs, GroupResults, GroupSecrets]) and
        (P.JsonValue is TJSONObject) then
      begin
        for Item in TJSONObject(P.JsonValue) do
          Check(IsText(Item.JsonValue) and
            AIsKnown(AName, AnsiLowerCase(Group), Item.JsonString.Value),
            Path + '.' + Item.JsonString.Value);
      end
      else
        Check(False, Path);
    end;
  end;

var
  P, Command: TJSONPair;
  Name: string;
begin
  Unknown := nil;
  for P in FRoot do
  begin
    Name := P.JsonString.Value;
    if SameText(Name, 'extension') then
      Check(IsText(P.JsonValue), Name)
    else if SameText(Name, 'commands') and (P.JsonValue is TJSONObject) then
    begin
      for Command in TJSONObject(P.JsonValue) do
        if (Command.JsonValue is TJSONObject) and
          AIsKnown(Command.JsonString.Value, '', '') then
          CheckCommand(Command.JsonString.Value,
            TJSONObject(Command.JsonValue))
        else
          Check(False, Command.JsonString.Value);
    end
    else
      Check(SameText(Name, 'format'), Name);
  end;
  Result := Unknown;
end;

end.
