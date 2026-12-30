(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Help in the browser

It has three parts: Make Studio, the plugins and the extensions. Each one brings
its own pages, folders with one folder per language:

  help\<language>\*.html                       Make Studio
  plugins\<name>\help\<language>\*.html
  extensions\<name>\help\<language>\*.html     also in the folder of the user

The descriptions of the commands are added to the pages. Everything is collected
each time the help is opened, so a new extension is there at once. The result is
one page with a table of contents and a search in
%LOCALAPPDATA%\MakeStudio\help. res\help\en\help_pages.html describes the format
of the pages.
-----------------------------------------------------------------------------*)

unit msHelpPages;

interface

// ATopic: 'makestudio/variables', 'plugins/delphi32', 'extensions/signing',
// each one also with '#' and the name of a place in the page, or 'command:' and
// the identifier of a command. Empty: the first page
procedure OpenHelp(const ATopic: string);

// Collects the pages in the language of Make Studio. Returns the file to open
function CreateHelp(const ATopic: string): string;

resourcestring
  stdHelpTitle = 'Make Studio Help';
  stdHelpPlugins = 'Plugins';
  stdHelpExtensions = 'Extensions';
  stdHelpContents = 'Contents';
  stdHelpSearch = 'Search';
  stdHelpNothing = 'Nothing was found';
  stdHelpOnlyEnglish = 'This page is only available in English.';
  stdHelpScripts = 'In scripts';
  stdHelpBuiltIn = 'Commands in scripts';
  stdHelpBuiltInText = 'The commands of Make Studio itself, as they are ' +
    'written in a readable script (*.ms).';
  stdHelpSetting = 'Setting';
  stdHelpValue = 'Value';
  stdHelpDefault = 'Default';
  stdHelpMeaning = 'Meaning';
  stdHelpMainValue = 'behind the command';
  stdHelpResult = 'Result';
  stdHelpPassword = 'name of a stored password';
  stdHelpRequired = 'required';
  stdHelpBroken = 'This command cannot be used: %s';
  stdHelpNoPage = 'There is no page for this plugin.';
  stdHelpNoCommands = 'There are no extensions installed.';
  stdHelpKindText = 'text in quotes';
  stdHelpKindPath = 'path, relative to the script';
  stdHelpKindName = 'name of a variable, without quotes';
  stdHelpKindInt = 'number';
  stdHelpKindBool = 'true or false';
  stdHelpKindEnum = '%s (without quotes)';
  stdHelpKindLines = 'longer text between two lines with """';
  stdHelpKindTextLines =
    'text in quotes, or longer text between two lines with """';
  stdHelpKindTexts = 'list ["..." "..."]';
  stdHelpKindPaths = 'list of paths ["..." "..."]';
  stdHelpKindPairs = 'list ["..." -> "..."]';
  stdHelpKindSimple = 'number, true or false';
  stdHelpMissing = 'The help was not found: %s';

implementation

uses
  System.Math, Winapi.Windows, Winapi.ShellAPI, System.SysUtils, System.Classes,
  System.StrUtils, System.IOUtils, System.JSON, System.NetEncoding,
  System.RegularExpressions, System.Generics.Collections,
  System.Generics.Defaults, msLanguage, msProgramFolders, msProgram,
  msScriptFormat, msInputs, msExtensions;

const
  FirstPage = 'index';

type
  TPage = record
    Name: string; // of the file, without extension
    Folder: string;
    Title: string;
    Order: Integer;
    Body: string;
    IsForeign: Boolean; // English although another language is selected
  end;

  THelpBuilder = class
  private
    FTopics: TJSONArray;
    FCommands: TJSONObject; // identifier -> topic
    procedure AddTopic(const AId, ATitle, AParent, ABody, AFolder: string;
      AIsForeign: Boolean = False);
    procedure AddCommandTopic(const AIdentifier, ATopic, AName: string);
    // AText is added to the first page. The other ones are below it
    procedure AddPages(const AId, ATitle, AParent, AFolder, AText: string);
    function CommandHtml(D: TCommandDescription; const ATopic: string): string;
    function ExtensionHtml(D: TExtensionDescription;
      const ATopic: string): string;
    function CommandsHtml(const AFile, ATopic: string): string;
    procedure AddMakeStudio;
    procedure AddPlugins;
    procedure AddExtensions;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Collect;
  end;

function Html(const AText: string): string;
begin
  Result := StringReplace(TNetEncoding.HTML.Encode(AText), #10, '<br>',
    [rfReplaceAll]);
end;

// file:///C:/Program%20Files/... with "/" at the end
function FolderUrl(const AFolder: string): string;
var
  B: Byte;
  Path: string;
begin
  Path := StringReplace(IncludeTrailingPathDelimiter(ExpandFileName(AFolder)),
    '\', '/', [rfReplaceAll]);
  if Path.StartsWith('//') then
    Result := 'file:'
  else
    Result := 'file:///';
  for B in TEncoding.UTF8.GetBytes(Path) do
    if AnsiChar(B) in ['A' .. 'Z', 'a' .. 'z', '0' .. '9', '/', ':', '-', '_',
      '.', '~'] then
      Result := Result + Char(B)
    else
      Result := Result + '%' + IntToHex(B, 2);
end;

function ReadPage(const AFile: string): TPage;
var
  Text: string;
  M: TMatch;
begin
  Text := TFile.ReadAllText(AFile, TEncoding.UTF8);
  Result.Name := TPath.GetFileNameWithoutExtension(AFile).ToLower;
  Result.Folder := ExtractFilePath(AFile);
  Result.IsForeign := False;
  Result.Title := Result.Name;
  M := TRegEx.Match(Text, '<title>(.*?)</title>', [roIgnoreCase, roSingleLine]);
  if M.Success then
    Result.Title := Trim(TNetEncoding.HTML.Decode(M.Groups[1].Value));
  Result.Order := MaxInt;
  M := TRegEx.Match(Text, '<meta\s+name="order"\s+content="(\d{1,6})"',
    [roIgnoreCase]);
  if M.Success then
    Result.Order := StrToInt(M.Groups[1].Value);
  if Result.Name = FirstPage then
    Result.Order := -1;
  M := TRegEx.Match(Text, '<body[^>]*>(.*)</body>', [roIgnoreCase,
    roSingleLine]);
  if M.Success then
    Result.Body := M.Groups[1].Value
  else
    Result.Body := Text;
end;

// The pages of the language, the English ones for those which are missing
function ReadPages(const AFolder: string): TArray<TPage>;
var
  Files: TDictionary<string, Boolean>;
  Name, Language: string;
  Languages: TArray<string>;
  Page: TPage;
begin
  Result := nil;
  Languages := [GetProgramLanguage];
  if Languages[0].Contains('-') then
    Languages := Languages + [Languages[0].Split(['-'])[0]];
  Languages := Languages + [EnglishLanguage];
  Files := TDictionary<string, Boolean>.Create;
  try
    for Language in Languages do
      if TDirectory.Exists(AFolder + '\' + Language) then
        for Name in TDirectory.GetFiles(AFolder + '\' + Language, '*.html') do
          if Files.TryAdd(ExtractFileName(Name).ToLower, True) then
          begin
            Page := ReadPage(Name);
            Page.IsForeign := (Language = EnglishLanguage) and
              (Languages[0] <> EnglishLanguage);
            Result := Result + [Page];
          end;
  finally
    Files.Free;
  end;
  TArray.Sort<TPage>(Result, TComparer<TPage>.Construct(
    function(const A, B: TPage): Integer
    begin
      Result := CompareValue(A.Order, B.Order);
      if Result = 0 then
        Result := AnsiCompareText(A.Title, B.Title);
    end));
end;

function KindText(P: TParamDescription): string;
begin
  case P.Kind of
    pkPath:
      Result := stdHelpKindPath;
    pkName:
      Result := stdHelpKindName;
    pkInt:
      Result := stdHelpKindInt;
    pkBool:
      Result := stdHelpKindBool;
    pkEnum:
      Result := Format(stdHelpKindEnum, [string.Join(' | ', P.Names)]);
    pkLines:
      Result := stdHelpKindLines;
    pkTextLines:
      Result := stdHelpKindTextLines;
    pkTexts:
      Result := stdHelpKindTexts;
    pkPaths:
      Result := stdHelpKindPaths;
    pkPathPairs, pkTextPairs:
      Result := stdHelpKindPairs;
    pkSimple:
      Result := stdHelpKindSimple;
  else
    Result := stdHelpKindText;
  end;
end;

function DefaultText(P: TParamDescription): string;
var
  I: Integer;
begin
  Result := P.Default;
  if (Result = NotGiven) or Result.StartsWith('@') then
    Exit('');
  I := IndexText(Result, P.Values);
  if I >= 0 then
    if P.Kind = pkBool then
      Result := IfThen(I = 1, 'true', 'false')
    else if P.Kind = pkEnum then
      Result := P.Names[I];
end;

function Row(const ACells: array of string; const ATag: string = 'td'): string;
var
  S: string;
begin
  Result := '<tr>';
  for S in ACells do
    Result := Result + '<' + ATag + '>' + S + '</' + ATag + '>';
  Result := Result + '</tr>';
end;

function Table(const ARows: string): string;
begin
  if ARows = '' then
    Exit('');
  Result := '<table>' + Row([Html(stdHelpSetting), Html(stdHelpValue),
    Html(stdHelpDefault), Html(stdHelpMeaning)], 'th') + ARows + '</table>';
end;

function Code(const AText: string): string;
begin
  if AText = '' then
    Result := ''
  else
    Result := '<code>' + Html(AText) + '</code>';
end;

// Name of a place in a page
function Anchor(const ACommand: string): string;
begin
  Result := 'cmd-' + TRegEx.Replace(ACommand.ToLower, '[^a-z0-9.\-]', '_');
end;

{ THelpBuilder }

constructor THelpBuilder.Create;
begin
  inherited;
  FTopics := TJSONArray.Create;
  FCommands := TJSONObject.Create;
end;

destructor THelpBuilder.Destroy;
begin
  FCommands.Free;
  FTopics.Free;
  inherited;
end;

procedure THelpBuilder.AddTopic(const AId, ATitle, AParent, ABody,
  AFolder: string; AIsForeign: Boolean);
var
  Topic: TJSONObject;
begin
  Topic := TJSONObject.Create;
  FTopics.AddElement(Topic);
  Topic.AddPair('id', AId);
  Topic.AddPair('title', ATitle);
  Topic.AddPair('parent', AParent);
  if ABody <> '' then
    Topic.AddPair('html', IfThen(AIsForeign, '<p class="note">' +
      Html(stdHelpOnlyEnglish) + '</p>') + ABody);
  if AFolder <> '' then
    Topic.AddPair('base', FolderUrl(AFolder));
end;

procedure THelpBuilder.AddCommandTopic(const AIdentifier, ATopic,
  AName: string);
begin
  if FCommands.Values[AIdentifier.ToLower] = nil then
    FCommands.AddPair(AIdentifier.ToLower, ATopic + '#' + Anchor(AName));
end;

procedure THelpBuilder.AddPages(const AId, ATitle, AParent, AFolder,
  AText: string);
var
  Pages: TArray<TPage>;
  Page: TPage;
  IsFirst: Boolean;
begin
  Pages := ReadPages(AFolder);
  if (Pages = nil) or (Pages[0].Name <> FirstPage) then
  begin
    AddTopic(AId, ATitle, AParent, '<h1>' + Html(ATitle) + '</h1>' +
      IfThen(AText <> '', AText, '<p>' + Html(stdHelpNoPage) + '</p>'), '');
  end;
  for Page in Pages do
  begin
    IsFirst := Page.Name = FirstPage;
    if IsFirst then
      AddTopic(AId, Page.Title, AParent, Page.Body + AText, Page.Folder,
        Page.IsForeign)
    else
      AddTopic(AId + '/' + Page.Name, Page.Title, AId, Page.Body, Page.Folder,
        Page.IsForeign);
  end;
end;

function THelpBuilder.CommandHtml(D: TCommandDescription;
  const ATopic: string): string;
var
  P: TParamDescription;
  Item: TCommandTypeItem;
  Rows, Title: string;
  I: Integer;

  procedure AddRow(const AName, ADefault: string);
  begin
    Rows := Rows + Row([AName, Html(KindText(P)), Code(ADefault),
      Html(TranslateText(P.Help))]);
  end;

begin
  AddCommandTopic(D.Identifier, ATopic, D.Name);
  AddCommandTopic(D.Name, ATopic, D.Name);
  Title := Code(D.Name);
  // the name in the editor
  Item := CommandTypes.GetItemByID(D.Identifier);
  if (Item <> nil) and (Item.Name <> '') then
    Title := Title + ' <span class="name">' +
      Html(TranslateText(Item.Name)) + '</span>';
  Result := Format('<h3 id="%s">%s</h3>', [Anchor(D.Name), Title]);
  if D.Help <> '' then
    Result := Result + '<p>' + Html(TranslateText(D.Help)) + '</p>';

  Rows := '';
  I := D.MainIndex;
  if I >= 0 then
  begin
    P := D.Params[I];
    AddRow(Html(stdHelpMainValue), '');
  end;
  for P in D.Params do
    if P.ShortName <> '' then
      AddRow(Code(P.ShortName), DefaultText(P));
  Result := Result + Table(Rows);
  if D.ResultText <> '' then
    Result := Result + '<p>' + Html(stdHelpResult + ': ' +
      TranslateText(D.ResultText)) + '</p>';
  if D.Example <> '' then
    Result := Result + '<pre>' + TNetEncoding.HTML.Encode(D.Example.Trim)
      + '</pre>';
end;

function THelpBuilder.ExtensionHtml(D: TExtensionDescription;
  const ATopic: string): string;
var
  Item: TInputDescription;
  Items: TArray<TInputDescription>;
  Rows, Name, Kind, Text: string;
  HasMain: Boolean;
begin
  AddCommandTopic(D.Identifier, ATopic, D.Name);
  AddCommandTopic(D.Name, ATopic, D.Name);
  Result := Format('<h3 id="%s">%s</h3>', [Anchor(D.Name), Code(D.Name)]);
  Text := IfThen(D.LocalText <> '', D.LocalText, D.Text);
  if Text <> '' then
    Result := Result + '<p>' + Html(Text) + '</p>';

  Items := D.LocalItems;
  if Items = nil then
    Items := D.Items;
  Rows := '';
  HasMain := False;
  for Item in Items do
    if not Item.IsResult then
    begin
      Name := Code(ParamShortName(Item.Name));
      if Item.IsSecret then
      begin
        Rows := Rows + Row([Name, Html(stdHelpPassword), Code(Item.StoredName),
          Html(Item.Description)]);
        Continue;
      end;
      if not HasMain then
        Name := Html(stdHelpMainValue);
      HasMain := True;
      Kind := Item.DataType;
      if Item.Values <> nil then
        Kind := string.Join(' | ', Item.Values);
      Rows := Rows + Row([Name, Html(Kind), IfThen(Item.HasDefault,
        Code(Item.Default), Html(stdHelpRequired)), Html(Item.Description)]);
    end;
  Result := Result + Table(Rows);
  for Item in Items do
    if Item.IsResult then
      Result := Result + '<p>' + Html(stdHelpResult) + ' ' + Code(Item.Name) +
        ': ' + Html(Item.Description) + '</p>';
end;

function THelpBuilder.CommandsHtml(const AFile, ATopic: string): string;
var
  Lines: TStringList;
  List: TCommandDescriptions;
  D: TCommandDescription;
begin
  Result := '';
  Lines := TStringList.Create;
  List := TCommandDescriptions.Create;
  try
    try
      Lines.LoadFromFile(AFile, TEncoding.UTF8);
      List.LoadFromStrings(Lines, ExtractFileName(AFile));
      for D in List do
        Result := Result + CommandHtml(D, ATopic);
    except
      // the logbook shows it at the start, the other pages are still useful
      on E: Exception do
        Result := Result + '<p class="note">' + Html(E.Message) + '</p>';
    end;
  finally
    List.Free;
    Lines.Free;
  end;
end;

procedure THelpBuilder.AddMakeStudio;
const
  Id = 'makestudio';
var
  Page: TPage;
  D: TCommandDescription;
  BuiltIn: TCommandDescriptions;
  Text: string;
begin
  if not TDirectory.Exists(HelpFolder + EnglishLanguage) then
    raise Exception.CreateFmt(stdHelpMissing, [HelpFolder]);
  AddTopic(Id, 'Make Studio', '', '', '');
  for Page in ReadPages(ExcludeTrailingPathDelimiter(HelpFolder)) do
    AddTopic(Id + '/' + Page.Name, Page.Title, Id, Page.Body, Page.Folder,
      Page.IsForeign);

  BuiltIn := TCommandDescriptions.Create;
  try
    LoadBuiltInDescriptions(BuiltIn);
    Text := '<h1>' + Html(stdHelpBuiltIn) + '</h1><p>' +
      Html(stdHelpBuiltInText) + '</p>';
    for D in BuiltIn do
      Text := Text + CommandHtml(D, Id + '/scripts');
    AddTopic(Id + '/scripts', stdHelpBuiltIn, Id, Text, '');
  finally
    BuiltIn.Free;
  end;
end;

procedure THelpBuilder.AddPlugins;
var
  Folder, Id, Text, Name: string;
begin
  AddTopic('plugins', stdHelpPlugins, '', '', '');
  for Folder in FindFolders(PluginsFolder) do
  begin
    Id := 'plugins/' + ExtractFileName(Folder).ToLower;
    Text := '';
    for Name in TDirectory.GetFiles(Folder, '*.commands') do
      Text := Text + CommandsHtml(Name, Id);
    if Text <> '' then
      Text := '<h2 id="scripts">' + Html(stdHelpScripts) + '</h2>' + Text;
    AddPages(Id, ExtractFileName(Folder), 'plugins', Folder + '\help', Text);
  end;
end;

procedure THelpBuilder.AddExtensions;
var
  Extension: TExtensionFolder;
  D: TCommandDescription;
  Id, Text: string;
  I: Integer;
begin
  Text := '';
  if GetInstalledExtensions = nil then
    Text := '<p>' + Html(stdHelpNoCommands) + '</p>';
  AddTopic('extensions', stdHelpExtensions, '', Text, '');
  for Extension in GetInstalledExtensions do
  begin
    Id := 'extensions/' + Extension.Name.ToLower;
    Text := '';
    for D in Extension.Commands do
      Text := Text + ExtensionHtml(D as TExtensionDescription, Id);
    for I := 0 to Extension.Errors.Count - 1 do
      Text := Text + '<h3>' + Code(Extension.Errors.Names[I]) +
        '</h3><p class="note">' + Html(Format(stdHelpBroken,
        [Extension.Errors.ValueFromIndex[I]])) + '</p>';
    if Text <> '' then
      Text := '<h2 id="scripts">' + Html(stdHelpScripts) + '</h2>' + Text;
    AddPages(Id, Extension.Name, 'extensions', Extension.Folder + '\help',
      Text);
  end;
end;

procedure THelpBuilder.Collect;
begin
  AddMakeStudio;
  AddPlugins;
  AddExtensions;
end;

procedure WriteText(const AFile, AText: string);
var
  Encoding: TEncoding;
begin
  Encoding := TUTF8Encoding.Create(False);
  try
    TFile.WriteAllText(AFile, AText, Encoding);
  finally
    Encoding.Free;
  end;
end;

function CreateHelp(const ATopic: string): string;
var
  Builder: THelpBuilder;
  Data, Texts: TJSONObject;
  Folder, Viewer, Text: string;
begin
  Folder := GetEnvironmentVariable('LOCALAPPDATA') + '\MakeStudio\help\';
  ForceDirectories(Folder);
  Viewer := HelpFolder + 'viewer\';
  Builder := THelpBuilder.Create;
  Data := TJSONObject.Create;
  try
    Builder.Collect;
    Data.AddPair('language', GetProgramLanguage);
    Data.AddPair('start', ATopic);
    Texts := TJSONObject.Create;
    Data.AddPair('texts', Texts);
    Texts.AddPair('title', stdHelpTitle);
    Texts.AddPair('contents', stdHelpContents);
    Texts.AddPair('search', stdHelpSearch);
    Texts.AddPair('nothing', stdHelpNothing);
    Data.AddPair('commands', Builder.FCommands.Clone as TJSONObject);
    Data.AddPair('topics', Builder.FTopics.Clone as TJSONArray);
    WriteText(Folder + 'data.js', 'var helpData = ' + Data.ToJSON + ';');
  finally
    Data.Free;
    Builder.Free;
  end;
  Text := TFile.ReadAllText(Viewer + 'index.html', TEncoding.UTF8);
  Text := StringReplace(Text, '{{VIEWER}}', FolderUrl(Viewer), [rfReplaceAll]);
  Text := StringReplace(Text, '{{LANGUAGE}}', GetProgramLanguage, []);
  Result := Folder + 'index.html';
  WriteText(Result, Text);
end;

procedure OpenHelp(const ATopic: string);
var
  Name: string;
begin
  Name := CreateHelp(ATopic);
  if ShellExecute(0, 'open', PChar(Name), nil, nil, SW_SHOWNORMAL) <= 32 then
    RaiseLastOSError;
end;

end.
