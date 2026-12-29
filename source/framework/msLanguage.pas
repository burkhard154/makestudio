(*-----------------------------------------------------------------------------
Language of the user interface

GnuGetText translates the texts with the files
locale\<language>\LC_MESSAGES\makestudio.mo next to the program. The English
text is the key. localize\README.md describes how the files are created.

Only the editor is translated. ms.exe and the runs of the Task Scheduler stay
English, other programs and scripts read their output.
-----------------------------------------------------------------------------*)

unit msLanguage;

interface

uses
  System.SysUtils, System.Classes, Vcl.Forms;

const
  LanguageDomain = 'makestudio';
  EnglishLanguage = 'en';

type
  // Base class of the forms, translates the texts of the .dfm. It is done
  // before OnCreate, so nothing which the code fills in is translated
  TLocalizedForm = class(TForm)
  protected
    procedure DoCreate; override;
  end;

// Uses the language of the user from now on
procedure StartTranslation;
// Back to English
procedure StopTranslation;

// The language which is used at the moment, for example "de" or "en"
function GetProgramLanguage: string;

// "en" and the ones which have a file
function GetAvailableLanguages: TArray<string>;
// Name of a language in this language, for example "Deutsch"
function GetLanguageName(const ALanguage: string): string;

// Setting of the user, empty: the language of Windows
function GetSelectedLanguage: string;
procedure SetSelectedLanguage(const ALanguage: string);

// For texts which are not resource strings, for example of plugins
function TranslateText(const AText: string): string;

// The same, the text can be known with "&" at the beginning
function TranslateMenu(const AText: string): string;

// Texts which are stored in a script must be the same in every language
procedure BeginEnglish;
procedure EndEnglish;

implementation

uses
  Winapi.Windows, System.Win.Registry, System.IOUtils, Vcl.Graphics,
  gnugettext, msUtils;

const
  LanguageValue = 'Language';
  // for tests and shortcuts, is used instead of the setting
  LanguageVariable = 'MAKESTUDIO_LANGUAGE';

var
  IsTranslating: Boolean = False;
  EnglishCount: Integer = 0;

function LocaleFolder: string;
begin
  Result := ExtractFilePath(ExecutableFilename) + 'locale\';
end;

function HasFile(const ALanguage: string): Boolean;
begin
  Result := (ALanguage <> '') and FileExists(LocaleFolder + ALanguage +
    '\LC_MESSAGES\' + LanguageDomain + '.mo');
end;

function GetAvailableLanguages: TArray<string>;
var
  Folder: string;
begin
  Result := [EnglishLanguage];
  if not DirectoryExists(LocaleFolder) then
    Exit;
  for Folder in TDirectory.GetDirectories(LocaleFolder) do
    if HasFile(ExtractFileName(Folder)) and
      not SameText(ExtractFileName(Folder), EnglishLanguage) then
      Result := Result + [ExtractFileName(Folder)];
end;

function GetLanguageName(const ALanguage: string): string;
var
  Name: array [0 .. 127] of Char;
begin
  if GetLocaleInfoEx(PChar(ALanguage), LOCALE_SNATIVELANGUAGENAME, Name,
    Length(Name)) = 0 then
    Exit(ALanguage);
  Result := Name;
  Result := AnsiUpperCase(Copy(Result, 1, 1)) + Copy(Result, 2);
end;

function GetSelectedLanguage: string;
var
  Reg: TRegistry;
begin
  Result := '';
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKeyReadOnly(GetMakeStudioBaseRegistryKey) and
      (Reg.GetDataType(LanguageValue) = rdString) then
      Result := Trim(Reg.ReadString(LanguageValue));
  finally
    Reg.Free;
  end;
end;

procedure SetSelectedLanguage(const ALanguage: string);
var
  Reg: TRegistry;
begin
  Reg := TRegistry.Create;
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if not Reg.OpenKey(GetMakeStudioBaseRegistryKey, True) then
      RaiseLastOSError(Reg.LastError);
    if ALanguage <> '' then
      Reg.WriteString(LanguageValue, ALanguage)
    else if Reg.ValueExists(LanguageValue) then
      Reg.DeleteValue(LanguageValue);
  finally
    Reg.Free;
  end;
end;

// The language of the menus of Windows, not the one of the date formats
function GetWindowsLanguage: string;
var
  Name: array [0 .. LOCALE_NAME_MAX_LENGTH - 1] of Char;
begin
  if LCIDToLocaleName(GetUserDefaultUILanguage, Name, Length(Name), 0) = 0 then
    Exit(EnglishLanguage);
  Result := Name;
end;

// "de-CH" uses the file for "de" if there is none of its own
function FindLanguage(ALanguage: string): string;
begin
  ALanguage := StringReplace(ALanguage, '_', '-', [rfReplaceAll]);
  while ALanguage <> '' do
  begin
    // the name becomes a part of a path
    if (ALanguage.IndexOfAny(['\', '/', ':', '.']) < 0) and HasFile(ALanguage)
    then
      Exit(ALanguage);
    ALanguage := Copy(ALanguage, 1, ALanguage.LastIndexOf('-'));
  end;
  Result := EnglishLanguage;
end;

procedure StartTranslation;
var
  Language: string;
begin
  Language := GetEnvironmentVariable(LanguageVariable);
  if Language = '' then
    Language := GetSelectedLanguage;
  if Language = '' then
    Language := GetWindowsLanguage;
  Language := FindLanguage(Language);
  if SameText(Language, EnglishLanguage) then
  begin
    StopTranslation;
    Exit;
  end;

  textdomain(LanguageDomain);
  UseLanguage(Language);
  AddDomainForResourceString(LanguageDomain);
  IsTranslating := True;
end;

procedure StopTranslation;
begin
  if IsTranslating then
    RemoveDomainForResourceString(LanguageDomain);
  IsTranslating := False;
  UseLanguage(EnglishLanguage);
end;

function GetProgramLanguage: string;
begin
  if IsTranslating then
    Result := GetCurrentLanguage
  else
    Result := EnglishLanguage;
end;

function TranslateText(const AText: string): string;
begin
  if IsTranslating and (AText <> '') then
    Result := dgettext(LanguageDomain, AText)
  else
    Result := AText;
end;

function TranslateMenu(const AText: string): string;
begin
  Result := TranslateText(AText);
  if (Result = AText) and not AText.Contains('&') then
    Result := TranslateText('&' + AText);
  if Result = '&' + AText then
    Result := AText;
end;

procedure BeginEnglish;
begin
  Inc(EnglishCount);
  DefaultInstance.Enabled := False;
end;

procedure EndEnglish;
begin
  Dec(EnglishCount);
  DefaultInstance.Enabled := EnglishCount = 0;
end;

{ TLocalizedForm }

procedure TLocalizedForm.DoCreate;
begin
  if IsTranslating then
    TranslateComponent(Self, LanguageDomain);
  inherited;
end;

initialization
  // everything stays English until StartTranslation
  UseLanguage(EnglishLanguage);
  TP_GlobalIgnoreClassProperty(TComponent, 'Category');
  TP_GlobalIgnoreClassProperty(TComponent, 'HelpKeyword');
  TP_GlobalIgnoreClassProperty(TComponent, 'ImeName');
  TP_GlobalIgnoreClass(TFont);

end.
