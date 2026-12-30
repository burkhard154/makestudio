(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Which language Make Studio uses: the one of Windows, or the setting of the user.
The size of the texts
-----------------------------------------------------------------------------*)

unit msLanguageSettings;

interface

// Uses the language of the user from now on
procedure StartUserLanguage;

// "en" and the ones which have a file
function GetAvailableLanguages: TArray<string>;
// Name of a language in this language, for example "Deutsch"
function GetLanguageName(const ALanguage: string): string;

// Setting of the user, empty: the language of Windows
function GetSelectedLanguage: string;
procedure SetSelectedLanguage(const ALanguage: string);

const
  TextSizes: array [0 .. 4] of Integer = (100, 115, 125, 150, 175);

// In percent
function GetSelectedTextSize: Integer;
procedure SetSelectedTextSize(ASize: Integer);

implementation

uses
  Winapi.Windows, System.SysUtils, System.IOUtils,
  msStorage, msLanguage;

const
  LanguageValue = 'Language';
  TextSizeValue = 'TextSize';
  // for tests and shortcuts, is used instead of the setting
  LanguageVariable = 'MAKESTUDIO_LANGUAGE';

function GetAvailableLanguages: TArray<string>;
var
  Folder: string;
begin
  Result := [EnglishLanguage];
  if not DirectoryExists(GetLocaleFolder) then
    Exit;
  for Folder in TDirectory.GetDirectories(GetLocaleFolder) do
    if HasLanguage(LanguageDomain, ExtractFileName(Folder)) and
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
begin
  Result := Trim(ReadSettingText('', LanguageValue));
end;

procedure SetSelectedLanguage(const ALanguage: string);
begin
  if ALanguage <> '' then
    WriteSetting('', LanguageValue, ALanguage)
  else
    DeleteSetting('', LanguageValue);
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

procedure StartUserLanguage;
var
  Language: string;
begin
  Language := System.SysUtils.GetEnvironmentVariable(LanguageVariable);
  if Language = '' then
    Language := GetSelectedLanguage;
  if Language = '' then
    Language := GetWindowsLanguage;
  StartTranslation(LanguageDomain, Language);

  // the variable is used instead of the setting, for tests and shortcuts
  if System.SysUtils.GetEnvironmentVariable(TextSizeVariable) = '' then
    SetEnvironmentVariable(PChar(TextSizeVariable),
      PChar(IntToStr(GetSelectedTextSize)));
end;

function GetSelectedTextSize: Integer;
begin
  Result := StrToIntDef(ReadSettingText('', TextSizeValue), DefaultTextSize);
  if (Result < 100) or (Result > 200) then
    Result := DefaultTextSize;
end;

procedure SetSelectedTextSize(ASize: Integer);
begin
  WriteSetting('', TextSizeValue, ASize);
end;

end.
