(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Language of the user interface, also for plugins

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
  // Make Studio and the plugins of the setup share one file
  LanguageDomain = 'makestudio';
  EnglishLanguage = 'en';

type
  // Base class of the forms, translates the texts of the .dfm. It is done
  // before OnCreate, so nothing which the code fills in is translated.
  // It also gets the size which the user selected for the texts
  TLocalizedForm = class(TForm)
  protected
    procedure DoCreate; override;
  public
    // for sizes in the code: scaling of the monitor and size of the texts
    function ScaleValue(const AValue: Integer): Integer;
  end;

const
  // in percent. The forms are designed for 100 (Tahoma 8), which is small
  DefaultTextSize = 125;
  // Make Studio sets it at the start, so that the plugins know it too
  TextSizeVariable = 'MAKESTUDIO_TEXTSIZE';

// Size of the texts in percent. 100 if Make Studio did not set it, for example
// in ms.exe
function GetTextSize: Integer;

// Uses the file locale\<language>\LC_MESSAGES\<domain>.mo next to the program
// or the DLL from now on. English if there is none. A plugin calls it in
// RegisterPlugin with ApplicationLanguage, before it creates its forms
procedure StartTranslation(const ADomain, ALanguage: string);
// Back to English
procedure StopTranslation;

// The language which is used at the moment, for example "de" or "en"
function GetProgramLanguage: string;

// The folder with one folder per language
function GetLocaleFolder: string;
function HasLanguage(const ADomain, ALanguage: string): Boolean;

// For texts which are not resource strings, for example of plugins
function TranslateText(const AText: string): string;

// The same, the text can be known with "&" at the beginning
function TranslateMenu(const AText: string): string;

// For the caption of a command, for example 'Send email: a@b.c' or
// 'Compile Delphi File (a.dpr)'. If the whole caption is not known, only the
// name in front of the value is translated
function TranslateCaption(const AText: string): string;

// Texts which are stored in a script must be the same in every language
procedure BeginEnglish;
procedure EndEnglish;
// The English text of a resource string: EnglishText(@stdCaption)
function EnglishText(AText: PResStringRec): string;

implementation

uses
  Winapi.Windows, System.Math, Vcl.Graphics, gnugettext;

var
  UsedDomain: string = '';
  IsTranslating: Boolean = False;
  EnglishCount: Integer = 0;

function GetLocaleFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'locale\';
end;

// A plugin can have files of its own next to the DLL. The included ones use the
// file of Make Studio
function FindLocaleFolder(const ADomain, ALanguage: string): string;
var
  Filename: string;
begin
  for Filename in TArray<string>.Create(ExecutableFilename, ParamStr(0)) do
  begin
    Result := ExtractFilePath(Filename) + 'locale';
    if FileExists(Result + '\' + ALanguage + '\LC_MESSAGES\' + ADomain + '.mo')
    then
      Exit;
  end;
  Result := '';
end;

function HasLanguage(const ADomain, ALanguage: string): Boolean;
begin
  Result := (ALanguage <> '') and (FindLocaleFolder(ADomain, ALanguage) <> '');
end;

// "de-CH" uses the file for "de" if there is none of its own
function FindLanguage(const ADomain: string; ALanguage: string): string;
begin
  ALanguage := StringReplace(ALanguage, '_', '-', [rfReplaceAll]);
  while ALanguage <> '' do
  begin
    // the name becomes a part of a path
    if (ALanguage.IndexOfAny(['\', '/', ':', '.']) < 0) and HasLanguage(ADomain,
      ALanguage) then
      Exit(ALanguage);
    ALanguage := Copy(ALanguage, 1, ALanguage.LastIndexOf('-'));
  end;
  Result := EnglishLanguage;
end;

procedure StopTranslation;
begin
  if IsTranslating then
    RemoveDomainForResourceString(UsedDomain);
  IsTranslating := False;
  UseLanguage(EnglishLanguage);
end;

procedure StartTranslation(const ADomain, ALanguage: string);
var
  Language: string;
begin
  StopTranslation;
  Language := FindLanguage(ADomain, ALanguage);
  if SameText(Language, EnglishLanguage) then
    Exit;

  UsedDomain := ADomain;
  bindtextdomain(ADomain, FindLocaleFolder(ADomain, Language));
  textdomain(ADomain);
  UseLanguage(Language);
  AddDomainForResourceString(ADomain);
  IsTranslating := True;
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
    Result := dgettext(UsedDomain, AText)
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

function TranslateCaption(const AText: string): string;
var
  I, First: Integer;
  S: string;
begin
  Result := TranslateText(AText);
  if Result <> AText then
    Exit;
  First := MaxInt;
  for S in TArray<string>.Create(' <', ' (', ' - ', ': ') do
  begin
    I := AText.IndexOf(S);
    if (I > 0) and (I < First) then
      First := I;
  end;
  if First < MaxInt then
    Result := TranslateText(AText.Substring(0, First)) + AText.Substring(First);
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

function EnglishText(AText: PResStringRec): string;
begin
  BeginEnglish;
  try
    Result := LoadResString(AText);
  finally
    EndEnglish;
  end;
end;

{ TLocalizedForm }

function GetTextSize: Integer;
begin
  Result := StrToIntDef(System.SysUtils.GetEnvironmentVariable
    (TextSizeVariable), 100);
  if not InRange(Result, 100, 200) then
    Result := 100;
end;

procedure TLocalizedForm.DoCreate;
begin
  if IsTranslating then
    TranslateComponent(Self, UsedDomain);
  if GetTextSize <> 100 then
    ScaleBy(GetTextSize, 100);
  inherited;
end;

function TLocalizedForm.ScaleValue(const AValue: Integer): Integer;
begin
  Result := MulDiv(inherited ScaleValue(AValue), GetTextSize, 100);
end;

initialization
  // everything stays English until StartTranslation
  UseLanguage(EnglishLanguage);
  TP_GlobalIgnoreClassProperty(TComponent, 'Category');
  TP_GlobalIgnoreClassProperty(TComponent, 'HelpKeyword');
  TP_GlobalIgnoreClassProperty(TComponent, 'ImeName');
  TP_GlobalIgnoreClass(TFont);

end.
